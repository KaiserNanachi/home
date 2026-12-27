import { describe, expect, it } from 'vitest';
import { generateDrills } from '@/features/statistics/drills';
import * as E from './engine';

const at = Date.parse('2026-11-27T23:57:00+09:00');
const memory: E.AdaptiveItem = {
  id: 'word',
  topic: 'basics',
  title: 'word',
  kind: 'memory',
  questions: [
    { id: 'production', axis: 'recall', type: 'short', prompt: '', answer: '字' },
    { id: 'reading', axis: 'recall', type: 'short', prompt: '', answer: 'zì' },
    { id: 'recognition', axis: 'recognition', type: 'choice', prompt: '', answer: 0 },
  ],
};
const skill: E.AdaptiveItem = {
  id: 'skill',
  topic: 'skill',
  title: 'skill',
  kind: 'skill',
  prerequisites: ['word'],
  questions: [
    { id: 'definition', axis: 'recall', type: 'short', prompt: '', answer: 'd' },
    { id: 'explain', axis: 'understanding', type: 'explain', prompt: '', answer: 'e', rubric: ['criterion'] },
    { id: 'apply', axis: 'application', type: 'numeric', prompt: '', answer: 1 },
    { id: 'transfer', axis: 'transfer', type: 'reason', prompt: '', answer: 't', rubric: ['criterion'] },
  ],
};
const model = E.compile({ id: 'demo', title: 'demo', topics: [], items: [memory, skill] });

function attempt(id: string, elapsed: number, fields: Partial<E.AdaptiveEvidenceInput> = {}): E.AdaptiveEvidenceInput {
  return { id, itemId: 'word', questionId: 'production', at: at + elapsed, correct: true, sessionId: id, ...fields };
}

function makeSession(fields: Partial<E.AdaptiveSettings> = {}): E.AdaptiveSession {
  return {
    id: 'current',
    startedAt: at,
    plan: [],
    steps: [],
    retries: [],
    spent: 0,
    completed: null,
    finished: false,
    nextBreak: 25 * 60,
    settings: { minutes: 5, topic: '', goal: 'balanced', examDate: '', focus: false, ...fields },
  };
}

function mockStorage(): Storage {
  const values = new Map<string, string>();
  return {
    get length() { return values.size; },
    key: index => [...values.keys()][index] ?? null,
    getItem: key => values.get(key) ?? null,
    setItem: (key, value) => { values.set(key, value); },
    removeItem: key => { values.delete(key); },
    clear: () => { values.clear(); },
  };
}

describe('adaptive engine', () => {
  it('persists incorrect high-confidence attempts and schedules retrieval after 10 min', () => {
    const backing = mockStorage();
    const writer = E.makeStore(backing, 'demo');
    const evidence = attempt('a', 0, { correct: false, confidence: 3, cause: E.CAUSES[3] });
    E.record(model, writer, evidence);
    E.record(model, writer, { ...evidence, correct: true });
    const learned = E.build(model, E.makeStore(backing, 'demo').events(), at);
    const state = learned.states.get('word')!;
    expect(state.due).toBe(at + 10 * E.MINUTE);
    expect(state.misconception?.questionId).toBe('production');
    expect(E.level(memory, state)).toBe('再学習が必要');
    expect(learned.history[0]?.cause).toBe(E.CAUSES[3]);
    expect(E.summary(model, learned, state.due! - 1).due).toBe(0);
    expect(E.summary(model, learned, state.due!).due).toBe(1);
  });

  it('narrows spacing on successive misses and ignores same-session corrections for retention', () => {
    const events = [
      attempt('first', 0, { correct: false, sessionId: 'sid' }),
      attempt('tenth', 15 * E.MINUTE, { correct: false, sessionId: 'sid' }),
      attempt('corrected', 16 * E.MINUTE, { sessionId: 'sid' }),
    ];
    const state = E.build(model, events, at + E.DAY).states.get('word')!;
    expect(state.total).toBe(3);
    expect(state.correct).toBe(1);
    expect(state.stability).toBe(0.25);
    expect(state.due).toBe(at + 16 * E.MINUTE + E.DAY);
    expect(state.axes.retention).toBeUndefined();
    expect(state.axes.recall?.correct).toBe(0);
    expect(E.level(memory, state)).toBe('再学習が必要');
  });

  it('tracks spaced recall stability and retention mastery', () => {
    const events = [
      attempt('a', 0),
      attempt('b', E.DAY, { questionId: 'reading' }),
      attempt('c', 9 * E.DAY, { questionId: 'production' }),
    ];
    const first = E.build(model, events, at).states.get('word')!;
    expect(E.level(memory, first)).toBe('習得済み');
    const final = E.build(model, events, at + 9 * E.DAY).states.get('word')!;
    expect(E.level(memory, final)).toBe('長期定着済み');
    expect(final.axes.retention?.correct).toBe(2);
    expect(final.stability).toBeGreaterThan(first.stability);
    expect(E.probability(final, final.memoryAt!)).toBe(1);
    expect(Math.abs(E.probability(final, final.due!)! - 0.85)).toBeLessThan(1e-9);
  });

  it('keeps recognition, hints, and legacy evidence separate from unassisted mastery', () => {
    const events = [
      attempt('a', 0, { questionId: 'recognition' }),
      attempt('b', E.DAY, { hints: 1 }),
      attempt('c', E.DAY, { itemId: 'skill', questionId: 'apply', method: 'legacy' }),
    ];
    const states = E.build(model, events, at + E.DAY).states;
    expect(states.get('word')?.axes.recognition?.correct).toBe(1);
    expect(states.get('word')?.axes.recall?.total).toBe(0);
    expect(E.level(memory, states.get('word'))).toBe('学習済み');
    expect(E.level(skill, states.get('skill'))).toBe('学習済み');
    expect(E.probability(states.get('word'), at + E.DAY)).toBeNull();
  });

  it('schedules prerequisites and retries properly', () => {
    const active = makeSession({ topic: 'skill' });
    const first = E.nextStep(model, E.build(model, [], at), active, at)!;
    expect(first.itemId).toBe('word');
    expect(first.reasons[0]).toMatch(/前提/);
    const evidence = attempt(first.id, 1, { correct: false, method: 'unable', sessionId: active.id });
    E.completeStep(model, active, first, E.eventFor(model, evidence));
    expect(active.retries[0]?.questionId).toBe(first.questionId);
    const second = E.nextStep(model, E.build(model, [evidence], at + 1), active, at + 1)!;
    expect(second.itemId).toBe('skill');
    E.completeStep(model, active, second, null);
    const third = E.nextStep(model, E.build(model, [evidence], at + 2), active, at + 2)!;
    expect(third.retry).toBe(true);
    expect(third.itemId).toBe('word');
  });

  it('handles grading edge cases cleanly', () => {
    expect(E.grade({ id: '1', axis: 'application', type: 'numeric', prompt: '', answer: -0.25, tolerance: 0.001 }, '−０.２５０')).toBe(true);
    expect(E.grade({ id: '2', axis: 'application', type: 'numeric', prompt: '', answer: 0 }, '')).toBe(false);
    expect(E.grade({ id: '3', axis: 'application', type: 'numeric', prompt: '', answer: 2 }, '0x02')).toBe(false);
    expect(E.grade({ id: '4', axis: 'application', type: 'multiple', prompt: '', answer: [2, 0] }, [0, 2])).toBe(true);
    expect(E.grade({ id: '5', axis: 'application', type: 'multiple', prompt: '', answer: [2, 0] }, [0, 0])).toBe(false);
    expect(E.grade({ id: '6', axis: 'application', type: 'boolean', prompt: '', answer: false }, false)).toBe(true);
    expect(E.grade(memory.questions[1]!, 'zi')).toBe(false);
    expect(E.grade(skill.questions[1]!, 'answer')).toBeNull();
  });

  it('falls back safely when storage is unavailable or contains corrupt JSON', () => {
    const broken = mockStorage();
    broken.setItem('adaptive-study:v1:scope:active', '{corrupt json');
    const st = E.makeStore(broken, 'scope');
    expect(st.read('active')).toBeNull();

    const stNull = E.makeStore(null, 'scope');
    expect(stNull.available()).toBe(false);
    E.record(model, stNull, attempt('a', 0));
    expect(stNull.events()).toHaveLength(1);
  });

  it('dynamically adjusts planSession, fading, calibration, and readiness', () => {
    const empty = E.build(model, [], at);
    const transferPlan = E.planSession(model, empty, { minutes: 60, goal: 'transfer' }, at);
    const recallPlan = E.planSession(model, empty, { minutes: 60, goal: 'recall' }, at);
    const byId = (plan: E.SessionPlanPhase[]) => Object.fromEntries(plan.map(p => [p.id, p.seconds]));
    expect(byId(transferPlan).elaboration!).toBeGreaterThan(byId(recallPlan).elaboration!);
    expect(byId(recallPlan).retrieval!).toBeGreaterThan(byId(transferPlan).retrieval!);

    const events = [
      attempt('e1', 0, { correct: false, confidence: 3, cause: E.CAUSES[2] }),
      attempt('e2', 2 * E.DAY, { correct: true, confidence: 1, questionId: 'reading' }),
    ];
    const analysis = E.build(model, events, at + 2 * E.DAY);
    const stats = E.summary(model, analysis, at + 2 * E.DAY);
    expect(stats.misconceptions).toHaveLength(1);
    expect(stats.calibration.overconfident).toBe(1);
    expect(stats.calibration.underconfident).toBe(1);
    expect(E.readiness(model, empty, at).checks).toHaveLength(4);
  });

  it('generates valid parameterized statistics calculation drills', () => {
    const generated = generateDrills(12, 20261128);
    expect(generated).toHaveLength(12);
    for (const item of generated) {
      expect(item.prompt.length).toBeGreaterThan(10);
      expect(Number.isFinite(item.answer)).toBe(true);
      expect(item.tolerance).toBeGreaterThanOrEqual(0);
    }
  });
});
