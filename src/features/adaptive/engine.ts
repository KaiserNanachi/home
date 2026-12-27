import { isPlainRecord, safeJsonParse } from '@/lib/security';

export const DAY = 86_400_000;
export const MINUTE = 60_000;
export const TARGET_RETENTION = 0.85;
const FSRS_FACTOR = (1 - TARGET_RETENTION) / TARGET_RETENTION;

export const AXES = {
  recognition: '認識',
  recall: '自力再現',
  understanding: '原理の説明',
  discrimination: '類似概念の識別',
  application: '定型への適用',
  transfer: '初見への応用',
  retention: '時間をおいた再現',
} as const;

export type AxisKey = keyof typeof AXES;
export type NonRetentionAxis = Exclude<AxisKey, 'retention'>;

export const CAUSES = [
  '知識不足',
  '思い出せなかった',
  '概念を誤認した',
  '類似概念と混同した',
  '前提条件を見落とした',
  '推論を誤った',
  '解法を選び違えた',
  '計算・操作ミス',
  '問題文を読み違えた',
] as const;

export type CauseKey = (typeof CAUSES)[number];

export const CAUSE_GUIDANCE: Record<CauseKey, string> = {
  知識不足: '関連教材と解答例を確認し、まず自分の言葉で要点を1〜2文にまとめてから再挑戦しましょう。',
  思い出せなかった: '検索の失敗は定着のきっかけになります。ヒントや手がかりを思い浮かべながら時間を置いて再度思い出しましょう。',
  概念を誤認した: '「なぜ成立するか（Why）」と「成立しない反例（Counterexample）」を確認して定義を修正しましょう。',
  類似概念と混同した: '混同した概念同士を並べて「何が違うか（Comparison）」を言語化してから再演習しましょう。',
  前提条件を見落とした: '解法を選ぶ前に「どんな条件で成立するか（When）」を最初に確認する習慣をつけましょう。',
  推論を誤った: '途中経過を一段階ずつ言葉にして、飛躍や逆の論理がないか検証しましょう。',
  解法を選び違えた: '問題の構造（データの尺度・独立性・目的など）から手法を選ぶ基準を整理しましょう。',
  '計算・操作ミス': '符号・分母・単位・境界条件など検算ポイントを1つ決めて見直しましょう。',
  問題文を読み違えた: '問われている対象（条件付きか同時か、否定か肯定か等）に印を付けてから回答しましょう。',
};

export const ELABORATION_LENSES = {
  what: 'What：それは何か',
  why: 'Why：なぜ成立するのか',
  how: 'How：どのような仕組みか',
  when: 'When：どんな条件で成立するか',
  counterexample: 'Counterexample：成立しない例は何か',
  comparison: 'Comparison：類似概念と何が違うか',
  application: 'Application：どんな場面で使えるか',
} as const;

export type LensKey = keyof typeof ELABORATION_LENSES;

export const PHASES = {
  retrieval: '既習の検索練習',
  acquisition: '新規知識の獲得',
  elaboration: '自己説明・構造化',
  practice: '応用・交互学習',
  review: '誤答分析・再確認',
} as const;

export type PhaseKey = keyof typeof PHASES;

export const GOALS = {
  balanced: 'バランスよく',
  recall: '定着を優先',
  transfer: '理解・応用を優先',
} as const;

export type GoalKey = keyof typeof GOALS;

export type QuestionType =
  | 'choice'
  | 'multiple'
  | 'boolean'
  | 'numeric'
  | 'short'
  | 'blank'
  | 'cloze'
  | 'flash'
  | 'free'
  | 'explain'
  | 'reason'
  | 'example';

export type ResponseValue = string | boolean | number | number[];
export type AttemptMethod = 'auto' | 'legacy' | 'self' | 'unable';

export interface AdaptiveQuestion {
  id: string;
  type: QuestionType;
  axis: NonRetentionAxis;
  lens?: LensKey;
  prompt: string;
  options?: string[];
  answer: ResponseValue;
  tolerance?: number;
  rubric?: string[];
  hints?: string[];
  feedback?: string;
  seconds?: number;
  check?: (response: ResponseValue) => boolean | null;
}

export interface AdaptiveItem {
  id: string;
  topic: string;
  title: string;
  mapTitle?: string;
  kind: 'memory' | 'skill';
  importance?: number;
  prerequisites?: string[];
  confusables?: string[];
  group?: string;
  scope?: string;
  example?: string;
  reference?: string;
  questions: AdaptiveQuestion[];
}

export interface AdaptiveTopic {
  id: string;
  title: string;
}

export interface AdaptiveEvidenceInput {
  id: string;
  itemId: string;
  questionId: string;
  at: number;
  correct: boolean;
  response?: unknown;
  sessionId?: string | null;
  method?: AttemptMethod;
  hints?: number;
  seconds?: number | null;
  confidence?: number | null;
  cause?: string | null;
}

export interface AdaptiveCourse {
  id: string;
  title: string;
  description?: string;
  getScope?: () => string;
  topics: AdaptiveTopic[];
  items: AdaptiveItem[];
  legacy?: AdaptiveEvidenceInput[];
}

export interface AttemptEvent {
  id: string;
  itemId: string;
  questionId: string;
  at: number;
  axis: NonRetentionAxis;
  correct: boolean;
  generated: boolean;
  sessionId: string | null;
  method: AttemptMethod;
  response: ResponseValue;
  hints: number;
  seconds: number | null;
  confidence: 1 | 2 | 3 | null;
  cause: CauseKey | null;
}

export interface EnrichedEvent extends AttemptEvent {
  firstSeen: boolean;
  delayed: boolean;
  qualified: boolean;
  rating: 1 | 2 | 3 | 4;
}

export interface RateSummary {
  correct: number;
  total: number;
  self: number;
}

export interface MisconceptionRecord {
  at: number;
  questionId: string;
  cause: CauseKey | null;
}

export interface ItemState {
  total: number;
  correct: number;
  lapses: number;
  streak: number;
  last: number | null;
  due: number | null;
  difficulty: number;
  stability: number;
  memoryAt: number | null;
  needsReview: boolean;
  failureAt: number | null;
  misconception: MisconceptionRecord | null;
  misconceptions: Map<string, MisconceptionRecord>;
  lastDelayedSuccess: number | null;
  lastWeekSuccess: number | null;
  axes: Partial<Record<AxisKey, RateSummary>>;
  exposures: Partial<Record<AxisKey, number>>;
  sessions: Set<string>;
  byQuestion: Map<string, { event: AttemptEvent; count: number }>;
  retention: [RateSummary, RateSummary, RateSummary, RateSummary];
}

export interface AdaptiveAnalysis {
  states: Map<string, ItemState>;
  history: EnrichedEvent[];
}

export interface AdaptiveSettings {
  minutes: number;
  goal: GoalKey;
  topic: string;
  examDate: string;
  focus: boolean;
}

export interface SessionPlanPhase {
  id: PhaseKey;
  label: string;
  seconds: number;
  start: number;
  end: number;
  ratio: number;
}

export interface SessionStep {
  id: string;
  itemId: string;
  questionId: string;
  reasons: string[];
  retry: boolean;
  pretest?: boolean;
  phase: PhaseKey | null;
  openedAt: number;
}

export interface RetryEntry {
  itemId: string;
  questionId: string;
  after: number;
}

export interface AdaptiveSession {
  id: string;
  startedAt: number;
  settings: AdaptiveSettings;
  plan: SessionPlanPhase[];
  steps: SessionStep[];
  retries: RetryEntry[];
  spent: number;
  completed: string | null;
  finished: number | false;
  nextBreak: number;
  break?: boolean;
}

export interface DraftRecord {
  response?: ResponseValue | null;
  confidence?: number;
  hints?: number;
  seconds?: number;
  review?: boolean;
}

export interface CompiledModel {
  course: AdaptiveCourse;
  items: Map<string, AdaptiveItem>;
  questions: Map<string, { item: AdaptiveItem; question: AdaptiveQuestion }>;
  downstream: Map<string, number>;
  available: () => AdaptiveItem[];
}

export interface AdaptiveStore {
  read: <T = unknown>(key: string) => T | null;
  write: (key: string, value: unknown) => void;
  events: () => AdaptiveEvidenceInput[];
  available: () => boolean;
}

export type MasteryStatus = '未学習' | '学習済み' | '再学習が必要' | '習得済み' | '長期定着済み';

export const clamp = (value: number, low: number, high: number): number =>
  Math.min(high, Math.max(low, value));

const independent = (event: AttemptEvent): boolean =>
  !event.hints && event.method !== 'legacy' && event.axis !== 'recognition';

const retentionEligible = (event: AttemptEvent): boolean =>
  independent(event) && event.generated && event.axis === 'recall';

const makeRate = (): RateSummary => ({ correct: 0, total: 0, self: 0 });

const addRate = (summary: RateSummary, event: AttemptEvent): void => {
  summary.total++;
  summary.correct += Number(event.correct);
  summary.self += Number(event.method === 'self');
};

export const probability = (state: ItemState | undefined, now: number): number | null => {
  if (!state || state.memoryAt == null) return null;
  return Math.pow(1 + (FSRS_FACTOR * Math.max(0, now - state.memoryAt)) / (DAY * state.stability), -1);
};

export function compile(course: AdaptiveCourse): CompiledModel {
  const items = new Map(course.items.map(item => [item.id, item]));
  if (items.size !== course.items.length) {
    throw new Error('学習項目 ID が重複しています。');
  }
  const questions = new Map<string, { item: AdaptiveItem; question: AdaptiveQuestion }>();
  const downstream = new Map<string, number>();
  for (const item of course.items) {
    for (const prerequisite of item.prerequisites ?? []) {
      if (!items.has(prerequisite)) {
        throw new Error('前提項目が存在しません。 ' + prerequisite);
      }
      downstream.set(prerequisite, (downstream.get(prerequisite) ?? 0) + 1);
    }
    for (const question of item.questions) {
      if (questions.has(question.id)) {
        throw new Error('問題 ID が重複しています。 ' + question.id);
      }
      questions.set(question.id, { item, question });
    }
  }
  const available = (): AdaptiveItem[] => {
    if (!course.getScope) return course.items;
    const scope = course.getScope();
    return course.items.filter(item => !item.scope || item.scope === scope);
  };
  return { course, items, questions, downstream, available };
}

export function makeStore(storage: Storage | null | undefined, subject: string): AdaptiveStore {
  const base = 'adaptive-study:v1:' + subject + ':';
  const cache = new Map<string, unknown>();
  let failed = !storage;

  function read<T = unknown>(key: string): T | null {
    if (cache.has(key)) return (cache.get(key) as T) ?? null;
    try {
      const raw = storage?.getItem(base + key);
      if (raw == null) return null;
      return safeJsonParse<T>(raw);
    } catch {
      failed = true;
      return null;
    }
  }

  function write(key: string, value: unknown): void {
    try {
      if (!storage) throw new Error('Storage unavailable');
      if (value === null) storage.removeItem(base + key);
      else storage.setItem(base + key, JSON.stringify(value));
      cache.delete(key);
    } catch {
      cache.set(key, value);
      failed = true;
    }
  }

  function events(): AdaptiveEvidenceInput[] {
    const keys = new Set<string>(cache.keys());
    try {
      for (let index = 0; index < (storage?.length ?? 0); index++) {
        const key = storage?.key(index);
        if (key?.startsWith(base + 'attempt:')) keys.add(key.slice(base.length));
      }
    } catch {
      failed = true;
    }
    const list: AdaptiveEvidenceInput[] = [];
    for (const key of keys) {
      if (!key.startsWith('attempt:')) continue;
      const val = read<unknown>(key);
      if (isPlainRecord(val)) {
        list.push(val as unknown as AdaptiveEvidenceInput);
      }
    }
    return list;
  }

  return { read, write, events, available: () => !failed };
}

function isCauseKey(value: unknown): value is CauseKey {
  return typeof value === 'string' && (CAUSES as readonly string[]).includes(value);
}

function sanitizeResponse(value: unknown): ResponseValue {
  if (typeof value === 'string' || typeof value === 'boolean') return value;
  if (typeof value === 'number' && Number.isFinite(value)) return value;
  if (Array.isArray(value) && value.every(v => typeof v === 'number' && Number.isInteger(v))) {
    return value;
  }
  return '';
}

export function eventFor(model: CompiledModel, input: Partial<AdaptiveEvidenceInput> | null | undefined): AttemptEvent | null {
  if (!input || typeof input !== 'object') return null;
  if (typeof input.questionId !== 'string') return null;
  const entry = model.questions.get(input.questionId);
  if (
    !entry ||
    entry.item.id !== input.itemId ||
    typeof input.correct !== 'boolean' ||
    typeof input.id !== 'string' ||
    !input.id ||
    typeof input.at !== 'number' ||
    !Number.isFinite(input.at) ||
    input.at < 0 ||
    input.at > 8_640_000_000_000_000
  ) {
    return null;
  }
  const method: AttemptMethod =
    input.method === 'legacy' || input.method === 'self' || input.method === 'unable'
      ? input.method
      : 'auto';
  const confidence: 1 | 2 | 3 | null =
    input.confidence === 1 || input.confidence === 2 || input.confidence === 3
      ? input.confidence
      : null;

  return {
    id: input.id,
    itemId: input.itemId,
    questionId: input.questionId,
    at: input.at,
    axis: entry.question.axis,
    correct: input.correct,
    generated: !['choice', 'multiple', 'boolean'].includes(entry.question.type),
    sessionId: typeof input.sessionId === 'string' ? input.sessionId : null,
    method,
    response: sanitizeResponse(input.response),
    hints: clamp(Math.floor(Number(input.hints) || 0), 0, 20),
    seconds: typeof input.seconds === 'number' && Number.isFinite(input.seconds) ? Math.max(0, input.seconds) : null,
    confidence,
    cause: !input.correct && isCauseKey(input.cause) ? input.cause : null,
  };
}

export function record(
  model: CompiledModel,
  store: AdaptiveStore,
  input: AdaptiveEvidenceInput
): AttemptEvent | null {
  const event = eventFor(model, input);
  if (!event) return null;
  const key = 'attempt:' + event.id;
  const previous = store.read<AttemptEvent>(key);
  if (previous) return previous;
  store.write(key, event);
  return event;
}

function inferRating(event: AttemptEvent): 1 | 2 | 3 | 4 {
  if (!event.correct) return 1;
  if (event.hints > 0 || event.confidence === 1) return 2;
  if (event.confidence === 3 && (event.seconds == null || event.seconds <= 30)) return 4;
  return 3;
}

interface UpdateCtx {
  isIndependent: boolean;
  gap: number | null;
  sameSession: boolean;
  axisSession: boolean;
  firstSeen: boolean;
  qualified: boolean;
  previousAxisExposure: number | undefined;
  delayed: boolean;
  rating: 1 | 2 | 3 | 4;
  lastFailure: number | null;
  weakness: MisconceptionRecord | null;
}

function recordAxisAndRetention(state: ItemState, event: AttemptEvent, ctx: UpdateCtx): void {
  const stat = (state.axes[event.axis] ??= makeRate());
  if (!ctx.axisSession && (ctx.isIndependent || event.axis === 'recognition')) {
    if (event.axis !== 'transfer' || ctx.firstSeen) addRate(stat, event);
  }
  if (ctx.delayed && ctx.previousAxisExposure != null) {
    addRate((state.axes.retention ??= makeRate()), event);
    const retentionGap = (event.at - ctx.previousAxisExposure) / DAY;
    const bucket = retentionGap < 3 ? 0 : retentionGap < 7 ? 1 : retentionGap < 30 ? 2 : 3;
    addRate(state.retention[bucket], event);
    if (event.correct) {
      state.lastDelayedSuccess = event.at;
      if (retentionGap >= 7) state.lastWeekSuccess = event.at;
    }
  }
}

function applyFailure(state: ItemState, event: AttemptEvent): void {
  state.failureAt = event.at;
  state.needsReview = true;
  state.difficulty = clamp(state.difficulty + (event.confidence === 3 ? 0.9 : 0.55), 1, 10);
  state.stability = clamp(state.stability * 0.55, 0.25, 365);
  if (event.confidence === 3) {
    const recordEntry: MisconceptionRecord = {
      at: event.at,
      questionId: event.questionId,
      cause: event.cause,
    };
    state.misconception = recordEntry;
    state.misconceptions.set(event.questionId, recordEntry);
  }
  state.due = event.at + 10 * MINUTE;
}

function applyQualifiedSuccess(
  state: ItemState,
  event: AttemptEvent,
  item: AdaptiveItem,
  ctx: UpdateCtx
): void {
  const retrievability =
    state.memoryAt != null
      ? (probability(state, event.at) ?? TARGET_RETENTION)
      : ctx.gap != null
        ? Math.pow(1 + (FSRS_FACTOR * ctx.gap) / Math.max(0.25, state.stability), -1)
        : TARGET_RETENTION;
  const gradeFactor = ctx.rating === 2 ? 0.72 : ctx.rating === 4 ? 1.25 : 1;
  const spacingGain = Math.exp(1.25 * (1 - retrievability)) - 1;
  const growth =
    1 +
    (0.28 + (10 - state.difficulty) * 0.11 + spacingGain * 1.45) *
      Math.pow(Math.max(0.5, state.stability), -0.18) *
      gradeFactor;
  const spaced = state.memoryAt === null || event.at - state.memoryAt >= 20 * 60 * MINUTE;
  if (spaced) {
    state.stability = clamp(Math.max(1, state.stability * growth), 1, 365);
    const deltaD = ctx.rating === 2 ? 0.2 : ctx.rating === 4 ? -0.45 : -0.2;
    state.difficulty = clamp(state.difficulty + deltaD, 1, 10);
  }
  if (item.kind === 'memory' && event.axis === 'recall' && spaced) state.memoryAt = event.at;
  if (ctx.lastFailure === null || event.at - ctx.lastFailure >= DAY) state.needsReview = false;
  const tracked = state.misconceptions.get(event.questionId);
  if (tracked && event.at - tracked.at >= DAY) {
    state.misconceptions.delete(event.questionId);
  }
  if (ctx.weakness && event.questionId === ctx.weakness.questionId && event.at - ctx.weakness.at >= DAY) {
    const remaining = [...state.misconceptions.values()].sort((a, b) => b.at - a.at);
    state.misconception = remaining[0] ?? null;
  }
  const days = item.kind === 'skill' ? Math.min(state.stability, 30) : state.stability;
  const interval = state.needsReview ? DAY : days * DAY;
  state.due = event.at + interval;
}

function updateState(state: ItemState, event: AttemptEvent, item: AdaptiveItem) {
  const isIndependent = independent(event);
  const gap = state.last == null ? null : Math.max(0, (event.at - state.last) / DAY);
  const sameSession = Boolean(event.sessionId && state.sessions.has(event.sessionId));
  const axisSession = Boolean(event.sessionId && state.sessions.has(event.sessionId + ':' + event.axis));
  const previous = state.byQuestion.get(event.questionId);
  const firstSeen = !previous;
  const qualified = isIndependent && !sameSession;
  const previousAxisExposure = state.exposures[event.axis];
  const delayed =
    retentionEligible(event) &&
    qualified &&
    previousAxisExposure != null &&
    event.at - previousAxisExposure >= DAY;
  const rating = inferRating(event);
  const ctx: UpdateCtx = {
    isIndependent,
    gap,
    sameSession,
    axisSession,
    firstSeen,
    qualified,
    previousAxisExposure,
    delayed,
    rating,
    lastFailure: state.failureAt,
    weakness: state.misconception,
  };
  recordAxisAndRetention(state, event, ctx);
  state.total++;
  state.correct += Number(event.correct);
  state.lapses += Number(!event.correct);
  state.streak = event.correct ? state.streak + 1 : 0;
  if (!event.correct) {
    applyFailure(state, event);
  } else if (qualified) {
    applyQualifiedSuccess(state, event, item, ctx);
  } else if (!state.due || (sameSession && isIndependent && state.needsReview)) {
    state.due = event.at + DAY;
  }
  state.last = event.at;
  state.exposures[event.axis] = event.at;
  state.byQuestion.set(event.questionId, { event, count: (previous?.count ?? 0) + 1 });
  if (event.sessionId) {
    state.sessions.add(event.sessionId);
    state.sessions.add(event.sessionId + ':' + event.axis);
  }
  return { firstSeen, delayed, qualified, rating };
}

export function build(
  model: CompiledModel,
  stored: readonly AdaptiveEvidenceInput[],
  now: number = Date.now()
): AdaptiveAnalysis {
  const visible = new Set(model.available().map(item => item.id));
  const states = new Map<string, ItemState>();
  const history: EnrichedEvent[] = [];
  const sorted = [...stored].sort(
    (a, b) => (a.at ?? 0) - (b.at ?? 0) || String(a.id ?? '').localeCompare(String(b.id ?? ''))
  );
  for (const input of sorted) {
    const event = eventFor(model, input);
    if (!event || !visible.has(event.itemId) || event.at > now) continue;
    const existing = states.get(event.itemId);
    const state: ItemState = existing ?? {
      total: 0,
      correct: 0,
      lapses: 0,
      streak: 0,
      last: null,
      due: null,
      difficulty: 5,
      stability: 0.5,
      memoryAt: null,
      needsReview: false,
      failureAt: null,
      misconception: null,
      misconceptions: new Map(),
      lastDelayedSuccess: null,
      lastWeekSuccess: null,
      axes: {},
      exposures: {},
      sessions: new Set(),
      byQuestion: new Map(),
      retention: [makeRate(), makeRate(), makeRate(), makeRate()],
    };
    const item = model.items.get(event.itemId)!;
    history.push({ ...event, ...updateState(state, event, item) });
    states.set(event.itemId, state);
  }
  return { states, history };
}

export function level(item: AdaptiveItem, state: ItemState | undefined): MasteryStatus {
  if (!state) return '未学習';
  if (state.needsReview) return '再学習が必要';
  const successful = (axis: AxisKey) => (state.axes[axis]?.correct ?? 0) > 0;
  const learned =
    item.kind === 'memory'
      ? successful('recall')
      : (successful('understanding') || successful('discrimination')) &&
        (successful('application') || successful('transfer'));
  if (
    learned &&
    (state.axes.retention?.correct ?? 0) >= 2 &&
    state.lastWeekSuccess !== null &&
    state.lastWeekSuccess >= (state.failureAt ?? 0)
  ) {
    return '長期定着済み';
  }
  return learned ? '習得済み' : '学習済み';
}

export function fadingLevel(item: AdaptiveItem, state: ItemState | undefined): 'worked' | 'faded' | 'independent' {
  const status = level(item, state);
  if (status === '未学習' || status === '再学習が必要' || !state?.correct) return 'worked';
  if (status === '習得済み' || status === '長期定着済み') return 'independent';
  return 'faded';
}

export function planSession(
  model: CompiledModel,
  analysis: AdaptiveAnalysis,
  settings: Partial<AdaptiveSettings>,
  now: number = Date.now()
): SessionPlanPhase[] {
  const stats = summary(model, analysis, now);
  const totalSeconds = clamp(Number(settings?.minutes) || 15, 5, 90) * 60;
  const weights: Record<PhaseKey, number> = {
    retrieval: 0.15,
    acquisition: 0.25,
    elaboration: 0.15,
    practice: 0.3,
    review: 0.15,
  };
  if (stats.due === 0 && stats.relearn === 0) {
    weights.retrieval = 0.05;
    weights.review = 0.1;
    weights.acquisition += 0.1;
    weights.elaboration += 0.05;
  } else if (stats.due >= 10) {
    weights.retrieval += 0.1;
    weights.acquisition = Math.max(0.1, weights.acquisition - 0.1);
  }
  if (stats.fresh === 0) {
    weights.practice += weights.acquisition * 0.5;
    weights.retrieval += weights.acquisition * 0.5;
    weights.acquisition = 0;
  }
  if (settings?.goal === 'recall') {
    weights.retrieval += 0.1;
    weights.review += 0.05;
    weights.practice = Math.max(0.15, weights.practice - 0.1);
    weights.elaboration = Math.max(0.1, weights.elaboration - 0.05);
  } else if (settings?.goal === 'transfer') {
    weights.elaboration += 0.08;
    weights.practice += 0.07;
    weights.retrieval = Math.max(0.08, weights.retrieval - 0.08);
    weights.acquisition = Math.max(0.12, weights.acquisition - 0.07);
  }
  const sum = Object.values(weights).reduce((a, b) => a + b, 0) || 1;
  let cursor = 0;
  return (Object.entries(weights) as [PhaseKey, number][])
    .filter(([, weight]) => weight > 0)
    .map(([id, weight]) => {
      const ratio = weight / sum;
      const seconds = Math.round(totalSeconds * ratio);
      const phase: SessionPlanPhase = {
        id,
        label: PHASES[id],
        seconds,
        start: cursor,
        end: cursor + seconds,
        ratio,
      };
      cursor += seconds;
      return phase;
    });
}

export function currentPhase(session: Pick<AdaptiveSession, 'plan' | 'spent'>): SessionPlanPhase | null {
  if (!Array.isArray(session.plan) || !session.plan.length) return null;
  const spent = session.spent || 0;
  return session.plan.find(phase => spent < phase.end) ?? session.plan[session.plan.length - 1] ?? null;
}

function isConfusable(item: AdaptiveItem | undefined, other: AdaptiveItem | undefined): boolean {
  if (!item || !other || item.id === other.id) return false;
  return Boolean(item.confusables?.includes(other.id) || other.confusables?.includes(item.id));
}

const estimatedSeconds = (question: AdaptiveQuestion): number =>
  question.seconds ?? (question.rubric?.length ? 105 : 45);

const fits = (
  session: Pick<AdaptiveSession, 'steps' | 'spent' | 'settings'>,
  question: AdaptiveQuestion
): boolean => !session.steps.length || session.spent + estimatedSeconds(question) <= session.settings.minutes * 60;

function collectPool(
  available: AdaptiveItem[],
  states: Map<string, ItemState>,
  session: Pick<AdaptiveSession, 'steps' | 'settings'>,
  now: number
) {
  const seen = new Set(session.steps.map(step => step.itemId));
  const overdue: AdaptiveItem[] = [];
  const fresh: AdaptiveItem[] = [];
  const weak: AdaptiveItem[] = [];
  const target = available.some(item => item.topic === session.settings.topic) ? session.settings.topic : '';
  for (const item of available) {
    if (!item.questions.length || seen.has(item.id) || (target && item.topic !== target)) continue;
    const state = states.get(item.id);
    if (state && state.due != null && state.due <= now) overdue.push(item);
    else if (!state) fresh.push(item);
    else if (state.misconception && now - state.misconception.at >= 20 * 60 * MINUTE) weak.push(item);
  }
  return { pool: overdue.length ? overdue : weak.length ? weak : fresh, seen };
}

function resolvePrerequisite(
  original: AdaptiveItem,
  model: CompiledModel,
  states: Map<string, ItemState>,
  visible: Set<string>,
  seen: Set<string>,
  now: number
): AdaptiveItem {
  const missing = (item: AdaptiveItem) =>
    (item.prerequisites ?? []).filter(id => {
      if (!visible.has(id) || seen.has(id)) return false;
      const st = states.get(id);
      if (!st) return true;
      const target = model.items.get(id);
      return (
        st.due != null &&
        st.due <= now &&
        target != null &&
        !['習得済み', '長期定着済み'].includes(level(target, st))
      );
    });
  let item = original;
  const chain = new Set([item.id]);
  while (item !== original || !states.has(original.id)) {
    const dependency = missing(item).find(id => !chain.has(id) && (model.items.get(id)?.questions.length ?? 0) > 0);
    if (!dependency) break;
    chain.add(dependency);
    item = model.items.get(dependency)!;
  }
  return item;
}

function scoreCandidateItem(
  item: AdaptiveItem,
  original: AdaptiveItem,
  model: CompiledModel,
  states: Map<string, ItemState>,
  session: Pick<AdaptiveSession, 'steps' | 'settings'>,
  phase: SessionPlanPhase | null,
  deadline: number,
  now: number
) {
  const last = session.steps[session.steps.length - 1];
  const state = states.get(item.id);
  const risk = probability(state, now);
  const lastItem = last ? model.items.get(last.itemId) : undefined;
  const lastState = lastItem ? states.get(lastItem.id) : undefined;
  const related = Boolean(item.group && item.group === lastItem?.group);
  const confusable = isConfusable(item, lastItem);
  const lastFamiliar = Boolean(lastState?.axes.recall?.correct || lastState?.axes.application?.correct);
  const itemFamiliar = Boolean(state?.axes.recall?.correct || state?.axes.application?.correct);
  let score = (item.importance ?? 1) * 4 + Math.min(5, model.downstream.get(item.id) ?? 0) * 2;
  const reasons: string[] = [];
  if (original !== item) reasons.push(original.title + 'の前提を確認');
  if (!state) reasons.push('事前知識の確認');
  if (state?.due != null && state.due <= now) {
    score += 40 + clamp((now - state.due) / DAY, 0, 20);
    reasons.push('復習期限');
  }
  if (risk !== null) {
    score += (1 - risk) * 15;
    if (risk < 0.8) reasons.push('想起確率の推定値が低い');
  }
  if (state?.needsReview) {
    score += 15 + Math.min(10, state.total - state.correct);
    reasons.push('誤答の再学習');
  }
  if (state?.misconception) {
    score += 35;
    reasons.push('確信度の高い誤答（優先修正）');
  }
  if (deadline >= now - DAY && deadline - now < 21 * DAY) {
    score += (item.importance ?? 1) * (deadline - now < 7 * DAY ? 4 : 2);
    reasons.push('試験日が近い');
  }
  if (session.settings.goal === 'transfer' && item.kind === 'skill') {
    score += 12;
    reasons.push('理解・応用を優先');
  }
  if (session.settings.goal === 'recall' && item.kind === 'memory') {
    score += 12;
    reasons.push('定着を優先');
  }
  if (confusable && lastFamiliar && itemFamiliar) {
    score += 14;
    reasons.push('類似概念を交互に識別');
  } else if (related && lastFamiliar && itemFamiliar) {
    score += 9;
    reasons.push('混同しやすい項目を識別');
  } else if (related && !state && !lastState?.axes.recall?.correct) {
    score += 5;
    reasons.push('同じテーマの基礎を集中的に練習');
  }
  if (phase) {
    if (phase.id === 'elaboration' && state && item.questions.some(q => ['understanding', 'discrimination'].includes(q.axis))) {
      score += 5;
    } else if (phase.id === 'practice' && state && item.questions.some(q => ['application', 'transfer'].includes(q.axis))) {
      score += 5;
    }
  }
  return { item, score, reasons };
}

function rankQuestion(
  question: AdaptiveQuestion,
  item: AdaptiveItem,
  state: ItemState | undefined,
  session: Pick<AdaptiveSession, 'settings'>,
  phase: SessionPlanPhase | null,
  lastQuestion: AdaptiveQuestion | undefined,
  now: number
): number {
  const evidence = state?.byQuestion.get(question.id);
  let score = evidence ? -evidence.count * 2 : 8;
  if (evidence && !evidence.event.correct) score += 20;
  if (state?.misconception?.questionId === question.id) score += 40;
  if (!state) {
    score += question.axis === 'recall' ? 25 : ['application', 'recognition'].includes(question.axis) ? 5 : -15;
  }
  if (state && !state.axes.recall?.correct && question.axis === 'recall') score += 12;
  if (state?.axes.recall?.correct && state.due != null && state.due <= now && item.kind === 'memory' && question.axis === 'recall') {
    score += 12;
  }
  if (session.settings.goal === 'transfer' && state && ['understanding', 'transfer', 'discrimination'].includes(question.axis)) {
    score += 8;
  }
  if (phase?.id === 'elaboration' && state && ['understanding', 'discrimination'].includes(question.axis)) score += 6;
  if (phase?.id === 'practice' && state && ['application', 'transfer'].includes(question.axis)) score += 6;
  if (phase?.id === 'retrieval' && state && question.axis === 'recall') score += 5;
  if (
    state &&
    question.axis === 'recall' &&
    state.exposures.recall != null &&
    now - state.exposures.recall >= Math.min(state.stability, 14) * DAY
  ) {
    score += 7;
  }
  if (question.type !== lastQuestion?.type) score += 2;
  if (question.axis === 'recognition') score -= 10;
  return score;
}

type CandidateResult = {
  itemId: string;
  questionId: string;
  reasons: string[];
  retry: boolean;
  pretest?: boolean;
  phase: PhaseKey | null;
};

function choose(
  model: CompiledModel,
  states: Map<string, ItemState>,
  session: Pick<AdaptiveSession, 'steps' | 'spent' | 'settings' | 'plan'>,
  now: number
): CandidateResult | null {
  const available = model.available();
  const visible = new Set(available.map(item => item.id));
  const last = session.steps[session.steps.length - 1];
  const phase = currentPhase(session);
  const deadline = session.settings.examDate ? Date.parse(session.settings.examDate + 'T00:00:00') : NaN;
  const { pool, seen } = collectPool(available, states, session, now);
  const ranked = new Map<string, ReturnType<typeof scoreCandidateItem>>();
  for (const original of pool) {
    const item = resolvePrerequisite(original, model, states, visible, seen, now);
    const entry = scoreCandidateItem(item, original, model, states, session, phase, deadline, now);
    const prev = ranked.get(item.id);
    if (!prev || prev.score < entry.score) ranked.set(item.id, entry);
  }
  const candidates = [...ranked.values()].sort((a, b) => b.score - a.score);
  const lastQuestion = last ? model.questions.get(last.questionId)?.question : undefined;
  for (const { item, reasons } of candidates) {
    const state = states.get(item.id);
    const question = [...item.questions]
      .sort(
        (a, b) =>
          rankQuestion(b, item, state, session, phase, lastQuestion, now) -
          rankQuestion(a, item, state, session, phase, lastQuestion, now)
      )
      .find(candidate => fits(session, candidate));
    if (question) {
      return {
        itemId: item.id,
        questionId: question.id,
        reasons,
        retry: false,
        pretest: !state,
        phase: phase?.id ?? null,
      };
    }
  }
  return null;
}

export function previewNextStep(
  model: CompiledModel,
  analysis: AdaptiveAnalysis,
  settings: AdaptiveSettings,
  plan: SessionPlanPhase[],
  now: number = Date.now()
): CandidateResult | null {
  return choose(model, analysis.states, { settings, plan, steps: [], spent: 0 }, now);
}

export function nextStep(
  model: CompiledModel,
  analysis: AdaptiveAnalysis,
  session: AdaptiveSession,
  now: number = Date.now()
): SessionStep | null {
  if (session.finished) return null;
  if (!Array.isArray(session.plan)) {
    session.plan = planSession(model, analysis, session.settings, now);
  }
  const active = new Set(model.available().map(item => item.id));
  const last = session.steps[session.steps.length - 1];
  const retryStep = (force: boolean): CandidateResult | null => {
    const retry = session.retries.find(entry => {
      const q = model.questions.get(entry.questionId)?.question;
      return (
        active.has(entry.itemId) &&
        q != null &&
        (force || entry.after <= session.steps.length) &&
        fits(session, q)
      );
    });
    if (!retry) return null;
    session.retries = session.retries.filter(entry => entry !== retry);
    return {
      itemId: retry.itemId,
      questionId: retry.questionId,
      reasons: ['訂正後の再検索'],
      retry: true,
      phase: 'review',
    };
  };
  const followUp = (): CandidateResult | null => {
    if (!last?.pretest || last.retry) return null;
    const item = model.items.get(last.itemId);
    if (!item || !active.has(item.id)) return null;
    const base = model.questions.get(last.questionId)?.question;
    const event = analysis.history.find(entry => entry.id === last.id);
    if (!base || !event?.correct || event.hints) return null;
    const axes: AxisKey[] = item.kind === 'skill' ? ['understanding', 'discrimination', 'application'] : ['application'];
    const question = item.questions.find(
      candidate => candidate.axis !== base.axis && axes.includes(candidate.axis) && fits(session, candidate)
    );
    if (!question) return null;
    return {
      itemId: item.id,
      questionId: question.id,
      reasons: ['事前問題を通過した項目を別の観点から確認'],
      retry: false,
      phase: 'elaboration',
    };
  };
  const primary = retryStep(false) ?? followUp() ?? choose(model, analysis.states, session, now) ?? retryStep(true);
  if (!primary) return null;
  const step: SessionStep = {
    ...primary,
    id: session.id + ':' + session.steps.length,
    openedAt: now,
  };
  session.steps.push(step);
  return step;
}

export function completeStep(
  model: CompiledModel,
  session: AdaptiveSession,
  step: SessionStep,
  event: AttemptEvent | null | undefined
): void {
  if (session.steps[session.steps.length - 1]?.id !== step.id || session.completed === step.id) return;
  const question = model.questions.get(step.questionId)?.question;
  session.completed = step.id;
  if (!question) return;
  session.spent += Math.max(estimatedSeconds(question), Math.min(600, event?.seconds ?? 0));
  if ((!event || !event.correct || event.hints > 0) && !step.retry) {
    session.retries.push({
      itemId: step.itemId,
      questionId: step.questionId,
      after: session.steps.length + 2,
    });
  }
}

const normalise = (value: unknown): string =>
  String(value ?? '')
    .normalize('NFKC')
    .trim()
    .replace(/\s+/g, ' ')
    .toLocaleLowerCase();

export function grade(question: AdaptiveQuestion, response: ResponseValue): boolean | null {
  if (question.check) return question.check(response);
  if (question.rubric?.length) return null;
  if (question.type === 'choice' || question.type === 'boolean') return response === question.answer;
  if (question.type === 'multiple') {
    if (!Array.isArray(response) || !Array.isArray(question.answer)) return false;
    return response.length === question.answer.length && question.answer.every(idx => response.includes(idx));
  }
  if (question.type === 'numeric') {
    const text = normalise(response).replace(/−/g, '-');
    if (!/^[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?$/i.test(text)) return false;
    return Math.abs(Number(text) - Number(question.answer)) <= (question.tolerance ?? 1e-8);
  }
  const expected = Array.isArray(question.answer) ? question.answer : [question.answer];
  return expected.some(answer => normalise(response) === normalise(answer));
}

export interface CalibrationSummary {
  rated: number;
  highTotal: number;
  overconfident: number;
  lowTotal: number;
  underconfident: number;
  brier: number | null;
}

export function calibration(events: readonly EnrichedEvent[]): CalibrationSummary {
  const rated = events.filter(event => event.confidence != null);
  const high = rated.filter(event => event.confidence === 3);
  const low = rated.filter(event => event.confidence === 1);
  const overconfident = high.filter(event => !event.correct).length;
  const underconfident = low.filter(event => event.correct).length;
  const expected: Record<1 | 2 | 3, number> = { 1: 0.33, 2: 0.67, 3: 0.95 };
  const brier = rated.length
    ? rated.reduce((sum, event) => sum + Math.pow(expected[event.confidence!] - Number(event.correct), 2), 0) / rated.length
    : null;
  return {
    rated: rated.length,
    highTotal: high.length,
    overconfident,
    lowTotal: low.length,
    underconfident,
    brier,
  };
}

export interface ReadinessCheck {
  id: string;
  label: string;
  met: boolean;
  target: string;
  value: string;
}

export interface ReadinessSummary {
  checks: ReadinessCheck[];
  priorities: Array<{ itemId: string; topic: string; title: string; status: MasteryStatus; urgency: number }>;
  metCount: number;
}

export function readiness(
  model: CompiledModel,
  analysis: AdaptiveAnalysis,
  now: number = Date.now()
): ReadinessSummary {
  const items = model.available();
  const { states, history } = analysis;
  const native = history.filter(event => event.method !== 'legacy');
  const learned = items.filter(item => ['習得済み', '長期定着済み'].includes(level(item, states.get(item.id)))).length;
  const coverageRatio = items.length ? learned / items.length : 0;
  const initial = native.filter(event => event.firstSeen && !event.hints && event.generated);
  const initialCorrect = initial.filter(event => event.correct).length;
  const initialRatio = initial.length ? initialCorrect / initial.length : null;
  let delayedTotal = 0;
  let delayedCorrect = 0;
  for (const state of states.values()) {
    delayedTotal += state.retention[2].total + state.retention[3].total;
    delayedCorrect += state.retention[2].correct + state.retention[3].correct;
  }
  const delayedRatio = delayedTotal ? delayedCorrect / delayedTotal : null;
  let misconceptionCount = 0;
  for (const item of items) misconceptionCount += states.get(item.id)?.misconceptions.size ?? 0;
  const priorities = items
    .filter(item => !['習得済み', '長期定着済み'].includes(level(item, states.get(item.id))))
    .map(item => {
      const state = states.get(item.id);
      let urgency = (item.importance ?? 1) * 3 + Math.min(5, model.downstream.get(item.id) ?? 0) * 2;
      if (state?.misconception) urgency += 40;
      if (state?.needsReview) urgency += 25;
      if (state?.due != null && state.due <= now) urgency += 15;
      return {
        itemId: item.id,
        topic: item.topic,
        title: item.mapTitle ?? item.title,
        status: level(item, state),
        urgency,
      };
    })
    .sort((a, b) => b.urgency - a.urgency)
    .slice(0, 3);
  const checks: ReadinessCheck[] = [
    {
      id: 'coverage',
      label: '範囲網羅（習得・長期定着）',
      met: coverageRatio >= 0.8 && items.length > 0,
      target: '80%以上',
      value: `${learned}/${items.length}（${Math.round(coverageRatio * 100)}%）`,
    },
    {
      id: 'firstSeen',
      label: '初見・自力正答率',
      met: initial.length >= 10 && initialRatio !== null && initialRatio >= 0.65,
      target: '65%以上（10問以上）',
      value: initial.length
        ? `${initialCorrect}/${initial.length}（${Math.round((initialRatio ?? 0) * 100)}%）`
        : '未測定',
    },
    {
      id: 'delayed',
      label: '7日以上の長期再現率',
      met: delayedTotal >= 5 && delayedRatio !== null && delayedRatio >= 0.7,
      target: '70%以上（5問以上）',
      value: delayedTotal
        ? `${delayedCorrect}/${delayedTotal}（${Math.round((delayedRatio ?? 0) * 100)}%）`
        : '未測定',
    },
    {
      id: 'misconceptions',
      label: '未解決の誤概念（高確信誤答）',
      met: misconceptionCount === 0 && native.length > 0,
      target: '0件',
      value: `${misconceptionCount}件`,
    },
  ];
  return { checks, priorities, metCount: checks.filter(c => c.met).length };
}

export interface AdaptiveSummary {
  daily: EnrichedEvent[];
  native: EnrichedEvent[];
  learned: number;
  memory: number[];
  misconceptions: Array<{ itemId: string; title: string } & MisconceptionRecord>;
  calibration: CalibrationSummary;
  due: number;
  fresh: number;
  relearn: number;
}

export function summary(
  model: CompiledModel,
  analysis: AdaptiveAnalysis,
  now: number
): AdaptiveSummary {
  const { states, history } = analysis;
  const startOfDay = new Date(now);
  startOfDay.setHours(0, 0, 0, 0);
  const daily = history.filter(event => event.at >= +startOfDay && event.method !== 'legacy');
  const native = history.filter(event => event.method !== 'legacy');
  const items = model.available();
  const learned = items.filter(item => ['習得済み', '長期定着済み'].includes(level(item, states.get(item.id)))).length;
  const memory = items
    .filter(item => item.kind === 'memory')
    .map(item => probability(states.get(item.id), now))
    .filter((value): value is number => value != null);
  const misconceptions: Array<{ itemId: string; title: string } & MisconceptionRecord> = [];
  for (const item of items) {
    const state = states.get(item.id);
    if (!state?.misconceptions.size) continue;
    for (const entry of state.misconceptions.values()) {
      misconceptions.push({ itemId: item.id, title: item.mapTitle ?? item.title, ...entry });
    }
  }
  misconceptions.sort((a, b) => b.at - a.at);
  return {
    daily,
    native,
    learned,
    memory,
    misconceptions,
    calibration: calibration(native),
    due: items.filter(item => {
      const due = states.get(item.id)?.due;
      return due != null && due <= now;
    }).length,
    fresh: items.length - states.size,
    relearn: [...states.values()].filter(state => state.needsReview).length,
  };
}
