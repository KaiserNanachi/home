import { useCallback, useEffect, useImperativeHandle, useMemo, useRef, useState, forwardRef } from 'react';
import { AdaptiveAnalysisView } from './AdaptiveAnalysis';
import { AdaptiveHome } from './AdaptiveHome';
import { AdaptiveKnowledgeMap } from './AdaptiveKnowledgeMap';
import { AdaptiveSessionView } from './AdaptiveSession';
import { AdaptiveSettingsView } from './AdaptiveSettings';
import {
  build,
  clamp,
  compile,
  completeStep,
  GOALS,
  makeStore,
  nextStep,
  planSession,
  record,
  type AdaptiveCourse,
  type AdaptiveEvidenceInput,
  type AdaptiveSession,
  type AdaptiveSettings,
  type AttemptEvent,
  type GoalKey,
  type SessionStep,
} from './engine';
import { uid } from './helpers';

export type AdaptivePage = 'home' | 'settings' | 'session' | 'analysis' | 'map';

export interface AdaptiveStudyHandle {
  refresh: () => void;
  recordLegacy: (evidence: AdaptiveEvidenceInput | null) => void;
}

interface AdaptiveStudyProps {
  course: AdaptiveCourse;
  version?: number;
}

function getSafeLocalStorage(): Storage | undefined {
  try {
    return window.localStorage;
  } catch {
    return undefined;
  }
}

export const AdaptiveStudy = forwardRef<AdaptiveStudyHandle, AdaptiveStudyProps>(
  function AdaptiveStudy({ course, version = 0 }, ref) {
    const model = useMemo(() => compile(course), [course]);
    const store = useMemo(() => makeStore(getSafeLocalStorage(), course.id), [course.id]);

    // Seed legacy evidence once on mount/course change
    useMemo(() => {
      for (const evidence of course.legacy ?? []) {
        record(model, store, { ...evidence, method: 'legacy' });
      }
    }, [model, store, course.legacy]);

    const readInitialSettings = useCallback((): AdaptiveSettings => {
      const saved = store.read<Partial<AdaptiveSettings>>('settings') ?? {};
      return {
        minutes: clamp(Number(saved.minutes) || 15, 5, 90),
        goal: saved.goal && Object.hasOwn(GOALS, saved.goal) ? (saved.goal as GoalKey) : 'balanced',
        topic: typeof saved.topic === 'string' && course.topics.some(t => t.id === saved.topic) ? saved.topic : '',
        examDate: typeof saved.examDate === 'string' && /^\d{4}-\d{2}-\d{2}$/.test(saved.examDate) ? saved.examDate : '',
        focus: Boolean(saved.focus),
      };
    }, [store, course.topics]);

    const [settings, setSettings] = useState<AdaptiveSettings>(readInitialSettings);
    const [session, setSession] = useState<AdaptiveSession | null>(() => store.read<AdaptiveSession>('active'));
    const [page, setPage] = useState<AdaptivePage>(() => {
      const active = store.read<AdaptiveSession>('active');
      return active && !active.finished ? 'session' : 'home';
    });
    const [notice, setNotice] = useState<string>('');
    const [tick, setTick] = useState(0);
    const rootRef = useRef<HTMLDivElement | null>(null);
    const pendingFocusRef = useRef(false);

    // tick and version intentionally invalidate cached storage reads when attempts or scope change.
    // eslint-disable-next-line react-hooks/exhaustive-deps
    const analysis = useMemo(() => build(model, store.events()), [model, store, tick, version]);

    const bump = useCallback(() => setTick(n => n + 1), []);

    const focusHeading = useCallback(() => {
      pendingFocusRef.current = true;
    }, []);

    useEffect(() => {
      if (pendingFocusRef.current) {
        pendingFocusRef.current = false;
        rootRef.current?.querySelector('h1')?.focus();
      }
    }, [page, session?.steps.length, session?.finished, tick]);

    const openPage = useCallback(
      (target: AdaptivePage) => {
        if (target === 'session') setSession(store.read<AdaptiveSession>('active'));
        setPage(target);
        bump();
        focusHeading();
      },
      [store, bump, focusHeading]
    );

    const handleStart = useCallback(() => {
      const latest = store.read<AdaptiveSession>('active');
      if (latest && !latest.finished) {
        openPage('session');
        return;
      }
      const now = Date.now();
      const currentAnalysis = build(model, store.events(), now);
      const plan = planSession(model, currentAnalysis, settings, now);
      const created: AdaptiveSession = {
        id: uid(),
        startedAt: now,
        settings: { ...settings },
        plan,
        steps: [],
        retries: [],
        spent: 0,
        completed: null,
        finished: false,
        nextBreak: 25 * 60,
      };
      const step = nextStep(model, currentAnalysis, created, now);
      if (!step) {
        setNotice('現在の条件では復習期限の項目や新規項目がありません。学習範囲を変えるか、次の復習日を確認してください。');
        bump();
        return;
      }
      store.write('active', created);
      setSession(created);
      setPage('session');
      bump();
      focusHeading();
    }, [model, store, settings, openPage, bump, focusHeading]);

    const mutateSession = useCallback(
      (action: (draft: AdaptiveSession) => void) => {
        const latest = store.read<AdaptiveSession>('active');
        if (session && latest?.id === session.id && !latest.finished) {
          const clone: AdaptiveSession = {
            ...latest,
            steps: latest.steps.slice(),
            retries: latest.retries.slice(),
          };
          action(clone);
          store.write('active', clone);
          setSession(clone);
        } else {
          setSession(latest);
          setPage('home');
          setNotice('このセッションは別のタブで終了しました。');
        }
        bump();
        focusHeading();
      },
      [store, session, bump, focusHeading]
    );

    const handleAdvance = useCallback(
      (step: SessionStep, breakAccepted = false) => {
        mutateSession(draft => {
          const curr = draft.steps[draft.steps.length - 1];
          if (curr?.id !== step.id) return;
          const attempt = store.read<AttemptEvent>('attempt:' + step.id);
          completeStep(model, draft, curr, attempt);
          if (breakAccepted) draft.nextBreak += 25 * 60;
          if (draft.spent >= draft.nextBreak && draft.spent < draft.settings.minutes * 60) {
            draft.break = true;
          } else {
            draft.break = false;
            const currentAnalysis = build(model, store.events());
            if (!nextStep(model, currentAnalysis, draft, Date.now())) {
              draft.finished = Date.now();
            }
          }
        });
      },
      [model, store, mutateSession]
    );

    const handleEnd = useCallback(() => {
      mutateSession(draft => {
        const curr = draft.steps[draft.steps.length - 1];
        if (curr) {
          completeStep(model, draft, curr, store.read<AttemptEvent>('attempt:' + curr.id));
        }
        draft.finished = Date.now();
      });
    }, [model, store, mutateSession]);

    useImperativeHandle(
      ref,
      () => ({
        refresh: () => bump(),
        recordLegacy: (evidence: AdaptiveEvidenceInput | null) => {
          if (!evidence) return;
          record(model, store, { ...evidence, method: 'legacy' });
          bump();
        },
      }),
      [model, store, bump]
    );

    // Cross-tab storage synchronization
    useEffect(() => {
      const prefix = `adaptive-study:v1:${course.id}:`;
      const handler = (event: StorageEvent) => {
        if (event.key && (!event.key.startsWith(prefix) || event.key.startsWith(prefix + 'draft:'))) return;
        if (page !== 'session') {
          setSession(store.read<AdaptiveSession>('active'));
          bump();
        }
      };
      window.addEventListener('storage', handler);
      return () => window.removeEventListener('storage', handler);
    }, [course.id, page, store, bump]);

    const noticeText = [
      notice,
      store.available() ? '' : 'ブラウザーに保存できません。現在のページ内に一時保持します。',
    ]
      .filter(Boolean)
      .join(' ');

    return (
      <div
        ref={rootRef}
        className={`adaptive-study space-y-4 ${
          page === 'session' && !session?.finished && session?.settings.focus ? 'as-focused' : ''
        }`}
      >
        {noticeText && (
          <p
            role="status"
            className="rounded-lg border border-blue/40 bg-blue-soft px-4 py-2.5 text-sm font-medium text-ink"
          >
            {noticeText}
          </p>
        )}

        {page !== 'home' && page !== 'session' && (
          <nav aria-label="学習メニュー" className="flex flex-wrap items-center justify-between gap-2">
            <button
              type="button"
              onClick={() => { setNotice(''); openPage('home'); }}
              className="cursor-pointer rounded-lg border border-border-strong bg-surface px-3.5 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
            >
              学習ホームへ
            </button>
            <div className="flex flex-wrap gap-2">
              {([
                ['analysis', '学習分析'],
                ['map', '知識マップ'],
                ['settings', '学習設定'],
              ] as const)
                .filter(([target]) => target !== page)
                .map(([target, label]) => (
                  <button
                    key={target}
                    type="button"
                    onClick={() => { setNotice(''); openPage(target); }}
                    className="cursor-pointer rounded-lg border border-border-strong bg-surface px-3.5 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
                  >
                    {label}
                  </button>
                ))}
            </div>
          </nav>
        )}

        {page === 'home' && (
          <AdaptiveHome
            course={course}
            model={model}
            analysis={analysis}
            settings={settings}
            session={session}
            onStart={() => { setNotice(''); handleStart(); }}
            onResume={() => { setNotice(''); openPage('session'); }}
            onNavigate={target => { setNotice(''); openPage(target); }}
          />
        )}

        {page === 'settings' && (
          <AdaptiveSettingsView
            course={course}
            model={model}
            store={store}
            settings={settings}
            onSave={next => {
              setSettings(next);
              store.write('settings', next);
              setNotice('');
              openPage('home');
            }}
            onImported={msg => {
              setNotice(msg);
              bump();
              focusHeading();
            }}
          />
        )}

        {page === 'session' && (
          <AdaptiveSessionView
            model={model}
            store={store}
            session={session}
            analysis={analysis}
            onSessionSync={next => { setSession(next); bump(); }}
            onAdvance={handleAdvance}
            onEnd={handleEnd}
            onHome={() => openPage('home')}
            onOpenAnalysis={() => openPage('analysis')}
            onAttemptSaved={() => { bump(); focusHeading(); }}
          />
        )}

        {page === 'analysis' && (
          <AdaptiveAnalysisView course={course} model={model} analysis={analysis} />
        )}

        {page === 'map' && (
          <AdaptiveKnowledgeMap course={course} model={model} analysis={analysis} settings={settings} />
        )}
      </div>
    );
  }
);
