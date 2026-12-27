import { useEffect, useRef, useState, type FormEvent, type KeyboardEvent } from 'react';
import { AlertIcon, CheckIcon } from '@/components/Icons';
import { safeInternalHref } from '@/lib/security';
import {
  AXES,
  CAUSE_GUIDANCE,
  CAUSES,
  clamp,
  ELABORATION_LENSES,
  fadingLevel,
  grade,
  PHASES,
  record,
  type AdaptiveAnalysis,
  type AdaptiveSession,
  type AdaptiveStore,
  type AttemptEvent,
  type AttemptMethod,
  type CauseKey,
  type CompiledModel,
  type DraftRecord,
  type ResponseValue,
  type SessionStep,
} from './engine';
import { displayAnswer, formatDate } from './helpers';

interface AdaptiveSessionProps {
  model: CompiledModel;
  store: AdaptiveStore;
  session: AdaptiveSession | null;
  analysis: AdaptiveAnalysis;
  onSessionSync: (next: AdaptiveSession | null) => void;
  onAdvance: (step: SessionStep, breakAccepted?: boolean) => void;
  onEnd: () => void;
  onHome: () => void;
  onOpenAnalysis: () => void;
  onAttemptSaved: () => void;
}

const CONFIDENCE_OPTIONS: Array<{ value: string; label: string; activeClass: string }> = [
  { value: '', label: '未入力', activeClass: 'border-slate-800 bg-slate-800 text-white' },
  { value: '1', label: '低い', activeClass: 'border-amber-600 bg-amber-500 text-white' },
  { value: '2', label: '中程度', activeClass: 'border-sky-600 bg-sky-600 text-white' },
  { value: '3', label: '高い', activeClass: 'border-indigo-600 bg-indigo-600 text-white' },
];

export function AdaptiveSessionView({
  model,
  store,
  session,
  analysis,
  onSessionSync,
  onAdvance,
  onEnd,
  onHome,
  onOpenAnalysis,
  onAttemptSaved,
}: AdaptiveSessionProps) {
  const step = session?.steps[session.steps.length - 1];
  const stepId = step?.id ?? '';
  const entry = step ? model.questions.get(step.questionId) : undefined;
  const earned = stepId ? store.read<AttemptEvent>('attempt:' + stepId) : null;
  const storedDraft = stepId ? (store.read<DraftRecord>('draft:' + stepId) ?? {}) : {};

  const [draftResponse, setDraftResponse] = useState<ResponseValue | null>(storedDraft.response ?? null);
  const [confidence, setConfidence] = useState<string>(storedDraft.confidence ? String(storedDraft.confidence) : '');
  const [hintsCount, setHintsCount] = useState<number>(storedDraft.hints ?? 0);
  const [reviewMode, setReviewMode] = useState<boolean>(Boolean(storedDraft.review));
  const [statusMessage, setStatusMessage] = useState<string>('');
  const [causeValue, setCauseValue] = useState<string>(earned?.cause ?? '');

  const formRef = useRef<HTMLFormElement | null>(null);
  const optionRefs = useRef<Array<HTMLInputElement | null>>([]);
  const secondsRef = useRef<number>(storedDraft.seconds ?? 0);

  useEffect(() => {
    const freshDraft = stepId ? (store.read<DraftRecord>('draft:' + stepId) ?? {}) : {};
    const freshEarned = stepId ? store.read<AttemptEvent>('attempt:' + stepId) : null;
    setDraftResponse(freshDraft.response ?? null);
    setConfidence(freshDraft.confidence ? String(freshDraft.confidence) : '');
    setHintsCount(freshDraft.hints ?? 0);
    setReviewMode(Boolean(freshDraft.review));
    setStatusMessage('');
    setCauseValue(freshEarned?.cause ?? '');
    secondsRef.current = freshDraft.seconds ?? 0;
  }, [stepId, store]);

  const isAnswering = Boolean(session && !session.finished && !session.break && entry && !earned && !reviewMode);
  useEffect(() => {
    if (!isAnswering || !stepId) return;
    let lastTick = performance.now();
    const persistSeconds = () => {
      const now = performance.now();
      if (!document.hidden) {
        secondsRef.current += Math.min(1.5, (now - lastTick) / 1000);
        const currentDraft = store.read<DraftRecord>('draft:' + stepId) ?? {};
        store.write('draft:' + stepId, { ...currentDraft, seconds: secondsRef.current });
      }
      lastTick = now;
    };
    const interval = window.setInterval(persistSeconds, 1000);
    const onHide = () => persistSeconds();
    window.addEventListener('pagehide', onHide);
    return () => {
      window.clearInterval(interval);
      window.removeEventListener('pagehide', onHide);
    };
  }, [isAnswering, stepId, store]);

  if (!session || session.finished) {
    const attempts = analysis.history.filter(event => event.sessionId === session?.id);
    const independentCorrect = attempts.filter(event => event.correct && !event.hints && event.generated).length;
    const highConfErrors = attempts.filter(event => !event.correct && event.confidence === 3).length;
    const byAxis = (Object.entries(AXES) as [keyof typeof AXES, string][])
      .map(([axis, label]) => {
        const rows = attempts.filter(event => event.axis === axis);
        return rows.length
          ? { label, correct: rows.filter(e => e.correct).length, total: rows.length }
          : null;
      })
      .filter((row): row is { label: string; correct: number; total: number } => row !== null);
    const nextDue = [...analysis.states.values()]
      .filter(state => state.due != null && state.due > Date.now())
      .reduce((min, state) => Math.min(min, state.due!), Infinity);

    return (
      <section className="space-y-5 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
        <div>
          <span className="inline-block rounded-full bg-emerald-50 px-2.5 py-0.5 text-[11px] font-bold text-emerald-700">
            SESSION COMPLETE
          </span>
          <h1 tabIndex={-1} className="mt-2 text-2xl font-black text-slate-900 outline-none">セッション終了</h1>
          <p className="mt-1.5 text-sm text-slate-600">
            記録した回答 <strong className="font-mono text-slate-900">{attempts.length}件</strong>　·　自力正答{' '}
            <strong className="font-mono text-emerald-700">{independentCorrect}件</strong>
            {highConfErrors > 0 && (
              <>
                　·　優先修正フラグ <strong className="font-mono text-rose-600">{highConfErrors}件</strong>
              </>
            )}
          </p>
        </div>
        {byAxis.length > 0 && (
          <div className="space-y-2.5 rounded-xl border border-slate-200 bg-slate-50 p-4">
            <h2 className="text-xs font-bold uppercase tracking-wide text-slate-500">このセッションの能力別結果</h2>
            {byAxis.map(row => (
              <div key={row.label} className="space-y-1">
                <div className="flex justify-between text-xs font-semibold text-slate-700">
                  <span>{row.label}</span>
                  <span className="font-mono tabular-nums">{row.correct}/{row.total}</span>
                </div>
                <div className="h-2 overflow-hidden rounded-full bg-slate-200">
                  <div
                    className="h-full rounded-full bg-indigo-600"
                    style={{ width: `${Math.round((row.correct / row.total) * 100)}%` }}
                  />
                </div>
              </div>
            ))}
          </div>
        )}
        {nextDue !== Infinity && <p className="text-sm text-slate-500">次の復習予定　{formatDate(nextDue)}</p>}
        <div className="flex flex-wrap gap-3">
          <button type="button" onClick={onHome} className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white hover:bg-indigo-500">
            学習ホームへ
          </button>
          <button type="button" onClick={onOpenAnalysis} className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2.5 text-sm font-semibold text-slate-800 hover:bg-slate-50">
            学習分析
          </button>
        </div>
      </section>
    );
  }

  if (session.break && step) {
    return (
      <section className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
        <h1 tabIndex={-1} className="text-2xl font-black text-slate-900 outline-none">休憩を取りませんか</h1>
        <p className="text-sm text-slate-600">画面から目を離して少し休んだら再開できます。</p>
        <div className="flex flex-wrap gap-3">
          <button type="button" onClick={() => onAdvance(step, true)} className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white">
            学習を続ける
          </button>
          <button type="button" onClick={onEnd} className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2.5 text-sm font-semibold text-slate-800 hover:bg-slate-50">
            ここで終了
          </button>
        </div>
      </section>
    );
  }

  if (!step || !entry || !model.available().includes(entry.item)) {
    return (
      <section className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
        <h1 tabIndex={-1} className="text-2xl font-black text-slate-900 outline-none">現在の出題範囲を確認してください</h1>
        <p className="text-sm text-slate-600">出題範囲を戻すと途中のセッションを再開できます。</p>
        <button type="button" onClick={onEnd} className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-semibold text-slate-800 hover:bg-slate-50">
          ここで終了
        </button>
      </section>
    );
  }

  const { item, question } = entry;
  const progressRatio = clamp(session.spent / Math.max(1, session.settings.minutes * 60), 0, 1);
  const phaseName = step.phase && PHASES[step.phase] ? `${PHASES[step.phase]}　·　` : '';
  const remainingMin = Math.max(0, Math.ceil(session.settings.minutes - session.spent / 60));
  const clues = (question.hints ?? []).filter(Boolean);
  const discrete = question.type === 'choice' || question.type === 'multiple' || question.type === 'boolean';
  const safeRef = item.reference ? safeInternalHref(item.reference) : null;

  const persistDraft = (patch: Partial<DraftRecord>) => {
    const current = store.read<DraftRecord>('draft:' + step.id) ?? {};
    store.write('draft:' + step.id, { ...current, ...patch, seconds: secondsRef.current });
  };

  const saveAnswer = (correct: boolean, response: ResponseValue, method: AttemptMethod) => {
    const latest = store.read<AdaptiveSession>('active');
    if (latest?.id !== session.id || latest.finished || latest.steps.at(-1)?.id !== step.id) {
      onSessionSync(latest);
      return;
    }
    record(model, store, {
      id: step.id,
      itemId: item.id,
      questionId: question.id,
      at: Date.now(),
      sessionId: session.id,
      correct,
      response,
      method,
      hints: hintsCount,
      confidence: confidence ? Number(confidence) : null,
      seconds: secondsRef.current,
    });
    store.write('draft:' + step.id, null);
    setReviewMode(false);
    onAttemptSaved();
  };

  const handleSubmit = (event: FormEvent) => {
    event.preventDefault();
    const isEmpty =
      draftResponse === null ||
      (typeof draftResponse === 'string' && !draftResponse.trim()) ||
      (Array.isArray(draftResponse) && draftResponse.length === 0);
    if (isEmpty) {
      setStatusMessage('回答を入力するか、「思い出せない」を選んでください。');
      return;
    }
    const cleanResponse = typeof draftResponse === 'string' ? draftResponse.trim() : draftResponse;
    persistDraft({ response: cleanResponse, confidence: confidence ? Number(confidence) : 0 });
    const correct = grade(question, cleanResponse);
    if (correct === null) {
      persistDraft({ review: true });
      setReviewMode(true);
    } else {
      saveAnswer(correct, cleanResponse, 'auto');
    }
  };

  const handleKeyDown = (event: KeyboardEvent<HTMLFormElement>) => {
    if (event.key === 'Enter' && (event.ctrlKey || event.metaKey) && !event.nativeEvent.isComposing) {
      formRef.current?.requestSubmit();
      return;
    }
    const target = event.target as HTMLElement;
    const tag = target?.tagName;
    const inputType = target instanceof HTMLInputElement ? target.type : '';
    const typing = tag === 'TEXTAREA' || tag === 'SELECT' || (tag === 'INPUT' && inputType !== 'radio' && inputType !== 'checkbox');
    if (typing || event.ctrlKey || event.metaKey || event.altKey) return;
    if (event.key === 'h' && clues.length > hintsCount) {
      event.preventDefault();
      const nextCount = hintsCount + 1;
      setHintsCount(nextCount);
      persistDraft({ hints: nextCount });
    } else if (discrete && /^[1-9]$/.test(event.key)) {
      const targetEl = optionRefs.current[Number(event.key) - 1];
      if (targetEl) {
        event.preventDefault();
        targetEl.click();
        targetEl.focus();
      }
    }
  };

  const fading = fadingLevel(item, analysis.states.get(item.id));
  const exampleLabel =
    fading === 'worked'
      ? '解答例・具体例（基礎確認）'
      : fading === 'faded'
        ? '解答例・具体例（段階的支援）'
        : '解答例・具体例（参考）';

  const causeGuidance =
    causeValue && causeValue in CAUSE_GUIDANCE
      ? CAUSE_GUIDANCE[causeValue as CauseKey]
      : '';

  return (
    <section className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div className="flex flex-wrap gap-2">
          <button type="button" onClick={onHome} className="cursor-pointer rounded-lg border border-slate-300 bg-white px-3.5 py-1.5 text-xs font-semibold text-slate-700 hover:bg-slate-50">
            一時中断
          </button>
          <button type="button" onClick={onEnd} className="cursor-pointer rounded-lg border border-slate-300 bg-white px-3.5 py-1.5 text-xs font-semibold text-slate-700 hover:bg-slate-50">
            セッションを終了
          </button>
        </div>
        <span className="font-mono text-xs font-bold tabular-nums text-indigo-700">
          残り目安 {remainingMin}分
        </span>
      </div>

      <div className="h-2 overflow-hidden rounded-full bg-slate-100">
        <div className="h-full rounded-full bg-gradient-to-r from-indigo-600 to-sky-500 transition-all" style={{ width: `${Math.round(progressRatio * 100)}%` }} />
      </div>

      <p className="text-xs font-semibold text-slate-500">
        {phaseName}
        {step.retry ? '訂正後の再検索' : step.pretest ? '事前問題' : AXES[question.axis]}
        　·　{session.steps.length}問目
      </p>

      {question.lens && ELABORATION_LENSES[question.lens] && (
        <p>
          <span className="inline-flex rounded-full border border-sky-200 bg-sky-50 px-3 py-0.5 text-xs font-bold text-sky-700">
            {ELABORATION_LENSES[question.lens]}
          </span>
        </p>
      )}

      <h1 tabIndex={-1} className="whitespace-pre-line text-xl font-extrabold leading-snug text-slate-900 outline-none sm:text-2xl">
        {question.prompt}
      </h1>

      {step.reasons.length > 0 && (
        <details className="rounded-lg border border-slate-200 bg-slate-50 px-3.5 py-2 text-xs">
          <summary className="cursor-pointer font-semibold text-slate-600">出題の理由</summary>
          <p className="mt-1.5 text-slate-800">{step.reasons.join('、')}</p>
        </details>
      )}

      {earned || reviewMode ? (
        <div className="space-y-4">
          {earned?.method === 'unable' ? (
            <p className="text-sm font-semibold text-slate-700">「思い出せない」を学習記録に保存しました。</p>
          ) : (
            <p className="whitespace-pre-line rounded-xl border border-slate-200 bg-slate-50 px-4 py-3 text-sm text-slate-900">
              あなたの回答　{displayAnswer(question, earned?.response ?? draftResponse)}
            </p>
          )}

          <section
            className={`as-feedback space-y-3 rounded-xl border-2 p-5 ${
              earned
                ? earned.correct
                  ? 'border-emerald-300 bg-emerald-50/70'
                  : 'border-rose-300 bg-rose-50/70'
                : 'border-indigo-200 bg-indigo-50/50'
            }`}
          >
            <div className="flex items-center gap-2">
              {earned && (earned.correct ? (
                <span className="inline-flex h-6 w-6 items-center justify-center rounded-full bg-emerald-600 text-white">
                  <CheckIcon className="h-3.5 w-3.5" />
                </span>
              ) : (
                <span className="inline-flex h-6 w-6 items-center justify-center rounded-full bg-rose-600 text-white">
                  <AlertIcon className="h-3.5 w-3.5" />
                </span>
              ))}
              <h2 className="text-lg font-extrabold text-slate-900">
                {earned ? (earned.correct ? '正答' : '訂正と再学習') : '模範解答と採点基準'}
              </h2>
            </div>

            <p className="whitespace-pre-line font-semibold text-slate-900">{displayAnswer(question, question.answer)}</p>
            {question.feedback && <p className="text-sm leading-relaxed text-slate-800">{question.feedback}</p>}
            {question.rubric && question.rubric.length > 0 && (
              <ul className="space-y-1.5 rounded-lg border border-slate-200/80 bg-white/80 p-3.5 text-sm text-slate-800">
                {question.rubric.map(itemText => (
                  <li key={itemText} className="flex items-start gap-2">
                    <span className="mt-1 inline-block h-1.5 w-1.5 shrink-0 rounded-full bg-indigo-500" />
                    <span>{itemText}</span>
                  </li>
                ))}
              </ul>
            )}
            {item.example && (
              <details
                open={fading === 'worked' && (!earned?.correct || Boolean(step.pretest)) && !step.retry}
                className="rounded-lg border border-slate-200 bg-white px-3.5 py-2.5 text-sm"
              >
                <summary className="cursor-pointer font-semibold text-slate-900">{exampleLabel}</summary>
                <p className="mt-2 whitespace-pre-line text-slate-800">{item.example}</p>
              </details>
            )}
            {safeRef && (
              <a href={safeRef} className="inline-block text-sm font-bold text-indigo-700 underline underline-offset-2">
                関連教材を開く
              </a>
            )}
            {earned?.confidence === 3 && !earned.correct && (
              <p className="rounded-lg border border-rose-300 bg-rose-100 px-3.5 py-2.5 text-xs font-bold text-rose-900">
                高い確信度での誤答でした（誤概念候補）。判断の根拠を見直してください。次回はこの問題の復習を優先します。
              </p>
            )}
            {earned && (
              <>
                {earned.method === 'self' && <p className="text-xs text-slate-500">自己評価を記録しました。</p>}
                {!earned.correct && (
                  <div className="space-y-2 pt-1">
                    <label className="grid max-w-sm gap-1 text-sm font-semibold text-slate-900">
                      誤答の原因（任意）
                      <select
                        value={causeValue}
                        onChange={e => {
                          const val = e.target.value;
                          setCauseValue(val);
                          const latest = store.read<AttemptEvent>('attempt:' + earned.id);
                          if (latest) {
                            store.write('attempt:' + earned.id, { ...latest, cause: val || null });
                          }
                        }}
                        className="rounded-lg border border-slate-300 bg-white px-3 py-2 text-sm"
                      >
                        <option value="">選択しない</option>
                        {CAUSES.map(cause => (
                          <option key={cause} value={cause}>{cause}</option>
                        ))}
                      </select>
                    </label>
                    <p aria-live="polite" className="text-xs font-medium text-sky-800">{causeGuidance}</p>
                  </div>
                )}
              </>
            )}

            <div className="flex flex-wrap gap-3 pt-2">
              {!earned && reviewMode ? (
                <>
                  <button
                    type="button"
                    onClick={() => saveAnswer(true, draftResponse ?? '', 'self')}
                    className="cursor-pointer rounded-xl bg-emerald-600 px-5 py-2.5 text-sm font-bold text-white hover:bg-emerald-500"
                  >
                    基準を満たした
                  </button>
                  <button
                    type="button"
                    onClick={() => saveAnswer(false, draftResponse ?? '', 'self')}
                    className="cursor-pointer rounded-xl border border-rose-300 bg-white px-4 py-2.5 text-sm font-bold text-rose-700 hover:bg-rose-50"
                  >
                    要復習
                  </button>
                </>
              ) : (
                <button
                  type="button"
                  onClick={() => onAdvance(step)}
                  className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white hover:bg-indigo-500"
                >
                  次へ進む
                </button>
              )}
            </div>
          </section>
        </div>
      ) : (
        <form ref={formRef} onSubmit={handleSubmit} onKeyDown={handleKeyDown} className="space-y-4">
          {discrete ? (
            <fieldset className="space-y-2 rounded-xl border border-slate-200 bg-slate-50/70 p-4">
              <legend className="px-1.5 text-xs font-bold text-slate-600">
                {question.type === 'multiple' ? '当てはまるものをすべて選ぶ' : '回答を選ぶ'}
              </legend>
              {(question.options ?? ['正しい', '誤り']).map((option, index) => {
                const optionValue: number | boolean =
                  question.options || question.type !== 'boolean' || typeof question.answer !== 'boolean'
                    ? index
                    : index === 0;
                const checked = Array.isArray(draftResponse)
                  ? typeof optionValue === 'number' && draftResponse.includes(optionValue)
                  : draftResponse === optionValue;
                return (
                  <label
                    key={`${question.id}-opt-${index}`}
                    className={`flex cursor-pointer items-start gap-2.5 rounded-lg border px-3.5 py-2.5 transition ${
                      checked
                        ? 'border-indigo-500 bg-indigo-50 text-indigo-950'
                        : 'border-slate-200 bg-white text-slate-800 hover:border-slate-300 hover:bg-slate-50'
                    }`}
                  >
                    <input
                      ref={el => { optionRefs.current[index] = el; }}
                      type={question.type === 'multiple' ? 'checkbox' : 'radio'}
                      name="adaptive-response"
                      checked={checked}
                      onChange={() => {
                        let nextVal: ResponseValue | null;
                        if (question.type === 'multiple' && typeof optionValue === 'number') {
                          const prev = Array.isArray(draftResponse) ? draftResponse : [];
                          const updated = prev.includes(optionValue)
                            ? prev.filter(v => v !== optionValue)
                            : [...prev, optionValue];
                          nextVal = updated.length ? updated : null;
                        } else {
                          nextVal = optionValue;
                        }
                        setDraftResponse(nextVal);
                        persistDraft({ response: nextVal, confidence: confidence ? Number(confidence) : 0 });
                      }}
                      className="mt-1 h-4 w-4 accent-indigo-600"
                    />
                    <span className="text-sm">{option}</span>
                  </label>
                );
              })}
            </fieldset>
          ) : (
            <label className="grid gap-1.5 text-sm font-semibold text-slate-800">
              {question.type === 'flash' ? 'カードの裏を思い出して入力' : '回答'}
              {['free', 'explain', 'reason', 'example', 'blank'].includes(question.type) ? (
                <textarea
                  rows={3}
                  autoComplete="off"
                  value={typeof draftResponse === 'string' ? draftResponse : ''}
                  onChange={e => {
                    setDraftResponse(e.target.value);
                    persistDraft({ response: e.target.value, confidence: confidence ? Number(confidence) : 0 });
                  }}
                  className="rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2.5 text-sm text-slate-900 focus:border-indigo-500 focus:bg-white"
                />
              ) : (
                <input
                  type="text"
                  autoComplete="off"
                  inputMode={question.type === 'numeric' ? 'decimal' : undefined}
                  value={typeof draftResponse === 'string' ? draftResponse : ''}
                  onChange={e => {
                    setDraftResponse(e.target.value);
                    persistDraft({ response: e.target.value, confidence: confidence ? Number(confidence) : 0 });
                  }}
                  className="rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2.5 text-sm text-slate-900 focus:border-indigo-500 focus:bg-white"
                />
              )}
            </label>
          )}

          {/* One-tap confidence segmented pills */}
          <div className="space-y-1.5">
            <p id="confidence-label" className="text-xs font-bold text-slate-600">
              回答への確信度（任意）
            </p>
            <div
              role="radiogroup"
              aria-labelledby="confidence-label"
              className="flex flex-wrap gap-2"
            >
              {CONFIDENCE_OPTIONS.map(opt => {
                const selected = confidence === opt.value;
                return (
                  <button
                    key={opt.value || 'none'}
                    type="button"
                    role="radio"
                    aria-checked={selected}
                    onClick={() => {
                      setConfidence(opt.value);
                      persistDraft({
                        response: draftResponse,
                        confidence: opt.value ? Number(opt.value) : 0,
                      });
                    }}
                    className={`cursor-pointer rounded-full border px-3.5 py-1.5 text-xs font-bold transition ${
                      selected
                        ? opt.activeClass
                        : 'border-slate-300 bg-white text-slate-700 hover:bg-slate-100'
                    }`}
                  >
                    {opt.label}
                  </button>
                );
              })}
            </div>
          </div>

          {clues.slice(0, hintsCount).length > 0 && (
            <ol aria-live="polite" className="list-decimal space-y-1 rounded-xl border border-sky-200 bg-sky-50 px-7 py-3 text-sm text-slate-800">
              {clues.slice(0, hintsCount).map((clue, idx) => (
                <li key={idx}>{clue}</li>
              ))}
            </ol>
          )}

          <div className="flex flex-wrap gap-2.5 pt-1">
            <button type="submit" className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white shadow-xs transition hover:bg-indigo-500">
              回答を確認
            </button>
            <button
              type="button"
              onClick={() => saveAnswer(false, '', 'unable')}
              className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2.5 text-sm font-semibold text-slate-700 hover:bg-slate-50"
            >
              思い出せない
            </button>
            {clues.length > 0 && (
              <button
                type="button"
                disabled={hintsCount >= clues.length}
                onClick={() => {
                  const nextCount = hintsCount + 1;
                  setHintsCount(nextCount);
                  persistDraft({ hints: nextCount });
                }}
                className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2.5 text-sm font-semibold text-slate-700 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-45"
              >
                ヒントを見る
              </button>
            )}
          </div>

          {statusMessage && (
            <p role="status" className="text-sm font-semibold text-rose-600">{statusMessage}</p>
          )}
          <p className="text-[11px] text-slate-500">ショートカット：Ctrl/Cmd + Enter で回答を確認</p>
        </form>
      )}
    </section>
  );
}
