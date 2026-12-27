import { AlertIcon, ArrowRightIcon, BarChartIcon, LayersIcon, SlidersIcon } from '@/components/Icons';
import {
  planSession,
  previewNextStep,
  summary,
  type AdaptiveAnalysis,
  type AdaptiveCourse,
  type AdaptiveSession,
  type AdaptiveSettings,
  type CompiledModel,
  type PhaseKey,
  type SessionPlanPhase,
} from './engine';
import { percent } from './helpers';

interface AdaptiveHomeProps {
  course: AdaptiveCourse;
  model: CompiledModel;
  analysis: AdaptiveAnalysis;
  settings: AdaptiveSettings;
  session: AdaptiveSession | null;
  onStart: () => void;
  onResume: () => void;
  onNavigate: (page: 'settings' | 'analysis' | 'map') => void;
}

const PHASE_COLORS: Record<PhaseKey, string> = {
  retrieval: 'bg-indigo-600 text-white',
  acquisition: 'bg-sky-500 text-white',
  elaboration: 'bg-violet-600 text-white',
  practice: 'bg-emerald-600 text-white',
  review: 'bg-rose-500 text-white',
};

function MasteryRing({ learned, total }: { learned: number; total: number }) {
  const ratio = total > 0 ? Math.min(1, learned / total) : 0;
  const r = 42;
  const circ = 2 * Math.PI * r;
  const offset = circ * (1 - ratio);
  return (
    <div className="relative inline-flex h-[112px] w-[112px] shrink-0 items-center justify-center">
      <svg viewBox="0 0 100 100" className="h-full w-full -rotate-90" role="img" aria-label={`習得率 ${Math.round(ratio * 100)}%`}>
        <circle cx="50" cy="50" r={r} fill="none" stroke="rgba(255,255,255,0.14)" strokeWidth="9" />
        <circle
          cx="50"
          cy="50"
          r={r}
          fill="none"
          stroke="#6366f1"
          strokeWidth="9"
          strokeLinecap="round"
          strokeDasharray={circ}
          strokeDashoffset={offset}
          className="transition-all duration-500"
        />
      </svg>
      <div className="absolute text-center">
        <span className="block font-mono text-xl font-black tabular-nums text-white">
          {Math.round(ratio * 100)}%
        </span>
        <span className="block text-[10px] font-semibold text-slate-300">
          {learned}/{total}
        </span>
      </div>
    </div>
  );
}

function PlanBar({ plan }: { plan: SessionPlanPhase[] }) {
  return (
    <div className="space-y-2.5">
      <div className="flex h-3 w-full overflow-hidden rounded-full bg-slate-200">
        {plan.map(phase => (
          <div
            key={phase.id}
            style={{ width: `${Math.max(4, phase.ratio * 100)}%` }}
            className={`${PHASE_COLORS[phase.id].split(' ')[0]} transition-all`}
            title={`${phase.label}: ${Math.max(1, Math.round(phase.seconds / 60))}分`}
          />
        ))}
      </div>
      <ol className="as-plan flex flex-wrap gap-2" aria-label="学習セッションの構成">
        {plan.map(phase => {
          const minutes = Math.max(1, Math.round(phase.seconds / 60));
          return (
            <li
              key={phase.id}
              style={{ flexGrow: Math.max(1, Math.round(phase.ratio * 100)) }}
              className="flex min-w-[110px] flex-col rounded-lg border border-slate-200 bg-white px-3 py-2 text-xs shadow-xs"
            >
              <span className="flex items-center gap-1.5 font-bold text-slate-900">
                <span className={`h-2 w-2 rounded-full ${PHASE_COLORS[phase.id].split(' ')[0]}`} />
                {phase.label}
              </span>
              <span className="mt-0.5 font-mono text-[11px] font-semibold text-slate-500">{minutes}分</span>
            </li>
          );
        })}
      </ol>
    </div>
  );
}

export function AdaptiveHome({
  course,
  model,
  analysis,
  settings,
  session,
  onStart,
  onResume,
  onNavigate,
}: AdaptiveHomeProps) {
  const now = Date.now();
  const stats = summary(model, analysis, now);
  const totalItems = model.available().length;
  const active = Boolean(session && !session.finished);
  const previewPlan = active && session?.plan ? session.plan : planSession(model, analysis, settings, now);
  const preview = active ? null : previewNextStep(model, analysis, settings, previewPlan, now);
  const firstItem = preview ? model.items.get(preview.itemId) : undefined;
  const activeTopic =
    settings.topic && model.available().some(item => item.topic === settings.topic)
      ? course.topics.find(topic => topic.id === settings.topic)?.title
      : undefined;

  const attempted = stats.daily.filter(event => event.generated);
  const dailyCorrect = attempted.filter(event => event.correct && !event.hints).length;
  const dailyHinted = stats.daily.filter(event => event.hints > 0).length;

  const kpiCards: Array<{ label: string; value: string; accent: string }> = [
    { label: '期限を迎えた復習', value: `${stats.due}件`, accent: 'border-t-indigo-600' },
    { label: '新規項目', value: `${stats.fresh}件`, accent: 'border-t-sky-500' },
    { label: '再学習が必要', value: `${stats.relearn}件`, accent: 'border-t-rose-500' },
    { label: '今日の自力正答率', value: percent(dailyCorrect, attempted.length), accent: 'border-t-emerald-600' },
    { label: '今日のヒント使用率', value: percent(dailyHinted, stats.daily.length), accent: 'border-t-amber-500' },
  ];

  return (
    <div className="space-y-5">
      <section className="overflow-hidden rounded-2xl border border-slate-800 bg-slate-950 p-6 text-white shadow-md sm:p-7">
        <div className="flex flex-col gap-6 sm:flex-row sm:items-center sm:justify-between">
          <div className="min-w-0 flex-1">
            <span className="inline-block rounded-full bg-indigo-500/20 px-2.5 py-0.5 text-[11px] font-bold tracking-wide text-indigo-300">
              ADAPTIVE STUDY ENGINE
            </span>
            <h1 tabIndex={-1} className="mt-2 text-2xl font-black tracking-tight text-white outline-none sm:text-3xl">
              {course.title}の学習
            </h1>
            {course.description && (
              <p className="mt-2 max-w-2xl text-sm leading-relaxed text-slate-300">{course.description}</p>
            )}
            <div className="mt-5 flex flex-wrap gap-3">
              <button
                type="button"
                onClick={active ? onResume : onStart}
                className="inline-flex cursor-pointer items-center gap-2 rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white shadow-sm transition hover:bg-indigo-500"
              >
                {active ? 'セッションを再開' : `${settings.minutes}分の学習を始める`}
                <ArrowRightIcon className="h-4 w-4" />
              </button>
              <button
                type="button"
                onClick={() => onNavigate('settings')}
                className="inline-flex cursor-pointer items-center gap-2 rounded-xl border border-slate-700 bg-slate-900 px-4 py-2.5 text-sm font-semibold text-slate-100 transition hover:border-slate-500 hover:bg-slate-800"
              >
                <SlidersIcon className="h-4 w-4" />
                学習設定
              </button>
            </div>
          </div>

          <div className="flex items-center gap-4 self-start rounded-xl border border-slate-800 bg-slate-900/90 px-4 py-3 sm:self-center">
            <MasteryRing learned={stats.learned} total={totalItems} />
            <div className="text-xs text-slate-300">
              <p className="font-bold text-white">習得・長期定着</p>
              <p className="mt-1 font-mono text-slate-400">全 {totalItems.toLocaleString()} 項目</p>
              {activeTopic && <p className="mt-1 text-indigo-300">範囲：{activeTopic}</p>}
            </div>
          </div>
        </div>

        {(preview && firstItem) && (
          <p className="mt-5 rounded-xl border border-slate-800 bg-slate-900/80 px-4 py-2.5 text-xs text-slate-300">
            <strong className="text-indigo-300">最初のおすすめ：</strong>
            {analysis.states.has(firstItem.id)
              ? firstItem.title
              : (course.topics.find(t => t.id === firstItem.topic)?.title ?? '事前問題')}
            {preview.reasons[0] ? `　·　${preview.reasons[0]}` : ''}
          </p>
        )}

        {stats.misconceptions.length > 0 && (
          <p className="mt-3 flex items-center gap-2 rounded-xl border border-rose-500/40 bg-rose-500/15 px-4 py-2.5 text-xs font-semibold text-rose-200">
            <AlertIcon className="h-4 w-4 shrink-0 text-rose-300" />
            確信度の高い誤答（誤概念候補）が {stats.misconceptions.length} 件あります。次の学習で優先的に確認します。
          </p>
        )}
      </section>

      <dl className="grid grid-cols-2 gap-3 sm:grid-cols-3 lg:grid-cols-5">
        {kpiCards.map(card => (
          <div
            key={card.label}
            className={`rounded-xl border border-slate-200 border-t-4 bg-white px-4 py-3.5 shadow-xs ${card.accent}`}
          >
            <dt className="text-xs font-semibold text-slate-500">{card.label}</dt>
            <dd className="mt-1 font-mono text-2xl font-extrabold tabular-nums text-slate-900">{card.value}</dd>
          </div>
        ))}
      </dl>

      {previewPlan.length > 0 && (
        <details open className="rounded-xl border border-slate-200 bg-white p-5 shadow-xs">
          <summary className="cursor-pointer text-sm font-bold text-slate-900">
            本日のセッション時間配分（動的調整）
          </summary>
          <div className="mt-4 space-y-2.5">
            <PlanBar plan={previewPlan} />
            <p className="text-xs text-slate-500">復習期限数・新規項目数・学習目標に応じて配分を自動調整しています（目安値）。</p>
          </div>
        </details>
      )}

      <div className="grid gap-3 sm:grid-cols-2">
        <button
          type="button"
          onClick={() => onNavigate('analysis')}
          className="group flex cursor-pointer items-center justify-between rounded-xl border border-slate-200 bg-white px-5 py-4 text-left shadow-xs transition hover:border-indigo-300 hover:bg-indigo-50/40"
        >
          <span className="flex items-center gap-3">
            <span className="inline-flex h-10 w-10 items-center justify-center rounded-lg bg-indigo-50 text-indigo-600">
              <BarChartIcon className="h-5 w-5" />
            </span>
            <span>
              <span className="block text-sm font-bold text-slate-900">学習分析</span>
              <span className="block text-xs text-slate-500">到達ライン・7日復習負荷・メタ認知</span>
            </span>
          </span>
          <ArrowRightIcon className="h-4 w-4 text-slate-400 transition-transform group-hover:translate-x-0.5 group-hover:text-indigo-600" />
        </button>

        <button
          type="button"
          onClick={() => onNavigate('map')}
          className="group flex cursor-pointer items-center justify-between rounded-xl border border-slate-200 bg-white px-5 py-4 text-left shadow-xs transition hover:border-sky-300 hover:bg-sky-50/40"
        >
          <span className="flex items-center gap-3">
            <span className="inline-flex h-10 w-10 items-center justify-center rounded-lg bg-sky-50 text-sky-600">
              <LayersIcon className="h-5 w-5" />
            </span>
            <span>
              <span className="block text-sm font-bold text-slate-900">知識マップ</span>
              <span className="block text-xs text-slate-500">前提関係グラフ・混同しやすい概念</span>
            </span>
          </span>
          <ArrowRightIcon className="h-4 w-4 text-slate-400 transition-transform group-hover:translate-x-0.5 group-hover:text-sky-600" />
        </button>
      </div>
    </div>
  );
}
