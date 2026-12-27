import { CheckIcon, TargetIcon } from '@/components/Icons';
import {
  CAUSES,
  level,
  readiness,
  summary,
  type AdaptiveAnalysis,
  type AdaptiveCourse,
  type CompiledModel,
  type EnrichedEvent,
} from './engine';
import { formatDate, percent, scoreText, startOfToday } from './helpers';

interface AdaptiveAnalysisProps {
  course: AdaptiveCourse;
  model: CompiledModel;
  analysis: AdaptiveAnalysis;
}

function SimpleTable({ headers, rows }: { headers: string[]; rows: string[][] }) {
  return (
    <div className="overflow-x-auto rounded-xl border border-slate-200">
      <table className="w-full text-left text-sm">
        <thead className="bg-slate-100 text-xs text-slate-600">
          <tr>
            {headers.map(h => (
              <th key={h} scope="col" className="px-3.5 py-2.5 font-bold">{h}</th>
            ))}
          </tr>
        </thead>
        <tbody className="divide-y divide-slate-200 bg-white">
          {rows.map((row, rIdx) => (
            <tr key={rIdx} className="hover:bg-slate-50">
              {row.map((cell, cIdx) => (
                <td key={cIdx} className="px-3.5 py-2.5 tabular-nums">{cell}</td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

function WorkloadBarChart({ data }: { data: Array<{ label: string; count: number }> }) {
  const max = Math.max(1, ...data.map(d => d.count));
  const width = 560;
  const height = 160;
  const padX = 28;
  const padTop = 22;
  const padBottom = 30;
  const chartW = width - padX * 2;
  const chartH = height - padTop - padBottom;
  const slotW = chartW / data.length;
  const barW = Math.min(44, slotW * 0.56);

  return (
    <svg viewBox={`0 0 ${width} ${height}`} role="img" aria-label="今後7日間の復習負荷グラフ" className="w-full rounded-xl border border-slate-200 bg-slate-50 p-2">
      <line x1={padX} x2={width - padX} y1={padTop + chartH} y2={padTop + chartH} stroke="#cbd5e1" strokeWidth="1" />
      {data.map((d, idx) => {
        const barH = d.count > 0 ? Math.max(6, (d.count / max) * chartH) : 2;
        const cx = padX + idx * slotW + slotW / 2;
        const x = cx - barW / 2;
        const y = padTop + chartH - barH;
        return (
          <g key={d.label}>
            <rect
              x={x}
              y={y}
              width={barW}
              height={barH}
              rx={6}
              fill={idx === 0 && d.count > 0 ? '#e11d48' : d.count > 0 ? '#4f46e5' : '#cbd5e1'}
            />
            <text x={cx} y={y - 6} textAnchor="middle" fontSize="11" fontWeight="700" fill="#0f172a">
              {d.count}
            </text>
            <text x={cx} y={height - 10} textAnchor="middle" fontSize="10.5" fill="#475569">
              {d.label}
            </text>
          </g>
        );
      })}
    </svg>
  );
}

export function AdaptiveAnalysisView({ course, model, analysis }: AdaptiveAnalysisProps) {
  const now = Date.now();
  const { native, learned, memory, misconceptions, calibration } = summary(model, analysis, now);
  const results = (events: EnrichedEvent[]) => [
    String(events.filter(e => e.correct).length),
    String(events.length),
    percent(events.filter(e => e.correct).length, events.length),
    String(events.filter(e => e.method === 'self').length),
  ];

  const initial = native.filter(e => e.firstSeen && !e.hints && e.generated);
  const transfer = initial.filter(e => e.axis === 'transfer');
  const time = native.reduce((sum, e) => sum + (e.seconds ?? 0), 0);
  const efficiency = time
    ? `${((learned * 3600) / time).toLocaleString('ja-JP', { maximumFractionDigits: 1 })}項目 / 回答1時間`
    : '未測定';

  const intervals = ['1日以上3日未満', '3日以上7日未満', '7日以上30日未満', '30日以上'];
  const retained = [0, 1, 2, 3].map(() => ({ correct: 0, total: 0, self: 0 }));
  for (const state of analysis.states.values()) {
    state.retention.forEach((rate, idx) => {
      retained[idx]!.correct += rate.correct;
      retained[idx]!.total += rate.total;
      retained[idx]!.self += rate.self;
    });
  }

  const risk = memory.length
    ? `${percent(memory.reduce((a, b) => a + b, 0), memory.length)}（${memory.length}項目）`
    : '未推定';

  const errors = native.filter(e => !e.correct);
  const load = new Map<number, number>();
  const todayMs = startOfToday(now);
  for (const state of analysis.states.values()) {
    const day = state.due != null && state.due > now ? startOfToday(state.due) : todayMs;
    load.set(day, (load.get(day) ?? 0) + 1);
  }
  const upcomingChart = Array.from({ length: 7 }, (_, index) => {
    const date = new Date(todayMs);
    date.setDate(date.getDate() + index);
    return {
      label: index ? date.toLocaleDateString('ja-JP', { month: 'numeric', day: 'numeric' }) : '本日',
      longLabel: index ? date.toLocaleDateString('ja-JP', { month: 'numeric', day: 'numeric' }) : '本日（期限超過を含む）',
      count: load.get(+date) ?? 0,
    };
  });

  const topicProgress = course.topics.map(topic => {
    const items = model.available().filter(item => item.topic === topic.id);
    const seen = items.filter(item => analysis.states.has(item.id)).length;
    const mastered = items.filter(item => ['習得済み', '長期定着済み'].includes(level(item, analysis.states.get(item.id)))).length;
    return { title: topic.title, total: items.length, seen, mastered };
  });

  const ready = readiness(model, analysis, now);

  return (
    <section className="space-y-5 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
      <div className="flex flex-wrap items-end justify-between gap-3">
        <div>
          <h1 tabIndex={-1} className="text-2xl font-black text-slate-900 outline-none">学習分析</h1>
          <p className="mt-1 text-xs text-slate-500">実測データとモデル推定値を明確に区別して表示しています。</p>
        </div>
        <div className="flex flex-wrap items-center gap-2 text-xs">
          <span className="as-badge as-observed inline-flex rounded-full border border-emerald-300 bg-emerald-50 px-2.5 py-0.5 font-bold text-emerald-700">
            実測
          </span>
          <span className="as-badge as-estimated inline-flex rounded-full border border-sky-300 bg-sky-50 px-2.5 py-0.5 font-bold text-sky-700">
            モデル推定
          </span>
        </div>
      </div>

      {/* 2x2 Readiness Status Cards */}
      <details open className="space-y-3 rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="flex cursor-pointer items-center gap-2 text-sm font-extrabold text-slate-900">
          <TargetIcon className="h-4 w-4 text-indigo-600" />
          合格・到達ライン確認（{ready.metCount}/4 達成）
        </summary>
        <p className="text-xs text-slate-500">
          合格を保証する予測値ではなく、記憶・初見応用・長期定着・誤概念解消の実測基準です。
        </p>
        <div className="grid gap-3 sm:grid-cols-2">
          {ready.checks.map(c => (
            <div
              key={c.id}
              className={`rounded-xl border p-4 shadow-xs ${
                c.met ? 'border-emerald-300 bg-emerald-50/70' : 'border-slate-200 bg-white'
              }`}
            >
              <div className="flex items-start justify-between gap-2">
                <span className="text-xs font-bold text-slate-700">{c.label}</span>
                <span
                  className={`inline-flex items-center gap-1 rounded-full px-2 py-0.5 text-[10px] font-bold ${
                    c.met ? 'bg-emerald-600 text-white' : 'bg-slate-200 text-slate-600'
                  }`}
                >
                  {c.met && <CheckIcon className="h-3 w-3" />}
                  {c.met ? '達成' : '未達'}
                </span>
              </div>
              <p className="mt-2 font-mono text-lg font-extrabold tabular-nums text-slate-900">{c.value}</p>
              <p className="mt-0.5 text-[11px] text-slate-500">目標目安：{c.target}</p>
            </div>
          ))}
        </div>
        {ready.priorities.length > 0 && (
          <div className="pt-1">
            <h3 className="text-xs font-bold text-slate-700">次に優先して強化すべき項目</h3>
            <ul className="mt-1.5 flex flex-wrap gap-2">
              {ready.priorities.map(p => (
                <li
                  key={p.itemId}
                  className="rounded-lg border border-rose-200 bg-rose-50 px-2.5 py-1 text-xs font-semibold text-rose-800"
                >
                  {p.title}（{p.status}）
                </li>
              ))}
            </ul>
          </div>
        )}
      </details>

      {/* 7-day Workload Visual Chart */}
      <details open className="rounded-xl border border-slate-200 bg-white p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">今後7日間の復習負荷</summary>
        <div className="mt-3 space-y-3">
          <WorkloadBarChart data={upcomingChart} />
          <SimpleTable
            headers={['復習予定', '項目数']}
            rows={upcomingChart.map(d => [d.longLabel, String(d.count)])}
          />
        </div>
      </details>

      <SimpleTable
        headers={['実測・自己評価の記録', '正答', '回答', '正答率', '自己評価']}
        rows={[
          ['初見・自力', ...results(initial)],
          ['初見への応用・自力', ...results(transfer)],
        ]}
      />

      <details className="rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">経過日数別の再現率（実測）</summary>
        <div className="mt-3">
          <SimpleTable
            headers={['前回の再現からの経過', '正答 / 回答', '正答率']}
            rows={intervals.map((label, idx) => [
              label,
              scoreText(retained[idx]),
              percent(retained[idx]!.correct, retained[idx]!.total),
            ])}
          />
        </div>
      </details>

      <details className="rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">語彙・用語の想起確率（モデル推定）</summary>
        <div className="mt-3 space-y-2 rounded-xl border border-sky-200 bg-sky-50 p-4 text-sm text-slate-800">
          <span className="as-badge as-estimated inline-flex rounded-full border border-sky-300 bg-white px-2.5 py-0.5 text-xs font-bold text-sky-700">
            モデル推定
          </span>
          <p>平均 {risk}。自力再現を記録できた記憶項目を対象とする、FSRS型べき乗忘却モデルによる推定値です（実測値ではありません）。</p>
          <p className="text-xs text-slate-600">上の「経過日数別の再現率」は実際の回答結果に基づく実測値です。</p>
        </div>
      </details>

      <details className="rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">確信度と正答の関係（メタ認知）</summary>
        <div className="mt-3 space-y-2">
          <SimpleTable
            headers={['確信度', '正答', '回答', '正答率', '自己評価']}
            rows={['低い', '中程度', '高い'].map((label, idx) => [
              label,
              ...results(native.filter(e => e.confidence === idx + 1)),
            ])}
          />
          <p className="text-xs text-slate-600">
            {calibration.rated > 0 && calibration.brier !== null
              ? `過信（高確信で誤答）：${percent(calibration.overconfident, calibration.highTotal)}（${calibration.overconfident}/${calibration.highTotal}） ｜ 過小評価（低確信で正答）：${percent(calibration.underconfident, calibration.lowTotal)} ｜ キャリブレーション誤差目安：${calibration.brier.toFixed(2)}`
              : '確信度を入力して回答すると、メタ認知の精度（過信・過小評価）を分析できます。'}
          </p>
        </div>
      </details>

      <details className="rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">
          優先修正が必要な誤概念（{misconceptions.length}件）
        </summary>
        <div className="mt-3">
          {misconceptions.length > 0 ? (
            <SimpleTable
              headers={['項目', '記録日時', '原因']}
              rows={misconceptions.map(entry => [entry.title, formatDate(entry.at), entry.cause ?? '未分類'])}
            />
          ) : (
            <p className="text-sm text-slate-500">現在、優先修正が必要な高確信誤答はありません。</p>
          )}
        </div>
      </details>

      <details className="rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">誤答の原因</summary>
        <div className="mt-3">
          <SimpleTable
            headers={['誤答原因（自己申告）', '件数']}
            rows={[...CAUSES, null].map(cause => [
              cause ?? '未分類',
              String(errors.filter(e => e.cause === cause).length),
            ])}
          />
        </div>
      </details>

      <details className="rounded-xl border border-slate-200 bg-slate-50 p-4">
        <summary className="cursor-pointer text-sm font-bold text-slate-900">範囲別の習熟状況</summary>
        <div className="mt-3 space-y-3">
          {topicProgress.map(tp => {
            const seenPct = tp.total ? Math.round((tp.seen / tp.total) * 100) : 0;
            const mastPct = tp.total ? Math.round((tp.mastered / tp.total) * 100) : 0;
            return (
              <div key={tp.title} className="rounded-lg border border-slate-200 bg-white p-3">
                <div className="flex flex-wrap justify-between gap-2 text-xs font-semibold text-slate-800">
                  <span>{tp.title}</span>
                  <span className="font-mono tabular-nums text-slate-500">
                    記録 {tp.seen} / 習得 {tp.mastered}（全 {tp.total}）
                  </span>
                </div>
                <div className="mt-2 h-2 overflow-hidden rounded-full bg-slate-100">
                  <div className="relative h-full w-full">
                    <div className="absolute inset-y-0 left-0 bg-sky-200" style={{ width: `${seenPct}%` }} />
                    <div className="absolute inset-y-0 left-0 bg-emerald-600" style={{ width: `${mastPct}%` }} />
                  </div>
                </div>
              </div>
            );
          })}
          <p className="text-xs text-slate-500">
            現在の習得数を累積回答時間で割った目安　{efficiency}。教材を読む時間と旧履歴を含みません。
          </p>
        </div>
      </details>
    </section>
  );
}
