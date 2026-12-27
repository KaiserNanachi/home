import { useMemo, useRef, useState } from 'react';
import { safeInternalHref } from '@/lib/security';
import { DependencyGraph } from './DependencyGraph';
import {
  AXES,
  level,
  probability,
  type AdaptiveAnalysis,
  type AdaptiveCourse,
  type AdaptiveItem,
  type AdaptiveSettings,
  type CompiledModel,
  type MasteryStatus,
} from './engine';
import { formatDate, itemDisplayTitle, percent, scoreText, STATUS_COLORS } from './helpers';

interface AdaptiveKnowledgeMapProps {
  course: AdaptiveCourse;
  model: CompiledModel;
  analysis: AdaptiveAnalysis;
  settings: AdaptiveSettings;
}

const STATUSES: MasteryStatus[] = ['未学習', '学習済み', '再学習が必要', '習得済み', '長期定着済み'];

export function AdaptiveKnowledgeMap({
  course,
  model,
  analysis,
  settings,
}: AdaptiveKnowledgeMapProps) {
  const available = model.available();
  const [topic, setTopic] = useState(
    available.some(item => item.topic === settings.topic) ? settings.topic : ''
  );
  const [search, setSearch] = useState('');
  const [status, setStatus] = useState('');
  const [offset, setOffset] = useState(0);
  const [openId, setOpenId] = useState<string | null>(null);
  const summaryRefs = useRef<Record<string, HTMLElement | null>>({});

  const availableTopics = useMemo(
    () => course.topics.filter(entry => available.some(item => item.topic === entry.id)),
    [course.topics, available]
  );

  const filtered = useMemo(() => {
    const query = search.trim().toLocaleLowerCase();
    return available.filter(
      item =>
        (!topic || item.topic === topic) &&
        (!status || level(item, analysis.states.get(item.id)) === status) &&
        (!query || itemDisplayTitle(item).toLocaleLowerCase().includes(query))
    );
  }, [available, topic, status, search, analysis.states]);

  const visible = filtered.slice(offset, offset + 20);
  const hasConnectedEdges = useMemo(() => {
    const visibleIds = new Set(available.map(i => i.id));
    return available.some(i => (i.prerequisites ?? []).some(p => visibleIds.has(p)));
  }, [available]);

  const focusItem = (target: AdaptiveItem) => {
    setTopic('');
    setStatus('');
    setSearch(itemDisplayTitle(target));
    setOffset(0);
    setOpenId(target.id);
    window.setTimeout(() => {
      summaryRefs.current[target.id]?.focus();
    }, 0);
  };

  return (
    <section className="rounded-xl border border-border bg-surface p-6 shadow-sm space-y-5">
      <h1 tabIndex={-1} className="text-2xl font-bold text-ink outline-none">知識マップ</h1>

      {hasConnectedEdges && (
        <details open={available.length <= 30} className="rounded-lg border border-border bg-paper/60 p-4">
          <summary className="cursor-pointer text-sm font-semibold text-ink">前提知識の依存関係グラフ</summary>
          <div className="mt-3">
            <DependencyGraph model={model} analysis={analysis} available={available} onSelect={focusItem} />
          </div>
        </details>
      )}

      <div className="grid gap-3 sm:grid-cols-3">
        <label className="grid gap-1 text-sm font-medium text-ink">
          テーマ
          <select
            value={topic}
            onChange={e => { setTopic(e.target.value); setOffset(0); }}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          >
            <option value="">すべて</option>
            {availableTopics.map(entry => (
              <option key={entry.id} value={entry.id}>{entry.title}</option>
            ))}
          </select>
        </label>

        <label className="grid gap-1 text-sm font-medium text-ink">
          項目名
          <input
            type="search"
            value={search}
            onChange={e => { setSearch(e.target.value); setOffset(0); }}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          />
        </label>

        <label className="grid gap-1 text-sm font-medium text-ink">
          習熟状態
          <select
            value={status}
            onChange={e => { setStatus(e.target.value); setOffset(0); }}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          >
            <option value="">すべて</option>
            {STATUSES.map(value => (
              <option key={value} value={value}>{value}</option>
            ))}
          </select>
        </label>
      </div>

      <div className="as-map space-y-2.5">
        <p role="status" className="text-xs text-muted">
          {filtered.length > 0
            ? `${offset + 1}–${offset + visible.length} / ${filtered.length}項目`
            : '条件に合う項目がありません。'}
        </p>

        {visible.map(item => {
          const state = analysis.states.get(item.id);
          const itemStatus = level(item, state);
          const prereqs = (item.prerequisites ?? [])
            .map(id => model.items.get(id))
            .filter((entry): entry is AdaptiveItem => entry != null);
          const confusables = (item.confusables ?? [])
            .map(id => model.items.get(id))
            .filter((entry): entry is AdaptiveItem => entry != null && available.includes(entry));
          const chance = item.kind === 'memory' ? probability(state, Date.now()) : null;
          const safeRef = item.reference ? safeInternalHref(item.reference) : null;

          return (
            <details
              key={item.id}
              open={openId === item.id}
              onToggle={e => {
                if ((e.target as HTMLDetailsElement).open) setOpenId(item.id);
                else if (openId === item.id) setOpenId(null);
              }}
              className="rounded-xl border border-slate-200 bg-slate-50/70 px-4 py-3 transition hover:border-slate-300"
            >
              <summary
                ref={el => { summaryRefs.current[item.id] = el; }}
                className="flex cursor-pointer flex-wrap items-center justify-between gap-2 text-sm font-semibold text-slate-900"
              >
                <span>{itemDisplayTitle(item)}</span>
                <span
                  className="inline-flex items-center gap-1.5 rounded-full border px-2.5 py-0.5 text-xs font-semibold"
                  style={{
                    backgroundColor: STATUS_COLORS[itemStatus].fill,
                    borderColor: STATUS_COLORS[itemStatus].stroke,
                    color: STATUS_COLORS[itemStatus].text,
                  }}
                >
                  <span
                    className="h-2 w-2 rounded-full"
                    style={{
                      backgroundColor:
                        itemStatus === '長期定着済み'
                          ? STATUS_COLORS[itemStatus].text
                          : STATUS_COLORS[itemStatus].stroke,
                    }}
                  />
                  {itemStatus}
                </span>
              </summary>
              <div className="mt-3 space-y-3 text-sm">
                {prereqs.length > 0 && (
                  <div>
                    <h3 className="text-xs font-bold text-muted">前提知識</h3>
                    <div className="mt-1 flex flex-wrap gap-2">
                      {prereqs.map(req => (
                        <button
                          key={req.id}
                          type="button"
                          onClick={() => focusItem(req)}
                          className="cursor-pointer rounded-md border border-border-strong bg-surface px-2.5 py-1 text-xs font-medium text-ink hover:bg-subtle"
                        >
                          {itemDisplayTitle(req)} · {level(req, analysis.states.get(req.id))}
                        </button>
                      ))}
                    </div>
                  </div>
                )}

                {confusables.length > 0 && (
                  <div>
                    <h3 className="text-xs font-bold text-muted">混同しやすい概念（交互学習対象）</h3>
                    <div className="mt-1 flex flex-wrap gap-2">
                      {confusables.map(other => (
                        <button
                          key={other.id}
                          type="button"
                          onClick={() => focusItem(other)}
                          className="cursor-pointer rounded-md border border-border-strong bg-surface px-2.5 py-1 text-xs font-medium text-ink hover:bg-subtle"
                        >
                          {itemDisplayTitle(other)} · {level(other, analysis.states.get(other.id))}
                        </button>
                      ))}
                    </div>
                  </div>
                )}

                {state && (
                  <div className="space-y-1.5 text-xs text-ink">
                    {state.due != null && state.last != null && (
                      <p>次回復習　{formatDate(state.due)} ｜ 最終回答　{formatDate(state.last)}</p>
                    )}
                    <p className="flex flex-wrap items-center gap-1.5">
                      <span className="as-badge as-observed inline-flex rounded-full border border-accent/40 bg-accent-soft px-2 py-0.5 font-semibold text-accent">
                        実測
                      </span>
                      <span>
                        回答 {state.total}件 ｜ 正答 {state.correct}件 ｜ 誤答 {state.total - state.correct}件 ｜ 連続正答 {state.streak}回
                      </span>
                    </p>
                    {chance !== null && (
                      <p className="flex flex-wrap items-center gap-1.5">
                        <span className="as-badge as-estimated inline-flex rounded-full border border-blue/40 bg-blue-soft px-2 py-0.5 font-semibold text-blue">
                          モデル推定
                        </span>
                        <span>
                          想起確率 {percent(chance, 1)} ｜ 難易度 {state.difficulty.toFixed(1)}/10 ｜ 安定性 {state.stability.toFixed(1)}日
                        </span>
                      </p>
                    )}
                    {state.misconception && (
                      <p className="rounded border border-warm/40 bg-warm-soft px-2.5 py-1 font-medium text-warm">
                        確信度の高い誤答の再確認が必要です。
                      </p>
                    )}
                  </div>
                )}

                <div className="overflow-x-auto rounded-md border border-border">
                  <table className="w-full text-left text-xs">
                    <thead className="bg-subtle text-muted">
                      <tr>
                        <th scope="col" className="px-2.5 py-1.5">能力</th>
                        <th scope="col" className="px-2.5 py-1.5">正答 / 独立した回答</th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-border bg-surface">
                      {(Object.entries(AXES) as [keyof typeof AXES, string][]).map(([axis, name]) => (
                        <tr key={axis}>
                          <td className="px-2.5 py-1.5">{name}</td>
                          <td className="px-2.5 py-1.5">{scoreText(state?.axes[axis])}</td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>

                {safeRef && (
                  <a href={safeRef} className="inline-block text-xs font-semibold text-accent underline underline-offset-2">
                    教材を開く
                  </a>
                )}
              </div>
            </details>
          );
        })}

        {filtered.length > 20 && (
          <div className="flex gap-3 pt-2">
            <button
              type="button"
              disabled={offset === 0}
              onClick={() => setOffset(Math.max(0, offset - 20))}
              className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle disabled:cursor-not-allowed disabled:opacity-50"
            >
              前の項目
            </button>
            <button
              type="button"
              disabled={offset + 20 >= filtered.length}
              onClick={() => setOffset(offset + 20)}
              className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle disabled:cursor-not-allowed disabled:opacity-50"
            >
              次の項目
            </button>
          </div>
        )}
      </div>
    </section>
  );
}
