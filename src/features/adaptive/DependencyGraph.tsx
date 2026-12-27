import {
  level,
  type AdaptiveAnalysis,
  type AdaptiveItem,
  type CompiledModel,
  type MasteryStatus,
} from './engine';
import { itemDisplayTitle, STATUS_COLORS } from './helpers';

interface DependencyGraphProps {
  model: CompiledModel;
  analysis: AdaptiveAnalysis;
  available: AdaptiveItem[];
  onSelect: (item: AdaptiveItem) => void;
}

export function DependencyGraph({ model, analysis, available, onSelect }: DependencyGraphProps) {
  const visibleIds = new Set(available.map(item => item.id));
  const connected = new Set<string>();
  for (const item of available) {
    const prereqs = (item.prerequisites ?? []).filter(id => visibleIds.has(id));
    if (prereqs.length) {
      connected.add(item.id);
      prereqs.forEach(id => connected.add(id));
    }
  }
  if (!connected.size) return null;

  const nodes = available.filter(item => connected.has(item.id));
  const depth = new Map<string, number>();
  const visit = (id: string, stack = new Set<string>()): number => {
    const cached = depth.get(id);
    if (cached !== undefined) return cached;
    if (stack.has(id)) return 0;
    stack.add(id);
    const item = model.items.get(id);
    const prereqs = (item?.prerequisites ?? []).filter(p => connected.has(p));
    const d = prereqs.length ? Math.max(...prereqs.map(p => visit(p, stack))) + 1 : 0;
    stack.delete(id);
    depth.set(id, d);
    return d;
  };
  nodes.forEach(item => visit(item.id));

  const columns = new Map<number, AdaptiveItem[]>();
  for (const item of nodes) {
    const col = depth.get(item.id) ?? 0;
    const list = columns.get(col) ?? [];
    list.push(item);
    columns.set(col, list);
  }

  const maxCol = Math.max(...columns.keys());
  const maxRows = Math.max(...[...columns.values()].map(list => list.length));
  const colW = 165;
  const rowH = 54;
  const nodeW = 136;
  const nodeH = 34;
  const padX = 16;
  const padY = 18;
  const width = (maxCol + 1) * colW + padX * 2;
  const height = maxRows * rowH + padY * 2;

  const coords = new Map<string, { x: number; y: number }>();
  for (const [col, list] of columns.entries()) {
    const offsetY = ((maxRows - list.length) * rowH) / 2;
    list.forEach((item, row) => {
      coords.set(item.id, { x: padX + col * colW, y: padY + offsetY + row * rowH });
    });
  }

  const edges: Array<{ key: string; d: string }> = [];
  for (const item of nodes) {
    const to = coords.get(item.id);
    if (!to) continue;
    for (const prereq of item.prerequisites ?? []) {
      const from = coords.get(prereq);
      if (!from) continue;
      const x1 = from.x + nodeW;
      const y1 = from.y + nodeH / 2;
      const x2 = to.x;
      const y2 = to.y + nodeH / 2;
      const mid = (x1 + x2) / 2;
      edges.push({ key: `${prereq}->${item.id}`, d: `M${x1},${y1} C${mid},${y1} ${mid},${y2} ${x2},${y2}` });
    }
  }

  return (
    <div className="space-y-3">
      <p className="text-sm text-muted">ノードをクリックすると下の詳細カードへ移動します。矢印は前提知識の向きです。</p>
      <div className="flex flex-wrap gap-2">
        {(Object.keys(STATUS_COLORS) as MasteryStatus[]).map(status => {
          const style = STATUS_COLORS[status];
          return (
            <span
              key={status}
              className="inline-flex items-center rounded-full border px-2.5 py-0.5 text-xs font-medium"
              style={{ backgroundColor: style.fill, borderColor: style.stroke, color: style.text }}
            >
              {status}
            </span>
          );
        })}
      </div>
      <div className="overflow-x-auto rounded-lg border border-border bg-paper p-2">
        <svg viewBox={`0 0 ${width} ${height}`} width={width} height={height} className="as-graph max-w-none" role="img" aria-label="概念の前提関係グラフ">
          <defs>
            <marker id="as-arrow" markerWidth="7" markerHeight="7" refX="6" refY="3.5" orient="auto">
              <path d="M0,0 L7,3.5 L0,7 Z" fill="#8b9183" />
            </marker>
          </defs>
          {edges.map(edge => (
            <path key={edge.key} d={edge.d} fill="none" stroke="#8b9183" strokeWidth="1.5" markerEnd="url(#as-arrow)" />
          ))}
          {nodes.map(item => {
            const pos = coords.get(item.id);
            if (!pos) return null;
            const status = level(item, analysis.states.get(item.id));
            const style = STATUS_COLORS[status];
            const label = itemDisplayTitle(item);
            const shortLabel = label.length > 11 ? `${label.slice(0, 10)}…` : label;
            return (
              <g
                key={item.id}
                className="as-graph-node cursor-pointer outline-none"
                tabIndex={0}
                role="button"
                aria-label={`${label}（${status}）`}
                onClick={() => onSelect(item)}
                onKeyDown={event => {
                  if (event.key === 'Enter' || event.key === ' ') {
                    event.preventDefault();
                    onSelect(item);
                  }
                }}
              >
                <rect x={pos.x} y={pos.y} width={nodeW} height={nodeH} rx={8} fill={style.fill} stroke={style.stroke} strokeWidth={1.6} />
                <text x={pos.x + nodeW / 2} y={pos.y + 21} textAnchor="middle" fill={style.text} fontSize="11.5" fontWeight="600">
                  {shortLabel}
                </text>
              </g>
            );
          })}
        </svg>
      </div>
    </div>
  );
}
