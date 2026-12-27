import { useId, useState, type MouseEvent, type ReactNode } from 'react';
import { COLORS, tickFmt } from './math';

export interface PlotPoint {
  x: number;
  y: number;
  color?: string;
}

export interface PlotSegment {
  lo: number;
  hi: number;
  y: number;
  color?: string;
}

export type PlotSeries =
  | { kind?: 'line'; values: PlotPoint[]; color?: string; width?: number; dash?: boolean; area?: (p: PlotPoint) => boolean }
  | { kind: 'bars'; values: PlotPoint[]; step?: number; color?: string; opacity?: number }
  | { kind: 'points'; values: PlotPoint[]; color?: string; r?: number }
  | { kind: 'segments'; values: PlotSegment[]; color?: string };

export interface StatPlotProps {
  series: PlotSeries[];
  xd?: [number, number];
  yd?: [number, number];
  vlines?: Array<{ x: number; color?: string }>;
  hlines?: Array<{ y: number; color?: string }>;
  xlabel: string;
  ylabel: string;
  width?: number;
  height?: number;
  square?: boolean;
  aria?: string;
  maxWidth?: number;
}

export function StatPlot({
  series,
  xd: xdProp,
  yd: ydProp,
  vlines = [],
  hlines = [],
  xlabel,
  ylabel,
  width = 640,
  height: heightProp = 290,
  square = false,
  aria,
  maxWidth,
}: StatPlotProps) {
  const clipId = useId().replace(/:/g, '');
  const [hoverPoint, setHoverPoint] = useState<{ x: number; y: number; color: string } | null>(null);

  const W = width;
  const H = square ? W - 20 : heightProp;
  const margin = { l: 62, r: 20, t: 24, b: 54 };
  const x0 = margin.l;
  const x1 = W - margin.r;
  const y0 = H - margin.b;
  const y1 = margin.t;

  const xs: number[] = [];
  const ys: number[] = [];
  const hoverPool: Array<{ x: number; y: number; color: string }> = [];

  for (const s of series) {
    if (s.kind === 'segments') {
      for (const seg of s.values) {
        xs.push(seg.lo, seg.hi);
        ys.push(seg.y);
      }
    } else {
      const col = s.color ?? COLORS.green;
      for (const pt of s.values) {
        if (Number.isFinite(pt.x) && Number.isFinite(pt.y)) {
          xs.push(pt.x);
          ys.push(pt.y);
          hoverPool.push({ x: pt.x, y: pt.y, color: pt.color ?? col });
        }
      }
    }
  }

  let xd: [number, number] = xdProp ? [xdProp[0], xdProp[1]] : [Math.min(...xs, 0), Math.max(...xs, 1)];
  let yd: [number, number] = ydProp ? [ydProp[0], ydProp[1]] : [Math.min(0, ...ys), Math.max(...ys, 1)];
  if (!Number.isFinite(xd[0]) || !Number.isFinite(xd[1]) || xd[0] === xd[1]) xd = [0, 1];
  if (!Number.isFinite(yd[0]) || !Number.isFinite(yd[1]) || yd[0] === yd[1]) yd = [0, 1];
  if (!ydProp) {
    const pad = (yd[1] - yd[0]) * 0.12;
    yd = [yd[0] < 0 ? yd[0] - pad : 0, yd[1] + pad];
  }

  const sx = (v: number) => x0 + ((v - xd[0]) / (xd[1] - xd[0])) * (x1 - x0);
  const sy = (v: number) => y0 - ((v - yd[0]) / (yd[1] - yd[0])) * (y0 - y1);

  const handleMouseMove = (event: MouseEvent<SVGSVGElement>) => {
    if (!hoverPool.length) return;
    const rect = event.currentTarget.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    const mx = ((event.clientX - rect.left) / rect.width) * W;
    const my = ((event.clientY - rect.top) / rect.height) * H;
    if (mx < x0 || mx > x1 || my < y1 || my > y0) {
      setHoverPoint(null);
      return;
    }
    let best = hoverPool[0]!;
    let bestDist = Infinity;
    for (const pt of hoverPool) {
      const dx = sx(pt.x) - mx;
      const dy = sy(pt.y) - my;
      const dist = dx * dx + dy * dy;
      if (dist < bestDist) {
        bestDist = dist;
        best = pt;
      }
    }
    setHoverPoint(best);
  };

  return (
    <div className="my-3 w-full" style={maxWidth ? { maxWidth, marginInline: 'auto' } : undefined}>
      <div className="mb-1.5 flex min-h-[22px] items-center justify-end">
        {hoverPoint ? (
          <span className="inline-flex items-center gap-2 rounded-full border border-slate-200 bg-slate-900 px-2.5 py-0.5 font-mono text-[11px] font-semibold text-white shadow-xs">
            <span className="h-2 w-2 rounded-full" style={{ backgroundColor: hoverPoint.color }} />
            x = {tickFmt(hoverPoint.x)}　y = {tickFmt(hoverPoint.y)}
          </span>
        ) : hoverPool.length > 0 ? (
          <span className="text-[11px] text-slate-400">グラフ上をホバーすると値を表示</span>
        ) : null}
      </div>

      <svg
        viewBox={`0 0 ${W} ${H}`}
        role="img"
        aria-label={aria ?? `${xlabel}と${ylabel}`}
        onMouseMove={handleMouseMove}
        onMouseLeave={() => setHoverPoint(null)}
        className="block h-auto w-full rounded-xl border border-slate-200 bg-white text-[11px] fill-muted"
      >
        <defs>
          <clipPath id={clipId}>
            <rect x={x0} y={y1} width={x1 - x0} height={y0 - y1} />
          </clipPath>
        </defs>

        {[0, 1, 2, 3, 4].map(i => {
          const v = yd[0] + ((yd[1] - yd[0]) * i) / 4;
          const py = sy(v);
          return (
            <g key={`y-${i}`}>
              <line x1={x0} x2={x1} y1={py} y2={py} stroke="#e2e8f0" strokeDasharray={i === 0 ? undefined : '3 3'} />
              <text x={x0 - 8} y={py + 4} textAnchor="end" fontSize="11" fill="#475569">
                {tickFmt(v)}
              </text>
            </g>
          );
        })}

        {[0, 1, 2, 3, 4, 5].map(i => {
          const v = xd[0] + ((xd[1] - xd[0]) * i) / 5;
          return (
            <text key={`x-${i}`} x={sx(v)} y={y0 + 22} textAnchor="middle" fontSize="11" fill="#475569">
              {tickFmt(v)}
            </text>
          );
        })}

        <rect x={x0} y={y1} width={x1 - x0} height={y0 - y1} fill="none" stroke="#cbd5e1" />
        <text x={(x0 + x1) / 2} y={H - 8} textAnchor="middle" fontSize="12" fontWeight="700" fill="#0f172a">
          {xlabel}
        </text>
        <text
          transform={`translate(16 ${(y0 + y1) / 2}) rotate(-90)`}
          textAnchor="middle"
          fontSize="12"
          fontWeight="700"
          fill="#0f172a"
        >
          {ylabel}
        </text>

        <g clipPath={`url(#${clipId})`}>
          {vlines.map((v, i) => (
            <line
              key={`vl-${i}`}
              x1={sx(v.x)}
              x2={sx(v.x)}
              y1={y1}
              y2={y0}
              stroke={v.color ?? COLORS.orange}
              strokeWidth="1.6"
              strokeDasharray="5 4"
            />
          ))}
          {hlines.map((v, i) => (
            <line
              key={`hl-${i}`}
              x1={x0}
              x2={x1}
              y1={sy(v.y)}
              y2={sy(v.y)}
              stroke={v.color ?? COLORS.orange}
              strokeWidth="1.5"
              strokeDasharray="5 4"
            />
          ))}

          {series.map((s, sIdx) => {
            const col = s.color ?? COLORS.green;
            if (s.kind === 'bars') {
              const step = s.step ?? (xd[1] - xd[0]) / Math.max(s.values.length, 1);
              const bw = Math.max(1.5, Math.abs(sx(xd[0] + step) - sx(xd[0])) * 0.85);
              return (
                <g key={`s-${sIdx}`}>
                  {s.values.map((d, i) => {
                    const yVal = sy(d.y);
                    const yBase = sy(0);
                    return (
                      <rect
                        key={i}
                        x={sx(d.x) - bw / 2}
                        y={Math.min(yVal, yBase)}
                        width={bw}
                        height={Math.abs(yVal - yBase)}
                        rx={2}
                        fill={d.color ?? col}
                        opacity={s.opacity ?? 0.82}
                      />
                    );
                  })}
                </g>
              );
            }
            if (s.kind === 'points') {
              return (
                <g key={`s-${sIdx}`}>
                  {s.values.map((d, i) => (
                    <circle
                      key={i}
                      cx={sx(d.x)}
                      cy={sy(d.y)}
                      r={s.r ?? 3.5}
                      fill={d.color ?? col}
                      opacity={0.78}
                    />
                  ))}
                </g>
              );
            }
            if (s.kind === 'segments') {
              return (
                <g key={`s-${sIdx}`}>
                  {s.values.map((d, i) => (
                    <line
                      key={i}
                      x1={sx(d.lo)}
                      x2={sx(d.hi)}
                      y1={sy(d.y)}
                      y2={sy(d.y)}
                      stroke={d.color ?? col}
                      strokeWidth="2.2"
                    />
                  ))}
                </g>
              );
            }
            const valid = s.values.filter(d => Number.isFinite(d.x) && Number.isFinite(d.y));
            if (!valid.length) return null;
            const path = valid.map((d, i) => `${i ? 'L' : 'M'}${sx(d.x).toFixed(2)},${sy(d.y).toFixed(2)}`).join(' ');
            const areaPts = s.area ? valid.filter(s.area) : [];
            const areaPath =
              areaPts.length > 1
                ? `M${sx(areaPts[0]!.x).toFixed(2)},${sy(0).toFixed(2)} ${areaPts
                    .map(d => `L${sx(d.x).toFixed(2)},${sy(d.y).toFixed(2)}`)
                    .join(' ')} L${sx(areaPts[areaPts.length - 1]!.x).toFixed(2)},${sy(0).toFixed(2)}Z`
                : null;
            return (
              <g key={`s-${sIdx}`}>
                {areaPath && <path d={areaPath} fill={col} opacity={0.18} />}
                <path
                  d={path}
                  fill="none"
                  stroke={col}
                  strokeWidth={s.width ?? 2.4}
                  strokeDasharray={s.dash ? '5 4' : undefined}
                />
              </g>
            );
          })}

          {hoverPoint && (
            <g pointerEvents="none">
              <line x1={sx(hoverPoint.x)} x2={sx(hoverPoint.x)} y1={y1} y2={y0} stroke="#64748b" strokeWidth="1" strokeDasharray="3 3" />
              <line x1={x0} x2={x1} y1={sy(hoverPoint.y)} y2={sy(hoverPoint.y)} stroke="#64748b" strokeWidth="1" strokeDasharray="3 3" />
              <circle cx={sx(hoverPoint.x)} cy={sy(hoverPoint.y)} r="5.5" fill={hoverPoint.color} stroke="#ffffff" strokeWidth="2" />
            </g>
          )}
        </g>
      </svg>
    </div>
  );
}

export function LabFrame({
  title,
  sub,
  presets,
  controls,
  metrics,
  legend,
  note,
  assumptions,
  children,
}: {
  title: string;
  sub: string;
  presets?: ReactNode;
  controls: ReactNode;
  metrics?: Array<[string, string]>;
  legend?: Array<{ label: string; color: string }>;
  note?: ReactNode;
  assumptions?: string;
  children?: ReactNode;
}) {
  return (
    <div className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
      <div className="flex flex-wrap items-start justify-between gap-3">
        <div>
          <h3 className="text-lg font-extrabold text-slate-900">{title}</h3>
          <p className="mt-1 text-xs text-slate-500">{sub}</p>
        </div>
        {presets && <div className="flex flex-wrap gap-1.5">{presets}</div>}
      </div>
      <div className="grid gap-3 rounded-xl border border-slate-200 bg-slate-50 p-4 sm:grid-cols-2 lg:grid-cols-3">
        {controls}
      </div>
      {metrics && metrics.length > 0 && (
        <div aria-live="polite" className="grid grid-cols-2 gap-2.5 sm:grid-cols-3 lg:grid-cols-4">
          {metrics.map(([label, val]) => (
            <div key={label} className="rounded-xl border border-slate-200 border-l-4 border-l-indigo-600 bg-white px-3.5 py-2.5 shadow-2xs">
              <span className="block text-[11px] font-semibold text-slate-500">{label}</span>
              <strong className="mt-0.5 block font-mono text-lg font-extrabold tabular-nums text-slate-900">{val}</strong>
            </div>
          ))}
        </div>
      )}
      {children}
      {legend && legend.length > 0 && (
        <div className="flex flex-wrap gap-x-4 gap-y-1 text-xs font-medium text-slate-600">
          {legend.map(item => (
            <span key={item.label} className="inline-flex items-center gap-1.5">
              <span className="inline-block h-2.5 w-2.5 rounded-full" style={{ backgroundColor: item.color }} />
              {item.label}
            </span>
          ))}
        </div>
      )}
      {note && (
        <div className="rounded-xl border border-indigo-200 bg-indigo-50/70 px-4 py-3 text-sm leading-relaxed text-slate-800">
          {note}
        </div>
      )}
      {assumptions && <p className="text-[11px] leading-relaxed text-slate-500">{assumptions}</p>}
    </div>
  );
}

export function RangeControl({
  label,
  value,
  min,
  max,
  step,
  disabled,
  onChange,
}: {
  label: string;
  value: number;
  min: number;
  max: number;
  step: number;
  disabled?: boolean;
  onChange: (value: number) => void;
}) {
  return (
    <label className="grid gap-1 text-xs font-bold text-slate-700">
      <span className="flex items-center justify-between gap-2">
        <span>{label}</span>
        <output className="rounded bg-white px-1.5 py-0.5 font-mono text-xs font-bold text-indigo-700 shadow-2xs">
          {value}
        </output>
      </span>
      <input
        type="range"
        min={min}
        max={max}
        step={step}
        value={value}
        disabled={disabled}
        onChange={e => onChange(Number(e.target.value))}
        className="w-full accent-indigo-600 disabled:opacity-45"
      />
    </label>
  );
}

export function NumberControl({
  label,
  value,
  min,
  max,
  step = 1,
  onChange,
}: {
  label: string;
  value: number;
  min: number;
  max: number;
  step?: number;
  onChange: (value: number) => void;
}) {
  return (
    <label className="grid gap-1 text-xs font-bold text-slate-700">
      <span>{label}</span>
      <input
        type="number"
        min={min}
        max={max}
        step={step}
        value={value}
        onChange={e => onChange(Number(e.target.value))}
        className="rounded-lg border border-slate-300 bg-white px-3 py-1.5 text-sm font-normal text-slate-900"
      />
    </label>
  );
}

export function SelectControl<T extends string>({
  label,
  value,
  options,
  onChange,
}: {
  label: string;
  value: T;
  options: Array<[T, string]>;
  onChange: (value: T) => void;
}) {
  return (
    <label className="grid gap-1 text-xs font-bold text-slate-700">
      <span>{label}</span>
      <select
        value={value}
        onChange={e => onChange(e.target.value as T)}
        className="rounded-lg border border-slate-300 bg-white px-3 py-1.5 text-sm font-normal text-slate-900"
      >
        {options.map(([v, text]) => (
          <option key={v} value={v}>{text}</option>
        ))}
      </select>
    </label>
  );
}
