export const COLORS = {
  green: '#4f46e5',
  orange: '#e11d48',
  blue: '#0284c7',
  red: '#be123c',
  line: '#cbd5e1',
  muted: '#475569',
} as const;

export const fmt = (x: number, d = 3): string =>
  Number.isFinite(x)
    ? Number(x).toLocaleString('ja-JP', { maximumFractionDigits: d, minimumFractionDigits: d })
    : '定義されない';

export const pct = (x: number): string => `${fmt(100 * x, 2)}%`;

export function tickFmt(x: number): string {
  if (Math.abs(x) < 1e-10) return '0';
  if (Math.abs(x) >= 10000) return `${(x / 1000).toFixed(0)}k`;
  return Number(x.toPrecision(3)).toString();
}

export function rng(seed: number): () => number {
  let s = seed;
  return () => {
    let t = (s += 0x6d2b79f5);
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

export function normal(r: () => number): number {
  return Math.sqrt(-2 * Math.log(Math.max(r(), 1e-12))) * Math.cos(2 * Math.PI * r());
}

export const mean = (a: readonly number[]): number =>
  a.reduce((s, x) => s + x, 0) / a.length;

export const variance = (a: readonly number[]): number => {
  if (a.length < 2) return 0;
  const m = mean(a);
  return a.reduce((s, x) => s + (x - m) ** 2, 0) / (a.length - 1);
};

export function logGamma(zInput: number): number {
  const c = [
    676.5203681218851,
    -1259.1392167224028,
    771.3234287776531,
    -176.6150291621406,
    12.507343278686905,
    -0.13857109526572012,
    9.984369578019572e-6,
    1.5056327351493116e-7,
  ];
  if (zInput < 0.5) {
    return Math.log(Math.PI) - Math.log(Math.sin(Math.PI * zInput)) - logGamma(1 - zInput);
  }
  const z = zInput - 1;
  let x = 0.9999999999998099;
  for (let i = 0; i < c.length; i++) x += c[i]! / (z + i + 1);
  const t = z + 7.5;
  return 0.9189385332046727 + (z + 0.5) * Math.log(t) - t + Math.log(x);
}

export function gammaP(a: number, x: number): number {
  if (x <= 0) return 0;
  const lg = logGamma(a);
  const factor = Math.exp(-x + a * Math.log(x) - lg);
  if (x < a + 1) {
    let sum = 1 / a;
    let del = sum;
    let ap = a;
    for (let n = 1; n < 500; n++) {
      ap++;
      del *= x / ap;
      sum += del;
      if (Math.abs(del) < Math.abs(sum) * 1e-13) break;
    }
    return Math.min(1, sum * factor);
  }
  let b = x + 1 - a;
  let c = 1e30;
  let d = 1 / b;
  let h = d;
  for (let i = 1; i < 500; i++) {
    const an = -i * (i - a);
    b += 2;
    d = an * d + b;
    if (Math.abs(d) < 1e-30) d = 1e-30;
    c = b + an / c;
    if (Math.abs(c) < 1e-30) c = 1e-30;
    d = 1 / d;
    const del = d * c;
    h *= del;
    if (Math.abs(del - 1) < 1e-13) break;
  }
  return Math.max(0, 1 - factor * h);
}

export function betaCF(a: number, b: number, x: number): number {
  const qab = a + b;
  const qap = a + 1;
  const qam = a - 1;
  let c = 1;
  let d = 1 - (qab * x) / qap;
  d = (1 / Math.max(Math.abs(d), 1e-30)) * Math.sign(d || 1);
  let h = d;
  for (let m = 1; m <= 250; m++) {
    let aa = (m * (b - m) * x) / ((qam + 2 * m) * (a + 2 * m));
    d = 1 + aa * d;
    if (Math.abs(d) < 1e-30) d = 1e-30;
    c = 1 + aa / c;
    if (Math.abs(c) < 1e-30) c = 1e-30;
    d = 1 / d;
    h *= d * c;

    aa = (-(a + m) * (qab + m) * x) / ((a + 2 * m) * (qap + 2 * m));
    d = 1 + aa * d;
    if (Math.abs(d) < 1e-30) d = 1e-30;
    c = 1 + aa / c;
    if (Math.abs(c) < 1e-30) c = 1e-30;
    d = 1 / d;
    const delta = d * c;
    h *= delta;
    if (Math.abs(delta - 1) < 1e-12) break;
  }
  return h;
}

export function ibeta(x: number, a: number, b: number): number {
  if (x <= 0) return 0;
  if (x >= 1) return 1;
  const bt = Math.exp(
    logGamma(a + b) - logGamma(a) - logGamma(b) + a * Math.log(x) + b * Math.log1p(-x)
  );
  return x < (a + 1) / (a + b + 2)
    ? (bt * betaCF(a, b, x)) / a
    : 1 - (bt * betaCF(b, a, 1 - x)) / b;
}

export function ncdf(z: number): number {
  if (z === 0) return 0.5;
  return 0.5 + 0.5 * Math.sign(z) * gammaP(0.5, (z * z) / 2);
}

export function nq(p: number): number {
  let l = -10;
  let h = 10;
  for (let i = 0; i < 70; i++) {
    const m = (l + h) / 2;
    if (ncdf(m) < p) l = m;
    else h = m;
  }
  return (l + h) / 2;
}

export const fpvalue = (f: number, d1: number, d2: number): number =>
  1 - ibeta((d1 * f) / (d1 * f + d2), d1 / 2, d2 / 2);

export const chiP = (x: number, df: number): number => 1 - gammaP(df / 2, x / 2);

export const betaPdf = (x: number, a: number, b: number): number =>
  Math.exp(
    (a - 1) * Math.log(x) +
      (b - 1) * Math.log1p(-x) -
      logGamma(a) -
      logGamma(b) +
      logGamma(a + b)
  );

export function quantile(a: readonly number[], p: number): number {
  const b = [...a].sort((x, y) => x - y);
  const i = (b.length - 1) * p;
  const l = Math.floor(i);
  return b[l]! + (b[Math.min(l + 1, b.length - 1)]! - b[l]!) * (i - l);
}

export function ols(pts: ReadonlyArray<{ x: number; y: number }>) {
  const n = pts.length;
  const xm = mean(pts.map(p => p.x));
  const ym = mean(pts.map(p => p.y));
  let sxx = 0;
  let sxy = 0;
  for (const p of pts) {
    sxx += (p.x - xm) ** 2;
    sxy += (p.x - xm) * (p.y - ym);
  }
  const slope = sxy / sxx;
  const intercept = ym - slope * xm;
  const sse = pts.reduce((s, p) => s + (p.y - intercept - slope * p.x) ** 2, 0);
  const sst = pts.reduce((s, p) => s + (p.y - ym) ** 2, 0);
  return { n, slope, intercept, sse, r2: 1 - sse / sst, s2: sse / (n - 2) };
}

export function histogram(
  values: readonly number[],
  bins = 28,
  range?: [number, number]
): { points: Array<{ x: number; y: number }>; step: number; range: [number, number] } {
  const lo = range ? range[0] : Math.min(...values);
  const hi = range ? range[1] : Math.max(...values);
  const w = (hi - lo) / bins;
  const counts = Array<number>(bins).fill(0);
  values.forEach(v => {
    const i = Math.floor((v - lo) / w);
    if (i >= 0 && i < bins) counts[i] = (counts[i] ?? 0) + 1;
    else if (i === bins) counts[bins - 1] = (counts[bins - 1] ?? 0) + 1;
  });
  return {
    points: counts.map((c, i) => ({ x: lo + (i + 0.5) * w, y: c / (values.length * w) })),
    step: w,
    range: [lo, hi],
  };
}

export function curve(
  lo: number,
  hi: number,
  f: (x: number) => number,
  n = 180
): Array<{ x: number; y: number }> {
  return Array.from({ length: n + 1 }, (_, i) => {
    const x = lo + ((hi - lo) * i) / n;
    return { x, y: f(x) };
  });
}
