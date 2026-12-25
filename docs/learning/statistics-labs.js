/* Statistical math helpers, SVG plot utility, and interactive labs. */
(function (global) {
  'use strict';

  const U = global.LearningUtils;
  const $ = (s, r = document) => r.querySelector(s);
  const $$ = (s, r = document) => [...r.querySelectorAll(s)];
  const escape = U && U.escapeHtml
    ? U.escapeHtml
    : s => String(s).replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
  const fmt = (x, d = 3) => (
    Number.isFinite(x)
      ? Number(x).toLocaleString('ja-JP', { maximumFractionDigits: d, minimumFractionDigits: d })
      : '定義されない'
  );
  const pct = x => fmt(100 * x, 2) + '%';
  const C = {
    green: '#2e5a34',
    orange: '#c0583f',
    blue: '#35607a',
    red: '#a6343e',
    line: '#d6d8cc',
    muted: '#5d6558'
  };

  /* -------------------------------------------------------------------------
   * 1. Math & distribution functions
   * ---------------------------------------------------------------------- */

  function rng(seed) {
    return function () {
      let t = (seed += 0x6D2B79F5);
      t = Math.imul(t ^ (t >>> 15), t | 1);
      t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  }

  function normal(r) {
    return Math.sqrt(-2 * Math.log(Math.max(r(), 1e-12))) * Math.cos(2 * Math.PI * r());
  }

  const mean = a => a.reduce((s, x) => s + x, 0) / a.length;
  const variance = a => (a.length < 2 ? 0 : a.reduce((s, x) => s + (x - mean(a)) ** 2, 0) / (a.length - 1));

  function ncdf(z) {
    if (z === 0) return 0.5;
    return 0.5 + 0.5 * Math.sign(z) * gammaP(0.5, z * z / 2);
  }

  function nq(p) {
    let l = -10;
    let h = 10;
    for (let i = 0; i < 70; i++) {
      const m = (l + h) / 2;
      if (ncdf(m) < p) l = m;
      else h = m;
    }
    return (l + h) / 2;
  }

  function logGamma(z) {
    const c = [
      676.5203681218851,
      -1259.1392167224028,
      771.32342877765313,
      -176.61502916214059,
      12.507343278686905,
      -0.13857109526572012,
      9.9843695780195716e-6,
      1.5056327351493116e-7
    ];
    if (z < 0.5) return Math.log(Math.PI) - Math.log(Math.sin(Math.PI * z)) - logGamma(1 - z);
    z--;
    let x = 0.99999999999980993;
    for (let i = 0; i < c.length; i++) x += c[i] / (z + i + 1);
    const t = z + 7.5;
    return 0.9189385332046727 + (z + 0.5) * Math.log(t) - t + Math.log(x);
  }

  function betaCF(a, b, x) {
    const qab = a + b;
    const qap = a + 1;
    const qam = a - 1;
    let c = 1;
    let d = 1 - qab * x / qap;
    d = 1 / Math.max(Math.abs(d), 1e-30) * Math.sign(d || 1);
    let h = d;
    for (let m = 1; m <= 250; m++) {
      let aa = m * (b - m) * x / ((qam + 2 * m) * (a + 2 * m));
      d = 1 + aa * d;
      if (Math.abs(d) < 1e-30) d = 1e-30;
      c = 1 + aa / c;
      if (Math.abs(c) < 1e-30) c = 1e-30;
      d = 1 / d;
      h *= d * c;

      aa = -(a + m) * (qab + m) * x / ((a + 2 * m) * (qap + 2 * m));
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

  function ibeta(x, a, b) {
    if (x <= 0) return 0;
    if (x >= 1) return 1;
    const bt = Math.exp(
      logGamma(a + b) - logGamma(a) - logGamma(b) + a * Math.log(x) + b * Math.log1p(-x)
    );
    return x < (a + 1) / (a + b + 2)
      ? bt * betaCF(a, b, x) / a
      : 1 - bt * betaCF(b, a, 1 - x) / b;
  }

  function gammaP(a, x) {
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

  const fpvalue = (f, d1, d2) => 1 - ibeta(d1 * f / (d1 * f + d2), d1 / 2, d2 / 2);
  const chiP = (x, df) => 1 - gammaP(df / 2, x / 2);
  const betaPdf = (x, a, b) => Math.exp(
    (a - 1) * Math.log(x) + (b - 1) * Math.log1p(-x) - logGamma(a) - logGamma(b) + logGamma(a + b)
  );

  function quantile(a, p) {
    const b = [...a].sort((x, y) => x - y);
    const i = (b.length - 1) * p;
    const l = Math.floor(i);
    return b[l] + (b[Math.min(l + 1, b.length - 1)] - b[l]) * (i - l);
  }

  function ols(pts) {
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

  /* -------------------------------------------------------------------------
   * 2. SVG plot & lab shell utilities
   * ---------------------------------------------------------------------- */

  function tickFmt(x) {
    if (Math.abs(x) < 1e-10) return '0';
    if (Math.abs(x) >= 10000) return (x / 1000).toFixed(0) + 'k';
    return Number(x.toPrecision(3)).toString();
  }

  // SVG plot utility. Each chart keeps its own measured width and visible units.
  function plot(el, cfg) {
    const W = Math.max(280, Math.round(el.getBoundingClientRect().width));
    const H = cfg.square ? W - 5 : cfg.height || 290;
    const margin = { l: 60, r: 18, t: 20, b: 53 };
    const x0 = margin.l;
    const x1 = W - margin.r;
    const y0 = H - margin.b;
    const y1 = margin.t;

    const xs = cfg.series.flatMap(s => s.values.map(d => d.x));
    const ys = cfg.series.flatMap(s => s.values.map(d => d.y));
    let xd = cfg.xd || [Math.min(...xs), Math.max(...xs)];
    let yd = cfg.yd || [Math.min(0, ...ys), Math.max(...ys)];
    if (xd[0] === xd[1]) xd = [xd[0] - 1, xd[1] + 1];
    if (yd[0] === yd[1]) yd = [yd[0] - 1, yd[1] + 1];
    if (!cfg.yd) {
      const pad = (yd[1] - yd[0]) * 0.12;
      yd = [yd[0] < 0 ? yd[0] - pad : 0, yd[1] + pad];
    }

    const x = v => x0 + (v - xd[0]) / (xd[1] - xd[0]) * (x1 - x0);
    const y = v => y0 - (v - yd[0]) / (yd[1] - yd[0]) * (y0 - y1);
    const ticks = W < 450 ? 3 : 5;
    const id = 'clip-' + Math.random().toString(36).slice(2);

    let svg = `<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="${escape(cfg.aria || cfg.xlabel + 'と' + cfg.ylabel)}">`
      + `<defs><clipPath id="${id}"><rect x="${x0}" y="${y1}" width="${x1 - x0}" height="${y0 - y1}"/></clipPath></defs>`;

    for (let i = 0; i <= 4; i++) {
      const v = yd[0] + (yd[1] - yd[0]) * i / 4;
      svg += `<line x1="${x0}" x2="${x1}" y1="${y(v)}" y2="${y(v)}" stroke="${C.line}"/>`
        + `<text x="${x0 - 9}" y="${y(v) + 4}" text-anchor="end">${tickFmt(v)}</text>`;
    }
    for (let i = 0; i <= ticks; i++) {
      const v = xd[0] + (xd[1] - xd[0]) * i / ticks;
      svg += `<text x="${x(v)}" y="${y0 + 23}" text-anchor="middle">${tickFmt(v)}</text>`;
    }
    svg += `<rect x="${x0}" y="${y1}" width="${x1 - x0}" height="${y0 - y1}" fill="none" stroke="${C.line}"/>`
      + `<text class="axis-title" x="${(x0 + x1) / 2}" y="${H - 6}" text-anchor="middle">${escape(cfg.xlabel)}</text>`
      + `<text class="axis-title" transform="translate(15 ${(y0 + y1) / 2}) rotate(-90)" text-anchor="middle">${escape(cfg.ylabel)}</text>`
      + `<g clip-path="url(#${id})">`;

    (cfg.vlines || []).forEach(v => {
      svg += `<line x1="${x(v.x)}" x2="${x(v.x)}" y1="${y1}" y2="${y0}" stroke="${v.color || C.orange}" stroke-width="1.5" stroke-dasharray="5 4"/>`;
    });
    (cfg.hlines || []).forEach(v => {
      svg += `<line x1="${x0}" x2="${x1}" y1="${y(v.y)}" y2="${y(v.y)}" stroke="${v.color || C.orange}" stroke-dasharray="5 4"/>`;
    });

    cfg.series.forEach(s => {
      const col = s.color || C.green;
      const vals = s.values;
      if (s.kind === 'bars') {
        const step = s.step || ((xd[1] - xd[0]) / Math.max(vals.length, 1));
        const bw = Math.abs(x(xd[0] + step) - x(xd[0])) * 0.85;
        vals.forEach(d => {
          svg += `<rect x="${x(d.x) - bw / 2}" y="${Math.min(y(d.y), y(0))}" width="${bw}" height="${Math.abs(y(d.y) - y(0))}" fill="${d.color || col}" opacity="${s.opacity || 0.7}"/>`;
        });
      } else if (s.kind === 'points') {
        vals.forEach(d => {
          svg += `<circle cx="${x(d.x)}" cy="${y(d.y)}" r="${s.r || 3.2}" fill="${d.color || col}" opacity=".68"/>`;
        });
      } else if (s.kind === 'segments') {
        vals.forEach(d => {
          svg += `<line x1="${x(d.lo)}" x2="${x(d.hi)}" y1="${y(d.y)}" y2="${y(d.y)}" stroke="${d.color || col}" stroke-width="2"/>`;
        });
      } else {
        const path = vals.map((d, i) => (i ? 'L' : 'M') + x(d.x) + ',' + y(d.y)).join(' ');
        if (s.area) {
          const selected = vals.filter(s.area);
          if (selected.length > 1) {
            svg += `<path d="M${x(selected[0].x)},${y(0)} ${selected.map(d => 'L' + x(d.x) + ',' + y(d.y)).join(' ')} L${x(selected[selected.length - 1].x)},${y(0)}Z" fill="${col}" opacity=".13"/>`;
          }
        }
        svg += `<path d="${path}" fill="none" stroke="${col}" stroke-width="${s.width || 2.2}" ${s.dash ? 'stroke-dasharray="5 4"' : ''}/>`;
      }
    });

    svg += '</g></svg>';
    el.innerHTML = svg;
    el._scales = { x, y, xd, yd, W, H, x0, x1, y0, y1 };
  }

  function histogram(values, bins = 28, range) {
    const lo = range ? range[0] : Math.min(...values);
    const hi = range ? range[1] : Math.max(...values);
    const w = (hi - lo) / bins;
    const counts = Array(bins).fill(0);
    values.forEach(v => {
      const i = Math.floor((v - lo) / w);
      if (i >= 0 && i < bins) counts[i]++;
      else if (i === bins) counts[bins - 1]++;
    });
    return {
      points: counts.map((c, i) => ({ x: lo + (i + 0.5) * w, y: c / (values.length * w) })),
      step: w,
      range: [lo, hi]
    };
  }

  function curve(lo, hi, f, n = 180) {
    return Array.from({ length: n + 1 }, (_, i) => {
      const x = lo + (hi - lo) * i / n;
      return { x, y: f(x) };
    });
  }

  function controls(spec) {
    return spec.map(s => (
      s.type === 'select'
        ? `<label class="control"><span class="control-title">${s.name}</span><select id="${s.id}">${s.options.map(([v, t]) => `<option value="${v}">${t}</option>`).join('')}</select></label>`
        : `<label class="control" for="${s.id}"><span class="control-title">${s.name}<output id="${s.id}-out">${s.value}</output></span><input id="${s.id}" type="${s.type || 'range'}" min="${s.min}" max="${s.max}" step="${s.step}" value="${s.value}"></label>`
    )).join('');
  }

  function labShell(root, title, sub, spec, extra = '', legend = '') {
    root.innerHTML = `<div class="lab-heading"><div><h3>${title}</h3><p>${sub}</p></div></div>`
      + `<div class="controls">${controls(spec)}</div>`
      + extra
      + '<div class="metrics" data-metrics aria-live="polite"></div>'
      + '<div class="chart" data-chart></div>'
      + (legend ? `<div class="legend">${legend}</div>` : '')
      + '<div class="lab-note" data-note></div>'
      + '<p class="lab-assumptions" data-assumptions></p>';
  }

  function attach(root, fn) {
    const update = () => {
      const p = {};
      $$('.controls input,.controls select', root).forEach(el => {
        p[el.id] = el.tagName === 'SELECT' ? el.value : +el.value;
        const out = $('#' + el.id + '-out', root);
        if (out) out.value = el.value;
      });
      fn(p);
    };
    $$('.controls input,.controls select', root).forEach(el => el.addEventListener('input', update));
    root._update = update;
    update();
  }

  function metrics(root, vals) {
    $('[data-metrics]', root).innerHTML = vals.map(([n, v]) => `<span>${n}<strong>${v}</strong></span>`).join('');
  }

  const note = (root, s, a = '') => {
    $('[data-note]', root).innerHTML = s;
    $('[data-assumptions]', root).textContent = a;
  };

  /* -------------------------------------------------------------------------
   * 3. Interactive chapter labs (18 labs)
   * ---------------------------------------------------------------------- */

  const LABS = {};

  LABS.bayes = root => {
    labShell(
      root,
      '警報の基礎発生率を変える',
      '検出率が同じでも、故障率で警報の意味が変わります。',
      [
        { id: 'base', name: '故障率（%）', min: 0.1, max: 30, step: 0.1, value: 1 },
        { id: 'sens', name: '検出率（%）', min: 50, max: 99, step: 1, value: 90 },
        { id: 'false', name: '誤警報率（%）', min: 0.1, max: 20, step: 0.1, value: 5 }
      ],
      '<div class="table-wrap" data-table></div>'
    );
    attach(root, p => {
      const b = p.base / 100;
      const s = p.sens / 100;
      const f = p.false / 100;
      const tp = b * s;
      const fp = (1 - b) * f;
      const pp = tp / (tp + fp);
      metrics(root, [
        ['警報時の故障確率', pct(pp)],
        ['1万人のうち故障・警報', fmt(tp * 10000, 0) + '台'],
        ['1万人のうち正常・警報', fmt(fp * 10000, 0) + '台']
      ]);
      $('[data-table]', root).innerHTML =
        `<table><thead><tr><th>期待台数 / 10,000台</th><th>警報あり</th><th>警報なし</th></tr></thead>`
        + `<tbody><tr><th>故障</th><td>${fmt(tp * 10000, 1)}</td><td>${fmt(b * (1 - s) * 10000, 1)}</td></tr>`
        + `<tr><th>正常</th><td>${fmt(fp * 10000, 1)}</td><td>${fmt((1 - b) * (1 - f) * 10000, 1)}</td></tr></tbody></table>`;
      plot($('[data-chart]', root), {
        series: [{ kind: 'bars', step: 1, values: [{ x: 1, y: tp * 10000 }, { x: 2, y: fp * 10000, color: C.orange }] }],
        xd: [0.5, 2.5],
        xlabel: '1：故障の警報　2：正常の警報',
        ylabel: '期待台数（台）'
      });
      note(
        root,
        `警報が出た設備だけを分母にすると、<b>${fmt(tp * 10000, 1)} / ${fmt((tp + fp) * 10000, 1)} = ${pct(pp)}</b>。故障率を動かして、正常設備の誤警報との比を確かめてください。`,
        '各設備の故障率・検出率・誤警報率を一定と置いた仮想例。表示は期待台数。'
      );
    });
  };

  LABS.distributions = root => {
    labShell(
      root,
      '離散分布の形と裾確率',
      '青緑の棒はP(X=k)。橙の棒は閾値以下の確率を足す対象。',
      [
        { id: 'family', name: '分布', type: 'select', options: [['binomial', '二項分布 Bin(n,p)'], ['poisson', 'Poisson(λ)']] },
        { id: 'trials', name: '二項：試行数 n', min: 2, max: 80, step: 1, value: 20 },
        { id: 'chance', name: '二項：成功確率 p', min: 0.02, max: 0.98, step: 0.01, value: 0.1 },
        { id: 'rate', name: 'Poisson：平均 λ', min: 0.2, max: 20, step: 0.2, value: 2 },
        { id: 'cut', name: '閾値 k（X≤k）', min: 0, max: 80, step: 1, value: 3 }
      ],
      '',
      '<span>閾値より大きい</span><span class="second">閾値以下</span>'
    );
    attach(root, p => {
      const bin = p.family === 'binomial';
      const mu = bin ? p.trials * p.chance : p.rate;
      const v = bin ? mu * (1 - p.chance) : mu;
      const kmax = bin ? p.trials : Math.max(25, Math.ceil(mu + 9 * Math.sqrt(mu)));
      const values = Array.from({ length: kmax + 1 }, (_, k) => {
        const lp = bin
          ? logGamma(p.trials + 1) - logGamma(k + 1) - logGamma(p.trials - k + 1)
            + k * Math.log(p.chance) + (p.trials - k) * Math.log1p(-p.chance)
          : -p.rate + k * Math.log(p.rate) - logGamma(k + 1);
        return { x: k, y: Math.exp(lp), color: k <= p.cut ? C.orange : C.green };
      });
      const cdf = values.filter(d => d.x <= p.cut).reduce((s, d) => s + d.y, 0);
      $('#trials', root).disabled = !bin;
      $('#chance', root).disabled = !bin;
      $('#rate', root).disabled = bin;
      metrics(root, [
        ['理論平均', fmt(mu)],
        ['理論分散', fmt(v)],
        ['P(X≤' + p.cut + ')', pct(Math.min(1, cdf))]
      ]);
      plot($('[data-chart]', root), {
        series: [{ kind: 'bars', values, step: 1 }],
        xd: [-0.5, kmax + 0.5],
        xlabel: '成功数・発生数 k（回）',
        ylabel: '確率 P(X=k)'
      });
      note(
        root,
        bin
          ? '二項分布の平均はnp、分散はnp(1−p)。nを増やしてpを小さくし、npを一定にするとPoissonとの近似を確認できます。'
          : 'Poisson分布の平均と分散はともにλ。少ない平均のときは非対称で、正規近似を機械的に使わないようにします。',
        '独立試行・一定の成功確率、または一定率のPoissonモデルを仮定。Poissonの表示右端は打切りだが、裾確率の和に十分な範囲を計算。'
      );
    });
  };

  LABS.transform = root => {
    labShell(
      root,
      '変数変換と面積',
      'X∼Exp(λ)をY=cXへ変換します。',
      [
        { id: 'lambda', name: '率 λ', min: 0.2, max: 3, step: 0.1, value: 2 },
        { id: 'scale', name: '倍率 c', min: 0.2, max: 5, step: 0.1, value: 3 }
      ],
      '',
      '<span>Xの密度</span><span class="second">Yの密度</span>'
    );
    attach(root, p => {
      const xmax = Math.max(5 / p.lambda, 5 * p.scale / p.lambda);
      metrics(root, [
        ['E[X]', fmt(1 / p.lambda)],
        ['E[Y]', fmt(p.scale / p.lambda)],
        ['Yの率 λ/c', fmt(p.lambda / p.scale)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { values: curve(0, xmax, x => p.lambda * Math.exp(-p.lambda * x)) },
          { values: curve(0, xmax, x => p.lambda / p.scale * Math.exp(-p.lambda * x / p.scale)), color: C.orange }
        ],
        xd: [0, xmax],
        xlabel: '変換前・変換後の値（任意単位）',
        ylabel: '確率密度（単位⁻¹）'
      });
      note(
        root,
        `逆関数はx=y/c、微分の絶対値は1/c。<b>fY(y)=(λ/c)exp(−λy/c)</b>。横方向へ拡大した分、縦方向の密度が小さくなり、全面積は1のままです。`,
        'c>0、λ>0。図は右端より先にも裾が続く確率密度。'
      );
    });
  };

  LABS.clt = root => {
    labShell(
      root,
      '標本平均の分布を生成する',
      '1回の標本数nを変えて、2,000回の標本平均を比較。',
      [
        { id: 'population', name: '母分布', type: 'select', options: [['exp', '指数 Exp(1)'], ['uniform', '一様(0,1)'], ['bern', 'Bernoulli(0.2)']] },
        { id: 'sampleN', name: '1標本の観測数 n', min: 1, max: 100, step: 1, value: 20 }
      ],
      '<button class="btn" data-resample>別の乱数で再生成</button>',
      '<span>標本平均のヒストグラム</span><span class="second">CLTの正規近似（密度）</span>'
    );
    let seed = 812;
    const draw = p => {
      const r = rng(seed);
      const mu = p.population === 'exp' ? 1 : p.population === 'uniform' ? 0.5 : 0.2;
      const v = p.population === 'exp' ? 1 : p.population === 'uniform' ? 1 / 12 : 0.16;
      const values = Array.from({ length: 2000 }, () => {
        let sum = 0;
        for (let j = 0; j < p.sampleN; j++) {
          sum += p.population === 'exp'
            ? -Math.log(Math.max(r(), 1e-12))
            : p.population === 'uniform' ? r() : +(r() < 0.2);
        }
        return sum / p.sampleN;
      });
      const se = Math.sqrt(v / p.sampleN);
      const range = [Math.min(...values, mu - 4 * se), Math.max(...values, mu + 4 * se)];
      const hist = histogram(values, 34, range);
      metrics(root, [
        ['理論 E[X̄]', fmt(mu)],
        ['理論 SE', fmt(se, 4)],
        ['生成平均', fmt(mean(values), 4)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { kind: 'bars', values: hist.points, step: hist.step },
          { values: curve(...range, x => Math.exp(-0.5 * ((x - mu) / se) ** 2) / (se * Math.sqrt(2 * Math.PI))), color: C.orange }
        ],
        xd: range,
        xlabel: '標本平均 X̄（任意単位）',
        ylabel: '密度（単位⁻¹）'
      });
      note(
        root,
        `n=${p.sampleN}、理論の標準誤差は<b>√(${fmt(v, 4)}/${p.sampleN})=${fmt(se, 4)}</b>。元の分布を切り替え、平均の分布が変わる様子を観察してください。`,
        '独立同分布・有限分散を仮定。2,000回の生成結果は理論値と一致しない。Bernoulliの平均は離散的で、棒はビン幅に依存する密度表示。'
      );
    };
    attach(root, draw);
    $('[data-resample]', root).onclick = () => {
      seed += 137;
      root._update();
    };
  };

  LABS.likelihood = root => {
    labShell(
      root,
      '尤度の最大値を探す',
      '成功数を変え、候補pが与える対数尤度を読む。',
      [
        { id: 'total', name: '試行数 n', min: 2, max: 100, step: 1, value: 20 },
        { id: 'successes', name: '成功数 s', min: 0, max: 100, step: 1, value: 7 },
        { id: 'candidate', name: '候補 p', min: 0.01, max: 0.99, step: 0.01, value: 0.35 }
      ],
      '',
      '<span>対数尤度（定数項を除く）</span>'
    );
    attach(root, p => {
      const s = Math.min(p.successes, p.total);
      $('#successes', root).max = p.total;
      if (p.successes !== s) {
        $('#successes', root).value = s;
        $('#successes-out', root).value = s;
      }
      const ll = x => s * Math.log(x) + (p.total - s) * Math.log1p(-x);
      metrics(root, [
        ['最尤推定 p̂', fmt(s / p.total)],
        ['候補の対数尤度', fmt(ll(p.candidate))],
        ['候補pでの Fisher情報', fmt(p.total / (p.candidate * (1 - p.candidate)), 2)]
      ]);
      plot($('[data-chart]', root), {
        series: [{ values: curve(0.001, 0.999, ll) }],
        vlines: [{ x: p.candidate, color: C.orange }, { x: s / p.total, color: C.blue }],
        xd: [0, 1],
        xlabel: '母比率の候補 p（無次元）',
        ylabel: '対数尤度（定数項省略）'
      });
      note(
        root,
        `観測を固定した尤度は<b>p^${s}(1−p)^${p.total - s}</b>。成功${s}回の最大値はp̂=${fmt(s / p.total)}。${
          s === 0 || s === p.total
            ? '境界p=0または1が最大で、図はその直前まで表示します。'
            : '橙の線は選んだ候補、青の線は最尤推定値です。'
        }`,
        '独立Bernoulli試行を仮定。尤度はパラメータの確率密度ではない。MLEの境界と内部では漸近理論の適用を区別する。'
      );
    });
  };

  LABS.intervals = root => {
    labShell(
      root,
      '信頼区間の被覆を繰り返す',
      '100標本から100本のz信頼区間を生成。真のμ=50、σ=10は既知。',
      [
        { id: 'ciN', name: '各標本の観測数 n', min: 5, max: 400, step: 5, value: 100 },
        { id: 'confidence', name: '信頼係数', type: 'select', options: [['.95', '95%'], ['.90', '90%'], ['.99', '99%']] }
      ],
      '<button class="btn" data-resample>100標本を再生成</button>',
      '<span>μを含む区間</span><span class="second">μを含まない区間</span>'
    );
    let seed = 989;
    attach(root, p => {
      const conf = +p.confidence;
      const z = nq((1 + conf) / 2);
      const se = 10 / Math.sqrt(p.ciN);
      const r = rng(seed);
      const data = Array.from({ length: 100 }, (_, i) => {
        const center = 50 + se * normal(r);
        const lo = center - z * se;
        const hi = center + z * se;
        return { x: center, y: i + 1, lo, hi, color: lo <= 50 && hi >= 50 ? C.green : C.orange };
      });
      const cover = data.filter(d => d.lo <= 50 && d.hi >= 50).length;
      const xmin = Math.min(...data.map(d => d.lo));
      const xmax = Math.max(...data.map(d => d.hi));
      metrics(root, [
        ['今回の被覆', cover + '/100'],
        ['理論の被覆率', pct(conf)],
        ['各区間の幅', fmt(2 * z * se, 3)]
      ]);
      plot($('[data-chart]', root), {
        series: [{ kind: 'segments', values: data }],
        xd: [xmin - 0.1 * se, xmax + 0.1 * se],
        yd: [0, 101],
        height: 420,
        vlines: [{ x: 50, color: C.blue }],
        xlabel: '母平均 μ の区間（任意単位）',
        ylabel: '標本の番号'
      });
      note(
        root,
        `青の縦線は固定した母平均μ=50。今回の${cover}本がそれを含みます。<b>${pct(conf)}は手順の長期的な被覆率</b>で、毎回100本のうち同数が含むという意味ではありません。`,
        'Xi∼N(50,100)の独立標本、σ=10既知。標本平均を正規分布から直接生成した、等価なシミュレーション。'
      );
    });
    $('[data-resample]', root).onclick = () => {
      seed += 211;
      root._update();
    };
  };

  LABS.power = root => {
    labShell(
      root,
      '有意水準と検出力',
      'H0:μ=0、σ=1既知。片側または両側のz検定。',
      [
        { id: 'testType', name: '対立仮説', type: 'select', options: [['one', 'μ>0（片側）'], ['two', 'μ≠0（両側）']] },
        { id: 'alpha', name: '有意水準 α', min: 0.01, max: 0.15, step: 0.01, value: 0.05 },
        { id: 'powerN', name: '標本数 n', min: 5, max: 400, step: 5, value: 50 },
        { id: 'effect', name: '真の差 δ/σ', min: 0, max: 1, step: 0.02, value: 0.3 }
      ],
      '',
      '<span>H0下のZ密度</span><span class="second">真の差の下のZ密度</span>'
    );
    attach(root, p => {
      const one = p.testType === 'one';
      const cut = nq(1 - p.alpha / (one ? 1 : 2));
      const shift = p.effect * Math.sqrt(p.powerN);
      const power = 1 - ncdf(cut - shift) + (one ? 0 : ncdf(-cut - shift));
      const norm = x => Math.exp(-x * x / 2) / Math.sqrt(2 * Math.PI);
      const lo = -4;
      const hi = Math.max(5, shift + 4);
      metrics(root, [
        ['臨界値', fmt(cut, 4)],
        ['非心度 δ√n/σ', fmt(shift)],
        ['検出力 1−β', pct(power)],
        ['第二種過誤 β', pct(1 - power)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { values: curve(lo, hi, norm) },
          { values: curve(lo, hi, x => norm(x - shift)), color: C.orange, area: x => x.x > cut }
        ],
        xd: [lo, hi],
        vlines: [{ x: cut, color: C.blue }, ...(one ? [] : [{ x: -cut, color: C.blue }])],
        xlabel: 'z統計量（無次元）',
        ylabel: '確率密度'
      });
      note(
        root,
        `棄却域は<b>${one ? 'Z>' + fmt(cut) : '|Z|>' + fmt(cut)}</b>。検出力は対立分布の棄却域の面積。δ=0なら${one ? '上側' : '両側'}の棄却率はα=${p.alpha}です。${!one ? '橙の塗りは上側だけで、検出力の数値には下側の面積も含みます。' : ''}`,
        '独立正規標本、既知分散のz検定。選んだ真の差に対する検出力であり、H1の事後確率ではない。'
      );
    });
  };

  LABS.table = root => {
    labShell(
      root,
      '2×2分割表の関連を計算',
      '行が2群、列がイベントあり・なし。セルの観測度数を入力。',
      [
        { id: 'cellA', name: '第1群：あり a', type: 'number', min: 1, max: 10000, step: 1, value: 40 },
        { id: 'cellB', name: '第1群：なし b', type: 'number', min: 1, max: 10000, step: 1, value: 60 },
        { id: 'cellC', name: '第2群：あり c', type: 'number', min: 1, max: 10000, step: 1, value: 20 },
        { id: 'cellD', name: '第2群：なし d', type: 'number', min: 1, max: 10000, step: 1, value: 80 }
      ],
      '<div class="table-wrap" data-table></div>'
    );
    attach(root, p => {
      const vals = [p.cellA, p.cellB, p.cellC, p.cellD];
      if (vals.some(x => !Number.isInteger(x) || x < 1 || x > 10000)) {
        $('[data-metrics]', root).innerHTML = '';
        $('[data-chart]', root).innerHTML = '';
        $('[data-table]', root).innerHTML = '';
        note(root, '各セルへ1〜10,000の整数を入力してください。');
        return;
      }
      const [a, b, c, d] = vals;
      const N = a + b + c + d;
      const E = [
        (a + b) * (a + c) / N,
        (a + b) * (b + d) / N,
        (c + d) * (a + c) / N,
        (c + d) * (b + d) / N
      ];
      const chi = vals.reduce((s, v, i) => s + (v - E[i]) ** 2 / E[i], 0);
      const or = a * d / (b * c);
      const rr = (a / (a + b)) / (c / (c + d));
      metrics(root, [
        ['オッズ比 OR', fmt(or)],
        ['リスク比 RR', fmt(rr)],
        ['Pearson χ²（df=1）', fmt(chi)],
        ['漸近p値', fmt(chiP(chi, 1), 5)]
      ]);
      $('[data-table]', root).innerHTML =
        `<table><thead><tr><th>観測度数（期待度数）</th><th>あり</th><th>なし</th></tr></thead>`
        + `<tbody><tr><th>第1群</th><td>${a}（${fmt(E[0], 2)}）</td><td>${b}（${fmt(E[1], 2)}）</td></tr>`
        + `<tr><th>第2群</th><td>${c}（${fmt(E[2], 2)}）</td><td>${d}（${fmt(E[3], 2)}）</td></tr></tbody></table>`;
      plot($('[data-chart]', root), {
        series: [{ kind: 'bars', step: 1, values: [{ x: 1, y: a / (a + b) }, { x: 2, y: c / (c + d), color: C.orange }] }],
        xd: [0.5, 2.5],
        yd: [0, 1],
        xlabel: '1：第1群　2：第2群',
        ylabel: 'イベント割合（無次元）'
      });
      note(
        root,
        `OR=${fmt(or)}、RR=${fmt(rr)}。${
          Math.min(...E) < 5
            ? '<b>期待度数5未満のセルがあり、表示の漸近p値は近似が不適切になり得ます。Fisherの正確検定などを検討してください。</b>'
            : '各期待度数は5以上ですが、標本の独立性などの仮定も確認してください。'
        } 群の割合とオッズの違いを比べてください。`,
        '独立観測の2×2表。p値は無補正のPearson χ²による漸近近似。Yates・Fisherのp値ではない。'
      );
    });
  };

  LABS.regression = root => {
    labShell(
      root,
      '回帰へ1点を追加する',
      '固定した30観測に、位置を変えられる1点を追加。回帰と残差の両方を比較。',
      [
        { id: 'extraX', name: '追加点のx（気温）', min: -5, max: 20, step: 0.5, value: 15 },
        { id: 'extraY', name: '追加点のy（需要）', min: -10, max: 40, step: 0.5, value: 5 },
        { id: 'include', name: '追加点を含める', type: 'select', options: [['yes', '含める'], ['no', '含めない']] }
      ],
      '',
      '<span>基礎データ・基礎回帰</span><span class="second">追加点・追加後の回帰</span>'
    );
    $('[data-note]', root).insertAdjacentHTML(
      'beforebegin',
      '<h4 style="font-size:13px;margin-top:20px">予測値と残差</h4><div class="chart" data-residual></div>'
    );
    const r = rng(341);
    const base = Array.from({ length: 30 }, (_, i) => ({ x: i / 3, y: 3 + 1.8 * i / 3 + 2 * normal(r) }));
    const baseFit = ols(base);
    attach(root, p => {
      const point = { x: p.extraX, y: p.extraY, color: C.orange };
      const pts = p.include === 'yes' ? [...base, point] : base;
      const fit = ols(pts);
      const n = pts.length;
      const xm = mean(pts.map(d => d.x));
      const sxx = pts.reduce((s, d) => s + (d.x - xm) ** 2, 0);
      const hat = 1 / n + (p.extraX - xm) ** 2 / sxx;
      const res = p.extraY - fit.intercept - fit.slope * p.extraX;
      const cook = p.include === 'yes' ? res ** 2 / (2 * fit.s2) * hat / (1 - hat) ** 2 : NaN;
      const xmin = Math.min(-1, p.extraX - 1);
      const xmax = Math.max(11, p.extraX + 1);
      metrics(root, [
        ['傾き β̂1', fmt(fit.slope)],
        ['R²', fmt(fit.r2)],
        ['追加点のleverage', p.include === 'yes' ? fmt(hat) : '対象外'],
        ['追加点のCook距離', p.include === 'yes' ? fmt(cook) : '対象外']
      ]);
      plot($('[data-chart]', root), {
        series: [
          { kind: 'points', values: base },
          { values: [{ x: xmin, y: baseFit.intercept + baseFit.slope * xmin }, { x: xmax, y: baseFit.intercept + baseFit.slope * xmax }], dash: true },
          ...(p.include === 'yes' ? [
            { kind: 'points', values: [point], color: C.orange, r: 6 },
            { values: [{ x: xmin, y: fit.intercept + fit.slope * xmin }, { x: xmax, y: fit.intercept + fit.slope * xmax }], color: C.orange }
          ] : [])
        ],
        xd: [xmin, xmax],
        xlabel: '気温の学習用スケール（℃）',
        ylabel: '需要の学習用スケール（MW）'
      });
      plot($('[data-residual]', root), {
        series: [{
          kind: 'points',
          values: pts.map(d => ({
            x: fit.intercept + fit.slope * d.x,
            y: d.y - fit.intercept - fit.slope * d.x,
            color: d.color
          }))
        }],
        hlines: [{ y: 0, color: C.muted }],
        xlabel: '回帰の予測値（MW）',
        ylabel: '残差（MW）',
        height: 240
      });
      note(
        root,
        `基礎の傾きは${fmt(baseFit.slope)}。${
          p.include === 'yes'
            ? '追加点を遠いxへ動かすとleverageが変わり、回帰線からの距離で影響も変わります。'
            : '現在は追加点を含めず、基礎の回帰を表示中です。'
        }<b>遠いxにあることと、係数を変えることは同じではありません。</b>`,
        '線形の生成データ30観測。単回帰＋切片、通常のOLS。leverageとCook距離は追加後のモデルで計算。'
      );
    });
  };

  LABS.logistic = root => {
    labShell(
      root,
      '係数から確率とオッズを読む',
      'logit p=β0+β1x。xを1増やしたときの倍率を比較。',
      [
        { id: 'intercept', name: '切片 β0', min: -5, max: 5, step: 0.1, value: -2 },
        { id: 'coefficient', name: '傾き β1', min: -2, max: 2, step: 0.1, value: 0.5 },
        { id: 'predictor', name: '現在の x', min: -4, max: 4, step: 0.1, value: 1 }
      ]
    );
    attach(root, p => {
      const logistic = x => 1 / (1 + Math.exp(-p.intercept - p.coefficient * x));
      const prob = logistic(p.predictor);
      const prob2 = logistic(p.predictor + 1);
      metrics(root, [
        ['p(x)', pct(prob)],
        ['p(x+1)', pct(prob2)],
        ['オッズ倍率 exp(β1)', fmt(Math.exp(p.coefficient))],
        ['確率の倍率', fmt(prob2 / prob)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { values: curve(-5, 5, logistic) },
          { kind: 'points', r: 5, values: [{ x: p.predictor, y: prob }, { x: p.predictor + 1, y: prob2 }], color: C.orange }
        ],
        xd: [-5, 5],
        yd: [0, 1],
        xlabel: '説明変数 x（任意単位）',
        ylabel: '条件付き確率 p'
      });
      note(
        root,
        `オッズの倍率は<b>exp(${fmt(p.coefficient, 1)})=${fmt(Math.exp(p.coefficient))}</b>でxに依存しません。確率の倍率は現在のxによって変わります。pが0または1の境界へ近づく様子も確認してください。`,
        '係数を指定したBernoulliのlogitモデル。学習データへの推定ではなく平均構造の計算。'
      );
    });
  };

  LABS.anova = root => {
    labShell(
      root,
      '群間と群内の変動を比べる',
      '3群各8観測の一元配置。真の群平均は0, δ, 2δ。',
      [
        { id: 'gap', name: '隣接群の平均差 δ', min: 0, max: 5, step: 0.1, value: 1 },
        { id: 'noise', name: '共通誤差の標準偏差 σ', min: 0.3, max: 5, step: 0.1, value: 2 }
      ],
      '<div class="table-wrap" data-anova-table></div>'
    );
    const r = rng(542);
    const errors = Array.from({ length: 3 }, () => Array.from({ length: 8 }, () => normal(r)));
    attach(root, p => {
      const groups = errors.map((e, j) => e.map(x => j * p.gap + p.noise * x));
      const mus = groups.map(mean);
      const all = groups.flat();
      const overall = mean(all);
      const ssb = mus.reduce((s, m) => s + 8 * (m - overall) ** 2, 0);
      const ssw = groups.reduce((s, g, j) => s + g.reduce((ss, v) => ss + (v - mus[j]) ** 2, 0), 0);
      const f = (ssb / 2) / (ssw / 21);
      const pv = fpvalue(f, 2, 21);
      const values = groups.flatMap((g, j) => g.map((y, i) => ({ x: j + 1 + (i - 3.5) * 0.025, y })));
      metrics(root, [
        ['群間平均平方 MSB', fmt(ssb / 2)],
        ['群内平均平方 MSW', fmt(ssw / 21)],
        ['F(2,21)', fmt(f)],
        ['p値', fmt(pv, 5)]
      ]);
      $('[data-anova-table]', root).innerHTML =
        `<table><thead><tr><th>変動</th><th>平方和</th><th>自由度</th><th>平均平方</th></tr></thead>`
        + `<tbody><tr><td>群間</td><td>${fmt(ssb)}</td><td>2</td><td>${fmt(ssb / 2)}</td></tr>`
        + `<tr><td>群内</td><td>${fmt(ssw)}</td><td>21</td><td>${fmt(ssw / 21)}</td></tr>`
        + `<tr><td>総計</td><td>${fmt(ssb + ssw)}</td><td>23</td><td>—</td></tr></tbody></table>`;
      plot($('[data-chart]', root), {
        series: [
          { kind: 'points', values },
          { kind: 'points', r: 7, color: C.orange, values: mus.map((m, j) => ({ x: j + 1, y: m })) }
        ],
        xd: [0.5, 3.5],
        xlabel: '群（1 / 2 / 3）',
        ylabel: '応答（任意単位）'
      });
      note(
        root,
        `橙の点は各群の標本平均。真の群間差δを増やす、または群内σを変えると、<b>F=MSB/MSW</b>が変化します。σを変えたときは、標本平均の誤差も変わります。`,
        '独立正規・等分散の誤差モデルから固定乱数で生成。H0は3群の母平均が等しい。点の横ずれは重なりを避ける表示用。'
      );
    });
  };

  LABS.sampling = root => {
    labShell(
      root,
      '有限修正と抽出率',
      '有限母集団Nから、nを非復元単純無作為抽出。σは分母Nの母標準偏差。',
      [
        { id: 'populationN', name: '母集団サイズ N', min: 50, max: 5000, step: 50, value: 1000 },
        { id: 'drawN', name: '抽出数 n', min: 1, max: 5000, step: 1, value: 100 },
        { id: 'finiteSigma', name: '母標準偏差 σ', min: 1, max: 30, step: 1, value: 10 }
      ],
      '',
      '<span>有限修正あり</span><span class="second">復元抽出・独立の式 σ/√n</span>'
    );
    attach(root, p => {
      const n = Math.min(p.drawN, p.populationN);
      $('#drawN', root).max = p.populationN;
      if (n !== p.drawN) {
        $('#drawN', root).value = n;
        $('#drawN-out', root).value = n;
      }
      const fpc = Math.sqrt((p.populationN - n) / (p.populationN - 1));
      const raw = p.finiteSigma / Math.sqrt(n);
      const se = raw * fpc;
      metrics(root, [
        ['抽出率 n/N', pct(n / p.populationN)],
        ['標準誤差 SE', fmt(se, 4)],
        ['有限修正の係数', fmt(fpc, 4)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { values: curve(1, p.populationN, x => p.finiteSigma / Math.sqrt(x) * Math.sqrt((p.populationN - x) / (p.populationN - 1))) },
          { values: curve(1, p.populationN, x => p.finiteSigma / Math.sqrt(x)), color: C.orange }
        ],
        vlines: [{ x: n, color: C.blue }],
        xd: [1, p.populationN],
        xlabel: '抽出数 n（単位数）',
        ylabel: '平均の標準誤差（任意単位）'
      });
      note(
        root,
        `有限修正なしのSE=${fmt(raw, 4)}、修正後=${fmt(se, 4)}。n=Nなら抽出による標準誤差は<b>0</b>になります。測定誤差や非回答バイアスまで0になるという意味ではありません。`,
        '非復元の単純無作為抽出。母分散の分母の定義を統一して計算。曲線のnは表示上連続、実際の抽出数は整数。'
      );
    });
  };

  LABS.pca = root => {
    labShell(
      root,
      '射影方向を変えて分散を測る',
      '母相関行列[[1,ρ],[ρ,1]]から200点を生成。角度はx軸から反時計回り。',
      [
        { id: 'correlation', name: '母相関 ρ', min: -0.95, max: 0.95, step: 0.05, value: 0.8 },
        { id: 'angle', name: '射影方向 θ（度）', min: 0, max: 180, step: 1, value: 45 }
      ],
      '',
      '<span>生成した観測</span><span class="second">選んだ射影方向</span><span class="third">第1主成分の理論方向</span>'
    );
    $('[data-chart]', root).style.maxWidth = '520px';
    $('[data-chart]', root).style.margin = '8px auto';
    attach(root, p => {
      const r = rng(186);
      const points = Array.from({ length: 200 }, () => {
        const x = normal(r);
        const z = normal(r);
        return { x, y: p.correlation * x + Math.sqrt(1 - p.correlation ** 2) * z };
      });
      const theta = p.angle * Math.PI / 180;
      const vx = Math.cos(theta);
      const vy = Math.sin(theta);
      const project = points.map(d => vx * d.x + vy * d.y);
      const maxeig = 1 + Math.abs(p.correlation);
      const eigAngle = p.correlation >= 0 ? Math.PI / 4 : 3 * Math.PI / 4;
      const limit = Math.max(3.5, ...points.map(d => Math.max(Math.abs(d.x), Math.abs(d.y)))) * 1.05;
      const theory = 1 + p.correlation * Math.sin(2 * theta);
      metrics(root, [
        ['選んだ方向の理論分散', fmt(theory)],
        ['その方向の標本分散', fmt(variance(project))],
        ['第1主成分の固有値', fmt(maxeig)],
        ['理論の第1寄与率', pct(maxeig / 2)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { kind: 'points', values: points },
          { values: [{ x: -limit * vx, y: -limit * vy }, { x: limit * vx, y: limit * vy }], color: C.orange },
          {
            values: [
              { x: -limit * Math.cos(eigAngle), y: -limit * Math.sin(eigAngle) },
              { x: limit * Math.cos(eigAngle), y: limit * Math.sin(eigAngle) }
            ],
            color: C.blue,
            dash: true
          }
        ],
        xd: [-limit, limit],
        yd: [-limit, limit],
        square: true,
        xlabel: '標準化変数 x1（無次元）',
        ylabel: '標準化変数 x2（無次元）'
      });
      note(
        root,
        `理論の射影分散は<b>1+ρ sin(2θ)</b>。角度を動かして最大になる方向を探してください。${
          p.correlation === 0
            ? 'ρ=0では全方向の理論分散が1で、第1主成分の方向は一意ではありません。'
            : '理論の第1主成分の方向は' + (p.correlation > 0 ? '45°' : '135°') + 'です。'
        } 有限標本から推定した方向・寄与率は、この理論値とは多少異なります。`,
        '母分散は両変数とも1。表示は母共分散の理論方向、散布図は未再標準化の生成標本。横縦を同じ縮尺で表示し、方向の角度も座標と一致させている。'
      );
    });
  };

  LABS.markov = root => {
    labShell(
      root,
      '状態確率を更新する',
      '行確率ベクトル[正常,故障]と2状態の推移行列。',
      [
        { id: 'fail', name: '正常→故障 a', min: 0, max: 1, step: 0.05, value: 0.1 },
        { id: 'repair', name: '故障→正常 b', min: 0, max: 1, step: 0.05, value: 0.3 },
        { id: 'initial', name: '初期の故障確率', min: 0, max: 1, step: 0.05, value: 0 }
      ],
      '<div class="formula" data-transition></div>',
      '<span>故障確率の推移</span><span class="second">定常故障確率</span>'
    );
    attach(root, p => {
      let f = p.initial;
      const values = [{ x: 0, y: f }];
      for (let t = 1; t <= 40; t++) {
        f = p.fail + (1 - p.fail - p.repair) * f;
        values.push({ x: t, y: f });
      }
      const stationary = p.fail + p.repair > 0 ? p.fail / (p.fail + p.repair) : null;
      $('[data-transition]', root).textContent =
        `P = [ [ ${fmt(1 - p.fail, 2)}, ${fmt(p.fail, 2)} ], [ ${fmt(p.repair, 2)}, ${fmt(1 - p.repair, 2)} ] ]`;
      metrics(root, [
        ['40期後の故障確率', pct(f)],
        ['定常故障確率', stationary === null ? '一意でない' : pct(stationary)],
        ['初期差の減衰係数', fmt(1 - p.fail - p.repair, 2)]
      ]);
      plot($('[data-chart]', root), {
        series: [{ values }],
        xd: [0, 40],
        yd: [0, 1],
        hlines: stationary === null ? [] : [{ y: stationary }],
        xlabel: '期 t（ステップ）',
        ylabel: '故障状態の確率'
      });
      const message = p.fail === 1 && p.repair === 1
        ? 'a=b=1は周期2。一般の初期分布からは故障確率が振動します。'
        : p.fail + p.repair === 0
          ? 'a=b=0では各状態が吸収状態。初期分布のままで、定常分布は一意ではありません。'
          : p.fail === 0 || p.repair === 0
            ? 'この連鎖は既約ではありません。片方の状態が吸収状態になり、その状態の確率へ近づきます。'
            : '既約かつ非周期な連鎖なので、初期分布を変えても同じ定常分布へ近づきます。';
      note(
        root,
        `定常式はπ故障=a/(a+b)（a+b>0）。<b>${message}</b>`,
        '1期の遷移確率を時間に対して一定とするモデル。故障状態にとどまる確率は1−b。'
      );
    });
  };

  LABS.ar = root => {
    labShell(
      root,
      'AR(1)の系列と自己相関',
      'Xt=φXt−1+εt、εt∼N(0,1)。φ=1も選んで単位根と比較。',
      [
        { id: 'phi', name: '自己回帰係数 φ', min: -0.95, max: 1, step: 0.05, value: 0.8 },
        { id: 'arN', name: '表示する時点数', min: 50, max: 300, step: 10, value: 150 }
      ],
      '<button class="btn" data-resample>別の乱数で再生成</button>',
      '<span>生成した系列</span>'
    );
    $('[data-chart]', root).insertAdjacentHTML(
      'afterend',
      '<div class="chart" data-acf></div><div class="legend"><span>標本ACF</span><span class="second">理論ACF（定常の場合）</span></div>'
    );
    let seed = 823;
    attach(root, p => {
      const r = rng(seed);
      const stationary = Math.abs(p.phi) < 1;
      let x = stationary ? normal(r) / Math.sqrt(1 - p.phi ** 2) : 0;
      const xs = [];
      for (let t = 0; t < p.arN; t++) {
        x = p.phi * x + normal(r);
        xs.push(x);
      }
      const avg = mean(xs);
      const den = xs.reduce((s, v) => s + (v - avg) ** 2, 0);
      const acf = Array.from({ length: 16 }, (_, k) => ({
        x: k,
        y: xs.slice(k).reduce((s, v, i) => s + (v - avg) * (xs[i] - avg), 0) / den
      }));
      metrics(root, [
        ['定常条件 |φ|<1', stationary ? '成立' : '不成立'],
        ['理論分散', stationary ? fmt(1 / (1 - p.phi ** 2), 4) : '時間で増加'],
        ['標本の分散', fmt(variance(xs), 4)]
      ]);
      plot($('[data-chart]', root), {
        series: [{ values: xs.map((v, i) => ({ x: i + 1, y: v })) }],
        xlabel: '時間 t（期）',
        ylabel: '系列の値（任意単位）'
      });
      plot($('[data-acf]', root), {
        series: [
          { kind: 'bars', step: 1, values: acf },
          ...(stationary ? [{ values: Array.from({ length: 16 }, (_, k) => ({ x: k, y: p.phi ** k })), color: C.orange }] : [])
        ],
        xd: [-0.5, 15.5],
        yd: [-1.05, 1.05],
        xlabel: 'ラグ k（期）',
        ylabel: '自己相関 ACF',
        height: 245
      });
      note(
        root,
        stationary
          ? '理論のACFは<b>φᵏ</b>。φ<0なら正負が交互に現れます。標本ACFは有限系列での推定なので、理論曲線とは一致しません。'
          : 'φ=1はランダムウォーク。時点が進むと分散が増え、定常AR(1)の理論ACF・分散は使えません。一次差分はこのモデルではεtです。',
        '定常の場合の初期値は定常分布から生成。φ=1では初期値0。標本ACFは標本平均を差し引き、分母を全時点の平方和に固定する規約。'
      );
    });
    $('[data-resample]', root).onclick = () => {
      seed += 109;
      root._update();
    };
  };

  LABS.selection = root => {
    labShell(
      root,
      'AICとBICの選択を比べる',
      'モデルA：ℓA=−80, kA=3。B：ℓB=ℓA+改善量, kB=6。',
      [
        { id: 'modelN', name: '観測数 n', min: 20, max: 1000, step: 10, value: 100 },
        { id: 'improvement', name: 'Bの対数尤度の改善', min: 0, max: 15, step: 0.5, value: 4 }
      ],
      '',
      '<span>AIC</span><span class="second">BIC</span>'
    );
    attach(root, p => {
      const la = -80;
      const lb = la + p.improvement;
      const aicA = -2 * la + 6;
      const aicB = -2 * lb + 12;
      const bicA = -2 * la + 3 * Math.log(p.modelN);
      const bicB = -2 * lb + 6 * Math.log(p.modelN);
      const choose = (a, b) => (a === b ? '同値' : a < b ? 'A' : 'B');
      metrics(root, [
        ['AIC：A / B', fmt(aicA, 1) + ' / ' + fmt(aicB, 1)],
        ['BIC：A / B', fmt(bicA, 2) + ' / ' + fmt(bicB, 2)],
        ['AICの選択', choose(aicA, aicB)],
        ['BICの選択', choose(bicA, bicB)]
      ]);
      const vals = [aicA, aicB, bicA, bicB];
      const lo = Math.min(...vals) - 4;
      const hi = Math.max(...vals) + 4;
      plot($('[data-chart]', root), {
        series: [
          { values: [{ x: 1, y: aicA }, { x: 2, y: aicB }] },
          { values: [{ x: 1, y: bicA }, { x: 2, y: bicB }], color: C.orange }
        ],
        xd: [0.8, 2.2],
        yd: [lo, hi],
        xlabel: 'モデル（1：A、2：B）',
        ylabel: '情報量規準（小さい方を選択）'
      });
      note(
        root,
        `Bはパラメータが3個多いので、AICの追加ペナルティは6、BICは3log n=${fmt(3 * Math.log(p.modelN), 2)}。<b>対数尤度の改善量がペナルティを上回るか</b>を比べます。`,
        '同じデータで比較可能な最大対数尤度を仮定。nを変えたときも尤度値を固定する例示計算であり、データを再推定した結果ではない。'
      );
    });
  };

  LABS.missing = root => {
    labShell(
      root,
      '値に依存した欠測と平均のずれ',
      '元の500観測を生成。欠測確率=logistic(係数×標準化した値−1)。',
      [
        { id: 'missingSlope', name: '値への依存係数', min: 0, max: 4, step: 0.2, value: 2 }
      ],
      '',
      '<span>全500観測の分布</span><span class="second">観測できた値の分布</span>'
    );
    attach(root, p => {
      const r = rng(278);
      const data = Array.from({ length: 500 }, () => ({ y: 100 + 20 * normal(r), u: r() }));
      const observed = data
        .filter(d => d.u > 1 / (1 + Math.exp(-(p.missingSlope * (d.y - 100) / 20 - 1))))
        .map(d => d.y);
      const full = data.map(d => d.y);
      const range = [Math.min(...full) - 2, Math.max(...full) + 2];
      const h1 = histogram(full, 28, range);
      const h2 = histogram(observed, 28, range);
      metrics(root, [
        ['欠測率', pct(1 - observed.length / 500)],
        ['全500観測の平均', fmt(mean(full), 2)],
        ['観測済みの平均', fmt(mean(observed), 2)],
        ['平均の差（観測−全体）', fmt(mean(observed) - mean(full), 2)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { values: h1.points },
          { kind: 'bars', values: h2.points, step: h2.step, color: C.orange }
        ],
        xd: range,
        xlabel: '生成した測定値（任意単位）',
        ylabel: '密度（単位⁻¹）'
      });
      note(
        root,
        p.missingSlope === 0
          ? '係数0では欠測は値に依存しないMCARモデル。有限標本では平均が多少ずれます。'
          : `係数${p.missingSlope}では、高い値ほど欠測しやすくなります。未観測の値自身に欠測が依存する<b>MNARの例</b>です。観測済みの平均をそのまま全体平均とみなす問題を確認してください。`,
        'Y∼N(100,400)、独立一様乱数で欠測を生成。他の共変量はなく、欠測はYに直接依存。分布はそれぞれの観測数で正規化。'
      );
    });
  };

  LABS.posterior = root => {
    labShell(
      root,
      'Beta事前を観測で更新する',
      '事前Beta(a,b)と、独立なBernoulli試行の成功・失敗を統合。',
      [
        { id: 'priorA', name: '事前の a', min: 1, max: 20, step: 1, value: 2 },
        { id: 'priorB', name: '事前の b', min: 1, max: 20, step: 1, value: 3 },
        { id: 'posteriorS', name: '観測の成功数', min: 0, max: 100, step: 1, value: 7 },
        { id: 'posteriorF', name: '観測の失敗数', min: 0, max: 100, step: 1, value: 13 }
      ],
      '',
      '<span>事前密度</span><span class="second">事後密度</span>'
    );
    attach(root, p => {
      const a = p.priorA + p.posteriorS;
      const b = p.priorB + p.posteriorF;
      const mu = a / (a + b);
      const v = a * b / ((a + b) ** 2 * (a + b + 1));
      metrics(root, [
        ['事後分布', 'Beta(' + a + ',' + b + ')'],
        ['事前平均', fmt(p.priorA / (p.priorA + p.priorB))],
        ['事後平均', fmt(mu)],
        ['事後標準偏差', fmt(Math.sqrt(v), 4)]
      ]);
      plot($('[data-chart]', root), {
        series: [
          { values: curve(0.001, 0.999, x => betaPdf(x, p.priorA, p.priorB)) },
          { values: curve(0.001, 0.999, x => betaPdf(x, a, b)), color: C.orange }
        ],
        xd: [0, 1],
        vlines: [{ x: mu, color: C.blue }],
        xlabel: '母比率 p（無次元）',
        ylabel: '密度（無次元）'
      });
      note(
        root,
        `事後は<b>Beta(${p.priorA}+${p.posteriorS}, ${p.priorB}+${p.posteriorF})</b>。事前のa,bを変えて、同じ観測での事後分布の違いを確かめてください。観測が増えると、同じ事前の相対的な寄与は小さくなります。`,
        '共役なBeta–Bernoulliモデル。尤度は独立・同一の成功確率を仮定。密度の高さと区間確率は異なる。'
      );
    });
  };

  LABS.bootstrap = root => {
    labShell(
      root,
      '標本から復元抽出する',
      '固定した30観測の平均について、bootstrap分布を生成。',
      [
        { id: 'bootstrapB', name: '再標本化の回数 B', min: 100, max: 3000, step: 100, value: 1000 },
        { id: 'outlier', name: '外れ値のある標本', type: 'select', options: [['no', '通常の標本'], ['yes', '1観測を180へ変更']] }
      ],
      '<button class="btn" data-resample>別の再標本化で生成</button>'
    );
    let seed = 989;
    const r0 = rng(257);
    const base = Array.from({ length: 30 }, () => 100 + 15 * normal(r0));
    attach(root, p => {
      const data = [...base];
      if (p.outlier === 'yes') data[29] = 180;
      const r = rng(seed);
      const means = Array.from({ length: p.bootstrapB }, () => {
        let sum = 0;
        for (let i = 0; i < data.length; i++) sum += data[Math.floor(r() * data.length)];
        return sum / data.length;
      });
      const h = histogram(means, 30);
      const lo = quantile(means, 0.025);
      const hi = quantile(means, 0.975);
      metrics(root, [
        ['元標本の平均', fmt(mean(data), 3)],
        ['bootstrap SE', fmt(Math.sqrt(variance(means)), 3)],
        ['パーセンタイル95%区間', fmt(lo, 2) + ' 〜 ' + fmt(hi, 2)]
      ]);
      plot($('[data-chart]', root), {
        series: [{ kind: 'bars', values: h.points, step: h.step }],
        xd: h.range,
        vlines: [{ x: lo, color: C.orange }, { x: hi, color: C.orange }],
        xlabel: '再標本化した平均（任意単位）',
        ylabel: '密度（単位⁻¹）'
      });
      note(
        root,
        '元標本から30個を<b>復元抽出</b>し、平均を取り直しました。外れ値を含む標本では、その観測を0回・1回・複数回引くことが分布に影響します。反復回数を増やすと計算の変動は減りますが、元標本の偏りは解消しません。',
        '独立標本を想定した非パラメトリックbootstrap。区間は経験分布の2.5%・97.5%分位点であり、すべての母集団で正確な被覆率95%を保証しない。'
      );
    });
    $('[data-resample]', root).onclick = () => {
      seed += 97;
      root._update();
    };
  };

  LABS.causal = root => {
    const dagSvg = '<svg style="max-width:420px;width:100%;display:block;margin:auto" viewBox="0 0 420 145" role="img" aria-label="DAG：規模Cから施策Aと需要Yへ、施策Aから需要Yへ矢印">'
      + '<defs><marker id="arrow-causal" markerWidth="8" markerHeight="8" refX="7" refY="4" orient="auto"><path d="M0,0L8,4L0,8Z" fill="#546969"/></marker></defs>'
      + '<path d="M190 52L96 93M230 52L324 93M130 113H290" fill="none" stroke="#546969" stroke-width="1.7" marker-end="url(#arrow-causal)"/>'
      + '<rect x="156" y="9" width="108" height="40" rx="8" fill="#e6f3ed"/>'
      + '<rect x="26" y="94" width="108" height="40" rx="8" fill="#e6f3ed"/>'
      + '<rect x="286" y="94" width="108" height="40" rx="8" fill="#e6f3ed"/>'
      + '<g fill="#172b2c" font-size="13" text-anchor="middle">'
      + '<text x="210" y="35">規模 C</text>'
      + '<text x="80" y="120">施策 A</text>'
      + '<text x="340" y="120">需要 Y</text>'
      + '</g></svg>'
      + '<div class="table-wrap" data-causal-table></div>';
    labShell(
      root,
      '交絡による差と調整後の差',
      'C=設備規模、A=省エネ施策、Y=需要。小規模100、大規模200、規模構成は各50%。',
      [
        { id: 'largeTreat', name: '大規模設備の施策率（%）', min: 5, max: 95, step: 5, value: 80 },
        { id: 'treatmentEffect', name: '各規模での施策効果（MW）', min: -30, max: 30, step: 1, value: -10 }
      ],
      dagSvg
    );
    attach(root, p => {
      const t = p.largeTreat / 100;
      const d = p.treatmentEffect;
      const obs1 = (1 - t) * (100 + d) + t * (200 + d);
      const obs0 = t * 100 + (1 - t) * 200;
      const raw = obs1 - obs0;
      metrics(root, [
        ['未調整の平均差', fmt(raw, 1) + ' MW'],
        ['規模で標準化した差', fmt(d, 1) + ' MW'],
        ['このモデルの真の効果', fmt(d, 1) + ' MW']
      ]);
      $('[data-causal-table]', root).innerHTML =
        `<table><thead><tr><th>規模</th><th>施策率</th><th>施策ありの平均</th><th>施策なしの平均</th><th>層内の差</th></tr></thead>`
        + `<tbody><tr><td>小規模（50%）</td><td>${pct(1 - t)}</td><td>${100 + d}</td><td>100</td><td>${d}</td></tr>`
        + `<tr><td>大規模（50%）</td><td>${pct(t)}</td><td>${200 + d}</td><td>200</td><td>${d}</td></tr></tbody></table>`;
      plot($('[data-chart]', root), {
        series: [{ kind: 'bars', step: 1, values: [{ x: 1, y: raw }, { x: 2, y: d, color: C.orange }] }],
        xd: [0.5, 2.5],
        yd: [Math.min(-40, raw - 15, d - 15), Math.max(40, raw + 15, d + 15)],
        hlines: [{ y: 0, color: C.muted }],
        xlabel: '1：未調整差　2：規模で調整した差',
        ylabel: '平均需要の差（MW）'
      });
      note(
        root,
        `施策群は大規模設備を${pct(t)}含み、未施策群は${pct(1 - t)}含みます。未調整差は<b>δ+100(2t−1)=${fmt(raw, 1)}</b>。両群を共通の50%・50%にそろえると${fmt(d, 1)}です。${raw * d < 0 ? '未調整と調整後で差の符号が逆転しています。' : ''}`,
        '規模以外に未測定交絡がなく、施策効果は各規模で一定、交換可能性・positivity・consistencyを仮定した数値例。母集団の期待値であり乱数標本ではない。'
      );
    });
  };

  global.StatLabs = {
    LABS,
    math: { rng, normal, mean, variance, ncdf, nq, logGamma, betaCF, ibeta, gammaP, fpvalue, chiP, betaPdf, quantile, ols },
    utils: { $, $$, escape, fmt, pct, C, plot, tickFmt, histogram, curve, controls, labShell, attach, metrics, note }
  };
})(window);
