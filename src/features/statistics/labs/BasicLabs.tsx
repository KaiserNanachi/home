import { useMemo, useState } from 'react';
import {
  chiP,
  COLORS,
  curve,
  fmt,
  histogram,
  logGamma,
  mean,
  ncdf,
  normal,
  nq,
  ols,
  pct,
  rng,
} from '../math';
import { LabFrame, NumberControl, RangeControl, SelectControl, StatPlot } from '../StatPlot';

export function BayesLab() {
  const [base, setBase] = useState(1);
  const [sens, setSens] = useState(90);
  const [fpRate, setFpRate] = useState(5);
  const b = base / 100;
  const s = sens / 100;
  const f = fpRate / 100;
  const tp = b * s;
  const fp = (1 - b) * f;
  const pp = tp / (tp + fp);

  return (
    <LabFrame
      title="警報の基礎発生率を変える"
      sub="検出率が同じでも、故障率で警報の意味が変わります。"
      presets={
        <>
          <button
            type="button"
            onClick={() => { setBase(1); setSens(90); setFpRate(5); }}
            className="cursor-pointer rounded-full border border-slate-300 bg-slate-50 px-2.5 py-1 text-[11px] font-bold text-slate-700 hover:bg-indigo-50 hover:text-indigo-700"
          >
            希少故障 1%
          </button>
          <button
            type="button"
            onClick={() => { setBase(15); setSens(90); setFpRate(5); }}
            className="cursor-pointer rounded-full border border-slate-300 bg-slate-50 px-2.5 py-1 text-[11px] font-bold text-slate-700 hover:bg-indigo-50 hover:text-indigo-700"
          >
            一般的 15%
          </button>
        </>
      }
      controls={
        <>
          <RangeControl label="故障率（%）" value={base} min={0.1} max={30} step={0.1} onChange={setBase} />
          <RangeControl label="検出率（%）" value={sens} min={50} max={99} step={1} onChange={setSens} />
          <RangeControl label="誤警報率（%）" value={fpRate} min={0.1} max={20} step={0.1} onChange={setFpRate} />
        </>
      }
      metrics={[
        ['警報時の故障確率', pct(pp)],
        ['1万人のうち故障・警報', `${fmt(tp * 10000, 0)}台`],
        ['1万人のうち正常・警報', `${fmt(fp * 10000, 0)}台`],
      ]}
      note={
        <>
          警報が出た設備だけを分母にすると、
          <strong>{fmt(tp * 10000, 1)} / {fmt((tp + fp) * 10000, 1)} = {pct(pp)}</strong>。
          故障率を動かして、正常設備の誤警報との比を確かめてください。
        </>
      }
      assumptions="各設備の故障率・検出率・誤警報率を一定と置いた仮想例。表示は期待台数。"
    >
      <div className="overflow-x-auto rounded-lg border border-border">
        <table className="w-full text-left text-sm">
          <thead className="bg-subtle text-xs text-muted">
            <tr>
              <th className="px-3 py-2">期待台数 / 10,000台</th>
              <th className="px-3 py-2">警報あり</th>
              <th className="px-3 py-2">警報なし</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-border bg-surface">
            <tr>
              <th className="px-3 py-2">故障</th>
              <td className="px-3 py-2">{fmt(tp * 10000, 1)}</td>
              <td className="px-3 py-2">{fmt(b * (1 - s) * 10000, 1)}</td>
            </tr>
            <tr>
              <th className="px-3 py-2">正常</th>
              <td className="px-3 py-2">{fmt(fp * 10000, 1)}</td>
              <td className="px-3 py-2">{fmt((1 - b) * (1 - f) * 10000, 1)}</td>
            </tr>
          </tbody>
        </table>
      </div>
      <StatPlot
        series={[
          { kind: 'bars', step: 1, values: [{ x: 1, y: tp * 10000 }, { x: 2, y: fp * 10000, color: COLORS.orange }] },
        ]}
        xd={[0.5, 2.5]}
        xlabel="1：故障の警報　2：正常の警報"
        ylabel="期待台数（台）"
      />
    </LabFrame>
  );
}

export function DistributionsLab() {
  const [family, setFamily] = useState<'binomial' | 'poisson'>('binomial');
  const [trials, setTrials] = useState(20);
  const [chance, setChance] = useState(0.1);
  const [rate, setRate] = useState(2);
  const [cut, setCut] = useState(3);

  const bin = family === 'binomial';
  const mu = bin ? trials * chance : rate;
  const v = bin ? mu * (1 - chance) : mu;
  const kmax = bin ? trials : Math.max(25, Math.ceil(mu + 9 * Math.sqrt(mu)));
  const values = useMemo(
    () =>
      Array.from({ length: kmax + 1 }, (_, k) => {
        const lp = bin
          ? logGamma(trials + 1) - logGamma(k + 1) - logGamma(trials - k + 1) + k * Math.log(chance) + (trials - k) * Math.log1p(-chance)
          : -rate + k * Math.log(rate) - logGamma(k + 1);
        return { x: k, y: Math.exp(lp), color: k <= cut ? COLORS.orange : COLORS.green };
      }),
    [bin, kmax, trials, chance, rate, cut]
  );
  const cdf = values.filter(d => d.x <= cut).reduce((s, d) => s + d.y, 0);

  return (
    <LabFrame
      title="離散分布の形と裾確率"
      sub="青緑の棒はP(X=k)。橙の棒は閾値以下の確率を足す対象。"
      controls={
        <>
          <SelectControl
            label="分布"
            value={family}
            options={[['binomial', '二項分布 Bin(n,p)'], ['poisson', 'Poisson(λ)']]}
            onChange={setFamily}
          />
          <RangeControl label="二項：試行数 n" value={trials} min={2} max={80} step={1} disabled={!bin} onChange={setTrials} />
          <RangeControl label="二項：成功確率 p" value={chance} min={0.02} max={0.98} step={0.01} disabled={!bin} onChange={setChance} />
          <RangeControl label="Poisson：平均 λ" value={rate} min={0.2} max={20} step={0.2} disabled={bin} onChange={setRate} />
          <RangeControl label="閾値 k（X≤k）" value={cut} min={0} max={80} step={1} onChange={setCut} />
        </>
      }
      metrics={[
        ['理論平均', fmt(mu)],
        ['理論分散', fmt(v)],
        [`P(X≤${cut})`, pct(Math.min(1, cdf))],
      ]}
      legend={[
        { label: '閾値より大きい', color: COLORS.green },
        { label: '閾値以下', color: COLORS.orange },
      ]}
      note={
        bin
          ? '二項分布の平均はnp、分散はnp(1−p)。nを増やしてpを小さくし、npを一定にするとPoissonとの近似を確認できます。'
          : 'Poisson分布の平均と分散はともにλ。少ない平均のときは非対称で、正規近似を機械的に使わないようにします。'
      }
      assumptions="独立試行・一定の成功確率、または一定率のPoissonモデルを仮定。Poissonの表示右端は打切りだが、裾確率の和に十分な範囲を計算。"
    >
      <StatPlot
        series={[{ kind: 'bars', values, step: 1 }]}
        xd={[-0.5, kmax + 0.5]}
        xlabel="成功数・発生数 k（回）"
        ylabel="確率 P(X=k)"
      />
    </LabFrame>
  );
}

export function TransformLab() {
  const [lambda, setLambda] = useState(2);
  const [scale, setScale] = useState(3);
  const xmax = Math.max(5 / lambda, (5 * scale) / lambda);

  return (
    <LabFrame
      title="変数変換と面積"
      sub="X∼Exp(λ)をY=cXへ変換します。"
      controls={
        <>
          <RangeControl label="率 λ" value={lambda} min={0.2} max={3} step={0.1} onChange={setLambda} />
          <RangeControl label="倍率 c" value={scale} min={0.2} max={5} step={0.1} onChange={setScale} />
        </>
      }
      metrics={[
        ['E[X]', fmt(1 / lambda)],
        ['E[Y]', fmt(scale / lambda)],
        ['Yの率 λ/c', fmt(lambda / scale)],
      ]}
      legend={[
        { label: 'Xの密度', color: COLORS.green },
        { label: 'Yの密度', color: COLORS.orange },
      ]}
      note={
        <>
          逆関数はx=y/c、微分の絶対値は1/c。<strong>fY(y)=(λ/c)exp(−λy/c)</strong>。
          横方向へ拡大した分、縦方向の密度が小さくなり、全面積は1のままです。
        </>
      }
      assumptions="c>0、λ>0。図は右端より先にも裾が続く確率密度。"
    >
      <StatPlot
        series={[
          { values: curve(0, xmax, x => lambda * Math.exp(-lambda * x)) },
          { values: curve(0, xmax, x => (lambda / scale) * Math.exp((-lambda * x) / scale)), color: COLORS.orange },
        ]}
        xd={[0, xmax]}
        xlabel="変換前・変換後の値（任意単位）"
        ylabel="確率密度（単位⁻¹）"
      />
    </LabFrame>
  );
}

export function CltLab() {
  const [population, setPopulation] = useState<'exp' | 'uniform' | 'bern'>('exp');
  const [sampleN, setSampleN] = useState(20);
  const [seed, setSeed] = useState(812);

  const { mu, v, se, range, hist, genMean } = useMemo(() => {
    const r = rng(seed);
    const m = population === 'exp' ? 1 : population === 'uniform' ? 0.5 : 0.2;
    const vv = population === 'exp' ? 1 : population === 'uniform' ? 1 / 12 : 0.16;
    const values = Array.from({ length: 2000 }, () => {
      let sum = 0;
      for (let j = 0; j < sampleN; j++) {
        sum +=
          population === 'exp'
            ? -Math.log(Math.max(r(), 1e-12))
            : population === 'uniform'
              ? r()
              : Number(r() < 0.2);
      }
      return sum / sampleN;
    });
    const s = Math.sqrt(vv / sampleN);
    const rngBounds: [number, number] = [Math.min(...values, m - 4 * s), Math.max(...values, m + 4 * s)];
    return { mu: m, v: vv, se: s, range: rngBounds, hist: histogram(values, 34, rngBounds), genMean: mean(values) };
  }, [population, sampleN, seed]);

  return (
    <LabFrame
      title="標本平均の分布を生成する"
      sub="1回の標本数nを変えて、2,000回の標本平均を比較。"
      controls={
        <>
          <SelectControl
            label="母分布"
            value={population}
            options={[['exp', '指数 Exp(1)'], ['uniform', '一様(0,1)'], ['bern', 'Bernoulli(0.2)']]}
            onChange={setPopulation}
          />
          <RangeControl label="1標本の観測数 n" value={sampleN} min={1} max={100} step={1} onChange={setSampleN} />
        </>
      }
      metrics={[
        ['理論 E[X̄]', fmt(mu)],
        ['理論 SE', fmt(se, 4)],
        ['生成平均', fmt(genMean, 4)],
      ]}
      legend={[
        { label: '標本平均のヒストグラム', color: COLORS.green },
        { label: 'CLTの正規近似（密度）', color: COLORS.orange },
      ]}
      note={
        <>
          n={sampleN}、理論の標準誤差は<strong>√({fmt(v, 4)}/{sampleN})={fmt(se, 4)}</strong>。
          元の分布を切り替え、平均の分布が変わる様子を観察してください。
        </>
      }
      assumptions="独立同分布・有限分散を仮定。2,000回の生成結果は理論値と一致しない。Bernoulliの平均は離散的で、棒はビン幅に依存する密度表示。"
    >
      <button
        type="button"
        onClick={() => setSeed(s => s + 137)}
        className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
      >
        別の乱数で再生成
      </button>
      <StatPlot
        series={[
          { kind: 'bars', values: hist.points, step: hist.step },
          {
            values: curve(range[0], range[1], x => Math.exp(-0.5 * ((x - mu) / se) ** 2) / (se * Math.sqrt(2 * Math.PI))),
            color: COLORS.orange,
          },
        ]}
        xd={range}
        xlabel="標本平均 X̄（任意単位）"
        ylabel="密度（単位⁻¹）"
      />
    </LabFrame>
  );
}

export function LikelihoodLab() {
  const [total, setTotal] = useState(20);
  const [successes, setSuccesses] = useState(7);
  const [candidate, setCandidate] = useState(0.35);

  const s = Math.min(successes, total);
  const ll = (x: number) => s * Math.log(x) + (total - s) * Math.log1p(-x);

  return (
    <LabFrame
      title="尤度の最大値を探す"
      sub="成功数を変え、候補pが与える対数尤度を読む。"
      controls={
        <>
          <RangeControl label="試行数 n" value={total} min={2} max={100} step={1} onChange={v => { setTotal(v); if (successes > v) setSuccesses(v); }} />
          <RangeControl label="成功数 s" value={s} min={0} max={total} step={1} onChange={setSuccesses} />
          <RangeControl label="候補 p" value={candidate} min={0.01} max={0.99} step={0.01} onChange={setCandidate} />
        </>
      }
      metrics={[
        ['最尤推定 p̂', fmt(s / total)],
        ['候補の対数尤度', fmt(ll(candidate))],
        ['候補pでの Fisher情報', fmt(total / (candidate * (1 - candidate)), 2)],
      ]}
      legend={[{ label: '対数尤度（定数項を除く）', color: COLORS.green }]}
      note={
        <>
          観測を固定した尤度は<strong>p^{s}(1−p)^{total - s}</strong>。成功{s}回の最大値はp̂={fmt(s / total)}。
          {s === 0 || s === total
            ? '境界p=0または1が最大で、図はその直前まで表示します。'
            : '橙の線は選んだ候補、青の線は最尤推定値です。'}
        </>
      }
      assumptions="独立Bernoulli試行を仮定。尤度はパラメータの確率密度ではない。MLEの境界と内部では漸近理論の適用を区別する。"
    >
      <StatPlot
        series={[{ values: curve(0.001, 0.999, ll) }]}
        vlines={[{ x: candidate, color: COLORS.orange }, { x: s / total, color: COLORS.blue }]}
        xd={[0, 1]}
        xlabel="母比率の候補 p（無次元）"
        ylabel="対数尤度（定数項省略）"
      />
    </LabFrame>
  );
}

export function IntervalsLab() {
  const [ciN, setCiN] = useState(100);
  const [confidence, setConfidence] = useState<'0.95' | '0.90' | '0.99'>('0.95');
  const [seed, setSeed] = useState(989);

  const { conf, z, se, data, cover, xd } = useMemo(() => {
    const c = Number(confidence);
    const zVal = nq((1 + c) / 2);
    const seVal = 10 / Math.sqrt(ciN);
    const r = rng(seed);
    const segs = Array.from({ length: 100 }, (_, i) => {
      const center = 50 + seVal * normal(r);
      const lo = center - zVal * seVal;
      const hi = center + zVal * seVal;
      return { y: i + 1, lo, hi, color: lo <= 50 && hi >= 50 ? COLORS.green : COLORS.orange };
    });
    const cov = segs.filter(d => d.lo <= 50 && d.hi >= 50).length;
    const xmin = Math.min(...segs.map(d => d.lo));
    const xmax = Math.max(...segs.map(d => d.hi));
    return { conf: c, z: zVal, se: seVal, data: segs, cover: cov, xd: [xmin - 0.1 * seVal, xmax + 0.1 * seVal] as [number, number] };
  }, [ciN, confidence, seed]);

  return (
    <LabFrame
      title="信頼区間の被覆を繰り返す"
      sub="100標本から100本のz信頼区間を生成。真のμ=50、σ=10は既知。"
      controls={
        <>
          <RangeControl label="各標本の観測数 n" value={ciN} min={5} max={400} step={5} onChange={setCiN} />
          <SelectControl label="信頼係数" value={confidence} options={[['0.95', '95%'], ['0.90', '90%'], ['0.99', '99%']]} onChange={setConfidence} />
        </>
      }
      metrics={[
        ['今回の被覆', `${cover}/100`],
        ['理論の被覆率', pct(conf)],
        ['各区間の幅', fmt(2 * z * se, 3)],
      ]}
      legend={[
        { label: 'μを含む区間', color: COLORS.green },
        { label: 'μを含まない区間', color: COLORS.orange },
      ]}
      note={
        <>
          青の縦線は固定した母平均μ=50。今回の{cover}本がそれを含みます。
          <strong>{pct(conf)}は手順の長期的な被覆率</strong>で、毎回100本のうち同数が含むという意味ではありません。
        </>
      }
      assumptions="Xi∼N(50,100)の独立標本、σ=10既知。標本平均を正規分布から直接生成した、等価なシミュレーション。"
    >
      <button
        type="button"
        onClick={() => setSeed(s => s + 211)}
        className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
      >
        100標本を再生成
      </button>
      <StatPlot
        series={[{ kind: 'segments', values: data }]}
        xd={xd}
        yd={[0, 101]}
        height={390}
        vlines={[{ x: 50, color: COLORS.blue }]}
        xlabel="母平均 μ の区間（任意単位）"
        ylabel="標本の番号"
      />
    </LabFrame>
  );
}

export function PowerLab() {
  const [testType, setTestType] = useState<'one' | 'two'>('one');
  const [alpha, setAlpha] = useState(0.05);
  const [powerN, setPowerN] = useState(50);
  const [effect, setEffect] = useState(0.3);

  const one = testType === 'one';
  const cut = nq(1 - alpha / (one ? 1 : 2));
  const shift = effect * Math.sqrt(powerN);
  const power = 1 - ncdf(cut - shift) + (one ? 0 : ncdf(-cut - shift));
  const norm = (x: number) => Math.exp((-x * x) / 2) / Math.sqrt(2 * Math.PI);
  const lo = -4;
  const hi = Math.max(5, shift + 4);

  return (
    <LabFrame
      title="有意水準と検出力"
      sub="H0:μ=0、σ=1既知。片側または両側のz検定。"
      presets={
        <>
          <button
            type="button"
            onClick={() => { setTestType('two'); setAlpha(0.05); setPowerN(90); setEffect(0.3); }}
            className="cursor-pointer rounded-full border border-slate-300 bg-slate-50 px-2.5 py-1 text-[11px] font-bold text-slate-700 hover:bg-indigo-50 hover:text-indigo-700"
          >
            検出力 80% 目安
          </button>
          <button
            type="button"
            onClick={() => { setAlpha(0.05); setEffect(0); }}
            className="cursor-pointer rounded-full border border-slate-300 bg-slate-50 px-2.5 py-1 text-[11px] font-bold text-slate-700 hover:bg-indigo-50 hover:text-indigo-700"
          >
            帰無仮説 δ=0
          </button>
        </>
      }
      controls={
        <>
          <SelectControl label="対立仮説" value={testType} options={[['one', 'μ>0（片側）'], ['two', 'μ≠0（両側）']]} onChange={setTestType} />
          <RangeControl label="有意水準 α" value={alpha} min={0.01} max={0.15} step={0.01} onChange={setAlpha} />
          <RangeControl label="標本数 n" value={powerN} min={5} max={400} step={5} onChange={setPowerN} />
          <RangeControl label="真の差 δ/σ" value={effect} min={0} max={1} step={0.02} onChange={setEffect} />
        </>
      }
      metrics={[
        ['臨界値', fmt(cut, 4)],
        ['非心度 δ√n/σ', fmt(shift)],
        ['検出力 1−β', pct(power)],
        ['第二種過誤 β', pct(1 - power)],
      ]}
      legend={[
        { label: 'H0下のZ密度', color: COLORS.green },
        { label: '真の差の下のZ密度', color: COLORS.orange },
      ]}
      note={
        <>
          棄却域は<strong>{one ? `Z>${fmt(cut)}` : `|Z|>${fmt(cut)}`}</strong>。
          検出力は対立分布の棄却域の面積。δ=0なら{one ? '上側' : '両側'}の棄却率はα={alpha}です。
          {!one && '橙の塗りは上側だけで、検出力の数値には下側の面積も含みます。'}
        </>
      }
      assumptions="独立正規標本、既知分散のz検定。選んだ真の差に対する検出力であり、H1の事後確率ではない。"
    >
      <StatPlot
        series={[
          { values: curve(lo, hi, norm) },
          { values: curve(lo, hi, x => norm(x - shift)), color: COLORS.orange, area: p => p.x > cut },
        ]}
        xd={[lo, hi]}
        vlines={[{ x: cut, color: COLORS.blue }, ...(one ? [] : [{ x: -cut, color: COLORS.blue }])]}
        xlabel="z統計量（無次元）"
        ylabel="確率密度"
      />
    </LabFrame>
  );
}

export function TableLab() {
  const [a, setA] = useState(40);
  const [b, setB] = useState(60);
  const [c, setC] = useState(20);
  const [d, setD] = useState(80);
  const vals = [a, b, c, d];
  const valid = vals.every(x => Number.isInteger(x) && x >= 1 && x <= 10000);

  if (!valid) {
    return (
      <LabFrame
        title="2×2分割表の関連を計算"
        sub="行が2群、列がイベントあり・なし。セルの観測度数を入力。"
        controls={
          <>
            <NumberControl label="第1群：あり a" value={a} min={1} max={10000} onChange={setA} />
            <NumberControl label="第1群：なし b" value={b} min={1} max={10000} onChange={setB} />
            <NumberControl label="第2群：あり c" value={c} min={1} max={10000} onChange={setC} />
            <NumberControl label="第2群：なし d" value={d} min={1} max={10000} onChange={setD} />
          </>
        }
        note="各セルへ1〜10,000の整数を入力してください。"
      />
    );
  }

  const N = a + b + c + d;
  const E = [
    ((a + b) * (a + c)) / N,
    ((a + b) * (b + d)) / N,
    ((c + d) * (a + c)) / N,
    ((c + d) * (b + d)) / N,
  ];
  const chi = vals.reduce((s, v, i) => s + (v - E[i]!) ** 2 / E[i]!, 0);
  const or = (a * d) / (b * c);
  const rr = a / (a + b) / (c / (c + d));

  return (
    <LabFrame
      title="2×2分割表の関連を計算"
      sub="行が2群、列がイベントあり・なし。セルの観測度数を入力。"
      controls={
        <>
          <NumberControl label="第1群：あり a" value={a} min={1} max={10000} onChange={setA} />
          <NumberControl label="第1群：なし b" value={b} min={1} max={10000} onChange={setB} />
          <NumberControl label="第2群：あり c" value={c} min={1} max={10000} onChange={setC} />
          <NumberControl label="第2群：なし d" value={d} min={1} max={10000} onChange={setD} />
        </>
      }
      metrics={[
        ['オッズ比 OR', fmt(or)],
        ['リスク比 RR', fmt(rr)],
        ['Pearson χ²（df=1）', fmt(chi)],
        ['漸近p値', fmt(chiP(chi, 1), 5)],
      ]}
      note={
        <>
          OR={fmt(or)}、RR={fmt(rr)}。
          {Math.min(...E) < 5 ? (
            <strong>期待度数5未満のセルがあり、表示の漸近p値は近似が不適切になり得ます。Fisherの正確検定などを検討してください。</strong>
          ) : (
            '各期待度数は5以上ですが、標本の独立性などの仮定も確認してください。'
          )}{' '}
          群の割合とオッズの違いを比べてください。
        </>
      }
      assumptions="独立観測の2×2表。p値は無補正のPearson χ²による漸近近似。Yates・Fisherのp値ではない。"
    >
      <div className="overflow-x-auto rounded-lg border border-border">
        <table className="w-full text-left text-sm">
          <thead className="bg-subtle text-xs text-muted">
            <tr>
              <th className="px-3 py-2">観測度数（期待度数）</th>
              <th className="px-3 py-2">あり</th>
              <th className="px-3 py-2">なし</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-border bg-surface">
            <tr>
              <th className="px-3 py-2">第1群</th>
              <td className="px-3 py-2">{a}（{fmt(E[0]!, 2)}）</td>
              <td className="px-3 py-2">{b}（{fmt(E[1]!, 2)}）</td>
            </tr>
            <tr>
              <th className="px-3 py-2">第2群</th>
              <td className="px-3 py-2">{c}（{fmt(E[2]!, 2)}）</td>
              <td className="px-3 py-2">{d}（{fmt(E[3]!, 2)}）</td>
            </tr>
          </tbody>
        </table>
      </div>
      <StatPlot
        series={[
          { kind: 'bars', step: 1, values: [{ x: 1, y: a / (a + b) }, { x: 2, y: c / (c + d), color: COLORS.orange }] },
        ]}
        xd={[0.5, 2.5]}
        yd={[0, 1]}
        xlabel="1：第1群　2：第2群"
        ylabel="イベント割合（無次元）"
      />
    </LabFrame>
  );
}

const REG_BASE = (() => {
  const r = rng(341);
  return Array.from({ length: 30 }, (_, i) => ({ x: i / 3, y: 3 + (1.8 * i) / 3 + 2 * normal(r) }));
})();
const REG_BASE_FIT = ols(REG_BASE);

export function RegressionLab() {
  const [extraX, setExtraX] = useState(15);
  const [extraY, setExtraY] = useState(5);
  const [include, setInclude] = useState<'yes' | 'no'>('yes');

  const point: { x: number; y: number; color?: string } = { x: extraX, y: extraY, color: COLORS.orange };
  const pts: Array<{ x: number; y: number; color?: string }> = include === 'yes' ? [...REG_BASE, point] : REG_BASE;
  const fit = ols(pts);
  const n = pts.length;
  const xm = mean(pts.map(d => d.x));
  const sxx = pts.reduce((s, d) => s + (d.x - xm) ** 2, 0);
  const hat = 1 / n + (extraX - xm) ** 2 / sxx;
  const res = extraY - fit.intercept - fit.slope * extraX;
  const cook = include === 'yes' ? (res ** 2 / (2 * fit.s2)) * (hat / (1 - hat) ** 2) : NaN;
  const xmin = Math.min(-1, extraX - 1);
  const xmax = Math.max(11, extraX + 1);

  return (
    <LabFrame
      title="回帰へ1点を追加する"
      sub="固定した30観測に、位置を変えられる1点を追加。回帰と残差の両方を比較。"
      controls={
        <>
          <RangeControl label="追加点のx（気温）" value={extraX} min={-5} max={20} step={0.5} onChange={setExtraX} />
          <RangeControl label="追加点のy（需要）" value={extraY} min={-10} max={40} step={0.5} onChange={setExtraY} />
          <SelectControl label="追加点を含める" value={include} options={[['yes', '含める'], ['no', '含めない']]} onChange={setInclude} />
        </>
      }
      metrics={[
        ['傾き β̂1', fmt(fit.slope)],
        ['R²', fmt(fit.r2)],
        ['追加点のleverage', include === 'yes' ? fmt(hat) : '対象外'],
        ['追加点のCook距離', include === 'yes' ? fmt(cook) : '対象外'],
      ]}
      legend={[
        { label: '基礎データ・基礎回帰', color: COLORS.green },
        { label: '追加点・追加後の回帰', color: COLORS.orange },
      ]}
      note={
        <>
          基礎の傾きは{fmt(REG_BASE_FIT.slope)}。
          {include === 'yes'
            ? '追加点を遠いxへ動かすとleverageが変わり、回帰線からの距離で影響も変わります。'
            : '現在は追加点を含めず、基礎の回帰を表示中です。'}
          <strong>遠いxにあることと、係数を変えることは同じではありません。</strong>
        </>
      }
      assumptions="線形の生成データ30観測。単回帰＋切片、通常のOLS。leverageとCook距離は追加後のモデルで計算。"
    >
      <StatPlot
        series={[
          { kind: 'points', values: REG_BASE },
          {
            values: [
              { x: xmin, y: REG_BASE_FIT.intercept + REG_BASE_FIT.slope * xmin },
              { x: xmax, y: REG_BASE_FIT.intercept + REG_BASE_FIT.slope * xmax },
            ],
            dash: true,
          },
          ...(include === 'yes'
            ? [
                { kind: 'points' as const, values: [point], color: COLORS.orange, r: 6 },
                {
                  values: [
                    { x: xmin, y: fit.intercept + fit.slope * xmin },
                    { x: xmax, y: fit.intercept + fit.slope * xmax },
                  ],
                  color: COLORS.orange,
                },
              ]
            : []),
        ]}
        xd={[xmin, xmax]}
        xlabel="気温の学習用スケール（℃）"
        ylabel="需要の学習用スケール（MW）"
      />
      <h4 className="text-xs font-bold text-muted">予測値と残差</h4>
      <StatPlot
        series={[
          {
            kind: 'points',
            values: pts.map(d => ({
              x: fit.intercept + fit.slope * d.x,
              y: d.y - fit.intercept - fit.slope * d.x,
              color: d.color,
            })),
          },
        ]}
        hlines={[{ y: 0, color: COLORS.muted }]}
        xlabel="回帰の予測値（MW）"
        ylabel="残差（MW）"
        height={235}
      />
    </LabFrame>
  );
}

export function LogisticLab() {
  const [intercept, setIntercept] = useState(-2);
  const [coefficient, setCoefficient] = useState(0.5);
  const [predictor, setPredictor] = useState(1);

  const logistic = (x: number) => 1 / (1 + Math.exp(-intercept - coefficient * x));
  const prob = logistic(predictor);
  const prob2 = logistic(predictor + 1);

  return (
    <LabFrame
      title="係数から確率とオッズを読む"
      sub="logit p=β0+β1x。xを1増やしたときの倍率を比較。"
      controls={
        <>
          <RangeControl label="切片 β0" value={intercept} min={-5} max={5} step={0.1} onChange={setIntercept} />
          <RangeControl label="傾き β1" value={coefficient} min={-2} max={2} step={0.1} onChange={setCoefficient} />
          <RangeControl label="現在の x" value={predictor} min={-4} max={4} step={0.1} onChange={setPredictor} />
        </>
      }
      metrics={[
        ['p(x)', pct(prob)],
        ['p(x+1)', pct(prob2)],
        ['オッズ倍率 exp(β1)', fmt(Math.exp(coefficient))],
        ['確率の倍率', fmt(prob2 / prob)],
      ]}
      note={
        <>
          オッズの倍率は<strong>exp({fmt(coefficient, 1)})={fmt(Math.exp(coefficient))}</strong>でxに依存しません。
          確率の倍率は現在のxによって変わります。pが0または1の境界へ近づく様子も確認してください。
        </>
      }
      assumptions="係数を指定したBernoulliのlogitモデル。学習データへの推定ではなく平均構造の計算。"
    >
      <StatPlot
        series={[
          { values: curve(-5, 5, logistic) },
          { kind: 'points', r: 5, values: [{ x: predictor, y: prob }, { x: predictor + 1, y: prob2 }], color: COLORS.orange },
        ]}
        xd={[-5, 5]}
        yd={[0, 1]}
        xlabel="説明変数 x（任意単位）"
        ylabel="条件付き確率 p"
      />
    </LabFrame>
  );
}
