import { useMemo, useState } from 'react';
import {
  betaPdf,
  COLORS,
  curve,
  fmt,
  fpvalue,
  histogram,
  mean,
  normal,
  pct,
  quantile,
  rng,
  variance,
} from '../math';
import { LabFrame, RangeControl, SelectControl, StatPlot } from '../StatPlot';

const ANOVA_ERRORS = (() => {
  const r = rng(542);
  return Array.from({ length: 3 }, () => Array.from({ length: 8 }, () => normal(r)));
})();

export function AnovaLab() {
  const [gap, setGap] = useState(1);
  const [noise, setNoise] = useState(2);

  const groups = ANOVA_ERRORS.map((e, j) => e.map(x => j * gap + noise * x));
  const mus = groups.map(mean);
  const all = groups.flat();
  const overall = mean(all);
  const ssb = mus.reduce((s, m) => s + 8 * (m - overall) ** 2, 0);
  const ssw = groups.reduce((s, g, j) => s + g.reduce((ss, v) => ss + (v - mus[j]!) ** 2, 0), 0);
  const f = ssb / 2 / (ssw / 21);
  const pv = fpvalue(f, 2, 21);
  const values = groups.flatMap((g, j) => g.map((y, i) => ({ x: j + 1 + (i - 3.5) * 0.025, y })));

  return (
    <LabFrame
      title="群間と群内の変動を比べる"
      sub="3群各8観測の一元配置。真の群平均は0, δ, 2δ。"
      controls={
        <>
          <RangeControl label="隣接群の平均差 δ" value={gap} min={0} max={5} step={0.1} onChange={setGap} />
          <RangeControl label="共通誤差の標準偏差 σ" value={noise} min={0.3} max={5} step={0.1} onChange={setNoise} />
        </>
      }
      metrics={[
        ['群間平均平方 MSB', fmt(ssb / 2)],
        ['群内平均平方 MSW', fmt(ssw / 21)],
        ['F(2,21)', fmt(f)],
        ['p値', fmt(pv, 5)],
      ]}
      note={
        <>
          橙の点は各群の標本平均。真の群間差δを増やす、または群内σを変えると、
          <strong>F=MSB/MSW</strong>が変化します。σを変えたときは、標本平均の誤差も変わります。
        </>
      }
      assumptions="独立正規・等分散の誤差モデルから固定乱数で生成。H0は3群の母平均が等しい。点の横ずれは重なりを避ける表示用。"
    >
      <div className="overflow-x-auto rounded-lg border border-border">
        <table className="w-full text-left text-sm">
          <thead className="bg-subtle text-xs text-muted">
            <tr>
              <th className="px-3 py-2">変動</th>
              <th className="px-3 py-2">平方和</th>
              <th className="px-3 py-2">自由度</th>
              <th className="px-3 py-2">平均平方</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-border bg-surface">
            <tr>
              <td className="px-3 py-2">群間</td>
              <td className="px-3 py-2">{fmt(ssb)}</td>
              <td className="px-3 py-2">2</td>
              <td className="px-3 py-2">{fmt(ssb / 2)}</td>
            </tr>
            <tr>
              <td className="px-3 py-2">群内</td>
              <td className="px-3 py-2">{fmt(ssw)}</td>
              <td className="px-3 py-2">21</td>
              <td className="px-3 py-2">{fmt(ssw / 21)}</td>
            </tr>
            <tr>
              <td className="px-3 py-2">総計</td>
              <td className="px-3 py-2">{fmt(ssb + ssw)}</td>
              <td className="px-3 py-2">23</td>
              <td className="px-3 py-2">—</td>
            </tr>
          </tbody>
        </table>
      </div>
      <StatPlot
        series={[
          { kind: 'points', values },
          { kind: 'points', r: 7, color: COLORS.orange, values: mus.map((m, j) => ({ x: j + 1, y: m })) },
        ]}
        xd={[0.5, 3.5]}
        xlabel="群（1 / 2 / 3）"
        ylabel="応答（任意単位）"
      />
    </LabFrame>
  );
}

export function SamplingLab() {
  const [populationN, setPopulationN] = useState(1000);
  const [drawN, setDrawN] = useState(100);
  const [finiteSigma, setFiniteSigma] = useState(10);

  const n = Math.min(drawN, populationN);
  const fpc = Math.sqrt((populationN - n) / (populationN - 1));
  const raw = finiteSigma / Math.sqrt(n);
  const se = raw * fpc;

  return (
    <LabFrame
      title="有限修正と抽出率"
      sub="有限母集団Nから、nを非復元単純無作為抽出。σは分母Nの母標準偏差。"
      controls={
        <>
          <RangeControl label="母集団サイズ N" value={populationN} min={50} max={5000} step={50} onChange={v => { setPopulationN(v); if (drawN > v) setDrawN(v); }} />
          <RangeControl label="抽出数 n" value={n} min={1} max={populationN} step={1} onChange={setDrawN} />
          <RangeControl label="母標準偏差 σ" value={finiteSigma} min={1} max={30} step={1} onChange={setFiniteSigma} />
        </>
      }
      metrics={[
        ['抽出率 n/N', pct(n / populationN)],
        ['標準誤差 SE', fmt(se, 4)],
        ['有限修正の係数', fmt(fpc, 4)],
      ]}
      legend={[
        { label: '有限修正あり', color: COLORS.green },
        { label: '復元抽出・独立の式 σ/√n', color: COLORS.orange },
      ]}
      note={
        <>
          有限修正なしのSE={fmt(raw, 4)}、修正後={fmt(se, 4)}。n=Nなら抽出による標準誤差は<strong>0</strong>になります。
          測定誤差や非回答バイアスまで0になるという意味ではありません。
        </>
      }
      assumptions="非復元の単純無作為抽出。母分散の分母の定義を統一して計算。曲線のnは表示上連続、実際の抽出数は整数。"
    >
      <StatPlot
        series={[
          { values: curve(1, populationN, x => (finiteSigma / Math.sqrt(x)) * Math.sqrt((populationN - x) / (populationN - 1))) },
          { values: curve(1, populationN, x => finiteSigma / Math.sqrt(x)), color: COLORS.orange },
        ]}
        vlines={[{ x: n, color: COLORS.blue }]}
        xd={[1, populationN]}
        xlabel="抽出数 n（単位数）"
        ylabel="平均の標準誤差（任意単位）"
      />
    </LabFrame>
  );
}

export function PcaLab() {
  const [correlation, setCorrelation] = useState(0.8);
  const [angle, setAngle] = useState(45);

  const { points, project, maxeig, eigAngle, limit, theory, vx, vy } = useMemo(() => {
    const r = rng(186);
    const pts = Array.from({ length: 200 }, () => {
      const x = normal(r);
      const z = normal(r);
      return { x, y: correlation * x + Math.sqrt(1 - correlation ** 2) * z };
    });
    const theta = (angle * Math.PI) / 180;
    const vxv = Math.cos(theta);
    const vyv = Math.sin(theta);
    const proj = pts.map(d => vxv * d.x + vyv * d.y);
    const lim = Math.max(3.5, ...pts.map(d => Math.max(Math.abs(d.x), Math.abs(d.y)))) * 1.05;
    return {
      points: pts,
      project: proj,
      maxeig: 1 + Math.abs(correlation),
      eigAngle: correlation >= 0 ? Math.PI / 4 : (3 * Math.PI) / 4,
      limit: lim,
      theory: 1 + correlation * Math.sin(2 * theta),
      vx: vxv,
      vy: vyv,
    };
  }, [correlation, angle]);

  return (
    <LabFrame
      title="射影方向を変えて分散を測る"
      sub="母相関行列[[1,ρ],[ρ,1]]から200点を生成。角度はx軸から反時計回り。"
      controls={
        <>
          <RangeControl label="母相関 ρ" value={correlation} min={-0.95} max={0.95} step={0.05} onChange={setCorrelation} />
          <RangeControl label="射影方向 θ（度）" value={angle} min={0} max={180} step={1} onChange={setAngle} />
        </>
      }
      metrics={[
        ['選んだ方向の理論分散', fmt(theory)],
        ['その方向の標本分散', fmt(variance(project))],
        ['第1主成分の固有値', fmt(maxeig)],
        ['理論の第1寄与率', pct(maxeig / 2)],
      ]}
      legend={[
        { label: '生成した観測', color: COLORS.green },
        { label: '選んだ射影方向', color: COLORS.orange },
        { label: '第1主成分の理論方向', color: COLORS.blue },
      ]}
      note={
        <>
          理論の射影分散は<strong>1+ρ sin(2θ)</strong>。角度を動かして最大になる方向を探してください。
          {correlation === 0
            ? 'ρ=0では全方向の理論分散が1で、第1主成分の方向は一意ではありません。'
            : `理論の第1主成分の方向は${correlation > 0 ? '45°' : '135°'}です。`}
          有限標本から推定した方向・寄与率は、この理論値とは多少異なります。
        </>
      }
      assumptions="母分散は両変数とも1。表示は母共分散の理論方向、散布図は未再標準化の生成標本。横縦を同じ縮尺で表示し、方向の角度も座標と一致させている。"
    >
      <StatPlot
        series={[
          { kind: 'points', values: points },
          { values: [{ x: -limit * vx, y: -limit * vy }, { x: limit * vx, y: limit * vy }], color: COLORS.orange },
          {
            values: [
              { x: -limit * Math.cos(eigAngle), y: -limit * Math.sin(eigAngle) },
              { x: limit * Math.cos(eigAngle), y: limit * Math.sin(eigAngle) },
            ],
            color: COLORS.blue,
            dash: true,
          },
        ]}
        xd={[-limit, limit]}
        yd={[-limit, limit]}
        width={480}
        square
        maxWidth={480}
        xlabel="標準化変数 x1（無次元）"
        ylabel="標準化変数 x2（無次元）"
      />
    </LabFrame>
  );
}

export function MarkovLab() {
  const [fail, setFail] = useState(0.1);
  const [repair, setRepair] = useState(0.3);
  const [initial, setInitial] = useState(0);

  let f = initial;
  const values = [{ x: 0, y: f }];
  for (let t = 1; t <= 40; t++) {
    f = fail + (1 - fail - repair) * f;
    values.push({ x: t, y: f });
  }
  const stationary = fail + repair > 0 ? fail / (fail + repair) : null;
  const message =
    fail === 1 && repair === 1
      ? 'a=b=1は周期2。一般の初期分布からは故障確率が振動します。'
      : fail + repair === 0
        ? 'a=b=0では各状態が吸収状態。初期分布のままで、定常分布は一意ではありません。'
        : fail === 0 || repair === 0
          ? 'この連鎖は既約ではありません。片方の状態が吸収状態になり、その状態の確率へ近づきます。'
          : '既約かつ非周期な連鎖なので、初期分布を変えても同じ定常分布へ近づきます。';

  return (
    <LabFrame
      title="状態確率を更新する"
      sub="行確率ベクトル[正常,故障]と2状態の推移行列。"
      controls={
        <>
          <RangeControl label="正常→故障 a" value={fail} min={0} max={1} step={0.05} onChange={setFail} />
          <RangeControl label="故障→正常 b" value={repair} min={0} max={1} step={0.05} onChange={setRepair} />
          <RangeControl label="初期の故障確率" value={initial} min={0} max={1} step={0.05} onChange={setInitial} />
        </>
      }
      metrics={[
        ['40期後の故障確率', pct(f)],
        ['定常故障確率', stationary === null ? '一意でない' : pct(stationary)],
        ['初期差の減衰係数', fmt(1 - fail - repair, 2)],
      ]}
      legend={[
        { label: '故障確率の推移', color: COLORS.green },
        { label: '定常故障確率', color: COLORS.orange },
      ]}
      note={
        <>
          定常式はπ故障=a/(a+b)（a+b&gt;0）。<strong>{message}</strong>
        </>
      }
      assumptions="1期の遷移確率を時間に対して一定とするモデル。故障状態にとどまる確率は1−b。"
    >
      <div className="rounded-lg border border-border bg-paper px-4 py-2.5 text-center font-mono text-sm font-semibold text-ink">
        P = [ [ {fmt(1 - fail, 2)}, {fmt(fail, 2)} ], [ {fmt(repair, 2)}, {fmt(1 - repair, 2)} ] ]
      </div>
      <StatPlot
        series={[{ values }]}
        xd={[0, 40]}
        yd={[0, 1]}
        hlines={stationary === null ? [] : [{ y: stationary }]}
        xlabel="期 t（ステップ）"
        ylabel="故障状態の確率"
      />
    </LabFrame>
  );
}

export function ArLab() {
  const [phi, setPhi] = useState(0.8);
  const [arN, setArN] = useState(150);
  const [seed, setSeed] = useState(823);

  const stationary = Math.abs(phi) < 1;
  const { xs, acf } = useMemo(() => {
    const r = rng(seed);
    let x = Math.abs(phi) < 1 ? normal(r) / Math.sqrt(1 - phi ** 2) : 0;
    const series: number[] = [];
    for (let t = 0; t < arN; t++) {
      x = phi * x + normal(r);
      series.push(x);
    }
    const avg = mean(series);
    const den = series.reduce((s, v) => s + (v - avg) ** 2, 0) || 1;
    const acfVals = Array.from({ length: 16 }, (_, k) => ({
      x: k,
      y: series.slice(k).reduce((s, v, i) => s + (v - avg) * (series[i]! - avg), 0) / den,
    }));
    return { xs: series, acf: acfVals };
  }, [phi, arN, seed]);

  return (
    <LabFrame
      title="AR(1)の系列と自己相関"
      sub="Xt=φXt−1+εt、εt∼N(0,1)。φ=1も選んで単位根と比較。"
      controls={
        <>
          <RangeControl label="自己回帰係数 φ" value={phi} min={-0.95} max={1} step={0.05} onChange={setPhi} />
          <RangeControl label="表示する時点数" value={arN} min={50} max={300} step={10} onChange={setArN} />
        </>
      }
      metrics={[
        ['定常条件 |φ|<1', stationary ? '成立' : '不成立'],
        ['理論分散', stationary ? fmt(1 / (1 - phi ** 2), 4) : '時間で増加'],
        ['標本の分散', fmt(variance(xs), 4)],
      ]}
      legend={[
        { label: '標本ACF', color: COLORS.green },
        { label: '理論ACF（定常の場合）', color: COLORS.orange },
      ]}
      note={
        stationary ? (
          <>
            理論のACFは<strong>φᵏ</strong>。φ&lt;0なら正負が交互に現れます。標本ACFは有限系列での推定なので、理論曲線とは一致しません。
          </>
        ) : (
          'φ=1はランダムウォーク。時点が進むと分散が増え、定常AR(1)の理論ACF・分散は使えません。一次差分はこのモデルではεtです。'
        )
      }
      assumptions="定常の場合の初期値は定常分布から生成。φ=1では初期値0。標本ACFは標本平均を差し引き、分母を全時点の平方和に固定する規約。"
    >
      <button
        type="button"
        onClick={() => setSeed(s => s + 109)}
        className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
      >
        別の乱数で再生成
      </button>
      <StatPlot
        series={[{ values: xs.map((v, i) => ({ x: i + 1, y: v })) }]}
        xlabel="時間 t（期）"
        ylabel="系列の値（任意単位）"
      />
      <StatPlot
        series={[
          { kind: 'bars', step: 1, values: acf },
          ...(stationary ? [{ values: Array.from({ length: 16 }, (_, k) => ({ x: k, y: phi ** k })), color: COLORS.orange }] : []),
        ]}
        xd={[-0.5, 15.5]}
        yd={[-1.05, 1.05]}
        xlabel="ラグ k（期）"
        ylabel="自己相関 ACF"
        height={240}
      />
    </LabFrame>
  );
}

export function SelectionLab() {
  const [modelN, setModelN] = useState(100);
  const [improvement, setImprovement] = useState(4);

  const la = -80;
  const lb = la + improvement;
  const aicA = -2 * la + 6;
  const aicB = -2 * lb + 12;
  const bicA = -2 * la + 3 * Math.log(modelN);
  const bicB = -2 * lb + 6 * Math.log(modelN);
  const choose = (a: number, b: number) => (a === b ? '同値' : a < b ? 'A' : 'B');
  const vals = [aicA, aicB, bicA, bicB];

  return (
    <LabFrame
      title="AICとBICの選択を比べる"
      sub="モデルA：ℓA=−80, kA=3。B：ℓB=ℓA+改善量, kB=6。"
      controls={
        <>
          <RangeControl label="観測数 n" value={modelN} min={20} max={1000} step={10} onChange={setModelN} />
          <RangeControl label="Bの対数尤度の改善" value={improvement} min={0} max={15} step={0.5} onChange={setImprovement} />
        </>
      }
      metrics={[
        ['AIC：A / B', `${fmt(aicA, 1)} / ${fmt(aicB, 1)}`],
        ['BIC：A / B', `${fmt(bicA, 2)} / ${fmt(bicB, 2)}`],
        ['AICの選択', choose(aicA, aicB)],
        ['BICの選択', choose(bicA, bicB)],
      ]}
      legend={[
        { label: 'AIC', color: COLORS.green },
        { label: 'BIC', color: COLORS.orange },
      ]}
      note={
        <>
          Bはパラメータが3個多いので、AICの追加ペナルティは6、BICは3log n={fmt(3 * Math.log(modelN), 2)}。
          <strong>対数尤度の改善量がペナルティを上回るか</strong>を比べます。
        </>
      }
      assumptions="同じデータで比較可能な最大対数尤度を仮定。nを変えたときも尤度値を固定する例示計算であり、データを再推定した結果ではない。"
    >
      <StatPlot
        series={[
          { values: [{ x: 1, y: aicA }, { x: 2, y: aicB }] },
          { values: [{ x: 1, y: bicA }, { x: 2, y: bicB }], color: COLORS.orange },
        ]}
        xd={[0.8, 2.2]}
        yd={[Math.min(...vals) - 4, Math.max(...vals) + 4]}
        xlabel="モデル（1：A、2：B）"
        ylabel="情報量規準（小さい方を選択）"
      />
    </LabFrame>
  );
}

const MISSING_DATA = (() => {
  const r = rng(278);
  return Array.from({ length: 500 }, () => ({ y: 100 + 20 * normal(r), u: r() }));
})();

export function MissingLab() {
  const [missingSlope, setMissingSlope] = useState(2);

  const observed = MISSING_DATA.filter(
    d => d.u > 1 / (1 + Math.exp(-((missingSlope * (d.y - 100)) / 20 - 1)))
  ).map(d => d.y);
  const full = MISSING_DATA.map(d => d.y);
  const range: [number, number] = [Math.min(...full) - 2, Math.max(...full) + 2];
  const h1 = histogram(full, 28, range);
  const h2 = histogram(observed, 28, range);

  return (
    <LabFrame
      title="値に依存した欠測と平均のずれ"
      sub="元の500観測を生成。欠測確率=logistic(係数×標準化した値−1)。"
      controls={
        <RangeControl label="値への依存係数" value={missingSlope} min={0} max={4} step={0.2} onChange={setMissingSlope} />
      }
      metrics={[
        ['欠測率', pct(1 - observed.length / 500)],
        ['全500観測の平均', fmt(mean(full), 2)],
        ['観測済みの平均', fmt(mean(observed), 2)],
        ['平均の差（観測−全体）', fmt(mean(observed) - mean(full), 2)],
      ]}
      legend={[
        { label: '全500観測の分布', color: COLORS.green },
        { label: '観測できた値の分布', color: COLORS.orange },
      ]}
      note={
        missingSlope === 0 ? (
          '係数0では欠測は値に依存しないMCARモデル。有限標本では平均が多少ずれます。'
        ) : (
          <>
            係数{missingSlope}では、高い値ほど欠測しやすくなります。未観測の値自身に欠測が依存する
            <strong>MNARの例</strong>です。観測済みの平均をそのまま全体平均とみなす問題を確認してください。
          </>
        )
      }
      assumptions="Y∼N(100,400)、独立一様乱数で欠測を生成。他の共変量はなく、欠測はYに直接依存。分布はそれぞれの観測数で正規化。"
    >
      <StatPlot
        series={[
          { values: h1.points },
          { kind: 'bars', values: h2.points, step: h2.step, color: COLORS.orange },
        ]}
        xd={range}
        xlabel="生成した測定値（任意単位）"
        ylabel="密度（単位⁻¹）"
      />
    </LabFrame>
  );
}

export function PosteriorLab() {
  const [priorA, setPriorA] = useState(2);
  const [priorB, setPriorB] = useState(3);
  const [posteriorS, setPosteriorS] = useState(7);
  const [posteriorF, setPosteriorF] = useState(13);

  const a = priorA + posteriorS;
  const b = priorB + posteriorF;
  const mu = a / (a + b);
  const v = (a * b) / ((a + b) ** 2 * (a + b + 1));

  return (
    <LabFrame
      title="Beta事前を観測で更新する"
      sub="事前Beta(a,b)と、独立なBernoulli試行の成功・失敗を統合。"
      controls={
        <>
          <RangeControl label="事前の a" value={priorA} min={1} max={20} step={1} onChange={setPriorA} />
          <RangeControl label="事前の b" value={priorB} min={1} max={20} step={1} onChange={setPriorB} />
          <RangeControl label="観測の成功数" value={posteriorS} min={0} max={100} step={1} onChange={setPosteriorS} />
          <RangeControl label="観測の失敗数" value={posteriorF} min={0} max={100} step={1} onChange={setPosteriorF} />
        </>
      }
      metrics={[
        ['事後分布', `Beta(${a},${b})`],
        ['事前平均', fmt(priorA / (priorA + priorB))],
        ['事後平均', fmt(mu)],
        ['事後標準偏差', fmt(Math.sqrt(v), 4)],
      ]}
      legend={[
        { label: '事前密度', color: COLORS.green },
        { label: '事後密度', color: COLORS.orange },
      ]}
      note={
        <>
          事後は<strong>Beta({priorA}+{posteriorS}, {priorB}+{posteriorF})</strong>。
          事前のa,bを変えて、同じ観測での事後分布の違いを確かめてください。観測が増えると、同じ事前の相対的な寄与は小さくなります。
        </>
      }
      assumptions="共役なBeta–Bernoulliモデル。尤度は独立・同一の成功確率を仮定。密度の高さと区間確率は異なる。"
    >
      <StatPlot
        series={[
          { values: curve(0.001, 0.999, x => betaPdf(x, priorA, priorB)) },
          { values: curve(0.001, 0.999, x => betaPdf(x, a, b)), color: COLORS.orange },
        ]}
        xd={[0, 1]}
        vlines={[{ x: mu, color: COLORS.blue }]}
        xlabel="母比率 p（無次元）"
        ylabel="密度（無次元）"
      />
    </LabFrame>
  );
}

const BOOT_BASE = (() => {
  const r0 = rng(257);
  return Array.from({ length: 30 }, () => 100 + 15 * normal(r0));
})();

export function BootstrapLab() {
  const [bootstrapB, setBootstrapB] = useState(1000);
  const [outlier, setOutlier] = useState<'no' | 'yes'>('no');
  const [seed, setSeed] = useState(989);

  const { data, means, h, lo, hi } = useMemo(() => {
    const arr = [...BOOT_BASE];
    if (outlier === 'yes') arr[29] = 180;
    const r = rng(seed);
    const ms = Array.from({ length: bootstrapB }, () => {
      let sum = 0;
      for (let i = 0; i < arr.length; i++) sum += arr[Math.floor(r() * arr.length)]!;
      return sum / arr.length;
    });
    return {
      data: arr,
      means: ms,
      h: histogram(ms, 30),
      lo: quantile(ms, 0.025),
      hi: quantile(ms, 0.975),
    };
  }, [bootstrapB, outlier, seed]);

  return (
    <LabFrame
      title="標本から復元抽出する"
      sub="固定した30観測の平均について、bootstrap分布を生成。"
      controls={
        <>
          <RangeControl label="再標本化の回数 B" value={bootstrapB} min={100} max={3000} step={100} onChange={setBootstrapB} />
          <SelectControl label="外れ値のある標本" value={outlier} options={[['no', '通常の標本'], ['yes', '1観測を180へ変更']]} onChange={setOutlier} />
        </>
      }
      metrics={[
        ['元標本の平均', fmt(mean(data), 3)],
        ['bootstrap SE', fmt(Math.sqrt(variance(means)), 3)],
        ['パーセンタイル95%区間', `${fmt(lo, 2)} 〜 ${fmt(hi, 2)}`],
      ]}
      note={
        <>
          元標本から30個を<strong>復元抽出</strong>し、平均を取り直しました。外れ値を含む標本では、その観測を0回・1回・複数回引くことが分布に影響します。
          反復回数を増やすと計算の変動は減りますが、元標本の偏りは解消しません。
        </>
      }
      assumptions="独立標本を想定した非パラメトリックbootstrap。区間は経験分布の2.5%・97.5%分位点であり、すべての母集団で正確な被覆率95%を保証しない。"
    >
      <button
        type="button"
        onClick={() => setSeed(s => s + 97)}
        className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
      >
        別の再標本化で生成
      </button>
      <StatPlot
        series={[{ kind: 'bars', values: h.points, step: h.step }]}
        xd={h.range}
        vlines={[{ x: lo, color: COLORS.orange }, { x: hi, color: COLORS.orange }]}
        xlabel="再標本化した平均（任意単位）"
        ylabel="密度（単位⁻¹）"
      />
    </LabFrame>
  );
}

export function CausalLab() {
  const [largeTreat, setLargeTreat] = useState(80);
  const [treatmentEffect, setTreatmentEffect] = useState(-10);

  const t = largeTreat / 100;
  const d = treatmentEffect;
  const obs1 = (1 - t) * (100 + d) + t * (200 + d);
  const obs0 = t * 100 + (1 - t) * 200;
  const raw = obs1 - obs0;

  return (
    <LabFrame
      title="交絡による差と調整後の差"
      sub="C=設備規模、A=省エネ施策、Y=需要。小規模100、大規模200、規模構成は各50%。"
      presets={
        <>
          <button
            type="button"
            onClick={() => { setLargeTreat(80); setTreatmentEffect(-10); }}
            className="cursor-pointer rounded-full border border-rose-200 bg-rose-50 px-2.5 py-1 text-[11px] font-bold text-rose-700 hover:bg-rose-100"
          >
            シンプソンの逆転
          </button>
          <button
            type="button"
            onClick={() => { setLargeTreat(50); setTreatmentEffect(-10); }}
            className="cursor-pointer rounded-full border border-slate-300 bg-slate-50 px-2.5 py-1 text-[11px] font-bold text-slate-700 hover:bg-indigo-50 hover:text-indigo-700"
          >
            交絡なし（50%）
          </button>
        </>
      }
      controls={
        <>
          <RangeControl label="大規模設備の施策率（%）" value={largeTreat} min={5} max={95} step={5} onChange={setLargeTreat} />
          <RangeControl label="各規模での施策効果（MW）" value={treatmentEffect} min={-30} max={30} step={1} onChange={setTreatmentEffect} />
        </>
      }
      metrics={[
        ['未調整の平均差', `${fmt(raw, 1)} MW`],
        ['規模で標準化した差', `${fmt(d, 1)} MW`],
        ['このモデルの真の効果', `${fmt(d, 1)} MW`],
      ]}
      note={
        <>
          施策群は大規模設備を{pct(t)}含み、未施策群は{pct(1 - t)}含みます。
          未調整差は<strong>δ+100(2t−1)={fmt(raw, 1)}</strong>。
          両群を共通の50%・50%にそろえると{fmt(d, 1)}です。
          {raw * d < 0 && '未調整と調整後で差の符号が逆転しています。'}
        </>
      }
      assumptions="規模以外に未測定交絡がなく、施策効果は各規模で一定、交換可能性・positivity・consistencyを仮定した数値例。母集団の期待値であり乱数標本ではない。"
    >
      <svg
        viewBox="0 0 420 145"
        role="img"
        aria-label="DAG：規模Cから施策Aと需要Yへ、施策Aから需要Yへ矢印"
        className="mx-auto block w-full max-w-[420px]"
      >
        <defs>
          <marker id="arrow-causal" markerWidth="8" markerHeight="8" refX="7" refY="4" orient="auto">
            <path d="M0,0L8,4L0,8Z" fill="#546969" />
          </marker>
        </defs>
        <path d="M190 52L96 93M230 52L324 93M130 113H290" fill="none" stroke="#546969" strokeWidth="1.7" markerEnd="url(#arrow-causal)" />
        <rect x="156" y="9" width="108" height="40" rx="8" fill="#e8f1e4" stroke="#2e5a34" />
        <rect x="26" y="94" width="108" height="40" rx="8" fill="#e8f1e4" stroke="#2e5a34" />
        <rect x="286" y="94" width="108" height="40" rx="8" fill="#e8f1e4" stroke="#2e5a34" />
        <g fill="#1f241c" fontSize="13" fontWeight="600" textAnchor="middle">
          <text x="210" y="34">規模 C</text>
          <text x="80" y="119">施策 A</text>
          <text x="340" y="119">需要 Y</text>
        </g>
      </svg>

      <div className="overflow-x-auto rounded-lg border border-border">
        <table className="w-full text-left text-sm">
          <thead className="bg-subtle text-xs text-muted">
            <tr>
              <th className="px-3 py-2">規模</th>
              <th className="px-3 py-2">施策率</th>
              <th className="px-3 py-2">施策ありの平均</th>
              <th className="px-3 py-2">施策なしの平均</th>
              <th className="px-3 py-2">層内の差</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-border bg-surface">
            <tr>
              <td className="px-3 py-2">小規模（50%）</td>
              <td className="px-3 py-2">{pct(1 - t)}</td>
              <td className="px-3 py-2">{100 + d}</td>
              <td className="px-3 py-2">100</td>
              <td className="px-3 py-2">{d}</td>
            </tr>
            <tr>
              <td className="px-3 py-2">大規模（50%）</td>
              <td className="px-3 py-2">{pct(t)}</td>
              <td className="px-3 py-2">{200 + d}</td>
              <td className="px-3 py-2">200</td>
              <td className="px-3 py-2">{d}</td>
            </tr>
          </tbody>
        </table>
      </div>

      <StatPlot
        series={[
          { kind: 'bars', step: 1, values: [{ x: 1, y: raw }, { x: 2, y: d, color: COLORS.orange }] },
        ]}
        xd={[0.5, 2.5]}
        yd={[Math.min(-40, raw - 15, d - 15), Math.max(40, raw + 15, d + 15)]}
        hlines={[{ y: 0, color: COLORS.muted }]}
        xlabel="1：未調整差　2：規模で調整した差"
        ylabel="平均需要の差（MW）"
      />
    </LabFrame>
  );
}
