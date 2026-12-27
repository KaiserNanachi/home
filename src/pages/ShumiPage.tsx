import { useEffect, useState } from 'react';
import { CodeBlock } from '@/components/CodeBlock';
import { ExternalLink } from '@/components/ExternalLink';
import { DataTable } from '@/features/reports/DataTable';
import {
  InteractiveMap,
  type MapLegend,
  type MapPolygonFeature,
} from '@/features/reports/InteractiveMap';
import { MathFormula } from '@/features/reports/MathFormula';
import { ReportLayout, type TocItem } from '@/features/reports/ReportLayout';
import { resolveRelativeUrl } from '@/lib/security';

interface KurilMapData {
  bounds: [[number, number], [number, number]];
  layerName: string;
  features: MapPolygonFeature[];
  legends: MapLegend[];
}

interface EastTableData {
  columns: string[];
  rows: Array<Array<string | number>>;
}

const TOC: TocItem[] = [
  { id: 'ntl', label: '衛星夜間光データとは', level: 2 },
  { id: 'ntl-japan', label: '日本の夜間光', level: 3 },
  { id: 'what-is-ntl', label: 'What is NTL', level: 3 },
  { id: 'sdid', label: 'Synthetic DID法とは', level: 2 },
  { id: 'sdid-idea', label: '発想', level: 3 },
  { id: 'sdid-desc', label: '説明', level: 3 },
  { id: 'sdid-merit', label: 'うれしさ', level: 3 },
  { id: 'kuril', label: 'クリル開発計画 効果検証', level: 2 },
  { id: 'kuril-desc', label: 'Descriptive statistics', level: 3 },
  { id: 'kuril-analysis', label: 'NTL analysis', level: 3 },
  { id: 'kuril-result', label: '結果', level: 3 },
  { id: 'tibet', label: '中国青海-西蔵鉄道（工事中）', level: 2 },
];

const CODE_SETUP = `library(tidyverse)
library(sf)
library(terra)
library(openxlsx)
library(mapview)
library(RColorBrewer)
library(osrm)
library(movecost)
library(fs)
library(stringr)
library(DT)
library(synthdid)
library(summarytools)
mapview::mapviewOptions(fgb=FALSE)
load("data/china.RData")
load("data/sakhalin2.RData")
load("data/sakhalin3.RData")`;

const CODE_RASTER = `ntl1992<-terra::rast(x="data/9828827/Harmonized_DN_NTL_2013_calDMSP.tif")
z<-terra::rast(x="data/9828827/DN_NTL_2013_simVIIRS.tif")
ntl2018<-terra::rast(x="data/9828827/Harmonized_DN_NTL_2014_simVIIRS.tif")
ntl1992 <- ntl1992 %>%
  terra::crop(y=ext(c(123.1,146.9,24.0,45.7)))

ntl2018 <- z %>%
  terra::crop(y=ext(c(123.1,146.9,24.0,45.7)))`;

const CODE_PREPROCESS = `ntl<-function(x){
  i<-terra::extract(
    x=x,
    y,
    fun="sum",
    na.rm=T
  )
  i<-select(i,!ID)
  return(i)
}

RUS<-sf::read_sf(dsn="data/RUS_adm/RUS_adm3.shp")
y<-terra::vect(sf::read_sf(dsn="data/RUS_adm/RUS_adm3.shp"))

russia <- lapply(filecon, ntl) # ほんとに時間かかります
rus1<-bind_cols(russia)
rus1<-rus1 |>
  as.tibble() |>
  rename_with(\\(x) str_replace(x, "Harmonized_DN_NTL_", " "))

rusdata<-bind_cols(RUS,rus1) |>
  as.data.frame() |>
  select(!c("ID_0","ISO","NAME_0","TYPE_3","ENGTYPE_3","VARNAME_3","geometry","NAME_3","NL_NAME_3"))

rusdf<-rusdata |>
  pivot_longer(cols = c(\` 1992_calDMSP\`: \` 2018_simVIIRS\`),
               names_to = "year",
               values_to = "ntl") |>
  mutate(lntl=log(ntl+1))

rusarea<-expanse(y, unit="m", transform=TRUE)/1000000
rusarea<-rusarea |> as.tibble() |> mutate(ID=1:length(rusarea))

rusdf2<-left_join(rusdf,rusarea,by=c("ID_3"="ID"),copy=T) %>%
  mutate(perarea=ntl/value,
         lperarea=log(perarea+1))

rusdf2$year<-as.double(str_sub(rusdf2$year,2,5))
east<-rusdf2 %>%
  filter(ID_1 %in% c(3,9,83,82,24,56,28,60,40,61,12))`;

const CODE_ESTIMATE = `east<-east %>%
  filter(year<=2015) %>%
  mutate(treatment=if_else(ID_3==1820,if_else(year>=2007,1,0),0)) %>%
  as.data.frame()

setup = panel.matrices(east,time="year",treatment= "treatment",
                       outcome ="lperarea",unit="ID_3")

tau.hat = synthdid_estimate(setup$Y, setup$N0, setup$T0)
top.controls = synthdid_controls(tau.hat)[1:10, , drop=FALSE]
se = sqrt(vcov(tau.hat, method='placebo'))`;

const SUMMARY_OUTPUT = `##       ntl                lntl            value             perarea
##  Min.   :       0   Min.   : 0.000   Min.   :     0.2   Min.   :  0.00000
##  1st Qu.:    1011   1st Qu.: 6.919   1st Qu.:  3033.7   1st Qu.:  0.07882
##  Median :    3680   Median : 8.211   Median :  9825.0   Median :  0.45290
##  Mean   :   29452   Mean   : 7.636   Mean   : 29476.7   Mean   :  7.05588
##  3rd Qu.:    8456   3rd Qu.: 9.043   3rd Qu.: 34714.7   3rd Qu.:  2.11444
##  Max.   :11078183   Max.   :16.220   Max.   :320110.2   Max.   :295.14318
##     lperarea
##  Min.   :0.00000
##  1st Qu.:0.07587
##  Median :0.37356
##  Mean   :0.88117
##  3rd Qu.:1.13605
##  Max.   :5.69084`;

export function ShumiPage() {
  const [kurilMap, setKurilMap] = useState<KurilMapData | null>(null);
  const [kurilError, setKurilError] = useState('');
  const [eastTable, setEastTable] = useState<EastTableData | null>(null);
  const [tableError, setTableError] = useState('');

  useEffect(() => {
    let active = true;
    fetch(resolveRelativeUrl('./data/reports/shumi-kuril-map.json'))
      .then(res => {
        if (!res.ok) throw new Error('HTTP ' + res.status);
        return res.json() as Promise<KurilMapData>;
      })
      .then(data => { if (active) setKurilMap(data); })
      .catch(() => { if (active) setKurilError('クリル諸島マップのデータを読み込めませんでした。'); });

    fetch(resolveRelativeUrl('./data/reports/shumi-east-table.json'))
      .then(res => {
        if (!res.ok) throw new Error('HTTP ' + res.status);
        return res.json() as Promise<EastTableData>;
      })
      .then(data => { if (active) setEastTable(data); })
      .catch(() => { if (active) setTableError('極東連邦管区データを読み込めませんでした。'); });

    return () => { active = false; };
  }, []);

  return (
    <ReportLayout
      currentHref="shumi.html"
      kicker="データ分析 / 衛星データと因果推論"
      title="夜間光データ(NTL)及びSynth-DID法を用いた実証分析"
      toc={TOC}
    >
      <div className="space-y-2 text-sm">
        <p>
          <ExternalLink href="https://synth-inference.github.io/synthdid/" className="font-semibold text-blue underline underline-offset-2">
            Synthetic Difference in Differences Estimation ↗
          </ExternalLink>
        </p>
        <p>
          <ExternalLink href="https://www.nature.com/articles/s41597-020-0510-y" className="font-semibold text-blue underline underline-offset-2">
            A harmonized global nighttime light dataset 1992–2018 ↗
          </ExternalLink>
        </p>
      </div>

      <CodeBlock title="パッケージ・データの読み込み" code={CODE_SETUP} />

      <section id="ntl" className="scroll-mt-20 space-y-4">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">衛星夜間光データとは</h2>
        <figure className="overflow-hidden rounded-xl border border-border bg-surface p-3 shadow-sm">
          <img
            src="images/earth_lights_lrg_Fotor.jpg"
            alt="地球の夜間光衛星画像"
            loading="lazy"
            className="mx-auto max-w-full rounded-lg"
          />
        </figure>
        <CodeBlock title="夜間光ラスタの読み込みと切り出し" code={CODE_RASTER} />

        <div id="ntl-japan" className="scroll-mt-20 space-y-3">
          <h3 className="text-xl font-bold text-ink">日本の夜間光</h3>
          <div className="grid gap-4 md:grid-cols-2">
            <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
              <figcaption className="mb-2 text-center text-sm font-bold text-ink">1992年</figcaption>
              <img
                src="shumi_files/figure-html/unnamed-chunk-3-1.png"
                alt="1992年の日本の夜間光"
                loading="lazy"
                className="mx-auto w-full rounded"
              />
            </figure>
            <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
              <figcaption className="mb-2 text-center text-sm font-bold text-ink">2018年</figcaption>
              <img
                src="shumi_files/figure-html/unnamed-chunk-4-1.png"
                alt="2018年の日本の夜間光"
                loading="lazy"
                className="mx-auto w-full rounded"
              />
            </figure>
          </div>
        </div>

        <div id="what-is-ntl" className="scroll-mt-20 space-y-3">
          <h3 className="text-xl font-bold text-ink">What is NTL (night-time lights)</h3>
          <ul className="list-disc space-y-2 pl-5 text-sm leading-relaxed">
            <li>夜間光は近年民生・産業部門での複合的な経済指標の代理変数として社会科学領域での応用が広まっています。</li>
            <li>NTL(夜間光)データについては、中小発展途上国のさらに細かい行政区において経済活動の代理変数として使っても良いのかという議論が活発に行われています。</li>
            <li>
              <ExternalLink
                href="https://www.sciencedirect.com/science/article/pii/S235293852100183X"
                className="font-semibold text-blue underline underline-offset-2"
              >
                Are night-time lights a good proxy of economic activity in rural areas in middle and low-income countries? Examining the empirical evidence from Colombia ↗
              </ExternalLink>
              論文は、コロンビアを例に夜間光と詳細な経済指数の比較分析を行いました。
            </li>
            <li>結果、都市部の方が経済を予測する精度は高いですが、農村部でも十分な正の相関が確認され、夜間光が非常に有用なデータであることを示しました。</li>
            <li>特に、経済状況を示すデータにアクセスできないような地域（今回示す北方領土やチベット地域）を時系列で分析する際に有用であると考えることができます。</li>
            <li>今回用いるのは、1992-2018年までのNTLであり、Harmonized VIIRS &amp; DMSPという二種類の計測方法を重みづけしてつなぎ合わせたものを利用していきます。</li>
          </ul>
        </div>
      </section>

      <section id="sdid" className="scroll-mt-20 space-y-5">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">Synthetic DID法とは</h2>

        <div id="sdid-idea" className="scroll-mt-20 space-y-3">
          <h3 className="text-xl font-bold text-ink">発想</h3>
          <p>
            因果推論アプローチの一つである Potential outcome framework において重要なのは、観察しえない反実仮想{' '}
            <MathFormula tex="Y_{it, D=0}" /> をいかにして導き出すかという問題です。
          </p>
          <p>
            反実仮想というのは例えば、統一した東ドイツ（に当たる地域の）経済 <MathFormula tex="Y_{it, D=1}" /> に対する統一しなかった場合の東ドイツ経済{' '}
            <MathFormula tex="Y_{it, D=0}" /> や拓銀が倒産した後の北海道経済（観察可能）に対する拓銀が生存した場合の北海道経済（観察不可能）などです。
          </p>
          <p className="rounded-lg border border-accent/30 bg-accent-soft/60 px-4 py-3 font-bold text-ink">
            拓銀が倒産しなかった世界線の北海道を、他のいろんな県を組み合わせて作ろう！
          </p>
        </div>

        <div id="sdid-desc" className="scroll-mt-20 space-y-3">
          <h3 className="text-xl font-bold text-ink">説明</h3>
          <p><strong>SDID法は差分の差分法(DID法)と合成コントロール法(SC)を組み合わせた手法です。</strong></p>
          <p>DID推定量は以下の通りです。</p>
          <MathFormula
            display
            tex="(\hat{\tau}^{\text{DID}}, \hat{\mu}, \hat{\alpha}, \hat{\beta}) = \arg\min_{\mu,\alpha,\beta,\tau} \sum_{i=1}^N \sum_{t=1}^T (Y_{it} - \mu - \alpha_i - \beta_t - D_{it}\tau)^2"
          />
          <p>
            各ユニット・時間における結果変数 <MathFormula tex="Y_{it}" /> は定数 <MathFormula tex="\mu" />、時間効果{' '}
            <MathFormula tex="\beta_t" />、個人効果 <MathFormula tex="\alpha_i" /> の線形結合で表されます。今回求めたい因果効果をとらえるのは処置変数{' '}
            <MathFormula tex="D_{it}" /> の係数 <MathFormula tex="\hat{\tau}^{\text{DID}}" /> です。
          </p>
          <p>
            一方、合成コントロール法は <em>Synthetic Control Methods for Comparative Case Studies</em> (Abadie et al. 2010) で提案されました。処置を受ける前まで処置群を統制群の重み付け（加重平均）で近似できるような重み{' '}
            <MathFormula tex="\hat{\omega}" /> を求めて、その加重平均で処置後の処置群を予測し、その差分を処置効果とします。
          </p>
          <MathFormula
            display
            tex="\hat{\tau}_{it}^{\text{synth}} = Y_{Nt} - \sum_{i=1}^{N-1} \omega_i Y_{it}"
          />
          <MathFormula
            display
            tex="\hat{\omega}_i = \arg\min_{\omega} \frac{1}{T-1} \sum_{t=1}^{T-1}\left(\sum_{i=1}^{N-1}\omega_i Y_{it} - Y_{Nt}\right)^2 + \frac{1}{2}\zeta\|\omega\|_2"
          />
          <p>
            どちらも処置群と統制群のバイアスと処置前と処置後のバイアスを統制して差分を取りたい訳です。そのなかで、時間に対する重み{' '}
            <MathFormula tex="\lambda_t" /> を合わせてDID推定量の中に組み込んでしまったのが SynthDID 推定量です。
          </p>
          <MathFormula
            display
            tex="(\hat{\tau}^{\text{SDID}}, \hat{\mu}, \hat{\alpha}, \hat{\beta}) = \arg\min_{\mu,\alpha,\beta,\tau} \sum_{i=1}^N \sum_{t=1}^T (Y_{it} - \mu - \alpha_i - \beta_t - D_{it}\tau)^2 \hat{\omega}_i^{\text{SDID}} \hat{\lambda}_t^{\text{SDID}}"
          />
          <MathFormula
            display
            tex="(\hat{\lambda}_0, \hat{\lambda}^{\text{sdid}}) = \arg\min \sum_{i=1}^{N-1}\left(\lambda_0 + \sum_{t=1}^{T-1}\lambda_t Y_{it} - \frac{1}{T_{\text{post}}}\sum_{t=T}^{T_{\text{post}}} Y_{it}\right)^2"
          />
        </div>

        <div id="sdid-merit" className="scroll-mt-20 space-y-2">
          <h3 className="text-xl font-bold text-ink">うれしさ</h3>
          <ul className="list-disc space-y-1 pl-5 text-sm">
            <li>簡単に扱える</li>
            <li>説明・解釈がしやすい</li>
            <li>少ない処置群＆大量の対照群</li>
            <li>夜間光データと相性がいい（観測誤差が均一に起こるため、特定ユニットに対する因果効果の推定量に影響しない）</li>
          </ul>
        </div>
      </section>

      <section id="kuril" className="scroll-mt-20 space-y-5">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">
          ロシア「クリル(北方領土)開発計画」効果検証
        </h2>
        <blockquote className="rounded-r-lg border-l-4 border-accent bg-surface px-5 py-4 text-sm leading-relaxed text-ink shadow-sm">
          <p>
            ーそれだけ、ロシア政府は東部前線基地の開発計画に投資しているのだ。このプログラムには180億ルーブルの資金が投入され、前任者とは異なり、全額が融資されます。新しいインフラの構築と既存のインフラの近代化に重点が置かれます。
          </p>
          <p className="mt-2">
            交通機関- 岸壁、空港、道路 / エネルギー - 送電網と新しい発電能力 / 社会的なもの - 病院や幼稚園の建設、新しい住宅の建設など…
          </p>
          <footer className="mt-2 text-xs text-muted">— 連邦政府目標プログラム「クリル諸島の社会的・経済的開発」より</footer>
        </blockquote>

        {kurilMap ? (
          <InteractiveMap
            title={kurilMap.layerName}
            bounds={kurilMap.bounds}
            polygonLayers={[{ name: kurilMap.layerName, features: kurilMap.features }]}
            legends={kurilMap.legends}
            height={440}
          />
        ) : (
          <div className="rounded-xl border border-border bg-surface p-6 text-center text-sm text-muted">
            {kurilError || '地図データを読み込んでいます…'}
          </div>
        )}

        <p>
          クリル諸島(北方領土)は1996年にロシアによる開発計画が策定されましたが、国内経済等の混乱もあり立ち消えになっていましたが、2007年から本格的な資本投下が行われ、主に民生部門での発展が計画されました。
          しかし当該地域は特殊な状況に置かれており、どの程度発展したのか分析できるようなデータにアクセスすることは出来ません。しかし夜の光を隠すことは出来ないでしょう。
        </p>

        <div id="kuril-desc" className="scroll-mt-20 space-y-4">
          <h3 className="text-xl font-bold text-ink">Descriptive statistics</h3>
          <CodeBlock title="データ前処理（ラスタ集計・面積正規化）" code={CODE_PREPROCESS} />
          <p className="text-sm text-muted">極東連邦管区（北方領土も含む）の夜間光(対数)/面積データ</p>

          {eastTable ? (
            <DataTable
              columns={eastTable.columns}
              rows={eastTable.rows}
              caption="極東連邦管区 夜間光データ"
            />
          ) : (
            <div className="rounded-xl border border-border bg-surface p-6 text-center text-sm text-muted">
              {tableError || '表データを読み込んでいます…'}
            </div>
          )}

          <pre className="overflow-x-auto rounded-lg border border-border bg-subtle p-4 font-mono text-xs leading-relaxed text-ink">
            {SUMMARY_OUTPUT}
          </pre>

          <p className="text-sm font-semibold text-ink">クリル諸島(北方領土)の夜間光の伸び(対数）</p>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img
              src="shumi_files/figure-html/unnamed-chunk-8-1.png"
              alt="クリル諸島の夜間光の伸び"
              loading="lazy"
              className="mx-auto max-w-full rounded"
            />
          </figure>
        </div>

        <div id="kuril-analysis" className="scroll-mt-20 space-y-4">
          <h3 className="text-xl font-bold text-ink">NTL analysis</h3>
          <CodeBlock title="SynthDID 推定コード" code={CODE_ESTIMATE} />
          <pre className="overflow-x-auto rounded-lg border border-border bg-subtle p-4 font-mono text-xs text-ink">
{`## [1] "point estimate: -0.01"
## [1] "95% CI (-0.46, 0.45)"`}
          </pre>

          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img
              src="shumi_files/figure-html/unnamed-chunk-11-1.png"
              alt="SynthDID 推定結果プロット"
              loading="lazy"
              className="mx-auto max-w-full rounded"
            />
            <figcaption className="mt-2 text-center text-xs text-muted">
              青の折れ線はクリル諸島（北方領土）のデータ、赤のグラフは統制群の加重平均によって近似された反実仮想
            </figcaption>
          </figure>

          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img
              src="shumi_files/figure-html/unnamed-chunk-12-1.png"
              alt="ユニット重みプロット"
              loading="lazy"
              className="mx-auto max-w-full rounded"
            />
            <figcaption className="mt-2 text-center text-xs text-muted">
              重み <MathFormula tex="\hat{\omega}" /> の大きさプロット
            </figcaption>
          </figure>
        </div>

        <div id="kuril-result" className="scroll-mt-20 space-y-3 rounded-xl border border-border bg-surface p-5 shadow-sm">
          <h3 className="text-xl font-bold text-ink">結果</h3>
          <p>
            北方領土の夜間光は仮に社会経済発展プログラムを実行しなかった場合に比べ、平均的に -0.01 (log y) つまり 1% 減少し、
            <strong>効果がある政策とは言えない</strong>という結果になった。
          </p>
          <p>
            しかし<strong>他のロシア極東地域も同様に著しく発展している</strong>と理解することも可能であり、連邦政府がサハリン2を含む極東開発に非常に力を入れているのが確認出来る。
          </p>
          <p>
            今後、中国のゼロコロナ政策撤廃によりエネルギー需要がさらにひっ迫することが予見されており、西側諸国に制裁を受けているロシアは極東のエネルギー開発に活路を見出す可能性がある。
          </p>
        </div>
      </section>

      <section id="tibet" className="scroll-mt-20 space-y-3">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">
          中国青海-西蔵鉄道開通による経済効果分析
        </h2>
        <p className="rounded-lg border border-border bg-subtle/70 px-4 py-3 text-sm text-muted">工事中です。</p>
        <div className="pt-2 text-sm">
          <p className="font-bold text-ink">データ・参考文献</p>
          <ol className="mt-2 list-decimal space-y-1 pl-5 text-xs">
            <li>
              Synthetic Difference In Differences (Arkhangelsky et. al., 2019) を読んだ —{' '}
              <ExternalLink href="https://dropout009.hatenablog.com/entry/2019/05/06/185620" className="text-blue underline">
                https://dropout009.hatenablog.com/entry/2019/05/06/185620
              </ExternalLink>
            </li>
            <li>
              その無茶振り，（Rで）GISが解決します —{' '}
              <ExternalLink href="https://rpubs.com/k_takano/r_de_gis" className="text-blue underline">
                https://rpubs.com/k_takano/r_de_gis
              </ExternalLink>
            </li>
          </ol>
        </div>
      </section>
    </ReportLayout>
  );
}
