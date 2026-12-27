import { CodeBlock } from '@/components/CodeBlock';
import { ExternalLink } from '@/components/ExternalLink';
import { ReportLayout, type TocItem } from '@/features/reports/ReportLayout';

const TOC: TocItem[] = [
  { id: 'pm-compare', label: '首相演説比較', level: 2 },
  { id: 'dfm', label: '形態素解析からdfm変換', level: 3 },
  { id: 'topic', label: 'Topic (keyATM)', level: 3 },
  { id: 'koizumi-abe', label: '小泉元首相と安倍元首相比較', level: 3 },
  { id: 'abe-half', label: '前期/後期での移り変わり', level: 3 },
  { id: 'defense', label: 'ゼミ演習(防衛白書研究)', level: 2 },
  { id: 'es', label: '業界ES分析', level: 2 },
];

const CODE_PM_SETUP = `library(keyATM)
library(quanteda)
library(summarytools)
library(readtext)
library(dplyr)
library(RcppMeCab)
load("data/RData/topic.RData")`;

const CODE_MECAB = `# 安倍首相演説
shinzopos <- posParallel(shinzo,
                         format = "data.frame",
                         sys_dic = "/usr/lib/x86_64-linux-gnu/mecab/dic/mecab-ipadic-neologd")
shinzonoun <- subset(shinzopos, pos == "名詞")
class(shinzonoun) <- "spacyr_parsed"
shinzonoun <- as.tokens(shinzonoun)
names(shinzonoun) <- names(shinzo)
shinzodfm <- dfm(shinzonoun)
shinzodfm <- dfm_select(shinzodfm, min_nchar = 2)
shinzodfm <- dfm_remove(shinzodfm, '^[ぁ-ん]+$', valuetype = 'regex')

# 小泉首相演説
koizumipos <- posParallel(koizumi,
                          format = "data.frame",
                          sys_dic = "/usr/lib/x86_64-linux-gnu/mecab/dic/mecab-ipadic-neologd")
koizuminoun <- subset(koizumipos, pos == "名詞")
class(koizuminoun) <- "spacyr_parsed"
koizuminoun <- as.tokens(koizuminoun)
names(koizuminoun) <- names(koizumi)
koizumidfm <- dfm(koizuminoun)
koizumidfm <- dfm_select(koizumidfm, min_nchar = 2)
koizumidfm <- dfm_remove(koizumidfm, '^[ぁ-ん]+$', valuetype = 'regex')`;

const CODE_COMBINE = `prime<-rbind(koizumidfm,shinzodfm)
docvars(prime,"diff")<-c(rep(0,10),rep(1,14))
vars <- docvars(prime)
primeatm <- keyATM_read(texts = prime)`;

const CODE_KEYWORDS = `keywords <- list(日米_自衛隊=c("自衛","米国","防衛","同盟","自衛隊"),
                 育児= c("子供","子ども","女性","教育","育児"),
                 経済=c("経済","産業","成長","民間","企業"),
                 高齢化=c("高齢","福祉","保障","医療","介護"),
                 地方=c("地方","過疎","移転"),
                 国際=c("世界","国際","協力","平和","外交"),
                 財政=c("財政","黒字","健全"),
                 エネルギー=c("原発","環境","エネルギー"),
                 憲法=c("憲法","改正"),
                 賃金=c("賃金","賃上げ","所得","格差"))`;

const CODE_MODEL_PM = `outcome <- keyATM(docs          = primeatm,
              no_keyword_topics = 0,
              keywords          = keywords,
              model             = "covariates",
              model_settings    = list(covariates_data    = vars,
                                       covariates_formula = ~ diff),
              options           = list(seed = 250))

strata <- by_strata_DocTopic(outcome, by_var = "diff",
                                   labels = c("小泉首相", "安倍首相"))
fig <- plot(strata, var_name = "prime minister", show_topic = 1:11)
fig`;

const CODE_ABE_PROP = `keywords <- list(defense=c("自衛","米国","防衛","同盟","自衛隊"),
                 child= c("子供","子ども","女性","教育","育児"),
                 economy=c("経済","産業","成長","改革","企業"),
                 japan= c("国家","日本","我が国","国民"),
                 aiging=c("高齢","福祉","保障","医療","介護"),
                 rural=c("地方","地域","創生","過疎","環境"))

key_viz <- visualize_keywords(docs = shinzoatm, keywords = keywords)
key_viz`;

const CODE_ABE_HALF = `len<-c(0,0,0,0,0,0,0,1,1,1,1,1,1,1)
docvars(shinzodfm,"half")<-len
head(model.matrix(~ half, data = vars))

out <- keyATM(docs              = shinzoatm,
              no_keyword_topics = 5,
              keywords          = keywords,
              model             = "covariates",
              model_settings    = list(covariates_data    = vars,
                                       covariates_formula = ~ half),
              options           = list(seed = 250))

covariates_info(out)
used_covariates <- covariates_get(out)
head(used_covariates)

strata_topic <- by_strata_DocTopic(out, by_var = "half",
                                   labels = c("first", "second"))
fig_doctopic <- plot(strata_topic, var_name = "half", show_topic = c(1,2,3,4,5,6))
fig_doctopic`;

const CODE_DEFENSE = `library(RcppMeCab)
library(quanteda)
library(keyATM)
library(readtext)
library(tidyverse)
library(parallel)
library(DT)
options(mc.cores=parallel::detectCores())
load("repl.RData")

shori<-function(k){
  k<-posParallel(k,
                 format = "data.frame",
                 sys_dic = "/usr/lib/x86_64-linux-gnu/mecab/dic/mecab-ipadic-neologd")
  q<-dfmer(k)
  return(q)
}

dfmer<-function(x){
  x <- subset(x, pos == c("名詞"))
  class(x) <- "spacyr_parsed"
  x <- as.tokens(x)
  y <- dfm(x)
  y <- dfm_select(y, min_nchar = 2)
  y <- dfm_remove(y, '^[ぁ-ん]+$', valuetype = 'regex')
  return(y)
}`;

const TOP_WORDS_OUTPUT = `##      1_juku 2_kenkyu       3_arbeit     4_bukatu     5_circle Other_1
## 1      経験     考え           強み       チーム メンバー [✓]    解決
## 2      課題     結果           必要     練習 [✓]         行動    思い
## 3      意識 研究 [✓]           貢献         達成         継続    行っ
## 4      自分     目標           仕事 スタッフ [3]         活動    感じ
## 5      参加     行う           行い     部員 [✓]         実現  お客様
## 6      時間     大学           情報     取り組み         卒業    分析
## 7  生徒 [✓]     問題           関係         以上         自身    成果
## 8  授業 [✓]     改善 アルバイト [✓]         計画 サークル [✓]    全体
## 9      大会     最終           提案         所属         興味    貴社
## 10 勉強 [✓]     失敗           方法         努力         受験    意見`;

export function TopicModelPage() {
  return (
    <ReportLayout
      currentHref="topicmodel.html"
      kicker="データ分析 / 自然言語処理"
      title="テキスト分析"
      lead="首相所信表明・施政方針演説、防衛白書、業界ESを対象とした keyATM トピックモデルによる分析記録。"
      toc={TOC}
    >
      <section id="pm-compare" className="scroll-mt-20 space-y-5">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">
          首相所信表明/施政方針演説比較
        </h2>
        <CodeBlock title="パッケージ・データの読み込み" code={CODE_PM_SETUP} defaultOpen />

        <div id="dfm" className="scroll-mt-20 space-y-3">
          <h3 className="text-xl font-bold text-ink">形態素解析からdfm形式へ変換</h3>
          <ul className="list-disc space-y-1.5 pl-5 text-sm">
            <li>Windowsでは文字化けするのでUbuntu22.04上で操作</li>
            <li>
              形態素解析には{' '}
              <ExternalLink href="https://github.com/junhewk/RcppMeCab" className="font-semibold text-blue underline">
                RcppMeCab ↗
              </ExternalLink>{' '}
              を使用した。
            </li>
            <li>
              システム辞書(sys_dic)に未知語に多数対応している{' '}
              <ExternalLink href="https://github.com/neologd/mecab-ipadic-neologd" className="font-semibold text-blue underline">
                mecab-ipadic-NEologd ↗
              </ExternalLink>{' '}
              を使った。
            </li>
            <li>
              <ExternalLink href="https://quanteda.io/index.html" className="font-semibold text-blue underline">
                quanteda ↗
              </ExternalLink>{' '}
              でdfm形式へ変換
            </li>
            <li>計24回の演説を分析</li>
          </ul>
          <CodeBlock title="形態素解析と dfm 変換" code={CODE_MECAB} defaultOpen />
          <CodeBlock title="結合させて共変量追加" code={CODE_COMBINE} />
        </div>

        <div id="topic" className="scroll-mt-20 space-y-3">
          <h3 className="text-xl font-bold text-ink">Topic</h3>
          <ul className="list-disc space-y-1.5 pl-5 text-sm">
            <li>&#123;keyATM&#125; にて Keywords Assisted Topic model を動かす</li>
            <li>キーワードをリスト型で指定し、考慮できる新型のLDAモデル</li>
            <li>社会科学分野での応用が期待される</li>
          </ul>
          <CodeBlock title="キーワード設定" code={CODE_KEYWORDS} defaultOpen />
        </div>

        <div id="koizumi-abe" className="scroll-mt-20 space-y-4">
          <h3 className="text-xl font-bold text-ink">小泉元首相と安倍元首相比較</h3>
          <CodeBlock title="共変量付き keyATM 推定" code={CODE_MODEL_PM} />
          <ul className="list-disc space-y-1.5 pl-5 text-sm">
            <li>小泉首相が特に多く言及するトピックは経済、地方、国際、財政である。やはり聖域なき構造改革、三位一体改革等の経済、行政改革による財政健全化を行っていたことから整合的である。</li>
            <li>一方安倍首相が比較して多く言及しているのは育児、高齢化、憲法と賃金である。小泉首相があまり育児政策や高齢化政策に重きを置かなかったことが要因と思われる。また、憲法と賃金問題を特に争点にしていたことは記憶に新しい。</li>
          </ul>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/topicnew.png" alt="小泉首相と安倍首相のトピック比較" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>

        <div className="space-y-4">
          <h3 className="text-xl font-bold text-ink">安倍晋三元首相演説</h3>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/graph.png" alt="安倍晋三元首相演説のグラフ" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>

        <div className="space-y-4">
          <h3 className="text-xl font-bold text-ink">トピック比率</h3>
          <CodeBlock title="キーワード可視化" code={CODE_ABE_PROP} />
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/shinzo%20prop-01.png" alt="安倍元首相演説のトピック比率" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>

        <div id="abe-half" className="scroll-mt-20 space-y-4">
          <h3 className="text-xl font-bold text-ink">前期/後期でのトピックの移り変わり</h3>
          <CodeBlock title="前期/後期共変量モデル" code={CODE_ABE_HALF} />
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/change.png" alt="前期と後期のトピック推移" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>
      </section>

      <section id="defense" className="scroll-mt-20 space-y-5">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">ゼミ演習(防衛白書研究)</h2>
        <CodeBlock title="並列形態素解析と dfm 変換" code={CODE_DEFENSE} defaultOpen />

        <div className="space-y-3">
          <h3 className="text-xl font-bold text-ink">防衛白書ネットワーク</h3>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/network.png" alt="防衛白書ネットワーク図" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>

        <div className="space-y-3">
          <h3 className="text-xl font-bold text-ink">トピック比率</h3>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/topicprop.png" alt="防衛白書トピック比率" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>

        <div className="space-y-3">
          <h3 className="text-xl font-bold text-ink">パラメター</h3>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/meantheta.png" alt="防衛白書トピックモデルパラメター" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>
      </section>

      <section id="es" className="scroll-mt-20 space-y-5">
        <h2 className="border-b border-border-strong pb-2 text-2xl font-bold text-ink">業界ES分析</h2>
        <div className="grid gap-4 md:grid-cols-2">
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <figcaption className="mb-2 text-center text-sm font-bold text-ink">名詞共起ネットワーク</figcaption>
            <img src="images/Rplot02.png" alt="名詞共起ネットワーク" loading="lazy" className="mx-auto w-full rounded" />
          </figure>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <figcaption className="mb-2 text-center text-sm font-bold text-ink">動詞・副詞・形容詞</figcaption>
            <img src="images/freq.png" alt="動詞・副詞・形容詞の頻度" loading="lazy" className="mx-auto w-full rounded" />
          </figure>
        </div>

        <div className="space-y-3">
          <h3 className="text-xl font-bold text-ink">Topic proportion</h3>
          <figure className="rounded-xl border border-border bg-surface p-3 shadow-sm">
            <img src="images/prop2.png" alt="業界ESのトピック比率" loading="lazy" className="mx-auto max-w-full rounded" />
          </figure>
        </div>

        <div className="space-y-3">
          <h3 className="text-xl font-bold text-ink">Keyword assisted topic</h3>
          <pre className="overflow-x-auto rounded-lg border border-border bg-subtle p-4 font-mono text-xs leading-relaxed text-ink">
            {TOP_WORDS_OUTPUT}
          </pre>
        </div>
      </section>
    </ReportLayout>
  );
}
