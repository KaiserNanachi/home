import{j as e,c as l,r}from"./SiteLayout-BTjdVSjf.js";import{C as s}from"./CodeBlock-951mEhMw.js";import{E as a}from"./ExternalLink-CRwJM4bt.js";import{R as o}from"./ReportLayout-ElNZ1eKN.js";const i=[{id:"pm-compare",label:"首相演説比較",level:2},{id:"dfm",label:"形態素解析からdfm変換",level:3},{id:"topic",label:"Topic (keyATM)",level:3},{id:"koizumi-abe",label:"小泉元首相と安倍元首相比較",level:3},{id:"abe-half",label:"前期/後期での移り変わり",level:3},{id:"defense",label:"ゼミ演習(防衛白書研究)",level:2},{id:"es",label:"業界ES分析",level:2}],d=`library(keyATM)
library(quanteda)
library(summarytools)
library(readtext)
library(dplyr)
library(RcppMeCab)
load("data/RData/topic.RData")`,t=`# 安倍首相演説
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
koizumidfm <- dfm_remove(koizumidfm, '^[ぁ-ん]+$', valuetype = 'regex')`,c=`prime<-rbind(koizumidfm,shinzodfm)
docvars(prime,"diff")<-c(rep(0,10),rep(1,14))
vars <- docvars(prime)
primeatm <- keyATM_read(texts = prime)`,n=`keywords <- list(日米_自衛隊=c("自衛","米国","防衛","同盟","自衛隊"),
                 育児= c("子供","子ども","女性","教育","育児"),
                 経済=c("経済","産業","成長","民間","企業"),
                 高齢化=c("高齢","福祉","保障","医療","介護"),
                 地方=c("地方","過疎","移転"),
                 国際=c("世界","国際","協力","平和","外交"),
                 財政=c("財政","黒字","健全"),
                 エネルギー=c("原発","環境","エネルギー"),
                 憲法=c("憲法","改正"),
                 賃金=c("賃金","賃上げ","所得","格差"))`,m=`outcome <- keyATM(docs          = primeatm,
              no_keyword_topics = 0,
              keywords          = keywords,
              model             = "covariates",
              model_settings    = list(covariates_data    = vars,
                                       covariates_formula = ~ diff),
              options           = list(seed = 250))

strata <- by_strata_DocTopic(outcome, by_var = "diff",
                                   labels = c("小泉首相", "安倍首相"))
fig <- plot(strata, var_name = "prime minister", show_topic = 1:11)
fig`,x=`keywords <- list(defense=c("自衛","米国","防衛","同盟","自衛隊"),
                 child= c("子供","子ども","女性","教育","育児"),
                 economy=c("経済","産業","成長","改革","企業"),
                 japan= c("国家","日本","我が国","国民"),
                 aiging=c("高齢","福祉","保障","医療","介護"),
                 rural=c("地方","地域","創生","過疎","環境"))

key_viz <- visualize_keywords(docs = shinzoatm, keywords = keywords)
key_viz`,u=`len<-c(0,0,0,0,0,0,0,1,1,1,1,1,1,1)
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
fig_doctopic`,p=`library(RcppMeCab)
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
}`,b=`##      1_juku 2_kenkyu       3_arbeit     4_bukatu     5_circle Other_1
## 1      経験     考え           強み       チーム メンバー [✓]    解決
## 2      課題     結果           必要     練習 [✓]         行動    思い
## 3      意識 研究 [✓]           貢献         達成         継続    行っ
## 4      自分     目標           仕事 スタッフ [3]         活動    感じ
## 5      参加     行う           行い     部員 [✓]         実現  お客様
## 6      時間     大学           情報     取り組み         卒業    分析
## 7  生徒 [✓]     問題           関係         以上         自身    成果
## 8  授業 [✓]     改善 アルバイト [✓]         計画 サークル [✓]    全体
## 9      大会     最終           提案         所属         興味    貴社
## 10 勉強 [✓]     失敗           方法         努力         受験    意見`;function h(){return e.jsxs(o,{currentHref:"topicmodel.html",kicker:"データ分析 / 自然言語処理",title:"テキスト分析",lead:"首相所信表明・施政方針演説、防衛白書、業界ESを対象とした keyATM トピックモデルによる分析記録。",toc:i,children:[e.jsxs("section",{id:"pm-compare",className:"scroll-mt-20 space-y-5",children:[e.jsx("h2",{className:"border-b border-border-strong pb-2 text-2xl font-bold text-ink",children:"首相所信表明/施政方針演説比較"}),e.jsx(s,{title:"パッケージ・データの読み込み",code:d,defaultOpen:!0}),e.jsxs("div",{id:"dfm",className:"scroll-mt-20 space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"形態素解析からdfm形式へ変換"}),e.jsxs("ul",{className:"list-disc space-y-1.5 pl-5 text-sm",children:[e.jsx("li",{children:"Windowsでは文字化けするのでUbuntu22.04上で操作"}),e.jsxs("li",{children:["形態素解析には"," ",e.jsx(a,{href:"https://github.com/junhewk/RcppMeCab",className:"font-semibold text-blue underline",children:"RcppMeCab ↗"})," ","を使用した。"]}),e.jsxs("li",{children:["システム辞書(sys_dic)に未知語に多数対応している"," ",e.jsx(a,{href:"https://github.com/neologd/mecab-ipadic-neologd",className:"font-semibold text-blue underline",children:"mecab-ipadic-NEologd ↗"})," ","を使った。"]}),e.jsxs("li",{children:[e.jsx(a,{href:"https://quanteda.io/index.html",className:"font-semibold text-blue underline",children:"quanteda ↗"})," ","でdfm形式へ変換"]}),e.jsx("li",{children:"計24回の演説を分析"})]}),e.jsx(s,{title:"形態素解析と dfm 変換",code:t,defaultOpen:!0}),e.jsx(s,{title:"結合させて共変量追加",code:c})]}),e.jsxs("div",{id:"topic",className:"scroll-mt-20 space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"Topic"}),e.jsxs("ul",{className:"list-disc space-y-1.5 pl-5 text-sm",children:[e.jsx("li",{children:"{keyATM} にて Keywords Assisted Topic model を動かす"}),e.jsx("li",{children:"キーワードをリスト型で指定し、考慮できる新型のLDAモデル"}),e.jsx("li",{children:"社会科学分野での応用が期待される"})]}),e.jsx(s,{title:"キーワード設定",code:n,defaultOpen:!0})]}),e.jsxs("div",{id:"koizumi-abe",className:"scroll-mt-20 space-y-4",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"小泉元首相と安倍元首相比較"}),e.jsx(s,{title:"共変量付き keyATM 推定",code:m}),e.jsxs("ul",{className:"list-disc space-y-1.5 pl-5 text-sm",children:[e.jsx("li",{children:"小泉首相が特に多く言及するトピックは経済、地方、国際、財政である。やはり聖域なき構造改革、三位一体改革等の経済、行政改革による財政健全化を行っていたことから整合的である。"}),e.jsx("li",{children:"一方安倍首相が比較して多く言及しているのは育児、高齢化、憲法と賃金である。小泉首相があまり育児政策や高齢化政策に重きを置かなかったことが要因と思われる。また、憲法と賃金問題を特に争点にしていたことは記憶に新しい。"})]}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/topicnew.png",alt:"小泉首相と安倍首相のトピック比較",loading:"lazy",className:"mx-auto max-w-full rounded"})})]}),e.jsxs("div",{className:"space-y-4",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"安倍晋三元首相演説"}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/graph.png",alt:"安倍晋三元首相演説のグラフ",loading:"lazy",className:"mx-auto max-w-full rounded"})})]}),e.jsxs("div",{className:"space-y-4",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"トピック比率"}),e.jsx(s,{title:"キーワード可視化",code:x}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/shinzo%20prop-01.png",alt:"安倍元首相演説のトピック比率",loading:"lazy",className:"mx-auto max-w-full rounded"})})]}),e.jsxs("div",{id:"abe-half",className:"scroll-mt-20 space-y-4",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"前期/後期でのトピックの移り変わり"}),e.jsx(s,{title:"前期/後期共変量モデル",code:u}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/change.png",alt:"前期と後期のトピック推移",loading:"lazy",className:"mx-auto max-w-full rounded"})})]})]}),e.jsxs("section",{id:"defense",className:"scroll-mt-20 space-y-5",children:[e.jsx("h2",{className:"border-b border-border-strong pb-2 text-2xl font-bold text-ink",children:"ゼミ演習(防衛白書研究)"}),e.jsx(s,{title:"並列形態素解析と dfm 変換",code:p,defaultOpen:!0}),e.jsxs("div",{className:"space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"防衛白書ネットワーク"}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/network.png",alt:"防衛白書ネットワーク図",loading:"lazy",className:"mx-auto max-w-full rounded"})})]}),e.jsxs("div",{className:"space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"トピック比率"}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/topicprop.png",alt:"防衛白書トピック比率",loading:"lazy",className:"mx-auto max-w-full rounded"})})]}),e.jsxs("div",{className:"space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"パラメター"}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/meantheta.png",alt:"防衛白書トピックモデルパラメター",loading:"lazy",className:"mx-auto max-w-full rounded"})})]})]}),e.jsxs("section",{id:"es",className:"scroll-mt-20 space-y-5",children:[e.jsx("h2",{className:"border-b border-border-strong pb-2 text-2xl font-bold text-ink",children:"業界ES分析"}),e.jsxs("div",{className:"grid gap-4 md:grid-cols-2",children:[e.jsxs("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:[e.jsx("figcaption",{className:"mb-2 text-center text-sm font-bold text-ink",children:"名詞共起ネットワーク"}),e.jsx("img",{src:"images/Rplot02.png",alt:"名詞共起ネットワーク",loading:"lazy",className:"mx-auto w-full rounded"})]}),e.jsxs("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:[e.jsx("figcaption",{className:"mb-2 text-center text-sm font-bold text-ink",children:"動詞・副詞・形容詞"}),e.jsx("img",{src:"images/freq.png",alt:"動詞・副詞・形容詞の頻度",loading:"lazy",className:"mx-auto w-full rounded"})]})]}),e.jsxs("div",{className:"space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"Topic proportion"}),e.jsx("figure",{className:"rounded-xl border border-border bg-surface p-3 shadow-sm",children:e.jsx("img",{src:"images/prop2.png",alt:"業界ESのトピック比率",loading:"lazy",className:"mx-auto max-w-full rounded"})})]}),e.jsxs("div",{className:"space-y-3",children:[e.jsx("h3",{className:"text-xl font-bold text-ink",children:"Keyword assisted topic"}),e.jsx("pre",{className:"overflow-x-auto rounded-lg border border-border bg-subtle p-4 font-mono text-xs leading-relaxed text-ink",children:b})]})]})]})}l.createRoot(document.getElementById("root")).render(e.jsx(r.StrictMode,{children:e.jsx(h,{})}));
