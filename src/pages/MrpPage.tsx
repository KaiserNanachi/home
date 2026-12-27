import { CodeBlock } from '@/components/CodeBlock';
import { SiteLayout } from '@/components/SiteLayout';

const MRP_R_CODE = `library(rstanarm)
library(ggplot2)
library(bayesplot)
library(dplyr)
library(tidyr)
library(tidyverse)
library(lme4)
options(mc.cores=parallel::detectCores())
theme_set(bayesplot::theme_default())`;

export function MrpPage() {
  return (
    <SiteLayout basePrefix="" currentHref="mrp.html">
      <main id="main-content" className="mx-auto max-w-[760px] px-[clamp(20px,5vw,40px)] py-14">
        <p className="text-xs font-bold uppercase tracking-[0.16em] text-muted">NOTE / WORK IN PROGRESS</p>
        <h1 className="mt-2 text-3xl font-extrabold leading-tight tracking-tight text-ink sm:text-4xl">
          Multilevel regression and
          <br />
          Post-stratification
        </h1>

        <div className="mt-6 rounded-xl border border-warm/40 bg-warm-soft px-5 py-4">
          <strong className="text-sm font-bold text-warm">作成途中</strong>
          <p className="mt-1 text-sm text-ink">このページは構成と分析のメモです。推定結果はまだ掲載していません。</p>
        </div>

        <section className="mt-8 space-y-3 rounded-xl border border-border bg-surface p-6 shadow-sm">
          <h2 className="text-lg font-bold text-ink">分析メモ</h2>
          <ol className="list-decimal space-y-1.5 pl-5 text-sm text-ink">
            <li>先行研究や実践を参考にする</li>
            <li>マルチレベル回帰と事後層化を実装する</li>
            <li>データは先行実験を流用する</li>
          </ol>
          <p className="text-sm text-muted">データ、最尤推定、ベイズ推定の各節は未完成です。</p>
        </section>

        <div className="mt-6">
          <CodeBlock title="準備したRコード" code={MRP_R_CODE} />
        </div>

        <p className="mt-10">
          <a href="index.html" className="text-sm font-semibold text-accent underline underline-offset-4 hover:text-ink">
            ← ホームへ戻る
          </a>
        </p>
      </main>
    </SiteLayout>
  );
}
