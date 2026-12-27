import { SiteLayout } from '@/components/SiteLayout';

export function ReticulatePage() {
  return (
    <SiteLayout basePrefix="" currentHref="reticulate.html">
      <main id="main-content" className="mx-auto max-w-[760px] px-[clamp(20px,5vw,40px)] py-14">
        <p className="text-xs font-bold uppercase tracking-[0.16em] text-muted">NOTE / COMING SOON</p>
        <h1 className="mt-2 text-3xl font-extrabold tracking-tight text-ink sm:text-4xl">R-Python連携</h1>

        <div className="mt-6 rounded-xl border border-blue/40 bg-blue-soft px-5 py-4">
          <strong className="text-sm font-bold text-blue">準備中</strong>
          <p className="mt-1 text-sm text-ink">RとPythonの連携についての内容はまだ掲載していません。</p>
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
