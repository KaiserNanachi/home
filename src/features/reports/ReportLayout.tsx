import { useState, type ReactNode } from 'react';
import { SiteLayout } from '@/components/SiteLayout';

export interface TocItem {
  id: string;
  label: string;
  level: 2 | 3;
}

interface ReportLayoutProps {
  currentHref: string;
  kicker: string;
  title: string;
  lead?: string;
  toc: TocItem[];
  children: ReactNode;
}

export function ReportLayout({
  currentHref,
  kicker,
  title,
  lead,
  toc,
  children,
}: ReportLayoutProps) {
  const [tocOpen, setTocOpen] = useState(false);

  return (
    <SiteLayout basePrefix="" currentHref={currentHref}>
      <div className="mx-auto max-w-[1320px] px-[clamp(18px,4vw,40px)] py-10">
        <div className="grid gap-10 lg:grid-cols-[240px_minmax(0,1fr)]">
          {/* Desktop sticky TOC */}
          <aside className="report-toc hidden lg:block">
            <nav aria-label="目次" className="sticky top-[84px] rounded-xl border border-border bg-surface p-4 shadow-sm">
              <p className="mb-2.5 text-[11px] font-bold uppercase tracking-[0.14em] text-muted">目次</p>
              <ul className="space-y-1 text-xs">
                {toc.map(item => (
                  <li key={item.id} className={item.level === 3 ? 'pl-3' : ''}>
                    <a
                      href={`#${item.id}`}
                      className="block rounded px-2 py-1 text-muted no-underline transition hover:bg-subtle hover:text-ink"
                    >
                      {item.label}
                    </a>
                  </li>
                ))}
              </ul>
            </nav>
          </aside>

          <main id="main-content" className="min-w-0">
            <header className="mb-8 border-b border-border-strong pb-6">
              <p className="text-xs font-bold uppercase tracking-[0.14em] text-accent">{kicker}</p>
              <h1 className="mt-2 text-3xl font-extrabold leading-tight tracking-tight text-ink sm:text-4xl">
                {title}
              </h1>
              {lead && <p className="mt-3 text-sm leading-relaxed text-muted">{lead}</p>}

              {/* Mobile TOC */}
              <div className="report-toc mt-4 lg:hidden">
                <details
                  open={tocOpen}
                  onToggle={e => setTocOpen((e.target as HTMLDetailsElement).open)}
                  className="rounded-lg border border-border bg-surface px-4 py-2.5"
                >
                  <summary className="cursor-pointer text-xs font-bold text-ink">目次を表示</summary>
                  <ul className="mt-2 space-y-1 text-xs">
                    {toc.map(item => (
                      <li key={item.id} className={item.level === 3 ? 'pl-3' : ''}>
                        <a
                          href={`#${item.id}`}
                          onClick={() => setTocOpen(false)}
                          className="block py-1 text-muted hover:text-ink"
                        >
                          {item.label}
                        </a>
                      </li>
                    ))}
                  </ul>
                </details>
              </div>
            </header>

            <article className="space-y-8 text-[15px] leading-[1.8] text-ink">
              {children}
            </article>

            <footer className="mt-14 border-t border-border pt-6 text-sm">
              <a href="index.html" className="font-semibold text-accent underline underline-offset-4 hover:text-ink">
                ← ホームへ戻る
              </a>
            </footer>
          </main>
        </div>
      </div>
    </SiteLayout>
  );
}
