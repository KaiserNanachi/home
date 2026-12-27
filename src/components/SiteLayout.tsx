import { useEffect, useState, type ReactNode } from 'react';
import { siteConfig } from '@/config/siteConfig';
import { CommandPalette } from './CommandPalette';
import { MenuIcon, SearchIcon, XIcon } from './Icons';

interface SiteLayoutProps {
  basePrefix?: '' | '../';
  currentHref?: string;
  skipTargetId?: string;
  children: ReactNode;
  hideHeader?: boolean;
}

export function SiteLayout({
  basePrefix = '',
  currentHref,
  skipTargetId = 'main-content',
  children,
  hideHeader = false,
}: SiteLayoutProps) {
  const [paletteOpen, setPaletteOpen] = useState(false);
  const [navOpen, setNavOpen] = useState(false);

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      if ((event.ctrlKey || event.metaKey) && event.key.toLowerCase() === 'k') {
        event.preventDefault();
        setPaletteOpen(prev => !prev);
      }
    };
    window.addEventListener('keydown', onKeyDown);
    return () => window.removeEventListener('keydown', onKeyDown);
  }, []);

  return (
    <>
      <a
        href={`#${skipTargetId}`}
        className="sr-only focus:not-sr-only focus:fixed focus:top-2 focus:left-2 focus:z-[120] focus:rounded-lg focus:bg-indigo-600 focus:px-4 focus:py-2 focus:text-sm focus:font-semibold focus:text-white focus:shadow-lg"
      >
        本文へ移動
      </a>

      {!hideHeader && (
        <header
          id="site-header"
          className="site-header sticky top-0 z-40 border-b border-slate-800 bg-slate-950/95 text-slate-100 backdrop-blur"
        >
          <div className="mx-auto flex min-h-[60px] max-w-[1440px] items-center justify-between gap-4 px-[clamp(16px,3.5vw,36px)] py-2">
            <a
              href={`${basePrefix}index.html`}
              aria-label={siteConfig.homeLabel}
              className="flex items-center gap-2.5 whitespace-nowrap text-[17px] font-extrabold leading-none tracking-[-0.04em] text-white no-underline"
            >
              <span className="inline-flex h-7 w-7 items-center justify-center rounded-lg bg-gradient-to-br from-indigo-500 to-sky-500 text-xs font-black text-white shadow-sm">
                FN
              </span>
              <span>{siteConfig.siteName}</span>
            </a>

            <nav
              className="hidden items-center gap-1 md:flex"
              aria-label="メインナビゲーション"
            >
              {siteConfig.navGroups.map((group, groupIdx) => (
                <div key={group.id} className="flex items-center gap-1">
                  {groupIdx > 0 && (
                    <span
                      aria-hidden="true"
                      className="mx-2 h-4 w-px bg-slate-700"
                    />
                  )}
                  {group.items.map(item => {
                    const isCurrent = currentHref === item.href;
                    return (
                      <a
                        key={item.href}
                        href={`${basePrefix}${item.href}`}
                        aria-current={isCurrent ? 'page' : undefined}
                        className={`whitespace-nowrap rounded-lg px-3 py-1.5 text-[13px] font-semibold no-underline transition ${
                          isCurrent
                            ? 'bg-indigo-600 text-white shadow-xs'
                            : 'text-slate-300 hover:bg-slate-800 hover:text-white'
                        }`}
                      >
                        {item.label}
                      </a>
                    );
                  })}
                </div>
              ))}
            </nav>

            <div className="flex items-center gap-2">
              <button
                type="button"
                onClick={() => setPaletteOpen(true)}
                aria-label="クイック検索を開く"
                className="inline-flex cursor-pointer items-center gap-2 rounded-lg border border-slate-700 bg-slate-900 px-3 py-1.5 text-xs font-medium text-slate-300 transition hover:border-slate-500 hover:bg-slate-800 hover:text-white"
              >
                <SearchIcon className="h-3.5 w-3.5" />
                <span className="hidden sm:inline">検索</span>
                <kbd className="hidden rounded bg-slate-800 px-1.5 py-0.5 font-mono text-[10px] font-bold text-slate-400 sm:inline">
                  ⌘K
                </kbd>
              </button>

              <button
                type="button"
                aria-label="メニューを開閉"
                aria-expanded={navOpen}
                onClick={() => setNavOpen(o => !o)}
                className="inline-flex cursor-pointer items-center justify-center rounded-lg border border-slate-700 bg-slate-900 p-1.5 text-slate-200 md:hidden"
              >
                {navOpen ? <XIcon className="h-4 w-4" /> : <MenuIcon className="h-4 w-4" />}
              </button>
            </div>
          </div>

          {navOpen && (
            <nav
              aria-label="モバイルナビゲーション"
              className="border-t border-slate-800 bg-slate-900 px-4 py-3 md:hidden"
            >
              <div className="grid gap-3">
                {siteConfig.navGroups.map(group => (
                  <div key={group.id}>
                    <p className="mb-1.5 px-2 text-[10px] font-bold uppercase tracking-[0.12em] text-slate-400">
                      {group.label}
                    </p>
                    <div className="grid grid-cols-2 gap-1.5">
                      {group.items.map(item => {
                        const isCurrent = currentHref === item.href;
                        return (
                          <a
                            key={item.href}
                            href={`${basePrefix}${item.href}`}
                            aria-current={isCurrent ? 'page' : undefined}
                            onClick={() => setNavOpen(false)}
                            className={`rounded-lg px-3 py-2 text-xs font-semibold no-underline ${
                              isCurrent
                                ? 'bg-indigo-600 text-white'
                                : 'bg-slate-800/70 text-slate-200 hover:bg-slate-800'
                            }`}
                          >
                            {item.label}
                          </a>
                        );
                      })}
                    </div>
                  </div>
                ))}
              </div>
            </nav>
          )}
        </header>
      )}

      {children}

      <CommandPalette
        open={paletteOpen}
        onClose={() => setPaletteOpen(false)}
        basePrefix={basePrefix}
      />
    </>
  );
}
