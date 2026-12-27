import { useEffect, useState } from 'react';
import {
  ArrowRightIcon,
  BarChartIcon,
  BookOpenIcon,
  FileTextIcon,
  GlobeIcon,
  MapIcon,
  SearchIcon,
  SparklesIcon,
} from '@/components/Icons';
import { SiteLayout } from '@/components/SiteLayout';
import { siteConfig } from '@/config/siteConfig';
import { CHINESE_HSK15_WORDS, CHINESE_TOTAL_WORDS } from '@/data/chinese-meta';
import { isPlainRecord, safeJsonParse } from '@/lib/security';

const TOTAL_STAT_QUESTIONS = 57;
const TOTAL_STAT_CHAPTERS = 19;
const TOTAL_CHINESE_WORDS = CHINESE_TOTAL_WORDS;

interface DashboardStats {
  statAnswered: number;
  statLearnedChapters: number;
  statLastChapter: string | null;
  chineseAttempts: number;
  chineseDueOrRecent: number;
  chineseHasActive: boolean;
}

function readDashboardStats(): DashboardStats {
  const empty: DashboardStats = {
    statAnswered: 0,
    statLearnedChapters: 0,
    statLastChapter: null,
    chineseAttempts: 0,
    chineseDueOrRecent: 0,
    chineseHasActive: false,
  };
  try {
    const storage = window.localStorage;
    const rawStat = storage.getItem('statistics-pre1-statlab-v1');
    let statAnswered = 0;
    let statLearnedChapters = 0;
    let statLastChapter: string | null = null;

    if (rawStat) {
      const parsed = safeJsonParse<unknown>(rawStat);
      if (isPlainRecord(parsed)) {
        if (isPlainRecord(parsed.answers)) {
          statAnswered = Object.keys(parsed.answers).length;
        }
        if (isPlainRecord(parsed.learned)) {
          statLearnedChapters = Object.values(parsed.learned).filter(v => v === true).length;
        }
        if (typeof parsed.last === 'string' && /^[a-z]+$/.test(parsed.last)) {
          statLastChapter = parsed.last;
        }
      }
    }

    let chineseAttempts = 0;
    let chineseWrong = 0;
    const chineseItemIds = new Set<string>();
    for (let i = 0; i < storage.length; i++) {
      const key = storage.key(i);
      if (!key?.startsWith('adaptive-study:v1:chinese:attempt:')) continue;
      const raw = storage.getItem(key);
      if (!raw) continue;
      const parsed = safeJsonParse<unknown>(raw);
      if (isPlainRecord(parsed)) {
        chineseAttempts++;
        if (typeof parsed.itemId === 'string') chineseItemIds.add(parsed.itemId);
        if (parsed.correct === false) chineseWrong++;
      }
    }
    const rawActive = storage.getItem('adaptive-study:v1:chinese:active');
    const activeParsed = rawActive ? safeJsonParse<unknown>(rawActive) : null;
    const chineseHasActive = Boolean(isPlainRecord(activeParsed) && !activeParsed.finished);

    return {
      statAnswered,
      statLearnedChapters,
      statLastChapter,
      chineseAttempts,
      chineseDueOrRecent: chineseWrong > 0 ? chineseWrong : chineseItemIds.size,
      chineseHasActive,
    };
  } catch {
    return empty;
  }
}

export function HomePage() {
  const [stats, setStats] = useState<DashboardStats>(() => readDashboardStats());

  useEffect(() => {
    const sync = () => setStats(readDashboardStats());
    window.addEventListener('storage', sync);
    window.addEventListener('focus', sync);
    return () => {
      window.removeEventListener('storage', sync);
      window.removeEventListener('focus', sync);
    };
  }, []);

  const openCommandPalette = () => {
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'k', ctrlKey: true }));
  };

  const statPct = Math.min(100, Math.round((stats.statAnswered / TOTAL_STAT_QUESTIONS) * 100));
  const chinesePct = Math.min(100, Math.round((stats.chineseAttempts / TOTAL_CHINESE_WORDS) * 100));
  const totalActivity = stats.statAnswered + stats.chineseAttempts;

  return (
    <SiteLayout basePrefix="" currentHref="index.html">
      <main id="main-content" className="pb-20">
        {/* High-contrast hero banner */}
        <section className="border-b border-slate-800 bg-slate-950 text-white">
          <div className="mx-auto max-w-[1200px] px-[clamp(18px,4vw,40px)] py-12 sm:py-16">
            <div className="flex flex-col justify-between gap-8 lg:flex-row lg:items-end">
              <div className="max-w-2xl">
                <span className="inline-flex items-center gap-1.5 rounded-full border border-indigo-400/30 bg-indigo-500/15 px-3 py-1 text-xs font-bold tracking-wide text-indigo-300">
                  <SparklesIcon className="h-3.5 w-3.5" />
                  PERSONAL LEARNING DASHBOARD
                </span>
                <h1 className="mt-4 text-[clamp(36px,6vw,56px)] font-black leading-[1.06] tracking-[-0.04em] text-white">
                  {siteConfig.siteName}
                </h1>
                <p className="mt-3 text-base text-slate-300 sm:text-lg">
                  {siteConfig.tagline} 学習教材とデータ分析ノートを、1つのダッシュボードで横断的に管理。
                </p>
                <div className="mt-6 flex flex-wrap gap-3">
                  <button
                    type="button"
                    onClick={openCommandPalette}
                    className="inline-flex cursor-pointer items-center gap-2 rounded-xl bg-indigo-600 px-4 py-2.5 text-sm font-semibold text-white shadow-sm transition hover:bg-indigo-500"
                  >
                    <SearchIcon className="h-4 w-4" />
                    ページ・章をクイック検索
                    <kbd className="rounded bg-indigo-700 px-1.5 py-0.5 font-mono text-[10px] text-indigo-100">⌘K</kbd>
                  </button>
                  <a
                    href={
                      stats.statLastChapter
                        ? `learning/statistics-pre1-interactive.html#${stats.statLastChapter}/lesson`
                        : 'learning/statistics-pre1-interactive.html'
                    }
                    className="inline-flex items-center gap-2 rounded-xl border border-slate-700 bg-slate-900 px-4 py-2.5 text-sm font-semibold text-slate-100 no-underline transition hover:border-slate-500 hover:bg-slate-800"
                  >
                    {stats.statLastChapter ? '統計学の続きから' : '統計学を開く'}
                    <ArrowRightIcon className="h-4 w-4" />
                  </a>
                </div>
              </div>

              {/* Live KPI Grid */}
              <dl className="grid grid-cols-2 gap-3 sm:grid-cols-4 lg:w-[460px] lg:grid-cols-2">
                <div className="rounded-xl border border-slate-800 bg-slate-900/90 p-4">
                  <dt className="text-[11px] font-semibold text-slate-400">累積学習アクティビティ</dt>
                  <dd className="mt-1 font-mono text-2xl font-extrabold tabular-nums text-white">
                    {totalActivity.toLocaleString()}
                    <span className="ml-1 text-xs font-medium text-slate-400">件</span>
                  </dd>
                </div>
                <div className="rounded-xl border border-slate-800 bg-slate-900/90 p-4">
                  <dt className="text-[11px] font-semibold text-slate-400">統計学 解答済み</dt>
                  <dd className="mt-1 font-mono text-2xl font-extrabold tabular-nums text-indigo-400">
                    {stats.statAnswered}
                    <span className="ml-1 text-xs font-medium text-slate-400">/ {TOTAL_STAT_QUESTIONS}</span>
                  </dd>
                </div>
                <div className="rounded-xl border border-slate-800 bg-slate-900/90 p-4">
                  <dt className="text-[11px] font-semibold text-slate-400">統計学 理解チェック</dt>
                  <dd className="mt-1 font-mono text-2xl font-extrabold tabular-nums text-emerald-400">
                    {stats.statLearnedChapters}
                    <span className="ml-1 text-xs font-medium text-slate-400">/ {TOTAL_STAT_CHAPTERS}章</span>
                  </dd>
                </div>
                <div className="rounded-xl border border-slate-800 bg-slate-900/90 p-4">
                  <dt className="text-[11px] font-semibold text-slate-400">中国語 記録回答</dt>
                  <dd className="mt-1 font-mono text-2xl font-extrabold tabular-nums text-sky-400">
                    {stats.chineseAttempts}
                    <span className="ml-1 text-xs font-medium text-slate-400">件</span>
                  </dd>
                </div>
              </dl>
            </div>
          </div>
        </section>

        <div className="mx-auto max-w-[1200px] space-y-12 px-[clamp(18px,4vw,40px)] pt-10">
          {/* Learning Modules */}
          <section aria-labelledby="learn-title">
            <div className="mb-5 flex items-baseline justify-between">
              <div>
                <h2 id="learn-title" className="text-xl font-extrabold tracking-tight text-slate-900">学ぶ</h2>
                <p className="mt-0.5 text-xs text-slate-500">ブラウザ保存と連動した対話型学習モジュール</p>
              </div>
              <span className="rounded-full bg-slate-200 px-2.5 py-0.5 text-xs font-bold text-slate-700">3 教材</span>
            </div>

            <div className="grid gap-5 md:grid-cols-3">
              {/* Chinese Card */}
              <a
                href="learning/chinese.html"
                className="group relative flex flex-col overflow-hidden rounded-2xl border border-slate-200 bg-white p-6 text-slate-900 no-underline shadow-sm transition hover:-translate-y-0.5 hover:border-emerald-300 hover:shadow-md"
              >
                <div className="absolute inset-x-0 top-0 h-1 bg-emerald-500" />
                <div className="flex items-start justify-between gap-3">
                  <span className="inline-flex h-11 w-11 items-center justify-center rounded-xl bg-emerald-50 text-emerald-600">
                    <BookOpenIcon className="h-5 w-5" />
                  </span>
                  {stats.chineseHasActive ? (
                    <span className="rounded-full bg-emerald-100 px-2.5 py-0.5 text-[11px] font-bold text-emerald-700">
                      セッション中断中
                    </span>
                  ) : (
                    <span className="rounded-full bg-slate-100 px-2.5 py-0.5 font-mono text-[11px] font-bold text-slate-600 tabular-nums">
                      HSK5級・{CHINESE_TOTAL_WORDS.toLocaleString()}語
                    </span>
                  )}
                </div>
                <h3 className="mt-4 text-lg font-extrabold text-slate-900 group-hover:text-emerald-700">中国語</h3>
                <p className="mt-1.5 text-sm leading-relaxed text-slate-600">
                  HSK 3.0 1〜5級（{CHINESE_HSK15_WORDS.toLocaleString()}語）完全収録＋実用・発展語彙の計{CHINESE_TOTAL_WORDS.toLocaleString()}語をフラッシュカード・音声再生・適応学習で反復習得。
                </p>
                <div className="mt-4 flex flex-wrap gap-1.5">
                  {['HSK 3.0 5級', 'フラッシュカード', '音声練習'].map(tag => (
                    <span key={tag} className="rounded-md bg-slate-100 px-2 py-0.5 text-[11px] font-semibold text-slate-600">
                      {tag}
                    </span>
                  ))}
                </div>
                <div className="mt-auto pt-5">
                  <div className="mb-1.5 flex justify-between text-[11px] font-semibold text-slate-500">
                    <span>学習履歴</span>
                    <span className="font-mono tabular-nums">{stats.chineseAttempts} 件回答</span>
                  </div>
                  <div className="h-1.5 overflow-hidden rounded-full bg-slate-100">
                    <div
                      className="h-full rounded-full bg-emerald-500 transition-all"
                      style={{ width: `${Math.max(stats.chineseAttempts > 0 ? 4 : 0, chinesePct)}%` }}
                    />
                  </div>
                  <span className="mt-3 inline-flex items-center gap-1 text-xs font-bold text-emerald-700">
                    {stats.chineseHasActive ? '学習を再開する' : '学習を始める'}
                    <ArrowRightIcon className="h-3.5 w-3.5 transition-transform group-hover:translate-x-0.5" />
                  </span>
                </div>
              </a>

              {/* Statistics Card */}
              <a
                href="learning/statistics-pre1-interactive.html"
                className="group relative flex flex-col overflow-hidden rounded-2xl border border-slate-200 bg-white p-6 text-slate-900 no-underline shadow-sm transition hover:-translate-y-0.5 hover:border-indigo-300 hover:shadow-md"
              >
                <div className="absolute inset-x-0 top-0 h-1 bg-indigo-600" />
                <div className="flex items-start justify-between gap-3">
                  <span className="inline-flex h-11 w-11 items-center justify-center rounded-xl bg-indigo-50 text-indigo-600">
                    <BarChartIcon className="h-5 w-5" />
                  </span>
                  <span className="rounded-full bg-indigo-50 px-2.5 py-0.5 font-mono text-[11px] font-bold text-indigo-700">
                    {statPct}% 解答
                  </span>
                </div>
                <h3 className="mt-4 text-lg font-extrabold text-slate-900 group-hover:text-indigo-700">統計学</h3>
                <p className="mt-1.5 text-sm leading-relaxed text-slate-600">
                  統計検定準1級の19章を、20種の対話型シミュレータ・計算ドリル・25問演習で定着。
                </p>
                <div className="mt-4 flex flex-wrap gap-1.5">
                  {['20種ラボ', '計算ドリル', '90分演習'].map(tag => (
                    <span key={tag} className="rounded-md bg-slate-100 px-2 py-0.5 text-[11px] font-semibold text-slate-600">
                      {tag}
                    </span>
                  ))}
                </div>
                <div className="mt-auto pt-5">
                  <div className="mb-1.5 flex justify-between text-[11px] font-semibold text-slate-500">
                    <span>問題進捗</span>
                    <span className="font-mono tabular-nums">{stats.statAnswered} / {TOTAL_STAT_QUESTIONS} 問</span>
                  </div>
                  <div className="h-1.5 overflow-hidden rounded-full bg-slate-100">
                    <div
                      className="h-full rounded-full bg-indigo-600 transition-all"
                      style={{ width: `${statPct}%` }}
                    />
                  </div>
                  <span className="mt-3 inline-flex items-center gap-1 text-xs font-bold text-indigo-700">
                    {stats.statLastChapter ? '前回の章から開く' : '学習を始める'}
                    <ArrowRightIcon className="h-3.5 w-3.5 transition-transform group-hover:translate-x-0.5" />
                  </span>
                </div>
              </a>

              {/* Constitutions Card */}
              <a
                href="learning/constitutions.html"
                className="group relative flex flex-col overflow-hidden rounded-2xl border border-slate-200 bg-white p-6 text-slate-900 no-underline shadow-sm transition hover:-translate-y-0.5 hover:border-sky-300 hover:shadow-md"
              >
                <div className="absolute inset-x-0 top-0 h-1 bg-sky-500" />
                <div className="flex items-start justify-between gap-3">
                  <span className="inline-flex h-11 w-11 items-center justify-center rounded-xl bg-sky-50 text-sky-600">
                    <GlobeIcon className="h-5 w-5" />
                  </span>
                  <span className="rounded-full bg-slate-100 px-2.5 py-0.5 font-mono text-[11px] font-bold text-slate-600">
                    8か国 / 16条文
                  </span>
                </div>
                <h3 className="mt-4 text-lg font-extrabold text-slate-900 group-hover:text-sky-700">世界の憲法</h3>
                <p className="mt-1.5 text-sm leading-relaxed text-slate-600">
                  8か国の憲法条文を原文・日本語訳・IPA・音声読み上げとともに2か国並列比較。
                </p>
                <div className="mt-4 flex flex-wrap gap-1.5">
                  {['並列比較', 'IPA表記', '音声読み上げ'].map(tag => (
                    <span key={tag} className="rounded-md bg-slate-100 px-2 py-0.5 text-[11px] font-semibold text-slate-600">
                      {tag}
                    </span>
                  ))}
                </div>
                <div className="mt-auto pt-5">
                  <div className="mb-1.5 flex justify-between text-[11px] font-semibold text-slate-500">
                    <span>収録地域</span>
                    <span>日本・米・英・仏・独・中・韓・印</span>
                  </div>
                  <div className="h-1.5 overflow-hidden rounded-full bg-sky-100">
                    <div className="h-full w-full rounded-full bg-sky-500" />
                  </div>
                  <span className="mt-3 inline-flex items-center gap-1 text-xs font-bold text-sky-700">
                    条文を読み比べる
                    <ArrowRightIcon className="h-3.5 w-3.5 transition-transform group-hover:translate-x-0.5" />
                  </span>
                </div>
              </a>
            </div>
          </section>

          {/* Analysis Reports */}
          <section aria-labelledby="explore-title">
            <div className="mb-5 flex items-baseline justify-between">
              <div>
                <h2 id="explore-title" className="text-xl font-extrabold tracking-tight text-slate-900">データ分析</h2>
                <p className="mt-0.5 text-xs text-slate-500">R Markdown から React + Leaflet + KaTeX へ完全移行した実証分析レポート</p>
              </div>
              <span className="rounded-full bg-slate-200 px-2.5 py-0.5 text-xs font-bold text-slate-700">3 レポート</span>
            </div>

            <div className="grid gap-5 md:grid-cols-3">
              {[
                {
                  href: 'shumi.html',
                  title: '夜間光と地域',
                  detail: '衛星データ（1992–2018）と Synthetic DID による北方領土開発計画の実証分析。',
                  tags: ['Synthetic DID', 'KaTeX', '5,640行表'],
                  icon: <MapIcon className="h-5 w-5" />,
                  color: 'bg-amber-50 text-amber-600',
                  hoverBorder: 'hover:border-amber-300',
                },
                {
                  href: 'topicmodel.html',
                  title: 'テキスト分析',
                  detail: '首相演説・防衛白書・業界ESを対象にした keyATM トピックモデル分析。',
                  tags: ['keyATM', '形態素解析', '比較図表'],
                  icon: <FileTextIcon className="h-5 w-5" />,
                  color: 'bg-violet-50 text-violet-600',
                  hoverBorder: 'hover:border-violet-300',
                },
                {
                  href: 'childexp.html',
                  title: '受験生マップ',
                  detail: '横浜市磯子区・金沢区の小地域・メッシュデータを用いた潜在受験生分布のGIS可視化。',
                  tags: ['Leaflet Canvas', '4地図', 'GIS'],
                  icon: <MapIcon className="h-5 w-5" />,
                  color: 'bg-rose-50 text-rose-600',
                  hoverBorder: 'hover:border-rose-300',
                },
              ].map(report => (
                <a
                  key={report.href}
                  href={report.href}
                  className={`group flex flex-col rounded-2xl border border-slate-200 bg-white p-5 text-slate-900 no-underline shadow-sm transition hover:-translate-y-0.5 hover:shadow-md ${report.hoverBorder}`}
                >
                  <div className="flex items-center justify-between">
                    <span className={`inline-flex h-10 w-10 items-center justify-center rounded-xl ${report.color}`}>
                      {report.icon}
                    </span>
                    <ArrowRightIcon className="h-4 w-4 text-slate-400 transition-transform group-hover:translate-x-1 group-hover:text-slate-800" />
                  </div>
                  <h3 className="mt-3.5 text-base font-extrabold text-slate-900">{report.title}</h3>
                  <p className="mt-1 flex-1 text-xs leading-relaxed text-slate-600">{report.detail}</p>
                  <div className="mt-4 flex flex-wrap gap-1.5">
                    {report.tags.map(tag => (
                      <span key={tag} className="rounded-md bg-slate-100 px-2 py-0.5 text-[10px] font-semibold text-slate-600">
                        {tag}
                      </span>
                    ))}
                  </div>
                </a>
              ))}
            </div>
          </section>

          <footer
            className="flex flex-wrap items-center justify-between gap-4 rounded-xl border border-slate-200 bg-white px-5 py-4 text-sm shadow-xs"
            aria-label="作成メモ"
          >
            <div className="flex flex-wrap items-center gap-x-5 gap-y-2">
              <span className="text-[11px] font-bold uppercase tracking-[0.12em] text-slate-400">作成メモ</span>
              {siteConfig.footerLinks.map(link => (
                <a
                  key={link.href}
                  href={link.href}
                  className="text-xs font-semibold text-slate-600 underline decoration-slate-300 underline-offset-4 hover:text-indigo-600 hover:decoration-indigo-400"
                >
                  {link.label}
                </a>
              ))}
            </div>
            <span className="text-[11px] font-medium text-slate-400">
              React + TypeScript + Vite + Tailwind CSS
            </span>
          </footer>
        </div>
      </main>
    </SiteLayout>
  );
}
