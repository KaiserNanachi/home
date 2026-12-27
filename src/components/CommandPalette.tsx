import { useEffect, useMemo, useRef, useState, type KeyboardEvent } from 'react';
import { safeInternalHref } from '@/lib/security';
import {
  ArrowRightIcon,
  BarChartIcon,
  BookOpenIcon,
  FileTextIcon,
  GlobeIcon,
  MapIcon,
  SearchIcon,
  XIcon,
} from './Icons';

interface PaletteItem {
  id: string;
  label: string;
  category: 'ページ' | '統計学 章' | '世界の憲法';
  meta: string;
  href: string;
  keywords: string;
}

const STAT_CHAPTERS: Array<[string, string, string]> = [
  ['prob', '事象・条件付き確率', '確率と推測'],
  ['dist', '確率分布・標本分布', '確率と推測'],
  ['transform', '期待値・母関数・変数変換', '確率と推測'],
  ['clt', '大数の法則・漸近理論', '確率と推測'],
  ['estimate', '点推定・尤度・情報量', '確率と推測'],
  ['ci', '区間推定・被覆確率', '確率と推測'],
  ['test', '仮説検定・検出力', '確率と推測'],
  ['categorical', '順位検定・分割表', '手法の選択'],
  ['regression', '線形回帰・回帰診断', '手法の選択'],
  ['glm', '一般化線形モデル・生存時間', '手法の選択'],
  ['anova', '分散分析・実験計画', '手法の選択'],
  ['sampling', '標本調査・有限母集団', '手法の選択'],
  ['multivariate', '多変量解析・次元削減', '手法の選択'],
  ['markov', 'マルコフ連鎖・確率過程', '依存・計算'],
  ['timeseries', '時系列・ARIMA', '依存・計算'],
  ['selection', 'モデル選択・汎化評価', '依存・計算'],
  ['missing', '欠測・不完全データ', '依存・計算'],
  ['bayesian', 'ベイズ推定・再標本化', '依存・計算'],
  ['causal', '統計的因果推論', '2027年からの追加'],
];

const COUNTRIES: Array<[string, string, string]> = [
  ['jp', '日本', 'Japan'],
  ['us', '米国', 'United States'],
  ['gb', '英国', 'United Kingdom'],
  ['fr', 'フランス', 'France'],
  ['de', 'ドイツ', 'Germany'],
  ['cn', '中国', 'China'],
  ['kr', '韓国', 'South Korea'],
  ['in', 'インド', 'India'],
];

function buildItems(basePrefix: '' | '../'): PaletteItem[] {
  const pages: PaletteItem[] = [
    { id: 'home', label: 'ホーム', category: 'ページ', meta: 'ダッシュボード', href: `${basePrefix}index.html`, keywords: 'home index dashboard' },
    { id: 'chinese', label: '中国語（HSK 3.0 5級準拠・4,408語）', category: 'ページ', meta: '学ぶ', href: `${basePrefix}learning/chinese.html`, keywords: 'chinese pinyin hsk hsk5 5級 単語 音声 フラッシュカード' },
    { id: 'statistics', label: '統計学（統計検定準1級）', category: 'ページ', meta: '学ぶ', href: `${basePrefix}learning/statistics-pre1-interactive.html`, keywords: 'statistics statlab 演習 シミュレータ' },
    { id: 'constitutions', label: '世界の憲法を読み比べる', category: 'ページ', meta: '学ぶ', href: `${basePrefix}learning/constitutions.html`, keywords: 'constitutions law 条文 比較' },
    { id: 'shumi', label: '夜間光と地域（Synth-DID）', category: 'ページ', meta: 'データ分析', href: `${basePrefix}shumi.html`, keywords: 'ntl night light kuril synthdid' },
    { id: 'topicmodel', label: 'テキスト分析（keyATM）', category: 'ページ', meta: 'データ分析', href: `${basePrefix}topicmodel.html`, keywords: 'topic model nlp 演説 防衛白書' },
    { id: 'childexp', label: '受験生マップ 磯子＆金沢', category: 'ページ', meta: 'データ分析', href: `${basePrefix}childexp.html`, keywords: 'map gis 横浜 ホットスポット' },
    { id: 'mrp', label: 'MRP（作成途中）', category: 'ページ', meta: '作成メモ', href: `${basePrefix}mrp.html`, keywords: 'multilevel regression post-stratification' },
    { id: 'reticulate', label: 'R-Python連携（準備中）', category: 'ページ', meta: '作成メモ', href: `${basePrefix}reticulate.html`, keywords: 'reticulate python r' },
  ];

  const chapters: PaletteItem[] = STAT_CHAPTERS.map(([id, title, group], idx) => ({
    id: `stat-${id}`,
    label: `${String(idx + 1).padStart(2, '0')} ${title}`,
    category: '統計学 章',
    meta: group,
    href: `${basePrefix}learning/statistics-pre1-interactive.html#${id}/lesson`,
    keywords: `${id} ${title} ${group} 統計`,
  }));

  const countries: PaletteItem[] = COUNTRIES.map(([id, name, en]) => ({
    id: `country-${id}`,
    label: `${name}（${en}）`,
    category: '世界の憲法',
    meta: '憲法条文',
    href: `${basePrefix}learning/constitutions.html?country=${encodeURIComponent(id)}`,
    keywords: `${id} ${name} ${en} 憲法`,
  }));

  return [...pages, ...chapters, ...countries];
}

function itemIcon(item: PaletteItem) {
  if (item.category === '統計学 章' || item.id === 'statistics') return <BarChartIcon className="h-4 w-4 text-indigo-500" />;
  if (item.category === '世界の憲法' || item.id === 'constitutions') return <GlobeIcon className="h-4 w-4 text-sky-600" />;
  if (item.id === 'chinese') return <BookOpenIcon className="h-4 w-4 text-emerald-600" />;
  if (item.id === 'childexp' || item.id === 'shumi') return <MapIcon className="h-4 w-4 text-amber-600" />;
  return <FileTextIcon className="h-4 w-4 text-slate-500" />;
}

interface CommandPaletteProps {
  open: boolean;
  onClose: () => void;
  basePrefix: '' | '../';
}

export function CommandPalette({ open, onClose, basePrefix }: CommandPaletteProps) {
  const [query, setQuery] = useState('');
  const [activeIndex, setActiveIndex] = useState(0);
  const inputRef = useRef<HTMLInputElement | null>(null);

  const allItems = useMemo(() => buildItems(basePrefix), [basePrefix]);

  const filtered = useMemo(() => {
    const q = query.trim().toLowerCase();
    if (!q) return allItems.slice(0, 14);
    return allItems
      .filter(item => `${item.label} ${item.category} ${item.meta} ${item.keywords}`.toLowerCase().includes(q))
      .slice(0, 18);
  }, [allItems, query]);

  useEffect(() => {
    if (open) {
      setQuery('');
      setActiveIndex(0);
      window.setTimeout(() => inputRef.current?.focus(), 0);
    }
  }, [open]);

  if (!open) return null;

  const navigate = (href: string) => {
    const safe = safeInternalHref(href);
    if (safe) {
      onClose();
      window.location.href = safe;
    }
  };

  const onKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    if (event.key === 'Escape') {
      event.preventDefault();
      onClose();
    } else if (event.key === 'ArrowDown') {
      event.preventDefault();
      setActiveIndex(i => (filtered.length ? (i + 1) % filtered.length : 0));
    } else if (event.key === 'ArrowUp') {
      event.preventDefault();
      setActiveIndex(i => (filtered.length ? (i - 1 + filtered.length) % filtered.length : 0));
    } else if (event.key === 'Enter' && filtered[activeIndex]) {
      event.preventDefault();
      navigate(filtered[activeIndex]!.href);
    }
  };

  return (
    <div
      role="dialog"
      aria-modal="true"
      aria-label="クイック検索"
      onKeyDown={onKeyDown}
      className="fixed inset-0 z-[100] flex items-start justify-center bg-slate-950/60 px-4 pt-[12vh] backdrop-blur-xs"
      onMouseDown={e => {
        if (e.target === e.currentTarget) onClose();
      }}
    >
      <div className="w-full max-w-xl overflow-hidden rounded-2xl border border-slate-700/30 bg-white shadow-2xl">
        <div className="flex items-center gap-3 border-b border-slate-200 px-4 py-3">
          <SearchIcon className="h-5 w-5 shrink-0 text-slate-400" />
          <input
            ref={inputRef}
            type="search"
            value={query}
            onChange={e => { setQuery(e.target.value); setActiveIndex(0); }}
            placeholder="ページ・統計学の章・国名を検索..."
            className="w-full border-0 bg-transparent text-sm text-slate-900 placeholder:text-slate-400 focus:outline-none"
          />
          <button
            type="button"
            onClick={onClose}
            aria-label="検索を閉じる"
            className="cursor-pointer rounded-md p-1 text-slate-400 transition hover:bg-slate-100 hover:text-slate-700"
          >
            <XIcon className="h-4 w-4" />
          </button>
        </div>

        <ul className="max-h-[380px] overflow-y-auto p-2" role="listbox" aria-label="検索結果">
          {filtered.length === 0 ? (
            <li className="px-4 py-8 text-center text-sm text-slate-500">
              「{query}」に一致する項目が見つかりません。
            </li>
          ) : (
            filtered.map((item, idx) => {
              const isActive = idx === activeIndex;
              return (
                <li key={item.id} role="option" aria-selected={isActive}>
                  <button
                    type="button"
                    onMouseEnter={() => setActiveIndex(idx)}
                    onClick={() => navigate(item.href)}
                    className={`flex w-full cursor-pointer items-center gap-3 rounded-xl px-3 py-2.5 text-left transition ${
                      isActive ? 'bg-indigo-50 text-indigo-950' : 'text-slate-800 hover:bg-slate-50'
                    }`}
                  >
                    <span className="flex h-8 w-8 shrink-0 items-center justify-center rounded-lg bg-slate-100">
                      {itemIcon(item)}
                    </span>
                    <span className="min-w-0 flex-1">
                      <span className="block truncate text-sm font-semibold">{item.label}</span>
                      <span className="block text-[11px] text-slate-500">{item.category} · {item.meta}</span>
                    </span>
                    {isActive && <ArrowRightIcon className="h-4 w-4 shrink-0 text-indigo-500" />}
                  </button>
                </li>
              );
            })
          )}
        </ul>

        <div className="flex flex-wrap items-center justify-between gap-2 border-t border-slate-200 bg-slate-50 px-4 py-2 text-[11px] text-slate-500">
          <span>↑↓ で選択 · Enter で移動 · Esc で閉じる</span>
          <span className="font-mono font-semibold">{filtered.length} 件</span>
        </div>
      </div>
    </div>
  );
}
