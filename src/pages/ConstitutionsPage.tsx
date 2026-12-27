import { useEffect, useMemo, useRef, useState } from 'react';
import { ExternalLink } from '@/components/ExternalLink';
import { CheckIcon, ColumnsIcon, CopyIcon, LayoutGridIcon, VolumeIcon } from '@/components/Icons';
import { SiteLayout } from '@/components/SiteLayout';
import { CONSTITUTIONS_DATA, type ConstitutionCountry, type ConstitutionExcerpt } from '@/data/constitutions';
import { normalizeSearch } from '@/lib/learningUtils';

interface IndexedExcerpt {
  country: ConstitutionCountry;
  excerpt: ConstitutionExcerpt;
  countryIndex: number;
  excerptIndex: number;
  haystack: string;
}

function readInitialCountry(): string[] {
  try {
    const param = new URLSearchParams(window.location.search).get('country');
    if (param && CONSTITUTIONS_DATA.countries.some(c => c.id === param)) {
      return [param];
    }
  } catch {
    // ignore malformed URL
  }
  return [];
}

export function ConstitutionsPage() {
  const [selected, setSelected] = useState<string[]>(() => readInitialCountry());
  const [search, setSearch] = useState('');
  const [theme, setTheme] = useState('');
  const [countryMessage, setCountryMessage] = useState('');
  const [viewMode, setViewMode] = useState<'compare' | 'list'>('compare');
  const [copiedId, setCopiedId] = useState<string | null>(null);
  const [speakingId, setSpeakingId] = useState<string | null>(null);
  const copyTimerRef = useRef<number | null>(null);

  useEffect(() => {
    return () => {
      if (copyTimerRef.current) window.clearTimeout(copyTimerRef.current);
      if (typeof window !== 'undefined' && 'speechSynthesis' in window) {
        window.speechSynthesis.cancel();
      }
    };
  }, []);

  const { items, themes } = useMemo(() => {
    const list: IndexedExcerpt[] = [];
    const themeSet = new Set<string>();
    CONSTITUTIONS_DATA.countries.forEach((country, countryIndex) => {
      country.excerpts.forEach((excerpt, excerptIndex) => {
        excerpt.themes.forEach(value => themeSet.add(value));
        const fields = [
          country.name,
          country.englishName,
          country.code,
          country.documentTitle,
          excerpt.article,
          excerpt.title,
          excerpt.original,
          excerpt.translation,
          excerpt.ipa ?? '',
          excerpt.pinyin ?? '',
          excerpt.reading ?? '',
          ...excerpt.themes,
        ];
        list.push({
          country,
          excerpt,
          countryIndex,
          excerptIndex,
          haystack: normalizeSearch(fields.join(' ')),
        });
      });
    });
    return {
      items: list,
      themes: [...themeSet].sort((a, b) => a.localeCompare(b, 'ja')),
    };
  }, []);

  const filtered = useMemo(() => {
    const query = normalizeSearch(search.trim());
    return items.filter(
      ({ country, excerpt, haystack }) =>
        (!selected.length || selected.includes(country.id)) &&
        (!theme || excerpt.themes.includes(theme)) &&
        (!query || haystack.includes(query))
    );
  }, [items, selected, theme, search]);

  const toggleCountry = (id: string) => {
    if (selected.includes(id)) {
      setSelected(prev => prev.filter(value => value !== id));
      setCountryMessage('');
    } else if (selected.length < 2) {
      setSelected(prev => [...prev, id]);
      setCountryMessage('');
    } else {
      setCountryMessage('国は2か国まで選べます。別の国を選ぶには、選択中の国を解除してください。');
    }
  };

  const handleReset = () => {
    setSelected([]);
    setSearch('');
    setTheme('');
    setCountryMessage('');
  };

  const handleCopy = async (country: ConstitutionCountry, excerpt: ConstitutionExcerpt) => {
    const text = [
      `${country.name}｜${country.documentTitle} ${excerpt.article}「${excerpt.title}」`,
      '',
      `【原文（${country.language}）】`,
      excerpt.original,
      '',
      '【日本語訳】',
      excerpt.translation,
      excerpt.sourceUrl ? `\n出典: ${excerpt.sourceUrl}` : '',
    ]
      .filter((line, idx, arr) => !(line === '' && arr[idx - 1] === ''))
      .join('\n')
      .trim();
    try {
      await navigator.clipboard.writeText(text);
      setCopiedId(excerpt.id);
      if (copyTimerRef.current) window.clearTimeout(copyTimerRef.current);
      copyTimerRef.current = window.setTimeout(() => setCopiedId(null), 2000);
    } catch {
      // clipboard unavailable
    }
  };

  const handleSpeak = (country: ConstitutionCountry, excerpt: ConstitutionExcerpt) => {
    if (typeof window === 'undefined' || !('speechSynthesis' in window)) return;
    const synth = window.speechSynthesis;
    if (speakingId === excerpt.id) {
      synth.cancel();
      setSpeakingId(null);
      return;
    }
    synth.cancel();
    const utter = new SpeechSynthesisUtterance(excerpt.original);
    utter.lang = country.lang;
    utter.onend = () => setSpeakingId(null);
    utter.onerror = () => setSpeakingId(null);
    setSpeakingId(excerpt.id);
    synth.speak(utter);
  };

  const renderCard = ({ country, excerpt, countryIndex }: IndexedExcerpt, compact = false) => {
    const isJapanese = country.lang === 'ja' || country.id === 'jp';
    const isCopied = copiedId === excerpt.id;
    const isSpeaking = speakingId === excerpt.id;
    const accentBar = compact && selected[1] === country.id ? 'border-t-indigo-600' : 'border-t-sky-500';

    return (
      <article
        key={excerpt.id}
        className={`excerpt-card overflow-hidden rounded-2xl border border-slate-200 border-t-4 bg-white shadow-sm ${accentBar}`}
      >
        <header className="flex flex-wrap items-start justify-between gap-3 border-b border-slate-200 bg-slate-50/90 px-5 py-4">
          <div>
            <p className="font-mono text-[11px] font-bold uppercase tracking-[0.12em] text-slate-500">
              {String(countryIndex + 1).padStart(2, '0')} / {country.code} · {country.englishName}
            </p>
            <h2 className="mt-0.5 text-xl font-extrabold text-slate-900">{country.name}</h2>
            <p className="text-xs text-slate-600">{country.documentTitle}</p>
          </div>
          <div className="flex flex-wrap items-center gap-2">
            <span className="rounded-full border border-slate-300 bg-white px-3 py-1 text-xs font-bold text-slate-800">
              {excerpt.article}
            </span>
            <button
              type="button"
              onClick={() => handleSpeak(country, excerpt)}
              aria-pressed={isSpeaking}
              className={`inline-flex cursor-pointer items-center gap-1 rounded-lg border px-2.5 py-1 text-xs font-semibold transition ${
                isSpeaking
                  ? 'border-sky-500 bg-sky-600 text-white'
                  : 'border-slate-300 bg-white text-slate-700 hover:border-sky-300 hover:text-sky-700'
              }`}
            >
              <VolumeIcon className="h-3.5 w-3.5" />
              <span>{isSpeaking ? '停止' : '原文読み上げ'}</span>
            </button>
            <button
              type="button"
              onClick={() => void handleCopy(country, excerpt)}
              className="inline-flex cursor-pointer items-center gap-1 rounded-lg border border-slate-300 bg-white px-2.5 py-1 text-xs font-semibold text-slate-700 transition hover:border-indigo-300 hover:text-indigo-700"
            >
              {isCopied ? (
                <>
                  <CheckIcon className="h-3.5 w-3.5 text-emerald-600" />
                  <span className="text-emerald-700">コピー済み</span>
                </>
              ) : (
                <>
                  <CopyIcon className="h-3.5 w-3.5" />
                  <span>コピー</span>
                </>
              )}
            </button>
          </div>
        </header>

        <div className="space-y-4 p-5">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <h3 className="text-base font-bold text-slate-900">{excerpt.title}</h3>
            <div className="flex flex-wrap gap-1.5">
              {excerpt.themes.map(tag => (
                <button
                  key={tag}
                  type="button"
                  onClick={() => setTheme(prev => (prev === tag ? '' : tag))}
                  className={`cursor-pointer rounded-full px-2.5 py-0.5 text-xs font-semibold transition ${
                    theme === tag
                      ? 'bg-indigo-600 text-white'
                      : 'bg-sky-50 text-sky-700 hover:bg-sky-100'
                  }`}
                >
                  {tag}
                </button>
              ))}
            </div>
          </div>

          <div className={`grid gap-4 ${compact ? 'grid-cols-1' : 'md:grid-cols-2'}`}>
            <div className="rounded-xl border border-slate-200 bg-slate-50 p-4">
              <p className="mb-1.5 text-[11px] font-bold uppercase tracking-[0.08em] text-slate-500">
                ORIGINAL / 原文（{country.language}）
              </p>
              <p lang={country.lang} className="text-base leading-relaxed text-slate-900">
                {excerpt.original}
              </p>
            </div>
            <div className="rounded-xl border border-slate-200 bg-white p-4">
              <p className="mb-1.5 text-[11px] font-bold uppercase tracking-[0.08em] text-slate-500">
                {isJapanese ? 'JAPANESE / 日本語（原文と同一）' : 'TRANSLATION / 日本語訳（学習用）'}
              </p>
              <p lang="ja" className="text-base leading-relaxed text-slate-900">
                {excerpt.translation}
              </p>
            </div>
          </div>

          {excerpt.ipa && (
            <div className="rounded-lg border border-slate-200 bg-slate-50/70 px-4 py-2.5">
              <p className="text-[11px] font-bold uppercase tracking-[0.08em] text-slate-500">
                IPA / 発音の目安（広い転写）
              </p>
              <p lang="und-fonipa" className="mt-1 break-words font-mono text-sm text-slate-900">
                {excerpt.ipa}
              </p>
            </div>
          )}

          {excerpt.pinyin && (
            <div className="rounded-lg border border-slate-200 bg-slate-50/70 px-4 py-2.5">
              <p className="text-[11px] font-bold uppercase tracking-[0.08em] text-slate-500">
                PINYIN / ピンイン
              </p>
              <p lang="zh-Latn-pinyin" className="mt-1 text-sm text-slate-900">
                {excerpt.pinyin}
              </p>
            </div>
          )}

          {excerpt.reading && (
            <div className="rounded-lg border border-slate-200 bg-slate-50/70 px-4 py-2.5">
              <p className="text-[11px] font-bold uppercase tracking-[0.08em] text-slate-500">
                READING / 読み
              </p>
              <p lang="ja" className="mt-1 text-sm text-slate-900">
                {excerpt.reading}
              </p>
            </div>
          )}

          <div className="space-y-1.5 border-t border-slate-200 pt-3 text-xs leading-relaxed text-slate-600">
            {excerpt.scopeNote && <p>抜粋範囲：{excerpt.scopeNote}</p>}
            {country.contextNote && <p>文脈：{country.contextNote}</p>}
            {country.pronunciationNote && <p>発音について：{country.pronunciationNote}</p>}
            <div className="flex flex-wrap gap-x-4 gap-y-1 pt-1">
              {excerpt.sourceUrl && (
                <ExternalLink
                  href={excerpt.sourceUrl}
                  className="font-semibold text-sky-700 underline underline-offset-2 hover:text-slate-900"
                >
                  この抜粋の出典 ↗
                </ExternalLink>
              )}
              {country.sources.map(source => (
                <ExternalLink
                  key={source.url}
                  href={source.url}
                  className="font-semibold text-sky-700 underline underline-offset-2 hover:text-slate-900"
                >
                  {source.label} ↗
                </ExternalLink>
              ))}
            </div>
          </div>
        </div>
      </article>
    );
  };

  const canCompare = selected.length === 2;

  return (
    <SiteLayout basePrefix="../" currentHref="learning/constitutions.html">
      <div className="border-b border-slate-800 bg-slate-950 text-white">
        <section
          className="mx-auto flex max-w-[1200px] flex-col justify-between gap-4 px-[clamp(18px,4vw,40px)] py-9 md:flex-row md:items-end"
          aria-labelledby="constitution-title"
        >
          <div>
            <p className="text-xs font-bold uppercase tracking-[0.14em] text-sky-300">学ぶ / 世界の憲法</p>
            <h1 id="constitution-title" className="mt-1.5 text-3xl font-extrabold tracking-tight text-white sm:text-4xl">
              世界の憲法を読み比べる
            </h1>
            <p className="mt-2.5 max-w-2xl text-sm leading-relaxed text-slate-300">
              各国の憲法から選んだ条文を、原文・日本語訳・発音表記・音声読み上げとともに並べて比較します。
              2か国を選ぶと左右の並列比較ビューに切り替わります。
            </p>
          </div>
          <p aria-live="polite" className="whitespace-nowrap rounded-lg border border-slate-800 bg-slate-900 px-3.5 py-2 font-mono text-xs font-bold tracking-[0.08em] text-sky-300 tabular-nums">
            {CONSTITUTIONS_DATA.countries.length} COUNTRIES / {items.length} EXCERPTS
          </p>
        </section>
      </div>

      <main id="main-content" className="mx-auto max-w-[1200px] px-[clamp(18px,4vw,40px)] py-8">
        <section className="mb-6 space-y-4 rounded-2xl border border-slate-200 bg-white p-5 shadow-sm" aria-label="条文フィルター">
          <div>
            <p className="mb-2 text-xs font-bold text-slate-600">国を選ぶ（最大2か国まで比較可）</p>
            <div className="flex flex-wrap gap-2">
              <button
                type="button"
                aria-pressed={selected.length === 0}
                onClick={() => { setSelected([]); setCountryMessage(''); }}
                className={`cursor-pointer rounded-full border px-3.5 py-1.5 text-xs font-semibold transition ${
                  selected.length === 0
                    ? 'border-slate-900 bg-slate-900 text-white'
                    : 'border-slate-300 bg-slate-50 text-slate-700 hover:bg-slate-100'
                }`}
              >
                すべて
              </button>
              {CONSTITUTIONS_DATA.countries.map(country => {
                const isPressed = selected.includes(country.id);
                const selectedIndex = selected.indexOf(country.id);
                return (
                  <button
                    key={country.id}
                    type="button"
                    data-country={country.id}
                    aria-pressed={isPressed}
                    onClick={() => toggleCountry(country.id)}
                    className={`cursor-pointer rounded-full border px-3.5 py-1.5 text-xs font-semibold transition ${
                      isPressed
                        ? selectedIndex === 1
                          ? 'border-indigo-600 bg-indigo-600 text-white'
                          : 'border-sky-600 bg-sky-600 text-white'
                        : 'border-slate-300 bg-white text-slate-800 hover:bg-slate-50'
                    }`}
                  >
                    {country.name}
                  </button>
                );
              })}
            </div>
            {countryMessage && (
              <p role="status" className="mt-2 text-xs font-semibold text-rose-700">
                {countryMessage}
              </p>
            )}
          </div>

          <div>
            <p className="mb-2 text-xs font-bold text-slate-600">テーマでクイック絞り込み</p>
            <div className="flex flex-wrap gap-1.5">
              <button
                type="button"
                aria-pressed={theme === ''}
                onClick={() => setTheme('')}
                className={`cursor-pointer rounded-md border px-2.5 py-1 text-xs font-semibold transition ${
                  theme === ''
                    ? 'border-indigo-600 bg-indigo-50 text-indigo-700'
                    : 'border-slate-200 bg-white text-slate-600 hover:bg-slate-50'
                }`}
              >
                すべてのテーマ
              </button>
              {themes.map(value => (
                <button
                  key={value}
                  type="button"
                  aria-pressed={theme === value}
                  onClick={() => setTheme(prev => (prev === value ? '' : value))}
                  className={`cursor-pointer rounded-md border px-2.5 py-1 text-xs font-semibold transition ${
                    theme === value
                      ? 'border-indigo-600 bg-indigo-600 text-white'
                      : 'border-slate-200 bg-white text-slate-600 hover:border-indigo-300 hover:text-indigo-700'
                  }`}
                >
                  {value}
                </button>
              ))}
            </div>
          </div>

          <div className="grid gap-3 sm:grid-cols-[1fr_200px_auto] sm:items-end">
            <label className="grid gap-1 text-xs font-bold text-slate-600">
              条文・語句を検索
              <input
                type="search"
                value={search}
                onChange={e => setSearch(e.target.value)}
                placeholder="例：尊厳、equality、自由"
                className="rounded-lg border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900 focus:border-indigo-500 focus:bg-white focus:outline-none"
              />
            </label>
            <label className="grid gap-1 text-xs font-bold text-slate-600">
              テーマ
              <select
                value={theme}
                onChange={e => setTheme(e.target.value)}
                className="rounded-lg border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900 focus:border-indigo-500 focus:bg-white focus:outline-none"
              >
                <option value="">すべてのテーマ</option>
                {themes.map(value => (
                  <option key={value} value={value}>{value}</option>
                ))}
              </select>
            </label>
            <button
              type="button"
              onClick={handleReset}
              className="cursor-pointer rounded-lg border border-slate-300 bg-white px-4 py-2 text-sm font-semibold text-slate-800 hover:bg-slate-50"
            >
              条件をリセット
            </button>
          </div>
        </section>

        <div className="mb-4 flex flex-wrap items-center justify-between gap-3 text-xs text-slate-600">
          <div className="flex flex-wrap items-center gap-3">
            <p role="status" aria-live="polite" className="font-semibold tabular-nums">
              {filtered.length}件の抜粋を表示 / 全{items.length}件
            </p>
            {canCompare && (
              <div role="group" aria-label="表示切替" className="inline-flex overflow-hidden rounded-lg border border-slate-300 bg-white p-0.5">
                <button
                  type="button"
                  aria-pressed={viewMode === 'compare'}
                  onClick={() => setViewMode('compare')}
                  className={`inline-flex cursor-pointer items-center gap-1 rounded-md px-2.5 py-1 text-xs font-semibold transition ${
                    viewMode === 'compare' ? 'bg-slate-900 text-white' : 'text-slate-600 hover:bg-slate-100'
                  }`}
                >
                  <ColumnsIcon className="h-3.5 w-3.5" />
                  並列比較
                </button>
                <button
                  type="button"
                  aria-pressed={viewMode === 'list'}
                  onClick={() => setViewMode('list')}
                  className={`inline-flex cursor-pointer items-center gap-1 rounded-md px-2.5 py-1 text-xs font-semibold transition ${
                    viewMode === 'list' ? 'bg-slate-900 text-white' : 'text-slate-600 hover:bg-slate-100'
                  }`}
                >
                  <LayoutGridIcon className="h-3.5 w-3.5" />
                  カード一覧
                </button>
              </div>
            )}
          </div>
          <p>出典確認日：{CONSTITUTIONS_DATA.verifiedOn}</p>
        </div>

        <section aria-label="条文一覧" className="space-y-5">
          {filtered.length === 0 ? (
            <p className="empty-state rounded-2xl border border-slate-200 bg-white p-8 text-center text-sm text-slate-600">
              条件に合う抜粋はありません。検索語や絞り込みを変えてください。
            </p>
          ) : canCompare && viewMode === 'compare' ? (
            <div className="grid items-start gap-5 lg:grid-cols-2" data-compare-grid="true">
              {selected.map((countryId, colIdx) => {
                const country = CONSTITUTIONS_DATA.countries.find(c => c.id === countryId);
                const colItems = filtered.filter(item => item.country.id === countryId);
                return (
                  <div key={countryId} className="space-y-4">
                    <div className={`rounded-xl border px-4 py-2.5 text-sm font-extrabold text-white ${colIdx === 0 ? 'border-sky-700 bg-sky-600' : 'border-indigo-700 bg-indigo-600'}`}>
                      {country?.name ?? countryId}
                      <span className="ml-2 font-mono text-xs font-semibold opacity-90">
                        {colItems.length}件
                      </span>
                    </div>
                    {colItems.length === 0 ? (
                      <p className="rounded-xl border border-dashed border-slate-300 bg-slate-50 p-6 text-center text-xs text-slate-500">
                        現在の絞り込み条件に一致する抜粋はありません。
                      </p>
                    ) : (
                      colItems.map(item => renderCard(item, true))
                    )}
                  </div>
                );
              })}
            </div>
          ) : (
            filtered.map(item => renderCard(item, false))
          )}
        </section>

        <footer className="mt-10 border-t border-slate-200 pt-5 text-xs text-slate-600">
          <p>
            発音記号の読み方は{' '}
            <ExternalLink
              href="https://www.internationalphoneticassociation.org/content/ipa-chart"
              className="font-semibold text-sky-700 underline underline-offset-2 hover:text-slate-900"
            >
              国際音声学会のIPAチャート ↗
            </ExternalLink>{' '}
            を参照してください。
          </p>
        </footer>
      </main>
    </SiteLayout>
  );
}
