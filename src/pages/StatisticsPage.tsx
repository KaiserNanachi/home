import { useCallback, useEffect, useMemo, useRef, useState, type ChangeEvent } from 'react';
import { ExternalLink } from '@/components/ExternalLink';
import { CheckIcon, ClockIcon, CopyIcon, MenuIcon, SearchIcon } from '@/components/Icons';
import { SiteLayout } from '@/components/SiteLayout';
import { STAT_DATA, type StatQuestion } from '@/data/statistics';
import { AdaptiveStudy, type AdaptiveStudyHandle } from '@/features/adaptive/AdaptiveStudy';
import {
  createStatisticsAdaptiveCourse,
  statisticsAdaptiveEvidence,
  type StatAnswerEntry,
} from '@/features/statistics/adaptiveCourse';
import { generateDrills, type DrillQuestion } from '@/features/statistics/drills';
import { LAB_COMPONENTS } from '@/features/statistics/labs';
import { pct } from '@/features/statistics/math';
import {
  CalcWidget,
  DrillCard,
  InlineBold,
  QuestionCard,
  RichText,
} from '@/features/statistics/StatisticsWidgets';
import { downloadJson, shuffle } from '@/lib/learningUtils';
import { isPlainRecord, readBoundedJsonFile, safeJsonParse } from '@/lib/security';

const STORAGE_KEY = 'statistics-pre1-statlab-v1';
const { M, Q, SOURCES } = STAT_DATA;

interface ExamState {
  ids: string[];
  responses: Record<string, string>;
  flags: Record<string, boolean>;
  end: number;
  scope: '2026' | '2027';
  finished: boolean;
  score?: number;
}

interface StatLabState {
  scope: '2026' | '2027';
  answers: Record<string, StatAnswerEntry>;
  learned: Record<string, boolean>;
  last: string;
  exam: ExamState | null;
}

function validateAnswer(q: StatQuestion, v: string | number): boolean {
  if (q.type === 'mc') return Number(v) === q.a;
  return String(v).trim() !== '' && Number.isFinite(Number(v)) && Math.abs(Number(v) - q.a) <= (q.tol ?? 1e-8);
}

function sanitizeAnswers(raw: unknown): Record<string, StatAnswerEntry> {
  const clean: Record<string, StatAnswerEntry> = {};
  if (!isPlainRecord(raw)) return clean;
  for (const q of Q) {
    const a = raw[q.id];
    if (
      isPlainRecord(a) &&
      typeof a.correct === 'boolean' &&
      typeof a.firstCorrect === 'boolean' &&
      (typeof a.value === 'string' || typeof a.value === 'number') &&
      Number.isFinite(Number(a.value))
    ) {
      clean[q.id] = {
        value: a.value,
        correct: validateAnswer(q, a.value),
        firstCorrect: a.firstCorrect,
        tries: Math.max(1, Number(a.tries) || 1),
        at: typeof a.at === 'string' ? a.at : '',
      };
    }
  }
  return clean;
}

function sanitizeLearned(raw: unknown): Record<string, boolean> {
  const clean: Record<string, boolean> = {};
  if (!isPlainRecord(raw)) return clean;
  for (const m of M) {
    clean[m.id] = raw[m.id] === true;
  }
  return clean;
}

function sanitizeExam(raw: unknown): ExamState | null {
  if (!isPlainRecord(raw)) return null;
  if (
    !Array.isArray(raw.ids) ||
    !raw.ids.every(id => typeof id === 'string' && Q.some(q => q.id === id)) ||
    !isPlainRecord(raw.responses) ||
    !isPlainRecord(raw.flags) ||
    typeof raw.end !== 'number' ||
    !Number.isFinite(raw.end) ||
    (raw.scope !== '2026' && raw.scope !== '2027') ||
    typeof raw.finished !== 'boolean'
  ) {
    return null;
  }
  const responses: Record<string, string> = {};
  for (const [k, v] of Object.entries(raw.responses)) {
    if (typeof v === 'string' || typeof v === 'number') responses[k] = String(v);
  }
  const flags: Record<string, boolean> = {};
  for (const [k, v] of Object.entries(raw.flags)) {
    if (typeof v === 'boolean') flags[k] = v;
  }
  return {
    ids: raw.ids,
    responses,
    flags,
    end: raw.end,
    scope: raw.scope,
    finished: raw.finished,
    score: typeof raw.score === 'number' ? raw.score : undefined,
  };
}

function loadInitialState(): { state: StatLabState; storeAvailable: boolean } {
  const fallback: StatLabState = { scope: '2026', answers: {}, learned: {}, last: 'prob', exam: null };
  try {
    const raw = window.localStorage.getItem(STORAGE_KEY);
    if (!raw) return { state: fallback, storeAvailable: true };
    const parsed = safeJsonParse<unknown>(raw);
    if (!isPlainRecord(parsed)) return { state: fallback, storeAvailable: true };
    const scope = parsed.scope === '2027' ? '2027' : '2026';
    const last = typeof parsed.last === 'string' && M.some(m => m.id === parsed.last) ? parsed.last : 'prob';
    return {
      state: {
        scope,
        answers: sanitizeAnswers(parsed.answers),
        learned: sanitizeLearned(parsed.learned),
        last,
        exam: sanitizeExam(parsed.exam),
      },
      storeAvailable: true,
    };
  } catch {
    return { state: fallback, storeAvailable: false };
  }
}

function readRoute(): { page: string; tab: string } {
  const parts = window.location.hash.replace('#', '').split('/');
  return { page: parts[0] || 'adaptive', tab: parts[1] || 'lesson' };
}

const CRUMB_LABELS: Record<string, string> = {
  adaptive: 'おすすめ学習',
  home: '章一覧・概要',
  practice: '演習室',
  coverage: '範囲対応表・学習記録',
  sources: '出典・利用方法',
};

export function StatisticsPage() {
  const initialLoaded = useMemo(() => loadInitialState(), []);
  const [state, setState] = useState<StatLabState>(initialLoaded.state);
  const [storeAvailable, setStoreAvailable] = useState<boolean>(initialLoaded.storeAvailable);
  const [route, setRoute] = useState<{ page: string; tab: string }>(() => readRoute());
  const [search, setSearch] = useState('');
  const [menuOpen, setMenuOpen] = useState(false);
  const [toast, setToast] = useState('');
  const [copiedFormulaKey, setCopiedFormulaKey] = useState<string | null>(null);
  const toastTimerRef = useRef<number | null>(null);
  const copyTimerRef = useRef<number | null>(null);
  const adaptiveRef = useRef<AdaptiveStudyHandle | null>(null);
  const scopeRef = useRef<'2026' | '2027'>(state.scope);
  scopeRef.current = state.scope;

  // Practice sub-state
  const [practiceMode, setPracticeMode] = useState<'none' | 'random' | 'wrong' | 'drill'>('none');
  const [practiceList, setPracticeList] = useState<StatQuestion[]>([]);
  const [drills, setDrills] = useState<DrillQuestion[]>([]);
  const [examIndex, setExamIndex] = useState(0);
  const [remainingSec, setRemainingSec] = useState(0);
  const [openSections, setOpenSections] = useState<Record<string, boolean>>({});
  const [courseVersion, setCourseVersion] = useState(0);

  const course = useMemo(
    () => createStatisticsAdaptiveCourse(M, Q, () => scopeRef.current, initialLoaded.state.answers),
    [initialLoaded.state.answers]
  );

  const notify = useCallback((msg: string) => {
    setToast(msg);
    if (toastTimerRef.current) window.clearTimeout(toastTimerRef.current);
    toastTimerRef.current = window.setTimeout(() => setToast(''), 3500);
  }, []);

  const copyFormula = useCallback(async (key: string, formula: string) => {
    try {
      await navigator.clipboard.writeText(formula);
      setCopiedFormulaKey(key);
      if (copyTimerRef.current) window.clearTimeout(copyTimerRef.current);
      copyTimerRef.current = window.setTimeout(() => setCopiedFormulaKey(null), 2000);
    } catch {
      notify('クリップボードへコピーできませんでした。');
    }
  }, [notify]);

  useEffect(() => {
    return () => {
      if (toastTimerRef.current) window.clearTimeout(toastTimerRef.current);
      if (copyTimerRef.current) window.clearTimeout(copyTimerRef.current);
    };
  }, []);

  const persistState = useCallback((next: StatLabState) => {
    try {
      window.localStorage.setItem(STORAGE_KEY, JSON.stringify(next));
      setStoreAvailable(true);
    } catch {
      setStoreAvailable(false);
    }
  }, []);

  const updateState = useCallback(
    (updater: (prev: StatLabState) => StatLabState) => {
      setState(prev => {
        const next = updater(prev);
        persistState(next);
        return next;
      });
    },
    [persistState]
  );

  const go = useCallback((page: string, tab?: string) => {
    const target = `#${page}${tab ? `/${tab}` : ''}`;
    if (window.location.hash === target) {
      setRoute(readRoute());
    } else {
      window.location.hash = target;
    }
    setMenuOpen(false);
  }, []);

  useEffect(() => {
    const onHash = () => {
      setRoute(readRoute());
      setMenuOpen(false);
      window.scrollTo(0, 0);
    };
    window.addEventListener('hashchange', onHash);
    return () => window.removeEventListener('hashchange', onHash);
  }, []);

  const eligibleM = useMemo(
    () => M.filter(m => m.scope !== 'new' || state.scope === '2027'),
    [state.scope]
  );
  const eligibleQ = useMemo(
    () => Q.filter(q => eligibleM.some(m => m.id === q.m)),
    [eligibleM]
  );
  const answered = useMemo(
    () => eligibleQ.filter(q => Boolean(state.answers[q.id])),
    [eligibleQ, state.answers]
  );
  const wrong = useMemo(
    () => eligibleQ.filter(q => state.answers[q.id] && !state.answers[q.id]!.correct),
    [eligibleQ, state.answers]
  );
  const correct = useMemo(
    () => answered.filter(q => state.answers[q.id]!.correct),
    [answered, state.answers]
  );
  const getM = useCallback((id: string) => M.find(m => m.id === id), []);

  // Redirect away from 2027-only chapters if scope reverts to 2026
  useEffect(() => {
    if (getM(route.page)?.scope === 'new' && state.scope === '2026') {
      go('coverage');
    }
  }, [route.page, state.scope, getM, go]);

  // Remember last visited chapter
  useEffect(() => {
    const ch = getM(route.page);
    if (ch && ch.id !== state.last) {
      updateState(prev => ({ ...prev, last: ch.id }));
    }
  }, [route.page, getM, state.last, updateState]);

  const recordAnswer = useCallback(
    (q: StatQuestion, value: string | number) => {
      const ok = validateAnswer(q, value);
      let entry!: StatAnswerEntry;
      updateState(prev => {
        const old = prev.answers[q.id];
        entry = {
          value,
          correct: ok,
          firstCorrect: old ? old.firstCorrect : ok,
          tries: (old?.tries ?? 0) + 1,
          at: new Date().toISOString(),
        };
        return {
          ...prev,
          answers: { ...prev.answers, [q.id]: entry },
        };
      });
      adaptiveRef.current?.recordLegacy(statisticsAdaptiveEvidence(q, entry));
    },
    [updateState]
  );

  const finishExam = useCallback(
    (expired = false) => {
      updateState(prev => {
        const ex = prev.exam;
        if (!ex || ex.finished) return prev;
        let count = 0;
        const nextAnswers = { ...prev.answers };
        const newEvidence: StatAnswerEntry[] = [];
        for (const id of ex.ids) {
          const q = Q.find(item => item.id === id);
          const v = ex.responses[id];
          if (q && v !== undefined && v !== '') {
            const ok = validateAnswer(q, v);
            const old = nextAnswers[q.id];
            const entry: StatAnswerEntry = {
              value: v,
              correct: ok,
              firstCorrect: old ? old.firstCorrect : ok,
              tries: (old?.tries ?? 0) + 1,
              at: new Date().toISOString(),
            };
            nextAnswers[q.id] = entry;
            newEvidence.push(entry);
            adaptiveRef.current?.recordLegacy(statisticsAdaptiveEvidence(q, entry));
            if (ok) count++;
          }
        }
        return {
          ...prev,
          answers: nextAnswers,
          exam: { ...ex, finished: true, score: count },
        };
      });
      if (expired) notify('制限時間に達したため採点しました。');
    },
    [updateState, notify]
  );

  // Exam timer tick
  const activeExam = route.page === 'practice' && state.exam && !state.exam.finished ? state.exam : null;
  useEffect(() => {
    if (!activeExam) return;
    const tick = () => {
      const remain = Math.max(0, activeExam.end - Date.now());
      setRemainingSec(Math.ceil(remain / 1000));
      if (remain <= 0) finishExam(true);
    };
    tick();
    const id = window.setInterval(tick, 1000);
    return () => window.clearInterval(id);
  }, [activeExam, finishExam]);

  const stratifiedExamIds = (): string[] => {
    const byChapter = new Map<string, StatQuestion[]>();
    for (const m of eligibleM) {
      const qs = shuffle(Q.filter(q => q.m === m.id));
      if (qs.length) byChapter.set(m.id, qs);
    }
    const picked: string[] = [];
    for (const qs of byChapter.values()) {
      if (picked.length < 25) picked.push(qs.shift()!.id);
    }
    const rest = shuffle([...byChapter.values()].flat().map(q => q.id));
    while (picked.length < 25 && rest.length) picked.push(rest.shift()!);
    return shuffle(picked);
  };

  const handleImport = async (event: ChangeEvent<HTMLInputElement>) => {
    const file = event.target.files?.[0];
    event.target.value = '';
    if (!file) return;
    try {
      const parsed = await readBoundedJsonFile(file);
      if (
        !isPlainRecord(parsed) ||
        parsed.format !== 'statlab-v1' ||
        (parsed.scope !== '2026' && parsed.scope !== '2027') ||
        !isPlainRecord(parsed.answers) ||
        !isPlainRecord(parsed.learned)
      ) {
        throw new Error('format');
      }
      const cleanAnswers = sanitizeAnswers(parsed.answers);
      const cleanLearned = sanitizeLearned(parsed.learned);
      const nextState: StatLabState = {
        scope: parsed.scope,
        answers: cleanAnswers,
        learned: cleanLearned,
        last: typeof parsed.last === 'string' && getM(parsed.last) ? parsed.last : 'prob',
        exam: null,
      };
      setState(nextState);
      persistState(nextState);
      Q.forEach(q => {
        const entry = statisticsAdaptiveEvidence(q, cleanAnswers[q.id]);
        if (entry) adaptiveRef.current?.recordLegacy(entry);
      });
      setCourseVersion(v => v + 1);
      notify('学習記録を読み込みました。');
    } catch {
      notify('この教材から出力した学習記録JSON（5MB以下）を選択してください。');
    }
  };

  const currentChapter = getM(route.page);
  const crumb = currentChapter
    ? `${currentChapter.group} / ${currentChapter.title}`
    : (CRUMB_LABELS[route.page] ?? '章一覧・概要');

  const query = search.trim().toLowerCase();
  const navGroups: Array<{ group: string; chapters: typeof eligibleM }> = [];
  for (const m of eligibleM) {
    if (query && !`${m.title} ${m.terms}`.toLowerCase().includes(query)) continue;
    const lastGrp = navGroups[navGroups.length - 1];
    if (lastGrp && lastGrp.group === m.group) lastGrp.chapters.push(m);
    else navGroups.push({ group: m.group, chapters: [m] });
  }

  const progressPct = eligibleQ.length ? (answered.length / eligibleQ.length) * 100 : 0;

  return (
    <SiteLayout basePrefix="../" currentHref="learning/statistics-pre1-interactive.html" skipTargetId="stat-content">
      <div className="mx-auto flex max-w-[1440px]">
        {/* Mobile backdrop */}
        {menuOpen && (
          <div
            onClick={() => setMenuOpen(false)}
            className="stat-backdrop fixed inset-0 z-30 bg-ink/40 lg:hidden"
          />
        )}

        {/* Sidebar */}
        <aside
          aria-label="学習ナビゲーション"
          className={`stat-sidebar fixed top-[60px] bottom-0 left-0 z-40 flex w-[284px] flex-col overflow-y-auto border-r border-slate-800 bg-slate-900 p-4 text-slate-100 transition-transform lg:sticky lg:h-[calc(100vh-60px)] lg:translate-x-0 ${
            menuOpen ? 'translate-x-0' : '-translate-x-full'
          }`}
        >
          <div className="mb-4 border-b border-slate-800 pb-3">
            <div className="flex items-center gap-2 text-lg font-extrabold tracking-tight text-white">
              <span>Stat Lab</span>
              <span className="rounded-full border border-indigo-400/30 bg-indigo-500/20 px-2 py-0.5 text-[10px] font-bold text-indigo-300">
                準1級
              </span>
            </div>
            <p className="mt-1 text-xs text-slate-400">理解する。動かす。確かめる。</p>
          </div>

          <div className="mb-4 space-y-2.5">
            <div>
              <label className="mb-1 block text-[11px] font-semibold text-slate-400" htmlFor="scope">
                受験日の出題範囲
              </label>
              <select
                id="scope"
                value={state.scope}
                onChange={e => {
                  if (state.exam && !state.exam.finished) {
                    notify('時間制限演習中は範囲を切り替えられません。');
                    return;
                  }
                  const nextScope = e.target.value === '2027' ? '2027' : '2026';
                  scopeRef.current = nextScope;
                  updateState(prev => ({ ...prev, scope: nextScope }));
                  setCourseVersion(v => v + 1);
                }}
                className="w-full rounded-lg border border-slate-700 bg-slate-800 px-2.5 py-1.5 text-xs font-medium text-slate-100 focus:border-indigo-400 focus:outline-none"
              >
                <option value="2026">2026年12月31日まで</option>
                <option value="2027">2027年1月1日から</option>
              </select>
            </div>

            <div className="relative">
              <label htmlFor="stat-search" className="sr-only">章・用語を検索</label>
              <SearchIcon className="pointer-events-none absolute top-1/2 left-2.5 h-3.5 w-3.5 -translate-y-1/2 text-slate-400" />
              <input
                id="stat-search"
                type="search"
                placeholder="章・用語を検索"
                value={search}
                onChange={e => setSearch(e.target.value)}
                className="w-full rounded-lg border border-slate-700 bg-slate-800 py-1.5 pr-2.5 pl-8 text-xs text-slate-100 placeholder:text-slate-400 focus:border-indigo-400 focus:outline-none"
              />
            </div>
          </div>

          <nav className="flex-1 space-y-0.5 text-xs">
            {[
              ['adaptive', '◇', 'おすすめ学習'],
              ['home', '⌂', '章一覧・概要'],
              ['practice', '✎', '演習室・誤答復習'],
              ['coverage', '≡', '範囲対応表・学習記録'],
            ].map(([id, icon, label]) => (
              <button
                key={id}
                type="button"
                onClick={() => go(id!)}
                className={`flex w-full cursor-pointer items-center gap-2 rounded-lg px-2.5 py-2 text-left font-semibold transition ${
                  route.page === id
                    ? 'bg-indigo-600 text-white shadow-sm'
                    : 'text-slate-300 hover:bg-slate-800 hover:text-white'
                }`}
              >
                <span className="w-4 text-center opacity-80">{icon}</span>
                <span>{label}</span>
              </button>
            ))}

            {navGroups.map(grp => (
              <div key={grp.group} className="pt-3.5">
                <div className="px-2.5 pb-1 text-[10px] font-bold uppercase tracking-[0.12em] text-slate-400">
                  {grp.group}
                </div>
                {grp.chapters.map(m => {
                  const active = route.page === m.id;
                  return (
                    <button
                      key={m.id}
                      type="button"
                      onClick={() => go(m.id)}
                      className={`flex w-full cursor-pointer items-center gap-2 rounded-lg px-2.5 py-1.5 text-left transition ${
                        active
                          ? 'bg-indigo-600 font-bold text-white shadow-sm'
                          : 'text-slate-300 hover:bg-slate-800 hover:text-white'
                      }`}
                    >
                      <span className={`w-5 font-mono text-[10px] tabular-nums ${active ? 'text-indigo-200' : 'text-slate-500'}`}>
                        {String(M.indexOf(m) + 1).padStart(2, '0')}
                      </span>
                      <span className="flex-1 truncate">{m.title}</span>
                      {state.learned[m.id] && (
                        <CheckIcon className={`h-3.5 w-3.5 shrink-0 ${active ? 'text-white' : 'text-emerald-400'}`} />
                      )}
                    </button>
                  );
                })}
              </div>
            ))}

            <div className="pt-3.5">
              <div className="px-2.5 pb-1 text-[10px] font-bold uppercase tracking-[0.12em] text-slate-400">資料</div>
              <button
                type="button"
                onClick={() => go('sources')}
                className={`flex w-full cursor-pointer items-center gap-2 rounded-lg px-2.5 py-1.5 text-left transition ${
                  route.page === 'sources'
                    ? 'bg-indigo-600 font-bold text-white shadow-sm'
                    : 'text-slate-300 hover:bg-slate-800 hover:text-white'
                }`}
              >
                <span className="w-4 text-center opacity-80">↗</span>
                <span>出典・利用方法</span>
              </button>
            </div>
          </nav>

          <div className="mt-4 border-t border-slate-800 pt-3 text-xs">
            <div className="flex justify-between font-semibold text-slate-300">
              <span>全体の進捗</span>
              <span className="font-mono tabular-nums text-white">{answered.length} / {eligibleQ.length}</span>
            </div>
            <div className="mt-1.5 h-2 overflow-hidden rounded-full bg-slate-800">
              <div
                className={`h-full rounded-full transition-all ${progressPct >= 100 ? 'bg-emerald-500' : 'bg-indigo-500'}`}
                style={{ width: `${progressPct}%` }}
              />
            </div>
            <div className="mt-1.5 flex justify-between text-[11px] text-slate-400">
              <span>理解チェック</span>
              <span className="font-mono tabular-nums">
                {eligibleM.filter(m => state.learned[m.id]).length} / {eligibleM.length}章
              </span>
            </div>
          </div>
        </aside>

        {/* Main area */}
        <div className="min-w-0 flex-1">
          <div className="stat-topbar flex items-center justify-between gap-3 border-b border-slate-200 bg-white/95 px-5 py-3 backdrop-blur">
            <div className="flex min-w-0 items-center gap-3">
              <button
                type="button"
                aria-expanded={menuOpen}
                onClick={() => setMenuOpen(o => !o)}
                className="inline-flex cursor-pointer items-center gap-1.5 rounded-lg border border-slate-300 bg-white px-2.5 py-1 text-xs font-semibold text-slate-800 lg:hidden"
              >
                <MenuIcon className="h-3.5 w-3.5" />
                メニュー
              </button>
              <span className="truncate text-xs font-semibold text-slate-600">{crumb}</span>
            </div>
            <button
              type="button"
              onClick={() => window.print()}
              className="no-print cursor-pointer rounded-lg border border-slate-300 bg-white px-3 py-1 text-xs font-semibold text-slate-700 hover:bg-slate-50"
            >
              印刷
            </button>
          </div>

          <main id="stat-content" className="mx-auto max-w-[980px] px-[clamp(18px,4vw,40px)] py-8">
            <div hidden={route.page !== 'adaptive'}>
              <AdaptiveStudy ref={adaptiveRef} course={course} version={courseVersion} />
            </div>

            {route.page === 'home' && (
              <div className="space-y-6">
                <div className="grid gap-6 rounded-2xl border border-slate-800 bg-slate-950 p-6 text-white shadow-sm md:grid-cols-[1.2fr_1fr] md:items-center">
                  <div>
                    <p className="text-xs font-bold uppercase tracking-[0.12em] text-indigo-300">統計検定準1級 / 章一覧・概要</p>
                    <h1 className="mt-1.5 text-3xl font-extrabold tracking-tight text-white">数式を、動かして理解する。</h1>
                    <p className="mt-2.5 text-sm leading-relaxed text-slate-300">
                      統計検定準1級の主要分野を、解説・実験・演習でつなぐ学習ノート。条件を変え、結果を読み、手法を選ぶ理由まで確かめます。
                    </p>
                    <button
                      type="button"
                      onClick={() => go(eligibleM.some(m => m.id === state.last) ? state.last : 'prob')}
                      className="mt-4 cursor-pointer rounded-lg bg-indigo-600 px-5 py-2.5 text-sm font-semibold text-white transition hover:bg-indigo-500"
                    >
                      {state.last === 'prob' ? '学習を始める →' : '前回の章から続ける →'}
                    </button>
                  </div>
                  <svg viewBox="0 0 420 220" role="img" aria-label="母分布と標本平均の分布をイメージした曲線" className="w-full rounded-xl bg-slate-900/90 p-2">
                    <path d="M25 188H402" stroke="#334155" />
                    <path d="M28 185C66 182 80 136 126 89S227 123 261 162S338 185 395 187" fill="none" stroke="#38bdf8" strokeWidth="2.6" />
                    <path d="M30 188C138 188 149 187 169 168S195 53 215 33S244 110 268 167S313 187 392 188" fill="none" stroke="#818cf8" strokeWidth="2.8" />
                    <line x1="215" y1="22" x2="215" y2="189" stroke="#64748b" strokeDasharray="4 5" />
                    <text x="215" y="16" fill="#f8fafc" fontSize="13" textAnchor="middle">μ</text>
                    <text x="72" y="74" fill="#38bdf8" fontSize="12">元の分布</text>
                    <text x="272" y="64" fill="#a5b4fc" fontSize="12">標本平均</text>
                    <text x="26" y="210" fill="#94a3b8" fontSize="11">概念図（縮尺は模式的）</text>
                  </svg>
                </div>

                <div className="grid grid-cols-3 gap-3">
                  {([
                    [String(eligibleM.length), '学習分野', 'border-t-slate-500', 'text-slate-900'],
                    [String(eligibleQ.length), '独自作成の確認問題', 'border-t-sky-500', 'text-sky-700'],
                    [String(answered.length), '解答済みの問題', 'border-t-indigo-600', 'text-indigo-700'],
                  ] as const).map(([val, label, borderTone, textTone]) => (
                    <div key={label} className={`rounded-xl border border-slate-200 border-t-4 bg-white p-4 text-center shadow-sm ${borderTone}`}>
                      <strong className={`block font-mono text-2xl font-extrabold tabular-nums ${textTone}`}>{val}</strong>
                      <span className="text-xs font-medium text-slate-600">{label}</span>
                    </div>
                  ))}
                </div>

                <section aria-label="章別マスタリー・ヒートマップ" className="rounded-2xl border border-slate-200 bg-white p-5 shadow-sm">
                  <div className="flex flex-wrap items-center justify-between gap-2">
                    <div>
                      <h2 className="text-base font-extrabold text-slate-900">章別マスタリー・ヒートマップ</h2>
                      <p className="mt-0.5 text-xs text-slate-500">各章をクリックすると解説ページへ移動します（表示範囲：{eligibleM.length}章）</p>
                    </div>
                    <div className="flex flex-wrap items-center gap-3 text-[11px] font-semibold text-slate-600">
                      <span className="inline-flex items-center gap-1"><span className="h-2.5 w-2.5 rounded-sm border border-slate-300 bg-slate-100" />未着手</span>
                      <span className="inline-flex items-center gap-1"><span className="h-2.5 w-2.5 rounded-sm border border-sky-300 bg-sky-100" />学習中</span>
                      <span className="inline-flex items-center gap-1"><span className="h-2.5 w-2.5 rounded-sm border border-indigo-300 bg-indigo-100" />全3問解答</span>
                      <span className="inline-flex items-center gap-1"><span className="h-2.5 w-2.5 rounded-sm border border-emerald-400 bg-emerald-100" />理解確認済</span>
                    </div>
                  </div>
                  <div className="mt-4 grid grid-cols-2 gap-2 sm:grid-cols-3 md:grid-cols-4 lg:grid-cols-5">
                    {eligibleM.map(m => {
                      const chapterQs = Q.filter(q => q.m === m.id);
                      const answeredCount = chapterQs.filter(q => Boolean(state.answers[q.id])).length;
                      const isLearned = Boolean(state.learned[m.id]);
                      const num = String(M.indexOf(m) + 1).padStart(2, '0');
                      const tileTone = isLearned
                        ? 'border-emerald-300 bg-emerald-50 text-emerald-950 hover:border-emerald-500'
                        : chapterQs.length > 0 && answeredCount >= chapterQs.length
                          ? 'border-indigo-300 bg-indigo-50 text-indigo-950 hover:border-indigo-500'
                          : answeredCount > 0
                            ? 'border-sky-300 bg-sky-50 text-sky-950 hover:border-sky-500'
                            : 'border-slate-200 bg-slate-50 text-slate-700 hover:border-slate-400';
                      return (
                        <button
                          key={m.id}
                          type="button"
                          data-heatmap-chapter={m.id}
                          onClick={() => go(m.id, 'lesson')}
                          className={`flex cursor-pointer flex-col rounded-xl border p-2.5 text-left transition ${tileTone}`}
                        >
                          <div className="flex items-center justify-between gap-1">
                            <span className="font-mono text-[10px] font-bold tabular-nums opacity-70">{num}</span>
                            {isLearned ? (
                              <span className="inline-flex items-center gap-0.5 rounded bg-emerald-600 px-1 py-0.5 text-[9px] font-bold text-white">
                                <CheckIcon className="h-2.5 w-2.5" />
                                済
                              </span>
                            ) : (
                              <span className="font-mono text-[10px] font-semibold tabular-nums opacity-80">
                                {answeredCount}/{chapterQs.length}
                              </span>
                            )}
                          </div>
                          <span className="mt-1 truncate text-xs font-bold">{m.title}</span>
                        </button>
                      );
                    })}
                  </div>
                </section>

                <div className="rounded-xl border border-amber-300/60 bg-amber-50 p-4 text-sm text-slate-900">
                  <strong className="text-amber-800">
                    {state.scope === '2026' ? '現行範囲を表示中' : '2027年改訂範囲を表示中'}
                  </strong>
                  <p className="mt-1 text-xs leading-relaxed text-slate-700">
                    {state.scope === '2026'
                      ? '2027年1月1日から追加される因果推論は、左上の範囲切替で表示できます。'
                      : '因果推論の章と、既存分野の用語の整理に対応した補足も読めます。'}
                    公式の範囲・試験概要は2026年10月11日に確認。教材の学習構成・例題・生成データは独自作成です。
                  </p>
                </div>

                <section>
                  <h2 className="text-xl font-bold text-ink">学習マップ</h2>
                  <p className="mt-1 text-xs text-muted">主要な考え方を解説。周辺手法は要点を比較し、詳細は公式教材へつなぎます。</p>
                  <div className="mt-4 grid gap-3 sm:grid-cols-2 lg:grid-cols-3">
                    {eligibleM.map((m, i) => (
                      <button
                        key={m.id}
                        type="button"
                        onClick={() => go(m.id)}
                        className="course-card flex cursor-pointer flex-col rounded-xl border border-border bg-surface p-4 text-left shadow-sm transition hover:border-accent hover:bg-accent-soft/30"
                      >
                        <span className="font-mono text-xs font-bold text-accent">
                          {String(i + 1).padStart(2, '0')}
                        </span>
                        <h3 className="mt-1 text-base font-bold text-ink">{m.title}</h3>
                        <p className="mt-1 flex-1 text-xs leading-relaxed text-muted">{m.lead}</p>
                        <span className="mt-2 text-[11px] font-semibold text-muted">
                          {state.learned[m.id] ? '✓ 理解確認済み' : '解説・実験・3問'}
                          {m.scope === 'new' ? ' / 2027追加' : ''}
                        </span>
                      </button>
                    ))}
                  </div>
                </section>

                <div className="rounded-xl border border-border bg-surface p-5 shadow-sm">
                  <h3 className="text-base font-bold text-ink">独自演習の使い方</h3>
                  <p className="mt-1 text-xs text-muted">
                    章別演習と10問練習は即時解説付き。25問の時間制限演習は90分で、提出後に解説を表示します。各問を等配点で集計するため、公式試験の得点や合格見込みには換算しません。
                  </p>
                  <button
                    type="button"
                    onClick={() => go('practice')}
                    className="mt-3 cursor-pointer rounded-lg bg-accent px-4 py-2 text-sm font-semibold text-white"
                  >
                    演習室を開く
                  </button>
                </div>
              </div>
            )}

            {currentChapter && (() => {
              const sections = currentChapter.sections.filter(s => s[3] !== 'new' || state.scope === '2027');
              const idx = M.indexOf(currentChapter) + 1;
              const nextChapter = eligibleM[Math.min(eligibleM.indexOf(currentChapter) + 1, eligibleM.length - 1)]!;
              const MainLab = LAB_COMPONENTS[currentChapter.lab];
              const ExtraLab = currentChapter.extraLab ? LAB_COMPONENTS[currentChapter.extraLab] : undefined;
              const chapterTab = route.tab === 'lab' || route.tab === 'quiz' ? route.tab : 'lesson';

              return (
                <div className="space-y-5">
                  <div>
                    <p className="text-xs font-bold uppercase tracking-[0.12em] text-accent">
                      Chapter {String(idx).padStart(2, '0')} / {currentChapter.group}
                    </p>
                    <h1 className="mt-1 text-3xl font-extrabold tracking-tight text-ink">{currentChapter.title}</h1>
                    <p className="mt-2 text-sm text-muted">{currentChapter.lead}</p>
                    <div className="mt-3 flex flex-wrap gap-2">
                      <span className="rounded-full bg-subtle px-3 py-0.5 text-xs font-semibold text-muted">
                        {currentChapter.scope === 'new' ? '2027年からの追加' : '現行・改訂に共通'}
                      </span>
                      <span className="rounded-full bg-subtle px-3 py-0.5 text-xs font-semibold text-muted">
                        確認問題 3問
                      </span>
                    </div>
                  </div>

                  <div className="rounded-xl border border-accent/30 bg-accent-soft/60 px-4 py-3 text-sm">
                    <strong className="text-accent">到達目標</strong>
                    <p className="mt-1 text-ink">{currentChapter.goal}</p>
                  </div>

                  <div role="tablist" className="flex flex-wrap gap-2 border-b border-border pb-3">
                    {([
                      ['lesson', '理解する'],
                      ['lab', '動かす'],
                      ['quiz', '確かめる'],
                    ] as const).map(([t, label]) => (
                      <button
                        key={t}
                        type="button"
                        role="tab"
                        aria-selected={chapterTab === t}
                        onClick={() => go(currentChapter.id, t)}
                        className={`cursor-pointer rounded-full border px-4 py-1.5 text-sm font-semibold transition ${
                          chapterTab === t
                            ? 'border-accent bg-accent text-white'
                            : 'border-border-strong bg-surface text-ink hover:bg-subtle'
                        }`}
                      >
                        {label}
                      </button>
                    ))}
                  </div>

                  {chapterTab === 'lesson' && (
                    <div className="space-y-4">
                      <div className="flex flex-wrap items-center justify-between gap-2 text-xs text-muted">
                        <span>各トピックをクリックして開閉できます</span>
                        <div className="flex gap-2">
                          <button
                            type="button"
                            onClick={() => {
                              const next: Record<string, boolean> = {};
                              sections.forEach((_, j) => { next[`${currentChapter.id}-${j}`] = true; });
                              setOpenSections(prev => ({ ...prev, ...next }));
                            }}
                            className="cursor-pointer rounded border border-border-strong bg-surface px-2.5 py-1 font-semibold text-ink hover:bg-subtle"
                          >
                            すべて開く
                          </button>
                          <button
                            type="button"
                            onClick={() => {
                              const next: Record<string, boolean> = {};
                              sections.forEach((_, j) => { next[`${currentChapter.id}-${j}`] = false; });
                              setOpenSections(prev => ({ ...prev, ...next }));
                            }}
                            className="cursor-pointer rounded border border-border-strong bg-surface px-2.5 py-1 font-semibold text-ink hover:bg-subtle"
                          >
                            すべて閉じる
                          </button>
                        </div>
                      </div>

                      {sections.map((s, j) => {
                        const key = `${currentChapter.id}-${j}`;
                        const isOpen = openSections[key] ?? j < 2;
                        return (
                          <details
                            key={key}
                            open={isOpen}
                            onToggle={e => {
                              const openVal = (e.target as HTMLDetailsElement).open;
                              setOpenSections(prev => ({ ...prev, [key]: openVal }));
                            }}
                            className="lesson-section rounded-xl border border-border bg-surface p-4 shadow-sm"
                          >
                            <summary className="cursor-pointer text-base font-bold text-ink">{s[0]}</summary>
                            <div className="mt-3 space-y-3">
                              <RichText text={s[1]} />
                              <div className="relative rounded-lg border border-slate-200 bg-slate-50 px-12 py-3 text-center font-mono text-sm font-semibold text-slate-900">
                                <span>{s[2]}</span>
                                <button
                                  type="button"
                                  aria-label="数式をコピー"
                                  onClick={() => void copyFormula(key, s[2])}
                                  className="absolute top-2 right-2 inline-flex cursor-pointer items-center gap-1 rounded-md border border-slate-300 bg-white px-2 py-1 font-sans text-[11px] font-semibold text-slate-600 transition hover:border-indigo-300 hover:text-indigo-700"
                                >
                                  {copiedFormulaKey === key ? (
                                    <>
                                      <CheckIcon className="h-3 w-3 text-emerald-600" />
                                      <span className="text-emerald-700">コピー済み</span>
                                    </>
                                  ) : (
                                    <>
                                      <CopyIcon className="h-3 w-3" />
                                      <span>コピー</span>
                                    </>
                                  )}
                                </button>
                              </div>
                              {s[4] && (
                                <div className="rounded-lg bg-blue-soft px-3.5 py-2.5 text-xs leading-relaxed text-ink">
                                  <strong>式の読み方：</strong>
                                  <InlineBold text={s[4]} />
                                </div>
                              )}
                            </div>
                          </details>
                        );
                      })}

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-2">
                        <h3 className="text-base font-bold text-ink">数値で確かめる</h3>
                        <RichText text={currentChapter.example} />
                      </div>

                      <div className="rounded-xl border border-warm/40 bg-warm-soft p-5 space-y-2">
                        <strong className="text-sm font-bold text-warm">解釈で確認すること（よくある落とし穴）</strong>
                        <RichText text={currentChapter.pitfall} />
                      </div>

                      <button
                        type="button"
                        onClick={() => go(currentChapter.id, 'lab')}
                        className="cursor-pointer rounded-lg bg-accent px-5 py-2.5 text-sm font-semibold text-white"
                      >
                        パラメータを動かす →
                      </button>
                    </div>
                  )}

                  {chapterTab === 'lab' && (
                    <div className="space-y-5">
                      {MainLab && <MainLab />}
                      {ExtraLab && <ExtraLab />}
                    </div>
                  )}

                  {chapterTab === 'quiz' && (
                    <div>
                      <p className="mb-3 text-xs text-muted">
                        5肢選択・数値入力の独自問題です。数値は指定の単位・丸めで入力してください。最初の解答と最新の解答を別に記録します。
                      </p>
                      {Q.filter(q => q.m === currentChapter.id).map(q => (
                        <QuestionCard
                          key={q.id}
                          question={q}
                          saved={state.answers[q.id]}
                          validateAnswer={validateAnswer}
                          onSubmitAnswer={recordAnswer}
                          onNotify={notify}
                        />
                      ))}
                    </div>
                  )}

                  <div className="flex flex-wrap items-center justify-between gap-3 border-t border-border pt-4">
                    <label className="flex items-center gap-2 text-sm font-medium text-ink">
                      <input
                        type="checkbox"
                        checked={Boolean(state.learned[currentChapter.id])}
                        onChange={e => {
                          const checked = e.target.checked;
                          updateState(prev => ({
                            ...prev,
                            learned: { ...prev.learned, [currentChapter.id]: checked },
                          }));
                        }}
                        className="h-4 w-4 accent-accent"
                      />
                      仮定と結論を自分で説明できた
                    </label>
                    <button
                      type="button"
                      onClick={() => go(nextChapter.id)}
                      className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink hover:bg-subtle"
                    >
                      次の章 →
                    </button>
                  </div>

                  <p className="flex flex-wrap gap-x-3 gap-y-1 text-xs text-muted">
                    <span>範囲・参考：</span>
                    {currentChapter.source.map(id => {
                      const s = SOURCES.find(entry => entry.id === id);
                      if (!s) return null;
                      const label = id === 'old' ? '現行範囲' : id === 'new' ? '改訂範囲' : s.name.split('｜')[0];
                      return (
                        <ExternalLink key={id} href={s.url} className="text-blue underline underline-offset-2">
                          {label}
                        </ExternalLink>
                      );
                    })}
                    <a href="#sources" className="text-blue underline underline-offset-2">引用と補足</a>
                  </p>
                </div>
              );
            })()}

            {route.page === 'practice' && (
              <>
                {state.exam && !state.exam.finished ? (() => {
                  const ex = state.exam;
                  const safeIdx = Math.min(examIndex, ex.ids.length - 1);
                  const q = Q.find(entry => entry.id === ex.ids[safeIdx])!;
                  const response = ex.responses[q.id] ?? '';
                  const timerText = `${String(Math.floor(remainingSec / 60)).padStart(2, '0')}:${String(remainingSec % 60).padStart(2, '0')}`;
                  const timerTone =
                    remainingSec < 180
                      ? 'border-rose-300 bg-rose-50 text-rose-700'
                      : remainingSec < 600
                        ? 'border-amber-300 bg-amber-50 text-amber-800'
                        : 'border-emerald-300 bg-emerald-50 text-emerald-800';

                  return (
                    <div className="space-y-4">
                      <div className="flex flex-wrap items-center justify-between gap-3">
                        <div>
                          <p className="text-xs font-bold uppercase tracking-[0.12em] text-indigo-600">Timed practice / original questions</p>
                          <h1 className="text-2xl font-extrabold text-slate-900">時間制限演習</h1>
                        </div>
                        <span
                          role="timer"
                          className={`inline-flex items-center gap-1.5 rounded-lg border px-4 py-2 font-mono text-lg font-extrabold tabular-nums ${timerTone}`}
                        >
                          <ClockIcon className="h-4 w-4" />
                          {timerText}
                        </span>
                      </div>
                      <p className="text-xs text-muted">
                        25問・90分。{ex.scope === '2026' ? '現行' : '2027改訂'}範囲（全分野バランス抽出）。解説は提出後に表示します。
                      </p>

                      <CalcWidget />

                      <div className="flex flex-wrap gap-1.5">
                        {ex.ids.map((id, i) => {
                          const isCurrent = i === safeIdx;
                          const isAnswered = ex.responses[id] !== undefined && ex.responses[id] !== '';
                          const isFlagged = Boolean(ex.flags[id]);
                          return (
                            <button
                              key={id}
                              type="button"
                              data-exam-index={i}
                              aria-label={`問題${i + 1}${isAnswered ? '、解答済み' : ''}${isFlagged ? '、見直し' : ''}`}
                              onClick={() => setExamIndex(i)}
                              className={`h-8 w-8 cursor-pointer rounded-md border text-xs font-bold transition ${
                                isCurrent
                                  ? 'border-accent bg-accent text-white'
                                  : isFlagged
                                    ? 'border-warm bg-warm-soft text-warm'
                                    : isAnswered
                                      ? 'border-accent/50 bg-accent-soft text-accent'
                                      : 'border-border-strong bg-surface text-muted'
                              }`}
                            >
                              {i + 1}
                            </button>
                          );
                        })}
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-4">
                        <div className="flex justify-between text-xs font-semibold text-muted">
                          <span>問題 {safeIdx + 1} / 25</span>
                          <span>{q.type === 'mc' ? '5肢選択' : '数値入力'}</span>
                        </div>
                        <div className="text-sm font-medium leading-relaxed text-ink whitespace-pre-line">{q.t}</div>

                        {q.type === 'mc' ? (
                          <div className="grid gap-2">
                            {(q.o ?? []).map((o, i) => (
                              <label key={i} className="flex cursor-pointer items-start gap-2.5 rounded-lg border border-border-strong bg-paper px-3.5 py-2 text-sm hover:bg-subtle">
                                <input
                                  type="radio"
                                  name="exam-choice"
                                  value={String(i)}
                                  checked={response === String(i)}
                                  onChange={() => {
                                    updateState(prev =>
                                      prev.exam
                                        ? { ...prev, exam: { ...prev.exam, responses: { ...prev.exam.responses, [q.id]: String(i) } } }
                                        : prev
                                    );
                                  }}
                                  className="mt-1 h-4 w-4 accent-accent"
                                />
                                <span>{String.fromCharCode(65 + i)}. {o}</span>
                              </label>
                            ))}
                          </div>
                        ) : (
                          <div>
                            <label htmlFor="exam-number" className="sr-only">数値解答</label>
                            <input
                              id="exam-number"
                              type="number"
                              step="any"
                              placeholder="数値を入力"
                              value={response}
                              onChange={e => {
                                const val = e.target.value;
                                updateState(prev => {
                                  if (!prev.exam) return prev;
                                  const nextRes = { ...prev.exam.responses };
                                  if (val === '') delete nextRes[q.id];
                                  else nextRes[q.id] = val;
                                  return { ...prev, exam: { ...prev.exam, responses: nextRes } };
                                });
                              }}
                              className="w-full max-w-xs rounded-lg border border-border-strong bg-paper px-3 py-2 text-sm text-ink"
                            />
                          </div>
                        )}

                        <div className="flex flex-wrap items-center gap-3 pt-1">
                          <button
                            type="button"
                            disabled={safeIdx === 0}
                            onClick={() => setExamIndex(Math.max(0, safeIdx - 1))}
                            className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink disabled:opacity-45"
                          >
                            ← 前へ
                          </button>
                          <button
                            type="button"
                            disabled={safeIdx >= 24}
                            onClick={() => setExamIndex(Math.min(24, safeIdx + 1))}
                            className="cursor-pointer rounded-lg bg-accent px-4 py-2 text-sm font-semibold text-white disabled:opacity-45"
                          >
                            次へ →
                          </button>
                          <label className="flex items-center gap-2 text-xs font-medium text-ink">
                            <input
                              type="checkbox"
                              checked={Boolean(ex.flags[q.id])}
                              onChange={e => {
                                const checked = e.target.checked;
                                updateState(prev =>
                                  prev.exam
                                    ? { ...prev, exam: { ...prev.exam, flags: { ...prev.exam.flags, [q.id]: checked } } }
                                    : prev
                                );
                              }}
                              className="h-4 w-4 accent-warm"
                            />
                            後で見直す
                          </label>
                        </div>
                      </div>

                      <div className="flex flex-wrap items-center justify-between gap-3 border-t border-border pt-4">
                        <span className="text-xs font-semibold text-muted">
                          解答済み {Object.keys(ex.responses).length} / 25
                        </span>
                        <button
                          type="button"
                          onClick={() => {
                            if (window.confirm('提出して採点します。未解答は誤答として集計されます。')) {
                              finishExam(false);
                            }
                          }}
                          className="cursor-pointer rounded-lg bg-accent px-5 py-2.5 text-sm font-semibold text-white"
                        >
                          提出して採点
                        </button>
                      </div>
                    </div>
                  );
                })() : state.exam && state.exam.finished ? (() => {
                  const ex = state.exam;
                  const count = ex.score ?? 0;
                  return (
                    <div className="space-y-5">
                      <div>
                        <p className="text-xs font-bold uppercase tracking-[0.12em] text-accent">Practice result</p>
                        <h1 className="mt-1 text-3xl font-extrabold text-ink">{count}/25問 正答</h1>
                        <p className="mt-2 text-sm text-muted">
                          正答率{pct(count / 25)}。公式配点・合格判定とは別の教材内集計です。
                        </p>
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm">
                        <h2 className="text-base font-bold text-ink">分野別の確認</h2>
                        <div className="mt-3 overflow-x-auto">
                          <table className="w-full text-left text-sm">
                            <thead className="bg-subtle text-xs text-muted">
                              <tr>
                                <th className="px-3 py-2">分野</th>
                                <th className="px-3 py-2">正答 / 出題</th>
                              </tr>
                            </thead>
                            <tbody className="divide-y divide-border">
                              {eligibleM
                                .filter(m => ex.ids.some(id => Q.find(q => q.id === id)?.m === m.id))
                                .map(m => {
                                  const ids = ex.ids.filter(id => Q.find(q => q.id === id)?.m === m.id);
                                  const n = ids.filter(id => {
                                    const q = Q.find(entry => entry.id === id);
                                    const v = ex.responses[id];
                                    return q && v !== undefined && validateAnswer(q, v);
                                  }).length;
                                  return (
                                    <tr key={m.id}>
                                      <td className="px-3 py-2">
                                        <a href={`#${m.id}`} className="text-accent underline underline-offset-2">{m.title}</a>
                                      </td>
                                      <td className="px-3 py-2 font-semibold">{n}/{ids.length}</td>
                                    </tr>
                                  );
                                })}
                            </tbody>
                          </table>
                        </div>
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-2.5">
                        <h2 className="text-base font-bold text-ink">全問の解説</h2>
                        {ex.ids.map((id, i) => {
                          const q = Q.find(entry => entry.id === id)!;
                          const v = ex.responses[id];
                          const ok = v !== undefined && validateAnswer(q, v);
                          return (
                            <details key={id} className="rounded-lg border border-border bg-paper/50 px-4 py-2.5 text-sm">
                              <summary className={`cursor-pointer font-semibold ${ok ? 'text-accent' : 'text-warm'}`}>
                                {i + 1}. {ok ? '正答' : v === undefined ? '未解答' : '要復習'} — {getM(q.m)?.title}
                              </summary>
                              <div className="mt-2 space-y-1 text-ink">
                                <p className="font-medium">{q.t}</p>
                                <p>解答：{v === undefined ? '未解答' : q.type === 'mc' ? q.o?.[Number(v)] : v}</p>
                                <p>正答：{q.type === 'mc' ? q.o?.[q.a] : q.a}</p>
                                <p className="text-muted">{q.e}</p>
                                <a href={`#${q.m}/lesson`} className="inline-block text-xs font-semibold text-blue underline">
                                  この章を読む
                                </a>
                              </div>
                            </details>
                          );
                        })}
                      </div>

                      <button
                        type="button"
                        onClick={() => updateState(prev => ({ ...prev, exam: null }))}
                        className="cursor-pointer rounded-lg bg-accent px-5 py-2.5 text-sm font-semibold text-white"
                      >
                        演習室へ戻る
                      </button>
                    </div>
                  );
                })() : (
                  <div className="space-y-6">
                    <div>
                      <p className="text-xs font-bold uppercase tracking-[0.12em] text-accent">Practice room</p>
                      <h1 className="mt-1 text-3xl font-extrabold text-ink">演習室</h1>
                      <p className="mt-2 text-sm text-muted">解答を思い出せるかに加えて、どの仮定を使ったかを言葉にして確認します。</p>
                    </div>

                    <div className="grid gap-4 sm:grid-cols-2">
                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm flex flex-col">
                        <h3 className="text-base font-bold text-ink">10問練習</h3>
                        <p className="mt-1 flex-1 text-xs text-muted">表示中の範囲からランダムに10問。解答ごとにヒント・解説を確認できます。</p>
                        <button
                          type="button"
                          onClick={() => {
                            setPracticeList(shuffle(eligibleQ).slice(0, 10));
                            setPracticeMode('random');
                          }}
                          className="mt-3 self-start cursor-pointer rounded-lg bg-accent px-4 py-2 text-sm font-semibold text-white"
                        >
                          10問を選ぶ
                        </button>
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm flex flex-col">
                        <h3 className="text-base font-bold text-ink">ランダム計算ドリル（変動練習）</h3>
                        <p className="mt-1 flex-1 text-xs text-muted">ベイズ・必要標本数・ANOVA表・ネイマン配分・PCA・マルコフ等の頻出計算を毎回新しい数値で生成します。</p>
                        <button
                          type="button"
                          onClick={() => {
                            setDrills(generateDrills(6, Date.now()));
                            setPracticeMode('drill');
                          }}
                          className="mt-3 self-start cursor-pointer rounded-lg bg-accent px-4 py-2 text-sm font-semibold text-white"
                        >
                          計算ドリルを生成（6問）
                        </button>
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm flex flex-col">
                        <h3 className="text-base font-bold text-ink">誤答を復習</h3>
                        <p className="mt-1 flex-1 text-xs text-muted">最新の解答が誤答の{wrong.length}問を表示。正答するまで復習対象として残ります。</p>
                        <button
                          type="button"
                          disabled={wrong.length === 0}
                          onClick={() => {
                            setPracticeList(wrong);
                            setPracticeMode('wrong');
                          }}
                          className="mt-3 self-start cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink disabled:opacity-45"
                        >
                          誤答を解き直す
                        </button>
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm flex flex-col">
                        <h3 className="text-base font-bold text-ink">時間制限演習（分野バランス抽出）</h3>
                        <p className="mt-1 flex-1 text-xs text-muted">全分野からバランスよく抽出した25問・90分（CBT電卓付き）。提出後に解説を表示します。</p>
                        <button
                          type="button"
                          onClick={() => {
                            updateState(prev => ({
                              ...prev,
                              exam: {
                                ids: stratifiedExamIds(),
                                responses: {},
                                flags: {},
                                end: Date.now() + 90 * 60_000,
                                scope: prev.scope,
                                finished: false,
                              },
                            }));
                            setExamIndex(0);
                          }}
                          className="mt-3 self-start cursor-pointer rounded-lg bg-accent px-4 py-2 text-sm font-semibold text-white"
                        >
                          25問・90分で開始
                        </button>
                      </div>

                      <div className="rounded-xl border border-border bg-surface p-5 shadow-sm sm:col-span-2">
                        <h3 className="text-base font-bold text-ink">学習状況</h3>
                        <div className="mt-2 flex flex-wrap gap-6 text-sm">
                          <span>解答済み：<strong className="text-ink">{answered.length}/{eligibleQ.length}</strong></span>
                          <span>最新の正答率：<strong className="text-ink">{answered.length ? pct(correct.length / answered.length) : '—'}</strong></span>
                        </div>
                        <button
                          type="button"
                          onClick={() => go('coverage')}
                          className="mt-3 cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-1.5 text-sm font-semibold text-ink hover:bg-subtle"
                        >
                          章別の記録を見る
                        </button>
                      </div>
                    </div>

                    {practiceMode === 'drill' && (
                      <div className="pt-2">
                        <h2 className="text-xl font-bold text-ink">ランダム計算ドリル（毎回数値が変わる変動練習）</h2>
                        <p className="mt-1 text-xs text-muted">準1級頻出の計算パターンを新しい数値で演習します。四則電卓を使い、手順ごと定着させましょう。</p>
                        <CalcWidget />
                        {drills.map((d, i) => (
                          <DrillCard key={d.instanceId} drill={d} index={i} onNotify={notify} />
                        ))}
                        <button
                          type="button"
                          onClick={() => setDrills(generateDrills(6, Date.now()))}
                          className="cursor-pointer rounded-lg bg-accent px-5 py-2.5 text-sm font-semibold text-white"
                        >
                          新しい数値で6問再生成
                        </button>
                      </div>
                    )}

                    {(practiceMode === 'random' || practiceMode === 'wrong') && (
                      <div className="pt-2">
                        <h2 className="text-xl font-bold text-ink">
                          {practiceMode === 'random' ? '10問練習' : '誤答の復習'}
                        </h2>
                        <CalcWidget />
                        {practiceList.map(q => (
                          <QuestionCard
                            key={q.id}
                            question={q}
                            saved={state.answers[q.id]}
                            validateAnswer={validateAnswer}
                            onSubmitAnswer={recordAnswer}
                            onNotify={notify}
                          />
                        ))}
                      </div>
                    )}
                  </div>
                )}
              </>
            )}

            {route.page === 'coverage' && (() => {
              const firstCorrectCount = answered.filter(q => state.answers[q.id]?.firstCorrect).length;
              return (
                <div className="space-y-6">
                  <div>
                    <p className="text-xs font-bold uppercase tracking-[0.12em] text-accent">Syllabus &amp; progress</p>
                    <h1 className="mt-1 text-3xl font-extrabold text-ink">範囲対応表・学習記録</h1>
                    <p className="mt-2 text-sm text-muted">公式範囲の主要項目を教材の章へ対応させました。各章の概要を押さえ、公式ワークブックの例題・問題集で計算と導出を補います。</p>
                  </div>

                  <div className="grid grid-cols-3 gap-3">
                    <div className="rounded-xl border border-border bg-surface p-4 text-center shadow-sm">
                      <strong className="block text-2xl font-extrabold text-accent">{answered.length}/{eligibleQ.length}</strong>
                      <span className="text-xs text-muted">解答済み</span>
                    </div>
                    <div className="rounded-xl border border-border bg-surface p-4 text-center shadow-sm">
                      <strong className="block text-2xl font-extrabold text-accent">
                        {answered.length ? pct(firstCorrectCount / answered.length) : '—'}
                      </strong>
                      <span className="text-xs text-muted">初回正答率</span>
                    </div>
                    <div className="rounded-xl border border-border bg-surface p-4 text-center shadow-sm">
                      <strong className="block text-2xl font-extrabold text-warm">{wrong.length}</strong>
                      <span className="text-xs text-muted">最新解答が誤答</span>
                    </div>
                  </div>

                  <div className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-4">
                    <h2 className="text-base font-bold text-ink">対応する範囲と扱う深さ</h2>
                    <div className="overflow-x-auto">
                      <table className="w-full text-left text-sm">
                        <thead className="bg-subtle text-xs text-muted">
                          <tr>
                            <th className="px-3 py-2">教材の章</th>
                            <th className="px-3 py-2">用語・範囲</th>
                            <th className="px-3 py-2">教材内の扱い</th>
                            <th className="px-3 py-2">確認</th>
                          </tr>
                        </thead>
                        <tbody className="divide-y divide-border">
                          {eligibleM.map(m => (
                            <tr key={m.id}>
                              <td className="px-3 py-2 font-semibold">
                                <a href={`#${m.id}`} className="text-accent underline underline-offset-2">{m.title}</a>
                              </td>
                              <td className="px-3 py-2 text-xs text-muted">{m.terms}</td>
                              <td className="px-3 py-2 text-xs">
                                {m.id === 'multivariate'
                                  ? 'PCAは操作・計算。他の方法は目的・仮定の要点'
                                  : m.id === 'glm'
                                    ? 'logitは操作。生存時間・非線形は要点'
                                    : m.id === 'bayesian'
                                      ? '共役更新・bootstrapは操作。MCMCは手順の要点'
                                      : '主要概念の解説・操作・3問'}
                                {m.scope === 'new' ? '（2027追加）' : ''}
                              </td>
                              <td className="px-3 py-2 text-center">{state.learned[m.id] ? '✓' : '—'}</td>
                            </tr>
                          ))}
                        </tbody>
                      </table>
                    </div>
                  </div>

                  <div className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-3">
                    <h2 className="text-base font-bold text-ink">学習記録の保存</h2>
                    <p className="text-xs text-muted">
                      同じブラウザで開くと、解答・理解チェック・受験範囲が保存されます。別端末へ移す場合はJSONを出力して読み込めます（最大5MB）。
                    </p>
                    <div className="flex flex-wrap gap-3">
                      <button
                        type="button"
                        onClick={() => downloadJson('statlab-progress.json', { format: 'statlab-v1', ...state }, 3000)}
                        className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink hover:bg-subtle"
                      >
                        記録を出力
                      </button>
                      <label className="inline-flex cursor-pointer items-center rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink hover:bg-subtle">
                        記録を読み込む
                        <input type="file" accept="application/json,.json" onChange={handleImport} className="sr-only" />
                      </label>
                      <button
                        type="button"
                        onClick={() => {
                          if (window.confirm('この教材の解答・理解チェック・演習記録を初期化しますか？')) {
                            const reset: StatLabState = { scope: state.scope, answers: {}, learned: {}, last: 'prob', exam: null };
                            setState(reset);
                            persistState(reset);
                            notify('学習記録を初期化しました。');
                          }
                        }}
                        className="cursor-pointer rounded-lg border border-warm/60 bg-warm-soft px-4 py-2 text-sm font-semibold text-warm hover:brightness-95"
                      >
                        記録を初期化
                      </button>
                    </div>
                    <p className="text-xs text-muted">
                      {storeAvailable
                        ? 'この環境ではブラウザへの保存が利用できます。'
                        : 'この環境ではブラウザ保存を利用できません。記録の出力を使ってください。'}
                    </p>
                  </div>
                </div>
              );
            })()}

            {route.page === 'sources' && (
              <div className="space-y-6">
                <div>
                  <p className="text-xs font-bold uppercase tracking-[0.12em] text-accent">References / checked 2026-10-11</p>
                  <h1 className="mt-1 text-3xl font-extrabold text-ink">出典・利用方法</h1>
                  <p className="mt-2 text-sm text-muted">公式の範囲と一次教材を参照し、解説・数値例・問題・図は独自に作成しました。</p>
                </div>

                <div className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-2 text-xs leading-relaxed text-ink">
                  <h2 className="text-base font-bold">教材の前提</h2>
                  <p>表記：N(μ,σ²)の第2引数は分散、Gamma(a,b)のbは率、幾何は初成功までの試行数、負の二項はr回成功までの失敗数、logは自然対数。分位点zpはP(Z≤zp)=pの値。回帰のpは切片を含む係数数です。</p>
                  <p>数値：CDF・分位点・p値は近似計算。乱数実験は有限回なので理論値と一致しません。表示される電力需要・設備故障の例は学習用の仮想データです。</p>
                  <p>演習：5肢選択・数値入力で独自作成。公式過去問を転載していません。時間制限演習は25問・90分、教材内では各問等配点で正答率を表示します。</p>
                </div>

                <div className="space-y-4">
                  <h2 className="text-lg font-bold text-ink">引用と参考資料</h2>
                  {SOURCES.map(s => (
                    <article key={s.id} className="rounded-xl border border-border bg-surface p-5 shadow-sm space-y-2 text-sm">
                      <h3 className="font-bold text-ink">{s.name}</h3>
                      <blockquote className="border-l-4 border-accent bg-paper/70 px-3 py-2 text-xs text-ink">
                        {s.quote}
                      </blockquote>
                      <p className="text-xs break-all">
                        <b>source</b> —{' '}
                        <ExternalLink href={s.url} className="text-blue underline underline-offset-2">
                          {s.url}
                        </ExternalLink>
                      </p>
                      <p className="text-xs text-muted">引用位置：{s.location}</p>
                      <p className="text-xs text-ink"><b>note</b> — {s.note}</p>
                    </article>
                  ))}
                </div>
              </div>
            )}
          </main>
        </div>
      </div>

      {toast && (
        <div
          role="status"
          aria-live="polite"
          className="fixed right-5 bottom-5 z-50 rounded-lg bg-ink px-4 py-2.5 text-sm font-medium text-white shadow-lg"
        >
          {toast}
        </div>
      )}
    </SiteLayout>
  );
}
