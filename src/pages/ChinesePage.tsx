import { useEffect, useMemo, useRef, useState, type FormEvent } from 'react';
import {
  EyeIcon,
  EyeOffIcon,
  KeyboardIcon,
  LayoutGridIcon,
  RotateCcwIcon,
  TableIcon,
  VolumeIcon,
} from '@/components/Icons';
import { SiteLayout } from '@/components/SiteLayout';
import { AdaptiveStudy, type AdaptiveStudyHandle } from '@/features/adaptive/AdaptiveStudy';
import {
  CHINESE_VOCABULARY,
  createChineseAdaptiveCourse,
  type ChineseVocabRow,
} from '@/features/chinese/course';
import { normalizeSearch, shuffle } from '@/lib/learningUtils';

type ChineseMode = 'adaptive' | 'list' | 'quiz' | 'dictation' | 'shadowing';
type ListViewType = 'cards' | 'flashcard' | 'table';
type HskFilter = '' | 'hsk1-5' | '1' | '2' | '3' | '4' | '5' | '6+' | 'extra';
type QuizDirection = 'zh-ja' | 'ja-zh' | 'zh-pinyin' | 'pinyin-zh' | 'example-zh-ja' | 'example-ja-zh';

function matchesHskFilter(hskLevel: string, filter: HskFilter): boolean {
  if (!filter) return true;
  if (filter === 'hsk1-5') return hskLevel === '1' || hskLevel === '2' || hskLevel === '3' || hskLevel === '4' || hskLevel === '5';
  if (filter === '6+') return hskLevel === '6' || hskLevel === '7-9';
  if (filter === 'extra') return hskLevel === '';
  return hskLevel === filter;
}

function hskBadgeInfo(hskLevel: string): { label: string; className: string } {
  switch (hskLevel) {
    case '1':
      return { label: 'HSK 1級', className: 'border-emerald-200 bg-emerald-50 text-emerald-700' };
    case '2':
      return { label: 'HSK 2級', className: 'border-sky-200 bg-sky-50 text-sky-700' };
    case '3':
      return { label: 'HSK 3級', className: 'border-indigo-200 bg-indigo-50 text-indigo-700' };
    case '4':
      return { label: 'HSK 4級', className: 'border-violet-200 bg-violet-50 text-violet-700' };
    case '5':
      return { label: 'HSK 5級', className: 'border-rose-200 bg-rose-50 text-rose-700' };
    case '6':
      return { label: 'HSK 6級', className: 'border-amber-200 bg-amber-50 text-amber-800' };
    case '7-9':
      return { label: 'HSK 7-9級', className: 'border-amber-200 bg-amber-50 text-amber-800' };
    default:
      return { label: 'HSK外', className: 'border-slate-200 bg-slate-100 text-slate-600' };
  }
}

function stageLabel(val: string): string {
  const n = Number(val);
  if (n >= 11 && n <= 15) return `段階 ${val}（HSK ${n - 10}級追加）`;
  return `段階 ${val}`;
}

const FORMATS: Record<
  QuizDirection,
  { promptIndex: number; answerIndex: number; title: string; promptLang: string; answerLang: string }
> = {
  'zh-ja': { promptIndex: 3, answerIndex: 5, title: 'この中国語の意味は？', promptLang: 'zh-Hans', answerLang: 'ja' },
  'ja-zh': { promptIndex: 5, answerIndex: 3, title: 'この日本語に合う中国語は？', promptLang: 'ja', answerLang: 'zh-Hans' },
  'zh-pinyin': { promptIndex: 3, answerIndex: 4, title: 'この中国語のピンインは？', promptLang: 'zh-Hans', answerLang: 'zh-Latn-pinyin' },
  'pinyin-zh': { promptIndex: 4, answerIndex: 3, title: 'このピンインに合う中国語は？', promptLang: 'zh-Latn-pinyin', answerLang: 'zh-Hans' },
  'example-zh-ja': { promptIndex: 6, answerIndex: 7, title: 'この中国語例文の意味は？', promptLang: 'zh-Hans', answerLang: 'ja' },
  'example-ja-zh': { promptIndex: 7, answerIndex: 6, title: 'この日本語例文に合う中国語は？', promptLang: 'ja', answerLang: 'zh-Hans' },
};

const PAGE_SIZE = 50;
const SPEED_OPTIONS = [
  { value: '0.7', label: '0.7×' },
  { value: '0.85', label: '0.85×' },
  { value: '1', label: '1.0×' },
  { value: '1.2', label: '1.2×' },
];

const normalizeDictation = (text: string): string =>
  text.normalize('NFKC').toLowerCase().replace(/[\p{P}\p{S}\s]/gu, '');

interface QuizState {
  questions: ChineseVocabRow[];
  dir: QuizDirection;
  index: number;
  correct: number;
  streak: number;
  maxStreak: number;
  wrong: ChineseVocabRow[];
  choices: string[];
  selected: string | null;
  active: boolean;
}

interface PracticeSession {
  mode: 'dictation' | 'shadowing';
  kind: 'sentence' | 'word';
  questions: ChineseVocabRow[];
  index: number;
  correct: number;
  wrong: ChineseVocabRow[];
  finished: boolean;
  answerInput: string;
  checked: boolean;
  revealed: boolean;
  lastCorrect: boolean;
}

export function ChinesePage() {
  const adaptiveRef = useRef<AdaptiveStudyHandle | null>(null);
  const course = useMemo(() => createChineseAdaptiveCourse(), []);

  const [mode, setMode] = useState<ChineseMode>('adaptive');
  const [listView, setListView] = useState<ListViewType>('cards');
  const [hidePinyin, setHidePinyin] = useState(false);
  const [hideMeaning, setHideMeaning] = useState(false);
  const [revealedKeys, setRevealedKeys] = useState<Set<string>>(() => new Set());
  const [search, setSearch] = useState('');
  const [hskFilter, setHskFilter] = useState<HskFilter>('');
  const [stage, setStage] = useState('');
  const [use, setUse] = useState('');
  const [page, setPage] = useState(0);

  // Flashcard state
  const [flashOrder, setFlashOrder] = useState<number[]>([]);
  const [flashIndex, setFlashIndex] = useState(0);
  const [flashFlipped, setFlashFlipped] = useState(false);

  // Quiz state
  const [quizDir, setQuizDir] = useState<QuizDirection>('zh-ja');
  const [quizCount, setQuizCount] = useState(10);
  const [quizSettingsNote, setQuizSettingsNote] = useState('');
  const [quiz, setQuiz] = useState<QuizState | null>(null);
  const quizNextRef = useRef<HTMLButtonElement | null>(null);
  const quizTitleRef = useRef<HTMLHeadingElement | null>(null);

  // Practice (dictation / shadowing) state
  const [practiceKind, setPracticeKind] = useState<'sentence' | 'word'>('sentence');
  const [practiceCount, setPracticeCount] = useState<string>('10');
  const [practiceSpeed, setPracticeSpeed] = useState<string>('1');
  const [voices, setVoices] = useState<SpeechSynthesisVoice[]>([]);
  const [selectedVoice, setSelectedVoice] = useState<string>('');
  const [audioStatus, setAudioStatus] = useState<string>('');
  const [practice, setPractice] = useState<PracticeSession | null>(null);

  const stages = useMemo(
    () => [...new Set(CHINESE_VOCABULARY.map(row => row[1]))].filter(Boolean).sort((a, b) => Number(a) - Number(b)),
    []
  );
  const uses = useMemo(() => [...new Set(CHINESE_VOCABULARY.map(row => row[2]))].filter(Boolean), []);

  const hskCounts = useMemo(() => {
    const counts: Record<HskFilter, number> = {
      '': CHINESE_VOCABULARY.length,
      'hsk1-5': 0,
      '1': 0,
      '2': 0,
      '3': 0,
      '4': 0,
      '5': 0,
      '6+': 0,
      extra: 0,
    };
    for (const row of CHINESE_VOCABULARY) {
      const lv = row[10];
      if (lv === '1' || lv === '2' || lv === '3' || lv === '4' || lv === '5') {
        counts['hsk1-5']++;
        counts[lv]++;
      } else if (lv === '6' || lv === '7-9') {
        counts['6+']++;
      } else {
        counts.extra++;
      }
    }
    return counts;
  }, []);

  const indexed = useMemo(
    () => CHINESE_VOCABULARY.map(row => ({ row, text: normalizeSearch(row.slice(3, 8).join(' ')) })),
    []
  );

  const filteredRows = useMemo(() => {
    const query = normalizeSearch(search.trim());
    return indexed
      .filter(
        item =>
          (!query || item.text.includes(query)) &&
          matchesHskFilter(item.row[10], hskFilter) &&
          (!stage || item.row[1] === stage) &&
          (!use || item.row[2] === use)
      )
      .map(item => item.row);
  }, [indexed, search, hskFilter, stage, use]);

  // Reset flashcard order when filtered rows change
  useEffect(() => {
    setFlashOrder(filteredRows.map((_, i) => i));
    setFlashIndex(0);
    setFlashFlipped(false);
  }, [filteredRows]);

  const answerSets = useMemo(() => {
    const maps = Object.fromEntries(
      (Object.keys(FORMATS) as QuizDirection[]).map(dir => [dir, new Map<string, Set<string>>()])
    ) as Record<QuizDirection, Map<string, Set<string>>>;
    for (const row of CHINESE_VOCABULARY) {
      for (const dir of Object.keys(FORMATS) as QuizDirection[]) {
        const { promptIndex, answerIndex } = FORMATS[dir];
        const prompt = row[promptIndex]?.trim() ?? '';
        const answer = row[answerIndex]?.trim() ?? '';
        if (!prompt || !answer) continue;
        const set = maps[dir].get(prompt) ?? new Set<string>();
        set.add(answer);
        maps[dir].set(prompt, set);
      }
    }
    return maps;
  }, []);

  const uniqueQuestions = (source: ChineseVocabRow[], dir: QuizDirection): ChineseVocabRow[] => {
    const { promptIndex, answerIndex } = FORMATS[dir];
    const seen = new Set<string>();
    return shuffle(source).filter(row => {
      const prompt = row[promptIndex]?.trim() ?? '';
      const answer = row[answerIndex]?.trim() ?? '';
      if (!prompt || !answer || seen.has(prompt)) return false;
      seen.add(prompt);
      return true;
    });
  };

  const uniqueAnswersByDir = useMemo(() => {
    return Object.fromEntries(
      (Object.keys(FORMATS) as QuizDirection[]).map(dir => {
        const { answerIndex } = FORMATS[dir];
        const vals = [...new Set(CHINESE_VOCABULARY.map(item => (item[answerIndex] ?? '').trim()).filter(Boolean))];
        return [dir, vals];
      })
    ) as Record<QuizDirection, string[]>;
  }, []);

  const makeChoices = (row: ChineseVocabRow, dir: QuizDirection): string[] => {
    const { promptIndex, answerIndex } = FORMATS[dir];
    const correct = (row[answerIndex] ?? '').trim();
    const accepted = answerSets[dir].get((row[promptIndex] ?? '').trim()) ?? new Set<string>();
    const pool = uniqueAnswersByDir[dir];
    const distractors: string[] = [];
    const len = pool.length;
    for (let tries = 0; tries < 60 && distractors.length < 3 && len > 0; tries++) {
      const candidate = pool[Math.floor(Math.random() * len)]!;
      if (candidate !== correct && !accepted.has(candidate) && !distractors.includes(candidate)) {
        distractors.push(candidate);
      }
    }
    if (distractors.length < 3) {
      for (let i = 0; i < len && distractors.length < 3; i++) {
        const candidate = pool[i]!;
        if (candidate !== correct && !accepted.has(candidate) && !distractors.includes(candidate)) {
          distractors.push(candidate);
        }
      }
    }
    return shuffle([correct, ...distractors]);
  };

  const quizAvailable = useMemo(() => {
    const { promptIndex, answerIndex } = FORMATS[quizDir];
    const seen = new Set<string>();
    let count = 0;
    for (const row of filteredRows) {
      const p = (row[promptIndex] ?? '').trim();
      const a = (row[answerIndex] ?? '').trim();
      if (p && a && !seen.has(p)) {
        seen.add(p);
        count++;
      }
    }
    return count;
  }, [filteredRows, quizDir]);

  const practiceCandidates = useMemo(() => {
    const seen = new Set<string>();
    const idx = practiceKind === 'word' ? 3 : 6;
    return filteredRows.filter(row => {
      const text = (row[idx] ?? '').trim();
      if (!text || seen.has(text)) return false;
      seen.add(text);
      return true;
    });
  }, [filteredRows, practiceKind]);

  // Speech synthesis setup
  const stopSpeech = () => {
    if (typeof window !== 'undefined' && window.speechSynthesis) {
      window.speechSynthesis.cancel();
    }
  };

  useEffect(() => {
    const synth = typeof window !== 'undefined' ? window.speechSynthesis : undefined;
    if (!synth || !window.SpeechSynthesisUtterance) {
      setAudioStatus('このブラウザでは音声再生を利用できません。');
      return;
    }
    const loadVoices = () => {
      const langNorm = (v: SpeechSynthesisVoice) => v.lang.toLowerCase().replaceAll('_', '-');
      const priority = (v: SpeechSynthesisVoice) => {
        const l = langNorm(v);
        if (/^(zh-(cn|hans|sg)|cmn)(-|$)/.test(l)) return 0;
        if (/^zh-(tw|hant)(-|$)/.test(l)) return 1;
        return 2;
      };
      const zhVoices = synth
        .getVoices()
        .filter(item => /^(zh|cmn)(-|$)/.test(langNorm(item)))
        .sort((a, b) => priority(a) - priority(b));
      setVoices(zhVoices);
      if (zhVoices.length > 0) {
        setSelectedVoice(prev => (zhVoices.some(v => v.voiceURI === prev) ? prev : zhVoices[0]!.voiceURI));
        setAudioStatus('');
      } else {
        setAudioStatus('中国語音声が見つかりません。端末の音声設定を確認してください。');
      }
    };
    loadVoices();
    synth.addEventListener?.('voiceschanged', loadVoices);
    window.addEventListener('pagehide', stopSpeech);
    return () => {
      stopSpeech();
      synth.removeEventListener?.('voiceschanged', loadVoices);
      window.removeEventListener('pagehide', stopSpeech);
    };
  }, []);

  const playSpeech = (text: string) => {
    stopSpeech();
    const synth = typeof window !== 'undefined' ? window.speechSynthesis : undefined;
    if (!synth || !window.SpeechSynthesisUtterance) return;
    if (voices.length === 0) {
      // Fallback: let browser pick default zh-CN voice when voice list is empty
      const utterance = new SpeechSynthesisUtterance(text);
      utterance.lang = 'zh-CN';
      utterance.rate = Number(practiceSpeed);
      synth.speak(utterance);
      return;
    }
    const utterance = new SpeechSynthesisUtterance(text);
    const chosen = voices.find(v => v.voiceURI === selectedVoice) ?? voices[0]!;
    utterance.voice = chosen;
    utterance.lang = chosen.lang;
    utterance.rate = Number(practiceSpeed);
    utterance.onerror = event => {
      if (event.error !== 'canceled' && event.error !== 'interrupted') {
        setAudioStatus('音声を再生できませんでした。別の中国語音声を選んでください。');
      }
    };
    setAudioStatus('');
    synth.speak(utterance);
  };

  const toggleReveal = (key: string) => {
    setRevealedKeys(prev => {
      const next = new Set(prev);
      if (next.has(key)) next.delete(key);
      else next.add(key);
      return next;
    });
  };

  const switchMode = (next: ChineseMode) => {
    if (quiz?.active && next !== 'quiz') return;
    stopSpeech();
    if (next !== 'dictation' && next !== 'shadowing') setPractice(null);
    if ((mode === 'dictation' || mode === 'shadowing') && (next === 'dictation' || next === 'shadowing') && mode !== next) {
      setPractice(null);
    }
    setMode(next);
  };

  const beginQuiz = (source: ChineseVocabRow[], dir: QuizDirection, limit: number) => {
    const questions = uniqueQuestions(source, dir).slice(0, limit);
    if (!questions.length) return;
    setQuiz({
      questions,
      dir,
      index: 0,
      correct: 0,
      streak: 0,
      maxStreak: 0,
      wrong: [],
      choices: makeChoices(questions[0]!, dir),
      selected: null,
      active: true,
    });
    setQuizSettingsNote('進行中は開始時の条件で出題します。設定の変更は再開始後に反映されます。');
    window.setTimeout(() => quizTitleRef.current?.focus(), 0);
  };

  const handleAnswerChoice = (choice: string) => {
    if (!quiz || quiz.selected !== null) return;
    const row = quiz.questions[quiz.index]!;
    const { answerIndex } = FORMATS[quiz.dir];
    const isCorrect = choice === (row[answerIndex] ?? '').trim();
    const nextStreak = isCorrect ? quiz.streak + 1 : 0;
    if (quiz.dir === 'zh-ja') {
      adaptiveRef.current?.recordLegacy({
        id: `quiz-${Date.now()}-${Math.random().toString(36).slice(2)}`,
        itemId: `vocab-${row[0]}`,
        questionId: `vocab-${row[0]}-meaning`,
        at: Date.now(),
        correct: isCorrect,
        response: choice,
      });
    }
    setQuiz({
      ...quiz,
      correct: isCorrect ? quiz.correct + 1 : quiz.correct,
      streak: nextStreak,
      maxStreak: Math.max(quiz.maxStreak, nextStreak),
      wrong: isCorrect ? quiz.wrong : [...quiz.wrong, row],
      selected: choice,
    });
    window.setTimeout(() => quizNextRef.current?.focus(), 0);
  };

  const advanceQuiz = () => {
    if (!quiz) return;
    const nextIdx = quiz.index + 1;
    if (nextIdx >= quiz.questions.length) {
      setQuiz({ ...quiz, index: nextIdx, active: false });
      setQuizSettingsNote('');
    } else {
      setQuiz({
        ...quiz,
        index: nextIdx,
        choices: makeChoices(quiz.questions[nextIdx]!, quiz.dir),
        selected: null,
      });
    }
    window.setTimeout(() => quizTitleRef.current?.focus(), 0);
  };

  // Keyboard shortcuts for Quiz mode (1-4 to pick, Enter to advance)
  useEffect(() => {
    if (mode !== 'quiz' || !quiz?.active || quiz.index >= quiz.questions.length) return;
    const onKey = (event: KeyboardEvent) => {
      const target = event.target as HTMLElement;
      if (target && ['INPUT', 'SELECT', 'TEXTAREA'].includes(target.tagName)) return;
      if (quiz.selected === null && ['1', '2', '3', '4'].includes(event.key)) {
        const choice = quiz.choices[Number(event.key) - 1];
        if (choice !== undefined) {
          event.preventDefault();
          handleAnswerChoice(choice);
        }
      } else if (quiz.selected !== null && event.key === 'Enter' && target.tagName !== 'BUTTON') {
        event.preventDefault();
        advanceQuiz();
      }
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  });

  const beginPractice = (source: ChineseVocabRow[], kind: 'sentence' | 'word', limit: number, targetMode: 'dictation' | 'shadowing') => {
    if (!source.length) return;
    stopSpeech();
    setPractice({
      mode: targetMode,
      kind,
      questions: shuffle(source).slice(0, limit),
      index: 0,
      correct: 0,
      wrong: [],
      finished: false,
      answerInput: '',
      checked: false,
      revealed: false,
      lastCorrect: false,
    });
  };

  const checkDictation = (revealed: boolean) => {
    if (!practice) return;
    if (!revealed && !practice.answerInput.trim()) return;
    const row = practice.questions[practice.index]!;
    const target = row[practice.kind === 'word' ? 3 : 6] ?? '';
    const isCorrect = !revealed && normalizeDictation(practice.answerInput) === normalizeDictation(target);
    setPractice({
      ...practice,
      checked: true,
      revealed,
      lastCorrect: isCorrect,
      correct: isCorrect ? practice.correct + 1 : practice.correct,
      wrong: isCorrect ? practice.wrong : [...practice.wrong, row],
    });
  };

  const pages = Math.max(1, Math.ceil(filteredRows.length / PAGE_SIZE));
  const safePage = Math.min(page, pages - 1);
  const startIdx = safePage * PAGE_SIZE;
  const pageRows = filteredRows.slice(startIdx, startIdx + PAGE_SIZE);

  const currentFlashIdx = flashOrder[flashIndex] ?? 0;
  const flashRow = filteredRows[currentFlashIdx];

  const modes: Array<{ id: ChineseMode; label: string }> = [
    { id: 'adaptive', label: 'おすすめ学習' },
    { id: 'list', label: '単語一覧' },
    { id: 'quiz', label: '単語テスト' },
    { id: 'dictation', label: 'ディクテーション' },
    { id: 'shadowing', label: 'シャドーイング' },
  ];

  const notifyQuizFilterChange = () => {
    if (quiz?.active) {
      setQuizSettingsNote('設定を変更しました。進行中のテストは開始時の設定で続き、再開始すると新しい設定が適用されます。');
    }
  };

  const isPinyinBlurred = (id: string) => hidePinyin && !revealedKeys.has(`p-${id}`);
  const isMeaningBlurred = (id: string) => hideMeaning && !revealedKeys.has(`m-${id}`);

  return (
    <SiteLayout basePrefix="../" currentHref="learning/chinese.html">
      <main id="main-content" className="mx-auto max-w-[1220px] px-[clamp(16px,3.5vw,36px)] py-8">
        <div className="mb-6 flex flex-col justify-between gap-4 sm:flex-row sm:items-end">
          <div>
            <p className="text-xs font-bold uppercase tracking-[0.14em] text-emerald-600">学ぶ / 中国語</p>
            <h1 className="mt-1 text-3xl font-black tracking-tight text-slate-900 sm:text-4xl">中国語 語彙学習（HSK 3.0 5級準拠）</h1>
            <p className="mt-1.5 text-sm text-slate-600">
              HSK 3.0 1〜5級（公式大綱 3,600項目・全{hskCounts['hsk1-5'].toLocaleString()}語）完全収録＋既存実用・発展語彙を含む全{CHINESE_VOCABULARY.length.toLocaleString()}語を、フラッシュカードと音声練習で定着させる。
            </p>
          </div>
          <div className="flex flex-wrap items-center gap-2 self-start sm:self-auto">
            <span className="inline-flex items-center rounded-full border border-rose-200 bg-rose-50 px-3 py-1 text-xs font-bold text-rose-700">
              HSK 3.0 1〜5級 収録
            </span>
            <span className="inline-flex items-center rounded-full border border-emerald-200 bg-emerald-50 px-3 py-1 font-mono text-xs font-bold tabular-nums text-emerald-700">
              {CHINESE_VOCABULARY.length.toLocaleString()} WORDS
            </span>
          </div>
        </div>

        <div className="mb-6 flex flex-wrap gap-2 rounded-2xl border border-slate-200 bg-white p-1.5 shadow-xs" role="group" aria-label="表示切替">
          {modes.map(item => (
            <button
              key={item.id}
              type="button"
              disabled={Boolean(quiz?.active && item.id !== 'quiz')}
              aria-pressed={mode === item.id}
              onClick={() => switchMode(item.id)}
              className={`cursor-pointer rounded-xl px-4 py-2 text-sm font-bold transition disabled:cursor-not-allowed disabled:opacity-40 ${
                mode === item.id
                  ? 'bg-slate-900 text-white shadow-xs'
                  : 'text-slate-600 hover:bg-slate-100 hover:text-slate-900'
              }`}
            >
              {item.label}
            </button>
          ))}
        </div>

        <div hidden={mode !== 'adaptive'}>
          <AdaptiveStudy ref={adaptiveRef} course={course} />
        </div>

        {mode !== 'adaptive' && (
          <div className="mb-6 space-y-4 rounded-2xl border border-slate-200 bg-white p-5 shadow-xs">
            <div>
              <p className="mb-2 text-xs font-bold text-slate-600">HSK 3.0 級で絞り込む</p>
              <div className="flex flex-wrap gap-1.5" role="group" aria-label="HSK 3.0 級で絞り込む">
                {([
                  ['', 'すべて'],
                  ['hsk1-5', 'HSK 1〜5級'],
                  ['1', 'HSK 1級'],
                  ['2', 'HSK 2級'],
                  ['3', 'HSK 3級'],
                  ['4', 'HSK 4級'],
                  ['5', 'HSK 5級'],
                  ['6+', 'HSK 6〜9級'],
                  ['extra', 'HSK外'],
                ] as const).map(([key, label]) => {
                  const active = hskFilter === key;
                  return (
                    <button
                      key={key || 'all'}
                      type="button"
                      aria-pressed={active}
                      onClick={() => {
                        setHskFilter(key);
                        setPage(0);
                        notifyQuizFilterChange();
                      }}
                      className={`inline-flex cursor-pointer items-center gap-1.5 rounded-full border px-3 py-1.5 text-xs font-bold transition ${
                        active
                          ? 'border-indigo-600 bg-indigo-600 text-white shadow-xs'
                          : 'border-slate-200 bg-slate-50 text-slate-700 hover:border-indigo-300 hover:bg-indigo-50/60'
                      }`}
                    >
                      <span>{label}</span>
                      <span className={`font-mono text-[11px] tabular-nums ${active ? 'text-indigo-100' : 'text-slate-500'}`}>
                        {hskCounts[key].toLocaleString()}
                      </span>
                    </button>
                  );
                })}
              </div>
            </div>

            <section className="grid gap-3 sm:grid-cols-2 lg:grid-cols-[1fr_160px_200px_220px]" aria-label="単語を絞り込む">
              <label className="grid gap-1 text-xs font-bold text-slate-600">
                単語・ピンイン・意味・例文を検索
                <input
                  type="search"
                  value={search}
                  autoComplete="off"
                  placeholder="例：我、wo、私"
                  onChange={e => {
                    setSearch(e.target.value);
                    setPage(0);
                    notifyQuizFilterChange();
                  }}
                  className="rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2 text-sm font-normal text-slate-900 focus:border-indigo-500 focus:bg-white"
                />
              </label>
              <label className="grid gap-1 text-xs font-bold text-slate-600">
                HSK 3.0 級
                <select
                  value={hskFilter}
                  onChange={e => {
                    setHskFilter(e.target.value as HskFilter);
                    setPage(0);
                    notifyQuizFilterChange();
                  }}
                  className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                >
                  <option value="">すべての級</option>
                  <option value="hsk1-5">HSK 1〜5級</option>
                  <option value="1">HSK 1級</option>
                  <option value="2">HSK 2級</option>
                  <option value="3">HSK 3級</option>
                  <option value="4">HSK 4級</option>
                  <option value="5">HSK 5級</option>
                  <option value="6+">HSK 6〜9級</option>
                  <option value="extra">HSK外</option>
                </select>
              </label>
              <label className="grid gap-1 text-xs font-bold text-slate-600">
                段階
                <select
                  value={stage}
                  onChange={e => {
                    setStage(e.target.value);
                    setPage(0);
                    notifyQuizFilterChange();
                  }}
                  className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                >
                  <option value="">すべての段階</option>
                  {stages.map(val => (
                    <option key={val} value={val}>{stageLabel(val)}</option>
                  ))}
                </select>
              </label>
              <label className="grid gap-1 text-xs font-bold text-slate-600">
                用途
                <select
                  value={use}
                  onChange={e => {
                    setUse(e.target.value);
                    setPage(0);
                    notifyQuizFilterChange();
                  }}
                  className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                >
                  <option value="">すべての用途</option>
                  {uses.map(val => (
                    <option key={val} value={val}>{val}</option>
                  ))}
                </select>
              </label>
            </section>
            <div className="flex flex-wrap items-center justify-between gap-2 text-xs text-slate-500">
              <p role="status" aria-live="polite" className="font-semibold">
                {filteredRows.length
                  ? `${filteredRows.length.toLocaleString()}語中 ${startIdx + 1}〜${Math.min(startIdx + PAGE_SIZE, filteredRows.length)}語を表示`
                  : '該当する単語はありません。検索条件を変えてください。'}
              </p>
              <a
                href="./chinese-vocabulary.csv"
                download
                className="font-bold text-indigo-600 underline underline-offset-2 hover:text-indigo-800"
              >
                元のCSVをダウンロード
              </a>
            </div>
          </div>
        )}

        {mode === 'list' && (
          <div className="space-y-5">
            {/* View toolbar: cards / flashcard / table + hide-for-recall sheet */}
            <div className="flex flex-wrap items-center justify-between gap-3 rounded-xl border border-slate-200 bg-white px-4 py-3 shadow-xs">
              <div className="flex flex-wrap items-center gap-1.5" role="group" aria-label="表示形式">
                {([
                  ['cards', 'カード', <LayoutGridIcon key="g" className="h-3.5 w-3.5" />],
                  ['flashcard', 'フラッシュカード', <RotateCcwIcon key="f" className="h-3.5 w-3.5" />],
                  ['table', '一覧表', <TableIcon key="t" className="h-3.5 w-3.5" />],
                ] as const).map(([id, label, icon]) => (
                  <button
                    key={id}
                    type="button"
                    aria-pressed={listView === id}
                    onClick={() => setListView(id)}
                    className={`inline-flex cursor-pointer items-center gap-1.5 rounded-lg border px-3 py-1.5 text-xs font-bold transition ${
                      listView === id
                        ? 'border-indigo-600 bg-indigo-600 text-white'
                        : 'border-slate-200 bg-slate-50 text-slate-700 hover:bg-slate-100'
                    }`}
                  >
                    {icon}
                    {label}
                  </button>
                ))}
              </div>

              {listView !== 'flashcard' && (
                <div className="flex flex-wrap items-center gap-2">
                  <button
                    type="button"
                    aria-pressed={hidePinyin}
                    onClick={() => { setHidePinyin(v => !v); setRevealedKeys(new Set()); }}
                    className={`inline-flex cursor-pointer items-center gap-1.5 rounded-lg border px-3 py-1.5 text-xs font-bold transition ${
                      hidePinyin
                        ? 'border-rose-300 bg-rose-50 text-rose-700'
                        : 'border-slate-200 bg-white text-slate-600 hover:bg-slate-50'
                    }`}
                  >
                    {hidePinyin ? <EyeOffIcon className="h-3.5 w-3.5" /> : <EyeIcon className="h-3.5 w-3.5" />}
                    ピンインを隠す
                  </button>
                  <button
                    type="button"
                    aria-pressed={hideMeaning}
                    onClick={() => { setHideMeaning(v => !v); setRevealedKeys(new Set()); }}
                    className={`inline-flex cursor-pointer items-center gap-1.5 rounded-lg border px-3 py-1.5 text-xs font-bold transition ${
                      hideMeaning
                        ? 'border-rose-300 bg-rose-50 text-rose-700'
                        : 'border-slate-200 bg-white text-slate-600 hover:bg-slate-50'
                    }`}
                  >
                    {hideMeaning ? <EyeOffIcon className="h-3.5 w-3.5" /> : <EyeIcon className="h-3.5 w-3.5" />}
                    意味を隠す
                  </button>
                </div>
              )}
            </div>

            {filteredRows.length === 0 ? (
              <p className="rounded-2xl border border-slate-200 bg-white p-10 text-center text-sm text-slate-500">
                条件に一致する単語が見つかりませんでした。
              </p>
            ) : listView === 'flashcard' && flashRow ? (
              <div className="mx-auto max-w-xl space-y-4">
                <div className="flex items-center justify-between text-xs font-bold text-slate-500">
                  <span className="font-mono tabular-nums">
                    {flashIndex + 1} / {filteredRows.length.toLocaleString()}
                  </span>
                  <div className="flex gap-2">
                    <button
                      type="button"
                      onClick={() => {
                        setFlashOrder(shuffle(filteredRows.map((_, i) => i)));
                        setFlashIndex(0);
                        setFlashFlipped(false);
                      }}
                      className="cursor-pointer rounded-lg border border-slate-300 bg-white px-3 py-1 text-xs font-semibold text-slate-700 hover:bg-slate-50"
                    >
                      シャッフル
                    </button>
                    <button
                      type="button"
                      onClick={() => playSpeech(flashRow[3])}
                      className="inline-flex cursor-pointer items-center gap-1 rounded-lg bg-emerald-600 px-3 py-1 text-xs font-bold text-white hover:bg-emerald-500"
                    >
                      <VolumeIcon className="h-3.5 w-3.5" />
                      発音
                    </button>
                  </div>
                </div>

                <div className="flip-perspective">
                  <button
                    type="button"
                    aria-label={flashFlipped ? 'カードを表面に戻す' : 'カードをめくって答えを表示'}
                    onClick={() => setFlashFlipped(f => !f)}
                    className={`flip-inner block h-[290px] w-full cursor-pointer text-left focus:outline-none ${flashFlipped ? 'is-flipped' : ''}`}
                  >
                    {/* Front */}
                    <div className="flip-face absolute inset-0 flex flex-col items-center justify-center rounded-2xl border-2 border-slate-200 bg-white p-8 shadow-md">
                      <div className="flex flex-wrap items-center justify-center gap-1.5">
                        <span className="rounded-full bg-slate-100 px-2.5 py-0.5 font-mono text-[11px] font-bold text-slate-500">
                          #{flashRow[0]} · 段階 {flashRow[1]}
                        </span>
                        <span className={`rounded-full border px-2.5 py-0.5 text-[11px] font-bold ${hskBadgeInfo(flashRow[10]).className}`}>
                          {hskBadgeInfo(flashRow[10]).label}
                        </span>
                        {flashRow[11] && (
                          <span className="rounded-full bg-slate-100 px-2 py-0.5 text-[11px] font-semibold text-slate-600">
                            {flashRow[11]}
                          </span>
                        )}
                      </div>
                      <p lang="zh-Hans" className="mt-5 text-5xl font-black text-slate-900">{flashRow[3]}</p>
                      <p className="mt-6 text-xs font-semibold text-slate-400">クリックで裏返してピンイン・意味を確認</p>
                    </div>
                    {/* Back */}
                    <div className="flip-face flip-back absolute inset-0 flex flex-col items-center justify-center rounded-2xl border-2 border-indigo-400 bg-indigo-50 p-8 text-center shadow-md">
                      <p lang="zh-Latn-pinyin" className="text-xl font-bold text-indigo-700">{flashRow[4]}</p>
                      <p className="mt-2 text-2xl font-black text-slate-900">{flashRow[5]}</p>
                      <div className="mt-4 w-full rounded-xl bg-white/90 px-4 py-3 text-sm">
                        <p lang="zh-Hans" className="font-semibold text-slate-900">{flashRow[6]}</p>
                        <p className="mt-1 text-xs text-slate-600">{flashRow[7]}</p>
                      </div>
                    </div>
                  </button>
                </div>

                <div className="flex items-center justify-between gap-3">
                  <button
                    type="button"
                    disabled={flashIndex === 0}
                    onClick={() => { setFlashIndex(i => Math.max(0, i - 1)); setFlashFlipped(false); }}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-5 py-2.5 text-sm font-bold text-slate-800 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-40"
                  >
                    ← 前のカード
                  </button>
                  <button
                    type="button"
                    onClick={() => setFlashFlipped(f => !f)}
                    className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white hover:bg-indigo-500"
                  >
                    {flashFlipped ? '表に戻す' : '答えを見る'}
                  </button>
                  <button
                    type="button"
                    disabled={flashIndex >= filteredRows.length - 1}
                    onClick={() => { setFlashIndex(i => Math.min(filteredRows.length - 1, i + 1)); setFlashFlipped(false); }}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-5 py-2.5 text-sm font-bold text-slate-800 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-40"
                  >
                    次のカード →
                  </button>
                </div>
              </div>
            ) : listView === 'table' ? (
              <>
                <div className="overflow-x-auto rounded-2xl border border-slate-200 bg-white shadow-xs">
                  <table className="w-full text-left text-sm">
                    <thead className="bg-slate-900 text-xs text-slate-200">
                      <tr>
                        <th className="px-3.5 py-3">#</th>
                        <th className="px-3.5 py-3">級</th>
                        <th className="px-3.5 py-3">単語</th>
                        <th className="px-3.5 py-3">ピンイン</th>
                        <th className="px-3.5 py-3">意味</th>
                        <th className="px-3.5 py-3">例文</th>
                        <th className="px-3.5 py-3 text-center">音声</th>
                      </tr>
                    </thead>
                    <tbody className="divide-y divide-slate-200">
                      {pageRows.map(row => {
                        const badge = hskBadgeInfo(row[10]);
                        return (
                        <tr key={row[0]} className="hover:bg-slate-50">
                          <td className="px-3.5 py-2.5 font-mono text-xs text-slate-400">{row[0]}</td>
                          <td className="px-3.5 py-2.5 whitespace-nowrap">
                            <span className={`inline-block rounded-full border px-2 py-0.5 text-[10px] font-bold ${badge.className}`}>
                              {badge.label}
                            </span>
                            {row[11] && <span className="mt-0.5 block text-[10px] text-slate-500">{row[11]}</span>}
                          </td>
                          <td lang="zh-Hans" className="px-3.5 py-2.5 text-lg font-bold text-slate-900">{row[3]}</td>
                          <td
                            lang="zh-Latn-pinyin"
                            onClick={() => hidePinyin && toggleReveal(`p-${row[0]}`)}
                            className={`px-3.5 py-2.5 text-xs font-semibold text-indigo-700 ${
                              isPinyinBlurred(row[0]) ? 'cursor-pointer select-none blur-xs hover:blur-none' : ''
                            }`}
                          >
                            {row[4]}
                          </td>
                          <td
                            onClick={() => hideMeaning && toggleReveal(`m-${row[0]}`)}
                            className={`px-3.5 py-2.5 text-xs font-medium text-slate-900 ${
                              isMeaningBlurred(row[0]) ? 'cursor-pointer select-none blur-xs hover:blur-none' : ''
                            }`}
                          >
                            {row[5]}
                          </td>
                          <td className="px-3.5 py-2.5 text-xs text-slate-600">
                            <span lang="zh-Hans" className="block text-slate-900">{row[6]}</span>
                            <span className="block">{row[7]}</span>
                          </td>
                          <td className="px-3.5 py-2.5 text-center">
                            <button
                              type="button"
                              aria-label={`${row[3]}を再生`}
                              onClick={() => playSpeech(row[3])}
                              className="inline-flex h-8 w-8 cursor-pointer items-center justify-center rounded-lg border border-slate-200 bg-slate-50 text-emerald-700 hover:bg-emerald-50"
                            >
                              <VolumeIcon className="h-4 w-4" />
                            </button>
                          </td>
                        </tr>
                        );
                      })}
                    </tbody>
                  </table>
                </div>
                <nav aria-label="ページ移動" className="flex items-center justify-center gap-4">
                  <button
                    type="button"
                    disabled={safePage === 0}
                    onClick={() => setPage(Math.max(0, safePage - 1))}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-bold text-slate-800 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-45"
                  >
                    前へ
                  </button>
                  <span className="font-mono text-sm font-bold text-slate-600">{safePage + 1} / {pages}</span>
                  <button
                    type="button"
                    disabled={safePage >= pages - 1}
                    onClick={() => setPage(Math.min(pages - 1, safePage + 1))}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-bold text-slate-800 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-45"
                  >
                    次へ
                  </button>
                </nav>
              </>
            ) : (
              <>
                <section aria-label="単語一覧" className="grid gap-4 sm:grid-cols-2 lg:grid-cols-3">
                  {pageRows.map(row => (
                    <article
                      key={row[0]}
                      className="flex flex-col rounded-2xl border border-slate-200 bg-white p-5 shadow-xs transition hover:border-indigo-200 hover:shadow-md"
                    >
                      <div className="flex items-start justify-between gap-2">
                        <div className="min-w-0">
                          <h2 lang="zh-Hans" className="text-3xl font-black text-slate-900">{row[3]}</h2>
                          <p
                            lang="zh-Latn-pinyin"
                            onClick={() => hidePinyin && toggleReveal(`p-${row[0]}`)}
                            title={hidePinyin ? 'クリックで表示切替' : undefined}
                            className={`mt-1 text-sm font-bold text-indigo-600 transition ${
                              isPinyinBlurred(row[0]) ? 'cursor-pointer select-none rounded bg-slate-100 px-1.5 blur-xs hover:blur-none' : ''
                            }`}
                          >
                            {row[4]}
                          </p>
                        </div>
                        <div className="flex items-center gap-1.5">
                          <span className="rounded-md bg-slate-100 px-2 py-0.5 font-mono text-[11px] font-bold text-slate-500">
                            #{row[0]}
                          </span>
                          <button
                            type="button"
                            aria-label={`${row[3]}を発音`}
                            onClick={() => playSpeech(row[3])}
                            className="inline-flex h-8 w-8 cursor-pointer items-center justify-center rounded-lg border border-emerald-200 bg-emerald-50 text-emerald-700 transition hover:bg-emerald-100"
                          >
                            <VolumeIcon className="h-4 w-4" />
                          </button>
                        </div>
                      </div>

                      <p
                        onClick={() => hideMeaning && toggleReveal(`m-${row[0]}`)}
                        title={hideMeaning ? 'クリックで表示切替' : undefined}
                        className={`mt-2 text-base font-bold text-slate-900 transition ${
                          isMeaningBlurred(row[0]) ? 'cursor-pointer select-none rounded bg-slate-100 px-1.5 blur-xs hover:blur-none' : ''
                        }`}
                      >
                        {row[5]}
                      </p>

                      <div className="mt-2 flex flex-wrap items-center gap-1.5 text-[11px] font-semibold text-slate-500">
                        <span className={`rounded-full border px-2 py-0.5 text-[10px] font-bold ${hskBadgeInfo(row[10]).className}`}>
                          {hskBadgeInfo(row[10]).label}
                        </span>
                        {row[11] && (
                          <span className="rounded-md bg-slate-100 px-1.5 py-0.5 text-[10px] font-semibold text-slate-600">
                            {row[11]}
                          </span>
                        )}
                        <span>段階 {row[1]} · {row[2]}</span>
                      </div>

                      <div className="mt-3 flex items-start justify-between gap-2 rounded-xl bg-slate-50 px-3.5 py-2.5 text-sm">
                        <div className="min-w-0">
                          <p lang="zh-Hans" className="font-medium text-slate-900">{row[6]}</p>
                          <p className="mt-0.5 text-xs text-slate-600">{row[7]}</p>
                        </div>
                        {row[6] && (
                          <button
                            type="button"
                            aria-label={`${row[3]}の例文を発音`}
                            onClick={() => playSpeech(row[6])}
                            className="mt-0.5 inline-flex h-7 w-7 shrink-0 cursor-pointer items-center justify-center rounded-md text-slate-400 hover:bg-slate-200 hover:text-emerald-700"
                          >
                            <VolumeIcon className="h-3.5 w-3.5" />
                          </button>
                        )}
                      </div>

                      <p className="mt-auto pt-2.5 text-[11px] text-slate-400">出典区分：{row[8]}　{row[9]}</p>
                    </article>
                  ))}
                </section>
                <nav aria-label="ページ移動" className="flex items-center justify-center gap-4">
                  <button
                    type="button"
                    disabled={safePage === 0}
                    onClick={() => setPage(Math.max(0, safePage - 1))}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-bold text-slate-800 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-45"
                  >
                    前へ
                  </button>
                  <span className="font-mono text-sm font-bold text-slate-600">{safePage + 1} / {pages}</span>
                  <button
                    type="button"
                    disabled={safePage >= pages - 1}
                    onClick={() => setPage(Math.min(pages - 1, safePage + 1))}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-bold text-slate-800 hover:bg-slate-50 disabled:cursor-not-allowed disabled:opacity-45"
                  >
                    次へ
                  </button>
                </nav>
              </>
            )}
          </div>
        )}

        {mode === 'quiz' && (
          <section aria-label="単語テスト" className="space-y-5">
            <div className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-xs">
              <div className="flex flex-wrap items-center justify-between gap-2">
                <h2 className="text-lg font-extrabold text-slate-900">単語テスト</h2>
                <span className="inline-flex items-center gap-1 rounded-full bg-slate-100 px-2.5 py-0.5 text-[11px] font-semibold text-slate-600">
                  <KeyboardIcon className="h-3.5 w-3.5" />
                  1〜4 で選択 / Enter で次へ
                </span>
              </div>
              <p className="text-xs text-slate-500">上の検索・HSK 3.0 級・段階・用途の条件を出題範囲にします。選択肢は全{CHINESE_VOCABULARY.length.toLocaleString()}語から作成します。</p>
              <div className="grid max-w-xl gap-3 sm:grid-cols-2">
                <label className="grid gap-1 text-xs font-bold text-slate-600">
                  出題形式
                  <select
                    value={quizDir}
                    onChange={e => {
                      setQuizDir(e.target.value as QuizDirection);
                      notifyQuizFilterChange();
                    }}
                    className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                  >
                    <option value="zh-ja">中国語単語 → 日本語</option>
                    <option value="ja-zh">日本語 → 中国語単語</option>
                    <option value="zh-pinyin">中国語単語 → ピンイン</option>
                    <option value="pinyin-zh">ピンイン → 中国語単語</option>
                    <option value="example-zh-ja">中国語例文 → 日本語例文</option>
                    <option value="example-ja-zh">日本語例文 → 中国語例文</option>
                  </select>
                </label>
                <label className="grid gap-1 text-xs font-bold text-slate-600">
                  問題数
                  <select
                    value={quizCount}
                    onChange={e => {
                      setQuizCount(Number(e.target.value));
                      notifyQuizFilterChange();
                    }}
                    className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                  >
                    <option value={10}>10問</option>
                    <option value={20}>20問</option>
                    <option value={50}>50問</option>
                  </select>
                </label>
              </div>
              <p aria-live="polite" className="text-xs font-medium text-slate-600">
                {quizAvailable
                  ? `現在の条件で出題できる問題は${quizAvailable.toLocaleString()}問です。${Math.min(quizAvailable, quizCount)}問を出題します。`
                  : '現在の条件では出題できる単語がありません。検索条件を変更してください。'}
              </p>
              {quizSettingsNote && <p role="status" className="text-xs font-semibold text-sky-700">{quizSettingsNote}</p>}
              <div className="flex flex-wrap gap-3">
                <button
                  type="button"
                  disabled={quizAvailable === 0}
                  onClick={() => beginQuiz(filteredRows, quizDir, quizCount)}
                  className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white shadow-xs transition hover:bg-indigo-500 disabled:cursor-not-allowed disabled:opacity-45"
                >
                  {quiz?.active ? '新しい設定で再開始' : quiz ? '新しいテストを開始' : 'テスト開始'}
                </button>
                {quiz?.active && (
                  <button
                    type="button"
                    onClick={() => { setQuiz(null); setQuizSettingsNote('テストを終了しました。'); }}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2.5 text-sm font-semibold text-slate-700 hover:bg-slate-50"
                  >
                    テストを終了
                  </button>
                )}
              </div>
            </div>

            {quiz && (
              <div aria-live="polite" className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
                {quiz.active && quiz.index < quiz.questions.length ? (() => {
                  const row = quiz.questions[quiz.index]!;
                  const fmt = FORMATS[quiz.dir];
                  const isCorrect = quiz.selected === (row[fmt.answerIndex] ?? '').trim();
                  const answeredCount = quiz.index + (quiz.selected !== null ? 1 : 0);
                  const pctBar = Math.round((answeredCount / quiz.questions.length) * 100);
                  return (
                    <>
                      <div className="space-y-2">
                        <div className="flex flex-wrap items-center justify-between gap-2 text-xs font-bold">
                          <span className="font-mono text-slate-500">
                            第 {quiz.index + 1} / {quiz.questions.length} 問 · 正解 {quiz.correct} 問
                          </span>
                          <div className="flex items-center gap-2">
                            {quiz.streak >= 2 && (
                              <span className="rounded-full bg-amber-100 px-2.5 py-0.5 text-[11px] font-bold text-amber-800">
                                🔥 {quiz.streak}連続正解
                              </span>
                            )}
                            {answeredCount > 0 && (
                              <span className="rounded-full bg-indigo-50 px-2.5 py-0.5 font-mono text-[11px] font-bold text-indigo-700">
                                正答率 {Math.round((quiz.correct / answeredCount) * 100)}%
                              </span>
                            )}
                          </div>
                        </div>
                        <div className="h-2 overflow-hidden rounded-full bg-slate-100">
                          <div className="h-full rounded-full bg-indigo-600 transition-all" style={{ width: `${pctBar}%` }} />
                        </div>
                      </div>

                      <h3 ref={quizTitleRef} tabIndex={-1} className="text-base font-bold text-slate-600 outline-none">{fmt.title}</h3>
                      <p lang={fmt.promptLang} className="text-3xl font-black text-slate-900 sm:text-4xl">{row[fmt.promptIndex]}</p>

                      <div aria-label="回答の選択肢" className="quiz-options grid gap-2.5 sm:grid-cols-2">
                        {quiz.choices.map((choice, cIdx) => (
                          <button
                            key={choice}
                            type="button"
                            lang={fmt.answerLang}
                            disabled={quiz.selected !== null}
                            onClick={() => handleAnswerChoice(choice)}
                            className={`flex cursor-pointer items-center gap-3 rounded-xl border-2 px-4 py-3.5 text-left text-sm font-semibold transition disabled:cursor-default ${
                              quiz.selected === null
                                ? 'border-slate-200 bg-slate-50 text-slate-900 hover:border-indigo-400 hover:bg-indigo-50'
                                : choice === (row[fmt.answerIndex] ?? '').trim()
                                  ? 'border-emerald-500 bg-emerald-50 text-emerald-900'
                                  : choice === quiz.selected
                                    ? 'border-rose-500 bg-rose-50 text-rose-900'
                                    : 'border-slate-200 bg-white text-slate-400'
                            }`}
                          >
                            <span className="inline-flex h-6 w-6 shrink-0 items-center justify-center rounded-md bg-white/90 font-mono text-xs font-bold text-slate-500 shadow-2xs">
                              {cIdx + 1}
                            </span>
                            <span>{choice}</span>
                          </button>
                        ))}
                      </div>

                      {quiz.selected !== null && (
                        <div className={`space-y-2 rounded-xl border-2 p-4 text-sm ${
                          isCorrect ? 'border-emerald-300 bg-emerald-50/70' : 'border-rose-300 bg-rose-50/70'
                        }`}>
                          <div className="flex items-center justify-between gap-2">
                            <strong className={isCorrect ? 'text-emerald-800' : 'text-rose-800'}>
                              {isCorrect ? '正解！' : '不正解'}
                            </strong>
                            <button
                              type="button"
                              onClick={() => playSpeech(row[3])}
                              className="inline-flex cursor-pointer items-center gap-1 rounded-lg border border-slate-300 bg-white px-2.5 py-1 text-xs font-bold text-emerald-700 hover:bg-emerald-50"
                            >
                              <VolumeIcon className="h-3.5 w-3.5" />
                              発音を聞く
                            </button>
                          </div>
                          <p>正答：<strong>{row[fmt.answerIndex]}</strong></p>
                          <p className="flex flex-wrap items-center gap-2">
                            <span>単語：{row[3]}（{row[4]}）— {row[5]}</span>
                            <span className={`rounded-full border px-2 py-0.5 text-[10px] font-bold ${hskBadgeInfo(row[10]).className}`}>
                              {hskBadgeInfo(row[10]).label}
                            </span>
                            {row[11] && (
                              <span className="rounded-md bg-white px-1.5 py-0.5 text-[10px] font-semibold text-slate-600">
                                {row[11]}
                              </span>
                            )}
                          </p>
                          <p lang="zh-Hans">{row[6]}</p>
                          <p className="text-slate-600">{row[7]}</p>
                          <button
                            ref={quizNextRef}
                            type="button"
                            onClick={advanceQuiz}
                            className="mt-2 cursor-pointer rounded-xl bg-indigo-600 px-5 py-2 text-sm font-bold text-white hover:bg-indigo-500"
                          >
                            {quiz.index + 1 === quiz.questions.length ? '結果を見る' : '次の問題へ'}
                          </button>
                        </div>
                      )}
                    </>
                  );
                })() : (
                  <div className="space-y-4">
                    <h3 ref={quizTitleRef} tabIndex={-1} className="text-xl font-black text-slate-900 outline-none">テスト結果</h3>
                    <div className="flex flex-wrap items-center gap-4">
                      <p className="quiz-score text-xl font-extrabold text-emerald-700">
                        {quiz.questions.length}問中 {quiz.correct}問正解（正答率 {Math.round((quiz.correct / quiz.questions.length) * 100)}%）
                      </p>
                      {quiz.maxStreak >= 2 && (
                        <span className="rounded-full bg-amber-100 px-3 py-1 text-xs font-bold text-amber-800">
                          最大 {quiz.maxStreak} 連続正解
                        </span>
                      )}
                    </div>
                    {quiz.wrong.length > 0 ? (
                      <>
                        <h4 className="text-sm font-bold text-slate-900">間違えた単語</h4>
                        <ul className="space-y-1.5 rounded-xl border border-slate-200 bg-slate-50 p-4 text-sm text-slate-800">
                          {quiz.wrong.map(row => (
                            <li key={row[0]} className="flex items-center justify-between gap-2">
                              <span>
                                <strong>{row[3]}</strong>（{row[4]}）— {row[5]}｜{row[6]} / {row[7]}
                              </span>
                              <button
                                type="button"
                                aria-label={`${row[3]}を再生`}
                                onClick={() => playSpeech(row[3])}
                                className="inline-flex h-7 w-7 shrink-0 cursor-pointer items-center justify-center rounded-md border border-slate-200 bg-white text-emerald-700 hover:bg-emerald-50"
                              >
                                <VolumeIcon className="h-3.5 w-3.5" />
                              </button>
                            </li>
                          ))}
                        </ul>
                        <button
                          type="button"
                          onClick={() => beginQuiz(quiz.wrong.slice(), quiz.dir, quiz.wrong.length)}
                          className="cursor-pointer rounded-xl bg-rose-600 px-5 py-2.5 text-sm font-bold text-white hover:bg-rose-500"
                        >
                          間違えた語だけ再テスト
                        </button>
                      </>
                    ) : (
                      <p className="text-sm font-bold text-emerald-700">全問正解です。</p>
                    )}
                  </div>
                )}
              </div>
            )}
          </section>
        )}

        {(mode === 'dictation' || mode === 'shadowing') && (
          <section aria-label="音声練習" className="space-y-5">
            <div className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-xs">
              <h2 className="text-lg font-extrabold text-slate-900">
                {mode === 'shadowing' ? 'シャドーイング' : 'ディクテーション'}
              </h2>
              <p className="text-xs text-slate-500">上の検索・HSK 3.0 級・段階・用途で練習範囲を絞れます。音声は端末の中国語音声を使用します。</p>
              <div className="grid gap-3 sm:grid-cols-2 lg:grid-cols-4">
                <label className="grid gap-1 text-xs font-bold text-slate-600">
                  出題内容
                  <select
                    value={practiceKind}
                    onChange={e => setPracticeKind(e.target.value as 'sentence' | 'word')}
                    className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                  >
                    <option value="sentence">例文</option>
                    <option value="word">単語</option>
                  </select>
                </label>
                <label className="grid gap-1 text-xs font-bold text-slate-600">
                  問題数
                  <select
                    value={practiceCount}
                    onChange={e => setPracticeCount(e.target.value)}
                    className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900"
                  >
                    <option value="10">10</option>
                    <option value="20">20</option>
                    <option value="50">50</option>
                    <option value="100">100</option>
                    <option value="all">すべて</option>
                  </select>
                </label>
                <label className="grid gap-1 text-xs font-bold text-slate-600">
                  中国語音声
                  <select
                    disabled={voices.length === 0}
                    value={selectedVoice}
                    onChange={e => setSelectedVoice(e.target.value)}
                    className="rounded-xl border border-slate-300 bg-slate-50 px-3 py-2 text-sm font-normal text-slate-900 disabled:opacity-50"
                  >
                    {voices.map(v => (
                      <option key={v.voiceURI} value={v.voiceURI}>{v.name} ({v.lang})</option>
                    ))}
                  </select>
                </label>
                <div className="grid gap-1 text-xs font-bold text-slate-600">
                  <span>再生速度</span>
                  <div role="group" aria-label="再生速度" className="grid grid-cols-4 gap-1 rounded-xl border border-slate-300 bg-slate-50 p-1">
                    {SPEED_OPTIONS.map(opt => (
                      <button
                        key={opt.value}
                        type="button"
                        aria-pressed={practiceSpeed === opt.value}
                        onClick={() => setPracticeSpeed(opt.value)}
                        className={`cursor-pointer rounded-lg py-1 font-mono text-[11px] font-bold transition ${
                          practiceSpeed === opt.value
                            ? 'bg-indigo-600 text-white'
                            : 'text-slate-600 hover:bg-slate-200'
                        }`}
                      >
                        {opt.label}
                      </button>
                    ))}
                  </div>
                </div>
              </div>
              <p aria-live="polite" className="text-xs font-medium text-slate-600">
                現在の条件で {practiceCandidates.length.toLocaleString()} 問練習できます。設定変更は再開始時に反映されます。
              </p>
              {audioStatus && <p role="status" className="text-xs font-semibold text-rose-600">{audioStatus}</p>}
              <div className="flex flex-wrap gap-3">
                <button
                  type="button"
                  disabled={practiceCandidates.length === 0}
                  onClick={() => {
                    const limit = practiceCount === 'all' ? practiceCandidates.length : Number(practiceCount);
                    beginPractice(practiceCandidates, practiceKind, limit, mode);
                  }}
                  className="cursor-pointer rounded-xl bg-indigo-600 px-5 py-2.5 text-sm font-bold text-white shadow-xs transition hover:bg-indigo-500 disabled:cursor-not-allowed disabled:opacity-45"
                >
                  練習を開始
                </button>
                {practice && !practice.finished && (
                  <button
                    type="button"
                    onClick={() => { stopSpeech(); setPractice(null); }}
                    className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2.5 text-sm font-semibold text-slate-700 hover:bg-slate-50"
                  >
                    練習を終了
                  </button>
                )}
              </div>
            </div>

            {practice && (
              <section className="space-y-4 rounded-2xl border border-slate-200 bg-white p-6 shadow-sm">
                {practice.finished ? (
                  <div className="space-y-3">
                    <h3 className="text-xl font-black text-slate-900">練習終了</h3>
                    {practice.mode === 'dictation' && (
                      <>
                        <p className="text-sm font-bold text-slate-800">{practice.questions.length} 問中 {practice.correct} 問正解</p>
                        {practice.wrong.length > 0 && (
                          <button
                            type="button"
                            onClick={() => beginPractice(practice.wrong, practice.kind, practice.wrong.length, 'dictation')}
                            className="cursor-pointer rounded-xl border border-rose-300 bg-rose-50 px-4 py-2 text-sm font-bold text-rose-700 hover:bg-rose-100"
                          >
                            間違えた問題をもう一度
                          </button>
                        )}
                      </>
                    )}
                  </div>
                ) : (() => {
                  const row = practice.questions[practice.index]!;
                  const text = row[practice.kind === 'word' ? 3 : 6] ?? '';
                  const translation = row[practice.kind === 'word' ? 5 : 7] ?? '';
                  const progressPct = Math.round(((practice.index + (practice.checked ? 1 : 0)) / practice.questions.length) * 100);
                  const goNext = () => {
                    stopSpeech();
                    const nextIdx = practice.index + 1;
                    if (nextIdx >= practice.questions.length) {
                      setPractice({ ...practice, finished: true });
                    } else {
                      setPractice({
                        ...practice,
                        index: nextIdx,
                        answerInput: '',
                        checked: false,
                        revealed: false,
                        lastCorrect: false,
                      });
                    }
                  };
                  return (
                    <>
                      <div className="space-y-2">
                        <div className="flex justify-between text-xs font-bold text-slate-500">
                          <span className="font-mono">第 {practice.index + 1} / {practice.questions.length} 問</span>
                          <span className="font-mono">{progressPct}%</span>
                        </div>
                        <div className="h-2 overflow-hidden rounded-full bg-slate-100">
                          <div className="h-full rounded-full bg-emerald-500 transition-all" style={{ width: `${progressPct}%` }} />
                        </div>
                      </div>
                      <h3 className="text-lg font-extrabold text-slate-900">
                        第 {practice.index + 1} / {practice.questions.length} 問
                      </h3>
                      <div className="flex flex-wrap gap-2">
                        <button
                          type="button"
                          onClick={() => playSpeech(text)}
                          className="inline-flex cursor-pointer items-center gap-1.5 rounded-xl bg-emerald-600 px-4 py-2 text-sm font-bold text-white hover:bg-emerald-500"
                        >
                          <VolumeIcon className="h-4 w-4" />
                          音声を再生
                        </button>
                        <button
                          type="button"
                          onClick={stopSpeech}
                          className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-semibold text-slate-700 hover:bg-slate-50"
                        >
                          停止
                        </button>
                      </div>

                      {practice.mode === 'dictation' ? (
                        <form
                          onSubmit={(e: FormEvent) => {
                            e.preventDefault();
                            if (!practice.checked) checkDictation(false);
                          }}
                          className="space-y-3"
                        >
                          <label className="grid max-w-lg gap-1 text-sm font-semibold text-slate-800">
                            聞こえた中国語を入力
                            <input
                              type="text"
                              lang="zh-Hans"
                              autoComplete="off"
                              disabled={practice.checked}
                              value={practice.answerInput}
                              onChange={e => setPractice({ ...practice, answerInput: e.target.value })}
                              className="rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2.5 text-base text-slate-900 focus:border-indigo-500 focus:bg-white"
                            />
                          </label>
                          <div className="flex flex-wrap gap-2">
                            <button
                              type="submit"
                              disabled={practice.checked}
                              className="cursor-pointer rounded-xl bg-indigo-600 px-4 py-2 text-sm font-bold text-white disabled:opacity-45"
                            >
                              答え合わせ
                            </button>
                            <button
                              type="button"
                              disabled={practice.checked}
                              onClick={() => checkDictation(true)}
                              className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-semibold text-slate-700 hover:bg-slate-50 disabled:opacity-45"
                            >
                              答えを見る
                            </button>
                          </div>
                          {practice.checked && (
                            <div className={`space-y-1.5 rounded-xl border-2 p-4 text-sm ${
                              practice.lastCorrect ? 'border-emerald-300 bg-emerald-50/70' : 'border-rose-300 bg-rose-50/70'
                            }`}>
                              <strong className={practice.lastCorrect ? 'text-emerald-800' : 'text-rose-800'}>
                                {practice.lastCorrect ? '正解' : practice.revealed ? '答え' : 'もう一度確認しましょう'}
                              </strong>
                              <p lang="zh-Hans" className="text-lg font-bold text-slate-900">{text}</p>
                              <p className="text-slate-600">{translation}</p>
                              <button
                                type="button"
                                onClick={goNext}
                                className="mt-2 cursor-pointer rounded-xl bg-indigo-600 px-4 py-2 text-sm font-bold text-white"
                              >
                                {practice.index + 1 === practice.questions.length ? '結果を見る' : '次の問題'}
                              </button>
                            </div>
                          )}
                        </form>
                      ) : (
                        <div className="space-y-3">
                          <p className="text-xs text-slate-500">音声を聞きながら声に出して繰り返しましょう。</p>
                          <details open className="rounded-xl border border-slate-200 bg-slate-50 p-4">
                            <summary className="cursor-pointer text-sm font-bold text-slate-900">中国語と日本語を表示・非表示</summary>
                            <p lang="zh-Hans" className="mt-3 text-2xl font-black text-slate-900">{text}</p>
                            <p className="mt-1 text-sm text-slate-600">{translation}</p>
                          </details>
                          <button
                            type="button"
                            onClick={goNext}
                            className="cursor-pointer rounded-xl bg-indigo-600 px-4 py-2 text-sm font-bold text-white"
                          >
                            {practice.index + 1 === practice.questions.length ? '練習を終える' : '次の問題'}
                          </button>
                        </div>
                      )}
                    </>
                  );
                })()}
              </section>
            )}
          </section>
        )}

        <footer className="mt-10 border-t border-slate-200 pt-4 text-xs text-slate-500 space-y-1">
          <p>発音や例文の注意点は各単語に表示しています。</p>
          <p>HSK 3.0 準拠範囲：2025年11月発布《HSK 考试大纲》1〜5級（累計3,600項目・ユニーク3,557語）を収録。日本語訳・追加例文は学習用に独自作成しています。</p>
        </footer>
      </main>
    </SiteLayout>
  );
}
