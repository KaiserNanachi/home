import { useState, type ReactNode } from 'react';
import type { StatQuestion } from '@/data/statistics';
import { formatCalcResult } from '@/lib/learningUtils';
import type { StatAnswerEntry } from './adaptiveCourse';
import type { DrillQuestion } from './drills';

function renderInline(text: string): ReactNode[] {
  const parts: ReactNode[] = [];
  const regex = /【([^】]+)】/g;
  let lastIdx = 0;
  let match: RegExpExecArray | null;
  let key = 0;
  while ((match = regex.exec(text)) !== null) {
    if (match.index > lastIdx) parts.push(text.slice(lastIdx, match.index));
    parts.push(<strong key={key++}>【{match[1]}】</strong>);
    lastIdx = regex.lastIndex;
  }
  if (lastIdx < text.length) parts.push(text.slice(lastIdx));
  return parts;
}

export function RichText({ text }: { text: string }) {
  const blocks = String(text ?? '').split(/\n\n+/);
  return (
    <div className="space-y-2.5 text-sm leading-relaxed text-slate-800">
      {blocks.map((block, bIdx) => {
        const lines = block
          .split('\n')
          .map(l => l.trim())
          .filter(Boolean);
        if (!lines.length) return null;
        if (lines.every(l => l.startsWith('・'))) {
          return (
            <ul key={bIdx} className="list-disc space-y-1 pl-5">
              {lines.map((l, lIdx) => (
                <li key={lIdx}>{renderInline(l.slice(1).trim())}</li>
              ))}
            </ul>
          );
        }
        return (
          <p key={bIdx}>
            {lines.map((line, lIdx) => (
              <span key={lIdx}>
                {lIdx > 0 && <br />}
                {renderInline(line)}
              </span>
            ))}
          </p>
        );
      })}
    </div>
  );
}

export function InlineBold({ text }: { text: string }) {
  return <>{renderInline(text)}</>;
}

const CALC_KEYS = ['sqrt(', 'ln(', 'exp(', '^', '(', ')'];

export function CalcWidget() {
  const [expr, setExpr] = useState('');
  const [result, setResult] = useState('');

  const run = () => setResult(formatCalcResult(expr));

  return (
    <details className="my-3 rounded-2xl border border-slate-200 bg-white p-4 shadow-xs">
      <summary className="cursor-pointer text-sm font-extrabold text-slate-900">
        CBT用 簡易電卓（四則・√・ln・exp）
      </summary>
      <div className="mt-3 space-y-2.5">
        <div className="flex flex-wrap gap-1.5">
          {CALC_KEYS.map(tok => (
            <button
              key={tok}
              type="button"
              onClick={() => setExpr(prev => `${prev}${tok}`)}
              className="cursor-pointer rounded-lg border border-slate-300 bg-slate-50 px-2.5 py-1 font-mono text-xs font-bold text-slate-700 hover:bg-indigo-50 hover:text-indigo-700"
            >
              {tok}
            </button>
          ))}
          <button
            type="button"
            onClick={() => { setExpr(''); setResult(''); }}
            className="cursor-pointer rounded-lg border border-rose-200 bg-rose-50 px-2.5 py-1 font-mono text-xs font-bold text-rose-700 hover:bg-rose-100"
          >
            C
          </button>
        </div>

        <div className="flex flex-wrap items-center gap-2.5">
          <input
            type="text"
            data-calc-input=""
            value={expr}
            onChange={e => setExpr(e.target.value)}
            onKeyDown={e => {
              if (e.key === 'Enter') {
                e.preventDefault();
                run();
              }
            }}
            placeholder="例: (1.96/0.05)^2 * 0.25 または exp(0.5)"
            className="min-w-[220px] flex-1 rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2 font-mono text-sm text-slate-900 focus:border-indigo-500 focus:bg-white"
          />
          <button
            type="button"
            data-calc-run=""
            onClick={run}
            className="cursor-pointer rounded-xl bg-indigo-600 px-4 py-2 text-sm font-bold text-white hover:bg-indigo-500"
          >
            計算
          </button>
          <output
            data-calc-out=""
            className="min-w-[100px] rounded-xl bg-slate-900 px-3.5 py-2 text-center font-mono text-sm font-extrabold text-emerald-400"
          >
            {result}
          </output>
        </div>
      </div>
    </details>
  );
}

export function QuestionCard({
  question,
  saved,
  validateAnswer,
  onSubmitAnswer,
  onNotify,
}: {
  question: StatQuestion;
  saved: StatAnswerEntry | undefined;
  validateAnswer: (q: StatQuestion, value: string | number) => boolean;
  onSubmitAnswer: (q: StatQuestion, value: string | number) => void;
  onNotify: (msg: string) => void;
}) {
  const [selected, setSelected] = useState<string>('');
  const [hintOpen, setHintOpen] = useState(false);
  const [checkedValue, setCheckedValue] = useState<string | null>(null);

  const isCorrect = checkedValue !== null ? validateAnswer(question, checkedValue) : null;

  const handleCheck = () => {
    if (selected === '') {
      onNotify('解答を選択、または数値を入力してください。');
      return;
    }
    setCheckedValue(selected);
    onSubmitAnswer(question, selected);
  };

  return (
    <div data-question={question.id} className="my-4 space-y-3 rounded-2xl border border-slate-200 bg-white p-5 shadow-xs">
      <div className="flex flex-wrap items-center justify-between gap-2 text-xs font-bold">
        <span className="rounded-md bg-slate-100 px-2 py-0.5 font-mono text-slate-600">
          {question.id.toUpperCase()} / {question.type === 'mc' ? '5肢選択' : '数値入力'}
        </span>
        <span
          className={`rounded-full px-2.5 py-0.5 text-[11px] font-bold ${
            saved
              ? saved.correct
                ? 'bg-emerald-50 text-emerald-700'
                : 'bg-rose-50 text-rose-700'
              : 'bg-slate-100 text-slate-500'
          }`}
        >
          {saved ? (saved.correct ? '最新：正答' : '最新：要復習') : '未解答'}
        </span>
      </div>

      <div className="whitespace-pre-line text-sm font-semibold leading-relaxed text-slate-900">{question.t}</div>

      {question.type === 'mc' ? (
        <div className="grid gap-2">
          {(question.o ?? []).map((opt, idx) => {
            const valStr = String(idx);
            const highlight =
              checkedValue !== null
                ? idx === question.a
                  ? 'border-emerald-500 bg-emerald-50 text-emerald-900 font-bold'
                  : idx === Number(checkedValue) && !isCorrect
                    ? 'border-rose-500 bg-rose-50 text-rose-900'
                    : 'border-slate-200 bg-slate-50/50 text-slate-400'
                : selected === valStr
                  ? 'border-indigo-500 bg-indigo-50 text-indigo-950'
                  : 'border-slate-200 bg-slate-50 hover:border-slate-300 hover:bg-slate-100';
            return (
              <label key={idx} className={`flex cursor-pointer items-start gap-2.5 rounded-xl border-2 px-3.5 py-2.5 text-sm transition ${highlight}`}>
                <input
                  type="radio"
                  name={question.id}
                  value={valStr}
                  checked={selected === valStr}
                  onChange={() => setSelected(valStr)}
                  className="mt-1 h-4 w-4 accent-indigo-600"
                />
                <span>
                  {String.fromCharCode(65 + idx)}. {opt}
                </span>
              </label>
            );
          })}
        </div>
      ) : (
        <div>
          <label htmlFor={`answer-${question.id}`} className="sr-only">数値解答</label>
          <input
            id={`answer-${question.id}`}
            type="number"
            step="any"
            placeholder="数値を入力"
            value={selected}
            onChange={e => setSelected(e.target.value)}
            className="w-full max-w-xs rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2 text-sm text-slate-900 focus:border-indigo-500 focus:bg-white"
          />
        </div>
      )}

      <div className="flex flex-wrap gap-2.5">
        <button
          type="button"
          onClick={handleCheck}
          className="cursor-pointer rounded-xl bg-indigo-600 px-4 py-2 text-sm font-bold text-white hover:bg-indigo-500"
        >
          解答を確認
        </button>
        <button
          type="button"
          aria-expanded={hintOpen}
          onClick={() => setHintOpen(o => !o)}
          className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-semibold text-slate-700 hover:bg-slate-50"
        >
          ヒント
        </button>
      </div>

      {hintOpen && (
        <div className="rounded-xl border border-sky-200 bg-sky-50 px-3.5 py-2.5 text-xs text-slate-800">
          {question.h}
        </div>
      )}

      {checkedValue !== null && isCorrect !== null && (
        <div
          role="status"
          className={`space-y-1 rounded-xl border-2 px-4 py-3 text-sm ${
            isCorrect ? 'border-emerald-300 bg-emerald-50/70 text-slate-900' : 'border-rose-300 bg-rose-50/70 text-slate-900'
          }`}
        >
          <strong className={`block ${isCorrect ? 'text-emerald-800' : 'text-rose-800'}`}>
            {isCorrect ? '正答' : '要復習'}
          </strong>
          <p>{question.e}</p>
          <p className="text-xs font-bold text-slate-600">
            答え：{question.type === 'mc' ? `${String.fromCharCode(65 + question.a)}. ${question.o?.[question.a] ?? ''}` : question.a}
          </p>
        </div>
      )}
    </div>
  );
}

export function DrillCard({
  drill,
  index,
  onNotify,
}: {
  drill: DrillQuestion;
  index: number;
  onNotify: (msg: string) => void;
}) {
  const [inputVal, setInputVal] = useState('');
  const [hintOpen, setHintOpen] = useState(false);
  const [checked, setChecked] = useState<boolean | null>(null);

  const handleCheck = () => {
    if (inputVal === '') {
      onNotify('数値を入力してください。');
      return;
    }
    const ok = Number.isFinite(Number(inputVal)) && Math.abs(Number(inputVal) - drill.answer) <= drill.tolerance;
    setChecked(ok);
  };

  return (
    <div data-drill={index} className="my-4 space-y-3 rounded-2xl border border-slate-200 bg-white p-5 shadow-xs">
      <div className="flex flex-wrap items-center justify-between gap-2 text-xs font-bold">
        <span className="rounded-md bg-indigo-50 px-2 py-0.5 font-mono text-indigo-700">
          DRILL {index + 1} / {drill.title}
        </span>
        <span className="text-slate-400">変動数値問題</span>
      </div>
      <div className="text-sm font-semibold leading-relaxed text-slate-900">{drill.prompt}</div>
      <div>
        <label htmlFor={`drill-${index}`} className="sr-only">数値解答</label>
        <input
          id={`drill-${index}`}
          type="number"
          step="any"
          placeholder="数値を入力"
          value={inputVal}
          onChange={e => setInputVal(e.target.value)}
          className="w-full max-w-xs rounded-xl border border-slate-300 bg-slate-50 px-3.5 py-2 text-sm text-slate-900 focus:border-indigo-500 focus:bg-white"
        />
      </div>
      <div className="flex flex-wrap gap-2.5">
        <button
          type="button"
          onClick={handleCheck}
          className="cursor-pointer rounded-xl bg-indigo-600 px-4 py-2 text-sm font-bold text-white hover:bg-indigo-500"
        >
          解答を確認
        </button>
        <button
          type="button"
          aria-expanded={hintOpen}
          onClick={() => setHintOpen(o => !o)}
          className="cursor-pointer rounded-xl border border-slate-300 bg-white px-4 py-2 text-sm font-semibold text-slate-700 hover:bg-slate-50"
        >
          ヒント
        </button>
      </div>
      {hintOpen && (
        <div className="rounded-xl border border-sky-200 bg-sky-50 px-3.5 py-2.5 text-xs text-slate-800">
          {drill.hint}
        </div>
      )}
      {checked !== null && (
        <div
          role="status"
          className={`space-y-1 rounded-xl border-2 px-4 py-3 text-sm ${
            checked ? 'border-emerald-300 bg-emerald-50/70 text-slate-900' : 'border-rose-300 bg-rose-50/70 text-slate-900'
          }`}
        >
          <strong className={`block ${checked ? 'text-emerald-800' : 'text-rose-800'}`}>
            {checked ? '正答' : '要復習'}
          </strong>
          <p>{drill.explanation}</p>
          <p className="text-xs font-bold text-slate-600">答え：{drill.answer}</p>
        </div>
      )}
    </div>
  );
}
