import { useState } from 'react';
import { CheckIcon, CopyIcon } from './Icons';

interface CodeBlockProps {
  code: string;
  title?: string;
  defaultOpen?: boolean;
  language?: string;
}

export function CodeBlock({
  code,
  title = 'Rコード',
  defaultOpen = false,
  language = 'R',
}: CodeBlockProps) {
  const [open, setOpen] = useState(defaultOpen);
  const [copied, setCopied] = useState(false);

  const handleCopy = async () => {
    try {
      await navigator.clipboard?.writeText(code);
      setCopied(true);
      window.setTimeout(() => setCopied(false), 1800);
    } catch {
      setCopied(false);
    }
  };

  return (
    <details
      open={open}
      onToggle={e => setOpen((e.target as HTMLDetailsElement).open)}
      className="my-4 overflow-hidden rounded-xl border border-slate-800/80 bg-slate-950 shadow-sm"
    >
      <summary className="flex cursor-pointer select-none items-center justify-between gap-3 bg-slate-900 px-4 py-2.5 text-xs font-semibold text-slate-200 transition hover:bg-slate-800">
        <span className="truncate">{title}</span>
        <span className="flex items-center gap-2 shrink-0">
          <span className="rounded bg-slate-800 px-1.5 py-0.5 font-mono text-[10px] font-bold uppercase tracking-wide text-indigo-300">
            {language}
          </span>
          <span className="text-[10px] text-slate-400">{open ? '▲ 閉じる' : '▼ 開く'}</span>
        </span>
      </summary>
      <div className="relative border-t border-slate-800">
        <button
          type="button"
          onClick={handleCopy}
          aria-label="コードをコピー"
          className="absolute top-2.5 right-2.5 inline-flex cursor-pointer items-center gap-1 rounded-md border border-slate-700 bg-slate-800/90 px-2.5 py-1 text-[11px] font-semibold text-slate-200 transition hover:bg-slate-700"
        >
          {copied ? (
            <>
              <CheckIcon className="h-3.5 w-3.5 text-emerald-400" />
              <span className="text-emerald-300">コピー済み</span>
            </>
          ) : (
            <>
              <CopyIcon className="h-3.5 w-3.5" />
              <span>コピー</span>
            </>
          )}
        </button>
        <pre className="m-0 overflow-x-auto p-4 pr-24 font-mono text-[13px] leading-relaxed text-slate-100">
          <code>{code}</code>
        </pre>
      </div>
    </details>
  );
}
