import { useMemo, useState } from 'react';

interface DataTableProps {
  columns: string[];
  rows: Array<Array<string | number>>;
  caption?: string;
}

export function DataTable({ columns, rows, caption }: DataTableProps) {
  const [query, setQuery] = useState('');
  const [sortCol, setSortCol] = useState<number | null>(null);
  const [sortDir, setSortDir] = useState<'asc' | 'desc'>('asc');
  const [pageSize, setPageSize] = useState(10);
  const [page, setPage] = useState(0);

  const filtered = useMemo(() => {
    const q = query.trim().toLowerCase();
    if (!q) return rows;
    return rows.filter(row => row.some(cell => String(cell).toLowerCase().includes(q)));
  }, [rows, query]);

  const sorted = useMemo(() => {
    if (sortCol === null) return filtered;
    const copy = filtered.slice();
    copy.sort((a, b) => {
      const av = a[sortCol];
      const bv = b[sortCol];
      if (typeof av === 'number' && typeof bv === 'number') {
        return sortDir === 'asc' ? av - bv : bv - av;
      }
      return sortDir === 'asc'
        ? String(av ?? '').localeCompare(String(bv ?? ''), 'ja')
        : String(bv ?? '').localeCompare(String(av ?? ''), 'ja');
    });
    return copy;
  }, [filtered, sortCol, sortDir]);

  const totalPages = Math.max(1, Math.ceil(sorted.length / pageSize));
  const safePage = Math.min(page, totalPages - 1);
  const start = safePage * pageSize;
  const visible = sorted.slice(start, start + pageSize);

  const toggleSort = (colIdx: number) => {
    if (sortCol === colIdx) {
      setSortDir(d => (d === 'asc' ? 'desc' : 'asc'));
    } else {
      setSortCol(colIdx);
      setSortDir('asc');
    }
    setPage(0);
  };

  return (
    <div className="my-5 overflow-hidden rounded-xl border border-border bg-surface shadow-sm">
      <div className="flex flex-wrap items-center justify-between gap-3 border-b border-border bg-paper/70 px-4 py-3 text-xs">
        <label className="flex items-center gap-2 font-semibold text-muted">
          表示件数
          <select
            value={pageSize}
            onChange={e => { setPageSize(Number(e.target.value)); setPage(0); }}
            className="rounded border border-border-strong bg-surface px-2 py-1 text-ink"
          >
            {[10, 25, 50, 100].map(n => (
              <option key={n} value={n}>{n}</option>
            ))}
          </select>
        </label>
        <label className="flex items-center gap-2 font-semibold text-muted">
          検索
          <input
            type="search"
            value={query}
            onChange={e => { setQuery(e.target.value); setPage(0); }}
            placeholder="地域名・年などで絞り込み"
            className="w-48 rounded border border-border-strong bg-surface px-2.5 py-1 font-normal text-ink"
          />
        </label>
      </div>

      <div className="overflow-x-auto">
        <table className="w-full text-left text-xs">
          {caption && <caption className="sr-only">{caption}</caption>}
          <thead className="bg-subtle text-muted">
            <tr>
              <th scope="col" className="px-3 py-2.5 font-semibold">#</th>
              {columns.map((col, idx) => (
                <th key={col} scope="col" className="px-3 py-2.5">
                  <button
                    type="button"
                    onClick={() => toggleSort(idx)}
                    className="cursor-pointer font-bold text-ink hover:text-accent"
                  >
                    {col}{' '}
                    <span aria-hidden="true" className="text-[10px] text-muted">
                      {sortCol === idx ? (sortDir === 'asc' ? '▲' : '▼') : '↕'}
                    </span>
                  </button>
                </th>
              ))}
            </tr>
          </thead>
          <tbody className="divide-y divide-border">
            {visible.length === 0 ? (
              <tr>
                <td colSpan={columns.length + 1} className="px-4 py-6 text-center text-muted">
                  該当するデータがありません。
                </td>
              </tr>
            ) : (
              visible.map((row, idx) => (
                <tr key={`${start + idx}`} className="hover:bg-paper/60">
                  <td className="px-3 py-2 font-mono text-muted">{start + idx + 1}</td>
                  {row.map((cell, cIdx) => (
                    <td key={cIdx} className="px-3 py-2 font-mono text-ink">
                      {typeof cell === 'number' && !Number.isInteger(cell) ? cell.toFixed(4) : cell}
                    </td>
                  ))}
                </tr>
              ))
            )}
          </tbody>
        </table>
      </div>

      <div className="flex flex-wrap items-center justify-between gap-3 border-t border-border bg-paper/60 px-4 py-2.5 text-xs text-muted">
        <span role="status">
          {sorted.length.toLocaleString()}件中 {sorted.length ? start + 1 : 0}〜{Math.min(start + pageSize, sorted.length)}件を表示
        </span>
        <div className="flex items-center gap-2">
          <button
            type="button"
            disabled={safePage === 0}
            onClick={() => setPage(Math.max(0, safePage - 1))}
            className="cursor-pointer rounded border border-border-strong bg-surface px-2.5 py-1 font-semibold text-ink disabled:opacity-45"
          >
            前へ
          </button>
          <span className="font-mono font-semibold">{safePage + 1} / {totalPages}</span>
          <button
            type="button"
            disabled={safePage >= totalPages - 1}
            onClick={() => setPage(Math.min(totalPages - 1, safePage + 1))}
            className="cursor-pointer rounded border border-border-strong bg-surface px-2.5 py-1 font-semibold text-ink disabled:opacity-45"
          >
            次へ
          </button>
        </div>
      </div>
    </div>
  );
}
