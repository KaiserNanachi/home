import type { AdaptiveItem, AdaptiveQuestion, MasteryStatus, ResponseValue } from './engine';

export const formatDate = (value: number): string =>
  new Date(value).toLocaleString('ja-JP', { dateStyle: 'medium', timeStyle: 'short' });

export const percent = (n: number, total: number): string =>
  total ? `${Math.round((n / total) * 100)}%` : '未測定';

export const scoreText = (rate?: { correct: number; total: number; self: number }): string =>
  rate?.total ? `${rate.correct}/${rate.total}${rate.self ? `（自己評価 ${rate.self} 件）` : ''}` : '未測定';

export const displayAnswer = (question: AdaptiveQuestion, value: ResponseValue | null | undefined): string => {
  if (value == null) return '';
  if (question.options) {
    return (Array.isArray(value) ? value : [value])
      .map(idx => (typeof idx === 'number' ? question.options?.[idx] ?? '' : String(idx)))
      .join('／');
  }
  if (question.type === 'boolean' && typeof value === 'boolean') return value ? '正しい' : '誤り';
  return (Array.isArray(value) ? value : [value]).join('／');
};

export const uid = (): string =>
  typeof window !== 'undefined' && window.crypto?.randomUUID
    ? window.crypto.randomUUID()
    : `${Date.now().toString(36)}-${Math.random().toString(36).slice(2)}`;

export const startOfToday = (at: number = Date.now()): number => {
  const date = new Date(at);
  date.setHours(0, 0, 0, 0);
  return +date;
};

export const STATUS_COLORS: Record<MasteryStatus, { fill: string; stroke: string; text: string }> = {
  未学習: { fill: '#f1f5f9', stroke: '#cbd5e1', text: '#475569' },
  学習済み: { fill: '#e0f2fe', stroke: '#0284c7', text: '#0c4a6e' },
  再学習が必要: { fill: '#fff1f2', stroke: '#e11d48', text: '#9f1239' },
  習得済み: { fill: '#eef2ff', stroke: '#4f46e5', text: '#312e81' },
  長期定着済み: { fill: '#059669', stroke: '#047857', text: '#ffffff' },
};

export function itemDisplayTitle(item: AdaptiveItem): string {
  return item.mapTitle ?? item.title;
}
