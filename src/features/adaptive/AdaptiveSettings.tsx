import { useState, type ChangeEvent, type FormEvent } from 'react';
import { downloadJson } from '@/lib/learningUtils';
import { isPlainRecord, MAX_IMPORT_ATTEMPTS, readBoundedJsonFile } from '@/lib/security';
import {
  clamp,
  GOALS,
  record,
  type AdaptiveCourse,
  type AdaptiveEvidenceInput,
  type AdaptiveSettings,
  type AdaptiveStore,
  type CompiledModel,
  type GoalKey,
} from './engine';

interface AdaptiveSettingsProps {
  course: AdaptiveCourse;
  model: CompiledModel;
  store: AdaptiveStore;
  settings: AdaptiveSettings;
  onSave: (next: AdaptiveSettings) => void;
  onImported: (message: string) => void;
}

export function AdaptiveSettingsView({
  course,
  model,
  store,
  settings,
  onSave,
  onImported,
}: AdaptiveSettingsProps) {
  const [minutes, setMinutes] = useState(String(settings.minutes));
  const [goal, setGoal] = useState<GoalKey>(settings.goal);
  const [topic, setTopic] = useState(settings.topic);
  const [examDate, setExamDate] = useState(settings.examDate);
  const [focus, setFocus] = useState(settings.focus);

  const availableTopics = course.topics.filter(entry =>
    model.available().some(item => item.topic === entry.id)
  );

  const handleSubmit = (event: FormEvent) => {
    event.preventDefault();
    const parsedMin = clamp(Number(minutes) || 15, 5, 90);
    onSave({ minutes: parsedMin, goal, topic, examDate, focus });
  };

  const handleExport = () => {
    downloadJson(
      `${course.id}-learning-history.json`,
      { format: 'adaptive-study-v1', subject: course.id, attempts: store.events() },
      1500
    );
  };

  const handleImport = async (event: ChangeEvent<HTMLInputElement>) => {
    const file = event.target.files?.[0];
    event.target.value = '';
    if (!file) return;
    try {
      const data = await readBoundedJsonFile(file);
      if (
        !isPlainRecord(data) ||
        data.format !== 'adaptive-study-v1' ||
        data.subject !== course.id ||
        !Array.isArray(data.attempts)
      ) {
        throw new Error('Invalid format');
      }
      if (data.attempts.length > MAX_IMPORT_ATTEMPTS) {
        throw new Error('Too many records');
      }
      let imported = 0;
      for (const entry of data.attempts) {
        if (
          isPlainRecord(entry) &&
          typeof entry.id === 'string' &&
          !store.read('attempt:' + entry.id) &&
          record(model, store, entry as unknown as AdaptiveEvidenceInput)
        ) {
          imported++;
        }
      }
      onImported(`回答履歴を ${imported} 件追加しました。`);
    } catch {
      onImported('この科目の回答履歴ファイル（5MB以下・有効なJSON）を選んでください。');
    }
  };

  return (
    <section className="rounded-xl border border-border bg-surface p-6 shadow-sm">
      <h1 tabIndex={-1} className="text-2xl font-bold text-ink outline-none">学習設定</h1>
      <form onSubmit={handleSubmit} className="mt-5 grid max-w-xl gap-4">
        <label className="grid gap-1.5 text-sm font-medium text-ink">
          利用できる時間（分）
          <input
            type="number"
            min={5}
            max={90}
            required
            value={minutes}
            onChange={e => setMinutes(e.target.value)}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          />
        </label>

        <label className="grid gap-1.5 text-sm font-medium text-ink">
          学習の目標
          <select
            value={goal}
            onChange={e => setGoal(e.target.value as GoalKey)}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          >
            {(Object.entries(GOALS) as [GoalKey, string][]).map(([key, label]) => (
              <option key={key} value={key}>{label}</option>
            ))}
          </select>
        </label>

        <label className="grid gap-1.5 text-sm font-medium text-ink">
          優先する範囲
          <select
            value={topic}
            onChange={e => setTopic(e.target.value)}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          >
            <option value="">すべて</option>
            {availableTopics.map(entry => (
              <option key={entry.id} value={entry.id}>{entry.title}</option>
            ))}
          </select>
        </label>

        <label className="grid gap-1.5 text-sm font-medium text-ink">
          試験・実践の予定日（任意）
          <input
            type="date"
            value={examDate}
            onChange={e => setExamDate(e.target.value)}
            className="rounded-lg border border-border-strong bg-surface px-3 py-2 text-sm text-ink"
          />
        </label>

        <label className="flex items-center gap-2.5 text-sm font-medium text-ink">
          <input
            type="checkbox"
            checked={focus}
            onChange={e => setFocus(e.target.checked)}
            className="h-4 w-4 accent-accent"
          />
          集中モード
        </label>

        <div className="pt-1">
          <button
            type="submit"
            className="cursor-pointer rounded-lg bg-accent px-5 py-2.5 text-sm font-semibold text-white transition hover:brightness-110"
          >
            設定を保存
          </button>
        </div>
      </form>

      <details className="mt-6 rounded-lg border border-border bg-paper/70 px-4 py-3">
        <summary className="cursor-pointer text-sm font-semibold text-ink">回答履歴のバックアップ</summary>
        <div className="mt-3 space-y-3 text-sm text-muted">
          <p>取り込みは記録 ID が異なる回答を追加します（最大5MB・50,000件）。</p>
          <div className="flex flex-wrap gap-3">
            <button
              type="button"
              onClick={handleExport}
              className="cursor-pointer rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink hover:bg-subtle"
            >
              回答履歴を書き出す
            </button>
            <label className="inline-flex cursor-pointer items-center rounded-lg border border-border-strong bg-surface px-4 py-2 text-sm font-semibold text-ink hover:bg-subtle">
              履歴を取り込む
              <input type="file" accept="application/json,.json" onChange={handleImport} className="sr-only" />
            </label>
          </div>
        </div>
      </details>
    </section>
  );
}
