import { fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { beforeEach, describe, expect, it } from 'vitest';
import { HomePage } from './HomePage';

describe('HomePage', () => {
  beforeEach(() => {
    window.localStorage.clear();
  });

  it('displays live KPI stats from localStorage and opens/filters/closes CommandPalette', async () => {
    const user = userEvent.setup();
    window.localStorage.setItem(
      'statistics-pre1-statlab-v1',
      JSON.stringify({
        scope: '2026',
        answers: {
          q1: { value: 0, correct: true, firstCorrect: true, tries: 1, at: '2026-12-01T00:00:00Z' },
          q2: { value: 1, correct: false, firstCorrect: false, tries: 1, at: '2026-12-02T00:00:00Z' },
        },
        learned: { prob: true },
        last: 'dist',
        exam: null,
      })
    );
    window.localStorage.setItem(
      'adaptive-study:v1:chinese:attempt:a1',
      JSON.stringify({ itemId: 'vocab-1', correct: true })
    );
    window.localStorage.setItem(
      'adaptive-study:v1:chinese:attempt:a2',
      JSON.stringify({ itemId: 'vocab-2', correct: false })
    );
    window.localStorage.setItem(
      'adaptive-study:v1:chinese:attempt:a3',
      JSON.stringify({ itemId: 'vocab-3', correct: true })
    );

    render(<HomePage />);

    const activityTerm = screen.getByText('累積学習アクティビティ');
    expect(activityTerm.parentElement?.textContent).toMatch(/5件/);

    const statAnsweredTerm = screen.getByText('統計学 解答済み');
    expect(statAnsweredTerm.parentElement?.textContent).toMatch(/2\/ 57|2 \/ 57|2\/57/);

    const statLearnedTerm = screen.getByText('統計学 理解チェック');
    expect(statLearnedTerm.parentElement?.textContent).toMatch(/1\s*\/\s*19章/);

    const chineseTerm = screen.getByText('中国語 記録回答');
    expect(chineseTerm.parentElement?.textContent).toMatch(/3件/);

    const resumeLink = screen.getByRole('link', { name: /統計学の続きから/ });
    expect(resumeLink).toHaveAttribute('href', 'learning/statistics-pre1-interactive.html#dist/lesson');

    // Open CommandPalette with Ctrl+K
    fireEvent.keyDown(window, { key: 'k', ctrlKey: true });
    expect(screen.getByRole('dialog', { name: 'クイック検索' })).toBeInTheDocument();

    const searchInput = screen.getByPlaceholderText('ページ・統計学の章・国名を検索...');
    await user.type(searchInput, '因果推論');
    expect(screen.getByText(/19 統計的因果推論/)).toBeInTheDocument();

    await user.keyboard('{Escape}');
    expect(screen.queryByRole('dialog', { name: 'クイック検索' })).not.toBeInTheDocument();
  });
});
