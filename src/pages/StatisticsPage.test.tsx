import { act, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { beforeEach, describe, expect, it, vi } from 'vitest';
import { StatisticsPage } from './StatisticsPage';

describe('StatisticsPage', () => {
  beforeEach(() => {
    window.localStorage.clear();
    window.location.hash = '#home';
    vi.spyOn(window, 'confirm').mockReturnValue(true);
  });

  it('imports legacy history, switches scopes, renders SVG lab, drills, calculator (blocking injection), and exam', async () => {
    const user = userEvent.setup();
    const latest = new Date(Date.now() - 3 * 86_400_000).toISOString();
    window.localStorage.setItem(
      'statistics-pre1-statlab-v1',
      JSON.stringify({
        scope: '2026',
        answers: {
          q1: { value: 0, correct: false, firstCorrect: false, tries: 2, at: latest },
        },
        learned: { prob: true },
        last: 'prob',
        exam: null,
      })
    );

    render(<StatisticsPage />);
    expect(document.querySelectorAll('.course-card').length).toBeGreaterThanOrEqual(10);
    expect(document.querySelectorAll('[data-heatmap-chapter]')).toHaveLength(18);
    expect(document.querySelector('[data-heatmap-chapter="prob"]')?.textContent).toMatch(/済/);

    // Switch scope to 2027 to show causal chapter
    await user.selectOptions(screen.getByLabelText('受験日の出題範囲'), '2027');
    expect(screen.getAllByRole('button', { name: /因果推論/ }).length).toBeGreaterThanOrEqual(1);
    expect(document.querySelectorAll('[data-heatmap-chapter]')).toHaveLength(19);

    // Open prob lab and verify SVG chart + preset button
    act(() => {
      window.location.hash = '#prob/lab';
      window.dispatchEvent(new HashChangeEvent('hashchange'));
    });
    await waitFor(() => {
      expect(document.querySelector('svg[role="img"]')).toBeInTheDocument();
    });
    await user.click(screen.getByRole('button', { name: '一般的 15%' }));
    expect(screen.getByText('76.06%')).toBeInTheDocument();

    // Open practice room, drills, calculator
    act(() => {
      window.location.hash = '#practice';
      window.dispatchEvent(new HashChangeEvent('hashchange'));
    });
    await user.click(await screen.findByRole('button', { name: '計算ドリルを生成（6問）' }));
    expect(document.querySelectorAll('[data-drill]')).toHaveLength(6);

    const calcSummary = screen.getByText(/CBT用 簡易電卓/);
    await user.click(calcSummary);
    const calcInput = document.querySelector<HTMLInputElement>('[data-calc-input]')!;
    await user.click(screen.getByRole('button', { name: 'sqrt(' }));
    await user.type(calcInput, '16)');
    await user.click(document.querySelector<HTMLButtonElement>('[data-calc-run]')!);
    expect(document.querySelector('[data-calc-out]')?.textContent).toBe('4');

    await user.click(screen.getByRole('button', { name: 'C' }));
    expect(calcInput.value).toBe('');
    expect(document.querySelector('[data-calc-out]')?.textContent).toBe('');

    await user.type(calcInput, '(1.96/0.05)^2 * 0.25');
    await user.click(document.querySelector<HTMLButtonElement>('[data-calc-run]')!);
    expect(document.querySelector('[data-calc-out]')?.textContent).toBe('384.16');

    await user.clear(calcInput);
    await user.type(calcInput, 'process.exit(1)');
    await user.click(document.querySelector<HTMLButtonElement>('[data-calc-run]')!);
    expect(document.querySelector('[data-calc-out]')?.textContent).toMatch(/使用できる記号/);

    // Timed exam start & submit
    await user.click(screen.getByRole('button', { name: '25問・90分で開始' }));
    expect(document.querySelectorAll('[data-exam-index]')).toHaveLength(25);
    await user.click(screen.getByRole('button', { name: '提出して採点' }));
    expect(screen.getByText(/\/25問 正答/)).toBeInTheDocument();
  });

  it('rejects corrupt localStorage gracefully without throwing', () => {
    window.localStorage.setItem('statistics-pre1-statlab-v1', '{broken-json');
    render(<StatisticsPage />);
    expect(screen.getByText(/数式を、動かして理解する。/)).toBeInTheDocument();
  });
});
