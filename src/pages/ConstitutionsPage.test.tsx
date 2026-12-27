import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { beforeEach, describe, expect, it, vi } from 'vitest';
import { ConstitutionsPage } from './ConstitutionsPage';

describe('ConstitutionsPage', () => {
  beforeEach(() => {
    window.history.replaceState(null, '', '/learning/constitutions.html');
  });

  it('renders 8 countries, enforces 2-country limit with side-by-side compare toggle, copies excerpt, filters, and resets', async () => {
    const user = userEvent.setup();
    const writeText = vi.fn().mockResolvedValue(undefined);
    Object.defineProperty(navigator, 'clipboard', {
      configurable: true,
      value: { writeText },
    });

    render(<ConstitutionsPage />);

    expect(screen.getByText(/8 COUNTRIES/)).toBeInTheDocument();
    const countryButtons = [...document.querySelectorAll<HTMLButtonElement>('[data-country]')];
    expect(countryButtons).toHaveLength(8);
    const totalCards = document.querySelectorAll('.excerpt-card').length;
    expect(totalCards).toBeGreaterThanOrEqual(8);

    await user.click(countryButtons[0]!);
    await user.click(countryButtons[1]!);
    await user.click(countryButtons[2]!);
    expect(screen.getByText(/国は2か国まで選べます/)).toBeInTheDocument();
    expect(countryButtons[0]).toHaveAttribute('aria-pressed', 'true');
    expect(countryButtons[1]).toHaveAttribute('aria-pressed', 'true');
    expect(countryButtons[2]).toHaveAttribute('aria-pressed', 'false');

    // Side-by-side comparison mode active by default for 2 countries
    expect(document.querySelector('[data-compare-grid="true"]')).toBeInTheDocument();
    const filteredCount = document.querySelectorAll('.excerpt-card').length;
    expect(filteredCount).toBeGreaterThan(0);
    expect(filteredCount).toBeLessThan(totalCards);

    await user.click(screen.getByRole('button', { name: 'カード一覧' }));
    expect(document.querySelector('[data-compare-grid="true"]')).not.toBeInTheDocument();
    await user.click(screen.getByRole('button', { name: '並列比較' }));
    expect(document.querySelector('[data-compare-grid="true"]')).toBeInTheDocument();

    // Copy excerpt button feedback
    const copyButtons = screen.getAllByRole('button', { name: 'コピー' });
    await user.click(copyButtons[0]!);
    expect(writeText).toHaveBeenCalledTimes(1);
    expect(screen.getByRole('button', { name: 'コピー済み' })).toBeInTheDocument();

    const themeSelect = screen.getByLabelText('テーマ') as HTMLSelectElement;
    expect(themeSelect.options.length).toBeGreaterThan(1);
    await user.selectOptions(themeSelect, themeSelect.options[1]!.value);
    expect(document.querySelectorAll('.excerpt-card').length).toBeLessThanOrEqual(filteredCount);

    await user.type(screen.getByLabelText('条文・語句を検索'), 'zzzznotfound');
    expect(document.querySelectorAll('.excerpt-card')).toHaveLength(0);
    expect(document.querySelector('.empty-state')).toBeInTheDocument();

    await user.click(screen.getByRole('button', { name: '条件をリセット' }));
    expect(document.querySelectorAll('.excerpt-card')).toHaveLength(totalCards);
    expect(screen.queryByText(/国は2か国まで選べます/)).not.toBeInTheDocument();
  });

  it('pre-selects a country from the ?country= query parameter', () => {
    window.history.replaceState(null, '', '/learning/constitutions.html?country=jp');
    render(<ConstitutionsPage />);
    const jpBtn = document.querySelector<HTMLButtonElement>('[data-country="jp"]');
    expect(jpBtn).toHaveAttribute('aria-pressed', 'true');
  });
});
