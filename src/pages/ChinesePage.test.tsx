import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { beforeEach, describe, expect, it } from 'vitest';
import { ChinesePage } from './ChinesePage';

describe('ChinesePage', () => {
  beforeEach(() => {
    window.localStorage.clear();
  });

  it('opens adaptively, supports self-grading and knowledge map pinyin fix, and retains all modes', async () => {
    const user = userEvent.setup();
    render(<ChinesePage />);

    expect(screen.getByRole('heading', { name: /中国語の学習/ })).toBeInTheDocument();
    await user.click(screen.getByRole('button', { name: '15分の学習を始める' }));
    await user.click(screen.getByRole('button', { name: '回答を確認' }));
    expect(screen.getByText(/回答を入力/)).toBeInTheDocument();

    const input = document.querySelector<HTMLInputElement | HTMLTextAreaElement>('form input:not([type=radio]), form textarea')!;
    await user.type(input, '测试答案');
    await user.click(screen.getByRole('radio', { name: '高い' }));
    await user.click(screen.getByRole('button', { name: '回答を確認' }));
    expect(document.querySelector('.as-feedback')).toBeInTheDocument();

    await user.click(screen.getByRole('button', { name: '要復習' }));
    await user.click(screen.getByRole('button', { name: '次へ進む' }));
    await user.click(screen.getByRole('button', { name: '思い出せない' }));
    await user.click(screen.getByRole('button', { name: 'セッションを終了' }));
    await user.click(screen.getByRole('button', { name: '学習ホームへ' }));
    expect(screen.getByText(/再学習が必要/)).toBeInTheDocument();

    await user.click(screen.getByRole('button', { name: /知識マップ/ }));
    await user.type(screen.getByLabelText('項目名'), '地铁');
    expect(document.querySelector('.as-map')?.textContent).toMatch(/dìtiě/);

    // Switch across list (cards / hide sheet / table / flashcard), quiz, dictation, shadowing modes
    await user.click(screen.getByRole('button', { name: '単語一覧' }));
    expect(screen.getAllByRole('article')).toHaveLength(50);

    const hidePinyinBtn = screen.getByRole('button', { name: 'ピンインを隠す' });
    const hideMeaningBtn = screen.getByRole('button', { name: '意味を隠す' });
    await user.click(hidePinyinBtn);
    await user.click(hideMeaningBtn);
    expect(hidePinyinBtn).toHaveAttribute('aria-pressed', 'true');
    expect(hideMeaningBtn).toHaveAttribute('aria-pressed', 'true');

    await user.click(screen.getByRole('button', { name: '一覧表' }));
    expect(screen.getByRole('table')).toBeInTheDocument();

    await user.click(screen.getByRole('button', { name: 'フラッシュカード' }));
    const flipCard = screen.getByRole('button', { name: 'カードをめくって答えを表示' });
    expect(flipCard).not.toHaveClass('is-flipped');
    await user.click(flipCard);
    expect(screen.getByRole('button', { name: 'カードを表面に戻す' })).toHaveClass('is-flipped');

    await user.click(screen.getByRole('button', { name: '単語テスト' }));
    await user.click(screen.getByRole('button', { name: 'テスト開始' }));
    expect(screen.getByRole('button', { name: '単語一覧' })).toBeDisabled();
    for (let i = 0; i < 10; i++) {
      await user.click(document.querySelector<HTMLButtonElement>('.quiz-options button')!);
      await user.click(screen.getByRole('button', { name: i === 9 ? '結果を見る' : '次の問題へ' }));
    }
    expect(screen.getByText(/10問中/)).toBeInTheDocument();
    expect(screen.getByRole('button', { name: '単語一覧' })).not.toBeDisabled();

    await user.click(screen.getByRole('button', { name: 'ディクテーション' }));
    expect(screen.getByRole('heading', { name: 'ディクテーション' })).toBeInTheDocument();
    expect(screen.getByText(/1,992 問練習できます/)).toBeInTheDocument();

    await user.click(screen.getByRole('button', { name: 'シャドーイング' }));
    expect(screen.getByRole('heading', { name: 'シャドーイング' })).toBeInTheDocument();
  });
});
