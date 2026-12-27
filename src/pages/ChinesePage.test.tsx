import { render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { beforeEach, describe, expect, it } from 'vitest';
import { CHINESE_VOCABULARY } from '@/features/chinese/course';
import { ChinesePage } from './ChinesePage';

describe('ChinesePage', () => {
  beforeEach(() => {
    window.localStorage.clear();
  });

  it('opens adaptively, supports self-grading and knowledge map pinyin fix, HSK filters, and retains all modes', async () => {
    const user = userEvent.setup();
    render(<ChinesePage />);

    expect(screen.getByRole('heading', { name: /中国語 語彙学習（HSK 3\.0 5級準拠）/ })).toBeInTheDocument();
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
    const mapSearch = screen.getByLabelText('項目名');
    await user.type(mapSearch, '地铁');
    expect(document.querySelector('.as-map')?.textContent).toMatch(/dìtiě/);

    await user.clear(mapSearch);
    await user.type(mapSearch, '白天');
    expect(document.querySelector('.as-map')?.textContent).toMatch(/báitiān/);

    // Switch across list (cards / HSK filter / hide sheet / table / flashcard), quiz, dictation, shadowing modes
    await user.click(screen.getByRole('button', { name: '単語一覧' }));
    expect(screen.getAllByRole('article')).toHaveLength(50);

    const hskGroup = screen.getByRole('group', { name: 'HSK 3.0 級で絞り込む' });
    await user.click(within(hskGroup).getByRole('button', { name: /HSK 1〜5級/ }));
    expect(screen.getByText(/3,557語中 1〜50語を表示/)).toBeInTheDocument();

    await user.click(within(hskGroup).getByRole('button', { name: /HSK 5級/ }));
    expect(screen.getByText(/1,579語中 1〜50語を表示/)).toBeInTheDocument();
    expect(screen.getAllByText('HSK 5級').length).toBeGreaterThanOrEqual(50);

    await user.click(within(hskGroup).getByRole('button', { name: /すべて/ }));
    expect(screen.getByText(/4,408語中 1〜50語を表示/)).toBeInTheDocument();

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
    expect(screen.getByText(/4,\d{3} 問練習できます/)).toBeInTheDocument();

    await user.click(screen.getByRole('button', { name: 'シャドーイング' }));
    expect(screen.getByRole('heading', { name: 'シャドーイング' })).toBeInTheDocument();
  });

  it('keeps legacy IDs, covers HSK 3.0 levels 1-5, fixes legacy pinyin, and maintains safe schema', () => {
    expect(CHINESE_VOCABULARY).toHaveLength(4408);
    expect(new Set(CHINESE_VOCABULARY.map(row => row[3])).size).toBe(4408);
    expect(CHINESE_VOCABULARY.every(row => row.length === 12)).toBe(true);

    // Legacy rank order 1..2000 preserved for localStorage compatibility
    for (let i = 0; i < 2000; i++) {
      expect(CHINESE_VOCABULARY[i]?.[0]).toBe(String(i + 1));
    }

    // HSK 3.0 1-5 exact unique counts
    const counts = new Map<string, number>();
    for (const row of CHINESE_VOCABULARY) {
      counts.set(row[10], (counts.get(row[10]) ?? 0) + 1);
    }
    expect(counts.get('1')).toBe(300);
    expect(counts.get('2')).toBe(197);
    expect(counts.get('3')).toBe(491);
    expect(counts.get('4')).toBe(990);
    expect(counts.get('5')).toBe(1579);
    const hsk15 = ['1', '2', '3', '4', '5'].reduce((sum, lv) => sum + (counts.get(lv) ?? 0), 0);
    expect(hsk15).toBe(3557);

    // Fixed legacy pinyin entries
    const byWord = new Map(CHINESE_VOCABULARY.map(row => [row[3], row]));
    expect(byWord.get('地方')?.[4]).toBe('dìfang');
    expect(byWord.get('音乐')?.[4]).toBe('yīnyuè');
    expect(byWord.get('银行卡')?.[4]).toBe('yínhángkǎ');
    expect(byWord.get('目的地')?.[4]).toBe('mùdìdì');

    // Added HSK entries include target word in exampleZh and no unsafe HTML/JS strings
    for (const row of CHINESE_VOCABULARY.slice(2000)) {
      expect(row[6]).toContain(row[3]);
    }
    for (const row of CHINESE_VOCABULARY) {
      for (const cell of row) {
        expect(cell).not.toMatch(/[<>]|javascript:/i);
      }
    }
  });
});
