import { describe, expect, it } from 'vitest';
import {
  evaluateMathExpr,
  formatCalcResult,
  normalizeInput,
  normalizeSearch,
  shuffle,
} from './learningUtils';

describe('learningUtils', () => {
  it('normalizes diacritics, spaces, and case for search', () => {
    expect(normalizeSearch(' dì tiě ')).toBe('ditie');
    expect(normalizeSearch('Égalité')).toBe('egalite');
    expect(normalizeInput('  ＡＢＣ  １２３ ')).toBe('abc 123');
  });

  it('shuffles without mutating original array', () => {
    const src = [1, 2, 3, 4, 5];
    const out = shuffle(src);
    expect(src).toEqual([1, 2, 3, 4, 5]);
    expect(out.sort((a, b) => a - b)).toEqual(src);
  });

  it('evaluates safe math expressions accurately', () => {
    expect(formatCalcResult('(1.96/0.05)^2 * 0.25')).toBe('384.16');
    expect(formatCalcResult('sqrt(16) + 2^3')).toBe('12');
    expect(formatCalcResult('ln(exp(2))')).toBe('2');
    expect(formatCalcResult('−5 × 4 ÷ 2')).toBe('-10');
    expect(formatCalcResult('')).toBe('');
  });

  it('rejects code injection and prototype keys in calculator', () => {
    expect(evaluateMathExpr('process.exit(1)')).toEqual({ ok: false, code: 'chars' });
    expect(evaluateMathExpr('constructor()')).toEqual({ ok: false, code: 'chars' });
    expect(evaluateMathExpr('__proto__')).toEqual({ ok: false, code: 'chars' });
    expect(evaluateMathExpr('alert(1)')).toEqual({ ok: false, code: 'chars' });
    expect(evaluateMathExpr('1/0')).toEqual({ ok: false, code: 'nan' });
    expect(evaluateMathExpr('(1+2')).toEqual({ ok: false, code: 'syntax' });
  });
});
