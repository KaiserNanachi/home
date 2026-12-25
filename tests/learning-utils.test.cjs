'use strict';
const test = require('node:test');
const assert = require('node:assert/strict');
const U = require('../learning/learning-utils.js');

test('normalizeSearch strips diacritics, case, and whitespace', () => {
  assert.equal(U.normalizeSearch('  Dì Tiě \t 地下鉄 '), 'ditie地下鉄');
  assert.equal(U.normalizeSearch('Liberté Égalité'), 'liberteegalite');
  assert.equal(U.normalizeSearch(null), '');
});

test('normalizeInput applies NFKC, trimming, collapsing spaces, and lowercasing', () => {
  assert.equal(U.normalizeInput('  ＡＢＣ　  １２３  '), 'abc 123');
  assert.equal(U.normalizeInput(undefined), '');
});

test('escapeHtml escapes HTML special characters', () => {
  assert.equal(U.escapeHtml(`<a href="x">'&'</a>`), '&lt;a href=&quot;x&quot;&gt;&#39;&amp;&#39;&lt;/a&gt;');
});

test('shuffle returns a new array with the same elements without mutating input', () => {
  const original = [1, 2, 3, 4, 5, 6];
  const snapshot = original.slice();
  const result = U.shuffle(original);
  assert.notEqual(result, original);
  assert.deepEqual(original, snapshot);
  assert.deepEqual(result.slice().sort((a, b) => a - b), snapshot);
});

test('evaluateMathExpr handles precedence, right-associative power, unary ops, and unicode symbols', () => {
  assert.equal(U.evaluateMathExpr('2 + 3 * 4').value, 14);
  assert.equal(U.evaluateMathExpr('(2 + 3) * 4').value, 20);
  assert.equal(U.evaluateMathExpr('2^3^2').value, 512);
  assert.equal(U.evaluateMathExpr('-2^2').value, -4);
  assert.equal(U.evaluateMathExpr('(-2)^2').value, 4);
  assert.equal(U.evaluateMathExpr('2^-3').value, 0.125);
  assert.equal(U.evaluateMathExpr('−−5').value, 5);
  assert.equal(U.evaluateMathExpr('6 × 7 ÷ 2 − 1').value, 20);
  assert.equal(U.formatCalcResult('(1.96/0.05)^2 * 0.25'), '384.16');
});

test('evaluateMathExpr supports scientific literals and math functions', () => {
  assert.equal(U.evaluateMathExpr('1e2 + 2.5e1').value, 125);
  assert.equal(U.evaluateMathExpr('sqrt(9) + abs(-4)').value, 7);
  assert.equal(U.evaluateMathExpr('LN(exp(2))').value, 2);
  assert.equal(U.evaluateMathExpr('log(exp(3))').value, 3);
  assert.equal(U.formatCalcResult('exp(0.5)'), String(Math.round(Math.exp(0.5) * 1e8) / 1e8));
});

test('evaluateMathExpr rejects empty, invalid syntax, non-finite values, and injection attempts', () => {
  assert.equal(U.formatCalcResult('   '), '');
  assert.equal(U.evaluateMathExpr('1/0').code, 'nan');
  assert.equal(U.formatCalcResult('1/0'), '計算できません');
  assert.equal(U.evaluateMathExpr('sqrt(-1)').code, 'nan');
  assert.equal(U.evaluateMathExpr('2 + * 3').code, 'syntax');
  assert.equal(U.formatCalcResult('2 + * 3'), '式を確認してください');
  assert.equal(U.evaluateMathExpr('(1 + 2').code, 'syntax');
  assert.equal(U.evaluateMathExpr('sqrt 4').code, 'syntax');
  assert.equal(U.evaluateMathExpr('process.exit(1)').code, 'chars');
  assert.equal(U.evaluateMathExpr('constructor').code, 'chars');
  assert.equal(U.evaluateMathExpr('alert(1)').code, 'chars');
  assert.equal(U.formatCalcResult('process.exit(1)'), '使用できる記号: + - * / ^ ( ) sqrt() ln() exp()');
});
