'use strict';
(function (global) {
  const HTML_ESCAPES = {
    '&': '&amp;',
    '<': '&lt;',
    '>': '&gt;',
    '"': '&quot;',
    "'": '&#39;'
  };

  const MATH_FUNCTIONS = {
    sqrt: Math.sqrt,
    ln: Math.log,
    log: Math.log,
    exp: Math.exp,
    abs: Math.abs
  };

  const CALC_CHAR_ERROR = '使用できる記号: + - * / ^ ( ) sqrt() ln() exp()';
  const CALC_SYNTAX_ERROR = '式を確認してください';
  const CALC_NAN_ERROR = '計算できません';

  function normalizeSearch(value) {
    return String(value || '')
      .normalize('NFD')
      .replace(/[\u0300-\u036f]/g, '')
      .toLocaleLowerCase()
      .replace(/\s+/g, '');
  }

  function normalizeInput(value) {
    return String(value || '')
      .normalize('NFKC')
      .trim()
      .replace(/\s+/g, ' ')
      .toLocaleLowerCase();
  }

  function escapeHtml(value) {
    return String(value).replace(/[&<>"']/g, ch => HTML_ESCAPES[ch]);
  }

  function createNode(tag, text, className) {
    const el = document.createElement(tag);
    if (text !== undefined && text !== null) el.textContent = String(text);
    if (className) el.className = className;
    return el;
  }

  function createButton(label, onClick, className) {
    const el = createNode('button', label, className);
    el.type = 'button';
    if (onClick) el.addEventListener('click', onClick);
    return el;
  }

  function shuffle(items) {
    const copy = items.slice();
    for (let i = copy.length - 1; i > 0; i--) {
      const j = Math.floor(Math.random() * (i + 1));
      [copy[i], copy[j]] = [copy[j], copy[i]];
    }
    return copy;
  }

  function downloadJson(filename, payload, revokeDelayMs = 1500) {
    const blob = new Blob([JSON.stringify(payload, null, 2)], { type: 'application/json' });
    const url = URL.createObjectURL(blob);
    const link = document.createElement('a');
    link.href = url;
    link.download = filename;
    link.click();
    setTimeout(() => URL.revokeObjectURL(url), revokeDelayMs);
  }

  function tokenizeMath(raw) {
    const tokens = [];
    let i = 0;
    while (i < raw.length) {
      const ch = raw[i];
      if (/\s/.test(ch)) {
        i++;
        continue;
      }
      if ('+-*/^()'.includes(ch)) {
        tokens.push({ type: 'op', value: ch });
        i++;
        continue;
      }
      if (/[0-9.]/.test(ch)) {
        const rest = raw.slice(i);
        const match = rest.match(/^(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?/);
        if (!match) return { ok: false, code: 'syntax' };
        const value = Number(match[0]);
        if (!Number.isFinite(value)) return { ok: false, code: 'nan' };
        tokens.push({ type: 'num', value });
        i += match[0].length;
        continue;
      }
      if (/[A-Za-z]/.test(ch)) {
        const rest = raw.slice(i);
        const match = rest.match(/^[A-Za-z]+/);
        const name = match[0].toLowerCase();
        if (!Object.prototype.hasOwnProperty.call(MATH_FUNCTIONS, name)) {
          return { ok: false, code: 'chars' };
        }
        tokens.push({ type: 'fn', value: name });
        i += match[0].length;
        continue;
      }
      return { ok: false, code: 'chars' };
    }
    return { ok: true, tokens };
  }

  function evaluateMathExpr(expr) {
    const raw = String(expr || '')
      .trim()
      .replace(/−/g, '-')
      .replace(/×/g, '*')
      .replace(/÷/g, '/');
    if (!raw) return { ok: false, code: 'empty' };

    const lexed = tokenizeMath(raw);
    if (!lexed.ok) return lexed;
    const tokens = lexed.tokens;
    let pos = 0;

    const peek = () => tokens[pos];
    const consume = () => tokens[pos++];

    function parseExpression() {
      let left = parseTerm();
      while (peek() && peek().type === 'op' && (peek().value === '+' || peek().value === '-')) {
        const op = consume().value;
        const right = parseTerm();
        left = op === '+' ? left + right : left - right;
      }
      return left;
    }

    function parseTerm() {
      let left = parseUnary();
      while (peek() && peek().type === 'op' && (peek().value === '*' || peek().value === '/')) {
        const op = consume().value;
        const right = parseUnary();
        left = op === '*' ? left * right : left / right;
      }
      return left;
    }

    function parseUnary() {
      if (peek() && peek().type === 'op' && (peek().value === '+' || peek().value === '-')) {
        const op = consume().value;
        const value = parseUnary();
        return op === '-' ? -value : value;
      }
      return parsePower();
    }

    function parsePower() {
      const base = parsePrimary();
      if (peek() && peek().type === 'op' && peek().value === '^') {
        consume();
        const exponent = parseUnary();
        return Math.pow(base, exponent);
      }
      return base;
    }

    function parsePrimary() {
      const tok = peek();
      if (!tok) throw new SyntaxError('Unexpected end of expression');
      if (tok.type === 'num') {
        consume();
        return tok.value;
      }
      if (tok.type === 'fn') {
        consume();
        const open = consume();
        if (!open || open.type !== 'op' || open.value !== '(') {
          throw new SyntaxError('Expected opening parenthesis after function');
        }
        const arg = parseExpression();
        const close = consume();
        if (!close || close.type !== 'op' || close.value !== ')') {
          throw new SyntaxError('Expected closing parenthesis');
        }
        return MATH_FUNCTIONS[tok.value](arg);
      }
      if (tok.type === 'op' && tok.value === '(') {
        consume();
        const value = parseExpression();
        const close = consume();
        if (!close || close.type !== 'op' || close.value !== ')') {
          throw new SyntaxError('Expected closing parenthesis');
        }
        return value;
      }
      throw new SyntaxError('Unexpected token');
    }

    try {
      const value = parseExpression();
      if (pos !== tokens.length) return { ok: false, code: 'syntax' };
      if (!Number.isFinite(value)) return { ok: false, code: 'nan' };
      return { ok: true, value };
    } catch {
      return { ok: false, code: 'syntax' };
    }
  }

  function formatCalcResult(expr) {
    const result = evaluateMathExpr(expr);
    if (result.ok) return String(Math.round(result.value * 1e8) / 1e8);
    if (result.code === 'empty') return '';
    if (result.code === 'chars') return CALC_CHAR_ERROR;
    if (result.code === 'nan') return CALC_NAN_ERROR;
    return CALC_SYNTAX_ERROR;
  }

  const api = {
    normalizeSearch,
    normalizeInput,
    escapeHtml,
    createNode,
    createButton,
    shuffle,
    downloadJson,
    evaluateMathExpr,
    formatCalcResult
  };

  if (typeof module === 'object' && module.exports) module.exports = api;
  else global.LearningUtils = api;
})(typeof window === 'undefined' ? globalThis : window);
