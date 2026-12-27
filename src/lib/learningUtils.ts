const MATH_FUNCTIONS: Record<string, (x: number) => number> = {
  sqrt: Math.sqrt,
  ln: Math.log,
  log: Math.log,
  exp: Math.exp,
  abs: Math.abs,
};

const CALC_CHAR_ERROR = '使用できる記号: + - * / ^ ( ) sqrt() ln() exp()';
const CALC_SYNTAX_ERROR = '式を確認してください';
const CALC_NAN_ERROR = '計算できません';

export function normalizeSearch(value: unknown): string {
  return String(value ?? '')
    .normalize('NFD')
    .replace(/[\u0300-\u036f]/g, '')
    .toLocaleLowerCase()
    .replace(/\s+/g, '');
}

export function normalizeInput(value: unknown): string {
  return String(value ?? '')
    .normalize('NFKC')
    .trim()
    .replace(/\s+/g, ' ')
    .toLocaleLowerCase();
}

export function shuffle<T>(items: readonly T[]): T[] {
  const copy = items.slice();
  for (let i = copy.length - 1; i > 0; i--) {
    const j = Math.floor(Math.random() * (i + 1));
    const tmp = copy[i]!;
    copy[i] = copy[j]!;
    copy[j] = tmp;
  }
  return copy;
}

export function downloadJson(
  filename: string,
  payload: unknown,
  revokeDelayMs = 1500
): void {
  const blob = new Blob([JSON.stringify(payload, null, 2)], {
    type: 'application/json',
  });
  const url = URL.createObjectURL(blob);
  const link = document.createElement('a');
  link.href = url;
  link.download = filename;
  link.click();
  window.setTimeout(() => URL.revokeObjectURL(url), revokeDelayMs);
}

type Token =
  | { type: 'op'; value: string }
  | { type: 'num'; value: number }
  | { type: 'fn'; value: string };

export type MathEvalResult =
  | { ok: true; value: number }
  | { ok: false; code: 'empty' | 'chars' | 'syntax' | 'nan' };

function tokenizeMath(
  raw: string
): { ok: true; tokens: Token[] } | { ok: false; code: 'chars' | 'syntax' | 'nan' } {
  const tokens: Token[] = [];
  let i = 0;
  while (i < raw.length) {
    const ch = raw[i]!;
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
      if (!match) return { ok: false, code: 'syntax' };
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

export function evaluateMathExpr(expr: string): MathEvalResult {
  const raw = String(expr ?? '')
    .trim()
    .replace(/−/g, '-')
    .replace(/×/g, '*')
    .replace(/÷/g, '/');
  if (!raw) return { ok: false, code: 'empty' };

  const lexed = tokenizeMath(raw);
  if (!lexed.ok) return lexed;
  const tokens = lexed.tokens;
  let pos = 0;

  const peek = (): Token | undefined => tokens[pos];
  const consume = (): Token | undefined => tokens[pos++];

  function parseExpression(): number {
    let left = parseTerm();
    while (peek()?.type === 'op' && (peek()!.value === '+' || peek()!.value === '-')) {
      const op = consume()!.value;
      const right = parseTerm();
      left = op === '+' ? left + right : left - right;
    }
    return left;
  }

  function parseTerm(): number {
    let left = parseUnary();
    while (peek()?.type === 'op' && (peek()!.value === '*' || peek()!.value === '/')) {
      const op = consume()!.value;
      const right = parseUnary();
      left = op === '*' ? left * right : left / right;
    }
    return left;
  }

  function parseUnary(): number {
    const tok = peek();
    if (tok?.type === 'op' && (tok.value === '+' || tok.value === '-')) {
      const op = consume()!.value;
      const value = parseUnary();
      return op === '-' ? -value : value;
    }
    return parsePower();
  }

  function parsePower(): number {
    const base = parsePrimary();
    if (peek()?.type === 'op' && peek()!.value === '^') {
      consume();
      const exponent = parseUnary();
      return Math.pow(base, exponent);
    }
    return base;
  }

  function parsePrimary(): number {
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
      const fn = MATH_FUNCTIONS[tok.value];
      if (!fn) throw new SyntaxError('Unknown function');
      return fn(arg);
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

export function formatCalcResult(expr: string): string {
  const result = evaluateMathExpr(expr);
  if (result.ok) return String(Math.round(result.value * 1e8) / 1e8);
  if (result.code === 'empty') return '';
  if (result.code === 'chars') return CALC_CHAR_ERROR;
  if (result.code === 'nan') return CALC_NAN_ERROR;
  return CALC_SYNTAX_ERROR;
}
