import { describe, expect, it } from 'vitest';
import {
  MAX_IMPORT_BYTES,
  readBoundedJsonFile,
  safeExternalUrl,
  safeInternalHref,
  safeJsonParse,
} from './security';

const JS_SCHEME = ['java', 'script:alert(1)'].join('');

describe('security utilities', () => {
  it('allows only http/https external URLs', () => {
    expect(safeExternalUrl('https://example.com/path')).toBe('https://example.com/path');
    expect(safeExternalUrl('http://example.com')).toBe('http://example.com/');
    expect(safeExternalUrl(JS_SCHEME)).toBeNull();
    expect(safeExternalUrl('data:text/html,<script>alert(1)</script>')).toBeNull();
    expect(safeExternalUrl('vbscript:msgbox(1)')).toBeNull();
    expect(safeExternalUrl('not-a-url')).toBeNull();
  });

  it('allows safe internal hrefs and blocks dangerous schemes', () => {
    expect(safeInternalHref('#prob/lesson')).toBe('#prob/lesson');
    expect(safeInternalHref('learning/chinese.html')).toBe('learning/chinese.html');
    expect(safeInternalHref('https://example.com')).toBe('https://example.com/');
    expect(safeInternalHref(JS_SCHEME)).toBeNull();
    expect(safeInternalHref('data:text/html,hi')).toBeNull();
    expect(safeInternalHref('//evil.example/x')).toBeNull();
    expect(safeInternalHref('bad\\path')).toBeNull();
  });

  it('strips prototype-pollution keys during JSON parse', () => {
    const payload = '{"ok":true,"__proto__":{"polluted":1},"constructor":{"x":2}}';
    const parsed = safeJsonParse<Record<string, unknown>>(payload);
    expect(parsed?.ok).toBe(true);
    expect(({} as Record<string, unknown>).polluted).toBeUndefined();
    expect(Object.prototype.hasOwnProperty.call(parsed, '__proto__')).toBe(false);
    expect(Object.prototype.hasOwnProperty.call(parsed, 'constructor')).toBe(false);
  });

  it('rejects oversized files', async () => {
    const big = new File(['x'.repeat(MAX_IMPORT_BYTES + 1)], 'huge.json', {
      type: 'application/json',
    });
    await expect(readBoundedJsonFile(big)).rejects.toThrow(/maximum allowed size/i);
  });

  it('rejects invalid JSON files', async () => {
    const bad = new File(['{not json'], 'bad.json', { type: 'application/json' });
    await expect(readBoundedJsonFile(bad)).rejects.toThrow(/Invalid JSON/i);
  });
});
