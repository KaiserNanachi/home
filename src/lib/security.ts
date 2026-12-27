export const MAX_IMPORT_BYTES = 5 * 1024 * 1024; // 5 MiB
export const MAX_IMPORT_ATTEMPTS = 50_000;

const FORBIDDEN_KEYS = new Set(['__proto__', 'constructor', 'prototype']);

/**
 * Validate an external URL and return a normalized href string.
 * Only http: and https: protocols are permitted.
 */
export function safeExternalUrl(raw: unknown): string | null {
  if (typeof raw !== 'string') return null;
  const trimmed = raw.trim();
  if (!trimmed) return null;
  try {
    const parsed = new URL(trimmed);
    if (parsed.protocol !== 'https:' && parsed.protocol !== 'http:') return null;
    return parsed.href;
  } catch {
    return null;
  }
}

/**
 * Validate an internal or external link href.
 * Permits relative paths, hash fragments, and http:/https: URLs.
 * Rejects javascript:, data:, vbscript:, file:, and control characters.
 */
function hasControlChar(value: string): boolean {
  for (let i = 0; i < value.length; i++) {
    const code = value.charCodeAt(i);
    if (code <= 0x1f || code === 0x7f) return true;
  }
  return false;
}

export function safeInternalHref(raw: unknown): string | null {
  if (typeof raw !== 'string') return null;
  const trimmed = raw.trim();
  if (!trimmed) return null;
  if (hasControlChar(trimmed)) return null;
  if (trimmed.startsWith('#')) return trimmed;
  if (trimmed.startsWith('//')) return null;
  if (/^[a-zA-Z][a-zA-Z0-9+.-]*:/.test(trimmed)) {
    return safeExternalUrl(trimmed);
  }
  // Reject directory escape attempts beyond site root
  if (trimmed.includes('\\')) return null;
  return trimmed;
}

/**
 * Parse JSON while stripping prototype-pollution keys (__proto__, constructor, prototype).
 */
export function safeJsonParse<T>(
  raw: string,
  validator?: (value: unknown) => value is T
): T | null {
  try {
    const parsed: unknown = JSON.parse(raw, (key, value: unknown) => {
      if (FORBIDDEN_KEYS.has(key)) return undefined;
      return value;
    });
    if (validator && !validator(parsed)) return null;
    return parsed as T;
  } catch {
    return null;
  }
}

/**
 * Read a user-selected JSON File with strict byte-size limits and safe parsing.
 */
export async function readBoundedJsonFile(
  file: File,
  maxBytes: number = MAX_IMPORT_BYTES
): Promise<unknown> {
  if (file.size > maxBytes) {
    throw new Error(`File exceeds maximum allowed size (${Math.round(maxBytes / (1024 * 1024))}MB).`);
  }
  const text = await readFileText(file);
  const parsed = safeJsonParse<unknown>(text);
  if (parsed === null && text.trim() !== 'null') {
    throw new Error('Invalid JSON file.');
  }
  return parsed;
}

function readFileText(file: File): Promise<string> {
  if (typeof file.text === 'function') {
    return file.text();
  }
  return new Promise((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(String(reader.result ?? ''));
    reader.onerror = () => reject(new Error('Failed to read file.'));
    reader.readAsText(file);
  });
}

/**
 * Check whether an object is a plain record (non-null, non-array object).
 */
export function isPlainRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === 'object' && value !== null && !Array.isArray(value);
}

/**
 * Resolve a static asset path relative to the current HTML document.
 * Safe for both root deployments (/) and GitHub Pages subpaths (/home/).
 */
export function resolveRelativeUrl(relativePath: string): string {
  const clean = relativePath.replace(/^\/+/, '');
  return new URL(clean, window.location.href).href;
}
