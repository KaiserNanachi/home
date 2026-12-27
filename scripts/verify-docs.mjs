import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(__dirname, '..');
const docsDir = path.join(root, 'docs');

const EXPECTED_PAGES = [
  'index.html',
  'mrp.html',
  'reticulate.html',
  'shumi.html',
  'topicmodel.html',
  'childexp.html',
  'learning/chinese.html',
  'learning/statistics-pre1-interactive.html',
  'learning/constitutions.html',
];

const issues = [];

// 1. Check forbidden legacy / raw data directories
if (fs.existsSync(path.join(docsDir, 'site_libs'))) {
  issues.push('Forbidden directory exists: docs/site_libs/');
}

const docsDataDir = path.join(docsDir, 'data');
if (fs.existsSync(docsDataDir)) {
  for (const entry of fs.readdirSync(docsDataDir)) {
    if (entry !== 'reports') {
      issues.push(`Unexpected entry inside docs/data/: ${entry}`);
    }
  }
}

// 2. Check all 9 HTML pages exist and pass security + link checks
const attrRe = /<(?:a|link|script|img)\b[^>]*\b(?:href|src)=["']([^"']+)["'][^>]*>/gi;
const extScriptRe = /<script\b[^>]*\bsrc=["']https?:\/\/[^"']+["'][^>]*>/gi;

for (const rel of EXPECTED_PAGES) {
  const fullPath = path.join(docsDir, rel);
  if (!fs.existsSync(fullPath)) {
    issues.push(`Missing built HTML page: docs/${rel}`);
    continue;
  }
  const html = fs.readFileSync(fullPath, 'utf8');

  if (!/http-equiv=["']Content-Security-Policy["']/i.test(html)) {
    issues.push(`Missing Content-Security-Policy meta tag in docs/${rel}`);
  }

  const extScripts = html.match(extScriptRe);
  if (extScripts) {
    issues.push(`External script detected in docs/${rel}: ${extScripts.join(', ')}`);
  }

  if (/mathjax\.rstudio\.com/i.test(html)) {
    issues.push(`Legacy MathJax CDN reference detected in docs/${rel}`);
  }

  let match;
  while ((match = attrRe.exec(html)) !== null) {
    const rawRef = match[1].trim();
    if (!rawRef || rawRef.startsWith('#')) continue;
    if (/^(?:https?:|mailto:|data:|blob:|javascript:)/i.test(rawRef)) continue;
    const cleanRef = rawRef.split(/[?#]/)[0];
    if (!cleanRef) continue;
    let decoded;
    try {
      decoded = decodeURIComponent(cleanRef);
    } catch {
      issues.push(`Malformed URL encoding in docs/${rel}: ${rawRef}`);
      continue;
    }
    const target = decoded.startsWith('/')
      ? path.resolve(docsDir, decoded.slice(1))
      : path.resolve(path.dirname(fullPath), decoded);

    if (!target.startsWith(docsDir + path.sep) && target !== docsDir) {
      issues.push(`Link escapes docs/ in docs/${rel}: ${rawRef}`);
      continue;
    }
    if (!fs.existsSync(target)) {
      issues.push(`Broken local link in docs/${rel}: ${rawRef}`);
    }
  }
}

// 3. Ensure report JSON datasets exist and contain no script/javascript injection strings
const reportsDir = path.join(docsDir, 'data', 'reports');
const expectedReports = [
  'shumi-kuril-map.json',
  'shumi-east-table.json',
  'childexp-hotspot.json',
  'childexp-map5.json',
  'childexp-mesh.json',
];
for (const file of expectedReports) {
  const full = path.join(reportsDir, file);
  if (!fs.existsSync(full)) {
    issues.push(`Missing report dataset: docs/data/reports/${file}`);
    continue;
  }
  const content = fs.readFileSync(full, 'utf8');
  if (/<script|javascript:/i.test(content)) {
    issues.push(`Potentially unsafe payload in docs/data/reports/${file}`);
  }
}

// 3b. Ensure expanded Chinese vocabulary CSV exists and is safe
const zhCsvPath = path.join(docsDir, 'learning', 'chinese-vocabulary.csv');
if (!fs.existsSync(zhCsvPath)) {
  issues.push('Missing CSV dataset: docs/learning/chinese-vocabulary.csv');
} else {
  const csvText = fs.readFileSync(zhCsvPath, 'utf8');
  const csvLines = csvText.split(/\r?\n/).filter(Boolean);
  if (csvLines.length < 4400) {
    issues.push(`Unexpected row count in docs/learning/chinese-vocabulary.csv: ${csvLines.length}`);
  }
  if (/<script|javascript:/i.test(csvText)) {
    issues.push('Potentially unsafe payload in docs/learning/chinese-vocabulary.csv');
  }
}

// 4. Ensure Tailwind CSS utilities and theme tokens were actually generated
const assetsDir = path.join(docsDir, 'assets');
const cssFiles = fs.existsSync(assetsDir)
  ? fs.readdirSync(assetsDir).filter(f => f.endsWith('.css'))
  : [];
const combinedCss = cssFiles.map(f => fs.readFileSync(path.join(assetsDir, f), 'utf8')).join('\n');
for (const marker of ['--color-paper', '.bg-paper', '.text-ink', '.rounded-xl']) {
  if (!combinedCss.includes(marker)) {
    issues.push(`Tailwind utility/token missing from built CSS: ${marker}`);
  }
}

if (issues.length > 0) {
  console.error('verify-docs FAILED:');
  for (const issue of issues) {
    console.error(`  - ${issue}`);
  }
  process.exit(1);
}

console.log(`verify-docs PASSED: ${EXPECTED_PAGES.length} HTML pages + ${expectedReports.length} report JSON files verified.`);
