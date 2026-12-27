# FIELD NOTES

中国語・統計学（統計検定準1級）・世界の憲法の学習教材と、データ分析レポートをまとめた静的サイトです。
React + TypeScript + Vite + Tailwind CSS で全面再構築され、公開ディレクトリは `docs/` です（旧 `docs/site_libs/` は廃止）。

## 技術スタック

- **フロントエンド**: React 19 + TypeScript (`strict`, `noUncheckedIndexedAccess`)
- **ビルド**: Vite 6（マルチページ構成 / `base: './'` で GitHub Pages サブパス対応）
- **デザイン**: Tailwind CSS v4（FIELD NOTES デザイントークンを `src/styles/theme.css` に定義）
- **地図・数式**: Leaflet 1.9（`preferCanvas` / textContent ポップアップ）・KaTeX 0.19（ローカルバンドル、`trust: false`）
- **テスト・検査**: Vitest 5 + Testing Library + ESLint 9 + `npm audit` + `scripts/verify-docs.mjs`
- **ランタイム要件**: Node.js >= 22 LTS

## ディレクトリ構成

- `app/` — Vite マルチページの 9 エントリ HTML（厳格な CSP メタタグ付き）と `app/entries/*.tsx`
- `src/`
  - `config/siteConfig.ts` — `site.config.json` を型付きで参照する単一ソース
  - `styles/theme.css` — Tailwind CSS v4 テーマ定義・印刷スタイル・アクセシビリティスタイル
  - `lib/` — セキュリティユーティリティ（URL 検証・プロトタイプ汚染対策 JSON パース・サイズ上限付きファイル読込）、安全な再帰下降数式パーサ
  - `components/` — `SiteLayout`, `ExternalLink`, `CodeBlock`
  - `features/adaptive/` — 適応学習エンジン（FSRS 型忘却曲線・7軸評価・誤概念追跡・到達度指標）と React UI
  - `features/chinese/` — 中国語適応学習コース定義
  - `features/statistics/` — 数値計算ライブラリ・12種計算ドリル生成器・20種 SVG ラボ・演習室コンポーネント
  - `features/reports/` — `ReportLayout`, `MathFormula`, `DataTable`, `InteractiveMap`
  - `pages/` — 9 ページの React コンポーネントと結合テスト
  - `data/` — 型付きデータ（中国語 HSK 3.0 5級準拠・4,408語・世界の憲法8か国・統計19章57問）
- `public/` — 静的アセット・画像・CSV・抽出済みレポート JSON（`public/data/reports/*.json`）
- `scripts/`
  - `extract-report-data.py` — 旧 R Markdown HTML から構造化 JSON（生 HTML なし）を抽出する移行スクリプト
  - `verify-docs.mjs` — `docs/` 成果物のリンク・CSP・外部スクリプト不在・`site_libs` 不在検証
- `docs/` — GitHub Pages 公開用ビルド成果物
- `*.Rmd`, `data/`, `home.Rproj`, `note.R` — 元の R 研究アーカイブ（`docs/` には含めません）

## 主なコマンド

```sh
npm run dev        # 開発サーバー起動
npm run typecheck  # TypeScript 型チェック
npm run lint       # ESLint（eval / innerHTML / dangerouslySetInnerHTML 禁止含む）
npm test           # Vitest ユニット・結合テスト
npm run build      # docs/ へ本番ビルド
npm run verify     # ビルド成果物のリンク・CSP・セキュリティ検証
npm run audit:sec  # 依存パッケージ脆弱性チェック（moderate 以上）
```

## セキュリティ対策

- 全ページで `innerHTML` / `insertAdjacentHTML` / `dangerouslySetInnerHTML` / `eval` / `new Function` を廃止し ESLint で禁止。
- 地図ポップアップ・数式（KaTeX `trust: false`）・外部リンク（`http:`/`https:` 限定 + `rel="noopener noreferrer"`）・内部リンク（`javascript:`/`data:` 拒否）を安全化。
- `localStorage` 復元および JSON インポートにサイズ上限（5MB）・件数上限（50,000件）・プロトタイプ汚染キー除去・スキーマ検証を適用。
- 全 9 HTML に `Content-Security-Policy` メタタグを付与し、外部 CDN スクリプト（旧 MathJax）を廃止。
- 旧 `docs/site_libs/`（Bootstrap 3.3.5 / jQuery UI 1.11.4 / highlight.js 9.12.0 等）を完全削除。
- `npm audit --audit-level=moderate` で脆弱性 0 件を確認済み。
