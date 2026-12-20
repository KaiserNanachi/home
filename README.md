# FIELD NOTES

中国語・統計学（統計検定準1級）・世界の憲法の学習教材と、R Markdown によるデータ分析レポートをまとめた静的サイトです。公開ディレクトリは `docs/` です。

## ディレクトリ構成

- `site.config.json` — サイト名・共通ナビゲーション・アセットバージョンの単一ソース
- `scripts/build-site.py` — 共通ヘッダー注入、`docs/` への同期、リンク・整合性チェック
- `src/` — 手書きのルートHTML（`index.html`, `mrp.html`, `reticulate.html`）
- `site-assets/` — 共通CSS（デザイントークン）・共通JS・ファビコン
- `includes/` — R Markdown 用の生成済み共通ヘッダー／ヘッド断片
- `learning/` — 学習教材ソース（公開先は `docs/learning/`、`README.md` のみ同期対象外）
  - `chinese.html`, `chinese.css`, `chinese.js`, `chinese-practice.js`, `chinese-vocabulary.*`, `adaptive-chinese.js`
  - `statistics-pre1-interactive.html`, `statistics.css`, `statistics-data.js`, `statistics-labs.js`, `statistics-app.js`, `statistics-drills.js`, `adaptive-statistics.js`
  - `constitutions.html`, `constitutions.css`, `constitutions.js`, `constitutions-data.js`
  - `adaptive-engine.js`, `adaptive-ui.js`, `adaptive.css`
- `*.Rmd` — データ分析レポートのソース（`shumi.Rmd`, `topicmodel.Rmd`, `childexp.Rmd` など）
- `docs/` — GitHub Pages 等で公開するビルド済み成果物
- `tests/` — 適応学習エンジンとページのテスト

## 編集と反映

1. `site.config.json`、`src/`、`site-assets/`、`learning/` を編集します。
2. ビルドスクリプトで `includes/` と `docs/` を同期します（Python 3 標準ライブラリのみ）。

```sh
python3 scripts/build-site.py
python3 scripts/build-site.py --check
```

`docs/shumi.html` / `docs/topicmodel.html` / `docs/childexp.html` は本文とウィジェットを維持したまま、共通ヘッダーと `site-assets/site.(css|js)` のバージョン参照のみ更新されます。

## 検証

```sh
node --test tests/adaptive-engine.test.cjs tests/adaptive-pages.test.cjs
```

※ Node.js 18 以上が必要です（`adaptive-pages.test.cjs` は `jsdom` を使用）。`STUDY_SOURCE=1` を指定すると `learning/` を直接検証します。
