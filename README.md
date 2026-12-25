# FIELD NOTES

中国語・統計学（統計検定準1級）・世界の憲法の学習教材と、R Markdown によるデータ分析レポートをまとめた静的サイトです。公開ディレクトリは `docs/` です。

## ディレクトリ構成

- `site.config.json` — サイト名・共通ナビゲーション・アセットバージョン・R Markdown 除外設定の単一ソース
- `scripts/build-site.py` — 共通ヘッダー注入、`_site.yml` / `site-assets/site.js` 設定同期、`docs/` 同期、リンク・整合性チェック（`docs/data/` の混入防止を含む）
- `_site.yml` — `site.config.json` から同期される R Markdown サイト設定（`data/` は公開対象から除外）
- `src/` — 手書きのルートHTML（`index.html`, `mrp.html`, `reticulate.html`）
- `site-assets/` — 共通CSS（デザイントークン・学習ページ共通ベース）・共通JS・ファビコン
- `includes/` — R Markdown 用の生成済み共通ヘッダー／ヘッド断片
- `learning/` — 学習教材ソース（公開先は `docs/learning/`、`README.md` のみ同期対象外）
  - 共通：`learning-utils.js`, `adaptive-engine.js`, `adaptive-dom.js`, `adaptive-views.js`, `adaptive-ui.js`, `adaptive.css`
  - 中国語：`chinese.html`, `chinese.css`, `chinese.js`, `chinese-practice.js`, `chinese-vocabulary.*`, `adaptive-chinese.js`
  - 統計学：`statistics-pre1-interactive.html`, `statistics.css`, `statistics-data.js`, `statistics-labs.js`, `statistics-views.js`, `statistics-practice.js`, `statistics-app.js`, `statistics-drills.js`, `adaptive-statistics.js`
  - 世界の憲法：`constitutions.html`, `constitutions.css`, `constitutions.js`, `constitutions-data.js`
- `*.Rmd` — データ分析レポートのソース（`shumi.Rmd`, `topicmodel.Rmd`, `childexp.Rmd` など）
- `data/` — R Markdown 再現用の元データ（`docs/data/` には複製しない）
- `docs/` — GitHub Pages 等で公開するビルド済み成果物
- `tests/` — 適応学習エンジン・共通ユーティリティ・各学習ページ・ビルドスクリプトのテスト

## 編集と反映

1. `site.config.json`、`src/`、`site-assets/`、`learning/` を編集します。
2. ビルドスクリプトで `includes/`、`_site.yml`、`site-assets/site.js`、`docs/` を同期します（Python 3 標準ライブラリのみ）。

```sh
python3 scripts/build-site.py
python3 scripts/build-site.py --check
```

`docs/shumi.html` / `docs/topicmodel.html` / `docs/childexp.html` は本文とウィジェットを維持したまま、共通ヘッダーと `site-assets/site.(css|js)` のバージョン参照のみ更新されます。

## 検証

```sh
node tests/run-tests.cjs
python3 -m unittest discover -s tests -p "test_*.py" -v
```

※ Node.js 18 以上ではネイティブの `node --test` を使用します（`adaptive-pages.test.cjs` / `learning-pages.test.cjs` は `jsdom` を使用）。Node 16 環境でも `tests/run-tests.cjs` の互換ランナーで実行できます。`STUDY_SOURCE=1` を指定すると `learning/` を直接検証します。
