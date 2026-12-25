from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCRIPT_PATH = ROOT / "scripts" / "build-site.py"

spec = importlib.util.spec_from_file_location("build_site", SCRIPT_PATH)
build_site = importlib.util.module_from_spec(spec)
assert spec.loader is not None
spec.loader.exec_module(build_site)


SAMPLE_CONFIG = {
    "siteName": "TEST NOTES",
    "homeLabel": "TEST ホーム",
    "assetVersion": "9",
    "navGroups": [
        {
            "id": "learn",
            "label": "Learn",
            "items": [
                {"label": "中国語", "href": "learning/chinese.html"},
                {"label": "統計学", "href": "learning/statistics-pre1-interactive.html"},
            ],
        },
        {
            "id": "analysis",
            "label": "Analysis",
            "items": [{"label": "夜間光", "href": "shumi.html"}],
        },
    ],
    "rmdExclude": ["input", "data", "tests"],
}


class BuildSiteTests(unittest.TestCase):
    def test_build_header_html_sets_prefix_and_aria_current(self) -> None:
        html_out = build_site.build_header_html(
            SAMPLE_CONFIG, prefix="../", current_href="learning/chinese.html"
        )
        self.assertIn('href="../index.html"', html_out)
        self.assertIn('aria-label="TEST ホーム"', html_out)
        self.assertIn('href="../learning/chinese.html" aria-current="page"', html_out)
        self.assertIn('<span class="site-nav-sep" aria-hidden="true"></span>', html_out)

    def test_update_header_and_assets_only_versions_site_assets(self) -> None:
        header = build_site.build_header_html(SAMPLE_CONFIG, current_href="shumi.html")
        src = (
            '<link rel="stylesheet" href="site-assets/site.css?v=1">'
            '<script src="site-assets/site.js"></script>'
            '<script src="site_libs/jquery.js?v=3"></script>'
            '<header id="site-header" class="site-header">old</header>'
        )
        updated = build_site.update_header_and_assets(src, header, "9")
        self.assertIn("site-assets/site.css?v=9", updated)
        self.assertIn("site-assets/site.js?v=9", updated)
        self.assertIn("site_libs/jquery.js?v=3", updated)
        self.assertIn(header, updated)

    def test_update_learning_page_versions_all_local_css_and_js(self) -> None:
        header = build_site.build_header_html(
            SAMPLE_CONFIG, prefix="../", current_href="learning/chinese.html"
        )
        src = (
            '<link rel="stylesheet" href="../site-assets/site.css?v=4">'
            '<link rel="stylesheet" href="chinese.css">'
            '<script defer src="learning-utils.js?v=1"></script>'
            '<script src="https://example.com/ext.js"></script>'
            '<a href="chinese-vocabulary.csv">csv</a>'
            '<header id="site-header" class="site-header">old</header>'
        )
        updated = build_site.update_learning_page(src, header, "9")
        self.assertIn('href="../site-assets/site.css?v=9"', updated)
        self.assertIn('href="chinese.css?v=9"', updated)
        self.assertIn('src="learning-utils.js?v=9"', updated)
        self.assertIn('src="https://example.com/ext.js"', updated)
        self.assertIn('href="chinese-vocabulary.csv"', updated)

    def test_sync_site_js_config_replaces_marked_block(self) -> None:
        src = "before\n  /* SITE_CONFIG_START */\n  const siteConfig = {};\n  /* SITE_CONFIG_END */\nafter\n"
        updated = build_site.sync_site_js_config(src, SAMPLE_CONFIG)
        self.assertIn('siteName: "TEST NOTES"', updated)
        self.assertIn('["中国語", "learning/chinese.html"]', updated)
        self.assertTrue(updated.startswith("before\n"))
        self.assertTrue(updated.endswith("\nafter\n"))
        self.assertEqual(build_site.sync_site_js_config(updated, SAMPLE_CONFIG), updated)

    def test_build_site_yml_includes_nav_and_exclude(self) -> None:
        yml = build_site.build_site_yml(SAMPLE_CONFIG)
        self.assertIn('title: "TEST NOTES"', yml)
        self.assertIn('href: learning/chinese.html', yml)
        self.assertIn('exclude: ["input", "data", "tests"]', yml)

    def test_check_local_links_detects_valid_missing_and_escaping(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            docs_dir = Path(tmp) / "docs"
            (docs_dir / "learning").mkdir(parents=True)
            (docs_dir / "ok.js").write_text("", encoding="utf-8")
            page = docs_dir / "learning" / "page.html"
            page.write_text(
                '<script src="../ok.js?v=9"></script>'
                '<script src="../missing.js"></script>'
                '<a href="../../outside.html">escape</a>'
                '<a href="https://example.com/x.html">ext</a>'
                '<a href="#section">anchor</a>',
                encoding="utf-8",
            )
            issues = build_site.check_local_links(page, docs_dir)
            self.assertEqual(len(issues), 2)
            self.assertTrue(any("missing.js" in msg for msg in issues))
            self.assertTrue(any("escapes docs/" in msg for msg in issues))


if __name__ == "__main__":
    unittest.main()
