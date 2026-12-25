#!/usr/bin/env python3
"""Build and validate the static FIELD NOTES site from single-source config.

Usage:
  python3 scripts/build-site.py          # Sync sources, headers, config, and docs/
  python3 scripts/build-site.py --check  # Verify docs/, config sync, and local links without writing
"""
from __future__ import annotations

import html
import json
import re
import sys
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit

ROOT = Path(__file__).resolve().parent.parent
CONFIG_PATH = ROOT / "site.config.json"
SRC_DIR = ROOT / "src"
ASSETS_DIR = ROOT / "site-assets"
SITE_JS_PATH = ASSETS_DIR / "site.js"
SITE_YML_PATH = ROOT / "_site.yml"
LEARNING_DIR = ROOT / "learning"
INCLUDES_DIR = ROOT / "includes"
DOCS_DIR = ROOT / "docs"

HEADER_RE = re.compile(r'<header\s+id="site-header"\s+class="site-header">.*?</header>', re.DOTALL)
SITE_ASSET_VER_RE = re.compile(r'(site-assets/site\.(?:css|js))(?:\?v=[^"\'\s>]+)?')
LOCAL_ASSET_REF_RE = re.compile(
    r'((?:href|src)=["\'])(?!https?://|//|data:|mailto:|#)([^"\'\s>?]+\.(?:css|js))(?:\?v=[^"\'\s>]*)?(["\'])'
)
SITE_CONFIG_BLOCK_RE = re.compile(
    r'/\* SITE_CONFIG_START \*/.*?/\* SITE_CONFIG_END \*/',
    re.DOTALL,
)
LEARNING_EXCLUDED = {"README.md"}


def load_config() -> dict:
    return json.loads(CONFIG_PATH.read_text(encoding="utf-8"))


def build_header_html(config: dict, prefix: str = "", current_href: str | None = None) -> str:
    site_name = html.escape(config["siteName"])
    home_label = html.escape(config["homeLabel"], quote=True)
    parts: list[str] = []
    for group_idx, group in enumerate(config["navGroups"]):
        if group_idx > 0:
            parts.append('<span class="site-nav-sep" aria-hidden="true"></span>')
        for item in group["items"]:
            href = item["href"]
            link_href = f"{prefix}{href}"
            label = html.escape(item["label"])
            current = ' aria-current="page"' if current_href == href else ""
            parts.append(f'<a href="{html.escape(link_href, quote=True)}"{current}>{label}</a>')
    nav_html = "".join(parts)
    return (
        f'<header id="site-header" class="site-header">'
        f'<div class="site-header-inner">'
        f'<a class="site-logo" href="{html.escape(prefix + "index.html", quote=True)}" aria-label="{home_label}">{site_name}</a>'
        f'<nav class="site-nav" aria-label="メインナビゲーション">{nav_html}</nav>'
        f"</div></header>"
    )


def build_site_head_html(config: dict) -> str:
    version = config["assetVersion"]
    return (
        '<link rel="icon" href="site-assets/favicon.svg" type="image/svg+xml">\n'
        "<script>document.documentElement.classList.add('rmd-shell');</script>\n"
        f'<link rel="stylesheet" href="site-assets/site.css?v={version}">\n'
        f'<script defer src="site-assets/site.js?v={version}"></script>\n'
        "<style>\n"
        "html.code-folding-pending pre:is(.r, .python, .bash, .sql, .cpp, .stan, .julia, .foldable):not(.fold-none):not(.fold-show):not(.r-code-collapse pre),\n"
        "html.code-folding-pending pre:is(.r, .python, .bash, .sql, .cpp, .stan, .julia, .foldable).fold-hide:not(.fold-none):not(.r-code-collapse pre) {\n"
        "  display: none;\n"
        "}\n"
        "</style>\n"
        "<script>\n"
        "(function () {\n"
        r"  var reports = /\/(shumi|topicmodel|childexp)\.html$/;" "\n"
        "  if (!reports.test(window.location.pathname) || typeof window.initializeCodeFolding !== 'function' ||\n"
        "      !window.jQuery || !window.jQuery.fn.collapse) return;\n\n"
        "  var initialize = window.initializeCodeFolding;\n"
        "  document.documentElement.classList.add('code-folding-pending');\n"
        "  window.initializeCodeFolding = function () {\n"
        "    try {\n"
        "      return initialize.apply(this, arguments);\n"
        "    } finally {\n"
        "      document.documentElement.classList.remove('code-folding-pending');\n"
        "    }\n"
        "  };\n"
        "  window.addEventListener('DOMContentLoaded', function () {\n"
        "    window.setTimeout(function () {\n"
        "      document.documentElement.classList.remove('code-folding-pending');\n"
        "    }, 2000);\n"
        "  });\n"
        "})();\n"
        "</script>"
    )


def render_site_js_config(config: dict) -> str:
    groups = [
        [[item["label"], item["href"]] for item in group["items"]]
        for group in config["navGroups"]
    ]
    lines = [
        "/* SITE_CONFIG_START */",
        "  const siteConfig = {",
        f'    siteName: {json.dumps(config["siteName"], ensure_ascii=False)},',
        f'    homeLabel: {json.dumps(config["homeLabel"], ensure_ascii=False)},',
        "    navGroups: [",
    ]
    for group_idx, group in enumerate(groups):
        lines.append("      [")
        for item_idx, pair in enumerate(group):
            comma = "," if item_idx < len(group) - 1 else ""
            lines.append(f"        {json.dumps(pair, ensure_ascii=False)}{comma}")
        comma = "," if group_idx < len(groups) - 1 else ""
        lines.append(f"      ]{comma}")
    lines.extend([
        "    ]",
        "  };",
        "  /* SITE_CONFIG_END */",
    ])
    return "\n".join(lines)


def sync_site_js_config(text: str, config: dict) -> str:
    if not SITE_CONFIG_BLOCK_RE.search(text):
        raise ValueError("Missing /* SITE_CONFIG_START */ ... /* SITE_CONFIG_END */ markers in site-assets/site.js")
    block = render_site_js_config(config)
    return SITE_CONFIG_BLOCK_RE.sub(lambda _: block, text, count=1)


def build_site_yml(config: dict) -> str:
    nav_lines = [
        'name: "bibou"',
        "",
        "navbar:",
        f'  title: {json.dumps(config["siteName"], ensure_ascii=False)}',
        "  right:",
    ]
    for group in config["navGroups"]:
        for item in group["items"]:
            nav_lines.append(f'    - text: {json.dumps(item["label"], ensure_ascii=False)}')
            nav_lines.append(f'      href: {item["href"]}')
    exclude_json = json.dumps(config.get("rmdExclude", ["input", "data"]), ensure_ascii=False)
    nav_lines.extend([
        "",
        "output:",
        "  html_document:",
        "    includes:",
        "      in_header: includes/site-head.html",
        "      before_body: includes/site-header.html",
        "    theme:",
        "      version: 4",
        "",
        "    highlight: textmate",
        "    toc: true",
        "    toc_float:",
        "      collapse: false",
        '    df_print: "kable"',
        "",
        "",
        'output_dir: "docs"',
        f"exclude: {exclude_json}",
        "",
    ])
    return "\n".join(nav_lines)


def update_header_and_assets(content: str, header_html: str, version: str) -> str:
    if not HEADER_RE.search(content):
        raise ValueError('Missing <header id="site-header" class="site-header">...</header>')
    updated = HEADER_RE.sub(lambda _: header_html, content, count=1)
    updated = SITE_ASSET_VER_RE.sub(rf"\1?v={version}", updated)
    return updated


def update_learning_page(content: str, header_html: str, version: str) -> str:
    if not HEADER_RE.search(content):
        raise ValueError('Missing <header id="site-header" class="site-header">...</header>')
    updated = HEADER_RE.sub(lambda _: header_html, content, count=1)
    updated = LOCAL_ASSET_REF_RE.sub(rf"\1\2?v={version}\3", updated)
    return updated


def render_src_page(name: str, config: dict) -> str:
    raw = (SRC_DIR / name).read_text(encoding="utf-8")
    version = config["assetVersion"]
    header_html = build_header_html(config, prefix="", current_href=name)
    return raw.replace("<!-- SITE_HEADER -->", header_html).replace("{{ASSET_VERSION}}", version)


def sync_file_if_changed(src_path: Path, dst_path: Path) -> bool:
    data = src_path.read_bytes()
    if dst_path.exists() and dst_path.read_bytes() == data:
        return False
    dst_path.parent.mkdir(parents=True, exist_ok=True)
    dst_path.write_bytes(data)
    return True


def write_text_if_changed(path: Path, text: str) -> bool:
    if path.exists() and path.read_text(encoding="utf-8") == text:
        return False
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8", newline="") as handle:
        handle.write(text)
    return True


def mirror_directory(src_dir: Path, dst_dir: Path, exclude: set[str] | None = None) -> list[str]:
    exclude = exclude or set()
    changes: list[str] = []
    dst_dir.mkdir(parents=True, exist_ok=True)
    expected = set()
    for src_path in sorted(src_dir.iterdir()):
        if not src_path.is_file() or src_path.name in exclude:
            continue
        expected.add(src_path.name)
        dst_path = dst_dir / src_path.name
        if sync_file_if_changed(src_path, dst_path):
            changes.append(f"sync {dst_path.relative_to(ROOT)}")
    for dst_path in sorted(dst_dir.iterdir()):
        if dst_path.is_file() and dst_path.name not in expected:
            dst_path.unlink()
            changes.append(f"remove {dst_path.relative_to(ROOT)}")
    return changes


def diff_directory(src_dir: Path, dst_dir: Path, exclude: set[str] | None = None) -> list[str]:
    exclude = exclude or set()
    issues: list[str] = []
    if not dst_dir.is_dir():
        return [f"missing directory: {dst_dir.relative_to(ROOT)}"]
    expected = set()
    for src_path in sorted(src_dir.iterdir()):
        if not src_path.is_file() or src_path.name in exclude:
            continue
        expected.add(src_path.name)
        dst_path = dst_dir / src_path.name
        if not dst_path.exists():
            issues.append(f"missing file: {dst_path.relative_to(ROOT)}")
        elif dst_path.read_bytes() != src_path.read_bytes():
            issues.append(f"out of sync: {dst_path.relative_to(ROOT)} != {src_path.relative_to(ROOT)}")
    for dst_path in sorted(dst_dir.iterdir()):
        if dst_path.is_file() and dst_path.name not in expected:
            issues.append(f"stale file in docs: {dst_path.relative_to(ROOT)}")
    return issues


class LocalLinkParser(HTMLParser):
    ATTR_MAP = {
        "a": "href",
        "link": "href",
        "script": "src",
        "img": "src",
    }

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.refs: list[tuple[str, str]] = []

    def handle_starttag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        attr_name = self.ATTR_MAP.get(tag)
        if not attr_name:
            return
        for key, value in attrs:
            if key == attr_name and value:
                self.refs.append((tag, value))


def check_local_links(html_path: Path, docs_dir: Path | None = None) -> list[str]:
    docs_root = (docs_dir or DOCS_DIR).resolve()
    issues: list[str] = []
    parser = LocalLinkParser()
    parser.feed(html_path.read_text(encoding="utf-8", errors="replace"))
    for tag, raw_ref in parser.refs:
        ref = raw_ref.strip()
        if not ref or ref.startswith("#"):
            continue
        parts = urlsplit(ref)
        if parts.scheme or parts.netloc:
            continue
        decoded = unquote(parts.path)
        if not decoded:
            continue
        if decoded.startswith("/"):
            target = (docs_root / decoded.lstrip("/")).resolve()
        else:
            target = (html_path.parent / decoded).resolve()
        try:
            target.relative_to(docs_root)
        except ValueError:
            issues.append(f"link escapes docs/ in {html_path.relative_to(docs_root.parent)}: <{tag}> {ref}")
            continue
        if not target.exists():
            issues.append(f"broken local link in {html_path.relative_to(docs_root.parent)}: <{tag}> {ref}")
    return issues


def run_build(config: dict) -> int:
    version = config["assetVersion"]
    changes: list[str] = []

    header_root = build_header_html(config, prefix="")
    if write_text_if_changed(INCLUDES_DIR / "site-header.html", header_root + "\n"):
        changes.append("update includes/site-header.html")
    if write_text_if_changed(INCLUDES_DIR / "site-head.html", build_site_head_html(config) + "\n"):
        changes.append("update includes/site-head.html")
    if write_text_if_changed(SITE_YML_PATH, build_site_yml(config)):
        changes.append("update _site.yml")

    site_js_original = SITE_JS_PATH.read_text(encoding="utf-8")
    site_js_updated = sync_site_js_config(site_js_original, config)
    if write_text_if_changed(SITE_JS_PATH, site_js_updated):
        changes.append("update site-assets/site.js")

    for name in config["pages"]["src"]:
        rendered = render_src_page(name, config)
        if write_text_if_changed(DOCS_DIR / name, rendered):
            changes.append(f"render docs/{name}")

    for html_path in sorted(LEARNING_DIR.glob("*.html")):
        rel_href = f"learning/{html_path.name}"
        header_html = build_header_html(config, prefix="../", current_href=rel_href)
        original = html_path.read_text(encoding="utf-8")
        updated = update_learning_page(original, header_html, version)
        if updated != original:
            with html_path.open("w", encoding="utf-8", newline="") as handle:
                handle.write(updated)
            changes.append(f"update {rel_href}")

    changes.extend(mirror_directory(ASSETS_DIR, DOCS_DIR / "site-assets"))
    changes.extend(mirror_directory(LEARNING_DIR, DOCS_DIR / "learning", exclude=LEARNING_EXCLUDED))

    for report in config["pages"]["reports"]:
        report_path = DOCS_DIR / report
        if not report_path.exists():
            print(f"ERROR: missing report {report_path.relative_to(ROOT)}", file=sys.stderr)
            return 1
        header_html = build_header_html(config, prefix="", current_href=report)
        with report_path.open("r", encoding="utf-8", newline="") as handle:
            original = handle.read()
        updated = update_header_and_assets(original, header_html, version)
        if updated != original:
            with report_path.open("w", encoding="utf-8", newline="") as handle:
                handle.write(updated)
            changes.append(f"update docs/{report} (header/assets)")

    if changes:
        print("Build complete:")
        for line in changes:
            print(f"  - {line}")
    else:
        print("Build complete: everything already up to date.")
    return 0


def run_check(config: dict) -> int:
    version = config["assetVersion"]
    issues: list[str] = []

    expected_header_root = build_header_html(config, prefix="") + "\n"
    if not (INCLUDES_DIR / "site-header.html").exists() or (INCLUDES_DIR / "site-header.html").read_text(encoding="utf-8") != expected_header_root:
        issues.append("out of sync: includes/site-header.html")

    expected_head = build_site_head_html(config) + "\n"
    if not (INCLUDES_DIR / "site-head.html").exists() or (INCLUDES_DIR / "site-head.html").read_text(encoding="utf-8") != expected_head:
        issues.append("out of sync: includes/site-head.html")

    expected_site_yml = build_site_yml(config)
    if not SITE_YML_PATH.exists() or SITE_YML_PATH.read_text(encoding="utf-8") != expected_site_yml:
        issues.append("out of sync: _site.yml")

    site_js_text = SITE_JS_PATH.read_text(encoding="utf-8")
    if sync_site_js_config(site_js_text, config) != site_js_text:
        issues.append("out of sync: site-assets/site.js")

    if (DOCS_DIR / "data").exists():
        issues.append("unexpected duplicate directory: docs/data/ should be removed")

    for name in config["pages"]["src"]:
        dst_path = DOCS_DIR / name
        expected = render_src_page(name, config)
        if not dst_path.exists():
            issues.append(f"missing file: docs/{name}")
        elif dst_path.read_text(encoding="utf-8") != expected:
            issues.append(f"out of sync: docs/{name} != src/{name}")

    issues.extend(diff_directory(ASSETS_DIR, DOCS_DIR / "site-assets"))
    issues.extend(diff_directory(LEARNING_DIR, DOCS_DIR / "learning", exclude=LEARNING_EXCLUDED))

    for html_path in sorted(LEARNING_DIR.glob("*.html")):
        rel_href = f"learning/{html_path.name}"
        header_html = build_header_html(config, prefix="../", current_href=rel_href)
        text = html_path.read_text(encoding="utf-8")
        if update_learning_page(text, header_html, version) != text:
            issues.append(f"header or asset version out of sync: {rel_href}")

    for report in config["pages"]["reports"]:
        report_path = DOCS_DIR / report
        if not report_path.exists():
            issues.append(f"missing report: docs/{report}")
            continue
        header_html = build_header_html(config, prefix="", current_href=report)
        with report_path.open("r", encoding="utf-8", newline="") as handle:
            text = handle.read()
        if header_html not in text:
            issues.append(f"header out of sync: docs/{report}")
        for ext in ("css", "js"):
            expected_asset = f"site-assets/site.{ext}?v={version}"
            if expected_asset not in text:
                issues.append(f"missing {expected_asset} in docs/{report}")

    html_targets = [DOCS_DIR / name for name in config["pages"]["src"]]
    html_targets.extend(sorted((DOCS_DIR / "learning").glob("*.html")))
    report_targets = [DOCS_DIR / report for report in config["pages"]["reports"]]
    for html_path in [*html_targets, *report_targets]:
        if html_path.exists():
            issues.extend(check_local_links(html_path, DOCS_DIR))

    if issues:
        print("Check FAILED:", file=sys.stderr)
        for issue in issues:
            print(f"  - {issue}", file=sys.stderr)
        return 1

    print(
        f"Check PASSED: {len(html_targets)} HTML pages + {len(config['pages']['reports'])} reports verified "
        f"(assetVersion={version})."
    )
    return 0


def main() -> int:
    config = load_config()
    if "--check" in sys.argv[1:]:
        return run_check(config)
    return run_build(config)


if __name__ == "__main__":
    raise SystemExit(main())
