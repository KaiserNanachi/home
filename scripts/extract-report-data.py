#!/usr/bin/env python3
"""Extract R Markdown htmlwidget datasets and static assets into public/.

Must be run BEFORE `vite build` overwrites docs/.
Produces XSS-free structured JSON files under public/data/reports/.
"""
from __future__ import annotations

import html
import json
import re
import shutil
import sys
from html.parser import HTMLParser
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DOCS = ROOT / "docs"
PUBLIC = ROOT / "public"
REPORTS_OUT = PUBLIC / "data" / "reports"


class PopupTableParser(HTMLParser):
    """Parse mapview popup HTML tables into plain [key, value] pairs."""

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.rows: list[list[str]] = []
        self._in_tr = False
        self._cell_tag: str | None = None
        self._buf: list[str] = []
        self._th: list[str] = []
        self._td: list[str] = []

    def handle_starttag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        if tag == "tr":
            self._in_tr = True
            self._th = []
            self._td = []
        elif self._in_tr and tag in ("th", "td"):
            self._cell_tag = tag
            self._buf = []

    def handle_endtag(self, tag: str) -> None:
        if tag in ("th", "td") and self._cell_tag == tag:
            text = html.unescape("".join(self._buf)).replace("\u2003", "").strip()
            if tag == "th":
                self._th.append(text)
            else:
                self._td.append(text)
            self._cell_tag = None
            self._buf = []
        elif tag == "tr" and self._in_tr:
            if self._th and self._td:
                key = self._th[0]
                val = self._td[-1]
                # Skip R geometry type placeholder rows
                if key and key != "geometry" and val != "sfc_POLYGON" and val != "sfc_POINT":
                    self.rows.append([key, val])
            self._in_tr = False

    def handle_data(self, data: str) -> None:
        if self._cell_tag:
            self._buf.append(data)


def parse_popup(raw_html: str | None) -> list[list[str]]:
    if not raw_html:
        return []
    parser = PopupTableParser()
    parser.feed(raw_html)
    # Strip any lingering tags just in case (defensive check)
    clean: list[list[str]] = []
    for k, v in parser.rows:
        ck = re.sub(r"<[^>]*>", "", k).strip()
        cv = re.sub(r"<[^>]*>", "", v).strip()
        clean.append([ck, cv])
    return clean


def round_rings(poly_entry: list) -> list[list[list[list[float]]]]:
    """Convert R leaflet multipolygon entry into rounded [lat, lng] rings.

    Output shape: Polygon[] -> Ring[] -> [lat, lng][].
    """
    polygons: list[list[list[list[float]]]] = []
    for poly in poly_entry:
        rings: list[list[list[float]]] = []
        for ring in poly:
            lats = ring["lat"]
            lngs = ring["lng"]
            coords = [[round(float(lat), 5), round(float(lng), 5)] for lat, lng in zip(lats, lngs)]
            rings.append(coords)
        polygons.append(rings)
    return polygons


def parse_legend(raw: dict) -> dict:
    colors = raw.get("colors", [])
    labels = [str(x) for x in raw.get("labels", [])]
    leg_type = raw.get("type", "factor")
    title = str(raw.get("title") or "")
    na_color = raw.get("na_color")
    na_label = raw.get("na_label")
    opacity = float(raw.get("opacity", 1))
    if leg_type == "numeric" and colors:
        # R leaflet encodes CSS linear-gradient stops inside colors[0]
        # e.g. "#4B0055 , #4B0055 0%, #2E4480 18.5%, ..., #FDE333 "
        raw_stops = str(colors[0])
        # Sanitize to strict gradient tokens: hex colors + optional percent
        stop_matches = re.findall(r"#[0-9A-Fa-f]{3,8}(?:\s+\d+(?:\.\d+)?%)?", raw_stops)
        # Skip the leading standalone duplicate color if followed by "0%"
        if len(stop_matches) >= 2 and "%" not in stop_matches[0] and "%" in stop_matches[1]:
            stop_matches = stop_matches[1:]
        gradient = ", ".join(stop_matches)
        return {
            "type": "numeric",
            "title": title,
            "gradient": gradient,
            "labels": labels,
            "naColor": na_color,
            "naLabel": na_label,
            "opacity": opacity,
        }
    return {
        "type": "factor",
        "title": title,
        "colors": [str(c) for c in colors],
        "labels": labels,
        "naColor": na_color,
        "naLabel": na_label,
        "opacity": opacity,
    }


def extract_widgets(html_path: Path) -> dict[str, dict]:
    text = html_path.read_text(encoding="utf-8", errors="replace")
    result: dict[str, dict] = {}
    for m in re.finditer(
        r'<script type="application/json" data-for="(htmlwidget-[^"]+)">(.*?)</script>',
        text,
        re.S,
    ):
        result[m.group(1)] = json.loads(m.group(2))["x"]
    return result


def get_value(val, idx: int, default):
    if isinstance(val, list):
        return val[idx] if idx < len(val) else default
    return default if val is None else val


def extract_bounds(x: dict) -> list[list[float]]:
    lim = x["limits"]
    return [
        [round(float(lim["lat"][0]), 5), round(float(lim["lng"][0]), 5)],
        [round(float(lim["lat"][1]), 5), round(float(lim["lng"][1]), 5)],
    ]


def assert_no_html_in_json(obj, path: str) -> None:
    raw = json.dumps(obj, ensure_ascii=False)
    if "<script" in raw.lower() or "javascript:" in raw.lower():
        raise ValueError(f"Unsafe string detected in {path}")
    # Check popup strings have no HTML tags
    def walk(node):
        if isinstance(node, dict):
            for k, v in node.items():
                if k in ("popup", "label", "title") and isinstance(v, str):
                    if "<" in v or ">" in v:
                        raise ValueError(f"Unparsed HTML in {path} key={k}: {v[:80]}")
                elif k == "props" and isinstance(v, list):
                    for pair in v:
                        for cell in pair:
                            if isinstance(cell, str) and ("<tr" in cell or "<td" in cell or "<th" in cell or "<div" in cell):
                                raise ValueError(f"Unparsed HTML in {path} props: {cell[:80]}")
                else:
                    walk(v)
        elif isinstance(node, list):
            for item in node:
                walk(item)
    walk(obj)


def write_json(path: Path, payload: dict) -> None:
    assert_no_html_in_json(payload, str(path.relative_to(ROOT)))
    path.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(payload, ensure_ascii=False, separators=(",", ":"))
    path.write_text(text, encoding="utf-8")
    print(f"  wrote {path.relative_to(ROOT)} ({len(text) / 1024:.1f} KB)")


def copy_static_assets() -> None:
    print("Copying static assets into public/...")
    favicon_src = ROOT / "site-assets" / "favicon.svg"
    if not favicon_src.exists():
        favicon_src = DOCS / "site-assets" / "favicon.svg"
    for dst in (PUBLIC / "favicon.svg", PUBLIC / "site-assets" / "favicon.svg"):
        dst.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(favicon_src, dst)

    images_src = DOCS / "images"
    images_dst = PUBLIC / "images"
    if images_dst.exists():
        shutil.rmtree(images_dst)
    shutil.copytree(images_src, images_dst)
    print(f"  copied {len(list(images_dst.iterdir()))} files to public/images/")

    fig_src = DOCS / "shumi_files" / "figure-html"
    fig_dst = PUBLIC / "shumi_files" / "figure-html"
    if fig_dst.exists():
        shutil.rmtree(fig_dst)
    shutil.copytree(fig_src, fig_dst)
    print(f"  copied {len(list(fig_dst.iterdir()))} files to public/shumi_files/figure-html/")

    csv_src = ROOT / "learning" / "chinese-vocabulary.csv"
    csv_dst = PUBLIC / "learning" / "chinese-vocabulary.csv"
    csv_dst.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(csv_src, csv_dst)
    print(f"  copied {csv_dst.relative_to(ROOT)}")


def extract_shumi() -> None:
    print("Extracting shumi.html widgets...")
    widgets = extract_widgets(DOCS / "shumi.html")

    # 1. Kuril map
    kuril = widgets["htmlwidget-dbf7f0b9b4785ff002c1"]
    poly_call = next(c for c in kuril["calls"] if c["method"] == "addPolygons")
    legend_calls = [c for c in kuril["calls"] if c["method"] == "addLegend"]
    polys = poly_call["args"][0]
    opts = poly_call["args"][3]
    popups = poly_call["args"][4] or []
    labels = poly_call["args"][6] or []

    features = []
    for i, poly in enumerate(polys):
        features.append({
            "rings": round_rings(poly),
            "fillColor": str(get_value(opts.get("fillColor"), i, "#6666FF")),
            "fillOpacity": float(get_value(opts.get("fillOpacity"), i, 0.6)),
            "color": str(get_value(opts.get("color"), i, "#333333")),
            "weight": float(get_value(opts.get("weight"), i, 1)),
            "opacity": float(get_value(opts.get("opacity"), i, 0.8)),
            "label": str(labels[i]) if i < len(labels) and labels[i] is not None else "",
            "props": parse_popup(popups[i] if i < len(popups) else None),
        })
    assert len(features) == 22, f"Expected 22 kuril polygons, got {len(features)}"
    write_json(REPORTS_OUT / "shumi-kuril-map.json", {
        "bounds": extract_bounds(kuril),
        "layerName": "クリル諸島・サハリン州（RUS ID_1=60）",
        "features": features,
        "legends": [parse_legend(c["args"][0]) for c in legend_calls],
    })

    # 2. East Russia DataTable
    dt = widgets["htmlwidget-a358a2da33ac844ed641"]
    cols_data = dt["data"]  # column-major: [rowIndex, NAME_1, NAME_2, year, lperarea]
    n_rows = len(cols_data[0])
    assert n_rows == 5640, f"Expected 5640 east rows, got {n_rows}"
    rows = [
        [
            str(cols_data[1][i]),
            str(cols_data[2][i]),
            int(cols_data[3][i]),
            round(float(cols_data[4][i]), 6),
        ]
        for i in range(n_rows)
    ]
    write_json(REPORTS_OUT / "shumi-east-table.json", {
        "columns": ["NAME_1", "NAME_2", "year", "lperarea"],
        "rows": rows,
    })


def extract_childexp() -> None:
    print("Extracting childexp.html widgets...")
    widgets = extract_widgets(DOCS / "childexp.html")

    # 1. Hotspot map (map6 polygons + sfa circle markers)
    hs = widgets["htmlwidget-2e0b8f29edb97ef58608"]
    poly_call = next(c for c in hs["calls"] if c["method"] == "addPolygons")
    circle_call = next(c for c in hs["calls"] if c["method"] == "addCircleMarkers")
    legend_calls = [c for c in hs["calls"] if c["method"] == "addLegend"]

    polys = poly_call["args"][0]
    popts = poly_call["args"][3]
    ppopups = poly_call["args"][4] or []
    plabels = poly_call["args"][6] or []
    polygons = []
    for i, poly in enumerate(polys):
        polygons.append({
            "rings": round_rings(poly),
            "fillColor": str(get_value(popts.get("fillColor"), i, "#FF0000")),
            "fillOpacity": float(get_value(popts.get("fillOpacity"), i, 0.55)),
            "color": str(get_value(popts.get("color"), i, "transparent")),
            "weight": float(get_value(popts.get("weight"), i, 0.5)),
            "opacity": float(get_value(popts.get("opacity"), i, 0.5)),
            "label": str(plabels[i]) if i < len(plabels) and plabels[i] is not None else "",
            "props": parse_popup(ppopups[i] if i < len(ppopups) else None),
        })

    lats = circle_call["args"][0]
    lngs = circle_call["args"][1]
    radius = float(circle_call["args"][2] or 6)
    copts = circle_call["args"][5]
    cpopups = circle_call["args"][8] or []
    clabels = circle_call["args"][10] or []
    points = []
    for i in range(len(lats)):
        points.append({
            "lat": round(float(lats[i]), 5),
            "lng": round(float(lngs[i]), 5),
            "radius": radius,
            "fillColor": str(get_value(copts.get("fillColor"), i, "#FFA500")),
            "fillOpacity": float(get_value(copts.get("fillOpacity"), i, 0.75)),
            "color": str(get_value(copts.get("color"), i, "#333333")),
            "weight": float(get_value(copts.get("weight"), i, 1)),
            "opacity": float(get_value(copts.get("opacity"), i, 0.85)),
            "label": str(clabels[i]) if i < len(clabels) and clabels[i] is not None else "",
            "props": parse_popup(cpopups[i] if i < len(cpopups) else None),
        })

    assert len(polygons) == 485, f"Expected 485 hotspot polygons, got {len(polygons)}"
    assert len(points) == 74, f"Expected 74 hotspot points, got {len(points)}"
    write_json(REPORTS_OUT / "childexp-hotspot.json", {
        "bounds": extract_bounds(hs),
        "polygonLayerName": "map6 - hotspot",
        "pointLayerName": "sfa - hot",
        "polygons": polygons,
        "points": points,
        "legends": [parse_legend(c["args"][0]) for c in legend_calls],
    })

    # 2. Combined map5 (deduplicate 6,145 shared polygon geometries across exp2 & exp1)
    m_exp2 = widgets["htmlwidget-9d49a237cbc406e94f2f"]
    m_exp1 = widgets["htmlwidget-833c246f6e36e0a24aee"]
    c2 = next(c for c in m_exp2["calls"] if c["method"] == "addPolygons")
    c1 = next(c for c in m_exp1["calls"] if c["method"] == "addPolygons")
    leg2 = parse_legend(next(c for c in m_exp2["calls"] if c["method"] == "addLegend")["args"][0])
    leg1 = parse_legend(next(c for c in m_exp1["calls"] if c["method"] == "addLegend")["args"][0])

    polys2 = c2["args"][0]
    opts2 = c2["args"][3]
    popups2 = c2["args"][4] or []
    labels2 = c2["args"][6] or []

    opts1 = c1["args"][3]
    labels1 = c1["args"][6] or []

    assert len(polys2) == 6145, f"Expected 6145 map5 polygons, got {len(polys2)}"
    assert len(c1["args"][0]) == 6145, f"Expected 6145 map5 exp1 polygons, got {len(c1['args'][0])}"

    # Verify geometry alignment on first, middle, and last polygons
    for idx in (0, 3000, 6144):
        assert polys2[idx] == c1["args"][0][idx], f"Geometry mismatch at index {idx}"

    combined = []
    for i, poly in enumerate(polys2):
        combined.append({
            "rings": round_rings(poly),
            "fillExp2": str(get_value(opts2.get("fillColor"), i, "#BEBEBE")),
            "fillExp1": str(get_value(opts1.get("fillColor"), i, "#BEBEBE")),
            "labelExp2": str(labels2[i]) if i < len(labels2) and labels2[i] is not None else "",
            "labelExp1": str(labels1[i]) if i < len(labels1) and labels1[i] is not None else "",
            "props": parse_popup(popups2[i] if i < len(popups2) else None),
        })
    write_json(REPORTS_OUT / "childexp-map5.json", {
        "bounds": extract_bounds(m_exp2),
        "legendExp2": leg2,
        "legendExp1": leg1,
        "features": combined,
    })

    # 3. Mesh map (hamamesh3 - total)
    mesh = widgets["htmlwidget-f62ab9b3d0363ffa52d9"]
    mc = next(c for c in mesh["calls"] if c["method"] == "addPolygons")
    mlegs = [parse_legend(c["args"][0]) for c in mesh["calls"] if c["method"] == "addLegend"]
    mpolys = mc["args"][0]
    mopts = mc["args"][3]
    mpopups = mc["args"][4] or []
    mlabels = mc["args"][6] or []
    assert len(mpolys) == 566, f"Expected 566 mesh polygons, got {len(mpolys)}"

    mfeatures = []
    for i, poly in enumerate(mpolys):
        mfeatures.append({
            "rings": round_rings(poly),
            "fillColor": str(get_value(mopts.get("fillColor"), i, "#BEBEBE")),
            "fillOpacity": float(get_value(mopts.get("fillOpacity"), i, 0.65)),
            "color": str(get_value(mopts.get("color"), i, "#FFFFFF")),
            "weight": float(get_value(mopts.get("weight"), i, 0.5)),
            "opacity": float(get_value(mopts.get("opacity"), i, 0.7)),
            "label": str(mlabels[i]) if i < len(mlabels) and mlabels[i] is not None else "",
            "props": parse_popup(mpopups[i] if i < len(mpopups) else None),
        })
    write_json(REPORTS_OUT / "childexp-mesh.json", {
        "bounds": extract_bounds(mesh),
        "layerName": "hamamesh3 - total",
        "features": mfeatures,
        "legends": mlegs,
    })


def main() -> int:
    copy_static_assets()
    extract_shumi()
    extract_childexp()
    print("Extraction complete.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
