#!/usr/bin/env python3
"""Merge existing 2,000 Chinese words with generated HSK 3.0 Level 1-5 additions.

Outputs:
  - src/data/chinese-vocabulary.json  (4,408 rows, 12-element tuples)
  - public/learning/chinese-vocabulary.csv (UTF-8 with BOM, 4,408 rows)
  - src/data/chinese-meta.ts          (lightweight metadata constants)
"""

import csv
import json
import re
from collections import Counter, defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
EXISTING_JSON = ROOT / "src" / "data" / "chinese-vocabulary.json"
OUT_JSON = ROOT / "src" / "data" / "chinese-vocabulary.json"
OUT_CSV = ROOT / "public" / "learning" / "chinese-vocabulary.csv"
OUT_META = ROOT / "src" / "data" / "chinese-meta.ts"

SCRATCH = Path("/home/kaiser/.gemini/antigravity-cli/brain/adfa079c-d5c8-4288-9595-6aed1b8fbb1f/scratch")
HSK_CSV = SCRATCH / "hsk-3.0-all.csv"
BATCH_DIR = SCRATCH / "hsk_batches"
BATCH_OUT_DIR = SCRATCH / "hsk_out"

LEVEL_ORDER = {"1": 1, "2": 2, "3": 3, "4": 4, "5": 5, "6": 6, "7-9": 7}

LEGACY_PINYIN_FIXES = {
    # 地 -> de* ICU errors
    "地区": "dìqū",
    "地方": "dìfang",
    "地铁站": "dìtiězhàn",
    "地图": "dìtú",
    "地方政府": "dìfangzhèngfǔ",
    "地带": "dìdài",
    "地址": "dìzhǐ",
    "目的地": "mùdìdì",
    "落地签": "luòdìqiān",
    "地热": "dìrè",
    "地主": "dìzhǔ",
    # Other misreadings
    "银行卡": "yínhángkǎ",
    "音乐": "yīnyuè",
    "首都": "shǒudū",
    "番茄": "fānqié",
    "延长": "yáncháng",
    "擅长": "shàncháng",
    "暖和": "nuǎnhuo",
    "教": "jiāo",
    # Non-homograph neutral tone normalization
    "包子": "bāozi",
    "饺子": "jiǎozi",
    "妻子": "qīzi",
    "丈夫": "zhàngfu",
    "眼睛": "yǎnjing",
    "意思": "yìsi",
    "舒服": "shūfu",
    "记得": "jìde",
    "裤子": "kùzi",
    "晚上": "wǎnshang",
    "早上": "zǎoshang",
    "外边": "wàibian",
    "男朋友": "nánpéngyou",
    "女朋友": "nǚpéngyou",
    "还是": "háishi",
    "有意思": "yǒu yìsi",
}

ALLOWED_USES = {
    "基本・機能語",
    "人・家族・人間関係",
    "日常・生活・住居",
    "食・買物・サービス",
    "移動・交通・旅行",
    "時間・数・空間",
    "仕事・経済・社会",
    "学習・教育・文化",
    "感情・思考・会話",
    "行動・状態・性質",
    "自然・健康・環境",
    "科学・ICT・メディア",
}

CSV_HEADER = [
    "順位",
    "段階",
    "用途",
    "中国語",
    "ピンイン",
    "日本語",
    "例文（中国語）",
    "例文（日本語）",
    "出典区分",
    "発音・例文の注意",
    "HSK3.0級",
    "品詞",
]

UNSAFE_RE = re.compile(r"<|>|javascript:|[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]", re.IGNORECASE)


def main() -> None:
    if not HSK_CSV.exists():
        raise FileNotFoundError(f"Missing {HSK_CSV}")

    with HSK_CSV.open(encoding="utf-8-sig", newline="") as f:
        hsk_all = list(csv.DictReader(f))
    assert len(hsk_all) == 11000, f"Expected 11000 HSK rows, got {len(hsk_all)}"

    hsk_by_hanzi: dict[str, list[dict[str, str]]] = defaultdict(list)
    hsk15_by_hanzi: dict[str, list[dict[str, str]]] = defaultdict(list)
    for r in hsk_all:
        hsk_by_hanzi[r["hanzi"]].append(r)
        if r["level"] in ("1", "2", "3", "4", "5"):
            hsk15_by_hanzi[r["hanzi"]].append(r)

    with EXISTING_JSON.open(encoding="utf-8") as f:
        raw_existing = json.load(f)

    # Idempotent extraction of the original 2,000 rows
    base_existing = [r[:10] for r in raw_existing if int(r[0]) <= 2000]
    assert len(base_existing) == 2000, f"Expected 2000 existing rows, got {len(base_existing)}"

    merged: list[list[str]] = []
    fixed_pinyin_count = 0

    for row in base_existing:
        rank, stage, use, word, pinyin, meaning, ex_zh, ex_ja, source_type, note = [str(x) for x in row]

        if word in LEGACY_PINYIN_FIXES and pinyin != LEGACY_PINYIN_FIXES[word]:
            pinyin = LEGACY_PINYIN_FIXES[word]
            fixed_pinyin_count += 1
        elif word == "地铁" and pinyin == "detiě":
            pinyin = "dìtiě"
            fixed_pinyin_count += 1

        matches = sorted(
            hsk_by_hanzi.get(word, []),
            key=lambda e: (LEVEL_ORDER[e["level"]], int(e["id"])),
        )
        hsk_level = matches[0]["level"] if matches else ""
        poses: list[str] = []
        for e in matches:
            p = e["part_of_speech"].strip()
            if p and p not in poses:
                poses.append(p)
        pos_str = "、".join(poses)

        h15_matches = sorted(
            hsk15_by_hanzi.get(word, []),
            key=lambda e: (int(e["level"]), int(e["id"])),
        )
        if len(h15_matches) >= 2 and "同形語・多音字あり" not in note:
            parts = []
            for e in h15_matches:
                p_str = e["pinyin"].strip()
                l_str = e["level"].strip()
                ps = e["part_of_speech"].strip()
                parts.append(f"{p_str}（{l_str}級・{ps}）" if ps else f"{p_str}（{l_str}級）")
            note = f"{note} 同形語・多音字あり：{'／'.join(parts)}"

        merged.append([rank, stage, use, word, pinyin, meaning, ex_zh, ex_ja, source_type, note, hsk_level, pos_str])

    # Load generated batches for missing 2,408 words
    batch_files = sorted(BATCH_DIR.glob("batch_*.json"))
    assert len(batch_files) == 41, f"Expected 41 batch files, got {len(batch_files)}"

    rank_num = 2001
    existing_words = {r[3] for r in merged}
    for bf in batch_files:
        specs = json.loads(bf.read_text(encoding="utf-8"))
        out_path = BATCH_OUT_DIR / bf.name
        assert out_path.exists(), f"Missing generated batch output: {out_path}"
        generated = json.loads(out_path.read_text(encoding="utf-8"))
        gen_by_w = {item["w"]: item for item in generated}

        for spec in specs:
            w = spec["w"]
            assert w not in existing_words, f"Duplicate word: {w}"
            assert w in gen_by_w, f"Missing generated entry for {w} in {bf.name}"
            g = gen_by_w[w]
            m = g["m"].strip()
            u = g["u"].strip()
            zh = g["zh"].strip()
            ja = g["ja"].strip()
            assert u in ALLOWED_USES, f"Unexpected use category {u!r} for {w}"
            assert w in zh, f"Example zh missing target word {w!r}: {zh!r}"
            assert m and zh and ja

            base_note = "HSK3.0公式大綱（2025-11）準拠。日本語訳・例文は学習用に独自作成。"
            note = f"{base_note} {spec['homograph_note']}" if spec.get("homograph_note") else base_note
            lvl = spec["lvl"]
            stage = spec["stage"]
            source_type = f"HSK3.0追加（{lvl}級）"

            merged.append([
                str(rank_num),
                stage,
                u,
                w,
                spec["py"],
                m,
                zh,
                ja,
                source_type,
                note,
                lvl,
                spec["pos"],
            ])
            existing_words.add(w)
            rank_num += 1

    # Strict global validation
    assert len(merged) == 4408, f"Expected 4408 merged rows, got {len(merged)}"
    assert len({r[3] for r in merged}) == 4408, "Duplicate words detected!"
    assert all(len(r) == 12 for r in merged), "All rows must have length 12!"
    for r in merged:
        for cell in r:
            assert not UNSAFE_RE.search(cell), f"Unsafe pattern in row {r[0]} ({r[3]}): {cell!r}"

    hsk_counts = Counter(r[10] if r[10] else "extra" for r in merged)
    hsk15_total = sum(hsk_counts[lvl] for lvl in ("1", "2", "3", "4", "5"))
    assert hsk15_total == 3557, f"Expected 3557 HSK 1-5 unique words, got {hsk15_total}"

    # Verify every HSK 1-5 syllabus entry word is represented
    missing_syllabus = [w for w in hsk15_by_hanzi if w not in existing_words]
    assert not missing_syllabus, f"Missing HSK 1-5 words: {missing_syllabus[:10]}"

    # Write compact JSON
    OUT_JSON.write_text(json.dumps(merged, ensure_ascii=False, separators=(",", ":")), encoding="utf-8")

    # Write CSV (UTF-8 with BOM)
    OUT_CSV.parent.mkdir(parents=True, exist_ok=True)
    with OUT_CSV.open("w", encoding="utf-8-sig", newline="") as f:
        writer = csv.writer(f)
        writer.writerow(CSV_HEADER)
        writer.writerows(merged)

    # Write lightweight TS metadata
    meta_ts = f"""// Generated by scripts/build-chinese-vocab.py — do not edit manually.
export const CHINESE_TOTAL_WORDS = {len(merged)};
export const CHINESE_HSK15_WORDS = {hsk15_total};
export const CHINESE_HSK15_SYLLABUS_ENTRIES = 3600;
export const CHINESE_HSK_COUNTS = {{
  '1': {hsk_counts['1']},
  '2': {hsk_counts['2']},
  '3': {hsk_counts['3']},
  '4': {hsk_counts['4']},
  '5': {hsk_counts['5']},
  '6': {hsk_counts['6']},
  '7-9': {hsk_counts['7-9']},
  extra: {hsk_counts['extra']},
}} as const;
"""
    OUT_META.write_text(meta_ts, encoding="utf-8")

    print(f"SUCCESS: wrote {len(merged)} rows to {OUT_JSON.name}, {OUT_CSV.name}, {OUT_META.name}")
    print(f"Fixed legacy pinyin entries: {fixed_pinyin_count}")
    print(f"HSK 1-5 unique words: {hsk15_total} (syllabus entries: 3600)")
    print("Counts:", dict(hsk_counts))


if __name__ == "__main__":
    main()
