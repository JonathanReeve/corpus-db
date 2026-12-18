#!/usr/bin/env python3
"""Extract high-confidence publication dates from local PG metadata & frontmatter of undated
Corpus-DB works (completely offline, zero API calls):

  1. Project Gutenberg RDF `pgterms:marc906` / `pgterms:marc260` (when `--pg-mirror` exists)
  2. Project Gutenberg HTML `#pg-header` `Original publication:` line (from `raw_blob_sha256`)
  3. Frontmatter & title-page text (ALWAYS scanning BOTH `plain_text[:4500]` / `segs[0]` AND
     any `frontmatter` segments so misclassified or partial frontmatter never hides the title page):
       - `frontmatter_first_pub` (high): explicit "First published / First edition ... YYYY"
       - `frontmatter_copyright` (high): "Copyright, 1923, by The Century Co.", "COPYRIGHT IN 1928",
         "© 1923", "Entered, according to Act of Congress, in the year YYYY"
       - `frontmatter_published` (high): "Published March, 1905", "Published in U.S.A., 1929"
       - `frontmatter_imprint` (medium): City + Publisher + YYYY / (YYYY) / Roman numeral year

Every extracted date records:
  - confidence (`high` or `medium`)
  - exact source provenance (`pg_rdf_marc906`, `pg_rdf_marc260`, `pg_header_orig_pub`,
    `frontmatter_first_pub`, `frontmatter_copyright`, `frontmatter_published`,
    `frontmatter_imprint`) + matched snippet in the output NDJSON.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import re
import sqlite3
from pathlib import Path
from typing import Any

from compression import zstd as stdlib_zstd

# Strict ordered frontmatter text patterns from highest confidence to medium confidence
PATTERNS: list[tuple[str, str, re.Pattern[str]]] = [
    (
        "frontmatter_first_pub",
        "high",
        re.compile(
            r"\b(?:first\s+published|first\s+edition|originally\s+published|first\s+printed|first\s+issued|first\s+appeared)"
            r"[^\n]{0,35}?\b(1[5-9]\d{2})\b",
            re.IGNORECASE,
        ),
    ),
    (
        "frontmatter_copyright",
        "high",
        re.compile(
            r"(?:copyright(?:ed)?,?\s*(?:in\s+(?:the\s+year\s+)?)?(?:©\s*)?"
            r"(?:(?:by|in\s+the\s+u\.?s\.?a\.?)\s+[^\n,]{1,45},?\s*)?"
            r"|entered,?\s+according\s+to\s+act\s+of\s+congress,?\s+in\s+the\s+year\s+"
            r"|©\s*)"
            r"(1[7-9]\d{2})\b",
            re.IGNORECASE,
        ),
    ),
    (
        "frontmatter_published",
        "high",
        re.compile(
            r"\bpublished,?\s+(?:in\s+(?:u\.?s\.?a\.?|the\s+united\s+states|great\s+britain|england|london|new\s+york)?,?\s*)?"
            r"(?:(?:january|february|march|april|may|june|july|august|september|october|november|december|jan\.|feb\.|mar\.|apr\.|aug\.|sept\.|oct\.|nov\.|dec\.)\s*,?\s*)?"
            r"(1[6-9]\d{2})\b",
            re.IGNORECASE,
        ),
    ),
    (
        "frontmatter_imprint",
        "medium",
        re.compile(
            r"(?:london|new\s+york|boston|philadelphia|edinburgh|chicago|paris|leipzig|berlin|oxford|cambridge|toronto|dublin|glasgow|manchester|madrid|roma|milano|firenze|wien|münchen|stuttgart|amsterdam|brussels|bruxelles|genève)"
            r"[\s:,;&./-]{1,45}(?:[^\n]{0,65}\n)?[^\n]{0,30}?\(?(1[6-9]\d{2})\)?(?:\s*\.|\s*$|\s+the\s+right|\s+all\s+rights)",
            re.IGNORECASE | re.MULTILINE,
        ),
    ),
]

ROMAN_IMPRINT_RE = re.compile(
    r"(?:london|new\s+york|boston|philadelphia|edinburgh|chicago|paris|leipzig|berlin|oxford|cambridge|toronto|dublin|glasgow|madrid|roma|milano|firenze|wien|amsterdam|bruxelles)"
    r"[\s:,;&./-]{1,45}(?:[^\n]{0,65}\n)?[^\n]{0,25}?\b(M(?:D|CM|DCC|DCCC|DC|C)?[LXVI]{1,10})\b\.?\s*$",
    re.IGNORECASE | re.MULTILINE,
)

MARC906_RE = re.compile(r"<pgterms:marc906>([^<]+)</pgterms:marc906>", re.IGNORECASE)
MARC260_RE = re.compile(r"<pgterms:marc260>([^<]+)</pgterms:marc260>", re.IGNORECASE)
ORIG_PUB_HEADER_RE = re.compile(
    r"Original\s+publication\s*:\s*(.{1,180}?)(?=Other\s+information|Credits|\*\*\*\s*START|Language\s*:|$)",
    re.IGNORECASE,
)
FOUR_DIGIT_YEAR_RE = re.compile(r"(?<!\d)(1[4-9]\d{2})(?!\d)")

NOISE_LINE_SUBSTRINGS = (
    "gutenberg",
    "distributed proofreaders",
    "ebook",
    "e-book",
    "release date",
    "transcriber",
    "to be published",
    "uniform with this",
    "works by the same author",
    "other books by",
    "catalogue of",
)


def parse_roman_year(token: str) -> int | None:
    vals = {"M": 1000, "D": 500, "C": 100, "L": 50, "X": 10, "V": 5, "I": 1}
    s = token.strip().upper()
    if not s or not all(ch in vals for ch in s):
        return None
    total = 0
    prev = 0
    for ch in reversed(s):
        v = vals[ch]
        if v < prev:
            total -= v
        else:
            total += v
            prev = v
    return total if 1500 <= total <= 1935 else None


def valid_year(year: int, birth: int | None, death: int | None, max_year: int = 1935) -> bool:
    # Public-domain imprint ceiling (avoid modern PG/DP e-book production years)
    if year < 1450 or year > max_year:
        return False
    if birth is not None and year < birth + 12:
        return False
    if death is not None and year > death + 30:
        return False
    return True


def extract_pg_rdf_date(
    pg_mirror: Path | None, source_id: str, source_record_id: str, birth: int | None, death: int | None
) -> tuple[int, str, str, str] | None:
    if pg_mirror is None or source_id != "gutenberg":
        return None
    rdf_path = pg_mirror / source_record_id / f"pg{source_record_id}.rdf"
    if not rdf_path.exists():
        return None
    txt = rdf_path.read_text(encoding="utf-8", errors="replace")
    for src_type, pat in (("pg_rdf_marc906", MARC906_RE), ("pg_rdf_marc260", MARC260_RE)):
        m = pat.search(txt)
        if not m:
            continue
        raw_val = " ".join(m.group(1).split())
        yrs = [int(y) for y in FOUR_DIGIT_YEAR_RE.findall(raw_val) if valid_year(int(y), birth, death, max_year=1940)]
        if yrs:
            return (min(yrs), src_type, "high", raw_val[:100])
    return None


def extract_pg_header_date(
    blob_root: Path, source_id: str, raw_sha: str | None, birth: int | None, death: int | None
) -> tuple[int, str, str, str] | None:
    if source_id != "gutenberg" or not raw_sha:
        return None
    p = blob_root / raw_sha[:2] / f"{raw_sha}.zst"
    if not p.exists():
        return None
    raw = stdlib_zstd.decompress(p.read_bytes())[:25000].decode("utf-8", errors="replace")
    bpos = raw.lower().find("<body")
    chunk = raw[bpos : bpos + 6000] if bpos >= 0 else raw[:6000]
    txt = re.sub(r"<[^>]+>", " ", chunk)
    txt = re.sub(r"\s+", " ", txt)
    m = ORIG_PUB_HEADER_RE.search(txt)
    if not m:
        return None
    val = m.group(1).strip()
    yrs = [int(y) for y in FOUR_DIGIT_YEAR_RE.findall(val) if valid_year(int(y), birth, death, max_year=1940)]
    if yrs:
        return (min(yrs), "pg_header_orig_pub", "high", val[:100])
    return None


def read_frontmatter(blob_root: Path, seg_sha: str | None, txt_sha: str | None) -> str:
    """Always inspect BOTH the opening of `plain_text` / `segs[0]` AND explicit `frontmatter`
    segments, so a later `CONTENTS` or misclassified segment never causes the title page to be skipped."""
    parts: list[str] = []
    if txt_sha:
        p = blob_root / txt_sha[:2] / f"{txt_sha}.zst"
        if p.exists():
            head = stdlib_zstd.decompress(p.read_bytes())[:4500].decode("utf-8", errors="replace").strip()
            if head:
                parts.append(head)
    if seg_sha:
        p = blob_root / seg_sha[:2] / f"{seg_sha}.zst"
        if p.exists():
            segs = json.loads(stdlib_zstd.decompress(p.read_bytes()))
            # Include seg 0 (if plain_text wasn't present) plus explicit early frontmatter segments
            fm = [
                s.get("text", "")
                for i, s in enumerate(segs)
                if s.get("division") == "frontmatter" and s.get("text") and i < 6
            ]
            if not parts and segs and segs[0].get("text"):
                parts.append(segs[0]["text"][:3000])
            fm_joined = "\n\n".join(fm).strip()
            if fm_joined and (not parts or fm_joined[:120] not in parts[0]):
                parts.append(fm_joined[:3500])
    return "\n\n".join(parts)


def extract_from_text(
    text: str, birth: int | None, death: int | None
) -> tuple[int, str, str, str] | None:
    if not text:
        return None
    # Strip any lingering PG header/footer lines or publisher advertisement lines
    clean_lines = [
        ln
        for ln in text.splitlines()
        if not any(bad in ln.lower() for bad in NOISE_LINE_SUBSTRINGS)
    ]
    clean = "\n".join(clean_lines)

    for source_type, conf, pat in PATTERNS:
        hits = []
        for m in pat.finditer(clean):
            yr = int(m.group(1))
            if valid_year(yr, birth, death):
                snippet = " ".join(m.group(0).split())[:100]
                hits.append((yr, source_type, conf, snippet))
        if hits:
            # Prefer earliest valid copyright/first-pub year (e.g., "Copyright 1894, 1898" -> 1894)
            hits.sort(key=lambda x: x[0])
            return hits[0]

    # Fallback: Roman numeral year on a title-page imprint line (e.g., "LONDON\nMDCCCLXXXIV")
    roman_hits = []
    for m in ROMAN_IMPRINT_RE.finditer(clean):
        yr = parse_roman_year(m.group(1))
        if yr is not None and valid_year(yr, birth, death):
            snippet = " ".join(m.group(0).split())[:100]
            roman_hits.append((yr, "frontmatter_imprint", "medium", snippet))
    if roman_hits:
        roman_hits.sort(key=lambda x: x[0])
        return roman_hits[0]

    return None


def main() -> None:
    ap = argparse.ArgumentParser(description="Extract publication dates from PG RDF/header & frontmatter with provenance")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--pg-mirror", type=Path, default=Path("corpora/pg-mirror-v2"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/frontmatter-dates-v3.ndjson"))
    ap.add_argument("--min-confidence", choices=["high", "medium"], default="high")
    ap.add_argument("--limit", type=int, default=0, help="Test on top N undated works (0 = all)")
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    snap = args.snapshot_dir
    pg_mirror = args.pg_mirror if args.pg_mirror.exists() else None
    meta_db = snap / "meta.sqlite"
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)
    rows = con.execute(
        """
        SELECT w.work_id, w.title, m.manifestation_id, m.source_id, m.source_record_id,
               m.segments_blob_sha256, m.plain_text_blob_sha256, m.raw_blob_sha256,
               (SELECT a.birth_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.birth_year IS NOT NULL LIMIT 1),
               (SELECT a.death_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.death_year IS NOT NULL LIMIT 1)
        FROM works w
        JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
        WHERE w.original_pub_year IS NULL
        ORDER BY w.total_downloads DESC
        """
    ).fetchall()
    con.close()

    if args.limit > 0:
        rows = rows[: args.limit]
    print(
        f"Scanning PG RDF/header & frontmatter of {len(rows):,d} undated works "
        f"(min_confidence={args.min_confidence}, pg_mirror={pg_mirror})...",
        flush=True,
    )

    blob_root = snap / "blobs"

    def worker(row: tuple[Any, ...]) -> dict[str, Any] | None:
        wid, title, mid, src_id, srec_id, seg_sha, txt_sha, raw_sha, by, dy = row
        # Priority 1: Explicit PG RDF marc906 / marc260
        hit = extract_pg_rdf_date(pg_mirror, src_id, srec_id, by, dy)
        # Priority 2: Explicit PG HTML #pg-header "Original publication:"
        if not hit:
            hit = extract_pg_header_date(blob_root, src_id, raw_sha, by, dy)
        # Priority 3: Frontmatter / title page text (plain_text head + frontmatter segments)
        if not hit:
            fm = read_frontmatter(blob_root, seg_sha, txt_sha)
            hit = extract_from_text(fm, by, dy)
        if not hit:
            return None
        yr, src_type, conf, snippet = hit
        if args.min_confidence == "high" and conf != "high":
            return None
        return {
            "work_id": wid,
            "manifestation_id": mid,
            "title": title,
            "pub_year": yr,
            "source_type": src_type,
            "confidence": conf,
            "snippet": snippet,
        }

    results: list[dict[str, Any]] = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=10) as pool:
        for res in pool.map(worker, rows):
            if res is not None:
                results.append(res)

    by_type: dict[str, int] = {}
    for r in results:
        by_type[r["source_type"]] = by_type.get(r["source_type"], 0) + 1
    print(f"Extracted {len(results):,d} local dates: {by_type}", flush=True)
    for r in results[:20]:
        print(f"  {r['work_id']:14s} {r['pub_year']} [{r['source_type']}/{r['confidence']}] {r['title'][:40]:40s} :: {r['snippet'][:55]}")

    args.out.parent.mkdir(parents=True, exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as f:
        for r in results:
            f.write(json.dumps(r, ensure_ascii=False) + "\n")

    if args.apply and results:
        for db in [snap / "meta.sqlite", snap / "index.sqlite"]:
            if not db.exists():
                continue
            wcon = sqlite3.connect(str(db))
            updated = 0
            with wcon:
                for r in results:
                    cur = wcon.execute(
                        "UPDATE works SET original_pub_year = ? WHERE work_id = ? AND original_pub_year IS NULL",
                        (r["pub_year"], r["work_id"]),
                    )
                    if cur.rowcount > 0:
                        updated += 1
                        prov = f"{r['source_type']}:{r['confidence']}|{r['manifestation_id']}"
                        wcon.execute(
                            "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                            (r["work_id"], prov),
                        )
            wcon.close()
            print(f"Applied +{updated:,d} local dates to {db}", flush=True)


if __name__ == "__main__":
    main()
