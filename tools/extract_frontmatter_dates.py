#!/usr/bin/env python3
"""Extract high-confidence publication dates from frontmatter (title pages, copyright notices,
'First published...' statements, and imprint lines) of undated Corpus-DB works.

Every extracted date records:
  - confidence (`high` for explicit First Published / Copyright / Act of Congress;
                `medium` for standalone title-page publisher imprint year)
  - exact source provenance (`frontmatter_first_pub`, `frontmatter_copyright`,
    `frontmatter_imprint`) + matched snippet in `corpora/enrichment/frontmatter-dates-v3.ndjson`.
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

# Strict ordered patterns from highest confidence to medium confidence
PATTERNS: list[tuple[str, str, re.Pattern[str]]] = [
    (
        "frontmatter_first_pub",
        "high",
        re.compile(
            r"(?:^|\n)\s*(?:first\s+published|first\s+edition|originally\s+published|first\s+printed|first\s+issued)"
            r"[^\n]{0,28}?\b(1[5-9]\d{2})\b",
            re.IGNORECASE,
        ),
    ),
    (
        "frontmatter_copyright",
        "high",
        re.compile(
            r"(?:copyright(?:ed)?,?\s*(?:in\s+the\s+year\s+)?(?:©\s*)?(?:by\s+[^\n,]{1,40},?\s*)?"
            r"|entered,?\s+according\s+to\s+act\s+of\s+congress,?\s+in\s+the\s+year\s+)"
            r"(1[7-9]\d{2})\b",
            re.IGNORECASE,
        ),
    ),
    (
        "frontmatter_published",
        "high",
        re.compile(
            r"\bpublished,?\s+(?:(?:january|february|march|april|may|june|july|august|september|october|november|december|jan\.|feb\.|mar\.|apr\.|aug\.|sept\.|oct\.|nov\.|dec\.)\s*,?\s*)?"
            r"(1[6-9]\d{2})\b",
            re.IGNORECASE,
        ),
    ),
    (
        "frontmatter_imprint",
        "medium",
        re.compile(
            r"(?:london|new\s+york|boston|philadelphia|edinburgh|chicago|paris|leipzig|berlin|oxford|cambridge|toronto|dublin)"
            r"[\s:,;&./-]{1,40}(?:[^\n]{0,55}\n)?\s*(1[6-9]\d{2})\s*$",
            re.IGNORECASE | re.MULTILINE,
        ),
    ),
]


def valid_year(year: int, birth: int | None, death: int | None) -> bool:
    # Public-domain imprint ceiling (avoid modern PG/DP e-book production years)
    if year < 1500 or year > 1935:
        return False
    if birth is not None and year < birth + 12:
        return False
    if death is not None and year > death + 30:
        return False
    return True


def read_frontmatter(blob_root: Path, seg_sha: str | None, txt_sha: str | None) -> str:
    if seg_sha:
        p = blob_root / seg_sha[:2] / f"{seg_sha}.zst"
        if p.exists():
            segs = json.loads(stdlib_zstd.decompress(p.read_bytes()))
            fm = [
                s.get("text", "")
                for s in segs
                if s.get("division") == "frontmatter" and s.get("text")
            ]
            joined = "\n\n".join(fm).strip()
            if joined:
                return joined[:4000]
            if segs:
                return (segs[0].get("text") or "")[:2500]
    if txt_sha:
        p = blob_root / txt_sha[:2] / f"{txt_sha}.zst"
        if p.exists():
            return stdlib_zstd.decompress(p.read_bytes())[:3000].decode("utf-8", errors="replace")
    return ""


def extract_from_text(
    text: str, birth: int | None, death: int | None
) -> tuple[int, str, str, str] | None:
    if not text:
        return None
    # Strip any lingering PG header/footer lines mentioning Gutenberg / Proofreading
    clean_lines = [
        ln
        for ln in text.splitlines()
        if not any(
            bad in ln.lower()
            for bad in ("gutenberg", "distributed proofreaders", "ebook", "e-book", "release date", "transcriber")
        )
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
    return None


def main() -> None:
    ap = argparse.ArgumentParser(description="Extract publication dates from frontmatter with provenance")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/frontmatter-dates-v3.ndjson"))
    ap.add_argument("--min-confidence", choices=["high", "medium"], default="high")
    ap.add_argument("--limit", type=int, default=0, help="Test on top N undated works (0 = all)")
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    snap = args.snapshot_dir
    meta_db = snap / "meta.sqlite"
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)
    rows = con.execute(
        """
        SELECT w.work_id, w.title, m.manifestation_id, m.segments_blob_sha256, m.plain_text_blob_sha256,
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
    print(f"Scanning frontmatter of {len(rows):,d} undated works (min_confidence={args.min_confidence})...", flush=True)

    blob_root = snap / "blobs"

    def worker(row: tuple[Any, ...]) -> dict[str, Any] | None:
        wid, title, mid, seg_sha, txt_sha, by, dy = row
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
    with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
        for res in pool.map(worker, rows):
            if res is not None:
                results.append(res)

    by_type: dict[str, int] = {}
    for r in results:
        by_type[r["source_type"]] = by_type.get(r["source_type"], 0) + 1
    print(f"Extracted {len(results):,d} frontmatter dates: {by_type}", flush=True)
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
            print(f"Applied +{updated:,d} frontmatter dates to {db}", flush=True)


if __name__ == "__main__":
    main()
