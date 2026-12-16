#!/usr/bin/env python3
"""Mine literary histories, encyclopedias (Encyclopædia Britannica 11th Ed., Histories of
English/French/Irish/Spanish/American Literature, Nield's Guide to Historical Novels)
ALREADY HOSTED INSIDE CORPUS-DB to extract original publication years for undated works.

Strict precision rules:
  1. Exact title match (min 8 chars, >= 2 words, non-generic) immediately followed by `(YYYY)`
     or `, YYYY` within 24 characters.
  2. Creator's surname (min 4 chars) MUST appear within +/- 1,500 characters of the match
     (ensuring we are inside that author's biographical/critical entry).
  3. Extracted year must satisfy [1500, 1935] and [author.birth_year + 12, author.death_year + 30].
  4. Full corpus-internal provenance recorded: `corpus_reference:<ref_work_id>|<ref_title>`.
"""

from __future__ import annotations

import argparse
from compression import zstd as stdlib_zstd
import json
import re
import sqlite3
from pathlib import Path
from typing import Any


GENERIC_TITLES = {
    "complete works",
    "poetical works",
    "collected works",
    "collected poems",
    "selected poems",
    "short stories",
    "essays and letters",
    "miscellaneous works",
    "dramatic works",
    "letters and journals",
}


def surname_of(name: str) -> str:
    if "," in name:
        s = name.split(",", 1)[0].strip()
    else:
        parts = name.strip().split()
        s = parts[-1] if parts else ""
    s = re.sub(r"[^A-Za-zÀ-ÿ'-]", "", s)
    return s


def clean_search_title(title: str) -> str:
    # Strip subtitles after colon/semicolon if main title is specific enough
    head = re.split(r"[:;]", title, maxsplit=1)[0].strip()
    head = re.sub(r"\s*\([^)]*\)\s*$", "", head).strip()
    return head


def valid_year(year: int, birth: int | None, death: int | None) -> bool:
    if year < 1500 or year > 1935:
        return False
    if birth is not None and year < birth + 12:
        return False
    if death is not None and year > death + 30:
        return False
    return True


def main() -> None:
    ap = argparse.ArgumentParser(description="Mine corpus-internal encyclopedias & literary histories for publication dates")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/corpus-bibliography-dates-v3.ndjson"))
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    snap = args.snapshot_dir
    meta_db = snap / "meta.sqlite"
    blob_root = snap / "blobs"
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)

    # 1. Select reference works inside Corpus-DB
    refs = con.execute(
        """
        SELECT w.work_id, w.title, m.plain_text_blob_sha256, m.word_count
        FROM works w
        JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
        WHERE w.primary_language = 'en'
          AND m.plain_text_blob_sha256 IS NOT NULL
          AND m.word_count >= 15000
          AND (
              LOWER(w.title) LIKE '%encyclopaedia britannica%'
              OR LOWER(w.title) LIKE '%encyclopædia britannica%'
              OR LOWER(w.title) LIKE '%history of%literature%'
              OR LOWER(w.title) LIKE '%literary history%'
              OR LOWER(w.title) LIKE '%cyclopaedia of%literature%'
              OR LOWER(w.title) LIKE '%cyclopædia of%literature%'
              OR LOWER(w.title) LIKE '%guide to the best historical novels%'
              OR LOWER(w.title) LIKE '%dictionary of national biography%'
              OR LOWER(w.title) LIKE '%biographical dictionary%'
          )
        ORDER BY m.word_count DESC
        """
    ).fetchall()
    print(f"Found {len(refs):,d} corpus-internal reference works ({sum(r[3] for r in refs)/1e6:.1f}M words)", flush=True)

    # 2. Load undated works with specific titles & known author surname
    undated = con.execute(
        """
        SELECT w.work_id, w.title, a.name, a.birth_year, a.death_year
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        WHERE w.original_pub_year IS NULL
          AND w.primary_language = 'en'
        """
    ).fetchall()
    con.close()

    # Index by lowercased search title (min 10 chars, >= 2 words)
    by_title: dict[str, list[dict[str, Any]]] = {}
    for wid, title, aname, by, dy in undated:
        st = clean_search_title(title)
        sl = st.lower()
        if len(sl) < 10 or len(sl.split()) < 2 or sl in GENERIC_TITLES:
            continue
        sn = surname_of(aname)
        if len(sn) < 4:
            continue
        by_title.setdefault(sl, []).append(
            {
                "work_id": wid,
                "title": title,
                "author": aname,
                "surname_lower": sn.lower(),
                "birth": by,
                "death": dy,
            }
        )
    print(f"Indexed {len(by_title):,d} distinct undated work titles for corpus-internal mining", flush=True)

    # Pattern matching capitalized Title Phrases followed by `(YYYY)` or `, YYYY`
    # e.g. `The Woman in White (1860)` or `''The New Magdalen'' (1873)`
    cand_pat = re.compile(
        r"(?:[\"'‘“_]|^|\s)([A-Z][A-Za-z0-9'’,-]+(?:\s+[A-Za-z0-9'’,-]+){1,6})[\"'’”_]?\s*(?:\((1[5-9]\d{2})\)|,\s*(1[5-9]\d{2})\b)"
    )

    matches: dict[str, dict[str, Any]] = {}
    for idx, (ref_wid, ref_title, txt_sha, wc) in enumerate(refs, 1):
        p = blob_root / txt_sha[:2] / f"{txt_sha}.zst"
        if not p.exists():
            continue
        text = stdlib_zstd.decompress(p.read_bytes()).decode("utf-8", errors="replace")
        text_lower = text.lower()
        for m in cand_pat.finditer(text):
            phrase = m.group(1).strip(" ,.-'\"")
            pl = phrase.lower()
            cands = by_title.get(pl)
            if not cands:
                continue
            yr = int(m.group(2) or m.group(3))
            start = max(0, m.start() - 1500)
            end = min(len(text_lower), m.end() + 1500)
            ctx = text_lower[start:end]
            for c in cands:
                if not valid_year(yr, c["birth"], c["death"]):
                    continue
                if re.search(rf"\b{re.escape(c['surname_lower'])}\b", ctx):
                    wid = c["work_id"]
                    if wid not in matches or yr < matches[wid]["pub_year"]:
                        snip = " ".join(text[max(0, m.start() - 35) : min(len(text), m.end() + 35)].split())
                        matches[wid] = {
                            "work_id": wid,
                            "title": c["title"],
                            "author": c["author"],
                            "pub_year": yr,
                            "ref_work_id": ref_wid,
                            "ref_title": ref_title[:80],
                            "snippet": snip[:120],
                        }
        if idx % 25 == 0 or idx == len(refs):
            print(f"  scanned {idx}/{len(refs)} reference works | {len(matches):,d} matched works", flush=True)

    out_list = sorted(matches.values(), key=lambda r: r["work_id"])
    print(f"\nMined {len(out_list):,d} corpus-internal publication dates!", flush=True)
    for r in out_list[:20]:
        print(f"  {r['work_id']:14s} {r['pub_year']}  {r['title'][:36]:36s} ({r['author'][:20]:20s}) <- {r['ref_work_id']} :: {r['snippet'][:50]}")

    args.out.parent.mkdir(parents=True, exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as f:
        for r in out_list:
            f.write(json.dumps(r, ensure_ascii=False) + "\n")

    if args.apply and out_list:
        for db in [snap / "meta.sqlite", snap / "index.sqlite"]:
            if not db.exists():
                continue
            wcon = sqlite3.connect(str(db))
            updated = 0
            with wcon:
                for r in out_list:
                    cur = wcon.execute(
                        "UPDATE works SET original_pub_year = ? WHERE work_id = ? AND original_pub_year IS NULL",
                        (r["pub_year"], r["work_id"]),
                    )
                    if cur.rowcount > 0:
                        updated += 1
                        prov = f"corpus_reference:{r['ref_work_id']}|{r['ref_title']}"
                        wcon.execute(
                            "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                            (r["work_id"], prov),
                        )
            wcon.close()
            print(f"Applied +{updated:,d} corpus-reference dates to {db}", flush=True)


if __name__ == "__main__":
    main()
