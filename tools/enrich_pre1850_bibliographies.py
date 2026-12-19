#!/usr/bin/env python3
"""Enrich Corpus-DB works with scholarly pre-1850 & 19th-century novel bibliographies and
fix verified pre-birth / Wikidata-typo publication dates:

  Pass 1 — Pre-birth & Wikidata-typo date hygiene:
    - Fixes known Wikidata typos (`wd:Q1475956` Melmoth the Wanderer: 67 -> 1820, OL2458892W;
      `wd:Q7747642` The Little Lame Prince: 1800 -> 1875; `wd:Q6505686` Lays of Ancient Rome: 1800 -> 1842).
    - Audits and clears unverified title-only Open Library pre-birth collisions (`w:pg:*` works
      with `pub_year_source IS NULL` and `original_pub_year < creator.birth_year + 8` when the
      single creator is not a translator/editor of an ancient/medieval classic).

  Pass 2 — Early Novels Database (END, UPenn/Swarthmore, 1660–1850):
    Matches `(author_surname, normalized_title / main_title)` against `end_full.tsv` (2,002 novels),
    recording `early_novels_db|https://github.com/earlynovels/end-dataset#id=...` provenance
    (upgrading edition-level frontmatter/MARC guesses & adding `+frontmatter_verified` when matching).

  Pass 3 — At the Circulating Library (ATCL v14.0, 1837–1901):
    Joins `titles.csv` + `authors.csv` and matches `(author_surname, normalized_title / main_title)`,
    recording `atcl_v14|https://www.victorianresearch.org/atcl/show_title.php?tid=...` provenance
    and filling missing author birth/death/gender metadata where unambiguous.
"""

from __future__ import annotations

import argparse
import csv
import json
import re
import sqlite3
import unicodedata
from collections import defaultdict
from pathlib import Path
from typing import Any

# Audited direct fixes for Wikidata typos / century-precision stubs caught in pre-birth audit
AUDITED_FIXES: list[tuple[str, int, str | None, str]] = [
    (
        "wd:Q1475956",
        1820,
        "/works/OL2458892W",
        "wikipedia_infobox:published|https://en.wikipedia.org/wiki/Melmoth_the_Wanderer",
    ),
    (
        "wd:Q7747642",
        1875,
        None,
        "wikipedia_infobox:published|https://en.wikipedia.org/wiki/The_Little_Lame_Prince_and_his_Travelling_Cloak",
    ),
    (
        "wd:Q6505686",
        1842,
        None,
        "wikipedia_infobox:published|https://en.wikipedia.org/wiki/Lays_of_Ancient_Rome",
    ),
    (
        "w:pg:3293",
        1829,
        None,
        "wikisource_manifest|https://en.wikisource.org/wiki/Chronicle_of_the_Conquest_of_Granada",
    ),
]


def norm_ascii(s: str) -> str:
    s = unicodedata.normalize("NFKD", s)
    return "".join(ch for ch in s if not unicodedata.combining(ch)).lower()


def norm_title(s: str) -> str:
    s = norm_ascii(s)
    # Strip trailing "/ by ..." catalog responsibility clauses (common in END MARC titles)
    s = re.sub(r"\s*/\s*by\b.*$", "", s)
    s = re.sub(r"\s*\([^)]*\)\s*$", "", s)
    s = re.sub(r"\s*[—–,-]\s*(?:vol\.?|volume|part|book|tome)\s*[0-9ivxlcdm]+.*$", "", s)
    s = re.sub(r"['’`\"“”]", "", s)
    s = re.sub(r"[^a-z0-9]+", " ", s).strip()
    s = re.sub(r"^(?:the|a|an)\s+", "", s)
    return s


def norm_title_main(s: str) -> str:
    s = re.sub(r"\s*/\s*by\b.*$", "", s, flags=re.I)
    head = re.split(r"[:;—–]|,\s+or\b|\bor,\s+", s, maxsplit=1, flags=re.I)[0]
    return norm_title(head)


def extract_surname(name: str | None) -> str:
    if not name:
        return ""
    s = re.sub(r"\([^)]*\)|\[[^\]]*\]", "", name)
    s = norm_ascii(s).strip()
    head = s.split(",", 1)[0].strip() if "," in s else s
    words = [
        w
        for w in re.findall(r"[a-z]+", head)
        if w not in {"sir", "mr", "mrs", "miss", "dr", "rev", "lord", "lady", "baron", "count", "st", "jr", "sr"}
    ]
    sn = words[-1] if words else ""
    return "" if sn in {"anonymous", "various", "unknown", "none", "anon"} else sn


def valid_year_for_author(year: int, birth: int | None, death: int | None) -> bool:
    if year < 1550 or year > 1935:
        return False
    if birth is not None and year < birth + 12:
        return False
    if death is not None and year > death + 35:
        return False
    return True


def load_end_tsv(path: Path) -> dict[str, list[dict[str, Any]]]:
    """Index Early Novels Database records by normalized creator surname."""
    by_sn: dict[str, list[dict[str, Any]]] = defaultdict(list)
    with open(path, encoding="utf-8", errors="replace", newline="") as f:
        reader = csv.DictReader(f, delimiter="\t")
        for row in reader:
            aname = (row.get("author name") or "").strip()
            sn = extract_surname(aname)
            if len(sn) < 3:
                continue
            pdate = (row.get("pub date") or row.get("pub date transcribed") or "").strip()
            m = re.search(r"\b(1[6-8]\d{2})\b", pdate)
            if not m:
                continue
            yr = int(m.group(1))
            if yr > 1860:
                continue
            tcat = (row.get("title catalog") or row.get("title full") or "").strip()
            nt = norm_title(tcat)
            nm = norm_title_main(tcat)
            if len(nt) < 4:
                continue
            gender_raw = (row.get("author gender") or "").strip().lower()
            gender = "female" if gender_raw == "female" else ("male" if gender_raw == "male" else None)
            by_sn[sn].append(
                {
                    "id": (row.get("id") or "").strip(),
                    "title": tcat,
                    "nt": nt,
                    "nm": nm,
                    "year": yr,
                    "gender": gender,
                }
            )
    return by_sn


def load_atcl_csv(atcl_dir: Path) -> dict[str, list[dict[str, Any]]]:
    """Index At the Circulating Library (v14.0) titles by normalized author surname."""
    authors: dict[str, dict[str, Any]] = {}
    with open(atcl_dir / "authors.csv", encoding="utf-8", errors="replace", newline="") as f:
        for row in csv.DictReader(f):
            aid = (row.get("author_id") or "").strip()
            last = (row.get("last_name") or "").strip()
            sn = extract_surname(last)
            if len(sn) < 3:
                continue
            by = int(row["birth_year"]) if (row.get("birth_year") or "").isdigit() else None
            dy = int(row["death_year"]) if (row.get("death_year") or "").isdigit() else None
            g_raw = (row.get("gender") or "").strip().upper()
            gender = "female" if g_raw == "F" else ("male" if g_raw == "M" else None)
            authors[aid] = {"sn": sn, "birth": by, "death": dy, "gender": gender}

    by_sn: dict[str, list[dict[str, Any]]] = defaultdict(list)
    with open(atcl_dir / "titles.csv", encoding="utf-8", errors="replace", newline="") as f:
        for row in csv.DictReader(f):
            aid = (row.get("author_id") or "").strip()
            auth = authors.get(aid)
            if not auth:
                continue
            yr_raw = (row.get("publication_year") or "").strip()
            if not yr_raw.isdigit():
                continue
            yr = int(yr_raw)
            if yr < 1800 or yr > 1920:
                continue
            title = (row.get("title") or "").strip()
            nt = norm_title(title)
            nm = norm_title_main(title)
            if len(nt) < 4:
                continue
            by_sn[auth["sn"]].append(
                {
                    "tid": (row.get("title_id") or "").strip(),
                    "title": title,
                    "nt": nt,
                    "nm": nm,
                    "year": yr,
                    "birth": auth["birth"],
                    "death": auth["death"],
                    "gender": auth["gender"],
                }
            )
    return by_sn


def main() -> None:
    ap = argparse.ArgumentParser(description="Enrich Corpus-DB from END & ATCL bibliographies + fix pre-birth date bugs")
    ap.add_argument("--db", type=Path, required=True, help="Target SQLite database (e.g. meta.sqlite)")
    ap.add_argument("--end-tsv", type=Path, default=Path("corpora/enrichment/pre1850/end_full.tsv"))
    ap.add_argument("--atcl-dir", type=Path, default=Path("corpora/enrichment/pre1850/atcl/20260802_snapshot_version_14.0"))
    ap.add_argument("--frontmatter-ndjson", type=Path, default=Path("corpora/enrichment/frontmatter-dates-v4.ndjson"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/pre1850/end-atcl-enrichment.ndjson"))
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    fm_years: dict[str, int] = {}
    if args.frontmatter_ndjson.exists():
        for ln in args.frontmatter_ndjson.read_text(encoding="utf-8", errors="replace").splitlines():
            try:
                r = json.loads(ln)
                if r.get("work_id") and r.get("pub_year") is not None:
                    fm_years[r["work_id"]] = int(r["pub_year"])
            except Exception:
                pass

    end_idx = load_end_tsv(args.end_tsv)
    atcl_idx = load_atcl_csv(args.atcl_dir)
    print(
        f"Loaded END ({sum(len(v) for v in end_idx.values()):,d} records across {len(end_idx):,d} surnames) "
        f"and ATCL v14 ({sum(len(v) for v in atcl_idx.values()):,d} titles across {len(atcl_idx):,d} surnames)",
        flush=True,
    )

    con = sqlite3.connect(str(args.db))

    # Build lookup of works whose current pub_year came only from edition-level frontmatter/MARC fallback
    edition_only_wids = {
        r[0]
        for r in con.execute(
            """
            SELECT work_id FROM work_subjects
            WHERE scheme = 'pub_year_source'
              AND (value LIKE 'frontmatter_%' OR value LIKE 'pg_rdf_marc%' OR value LIKE 'pg_header_%')
            """
        ).fetchall()
    }

    # Audit unverified pre-birth dates on w:pg:* works (title-only Open Library collisions)
    bad_prebirth = con.execute(
        """
        SELECT w.work_id, w.title, w.original_pub_year, a.name, a.birth_year, a.death_year
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        WHERE w.work_id LIKE 'w:pg:%'
          AND w.original_pub_year IS NOT NULL
          AND a.birth_year IS NOT NULL AND a.birth_year >= 1500
          AND w.original_pub_year < a.birth_year + 8
          AND NOT EXISTS (
              SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'pub_year_source'
          )
          AND (SELECT COUNT(*) FROM work_agents wa2 WHERE wa2.work_id = w.work_id AND wa2.role = 'creator') = 1
        """
    ).fetchall()
    print(f"Pass 1: Found {len(bad_prebirth):,d} unverified single-creator w:pg:* pre-birth OL collisions to clear", flush=True)

    # Load all EN works that are undated OR have edition-only dates OR are in bad_prebirth
    bad_prebirth_ids = {r[0] for r in bad_prebirth}
    rows = con.execute(
        """
        SELECT w.work_id, w.title, w.original_pub_year, a.agent_id, a.name, a.birth_year, a.death_year, a.gender
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        WHERE LOWER(COALESCE(w.primary_language, 'en')) = 'en'
        """
    ).fetchall()

    matches: dict[str, dict[str, Any]] = {}
    genre_novel_wids: set[str] = set()
    agent_updates: dict[str, dict[str, Any]] = {}

    for wid, title, cur_yr, aid, aname, by, dy, agender in rows:
        eligible = (cur_yr is None) or (wid in edition_only_wids) or (wid in bad_prebirth_ids)
        sn = extract_surname(aname)
        if len(sn) < 3:
            continue
        nt = norm_title(title)
        nm = norm_title_main(title)
        if len(nt) < 4:
            continue

        # Try Early Novels Database (1660–1850) first
        best_hit: dict[str, Any] | None = None
        for rec in end_idx.get(sn, ()):
            if not valid_year_for_author(rec["year"], by, dy):
                continue
            exact = rec["nt"] == nt
            main_ok = len(nm) >= 5 and (rec["nm"] == nm or rec["nt"] == nm or rec["nm"] == nt)
            if exact or main_ok:
                if best_hit is None or (exact and not best_hit["exact"]) or rec["year"] < best_hit["pub_year"]:
                    best_hit = {
                        "work_id": wid,
                        "title": title,
                        "author": aname,
                        "old_year": cur_yr,
                        "pub_year": rec["year"],
                        "source_type": "early_novels_db",
                        "source_url": f"https://github.com/earlynovels/end-dataset#id={rec['id']}",
                        "matched_title": rec["title"],
                        "exact": exact,
                    }
                    if agender is None and rec["gender"]:
                        agent_updates.setdefault(aid, {})["gender"] = rec["gender"]

        # Try At the Circulating Library (1837–1901) if not matched in END
        if best_hit is None:
            for rec in atcl_idx.get(sn, ()):
                if not valid_year_for_author(rec["year"], by, dy):
                    continue
                # Also verify author lifespan compatibility if ATCL has birth/death
                if by is not None and rec["birth"] is not None and abs(by - rec["birth"]) > 3:
                    continue
                exact = rec["nt"] == nt
                main_ok = len(nm) >= 5 and (rec["nm"] == nm or rec["nt"] == nm or rec["nm"] == nt)
                if exact or main_ok:
                    if best_hit is None or (exact and not best_hit["exact"]) or rec["year"] < best_hit["pub_year"]:
                        best_hit = {
                            "work_id": wid,
                            "title": title,
                            "author": aname,
                            "old_year": cur_yr,
                            "pub_year": rec["year"],
                            "source_type": "atcl_v14",
                            "source_url": f"https://www.victorianresearch.org/atcl/show_title.php?tid={rec['tid']}",
                            "matched_title": rec["title"],
                            "exact": exact,
                        }
                        if agender is None and rec["gender"]:
                            agent_updates.setdefault(aid, {})["gender"] = rec["gender"]
                        if by is None and rec["birth"]:
                            agent_updates.setdefault(aid, {})["birth_year"] = rec["birth"]
                        if dy is None and rec["death"]:
                            agent_updates.setdefault(aid, {})["death_year"] = rec["death"]

        if best_hit is not None:
            genre_novel_wids.add(wid)
            if eligible and (wid not in matches or (best_hit["exact"] and not matches[wid]["exact"])):
                matches[wid] = best_hit

    end_cnt = sum(1 for m in matches.values() if m["source_type"] == "early_novels_db")
    atcl_cnt = sum(1 for m in matches.values() if m["source_type"] == "atcl_v14")
    new_cnt = sum(1 for m in matches.values() if m["old_year"] is None or m["work_id"] in bad_prebirth_ids)
    upg_cnt = len(matches) - new_cnt
    print(
        f"Matched {len(matches):,d} works (END={end_cnt:,d}, ATCL v14={atcl_cnt:,d} | "
        f"new={new_cnt:,d}, upgraded_edition={upg_cnt:,d}; agent metadata fills={len(agent_updates):,d})",
        flush=True,
    )
    for m in list(matches.values())[:15]:
        print(f"  {m['work_id']:14s} {str(m['old_year']):5s} -> {m['pub_year']} [{m['source_type']}] {m['title'][:38]:38s} ({m['author'][:20]})")

    args.out.parent.mkdir(parents=True, exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as f:
        for m in matches.values():
            f.write(json.dumps(m, ensure_ascii=False) + "\n")

    if args.apply:
        audited_upd = cleared_prebirth = added = upgraded = fm_ver = ag_upd = 0
        with con:
            # 1. Apply audited fixes (e.g. Melmoth 67 -> 1820)
            for wid, yr, ol_key, prov in AUDITED_FIXES:
                cur = con.execute("UPDATE works SET original_pub_year = ? WHERE work_id = ?", (yr, wid))
                if cur.rowcount > 0:
                    audited_upd += 1
                    if ol_key:
                        con.execute("UPDATE works SET openlibrary_key = ? WHERE work_id = ?", (ol_key, wid))
                    con.execute("DELETE FROM work_subjects WHERE work_id = ? AND scheme = 'pub_year_source'", (wid,))
                    con.execute(
                        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                        (wid, prov),
                    )

            # 2. Clear unverified single-creator w:pg:* pre-birth OL collisions
            for wid in bad_prebirth_ids:
                cur = con.execute("UPDATE works SET original_pub_year = NULL WHERE work_id = ?", (wid,))
                cleared_prebirth += cur.rowcount

            # 3. Apply END + ATCL matches
            for wid, m in matches.items():
                new_yr = m["pub_year"]
                src_type = m["source_type"]
                fm_yr = fm_years.get(wid)
                if fm_yr is not None and abs(fm_yr - new_yr) <= 1:
                    src_type += "+frontmatter_verified"
                    fm_ver += 1
                prov = f"{src_type}|{m['source_url']}"
                was_null = m["old_year"] is None or wid in bad_prebirth_ids
                con.execute("UPDATE works SET original_pub_year = ? WHERE work_id = ?", (new_yr, wid))
                con.execute("DELETE FROM work_subjects WHERE work_id = ? AND scheme = 'pub_year_source'", (wid,))
                con.execute(
                    "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                    (wid, prov),
                )
                # Ensure matched END/ATCL novels carry genre='novel' so they appear in novel subcorpora!
                con.execute(
                    "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'genre', 'novel')",
                    (wid,),
                )
                if was_null:
                    added += 1
                else:
                    upgraded += 1

            # 4. Tag genre='novel' on END/ATCL matched works (including already-dated ECCO/Evans/PG)
            #    and on curated novel-only corpora (chawton-house); Wikisource multi-genre works carry
            #    their exact genre (novel/novella/drama/poetry/short-story-collection) from their TEI manifest.
            curated_novel_wids = {
                r[0]
                for r in con.execute(
                    "SELECT DISTINCT work_id FROM manifestations WHERE source_id = 'chawton-house'"
                ).fetchall()
            }
            genre_added = 0
            for wid in genre_novel_wids | curated_novel_wids:
                cur = con.execute(
                    "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'genre', 'novel')",
                    (wid,),
                )
                genre_added += cur.rowcount

            # 5. Fill missing agent metadata from END/ATCL
            for aid, fields in agent_updates.items():
                if "gender" in fields:
                    con.execute("UPDATE agents SET gender = ? WHERE agent_id = ? AND gender IS NULL", (fields["gender"], aid))
                if "birth_year" in fields:
                    con.execute("UPDATE agents SET birth_year = ? WHERE agent_id = ? AND birth_year IS NULL", (fields["birth_year"], aid))
                if "death_year" in fields:
                    con.execute("UPDATE agents SET death_year = ? WHERE agent_id = ? AND death_year IS NULL", (fields["death_year"], aid))
                ag_upd += 1

        print(
            f"Applied to {args.db}: audited_fixes={audited_upd}, cleared_prebirth={cleared_prebirth}, "
            f"+{added:,d} new dates, ~{upgraded:,d} edition dates upgraded ({fm_ver:,d} frontmatter-verified), "
            f"+{genre_added:,d} genre='novel' tags, agent_fills={ag_upd}",
            flush=True,
        )
    con.close()


if __name__ == "__main__":
    main()
