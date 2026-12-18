#!/usr/bin/env python3
"""Author-verified Open Library Search API enricher for undated Corpus-DB works.

Fixes two limitations of title-only `ol_dump_works_latest.txt.gz` matching:
  1. Verifies strict author-surname agreement against Open Library's `author_name` list
     (replacing unverified title-only stubs like `/works/OL24615199W` with the true
     author-verified work like `/works/OL101019W` for Donn Byrne's *Changeling*).
  2. Uses Open Library's edition-aggregated `first_publish_year` (which is computed across
     all `/type/edition` records even when the `/type/work` JSON lacks `first_publish_date`),
     validated against creator birth/death years and cross-verified against frontmatter dates.
  3. Captures `id_wikidata` when present on author-verified Open Library works.
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import sys
import time
import unicodedata
import urllib.parse
import urllib.request
from pathlib import Path
from typing import Any

UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) openlibrary-verified-enricher"
OL_SEARCH = "https://openlibrary.org/search.json"


def norm_ascii(s: str) -> str:
    s = unicodedata.normalize("NFKD", s)
    return "".join(ch for ch in s if not unicodedata.combining(ch)).lower()


def norm_title(s: str) -> str:
    s = norm_ascii(s)
    s = re.sub(r"\s*\([^)]*\)\s*$", "", s)
    s = re.sub(r"['’`\"“”]", "", s)
    s = re.sub(r"[^a-z0-9]+", " ", s).strip()
    s = re.sub(r"^(?:the|a|an|le|la|les|l|der|die|das|el|il)\s+", "", s)
    return s


def surname_of(name: str | None) -> str:
    if not name:
        return ""
    s = norm_ascii(name)
    s = re.sub(r"\([^)]*\)", "", s)
    head = s.split(",", 1)[0].strip() if "," in s else (s.split()[-1] if s.split() else "")
    head = re.sub(r"\b(?:sir|lord|lady|dr|mrs|mr|miss|rev|st|jr|sr|baron|count)\b\.?", "", head).strip()
    words = re.findall(r"[a-z]+", head)
    sn = words[-1] if words else ""
    return "" if sn in ("anonymous", "various", "unknown", "none", "ltd") else sn


def clean_query_title(title: str, surname: str) -> str:
    t = title.strip()
    t = re.sub(r"\s*[\[(][^\]\)]*(?:vol|volume|part|edition|of\s+\d+|complete|illustrated)[^\]\)]*[\])]", "", t, flags=re.I)
    t = re.sub(r"\s*[—–,-]\s*(?:vol\.?|volume|part|book|tome)\s*[0-9ivxlcdm]+.*$", "", t, flags=re.I)
    t = re.sub(r",?\s+and\s+other\s+(?:stories|tales|essays|poems|sketches|writings|pieces).*$", "", t, flags=re.I)
    if surname and len(surname) >= 4:
        t = re.sub(rf"\s+(?:by|of)\s+(?:the\s+)?(?:[A-Za-zÀ-ÿ.]+\s+){{0,3}}{re.escape(surname)}\b.*$", "", t, flags=re.I)
    head = re.split(r"[:;]", t, maxsplit=1)[0].strip()
    if len(head) >= 5:
        t = head
    return re.sub(r"\s+", " ", t).strip(" ,.-—–")


def valid_year(year: int | None, birth: int | None, death: int | None) -> bool:
    if year is None or year < 1450 or year > 1940:
        return False
    if birth is not None and year < birth + 12:
        return False
    if death is not None and year > death + 30:
        return False
    return True


def http_get_json(url: str, retries: int = 3) -> dict[str, Any]:
    for attempt in range(retries):
        req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept": "application/json"})
        try:
            with urllib.request.urlopen(req, timeout=25) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except Exception as e:
            if attempt == retries - 1:
                raise
            time.sleep(1.5 * (attempt + 1))
    return {}


def query_ol_work(title: str, author_name: str, birth: int | None, death: int | None) -> dict[str, Any] | None:
    sn = surname_of(author_name)
    if len(sn) < 3:
        return None
    q_title = clean_query_title(title, sn)
    if len(q_title) < 4:
        return None

    params = {
        "title": q_title,
        "author": sn,
        "fields": "key,title,author_name,first_publish_year,id_wikidata,edition_count",
        "limit": "6",
    }
    url = OL_SEARCH + "?" + urllib.parse.urlencode(params)
    try:
        data = http_get_json(url)
    except Exception:
        return None

    target_norms = {norm_title(title), norm_title(q_title)}
    target_norms.discard("")

    candidates: list[tuple[tuple[int, int, int], dict[str, Any]]] = []
    for doc in data.get("docs", []):
        ol_key = doc.get("key")
        ol_title = doc.get("title") or ""
        ol_authors = doc.get("author_name") or []
        fpy = doc.get("first_publish_year")
        if not ol_key or not ol_key.startswith("/works/"):
            continue
        # Strict author surname check
        if not any(re.search(rf"\b{re.escape(sn)}\b", norm_ascii(a)) for a in ol_authors):
            continue
        # Strict title check
        ol_norm = norm_title(ol_title)
        ol_head = norm_title(re.split(r"[:;]", ol_title, maxsplit=1)[0])
        exact = ol_norm in target_norms or ol_head in target_norms
        if not exact:
            # Allow clean prefix/containment only if >= 8 chars
            if not any(
                (len(tn) >= 8 and (tn == ol_norm or ol_norm.startswith(tn + " ") or tn.startswith(ol_norm + " ")))
                for tn in target_norms
            ):
                continue

        yr = int(fpy) if isinstance(fpy, int) and valid_year(int(fpy), birth, death) else None
        if yr is None:
            continue

        wd_ids = [q for q in (doc.get("id_wikidata") or []) if isinstance(q, str) and re.fullmatch(r"Q\d+", q)]
        score = (
            1 if exact else 0,
            1 if wd_ids else 0,
            int(doc.get("edition_count") or 0),
        )
        candidates.append(
            (
                score,
                {
                    "ol_key": ol_key,
                    "ol_title": ol_title,
                    "ol_authors": ol_authors[:3],
                    "pub_year": yr,
                    "wikidata_qid": wd_ids[0] if wd_ids else None,
                },
            )
        )

    if not candidates:
        return None
    candidates.sort(key=lambda x: x[0], reverse=True)
    return candidates[0][1]


def main() -> None:
    ap = argparse.ArgumentParser(description="Author-verified Open Library Search API enricher")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/openlibrary-verified-v4.ndjson"))
    ap.add_argument("--frontmatter-ndjson", type=Path, default=Path("corpora/enrichment/frontmatter-dates-v4.ndjson"))
    ap.add_argument("--british-novels", action="store_true", help="Target undated British Novels subcorpus")
    ap.add_argument("--limit", type=int, default=800, help="Max undated works to query")
    ap.add_argument("--work-ids", nargs="*", default=[], help="Explicit work_ids to query first")
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    meta_db = args.snapshot_dir / "meta.sqlite"
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)

    rows: list[tuple[Any, ...]] = []
    seen_wids: set[str] = set()
    if args.work_ids:
        ph = ",".join("?" * len(args.work_ids))
        for r in con.execute(
            f"""
            SELECT w.work_id, w.title, w.openlibrary_key, w.original_pub_year, w.wikidata_qid,
                   (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                    WHERE wa.work_id=w.work_id AND wa.role='creator' LIMIT 1),
                   (SELECT a.birth_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                    WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.birth_year IS NOT NULL LIMIT 1),
                   (SELECT a.death_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                    WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.death_year IS NOT NULL LIMIT 1)
            FROM works w WHERE w.work_id IN ({ph})
            """,
            args.work_ids,
        ).fetchall():
            rows.append(r)
            seen_wids.add(r[0])

    bn_clause = ""
    if args.british_novels:
        bn_clause = """
          AND EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = 'en' AND m.word_count >= 40000)
          AND (EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'lcc' AND ws.value LIKE 'PR%')
               OR EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id WHERE wa.work_id = w.work_id AND wa.role = 'creator'
                          AND (LOWER(a.nationality) LIKE '%united kingdom%' OR LOWER(a.nationality) LIKE '%england%'
                               OR LOWER(a.nationality) LIKE '%scotland%' OR LOWER(a.nationality) LIKE '%ireland%'
                               OR LOWER(a.nationality) LIKE '%great britain%' OR LOWER(a.nationality) LIKE '%wales%')))
          AND EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
              (ws.scheme = 'lcsh' AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%'))
              OR (ws.scheme = 'genre' AND (LOWER(ws.value) LIKE '%novel%' OR LOWER(ws.value) LIKE '%fiction%'))
              OR (ws.scheme = 'bookshelf' AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%'))
          ))
        """

    if args.limit > 0:
        for r in con.execute(
            f"""
            SELECT w.work_id, w.title, w.openlibrary_key, w.original_pub_year, w.wikidata_qid,
                   (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                    WHERE wa.work_id=w.work_id AND wa.role='creator' LIMIT 1),
                   (SELECT a.birth_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                    WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.birth_year IS NOT NULL LIMIT 1),
                   (SELECT a.death_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                    WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.death_year IS NOT NULL LIMIT 1)
            FROM works w
            WHERE w.original_pub_year IS NULL
              {bn_clause}
            ORDER BY w.total_downloads DESC
            LIMIT ?
            """,
            (args.limit,),
        ).fetchall():
            if r[0] not in seen_wids:
                rows.append(r)
                seen_wids.add(r[0])
    con.close()

    # Load already-processed work_ids from output for resume
    done_wids: set[str] = set()
    if args.out.exists():
        for line in args.out.read_text(encoding="utf-8", errors="replace").splitlines():
            try:
                done_wids.add(json.loads(line)["work_id"])
            except Exception:
                pass

    pending = [r for r in rows if r[0] not in done_wids]
    print(f"Querying Open Library Search API for {len(pending):,d} undated works ({len(done_wids):,d} already cached)...", flush=True)

    args.out.parent.mkdir(parents=True, exist_ok=True)
    matched = 0
    with open(args.out, "a", encoding="utf-8") as f:
        for idx, (wid, title, old_ol, cur_yr, cur_qid, aname, by, dy) in enumerate(pending, 1):
            hit = query_ol_work(title, aname or "", by, dy)
            rec = {
                "work_id": wid,
                "title": title,
                "author": aname,
                "old_ol_key": old_ol,
                "matched": hit is not None,
            }
            if hit:
                rec.update(hit)
                matched += 1
            f.write(json.dumps(rec, ensure_ascii=False) + "\n")
            if idx % 50 == 0 or idx == len(pending):
                f.flush()
                print(f"  progress {idx:,d}/{len(pending):,d} | matched={matched:,d}", flush=True)
            time.sleep(0.18)

    if args.apply:
        fm_years: dict[str, int] = {}
        if args.frontmatter_ndjson and args.frontmatter_ndjson.exists():
            for line in args.frontmatter_ndjson.read_text(encoding="utf-8", errors="replace").splitlines():
                try:
                    r = json.loads(line)
                    if r.get("work_id") and r.get("pub_year") is not None:
                        fm_years[r["work_id"]] = int(r["pub_year"])
                except Exception:
                    pass

        hits_by_wid: dict[str, dict[str, Any]] = {}
        for line in args.out.read_text(encoding="utf-8", errors="replace").splitlines():
            try:
                r = json.loads(line)
                if r.get("matched") and r.get("pub_year") is not None:
                    hits_by_wid[r["work_id"]] = r
            except Exception:
                pass

        dbs = [meta_db]
        idx_db = args.snapshot_dir / "index.sqlite"
        if idx_db.exists():
            dbs.append(idx_db)
        for db in dbs:
            wcon = sqlite3.connect(str(db))
            yr_upd = ol_upd = qid_upd = fm_ver = 0
            existing_qids = {
                r[0] for r in wcon.execute("SELECT wikidata_qid FROM works WHERE wikidata_qid IS NOT NULL")
            }
            agent_qids = {
                r[0] for r in wcon.execute("SELECT wikidata_qid FROM agents WHERE wikidata_qid IS NOT NULL")
            }
            with wcon:
                for wid, r in hits_by_wid.items():
                    row = wcon.execute(
                        "SELECT original_pub_year, openlibrary_key, wikidata_qid FROM works WHERE work_id = ?",
                        (wid,),
                    ).fetchone()
                    if not row:
                        continue
                    cur_yr, cur_ol, cur_qid = row
                    new_yr = int(r["pub_year"])
                    ol_key = r["ol_key"]
                    ol_url = f"https://openlibrary.org{ol_key}"

                    # Update openlibrary_key if missing or if replacing an undated stub
                    if ol_key and (cur_ol is None or (cur_yr is None and cur_ol != ol_key)):
                        wcon.execute("UPDATE works SET openlibrary_key = ? WHERE work_id = ?", (ol_key, wid))
                        ol_upd += 1

                    if cur_yr is None:
                        fm_yr = fm_years.get(wid)
                        src_kind = "openlibrary_author_verified"
                        if fm_yr is not None and abs(fm_yr - new_yr) <= 1:
                            src_kind += "+frontmatter_verified"
                            fm_ver += 1
                        wcon.execute("UPDATE works SET original_pub_year = ? WHERE work_id = ?", (new_yr, wid))
                        wcon.execute(
                            "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                            (wid, f"{src_kind}|{ol_url}"),
                        )
                        yr_upd += 1

                    new_qid = r.get("wikidata_qid")
                    if cur_qid is None and new_qid and new_qid not in existing_qids and new_qid not in agent_qids:
                        wcon.execute("UPDATE works SET wikidata_qid = ? WHERE work_id = ?", (new_qid, wid))
                        existing_qids.add(new_qid)
                        qid_upd += 1
                        wcon.execute(
                            "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'qid_source', ?)",
                            (wid, ol_url),
                        )
            wcon.close()
            print(
                f"Applied to {db.name}: +{yr_upd:,d} OL pub years ({fm_ver:,d} frontmatter-verified), "
                f"~{ol_upd:,d} author-verified OL keys, +{qid_upd:,d} Wikidata QIDs",
                flush=True,
            )


if __name__ == "__main__":
    main()
