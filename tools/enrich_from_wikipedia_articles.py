#!/usr/bin/env python3
"""Corpus-DB v2 Wikipedia Article Infobox & Verified Search Enricher.

Pass A (`--pass-a`):
  For all works that ALREADY have a verified `wikidata_qid` and either:
    - have `original_pub_year IS NULL`, OR
    - have a suspicious post-death Open Library reprint date (`original_pub_year > author.death_year + 40`),
  resolve `wikidata_qid -> enwiki` unambiguously via `wbgetentities`, fetch the English
  Wikipedia article wikitext, and extract the true publication/composition year (including BCE!)
  from `{{Infobox book/play/poem/short story/literary work}}` or the opening lead sentence.
  Also nulls out any remaining unverified post-death Open Library reprint dates (`> death_year + 40`
  and `> 1935`) so 1970s–2010s modern reprints stop polluting timelines and charts.

Pass B (`--pass-b N`):
  For the top N most-downloaded unlinked works (`wikidata_qid IS NULL`), clean annotated/compound
  PG titles (stripping `Volume X`, `, and other stories`, `of <Author>`, `With ...`, subtitles),
  query MediaWiki search, and accept ONLY strictly verified literary Wikipedia articles:
    - MUST contain a literary infobox (`Infobox book`, `Infobox short story`, `Infobox play`,
      `Infobox poem`, `Infobox literary work`, `Infobox written work`, `Infobox novella`,
      `Infobox comic strip` excluded — strictly literary) OR match an anonymous classic lead
      describing a poem/text/epic/treatise/novel/collection.
    - MUST NOT be a film, TV show, person biography, band, album, or Wikimedia list article.
    - If the work has a creator, the creator's surname MUST appear in the infobox/lead!
  Extracts both verified Wikidata QID (`pageprops.wikibase_item`) and original publication year.

Every change is logged to `corpora/enrichment/wikipedia-articles-v3.ndjson` with full URL provenance.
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

UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) wikipedia-infobox-enricher"
WIKIPEDIA_API = "https://en.wikipedia.org/w/api.php"
WIKIDATA_API = "https://www.wikidata.org/w/api.php"

LITERARY_INFOBOX_RE = re.compile(
    r"\{\{\s*Infobox\s+(?:book|short\s+story|play|poem|literary\s+work|written\s+work|novella|novel|essay|treatise|religious\s+text|scripture|folktale|myth)\b",
    re.IGNORECASE,
)
NON_LITERARY_INFOBOX_RE = re.compile(
    r"\{\{\s*Infobox\s+(?:film|television|album|song|single|person|writer|biography|musical\s+artist|video\s+game|band|character|settlement|company)\b",
    re.IGNORECASE,
)


def http_get_json(url: str, retries: int = 4) -> dict[str, Any]:
    for attempt in range(retries):
        req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept": "application/json"})
        try:
            with urllib.request.urlopen(req, timeout=30) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except Exception as e:
            if attempt == retries - 1:
                raise
            wait = 2.0 * (attempt + 1)
            print(f"  retry {attempt+1} after {e} (sleep {wait}s)", file=sys.stderr, flush=True)
            time.sleep(wait)
    return {}


def norm_ascii(s: str) -> str:
    s = unicodedata.normalize("NFKD", s)
    return "".join(ch for ch in s if not unicodedata.combining(ch)).lower()


def surname_of(name: str) -> str:
    if not name:
        return ""
    if "," in name:
        s = name.split(",", 1)[0].strip()
    else:
        parts = name.strip().split()
        s = parts[-1] if parts else ""
    s = re.sub(r"[^A-Za-zÀ-ÿ'-]", "", s)
    if s.lower() in ("anonymous", "various", "unknown", "none", "ltd"):
        return ""
    return s


def clean_pg_title_for_search(title: str, author_surname: str) -> str:
    """Clean annotated/compound PG titles so Wikipedia search finds the canonical work."""
    t = title.strip()
    # Strip trailing bracketed/parenthetical volume or edition annotations
    t = re.sub(r"\s*[\[(][^\]\)]*(?:vol|volume|part|edition|of\s+\d+|cambridge|complete)[^\]\)]*[\])]", "", t, flags=re.IGNORECASE)
    # Strip volume suffixes like "— Volume 1", ", Vol. 2", "Part 3"
    t = re.sub(r"\s*[—–,-]\s*(?:vol\.?|volume|part|book|tome)\s*[0-9ivxlcdm]+.*$", "", t, flags=re.IGNORECASE)
    # Strip ", and other stories / tales / essays / poems"
    t = re.sub(r",?\s+and\s+other\s+(?:stories|tales|essays|poems|sketches|writings|pieces).*$", "", t, flags=re.IGNORECASE)
    # Strip "With her letters...", "To which is now added...", "Translated into English..."
    t = re.sub(r"\s+(?:with\s+(?:her|his|an|a|the|notes|illustrations)|to\s+which\s+is\s+now\s+added|translated\s+(?:into|from)\b).*$", "", t, flags=re.IGNORECASE)
    # Strip subtitles after colon/semicolon if main title is >= 5 chars
    head = re.split(r"[:;]", t, maxsplit=1)[0].strip()
    if len(head) >= 5:
        t = head
    # Strip " by <Author>" or " of <Author>" (e.g., "The Pilgrim's Progress by John Bunyan",
    # "The Nicomachean ethics of Aristotle")
    if author_surname and len(author_surname) >= 4:
        t = re.sub(
            rf"\s+(?:by|of)\s+(?:the\s+)?(?:[A-Za-zÀ-ÿ.]+\s+){{0,3}}{re.escape(author_surname)}\b.*$",
            "",
            t,
            flags=re.IGNORECASE,
        )
    t = re.sub(r"\s+", " ", t).strip(" ,.-—–")
    return t


def valid_year_for_author(year: int | None, birth: int | None, death: int | None) -> bool:
    if year is None or year < -3000 or year > 1950:
        return False
    if birth is not None and year < birth + 10:
        return False
    if death is not None and year > death + 50:
        return False
    return True


def parse_year_from_field(val: str) -> int | None:
    """Parse a publication/composition year (including BCE/BC!) from an infobox field or snippet."""
    # Strip <ref>...</ref> and wiki markup
    s = re.sub(r"<ref[^>]*>.*?</ref>", "", val, flags=re.DOTALL)
    s = re.sub(r"<ref[^/]*/>", "", s)
    s = re.sub(r"<!--.*?-->", "", s, flags=re.DOTALL)
    # Check BCE / BC first (e.g., "c. 429 BC", "385–370 BCE", "8th century BC")
    m = re.search(r"\b(\d{1,4})\s*(?:–|-|to)\s*\d{1,4}\s*(?:BCE|BC|B\.C\.)", s, flags=re.IGNORECASE)
    if m:
        return -int(m.group(1))
    m = re.search(r"\b(\d{1,4})\s*(?:BCE|BC|B\.C\.)", s, flags=re.IGNORECASE)
    if m:
        return -int(m.group(1))
    m = re.search(r"\b(\d{1,2})(?:st|nd|rd|th)\s+century\s*(?:BCE|BC|B\.C\.)", s, flags=re.IGNORECASE)
    if m:
        return -(int(m.group(1)) * 100 - 50)
    # Check CE / AD (e.g., "c. 110 AD", "97 CE")
    m = re.search(r"\b(\d{1,4})\s*(?:CE|AD|A\.D\.)", s, flags=re.IGNORECASE)
    if m:
        return int(m.group(1))
    # Standard 4-digit year (1000..1950)
    yrs = [int(y) for y in re.findall(r"\b(1\d{3})\b", s) if 1000 <= int(y) <= 1950]
    if yrs:
        return min(yrs)
    return None


def extract_year_from_wikitext(
    wikitext: str, birth: int | None, death: int | None
) -> tuple[int, str] | None:
    """Extract earliest valid original publication/composition year from Wikipedia infobox or lead."""
    # 1. Check Infobox fields (highest priority)
    ib_fields = (
        "orig_pub_date",
        "release_date",
        "pub_date",
        "published",
        "date",
        "first_published",
        "written",
        "created",
        "premiere_date",
    )
    for field in ib_fields:
        m = re.search(
            rf"^\|\s*{field}\s*=\s*(.+)$", wikitext, flags=re.IGNORECASE | re.MULTILINE
        )
        if m:
            yr = parse_year_from_field(m.group(1))
            if valid_year_for_author(yr, birth, death):
                return yr, f"wikipedia_infobox:{field}"

    # 2. Check opening lead paragraph (first 1200 chars after stripping templates/infobox)
    lead = wikitext[:4500]
    # Strip balanced-ish leading infobox/templates roughly by taking text after first bold title `'''`
    bpos = lead.find("'''")
    if bpos >= 0:
        lead_text = lead[bpos : bpos + 1200]
        lead_text = re.sub(r"<ref[^>]*>.*?</ref>", "", lead_text, flags=re.DOTALL)
        # Look for explicit literary publication/composition phrases in the lead
        lead_pats = [
            r"(?:first\s+published|originally\s+published|published|written|composed|completed|first\s+performed|dated\s+to|dates\s+from)[^.\n]{0,60}?(\d{1,4}\s*(?:–|-|to)?\s*\d{0,4}\s*(?:BCE|BC|B\.C\.|CE|AD|A\.D\.)|\b1\d{3}\b|\b\d{1,2}(?:st|nd|rd|th)\s+century\s*(?:BCE|BC|B\.C\.))",
            r"\bis\s+an?\s+(1[4-9]\d{2})\s+(?:novel|novella|short\s+story|play|tragedy|comedy|poem|epic|treatise|book|essay|work|collection|autobiography|memoir|dialogue|history)",
            r"\b(?:c\.|circa)\s*(\d{1,4}\s*(?:BCE|BC|B\.C\.|CE|AD))",
        ]
        for pat in lead_pats:
            m = re.search(pat, lead_text, flags=re.IGNORECASE)
            if m:
                yr = parse_year_from_field(m.group(1))
                if valid_year_for_author(yr, birth, death):
                    return yr, "wikipedia_lead"

    return None


def resolve_qids_to_enwiki(qids: list[str]) -> dict[str, str]:
    out: dict[str, str] = {}
    unique = sorted(set(qids))
    for i in range(0, len(unique), 50):
        chunk = unique[i : i + 50]
        params = {
            "action": "wbgetentities",
            "ids": "|".join(chunk),
            "props": "sitelinks",
            "sitefilter": "enwiki",
            "format": "json",
        }
        url = WIKIDATA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        for qid, ent in data.get("entities", {}).items():
            title = ent.get("sitelinks", {}).get("enwiki", {}).get("title")
            if title:
                out[qid] = title
        time.sleep(0.12)
    return out


def fetch_wikitext_batch(titles: list[str]) -> dict[str, str]:
    out: dict[str, str] = {}
    unique = sorted(set(titles))
    for i in range(0, len(unique), 25):
        chunk = unique[i : i + 25]
        params = {
            "action": "query",
            "titles": "|".join(chunk),
            "redirects": "1",
            "prop": "revisions",
            "rvprop": "content",
            "rvslots": "main",
            "format": "json",
            "formatversion": "2",
        }
        url = WIKIPEDIA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        q = data.get("query", {})
        norm_map = {x["from"]: x["to"] for x in q.get("normalized", [])}
        redir_map = {x["from"]: x["to"] for x in q.get("redirects", [])}
        page_wt = {}
        for p in q.get("pages", []):
            revs = p.get("revisions", [])
            if revs:
                page_wt[p["title"]] = revs[0].get("slots", {}).get("main", {}).get("content", "")
        for orig in chunk:
            cur = norm_map.get(orig, orig)
            cur = redir_map.get(cur, cur)
            if cur in page_wt:
                out[orig] = page_wt[cur]
        time.sleep(0.15)
    return out


def run_pass_a(con: sqlite3.Connection, out_path: Path) -> int:
    """Pass A: Unambiguously enrich QID-linked undated works AND QID-linked bad post-death dates."""
    rows = con.execute(
        """
        SELECT w.work_id, w.title, w.wikidata_qid, w.original_pub_year,
               (SELECT a.birth_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.birth_year IS NOT NULL LIMIT 1) AS byear,
               (SELECT a.death_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.death_year IS NOT NULL LIMIT 1) AS dyear
        FROM works w
        WHERE w.wikidata_qid IS NOT NULL
          AND (
              w.original_pub_year IS NULL
              OR EXISTS (
                  SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                  WHERE wa.work_id=w.work_id AND wa.role='creator'
                    AND a.death_year IS NOT NULL AND w.original_pub_year > a.death_year + 40
              )
          )
        ORDER BY w.total_downloads DESC
        """
    ).fetchall()
    print(f"[Pass A: QID -> enwiki Infobox/Lead] {len(rows):,d} QID-linked works to inspect...", flush=True)

    qids = [r[2] for r in rows]
    qid_to_title = resolve_qids_to_enwiki(qids)
    print(f"  Resolved {len(qid_to_title):,d} English Wikipedia articles", flush=True)

    wt_map = fetch_wikitext_batch(list(qid_to_title.values()))
    print(f"  Fetched {len(wt_map):,d} wikitexts", flush=True)

    found = 0
    out_path.parent.mkdir(parents=True, exist_ok=True)
    with open(out_path, "a", encoding="utf-8") as f:
        for wid, title, qid, cur_yr, by, dy in rows:
            wp_title = qid_to_title.get(qid)
            if not wp_title:
                continue
            wt = wt_map.get(wp_title, "")
            if not wt:
                continue
            hit = extract_year_from_wikitext(wt, by, dy)
            if not hit:
                continue
            yr, src_kind = hit
            wp_url = "https://en.wikipedia.org/wiki/" + urllib.parse.quote(wp_title.replace(" ", "_"))
            rec = {
                "pass": "pass_a_qid_enwiki",
                "work_id": wid,
                "title": title,
                "matched_qid": qid,
                "old_year": cur_yr,
                "pub_year": yr,
                "source_type": src_kind,
                "source_url": wp_url,
                "overwrite_bad_postdeath": (
                    cur_yr is not None and dy is not None and cur_yr > dy + 40
                ),
            }
            f.write(json.dumps(rec, ensure_ascii=False) + "\n")
            found += 1

    print(f"  Pass A extracted {found:,d} verified Wikipedia infobox/lead dates!", flush=True)
    return found


def run_pass_b(con: sqlite3.Connection, out_path: Path, limit: int = 2000) -> int:
    """Pass B: Title-cleaned Wikipedia search + strict literary-infobox & author verification."""
    rows = con.execute(
        """
        SELECT w.work_id, w.title, w.original_pub_year, w.total_downloads,
               COALESCE((SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                         WHERE wa.work_id=w.work_id AND wa.role='creator' LIMIT 1), '') AS aname,
               (SELECT a.birth_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.birth_year IS NOT NULL LIMIT 1) AS byear,
               (SELECT a.death_year FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                WHERE wa.work_id=w.work_id AND wa.role='creator' AND a.death_year IS NOT NULL LIMIT 1) AS dyear
        FROM works w
        WHERE w.wikidata_qid IS NULL
          AND w.primary_language = 'en'
          AND LOWER(w.title) NOT LIKE '%dictionary%'
          AND LOWER(w.title) NOT LIKE '%encyclopaedia%'
          AND LOWER(w.title) NOT LIKE '%encyclopædia%'
          AND LOWER(w.title) NOT LIKE '%factbook%'
        ORDER BY w.total_downloads DESC
        LIMIT ?
        """,
        (limit,),
    ).fetchall()
    print(f"[Pass B: Verified Wikipedia Search] Searching top {len(rows):,d} unlinked EN works...", flush=True)

    # Step 1: Search Wikipedia for candidate article titles
    work_cands: list[tuple[tuple[Any, ...], str, str, list[str]]] = []
    all_wp_titles: set[str] = set()

    for idx, row in enumerate(rows, 1):
        wid, title, cur_yr, dl, aname, by, dy = row
        sn = surname_of(aname)
        clean_t = clean_pg_title_for_search(title, sn)
        if len(clean_t) < 4:
            continue
        q_str = f'"{clean_t}" {sn}'.strip() if sn else f'"{clean_t}"'
        params = {
            "action": "query",
            "list": "search",
            "srsearch": q_str,
            "srlimit": "3",
            "srnamespace": "0",
            "format": "json",
        }
        url = WIKIPEDIA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        hits = [h["title"] for h in data.get("query", {}).get("search", [])]
        # Filter out obvious list / disambiguation / film / episode articles upfront
        filtered = [
            h
            for h in hits
            if not re.match(r"^(List of|Index of|Bibliography of)\b", h, re.IGNORECASE)
            and not re.search(r"\((?:film|TV series|television|band|album|song|video game|disambiguation|episode)\)", h, re.IGNORECASE)
        ]
        if filtered:
            work_cands.append((row, clean_t, sn, filtered[:2]))
            all_wp_titles.update(filtered[:2])
        if idx % 200 == 0 or idx == len(rows):
            print(f"  searched {idx:,d}/{len(rows):,d} works ({len(all_wp_titles):,d} candidate pages)", flush=True)
        time.sleep(0.06)

    # Step 2: Batch-fetch wikitext + Wikidata QIDs for all candidate Wikipedia pages
    wp_list = sorted(all_wp_titles)
    print(f"  Fetching wikitext + Wikidata QIDs for {len(wp_list):,d} candidate Wikipedia pages...", flush=True)
    wt_map: dict[str, str] = {}
    qid_map: dict[str, str] = {}
    for i in range(0, len(wp_list), 25):
        chunk = wp_list[i : i + 25]
        params = {
            "action": "query",
            "titles": "|".join(chunk),
            "redirects": "1",
            "prop": "revisions|pageprops",
            "rvprop": "content",
            "rvslots": "main",
            "ppprop": "wikibase_item",
            "format": "json",
            "formatversion": "2",
        }
        url = WIKIPEDIA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        q = data.get("query", {})
        norm_map = {x["from"]: x["to"] for x in q.get("normalized", [])}
        redir_map = {x["from"]: x["to"] for x in q.get("redirects", [])}
        p_wt, p_qid = {}, {}
        for p in q.get("pages", []):
            t = p.get("title", "")
            revs = p.get("revisions", [])
            if revs:
                p_wt[t] = revs[0].get("slots", {}).get("main", {}).get("content", "")
            qid = p.get("pageprops", {}).get("wikibase_item")
            if qid:
                p_qid[t] = qid
        for orig in chunk:
            cur = norm_map.get(orig, orig)
            cur = redir_map.get(cur, cur)
            if cur in p_wt:
                wt_map[orig] = p_wt[cur]
            if cur in p_qid:
                qid_map[orig] = p_qid[cur]
        time.sleep(0.15)

    # Step 3: Strictly verify each candidate against title similarity, literary infobox, & author surname
    matched = 0
    with open(out_path, "a", encoding="utf-8") as f:
        for row, clean_t, sn, cands in work_cands:
            wid, title, cur_yr, dl, aname, by, dy = row
            norm_clean = re.sub(r"[^a-z0-9]+", " ", norm_ascii(clean_t)).strip()
            norm_clean = re.sub(r"^(the|a|an)\s+", "", norm_clean)
            sn_norm = norm_ascii(sn)

            for wp_title in cands:
                wt = wt_map.get(wp_title, "")
                qid = qid_map.get(wp_title)
                if not wt or not qid:
                    continue
                if NON_LITERARY_INFOBOX_RE.search(wt[:3000]):
                    continue
                has_lit_ib = bool(LITERARY_INFOBOX_RE.search(wt[:3000]))

                # Title check: stripped WP title must closely match cleaned PG title
                wp_base = re.sub(r"\s*\([^)]*\)\s*$", "", wp_title)
                wp_norm = re.sub(r"[^a-z0-9]+", " ", norm_ascii(wp_base)).strip()
                wp_norm = re.sub(r"^(the|a|an)\s+", "", wp_norm)
                title_ok = (
                    wp_norm == norm_clean
                    or (len(wp_norm) >= 8 and wp_norm in norm_clean)
                    or (len(norm_clean) >= 8 and norm_clean in wp_norm)
                )
                if not title_ok:
                    continue

                # Literary nature check if no explicit literary infobox (e.g., ancient classics like Beowulf / Book of the Dead)
                lead_chunk = norm_ascii(wt[:3500])
                if not has_lit_ib:
                    if not re.search(
                        r"\b(?:epic poem|ancient egyptian funerary text|treatise|short story|novel|novella|play|tragedy|comedy|dialogue|biography|collection of|anthology|herbal|history of)\b",
                        lead_chunk,
                    ):
                        continue

                # Author verification: if PG work has an author surname, it MUST appear in infobox/lead!
                if sn_norm and len(sn_norm) >= 4:
                    if not re.search(rf"\b{re.escape(sn_norm)}\b", lead_chunk):
                        continue

                yr_hit = extract_year_from_wikitext(wt, by, dy)
                yr = yr_hit[0] if yr_hit else None
                src_kind = yr_hit[1] if yr_hit else "wikipedia_article"
                wp_url = "https://en.wikipedia.org/wiki/" + urllib.parse.quote(wp_title.replace(" ", "_"))
                rec = {
                    "pass": "pass_b_wp_search",
                    "work_id": wid,
                    "title": title,
                    "author": aname,
                    "wp_title": wp_title,
                    "matched_qid": qid,
                    "old_year": cur_yr,
                    "pub_year": yr,
                    "source_type": src_kind,
                    "source_url": wp_url,
                    "overwrite_bad_postdeath": (
                        cur_yr is not None and dy is not None and cur_yr > dy + 40
                    ),
                }
                f.write(json.dumps(rec, ensure_ascii=False) + "\n")
                matched += 1
                break

    print(f"  Pass B strictly verified {matched:,d} Wikipedia literary articles!", flush=True)
    return matched


def apply_and_clean(ndjson_path: Path, db_paths: list[Path], purge_bad_postdeath: bool) -> None:
    """Apply Pass A + Pass B enrichments and optionally null unverified post-death OL reprint dates."""
    recs_by_wid: dict[str, dict[str, Any]] = {}
    if ndjson_path.exists():
        with open(ndjson_path, encoding="utf-8") as f:
            for line in f:
                r = json.loads(line)
                wid = r["work_id"]
                # Pass A (verified QID) takes priority over Pass B
                if wid not in recs_by_wid or r.get("pass") == "pass_a_qid_enwiki":
                    recs_by_wid[wid] = r

    for db_path in db_paths:
        con = sqlite3.connect(str(db_path))
        qids_added = 0
        years_added = 0
        years_fixed = 0
        purged = 0

        existing_qids = {
            r[0]: r[1]
            for r in con.execute(
                "SELECT wikidata_qid, work_id FROM works WHERE wikidata_qid IS NOT NULL"
            ).fetchall()
        }
        agent_qids = {
            r[0]
            for r in con.execute(
                "SELECT wikidata_qid FROM agents WHERE wikidata_qid IS NOT NULL"
            ).fetchall()
        }

        with con:
            for wid, r in recs_by_wid.items():
                row = con.execute(
                    "SELECT original_pub_year, wikidata_qid FROM works WHERE work_id = ?",
                    (wid,),
                ).fetchone()
                if not row:
                    continue
                cur_yr, cur_qid = row

                # Fill missing Wikidata QID (only if unclaimed and not an author QID)
                new_qid = r.get("matched_qid")
                if (
                    cur_qid is None
                    and new_qid
                    and new_qid not in existing_qids
                    and new_qid not in agent_qids
                ):
                    con.execute(
                        "UPDATE works SET wikidata_qid = ? WHERE work_id = ?", (new_qid, wid)
                    )
                    existing_qids[new_qid] = wid
                    qids_added += 1
                    con.execute(
                        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'qid_source', ?)",
                        (wid, r["source_url"]),
                    )

                # Fill missing pub_year OR replace verified bad post-death OL date
                new_yr = r.get("pub_year")
                if new_yr is not None and (cur_yr is None or r.get("overwrite_bad_postdeath")):
                    con.execute(
                        "UPDATE works SET original_pub_year = ? WHERE work_id = ?", (new_yr, wid)
                    )
                    if cur_yr is None:
                        years_added += 1
                    else:
                        years_fixed += 1
                    prov = f"{r['source_type']}|{r['source_url']}"
                    con.execute(
                        "DELETE FROM work_subjects WHERE work_id = ? AND scheme = 'pub_year_source'",
                        (wid,),
                    )
                    con.execute(
                        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                        (wid, prov),
                    )

            if purge_bad_postdeath:
                # Null out remaining unverified post-death Open Library reprint dates (> death_year + 40 AND > 1935)
                cur = con.execute(
                    """
                    UPDATE works
                    SET original_pub_year = NULL
                    WHERE original_pub_year > 1935
                      AND NOT EXISTS (
                          SELECT 1 FROM work_subjects ws
                          WHERE ws.work_id = works.work_id AND ws.scheme = 'pub_year_source'
                      )
                      AND EXISTS (
                          SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                          WHERE wa.work_id = works.work_id AND wa.role = 'creator'
                            AND a.death_year IS NOT NULL AND works.original_pub_year > a.death_year + 40
                      )
                    """
                )
                purged = cur.rowcount

        con.close()
        print(
            f"Applied to {db_path.name}: +{qids_added:,d} QIDs, +{years_added:,d} new dates, "
            f"~{years_fixed:,d} bad post-death dates corrected, -{purged:,d} unverified post-death OL reprints cleared",
            flush=True,
        )


def main() -> None:
    ap = argparse.ArgumentParser(description="Wikipedia Infobox & Verified Search Enricher (Passes A & B)")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/wikipedia-articles-v3.ndjson"))
    ap.add_argument("--pass-a", action="store_true")
    ap.add_argument("--pass-b", type=int, default=0, help="Run Pass B on top N unlinked EN works")
    ap.add_argument("--purge-bad-postdeath", action="store_true")
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    meta_db = args.snapshot_dir / "meta.sqlite"
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)
    if args.pass_a:
        run_pass_a(con, args.out)
    if args.pass_b > 0:
        run_pass_b(con, args.out, limit=args.pass_b)
    con.close()

    if args.apply:
        dbs = [meta_db]
        idx_db = args.snapshot_dir / "index.sqlite"
        if idx_db.exists():
            dbs.append(idx_db)
        apply_and_clean(args.out, dbs, purge_bad_postdeath=args.purge_bad_postdeath)


if __name__ == "__main__":
    main()
