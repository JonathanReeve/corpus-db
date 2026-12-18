#!/usr/bin/env python3
"""Enrich Corpus-DB agents and works directly from local PG RDF Wikipedia links & canonical work duplicates:

  Pass 1 (Agent QIDs from PG RDF `pgterms:webpage` + Wikidata P569/P570 for prolific undated agents):
    Resolves Wikipedia URLs embedded in PG RDF agent blocks (handling HTTP->HTTPS, URL-encoding,
    non-English wikis, and MediaWiki redirects) into `agents.wikidata_qid` — unlocking downstream
    Wikidata P50 and Wikipedia `#Bibliography` enrichment for authors like R. M. Ballantyne.

  Pass 2 (Work QIDs from PG RDF `<dcterms:description>` book Wikipedia URLs):
    Resolves the ~990 currently unlinked PG works that already carry a direct book Wikipedia URL
    in their PG RDF metadata (handling redirects & percent-encoding like `%3B`), attaches unclaimed
    non-person Wikidata QIDs, and fetches Wikidata P577/P571 dates for them.

  Pass 3 (Corpus-internal duplicate work date propagation):
    For unlinked PG editions sharing an exact `(author_surname, cleaned_base_title)` with an
    existing Wikidata-linked canonical Work, propagates missing `original_pub_year` with explicit
    `corpus_canonical_work|<canonical_work_id>` provenance.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import html
import json
import re
import sqlite3
import sys
import time
import unicodedata
import urllib.parse
import urllib.request
from collections import defaultdict
from pathlib import Path
from typing import Any

UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) pg-links-enricher"
WIKIDATA_API = "https://www.wikidata.org/w/api.php"

AGENT_BLOCK_RE = re.compile(
    r'<pgterms:agent\s+rdf:about="[^"]*/agents/(\d+)"[^>]*>(.*?)</pgterms:agent>',
    re.DOTALL,
)
WEBPAGE_RE = re.compile(
    r'<pgterms:webpage\s+rdf:resource="(https?://([a-z-]+)\.wikipedia\.org/wiki/([^"]+))"\s*/?>'
)
BOOK_WP_RE = re.compile(
    r"<dcterms:description>([^<]*https?://([a-z-]+)\.wikipedia\.org/wiki/([^<\s\"]+)[^<]*)</dcterms:description>"
)

GENERIC_DUP_TITLES = {
    "poems",
    "essays",
    "letters",
    "works",
    "plays",
    "stories",
    "short stories",
    "complete works",
    "collected works",
    "poetical works",
    "dramatic works",
    "selected poems",
    "miscellaneous works",
    "autobiography",
    "memoirs",
    "sermons",
    "speeches",
    "fables",
    "sonnets",
}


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
            print(f"  retry {attempt + 1} after {e} (sleep {wait}s)", file=sys.stderr, flush=True)
            time.sleep(wait)
    return {}


def resolve_wiki_titles_to_qids(lang_titles: dict[str, list[str]]) -> dict[tuple[str, str], str]:
    """Batch-resolve `(lang, title)` pairs to Wikidata QIDs via `<lang>.wikipedia.org` pageprops."""
    resolved: dict[tuple[str, str], str] = {}
    for lang, titles in sorted(lang_titles.items()):
        unique = sorted(set(titles))
        api = f"https://{lang}.wikipedia.org/w/api.php"
        for i in range(0, len(unique), 50):
            chunk = unique[i : i + 50]
            params = {
                "action": "query",
                "titles": "|".join(chunk),
                "redirects": "1",
                "prop": "pageprops",
                "ppprop": "wikibase_item|disambiguation",
                "format": "json",
                "formatversion": "2",
            }
            url = api + "?" + urllib.parse.urlencode(params)
            try:
                data = http_get_json(url)
            except Exception as e:
                print(f"  {lang}wiki batch {i} failed: {e}", file=sys.stderr, flush=True)
                continue
            q = data.get("query", {})
            norm_map = {x["from"]: x["to"] for x in q.get("normalized", [])}
            redir_map = {x["from"]: x["to"] for x in q.get("redirects", [])}
            page_qids: dict[str, str] = {}
            for p in q.get("pages", []):
                pp = p.get("pageprops", {})
                if "disambiguation" in pp:
                    continue
                qid = pp.get("wikibase_item")
                if qid:
                    page_qids[p["title"]] = qid
            for orig in chunk:
                cur = norm_map.get(orig, orig)
                cur = redir_map.get(cur, cur)
                if cur in page_qids:
                    resolved[(lang, orig)] = page_qids[cur]
            time.sleep(0.1)
    return resolved


def fetch_wd_pub_years_and_types(qids: list[str]) -> dict[str, dict[str, Any]]:
    """Fetch P31 (instance of), P577 (publication date), P571 (inception), and en label for QIDs."""
    out: dict[str, dict[str, Any]] = {}
    unique = sorted(set(qids))
    for i in range(0, len(unique), 50):
        chunk = unique[i : i + 50]
        params = {
            "action": "wbgetentities",
            "ids": "|".join(chunk),
            "props": "claims|labels",
            "languages": "en",
            "format": "json",
        }
        url = WIKIDATA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        for qid, ent in data.get("entities", {}).items():
            claims = ent.get("claims", {})
            p31s = set()
            for st in claims.get("P31", []):
                val = st.get("mainsnak", {}).get("datavalue", {}).get("value", {})
                if isinstance(val, dict) and "id" in val:
                    p31s.add(val["id"])
            years: list[int] = []
            for prop in ("P577", "P571"):
                for st in claims.get(prop, []):
                    tval = st.get("mainsnak", {}).get("datavalue", {}).get("value", {})
                    if isinstance(tval, dict) and "time" in tval:
                        m = re.match(r"^([+-]?\d{1,5})-", tval["time"])
                        if m:
                            y = int(m.group(1))
                            if -3000 <= y <= 1950:
                                years.append(y)
            out[qid] = {
                "p31": p31s,
                "pub_year": min(years) if years else None,
                "label": ent.get("labels", {}).get("en", {}).get("value"),
            }
        time.sleep(0.12)
    return out


def clean_dup_title(title: str, surname: str) -> str:
    s = unicodedata.normalize("NFKD", title)
    s = "".join(ch for ch in s if not unicodedata.combining(ch)).lower()
    s = re.sub(r"\s*[\[(][^\]\)]*(?:vol|volume|part|edition|of\s+\d+|complete|illustrated)[^\]\)]*[\])]", "", s)
    s = re.sub(r"\s*[—–,-]\s*(?:vol\.?|volume|part|book|tome)\s*[0-9ivxlcdm]+.*$", "", s)
    if surname and len(surname) >= 4:
        s = re.sub(rf"\s+(?:by|of)\s+(?:the\s+)?(?:[a-z.]+\s+){{0,3}}{re.escape(surname)}\b.*$", "", s)
    s = re.split(r"[:;]", s, maxsplit=1)[0]
    s = re.sub(r"[^a-z0-9]+", " ", s).strip()
    s = re.sub(r"^(?:the|a|an|le|la|les|l|der|die|das|el|il)\s+", "", s)
    return s


def surname_of(name: str | None) -> str:
    if not name:
        return ""
    s = unicodedata.normalize("NFKD", name)
    s = "".join(ch for ch in s if not unicodedata.combining(ch)).lower()
    head = s.split(",", 1)[0] if "," in s else (s.split()[-1] if s.split() else "")
    return re.sub(r"[^a-z]", "", head)


def main() -> None:
    ap = argparse.ArgumentParser(description="Enrich agents/works from PG RDF Wikipedia URLs and canonical duplicates")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--pg-mirror", type=Path, default=Path("corpora/pg-mirror-v2"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/pg-links-dupes-v4.ndjson"))
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    meta_db = args.snapshot_dir / "meta.sqlite"
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)

    # Identify unlinked PG agents & unlinked PG works
    unlinked_agents = {
        r[0]
        for r in con.execute(
            "SELECT agent_id FROM agents WHERE wikidata_qid IS NULL AND agent_id LIKE 'pg:agent:%'"
        ).fetchall()
    }
    unlinked_works = {
        r[1]: r[0]
        for r in con.execute(
            """
            SELECT w.work_id, m.source_record_id
            FROM works w JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
            WHERE m.source_id = 'gutenberg' AND w.wikidata_qid IS NULL
            """
        ).fetchall()
    }
    all_pg_ids = [
        r[0]
        for r in con.execute(
            "SELECT DISTINCT source_record_id FROM manifestations WHERE source_id = 'gutenberg'"
        ).fetchall()
    ]
    print(
        f"Scanning {len(all_pg_ids):,d} PG RDF files for {len(unlinked_agents):,d} unlinked agents "
        f"and {len(unlinked_works):,d} unlinked works...",
        flush=True,
    )

    pg_root = args.pg_mirror

    def scan_one(pgid: str) -> tuple[list[tuple[str, str, str]], tuple[str, str, str, str] | None]:
        p = pg_root / pgid / f"pg{pgid}.rdf"
        if not p.exists():
            return [], None
        txt = p.read_text(encoding="utf-8", errors="replace")
        ag_hits: list[tuple[str, str, str]] = []
        for am in AGENT_BLOCK_RE.finditer(txt):
            aid = f"pg:agent:{am.group(1)}"
            if aid in unlinked_agents:
                wm = WEBPAGE_RE.search(am.group(2))
                if wm:
                    lang = wm.group(2).lower()
                    title = urllib.parse.unquote(wm.group(3)).replace("_", " ").split("#", 1)[0].strip()
                    if title:
                        ag_hits.append((aid, lang, title))
        bk_hit = None
        if pgid in unlinked_works:
            bm = BOOK_WP_RE.search(txt)
            if bm:
                lang = bm.group(2).lower()
                raw_t = html.unescape(bm.group(3)).rstrip(".,;")
                if raw_t.endswith(")") and raw_t.count(")") > raw_t.count("("):
                    raw_t = raw_t.rstrip(")")
                title = urllib.parse.unquote(raw_t).replace("_", " ").split("#", 1)[0].strip()
                if title:
                    url = f"https://{lang}.wikipedia.org/wiki/{urllib.parse.quote(title.replace(' ', '_'))}"
                    bk_hit = (unlinked_works[pgid], lang, title, url)
        return ag_hits, bk_hit

    agent_wp: dict[str, tuple[str, str]] = {}
    work_wp: dict[str, tuple[str, str, str]] = {}
    with concurrent.futures.ThreadPoolExecutor(max_workers=12) as pool:
        for ag_hits, bk_hit in pool.map(scan_one, all_pg_ids):
            for aid, lang, title in ag_hits:
                # Prefer enwiki over non-en if multiple encountered
                if aid not in agent_wp or (lang == "en" and agent_wp[aid][0] != "en"):
                    agent_wp[aid] = (lang, title)
            if bk_hit:
                wid, lang, title, url = bk_hit
                work_wp[wid] = (lang, title, url)

    print(
        f"  Found {len(agent_wp):,d} unlinked PG agents with Wikipedia URLs "
        f"and {len(work_wp):,d} unlinked PG works with direct book Wikipedia URLs!",
        flush=True,
    )

    # Batch-resolve all Wikipedia URLs to Wikidata QIDs
    lang_titles: dict[str, list[str]] = defaultdict(list)
    for lang, title in agent_wp.values():
        lang_titles[lang].append(title)
    for lang, title, _ in work_wp.values():
        lang_titles[lang].append(title)

    print(f"Resolving Wikipedia titles across {len(lang_titles)} language wikis...", flush=True)
    resolved = resolve_wiki_titles_to_qids(lang_titles)

    agent_records: list[dict[str, Any]] = []
    for aid, (lang, title) in agent_wp.items():
        qid = resolved.get((lang, title))
        if qid:
            agent_records.append(
                {
                    "kind": "agent_qid",
                    "agent_id": aid,
                    "wikidata_qid": qid,
                    "source_url": f"https://{lang}.wikipedia.org/wiki/{urllib.parse.quote(title.replace(' ', '_'))}",
                }
            )

    work_qids_to_check = [
        resolved[(lang, title)]
        for _, (lang, title, _) in work_wp.items()
        if (lang, title) in resolved
    ]
    print(
        f"  Resolved {len(agent_records):,d} agent QIDs and {len(work_qids_to_check):,d} book QIDs; "
        f"checking Wikidata P31/P577/P571 for book QIDs...",
        flush=True,
    )
    wd_meta = fetch_wd_pub_years_and_types(work_qids_to_check)

    # Filter out human (Q5), Wikimedia list (Q13406463), disambiguation (Q4167410) for work QIDs
    bad_work_p31 = {"Q5", "Q13406463", "Q4167410", "Q11266439"}
    work_records: list[dict[str, Any]] = []
    for wid, (lang, title, url) in work_wp.items():
        qid = resolved.get((lang, title))
        if not qid:
            continue
        wm = wd_meta.get(qid, {})
        if wm.get("p31", set()) & bad_work_p31:
            continue
        work_records.append(
            {
                "kind": "work_pg_rdf_wp",
                "work_id": wid,
                "wikidata_qid": qid,
                "pub_year": wm.get("pub_year"),
                "source_url": url,
            }
        )

    # Pass 3: Corpus-internal duplicate work date propagation
    all_works = con.execute(
        """
        SELECT w.work_id, w.title, w.wikidata_qid, w.original_pub_year,
               (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                WHERE wa.work_id = w.work_id AND wa.role = 'creator' LIMIT 1)
        FROM works w
        """
    ).fetchall()
    con.close()

    canon_by_key: dict[tuple[str, str], tuple[str, str, int | None]] = {}
    for wid, title, qid, py, aname in all_works:
        if qid and py is not None:
            sn = surname_of(aname)
            ct = clean_dup_title(title, sn)
            if len(sn) >= 4 and len(ct) >= 5 and ct not in GENERIC_DUP_TITLES:
                if (sn, ct) not in canon_by_key or py < (canon_by_key[(sn, ct)][2] or 9999):
                    canon_by_key[(sn, ct)] = (wid, qid, py)

    dup_records: list[dict[str, Any]] = []
    for wid, title, qid, py, aname in all_works:
        if qid is None and py is None:
            sn = surname_of(aname)
            ct = clean_dup_title(title, sn)
            hit = canon_by_key.get((sn, ct))
            if hit:
                canon_wid, canon_qid, canon_py = hit
                dup_records.append(
                    {
                        "kind": "corpus_canonical_dup",
                        "work_id": wid,
                        "canonical_work_id": canon_wid,
                        "canonical_qid": canon_qid,
                        "pub_year": canon_py,
                    }
                )

    print(
        f"Summary: {len(agent_records):,d} agent QIDs, {len(work_records):,d} PG-RDF book QIDs "
        f"({sum(1 for r in work_records if r['pub_year'] is not None):,d} with WD pub year), "
        f"{len(dup_records):,d} undated duplicate works matched to dated canonical works!",
        flush=True,
    )

    args.out.parent.mkdir(parents=True, exist_ok=True)
    with open(args.out, "w", encoding="utf-8") as f:
        for r in agent_records + work_records + dup_records:
            f.write(json.dumps(r, ensure_ascii=False) + "\n")

    if args.apply:
        dbs = [meta_db]
        idx_db = args.snapshot_dir / "index.sqlite"
        if idx_db.exists():
            dbs.append(idx_db)
        for db in dbs:
            wcon = sqlite3.connect(str(db))
            ag_upd = wq_upd = wy_upd = dup_upd = 0
            existing_qids = {
                r[0]: r[1]
                for r in wcon.execute(
                    "SELECT wikidata_qid, work_id FROM works WHERE wikidata_qid IS NOT NULL"
                ).fetchall()
            }
            existing_qid_year = {
                r[0]: r[1]
                for r in wcon.execute(
                    "SELECT wikidata_qid, original_pub_year FROM works WHERE wikidata_qid IS NOT NULL AND original_pub_year IS NOT NULL"
                ).fetchall()
            }
            agent_qids = {
                r[0]
                for r in wcon.execute(
                    "SELECT wikidata_qid FROM agents WHERE wikidata_qid IS NOT NULL"
                ).fetchall()
            }
            with wcon:
                for r in agent_records:
                    cur = wcon.execute(
                        "UPDATE agents SET wikidata_qid = ? WHERE agent_id = ? AND wikidata_qid IS NULL",
                        (r["wikidata_qid"], r["agent_id"]),
                    )
                    if cur.rowcount > 0:
                        ag_upd += 1
                        agent_qids.add(r["wikidata_qid"])

                for r in work_records:
                    wid = r["work_id"]
                    qid = r["wikidata_qid"]
                    py = r["pub_year"] or existing_qid_year.get(qid)
                    if qid not in existing_qids and qid not in agent_qids:
                        cur = wcon.execute(
                            "UPDATE works SET wikidata_qid = ? WHERE work_id = ? AND wikidata_qid IS NULL",
                            (qid, wid),
                        )
                        if cur.rowcount > 0:
                            existing_qids[qid] = wid
                            wq_upd += 1
                            wcon.execute(
                                "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'qid_source', ?)",
                                (wid, r["source_url"]),
                            )
                    if py is not None:
                        cur = wcon.execute(
                            "UPDATE works SET original_pub_year = ? WHERE work_id = ? AND original_pub_year IS NULL",
                            (py, wid),
                        )
                        if cur.rowcount > 0:
                            wy_upd += 1
                            wcon.execute(
                                "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                                (wid, f"pg_rdf_wikipedia_wd|{r['source_url']}"),
                            )

                for r in dup_records:
                    cur = wcon.execute(
                        "UPDATE works SET original_pub_year = ? WHERE work_id = ? AND original_pub_year IS NULL",
                        (r["pub_year"], r["work_id"]),
                    )
                    if cur.rowcount > 0:
                        dup_upd += 1
                        wcon.execute(
                            "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                            (r["work_id"], f"corpus_canonical_work|{r['canonical_work_id']}"),
                        )
            wcon.close()
            print(
                f"Applied to {db.name}: +{ag_upd:,d} agent QIDs, +{wq_upd:,d} work QIDs, "
                f"+{wy_upd:,d} PG-RDF-WP pub years, +{dup_upd:,d} canonical-duplicate pub years",
                flush=True,
            )


if __name__ == "__main__":
    main()
