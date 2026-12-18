#!/usr/bin/env python3
"""Enrich Corpus-DB TEI P5 works in meta.sqlite:

Pass 1: Harvest ECCO-TCP (hdl_20.500.14106_7) and Evans-TCP (hdl_20.500.14106_8)
        official bibliographic metadata via Oxford LLDS OAI-PMH (metadataPrefix=dim),
        backfill titles, authors (with birth/death years), original 1639-1800 pub years,
        subjects, and abstracts, and re-merge newly titled editions under existing canonical Works.
Pass 2: Clear modern Loeb/Teubner edition reprint years (>= 1600) mistakenly inherited from
        <sourceDesc><imprint> on ancient Greek/Latin Perseus & First1KGreek works without Wikidata QIDs.
Pass 3: Batch-query Wikidata SPARQL (by author VIAF/QID and by top TEI author names) to attach
        Wikidata QIDs, Open Library keys (P648), original/ancient publication years (P577/P571),
        and genres (P136), merging any newly-discovered duplicate Works into existing wd:Q... Works.
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import time
import unicodedata
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET
from collections import defaultdict
from pathlib import Path
from typing import Any

LLDS_OAI = "https://llds.ling-phil.ox.ac.uk/llds/oai/request"
WD_SPARQL = "https://query.wikidata.org/sparql"
UA = "Corpus-DB/2.0 (https://corpus-db.org; mailto:jonathan@jonreeve.com)"


def fetch_with_retry(url: str, data: bytes | None = None, headers: dict[str, str] | None = None, retries: int = 12, timeout: int = 45) -> str:
    hdrs = {"User-Agent": UA}
    if headers:
        hdrs.update(headers)
    for attempt in range(retries):
        try:
            req = urllib.request.Request(url, data=data, headers=hdrs)
            with urllib.request.urlopen(req, timeout=timeout) as resp:
                return resp.read().decode("utf-8", "ignore")
        except Exception as e:
            wait = min(2.0 * (attempt + 1), 15.0)
            if attempt + 1 == retries:
                raise
            print(f"    retry {attempt + 1}/{retries} after {e} (sleep {wait:.0f}s)...", flush=True)
            time.sleep(wait)
    raise RuntimeError("unreachable")


def ascii_fold(s: str) -> str:
    s = s.replace("æ", "ae").replace("Æ", "ae").replace("œ", "oe").replace("Œ", "oe").replace("ß", "ss").replace("ø", "o").replace("ł", "l")
    return "".join(c for c in unicodedata.normalize("NFKD", s) if ord(c) < 128).lower()


def norm_title(s: str) -> str:
    t = ascii_fold(s)
    for delim in [":", ";", " -- ", " - ", "(", "[", ", or ", " or, "]:
        idx = t.find(delim)
        if idx >= 3:
            t = t[:idx]
    t = re.sub(r"[^a-z0-9]+", " ", t).strip()
    for art in ("the ", "a ", "an ", "le ", "la ", "les ", "l ", "der ", "die ", "das ", "el ", "il ", "lo ", "o ", "os ", "as ", "de ", "het ", "en ", "ett "):
        if t.startswith(art) and len(t) - len(art) >= 3:
            t = t[len(art):]
            break
    return t


def core_title(norm: str) -> str:
    for pfx in (
        "life and strange surprizing adventures of ",
        "life and strange surprising adventures of ",
        "life and adventures of ",
        "life and opinions of ",
        "history of the adventures of ",
        "history of ",
        "adventures of ",
        "tragedy of ",
        "comedy of ",
        "life of ",
        "tale of ",
        "story of ",
    ):
        if norm.startswith(pfx) and len(norm) - len(pfx) >= 4:
            return norm[len(pfx):]
    return norm


def extract_surname(name: str) -> str:
    s = re.sub(r"\([^)]*\)|\[[^\]]*\]", "", name)
    s = ascii_fold(s).strip()
    if "," in s:
        before, after = s.split(",", 1)
        before = before.strip()
        words = [w for w in re.findall(r"[a-z-]+", before) if w not in {"sir", "mr", "mrs", "dr", "rev", "lord", "lady", "baron", "st", "saint", "jr", "sr"}]
        return words[-1] if words else ""
    words = [w for w in re.findall(r"[a-z-]+", s) if w not in {"sir", "mr", "mrs", "dr", "rev", "lord", "lady", "baron", "st", "saint", "jr", "sr"}]
    return words[-1] if words else ""


def parse_author_dates(raw: str) -> tuple[str, int | None, int | None]:
    """Parse 'Centlivre, Susanna, 1667?-1723.' -> ('Centlivre, Susanna', 1667, 1723)."""
    s = raw.strip().rstrip(".")
    birth, death = None, None
    m = re.search(r",?\s*(\d{3,4})\??\s*[-–]\s*(\d{3,4})\??", s)
    if m:
        birth, death = int(m.group(1)), int(m.group(2))
        s = (s[:m.start()] + s[m.end():]).strip(" ,;.")
    else:
        m2 = re.search(r",?\s*d\.\s*(\d{3,4})", s)
        if m2:
            death = int(m2.group(1))
            s = (s[:m2.start()] + s[m2.end():]).strip(" ,;.")
        else:
            m3 = re.search(r",?\s*(?:b\.|fl\.)\s*(\d{3,4})", s)
            if m3:
                birth = int(m3.group(1))
                s = (s[:m3.start()] + s[m3.end():]).strip(" ,;.")
    s = re.sub(r",?\s*(?:tr|ed|attributed name|comp|ill)\.?$", "", s, flags=re.I).strip(" ,;.")
    return s or raw.strip(), birth, death


def clean_display_title(raw: str) -> str:
    t = re.sub(r"\s+", " ", raw).strip()
    if len(t) > 180:
        for sep in (" ; ", "; ", " : ", ": "):
            pos = t.find(sep)
            if 20 <= pos <= 180:
                t = t[:pos].strip()
                break
        if len(t) > 180:
            t = t[:177].rsplit(" ", 1)[0].rstrip(" ,;:") + "..."
    return t


def normalize_sort_title(title: str) -> str:
    low = title.strip().lower()
    for p in ("the ", "a ", "an ", "le ", "la ", "les ", "l'"):
        if low.startswith(p):
            return low[len(p):].strip()
    return low


def harvest_llds_tcp(cache_path: Path) -> dict[str, dict[str, Any]]:
    state_path = cache_path.with_suffix(".state.json")
    if cache_path.exists():
        data = json.loads(cache_path.read_text(encoding="utf-8"))
        print(f"Loaded {len(data):,d} cached TCP records from {cache_path}", flush=True)
        return data

    state: dict[str, Any] = {"done_sets": [], "records": {}}
    if state_path.exists():
        state = json.loads(state_path.read_text(encoding="utf-8"))
        print(f"Resuming TCP OAI harvest with {len(state['records']):,d} records already saved", flush=True)

    records: dict[str, dict[str, Any]] = state["records"]
    done_sets: list[str] = state["done_sets"]
    sets = [("ecco-tcp", "hdl_20.500.14106_7"), ("evans-tcp", "hdl_20.500.14106_8")]
    ns = {
        "oai": "http://www.openarchives.org/OAI/2.0/",
        "dim": "http://www.dspace.org/xmlns/dspace/dim",
    }

    for label, set_spec in sets:
        if set_spec in done_sets:
            print(f"[Pass 1] {label} ({set_spec}) already harvested in checkpoint, skipping", flush=True)
            continue
        print(f"\n[Pass 1] Harvesting {label} ({set_spec}) from Oxford LLDS OAI-PMH (dim)...", flush=True)
        token: str | None = state.get("resume_token") if state.get("resume_set") == set_spec else None
        page = state.get("resume_page", 0) if state.get("resume_set") == set_spec else 0
        count_before = len(records)
        while True:
            page += 1
            if token:
                url = f"{LLDS_OAI}?verb=ListRecords&resumptionToken={urllib.parse.quote(token)}"
            else:
                url = f"{LLDS_OAI}?verb=ListRecords&metadataPrefix=dim&set={set_spec}"
            xml_text = fetch_with_retry(url, retries=15, timeout=45)
            root = ET.fromstring(xml_text)
            for rec in root.findall(".//oai:record", ns):
                hdr = rec.find("oai:header", ns)
                if hdr is None or hdr.attrib.get("status") == "deleted":
                    continue
                ident_el = hdr.find("oai:identifier", ns)
                tcp_id = None
                if ident_el is not None and ident_el.text:
                    # oai:llds.ling-phil.ox.ac.uk:20.500.14106/K000039.000
                    tcp_id = ident_el.text.rsplit("/", 1)[-1].strip()
                dim = rec.find(".//dim:dim", ns)
                if dim is None:
                    continue

                titles: list[str] = []
                authors: list[str] = []
                subjects: list[str] = []
                pub_year: int | None = None
                abstract: str | None = None
                place: str | None = None

                for f in dim.findall("dim:field", ns):
                    elem = f.attrib.get("element", "")
                    qual = f.attrib.get("qualifier", "")
                    val = (f.text or "").strip()
                    if not val:
                        continue
                    if elem == "identifier" and val.startswith("ota:") and not tcp_id:
                        tcp_id = val[4:].strip()
                    elif elem == "title" and not qual:
                        titles.append(val)
                    elif elem == "contributor" and qual == "author":
                        authors.append(val)
                    elif elem == "date" and qual == "created":
                        m = re.search(r"\b(1[4-9]\d{2})\b", val)
                        if m:
                            y = int(m.group(1))
                            if pub_year is None or y < pub_year:
                                pub_year = y
                    elif elem == "subject":
                        subjects.append(val)
                    elif elem == "description" and qual == "abstract" and not abstract:
                        abstract = val[:600]
                    elif elem == "coverage" and qual == "placeName" and not place:
                        place = val

                if tcp_id and titles:
                    records[tcp_id] = {
                        "source": label,
                        "title": titles[0],
                        "authors": authors,
                        "pub_year": pub_year,
                        "subjects": subjects[:12],
                        "abstract": abstract,
                        "place": place,
                    }

            rt_el = root.find(".//oai:resumptionToken", ns)
            token = (rt_el.text or "").strip() if rt_el is not None and rt_el.text else None
            if page % 5 == 0 or not token:
                state["records"] = records
                state["resume_set"] = set_spec if token else None
                state["resume_token"] = token
                state["resume_page"] = page if token else 0
                if not token and set_spec not in done_sets:
                    done_sets.append(set_spec)
                state["done_sets"] = done_sets
                state_path.write_text(json.dumps(state), encoding="utf-8")
                print(f"  {label}: page {page}, total harvested={len(records) - count_before:,d} (checkpointed)", flush=True)
            if not token:
                break
            time.sleep(0.5)

    cache_path.write_text(json.dumps(records, indent=2), encoding="utf-8")
    if state_path.exists():
        state_path.unlink()
    print(f"Saved {len(records):,d} TCP bibliographic records to {cache_path}", flush=True)
    return records


def merge_work_into(con: sqlite3.Connection, src_wid: str, dst_wid: str) -> None:
    """Move all expressions & manifestations from src_wid into canonical dst_wid and remove src_wid."""
    if src_wid == dst_wid:
        return
    # Ensure target expressions exist for each language moved
    for (expr_id, lang, trans, spell) in con.execute(
        "SELECT expression_id, language, translator, spelling_variant FROM expressions WHERE work_id = ?",
        (src_wid,),
    ).fetchall():
        new_expr_id = f"e:{dst_wid}:{lang}"
        con.execute(
            "INSERT OR IGNORE INTO expressions (expression_id, work_id, language, translator, spelling_variant) VALUES (?, ?, ?, ?, ?)",
            (new_expr_id, dst_wid, lang, trans, spell),
        )
        con.execute(
            "UPDATE manifestations SET work_id = ?, expression_id = ? WHERE work_id = ? AND expression_id = ?",
            (dst_wid, new_expr_id, src_wid, expr_id),
        )
    con.execute("UPDATE manifestations SET work_id = ? WHERE work_id = ?", (dst_wid, src_wid))
    # Preserve any missing pub_year / description on dst_wid
    src_row = con.execute("SELECT original_pub_year, description FROM works WHERE work_id = ?", (src_wid,)).fetchone()
    if src_row:
        con.execute(
            "UPDATE works SET original_pub_year = COALESCE(original_pub_year, ?), description = COALESCE(description, ?) WHERE work_id = ?",
            (src_row[0], src_row[1], dst_wid),
        )
    # Copy any subjects not already on dst_wid
    con.execute(
        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) SELECT ?, scheme, value FROM work_subjects WHERE work_id = ?",
        (dst_wid, src_wid),
    )
    con.execute("DELETE FROM work_agents WHERE work_id = ?", (src_wid,))
    con.execute("DELETE FROM work_subjects WHERE work_id = ?", (src_wid,))
    con.execute("DELETE FROM expressions WHERE work_id = ?", (src_wid,))
    con.execute("DELETE FROM works WHERE work_id = ?", (src_wid,))
    refresh_best_manif(con, dst_wid)


def refresh_best_manif(con: sqlite3.Connection, work_id: str) -> None:
    row = con.execute(
        """SELECT m.manifestation_id, m.quality_rank
           FROM manifestations m JOIN works w ON w.work_id = m.work_id
           WHERE m.work_id = ?
           ORDER BY m.quality_rank DESC,
                    CASE WHEN LOWER(m.language) = LOWER(COALESCE(w.primary_language, m.language)) THEN 0 ELSE 1 END ASC,
                    m.word_count DESC, m.downloads DESC, m.manifestation_id ASC
           LIMIT 1""",
        (work_id,),
    ).fetchone()
    if row:
        con.execute(
            "UPDATE works SET best_manifestation_id = ?, best_quality_rank = ? WHERE work_id = ?",
            (row[0], row[1], work_id),
        )


def pass1_backfill_tcp(con: sqlite3.Connection, tcp_meta: dict[str, dict[str, Any]]) -> None:
    print("\n[Pass 1B] Backfilling ECCO-TCP & Evans-TCP titles, authors, dates, and re-merging...", flush=True)
    # Build lookup index of non-TCP canonical works by (author_surname, norm_title / core_title)
    by_author: dict[str, list[tuple[str, str, str, int, int]]] = defaultdict(list)
    for wid, title, qrank, dls, creators in con.execute(
        """SELECT w.work_id, w.title, w.best_quality_rank, w.total_downloads,
                  COALESCE((SELECT GROUP_CONCAT(a.name, '|') FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                            WHERE wa.work_id = w.work_id AND wa.role = 'creator'), '')
           FROM works w
           WHERE w.work_id NOT LIKE 'w:ecco-tcp:%' AND w.work_id NOT LIKE 'w:evans-tcp:%'"""
    ):
        if not creators:
            continue
        nt = norm_title(title)
        ct = core_title(nt)
        is_wd = 1 if wid.startswith("wd:") else 0
        for cname in creators.split("|"):
            sn = extract_surname(cname)
            if len(sn) >= 2:
                by_author[sn].append((wid, nt, ct, is_wd, dls or 0))

    updated_manifs = 0
    updated_works = 0
    merged_works = 0

    rows = con.execute(
        """SELECT manifestation_id, work_id, source_id, source_record_id
           FROM manifestations
           WHERE source_id IN ('ecco-tcp', 'evans-tcp')"""
    ).fetchall()

    for mid, wid, src_id, srec in rows:
        tcp_id = srec.split("@", 1)[0]
        rec = tcp_meta.get(tcp_id)
        if not rec:
            # Try stripping .000 suffix or adding .000
            rec = tcp_meta.get(tcp_id.split(".")[0]) or tcp_meta.get(f"{tcp_id}.000")
        if not rec:
            continue

        disp_title = clean_display_title(rec["title"])
        con.execute("UPDATE manifestations SET title = ? WHERE manifestation_id = ?", (disp_title, mid))
        updated_manifs += 1

        is_tcp_stub = wid.startswith("w:ecco-tcp:") or wid.startswith("w:evans-tcp:")
        if not is_tcp_stub:
            # Already merged into a canonical work; fill pub_year if missing
            if rec["pub_year"]:
                con.execute(
                    "UPDATE works SET original_pub_year = COALESCE(original_pub_year, ?) WHERE work_id = ?",
                    (rec["pub_year"], wid),
                )
            continue

        # Update stub work metadata
        con.execute(
            """UPDATE works
               SET title = ?, sort_title = ?,
                   original_pub_year = COALESCE(original_pub_year, ?),
                   description = COALESCE(description, ?)
               WHERE work_id = ?""",
            (disp_title, normalize_sort_title(disp_title), rec["pub_year"], rec["abstract"], wid),
        )
        updated_works += 1

        surnames = []
        for raw_a in rec["authors"]:
            clean_name, byr, dyr = parse_author_dates(raw_a)
            aid = "tcp:agent:" + re.sub(r"[^a-z0-9]+", "_", ascii_fold(clean_name)).strip("_")[:60]
            con.execute(
                """INSERT OR IGNORE INTO agents (agent_id, name, sort_name, birth_year, death_year)
                   VALUES (?, ?, ?, ?, ?)""",
                (aid, clean_name, clean_name.lower(), byr, dyr),
            )
            con.execute(
                "INSERT OR IGNORE INTO work_agents (work_id, agent_id, role) VALUES (?, ?, 'creator')",
                (wid, aid),
            )
            sn = extract_surname(clean_name)
            if len(sn) >= 2:
                surnames.append(sn)

        for subj in rec["subjects"]:
            con.execute(
                "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'lcsh', ?)",
                (wid, subj.rstrip(".")),
            )

        # Try merging newly titled TCP work into an existing canonical work!
        nt = norm_title(rec["title"])
        ct = core_title(nt)
        best_target = None
        if len(nt) >= 4 and surnames:
            for sn in surnames:
                for cand_wid, cand_nt, cand_ct, is_wd, dls in by_author.get(sn, []):
                    score = 0
                    if cand_nt == nt:
                        score = 3
                    elif len(ct) >= 5 and cand_ct == ct:
                        score = 2
                    elif min(len(ct), len(cand_ct)) >= 10 and (ct.startswith(cand_ct) or cand_ct.startswith(ct)):
                        score = 1
                    if score:
                        key = (score, is_wd, dls, cand_wid)
                        if best_target is None or key > best_target:
                            best_target = key
        if best_target:
            merge_work_into(con, wid, best_target[3])
            merged_works += 1
        else:
            # Register this TCP work so other TCP editions of the same book merge into it!
            for sn in surnames:
                by_author[sn].append((wid, nt, ct, 0, 0))

    con.commit()
    print(
        f"  Pass 1 complete: updated_manifs={updated_manifs:,d}, updated_works={updated_works:,d}, merged_into_canonical={merged_works:,d}",
        flush=True,
    )


def pass2_clean_perseus_dates(con: sqlite3.Connection) -> None:
    print("\n[Pass 2] Clearing modern Loeb/Teubner reprint years (>= 1600) on ancient Perseus/First1KGreek works...", flush=True)
    cur = con.execute(
        """UPDATE works
           SET original_pub_year = NULL
           WHERE wikidata_qid IS NULL
             AND original_pub_year >= 1600
             AND work_id IN (
                 SELECT DISTINCT work_id FROM manifestations
                 WHERE source_id IN ('perseus-grc', 'perseus-lat', 'first1k-greek')
             )
             AND work_id NOT IN (
                 SELECT DISTINCT work_id FROM manifestations
                 WHERE source_id NOT IN ('perseus-grc', 'perseus-lat', 'first1k-greek')
             )"""
    )
    con.commit()
    print(f"  Pass 2 complete: cleared {cur.rowcount:,d} modern reprint years on ancient Greek/Latin works", flush=True)


def query_wd_sparql(sparql: str) -> list[dict[str, Any]]:
    body = urllib.parse.urlencode({"query": sparql, "format": "json"}).encode("utf-8")
    raw = fetch_with_retry(
        WD_SPARQL,
        data=body,
        headers={"Accept": "application/sparql-results+json", "Content-Type": "application/x-www-form-urlencoded"},
        retries=4,
        timeout=55,
    )
    return json.loads(raw).get("results", {}).get("bindings", [])


def parse_wd_year(val: str | None) -> int | None:
    if not val:
        return None
    m = re.match(r"^(-?\d{1,4})-", val)
    if not m:
        return None
    y = int(m.group(1))
    return y if -3000 <= y <= 1960 else None


def pass3_wikidata_enrich_tei(con: sqlite3.Connection, max_authors: int = 1200) -> None:
    print("\n[Pass 3] Enriching TEI works via Wikidata SPARQL (author VIAF/QID + top author names)...", flush=True)

    # Collect unlinked TEI works grouped by creator agent
    tei_works = con.execute(
        """SELECT DISTINCT w.work_id, w.title, w.original_pub_year, w.wikidata_qid, w.openlibrary_key,
                  a.agent_id, a.name, a.wikidata_qid, a.viaf_id
           FROM works w
           JOIN manifestations m ON m.work_id = w.work_id AND m.quality_tier = 'gold_tei'
           JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
           JOIN agents a ON a.agent_id = wa.agent_id
           WHERE w.wikidata_qid IS NULL OR w.original_pub_year IS NULL OR w.openlibrary_key IS NULL"""
    ).fetchall()

    # Map existing wd:Q... works so we can merge duplicates
    existing_wd_works: dict[str, str] = {
        q: wid for wid, q in con.execute("SELECT work_id, wikidata_qid FROM works WHERE wikidata_qid IS NOT NULL")
    }

    # Step 3A: Resolve author QIDs via VIAF IDs (e.g. ELTE-DH, Perseus, ELTeC!)
    viaf_to_agents: dict[str, list[str]] = defaultdict(list)
    known_author_qids: dict[str, str] = {}
    works_by_agent: dict[str, list[tuple[str, str, int | None, str | None, str | None]]] = defaultdict(list)
    agent_names: dict[str, str] = {}

    for wid, title, yr, wqid, olk, aid, aname, aqid, aviaf in tei_works:
        works_by_agent[aid].append((wid, title, yr, wqid, olk))
        agent_names[aid] = aname
        if aqid:
            known_author_qids[aid] = aqid
        elif aviaf:
            clean_v = re.sub(r"\D+", "", aviaf)
            if clean_v:
                viaf_to_agents[clean_v].append(aid)

    # Also match agents against already-enriched PG agents by normalized name!
    pg_name_to_qid: dict[str, str] = {}
    for aname, aqid in con.execute("SELECT name, wikidata_qid FROM agents WHERE wikidata_qid IS NOT NULL"):
        key = re.sub(r"[^a-z]+", " ", ascii_fold(aname)).strip()
        if key:
            pg_name_to_qid[key] = aqid
            # Also store reversed "first last" <-> "last first"
            if "," in aname:
                parts = [p.strip() for p in aname.split(",", 1)]
                rev = re.sub(r"[^a-z]+", " ", ascii_fold(f"{parts[1]} {parts[0]}")).strip()
                if rev:
                    pg_name_to_qid[rev] = aqid

    matched_local_agents = 0
    for aid, aname in agent_names.items():
        if aid in known_author_qids:
            continue
        key = re.sub(r"[^a-z]+", " ", ascii_fold(aname)).strip()
        q = pg_name_to_qid.get(key)
        if not q and "," in aname:
            parts = [p.strip() for p in aname.split(",", 1)]
            rev = re.sub(r"[^a-z]+", " ", ascii_fold(f"{parts[1]} {parts[0]}")).strip()
            q = pg_name_to_qid.get(rev)
        if q:
            known_author_qids[aid] = q
            con.execute("UPDATE agents SET wikidata_qid = ? WHERE agent_id = ? AND wikidata_qid IS NULL", (q, aid))
            matched_local_agents += 1

    print(f"  Matched {matched_local_agents:,d} TEI agents to existing local Wikidata author QIDs", flush=True)

    # Resolve VIAF -> Wikidata author QID in batches of 80
    viaf_list = list(viaf_to_agents.keys())
    resolved_viaf = 0
    for i in range(0, len(viaf_list), 80):
        batch = viaf_list[i:i + 80]
        vals = " ".join(f'"{v}"' for v in batch)
        q = f"SELECT ?v ?a WHERE {{ VALUES ?v {{ {vals} }} ?a wdt:P214 ?v . }}"
        try:
            for b in query_wd_sparql(q):
                v = b["v"]["value"]
                aq = b["a"]["value"].rsplit("/", 1)[-1]
                for aid in viaf_to_agents[v]:
                    known_author_qids[aid] = aq
                    con.execute("UPDATE agents SET wikidata_qid = ? WHERE agent_id = ? AND wikidata_qid IS NULL", (aq, aid))
                    resolved_viaf += 1
        except Exception as e:
            print(f"    VIAF batch error: {e}", flush=True)
        time.sleep(0.5)
    con.commit()
    print(f"  Resolved {resolved_viaf:,d} additional TEI agents via VIAF -> Wikidata P214", flush=True)

    # Group unlinked TEI works by author QID (prioritize authors with the most unlinked works)
    qid_to_works: dict[str, list[tuple[str, str, int | None, str | None, str | None]]] = defaultdict(list)
    for aid, aq in known_author_qids.items():
        qid_to_works[aq].extend(works_by_agent[aid])

    author_qids = sorted(qid_to_works.keys(), key=lambda q: len(qid_to_works[q]), reverse=True)[:max_authors]
    print(f"  Querying Wikidata P50 works for {len(author_qids):,d} Wikidata-linked TEI authors...", flush=True)

    enriched_qid = 0
    enriched_year = 0
    enriched_ol = 0
    merged_by_qid = 0

    for i in range(0, len(author_qids), 25):
        batch = author_qids[i:i + 25]
        vals = " ".join(f"wd:{q}" for q in batch)
        sparql = f"""
        SELECT ?author ?work ?lbl ?pub ?inc ?ol ?genreLabel WHERE {{
          VALUES ?author {{ {vals} }}
          ?work wdt:P50 ?author .
          ?work rdfs:label ?lbl .
          FILTER(LANG(?lbl) IN ("en", "fr", "de", "es", "it", "pt", "hu", "la", "el", "ru", "pl", "nl", "sv", "cs", "ro", "sr", "sl", "no"))
          OPTIONAL {{ ?work wdt:P577 ?pub . }}
          OPTIONAL {{ ?work wdt:P571 ?inc . }}
          OPTIONAL {{ ?work wdt:P648 ?ol . }}
          OPTIONAL {{ ?work wdt:P136 ?genre . ?genre rdfs:label ?genreLabel . FILTER(LANG(?genreLabel) = "en") }}
        }}
        """
        try:
            rows = query_wd_sparql(sparql)
        except Exception as e:
            print(f"    P50 batch {i} failed: {e}", flush=True)
            time.sleep(2.0)
            continue

        # Aggregate per (author_qid, norm_label) -> work metadata
        by_author_title: dict[str, dict[str, dict[str, Any]]] = defaultdict(dict)
        work_data: dict[str, dict[str, Any]] = {}
        for r in rows:
            aq = r["author"]["value"].rsplit("/", 1)[-1]
            wq = r["work"]["value"].rsplit("/", 1)[-1]
            lbl = r["lbl"]["value"]
            wd = work_data.setdefault(wq, {"qid": wq, "years": [], "ol": None, "genres": set()})
            for k in ("pub", "inc"):
                if k in r:
                    y = parse_wd_year(r[k]["value"])
                    if y is not None:
                        wd["years"].append(y)
            if "ol" in r and not wd["ol"]:
                ol_raw = r["ol"]["value"].strip()
                if ol_raw.endswith("W"):
                    wd["ol"] = f"/works/{ol_raw}" if not ol_raw.startswith("/") else ol_raw
            if "genreLabel" in r:
                wd["genres"].add(r["genreLabel"]["value"])
            nt = norm_title(lbl)
            if len(nt) >= 3:
                by_author_title[aq][nt] = wd
                ct = core_title(nt)
                if len(ct) >= 4:
                    by_author_title[aq].setdefault(ct, wd)

        for aq in batch:
            tmap = by_author_title.get(aq)
            if not tmap:
                continue
            for wid, title, cur_yr, cur_qid, cur_ol in qid_to_works[aq]:
                # Check work still exists (might have been merged earlier in loop)
                still = con.execute("SELECT original_pub_year, wikidata_qid, openlibrary_key FROM works WHERE work_id = ?", (wid,)).fetchone()
                if not still:
                    continue
                cur_yr, cur_qid, cur_ol = still
                nt = norm_title(title)
                ct = core_title(nt)
                wd = tmap.get(nt) or tmap.get(ct)
                if not wd:
                    continue
                wq = wd["qid"]
                wd_year = min(wd["years"]) if wd["years"] else None
                wd_ol = wd["ol"]

                # If another work already owns this Wikidata QID, MERGE into it!
                if wq in existing_wd_works and existing_wd_works[wq] != wid:
                    target_wid = existing_wd_works[wq]
                    # Verify target still exists
                    if con.execute("SELECT 1 FROM works WHERE work_id = ?", (target_wid,)).fetchone():
                        merge_work_into(con, wid, target_wid)
                        merged_by_qid += 1
                        if wd_year is not None:
                            con.execute(
                                "UPDATE works SET original_pub_year = COALESCE(original_pub_year, ?) WHERE work_id = ?",
                                (wd_year, target_wid),
                            )
                        if wd_ol:
                            con.execute(
                                "UPDATE works SET openlibrary_key = COALESCE(openlibrary_key, ?) WHERE work_id = ?",
                                (wd_ol, target_wid),
                            )
                        continue

                if cur_qid is None:
                    con.execute("UPDATE works SET wikidata_qid = ? WHERE work_id = ?", (wq, wid))
                    existing_wd_works[wq] = wid
                    enriched_qid += 1
                if cur_yr is None and wd_year is not None:
                    con.execute("UPDATE works SET original_pub_year = ? WHERE work_id = ?", (wd_year, wid))
                    enriched_year += 1
                if cur_ol is None and wd_ol:
                    con.execute("UPDATE works SET openlibrary_key = ? WHERE work_id = ?", (wd_ol, wid))
                    enriched_ol += 1
                for g in wd["genres"]:
                    con.execute(
                        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'genre', ?)",
                        (wid, g),
                    )

        if (i // 25) % 10 == 0:
            con.commit()
            print(
                f"  SPARQL progress: {min(i + 25, len(author_qids))}/{len(author_qids)} authors | +qid={enriched_qid:,d} +year={enriched_year:,d} +ol={enriched_ol:,d} merged={merged_by_qid:,d}",
                flush=True,
            )
        time.sleep(0.6)

    con.commit()
    print(
        f"  Pass 3 complete: +wikidata_qid={enriched_qid:,d}, +pub_year={enriched_year:,d}, +openlibrary={enriched_ol:,d}, merged_by_qid={merged_by_qid:,d}",
        flush=True,
    )


def main() -> None:
    ap = argparse.ArgumentParser(description="Enrich TEI works (TCP OAI-PMH + Perseus date cleanup + Wikidata P50)")
    ap.add_argument("--meta-db", type=Path, required=True)
    ap.add_argument("--tcp-cache", type=Path, default=Path("/tmp/tcp_oai_dim.json"))
    ap.add_argument("--max-authors", type=int, default=1500)
    ap.add_argument("--skip-tcp", action="store_true")
    ap.add_argument("--skip-perseus", action="store_true")
    ap.add_argument("--skip-wikidata", action="store_true")
    args = ap.parse_args()

    con = sqlite3.connect(str(args.meta_db))
    con.execute("PRAGMA journal_mode = WAL")
    con.execute("PRAGMA synchronous = NORMAL")

    if not args.skip_tcp:
        tcp_meta = harvest_llds_tcp(args.tcp_cache)
        pass1_backfill_tcp(con, tcp_meta)

    if not args.skip_perseus:
        pass2_clean_perseus_dates(con)

    if not args.skip_wikidata:
        pass3_wikidata_enrich_tei(con, max_authors=args.max_authors)

    con.execute("PRAGMA wal_checkpoint(TRUNCATE)")
    con.close()
    print("\nALL ENRICHMENT PASSES COMPLETE!", flush=True)


if __name__ == "__main__":
    main()
