#!/usr/bin/env python3
"""Enrich Corpus-DB works with missing Wikidata QIDs and original publication years using:

  1. Wikidata SPARQL Author->Works reverse lookup (`?work wdt:P50 ?author`) for all authors
     already linked via `agents.wikidata_qid`.
  2. Wikipedia `Category:Bibliographies_by_writer` (and subcategories) via the MediaWiki API,
     extracting `(title, year, wikilink)` entries with full page URL provenance and resolving
     linked Wikipedia articles to Wikidata QIDs.

Every enriched fact records explicit provenance (`source_type`, `source_url`, `confidence`)
in an NDJSON log (`corpora/enrichment/bibliography-enrichment-v3.ndjson`) and writes a
`pub_year_source` subject tag when applied to SQLite so provenance is always inspectable.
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

UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) bibliography-enricher"
WIKIDATA_SPARQL = "https://query.wikidata.org/sparql"
WIKIPEDIA_API = "https://en.wikipedia.org/w/api.php"


def norm_title(s: str) -> str:
    """Normalize a work title for strict exact matching within a known author's oeuvre."""
    s = unicodedata.normalize("NFKD", s)
    s = "".join(ch for ch in s if not unicodedata.combining(ch))
    s = s.lower()
    # Strip trailing parenthetical disambiguators like "(novel)" or "(play)"
    s = re.sub(r"\s*\([^)]*\)\s*$", "", s)
    # Strip subtitles after colon/semicolon only in secondary key, keep primary clean
    s = re.sub(r"['’`\"“”]", "", s)
    s = re.sub(r"[^a-z0-9]+", " ", s).strip()
    s = re.sub(r"^(the|a|an|le|la|les|l|der|die|das|el|il)\s+", "", s)
    return s


def norm_title_main(s: str) -> str:
    """Normalized main title before subtitle separator (`:` or `;` or `—`)."""
    head = re.split(r"[:;—–]", s, maxsplit=1)[0]
    return norm_title(head)


def norm_title_no_author(s: str, author_name: str) -> str:
    """Strip trailing 'by <Author>' / 'of <Author>' attributions before normalizing."""
    sn = norm_author_name(author_name).split()
    surname = sn[-1] if sn else ""
    if surname and len(surname) >= 4:
        s = re.sub(
            rf"\s+(?:by|of)\s+(?:the\s+)?(?:[A-Za-zÀ-ÿ.]+\s+){{0,3}}{re.escape(surname)}\b.*$",
            "",
            s,
            flags=re.IGNORECASE,
        )
    return norm_title_main(s)


def norm_author_name(s: str) -> str:
    s = unicodedata.normalize("NFKD", s)
    s = "".join(ch for ch in s if not unicodedata.combining(ch))
    s = s.lower()
    if "," in s:
        parts = [p.strip() for p in s.split(",", 1)]
        s = f"{parts[1]} {parts[0]}"
    s = re.sub(r"\([^)]*\)", "", s)
    s = re.sub(r"\b(sir|lord|lady|dr|mrs|mr|miss|rev|st|jr|sr|baron|count)\b\.?", "", s)
    s = re.sub(r"[^a-z]+", " ", s).strip()
    return s


def valid_year_for_author(year: int | None, birth: int | None, death: int | None) -> bool:
    if year is None or year < -3000 or year > 1950:
        return False
    if birth is not None and year < birth + 10:
        return False
    if death is not None and year > death + 50:
        return False
    return True


def http_get_json(url: str, retries: int = 4) -> dict[str, Any]:
    for attempt in range(retries):
        req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept": "application/json"})
        try:
            with urllib.request.urlopen(req, timeout=30) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except Exception as e:
            wait = 2.0 * (attempt + 1)
            if attempt == retries - 1:
                raise
            print(f"  retry {attempt+1} after {e} (sleep {wait}s)", file=sys.stderr, flush=True)
            time.sleep(wait)
    return {}


def parse_wd_year(val: str | None) -> int | None:
    if not val:
        return None
    m = re.match(r"^([+-]?\d{1,5})-", val)
    if not m:
        return None
    try:
        return int(m.group(1))
    except ValueError:
        return None


def run_wikidata_author_works(
    con: sqlite3.Connection,
    out_path: Path,
    max_authors: int,
    batch_size: int = 45,
) -> int:
    """Query Wikidata SPARQL for all works of authors already linked by `agents.wikidata_qid`."""
    # Load target works grouped by author QID
    rows = con.execute(
        """
        SELECT a.wikidata_qid, a.name, a.birth_year, a.death_year,
               w.work_id, w.title, w.original_pub_year, w.wikidata_qid, w.total_downloads
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        WHERE a.wikidata_qid IS NOT NULL
          AND (w.wikidata_qid IS NULL OR w.original_pub_year IS NULL)
        ORDER BY w.total_downloads DESC
        """
    ).fetchall()

    by_author: dict[str, dict[str, Any]] = {}
    for aq, aname, by, dy, wid, title, py, wq, dl in rows:
        info = by_author.setdefault(
            aq, {"name": aname, "birth": by, "death": dy, "downloads": 0, "works": []}
        )
        info["downloads"] += dl or 0
        info["works"].append(
            {
                "work_id": wid,
                "title": title,
                "pub_year": py,
                "wikidata_qid": wq,
                "norm": norm_title(title),
                "norm_main": norm_title_main(title),
                "norm_no_author": norm_title_no_author(title, aname),
            }
        )

    # Sort authors by total downloads descending so major authors (Collins, Dickens, Trollope, etc.) run first
    author_qids = sorted(by_author.keys(), key=lambda q: by_author[q]["downloads"], reverse=True)
    if max_authors > 0:
        author_qids = author_qids[:max_authors]

    # Resume support: skip already processed author QIDs
    seen_authors: set[str] = set()
    if out_path.exists():
        with open(out_path, encoding="utf-8") as f:
            for line in f:
                try:
                    rec = json.loads(line)
                    if rec.get("pass") == "wikidata_author_works_done":
                        seen_authors.update(rec.get("author_qids", []))
                except Exception:
                    pass

    pending = [q for q in author_qids if q not in seen_authors]
    print(
        f"[Pass 1: Wikidata Author->Works] {len(pending):,d} pending authors ({len(seen_authors):,d} already done)",
        flush=True,
    )

    matched_total = 0
    out_path.parent.mkdir(parents=True, exist_ok=True)
    with open(out_path, "a", encoding="utf-8") as out_f:
        for i in range(0, len(pending), batch_size):
            batch = pending[i : i + batch_size]
            values = " ".join(f"wd:{q}" for q in batch)
            sparql = f"""
SELECT ?author ?work ?label ?alt ?pub ?inc WHERE {{
  VALUES ?author {{ {values} }}
  ?work wdt:P50 ?author .
  FILTER NOT EXISTS {{ ?work wdt:P31 wd:Q3331189 }}
  ?work rdfs:label ?label . FILTER(LANG(?label) IN ("en", "fr", "de", "es", "it", "pt", "nl", "fi", "sv", "pl", "ru", "hu", "la", "el"))
  OPTIONAL {{ ?work skos:altLabel ?alt . FILTER(LANG(?alt) IN ("en", "fr", "de", "es", "it", "pt", "nl", "fi")) }}
  OPTIONAL {{ ?work wdt:P577 ?pub }}
  OPTIONAL {{ ?work wdt:P571 ?inc }}
}}
"""
            url = WIKIDATA_SPARQL + "?format=json&query=" + urllib.parse.quote(sparql)
            try:
                data = http_get_json(url)
            except Exception as e:
                print(f"  SPARQL batch {i} failed: {e}", file=sys.stderr, flush=True)
                time.sleep(3)
                continue

            # Index Wikidata works per author by normalized title
            wd_by_author: dict[str, dict[str, dict[str, Any]]] = {}
            for b in data.get("results", {}).get("bindings", []):
                aq = b["author"]["value"].split("/")[-1]
                wq = b["work"]["value"].split("/")[-1]
                lbl = b["label"]["value"]
                alt = b.get("alt", {}).get("value")
                pub = parse_wd_year(b.get("pub", {}).get("value"))
                inc = parse_wd_year(b.get("inc", {}).get("value"))
                entry = wd_by_author.setdefault(aq, {}).setdefault(
                    wq, {"qid": wq, "label": lbl, "titles": set(), "pubs": set(), "incs": set()}
                )
                entry["titles"].add(lbl)
                if alt:
                    entry["titles"].add(alt)
                if pub is not None:
                    entry["pubs"].add(pub)
                if inc is not None:
                    entry["incs"].add(inc)

            batch_matches = 0
            for aq in batch:
                ainfo = by_author[aq]
                wd_works = wd_by_author.get(aq, {})
                if not wd_works:
                    continue
                title_idx: dict[str, list[dict[str, Any]]] = {}
                for witem in wd_works.values():
                    for t in witem["titles"]:
                        nt = norm_title(t)
                        if len(nt) >= 3:
                            title_idx.setdefault(nt, []).append(witem)

                for w in ainfo["works"]:
                    cands = (
                        title_idx.get(w["norm"])
                        or (title_idx.get(w["norm_main"]) if len(w["norm_main"]) >= 5 else None)
                        or (
                            title_idx.get(w["norm_no_author"])
                            if len(w["norm_no_author"]) >= 5
                            else None
                        )
                    )
                    if not cands:
                        continue
                    # Pick unambiguous or earliest-dated canonical candidate
                    uniq = {c["qid"]: c for c in cands}
                    if len(uniq) > 2:
                        continue
                    best = sorted(
                        uniq.values(),
                        key=lambda c: (
                            0 if norm_title(c["label"]) == w["norm"] else 1,
                            min(c["pubs"] | c["incs"]) if (c["pubs"] | c["incs"]) else 9999,
                            int(c["qid"][1:]) if c["qid"][1:].isdigit() else 999999999,
                        ),
                    )[0]

                    valid_pubs = [
                        y
                        for y in best["pubs"]
                        if valid_year_for_author(y, ainfo["birth"], ainfo["death"])
                    ]
                    valid_incs = [
                        y
                        for y in best["incs"]
                        if valid_year_for_author(y, ainfo["birth"], ainfo["death"])
                    ]
                    chosen_year = None
                    year_prop = None
                    if valid_pubs:
                        chosen_year = min(valid_pubs)
                        year_prop = "P577"
                    elif valid_incs:
                        chosen_year = min(valid_incs)
                        year_prop = "P571"

                    if w["wikidata_qid"] is None or (w["pub_year"] is None and chosen_year is not None):
                        rec = {
                            "pass": "wikidata_author_works",
                            "work_id": w["work_id"],
                            "author_qid": aq,
                            "author_name": ainfo["name"],
                            "matched_qid": best["qid"],
                            "matched_label": best["label"],
                            "pub_year": chosen_year,
                            "pub_year_prop": year_prop,
                            "source_type": f"wikidata_author_works:{year_prop or 'qid'}",
                            "source_url": f"https://www.wikidata.org/wiki/{best['qid']}",
                        }
                        out_f.write(json.dumps(rec, ensure_ascii=False) + "\n")
                        batch_matches += 1
                        matched_total += 1

            out_f.write(
                json.dumps({"pass": "wikidata_author_works_done", "author_qids": batch}) + "\n"
            )
            out_f.flush()
            if (i // batch_size) % 10 == 0 or i + batch_size >= len(pending):
                print(
                    f"  batch {i+len(batch):,d}/{len(pending):,d} authors | +{batch_matches} matches (total {matched_total:,d})",
                    flush=True,
                )
            time.sleep(0.45)

    return matched_total


def fetch_category_bibliography_pages(max_depth: int = 3) -> list[str]:
    """Recursively list all Wikipedia bibliography pages under Category:Bibliographies_by_writer
    (including nationality/genre subcategories down to depth 3) and related lists-of-works categories."""
    pages: set[str] = set()
    visited_cats: set[str] = set()
    queue: list[tuple[str, int]] = [
        ("Category:Bibliographies_by_writer", 0),
        ("Category:Lists_of_books_by_author", 0),
        ("Category:Lists_of_short_stories_by_author", 0),
    ]

    while queue:
        cat, depth = queue.pop(0)
        if cat in visited_cats:
            continue
        visited_cats.add(cat)
        cmcontinue = None
        while True:
            params = {
                "action": "query",
                "list": "categorymembers",
                "cmtitle": cat,
                "cmlimit": "500",
                "cmtype": "page|subcat" if depth < max_depth else "page",
                "format": "json",
            }
            if cmcontinue:
                params["cmcontinue"] = cmcontinue
            url = WIKIPEDIA_API + "?" + urllib.parse.urlencode(params)
            try:
                data = http_get_json(url)
            except Exception:
                break
            for m in data.get("query", {}).get("categorymembers", []):
                ns = m.get("ns")
                title = m.get("title", "")
                if ns == 0:
                    pages.add(title)
                elif ns == 14 and depth < max_depth:
                    tl = title.lower()
                    if any(k in tl for k in ("bibliograph", "works by", "books by", "stories by", "poems by")):
                        queue.append((title, depth + 1))
            cmcontinue = data.get("continue", {}).get("cmcontinue")
            if not cmcontinue:
                break
            time.sleep(0.08)

    return sorted(pages)


def author_from_bib_title(page_title: str) -> str | None:
    """Extract author name from Wikipedia bibliography & list-of-works page titles."""
    patterns = [
        r"^(.+?)\s+bibliography$",
        r"^(?:Bibliography|Works|Publications)\s+(?:of|by)\s+(.+)$",
        r"^List of (?:the )?(?:published |complete |dramatic |literary |poetic |fictional )?(?:works|books|novels|short stories|stories|poems|plays|writings|essays|publications)\s+(?:of|by)\s+(.+)$",
        r"^List of (.+?)\s+(?:dramatic |literary |poetic |complete )?(?:works|books|novels|short stories|poems|plays|writings)$",
    ]
    for pat in patterns:
        m = re.match(pat, page_title, flags=re.IGNORECASE)
        if m:
            return m.group(1).strip()
    return None


def strip_wiki_markup_to_plain(text: str) -> str:
    """Clean wiki markup, footnotes, external links, and formatting from a bibliography cell or item."""
    s = re.sub(r"<ref[^>]*>.*?</ref>", "", text, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<ref[^/]*/>", "", s, flags=re.IGNORECASE)
    s = re.sub(r"<!--.*?-->", "", s, flags=re.DOTALL)
    # Strip footnote/note templates like {{refn|...}}, {{efn|...}}, {{sfn|...}}, {{r|...}}
    s = re.sub(r"\{\{\s*(?:refn|efn|sfn|r|citation needed|cn|note|rp)\b[^{}]*\}\}", "", s, flags=re.IGNORECASE)
    # Replace [[Target|Display]] -> Display, [[Target]] -> Target
    s = re.sub(r"\[\[[^\]|]+\|([^\]]+)\]\]", r"\1", s)
    s = re.sub(r"\[\[([^\]]+)\]\]", r"\1", s)
    # Replace external link [https://... Label] -> Label
    s = re.sub(r"\[https?://\S+\s+([^\]]+)\]", r"\1", s)
    s = re.sub(r"\[https?://\S+\]", "", s)
    # Strip bold/italic quotes
    s = s.replace("'''", "").replace("''", "")
    s = re.sub(r"<[^>]+>", " ", s)
    s = re.sub(r"\s+", " ", s).strip()
    return s


def parse_cite_book_entry(line: str, author_surname: str = "") -> tuple[str, int, str | None] | None:
    """Extract (title, year, optional_wikilink) from a `{{cite book |title=... |date=...}}` template."""
    m = re.search(r"\{\{\s*cite\s+book\b([^}]*)\}\}", line, flags=re.IGNORECASE | re.DOTALL)
    if not m:
        return None
    body = m.group(1)
    # Parse pipe-separated key=value fields
    fields: dict[str, str] = {}
    for part in body.split("|"):
        if "=" in part:
            k, v = part.split("=", 1)
            fields[k.strip().lower()] = v.strip()
    title_raw = fields.get("title") or fields.get("chapter")
    date_raw = fields.get("orig-year") or fields.get("origyear") or fields.get("orig-date") or fields.get("date") or fields.get("year")
    if not title_raw or not date_raw:
        return None
    # Guard against secondary biographical works by another author
    if author_surname:
        author_field = " ".join(
            fields.get(k, "") for k in ("last", "last1", "author", "author1")
        ).lower()
        if author_field.strip() and author_surname.lower() not in norm_author_name(author_field):
            return None
    ym = re.search(r"\b(1[4-9]\d{2})\b", date_raw)
    if not ym:
        return None
    yr = int(ym.group(1))
    if yr > 1950:
        return None
    link_raw = fields.get("title-link") or fields.get("titlelink")
    title = strip_wiki_markup_to_plain(title_raw).strip(" \"'.,;:")
    if len(title) < 3:
        return None
    return (title, yr, link_raw.strip() if link_raw else None)


def parse_bibliography_wikitext(
    wikitext: str, author_surname: str = ""
) -> list[tuple[str, int, str | None]]:
    """Extract (title, year, optional_wikilink_target) entries from Wikipedia bibliography
    wikitables (with header-aware & plain-text cell parsing), bullet lists (`*`),
    numbered lists (`#`), and `{{cite book}}` catalogue entries."""
    entries: list[tuple[str, int, str | None]] = []

    def extract_title(text: str, allow_plain: bool = False) -> tuple[str, str | None] | None:
        # Unwrap external links like [https://archive.org/... ''The Young Fur Traders'']
        unwrapped = re.sub(r"\[https?://\S+\s+([^\]]+)\]", r"\1", text)
        # Prefer italicized wikilink: ''[[Target|Display]]'' or ''[[Target]]''
        m = re.search(r"''\[\[([^\]|#]+)(?:#[^\]|]*)?(?:\|([^\]]+))?\]\]''", unwrapped)
        if m:
            return (m.group(2) or m.group(1)).strip(), m.group(1).strip()
        # Italicized plain title: ''The New Magdalen''
        m = re.search(r"''([^'\[\]{}|]{3,140})''", unwrapped)
        if m:
            return m.group(1).strip(), None
        # Quoted wikilink: "[[Target|Display]]"
        m = re.search(r"\"\[\[([^\]|#]+)(?:#[^\]|]*)?(?:\|([^\]]+))?\]\]\"", unwrapped)
        if m:
            return (m.group(2) or m.group(1)).strip(), m.group(1).strip()
        # Plain quoted title: "Title"
        m = re.search(r"\"([^\"\[\]{}|]{3,140})\"", unwrapped)
        if m:
            return m.group(1).strip(), None
        # Bare wikilink: [[Target|Display]]
        m = re.search(r"\[\[([^\]|#]+)(?:#[^\]|]*)?(?:\|([^\]]+))?\]\]", unwrapped)
        if m:
            target = m.group(1).strip()
            if not target.lower().startswith(("file:", "image:", "category:")):
                return (m.group(2) or m.group(1)).strip(), target
        if allow_plain:
            plain = strip_wiki_markup_to_plain(unwrapped)
            # Strip trailing volume annotations (", Volumes I, II and III", "(3 vols)")
            plain = re.sub(r",?\s*(?:volumes?|vols?\.?)\s+[0-9ivxlcdm,\s&and]+$", "", plain, flags=re.IGNORECASE)
            plain = plain.strip(" *#•–—-:;,.")
            # Must look like a title (not a bare number, year, or yes/no marker)
            if len(plain) >= 3 and len(plain) <= 160 and not re.fullmatch(r"[\d\s\-–?.,]+|yes|no|n/a", plain, re.I):
                return plain, None
        return None

    # 1. Parse multi-line wikitable rows split by `|-` (with header-column detection!)
    for table in re.findall(r"\{\|.*?\|\}", wikitext, flags=re.DOTALL):
        blocks = re.split(r"\n\|-[^\n]*", table)
        # Detect header columns from block[0] (and block[1] if headers follow first `|-`)
        title_col: int | None = None
        year_col: int | None = None
        for hdr_block in blocks[:2]:
            hdr_cells: list[str] = []
            for raw_line in hdr_block.splitlines():
                ls = raw_line.strip()
                if ls.startswith("!"):
                    ls = ls[1:]
                    for part in ls.split("!!"):
                        if "|" in part and "[[" not in part.split("|", 1)[0]:
                            part = part.split("|", 1)[1]
                        hdr_cells.append(strip_wiki_markup_to_plain(part).lower())
            if hdr_cells:
                for idx, h in enumerate(hdr_cells):
                    if title_col is None and any(k in h for k in ("title", "work", "book", "novel", "story", "play", "name")):
                        title_col = idx
                    elif year_col is None and any(k in h for k in ("year", "date", "published", "publication", "first pub")):
                        year_col = idx
                if title_col is not None or year_col is not None:
                    break

        for row_block in blocks[1:]:
            cells: list[str] = []
            for raw_line in row_block.splitlines():
                ls = raw_line.strip()
                if not ls or ls.startswith("!") or ls.startswith("|}") or ls.startswith("|+"):
                    continue
                if ls.startswith("|"):
                    ls = ls[1:]
                for part in ls.split("||"):
                    # Strip leading cell attributes like `style="..." | ` or `align="left" | `
                    if "|" in part and "[[" not in part.split("|", 1)[0] and "{{" not in part.split("|", 1)[0]:
                        part = part.split("|", 1)[1]
                    cells.append(part.strip())
            if len(cells) < 2:
                continue

            # Extract year (prefer detected year_col, else search first 5 cells)
            year: int | None = None
            year_idx = -1
            year_search_order = (
                [year_col] + [idx for idx in range(min(5, len(cells))) if idx != year_col]
                if year_col is not None and year_col < len(cells)
                else list(range(min(5, len(cells))))
            )
            for idx in year_search_order:
                clean_c = strip_wiki_markup_to_plain(cells[idx])
                ym = re.search(r"\b(1[4-9]\d{2})\b", clean_c)
                if ym and int(ym.group(1)) <= 1950:
                    year = int(ym.group(1))
                    year_idx = idx
                    break
            if year is None:
                continue

            # Extract title (prefer detected title_col with plain-text fallback!)
            if title_col is not None and title_col < len(cells) and title_col != year_idx:
                t = extract_title(cells[title_col], allow_plain=True)
                if t:
                    entries.append((t[0], year, t[1]))
                    continue

            for idx, c in enumerate(cells[:4]):
                if idx == year_idx:
                    continue
                clean_c = re.sub(r"<ref[^>]*>.*?</ref>", "", c, flags=re.DOTALL)
                t = extract_title(clean_c, allow_plain=False)
                if t:
                    entries.append((t[0], year, t[1]))
                    break

    # 2. Parse bullet lists (`* ...`), numbered lists (`# ...`), and indented `{{cite book}}` items
    for line in wikitext.splitlines():
        s = line.strip()
        if not s:
            continue
        if "{{cite book" in s.lower():
            cb = parse_cite_book_entry(s, author_surname=author_surname)
            if cb:
                entries.append(cb)
                continue
        if not s.startswith(("*", "#")):
            continue
        clean_s = re.sub(r"<ref[^>]*>.*?</ref>", "", s, flags=re.DOTALL)
        clean_s = re.sub(r"\{\{\s*(?:refn|efn|sfn|r)\b[^{}]*\}\}", "", clean_s, flags=re.IGNORECASE)
        # Strip <br> notes after the main list item so note years don't pollute
        head = re.split(r"<br\s*/?>", clean_s, maxsplit=1, flags=re.IGNORECASE)[0]
        ym = re.search(r"\b(1[4-9]\d{2})\b", head)
        if not ym:
            continue
        year = int(ym.group(1))
        if year > 1950:
            continue
        t = extract_title(head, allow_plain=False)
        if t:
            entries.append((t[0], year, t[1]))
            continue
        # Plain-text list item fallback (e.g. Kingston: "* The Circassian Chief: A Romance of Russia. 3 vol. London: Bentley, 1843.")
        body_plain = strip_wiki_markup_to_plain(head.lstrip("*#: "))
        # Strip leading year if year-first ("1851: Peter the Whaler")
        body_plain = re.sub(r"^1[4-9]\d{2}\s*[:–—-]\s*", "", body_plain)
        # Take title up to first bibliographic delimiter (". ", " (", ", 18", " — ", " – ")
        m_plain = re.split(r"\.\s+(?=\d|London|New York|Boston|Edinburgh|Paris|Published|First|In\b)|\s*\(|\s*,\s*1[4-9]\d{2}\b|\s+[–—-]\s+", body_plain, maxsplit=1)
        cand_title = m_plain[0].strip(" .,:;\"'")
        if 3 <= len(cand_title) <= 140 and not re.search(r"\b(?:isbn|oclc|pp\.|edited by|biography of)\b", cand_title, re.I):
            entries.append((cand_title, year, None))

    return entries


def resolve_wp_titles_to_qids(titles: list[str]) -> dict[str, str]:
    """Batch-resolve Wikipedia article titles to Wikidata QIDs via MediaWiki `pageprops`."""
    resolved: dict[str, str] = {}
    unique = sorted(set(titles))
    for i in range(0, len(unique), 50):
        chunk = unique[i : i + 50]
        params = {
            "action": "query",
            "titles": "|".join(chunk),
            "redirects": "1",
            "prop": "pageprops",
            "ppprop": "wikibase_item",
            "format": "json",
        }
        url = WIKIPEDIA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        q = data.get("query", {})
        norm_map = {x["from"]: x["to"] for x in q.get("normalized", [])}
        redir_map = {x["from"]: x["to"] for x in q.get("redirects", [])}
        page_qids = {}
        for p in q.get("pages", {}).values():
            qid = p.get("pageprops", {}).get("wikibase_item")
            if qid:
                page_qids[p["title"]] = qid
        for orig in chunk:
            cur = norm_map.get(orig, orig)
            cur = redir_map.get(cur, cur)
            if cur in page_qids:
                resolved[orig] = page_qids[cur]
        time.sleep(0.15)
    return resolved


def run_wikipedia_bibliographies(con: sqlite3.Connection, out_path: Path) -> int:
    """Fetch Category:Bibliographies_by_writer pages matching Corpus-DB authors and parse dates/QIDs."""
    print("[Pass 2: Wikipedia Category:Bibliographies_by_writer (depth 4)] Discovering bibliography pages...", flush=True)
    pages = fetch_category_bibliography_pages(max_depth=4)
    print(f"  Discovered {len(pages):,d} Wikipedia bibliography pages", flush=True)

    # Index Corpus-DB authors by normalized name
    author_works: dict[str, list[dict[str, Any]]] = {}
    author_meta: dict[str, tuple[str, int | None, int | None]] = {}
    for aid, aname, by, dy, wid, title, py, wq in con.execute(
        """
        SELECT a.agent_id, a.name, a.birth_year, a.death_year,
               w.work_id, w.title, w.original_pub_year, w.wikidata_qid
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        WHERE w.original_pub_year IS NULL OR w.wikidata_qid IS NULL
        """
    ).fetchall():
        na = norm_author_name(aname)
        if not na:
            continue
        author_meta[na] = (aname, by, dy)
        author_works.setdefault(na, []).append(
            {
                "work_id": wid,
                "title": title,
                "pub_year": py,
                "wikidata_qid": wq,
                "norm": norm_title(title),
                "norm_main": norm_title_main(title),
                "norm_no_author": norm_title_no_author(title, aname),
            }
        )

    matched_pages: list[tuple[str, str]] = []
    for ptitle in pages:
        aname = author_from_bib_title(ptitle)
        if not aname:
            continue
        na = norm_author_name(aname)
        if na in author_works:
            matched_pages.append((ptitle, na))

    print(f"  Matched {len(matched_pages):,d} bibliography pages to Corpus-DB authors!", flush=True)

    # Fetch wikitext in batches of 25 pages
    raw_matches: list[dict[str, Any]] = []
    wikilinks_to_resolve: list[str] = []

    for i in range(0, len(matched_pages), 25):
        batch = matched_pages[i : i + 25]
        title_to_na = {pt: na for pt, na in batch}
        params = {
            "action": "query",
            "titles": "|".join(pt for pt, _ in batch),
            "prop": "revisions",
            "rvprop": "content",
            "rvslots": "main",
            "format": "json",
            "formatversion": "2",
        }
        url = WIKIPEDIA_API + "?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception as e:
            print(f"  Wikipedia batch {i} failed: {e}", file=sys.stderr, flush=True)
            continue

        for p in data.get("query", {}).get("pages", []):
            ptitle = p.get("title", "")
            na = title_to_na.get(ptitle)
            if not na:
                continue
            revs = p.get("revisions", [])
            if not revs:
                continue
            wt = revs[0].get("slots", {}).get("main", {}).get("content", "")
            entries = parse_bibliography_wikitext(wt)
            if not entries:
                continue

            aname, by, dy = author_meta[na]
            by_norm: dict[str, tuple[int, str | None, str]] = {}
            for disp, yr, link in entries:
                if not valid_year_for_author(yr, by, dy):
                    continue
                nt = norm_title(disp)
                if len(nt) < 3:
                    continue
                # Keep earliest valid year if listed multiple times
                if nt not in by_norm or yr < by_norm[nt][0]:
                    by_norm[nt] = (yr, link, disp)

            page_url = "https://en.wikipedia.org/wiki/" + urllib.parse.quote(ptitle.replace(" ", "_"))
            for w in author_works[na]:
                hit = by_norm.get(w["norm"]) or (
                    by_norm.get(w["norm_main"]) if len(w["norm_main"]) >= 5 else None
                )
                if not hit:
                    continue
                yr, link, disp = hit
                if w["pub_year"] is None or (w["wikidata_qid"] is None and link):
                    if link:
                        wikilinks_to_resolve.append(link)
                    raw_matches.append(
                        {
                            "pass": "wikipedia_bibliography",
                            "work_id": w["work_id"],
                            "author_name": aname,
                            "matched_title": disp,
                            "wikilink": link,
                            "pub_year": yr,
                            "source_type": "wikipedia_bibliography",
                            "source_url": page_url,
                        }
                    )
        time.sleep(0.2)

    print(
        f"  Parsed {len(raw_matches):,d} candidate work matches; resolving {len(set(wikilinks_to_resolve)):,d} Wikipedia links to Wikidata QIDs...",
        flush=True,
    )
    qid_map = resolve_wp_titles_to_qids(wikilinks_to_resolve)

    with open(out_path, "a", encoding="utf-8") as out_f:
        for rec in raw_matches:
            link = rec.pop("wikilink", None)
            rec["matched_qid"] = qid_map.get(link) if link else None
            out_f.write(json.dumps(rec, ensure_ascii=False) + "\n")

    print(
        f"  Wikipedia bibliographies complete: {len(raw_matches):,d} work enrichments ({sum(1 for r in raw_matches if r['matched_qid']):,d} with QIDs)",
        flush=True,
    )
    return len(raw_matches)


def extract_bibliography_sections(wikitext: str) -> str:
    """Extract only `== Works ==` / `== Bibliography ==` / `== List of titles ==` / `== Catalogue ==`
    sections from an author's main Wikipedia biography article, ignoring secondary `=== Bibliography ===`
    subsections nested under `== References ==` or `== Further reading ==`."""
    lines = wikitext.splitlines()
    out: list[str] = []
    in_bib = False
    bib_level = 2
    in_skip = False
    skip_level = 2
    keep_kw = (
        "bibliograph",
        "works",
        "novels",
        "publications",
        "short stories",
        "stories",
        "poems",
        "poetry",
        "plays",
        "writings",
        "fiction",
        "nonfiction",
        "non-fiction",
        "books",
        "list of titles",
        "titles",
        "catalogue",
        "catalog",
    )
    skip_kw = (
        "references",
        "external links",
        "see also",
        "further reading",
        "notes",
        "sources",
        "adaptations",
        "filmography",
        "biography",
        "early life",
        "personal life",
        "legacy",
        "honors",
        "awards",
        "criticism",
        "style",
        "themes",
        "about ",
        "secondary ",
    )

    for line in lines:
        m = re.match(r"^(={2,4})\s*([^=]+?)\s*\1\s*$", line)
        if m:
            lvl = len(m.group(1))
            heading = m.group(2).strip().lower()
            if in_skip and lvl <= skip_level:
                in_skip = False
            if in_skip:
                continue
            if any(k in heading for k in skip_kw):
                in_bib = False
                in_skip = True
                skip_level = lvl
            elif any(k in heading for k in keep_kw):
                in_bib = True
                bib_level = lvl
                continue
            elif in_bib and lvl <= bib_level:
                in_bib = False
        elif in_bib:
            out.append(line)
    return "\n".join(out)


def extract_bib_subpage_links(bib_wikitext: str) -> list[str]:
    """Detect pointers to dedicated bibliography sub-pages inside a Works/Bibliography section
    (e.g. `{{Main|Works by Harry Collingwood}}` or `Please see [[Works by Harry Collingwood]]`)."""
    links: list[str] = []
    for m in re.finditer(r"\{\{\s*(?:main|see\s+also|further)\s*\|([^}]+)\}\}", bib_wikitext, flags=re.IGNORECASE):
        for part in m.group(1).split("|"):
            p = part.strip()
            if p and "=" not in p and any(k in p.lower() for k in ("bibliograph", "works by", "works of", "list of", "novels", "books")):
                links.append(p)
    for m in re.finditer(r"\[\[([^\]|#]+)(?:\|[^\]]+)?\]\]", bib_wikitext):
        target = m.group(1).strip()
        tl = target.lower()
        if any(k in tl for k in ("bibliography", "works by ", "works of ", "list of works", "list of books", "list of novels", "list of short stories")):
            if not tl.startswith(("category:", "file:", "image:")):
                links.append(target)
    return sorted(set(links))


def resolve_author_qids_to_enwiki(qids: list[str]) -> dict[str, str]:
    """Batch-resolve author Wikidata QIDs to English Wikipedia article titles via wbgetentities."""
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
        url = "https://www.wikidata.org/w/api.php?" + urllib.parse.urlencode(params)
        try:
            data = http_get_json(url)
        except Exception:
            continue
        for qid, ent in data.get("entities", {}).items():
            title = ent.get("sitelinks", {}).get("enwiki", {}).get("title")
            if title:
                out[qid] = title
        time.sleep(0.15)
    return out


def run_wikipedia_author_bios(
    con: sqlite3.Connection,
    out_path: Path,
    max_authors: int = 1200,
) -> int:
    """Extract publication years & QIDs from `== Works ==` / `== Bibliography ==` sections
    of author Wikipedia biography pages (e.g., https://en.wikipedia.org/wiki/Theodore_Dreiser)."""
    rows = con.execute(
        """
        SELECT a.wikidata_qid, a.name, a.birth_year, a.death_year,
               w.work_id, w.title, w.original_pub_year, w.wikidata_qid, w.total_downloads
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        WHERE a.wikidata_qid IS NOT NULL
          AND (w.original_pub_year IS NULL OR w.wikidata_qid IS NULL)
        """
    ).fetchall()

    by_aq: dict[str, dict[str, Any]] = {}
    for aq, aname, by, dy, wid, title, py, wq, dl in rows:
        info = by_aq.setdefault(
            aq, {"name": aname, "birth": by, "death": dy, "downloads": 0, "works": []}
        )
        info["downloads"] += dl or 0
        info["works"].append(
            {
                "work_id": wid,
                "title": title,
                "pub_year": py,
                "wikidata_qid": wq,
                "norm": norm_title(title),
                "norm_main": norm_title_main(title),
                "norm_no_author": norm_title_no_author(title, aname),
            }
        )

    top_aqs = sorted(by_aq.keys(), key=lambda q: by_aq[q]["downloads"], reverse=True)
    if max_authors > 0:
        top_aqs = top_aqs[:max_authors]

    print(
        f"[Pass 3: Wikipedia Author Bio Works Sections] Resolving enwiki articles for {len(top_aqs):,d} authors...",
        flush=True,
    )
    aq_to_title = resolve_author_qids_to_enwiki(top_aqs)
    print(f"  Resolved {len(aq_to_title):,d} author enwiki articles", flush=True)

    title_to_aq = {t: aq for aq, t in aq_to_title.items()}
    titles = list(title_to_aq.keys())
    raw_matches: list[dict[str, Any]] = []
    wikilinks_to_resolve: list[str] = []
    # Subpages discovered inside author Works/Bibliography sections (e.g., `Works by Harry Collingwood`)
    subpages_to_fetch: dict[str, str] = {}

    def match_entries_for_author(
        aq: str, entries: list[tuple[str, int, str | None]], page_url: str, pass_name: str
    ) -> None:
        ainfo = by_aq[aq]
        by_norm: dict[str, tuple[int, str | None, str]] = {}
        for disp, yr, link in entries:
            if not valid_year_for_author(yr, ainfo["birth"], ainfo["death"]):
                continue
            for key in (norm_title(disp), norm_title_main(disp)):
                if len(key) < 3:
                    continue
                if key not in by_norm or yr < by_norm[key][0]:
                    by_norm[key] = (yr, link, disp)

        for w in ainfo["works"]:
            hit = (
                by_norm.get(w["norm"])
                or (by_norm.get(w["norm_main"]) if len(w["norm_main"]) >= 5 else None)
                or (by_norm.get(w["norm_no_author"]) if len(w["norm_no_author"]) >= 5 else None)
            )
            if not hit:
                continue
            yr, link, disp = hit
            if w["pub_year"] is None or (w["wikidata_qid"] is None and link):
                if link:
                    wikilinks_to_resolve.append(link)
                raw_matches.append(
                    {
                        "pass": pass_name,
                        "work_id": w["work_id"],
                        "author_qid": aq,
                        "author_name": ainfo["name"],
                        "matched_title": disp,
                        "wikilink": link,
                        "pub_year": yr,
                        "source_type": pass_name,
                        "source_url": page_url,
                    }
                )

    for i in range(0, len(titles), 50):
        batch = titles[i : i + 50]
        params = {
            "action": "query",
            "titles": "|".join(batch),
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
        # Map resolved title back to author QID
        resolved_to_aq: dict[str, str] = {}
        for orig in batch:
            cur = norm_map.get(orig, orig)
            cur = redir_map.get(cur, cur)
            resolved_to_aq[cur] = title_to_aq[orig]

        for p in q.get("pages", []):
            ptitle = p.get("title", "")
            aq = resolved_to_aq.get(ptitle) or title_to_aq.get(ptitle)
            if not aq:
                continue
            revs = p.get("revisions", [])
            if not revs:
                continue
            wt = revs[0].get("slots", {}).get("main", {}).get("content", "")
            bib_wt = extract_bibliography_sections(wt)
            if not bib_wt.strip():
                continue
            for sp in extract_bib_subpage_links(bib_wt):
                subpages_to_fetch.setdefault(sp, aq)
            sn = norm_author_name(by_aq[aq]["name"]).split()
            surname = sn[-1] if sn else ""
            entries = parse_bibliography_wikitext(bib_wt, author_surname=surname)
            if not entries:
                continue
            page_url = "https://en.wikipedia.org/wiki/" + urllib.parse.quote(ptitle.replace(" ", "_"))
            match_entries_for_author(aq, entries, page_url, "wikipedia_author_bio")
        if (i // 50) % 20 == 0 or i + 50 >= len(titles):
            print(
                f"  bio pages {min(i + 50, len(titles)):,d}/{len(titles):,d} | matches={len(raw_matches):,d} | subpages={len(subpages_to_fetch):,d}",
                flush=True,
            )
        time.sleep(0.12)

    # Fetch and parse any discovered dedicated bibliography subpages (e.g., Works by Harry Collingwood)
    if subpages_to_fetch:
        sp_titles = list(subpages_to_fetch.keys())
        print(f"  Fetching {len(sp_titles):,d} linked author bibliography subpages...", flush=True)
        for i in range(0, len(sp_titles), 50):
            batch = sp_titles[i : i + 50]
            params = {
                "action": "query",
                "titles": "|".join(batch),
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
            resolved_to_aq: dict[str, str] = {}
            for orig in batch:
                cur = norm_map.get(orig, orig)
                cur = redir_map.get(cur, cur)
                resolved_to_aq[cur] = subpages_to_fetch[orig]
            for p in q.get("pages", []):
                ptitle = p.get("title", "")
                aq = resolved_to_aq.get(ptitle) or subpages_to_fetch.get(ptitle)
                if not aq:
                    continue
                revs = p.get("revisions", [])
                if not revs:
                    continue
                wt = revs[0].get("slots", {}).get("main", {}).get("content", "")
                sn = norm_author_name(by_aq[aq]["name"]).split()
                surname = sn[-1] if sn else ""
                entries = parse_bibliography_wikitext(wt, author_surname=surname)
                if not entries:
                    continue
                page_url = "https://en.wikipedia.org/wiki/" + urllib.parse.quote(ptitle.replace(" ", "_"))
                match_entries_for_author(aq, entries, page_url, "wikipedia_bibliography")
            time.sleep(0.12)

    print(
        f"  Parsed {len(raw_matches):,d} bio-section matches; resolving {len(set(wikilinks_to_resolve)):,d} links to QIDs...",
        flush=True,
    )
    qid_map = resolve_wp_titles_to_qids(wikilinks_to_resolve)

    with open(out_path, "a", encoding="utf-8") as out_f:
        for rec in raw_matches:
            link = rec.pop("wikilink", None)
            rec["matched_qid"] = qid_map.get(link) if link else None
            out_f.write(json.dumps(rec, ensure_ascii=False) + "\n")

    print(
        f"  Author bio sections complete: {len(raw_matches):,d} enrichments ({sum(1 for r in raw_matches if r['matched_qid']):,d} with QIDs)",
        flush=True,
    )
    return len(raw_matches)


def apply_enrichment(
    ndjson_path: Path,
    db_paths: list[Path],
    frontmatter_ndjson: Path | None = None,
) -> None:
    """Apply logged enrichments cleanly to meta.sqlite & index.sqlite with provenance tags.
    If `frontmatter_ndjson` is provided, cross-verifies authoritative Wikidata/Wikipedia dates
    against extracted frontmatter/PG-RDF dates and upgrades edition-level best-guess dates."""
    fm_years: dict[str, int] = {}
    if frontmatter_ndjson and frontmatter_ndjson.exists():
        with open(frontmatter_ndjson, encoding="utf-8") as f:
            for line in f:
                try:
                    r = json.loads(line)
                    if r.get("work_id") and r.get("pub_year") is not None:
                        fm_years[r["work_id"]] = int(r["pub_year"])
                except Exception:
                    pass

    # Aggregate best enrichment per work_id (prefer Wikidata author->works for QID, earliest valid year)
    best_by_wid: dict[str, dict[str, Any]] = {}
    with open(ndjson_path, encoding="utf-8") as f:
        for line in f:
            rec = json.loads(line)
            if rec.get("pass") not in (
                "wikidata_author_works",
                "wikipedia_bibliography",
                "wikipedia_author_bio",
            ):
                continue
            wid = rec["work_id"]
            cur = best_by_wid.setdefault(
                wid,
                {
                    "qid": None,
                    "qid_source": None,
                    "pub_year": None,
                    "pub_year_source": None,
                    "label": None,
                },
            )
            if rec.get("matched_qid") and (
                cur["qid"] is None or rec["pass"] == "wikidata_author_works"
            ):
                cur["qid"] = rec["matched_qid"]
                cur["qid_source"] = rec["source_url"]
                if rec.get("matched_label"):
                    cur["label"] = rec["matched_label"]
            if rec.get("pub_year") is not None:
                if cur["pub_year"] is None or (
                    rec["pass"] == "wikidata_author_works"
                    and cur["pub_year_source"]
                    and "wikipedia.org" in cur["pub_year_source"]
                ):
                    cur["pub_year"] = int(rec["pub_year"])
                    cur["pub_year_source"] = f"{rec['source_type']}|{rec['source_url']}"

    print(
        f"Loaded {len(best_by_wid):,d} distinct work enrichments from {ndjson_path} "
        f"(frontmatter cross-check index: {len(fm_years):,d})",
        flush=True,
    )

    for db_path in db_paths:
        con = sqlite3.connect(str(db_path))
        con.execute("PRAGMA foreign_keys = OFF;")
        qids_added = 0
        years_added = 0
        years_upgraded = 0
        fm_verified = 0
        provenance_added = 0

        existing_wids = {r[0] for r in con.execute("SELECT work_id FROM works").fetchall()}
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
        # Track works whose current date came ONLY from an edition-level frontmatter/PG-RDF fallback
        edition_only_wids = {
            r[0]
            for r in con.execute(
                """
                SELECT work_id FROM work_subjects
                WHERE scheme = 'pub_year_source'
                  AND (value LIKE 'frontmatter_%' OR value LIKE 'pg_rdf_%' OR value LIKE 'pg_header_%')
                """
            ).fetchall()
        }

        with con:
            for wid, info in best_by_wid.items():
                if wid not in existing_wids:
                    continue
                row = con.execute(
                    "SELECT original_pub_year, wikidata_qid FROM works WHERE work_id = ?",
                    (wid,),
                ).fetchone()
                if not row:
                    continue
                cur_yr, cur_qid = row

                # Fill missing pub_year OR upgrade edition-level fallback date with authoritative date
                if info["pub_year"] is not None and (cur_yr is None or wid in edition_only_wids):
                    new_yr = info["pub_year"]
                    src_val = info["pub_year_source"] or "bibliography"
                    fm_yr = fm_years.get(wid)
                    if fm_yr is not None and abs(fm_yr - new_yr) <= 1:
                        src_type, sep, src_url = src_val.partition("|")
                        src_val = f"{src_type}+frontmatter_verified{sep}{src_url}"
                        fm_verified += 1
                    con.execute(
                        "UPDATE works SET original_pub_year = ? WHERE work_id = ?",
                        (new_yr, wid),
                    )
                    if cur_yr is None:
                        years_added += 1
                    else:
                        years_upgraded += 1
                        con.execute(
                            "DELETE FROM work_subjects WHERE work_id = ? AND scheme = 'pub_year_source'",
                            (wid,),
                        )
                    con.execute(
                        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'pub_year_source', ?)",
                        (wid, src_val),
                    )
                    provenance_added += 1

                # Fill missing wikidata_qid (only if unclaimed and not an author QID)
                new_qid = info["qid"]
                if (
                    cur_qid is None
                    and new_qid
                    and new_qid not in existing_qids
                    and new_qid not in agent_qids
                ):
                    con.execute(
                        "UPDATE works SET wikidata_qid = ? WHERE work_id = ?",
                        (new_qid, wid),
                    )
                    existing_qids[new_qid] = wid
                    qids_added += 1
                    if info["qid_source"]:
                        con.execute(
                            "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, 'qid_source', ?)",
                            (wid, info["qid_source"]),
                        )

        con.close()
        print(
            f"Applied to {db_path}: +{qids_added:,d} Wikidata QIDs, +{years_added:,d} new pub years, "
            f"~{years_upgraded:,d} edition dates upgraded ({fm_verified:,d} frontmatter-verified), +{provenance_added:,d} provenance records",
            flush=True,
        )


def main() -> None:
    ap = argparse.ArgumentParser(description="Enrich Corpus-DB from Wikidata author works & Wikipedia bibliographies")
    ap.add_argument("--meta-db", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3/meta.sqlite"))
    ap.add_argument("--index-db", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3/index.sqlite"))
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/bibliography-enrichment-v3.ndjson"))
    ap.add_argument("--frontmatter-ndjson", type=Path, default=Path("corpora/enrichment/frontmatter-dates-v4.ndjson"))
    ap.add_argument("--max-authors", type=int, default=2500, help="Top N Wikidata authors by downloads (0 = all)")
    ap.add_argument("--skip-wikidata", action="store_true")
    ap.add_argument("--skip-wikipedia", action="store_true")
    ap.add_argument("--author-bios", type=int, default=0, help="Run Pass 3 on top N author Wikipedia bio pages (-1 = all)")
    ap.add_argument("--apply", action="store_true", help="Apply NDJSON enrichment to meta.sqlite & index.sqlite")
    args = ap.parse_args()

    con = sqlite3.connect(f"file:{args.meta_db}?mode=ro", uri=True)
    if not args.skip_wikidata:
        run_wikidata_author_works(con, args.out, max_authors=args.max_authors)
    if not args.skip_wikipedia:
        run_wikipedia_bibliographies(con, args.out)
    if args.author_bios != 0:
        run_wikipedia_author_bios(con, args.out, max_authors=0 if args.author_bios < 0 else args.author_bios)
    con.close()

    if args.apply:
        dbs = [args.meta_db]
        if args.index_db.exists():
            dbs.append(args.index_db)
        apply_enrichment(args.out, dbs, frontmatter_ndjson=args.frontmatter_ndjson)


if __name__ == "__main__":
    main()
