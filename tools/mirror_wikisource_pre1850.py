#!/usr/bin/env python3
"""Mirror pre-1850 public-domain novels from English Wikisource into clean TEI P5 XML
and emit a `TeiIngestManifest` JSON ready for `corpus-db ingest-tei`.

Preserves exact chapter order from each novel's Table of Contents / subpages, strips
Wikisource navigation headers/CSS/page-number spans, and records exact Wikisource permalinks
and Wikidata QIDs.
"""

from __future__ import annotations

import argparse
import html as html_mod
import json
import re
import time
import urllib.parse
import urllib.request
from pathlib import Path
from typing import Any
from xml.sax.saxutils import escape as xml_escape

WS_API = "https://en.wikisource.org/w/api.php"
UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) wikisource-pre1850-mirror"


def get_json(params: dict[str, str], retries: int = 4) -> dict[str, Any]:
    url = WS_API + "?" + urllib.parse.urlencode(params)
    for attempt in range(retries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept": "application/json"})
            with urllib.request.urlopen(req, timeout=30) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except Exception:
            if attempt == retries - 1:
                raise
            time.sleep(1.5 * (attempt + 1))
    return {}


def discover_pre1850_novels() -> list[dict[str, Any]]:
    cats = [
        "Category:Novels",
        "Category:British novels",
        "Category:American novels",
        "Category:Epistolary novels",
        "Category:Satirical novels",
        "Category:Historical novels",
    ]
    subcats_d = get_json(
        {
            "action": "query",
            "list": "categorymembers",
            "cmtitle": "Category:Novels by genre",
            "cmlimit": "100",
            "cmtype": "subcat",
            "format": "json",
        }
    )
    cats.extend(c["title"] for c in subcats_d.get("query", {}).get("categorymembers", []))

    pages: set[str] = set()
    for cat in sorted(set(cats)):
        d = get_json(
            {
                "action": "query",
                "list": "categorymembers",
                "cmtitle": cat,
                "cmlimit": "500",
                "cmtype": "page",
                "format": "json",
            }
        )
        for c in d.get("query", {}).get("categorymembers", []):
            if c["ns"] == 0 and "/" not in c["title"]:
                pages.add(c["title"])

    plist = sorted(pages)
    results: list[dict[str, Any]] = []
    for i in range(0, len(plist), 50):
        chunk = plist[i : i + 50]
        d = get_json(
            {
                "action": "query",
                "titles": "|".join(chunk),
                "prop": "revisions|pageprops",
                "rvprop": "content",
                "rvslots": "main",
                "ppprop": "wikibase_item",
                "format": "json",
                "formatversion": "2",
            }
        )
        for p in d.get("query", {}).get("pages", []):
            revs = p.get("revisions", [])
            if not revs:
                continue
            wt = revs[0].get("slots", {}).get("main", {}).get("content", "")
            ym = re.search(r"\|\s*year\s*=\s*(\d{4})", wt, re.I)
            if not ym:
                continue
            yr = int(ym.group(1))
            if not (1600 <= yr <= 1849):
                continue
            # Skip edition disambiguation pages (no text and no subpage chapters)
            if "{{versions" in wt.lower() or "{{disambig" in wt.lower():
                continue
            am = re.search(r"\|\s*(?:override_)?author\s*=\s*([^\n|}]+)", wt, re.I)
            author = None
            if am:
                raw_a = re.sub(r"\[\[[^\]|]+\|([^\]]+)\]\]|\[\[([^\]]+)\]\]", lambda m: m.group(1) or m.group(2), am.group(1))
                raw_a = re.sub(r"Author:", "", raw_a, flags=re.I).strip(" []")
                if raw_a and raw_a.lower() not in ("anonymous", "unknown"):
                    author = raw_a
            results.append(
                {
                    "page_title": p["title"],
                    "clean_title": re.sub(r"\s*\([^)]*\)\s*$", "", p["title"]).strip(),
                    "author": author,
                    "pub_year": yr,
                    "qid": p.get("pageprops", {}).get("wikibase_item"),
                    "root_wikitext": wt,
                }
            )
        time.sleep(0.1)
    return results


def extract_subpage_links(page_title: str, wikitext: str) -> list[str]:
    """Extract ordered subpage targets (`[[/Subpage]]` or `[[Page/Subpage]]`) from wikitext."""
    out: list[str] = []
    seen: set[str] = set()
    esc_base = re.escape(page_title)
    pat = re.compile(rf"\[\[(?:/([^\]|#]+)|{esc_base}/([^\]|#]+))(?:#[^\]|]*)?(?:\|[^\]]+)?\]\]")
    for m in pat.finditer(wikitext):
        sub = (m.group(1) or m.group(2) or "").strip().rstrip("/")
        if not sub:
            continue
        full = f"{page_title}/{sub}"
        if full not in seen:
            seen.add(full)
            out.append(full)
    return out


def html_to_paragraphs(raw_html: str) -> list[str]:
    """Strip Wikisource header/footer/CSS/pagenum boilerplate and return clean prose paragraphs."""
    # Remove <style>, <script>, and Wikisource header/footer/noexport containers
    s = re.sub(r"<style\b[^>]*>.*?</style>", "", raw_html, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<script\b[^>]*>.*?</script>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<div[^>]*class=\"[^\"]*(?:wst-header|ws-noexport|noprint|printfooter|catlinks|mw-editsection|toc)[^\"]*\"[^>]*>.*?</div>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<table[^>]*class=\"[^\"]*(?:headertemplate|footertemplate|wst-header)[^\"]*\"[^>]*>.*?</table>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<span[^>]*class=\"[^\"]*(?:pagenum|mw-editsection|ws-pagenum)[^\"]*\"[^>]*>.*?</span>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<sup[^>]*class=\"reference\"[^>]*>.*?</sup>", "", s, flags=re.DOTALL | re.IGNORECASE)

    paras: list[str] = []
    for m in re.finditer(r"<(?:p|blockquote|h[2-4]|li)\b[^>]*>(.*?)</(?:p|blockquote|h[2-4]|li)>", s, flags=re.DOTALL | re.IGNORECASE):
        txt = re.sub(r"<[^>]+>", " ", m.group(1))
        txt = html_mod.unescape(txt)
        txt = re.sub(r"\s+", " ", txt).strip()
        if not txt:
            continue
        low = txt.lower()
        if any(bad in low for bad in ("this work is in the public domain", "retrieved from", "wikisource", "sister projects", "layout 2")):
            continue
        paras.append(txt)
    return paras


def fetch_page_html(title: str) -> str:
    d = get_json({"action": "parse", "page": title, "prop": "text", "format": "json", "formatversion": "2"})
    return d.get("parse", {}).get("text", "")


def fetch_wikitext_map(titles: list[str]) -> dict[str, str]:
    out: dict[str, str] = {}
    for i in range(0, len(titles), 50):
        chunk = titles[i : i + 50]
        d = get_json(
            {
                "action": "query",
                "titles": "|".join(chunk),
                "prop": "revisions",
                "rvprop": "content",
                "rvslots": "main",
                "format": "json",
                "formatversion": "2",
            }
        )
        for p in d.get("query", {}).get("pages", []):
            revs = p.get("revisions", [])
            if revs:
                out[p["title"]] = revs[0].get("slots", {}).get("main", {}).get("content", "")
        time.sleep(0.08)
    return out


def build_tei_xml(novel: dict[str, Any], chapters: list[tuple[str | None, list[str]]], source_url: str) -> str:
    title = xml_escape(novel["clean_title"])
    author_el = f"\n        <author>{xml_escape(novel['author'])}</author>" if novel.get("author") else ""
    yr = novel["pub_year"]
    qid_el = (
        f'\n  <standOff><listRelation><relation name="wikidata" active="{xml_escape(source_url)}" passive="http://www.wikidata.org/entity/{novel["qid"]}"/></listRelation></standOff>'
        if novel.get("qid")
        else ""
    )

    divs: list[str] = []
    for head, paras in chapters:
        head_xml = f"\n        <head>{xml_escape(head)}</head>" if head else ""
        ps = "\n        ".join(f"<p>{xml_escape(p)}</p>" for p in paras if p.strip())
        if ps:
            divs.append(f'      <div type="chapter">{head_xml}\n        {ps}\n      </div>')
    body_xml = "\n".join(divs)

    return f"""<?xml version="1.0" encoding="UTF-8"?>
<TEI xml:lang="en" xmlns="http://www.tei-c.org/ns/1.0">
  <teiHeader>
    <fileDesc>
      <titleStmt>
        <title type="main">{title}</title>{author_el}
      </titleStmt>
      <publicationStmt>
        <publisher>English Wikisource</publisher>
        <availability status="free">
          <licence target="https://creativecommons.org/licenses/by-sa/4.0/">CC-BY-SA-4.0 / US Public Domain (pre-1850 work proofread on English Wikisource)</licence>
        </availability>
      </publicationStmt>
      <sourceDesc>
        <bibl>
          <date when="{yr}">{yr}</date>
          <ref target="{xml_escape(source_url)}">English Wikisource</ref>
        </bibl>
      </sourceDesc>
    </fileDesc>
    <profileDesc>
      <langUsage><language ident="en">English</language></langUsage>
      <textClass>
        <keywords>
          <term>Fiction</term>
          <term>Novel</term>
        </keywords>
      </textClass>
    </profileDesc>
  </teiHeader>{qid_el}
  <text>
    <body>
{body_xml}
    </body>
  </text>
</TEI>
"""


def main() -> None:
    ap = argparse.ArgumentParser(description="Mirror pre-1850 novels from English Wikisource into TEI P5 XML")
    ap.add_argument("--out-dir", type=Path, default=Path("corpora/tei-mirror/wikisource-pre1850"))
    ap.add_argument("--min-words", type=int, default=8000, help="Skip incomplete stubs under N words")
    ap.add_argument("--limit", type=int, default=0, help="Optional cap for testing")
    args = ap.parse_args()

    tei_dir = args.out_dir / "tei"
    tei_dir.mkdir(parents=True, exist_ok=True)

    novels = discover_pre1850_novels()
    print(f"Discovered {len(novels)} pre-1850 novel candidates on en.wikisource.org", flush=True)
    if args.limit > 0:
        novels = novels[: args.limit]

    manifest_entries: list[dict[str, Any]] = []
    skipped = 0
    for idx, n in enumerate(novels, 1):
        ptitle = n["page_title"]
        slug = re.sub(r"[^a-z0-9]+", "-", ptitle.lower()).strip("-")[:64]
        tei_path = tei_dir / f"{slug}.xml"
        source_url = "https://en.wikisource.org/wiki/" + urllib.parse.quote(ptitle.replace(" ", "_"))

        if not tei_path.exists():
            # Discover ordered chapter subpages (recursing 1 level for Volume pages)
            subs = extract_subpage_links(ptitle, n["root_wikitext"])
            leaf_pages: list[str] = []
            if subs:
                wt_map = fetch_wikitext_map(subs)
                for sp in subs:
                    sp_wt = wt_map.get(sp, "")
                    nested = extract_subpage_links(sp, sp_wt)
                    if nested:
                        leaf_pages.extend(nested)
                    else:
                        leaf_pages.append(sp)
            else:
                leaf_pages = [ptitle]

            # Safety cap against huge non-novel collections
            if len(leaf_pages) > 150:
                print(f"  [{idx}/{len(novels)}] SKIP (>150 subpages): {ptitle}", flush=True)
                skipped += 1
                continue

            chapters: list[tuple[str | None, list[str]]] = []
            for lp in leaf_pages:
                try:
                    html = fetch_page_html(lp)
                except Exception:
                    continue
                paras = html_to_paragraphs(html)
                if paras:
                    head = lp.split("/", 1)[1].replace("/", " — ") if "/" in lp else None
                    chapters.append((head, paras))
                time.sleep(0.05)

            wc = sum(len(p.split()) for _, ps in chapters for p in ps)
            if wc < args.min_words:
                print(f"  [{idx}/{len(novels)}] SKIP (only {wc:,d}w — incomplete/stub): {ptitle}", flush=True)
                skipped += 1
                continue

            tei_path.write_text(build_tei_xml(n, chapters, source_url), encoding="utf-8")
            print(f"  [{idx}/{len(novels)}] SAVED {ptitle[:42]:42s} ({n['pub_year']}) | {len(chapters)} ch, {wc:,d} words", flush=True)

        manifest_entries.append(
            {
                "source_id": "wikisource",
                "source_record_id": slug,
                "manifestation_id": f"wikisource:{slug}",
                "source_url": source_url,
                "issued_date": None,
                "tei_path": str(tei_path.resolve()),
                "header_path": None,
                "part_paths": [],
                "default_license_spdx": "CC-BY-SA-4.0",
                "wikidata_qid_override": n["qid"],
                "title_override": n["clean_title"],
                "author_override": n["author"],
                "language_override": "en",
                "original_pub_year_override": n["pub_year"],
            }
        )

    manifest_path = args.out_dir / "manifest.json"
    manifest_path.write_text(json.dumps({"entries": manifest_entries}, indent=2), encoding="utf-8")
    print(f"\nWikisource pre-1850 complete: {len(manifest_entries)} TEI novels ready in {manifest_path} (skipped {skipped})", flush=True)


if __name__ == "__main__":
    main()
