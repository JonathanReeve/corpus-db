#!/usr/bin/env python3
"""Mirror Chawton House's open-access 'Novels Online' collection (~78 rare 1600–1830 women's
novels), extract clean text from the transcribed PDFs via `pdftotext`, convert each novel into
valid TEI P5 XML with full bibliographic provenance, and emit a `TeiIngestManifest` JSON ready
for `corpus-db ingest-tei`.
"""

from __future__ import annotations

import argparse
import html as html_mod
import json
import re
import subprocess
import time
import urllib.request
from pathlib import Path
from typing import Any
from xml.sax.saxutils import escape as xml_escape

CHAWTON_URL = "https://chawtonhouse.org/the-library/novels-online/"
UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) chawton-house-mirror"

CHAPTER_RE = re.compile(
    r"^(?:CHAPTER|CHAP\.|LETTER|VOLUME|VOL\.|BOOK|PART|CANTO|SECTION|TALE)\s+(?:[IVXLCDM]+|\d+|ONE|TWO|THREE|FOUR|FIVE|SIX|SEVEN|EIGHT|NINE|TEN)\b.*$",
    re.IGNORECASE,
)
FRONT_RE = re.compile(r"^(?:PREFACE|INTRODUCTION|DEDICATION|ADVERTISEMENT|TO THE READER|PROLOGUE)\.?$", re.IGNORECASE)


def fetch_bytes(url: str, retries: int = 3) -> bytes:
    for attempt in range(retries):
        try:
            req = urllib.request.Request(url, headers={"User-Agent": UA})
            with urllib.request.urlopen(req, timeout=45) as resp:
                return resp.read()
        except Exception:
            if attempt == retries - 1:
                raise
            time.sleep(2.0 * (attempt + 1))
    raise RuntimeError("unreachable")


def parse_chawton_catalog(page_html: str) -> list[dict[str, Any]]:
    """Parse all PDF novel entries from Chawton House's Novels Online listing page."""
    entries: list[dict[str, Any]] = []
    seen_urls: set[str] = set()

    # Split into Anonymous section vs Alphabetical named-author section
    anon_pos = page_html.lower().find("anonymous novels")
    named_pos = page_html.lower().find("novels and plays, alphabetical")
    if named_pos < 0:
        named_pos = len(page_html)

    for m in re.finditer(r"<li[^>]*>(.*?)</li>", page_html, re.DOTALL | re.IGNORECASE):
        li_html = m.group(1)
        a_m = re.search(
            r'<a\b[^>]*href="(https://chawtonhouse\.org/wp-content/uploads/[^"]+\.pdf)"[^>]*>(.*?)</a>',
            li_html,
            re.DOTALL | re.IGNORECASE,
        )
        if not a_m:
            continue
        pdf_url = html_mod.unescape(a_m.group(1).strip())
        if pdf_url in seen_urls:
            continue
        seen_urls.add(pdf_url)

        title = html_mod.unescape(re.sub(r"<[^>]+>", "", a_m.group(2)))
        title = re.sub(r"\s+", " ", title).strip(" ,;:")
        if not title:
            continue

        # Author text appears before `<a ...>` in the alphabetical section
        before = html_mod.unescape(re.sub(r"<[^>]+>", "", li_html[: a_m.start()]))
        before = re.sub(r"\s+", " ", before).strip(" ,;:-–—")
        is_anon_section = anon_pos >= 0 and m.start() >= anon_pos and m.start() < named_pos
        if is_anon_section or not before or before.lower() in ("anon", "anonymous"):
            author = None
        else:
            author = before

        # Year appears after `</a>` (e.g. `, 1815`, `, [1802]`, `, [1810?]`)
        after = html_mod.unescape(re.sub(r"<[^>]+>", "", li_html[a_m.end() :]))
        ym = re.search(r"\b(1[6-8]\d{2})\b", after)
        pub_year = int(ym.group(1)) if ym else None

        # Skip obvious single-page/short plays only if explicitly tagged "Play" — keep all novels & tales
        slug = re.sub(r"[^a-z0-9]+", "-", Path(pdf_url).stem.lower()).strip("-")[:64]
        entries.append(
            {
                "slug": slug,
                "title": title,
                "author": author,
                "pub_year": pub_year,
                "pdf_url": pdf_url,
            }
        )
    return entries


def pdf_to_clean_sections(pdf_path: Path) -> tuple[list[str], list[tuple[str | None, list[str]]]]:
    """Extract text via `pdftotext`, unwrap prose paragraphs, and split into (front_paras, chapters)."""
    raw = subprocess.check_output(["pdftotext", str(pdf_path), "-"]).decode("utf-8", errors="replace")
    # Clean form-feeds and isolated numeric page headers/footers
    lines: list[str] = []
    for page in raw.split("\f"):
        page_lines = [ln.rstrip() for ln in page.splitlines()]
        # Drop isolated page numbers at top/bottom of each PDF page
        while page_lines and (not page_lines[0].strip() or re.fullmatch(r"[\[\(]?[ivxlcdm\d]+[\]\)]?\.?", page_lines[0].strip(), re.I)):
            page_lines.pop(0)
        while page_lines and (not page_lines[-1].strip() or re.fullmatch(r"[\[\(]?[ivxlcdm\d]+[\]\)]?\.?", page_lines[-1].strip(), re.I)):
            page_lines.pop()
        lines.extend(page_lines)
        lines.append("")

    # Rejoin hyphenated line breaks and collect raw paragraph blocks
    blocks: list[str] = []
    cur: list[str] = []
    for ln in lines:
        s = ln.strip()
        if not s:
            if cur:
                blocks.append(" ".join(cur))
                cur = []
            continue
        if CHAPTER_RE.match(s) or FRONT_RE.match(s):
            if cur:
                blocks.append(" ".join(cur))
                cur = []
            blocks.append(f"@@HEAD@@{s}")
            continue
        if cur and cur[-1].endswith("-") and not cur[-1].endswith("--"):
            cur[-1] = cur[-1][:-1] + s
        else:
            cur.append(s)
    if cur:
        blocks.append(" ".join(cur))

    # Split into frontmatter vs chapters
    front_paras: list[str] = []
    chapters: list[tuple[str | None, list[str]]] = []
    in_body = False
    cur_head: str | None = None
    cur_paras: list[str] = []

    for b in blocks:
        if b.startswith("@@HEAD@@"):
            h = b[len("@@HEAD@@") :].strip()
            if FRONT_RE.match(h) and not in_body:
                front_paras.append(h)
                continue
            if in_body and cur_paras:
                chapters.append((cur_head, cur_paras))
            in_body = True
            cur_head = h
            cur_paras = []
        else:
            if not in_body:
                front_paras.append(b)
            else:
                cur_paras.append(b)

    if cur_paras:
        chapters.append((cur_head, cur_paras))

    # If no explicit chapter headings were detected, treat all text as body
    if not chapters and front_paras:
        chapters = [(None, front_paras)]
        front_paras = []

    return front_paras, chapters


def build_tei_xml(entry: dict[str, Any], front_paras: list[str], chapters: list[tuple[str | None, list[str]]]) -> str:
    title = xml_escape(entry["title"])
    author_el = f"\n        <author>{xml_escape(entry['author'])}</author>" if entry.get("author") else ""
    date_el = (
        f'<date when="{entry["pub_year"]}">{entry["pub_year"]}</date>'
        if entry.get("pub_year")
        else ""
    )
    pdf_url = xml_escape(entry["pdf_url"])

    front_xml = ""
    if front_paras:
        ps = "\n      ".join(f"<p>{xml_escape(p)}</p>" for p in front_paras if p.strip())
        front_xml = f"\n    <front>\n      <div type=\"frontmatter\">\n      {ps}\n      </div>\n    </front>"

    body_divs: list[str] = []
    for head, paras in chapters:
        head_xml = f"\n        <head>{xml_escape(head)}</head>" if head else ""
        ps = "\n        ".join(f"<p>{xml_escape(p)}</p>" for p in paras if p.strip())
        if ps:
            body_divs.append(f'      <div type="chapter">{head_xml}\n        {ps}\n      </div>')
    body_xml = "\n".join(body_divs)

    return f"""<?xml version="1.0" encoding="UTF-8"?>
<TEI xml:lang="en" xmlns="http://www.tei-c.org/ns/1.0">
  <teiHeader>
    <fileDesc>
      <titleStmt>
        <title type="main">{title}</title>{author_el}
      </titleStmt>
      <publicationStmt>
        <publisher>Chawton House Novels Online</publisher>
        <availability status="free">
          <licence target="https://creativecommons.org/publicdomain/mark/1.0/">Public Domain Mark 1.0 (pre-1850 US Public Domain work; freely accessible transcript from Chawton House Novels Online)</licence>
        </availability>
      </publicationStmt>
      <sourceDesc>
        <bibl>
          {date_el}
          <ref target="{pdf_url}">Chawton House Novels Online PDF transcript</ref>
        </bibl>
      </sourceDesc>
    </fileDesc>
    <profileDesc>
      <langUsage><language ident="en">English</language></langUsage>
      <textClass>
        <keywords>
          <term>Fiction</term>
          <term>Novel</term>
          <term>Women writers</term>
          <term>British Fiction</term>
        </keywords>
      </textClass>
    </profileDesc>
  </teiHeader>
  <text>{front_xml}
    <body>
{body_xml}
    </body>
  </text>
</TEI>
"""


def main() -> None:
    ap = argparse.ArgumentParser(description="Mirror Chawton House Novels Online PDFs into TEI P5 XML")
    ap.add_argument("--out-dir", type=Path, default=Path("corpora/tei-mirror/chawton-house"))
    ap.add_argument("--min-words", type=int, default=3000, help="Skip tiny/empty or image-only PDFs")
    args = ap.parse_args()

    pdf_dir = args.out_dir / "pdfs"
    tei_dir = args.out_dir / "tei"
    pdf_dir.mkdir(parents=True, exist_ok=True)
    tei_dir.mkdir(parents=True, exist_ok=True)

    print(f"Fetching catalog from {CHAWTON_URL}...", flush=True)
    page_html = fetch_bytes(CHAWTON_URL).decode("utf-8", errors="replace")
    entries = parse_chawton_catalog(page_html)
    print(f"Discovered {len(entries)} PDF entries on Chawton House Novels Online", flush=True)

    manifest_entries: list[dict[str, Any]] = []
    skipped = 0
    for idx, entry in enumerate(entries, 1):
        pdf_path = pdf_dir / f"{entry['slug']}.pdf"
        if not pdf_path.exists():
            try:
                pdf_path.write_bytes(fetch_bytes(entry["pdf_url"]))
                time.sleep(0.25)
            except Exception as e:
                print(f"  [{idx}/{len(entries)}] DOWNLOAD FAILED {entry['slug']}: {e}", flush=True)
                skipped += 1
                continue

        try:
            front_paras, chapters = pdf_to_clean_sections(pdf_path)
        except Exception as e:
            print(f"  [{idx}/{len(entries)}] PDFTOTEXT FAILED {entry['slug']}: {e}", flush=True)
            skipped += 1
            continue

        wc = sum(len(p.split()) for p in front_paras) + sum(len(p.split()) for _, ps in chapters for p in ps)
        if wc < args.min_words:
            print(f"  [{idx}/{len(entries)}] SKIP (only {wc} words — likely scan-only PDF): {entry['title'][:45]}", flush=True)
            skipped += 1
            continue

        tei_path = tei_dir / f"{entry['slug']}.xml"
        tei_path.write_text(build_tei_xml(entry, front_paras, chapters), encoding="utf-8")

        manifest_entries.append(
            {
                "source_id": "chawton-house",
                "source_record_id": entry["slug"],
                "manifestation_id": f"chawton-house:{entry['slug']}",
                "source_url": entry["pdf_url"],
                "issued_date": None,
                "tei_path": str(tei_path.resolve()),
                "header_path": None,
                "part_paths": [],
                "default_license_spdx": "LicenseRef-US-Public-Domain",
                "wikidata_qid_override": None,
                "title_override": entry["title"],
                "author_override": entry["author"],
                "language_override": "en",
                "original_pub_year_override": entry["pub_year"],
            }
        )
        if idx % 15 == 0 or idx == len(entries):
            print(
                f"  progress {idx}/{len(entries)} | ready={len(manifest_entries)} skipped={skipped} (last: {entry['title'][:36]} = {wc:,d}w, {entry['pub_year']})",
                flush=True,
            )

    manifest_path = args.out_dir / "manifest.json"
    manifest_path.write_text(json.dumps({"entries": manifest_entries}, indent=2), encoding="utf-8")
    print(f"\nChawton House complete: {len(manifest_entries)} TEI novels ready in {manifest_path} (skipped {skipped})", flush=True)


if __name__ == "__main__":
    main()
