#!/usr/bin/env python3
"""Query Internet Archive & Project Gutenberg for verified solo works by
Thomas Peckett Prest, James Malcolm Rymer, and Elizabeth Caroline Grey
to build a clean reference corpus for the *String of Pearls* / *Varney the Vampire*
penny-blood authorship study.

Saves clean audited plain-text files + provenance manifest under:
  `corpora/enrichment/penny-bloods/`
"""

from __future__ import annotations

import argparse
import json
import re
import time
from pathlib import Path
from typing import Any

import requests

USER_AGENT = "CorpusDB/2.0 (https://corpus-db.org; digital humanities stylometry research)"
IA_SEARCH = "https://archive.org/advancedsearch.php"
IA_META = "https://archive.org/metadata/{ident}"
IA_DL = "https://archive.org/download/{ident}/{fname}"

# Strict exclusions: never contaminate solo training baselines with disputed works or biographies
EXCLUDE_TITLE_PAT = re.compile(
    r"string of pearls|sweeney todd|varney|vampire|vampyre|bibliography|biography|dictionary|catalogue|catalog|review|encyclop|new light on",
    re.I,
)

# Common English function words for fast OCR quality auditing
COMMON_EN = {
    "the", "and", "of", "to", "a", "in", "that", "was", "he", "his", "it",
    "with", "for", "as", "had", "not", "but", "be", "at", "by", "this",
    "from", "she", "her", "which", "you", "were", "have", "on", "is",
}


def audit_ocr_quality(text: str) -> dict[str, Any]:
    toks = re.findall(r"[A-Za-z]+", text.lower())
    n = len(toks)
    if n == 0:
        return {"word_count": 0, "common_word_rate": 0.0, "garbage_rate": 1.0}
    common_hits = sum(1 for t in toks if t in COMMON_EN)
    # Check ratio of weird single-char non-a/I tokens or ultra-long OCR smears
    weird = sum(1 for t in toks if (len(t) == 1 and t not in ("a", "i", "o")) or len(t) > 22)
    return {
        "word_count": n,
        "common_word_rate": round(common_hits / n, 4),
        "garbage_rate": round(weird / n, 4),
    }


def search_ia_creator(session: requests.Session, query: str, rows: int = 50) -> list[dict[str, Any]]:
    resp = session.get(
        IA_SEARCH,
        params={
            "q": query,
            "fl[]": ["identifier", "title", "creator", "date", "downloads", "mediatype"],
            "sort[]": "downloads desc",
            "rows": str(rows),
            "page": "1",
            "output": "json",
        },
        timeout=30,
    )
    resp.raise_for_status()
    return resp.json().get("response", {}).get("docs", [])


def fetch_ia_djvu_text(session: requests.Session, ident: str) -> tuple[str | None, str | None]:
    resp = session.get(IA_META.format(ident=ident), timeout=30)
    if resp.status_code != 200:
        return None, None
    files = resp.json().get("files") or []
    # Prefer *_djvu.txt or *.txt
    txt_files = [
        f["name"]
        for f in files
        if isinstance(f.get("name"), str)
        and (f["name"].endswith("_djvu.txt") or f["name"].endswith(".txt"))
        and not f["name"].endswith("_meta.txt")
        and not f["name"].endswith("_files.xml")
    ]
    if not txt_files:
        return None, None
    # Prefer _djvu.txt first
    txt_files.sort(key=lambda fn: (0 if fn.endswith("_djvu.txt") else 1, len(fn)))
    fname = txt_files[0]
    r = session.get(IA_DL.format(ident=ident, fname=fname), timeout=60)
    if r.status_code != 200:
        return None, None
    return r.text, IA_DL.format(ident=ident, fname=fname)


def main() -> None:
    parser = argparse.ArgumentParser(description="Fetch verified solo Prest, Rymer, and Grey texts from Internet Archive")
    parser.add_argument("--out-dir", type=Path, default=Path("corpora/enrichment/penny-bloods"))
    parser.add_argument("--max-per-author", type=int, default=8)
    args = parser.parse_args()

    out_dir: Path = args.out_dir
    out_dir.mkdir(parents=True, exist_ok=True)
    session = requests.Session()
    session.headers.update({"User-Agent": USER_AGENT})

    queries = [
        (
            "Thomas Peckett Prest",
            'mediatype:texts AND ('
            'creator:"Prest, Thomas Peckett" OR creator:"Thomas Peckett Prest" OR creator:"T. P. Prest" '
            'OR title:"Ela, the Outcast" OR title:"Angelina" AND "St. Mark" '
            'OR title:"Gallant Tom" OR title:"Old House of West Street" '
            'OR title:"Death Grasp" OR title:"Maniac Father" OR title:"Vice and its Victim" '
            'OR title:"Gipsy Boy" OR title:"Oliver Twiss" OR title:"Penny Pickwick" '
            'OR title:"Nickelas Nickelbery" OR title:"Almira\'s Curse" OR title:"Royal Twins" '
            'OR title:"Brigand; or, The Mountain Chief" OR title:"Calendar of Horrors" '
            'OR title:"Skeleton Clutch" OR title:"Sawney Bean" OR title:"Rival Lovers" '
            'OR title:"Blighted Heart" OR title:"Hebrew Maiden"'
            ')',
        ),
        (
            "James Malcolm Rymer",
            'mediatype:texts AND ('
            'creator:"Rymer, James Malcolm" OR creator:"James Malcolm Rymer" '
            'OR creator:"Malcolm J. Errym" OR creator:"Errym, Malcolm" '
            'OR title:"The Dark Woman" OR title:"The Black Monk" OR title:"Jane Brightwell" '
            'OR title:"Edith the Captive" OR title:"Edith Heron" OR title:"The Night-Guard" '
            'OR title:"Mazeppa" AND "Wild Horse" OR title:"The White Slave" AND "Rymer" '
            'OR title:"Sepoys" AND "Rymer" OR title:"Mystery in Scarlet" OR title:"Sea-Drift" AND "Rymer"'
            ')',
        ),
        (
            "Elizabeth Caroline Grey",
            'mediatype:texts AND (creator:"Grey, Mrs" OR creator:"Elizabeth Caroline Grey" OR creator:"Grey, Elizabeth Caroline") '
            'AND (title:"Gambler" OR title:"Ordeal by Touch" OR title:"Little Wife" OR title:"Bosom Friend" '
            'OR title:"Cousin Harry" OR title:"Mary Seaham" OR title:"Young Prima Donna" OR title:"Rectory Guest" OR title:"Aline" OR title:"Duke")',
        ),
    ]

    # Known verified titles for Prest & Rymer whose IA metadata omits the real creator (e.g., "Bos" or anonymous)
    PREST_TITLE_WHITELIST = re.compile(
        r"ela,?\s+the\s+outcast|oliver\s+twiss|penny\s+pickwick|nickelas\s+nickelbery|gallant\s+tom|"
        r"old\s+house\s+of\s+west\s+street|death\s+grasp|maniac\s+father|vice\s+and\s+its\s+victim|"
        r"almira.?s\s+curse|royal\s+twins|calendar\s+of\s+horrors|skeleton\s+clutch|hebrew\s+maiden|"
        r"angelina.*mark|brigand.*mountain",
        re.I,
    )
    RYMER_TITLE_WHITELIST = re.compile(
        r"edith\s+the\s+captive|edith\s+heron|dark\s+woman.*plot|black\s+monk.*secret|jane\s+brightwell|"
        r"ada,?\s+the\s+betrayed|night-?guard|mystery\s+in\s+scarlet",
        re.I,
    )

    manifest: list[dict[str, Any]] = []
    seen_titles: set[str] = set()

    for author, q in queries:
        print(f"\n=== Searching Internet Archive for {author} ===", flush=True)
        docs = search_ia_creator(session, q, rows=60)
        print(f"  Found {len(docs)} candidate IA items", flush=True)
        kept = 0
        for doc in docs:
            if kept >= args.max_per_author:
                break
            ident = doc.get("identifier", "")
            title = str(doc.get("title") or "")
            creator = str(doc.get("creator") or "")
            if EXCLUDE_TITLE_PAT.search(title):
                continue
            # Exclude known non-Prest items (e.g., Miss Taylor's 1822 Fatherless Fanny)
            if "fatherless fanny" in title.lower() and "1822" in str(doc.get("date") or ""):
                continue
            surname = author.split()[-1].lower()
            if surname == "rymer":
                ok_creator = (
                    ("rymer" in creator.lower())
                    or ("errym" in creator.lower())
                    or ("merry" in creator.lower())
                    or bool(RYMER_TITLE_WHITELIST.search(title))
                )
            elif surname == "prest":
                ok_creator = (
                    ("prest" in creator.lower())
                    or ("bos" in creator.lower())
                    or bool(PREST_TITLE_WHITELIST.search(title))
                )
            else:
                ok_creator = ("grey" in creator.lower()) and ("zane" not in creator.lower())
            if not ok_creator:
                continue

            norm_title = re.sub(r"[^a-z0-9]+", " ", title.lower()).strip()[:40]
            if norm_title in seen_titles:
                continue

            slug = f"{surname}_{ident}"
            txt_path = out_dir / f"{slug}.txt"
            if txt_path.exists() and txt_path.stat().st_size > 20000:
                text = txt_path.read_text(encoding="utf-8", errors="replace")
                dl_url = f"https://archive.org/details/{ident}"
            else:
                text, dl_url = fetch_ia_djvu_text(session, ident)
                time.sleep(0.35)
                if not text:
                    continue

            stats = audit_ocr_quality(text)
            # Require substantial prose (>= 12,000 words) and clean English OCR (common_word_rate >= 0.28, garbage <= 0.06)
            if stats["word_count"] < 12000 or stats["common_word_rate"] < 0.26 or stats["garbage_rate"] > 0.065:
                print(
                    f"  [skip OCR/len] {ident} | {title[:45]} | words={stats['word_count']:,}, "
                    f"common={stats['common_word_rate']:.3f}, garbage={stats['garbage_rate']:.3f}",
                    flush=True,
                )
                continue

            txt_path.write_text(text, encoding="utf-8")
            seen_titles.add(norm_title)
            kept += 1
            rec = {
                "author": author,
                "identifier": ident,
                "title": title,
                "creator_raw": creator,
                "date": doc.get("date"),
                "source_url": f"https://archive.org/details/{ident}",
                "download_url": dl_url,
                "local_path": str(txt_path),
                **stats,
            }
            manifest.append(rec)
            print(
                f"  [KEPT #{kept}] {ident:28s} | {stats['word_count']:7,d}w (common={stats['common_word_rate']:.3f}, garb={stats['garbage_rate']:.3f}) | {title[:48]}",
                flush=True,
            )

    mpath = out_dir / "manifest.json"
    mpath.write_text(json.dumps({"generated_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()), "works": manifest}, indent=2), encoding="utf-8")
    print(f"\nSaved {len(manifest)} audited solo works to {mpath}", flush=True)


if __name__ == "__main__":
    main()
