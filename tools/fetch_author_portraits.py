#!/usr/bin/env python3
"""Fetch, crop, and archive Wikidata/Wikimedia Commons portraits + rich author metadata
for the most popular and prolific fiction authors in Corpus-DB v2.

Outputs (reusable across Corpus-DB author pages, work pages, and Examples):
  - `<snapshot>/portraits/<QID>.jpg`           (200x200 face-aware square JPEG for web UI)
  - `<snapshot>/portraits/thumbs/<QID>.webp`   (84x84 circular RGBA WebP for scatter plots)
  - `<snapshot>/portraits/portraits_manifest.json` (provenance, license, Commons URL, Wikidata metadata)
  - `corpora/enrichment/author-portraits.json` (mirror in enrichment archive)

Usage:
  python3 tools/fetch_author_portraits.py \
      --snapshot corpora/releases/2026-12-12-pg-v3 \
      --top-downloads 320 --top-prolific 120
"""

from __future__ import annotations

import argparse
import io
import json
import sqlite3
import struct
import time
import urllib.parse
from pathlib import Path
from typing import Any

import requests
from PIL import Image, ImageDraw, ImageOps

USER_AGENT = "CorpusDB/2.0 (https://corpus-db.org; digital humanities research)"
SPARQL_ENDPOINT = "https://query.wikidata.org/sparql"
COMMONS_API = "https://commons.wikimedia.org/w/api.php"

FICTION_SQL = """
SELECT w.work_id
FROM works w
WHERE EXISTS (
    SELECT 1 FROM manifestations m
    WHERE m.work_id = w.work_id AND LOWER(m.language) = 'en' AND m.word_count >= 15000
)
AND (
    LOWER(w.title) NOT LIKE '%vol. %' AND LOWER(w.title) NOT LIKE '%vol %'
    AND LOWER(w.title) NOT LIKE '%volume %' AND LOWER(w.title) NOT LIKE '%part 1%'
    AND LOWER(w.title) NOT LIKE '%part 2%' AND LOWER(w.title) NOT LIKE '%part 3%'
    AND LOWER(w.title) NOT LIKE '%part i%' AND LOWER(w.title) NOT LIKE '%tome %'
    AND LOWER(w.title) NOT LIKE '%(of %' AND LOWER(w.title) NOT LIKE '%book 1%'
    AND LOWER(w.title) NOT LIKE '%book 2%'
)
AND EXISTS (
    SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
        (ws.scheme = 'form' AND LOWER(ws.value) IN ('novel', 'fiction', 'novella'))
        OR (ws.scheme = 'lcsh'
            AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
            AND LOWER(ws.value) NOT LIKE '%non-fiction%' AND LOWER(ws.value) NOT LIKE '%nonfiction%'
            AND LOWER(ws.value) NOT LIKE '%non fiction%' AND LOWER(ws.value) NOT LIKE '%history and criticism%'
            AND LOWER(ws.value) NOT LIKE '%-- technique%' AND LOWER(ws.value) NOT LIKE '%fiction -- authorship%'
            AND LOWER(ws.value) NOT LIKE '%-- bibliography%' AND LOWER(ws.value) NOT LIKE '%-- bibliographies%'
            AND LOWER(ws.value) NOT LIKE '%-- dictionaries%' AND LOWER(ws.value) NOT LIKE '%-- indexes%'
            AND LOWER(ws.value) NOT LIKE '%-- study and teaching%' AND LOWER(ws.value) NOT LIKE '%-- periodicals%'
            AND LOWER(ws.value) NOT LIKE '%novelists%' AND LOWER(ws.value) NOT LIKE '%novelty%')
        OR (ws.scheme = 'genre' AND (LOWER(ws.value) LIKE '%novel%' OR LOWER(ws.value) LIKE '%fiction%')
            AND LOWER(ws.value) NOT LIKE '%non-fiction%' AND LOWER(ws.value) NOT LIKE '%nonfiction%'
            AND LOWER(ws.value) NOT LIKE '%non fiction%')
        OR (ws.scheme = 'bookshelf' AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
            AND LOWER(ws.value) NOT LIKE '%non-fiction%' AND LOWER(ws.value) NOT LIKE '%nonfiction%'
            AND LOWER(ws.value) NOT LIKE '%non fiction%')
    )
)
AND NOT EXISTS (
    SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
        (ws.scheme IN ('genre', 'bookshelf')
            AND (LOWER(ws.value) LIKE '%non-fiction%' OR LOWER(ws.value) LIKE '%nonfiction%'
                 OR LOWER(ws.value) LIKE '%non fiction%'
                 OR LOWER(ws.value) IN (
                     'category: encyclopedias/dictionaries/reference',
                     'category: how to ...',
                     'category: cooking & drinking',
                     'category: law & criminology',
                     'category: teaching & education'
                 )))
        OR (ws.scheme = 'lcsh'
            AND (LOWER(ws.value) LIKE '%history and criticism%'
                 OR LOWER(ws.value) LIKE '%fiction -- technique%'
                 OR LOWER(ws.value) LIKE '%fiction -- authorship%'
                 OR LOWER(ws.value) LIKE '%fiction -- dictionaries%'
                 OR LOWER(ws.value) LIKE '%fiction -- bibliography%'))
        OR (ws.scheme = 'ml_form' AND LOWER(ws.value) = 'nonfiction')
        OR (ws.scheme = 'form' AND LOWER(ws.value) IN ('play', 'drama', 'tragedy', 'comedy', 'poem', 'epic poem'))
    )
)
"""

# Canonical novelists guaranteed to be queried if present in stylo_index with >= 2 works
CANONICAL_QIDS = {
    "Q5686",    # Charles Dickens
    "Q210740",  # Wilkie Collins
    "Q6882",    # James Joyce
    "Q40909",   # Virginia Woolf
    "Q36322",   # Jane Austen
    "Q131333",  # George Eliot
    "Q127332",  # Charlotte Brontë
    "Q233265",  # Anne Brontë
    "Q170509",  # Henry James
    "Q276032",  # Edith Wharton
    "Q132805",  # Thomas Hardy
    "Q318399",  # Anthony Trollope
    "Q167768",  # William Makepeace Thackeray
    "Q229226",  # Elizabeth Gaskell
    "Q4985",    # Herman Melville
    "Q69339",   # Nathaniel Hawthorne
    "Q16867",   # Edgar Allan Poe
    "Q7245",    # Mark Twain
    "Q23434",   # Ernest Hemingway
    "Q93354",   # F. Scott Fitzgerald
    "Q229480",  # Willa Cather
    "Q189119",  # E. M. Forster
    "Q34970",   # D. H. Lawrence
    "Q82925",   # Joseph Conrad
    "Q42511",   # H. G. Wells
    "Q35610",   # Arthur Conan Doyle
    "Q35064",   # Agatha Christie
    "Q207515",  # P. G. Wodehouse
    "Q34743",   # Rudyard Kipling
    "Q183167",  # G. K. Chesterton
    "Q30875",   # Oscar Wilde
    "Q36184",   # Bram Stoker
    "Q47152",   # Mary Shelley
    "Q231944",  # Ann Radcliffe
    "Q259530",  # Fanny Burney
    "Q237575",  # Maria Edgeworth
    "Q79025",   # Walter Scott
    "Q40946",   # Daniel Defoe
    "Q34190",   # Henry Fielding
    "Q295941",  # Samuel Richardson
    "Q356283",  # Tobias Smollett
    "Q218960",  # Laurence Sterne
    "Q1512",    # Robert Louis Stevenson
    "Q45765",   # Jack London
    "Q185696",  # Louisa May Alcott
    "Q273034",  # L. M. Montgomery
    "Q273196",  # Dorothy L. Sayers
    "Q318394",  # Katherine Mansfield
    "Q234931",  # Sinclair Lewis
    "Q134942",  # W. Somerset Maugham
    "Q333899",  # George Gissing
    "Q297631",  # William Dean Howells
    "Q336222",  # Stephen Crane
    "Q208568",  # Theodore Dreiser
    "Q311089",  # Kate Chopin
    "Q235418",  # Harriet Beecher Stowe
    "Q191845",  # James Fenimore Cooper
    "Q184226",  # Washington Irving
    "Q243068",  # Sheridan Le Fanu
    "Q271195",  # John Galsworthy
    "Q298791",  # Arnold Bennett
    "Q333251",  # Ford Madox Ford
    "Q315618",  # George Meredith
    "Q271186",  # Samuel Butler
    "Q244174",  # Lewis Carroll
    "Q243440",  # Mary Elizabeth Braddon
    "Q268905",  # Margaret Oliphant
    "Q456085",  # Charlotte Mary Yonge
    "Q991",     # Fyodor Dostoyevsky (translator control)
    "Q7243",    # Leo Tolstoy (translator control)
    "Q42831",   # Ivan Turgenev (translator control)
    "Q5685",    # Anton Chekhov (translator control)
    "Q38337",   # Alexandre Dumas (translator control)
    "Q535",     # Victor Hugo (translator control)
    "Q9711",    # Honoré de Balzac (translator control)
    "Q33977",   # Jules Verne (translator control)
    "Q504",     # Émile Zola (translator control)
    "Q43444",   # Gustave Flaubert (translator control)
    "Q5682",    # Miguel de Cervantes (translator control)
}


def load_stylo_work_ids(stylo_bin: Path) -> set[str]:
    wids: set[str] = set()
    with open(stylo_bin, "rb") as f:
        magic = f.read(4)
        assert magic == b"CDSM", f"unexpected magic {magic!r}"
        _ver, count, dim, mlen = struct.unpack("<HIHH", f.read(10))
        f.read(mlen)
        for _ in range(count):
            id_len = struct.unpack("<H", f.read(2))[0]
            wids.add(f.read(id_len).decode("utf-8"))
            f.read(dim)
    return wids


def select_candidate_authors(
    snap_dir: Path, top_downloads: int, top_prolific: int
) -> list[dict[str, Any]]:
    stylo_wids = load_stylo_work_ids(snap_dir / "stylometry" / "stylo_index_en.bin")
    conn = sqlite3.connect(snap_dir / "meta.sqlite")
    fic_wids = {r[0] for r in conn.execute(FICTION_SQL).fetchall()} & stylo_wids

    rows = conn.execute(
        """
        SELECT a.agent_id, a.name, a.birth_year, a.death_year, a.wikidata_qid, a.gender, a.nationality,
               w.work_id, w.total_downloads, m.word_count
        FROM works w
        JOIN work_agents wa ON w.work_id = wa.work_id AND wa.role = 'creator'
        JOIN agents a ON wa.agent_id = a.agent_id
        JOIN manifestations m ON w.best_manifestation_id = m.manifestation_id
        """
    ).fetchall()
    conn.close()

    # Solo works only
    work_author_counts: dict[str, set[str]] = {}
    for aid, _name, _by, _dy, _qid, _g, _nat, wid, _dl, _wc in rows:
        work_author_counts.setdefault(wid, set()).add(aid)
    solo_wids = {wid for wid, aids in work_author_counts.items() if len(aids) == 1}

    by_qid: dict[str, dict[str, Any]] = {}
    for aid, name, by, dy, qid, gender, nat, wid, dl, wc in rows:
        if not qid or wid not in fic_wids or wid not in solo_wids:
            continue
        low = (name or "").lower()
        if any(bad in low for bad in ("anonymous", "various", "unknown")):
            continue
        rec = by_qid.setdefault(
            qid,
            {
                "wikidata_qid": qid,
                "agent_id": aid,
                "names": {},
                "birth_year": by,
                "death_year": dy,
                "gender": gender,
                "nationality": nat,
                "work_ids": set(),
                "total_downloads": 0,
                "total_words": 0,
            },
        )
        rec["names"][name] = rec["names"].get(name, 0) + 1
        if wid not in rec["work_ids"]:
            rec["work_ids"].add(wid)
            rec["total_downloads"] += int(dl or 0)
            rec["total_words"] += int(wc or 0)
        if rec["birth_year"] is None and by is not None:
            rec["birth_year"] = by
        if rec["death_year"] is None and dy is not None:
            rec["death_year"] = dy
        if rec["gender"] is None and gender is not None:
            rec["gender"] = gender
        if rec["nationality"] is None and nat is not None:
            rec["nationality"] = nat

    authors = []
    for qid, rec in by_qid.items():
        if len(rec["work_ids"]) < 2:
            continue
        best_name = max(rec["names"].items(), key=lambda kv: kv[1])[0]
        authors.append(
            {
                "wikidata_qid": qid,
                "agent_id": rec["agent_id"],
                "name": best_name,
                "birth_year": rec["birth_year"],
                "death_year": rec["death_year"],
                "gender": rec["gender"],
                "nationality": rec["nationality"],
                "n_works": len(rec["work_ids"]),
                "total_downloads": rec["total_downloads"],
                "total_words": rec["total_words"],
            }
        )

    by_dl = sorted(authors, key=lambda r: r["total_downloads"], reverse=True)[:top_downloads]
    by_prol = sorted(authors, key=lambda r: (r["n_works"], r["total_downloads"]), reverse=True)[
        :top_prolific
    ]
    chosen_qids = {r["wikidata_qid"] for r in by_dl} | {r["wikidata_qid"] for r in by_prol} | CANONICAL_QIDS
    selected = [r for r in authors if r["wikidata_qid"] in chosen_qids]
    selected.sort(key=lambda r: r["total_downloads"], reverse=True)
    return selected


def query_wikidata_batch(session: requests.Session, qids: list[str]) -> dict[str, dict[str, Any]]:
    values = " ".join(f"wd:{q}" for q in qids)
    sparql = f"""
    SELECT ?item
           (SAMPLE(?img) AS ?image)
           (GROUP_CONCAT(DISTINCT ?wlangLabel; separator="|") AS ?writing_langs)
           (GROUP_CONCAT(DISTINCT ?slangLabel; separator="|") AS ?spoken_langs)
           (GROUP_CONCAT(DISTINCT ?citLabel; separator="|") AS ?citizenships)
           (SAMPLE(?genderLabel) AS ?gender)
           (SAMPLE(?birth) AS ?birth_date)
           (SAMPLE(?death) AS ?death_date)
           (GROUP_CONCAT(DISTINCT ?inst; separator="|") AS ?instances)
           (GROUP_CONCAT(DISTINCT ?movLabel; separator="|") AS ?movements)
    WHERE {{
      VALUES ?item {{ {values} }}
      OPTIONAL {{ ?item wdt:P18 ?img . }}
      OPTIONAL {{
        ?item wdt:P6886 ?wlang .
        ?wlang rdfs:label ?wlangLabel . FILTER(LANG(?wlangLabel) = "en")
      }}
      OPTIONAL {{
        ?item wdt:P1412 ?slang .
        ?slang rdfs:label ?slangLabel . FILTER(LANG(?slangLabel) = "en")
      }}
      OPTIONAL {{
        ?item wdt:P27 ?cit .
        ?cit rdfs:label ?citLabel . FILTER(LANG(?citLabel) = "en")
      }}
      OPTIONAL {{
        ?item wdt:P21 ?g .
        ?g rdfs:label ?genderLabel . FILTER(LANG(?genderLabel) = "en")
      }}
      OPTIONAL {{ ?item wdt:P569 ?birth . }}
      OPTIONAL {{ ?item wdt:P570 ?death . }}
      OPTIONAL {{ ?item wdt:P31 ?inst . }}
      OPTIONAL {{
        ?item wdt:P135 ?mov .
        ?mov rdfs:label ?movLabel . FILTER(LANG(?movLabel) = "en")
      }}
    }}
    GROUP BY ?item
    """
    for attempt in range(4):
        resp = session.get(
            SPARQL_ENDPOINT,
            params={"query": sparql, "format": "json"},
            headers={"Accept": "application/sparql-results+json"},
            timeout=60,
        )
        if resp.status_code == 200:
            break
        wait = 2.0 * (attempt + 1)
        print(f"  SPARQL HTTP {resp.status_code}, retrying in {wait:.0f}s...", flush=True)
        time.sleep(wait)
    resp.raise_for_status()
    data = resp.json()

    out: dict[str, dict[str, Any]] = {}
    for row in data["results"]["bindings"]:
        qid = row["item"]["value"].rsplit("/", 1)[-1]
        img_url = row.get("image", {}).get("value")
        commons_file = None
        if img_url and "Special:FilePath/" in img_url:
            commons_file = urllib.parse.unquote(img_url.split("Special:FilePath/", 1)[1])

        def _split(key: str) -> list[str]:
            raw = row.get(key, {}).get("value", "")
            return [x for x in raw.split("|") if x]

        inst_qids = [u.rsplit("/", 1)[-1] for u in _split("instances")]
        # Collective pseudonym (Q16017119) / group of humans (Q16334295) / writing duo (Q20856901) / house name (Q10648343)
        is_collective = any(
            q in {"Q16017119", "Q16334295", "Q20856901", "Q10648343", "Q1607826", "Q1046088"}
            for q in inst_qids
        ) and ("Q5" not in inst_qids)

        def _parse_year(key: str) -> int | None:
            val = row.get(key, {}).get("value", "")
            if not val:
                return None
            try:
                if val.startswith("-"):
                    return -int(val[1:5])
                return int(val[:4])
            except ValueError:
                return None

        out[qid] = {
            "commons_file": commons_file,
            "writing_languages": _split("writing_langs"),
            "spoken_languages": _split("spoken_langs"),
            "citizenships": _split("citizenships"),
            "wd_gender": row.get("gender", {}).get("value"),
            "wd_birth_year": _parse_year("birth_date"),
            "wd_death_year": _parse_year("death_date"),
            "is_collective_pseudonym": is_collective,
            "movements": _split("movements"),
        }
    return out


def fetch_commons_imageinfo(
    session: requests.Session, filenames: list[str]
) -> dict[str, dict[str, Any]]:
    """Query Wikimedia Commons API in batches for thumburl, license, and attribution."""
    results: dict[str, dict[str, Any]] = {}
    unique = list(dict.fromkeys(filenames))
    batch_size = 35
    for start in range(0, len(unique), batch_size):
        batch = unique[start : start + batch_size]
        titles = "|".join(f"File:{fn}" for fn in batch)
        for attempt in range(4):
            resp = session.get(
                COMMONS_API,
                params={
                    "action": "query",
                    "titles": titles,
                    "prop": "imageinfo",
                    "iiprop": "url|extmetadata|mime",
                    "iiurlwidth": "320",
                    "format": "json",
                },
                timeout=45,
            )
            if resp.status_code == 200:
                break
            time.sleep(2.0 * (attempt + 1))
        resp.raise_for_status()
        payload = resp.json()

        # Map normalized title back to original filename
        norm_map: dict[str, str] = {}
        for n in payload.get("query", {}).get("normalized", []):
            norm_map[n["to"]] = n["from"]

        pages = payload.get("query", {}).get("pages", {})
        for page in pages.values():
            title = page.get("title", "")
            orig_title = norm_map.get(title, title)
            orig_fn = orig_title[5:] if orig_title.startswith("File:") else orig_title
            norm_fn = title[5:] if title.startswith("File:") else title
            ii_list = page.get("imageinfo") or []
            if not ii_list:
                continue
            ii = ii_list[0]
            ext = ii.get("extmetadata") or {}
            info = {
                "thumb_url": ii.get("thumburl") or ii.get("url"),
                "full_url": ii.get("url"),
                "description_url": ii.get("descriptionurl"),
                "mime": ii.get("mime"),
                "license": (ext.get("LicenseShortName") or {}).get("value", "Unknown"),
                "artist": (ext.get("Artist") or {}).get("value", ""),
            }
            results[orig_fn] = info
            results[norm_fn] = info
            results[orig_fn.replace(" ", "_")] = info
            results[norm_fn.replace(" ", "_")] = info
        time.sleep(0.25)
    return results


def smart_portrait_crop(img: Image.Image) -> Image.Image:
    """Face-aware square crop: for vertical portraits, anchor near the upper third
    (18% from top) so heads and eyes remain centered rather than sliced."""
    img = ImageOps.exif_transpose(img).convert("RGB")
    w, h = img.size
    if h > w:
        top = int((h - w) * 0.18)
        box = (0, top, w, top + w)
    elif w > h:
        left = (w - h) // 2
        box = (left, 0, left + h, h)
    else:
        box = (0, 0, w, h)
    return img.crop(box)


def save_portrait_variants(raw_bytes: bytes, jpg_path: Path, webp_path: Path) -> bool:
    try:
        img = Image.open(io.BytesIO(raw_bytes))
        sq = smart_portrait_crop(img)
    except Exception:
        return False

    # 200x200 crisp JPEG for Corpus-DB author/work pages
    sq_200 = sq.resize((200, 200), Image.Resampling.LANCZOS)
    jpg_path.parent.mkdir(parents=True, exist_ok=True)
    sq_200.save(jpg_path, format="JPEG", quality=84, optimize=True, progressive=True)

    # 84x84 circular RGBA WebP for interactive scatter plots
    size = 84
    sq_small = sq.resize((size, size), Image.Resampling.LANCZOS).convert("RGBA")
    mask = Image.new("L", (size, size), 0)
    draw = ImageDraw.Draw(mask)
    draw.ellipse((1, 1, size - 2, size - 2), fill=255)
    sq_small.putalpha(mask)
    webp_path.parent.mkdir(parents=True, exist_ok=True)
    sq_small.save(webp_path, format="WEBP", quality=78, method=6)
    return True


def main() -> None:
    parser = argparse.ArgumentParser(description="Fetch Wikidata author portraits for Corpus-DB")
    parser.add_argument(
        "--snapshot",
        type=Path,
        default=Path("corpora/releases/2026-12-12-pg-v3"),
    )
    parser.add_argument("--top-downloads", type=int, default=320)
    parser.add_argument("--top-prolific", type=int, default=120)
    args = parser.parse_args()

    snap_dir: Path = args.snapshot
    portraits_dir = snap_dir / "portraits"
    thumbs_dir = portraits_dir / "thumbs"
    portraits_dir.mkdir(parents=True, exist_ok=True)
    thumbs_dir.mkdir(parents=True, exist_ok=True)

    candidates = select_candidate_authors(snap_dir, args.top_downloads, args.top_prolific)
    print(f"Selected {len(candidates)} candidate fiction authors with Wikidata QIDs", flush=True)

    session = requests.Session()
    session.headers.update({"User-Agent": USER_AGENT})

    # 1. Batch-query Wikidata SPARQL
    wd_meta: dict[str, dict[str, Any]] = {}
    qids = [a["wikidata_qid"] for a in candidates]
    for i in range(0, len(qids), 70):
        chunk = qids[i : i + 70]
        print(f"  Querying Wikidata SPARQL [{i+1}..{i+len(chunk)}/{len(qids)}]...", flush=True)
        wd_meta.update(query_wikidata_batch(session, chunk))
        time.sleep(0.4)

    # 2. Batch-query Wikimedia Commons imageinfo for all P18 files
    filenames = [
        m["commons_file"]
        for m in wd_meta.values()
        if m.get("commons_file")
    ]
    print(f"Found Wikidata P18 images for {len(filenames)}/{len(candidates)} authors", flush=True)
    commons_info = fetch_commons_imageinfo(session, filenames)

    # 3. Download and process portraits (skipping already-cached files)
    manifest: dict[str, dict[str, Any]] = {}
    downloaded = 0
    cached = 0
    failed = 0

    for a in candidates:
        qid = a["wikidata_qid"]
        wm = wd_meta.get(qid, {})
        cf = wm.get("commons_file")
        ci = commons_info.get(cf) or (commons_info.get(cf.replace(" ", "_")) if cf else None)

        jpg_path = portraits_dir / f"{qid}.jpg"
        webp_path = thumbs_dir / f"{qid}.webp"
        has_portrait = False

        if jpg_path.exists() and webp_path.exists() and jpg_path.stat().st_size > 500:
            has_portrait = True
            cached += 1
        elif ci and ci.get("thumb_url"):
            mime = (ci.get("mime") or "").lower()
            if mime.startswith("image/") and "svg" not in mime:
                ok = False
                for attempt in range(3):
                    try:
                        r = session.get(ci["thumb_url"], timeout=30)
                        if r.status_code == 200 and len(r.content) > 500:
                            ok = save_portrait_variants(r.content, jpg_path, webp_path)
                            break
                        if r.status_code in (429, 503):
                            time.sleep(2.5 * (attempt + 1))
                        else:
                            break
                    except Exception:
                        time.sleep(1.5)
                if ok:
                    has_portrait = True
                    downloaded += 1
                    if downloaded % 25 == 0:
                        print(f"  Downloaded & cropped {downloaded} portraits...", flush=True)
                    time.sleep(0.12)
                else:
                    failed += 1

        manifest[qid] = {
            "wikidata_qid": qid,
            "agent_id": a["agent_id"],
            "name": a["name"],
            "birth_year": a["birth_year"] or wm.get("wd_birth_year"),
            "death_year": a["death_year"] or wm.get("wd_death_year"),
            "gender": a["gender"] or wm.get("wd_gender"),
            "nationality": a["nationality"] or (wm.get("citizenships")[0] if wm.get("citizenships") else None),
            "citizenships": wm.get("citizenships", []),
            "writing_languages": wm.get("writing_languages", []),
            "spoken_languages": wm.get("spoken_languages", []),
            "movements": wm.get("movements", []),
            "is_collective_pseudonym": bool(wm.get("is_collective_pseudonym", False)),
            "has_portrait": has_portrait,
            "commons_file": cf,
            "commons_url": ci.get("description_url") if ci else None,
            "wikimedia_thumb_url": ci.get("thumb_url") if ci else None,
            "license": ci.get("license") if ci else None,
        }

    out_snap = portraits_dir / "portraits_manifest.json"
    out_enrich = Path("corpora/enrichment/author-portraits.json")
    payload = {
        "generated_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "total_authors": len(manifest),
        "with_portrait": sum(1 for v in manifest.values() if v["has_portrait"]),
        "authors": manifest,
    }
    out_snap.write_text(json.dumps(payload, indent=2, ensure_ascii=False), encoding="utf-8")
    out_enrich.parent.mkdir(parents=True, exist_ok=True)
    out_enrich.write_text(json.dumps(payload, indent=2, ensure_ascii=False), encoding="utf-8")
    print(
        f"Done! total={len(manifest)}, with_portrait={payload['with_portrait']} "
        f"(downloaded={downloaded}, cached={cached}, failed={failed})",
        flush=True,
    )


if __name__ == "__main__":
    main()
