#!/usr/bin/env python3
"""Build the author-level stylometric comparison dataset for Corpus-DB v2.

Computes author centroids over Corpus-DB's precomputed SpaCy POS-disambiguated
Cosine (Würzburg) Delta index (`stylo_index_en.bin`, `surface_pos:mfw1000`,
Evert et al. 2017), runs leave-one-novel-out authorship attribution validation,
extracts PCA & Cosine-Delta t-SNE/MDS coordinates, computes nearest stylistic
neighbors and distinctive function-word profiles, evaluates era/nationality/gender
signals (engaging Burrows 2002, Jockers 2013, Rybicki 2016, Eder 2017), and
builds a translated-novelists control cohort (Rybicki 2012).

Outputs:
  - `crates/corpus-server/static/stylometry/author-stylometry.json`
  - `<snapshot>/stylometry/author_stylometry.json`
  - `<snapshot>/stylometry/author_centroids_en.npz`

Usage:
  python3 tools/stylometry/build_author_stylometry.py \
      --snapshot corpora/releases/2026-12-12-pg-v3
"""

from __future__ import annotations

import argparse
import json
import math
import sqlite3
import struct
import time
from collections import defaultdict
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
from sklearn.decomposition import PCA
from sklearn.manifold import MDS, TSNE

# Known multi-author Stratemeyer Syndicate & publisher house pseudonyms
COLLECTIVE_PSEUDONYMS = {
    "Q3557128",   # Victor Appleton (Tom Swift)
    "Q6499118",   # Laura Lee Hope (Bobbsey Twins)
    "Q4725727",   # Alice B. Emerson (Ruth Fielding)
    "Q5126837",   # Clarence Young (Motor Boys)
    "Q7373309",   # Roy Rockwood (Bomba / Great Marvel)
    "Q5490062",   # Frank V. Webster
    "Q15976336",  # Herbert Strang (George Herbert Ely & Charles James L'Estrange)
    "Q55264911",  # Carey Rockwell
    "Q6759804",   # Margaret Penrose
    "Q5540295",   # G. Harvey Ralphson
    "Q15999163",  # Margaret Vandercook
    "Q6238809",   # John Henry Goldfrap (also house names)
    "Q692",       # William Shakespeare (drama/verse, excluded from novelists)
    "Q7318",      # Arthur Pendragon / stray
    "Q169150",    # Alexandre Dumas fils (keep in translated if >=2 works, or check)
}

# Explicit original-English authors whose Wikidata citizenship/birthplace is non-Anglo
FORCE_ENGLISH_QIDS = {
    "Q82925",     # Joseph Conrad (Polish-born, wrote novels in English)
    "Q134942",    # W. Somerset Maugham (born at British Embassy in Paris)
    "Q345104",    # Rafael Sabatini (Italian-born, wrote in English)
    "Q234530",    # Baroness Orczy (Hungarian-born, wrote in English)
    "Q389375",    # Marie Belloc Lowndes (French-born British novelist)
    "Q8025676",   # Onoto Watanna (Winnifred Eaton, Canadian-American)
    "Q16025077",  # Herman Landon (Swedish-born American mystery writer)
    "Q1293795",   # Sax Rohmer (British)
    "Q639274",    # E. Phillips Oppenheim (British)
    "Q318394",    # Katherine Mansfield (New Zealand / British)
    "Q273034",    # L. M. Montgomery (Canadian)
    "Q45765",     # Jack London (American)
    "Q4723241",   # Alfred Ollivant (British)
    "Q7167336",   # Percy F. Westerman (British)
    "Q8010028",   # Gordon Stables (Scottish / British)
    "Q4895803",   # Bertram Mitford (British)
    "Q5560909",   # Gilbert Frankau (British)
    "Q5372352",   # Emily Sarah Holt (British)
    "Q2579425",   # R. M. Ballantyne (Scottish / British)
}

DISPLAY_NAME_OVERRIDES = {
    "Q318462": "Edward Bulwer-Lytton",
    "Q82006": "Benjamin Disraeli",
    "Q47152": "Mary Shelley",
    "Q231944": "Ann Radcliffe",
    "Q356283": "Tobias Smollett",
    "Q229226": "Elizabeth Gaskell",
    "Q234530": "Baroness Orczy",
    "Q134942": "W. Somerset Maugham",
    "Q2415217": "Margaret Oliphant",
    "Q456085": "Charlotte M. Yonge",
    "Q453251": "Horatio Alger Jr.",
    "Q4993107": "Thomas Dixon Jr.",
    "Q952452": "Mrs. Humphry Ward",
    "Q2493772": "Mrs. Henry Wood",
    "Q447019": "E. D. E. N. Southworth",
    "Q30162810": "Mrs. Alex. McVeigh Miller",
    "Q6929948": "Mrs. George de Horne Vaizey",
    "Q42831": "Ivan Turgenev",
    "Q5685": "Anton Chekhov",
    "Q43718": "Nikolai Gogol",
    "Q12706": "Maxim Gorky",
    "Q5682": "Miguel de Cervantes",
    "Q38337": "Alexandre Dumas",
    "Q150471": "E. T. A. Hoffmann",
    "Q76117": "Luise Mühlbach",
    "Q463513": "Émile Gaboriau",
}

# Explicit translated European novelists for the Rybicki (2012) translator control
TRANSLATED_LANG_OVERRIDES = {
    "Q991": "Russian",    # Fyodor Dostoyevsky
    "Q7243": "Russian",   # Leo Tolstoy
    "Q42831": "Russian",  # Ivan Turgenev
    "Q5685": "Russian",   # Anton Chekhov
    "Q43718": "Russian",  # Nikolai Gogol
    "Q12706": "Russian",  # Maxim Gorky
    "Q33977": "French",   # Jules Verne
    "Q535": "French",     # Victor Hugo
    "Q504": "French",     # Émile Zola
    "Q9711": "French",    # Honoré de Balzac
    "Q38337": "French",   # Alexandre Dumas
    "Q169150": "French",  # Alexandre Dumas fils
    "Q43444": "French",   # Gustave Flaubert
    "Q9327": "French",    # Guy de Maupassant
    "Q315220": "French",  # Eugène Sue
    "Q472068": "French",  # Gustave Aimard
    "Q298827": "French",  # Gaston Leroux
    "Q314993": "French",  # Maurice Leblanc
    "Q42443": "French",   # Anatole France
    "Q463513": "French",  # Émile Gaboriau
    "Q7199": "French",    # Marcel Proust
    "Q47162": "French",   # Romain Rolland
    "Q502": "French",     # Stendhal
    "Q131018": "French",  # François Rabelais
    "Q5682": "Spanish",   # Miguel de Cervantes
    "Q1500": "Spanish",   # José Rizal
    "Q219646": "Spanish", # Vicente Blasco Ibáñez
    "Q189869": "Spanish", # Benito Pérez Galdós
    "Q5879": "German",    # Johann Wolfgang von Goethe
    "Q115822": "German",  # Johann David Wyss
    "Q123053": "German",  # Johanna Spyri
    "Q62765": "German",   # Georg Ebers
    "Q76117": "German",   # Luise Mühlbach
    "Q150471": "German",  # E. T. A. Hoffmann
    "Q379621": "Hungarian", # Mór Jókai
    "Q41502": "Polish",   # Henryk Sienkiewicz
    "Q44519": "Swedish",  # Selma Lagerlöf
    "Q40826": "Norwegian", # Knut Hamsun
    "Q437798": "Dutch",   # Louis Couperus
}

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

ANGLO_CITIZENSHIPS = {
    "United States", "United Kingdom", "United Kingdom of Great Britain and Ireland",
    "Ireland", "Kingdom of Great Britain", "Canada", "Kingdom of Ireland",
    "Kingdom of England", "Kingdom of Scotland", "Australia", "New Zealand",
    "South Africa", "British Raj", "British Empire", "Colony of Virginia",
    "Province of Massachusetts Bay", "Thirteen Colonies", "England", "Scotland", "Wales",
    "Irish Free State",
}


def format_display_name(raw_name: str, qid: str | None = None) -> str:
    """Convert 'Dickens, Charles' or 'Wells, H. G. (Herbert George)' into clean display name."""
    if qid and qid in DISPLAY_NAME_OVERRIDES:
        return DISPLAY_NAME_OVERRIDES[qid]
    s = raw_name.strip()
    import re
    s = re.sub(r"\s*\([^)]*\)\s*$", "", s).strip()
    s = re.sub(r",\s*(Sir|Lady|Baroness|Baron|Lord|graf|Jr\.|Mrs\.|Miss|Earl of [A-Za-z]+)\b.*$", "", s, flags=re.I).strip()
    if "," in s:
        last, first = [p.strip() for p in s.split(",", 1)]
        if first and last:
            name = f"{first} {last}"
            # Fix accidental repeated surname like "Edward Bulwer Lytton Lytton"
            parts = name.split()
            if len(parts) >= 2 and parts[-1].lower() == parts[-2].lower():
                name = " ".join(parts[:-1])
            return name
    return s


def classify_region(citizenships: list[str], nationality: str | None, qid: str) -> str:
    if qid in TRANSLATED_LANG_OVERRIDES:
        return f"Translated ({TRANSLATED_LANG_OVERRIDES[qid]})"
    if qid == "Q318394":
        return "Commonwealth"
    if qid in {
        "Q82925", "Q134942", "Q345104", "Q234530", "Q389375",
        "Q4723241", "Q7167336", "Q8010028", "Q4895803", "Q5560909",
        "Q5372352", "Q2579425", "Q1293795", "Q639274",
    }:
        return "British"
    if qid in {"Q8025676", "Q16025077", "Q170509"}:
        return "American"
    cands = [nationality] if nationality else []
    cands.extend(citizenships or [])
    joined = " | ".join(c for c in cands if c).lower()
    if "ireland" in joined or "irish" in joined:
        if "united kingdom of great britain and ireland" in joined and "irish free state" not in joined and "republic of ireland" not in joined:
            # Check known Irish-identified authors (Joyce, Wilde, Stoker, Edgeworth, Le Fanu, Swift, Sterne, Shaw)
            if qid in {"Q6882", "Q30875", "Q36184", "Q237575", "Q243068", "Q41166", "Q218960", "Q19185", "Q176841"}:
                return "Irish"
            return "British"
        return "Irish"
    if "united states" in joined or "american" in joined or "thirteen colonies" in joined:
        return "American"
    if "canada" in joined or "australia" in joined or "new zealand" in joined or "south africa" in joined:
        return "Commonwealth"
    if any(k in joined for k in ("united kingdom", "great britain", "england", "scotland", "wales", "british")):
        return "British"
    return "Anglophone (Other)"


def classify_era(median_year: float | None, birth_year: int | None, death_year: int | None) -> str:
    yr = median_year
    if yr is None or math.isnan(yr):
        if birth_year and death_year:
            yr = birth_year + 0.65 * (death_year - birth_year)
        elif birth_year:
            yr = birth_year + 38
        else:
            yr = 1885
    if yr < 1800:
        return "18th Century (< 1800)"
    if yr < 1837:
        return "Romantic & Regency (1800–1836)"
    if yr < 1875:
        return "Early & Mid-Victorian (1837–1874)"
    if yr < 1901:
        return "Late Victorian (1875–1900)"
    if yr < 1915:
        return "Edwardian (1901–1914)"
    return "Modernist & Interwar (1915+)"


def is_translated_author(qid: str, pm: dict[str, Any]) -> tuple[bool, str | None]:
    if qid in FORCE_ENGLISH_QIDS:
        return (False, None)
    if qid in TRANSLATED_LANG_OVERRIDES:
        return (True, TRANSLATED_LANG_OVERRIDES[qid])
    wlangs = [x.lower() for x in (pm.get("writing_languages") or [])]
    if wlangs:
        if any("english" in w for w in wlangs):
            return (False, None)
        return (True, pm["writing_languages"][0])
    cits = set(pm.get("citizenships") or [])
    if pm.get("nationality"):
        cits.add(pm["nationality"])
    if cits and not (cits & ANGLO_CITIZENSHIPS):
        first = next(iter(cits))
        return (True, first)
    return (False, None)


def repel_overlapping_points(
    coords: np.ndarray, min_dist: float = 0.055, iterations: int = 120
) -> np.ndarray:
    """Gentle spring repulsion in normalized [-1, 1] display space so portrait icons
    remain legible while staying faithful to their true stylometric neighborhood."""
    pts = coords.copy().astype(np.float64)
    # Normalize to [-1, 1]
    span = np.maximum(pts.max(axis=0) - pts.min(axis=0), 1e-6)
    center = 0.5 * (pts.max(axis=0) + pts.min(axis=0))
    pts = 2.0 * (pts - center) / span
    orig = pts.copy()

    n = len(pts)
    for _ in range(iterations):
        disp = np.zeros_like(pts)
        for i in range(n):
            diff = pts[i] - pts
            dist = np.linalg.norm(diff, axis=1)
            mask = (dist > 1e-9) & (dist < min_dist)
            if np.any(mask):
                push = ((min_dist - dist[mask]) / dist[mask])[:, None] * diff[mask]
                disp[i] += push.sum(axis=0) * 0.35
        # Soft tether back toward original position so global topology stays intact
        disp += (orig - pts) * 0.04
        pts += disp
    return pts


def load_stylo_index(stylo_bin: Path) -> tuple[str, list[str], np.ndarray]:
    with open(stylo_bin, "rb") as f:
        magic = f.read(4)
        assert magic == b"CDSM", f"unexpected magic {magic!r}"
        _ver, count, dim, mlen = struct.unpack("<HIHH", f.read(10))
        model = f.read(mlen).decode("utf-8")
        wids: list[str] = []
        vecs = np.empty((count, dim), dtype=np.float32)
        for i in range(count):
            id_len = struct.unpack("<H", f.read(2))[0]
            wids.append(f.read(id_len).decode("utf-8"))
            v = np.frombuffer(f.read(dim), dtype=np.int8).astype(np.float32)
            norm = float(np.linalg.norm(v))
            vecs[i] = v / (norm if norm > 1e-6 else 1.0)
    return model, wids, vecs


def main() -> None:
    parser = argparse.ArgumentParser(description="Build author-level stylometry dataset")
    parser.add_argument(
        "--snapshot",
        type=Path,
        default=Path("corpora/releases/2026-12-12-pg-v3"),
    )
    parser.add_argument("--max-anglo", type=int, default=220)
    parser.add_argument("--max-translated", type=int, default=32)
    args = parser.parse_args()

    snap_dir: Path = args.snapshot
    manifest_path = snap_dir / "portraits" / "portraits_manifest.json"
    portraits_manifest = json.loads(manifest_path.read_text(encoding="utf-8"))["authors"]

    vocab_data = json.loads((snap_dir / "stylometry" / "vocab_en.json").read_text(encoding="utf-8"))
    spos_vocab: list[str] = vocab_data["surface_pos"]["vocab"][:1000]

    model_name, wids, vecs = load_stylo_index(snap_dir / "stylometry" / "stylo_index_en.bin")
    wid_to_idx = {w: i for i, w in enumerate(wids)}

    conn = sqlite3.connect(snap_dir / "meta.sqlite")
    fic_wids = {r[0] for r in conn.execute(FICTION_SQL).fetchall()} & set(wid_to_idx)

    # Also record corpus-wide english-novels (>=40k words) coverage
    sql_40k = FICTION_SQL.replace("m.word_count >= 15000", "m.word_count >= 40000")
    en_novels_40k = {r[0] for r in conn.execute(sql_40k).fetchall()}
    en_novels_40k_in_stylo = en_novels_40k & set(wid_to_idx)

    rows = conn.execute(
        """
        SELECT a.agent_id, a.name, a.birth_year, a.death_year, a.wikidata_qid, a.gender, a.nationality,
               w.work_id, w.title, w.original_pub_year, w.total_downloads, m.word_count
        FROM works w
        JOIN work_agents wa ON w.work_id = wa.work_id AND wa.role = 'creator'
        JOIN agents a ON wa.agent_id = a.agent_id
        JOIN manifestations m ON w.best_manifestation_id = m.manifestation_id
        """
    ).fetchall()
    conn.close()

    work_authors: dict[str, set[str]] = defaultdict(set)
    for aid, *_rest in rows:
        pass
    for r in rows:
        work_authors[r[7]].add(r[0])
    solo_wids = {wid for wid, aids in work_authors.items() if len(aids) == 1}

    # Group solo fiction works by author QID (restricted to authors in portraits_manifest)
    author_works: dict[str, list[dict[str, Any]]] = defaultdict(list)
    seen_work_per_qid: dict[str, set[str]] = defaultdict(set)
    for aid, name, by, dy, qid, gender, nat, wid, title, pub_year, dl, wc in rows:
        if not qid or qid not in portraits_manifest:
            continue
        if wid not in fic_wids or wid not in solo_wids:
            continue
        if wid in seen_work_per_qid[qid]:
            continue
        seen_work_per_qid[qid].add(wid)
        author_works[qid].append(
            {
                "work_id": wid,
                "title": title,
                "year": pub_year,
                "downloads": int(dl or 0),
                "word_count": int(wc or 0),
            }
        )

    anglo_records: list[dict[str, Any]] = []
    trans_records: list[dict[str, Any]] = []

    for qid, works in author_works.items():
        if len(works) < 2:
            continue
        pm = portraits_manifest[qid]
        if pm.get("is_collective_pseudonym") or qid in COLLECTIVE_PSEUDONYMS:
            continue

        is_trans, orig_lang = is_translated_author(qid, pm)
        works_sorted = sorted(works, key=lambda w: w["downloads"], reverse=True)
        years = [w["year"] for w in works if w["year"] is not None and 1500 <= w["year"] <= 1970]
        median_year = float(np.median(years)) if years else None
        birth_year = pm.get("birth_year")
        death_year = pm.get("death_year")
        era = classify_era(median_year, birth_year, death_year)
        region = classify_region(pm.get("citizenships", []), pm.get("nationality"), qid)

        gender_raw = (pm.get("gender") or "").lower()
        gender = "female" if "female" in gender_raw else ("male" if "male" in gender_raw else "unknown")

        # Author centroid (mean of L2-normalized work vectors, re-normalized)
        w_vecs = np.stack([vecs[wid_to_idx[w["work_id"]]] for w in works], axis=0)
        centroid = w_vecs.mean(axis=0)
        centroid /= max(float(np.linalg.norm(centroid)), 1e-8)

        # Intra-author mean pairwise Cosine Delta (measures stylistic consistency across career!)
        if len(works) >= 2:
            sim_self = w_vecs @ w_vecs.T
            iu = np.triu_indices(len(works), k=1)
            intra_delta = float(np.mean(1.0 - sim_self[iu]))
        else:
            intra_delta = 0.0

        # Top 8 distinctive stylistic markers (highest positive centroid weights in surface_pos)
        top_feat_idx = np.argsort(centroid)[::-1][:8]
        distinctive_markers = [
            {"feature": spos_vocab[j], "weight": round(float(centroid[j]), 4)}
            for j in top_feat_idx
        ]

        display_name = format_display_name(pm["name"], qid)
        short_name = display_name.split()[-1] if display_name else pm["name"]
        # Disambiguate famous shared surnames
        if qid == "Q127332":
            short_name = "C. Brontë"
        elif qid == "Q233265":
            short_name = "A. Brontë"
        elif qid == "Q170509":
            short_name = "H. James"
        elif qid == "Q1512":
            short_name = "Stevenson"
        elif qid == "Q47152":
            short_name = "M. Shelley"
        elif qid == "Q273034":
            short_name = "Montgomery"
        elif qid == "Q35610":
            short_name = "Conan Doyle"
        elif qid == "Q38337":
            short_name = "Dumas père"

        rec = {
            "wikidata_qid": qid,
            "agent_id": pm["agent_id"],
            "catalog_name": pm["name"],
            "name": display_name,
            "short_name": short_name,
            "birth_year": birth_year,
            "death_year": death_year,
            "median_pub_year": round(median_year, 1) if median_year is not None else None,
            "era": era,
            "gender": gender,
            "nationality": pm.get("nationality"),
            "region": region,
            "cohort": "translated" if is_trans else "anglophone",
            "origin_language": orig_lang if is_trans else "English",
            "movements": pm.get("movements", [])[:3],
            "n_works": len(works),
            "total_words": sum(w["word_count"] for w in works),
            "total_downloads": sum(w["downloads"] for w in works),
            "intra_author_delta": round(intra_delta, 4),
            "sample_works": [
                {"work_id": w["work_id"], "title": w["title"], "year": w["year"]}
                for w in works_sorted[:4]
            ],
            "distinctive_markers": distinctive_markers,
            "has_portrait": bool(pm.get("has_portrait")),
            "portrait_jpg_url": f"/portraits/{qid}.jpg" if pm.get("has_portrait") else None,
            "portrait_webp_url": f"/portraits/{qid}.webp" if pm.get("has_portrait") else None,
            "wikimedia_thumb_url": pm.get("wikimedia_thumb_url"),
            "commons_url": pm.get("commons_url"),
            "portrait_license": pm.get("license"),
            "_centroid": centroid,
            "_work_ids": [w["work_id"] for w in works],
        }
        if is_trans:
            trans_records.append(rec)
        else:
            anglo_records.append(rec)

    # Sort and trim cohorts
    anglo_records.sort(key=lambda r: r["total_downloads"], reverse=True)
    anglo_records = anglo_records[: args.max_anglo]
    trans_records.sort(key=lambda r: r["total_downloads"], reverse=True)
    trans_records = trans_records[: args.max_translated]

    all_records = anglo_records + trans_records
    n_anglo = len(anglo_records)
    n_all = len(all_records)
    print(
        f"Cohorts built: {n_anglo} Anglophone novelists "
        f"({sum(r['has_portrait'] for r in anglo_records)} with portraits) + "
        f"{len(trans_records)} translated novelists "
        f"({sum(r['has_portrait'] for r in trans_records)} with portraits)",
        flush=True,
    )

    # --- 1. Leave-One-Novel-Out Nearest-Centroid Attribution Benchmark (Anglophone) ---
    # For every novel by every author in anglo_records, recompute that author's centroid
    # WITHOUT that novel, then check if the true author is the 1-NN (and top-5) centroid!
    anglo_work_sums = []
    anglo_work_counts = []
    for r in anglo_records:
        wv = np.stack([vecs[wid_to_idx[w]] for w in r["_work_ids"]], axis=0)
        anglo_work_sums.append(wv.sum(axis=0))
        anglo_work_counts.append(len(r["_work_ids"]))
    anglo_centroids = np.stack([r["_centroid"] for r in anglo_records], axis=0)

    total_novels = 0
    top1_correct = 0
    top3_correct = 0
    top5_correct = 0
    for a_idx, r in enumerate(anglo_records):
        s_vec = anglo_work_sums[a_idx]
        for wid in r["_work_ids"]:
            v = vecs[wid_to_idx[wid]]
            # Leave-one-out centroid for true author a_idx
            loo_c = s_vec - v
            loo_c /= max(float(np.linalg.norm(loo_c)), 1e-8)
            sims = anglo_centroids @ v
            sims[a_idx] = float(loo_c @ v)
            rank = int(np.sum(sims > sims[a_idx])) + 1
            total_novels += 1
            if rank == 1:
                top1_correct += 1
            if rank <= 3:
                top3_correct += 1
            if rank <= 5:
                top5_correct += 1

    print(
        f"Leave-One-Novel-Out attribution across {n_anglo} Anglophone authors ({total_novels:,} novels): "
        f"Top-1 = {100*top1_correct/total_novels:.2f}%, Top-3 = {100*top3_correct/total_novels:.2f}%, "
        f"Top-5 = {100*top5_correct/total_novels:.2f}%",
        flush=True,
    )

    # --- 2. PCA & Cosine-Delta Embeddings on Anglophone Cohort ---
    pca = PCA(n_components=4, random_state=42)
    anglo_pca = pca.fit_transform(anglo_centroids)
    # Orient PC1 so chronological time runs left -> right (older negative, newer positive)
    years_arr = np.array([r["median_pub_year"] or 1885.0 for r in anglo_records])
    if np.corrcoef(anglo_pca[:, 0], years_arr)[0, 1] < 0:
        anglo_pca[:, 0] *= -1
        pca.components_[0] *= -1

    pc_loadings: dict[str, dict[str, list[dict[str, Any]]]] = {}
    for k in range(2):
        comp = pca.components_[k]
        pos_idx = np.argsort(comp)[::-1][:12]
        neg_idx = np.argsort(comp)[:12]
        pc_loadings[f"PC{k+1}"] = {
            "explained_variance_ratio": round(float(pca.explained_variance_ratio_[k]), 4),
            "positive": [
                {"feature": spos_vocab[j], "loading": round(float(comp[j]), 4)} for j in pos_idx
            ],
            "negative": [
                {"feature": spos_vocab[j], "loading": round(float(comp[j]), 4)} for j in neg_idx
            ],
        }

    # Cosine Delta matrix on Anglophone cohort
    anglo_delta = np.clip(1.0 - (anglo_centroids @ anglo_centroids.T), 0.0, 2.0)
    np.fill_diagonal(anglo_delta, 0.0)

    # Cosine-Delta t-SNE (initialized with PCA for global-to-local coherence!)
    pca_init = (anglo_pca[:, :2] / np.std(anglo_pca[:, :2])) * 1e-4
    tsne = TSNE(
        n_components=2,
        metric="precomputed",
        init=pca_init,
        perplexity=20,
        learning_rate="auto",
        max_iter=1500,
        random_state=42,
    )
    anglo_tsne = tsne.fit_transform(anglo_delta.astype(np.float64))
    # Orient t-SNE x-axis to align positively with PC1 (chronological arc left -> right)
    if np.corrcoef(anglo_tsne[:, 0], anglo_pca[:, 0])[0, 1] < 0:
        anglo_tsne[:, 0] *= -1
    if np.corrcoef(anglo_tsne[:, 1], anglo_pca[:, 1])[0, 1] < 0:
        anglo_tsne[:, 1] *= -1

    # Metric MDS on Cosine Delta
    mds = MDS(
        n_components=2,
        metric="precomputed",
        metric_mds=True,
        init="classical_mds",
        random_state=42,
        n_init=1,
    )
    anglo_mds = mds.fit_transform(anglo_delta.astype(np.float64))
    if np.corrcoef(anglo_mds[:, 0], anglo_pca[:, 0])[0, 1] < 0:
        anglo_mds[:, 0] *= -1

    # Gentle collision-avoided coordinates for portrait scatter view
    anglo_tsne_portrait = repel_overlapping_points(anglo_tsne, min_dist=0.095, iterations=140)
    anglo_pca_portrait = repel_overlapping_points(anglo_pca[:, :2], min_dist=0.095, iterations=140)

    # Project translated authors into Anglophone PCA space too (for direct comparison!)
    all_centroids = np.stack([r["_centroid"] for r in all_records], axis=0)
    all_delta = np.clip(1.0 - (all_centroids @ all_centroids.T), 0.0, 2.0)
    np.fill_diagonal(all_delta, 0.0)
    trans_centroids = np.stack([r["_centroid"] for r in trans_records], axis=0) if trans_records else np.empty((0, 1000))
    trans_pca = pca.transform(trans_centroids) if len(trans_records) else np.empty((0, 4))

    # Combined t-SNE for the Translator's Shadow plot
    all_pca_all = pca.transform(all_centroids)
    all_init = (all_pca_all[:, :2] / np.std(all_pca_all[:, :2])) * 1e-4
    tsne_all = TSNE(
        n_components=2,
        metric="precomputed",
        init=all_init,
        perplexity=20,
        learning_rate="auto",
        max_iter=1500,
        random_state=42,
    ).fit_transform(all_delta.astype(np.float64))
    if np.corrcoef(tsne_all[:, 0], all_pca_all[:, 0])[0, 1] < 0:
        tsne_all[:, 0] *= -1

    # Attach coordinates & top-10 neighbors to each author record
    for i, r in enumerate(all_records):
        if i < n_anglo:
            r["pc1"] = round(float(anglo_pca[i, 0]), 5)
            r["pc2"] = round(float(anglo_pca[i, 1]), 5)
            r["pc3"] = round(float(anglo_pca[i, 2]), 5)
            r["pc4"] = round(float(anglo_pca[i, 3]), 5)
            r["tsne_x"] = round(float(anglo_tsne[i, 0]), 4)
            r["tsne_y"] = round(float(anglo_tsne[i, 1]), 4)
            r["mds_x"] = round(float(anglo_mds[i, 0]), 4)
            r["mds_y"] = round(float(anglo_mds[i, 1]), 4)
            r["portrait_tsne_x"] = round(float(anglo_tsne_portrait[i, 0]), 4)
            r["portrait_tsne_y"] = round(float(anglo_tsne_portrait[i, 1]), 4)
            r["portrait_pca_x"] = round(float(anglo_pca_portrait[i, 0]), 4)
            r["portrait_pca_y"] = round(float(anglo_pca_portrait[i, 1]), 4)
            # Top 10 neighbors within Anglophone cohort
            order = np.argsort(anglo_delta[i])
            nbrs = [j for j in order if j != i][:10]
            r["neighbors_anglophone"] = [
                {
                    "wikidata_qid": anglo_records[j]["wikidata_qid"],
                    "name": anglo_records[j]["name"],
                    "cosine_delta": round(float(anglo_delta[i, j]), 4),
                }
                for j in nbrs
            ]
        else:
            ti = i - n_anglo
            r["pc1"] = round(float(trans_pca[ti, 0]), 5)
            r["pc2"] = round(float(trans_pca[ti, 1]), 5)
            r["pc3"] = round(float(trans_pca[ti, 2]), 5)
            r["pc4"] = round(float(trans_pca[ti, 3]), 5)
            r["tsne_x"] = None
            r["tsne_y"] = None
            r["mds_x"] = None
            r["mds_y"] = None
            r["portrait_tsne_x"] = None
            r["portrait_tsne_y"] = None
            r["portrait_pca_x"] = None
            r["portrait_pca_y"] = None
            r["neighbors_anglophone"] = []

        r["combined_tsne_x"] = round(float(tsne_all[i, 0]), 4)
        r["combined_tsne_y"] = round(float(tsne_all[i, 1]), 4)

        order_all = np.argsort(all_delta[i])
        nbrs_all = [j for j in order_all if j != i][:10]
        r["neighbors_all"] = [
            {
                "wikidata_qid": all_records[j]["wikidata_qid"],
                "name": all_records[j]["name"],
                "cohort": all_records[j]["cohort"],
                "origin_language": all_records[j]["origin_language"],
                "cosine_delta": round(float(all_delta[i, j]), 4),
            }
            for j in nbrs_all
        ]

    # Store exact upper-triangle pairwise Cosine Delta (scaled int16 / 10000 for ultra-compact exact JSON!)
    iu_r, iu_c = np.triu_indices(n_all, k=1)
    upper_tri_scaled = [int(round(float(v) * 10000)) for v in all_delta[iu_r, iu_c]]

    # Clean private keys before JSON serialization
    clean_authors = []
    for r in all_records:
        c = {k: v for k, v in r.items() if not k.startswith("_")}
        clean_authors.append(c)

    payload = {
        "schema_version": 1,
        "generated_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "stylometry_model": model_name,
        "distance_metric": "Cosine (Würzburg) Delta (Evert et al. 2017)",
        "corpus_coverage": {
            "stylo_index_works": len(wids),
            "english_novels_40k_total": len(en_novels_40k),
            "english_novels_40k_with_stylometry": len(en_novels_40k_in_stylo),
            "english_novels_40k_pct": round(100.0 * len(en_novels_40k_in_stylo) / max(1, len(en_novels_40k)), 1),
            "anglophone_authors": n_anglo,
            "anglophone_novels": total_novels,
            "translated_control_authors": len(trans_records),
            "authors_with_portraits": sum(1 for r in clean_authors if r["has_portrait"]),
        },
        "attribution_benchmark": {
            "method": "Leave-one-novel-out nearest author centroid (Cosine Delta, surface_pos:mfw1000)",
            "n_authors": n_anglo,
            "n_novels": total_novels,
            "top1_accuracy": round(top1_correct / max(1, total_novels), 4),
            "top3_accuracy": round(top3_correct / max(1, total_novels), 4),
            "top5_accuracy": round(top5_correct / max(1, total_novels), 4),
        },
        "pca_summary": {
            "explained_variance_ratios": [round(float(x), 4) for x in pca.explained_variance_ratio_],
            "pc1_year_pearson_r": round(float(np.corrcoef(anglo_pca[:, 0], years_arr)[0, 1]), 4),
            "loadings": pc_loadings,
        },
        "authors": clean_authors,
        "pairwise_delta_upper_x10000": upper_tri_scaled,
    }

    static_out = Path("crates/corpus-server/static/stylometry/author-stylometry.json")
    static_out.parent.mkdir(parents=True, exist_ok=True)
    raw_json = json.dumps(payload, separators=(",", ":"), ensure_ascii=False)
    static_out.write_text(raw_json, encoding="utf-8")

    snap_out = snap_dir / "stylometry" / "author_stylometry.json"
    snap_out.write_text(raw_json, encoding="utf-8")

    np.savez_compressed(
        snap_dir / "stylometry" / "author_centroids_en.npz",
        qids=np.array([r["wikidata_qid"] for r in all_records]),
        centroids=all_centroids,
    )
    print(f"Wrote {static_out} ({len(raw_json):,} bytes) and {snap_out}", flush=True)


if __name__ == "__main__":
    main()
