#!/usr/bin/env python3
"""Build the diachronic stylometry and macro-etymology dataset for Henry James
(27 chronological solo novels & novellas, 1871–1917).

Computes:
  1. Macro-etymological Germanic vs. Latinate/Romance proportions (all tokens and
     content words) via Gerard de Melo's Etymological WordNet (`etymologies.json`),
     following Jonathan Reeve's `macro-etym` methodology.
  2. Diachronic stylometry (250-MFW Cosine Delta chronological matrix, 2D PCA via
     scikit-learn, and top Early- vs. Late-James career-drift markers).
  3. Syntactic complexity & 1897 dictation-shift markers (abbreviation-aware mean
     sentence length, commas, semicolons, em-dashes, contractions, and epistemic
     hedges/modals per 1,000 words).
  4. Macro-etymological passage extraction surfacing Henry James's most Latinate
     and most Anglo-Saxon substantive paragraphs for literary close reading.

Outputs:
  - `crates/corpus-server/static/stylometry/henry-james.json`
  - `<snapshot>/stylometry/henry_james.json`
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import subprocess
import time
from pathlib import Path
from typing import Any

import numpy as np
from scipy import stats
from sklearn.decomposition import PCA
from sklearn.metrics.pairwise import cosine_distances

TOK_RE = re.compile(r"[A-Za-z]+")
ABBREV_RE = re.compile(
    r"\b(?:Mr|Mrs|Ms|Dr|St|Rev|Gen|Col|Capt|Lieut|Prof|Hon|Jr|Sr|vs|etc|i\.e|e\.g)\.",
    re.I,
)
CONTR_RE = re.compile(
    r"\b(?:don|didn|doesn|wasn|weren|isn|aren|can|couldn|wouldn|shouldn|won|haven|hasn|hadn|i|it|he|she|that|there|you|we|they)['’](?:t|m|ve|d|ll|s|re)\b",
    re.I,
)

# Epistemic hedges, negatives, and modal qualifiers highlighted by Watt (1960) & Chatman (1972)
HEDGES = {
    "if", "not", "never", "would", "might", "could", "quite", "rather",
    "just", "really", "perhaps", "almost", "though", "whether", "yet", "still",
}

GERMANIC = {
    "ang", "enm", "gem", "gem-pro", "non", "deu", "nld", "dum", "gml", "gmh",
    "goh", "got", "osx", "ofs", "sco", "swe", "dan", "nor", "isl", "fry", "nds", "yid",
}
LATINATE = {
    "lat", "fro", "frm", "fra", "xno", "roa", "roa-opt", "ita", "spa", "por",
    "oci", "cat", "pro", "ron", "la", "fr", "it", "es", "pt",
}
GREEK = {"grc", "ell", "gkm", "grk-pro"}

# Core Old English function words (always Germanic; excluded when measuring content-word register)
OE_CORE = {
    "the", "and", "of", "to", "a", "in", "that", "is", "was", "he", "for", "it", "with", "as", "his",
    "on", "be", "at", "by", "i", "this", "had", "not", "are", "but", "from", "or", "have", "an",
    "they", "which", "one", "you", "were", "her", "all", "she", "there", "would", "their", "we",
    "him", "been", "has", "when", "who", "will", "more", "no", "if", "out", "so", "said", "what",
    "up", "its", "about", "into", "than", "them", "can", "only", "other", "new", "some", "could",
    "time", "these", "two", "may", "then", "do", "first", "any", "my", "now", "such", "like", "our",
    "over", "man", "me", "even", "most", "made", "after", "also", "did", "many", "before", "must",
    "through", "back", "years", "where", "much", "your", "way", "well", "down", "should", "because",
    "each", "just", "those", "people", "how", "too", "little", "good", "own", "see", "men", "work",
    "long", "get", "here", "between", "both", "life", "being", "under", "never", "day", "same",
    "another", "know", "while", "last", "might", "us", "great", "old", "year", "off", "come", "since",
    "against", "go", "came", "right", "used", "take", "three", "himself", "herself", "myself",
    "without", "again", "still", "every", "always", "upon", "nothing", "something", "everything",
    "anything", "thought", "looked", "felt", "knew", "seemed", "found", "told", "asked", "went",
    "took", "gave", "saw", "heard", "spoke", "stood", "sat", "held", "left", "kept", "let", "put",
    "set", "got", "brought", "began", "shall", "ought", "does", "done", "having", "whom", "whose",
    "though", "yet", "nor", "else", "ever", "whose", "within", "toward", "towards", "among",
}


def build_etym_lookup(etym_json_path: Path) -> dict[str, str]:
    etym_raw = json.loads(etym_json_path.read_text(encoding="utf-8"))
    memo: dict[tuple[str, str], str | None] = {}

    def classify(word: str, lang: str = "eng", depth: int = 0) -> str | None:
        key = (lang, word)
        if key in memo:
            return memo[key]
        if depth > 6:
            return None
        if lang in LATINATE:
            memo[key] = "Latinate"
            return "Latinate"
        if lang in GREEK:
            memo[key] = "Greek"
            return "Greek"
        if lang in GERMANIC and lang != "enm":
            memo[key] = "Germanic"
            return "Germanic"
        entries = etym_raw.get(lang, {}).get(word)
        if not entries:
            if lang == "enm":
                memo[key] = "Germanic"
                return "Germanic"
            return None
        memo[key] = None
        fams: list[str] = []
        for item in entries:
            for w2, l2 in item.items():
                if w2.startswith("-") or w2.endswith("-"):
                    continue
                f = classify(w2.lower(), l2, depth + 1)
                if f:
                    fams.append(f)
        res = None
        if "Latinate" in fams:
            res = "Latinate"
        elif "Greek" in fams:
            res = "Greek"
        elif "Germanic" in fams:
            res = "Germanic"
        elif lang == "enm":
            res = "Germanic"
        memo[key] = res
        return res

    eng_fam: dict[str, str] = {}
    for w in etym_raw.get("eng", {}):
        wl = w.lower()
        if wl.isalpha():
            f = classify(wl, "eng", 0)
            if f:
                eng_fam[wl] = f
    for w in OE_CORE:
        eng_fam.setdefault(w, "Germanic")
    return eng_fam


def make_lookup_fn(eng_fam: dict[str, str]):
    cache: dict[str, str | None] = {}

    def lookup(w: str) -> str | None:
        if w in cache:
            return cache[w]
        if w in eng_fam:
            cache[w] = eng_fam[w]
            return eng_fam[w]
        for suf, rep in (
            ("ies", "y"), ("ied", "y"), ("ing", ""), ("ing", "e"),
            ("ed", ""), ("ed", "e"), ("es", ""), ("s", ""),
            ("ly", ""), ("ness", ""), ("ment", ""), ("er", ""), ("est", ""),
        ):
            if len(w) > len(suf) + 2 and w.endswith(suf):
                cand = w[: -len(suf)] + rep
                if cand in eng_fam:
                    cache[w] = eng_fam[cand]
                    return eng_fam[cand]
        cache[w] = None
        return None

    return lookup


def load_mids_text(conn: sqlite3.Connection, snap_dir: Path, mids: list[str]) -> str:
    parts: list[str] = []
    for mid in mids:
        sha = conn.execute(
            "SELECT segments_blob_sha256 FROM manifestations WHERE manifestation_id = ?", [mid]
        ).fetchone()[0]
        raw = subprocess.check_output(["zstd", "-dc", str(snap_dir / "blobs" / sha[:2] / f"{sha}.zst")])
        segs = json.loads(raw)
        parts.append("\n\n".join(s.get("text", "") for s in segs if s.get("division") == "bodymatter"))
    return "\n\n".join(parts)


def main() -> None:
    parser = argparse.ArgumentParser(description="Build Henry James diachronic stylometry & macro-etymology bundle")
    parser.add_argument("--snapshot", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    parser.add_argument("--etym-json", type=Path, default=Path("corpora/enrichment/etymology/etymologies.json"))
    args = parser.parse_args()

    snap_dir: Path = args.snapshot
    conn = sqlite3.connect(snap_dir / "meta.sqlite")

    print("Building Etymological WordNet lookup...", flush=True)
    eng_fam = build_etym_lookup(args.etym_json)
    lookup_fam = make_lookup_fn(eng_fam)

    vocab_en = json.loads((snap_dir / "stylometry" / "vocab_en.json").read_text(encoding="utf-8"))
    v250 = vocab_en["surface_lower"]["vocab"][:250]
    mu250 = np.array(vocab_en["surface_lower"]["mean"][:250], dtype=np.float64)
    sd250 = np.array(vocab_en["surface_lower"]["std"][:250], dtype=np.float64)
    sd250[sd250 < 1e-9] = 1.0
    v_map = {w: i for i, w in enumerate(v250)}

    def best_mid(wid: str) -> str:
        return conn.execute("SELECT best_manifestation_id FROM works WHERE work_id = ?", [wid]).fetchone()[0]

    # 27 chronological solo novels & novellas (1871–1917); excludes non-fiction & collaborative The Whole Family
    # Note: Daisy Miller uses prose novella pg:208 (not 1883 stage adaptation); 2-volume PG editions are joined.
    specs = [
        (1871, "Early", False, "wd:Q3080495", "Watch and Ward", [best_mid("wd:Q3080495")]),
        (1874, "Early", False, "wd:Q6726354", "Madame de Mauves", [best_mid("wd:Q6726354")]),
        (1875, "Early", False, "wd:Q3079804", "Roderick Hudson", [best_mid("wd:Q3079804")]),
        (1877, "Early", False, "wd:Q3080503", "The American", [best_mid("wd:Q3080503")]),
        (1878, "Early", False, "wd:Q7474518", "The Europeans", [best_mid("wd:Q7474518")]),
        (1878, "Early", False, "wd:Q574887", "Daisy Miller", ["pg:208"]),
        (1879, "Early", False, "wd:Q2992478", "Confidence", [best_mid("wd:Q2992478")]),
        (1880, "Early", False, "w:pg:2870", "Washington Square", [best_mid("w:pg:2870")]),
        (1881, "Early", False, "wd:Q861017", "The Portrait of a Lady", ["pg:2833", "pg:2834"]),
        (1886, "Middle", False, "wd:Q2338040", "The Bostonians", ["pg:19717", "pg:19718"]),
        (1886, "Middle", False, "wd:Q3211932", "The Princess Casamassima", [best_mid("wd:Q3211932")]),
        (1888, "Middle", False, "wd:Q3616152", "The Reverberator", [best_mid("wd:Q3616152")]),
        (1888, "Middle", False, "wd:Q2362409", "The Aspern Papers", [best_mid("wd:Q2362409")]),
        (1890, "Middle", False, "wd:Q3659366", "The Tragic Muse", [best_mid("wd:Q3659366")]),
        (1897, "Middle", False, "wd:Q3809486", "The Spoils of Poynton", [best_mid("wd:Q3809486")]),
        (1897, "Middle", True, "wd:Q2943614", "What Maisie Knew", [best_mid("wd:Q2943614")]),
        (1898, "Middle", True, "wd:Q625923", "The Turn of the Screw", [best_mid("wd:Q625923")]),
        (1898, "Middle", True, "wd:Q3686748", "In the Cage", [best_mid("wd:Q3686748")]),
        (1899, "Middle", True, "wd:Q3867271", "The Awkward Age", [best_mid("wd:Q3867271")]),
        (1901, "Major / Late", True, "wd:Q2743868", "The Sacred Fount", [best_mid("wd:Q2743868")]),
        (1902, "Major / Late", True, "wd:Q1557588", "The Wings of the Dove", ["pg:29452", "pg:30059"]),
        (1903, "Major / Late", True, "wd:Q650571", "The Ambassadors", [best_mid("wd:Q650571")]),
        (1903, "Major / Late", True, "wd:Q27331", "The Beast in the Jungle", [best_mid("wd:Q27331")]),
        (1904, "Major / Late", True, "wd:Q1248585", "The Golden Bowl", [best_mid("wd:Q1248585")]),
        (1911, "Major / Late", True, "wd:Q3916751", "The Outcry", [best_mid("wd:Q3916751")]),
        (1917, "Major / Late", True, "wd:Q3936371", "The Ivory Tower", [best_mid("wd:Q3936371")]),
        (1917, "Major / Late", True, "wd:Q3936679", "The Sense of the Past", [best_mid("wd:Q3936679")]),
    ]

    print(f"Analyzing {len(specs)} chronological Henry James works...", flush=True)
    works_out: list[dict[str, Any]] = []
    Z_rows: list[np.ndarray] = []
    F_rows: list[np.ndarray] = []
    passage_candidates: list[dict[str, Any]] = []
    PASSAGE_TARGETS = {"The Portrait of a Lady", "The Ambassadors", "The Wings of the Dove", "The Golden Bowl", "The Turn of the Screw"}

    for yr, phase, dictated, wid, title, mids in specs:
        txt = load_mids_text(conn, snap_dir, mids)
        toks = TOK_RE.findall(txt.lower())
        n = len(toks)

        # Macro-etymology (all etymologized words & content words excluding OE_CORE)
        c_all = {"Germanic": 0, "Latinate": 0, "Greek": 0}
        c_cnt = {"Germanic": 0, "Latinate": 0, "Greek": 0}
        mfw_cnt = np.zeros(len(v250), dtype=np.float64)
        hedge_cnt = 0
        for w in toks:
            j = v_map.get(w)
            if j is not None:
                mfw_cnt[j] += 1.0
            if w in HEDGES:
                hedge_cnt += 1
            f = lookup_fam(w)
            if f:
                c_all[f] += 1
                if w not in OE_CORE:
                    c_cnt[f] += 1

        tot_all = max(1, sum(c_all.values()))
        tot_cnt = max(1, sum(c_cnt.values()))
        freq = mfw_cnt / max(1, n)
        z = (freq - mu250) / sd250
        z = z / max(float(np.linalg.norm(z)), 1e-9)
        Z_rows.append(z)
        F_rows.append(freq * 1000.0)

        # Abbreviation-aware sentence length & punctuation/dictation metrics
        cleaned_s = ABBREV_RE.sub("ABBR", txt)
        sents = max(1, len(re.findall(r"[.!?]+(?:\s|$|[\"'”’)\]])", cleaned_s)))
        slen = n / sents
        commas = 1000.0 * txt.count(",") / n
        semis = 1000.0 * txt.count(";") / n
        dashes = 1000.0 * (txt.count("—") + txt.count("--")) / n
        contr = 1000.0 * len(CONTR_RE.findall(txt)) / n
        hedges = 1000.0 * hedge_cnt / n

        works_out.append(
            {
                "work_id": wid,
                "manifestations": mids,
                "title": title,
                "year": yr,
                "phase": phase,
                "dictated": dictated,
                "word_count": n,
                "etym_coverage_pct": round(100.0 * tot_all / max(1, n), 2),
                "latinate_all_pct": round(100.0 * c_all["Latinate"] / tot_all, 2),
                "germanic_all_pct": round(100.0 * c_all["Germanic"] / tot_all, 2),
                "greek_all_pct": round(100.0 * c_all["Greek"] / tot_all, 2),
                "latinate_content_pct": round(100.0 * c_cnt["Latinate"] / tot_cnt, 2),
                "germanic_content_pct": round(100.0 * c_cnt["Germanic"] / tot_cnt, 2),
                "greek_content_pct": round(100.0 * c_cnt["Greek"] / tot_cnt, 2),
                "mean_sent_len": round(slen, 2),
                "commas_per_1k": round(commas, 2),
                "semicolons_per_1k": round(semis, 2),
                "dashes_per_1k": round(dashes, 2),
                "contractions_per_1k": round(contr, 2),
                "hedges_per_1k": round(hedges, 2),
            }
        )

        # Extract candidate passages for macro-etymological close reading
        if title in PASSAGE_TARGETS:
            for para in txt.split("\n\n"):
                p_clean = re.sub(r"\s+", " ", para).strip()
                if not p_clean or p_clean.startswith(("CHAPTER", "BOOK", "PART", "I.", "II.")):
                    continue
                ptoks = TOK_RE.findall(p_clean.lower())
                if not (85 <= len(ptoks) <= 165):
                    continue
                # Avoid dialogue-only fragments with lots of speaker quotes
                if p_clean.count('"') + p_clean.count("“") > 4:
                    continue
                pl, pg, p_cov = 0, 0, 0
                lat_words, ger_words = [], []
                for w in ptoks:
                    f = lookup_fam(w)
                    if f:
                        p_cov += 1
                        if w not in OE_CORE:
                            if f == "Latinate":
                                pl += 1
                                if len(w) >= 6 and w not in lat_words:
                                    lat_words.append(w)
                            elif f == "Germanic":
                                pg += 1
                                if len(w) >= 4 and w not in ger_words:
                                    ger_words.append(w)
                if p_cov / len(ptoks) < 0.80 or (pl + pg) < 25:
                    continue
                lat_share = 100.0 * pl / (pl + pg)
                passage_candidates.append(
                    {
                        "title": title,
                        "year": yr,
                        "phase": phase,
                        "word_count": len(ptoks),
                        "latinate_content_pct": round(lat_share, 1),
                        "germanic_content_pct": round(100.0 - lat_share, 1),
                        "sample_latinate": lat_words[:8],
                        "sample_germanic": ger_words[:8],
                        "text": p_clean,
                    }
                )

    # 2. Diachronic Stylometry: scikit-learn PCA + Cosine Delta matrix
    Z = np.stack(Z_rows)
    F = np.stack(F_rows)
    pca = PCA(n_components=2, random_state=42)
    coords = pca.fit_transform(Z)
    years = np.array([w["year"] for w in works_out], dtype=np.float64)
    # Orient PC1 positively with publication year so Early -> Late reads left to right
    if stats.spearmanr(years, coords[:, 0]).statistic < 0:
        coords[:, 0] *= -1.0

    for i, w in enumerate(works_out):
        w["pc1"] = round(float(coords[i, 0]), 4)
        w["pc2"] = round(float(coords[i, 1]), 4)

    D_mat = cosine_distances(Z)
    np.fill_diagonal(D_mat, 0.0)

    # 3. Trend statistics (Spearman & Pearson vs. publication year, plus Pre- vs. Post-1897 dictation test)
    trends: dict[str, Any] = {}
    dict_mask = np.array([w["dictated"] for w in works_out])
    for metric in (
        "pc1",
        "latinate_all_pct",
        "latinate_content_pct",
        "mean_sent_len",
        "commas_per_1k",
        "dashes_per_1k",
        "hedges_per_1k",
        "contractions_per_1k",
    ):
        vals = np.array([w[metric] for w in works_out], dtype=np.float64)
        rho, p_rho = stats.spearmanr(years, vals)
        r_p, p_r = stats.pearsonr(years, vals)
        pre = vals[~dict_mask]
        post = vals[dict_mask]
        t_val, p_t = stats.ttest_ind(post, pre, equal_var=False)
        trends[metric] = {
            "spearman_rho": round(float(rho), 4),
            "spearman_p": float(f"{p_rho:.3e}"),
            "pearson_r": round(float(r_p), 4),
            "pearson_p": float(f"{p_r:.3e}"),
            "pre_1897_mean": round(float(pre.mean()), 2),
            "post_1897_mean": round(float(post.mean()), 2),
            "welch_t": round(float(t_val), 2),
            "welch_p": float(f"{p_t:.3e}"),
        }

    # 4. Top Early- vs. Late-James career-drift words (Spearman rho of per-1k rate vs year across 250 MFWs)
    word_drifts = []
    for j, wd in enumerate(v250):
        col = F[:, j]
        if col.std() < 1e-6:
            continue
        rho, pval = stats.spearmanr(years, col)
        early_m = float(col[years <= 1881].mean())
        late_m = float(col[years >= 1901].mean())
        word_drifts.append(
            {
                "word": wd,
                "spearman_rho": round(float(rho), 4),
                "p_value": float(f"{pval:.3e}"),
                "early_per_1k": round(early_m, 2),
                "late_per_1k": round(late_m, 2),
            }
        )
    word_drifts.sort(key=lambda x: x["spearman_rho"])
    top_early_words = word_drifts[:12]
    top_late_words = list(reversed(word_drifts[-12:]))

    # 5. Select most Latinate & most Anglo-Saxon passages (diverse works)
    passage_candidates.sort(key=lambda x: x["latinate_content_pct"], reverse=True)
    most_latinate: list[dict[str, Any]] = []
    seen_t: set[str] = set()
    for pc in passage_candidates:
        if pc["title"] not in seen_t:
            most_latinate.append(pc)
            seen_t.add(pc["title"])
        if len(most_latinate) >= 3:
            break

    passage_candidates.sort(key=lambda x: x["latinate_content_pct"])
    most_germanic: list[dict[str, Any]] = []
    seen_t = set()
    for pc in passage_candidates:
        if pc["title"] not in seen_t:
            most_germanic.append(pc)
            seen_t.add(pc["title"])
        if len(most_germanic) >= 3:
            break

    conn.close()

    payload = {
        "schema_version": 1,
        "generated_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "etymology_lexicon_size": len(eng_fam),
        "n_works": len(works_out),
        "total_words": int(sum(w["word_count"] for w in works_out)),
        "pca_explained_variance": [round(float(x), 4) for x in pca.explained_variance_ratio_],
        "works": works_out,
        "cosine_delta_matrix": [[round(float(x), 4) for x in row] for row in D_mat],
        "trends": trends,
        "career_drift_words": {
            "early_declining": top_early_words,
            "late_rising": top_late_words,
        },
        "passages": {
            "most_latinate": most_latinate,
            "most_germanic": most_germanic,
        },
    }

    raw = json.dumps(payload, separators=(",", ":"), ensure_ascii=False)
    out_static = Path("crates/corpus-server/static/stylometry/henry-james.json")
    out_static.parent.mkdir(parents=True, exist_ok=True)
    out_static.write_text(raw, encoding="utf-8")

    out_snap = snap_dir / "stylometry" / "henry_james.json"
    out_snap.write_text(raw, encoding="utf-8")
    print(f"Wrote {out_static} ({len(raw):,} bytes) and {out_snap}", flush=True)


if __name__ == "__main__":
    main()
