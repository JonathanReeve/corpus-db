#!/usr/bin/env python3
"""Build the forensic stylometry dataset for anonymous Victorian & Edwardian novels
in Corpus-DB v2.

Computes multi-cutoff Cosine (Würzburg) Delta (Evert et al. 2017), Koppel & Winter
(2014) General Imposters (GI) open-set verification scores, MFW pastiche sweeps,
and pronoun-masked rolling/segment homogeneity curves directly from Corpus-DB's
precomputed `stylo_index_en.bin`, `vocab_en.json`, `meta.sqlite`, and `blobs/`.

Outputs:
  - `crates/corpus-server/static/stylometry/anonymous-forensics.json`
  - `<snapshot>/stylometry/anonymous_forensics.json`

Usage:
  python3 tools/stylometry/build_anonymous_forensics.py \
      --snapshot corpora/releases/2026-12-12-pg-v3
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import struct
import subprocess
import time
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd

PRONOUNS = {
    "i", "me", "my", "mine", "myself",
    "you", "your", "yours", "yourself", "yourselves",
    "he", "him", "his", "himself",
    "she", "her", "hers", "herself",
    "we", "us", "our", "ours", "ourselves",
    "they", "them", "their", "theirs", "themselves",
}
TOK_RE = re.compile(r"[A-Za-z]+")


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


def norm_slice(mat: np.ndarray, k: int) -> np.ndarray:
    sub = mat[:, :k]
    norms = np.linalg.norm(sub, axis=1, keepdims=True)
    return sub / np.maximum(norms, 1e-9)


def cdelta_vecs(v1: np.ndarray, v2: np.ndarray, k: int = 1000) -> float:
    a = v1[:k] / max(float(np.linalg.norm(v1[:k])), 1e-9)
    b = v2[:k] / max(float(np.linalg.norm(v2[:k])), 1e-9)
    return round(float(1.0 - float(a @ b)), 4)


def load_segments_text(conn: sqlite3.Connection, snap_dir: Path, wid: str) -> list[dict[str, Any]]:
    mid = conn.execute("SELECT best_manifestation_id FROM works WHERE work_id = ?", [wid]).fetchone()[0]
    sha = conn.execute("SELECT segments_blob_sha256 FROM manifestations WHERE manifestation_id = ?", [mid]).fetchone()[0]
    raw = subprocess.check_output(["zstd", "-dc", str(snap_dir / "blobs" / sha[:2] / f"{sha}.zst")])
    return json.loads(raw)


def main() -> None:
    parser = argparse.ArgumentParser(description="Build anonymous Victorian/Edwardian forensics bundle")
    parser.add_argument(
        "--snapshot",
        type=Path,
        default=Path("corpora/releases/2026-12-12-pg-v3"),
    )
    args = parser.parse_args()
    snap_dir: Path = args.snapshot

    model_name, wids, vecs = load_stylo_index(snap_dir / "stylometry" / "stylo_index_en.bin")
    wid_to_idx = {w: i for i, w in enumerate(wids)}
    dim = vecs.shape[1]

    vocab_en = json.loads((snap_dir / "stylometry" / "vocab_en.json").read_text(encoding="utf-8"))
    v_surf = vocab_en["surface_lower"]["vocab"][:500]
    mu_surf = np.array(vocab_en["surface_lower"]["mean"][:500], dtype=np.float64)
    sd_surf = np.array(vocab_en["surface_lower"]["std"][:500], dtype=np.float64)
    sd_surf[sd_surf < 1e-9] = 1.0
    v_map = {w: i for i, w in enumerate(v_surf)}
    non_pron_mask = np.array([w not in PRONOUNS for w in v_surf])

    def text_zvec(text: str, mask_pronouns: bool = False) -> tuple[np.ndarray, int]:
        toks = TOK_RE.findall(text.lower())
        n = len(toks)
        cnt = np.zeros(len(v_surf), dtype=np.float64)
        for t in toks:
            j = v_map.get(t)
            if j is not None:
                cnt[j] += 1.0
        z = (cnt / max(1, n) - mu_surf) / sd_surf
        if mask_pronouns:
            z = z[non_pron_mask]
        return z / max(float(np.linalg.norm(z)), 1e-9), n

    conn = sqlite3.connect(snap_dir / "meta.sqlite")
    df_meta = pd.read_sql_query(
        """
        SELECT w.work_id, w.title, w.original_pub_year, w.total_downloads, m.word_count,
               GROUP_CONCAT(a.name, '; ') as authors
        FROM works w
        LEFT JOIN work_agents wa ON w.work_id = wa.work_id AND wa.role = 'creator'
        LEFT JOIN agents a ON wa.agent_id = a.agent_id
        JOIN manifestations m ON w.best_manifestation_id = m.manifestation_id
        GROUP BY w.work_id
        """,
        conn,
    ).set_index("work_id").to_dict("index")

    # Build solo author centroids (>= 2 works in stylo_index, excluding anonymous/unknown/various)
    df_solo = pd.read_sql_query(
        """
        SELECT a.agent_id, a.name, a.birth_year, a.death_year, a.wikidata_qid, a.gender, w.work_id
        FROM works w
        JOIN work_agents wa ON w.work_id = wa.work_id AND wa.role = 'creator'
        JOIN agents a ON wa.agent_id = a.agent_id
        """,
        conn,
    )
    df_solo = df_solo[df_solo["work_id"].isin(wid_to_idx)]
    ac = df_solo.groupby("work_id")["agent_id"].nunique()
    solo_w = set(ac[ac == 1].index)
    df_solo = df_solo[df_solo["work_id"].isin(solo_w)]

    author_groups: dict[str, dict[str, Any]] = {}
    for name, grp in df_solo.groupby("name"):
        low = name.lower()
        if any(b in low for b in ("anonymous", "unknown", "various")):
            continue
        wl = grp["work_id"].unique().tolist()
        if len(wl) >= 2:
            c = np.mean([vecs[wid_to_idx[w]] for w in wl], axis=0)
            c /= max(float(np.linalg.norm(c)), 1e-9)
            author_groups[name] = {
                "centroid": c,
                "works": wl,
                "birth_year": int(grp["birth_year"].dropna().iloc[0]) if grp["birth_year"].notna().any() else None,
                "death_year": int(grp["death_year"].dropna().iloc[0]) if grp["death_year"].notna().any() else None,
                "wikidata_qid": grp["wikidata_qid"].dropna().iloc[0] if grp["wikidata_qid"].notna().any() else None,
                "gender": grp["gender"].dropna().iloc[0] if grp["gender"].notna().any() else None,
            }

    a_names = list(author_groups.keys())
    a_idx_map = {n: i for i, n in enumerate(a_names)}
    a_mat = np.stack([author_groups[n]["centroid"] for n in a_names], axis=0)
    a_mat_250 = norm_slice(a_mat, 250)
    vecs_250 = norm_slice(vecs, 250)

    def general_imposters(
        target_vec: np.ndarray,
        cand_vec: np.ndarray,
        exclude_author_idx: int | None = None,
        n_iter: int = 200,
        n_imposters: int = 40,
        feat_frac: float = 0.5,
        k_dim: int = 1000,
    ) -> float:
        """Koppel & Winter (2014) General Imposters verification against top-250 hard author distractors."""
        rng = np.random.default_rng(42)
        t_full = target_vec[:k_dim]
        t_full = t_full / max(float(np.linalg.norm(t_full)), 1e-9)
        sub_a = norm_slice(a_mat, k_dim)
        all_sims = sub_a @ t_full
        order = [j for j in np.argsort(all_sims)[::-1] if j != exclude_author_idx][:250]
        pool = np.array(order)
        c_full = cand_vec[:k_dim]
        k_feat = int(k_dim * feat_frac)
        wins = 0
        for _ in range(n_iter):
            f_idx = rng.choice(k_dim, size=k_feat, replace=False)
            imp_idx = rng.choice(pool, size=n_imposters, replace=False)
            ts = t_full[f_idx]
            ts /= max(float(np.linalg.norm(ts)), 1e-9)
            cs = c_full[f_idx]
            cs /= max(float(np.linalg.norm(cs)), 1e-9)
            c_sim = float(cs @ ts)
            im = sub_a[imp_idx][:, f_idx]
            im /= np.maximum(np.linalg.norm(im, axis=1, keepdims=True), 1e-9)
            if c_sim > float((im @ ts).max()):
                wins += 1
        return round(wins / n_iter, 3)

    def rank_authors_for(wid: str, extra_candidates: list[str] | None = None, top_n: int = 10) -> list[dict[str, Any]]:
        v = vecs[wid_to_idx[wid]]
        v250 = vecs_250[wid_to_idx[wid]]
        sims1000 = a_mat @ v
        sims250 = a_mat_250 @ v250
        order = np.argsort(sims1000)[::-1]
        chosen_idxs = list(order[:top_n])
        if extra_candidates:
            for pat in extra_candidates:
                for nm in a_names:
                    if pat.lower() in nm.lower():
                        idx = a_idx_map[nm]
                        if idx not in chosen_idxs:
                            chosen_idxs.append(idx)
                        break
        out = []
        for idx in chosen_idxs:
            nm = a_names[idx]
            ag = author_groups[nm]
            rank_1000 = int(np.sum(sims1000 > sims1000[idx])) + 1
            rank_250 = int(np.sum(sims250 > sims250[idx])) + 1
            gi_1000 = general_imposters(v, ag["centroid"], exclude_author_idx=idx, k_dim=1000)
            gi_250 = general_imposters(v, ag["centroid"], exclude_author_idx=idx, k_dim=250)
            out.append(
                {
                    "author": nm,
                    "n_works": len(ag["works"]),
                    "birth_year": ag["birth_year"],
                    "death_year": ag["death_year"],
                    "wikidata_qid": ag["wikidata_qid"],
                    "delta_1000": round(1.0 - float(sims1000[idx]), 4),
                    "delta_250": round(1.0 - float(sims250[idx]), 4),
                    "rank_1000": rank_1000,
                    "rank_250": rank_250,
                    "gi_1000": gi_1000,
                    "gi_250": gi_250,
                }
            )
        return out

    def top_individual_works(wid: str, k_dim: int = 1000, n: int = 10) -> list[dict[str, Any]]:
        sub = vecs if k_dim == 1000 else norm_slice(vecs, k_dim)
        v = sub[wid_to_idx[wid]]
        sims = sub @ v
        sims[wid_to_idx[wid]] = -2.0
        order = np.argsort(sims)[::-1][:n]
        res = []
        for j in order:
            nw = wids[j]
            m = df_meta.get(nw, {})
            res.append(
                {
                    "work_id": nw,
                    "title": m.get("title") or nw,
                    "authors": m.get("authors") or "Unknown",
                    "year": int(m["original_pub_year"]) if pd.notna(m.get("original_pub_year")) else None,
                    "delta": round(1.0 - float(sims[j]), 4),
                }
            )
        return res

    # --- 0. Blind Calibration Benchmark ---
    print("Computing blind calibration benchmarks...", flush=True)
    calibration = {
        "fighting_the_sea": {
            "work_id": "w:pg:47165",
            "title": "Fighting the Sea; Or, Winter at the Life-Saving Station",
            "year": 1887,
            "verified_author": "Edward A. Rand (1837–1903)",
            "top_authors": rank_authors_for("w:pg:47165", top_n=6),
        },
        "queens_favourite": {
            "work_id": "w:pg:49344",
            "title": "The Queen's Favourite: A Story of the Restoration",
            "year": 1907,
            "verified_author": "Eliza F. Pollard (1839–1911)",
            "top_works_1000": top_individual_works("w:pg:49344", k_dim=1000, n=6),
        },
    }

    # --- 1. Case 1: The Ordeal of Elizabeth (1901) ---
    print("Computing Case 1: The Ordeal of Elizabeth (1901)...", flush=True)
    w_ord = "w:pg:40495"
    ord_authors = rank_authors_for(
        w_ord,
        extra_candidates=["Von Arnim, Elizabeth", "Glyn, Elinor", "Van Vorst, John", "Wharton, Edith"],
        top_n=8,
    )
    # Individual work distances for Von Arnim (14w) vs Sedgwick (13w) vs Dell (17w)
    ord_work_dists = {}
    for label, pat in [
        ("Elizabeth von Arnim", "Von Arnim, Elizabeth"),
        ("Anne Douglas Sedgwick", "Sedgwick, Anne Douglas"),
        ("Adeline Sergeant", "Sergeant, Adeline"),
        ("Ethel M. Dell", "Dell, Ethel M."),
        ("Elinor Glyn", "Glyn, Elinor"),
    ]:
        nm = next(n for n in a_names if pat.lower() in n.lower())
        ord_work_dists[label] = [
            {
                "work_id": w,
                "title": df_meta[w]["title"],
                "year": int(df_meta[w]["original_pub_year"]) if pd.notna(df_meta[w].get("original_pub_year")) else None,
                "delta_1000": cdelta_vecs(vecs[wid_to_idx[w_ord]], vecs[wid_to_idx[w]], 1000),
                "delta_250": cdelta_vecs(vecs[wid_to_idx[w_ord]], vecs[wid_to_idx[w]], 250),
            }
            for w in author_groups[nm]["works"]
        ]

    case1_ordeal = {
        "work_id": w_ord,
        "title": "The Ordeal of Elizabeth",
        "year": 1901,
        "publisher": "J. F. Taylor & Co. (New York)",
        "word_count": int(df_meta[w_ord]["word_count"]),
        "author_candidates": ord_authors,
        "top_works_250": top_individual_works(w_ord, k_dim=250, n=10),
        "work_level_distributions": ord_work_dists,
    }

    # --- 2. Case 2: Jap Herron (1917 Ouija Mark Twain) ---
    print("Computing Case 2: Jap Herron (1917)...", flush=True)
    w_jap = "wd:Q19074997"
    w_hutch = conn.execute(
        "SELECT w.work_id FROM works w JOIN work_agents wa ON w.work_id=wa.work_id JOIN agents a ON wa.agent_id=a.agent_id WHERE a.name LIKE '%Hutchings, Emily%'"
    ).fetchone()[0]
    jap_authors = rank_authors_for(w_jap, extra_candidates=["Twain, Mark"], top_n=8)
    # Add Emily Grant Hutchings (1 work: Indian Summer, 1922) explicitly with GI!
    v_jap = vecs[wid_to_idx[w_jap]]
    v_hutch = vecs[wid_to_idx[w_hutch]]
    hutch_sims_1000 = vecs @ v_jap
    hutch_rank_work_1000 = int(np.sum(hutch_sims_1000 > float(v_hutch @ v_jap)))
    hutch_gi_1000 = general_imposters(v_jap, v_hutch, exclude_author_idx=None, k_dim=1000)
    hutch_gi_250 = general_imposters(v_jap, v_hutch, exclude_author_idx=None, k_dim=250)

    # Compare every chapter of Jap Herron (>= 800w) against Mark Twain vs Emily Grant Hutchings vs William Allen White!
    twain_nm = next(n for n in a_names if "Twain, Mark" in n)
    white_nm = next(n for n in a_names if "White, William Allen" in n)
    twain_z_list = []
    for tw in author_groups[twain_nm]["works"][:10]:
        segs_tw = [s for s in load_segments_text(conn, snap_dir, tw) if s.get("division") == "bodymatter"]
        zt, _ = text_zvec(" ".join(s.get("text", "") for s in segs_tw), mask_pronouns=False)
        twain_z_list.append(zt)
    twain_z = np.mean(twain_z_list, axis=0); twain_z /= np.linalg.norm(twain_z)

    hutch_segs = [s for s in load_segments_text(conn, snap_dir, w_hutch) if s.get("division") == "bodymatter"]
    hutch_z, _ = text_zvec(" ".join(s.get("text", "") for s in hutch_segs), mask_pronouns=False)

    white_segs = [s for s in load_segments_text(conn, snap_dir, "w:pg:13999" if "w:pg:13999" in wid_to_idx else author_groups[white_nm]["works"][0]) if s.get("division") == "bodymatter"]
    white_z, _ = text_zvec(" ".join(s.get("text", "") for s in white_segs), mask_pronouns=False)

    jap_segs = [s for s in load_segments_text(conn, snap_dir, w_jap) if s.get("division") == "bodymatter"]
    jap_chapters = []
    for s in jap_segs:
        zc, nw = text_zvec(s.get("text", ""), mask_pronouns=False)
        if nw < 500:
            continue
        jap_chapters.append(
            {
                "segment_idx": int(s["segment_idx"]),
                "title": s.get("title") or f"Segment {s['segment_idx']}",
                "word_count": nw,
                "delta_twain": round(1.0 - float(zc @ twain_z), 4),
                "delta_hutchings": round(1.0 - float(zc @ hutch_z), 4),
                "delta_white": round(1.0 - float(zc @ white_z), 4),
            }
        )

    case2_jap = {
        "work_id": w_jap,
        "title": "Jap Herron: A Novel Written from the Ouija Board",
        "year": 1917,
        "publisher": "Mitchell Kennerley (New York)",
        "word_count": int(df_meta[w_jap]["word_count"]),
        "author_candidates": jap_authors,
        "hutchings_comparison": {
            "author": "Emily Grant Hutchings",
            "work_id": w_hutch,
            "work_title": df_meta[w_hutch]["title"],
            "year": 1922,
            "delta_1000": cdelta_vecs(v_jap, v_hutch, 1000),
            "delta_500": cdelta_vecs(v_jap, v_hutch, 500),
            "delta_250": cdelta_vecs(v_jap, v_hutch, 250),
            "work_rank_out_of_15286": hutch_rank_work_1000,
            "gi_1000": hutch_gi_1000,
            "gi_250": hutch_gi_250,
        },
        "chapter_trajectory": jap_chapters,
    }

    # --- 3. Case 3: Elinor Glyn Unauthorized Sequels (One Day 1909 & High Noon 1910) ---
    print("Computing Case 3: One Day & High Noon vs Elinor Glyn...", flush=True)
    w_od = "w:pg:13776"
    w_hn = "w:pg:21540"
    glyn_nm = next(n for n in a_names if "Glyn, Elinor" in n)
    glyn_works = author_groups[glyn_nm]["works"]
    w_3w = next(w for w in glyn_works if "three weeks" in df_meta[w]["title"].lower())
    other_glyn = [w for w in glyn_works if w != w_3w]

    mfw_cutoffs = [100, 150, 200, 250, 350, 500, 750, 1000]
    sweep = []
    for k in mfw_cutoffs:
        v3 = vecs[wid_to_idx[w_3w]]
        vod = vecs[wid_to_idx[w_od]]
        vhn = vecs[wid_to_idx[w_hn]]
        sweep.append(
            {
                "mfw": k,
                "three_weeks_to_other_glyn": round(float(np.mean([cdelta_vecs(v3, vecs[wid_to_idx[og]], k) for og in other_glyn])), 4),
                "one_day_to_three_weeks": cdelta_vecs(vod, v3, k),
                "one_day_to_other_glyn": round(float(np.mean([cdelta_vecs(vod, vecs[wid_to_idx[og]], k) for og in other_glyn])), 4),
                "high_noon_to_three_weeks": cdelta_vecs(vhn, v3, k),
                "high_noon_to_other_glyn": round(float(np.mean([cdelta_vecs(vhn, vecs[wid_to_idx[og]], k) for og in other_glyn])), 4),
                "one_day_to_high_noon": cdelta_vecs(vod, vhn, k),
            }
        )

    case3_glyn = {
        "three_weeks_id": w_3w,
        "one_day_id": w_od,
        "high_noon_id": w_hn,
        "n_other_glyn_novels": len(other_glyn),
        "mfw_pastiche_sweep": sweep,
        "one_day_candidates": rank_authors_for(w_od, extra_candidates=["Glyn, Elinor"], top_n=6),
        "high_noon_candidates": rank_authors_for(w_hn, extra_candidates=["Glyn, Elinor"], top_n=6),
        "high_noon_top_works_250": top_individual_works(w_hn, k_dim=250, n=8),
        "one_day_top_works_250": top_individual_works(w_od, k_dim=250, n=8),
    }

    # --- 4. Case 4: The Romance of Lust (1873-1876) ---
    print("Computing Case 4: The Romance of Lust (1873-1876)...", flush=True)
    w_rol = "wd:Q7761401"
    rol_segs = [s for s in load_segments_text(conn, snap_dir, w_rol) if s.get("division") == "bodymatter"]
    rol_labels = []
    rol_words = []
    rol_z_full = []
    rol_z_np = []
    for s in rol_segs:
        zf, nw = text_zvec(s.get("text", ""), mask_pronouns=False)
        zn, _ = text_zvec(s.get("text", ""), mask_pronouns=True)
        rol_labels.append(s.get("title") or f"Segment {s['segment_idx']}")
        rol_words.append(nw)
        rol_z_full.append(zf)
        rol_z_np.append(zn)
    M_full = 1.0 - (np.stack(rol_z_full) @ np.stack(rol_z_full).T)
    M_np = 1.0 - (np.stack(rol_z_np) @ np.stack(rol_z_np).T)
    np.fill_diagonal(M_full, 0.0)
    np.fill_diagonal(M_np, 0.0)

    # Also rolling 6,000-word windows across the full text of The Romance of Lust (pronoun-masked!)
    rol_toks = []
    rol_boundaries = []
    for s in rol_segs:
        t = TOK_RE.findall(s.get("text", "").lower())
        rol_boundaries.append({"label": s.get("title") or "", "start_word": len(rol_toks), "words": len(t)})
        rol_toks.extend(t)
    win_sz, step = 6000, 3000
    rol_win_vecs = []
    rol_win_pos = []
    for st in range(0, max(1, len(rol_toks) - win_sz + 1), step):
        ch = rol_toks[st : st + win_sz]
        cnt = np.zeros(len(v_surf), dtype=np.float64)
        for t in ch:
            j = v_map.get(t)
            if j is not None:
                cnt[j] += 1.0
        z = ((cnt / len(ch) - mu_surf) / sd_surf)[non_pron_mask]
        z /= max(float(np.linalg.norm(z)), 1e-9)
        rol_win_vecs.append(z)
        rol_win_pos.append(st + win_sz // 2)
    W_rol = np.stack(rol_win_vecs)
    # Core centroid = Volumes I-IV (excluding final Addenda starting at rol_boundaries[-1]["start_word"])
    addenda_start = rol_boundaries[-1]["start_word"]
    core_mask = np.array([p < addenda_start - 3000 for p in rol_win_pos])
    c_core = W_rol[core_mask].mean(axis=0); c_core /= np.linalg.norm(c_core)
    rol_rolling = [
        {
            "mid_word": int(rol_win_pos[i]),
            "delta_to_core": round(1.0 - float(W_rol[i] @ c_core), 4),
            "in_addenda": bool(rol_win_pos[i] >= addenda_start),
        }
        for i in range(len(rol_win_pos))
    ]
    addenda_excerpt = rol_segs[-1]["text"][:460].strip()

    case4_rol = {
        "work_id": w_rol,
        "title": "The Romance of Lust; or, Early Experiences",
        "years": "1873–1876",
        "word_count": int(sum(rol_words)),
        "segment_labels": rol_labels,
        "segment_words": rol_words,
        "matrix_full_delta": [[round(float(x), 4) for x in row] for row in M_full],
        "matrix_pronoun_masked_delta": [[round(float(x), 4) for x in row] for row in M_np],
        "section_boundaries": rol_boundaries,
        "rolling_6k_pronoun_masked": rol_rolling,
        "addenda_opening_excerpt": addenda_excerpt,
    }

    # --- 5. Case 5: Charles Peace (1879) & The Skeleton Crew (1867) ---
    print("Computing Case 5: Charles Peace (1879) & The Skeleton Crew (1867)...", flush=True)
    w_cp = "w:pg:65464"
    cp_segs = [
        s for s in load_segments_text(conn, snap_dir, w_cp)
        if s.get("division") == "bodymatter" and s.get("word_count", 0) >= 1000
    ]
    cp_windows = []
    cp_vecs = []
    for start in range(0, len(cp_segs), 10):
        chunk = cp_segs[start : start + 10]
        if len(chunk) < 4:
            continue
        txt = " ".join(c["text"] for c in chunk)
        z, nw = text_zvec(txt, mask_pronouns=True)
        # Dialogue quote rate & average sentence length proxy
        quotes = txt.count('"') + txt.count("“") + txt.count("”")
        sents = max(1, len(re.findall(r"[.!?]+", txt)))
        cp_vecs.append(z)
        cp_windows.append(
            {
                "label": f"Ch. {start+1}–{start+len(chunk)}",
                "start_ch": start + 1,
                "end_ch": start + len(chunk),
                "words": nw,
                "quote_per_1k": round(1000.0 * quotes / max(1, nw), 2),
                "mean_sent_len": round(nw / sents, 1),
                "sample_title": (chunk[0].get("title") or "")[:70],
            }
        )
    W_cp = np.stack(cp_vecs)
    c_cp_early = W_cp[:10].mean(axis=0); c_cp_early /= np.linalg.norm(c_cp_early)
    for i, wobj in enumerate(cp_windows):
        wobj["delta_to_early_ch1_100"] = round(1.0 - float(W_cp[i] @ c_cp_early), 4)
        wobj["step_delta"] = round(1.0 - float(W_cp[i] @ W_cp[i - 1]), 4) if i > 0 else 0.0

    # Key chapter headings showing the switch to documentary trial reporting
    cp_landmarks = []
    for idx in [0, 50, 120, 140, 145, 150, 160, 170, len(cp_segs) - 1]:
        if idx < len(cp_segs):
            non_empty = [ln.strip() for ln in cp_segs[idx]["text"].splitlines() if ln.strip()]
            first_line = " — ".join(non_empty[:2])[:140]
            cp_landmarks.append(
                {
                    "chapter_num": idx + 1,
                    "title": cp_segs[idx].get("title") or f"Ch. {idx+1}",
                    "opening": first_line,
                    "words": int(cp_segs[idx]["word_count"]),
                }
            )

    case5_penny = {
        "charles_peace": {
            "work_id": w_cp,
            "title": "Charles Peace, or The Adventures of a Notorious Burglar",
            "year": 1879,
            "publisher": "George Purkess (London, 100 weekly penny numbers)",
            "chapters": len(cp_segs),
            "word_count": int(sum(c["word_count"] for c in cp_segs)),
            "windows": cp_windows,
            "landmarks": cp_landmarks,
        },
        "skeleton_crew": {
            "work_id": "w:pg:70734",
            "title": "The Skeleton Crew; or, Wildfire Ned",
            "year": 1867,
            "publisher": "Newsagents' Publishing Company (Edwin J. Brett, London)",
            "word_count": int(df_meta["w:pg:70734"]["word_count"]),
            "author_candidates": rank_authors_for("w:pg:70734", extra_candidates=["Hemyng, Bracebridge", "Rymer, James"], top_n=6),
        },
    }

    # --- 6. Case 6: Saxe Holm's Stories (1874) — Blind Unmasking of Helen Hunt Jackson ---
    print("Computing Case 6: Saxe Holm's Stories (1874)...", flush=True)
    w_sh = "w:pg:10926"
    v_sh = vecs[wid_to_idx[w_sh]]
    v_sh_250 = vecs_250[wid_to_idx[w_sh]]
    # CRITICAL LEAK-FREE CONTROL: rebuild Helen Hunt Jackson's centroid EXCLUDING w:pg:10926
    # (and deduplicating the duplicate PG edition w:pg:29699 of Hetty's Strange History)
    hhj_nm = next(n for n in a_names if "Jackson, Helen Hunt" in n)
    hhj_idx = a_idx_map[hhj_nm]
    hhj_heldout = [w for w in author_groups[hhj_nm]["works"] if w not in (w_sh, "w:pg:29699")]
    c_hhj_blind = np.mean([vecs[wid_to_idx[w]] for w in hhj_heldout], axis=0)
    c_hhj_blind /= max(float(np.linalg.norm(c_hhj_blind)), 1e-9)
    # Temporarily substitute leak-free blind centroid into a_mat for clean ranking & GI
    orig_hhj_c = a_mat[hhj_idx].copy()
    orig_hhj_c250 = a_mat_250[hhj_idx].copy()
    orig_hhj_works = author_groups[hhj_nm]["works"]
    a_mat[hhj_idx] = c_hhj_blind
    a_mat_250[hhj_idx] = c_hhj_blind[:250] / max(float(np.linalg.norm(c_hhj_blind[:250])), 1e-9)
    author_groups[hhj_nm]["centroid"] = c_hhj_blind
    author_groups[hhj_nm]["works"] = hhj_heldout

    sh_candidates = rank_authors_for(
        w_sh,
        extra_candidates=[
            "Jackson, Helen Hunt",
            "Jewett, Sarah Orne",
            "Freeman, Mary Eleanor Wilkins",
            "Alcott, Louisa May",
            "Stowe, Harriet Beecher",
            "Phelps, Elizabeth Stuart",
        ],
        top_n=8,
    )
    # Restore original matrix
    a_mat[hhj_idx] = orig_hhj_c
    a_mat_250[hhj_idx] = orig_hhj_c250
    author_groups[hhj_nm]["centroid"] = orig_hhj_c
    author_groups[hhj_nm]["works"] = orig_hhj_works

    sh_top_works = top_individual_works(w_sh, k_dim=1000, n=10)
    # Story-by-story attribution across all 6 tales in Saxe Holm's Stories vs held-out Jackson & New England peers
    sh_rival_specs = [
        ("Helen Hunt Jackson (held-out)", hhj_heldout),
        ("Sarah Orne Jewett", author_groups[next(n for n in a_names if "Jewett, Sarah Orne" in n)]["works"][:8]),
        ("Mary E. Wilkins Freeman", author_groups[next(n for n in a_names if "Freeman, Mary Eleanor" in n)]["works"][:8]),
        ("Louisa May Alcott", author_groups[next(n for n in a_names if "Alcott, Louisa May" in n)]["works"][:8]),
        ("Harriet Beecher Stowe", author_groups[next(n for n in a_names if "Stowe, Harriet Beecher" in n)]["works"][:8]),
    ]
    sh_rival_z: dict[str, np.ndarray] = {}
    for rlabel, rwids in sh_rival_specs:
        zlist = []
        for rw in rwids:
            bt = " ".join(s.get("text", "") for s in load_segments_text(conn, snap_dir, rw) if s.get("division") == "bodymatter")
            if len(bt) > 8000:
                zr, _ = text_zvec(bt, mask_pronouns=False)
                zlist.append(zr)
        cr = np.mean(zlist, axis=0)
        cr /= max(float(np.linalg.norm(cr)), 1e-9)
        sh_rival_z[rlabel] = cr

    sh_segs = [s for s in load_segments_text(conn, snap_dir, w_sh) if s.get("word_count", 0) > 5000]
    sh_stories = []
    for s in sh_segs:
        zs, nw = text_zvec(s.get("text", ""), mask_pronouns=False)
        dists = {rl: round(1.0 - float(zs @ rc), 4) for rl, rc in sh_rival_z.items()}
        best_r = min(dists, key=lambda k: dists[k])
        sh_stories.append(
            {
                "title": (s.get("title") or "").rstrip("."),
                "word_count": nw,
                "best_author": best_r,
                "distances": dists,
            }
        )

    case6_saxe_holm = {
        "work_id": w_sh,
        "title": "Saxe Holm's Stories: First Series",
        "year": 1874,
        "publisher": "Scribner, Armstrong & Co. (New York; serialized in Scribner's Monthly, 1871–1873)",
        "word_count": int(df_meta[w_sh]["word_count"]),
        "heldout_jackson_works": len(hhj_heldout),
        "author_candidates": sh_candidates,
        "top_works_1000": sh_top_works,
        "story_by_story": sh_stories,
    }

    # --- 7. Case 7: The Young Visiters (1890 / 1919) — Clearing J. M. Barrie of the Hoax Rumor ---
    print("Computing Case 7: The Young Visiters (1919)...", flush=True)
    w_yv = "wd:Q4053883"
    yv_segs = load_segments_text(conn, snap_dir, w_yv)
    yv_preface = yv_segs[1].get("text", "")
    yv_body = " ".join(s.get("text", "") for s in yv_segs if s.get("division") == "bodymatter")

    def surface_zvec_k(text: str, k: int) -> tuple[np.ndarray, int]:
        toks = TOK_RE.findall(text.lower())
        n = len(toks)
        cnt = np.zeros(len(v_surf), dtype=np.float64)
        for t in toks:
            j = v_map.get(t)
            if j is not None:
                cnt[j] += 1.0
        z = ((cnt / max(1, n) - mu_surf) / sd_surf)[:k]
        return z / max(float(np.linalg.norm(z)), 1e-9), n

    def punct_syntax_profile(text: str) -> dict[str, Any]:
        words = TOK_RE.findall(text)
        n = max(1, len(words))
        low = [w.lower() for w in words]
        sents = max(1, len(re.findall(r"[.!?]+", text)))
        return {
            "word_count": n,
            "commas_per_1k": round(1000.0 * text.count(",") / n, 2),
            "semicolons_colons_per_1k": round(1000.0 * (text.count(";") + text.count(":")) / n, 2),
            "mean_sent_len": round(n / sents, 1),
            "and_per_1k": round(1000.0 * sum(1 for w in low if w == "and") / n, 2),
            "very_per_1k": round(1000.0 * sum(1 for w in low if w == "very") / n, 2),
            "said_per_1k": round(1000.0 * sum(1 for w in low if w == "said") / n, 2),
        }

    yv_z500, yv_nw = surface_zvec_k(yv_body, 500)
    yv_z250, _ = surface_zvec_k(yv_body, 250)

    barrie_specs = [
        ("wd:Q3435337", "Peter Pan", 1911),
        ("wd:Q732360", "The Little White Bird", 1902),
        ("wd:Q7176291", "Peter Pan in Kensington Gardens", 1906),
        ("w:pg:14961", "Sentimental Tommy", 1896),
        ("w:pg:11901", "Tommy and Grizel", 1900),
        ("w:pg:18934", "My Lady Nicotine", 1890),
        ("w:pg:41031", "When a Man's Single", 1889),
        ("w:pg:5093", "The Little Minister", 1891),
        ("w:pg:20914", "A Window in Thrums", 1889),
        ("wd:Q60756087", "Margaret Ogilvy", 1896),
    ]
    barrie_rows_yv = []
    barrie_full_500 = []
    barrie_slice_500 = []
    for bw, btitle, byr in barrie_specs:
        bt = " ".join(s.get("text", "") for s in load_segments_text(conn, snap_dir, bw) if s.get("division") == "bodymatter")
        z5, _ = surface_zvec_k(bt, 500)
        z2, _ = surface_zvec_k(bt, 250)
        sl_toks = TOK_RE.findall(bt.lower())[:yv_nw]
        zs5, _ = surface_zvec_k(" ".join(sl_toks), 500)
        barrie_full_500.append(z5)
        barrie_slice_500.append(zs5)
        barrie_rows_yv.append(
            {
                "work_id": bw,
                "title": btitle,
                "year": byr,
                "delta_500_full": round(1.0 - float(yv_z500 @ z5), 4),
                "delta_500_slice_12k": round(1.0 - float(yv_z500 @ zs5), 4),
                "delta_250_full": round(1.0 - float(yv_z250 @ z2), 4),
                "profile": punct_syntax_profile(bt),
            }
        )

    barrie_internal_full = [
        round(1.0 - float(barrie_full_500[i] @ barrie_full_500[j]), 4)
        for i in range(len(barrie_full_500))
        for j in range(i + 1, len(barrie_full_500))
    ]
    barrie_internal_slice = [
        round(1.0 - float(barrie_slice_500[i] @ barrie_slice_500[j]), 4)
        for i in range(len(barrie_slice_500))
        for j in range(i + 1, len(barrie_slice_500))
    ]

    peer_specs = [
        ("wd:Q92640", "Lewis Carroll", "Alice's Adventures in Wonderland", 1865),
        ("wd:Q167690", "Lewis Carroll", "Through the Looking-Glass", 1871),
        ("w:pg:10586", "George & Weedon Grossmith", "The Diary of a Nobody", 1892),
    ]
    yv_peers = []
    for pw, pauth, ptitle, pyr in peer_specs:
        if conn.execute("SELECT 1 FROM works WHERE work_id = ?", [pw]).fetchone():
            pt = " ".join(s.get("text", "") for s in load_segments_text(conn, snap_dir, pw) if s.get("division") == "bodymatter")
            pz5, _ = surface_zvec_k(pt, 500)
            pz2, _ = surface_zvec_k(pt, 250)
            yv_peers.append(
                {
                    "work_id": pw,
                    "author": pauth,
                    "title": ptitle,
                    "year": pyr,
                    "delta_500": round(1.0 - float(yv_z500 @ pz5), 4),
                    "delta_250": round(1.0 - float(yv_z250 @ pz2), 4),
                    "profile": punct_syntax_profile(pt),
                }
            )

    case7_young_visiters = {
        "work_id": w_yv,
        "title": "The Young Visiters; or, Mr. Salteena's Plan",
        "written_year": 1890,
        "published_year": 1919,
        "publisher": "Chatto & Windus (London; preface by J. M. Barrie)",
        "bodymatter_words": yv_nw,
        "ashford_profile": punct_syntax_profile(yv_body),
        "barrie_preface_profile": punct_syntax_profile(yv_preface),
        "barrie_comparisons": barrie_rows_yv,
        "barrie_internal_full_500": {
            "mean": round(float(np.mean(barrie_internal_full)), 4),
            "std": round(float(np.std(barrie_internal_full)), 4),
            "min": round(float(np.min(barrie_internal_full)), 4),
            "max": round(float(np.max(barrie_internal_full)), 4),
            "values": barrie_internal_full,
        },
        "barrie_internal_slice_12k_500": {
            "mean": round(float(np.mean(barrie_internal_slice)), 4),
            "std": round(float(np.std(barrie_internal_slice)), 4),
            "min": round(float(np.min(barrie_internal_slice)), 4),
            "max": round(float(np.max(barrie_internal_slice)), 4),
            "values": barrie_internal_slice,
        },
        "contemporary_peers": yv_peers,
        "opening_excerpt": yv_segs[3].get("text", "")[:460].strip(),
    }

    conn.close()

    payload = {
        "schema_version": 2,
        "generated_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "stylometry_model": model_name,
        "total_works_indexed": len(wids),
        "total_multiwork_authors": len(a_names),
        "calibration": calibration,
        "case1_ordeal_of_elizabeth": case1_ordeal,
        "case2_jap_herron": case2_jap,
        "case3_glyn_sequels": case3_glyn,
        "case4_romance_of_lust": case4_rol,
        "case5_penny_dreadfuls": case5_penny,
        "case6_saxe_holm": case6_saxe_holm,
        "case7_young_visiters": case7_young_visiters,
    }

    raw = json.dumps(payload, separators=(",", ":"), ensure_ascii=False)
    out_static = Path("crates/corpus-server/static/stylometry/anonymous-forensics.json")
    out_static.parent.mkdir(parents=True, exist_ok=True)
    out_static.write_text(raw, encoding="utf-8")

    out_snap = snap_dir / "stylometry" / "anonymous_forensics.json"
    out_snap.write_text(raw, encoding="utf-8")
    print(f"Wrote {out_static} ({len(raw):,} bytes) and {out_snap}", flush=True)


if __name__ == "__main__":
    main()
