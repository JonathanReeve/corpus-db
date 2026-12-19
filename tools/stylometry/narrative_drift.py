#!/usr/bin/env python3
"""Measure intra-novel stylistic drift across narrative time (t in [0, 1]) over all
SpaCy-annotated English novels (`chapter_stylometry_en.parquet`).

Computes per-decile:
  - Mean Cosine Delta distance of each chapter from its own novel's stylistic centroid
    (in both `surface_lower` and `surface_pos` MFW-500 z-scored spaces)
  - Mean chapter dialogue density (`quote_rate` per 1,000 alpha tokens)
  - Mean sentence length (`mean_sent_len` in tokens/sentence)
  - Dialogue-residualized stylistic drift (controlling for chapter `quote_rate` and `token_count`)
  - Identifies novels with the highest and lowest internal stylistic drift (e.g., multi-narrator
    / epistolary / collaborative works vs. stylistically uniform solo novels).
"""

from __future__ import annotations

import argparse
import json
import sqlite3
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow.parquet as pq


def main() -> None:
    ap = argparse.ArgumentParser(description="Analyze narrative-time stylistic drift across English novels")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--min-chapters", type=int, default=8)
    ap.add_argument("--min-chapter-tokens", type=int, default=800)
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/stylometry-narrative-drift.json"))
    args = ap.parse_args()

    snap = args.snapshot_dir.resolve()
    stylo_dir = snap / "stylometry"
    vocab = json.loads((stylo_dir / "vocab_en.json").read_text(encoding="utf-8"))
    mu_sp = np.array(vocab["surface_pos"]["mean"][:500], dtype=np.float32)
    sd_sp = np.array(vocab["surface_pos"]["std"][:500], dtype=np.float32)
    mu_sl = np.array(vocab["surface_lower"]["mean"][:500], dtype=np.float32)
    sd_sl = np.array(vocab["surface_lower"]["std"][:500], dtype=np.float32)

    tbl = pq.read_table(
        stylo_dir / "chapter_stylometry_en.parquet",
        columns=[
            "work_id",
            "chapter_total",
            "norm_pos",
            "token_count",
            "mean_sent_len",
            "quote_rate",
            "surface_lower",
            "surface_pos",
        ],
    )
    wids = tbl["work_id"].to_pylist()
    ch_tots = tbl["chapter_total"].to_numpy(zero_copy_only=False)
    npos = tbl["norm_pos"].to_numpy(zero_copy_only=False)
    toks = tbl["token_count"].to_numpy(zero_copy_only=False)
    msl = tbl["mean_sent_len"].to_numpy(zero_copy_only=False)
    qrate = tbl["quote_rate"].to_numpy(zero_copy_only=False)

    sl_flat = tbl["surface_lower"].combine_chunks().values.to_numpy(zero_copy_only=False).reshape(len(wids), 500)
    sp_flat = tbl["surface_pos"].combine_chunks().values.to_numpy(zero_copy_only=False).reshape(len(wids), 500)

    # Filter to multi-chapter novels with substantive chapters
    keep = (ch_tots >= args.min_chapters) & (toks >= args.min_chapter_tokens)
    idxs = np.where(keep)[0]
    print(f"Loaded {len(wids):,d} chapters; analyzing {len(idxs):,d} chapters (>= {args.min_chapter_tokens} tok, >= {args.min_chapters} ch/novel)", flush=True)

    # Group indices by work_id
    by_work: dict[str, list[int]] = {}
    for idx in idxs.tolist():
        by_work.setdefault(wids[idx], []).append(idx)

    # Compute each chapter's L2-normalized z-scored Cosine Delta distance from its own novel centroid
    decile_sp: list[list[float]] = [[] for _ in range(10)]
    decile_sl: list[list[float]] = [[] for _ in range(10)]
    decile_qr: list[list[float]] = [[] for _ in range(10)]
    decile_msl: list[list[float]] = [[] for _ in range(10)]
    all_dist_sp: list[float] = []
    all_qr_dev: list[float] = []
    all_inv_sqrt_tok: list[float] = []
    all_dec: list[int] = []

    work_drift_scores: list[tuple[float, str, int]] = []

    for wid, rows in by_work.items():
        if len(rows) < args.min_chapters:
            continue
        r_arr = np.array(rows, dtype=np.int64)
        Z_sp = (sp_flat[r_arr] - mu_sp) / sd_sp
        U_sp = Z_sp / np.maximum(np.linalg.norm(Z_sp, axis=1, keepdims=True), 1e-8)
        cent_sp = U_sp.mean(axis=0)
        cent_sp /= max(float(np.linalg.norm(cent_sp)), 1e-8)
        d_sp = 1.0 - (U_sp @ cent_sp)

        Z_sl = (sl_flat[r_arr] - mu_sl) / sd_sl
        U_sl = Z_sl / np.maximum(np.linalg.norm(Z_sl, axis=1, keepdims=True), 1e-8)
        cent_sl = U_sl.mean(axis=0)
        cent_sl /= max(float(np.linalg.norm(cent_sl)), 1e-8)
        d_sl = 1.0 - (U_sl @ cent_sl)

        w_qr = qrate[r_arr]
        w_qr_mean = float(w_qr.mean())
        w_msl = msl[r_arr]
        w_np = npos[r_arr]
        w_tok = toks[r_arr]

        work_drift_scores.append((float(d_sp.mean()), wid, len(rows)))

        for i in range(len(rows)):
            dec = min(9, max(0, int(w_np[i] * 10.0)))
            decile_sp[dec].append(float(d_sp[i]))
            decile_sl[dec].append(float(d_sl[i]))
            decile_qr[dec].append(float(w_qr[i]))
            decile_msl[dec].append(float(w_msl[i]))
            all_dist_sp.append(float(d_sp[i]))
            all_qr_dev.append(abs(float(w_qr[i]) - w_qr_mean))
            all_inv_sqrt_tok.append(1.0 / np.sqrt(float(w_tok[i])))
            all_dec.append(dec)

    # OLS residualization of chapter drift on (1/sqrt(token_count), |quote_rate - work_mean|)
    y = np.array(all_dist_sp, dtype=np.float64)
    X_ctrl = np.column_stack([np.ones_like(y), np.array(all_inv_sqrt_tok), np.array(all_qr_dev)])
    beta, *_ = np.linalg.lstsq(X_ctrl, y, rcond=None)
    resid = y - (X_ctrl @ beta) + y.mean()
    dec_arr = np.array(all_dec)

    decile_summary: list[dict[str, Any]] = []
    print(f"\nNarrative-Time Stylistic Drift across {len(work_drift_scores):,d} English novels ({len(y):,d} chapters):")
    print("  Decile |  N chs | CosΔ(s_pos) | CosΔ(s_low) | ResidualΔ | Quote/1k | SentLen")
    for d in range(10):
        m_sp = float(np.mean(decile_sp[d]))
        m_sl = float(np.mean(decile_sl[d]))
        m_res = float(np.mean(resid[dec_arr == d]))
        m_qr = float(np.mean(decile_qr[d]))
        m_msl = float(np.mean(decile_msl[d]))
        print(f"  {d*10:2d}-{(d+1)*10:3d}% | {len(decile_sp[d]):6,d} |   {m_sp:.5f}   |   {m_sl:.5f}   |  {m_res:.5f}  |  {m_qr:6.2f}  |  {m_msl:5.2f}")
        decile_summary.append(
            {
                "decile": d,
                "label": f"{d*10}-{(d+1)*10}%",
                "n_chapters": len(decile_sp[d]),
                "mean_cos_delta_surface_pos": round(m_sp, 5),
                "mean_cos_delta_surface_lower": round(m_sl, 5),
                "mean_residualized_cos_delta": round(m_res, 5),
                "mean_quote_rate": round(m_qr, 3),
                "mean_sent_len": round(m_msl, 2),
            }
        )

    # Fetch titles/authors for highest & lowest drift novels
    work_drift_scores.sort(reverse=True)
    top_ids = [w for _, w, _ in work_drift_scores[:20]] + [w for _, w, _ in work_drift_scores[-10:]]
    con = sqlite3.connect(f"file:{snap / 'meta.sqlite'}?mode=ro", uri=True)
    ph = ",".join("?" for _ in top_ids)
    tmap = {
        r[0]: (r[1], r[2], r[3])
        for r in con.execute(
            f"""
            SELECT w.work_id, w.title, w.original_pub_year,
                   (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                    WHERE wa.work_id = w.work_id AND wa.role = 'creator' LIMIT 1)
            FROM works w WHERE w.work_id IN ({ph})
            """,
            top_ids,
        ).fetchall()
    }
    con.close()

    print("\nTop 10 Highest Internal Stylistic Drift Novels:")
    top_list = []
    for score, wid, nch in work_drift_scores[:15]:
        t, yr, auth = tmap.get(wid, (wid, None, ""))
        top_list.append({"work_id": wid, "title": t, "year": yr, "author": auth, "chapters": nch, "mean_cos_delta": round(score, 4)})
        if len(top_list) <= 10:
            print(f"  Δ={score:.4f} ({nch:2d} ch) | {wid:12s} ({str(yr):4s}) {(t or '')[:38]:38s} — {(auth or '')[:22]}")

    out_obj = {
        "n_novels": len(work_drift_scores),
        "n_chapters": int(len(y)),
        "control_r2": round(float(1.0 - np.var(y - X_ctrl @ beta) / np.var(y)), 4),
        "deciles": decile_summary,
        "highest_drift_novels": top_list,
    }
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(out_obj, indent=2), encoding="utf-8")
    print(f"\nWrote narrative drift report to {args.out}")


if __name__ == "__main__":
    main()
