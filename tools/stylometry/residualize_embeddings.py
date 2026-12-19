#!/usr/bin/env python3
"""Levchenko (2026) Progressive Residualization Waterfall:
Classical Stylometry vs. Neural Embeddings (`Qwen/Qwen3-Embedding-0.6B`).

Aligns `stylometry/work_stylometry_en.parquet` (SpaCy-derived `syntax_pos_dep`, `surface_lower`,
`surface_pos`, `lemma_pos`) with `exports/embeddings_works.parquet` (1024-dim Qwen3 embeddings)
across all overlapping English works (~14k novels), then evaluates:

  1. Progressive Ridge residualization of Qwen3 embeddings on classical stylometric features:
       Stage 0: Raw Qwen3-Embedding-0.6B (1024d)
       Stage 1: Residual after subtracting `syntax_pos_dep` (500 syntactic features)
       Stage 2: Residual after subtracting `syntax_pos_dep` + `surface_lower` (MFW-1000)
       Stage 3: Residual after subtracting `syntax_pos_dep` + `surface_pos` (MFW-2000)
  2. 5-fold authorship attribution accuracy across the top 30 prolific English novelists
     comparing Classical Cosine Delta (`surface_pos`, `surface_lower`, `lemma_pos`, `syntax_pos_dep`),
     Raw Qwen3 embeddings, and Style-Residualized Qwen3 embeddings!
  3. Concrete side-by-side Nearest Stylistic Neighbors (Cosine Delta) vs. Nearest Semantic
     Neighbors (Raw Qwen3) vs. Pure-Topic Neighbors (Residualized Qwen3) for canonical works.
"""

from __future__ import annotations

import argparse
import json
import sqlite3
from collections import Counter
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow.parquet as pq
from sklearn.linear_model import Ridge
from sklearn.model_selection import StratifiedKFold


def l2_norm(X: np.ndarray) -> np.ndarray:
    return X / np.maximum(np.linalg.norm(X, axis=1, keepdims=True), 1e-8)


def centroid_cv_accuracy(U: np.ndarray, y: np.ndarray, n_splits: int = 5) -> float:
    skf = StratifiedKFold(n_splits=n_splits, shuffle=True, random_state=42)
    classes = np.unique(y)
    correct = 0
    for tr, va in skf.split(U, y):
        cents = np.vstack([U[tr][y[tr] == c].mean(axis=0) for c in classes])
        cents = l2_norm(cents)
        preds = classes[(U[va] @ cents.T).argmax(axis=1)]
        correct += int((preds == y[va]).sum())
    return correct / len(y)


def main() -> None:
    ap = argparse.ArgumentParser(description="Levchenko (2026) Stylometry-vs-Embeddings residualization study")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--top-authors", type=int, default=30)
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/stylometry-vs-embeddings-residualization.json"))
    args = ap.parse_args()

    snap = args.snapshot_dir.resolve()
    stylo_dir = snap / "stylometry"

    # 1. Load stylometry table & Qwen3 embeddings and align by work_id
    st_tbl = pq.read_table(
        stylo_dir / "work_stylometry_en.parquet",
        columns=["work_id", "surface_lower", "surface_pos", "lemma_pos", "syntax_pos_dep"],
    )
    st_wids = st_tbl["work_id"].to_pylist()
    st_idx = {w: i for i, w in enumerate(st_wids)}

    emb_tbl = pq.read_table(snap / "exports" / "embeddings_works.parquet", columns=["work_id", "embedding"])
    emb_wids = emb_tbl["work_id"].to_pylist()
    emb_dim = emb_tbl["embedding"].type.list_size
    emb_all = emb_tbl["embedding"].combine_chunks().values.to_numpy(zero_copy_only=False).astype(np.float32).reshape(len(emb_wids), emb_dim)

    common_wids: list[str] = []
    st_rows: list[int] = []
    emb_rows: list[int] = []
    for j, wid in enumerate(emb_wids):
        i = st_idx.get(wid)
        if i is not None:
            common_wids.append(wid)
            st_rows.append(i)
            emb_rows.append(j)

    st_r = np.array(st_rows, dtype=np.int64)
    emb_r = np.array(emb_rows, dtype=np.int64)
    E = l2_norm(emb_all[emb_r].astype(np.float64))

    def get_z(col_name: str, cap: int | None = None) -> np.ndarray:
        col = st_tbl[col_name]
        dim = col.type.list_size
        arr = col.combine_chunks().values.to_numpy(zero_copy_only=False).reshape(len(st_wids), dim)[st_r]
        if cap is not None:
            arr = arr[:, :cap]
        arr = arr.astype(np.float64)
        mu = arr.mean(axis=0)
        sd = arr.std(axis=0, ddof=1)
        sd[sd < 1e-12] = 1.0
        return (arr - mu) / sd

    Z_synx = get_z("syntax_pos_dep")
    Z_sl_1k = get_z("surface_lower", 1000)
    Z_sp_1k = get_z("surface_pos", 1000)
    Z_sp_2k = get_z("surface_pos", 2000)
    Z_lp_1k = get_z("lemma_pos", 1000)

    print(f"Aligned {len(common_wids):,d} English works with BOTH SpaCy stylometry AND 1024d Qwen3 embeddings", flush=True)

    # 2. Progressive Ridge residualization waterfall (5-fold out-of-fold residuals so zero overfitting!)
    def oof_residualize(X_feat: np.ndarray, Y: np.ndarray, alpha: float = 500.0) -> tuple[np.ndarray, float]:
        n = len(Y)
        preds = np.empty_like(Y)
        fold_size = (n + 4) // 5
        perm = np.random.default_rng(42).permutation(n)
        for k in range(5):
            va = perm[k * fold_size : (k + 1) * fold_size]
            tr = np.concatenate([perm[: k * fold_size], perm[(k + 1) * fold_size :]])
            reg = Ridge(alpha=alpha, solver="cholesky")
            reg.fit(X_feat[tr], Y[tr])
            preds[va] = reg.predict(X_feat[va])
        res = Y - preds
        # Variance explained R^2 across all 1024 embedding dimensions
        ss_res = float(np.sum((Y - preds) ** 2))
        ss_tot = float(np.sum((Y - Y.mean(axis=0)) ** 2))
        r2 = 1.0 - ss_res / ss_tot
        return l2_norm(res), r2

    E_res_synx, r2_synx = oof_residualize(l2_norm(Z_synx), E, alpha=50.0)
    E_res_sl, r2_sl = oof_residualize(np.hstack([l2_norm(Z_synx), l2_norm(Z_sl_1k)]), E, alpha=100.0)
    E_res_sp, r2_sp = oof_residualize(np.hstack([l2_norm(Z_synx), l2_norm(Z_sp_2k)]), E, alpha=150.0)

    print(
        f"Out-of-fold R^2 predicting 1024d Qwen3 embeddings from stylometry:\n"
        f"  Stage 1 (syntax_pos_dep 500)        : R^2 = {r2_synx:.4f}\n"
        f"  Stage 2 (+ surface_lower MFW-1000)  : R^2 = {r2_sl:.4f}\n"
        f"  Stage 3 (+ surface_pos MFW-2000)    : R^2 = {r2_sp:.4f}",
        flush=True,
    )

    # 3. 5-fold multi-author attribution benchmark across top N prolific solo novelists
    con = sqlite3.connect(f"file:{snap / 'meta.sqlite'}?mode=ro", uri=True)
    work_meta: dict[str, tuple[str, int | None, str]] = {}
    for i in range(0, len(common_wids), 800):
        chunk = common_wids[i : i + 800]
        ph = ",".join("?" for _ in chunk)
        for wid, title, yr, auth, n_auth in con.execute(
            f"""
            SELECT w.work_id, w.title, w.original_pub_year,
                   (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                    WHERE wa.work_id = w.work_id AND wa.role = 'creator' LIMIT 1),
                   (SELECT COUNT(*) FROM work_agents wa2 WHERE wa2.work_id = w.work_id AND wa2.role = 'creator')
            FROM works w WHERE w.work_id IN ({ph})
            """,
            chunk,
        ).fetchall():
            if n_auth == 1 and auth and auth.lower() not in ("anonymous", "various", "unknown"):
                work_meta[wid] = (title or wid, yr, auth)
    con.close()

    auth_counts = Counter(m[2] for m in work_meta.values())
    top_auths = {a for a, c in auth_counts.most_common(args.top_authors) if c >= 10}
    bench_idx = [i for i, w in enumerate(common_wids) if w in work_meta and work_meta[w][2] in top_auths]
    bench_y = np.array([work_meta[common_wids[i]][2] for i in bench_idx])
    chance = 1.0 / len(top_auths)
    print(f"\n5-Fold Multi-Author Attribution ({len(top_auths)} authors, {len(bench_idx):,d} novels; chance = {chance*100:.1f}%):")

    reps = [
        ("Classical surface_pos (MFW-2000 Cosine Δ)", l2_norm(Z_sp_2k)),
        ("Classical surface_pos (MFW-1000 Cosine Δ)", l2_norm(Z_sp_1k)),
        ("Classical surface_lower (MFW-1000 Cosine Δ)", l2_norm(Z_sl_1k)),
        ("Classical lemma_pos (MFW-1000 Cosine Δ)", l2_norm(Z_lp_1k)),
        ("Classical syntax_pos_dep (500 features)", l2_norm(Z_synx)),
        ("Raw Qwen3-Embedding-0.6B (1024d)", E),
        ("Qwen3 residualized on syntax_pos_dep", E_res_synx),
        ("Qwen3 residualized on syntax + surface_lower", E_res_sl),
        ("Qwen3 residualized on syntax + surface_pos", E_res_sp),
    ]
    waterfall_results = []
    for name, U in reps:
        acc = centroid_cv_accuracy(U[bench_idx], bench_y)
        mult = acc / chance
        print(f"  {name:46s}: {acc*100:5.1f}%  ({mult:4.1f}x chance)", flush=True)
        waterfall_results.append({"representation": name, "accuracy": round(acc, 4), "x_chance": round(mult, 2)})

    # 4. Side-by-side Nearest Stylistic vs. Semantic vs. Pure-Topic Neighbors for showcase novels
    U_style = l2_norm(Z_sp_1k)
    showcase_qids = ["wd:Q170583", "wd:Q219552", "wd:Q150827", "wd:Q7742035", "wd:Q7045074"]
    wid_to_pos = {w: i for i, w in enumerate(common_wids)}
    neighbors_out: list[dict[str, Any]] = []
    print("\nSide-by-Side Neighbor Comparison (Pure Style vs. Raw Qwen3 vs. Residualized Topic):")
    for qid in showcase_qids:
        pos = wid_to_pos.get(qid)
        if pos is None:
            continue
        t, yr, auth = work_meta.get(qid, (qid, None, ""))
        def top5(M: np.ndarray) -> list[dict[str, Any]]:
            sims = M @ M[pos]
            sims[pos] = -2.0
            top = np.argsort(sims)[::-1][:5]
            return [
                {
                    "work_id": common_wids[k],
                    "title": work_meta.get(common_wids[k], (common_wids[k], None, ""))[0],
                    "author": work_meta.get(common_wids[k], ("", None, ""))[2],
                    "sim": round(float(sims[k]), 4),
                }
                for k in top
            ]
        st5, em5, tp5 = top5(U_style), top5(E), top5(E_res_sp)
        print(f"\n  Target: {t} ({yr}, {auth})")
        print("    Stylometric (CosΔ): ", ", ".join(f"{x['title'][:22]} [{x['author'].split(',')[0]}]" for x in st5[:3]))
        print("    Raw Qwen3 Embed   : ", ", ".join(f"{x['title'][:22]} [{x['author'].split(',')[0]}]" for x in em5[:3]))
        print("    Residualized Topic: ", ", ".join(f"{x['title'][:22]} [{x['author'].split(',')[0]}]" for x in tp5[:3]))
        neighbors_out.append({"work_id": qid, "title": t, "author": auth, "stylometric": st5, "raw_qwen3": em5, "residualized_topic": tp5})

    report = {
        "n_aligned_works": len(common_wids),
        "n_bench_authors": len(top_auths),
        "n_bench_novels": len(bench_idx),
        "r2_embedding_from_stylometry": {
            "syntax_pos_dep": round(r2_synx, 4),
            "syntax_plus_surface_lower": round(r2_sl, 4),
            "syntax_plus_surface_pos": round(r2_sp, 4),
        },
        "attribution_waterfall": waterfall_results,
        "showcase_neighbors": neighbors_out,
    }
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(report, indent=2), encoding="utf-8")
    print(f"\nWrote residualization report to {args.out}")


if __name__ == "__main__":
    main()
