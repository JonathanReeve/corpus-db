#!/usr/bin/env python3
"""Vectorized PyArrow C++ + NumPy extractor for corpus-wide work-level and chapter-level
stylometric feature tables directly from Corpus-DB v2's SpaCy Parquet token archive
(15,600+ works, 1.6B tokens, zero re-tokenization, ~50x faster than Python token loops).

Outputs under `<snapshot>/stylometry/`:
  - `vocab_en.json`
      Exact ordered vocabularies + corpus z-score mean/std (`ddof=1`) for all 4 counting modes:
        * `surface_lower`  (top 2,000 lowercased alphabetic surface tokens — exact `stylo` baseline)
        * `surface_pos`    (top 2,000 `text.lower()/UPOS` — disambiguates function-word homographs)
        * `lemma_pos`      (top 2,000 `lemma.lower()/UPOS` — POS-safe morphological normalization)
        * `syntax_pos_dep` (top 500 `POS2:` UPOS bigrams + `DEP:` dependency labels)
  - `work_stylometry_en.parquet`
      Per-work relative frequencies across all 4 modes + structural metrics.
  - `chapter_stylometry_en.parquet`
      Per-chapter (`bodymatter`, `>= 300` alpha tokens) top-500 `surface_lower` & `surface_pos`
      relative frequencies, `segment_idx`, `norm_pos`, `token_count`, `mean_sent_len`, `quote_rate`.
  - `stylo_index_en.bin` (`CDSM v1`)
      Compact int8-quantized L2-normalized z-scored MFW-1000 `surface_pos` index for <2 ms
      Cosine (Würzburg) Delta nearest stylistic neighbor queries.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import os
import sqlite3
import struct
import time
from collections import Counter
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow as pa
import pyarrow.compute as pc
import pyarrow.parquet as pq

# Worker globals (PyArrow C++ value_sets for instant `pc.index_in` lookup!)
_PA_SURF: pa.Array | None = None
_PA_SPOS: pa.Array | None = None
_PA_LPOS: pa.Array | None = None
_PA_DEP: pa.Array | None = None
_DEP_TO_SYNX: np.ndarray | None = None
_POS2_MAP: dict[tuple[str, str], int] = {}
_N_SURF = 2000
_N_SPOS = 2000
_N_LPOS = 2000
_N_SYNX = 500
_CH_MFW = 500
_QUOTE_SET = pa.array(['"', "“", "”", "«", "»"], type=pa.string())


def _vc_to_counter(arr: pa.Array, limit: int = 6000) -> Counter[str]:
    vc = pc.value_counts(arr)
    vals = vc.field("values").to_pylist()
    cnts = vc.field("counts").to_pylist()
    pairs = sorted(zip(cnts, vals), reverse=True)[:limit]
    return Counter({v: int(c) for c, v in pairs if v is not None})


def _pass1_sample_worker(pq_path_str: str) -> tuple[Counter[str], Counter[str], Counter[str], Counter[str], int, int] | None:
    p = Path(pq_path_str)
    if not p.exists():
        return None
    try:
        tbl = pq.read_table(p, columns=["segment_idx", "division", "text", "lemma", "pos", "dep", "is_alpha"])
    except Exception:
        return None

    bm = tbl.filter(pc.equal(tbl["division"], "bodymatter"))
    if bm.num_rows < 500:
        return None

    # Syntax counts: DEP labels + UPOS bigrams via vectorized integer codes
    dep_str = pc.cast(bm["dep"], pa.string())
    c_dep_raw = _vc_to_counter(dep_str, limit=200)
    c_synx: Counter[str] = Counter({f"DEP:{k}": v for k, v in c_dep_raw.items()})
    n_synx = int(bm.num_rows)

    pos_dict = pc.dictionary_encode(pc.cast(bm["pos"], pa.string())).combine_chunks()
    pos_vocab = pos_dict.dictionary.to_pylist()
    pos_idx = pos_dict.indices.to_numpy(zero_copy_only=False).astype(np.int32)
    seg_np = bm["segment_idx"].to_numpy(zero_copy_only=False)
    if len(pos_idx) > 1:
        same_seg = seg_np[:-1] == seg_np[1:]
        nv = len(pos_vocab)
        bg = pos_idx[:-1][same_seg] * nv + pos_idx[1:][same_seg]
        bc = np.bincount(bg, minlength=nv * nv)
        nz = np.nonzero(bc)[0]
        for code in nz.tolist():
            a, b = divmod(code, nv)
            c_synx[f"POS2:{pos_vocab[a]}_{pos_vocab[b]}"] += int(bc[code])
        n_synx += int(same_seg.sum())

    # Alpha tokens for lexical modes
    abm = bm.filter(bm["is_alpha"])
    n_alpha = int(abm.num_rows)
    if n_alpha < 500:
        return None

    lw = pc.utf8_lower(abm["text"])
    ll = pc.utf8_lower(abm["lemma"])
    ps = pc.cast(abm["pos"], pa.string())
    spos = pc.binary_join_element_wise(lw, ps, "/")
    lpos = pc.binary_join_element_wise(ll, ps, "/")

    return (
        _vc_to_counter(lw, 5000),
        _vc_to_counter(spos, 5000),
        _vc_to_counter(lpos, 5000),
        Counter(dict(c_synx.most_common(1000))),
        n_alpha,
        n_synx,
    )


def _init_pass2_worker(
    v_surf: list[str],
    v_spos: list[str],
    v_lpos: list[str],
    v_synx: list[str],
    ch_mfw: int,
) -> None:
    global _PA_SURF, _PA_SPOS, _PA_LPOS, _PA_DEP, _DEP_TO_SYNX, _POS2_MAP
    global _N_SURF, _N_SPOS, _N_LPOS, _N_SYNX, _CH_MFW

    _PA_SURF = pa.array(v_surf, type=pa.string())
    _PA_SPOS = pa.array(v_spos, type=pa.string())
    _PA_LPOS = pa.array(v_lpos, type=pa.string())
    _N_SURF = len(v_surf)
    _N_SPOS = len(v_spos)
    _N_LPOS = len(v_lpos)
    _N_SYNX = len(v_synx)
    _CH_MFW = ch_mfw

    dep_labels: list[str] = []
    dep_targets: list[int] = []
    _POS2_MAP = {}
    for idx, feat in enumerate(v_synx):
        if feat.startswith("DEP:"):
            dep_labels.append(feat[4:])
            dep_targets.append(idx)
        elif feat.startswith("POS2:"):
            a, b = feat[5:].split("_", 1)
            _POS2_MAP[(a, b)] = idx
    _PA_DEP = pa.array(dep_labels, type=pa.string())
    _DEP_TO_SYNX = np.array(dep_targets, dtype=np.int32)


def _bincount_index_in(arr: pa.Array, vocab_pa: pa.Array, n_vocab: int) -> np.ndarray:
    idx_arr = pc.index_in(arr, value_set=vocab_pa)
    valid = idx_arr.drop_null().to_numpy(zero_copy_only=False)
    if len(valid) == 0:
        return np.zeros(n_vocab, dtype=np.float32)
    return np.bincount(valid, minlength=n_vocab).astype(np.float32)


def _pass2_extract_worker(task: tuple[str, str, str]) -> dict[str, Any] | None:
    wid, mid, pq_path_str = task
    p = Path(pq_path_str)
    if not p.exists():
        return None
    try:
        tbl = pq.read_table(
            p,
            columns=["segment_idx", "division", "sent_id", "text", "lemma", "pos", "dep", "is_alpha"],
        )
    except Exception:
        return None

    bm = tbl.filter(pc.equal(tbl["division"], "bodymatter"))
    n_bm = int(bm.num_rows)
    if n_bm < 500:
        return None

    seg_bm = bm["segment_idx"].to_numpy(zero_copy_only=False).astype(np.int64)
    sent_bm = bm["sent_id"].to_numpy(zero_copy_only=False).astype(np.int64)

    # Quote count & sentence count (vectorized!)
    is_quote = pc.is_in(bm["text"], value_set=_QUOTE_SET).to_numpy(zero_copy_only=False)
    w_quotes = int(is_quote.sum())

    # Unique (seg, sent_id) count via 64-bit packed key
    packed_sent = (seg_bm << 32) | (sent_bm & 0xFFFFFFFF)
    w_nsents = max(1, int(len(np.unique(packed_sent))))

    # Syntax counts (DEP + POS2 bigrams) in C++ / NumPy
    w_synx = np.zeros(_N_SYNX, dtype=np.float32)
    dep_idx = pc.index_in(pc.cast(bm["dep"], pa.string()), value_set=_PA_DEP).drop_null().to_numpy(zero_copy_only=False)
    if len(dep_idx) > 0:
        mapped_dep = _DEP_TO_SYNX[dep_idx]
        w_synx += np.bincount(mapped_dep, minlength=_N_SYNX).astype(np.float32)
    w_synx_tot = n_bm

    pos_dict = pc.dictionary_encode(pc.cast(bm["pos"], pa.string())).combine_chunks()
    pos_vocab = pos_dict.dictionary.to_pylist()
    pos_codes = pos_dict.indices.to_numpy(zero_copy_only=False).astype(np.int32)
    if len(pos_codes) > 1:
        same_seg = seg_bm[:-1] == seg_bm[1:]
        nv = len(pos_vocab)
        bg = pos_codes[:-1][same_seg] * nv + pos_codes[1:][same_seg]
        bc = np.bincount(bg, minlength=nv * nv)
        nz = np.nonzero(bc)[0]
        for code in nz.tolist():
            a, b = divmod(code, nv)
            j = _POS2_MAP.get((pos_vocab[a], pos_vocab[b]))
            if j is not None:
                w_synx[j] += float(bc[code])
        w_synx_tot += int(same_seg.sum())
    if w_synx_tot > 0:
        w_synx *= np.float32(1.0 / w_synx_tot)

    # Filter alpha tokens for lexical + chapter vectors
    abm = bm.filter(bm["is_alpha"])
    w_alpha = int(abm.num_rows)
    if w_alpha < 500:
        return None

    lw = pc.utf8_lower(abm["text"])
    ll = pc.utf8_lower(abm["lemma"])
    ps = pc.cast(abm["pos"], pa.string())
    spos = pc.binary_join_element_wise(lw, ps, "/")
    lpos = pc.binary_join_element_wise(ll, ps, "/")

    surf_idx_pa = pc.index_in(lw, value_set=_PA_SURF)
    spos_idx_pa = pc.index_in(spos, value_set=_PA_SPOS)
    lpos_idx_pa = pc.index_in(lpos, value_set=_PA_LPOS)

    inv_a = np.float32(1.0 / w_alpha)
    v_surf_valid = surf_idx_pa.drop_null().to_numpy(zero_copy_only=False)
    w_surf = (np.bincount(v_surf_valid, minlength=_N_SURF).astype(np.float32) * inv_a) if len(v_surf_valid) else np.zeros(_N_SURF, dtype=np.float32)
    v_spos_valid = spos_idx_pa.drop_null().to_numpy(zero_copy_only=False)
    w_spos = (np.bincount(v_spos_valid, minlength=_N_SPOS).astype(np.float32) * inv_a) if len(v_spos_valid) else np.zeros(_N_SPOS, dtype=np.float32)
    v_lpos_valid = lpos_idx_pa.drop_null().to_numpy(zero_copy_only=False)
    w_lpos = (np.bincount(v_lpos_valid, minlength=_N_LPOS).astype(np.float32) * inv_a) if len(v_lpos_valid) else np.zeros(_N_LPOS, dtype=np.float32)

    # Vectorized chapter-level 2D bincount!
    seg_a = abm["segment_idx"].to_numpy(zero_copy_only=False).astype(np.int64)
    uniq_segs, seg_inv, seg_counts = np.unique(seg_a, return_inverse=True, return_counts=True)
    valid_mask = seg_counts >= 300
    valid_seg_positions = np.where(valid_mask)[0]
    n_valid = len(valid_seg_positions)

    chapters: list[dict[str, Any]] = []
    if n_valid > 0:
        n_segs = len(uniq_segs)
        ch_k = _CH_MFW

        # Fill missing indices with -1 in numpy
        s_np = surf_idx_pa.fill_null(-1).to_numpy(zero_copy_only=False).astype(np.int64)
        sp_np = spos_idx_pa.fill_null(-1).to_numpy(zero_copy_only=False).astype(np.int64)

        m_s = (s_np >= 0) & (s_np < ch_k)
        ch_surf_mat = np.bincount(seg_inv[m_s] * ch_k + s_np[m_s], minlength=n_segs * ch_k).reshape(n_segs, ch_k).astype(np.float32)

        m_sp = (sp_np >= 0) & (sp_np < ch_k)
        ch_spos_mat = np.bincount(seg_inv[m_sp] * ch_k + sp_np[m_sp], minlength=n_segs * ch_k).reshape(n_segs, ch_k).astype(np.float32)

        # Per-segment quote counts & sentence counts (fast grouped lookup)
        q_segs = seg_bm[is_quote]
        q_map: dict[int, int] = {}
        if len(q_segs):
            qu, qc = np.unique(q_segs, return_counts=True)
            q_map = dict(zip(qu.tolist(), qc.tolist()))

        uniq_ps = np.unique(packed_sent)
        sent_segs = uniq_ps >> 32
        su, sc = np.unique(sent_segs, return_counts=True)
        s_map = dict(zip(su.tolist(), sc.tolist()))

        tot_valid_toks = int(seg_counts[valid_seg_positions].sum())
        cum = 0
        for ord_i, sp_idx in enumerate(valid_seg_positions.tolist()):
            sidx = int(uniq_segs[sp_idx])
            cnt = int(seg_counts[sp_idx])
            mid_tok = cum + cnt * 0.5
            cum += cnt
            norm_pos = (mid_tok / tot_valid_toks) if tot_valid_toks > 0 else (ord_i / max(1, n_valid - 1))
            inv_c = np.float32(1.0 / cnt)
            n_cs = max(1, s_map.get(sidx, 1))
            chapters.append(
                {
                    "work_id": wid,
                    "manifestation_id": mid,
                    "segment_idx": sidx,
                    "chapter_ord": ord_i,
                    "chapter_total": n_valid,
                    "norm_pos": round(float(norm_pos), 4),
                    "token_count": cnt,
                    "mean_sent_len": round(float(cnt / n_cs), 2),
                    "quote_rate": round(float(q_map.get(sidx, 0) * 1000.0 / cnt), 3),
                    "surface_lower": ch_surf_mat[sp_idx] * inv_c,
                    "surface_pos": ch_spos_mat[sp_idx] * inv_c,
                }
            )

    return {
        "work_id": wid,
        "manifestation_id": mid,
        "token_count": w_alpha,
        "sentence_count": w_nsents,
        "mean_sent_len": round(float(w_alpha / w_nsents), 2),
        "quote_rate": round(float(w_quotes * 1000.0 / w_alpha), 3),
        "surface_lower": w_surf,
        "surface_pos": w_spos,
        "lemma_pos": w_lpos,
        "syntax_pos_dep": w_synx,
        "chapters": chapters,
    }


def write_stylo_bin(path: Path, mode_name: str, work_ids: list[str], Z: np.ndarray, mfw_dim: int = 1000) -> None:
    dim = min(mfw_dim, Z.shape[1])
    sub = Z[:, :dim].astype(np.float32)
    norms = np.linalg.norm(sub, axis=1, keepdims=True)
    sub = sub / np.maximum(norms, 1e-8)
    q_vecs = np.clip(np.rint(sub * 127.0), -127, 127).astype(np.int8)

    mb = mode_name.encode("utf-8")
    tmp = path.with_suffix(".bin.tmp")
    with tmp.open("wb") as f:
        f.write(b"CDSM")
        f.write(struct.pack("<HIHH", 1, len(work_ids), dim, len(mb)))
        f.write(mb)
        for i, wid in enumerate(work_ids):
            wb = wid.encode("utf-8")
            f.write(struct.pack("<H", len(wb)))
            f.write(wb)
            f.write(q_vecs[i].tobytes())
    os.replace(tmp, path)
    print(f"Wrote {path} ({path.stat().st_size / 1e6:.1f} MB, {len(work_ids):,d} x {dim}d int8)", flush=True)


def main() -> None:
    ap = argparse.ArgumentParser(description="Vectorized SpaCy-to-Stylometry Parquet extractor")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--out-dir", type=Path, default=None)
    ap.add_argument("--workers", type=int, default=8)
    ap.add_argument("--vocab-sample", type=int, default=1500)
    ap.add_argument("--culling", type=float, default=10.0)
    ap.add_argument("--limit", type=int, default=0)
    args = ap.parse_args()

    snap = args.snapshot_dir.resolve()
    out_dir = (args.out_dir or (snap / "stylometry")).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    ann_db = snap / "annotations" / "annotations.sqlite"
    ann_blobs = snap / "annotations" / "blobs"
    con = sqlite3.connect(f"file:{ann_db}?mode=ro", uri=True)
    rows = con.execute(
        """
        SELECT work_id, manifestation_id, tokens_blob_sha256
        FROM manifestation_annotations
        WHERE token_count >= 1000
        ORDER BY work_id
        """
    ).fetchall()
    con.close()

    tasks: list[tuple[str, str, str]] = []
    seen_w: set[str] = set()
    for wid, mid, sha in rows:
        if wid in seen_w:
            continue
        p = ann_blobs / sha[:2] / f"{sha}.parquet"
        if p.exists():
            seen_w.add(wid)
            tasks.append((wid, mid, str(p)))
    if args.limit > 0:
        tasks = tasks[: args.limit]
    print(f"Found {len(tasks):,d} SpaCy-annotated English works ready for vectorized stylometry extraction", flush=True)

    # Pass 1: Build global vocabularies
    t0 = time.monotonic()
    rng = np.random.default_rng(42)
    sample_n = min(args.vocab_sample, len(tasks))
    sample_paths = [tasks[i][2] for i in rng.choice(len(tasks), size=sample_n, replace=False)]

    df_surf, df_spos, df_lpos, df_synx = Counter(), Counter(), Counter(), Counter()
    rel_surf, rel_spos, rel_lpos, rel_synx = Counter(), Counter(), Counter(), Counter()
    n_ok = 0

    with concurrent.futures.ProcessPoolExecutor(max_workers=args.workers) as pool:
        for res in pool.map(_pass1_sample_worker, sample_paths, chunksize=16):
            if res is None:
                continue
            cs, csp, clp, csy, na, nsy = res
            n_ok += 1
            inva = 1.0 / na
            invs = 1.0 / max(1, nsy)
            for k, v in cs.items():
                df_surf[k] += 1
                rel_surf[k] += v * inva
            for k, v in csp.items():
                df_spos[k] += 1
                rel_spos[k] += v * inva
            for k, v in clp.items():
                df_lpos[k] += 1
                rel_lpos[k] += v * inva
            for k, v in csy.items():
                df_synx[k] += 1
                rel_synx[k] += v * invs

    min_df = max(1, int((args.culling / 100.0) * n_ok))

    def top_vocab(rel_c: Counter[str], df_c: Counter[str], k: int) -> list[str]:
        elig = [(rel_c[t] / n_ok, t) for t, d in df_c.items() if d >= min_df]
        elig.sort(key=lambda x: (-x[0], x[1]))
        return [t for _, t in elig[:k]]

    v_surf = top_vocab(rel_surf, df_surf, 2000)
    v_spos = top_vocab(rel_spos, df_spos, 2000)
    v_lpos = top_vocab(rel_lpos, df_lpos, 2000)
    v_synx = top_vocab(rel_synx, df_synx, 500)
    print(
        f"Pass 1 vocab built from {n_ok:,d} works in {time.monotonic() - t0:.1f}s: "
        f"surf={len(v_surf)}, spos={len(v_spos)}, lpos={len(v_lpos)}, synx={len(v_synx)}",
        flush=True,
    )

    # Pass 2: Extract work-level + chapter-level vectors across ALL works
    t1 = time.monotonic()
    w_ids: list[str] = []
    w_mids: list[str] = []
    w_toks: list[int] = []
    w_sents: list[int] = []
    w_msl: list[float] = []
    w_qr: list[float] = []
    m_surf_rows: list[np.ndarray] = []
    m_spos_rows: list[np.ndarray] = []
    m_lpos_rows: list[np.ndarray] = []
    m_synx_rows: list[np.ndarray] = []

    ch_schema = pa.schema(
        [
            pa.field("work_id", pa.string()),
            pa.field("manifestation_id", pa.string()),
            pa.field("segment_idx", pa.int32()),
            pa.field("chapter_ord", pa.int32()),
            pa.field("chapter_total", pa.int32()),
            pa.field("norm_pos", pa.float32()),
            pa.field("token_count", pa.int32()),
            pa.field("mean_sent_len", pa.float32()),
            pa.field("quote_rate", pa.float32()),
            pa.field("surface_lower", pa.list_(pa.float32(), 500)),
            pa.field("surface_pos", pa.list_(pa.float32(), 500)),
        ]
    )
    ch_pq_path = out_dir / "chapter_stylometry_en.parquet"
    ch_tmp = ch_pq_path.with_suffix(".parquet.tmp")
    ch_writer = pq.ParquetWriter(ch_tmp, ch_schema, compression="zstd", compression_level=3)
    ch_buf: list[dict[str, Any]] = []
    total_chapters = 0

    def flush_chapters() -> None:
        nonlocal ch_buf, total_chapters
        if not ch_buf:
            return
        n_b = len(ch_buf)
        flat_s = np.vstack([c["surface_lower"] for c in ch_buf]).reshape(-1)
        flat_sp = np.vstack([c["surface_pos"] for c in ch_buf]).reshape(-1)
        tbl = pa.table(
            {
                "work_id": pa.array([c["work_id"] for c in ch_buf], type=pa.string()),
                "manifestation_id": pa.array([c["manifestation_id"] for c in ch_buf], type=pa.string()),
                "segment_idx": pa.array([c["segment_idx"] for c in ch_buf], type=pa.int32()),
                "chapter_ord": pa.array([c["chapter_ord"] for c in ch_buf], type=pa.int32()),
                "chapter_total": pa.array([c["chapter_total"] for c in ch_buf], type=pa.int32()),
                "norm_pos": pa.array([c["norm_pos"] for c in ch_buf], type=pa.float32()),
                "token_count": pa.array([c["token_count"] for c in ch_buf], type=pa.int32()),
                "mean_sent_len": pa.array([c["mean_sent_len"] for c in ch_buf], type=pa.float32()),
                "quote_rate": pa.array([c["quote_rate"] for c in ch_buf], type=pa.float32()),
                "surface_lower": pa.FixedSizeListArray.from_arrays(pa.array(flat_s, type=pa.float32()), 500),
                "surface_pos": pa.FixedSizeListArray.from_arrays(pa.array(flat_sp, type=pa.float32()), 500),
            },
            schema=ch_schema,
        )
        ch_writer.write_table(tbl)
        total_chapters += n_b
        ch_buf = []

    done = 0
    with concurrent.futures.ProcessPoolExecutor(
        max_workers=args.workers,
        initializer=_init_pass2_worker,
        initargs=(v_surf, v_spos, v_lpos, v_synx, 500),
    ) as pool:
        for res in pool.map(_pass2_extract_worker, tasks, chunksize=16):
            done += 1
            if res is not None:
                w_ids.append(res["work_id"])
                w_mids.append(res["manifestation_id"])
                w_toks.append(res["token_count"])
                w_sents.append(res["sentence_count"])
                w_msl.append(res["mean_sent_len"])
                w_qr.append(res["quote_rate"])
                m_surf_rows.append(res["surface_lower"])
                m_spos_rows.append(res["surface_pos"])
                m_lpos_rows.append(res["lemma_pos"])
                m_synx_rows.append(res["syntax_pos_dep"])
                ch_buf.extend(res["chapters"])
                if len(ch_buf) >= 25_000:
                    flush_chapters()
            if done % 2000 == 0 or done == len(tasks):
                el = time.monotonic() - t1
                print(
                    f"  [{done:,d}/{len(tasks):,d}] extracted {len(w_ids):,d} works, "
                    f"{total_chapters + len(ch_buf):,d} chapters ({done / max(el, 0.1):.1f} works/s)",
                    flush=True,
                )

    flush_chapters()
    ch_writer.close()
    os.replace(ch_tmp, ch_pq_path)

    M_surf = np.vstack(m_surf_rows)
    M_spos = np.vstack(m_spos_rows)
    M_lpos = np.vstack(m_lpos_rows)
    M_synx = np.vstack(m_synx_rows)

    def stats(M: np.ndarray) -> tuple[list[float], list[float], np.ndarray]:
        mu = M.mean(axis=0, dtype=np.float64)
        sd = M.std(axis=0, ddof=1, dtype=np.float64)
        sd_safe = np.where(sd < 1e-12, 1.0, sd)
        Z = ((M.astype(np.float64) - mu) / sd_safe).astype(np.float32)
        return [round(float(x), 8) for x in mu], [round(float(x), 8) for x in sd_safe], Z

    mu_surf, sd_surf, _ = stats(M_surf)
    mu_spos, sd_spos, Z_spos = stats(M_spos)
    mu_lpos, sd_lpos, _ = stats(M_lpos)
    mu_synx, sd_synx, _ = stats(M_synx)

    vocab_payload = {
        "language": "en",
        "work_count": len(w_ids),
        "chapter_count": total_chapters,
        "culling_pct": args.culling,
        "surface_lower": {"vocab": v_surf, "mean": mu_surf, "std": sd_surf},
        "surface_pos": {"vocab": v_spos, "mean": mu_spos, "std": sd_spos},
        "lemma_pos": {"vocab": v_lpos, "mean": mu_lpos, "std": sd_lpos},
        "syntax_pos_dep": {"vocab": v_synx, "mean": mu_synx, "std": sd_synx},
    }
    (out_dir / "vocab_en.json").write_text(json.dumps(vocab_payload), encoding="utf-8")

    work_pq_path = out_dir / "work_stylometry_en.parquet"
    w_tbl = pa.table(
        {
            "work_id": pa.array(w_ids, type=pa.string()),
            "manifestation_id": pa.array(w_mids, type=pa.string()),
            "token_count": pa.array(w_toks, type=pa.int32()),
            "sentence_count": pa.array(w_sents, type=pa.int32()),
            "mean_sent_len": pa.array(w_msl, type=pa.float32()),
            "quote_rate": pa.array(w_qr, type=pa.float32()),
            "surface_lower": pa.FixedSizeListArray.from_arrays(pa.array(M_surf.reshape(-1), type=pa.float32()), len(v_surf)),
            "surface_pos": pa.FixedSizeListArray.from_arrays(pa.array(M_spos.reshape(-1), type=pa.float32()), len(v_spos)),
            "lemma_pos": pa.FixedSizeListArray.from_arrays(pa.array(M_lpos.reshape(-1), type=pa.float32()), len(v_lpos)),
            "syntax_pos_dep": pa.FixedSizeListArray.from_arrays(pa.array(M_synx.reshape(-1), type=pa.float32()), len(v_synx)),
        }
    )
    pq.write_table(w_tbl, work_pq_path, compression="zstd", compression_level=3)
    write_stylo_bin(out_dir / "stylo_index_en.bin", "surface_pos:mfw1000", w_ids, Z_spos, mfw_dim=1000)

    print(
        f"\nDONE in {time.monotonic() - t0:.1f}s!\n"
        f"  work_stylometry_en.parquet    : {work_pq_path.stat().st_size / 1e6:.1f} MB ({len(w_ids):,d} works)\n"
        f"  chapter_stylometry_en.parquet : {ch_pq_path.stat().st_size / 1e6:.1f} MB ({total_chapters:,d} chapters)\n"
        f"  vocab_en.json                 : {(out_dir / 'vocab_en.json').stat().st_size / 1e3:.1f} KB",
        flush=True,
    )


if __name__ == "__main__":
    main()
