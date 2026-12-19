#!/usr/bin/env python3
"""Corpus-DB v2 GPU Text Embedding & 2D Literary Map Worker.

Reads `meta.sqlite` (or `index.sqlite`) + content-addressed zstd `blobs/` (bodymatter segments
only), computes long-context multilingual document embeddings using Qwen/Qwen3-Embedding-0.6B
(or 4B) via PyTorch/Transformers on CUDA, and writes versioned snapshot artifacts:

  - `<snapshot>/exports/embeddings_works.parquet`  (full float16 vectors + metadata + coords)
  - `<snapshot>/embeddings_index.bin`              (CDBE v1 quantized MRL int8 k-NN index)
  - `<snapshot>/maps/map_<slug>.json.zst`          (per-subcorpus UMAP + PaCMAP 2D maps)

Example (on Vultr Cloud GPU):
  python3 tools/embed_corpus.py \
    --snapshot-dir /mnt/corpus-data/2026-12-12-pg-v3 \
    --subcorpora-dir subcorpora \
    --model Qwen/Qwen3-Embedding-0.6B \
    --stages harvard-classics british-novels english-novels all-works \
    --max-chunks 16 --chunk-tokens 2048 --batch-size 16
"""

from __future__ import annotations

import argparse
import concurrent.futures
import io
import json
import math
import os
import sqlite3
import struct
import sys
import time
from pathlib import Path
from typing import Any

import numpy as np
import zstandard as zstd

INSTRUCTION = (
    "Instruct: Represent this literary work for thematic, generic, and narrative clustering\n"
    "Query: "
)


def is_partial_volume_title(title: str) -> bool:
    t = title.lower()
    markers = (
        "vol. ",
        "vol ",
        "volume ",
        "part 1",
        "part 2",
        "part 3",
        "part i",
        "tome ",
        "(of ",
        "book 1",
        "book 2",
    )
    return any(m in t for m in markers)


def zstd_read_bytes(p: Path, dctx: zstd.ZstdDecompressor) -> bytes:
    with p.open("rb") as fh:
        with dctx.stream_reader(fh) as reader:
            return reader.read()


def load_bodymatter_text(
    blob_root: Path,
    seg_sha: str | None,
    txt_sha: str | None,
    dctx: zstd.ZstdDecompressor,
) -> str:
    if seg_sha:
        p = blob_root / seg_sha[:2] / f"{seg_sha}.zst"
        if p.exists():
            try:
                raw = zstd_read_bytes(p, dctx)
                if raw:
                    segs = json.loads(raw)
                    body = [
                        s.get("text", "")
                        for s in segs
                        if s.get("division") == "bodymatter" and s.get("text")
                    ]
                    joined = "\n\n".join(body).strip()
                    if len(joined) >= 200:
                        return joined
            except Exception:
                pass
    if txt_sha:
        p = blob_root / txt_sha[:2] / f"{txt_sha}.zst"
        if p.exists():
            try:
                return zstd_read_bytes(p, dctx).decode("utf-8", errors="replace").strip()
            except Exception:
                pass
    return ""


def chunk_text_stratified(
    text: str,
    chunk_chars: int = 8000,
    overlap_chars: int = 400,
    max_chunks: int = 16,
) -> list[str]:
    """Split bodymatter text into clean chunks, taking evenly spaced windows if > max_chunks."""
    n = len(text)
    if n <= chunk_chars:
        return [text]

    step = max(1, chunk_chars - overlap_chars)
    starts = list(range(0, max(1, n - chunk_chars + 1), step))
    if not starts or starts[-1] + chunk_chars < n:
        starts.append(max(0, n - chunk_chars))

    if max_chunks > 0 and len(starts) > max_chunks:
        idxs = np.linspace(0, len(starts) - 1, max_chunks, dtype=int)
        starts = [starts[i] for i in idxs]

    chunks = []
    for s in starts:
        e = min(n, s + chunk_chars)
        seg = text[s:e].strip()
        if seg:
            chunks.append(seg)
    return chunks


def fetch_subcorpus_work_ids(con: sqlite3.Connection, spec: dict[str, Any]) -> set[str]:
    if spec["kind"] == "curated":
        ids = spec.get("work_ids", [])
        if not ids:
            return set()
        ph = ",".join("?" for _ in ids)
        lang = spec.get("preferred_language")
        if lang:
            q = (
                f"SELECT w.work_id FROM works w WHERE w.work_id IN ({ph}) "
                "AND EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?))"
            )
            rows = con.execute(q, (*ids, lang)).fetchall()
        else:
            rows = con.execute(f"SELECT w.work_id FROM works w WHERE w.work_id IN ({ph})", ids).fetchall()
        return {r[0] for r in rows}

    f = spec.get("filter") or {}
    clauses: list[str] = []
    vals: list[Any] = []
    if f.get("lang") and f.get("min_words"):
        clauses.append(
            "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?) AND m.word_count >= ?)"
        )
        vals.extend([f["lang"], int(f["min_words"])])
    elif f.get("lang"):
        clauses.append(
            "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?))"
        )
        vals.append(f["lang"])
    elif f.get("min_words"):
        clauses.append(
            "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND m.word_count >= ?)"
        )
        vals.append(int(f["min_words"]))

    if f.get("lcc_prefixes") or f.get("author_nationalities"):
        ors = []
        for pref in f.get("lcc_prefixes", []):
            ors.append(
                "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'lcc' AND ws.value LIKE ?)"
            )
            vals.append(f"{pref}%")
        if f.get("author_nationalities"):
            nors = []
            for nat in f["author_nationalities"]:
                nors.append("LOWER(a.nationality) LIKE LOWER(?)")
                vals.append(f"%{nat}%")
            ors.append(
                f"EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND ({' OR '.join(nors)}))"
            )
        clauses.append(f"({' OR '.join(ors)})")

    if f.get("author_gender"):
        clauses.append(
            "EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND LOWER(a.gender) = LOWER(?))"
        )
        vals.append(f["author_gender"])

    if f.get("require_fiction"):
        clauses.append(
            """(EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
                (ws.scheme = 'form' AND LOWER(ws.value) IN ('novel', 'fiction', 'novella'))
                OR (ws.scheme = 'lcsh'
                    AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%non fiction%'
                    AND LOWER(ws.value) NOT LIKE '%history and criticism%'
                    AND LOWER(ws.value) NOT LIKE '%-- technique%'
                    AND LOWER(ws.value) NOT LIKE '%fiction -- authorship%'
                    AND LOWER(ws.value) NOT LIKE '%-- bibliography%'
                    AND LOWER(ws.value) NOT LIKE '%-- bibliographies%'
                    AND LOWER(ws.value) NOT LIKE '%-- dictionaries%'
                    AND LOWER(ws.value) NOT LIKE '%-- indexes%'
                    AND LOWER(ws.value) NOT LIKE '%-- study and teaching%'
                    AND LOWER(ws.value) NOT LIKE '%-- periodicals%'
                    AND LOWER(ws.value) NOT LIKE '%novelists%'
                    AND LOWER(ws.value) NOT LIKE '%novelty%')
                OR (ws.scheme = 'genre'
                    AND (LOWER(ws.value) LIKE '%novel%' OR LOWER(ws.value) LIKE '%fiction%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%non fiction%')
                OR (ws.scheme = 'bookshelf'
                    AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%non fiction%')
            ))
            AND NOT EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
                (ws.scheme IN ('genre', 'bookshelf')
                    AND (LOWER(ws.value) LIKE '%non-fiction%'
                         OR LOWER(ws.value) LIKE '%nonfiction%'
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
            )))"""
        )

    if f.get("subject_patterns"):
        pats = ["LOWER(ws.value) LIKE LOWER(?)" for _ in f["subject_patterns"]]
        vals.extend(f["subject_patterns"])
        clauses.append(
            f"EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme IN ('lcsh', 'genre', 'bookshelf') AND ({' OR '.join(pats)}))"
        )

    where = f"WHERE {' AND '.join(clauses)}" if clauses else ""
    rows = con.execute(f"SELECT w.work_id, w.title FROM works w {where}", vals).fetchall()
    excl = bool(f.get("exclude_partial_volumes"))
    return {r[0] for r in rows if not (excl and is_partial_volume_title(r[1]))}


def load_candidate_works(
    con: sqlite3.Connection,
    allowed_ids: set[str] | None,
    min_words: int = 1000,
    prefer_en_ids: set[str] | None = None,
) -> list[dict[str, Any]]:
    """Load canonical works + metadata + best manifestation blob hashes."""
    rows = con.execute(
        """
        SELECT w.work_id, w.title, w.original_pub_year, w.primary_language, w.wikidata_qid,
               m.manifestation_id, m.language, m.word_count,
               m.segments_blob_sha256, m.plain_text_blob_sha256,
               COALESCE((SELECT GROUP_CONCAT(a.name, '; ')
                         FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                         WHERE wa.work_id = w.work_id AND wa.role = 'creator'), '') AS author,
               (SELECT a.gender FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND a.gender IS NOT NULL LIMIT 1) AS author_gender,
               (SELECT ws.value FROM work_subjects ws
                WHERE ws.work_id = w.work_id AND ws.scheme = 'genre' LIMIT 1) AS primary_genre,
               (SELECT SUBSTR(ws.value, 1, 2) FROM work_subjects ws
                WHERE ws.work_id = w.work_id AND ws.scheme = 'lcc' LIMIT 1) AS lcc
        FROM works w
        JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
        WHERE m.word_count >= ?
        ORDER BY w.total_downloads DESC, w.work_id ASC
        """,
        (min_words,),
    ).fetchall()

    # For curated English subsets (e.g. Harvard Classics), ensure translated works resolve to their best English manifestation.
    en_override: dict[str, tuple[str, str, int, str | None, str | None]] = {}
    if prefer_en_ids:
        ph = ",".join("?" for _ in prefer_en_ids)
        for r in con.execute(
            f"""
            SELECT work_id, manifestation_id, language, word_count,
                   segments_blob_sha256, plain_text_blob_sha256
            FROM manifestations
            WHERE work_id IN ({ph}) AND LOWER(language) = 'en'
            ORDER BY quality_rank DESC, word_count DESC, downloads DESC
            """,
            tuple(prefer_en_ids),
        ).fetchall():
            if r[0] not in en_override:
                en_override[r[0]] = (r[1], r[2], r[3], r[4], r[5])

    out = []
    for r in rows:
        wid = r[0]
        if allowed_ids is not None and wid not in allowed_ids:
            continue
        title = r[1]
        if allowed_ids is None and is_partial_volume_title(title):
            continue
        mid, lang, wc, seg_sha, txt_sha = r[5], r[6], r[7], r[8], r[9]
        if prefer_en_ids and wid in en_override and (lang or "").lower() != "en":
            mid, lang, wc, seg_sha, txt_sha = en_override[wid]
        out.append(
            {
                "work_id": wid,
                "title": title,
                "year": r[2],
                "lang": lang or r[3] or "unknown",
                "wikidata_qid": r[4],
                "manifestation_id": mid,
                "word_count": wc,
                "seg_sha": seg_sha,
                "txt_sha": txt_sha,
                "author": r[10],
                "author_gender": r[11] or "unknown",
                "primary_genre": r[12] or "",
                "lcc": r[13] or "",
            }
        )
    return out


def normalize_2d(xy: np.ndarray) -> np.ndarray:
    """Robustly normalize 2D coordinates to [-1, 1] using 1st–99th percentile scaling."""
    arr = np.asarray(xy, dtype=np.float32)
    if len(arr) == 0:
        return arr
    lo = np.percentile(arr, 1, axis=0)
    hi = np.percentile(arr, 99, axis=0)
    span = np.maximum(hi - lo, 1e-6)
    mid = (hi + lo) * 0.5
    normed = (arr - mid) / (span * 0.5)
    return np.clip(normed, -1.25, 1.25)


def compute_projections(vectors: np.ndarray, seed: int = 42) -> tuple[np.ndarray, np.ndarray]:
    """Compute both UMAP and PaCMAP 2D projections for a subset matrix."""
    import pacmap
    import umap

    n = len(vectors)
    if n < 5:
        z = np.zeros((n, 2), dtype=np.float32)
        return z, z

    n_neighbors = min(20, max(5, int(math.sqrt(n) * 0.6)))
    reducer = umap.UMAP(
        n_neighbors=n_neighbors,
        min_dist=0.12,
        metric="cosine",
        random_state=seed,
        n_jobs=-1,
    )
    umap_xy = normalize_2d(reducer.fit_transform(vectors))

    pm_neighbors = min(15, max(5, n // 10))
    pm = pacmap.PaCMAP(
        n_components=2,
        n_neighbors=pm_neighbors,
        MN_ratio=0.5,
        FP_ratio=2.0,
        random_state=seed,
    )
    pacmap_xy = normalize_2d(pm.fit_transform(vectors))
    return umap_xy, pacmap_xy


def write_embeddings_bin(
    path: Path,
    model_name: str,
    work_ids: list[str],
    vectors: np.ndarray,
    dispersions: np.ndarray,
    mrl_dim: int = 256,
) -> None:
    """Write CDBE v1 compact int8 quantized MRL binary index loaded by Rust `EmbeddingIndex`."""
    dim = min(mrl_dim, vectors.shape[1])
    sub = vectors[:, :dim].astype(np.float32)
    norms = np.linalg.norm(sub, axis=1, keepdims=True)
    sub = sub / np.maximum(norms, 1e-8)
    q_vecs = np.clip(np.rint(sub * 127.0), -127, 127).astype(np.int8)

    model_b = model_name.encode("utf-8")
    tmp = path.with_suffix(".bin.tmp")
    with open(tmp, "wb") as f:
        f.write(b"CDBE")
        f.write(struct.pack("<HIHH", 1, len(work_ids), dim, len(model_b)))
        f.write(model_b)
        for i, wid in enumerate(work_ids):
            wb = wid.encode("utf-8")
            f.write(struct.pack("<H", len(wb)))
            f.write(wb)
            f.write(struct.pack("<f", float(dispersions[i])))
            f.write(q_vecs[i].tobytes())
    os.replace(tmp, path)
    print(f"Wrote {path} ({path.stat().st_size / 1e6:.1f} MB, {len(work_ids):,d} x {dim}d int8)")


def write_map_zst(
    path: Path,
    slug: str,
    model_name: str,
    works: list[dict[str, Any]],
    dispersions: np.ndarray,
    umap_xy: np.ndarray,
    pacmap_xy: np.ndarray,
) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    pts = []
    for i, w in enumerate(works):
        pts.append(
            {
                "work_id": w["work_id"],
                "title": w["title"],
                "author": w["author"],
                "year": w["year"],
                "lang": w["lang"],
                "lcc": w["lcc"],
                "primary_genre": w["primary_genre"],
                "author_gender": w["author_gender"],
                "word_count": w["word_count"],
                "dispersion": round(float(dispersions[i]), 4),
                "umap_x": round(float(umap_xy[i, 0]), 4),
                "umap_y": round(float(umap_xy[i, 1]), 4),
                "pacmap_x": round(float(pacmap_xy[i, 0]), 4),
                "pacmap_y": round(float(pacmap_xy[i, 1]), 4),
            }
        )
    payload = json.dumps(
        {"meta": {"slug": slug, "model": model_name, "count": len(pts)}, "points": pts},
        separators=(",", ":"),
    ).encode("utf-8")
    cctx = zstd.ZstdCompressor(level=9)
    tmp = path.with_suffix(".zst.tmp")
    tmp.write_bytes(cctx.compress(payload))
    os.replace(tmp, path)
    print(f"Wrote {path} ({path.stat().st_size / 1e3:.1f} KB, {len(pts):,d} points)")


def write_parquet(
    path: Path,
    model_name: str,
    works: list[dict[str, Any]],
    vectors: np.ndarray,
    chunk_counts: np.ndarray,
    dispersions: np.ndarray,
    umap_xy: np.ndarray | None,
    pacmap_xy: np.ndarray | None,
) -> None:
    import pyarrow as pa
    import pyarrow.parquet as pq

    path.parent.mkdir(parents=True, exist_ok=True)
    dim = vectors.shape[1]
    vec_f16 = vectors.astype(np.float16)
    flat = pa.array(vec_f16.reshape(-1), type=pa.float16())
    emb_col = pa.FixedSizeListArray.from_arrays(flat, dim)

    cols = {
        "work_id": [w["work_id"] for w in works],
        "manifestation_id": [w["manifestation_id"] for w in works],
        "model_id": [model_name] * len(works),
        "dim": pa.array([dim] * len(works), type=pa.uint16()),
        "chunk_count": pa.array(chunk_counts, type=pa.uint16()),
        "dispersion": pa.array(dispersions.astype(np.float32), type=pa.float32()),
        "embedding": emb_col,
    }
    if umap_xy is not None and pacmap_xy is not None:
        cols["umap_x"] = pa.array(umap_xy[:, 0].astype(np.float32), type=pa.float32())
        cols["umap_y"] = pa.array(umap_xy[:, 1].astype(np.float32), type=pa.float32())
        cols["pacmap_x"] = pa.array(pacmap_xy[:, 0].astype(np.float32), type=pa.float32())
        cols["pacmap_y"] = pa.array(pacmap_xy[:, 1].astype(np.float32), type=pa.float32())

    table = pa.table(cols)
    tmp = path.with_suffix(".parquet.tmp")
    pq.write_table(table, tmp, compression="zstd")
    os.replace(tmp, path)
    print(f"Wrote {path} ({path.stat().st_size / 1e6:.1f} MB)")


def embed_all_works(
    works: list[dict[str, Any]],
    blob_root: Path,
    model_name: str,
    max_chunks: int,
    chunk_tokens: int,
    batch_size: int,
    checkpoint_path: Path,
    use_instruction: bool,
) -> tuple[list[dict[str, Any]], np.ndarray, np.ndarray, np.ndarray]:
    import torch
    from transformers import AutoModel, AutoTokenizer

    device = "cuda" if torch.cuda.is_available() else "cpu"
    dtype = (
        torch.bfloat16
        if device == "cuda" and torch.cuda.is_bf16_supported()
        else (torch.float16 if device == "cuda" else torch.float32)
    )
    print(f"Loading {model_name} on {device} ({dtype})...", flush=True)
    tokenizer = AutoTokenizer.from_pretrained(model_name, padding_side="left")
    model = AutoModel.from_pretrained(model_name, dtype=dtype).to(device)
    model.eval()

    # Load checkpoint if resuming
    done_map: dict[str, tuple[np.ndarray, int, float]] = {}
    if checkpoint_path.exists():
        ck = np.load(checkpoint_path, allow_pickle=False)
        ck_ids = ck["work_ids"].tolist()
        ck_vecs = ck["vectors"]
        ck_cc = ck["chunk_counts"]
        ck_disp = ck["dispersions"]
        for i, wid in enumerate(ck_ids):
            done_map[wid] = (ck_vecs[i], int(ck_cc[i]), float(ck_disp[i]))
        print(f"Resumed {len(done_map):,d} works from {checkpoint_path}", flush=True)

    dctx = zstd.ZstdDecompressor()
    chunk_chars = chunk_tokens * 4
    prefix = INSTRUCTION if use_instruction else ""

    def last_token_pool(last_hidden_states: torch.Tensor, attention_mask: torch.Tensor) -> torch.Tensor:
        left_padding = attention_mask[:, -1].sum() == attention_mask.shape[0]
        if left_padding:
            return last_hidden_states[:, -1]
        sequence_lengths = attention_mask.sum(dim=1) - 1
        batch_size_ = last_hidden_states.shape[0]
        return last_hidden_states[torch.arange(batch_size_, device=last_hidden_states.device), sequence_lengths]

    def encode_chunks(chunks: list[str]) -> np.ndarray:
        out_vecs = []
        # Sort chunks by length for minimal padding waste, then unsort
        order = sorted(range(len(chunks)), key=lambda i: len(chunks[i]))
        ordered = [prefix + chunks[i] for i in order]
        with torch.inference_mode():
            for i in range(0, len(ordered), batch_size):
                batch = ordered[i : i + batch_size]
                toks = tokenizer(
                    batch,
                    padding=True,
                    truncation=True,
                    max_length=chunk_tokens,
                    return_tensors="pt",
                ).to(device)
                outputs = model(**toks)
                pooled = last_token_pool(outputs.last_hidden_state, toks["attention_mask"])
                pooled = torch.nn.functional.normalize(pooled.float(), p=2, dim=1)
                out_vecs.append(pooled.cpu().numpy())
        stacked = np.concatenate(out_vecs, axis=0)
        unsorted = np.empty_like(stacked)
        for pos, orig_idx in enumerate(order):
            unsorted[orig_idx] = stacked[pos]
        return unsorted

    t0 = time.time()
    pending = [w for w in works if w["work_id"] not in done_map]
    print(f"Embedding {len(pending):,d} pending works ({len(done_map):,d} cached)...", flush=True)

    # Batch chunks across multiple works for high GPU utilization!
    work_buffer: list[tuple[dict[str, Any], list[str], list[int]]] = []
    chunk_buffer: list[str] = []
    processed_since_ck = 0

    def flush_buffer() -> None:
        nonlocal processed_since_ck
        if not work_buffer:
            return
        all_vecs = encode_chunks(chunk_buffer)
        cursor = 0
        for w, chs, lens in work_buffer:
            k = len(chs)
            cvecs = all_vecs[cursor : cursor + k]
            cursor += k
            weights = np.asarray(lens, dtype=np.float32)
            weights = weights / np.maximum(weights.sum(), 1.0)
            mean_vec = (cvecs * weights[:, None]).sum(axis=0)
            norm = np.linalg.norm(mean_vec)
            work_vec = mean_vec / max(float(norm), 1e-8)
            cos_sims = cvecs @ work_vec
            dispersion = float(np.mean(1.0 - cos_sims))
            done_map[w["work_id"]] = (work_vec.astype(np.float16), k, dispersion)
            processed_since_ck += 1
        work_buffer.clear()
        chunk_buffer.clear()

    def save_checkpoint() -> None:
        if not done_map:
            return
        ids = list(done_map.keys())
        vecs = np.stack([done_map[i][0] for i in ids], axis=0)
        ccs = np.asarray([done_map[i][1] for i in ids], dtype=np.uint16)
        disps = np.asarray([done_map[i][2] for i in ids], dtype=np.float32)
        tmp = checkpoint_path.with_suffix(".tmp.npz")
        np.savez(tmp, work_ids=np.asarray(ids), vectors=vecs, chunk_counts=ccs, dispersions=disps)
        os.replace(tmp, checkpoint_path)

    # Prefetch & decompress blobs across 8 CPU threads so the GPU stays at 100% utilization.
    def prep_work(w: dict[str, Any]) -> tuple[dict[str, Any], list[str], list[int]] | None:
        local_dctx = zstd.ZstdDecompressor()
        text = load_bodymatter_text(blob_root, w["seg_sha"], w["txt_sha"], local_dctx)
        if len(text) < 200:
            return None
        chs = chunk_text_stratified(text, chunk_chars=chunk_chars, max_chunks=max_chunks)
        if not chs:
            return None
        return (w, chs, [len(c) for c in chs])

    idx = 0
    window = 256
    with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
        for start in range(0, len(pending), window):
            batch_works = pending[start : start + window]
            prepped = list(pool.map(prep_work, batch_works))
            for item in prepped:
                idx += 1
                if item is None:
                    continue
                w, chs, lens = item
                work_buffer.append((w, chs, lens))
                chunk_buffer.extend(chs)

                if len(chunk_buffer) >= batch_size * 8:
                    flush_buffer()
                    if processed_since_ck >= 1000:
                        save_checkpoint()
                        processed_since_ck = 0
                        elapsed = time.time() - t0
                        rate = idx / max(elapsed, 1e-3)
                        eta_min = (len(pending) - idx) / max(rate, 1e-3) / 60.0
                        print(
                            f"[{idx:,d}/{len(pending):,d}] {rate:.1f} works/s | elapsed {elapsed/60:.1f}m | ETA {eta_min:.1f}m",
                            flush=True,
                        )

    flush_buffer()
    save_checkpoint()

    kept_works = []
    vecs_list = []
    cc_list = []
    disp_list = []
    for w in works:
        entry = done_map.get(w["work_id"])
        if entry is None:
            continue
        kept_works.append(w)
        vecs_list.append(entry[0].astype(np.float32))
        cc_list.append(entry[1])
        disp_list.append(entry[2])

    return (
        kept_works,
        np.stack(vecs_list, axis=0),
        np.asarray(cc_list, dtype=np.uint16),
        np.asarray(disp_list, dtype=np.float32),
    )


def main() -> None:
    ap = argparse.ArgumentParser(description="Corpus-DB v2 GPU Embeddings & Literary Maps Worker")
    ap.add_argument("--snapshot-dir", required=True, type=Path)
    ap.add_argument("--subcorpora-dir", default=Path("subcorpora"), type=Path)
    ap.add_argument("--model", default="Qwen/Qwen3-Embedding-0.6B")
    ap.add_argument(
        "--stages",
        nargs="+",
        default=["harvard-classics", "british-novels", "english-novels", "all-works"],
        help="Stages to compute maps for (subset slugs or 'all-works')",
    )
    ap.add_argument("--max-chunks", type=int, default=16, help="Max stratified chunks per book (0 = exhaustive)")
    ap.add_argument("--chunk-tokens", type=int, default=2048)
    ap.add_argument("--batch-size", type=int, default=16)
    ap.add_argument("--mrl-dim", type=int, default=256)
    ap.add_argument("--no-instruction", action="store_true")
    ap.add_argument("--checkpoint", type=Path, default=None)
    args = ap.parse_args()

    snap_dir: Path = args.snapshot_dir
    meta_path = snap_dir / "meta.sqlite"
    db_path = meta_path if meta_path.exists() else (snap_dir / "index.sqlite")
    con = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)

    # Load featured subcorpus work ID sets
    stage_ids: dict[str, set[str]] = {}
    prefer_en: set[str] = set()
    for slug in args.stages:
        if slug == "all-works":
            continue
        spec_path = args.subcorpora_dir / f"{slug}.json"
        if not spec_path.exists():
            print(f"WARNING: missing manifest {spec_path}, skipping stage {slug}", file=sys.stderr)
            continue
        spec = json.loads(spec_path.read_text())
        ids = fetch_subcorpus_work_ids(con, spec)
        stage_ids[slug] = ids
        if spec.get("preferred_language") == "en":
            prefer_en |= ids
        print(f"Stage '{slug}': {len(ids):,d} matching works", flush=True)

    if "all-works" in args.stages:
        allowed: set[str] | None = None
    else:
        allowed = set().union(*stage_ids.values())

    works = load_candidate_works(con, allowed, min_words=1000, prefer_en_ids=prefer_en)
    print(f"Total unique canonical works to embed: {len(works):,d}", flush=True)

    ck_path = args.checkpoint or (snap_dir / "embeddings_checkpoint.npz")
    kept_works, vectors, chunk_counts, dispersions = embed_all_works(
        works=works,
        blob_root=snap_dir / "blobs",
        model_name=args.model,
        max_chunks=args.max_chunks,
        chunk_tokens=args.chunk_tokens,
        batch_size=args.batch_size,
        checkpoint_path=ck_path,
        use_instruction=not args.no_instruction,
    )

    # 1. Write compact CDBE v1 binary k-NN index for corpus-server
    write_embeddings_bin(
        path=snap_dir / "embeddings_index.bin",
        model_name=args.model,
        work_ids=[w["work_id"] for w in kept_works],
        vectors=vectors,
        dispersions=dispersions,
        mrl_dim=args.mrl_dim,
    )

    # 2. Compute dedicated per-stage UMAP + PaCMAP projections
    id_to_idx = {w["work_id"]: i for i, w in enumerate(kept_works)}
    global_umap = None
    global_pacmap = None

    for slug in args.stages:
        if slug == "all-works":
            idxs = list(range(len(kept_works)))
        else:
            ids = stage_ids.get(slug, set())
            idxs = [id_to_idx[wid] for wid in ids if wid in id_to_idx]
        if len(idxs) < 5:
            continue
        print(f"Computing UMAP + PaCMAP for '{slug}' ({len(idxs):,d} works)...", flush=True)
        t0 = time.time()
        sub_vecs = vectors[idxs]
        u_xy, p_xy = compute_projections(sub_vecs)
        if slug == "all-works":
            global_umap, global_pacmap = u_xy, p_xy
        write_map_zst(
            path=snap_dir / "maps" / f"map_{slug}.json.zst",
            slug=slug,
            model_name=args.model,
            works=[kept_works[i] for i in idxs],
            dispersions=dispersions[idxs],
            umap_xy=u_xy,
            pacmap_xy=p_xy,
        )
        print(f"Finished '{slug}' projections in {time.time() - t0:.1f}s", flush=True)

    # 3. Write full float16 Parquet export
    write_parquet(
        path=snap_dir / "exports" / "embeddings_works.parquet",
        model_name=args.model,
        works=kept_works,
        vectors=vectors,
        chunk_counts=chunk_counts,
        dispersions=dispersions,
        umap_xy=global_umap,
        pacmap_xy=global_pacmap,
    )
    print("ALL STAGES COMPLETE!", flush=True)


if __name__ == "__main__":
    main()
