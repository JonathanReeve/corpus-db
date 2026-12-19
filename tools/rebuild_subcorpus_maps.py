#!/usr/bin/env python3
"""Rebuild dedicated per-subcorpus UMAP + PaCMAP interactive maps (`map_<slug>.json.zst`)
from existing `exports/embeddings_works.parquet` (or `embeddings_index.bin`) and `meta.sqlite`.

Avoids touching `tools/embed_corpus.py` or re-running GPU text embeddings; projects any subset
defined in `subcorpora/<slug>.json` in seconds.
"""

from __future__ import annotations

import argparse
import json
import math
import os
import sqlite3
import struct
import subprocess
import time
from pathlib import Path
from typing import Any

import numpy as np

PARTIAL_VOLUME_MARKERS = (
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


def is_partial_volume_title(title: str) -> bool:
    t = title.lower()
    return any(m in t for m in PARTIAL_VOLUME_MARKERS)


def fetch_subcorpus_work_ids(con: sqlite3.Connection, spec: dict[str, Any]) -> set[str]:
    if spec.get("kind") == "curated":
        return set(spec.get("work_ids") or [])

    f = spec.get("filter") or {}
    clauses: list[str] = []
    vals: list[Any] = []

    if f.get("language"):
        clauses.append("LOWER(w.primary_language) = LOWER(?)")
        vals.append(f["language"])
    if f.get("min_words") is not None:
        clauses.append(
            "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND m.word_count >= ?)"
        )
        vals.append(int(f["min_words"]))
    if f.get("pub_year_min") is not None:
        clauses.append("w.original_pub_year >= ?")
        vals.append(int(f["pub_year_min"]))
    if f.get("pub_year_max") is not None:
        clauses.append("w.original_pub_year <= ?")
        vals.append(int(f["pub_year_max"]))
    if f.get("author_gender"):
        clauses.append(
            "EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id "
            "WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND LOWER(a.gender) = LOWER(?))"
        )
        vals.append(f["author_gender"])
    if f.get("author_nationalities"):
        nats = f["author_nationalities"]
        ph = ",".join("?" for _ in nats)
        vals.extend(n.lower() for n in nats)
        clauses.append(
            f"EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id "
            f"WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND LOWER(a.nationality) IN ({ph}))"
        )
    if f.get("require_fiction"):
        clauses.append(
            """(EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
                (ws.scheme = 'form' AND LOWER(ws.value) IN ('novel', 'fiction', 'novella'))
                OR (ws.scheme = 'lcsh'
                    AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%history and criticism%'
                    AND LOWER(ws.value) NOT LIKE '%-- technique%'
                    AND LOWER(ws.value) NOT LIKE '%-- bibliography%'
                    AND LOWER(ws.value) NOT LIKE '%-- dictionaries%'
                    AND LOWER(ws.value) NOT LIKE '%novelists%')
                OR (ws.scheme = 'genre'
                    AND (LOWER(ws.value) LIKE '%novel%' OR LOWER(ws.value) LIKE '%fiction%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%')
                OR (ws.scheme = 'bookshelf'
                    AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%')
            ))
            AND NOT EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
                (ws.scheme = 'ml_form' AND LOWER(ws.value) = 'nonfiction')
                OR (ws.scheme IN ('genre', 'bookshelf')
                    AND (LOWER(ws.value) LIKE '%non-fiction%' OR LOWER(ws.value) LIKE '%nonfiction%'))
            )))"""
        )
    if f.get("subject_patterns"):
        pats = ["LOWER(ws.value) LIKE LOWER(?)" for _ in f["subject_patterns"]]
        vals.extend(f["subject_patterns"])
        clauses.append(
            f"EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id "
            f"AND ws.scheme IN ('lcsh', 'genre', 'bookshelf') AND ({' OR '.join(pats)}))"
        )

    where_sql = f"WHERE {' AND '.join(clauses)}" if clauses else ""
    rows = con.execute(f"SELECT w.work_id, w.title FROM works w {where_sql}", vals).fetchall()
    excl = bool(f.get("exclude_partial_volumes"))
    return {wid for wid, title in rows if not (excl and is_partial_volume_title(title or ""))}


def load_embeddings(snapshot_dir: Path) -> tuple[str, list[str], np.ndarray, np.ndarray]:
    """Load `(model_name, work_ids, vectors_f32, dispersions_f32)` from Parquet or CDBE bin."""
    pq_path = snapshot_dir / "exports" / "embeddings_works.parquet"
    if pq_path.exists():
        try:
            import pyarrow.parquet as pq

            tbl = pq.read_table(pq_path, columns=["work_id", "dispersion", "embedding"])
            meta = tbl.schema.metadata or {}
            model = meta.get(b"embedding_model", b"Qwen/Qwen3-Embedding-0.6B").decode("utf-8")
            wids = tbl["work_id"].to_pylist()
            disps = tbl["dispersion"].to_numpy(zero_copy_only=False).astype(np.float32)
            emb_col = tbl["embedding"]
            # FixedSizeListArray -> contiguous float16/float32 2D array
            flat = emb_col.combine_chunks().values.to_numpy(zero_copy_only=False).astype(np.float32)
            dim = emb_col.type.list_size
            vecs = flat.reshape(len(wids), dim)
            norms = np.linalg.norm(vecs, axis=1, keepdims=True)
            vecs = vecs / np.maximum(norms, 1e-8)
            print(f"Loaded {len(wids):,d} x {dim}d float vectors from {pq_path} ({model})", flush=True)
            return model, wids, vecs, disps
        except Exception as e:
            print(f"Note: could not read Parquet ({e}); falling back to embeddings_index.bin", flush=True)

    bin_path = snapshot_dir / "embeddings_index.bin"
    data = bin_path.read_bytes()
    if data[:4] != b"CDBE":
        raise ValueError(f"Invalid CDBE header in {bin_path}")
    ver, count, dim, mlen = struct.unpack_from("<HIHH", data, 4)
    model = data[14 : 14 + mlen].decode("utf-8")
    off = 14 + mlen
    wids = []
    disps = np.empty(count, dtype=np.float32)
    vecs = np.empty((count, dim), dtype=np.float32)
    for i in range(count):
        n = struct.unpack_from("<H", data, off)[0]
        off += 2
        wids.append(data[off : off + n].decode("utf-8"))
        off += n
        disps[i] = struct.unpack_from("<f", data, off)[0]
        off += 4
        q = np.frombuffer(data, dtype=np.int8, count=dim, offset=off).astype(np.float32)
        off += dim
        vecs[i] = q / max(float(np.linalg.norm(q)), 1e-8)
    print(f"Loaded {count:,d} x {dim}d CDBE v{ver} vectors from {bin_path} ({model})", flush=True)
    return model, wids, vecs, disps


def load_work_metadata(con: sqlite3.Connection, work_ids: list[str]) -> dict[str, dict[str, Any]]:
    meta: dict[str, dict[str, Any]] = {}
    for i in range(0, len(work_ids), 800):
        chunk = work_ids[i : i + 800]
        ph = ",".join("?" for _ in chunk)
        rows = con.execute(
            f"""
            SELECT w.work_id, w.title, w.original_pub_year, COALESCE(w.primary_language, 'en'),
                   (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                    WHERE wa.work_id = w.work_id AND wa.role = 'creator' ORDER BY wa.rowid LIMIT 1) AS author,
                   (SELECT a.gender FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                    WHERE wa.work_id = w.work_id AND wa.role = 'creator' ORDER BY wa.rowid LIMIT 1) AS gender,
                   (SELECT ws.value FROM work_subjects ws
                    WHERE ws.work_id = w.work_id AND ws.scheme = 'lcc' LIMIT 1) AS lcc,
                   (SELECT ws.value FROM work_subjects ws
                    WHERE ws.work_id = w.work_id AND ws.scheme = 'genre' LIMIT 1) AS genre,
                   (SELECT MAX(m.word_count) FROM manifestations m WHERE m.work_id = w.work_id) AS wc
            FROM works w
            WHERE w.work_id IN ({ph})
            """,
            chunk,
        ).fetchall()
        for wid, title, year, lang, author, gender, lcc, genre, wc in rows:
            meta[wid] = {
                "work_id": wid,
                "title": title or wid,
                "author": author or "Unknown",
                "year": year,
                "lang": lang,
                "lcc": lcc,
                "primary_genre": genre,
                "author_gender": gender,
                "word_count": int(wc or 0),
            }
    return meta


def normalize_2d(xy: np.ndarray) -> np.ndarray:
    xy = np.asarray(xy, dtype=np.float32)
    xy = np.nan_to_num(xy, nan=0.0, posinf=0.0, neginf=0.0)
    mn = xy.min(axis=0)
    mx = xy.max(axis=0)
    span = np.maximum(mx - mn, 1e-6)
    return 2.0 * (xy - mn) / span - 1.0


def compute_projections(vectors: np.ndarray, seed: int = 42) -> tuple[np.ndarray, np.ndarray]:
    n = len(vectors)
    if n < 5:
        z = np.zeros((n, 2), dtype=np.float32)
        return z, z

    # Try genuine UMAP + PaCMAP first (matching map.html)
    try:
        import umap
        import pacmap

        n_neighbors = min(20, max(5, int(math.sqrt(n) * 0.8)))
        reducer = umap.UMAP(
            n_neighbors=min(n_neighbors, n - 1),
            min_dist=0.15 if n < 100 else 0.12,
            metric="cosine",
            random_state=seed,
        )
        umap_xy = normalize_2d(reducer.fit_transform(vectors))

        pm_neighbors = min(15, max(4, n // 5 if n < 100 else n // 10))
        pm = pacmap.PaCMAP(
            n_components=2,
            n_neighbors=min(pm_neighbors, max(2, n - 2)),
            MN_ratio=0.5,
            FP_ratio=2.0,
            random_state=seed,
        )
        pacmap_xy = normalize_2d(pm.fit_transform(vectors))
        return umap_xy, pacmap_xy
    except ImportError:
        from sklearn.manifold import MDS, TSNE

        perp = min(30, max(5, n // 4))
        umap_xy = normalize_2d(
            TSNE(
                n_components=2,
                perplexity=min(perp, max(2, n - 2)),
                metric="cosine",
                init="pca",
                learning_rate="auto",
                random_state=seed,
            ).fit_transform(vectors)
        )
        if n <= 1500:
            # Cosine distance matrix for global structure MDS
            cos_dist = np.clip(1.0 - (vectors @ vectors.T), 0.0, 2.0)
            np.fill_diagonal(cos_dist, 0.0)
            pacmap_xy = normalize_2d(
                MDS(n_components=2, dissimilarity="precomputed", random_state=seed, normalized_stress="auto").fit_transform(
                    cos_dist
                )
            )
        else:
            from sklearn.decomposition import PCA

            pacmap_xy = normalize_2d(PCA(n_components=2, random_state=seed).fit_transform(vectors))
        return umap_xy, pacmap_xy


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
    tmp = path.with_suffix(".zst.tmp")
    subprocess.run(["zstd", "-9", "-f", "-q", "-o", str(tmp)], input=payload, check=True)
    os.replace(tmp, path)
    print(f"Wrote {path} ({path.stat().st_size / 1e3:.1f} KB, {len(pts):,d} points)", flush=True)


def main() -> None:
    ap = argparse.ArgumentParser(description="Build dedicated UMAP+PaCMAP maps for featured subcorpora")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--meta-db", type=Path, required=True)
    ap.add_argument("--out-dir", type=Path, required=True)
    ap.add_argument("--subcorpora-dir", type=Path, default=Path("subcorpora"))
    ap.add_argument(
        "--slugs",
        nargs="+",
        default=["shakespeare", "gothic-and-scifi", "detective-mystery", "women-novelists"],
    )
    args = ap.parse_args()

    model, wids, vectors, dispersions = load_embeddings(args.snapshot_dir)
    id_to_idx = {wid: i for i, wid in enumerate(wids)}

    con = sqlite3.connect(f"file:{args.meta_db}?mode=ro", uri=True)
    for slug in args.slugs:
        spec_path = args.subcorpora_dir / f"{slug}.json"
        if not spec_path.exists():
            print(f"SKIP missing {spec_path}", flush=True)
            continue
        spec = json.loads(spec_path.read_text(encoding="utf-8"))
        target_ids = fetch_subcorpus_work_ids(con, spec)
        idxs = sorted(id_to_idx[wid] for wid in target_ids if wid in id_to_idx)
        print(
            f"Projecting '{slug}': {len(idxs):,d} embedded works (out of {len(target_ids):,d} in subcorpus)...",
            flush=True,
        )
        if len(idxs) < 5:
            continue
        t0 = time.monotonic()
        sub_wids = [wids[i] for i in idxs]
        meta_map = load_work_metadata(con, sub_wids)
        works = [meta_map[wid] for wid in sub_wids if wid in meta_map]
        kept_idxs = [id_to_idx[w["work_id"]] for w in works]
        sub_vecs = vectors[kept_idxs]
        sub_disps = dispersions[kept_idxs]
        u_xy, p_xy = compute_projections(sub_vecs)
        write_map_zst(
            path=args.out_dir / f"map_{slug}.json.zst",
            slug=slug,
            model_name=model,
            works=works,
            dispersions=sub_disps,
            umap_xy=u_xy,
            pacmap_xy=p_xy,
        )
        print(f"  Done '{slug}' in {time.monotonic() - t0:.1f}s", flush=True)
    con.close()


if __name__ == "__main__":
    main()
