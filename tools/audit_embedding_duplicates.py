#!/usr/bin/env python3
"""Audit near-duplicate Works across Corpus-DB using full-precision 1024d Qwen3 embeddings
cross-checked against 64-hash MinHash Jaccard, author/title similarity, and language.

Finds every pair of distinct `work_id`s with cosine similarity >= `--threshold` (default 0.96),
classifies why they are similar (exact duplicate, revised/abridged edition, multi-volume sibling,
cross-language translation, same-title different translation, or distinct semantic twin),
and writes a structured NDJSON audit report for safe WEMI Work merging.
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import time
import unicodedata
from collections import Counter
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow.parquet as pq

VOL_RE = re.compile(r"\b(?:vol(?:ume)?\.?\s*[ivx\d]+|part\s*[ivx\d]+|book\s*[ivx\d]+|tome\s*[ivx\d]+)\b", re.I)


def norm_text(s: str) -> str:
    s = unicodedata.normalize("NFKD", s or "")
    s = "".join(ch for ch in s if not unicodedata.combining(ch)).lower()
    s = re.sub(r"[^a-z0-9\s]+", " ", s)
    return re.sub(r"\s+", " ", s).strip()


def minhash_jaccard(h1: str | None, h2: str | None) -> float | None:
    if not h1 or not h2 or len(h1) != len(h2) or len(h1) < 16:
        return None
    # 64 x 32-bit hashes = 512 hex chars (8 hex chars per hash)
    step = 8
    n = len(h1) // step
    if n == 0:
        return None
    matches = sum(1 for i in range(0, n * step, step) if h1[i : i + step] == h2[i : i + step])
    return matches / n


def token_jaccard(a: str, b: str) -> float:
    sa = set(norm_text(a).split())
    sb = set(norm_text(b).split())
    if not sa or not sb:
        return 0.0
    return len(sa & sb) / len(sa | sb)


def surname(name: str) -> str:
    if not name:
        return ""
    if "," in name:
        return norm_text(name.split(",", 1)[0])
    toks = norm_text(name).split()
    return toks[-1] if toks else ""


def load_work_meta(con: sqlite3.Connection, work_ids: list[str]) -> dict[str, dict[str, Any]]:
    out: dict[str, dict[str, Any]] = {}
    for i in range(0, len(work_ids), 800):
        chunk = work_ids[i : i + 800]
        ph = ",".join("?" for _ in chunk)
        rows = con.execute(
            f"""
            SELECT w.work_id, w.title, w.original_pub_year, COALESCE(w.primary_language, ''),
                   w.wikidata_qid,
                   (SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                    WHERE wa.work_id = w.work_id AND wa.role = 'creator' ORDER BY wa.rowid LIMIT 1) AS author,
                   m.source_id, m.word_count, m.minhash_hex
            FROM works w
            LEFT JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
            WHERE w.work_id IN ({ph})
            """,
            chunk,
        ).fetchall()
        for wid, title, yr, lang, qid, author, src, wc, mh in rows:
            out[wid] = {
                "work_id": wid,
                "title": title or "",
                "year": yr,
                "lang": (lang or "").lower(),
                "qid": qid,
                "author": author or "",
                "source_id": src or "",
                "word_count": int(wc or 0),
                "minhash_hex": mh,
            }
    return out


def classify_pair(a: dict[str, Any], b: dict[str, Any], cos_sim: float, mh_j: float | None) -> str:
    ta, tb = a["title"], b["title"]
    sa, sb = surname(a["author"]), surname(b["author"])
    same_auth = bool(sa and sb and sa == sb)
    t_j = token_jaccard(ta, tb)

    # Check multi-volume siblings (e.g., "History Vol. 1" vs "History Vol. 2")
    va, vb = VOL_RE.findall(ta), VOL_RE.findall(tb)
    if (va or vb) and va != vb:
        base_a = norm_text(VOL_RE.sub("", ta))
        base_b = norm_text(VOL_RE.sub("", tb))
        if base_a and base_b and (base_a == base_b or token_jaccard(base_a, base_b) >= 0.75):
            return "MULTI_VOLUME_SIBLING"

    if mh_j is not None and mh_j >= 0.60:
        return "EXACT_TEXT_DUP"
    if mh_j is not None and mh_j >= 0.25:
        return "HIGH_TEXT_OVERLAP"
    if a["lang"] and b["lang"] and a["lang"] != b["lang"]:
        return "CROSS_LANG_TRANSLATION"
    if t_j >= 0.65 and (same_auth or not sa or not sb):
        return "SAME_TITLE_DIFF_EDITION"
    if cos_sim >= 0.99 and same_auth:
        return "SAME_AUTHOR_99_TWIN"
    return "DISTINCT_SEMANTIC_TWIN"


def main() -> None:
    ap = argparse.ArgumentParser(description="Find near-duplicate Works via 1024d Qwen3 cosine similarity")
    ap.add_argument("--parquet", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3/exports/embeddings_works.parquet"))
    ap.add_argument("--meta-db", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3/meta.sqlite"))
    ap.add_argument("--threshold", type=float, default=0.96, help="Minimum cosine similarity (default 0.96)")
    ap.add_argument("--chunk-size", type=int, default=2048)
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/embedding-duplicates-audit.ndjson"))
    args = ap.parse_args()

    t0 = time.monotonic()
    tbl = pq.read_table(args.parquet, columns=["work_id", "embedding"])
    wids = tbl["work_id"].to_pylist()
    emb_col = tbl["embedding"]
    dim = emb_col.type.list_size
    vecs = emb_col.combine_chunks().values.to_numpy(zero_copy_only=False).astype(np.float32).reshape(len(wids), dim)
    norms = np.linalg.norm(vecs, axis=1, keepdims=True)
    vecs /= np.maximum(norms, 1e-8)
    n = len(wids)
    print(f"Loaded {n:,d} x {dim}d normalized vectors in {time.monotonic() - t0:.1f}s", flush=True)

    # Exact chunked upper-triangular all-pairs cosine similarity >= threshold
    t1 = time.monotonic()
    raw_pairs: list[tuple[float, int, int]] = []
    bs = args.chunk_size
    thresh = args.threshold
    for i in range(0, n, bs):
        end_i = min(n, i + bs)
        # Only multiply against columns j >= i (upper triangle)
        sims = vecs[i:end_i] @ vecs[i:].T
        # Mask diagonal & lower triangle inside the diagonal block
        rows_b = end_i - i
        tril_r, tril_c = np.tril_indices(rows_b)
        sims[tril_r, tril_c] = -1.0
        hits_r, hits_c = np.where(sims >= thresh)
        for r, c in zip(hits_r.tolist(), hits_c.tolist()):
            raw_pairs.append((float(sims[r, c]), i + r, i + c))

    raw_pairs.sort(key=lambda x: x[0], reverse=True)
    print(f"Found {len(raw_pairs):,d} pairs with cos_sim >= {thresh:.2f} in {time.monotonic() - t1:.1f}s", flush=True)

    needed_wids = sorted({wids[idx] for _, a, b in raw_pairs for idx in (a, b)})
    con = sqlite3.connect(f"file:{args.meta_db}?mode=ro", uri=True)
    meta = load_work_meta(con, needed_wids)
    con.close()

    band_counts = Counter()
    cat_counts = Counter()
    cat_99 = Counter()
    records: list[dict[str, Any]] = []

    for cos_sim, ia, ib in raw_pairs:
        wa, wb = wids[ia], wids[ib]
        ma, mb = meta.get(wa), meta.get(wb)
        if not ma or not mb:
            continue
        mh_j = minhash_jaccard(ma["minhash_hex"], mb["minhash_hex"])
        cat = classify_pair(ma, mb, cos_sim, mh_j)
        if cos_sim >= 0.99:
            band = ">=0.99"
            cat_99[cat] += 1
        elif cos_sim >= 0.98:
            band = "0.98-0.99"
        elif cos_sim >= 0.97:
            band = "0.97-0.98"
        else:
            band = "0.96-0.97"
        band_counts[band] += 1
        cat_counts[cat] += 1
        records.append(
            {
                "cos_sim": round(cos_sim, 5),
                "minhash_jaccard": round(mh_j, 4) if mh_j is not None else None,
                "category": cat,
                "work_a": {k: v for k, v in ma.items() if k != "minhash_hex"},
                "work_b": {k: v for k, v in mb.items() if k != "minhash_hex"},
            }
        )

    args.out.parent.mkdir(parents=True, exist_ok=True)
    with args.out.open("w", encoding="utf-8") as fh:
        for rec in records:
            fh.write(json.dumps(rec, ensure_ascii=False) + "\n")

    print("\n=== BY COSINE SIMILARITY BAND ===")
    for b in (">=0.99", "0.98-0.99", "0.97-0.98", "0.96-0.97"):
        print(f"  {b:10s}: {band_counts[b]:6,d} pairs")

    print("\n=== BY CATEGORY (ALL >= 0.96) ===")
    for c, cnt in cat_counts.most_common():
        print(f"  {c:26s}: {cnt:6,d} total  ({cat_99[c]:5,d} at >=0.99)")

    for show_cat in ("EXACT_TEXT_DUP", "HIGH_TEXT_OVERLAP", "SAME_TITLE_DIFF_EDITION", "CROSS_LANG_TRANSLATION", "SAME_AUTHOR_99_TWIN"):
        ex = [r for r in records if r["category"] == show_cat][:8]
        if ex:
            print(f"\n--- Sample {show_cat} ---")
            for r in ex:
                a, b = r["work_a"], r["work_b"]
                mh_s = f"mh={r['minhash_jaccard']:.2f}" if r["minhash_jaccard"] is not None else "mh=None"
                print(
                    f"  cos={r['cos_sim']:.4f} {mh_s:8s} | "
                    f"{a['work_id']} ({a['lang']},{a['word_count']}w) \"{a['title'][:30]}\" [{a['author'][:16]}]  <->  "
                    f"{b['work_id']} ({b['lang']},{b['word_count']}w) \"{b['title'][:30]}\" [{b['author'][:16]}]"
                )
    print(f"\nWrote {len(records):,d} audit records to {args.out}")


if __name__ == "__main__":
    main()
