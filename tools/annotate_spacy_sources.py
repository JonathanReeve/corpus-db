#!/usr/bin/env python3
"""Incremental source-targeted SpaCy linguistic annotator for newly ingested TEI corpora
(e.g., `chawton-house`, `wikisource`).

Reuses the exact token/entity Parquet schemas and worker implementation from
`tools/annotate_spacy.py` without modifying it. Writes versioned Parquet token blobs,
entity shards, and `annotations.sqlite` rows matching `spacy-3.8.20-en_core_web_lg-3.8.0`.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import datetime as dt
import json
import sqlite3
import sys
import time
from pathlib import Path
from typing import Any

# Import exact schemas and worker logic from sibling annotate_spacy.py
sys.path.insert(0, str(Path(__file__).resolve().parent))
import annotate_spacy as base  # noqa: E402
import spacy  # noqa: E402


def fetch_source_manifestations(
    meta_con: sqlite3.Connection,
    sources: list[str],
    skip_work_ids: set[str],
) -> list[dict[str, Any]]:
    ph = ",".join("?" for _ in sources)
    rows = meta_con.execute(
        f"""
        SELECT m.manifestation_id, m.work_id, m.title, m.language, m.word_count,
               m.plain_text_blob_sha256, m.segments_blob_sha256
        FROM manifestations m
        WHERE m.source_id IN ({ph})
          AND LOWER(m.language) = 'en'
          AND (m.plain_text_blob_sha256 IS NOT NULL OR m.segments_blob_sha256 IS NOT NULL)
        ORDER BY m.work_id, m.quality_rank DESC, m.word_count DESC
        """,
        sources,
    ).fetchall()

    seen_works: set[str] = set()
    out: list[dict[str, Any]] = []
    for mid, wid, title, lang, wc, txt_sha, seg_sha in rows:
        if wid in skip_work_ids or wid in seen_works:
            continue
        seen_works.add(wid)
        out.append(
            {
                "manifestation_id": mid,
                "work_id": wid,
                "title": title or "",
                "language": lang or "en",
                "word_count": wc or 0,
                "plain_text_blob_sha256": txt_sha or "",
                "segments_blob_sha256": seg_sha or "",
            }
        )
    return out


def main() -> int:
    ap = argparse.ArgumentParser(description="Run incremental SpaCy annotation on specific TEI source_ids")
    ap.add_argument("--snapshot-dir", type=Path, required=True)
    ap.add_argument("--output-dir", type=Path, required=True)
    ap.add_argument("--existing-ann-db", type=Path, default=None, help="Skip work_ids already annotated in this DB")
    ap.add_argument("--sources", nargs="+", default=["chawton-house", "wikisource"])
    ap.add_argument("--model", type=str, default="en_core_web_lg")
    ap.add_argument("--workers", type=int, default=6)
    ap.add_argument("--max-chunk-chars", type=int, default=200_000)
    ap.add_argument("--limit", type=int, default=None)
    args = ap.parse_args()

    snapshot_dir = args.snapshot_dir.resolve()
    meta_db = snapshot_dir / "meta.sqlite"
    out_dir = args.output_dir.resolve()
    out_blobs = out_dir / "blobs"
    out_entities = out_dir / "entity_shards"
    ann_db_path = out_dir / "annotations.sqlite"

    probe_nlp = spacy.load(args.model)
    spacy_version = spacy.__version__
    model_version = probe_nlp.meta.get("version", "unknown")
    pipeline_components = list(probe_nlp.pipe_names)
    del probe_nlp

    run_id = f"spacy-{spacy_version}-{args.model}-{model_version}"
    now_iso = dt.datetime.now(dt.timezone.utc).isoformat()

    skip_work_ids: set[str] = set()
    if args.existing_ann_db and args.existing_ann_db.exists():
        econ = sqlite3.connect(f"file:{args.existing_ann_db}?mode=ro", uri=True)
        skip_work_ids = {
            r[0]
            for r in econ.execute(
                "SELECT DISTINCT work_id FROM manifestation_annotations WHERE run_id = ?",
                (run_id,),
            ).fetchall()
        }
        econ.close()

    ann_con = base.init_annotations_db(ann_db_path)
    ann_con.execute(
        """
        INSERT OR IGNORE INTO annotation_runs
            (run_id, tool, tool_version, model_name, model_version, pipeline_components, schema_version, created_at)
        VALUES (?, 'spacy', ?, ?, ?, ?, ?, ?)
        """,
        (run_id, spacy_version, args.model, model_version, json.dumps(pipeline_components), base.SCHEMA_VERSION, now_iso),
    )
    ann_con.commit()

    already_done_mids = {
        r[0]
        for r in ann_con.execute(
            "SELECT manifestation_id FROM manifestation_annotations WHERE run_id = ?",
            (run_id,),
        ).fetchall()
    }

    meta_con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)
    candidates = fetch_source_manifestations(meta_con, args.sources, skip_work_ids)
    meta_con.close()

    pending = [c for c in candidates if c["manifestation_id"] not in already_done_mids]
    if args.limit is not None:
        pending = pending[: args.limit]

    print(
        f"Run: {run_id} | sources={args.sources} | skipped_existing_works={len(skip_work_ids):,d} | "
        f"pending={len(pending):,d} | workers={args.workers}",
        flush=True,
    )

    worker_cfg = {
        "snapshot_blob_root": str(snapshot_dir / "blobs"),
        "out_blobs_dir": str(out_blobs),
        "out_entities_dir": str(out_entities),
        "run_id": run_id,
        "spacy_version": spacy_version,
        "model_name": args.model,
        "model_version": model_version,
        "pipeline_components": pipeline_components,
        "max_chunk_chars": args.max_chunk_chars,
    }

    t_start = time.perf_counter()
    total_tokens = total_bytes = total_entities = completed = empty_count = 0

    if pending:
        with concurrent.futures.ProcessPoolExecutor(
            max_workers=args.workers,
            initializer=base._init_worker,
            initargs=(worker_cfg,),
        ) as executor:
            for res in executor.map(base._annotate_one, pending, chunksize=1):
                completed += 1
                if res["status"] != "ok":
                    empty_count += 1
                    continue
                ann_con.execute(
                    """
                    INSERT OR REPLACE INTO manifestation_annotations
                        (manifestation_id, work_id, run_id, source_plain_text_sha256,
                         tokens_blob_sha256, token_count, sentence_count, entity_count,
                         parquet_bytes, created_at)
                    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        res["manifestation_id"],
                        res["work_id"],
                        run_id,
                        res["source_plain_text_sha256"],
                        res["tokens_blob_sha256"],
                        res["token_count"],
                        res["sentence_count"],
                        res["entity_count"],
                        res["parquet_bytes"],
                        dt.datetime.now(dt.timezone.utc).isoformat(),
                    ),
                )
                total_tokens += res["token_count"]
                total_bytes += res["parquet_bytes"]
                total_entities += res["entity_count"]
                if completed % 25 == 0 or completed == len(pending):
                    ann_con.commit()
                    elapsed = max(0.001, time.perf_counter() - t_start)
                    tok_s = total_tokens / elapsed
                    eta_m = ((elapsed / completed) * (len(pending) - completed)) / 60.0
                    print(
                        f"[{completed:,d}/{len(pending):,d}] {res['manifestation_id']} ({res['title'][:36]}) | "
                        f"tokens={total_tokens:,d} ({tok_s:,.0f} tok/s) | "
                        f"size={total_bytes / 1e6:.1f} MB | ents={total_entities:,d} | ETA={eta_m:.1f} min",
                        flush=True,
                    )
        ann_con.commit()

    ann_con.close()
    elapsed = time.perf_counter() - t_start
    print(
        f"Done in {elapsed:.1f}s: {completed - empty_count:,d} annotated, {empty_count:,d} empty, "
        f"{total_tokens:,d} tokens, {total_bytes / 1e6:.1f} MB, {total_entities:,d} entities.",
        flush=True,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
