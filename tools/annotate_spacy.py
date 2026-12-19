#!/usr/bin/env python3
"""Corpus-DB v2 Full-Pipeline Versioned SpaCy Linguistic Annotator.

Runs SpaCy (default: `en_core_web_lg` with ALL components enabled: tok2vec, tagger,
parser, attribute_ruler, lemmatizer, ner) over a Corpus-DB v2 snapshot subcorpus
(e.g., `english-novels`, 14k+ works) and writes versioned, archival-grade outputs:

  - `<out>/annotations.sqlite`
      Provenance table `annotation_runs` (exact SpaCy version, model name/version,
      pipeline components, schema version) + `manifestation_annotations` linking each
      manifestation's `source_plain_text_sha256` to its content-addressed Parquet blob.
  - `<out>/blobs/<sha256[:2]>/<sha256>.parquet`
      Per-manifestation zstd-compressed Apache Parquet token table preserving segment
      boundaries (`segment_idx`, `division`), exact character offsets (`char_start`,
      `char_end`), surface text + `space_after`, lemma, UPOS (`pos`), PTB tag (`tag`),
      morphological features (`morph`), chunk-safe relative dependency head
      (`head_offset`), dependency label (`dep`), NER IOB & label (`ent_iob`, `ent_type`),
      and token flags (`is_stop`, `is_alpha`, `is_punct`).
  - `<out>/exports/<subcorpus>_entities.parquet`
      Materialized corpus-wide Named Entity table (`work_id`, `manifestation_id`,
      `segment_idx`, `division`, `sent_id`, `tok_start`, `tok_end`, `char_start`,
      `char_end`, `text`, `label`) for instant NER queries.

Resumable: completed `(manifestation_id, run_id)` entries in `annotations.sqlite` are
automatically skipped on restart, and Parquet blobs are written atomically.

Example (10-novel benchmark):
  python3 tools/annotate_spacy.py \
    --snapshot-dir corpora/releases/2026-12-12-pg-v3 \
    --subcorpus subcorpora/english-novels.json \
    --model en_core_web_lg \
    --workers 4 \
    --limit 10

Example (full 14k+ English novels run):
  python3 tools/annotate_spacy.py \
    --snapshot-dir corpora/releases/2026-12-12-pg-v3 \
    --subcorpus subcorpora/english-novels.json \
    --model en_core_web_lg \
    --workers 6
"""

from __future__ import annotations

import argparse
import concurrent.futures
import datetime as dt
import hashlib
import json
import os
import re
import sqlite3
import sys
import tempfile
import time
from pathlib import Path
from typing import Any

import pyarrow as pa
import pyarrow.parquet as pq
import spacy
import zstandard as zstd

SCHEMA_VERSION = 1

# Match corpus-db's exact partial-volume filter (crates/corpus-core/src/subcorpora.rs)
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

# Em-dash / en-dash normalization is NOT applied to the raw corpus text here so that
# `char_start..char_end` matches the canonical Corpus-DB plain-text blob byte-for-byte.
# Downstream tools (like macro-etym) can split hyphenated/dashed tokens if needed.

TOKEN_SCHEMA = pa.schema(
    [
        pa.field("segment_idx", pa.int32(), nullable=False),
        pa.field("division", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("sent_id", pa.uint32(), nullable=False),
        pa.field("tok_id", pa.uint32(), nullable=False),
        pa.field("sent_tok_id", pa.uint16(), nullable=False),
        pa.field("char_start", pa.uint32(), nullable=False),
        pa.field("char_end", pa.uint32(), nullable=False),
        pa.field("text", pa.string(), nullable=False),
        pa.field("space_after", pa.bool_(), nullable=False),
        pa.field("lemma", pa.string(), nullable=False),
        pa.field("pos", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("tag", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("morph", pa.dictionary(pa.int16(), pa.string()), nullable=False),
        pa.field("head_offset", pa.int32(), nullable=False),
        pa.field("dep", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("ent_iob", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("ent_type", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("is_stop", pa.bool_(), nullable=False),
        pa.field("is_alpha", pa.bool_(), nullable=False),
        pa.field("is_punct", pa.bool_(), nullable=False),
    ]
)

ENTITY_SCHEMA = pa.schema(
    [
        pa.field("work_id", pa.string(), nullable=False),
        pa.field("manifestation_id", pa.string(), nullable=False),
        pa.field("segment_idx", pa.int32(), nullable=False),
        pa.field("division", pa.dictionary(pa.int8(), pa.string()), nullable=False),
        pa.field("sent_id", pa.uint32(), nullable=False),
        pa.field("tok_start", pa.uint32(), nullable=False),
        pa.field("tok_end", pa.uint32(), nullable=False),
        pa.field("char_start", pa.uint32(), nullable=False),
        pa.field("char_end", pa.uint32(), nullable=False),
        pa.field("text", pa.string(), nullable=False),
        pa.field("label", pa.dictionary(pa.int8(), pa.string()), nullable=False),
    ]
)


def is_partial_volume_title(title: str) -> bool:
    t = title.lower()
    return any(m in t for m in PARTIAL_VOLUME_MARKERS)


def zstd_read_bytes(p: Path, dctx: zstd.ZstdDecompressor) -> bytes:
    with p.open("rb") as fh:
        with dctx.stream_reader(fh) as reader:
            return reader.read()


def fetch_subcorpus_manifestations(
    meta_con: sqlite3.Connection,
    spec: dict[str, Any] | None,
    lang_override: str | None = None,
) -> list[dict[str, Any]]:
    """Selects the best manifestation per work matching a Corpus-DB subcorpus spec."""
    clauses: list[str] = []
    vals: list[Any] = []
    preferred_lang = lang_override

    if spec is not None:
        if not preferred_lang:
            preferred_lang = spec.get("preferred_language")
        if spec.get("kind") == "curated":
            ids = spec.get("work_ids", [])
            if not ids:
                return []
            ph = ",".join("?" for _ in ids)
            clauses.append(f"w.work_id IN ({ph})")
            vals.extend(ids)
            if preferred_lang:
                clauses.append(
                    "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?))"
                )
                vals.append(preferred_lang)
        else:
            f = spec.get("filter") or {}
            if f.get("lang") and not preferred_lang:
                preferred_lang = f["lang"]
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

    where_sql = f"WHERE {' AND '.join(clauses)}" if clauses else ""
    work_rows = meta_con.execute(
        f"SELECT w.work_id, w.title, w.best_manifestation_id FROM works w {where_sql} ORDER BY w.work_id",
        vals,
    ).fetchall()

    excl_partial = bool(spec and (spec.get("filter") or {}).get("exclude_partial_volumes"))
    filtered_works = [
        (wid, title, best_mid)
        for wid, title, best_mid in work_rows
        if not (excl_partial and is_partial_volume_title(title or ""))
    ]

    # Pick the highest-quality manifestation per work (preferring preferred_lang if specified)
    selected: list[dict[str, Any]] = []
    for wid, title, _best_mid in filtered_works:
        if preferred_lang:
            m = meta_con.execute(
                """
                SELECT manifestation_id, work_id, title, language, word_count,
                       plain_text_blob_sha256, segments_blob_sha256
                FROM manifestations
                WHERE work_id = ? AND LOWER(language) = LOWER(?)
                  AND (plain_text_blob_sha256 IS NOT NULL OR segments_blob_sha256 IS NOT NULL)
                ORDER BY quality_rank DESC, word_count DESC
                LIMIT 1
                """,
                (wid, preferred_lang),
            ).fetchone()
        else:
            m = None
        if m is None:
            m = meta_con.execute(
                """
                SELECT manifestation_id, work_id, title, language, word_count,
                       plain_text_blob_sha256, segments_blob_sha256
                FROM manifestations
                WHERE work_id = ?
                  AND (plain_text_blob_sha256 IS NOT NULL OR segments_blob_sha256 IS NOT NULL)
                ORDER BY quality_rank DESC, word_count DESC
                LIMIT 1
                """,
                (wid,),
            ).fetchone()
        if m is None:
            continue
        selected.append(
            {
                "manifestation_id": m[0],
                "work_id": m[1],
                "title": m[2] or title or "",
                "language": m[3],
                "word_count": m[4] or 0,
                "plain_text_blob_sha256": m[5] or "",
                "segments_blob_sha256": m[6] or "",
            }
        )
    return selected


def split_paragraph_chunks(text: str, base_offset: int, max_chars: int = 200_000) -> list[tuple[int, str]]:
    """Splits a long segment into paragraph-aligned chunks <= max_chars with exact char offsets."""
    if len(text) <= max_chars:
        return [(base_offset, text)]

    chunks: list[tuple[int, str]] = []
    pos = 0
    n = len(text)
    while pos < n:
        end = min(n, pos + max_chars)
        if end < n:
            # Prefer paragraph break (\n\n), then single newline, then whitespace
            split_at = text.rfind("\n\n", pos + max_chars // 2, end)
            if split_at != -1:
                end = split_at + 2
            else:
                split_at = text.rfind("\n", pos + max_chars // 2, end)
                if split_at != -1:
                    end = split_at + 1
                else:
                    split_at = text.rfind(" ", pos + max_chars // 2, end)
                    if split_at != -1:
                        end = split_at + 1
        chunks.append((base_offset + pos, text[pos:end]))
        pos = end
    return chunks


def load_segments_for_manifestation(
    blob_root: Path,
    seg_sha: str,
    txt_sha: str,
    dctx: zstd.ZstdDecompressor,
) -> list[tuple[int, str, int, str]]:
    """
    Returns list of (segment_idx, division, char_offset, text).
    Uses segments_blob_sha256 when available and valid (preserving frontmatter/bodymatter/backmatter
    and chapter boundaries with exact char offsets), otherwise falls back to plain_text_blob_sha256.
    """
    if seg_sha:
        p = blob_root / seg_sha[:2] / f"{seg_sha}.zst"
        if p.exists():
            try:
                raw = zstd_read_bytes(p, dctx)
                if raw:
                    segs = json.loads(raw)
                    out: list[tuple[int, str, int, str]] = []
                    for i, s in enumerate(segs):
                        text = s.get("text")
                        if not text:
                            continue
                        seg_idx = int(s.get("segment_idx", i))
                        div = str(s.get("division") or "bodymatter")
                        char_off = int(s.get("char_offset", 0))
                        out.append((seg_idx, div, char_off, text))
                    if out:
                        return out
            except Exception:
                pass

    if txt_sha:
        p = blob_root / txt_sha[:2] / f"{txt_sha}.zst"
        if p.exists():
            text = zstd_read_bytes(p, dctx).decode("utf-8", errors="replace")
            if text:
                return [(0, "full", 0, text)]
    return []


# --- Multiprocessing worker state ---
_WORKER_NLP = None
_WORKER_DCTX = None
_WORKER_CONFIG: dict[str, Any] = {}


def _init_worker(config: dict[str, Any]) -> None:
    global _WORKER_NLP, _WORKER_DCTX, _WORKER_CONFIG
    _WORKER_CONFIG = config
    # Prevent OpenMP/BLAS thread oversubscription across worker processes
    os.environ.setdefault("OMP_NUM_THREADS", "1")
    os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
    os.environ.setdefault("MKL_NUM_THREADS", "1")
    _WORKER_DCTX = zstd.ZstdDecompressor()
    _WORKER_NLP = spacy.load(config["model_name"])
    _WORKER_NLP.max_length = max(_WORKER_NLP.max_length, 2_000_000)


def _annotate_one(item: dict[str, Any]) -> dict[str, Any]:
    """Worker function: annotates one manifestation and writes its content-addressed Parquet blob."""
    t0 = time.perf_counter()
    cfg = _WORKER_CONFIG
    nlp = _WORKER_NLP
    dctx = _WORKER_DCTX
    blob_root = Path(cfg["snapshot_blob_root"])
    out_blobs = Path(cfg["out_blobs_dir"])

    mid = item["manifestation_id"]
    wid = item["work_id"]
    src_sha = item["plain_text_blob_sha256"] or item["segments_blob_sha256"]

    segments = load_segments_for_manifestation(
        blob_root,
        item["segments_blob_sha256"],
        item["plain_text_blob_sha256"],
        dctx,
    )
    if not segments:
        return {"status": "empty", "manifestation_id": mid, "work_id": wid}

    # Column buffers
    col_seg_idx: list[int] = []
    col_div: list[str] = []
    col_sent_id: list[int] = []
    col_tok_id: list[int] = []
    col_sent_tok_id: list[int] = []
    col_char_start: list[int] = []
    col_char_end: list[int] = []
    col_text: list[str] = []
    col_space_after: list[bool] = []
    col_lemma: list[str] = []
    col_pos: list[str] = []
    col_tag: list[str] = []
    col_morph: list[str] = []
    col_head_offset: list[int] = []
    col_dep: list[str] = []
    col_ent_iob: list[str] = []
    col_ent_type: list[str] = []
    col_is_stop: list[bool] = []
    col_is_alpha: list[bool] = []
    col_is_punct: list[bool] = []

    entities: list[tuple[Any, ...]] = []

    global_sent_id = 0
    global_tok_id = 0

    for seg_idx, division, seg_char_offset, seg_text in segments:
        chunks = split_paragraph_chunks(seg_text, seg_char_offset, max_chars=cfg["max_chunk_chars"])
        for chunk_char_offset, chunk_text in chunks:
            doc = nlp(chunk_text)
            chunk_tok_base = global_tok_id

            # Map local token index -> (global_sent_id, 1-based sent_tok_id)
            sent_ids_local: dict[int, tuple[int, int]] = {}
            for sent in doc.sents:
                sid = global_sent_id
                global_sent_id += 1
                for local_pos, tok in enumerate(sent, start=1):
                    sent_ids_local[tok.i] = (sid, min(local_pos, 65535))

            for tok in doc:
                sid, stid = sent_ids_local.get(tok.i, (max(0, global_sent_id - 1), 1))
                c_start = chunk_char_offset + tok.idx
                c_end = c_start + len(tok.text)

                col_seg_idx.append(seg_idx)
                col_div.append(division)
                col_sent_id.append(sid)
                col_tok_id.append(global_tok_id)
                col_sent_tok_id.append(stid)
                col_char_start.append(c_start)
                col_char_end.append(c_end)
                col_text.append(tok.text)
                col_space_after.append(bool(tok.whitespace_))
                col_lemma.append(tok.lemma_)
                col_pos.append(tok.pos_)
                col_tag.append(tok.tag_)
                col_morph.append(str(tok.morph))
                col_head_offset.append(tok.head.i - tok.i)
                col_dep.append(tok.dep_)
                col_ent_iob.append(tok.ent_iob_)
                col_ent_type.append(tok.ent_type_)
                col_is_stop.append(bool(tok.is_stop))
                col_is_alpha.append(bool(tok.is_alpha))
                col_is_punct.append(bool(tok.is_punct))
                global_tok_id += 1

            for ent in doc.ents:
                e_sid = sent_ids_local.get(ent.start, (max(0, global_sent_id - 1), 1))[0]
                entities.append(
                    (
                        wid,
                        mid,
                        seg_idx,
                        division,
                        e_sid,
                        chunk_tok_base + ent.start,
                        chunk_tok_base + ent.end,
                        chunk_char_offset + ent.start_char,
                        chunk_char_offset + ent.end_char,
                        ent.text,
                        ent.label_,
                    )
                )

    metadata = {
        b"corpus_db.manifestation_id": mid.encode("utf-8"),
        b"corpus_db.work_id": wid.encode("utf-8"),
        b"corpus_db.source_plain_text_sha256": src_sha.encode("utf-8"),
        b"annotation.run_id": cfg["run_id"].encode("utf-8"),
        b"annotation.tool": b"spacy",
        b"annotation.spacy_version": cfg["spacy_version"].encode("utf-8"),
        b"annotation.model_name": cfg["model_name"].encode("utf-8"),
        b"annotation.model_version": cfg["model_version"].encode("utf-8"),
        b"annotation.pipeline_components": json.dumps(cfg["pipeline_components"]).encode("utf-8"),
        b"annotation.schema_version": str(SCHEMA_VERSION).encode("utf-8"),
    }
    schema_with_meta = TOKEN_SCHEMA.with_metadata(metadata)

    table = pa.table(
        {
            "segment_idx": pa.array(col_seg_idx, type=pa.int32()),
            "division": pa.array(col_div, type=pa.string()).dictionary_encode(),
            "sent_id": pa.array(col_sent_id, type=pa.uint32()),
            "tok_id": pa.array(col_tok_id, type=pa.uint32()),
            "sent_tok_id": pa.array(col_sent_tok_id, type=pa.uint16()),
            "char_start": pa.array(col_char_start, type=pa.uint32()),
            "char_end": pa.array(col_char_end, type=pa.uint32()),
            "text": pa.array(col_text, type=pa.string()),
            "space_after": pa.array(col_space_after, type=pa.bool_()),
            "lemma": pa.array(col_lemma, type=pa.string()),
            "pos": pa.array(col_pos, type=pa.string()).dictionary_encode(),
            "tag": pa.array(col_tag, type=pa.string()).dictionary_encode(),
            "morph": pa.array(col_morph, type=pa.string()).dictionary_encode(),
            "head_offset": pa.array(col_head_offset, type=pa.int32()),
            "dep": pa.array(col_dep, type=pa.string()).dictionary_encode(),
            "ent_iob": pa.array(col_ent_iob, type=pa.string()).dictionary_encode(),
            "ent_type": pa.array(col_ent_type, type=pa.string()).dictionary_encode(),
            "is_stop": pa.array(col_is_stop, type=pa.bool_()),
            "is_alpha": pa.array(col_is_alpha, type=pa.bool_()),
            "is_punct": pa.array(col_is_punct, type=pa.bool_()),
        },
        schema=schema_with_meta,
    )

    # Write Parquet to temp file using DELTA_BINARY_PACKED for monotonic integer columns
    # (cuts file size from ~21 B/tok down to ~8-9 B/tok with zero lost columns!)
    out_blobs.mkdir(parents=True, exist_ok=True)
    fd, tmp_path = tempfile.mkstemp(prefix=".spacy-", suffix=".parquet.tmp", dir=str(out_blobs))
    os.close(fd)
    dict_cols = [
        "segment_idx",
        "division",
        "sent_id",
        "sent_tok_id",
        "text",
        "lemma",
        "pos",
        "tag",
        "morph",
        "head_offset",
        "dep",
        "ent_iob",
        "ent_type",
    ]
    delta_encodings = {
        "tok_id": "DELTA_BINARY_PACKED",
        "char_start": "DELTA_BINARY_PACKED",
        "char_end": "DELTA_BINARY_PACKED",
    }
    try:
        pq.write_table(
            table,
            tmp_path,
            compression="zstd",
            compression_level=6,
            data_page_version="2.0",
            use_dictionary=dict_cols,
            column_encoding=delta_encodings,
            write_statistics=True,
        )
        h = hashlib.sha256()
        with open(tmp_path, "rb") as f:
            while True:
                buf = f.read(1 << 20)
                if not buf:
                    break
                h.update(buf)
        blob_sha = h.hexdigest()
        parquet_bytes = os.path.getsize(tmp_path)
        dest_dir = out_blobs / blob_sha[:2]
        dest_dir.mkdir(parents=True, exist_ok=True)
        dest_path = dest_dir / f"{blob_sha}.parquet"
        os.chmod(tmp_path, 0o644)
        os.replace(tmp_path, dest_path)
    except Exception:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass
        raise

    # Also persist per-manifestation entities sidecar (small Parquet) so entity consolidation is resumable
    ent_dir = Path(cfg["out_entities_dir"]) / blob_sha[:2]
    ent_dir.mkdir(parents=True, exist_ok=True)
    ent_path = ent_dir / f"{blob_sha}.entities.parquet"
    if entities:
        cols = list(zip(*entities))
        ent_table = pa.table(
            {
                "work_id": pa.array(cols[0], type=pa.string()),
                "manifestation_id": pa.array(cols[1], type=pa.string()),
                "segment_idx": pa.array(cols[2], type=pa.int32()),
                "division": pa.array(cols[3], type=pa.string()).dictionary_encode(),
                "sent_id": pa.array(cols[4], type=pa.uint32()),
                "tok_start": pa.array(cols[5], type=pa.uint32()),
                "tok_end": pa.array(cols[6], type=pa.uint32()),
                "char_start": pa.array(cols[7], type=pa.uint32()),
                "char_end": pa.array(cols[8], type=pa.uint32()),
                "text": pa.array(cols[9], type=pa.string()),
                "label": pa.array(cols[10], type=pa.string()).dictionary_encode(),
            },
            schema=ENTITY_SCHEMA.with_metadata(metadata),
        )
        pq.write_table(ent_table, ent_path, compression="zstd", compression_level=6)

    elapsed = time.perf_counter() - t0
    return {
        "status": "ok",
        "manifestation_id": mid,
        "work_id": wid,
        "title": item["title"],
        "source_plain_text_sha256": src_sha,
        "tokens_blob_sha256": blob_sha,
        "token_count": global_tok_id,
        "sentence_count": global_sent_id,
        "entity_count": len(entities),
        "parquet_bytes": parquet_bytes,
        "elapsed": elapsed,
    }


def init_annotations_db(db_path: Path) -> sqlite3.Connection:
    db_path.parent.mkdir(parents=True, exist_ok=True)
    con = sqlite3.connect(str(db_path))
    con.execute("PRAGMA journal_mode = WAL;")
    con.execute("PRAGMA synchronous = NORMAL;")
    con.executescript(
        """
        CREATE TABLE IF NOT EXISTS annotation_runs (
            run_id TEXT PRIMARY KEY,
            tool TEXT NOT NULL,
            tool_version TEXT NOT NULL,
            model_name TEXT NOT NULL,
            model_version TEXT NOT NULL,
            pipeline_components TEXT NOT NULL,
            schema_version INTEGER NOT NULL DEFAULT 1,
            created_at TEXT NOT NULL
        );

        CREATE TABLE IF NOT EXISTS manifestation_annotations (
            manifestation_id TEXT NOT NULL,
            work_id TEXT NOT NULL,
            run_id TEXT NOT NULL REFERENCES annotation_runs(run_id),
            source_plain_text_sha256 TEXT NOT NULL,
            tokens_blob_sha256 TEXT NOT NULL,
            token_count INTEGER NOT NULL,
            sentence_count INTEGER NOT NULL,
            entity_count INTEGER NOT NULL,
            parquet_bytes INTEGER NOT NULL,
            created_at TEXT NOT NULL,
            PRIMARY KEY (manifestation_id, run_id)
        );
        CREATE INDEX IF NOT EXISTS idx_manif_ann_work ON manifestation_annotations(work_id, run_id);
        """
    )
    con.commit()
    return con


def consolidate_entities(ann_con: sqlite3.Connection, run_id: str, out_entities_dir: Path, dest_path: Path, run_meta: dict[bytes, bytes]) -> int:
    """Merges all per-manifestation entity sidecars for a run into one bulk Parquet export."""
    rows = ann_con.execute(
        "SELECT tokens_blob_sha256 FROM manifestation_annotations WHERE run_id = ? AND entity_count > 0 ORDER BY work_id",
        (run_id,),
    ).fetchall()
    dest_path.parent.mkdir(parents=True, exist_ok=True)
    total_ents = 0
    writer = None
    schema_with_meta = ENTITY_SCHEMA.with_metadata(run_meta)
    try:
        for (blob_sha,) in rows:
            p = out_entities_dir / blob_sha[:2] / f"{blob_sha}.entities.parquet"
            if not p.exists():
                continue
            tbl = pq.read_table(p).cast(schema_with_meta)
            if writer is None:
                writer = pq.ParquetWriter(dest_path, schema_with_meta, compression="zstd", compression_level=6)
            writer.write_table(tbl)
            total_ents += tbl.num_rows
    finally:
        if writer is not None:
            writer.close()
    return total_ents


def main() -> int:
    parser = argparse.ArgumentParser(description="Corpus-DB v2 Versioned SpaCy Parquet Annotator")
    parser.add_argument("--snapshot-dir", type=Path, required=True, help="Path to Corpus-DB snapshot directory (containing meta.sqlite and blobs/)")
    parser.add_argument("--subcorpus", type=Path, default=None, help="Optional subcorpus JSON spec (e.g., subcorpora/english-novels.json)")
    parser.add_argument("--lang", default=None, help="Override preferred manifestation language (e.g., en)")
    parser.add_argument("--model", default="en_core_web_lg", help="SpaCy model name (default: en_core_web_lg)")
    parser.add_argument("--output-dir", type=Path, default=None, help="Output root directory (default: <snapshot-dir>/annotations)")
    parser.add_argument("--workers", type=int, default=max(1, min(6, (os.cpu_count() or 4) // 2)), help="Parallel worker processes (default: min(6, cpus/2))")
    parser.add_argument("--max-chunk-chars", type=int, default=200_000, help="Max characters per SpaCy nlp() call (default: 200000)")
    parser.add_argument("--limit", type=int, default=None, help="Limit number of works to annotate (for benchmarking/testing)")
    parser.add_argument("--skip-consolidate-entities", action="store_true", help="Skip building the consolidated entities.parquet export")
    args = parser.parse_args()

    snapshot_dir: Path = args.snapshot_dir.resolve()
    meta_db = snapshot_dir / "meta.sqlite"
    if not meta_db.exists():
        print(f"ERROR: meta.sqlite not found at {meta_db}", file=sys.stderr)
        return 1

    out_dir = args.output_dir.resolve() if args.output_dir else (snapshot_dir / "annotations")
    out_blobs = out_dir / "blobs"
    out_entities = out_dir / "entity_shards"
    ann_db_path = out_dir / "annotations.sqlite"

    # Inspect exact SpaCy & model versions once in the main process
    probe_nlp = spacy.load(args.model)
    spacy_version = spacy.__version__
    model_version = probe_nlp.meta.get("version", "unknown")
    pipeline_components = list(probe_nlp.pipe_names)
    del probe_nlp

    run_id = f"spacy-{spacy_version}-{args.model}-{model_version}"
    now_iso = dt.datetime.now(dt.timezone.utc).isoformat()

    spec = json.loads(args.subcorpus.read_text(encoding="utf-8")) if args.subcorpus else None
    subcorpus_slug = spec["slug"] if spec and "slug" in spec else "all"

    meta_con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)
    try:
        candidates = fetch_subcorpus_manifestations(meta_con, spec, lang_override=args.lang)
    finally:
        meta_con.close()

    if args.limit is not None:
        candidates = candidates[: args.limit]

    ann_con = init_annotations_db(ann_db_path)
    ann_con.execute(
        """
        INSERT OR IGNORE INTO annotation_runs
            (run_id, tool, tool_version, model_name, model_version, pipeline_components, schema_version, created_at)
        VALUES (?, 'spacy', ?, ?, ?, ?, ?, ?)
        """,
        (run_id, spacy_version, args.model, model_version, json.dumps(pipeline_components), SCHEMA_VERSION, now_iso),
    )
    ann_con.commit()

    already_done = {
        r[0]
        for r in ann_con.execute(
            "SELECT manifestation_id FROM manifestation_annotations WHERE run_id = ?",
            (run_id,),
        ).fetchall()
    }
    pending = [c for c in candidates if c["manifestation_id"] not in already_done]

    print(
        f"Run: {run_id} | pipeline={pipeline_components}\n"
        f"Subcorpus: {subcorpus_slug} | total={len(candidates)} | already_done={len(candidates) - len(pending)} | pending={len(pending)} | workers={args.workers}",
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
    total_tokens = 0
    total_bytes = 0
    total_entities = 0
    completed = 0
    empty_count = 0

    if pending:
        if args.workers == 1:
            _init_worker(worker_cfg)
            results_iter = (_annotate_one(item) for item in pending)
            executor = None
        else:
            executor = concurrent.futures.ProcessPoolExecutor(
                max_workers=args.workers,
                initializer=_init_worker,
                initargs=(worker_cfg,),
            )
            results_iter = executor.map(_annotate_one, pending, chunksize=1)

        try:
            for res in results_iter:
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

                if completed % 10 == 0 or completed == len(pending):
                    ann_con.commit()
                    elapsed = max(0.001, time.perf_counter() - t_start)
                    tok_s = total_tokens / elapsed
                    bpt = total_bytes / max(1, total_tokens)
                    eta_s = (elapsed / completed) * (len(pending) - completed)
                    print(
                        f"[{completed}/{len(pending)}] {res['manifestation_id']} ({res['title'][:40]}) | "
                        f"tokens={total_tokens:,} ({tok_s:,.0f} tok/s) | "
                        f"size={total_bytes / 1e6:.1f} MB ({bpt:.2f} B/tok) | "
                        f"ents={total_entities:,} | ETA={eta_s / 60:.1f} min",
                        flush=True,
                    )
        finally:
            ann_con.commit()
            if executor is not None:
                executor.shutdown(wait=True)

    if not args.skip_consolidate_entities:
        run_meta = {
            b"annotation.run_id": run_id.encode("utf-8"),
            b"annotation.tool": b"spacy",
            b"annotation.spacy_version": spacy_version.encode("utf-8"),
            b"annotation.model_name": args.model.encode("utf-8"),
            b"annotation.model_version": model_version.encode("utf-8"),
            b"annotation.pipeline_components": json.dumps(pipeline_components).encode("utf-8"),
            b"annotation.schema_version": str(SCHEMA_VERSION).encode("utf-8"),
        }
        ent_export = out_dir / "exports" / f"{subcorpus_slug}_entities.parquet"
        n_ents = consolidate_entities(ann_con, run_id, out_entities, ent_export, run_meta)
        print(f"Consolidated {n_ents:,} entities -> {ent_export}", flush=True)

    ann_con.close()
    total_elapsed = time.perf_counter() - t_start
    print(
        f"Done in {total_elapsed:.1f}s: {completed - empty_count} annotated, {empty_count} empty, "
        f"{total_tokens:,} tokens, {total_bytes / 1e6:.2f} MB ({total_bytes / max(1, total_tokens):.2f} B/tok).",
        flush=True,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
