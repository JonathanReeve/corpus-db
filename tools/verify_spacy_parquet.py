#!/usr/bin/env python3
"""Verify Corpus-DB v2 SpaCy Parquet annotations: metadata, CoNLL-U export, and NER entities."""

from __future__ import annotations

import argparse
import sqlite3
from collections import Counter
from pathlib import Path

import pyarrow.parquet as pq


def render_conllu_sample(pq_path: Path, max_sentences: int = 3) -> str:
    """Reconstructs standard 10-column Universal Dependencies CoNLL-U (with NER in MISC) from Parquet."""
    tbl = pq.read_table(pq_path)
    meta = tbl.schema.metadata or {}
    lines = [
        f"# manifestation_id = {meta.get(b'corpus_db.manifestation_id', b'').decode()}",
        f"# run_id = {meta.get(b'annotation.run_id', b'').decode()}",
        f"# model = {meta.get(b'annotation.model_name', b'').decode()}-{meta.get(b'annotation.model_version', b'').decode()}",
    ]

    rows = tbl.to_pylist()
    sents_emitted = 0
    cur_sent = None
    sent_rows: list[dict] = []

    def flush_sent(s_id: int, s_rows: list[dict]) -> None:
        nonlocal sents_emitted
        if not s_rows:
            return
        # Skip whitespace-only or trivially tiny headings for the sample preview
        alpha_cnt = sum(1 for r in s_rows if r["is_alpha"])
        if alpha_cnt < 6:
            return
        lines.append(f"# sent_id = {s_id}")
        sent_text = "".join(r["text"] + (" " if r["space_after"] else "") for r in s_rows).strip()
        lines.append(f"# text = {sent_text}")

        tok_id_to_local = {r["tok_id"]: r["sent_tok_id"] for r in s_rows}
        for r in s_rows:
            local_id = r["sent_tok_id"]
            if r["head_offset"] == 0:
                head_col = 0
            else:
                head_col = tok_id_to_local.get(r["tok_id"] + r["head_offset"], 0)
            morph = r["morph"] if r["morph"] else "_"
            misc_parts = []
            if not r["space_after"]:
                misc_parts.append("SpaceAfter=No")
            if r["ent_iob"] in ("B", "I") and r["ent_type"]:
                misc_parts.append(f"Entity={r['ent_iob']}-{r['ent_type']}")
            misc = "|".join(misc_parts) if misc_parts else "_"
            form = r["text"].replace("\t", " ").replace("\n", " ")
            lemma = (r["lemma"] or "_").replace("\t", " ").replace("\n", " ")
            lines.append(
                f"{local_id}\t{form}\t{lemma}\t{r['pos'] or '_'}\t{r['tag'] or '_'}\t"
                f"{morph}\t{head_col}\t{r['dep'] or '_'}\t_\t{misc}"
            )
        lines.append("")
        sents_emitted += 1

    for r in rows:
        sid = r["sent_id"]
        if cur_sent is not None and sid != cur_sent:
            flush_sent(cur_sent, sent_rows)
            sent_rows = []
            if sents_emitted >= max_sentences:
                break
        cur_sent = sid
        sent_rows.append(r)

    if sents_emitted < max_sentences and cur_sent is not None:
        flush_sent(cur_sent, sent_rows)

    return "\n".join(lines)


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--annotations-dir", type=Path, required=True)
    args = parser.parse_args()

    ann_dir = args.annotations_dir.resolve()
    con = sqlite3.connect(f"file:{ann_dir / 'annotations.sqlite'}?mode=ro", uri=True)
    runs = con.execute("SELECT * FROM annotation_runs").fetchall()
    manifs = con.execute(
        "SELECT manifestation_id, work_id, tokens_blob_sha256, token_count, sentence_count, entity_count, parquet_bytes FROM manifestation_annotations ORDER BY work_id"
    ).fetchall()
    con.close()

    print(f"=== Annotation Runs ({len(runs)}) ===")
    for r in runs:
        print(" ", r)

    total_toks = sum(m[3] for m in manifs)
    total_sents = sum(m[4] for m in manifs)
    total_ents = sum(m[5] for m in manifs)
    total_bytes = sum(m[6] for m in manifs)
    print(
        f"\n=== Annotated Manifestations ({len(manifs)}) ===\n"
        f"  Tokens:    {total_toks:,}\n"
        f"  Sentences: {total_sents:,}\n"
        f"  Entities:  {total_ents:,}\n"
        f"  Parquet:   {total_bytes / 1e6:.2f} MB ({total_bytes / max(1, total_toks):.2f} bytes/token)\n"
        f"  Projected 14,500 novels (~1.2B tokens): ~{(total_bytes / max(1, total_toks)) * 1.2e9 / 1e9:.2f} GB"
    )

    first = manifs[0]
    first_pq = ann_dir / "blobs" / first[2][:2] / f"{first[2]}.parquet"
    print(f"\n=== Sample CoNLL-U Round-Trip ({first[0]}) ===")
    print(render_conllu_sample(first_pq, max_sentences=2))

    # Inspect consolidated entities export if present
    ent_files = sorted((ann_dir / "exports").glob("*_entities.parquet"))
    if ent_files:
        ent_tbl = pq.read_table(ent_files[0])
        labels = Counter(ent_tbl["label"].to_pylist())
        persons = Counter(
            txt for txt, lbl in zip(ent_tbl["text"].to_pylist(), ent_tbl["label"].to_pylist()) if lbl == "PERSON"
        )
        print(f"=== Consolidated Entities ({ent_files[0].name}: {ent_tbl.num_rows:,} rows, {ent_files[0].stat().st_size / 1e6:.2f} MB) ===")
        print("  Top labels:", labels.most_common(10))
        print("  Top PERSON:", persons.most_common(10))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
