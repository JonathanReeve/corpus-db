# Plan: Versioned Full-Pipeline SpaCy Linguistic Annotations in Corpus-DB

**Date:** 2026-12-16
**Related Macro-Etym Plan:** `/home/jon/Programaroj/macro-etym/plans/corpus-db-integration-and-deployment.md`

---

## Objective

Run SpaCy **`en_core_web_lg`** with **all pipeline components enabled** (`tok2vec`, `tagger`, `parser`, `attribute_ruler`, `lemmatizer`, `ner`) once over the `english-novels` subcorpus (14,000+ works, ~1.1–1.4 billion tokens), store the full token-level linguistic annotations and extracted Named Entities directly inside `corpus-db` with strict provenance versioning, and serve them via `corpus-server` so neither `macro-etym` nor downstream researchers ever have to re-parse the corpus.

---

## Storage Format Decision: Apache Parquet (zstd)

| Format | Est. Size (1.2B tokens) | Full Parse + NER | Safe to Serve | Multi-Language Access | Version-Proof |
|---|---:|---|---|---|---|
| Python `pickle` | 40–80 GB | Yes | No (RCE risk) | Python + exact versions only | No |
| SpaCy `.spacy` (`DocBin`) | 12–18 GB | Yes | Yes | Python + SpaCy same major ver | Major-ver locked |
| CoNLL-U (`.conllu.zst`) | 18–24 GB | NER in `MISC` | Yes | Universal text, slow scan | Yes |
| **Apache Parquet (zstd)** | **8–12 GB** | **Yes (native cols)** | **Yes** | **Rust, DuckDB, Polars, Pandas, R, Nushell** | **Yes** |

Parquet is the canonical archival and serving format because:
- Low-cardinality linguistic columns (`pos`, `tag`, `dep`, `ent_iob`, `ent_type`, `morph`) dictionary-encode + zstd-compress to ~7–10 bytes/token (**~8–12 GB total** for 1.2B tokens—fits comfortably on the existing 150–200 GB Vultr Block Storage volume).
- **Column pruning** lets `macro-etym` read only `[text, lemma, pos, is_stop, is_alpha]` and NER queries read only `[sent_id, text, ent_iob, ent_type]`.
- **100% lossless round-trip** to both **CoNLL-U** (served on the fly by `corpus-server`) and **SpaCy `Doc`** (in Python).

---

## Parquet Token Schema (Per-Manifestation Blob)

Stored content-addressed at `blobs/<sha256[:2]>/<sha256>.parquet` (or `annotations/<run_id>/blobs/<sha256[:2]>/<sha256>.parquet`) with zstd compression (level 6):

| Column | Arrow Type | Notes |
|---|---|---|
| `sent_id` | `uint32` | 0-indexed sentence ID within the manifestation |
| `tok_id` | `uint32` | 0-indexed token ID within the manifestation (monotonic across chunks) |
| `sent_tok_id` | `uint16` | 1-indexed token position within sentence (direct CoNLL-U `ID`) |
| `char_start` | `uint32` | Exact UTF-8 character start offset into canonical `plain_text_blob` |
| `char_end` | `uint32` | Exact UTF-8 character end offset into canonical `plain_text_blob` |
| `text` | `string` (dict) | Surface token (`token.text`) |
| `space_after` | `bool` | `bool(token.whitespace_)` — enables exact text & `SpaceAfter=No` reconstruction |
| `lemma` | `string` (dict) | `token.lemma_` |
| `pos` | `dictionary<int8, string>` | Universal POS (`token.pos_`) |
| `tag` | `dictionary<int8, string>` | Fine-grained PTB tag (`token.tag_`) |
| `morph` | `dictionary<int16, string>` | Morphological features (`str(token.morph)`) |
| `head_offset` | `int32` | Relative offset `token.head.i - token.i` (0 for `ROOT`; chunk-safe!) |
| `dep` | `dictionary<int8, string>` | Dependency relation (`token.dep_`) |
| `ent_iob` | `dictionary<int8, string>` | IOB tag (`O`, `B`, `I`) (`token.ent_iob_`) |
| `ent_type` | `dictionary<int8, string>` | Entity label (`PERSON`, `GPE`, `ORG`, `DATE`, `LOC`, `WORK_OF_ART`, ...) |
| `is_stop` | `bool` | `token.is_stop` |
| `is_alpha` | `bool` | `token.is_alpha` |
| `is_punct` | `bool` | `token.is_punct` |

### Parquet File Footer Key-Value Metadata
Every `.parquet` file embeds self-describing provenance in its footer metadata:
- `corpus_db.manifestation_id`, `corpus_db.work_id`, `corpus_db.source_plain_text_sha256`
- `annotation.tool = "spacy"`
- `annotation.spacy_version` (e.g. `"3.8.11"`)
- `annotation.model_name = "en_core_web_lg"`
- `annotation.model_version` (e.g. `"3.8.0"`)
- `annotation.pipeline_components = "tok2vec,tagger,parser,attribute_ruler,lemmatizer,ner"`
- `annotation.schema_version = "1"`

### Materialized Entities Export (`exports/english-novels/entities.parquet`, ~300 MB)
Derived directly during the same pass for instant corpus-wide NER queries without scanning token blobs:
- `work_id`, `manifestation_id`, `ent_id`, `sent_id`, `tok_start`, `tok_end`, `char_start`, `char_end`, `text`, `label`

---

## SQLite Provenance Schema (`meta.sqlite` or sidecar `annotations.sqlite`)

Using a sidecar `annotations.sqlite` (or migration in `meta.sqlite`) allows adding/upgrading annotation runs without rebuilding the entire 86 GB corpus snapshot:

```sql
CREATE TABLE annotation_runs (
    run_id TEXT PRIMARY KEY,              -- e.g. 'spacy-3.8.11-en_core_web_lg-3.8.0'
    tool TEXT NOT NULL,                   -- 'spacy'
    tool_version TEXT NOT NULL,           -- '3.8.11'
    model_name TEXT NOT NULL,             -- 'en_core_web_lg'
    model_version TEXT NOT NULL,          -- '3.8.0'
    pipeline_components TEXT NOT NULL,    -- JSON array
    schema_version INTEGER NOT NULL DEFAULT 1,
    created_at TEXT NOT NULL
);

CREATE TABLE manifestation_annotations (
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
CREATE INDEX idx_manif_ann_work ON manifestation_annotations(work_id, run_id);
```

---

## Chunking, Execution & Performance Plan

1. **Paragraph-aware chunking:** Novels exceeding ~250k characters are split cleanly on double-newline paragraph boundaries before calling `nlp(chunk)`, preserving exact global `char_start`/`char_end`, monotonic `sent_id`/`tok_id`, and relative `head_offset` (so dependency trees never cross paragraph breaks and SpaCy RAM stays flat even on 1M-word novels).
2. **Resumable multiprocessing on local 12-thread machine:**
   - Run with `--workers 6` to `--workers 8` (each worker holds one `en_core_web_lg` instance ≈ ~800 MB–1.1 GB RAM → ~6–8 GB total, safe on 15 GB RAM).
   - Checkpointed per `manifestation_id` in `annotations.sqlite` (WAL mode) + atomic `tmp -> rename` Parquet blob writes, so interrupting and restarting skips all completed manifestations cleanly.
   - Expected runtime for 14k+ novels (~1.2B tokens) with full `parser` + `ner`: **~8–12 hours** (one overnight run).
3. **Verification gate before full run:**
   - Run on a 10-novel sample first to benchmark tokens/sec, measure exact bytes/token, verify lossless plain-text & CoNLL-U reconstruction, and validate `macro-etym` consumption.

---

## Serving via `corpus-server` (Future Phase)

- `GET /api/v1/manifestations/:id/conll` (canonical CoNLL-U text stream with `Entity=B-PERSON|SpaceAfter=No` in `MISC` — most intuitive endpoint name for computational linguists & DH researchers; optionally supporting `?format=parquet|json` or a dedicated `/tokens.parquet` route for columnar downloads, authenticated / budgeted alongside full-text endpoints).
- `GET /api/v1/manifestations/:id/entities?label=PERSON&run=<run_id>` (returns extracted NER spans with character offsets).
- `GET /api/v1/annotations/runs` (lists available SpaCy model/version runs and coverage stats).
- Sync `annotations.sqlite`, `blobs/*.parquet`, and `exports/english-novels_entities.parquet` to the Vultr Block Storage volume (`/var/lib/corpus-db/releases/...` or `/var/lib/corpus-db/annotations/`).

## Verified Benchmark Notes (2026-12-16, 10-Novel Sample)

- Model: `spacy-3.8.20-en_core_web_lg-3.8.0`, full pipeline `['tok2vec', 'tagger', 'parser', 'attribute_ruler', 'lemmatizer', 'ner']`.
- Throughput: `~19,762 tok/s` on 4 workers (`921,179` tokens, `45,623` sentences, `31,624` entities in `46.8s`).
- Storage with `DELTA_BINARY_PACKED` on `tok_id`, `char_start`, `char_end` + zstd level 6: **`8.77 bytes/token`** (100% lossless round-trip verified) → **~10.5 GB** projected for all 14k+ English novels (~1.2B tokens).

