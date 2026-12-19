# Corpus-DB v2

Open literary corpus database, offline ETL & pre-computed computational analysis archive, REST + sandboxed SPARQL API, interactive Web UI, and NixOS deployment stack — written in Rust + Python and packaged as a Nix Flake.

Live instance: **[https://corpus-db.org](https://corpus-db.org)** (107k+ canonical Works, 115k+ Manifestations across 65 sources, 22.9M+ RDF triples). Rather than forcing every researcher to re-clean, re-parse, and re-embed the same books, Corpus-DB **pre-computes rich semantic, stylometric, and linguistic data directly from the clean full texts**: **63k+ neural text embeddings**, **15.6k+ full-pipeline SpaCy annotations** (1.60B tokens, 56.9M named entities, served on demand as **Universal Dependencies CoNLL-U**, **JSON**, **CSV entities**, or **Apache Parquet**), and **15.3k+ POS-disambiguated stylometric profiles** across 364k chapters.

---

## End-to-End Architecture

```mermaid
flowchart TD
    subgraph S1["1. Literary Archives & Text Harvesting"]
        PG["Project Gutenberg\n(HTML5 / RDF / TXT)"]
        TEI["Scholarly TEI P5 Mirrors\n(DraCor · ELTeC · ECCO/Evans-TCP\nPerseus · First1KGreek · VWWP · Wright\nOpen Editions · Whitman)"]
        NEW["Curated Open Literature\n(Chawton House Novels Online\nEnglish Wikisource Literature)"]
    end

    subgraph S2["2. License Gate, Cleaning & Structural Segmentation (corpus-ingest)"]
        LIC["Strict Rights Gate\n(US Public Domain / CC0 / CC-BY / CC-BY-SA)"]
        SEG["Boilerplate Stripping & Segmentation\nfrontmatter · bodymatter · backmatter\nHierarchical Act/Scene & Part/Chapter"]
        HASH["64-Hash MinHash Shingling\n& Content-Addressed Zstd Blobs"]
    end

    subgraph S3["3. WEMI Deduplication & Multi-Source Enrichment"]
        WEMI["4-Tier WorkAligner (Work Merging)\n1. Wikidata QID  2. Author+Title\n3. MinHash LSH  4. Unique Title\nPromotes gold_tei & complete editions"]
        ENR["Provenance-Tracked Metadata Enrichment\nWikidata · Open Library · Wikipedia Bibliographies\nEarly Novels DB · ATCL v14 · Oxford OAI-PMH\nFrontmatter Copyrights · Lexical Fiction Classifier"]
    end

    subgraph S4["4. Computational Analysis Layers (nix develop .#nlp)"]
        SPACY["SpaCy Linguistic Pipeline (en_core_web_lg)\nTokenization · Lemmas · UPOS/PTB POS\nMorphology · Dependency Parses · NER\n(15.6k+ works · 1.6B tokens · 56.9M entities)"]
        EMB["Long-Context Neural Embeddings\n(Qwen3-Embedding-0.6B, bodymatter only)\nInt8 CDBE k-NN Index · UMAP + PaCMAP Maps\nCosine-Similarity Duplicate Auditing"]
        STYLO["Stylometry & Narrative Drift\nCosine/Würzburg Delta (15.3k works, 364k ch.)\nInt8 CDSM k-NN Index · Embedding Residualization"]
    end

    subgraph S5["5. Immutable Versioned Snapshot (SHA-256 Verified)"]
        SQL["meta.sqlite (WEMI & Facets)\nindex.sqlite (FTS5 BM25/KWIC)"]
        OXI["Oxigraph RocksDB\n(LRM/BIBFRAME RDF Quads)"]
        BLOBS["blobs/ab/&lt;sha256&gt;.zst\n(Raw · Clean HTML · Plain Text · Segments · TEI)"]
        EXP["Apache Parquet & Map Exports\nworks · manifestations · embeddings\nannotations/ (Parquet tokens & entities)\nmaps/map_&lt;slug&gt;.json.zst"]
    end

    subgraph S6["6. Serving, API & Researcher Interfaces"]
        SRV["corpus-server (Axum + Askama + HTMX)\nREST /api/v1/* · OpenAPI 3.1 · JSON-LD\nSandboxed SPARQL · Interactive Literary Maps\nORCID/GitHub Researcher Keys"]
        CLI["corpus-cli & nu_plugin_corpusdb\nLocal Queries · Mirroring · Atomic Publish"]
        OPS["NixOS + Caddy + Anubis PoW + CrowdSec\nZero-Downtime SIGHUP Reload · deploy-rs"]
    end

    PG & TEI & NEW --> LIC --> SEG --> HASH --> WEMI --> ENR
    ENR --> SQL & OXI & BLOBS
    BLOBS & SQL --> SPACY & EMB & STYLO
    SPACY & EMB & STYLO --> EXP
    SQL & OXI & BLOBS & EXP --> SRV & CLI
    SRV --> OPS
```

---

## Core Pipeline Capabilities

### 1. Multi-Source Ingestion & Structural Segmentation (`crates/corpus-ingest`)
- **65 integrated sources**: Project Gutenberg plus TEI P5 editions from DraCor (18 drama corpora), COST ELTeC (European 19th-century novels), ECCO-TCP & Evans-TCP, Perseus & First1KGreek, Victorian Women Writers Project (VWWP), Wright American Fiction, Indiana Authors, Open Editions, Walt Whitman Archive, Chawton House *Novels Online*, and English Wikisource literature.
- **Paratext separated, never deleted**: Strips legal boilerplate while isolating prefaces, title pages, dedications, tables of contents, epilogues, and appendices into `frontmatter` and `backmatter`, keeping `bodymatter` clean for quantitative text analysis.
- **Hierarchical structure**: Preserves verse stanzas/lines, dramatic speeches/stage directions, print page anchors, and hierarchical headings (`Act 1, Scene 2`; `Part I, Chapter 1`).

### 2. WEMI Deduplication & Work Merging
- Modeled on **IFLA LRM / BIBFRAME WEMI** (*Work → Expression → Manifestation*), preventing double-counting when the same literary work appears across Project Gutenberg, DraCor, ELTeC, Wikisource, and Chawton House.
- A **4-tier `WorkAligner`** merges matching manifestations under one canonical Work via: (1) Wikidata QID, (2) normalized author + title, (3) 64-hash MinHash LSH text similarity, and (4) unique-title alignment — automatically promoting `gold_tei` and complete editions over split volumes.
- High-similarity neural embeddings (`tools/audit_embedding_duplicates.py` & `tools/merge_embedding_duplicates.py`) add a **5th deduplication tier** across all 63,317 embedded works (~2B pairs scanned in 27s): combining `Qwen3` cosine similarity (`≥ 0.97–0.985`) with 64-hash MinHash Jaccard, word-count ratio, and title/author guardrails catches transatlantic UK/US re-titled editions, revised proofreadings, and cross-language translations (e.g., *Æneid*, *Arabian Nights*) while rejecting multi-volume siblings and anthology containment. Full methodology and empirical results are documented in [`docs/deduplication-and-work-merging.md`](docs/deduplication-and-work-merging.md).

### 3. Provenance-Tracked Metadata Enrichment & Classification
- Reconciles original publication dates, author birth/death/gender/nationality, genres, settings, and authority IDs across **Wikidata**, **Open Library**, **Wikipedia author bibliographies & infoboxes**, **Early Novels Database (UPenn/Swarthmore)**, **At the Circulating Library (v14.0)**, **Oxford LLDS OAI-PMH**, and **frontmatter copyright strings** — recording exact `pub_year_source` provenance per work.
- **Lexical & stylometric Fiction Classifier (`tools/classify_fiction.py`)**: To prevent literary criticism, biographies, and reference books from leaking into novel subcorpora (e.g., via `Fiction -- History and criticism` LCSH tags), an author-grouped 5-fold cross-validated L2-regularized logistic regression scores 55,866 English works (≥ 5,000 words) from three interior bodymatter slices using 3,000 L2-normalized log-TF-IDF non-proper-noun words plus 12 structural features (quotation & dialogue-verb density, 1st/2nd/3rd-person pronoun rates, `?`/`!` density, digit & citation-bracket density, mean word length, short-paragraph fraction, line-break density, and ALL-CAPS speaker lines). It writes `fiction_prob` and conservative `ml_form` tags (`nonfiction` when not explicitly verified as `form`/`genre = 'novel'` and `fiction_prob < 0.03`, or `< 0.25` for non-literary LCC classes).

### 4. Full-Pipeline SpaCy Linguistic Annotations (`tools/annotate_spacy.py`, `tools/annotate_spacy_sources.py`)
- Runs reproducible full-pipeline **SpaCy** (`en_core_web_lg` via `nix develop .#nlp`: `tok2vec`, `tagger`, `parser`, `attribute_ruler`, `lemmatizer`, `ner`) over English literary works.
- Stores versioned, content-addressed **Apache Parquet token tables** (`annotations/blobs/<sha>.parquet`) preserving exact `segment_idx`, `division`, byte-exact character offsets (`char_start`, `char_end`), surface token, `lemma`, UPOS (`pos`), Penn Treebank `tag`, morphological features (`morph`), chunk-safe relative dependency head (`head_offset`) & `dep` label, and NER IOB/entity tags, plus materialized corpus-wide Named Entity tables (`annotations/exports/`).
- Currently covers **15,660+ works** (**1.60 billion tokens**, **56.9 million named entities**), queryable directly through the REST API without local NLP setup:
  - `GET /api/v1/works/{work_id}/annotations` (public metadata summary) and `?format=conllu|parquet|json` (with researcher API key)
  - `GET /api/v1/works/{work_id}/conllu` (standard Universal Dependencies CoNLL-U with `NER=...`, `StartChar`/`EndChar`, and optional `?division=bodymatter` & `?segment_idx=N` chapter filters)
  - `GET /api/v1/works/{work_id}/entities` (Named Entity spans in JSON or CSV, filterable by `?label=PERSON`, `?division=...`, `?segment_idx=...`)
  - Work-level best-edition shortcuts (`/api/v1/works/{work_id}/best`, `/text`, `/html`, `/chapters`, `/tei`) automatically resolve each Work's highest-ranked manifestation (`gold_tei` / complete edition).

### 5. Long-Context Neural Embeddings, Stylometry & Interactive Literary Maps (`tools/embed_corpus.py`, `tools/stylometry/`, `tools/rebuild_subcorpus_maps.py`)
- Embeds bodymatter-only chunks across **63,317+ canonical works** using **`Qwen/Qwen3-Embedding-0.6B`** (1024-dim float16 Parquet export + compact 256-dim int8 `CDBE v1` binary index for sub-millisecond k-NN semantic neighbor queries in `corpus-server`).
- Computes dedicated **UMAP** (local clusters) and **PaCMAP** (global structure) 2D projections (`maps/map_<slug>.json.zst`) for every featured subcorpus (`all-works`, `english-novels`, `british-novels`, `women-novelists`, `harvard-classics`, `gothic-and-scifi`, `detective-mystery`, and `shakespeare`).
- **SpaCy-Native Stylometry & Cosine / Würzburg Delta (`tools/stylometry/`)**: Verified to machine precision (`< 1e-14`) against R `stylo 0.7.71` (`nix develop .#stylo`), extracts POS-disambiguated MFW profiles across **15,286 works and 364,445 chapters** (`stylo_index_en.bin` `CDSM v1` index) to power live **Stylistic Neighbors** (`/api/v1/works/{id}/similar?space=stylometric`) alongside semantic neighbors. Empirical findings on *No Thoroughfare*, narrative-time U-shaped stylistic drift, and embedding vs. stylometry residualization (Levchenko 2026) are documented in [`docs/stylometry-findings.md`](docs/stylometry-findings.md).

---

## Crate & Tool Layout

- **`crates/corpus-core`**: Strongly-typed LRM/BIBFRAME WEMI domain model, Oxigraph (RocksDB) RDF quad store, pooled SQLite + FTS5 BM25/KWIC index (`index.sqlite` + companion `meta.sqlite`), content-addressed zstd blob store, compact `CDBE` embedding index, Apache Parquet & N-Quads exporters, declarative/curated subcorpora, and SHA-256 snapshot verifier.
- **`crates/corpus-ingest`**: Pluggable `CorpusAdapter` trait, Project Gutenberg mirror & RDF/XML parser, universal TEI P5 XML parser with strict license gate & hierarchical Act/Scene segmentation, 4-tier `WorkAligner`, 64-hash MinHash shingling, offline Wikidata & Open Library enrichers, and atomic snapshot builder.
- **`crates/corpus-server`**: Axum `/api/v1/*` REST API with `utoipa` OpenAPI 3.1 + Scalar `/docs`, Schema.org JSON-LD negotiation, sandboxed `/api/v1/sparql` (blocks updates & `SERVICE`, clamps `LIMIT <= 5000`, 8s timeout), ORCID + GitHub OAuth2 with non-LLM research pledge & daily download budgets (`state/auth.sqlite`), zero-downtime `SIGHUP` snapshot reload (`ArcSwap`), and Askama + HTMX Web UI.
- **`crates/corpus-cli`** (`corpus-db`): Standalone CLI for mirroring, building, incremental `ingest-tei`, `refresh-exports`, verifying, publishing, serving, querying (JSON/NDJSON), and managing API keys.
- **`crates/nu_plugin_corpusdb`**: Optional Nushell plugin (`nu-plugin 0.117`) returning native structured tables (`corpus works`, `corpus search`, `corpus chapters`).
- **`tools/`**: Python enrichment, TEI mirroring (Chawton House, English Wikisource), SpaCy annotation, fiction classification, neural embedding, subcorpus map projection, and embedding duplicate auditing scripts.
- **`nix/`**: Reusable NixOS module (`module.nix`), VPS config (`host.nix` with Caddy, Anubis PoW for HTML routes, CrowdSec, `agenix`), `disko.nix`, automated NixOS VM test (`vm-test.nix`), and CI/`deploy-rs` setup.

---

## Quick Start (Local Development)

```bash
# Enter Rust + infrastructure Nix devShell
nix develop

# Enter reproducible Python NLP devShell (SpaCy en_core_web_lg, PyArrow, zstandard, DuckDB)
nix develop .#nlp

# Run formatting, Clippy, and all unit + integration tests (offline fixtures)
cargo fmt --all -- --check
cargo clippy --workspace --all-targets -- -D warnings
cargo test --workspace

# Build a local snapshot from the checked-in offline fixtures
cargo run -p corpus-cli -- build \
  --source-dir fixtures/pg \
  --output-dir ./releases/dev-001 \
  --snapshot-id dev-001 \
  --wikidata fixtures/enrichment/wikidata_sample.ndjson \
  --openlibrary fixtures/enrichment/openlibrary_works_sample.tsv.gz

# Query in Nushell
cargo run -p corpus-cli -- query --snapshot-dir ./releases/dev-001 --lcc PR | from json | get items

# Run the server locally (with dev mock login enabled)
cargo run -p corpus-cli -- serve \
  --snapshot-dir ./releases/dev-001 \
  --auth-db ./state/auth.sqlite \
  --dev-auth
```

## Production Snapshot Workflow

```bash
# 1. Mirror Project Gutenberg HTML5 + RDF + TXT fallback locally
corpus-db mirror --dest /data/pg-mirror

# 2. Build & self-verify an immutable snapshot locally
corpus-db build \
  --source-dir /data/pg-mirror \
  --output-dir /data/releases/2026-12-12-pg-v3 \
  --wikidata /data/wikidata-pg.ndjson.gz \
  --openlibrary /data/ol_dump_works_latest.txt.gz

# 3. Incrementally ingest additional TEI P5 archives (4-tier WorkAligner dedup)
corpus-db ingest-tei \
  --snapshot-dir /data/releases/2026-12-12-pg-v3 \
  --manifest corpora/tei-mirror/wikisource-literature/manifest.json \
  --meta-only --meta-db /data/releases/2026-12-12-pg-v3/meta.sqlite

# 4. Run full-pipeline SpaCy annotations & embeddings / maps
nix develop .#nlp --command python3 tools/annotate_spacy.py \
  --snapshot-dir /data/releases/2026-12-12-pg-v3 \
  --subcorpus subcorpora/english-novels.json --workers 6

# 5. Upload, verify remotely, atomically flip `releases/current`, and reload
corpus-db publish \
  --snapshot-dir /data/releases/2026-12-12-pg-v3 \
  --host jon@corpus-db.org
```

## NixOS Deployment & Secrets

1. Configure encrypted OAuth & session secrets in `nix/secrets/` using `agenix` (see [`nix/secrets/README.md`](nix/secrets/README.md)).
2. Run full verification including the NixOS VM test:
   ```bash
   nix flake check
   ```
3. Deploy with automatic magic rollback via `deploy-rs`:
   ```bash
   nix run github:serokell/deploy-rs -- .#corpus-db
   ```
