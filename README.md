# Corpus-DB v2

Open literary corpus database, offline ETL pipeline, REST + sandboxed SPARQL API, Web UI, and NixOS deployment stack — written in pure Rust and packaged as a Nix Flake.

> **Branch note:** This `v2` branch contains the Rust + Nix Flake rewrite while leaving v1 (`master`, `nixos`) untouched.

## Architecture Overview

- **`crates/corpus-core`**: Strongly-typed LRM/BIBFRAME WEMI domain model, Oxigraph (RocksDB) RDF quad store, pooled SQLite + FTS5 BM25/KWIC index, content-addressed zstd blob store (`blobs/ab/<sha256>.zst`), Apache Parquet & N-Quads exporters, and SHA-256 snapshot verifier.
- **`crates/corpus-ingest`**: Pluggable `CorpusAdapter` trait, Project Gutenberg `rsync` mirror runner, PG RDF/XML parser with strict US Public Domain filtering, tiered HTML5/legacy-HTML/plain-text boilerplate stripper & structural segmenter (separating `frontmatter`/`backmatter` paratext from `bodymatter`, preserving verse and print page anchors), 64-hash MinHash shingling, offline Wikidata & Open Library enrichers, and atomic snapshot builder.
- **`crates/corpus-server`**: Axum `/api/v1/*` REST API with `utoipa` OpenAPI 3.1 + Scalar `/docs`, Schema.org JSON-LD negotiation, sandboxed `/api/v1/sparql` (blocks updates & `SERVICE`, clamps `LIMIT <= 5000`, 8s timeout), ORCID + GitHub OAuth2 with non-LLM research pledge & daily full-text download budgets (`state/auth.sqlite`), zero-downtime `SIGHUP` snapshot reload (`ArcSwap`), and Askama + HTMX Web UI.
- **`crates/corpus-cli`** (`corpus-db`): Standalone CLI for mirroring, building, verifying, publishing (`rsync` + atomic symlink swap), serving, querying (JSON/NDJSON), and managing API keys.
- **`crates/nu_plugin_corpusdb`**: Optional Nushell plugin (`nu-plugin 0.117`) providing native structured tables (`corpus works`, `corpus search`, `corpus chapters`).
- **`nix/`**: Reusable NixOS module (`module.nix`), portable VPS config (`host.nix` with Caddy, Anubis PoW for HTML routes, CrowdSec, `agenix`), `disko.nix`, automated NixOS VM test (`vm-test.nix`), and GitHub Actions CI + `deploy-rs` workflow.

## Quick Start (Local Development)

```bash
# Enter Nix devShell (Rust, cargo-nextest, sqlite, duckdb, nushell, caddy, anubis, crowdsec)
nix develop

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
  --output-dir /data/releases/2026-12-11T000000Z \
  --wikidata /data/wikidata-pg.ndjson.gz \
  --openlibrary /data/ol_dump_works_latest.txt.gz

# 3. Upload, verify remotely, atomically flip `releases/current`, and SIGHUP-reload
corpus-db publish \
  --snapshot-dir /data/releases/2026-12-11T000000Z \
  --host jon@corpus-db.org
```

## NixOS Deployment & Secrets

1. Configure encrypted OAuth & session secrets in `nix/secrets/` using `agenix` (see [`nix/secrets/README.md`](nix/secrets/README.md)).
2. Run full verification including the NixOS VM test:
   ```bash
   nix flake check
   ```
3. Deploy with automatic magic rollback via `deploy-rs` (or push to `v2`/`main` to deploy from GitHub Actions):
   ```bash
   nix run github:serokell/deploy-rs -- .#corpus-db
   ```
