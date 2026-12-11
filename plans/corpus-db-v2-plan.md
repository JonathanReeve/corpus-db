# Corpus-DB v2 Implementation Plan

> [!IMPORTANT]
> **Locked-In Decisions:**
> - **Stack:** Pure Rust Cargo workspace + Nix Flake + NixOS (`4–8 GB RAM`, `100–200 GB disk` VPS)
> - **v2.0 Corpus Scope:** Project Gutenberg (US Public Domain only, HTML5 + plain-text fallback + RDF catalog, enriched with Wikidata & Open Library), built on a pluggable multi-corpus architecture ready for Phase 2+ additions (Standard Ebooks, TCP/EarlyPrint, DraCor, ELTeC, Wright, OTA, Wikisource, and `CC BY-NC` corpora like Folger/DocSouth).
> - **API & Auth:** Clean greenfield `/api/v1/...` (no v1 backwards compatibility required) + sandboxed `/api/v1/sparql`, gated by self-service **ORCID & GitHub OAuth2** API keys with daily full-text download budgets.
> - **Git & Production:** Leave v1 (`master`, `nixos`, and local `corpora/`) untouched; develop v2 on a dedicated **`v2` branch**.
> - **Secrets, Cache & Deploy:** **`agenix`** (encrypting secrets with existing SSH keys), **Cachix** binary cache, and **GitHub Actions → `nix flake check` → Cachix → `deploy-rs`**.
> - **Data Snapshot Workflow:** Build immutable 75k-book snapshots (`releases/<timestamp>/`) locally (or on a temporary builder), `rsync` to the VPS, verify checksums, and atomically flip the `current` symlink + reload `corpus-server`.

---

## 1. Repository & Workspace Layout (`v2` branch)

To leave `master`, `nixos`, and untracked local experiments in [`corpora/`](file:///home/jon/Programaroj/corpus-db/corpora) completely undisturbed, v2 will live on a new `v2` branch with the following layout:

```text
corpus-db/
├── flake.nix                    # Rust toolchain (crane), devShell, checks, NixOS config, deploy-rs
├── flake.lock
├── Cargo.toml                   # Cargo workspace root
├── crates/
│   ├── corpus-core/             # Shared domain types, WEMI RDF schema, license/quality enums, blob/SQLite/Oxigraph readers
│   ├── corpus-ingest/           # Pluggable CorpusAdapter trait, PG rsync/RDF/HTML5 ingester, segmenter, Wikidata/OL enricher, snapshot builder
│   ├── corpus-server/           # Axum REST API, sandboxed SPARQL, ORCID/GitHub OAuth, quotas, HTMX Web UI, OpenAPI 3.1
│   ├── corpus-cli/              # Standalone CLI (`corpus-db ingest|build|query|serve`), JSON/NDJSON/Parquet output
│   └── nu_plugin_corpusdb/      # Optional thin `nu-plugin` streaming PipelineData wrapper (built against flake's pinned nushell)
├── nix/
│   ├── module.nix               # Reusable NixOS module (`services.corpus-db`)
│   ├── host.nix                 # Portable VPS NixOS config (Caddy, CrowdSec, Anubis, agenix, firewall, systemd)
│   ├── secrets/                 # Encrypted `.age` files (ORCID/GitHub OAuth, cookie signing key, CrowdSec bouncer)
│   ├── disko.nix                # Declarative partitioning for fresh Vultr/Hetzner installs (`nixos-anywhere`)
│   └── vm-test.nix              # Automated NixOS VM integration test (boots Caddy + Anubis + corpus-server)
├── migrations/
│   ├── corpus_index.sql         # Read-only corpus metadata + FTS5 schema (part of immutable snapshot)
│   └── auth_state.sql           # Stateful users, OAuth identities, API keys, daily download ledger
├── fixtures/                    # Checked-in sample PG RDF/HTML5/plain-text books (for deterministic offline CI tests)
└── .github/workflows/
    └── ci-deploy.yml            # `nix flake check` -> binary cache -> `deploy-rs` on main/v2 push
```

---

## 2. Data Model & Snapshot Architecture

### A. Separation of Immutable Corpus Data vs. Mutable Server State
Keeping corpus data 100% read-only makes blue/green updates atomic and prevents ETL runs from ever locking or corrupting live user state:

```text
/var/lib/corpus-db/
├── state/
│   └── auth.sqlite              # Mutable SQLite (WAL): users, ORCID/GitHub tokens, hashed API keys, daily usage counters
└── releases/
    ├── 2026-11-25T000000Z/       # Immutable self-contained snapshot
    │   ├── manifest.json        # Build metadata, counts, corpus versions, checksums
    │   ├── oxigraph/            # RocksDB WEMI RDF quad store (read-only at runtime)
    │   ├── index.sqlite         # Denormalized metadata + FTS5 BM25 index (read-only at runtime)
    │   ├── blobs/               # Content-addressed zstd blobs (`sha256[0..2]/sha256.zst`): raw HTML/TEI, clean HTML5, plain text, segments JSON
    │   └── exports/             # Static bulk downloads: `works.parquet`, `manifestations.parquet`, `graph.nq.zst`
    └── current -> 2026-11-25T000000Z/   # Atomically flipped symlink + SIGHUP/reload
```

### B. Canonical WEMI RDF Schema (`corpus-core`)
Stored as RDF Quads in Oxigraph with per-source named graphs (`<urn:corpus:gutenberg>`, `<urn:corpus:wikidata>`, `<urn:corpus:openlibrary>`, `<urn:corpus:canonical>`):
- **`cdb:Work` (`bf:Work`)**: Canonical literary work (title, original publication year, Wikidata QID, VIAF/LCNAF links, LCSH/LCC subjects, settings, genres).
- **`cdb:Expression` (`lrm:Expression`)**: Language (`RFC 5646`), translator, spelling variant.
- **`cdb:Manifestation` (`bf:Instance`)**: Source-specific edition (e.g., `pg:1342`), source provenance, **SPDX/CC License URI** (e.g., `CC0-1.0`, `LicenseRef-US-Public-Domain`, `CC-BY-4.0`, `CC-BY-NC-4.0`), markup format, **quality tier** (`gold_tei`, `gold_se_xhtml`, `dp_html5`, `legacy_pg_html`, `plain_text`), word/char/chapter counts.
- **`cdb:Representation`**: Pointer to each stored artifact (`raw`, `clean_html`, `plain_text`, `segments_json`) with SHA-256, MIME type, and byte length.

### C. Pluggable `CorpusAdapter` Trait (Built for Phase 2+ Expansion)
Every corpus implements a uniform Rust trait in `corpus-ingest`:
- `fn source_id(&self) -> &'static str` (e.g. `"gutenberg"`, later `"standardebooks"`, `"eebo-tcp"`, `"wikisource"`)
- `fn discover(&self, source_dir: &Path) -> Result<impl Iterator<Item = RawRecord>>`
- `fn parse_metadata(&self, raw: &RawRecord) -> Result<SourceGraph>` (emits RDF quads + license + US-PD eligibility flag)
- `fn extract_representations(&self, raw: &RawRecord) -> Result<ExtractedText>` (raw source + clean semantic HTML5 + clean plain text + structured chapter/section JSON + quality tier)

---

## 3. Greenfield API Surface (`/api/v1/...`)

| Route | Auth Tier | Purpose |
|---|---|---|
| `GET /api/v1/health` | Public | Liveness + active snapshot ID & counts (used by `deploy-rs` health check) |
| `GET /api/v1/works` | Public (rate-limited) | Filter/search works (`author`, `title`, `lcc`, `lcsh`, `lang`, `year_min`, `year_max`, `genre`, `setting`, `license`, `quality`, `source`, cursor pagination) |
| `GET /api/v1/works/{work_id}` | Public | Full Work metadata + ranked list of Manifestations + JSON-LD (`Accept: application/ld+json`) |
| `GET /api/v1/manifestations/{id}` | Public | Full provenance, license, stats, and chapter ToC (no full text) |
| `GET /api/v1/search?q=...` | Public (rate-limited) | FTS5 BM25 search returning KWIC concordance snippets + work IDs |
| `GET /api/v1/facets/{field}` | Public | Aggregated counts for `subjects`, `lcc`, `languages`, `genres`, `sources`, `licenses` |
| `GET /api/v1/manifestations/{id}/text` | **API Key (budgeted)** | Clean plain text (`text/plain; charset=utf-8`), decrements daily download budget |
| `GET /api/v1/manifestations/{id}/html` | **API Key (budgeted)** | Normalized semantic HTML5 (PG legal boilerplate stripped, literary paratext tagged) |
| `GET /api/v1/manifestations/{id}/chapters` | **API Key (budgeted)** | JSON array of chapters/sections (or single chapter `/chapters/{idx}`) |
| `GET /api/v1/manifestations/{id}/tei` | **API Key (budgeted)** | Original TEI P5 XML (for TCP/DraCor/ELTeC/OTA sources in Phase 2+) |
| `POST /api/v1/sparql` | **API Key (sandboxed)** | Read-only SPARQL 1.1/1.2 against Oxigraph: 8s timeout, auto-enforced `LIMIT <= 5000`, `SERVICE` disabled |
| `GET /api/v1/exports` | **API Key** | Signed/authenticated downloads of `works.parquet`, `manifestations.parquet`, `graph.nq.zst` |
| `GET /api/v1/openapi.json` & `/docs` | Public | Auto-generated OpenAPI 3.1 spec + interactive Scalar API explorer |

**Anti-LLM-Scraping Budget Model:**
- **Anonymous:** Metadata browsing & short KWIC snippets (e.g., 60 req/min per IP); zero unauthenticated full-text access.
- **ORCID / GitHub Authenticated Key:** Free self-service key after clicking a short non-LLM-training research pledge. Default quota: e.g., **120 req/min** and **1,000 full-text downloads / 24h** (configurable per-user in `auth.sqlite` so you can bump trusted scholars/workshops or revoke abusive keys instantly).

---

## 4. Phased Implementation Roadmap

### Phase 0 — Flake, Cargo Workspace & Fixture Foundation
- Create branch `v2` (leaving `master` and `nixos` untouched).
- Author `flake.nix` using `crane` + `nixpkgs` (Rust toolchain, `sqlite`, `oxigraph` build deps, `cargo-nextest`, `nushell`, `caddy`, `anubis`, `crowdsec`).
- Scaffold workspace crates (`corpus-core`, `corpus-ingest`, `corpus-server`, `corpus-cli`).
- Curate ~10–15 diverse offline fixture books in `fixtures/` (mixing modern DP HTML5, older `<pre>` PG HTML, plain text, poetry, drama, multi-volume works—sourcing from your local `corpora/` or PG mirror—plus small RDF/XML samples) so every parser, segmenter, and API test runs offline in CI without hitting `gutenberg.org`.
- **Verification:** `nix flake check` builds all crates and passes baseline tests.

### Phase 1 — Core Domain, WEMI RDF & Storage Layer (`corpus-core`)
- Define strongly-typed Rust structs/enums (`Work`, `Expression`, `Manifestation`, `Segment`, `License`, `QualityTier`, `ApiError`—zero `.unwrap()`/`panic!` on user input).
- Implement **Oxigraph (RocksDB)** read/write wrapper using `Store::bulk_loader()` for ingestion and read-only `Store::open_read_only()` for serving.
- Implement **SQLite + FTS5** schema (`migrations/corpus_index.sql`), connection pool (`r2d2`/`sqlx`), and typed query builders (including safe FTS5 query sanitization so malformed queries return HTTP `400`, never crash!).
- Implement **content-addressed zstd blob store** (`blobs/ab/<sha256>.zst`) with streaming compression/decompression.
- Implement **Apache Parquet & N-Quads** snapshot exporters.
- **Verification:** Round-trip unit/property tests writing fixture records → Oxigraph + SQLite FTS5 + zstd blobs + Parquet → verifying deterministic reads and clean 404/400 handling.

### Phase 2 — Project Gutenberg Ingester, HTML5 Segmenter & Enrichment (`corpus-ingest`)
- **Mirror runner:** Configurable `rsync` wrapper targeting `aleph.gutenberg.org::gutenberg-epub` (plus mirror fallback list & local directory mode while PG is down) pulling RDF + HTML5 + plain-text fallback.
- **PG RDF parser:** Stream `pg*.rdf` files via `oxrdfxml` into `<urn:corpus:gutenberg>` and map to canonical WEMI (`Work`/`Expression`/`Manifestation`), strictly filtering to US Public Domain rights.
- **HTML5 Boilerplate Stripper & Structural Segmenter (`html5ever` + `scraper`):**
  - Strip PG legal boilerplate (`#pg-header`, `#pg-footer`, `.pg-boilerplate`, `*** START/END OF ... ***`).
  - Tag & preserve literary paratext (`frontmatter`/`backmatter`: prefaces, dedications, ToC, footnotes) separately from `bodymatter`.
  - Extract chapters/sections via ToC `#id` targets, `<div class="chapter">`, `<h1>`–`<h3>`, `<hr>` scene breaks, and preserve verse (`<div class="poem">`, `<div class="stanza">`, `<br>`) and original print page anchors (`x-ebookmaker-pageno`).
  - Plain-text fallback cleaner + regex/layout chapter heuristic (Chapter Captor-inspired) for older `<pre>`-only PG texts.
  - Compute per-manifestation quality tier, word count, chapter count, and MinHash signature (ready for Phase 2+ cross-corpus dedup).
- **Offline Metadata Enrichment:**
  - Ingest **Wikidata** SPARQL/dump (`P2034` PG ID → `P577` pub year, `P136` genre, `P840` setting, `P674` characters, author gender/nationality).
  - Ingest **Open Library** works dump (`ol_dump_works_latest.txt.gz` — streaming zstd/gzip JSONL) for first publish dates, subject places/times, and LCCs.
- **Atomic Snapshot Builder (`corpus-db build`):** Generates a complete `releases/<timestamp>/` directory, runs built-in integrity checks, and outputs `manifest.json`.
- **Verification:** Snapshot tests across all fixture books verifying clean HTML5, stripped legal headers, preserved paratext/poems, accurate chapter counts, and enrichment joins; benchmark ingestion throughput & peak RAM on a 1,000-book subset (target: well under 4 GB RAM).

### Phase 3 — Axum REST API, Sandboxed SPARQL & Auth/Quotas (`corpus-server`)
- Build `axum` server reading from `releases/current/` with `SIGHUP`/atomic snapshot reload support and structured `tracing` JSON logs.
- Implement all `/api/v1/...` routes + `utoipa` OpenAPI 3.1 generation + Scalar UI.
- Implement **sandboxed SPARQL** (`/api/v1/sparql`) with AST inspection (`spargebra`) to block `SERVICE`/updates, inject `LIMIT` cap, and run query execution on a bounded blocking pool with strict timeout.
- Implement **ORCID + GitHub OAuth2** login flow, Argon2/SHA-256 hashed API key issuance/rotation/revocation in `state/auth.sqlite`, `tower-governor` per-IP & per-key rate limiting, and atomic daily full-text download budget enforcement (returning standard `429 Too Many Requests` + `X-RateLimit-*` / `X-Daily-Budget-Remaining` headers).
- **Verification:** Full `axum` integration test suite covering: missing work/manifestation (`404` JSON, zero panics), malformed FTS/SPARQL queries (`400`), unauthenticated full-text rejection (`401`), OAuth mock → API key issuance → daily budget exhaustion (`429`), and concurrent load stress test.

### Phase 4 — Modern Web UI & Documentation
- Server-rendered `askama` templates + **HTMX** + clean, lightweight CSS (readable scholarly typography, dark/light mode, zero heavy SPA framework):
  - **Home & Corpus Overview:** Live snapshot stats, corpus coverage, citation guide, non-LLM research policy.
  - **Interactive Subcorpus Builder:** Faceted filter UI (author, LCC, LCSH, decade, language, quality tier, license) with live HTMX result preview and copy-paste **Python (`requests`/`duckdb`), R (`httr2`), Nushell, and `curl`** snippets.
  - **Work & Chapter Inspector:** Provenance table (PG + Wikidata + Open Library), license badge, chapter navigator, clean HTML vs. plain-text toggle.
  - **Curated SPARQL Playground:** Pre-loaded DH example queries (e.g., `PR-ENG`, novels set in London, character queries) runnable with an API key.
  - **Researcher Portal (`/account`):** ORCID/GitHub sign-in, research pledge, API key management, daily download quota meter.
- **Verification:** Automated HTML response & HTMX endpoint tests + manual visual/accessibility walkthrough.

### Phase 5 — CLI & Optional Nushell Plugin (`corpus-cli` + `nu_plugin_corpusdb`)
- Polish `corpus-cli` for both server ops (`ingest`, `enrich`, `build`, `verify`, `keys grant/revoke`) and local/remote corpus querying (`query`, `chapters`, `export`) outputting JSON/NDJSON/Parquet.
- Build optional `nu_plugin_corpusdb` crate using `nu-plugin` (`PluginCommand` streaming `PipelineData`) pinned in `flake.nix` to `pkgs.nushell`, enabling native pipelines like:
  ```nu
  corpus works --lcc PR --year 1850..1899 | where word_count > 50000 | first 20
  ```
- **Verification:** CLI integration tests + Nushell plugin smoke test inside `nix develop`.

### Phase 6 — Portable NixOS Configuration, Security Stack & GitHub Actions CI/CD
- Author reusable NixOS module (`nix/module.nix`) running `corpus-server` with `Type = "simple"`, `Restart = "on-failure"`, `DynamicUser = true`, `StateDirectory = "corpus-db"`, `MemoryMax = "3G"`, `ProtectSystem = "strict"`.
- Author `nix/host.nix` + `nix/disko.nix`:
  - **Caddy** reverse proxy: auto-TLS, structured JSON logs to `/var/log/caddy/access.log` (with `logrotate`), instant `404` on `.php`/WordPress probes, `TDM-Reservation: 1` header, routing `/` → **Anubis** (`services.anubis` over UNIX socket) → `corpus-server`, and `/api/v1/*` directly → `corpus-server`.
  - **CrowdSec** (`services.crowdsec` + Caddy bouncer) blocking scanner/AI-bot IPs + SSH protection.
  - **Secrets** via **`agenix`** (encrypting ORCID/GitHub OAuth client secrets, session signing key, and CrowdSec bouncer key using your SSH key + the VPS SSH host key—safe to commit to GitHub and never exposed in the world-readable `/nix/store`).
  - **Snapshot Sync & Atomic Swap:** Helper command (`corpus-db publish --host <vps>`) that `rsync`s a locally built `releases/<timestamp>/` snapshot to `/var/lib/corpus-db/releases/`, verifies `manifest.json` checksums on the remote host, atomically swaps the `current` symlink, and triggers a zero-downtime `corpus-server` reload (with one-command rollback to the previous snapshot).
- Author `nix/vm-test.nix` (NixOS VM integration test booting the full Caddy + Anubis + `corpus-server` stack and testing real HTTP requests).
- Author `.github/workflows/ci-deploy.yml`:
  1. Run `nix flake check` (all Rust tests, fixture tests, API tests, NixOS VM test).
  2. Push built closure to your **Cachix** binary cache.
  3. On merge to `v2` (or `main` post-cutover), run **`deploy-rs`** to target VPS with **automatic magic rollback** if health checks or SSH fail.
- **Verification:** `nix build .#checks.x86_64-linux.vm-test` passes locally and in GitHub Actions; dry-run `deploy-rs` against target VPS.

### Phase 7 — Post-Launch Expansion (Adding More Corpora)
Once v2.0 (Project Gutenberg + Wikidata + Open Library) is live and battle-tested, add new `CorpusAdapter` implementations incrementally without changing the API or storage architecture:
1. **Standard Ebooks** (`CC0`, hand-typeset XHTML5 — automatically upgrades overlapping PG editions via PG URLs + MinHash verification).
2. **DraCor** & **ELTeC** (TEI P5 drama & European novels).
3. **TCP (EEBO Phase I / ECCO / Evans)** + **EarlyPrint** (bulk TEI P5 zips + standardized spelling layer).
4. **Wright American Fiction**, **OTA (CLARIN-UK LLDS)**, **Perseus/OGL**, **Wikisource**, and **CC BY-NC** collections (**Folger Shakespeare**, **DocSouth**).

---

## 5. Status & Next Steps

All architectural and operational decisions are now locked into this plan:
- **Code & NixOS:** Pure Rust workspace + Nix Flake on branch `v2`, **`agenix`** secrets, **Cachix** binary cache, GitHub Actions + **`deploy-rs`**.
- **Data Pipeline:** Local/builder snapshot generation (`Oxigraph` + `SQLite FTS5` + `zstd` blobs + `Parquet`/`N-Quads`) → `rsync` → atomic symlink swap on the 4–8 GB VPS.
- **Status:** **Draft ready for review & revision.** No repository files have been modified yet.
