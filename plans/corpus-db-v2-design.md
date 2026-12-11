# Corpus-DB v2: Research Report & System Architecture Proposal

> [!NOTE]
> This is a **design-phase report** synthesizing: (1) an audit of the existing [`corpus-db`](file:///home/jon/Programaroj/corpus-db) codebase and NixOS setup, (2) your Org-roam research notes (`corpus_db.org`, `project_gutenberg.org`, `corpora.org`, `project_gutenberg_australia.org`), and (3) a 2025–2026 survey of Project Gutenberg tooling, open literary corpora, RDF/storage engines, anti-scraper defenses, and NixOS deployment patterns.

---

## 1. Audit of Current System & Root Causes of Pain Points

Inspecting [`src/Main.hs`](file:///home/jon/Programaroj/corpus-db/src/Main.hs) and [`server/configuration.nix`](file:///home/jon/Programaroj/corpus-db/server/configuration.nix) explains every operational issue you mentioned:

| Current Pain Point | Root Cause Found in Codebase |
|---|---|
| **Whole site crashes on missing book/author** | 1. [`src/Main.hs`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L139) opens a **single global `HDBC-sqlite3` connection** shared across all concurrent Warp threads (HDBC-sqlite3 is not thread-safe).<br>2. Partial `head` calls ([`L84`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L84), [`L90`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L90), [`L160`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L160)), empty `IN ()` queries in [`getFullText`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L104-L109), and uncaught `SqlError` exceptions in [`doConcordance`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L49-L53) kill handlers or corrupt state.<br>3. Because [`systemd.services.corpus-db`](file:///home/jon/Programaroj/corpus-db/server/configuration.nix#L89-L101) was commented out, nothing auto-restarts the server on crash. |
| **Systemd service timed out** | [`server/configuration.nix`](file:///home/jon/Programaroj/corpus-db/server/configuration.nix#L94) set `Type = "forking"` on Scotty, which runs in the foreground and never forks—so systemd waited until timeout. Changing to `Type = "simple"` + `Restart = "on-failure"` fixes supervision immediately. |
| **Logs not written to disk & `fail2ban` inactive** | [`Main.hs`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L183) logs to stdout via `logStdout`, while [`fail2ban`](file:///home/jon/Programaroj/corpus-db/server/configuration.nix#L68-L77) watched `/var/log/wai/requests.log`, which nothing wrote to. Running behind a reverse proxy (Caddy/Nginx) gives structured disk/journald logs, TLS, and clean bot filtering. |
| **Exposed directly on port 80** | [`prod`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L38) binds port 80 directly without HTTPS, connection limits, or reverse-proxy buffering. |
| **Non-reproducible legacy ETL** | Legacy DB (`pg-text-7.db`, 16 GB) relied on defunct GITenberg + ad-hoc Amazon/Goodreads scraping, with float IDs (`9.0`) and `am_*`/`gr_*` columns filtered out at request time ([`L124-L126`](file:///home/jon/Programaroj/corpus-db/src/Main.hs#L124-L126)). |

---

## 2. Modern Project Gutenberg & Literary Text Ecosystem

### A. `github.com/gutenbergtools` & Post-GITenberg Landscape
GITenberg's 60k-repo GitHub mirror is indeed retired, and its engineering/leadership (Eric Hellman / Free Ebook Foundation) merged into PG's official **`gutenbergtools`** stack:
- **[`ebookmaker`](https://github.com/gutenbergtools/ebookmaker)** & **[`ebookconverter`](https://github.com/gutenbergtools/ebookconverter)**: Regenerate HTML5, EPUB3, and Kindle formats from git-backed archival sources.
- **[`libgutenberg`](https://github.com/gutenbergtools/libgutenberg)** & **[`catalog_tools`](https://github.com/gutenbergtools/catalog_tools)**: Generate PG's RDF/XML (`rdf-files.tar.bz2`), MARCXML, and CSV feeds.
- **[`pgberg`](https://github.com/gutenbergtools/pgberg)**: The git/YAML workflow successor to GITenberg.

**Key takeaway for Corpus-DB:** Always prefer **HTML5 (`pg<id>-images.html` / `pg<id>.html`) or EPUB3** over `.txt`! Modern `ebookmaker` + Distributed Proofreaders (DP) HTML5 outputs include:
- Explicit boilerplate containers (`<header>`, `<footer>`, `.pg-boilerplate`, `#pg-start-separator`, `<main>`).
- Structural markup: `<div class="chapter">` / `<section>`, `<h1>`–`<h3>`, `<div class="poem">` / `<div class="stanza">`, `<blockquote>`, `<hr>`.
- Normalized original print page numbers (`<a class="x-ebookmaker-pageno" id="page_42"></a>`)—preserving scholarly page citations without polluting text tokens.

### B. Mirroring PG (Including While Upstream Is Down)
- **Primary strategy (`rsync`):** Use **`aleph.gutenberg.org::gutenberg-epub`** (generated HTML5/EPUB3/RDF cache—much cleaner and smaller than legacy `::gutenberg` used in your old [`scripts/pg-mirror.sh`](file:///home/jon/Programaroj/corpus-db/scripts/pg-mirror.sh)) with `--include="*.html" --include="*.rdf" --exclude="*"`.
- **Fallback mirrors (for when PG is down):** Official mirrors listed in `MIRRORS.ALL` (e.g., Ibiblio, University of Waterloo, XMission), Internet Archive's [`gutenberg`](https://archive.org/details/gutenberg) collection, or **Kiwix ZIM** snapshots (`library.kiwix.org`).

### C. Clever Literary Text Processing & Segmentation Approaches
Survey of modern tools (**Gutendex**, **SPGC/`pgcorpus`**, **`gutenbergpy`**, **BookNLP**, **Standard Ebooks**, plus lessons from 2025–2026 mega-corpora like Harvard's **Institutional Books 1.0** and PleIAs' **Common Corpus / OCRoscope**):

1. **Dual-layer archival preservation:** Never destructively overwrite source text. Store the raw source markup (TEI / HTML5 / EPUB) *and* derived clean representations (normalized XHTML, clean plain text, structural JSON) with explicit provenance.
2. **Distinguish legal boilerplate from literary paratext:** Always strip PG's license header/footer, but **tag and isolate** (do not delete!) prefaces, dedications, epigraphs, tables of contents, footnotes, and appendices—literary scholars frequently study paratext.
3. **Tiered Structural Segmentation Pipeline:**
   - **Tier 1 (TEI P5 XML — TCP, DraCor, ELTeC, Wright, Perseus, OTA):** Parse `<front>`, `<body>`, `<back>`, `<div type="chapter|act|scene">`, `<lg>`/`<l>` (verse), `<sp>`/`<speaker>` (drama) directly.
   - **Tier 2 (Standard Ebooks XHTML5):** Parse `epub:type="frontmatter|bodymatter|backmatter"`, `chapter`, `z3998:poem`, `se:letter`—also doubles as a **gold-standard validation benchmark** for testing our PG parser!
   - **Tier 3 (PG HTML5):** Strip `.pg-boilerplate` / `#pg-header` / `#pg-footer`, then segment via ToC anchor targets (`href="#id"` → exact DOM nodes, as you noticed with `link2HCH0007` in `corpora.org`), `<div class="chapter">`, `<h1>`–`<h3>`, and `<hr>` / `.tb` scene breaks.
   - **Tier 4 (Legacy `<pre>` / plain text fallback):** Hybrid regex + classifier heuristic inspired by **Chapter Captor** (Pethe, Kim & Skiena, EMNLP 2020) for chapters, plus line-length/indentation/stanza-periodicity heuristics to protect embedded verse from prose paragraph unwrapping.
4. **Source Quality Scoring:** Attach a transparent quality tier per manifestation (e.g., `gold_tei`, `gold_se_xhtml`, `dp_html5`, `legacy_pg_html`, `plain_text`) and basic OCR/encoding health metrics so researchers can filter out noisy texts.

---

## 3. Recommended Corpora to Aggregate

### Tier 1 — High Quality, Clean Licenses, Straightforward Programmatic Ingestion

| Corpus | Est. Size | Markup | License | Why Include |
|---|---|---|---|---|
| **Project Gutenberg** | ~75,000+ works | HTML5 / EPUB3 + RDF | US Public Domain | Broadest baseline; filter/tag by LCC, language, and quality tier. |
| **Standard Ebooks** (`github.com/standardebooks`) | ~1,500+ books | Gold semantic XHTML5 + OPF | **CC0 1.0** | Hand-proofread; **upgrades overlapping PG editions** automatically via PG URLs in `content.opf`. |
| **Text Creation Partnership** (EEBO Phase I, ECCO-TCP, Evans-TCP + **EarlyPrint**) | ~107,000 early modern works | **TEI P5 XML** | **CC0 / PD** *(filter out CC BY-NC-SA Phase II unless NC allowed)* | Unmatched 1473–1800 English literature; ingest via bulk zips (not 70k git clones). EarlyPrint adds standardized spelling + lemma/POS layers. |
| **DraCor** (`github.com/dracor-org`) | ~4,000+ plays (19+ langs) | **TEI P5 XML** | **CC0 / CC BY** (per repo) | Gold standard for drama (`<sp>`, `<stage>`, `<listPerson>`, character networks, Wikidata QIDs). |
| **ELTeC** (`github.com/COST-ELTeC`) | ~1,200–1,800+ novels (12+ langs, 1840–1920) | **TEI P5 XML** | **CC BY 4.0** | Scholarly balanced multilingual novel corpus with gender/canon/length metadata. |
| **Wright American Fiction** (`github.com/iulibdcs/tei_text`) | ~3,000 US novels (1851–1875) | **TEI P5 XML** | **CC BY** | High-quality 19th-c. American fiction complementing PG. |
| **Perseus / Open Greek & Latin** (`PerseusDL`, `OpenGreekAndLatin`) | Thousands of Greek & Latin works | **EpiDoc TEI XML** + CTS URNs | **CC BY-SA 4.0** | Canonical classical literature; preserve CC BY-SA attribution metadata. |

### Tier 2 — High Value, Selective Ingestion or License-Gated

- **Oxford Text Archive (OTA):** Prefer the official **CLARIN-UK LLDS** (`llds.ling-phil.ox.ac.uk`) OAI-PMH / TEI P5 feed filtered strictly to open CC/PD licenses (and deduplicated against TCP) over `github.com/mimno/ota` (which is a smaller, older plain-text-only snapshot).
- **Wikisource:** Huge multilingual value for proofread (`Page:`-validated) works and niche periodicals, linked directly to Wikidata QIDs—but requires MediaWiki template/transclusion resolution (`ws-export` or HTML API) and strict `{{PD-US}}` filtering. Good Phase 2 source.
- **PoetryDB** & **`gutenberg-poetry-corpus` (CC0):** Clean line-level verse indexing.
- **Documenting the American South (DocSouth Data)** & **Folger Digital Texts (Shakespeare):** Exceptional TEI corpora (slave narratives, Southern lit, authoritative word-ID Shakespeare), but licensed **CC BY-NC / CC BY-NC-SA**. Include *only* if Corpus-DB remains strictly non-commercial and tags per-manifestation licenses clearly so users can filter `?license=permissive`.

### Tier 3 — Metadata Enrichment Sources (Offline Dumps, Not Full-Text Scraping)
- **Wikidata** (SPARQL / dump): Original publication year (`P577`), literary genre (`P136`), narrative location/setting (`P840`), characters (`P674`), author gender/birth/death/nationality, PG ID (`P2034`), VIAF/LCNAF IDs.
- **Open Library Bulk Dumps** (`ol_dump_works_latest.txt.gz`): First publication dates, subject places/times (e.g., *Ulysses* → Dublin, June 16, 1904), LCC classifications, cross-IDs—zero API rate-limit issues!
- **Post45 Data Collective** & **HTRC Extracted Features**: Link identifiers/metadata (don't ingest raw noisy HathiTrust OCR into a clean literary corpus by default).

### Legal & Jurisdiction Warnings
> [!WARNING]
> - **PG Australia, PG Canada, and Faded Page** (which appear in your local [`corpora/`](file:///home/jon/Programaroj/corpus-db/corpora) folder—including e.g. Virginia Woolf's *The Waves* and Richard Wright's *Black Boy*) include works that entered the public domain under Life+50 rules in AU/CA, **many of which are still under copyright in the US/EU**. If Corpus-DB is hosted in the US/EU, do **not** blanket-ingest these; restrict to verified US public domain works (pre-1931 in 2026) or keep non-US-PD texts strictly local/private.
> - **CELT (UCC)** claims copyright over its TEI markup and uses third-party copyrighted print editions—do **not** mirror/redistribute without written permission.

---

## 4. Recommended System Architecture

```mermaid
flowchart TB
    subgraph Ingestion["Offline ETL Pipeline (Rust CLI + DuckDB)"]
        Sources["Sources: PG rsync/RDF, Standard Ebooks,<br/>TCP/EarlyPrint, DraCor, ELTeC, Wright, OTA"]
        Enrich["Metadata Enrichment:<br/>Wikidata + Open Library Dumps"]
        Seg["Tiered Parser & Segmenter:<br/>TEI / XHTML5 / PG HTML5 -> Clean HTML + TXT + Segments"]
        Dedupe["WEMI Reconciliation:<br/>IDs + VIAF/Wikidata + MinHash Verification"]
        Sources --> Seg
        Sources --> Dedupe
        Enrich --> Dedupe
    end

    subgraph Storage["Immutable Versioned Data Snapshot (/var/lib/corpus-db/releases/N)"]
        Oxi["Oxigraph (RocksDB)<br/>Canonical RDF Quads (LRM/BIBFRAME)"]
        SQL["SQLite + FTS5<br/>Denormalized Metadata & KWIC Search"]
        Files["Content-Addressed zstd Store<br/>Raw TEI/HTML + Clean XHTML + Plain TXT + Segment JSON"]
        Parquet["Static Bulk Exports<br/>Parquet Metadata + N-Quads RDF"]
        Dedupe --> Oxi
        Dedupe --> SQL
        Dedupe --> Parquet
        Seg --> Files
        Seg --> SQL
    end

    subgraph Edge["NixOS Server Edge & Defense"]
        Caddy["Caddy (Auto-TLS, JSON Access Logs, Rate Limits)<br/>+ CrowdSec Bouncer"]
        Anubis["Anubis PoW Proxy<br/>(Browser HTML routes only)"]
        Caddy -->|"/, /docs, /browse"| Anubis
        Caddy -->|"/api/v1/*, /sparql"| App
        Anubis --> App
    end

    subgraph App["Corpus-DB Server (Rust / Axum)"]
        REST["REST API + OpenAPI 3.1<br/>(API Keys via ORCID/GitHub OAuth)"]
        SPARQL["Sandboxed SPARQL Endpoint<br/>(Auth + Timeout + LIMIT)"]
        WebUI["Modern Web UI + Corpus Builder"]
    end

    App --> Oxi
    App --> SQL
    App --> Files
    Caddy -->|"/downloads/*"| Parquet
```

### A. Bibliographic Data Model: Pragmatic LRM / BIBFRAME 2.0 in RDF Quads
Use **Named Graphs** (one graph per upstream source: `<urn:corpus:gutenberg>`, `<urn:corpus:standardebooks>`, `<urn:corpus:dracor>`, etc., plus `<urn:corpus:canonical>`) modeled with an **IFLA LRM / BIBFRAME 2.0 hybrid**:
- **`cdb:Work` (`bf:Work`):** Abstract literary work (*Pride and Prejudice*, *Hamlet*), anchored to Wikidata QID & LCNAF/VIAF.
- **`cdb:Expression` (`lrm:Expression`):** Specific language, translation, or spelling normalization (e.g., EarlyPrint modernized vs. original EEBO spelling).
- **`cdb:Manifestation` (`bf:Instance`):** A concrete corpus edition (e.g., Standard Ebooks edition vs. PG #1342 vs. ELTeC `ENG18130`), carrying **provenance**, **license URI** (`CC0-1.0`, `CC-BY-4.0`, etc.), **markup format**, and **quality tier**.
- **`cdb:Representation`:** Content-addressed pointer (SHA-256, MIME type, byte size, zstd path) to raw TEI/HTML, normalized semantic HTML5, clean plain text, and JSON chapter/segment index.
- **Cross-Corpus Deduplication:** Deterministic joins first (SE→PG URLs, DraCor→Wikidata QIDs, TCP IDs), then author authority matching (VIAF/Wikidata + birth/death dates) + title clustering + **MinHash text-shingling verification** on opening/middle passages to prevent false merges and separate translations cleanly.
- Expose **Schema.org JSON-LD** views on public web/API pages for discoverability.

### B. Hybrid Storage Engine (Oxigraph + SQLite FTS5 + zstd + DuckDB/Parquet)
**Do not store full book HTML/text inside RDF literals.** Split cleanly by access pattern:

| Store | Role | Scale & Ops Characteristics (~100k–500k books / ~50M triples) |
|---|---|---|
| **Oxigraph (RocksDB)** | Canonical bibliographic & provenance graph (RDF Quads, SPARQL 1.1/1.2) | **~4–12 GB disk, ~1–4 GB RAM** steady-state. *Crucial rule:* always ingest via Rust `Store::bulk_loader()` or CLI `oxigraph load` (never HTTP transactional load, which spikes RAM). |
| **SQLite + FTS5** | Fast denormalized API queries (author/subject/date/license filtering) + BM25/KWIC concordance search | Sub-millisecond point lookups, pooled read-only connections, zero external daemon overhead, atomic file swap on rebuild. |
| **Content-Addressed zstd Store** | Raw TEI/HTML, normalized semantic HTML5, clean plain text, chapter/segment JSON | 3–5× compression on XML/HTML, zero DB bloat, zero-copy streaming. |
| **DuckDB + Parquet** | Offline ETL analytics/deduplication + **static downloadable researcher snapshots** | Researchers can query metadata/subcorpora remotely via `duckdb` (`read_parquet(...)`) without hammering the live API. |

> [!TIP]
> **Atomic Blue/Green Data Updates:** Run the ETL pipeline offline (or on a build machine) to generate a self-contained snapshot directory (`/var/lib/corpus-db/releases/<timestamp>` containing `oxigraph/`, `index.sqlite`, `blobs/`, and `exports/*.parquet`), validate it with automated integrity tests, and atomically flip a symlink + reload the API server. Zero downtime and instant data rollback!

### C. API Design: REST + Static Parquet + Sandboxed SPARQL (Skip GraphQL)
1. **Primary API — Versioned REST (`/api/v1/...`) with OpenAPI 3.1:**
   - Trivially usable in Python (`requests`/`polars`), R (`httr2`), Nushell, and Jupyter notebooks.
   - Example resources:
     - `GET /api/v1/works?author=...&lcsh=...&lcc=PR&year=1850..1899&lang=en&license=permissive` (cursor-paginated)
     - `GET /api/v1/works/{work_id}` (returns Work metadata + all available Manifestations ranked by quality tier)
     - `GET /api/v1/manifestations/{id}` (full bibliographic + derived metadata, chapter count, word count, license)
     - `GET /api/v1/manifestations/{id}/text` (clean plain text)
     - `GET /api/v1/manifestations/{id}/html` (normalized semantic HTML5, stripped of PG legal boilerplate, paratext tagged)
     - `GET /api/v1/manifestations/{id}/tei` (when TEI source is available)
     - `GET /api/v1/manifestations/{id}/chapters` & `/chapters/{n}` (structural segments!)
     - `GET /api/v1/search?q=...` (KWIC concordance snippets)
   - Optional backward-compatible shims for old `/api/id/:id` endpoints (fixing the `9.0` float bug!).
2. **Secondary API — Sandboxed, Authenticated SPARQL (`/sparql`):**
   - Public unauthenticated SPARQL endpoints are notoriously vulnerable to single-request DoS (cartesian joins, nested `OPTIONAL`, unbounded property paths).
   - Gate `/sparql` behind an API key, enforce hard query timeouts (e.g., 5–10s), max `LIMIT`, disable `SERVICE` federation, and isolate with systemd `MemoryMax`/`CPUQuota`. (If you later want ultra-fast public analytical SPARQL, mirror the N-Quads dump into **QLever**.)
3. **Companion Bulk Distribution — Static Parquet & N-Quads:**
   - Eliminates the #1 reason DH researchers accidentally DDoS corpus APIs (looping over 10,000 HTTP requests to download metadata).
4. **Skip GraphQL:** Adds DoS complexity (depth/complexity budgets) while giving Python/R scholars less ergonomics than REST + SPARQL + Parquet.

### D. Language & Ecosystem: Rust vs. Haskell (+ Nushell)

| Dimension | **Rust (Recommended)** | **Haskell** |
|---|---|---|
| **RDF / SPARQL** | **Best-in-class:** `oxigraph` (`oxrdf`, `oxrdfxml`, `oxttl`, `spargebra`) can be embedded directly in-process! | `rdf4h` / `hsparql` are largely stagnant; would still need to run Oxigraph/Virtuoso as an external HTTP sidecar. |
| **HTML5 / TEI / XML** | `html5ever` + `scraper` (WHATWG HTML5), `quick-xml`, `roxmltree` — blazing fast for 100k+ books. | `xml-conduit` / `html-conduit` / Pandoc are good and active, though slower & heavier in RAM for bulk ETL. |
| **Web API & DB** | `axum` + `utoipa` (auto-OpenAPI) + `sqlx`/`rusqlite` + `tower-governor` (rate limiting). Tiny RAM footprint, no GC pauses. | `servant` + `persistent`/`sqlite-simple` are very expressive, though build times and Nix/Hackage maintenance are heavier. |
| **Nushell Integration** | Native `nu-plugin` (`PluginCommand` streaming `PipelineData`) + standalone CLI sharing the same library crate. | External CLI outputting JSON/NDJSON only. |
| **AI-Assisted Maintenance** | Excellent compiler diagnostics, fast incremental builds, huge modern ecosystem. | Very strong type safety, smaller web/RDF ecosystem. |

**Nushell Caveat & Clean Architecture:** Nushell (`0.100+`) enforces a **strict minor-version lock** between the `nu` binary and `nu-plugin` crates. Structure the Rust repo as a clean workspace:
- `corpus-core` (domain model, WEMI RDF/Oxigraph, parsers, segmenters, SQLite/Parquet builders)
- `corpus-cli` (ETL & query CLI outputting JSON/NDJSON/Parquet—works with *any* Nushell version via `from json` / `open`)
- `corpus-server` (`axum` REST + SPARQL + Web UI)
- `nu_plugin_corpusdb` (optional thin `nu-plugin` wrapper built in the same Nix flake against your pinned `nushell` package, enabling pipelines like `corpus query --lcc PR --year 1850..1900 | corpus chapters | ...`)

---

## 5. Operational, Security & NixOS Deployment Overhaul

### 1. Eliminating Bot Noise (`wp-admin.php`) & Anti-LLM-Scraper Defense
Separate **human browser traffic** from **programmatic API traffic** so anti-bot defenses never break researcher scripts:
- **Reverse Proxy (`services.caddy`):** Automatic HTTPS, structured JSON access logs written to disk + journald, strict timeouts, and `TDM-Reservation: 1` / `robots.txt` headers. Immediately return `404`/`444` on `.php` / WordPress probe paths.
- **IPS (`services.crowdsec` + Caddy/Nginx bouncer):** Modern replacement for `fail2ban`—blocks `.php`/404 scanners locally *and* shares community threat-intel blocklists of aggressive AI scraper IPs. (If you prefer ultra-minimalism, `services.fail2ban` watching Caddy's JSON log also works cleanly.)
- **Browser PoW Challenge (`services.anubis`, natively in `nixpkgs`):** Placed *only* in front of human HTML routes (`/`, `/browse`, `/docs`). Stops headless AI crawlers with a ~1–2s JS/WASM SHA-256 Proof-of-Work without CAPTCHAs or Cloudflare.
- **API Key System & Researcher-Friendly Access Tiers (`/api/v1/*`, `/sparql`):**
  - *Anonymous tier:* Metadata search & short KWIC concordance snippets only, strict IP rate limit (~30 req/min). **No unauthenticated full-text crawling.**
  - *Researcher API Key tier:* Self-service login via **ORCID OAuth** (standard academic/DH identity!) and/or **GitHub OAuth**, plus a short non-LLM-training research pledge (with an optional admin-approval switch if you want manual vetting).
  - *Quotas:* Per-key token-bucket rate limits + daily full-text download caps (e.g., 500–2,000 texts/day—plenty for building a dissertation subcorpus, impractical for LLM pre-training scrapes) + audit logs & instant key revocation.

### 2. Portable NixOS Configuration & Automated Test-Gated Deployment
Modernize [`server/configuration.nix`](file:///home/jon/Programaroj/corpus-db/server/configuration.nix) (currently pinned to NixOS `19.03`) into a **single Nix Flake**:
- **Declarative host & disk:** `nixosConfigurations.corpus-db` + `disko` / `nixos-anywhere` (replacing the untested [`server/install.sh`](file:///home/jon/Programaroj/corpus-db/server/install.sh)), with corpus data isolated on `/var/lib/corpus-db` so moving between VPS providers (Vultr, Hetzner, OVH) is effortless.
- **Secrets:** Managed declaratively with **`sops-nix`** or **`agenix`** (OAuth client secrets, API key signing salt, CrowdSec bouncer key).
- **Recommended Git-Push-to-Deploy Flow:**
  1. Push to `main` (GitHub or self-hosted Forgejo).
  2. CI runs `nix flake check` (Rust unit tests, parser/segmenter regression tests on fixture books, API integration tests, NixOS VM test!).
  3. On green tests, CI builds the NixOS closure (off-box, so compilation never OOM-kills the live VPS!), pushes to a binary cache (**Cachix**, **Garnix**, or self-hosted **Attic**), and deploys via **`deploy-rs`** over SSH/Tailscale.
  4. **`deploy-rs` magic rollback:** If the new deployment fails health checks or breaks SSH, it automatically rolls back to the previous NixOS generation.

### 3. Website & Documentation Overhaul
Replace the dated Bootstrap 3+4 inline Blaze templates ([`src/Views/Home.hs`](file:///home/jon/Programaroj/corpus-db/src/Views/Home.hs)) with a clean, fast, accessible site (e.g., server-rendered templates + **HTMX** + clean typography CSS, zero heavy JS framework):
- **Interactive Subcorpus Builder:** Filter by author, genre, LCC, publication decade, language, quality tier, license → preview matching count & sample works → copy ready-to-run **Python, R, Nushell, or `curl`** snippets.
- **Book & Chapter Inspector:** Browse metadata provenance (PG vs. Standard Ebooks vs. Wikidata), license badge, and chapter-segmented HTML/text preview.
- **Interactive OpenAPI Docs** (Scalar / Swagger UI) + **Curated SPARQL Example Gallery** (e.g., your `PR-ENG` and "novels set in London" queries!).
- **Self-Service Researcher API Key Portal** (ORCID / GitHub login, quota dashboard, key rotation).
