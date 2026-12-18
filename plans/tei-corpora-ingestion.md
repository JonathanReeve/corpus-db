# Corpus-DB v2: Phase 2 — Multi-Source TEI P5 Ingestion & WEMI Alignment Plan

> **Status:** Planned & Source-Audited (2026-12-16)
> **Builds On:** Existing v2 WEMI architecture (`QualityTier::GoldTei`, `MarkupFormat::TeiP5`, `tei_blob_sha256`, `GET /api/v1/manifestations/{id}/tei`, `LicenseCategory`)
> **Goal:** Ingest high-quality scholarly **TEI P5 XML** editions from Open Editions, DraCor, the Walt Whitman Archive, ELTeC, the Oxford Text Archive (OTA / LLDS) & TCP, Wright American Fiction, Perseus/OpenGreekAndLatin, and Jane Austen TEI collections—aligning them onto canonical Corpus-DB Works with meticulous git-commit/URL provenance and strict per-text license verification.

---

## 1. Audited Open TEI P5 Source Lineup

| Priority | Source (`source_id`) | Upstream Repository / Endpoint | Scale | License / Rights Notes | Versioning Strategy |
|---|---|---|---|---|---|
| **Wave 1** | **Open Editions** (`open-editions`) | `github.com/open-editions` (8 TEI repos: *Ulysses*, *Dubliners*, *Portrait*, *Finnegans Wake*, *Middlemarch*, *Mansfield Park*, *Northanger Abbey*, *The Warden*) | 8 flagship scholarly editions | `GPL-3.0` on Joyce repos; check `<availability>` inside TEI headers for Austen/Eliot/Trollope/Ulysses (note: 5 repos lack a root `LICENSE` file—verify/add!) | **Exact Git commit SHA** (`open-editions:<slug>@<short_sha>` + commit-pinned `blob/<sha>` URL + commit timestamp) |
| **Wave 1** | **DraCor** (`dracor`) | `github.com/dracor-org` (33 drama corpora registered in `dracor-registry`: `engdracor`, `shakedracor`, `amdracor`, `fredracor`, `gerdracor`, `greekdracor`, `romdracor`, `rusdracor`, `itadracor`, `spandracor`, `caldracor`, `ibsdracor`, `lacydracor`, etc.) | **~4,000+ plays** | Mostly `CC0-1.0` / `CC-BY-4.0` (note: `shakedracor` / Folger is `CC-BY-NC-3.0`, `lacydracor` is `GPL-3.0`)—parsed per-file from `<availability>` + repo license | Exact Git commit SHA per corpus repo + DraCor play ID (`dracor:<corpus>:<play>@<sha>`) |
| **Wave 2** | **Walt Whitman Archive** (`whitman-archive`) | `github.com/whitmanarchive` (`whitman-leaves_of_grass`, `whitman-LG_1855_variorum`, `whitman-other_books`, `whitman-manuscripts`, `whitman-correspondence`, `whitman-notebooks`, `whitman-marginalia`, `whitman-reviews`, `whitman-scribal`) | Thousands of editions, manuscripts & letters | **CC-BY-4.0** (text transcriptions & TEI encoding; facsimile images excluded) | Exact Git commit SHA per repo + Whitman Archive document ID |
| **Wave 2** | **ELTeC** (`eltec`) | `github.com/COST-ELTeC` (`ELTeC-eng`, `ELTeC-eng-ext`, `ELTeC-fra`+ext, `ELTeC-deu`, `ELTeC-spa`, `ELTeC-ita`, `ELTeC-por`, `ELTeC-pol`, `ELTeC-hun`, `ELTeC-nor`, `ELTeC-swe`, `ELTeC-cze`, `ELTeC-rom`, `ELTeC-srp`, `ELTeC-slv`, `ELTeC-ukr`) | **~1,800+ curated European novels (1840–1920)** | `CC-BY-4.0` / `CC0-1.0` (verified per-file in `<availability>`) | Exact Git commit SHA + ELTeC ID (`ENG18601`, etc.) |
| **Wave 3** | **Oxford Text Archive** (`ota`) & **TCP** (`tcp`) | Bodleian CLARIN-UK (`llds.ling-phil.ox.ac.uk`, replacing legacy `ota.bodleian.ox.ac.uk` which times out) + GitHub mirrors & `github.com/TextCreationPartnership` (ECCO-TCP ~2,200 texts, Evans-TCP ~5,000, EEBO-TCP ~60,000) | ~2,700 OTA + ~67,000 TCP | **Strict per-text `<availability>` check for OTA** (hard-skip restricted / non-redistributable deposits; keep only CC0 / CC-BY / CC-BY-SA / CC-BY-NC); **TCP is `CC0-1.0`** | OTA persistent handle / Handle.net URI + SHA-256; TCP Git commit SHA + TCP ID (`A00156`, etc.) |
| **Wave 3** | **Jane Austen TEI** (`austen-tei` / `open-editions`) | `open-editions` (*Mansfield Park*, *Northanger Abbey*), `ELTeC-eng` / OTA Austen TEI, plus any verified local Austen TEI editions (e.g., *Jane Austen's Fiction Manuscripts*, subject to license check) | 6+ novels + manuscripts | Verified per-edition from `<availability>` | Git commit SHA or source URI + content SHA-256 |
| **Wave 4** | **Other Open TEI Corpora** | **Wright American Fiction** (`IUMD/wright-american-fiction`, ~2,900 19th-c. US novels), **Perseus / OpenGreekAndLatin** (`PerseusDL/canonical-greekLit`, `canonical-latinLit`, `First1KGreek`, `CC-BY-SA-4.0`), **TextGrid** (German TEI, `CC-BY-3.0`) | ~8,000+ texts | Verified per-text SPDX (`CC-BY-SA-4.0`, `CC-BY-3.0`, `CC0-1.0`) | Git commit SHA / URI |

---

## 2. Provenance, Git Versioning & License Compliance Rules

Every TEI manifestation stored in `manifestations` + WEMI RDF (`<urn:corpus:<source_id>>`) MUST record:

1. **Exact Source & Version Pinning:**
   - `source_id`: e.g. `open-editions`, `dracor`, `whitman-archive`, `eltec`, `ota`, `tcp-ecco`
   - `source_record_id`: immutable upstream ID + **short Git commit SHA** for Git-backed corpora (e.g. `open-editions:corpus-joyce-ulysses-tei@9f3a2c1`, `dracor:shake:hamlet@4c81e0b`)
   - `source_url`: immutable permalink pinned to the exact commit SHA (`https://github.com/open-editions/corpus-joyce-ulysses-tei/tree/<full_sha>`) or Handle.net / OTA URI
   - `issued_date`: exact Git commit ISO-8601 date (or TEI `<publicationStmt>/<date>`)
   - **Source Registry Manifest (`corpora/tei_sources.json`):** Tracked in Git, listing every mirrored TEI repo, its upstream URL, pinned commit SHA, fetch timestamp, and audited license fallback.
2. **Strict Per-Text License Gate (Especially Critical for OTA & Mixed Repos):**
   - Parse `<teiHeader>/<fileDesc>/<publicationStmt>/<availability>` (both `@status`, `<licence target="...">`, and text body).
   - Map strictly to SPDX ID + `LicenseCategory`:
     - `CC0-1.0`, `LicenseRef-US-Public-Domain`, `CC-BY-3.0`, `CC-BY-4.0` → `LicenseCategory::Permissive`
     - `CC-BY-SA-3.0`, `CC-BY-SA-4.0`, `GPL-3.0-or-later`, `GPL-3.0-only` → `LicenseCategory::Copyleft`
     - `CC-BY-NC-3.0`, `CC-BY-NC-4.0`, `CC-BY-NC-SA-4.0` → `LicenseCategory::NonCommercial`
   - **Default-deny:** Any TEI file marked `restricted`, `copyrighted`, `academic-only / no redistribution`, or lacking a verifiable open license (after checking both `<availability>` and an audited repo-level `LICENSE`) is **skipped and logged** in an audit report—never ingested blindly.

---

## 3. Unified Rust Architecture (`crates/corpus-ingest/src/tei.rs`)

Because `corpus-core` and `corpus-server` already support `QualityTier::GoldTei` (`rank = 50`), `MarkupFormat::TeiP5`, `tei_blob_sha256`, and `GET /api/v1/manifestations/{id}/tei`, we only need **one unified TEI P5 parser + incremental ingester**:

### 3.1 Universal TEI P5 Parser (`TeiP5Adapter`)
Built with `quick-xml` (already in `Cargo.lock`—zero new Rust dependencies!):
- **Single-file AND Multi-file Modular TEI Assembly:**
  - Automatically handles single-file TEI (`portrait.xml`, DraCor, ELTeC, OTA, Whitman) **and** multi-file editions like Open Editions' *Ulysses* (`header.xml` + `u01_telemachus.xml`..`u18_penelope.xml`), *Dubliners* (`header.xml` + `01_sis.xml`..`15_dea.xml`), and *Middlemarch* (`book1.xml`..`book8.xml`), stitching them into one valid canonical TEI P5 document (`tei_blob_sha256`) while keeping each episode/story/book as a clean top-level structural segment!
- **Header Metadata Extraction (`<teiHeader>`):**
  - Main title & subtitle (`<titleStmt>/<title>`), authors + `@ref` Wikidata/VIAF/GND URIs, editors/encoders (`<respStmt>`), Wikidata work QIDs (`<idno type="wikidata">`, present across DraCor & ELTeC!), original publication dates (`<sourceDesc>/<bibl>`), language (`<langUsage>` / `@xml:lang`), subjects/genres (`<textClass>`), and `<availability>` license.
- **Structural Text & Division Extraction (`<text>`):**
  - `<front>` → `SegmentDivision::Frontmatter`
  - `<body>` → `SegmentDivision::Bodymatter`:
    - Prose novels: `<div type="chapter|book|part|letter|story|episode">` → `SegmentKind::Chapter` / `Letter` / `Section`
    - Drama (DraCor): `<div type="act">` / `<div type="scene">` with `<sp><speaker>` & `<stage>` preserved cleanly in `clean_html` and readable `SPEAKER. Dialogue` in `plain_text`, setting `has_drama = true`
    - Verse (Whitman, poetry): `<lg>` / `<l>` preserving line/stanza breaks, setting `has_verse = true`
    - Critical apparatus / notes (`<note type="editorial">`, `<rdg>`): preserved verbatim in `tei_blob_sha256`; clean reading text (`<lem>` / main text, excluding inline editorial footnotes) extracted for `plain_text` and FTS5!
  - `<back>` → `SegmentDivision::Backmatter`

### 3.2 Incremental WEMI Work Alignment (`corpus-db ingest-tei`)
No need to rebuild the 86 GB Project Gutenberg snapshot from scratch! An incremental CLI subcommand (`corpus-db ingest-tei --snapshot-dir ... --manifest corpora/tei_sources.json`) aligns TEI manifestations directly into an existing snapshot (`meta.sqlite`, `index.sqlite`, `blobs/`, `oxigraph/`):

1. **Tier 1 — Exact Identifier Alignment:** Match TEI `<idno type="wikidata">` (e.g., DraCor plays, ELTeC novels, Open Editions overrides) directly to existing `wd:Q*` canonical Works.
2. **Tier 2 — Strict `(Author Surname, Normalized Title)` Alignment:** Match against existing Works in `meta.sqlite` (verifying language or creating a new `Expression` if translated; e.g., Open Editions *Middlemarch* → `wd:Q580344`, *Ulysses* → `wd:Q6511`, *Mansfield Park* → `wd:Q469690`, *The Warden* → `wd:Q1218691`).
3. **Tier 3 — MinHash Cross-Check:** Flag/verify near-duplicate matches when titles diverge (e.g., *Leaves of Grass* 1855 vs. 1891 editions).
4. **Canonical Best-Manifestation Upgrade:** Since `QualityTier::GoldTei` (`rank = 50`) outranks `DpHtml5` (`35`) and `PlainText` (`10`), aligned TEI editions automatically become the preferred canonical manifestation for their Work (with full PG editions still accessible in `Available Manifestations`!).
5. **New Canonical Work Creation:** TEI works absent from Project Gutenberg (e.g., *Finnegans Wake*, Whitman notebooks/correspondence, non-PG DraCor plays, ELTeC novels) cleanly create new canonical Works with full RDF quads and FTS5 indexing!

---

## 4. Recommended Implementation Order

1. **Milestone 1 — Build `TeiP5Adapter` + `ingest-tei` + Wave 1A (`open-editions`):**
   - Implement `crates/corpus-ingest/src/tei.rs` + `corpus-db ingest-tei` + `tools/mirror_tei.py` (records exact git commit SHAs into `corpora/tei_sources.json`).
   - Ingest all **8 Open Editions** TEI texts (*Ulysses*, *Dubliners*, *Portrait*, *Finnegans Wake*, *Middlemarch*, *Mansfield Park*, *Northanger Abbey*, *The Warden*), align with existing PG Works, verify `/api/v1/manifestations/{id}/tei`, and deploy live!
2. **Milestone 2 — Wave 1B (`dracor` — 33 Drama Corpora, ~4,000+ plays):**
   - Mirror all open-licensed DraCor repos from `dracor-registry`, align via built-in Wikidata QIDs (instantly upgrading Shakespeare, Greek/Roman tragedy, Molière, Goethe, Schiller, Ibsen, Chekhov, Calderón to `gold_tei`!), and add a **`dracor-drama` featured subcorpus**.
3. **Milestone 3 — Wave 2 (`whitman-archive` + `eltec`):**
   - Ingest all CC-BY-4.0 Walt Whitman Archive TEI repos (`Leaves of Grass` editions, 1855 variorum, manuscripts, correspondence, notebooks) and ELTeC European novel collections (`ELTeC-eng`, `fra`, `deu`, `spa`, `ita`, etc.).
4. **Milestone 4 — Wave 3 (`ota` / LLDS + `tcp` + Austen TEI + Wright American Fiction):**
   - Harvest open-licensed Oxford Text Archive TEI records from Bodleian CLARIN-UK (`llds.ling-phil.ox.ac.uk`) / verified GitHub mirrors (strict per-file license gate!), ingest ECCO-TCP / Evans-TCP (`CC0-1.0`), and incorporate any local Austen TEI editions you have.

---

## 5. Completed Waves 1–3 & Future TEI Directions

### Live Book-Length TEI P5 Archives (Waves 1–3)
- **DraCor (18 drama corpora)**, **COST ELTeC (31 European novel corpora)**, **Open Editions (8 editions)**, **CDRH Austen Said (6 novels)**, **Walt Whitman Archive (11 published primary editions)**, **ECCO-TCP (3,100 18th-c. English books)**, **Evans-TCP (4,978 early American imprints)**, **Wright American Fiction 1851–1875 (2,876 novels)**, **Victorian Women Writers Project (199 texts)**, **Indiana Authors and Their Books (394 texts)**, and **Perseus Digital Library + OpenGreekAndLatin `First1KGreek` (3,327 classical & early-modern texts)** — all aligned via our 4-tier `WorkAligner` (Wikidata QID → normalized/fuzzy author+title → 32-band MinHash LSH → unique-title fallback).

### Future TEI Directions (Deferred for Now)
1. **ELTE-DH Poetry Corpus (`ELTE-DH/poetry-corpus`, `CC-BY-4.0`, ~13,550 Hungarian poems) & other single-poem corpora:**
   - Removed from the active snapshot for now because indexing 13.5k individual short poems (~2.9M words total) as top-level Works made single poems nearly 40% of the entire TEI work catalog and skewed work-level stats away from book-length editions.
   - **Future path:** Either group individual poems by poet/collection into anthology-level Works (preserving individual `<div type="poem">` segments!), or introduce a dedicated `work_form = 'poem'` / poetry-collection tier once poetry-level modeling is designed.
   - Related ELTE-DH Zenodo book-length corpora to consider next: *ELTE Novel Corpus* (`zenodo.22941831`) and *ELTE Drama Corpus* (`zenodo.20800457`).
2. **Oxford Text Archive (OTA Core & Legacy TEI P5):**
   - Oxford LLDS's OAI-PMH metadata endpoint (`https://llds.ling-phil.ox.ac.uk/llds/oai/request`) is open and already used to backfill ECCO-TCP and Evans-TCP metadata, while `/xmlui/bitstream/` downloads sit behind Anubis Proof-of-Work.
   - **Future path:** Request an official bulk research tarball of OTA Core (`hdl_20.500.14106_4`) and Legacy (`hdl_20.500.14106_2`) TEI XML from `llds@ling-phil.ox.ac.uk` and ingest via `corpus-db ingest-tei`.
3. **EEBO-TCP Phase I & II (`textcreationpartnership/Texts`, `CC0-1.0`, ~60,000 early modern English texts, 1473–1700):**
   - Ready to ingest with `TCP.csv` bibliographic headers once additional Vultr Block Storage is attached (~25–35 GB additional blobs).
4. **Deutsches Textarchiv (DTA) & TextGridRep (German TEI P5):**
   - Rich historical German literary TEI P5 archives (`CC-BY` / `CC-BY-SA`) via CLARIN/GitHub.
