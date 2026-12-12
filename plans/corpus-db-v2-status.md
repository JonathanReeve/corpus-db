# Corpus-DB v2 — Implementation Status & Handoff Log

> **Last updated:** 2026-12-11 (branch `v2`)
> **Related docs:** [corpus-db-v2-design.md](corpus-db-v2-design.md) · [corpus-db-v2-plan.md](corpus-db-v2-plan.md) · [wemi-canonical-editions.md](wemi-canonical-editions.md)

---

## 1. Git Branch & Commit History (`v2`)

v1 (`master`, `nixos`, and untracked `corpora/`) has been left untouched. All v2 work lives on branch **`v2`**:

1. `5a7fb94` — Initial full v2 implementation across Phases 0–6:
   - Rust Cargo workspace (`corpus-core`, `corpus-ingest`, `corpus-server`, `corpus-cli`) + optional `crates/nu_plugin_corpusdb` (pinned to `nu-plugin 0.117` matching flake `nushell 0.117.0`).
   - SQL migrations (`migrations/corpus_index.sql`, `migrations/auth_state.sql`), 13 diverse offline fixtures in `fixtures/`, Askama + HTMX Web UI, OpenAPI 3.1 + Scalar `/docs`, sandboxed SPARQL, ORCID/GitHub OAuth2 + API key budgets, Nix Flake (`crane`, `agenix`, `disko`, `deploy-rs`), NixOS module (`nix/module.nix`), portable VPS config (`nix/host.nix`), QEMU NixOS VM test (`nix/vm-test.nix`), and GitHub Actions CI/CD (`.github/workflows/ci-deploy.yml`).
2. `c041e57` — Fixed NixOS unstable module schema updates (`services.crowdsec.settings`, `services.anubis` `BIND_NETWORK = "tcp"`) and added `--exclude=images/` to PG `rsync`; **full `nix flake check` (including QEMU VM test `vm-test-run-corpus-db-v2-vm-test`) passed!**
3. `2aaa271` — Switched default PG mirror in `crates/corpus-ingest/src/mirror.rs` to **`rsync.ibiblio.org::gutenberg-epub`** (~3.25× faster than `aleph`/`pglaf`, which share IP `69.55.231.8`) and limited sync to `pg*-images.html` + `pg*.rdf` (note: `pg*-images.html` has zero embedded images and is `ebookmaker`'s canonical HTML5 output for 98.25% of PG records).
4. `ef29ad5` — Scaling optimizations from our 1,000-book real-world benchmark + WEMI bookmark (`plans/wemi-canonical-editions.md`):
   - Chunked streaming `builder.rs` (250 books/chunk → flat `1,100 MiB` peak RSS vs `2,876 MiB` previously).
   - Two-phase FTS5 KWIC ranking in `sqlite.rs` (5-word stopword query `>35s` → `0.454s`).
   - Omitted duplicate per-segment HTML in `segments_json` + zstd level 5 (`blobs/` smaller).
   - Added `is_partial_volume_title()`, non-destructive `Work` merge, canonical edition scoring (`complete > partial volume`, quality tier, word count, downloads), and `cdb:canonicalManifestation` in `<urn:corpus:canonical>`.
5. `7f43046` — Critical bug fix + major Wikidata/Open Library coverage upgrades:
   - Fixed SQLite `INSERT OR REPLACE` + `ON DELETE CASCADE` bug on `agents`, `expressions`, and `manifestations` (previously erased earlier works' authors for multi-book authors like Oscar Wilde and John Milton), with a dedicated regression test in `corpus-core`.
   - Extracted PG's embedded **book Wikipedia URLs** (`dcterms:description`, present in ~18.8% / ~15k PG books), **author Wikipedia URLs** (`pgterms:webpage`, present in ~76.4% / ~60k PG books!), and `pgterms:marc520` summaries.
   - Added multi-key Wikidata enrichment (`P2034`/`P629` PG ID → Book Wikipedia URL → Open Library `P648` key + Author Wikipedia URLs for gender/nationality/QID/VIAF).
   - Added subtitle & volume-marker stripping (`normalize_base_title_key`) for Open Library matching while keeping `is_partial_volume_title` demotion so complete editions win canonical selection.

---

## 2. Local Data & Artifacts Already on Disk (`corpora/`, git-ignored)

- **`corpora/pg-mirror-v2/`** — **COMPLETE** full Project Gutenberg mirror (`rsync.ibiblio.org::gutenberg-epub/`):
  - **79,837** `pg*.rdf` files, **78,439** `pg*-images.html` HTML5 books (**98.25%** coverage, zero image files)
  - **38 GB** on disk (completed in 19m 46s!)
- **`corpora/open-library/ol/ol_dump_works_latest.txt.gz`** (2.4 GB) & **`ol_dump_editions_latest.txt.gz`** (7.7 GB) — pre-existing local Open Library dumps.
- **`corpora/wikidata-pg.ndjson`** — 4,071 direct `P2034` Wikidata records (superseded once `wikidata-pg-expanded.ndjson` finishes).
- **`corpora/wikidata-pg-expanded.ndjson`** — expanded Wikidata dump currently being fetched (combines `P2034` + `P629` edition-of + ~15k book Wikipedia URLs + ~60k-book author Wikipedia URLs).
- **`corpora/releases/preview-300/`** & **`corpora/preview-state/auth.sqlite`** — 264-book preview snapshot (built prior to `7f43046`; rebuild after `wikidata-pg-expanded.ndjson` finishes to get multi-book authors & expanded WD+OL links).

---

## 3. Verified Commands to Pick Up Right Where We Left Off

### Build the full ~79,837-book PG + Expanded Wikidata + Open Library snapshot
```bash
# Build latest release CLI binary via Nix (reuses cached cargoArtifacts)
CLI=$(nix build .#corpus-cli --no-link --print-out-paths)/bin/corpus-db

# Build full immutable snapshot (~72 GB disk, ~1.1–1.5 GB flat peak RAM, ~90–100 min)
"$CLI" build \
  --source-dir corpora/pg-mirror-v2 \
  --output-dir corpora/releases/2026-12-11-pg-v2 \
  --snapshot-id 2026-12-11-pg-v2 \
  --wikidata corpora/wikidata-pg-expanded.ndjson \
  --openlibrary corpora/open-library/ol/ol_dump_works_latest.txt.gz \
  --fast-verify
```

### Run the local website / API preview against any snapshot
```bash
SRV=$(nix build .#corpus-server --no-link --print-out-paths)/bin/corpus-server
"$SRV" \
  --bind 127.0.0.1:8080 \
  --snapshot-dir corpora/releases/2026-12-11-pg-v2 \
  --auth-db corpora/preview-state/auth.sqlite \
  --public-base-url http://127.0.0.1:8080 \
  --dev-auth
```

### Run full verification suite (including NixOS QEMU VM test)
```bash
nix flake check --print-build-logs
```

---

## 4. Remaining Work & Roadmap

### Immediate Next Steps (v2.0 Launch)
- [ ] Finish fetching `corpora/wikidata-pg-expanded.ndjson` and run the clean full ~79,837-book snapshot build (`corpora/releases/2026-12-11-pg-v2`).
- [ ] Refresh local preview server with the `7f43046` binaries + full snapshot (or updated 300-book preview).
- [ ] Re-run `nix flake check` after committing `plans/corpus-db-v2-status.md` (and any UI/API polish from your live review).
- [ ] Provision VPS (4–8 GB RAM, **160–200 GB disk** to hold two ~72 GB snapshots during blue/green swaps):
  1. Bootstrap NixOS via `nix run github:nix-community/nixos-anywhere -- --flake .#corpus-db root@<VPS_IP>`.
  2. Add VPS `/etc/ssh/ssh_host_ed25519_key.pub` to `nix/secrets/secrets.nix` and encrypt `cookie-secret.age`, `orcid-client-secret.age`, `github-client-secret.age` with `agenix`.
  3. Set public `orcidClientId` & `githubClientId` in `nix/host.nix` and deploy via `nix run github:serokell/deploy-rs -- .#corpus-db`.
  4. Upload snapshot via `corpus-db publish --snapshot-dir corpora/releases/2026-12-11-pg-v2 --host jon@corpus-db.org`.
  5. Configure GitHub Actions secrets (`CACHIX_AUTH_TOKEN`, `DEPLOY_SSH_KEY`) for automated push-to-deploy.

### Short-Term Enhancements (Post-v2.0 / Pre-Phase 7)
- [ ] Add `--partial` and `--link-dest=/var/lib/corpus-db/releases/current` to `corpus-db publish` so incremental snapshot updates hardlink unchanged zstd blobs instead of re-uploading ~35 GB.
- [ ] Full **Work Reconciliation, Author-Verified OL Matching & Canonical Edition Selection** (see [wemi-canonical-editions.md](wemi-canonical-editions.md)):
  - Download `ol_dump_authors_latest.txt.gz` (~250 MB) and require **author surname match + birth-year sanity check** before accepting any Open Library title match or bridging `OL key → Wikidata P648` (eliminates false matches on ambiguous titles like *The Lost Continent*, *The Golden Road*, *The Republic*).
  - Anchor non-Wikidata works to author-verified Open Library Work Keys (`ol:OL...W`) and author+base-title + MinHash clusters to prevent false merges.
  - Mine `corpora/open-library/ol/ol_dump_editions_latest.txt.gz` for direct PG → OL Work links.
  - Persist explicit `is_partial_volume` / `part_label` columns on `manifestations` and expose `?exclude_partial_volumes=true` / canonical-first default sorting in `/api/v1/works`.
- [ ] **Provenance-attributed publication dates & confidence tiers** (see [wemi-canonical-editions.md](wemi-canonical-editions.md) §4):
  - Track `pub_year_source` + `pub_year_confidence` (`authoritative`, `reference_extracted`, `inferred_edition`, `lifespan_bound`) across SQLite & RDF `cdb:DateAssertion`.
  - Compute `MIN(edition.publish_date)` from `ol_dump_editions_latest.txt.gz` (labeled `openlibrary_min_edition`), extract title-page/copyright dates from `frontmatter` (labeled `pg_frontmatter_imprint`), and mine literary bibliographies/encyclopedias already inside our own PG corpus (*Britannica 11th ed.*, Cousin's *Biographical Dictionary of English Literature*, *Cambridge History of English & American Literature*) with exact `cdb:derivedFrom` manifestation provenance!
- [ ] Optional: wire `nu_plugin_corpusdb` into `flake.nix` as an optional package output (`packages.nu_plugin_corpusdb`).

### Phase 7 — Multi-Corpus Expansion (`CorpusAdapter` implementations)
- [ ] **Standard Ebooks** (`CC0` semantic XHTML5 — auto-upgrades overlapping PG editions via PG URLs in `content.opf`).
- [ ] **DraCor** & **ELTeC** (TEI P5 XML drama & European novels).
- [ ] **TCP (EEBO Phase I / ECCO / Evans)** + **EarlyPrint** (bulk TEI P5 zips + standardized spelling layer).
- [ ] **Wright American Fiction**, **OTA (CLARIN-UK LLDS)**, **Perseus/OGL**, **Wikisource**, and license-tagged **CC BY-NC** corpora (**Folger Shakespeare**, **DocSouth**).
