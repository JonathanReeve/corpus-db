# Plan & Bookmark: Expanding Pre-1850 Novels in Corpus-DB v2

> **Status:** Active (Tiers 0–1 in progress; Tier 2 `OcrText` bookmarked for future work)
> **Goal:** Eliminate the 1600–1850 trough in Corpus-DB's English-language novel holdings while keeping text quality, bibliographic provenance, and US Public Domain / open-license guarantees transparent.

---

## Baseline (Production `107,018` works, Dec 2026)

| Period | Dated EN Novels (≥25k words, fiction-tagged) |
|---|---:|
| 1600–1699 | 24 |
| 1700–1749 | 39 |
| 1750–1799 | 85 |
| 1800–1824 | 188 |
| 1825–1849 | 568 |
| **Total pre-1850** | **904** |

Why the 1800–1850 trough exists: **ECCO-TCP** stops at 1800, **ELTeC** begins at 1840, **Wright American Fiction Vol. 2** begins at 1851, and **Project Gutenberg** skews heavily toward 1880–1925.

---

## Tier 0 — Unlock Already-Ingested Texts & Scholarly Bibliographies (In Progress)

1. **ECCO-TCP (3,043 texts, 918 ≥25k words) & Evans-TCP (4,877 texts, 798 ≥25k words):**
   - Backfill titles, authors, exact 1639–1800 publication years, LCSH subjects, and abstracts via Oxford LLDS OAI-PMH (`tools/enrich_tei_metadata.py`) and re-merge duplicates onto canonical `wd:Q...` works.
2. **Scholarly Fiction Bibliographies (Zero New Downloads — Metadata & Date Enrichment):**
   - **Early Novels Database (`github.com/earlynovels/end-dataset`, 1660–1850):** ~2,000 richly cataloged early British/American novels (author dates, gender, narrative form, volume counts, first-edition years).
   - **At the Circulating Library (`victorianresearch.org/atcl`, v14.0, 1837–1901):** ~20,000+ Victorian novels with exact first-edition years, publishers, volumes, and author metadata.
3. **Pre-Birth / Century-Stub Date Hygiene:**
   - Guard Wikidata & Open Library enrichers against blatant typos (`wd:Q1475956` *Melmoth the Wanderer* = `67` → `1820`), Wikidata century-precision stubs (`1800` for post-1800 authors), and title-only Open Library collisions (`Poems` = `1894` for T. S. Eliot / Wilfred Owen).

---

## Tier 1 — High-Quality Open TEI P5 & Human-Proofread Corpora (In Progress)

1. **English Wikisource (pre-1850 novels):** Community-proofread texts from Wikimedia API / dumps (`Category:18th-century novels`, `Category:19th-century novels`), including complete editions of multi-volume PG-only works (e.g., *Melmoth the Wanderer* complete vs. PG Vols. 1–4) and Gothic/Minerva Press/Silver Fork titles absent from PG.
2. **Chawton House *Novels Online* (1600–1830):** Rare non-canonical women's novels (1750–1830) in clean web/PDF transcripts with Chawton House provenance permalinks.
3. **University of Virginia *Early American Fiction* (1789–1875):** Open TEI XML built around Wright Vol. 1 (1774–1850), bridging Evans-TCP (≤1800) and Wright Vol. 2 (1851–1875).
4. **Future Tier 1 Additions:**
   - **EEBO-TCP (1473–1700)** prose-fiction / romance subset (`TCP.csv` filtered, `CC0-1.0`).
   - **UNC *Documenting the American South* (DocSouth)** TEI XML (1800–1865).
   - **Oxford Text Archive (OTA Core & Legacy)** bulk research tarball (`llds@ling-phil.ox.ac.uk`).
   - **Standard Ebooks** (`CC0` XHTML5) & **Faded Page** (DP Canada).
   - **Non-English pre-1850 TEI:** Deutsches Textarchiv (DTA), TextGridRep, OBVIL / Gallica / BEQ.

---

## Tier 2 — Bookmarked Future Work: Bibliography-Guided `OcrText` Harvesting (Internet Archive & HathiTrust)

> [!NOTE]
> **Deferred by design** until Tiers 0–1 are complete, so Corpus-DB preserves a clean separation between human-proofread editions and raw historical OCR.

### Why Bookmark This for Later
Human-transcribed archives (PG, Wikisource, TEI projects) top out around ~1,500–2,000 English novels for 1800–1849. Scaling to **3,000–5,000+ pre-1850 novels** requires harvesting public-domain page scans from **Internet Archive** and **HathiTrust** (`pd` / `pdus`), guided strictly by scholarly bibliographies rather than noisy keyword search:

- **Curated Target Whitelists:**
  - *Early Novels Database* (`end-dataset`, 1660–1850)
  - *British Fiction, 1800–1829* (Garside/Cardiff, 2,272 titles) & *The English Novel, 1830–1836*
  - *At the Circulating Library* (1837–1850 slice)
  - *Wright American Fiction, Vol. 1* (1774–1850) — matched via Wright numbers on IA/HathiTrust
  - Ted Underwood's *HathiTrust Fiction (1700–1922)* genre-classified metadata
- **Required Architectural Safeguards Before Ingesting `OcrText`:**
  1. Add `QualityTier::OcrText` (`rank = 5`, strictly below `PlainText = 10`, `LegacyPgHtml = 20`, `DpHtml5 = 35`, `GoldSeXhtml = 45`, `GoldTei = 50`).
  2. Compute an automated **OCR quality score** (dictionary-hit ratio, non-ASCII/garble ratio, long-`ſ` normalization flag) and reject scans below threshold.
  3. Stitch multi-volume triple-deckers (`Vol. I–III`) into a single complete `Manifestation` with per-volume page anchors and source scan URLs (`archive.org/details/...`, `hdl.handle.net/2027/...`).
  4. Expose `?min_quality=plain_text` in browse/API/subcorpus queries so stylometry and NLP users can exclude OCR by default while historical-coverage researchers can opt in.
  5. Whenever a human-proofread PG, Wikisource, or TEI edition exists or arrives later, WEMI automatically outranks `OcrText` as the canonical manifestation.

---

## Multi-Volume Work Handling (e.g., *Melmoth the Wanderer*, `wd:Q1475956`)

Some canonical pre-1850 novels (like Charles Robert Maturin's *Melmoth the Wanderer*, 1820, PG `#53685–53688`) exist in Project Gutenberg only as separate volume files (`Vol. 1`–`Vol. 4`) with no complete 1-volume PG release. Two clean remedies:
1. Prefer a complete 1-volume edition from **Wikisource / Standard Ebooks / OTA** whenever available.
2. When no single-file complete edition exists, support an explicitly labeled **assembled multi-volume manifestation** (`assembled_pg:wd:Q1475956`, recording each constituent volume `pg:53685..53688` in provenance) so full-novel analyses and subcorpora see the complete 240k-word work instead of Vol. 1 alone.
