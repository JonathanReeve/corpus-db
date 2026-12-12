# Bookmark: WEMI Work Reconciliation & Canonical Edition Selection

> [!NOTE]
> Design bookmark for handling duplicate Project Gutenberg editions, split multi-volume editions (e.g., *Pride and Prejudice, Vol. 1* vs. *Pride and Prejudice, Complete*), and cross-corpus upgrades (Standard Ebooks, TCP, DraCor, ELTeC) inside Corpus-DB v2's LRM / BIBFRAME 2.0 RDF model.

---

## 1. The Problem
Because Project Gutenberg spans >50 years of volunteer digitization, a single literary work often appears as multiple PG ebook IDs:
- **Split volumes vs. complete editions:** e.g., *Les Misérables, Volume 1–5* (`pg:48731`–`pg:48735`) alongside *Les Misérables, Complete* (`pg:135`).
- **Older vs. newer / DP-proofread editions:** e.g., an early 1994 plain-text release alongside a modern Distributed Proofreaders HTML5 edition (or later a CC0 Standard Ebooks edition).
- **Abridged / annotated / illustrated variants.**

For computational literary analysis, researchers almost always want **one canonical, complete, highest-quality edition per Work** (avoiding both duplicate counting and partial-volume bias), while still preserving provenance and access to all alternate manifestations.

---

## 2. RDF & WEMI Representation (`<urn:corpus:canonical>` + Per-Source Named Graphs)

Keep **per-source raw RDF untouched** in named graphs (`<urn:corpus:gutenberg>`, `<urn:corpus:wikidata>`, `<urn:corpus:openlibrary>`, `<urn:corpus:standardebooks>`) and materialize the reconciled view in **`<urn:corpus:canonical>`**:

```turtle
GRAPH <urn:corpus:canonical> {
  <https://corpus-db.org/resource/work/wd:Q170583>
      a cdb:Work, bf:Work ;
      dcterms:title "Pride and Prejudice" ;
      owl:sameAs <http://www.wikidata.org/entity/Q170583> ;
      owl:sameAs <https://openlibrary.org/works/OL66554W> ;
      cdb:canonicalManifestation <https://corpus-db.org/resource/manifestation/se:jane-austen_pride-and-prejudice> ;
      cdb:hasExpression <https://corpus-db.org/resource/expression/wd:Q170583:en> .

  <https://corpus-db.org/resource/expression/wd:Q170583:en>
      a lrm:Expression ;
      dcterms:language "en" ;
      cdb:hasManifestation
          <https://corpus-db.org/resource/manifestation/se:jane-austen_pride-and-prejudice> ,
          <https://corpus-db.org/resource/manifestation/pg:1342> ,
          <https://corpus-db.org/resource/manifestation/pg:42671> .

  <https://corpus-db.org/resource/manifestation/pg:42671>
      a cdb:Manifestation, bf:Instance ;
      cdb:isPartialVolume true ;
      cdb:partLabel "Volume 1" ;
      cdb:canonicalScore 120 .
}
```

### Should Wikidata Be the Canonical Work Anchor?
**Yes — as Tier 1 anchor, with clean fallbacks:**
1. **Tier 1 — Wikidata QID (`wd:Q...`):** Best canonical anchor for major literary works (connects PG `P2034`, edition-level `P629`, PG's embedded book Wikipedia URLs, Standard Ebooks, DraCor, ELTeC, VIAF, LCNAF, original publication date, settings, characters).
2. **Tier 2 — Author-Verified Open Library Work Key (`ol:OL...W`):** Essential fallback for the ~85–95% of mid-catalog PG works without Wikipedia/Wikidata articles.
   - **Critical precision safeguard:** Because `ol_dump_works_latest.txt.gz` stores only `/authors/OL...A` IDs (not author names), title-only OL matching can mis-match ambiguous/reused titles (*The Lost Continent*, *The Golden Road*, *The Republic*, *The Last Rose of Summer*).
   - Download Open Library's `ol_dump_authors_latest.txt.gz` (~250 MB) to map `/authors/OL...A` → author surname & birth/death years, and require **author surname agreement** (plus `first_publish_date >= author.birth_year + 10` sanity check when available) before accepting an OL title match OR bridging `OL key → Wikidata P648`.
   - Also mine `ol_dump_editions_latest.txt.gz` for deterministic `gutenberg` source records pointing directly to `/works/OL...W`.
3. **Tier 3 — Normalized Author + Base-Title Cluster (`w:pg:...`):** Strip volume/edition qualifiers (`Vol. 1`, `Volume II`, `Part 1`, `Book 1`, `Tome I`, `Complete`, `Illustrated`, `— Complete`) from titles + match canonical author + verify via **MinHash shingling** so translations/distinct works are never wrongly merged.

---

## 3. Canonical Manifestation Selection Scoring

When multiple manifestations belong to the same `(Work, Expression/language)`:
1. **Complete vs. Partial Volume (hard preference):** Non-partial editions (`!is_partial_volume`, no `Vol. N` / `Volume I` / `Part N` / `Tome N` marker, or explicitly `Complete`) always outrank single-volume splits.
2. **Quality Tier:** `gold_tei` (50) > `gold_se_xhtml` (45) > `dp_html5` (35) > `legacy_pg_html` (20) > `plain_text` (10).
3. **Completeness (word count):** Among non-partial manifestations of equal quality tier, prefer higher word count (favors complete/unabridged editions over excerpts/abridgments, guarded against omnibus bloat).
4. **Recency & Usage tie-breakers:** Newer `issued_date` / higher PG `downloads`.

### API & Subcorpus Ergonomics (Future Refinement)
- `GET /api/v1/works` already exposes `best_manifestation_id` pointing to the canonical edition.
- Add `?canonical_only=true` (default for subcorpus downloads) and `?exclude_partial_volumes=true` filters.
- Track `is_partial_volume` and `part_label` on `manifestations` and emit `cdb:canonicalManifestation` in `<urn:corpus:canonical>`.
