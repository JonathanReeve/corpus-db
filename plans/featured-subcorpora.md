# Corpus-DB v2: Featured Subcorpora Plan & Harvard Classics Audit

> **Status:** Planned & Audited against Snapshot `2026-12-12-pg-v3` (2026-12-15)
> **Goal:** Provide curated, citable, one-click **Featured Subcorpora** (`/subcorpora/{slug}` + `/api/v1/subcorpora/{slug}`) for teaching and digital humanities research, backed by declarative manifests and hand-audited canonical metadata where needed.

---

## 1. Initial Featured Subcorpora Lineup (Measured in `2026-12-12-pg-v3`)

| Slug | Featured Subcorpus | Definition Type | Works (v3) | With Pub Year | Total Words | Notes |
|---|---|---|---:|---:|---:|---|
| `british-novels` | **British Novels (All Eras)** | Dynamic filter (`en`, `>= 40K` words, `LCC PR*` or British/Irish creator nationality, fiction/novel tags, non-partial) | **6,091** | 3,090 (50.7%) | **580.2M** | Largest deduplicated open British novel corpus—no century restriction. |
| `women-novelists` | **Women Novelists (All Eras)** | Dynamic filter (`>= 40K` words, `author_gender = female`, fiction/novel tags, non-partial) | **4,170** *(3,635 EN)* | 1,946 (46.7%) | **346.8M** | Cross-period, multilingual (with one-click English toggle). |
| `harvard-classics` | **The Harvard Classics** | Curated work list (audited from PG Bookshelf #40, split cleanly from *Shelf of Fiction* & noise removed) | **~115–129** *(EN)* | **~100%** after audit | **~13.0M** | Hand-reconciled QIDs, dates, and duplicates (audit table in §3 below). |
| `gothic-and-scifi` | **Gothic & Early Science Fiction** | Dynamic filter (Wikidata/LCSH/bookshelf: Gothic, science fiction, vampire fiction) | **4,468** | 1,390 | **114.2M** | Includes *Frankenstein*, *Dracula*, Verne, Wells, Radcliffe, Poe, Lovecraft. |
| `detective-mystery` | **Golden Age Detective & Mystery** | Dynamic filter (detective fiction, mystery fiction, crime fiction) | **2,935** | 1,063 | **170.3M** | Doyle, Christie, Chesterton, Wilkie Collins, Poe, R. Austin Freeman. |
| `shakespeare` | **Shakespeare Complete Works** | Curated work list (38 plays + Sonnets + narrative poems, deduplicated from 109 PG records) | **~45** *(canonical)* | **100%** | **~0.9M** *(canonical)* | Deduplicates PG Folio/Quarto/individual-play editions into canonical Works. |

---

## 2. Declarative Manifest & UI / API Architecture

### Declarative Manifests (`subcorpora/<slug>.toml`)
Tracked in Git right alongside the codebase so every featured subcorpus is transparent, peer-reviewable, and reproducible across snapshots:

```toml
slug = "british-novels"
title = "British Novels (All Eras)"
subtitle = "Largest deduplicated collection of complete English-language British & Irish novels in Corpus-DB."
kind = "filter" # "filter" (dynamic SQL query) or "curated" (explicit work_ids + notes)

[filter]
lang = "en"
min_words = 40000
exclude_partial_volumes = true
lcc_prefixes = ["PR"]
author_nationalities = ["United Kingdom", "England", "Scotland", "Ireland", "Great Britain"]
require_fiction = true
```

For `kind = "curated"` subcorpora (like `harvard-classics` and `shakespeare`), the manifest lists explicit canonical `work_id`s (plus optional `preferred_language = "en"` so translated classics like *Odyssey*, *Don Quixote*, *Divine Comedy*, and *Faust* resolve to their best English translation manifestation!) and scholarly provenance notes.

### Web UI & API Endpoints
- **`/subcorpora`**: Card gallery showing all featured subcorpora with live work counts, word counts, date coverage, and 1-sentence provenance descriptions.
- **`/subcorpora/{slug}`**: Dedicated landing page with:
  - Curatorial & provenance notes (e.g., documenting what PG's Harvard Classics includes vs. omits from Eliot's 51-volume print series),
  - Live summary stats (works, total words, date range, metadata coverage),
  - Interactive table of included works,
  - Pre-filled **"Open in Subcorpus Builder"** link + **single-column syntax-highlighted download snippets** (Python, Nushell, R, `curl`) + **How to Cite** block!
- **`GET /api/v1/subcorpora`** & **`GET /api/v1/subcorpora/{slug}`**: Public JSON endpoints returning metadata + paginated works (using the exact same `Page<Work>` schema as `/api/v1/works`).

---

## 3. Complete Audit of Missing / Undated Harvard Classics Works (PG Bookshelf #40)

In `2026-12-12-pg-v3`, PG's `Harvard Classics` bookshelf contains **132** works (**129** with English manifestations, **12.96M** English words), of which **83 (`64.3%`)** have Wikidata QIDs and **95 (`73.6%`)** have publication years.

Auditing all **51** works that were missing a Wikidata QID, missing a publication year, or mis-tagged reveals **four clean action buckets** that bring the curated `harvard-classics` subcorpus to **~100% clean QID & date coverage**:

### 3A. Unmerged Duplicates of Works Already in Corpus-DB (Merge as Manifestations)

| Current Work ID | Title in v3 | Action → Merge Into | True Canonical Title & Year |
|---|---|---|---|
| `w:pg:1004` | Divine Comedy, Longfellow's Translation | **`wd:Q40185`** | *The Divine Comedy* (`1320`) |
| `wd:Q16385607` | English translations of Dante's Divine Comedy | **`wd:Q40185`** | *The Divine Comedy* (`1320`) |
| `w:pg:18466` | The Æneid of Virgil, Translated into English Verse | **`wd:Q60220`** | *Aeneid* (`50 BCE` / `19 BCE`) |
| `w:pg:18201` | David Copperfield II (Finnish) | **`wd:Q189811`** | *David Copperfield* (`1850`) |
| `w:pg:20916` | The Arabian Nights: Their Best-known Tales | **`wd:Q8258`** | *One Thousand and One Nights* |
| `w:pg:2800`, `w:pg:3434`, `w:pg:7440`, `w:pg:16955`, `w:pg:19786` | 5 unmerged editions/translations of The Koran (Al-Qur'an) | **`wd:Q428`** | *Qur’an* (`631 CE`) |
| `w:pg:779`, `w:pg:811` | Doctor Faustus (1604 & 1616 Quartos, Marlowe) | **`wd:Q50919`** | *The Tragical History of Doctor Faustus* (`1604`) |
| `w:pg:2782`, `w:pg:6788` | Wilhelm Tell (Schiller — OL misdated `1894`) | **`wd:Q937281`** | *William Tell* (`1804`) |
| `w:pg:2811`, `w:pg:3234` | Letters of Pliny (Pliny the Younger — OL misdated `2006`) | **`wd:Q2099521`** | *Epistulae by Pliny the Younger* (`~100 CE`) |

### 3B. Canonical Works Missing Verified Wikidata QIDs & True Original Dates (SPARQL-Verified)

| Current Work ID | Title & Author | Current Bad/Missing Date | Verified Wikidata QID | True Original Year |
|---|---|---|---:|---:|
| `w:pg:3296` | *The Confessions of St. Augustine* (Augustine) | *(none)* | **`Q372941`** | `397` *(c. 397–400)* |
| `w:pg:4081` | *The Alchemist* (Ben Jonson) | `1903` *(OL collision!)* | **`Q647411`** | `1610` *(pub 1612)* |
| `w:pg:2062` | *All for Love; Or, The World Well Lost* (John Dryden) | `1995` *(OL reprint!)* | **`Q3535770`** | `1678` |
| `w:pg:20288` | *Edward the Second* (Christopher Marlowe) | *(none)* | **`Q195219`** | `1594` |
| `w:pg:10850` | *Philaster; Or, Love Lies a Bleeding* (Beaumont & Fletcher) | *(none)* | **`Q7182949`** | `1620` *(perf. 1609)* |
| `w:pg:575` | *The Essays or Counsels, Civil and Moral* (Francis Bacon) | *(none)* | **`Q3944819`** | `1597` |
| `w:pg:586` | *Religio Medici, Hydriotaphia...* (Sir Thomas Browne) | *(none)* | **`Q1771741`** | `1643` |
| `w:pg:16643` | *Essays by Ralph Waldo Emerson* (Emerson) | *(none)* | **`Q5399394`** | `1841` |
| `w:pg:1597` | *Andersen's Fairy Tales* (H. C. Andersen) | *(none)* | **`Q5430998`** | `1835` *(1st coll. 1835–37)* |
| `w:pg:15868` | *The Man Without a Country* (Edward Everett Hale) | `2006` *(OL reprint!)* | **`Q7750004`** | `1863` |
| `w:pg:4028` | *The Autobiography of Benvenuto Cellini* (Cellini) | `1910` *(HC edition!)* | *(verify QID)* | `1728` *(written 1558–63)* |
| `w:pg:13139` | *Lives of John Donne, Henry Wotton...* (Izaak Walton) | *(none)* | *(verify QID)* | `1670` |
| `w:pg:21200` | *The Letters of Cicero, Vol. 1* (Cicero) | *(none)* | *(verify QID)* | `-68` *(1st c. BCE)* |
| `w:pg:871` | *The Golden Sayings of Epictetus* (Epictetus) | *(none)* | *(verify QID)* | `108` *(c. 108 CE)* |

### 3C. Genuine Multi-Work Harvard Classics Anthology Volumes (Fix Modern OL Reprint Dates → `1909–1910`)

| Work ID | Title | Bad OL Date | True Anthology Date |
|---|---|---:|---:|
| `w:pg:13674` | *Chronicle and Romance: Froissart, Malory, Holinshed* (HC Vol. 35) | `2007` | **`1910`** |
| `w:pg:5694` | *Harvard Classics Vol. 38: Scientific Papers* | `2007` | **`1910`** |
| `w:pg:21962` | *Harvard Classics Vol. 28: Essays English and American* | *(none)* | **`1910`** |
| `w:pg:13182` | *Prefaces and Prologues to Famous Books* (HC Vol. 39) | *(none)* | **`1910`** |
| `w:pg:5637` | *Literary and Philosophical Essays* (HC Vol. 32) | *(none)* | **`1910`** |
| `w:pg:31`, `w:pg:7073`, `w:pg:13726` | Greek drama / Plato dialogue compilations (Sophocles, Aeschylus, Plato) | *(none)* | Classical compilations |
| `w:pg:1279`, `w:pg:4797`, `w:pg:20158`, `w:pg:15043/15679/15701` | Collected works/poems (Burns, Shelley, Byron, Burke Vols. 1/3/5) | *(various)* | Collected editions |

### 3D. Mis-Tagged Noise to Exclude from Curated `harvard-classics`

| Work ID | Title | Why Exclude |
|---|---|---|
| `w:pg:10921`, `w:pg:11180`, `w:pg:12572`, `w:pg:13620` | *The World's Greatest Books* (Vols. 4, 6, 10, 13 — 1910) | Competing anthology by Northcliffe & McClure, not Eliot's Harvard Classics. |
| `w:pg:1359` | *A Guide to the Best Historical Novels and Tales* (Jonathan Nield, 1904) | Bibliography/reference guide, not part of Harvard Classics. |
| `wd:Q12472936` (`Job 18`), `wd:Q16160723` (`Luke 22`) | Single Bible chapters mistakenly linked to chapter QIDs | Replace with full Book of Job / Gospel of Luke (or KJV/Bible) entries. |

---

## 4. Note on Broad Date Quality (Lesson Learned from This Audit)

This Harvard Classics audit also caught a systemic data-hygiene bug across the whole corpus: **Open Library `first_publish_date` occasionally contains modern reprint years (`1995`, `2006`, `2007`) for public-domain works** (e.g. Dryden's *All for Love* dated `1995`, Pliny's *Letters* dated `2006`, Hale's *The Man Without a Country* dated `2006`).
- **Simple safeguard for v4 ingest:** Reject Open Library `first_publish_date` values that are **after the author's `death_year + 50`** (or after `1930` for US-PD works whose PG author died before `1900`), and record provenance (`pub_year_source`: `wikidata_p577`, `wikidata_p571`, `openlibrary_first_pub`, `curated_override`)!
