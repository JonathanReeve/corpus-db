# Multi-Tier WEMI Deduplication & Work Merging in Corpus-DB v2

> **Technical & Methodological Record** — Documenting how Corpus-DB v2 reconciles 115,000+ textual manifestations across 65 heterogeneous literary archives into canonical IFLA LRM / BIBFRAME **Works** without double-counting editions, translations, or split volumes.

---

## 1. Why Literary Corpus Deduplication Is Hard

Computational literary studies routinely suffer from silent duplication bias:

1. **Multi-archive overlap:** The same novel or play appears simultaneously in Project Gutenberg, COST ELTeC, DraCor, English Wikisource, Chawton House *Novels Online*, ECCO-TCP, and Open Editions—often with different orthography, modernized punctuation, or TEI P5 editorial apparatus.
2. **Intra-archive duplication in Project Gutenberg:** Project Gutenberg frequently hosts multiple catalog numbers for the same work:
   - Separate proofreadings or 1st vs. 5th editions (e.g., `pg:3942` and `pg:9869` for Musset's *The Confession of a Child of the Century*; `pg:24470` and `pg:15991` differing only by a comma in *Japhet, in Search of a Father*).
   - **Transatlantic UK vs. US re-titlings** of the exact same novel (e.g., Anthony Hope's *Beaumaroy Home from the Wars* `pg:39547` vs. *The Secret of the Tower* `pg:10057`; Sax Rohmer's *The Return of Dr. Fu-Manchu* `pg:1183` vs. *The Devil Doctor* `pg:19142`; G. A. Henty's *The Boy Knight* `pg:13354` vs. *Winning His Spurs* `pg:12308`).
   - Missing or inconsistent author attributions on one duplicate (`pg:10448` vs. `pg:58414` for William Wells Brown's *The Anti-Slavery Harp*).
   - Fragmented multi-volume uploads alongside complete editions (e.g., *Wacousta* `pg:4719`/`4720`/`4911`/`4912` vs. complete `wikisource:wacousta`; *Melmoth the Wanderer* Vols. 1–4 `pg:53685`–`53688`).
3. **Cross-language translations & ligatures:** Translations of canonical classics (e.g., Latin *Aeneid* `wd:Q60220` vs. English *The Æneids of Virgil* `pg:29358` / `pg:73488`, or Spanish *One Thousand and One Nights* `wd:Q8258` vs. English *The Arabian Nights Entertainments* `pg:5668`) defeat naive string matching and lexical shingling.
4. **Dangerous false positives:** Aggressive deduplication risks merging distinct works that look superficially similar—multi-volume siblings (*The Moths of the British Isles* Vol. 1 vs. Vol. 2), synoptic biblical texts (Gospel of Luke vs. Gospel of Mark), formulaic pulp serials by the same author, or omnibus collections containing a single novella.

Corpus-DB v2 solves this by adopting the **IFLA LRM / BIBFRAME WEMI** data model (*Work → Expression → Manifestation*) paired with a **five-tier alignment and auditing pipeline** that preserves every upstream manifestation while merging duplicate Works only under strict, verifiable guardrails.

---

## 2. The Five-Tier Deduplication Architecture

### Tiers 1–4: Ingestion-Time `WorkAligner` (`crates/corpus-ingest/src/tei_ingest.rs`)
Whenever a new TEI P5 corpus is ingested against an existing snapshot, an in-memory four-tier aligner attempts to link each incoming manifestation to an existing canonical Work before creating a new Work:

| Tier | Signal | Normalization / Threshold | Typical Catches |
|---:|---|---|---|
| **1** | **Wikidata QID** | Exact match on canonical Work QID (`wd:Q...`, rejecting edition-level QIDs via richness heuristic) | DraCor, ELTeC, Wikisource, and PG works linked to the same Wikidata entity |
| **2** | **Author + Title** | NFKD diacritic folding, ligature expansion, subtitle stripping, author surname match | Editions lacking Wikidata QIDs whose normalized author & title match |
| **3** | **64-Hash MinHash LSH** | 5-word shingle MinHash Jaccard similarity on cleaned `bodymatter` | Re-titled editions, spelling variants, and editions with missing/divergent author strings |
| **4** | **Unique Title** | Exact normalized title when unambiguous across the snapshot | Anonymous or pseudonymous works with distinctive titles |

**Empirical results from recent TEI ingestion runs:**
- **English Wikisource Literature (1,785 TEI works):** **1,070 aligned** to existing canonical Works (`271` by QID, `700` by author+title, `82` by MinHash LSH, `17` by unique title) and **715** net-new canonical Works created. Where a complete single-volume Wikisource TEI edition aligned with split PG volumes (e.g., `wd:Q7958875` *Wacousta*, 1832), the complete `gold_tei` edition was automatically promoted to #1 manifestation.
- **Chawton House *Novels Online* (77 TEI novels):** **5 aligned** to existing Works (`3` by MinHash LSH, `1` by author+title, `1` by unique title) and **72** net-new early women's novels created.
- **ECCO-TCP & Evans-TCP OAI-PMH backfill (7,485 records):** Enriching placeholder TEI titles/authors from Oxford LLDS OAI-PMH allowed **714 duplicate ECCO/Evans stubs** to merge cleanly into existing canonical Works.

---

### Tier 5: Post-Hoc Neural Embedding + MinHash Duplicate Auditing (`tools/audit_embedding_duplicates.py`, `tools/merge_embedding_duplicates.py`)

Because Corpus-DB v2 embeds cleaned `bodymatter` for **63,317 canonical Works** into 1024-dimensional unit vectors using **`Qwen/Qwen3-Embedding-0.6B`**, we can perform an **exact all-pairs cosine similarity scan** across all ~2.0 billion Work pairs in ~27 seconds (chunked upper-triangular BLAS matrix multiplication), then cross-verify every high-similarity pair (`cos_sim ≥ 0.96`) against 64-hash MinHash Jaccard, word-count ratio, author surname, title token Jaccard, and language.

#### Full Corpus Audit Breakdown (`63,317` embedded works, `47,121` pairs with `cos_sim ≥ 0.96`)

| Similarity Band | Pairs | | Category (`cos_sim ≥ 0.96`) | Total Pairs | At `≥ 0.99` |
|---|---:|---|---|---:|---:|
| `≥ 0.99` | 263 | | `DISTINCT_SEMANTIC_TWIN` | 41,972 | 70 |
| `0.98–0.99` | 980 | | `SAME_TITLE_DIFF_EDITION` | 4,424 | 3 |
| `0.97–0.98` | 7,335 | | `HIGH_TEXT_OVERLAP` (`mh 0.25–0.60`) | 301 | 24 |
| `0.96–0.97` | 38,543 | | `EXACT_TEXT_DUP` (`mh ≥ 0.60`) | 274 | 151 |
| | | | `CROSS_LANG_TRANSLATION` | 113 | 0 |
| | | | `MULTI_VOLUME_SIBLING` | 22 | 0 |
| | | | `SAME_AUTHOR_99_TWIN` | 15 | 15 |

#### Key Methodological Finding: Why Cosine Similarity Alone Is Not Enough
Even at `cos_sim ≥ 0.99`, **embeddings alone produce ~28% false positives** if merged blindly:
- **Multi-volume siblings:** *The Moths of the British Isles* Vol. 1 vs. Vol. 2 (`pg:41782` vs. `pg:41920`) has `cos_sim = 0.9942`, yet `MinHash = 0.02`.
- **Synoptic / parallel works:** Gospel of Luke vs. Gospel of Mark (`pg:12502` vs. `pg:12501`) reaches `cos_sim = 0.9900`, `MinHash = 0.02`.
- **Anthology containment:** Balzac's *Parisians in the Country* (74k words, `pg:7929`) contains *L'illustre Gaudissart* (13k words, `wd:Q3204007`) at `cos_sim = 0.9999`, `MinHash = 0.20` (5.7× word-count ratio — distinct bibliographic units).
- **Upstream PG catalog collisions:** Two completely unrelated PG catalog IDs (`pg:77080` *Collected writings of Clarence Flynn* vs. `pg:77077` *The Russian road to China*, both exactly 89,999 words) share `cos_sim = 1.0000, MinHash = 1.00` due to an upstream PG file collision—caught and flagged rather than blindly merged!

#### Strict Precision Guardrails (`tools/merge_embedding_duplicates.py`)
Combining **neural embeddings + MinHash + bibliographic checks** achieves near-100% precision across three explicit merge tiers:

1. **Tier A — Exact Text Duplicates (`162` edges):** `cos_sim ≥ 0.985`, `MinHash ≥ 0.75`, word-count ratio `≥ 0.85`, same language (or untitled duplicate), and author match or title overlap `≥ 0.35` (rejects upstream PG unrelated-book collisions).
2. **Tier B — Revised / Re-proofread Editions (`33` edges):** `cos_sim ≥ 0.985`, `MinHash ≥ 0.45`, word-count ratio `≥ 0.75`, same language, title token Jaccard `≥ 0.55`, and matching (or missing) author.
3. **Tier C — Verified Cross-Language Translations (`4` edges):** `cos_sim ≥ 0.970`, distinct languages, one side a canonical `wd:Q...` Work and the other `w:pg:...`, word-count ratio `≥ 0.45`, author/alias match, and explicit exclusion of retellings/adaptations/selections (`"retold"`, `"wit and wisdom"`, `"tales from"`, `"abridged"`).
4. **Global Safety Invariants:** Never merge two distinct canonical `wd:Q...` Works (directly or transitively via union-find); never merge multi-volume siblings (`Vol. 1` vs. `Vol. 2`).

#### Verified Merge Results (v1 Audit: `corpora/enrichment/embedding-merges-v1.ndjson`)
- **196 duplicate loser Works** safely merged into **191 canonical surviving Works** (zero data loss: all manifestations, expressions, agents, subjects, and download counts are re-homed onto the surviving canonical Work; `best_manifestation_id` is recomputed by `quality_rank DESC, word_count DESC`).
- **Rejected cleanly:** 5 upstream PG body collisions, 161 multi-volume siblings, 692 distinct Wikidata QID pairs, and 46,064 non-duplicate semantic neighbors.

#### Notable Case Studies Caught by Tier 5
- **UK vs. US re-titled novels (invisible to title-matching):**
  - Anthony Hope: *Beaumaroy Home from the Wars* (`pg:39547`) → *The Secret of the Tower* (`pg:10057`), `cos = 0.9963, mh = 0.92`
  - Sax Rohmer: *The Return of Dr. Fu-Manchu* (`pg:1183`) → *The Devil Doctor* (`pg:19142`), `cos = 0.9946, mh = 0.91`
  - Irvin S. Cobb: *The Red Glutton* (`pg:61177`) → *Paths of Glory* (`pg:10798`), `cos = 0.9976, mh = 0.86`
  - G. A. Henty: *The Boy Knight* (`pg:13354`) → *Winning His Spurs* (`pg:12308`), `cos = 0.9943, mh = 0.91`
- **Cross-language translations missed by ligatures/aliases:**
  - Virgil: *The Æneids of Virgil* (`pg:29358`, `pg:73488`) → `wd:Q60220` (*Aeneid*), `cos = 0.9780`
  - *The Arabian Nights Entertainments* (`pg:5668`) → `wd:Q8258` (*One Thousand and One Nights*), `cos = 0.9778`
  - Shakespeare: *Julius Caesar* (`pg:9875`) → `wd:Q215750` (*Julius Caesar*), `cos = 0.9709`
- **Revised editions & missing-author duplicates:**
  - Alfred de Musset: *The Confession of a Child of the Century* (`pg:9869` → `pg:3942`), `cos = 0.9944, mh = 0.52`
  - William Wells Brown: *The Anti-Slavery Harp* (`pg:58414` → `pg:10448`, rescuing the missing author link), `cos = 0.9943, mh = 0.59`

---

## 3. Reproducibility & Audit Artifacts

Every automated merge is logged with exact similarity scores, MinHash Jaccard, tier, winner/loser IDs, and titles:
- Audit scan: `tools/audit_embedding_duplicates.py` → `corpora/enrichment/embedding-duplicates-audit.ndjson`
- Guarded merger: `tools/merge_embedding_duplicates.py` → `corpora/enrichment/embedding-merges-v1.ndjson`
- Ingestion-time 4-tier aligner: `crates/corpus-ingest/src/tei_ingest.rs` (`WorkAligner`)
