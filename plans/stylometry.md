# Plan: Corpus-Wide & Narrative-Time Stylometry for Corpus-DB v2

> **Goal:** Add a scholarly, reproducible, state-of-the-art stylometry layer to Corpus-DB v2 supporting both **corpus-wide authorial fingerprinting / attribution / verification** (across works and subcorpora) and **intra-work chapter & rolling-window stylometry** (to trace stylistic trajectories across narrative time and attribute collaborative works like Dickens & Collins's *No Thoroughfare*).

---

## 1. State-of-the-Art Literature & Methodological Grounding

Classical stylometry began with **Burrows's Classic Delta** (Burrows 2002) over the 100–500 Most Frequent Words (MFWs), standardized by corpus z-scores and compared via Manhattan distance. Over the last decade—synthesized in the computational stylistics literature cataloged by the [Zotero Stylometry Bibliography](https://www.zotero.org/groups/643516/stylometry_bibliography) and implemented in [`computationalstylistics/stylo`](https://github.com/computationalstylistics/stylo)—several decisive empirical advances have established the modern standard:

| Method / Finding | Reference | Core Insight & Implication for Corpus-DB |
|---|---|---|
| **Cosine (Würzburg) Delta** | Evert et al. (2017), *DSH*, "Understanding and explaining Delta measures for authorship attribution" | Decouples Delta into *feature selection × z-score scaling × vector length normalization*. Applying L2 normalization (cosine distance over z-scored MFWs) dramatically outperforms Classic Manhattan Delta and stabilizes accuracy as MFW increases to **1,000–2,000 MFWs** (where Classic Delta degrades from outlier content words). **Default primary distance metric.** |
| **MFW Range & Culling (`stylo`)** | Eder, Rybicki & Kestemont (2016), *R Journal*, `stylo` | Rather than fixing a single arbitrary MFW cutoff, `stylo` sweeps `mfw = 100..2000` (e.g., 100, 300, 500, 1000, 2000) with **culling** (`0%–20%`, requiring a feature to appear in at least *k*% of texts so character names and one-off topical words don't hijack attribution) and **pronoun deletion** toggle (removing `he/she/I/you` when controlling for 1st- vs. 3rd-person narrative perspective!). |
| **Character *n*-grams & Multi-Feature Fusion** | Stamatatos (2009); Kestemont (2014); PAN Shared Tasks | Character 3-grams and 4-grams capture morphology, punctuation rhythm, and spelling habits, remain robust in inflected languages (French, German, Russian, Greek, Latin in Corpus-DB!), and degrade much more gracefully on shorter chapters than word unigrams alone. |
| **Syntactic / POS *n*-grams** | Argamon et al.; Hirst & Feiguina (2007) | POS bigrams/trigrams and dependency-relation profiles isolate *grammatical* style independent of topic/vocabulary. **Corpus-DB advantage:** we already have full `en_core_web_lg` SpaCy Parquet token tables for **15,660 works (1.596B tokens)** with exact `pos`, `tag`, `morph`, `dep`, and `lemma` columns! |
| **Sample Size Floor** | Eder (2015), *DSH*, "Does size matter? Authorship attribution, small samples, big problem" | MFW Delta stabilizes around **~5,000 words** (minimum ~2,500w for prose). Single chapters are often 1,200–4,500 words, so chapter-level attribution must **always report sample-size confidence warnings** and be paired with **sliding windows** and **character *n*-gram / SVM / NSC** classifiers. |
| **Rolling Stylometry** | Eder (2016), *DSH*, "Rolling stylometry" (`stylo::rolling.classify()` & `rolling.delta()`) | Slides overlapping fixed-length windows (e.g., 3,000–5,000 words, step 500–1,000 words) across a text and classifies each window via **Rolling SVM**, **Rolling NSC (Nearest Shrunken Centroids)**, and **Rolling Cosine Delta** against candidate author reference sets. Reveals exact "stylistic takeovers" in collaborative works. |
| **General Imposters (GI)** | Koppel & Winter (2014); Kestemont et al. (2016) (`stylo::imposters()`) | Turns open-set authorship verification into a statistically calibrated test: over $R = 100$ iterations, randomly samples 50% of features and a pool of distractor authors ("imposters") and measures the fraction of iterations where candidate $A$ beats every imposter. Yields a calibrated score $p \in [0, 1]$ with an explicit **indecision zone** (`p1..p2`) rather than forced nearest-neighbor guesses. |
| **Contrastive Vocabulary (Craig's Zeta)** | Burrows (2007); Craig & Kinney (2009); Schöch (2018) | Identifies mid-frequency words that distinguish Author A from Author B (or Early vs. Late chapters) by comparing document-segment presence proportions rather than raw means—highly interpretable for literary criticism. |
| **Stylometry vs. LLM Embeddings (Residualization)** | **Levchenko (2026)**, *JCLS*, "Stylometry or Embeddings? Authorship Attribution for Russian and Italian Poetry" ([Zotero `85V66JHT`](https://www.zotero.org/groups/643516/stylometry_bibliography/items/85V66JHT)) | Shows via a progressive residualization waterfall that neural embeddings largely compress orthographic/lexical distributions already exploited by classical stylometry, while differing in how they weight lexical, semantic, and historical variation. **Corpus-DB advantage:** we already have 1024-d `Qwen3-Embedding-0.6B` vectors for 63,317 works, enabling side-by-side **Stylistic Neighbors vs. Semantic Neighbors** and **topic-residualized style similarity** (cf. Wegmann et al. 2022, *"Same Author or Just Same Topic?"*). |

---

## 2. Recommended Feature Sets & Distance Parameters

To match `computationalstylistics/stylo` best practices while leveraging Corpus-DB's existing SpaCy and neural-embedding infrastructure, we support four composable feature representations:

1. **`mfw_word` (Primary — Classical & Würzburg Delta):**
   - Lowercased alphabetic tokens (preserving apostrophes in contractions like `don't`, stripping punctuation into an optional separate `punct` channel).
   - Default corpus vocabulary: **top 2,000 MFWs** stored per work/chapter, so any MFW slice (`100`, `200`, `500`, `1000`, `2000`) can be evaluated instantaneously at query time without re-tokenizing!
   - Optional **culling** (`0%`, `10%`, `20%` corpus document frequency) and **pronoun masking** (`exclude_pronouns: bool` to decouple 1st- vs. 3rd-person narration from authorial voice).
2. **`char_ngrams` (Short-chapter & Multilingual Robustness):**
   - Top **3,000–5,000 character 3-grams and 4-grams** (space-preserving, e.g., `_th`, `the`, `he_`, `ing`, `,_a`). Essential for chapters under 2,500 words and for Corpus-DB's non-English TEI corpora (ELTeC, DraCor French/German/Russian/Spanish, Perseus Greek/Latin).
3. **`syntax_spacy` (Topic-Free Syntactic Fingerprint, EN works with SpaCy):**
   - Extracted directly from `annotations/blobs/<sha>.parquet` (15,660 works already annotated, zero re-parsing!):
     - Top 500 UPOS + PTB tag bigrams/trigrams (`DT_JJ_NN`, `IN_DT_NN`, `PRP_VBD_RB`)
     - Top 200 dependency relation frequencies (`nsubj`, `advcl`, `prep`, `relcl`, `parataxis`)
     - Punctuation & structural metrics (sentence length distribution, comma/semicolon/dash/exclamation rates, dialogue quotation fraction, lexical richness / MATTR-500).
4. **Distance & Attribution Engines:**
   - **Cosine (Würzburg) Delta** *(default)*: $\mathbf{z}_{ij} = \frac{f_{ij} - \mu_j}{\sigma_j}$, then $\Delta_{\cos}(A, B) = 1 - \frac{\mathbf{z}_A \cdot \mathbf{z}_B}{\|\mathbf{z}_A\|_2 \|\mathbf{z}_B\|_2}$.
   - **Burrows's Classic Delta**: $\Delta_B(A, B) = \frac{1}{N} \sum_{j=1}^{N} |z_{Aj} - z_{Bj}|$.
   - **Eder's Delta** (rank-weighted): $\Delta_E(A, B) = \frac{1}{N} \sum_{j=1}^{N} |z_{Aj} - z_{Bj}| \cdot \frac{N - j + 1}{N}$.
   - **Supervised Linear SVM & Nearest Shrunken Centroids (NSC / Tibshirani)** with L2-normalized z-scores (for rolling & chapter-level collaborative attribution, directly matching `stylo::rolling.classify()`).
   - **General Imposters (`GI`)** verification ($R = 100$ random feature/imposter subsamples) for disputed/anonymous texts.
   - **Bootstrap Consensus Tree** (aggregating Ward/UPGMA hierarchical clusters across `MFW ∈ {100, 200, 300, 500, 1000, 1500, 2000}`, 50% majority-rule consensus, matching `stylo`'s signature visualization).

---

## 3. Chapter-Level & Narrative-Time Stylometry

A core goal is analyzing **how style evolves across narrative time** within a work—and detecting authorship shifts in collaborative works.

### 3.1 Two Complementary Units of Analysis
1. **Structural Chapters / Acts / Scenes** (from `segments_blob_sha256`, bodymatter only; optional flag to include substantive narrative prologues/overtures like *No Thoroughfare*'s 2,139-word *The Overture* while automatically skipping structural divider stubs `< 300 words` like 2-word `ACT I.` headings).
   - Every chapter is annotated with `segment_idx`, `title`, `word_count`, normalized narrative position $t \in [0, 1]$, and a reliability badge (`high ≥ 4,000w`, `medium 2,000–3,999w`, `short < 2,000w` per Eder 2015).
2. **Rolling Fixed-Length Windows** (Eder 2016):
   - Default `window_words = 3,000` (configurable `2,000` / `5,000`), `step_words = 500`, aligned to sentence/segment boundaries so every window maps cleanly onto chapter markers on the x-axis.
   - Eliminates chapter-length variance when plotting stylistic trajectories or collaborative attribution curves!

### 3.2 Concrete Benchmark Case Studies Already in Corpus-DB
We verified that Corpus-DB already contains both the collaborative target texts **and** massive solo training baselines for each co-author:

| Work (`work_id`) | Authors | Length & Structure in Corpus-DB | Solo Training Baselines in Corpus-DB | Ground-Truth Authorship / Research Question |
|---|---|---|---|---|
| ***No Thoroughfare*** (1867, `wd:Q7045074`) | Dickens & Wilkie Collins | 47,638w; Overture (2,139w) + 12 substantive scenes across Acts I–IV (1,235–6,168w each) | Dickens: 90 works (7.45M w); Collins: 50 works (4.78M w) | Known ground truth (Dickens's letter / Tabata): **Overture = Dickens**, **Act I = Joint**, **Act II = Collins**, **Act III = Dickens**, **Act IV = Joint**. Ideal gold-standard calibration test! |
| ***The Lazy Tour of Two Idle Apprentices*** (1857, `w:pg:888`) | Dickens & Collins | 40,046w; 5 chapters | Dickens (90) vs. Collins (50) | Chapter-by-chapter alternating collaboration with known division of hands. |
| ***The Perils of Certain English Prisoners*** (1857, `w:pg:1406`) | Dickens & Collins | 19,377w; 3 chapters | Dickens (90) vs. Collins (50) | Ch. 1 & 3 = Dickens; Ch. 2 ("The Prison in the Woods") = Collins. |
| ***The Inheritors*** (1901, `wd:Q7742035`) | Joseph Conrad & Ford Madox Ford | 61,884w; 19 chapters | Conrad: 45 works (2.85M w); Ford: 15 works (964k w) | Classic `stylo` rolling-stylometry benchmark (Eder 2016; Rybicki et al.). |
| ***The Two Noble Kinsmen*** (1613, `wd:Q53590`) | Shakespeare & John Fletcher | 25,684w; 5 Acts / scenes (DraCor + PG) | Shakespeare: 99 works (5.16M w); Fletcher: 27 works (1.50M w) | Canonical Renaissance drama collaboration (Act I & V Shakespeare, middle acts heavily Fletcher). |
| **Intra-novel stylistic drift** (`english-novels`, 14k+ works) | Solo novelists (Austen, Dickens, Eliot, Brontës, etc.) | ~250k+ chapters across 14k novels | Self-baseline (work centroid & author centroid) | Measure **stylistic self-distance over narrative time** ($t \in [0, 1]$): Do opening chapters and climactic endings diverge from a novel's stylistic centroid? Does dialogue density explain intra-novel drift, or does pure narrative function-word style shift? |

### 3.3 Controlling Confounders in Narrative-Time Stylometry
Single-author chapters can drift in MFW space for non-authorial reasons—our pipeline explicitly exposes controls for the three biggest literary confounders:
1. **Dialogue vs. Narration Ratio:** Dialogue spikes 1st/2nd-person pronouns (`I`, `you`, `me`), contractions, and `?`/`!`. Because our SpaCy layer + quotation parser can segment dialogue vs. narration (and `stylo` supports pronoun masking), we compute both **full-chapter** and **pronoun-masked / narration-only** trajectories!
2. **POV / Epistolary Shifts:** E.g. *Bleak House* (alternating Esther Summerson's 1st-person past vs. 3rd-person present narrator) or *The Moonstone* / *The Woman in White* (Collins's multi-narrator witnesses)—a fascinating test of whether authorial signal survives dramatic narrator persona shifts!
3. **Chapter Length Variance:** Always normalize by relative frequency AND pair raw chapter points with fixed-size rolling windows + bootstrap confidence intervals.

---

## 4. Proposed Architecture & Integration into Corpus-DB v2

Following Corpus-DB's immutable snapshot + Parquet + compact binary index design (matching `embeddings_index.bin` and `annotations/`):

### 4.1 Offline Analysis & Precomputation (`tools/stylometry/`)
- **`tools/stylometry/extract_features.py`**
  - Streams `bodymatter` segments from snapshot `blobs/` (plus optional SpaCy Parquet from `annotations/blobs/`).
  - Builds language-scoped corpus vocabularies (`vocab_en_mfw2000.json`, `vocab_en_char4_3000.json`, `vocab_en_syntax500.json`, plus `fr`, `de`, `es`, `it`, `ru`, `el`, `la`).
  - Emits versioned archival Parquet tables under `<snapshot>/stylometry/`:
    - `work_mfw.parquet` — `(work_id, manifestation_id, lang, word_count, mfw_freqs[float32; 2000], char4_freqs[float32; 3000], syntax_freqs[float32; 500])`
    - `chapter_mfw.parquet` — `(work_id, manifestation_id, segment_idx, title, division, word_count, norm_pos, quote_ratio, mfw_freqs[float32; 500])` for all works in `english-novels` + `shakespeare` + DraCor + curated collaborative works.
    - `stylo_index_en.bin` — compact binary index (`CDSM v1`, z-scored L2-normalized MFW-1000 & MFW-2000 vectors, ~15–25 MB for all English works) so `corpus-server` computes **exact Cosine Delta nearest stylistic neighbors in <2 ms**!
- **`tools/stylometry/rolling_attribute.py`**
  - CLI & library implementing **Rolling Cosine Delta**, **Rolling Linear SVM**, **Rolling NSC**, **Chapter-level Attribution**, **General Imposters (`GI`)**, and **Craig's Zeta**.
  - Built-in cross-validation harness: trains on held-out solo works of candidate authors (never leaking target work!), reports 5-fold author attribution accuracy across `MFW ∈ {100, 300, 500, 1000, 2000}` and `char 3/4-grams`, and outputs structured JSON + publication-grade plots.
- **`tools/stylometry/residualize_embeddings.py`**
  - Implements **Levchenko (2026)**'s progressive residualization waterfall comparing `stylo_index_en.bin` (MFW + char *n*-grams + SpaCy syntax) against `exports/embeddings_works.parquet` (`Qwen3-Embedding-0.6B`): computes **pure-style neighbors** vs. **pure-topic (style-residualized) neighbors**!
- **`tools/stylometry/narrative_drift.py`**
  - Measures intra-work stylistic trajectories across all 14k+ English novels (distance of each chapter / decile from the novel's centroid and from the author's solo centroid, before and after controlling for dialogue ratio and pronouns).

### 4.2 Server API & Web UI Integration (Phase 3)
- **REST API endpoints in `crates/corpus-server`:**
  - `GET /api/v1/works/{work_id}/stylometry` — returns top distinctive MFW z-scores ("stylometric fingerprint"), nearest stylistic neighbors (Cosine Delta @ 500/1000/2000 MFW), comparison against semantic `Qwen3-Embedding` neighbors, and chapter-level stylistic drift series!
  - `POST /api/v1/stylometry/compare` — compare any two sets of works/authors (Cosine Delta, Burrows's Delta, Craig's Zeta distinctive words).
  - `GET /api/v1/works/{work_id}/rolling?candidates=authorA,authorB&window=3000&step=500&method=cosine_delta|svm|nsc` — live rolling & chapter-level collaborative attribution data!
- **Web UI features:**
  - On every `/works/{work_id}` page: a **"Stylometric Profile & Nearest Stylistic Neighbors"** card right alongside "Similar Works (Semantic Embeddings)", showing where style and topic agree vs. diverge!
  - Dedicated interactive **`/stylometry`** explorer:
    - **Stylometric Landscape Map** (UMAP/PCA of Cosine Delta z-scores alongside the semantic literary map).
    - **Collaborative & Narrative-Time Trajectory Viewer** (interactive SVG/Canvas chart of chapter-level + rolling-window authorship scores across a work, preloaded with *No Thoroughfare*, *The Lazy Tour*, *The Inheritors*, *The Two Noble Kinsmen*, plus *Bleak House* & *The Moonstone* for narrator-shift demos!).

---

## 5. Phased Implementation Roadmap

### Phase 0 — Structural Prerequisite: DraCor Act/Scene Hierarchy Fix
- Fix nested TEI `<div>` heading preservation in `crates/corpus-ingest/src/tei.rs` so DraCor plays emit `"Act 1, Scene 1"` / `"Act 1, Scene 2"` (and novels with `<div type="part"><div type="chapter">` emit `"Part I, Chapter 1"`).
- Re-segment existing DraCor manifestations in `meta.sqlite` from their stored `tei_blob_sha256` blobs (no re-downloading needed) so drama scene-level & act-level stylometry has clean structural labels.

### Phase 1 — Core Python Stylometry Engine & *No Thoroughfare* Validation
- Implement `tools/stylometry/extract_features.py` and `tools/stylometry/rolling_attribute.py` (pure NumPy/SciPy/scikit-learn + `pyarrow`, matching `stylo` math verbatim; optionally validate against R `stylo` on a 50-work sanity check).
- Run the **gold-standard validation suite**:
  1. **Dickens & Collins — *No Thoroughfare* (`wd:Q7045074`)**, *The Lazy Tour* (`w:pg:888`), *The Perils of Certain English Prisoners* (`w:pg:1406`) — comparing MFW-500, MFW-1000, MFW-2000 Cosine Delta, Classic Delta, char 4-grams, SpaCy syntax, Rolling SVM, Rolling NSC, and General Imposters (`GI`).
  2. **Conrad & Ford — *The Inheritors* (`wd:Q7742035`)** and **Shakespeare & Fletcher — *The Two Noble Kinsmen* (`wd:Q53590`)**.
  3. **Single-author POV stress tests**: *Bleak House* and *The Moonstone* (testing pronoun-masking & narration-only robustness).

### Phase 2 — Corpus-Wide Stylometric Fingerprints, Narrative Drift & Residualization
- Generate `work_mfw.parquet`, `chapter_mfw.parquet`, and `stylo_index_en.bin` across the full snapshot.
- Run **Narrative-Time Stylistic Drift** study across `english-novels` (14k+ works) and **Stylometry-vs-Embeddings Residualization** (Levchenko 2026 waterfall) against our 63k `Qwen3-Embedding-0.6B` vectors.
- Build a Stylometric Literary Map (`maps/map_stylo-english-novels.json.zst` + `maps/map_stylo-british-novels.json.zst`).

### Phase 3 — Live `corpus-server` API & Interactive `/stylometry` Explorer
- Load `stylo_index_en.bin` in `crates/corpus-core` (mirroring `embeddings.rs`), expose `/api/v1/works/{id}/stylometry`, add the Stylistic Neighbors card on `/works/{id}`, and launch the interactive `/stylometry` Narrative-Time & Attribution Explorer UI.

---

## 6. Confirmed Design Decisions & SpaCy Token-Counting Modes

1. **Implementation stack (Confirmed):** Pure-Python implementation of `stylo`'s exact algorithms (`tools/stylometry/`, running inside `nix develop .#nlp` with `numpy`, `scipy`, `scikit-learn`, `pyarrow`, `duckdb`), **plus** an optional `nix develop .#stylo` R shell (`rPackages.stylo`) in `flake.nix` to cross-verify numerical parity against R `stylo` (`dist.wurzburg`, `dist.delta`, `dist.eder`, `rolling.classify`).
2. **Corpus rollout (Confirmed):** Start with **English novels** (`english-novels`, 14k+ works + collaborative test cases like *No Thoroughfare*) in Phases 1–2, then expand to **all texts with SpaCy models across languages** (computing full chapter-level word/POS/lemma frequency tables across every language).
3. **DraCor Act/Scene hierarchy fix (Confirmed & Applied):** `crates/corpus-ingest/src/tei.rs` fixed + `corpus-db resegment-tei` run across all 4,794 DraCor plays.
4. **Zero-Re-Tokenization via SpaCy Parquet + Careful Word-Counting Variants:**
   Because we already store full-pipeline `en_core_web_lg` Parquet token tables (`annotations/blobs/<sha>.parquet`) for **15,660+ works (1.60B tokens)** with `segment_idx`, `division`, `text`, `lemma`, `pos`, `tag`, `morph`, `dep`, `is_alpha`, `is_punct`, we **read chapter-level token counts directly from Parquet** (filtered to `division == 'bodymatter'`, skipping `is_punct` unless punctuation channel is enabled)—no redundant tokenization!

   Because collapsing or preserving morphology and part-of-speech significantly affects English authorship signal (e.g., tense/auxiliary inflections `was/is/were` and `had/have` are strongly authorial, whereas homographs like `that/SCONJ` vs. `that/PRON` vs. `that/DET`, `to/PART` vs. `to/ADP`, `her/PRON` vs. `her/DET`, and `well/ADV` vs. `well/INTJ` vs. `well/NOUN` conflate distinct grammatical functions), our pipeline explicitly supports and benchmarks **four token-counting representations**:

   | Mode | Token Key | What It Preserves / Collapses | Expected Stylometric Behavior |
   |---|---|---|---|
   | **`surface_lower`** *(Stylo baseline)* | `text.lower()` | Preserves exact inflections (`was`, `were`, `said`, `says`); merges homographs across POS | Matches classical `computationalstylistics/stylo` verbatim; strong baseline for English |
   | **`surface_pos`** *(Disambiguated function words)* | `f"{text.lower()}/{pos}"` | Preserves inflections **and** splits POS homographs (`that/SCONJ` ≠ `that/DET` ≠ `that/PRON`; `to/PART` ≠ `to/ADP`; `her/PRON` ≠ `her/DET`; `for/ADP` ≠ `for/SCONJ`) | Highest expected accuracy on English prose — keeps tense/auxiliary rhythm while separating syntactic function! |
   | **`lemma_pos`** *(POS-safe lemmatization)* | `f"{lemma.lower()}/{pos}"` | Collapses inflections *only within the same POS* (`walk/VERB`, `bear/NOUN` ≠ `bear/VERB`, `will/AUX` ≠ `will/NOUN`) | Tests whether morphological normalization helps on shorter chapters or inflected languages without conflating cross-POS homographs |
   | **`syntax_pos_dep`** *(Topic-free grammar)* | `pos` bigrams/trigrams + `dep` labels + punctuation | Strips all lexical content | Pure grammatical style control (resists topic/character-name bleed completely) |
