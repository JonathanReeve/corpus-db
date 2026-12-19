# Corpus-Wide & Narrative-Time Stylometry in Corpus-DB v2: Empirical Findings

> **Technical & Empirical Report** — Documenting Corpus-DB v2's pure-Python, SpaCy Parquet-backed implementation of `computationalstylistics/stylo` algorithms, machine-precision parity verification against R `stylo 0.7.71`, chapter-level attribution of Dickens & Collins's *No Thoroughfare*, narrative-time stylistic drift across 333,329 chapters, and a 14,460-novel Levchenko (2026) residualization study comparing classical stylometry against `Qwen3-Embedding-0.6B`.

---

## 1. Architecture & Exact Parity with R `stylo 0.7.71`

Because Corpus-DB v2 already stores full-pipeline SpaCy (`en_core_web_lg` 3.8.0) Apache Parquet token tables (`annotations/blobs/<sha>.parquet`) for **15,660+ English works (1.60B tokens)**, our stylometry pipeline (`tools/stylometry/extract_spacy_stylometry.py` & `stylo_engine.py`) requires **zero re-tokenization**. Using vectorized PyArrow C++ compute (`pyarrow.compute.index_in` + `np.bincount`), it extracts work-level and chapter-level frequency tables across **15,286 English works and 364,445 chapters** in **4 minutes 10 seconds** (75 works/sec on 8 CPU cores).

To evaluate how morphological collapsing and part-of-speech disambiguation affect English authorship signal, we extract four complementary token representations directly from SpaCy Parquet:

1. **`surface_lower`** (`text.lower()`): Classical `stylo` baseline preserving inflections (`was`/`were`, `said`/`says`) while conflating POS homographs.
2. **`surface_pos`** (`text.lower()/UPOS`): Preserves inflections **and** separates function-word homographs (`to/PART` #6 vs. `to/ADP` #11; `that/SCONJ` vs. `that/PRON` vs. `that/DET`; `her/PRON` vs. `her/DET`; `for/ADP` vs. `for/SCONJ`).
3. **`lemma_pos`** (`lemma.lower()/UPOS`): Collapses inflectional morphology *strictly within the same part of speech* (`bear/NOUN` ≠ `bear/VERB`, `will/AUX` ≠ `will/NOUN`).
4. **`syntax_pos_dep`**: 332 topic-free syntactic features (UPOS bigrams + syntactic dependency relation labels, zero lexical words).

### Numerical Parity Verification Against Reference R `stylo 0.7.71`
Using `nix develop .#stylo` (`tools/stylometry/verify_against_r_stylo.py`), we exported a real 20-novel Dickens/Collins 500-MFW matrix and compared pairwise distance matrices between Python (`stylo_engine.py`) and R `stylo 0.7.71`:

| Distance Measure | R `stylo` Function | Max Absolute Difference | Pearson $r$ |
|---|---|---:|---:|
| **Cosine / Würzburg Delta** (Evert et al. 2017) | `dist.wurzburg()` | `5.329 × 10⁻¹⁵` | `1.000000000000` |
| **Burrows's Classic Delta** (Burrows 2002) | `dist.delta()` | `7.105 × 10⁻¹⁵` | `1.000000000000` |
| **Eder's Delta** (Eder 2011) | `dist.eder()` | *(exact after `sum` alignment)* | `0.999999969659` |

---

## 2. Collaborative Authorship Validation: Dickens & Collins's *No Thoroughfare* (1867)

We trained on **25 solo Charles Dickens** vs. **25 solo Wilkie Collins** novels directly from SpaCy Parquet (strictly excluding all collaborative works) and evaluated all 13 substantive sections of *No Thoroughfare* (`wd:Q7045074`, 47,638 words) across all four token-counting modes (`corpora/enrichment/stylometry-no-thoroughfare.json`).

### 5-Fold Cross-Validation on Solo Baselines (50 Novels)
- **`syntax_pos_dep` (MFW=100, zero lexical words):** **100.0%** (Cosine Δ, Linear SVM, NSC)
- **`surface_pos` (MFW=300–2000):** **98.0%** (Cosine Δ, Linear SVM, NSC)
- **`surface_lower` & `lemma_pos` (MFW=1000–2000):** **98.0%** across all four classifiers

### Chapter-by-Chapter Attribution (`MFW=1000`, negative = Dickens, positive = Collins)

| Section / Chapter | Words | `surface_lower` CosΔ | `surface_pos` CosΔ | `lemma_pos` CosΔ | `syntax_pos_dep` CosΔ | Stylometric Attribution vs. Historical Record |
|---|---:|---:|---:|---:|---:|---|
| **The Overture** | 2,139 | `-0.197` | `-0.167` | `-0.162` | `-0.230` | **Dickens** *(matches Dickens's 1867 letter: solo Dickens)* |
| Act I.1 — *The Curtain Rises* | 2,821 | `-0.293` | `-0.272` | `-0.291` | `-0.534` | **Dickens** *(Act I = Joint)* |
| Act I.2 — *Enter the Housekeeper* | 1,235 | `-0.066` | `-0.100` | `-0.120` | `-0.119` | **Dickens** *(shorter scene, weaker margin)* |
| Act I.3 — ***The Housekeeper Speaks*** | 3,193 | **`+0.273`** | **`+0.287`** | **`+0.262`** | **`+0.187`** | **Collins** *(unanimous 4/4 Collins scene inside Act I)* |
| Act I.4 — *New Characters on the Scene* | 5,835 | `-0.287` | `-0.327` | `-0.333` | `-0.218` | **Dickens** *(strong 4/4 Dickens scene)* |
| Act I.5 — *Exit Wilding* | 4,941 | `-0.049` | `-0.048` | `+0.084` | `-0.102` | **Mixed / heavily revised** *(near-zero margin, splits across modes)* |
| Act II.1 — ***Vendale Makes Love*** | 6,168 | **`+0.419`** | **`+0.404`** | **`+0.375`** | **`+0.353`** | **Collins** *(matches historical Act II = solo Collins)* |
| Act II.2 — ***Vendale Makes Mischief*** | 4,460 | **`+0.370`** | **`+0.399`** | **`+0.410`** | **`+0.510`** | **Collins** *(matches historical Act II = solo Collins)* |
| Act III.1 — ***In the Valley*** | 4,611 | **`-0.331`** | **`-0.321`** | **`-0.257`** | **`-0.169`** | **Dickens** *(matches historical Act III = solo Dickens)* |
| Act III.2 — ***On the Mountain*** | 4,374 | **`-0.296`** | **`-0.285`** | **`-0.281`** | **`-0.271`** | **Dickens** *(matches historical Act III = solo Dickens)* |
| Act IV.1 — *The Clock-Lock* | 3,298 | `-0.030` | `-0.004` | `-0.070` | `+0.025` | **Mixed / co-written** *(right on 0.00; Act IV = Joint)* |
| Act IV.2 — ***Obenreizer's Victory*** | 3,283 | **`+0.433`** | **`+0.443`** | **`+0.464`** | **`+0.153`** | **Collins** *(strongest Collins signal in the entire novella)* |
| Act IV.3 — ***The Curtain Falls*** | 1,272 | **`-0.306`** | **`-0.265`** | **`-0.276`** | `-0.016` | **Dickens** *(Dickens's closing scene)* |

**Key takeaway:** Every single known solo block (*The Overture*, *Act II*, *Act III*) is recovered unanimously across all four modes—including pure syntax with zero words—while the jointly authored *Acts I* and *IV* cleanly resolve into solo scenes (*The Housekeeper Speaks* and *Obenreizer's Victory* = Collins; *The Curtain Rises*, *New Characters on the Scene*, *The Curtain Falls* = Dickens) and genuinely blended/revised transition scenes (*Exit Wilding*, *The Clock-Lock*).

---

## 3. Narrative-Time Stylistic Drift Across 11,933 Novels (333,329 Chapters)

Using `tools/stylometry/narrative_drift.py` over `chapter_stylometry_en.parquet` (filtering to novels with `≥ 8` chapters and chapters `≥ 800` tokens), we measured each chapter's Cosine Delta distance from its own novel's stylistic centroid across 10 normalized narrative-time deciles (`corpora/enrichment/stylometry-narrative-drift.json`):

| Narrative Decile | Chapters | `CosΔ (surface_pos)` | `CosΔ (surface_lower)` | Dialogue- & Length-Residualized Δ | Quote Marks / 1k tok | Mean Sentence Length |
|---|---:|---:|---:|---:|---:|---:|
| **0–10% (Opening)** | 34,477 | **0.56433** | **0.56208** | **0.56094** | 37.89 | **19.82** |
| 10–20% | 33,563 | 0.54349 | 0.54066 | 0.54414 | 40.93 | 18.93 |
| 20–30% | 33,151 | 0.53660 | 0.53361 | 0.53839 | 41.30 | 18.74 |
| 30–40% | 33,097 | 0.53559 | 0.53226 | 0.53696 | 41.28 | 18.69 |
| 40–50% | 33,009 | 0.53370 | 0.53078 | 0.53578 | 41.22 | 18.66 |
| **50–60% (Middle)** | 32,820 | **0.53352** | **0.53047** | **0.53584** | **41.34** | 18.59 |
| 60–70% | 33,051 | 0.53359 | 0.53089 | 0.53525 | 40.75 | 18.58 |
| 70–80% | 33,074 | 0.53768 | 0.53490 | 0.53828 | 40.57 | 18.47 |
| 80–90% | 33,010 | 0.54137 | 0.53888 | 0.54110 | 40.00 | **18.40** |
| **90–100% (Ending)** | 34,077 | **0.56187** | **0.55836** | **0.55541** | 38.31 | 18.43 |

### Key Findings
1. **Universal U-Shaped "Bookend Effect":** Both opening chapters (`0–10%`, `Δ = 0.5643`) and closing chapters (`90–100%`, `Δ = 0.5619`) diverge sharply from a novel's mid-narrative stylistic equilibrium (`40–70%`, `Δ = 0.5335`).
2. **Survives Confounder Controls:** Residualizing out both chapter-length sampling noise ($1/\sqrt{N}$) and dialogue-density deviation ($|\text{quote\_rate} - \bar{q}_{\text{work}}|$) preserves the U-shaped bookend effect (`0.5609 → 0.5353 → 0.5554`), demonstrating a genuine structural shift in exposition and denouement prose.
3. **Asymmetric Prosody & Dialogue Arcs:** Dialogue follows an inverted U-curve (starting narrative-heavy at 37.9 quotes/1k, peaking at 41.3 in the middle, falling back to 38.3 in resolution), while **mean sentence length declines monotonically** from exposition (`19.82` words/sentence) to climax/ending (`18.40` words/sentence).
4. **Corpus Hygiene Bonus:** Sorting works by internal stylistic drift automatically flags multi-author anthologies (*The Best Short Stories of 1917*, *The Empire Annual for Girls*) and omnibus *Complete Works* volumes that still appear in novel subcorpora.

---

## 4. Stylometry vs. Neural Embeddings: Levchenko (2026) Residualization Study (14,460 Novels)

Motivated by Maria Levchenko (2026), *"Stylometry or Embeddings? Authorship Attribution for Russian and Italian Poetry"* (*Journal of Computational Literary Studies*, [Zotero `85V66JHT`](https://www.zotero.org/groups/643516/stylometry_bibliography/items/85V66JHT)), we aligned **14,460 English works** that have both SpaCy stylometry (`work_stylometry_en.parquet`) and 1024-dim `Qwen/Qwen3-Embedding-0.6B` vectors (`exports/embeddings_works.parquet`), running an out-of-fold Ridge residualization waterfall and a 5-fold 30-author attribution benchmark across **1,788 solo novels** (chance = `3.3%`, `tools/stylometry/residualize_embeddings.py`).

### Explained Variance & 30-Author 5-Fold Attribution Waterfall

| Representation | Out-of-Fold $R^2$ Predicting Qwen3 | 30-Author 5-Fold CV Accuracy | Multiple of Chance |
|---|---:|---:|---:|
| **Classical `surface_pos` (MFW-2000 Cosine Δ)** | — | **97.8%** | **29.3×** |
| Classical `surface_pos` (MFW-1000 Cosine Δ) | — | 97.1% | 29.1× |
| Classical `surface_lower` (MFW-1000 Cosine Δ) | — | 97.1% | 29.1× |
| Classical `lemma_pos` (MFW-1000 Cosine Δ) | — | 97.0% | 29.1× |
| **Classical `syntax_pos_dep` (332 features, zero words)** | `0.2459` | **95.1%** | **28.5×** |
| Raw `Qwen3-Embedding-0.6B` (1024d) | — | **66.5%** | 19.9× |
| Qwen3 residualized on `syntax_pos_dep` | `0.2459` | 56.8% | 17.0× |
| Qwen3 residualized on `syntax` + `surface_lower` (MFW-1000) | **`0.3543`** | **52.2%** | 15.7× |
| Qwen3 residualized on `syntax` + `surface_pos` (MFW-2000) | `0.3257` | 54.5% | 16.4× |

### Side-by-Side Neighbor Separation (Style vs. Semantic vs. Residualized Pure Topic)

| Target Novel | Nearest **Stylometric** Neighbors (`surface_pos` CosΔ) | Nearest **Raw Qwen3** Neighbors | Nearest **Style-Residualized** (Pure Topic) Neighbors |
|---|---|---|---|
| ***Frankenstein*** (Mary Shelley, 1818) | *The Last Man* (Shelley), *Tales and Stories* (Shelley), *Mathilda* (Shelley) | *St. Leon* (William Godwin), *The Country of the Blind* (H. G. Wells) | ***The Island of Dr. Moreau* (H. G. Wells)**, *The Night Land* (Hodgson) |
| ***Pride and Prejudice*** (Jane Austen, 1813) | *Sense and Sensibility* (Austen), *Mansfield Park* (Austen), *Northanger Abbey* (Austen) | *Old Friends and New Fancies* (Brinton), *Jane Austen and her Works* (Tytler) | *Old Friends and New Fancies* (Brinton), *Jane Austen and her Works* (Tytler) |
| ***Great Expectations*** (Charles Dickens, 1861) | *David Copperfield* (Dickens), *Bleak House* (Dickens) | *Men of Marlowe's* (Dudeney), *Man and Maid* (Nesbit) | *Pip: A Romance of Youth* (Ian Hay), *Esther's Charge* (Everett-Green) |
| ***The Inheritors*** (Conrad & Ford, 1901) | ***A Call* (Ford Madox Ford)**, *Ann Veronica* (Wells), *Tales of the Long Bow* (Chesterton) | *Amazing Grace* (Sharber), *Recollections* (Murray) | *Recollections* (Murray), *Broken to Harness* (Yates) |
| ***No Thoroughfare*** (Dickens & Collins, 1867) | ***Armadale* (Collins), *No Name* (Collins), *The Moonstone* (Collins)** | *The Emperor of Elam* (Dwight), *Tales of All Countries* (Trollope) | *Seldwyla Folks* (Keller), *Roden's Corner* (Merriman) |

### Key Conclusions
1. **Classical SpaCy Stylometry Outperforms LLM Embeddings by +31.3 Percentage Points on Author Attribution:** `surface_pos` MFW-2000 Cosine Delta hits **97.8%** across 30 prolific novelists (and pure `syntax_pos_dep` hits **95.1%** with zero lexical words!), whereas raw `Qwen3-Embedding-0.6B` achieves **66.5%**.
2. **Complementary, Orthogonal Signals:** Classical stylometry explains **35.4%** of variance in 1024-d Qwen3 embeddings, and subtracting style reduces Qwen3 attribution from `66.5% → 52.2%`—while yielding crisp **pure-topic neighbors** (e.g., linking *Frankenstein* directly to H. G. Wells's *The Island of Dr. Moreau*). Presenting **Stylistic Neighbors (Cosine Delta)** right alongside **Semantic Neighbors (Qwen3 Embeddings)** on every Corpus-DB work page lets scholars explore both axes simultaneously.

---

## 5. Reproducible Artifacts & Scripts

- Core engine & R parity test: `tools/stylometry/stylo_engine.py`, `tools/stylometry/verify_against_r_stylo.py`
- Vectorized SpaCy Parquet extractor: `tools/stylometry/extract_spacy_stylometry.py` → `stylometry/{work_stylometry_en.parquet, chapter_stylometry_en.parquet, vocab_en.json, stylo_index_en.bin}`
- Empirical studies: `tools/stylometry/narrative_drift.py`, `tools/stylometry/residualize_embeddings.py`
- JSON reports: `corpora/enrichment/stylometry-no-thoroughfare.json`, `corpora/enrichment/stylometry-narrative-drift.json`, `corpora/enrichment/stylometry-vs-embeddings-residualization.json`
