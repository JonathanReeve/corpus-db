# Corpus-DB v2: Chapter-Level Embeddings & Narrative-Time Analysis Plan

> **Status:** Planned (2026-12-15)
> **Builds On:** `plans/embeddings-and-literary-maps.md` (whole-work embeddings & UMAP/PaCMAP maps)
> **Goal:** Represent every cleanly segmented novel not as a single static point, but as a **continuous semantic trajectory $\gamma(t)$ through narrative time ($t \in [0, 1]$)**—enabling narrative velocity curves, chapter self-similarity matrices, cross-novel plot-arc clustering, chapter-level semantic retrieval, and animated trajectory overlays on the `/map` literary landscape.

---

## 1. Motivation: From Static Works to Narrative Trajectories

Whole-book embeddings capture *what* a novel is globally about, but they flatten narrative progression: *Frankenstein*'s Arctic frame → Geneva domesticity → Ingolstadt laboratory → Monster's pastoral narrative → Arctic pursuit collapses into a single centroid.

By embedding **each `bodymatter` chapter** cleanly and ordering those vectors along narrative time, Corpus-DB can expose narrative structure directly:
- **Pacing & Plot Pivots:** Where do sudden thematic, spatial, or tonal shifts occur?
- **Structural Symmetry & Frame Narratives:** Do the closing chapters return semantically to the opening frame (e.g., *Frankenstein*, *Wuthering Heights*, *Heart of Darkness*)?
- **Multi-Plot Interleaving:** Do alternating storylines produce regular checkerboard patterns in chapter self-similarity (e.g., *Bleak House*, *Middlemarch*, *Anna Karenina*)?
- **Genre Drift Across Narrative Time:** How does a novel move across genre neighborhoods (e.g., from domestic realism to Gothic terror or courtroom melodrama) from Chapter 1 to the finale?
- **Cross-Corpus Chapter Retrieval:** Find the closest scenes/chapters across thousands of novels (e.g., *"chapters most semantically similar to Chapter 23 of Jane Eyre"*).

---

## 2. Corpus Selection & Clean Chaptering Rules

Not every text in Project Gutenberg has meaningful chapter boundaries. To keep narrative-time metrics rigorous and unpolluted by segmentation artifacts:

1. **Eligibility Criteria (Flagship Phase 1 — British Novels & Harvard Classics):**
   - Start with cleanly chaptered canonical works from **`british-novels`** (~3,800–4,200 qualifying novels out of 5,365) plus qualifying works in **`harvard-classics`**.
   - Require **`bodymatter` chapter count $5 \le N \le 250$** (excludes single-blob unsegmented books, short pamphlets, and 1,000-entry aphorism/verse miscellanies).
   - Exclude works where the single largest chapter accounts for $> 60\%$ of total bodymatter words (catches partially broken HTML chapter detection).
   - Keep **only `division == "bodymatter"`** segments with `word_count >= 100` (strips prefaces, dedications, epigraph-only stubs, and appendices).

2. **Paragraph-Aware Embedding for Long Chapters:**
   - **Model:** Same `Qwen/Qwen3-Embedding-0.6B` (or `4B`) space as the whole-work embeddings so chapters live in the **exact same semantic coordinate system** as full books!
   - **Instruction prompt:** `Instruct: Represent this literary chapter for narrative structure, setting, and thematic progression\nQuery: `
   - **Sub-chunking rule:**
     - If a chapter is $\le 2,048$ tokens (~1,500 words): embed the **entire chapter in one forward pass** (no chunking distortion).
     - If a chapter exceeds $2,048$ tokens (e.g., a 6,000-word Victorian installment chapter): split strictly on **paragraph boundaries (`\n\n`)** into $\sim 1,500$-token chunks (never slicing mid-sentence), embed each chunk, and take the token-length-weighted L2-normalized mean as that chapter's vector.

3. **Dual Narrative-Time Coordinates:**
   Every chapter stores **both** time parameterizations so researchers can switch freely depending on their hypothesis:
   - `chapter_frac` $= i / (N - 1) \in [0, 1]$ (structural chapter step)
   - `word_frac` $= (\text{char\_offset}_i + \tfrac{1}{2}\text{char\_len}_i) / L_{\text{bodymatter}} \in [0, 1]$ (cumulative reading-time midpoint; immune to wildly uneven chapter lengths)

---

## 3. Derived Narrative-Time Metrics (Precomputed Offline)

For a work with L2-normalized chapter vectors $e_0, e_1, \dots, e_{N-1}$ and centroid $\bar{e} = \text{norm}(\sum_i w_i e_i)$:

### Per-Chapter Metrics (stored in `embeddings_chapters.parquet`)
| Metric | Formula | Literary Interpretation |
|---|---|---|
| `step_vel_prev` | $1 - \cos(e_i, e_{i-1})$ | Local **narrative velocity** / tonal or scene pivot entering chapter $i$ |
| `dist_centroid` | $1 - \cos(e_i, \bar{e})$ | Thematic **eccentricity** (digressions, embedded tales, frame letters spike here) |
| `dist_opening` | $1 - \cos(e_i, e_0)$ | Semantic drift away from (or return toward) the opening chapter |
| `dist_ending` | $1 - \cos(e_i, e_{N-1})$ | Anticipation / convergence toward the ending |
| `local_novelty` | $1 - \max_{j < i} \cos(e_i, e_j)$ | True **thematic novelty** relative to everything the reader has encountered so far |
| `umap_x, umap_y` | `umap_model.transform(e_i)` | Chapter projected directly into the parent subcorpus's **shared UMAP landscape**! |

### Per-Work Narrative Geometry Metrics (stored in `exports/narrative_arcs.parquet`)
| Metric | Definition | What It Distinguishes |
|---|---|---|
| `arc_length` ($L$) | $\sum_{i=1}^{N-1} (1 - \cos(e_i, e_{i-1}))$ | Total semantic distance traveled (high in picaresque/epic, low in claustrophobic domestic realism) |
| `mean_step_velocity` | $L / (N - 1)$ | Average chapter-to-chapter shift rate |
| `net_displacement` ($D$) | $1 - \cos(e_0, e_{N-1})$ | Linear end-to-end transformation vs. circular return |
| `return_ratio` ($L / (D + \epsilon)$) | Ratio of total travel to net displacement | High for circular/frame narratives (*home → adventure → home*) |
| `peak_pivot_frac` | `word_frac` of $\arg\max_i \text{step\_vel\_prev}_i$ | Where in narrative time the sharpest structural rupture happens (e.g., mystery reveal at ~85%) |
| `interleaving_index` | Mean $\cos(e_i, e_{i+2}) - \cos(e_i, e_{i+1})$ | Positive when alternating chapters switch between two parallel plotlines (*Bleak House* effect!) |
| `resampled_curve_20` | 20-bin Gaussian-smoothed `dist_opening` & `step_vel` over $t \in [0, 1]$ | Fixed-length signature enabling cross-corpus **narrative-shape clustering** & Dynamic Time Warping (DTW) |

---

## 4. Compute Budget & Artifact Footprint

- **Flagship Scope (Phase 1):** ~4,000 cleanly chaptered British Novels + ~80 Harvard Classics ≈ **~130,000 chapters** (~250,000 chunks after paragraph sub-chunking long chapters).
- **GPU Time & Cost (Vultr NVIDIA A100 80 GB at `$2.40/hr`):**
  - At `~120–160 chunks/s` (measured from our current A100 run), 250,000 chunks takes **~25–35 minutes** (**~$1.00–$1.40 total**!).
- **Versioned Snapshot Artifacts (Zero GPU in Production):**
  - `exports/embeddings_chapters.parquet`: `work_id`, `manifestation_id`, `segment_idx`, `chapter_title`, `word_count`, `chapter_frac`, `word_frac`, per-chapter narrative metrics, `umap_x/y`, and `f16[1024]` vector (~250 MB zstd-compressed, downloadable by researchers via API key).
  - `exports/narrative_arcs.parquet`: One row per work with all per-work narrative geometry metrics (~2 MB).
  - `trajectories/<work_id>.json.zst` (or packed SQLite table `chapter_trajectories` in `meta.sqlite` — **~15–20 MB total for 4,000 novels!**): Stores each work's per-chapter metrics, UMAP `(x, y)` points, and quantized upper-triangular chapter self-similarity matrix for instant `<5 ms` serving on `/works/{id}`!
  - *(Optional Phase 2)* `chapters_index.bin` (quantized 128d `i8` MRL vectors: `130,000 × 128 B ≈ 16 MB RAM`) for `<10 ms` cross-corpus **chapter-level k-NN search**!

---

## 5. Interactive Web UI & API Design

### 1. `/works/{work_id}` — "Narrative Time & Structure" Panel
Shown automatically for any work with computed chapter trajectories:
- **Narrative Velocity & Drift Chart (Chart.js / Canvas, dark-mode aware):**
  - X-axis: Narrative time (`0% → 100%` by reading time or chapter index, toggleable).
  - Dual lines: **Step Velocity** (spikes highlight plot pivots/scene switches) and **Distance from Opening** (shows departure & circular return).
  - Hovering any point shows the chapter title + word count + top similar chapter in the same book; clicking jumps straight to that chapter in the ToC!
- **Chapter Self-Similarity Matrix (SSM) Heatmap:**
  - Compact interactive $N \times N$ Canvas heatmap of $\cos(e_i, e_j)$.
  - Immediately reveals **act boundaries** (bright diagonal blocks), **frame narratives** (bright top-right / bottom-left corners), and **interleaved storylines** (checkerboard diagonals).
- **Narrative Geometry Badges:** Displays Arc Length, Return Ratio, Interleaving Index, and Peak Pivot chapter with `(i)` tooltips and percentile rank within British Novels (e.g., *"94th percentile interleaving"*).

### 2. `/map` — Animated Plot Trajectory Overlay
- Add a **"Trace Novel Trajectory"** search box on the British Novels & Harvard Classics interactive `/map`.
- Selecting 1–5 novels draws their **chapter-by-chapter smoothed curve** directly on top of the 2D UMAP landscape (using the saved `umap_model.transform()` coordinates!), color-graded from **blue (0% opening) → gold (50% midpoint) → crimson (100% ending)** with directional arrowheads and a **Play/Scrub Narrative Time slider** (`t = 0% → 100%`) so you can literally watch *Frankenstein*, *Jane Eyre*, and *Bleak House* move through genre space side by side!

### 3. Public REST API Endpoints
- `GET /api/v1/works/{work_id}/trajectory` — Returns work-level narrative geometry metrics, ordered per-chapter narrative-time records (metrics + projected 2D coords), and quantized $N \times N$ self-similarity matrix.
- `GET /api/v1/arcs?subcorpus=british-novels&sort=interleaving_index` — Filter and rank novels by narrative geometry (e.g., *"find the most circular / highest-interleaving / highest-velocity 19th-century British novels"*).
- `GET /api/v1/chapters/similar?manifestation_id=pg:1260&segment_idx=12&k=20` *(Phase 2)* — Cross-corpus chapter-level nearest neighbors.

---

## 6. Research & Validation Experiments (Before Full Rollout)

Run a **50-novel narratological validation bench** spanning classic structural archetypes:
1. **Frame narratives** (*Frankenstein*, *Wuthering Heights*, *The Turn of the Screw*, *Heart of Darkness*): verify elevated `return_ratio` and bright corner blocks in the SSM.
2. **Multi-plot interleaving** (*Bleak House*, *Middlemarch*, *Vanity Fair*): verify elevated `interleaving_index` vs. single-protagonist first-person novels (*Jane Eyre*, *David Copperfield*, *Robinson Crusoe*).
3. **Detective / mystery novels** (Wilkie Collins's *The Moonstone*, *The Woman in White*, Conan Doyle's *The Hound of the Baskervilles*, Agatha Christie): test whether `peak_pivot_frac` clusters systematically in the final 10–25% (denouement/confession) and compare with Gothic and realist baselines.
4. **Stylometric vs. Semantic Trajectories (Future Synergy with `plans/stylometry-and-stylo.md`):** Overlay chapter-level **stylometric** drift (rolling Burrows/Cosine Delta) alongside chapter-level **semantic** drift to separate *narrator/voice switches* (e.g., Esther vs. third-person narrator in *Bleak House*, or epistolary correspondents in *Dracula* / *The Woman in White*) from *plot/setting shifts*!

---

## 7. Implementation Roadmap

1. **Worker script (`tools/embed_chapters.py`):** Reads `meta.sqlite` + `blobs/` + saved UMAP model from the whole-work run, filters cleanly chaptered works ($5 \le N \le 250$), embeds chapters with paragraph-aware sub-chunking (`Qwen/Qwen3-Embedding-0.6B`), computes all per-chapter & per-work narrative metrics + SSMs, and writes `embeddings_chapters.parquet`, `narrative_arcs.parquet`, and `chapter_trajectories.sqlite` (or packed table in `meta.sqlite`).
2. **A100 GPU Run (~30 min, ~$1.25):** Run on cleanly chaptered `british-novels` + `harvard-classics` (~130K chapters); save artifacts to both local laptop and `corpus-db-v2`.
3. **Backend (`corpus-core` + `corpus-server`):** Add `/api/v1/works/{work_id}/trajectory` and `/api/v1/arcs`, plus optional `chapters_index.bin` loader for cross-corpus chapter k-NN.
4. **Frontend UI:** Add the **Narrative Velocity & Self-Similarity Matrix** card on `/works/{id}` and the **Trace Novel Trajectory + Time Scrubber** overlay on `/map`.
