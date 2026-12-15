# Corpus-DB v2: Text Embeddings & Interactive Literary Maps Plan

> **Status:** Scoped & Aligned Plan (2026-12-15)
> **Goal:** Compute modern, long-context multilingual neural text embeddings (`Qwen/Qwen3-Embedding-0.6B` / `4B`, 100+ languages, 32K context) using a temporary Vultr Cloud GPU (L40S) attached directly to our existing 150 GB Vultr Block Storage volume (zero re-transfer, ~$1–$7 total), publish them as versioned snapshot artifacts, power `"Similar Works"` queries in Rust with zero GPU in production, and ship interactive **UMAP / PaCMAP** scatter-plot visualizations for our featured subcorpora and the full corpus.

---

## 1. Why Move Beyond SpaCy `en_core_web_lg`?

Static word-vector averaging (like SpaCy's `en_core_web_lg` 300-dim GloVe vectors) treats a novel as an unordered bag of words: it loses syntax, discourse, irony, narrative voice, and multi-sentence thematic context.

Modern open-weights HuggingFace embedding models have transformed long-text representation in four ways:
1. **Long native context windows (8K–32K tokens)** instead of 512 tokens, capturing entire chapters or long narrative scenes in one pass.
2. **Matryoshka Representation Learning (MRL):** Models trained so the leading 128–256 dimensions preserve ~95%+ of full 1024-dim quality—allowing full-precision Parquet downloads for researchers while serving fast `<5 ms` in-memory k-NN in Rust using just a few megabytes of RAM.
3. **Multilingual alignment:** Models like `Qwen3-Embedding` and `BGE-M3` map 100+ languages into one shared semantic space (ready when we expand beyond English in Stage 2).
4. **Instruction-steerable embeddings:** Models like `Qwen3-Embedding` accept task instructions tuned for literary clustering and thematic similarity.

> **Note on Stylometry (Separate Future Plan):** Neural transformer embeddings primarily capture **thematic, genre, plot, and setting similarity**. Prose stylometry (authorial voice, function-word distributions, Cosine/Würzburg Delta, Eder's Delta, culling, character/word n-grams, bootstrap consensus trees, and rolling stylometry—informed by reverse-engineering the R `stylo` package) will be designed in its own dedicated plan (`plans/stylometry-and-stylo.md`) so every methodological detail is handled rigorously. The `/map` UI and `/api/v1/works/{id}/similar?space=...` API will be designed with a pluggable `space` parameter so stylometric layers drop in cleanly later.

---

## 2. Candidate HuggingFace Models (2025–2026)

| Model (HuggingFace ID) | Params | Native Context | Multilingual | MRL | License | Strengths / Best Fit |
|---|---:|---:|:---:|:---:|---|---|
| **`Qwen/Qwen3-Embedding-0.6B`** *(Recommended Pilot & Full)* | 0.6B | **32,768** | Yes (100+) | Yes (up to 1024d) | Apache 2.0 | Top MTEB efficiency, huge 32K context (whole chapters!), instruction-steerable, runs fast on a single GPU or modest HPC job. |
| **`Qwen/Qwen3-Embedding-4B`** *(Flagship Quality)* | 4B | **32,768** | Yes (100+) | Yes (up to 2560d) | Apache 2.0 | Near-SOTA MTEB clustering & retrieval quality; great for a ~10K canonical novels flagship run on a single A100/L40S. |
| **`BAAI/bge-m3`** | 0.57B | 8,192 | Yes (100+) | No (1024d) | MIT | Battle-tested baseline; outputs dense + learned sparse lexical weights simultaneously. |
| **`jinaai/jina-embeddings-v3`** | 0.57B | 8,192 | Yes (89) | Yes (32–1024d) | CC-BY-NC 4.0* | Built-in `separation` LoRA adapter specifically trained for clustering/UMAP; *note non-commercial license*. |
| **`nomic-ai/nomic-embed-text-v2-moe`** / **`v1.5`** | 137M–475M | 8,192 | v2: Yes / v1.5: En | Yes | Apache 2.0 | Fully open weights + training data + recipes; lightest option for CPU/local experimentation. |

**Recommendation:** Benchmark **`Qwen/Qwen3-Embedding-0.6B`** (32K context, Apache 2.0, multilingual, MRL) against **`BAAI/bge-m3`** and **`nomic-embed-text-v1.5`** on a 500-novel pilot before committing to the full corpus run.

---

## 3. Canonical Corpus Selection & Deduplication Rules

To ensure nearest-neighbor lists and UMAP clusters aren't distorted by duplicate editions, split volumes, or paratext:

1. **One manifestation per canonical `Work`:** Always embed `works.best_manifestation_id` only.
2. **Exclude partial volumes & stubs:** Skip manifestations matching `is_partial_volume_title()` or with `bodymatter_word_count < 1,000`.
3. **Bodymatter-only text:** Read `segments` JSON from `blobs/` and keep **only `division == "bodymatter"`** segments. Never let Project Gutenberg legal boilerplate, prefaces, tables of contents, or dedications pollute the embedding!
4. **Staged Rollout & Dedicated Per-Subcorpus Visualizations:**
   Each stage gets its own dedicated **UMAP** and **PaCMAP** 2D projections (fit specifically on that subset so local genre/thematic neighborhoods stay crisp rather than compressed inside a global map!):
   - **Stage 1 — Harvard Classics (English, ~115–129 curated canonical works):** First validation & showcase map, built after completing the metadata/QID/date audit in `plans/featured-subcorpora.md` (~100% verified Wikidata QIDs & BCE–1900s dates, English manifestation per work).
   - **Stage 2 — British Novels (All Eras, ~6,091 complete English novels, 580M words):** Flagship British & Irish novel landscape across centuries.
   - **Stage 3 — Complete English Novels (`17,419` complete English fiction works, ≥40K words):** Broad English-language novel landscape (British, American, Commonwealth, and English translations).
   - **Stage 4 — Full Multilingual Corpus (~70,000+ complete canonical works across all languages):** Leveraging `Qwen3-Embedding`'s native **100+ language** alignment so English, French, German, Spanish, Italian, Dutch, Finnish, Russian, Greek, and Latin works share one cross-lingual semantic space!

   *(Tip: On a Vultr L40S GPU, computing embeddings once for all ~70K works takes only ~2–4 hours total; Stages 1–4 then share the same master `embeddings_works.parquet` while each featured subcorpus runs its own fast UMAP + PaCMAP fit in seconds!)*

---

## 4. Handling Book-Length Texts (Chunking & Aggregation)

Even a 32K-token window (~24,000 words) cannot hold a full Victorian novel (*Middlemarch*, *Bleak House*, *Tom Jones* are 300K–450K tokens) in a single pass, and truncating to the beginning introduces severe opening-chapter bias.

### Recommended Hierarchical Pipeline
1. **Chapter-aware windowing:** Concatenate `bodymatter` segments into chunks of ~2,048–4,096 tokens (or ~8,192 tokens with `Qwen3-Embedding`), breaking cleanly on paragraph/chapter boundaries with ~128-token overlap.
2. **Budget vs. Exhaustive sampling:**
   - **Exhaustive (recommended on GPU):** Embed every chunk of every book.
   - **Stratified budget mode (for quick pilots / CPU testing):** Take `N = 12–16` evenly spaced 2K–4K token windows spanning 0%→100% of `bodymatter` (captures opening, middle, and ending without bias, at fixed cost per book).
3. **Whole-work aggregation:**
   - Compute token-length-weighted mean of L2-normalized chunk vectors, then L2-normalize the result (`work_vec`).
   - Also compute **Thematic Dispersion** = mean cosine distance from each chunk vector to `work_vec` (a rich literary metric distinguishing tightly unified novels from encyclopedic/picaresque/miscellany works!).
   - Optionally store **Narrative Arc Thirds** (`opening_vec`, `middle_vec`, `ending_vec`) for future trajectory analysis (e.g., *"novels that shift from domestic realism to gothic horror"*).

---

## 5. Compute & Infrastructure: Vultr Cloud GPU + Existing Block Storage (or Local Framework 16)

### Option A (Recommended): Temporary Vultr Cloud GPU Attached to Existing 150 GB Volume
Because the full snapshot already lives on our **150 GB Vultr Block Storage** volume (`corpus-data`), we can attach that exact volume directly to an hourly Vultr Cloud GPU in the same datacenter—**zero extra 86 GB transfers**:

- **GPU Choice:** **NVIDIA L40S (48 GB VRAM, 16 vCPU, 180 GB RAM) — ~$1.67–$1.71 / hr** *(or NVIDIA A16 16 GB VRAM at ~$0.47/hr for `Qwen3-Embedding-0.6B`)*.
- **Estimated Wall Time & Cost (L40S, `bf16` + FlashAttention / `vLLM`):**
  - Stage 1 (*Harvard Classics*, ~129 works): **< 2 minutes** (< $0.10)
  - Stage 2 (*British Novels*, ~6,091 works): **~20–40 minutes** (~$0.60–$1.15)
  - Stage 3 (*Complete English Novels*, ~17,419 works): **~45–90 minutes** (~$1.30–$2.50)
  - Stage 4 (*All ~70K multilingual canonical works*): **~2–4 hours** (~$3.50–$7.00)
- **Zero-Transfer Swap Procedure:**
  1. On `corpus-db`: `sudo systemctl stop corpus-db && sudo umount /var/lib/corpus-db`, then **Detach** the 150 GB volume in Vultr.
  2. Spin up a temporary **Cloud GPU (L40S, Ubuntu 24.04 + CUDA)** in the same region, **Attach** the 150 GB volume, and `sudo mount /dev/vdb1 /mnt/corpus-db`.
  3. Run the embedding + UMAP/PaCMAP worker script against `/mnt/corpus-db/releases/<snapshot>/`, writing `exports/embeddings_works.parquet`, `embeddings_index.bin`, and `maps/map_<slug>.json.zst` directly onto the volume.
  4. `sudo umount /mnt/corpus-db`, **Destroy** the GPU instance immediately (halts hourly billing), re-attach the volume to `corpus-db`, and `sudo mount /var/lib/corpus-db && sudo systemctl start corpus-db`.

### Option B (Local $0 Alternative): Framework 16 AMD Radeon GPU
For small pilots (*Harvard Classics* or 500-novel benchmarks), `llama-server --embedding` over Vulkan (Mesa RADV) on a Framework 16 AMD Radeon GPU runs `Qwen3-Embedding-0.6B` / `4B (Q8_0)` locally at $0 cost.

### Production Serving Cost: Zero GPU!
- All embeddings and 2D projections (**UMAP + PaCMAP**) are computed **offline** and saved as versioned snapshot files.
- Production `corpus-server` loads quantized MRL vectors (`70,000 × 256 × int8 ≈ 18 MB RAM`!) directly into memory for `<5 ms` exact cosine k-NN in pure Rust.

---

## 6. Snapshot Storage, API & Interactive `/map` Design

### Snapshot Artifacts (`corpora/releases/<id>/`)
- `exports/embeddings_works.parquet`: Full-precision (`f16` or `f32`) vectors + provenance (`work_id`, `manifestation_id`, `model_id`, `dim`, `chunk_count`, `dispersion`, `umap_x`, `umap_y`, `pacmap_x`, `pacmap_y`, `hdbscan_cluster`). Available to researchers via API key alongside `works.parquet`!
- `embeddings_index.bin`: Compact binary blob (`u32 count`, `u16 dim`, L2-normalized `f16`/`i8` vectors + `work_id` table) loaded by `corpus-server` at startup.
- `map_points.json.zst`: Precomputed lightweight payload for `/map` (`work_id`, `title`, `author`, `year`, `lang`, `lcc`, `primary_genre`, `author_gender`, `word_count`, `dispersion`, `umap_x`, `umap_y`, `pacmap_x`, `pacmap_y`).

### New API Endpoints
- `GET /api/v1/works/{work_id}/similar?space=semantic&k=20` — Returns top-K nearest canonical works with cosine similarity scores (anonymous/public; extensible `space` parameter ready for future stylometric spaces).
- `GET /api/v1/map/points?layout=umap|pacmap&space=semantic` — Serves precomputed 2D coordinates + facet metadata for the interactive map.
- *(Optional Phase 3)* `GET /api/v1/search/semantic?q=...` — Natural-language conceptual search using a small ONNX/CPU query encoder in `corpus-server`.

### Frontend UI Features
1. **`/map` — Interactive Literary Landscape Explorer:**
   - WebGL / HTML5 Canvas scatter plot (e.g., `regl-scatterplot` or lightweight Canvas2D + quadtree hit-testing) handling 3K–70K points at 60 FPS, with dark-mode theme support.
   - **Controls:**
     - **2D Layout selector:** Toggle smoothly between **UMAP** (tight local genre islands) and **PaCMAP** (better preservation of global macro-structure across eras/genres) with animated point transitions!
     - **Color by:** Wikidata Genre, LCC Class, Publication Decade, Author Gender, Author Nationality, Word Count, or Thematic Dispersion
     - **Filters:** Publication year range slider, Author/Title search-to-highlight (e.g., highlight every Austen or Dickens novel across the map!)
     - **Lasso / Box Selection → "Open in Subcorpus Builder"**: Visually circle a neighborhood on the map and jump straight to downloading or inspecting that subcorpus!
2. **`/works/{id}` — "Nearest Literary Neighbors" Panel:**
   - Displays the top 10 semantically nearest canonical works with cosine similarity bars and direct links.

---

## 7. Validation Plan (Before Full Stage 1 Run)

Run a **500-novel benchmark** on the Framework 16 comparing `Qwen3-Embedding-0.6B`, `Qwen3-Embedding-4B (Q8_0)`, and `BAAI/bge-m3` (testing with vs. without a literary clustering instruction prompt) on:
1. **Quantitative:**
   - k-NN Genre Purity & Macro-F1 (predicting Wikidata `P136` genre / LCC subclass from top-10 neighbors)
   - UMAP & PaCMAP cluster silhouette scores + HDBSCAN topic coherence
2. **Qualitative DH Sanity Checks:**
   - Inspect Top-10 neighbors for *Frankenstein*, *Pride and Prejudice*, *Moby-Dick*, *The History of Tom Jones*, *Jane Eyre*, and *Off on a Comet*.
   - Compare stratified 12-window sampling vs. exhaustive full-book chunking on 50 long novels to verify whether stratified sampling matches exhaustive accuracy at 3–4× speed.

---

## 8. Implementation Checklist (Next Phase)

1. Apply the Harvard Classics metadata audit from `plans/featured-subcorpora.md` (100% verified QIDs, dates, deduplicated manifestations) and build the featured subcorpora manifests (`subcorpora/*.toml`).
2. Build a clean Python embedding + dimensionality-reduction worker (`tools/embed_corpus.py`) that reads `index.sqlite` + `blobs/` (bodymatter segments only) and embeds with `Qwen/Qwen3-Embedding-0.6B` (or `4B`) via `vLLM` / `sentence-transformers` (CUDA on Vultr L40S) or `llama-server` (Vulkan on Framework 16).
3. Run a 500-novel + Harvard Classics validation pass, then run the Vultr L40S GPU burst over all 4 stages (`harvard-classics`, `british-novels`, `english-novels`, `all-works`), writing `exports/embeddings_works.parquet`, `embeddings_index.bin`, and per-subset UMAP + PaCMAP `maps/map_<slug>.json.zst`.
4. Add `/api/v1/works/{id}/similar`, `/api/v1/map/points?subset=...&layout=umap|pacmap`, the `/works/{id}` Similar Works panel, and the interactive `/map` explorer (also embedded on each `/subcorpora/{slug}` page!) to `corpus-server`.
5. Draft separate `plans/stylometry-and-stylo.md` examining the R `stylo` package for a rigorous future stylometric space.
