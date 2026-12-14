# Corpus-DB v2: Text Embeddings & Interactive Literary Maps Plan

> **Status:** Scoped & Aligned Plan (2026-12-12)
> **Goal:** Compute modern, long-context neural text embeddings over complete, deduplicated English novels with complete Wikidata + publication-year metadata in Corpus-DB v2, run locally on a Framework 16 AMD Radeon GPU, publish them as versioned snapshot artifacts, power `"Similar Works"` queries in Rust with zero GPU in production, and ship an interactive `/map` Literary Landscape visualization with selectable **UMAP** and **PaCMAP** layouts.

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
4. **Staged Rollout:**
   - **Stage 1 — Metadata-Complete Canonical English Novels (`2,160` novels; or `2,928` including all `>= 40K`-word English works with Wikidata QID + pub year — verified from `2026-12-12-pg-v3`):**
     - `primary_language = 'en'`
     - Resolved to a canonical Wikidata Work (`wikidata_qid IS NOT NULL`)
     - Known `original_pub_year IS NOT NULL`
     - Fiction / literary novel length (`bodymatter_word_count >= 40,000`, non-partial volume)
     - Every point on the initial `/map` has rich coloring/filtering metadata (Wikidata genres, publication year/decade, author gender & nationality, LCC, LCSH)!
   - **Stage 2 — All Complete English Novels (`17,419` works `>= 40K` words, `8,037` with pub year)** and **Stage 3 — Full Canonical Multilingual Corpus (`~70,000+` works)** sharing one multilingual embedding space.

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

## 5. Compute & Infrastructure: Local Framework 16 (AMD Radeon)

The Stage 1 subset (~2,500–3,500 complete English novels) fits comfortably on a **Framework 16 with an AMD Radeon GPU** (e.g., Radeon RX 7700S 8 GB VRAM dGPU, or Radeon 780M RDNA 3 iGPU) at **$0 cloud cost**:

- **Recommended NixOS-friendly inference stack: `llama.cpp` (`llama-server --embedding`) with Vulkan (Mesa RADV)**
  - Why Vulkan over ROCm first? On NixOS, Mesa RADV Vulkan works out of the box on RDNA 3 AMD GPUs (`RX 7700S` / `780M`) with zero ROCm kernel/HIP version mismatch headaches (`HSA_OVERRIDE_GFX_VERSION`), and runs `Qwen3-Embedding` GGUF models at high throughput!
  - **`Qwen3-Embedding-0.6B` (`F16` ~1.2 GB or `Q8_0` ~640 MB VRAM):** Easily fits in 8 GB VRAM with large batch sizes + 8K–16K context; embeds ~3,000 complete novels in **~15–30 minutes** locally!
  - **`Qwen3-Embedding-4B` (`Q8_0` ~4.3 GB VRAM):** Also fits in 8 GB VRAM on the RX 7700S; embeds ~3,000 complete novels in **~60–90 minutes** locally with near-SOTA MTEB quality!
  - *(Alternative)* PyTorch ROCm + `sentence-transformers` (if ROCm is already configured on the Framework 16).
- **Production Serving Cost: Zero GPU!**
  - All embeddings and 2D projections (**UMAP + PaCMAP**) are computed **offline** and saved as versioned snapshot files.
  - Production `corpus-server` loads quantized MRL vectors (`3,500 × 256 × int8 < 1 MB RAM`, or `~18 MB` at 70K works!) directly into memory for `<5 ms` exact cosine k-NN in pure Rust.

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

1. Build a small Nix-packaged Python worker (`scripts/embed_corpus.py` or `tools/embed/`) that reads `index.sqlite` + `blobs/` (bodymatter segments only) and talks to local `llama-server --embedding` (Vulkan on Framework 16) via OpenAI-compatible `/v1/embeddings`.
2. Run the 500-novel pilot benchmark (`Qwen3-Embedding-0.6B` vs `4B`) and inspect neighbor quality.
3. Run Stage 1 over all metadata-complete English novels, compute both **UMAP** and **PaCMAP** 2D projections, and emit `embeddings_works.parquet`, `embeddings_index.bin`, and `map_points.json.zst`.
4. Add `/api/v1/works/{id}/similar`, `/api/v1/map/points`, the `/works/{id}` Similar Works panel, and the interactive `/map` explorer to `corpus-server`.
5. Draft separate `plans/stylometry-and-stylo.md` examining the R `stylo` package for a rigorous future stylometric space.
