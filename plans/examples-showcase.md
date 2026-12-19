# Plan: `corpus-db.org/examples` — Computational Literary Analysis Showcase

> **Goal:** Restore and elevate Corpus-DB's flagship **Examples** showcase for v2 at `https://corpus-db.org/examples`—a curated gallery of executable Jupyter notebooks exported as clean, publication-grade HTML pages inside the Corpus-DB Web UI, where every notebook uses real Corpus-DB v2 data/APIs and reaches genuine literary-critical conclusions of interest to scholars and students.

---

## 1. Web Architecture & Interactive Notebook Workflow

### 1.1 Routes & Layout (`crates/corpus-server`)
- **`GET /examples`** — Gallery index page (`crates/corpus-server/templates/examples.html`) with:
  - **Featured v2 Case Studies** (cards with thumbnail chart preview, literary research question, methods badges, reading time, and links to the rendered page + Colab/Binder).
  - **Corpus-DB v1 Archive Examples** — dedicated archival section linking directly to all 7 original v1 notebooks on GitHub (`https://github.com/JonathanReeve/corpus-db/blob/v1/examples/...`):
    1. *Deducing Plot in The Great Gatsby by Analyzing the Narrative Timeline of Colors* (`Gatsby_Color_Analysis.ipynb`)
    2. *Astronomical Objects in Science Fiction Literature* (`Science Fiction.ipynb`)
    3. *Using Metadata to Approximate Publication Dates for Subject-Specific Texts* (`Temporal Subject Analysis.ipynb`)
    4. *Comparative Stylometry of Austen and Eliot Novels* (`fulltext-analysis.ipynb`)
    5. *Subject Corpora: Detective/Mystery vs. General Fiction* (`subject-corpora.ipynb`)
    6. *Dickens Subjects & Austen Wikipedia Categories* (`example-analyses.ipynb`)
    7. *Analyze Project Gutenberg Books by Subject* (`subject-analysis.ipynb`)
- **`GET /examples/{slug}`** — Rendered notebook page (`crates/corpus-server/templates/example.html`) wrapping the clean HTML body exported from `examples/{slug}.ipynb` (via `jupyter nbconvert --to html --template basic` + lightweight CSS matching Corpus-DB's light/dark theme, preserving crisp high-DPI embedded SVG/PNG plots and syntax-highlighted code cells).
- **Top Action Bar on Every Example Page:**
  - **Open in Google Colab:** `https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/main/examples/{slug}.ipynb` *(fastest zero-wait free cloud runner in 2026; each notebook begins with a 2-line setup cell installing any needed packages like `macroetym` or `wordcloud` and fetching from `https://corpus-db.org/api/v1/...` or public Parquet exports)*
  - **Launch in MyBinder:** `https://mybinder.org/v2/gh/JonathanReeve/corpus-db/main?labpath=examples/{slug}.ipynb` *(open-source JupyterLab fallback backed by a minimal `examples/requirements.txt`)*
  - **Download `.ipynb`** & **View on GitHub**

### 1.2 Reproducible Build Pipeline (`tools/build_examples.py`)
- Source of truth: checked-in `examples/<slug>.ipynb` notebooks + `examples/index.json` metadata.
- Build step executes each notebook deterministically (`jupyter nbconvert --to html --execute`) into `crates/corpus-server/static/examples/<slug>.html` (or embedded template fragments), ensuring zero broken code, zero stale figures, and instant static serving from Rust with zero runtime Python dependency.

---

## 2. Flagship v2 Example Studies

---

### Example 1: Character Speech & Free Indirect Discourse in Jane Austen (*Austen Said* TEI)
- **Slug:** `austen-said-speech-and-fid`
- **Data source in Corpus-DB:** All 6 major Austen TEI P5 files from *Austen Said* (`aus.001.xml` *Pride and Prejudice* [5,164 `<said>` spans], `aus.002.xml` *Persuasion* [2,879], `aus.003.xml` *Northanger Abbey* [2,695], `aus.004.xml` *Sense and Sensibility* [3,839], `aus.005.xml` *Emma* [5,543], `aus.006.xml` *Mansfield Park* [4,776] — **24,896 hand-coded voice spans**).
- **TEI Encoding Structure:** Uses CDRH's `<said who="..." direct="..." aloud="...">` taxonomy:
  - `aloud="true" direct="true"` → **Direct Speech** (spoken dialogue)
  - `aloud="true" direct="false"` → **Indirect Speech** (reported/summarized speech)
  - `aloud="false" direct="true" who="*.nar"` → **Narrator Discourse**
  - `aloud="false" direct="false"` (especially attributed to characters / dual narrator-character `@who`) → **Free Indirect Discourse (FID) & Character Interiority**
- **Analyses & Visualizations:**
  1. **Character Speech Timelines across Narrative Time** (streamgraph / ridgeline plot per novel showing word-share of top 6–8 characters across chapters / 20 narrative bins — e.g., watching Darcy's dialogue surge during the Hunsford proposal and Pemberley chapters while Wickham vanishes; watching Frank Churchill & Jane Fairfax vs. Mr. Knightley across *Emma*).
  2. **The Four Voices of Austen:** Stacked narrative-time ribbon plots of *Direct Speech*, *Indirect Speech*, *Free Indirect Discourse*, and *Pure Narration* across all 6 novels—comparing early Austen (*Northanger Abbey*, *Sense and Sensibility*) against late Austen (*Emma*, *Persuasion*).
  3. **FID Concentration & Heroine Interiority:** Measuring each heroine's share of FID vs. spoken dialogue (e.g., Anne Elliot in *Persuasion* and Fanny Price in *Mansfield Park* speak far less aloud than Emma Woodhouse or Elizabeth Bennet, yet dominate silent interiority/FID—quantifying a classic feminist narratological claim!).
  4. **Lexical Comparison of Speech vs. FID vs. Narration:** Top distinctive words (Zeta / log-odds) distinguishing Austen's narrator voice from Elizabeth Bennet's spoken voice vs. her FID interiority.
- **Scholarly Links & Bibliography:**
  - *Austen Said* web portal: [https://austen.unl.edu/](https://austen.unl.edu/)
  - CDRH TEI Data Repository: [https://github.com/CDRH/data_austen](https://github.com/CDRH/data_austen) & App: [https://github.com/CDRH/austen](https://github.com/CDRH/austen)
  - Laura Mooneyham White & Carmen Smith (2016), *"Discerning Voice through Austen Said: Free Indirect Discourse, Coding, and Interpretive (Un)Certainty"*, *Persuasions On-Line* 37(1)
  - Dorrit Cohn (1978), *Transparent Minds: Narrative Modes for Presenting Consciousness in Fiction*
  - Ann Banfield (1982), *Unspeakable Sentences: Narration and Representation in the Language of Fiction*
  - Franco Moretti (2011), *"Network Theory, Plot Analysis"*, *New Left Review* / Stanford Literary Lab Pamphlet 2.

---

### Example 2: Who Wrote Which Chapters of *No Thoroughfare*? (Dickens & Wilkie Collins Stylometry)
- **Slug:** `no-thoroughfare-stylometry`
- **Data source in Corpus-DB:** *No Thoroughfare* (`wd:Q7045074`, 1867 Christmas number of *All the Year Round*, 47,638 words: *The Overture* + 12 substantive scenes across Acts I–IV) + 25 solo Charles Dickens novels and 25 solo Wilkie Collins novels directly from Corpus-DB's SpaCy Parquet token archive (zero re-tokenization).
- **Is the Authorship Historically Known? (Yes — Partially, with Famous Disputes!):**
  - Unlike anonymous collaborations, **Dickens himself recorded the macro-level division of labor in his surviving 1867 correspondence** (and in his working notes / marked copy of *All the Year Round*):
    - **The Overture:** Dickens alone
    - **Act I:** Joint (Dickens & Collins, with Dickens heavily revising Collins's scenes)
    - **Act II:** Wilkie Collins alone
    - **Act III:** Charles Dickens alone
    - **Act IV:** Joint (Collins drafted the climax, Dickens drafted/revised the ending *The Curtain Falls*)
  - However, **within the jointly written Acts I and IV**, literary historians have long debated *which exact scenes and passages* belong to Dickens vs. Collins—making *No Thoroughfare* an extraordinary showcase where stylometry both **validates** historical evidence on Acts II & III and **illuminates** the disputed internal seams of Acts I & IV!
- **Analyses & Visualizations:**
  1. **Four-Mode Cross-Validation Comparison** (`surface_lower`, `surface_pos`, `lemma_pos`, and pure `syntax_pos_dep` — showing 98%–100% 5-fold CV accuracy on solo Dickens vs. Collins!).
  2. **Chapter-by-Chapter Attribution Chart** (Cosine/Würzburg Delta, Burrows's Classic Delta, Linear SVM, and Nearest Shrunken Centroids across all 13 sections, annotated with historical attribution bands: clearly attributing *The Housekeeper Speaks* in Act I and *Obenreizer's Victory* in Act IV to **Collins**, *The Curtain Rises*, *New Characters on the Scene*, and *The Curtain Falls* to **Dickens**, and flagging *Exit Wilding* and *The Clock-Lock* as genuinely co-written/mixed!).
  3. **Rolling-Window (3,000w, step 500w) & Fine-Grained Paragraph/Passage Heatmap:** Using Eder (2016) rolling stylometry + regularized character 4-gram / function-word Naive Bayes / SVM log-odds smoothed over 5-paragraph windows to zoom into the exact handoffs inside *Exit Wilding* and *The Clock-Lock* (while candidly discussing Eder 2015's sample-size noise limits at the single-paragraph scale!).
  4. **Most Distinctive Dickens vs. Collins Markers** (showing *which* exact function words & syntactic patterns pull each scene toward Dickens vs. Collins).
- **Scholarly Bibliography:**
  - Charles Dickens, *The Letters of Charles Dickens* (Pilgrim Edition, Vol. 11: 1865–1867, ed. Graham Storey, Clarendon Press, 1999) — Dickens's letters to Wilkie Collins & W. H. Wills detailing the division of *No Thoroughfare*.
  - Harry Stone (ed., 1968), *Charles Dickens' Uncollected Writings from Household Words* & *The Uncollected Writings / Christmas Stories* editorial notes on Dickens's collaborative methods.
  - Lillian Nayder (2002), *Unequal Partners: Charles Dickens, Wilkie Collins, and Victorian Authorship* (Cornell University Press) — critical analysis of collaborative dynamics in *The Frozen Deep*, *The Lazy Tour*, *The Perils of Certain English Prisoners*, and *No Thoroughfare*.
  - Anthea Trodd (1982), *"Messages in Bottles and Collins's Seafaring Novels"* / *Domestic Crime in the Victorian Novel* & John Bowen on Dickens-Collins collaborations.
  - Tomoji Tabata (2007, 2012, 2014), *"Stylometry of Collaborations: Dickens, Collins and their Collaborative Writings"* & *"Capturing Dickens's Style in No Thoroughfare"* (Digital Humanities / *Literary and Linguistic Computing*).
  - Stefan Evert et al. (2017), *"Understanding and explaining Delta measures for authorship attribution"*, *DSH*; Maciej Eder (2015, 2016), *"Does size matter?"* & *"Rolling stylometry"*, *DSH*.

---

### Example 3: Most Distinctive Words Across Three Novel Genres (Detective/Mystery, Science Fiction, Realist)
- **Slug:** `genre-most-distinctive-words`
- **Corpus Design (Controlled Toy Corpora):**
  - Compile three balanced, deduplicated corpora of **30 canonical English novels each** (~90 novels total) via Corpus-DB metadata & `ml_form != 'nonfiction'`:
    1. **Detective & Mystery Fiction** (from `detective-mystery` subcorpus: Doyle, Wilkie Collins, Agatha Christie, Chesterton, Gaboriau, R. Austin Freeman, Anna Katharine Green, etc.)
    2. **Science Fiction** (Verne, H. G. Wells, Mary Shelley, Edgar Rice Burroughs, Garrett P. Serviss, Edwin Abbott, Charlotte Perkins Gilman, etc.)
    3. **Realist / Domestic Fiction** (Eliot, Trollope, Hardy, Howells, Austen, Gaskell, Henry James, Thackeray — explicitly excluding detective/sci-fi/gothic subjects!)
  - **Length-Matched Sampling:** Select novels within a comparable word-count band (e.g., 50,000–120,000 words) and verify balanced total word counts per genre (plus document-level / equal-segment sampling so no single mega-novel dominates!).
- **Statistical Math (Explained Step-by-Step in Prose & Code):**
  1. **Craig's / Burrows's Zeta & David Hoover's Dispersion-Aware Method** (Burrows 2007; Hoover 2010 *"Teasing Out Authorship and Style with T-tests and Zeta"*): divides texts into equal chunks and scores words by *consistency across segments* ($\zeta(w) = p_{\text{target}}(w) - p_{\text{contrast}}(w)$), preventing a single novel's character name (`Holmes`, `Nemo`, `Dorothea`) from topping the list!
  2. **Welch's *t*-test** (Hoover 2010): compares mean relative frequency across novels in Genre A vs. Genres B+C, weighting both effect size and cross-novel variance.
  3. **Dunning's Log-Likelihood ($G^2$)** (Dunning 1993) contrasted against **Monroe, Colaresi & Quinn (2008) "Fightin' Words"** (weighted log-odds ratio with an informative Dirichlet prior, $z_w = \delta_w / \sqrt{\sigma^2(\delta_w)}$), demonstrating *why* raw $G^2$ over-rewards high-frequency words and character names while Hoover's Zeta + Welch's *t* + Fightin' Words surface genuinely thematic & stylistic genre vocabulary!
  4. **Proper-Noun Filtering via SpaCy (`pos != 'PROPN'`):** Showing side-by-side how stripping `PROPN` using Corpus-DB's SpaCy Parquet layer transforms noisy character-name lists into crisp genre-defining lexicons!
- **Visualizations:**
  - Three custom-styled, publication-quality **Genre Word Clouds** (colored by semantic intensity / Zeta score, custom typography, clean light/dark-compatible palettes) for **Detective/Mystery**, **Science Fiction**, and **Realist Fiction**.
  - A **3-way Ternary / Scatter Distinctiveness Plot** (Fightin' Words $z$-score vs. Craig's Zeta) highlighting words unique to each genre vs. shared literary vocabulary.
- **Literary Conclusions:** Discusses how Detective fiction's lexical signature centers on epistemic/forensic verbs and domestic architecture (*clue, motive, suspect, locked, inspector, library, window*), Sci-Fi on perceptual scale, astronomy, and instrumentation (*planet, atmosphere, machine, velocity, crater, beam, sphere*), and Realist fiction on social nuance, kinship, and moral interiority (*marry, fortune, parlor, aunt, conscience, propriety, affection*).

---

### Example 4: Macro-Etymological Evolution in Henry James's "Major Phase"
- **Slug:** `henry-james-macro-etymology`
- **Data source:**
  - Bespoke chronological **Henry James novel & novella corpus (1871–1917)** compiled from Corpus-DB (20+ canonical works spanning Early Phase: *Roderick Hudson* 1875, *The American* 1876, *The Europeans* 1878, *Daisy Miller* 1878, *Washington Square* 1880, *The Portrait of a Lady* 1881; Middle Phase: *The Bostonians* 1886, *The Princess Casamassima* 1886, *The Tragic Muse* 1890, *The Spoils of Poynton* 1897, *What Maisie Knew* 1897, *The Turn of the Screw* 1898, *The Awkward Age* 1899; Late / "Major Phase": *The Sacred Fount* 1901, *The Wings of the Dove* 1902, *The Ambassadors* 1903, *The Golden Bowl* 1904, *The Ivory Tower* 1917).
  - Powered by **`macro-etym`** ([https://macro-etym.org](https://macro-etym.org), `~/Programaroj/macro-etym`) + Corpus-DB's precomputed `exports/macroetym-english-novels/works_etymology_summary.parquet`!
- **Analyses & Visualizations:**
  1. **Latinate & French Proportion Over James's Career (1871–1917):** Chronological scatter + LOESS / linear regression trend plot (with Pearson $r$, Spearman $\rho$, and $p$-value) testing the classic critical hypothesis (F. O. Matthiessen, Ian Watt, David Hoover) that James's late "Major Phase" prose becomes markedly more abstract and Latinate—and comparing James's trajectory against the 1870–1915 English novel cohort baseline!
  2. **Family Breakdown:** Germanic (Old English/Old Norse) vs. Latinate/Romance (Latin + Old French/Anglo-Norman) vs. Greek proportions across James's early, middle, and late phases, controlling for dialogue vs. narration (does Latinate density rise specifically in James's late *narration/consciousness* while dialogue stays more Germanic?).
  3. **Passage-Level Latinate Extremes (Close Reading Meets Distant Reading):** Sliding 250-word window scored via `macro-etym` to automatically extract and display **the 3 most Latinate passages** and **the 3 most Germanic / Anglo-Saxon passages** across James's novels (highlighting exact etymological families inline!), illuminating how James deploys polysyllabic Romance abstractions for psychological qualification while shifting to crisp Anglo-Saxon monosyllables in moments of blunt emotional confrontation.
- **Scholarly Links:**
  - Jonathan Reeve, *Macro-Etymological Textual Analysis* ([macro-etym.org](https://macro-etym.org))
  - F. O. Matthiessen (1944), *Henry James: The Major Phase*
  - Ian Watt (1960), *"The First Paragraph of The Ambassadors: An Explication"*
  - David L. Hoover (2014), *"The Evolution of Henry James's Style"* / *Digital Literary Studies*.

---

## 3. Implementation Roadmap

1. **Phase A (Server & Gallery Scaffold):** Add `/examples` and `/examples/{slug}` routes to `crates/corpus-server`, create `examples.html` (with v2 cards + v1 GitHub archive links) and `example.html` (with Colab / Binder / Download `.ipynb` toolbar), and build `tools/build_examples.py`.
2. **Phase B (Author & Execute Flagship Notebooks):** Build and execute the 4 notebooks (`austen-said-speech-and-fid.ipynb`, `no-thoroughfare-stylometry.ipynb`, `genre-most-distinctive-words.ipynb`, `henry-james-macro-etymology.ipynb`), verify every figure and Colab execution link, and publish to `corpus-db.org/examples`.
