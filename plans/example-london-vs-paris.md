# Plan: Example 5 — *A Computational Tale of Two Cities: Comparing Novels Set in London and Paris*

> **Slug:** `computational-tale-of-two-cities`
> **Research question:** How do nineteenth- and early twentieth-century English novels imagine London versus Paris—both lexically across entire city corpora and structurally inside dual-city novels like Dickens's *A Tale of Two Cities*—and do contemporary readers respond differently to London-set versus Paris-set novels in crowd-sourced star ratings?

---

## 1. Corpus Design via the Corpus-DB v2 REST API

Corpus-DB already reconciles `setting`, `subject_place`, and `lcsh` place headings across Wikidata, Library of Congress, and Open Library, plus pre-computed SpaCy `GPE` / `LOC` / `FAC` named entities (`/api/v1/works/{work_id}/entities`). Auditing our live snapshot yields a rich, clean three-way corpus:

- **London-Only Novels (`374` SpaCy-annotated candidates → balanced sample of 40–50 canonical novels):** Drawn via `GET /api/v1/works?setting=London&lang=en` (excluding novels also set in Paris, capping works per author at 2–3, matching word-count band 40k–150k). Spans Dickens, Conan Doyle, Trollope, Gissing, Woolf/Forster, Stevenson, Wilde, Chesterton, Conrad, Wilkie Collins, Thackeray.
- **Paris-Only Novels (`105` SpaCy-annotated candidates → balanced sample of 40–50 canonical novels):** Drawn via `GET /api/v1/works?setting=Paris&lang=en` (excluding novels also set in London, same length band and per-author cap). Spans English-language novels set in Paris (Hemingway's *The Sun Also Rises*, Maugham's *The Moon and Sixpence*, Henry James's *The American*, Poe's *Marie Rogêt*, du Maurier's *Trilby*, Baroness Orczy) alongside canonical English translations of French Paris novels (Balzac's *Père Goriot*, Hugo, Zola, Proust, Leroux's *Phantom of the Opera*, Daudet, Anatole France).
  - *Methodological control:* Because translations from French may carry translationese (e.g., *monsieur*, *madame*, *franc*), we explicitly run a sensitivity check separating **Anglophone-authored Paris novels** from **translated French Paris novels** so we distinguish genuine urban imagery from translation artifacts!
- **Dual-City Novels (Set in *Both* London and Paris):**
  - Identified via **two complementary Corpus-DB API signals**:
    1. Metadata overlap (`setting = London` AND `setting = Paris` — currently 9 annotated works including *A Tale of Two Cities*, W. Somerset Maugham's *Of Human Bondage*, Radclyffe Hall's *The Well of Loneliness*, *The Return of Sherlock Holmes*, Agatha Christie's *The Big Four*, Sax Rohmer's *The Yellow Claw*).
    2. Pre-computed SpaCy `GPE` entity co-occurrence (`/api/v1/works/{work_id}/entities?label=GPE`) to recover classic dual-city novels whose catalog tags list only one city (e.g., *The Scarlet Pimpernel*, *Vanity Fair*, *The Ambassadors*, *Little Dorrit*).

---

## 2. Analytical Sections & Interactive Visualizations

### Section A: City-Level Most Distinctive Words (London vs. Paris vs. Dual-City)
- Using pre-computed SpaCy Parquet annotations (`/api/v1/works/{work_id}/annotations?format=parquet`), strip `PROPN` proper nouns (so *Thames*, *Seine*, *Soho*, *Montmartre* don't drown out sensory and social vocabulary—though we also plot a separate **Urban Toponym / Landmark Map** using `GPE`/`LOC`/`FAC` entities!).
- Compute **Craig's Zeta** (segment consistency across 10 equal segments per novel), **Welch's *t*-test** (Hoover 2010), and **Fightin' Words** (Monroe, Colaresi, and Quinn 2008):
  - **Interactive Plotly Diverging Comparison + Dual Word Clouds:** London's distinctive vocabulary (e.g., *fog*, *cab*, *clerk*, *chambers*, *lodging*, *soot*, *shilling*, *parlor*, *pub*, *square*, *foggy*, *gas*) vs. Paris's distinctive vocabulary (e.g., *boulevard*, *café*, *salon*, *studio*, *artist*, *balcony*, *wine*, *opera*, *courtyard*, *student*, *revolution*, *model*).
  - **Sensitivity Panel:** Checking which words survive when comparing *only* Anglophone-authored Paris novels against London novels (filtering out French translation artifacts).

### Section B: Extracting London Chapters vs. Paris Chapters Inside *A Tale of Two Cities* (and Other Dual-City Novels)
- Fetch chapters (`/api/v1/works/wd:Q308918/chapters`) and SpaCy `GPE`/`LOC`/`FAC` entities (`/api/v1/works/wd:Q308918/entities`) for *A Tale of Two Cities* (and *Of Human Bondage*, *The Well of Loneliness*).
- Score every chapter by its **London vs. Paris toponym ratio** (combining `London`, `Dover`, `Soho`, `Old Bailey`, `Temple Bar`, `Fleet Street`, `Tellson's` vs. `Paris`, `Saint Antoine`, `Bastille`, `Conciergerie`, `Seine`, `Versailles`, `Tuileries`), automatically classifying each chapter as **London**, **Paris**, or **Transit/Channel**!
- **Interactive Plotly Narrative-Time Geographic Timeline:** Watching *A Tale of Two Cities* oscillate between London (Tellson's Bank, Soho, the Old Bailey) and Paris (Saint Antoine, the Bastille, La Force, the Guillotine)—and then scoring each chapter's non-proper-noun prose on our **London–Paris Lexical Axis** trained on the *other* 80 novels! Does Dickens's *English prose style itself* shift measurably toward the "Paris" lexical pole when the plot crosses the Channel?!

### Section C: Close Reading Meets Distant Reading — Highlighted Establishing Descriptive Paragraphs
- Traditional literary scholarship grounded in urban theory: **Walter Benjamin** (*The Arcades Project*), **Franco Moretti** (*Atlas of the European Novel 1800–1900*, 1998), **Raymond Williams** (*The Country and the City*, 1973), **Patrice Higonnet** (*Paris: Capital of the World*, 2002), and **Julian Wolfreys** (*Writing London*, 1998).
- Automatically locate the highest-scoring **establishing descriptive paragraphs** of London (e.g., *Bleak House* Ch. 1 fog over the Thames, *The Secret Agent*, *The Picture of Dorian Gray*, *A Tale of Two Cities* Tellson's Bank) and Paris (e.g., *Père Goriot*, *The Ambassadors*, *The Sun Also Rises*, *A Tale of Two Cities* Saint Antoine wine-cask scene).
- Render those passages directly as styled HTML blocks inside the notebook with **setting-distinctive MDW words highlighted inline** (indigo highlights for London-distinctive words, crimson/amber highlights for Paris-distinctive words, with tooltips showing each word's Craig's Zeta score!)—bridging macro-level corpus statistics directly back to close reading of urban description.

### Section D: Reproducible Reader-Response Criticism (Crowd-Sourced Star Ratings)
Recreating and extending Jonathan Reeve's earlier computational reader-response studies by aligning our London, Paris, and Dual-City corpora against **reproducible, openly hosted book rating datasets** (kept strictly external to Corpus-DB's core snapshot, fetched dynamically in the notebook with caching):

1. **Primary Source — Open Library Official Ratings Dump (`ol_dump_ratings.txt.gz`, Internet Archive):**
   - Contains ~5 million reader star ratings (1–5 stars) keyed directly by **`openlibrary_key` (`/works/OL...W`)**!
   - Because Corpus-DB already includes `work.openlibrary_key` on canonical works, joining requires **zero fragile title/author fuzzy matching** and is 100% reproducible!
2. **Secondary Cross-Validation Source — Hugging Face Goodreads Parquet (`pfaha/goodreads-books` / UCSD Book Graph by Mengting Wan & Julian McAuley):**
   - Loads directly via `datasets.load_dataset("pfaha/goodreads-books")` (or filtered Parquet subset via `huggingface_hub` / DuckDB HTTP range reads so Colab never has to download gigabytes!).
   - Gives us large-sample Goodreads `average_rating` (1–5 stars), `ratings_count` (popularity/canonicity), `text_reviews_count`, and rating distributions—allowing us to verify whether Goodreads readers and Open Library readers agree!
   - *(Optional third check: McAuley Lab `cogsci13/Amazon-Reviews-2023-Books-Meta` on Hugging Face if we want Amazon star ratings alongside Goodreads and Open Library!)*
- **Reader-Response Analyses & Interactive Plotly Visualizations:**
  - **Rating Distribution & Mean Comparison (Violin + Box + Swarm Plot):** Do contemporary readers rate Paris-set novels higher or lower than London-set novels—or do Dual-City novels outperform both? Report Welch's *t*-test, Mann–Whitney *U* test, and Cohen's *d* effect size, controlling for publication era and author popularity (`log(ratings_count)`) so a few hyper-canonical classics (*Pride and Prejudice*, *A Tale of Two Cities*) don't skew the comparison!
  - **Rating vs. Popularity Scatter (Interactive Plotly):** Plotting `log10(ratings_count)` against `average_rating` across London, Paris, and Dual-City novels (hovering reveals title, author, year, setting, Open Library rating, and Goodreads rating), testing whether reader reception diverges between mass-canonical classics and lesser-known urban novels.
  - **Critical Discussion (Stanley Fish, Wolfgang Iser, Hans Robert Jauss, Melanie Walsh & Maria Antoniak 2021):** Engaging computational reader-response scholarship (notably Walsh and Antoniak's *"The Goodreads 'Classics': A Computational Study of Readers, Amazon, and Crowdsourced Amateur Criticism"*, *Journal of Cultural Analytics* 2021) on what star ratings measure—and what biases (school curricula, translation accessibility, nostalgia for Paris vs. Victorian London) shape modern reception!

---

## 3. Editorial & Technical Standards
- **100% REST API-native:** All texts, metadata, chapters, SpaCy annotations, and `GPE` entities fetched from `https://corpus-db.org/api/v1/...` (never local SQLite).
- **MLA / Chicago prose style:** Zero boldface in body prose; verified verbatim quotations with parenthetical citations `(Author Page)`; substantive literary-critical introduction and multi-paragraph prose conclusion.
- **Interactive Plotly + KaTeX math + Pygments highlighting + inline highlighted descriptive passages.**
