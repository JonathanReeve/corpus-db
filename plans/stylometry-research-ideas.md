# Research Roadmap: Open Authorship & Macro-Style Studies in Corpus-DB v2

> **Goal:** Leverage Corpus-DB v2's precomputed stylometry archive (`stylo_index_en.bin`: 15,286 works, `surface_pos:mfw1000`; `chapter_stylometry_en.parquet`: 364k+ chapters), SpaCy Parquet annotations (`en_core_web_lg`), neural semantic embeddings (`embeddings_index.bin`, `Qwen3-Embedding-0.6B`), and `macro-etym` to tackle genuinely open authorship questions and macro-stylistic hypotheses in literary studies.

---

## Part I: Open Authorship, Collaboration & Ghostwriting Mysteries

### 1. Unattributed Victorian & Edwardian Anonymous Novels *(Active Investigation)*
- **Research Question:** Can POS-disambiguated Cosine (Würzburg) Delta paired with **General Imposters (`GI`, Koppel & Winter 2014; Kestemont et al. 2016)** and **rolling/chapter stylometry** shed new light on anonymous, pseudonymous, and unattributed nineteenth- and early twentieth-century novels in Corpus-DB—either identifying strong candidate authors within our 3,558-author stylometry index or statistically falsifying long-standing attributions?
- **Candidate Texts Already Indexed:** *The Romance of Lust* (1873), *The Ordeal of Elizabeth* (1901), *My Actor-Husband* (1912), *The Skeleton Crew; or, Wildfire Ned* (1867), *The Story of the White-Rock Cove* (1871), *Charles Peace, or The Adventures of a Notorious Burglar*, plus any authorless / "By a Lady" / "Author of..." novels in `stylo_index_en.bin`.
- **Methodological Safeguards:**
  - Always use **open-set verification** (General Imposters with calibrated indecision zone `p1..p2`, never trusting bare 1-NN guesses!).
  - Cross-check across multiple feature representations (`surface_pos`, `surface_lower`, `lemma_pos`, pure `syntax_pos_dep`, and character 4-grams) plus historical plausibility (author lifespan, active dates, publisher, nationality).

### 2. Unmasking the Stratemeyer Syndicate's Ghostwriters
- **Research Question:** Which real ghostwriters drafted or revised individual volumes of the Stratemeyer Syndicate's juvenile series (*Tom Swift*, *Bobbsey Twins*, *Motor Boys*, *Ruth Fielding*, *Great Marvel*, *Hardy Boys*, *Nancy Drew*)? Where did series silently change hands?
- **Corpus-DB Assets Already Indexed:**
  - Syndicate house names in `stylo_index_en.bin`: *Victor Appleton* (45), *Laura Lee Hope* (52), *Clarence Young* (26), *Alice B. Emerson* (23), *Roy Rockwood* (18), *Franklin W. Dixon* (7), *Carolyn Keene* (1) — **172+ volumes**.
  - Solo baselines for known syndicate writers: **Edward Stratemeyer** (102), **Howard R. Garis** (34), **Lilian Garis** (10), **W. Bert Foster** (3).
- **Method:** Supervised Linear SVM / Nearest Shrunken Centroids + Cosine Delta + General Imposters to assign each volume (and detect mid-series handoffs and uncredited ghostwriters who fall into the open-set "unknown/imposter" zone).

### 3. Fine-Grained Seams in Classic Novel Collaborations (Beyond *No Thoroughfare*)
Corpus-DB indexes **309 multi-author works** with solo training baselines for both co-authors:
- **Mark Twain (17) & Charles Dudley Warner (5) — *The Gilded Age* (1873):** Test Twain's marked-copy division of chapters against rolling stylometry to detect unrecorded mutual revisions.
- **Robert Louis Stevenson (17) & Lloyd Osbourne (7) — *The Wrecker*, *The Wrong Box*, *The Ebb-Tide*** + ***St. Ives* (completed posthumously by Arthur Quiller-Couch, 37 solo works):** Use *St. Ives*'s known Ch. 30→31 handoff as a calibration benchmark, then map the contested revision seams of *The Wrong Box* and *The Wrecker*.
- **Joseph Conrad (23) & Ford Madox Ford (10) — *The Inheritors* (1901):** Classic rolling-stylometry benchmark (Eder 2016) testing Ford's claim of near-total drafting vs. Conrad's claim of deep collaborative reworking.
- **H. Rider Haggard (54) & Andrew Lang (6) — *The World's Desire* (1890):** Map chapter- and passage-level seams in an under-studied Victorian fantasy collaboration.

### 4. Translators' Fingerprints & Uncredited Translations (Extending Rybicki 2012)
- **Research Question:** Can we attribute uncredited Victorian/Edwardian English translations of Russian and French classics (Constance Garnett vs. Louise & Aylmer Maude vs. Isabel Hapgood vs. C. J. Hogarth), and test whether **Alexandre Dumas & Auguste Maquet's** collaborative "fiction factory" (*The Count of Monte Cristo*, *Twenty Years After*, *The Vicomte of Bragelonne*) survives English translation?

### 5. Classic Benchmarks Requiring a Small Targeted SpaCy Pass (~20 Works Already in `meta.sqlite`)
- ***Frankenstein* (Mary Shelley vs. Percy Bysshe Shelley):** Run `extract_spacy_stylometry.py` on Percy Shelley's prose works already in `meta.sqlite` (*Zastrozzi*, *St. Irvyne*, prose essays) to test Charles E. Robinson's (2008) manuscript attribution of Percy's revisions to *Frankenstein* at rolling-window scale.
- **Early Modern Drama (*The Two Noble Kinsmen*, *Henry VIII*, *Pericles*, *Edward III*):** Extend `stylo_index_en.bin` to DraCor/PG drama to map Shakespeare vs. Fletcher, Wilkins, and Marlowe scenes.

---

## Part II: Open Macro-Style & Literary-Theory Questions

### 6. Can a Novelist Disguise Their Function-Word Fingerprint Across Character Narrators?
- **Corpus:** Multi-narrator and epistolary novels already in `chapter_stylometry_en.parquet` (*Bleak House*, *The Moonstone*, *The Woman in White*, *Dracula*, *Frankenstein*).
- **Question:** When Dickens alternates between Esther Summerson (1st-person past) and the omniscient narrator (3rd-person present) in *Bleak House*, or Collins rotates between Betteredge, Miss Clack, and Franklin Blake in *The Moonstone*, how much of the stylistic separation disappears once pronouns (`exclude_pronouns`) and dialogue are controlled?

### 7. Did Victorian Women Writing Under Male Pseudonyms "Write Like Men"?
- **Corpus:** Male-pseudonym Victorian/Edwardian women novelists already in `stylo_index_en.bin` (**George Eliot** [9], **Charlotte & Anne Brontë** [7], **Vernon Lee** [4], **Lucas Malet** [6], **Ouida** [13], **John Oliver Hobbes**, **Olive Schreiner**) compared against contemporaries publishing under female names (Austen, Gaskell, Oliphant, Yonge, Alcott) and male peers.
- **Question:** Building on Rybicki (2016) and our Author Atlas finding that authorial gender strongly tracks PC2 (psychological/domestic interiority vs. physical adventure), did adopting a male pseudonym correlate with a measurable syntactic shift toward male-coded prose norms?

### 8. Style vs. Topic Decoupling at Scale (Engaging Wegmann et al. 2022 & Levchenko 2026)
- **Unique Corpus-DB Advantage:** Both `stylo_index_en.bin` (`surface_pos:mfw1000`) and `embeddings_index.bin` (`Qwen3-Embedding-0.6B`) are aligned across the exact same 15,286 works.
- **Question:** Who are the **"stylistic twins in opposite worlds"** (minimal Cosine $\Delta$, maximal semantic distance) versus **"thematic twins with opposite voices"** (high semantic similarity, maximal Cosine $\Delta$)?

### 9. Is "Late Style" Real Across Literary History? (Testing Said 2006 & Aging Drift)
- **Corpus:** 5,114 novels with `original_pub_year` and author `birth_year` across 220 careers.
- **Question:** Do novelists drift systematically in function-word space, sentence length, or Latinate etymology (`macro-etym`) as they age (comparing radical transformers like Henry James, Dickens, Hardy, and Wells against rock-steady careers like Austen, Trollope, and Scott)—and how much of apparent "late style" is simply cohort-wide historical drift (Underwood 2019)?

### 10. The Universal Shape of Narrative-Time Stylistic Drift
- **Corpus:** ~364k chapters in `chapter_stylometry_en.parquet` across ~14,000 English novels.
- **Question:** Where along normalized narrative time $t \in [0, 1]$ does a novel deviate farthest from its own stylistic centroid (opening exposition, mid-book dialogue, or action climax), before and after controlling for quotation density and pronouns?
