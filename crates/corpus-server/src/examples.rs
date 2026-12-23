//! Curated registry of Computational Literary Analysis Example notebooks (v2 + v1 archive).

pub struct ExampleStudy {
    pub slug: &'static str,
    pub title: &'static str,
    pub subtitle: &'static str,
    pub summary: &'static str,
    pub methods: &'static [&'static str],
    pub corpus_note: &'static str,
    pub reading_time: &'static str,
    pub published: bool,
    pub body_html: Option<&'static str>,
    pub notebook_json: Option<&'static str>,
}

pub struct V1ExampleLink {
    pub title: &'static str,
    pub filename: &'static str,
    pub description: &'static str,
    pub github_url: &'static str,
    pub colab_url: &'static str,
}

impl ExampleStudy {
    pub fn github_url(&self) -> String {
        format!(
            "https://github.com/JonathanReeve/corpus-db/blob/main/examples/{}.ipynb",
            self.slug
        )
    }

    pub fn colab_url(&self) -> String {
        format!(
            "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/main/examples/{}.ipynb",
            self.slug
        )
    }
}

pub const V2_EXAMPLES: &[ExampleStudy] = &[
    ExampleStudy {
        slug: "austen-said-speech-and-fid",
        title: "Character Speech & Free Indirect Discourse in Jane Austen",
        subtitle: "Tracking spoken dialogue, epistolary letters, and silent interiority across 24,896 hand-annotated TEI spans in Austen Said.",
        summary: "Uses Corpus-DB's integrated Austen Said TEI P5 corpus (all six major novels) to chart character speech timelines across narrative time, reveal a 2.7× expansion of Free Indirect Discourse across Austen's career, and quantify the divide between vocal heroines (Emma, Elizabeth) and silent observers (Fanny Price, Anne Elliot).",
        methods: &[
            "TEI P5 XML",
            "Narrative Time",
            "Free Indirect Discourse",
            "Fightin' Words",
        ],
        corpus_note: "6 Austen Said gold_tei novels · 721k words · 24,896 <said> spans",
        reading_time: "10 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/austen-said-speech-and-fid.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/austen-said-speech-and-fid.ipynb"
        )),
    },
    ExampleStudy {
        slug: "no-thoroughfare-stylometry",
        title: "Who Wrote Which Chapters of No Thoroughfare?",
        subtitle: "API-driven SpaCy stylometry, Rolling Delta, and interactive paragraph-level seams in Charles Dickens & Wilkie Collins's 1867 collaboration.",
        summary: "Fetches 30 verified solo Dickens and Collins novels plus No Thoroughfare via the Corpus-DB v2 REST API (/annotations?format=parquet and /chapters)—validating Acts II & III, engaging Tabata's and Nayder's scholarship, and offering interactive Plotly charts with paragraph-excerpt hover cards inside Exit Wilding and The Clock-Lock.",
        methods: &[
            "REST API",
            "Cosine / Würzburg Delta",
            "Rolling Stylometry",
            "Interactive Plotly",
        ],
        corpus_note: "30 verified solo novels + No Thoroughfare (wd:Q7045074)",
        reading_time: "12 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/no-thoroughfare-stylometry.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/no-thoroughfare-stylometry.ipynb"
        )),
    },
    ExampleStudy {
        slug: "genre-most-distinctive-words",
        title: "Most Distinctive Words Across Three Novel Genres",
        subtitle: "Craig's Zeta, Welch's t-test, and Fightin' Words across length-matched Detective/Mystery, Science Fiction, and Realist corpora.",
        summary: "Compiles three balanced 30-novel corpora via the Corpus-DB v2 REST API, demonstrates why raw Dunning's G² fails on character names, pairs SpaCy proper-noun filtering with Craig's Zeta and Welch's t-test across 900 narrative segments, and visualizes each genre's lexical world with word clouds and interactive Plotly charts.",
        methods: &[
            "REST API",
            "Craig's Zeta",
            "Welch's t-test",
            "Word Clouds & Plotly",
        ],
        corpus_note: "90 length-matched novels (30 per genre · 6.97M words)",
        reading_time: "12 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/genre-most-distinctive-words.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/genre-most-distinctive-words.ipynb"
        )),
    },
    ExampleStudy {
        slug: "computational-tale-of-two-cities",
        title: "A Computational Tale of Two Cities: Novels Set in London and Paris",
        subtitle: "Dynamic setting discovery, urban MDW, cross-Channel chapters in Dickens, highlighted descriptions, and Goodreads reader-response.",
        summary: "Queries Corpus-DB's Wikidata P840 and LCSH setting metadata live via /api/v1/works?setting=London|Paris to compare London-set, Paris-set, and dual-city novels—controlling for UK/US spelling and French translations, mapping Dickens's cross-Channel chapters via SpaCy NER, and evaluating 8.30M Goodreads star ratings.",
        methods: &[
            "REST API & NER",
            "Craig's Zeta",
            "Close Reading",
            "Reader-Response",
        ],
        corpus_note: "Live setting=London/Paris queries · 67 MDW novels · 8.30M ratings",
        reading_time: "14 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/computational-tale-of-two-cities.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/computational-tale-of-two-cities.ipynb"
        )),
    },
    ExampleStudy {
        slug: "author-stylometry-who-writes-like-whom",
        title: "Who Writes Like Whom? An Author-Level Stylometric Atlas of English Fiction",
        subtitle: "Mapping 220 Anglophone novelists (5,114 novels) in Cosine Delta style space with archived Wikidata portraits, PCA axes, and Eder nearest-neighbor networks.",
        summary: "Queries Corpus-DB's /api/v1/stylometry/authors and /portraits endpoints live to map 220 popular and prolific Anglophone novelists—achieving 96.71% leave-one-novel-out attribution, plotting interactive portrait scatter maps of style vectors, testing Dickens & Collins vs. Joyce, quantifying nationality/gender/era signals (Jockers; Rybicki; Underwood), and verifying Rybicki's Translator's Shadow across 32 translated European masters.",
        methods: &[
            "REST API",
            "Cosine / Würzburg Delta",
            "Author Portraits",
            "PCA & Stylometric Networks",
        ],
        corpus_note: "220 Anglophone novelists (5,114 novels) + 32 translated control · 232 portraits",
        reading_time: "14 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/author-stylometry-who-writes-like-whom.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/author-stylometry-who-writes-like-whom.ipynb"
        )),
    },
    ExampleStudy {
        slug: "victorian-edwardian-anonymous-novels-forensics",
        title: "Literary Forensics: Seven Anonymous & Disputed Victorian and Edwardian Novels",
        subtitle: "Open-set General Imposters verification, MFW pastiche sweeps, length-matched controls, and close reading across seven famous literary mysteries.",
        summary: "Applies POS-disambiguated Cosine Delta, Koppel & Winter's General Imposters, MFW pastiche sweeps, and pronoun-masked rolling stylometry across 15,286 Corpus-DB works—falsifying Elizabeth von Arnim on The Ordeal of Elizabeth (1901), Mark Twain's Ouija ghost on Jap Herron (1917), Elinor Glyn on High Noon (1910), and J. M. Barrie on nine-year-old Daisy Ashford's The Young Visiters (1919); blindly unmasking Helen Hunt Jackson on all six tales of Saxe Holm's Stories (1874, GI = 1.00); isolating the Rome 1859 Addenda rupture in The Romance of Lust; and tracing a documentary trial-reporting splice inside Charles Peace (1879).",
        methods: &[
            "REST API",
            "General Imposters (GI)",
            "Pastiche MFW Sweep",
            "Rolling Stylometry",
        ],
        corpus_note: "7 anonymous/disputed novels + 2 blind checks against 15,286 works",
        reading_time: "18 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/victorian-edwardian-anonymous-novels-forensics.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/victorian-edwardian-anonymous-novels-forensics.ipynb"
        )),
    },
    ExampleStudy {
        slug: "string-of-pearls-sweeney-todd-stylometry",
        title: "Who Created Sweeney Todd? Stylometry of The String of Pearls & Varney the Vampire",
        subtitle: "Testing James Malcolm Rymer vs. Thomas Peckett Prest across 5.11 million words of Victorian penny bloods with LOBO CV, IA-OCR controls, General Imposters, and Eder rolling curves.",
        summary: "Combines 12 verified solo novels by Thomas Peckett Prest, James Malcolm Rymer, and Elizabeth Caroline Grey (3.51M words) with Corpus-DB's texts of The String of Pearls (1850), Varney the Vampire (1845–47), and Newgate: A Romance (1847)—achieving 100% whole-book and 98.9% pronoun-masked chunk LOBO accuracy, passing a strict IA-OCR-only digitization control, and proving across 157/157 rolling windows (GI = 0.987–1.000) that James Malcolm Rymer wrote all three Salisbury Square blockbusters.",
        methods: &[
            "REST API",
            "Cosine Delta & Linear SVM",
            "Rolling Stylometry",
            "General Imposters (GI)",
        ],
        corpus_note: "12 verified solo novels (3.51M words) + 3 disputed Lloyd serials (1.60M words)",
        reading_time: "14 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/string-of-pearls-sweeney-todd-stylometry.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/string-of-pearls-sweeney-todd-stylometry.ipynb"
        )),
    },
    ExampleStudy {
        slug: "henry-james-macro-etymology",
        title: "Macro-Etymological Evolution and Diachronic Stylometry in Henry James's 'Major Phase'",
        subtitle: "Testing whether James's prose grows more Latinate across 27 novels and novellas (1871–1917) alongside PCA career drift, the 1897 dictation shift, and passage extraction.",
        summary: "Queries Corpus-DB's /api/v1/stylometry/henry-james dataset across 27 chronological Henry James solo works (2.80M words)—uncovering a macro-etymological paradox in which Latinate content vocabulary rises significantly (ρ = +0.479, p = 0.012) while overall Latinate share stays flat because late James inflates Germanic qualifiers, hedges, and parenthetical dashes after switching to dictation in 1897, replicating Hoover's diachronic PCA (ρ = +0.920) and pairing quantitative trends with close-reading passage extraction.",
        methods: &[
            "REST API",
            "Macro-Etymology",
            "Diachronic Stylometry",
            "Passage Extraction",
        ],
        corpus_note: "27 chronological Henry James solo works (1871–1917 · 2.80M words)",
        reading_time: "12 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/henry-james-macro-etymology.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/henry-james-macro-etymology.ipynb"
        )),
    },
    ExampleStudy {
        slug: "harvard-classics-geographic-map",
        title: "Mapping the Five-Foot Shelf: A Geographic Atlas of the Harvard Classics",
        subtitle: "Charting the historical origin locations, spatio-temporal migration, and canonical boundaries of all 111 works in Dr. Eliot's Harvard Classics.",
        summary: "Queries Corpus-DB's /api/v1/subcorpora/harvard-classics and /geo endpoints live to map all 111 works across 27 centuries—from Homer's Odyssey in Ionia and Confucius in Qufu to Molière's Tartuffe in Paris—engaging Eliot, Rubin, Kirsch, Bloom, Guillory, and Moretti, paired with an embedded map on /subcorpora/harvard-classics.",
        methods: &[
            "REST API",
            "Literary Geography",
            "Canon Studies",
            "Interactive Plotly",
        ],
        corpus_note: "111 Harvard Classics works (800 BCE – 1910 CE · 11.98M words)",
        reading_time: "12 min read",
        published: true,
        body_html: Some(include_str!(
            "../static/examples/harvard-classics-geographic-map.html"
        )),
        notebook_json: Some(include_str!(
            "../../../examples/harvard-classics-geographic-map.ipynb"
        )),
    },
];

pub const V1_ARCHIVE_EXAMPLES: &[V1ExampleLink] = &[
    V1ExampleLink {
        title: "Deducing Plot in The Great Gatsby by Analyzing the Narrative Timeline of Colors",
        filename: "Gatsby_Color_Analysis.ipynb",
        description: "Tracks color words across narrative time in Fitzgerald's novel to map symbolic shifts and plot turning points.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/Gatsby_Color_Analysis.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/Gatsby_Color_Analysis.ipynb",
    },
    V1ExampleLink {
        title: "Astronomical Objects in Science Fiction Literature",
        filename: "Science Fiction.ipynb",
        description: "Queries a Science Fiction subcorpus to measure mentions of planets, moons, and celestial bodies across early sci-fi.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/Science%20Fiction.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/Science%20Fiction.ipynb",
    },
    V1ExampleLink {
        title: "Using Metadata to Approximate Publication Dates for Subject-Specific Texts",
        filename: "Temporal Subject Analysis.ipynb",
        description: "Uses author lifespans and bibliographic metadata to analyze the rise and fall of literary subjects over historical time.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/Temporal%20Subject%20Analysis.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/Temporal%20Subject%20Analysis.ipynb",
    },
    V1ExampleLink {
        title: "Comparative Stylometry & Full-Text Analysis (Austen and Eliot)",
        filename: "fulltext-analysis.ipynb",
        description: "Demonstrates fetching full texts via the Corpus-DB API for lexical comparison across nineteenth-century novelists.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/fulltext-analysis.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/fulltext-analysis.ipynb",
    },
    V1ExampleLink {
        title: "Subject Corpora: Detective/Mystery vs. General Fiction",
        filename: "subject-corpora.ipynb",
        description: "Compiles genre subcorpora from Library of Congress Subject Headings for comparative textual analysis.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/subject-corpora.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/subject-corpora.ipynb",
    },
    V1ExampleLink {
        title: "Dickens Subjects & Austen Wikipedia Categories",
        filename: "example-analyses.ipynb",
        description: "Introductory metadata and category queries exploring Charles Dickens and Jane Austen records.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/example-analyses.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/example-analyses.ipynb",
    },
    V1ExampleLink {
        title: "Analyze Project Gutenberg Books by Subject",
        filename: "subject-analysis.ipynb",
        description: "Explores LCSH distributions and subject co-occurrence across the Project Gutenberg catalog.",
        github_url: "https://github.com/JonathanReeve/corpus-db/blob/v1/examples/subject-analysis.ipynb",
        colab_url: "https://colab.research.google.com/github/JonathanReeve/corpus-db/blob/v1/examples/subject-analysis.ipynb",
    },
];

pub fn find_example(slug: &str) -> Option<&'static ExampleStudy> {
    V2_EXAMPLES.iter().find(|e| e.slug == slug && e.published)
}
