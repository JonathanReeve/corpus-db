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
        slug: "henry-james-macro-etymology",
        title: "Macro-Etymological Evolution in Henry James's 'Major Phase'",
        subtitle: "Testing whether James's prose grows more Latinate across his career (1871–1917) with macro-etym passage extraction.",
        summary: "Builds a chronological Henry James corpus from Corpus-DB, tracks Germanic vs. Latinate/French lexical proportions across early, middle, and late phases using macro-etym, and extracts his most Latinate and most Anglo-Saxon passages for close reading.",
        methods: &[
            "Macro-Etymology",
            "Diachronic Stylistics",
            "Passage Extraction",
        ],
        corpus_note: "20+ chronological Henry James novels & novellas",
        reading_time: "Coming soon",
        published: false,
        body_html: None,
        notebook_json: None,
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
