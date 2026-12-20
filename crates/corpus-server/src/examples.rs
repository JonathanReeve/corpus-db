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

    pub fn binder_url(&self) -> String {
        format!(
            "https://mybinder.org/v2/gh/JonathanReeve/corpus-db/main?labpath=examples/{}.ipynb",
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
        subtitle: "SpaCy-native stylometry, Rolling Delta, and paragraph-scale seams in Charles Dickens & Wilkie Collins's 1867 collaboration.",
        summary: "Trains Cosine/Würzburg Delta, Burrows's Delta, Linear SVM, and Nearest Shrunken Centroids on 50 solo Dickens and Collins novels directly from Corpus-DB's precomputed SpaCy Parquet archive—validating Acts II & III at 100% and pinpointing the scene and mid-chapter handoffs inside jointly written Acts I and IV.",
        methods: &[
            "Cosine / Würzburg Delta",
            "SpaCy POS & Syntax",
            "Rolling Stylometry",
            "Linear SVM",
        ],
        corpus_note: "50 solo Victorian novels + No Thoroughfare (wd:Q7045074)",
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
        summary: "Compiles three balanced 30-novel corpora via Corpus-DB metadata and fiction-classifier scores, compares Hoover's dispersion-aware Zeta against Dunning's G² and weighted log-odds with SpaCy proper-noun filtering, and visualizes each genre's lexical fingerprint.",
        methods: &[
            "Craig's Zeta",
            "Welch's t-test",
            "Fightin' Words",
            "Word Clouds",
        ],
        corpus_note: "90 length-matched novels (30 per genre)",
        reading_time: "Coming soon",
        published: false,
        body_html: None,
        notebook_json: None,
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
