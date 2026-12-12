//! Pluggable corpus ingestion pipeline, Project Gutenberg adapter, HTML5/text segmenter,
//! offline Wikidata/Open Library enrichers, and atomic snapshot builder.

pub mod adapter;
pub mod builder;
pub mod enrich;
pub mod gutenberg;
pub mod minhash;
pub mod mirror;
pub mod segmenter;

pub use adapter::{CorpusAdapter, ExtractedText, RawContentKind, RawRecord, SourceMetadata};
pub use builder::{BuildConfig, BuildReport, build_snapshot, is_partial_volume_title};
pub use enrich::{OpenLibraryEnricher, WikidataEnricher, WikidataRecord};
pub use gutenberg::{GutenbergAdapter, clean_marc_title};
pub use minhash::{compute_minhash_hex, estimate_jaccard_hex};
pub use mirror::{DEFAULT_PG_MIRRORS, MirrorConfig, build_rsync_args, run_pg_mirror};
pub use segmenter::{segment_pg_html, segment_plain_text, strip_pg_text_boilerplate};

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use corpus_core::{QualityTier, SegmentDivision, SegmentKind, Snapshot, WorksFilter};
    use tempfile::TempDir;

    use super::*;

    fn fixtures_dir() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("..")
            .join("..")
            .join("fixtures")
    }

    #[test]
    fn build_and_verify_full_fixture_snapshot() {
        let fixtures = fixtures_dir();
        let pg_dir = fixtures.join("pg");
        let wd_path = fixtures.join("enrichment/wikidata_sample.ndjson");
        let ol_path = fixtures.join("enrichment/openlibrary_works_sample.tsv.gz");

        let tmp = TempDir::new().expect("tempdir");
        let out_dir = tmp.path().join("releases/test-v2");

        let mut cfg = BuildConfig::new(&out_dir);
        cfg.snapshot_id = "fixture-test-001".to_string();
        cfg.wikidata_path = Some(wd_path);
        cfg.openlibrary_path = Some(ol_path);

        let adapter = GutenbergAdapter;
        let report = build_snapshot(&[(&adapter, &pg_dir)], &cfg).expect("snapshot build");

        // 13 fixture dirs: 12 US Public Domain + 1 Copyrighted (pg99999 must be skipped!)
        assert_eq!(report.manifest.work_count, 12);
        assert_eq!(report.manifest.manifestation_count, 12);
        assert_eq!(report.skipped_non_pd, 1);
        assert_eq!(report.skipped_errors, 0);
        assert!(report.enriched_wikidata >= 8);
        assert!(report.enriched_openlibrary >= 4);

        // Open read-only snapshot and inspect diverse literary fixtures!
        let snap = Snapshot::open(&out_dir).expect("open snapshot");

        // 1. Pride and Prejudice (DP HTML5, ToC, Preface, 3 Chapters, Footnotes, Page numbers, Wikidata+OL)
        let pp = snap.sqlite.get_manifestation("pg:1342").expect("pg:1342");
        assert_eq!(pp.manifestation.quality_tier, QualityTier::DpHtml5);
        assert!(pp.manifestation.has_paratext);
        assert_eq!(pp.manifestation.chapter_count, 3);
        let pp_text = snap.load_plain_text("pg:1342").unwrap();
        assert!(!pp_text.contains("START OF THE PROJECT GUTENBERG"));
        assert!(!pp_text.contains("Updated editions will replace"));
        assert!(pp_text.contains("truth universally acknowledged"));
        let pp_segs = snap.load_segments("pg:1342").unwrap();
        assert!(
            pp_segs
                .iter()
                .any(|s| s.division == SegmentDivision::Frontmatter
                    && s.kind == SegmentKind::Preface)
        );
        assert!(
            pp_segs
                .iter()
                .any(|s| s.division == SegmentDivision::Backmatter
                    && s.kind == SegmentKind::Footnote)
        );
        let ch1 = pp_segs
            .iter()
            .find(|s| s.title.as_deref() == Some("Chapter I."))
            .expect("Chapter I");
        assert_eq!(ch1.page_numbers, vec!["1".to_string()]);
        // Wikidata + Open Library enrichment check
        let pp_work = snap.sqlite.get_work(&pp.manifestation.work_id).unwrap();
        assert_eq!(pp_work.work.wikidata_qid.as_deref(), Some("Q170583"));
        assert_eq!(pp_work.work.original_pub_year, Some(1813));
        assert_eq!(
            pp_work.work.openlibrary_key.as_deref(),
            Some("/works/OL66554W")
        );
        assert!(
            pp_work
                .work
                .subjects
                .iter()
                .any(|s| s.scheme == "setting" && s.value == "Hertfordshire")
        );

        // 2. Romeo and Juliet (Drama HTML5)
        let rj = snap.sqlite.get_manifestation("pg:1513").expect("pg:1513");
        assert!(rj.manifestation.has_drama);
        assert!(rj.manifestation.has_verse);

        // 3. Alice in Wonderland (Prose + Embedded Verse preserved!)
        let alice = snap.sqlite.get_manifestation("pg:11").expect("pg:11");
        assert!(alice.manifestation.has_verse);
        let alice_text = snap.load_plain_text("pg:11").unwrap();
        assert!(alice_text.contains("How doth the little crocodile\nImprove his shining tail,"));

        // 4. Legacy PG HTML (Sherlock Holmes pg1661)
        let holmes = snap.sqlite.get_manifestation("pg:1661").expect("pg:1661");
        assert_eq!(holmes.manifestation.quality_tier, QualityTier::LegacyPgHtml);
        assert_eq!(holmes.manifestation.chapter_count, 2);
        let holmes_text = snap.load_plain_text("pg:1661").unwrap();
        assert!(!holmes_text.contains("START OF THE PROJECT GUTENBERG"));
        assert!(holmes_text.contains("Baker Street"));

        // 5. Legacy <pre> HTML (A Christmas Carol pg46)
        let carol = snap.sqlite.get_manifestation("pg:46").expect("pg:46");
        assert_eq!(carol.manifestation.quality_tier, QualityTier::LegacyPgHtml);
        assert_eq!(carol.manifestation.chapter_count, 2);
        assert!(carol.manifestation.has_paratext);

        // 6. Plain text (Dorian Gray pg174 + Leaves of Grass pg1322 verse protection)
        let dorian = snap.sqlite.get_manifestation("pg:174").expect("pg:174");
        assert_eq!(dorian.manifestation.quality_tier, QualityTier::PlainText);
        assert_eq!(dorian.manifestation.chapter_count, 2);
        assert!(dorian.manifestation.has_paratext);

        let whitman = snap.sqlite.get_manifestation("pg:1322").expect("pg:1322");
        assert_eq!(whitman.manifestation.quality_tier, QualityTier::PlainText);
        assert!(whitman.manifestation.has_verse);
        let whitman_text = snap.load_plain_text("pg:1322").unwrap();
        assert!(
            whitman_text.contains(
                "I celebrate myself, and sing myself,\nAnd what I assume you shall assume,"
            )
        );

        // 7. French fixture (Les Misérables pg17989) + diacritic-insensitive search
        let fr_works = snap
            .sqlite
            .list_works(&WorksFilter {
                lang: Some("fr".to_string()),
                ..Default::default()
            })
            .unwrap();
        assert_eq!(fr_works.items.len(), 1);
        assert_eq!(fr_works.items[0].title, "Les Misérables");
        let fr_hits = snap
            .sqlite
            .search_kwic("Miserables", Some("fr"), 5, 0)
            .unwrap();
        assert_eq!(fr_hits.len(), 1);

        // 8. Negative copyrighted fixture MUST NOT exist
        assert!(snap.sqlite.get_manifestation("pg:99999").is_err());

        // 9. MinHash similarity sanity check
        let mh1 = compute_minhash_hex(&pp_text);
        let mh2 = compute_minhash_hex(&pp_text);
        let mh3 = compute_minhash_hex(&holmes_text);
        assert_eq!(estimate_jaccard_hex(&mh1, &mh2), Some(1.0));
        assert!(estimate_jaccard_hex(&mh1, &mh3).unwrap() < 0.2);

        // 10. Partial-volume detection favors complete editions over split volumes
        assert!(is_partial_volume_title("Pride and Prejudice, Volume 1"));
        assert!(is_partial_volume_title("Les Misérables, Vol. II"));
        assert!(is_partial_volume_title("Ethics — Part 1"));
        assert!(!is_partial_volume_title("Pride and Prejudice"));
        assert!(!is_partial_volume_title(
            "Les Misérables, Complete (Volumes 1-5)"
        ));
    }

    #[test]
    fn clean_marc_title_strips_subfields_and_preserves_currency() {
        assert_eq!(
            clean_marc_title("Peter Pan : $b [Peter and Wendy]"),
            "Peter Pan: [Peter and Wendy]"
        );
        assert_eq!(
            clean_marc_title("Black Beauty : $b The autobiography of a horse"),
            "Black Beauty: The autobiography of a horse"
        );
        assert_eq!(
            clean_marc_title("The $30,000 Bequest, and Other Stories"),
            "The $30,000 Bequest, and Other Stories"
        );
        assert_eq!(
            clean_marc_title("History of Tom Jones : $b a Foundling / $c by Henry Fielding"),
            "History of Tom Jones: a Foundling"
        );
    }

    #[test]
    fn heading_only_chapter_divs_preserve_sibling_paragraphs() {
        let html = r#"<!doctype html><html><body>
            <header id="pg-header"><div id="pg-start-separator">*** START ***</div></header>
            <div class="chapter"><h2>PREFACE.</h2></div>
            <p>The event on which this fiction is founded has been supposed possible.</p>
            <div class="chapter"><h2>LETTER I.</h2></div>
            <p>You will rejoice to hear that no disaster has accompanied the commencement of an enterprise.</p>
            <div class="chapter"><h2>LETTER II.</h2></div>
            <p>How slowly the time passes here, encompassed as I am by frost and snow!</p>
        </body></html>"#;

        let extracted = segment_pg_html(html, html.as_bytes().to_vec());
        assert!(extracted.plain_text.contains("no disaster has accompanied"));
        assert!(
            extracted
                .plain_text
                .contains("encompassed as I am by frost")
        );
        assert!(extracted.word_count >= 35);
        assert_eq!(extracted.segments.len(), 3);
        assert_eq!(extracted.segments[0].division, SegmentDivision::Frontmatter);
        assert_eq!(extracted.segments[0].kind, SegmentKind::Preface);
        assert_eq!(extracted.segments[1].division, SegmentDivision::Bodymatter);
        assert_eq!(extracted.segments[1].kind, SegmentKind::Letter);
        assert_eq!(extracted.segments[2].division, SegmentDivision::Bodymatter);
    }

    #[test]
    fn tom_jones_frontmatter_and_dedication_headings_merge_cleanly() {
        let html = r##"<!doctype html><html><body>
            <h1>THE HISTORY OF TOM JONES, A FOUNDLING</h1>
            <h2>By Henry Fielding</h2>
            <p><b>CONTENTS</b></p>
            <p class="toc"><a href="#c1">Chapter i.</a></p>
            <p class="toc"><a href="#c2">Chapter ii.</a></p>
            <p class="toc"><a href="#c3">Chapter iii.</a></p>
            <p class="toc"><a href="#c4">Chapter iv.</a></p>
            <h2>To the Honourable</h2>
            <h3>GEORGE LYTTLETON, ESQ;</h3>
            <p>SIR, Notwithstanding your constant refusal, when I have asked leave to prefix your name to this dedication.</p>
            <h3>HENRY FIELDING.</h3>
            <h2>BOOK I. — BIRTH OF THE FOUNDLING</h2>
            <h3>Chapter i. — The introduction to the work</h3>
            <p>An author ought to consider himself, not as a gentleman who gives a private treat.</p>
            <h3>Chapter ii. — A short description of squire Allworthy</h3>
            <p>In that part of the western division of this kingdom which is commonly called Somersetshire.</p>
        </body></html>"##;

        let extracted = segment_pg_html(html, html.as_bytes().to_vec());
        assert_eq!(extracted.segments[0].division, SegmentDivision::Frontmatter);
        assert_eq!(extracted.segments[0].kind, SegmentKind::Toc);
        assert_eq!(extracted.segments[1].division, SegmentDivision::Frontmatter);
        assert_eq!(extracted.segments[1].kind, SegmentKind::Dedication);
        // "To the Honourable", "GEORGE LYTTLETON, ESQ;", and "HENRY FIELDING." merged into 1 dedication!
        assert!(extracted.segments[1].text.contains("HENRY FIELDING."));
        assert!(
            !extracted
                .segments
                .iter()
                .any(|s| s.title.as_deref() == Some("To the Honourable"))
        );
        assert!(extracted.segments.iter().any(|s| {
            s.division == SegmentDivision::Bodymatter
                && s.title
                    .as_deref()
                    .is_some_and(|t| t.starts_with("Chapter i."))
        }));
    }

    #[test]
    fn wikidata_richness_prefers_canonical_work_over_edition_items() {
        let tmp = TempDir::new().expect("tempdir");
        let p = tmp.path().join("wd.ndjson");
        let ndjson = concat!(
            r#"{"record_kind":"work","pg_id":"41445","wikipedia_url":null,"openlibrary_key":null,"work_qid":"Q140774041","original_pub_year":2012,"genres":[],"settings":[],"characters":[],"author_qid":"Q47152","author_gender":"female","author_nationality":"UK","viaf_id":null}"#,
            "\n",
            r#"{"record_kind":"work","pg_id":"41445","wikipedia_url":"https://en.wikipedia.org/wiki/Frankenstein","openlibrary_key":"/works/OL25595002W","work_qid":"Q150827","original_language":"en","original_pub_year":1818,"genres":["Gothic fiction"],"settings":[],"characters":[],"author_qid":"Q47152","author_gender":"female","author_nationality":"UK","viaf_id":"185508590"}"#,
            "\n"
        );
        std::fs::write(&p, ndjson).unwrap();
        let enricher = WikidataEnricher::from_ndjson(&p).unwrap();
        let matched = enricher
            .lookup_work(
                Some("41445"),
                Some("https://en.wikipedia.org/wiki/Frankenstein"),
                None,
            )
            .expect("matched");
        assert_eq!(matched.work_qid, "Q150827");
        assert_eq!(matched.original_pub_year, Some(1818));
        assert_eq!(matched.original_language.as_deref(), Some("en"));
    }
}
