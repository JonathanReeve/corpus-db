//! Pluggable corpus ingestion pipeline, Project Gutenberg adapter, HTML5/text segmenter,
//! offline Wikidata/Open Library enrichers, and atomic snapshot builder.

pub mod adapter;
pub mod builder;
pub mod enrich;
pub mod gutenberg;
pub mod minhash;
pub mod mirror;
pub mod segmenter;
pub mod tei;
pub mod tei_ingest;

pub use adapter::{CorpusAdapter, ExtractedText, RawContentKind, RawRecord, SourceMetadata};
pub use builder::{BuildConfig, BuildReport, build_snapshot, is_partial_volume_title};
pub use enrich::{OpenLibraryEnricher, WikidataEnricher, WikidataRecord};
pub use gutenberg::{GutenbergAdapter, clean_marc_title};
pub use minhash::{compute_minhash_hex, estimate_jaccard_hex};
pub use mirror::{DEFAULT_PG_MIRRORS, MirrorConfig, build_rsync_args, run_pg_mirror};
pub use segmenter::{segment_pg_html, segment_plain_text, strip_pg_text_boilerplate};
pub use tei::{
    ParsedTeiDocument, TeiProvenanceOverrides, assemble_modular_tei, parse_tei_p5,
    resolve_tei_license,
};
pub use tei_ingest::{
    ResegmentReport, TeiIngestManifest, TeiIngestOptions, TeiIngestReport, TeiManifestEntry,
    ingest_tei_manifest, ingest_tei_manifest_with_options, resegment_tei_manifestations,
};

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

    #[test]
    fn tei_p5_parses_dracor_austen_ota_and_rejects_restricted() {
        // 1. DraCor play with standOff Wikidata QID, drama <sp>/<speaker>/<stage>, CC0
        let dracor_xml = r#"<?xml version="1.0" encoding="UTF-8"?>
        <TEI xml:lang="eng" xmlns="http://www.tei-c.org/ns/1.0">
          <teiHeader>
            <fileDesc>
              <titleStmt>
                <title type="main">Hamlet</title>
                <author>Shakespeare, William<idno type="wikidata">Q692</idno></author>
              </titleStmt>
              <publicationStmt>
                <availability><licence target="https://creativecommons.org/publicdomain/zero/1.0/">CC0 1.0</licence></availability>
              </publicationStmt>
              <sourceDesc><bibl><date when="1603">1603</date></bibl></sourceDesc>
            </fileDesc>
          </teiHeader>
          <standOff>
            <listRelation>
              <relation name="wikidata" active="https://dracor.org/entity/shake000001" passive="http://www.wikidata.org/entity/Q41567"/>
            </listRelation>
          </standOff>
          <text>
            <body>
              <div type="act"><head>Act I</head>
                <div type="scene"><head>Scene I</head>
                  <stage>Enter Bernardo and Francisco.</stage>
                  <sp><speaker>BERNARDO</speaker><l>Who's there?</l></sp>
                  <sp><speaker>FRANCISCO</speaker><l>Nay, answer me: stand, and unfold yourself.</l></sp>
                </div>
              </div>
            </body>
          </text>
        </TEI>"#;

        let prov = TeiProvenanceOverrides {
            source_id: "dracor".to_string(),
            source_record_id: "shake:hamlet@abc1234".to_string(),
            source_url: Some("https://github.com/dracor-org/shakedracor".to_string()),
            ..Default::default()
        };
        let parsed = parse_tei_p5(dracor_xml, &prov).expect("parse dracor");
        assert_eq!(parsed.metadata.title, "Hamlet");
        assert_eq!(parsed.metadata.language, "en");
        assert_eq!(parsed.metadata.wikidata_qid.as_deref(), Some("Q41567"));
        assert_eq!(parsed.metadata.original_pub_year, Some(1603));
        assert_eq!(parsed.metadata.license.as_ref().unwrap().spdx_id, "CC0-1.0");
        assert!(parsed.extracted.has_drama);
        assert!(parsed.extracted.has_verse);
        assert_eq!(parsed.extracted.quality_tier, QualityTier::GoldTei);
        assert!(
            parsed
                .extracted
                .plain_text
                .contains("BERNARDO. Who's there?")
        );

        // 2. Restricted OTA file MUST be rejected (license == None)
        let restricted_xml = r#"<TEI xmlns="http://www.tei-c.org/ns/1.0">
          <teiHeader><fileDesc>
            <titleStmt><title>Secret Text</title></titleStmt>
            <publicationStmt><availability status="restricted"><p>All rights reserved. Academic use only.</p></availability></publicationStmt>
          </fileDesc></teiHeader>
          <text><body><p>Private text here.</p></body></text>
        </TEI>"#;
        let p_res = parse_tei_p5(
            restricted_xml,
            &TeiProvenanceOverrides {
                source_id: "ota".to_string(),
                source_record_id: "ota:9999".to_string(),
                default_license_spdx: Some("CC-BY-4.0".to_string()),
                ..Default::default()
            },
        )
        .expect("parse restricted");
        assert!(p_res.metadata.license.is_none());

        // 3. Unspecified license (no prohibiting clause) is KEPT as LicenseRef-Unspecified
        let unspecified_xml = r#"<TEI xmlns="http://www.tei-c.org/ns/1.0">
          <teiHeader><fileDesc>
            <titleStmt><title>Historical Edition</title></titleStmt>
            <publicationStmt><p>Digitized 1998</p></publicationStmt>
          </fileDesc></teiHeader>
          <text><body><p>Public historical text without a formal SPDX tag.</p></body></text>
        </TEI>"#;
        let p_unspec = parse_tei_p5(unspecified_xml, &prov).expect("parse unspecified");
        assert_eq!(
            p_unspec.metadata.license.as_ref().unwrap().spdx_id,
            "LicenseRef-Unspecified"
        );
    }

    #[test]
    fn incremental_tei_ingest_upgrades_existing_pg_work_to_gold_tei() {
        let fixtures = fixtures_dir();
        let tmp = TempDir::new().expect("tempdir");
        let snap_dir = tmp.path().join("snap");

        let mut cfg = BuildConfig::new(&snap_dir);
        cfg.snapshot_id = "tei-align-test".to_string();
        cfg.wikidata_path = Some(fixtures.join("enrichment/wikidata_sample.ndjson"));
        cfg.openlibrary_path = Some(fixtures.join("enrichment/openlibrary_works_sample.tsv.gz"));
        let adapter = GutenbergAdapter;
        build_snapshot(&[(&adapter, &fixtures.join("pg"))], &cfg).expect("build pg snap");

        // Create a TEI edition of Pride and Prejudice (same QID Q170583) + a new TEI-only work
        let tei_dir = tmp.path().join("tei");
        std::fs::create_dir_all(&tei_dir).unwrap();
        let pp_tei_path = tei_dir.join("pp.xml");
        std::fs::write(
            &pp_tei_path,
            r#"<?xml version="1.0" encoding="UTF-8"?>
            <TEI xml:lang="eng" xmlns="http://www.tei-c.org/ns/1.0">
              <teiHeader><fileDesc>
                <titleStmt><title type="main">Pride and Prejudice</title><author>Austen, Jane, 1775-1817</author></titleStmt>
                <publicationStmt><availability><p>Licensed under http://creativecommons.org/licenses/by-nc-sa/3.0/</p></availability></publicationStmt>
              </fileDesc></teiHeader>
              <text><body>
                <div type="chapter"><head>Chapter 1</head>
                  <p>It is a truth universally acknowledged, that a single man in possession of a good fortune, must be in want of a wife. However little known the feelings or views of such a man may be on his first entering a neighbourhood, this truth is so well fixed in the minds of the surrounding families.</p>
                </div>
              </body></text>
            </TEI>"#,
        )
        .unwrap();

        let manifest_path = tei_dir.join("manifest.json");
        let m = TeiIngestManifest {
            entries: vec![TeiManifestEntry {
                source_id: "austen-said".to_string(),
                source_record_id: "aus.001@deadbeef".to_string(),
                manifestation_id: "austen-said:aus.001@deadbeef".to_string(),
                source_url: Some(
                    "https://github.com/CDRH/data_austen/blob/deadbeef/source/tei/aus.001.xml"
                        .to_string(),
                ),
                issued_date: Some("2020-11-02".to_string()),
                tei_path: Some(pp_tei_path),
                header_path: None,
                part_paths: Vec::new(),
                default_license_spdx: None,
                wikidata_qid_override: Some("Q170583".to_string()),
                title_override: None,
                author_override: None,
                language_override: None,
                original_pub_year_override: Some(1813),
            }],
        };
        std::fs::write(&manifest_path, serde_json::to_string_pretty(&m).unwrap()).unwrap();

        let rep = ingest_tei_manifest(&snap_dir, &manifest_path, false).expect("ingest tei");
        assert_eq!(rep.ingested, 1);
        assert_eq!(rep.aligned_existing_work, 1);
        assert_eq!(rep.created_new_work, 0);

        let snap = Snapshot::open(&snap_dir).expect("reopen snapshot");
        let work_detail = snap.sqlite.get_work("wd:Q170583").expect("Q170583");
        // Both PG and GoldTei manifestations exist, and GoldTei is automatically promoted to best!
        assert_eq!(work_detail.manifestations.len(), 2);
        assert_eq!(
            work_detail.work.best_manifestation_id.as_deref(),
            Some("austen-said:aus.001@deadbeef")
        );
        let tei_raw = snap
            .load_tei("austen-said:aus.001@deadbeef")
            .expect("load tei");
        assert!(tei_raw.contains("<TEI"));
    }

    #[test]
    fn work_aligner_normalizes_dates_diacritics_and_subtitles() {
        use crate::tei_ingest::{core_align_title, extract_surname, norm_align_title};

        assert_eq!(extract_surname("Charles Dickens, 1812-1870"), "dickens");
        assert_eq!(extract_surname("Austen, Jane (1775-1817)"), "austen");
        assert_eq!(extract_surname("Honoré de Balzac"), "balzac");
        assert_eq!(extract_surname("Sir Walter Scott, 1771-1832"), "scott");

        assert_eq!(
            norm_align_title("Frankenstein, or, The Modern Prometheus"),
            "frankenstein"
        );
        assert_eq!(norm_align_title("Les Misérables"), "miserables");
        assert_eq!(
            core_align_title(&norm_align_title(
                "The Life and Strange Surprizing Adventures of Robinson Crusoe"
            )),
            "robinson crusoe"
        );
    }

    #[test]
    fn story_starting_with_by_stays_bodymatter_and_titlepage_becomes_frontmatter() {
        let html = r#"<!doctype html><html><body>
            <p>CHANGELING AND OTHER STORIES</p>
            <p>BY DONN BYRNE</p>
            <p>New York &amp; London THE CENTURY CO.</p>
            <p>Copyright, 1923, by The Century Co.</p>
            <p>DEDICATION</p>
            <p>So you are going to bring out a book of your stories.</p>
            <div class="chapter"><h2>CHANGELING</h2></div>
            <p>To outward appearance the whole of the courtroom scene was drab, ordinary.</p>
            <div class="chapter"><h2>THE BARNACLE GOOSE</h2></div>
            <p>He might have been a hundred years away, he thought.</p>
            <div class="chapter"><h2>BY ORDEAL OF JUSTICE</h2></div>
            <p>In the autumn of that year the hills were dark with rain and mist.</p>
        </body></html>"#;

        let extracted = segment_pg_html(html, html.as_bytes().to_vec());
        assert_eq!(extracted.segments.len(), 4);
        assert_eq!(extracted.segments[0].division, SegmentDivision::Frontmatter);
        assert!(extracted.segments[0].text.contains("Copyright, 1923"));
        assert_eq!(extracted.segments[3].division, SegmentDivision::Bodymatter);
        assert_eq!(
            extracted.segments[3].title.as_deref(),
            Some("BY ORDEAL OF JUSTICE")
        );
    }

    #[test]
    fn pg_rdf_marc_pub_year_validates_against_author_lifespan() {
        use crate::gutenberg::extract_validated_pg_pub_year;

        assert_eq!(
            extract_validated_pg_pub_year(
                "  $aLondon :$bHodder and Stoughton Limited, $c1927.",
                Some(1862),
                Some(1943)
            ),
            Some(1927)
        );
        assert_eq!(
            extract_validated_pg_pub_year(
                "  $aNew York :$bCentury, $cc1923.",
                Some(1889),
                Some(1928)
            ),
            Some(1923)
        );
        assert_eq!(
            extract_validated_pg_pub_year("1923", Some(1863), Some(1947)),
            Some(1923)
        );
        // Reject modern e-book / reprint dates outside the historical PD window or author lifespan
        assert_eq!(
            extract_validated_pg_pub_year("Catholic Software, 1999", Some(1500), Some(1560)),
            None
        );
        assert_eq!(
            extract_validated_pg_pub_year("1910", Some(1800), Some(1850)),
            None
        );
    }

    #[test]
    fn enrichers_reject_pre_birth_dates_and_preserve_wikidata_ol_key() {
        use corpus_core::{Agent, Work, WorkAgent};

        let mut work = Work {
            work_id: "wd:Q1475956".to_string(),
            title: "Melmoth the Wanderer".to_string(),
            sort_title: "melmoth the wanderer".to_string(),
            original_pub_year: None,
            wikidata_qid: None,
            openlibrary_key: Some("/works/OL2458892W".to_string()),
            viaf_id: None,
            primary_language: Some("en".to_string()),
            description: None,
            best_manifestation_id: None,
            best_quality_rank: 35,
            total_downloads: 0,
            agents: vec![WorkAgent {
                agent: Agent {
                    agent_id: "pg:agent:5828".to_string(),
                    name: "Maturin, Charles Robert".to_string(),
                    sort_name: "maturin, charles robert".to_string(),
                    birth_year: Some(1780),
                    death_year: Some(1824),
                    wikidata_qid: Some("Q561027".to_string()),
                    viaf_id: None,
                    gender: Some("male".to_string()),
                    nationality: None,
                },
                role: "creator".to_string(),
            }],
            subjects: Vec::new(),
        };

        let wd = WikidataEnricher::default();
        let bad_rec = WikidataRecord {
            record_kind: Some("work".to_string()),
            pg_id: Some("53685".to_string()),
            wikipedia_url: None,
            openlibrary_key: Some("/works/OL2458892W".to_string()),
            work_qid: "Q1475956".to_string(),
            work_label_en: Some("Melmoth the Wanderer".to_string()),
            original_language: Some("en".to_string()),
            original_pub_year: Some(67),
            genres: Vec::new(),
            settings: Vec::new(),
            characters: Vec::new(),
            motifs: Vec::new(),
            main_subjects: Vec::new(),
            movements: Vec::new(),
            time_periods: Vec::new(),
            forms: Vec::new(),
            author_qid: Some("Q561027".to_string()),
            author_gender: None,
            author_nationality: None,
            viaf_id: None,
        };
        wd.enrich_work_record(&bad_rec, "53685", &mut work);
        assert_eq!(work.original_pub_year, None);
        assert_eq!(work.openlibrary_key.as_deref(), Some("/works/OL2458892W"));
    }

    #[test]
    fn tei_nested_act_scene_and_part_chapter_preserve_hierarchical_titles() {
        let dracor_xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<TEI xmlns="http://www.tei-c.org/ns/1.0" xml:lang="en">
  <teiHeader>
    <fileDesc>
      <titleStmt><title>Test Drama</title><author>William Shakespeare</author></titleStmt>
      <publicationStmt><availability status="free"><licence target="https://creativecommons.org/publicdomain/zero/1.0/">CC0</licence></availability></publicationStmt>
      <sourceDesc><bibl><date when="1600">1600</date></bibl></sourceDesc>
    </fileDesc>
  </teiHeader>
  <text>
    <body>
      <div type="act" n="1">
        <head>ACT 1</head>
        <div type="scene" n="1">
          <head>Scene 1</head>
          <sp><speaker>THESEUS</speaker><p>Now, fair Hippolyta, our nuptial hour draws on apace.</p></sp>
        </div>
        <div type="scene" n="2">
          <head>Scene 2</head>
          <sp><speaker>QUINCE</speaker><p>Is all our company here?</p></sp>
        </div>
      </div>
      <div type="act" n="2">
        <head>THE PLAY TITLE</head>
        <head>ACTVS 2.</head>
        <div type="scene" n="1">
          <head>SCENA 1.</head>
          <sp><speaker>PUCK</speaker><p>How now, spirit! whither wander you?</p></sp>
        </div>
        <div type="scene" n="2">
          <head>ACTVS 2. SCENA 2.</head>
          <sp><speaker>TITANIA</speaker><p>Come, now a roundel and a fairy song.</p></sp>
        </div>
      </div>
      <div type="act" n="3">
        <div type="scene" n="1">
          <sp><speaker>BOTTOM</speaker><p>Are we all met?</p></sp>
        </div>
      </div>
    </body>
  </text>
</TEI>"#;

        let prov = TeiProvenanceOverrides {
            source_id: "dracor-shake".to_string(),
            source_record_id: "test-drama".to_string(),
            default_license_spdx: Some("CC0-1.0".to_string()),
            ..Default::default()
        };
        let parsed = parse_tei_p5(dracor_xml, &prov).expect("parse DraCor");
        let titles: Vec<Option<&str>> = parsed
            .extracted
            .segments
            .iter()
            .map(|s| s.title.as_deref())
            .collect();
        assert_eq!(
            titles,
            vec![
                Some("ACT 1, Scene 1"),
                Some("ACT 1, Scene 2"),
                Some("ACTVS 2., SCENA 1."),
                Some("ACTVS 2. SCENA 2."),
                Some("Act 3, Scene 1"),
            ]
        );
    }
}
