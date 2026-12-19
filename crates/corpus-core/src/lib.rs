//! Core domain types, WEMI RDF/Oxigraph store, SQLite FTS5 index, zstd blobs, and snapshot exports.

pub mod annotations;
pub mod blobs;
pub mod embeddings;
pub mod error;
pub mod export;
pub mod model;
pub mod rdf;
pub mod snapshot;
pub mod sqlite;
pub mod subcorpora;

pub const SCHEMA_VERSION: u32 = 1;

pub use annotations::{AnnotationStore, AnnotationSummary, EntitySpan, TokenAnnotation};
pub use blobs::{BlobRef, BlobStore, sha256_file};
pub use embeddings::{EmbeddingIndex, SimilarWorkHit, SimilarWorkScore};
pub use error::{CoreError, CoreResult};
pub use export::{export_manifestations_parquet, export_works_parquet};
pub use model::*;
pub use rdf::{RdfStore, work_to_canonical_quads};
pub use snapshot::Snapshot;
pub use sqlite::{MinhashSeed, SqliteIndex, WorkAlignmentSeed, sanitize_fts5_query};
pub use subcorpora::{
    SubcorpusDetail, SubcorpusFilter, SubcorpusSpec, SubcorpusSummary, featured_subcorpora,
    find_subcorpus,
};

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;

    use chrono::Utc;
    use tempfile::TempDir;

    use super::*;

    fn sample_work_and_manifestation() -> (Work, Expression, Manifestation, Vec<Segment>) {
        let agent = Agent {
            agent_id: "pg:agent:68".to_string(),
            name: "Austen, Jane".to_string(),
            sort_name: "austen, jane".to_string(),
            birth_year: Some(1775),
            death_year: Some(1817),
            wikidata_qid: Some("Q36322".to_string()),
            viaf_id: Some("102333412".to_string()),
            gender: Some("female".to_string()),
            nationality: Some("United Kingdom".to_string()),
        };

        let work = Work {
            work_id: "w:Q170583".to_string(),
            title: "Pride and Prejudice".to_string(),
            sort_title: normalize_sort_title("Pride and Prejudice"),
            original_pub_year: Some(1813),
            wikidata_qid: Some("Q170583".to_string()),
            openlibrary_key: Some("/works/OL66554W".to_string()),
            viaf_id: None,
            primary_language: Some("en".to_string()),
            description: Some("Novel of manners".to_string()),
            best_manifestation_id: Some("pg:1342".to_string()),
            best_quality_rank: QualityTier::DpHtml5.rank(),
            total_downloads: 65000,
            agents: vec![WorkAgent {
                agent,
                role: "creator".to_string(),
            }],
            subjects: vec![
                Subject {
                    scheme: "lcc".to_string(),
                    value: "PR".to_string(),
                },
                Subject {
                    scheme: "lcsh".to_string(),
                    value: "England -- Fiction".to_string(),
                },
                Subject {
                    scheme: "genre".to_string(),
                    value: "novel of manners".to_string(),
                },
                Subject {
                    scheme: "setting".to_string(),
                    value: "Hertfordshire".to_string(),
                },
            ],
        };

        let expr = Expression {
            expression_id: "e:Q170583:en".to_string(),
            work_id: work.work_id.clone(),
            language: "en".to_string(),
            translator: None,
            spelling_variant: None,
        };

        let segs = vec![Segment {
            segment_idx: 0,
            division: SegmentDivision::Bodymatter,
            kind: SegmentKind::Chapter,
            title: Some("Chapter I.".to_string()),
            word_count: 23,
            char_offset: 0,
            char_len: 120,
            text: "It is a truth universally acknowledged, that a single man in possession of a good fortune, must be in want of a wife.".to_string(),
            html: Some("<section class=\"chapter\"><h2>Chapter I.</h2><p>It is a truth universally acknowledged.</p></section>".to_string()),
            page_numbers: vec!["1".to_string()],
        }];

        let manif = Manifestation {
            manifestation_id: "pg:1342".to_string(),
            expression_id: expr.expression_id.clone(),
            work_id: work.work_id.clone(),
            source_id: "gutenberg".to_string(),
            source_record_id: "1342".to_string(),
            source_url: Some("https://www.gutenberg.org/ebooks/1342".to_string()),
            title: work.title.clone(),
            language: "en".to_string(),
            license_spdx: "LicenseRef-US-Public-Domain".to_string(),
            license_category: LicenseCategory::Permissive,
            us_public_domain: true,
            rights_statement: Some("Public domain in the USA.".to_string()),
            markup_format: MarkupFormat::Html5,
            quality_tier: QualityTier::DpHtml5,
            quality_rank: QualityTier::DpHtml5.rank(),
            word_count: 23,
            char_count: 120,
            chapter_count: 1,
            has_verse: false,
            has_drama: false,
            has_paratext: false,
            minhash_hex: Some("deadbeef".to_string()),
            issued_date: Some("1998-06-01".to_string()),
            downloads: 65000,
            blobs: ManifestationBlobs::default(),
        };

        (work, expr, manif, segs)
    }

    #[test]
    fn roundtrip_full_snapshot_storage_and_verification() {
        let tmp = TempDir::new().expect("tempdir");
        let dir = tmp.path();

        let (work, expr, mut manif, segs) = sample_work_and_manifestation();

        // 1. BlobStore round-trip
        let blobs = BlobStore::new(dir.join("blobs"));
        let txt_ref = blobs.put_str(&segs[0].text).expect("put text");
        let html_ref = blobs
            .put_str(segs[0].html.as_deref().unwrap_or_default())
            .expect("put html");
        let segs_json = serde_json::to_string(&segs).expect("serialize segs");
        let segs_ref = blobs.put_str(&segs_json).expect("put segs");

        manif.blobs.plain_text_sha256 = Some(txt_ref.sha256.clone());
        manif.blobs.clean_html_sha256 = Some(html_ref.sha256.clone());
        manif.blobs.segments_sha256 = Some(segs_ref.sha256.clone());

        assert_eq!(blobs.get_string(&txt_ref.sha256).unwrap(), segs[0].text);
        assert!(matches!(
            blobs.get_bytes("../etc/passwd"),
            Err(CoreError::InvalidInput(_))
        ));

        // 2. SQLite + FTS5 round-trip
        let index_path = dir.join("index.sqlite");
        let sqlite = SqliteIndex::create(&index_path).expect("create sqlite");
        sqlite.set_meta("snapshot_id", "test-snap-1").unwrap();
        sqlite.set_meta("built_at", "2026-12-11T00:00:00Z").unwrap();
        sqlite.insert_work(&work).unwrap();
        sqlite.insert_expression(&expr).unwrap();
        sqlite.insert_manifestation(&manif).unwrap();
        let toc: Vec<SegmentSummary> = segs.iter().map(Segment::summary).collect();
        sqlite
            .insert_segments_toc(&manif.manifestation_id, &toc)
            .unwrap();
        sqlite
            .insert_fts_document(
                &manif.manifestation_id,
                &work.work_id,
                &work.title,
                "Austen, Jane",
                "England -- Fiction PR",
                &segs[0].text,
            )
            .unwrap();
        sqlite.finalize().unwrap();

        // 3. Oxigraph RDF round-trip + N-Quads export
        let rdf_dir = dir.join("oxigraph");
        let rdf = RdfStore::open_read_write(&rdf_dir).expect("open rdf");
        let quads = work_to_canonical_quads(&work, &[expr], std::slice::from_ref(&manif)).unwrap();
        let loaded = rdf.bulk_load_quads(quads).unwrap();
        assert!(loaded > 15);
        let nq_path = dir.join("exports/graph.nq.zst");
        let exported_triples = rdf.export_nquads_zst(&nq_path).unwrap();
        assert!(exported_triples > 15);
        drop(rdf);

        // 4. Parquet exports
        let works_pq = dir.join("exports/works.parquet");
        let manifs_pq = dir.join("exports/manifestations.parquet");
        assert_eq!(export_works_parquet(&sqlite, &works_pq).unwrap(), 1);
        assert_eq!(
            export_manifestations_parquet(&sqlite, &manifs_pq).unwrap(),
            1
        );
        drop(sqlite);

        // 5. Manifest + Snapshot verification
        let mut files = BTreeMap::new();
        for rel in [
            "index.sqlite",
            "exports/works.parquet",
            "exports/manifestations.parquet",
            "exports/graph.nq.zst",
        ] {
            files.insert(rel.to_string(), sha256_file(&dir.join(rel)).unwrap());
        }
        let manifest = SnapshotManifest {
            snapshot_id: "test-snap-1".to_string(),
            built_at: Utc::now(),
            schema_version: SCHEMA_VERSION,
            sources: vec!["gutenberg".to_string()],
            work_count: 1,
            manifestation_count: 1,
            triple_count: exported_triples,
            blob_count: 3,
            files,
        };
        std::fs::write(
            dir.join("manifest.json"),
            serde_json::to_string_pretty(&manifest).unwrap(),
        )
        .unwrap();

        let verified = Snapshot::verify(dir).expect("snapshot verification should pass");
        assert_eq!(verified.work_count, 1);

        // 6. Read-only Snapshot queries & error handling
        let snap = Snapshot::open(dir).expect("open read-only snapshot");
        let detail = snap.sqlite.get_work("w:Q170583").unwrap();
        assert_eq!(detail.manifestations.len(), 1);
        assert_eq!(
            detail.to_jsonld("https://corpus-db.org")["name"],
            "Pride and Prejudice"
        );

        // Missing work -> clean NotFound
        assert!(matches!(
            snap.sqlite.get_work("w:does-not-exist"),
            Err(CoreError::NotFound(_))
        ));

        // Filtered query
        let page = snap
            .sqlite
            .list_works(&WorksFilter {
                lcc: Some("PR".to_string()),
                year_min: Some(1800),
                year_max: Some(1850),
                license: Some("permissive".to_string()),
                ..Default::default()
            })
            .unwrap();
        assert_eq!(page.items.len(), 1);

        // KWIC search + malformed FTS5 input resilience
        let hits = snap
            .sqlite
            .search_kwic("\"universally acknowledged\" fortune", Some("en"), 10, 0)
            .unwrap();
        assert_eq!(hits.len(), 1);
        assert!(hits[0].snippet.contains("<mark>"));

        assert!(matches!(
            snap.sqlite
                .search_kwic("   *** ::: () \"\"   ", None, 10, 0),
            Err(CoreError::InvalidQuery(_))
        ));

        // Malformed cursor -> clean InvalidQuery
        assert!(matches!(
            snap.sqlite.list_works(&WorksFilter {
                cursor: Some("not-valid-base64!!!".to_string()),
                ..Default::default()
            }),
            Err(CoreError::InvalidQuery(_))
        ));

        // Segments & plain text load
        assert_eq!(snap.load_segments("pg:1342").unwrap().len(), 1);
        assert!(
            snap.load_plain_text("pg:1342")
                .unwrap()
                .contains("universally acknowledged")
        );
    }

    #[test]
    fn pg_rights_strictly_filters_us_public_domain() {
        assert!(LicenseInfo::from_pg_rights("Public domain in the USA.").is_some());
        assert!(
            LicenseInfo::from_pg_rights(
                "Copyrighted. Read the copyright notice inside this book for details."
            )
            .is_none()
        );
        assert!(LicenseInfo::from_pg_rights("Not in the public domain in the USA.").is_none());
    }

    #[test]
    fn upsert_preserves_multi_book_authors_and_multi_manifestation_expressions() {
        let tmp = TempDir::new().expect("tempdir");
        let sqlite = SqliteIndex::create(&tmp.path().join("index.sqlite")).expect("create");
        let (work1, expr1, manif1, _) = sample_work_and_manifestation();

        // Second work by the SAME author (`pg:agent:68`)
        let mut work2 = work1.clone();
        work2.work_id = "w:pg:158".to_string();
        work2.title = "Emma".to_string();
        work2.sort_title = "emma".to_string();
        work2.wikidata_qid = None;

        // Second manifestation sharing the SAME expression (`e:Q170583:en`)
        let mut manif2 = manif1.clone();
        manif2.manifestation_id = "pg:42671".to_string();
        manif2.source_record_id = "42671".to_string();

        sqlite.insert_work(&work1).unwrap();
        sqlite.insert_expression(&expr1).unwrap();
        sqlite.insert_manifestation(&manif1).unwrap();

        sqlite.insert_work(&work2).unwrap();
        sqlite.insert_expression(&expr1).unwrap();
        sqlite.insert_manifestation(&manif2).unwrap();

        // Both works MUST still have Jane Austen attached (no ON DELETE CASCADE wipe!)
        let d1 = sqlite.get_work(&work1.work_id).unwrap();
        let d2 = sqlite.get_work(&work2.work_id).unwrap();
        assert_eq!(d1.work.agents.len(), 1);
        assert_eq!(d2.work.agents.len(), 1);
        // Both manifestations of work1 MUST still exist!
        assert_eq!(d1.manifestations.len(), 2);
    }
}
