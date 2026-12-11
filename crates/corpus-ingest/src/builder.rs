use std::collections::{BTreeMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use chrono::Utc;
use corpus_core::{
    BlobStore, Expression, Manifestation, ManifestationBlobs, RdfStore, SCHEMA_VERSION, Segment,
    SegmentSummary, Snapshot, SnapshotManifest, SqliteIndex, Work, WorkAgent,
    export_manifestations_parquet, export_works_parquet, normalize_sort_title, sha256_file,
    work_to_canonical_quads,
};
use oxrdf::Quad;
use rayon::prelude::*;
use tracing::{info, warn};

use crate::adapter::{CorpusAdapter, ExtractedText, SourceMetadata};
use crate::enrich::{OpenLibraryEnricher, WikidataEnricher, normalize_title_key};

#[derive(Debug, Clone)]
pub struct BuildConfig {
    pub snapshot_id: String,
    pub output_dir: PathBuf,
    pub wikidata_path: Option<PathBuf>,
    pub openlibrary_path: Option<PathBuf>,
    pub max_records: Option<usize>,
}

impl BuildConfig {
    pub fn new(output_dir: impl Into<PathBuf>) -> Self {
        let ts = Utc::now().format("%Y-%m-%dT%H%M%SZ").to_string();
        Self {
            snapshot_id: ts,
            output_dir: output_dir.into(),
            wikidata_path: None,
            openlibrary_path: None,
            max_records: None,
        }
    }
}

#[derive(Debug, Clone)]
pub struct BuildReport {
    pub manifest: SnapshotManifest,
    pub skipped_non_pd: u64,
    pub skipped_no_content: u64,
    pub skipped_errors: u64,
    pub enriched_wikidata: u64,
    pub enriched_openlibrary: u64,
}

struct PreparedRecord {
    meta: SourceMetadata,
    extracted: ExtractedText,
}

/// Build an immutable, self-contained Corpus-DB snapshot directory (`releases/<snapshot_id>/`)
/// from one or more `(CorpusAdapter, source_dir)` pairs, optionally enriched with Wikidata & Open Library.
pub fn build_snapshot(
    sources: &[(&dyn CorpusAdapter, &Path)],
    cfg: &BuildConfig,
) -> Result<BuildReport> {
    fs::create_dir_all(&cfg.output_dir).with_context(|| {
        format!(
            "failed to create snapshot output directory {}",
            cfg.output_dir.display()
        )
    })?;

    let wikidata = match &cfg.wikidata_path {
        Some(p) => Some(WikidataEnricher::from_ndjson(p)?),
        None => None,
    };

    let mut source_names: Vec<String> = Vec::new();
    let mut skipped_non_pd = 0u64;
    let mut skipped_no_content = 0u64;
    let mut skipped_errors = 0u64;

    let mut prepared: Vec<PreparedRecord> = Vec::new();

    for &(adapter, source_dir) in sources {
        source_names.push(adapter.source_id().to_string());
        let mut discovered = adapter.discover(source_dir)?;
        if let Some(max) = cfg.max_records {
            discovered.truncate(max);
        }
        info!(
            source = adapter.source_id(),
            count = discovered.len(),
            "discovered raw records"
        );

        // Parallel metadata parsing + HTML5/text segmentation via rayon
        enum Outcome {
            Ready(Box<PreparedRecord>),
            NonPd,
            NoContent,
            Err(String),
        }

        let outcomes: Vec<Outcome> = discovered
            .par_iter()
            .map(|raw| {
                let meta = match adapter.parse_metadata(raw) {
                    Ok(m) => m,
                    Err(e) => {
                        return Outcome::Err(format!("{}: metadata error: {e}", raw.record_id));
                    }
                };
                if meta.license.is_none() {
                    return Outcome::NonPd;
                }
                if raw.content_path.is_none() {
                    return Outcome::NoContent;
                }
                let extracted = match adapter.extract_representations(raw) {
                    Ok(ex) => ex,
                    Err(e) => {
                        return Outcome::Err(format!("{}: text extract error: {e}", raw.record_id));
                    }
                };
                Outcome::Ready(Box::new(PreparedRecord { meta, extracted }))
            })
            .collect();

        for o in outcomes {
            match o {
                Outcome::Ready(rec) => prepared.push(*rec),
                Outcome::NonPd => skipped_non_pd += 1,
                Outcome::NoContent => skipped_no_content += 1,
                Outcome::Err(msg) => {
                    warn!("{msg}");
                    skipped_errors += 1;
                }
            }
        }
    }

    // Stream Open Library dump filtered strictly to titles present in our prepared works!
    let openlibrary = match &cfg.openlibrary_path {
        Some(p) => {
            let wanted: HashSet<String> = prepared
                .iter()
                .map(|r| normalize_title_key(&r.meta.title))
                .collect();
            Some(OpenLibraryEnricher::from_works_dump(p, Some(&wanted))?)
        }
        None => None,
    };

    let blobs = BlobStore::new(cfg.output_dir.join("blobs"));
    let sqlite_path = cfg.output_dir.join("index.sqlite");
    let sqlite = SqliteIndex::create(&sqlite_path)?;
    let built_at = Utc::now();
    sqlite.set_meta("snapshot_id", &cfg.snapshot_id)?;
    sqlite.set_meta("built_at", &built_at.to_rfc3339())?;
    sqlite.set_meta("schema_version", &SCHEMA_VERSION.to_string())?;

    let mut all_quads: Vec<Quad> = Vec::new();
    let mut blob_shas: HashSet<String> = HashSet::new();
    let mut work_ids: HashSet<String> = HashSet::new();
    let mut manifestation_count = 0u64;
    let mut enriched_wikidata = 0u64;
    let mut enriched_openlibrary = 0u64;

    for rec in prepared {
        let Some(license) = rec.meta.license else {
            continue;
        };

        // Store content-addressed zstd blobs
        let raw_ref = blobs.put_bytes(&rec.extracted.raw_bytes)?;
        let clean_html_ref = blobs.put_str(&rec.extracted.clean_html)?;
        let plain_text_ref = blobs.put_str(&rec.extracted.plain_text)?;
        let segs_json = serde_json::to_string(&rec.extracted.segments)?;
        let segs_ref = blobs.put_str(&segs_json)?;
        let tei_sha = match &rec.extracted.tei_xml {
            Some(tei) => {
                let r = blobs.put_str(tei)?;
                blob_shas.insert(r.sha256.clone());
                Some(r.sha256)
            }
            None => None,
        };

        blob_shas.insert(raw_ref.sha256.clone());
        blob_shas.insert(clean_html_ref.sha256.clone());
        blob_shas.insert(plain_text_ref.sha256.clone());
        blob_shas.insert(segs_ref.sha256.clone());

        let manifestation_id = format!(
            "{}:{}",
            short_source_prefix(&rec.meta.source_id),
            rec.meta.source_record_id
        );

        let initial_work_id = if let Some(ref wd) = wikidata {
            if let Some(wd_rec) = wd.lookup_pg(&rec.meta.source_record_id) {
                format!("wd:{}", wd_rec.work_qid)
            } else {
                format!("w:{manifestation_id}")
            }
        } else {
            format!("w:{manifestation_id}")
        };

        let mut work = Work {
            work_id: initial_work_id.clone(),
            title: rec.meta.title.clone(),
            sort_title: normalize_sort_title(&rec.meta.title),
            original_pub_year: rec.meta.original_pub_year,
            wikidata_qid: rec.meta.wikidata_qid.clone(),
            openlibrary_key: rec.meta.openlibrary_key.clone(),
            viaf_id: None,
            primary_language: Some(rec.meta.language.clone()),
            description: rec.meta.description.clone(),
            best_manifestation_id: Some(manifestation_id.clone()),
            best_quality_rank: rec.extracted.quality_tier.rank(),
            total_downloads: rec.meta.downloads,
            agents: rec
                .meta
                .agents
                .into_iter()
                .map(|(agent, role)| WorkAgent { agent, role })
                .collect(),
            subjects: rec.meta.subjects,
        };

        // Apply offline enrichers
        if let Some(ref wd) = wikidata
            && rec.meta.source_id == "gutenberg"
        {
            let wd_quads = wd.enrich_work(&rec.meta.source_record_id, &mut work);
            if !wd_quads.is_empty() {
                enriched_wikidata += 1;
                all_quads.extend(wd_quads);
            }
        }
        if let Some(ref ol) = openlibrary {
            let ol_quads = ol.enrich_work(&mut work);
            if !ol_quads.is_empty() {
                enriched_openlibrary += 1;
                all_quads.extend(ol_quads);
            }
        }

        let expression_id = format!("e:{}:{}", work.work_id, rec.meta.language);
        let expression = Expression {
            expression_id: expression_id.clone(),
            work_id: work.work_id.clone(),
            language: rec.meta.language.clone(),
            translator: None,
            spelling_variant: None,
        };

        let manifestation = Manifestation {
            manifestation_id: manifestation_id.clone(),
            expression_id,
            work_id: work.work_id.clone(),
            source_id: rec.meta.source_id,
            source_record_id: rec.meta.source_record_id,
            source_url: rec.meta.source_url,
            title: rec.meta.title,
            language: rec.meta.language,
            license_spdx: license.spdx_id,
            license_category: license.category,
            us_public_domain: license.us_public_domain,
            rights_statement: license.rights_statement,
            markup_format: rec.extracted.markup_format,
            quality_tier: rec.extracted.quality_tier,
            quality_rank: rec.extracted.quality_tier.rank(),
            word_count: rec.extracted.word_count,
            char_count: rec.extracted.char_count,
            chapter_count: rec.extracted.chapter_count,
            has_verse: rec.extracted.has_verse,
            has_drama: rec.extracted.has_drama,
            has_paratext: rec.extracted.has_paratext,
            minhash_hex: Some(rec.extracted.minhash_hex),
            issued_date: rec.meta.issued_date,
            downloads: rec.meta.downloads,
            blobs: ManifestationBlobs {
                raw_sha256: Some(raw_ref.sha256),
                clean_html_sha256: Some(clean_html_ref.sha256),
                plain_text_sha256: Some(plain_text_ref.sha256),
                segments_sha256: Some(segs_ref.sha256),
                tei_sha256: tei_sha,
            },
        };

        // Persist to SQLite
        work_ids.insert(work.work_id.clone());
        manifestation_count += 1;

        sqlite.insert_work(&work)?;
        sqlite.insert_expression(&expression)?;
        sqlite.insert_manifestation(&manifestation)?;

        let toc: Vec<SegmentSummary> = rec
            .extracted
            .segments
            .iter()
            .map(Segment::summary)
            .collect();
        sqlite.insert_segments_toc(&manifestation.manifestation_id, &toc)?;

        let authors_str = work
            .agents
            .iter()
            .map(|a| a.agent.name.as_str())
            .collect::<Vec<_>>()
            .join("; ");
        let subjects_str = work
            .subjects
            .iter()
            .map(|s| s.value.as_str())
            .collect::<Vec<_>>()
            .join(" ");
        sqlite.insert_fts_document(
            &manifestation.manifestation_id,
            &work.work_id,
            &work.title,
            &authors_str,
            &subjects_str,
            &rec.extracted.plain_text,
        )?;

        // Collect source RDF quads + canonical WEMI quads
        all_quads.extend(rec.meta.raw_quads);
        let canonical = work_to_canonical_quads(
            &work,
            std::slice::from_ref(&expression),
            std::slice::from_ref(&manifestation),
        )?;
        all_quads.extend(canonical);
    }

    // Finalize SQLite & export Parquet
    sqlite.finalize()?;
    let exports_dir = cfg.output_dir.join("exports");
    fs::create_dir_all(&exports_dir)?;
    export_works_parquet(&sqlite, &exports_dir.join("works.parquet"))?;
    export_manifestations_parquet(&sqlite, &exports_dir.join("manifestations.parquet"))?;
    drop(sqlite);

    // Bulk-load Oxigraph RocksDB store & export N-Quads
    let rdf_dir = cfg.output_dir.join("oxigraph");
    let rdf = RdfStore::open_read_write(&rdf_dir)?;
    rdf.bulk_load_quads(all_quads)?;
    let triple_count = rdf.export_nquads_zst(&exports_dir.join("graph.nq.zst"))?;
    drop(rdf);

    // Compute file checksums & write manifest.json
    let mut files = BTreeMap::new();
    for rel in [
        "index.sqlite",
        "exports/works.parquet",
        "exports/manifestations.parquet",
        "exports/graph.nq.zst",
    ] {
        files.insert(rel.to_string(), sha256_file(&cfg.output_dir.join(rel))?);
    }

    let manifest = SnapshotManifest {
        snapshot_id: cfg.snapshot_id.clone(),
        built_at,
        schema_version: SCHEMA_VERSION,
        sources: source_names,
        work_count: work_ids.len() as u64,
        manifestation_count,
        triple_count,
        blob_count: blob_shas.len() as u64,
        files,
    };

    fs::write(
        cfg.output_dir.join("manifest.json"),
        serde_json::to_string_pretty(&manifest)?,
    )?;

    // Self-verify the finished snapshot before declaring success!
    Snapshot::verify(&cfg.output_dir).context("post-build snapshot verification failed")?;

    info!(
        snapshot_id = %manifest.snapshot_id,
        works = manifest.work_count,
        manifestations = manifest.manifestation_count,
        triples = manifest.triple_count,
        blobs = manifest.blob_count,
        skipped_non_pd,
        "snapshot built and verified"
    );

    Ok(BuildReport {
        manifest,
        skipped_non_pd,
        skipped_no_content,
        skipped_errors,
        enriched_wikidata,
        enriched_openlibrary,
    })
}

fn short_source_prefix(source_id: &str) -> &str {
    match source_id {
        "gutenberg" => "pg",
        "standardebooks" => "se",
        other => other,
    }
}
