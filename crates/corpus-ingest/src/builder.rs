use std::collections::{BTreeMap, HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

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
use regex::Regex;
use tracing::{info, warn};

use crate::adapter::{CorpusAdapter, ExtractedText, SourceMetadata};
use crate::enrich::{
    OpenLibraryEnricher, WikidataEnricher, is_distinctive_base_title, normalize_base_title_key,
    normalize_title_key,
};

/// Process books in bounded chunks so peak RAM stays flat (~1–2 GB) even at 78,000+ books.
const CHUNK_SIZE: usize = 250;

#[derive(Debug, Clone)]
pub struct BuildConfig {
    pub snapshot_id: String,
    pub output_dir: PathBuf,
    pub wikidata_path: Option<PathBuf>,
    pub openlibrary_path: Option<PathBuf>,
    pub max_records: Option<usize>,
    /// Skip full decompression check of every zstd blob during post-build verify
    /// (individual blobs are still SHA-256 verified on write and on read).
    pub fast_verify: bool,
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
            fast_verify: false,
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

/// Lightweight per-Work state tracked across chunks so multiple manifestations of the same
/// Work merge cleanly and select the highest-scoring canonical complete edition.
#[derive(Debug, Clone)]
struct CanonicalWorkTracker {
    best_manifestation_id: String,
    best_title: String,
    best_language: String,
    best_quality_rank: i32,
    best_score: (bool, bool, bool, i32, i64, i64),
    total_downloads: i64,
}

/// Detect single-volume or split-part titles (e.g. `Volume 1`, `Vol. II`, `Part 2`, `Tome 1`)
/// so complete editions always outrank partial volumes as a Work's canonical manifestation.
pub fn is_partial_volume_title(title: &str) -> bool {
    static PARTIAL_RE: OnceLock<Regex> = OnceLock::new();
    let re = PARTIAL_RE.get_or_init(|| {
        Regex::new(
            r"(?i)\b(vol(ume)?\.?\s*([ivxlcdm]+|\d+)|part\s+([ivxlcdm]+|\d+)|tome\s+([ivxlcdm]+|\d+)|band\s+\d+)\b",
        )
        .expect("valid partial volume regex")
    });
    let lower = title.to_ascii_lowercase();
    if lower.contains("complete")
        || lower.contains("all volumes")
        || lower.contains("in one volume")
    {
        return false;
    }
    re.is_match(title)
}

/// Build an immutable, self-contained Corpus-DB snapshot directory (`releases/<snapshot_id>/`)
/// using bounded chunked streaming so memory stays flat even across 75,000+ books.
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
    let mut source_records: Vec<(&dyn CorpusAdapter, Vec<crate::adapter::RawRecord>)> = Vec::new();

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
        source_records.push((adapter, discovered));
    }

    // Pass 1 (lightweight): if Open Library enrichment is enabled, scan ONLY RDF titles
    // (both exact and subtitle/volume-stripped base titles) to build `wanted_titles`.
    let openlibrary = match &cfg.openlibrary_path {
        Some(p) => {
            let mut wanted: HashSet<String> = HashSet::new();
            for (adapter, records) in &source_records {
                let pairs: Vec<(String, Option<String>)> = records
                    .par_iter()
                    .filter_map(|raw| {
                        let meta = adapter.parse_metadata(raw).ok()?;
                        meta.license.as_ref()?;
                        let norm = normalize_title_key(&meta.title);
                        let base = normalize_base_title_key(&meta.title);
                        let base_opt =
                            if !base.is_empty() && base != norm && is_distinctive_base_title(&base)
                            {
                                Some(base)
                            } else {
                                None
                            };
                        Some((norm, base_opt))
                    })
                    .collect();
                for (norm, base_opt) in pairs {
                    wanted.insert(norm);
                    if let Some(b) = base_opt {
                        wanted.insert(b);
                    }
                }
            }
            Some(OpenLibraryEnricher::from_works_dump(p, Some(&wanted))?)
        }
        None => None,
    };

    let blobs = BlobStore::with_level(cfg.output_dir.join("blobs"), 5);
    let sqlite_path = cfg.output_dir.join("index.sqlite");
    let sqlite = SqliteIndex::create(&sqlite_path)?;
    let built_at = Utc::now();
    sqlite.set_meta("snapshot_id", &cfg.snapshot_id)?;
    sqlite.set_meta("built_at", &built_at.to_rfc3339())?;
    sqlite.set_meta("schema_version", &SCHEMA_VERSION.to_string())?;

    let rdf_dir = cfg.output_dir.join("oxigraph");
    let rdf = RdfStore::open_read_write(&rdf_dir)?;

    let mut skipped_non_pd = 0u64;
    let mut skipped_no_content = 0u64;
    let mut skipped_errors = 0u64;
    let mut enriched_wikidata = 0u64;
    let mut enriched_openlibrary = 0u64;
    let mut manifestation_count = 0u64;
    let mut blob_shas: HashSet<String> = HashSet::new();
    let mut work_trackers: HashMap<String, CanonicalWorkTracker> = HashMap::new();
    // Secondary deduplication map: `(primary_author_surname, normalized_title_or_wd_label) -> work_id`
    // Merges duplicate editions (e.g. "Peter and Wendy" pg:26654 into wd:Q3435337 pg:16) even when
    // PG lacks a P2034/Wikipedia link on the secondary edition.
    let mut author_title_to_work: HashMap<(String, String), String> = HashMap::new();

    enum Outcome {
        Ready(Box<PreparedRecord>),
        NonPd,
        NoContent,
        Err(String),
    }

    // Pass 2: Stream in bounded chunks of `CHUNK_SIZE` books to keep peak RAM flat.
    for (adapter, records) in &source_records {
        let total = records.len();
        for (chunk_idx, chunk) in records.chunks(CHUNK_SIZE).enumerate() {
            let outcomes: Vec<Outcome> = chunk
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
                            return Outcome::Err(format!(
                                "{}: text extract error: {e}",
                                raw.record_id
                            ));
                        }
                    };
                    Outcome::Ready(Box::new(PreparedRecord { meta, extracted }))
                })
                .collect();

            let mut chunk_quads: Vec<Quad> = Vec::new();

            for outcome in outcomes {
                let rec = match outcome {
                    Outcome::Ready(r) => *r,
                    Outcome::NonPd => {
                        skipped_non_pd += 1;
                        continue;
                    }
                    Outcome::NoContent => {
                        skipped_no_content += 1;
                        continue;
                    }
                    Outcome::Err(msg) => {
                        warn!("{msg}");
                        skipped_errors += 1;
                        continue;
                    }
                };

                let Some(license) = rec.meta.license else {
                    continue;
                };

                // Write content-addressed zstd blobs immediately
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

                // Look up Open Library match first so Wikidata can also resolve via OL key (P648).
                let matched_ol_key = openlibrary
                    .as_ref()
                    .and_then(|ol| ol.lookup(&rec.meta.title))
                    .map(|w| w.key.as_str());

                let matched_wd = wikidata.as_ref().and_then(|wd| {
                    let pg_opt = if rec.meta.source_id == "gutenberg" {
                        Some(rec.meta.source_record_id.as_str())
                    } else {
                        None
                    };
                    wd.lookup_work(pg_opt, rec.meta.wikipedia_url.as_deref(), matched_ol_key)
                });

                let primary_author_surname = rec
                    .meta
                    .agents
                    .iter()
                    .find(|(_, role)| role == "creator")
                    .or_else(|| rec.meta.agents.first())
                    .map(|(a, _)| extract_author_surname(&a.name))
                    .filter(|s| s.len() >= 3);

                let norm_title = normalize_title_key(&rec.meta.title);
                let base_title = normalize_base_title_key(&rec.meta.title);

                let work_id = if let Some(wd_rec) = matched_wd
                    && !wd_rec.work_qid.is_empty()
                {
                    format!("wd:{}", wd_rec.work_qid)
                } else if let Some(ref surname) = primary_author_surname {
                    author_title_to_work
                        .get(&(surname.clone(), norm_title.clone()))
                        .or_else(|| {
                            if is_distinctive_base_title(&base_title) {
                                author_title_to_work.get(&(surname.clone(), base_title.clone()))
                            } else {
                                None
                            }
                        })
                        .cloned()
                        .unwrap_or_else(|| format!("w:{manifestation_id}"))
                } else {
                    format!("w:{manifestation_id}")
                };

                if let Some(ref surname) = primary_author_surname {
                    if !norm_title.is_empty() {
                        author_title_to_work
                            .entry((surname.clone(), norm_title))
                            .or_insert_with(|| work_id.clone());
                    }
                    if is_distinctive_base_title(&base_title) {
                        author_title_to_work
                            .entry((surname.clone(), base_title))
                            .or_insert_with(|| work_id.clone());
                    }
                    if let Some(wd_label) = matched_wd.and_then(|w| w.work_label_en.as_deref()) {
                        let norm_wd = normalize_title_key(wd_label);
                        if !norm_wd.is_empty() {
                            author_title_to_work
                                .entry((surname.clone(), norm_wd))
                                .or_insert_with(|| work_id.clone());
                        }
                    }
                }

                // Canonical edition score:
                // 1. Matches the Work's original language (Wikidata P407) so translations don't hijack Work titles
                // 2. Complete edition beats partial single-volume splits ("Volume 1 of 3")
                // 3. Substantial text (>= 500 words) beats tiny stubs
                // 4. Higher markup quality tier (DP HTML5 > Legacy HTML > Plain text)
                // 5. Higher downloads (canonical PG edition beats obscure duplicates)
                // 6. Higher word count as final tie-breaker
                let matches_orig_lang = matched_wd
                    .and_then(|w| w.original_language.as_deref())
                    .is_some_and(|orig| rec.meta.language.eq_ignore_ascii_case(orig));
                let is_complete = !is_partial_volume_title(&rec.meta.title);
                let has_substantial_text = rec.extracted.word_count >= 500;
                let quality_rank = rec.extracted.quality_tier.rank();
                let cand_score = (
                    matches_orig_lang,
                    is_complete,
                    has_substantial_text,
                    quality_rank,
                    rec.meta.downloads,
                    rec.extracted.word_count,
                );

                let tracker = work_trackers
                    .entry(work_id.clone())
                    .and_modify(|t| {
                        t.total_downloads += rec.meta.downloads;
                        if cand_score > t.best_score {
                            t.best_score = cand_score;
                            t.best_manifestation_id = manifestation_id.clone();
                            t.best_title = rec.meta.title.clone();
                            t.best_language = rec.meta.language.clone();
                            t.best_quality_rank = quality_rank;
                        }
                    })
                    .or_insert_with(|| CanonicalWorkTracker {
                        best_manifestation_id: manifestation_id.clone(),
                        best_title: rec.meta.title.clone(),
                        best_language: rec.meta.language.clone(),
                        best_quality_rank: quality_rank,
                        best_score: cand_score,
                        total_downloads: rec.meta.downloads,
                    });

                // Prefer Wikidata's clean English Work label (e.g. "Odyssey", "Peter and Wendy",
                // "The History of Tom Jones, a Foundling") for the canonical Work title so verbose
                // edition/translation subtitles stay on the individual Manifestations.
                let canonical_title = matched_wd
                    .and_then(|w| w.work_label_en.as_deref())
                    .map(str::trim)
                    .filter(|s| !s.is_empty())
                    .map(ToString::to_string)
                    .unwrap_or_else(|| tracker.best_title.clone());

                let mut work = Work {
                    work_id: work_id.clone(),
                    title: canonical_title.clone(),
                    sort_title: normalize_sort_title(&canonical_title),
                    original_pub_year: rec.meta.original_pub_year,
                    wikidata_qid: rec.meta.wikidata_qid.clone(),
                    openlibrary_key: rec.meta.openlibrary_key.clone(),
                    viaf_id: None,
                    primary_language: Some(tracker.best_language.clone()),
                    description: rec.meta.description.clone(),
                    best_manifestation_id: Some(tracker.best_manifestation_id.clone()),
                    best_quality_rank: tracker.best_quality_rank,
                    total_downloads: tracker.total_downloads,
                    agents: rec
                        .meta
                        .agents
                        .into_iter()
                        .map(|(agent, role)| WorkAgent { agent, role })
                        .collect(),
                    subjects: rec.meta.subjects,
                };

                // Apply offline enrichers (Wikidata work + Wikidata author Wikipedia URLs + Open Library)
                if let Some(ref wd) = wikidata {
                    if let Some(wd_rec) = matched_wd {
                        let wd_quads =
                            wd.enrich_work_record(wd_rec, &rec.meta.source_record_id, &mut work);
                        if !wd_quads.is_empty() {
                            enriched_wikidata += 1;
                            chunk_quads.extend(wd_quads);
                        }
                    }
                    let _ =
                        wd.enrich_agents_by_wikipedia(&rec.meta.agent_wikipedia_urls, &mut work);
                }
                if let Some(ref ol) = openlibrary {
                    let ol_quads = ol.enrich_work(&mut work);
                    if !ol_quads.is_empty() {
                        enriched_openlibrary += 1;
                        chunk_quads.extend(ol_quads);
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
                    quality_rank,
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

                chunk_quads.extend(rec.meta.raw_quads);
                let canonical = work_to_canonical_quads(
                    &work,
                    std::slice::from_ref(&expression),
                    std::slice::from_ref(&manifestation),
                )?;
                chunk_quads.extend(canonical);
            }

            // Flush chunk quads to Oxigraph and immediately free chunk memory
            if !chunk_quads.is_empty() {
                rdf.bulk_load_quads(chunk_quads)?;
            }

            let processed = ((chunk_idx + 1) * CHUNK_SIZE).min(total);
            if processed == total || processed % 1000 == 0 {
                info!(
                    source = adapter.source_id(),
                    processed,
                    total,
                    manifestations = manifestation_count,
                    works = work_trackers.len(),
                    "streaming build progress"
                );
            }
        }
    }

    // Finalize SQLite & export Parquet
    info!("finalizing SQLite FTS5 index and exporting Parquet snapshots...");
    sqlite.finalize()?;
    let exports_dir = cfg.output_dir.join("exports");
    fs::create_dir_all(&exports_dir)?;
    export_works_parquet(&sqlite, &exports_dir.join("works.parquet"))?;
    export_manifestations_parquet(&sqlite, &exports_dir.join("manifestations.parquet"))?;
    drop(sqlite);

    // Export N-Quads from Oxigraph
    info!("exporting Oxigraph RDF dataset to graph.nq.zst...");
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
        work_count: work_trackers.len() as u64,
        manifestation_count,
        triple_count,
        blob_count: blob_shas.len() as u64,
        files,
    };

    fs::write(
        cfg.output_dir.join("manifest.json"),
        serde_json::to_string_pretty(&manifest)?,
    )?;

    if !cfg.fast_verify {
        Snapshot::verify(&cfg.output_dir).context("post-build snapshot verification failed")?;
    } else {
        // Still verify read-only open of SQLite + Oxigraph + manifest files
        let _ = Snapshot::open(&cfg.output_dir)?;
    }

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

/// Extract normalized primary author surname (e.g. `"Barrie, J. M. (James Matthew)"` -> `"barrie"`).
fn extract_author_surname(name: &str) -> String {
    let head = name.split(',').next().unwrap_or(name).trim();
    let surname = if name.contains(',') {
        head
    } else {
        head.split_whitespace().last().unwrap_or(head)
    };
    surname
        .chars()
        .filter(|c| c.is_alphanumeric())
        .map(|c| c.to_ascii_lowercase())
        .collect()
}
