//! Incremental TEI P5 ingestion & WEMI Work alignment into an existing Corpus-DB snapshot.
//!
//! Reads a declarative JSON manifest (`corpora/tei-mirror/tei_manifest.json`) of mirrored TEI entries
//! (each pinned to an exact Git commit SHA or persistent URI), parses each TEI P5 edition
//! (including multi-file modular editions), enforces license exclusions, aligns aggressively to an
//! existing canonical `Work` (Tier 1 exact Wikidata QID -> Tier 2 normalized/fuzzy author+title ->
//! Tier 3 32-band MinHash LSH text-content match -> Tier 4 unique-title fallback) or creates a new
//! canonical `Work`, writes content-addressed zstd blobs, and atomically updates `meta.sqlite`,
//! `index.sqlite` (including `texts_fts`), `oxigraph/`, and `manifest.json`.

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use corpus_core::{
    BlobStore, Expression, Manifestation, ManifestationBlobs, RdfStore, Segment, SnapshotManifest,
    SqliteIndex, Work, WorkAgent, WorkAlignmentSeed, normalize_sort_title, work_to_canonical_quads,
};
use serde::{Deserialize, Serialize};
use tracing::{info, warn};
use unicode_normalization::UnicodeNormalization;

use crate::tei::{TeiProvenanceOverrides, assemble_modular_tei, parse_tei_p5};

/// Single TEI edition entry in a declarative TEI ingestion manifest.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TeiManifestEntry {
    pub source_id: String,
    pub source_record_id: String,
    /// Stable manifestation ID (e.g., `"oe:ulysses@9f3a2c1"`, `"dracor:shake:hamlet@4c81e0b"`).
    pub manifestation_id: String,
    #[serde(default)]
    pub source_url: Option<String>,
    #[serde(default)]
    pub issued_date: Option<String>,
    /// Single TEI XML file path (absolute or relative to manifest directory).
    #[serde(default)]
    pub tei_path: Option<PathBuf>,
    /// Optional header + ordered part XML paths for modular TEI editions (e.g., Ulysses/Dubliners/Middlemarch).
    #[serde(default)]
    pub header_path: Option<PathBuf>,
    #[serde(default)]
    pub part_paths: Vec<PathBuf>,
    /// Fallback SPDX license (used ONLY if TEI `<availability>` omits a license and is not prohibited).
    #[serde(default)]
    pub default_license_spdx: Option<String>,
    #[serde(default)]
    pub wikidata_qid_override: Option<String>,
    #[serde(default)]
    pub title_override: Option<String>,
    #[serde(default)]
    pub author_override: Option<String>,
    #[serde(default)]
    pub language_override: Option<String>,
    #[serde(default)]
    pub original_pub_year_override: Option<i32>,
}

/// Top-level JSON manifest consumed by `corpus-db ingest-tei`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TeiIngestManifest {
    pub entries: Vec<TeiManifestEntry>,
}

/// Summary report returned after incremental TEI ingestion.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct TeiIngestReport {
    pub total_entries: usize,
    pub ingested: usize,
    pub aligned_existing_work: usize,
    pub aligned_by_qid: usize,
    pub aligned_by_author_title: usize,
    pub aligned_by_minhash: usize,
    pub aligned_by_unique_title: usize,
    pub created_new_work: usize,
    pub skipped_license: usize,
    pub skipped_empty_or_error: usize,
    pub rdf_quads_added: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AlignTier {
    Qid,
    AuthorTitle,
    Minhash,
    UniqueTitle,
}

#[derive(Debug, Clone)]
struct WorkCandidate {
    work_id: String,
    norm_title: String,
    core_title: String,
    part_num: Option<u32>,
    is_wd: bool,
    best_quality_rank: i32,
    total_downloads: i64,
}

#[derive(Debug, Clone)]
struct MinhashEntry {
    work_id: String,
    language: String,
    word_count: i64,
    sig: [u32; 64],
}

/// Fast in-memory 4-tier WEMI Work aligner backed by QID, normalized/fuzzy author+title,
/// 32-band MinHash LSH content signatures, and unique-title fallback.
pub struct WorkAligner {
    qid_to_work: HashMap<String, String>,
    author_works: HashMap<String, Vec<WorkCandidate>>,
    title_to_works: HashMap<String, Vec<String>>,
    minhash_entries: Vec<MinhashEntry>,
    /// 32 LSH bands of 2 consecutive u32 hashes (`band_idx, h0, h1` -> indices into `minhash_entries`)
    lsh_bands: HashMap<(u8, u32, u32), Vec<usize>>,
    work_priority: HashMap<String, (bool, i32, i64)>,
}

impl WorkAligner {
    pub fn from_db(db: &SqliteIndex) -> Result<Self> {
        let seeds = db.load_work_alignment_seeds()?;
        let mh_seeds = db.load_minhash_seeds()?;
        info!(
            works = seeds.len(),
            minhashes = mh_seeds.len(),
            "loaded in-memory WEMI WorkAligner index"
        );
        let mut aligner = Self {
            qid_to_work: HashMap::with_capacity(seeds.len() / 4),
            author_works: HashMap::with_capacity(seeds.len() / 3),
            title_to_works: HashMap::with_capacity(seeds.len()),
            minhash_entries: Vec::with_capacity(mh_seeds.len()),
            lsh_bands: HashMap::with_capacity(mh_seeds.len() * 8),
            work_priority: HashMap::with_capacity(seeds.len()),
        };

        for seed in seeds {
            aligner.register_work_seed(&seed);
        }
        for mh in mh_seeds {
            if let Some(sig) = decode_minhash_hex(&mh.minhash_hex) {
                aligner.register_minhash(mh.work_id, mh.language, mh.word_count, sig);
            }
        }
        Ok(aligner)
    }

    fn register_work_seed(&mut self, seed: &WorkAlignmentSeed) {
        let is_wd = seed.work_id.starts_with("wd:") || seed.wikidata_qid.is_some();
        let prio = (is_wd, seed.best_quality_rank, seed.total_downloads);
        self.work_priority.insert(seed.work_id.clone(), prio);

        if let Some(ref q) = seed.wikidata_qid {
            self.qid_to_work
                .entry(q.clone())
                .or_insert_with(|| seed.work_id.clone());
        }

        let norm_title = norm_align_title(&seed.title);
        let core_title = core_align_title(&norm_title);
        let part_num = extract_part_number(&seed.title);

        if norm_title.len() >= 10 {
            let entry = self.title_to_works.entry(norm_title.clone()).or_default();
            if !entry.contains(&seed.work_id) {
                entry.push(seed.work_id.clone());
            }
        }

        let cand = WorkCandidate {
            work_id: seed.work_id.clone(),
            norm_title,
            core_title,
            part_num,
            is_wd,
            best_quality_rank: seed.best_quality_rank,
            total_downloads: seed.total_downloads,
        };

        let mut seen_surnames = HashSet::new();
        for name in &seed.creator_names {
            let surname = extract_surname(name);
            if surname.len() >= 2 && seen_surnames.insert(surname.clone()) {
                self.author_works
                    .entry(surname)
                    .or_default()
                    .push(cand.clone());
            }
        }
    }

    fn register_minhash(
        &mut self,
        work_id: String,
        language: String,
        word_count: i64,
        sig: [u32; 64],
    ) {
        if sig.iter().all(|&v| v == 0) {
            return;
        }
        let idx = self.minhash_entries.len();
        self.minhash_entries.push(MinhashEntry {
            work_id,
            language: language.to_ascii_lowercase(),
            word_count,
            sig,
        });
        // 32 bands × 2 consecutive u32 hashes -> ~99.99% recall at Jaccard >= 0.45
        for band in 0..32u8 {
            let b = (band as usize) * 2;
            let key = (band, sig[b], sig[b + 1]);
            self.lsh_bands.entry(key).or_default().push(idx);
        }
    }

    fn align(
        &self,
        wikidata_qid: Option<&str>,
        title: &str,
        agents: &[(corpus_core::Agent, String)],
        language: &str,
        word_count: i64,
        minhash_hex: &str,
    ) -> Option<(String, AlignTier)> {
        // Tier 1: Exact Wikidata QID alignment (100% deterministic)
        if let Some(q) = wikidata_qid
            && let Some(existing) = self.qid_to_work.get(q)
        {
            return Some((existing.clone(), AlignTier::Qid));
        }

        let norm_t = norm_align_title(title);
        let core_t = core_align_title(&norm_t);
        let part_num = extract_part_number(title);

        // Tier 2: Same-author normalized / core / prefix / Jaccard title match
        let creator_surnames: Vec<String> = agents
            .iter()
            .filter(|(_, role)| role == "creator")
            .map(|(a, _)| extract_surname(&a.name))
            .filter(|s| s.len() >= 2 && !is_anonymous_surname(s))
            .collect();

        if norm_t.len() >= 3 && !creator_surnames.is_empty() {
            let mut best: Option<(u8, bool, i32, i64, String)> = None;
            let q_tokens = significant_tokens(&core_t);

            for surname in &creator_surnames {
                let Some(cands) = self.author_works.get(surname) else {
                    continue;
                };
                for c in cands {
                    // Never merge distinct numbered volumes/parts (e.g. "Part 1" vs "Part 2")
                    if let (Some(a), Some(b)) = (part_num, c.part_num)
                        && a != b
                    {
                        continue;
                    }

                    let score_tier = if c.norm_title == norm_t {
                        Some(3u8)
                    } else if core_t.len() >= 4 && c.core_title == core_t {
                        Some(2u8)
                    } else if is_fuzzy_same_author_title(&core_t, &q_tokens, &c.core_title) {
                        Some(1u8)
                    } else {
                        None
                    };

                    if let Some(tier_score) = score_tier {
                        let key = (
                            tier_score,
                            c.is_wd,
                            c.best_quality_rank,
                            c.total_downloads,
                            c.work_id.clone(),
                        );
                        if best.as_ref().is_none_or(|b| key > *b) {
                            best = Some(key);
                        }
                    }
                }
            }

            if let Some((_, _, _, _, wid)) = best {
                return Some((wid, AlignTier::AuthorTitle));
            }
        }

        // Tier 3: MinHash LSH content-based deduplication (merges identical/near-identical texts
        // even across archaic 18th-century title pages or missing authors!)
        if word_count >= 300
            && let Some(sig) = decode_minhash_hex(minhash_hex)
            && !sig.iter().all(|&v| v == 0)
        {
            let lang_l = language.to_ascii_lowercase();
            let threshold = if word_count >= 1000 { 0.45 } else { 0.60 };
            let mut checked = HashSet::new();
            let mut best_mh: Option<(u32, bool, i32, i64, String)> = None;

            for band in 0..32u8 {
                let b = (band as usize) * 2;
                let key = (band, sig[b], sig[b + 1]);
                let Some(bucket) = self.lsh_bands.get(&key) else {
                    continue;
                };
                // Skip overly hot buckets (boilerplate/template collisions)
                if bucket.len() > 256 {
                    continue;
                }
                for &idx in bucket {
                    if !checked.insert(idx) {
                        continue;
                    }
                    let entry = &self.minhash_entries[idx];
                    if entry.language != lang_l {
                        continue;
                    }
                    // Guard against matching a tiny excerpt/extract to an omnibus anthology (>8x length diff)
                    let min_w = word_count.min(entry.word_count) as f64;
                    let max_w = word_count.max(entry.word_count) as f64;
                    if max_w > min_w * 8.0 {
                        continue;
                    }
                    let jacc = jaccard_u32(&sig, &entry.sig);
                    if jacc >= threshold {
                        let (is_wd, qrank, dl) = self
                            .work_priority
                            .get(&entry.work_id)
                            .copied()
                            .unwrap_or((false, 0, 0));
                        let score_key = (
                            (jacc * 10_000.0) as u32,
                            is_wd,
                            qrank,
                            dl,
                            entry.work_id.clone(),
                        );
                        if best_mh.as_ref().is_none_or(|cur| score_key > *cur) {
                            best_mh = Some(score_key);
                        }
                    }
                }
            }

            if let Some((_, _, _, _, wid)) = best_mh {
                return Some((wid, AlignTier::Minhash));
            }
        }

        // Tier 4: Unique-title fallback when author is absent or anonymous
        if creator_surnames.is_empty()
            && norm_t.len() >= 14
            && norm_t.split_whitespace().count() >= 2
            && let Some(wids) = self.title_to_works.get(&norm_t)
            && wids.len() == 1
        {
            return Some((wids[0].clone(), AlignTier::UniqueTitle));
        }

        None
    }
}

/// Options controlling incremental TEI ingestion.
#[derive(Debug, Clone, Default)]
pub struct TeiIngestOptions {
    pub skip_rdf: bool,
    /// Only update `meta.sqlite` (or `meta_db_override`) and `blobs/`, skipping `index.sqlite` FTS5 and Oxigraph.
    pub meta_only: bool,
    /// Optional custom path for the SQLite metadata database (e.g. a staging copy `meta.sqlite.stage`).
    pub meta_db_override: Option<PathBuf>,
}

/// Incrementally ingest all TEI P5 entries from `manifest_path` into an existing `snapshot_dir`.
pub fn ingest_tei_manifest(
    snapshot_dir: &Path,
    manifest_path: &Path,
    skip_rdf: bool,
) -> Result<TeiIngestReport> {
    ingest_tei_manifest_with_options(
        snapshot_dir,
        manifest_path,
        &TeiIngestOptions {
            skip_rdf,
            ..Default::default()
        },
    )
}

/// Incrementally ingest TEI P5 entries with full option control (`--meta-only`, staging DB path, etc.).
pub fn ingest_tei_manifest_with_options(
    snapshot_dir: &Path,
    manifest_path: &Path,
    opts: &TeiIngestOptions,
) -> Result<TeiIngestReport> {
    let raw_manifest = fs::read_to_string(manifest_path)
        .with_context(|| format!("failed to read TEI manifest {}", manifest_path.display()))?;
    let manifest: TeiIngestManifest = serde_json::from_str(&raw_manifest)
        .with_context(|| format!("invalid TEI manifest JSON in {}", manifest_path.display()))?;
    let base_dir = manifest_path.parent().unwrap_or_else(|| Path::new("."));

    let index_db_path = snapshot_dir.join("index.sqlite");
    let meta_db_path = opts
        .meta_db_override
        .clone()
        .unwrap_or_else(|| snapshot_dir.join("meta.sqlite"));
    let index_db = if opts.meta_only {
        None
    } else {
        Some(SqliteIndex::open_read_write(&index_db_path)?)
    };
    let meta_db = if meta_db_path.exists() {
        Some(SqliteIndex::open_read_write(&meta_db_path)?)
    } else {
        None
    };
    let lookup_db = meta_db
        .as_ref()
        .or(index_db.as_ref())
        .context("neither meta.sqlite nor index.sqlite exists in snapshot_dir")?;
    let mut aligner = WorkAligner::from_db(lookup_db)?;
    let blobs = BlobStore::new(snapshot_dir.join("blobs"));
    let rdf = if opts.skip_rdf || opts.meta_only {
        None
    } else {
        Some(RdfStore::open_read_write(&snapshot_dir.join("oxigraph"))?)
    };

    let mut report = TeiIngestReport {
        total_entries: manifest.entries.len(),
        ..Default::default()
    };
    let mut pending_quads = Vec::with_capacity(65_536);

    for entry in &manifest.entries {
        let resolve = |p: &Path| -> PathBuf {
            if p.is_absolute() {
                p.to_path_buf()
            } else {
                base_dir.join(p)
            }
        };

        let xml_res = if let Some(ref single) = entry.tei_path {
            fs::read_to_string(resolve(single))
                .with_context(|| format!("read {}", single.display()))
        } else if !entry.part_paths.is_empty() {
            let hp = entry.header_path.as_deref().map(resolve);
            let parts: Vec<PathBuf> = entry.part_paths.iter().map(|p| resolve(p)).collect();
            assemble_modular_tei(
                hp.as_deref(),
                &parts,
                entry
                    .title_override
                    .as_deref()
                    .unwrap_or(&entry.source_record_id),
            )
        } else {
            warn!(id = %entry.manifestation_id, "TEI entry has neither tei_path nor part_paths; skipping");
            report.skipped_empty_or_error += 1;
            continue;
        };

        let xml = match xml_res {
            Ok(x) => x,
            Err(e) => {
                warn!(id = %entry.manifestation_id, error = %e, "failed reading TEI XML");
                report.skipped_empty_or_error += 1;
                continue;
            }
        };

        let prov = TeiProvenanceOverrides {
            source_id: entry.source_id.clone(),
            source_record_id: entry.source_record_id.clone(),
            source_url: entry.source_url.clone(),
            issued_date: entry.issued_date.clone(),
            default_license_spdx: entry.default_license_spdx.clone(),
            wikidata_qid_override: entry.wikidata_qid_override.clone(),
            title_override: entry.title_override.clone(),
            author_override: entry.author_override.clone(),
            language_override: entry.language_override.clone(),
            original_pub_year_override: entry.original_pub_year_override,
        };

        let parsed = match parse_tei_p5(&xml, &prov) {
            Ok(p) => p,
            Err(e) => {
                warn!(id = %entry.manifestation_id, error = %e, "failed parsing TEI XML");
                report.skipped_empty_or_error += 1;
                continue;
            }
        };

        let Some(license) = parsed.metadata.license.clone() else {
            warn!(
                id = %entry.manifestation_id,
                title = %parsed.metadata.title,
                "skipping TEI record with explicit prohibiting license"
            );
            report.skipped_license += 1;
            continue;
        };

        if parsed.extracted.word_count < 30 {
            warn!(id = %entry.manifestation_id, words = parsed.extracted.word_count, "skipping empty TEI text");
            report.skipped_empty_or_error += 1;
            continue;
        }

        // 1. 4-Tier WEMI Work Alignment: QID -> Author+Title -> MinHash LSH -> Unique Title -> New Work
        let aligned = aligner.align(
            parsed.metadata.wikidata_qid.as_deref(),
            &parsed.metadata.title,
            &parsed.metadata.agents,
            &parsed.metadata.language,
            parsed.extracted.word_count,
            &parsed.extracted.minhash_hex,
        );

        let (work_id, is_new_work) = match aligned {
            Some((wid, tier)) => {
                report.aligned_existing_work += 1;
                match tier {
                    AlignTier::Qid => report.aligned_by_qid += 1,
                    AlignTier::AuthorTitle => report.aligned_by_author_title += 1,
                    AlignTier::Minhash => report.aligned_by_minhash += 1,
                    AlignTier::UniqueTitle => report.aligned_by_unique_title += 1,
                }
                (wid, false)
            }
            None => {
                report.created_new_work += 1;
                let new_wid = if let Some(ref q) = parsed.metadata.wikidata_qid {
                    format!("wd:{q}")
                } else {
                    format!(
                        "w:{}:{}",
                        entry.source_id,
                        sanitize_id(&entry.source_record_id)
                    )
                };
                (new_wid, true)
            }
        };

        // 2. Store content-addressed zstd blobs
        let raw_ref = blobs.put_bytes(&parsed.extracted.raw_bytes)?;
        let tei_ref = blobs.put_str(parsed.extracted.tei_xml.as_deref().unwrap_or(&xml))?;
        let html_ref = blobs.put_str(&parsed.extracted.clean_html)?;
        let text_ref = blobs.put_str(&parsed.extracted.plain_text)?;
        let segs_json = serde_json::to_string(&parsed.extracted.segments)?;
        let segs_ref = blobs.put_str(&segs_json)?;

        let expr = Expression {
            expression_id: format!("e:{}:{}", work_id, parsed.metadata.language),
            work_id: work_id.clone(),
            language: parsed.metadata.language.clone(),
            translator: None,
            spelling_variant: None,
        };

        let manif = Manifestation {
            manifestation_id: entry.manifestation_id.clone(),
            expression_id: expr.expression_id.clone(),
            work_id: work_id.clone(),
            source_id: parsed.metadata.source_id.clone(),
            source_record_id: parsed.metadata.source_record_id.clone(),
            source_url: parsed.metadata.source_url.clone(),
            title: parsed.metadata.title.clone(),
            language: parsed.metadata.language.clone(),
            license_spdx: license.spdx_id,
            license_category: license.category,
            us_public_domain: license.us_public_domain,
            rights_statement: license.rights_statement,
            markup_format: parsed.extracted.markup_format,
            quality_tier: parsed.extracted.quality_tier,
            quality_rank: parsed.extracted.quality_tier.rank(),
            word_count: parsed.extracted.word_count,
            char_count: parsed.extracted.char_count,
            chapter_count: parsed.extracted.chapter_count,
            has_verse: parsed.extracted.has_verse,
            has_drama: parsed.extracted.has_drama,
            has_paratext: parsed.extracted.has_paratext,
            minhash_hex: Some(parsed.extracted.minhash_hex.clone()),
            issued_date: parsed.metadata.issued_date.clone(),
            downloads: parsed.metadata.downloads,
            blobs: ManifestationBlobs {
                raw_sha256: Some(raw_ref.sha256),
                clean_html_sha256: Some(html_ref.sha256),
                plain_text_sha256: Some(text_ref.sha256),
                segments_sha256: Some(segs_ref.sha256),
                tei_sha256: Some(tei_ref.sha256),
            },
        };

        let toc: Vec<_> = parsed
            .extracted
            .segments
            .iter()
            .map(Segment::summary)
            .collect();

        // 3. Build Work record (if new) and write to both index.sqlite and meta.sqlite
        let work_for_rdf = if is_new_work {
            let work = Work {
                work_id: work_id.clone(),
                title: parsed.metadata.title.clone(),
                sort_title: normalize_sort_title(&parsed.metadata.title),
                original_pub_year: parsed.metadata.original_pub_year,
                wikidata_qid: parsed.metadata.wikidata_qid.clone(),
                openlibrary_key: None,
                viaf_id: None,
                primary_language: Some(parsed.metadata.language.clone()),
                description: parsed.metadata.description.clone(),
                best_manifestation_id: Some(manif.manifestation_id.clone()),
                best_quality_rank: manif.quality_rank,
                total_downloads: 0,
                agents: parsed
                    .metadata
                    .agents
                    .iter()
                    .map(|(a, role)| WorkAgent {
                        agent: a.clone(),
                        role: role.clone(),
                    })
                    .collect(),
                subjects: parsed.metadata.subjects.clone(),
            };
            if let Some(ref idb) = index_db {
                idb.insert_work(&work)?;
            }
            if let Some(ref mdb) = meta_db {
                mdb.insert_work(&work)?;
            }
            // Dynamically register the newly created work so subsequent editions in this batch merge under it
            aligner.register_work_seed(&WorkAlignmentSeed {
                work_id: work.work_id.clone(),
                title: work.title.clone(),
                wikidata_qid: work.wikidata_qid.clone(),
                primary_language: work.primary_language.clone(),
                creator_names: work
                    .agents
                    .iter()
                    .filter(|wa| wa.role == "creator")
                    .map(|wa| wa.agent.name.clone())
                    .collect(),
                best_quality_rank: work.best_quality_rank,
                total_downloads: 0,
            });
            work
        } else {
            lookup_db.get_work(&work_id)?.work
        };

        if let Some(sig) = decode_minhash_hex(&parsed.extracted.minhash_hex)
            && parsed.extracted.word_count >= 300
        {
            aligner.register_minhash(
                work_id.clone(),
                parsed.metadata.language.clone(),
                parsed.extracted.word_count,
                sig,
            );
        }

        if let Some(ref idb) = index_db {
            idb.insert_expression(&expr)?;
            idb.insert_manifestation(&manif)?;
            idb.insert_segments_toc(&manif.manifestation_id, &toc)?;
            idb.refresh_work_best_manifestation(&work_id)?;

            let authors_str = work_for_rdf
                .agents
                .iter()
                .map(|a| a.agent.name.as_str())
                .collect::<Vec<_>>()
                .join("; ");
            let subjects_str = work_for_rdf
                .subjects
                .iter()
                .map(|s| s.value.as_str())
                .collect::<Vec<_>>()
                .join(" ");
            idb.upsert_fts_document(
                &manif.manifestation_id,
                &work_id,
                &manif.title,
                &authors_str,
                &subjects_str,
                &parsed.extracted.plain_text,
            )?;
        }

        if let Some(ref mdb) = meta_db {
            mdb.insert_expression(&expr)?;
            mdb.insert_manifestation(&manif)?;
            mdb.insert_segments_toc(&manif.manifestation_id, &toc)?;
            mdb.refresh_work_best_manifestation(&work_id)?;
        }

        if rdf.is_some() {
            let quads = work_to_canonical_quads(&work_for_rdf, &[expr], &[manif])?;
            pending_quads.extend(quads);
            if pending_quads.len() >= 100_000
                && let Some(ref rdf_store) = rdf
            {
                let n = rdf_store.bulk_load_quads(std::mem::take(&mut pending_quads))?;
                report.rdf_quads_added += n;
            }
        }

        report.ingested += 1;
        if report.ingested.is_multiple_of(100) {
            info!(
                ingested = report.ingested,
                aligned = report.aligned_existing_work,
                by_qid = report.aligned_by_qid,
                by_title = report.aligned_by_author_title,
                by_minhash = report.aligned_by_minhash,
                new_works = report.created_new_work,
                "TEI ingestion progress"
            );
        }
    }

    if !pending_quads.is_empty()
        && let Some(ref rdf_store) = rdf
    {
        info!(
            quads = pending_quads.len(),
            "flushing TEI RDF quads to Oxigraph"
        );
        let n = rdf_store.bulk_load_quads(pending_quads)?;
        report.rdf_quads_added += n;
    }

    // 4. Refresh manifest.json counts cleanly (writes to manifest.json.stage if --meta-db override is set)
    let manifest_json_path = snapshot_dir.join("manifest.json");
    if manifest_json_path.exists() {
        let mut snap_manifest: SnapshotManifest =
            serde_json::from_str(&fs::read_to_string(&manifest_json_path)?)?;
        let stats = lookup_db.stats()?;
        snap_manifest.work_count = stats.work_count.max(0) as u64;
        snap_manifest.manifestation_count = stats.manifestation_count.max(0) as u64;
        snap_manifest.triple_count += report.rdf_quads_added as u64;
        for entry in &manifest.entries {
            if !snap_manifest.sources.contains(&entry.source_id) {
                snap_manifest.sources.push(entry.source_id.clone());
            }
        }
        let target_manifest = if opts.meta_db_override.is_some() {
            snapshot_dir.join("manifest.json.stage")
        } else {
            manifest_json_path
        };
        let tmp = snapshot_dir.join("manifest.json.tmp");
        fs::write(&tmp, serde_json::to_string_pretty(&snap_manifest)?)?;
        fs::rename(&tmp, &target_manifest)?;
    }

    Ok(report)
}

fn ascii_fold(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.nfkd() {
        match c {
            'æ' | 'Æ' => out.push_str("ae"),
            'œ' | 'Œ' => out.push_str("oe"),
            'ß' => out.push_str("ss"),
            'ø' | 'Ø' => out.push('o'),
            'ł' | 'Ł' => out.push('l'),
            'ð' | 'Ð' | 'þ' | 'Þ' => out.push('d'),
            c if c.is_ascii() => out.push(c.to_ascii_lowercase()),
            _ => {}
        }
    }
    out
}

pub(crate) fn norm_align_title(s: &str) -> String {
    let folded = ascii_fold(s);
    // Split on subtitle delimiters (colon, semicolon, em/en dash, parens/brackets, ", or ")
    let mut head = folded.as_str();
    for delim in [":", ";", " -- ", " - ", "(", "[", ", or ", " or, "] {
        if let Some(pos) = head.find(delim)
            && pos >= 3
        {
            head = &head[..pos];
        }
    }
    let cleaned: String = head
        .chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { ' ' })
        .collect();
    let mut collapsed = cleaned.split_whitespace().collect::<Vec<_>>().join(" ");
    for art in [
        "the ", "a ", "an ", "le ", "la ", "les ", "l ", "der ", "die ", "das ", "ein ", "eine ",
        "el ", "los ", "las ", "un ", "una ", "il ", "lo ", "gli ", "o ", "os ", "as ", "de ",
        "het ", "en ", "ett ",
    ] {
        if let Some(rest) = collapsed.strip_prefix(art)
            && rest.len() >= 3
        {
            collapsed = rest.to_string();
            break;
        }
    }
    collapsed
}

pub(crate) fn core_align_title(norm: &str) -> String {
    let mut cur = norm;
    for prefix in [
        "life and strange surprizing adventures of ",
        "life and strange surprising adventures of ",
        "life and adventures of ",
        "life and opinions of ",
        "history of the adventures of ",
        "history of ",
        "adventures of ",
        "tragedy of ",
        "comedy of ",
        "life of ",
        "tale of ",
        "story of ",
        "book of ",
        "novel of ",
    ] {
        if let Some(rest) = cur.strip_prefix(prefix)
            && rest.len() >= 4
        {
            cur = rest;
            break;
        }
    }
    cur.to_string()
}

fn significant_tokens(s: &str) -> Vec<&str> {
    s.split_whitespace()
        .filter(|w| {
            w.len() >= 3
                && !matches!(
                    *w,
                    "the"
                        | "and"
                        | "for"
                        | "with"
                        | "from"
                        | "that"
                        | "this"
                        | "into"
                        | "upon"
                        | "his"
                        | "her"
                        | "its"
                        | "des"
                        | "les"
                        | "une"
                        | "und"
                        | "der"
                        | "die"
                        | "das"
                        | "von"
                        | "del"
                        | "los"
                        | "las"
                        | "con"
                        | "por"
                        | "para"
                        | "della"
                        | "delle"
                        | "degli"
                        | "novel"
                        | "story"
                        | "tales"
                        | "poems"
                        | "volume"
                        | "vol"
                        | "part"
                        | "book"
                )
        })
        .collect()
}

fn is_fuzzy_same_author_title(q_core: &str, q_tokens: &[&str], cand_core: &str) -> bool {
    let shorter = q_core.len().min(cand_core.len());
    if shorter >= 10
        && q_core.split_whitespace().count() >= 2
        && cand_core.split_whitespace().count() >= 2
        && (q_core.starts_with(cand_core)
            || cand_core.starts_with(q_core)
            || q_core.contains(cand_core)
            || cand_core.contains(q_core))
    {
        return true;
    }
    let c_tokens = significant_tokens(cand_core);
    if q_tokens.len() < 2 || c_tokens.len() < 2 {
        return false;
    }
    let q_set: HashSet<&str> = q_tokens.iter().copied().collect();
    let c_set: HashSet<&str> = c_tokens.iter().copied().collect();
    let inter = q_set.intersection(&c_set).count();
    let union = q_set.union(&c_set).count();
    inter >= 2 && union > 0 && (inter as f64 / union as f64) >= 0.75
}

fn extract_part_number(title: &str) -> Option<u32> {
    let lower = title.to_ascii_lowercase();
    let tokens: Vec<&str> = lower
        .split(|c: char| !c.is_ascii_alphanumeric())
        .filter(|w| !w.is_empty())
        .collect();
    for pair in tokens.windows(2) {
        if matches!(pair[0], "vol" | "volume" | "part" | "pt" | "tome" | "book") {
            let n = match pair[1] {
                "1" | "i" | "one" | "first" => Some(1),
                "2" | "ii" | "two" | "second" => Some(2),
                "3" | "iii" | "three" | "third" => Some(3),
                "4" | "iv" | "four" | "fourth" => Some(4),
                "5" | "v" | "five" | "fifth" => Some(5),
                "6" | "vi" | "six" | "sixth" => Some(6),
                _ => pair[1].parse::<u32>().ok().filter(|&v| v > 0 && v < 100),
            };
            if n.is_some() {
                return n;
            }
        }
    }
    None
}

pub(crate) fn extract_surname(name: &str) -> String {
    // Strip parenthetical dates/notes first, e.g. "Austen, Jane (1775-1817)"
    let mut clean = String::with_capacity(name.len());
    let mut depth = 0usize;
    for c in name.chars() {
        match c {
            '(' | '[' => depth += 1,
            ')' | ']' => depth = depth.saturating_sub(1),
            _ if depth == 0 => clean.push(c),
            _ => {}
        }
    }
    let folded = ascii_fold(&clean);
    let trimmed = folded.trim();

    let raw = if let Some((before, after)) = trimmed.split_once(',') {
        let before = before.trim();
        let after = after.trim();
        // If `after` starts with digits (e.g., "Charles Dickens, 1812-1870" or "William Shakespeare, 1564-1616"),
        // then `before` is in "First Last" order, NOT "Last, First"!
        let after_is_date_or_title = after.chars().next().is_some_and(|c| c.is_ascii_digit())
            || after.starts_with("fl.")
            || after.starts_with("ca.")
            || after.starts_with("b.")
            || after.starts_with("d.")
            || after.starts_with("sir")
            || after.starts_with("baron")
            || after.starts_with("earl");
        if after_is_date_or_title {
            last_name_token(before)
        } else {
            // "Last, First" — strip leading honorifics if any, keep last word of `before` (handles "de Balzac" -> "balzac")
            last_name_token(before)
        }
    } else {
        last_name_token(trimmed)
    };

    raw.chars()
        .filter(|c| c.is_ascii_alphabetic() || *c == '-')
        .collect()
}

fn last_name_token(s: &str) -> &str {
    let words: Vec<&str> = s
        .split(|c: char| !c.is_ascii_alphabetic() && c != '-')
        .filter(|w| {
            !w.is_empty()
                && !matches!(
                    *w,
                    "jr" | "sr"
                        | "ii"
                        | "iii"
                        | "esq"
                        | "md"
                        | "phd"
                        | "sir"
                        | "mrs"
                        | "mr"
                        | "dr"
                        | "rev"
                        | "prof"
                        | "baron"
                        | "lord"
                        | "lady"
                        | "saint"
                        | "st"
                )
        })
        .collect();
    words.last().copied().unwrap_or("")
}

fn is_anonymous_surname(s: &str) -> bool {
    matches!(
        s,
        "anonymous" | "anon" | "unknown" | "various" | "author" | "editor" | "none"
    )
}

fn decode_minhash_hex(hex_str: &str) -> Option<[u32; 64]> {
    let bytes = hex::decode(hex_str).ok()?;
    if bytes.len() != 256 {
        return None;
    }
    let mut sig = [0u32; 64];
    let (chunks, _) = bytes.as_chunks::<4>();
    for (slot, &chunk) in sig.iter_mut().zip(chunks) {
        *slot = u32::from_be_bytes(chunk);
    }
    Some(sig)
}

fn jaccard_u32(a: &[u32; 64], b: &[u32; 64]) -> f64 {
    let matches = a.iter().zip(b.iter()).filter(|(x, y)| x == y).count();
    matches as f64 / 64.0
}

fn sanitize_id(raw: &str) -> String {
    raw.chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || matches!(c, '-' | '_' | '.' | '@' | ':') {
                c
            } else {
                '_'
            }
        })
        .collect()
}

#[derive(Debug, Default, Serialize)]
pub struct ResegmentReport {
    pub scanned: usize,
    pub updated: usize,
    pub unchanged: usize,
    pub missing_tei_blob: usize,
    pub errors: usize,
}

/// Re-run `parse_tei_p5` over stored `tei_blob_sha256` blobs matching `source_prefix` (e.g. `"dracor-"`),
/// writing only changed segment/HTML blobs into `out_blob_dir` and updating `meta_db`.
pub fn resegment_tei_manifestations(
    meta_db: &Path,
    read_blob_dir: &Path,
    out_blob_dir: &Path,
    source_prefix: &str,
) -> Result<ResegmentReport> {
    let read_blobs = BlobStore::new(read_blob_dir);
    let write_blobs = BlobStore::new(out_blob_dir);
    let mut conn = rusqlite::Connection::open(meta_db)
        .with_context(|| format!("open SQLite metadata DB {}", meta_db.display()))?;

    struct ResegRow {
        mid: String,
        source_id: String,
        source_record_id: String,
        tei_sha_opt: Option<String>,
        old_seg_sha_opt: Option<String>,
    }

    let like_pat = format!("{source_prefix}%");
    let rows: Vec<ResegRow> = {
        let mut stmt = conn.prepare(
            "SELECT manifestation_id, source_id, source_record_id, tei_blob_sha256, segments_blob_sha256 \
             FROM manifestations WHERE source_id LIKE ?1 AND tei_blob_sha256 IS NOT NULL",
        )?;
        stmt.query_map([like_pat], |r| {
            Ok(ResegRow {
                mid: r.get::<_, String>(0)?,
                source_id: r.get::<_, String>(1)?,
                source_record_id: r.get::<_, String>(2)?,
                tei_sha_opt: r.get::<_, Option<String>>(3)?,
                old_seg_sha_opt: r.get::<_, Option<String>>(4)?,
            })
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?
    };

    let mut report = ResegmentReport::default();
    let mut updates: Vec<(String, String, i64, String)> = Vec::new();

    for ResegRow {
        mid,
        source_id,
        source_record_id,
        tei_sha_opt,
        old_seg_sha_opt,
    } in rows
    {
        report.scanned += 1;
        let Some(tei_sha) = tei_sha_opt else {
            report.missing_tei_blob += 1;
            continue;
        };
        let xml = match read_blobs.get_string(&tei_sha) {
            Ok(s) => s,
            Err(_) => {
                report.missing_tei_blob += 1;
                continue;
            }
        };
        let prov = TeiProvenanceOverrides {
            source_id,
            source_record_id,
            default_license_spdx: Some("CC0-1.0".to_string()),
            ..Default::default()
        };
        let parsed = match parse_tei_p5(&xml, &prov) {
            Ok(p) => p,
            Err(e) => {
                warn!(manifestation_id = %mid, error = %e, "failed to re-parse TEI");
                report.errors += 1;
                continue;
            }
        };
        let segs_json = serde_json::to_string(&parsed.extracted.segments)?;
        let segs_ref = write_blobs.put_str(&segs_json)?;
        if old_seg_sha_opt.as_deref() == Some(segs_ref.sha256.as_str()) {
            report.unchanged += 1;
            continue;
        }
        let html_ref = write_blobs.put_str(&parsed.extracted.clean_html)?;
        updates.push((
            segs_ref.sha256,
            html_ref.sha256,
            parsed.extracted.chapter_count,
            mid,
        ));
        report.updated += 1;
    }

    if !updates.is_empty() {
        let tx = conn.transaction()?;
        {
            let mut stmt = tx.prepare(
                "UPDATE manifestations \
                 SET segments_blob_sha256 = ?1, clean_html_blob_sha256 = ?2, chapter_count = ?3 \
                 WHERE manifestation_id = ?4",
            )?;
            for (seg_sha, html_sha, ch_cnt, mid) in &updates {
                stmt.execute(rusqlite::params![seg_sha, html_sha, ch_cnt, mid])?;
            }
        }
        tx.commit()?;
    }

    Ok(report)
}
