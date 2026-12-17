//! Incremental TEI P5 ingestion & WEMI Work alignment into an existing Corpus-DB snapshot.
//!
//! Reads a declarative JSON manifest (`corpora/tei_sources.json`) of mirrored TEI entries
//! (each pinned to an exact Git commit SHA or persistent URI), parses each TEI P5 edition
//! (including multi-file modular editions), enforces strict SPDX licensing, aligns to an
//! existing canonical `Work` (by Wikidata QID or `(author_surname, normalized_title)`) or
//! creates a new canonical `Work`, writes content-addressed zstd blobs, and atomically updates
//! `meta.sqlite`, `index.sqlite` (including `texts_fts`), `oxigraph/`, and `manifest.json`.

use std::fs;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use corpus_core::{
    BlobStore, Expression, Manifestation, ManifestationBlobs, RdfStore, Segment, SnapshotManifest,
    SqliteIndex, Work, WorkAgent, normalize_sort_title, work_to_canonical_quads,
};
use serde::{Deserialize, Serialize};
use tracing::{info, warn};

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
    /// Audited fallback SPDX license (used ONLY if TEI `<availability>` omits a license and is not restricted).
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
    pub created_new_work: usize,
    pub skipped_license: usize,
    pub skipped_empty_or_error: usize,
    pub rdf_quads_added: usize,
}

/// Incrementally ingest all TEI P5 entries from `manifest_path` into an existing `snapshot_dir`.
pub fn ingest_tei_manifest(
    snapshot_dir: &Path,
    manifest_path: &Path,
    skip_rdf: bool,
) -> Result<TeiIngestReport> {
    let raw_manifest = fs::read_to_string(manifest_path)
        .with_context(|| format!("failed to read TEI manifest {}", manifest_path.display()))?;
    let manifest: TeiIngestManifest = serde_json::from_str(&raw_manifest)
        .with_context(|| format!("invalid TEI manifest JSON in {}", manifest_path.display()))?;
    let base_dir = manifest_path.parent().unwrap_or_else(|| Path::new("."));

    let index_db_path = snapshot_dir.join("index.sqlite");
    let meta_db_path = snapshot_dir.join("meta.sqlite");
    let index_db = SqliteIndex::open_read_write(&index_db_path)?;
    let meta_db = if meta_db_path.exists() {
        Some(SqliteIndex::open_read_write(&meta_db_path)?)
    } else {
        None
    };
    let lookup_db = meta_db.as_ref().unwrap_or(&index_db);
    let blobs = BlobStore::new(snapshot_dir.join("blobs"));
    let rdf = if skip_rdf {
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
                "skipping TEI record without verified open license (default-deny)"
            );
            report.skipped_license += 1;
            continue;
        };

        if parsed.extracted.word_count < 30 {
            warn!(id = %entry.manifestation_id, words = parsed.extracted.word_count, "skipping empty TEI text");
            report.skipped_empty_or_error += 1;
            continue;
        }

        // 1. WEMI Work Alignment: Tier 1 (exact Wikidata QID) -> Tier 2 (author surname + normalized title) -> New Work
        let aligned_work_id = align_to_existing_work(
            lookup_db,
            parsed.metadata.wikidata_qid.as_deref(),
            &parsed.metadata.title,
            &parsed.metadata.agents,
        )?;

        let (work_id, is_new_work) = match aligned_work_id {
            Some(wid) => {
                report.aligned_existing_work += 1;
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
            index_db.insert_work(&work)?;
            if let Some(ref mdb) = meta_db {
                mdb.insert_work(&work)?;
            }
            work
        } else {
            lookup_db.get_work(&work_id)?.work
        };

        index_db.insert_expression(&expr)?;
        index_db.insert_manifestation(&manif)?;
        index_db.insert_segments_toc(&manif.manifestation_id, &toc)?;
        index_db.refresh_work_best_manifestation(&work_id)?;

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
        index_db.upsert_fts_document(
            &manif.manifestation_id,
            &work_id,
            &manif.title,
            &authors_str,
            &subjects_str,
            &parsed.extracted.plain_text,
        )?;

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

    // 4. Refresh manifest.json counts cleanly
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
        let tmp = snapshot_dir.join("manifest.json.tmp");
        fs::write(&tmp, serde_json::to_string_pretty(&snap_manifest)?)?;
        fs::rename(&tmp, &manifest_json_path)?;
    }

    Ok(report)
}

fn align_to_existing_work(
    db: &SqliteIndex,
    wikidata_qid: Option<&str>,
    title: &str,
    agents: &[(corpus_core::Agent, String)],
) -> Result<Option<String>> {
    // Tier 1: Exact Wikidata QID alignment (100% deterministic!)
    if let Some(q) = wikidata_qid
        && let Some(existing) = db.find_work_id_by_qid(q)?
    {
        return Ok(Some(existing));
    }

    // Tier 2: Strict (author surname, normalized title) match
    let norm_t = norm_align_title(title);
    if norm_t.len() < 3 {
        return Ok(None);
    }
    let creator_surname = agents
        .iter()
        .find(|(_, role)| role == "creator")
        .map(|(a, _)| extract_surname(&a.name))
        .unwrap_or_default();
    if creator_surname.len() < 3 {
        return Ok(None);
    }

    let candidates = db.find_works_by_author_surname(&creator_surname)?;
    for (wid, cand_title) in candidates {
        if norm_align_title(&cand_title) == norm_t {
            return Ok(Some(wid));
        }
    }
    Ok(None)
}

fn norm_align_title(s: &str) -> String {
    let head = s.split([':', ';']).next().unwrap_or(s);
    let cleaned: String = head
        .to_ascii_lowercase()
        .chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { ' ' })
        .collect();
    let collapsed = cleaned.split_whitespace().collect::<Vec<_>>().join(" ");
    for art in [
        "the ", "a ", "an ", "le ", "la ", "les ", "der ", "die ", "das ",
    ] {
        if let Some(rest) = collapsed.strip_prefix(art) {
            return rest.to_string();
        }
    }
    collapsed
}

fn extract_surname(name: &str) -> String {
    let raw = if let Some((last, _)) = name.split_once(',') {
        last.trim()
    } else {
        name.split_whitespace().last().unwrap_or("")
    };
    raw.chars()
        .filter(|c| c.is_alphabetic() || *c == '-')
        .collect()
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
