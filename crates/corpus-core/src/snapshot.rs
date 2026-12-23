use std::fs;
use std::path::{Path, PathBuf};

use crate::annotations::AnnotationStore;
use crate::blobs::{BlobStore, sha256_file};
use crate::embeddings::EmbeddingIndex;
use crate::error::{CoreError, CoreResult};
use crate::model::{Segment, SnapshotManifest};
use crate::rdf::RdfStore;
use crate::sqlite::SqliteIndex;

/// Read-only handle to a complete immutable Corpus-DB snapshot directory (`releases/<id>/`).
#[derive(Clone)]
pub struct Snapshot {
    pub root_dir: PathBuf,
    pub manifest: SnapshotManifest,
    pub sqlite: SqliteIndex,
    pub rdf: RdfStore,
    pub blobs: BlobStore,
    pub embeddings: Option<EmbeddingIndex>,
    pub stylometry: Option<EmbeddingIndex>,
    pub annotations: Option<AnnotationStore>,
}

impl Snapshot {
    /// Open an existing immutable snapshot directory in read-only mode.
    pub fn open(dir: &Path) -> CoreResult<Self> {
        let canonical = fs::canonicalize(dir).unwrap_or_else(|_| dir.to_path_buf());
        let manifest_path = canonical.join("manifest.json");
        if !manifest_path.exists() {
            return Err(CoreError::NotFound(format!(
                "manifest.json not found in {}",
                canonical.display()
            )));
        }
        let manifest_str = fs::read_to_string(&manifest_path)?;
        let manifest: SnapshotManifest = serde_json::from_str(&manifest_str)?;

        let sqlite = SqliteIndex::open_read_only(&canonical.join("index.sqlite"))?;
        let rdf = RdfStore::open_read_only(&canonical.join("oxigraph"))?;
        let blobs = BlobStore::new(canonical.join("blobs"));
        let embeddings = EmbeddingIndex::open_optional(&canonical)?;
        let stylometry = EmbeddingIndex::open_stylo_optional(&canonical)?;
        let annotations = AnnotationStore::open_optional(&canonical)?;

        Ok(Self {
            root_dir: canonical,
            manifest,
            sqlite,
            rdf,
            blobs,
            embeddings,
            stylometry,
            annotations,
        })
    }

    /// Resolve the best manifestation ID for a canonical work (prefers `best_manifestation_id`,
    /// falling back to the highest-ranked available manifestation).
    pub fn resolve_best_manifestation_id(&self, work_id: &str) -> CoreResult<String> {
        let detail = self.sqlite.get_work(work_id)?;
        detail
            .work
            .best_manifestation_id
            .or_else(|| {
                detail
                    .manifestations
                    .into_iter()
                    .next()
                    .map(|m| m.manifestation_id)
            })
            .ok_or_else(|| {
                CoreError::NotFound(format!("work `{work_id}` has no available manifestations"))
            })
    }

    /// Load all segments for a manifestation from its content-addressed zstd blob.
    pub fn load_segments(&self, manifestation_id: &str) -> CoreResult<Vec<Segment>> {
        let detail = self.sqlite.get_manifestation(manifestation_id)?;
        let sha = detail
            .manifestation
            .blobs
            .segments_sha256
            .as_deref()
            .ok_or_else(|| {
                CoreError::NotFound(format!(
                    "segments blob not available for manifestation `{manifestation_id}`"
                ))
            })?;
        let json = self.blobs.get_string(sha)?;
        let segments: Vec<Segment> = serde_json::from_str(&json)?;
        Ok(segments)
    }

    pub fn load_plain_text(&self, manifestation_id: &str) -> CoreResult<String> {
        let detail = self.sqlite.get_manifestation(manifestation_id)?;
        let sha = detail
            .manifestation
            .blobs
            .plain_text_sha256
            .as_deref()
            .ok_or_else(|| {
                CoreError::NotFound(format!(
                    "plain text not available for manifestation `{manifestation_id}`"
                ))
            })?;
        self.blobs.get_string(sha)
    }

    pub fn load_clean_html(&self, manifestation_id: &str) -> CoreResult<String> {
        let detail = self.sqlite.get_manifestation(manifestation_id)?;
        let sha = detail
            .manifestation
            .blobs
            .clean_html_sha256
            .as_deref()
            .ok_or_else(|| {
                CoreError::NotFound(format!(
                    "clean HTML not available for manifestation `{manifestation_id}`"
                ))
            })?;
        self.blobs.get_string(sha)
    }

    pub fn load_tei(&self, manifestation_id: &str) -> CoreResult<String> {
        let detail = self.sqlite.get_manifestation(manifestation_id)?;
        let sha = detail
            .manifestation
            .blobs
            .tei_sha256
            .as_deref()
            .ok_or_else(|| {
                CoreError::NotFound(format!(
                    "TEI XML not available for manifestation `{manifestation_id}`"
                ))
            })?;
        self.blobs.get_string(sha)
    }

    pub fn export_path(&self, filename: &str) -> CoreResult<PathBuf> {
        // Strict allowlist to prevent path traversal.
        if !matches!(
            filename,
            "works.parquet"
                | "manifestations.parquet"
                | "graph.nq.zst"
                | "embeddings_works.parquet"
        ) {
            return Err(CoreError::NotFound(format!("export `{filename}`")));
        }
        let path = self.root_dir.join("exports").join(filename);
        if !path.exists() {
            return Err(CoreError::NotFound(format!("export `{filename}`")));
        }
        Ok(path)
    }

    /// Return all precomputed interactive map slugs present under `<snapshot>/maps/map_<slug>.json.zst`.
    pub fn available_maps(&self) -> Vec<String> {
        let maps_dir = self.root_dir.join("maps");
        let Ok(entries) = fs::read_dir(maps_dir) else {
            return Vec::new();
        };
        let mut slugs: Vec<String> = entries
            .flatten()
            .filter_map(|e| {
                let name = e.file_name().to_string_lossy().to_string();
                name.strip_prefix("map_")
                    .and_then(|rest| rest.strip_suffix(".json.zst"))
                    .map(ToString::to_string)
            })
            .collect();
        slugs.sort();
        slugs
    }

    /// Load a decompressed precomputed map JSON payload from `<snapshot>/maps/map_<slug>.json.zst`.
    pub fn load_map_points(&self, slug: &str) -> CoreResult<String> {
        let valid = !slug.is_empty()
            && slug.len() <= 64
            && slug
                .chars()
                .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '-');
        if !valid {
            return Err(CoreError::InvalidQuery(format!(
                "invalid map slug `{slug}`"
            )));
        }
        let path = self
            .root_dir
            .join("maps")
            .join(format!("map_{slug}.json.zst"));
        if !path.exists() {
            return Err(CoreError::NotFound(format!(
                "map `{slug}` not computed for this snapshot"
            )));
        }
        let compressed = fs::read(&path)?;
        let raw = zstd::decode_all(compressed.as_slice())?;
        String::from_utf8(raw)
            .map_err(|e| CoreError::Integrity(format!("invalid UTF-8 map payload: {e}")))
    }

    /// Return `true` if a cropped square portrait (`<snapshot>/portraits/<qid>.jpg`) is stored.
    pub fn has_author_portrait(&self, qid: &str) -> bool {
        if !is_valid_wikidata_qid(qid) {
            return false;
        }
        self.root_dir
            .join("portraits")
            .join(format!("{qid}.jpg"))
            .exists()
    }

    /// Load a stored author portrait from `<snapshot>/portraits/<qid>.jpg` (or `thumbs/<qid>.webp`).
    pub fn load_author_portrait(&self, qid: &str, webp_thumb: bool) -> CoreResult<Vec<u8>> {
        if !is_valid_wikidata_qid(qid) {
            return Err(CoreError::InvalidQuery(format!(
                "invalid Wikidata QID `{qid}`"
            )));
        }
        let path = if webp_thumb {
            self.root_dir
                .join("portraits")
                .join("thumbs")
                .join(format!("{qid}.webp"))
        } else {
            self.root_dir.join("portraits").join(format!("{qid}.jpg"))
        };
        if !path.exists() {
            return Err(CoreError::NotFound(format!(
                "portrait not available for `{qid}`"
            )));
        }
        Ok(fs::read(&path)?)
    }

    /// Load optional `<snapshot>/stylometry/author_stylometry.json` if present in the snapshot.
    pub fn load_author_stylometry_json(&self) -> CoreResult<Option<String>> {
        let path = self
            .root_dir
            .join("stylometry")
            .join("author_stylometry.json");
        if !path.exists() {
            return Ok(None);
        }
        Ok(Some(fs::read_to_string(&path)?))
    }

    /// Verify all checksums listed in `manifest.json` and all zstd blobs on disk.
    pub fn verify(dir: &Path) -> CoreResult<SnapshotManifest> {
        let manifest_path = dir.join("manifest.json");
        let manifest_str = fs::read_to_string(&manifest_path)?;
        let manifest: SnapshotManifest = serde_json::from_str(&manifest_str)?;

        for (rel_path, expected_sha) in &manifest.files {
            let full = dir.join(rel_path);
            if !full.exists() {
                return Err(CoreError::Integrity(format!(
                    "missing manifest file `{rel_path}`"
                )));
            }
            let actual = sha256_file(&full)?;
            if &actual != expected_sha {
                return Err(CoreError::Integrity(format!(
                    "checksum mismatch for `{rel_path}`: expected {expected_sha}, got {actual}"
                )));
            }
        }

        let blobs = BlobStore::new(dir.join("blobs"));
        let verified_blobs = blobs.verify_all()?;
        if verified_blobs != manifest.blob_count {
            return Err(CoreError::Integrity(format!(
                "blob count mismatch: manifest lists {}, found {}",
                manifest.blob_count, verified_blobs
            )));
        }

        // Also ensure SQLite and Oxigraph open cleanly in read-only mode.
        let _sqlite = SqliteIndex::open_read_only(&dir.join("index.sqlite"))?;
        let _rdf = RdfStore::open_read_only(&dir.join("oxigraph"))?;

        Ok(manifest)
    }
}

fn is_valid_wikidata_qid(qid: &str) -> bool {
    let Some(digits) = qid.strip_prefix('Q') else {
        return false;
    };
    !digits.is_empty() && digits.len() <= 16 && digits.chars().all(|c| c.is_ascii_digit())
}
