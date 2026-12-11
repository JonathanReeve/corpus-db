use std::fs;
use std::path::{Path, PathBuf};

use crate::blobs::{BlobStore, sha256_file};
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

        Ok(Self {
            root_dir: canonical,
            manifest,
            sqlite,
            rdf,
            blobs,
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
            "works.parquet" | "manifestations.parquet" | "graph.nq.zst"
        ) {
            return Err(CoreError::NotFound(format!("export `{filename}`")));
        }
        let path = self.root_dir.join("exports").join(filename);
        if !path.exists() {
            return Err(CoreError::NotFound(format!("export `{filename}`")));
        }
        Ok(path)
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
