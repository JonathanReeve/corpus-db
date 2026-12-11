use std::fs::{self, File};
use std::io::{Read, Write};
use std::path::{Path, PathBuf};

use sha2::{Digest, Sha256};

use crate::error::{CoreError, CoreResult};

/// Reference to a stored content-addressed blob.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BlobRef {
    pub sha256: String,
    pub byte_len: usize,
}

/// Content-addressed zstd-compressed blob store (`<root>/<sha[0..2]>/<sha>.zst`).
#[derive(Debug, Clone)]
pub struct BlobStore {
    root: PathBuf,
    zstd_level: i32,
}

impl BlobStore {
    pub fn new(root: impl Into<PathBuf>) -> Self {
        Self {
            root: root.into(),
            zstd_level: 3,
        }
    }

    pub fn with_level(root: impl Into<PathBuf>, zstd_level: i32) -> Self {
        Self {
            root: root.into(),
            zstd_level,
        }
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    /// Validate that `sha256` is strictly 64 lowercase ASCII hex characters (prevents path traversal).
    pub fn validate_sha256(sha256: &str) -> CoreResult<()> {
        if sha256.len() != 64
            || !sha256
                .bytes()
                .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
        {
            return Err(CoreError::InvalidInput(format!(
                "invalid sha256 digest: {sha256}"
            )));
        }
        Ok(())
    }

    pub fn blob_path(&self, sha256: &str) -> CoreResult<PathBuf> {
        Self::validate_sha256(sha256)?;
        Ok(self.root.join(&sha256[..2]).join(format!("{sha256}.zst")))
    }

    /// Store raw bytes as a zstd-compressed content-addressed blob.
    /// Idempotent: skips rewriting if the digest already exists on disk.
    pub fn put_bytes(&self, data: &[u8]) -> CoreResult<BlobRef> {
        let mut hasher = Sha256::new();
        hasher.update(data);
        let sha256 = hex::encode(hasher.finalize());

        let path = self.blob_path(&sha256)?;
        if !path.exists() {
            if let Some(parent) = path.parent() {
                fs::create_dir_all(parent)?;
            }
            // Write to a sibling temp file then atomically rename.
            let tmp_path = path.with_extension("zst.tmp");
            {
                let file = File::create(&tmp_path)?;
                let mut encoder = zstd::Encoder::new(file, self.zstd_level)?;
                encoder.write_all(data)?;
                let mut file = encoder.finish()?;
                file.flush()?;
            }
            fs::rename(&tmp_path, &path)?;
        }

        Ok(BlobRef {
            sha256,
            byte_len: data.len(),
        })
    }

    pub fn put_str(&self, text: &str) -> CoreResult<BlobRef> {
        self.put_bytes(text.as_bytes())
    }

    pub fn exists(&self, sha256: &str) -> bool {
        self.blob_path(sha256).map(|p| p.exists()).unwrap_or(false)
    }

    /// Read and decompress a blob, verifying its SHA-256 digest.
    pub fn get_bytes(&self, sha256: &str) -> CoreResult<Vec<u8>> {
        let path = self.blob_path(sha256)?;
        if !path.exists() {
            return Err(CoreError::NotFound(format!("blob {sha256}")));
        }
        let file = File::open(&path)?;
        let mut decoder = zstd::Decoder::new(file)?;
        let mut out = Vec::new();
        decoder.read_to_end(&mut out)?;

        let mut hasher = Sha256::new();
        hasher.update(&out);
        let actual = hex::encode(hasher.finalize());
        if actual != sha256 {
            return Err(CoreError::Integrity(format!(
                "blob {sha256} checksum mismatch (got {actual})"
            )));
        }
        Ok(out)
    }

    pub fn get_string(&self, sha256: &str) -> CoreResult<String> {
        let bytes = self.get_bytes(sha256)?;
        String::from_utf8(bytes)
            .map_err(|e| CoreError::Integrity(format!("blob {sha256} is not valid UTF-8: {e}")))
    }

    /// Walk all `.zst` files in the blob store and verify every digest.
    pub fn verify_all(&self) -> CoreResult<u64> {
        if !self.root.exists() {
            return Ok(0);
        }
        let mut count = 0u64;
        for shard_entry in fs::read_dir(&self.root)? {
            let shard_entry = shard_entry?;
            if !shard_entry.file_type()?.is_dir() {
                continue;
            }
            for blob_entry in fs::read_dir(shard_entry.path())? {
                let blob_entry = blob_entry?;
                let path = blob_entry.path();
                if path.extension().and_then(|e| e.to_str()) != Some("zst") {
                    continue;
                }
                let Some(stem) = path.file_stem().and_then(|s| s.to_str()) else {
                    return Err(CoreError::Integrity(format!(
                        "invalid blob filename: {}",
                        path.display()
                    )));
                };
                let _ = self.get_bytes(stem)?;
                count += 1;
            }
        }
        Ok(count)
    }
}

/// Compute SHA-256 hex digest of an arbitrary file on disk.
pub fn sha256_file(path: &Path) -> CoreResult<String> {
    let mut file = File::open(path)?;
    let mut hasher = Sha256::new();
    let mut buf = [0u8; 64 * 1024];
    loop {
        let n = file.read(&mut buf)?;
        if n == 0 {
            break;
        }
        hasher.update(&buf[..n]);
    }
    Ok(hex::encode(hasher.finalize()))
}
