use std::collections::HashMap;
use std::fs::File;
use std::io::{BufReader, Read};
use std::path::Path;

use serde::{Deserialize, Serialize};
use utoipa::ToSchema;

use crate::error::{CoreError, CoreResult};

const MAGIC: &[u8; 4] = b"CDBE";
const STYLO_MAGIC: &[u8; 4] = b"CDSM";

/// Compact in-memory quantized MRL embedding index (`embeddings_index.bin`) for `<5 ms` exact cosine k-NN in pure Rust.
#[derive(Clone)]
pub struct EmbeddingIndex {
    pub model_name: String,
    pub dim: usize,
    work_ids: Vec<String>,
    id_to_idx: HashMap<String, usize>,
    dispersions: Vec<f32>,
    /// Flat row-major `count * dim` quantized L2-normalized vectors (`i8`).
    vectors: Vec<i8>,
    /// Precomputed L2 norms of each quantized `i8` row so cosine similarity is exact.
    norms: Vec<f32>,
}

/// Nearest-neighbor hit returned by `EmbeddingIndex::similar`.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct SimilarWorkHit {
    pub work_id: String,
    pub title: String,
    pub authors: String,
    pub original_pub_year: Option<i32>,
    pub primary_language: Option<String>,
    pub wikidata_qid: Option<String>,
    pub cosine_similarity: f32,
    pub dispersion: f32,
}

/// Lightweight raw score before SQLite metadata hydration.
#[derive(Debug, Clone)]
pub struct SimilarWorkScore {
    pub work_id: String,
    pub cosine_similarity: f32,
    pub dispersion: f32,
}

fn read_u16(r: &mut impl Read) -> CoreResult<u16> {
    let mut b = [0u8; 2];
    r.read_exact(&mut b)?;
    Ok(u16::from_le_bytes(b))
}

fn read_u32(r: &mut impl Read) -> CoreResult<u32> {
    let mut b = [0u8; 4];
    r.read_exact(&mut b)?;
    Ok(u32::from_le_bytes(b))
}

fn read_f32(r: &mut impl Read) -> CoreResult<f32> {
    let mut b = [0u8; 4];
    r.read_exact(&mut b)?;
    Ok(f32::from_le_bytes(b))
}

impl EmbeddingIndex {
    /// Open `embeddings_index.bin` if present in `snapshot_dir`. Returns `Ok(None)` when absent.
    pub fn open_optional(snapshot_dir: &Path) -> CoreResult<Option<Self>> {
        let path = snapshot_dir.join("embeddings_index.bin");
        if !path.exists() {
            return Ok(None);
        }
        Self::open(&path).map(Some)
    }

    /// Open `stylometry/stylo_index_en.bin` (or `stylo_index_en.bin`) if present in `snapshot_dir`.
    pub fn open_stylo_optional(snapshot_dir: &Path) -> CoreResult<Option<Self>> {
        let nested = snapshot_dir.join("stylometry/stylo_index_en.bin");
        if nested.exists() {
            return Self::open_stylo(&nested).map(Some);
        }
        let flat = snapshot_dir.join("stylo_index_en.bin");
        if flat.exists() {
            return Self::open_stylo(&flat).map(Some);
        }
        Ok(None)
    }

    /// Open a `CDBE` v1 neural embeddings index (`embeddings_index.bin`).
    pub fn open(path: &Path) -> CoreResult<Self> {
        Self::open_inner(path, MAGIC, true)
    }

    /// Open a `CDSM` v1 stylometry Cosine Delta index (`stylo_index_en.bin`).
    pub fn open_stylo(path: &Path) -> CoreResult<Self> {
        Self::open_inner(path, STYLO_MAGIC, false)
    }

    fn open_inner(path: &Path, expected_magic: &[u8; 4], has_dispersion: bool) -> CoreResult<Self> {
        let file = File::open(path)?;
        let mut r = BufReader::new(file);

        let mut magic = [0u8; 4];
        r.read_exact(&mut magic)?;
        if &magic != expected_magic {
            return Err(CoreError::Integrity(format!(
                "invalid index magic in {} (expected {:?}, got {:?})",
                path.display(),
                std::str::from_utf8(expected_magic).unwrap_or("?"),
                magic
            )));
        }
        let version = read_u16(&mut r)?;
        if version != 1 {
            return Err(CoreError::Integrity(format!(
                "unsupported index version {version} in {}",
                path.display()
            )));
        }
        let count = read_u32(&mut r)? as usize;
        let dim = read_u16(&mut r)? as usize;
        let model_len = read_u16(&mut r)? as usize;
        let mut model_bytes = vec![0u8; model_len];
        r.read_exact(&mut model_bytes)?;
        let model_name = String::from_utf8(model_bytes)
            .map_err(|e| CoreError::Integrity(format!("invalid UTF-8 model name: {e}")))?;

        let mut work_ids = Vec::with_capacity(count);
        let mut id_to_idx = HashMap::with_capacity(count);
        let mut dispersions = Vec::with_capacity(count);
        let mut vectors = vec![0i8; count.saturating_mul(dim)];
        let mut norms = Vec::with_capacity(count);
        let mut row_u8 = vec![0u8; dim];

        for idx in 0..count {
            let id_len = read_u16(&mut r)? as usize;
            let mut id_bytes = vec![0u8; id_len];
            r.read_exact(&mut id_bytes)?;
            let wid = String::from_utf8(id_bytes)
                .map_err(|e| CoreError::Integrity(format!("invalid UTF-8 work_id: {e}")))?;
            let disp = if has_dispersion {
                read_f32(&mut r)?
            } else {
                0.0
            };
            r.read_exact(&mut row_u8)?;

            let offset = idx * dim;
            let mut norm_sq: i64 = 0;
            for j in 0..dim {
                let v = row_u8[j] as i8;
                vectors[offset + j] = v;
                norm_sq += i64::from(v) * i64::from(v);
            }
            norms.push((norm_sq as f32).sqrt().max(1e-6));
            dispersions.push(disp);
            id_to_idx.insert(wid.clone(), idx);
            work_ids.push(wid);
        }

        Ok(Self {
            model_name,
            dim,
            work_ids,
            id_to_idx,
            dispersions,
            vectors,
            norms,
        })
    }

    pub fn len(&self) -> usize {
        self.work_ids.len()
    }

    pub fn is_empty(&self) -> bool {
        self.work_ids.is_empty()
    }

    pub fn dispersion_of(&self, work_id: &str) -> Option<f32> {
        self.id_to_idx.get(work_id).map(|&i| self.dispersions[i])
    }

    /// Exact brute-force cosine similarity k-NN over quantized `i8` vectors (`<5 ms` for 75K × 256d).
    pub fn similar(&self, work_id: &str, k: usize) -> Option<Vec<SimilarWorkScore>> {
        let &q_idx = self.id_to_idx.get(work_id)?;
        let k = k.clamp(1, 100);
        let dim = self.dim;
        let q_vec = &self.vectors[q_idx * dim..(q_idx + 1) * dim];
        let q_norm = self.norms[q_idx];

        let mut scored: Vec<(f32, usize)> = Vec::with_capacity(self.work_ids.len());
        for idx in 0..self.work_ids.len() {
            if idx == q_idx {
                continue;
            }
            let row = &self.vectors[idx * dim..(idx + 1) * dim];
            let mut dot: i32 = 0;
            for j in 0..dim {
                dot += i32::from(q_vec[j]) * i32::from(row[j]);
            }
            let sim = (dot as f32) / (q_norm * self.norms[idx]);
            scored.push((sim, idx));
        }

        if scored.len() > k {
            scored.select_nth_unstable_by(k, |a, b| b.0.total_cmp(&a.0));
            scored.truncate(k);
        }
        scored.sort_by(|a, b| b.0.total_cmp(&a.0));

        Some(
            scored
                .into_iter()
                .map(|(sim, idx)| SimilarWorkScore {
                    work_id: self.work_ids[idx].clone(),
                    cosine_similarity: sim,
                    dispersion: self.dispersions[idx],
                })
                .collect(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn roundtrip_cdsm_stylo_index() {
        let dir = tempfile::tempdir().unwrap();
        let stylo_dir = dir.path().join("stylometry");
        std::fs::create_dir_all(&stylo_dir).unwrap();
        let path = stylo_dir.join("stylo_index_en.bin");

        let mut f = File::create(&path).unwrap();
        f.write_all(b"CDSM").unwrap();
        f.write_all(&1u16.to_le_bytes()).unwrap(); // version
        f.write_all(&3u32.to_le_bytes()).unwrap(); // count
        f.write_all(&4u16.to_le_bytes()).unwrap(); // dim
        let mode = b"surface_pos:mfw1000";
        f.write_all(&(mode.len() as u16).to_le_bytes()).unwrap();
        f.write_all(mode).unwrap();

        let rows: [(&str, [i8; 4]); 3] = [
            ("w:a", [100, 0, 0, 0]),
            ("w:b", [90, 40, 0, 0]),
            ("w:c", [-100, 0, 0, 0]),
        ];
        for (wid, vec) in rows {
            f.write_all(&(wid.len() as u16).to_le_bytes()).unwrap();
            f.write_all(wid.as_bytes()).unwrap();
            let raw: Vec<u8> = vec.iter().map(|&v| v as u8).collect();
            f.write_all(&raw).unwrap();
        }
        f.flush().unwrap();

        let idx = EmbeddingIndex::open_stylo_optional(dir.path())
            .unwrap()
            .expect("should load stylo_index_en.bin");
        assert_eq!(idx.len(), 3);
        assert_eq!(idx.dim, 4);
        assert_eq!(idx.model_name, "surface_pos:mfw1000");

        let hits = idx.similar("w:a", 2).unwrap();
        assert_eq!(hits.len(), 2);
        assert_eq!(hits[0].work_id, "w:b");
        assert!(hits[0].cosine_similarity > 0.9);
        assert_eq!(hits[1].work_id, "w:c");
        assert!(hits[1].cosine_similarity < -0.99);
    }
}
