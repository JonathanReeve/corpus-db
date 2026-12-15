use std::collections::HashMap;
use std::fs::File;
use std::io::{BufReader, Read};
use std::path::Path;

use serde::{Deserialize, Serialize};
use utoipa::ToSchema;

use crate::error::{CoreError, CoreResult};

const MAGIC: &[u8; 4] = b"CDBE";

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

    pub fn open(path: &Path) -> CoreResult<Self> {
        let file = File::open(path)?;
        let mut r = BufReader::new(file);

        let mut magic = [0u8; 4];
        r.read_exact(&mut magic)?;
        if &magic != MAGIC {
            return Err(CoreError::Integrity(format!(
                "invalid embeddings_index.bin magic in {}",
                path.display()
            )));
        }
        let version = read_u16(&mut r)?;
        if version != 1 {
            return Err(CoreError::Integrity(format!(
                "unsupported embeddings_index.bin version {version}"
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
            let disp = read_f32(&mut r)?;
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
