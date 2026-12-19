use std::collections::HashMap;
use std::fmt::Write as _;
use std::fs::{self, File};
use std::path::{Path, PathBuf};

use arrow::array::{
    Array, BooleanArray, DictionaryArray, Int32Array, StringArray, UInt16Array, UInt32Array,
};
use arrow::datatypes::{DataType, Int8Type, Int16Type, Int32Type};
use parquet::arrow::arrow_reader::ParquetRecordBatchReaderBuilder;
use r2d2::Pool;
use r2d2_sqlite::SqliteConnectionManager;
use rusqlite::{OpenFlags, OptionalExtension, params};
use serde::{Deserialize, Serialize};
use utoipa::ToSchema;

use crate::error::{CoreError, CoreResult};

/// Summary metadata for a precomputed linguistic annotation run on a manifestation.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct AnnotationSummary {
    pub manifestation_id: String,
    pub work_id: String,
    pub run_id: String,
    pub tool: String,
    pub tool_version: String,
    pub model_name: String,
    pub model_version: String,
    pub pipeline_components: Vec<String>,
    pub token_count: i64,
    pub sentence_count: i64,
    pub entity_count: i64,
    pub parquet_bytes: i64,
    pub tokens_blob_sha256: String,
    pub created_at: String,
}

/// Token-level linguistic annotation row from SpaCy Parquet storage.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct TokenAnnotation {
    pub segment_idx: i32,
    pub division: String,
    pub sent_id: u32,
    pub tok_id: u32,
    pub sent_tok_id: u16,
    pub char_start: u32,
    pub char_end: u32,
    pub text: String,
    pub space_after: bool,
    pub lemma: String,
    pub pos: String,
    pub tag: String,
    pub morph: String,
    pub head_offset: i32,
    pub dep: String,
    pub ent_iob: String,
    pub ent_type: String,
    pub is_stop: bool,
    pub is_alpha: bool,
    pub is_punct: bool,
}

/// Reconstructed Named Entity span aligned to canonical segment and character offsets.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct EntitySpan {
    pub text: String,
    pub label: String,
    pub segment_idx: i32,
    pub division: String,
    pub sent_id: u32,
    pub tok_start: u32,
    pub tok_end: u32,
    pub char_start: u32,
    pub char_end: u32,
}

/// Read-only handle to `<snapshot_dir>/annotations/` (`annotations.sqlite` + Parquet token blobs).
#[derive(Clone)]
pub struct AnnotationStore {
    root_dir: PathBuf,
    pool: Pool<SqliteConnectionManager>,
}

enum StrCol<'a> {
    Plain(&'a StringArray),
    Dict8(&'a DictionaryArray<Int8Type>, &'a StringArray),
    Dict16(&'a DictionaryArray<Int16Type>, &'a StringArray),
    Dict32(&'a DictionaryArray<Int32Type>, &'a StringArray),
}

impl<'a> StrCol<'a> {
    fn from_array(arr: &'a dyn Array, col_name: &str) -> CoreResult<Self> {
        match arr.data_type() {
            DataType::Utf8 => {
                let s = arr
                    .as_any()
                    .downcast_ref::<StringArray>()
                    .ok_or_else(|| CoreError::Integrity(format!("column `{col_name}` not Utf8")))?;
                Ok(Self::Plain(s))
            }
            DataType::Dictionary(k, v) if **v == DataType::Utf8 => match k.as_ref() {
                DataType::Int8 => {
                    let d = arr
                        .as_any()
                        .downcast_ref::<DictionaryArray<Int8Type>>()
                        .ok_or_else(|| {
                            CoreError::Integrity(format!("column `{col_name}` not Dict<Int8>"))
                        })?;
                    let vals = d
                        .values()
                        .as_any()
                        .downcast_ref::<StringArray>()
                        .ok_or_else(|| {
                            CoreError::Integrity(format!("column `{col_name}` values not Utf8"))
                        })?;
                    Ok(Self::Dict8(d, vals))
                }
                DataType::Int16 => {
                    let d = arr
                        .as_any()
                        .downcast_ref::<DictionaryArray<Int16Type>>()
                        .ok_or_else(|| {
                            CoreError::Integrity(format!("column `{col_name}` not Dict<Int16>"))
                        })?;
                    let vals = d
                        .values()
                        .as_any()
                        .downcast_ref::<StringArray>()
                        .ok_or_else(|| {
                            CoreError::Integrity(format!("column `{col_name}` values not Utf8"))
                        })?;
                    Ok(Self::Dict16(d, vals))
                }
                DataType::Int32 => {
                    let d = arr
                        .as_any()
                        .downcast_ref::<DictionaryArray<Int32Type>>()
                        .ok_or_else(|| {
                            CoreError::Integrity(format!("column `{col_name}` not Dict<Int32>"))
                        })?;
                    let vals = d
                        .values()
                        .as_any()
                        .downcast_ref::<StringArray>()
                        .ok_or_else(|| {
                            CoreError::Integrity(format!("column `{col_name}` values not Utf8"))
                        })?;
                    Ok(Self::Dict32(d, vals))
                }
                other => Err(CoreError::Integrity(format!(
                    "unsupported dictionary key type {other:?} for column `{col_name}`"
                ))),
            },
            other => Err(CoreError::Integrity(format!(
                "unsupported Arrow type {other:?} for string column `{col_name}`"
            ))),
        }
    }

    fn value(&self, row: usize) -> &str {
        match self {
            Self::Plain(a) => {
                if a.is_null(row) {
                    ""
                } else {
                    a.value(row)
                }
            }
            Self::Dict8(d, vals) => {
                if d.is_null(row) {
                    ""
                } else {
                    vals.value(d.keys().value(row) as usize)
                }
            }
            Self::Dict16(d, vals) => {
                if d.is_null(row) {
                    ""
                } else {
                    vals.value(d.keys().value(row) as usize)
                }
            }
            Self::Dict32(d, vals) => {
                if d.is_null(row) {
                    ""
                } else {
                    vals.value(d.keys().value(row) as usize)
                }
            }
        }
    }
}

fn sanitize_conllu_field(s: &str) -> String {
    let cleaned = s.replace(['\t', '\r', '\n'], " ");
    let trimmed = cleaned.trim();
    if trimmed.is_empty() {
        "_".to_string()
    } else {
        trimmed.to_string()
    }
}

fn sanitize_conllu_comment(s: &str) -> String {
    s.replace(['\r', '\n', '\t'], " ")
}

struct PendingTok {
    orig_sent_tok_id: u16,
    head_offset: i32,
    char_start: u32,
    char_end: u32,
    text: String,
    space_after: bool,
    lemma: String,
    pos: String,
    tag: String,
    morph: String,
    dep: String,
    ent_iob: String,
    ent_type: String,
}

fn flush_conllu_sentence(
    out: &mut String,
    sent_id: u32,
    seg_idx: i32,
    division: &str,
    last_seg_idx: &mut Option<i32>,
    toks: &mut Vec<PendingTok>,
) {
    if toks.is_empty() {
        return;
    }

    // Filter out pure-whitespace tokens (SpaCy `SPACE`) so CoNLL-U FORM is never blank,
    // and remap remaining token IDs to contiguous 1..=N while preserving tree heads.
    let mut kept_indices: Vec<usize> = Vec::with_capacity(toks.len());
    let mut orig_to_new: HashMap<i32, usize> = HashMap::with_capacity(toks.len());
    for (idx, t) in toks.iter().enumerate() {
        if t.pos == "SPACE" || t.text.trim().is_empty() {
            continue;
        }
        let new_id = kept_indices.len() + 1;
        orig_to_new.insert(i32::from(t.orig_sent_tok_id), new_id);
        kept_indices.push(idx);
    }

    if kept_indices.is_empty() {
        toks.clear();
        return;
    }

    if *last_seg_idx != Some(seg_idx) {
        let _ = writeln!(out, "# newpar id = seg-{seg_idx}");
        let _ = writeln!(out, "# segment_idx = {seg_idx}");
        let _ = writeln!(out, "# division = {}", sanitize_conllu_comment(division));
        *last_seg_idx = Some(seg_idx);
    }

    let _ = writeln!(out, "# sent_id = {sent_id}");
    let mut sent_text = String::new();
    for (pos_in_sent, &idx) in kept_indices.iter().enumerate() {
        let t = &toks[idx];
        sent_text.push_str(&sanitize_conllu_comment(&t.text));
        if t.space_after && pos_in_sent + 1 < kept_indices.len() {
            sent_text.push(' ');
        }
    }
    let _ = writeln!(out, "# text = {}", sent_text.trim());

    for (pos_in_sent, &idx) in kept_indices.iter().enumerate() {
        let t = &toks[idx];
        let conll_id = pos_in_sent + 1;

        let head_id: usize = if t.head_offset == 0 || t.dep.eq_ignore_ascii_case("root") {
            0
        } else {
            let target_orig = i32::from(t.orig_sent_tok_id) + t.head_offset;
            orig_to_new
                .get(&target_orig)
                .copied()
                .filter(|&h| h != conll_id)
                .unwrap_or(0)
        };

        let deprel = if head_id == 0 && t.dep.eq_ignore_ascii_case("root") {
            "root".to_string()
        } else {
            sanitize_conllu_field(&t.dep)
        };

        let mut misc_parts: Vec<String> = Vec::with_capacity(4);
        if !t.ent_type.is_empty() && (t.ent_iob == "B" || t.ent_iob == "I") {
            misc_parts.push(format!("NER={}-{}", t.ent_iob, t.ent_type));
        }
        if !t.space_after {
            misc_parts.push("SpaceAfter=No".to_string());
        }
        misc_parts.push(format!("StartChar={}", t.char_start));
        misc_parts.push(format!("EndChar={}", t.char_end));
        let misc = misc_parts.join("|");

        let _ = writeln!(
            out,
            "{}\t{}\t{}\t{}\t{}\t{}\t{}\t{}\t_\t{}",
            conll_id,
            sanitize_conllu_field(&t.text),
            sanitize_conllu_field(&t.lemma),
            sanitize_conllu_field(&t.pos),
            sanitize_conllu_field(&t.tag),
            sanitize_conllu_field(&t.morph),
            head_id,
            deprel,
            misc,
        );
    }
    out.push('\n');
    toks.clear();
}

impl AnnotationStore {
    /// Open `<snapshot_dir>/annotations/annotations.sqlite` if present.
    pub fn open_optional(snapshot_dir: &Path) -> CoreResult<Option<Self>> {
        let root_dir = snapshot_dir.join("annotations");
        let db_path = root_dir.join("annotations.sqlite");
        if !db_path.exists() {
            return Ok(None);
        }
        Self::open(&root_dir).map(Some)
    }

    /// Open an annotations directory containing `annotations.sqlite` and `blobs/`.
    pub fn open(annotations_dir: &Path) -> CoreResult<Self> {
        let db_path = annotations_dir.join("annotations.sqlite");
        if !db_path.exists() {
            return Err(CoreError::NotFound(format!(
                "annotations.sqlite not found in {}",
                annotations_dir.display()
            )));
        }
        let uri = format!("file:{}?mode=ro&immutable=1", db_path.display());
        let flags = OpenFlags::SQLITE_OPEN_READ_ONLY
            | OpenFlags::SQLITE_OPEN_URI
            | OpenFlags::SQLITE_OPEN_NO_MUTEX;
        let manager = SqliteConnectionManager::file(uri).with_flags(flags);
        let pool = Pool::builder()
            .max_size(8)
            .build(manager)
            .map_err(|e| CoreError::Integrity(format!("annotations pool error: {e}")))?;
        Ok(Self {
            root_dir: annotations_dir.to_path_buf(),
            pool,
        })
    }

    fn row_to_summary(row: &rusqlite::Row<'_>) -> rusqlite::Result<AnnotationSummary> {
        let components_raw: String = row.get(7)?;
        let pipeline_components: Vec<String> =
            serde_json::from_str(&components_raw).unwrap_or_default();
        Ok(AnnotationSummary {
            manifestation_id: row.get(0)?,
            work_id: row.get(1)?,
            run_id: row.get(2)?,
            tool: row.get(3)?,
            tool_version: row.get(4)?,
            model_name: row.get(5)?,
            model_version: row.get(6)?,
            pipeline_components,
            token_count: row.get(8)?,
            sentence_count: row.get(9)?,
            entity_count: row.get(10)?,
            parquet_bytes: row.get(11)?,
            tokens_blob_sha256: row.get(12)?,
            created_at: row.get(13)?,
        })
    }

    /// Look up the latest linguistic annotation run for a specific manifestation.
    pub fn get_for_manifestation(
        &self,
        manifestation_id: &str,
    ) -> CoreResult<Option<AnnotationSummary>> {
        let conn = self
            .pool
            .get()
            .map_err(|e| CoreError::Integrity(format!("annotations pool get failed: {e}")))?;
        let summary = conn
            .query_row(
                "SELECT ma.manifestation_id, ma.work_id, ma.run_id,
                        ar.tool, ar.tool_version, ar.model_name, ar.model_version,
                        ar.pipeline_components, ma.token_count, ma.sentence_count,
                        ma.entity_count, ma.parquet_bytes, ma.tokens_blob_sha256, ma.created_at
                 FROM manifestation_annotations ma
                 JOIN annotation_runs ar ON ar.run_id = ma.run_id
                 WHERE ma.manifestation_id = ?1
                 ORDER BY ma.created_at DESC
                 LIMIT 1",
                params![manifestation_id],
                Self::row_to_summary,
            )
            .optional()?;
        Ok(summary)
    }

    /// Look up the linguistic annotation run for a canonical work, preferring `preferred_mid` if annotated.
    pub fn get_for_work(
        &self,
        work_id: &str,
        preferred_mid: Option<&str>,
    ) -> CoreResult<Option<AnnotationSummary>> {
        if let Some(mid) = preferred_mid
            && let Some(found) = self.get_for_manifestation(mid)?
        {
            return Ok(Some(found));
        }
        let conn = self
            .pool
            .get()
            .map_err(|e| CoreError::Integrity(format!("annotations pool get failed: {e}")))?;
        let summary = conn
            .query_row(
                "SELECT ma.manifestation_id, ma.work_id, ma.run_id,
                        ar.tool, ar.tool_version, ar.model_name, ar.model_version,
                        ar.pipeline_components, ma.token_count, ma.sentence_count,
                        ma.entity_count, ma.parquet_bytes, ma.tokens_blob_sha256, ma.created_at
                 FROM manifestation_annotations ma
                 JOIN annotation_runs ar ON ar.run_id = ma.run_id
                 WHERE ma.work_id = ?1
                 ORDER BY ma.token_count DESC, ma.created_at DESC
                 LIMIT 1",
                params![work_id],
                Self::row_to_summary,
            )
            .optional()?;
        Ok(summary)
    }

    /// Resolve and validate the content-addressed Parquet file path for an annotation summary.
    pub fn parquet_path(&self, summary: &AnnotationSummary) -> CoreResult<PathBuf> {
        let sha = &summary.tokens_blob_sha256;
        if sha.len() != 64 || !sha.bytes().all(|b| b.is_ascii_hexdigit()) {
            return Err(CoreError::Integrity(format!(
                "invalid tokens_blob_sha256 `{sha}`"
            )));
        }
        let sharded = self
            .root_dir
            .join("blobs")
            .join(&sha[..2])
            .join(format!("{sha}.parquet"));
        if sharded.exists() {
            return Ok(sharded);
        }
        let flat = self.root_dir.join("blobs").join(format!("{sha}.parquet"));
        if flat.exists() {
            return Ok(flat);
        }
        Err(CoreError::NotFound(format!(
            "annotation Parquet blob `{sha}` missing on disk"
        )))
    }

    /// Read raw Apache Parquet bytes for an annotation summary.
    pub fn read_parquet_bytes(&self, summary: &AnnotationSummary) -> CoreResult<Vec<u8>> {
        let path = self.parquet_path(summary)?;
        Ok(fs::read(path)?)
    }

    /// Export token annotations in standard Universal Dependencies CoNLL-U format.
    pub fn export_conllu(
        &self,
        summary: &AnnotationSummary,
        division_filter: Option<&str>,
        segment_idx_filter: Option<i32>,
    ) -> CoreResult<String> {
        let path = self.parquet_path(summary)?;
        let file = File::open(&path)?;
        let reader = ParquetRecordBatchReaderBuilder::try_new(file)
            .map_err(|e| CoreError::Integrity(format!("parquet open failed: {e}")))?
            .with_batch_size(8192)
            .build()
            .map_err(|e| CoreError::Integrity(format!("parquet build failed: {e}")))?;

        let mut out = String::with_capacity(
            (summary.token_count as usize)
                .saturating_mul(48)
                .min(8_388_608),
        );
        let _ = writeln!(out, "# newdoc id = {}", summary.manifestation_id);
        let _ = writeln!(out, "# work_id = {}", summary.work_id);
        let _ = writeln!(
            out,
            "# generator = {} {} ({} {})",
            summary.tool, summary.tool_version, summary.model_name, summary.model_version
        );
        let _ = writeln!(out, "# run_id = {}", summary.run_id);

        let mut current_sent: Option<(u32, i32, String)> = None;
        let mut last_seg_idx: Option<i32> = None;
        let mut buf: Vec<PendingTok> = Vec::with_capacity(64);

        for batch_res in reader {
            let batch = batch_res
                .map_err(|e| CoreError::Integrity(format!("parquet batch read failed: {e}")))?;
            let n = batch.num_rows();
            if n == 0 {
                continue;
            }

            let seg_col = col_i32(&batch, "segment_idx")?;
            let div_col = StrCol::from_array(col_any(&batch, "division")?, "division")?;
            let sent_col = col_u32(&batch, "sent_id")?;
            let sent_tok_col = col_u16(&batch, "sent_tok_id")?;
            let cstart_col = col_u32(&batch, "char_start")?;
            let cend_col = col_u32(&batch, "char_end")?;
            let text_col = StrCol::from_array(col_any(&batch, "text")?, "text")?;
            let space_col = col_bool(&batch, "space_after")?;
            let lemma_col = StrCol::from_array(col_any(&batch, "lemma")?, "lemma")?;
            let pos_col = StrCol::from_array(col_any(&batch, "pos")?, "pos")?;
            let tag_col = StrCol::from_array(col_any(&batch, "tag")?, "tag")?;
            let morph_col = StrCol::from_array(col_any(&batch, "morph")?, "morph")?;
            let head_col = col_i32(&batch, "head_offset")?;
            let dep_col = StrCol::from_array(col_any(&batch, "dep")?, "dep")?;
            let iob_col = StrCol::from_array(col_any(&batch, "ent_iob")?, "ent_iob")?;
            let etype_col = StrCol::from_array(col_any(&batch, "ent_type")?, "ent_type")?;

            for i in 0..n {
                let seg_idx = seg_col.value(i);
                if let Some(want_seg) = segment_idx_filter
                    && seg_idx != want_seg
                {
                    continue;
                }
                let division = div_col.value(i);
                if let Some(want_div) = division_filter
                    && !division.eq_ignore_ascii_case(want_div)
                {
                    continue;
                }

                let sent_id = sent_col.value(i);
                if let Some((cur_sid, cur_seg, ref cur_div)) = current_sent
                    && cur_sid != sent_id
                {
                    flush_conllu_sentence(
                        &mut out,
                        cur_sid,
                        cur_seg,
                        cur_div,
                        &mut last_seg_idx,
                        &mut buf,
                    );
                    current_sent = Some((sent_id, seg_idx, division.to_string()));
                } else if current_sent.is_none() {
                    current_sent = Some((sent_id, seg_idx, division.to_string()));
                }

                buf.push(PendingTok {
                    orig_sent_tok_id: sent_tok_col.value(i),
                    head_offset: head_col.value(i),
                    char_start: cstart_col.value(i),
                    char_end: cend_col.value(i),
                    text: text_col.value(i).to_string(),
                    space_after: space_col.value(i),
                    lemma: lemma_col.value(i).to_string(),
                    pos: pos_col.value(i).to_string(),
                    tag: tag_col.value(i).to_string(),
                    morph: morph_col.value(i).to_string(),
                    dep: dep_col.value(i).to_string(),
                    ent_iob: iob_col.value(i).to_string(),
                    ent_type: etype_col.value(i).to_string(),
                });
            }
        }

        if let Some((cur_sid, cur_seg, cur_div)) = current_sent {
            flush_conllu_sentence(
                &mut out,
                cur_sid,
                cur_seg,
                &cur_div,
                &mut last_seg_idx,
                &mut buf,
            );
        }

        Ok(out)
    }

    /// Export token annotations as structured JSON rows (supports optional segment/division filters and pagination).
    pub fn export_tokens(
        &self,
        summary: &AnnotationSummary,
        division_filter: Option<&str>,
        segment_idx_filter: Option<i32>,
        offset: usize,
        limit: Option<usize>,
    ) -> CoreResult<Vec<TokenAnnotation>> {
        let path = self.parquet_path(summary)?;
        let file = File::open(&path)?;
        let reader = ParquetRecordBatchReaderBuilder::try_new(file)
            .map_err(|e| CoreError::Integrity(format!("parquet open failed: {e}")))?
            .with_batch_size(8192)
            .build()
            .map_err(|e| CoreError::Integrity(format!("parquet build failed: {e}")))?;

        let cap = limit
            .unwrap_or(summary.token_count.max(0) as usize)
            .min(100_000);
        let mut out = Vec::with_capacity(cap);
        let mut seen: usize = 0;

        'batches: for batch_res in reader {
            let batch = batch_res
                .map_err(|e| CoreError::Integrity(format!("parquet batch read failed: {e}")))?;
            let n = batch.num_rows();
            if n == 0 {
                continue;
            }

            let seg_col = col_i32(&batch, "segment_idx")?;
            let div_col = StrCol::from_array(col_any(&batch, "division")?, "division")?;
            let sent_col = col_u32(&batch, "sent_id")?;
            let tok_col = col_u32(&batch, "tok_id")?;
            let sent_tok_col = col_u16(&batch, "sent_tok_id")?;
            let cstart_col = col_u32(&batch, "char_start")?;
            let cend_col = col_u32(&batch, "char_end")?;
            let text_col = StrCol::from_array(col_any(&batch, "text")?, "text")?;
            let space_col = col_bool(&batch, "space_after")?;
            let lemma_col = StrCol::from_array(col_any(&batch, "lemma")?, "lemma")?;
            let pos_col = StrCol::from_array(col_any(&batch, "pos")?, "pos")?;
            let tag_col = StrCol::from_array(col_any(&batch, "tag")?, "tag")?;
            let morph_col = StrCol::from_array(col_any(&batch, "morph")?, "morph")?;
            let head_col = col_i32(&batch, "head_offset")?;
            let dep_col = StrCol::from_array(col_any(&batch, "dep")?, "dep")?;
            let iob_col = StrCol::from_array(col_any(&batch, "ent_iob")?, "ent_iob")?;
            let etype_col = StrCol::from_array(col_any(&batch, "ent_type")?, "ent_type")?;
            let stop_col = col_bool(&batch, "is_stop")?;
            let alpha_col = col_bool(&batch, "is_alpha")?;
            let punct_col = col_bool(&batch, "is_punct")?;

            for i in 0..n {
                let seg_idx = seg_col.value(i);
                if let Some(want_seg) = segment_idx_filter
                    && seg_idx != want_seg
                {
                    continue;
                }
                let division = div_col.value(i);
                if let Some(want_div) = division_filter
                    && !division.eq_ignore_ascii_case(want_div)
                {
                    continue;
                }

                if seen < offset {
                    seen += 1;
                    continue;
                }
                seen += 1;

                out.push(TokenAnnotation {
                    segment_idx: seg_idx,
                    division: division.to_string(),
                    sent_id: sent_col.value(i),
                    tok_id: tok_col.value(i),
                    sent_tok_id: sent_tok_col.value(i),
                    char_start: cstart_col.value(i),
                    char_end: cend_col.value(i),
                    text: text_col.value(i).to_string(),
                    space_after: space_col.value(i),
                    lemma: lemma_col.value(i).to_string(),
                    pos: pos_col.value(i).to_string(),
                    tag: tag_col.value(i).to_string(),
                    morph: morph_col.value(i).to_string(),
                    head_offset: head_col.value(i),
                    dep: dep_col.value(i).to_string(),
                    ent_iob: iob_col.value(i).to_string(),
                    ent_type: etype_col.value(i).to_string(),
                    is_stop: stop_col.value(i),
                    is_alpha: alpha_col.value(i),
                    is_punct: punct_col.value(i),
                });

                if let Some(lim) = limit
                    && out.len() >= lim
                {
                    break 'batches;
                }
            }
        }

        Ok(out)
    }

    /// Reconstruct contiguous Named Entity spans from BIO-tagged Parquet token rows.
    pub fn export_entities(
        &self,
        summary: &AnnotationSummary,
        division_filter: Option<&str>,
        segment_idx_filter: Option<i32>,
        label_filter: Option<&str>,
    ) -> CoreResult<Vec<EntitySpan>> {
        let path = self.parquet_path(summary)?;
        let file = File::open(&path)?;
        let reader = ParquetRecordBatchReaderBuilder::try_new(file)
            .map_err(|e| CoreError::Integrity(format!("parquet open failed: {e}")))?
            .with_batch_size(8192)
            .build()
            .map_err(|e| CoreError::Integrity(format!("parquet build failed: {e}")))?;

        let mut out: Vec<EntitySpan> =
            Vec::with_capacity((summary.entity_count.max(0) as usize).min(65536));
        let mut active: Option<(EntitySpan, bool)> = None;

        let push_active = |active: &mut Option<(EntitySpan, bool)>, out: &mut Vec<EntitySpan>| {
            if let Some((mut span, _)) = active.take() {
                span.text = span.text.trim().to_string();
                if !span.text.is_empty()
                    && label_filter.is_none_or(|lbl| span.label.eq_ignore_ascii_case(lbl))
                {
                    out.push(span);
                }
            }
        };

        for batch_res in reader {
            let batch = batch_res
                .map_err(|e| CoreError::Integrity(format!("parquet batch read failed: {e}")))?;
            let n = batch.num_rows();
            if n == 0 {
                continue;
            }

            let seg_col = col_i32(&batch, "segment_idx")?;
            let div_col = StrCol::from_array(col_any(&batch, "division")?, "division")?;
            let sent_col = col_u32(&batch, "sent_id")?;
            let tok_col = col_u32(&batch, "tok_id")?;
            let cstart_col = col_u32(&batch, "char_start")?;
            let cend_col = col_u32(&batch, "char_end")?;
            let text_col = StrCol::from_array(col_any(&batch, "text")?, "text")?;
            let space_col = col_bool(&batch, "space_after")?;
            let iob_col = StrCol::from_array(col_any(&batch, "ent_iob")?, "ent_iob")?;
            let etype_col = StrCol::from_array(col_any(&batch, "ent_type")?, "ent_type")?;

            for i in 0..n {
                let seg_idx = seg_col.value(i);
                if let Some(want_seg) = segment_idx_filter
                    && seg_idx != want_seg
                {
                    push_active(&mut active, &mut out);
                    continue;
                }
                let division = div_col.value(i);
                if let Some(want_div) = division_filter
                    && !division.eq_ignore_ascii_case(want_div)
                {
                    push_active(&mut active, &mut out);
                    continue;
                }

                let iob = iob_col.value(i);
                let etype = etype_col.value(i);
                let tok_id = tok_col.value(i);
                let sent_id = sent_col.value(i);
                let cstart = cstart_col.value(i);
                let cend = cend_col.value(i);
                let text = text_col.value(i);
                let space_after = space_col.value(i);

                match iob {
                    "B" if !etype.is_empty() => {
                        push_active(&mut active, &mut out);
                        active = Some((
                            EntitySpan {
                                text: text.to_string(),
                                label: etype.to_string(),
                                segment_idx: seg_idx,
                                division: division.to_string(),
                                sent_id,
                                tok_start: tok_id,
                                tok_end: tok_id + 1,
                                char_start: cstart,
                                char_end: cend,
                            },
                            space_after,
                        ));
                    }
                    "I" if !etype.is_empty() => {
                        if let Some((ref mut span, ref mut prev_space)) = active
                            && span.label == etype
                            && span.segment_idx == seg_idx
                            && span.sent_id == sent_id
                        {
                            if *prev_space {
                                span.text.push(' ');
                            }
                            span.text.push_str(text);
                            span.tok_end = tok_id + 1;
                            span.char_end = cend;
                            *prev_space = space_after;
                        } else {
                            push_active(&mut active, &mut out);
                            active = Some((
                                EntitySpan {
                                    text: text.to_string(),
                                    label: etype.to_string(),
                                    segment_idx: seg_idx,
                                    division: division.to_string(),
                                    sent_id,
                                    tok_start: tok_id,
                                    tok_end: tok_id + 1,
                                    char_start: cstart,
                                    char_end: cend,
                                },
                                space_after,
                            ));
                        }
                    }
                    _ => {
                        push_active(&mut active, &mut out);
                    }
                }
            }
        }
        push_active(&mut active, &mut out);

        Ok(out)
    }
}

fn col_any<'a>(batch: &'a arrow::array::RecordBatch, name: &str) -> CoreResult<&'a dyn Array> {
    batch
        .column_by_name(name)
        .map(|c| c.as_ref())
        .ok_or_else(|| CoreError::Integrity(format!("missing parquet column `{name}`")))
}

fn col_i32<'a>(batch: &'a arrow::array::RecordBatch, name: &str) -> CoreResult<&'a Int32Array> {
    col_any(batch, name)?
        .as_any()
        .downcast_ref::<Int32Array>()
        .ok_or_else(|| CoreError::Integrity(format!("column `{name}` not Int32")))
}

fn col_u32<'a>(batch: &'a arrow::array::RecordBatch, name: &str) -> CoreResult<&'a UInt32Array> {
    col_any(batch, name)?
        .as_any()
        .downcast_ref::<UInt32Array>()
        .ok_or_else(|| CoreError::Integrity(format!("column `{name}` not UInt32")))
}

fn col_u16<'a>(batch: &'a arrow::array::RecordBatch, name: &str) -> CoreResult<&'a UInt16Array> {
    col_any(batch, name)?
        .as_any()
        .downcast_ref::<UInt16Array>()
        .ok_or_else(|| CoreError::Integrity(format!("column `{name}` not UInt16")))
}

fn col_bool<'a>(batch: &'a arrow::array::RecordBatch, name: &str) -> CoreResult<&'a BooleanArray> {
    col_any(batch, name)?
        .as_any()
        .downcast_ref::<BooleanArray>()
        .ok_or_else(|| CoreError::Integrity(format!("column `{name}` not Boolean")))
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use arrow::array::{
        BooleanArray, Int32Array, RecordBatch, StringArray, UInt16Array, UInt32Array,
    };
    use arrow::datatypes::{DataType, Field, Schema};
    use parquet::arrow::ArrowWriter;
    use rusqlite::Connection;

    use super::*;

    #[test]
    fn conllu_and_entities_roundtrip_from_parquet() {
        let tmp = tempfile::tempdir().unwrap();
        let ann_dir = tmp.path().join("annotations");
        let sha = "a".repeat(64);
        let blob_dir = ann_dir.join("blobs").join(&sha[..2]);
        fs::create_dir_all(&blob_dir).unwrap();

        let schema = Arc::new(Schema::new(vec![
            Field::new("segment_idx", DataType::Int32, false),
            Field::new("division", DataType::Utf8, false),
            Field::new("sent_id", DataType::UInt32, false),
            Field::new("tok_id", DataType::UInt32, false),
            Field::new("sent_tok_id", DataType::UInt16, false),
            Field::new("char_start", DataType::UInt32, false),
            Field::new("char_end", DataType::UInt32, false),
            Field::new("text", DataType::Utf8, false),
            Field::new("space_after", DataType::Boolean, false),
            Field::new("lemma", DataType::Utf8, false),
            Field::new("pos", DataType::Utf8, false),
            Field::new("tag", DataType::Utf8, false),
            Field::new("morph", DataType::Utf8, false),
            Field::new("head_offset", DataType::Int32, false),
            Field::new("dep", DataType::Utf8, false),
            Field::new("ent_iob", DataType::Utf8, false),
            Field::new("ent_type", DataType::Utf8, false),
            Field::new("is_stop", DataType::Boolean, false),
            Field::new("is_alpha", DataType::Boolean, false),
            Field::new("is_punct", DataType::Boolean, false),
        ]));

        // Sentence: "Jane Austen wrote." with an embedded SPACE token that CoNLL-U should skip cleanly
        let batch = RecordBatch::try_new(
            schema.clone(),
            vec![
                Arc::new(Int32Array::from(vec![1, 1, 1, 1, 1])),
                Arc::new(StringArray::from(vec![
                    "bodymatter",
                    "bodymatter",
                    "bodymatter",
                    "bodymatter",
                    "bodymatter",
                ])),
                Arc::new(UInt32Array::from(vec![0, 0, 0, 0, 0])),
                Arc::new(UInt32Array::from(vec![0, 1, 2, 3, 4])),
                Arc::new(UInt16Array::from(vec![1, 2, 3, 4, 5])),
                Arc::new(UInt32Array::from(vec![0, 5, 11, 12, 17])),
                Arc::new(UInt32Array::from(vec![4, 11, 12, 17, 18])),
                Arc::new(StringArray::from(vec![
                    "Jane", "Austen", "\n", "wrote", ".",
                ])),
                Arc::new(BooleanArray::from(vec![true, true, false, false, false])),
                Arc::new(StringArray::from(vec![
                    "Jane", "Austen", "\n", "write", ".",
                ])),
                Arc::new(StringArray::from(vec![
                    "PROPN", "PROPN", "SPACE", "VERB", "PUNCT",
                ])),
                Arc::new(StringArray::from(vec!["NNP", "NNP", "_SP", "VBD", "."])),
                Arc::new(StringArray::from(vec![
                    "Number=Sing",
                    "Number=Sing",
                    "",
                    "Tense=Past|VerbForm=Fin",
                    "PunctType=Peri",
                ])),
                // Jane(1)->Austen(2) (+1), Austen(2)->wrote(4) (+2), SPACE(3)->Austen (-1), wrote(4)->ROOT (0), .(5)->wrote(4) (-1)
                Arc::new(Int32Array::from(vec![1, 2, -1, 0, -1])),
                Arc::new(StringArray::from(vec![
                    "compound", "nsubj", "dep", "ROOT", "punct",
                ])),
                Arc::new(StringArray::from(vec!["B", "I", "O", "O", "O"])),
                Arc::new(StringArray::from(vec!["PERSON", "PERSON", "", "", ""])),
                Arc::new(BooleanArray::from(vec![false, false, false, false, false])),
                Arc::new(BooleanArray::from(vec![true, true, false, true, false])),
                Arc::new(BooleanArray::from(vec![false, false, false, false, true])),
            ],
        )
        .unwrap();

        let pq_path = blob_dir.join(format!("{sha}.parquet"));
        let mut writer =
            ArrowWriter::try_new(File::create(&pq_path).unwrap(), schema, None).unwrap();
        writer.write(&batch).unwrap();
        writer.close().unwrap();

        let db_path = ann_dir.join("annotations.sqlite");
        let conn = Connection::open(&db_path).unwrap();
        conn.execute_batch(
            "CREATE TABLE annotation_runs (
                run_id TEXT PRIMARY KEY,
                tool TEXT NOT NULL,
                tool_version TEXT NOT NULL,
                model_name TEXT NOT NULL,
                model_version TEXT NOT NULL,
                pipeline_components TEXT NOT NULL,
                schema_version INTEGER NOT NULL DEFAULT 1,
                created_at TEXT NOT NULL
            );
            CREATE TABLE manifestation_annotations (
                manifestation_id TEXT NOT NULL,
                work_id TEXT NOT NULL,
                run_id TEXT NOT NULL,
                source_plain_text_sha256 TEXT NOT NULL,
                tokens_blob_sha256 TEXT NOT NULL,
                token_count INTEGER NOT NULL,
                sentence_count INTEGER NOT NULL,
                entity_count INTEGER NOT NULL,
                parquet_bytes INTEGER NOT NULL,
                created_at TEXT NOT NULL,
                PRIMARY KEY (manifestation_id, run_id)
            );",
        )
        .unwrap();
        conn.execute(
            "INSERT INTO annotation_runs VALUES ('r1','spacy','3.8.20','en_core_web_lg','3.8.0','[\"tok2vec\",\"ner\"]',1,'2026-12-19')",
            [],
        )
        .unwrap();
        conn.execute(
            "INSERT INTO manifestation_annotations VALUES ('pg:1342','w:Q170583','r1','00',?1,5,1,1,1000,'2026-12-19')",
            params![sha],
        )
        .unwrap();
        drop(conn);

        let store = AnnotationStore::open_optional(tmp.path())
            .unwrap()
            .expect("should open annotations store");
        let summary = store
            .get_for_work("w:Q170583", Some("pg:1342"))
            .unwrap()
            .expect("should find summary");
        assert_eq!(summary.manifestation_id, "pg:1342");

        let conllu = store
            .export_conllu(&summary, Some("bodymatter"), None)
            .unwrap();
        assert!(conllu.contains("# text = Jane Austen wrote."));
        // After skipping SPACE (orig 3), `wrote` becomes ID 3 (HEAD 0), `Austen` (ID 2) points to HEAD 3, `.` (ID 4) points to HEAD 3
        assert!(conllu.contains("1\tJane\tJane\tPROPN\tNNP\tNumber=Sing\t2\tcompound\t_\tNER=B-PERSON|StartChar=0|EndChar=4"));
        assert!(conllu.contains("2\tAusten\tAusten\tPROPN\tNNP\tNumber=Sing\t3\tnsubj\t_\tNER=I-PERSON|StartChar=5|EndChar=11"));
        assert!(conllu.contains("3\twrote\twrite\tVERB\tVBD\tTense=Past|VerbForm=Fin\t0\troot\t_\tSpaceAfter=No|StartChar=12|EndChar=17"));
        assert!(conllu.contains(
            "4\t.\t.\tPUNCT\t.\tPunctType=Peri\t3\tpunct\t_\tSpaceAfter=No|StartChar=17|EndChar=18"
        ));

        let entities = store
            .export_entities(&summary, Some("bodymatter"), None, Some("PERSON"))
            .unwrap();
        assert_eq!(entities.len(), 1);
        assert_eq!(entities[0].text, "Jane Austen");
        assert_eq!(entities[0].char_start, 0);
        assert_eq!(entities[0].char_end, 11);
    }
}
