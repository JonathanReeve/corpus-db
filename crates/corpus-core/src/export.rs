use std::fs::File;
use std::path::Path;
use std::sync::Arc;

use arrow::array::{BooleanArray, Int32Array, Int64Array, StringArray};
use arrow::datatypes::{DataType, Field, Schema};
use arrow::record_batch::RecordBatch;
use parquet::arrow::ArrowWriter;
use parquet::basic::{Compression, ZstdLevel};
use parquet::file::properties::WriterProperties;

use crate::error::{CoreError, CoreResult};
use crate::sqlite::SqliteIndex;

fn writer_props() -> CoreResult<WriterProperties> {
    let level = ZstdLevel::try_new(3).map_err(|e| CoreError::Parquet(e.to_string()))?;
    Ok(WriterProperties::builder()
        .set_compression(Compression::ZSTD(level))
        .build())
}

/// Export all Works in the snapshot to `exports/works.parquet`.
pub fn export_works_parquet(index: &SqliteIndex, out_path: &Path) -> CoreResult<usize> {
    if let Some(parent) = out_path.parent() {
        std::fs::create_dir_all(parent)?;
    }

    let works = index.all_works()?;
    let schema = Arc::new(Schema::new(vec![
        Field::new("work_id", DataType::Utf8, false),
        Field::new("title", DataType::Utf8, false),
        Field::new("original_pub_year", DataType::Int32, true),
        Field::new("primary_language", DataType::Utf8, true),
        Field::new("wikidata_qid", DataType::Utf8, true),
        Field::new("openlibrary_key", DataType::Utf8, true),
        Field::new("viaf_id", DataType::Utf8, true),
        Field::new("best_manifestation_id", DataType::Utf8, true),
        Field::new("best_quality_rank", DataType::Int32, false),
        Field::new("total_downloads", DataType::Int64, false),
        Field::new("authors", DataType::Utf8, false),
        Field::new("lcc", DataType::Utf8, false),
        Field::new("lcsh", DataType::Utf8, false),
        Field::new("genres", DataType::Utf8, false),
        Field::new("settings", DataType::Utf8, false),
    ]));

    let work_ids: Vec<&str> = works.iter().map(|w| w.work_id.as_str()).collect();
    let titles: Vec<&str> = works.iter().map(|w| w.title.as_str()).collect();
    let pub_years: Vec<Option<i32>> = works.iter().map(|w| w.original_pub_year).collect();
    let langs: Vec<Option<&str>> = works
        .iter()
        .map(|w| w.primary_language.as_deref())
        .collect();
    let qids: Vec<Option<&str>> = works.iter().map(|w| w.wikidata_qid.as_deref()).collect();
    let ols: Vec<Option<&str>> = works.iter().map(|w| w.openlibrary_key.as_deref()).collect();
    let viafs: Vec<Option<&str>> = works.iter().map(|w| w.viaf_id.as_deref()).collect();
    let best_ids: Vec<Option<&str>> = works
        .iter()
        .map(|w| w.best_manifestation_id.as_deref())
        .collect();
    let best_ranks: Vec<i32> = works.iter().map(|w| w.best_quality_rank).collect();
    let downloads: Vec<i64> = works.iter().map(|w| w.total_downloads).collect();

    let authors: Vec<String> = works
        .iter()
        .map(|w| {
            w.agents
                .iter()
                .map(|a| a.agent.name.as_str())
                .collect::<Vec<_>>()
                .join("; ")
        })
        .collect();
    let lccs: Vec<String> = works
        .iter()
        .map(|w| join_scheme(&w.subjects, "lcc"))
        .collect();
    let lcshs: Vec<String> = works
        .iter()
        .map(|w| join_scheme(&w.subjects, "lcsh"))
        .collect();
    let genres: Vec<String> = works
        .iter()
        .map(|w| join_scheme(&w.subjects, "genre"))
        .collect();
    let settings: Vec<String> = works
        .iter()
        .map(|w| join_scheme(&w.subjects, "setting"))
        .collect();

    let batch = RecordBatch::try_new(
        schema.clone(),
        vec![
            Arc::new(StringArray::from(work_ids)),
            Arc::new(StringArray::from(titles)),
            Arc::new(Int32Array::from(pub_years)),
            Arc::new(StringArray::from(langs)),
            Arc::new(StringArray::from(qids)),
            Arc::new(StringArray::from(ols)),
            Arc::new(StringArray::from(viafs)),
            Arc::new(StringArray::from(best_ids)),
            Arc::new(Int32Array::from(best_ranks)),
            Arc::new(Int64Array::from(downloads)),
            Arc::new(StringArray::from(
                authors.iter().map(String::as_str).collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                lccs.iter().map(String::as_str).collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                lcshs.iter().map(String::as_str).collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                genres.iter().map(String::as_str).collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                settings.iter().map(String::as_str).collect::<Vec<_>>(),
            )),
        ],
    )
    .map_err(|e| CoreError::Parquet(e.to_string()))?;

    let file = File::create(out_path)?;
    let mut writer = ArrowWriter::try_new(file, schema, Some(writer_props()?))
        .map_err(|e| CoreError::Parquet(e.to_string()))?;
    writer
        .write(&batch)
        .map_err(|e| CoreError::Parquet(e.to_string()))?;
    writer
        .close()
        .map_err(|e| CoreError::Parquet(e.to_string()))?;

    Ok(works.len())
}

/// Export all Manifestations in the snapshot to `exports/manifestations.parquet`.
pub fn export_manifestations_parquet(index: &SqliteIndex, out_path: &Path) -> CoreResult<usize> {
    if let Some(parent) = out_path.parent() {
        std::fs::create_dir_all(parent)?;
    }

    let manifs = index.all_manifestations()?;
    let schema = Arc::new(Schema::new(vec![
        Field::new("manifestation_id", DataType::Utf8, false),
        Field::new("work_id", DataType::Utf8, false),
        Field::new("expression_id", DataType::Utf8, false),
        Field::new("source_id", DataType::Utf8, false),
        Field::new("source_record_id", DataType::Utf8, false),
        Field::new("title", DataType::Utf8, false),
        Field::new("language", DataType::Utf8, false),
        Field::new("license_spdx", DataType::Utf8, false),
        Field::new("license_category", DataType::Utf8, false),
        Field::new("us_public_domain", DataType::Boolean, false),
        Field::new("markup_format", DataType::Utf8, false),
        Field::new("quality_tier", DataType::Utf8, false),
        Field::new("quality_rank", DataType::Int32, false),
        Field::new("word_count", DataType::Int64, false),
        Field::new("char_count", DataType::Int64, false),
        Field::new("chapter_count", DataType::Int64, false),
        Field::new("has_verse", DataType::Boolean, false),
        Field::new("has_drama", DataType::Boolean, false),
        Field::new("has_paratext", DataType::Boolean, false),
        Field::new("downloads", DataType::Int64, false),
    ]));

    let batch = RecordBatch::try_new(
        schema.clone(),
        vec![
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.manifestation_id.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.work_id.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.expression_id.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.source_id.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.source_record_id.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs.iter().map(|m| m.title.as_str()).collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.language.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.license_spdx.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.license_category.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(BooleanArray::from(
                manifs
                    .iter()
                    .map(|m| m.us_public_domain)
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.markup_format.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(StringArray::from(
                manifs
                    .iter()
                    .map(|m| m.quality_tier.as_str())
                    .collect::<Vec<_>>(),
            )),
            Arc::new(Int32Array::from(
                manifs.iter().map(|m| m.quality_rank).collect::<Vec<_>>(),
            )),
            Arc::new(Int64Array::from(
                manifs.iter().map(|m| m.word_count).collect::<Vec<_>>(),
            )),
            Arc::new(Int64Array::from(
                manifs.iter().map(|m| m.char_count).collect::<Vec<_>>(),
            )),
            Arc::new(Int64Array::from(
                manifs.iter().map(|m| m.chapter_count).collect::<Vec<_>>(),
            )),
            Arc::new(BooleanArray::from(
                manifs.iter().map(|m| m.has_verse).collect::<Vec<_>>(),
            )),
            Arc::new(BooleanArray::from(
                manifs.iter().map(|m| m.has_drama).collect::<Vec<_>>(),
            )),
            Arc::new(BooleanArray::from(
                manifs.iter().map(|m| m.has_paratext).collect::<Vec<_>>(),
            )),
            Arc::new(Int64Array::from(
                manifs.iter().map(|m| m.downloads).collect::<Vec<_>>(),
            )),
        ],
    )
    .map_err(|e| CoreError::Parquet(e.to_string()))?;

    let file = File::create(out_path)?;
    let mut writer = ArrowWriter::try_new(file, schema, Some(writer_props()?))
        .map_err(|e| CoreError::Parquet(e.to_string()))?;
    writer
        .write(&batch)
        .map_err(|e| CoreError::Parquet(e.to_string()))?;
    writer
        .close()
        .map_err(|e| CoreError::Parquet(e.to_string()))?;

    Ok(manifs.len())
}

fn join_scheme(subjects: &[crate::model::Subject], scheme: &str) -> String {
    subjects
        .iter()
        .filter(|s| s.scheme == scheme)
        .map(|s| s.value.as_str())
        .collect::<Vec<_>>()
        .join("; ")
}
