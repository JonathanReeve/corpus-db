use std::path::Path;

use base64::Engine as _;
use r2d2::Pool;
use r2d2_sqlite::SqliteConnectionManager;
use rusqlite::{OpenFlags, OptionalExtension, params, types::Value};

use crate::error::{CoreError, CoreResult};
use crate::model::{
    Agent, CorpusCharts, EnrichmentCoverage, Expression, FacetBucket, LabeledCount,
    LicenseCategory, Manifestation, ManifestationBlobs, ManifestationDetail, MarkupFormat, Page,
    QualityTier, SearchHit, SegmentDivision, SegmentKind, SegmentSummary, SnapshotStats, Subject,
    Work, WorkAgent, WorkDetail, WorkMetric, WorksFilter,
};

pub const CORPUS_INDEX_SCHEMA: &str = include_str!("../../../migrations/corpus_index.sql");

/// Pooled SQLite + FTS5 index wrapper.
/// When a compact companion `meta.sqlite` (all tables except `texts_fts`) sits alongside
/// `index.sqlite`, read-only metadata queries run against `meta_pool` so they stay warm in the
/// OS page cache without seeking across a multi-gigabyte FTS5 index on HDD-tier block storage.
#[derive(Clone)]
pub struct SqliteIndex {
    pool: Pool<SqliteConnectionManager>,
    meta_pool: Pool<SqliteConnectionManager>,
}

/// Lightweight record loaded once at startup to power fast in-memory WEMI Work alignment.
#[derive(Debug, Clone)]
pub struct WorkAlignmentSeed {
    pub work_id: String,
    pub title: String,
    pub wikidata_qid: Option<String>,
    pub primary_language: Option<String>,
    pub creator_names: Vec<String>,
    pub best_quality_rank: i32,
    pub total_downloads: i64,
}

/// Lightweight MinHash record for content-based LSH deduplication across editions.
#[derive(Debug, Clone)]
pub struct MinhashSeed {
    pub work_id: String,
    pub language: String,
    pub word_count: i64,
    pub minhash_hex: String,
}

impl SqliteIndex {
    /// Create or open a writable SQLite index for offline snapshot building.
    pub fn create(path: &Path) -> CoreResult<Self> {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        let manager = SqliteConnectionManager::file(path).with_init(|conn| {
            conn.execute_batch(
                "PRAGMA foreign_keys = ON;
                 PRAGMA synchronous = OFF;
                 PRAGMA journal_mode = MEMORY;
                 PRAGMA temp_store = MEMORY;",
            )
        });
        let pool = Pool::builder().max_size(4).build(manager)?;
        {
            let conn = pool.get()?;
            conn.execute_batch(CORPUS_INDEX_SCHEMA)?;
        }
        let meta_pool = pool.clone();
        Ok(Self { pool, meta_pool })
    }

    /// Open an existing snapshot SQLite file in safe read-write mode for incremental ingestion.
    pub fn open_read_write(path: &Path) -> CoreResult<Self> {
        if !path.exists() {
            return Err(CoreError::NotFound(format!(
                "sqlite index not found at {}",
                path.display()
            )));
        }
        let manager = SqliteConnectionManager::file(path).with_init(|conn| {
            conn.execute_batch(
                "PRAGMA foreign_keys = ON;
                 PRAGMA busy_timeout = 10000;
                 PRAGMA synchronous = NORMAL;",
            )
        });
        let pool = Pool::builder().max_size(4).build(manager)?;
        let _ = pool.get()?;
        let meta_pool = pool.clone();
        Ok(Self { pool, meta_pool })
    }

    /// Finalize a freshly built snapshot index for immutable read-only serving.
    pub fn finalize(&self) -> CoreResult<()> {
        let conn = self.pool.get()?;
        conn.execute_batch(
            "INSERT INTO texts_fts(texts_fts) VALUES('optimize');
             ANALYZE;
             PRAGMA journal_mode = DELETE;
             PRAGMA synchronous = FULL;",
        )?;
        Ok(())
    }

    /// Open an immutable snapshot index in strictly read-only pooled mode.
    /// Automatically uses a compact companion `meta.sqlite` alongside `index.sqlite` if present.
    pub fn open_read_only(path: &Path) -> CoreResult<Self> {
        if !path.exists() {
            return Err(CoreError::NotFound(format!(
                "index.sqlite not found at {}",
                path.display()
            )));
        }
        let flags = OpenFlags::SQLITE_OPEN_READ_ONLY | OpenFlags::SQLITE_OPEN_NO_MUTEX;
        let manager = SqliteConnectionManager::file(path)
            .with_flags(flags)
            .with_init(|conn| conn.execute_batch("PRAGMA query_only = ON;"));
        let pool = Pool::builder().max_size(8).build(manager)?;
        // Verify connectivity eagerly.
        let _ = pool.get()?;

        let meta_path = path.with_file_name("meta.sqlite");
        let meta_pool = if meta_path.exists() {
            let meta_mgr = SqliteConnectionManager::file(&meta_path)
                .with_flags(flags)
                .with_init(|conn| {
                    conn.execute_batch("PRAGMA query_only = ON; PRAGMA cache_size = -16000;")
                });
            let mp = Pool::builder().max_size(16).build(meta_mgr)?;
            let _ = mp.get()?;
            mp
        } else {
            pool.clone()
        };

        Ok(Self { pool, meta_pool })
    }

    pub fn set_meta(&self, key: &str, value: &str) -> CoreResult<()> {
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT OR REPLACE INTO snapshot_meta (key, value) VALUES (?1, ?2)",
            params![key, value],
        )?;
        Ok(())
    }

    pub fn get_meta(&self, key: &str) -> CoreResult<Option<String>> {
        let conn = self.meta_pool.get()?;
        let val = conn
            .query_row(
                "SELECT value FROM snapshot_meta WHERE key = ?1",
                params![key],
                |row| row.get(0),
            )
            .optional()?;
        Ok(val)
    }

    pub fn insert_work(&self, work: &Work) -> CoreResult<()> {
        let mut conn = self.pool.get()?;
        let tx = conn.transaction()?;
        tx.execute(
            "INSERT INTO works (
                work_id, title, sort_title, original_pub_year, wikidata_qid,
                openlibrary_key, viaf_id, primary_language, description,
                best_manifestation_id, best_quality_rank, total_downloads
            ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12)
            ON CONFLICT(work_id) DO UPDATE SET
                title = excluded.title,
                sort_title = excluded.sort_title,
                original_pub_year = COALESCE(works.original_pub_year, excluded.original_pub_year),
                wikidata_qid = COALESCE(works.wikidata_qid, excluded.wikidata_qid),
                openlibrary_key = COALESCE(works.openlibrary_key, excluded.openlibrary_key),
                viaf_id = COALESCE(works.viaf_id, excluded.viaf_id),
                primary_language = COALESCE(excluded.primary_language, works.primary_language),
                description = COALESCE(works.description, excluded.description),
                best_manifestation_id = excluded.best_manifestation_id,
                best_quality_rank = excluded.best_quality_rank,
                total_downloads = excluded.total_downloads",
            params![
                work.work_id,
                work.title,
                work.sort_title,
                work.original_pub_year,
                work.wikidata_qid,
                work.openlibrary_key,
                work.viaf_id,
                work.primary_language,
                work.description,
                work.best_manifestation_id,
                work.best_quality_rank,
                work.total_downloads,
            ],
        )?;

        for wa in &work.agents {
            tx.execute(
                "INSERT INTO agents (
                    agent_id, name, sort_name, birth_year, death_year,
                    wikidata_qid, viaf_id, gender, nationality
                ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)
                ON CONFLICT(agent_id) DO UPDATE SET
                    name = excluded.name,
                    sort_name = excluded.sort_name,
                    birth_year = COALESCE(agents.birth_year, excluded.birth_year),
                    death_year = COALESCE(agents.death_year, excluded.death_year),
                    wikidata_qid = COALESCE(agents.wikidata_qid, excluded.wikidata_qid),
                    viaf_id = COALESCE(agents.viaf_id, excluded.viaf_id),
                    gender = COALESCE(agents.gender, excluded.gender),
                    nationality = COALESCE(agents.nationality, excluded.nationality)",
                params![
                    wa.agent.agent_id,
                    wa.agent.name,
                    wa.agent.sort_name,
                    wa.agent.birth_year,
                    wa.agent.death_year,
                    wa.agent.wikidata_qid,
                    wa.agent.viaf_id,
                    wa.agent.gender,
                    wa.agent.nationality,
                ],
            )?;
            tx.execute(
                "INSERT OR IGNORE INTO work_agents (work_id, agent_id, role) VALUES (?1, ?2, ?3)",
                params![work.work_id, wa.agent.agent_id, wa.role],
            )?;
        }

        for subj in &work.subjects {
            tx.execute(
                "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?1, ?2, ?3)",
                params![work.work_id, subj.scheme, subj.value],
            )?;
        }

        tx.commit()?;
        Ok(())
    }

    pub fn insert_expression(&self, expr: &Expression) -> CoreResult<()> {
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO expressions (
                expression_id, work_id, language, translator, spelling_variant
            ) VALUES (?1, ?2, ?3, ?4, ?5)
            ON CONFLICT(expression_id) DO UPDATE SET
                translator = COALESCE(expressions.translator, excluded.translator),
                spelling_variant = COALESCE(expressions.spelling_variant, excluded.spelling_variant)",
            params![
                expr.expression_id,
                expr.work_id,
                expr.language,
                expr.translator,
                expr.spelling_variant,
            ],
        )?;
        Ok(())
    }

    pub fn insert_manifestation(&self, m: &Manifestation) -> CoreResult<()> {
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO manifestations (
                manifestation_id, expression_id, work_id, source_id, source_record_id,
                source_url, title, language, license_spdx, license_category,
                us_public_domain, rights_statement, markup_format, quality_tier, quality_rank,
                word_count, char_count, chapter_count, has_verse, has_drama, has_paratext,
                minhash_hex, issued_date, downloads,
                raw_blob_sha256, clean_html_blob_sha256, plain_text_blob_sha256,
                segments_blob_sha256, tei_blob_sha256
            ) VALUES (
                ?1, ?2, ?3, ?4, ?5,
                ?6, ?7, ?8, ?9, ?10,
                ?11, ?12, ?13, ?14, ?15,
                ?16, ?17, ?18, ?19, ?20, ?21,
                ?22, ?23, ?24,
                ?25, ?26, ?27,
                ?28, ?29
            )
            ON CONFLICT(manifestation_id) DO UPDATE SET
                title = excluded.title,
                word_count = excluded.word_count,
                char_count = excluded.char_count,
                chapter_count = excluded.chapter_count,
                downloads = excluded.downloads",
            params![
                m.manifestation_id,
                m.expression_id,
                m.work_id,
                m.source_id,
                m.source_record_id,
                m.source_url,
                m.title,
                m.language,
                m.license_spdx,
                m.license_category.as_str(),
                i32::from(m.us_public_domain),
                m.rights_statement,
                m.markup_format.as_str(),
                m.quality_tier.as_str(),
                m.quality_rank,
                m.word_count,
                m.char_count,
                m.chapter_count,
                i32::from(m.has_verse),
                i32::from(m.has_drama),
                i32::from(m.has_paratext),
                m.minhash_hex,
                m.issued_date,
                m.downloads,
                m.blobs.raw_sha256,
                m.blobs.clean_html_sha256,
                m.blobs.plain_text_sha256,
                m.blobs.segments_sha256,
                m.blobs.tei_sha256,
            ],
        )?;
        Ok(())
    }

    pub fn insert_segments_toc(
        &self,
        manifestation_id: &str,
        toc: &[SegmentSummary],
    ) -> CoreResult<()> {
        let mut conn = self.pool.get()?;
        let tx = conn.transaction()?;
        for seg in toc {
            tx.execute(
                "INSERT OR REPLACE INTO segments_toc (
                    manifestation_id, segment_idx, division, kind, title,
                    word_count, char_offset, char_len
                ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)",
                params![
                    manifestation_id,
                    seg.segment_idx,
                    seg.division.as_str(),
                    seg.kind.as_str(),
                    seg.title,
                    seg.word_count,
                    seg.char_offset,
                    seg.char_len,
                ],
            )?;
        }
        tx.commit()?;
        Ok(())
    }

    pub fn insert_fts_document(
        &self,
        manifestation_id: &str,
        work_id: &str,
        title: &str,
        authors: &str,
        subjects: &str,
        body: &str,
    ) -> CoreResult<()> {
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO texts_fts (rowid, manifestation_id, work_id, title, authors, subjects, body)
             VALUES ((SELECT rowid FROM manifestations WHERE manifestation_id = ?1), ?1, ?2, ?3, ?4, ?5, ?6)",
            params![manifestation_id, work_id, title, authors, subjects, body],
        )?;
        Ok(())
    }

    /// Filter works with cursor-based pagination (ordered by `total_downloads DESC, work_id ASC`).
    pub fn list_works(&self, filter: &WorksFilter) -> CoreResult<Page<Work>> {
        let limit = filter.limit.unwrap_or(25).clamp(1, 100);
        let mut where_clauses: Vec<String> = Vec::new();
        let mut values: Vec<Value> = Vec::new();

        if let Some(q) = filter.q.as_deref().map(str::trim).filter(|s| !s.is_empty()) {
            where_clauses.push(
                "(w.title LIKE ? OR EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id WHERE wa.work_id = w.work_id AND (a.name LIKE ? OR a.sort_name LIKE ?)))"
                    .to_string(),
            );
            let pat = format!("%{q}%");
            values.push(Value::Text(pat.clone()));
            values.push(Value::Text(pat.clone()));
            values.push(Value::Text(pat));
        }

        if let Some(author) = filter
            .author
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push(
                "EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                 WHERE wa.work_id = w.work_id AND (a.name LIKE ? OR a.sort_name LIKE ?))"
                    .to_string(),
            );
            let pat = format!("%{author}%");
            values.push(Value::Text(pat.clone()));
            values.push(Value::Text(pat));
        }

        if let Some(title) = filter
            .title
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push("w.title LIKE ?".to_string());
            values.push(Value::Text(format!("%{title}%")));
        }

        if let Some(lcc) = filter
            .lcc
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push(
                "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'lcc' AND ws.value LIKE ?)"
                    .to_string(),
            );
            values.push(Value::Text(format!("{lcc}%")));
        }

        if let Some(lcsh) = filter
            .lcsh
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push(
                "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'lcsh' AND ws.value LIKE ?)"
                    .to_string(),
            );
            values.push(Value::Text(format!("%{lcsh}%")));
        }

        if let Some(genre) = filter
            .genre
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push(
                "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'genre' AND ws.value LIKE ?)"
                    .to_string(),
            );
            values.push(Value::Text(format!("%{genre}%")));
        }

        if let Some(setting) = filter
            .setting
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push(
                "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme IN ('setting', 'subject_place') AND ws.value LIKE ?)"
                    .to_string(),
            );
            values.push(Value::Text(format!("%{setting}%")));
        }

        if let Some(lang) = filter
            .lang
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push("LOWER(w.primary_language) = LOWER(?)".to_string());
            values.push(Value::Text(lang.to_string()));
        }

        if let Some(ymin) = filter.year_min {
            where_clauses.push("w.original_pub_year >= ?".to_string());
            values.push(Value::Integer(i64::from(ymin)));
        }

        if let Some(ymax) = filter.year_max {
            where_clauses.push("w.original_pub_year <= ?".to_string());
            values.push(Value::Integer(i64::from(ymax)));
        }

        if let Some(license) = filter
            .license
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            if let Some(cat) = LicenseCategory::parse(license) {
                where_clauses.push(
                    "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND m.license_category = ?)"
                        .to_string(),
                );
                values.push(Value::Text(cat.as_str().to_string()));
            } else {
                where_clauses.push(
                    "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.license_spdx) = LOWER(?))"
                        .to_string(),
                );
                values.push(Value::Text(license.to_string()));
            }
        }

        if let Some(quality) = filter
            .quality
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            let tier = QualityTier::parse(quality).ok_or_else(|| {
                CoreError::InvalidQuery(format!("unknown quality tier `{quality}`"))
            })?;
            where_clauses.push(
                "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND m.quality_rank >= ?)"
                    .to_string(),
            );
            values.push(Value::Integer(i64::from(tier.rank())));
        }

        if let Some(source) = filter
            .source
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())
        {
            where_clauses.push(
                "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.source_id) = LOWER(?))"
                    .to_string(),
            );
            values.push(Value::Text(source.to_string()));
        }

        let base_where = if where_clauses.is_empty() {
            String::new()
        } else {
            format!("WHERE {}", where_clauses.join(" AND "))
        };

        let conn = self.meta_pool.get()?;
        let count_sql = format!("SELECT COUNT(*) FROM works w {base_where}");
        let total_estimate: i64 =
            conn.query_row(&count_sql, rusqlite::params_from_iter(values.iter()), |r| {
                r.get(0)
            })?;

        let mut page_where = where_clauses;
        let mut page_values = values;
        if let Some(cursor_str) = filter.cursor.as_deref().filter(|s| !s.is_empty()) {
            let (cur_dl, cur_id) = decode_cursor(cursor_str)?;
            page_where.push(
                "(w.total_downloads < ? OR (w.total_downloads = ? AND w.work_id > ?))".to_string(),
            );
            page_values.push(Value::Integer(cur_dl));
            page_values.push(Value::Integer(cur_dl));
            page_values.push(Value::Text(cur_id));
        }

        let full_where = if page_where.is_empty() {
            String::new()
        } else {
            format!("WHERE {}", page_where.join(" AND "))
        };

        let fetch_limit = (limit + 1) as i64;
        page_values.push(Value::Integer(fetch_limit));

        let sql = format!(
            "SELECT w.work_id, w.title, w.sort_title, w.original_pub_year, w.wikidata_qid,
                    w.openlibrary_key, w.viaf_id, w.primary_language, w.description,
                    w.best_manifestation_id, w.best_quality_rank, w.total_downloads
             FROM works w
             {full_where}
             ORDER BY w.total_downloads DESC, w.work_id ASC
             LIMIT ?"
        );

        let mut stmt = conn.prepare(&sql)?;
        let rows = stmt.query_map(rusqlite::params_from_iter(page_values.iter()), row_to_work)?;

        let mut works = Vec::new();
        for r in rows {
            let mut w = r?;
            w.agents = load_work_agents(&conn, &w.work_id)?;
            w.subjects = load_work_subjects(&conn, &w.work_id)?;
            works.push(w);
        }

        let next_cursor = if works.len() > limit {
            works.pop();
            works
                .last()
                .map(|w| encode_cursor(w.total_downloads, &w.work_id))
        } else {
            None
        };

        Ok(Page {
            items: works,
            next_cursor,
            total_estimate,
        })
    }

    pub fn get_work(&self, work_id: &str) -> CoreResult<WorkDetail> {
        let conn = self.meta_pool.get()?;
        let mut work = conn
            .query_row(
                "SELECT work_id, title, sort_title, original_pub_year, wikidata_qid,
                        openlibrary_key, viaf_id, primary_language, description,
                        best_manifestation_id, best_quality_rank, total_downloads
                 FROM works WHERE work_id = ?1",
                params![work_id],
                row_to_work,
            )
            .optional()?
            .ok_or_else(|| CoreError::NotFound(format!("work `{work_id}`")))?;

        work.agents = load_work_agents(&conn, &work.work_id)?;
        work.subjects = load_work_subjects(&conn, &work.work_id)?;

        let mut stmt = conn.prepare(
            "SELECT manifestation_id, expression_id, work_id, source_id, source_record_id,
                    source_url, title, language, license_spdx, license_category,
                    us_public_domain, rights_statement, markup_format, quality_tier, quality_rank,
                    word_count, char_count, chapter_count, has_verse, has_drama, has_paratext,
                    minhash_hex, issued_date, downloads,
                    raw_blob_sha256, clean_html_blob_sha256, plain_text_blob_sha256,
                    segments_blob_sha256, tei_blob_sha256
             FROM manifestations
             WHERE work_id = ?1
             ORDER BY quality_rank DESC, downloads DESC, manifestation_id ASC",
        )?;
        let manifestations = stmt
            .query_map(params![work_id], row_to_manifestation)?
            .collect::<Result<Vec<_>, _>>()?;

        Ok(WorkDetail {
            work,
            manifestations,
        })
    }

    pub fn get_manifestation(&self, manifestation_id: &str) -> CoreResult<ManifestationDetail> {
        let conn = self.meta_pool.get()?;
        let manifestation = conn
            .query_row(
                "SELECT manifestation_id, expression_id, work_id, source_id, source_record_id,
                        source_url, title, language, license_spdx, license_category,
                        us_public_domain, rights_statement, markup_format, quality_tier, quality_rank,
                        word_count, char_count, chapter_count, has_verse, has_drama, has_paratext,
                        minhash_hex, issued_date, downloads,
                        raw_blob_sha256, clean_html_blob_sha256, plain_text_blob_sha256,
                        segments_blob_sha256, tei_blob_sha256
                 FROM manifestations WHERE manifestation_id = ?1",
                params![manifestation_id],
                row_to_manifestation,
            )
            .optional()?
            .ok_or_else(|| CoreError::NotFound(format!("manifestation `{manifestation_id}`")))?;

        let work_title: String = conn.query_row(
            "SELECT title FROM works WHERE work_id = ?1",
            params![manifestation.work_id],
            |r| r.get(0),
        )?;
        let agents = load_work_agents(&conn, &manifestation.work_id)?;
        let subjects = load_work_subjects(&conn, &manifestation.work_id)?;

        let mut toc_stmt = conn.prepare(
            "SELECT segment_idx, division, kind, title, word_count, char_offset, char_len
             FROM segments_toc
             WHERE manifestation_id = ?1
             ORDER BY segment_idx ASC",
        )?;
        let toc = toc_stmt
            .query_map(params![manifestation_id], |row| {
                let div_s: String = row.get(1)?;
                let kind_s: String = row.get(2)?;
                Ok(SegmentSummary {
                    segment_idx: row.get(0)?,
                    division: SegmentDivision::parse(&div_s).unwrap_or(SegmentDivision::Bodymatter),
                    kind: SegmentKind::parse(&kind_s).unwrap_or(SegmentKind::Section),
                    title: row.get(3)?,
                    word_count: row.get(4)?,
                    char_offset: row.get(5)?,
                    char_len: row.get(6)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;

        Ok(ManifestationDetail {
            manifestation,
            work_title,
            agents,
            subjects,
            toc,
        })
    }

    /// Safe FTS5 BM25 KWIC search. Sanitizes arbitrary user input so malformed syntax returns 400.
    pub fn search_kwic(
        &self,
        raw_query: &str,
        lang: Option<&str>,
        limit: usize,
        offset: usize,
    ) -> CoreResult<Vec<SearchHit>> {
        let fts_query = sanitize_fts5_query(raw_query)?;
        let limit = limit.clamp(1, 100) as i64;
        let offset = offset as i64;

        let conn = self.pool.get()?;
        let mut hits = Vec::new();

        if let Some(lang) = lang.map(str::trim).filter(|s| !s.is_empty()) {
            // Single-pass FTS5 internal rank-ordered scan joined via aligned INTEGER PRIMARY KEY
            // rowid so non-matching languages are rejected in memory without reading full-text blobs.
            let mut stmt = conn.prepare(
                "SELECT texts_fts.manifestation_id, texts_fts.work_id, texts_fts.title, texts_fts.authors,
                        m.language, m.quality_tier, m.license_spdx,
                        texts_fts.rank AS score,
                        snippet(texts_fts, 5, '<mark>', '</mark>', '…', 20) AS snip
                 FROM texts_fts
                 CROSS JOIN manifestations m ON m.rowid = texts_fts.rowid
                 WHERE texts_fts MATCH ?1
                   AND LOWER(m.language) = LOWER(?2)
                   AND m.manifestation_id = texts_fts.manifestation_id
                 ORDER BY texts_fts.rank
                 LIMIT ?3 OFFSET ?4",
            )?;
            let rows =
                stmt.query_map(params![fts_query, lang, limit, offset], row_to_search_hit)?;
            for r in rows {
                hits.push(r?);
            }
        } else {
            let mut stmt = conn.prepare(
                "SELECT texts_fts.manifestation_id, texts_fts.work_id, texts_fts.title, texts_fts.authors,
                        m.language, m.quality_tier, m.license_spdx,
                        texts_fts.rank AS score,
                        snippet(texts_fts, 5, '<mark>', '</mark>', '…', 20) AS snip
                 FROM texts_fts
                 CROSS JOIN manifestations m ON m.rowid = texts_fts.rowid
                 WHERE texts_fts MATCH ?1
                   AND m.manifestation_id = texts_fts.manifestation_id
                 ORDER BY texts_fts.rank
                 LIMIT ?2 OFFSET ?3",
            )?;
            let rows = stmt.query_map(params![fts_query, limit, offset], row_to_search_hit)?;
            for r in rows {
                hits.push(r?);
            }
        }

        Ok(hits)
    }

    pub fn facets(&self, field: &str, limit: usize) -> CoreResult<Vec<FacetBucket>> {
        let limit = limit.clamp(1, 200) as i64;
        let conn = self.meta_pool.get()?;

        let sql = match field.trim().to_ascii_lowercase().as_str() {
            "subjects" | "lcsh" => {
                "SELECT value, COUNT(DISTINCT work_id) AS c FROM work_subjects
                 WHERE scheme = 'lcsh' GROUP BY value ORDER BY c DESC, value ASC LIMIT ?1"
            }
            "lcc" => {
                "SELECT value, COUNT(DISTINCT work_id) AS c FROM work_subjects
                 WHERE scheme = 'lcc' GROUP BY value ORDER BY c DESC, value ASC LIMIT ?1"
            }
            "genres" => {
                "SELECT value, COUNT(DISTINCT work_id) AS c FROM work_subjects
                 WHERE scheme = 'genre' GROUP BY value ORDER BY c DESC, value ASC LIMIT ?1"
            }
            "settings" => {
                "SELECT value, COUNT(DISTINCT work_id) AS c FROM work_subjects
                 WHERE scheme IN ('setting', 'subject_place') GROUP BY value ORDER BY c DESC, value ASC LIMIT ?1"
            }
            "languages" => {
                "SELECT language, COUNT(*) AS c FROM manifestations
                 GROUP BY language ORDER BY c DESC, language ASC LIMIT ?1"
            }
            "sources" => {
                "SELECT source_id, COUNT(*) AS c FROM manifestations
                 GROUP BY source_id ORDER BY c DESC, source_id ASC LIMIT ?1"
            }
            "licenses" => {
                "SELECT license_spdx, COUNT(*) AS c FROM manifestations
                 GROUP BY license_spdx ORDER BY c DESC, license_spdx ASC LIMIT ?1"
            }
            "quality" => {
                "SELECT quality_tier, COUNT(*) AS c FROM manifestations
                 GROUP BY quality_tier ORDER BY c DESC, quality_tier ASC LIMIT ?1"
            }
            other => {
                return Err(CoreError::InvalidQuery(format!(
                    "unsupported facet field `{other}`; expected one of: subjects, lcsh, lcc, languages, genres, settings, sources, licenses, quality"
                )));
            }
        };

        let mut stmt = conn.prepare(sql)?;
        let rows = stmt
            .query_map(params![limit], |row| {
                Ok(FacetBucket {
                    value: row.get(0)?,
                    count: row.get(1)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    pub fn stats(&self) -> CoreResult<SnapshotStats> {
        let conn = self.meta_pool.get()?;
        let snapshot_id = self
            .get_meta("snapshot_id")?
            .unwrap_or_else(|| "unknown".to_string());
        let built_at = self
            .get_meta("built_at")?
            .unwrap_or_else(|| "unknown".to_string());
        let work_count: i64 = conn.query_row("SELECT COUNT(*) FROM works", [], |r| r.get(0))?;
        let manifestation_count: i64 =
            conn.query_row("SELECT COUNT(*) FROM manifestations", [], |r| r.get(0))?;
        let agent_count: i64 = conn.query_row("SELECT COUNT(*) FROM agents", [], |r| r.get(0))?;
        let total_words: i64 = conn.query_row(
            "SELECT COALESCE(SUM(word_count), 0) FROM manifestations",
            [],
            |r| r.get(0),
        )?;
        let (tei_count, tei_words, tei_work_count): (i64, i64, i64) = conn.query_row(
            "SELECT COUNT(*), COALESCE(SUM(word_count), 0), COUNT(DISTINCT work_id)
             FROM manifestations WHERE quality_tier = 'gold_tei'",
            [],
            |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
        )?;

        Ok(SnapshotStats {
            snapshot_id,
            built_at,
            work_count,
            manifestation_count,
            agent_count,
            total_words,
            tei_count,
            tei_words,
            tei_work_count,
        })
    }

    /// Compute rich aggregated statistics & rankings for the `/stats` visualization dashboard.
    pub fn compute_charts(&self) -> CoreResult<CorpusCharts> {
        let conn = self.meta_pool.get()?;

        let query_metrics = |order_col: &str| -> CoreResult<Vec<WorkMetric>> {
            let sql = format!(
                "SELECT w.work_id, m.manifestation_id, w.title,
                        COALESCE((SELECT GROUP_CONCAT(a.name, '; ')
                                  FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                                  WHERE wa.work_id = w.work_id AND wa.role = 'creator'), 'Unknown') AS author,
                        m.{order_col}
                 FROM works w
                 JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
                 WHERE m.{order_col} > 0
                 ORDER BY m.{order_col} DESC, w.work_id ASC
                 LIMIT 25"
            );
            let mut stmt = conn.prepare(&sql)?;
            let rows = stmt
                .query_map([], |r| {
                    Ok(WorkMetric {
                        work_id: r.get(0)?,
                        manifestation_id: r.get(1)?,
                        title: r.get(2)?,
                        author: r.get(3)?,
                        value: r.get(4)?,
                    })
                })?
                .collect::<Result<Vec<_>, _>>()?;
            Ok(rows)
        };

        let top_by_chapters = query_metrics("chapter_count")?;
        let top_by_words = query_metrics("word_count")?;

        let chapter_buckets = {
            let mut stmt = conn.prepare(
                "SELECT bucket, COUNT(*) FROM (
                    SELECT CASE
                        WHEN chapter_count <= 1 THEN '1 (Single)'
                        WHEN chapter_count <= 5 THEN '2–5'
                        WHEN chapter_count <= 15 THEN '6–15'
                        WHEN chapter_count <= 30 THEN '16–30'
                        WHEN chapter_count <= 60 THEN '31–60'
                        WHEN chapter_count <= 100 THEN '61–100'
                        ELSE '100+'
                    END AS bucket,
                    CASE
                        WHEN chapter_count <= 1 THEN 1
                        WHEN chapter_count <= 5 THEN 2
                        WHEN chapter_count <= 15 THEN 3
                        WHEN chapter_count <= 30 THEN 4
                        WHEN chapter_count <= 60 THEN 5
                        WHEN chapter_count <= 100 THEN 6
                        ELSE 7
                    END AS ord
                    FROM manifestations
                 ) GROUP BY bucket, ord ORDER BY ord ASC",
            )?;
            stmt.query_map([], |r| {
                Ok(LabeledCount {
                    label: r.get(0)?,
                    count: r.get(1)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?
        };

        let word_buckets = {
            let mut stmt = conn.prepare(
                "SELECT bucket, COUNT(*) FROM (
                    SELECT CASE
                        WHEN word_count < 10000 THEN '<10k (Short)'
                        WHEN word_count < 40000 THEN '10k–40k (Novella)'
                        WHEN word_count < 100000 THEN '40k–100k (Novel)'
                        WHEN word_count < 200000 THEN '100k–200k (Long Novel)'
                        ELSE '200k+ (Epic / Omnibus)'
                    END AS bucket,
                    CASE
                        WHEN word_count < 10000 THEN 1
                        WHEN word_count < 40000 THEN 2
                        WHEN word_count < 100000 THEN 3
                        WHEN word_count < 200000 THEN 4
                        ELSE 5
                    END AS ord
                    FROM manifestations
                 ) GROUP BY bucket, ord ORDER BY ord ASC",
            )?;
            stmt.query_map([], |r| {
                Ok(LabeledCount {
                    label: r.get(0)?,
                    count: r.get(1)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?
        };

        let by_decade = {
            let mut stmt = conn.prepare(
                "SELECT (original_pub_year / 10) * 10 AS dec, COUNT(*)
                 FROM works
                 WHERE original_pub_year BETWEEN 1600 AND 1939
                 GROUP BY dec
                 ORDER BY dec ASC",
            )?;
            stmt.query_map([], |r| {
                let dec: i64 = r.get(0)?;
                Ok(LabeledCount {
                    label: format!("{dec}s"),
                    count: r.get(1)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?
        };

        let simple_facet = |sql: &str| -> CoreResult<Vec<LabeledCount>> {
            let mut stmt = conn.prepare(sql)?;
            let rows = stmt
                .query_map([], |r| {
                    Ok(LabeledCount {
                        label: r.get(0)?,
                        count: r.get(1)?,
                    })
                })?
                .collect::<Result<Vec<_>, _>>()?;
            Ok(rows)
        };

        let top_languages = simple_facet(
            "SELECT language, COUNT(*) AS c FROM manifestations GROUP BY language ORDER BY c DESC LIMIT 12",
        )?;
        let top_lcc = simple_facet(
            "SELECT SUBSTR(value, 1, 2) AS cls, COUNT(DISTINCT work_id) AS c
             FROM work_subjects WHERE scheme = 'lcc' AND LENGTH(TRIM(value)) >= 1
             GROUP BY cls ORDER BY c DESC LIMIT 15",
        )?;
        let top_genres = simple_facet(
            "SELECT value, COUNT(DISTINCT work_id) AS c
             FROM work_subjects WHERE scheme = 'genre'
             GROUP BY value ORDER BY c DESC LIMIT 15",
        )?;
        let quality_tiers = simple_facet(
            "SELECT quality_tier, COUNT(*) AS c FROM manifestations GROUP BY quality_tier ORDER BY c DESC",
        )?;
        let tei_sources = simple_facet(
            "SELECT source_id, COUNT(*) AS c FROM manifestations
             WHERE quality_tier = 'gold_tei'
             GROUP BY source_id ORDER BY c DESC",
        )?;
        let tei_words_by_source = simple_facet(
            "SELECT source_id, COALESCE(SUM(word_count), 0) AS w FROM manifestations
             WHERE quality_tier = 'gold_tei'
             GROUP BY source_id ORDER BY w DESC",
        )?;
        let author_genders = simple_facet(
            "SELECT COALESCE(gender, 'unknown') AS g, COUNT(*) AS c
             FROM agents GROUP BY g ORDER BY c DESC LIMIT 8",
        )?;

        let (total_works, with_openlibrary, with_wikidata, with_pub_year): (i64, i64, i64, i64) =
            conn.query_row(
                "SELECT COUNT(*),
                        SUM(CASE WHEN openlibrary_key IS NOT NULL THEN 1 ELSE 0 END),
                        SUM(CASE WHEN wikidata_qid IS NOT NULL THEN 1 ELSE 0 END),
                        SUM(CASE WHEN original_pub_year IS NOT NULL THEN 1 ELSE 0 END)
                 FROM works",
                [],
                |r| {
                    Ok((
                        r.get(0)?,
                        r.get::<_, Option<i64>>(1)?.unwrap_or(0),
                        r.get::<_, Option<i64>>(2)?.unwrap_or(0),
                        r.get::<_, Option<i64>>(3)?.unwrap_or(0),
                    ))
                },
            )?;
        let (total_agents, agents_with_wikidata, agents_with_gender): (i64, i64, i64) = conn
            .query_row(
                "SELECT COUNT(*),
                        SUM(CASE WHEN wikidata_qid IS NOT NULL THEN 1 ELSE 0 END),
                        SUM(CASE WHEN gender IS NOT NULL THEN 1 ELSE 0 END)
                 FROM agents",
                [],
                |r| {
                    Ok((
                        r.get(0)?,
                        r.get::<_, Option<i64>>(1)?.unwrap_or(0),
                        r.get::<_, Option<i64>>(2)?.unwrap_or(0),
                    ))
                },
            )?;

        Ok(CorpusCharts {
            top_by_chapters,
            chapter_buckets,
            top_by_words,
            word_buckets,
            by_decade,
            top_languages,
            top_lcc,
            top_genres,
            quality_tiers,
            tei_sources,
            tei_words_by_source,
            author_genders,
            coverage: EnrichmentCoverage {
                total_works,
                with_openlibrary,
                with_wikidata,
                with_pub_year,
                total_agents,
                agents_with_wikidata,
                agents_with_gender,
            },
        })
    }

    pub fn all_works(&self) -> CoreResult<Vec<Work>> {
        let conn = self.meta_pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT work_id, title, sort_title, original_pub_year, wikidata_qid,
                    openlibrary_key, viaf_id, primary_language, description,
                    best_manifestation_id, best_quality_rank, total_downloads
             FROM works ORDER BY work_id ASC",
        )?;
        let mut out = Vec::new();
        for row in stmt.query_map([], row_to_work)? {
            let mut w = row?;
            w.agents = load_work_agents(&conn, &w.work_id)?;
            w.subjects = load_work_subjects(&conn, &w.work_id)?;
            out.push(w);
        }
        Ok(out)
    }

    pub fn all_manifestations(&self) -> CoreResult<Vec<Manifestation>> {
        let conn = self.meta_pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT manifestation_id, expression_id, work_id, source_id, source_record_id,
                    source_url, title, language, license_spdx, license_category,
                    us_public_domain, rights_statement, markup_format, quality_tier, quality_rank,
                    word_count, char_count, chapter_count, has_verse, has_drama, has_paratext,
                    minhash_hex, issued_date, downloads,
                    raw_blob_sha256, clean_html_blob_sha256, plain_text_blob_sha256,
                    segments_blob_sha256, tei_blob_sha256
             FROM manifestations ORDER BY manifestation_id ASC",
        )?;
        let out = stmt
            .query_map([], row_to_manifestation)?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(out)
    }

    #[allow(clippy::type_complexity)]
    pub(crate) fn query_subcorpus_agg(
        &self,
        sql: &str,
        values: &[Value],
    ) -> CoreResult<(i64, i64, i64, i64, Option<i32>, Option<i32>)> {
        let conn = self.meta_pool.get()?;
        let row = conn.query_row(sql, rusqlite::params_from_iter(values.iter()), |r| {
            Ok((
                r.get(0)?,
                r.get(1)?,
                r.get(2)?,
                r.get(3)?,
                r.get(4)?,
                r.get(5)?,
            ))
        })?;
        Ok(row)
    }

    pub(crate) fn query_works_by_where(
        &self,
        where_sql: &str,
        order_sql: &str,
        values: &[Value],
        limit: usize,
        offset: usize,
    ) -> CoreResult<Page<Work>> {
        let limit = limit.clamp(1, 200);
        let conn = self.meta_pool.get()?;
        let count_sql = format!("SELECT COUNT(*) FROM works w {where_sql}");
        let total_estimate: i64 =
            conn.query_row(&count_sql, rusqlite::params_from_iter(values.iter()), |r| {
                r.get(0)
            })?;

        let mut page_values = values.to_vec();
        page_values.push(Value::Integer(limit as i64));
        page_values.push(Value::Integer(offset as i64));

        let sql = format!(
            "SELECT w.work_id, w.title, w.sort_title, w.original_pub_year, w.wikidata_qid,
                    w.openlibrary_key, w.viaf_id, w.primary_language, w.description,
                    w.best_manifestation_id, w.best_quality_rank, w.total_downloads
             FROM works w
             {where_sql}
             {order_sql}
             LIMIT ? OFFSET ?"
        );
        let mut stmt = conn.prepare(&sql)?;
        let rows = stmt.query_map(rusqlite::params_from_iter(page_values.iter()), row_to_work)?;
        let mut works = Vec::new();
        for r in rows {
            let mut w = r?;
            w.agents = load_work_agents(&conn, &w.work_id)?;
            w.subjects = load_work_subjects(&conn, &w.work_id)?;
            works.push(w);
        }

        let next_cursor = if (offset + works.len()) < (total_estimate.max(0) as usize) {
            Some((offset + works.len()).to_string())
        } else {
            None
        };

        Ok(Page {
            items: works,
            next_cursor,
            total_estimate,
        })
    }

    pub(crate) fn query_work_ids_by_where(
        &self,
        where_sql: &str,
        values: &[Value],
    ) -> CoreResult<Vec<String>> {
        let conn = self.meta_pool.get()?;
        let sql = format!("SELECT w.work_id FROM works w {where_sql} ORDER BY w.work_id ASC");
        let mut stmt = conn.prepare(&sql)?;
        let ids = stmt
            .query_map(rusqlite::params_from_iter(values.iter()), |r| r.get(0))?
            .collect::<Result<Vec<String>, _>>()?;
        Ok(ids)
    }

    /// Look up an existing canonical `work_id` by its Wikidata QID (e.g. `"Q41567"`).
    pub fn find_work_id_by_qid(&self, qid: &str) -> CoreResult<Option<String>> {
        let conn = self.meta_pool.get()?;
        let found = conn
            .query_row(
                "SELECT work_id FROM works WHERE wikidata_qid = ?1 LIMIT 1",
                params![qid],
                |r| r.get(0),
            )
            .optional()?;
        Ok(found)
    }

    /// Bulk-load all existing works and creator names from `meta.sqlite` for fast in-memory WEMI alignment.
    pub fn load_work_alignment_seeds(&self) -> CoreResult<Vec<WorkAlignmentSeed>> {
        let conn = self.meta_pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT w.work_id, w.title, w.wikidata_qid, w.primary_language,
                    w.best_quality_rank, w.total_downloads,
                    COALESCE((SELECT GROUP_CONCAT(a.name, '\x1f')
                              FROM work_agents wa
                              JOIN agents a ON a.agent_id = wa.agent_id
                              WHERE wa.work_id = w.work_id AND wa.role = 'creator'), '')
             FROM works w",
        )?;
        let rows = stmt
            .query_map([], |r| {
                let creators_raw: String = r.get(6)?;
                let creator_names = if creators_raw.is_empty() {
                    Vec::new()
                } else {
                    creators_raw
                        .split('\x1f')
                        .map(|s| s.trim().to_string())
                        .filter(|s| !s.is_empty())
                        .collect()
                };
                Ok(WorkAlignmentSeed {
                    work_id: r.get(0)?,
                    title: r.get(1)?,
                    wikidata_qid: r.get(2)?,
                    primary_language: r.get(3)?,
                    best_quality_rank: r.get(4)?,
                    total_downloads: r.get(5)?,
                    creator_names,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    /// Bulk-load MinHash signatures for all manifestations with at least 300 words for LSH content alignment.
    pub fn load_minhash_seeds(&self) -> CoreResult<Vec<MinhashSeed>> {
        let conn = self.meta_pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT work_id, language, word_count, minhash_hex
             FROM manifestations
             WHERE minhash_hex IS NOT NULL AND LENGTH(minhash_hex) = 512 AND word_count >= 300",
        )?;
        let rows = stmt
            .query_map([], |r| {
                Ok(MinhashSeed {
                    work_id: r.get(0)?,
                    language: r.get(1)?,
                    word_count: r.get(2)?,
                    minhash_hex: r.get(3)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    /// Look up all `(work_id, title)` candidates authored by a creator matching `surname`
    /// (case-insensitive) for strict normalized-title WEMI alignment.
    pub fn find_works_by_author_surname(&self, surname: &str) -> CoreResult<Vec<(String, String)>> {
        let conn = self.meta_pool.get()?;
        let pat = format!("%{surname}%");
        let mut stmt = conn.prepare(
            "SELECT DISTINCT w.work_id, w.title
             FROM works w
             JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
             JOIN agents a ON a.agent_id = wa.agent_id
             WHERE a.name LIKE ?1 OR a.sort_name LIKE ?1",
        )?;
        let rows = stmt
            .query_map(params![pat], |r| Ok((r.get(0)?, r.get(1)?)))?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    /// Recompute `best_manifestation_id` and `best_quality_rank` for a work after adding manifestations.
    /// Prefers highest `quality_rank` (`gold_tei` = 50 > `dp_html5` = 35 > `plain_text` = 10), then
    /// matching primary language, then largest word count.
    pub fn refresh_work_best_manifestation(&self, work_id: &str) -> CoreResult<()> {
        let conn = self.pool.get()?;
        let best: Option<(String, i32)> = conn
            .query_row(
                "SELECT m.manifestation_id, m.quality_rank
                 FROM manifestations m
                 JOIN works w ON w.work_id = m.work_id
                 WHERE m.work_id = ?1
                 ORDER BY m.quality_rank DESC,
                          CASE WHEN LOWER(m.language) = LOWER(COALESCE(w.primary_language, m.language)) THEN 0 ELSE 1 END ASC,
                          m.word_count DESC,
                          m.downloads DESC,
                          m.manifestation_id ASC
                 LIMIT 1",
                params![work_id],
                |r| Ok((r.get(0)?, r.get(1)?)),
            )
            .optional()?;
        if let Some((mid, qrank)) = best {
            conn.execute(
                "UPDATE works SET best_manifestation_id = ?1, best_quality_rank = ?2 WHERE work_id = ?3",
                params![mid, qrank, work_id],
            )?;
        }
        Ok(())
    }

    /// Upsert an FTS5 row for a manifestation (deletes any prior FTS entry for the same manifestation_id).
    pub fn upsert_fts_document(
        &self,
        manifestation_id: &str,
        work_id: &str,
        title: &str,
        authors: &str,
        subjects: &str,
        body: &str,
    ) -> CoreResult<()> {
        let conn = self.pool.get()?;
        conn.execute(
            "DELETE FROM texts_fts WHERE rowid = (SELECT rowid FROM manifestations WHERE manifestation_id = ?1)",
            params![manifestation_id],
        )?;
        conn.execute(
            "INSERT INTO texts_fts (rowid, manifestation_id, work_id, title, authors, subjects, body)
             VALUES ((SELECT rowid FROM manifestations WHERE manifestation_id = ?1), ?1, ?2, ?3, ?4, ?5, ?6)",
            params![manifestation_id, work_id, title, authors, subjects, body],
        )?;
        Ok(())
    }

    /// Hydrate raw embedding nearest-neighbor scores with titles, authors, years, and QIDs.
    pub fn hydrate_similar_works(
        &self,
        scores: &[crate::embeddings::SimilarWorkScore],
    ) -> CoreResult<Vec<crate::embeddings::SimilarWorkHit>> {
        let conn = self.meta_pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT w.title, w.original_pub_year, w.primary_language, w.wikidata_qid,
                    COALESCE((SELECT GROUP_CONCAT(a.name, '; ')
                              FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id
                              WHERE wa.work_id = w.work_id AND wa.role = 'creator'), '')
             FROM works w WHERE w.work_id = ?1",
        )?;
        let mut out = Vec::with_capacity(scores.len());
        for s in scores {
            if let Some((title, year, lang, qid, authors)) = stmt
                .query_row(params![s.work_id], |r| {
                    Ok((
                        r.get::<_, String>(0)?,
                        r.get::<_, Option<i32>>(1)?,
                        r.get::<_, Option<String>>(2)?,
                        r.get::<_, Option<String>>(3)?,
                        r.get::<_, String>(4)?,
                    ))
                })
                .optional()?
            {
                out.push(crate::embeddings::SimilarWorkHit {
                    work_id: s.work_id.clone(),
                    title,
                    authors,
                    original_pub_year: year,
                    primary_language: lang,
                    wikidata_qid: qid,
                    cosine_similarity: s.cosine_similarity,
                    dispersion: s.dispersion,
                });
            }
        }
        Ok(out)
    }
}

/// Sanitize a user search string into a safe FTS5 MATCH expression.
/// Preserves quoted phrases and individual alphanumeric terms while preventing
/// FTS5 syntax errors (`SqlError`) on special characters like `*`, `:`, `(`, `)`, `"`, `-`.
pub fn sanitize_fts5_query(raw: &str) -> CoreResult<String> {
    let trimmed = raw.trim();
    if trimmed.is_empty() {
        return Err(CoreError::InvalidQuery(
            "search query `q` must not be empty".to_string(),
        ));
    }
    if trimmed.len() > 256 {
        return Err(CoreError::InvalidQuery(
            "search query exceeds maximum length of 256 bytes".to_string(),
        ));
    }

    let mut tokens: Vec<String> = Vec::new();
    let mut chars = trimmed.chars().peekable();

    while let Some(&ch) = chars.peek() {
        if ch.is_whitespace() {
            chars.next();
            continue;
        }
        if ch == '"' {
            chars.next();
            let mut phrase = String::new();
            for c in chars.by_ref() {
                if c == '"' {
                    break;
                }
                if c.is_alphanumeric() || c.is_whitespace() || c == '\'' || c == '-' {
                    phrase.push(c);
                }
            }
            let cleaned: String = phrase.split_whitespace().collect::<Vec<_>>().join(" ");
            if !cleaned.is_empty() {
                tokens.push(format!("\"{cleaned}\""));
            }
        } else {
            let mut word = String::new();
            while let Some(&c) = chars.peek() {
                if c.is_whitespace() || c == '"' {
                    break;
                }
                chars.next();
                if c.is_alphanumeric() || c == '\'' {
                    word.push(c);
                }
            }
            if !word.is_empty() {
                tokens.push(format!("\"{word}\""));
            }
        }
    }

    if tokens.is_empty() {
        return Err(CoreError::InvalidQuery(
            "search query contained no searchable terms".to_string(),
        ));
    }

    Ok(tokens.join(" AND "))
}

fn encode_cursor(downloads: i64, work_id: &str) -> String {
    let payload = format!("{downloads}:{work_id}");
    base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(payload.as_bytes())
}

fn decode_cursor(cursor: &str) -> CoreResult<(i64, String)> {
    let bytes = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(cursor)
        .map_err(|_| CoreError::InvalidQuery("malformed pagination cursor".to_string()))?;
    let s = String::from_utf8(bytes)
        .map_err(|_| CoreError::InvalidQuery("malformed pagination cursor".to_string()))?;
    let (dl_str, id) = s
        .split_once(':')
        .ok_or_else(|| CoreError::InvalidQuery("malformed pagination cursor".to_string()))?;
    let dl: i64 = dl_str
        .parse()
        .map_err(|_| CoreError::InvalidQuery("malformed pagination cursor".to_string()))?;
    Ok((dl, id.to_string()))
}

fn row_to_work(row: &rusqlite::Row<'_>) -> rusqlite::Result<Work> {
    Ok(Work {
        work_id: row.get(0)?,
        title: row.get(1)?,
        sort_title: row.get(2)?,
        original_pub_year: row.get(3)?,
        wikidata_qid: row.get(4)?,
        openlibrary_key: row.get(5)?,
        viaf_id: row.get(6)?,
        primary_language: row.get(7)?,
        description: row.get(8)?,
        best_manifestation_id: row.get(9)?,
        best_quality_rank: row.get(10)?,
        total_downloads: row.get(11)?,
        agents: Vec::new(),
        subjects: Vec::new(),
    })
}

fn row_to_manifestation(row: &rusqlite::Row<'_>) -> rusqlite::Result<Manifestation> {
    let cat_s: String = row.get(9)?;
    let fmt_s: String = row.get(12)?;
    let qual_s: String = row.get(13)?;

    Ok(Manifestation {
        manifestation_id: row.get(0)?,
        expression_id: row.get(1)?,
        work_id: row.get(2)?,
        source_id: row.get(3)?,
        source_record_id: row.get(4)?,
        source_url: row.get(5)?,
        title: row.get(6)?,
        language: row.get(7)?,
        license_spdx: row.get(8)?,
        license_category: LicenseCategory::parse(&cat_s).unwrap_or(LicenseCategory::Permissive),
        us_public_domain: row.get::<_, i32>(10)? != 0,
        rights_statement: row.get(11)?,
        markup_format: MarkupFormat::parse(&fmt_s).unwrap_or(MarkupFormat::PlainText),
        quality_tier: QualityTier::parse(&qual_s).unwrap_or(QualityTier::PlainText),
        quality_rank: row.get(14)?,
        word_count: row.get(15)?,
        char_count: row.get(16)?,
        chapter_count: row.get(17)?,
        has_verse: row.get::<_, i32>(18)? != 0,
        has_drama: row.get::<_, i32>(19)? != 0,
        has_paratext: row.get::<_, i32>(20)? != 0,
        minhash_hex: row.get(21)?,
        issued_date: row.get(22)?,
        downloads: row.get(23)?,
        blobs: ManifestationBlobs {
            raw_sha256: row.get(24)?,
            clean_html_sha256: row.get(25)?,
            plain_text_sha256: row.get(26)?,
            segments_sha256: row.get(27)?,
            tei_sha256: row.get(28)?,
        },
    })
}

fn row_to_search_hit(row: &rusqlite::Row<'_>) -> rusqlite::Result<SearchHit> {
    let qual_s: String = row.get(5)?;
    Ok(SearchHit {
        manifestation_id: row.get(0)?,
        work_id: row.get(1)?,
        title: row.get(2)?,
        authors: row.get(3)?,
        language: row.get(4)?,
        quality_tier: QualityTier::parse(&qual_s).unwrap_or(QualityTier::PlainText),
        license_spdx: row.get(6)?,
        rank: row.get(7)?,
        snippet: row.get(8)?,
    })
}

fn load_work_agents(conn: &rusqlite::Connection, work_id: &str) -> CoreResult<Vec<WorkAgent>> {
    let mut stmt = conn.prepare(
        "SELECT a.agent_id, a.name, a.sort_name, a.birth_year, a.death_year,
                a.wikidata_qid, a.viaf_id, a.gender, a.nationality, wa.role
         FROM work_agents wa
         JOIN agents a ON a.agent_id = wa.agent_id
         WHERE wa.work_id = ?1
         ORDER BY wa.role ASC, a.sort_name ASC",
    )?;
    let rows = stmt
        .query_map(params![work_id], |row| {
            Ok(WorkAgent {
                agent: Agent {
                    agent_id: row.get(0)?,
                    name: row.get(1)?,
                    sort_name: row.get(2)?,
                    birth_year: row.get(3)?,
                    death_year: row.get(4)?,
                    wikidata_qid: row.get(5)?,
                    viaf_id: row.get(6)?,
                    gender: row.get(7)?,
                    nationality: row.get(8)?,
                },
                role: row.get(9)?,
            })
        })?
        .collect::<Result<Vec<_>, _>>()?;
    Ok(rows)
}

fn load_work_subjects(conn: &rusqlite::Connection, work_id: &str) -> CoreResult<Vec<Subject>> {
    let mut stmt = conn.prepare(
        "SELECT scheme, value FROM work_subjects
         WHERE work_id = ?1
         ORDER BY scheme ASC, value ASC",
    )?;
    let rows = stmt
        .query_map(params![work_id], |row| {
            Ok(Subject {
                scheme: row.get(0)?,
                value: row.get(1)?,
            })
        })?
        .collect::<Result<Vec<_>, _>>()?;
    Ok(rows)
}
