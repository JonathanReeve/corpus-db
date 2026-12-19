use std::sync::OnceLock;

use rusqlite::types::Value;
use serde::{Deserialize, Serialize};
use utoipa::ToSchema;

use crate::error::{CoreError, CoreResult};
use crate::model::{Page, Work};
use crate::sqlite::SqliteIndex;

/// Dynamic filter definition for a featured subcorpus.
#[derive(Debug, Clone, Default, Serialize, Deserialize, ToSchema)]
pub struct SubcorpusFilter {
    #[serde(default)]
    pub lang: Option<String>,
    #[serde(default)]
    pub min_words: Option<i64>,
    #[serde(default)]
    pub exclude_partial_volumes: bool,
    #[serde(default)]
    pub lcc_prefixes: Vec<String>,
    #[serde(default)]
    pub author_nationalities: Vec<String>,
    #[serde(default)]
    pub author_gender: Option<String>,
    #[serde(default)]
    pub require_fiction: bool,
    #[serde(default)]
    pub subject_patterns: Vec<String>,
}

/// Declarative featured subcorpus specification loaded from `subcorpora/<slug>.json`.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct SubcorpusSpec {
    pub slug: String,
    pub title: String,
    pub subtitle: String,
    pub provenance: String,
    /// `"curated"` (explicit canonical `work_ids`) or `"filter"` (dynamic SQL filter).
    pub kind: String,
    #[serde(default)]
    pub preferred_language: Option<String>,
    #[serde(default)]
    pub map_slug: Option<String>,
    #[serde(default)]
    pub browse_query: Option<String>,
    #[serde(default)]
    pub work_ids: Vec<String>,
    #[serde(default)]
    pub filter: Option<SubcorpusFilter>,
}

/// Live snapshot metrics for a featured subcorpus.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct SubcorpusSummary {
    pub slug: String,
    pub title: String,
    pub subtitle: String,
    pub provenance: String,
    pub kind: String,
    pub preferred_language: Option<String>,
    pub map_slug: Option<String>,
    pub browse_query: Option<String>,
    pub work_count: i64,
    pub with_pub_year: i64,
    pub with_wikidata: i64,
    pub total_words: i64,
    pub min_year: Option<i32>,
    pub max_year: Option<i32>,
}

/// Detailed response for `GET /api/v1/subcorpora/{slug}`.
#[derive(Debug, Clone, Serialize, Deserialize, ToSchema)]
pub struct SubcorpusDetail {
    pub summary: SubcorpusSummary,
    pub works: Page<Work>,
}

const RAW_SUBCORPORA: &[&str] = &[
    include_str!("../../../subcorpora/harvard-classics.json"),
    include_str!("../../../subcorpora/british-novels.json"),
    include_str!("../../../subcorpora/women-novelists.json"),
    include_str!("../../../subcorpora/english-novels.json"),
    include_str!("../../../subcorpora/gothic-and-scifi.json"),
    include_str!("../../../subcorpora/detective-mystery.json"),
    include_str!("../../../subcorpora/shakespeare.json"),
];

/// Return all curated & declarative featured subcorpus definitions embedded in the binary.
pub fn featured_subcorpora() -> &'static [SubcorpusSpec] {
    static SPECS: OnceLock<Vec<SubcorpusSpec>> = OnceLock::new();
    SPECS.get_or_init(|| {
        RAW_SUBCORPORA
            .iter()
            .map(|raw| {
                serde_json::from_str::<SubcorpusSpec>(raw)
                    .expect("embedded subcorpus JSON manifest must be valid")
            })
            .collect()
    })
}

/// Find a featured subcorpus definition by its URL slug.
pub fn find_subcorpus(slug: &str) -> Option<&'static SubcorpusSpec> {
    let s = slug.trim().to_ascii_lowercase();
    featured_subcorpora().iter().find(|spec| spec.slug == s)
}

/// Build SQL `WHERE` clause and parameter values selecting matching `works w` for a subcorpus.
pub fn build_subcorpus_where(spec: &SubcorpusSpec) -> (String, Vec<Value>) {
    let mut clauses: Vec<String> = Vec::new();
    let mut values: Vec<Value> = Vec::new();

    if spec.kind == "curated" {
        if spec.work_ids.is_empty() {
            return ("WHERE 1 = 0".to_string(), values);
        }
        let placeholders = vec!["?"; spec.work_ids.len()].join(", ");
        clauses.push(format!("w.work_id IN ({placeholders})"));
        for wid in &spec.work_ids {
            values.push(Value::Text(wid.clone()));
        }
        if let Some(ref lang) = spec.preferred_language {
            clauses.push(
                "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?))"
                    .to_string(),
            );
            values.push(Value::Text(lang.clone()));
        }
        return (format!("WHERE {}", clauses.join(" AND ")), values);
    }

    let Some(ref f) = spec.filter else {
        return (String::new(), values);
    };

    if let Some(ref lang) = f.lang {
        if let Some(min_w) = f.min_words {
            clauses.push(
                "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?) AND m.word_count >= ?)"
                    .to_string(),
            );
            values.push(Value::Text(lang.clone()));
            values.push(Value::Integer(min_w));
        } else {
            clauses.push(
                "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER(?))"
                    .to_string(),
            );
            values.push(Value::Text(lang.clone()));
        }
    } else if let Some(min_w) = f.min_words {
        clauses.push(
            "EXISTS (SELECT 1 FROM manifestations m WHERE m.work_id = w.work_id AND m.word_count >= ?)"
                .to_string(),
        );
        values.push(Value::Integer(min_w));
    }

    if f.exclude_partial_volumes {
        // Filter out split multi-volume parts (e.g., "Vol. 1", "Volume II", "Part 2") while keeping complete works.
        clauses.push(
            "(LOWER(w.title) NOT LIKE '%vol. %'
              AND LOWER(w.title) NOT LIKE '%vol %'
              AND LOWER(w.title) NOT LIKE '%volume %'
              AND LOWER(w.title) NOT LIKE '%part 1%'
              AND LOWER(w.title) NOT LIKE '%part 2%'
              AND LOWER(w.title) NOT LIKE '%part 3%'
              AND LOWER(w.title) NOT LIKE '%part i%'
              AND LOWER(w.title) NOT LIKE '%tome %'
              AND LOWER(w.title) NOT LIKE '%(of %'
              AND LOWER(w.title) NOT LIKE '%book 1%'
              AND LOWER(w.title) NOT LIKE '%book 2%')"
                .to_string(),
        );
    }

    // LCC prefixes OR author nationalities (union, matching British Novels rule)
    if !f.lcc_prefixes.is_empty() || !f.author_nationalities.is_empty() {
        let mut or_parts: Vec<String> = Vec::new();
        for pref in &f.lcc_prefixes {
            or_parts.push(
                "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'lcc' AND ws.value LIKE ?)"
                    .to_string(),
            );
            values.push(Value::Text(format!("{pref}%")));
        }
        if !f.author_nationalities.is_empty() {
            let mut nat_ors = Vec::new();
            for nat in &f.author_nationalities {
                nat_ors.push("LOWER(a.nationality) LIKE LOWER(?)".to_string());
                values.push(Value::Text(format!("%{nat}%")));
            }
            or_parts.push(format!(
                "EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND ({}))",
                nat_ors.join(" OR ")
            ));
        }
        clauses.push(format!("({})", or_parts.join(" OR ")));
    }

    if let Some(ref gender) = f.author_gender {
        clauses.push(
            "EXISTS (SELECT 1 FROM work_agents wa JOIN agents a ON a.agent_id = wa.agent_id WHERE wa.work_id = w.work_id AND wa.role = 'creator' AND LOWER(a.gender) = LOWER(?))"
                .to_string(),
        );
        values.push(Value::Text(gender.clone()));
    }

    if f.require_fiction {
        clauses.push(
            "(EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
                (ws.scheme = 'form' AND LOWER(ws.value) IN ('novel', 'fiction', 'novella'))
                OR (ws.scheme = 'lcsh'
                    AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%non fiction%'
                    AND LOWER(ws.value) NOT LIKE '%history and criticism%'
                    AND LOWER(ws.value) NOT LIKE '%-- technique%'
                    AND LOWER(ws.value) NOT LIKE '%fiction -- authorship%'
                    AND LOWER(ws.value) NOT LIKE '%-- bibliography%'
                    AND LOWER(ws.value) NOT LIKE '%-- bibliographies%'
                    AND LOWER(ws.value) NOT LIKE '%-- dictionaries%'
                    AND LOWER(ws.value) NOT LIKE '%-- indexes%'
                    AND LOWER(ws.value) NOT LIKE '%-- study and teaching%'
                    AND LOWER(ws.value) NOT LIKE '%-- periodicals%'
                    AND LOWER(ws.value) NOT LIKE '%novelists%'
                    AND LOWER(ws.value) NOT LIKE '%novelty%')
                OR (ws.scheme = 'genre'
                    AND (LOWER(ws.value) LIKE '%novel%' OR LOWER(ws.value) LIKE '%fiction%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%non fiction%')
                OR (ws.scheme = 'bookshelf'
                    AND (LOWER(ws.value) LIKE '%fiction%' OR LOWER(ws.value) LIKE '%novel%')
                    AND LOWER(ws.value) NOT LIKE '%non-fiction%'
                    AND LOWER(ws.value) NOT LIKE '%nonfiction%'
                    AND LOWER(ws.value) NOT LIKE '%non fiction%')
            ))
            AND NOT EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND (
                (ws.scheme IN ('genre', 'bookshelf')
                    AND (LOWER(ws.value) LIKE '%non-fiction%'
                         OR LOWER(ws.value) LIKE '%nonfiction%'
                         OR LOWER(ws.value) LIKE '%non fiction%'
                         OR LOWER(ws.value) IN (
                             'category: encyclopedias/dictionaries/reference',
                             'category: how to ...',
                             'category: cooking & drinking',
                             'category: law & criminology',
                             'category: teaching & education'
                         )))
                OR (ws.scheme = 'lcsh'
                    AND (LOWER(ws.value) LIKE '%history and criticism%'
                         OR LOWER(ws.value) LIKE '%fiction -- technique%'
                         OR LOWER(ws.value) LIKE '%fiction -- authorship%'
                         OR LOWER(ws.value) LIKE '%fiction -- dictionaries%'
                         OR LOWER(ws.value) LIKE '%fiction -- bibliography%'))
                OR (ws.scheme = 'ml_form' AND LOWER(ws.value) = 'nonfiction')
            )))"
            .to_string(),
        );
    }

    if !f.subject_patterns.is_empty() {
        let mut pats = Vec::new();
        for pat in &f.subject_patterns {
            pats.push("LOWER(ws.value) LIKE LOWER(?)".to_string());
            values.push(Value::Text(pat.clone()));
        }
        clauses.push(format!(
            "EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme IN ('lcsh', 'genre', 'bookshelf') AND ({}))",
            pats.join(" OR ")
        ));
    }

    if clauses.is_empty() {
        (String::new(), values)
    } else {
        (format!("WHERE {}", clauses.join(" AND ")), values)
    }
}

impl SqliteIndex {
    /// Compute live summary metrics (work count, pub-year coverage, word count) for a featured subcorpus.
    pub fn subcorpus_summary(&self, spec: &SubcorpusSpec) -> CoreResult<SubcorpusSummary> {
        let (where_sql, values) = build_subcorpus_where(spec);
        let word_subquery = if let Some(ref lang) = spec.preferred_language {
            format!(
                "COALESCE((SELECT MAX(m.word_count) FROM manifestations m WHERE m.work_id = w.work_id AND LOWER(m.language) = LOWER('{}')),
                          (SELECT m.word_count FROM manifestations m WHERE m.manifestation_id = w.best_manifestation_id), 0)",
                lang.replace('\'', "''")
            )
        } else {
            "COALESCE((SELECT m.word_count FROM manifestations m WHERE m.manifestation_id = w.best_manifestation_id), 0)".to_string()
        };

        let sql = format!(
            "SELECT COUNT(*),
                    COALESCE(SUM(CASE WHEN w.original_pub_year IS NOT NULL THEN 1 ELSE 0 END), 0),
                    COALESCE(SUM(CASE WHEN w.wikidata_qid IS NOT NULL THEN 1 ELSE 0 END), 0),
                    COALESCE(SUM({word_subquery}), 0),
                    MIN(w.original_pub_year),
                    MAX(w.original_pub_year)
             FROM works w
             {where_sql}"
        );
        let (work_count, with_pub_year, with_wikidata, total_words, min_year, max_year) =
            self.query_subcorpus_agg(&sql, &values)?;

        Ok(SubcorpusSummary {
            slug: spec.slug.clone(),
            title: spec.title.clone(),
            subtitle: spec.subtitle.clone(),
            provenance: spec.provenance.clone(),
            kind: spec.kind.clone(),
            preferred_language: spec.preferred_language.clone(),
            map_slug: spec.map_slug.clone(),
            browse_query: spec.browse_query.clone(),
            work_count,
            with_pub_year,
            with_wikidata,
            total_words,
            min_year,
            max_year,
        })
    }

    /// Fetch a page of canonical Works belonging to a featured subcorpus.
    pub fn query_subcorpus(
        &self,
        spec: &SubcorpusSpec,
        limit: usize,
        offset: usize,
    ) -> CoreResult<Page<Work>> {
        let (where_sql, values) = build_subcorpus_where(spec);
        let order_sql = if spec.kind == "curated" {
            "ORDER BY COALESCE(w.original_pub_year, 9999) ASC, w.sort_title ASC"
        } else {
            "ORDER BY w.total_downloads DESC, w.work_id ASC"
        };
        self.query_works_by_where(&where_sql, order_sql, &values, limit, offset)
    }

    /// Return all matching `(work_id, manifestation_id)` pairs for a featured subcorpus (used by export/embedding tools).
    pub fn subcorpus_work_ids(&self, slug: &str) -> CoreResult<Vec<String>> {
        let spec = find_subcorpus(slug)
            .ok_or_else(|| CoreError::NotFound(format!("subcorpus `{slug}`")))?;
        let (where_sql, values) = build_subcorpus_where(spec);
        self.query_work_ids_by_where(&where_sql, &values)
    }
}
