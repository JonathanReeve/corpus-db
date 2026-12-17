use std::collections::BTreeMap;

use chrono::{DateTime, Utc};
use serde::{Deserialize, Serialize};
use utoipa::ToSchema;

/// Broad license category for convenient API filtering (`?license=permissive`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, ToSchema)]
#[serde(rename_all = "snake_case")]
pub enum LicenseCategory {
    Permissive,
    Copyleft,
    NonCommercial,
}

impl LicenseCategory {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::Permissive => "permissive",
            Self::Copyleft => "copyleft",
            Self::NonCommercial => "non_commercial",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "permissive" => Some(Self::Permissive),
            "copyleft" => Some(Self::Copyleft),
            "non_commercial" | "non-commercial" | "nc" => Some(Self::NonCommercial),
            _ => None,
        }
    }
}

/// License metadata attached to each manifestation.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct LicenseInfo {
    pub spdx_id: String,
    pub category: LicenseCategory,
    pub us_public_domain: bool,
    pub rights_statement: Option<String>,
}

impl LicenseInfo {
    pub fn us_public_domain(rights_statement: Option<String>) -> Self {
        Self {
            spdx_id: "LicenseRef-US-Public-Domain".to_string(),
            category: LicenseCategory::Permissive,
            us_public_domain: true,
            rights_statement,
        }
    }

    pub fn cc0(rights_statement: Option<String>) -> Self {
        Self {
            spdx_id: "CC0-1.0".to_string(),
            category: LicenseCategory::Permissive,
            us_public_domain: true,
            rights_statement,
        }
    }

    /// Parse Project Gutenberg `dcterms:rights` into a `LicenseInfo`.
    /// Returns `None` if the text is NOT clearly in the US Public Domain.
    pub fn from_pg_rights(rights: &str) -> Option<Self> {
        let lower = rights.trim().to_ascii_lowercase();
        if lower.contains("copyrighted") || lower.contains("not in the public domain") {
            return None;
        }
        if lower.contains("public domain in the usa")
            || lower.contains("public domain in the u.s.")
            || lower == "public domain"
        {
            return Some(Self::us_public_domain(Some(rights.trim().to_string())));
        }
        None
    }
}

/// Source quality tier for ranking manifestations of the same Work.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize, ToSchema,
)]
#[serde(rename_all = "snake_case")]
pub enum QualityTier {
    PlainText,
    LegacyPgHtml,
    DpHtml5,
    GoldSeXhtml,
    GoldTei,
}

impl QualityTier {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::GoldTei => "gold_tei",
            Self::GoldSeXhtml => "gold_se_xhtml",
            Self::DpHtml5 => "dp_html5",
            Self::LegacyPgHtml => "legacy_pg_html",
            Self::PlainText => "plain_text",
        }
    }

    pub fn rank(&self) -> i32 {
        match self {
            Self::GoldTei => 50,
            Self::GoldSeXhtml => 45,
            Self::DpHtml5 => 35,
            Self::LegacyPgHtml => 20,
            Self::PlainText => 10,
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "gold_tei" => Some(Self::GoldTei),
            "gold_se_xhtml" => Some(Self::GoldSeXhtml),
            "dp_html5" => Some(Self::DpHtml5),
            "legacy_pg_html" => Some(Self::LegacyPgHtml),
            "plain_text" => Some(Self::PlainText),
            _ => None,
        }
    }
}

/// Source markup format.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, ToSchema)]
#[serde(rename_all = "snake_case")]
pub enum MarkupFormat {
    TeiP5,
    Xhtml5,
    Html5,
    LegacyHtml,
    PlainText,
}

impl MarkupFormat {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::TeiP5 => "tei_p5",
            Self::Xhtml5 => "xhtml5",
            Self::Html5 => "html5",
            Self::LegacyHtml => "legacy_html",
            Self::PlainText => "plain_text",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "tei_p5" => Some(Self::TeiP5),
            "xhtml5" => Some(Self::Xhtml5),
            "html5" => Some(Self::Html5),
            "legacy_html" => Some(Self::LegacyHtml),
            "plain_text" => Some(Self::PlainText),
            _ => None,
        }
    }
}

/// Structural literary division (separates paratext from bodymatter).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, ToSchema)]
#[serde(rename_all = "snake_case")]
pub enum SegmentDivision {
    Frontmatter,
    Bodymatter,
    Backmatter,
}

impl SegmentDivision {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::Frontmatter => "frontmatter",
            Self::Bodymatter => "bodymatter",
            Self::Backmatter => "backmatter",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "frontmatter" => Some(Self::Frontmatter),
            "bodymatter" => Some(Self::Bodymatter),
            "backmatter" => Some(Self::Backmatter),
            _ => None,
        }
    }
}

/// Fine-grained structural segment kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize, ToSchema)]
#[serde(rename_all = "snake_case")]
pub enum SegmentKind {
    Chapter,
    Preface,
    Dedication,
    Toc,
    Act,
    Scene,
    Poem,
    Letter,
    Appendix,
    Footnote,
    Section,
    Body,
}

impl SegmentKind {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::Chapter => "chapter",
            Self::Preface => "preface",
            Self::Dedication => "dedication",
            Self::Toc => "toc",
            Self::Act => "act",
            Self::Scene => "scene",
            Self::Poem => "poem",
            Self::Letter => "letter",
            Self::Appendix => "appendix",
            Self::Footnote => "footnote",
            Self::Section => "section",
            Self::Body => "body",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "chapter" => Some(Self::Chapter),
            "preface" => Some(Self::Preface),
            "dedication" => Some(Self::Dedication),
            "toc" => Some(Self::Toc),
            "act" => Some(Self::Act),
            "scene" => Some(Self::Scene),
            "poem" => Some(Self::Poem),
            "letter" => Some(Self::Letter),
            "appendix" => Some(Self::Appendix),
            "footnote" => Some(Self::Footnote),
            "section" => Some(Self::Section),
            "body" => Some(Self::Body),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct Agent {
    pub agent_id: String,
    pub name: String,
    pub sort_name: String,
    pub birth_year: Option<i32>,
    pub death_year: Option<i32>,
    pub wikidata_qid: Option<String>,
    pub viaf_id: Option<String>,
    pub gender: Option<String>,
    pub nationality: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct WorkAgent {
    pub agent: Agent,
    pub role: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, ToSchema)]
pub struct Subject {
    pub scheme: String,
    pub value: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct Work {
    pub work_id: String,
    pub title: String,
    pub sort_title: String,
    pub original_pub_year: Option<i32>,
    pub wikidata_qid: Option<String>,
    pub openlibrary_key: Option<String>,
    pub viaf_id: Option<String>,
    pub primary_language: Option<String>,
    pub description: Option<String>,
    pub best_manifestation_id: Option<String>,
    pub best_quality_rank: i32,
    pub total_downloads: i64,
    pub agents: Vec<WorkAgent>,
    pub subjects: Vec<Subject>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct Expression {
    pub expression_id: String,
    pub work_id: String,
    pub language: String,
    pub translator: Option<String>,
    pub spelling_variant: Option<String>,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct ManifestationBlobs {
    pub raw_sha256: Option<String>,
    pub clean_html_sha256: Option<String>,
    pub plain_text_sha256: Option<String>,
    pub segments_sha256: Option<String>,
    pub tei_sha256: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct Manifestation {
    pub manifestation_id: String,
    pub expression_id: String,
    pub work_id: String,
    pub source_id: String,
    pub source_record_id: String,
    pub source_url: Option<String>,
    pub title: String,
    pub language: String,
    pub license_spdx: String,
    pub license_category: LicenseCategory,
    pub us_public_domain: bool,
    pub rights_statement: Option<String>,
    pub markup_format: MarkupFormat,
    pub quality_tier: QualityTier,
    pub quality_rank: i32,
    pub word_count: i64,
    pub char_count: i64,
    pub chapter_count: i64,
    pub has_verse: bool,
    pub has_drama: bool,
    pub has_paratext: bool,
    pub minhash_hex: Option<String>,
    pub issued_date: Option<String>,
    pub downloads: i64,
    pub blobs: ManifestationBlobs,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct SegmentSummary {
    pub segment_idx: i64,
    pub division: SegmentDivision,
    pub kind: SegmentKind,
    pub title: Option<String>,
    pub word_count: i64,
    pub char_offset: i64,
    pub char_len: i64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct Segment {
    pub segment_idx: i64,
    pub division: SegmentDivision,
    pub kind: SegmentKind,
    pub title: Option<String>,
    pub word_count: i64,
    pub char_offset: i64,
    pub char_len: i64,
    pub text: String,
    pub html: Option<String>,
    pub page_numbers: Vec<String>,
}

impl Segment {
    pub fn summary(&self) -> SegmentSummary {
        SegmentSummary {
            segment_idx: self.segment_idx,
            division: self.division,
            kind: self.kind,
            title: self.title.clone(),
            word_count: self.word_count,
            char_offset: self.char_offset,
            char_len: self.char_len,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct WorkDetail {
    pub work: Work,
    pub manifestations: Vec<Manifestation>,
}

impl WorkDetail {
    /// Emit Schema.org JSON-LD (`application/ld+json`) for public discoverability.
    pub fn to_jsonld(&self, base_url: &str) -> serde_json::Value {
        let base = base_url.trim_end_matches('/');
        let authors: Vec<serde_json::Value> = self
            .work
            .agents
            .iter()
            .filter(|a| a.role == "creator")
            .map(|a| {
                let mut obj = serde_json::json!({
                    "@type": "Person",
                    "name": a.agent.name,
                });
                if let Some(qid) = &a.agent.wikidata_qid {
                    obj["sameAs"] =
                        serde_json::json!(format!("https://www.wikidata.org/entity/{qid}"));
                }
                obj
            })
            .collect();

        let same_as: Vec<String> = self
            .work
            .wikidata_qid
            .iter()
            .map(|q| format!("https://www.wikidata.org/entity/{q}"))
            .chain(
                self.work
                    .openlibrary_key
                    .iter()
                    .map(|k| format!("https://openlibrary.org{k}")),
            )
            .collect();

        let keywords: Vec<&str> = self
            .work
            .subjects
            .iter()
            .map(|s| s.value.as_str())
            .collect();

        let editions: Vec<serde_json::Value> = self
            .manifestations
            .iter()
            .map(|m| {
                serde_json::json!({
                    "@type": "Book",
                    "@id": format!("{base}/api/v1/manifestations/{}", m.manifestation_id),
                    "name": m.title,
                    "inLanguage": m.language,
                    "license": m.license_spdx,
                    "wordCount": m.word_count,
                })
            })
            .collect();

        serde_json::json!({
            "@context": "https://schema.org",
            "@type": "Book",
            "@id": format!("{base}/api/v1/works/{}", self.work.work_id),
            "identifier": self.work.work_id,
            "name": self.work.title,
            "author": authors,
            "inLanguage": self.work.primary_language,
            "datePublished": self.work.original_pub_year.map(|y| y.to_string()),
            "description": self.work.description,
            "keywords": keywords,
            "sameAs": same_as,
            "workExample": editions,
        })
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct ManifestationDetail {
    pub manifestation: Manifestation,
    pub work_title: String,
    pub agents: Vec<WorkAgent>,
    pub subjects: Vec<Subject>,
    pub toc: Vec<SegmentSummary>,
}

/// Deserialize optional numeric query params gracefully when HTML forms submit empty strings (`?year_min=`).
fn deserialize_opt_i32<'de, D>(deserializer: D) -> Result<Option<i32>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum StrOrInt {
        Int(i32),
        Str(String),
    }
    match Option::<StrOrInt>::deserialize(deserializer)? {
        None => Ok(None),
        Some(StrOrInt::Int(v)) => Ok(Some(v)),
        Some(StrOrInt::Str(s)) => {
            let t = s.trim();
            if t.is_empty() {
                Ok(None)
            } else {
                t.parse::<i32>().map(Some).map_err(serde::de::Error::custom)
            }
        }
    }
}

fn deserialize_opt_usize<'de, D>(deserializer: D) -> Result<Option<usize>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    #[derive(Deserialize)]
    #[serde(untagged)]
    enum StrOrUsize {
        Num(usize),
        Str(String),
    }
    match Option::<StrOrUsize>::deserialize(deserializer)? {
        None => Ok(None),
        Some(StrOrUsize::Num(v)) => Ok(Some(v)),
        Some(StrOrUsize::Str(s)) => {
            let t = s.trim();
            if t.is_empty() {
                Ok(None)
            } else {
                t.parse::<usize>()
                    .map(Some)
                    .map_err(serde::de::Error::custom)
            }
        }
    }
}

/// Filter parameters for `GET /api/v1/works` and `/browse`.
#[derive(Debug, Clone, Default, Serialize, Deserialize, ToSchema)]
pub struct WorksFilter {
    /// Combined title-or-author search query.
    pub q: Option<String>,
    pub author: Option<String>,
    pub title: Option<String>,
    pub lcc: Option<String>,
    pub lcsh: Option<String>,
    pub lang: Option<String>,
    #[serde(default, deserialize_with = "deserialize_opt_i32")]
    pub year_min: Option<i32>,
    #[serde(default, deserialize_with = "deserialize_opt_i32")]
    pub year_max: Option<i32>,
    pub genre: Option<String>,
    pub setting: Option<String>,
    pub license: Option<String>,
    pub quality: Option<String>,
    pub source: Option<String>,
    pub cursor: Option<String>,
    #[serde(default, deserialize_with = "deserialize_opt_usize")]
    pub limit: Option<usize>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct LabeledCount {
    pub label: String,
    pub count: i64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct WorkMetric {
    pub work_id: String,
    pub manifestation_id: String,
    pub title: String,
    pub author: String,
    pub value: i64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct EnrichmentCoverage {
    pub total_works: i64,
    pub with_openlibrary: i64,
    pub with_wikidata: i64,
    pub with_pub_year: i64,
    pub total_agents: i64,
    pub agents_with_wikidata: i64,
    pub agents_with_gender: i64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct CorpusCharts {
    pub top_by_chapters: Vec<WorkMetric>,
    pub chapter_buckets: Vec<LabeledCount>,
    pub top_by_words: Vec<WorkMetric>,
    pub word_buckets: Vec<LabeledCount>,
    pub by_decade: Vec<LabeledCount>,
    pub top_languages: Vec<LabeledCount>,
    pub top_lcc: Vec<LabeledCount>,
    pub top_genres: Vec<LabeledCount>,
    pub quality_tiers: Vec<LabeledCount>,
    #[serde(default)]
    pub tei_sources: Vec<LabeledCount>,
    #[serde(default)]
    pub tei_words_by_source: Vec<LabeledCount>,
    pub author_genders: Vec<LabeledCount>,
    pub coverage: EnrichmentCoverage,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct Page<T> {
    pub items: Vec<T>,
    pub next_cursor: Option<String>,
    pub total_estimate: i64,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, ToSchema)]
pub struct SearchHit {
    pub manifestation_id: String,
    pub work_id: String,
    pub title: String,
    pub authors: String,
    pub language: String,
    pub quality_tier: QualityTier,
    pub license_spdx: String,
    pub rank: f64,
    pub snippet: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct FacetBucket {
    pub value: String,
    pub count: i64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct SnapshotStats {
    pub snapshot_id: String,
    pub built_at: String,
    pub work_count: i64,
    pub manifestation_count: i64,
    pub agent_count: i64,
    pub total_words: i64,
    #[serde(default)]
    pub tei_count: i64,
    #[serde(default)]
    pub tei_words: i64,
    #[serde(default)]
    pub tei_work_count: i64,
}

/// Immutable snapshot manifest written to `releases/<timestamp>/manifest.json`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, ToSchema)]
pub struct SnapshotManifest {
    pub snapshot_id: String,
    pub built_at: DateTime<Utc>,
    pub schema_version: u32,
    pub sources: Vec<String>,
    pub work_count: u64,
    pub manifestation_count: u64,
    pub triple_count: u64,
    pub blob_count: u64,
    pub files: BTreeMap<String, String>,
}

/// Normalize a title for alphabetical sorting (strips leading English/French articles).
pub fn normalize_sort_title(title: &str) -> String {
    let trimmed = title.trim();
    let lower = trimmed.to_ascii_lowercase();
    for prefix in ["the ", "a ", "an ", "le ", "la ", "les ", "l'"] {
        if let Some(rest) = lower.strip_prefix(prefix) {
            return rest.trim().to_string();
        }
    }
    lower
}
