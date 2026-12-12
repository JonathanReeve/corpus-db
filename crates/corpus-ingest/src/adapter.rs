use std::collections::HashMap;
use std::path::{Path, PathBuf};

use anyhow::Result;
use corpus_core::{Agent, LicenseInfo, MarkupFormat, QualityTier, Segment, Subject};
use oxrdf::Quad;

/// Kind of content file discovered for a raw corpus record.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RawContentKind {
    Html5,
    LegacyHtml,
    PlainText,
    TeiP5,
}

/// Discovered raw record on disk from an upstream corpus mirror.
#[derive(Debug, Clone)]
pub struct RawRecord {
    pub source_id: String,
    pub record_id: String,
    pub metadata_path: Option<PathBuf>,
    pub content_path: Option<PathBuf>,
    pub content_kind: Option<RawContentKind>,
}

/// Source-extracted metadata prior to cross-corpus reconciliation and enrichment.
#[derive(Debug, Clone)]
pub struct SourceMetadata {
    pub source_id: String,
    pub source_record_id: String,
    pub source_url: Option<String>,
    pub title: String,
    pub language: String,
    pub agents: Vec<(Agent, String)>,
    pub subjects: Vec<Subject>,
    pub description: Option<String>,
    pub issued_date: Option<String>,
    pub downloads: i64,
    /// `None` if the work is NOT eligible for inclusion (e.g., copyrighted / non-US-PD).
    pub license: Option<LicenseInfo>,
    pub original_pub_year: Option<i32>,
    pub wikidata_qid: Option<String>,
    pub openlibrary_key: Option<String>,
    /// Book-level Wikipedia URL extracted from source metadata (e.g. PG `dcterms:description`).
    pub wikipedia_url: Option<String>,
    /// Author-level Wikipedia URLs keyed by `agent_id` (e.g. PG `pgterms:webpage`).
    pub agent_wikipedia_urls: HashMap<String, String>,
    /// Source-specific RDF quads placed in `<urn:corpus:<source_id>>`.
    pub raw_quads: Vec<Quad>,
}

/// Extracted clean representations and structural segments for a manifestation.
#[derive(Debug, Clone)]
pub struct ExtractedText {
    pub raw_bytes: Vec<u8>,
    pub clean_html: String,
    pub plain_text: String,
    pub tei_xml: Option<String>,
    pub segments: Vec<Segment>,
    pub markup_format: MarkupFormat,
    pub quality_tier: QualityTier,
    pub word_count: i64,
    pub char_count: i64,
    pub chapter_count: i64,
    pub has_verse: bool,
    pub has_drama: bool,
    pub has_paratext: bool,
    pub minhash_hex: String,
}

/// Pluggable multi-corpus adapter trait.
/// v2.0 ships with `GutenbergAdapter`; Phase 2+ adds Standard Ebooks, TCP, DraCor, ELTeC, etc.
pub trait CorpusAdapter: Send + Sync {
    fn source_id(&self) -> &'static str;
    fn discover(&self, source_dir: &Path) -> Result<Vec<RawRecord>>;
    fn parse_metadata(&self, raw: &RawRecord) -> Result<SourceMetadata>;
    fn extract_representations(&self, raw: &RawRecord) -> Result<ExtractedText>;
}
