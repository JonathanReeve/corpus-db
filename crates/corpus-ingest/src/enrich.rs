use std::collections::{HashMap, HashSet};
use std::fs::File;
use std::io::{BufRead, BufReader};
use std::path::Path;

use anyhow::{Context, Result};
use corpus_core::rdf::ns;
use corpus_core::{Subject, Work};
use flate2::read::GzDecoder;
use oxrdf::{GraphName, Literal, NamedNode, Quad, Subject as RdfSubject, Term};
use serde::{Deserialize, Serialize};
use tracing::info;

/// Offline Wikidata enrichment record keyed by Project Gutenberg ID (`P2034`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WikidataRecord {
    pub pg_id: String,
    pub work_qid: String,
    pub original_pub_year: Option<i32>,
    #[serde(default)]
    pub genres: Vec<String>,
    #[serde(default)]
    pub settings: Vec<String>,
    #[serde(default)]
    pub characters: Vec<String>,
    pub author_qid: Option<String>,
    pub author_gender: Option<String>,
    pub author_nationality: Option<String>,
    pub viaf_id: Option<String>,
}

#[derive(Debug, Default, Clone)]
pub struct WikidataEnricher {
    by_pg_id: HashMap<String, WikidataRecord>,
}

impl WikidataEnricher {
    /// Load newline-delimited JSON (`*.ndjson` or `*.ndjson.gz`).
    pub fn from_ndjson(path: &Path) -> Result<Self> {
        let reader = open_maybe_gz(path)?;
        let mut by_pg_id = HashMap::new();
        for (line_no, line_res) in reader.lines().enumerate() {
            let line = line_res?;
            let trimmed = line.trim();
            if trimmed.is_empty() {
                continue;
            }
            let rec: WikidataRecord = serde_json::from_str(trimmed).with_context(|| {
                format!(
                    "invalid Wikidata NDJSON at {}:{}",
                    path.display(),
                    line_no + 1
                )
            })?;
            by_pg_id.insert(rec.pg_id.clone(), rec);
        }
        info!(count = by_pg_id.len(), path = %path.display(), "loaded Wikidata enrichment records");
        Ok(Self { by_pg_id })
    }

    pub fn lookup_pg(&self, pg_id: &str) -> Option<&WikidataRecord> {
        self.by_pg_id.get(pg_id)
    }

    /// Apply Wikidata enrichment to a canonical `Work` and emit provenance quads in `<urn:corpus:wikidata>`.
    pub fn enrich_work(&self, pg_id: &str, work: &mut Work) -> Vec<Quad> {
        let Some(rec) = self.by_pg_id.get(pg_id) else {
            return Vec::new();
        };

        work.wikidata_qid = Some(rec.work_qid.clone());
        if work.original_pub_year.is_none() {
            work.original_pub_year = rec.original_pub_year;
        }
        if work.viaf_id.is_none() {
            work.viaf_id = rec.viaf_id.clone();
        }

        if let Some(first_creator) = work.agents.iter_mut().find(|a| a.role == "creator") {
            if first_creator.agent.wikidata_qid.is_none() {
                first_creator.agent.wikidata_qid = rec.author_qid.clone();
            }
            if first_creator.agent.gender.is_none() {
                first_creator.agent.gender = rec.author_gender.clone();
            }
            if first_creator.agent.nationality.is_none() {
                first_creator.agent.nationality = rec.author_nationality.clone();
            }
            if first_creator.agent.viaf_id.is_none() {
                first_creator.agent.viaf_id = rec.viaf_id.clone();
            }
        }

        let mut existing: HashSet<(String, String)> = work
            .subjects
            .iter()
            .map(|s| (s.scheme.clone(), s.value.clone()))
            .collect();

        for g in &rec.genres {
            if existing.insert(("genre".to_string(), g.clone())) {
                work.subjects.push(Subject {
                    scheme: "genre".to_string(),
                    value: g.clone(),
                });
            }
        }
        for s in &rec.settings {
            if existing.insert(("setting".to_string(), s.clone())) {
                work.subjects.push(Subject {
                    scheme: "setting".to_string(),
                    value: s.clone(),
                });
            }
        }
        for c in &rec.characters {
            if existing.insert(("character".to_string(), c.clone())) {
                work.subjects.push(Subject {
                    scheme: "character".to_string(),
                    value: c.clone(),
                });
            }
        }

        // Emit provenance quads into `<urn:corpus:wikidata>`
        let mut quads = Vec::new();
        if let (Ok(g), Ok(wd_node), Ok(p_pg), Ok(p_genre), Ok(p_setting)) = (
            NamedNode::new(ns::GRAPH_WIKIDATA),
            NamedNode::new(format!("{}{}", ns::WD, rec.work_qid)),
            NamedNode::new("http://www.wikidata.org/prop/direct/P2034"),
            NamedNode::new("http://www.wikidata.org/prop/direct/P136"),
            NamedNode::new("http://www.wikidata.org/prop/direct/P840"),
        ) {
            let graph = GraphName::NamedNode(g);
            let subj = RdfSubject::NamedNode(wd_node);
            quads.push(Quad::new(
                subj.clone(),
                p_pg,
                Term::Literal(Literal::new_simple_literal(pg_id)),
                graph.clone(),
            ));
            for genre in &rec.genres {
                quads.push(Quad::new(
                    subj.clone(),
                    p_genre.clone(),
                    Term::Literal(Literal::new_simple_literal(genre)),
                    graph.clone(),
                ));
            }
            for setting in &rec.settings {
                quads.push(Quad::new(
                    subj.clone(),
                    p_setting.clone(),
                    Term::Literal(Literal::new_simple_literal(setting)),
                    graph.clone(),
                ));
            }
        }
        quads
    }
}

/// Extracted fields from an Open Library works dump (`ol_dump_works_latest.txt.gz`).
#[derive(Debug, Clone, Deserialize)]
pub struct OpenLibraryWork {
    pub key: String,
    pub title: Option<String>,
    pub first_publish_date: Option<String>,
    #[serde(default)]
    pub subject_places: Vec<String>,
    #[serde(default)]
    pub subject_times: Vec<String>,
    #[serde(default)]
    pub subjects: Vec<String>,
    #[serde(default)]
    pub lc_classifications: Vec<String>,
}

#[derive(Debug, Default, Clone)]
pub struct OpenLibraryEnricher {
    by_norm_title: HashMap<String, OpenLibraryWork>,
}

impl OpenLibraryEnricher {
    /// Stream an Open Library works dump (`.tsv` or `.txt.gz`), optionally filtering to only
    /// normalized titles in `wanted_titles` so loading a 2.4 GB dump uses minimal RAM!
    pub fn from_works_dump(path: &Path, wanted_titles: Option<&HashSet<String>>) -> Result<Self> {
        let reader = open_maybe_gz(path)?;
        let mut by_norm_title = HashMap::new();

        for line_res in reader.lines() {
            let line = line_res?;
            // Format: `/type/work \t /works/OL...W \t rev \t timestamp \t {json}`
            let mut cols = line.splitn(5, '\t');
            let Some(rec_type) = cols.next() else {
                continue;
            };
            if rec_type != "/type/work" {
                continue;
            }
            let _key = cols.next();
            let _rev = cols.next();
            let _ts = cols.next();
            let Some(json_str) = cols.next() else {
                continue;
            };

            let Ok(ol_work) = serde_json::from_str::<OpenLibraryWork>(json_str) else {
                continue;
            };
            let Some(ref title) = ol_work.title else {
                continue;
            };
            let norm = normalize_title_key(title);
            if norm.is_empty() {
                continue;
            }
            if let Some(wanted) = wanted_titles
                && !wanted.contains(&norm)
            {
                continue;
            }
            // Prefer entries that have richer metadata (`first_publish_date` or `subject_places`).
            let is_richer = ol_work.first_publish_date.is_some()
                || !ol_work.subject_places.is_empty()
                || !ol_work.lc_classifications.is_empty();
            match by_norm_title.get(&norm) {
                None => {
                    by_norm_title.insert(norm, ol_work);
                }
                Some(existing)
                    if is_richer
                        && existing.first_publish_date.is_none()
                        && existing.subject_places.is_empty() =>
                {
                    by_norm_title.insert(norm, ol_work);
                }
                _ => {}
            }
        }

        info!(
            matched = by_norm_title.len(),
            path = %path.display(),
            "loaded Open Library works enrichment records"
        );
        Ok(Self { by_norm_title })
    }

    pub fn enrich_work(&self, work: &mut Work) -> Vec<Quad> {
        let key = normalize_title_key(&work.title);
        let Some(ol) = self.by_norm_title.get(&key) else {
            return Vec::new();
        };

        work.openlibrary_key = Some(ol.key.clone());
        if work.original_pub_year.is_none() {
            work.original_pub_year = ol
                .first_publish_date
                .as_deref()
                .and_then(extract_four_digit_year);
        }

        let mut existing: HashSet<(String, String)> = work
            .subjects
            .iter()
            .map(|s| (s.scheme.clone(), s.value.clone()))
            .collect();

        for place in &ol.subject_places {
            if existing.insert(("subject_place".to_string(), place.clone())) {
                work.subjects.push(Subject {
                    scheme: "subject_place".to_string(),
                    value: place.clone(),
                });
            }
        }
        for time in &ol.subject_times {
            if existing.insert(("subject_time".to_string(), time.clone())) {
                work.subjects.push(Subject {
                    scheme: "subject_time".to_string(),
                    value: time.clone(),
                });
            }
        }
        for lcc in &ol.lc_classifications {
            if existing.insert(("lcc".to_string(), lcc.clone())) {
                work.subjects.push(Subject {
                    scheme: "lcc".to_string(),
                    value: lcc.clone(),
                });
            }
        }
        for subj in &ol.subjects {
            if existing.insert(("ol_subject".to_string(), subj.clone())) {
                work.subjects.push(Subject {
                    scheme: "ol_subject".to_string(),
                    value: subj.clone(),
                });
            }
        }

        let mut quads = Vec::new();
        if let (Ok(g), Ok(ol_node), Ok(p_title)) = (
            NamedNode::new(ns::GRAPH_OPENLIBRARY),
            NamedNode::new(format!("https://openlibrary.org{}", ol.key)),
            NamedNode::new(format!("{}title", ns::DCTERMS)),
        ) {
            quads.push(Quad::new(
                RdfSubject::NamedNode(ol_node),
                p_title,
                Term::Literal(Literal::new_simple_literal(&work.title)),
                GraphName::NamedNode(g),
            ));
        }
        quads
    }
}

pub fn normalize_title_key(title: &str) -> String {
    title
        .chars()
        .map(|c| {
            if c.is_alphanumeric() {
                c.to_ascii_lowercase()
            } else {
                ' '
            }
        })
        .collect::<String>()
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

fn extract_four_digit_year(s: &str) -> Option<i32> {
    let bytes = s.as_bytes();
    for win in bytes.windows(4) {
        if win.iter().all(|b| b.is_ascii_digit())
            && let Ok(year) = std::str::from_utf8(win).unwrap_or("").parse::<i32>()
            && (1000..=2100).contains(&year)
        {
            return Some(year);
        }
    }
    None
}

fn open_maybe_gz(path: &Path) -> Result<Box<dyn BufRead>> {
    let file = File::open(path).with_context(|| format!("failed to open {}", path.display()))?;
    let is_gz = path
        .extension()
        .and_then(|e| e.to_str())
        .is_some_and(|e| e.eq_ignore_ascii_case("gz"));
    if is_gz {
        Ok(Box::new(BufReader::new(GzDecoder::new(file))))
    } else {
        Ok(Box::new(BufReader::new(file)))
    }
}
