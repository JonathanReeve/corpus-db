use std::collections::{HashMap, HashSet};
use std::fs::File;
use std::io::{BufRead, BufReader};
use std::path::Path;
use std::sync::OnceLock;

use anyhow::{Context, Result};
use corpus_core::rdf::ns;
use corpus_core::{Subject, Work};
use flate2::read::GzDecoder;
use oxrdf::{GraphName, Literal, NamedNode, Quad, Subject as RdfSubject, Term};
use regex::Regex;
use serde::{Deserialize, Serialize};
use tracing::info;

/// Offline Wikidata enrichment record.
/// Supports both work records (matched by `pg_id`, `wikipedia_url`, or `openlibrary_key`)
/// and standalone author records (`record_kind = "author"`, matched by `wikipedia_url`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WikidataRecord {
    #[serde(default)]
    pub record_kind: Option<String>,
    #[serde(default)]
    pub pg_id: Option<String>,
    #[serde(default)]
    pub wikipedia_url: Option<String>,
    #[serde(default)]
    pub openlibrary_key: Option<String>,
    #[serde(default)]
    pub work_qid: String,
    #[serde(default)]
    pub work_label_en: Option<String>,
    #[serde(default)]
    pub original_language: Option<String>,
    pub original_pub_year: Option<i32>,
    #[serde(default)]
    pub genres: Vec<String>,
    #[serde(default)]
    pub settings: Vec<String>,
    #[serde(default)]
    pub characters: Vec<String>,
    #[serde(default)]
    pub motifs: Vec<String>,
    #[serde(default)]
    pub main_subjects: Vec<String>,
    #[serde(default)]
    pub movements: Vec<String>,
    #[serde(default)]
    pub time_periods: Vec<String>,
    #[serde(default)]
    pub forms: Vec<String>,
    pub author_qid: Option<String>,
    pub author_gender: Option<String>,
    pub author_nationality: Option<String>,
    pub viaf_id: Option<String>,
}

#[derive(Debug, Clone)]
pub struct WikidataAuthor {
    pub author_qid: String,
    pub gender: Option<String>,
    pub nationality: Option<String>,
    pub viaf_id: Option<String>,
}

#[derive(Debug, Default, Clone)]
pub struct WikidataEnricher {
    records: Vec<WikidataRecord>,
    by_pg_id: HashMap<String, usize>,
    by_wikipedia_url: HashMap<String, usize>,
    by_ol_key: HashMap<String, usize>,
    authors_by_wikipedia_url: HashMap<String, WikidataAuthor>,
}

impl WikidataEnricher {
    /// Load newline-delimited JSON (`*.ndjson` or `*.ndjson.gz`).
    pub fn from_ndjson(path: &Path) -> Result<Self> {
        let reader = open_maybe_gz(path)?;
        let mut records: Vec<WikidataRecord> = Vec::new();
        let mut by_pg_id = HashMap::new();
        let mut by_wikipedia_url = HashMap::new();
        let mut by_ol_key = HashMap::new();
        let mut authors_by_wikipedia_url = HashMap::new();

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

            if rec.record_kind.as_deref() == Some("author") {
                if let (Some(wp), Some(aqid)) = (&rec.wikipedia_url, &rec.author_qid) {
                    authors_by_wikipedia_url.insert(
                        normalize_wp_url(wp),
                        WikidataAuthor {
                            author_qid: aqid.clone(),
                            gender: rec.author_gender.clone(),
                            nationality: rec.author_nationality.clone(),
                            viaf_id: rec.viaf_id.clone(),
                        },
                    );
                }
                continue;
            }

            let idx = records.len();
            records.push(rec);
            if let Some(pg) = records[idx].pg_id.clone()
                && !pg.is_empty()
            {
                insert_best_work(&mut by_pg_id, pg, idx, &records);
            }
            if let Some(wp) = records[idx].wikipedia_url.clone()
                && !wp.is_empty()
            {
                insert_best_work(&mut by_wikipedia_url, normalize_wp_url(&wp), idx, &records);
            }
            if let Some(ol) = records[idx].openlibrary_key.clone()
                && !ol.is_empty()
            {
                insert_best_work(&mut by_ol_key, normalize_ol_key(&ol), idx, &records);
            }
        }

        info!(
            works = records.len(),
            by_pg = by_pg_id.len(),
            by_wp = by_wikipedia_url.len(),
            by_ol = by_ol_key.len(),
            authors_by_wp = authors_by_wikipedia_url.len(),
            path = %path.display(),
            "loaded Wikidata enrichment records"
        );
        Ok(Self {
            records,
            by_pg_id,
            by_wikipedia_url,
            by_ol_key,
            authors_by_wikipedia_url,
        })
    }

    pub fn lookup_pg(&self, pg_id: &str) -> Option<&WikidataRecord> {
        self.by_pg_id.get(pg_id).map(|&i| &self.records[i])
    }

    /// Multi-key work lookup: compares PG ID (`P2034`/`P629`) and Book Wikipedia URL (picking
    /// the richer canonical Work item over bare Edition items), then falls back to Open Library (`P648`).
    pub fn lookup_work(
        &self,
        pg_id: Option<&str>,
        wikipedia_url: Option<&str>,
        ol_key: Option<&str>,
    ) -> Option<&WikidataRecord> {
        let pg_cand = pg_id
            .and_then(|pg| self.by_pg_id.get(pg))
            .map(|&i| &self.records[i]);
        let wp_cand = wikipedia_url
            .and_then(|wp| self.by_wikipedia_url.get(&normalize_wp_url(wp)))
            .map(|&i| &self.records[i]);

        match (pg_cand, wp_cand) {
            (Some(a), Some(b)) => {
                if work_richness(b) > work_richness(a) {
                    return Some(b);
                }
                return Some(a);
            }
            (Some(a), None) => return Some(a),
            (None, Some(b)) => return Some(b),
            (None, None) => {}
        }

        if let Some(ol) = ol_key
            && let Some(&i) = self.by_ol_key.get(&normalize_ol_key(ol))
        {
            return Some(&self.records[i]);
        }
        None
    }

    /// Apply a matched `WikidataRecord` to a canonical `Work` and emit provenance quads in `<urn:corpus:wikidata>`.
    pub fn enrich_work_record(
        &self,
        rec: &WikidataRecord,
        pg_id: &str,
        work: &mut Work,
    ) -> Vec<Quad> {
        if !rec.work_qid.is_empty() {
            work.wikidata_qid = Some(rec.work_qid.clone());
        }
        if let Some(wd_year) = rec.original_pub_year {
            // Authoritative Wikidata P577/P571 takes precedence over PG MARC edition imprint years,
            // except reject obvious Wikidata typo/vandalism dates (e.g. `67` for Maturin's 1820
            // *Melmoth the Wanderer*) when a single creator was born centuries later.
            let creator_birth = work
                .agents
                .iter()
                .find(|a| a.role == "creator")
                .and_then(|a| a.agent.birth_year);
            let looks_like_wd_typo =
                creator_birth.is_some_and(|b| b >= 1600 && (1..1000).contains(&wd_year));
            if !looks_like_wd_typo {
                work.original_pub_year = Some(wd_year);
            }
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

        for (scheme, values) in [
            ("genre", &rec.genres),
            ("setting", &rec.settings),
            ("character", &rec.characters),
            ("motif", &rec.motifs),
            ("main_subject", &rec.main_subjects),
            ("movement", &rec.movements),
            ("time_period", &rec.time_periods),
            ("form", &rec.forms),
        ] {
            for val in values {
                if existing.insert((scheme.to_string(), val.clone())) {
                    work.subjects.push(Subject {
                        scheme: scheme.to_string(),
                        value: val.clone(),
                    });
                }
            }
        }

        let mut quads = Vec::new();
        if !rec.work_qid.is_empty()
            && let (Ok(g), Ok(wd_node), Ok(p_pg)) = (
                NamedNode::new(ns::GRAPH_WIKIDATA),
                NamedNode::new(format!("{}{}", ns::WD, rec.work_qid)),
                NamedNode::new("http://www.wikidata.org/prop/direct/P2034"),
            )
        {
            let graph = GraphName::NamedNode(g);
            let subj = RdfSubject::NamedNode(wd_node);
            quads.push(Quad::new(
                subj.clone(),
                p_pg,
                Term::Literal(Literal::new_simple_literal(pg_id)),
                graph.clone(),
            ));
            for (prop_id, values) in [
                ("P136", &rec.genres),
                ("P840", &rec.settings),
                ("P674", &rec.characters),
                ("P6962", &rec.motifs),
                ("P921", &rec.main_subjects),
                ("P135", &rec.movements),
                ("P2408", &rec.time_periods),
                ("P7937", &rec.forms),
            ] {
                if let Ok(pred) =
                    NamedNode::new(format!("http://www.wikidata.org/prop/direct/{prop_id}"))
                {
                    for val in values {
                        quads.push(Quad::new(
                            subj.clone(),
                            pred.clone(),
                            Term::Literal(Literal::new_simple_literal(val)),
                            graph.clone(),
                        ));
                    }
                }
            }
        }
        quads
    }

    /// Backwards-compatible PG-ID lookup + enrich helper.
    pub fn enrich_work(&self, pg_id: &str, work: &mut Work) -> Vec<Quad> {
        let Some(rec) = self.lookup_pg(pg_id) else {
            return Vec::new();
        };
        self.enrich_work_record(rec, pg_id, work)
    }

    /// Enrich work creators using PG's embedded author Wikipedia URLs (`pgterms:webpage`).
    pub fn enrich_agents_by_wikipedia(
        &self,
        agent_wp_urls: &HashMap<String, String>,
        work: &mut Work,
    ) -> usize {
        let mut enriched = 0usize;
        for wa in &mut work.agents {
            if let Some(wp) = agent_wp_urls.get(&wa.agent.agent_id)
                && let Some(auth) = self.authors_by_wikipedia_url.get(&normalize_wp_url(wp))
            {
                if wa.agent.wikidata_qid.is_none() {
                    wa.agent.wikidata_qid = Some(auth.author_qid.clone());
                }
                if wa.agent.gender.is_none() {
                    wa.agent.gender = auth.gender.clone();
                }
                if wa.agent.nationality.is_none() {
                    wa.agent.nationality = auth.nationality.clone();
                }
                if wa.agent.viaf_id.is_none() {
                    wa.agent.viaf_id = auth.viaf_id.clone();
                }
                enriched += 1;
            }
        }
        enriched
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
    /// Stream an Open Library works dump (`.tsv` or `.txt.gz`), indexing both exact normalized
    /// titles and base titles (with subtitles/volume markers stripped) filtered to `wanted_titles`.
    pub fn from_works_dump(path: &Path, wanted_titles: Option<&HashSet<String>>) -> Result<Self> {
        let reader = open_maybe_gz(path)?;
        let mut by_norm_title: HashMap<String, OpenLibraryWork> = HashMap::new();

        for line_res in reader.lines() {
            let line = line_res?;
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
            let base = normalize_base_title_key(title);

            let want_norm = wanted_titles.is_none_or(|w| w.contains(&norm));
            let want_base = !base.is_empty()
                && base != norm
                && is_distinctive_base_title(&base)
                && wanted_titles.is_none_or(|w| w.contains(&base));

            if !want_norm && !want_base {
                continue;
            }

            let is_richer = ol_work.first_publish_date.is_some()
                || !ol_work.subject_places.is_empty()
                || !ol_work.lc_classifications.is_empty();

            if want_norm {
                insert_prefer_richer(&mut by_norm_title, norm, ol_work.clone(), is_richer);
            }
            if want_base {
                insert_prefer_richer(&mut by_norm_title, base, ol_work, is_richer);
            }
        }

        info!(
            matched = by_norm_title.len(),
            path = %path.display(),
            "loaded Open Library works enrichment records"
        );
        Ok(Self { by_norm_title })
    }

    pub fn lookup(&self, title: &str) -> Option<&OpenLibraryWork> {
        let exact = normalize_title_key(title);
        if let Some(ol) = self.by_norm_title.get(&exact) {
            return Some(ol);
        }
        let base = normalize_base_title_key(title);
        if base != exact && is_distinctive_base_title(&base) {
            return self.by_norm_title.get(&base);
        }
        None
    }

    pub fn enrich_work(&self, work: &mut Work) -> Vec<Quad> {
        let Some(ol) = self.lookup(&work.title) else {
            return Vec::new();
        };

        if work.openlibrary_key.is_none() {
            work.openlibrary_key = Some(ol.key.clone());
        }
        if work.original_pub_year.is_none() {
            let creator_birth = work
                .agents
                .iter()
                .find(|a| a.role == "creator")
                .and_then(|a| a.agent.birth_year);
            let creator_death = work
                .agents
                .iter()
                .find(|a| a.role == "creator")
                .and_then(|a| a.agent.death_year);
            work.original_pub_year = ol
                .first_publish_date
                .as_deref()
                .and_then(extract_four_digit_year)
                .filter(|&y| {
                    creator_birth.is_none_or(|b| y >= b + 10)
                        && creator_death.is_none_or(|d| y <= d + 40)
                });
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

fn insert_prefer_richer(
    map: &mut HashMap<String, OpenLibraryWork>,
    key: String,
    ol_work: OpenLibraryWork,
    is_richer: bool,
) {
    match map.get(&key) {
        None => {
            map.insert(key, ol_work);
        }
        Some(existing)
            if is_richer
                && existing.first_publish_date.is_none()
                && existing.subject_places.is_empty() =>
        {
            map.insert(key, ol_work);
        }
        _ => {}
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

/// Strip subtitles (after `\n`, `:`, `;`) and trailing volume/part/complete qualifiers
/// so PG titles like `"Tess of the d'Urbervilles: A Pure Woman"` or `"Les Misérables, Vol. 1"`
/// match canonical Open Library work titles.
pub fn normalize_base_title_key(title: &str) -> String {
    static VOL_SUFFIX_RE: OnceLock<Regex> = OnceLock::new();
    let re = VOL_SUFFIX_RE.get_or_init(|| {
        Regex::new(
            r"(?i)[,\s—–-]+(vol(ume)?\.?\s*([ivxlcdm]+|\d+).*|part\s+([ivxlcdm]+|\d+).*|tome\s+([ivxlcdm]+|\d+).*|complete.*|illustrated.*)$",
        )
        .expect("valid base title regex")
    });

    let head = title
        .split(['\n', '\r', ':', ';'])
        .next()
        .unwrap_or(title)
        .trim();
    let stripped = re.replace(head, "");
    normalize_title_key(&stripped)
}

/// Guard against false-positive base-title matches on ultra-short generic titles like `"poems"`.
pub fn is_distinctive_base_title(base: &str) -> bool {
    let words = base.split_whitespace().count();
    words >= 2 || base.len() >= 10
}

fn normalize_wp_url(url: &str) -> String {
    let trimmed = url.trim().trim_end_matches('/');
    if let Some(rest) = trimmed.strip_prefix("http://") {
        format!("https://{rest}")
    } else {
        trimmed.to_string()
    }
}

fn qid_numeric(qid: &str) -> u64 {
    qid.strip_prefix('Q')
        .and_then(|s| s.parse::<u64>().ok())
        .unwrap_or(u64::MAX)
}

/// Score a Wikidata work record so canonical literary Work items (e.g. `Q150827` Frankenstein, 1818,
/// with genres, Wikipedia sitelink, Open Library key) beat bare Edition/Manifestation items
/// (e.g. `Q140774041` 2012 or `Q51613242` 1831) when multiple records reference the same PG ID.
fn work_richness(
    r: &WikidataRecord,
) -> (
    bool,
    bool,
    bool,
    bool,
    Option<std::cmp::Reverse<i32>>,
    std::cmp::Reverse<u64>,
) {
    (
        !r.genres.is_empty() || !r.settings.is_empty() || !r.characters.is_empty(),
        r.wikipedia_url.is_some(),
        r.openlibrary_key.is_some(),
        r.viaf_id.is_some(),
        r.original_pub_year.map(std::cmp::Reverse),
        std::cmp::Reverse(qid_numeric(&r.work_qid)),
    )
}

fn insert_best_work(
    map: &mut HashMap<String, usize>,
    key: String,
    idx: usize,
    records: &[WikidataRecord],
) {
    match map.get(&key).copied() {
        Some(existing) if work_richness(&records[existing]) >= work_richness(&records[idx]) => {}
        _ => {
            map.insert(key, idx);
        }
    }
}

fn normalize_ol_key(key: &str) -> String {
    let t = key.trim();
    if t.starts_with("/works/") {
        t.to_string()
    } else {
        format!("/works/{t}")
    }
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
