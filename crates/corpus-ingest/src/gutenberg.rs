use std::collections::HashMap;
use std::fs;
use std::io::BufReader;
use std::path::Path;
use std::sync::OnceLock;

use anyhow::{Context, Result, bail};
use corpus_core::rdf::ns;
use corpus_core::{Agent, LicenseInfo, Subject};
use oxrdf::{GraphName, NamedNode, Quad, Subject as RdfSubject, Term};
use oxrdfio::{RdfFormat, RdfParser};
use regex::Regex;
use walkdir::WalkDir;

use crate::adapter::{CorpusAdapter, ExtractedText, RawContentKind, RawRecord, SourceMetadata};
use crate::segmenter::{segment_pg_html, segment_plain_text};

const DCTERMS_TITLE: &str = "http://purl.org/dc/terms/title";
const DCTERMS_CREATOR: &str = "http://purl.org/dc/terms/creator";
const DCTERMS_LANGUAGE: &str = "http://purl.org/dc/terms/language";
const DCTERMS_SUBJECT: &str = "http://purl.org/dc/terms/subject";
const DCTERMS_RIGHTS: &str = "http://purl.org/dc/terms/rights";
const DCTERMS_ISSUED: &str = "http://purl.org/dc/terms/issued";
const DCTERMS_DESCRIPTION: &str = "http://purl.org/dc/terms/description";
const DCTERMS_LCSH: &str = "http://purl.org/dc/terms/LCSH";
const DCTERMS_LCC: &str = "http://purl.org/dc/terms/LCC";
const DCAM_MEMBER_OF: &str = "http://purl.org/dc/dcam/memberOf";
const RDF_VALUE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#value";
const PGTERMS_NAME: &str = "http://www.gutenberg.org/2009/pgterms/name";
const PGTERMS_BIRTHDATE: &str = "http://www.gutenberg.org/2009/pgterms/birthdate";
const PGTERMS_DEATHDATE: &str = "http://www.gutenberg.org/2009/pgterms/deathdate";
const PGTERMS_DOWNLOADS: &str = "http://www.gutenberg.org/2009/pgterms/downloads";
const PGTERMS_BOOKSHELF: &str = "http://www.gutenberg.org/2009/pgterms/bookshelf";
const PGTERMS_WEBPAGE: &str = "http://www.gutenberg.org/2009/pgterms/webpage";
const PGTERMS_MARC260: &str = "http://www.gutenberg.org/2009/pgterms/marc260";
const PGTERMS_MARC520: &str = "http://www.gutenberg.org/2009/pgterms/marc520";
const PGTERMS_MARC906: &str = "http://www.gutenberg.org/2009/pgterms/marc906";

/// Project Gutenberg adapter supporting HTML5, legacy HTML, plain-text fallback,
/// and RDF/XML metadata catalogs (`pg<id>.rdf`).
#[derive(Debug, Default, Clone)]
pub struct GutenbergAdapter;

impl CorpusAdapter for GutenbergAdapter {
    fn source_id(&self) -> &'static str {
        "gutenberg"
    }

    fn discover(&self, source_dir: &Path) -> Result<Vec<RawRecord>> {
        let mut records = Vec::new();
        for entry in WalkDir::new(source_dir).into_iter().filter_map(Result::ok) {
            if !entry.file_type().is_file() {
                continue;
            }
            let Some(fname) = entry.file_name().to_str() else {
                continue;
            };
            if let Some(id_str) = fname
                .strip_prefix("pg")
                .and_then(|s| s.strip_suffix(".rdf"))
            {
                if !id_str.chars().all(|c| c.is_ascii_digit()) || id_str.is_empty() {
                    continue;
                }
                let dir = entry.path().parent().unwrap_or(source_dir);
                let (content_path, content_kind) = select_best_content_file(dir, id_str);
                records.push(RawRecord {
                    source_id: self.source_id().to_string(),
                    record_id: id_str.to_string(),
                    metadata_path: Some(entry.path().to_path_buf()),
                    content_path,
                    content_kind,
                });
            }
        }
        records.sort_by(|a, b| {
            let ai: u64 = a.record_id.parse().unwrap_or(u64::MAX);
            let bi: u64 = b.record_id.parse().unwrap_or(u64::MAX);
            ai.cmp(&bi)
        });
        Ok(records)
    }

    fn parse_metadata(&self, raw: &RawRecord) -> Result<SourceMetadata> {
        let rdf_path = raw
            .metadata_path
            .as_ref()
            .context("PG record missing metadata_path")?;
        let file = fs::File::open(rdf_path)
            .with_context(|| format!("failed to open {}", rdf_path.display()))?;
        let reader = BufReader::new(file);

        let graph_name = GraphName::NamedNode(
            NamedNode::new(ns::GRAPH_GUTENBERG).expect("valid gutenberg graph IRI"),
        );

        let mut raw_quads: Vec<Quad> = Vec::new();
        let mut triples_by_subj: HashMap<String, Vec<(String, Term)>> = HashMap::new();

        let parser = RdfParser::from_format(RdfFormat::RdfXml)
            .with_base_iri("http://www.gutenberg.org/")
            .map_err(|e| anyhow::anyhow!("base IRI error: {e}"))?;

        for quad_res in parser.for_reader(reader) {
            let q = quad_res
                .with_context(|| format!("RDF/XML parse error in {}", rdf_path.display()))?;
            let subj_key = subject_key(&q.subject);
            let pred_str = q.predicate.as_str().to_string();
            triples_by_subj
                .entry(subj_key)
                .or_default()
                .push((pred_str, q.object.clone()));

            raw_quads.push(Quad::new(
                q.subject,
                q.predicate,
                q.object,
                graph_name.clone(),
            ));
        }

        let ebook_iri = format!("http://www.gutenberg.org/ebooks/{}", raw.record_id);
        let ebook_triples = triples_by_subj.get(&ebook_iri).with_context(|| {
            format!(
                "ebook subject `{ebook_iri}` not found in {}",
                rdf_path.display()
            )
        })?;

        let mut title: Option<String> = None;
        let mut description: Option<String> = None;
        let mut marc260: Option<String> = None;
        let mut marc520: Option<String> = None;
        let mut marc906: Option<String> = None;
        let mut wikipedia_url: Option<String> = None;
        let mut issued_date: Option<String> = None;
        let mut rights: Option<String> = None;
        let mut downloads: i64 = 0;
        let mut language = "en".to_string();
        let mut agents: Vec<(Agent, String)> = Vec::new();
        let mut agent_wikipedia_urls: HashMap<String, String> = HashMap::new();
        let mut subjects: Vec<Subject> = Vec::new();

        for (pred, obj) in ebook_triples {
            match pred.as_str() {
                DCTERMS_TITLE => {
                    if title.is_none() {
                        title = term_literal(obj);
                    }
                }
                DCTERMS_DESCRIPTION => {
                    if let Some(d) = term_literal(obj) {
                        if wikipedia_url.is_none() {
                            wikipedia_url = extract_wikipedia_url(&d);
                        }
                        if description.is_none()
                            && !d.starts_with("Wikipedia page about this book:")
                        {
                            description = Some(d);
                        }
                    }
                }
                PGTERMS_MARC260 => {
                    if marc260.is_none() {
                        marc260 = term_literal(obj);
                    }
                }
                PGTERMS_MARC520 => {
                    if marc520.is_none() {
                        marc520 = term_literal(obj);
                    }
                }
                PGTERMS_MARC906 => {
                    if marc906.is_none() {
                        marc906 = term_literal(obj);
                    }
                }
                DCTERMS_ISSUED => {
                    if issued_date.is_none() {
                        issued_date = term_literal(obj);
                    }
                }
                DCTERMS_RIGHTS => {
                    rights = term_literal(obj);
                }
                PGTERMS_DOWNLOADS => {
                    if let Some(s) = term_literal(obj) {
                        downloads = s.parse().unwrap_or(0);
                    }
                }
                DCTERMS_LANGUAGE => {
                    if let Some(k) = term_node_key(obj) {
                        if let Some(lang_triples) = triples_by_subj.get(&k) {
                            for (lp, lo) in lang_triples {
                                if lp == RDF_VALUE
                                    && let Some(v) = term_literal(lo)
                                {
                                    language = v;
                                }
                            }
                        }
                    } else if let Some(v) = term_literal(obj) {
                        language = v;
                    }
                }
                DCTERMS_CREATOR => {
                    if let Some(agent_key) = term_node_key(obj)
                        && let Some((agent, wp_url)) = parse_pg_agent(&agent_key, &triples_by_subj)
                    {
                        if let Some(url) = wp_url {
                            agent_wikipedia_urls.insert(agent.agent_id.clone(), url);
                        }
                        agents.push((agent, "creator".to_string()));
                    }
                }
                DCTERMS_SUBJECT => {
                    if let Some(sk) = term_node_key(obj)
                        && let Some(st) = triples_by_subj.get(&sk)
                    {
                        let mut scheme = "subject".to_string();
                        let mut value = None;
                        for (sp, so) in st {
                            if sp == DCAM_MEMBER_OF {
                                if let Term::NamedNode(n) = so {
                                    if n.as_str() == DCTERMS_LCSH {
                                        scheme = "lcsh".to_string();
                                    } else if n.as_str() == DCTERMS_LCC {
                                        scheme = "lcc".to_string();
                                    }
                                }
                            } else if sp == RDF_VALUE {
                                value = term_literal(so);
                            }
                        }
                        if let Some(v) = value {
                            subjects.push(Subject { scheme, value: v });
                        }
                    }
                }
                PGTERMS_BOOKSHELF => {
                    if let Some(bk) = term_node_key(obj)
                        && let Some(bt) = triples_by_subj.get(&bk)
                    {
                        for (bp, bo) in bt {
                            if bp == RDF_VALUE
                                && let Some(v) = term_literal(bo)
                            {
                                subjects.push(Subject {
                                    scheme: "bookshelf".to_string(),
                                    value: v,
                                });
                            }
                        }
                    }
                }
                _ => {}
            }
        }

        let license = rights.as_deref().and_then(LicenseInfo::from_pg_rights);
        let title = title
            .map(|t| clean_marc_title(&t))
            .filter(|t| !t.is_empty())
            .unwrap_or_else(|| format!("Untitled PG #{}", raw.record_id));
        let final_description = description.or(marc520);
        let (birth_year, death_year) = primary_creator_lifespan(&agents);
        let original_pub_year = marc906
            .as_deref()
            .and_then(|s| extract_validated_pg_pub_year(s, birth_year, death_year))
            .or_else(|| {
                marc260
                    .as_deref()
                    .and_then(|s| extract_validated_pg_pub_year(s, birth_year, death_year))
            });

        Ok(SourceMetadata {
            source_id: self.source_id().to_string(),
            source_record_id: raw.record_id.clone(),
            source_url: Some(format!(
                "https://www.gutenberg.org/ebooks/{}",
                raw.record_id
            )),
            title,
            language,
            agents,
            subjects,
            description: final_description,
            issued_date,
            downloads,
            license,
            original_pub_year,
            wikidata_qid: None,
            openlibrary_key: None,
            wikipedia_url,
            agent_wikipedia_urls,
            raw_quads,
        })
    }

    fn extract_representations(&self, raw: &RawRecord) -> Result<ExtractedText> {
        let content_path = raw
            .content_path
            .as_ref()
            .with_context(|| format!("PG record {} has no content file", raw.record_id))?;
        let raw_bytes = fs::read(content_path)
            .with_context(|| format!("failed to read {}", content_path.display()))?;
        let text = String::from_utf8_lossy(&raw_bytes).into_owned();

        match raw.content_kind {
            Some(RawContentKind::Html5 | RawContentKind::LegacyHtml) => {
                Ok(segment_pg_html(&text, raw_bytes))
            }
            Some(RawContentKind::PlainText) => Ok(segment_plain_text(&text, raw_bytes)),
            other => bail!("unsupported PG content kind: {other:?}"),
        }
    }
}

fn select_best_content_file(
    dir: &Path,
    id: &str,
) -> (Option<std::path::PathBuf>, Option<RawContentKind>) {
    let candidates = [
        (format!("pg{id}-images.html"), RawContentKind::Html5),
        (format!("pg{id}.html"), RawContentKind::Html5),
        (format!("pg{id}-h.htm"), RawContentKind::LegacyHtml),
        (format!("pg{id}.htm"), RawContentKind::LegacyHtml),
        (format!("pg{id}.txt"), RawContentKind::PlainText),
    ];
    for (fname, kind) in candidates {
        let p = dir.join(&fname);
        if p.exists() {
            return (Some(p), Some(kind));
        }
    }
    (None, None)
}

fn subject_key(s: &RdfSubject) -> String {
    match s {
        RdfSubject::NamedNode(n) => n.as_str().to_string(),
        RdfSubject::BlankNode(b) => format!("_:{}", b.as_str()),
        RdfSubject::Triple(t) => format!("<<{t}>>"),
    }
}

fn term_node_key(t: &Term) -> Option<String> {
    match t {
        Term::NamedNode(n) => Some(n.as_str().to_string()),
        Term::BlankNode(b) => Some(format!("_:{}", b.as_str())),
        _ => None,
    }
}

fn term_literal(t: &Term) -> Option<String> {
    match t {
        Term::Literal(l) => Some(l.value().trim().to_string()),
        _ => None,
    }
}

fn parse_pg_agent(
    agent_iri: &str,
    triples_by_subj: &HashMap<String, Vec<(String, Term)>>,
) -> Option<(Agent, Option<String>)> {
    let triples = triples_by_subj.get(agent_iri)?;
    let mut name = None;
    let mut birth_year = None;
    let mut death_year = None;
    let mut wikipedia_url = None;

    for (p, o) in triples {
        match p.as_str() {
            PGTERMS_NAME => name = term_literal(o),
            PGTERMS_BIRTHDATE => {
                birth_year = term_literal(o).and_then(|s| s.parse::<i32>().ok());
            }
            PGTERMS_DEATHDATE => {
                death_year = term_literal(o).and_then(|s| s.parse::<i32>().ok());
            }
            PGTERMS_WEBPAGE => {
                if wikipedia_url.is_none()
                    && let Term::NamedNode(n) = o
                {
                    wikipedia_url = extract_wikipedia_url(n.as_str());
                }
            }
            _ => {}
        }
    }

    let name = name?;
    let numeric_id = agent_iri.rsplit('/').next().unwrap_or(agent_iri);
    let agent_id = format!("pg:agent:{numeric_id}");

    Some((
        Agent {
            agent_id,
            sort_name: name.to_ascii_lowercase(),
            name,
            birth_year,
            death_year,
            wikidata_qid: None,
            viaf_id: None,
            gender: None,
            nationality: None,
        },
        wikipedia_url,
    ))
}

/// Extract and normalize a Wikipedia article URL (`https://<lang>.wikipedia.org/wiki/<Title>`)
/// from a PG description or webpage IRI.
pub fn extract_wikipedia_url(input: &str) -> Option<String> {
    for token in input.split_whitespace() {
        let cleaned = token.trim_matches(|c: char| {
            matches!(c, '(' | ')' | '<' | '>' | '"' | '\'' | '.' | ',' | ';')
        });
        if let Some(rest) = cleaned
            .strip_prefix("https://")
            .or_else(|| cleaned.strip_prefix("http://"))
            && rest.contains(".wikipedia.org/wiki/")
        {
            return Some(format!("https://{rest}"));
        }
    }
    None
}

/// Strip MARC21 subfield delimiters (`: $b`, `; $b`, `/ $c`, `$a`, `$n`, `$p`, `$h`) and
/// embedded newlines from Project Gutenberg RDF titles while preserving currency amounts like `$30,000`.
pub fn clean_marc_title(raw: &str) -> String {
    static COLON_SUB_RE: OnceLock<Regex> = OnceLock::new();
    static SEMI_SUB_RE: OnceLock<Regex> = OnceLock::new();
    static SLASH_C_RE: OnceLock<Regex> = OnceLock::new();
    static GENERIC_SUB_RE: OnceLock<Regex> = OnceLock::new();

    let colon_re =
        COLON_SUB_RE.get_or_init(|| Regex::new(r"\s*:\s*\$[a-z]\s+").expect("valid regex"));
    let semi_re =
        SEMI_SUB_RE.get_or_init(|| Regex::new(r"\s*;\s*\$[a-z]\s+").expect("valid regex"));
    let slash_c_re =
        SLASH_C_RE.get_or_init(|| Regex::new(r"\s*/\s*\$c\b.*$").expect("valid regex"));
    let generic_re = GENERIC_SUB_RE
        .get_or_init(|| Regex::new(r"(?:^|\s)\$[a-z](?:\s+|$)").expect("valid regex"));

    // Flatten embedded CR/LF lines into clean spaces
    let single_line = raw
        .replace("\r\n", "\n")
        .replace('\r', "\n")
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .collect::<Vec<_>>()
        .join(" ");

    let s = slash_c_re.replace(&single_line, "");
    let s = colon_re.replace_all(&s, ": ");
    let s = semi_re.replace_all(&s, "; ");
    let s = generic_re.replace_all(&s, " ");
    s.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn primary_creator_lifespan(agents: &[(Agent, String)]) -> (Option<i32>, Option<i32>) {
    let mut birth = None;
    let mut death = None;
    for (agent, role) in agents {
        if role == "creator" {
            if birth.is_none() {
                birth = agent.birth_year;
            }
            if death.is_none() {
                death = agent.death_year;
            }
        }
    }
    (birth, death)
}

/// Extract the earliest valid 4-digit publication year from PG RDF `pgterms:marc906` or `pgterms:marc260`,
/// constrained to the historical public-domain print window and the creator's lifespan.
pub fn extract_validated_pg_pub_year(
    raw: &str,
    birth_year: Option<i32>,
    death_year: Option<i32>,
) -> Option<i32> {
    static YEAR_RE: OnceLock<Regex> = OnceLock::new();
    // Match 4-digit years even right after MARC subfield markers like `$c1927.` or `$cc1927.`
    // while avoiding matches inside longer numbers (e.g. `27013650`).
    let re = YEAR_RE
        .get_or_init(|| Regex::new(r"(?:^|[^0-9])(1[4-9]\d{2})(?:[^0-9]|$)").expect("valid regex"));

    let mut best: Option<i32> = None;
    let mut start = 0usize;
    while let Some(cap) = re.captures(&raw[start..]) {
        if let Some(m) = cap.get(1) {
            if let Ok(y) = m.as_str().parse::<i32>()
                && (1450..=1945).contains(&y)
                && birth_year.is_none_or(|b| y >= b + 12)
                && death_year.is_none_or(|d| y <= d + 35)
            {
                best = Some(best.map_or(y, |cur| cur.min(y)));
            }
            start += m.end();
        } else {
            break;
        }
    }
    best
}
