//! Universal TEI P5 XML parser, multi-file modular TEI assembler, strict SPDX license gate,
//! and structural segmenter (prose, drama, verse, frontmatter/bodymatter/backmatter).

use std::collections::HashMap;
use std::fs;
use std::path::Path;

use anyhow::{Context, Result, bail};
use corpus_core::{
    Agent, LicenseCategory, LicenseInfo, MarkupFormat, QualityTier, Segment, SegmentDivision,
    SegmentKind, Subject, normalize_sort_title,
};
use quick_xml::Reader;
use quick_xml::events::{BytesEnd, BytesStart, Event};
use regex::Regex;
use std::sync::OnceLock;

use crate::adapter::{ExtractedText, SourceMetadata};
use crate::minhash::compute_minhash_hex;

/// Parsed result of a single TEI P5 document (or assembled multi-file TEI edition).
#[derive(Debug, Clone)]
pub struct ParsedTeiDocument {
    pub metadata: SourceMetadata,
    pub extracted: ExtractedText,
}

/// Optional provenance overrides passed from a mirrored Git/OAI source registry entry.
#[derive(Debug, Clone, Default)]
pub struct TeiProvenanceOverrides {
    pub source_id: String,
    pub source_record_id: String,
    pub source_url: Option<String>,
    pub issued_date: Option<String>,
    /// Fallback SPDX license (e.g. `"GPL-3.0-or-later"` for Open Editions repos without a root LICENSE file)
    /// used ONLY when the TEI `<availability>` header neither specifies a license nor marks the text restricted.
    pub default_license_spdx: Option<String>,
    /// Optional explicit Wikidata QID override for works whose TEI header omits `<idno type="wikidata">`.
    pub wikidata_qid_override: Option<String>,
    pub title_override: Option<String>,
    pub author_override: Option<String>,
    pub language_override: Option<String>,
    pub original_pub_year_override: Option<i32>,
}

/// Assemble a multi-file modular TEI P5 edition (e.g. Open Editions' `header.xml` + `u01..u18.xml`
/// or `book1.xml..book8.xml`) into a single valid `<TEI xmlns="http://www.tei-c.org/ns/1.0">` XML string.
pub fn assemble_modular_tei(
    header_path: Option<&Path>,
    part_paths: &[impl AsRef<Path>],
    fallback_title: &str,
) -> Result<String> {
    let header_xml = if let Some(hp) = header_path {
        let raw = fs::read_to_string(hp)
            .with_context(|| format!("failed to read TEI header {}", hp.display()))?;
        extract_inner_tag(&raw, "teiHeader").unwrap_or_else(|| {
            format!(
                "<teiHeader><fileDesc><titleStmt><title>{}</title></titleStmt><publicationStmt><p>Assembled modular TEI edition</p></publicationStmt><sourceDesc><p>Assembled from modular TEI files</p></sourceDesc></fileDesc></teiHeader>",
                escape_xml(fallback_title)
            )
        })
    } else if let Some(first) = part_paths.first() {
        let raw = fs::read_to_string(first.as_ref())
            .with_context(|| format!("failed to read TEI part {}", first.as_ref().display()))?;
        extract_inner_tag(&raw, "teiHeader").unwrap_or_else(|| {
            format!(
                "<teiHeader><fileDesc><titleStmt><title>{}</title></titleStmt><publicationStmt><p>Assembled modular TEI edition</p></publicationStmt><sourceDesc><p>Assembled from modular TEI files</p></sourceDesc></fileDesc></teiHeader>",
                escape_xml(fallback_title)
            )
        })
    } else {
        bail!("assemble_modular_tei requires at least one TEI part file");
    };

    let mut body_parts = String::new();
    for p in part_paths {
        let raw = fs::read_to_string(p.as_ref())
            .with_context(|| format!("failed to read TEI part {}", p.as_ref().display()))?;
        // Extract inner content of <body>...</body> if present, else wrap full part (preserving all sibling <div>s)
        if let Some(body_inner) = extract_element_inner(&raw, "body") {
            let body_clean = extract_element_inner(&body_inner, "text").unwrap_or(body_inner);
            body_parts.push_str("<div type=\"part\">\n");
            body_parts.push_str(&body_clean);
            body_parts.push_str("\n</div>\n");
        } else {
            body_parts.push_str("<div type=\"part\">\n");
            body_parts.push_str(strip_xml_decl(&raw));
            body_parts.push_str("\n</div>\n");
        }
    }

    Ok(format!(
        "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<TEI xmlns=\"http://www.tei-c.org/ns/1.0\">\n{header_xml}\n<text>\n<body>\n{body_parts}</body>\n</text>\n</TEI>\n"
    ))
}

/// Parse a TEI P5 XML string into Corpus-DB `SourceMetadata` + `ExtractedText` (`QualityTier::GoldTei`).
pub fn parse_tei_p5(xml: &str, prov: &TeiProvenanceOverrides) -> Result<ParsedTeiDocument> {
    let header = parse_tei_header(xml)?;
    let license = resolve_tei_license(
        header.availability_status.as_deref(),
        &header.license_targets,
        &header.availability_text,
        prov.default_license_spdx.as_deref(),
    );

    let title = prov
        .title_override
        .clone()
        .or(header.main_title)
        .or(header.any_title)
        .unwrap_or_else(|| prov.source_record_id.clone());

    let language = normalize_lang(
        prov.language_override
            .as_deref()
            .or(header.language.as_deref())
            .unwrap_or("en"),
    );

    let mut agents: Vec<(Agent, String)> = header.authors;
    if agents.is_empty()
        && let Some(ref auth) = prov.author_override
    {
        agents.push((
            make_agent(&prov.source_id, auth, None, None),
            "creator".to_string(),
        ));
    }
    for ed in header.editors {
        agents.push((ed, "editor".to_string()));
    }

    let wikidata_qid = prov
        .wikidata_qid_override
        .clone()
        .or(header.work_wikidata_qid);
    let original_pub_year = prov.original_pub_year_override.or(header.original_pub_year);

    let mut subjects = header.subjects;
    subjects.push(Subject {
        scheme: "source".to_string(),
        value: prov.source_id.clone(),
    });

    let extracted = extract_tei_text(xml)?;

    let metadata = SourceMetadata {
        source_id: prov.source_id.clone(),
        source_record_id: prov.source_record_id.clone(),
        source_url: prov.source_url.clone().or(header.canonical_idno_url),
        title: title.trim().to_string(),
        language,
        agents,
        subjects,
        description: header.description,
        issued_date: prov.issued_date.clone().or(header.edition_date),
        downloads: 0,
        license,
        original_pub_year,
        wikidata_qid,
        openlibrary_key: None,
        wikipedia_url: None,
        agent_wikipedia_urls: HashMap::new(),
        raw_quads: Vec::new(),
    };

    Ok(ParsedTeiDocument {
        metadata,
        extracted,
    })
}

#[derive(Default)]
struct TeiHeaderInfo {
    main_title: Option<String>,
    any_title: Option<String>,
    authors: Vec<(Agent, String)>,
    editors: Vec<Agent>,
    language: Option<String>,
    work_wikidata_qid: Option<String>,
    canonical_idno_url: Option<String>,
    original_pub_year: Option<i32>,
    edition_date: Option<String>,
    availability_status: Option<String>,
    license_targets: Vec<String>,
    availability_text: String,
    subjects: Vec<Subject>,
    description: Option<String>,
}

fn parse_tei_header(xml: &str) -> Result<TeiHeaderInfo> {
    let mut reader = Reader::from_str(xml);
    reader.config_mut().trim_text(false);
    reader.config_mut().check_end_names = false;

    let mut info = TeiHeaderInfo::default();
    let mut buf = Vec::new();
    let mut stack: Vec<String> = Vec::new();
    let mut in_header = false;
    let mut in_title_stmt = false;
    let mut in_pub_stmt = false;
    let mut in_source_desc = false;
    let mut in_availability = false;
    let mut in_text_class = false;
    let mut in_standoff = false;

    let mut cur_title_is_main = false;
    let mut cur_title_buf = String::new();
    let mut capturing_title = false;

    let mut capturing_author = false;
    let mut cur_author_buf = String::new();
    let mut cur_author_qid: Option<String> = None;
    let mut cur_author_viaf: Option<String> = None;

    let mut capturing_idno = false;
    let mut cur_idno_type = String::new();
    let mut cur_idno_buf = String::new();

    let mut capturing_term = false;
    let mut cur_term_buf = String::new();

    let mut capturing_date = false;
    let mut cur_date_buf = String::new();
    let mut candidate_years: Vec<i32> = Vec::new();

    loop {
        match reader.read_event_into(&mut buf) {
            Ok(Event::Start(ref e)) => {
                let name = local_name_str(e);
                if name == "TEI"
                    && info.language.is_none()
                    && let Some(lang) = attr_val(e, "xml:lang").or_else(|| attr_val(e, "lang"))
                {
                    info.language = Some(lang);
                }
                if name == "teiHeader" {
                    in_header = true;
                } else if name == "standOff" {
                    in_standoff = true;
                } else if name == "text" {
                    // Stop header scan once <text> begins
                    break;
                }

                if in_header {
                    match name.as_str() {
                        "titleStmt" => in_title_stmt = true,
                        "publicationStmt" => in_pub_stmt = true,
                        "sourceDesc" => in_source_desc = true,
                        "availability" if in_pub_stmt => {
                            in_availability = true;
                            if let Some(st) = attr_val(e, "status") {
                                info.availability_status = Some(st);
                            }
                        }
                        "licence" | "license" if in_availability => {
                            if let Some(tgt) = attr_val(e, "target") {
                                info.license_targets.push(tgt);
                            }
                        }
                        "textClass" => in_text_class = true,
                        "title" if in_title_stmt && !capturing_title => {
                            let ttype =
                                attr_val(e, "type").unwrap_or_default().to_ascii_lowercase();
                            if ttype != "sub" && ttype != "short" {
                                capturing_title = true;
                                cur_title_is_main = ttype == "main" || ttype.is_empty();
                                cur_title_buf.clear();
                            }
                        }
                        "author" if in_title_stmt => {
                            capturing_author = true;
                            cur_author_buf.clear();
                            cur_author_qid = attr_val(e, "ref").and_then(|r| extract_qid(&r));
                            cur_author_viaf = attr_val(e, "ref").and_then(|r| extract_viaf(&r));
                        }
                        "idno" => {
                            capturing_idno = true;
                            cur_idno_type =
                                attr_val(e, "type").unwrap_or_default().to_ascii_lowercase();
                            cur_idno_buf.clear();
                        }
                        "language" => {
                            if let Some(id) = attr_val(e, "ident") {
                                info.language = Some(id);
                            }
                        }
                        "term" | "classCode" if in_text_class => {
                            capturing_term = true;
                            cur_term_buf.clear();
                        }
                        "date" if in_source_desc || in_standoff => {
                            if let Some(when) = attr_val(e, "when")
                                .or_else(|| attr_val(e, "notBefore"))
                                .or_else(|| attr_val(e, "notAfter"))
                                && let Some(y) = parse_year_opt(&when)
                            {
                                candidate_years.push(y);
                            }
                            capturing_date = true;
                            cur_date_buf.clear();
                        }
                        "event" if in_source_desc => {
                            if let Some(when) = attr_val(e, "when")
                                .or_else(|| attr_val(e, "notBefore"))
                                .or_else(|| attr_val(e, "notAfter"))
                                && let Some(y) = parse_year_opt(&when)
                            {
                                candidate_years.push(y);
                            }
                        }
                        _ => {}
                    }
                } else if in_standoff {
                    if name == "relation" {
                        // DraCor <standOff><listRelation><relation name="wikidata" active="..." passive="http://www.wikidata.org/entity/Q..."/>
                        if let Some(passive) = attr_val(e, "passive")
                            && info.work_wikidata_qid.is_none()
                            && let Some(q) = extract_qid(&passive)
                        {
                            info.work_wikidata_qid = Some(q);
                        }
                    } else if name == "event"
                        && let Some(when) = attr_val(e, "when").or_else(|| attr_val(e, "notBefore"))
                        && let Some(y) = parse_year_opt(&when)
                    {
                        candidate_years.push(y);
                    }
                }

                stack.push(name);
            }
            Ok(Event::Empty(ref e)) => {
                let name = local_name_str(e);
                if in_header {
                    if name == "language"
                        && let Some(id) = attr_val(e, "ident")
                    {
                        info.language = Some(id);
                    } else if (name == "licence" || name == "license")
                        && in_availability
                        && let Some(tgt) = attr_val(e, "target")
                    {
                        info.license_targets.push(tgt);
                    } else if (name == "date" || name == "event")
                        && in_source_desc
                        && let Some(when) = attr_val(e, "when")
                            .or_else(|| attr_val(e, "notBefore"))
                            .or_else(|| attr_val(e, "notAfter"))
                        && let Some(y) = parse_year_opt(&when)
                    {
                        candidate_years.push(y);
                    }
                } else if in_standoff {
                    if name == "relation"
                        && let Some(passive) = attr_val(e, "passive")
                        && info.work_wikidata_qid.is_none()
                        && let Some(q) = extract_qid(&passive)
                    {
                        info.work_wikidata_qid = Some(q);
                    } else if name == "event"
                        && let Some(when) = attr_val(e, "when").or_else(|| attr_val(e, "notBefore"))
                        && let Some(y) = parse_year_opt(&when)
                    {
                        candidate_years.push(y);
                    }
                }
            }
            Ok(Event::Text(ref e)) => {
                if let Ok(t) = e.unescape() {
                    if capturing_title {
                        cur_title_buf.push_str(&t);
                    }
                    if capturing_author && !capturing_idno {
                        cur_author_buf.push_str(&t);
                    }
                    if capturing_idno {
                        cur_idno_buf.push_str(&t);
                    }
                    if in_availability {
                        info.availability_text.push_str(&t);
                        info.availability_text.push(' ');
                    }
                    if capturing_term {
                        cur_term_buf.push_str(&t);
                    }
                    if capturing_date {
                        cur_date_buf.push_str(&t);
                    }
                }
            }
            Ok(Event::End(ref e)) => {
                let name = local_end_name_str(e);
                stack.pop();
                match name.as_str() {
                    "teiHeader" => in_header = false,
                    "standOff" => in_standoff = false,
                    "titleStmt" => in_title_stmt = false,
                    "publicationStmt" => in_pub_stmt = false,
                    "sourceDesc" => in_source_desc = false,
                    "availability" => in_availability = false,
                    "textClass" => in_text_class = false,
                    "title" if capturing_title => {
                        capturing_title = false;
                        let cleaned = collapse_ws(&cur_title_buf);
                        if !cleaned.is_empty() {
                            if cur_title_is_main && info.main_title.is_none() {
                                info.main_title = Some(cleaned.clone());
                            }
                            if info.any_title.is_none() {
                                info.any_title = Some(cleaned);
                            }
                        }
                    }
                    "author" if capturing_author => {
                        capturing_author = false;
                        let cleaned = collapse_ws(&cur_author_buf);
                        if !cleaned.is_empty() {
                            let agent = make_agent(
                                "tei",
                                &cleaned,
                                cur_author_qid.take(),
                                cur_author_viaf.take(),
                            );
                            info.authors.push((agent, "creator".to_string()));
                        }
                    }
                    "idno" if capturing_idno => {
                        capturing_idno = false;
                        let val = collapse_ws(&cur_idno_buf);
                        if capturing_author {
                            if cur_idno_type.contains("wikidata")
                                && let Some(q) = extract_qid(&val)
                            {
                                cur_author_qid = Some(q);
                            } else if cur_idno_type.contains("viaf")
                                && let Some(v) = extract_viaf(&val)
                            {
                                cur_author_viaf = Some(v);
                            }
                        } else if cur_idno_type.contains("wikidata")
                            && info.work_wikidata_qid.is_none()
                            && let Some(q) = extract_qid(&val)
                        {
                            info.work_wikidata_qid = Some(q);
                        } else if in_pub_stmt
                            && (val.starts_with("http://") || val.starts_with("https://"))
                            && info.canonical_idno_url.is_none()
                        {
                            info.canonical_idno_url = Some(val);
                        }
                    }
                    "term" | "classCode" if capturing_term => {
                        capturing_term = false;
                        let val = collapse_ws(&cur_term_buf);
                        if !val.is_empty() && val.len() <= 80 {
                            info.subjects.push(Subject {
                                scheme: "genre".to_string(),
                                value: val,
                            });
                        }
                    }
                    "date" if capturing_date => {
                        capturing_date = false;
                        if let Some(y) = parse_year_opt(&cur_date_buf) {
                            candidate_years.push(y);
                        }
                    }
                    _ => {}
                }
            }
            Ok(Event::Eof) => break,
            Err(e) => bail!("TEI header XML parse error: {e}"),
            _ => {}
        }
        buf.clear();
    }

    // Pick earliest plausible historical original publication year (ignore modern encoding years > 1950)
    let valid_years: Vec<i32> = candidate_years
        .into_iter()
        .filter(|&y| (-3000..=1950).contains(&y))
        .collect();
    if let Some(&min_y) = valid_years.iter().min() {
        info.original_pub_year = Some(min_y);
    }

    Ok(info)
}

/// Strictly map TEI `<availability>` & `<licence>` to a `LicenseInfo`, defaulting to DENY (`None`)
/// for restricted/copyrighted/unknown items unless an audited repo-level fallback SPDX is provided.
pub fn resolve_tei_license(
    status: Option<&str>,
    targets: &[String],
    text: &str,
    default_spdx: Option<&str>,
) -> Option<LicenseInfo> {
    let status_l = status.unwrap_or("").trim().to_ascii_lowercase();
    let text_l = text.to_ascii_lowercase();
    let combined = format!("{} {}", targets.join(" ").to_ascii_lowercase(), text_l);

    // Explicit restriction check ALWAYS wins (default-deny for OTA/Whitman restricted deposits!)
    let has_explicit_open_target = targets.iter().any(|t| {
        let tl = t.to_ascii_lowercase();
        tl.contains("creativecommons.org/licenses/")
            || tl.contains("creativecommons.org/publicdomain/")
            || tl.contains("gnu.org/licenses/")
    });
    if text_l.contains("all rights reserved")
        || text_l.contains("not for redistribution")
        || text_l.contains("academic use only")
        || text_l.contains("permission required")
        || text_l.contains("restricted access")
        || text_l.contains("written consent")
        || (status_l == "restricted" && !has_explicit_open_target)
    {
        return None;
    }

    let rights = {
        let trimmed = collapse_ws(text);
        if trimmed.is_empty() {
            targets.first().cloned()
        } else {
            Some(trimmed.chars().take(400).collect())
        }
    };

    if combined.contains("publicdomain/zero")
        || combined.contains("cc0")
        || combined.contains("creative commons zero")
    {
        return Some(LicenseInfo::cc0(rights));
    }
    if (combined.contains("publicdomain/mark") || combined.contains("public domain"))
        && !combined.contains("by-nc")
        && !combined.contains("by-sa")
        && !combined.contains("by/")
    {
        return Some(LicenseInfo::us_public_domain(rights));
    }
    if combined.contains("by-nc-sa/4.0") {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-NC-SA-4.0".to_string(),
            category: LicenseCategory::NonCommercial,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by-nc-sa/3.0") || combined.contains("by-nc-sa") {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-NC-SA-3.0".to_string(),
            category: LicenseCategory::NonCommercial,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by-nc/4.0") {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-NC-4.0".to_string(),
            category: LicenseCategory::NonCommercial,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by-nc/3.0") || combined.contains("by-nc") {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-NC-3.0".to_string(),
            category: LicenseCategory::NonCommercial,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by-sa/4.0") {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-SA-4.0".to_string(),
            category: LicenseCategory::Copyleft,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by-sa/3.0")
        || combined.contains("by-sa")
        || combined.contains("attribution-sharealike")
    {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-SA-3.0".to_string(),
            category: LicenseCategory::Copyleft,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by/4.0")
        || combined.contains("cc-by-4.0")
        || combined.contains("cc by 4.0")
    {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-4.0".to_string(),
            category: LicenseCategory::Permissive,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("by/3.0")
        || combined.contains("cc-by-3.0")
        || combined.contains("creativecommons.org/licenses/by/")
    {
        return Some(LicenseInfo {
            spdx_id: "CC-BY-3.0".to_string(),
            category: LicenseCategory::Permissive,
            us_public_domain: false,
            rights_statement: rights,
        });
    }
    if combined.contains("gpl-3") || combined.contains("gnu general public license") {
        return Some(LicenseInfo {
            spdx_id: "GPL-3.0-or-later".to_string(),
            category: LicenseCategory::Copyleft,
            us_public_domain: false,
            rights_statement: rights,
        });
    }

    // Fallback to repository-level license if provided (e.g. Open Editions GPL-3.0-or-later)
    if let Some(spdx) = default_spdx {
        return Some(license_from_spdx(spdx, rights));
    }

    // Keep texts that do NOT carry an explicit prohibiting license statement, tagged cleanly as unspecified
    Some(LicenseInfo {
        spdx_id: "LicenseRef-Unspecified".to_string(),
        category: LicenseCategory::NonCommercial,
        us_public_domain: false,
        rights_statement: rights
            .or_else(|| Some("No explicit license statement in TEI header".to_string())),
    })
}

pub fn license_from_spdx(spdx: &str, rights: Option<String>) -> LicenseInfo {
    let s = spdx.trim();
    let lower = s.to_ascii_lowercase();
    let (cat, pd) = if lower.contains("cc0") || lower.contains("public-domain") {
        (LicenseCategory::Permissive, true)
    } else if lower.contains("nc") {
        (LicenseCategory::NonCommercial, false)
    } else if lower.contains("gpl") || lower.contains("-sa") {
        (LicenseCategory::Copyleft, false)
    } else {
        (LicenseCategory::Permissive, false)
    };
    LicenseInfo {
        spdx_id: s.to_string(),
        category: cat,
        us_public_domain: pd,
        rights_statement: rights,
    }
}

/// Extract clean reading text, semantic HTML5, and structural segments from TEI `<text>`.
fn extract_tei_text(xml: &str) -> Result<ExtractedText> {
    let mut reader = Reader::from_str(xml);
    reader.config_mut().trim_text(false);
    reader.config_mut().check_end_names = false;

    let mut buf = Vec::new();
    let mut in_text = false;
    let mut current_div_kind = SegmentDivision::Bodymatter;
    let mut skip_depth: usize = 0;

    let mut segments_raw: Vec<(SegmentDivision, SegmentKind, Option<String>, String, String)> =
        Vec::new();
    let mut cur_kind = SegmentKind::Section;
    let mut cur_title: Option<String> = None;
    let mut cur_text = String::new();
    let mut cur_html = String::new();

    #[derive(Debug, Clone)]
    struct DivFrame {
        dtype: String,
        n_attr: Option<String>,
        head: Option<String>,
        is_structural: bool,
    }

    let mut div_stack: Vec<DivFrame> = Vec::new();
    let mut capturing_head = false;
    let mut head_buf = String::new();
    let mut in_speaker = false;
    let mut in_stage = false;

    let mut has_verse = false;
    let mut has_drama = false;
    let mut has_paratext = false;

    let format_frame_label = |frame: &DivFrame| -> Option<String> {
        if let Some(ref h) = frame.head {
            let trimmed = h.trim();
            if !trimmed.is_empty() {
                return Some(trimmed.to_string());
            }
        }
        let n = frame
            .n_attr
            .as_deref()
            .map(str::trim)
            .filter(|s| !s.is_empty())?;
        let prefix = match frame.dtype.as_str() {
            "act" => "Act",
            "scene" => "Scene",
            "part" => "Part",
            "book" => "Book",
            "volume" | "vol" => "Volume",
            "chapter" => "Chapter",
            "canto" => "Canto",
            _ => return None,
        };
        Some(format!("{prefix} {n}"))
    };

    let compose_hierarchical_title =
        |stack: &[DivFrame], leaf_title: Option<String>| -> Option<String> {
            // Collect ancestor container headings (e.g., Act 1, Part I, Book II)
            let mut parts: Vec<String> = Vec::new();
            let ancestors = if stack.len() > 1 {
                &stack[..stack.len() - 1]
            } else {
                &[]
            };
            for frame in ancestors {
                if !matches!(
                    frame.dtype.as_str(),
                    "act" | "part" | "book" | "volume" | "vol" | "section" | "canto"
                ) {
                    continue;
                }
                if let Some(lbl) = format_frame_label(frame)
                    && lbl.chars().count() <= 80
                    && !parts.iter().any(|p| p.eq_ignore_ascii_case(&lbl))
                {
                    parts.push(lbl);
                }
            }

            let leaf = leaf_title.or_else(|| stack.last().and_then(format_frame_label));
            match (parts.is_empty(), leaf) {
                (true, l) => l,
                (false, None) => Some(parts.join(", ")),
                (false, Some(l)) => {
                    // Avoid duplicating an ancestor label already embedded in the leaf heading
                    // (e.g., DraCor "<head>ACTVS 1. SCENA 2.</head>" inside "<div type='act'><head>ACTVS 1.</head>")
                    let l_norm = l.to_ascii_lowercase();
                    let filtered: Vec<String> = parts
                        .into_iter()
                        .filter(|p| {
                            let p_norm = p.trim_end_matches('.').to_ascii_lowercase();
                            p_norm.is_empty() || !l_norm.contains(&p_norm)
                        })
                        .collect();
                    if filtered.is_empty() {
                        Some(l)
                    } else {
                        Some(format!("{}, {}", filtered.join(", "), l))
                    }
                }
            }
        };

    let flush_seg =
        |segs: &mut Vec<(SegmentDivision, SegmentKind, Option<String>, String, String)>,
         div: SegmentDivision,
         kind: SegmentKind,
         title: &mut Option<String>,
         text: &mut String,
         html: &mut String| {
            let cleaned = normalize_paragraphs(text);
            if !cleaned.is_empty() {
                segs.push((div, kind, title.take(), cleaned, std::mem::take(html)));
            } else {
                title.take();
                html.clear();
            }
            text.clear();
        };

    loop {
        match reader.read_event_into(&mut buf) {
            Ok(Event::Start(ref e)) => {
                let name = local_name_str(e).to_ascii_lowercase();
                if name == "text" {
                    in_text = true;
                    continue;
                }
                if !in_text {
                    continue;
                }
                if skip_depth > 0 {
                    skip_depth += 1;
                    continue;
                }
                // Skip non-reading critical apparatus / page headers / editorial notes
                if matches!(
                    name.as_str(),
                    "note" | "rdg" | "del" | "fw" | "figdesc" | "castlist" | "teiheader"
                ) {
                    if name == "castlist" {
                        has_drama = true;
                    }
                    skip_depth = 1;
                    continue;
                }

                match name.as_str() {
                    "front" => {
                        flush_seg(
                            &mut segments_raw,
                            current_div_kind,
                            cur_kind,
                            &mut cur_title,
                            &mut cur_text,
                            &mut cur_html,
                        );
                        current_div_kind = SegmentDivision::Frontmatter;
                        cur_kind = SegmentKind::Preface;
                        has_paratext = true;
                    }
                    "body" => {
                        flush_seg(
                            &mut segments_raw,
                            current_div_kind,
                            cur_kind,
                            &mut cur_title,
                            &mut cur_text,
                            &mut cur_html,
                        );
                        current_div_kind = SegmentDivision::Bodymatter;
                        cur_kind = SegmentKind::Chapter;
                    }
                    "back" => {
                        flush_seg(
                            &mut segments_raw,
                            current_div_kind,
                            cur_kind,
                            &mut cur_title,
                            &mut cur_text,
                            &mut cur_html,
                        );
                        current_div_kind = SegmentDivision::Backmatter;
                        cur_kind = SegmentKind::Appendix;
                        has_paratext = true;
                    }
                    "div" | "div1" | "div2" | "div3" => {
                        let dtype = attr_val(e, "type").unwrap_or_default().to_ascii_lowercase();
                        let n_attr = attr_val(e, "n");
                        let is_structural_split = div_stack.len() <= 1
                            || matches!(
                                dtype.as_str(),
                                "chapter"
                                    | "act"
                                    | "scene"
                                    | "story"
                                    | "episode"
                                    | "letter"
                                    | "poem"
                                    | "book"
                                    | "part"
                                    | "level3"
                            );
                        if is_structural_split {
                            let final_title =
                                compose_hierarchical_title(&div_stack, cur_title.take());
                            let mut t_opt = final_title;
                            flush_seg(
                                &mut segments_raw,
                                current_div_kind,
                                cur_kind,
                                &mut t_opt,
                                &mut cur_text,
                                &mut cur_html,
                            );
                            cur_kind = match dtype.as_str() {
                                "act" => {
                                    has_drama = true;
                                    SegmentKind::Act
                                }
                                "scene" => {
                                    has_drama = true;
                                    SegmentKind::Scene
                                }
                                "poem" | "canto" | "sonnet" => {
                                    has_verse = true;
                                    SegmentKind::Poem
                                }
                                "letter" | "epistle" => SegmentKind::Letter,
                                "preface" | "introduction" => SegmentKind::Preface,
                                "dedication" => SegmentKind::Dedication,
                                "appendix" => SegmentKind::Appendix,
                                _ => {
                                    if current_div_kind == SegmentDivision::Bodymatter {
                                        SegmentKind::Chapter
                                    } else {
                                        SegmentKind::Section
                                    }
                                }
                            };
                        }
                        div_stack.push(DivFrame {
                            dtype,
                            n_attr,
                            head: None,
                            is_structural: is_structural_split,
                        });
                    }
                    "head" => {
                        capturing_head = true;
                        head_buf.clear();
                    }
                    "p" => {
                        cur_html.push_str("<p>");
                    }
                    "sp" => {
                        has_drama = true;
                        cur_html.push_str("<div class=\"speech\">");
                    }
                    "speaker" => {
                        has_drama = true;
                        in_speaker = true;
                        cur_html.push_str("<span class=\"speaker\">");
                    }
                    "stage" => {
                        has_drama = true;
                        in_stage = true;
                        cur_text.push('[');
                        cur_html.push_str("<em class=\"stage\">");
                    }
                    "lg" => {
                        has_verse = true;
                        cur_html.push_str("<div class=\"stanza\">");
                    }
                    "l" => {
                        has_verse = true;
                        cur_html.push_str("<span class=\"line\">");
                    }
                    _ => {}
                }
            }
            Ok(Event::Text(ref e)) => {
                if !in_text || skip_depth > 0 {
                    continue;
                }
                if let Ok(t) = e.unescape() {
                    if capturing_head {
                        head_buf.push_str(&t);
                    } else {
                        cur_text.push_str(&t);
                        cur_html.push_str(&escape_xml(&t));
                    }
                }
            }
            Ok(Event::End(ref e)) => {
                let name = local_end_name_str(e).to_ascii_lowercase();
                if name == "text" {
                    in_text = false;
                    continue;
                }
                if !in_text {
                    continue;
                }
                if skip_depth > 0 {
                    skip_depth -= 1;
                    continue;
                }
                match name.as_str() {
                    "div" | "div1" | "div2" | "div3" => {
                        if let Some(frame) = div_stack.last()
                            && frame.is_structural
                            && !cur_text.trim().is_empty()
                        {
                            let mut t_opt =
                                compose_hierarchical_title(&div_stack, cur_title.take());
                            flush_seg(
                                &mut segments_raw,
                                current_div_kind,
                                cur_kind,
                                &mut t_opt,
                                &mut cur_text,
                                &mut cur_html,
                            );
                        }
                        div_stack.pop();
                    }
                    "head" if capturing_head => {
                        capturing_head = false;
                        let h = collapse_ws(&head_buf);
                        if !h.is_empty() {
                            if let Some(frame) = div_stack.last_mut() {
                                // Prefer a structural label (e.g., "ACTVS 1." after a play-title <head>)
                                let looks_structural = {
                                    let hl = h.to_ascii_lowercase();
                                    hl.starts_with("act")
                                        || hl.starts_with("akt")
                                        || hl.starts_with("atto")
                                        || hl.starts_with("scene")
                                        || hl.starts_with("scène")
                                        || hl.starts_with("scena")
                                        || hl.starts_with("szene")
                                        || hl.starts_with("aufzug")
                                        || hl.starts_with("auftritt")
                                        || hl.starts_with("part")
                                        || hl.starts_with("book")
                                        || hl.starts_with("chapter")
                                };
                                if frame.head.is_none() || looks_structural {
                                    frame.head = Some(h.clone());
                                }
                            }
                            if cur_title.is_none() {
                                cur_title = Some(h.clone());
                            }
                            cur_html.push_str(&format!("<h2>{}</h2>\n", escape_xml(&h)));
                        }
                    }
                    "p" => {
                        cur_text.push_str("\n\n");
                        cur_html.push_str("</p>\n");
                    }
                    "sp" => {
                        cur_text.push_str("\n\n");
                        cur_html.push_str("</div>\n");
                    }
                    "speaker" => {
                        in_speaker = false;
                        cur_text.push_str(". ");
                        cur_html.push_str("</span> ");
                    }
                    "stage" => {
                        in_stage = false;
                        cur_text.push_str("] ");
                        cur_html.push_str("</em> ");
                    }
                    "lg" => {
                        cur_text.push_str("\n\n");
                        cur_html.push_str("</div>\n");
                    }
                    "l" => {
                        cur_text.push('\n');
                        cur_html.push_str("</span><br/>\n");
                    }
                    _ => {}
                }
            }
            Ok(Event::Empty(ref e)) => {
                let name = local_name_str(e).to_ascii_lowercase();
                if in_text && skip_depth == 0 && matches!(name.as_str(), "lb" | "br") {
                    cur_text.push('\n');
                    cur_html.push_str("<br/>\n");
                }
            }
            Ok(Event::Eof) => break,
            Err(e) => bail!("TEI body XML parse error: {e}"),
            _ => {}
        }
        buf.clear();
    }

    let _ = (in_speaker, in_stage);
    flush_seg(
        &mut segments_raw,
        current_div_kind,
        cur_kind,
        &mut cur_title,
        &mut cur_text,
        &mut cur_html,
    );

    let mut plain_text = String::new();
    let mut clean_html = String::from("<article class=\"corpus-tei\">\n");
    let mut segments: Vec<Segment> = Vec::with_capacity(segments_raw.len());
    let mut chapter_count: i64 = 0;

    for (idx, (div, kind, title, text, html)) in segments_raw.into_iter().enumerate() {
        if !plain_text.is_empty() {
            plain_text.push_str("\n\n");
        }
        let char_offset = plain_text.chars().count() as i64;
        let char_len = text.chars().count() as i64;
        let word_count = text.split_whitespace().count() as i64;
        if div == SegmentDivision::Bodymatter && word_count >= 20 {
            chapter_count += 1;
        }
        plain_text.push_str(&text);
        let section_html = format!("<section class=\"tei-seg\">\n{html}</section>\n");
        clean_html.push_str(&section_html);

        segments.push(Segment {
            segment_idx: idx as i64,
            division: div,
            kind,
            title,
            word_count,
            char_offset,
            char_len,
            text,
            html: Some(section_html),
            page_numbers: Vec::new(),
        });
    }
    clean_html.push_str("</article>\n");

    let word_count = plain_text.split_whitespace().count() as i64;
    let char_count = plain_text.chars().count() as i64;
    let minhash_hex = compute_minhash_hex(&plain_text);

    Ok(ExtractedText {
        raw_bytes: xml.as_bytes().to_vec(),
        clean_html,
        plain_text,
        tei_xml: Some(xml.to_string()),
        segments,
        markup_format: MarkupFormat::TeiP5,
        quality_tier: QualityTier::GoldTei,
        word_count,
        char_count,
        chapter_count: chapter_count.max(1),
        has_verse,
        has_drama,
        has_paratext,
        minhash_hex,
    })
}

fn make_agent(
    source_prefix: &str,
    raw_name: &str,
    wikidata_qid: Option<String>,
    viaf_id: Option<String>,
) -> Agent {
    // Parse optional lifespan like "Austen, Jane, 1775-1817"
    static LIFE_RE: OnceLock<Regex> = OnceLock::new();
    let re = LIFE_RE.get_or_init(|| {
        Regex::new(r",?\s*(\d{3,4})\s*[-–]\s*(\d{3,4})?\s*$").expect("valid lifespan regex")
    });
    let mut birth_year = None;
    let mut death_year = None;
    let clean_name = if let Some(caps) = re.captures(raw_name) {
        birth_year = caps.get(1).and_then(|m| m.as_str().parse::<i32>().ok());
        death_year = caps.get(2).and_then(|m| m.as_str().parse::<i32>().ok());
        re.replace(raw_name, "")
            .trim()
            .trim_end_matches(',')
            .to_string()
    } else {
        raw_name.trim().to_string()
    };

    let sort_name = normalize_sort_title(&clean_name);
    let agent_id = if let Some(ref q) = wikidata_qid {
        format!("wd:{q}")
    } else {
        format!("{source_prefix}:agent:{}", sort_name.replace(' ', "_"))
    };
    Agent {
        agent_id,
        name: clean_name,
        sort_name,
        birth_year,
        death_year,
        wikidata_qid,
        viaf_id,
        gender: None,
        nationality: None,
    }
}

fn local_name_str(e: &BytesStart<'_>) -> String {
    let qn = e.local_name();
    String::from_utf8_lossy(qn.as_ref()).to_string()
}

fn local_end_name_str(e: &BytesEnd<'_>) -> String {
    let qn = e.local_name();
    String::from_utf8_lossy(qn.as_ref()).to_string()
}

fn attr_val(e: &BytesStart<'_>, target: &str) -> Option<String> {
    for attr in e.attributes().flatten() {
        let key = String::from_utf8_lossy(attr.key.as_ref());
        let local = key.rsplit(':').next().unwrap_or(&key);
        if (key.eq_ignore_ascii_case(target) || local.eq_ignore_ascii_case(target))
            && let Ok(v) = attr.unescape_value()
        {
            let s = v.trim().to_string();
            if !s.is_empty() {
                return Some(s);
            }
        }
    }
    None
}

fn extract_qid(s: &str) -> Option<String> {
    static QID_RE: OnceLock<Regex> = OnceLock::new();
    let re = QID_RE.get_or_init(|| Regex::new(r"\b(Q\d{2,10})\b").expect("valid qid regex"));
    re.captures(s).map(|c| c[1].to_string())
}

fn extract_viaf(s: &str) -> Option<String> {
    static VIAF_RE: OnceLock<Regex> = OnceLock::new();
    let re = VIAF_RE.get_or_init(|| Regex::new(r"viaf\.org/viaf/(\d+)").expect("valid viaf regex"));
    re.captures(s).map(|c| c[1].to_string())
}

fn parse_year_opt(s: &str) -> Option<i32> {
    static YR_RE: OnceLock<Regex> = OnceLock::new();
    let re = YR_RE.get_or_init(|| Regex::new(r"(-?\d{3,4})").expect("valid year regex"));
    re.captures(s)
        .and_then(|c| c[1].parse::<i32>().ok())
        .filter(|&y| (-3000..=1950).contains(&y))
}

fn normalize_lang(raw: &str) -> String {
    let l = raw.trim().to_ascii_lowercase();
    let base = l.split(['-', '_']).next().unwrap_or(&l);
    match base {
        "eng" | "en" => "en",
        "fra" | "fre" | "fr" => "fr",
        "deu" | "ger" | "de" => "de",
        "spa" | "es" => "es",
        "ita" | "it" => "it",
        "por" | "pt" => "pt",
        "rus" | "ru" => "ru",
        "nld" | "dut" | "nl" => "nl",
        "pol" | "pl" => "pl",
        "swe" | "sv" => "sv",
        "nor" | "nob" | "nno" | "no" => "no",
        "ces" | "cze" | "cs" => "cs",
        "hun" | "hu" => "hu",
        "ron" | "rum" | "ro" => "ro",
        "srp" | "sr" => "sr",
        "slv" | "sl" => "sl",
        "ukr" | "uk" => "uk",
        "grc" | "ell" | "gre" | "el" => "el",
        "lat" | "la" => "la",
        "heb" | "he" => "he",
        "yid" | "yi" => "yi",
        "est" | "et" => "et",
        "fin" | "fi" => "fi",
        other => return other.to_string(),
    }
    .to_string()
}

fn collapse_ws(s: &str) -> String {
    s.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn normalize_paragraphs(raw: &str) -> String {
    raw.split("\n\n")
        .map(|p| {
            p.lines()
                .map(|ln| ln.split_whitespace().collect::<Vec<_>>().join(" "))
                .filter(|ln| !ln.is_empty())
                .collect::<Vec<_>>()
                .join("\n")
        })
        .filter(|p| !p.is_empty())
        .collect::<Vec<_>>()
        .join("\n\n")
}

fn escape_xml(s: &str) -> String {
    s.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

fn strip_xml_decl(raw: &str) -> &str {
    let trimmed = raw.trim_start();
    if trimmed.starts_with("<?xml")
        && let Some(end) = trimmed.find("?>")
    {
        return trimmed[end + 2..].trim_start();
    }
    trimmed
}

fn extract_inner_tag(raw: &str, tag: &str) -> Option<String> {
    let open = format!("<{tag}");
    let close = format!("</{tag}>");
    let s = raw.find(&open)?;
    let e = raw[s..].find(&close)? + s + close.len();
    Some(raw[s..e].to_string())
}

fn extract_element_inner(raw: &str, tag: &str) -> Option<String> {
    let open = format!("<{tag}");
    let close = format!("</{tag}>");
    let s = raw.find(&open)?;
    let gt = raw[s..].find('>')? + s + 1;
    let e = raw[gt..].rfind(&close)? + gt;
    Some(raw[gt..e].to_string())
}
