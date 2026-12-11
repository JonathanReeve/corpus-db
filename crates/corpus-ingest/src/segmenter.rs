use std::collections::HashSet;
use std::sync::OnceLock;

use corpus_core::{MarkupFormat, QualityTier, Segment, SegmentDivision, SegmentKind};
use regex::Regex;
use scraper::{ElementRef, Html, Node, Selector};

use crate::adapter::ExtractedText;
use crate::minhash::compute_minhash_hex;

/// Process raw HTML5 or legacy HTML from Project Gutenberg into clean semantic HTML5,
/// clean plain text, structural segments (separating paratext from bodymatter), and quality tier.
pub fn segment_pg_html(raw_html: &str, raw_bytes: Vec<u8>) -> ExtractedText {
    let doc = Html::parse_document(raw_html);

    let has_modern_boilerplate = select_any(&doc, "section.pg-boilerplate, #pg-header, #pg-footer");
    let has_chapter_divs = select_any(&doc, "div.chapter, section.chapter");
    let has_pre = select_any(&doc, "body > pre, pre");

    // Detect legacy `<pre>`-wrapped HTML books (common in older PG files like pg46.html).
    if has_pre && !has_chapter_divs {
        let pre_sel = Selector::parse("pre").expect("valid selector");
        let pre_text: String = doc
            .select(&pre_sel)
            .map(|el| el.text().collect::<String>())
            .collect::<Vec<_>>()
            .join("\n\n");
        let body_sel = Selector::parse("body").expect("valid selector");
        let body_len: usize = doc
            .select(&body_sel)
            .map(|el| el.text().map(str::len).sum::<usize>())
            .sum();
        if pre_text.len() * 2 >= body_len && !pre_text.trim().is_empty() {
            let mut extracted = segment_plain_text(&pre_text, raw_bytes);
            extracted.markup_format = MarkupFormat::LegacyHtml;
            extracted.quality_tier = QualityTier::LegacyPgHtml;
            return extracted;
        }
    }

    let (markup_format, quality_tier) = if has_modern_boilerplate || has_chapter_divs {
        (MarkupFormat::Html5, QualityTier::DpHtml5)
    } else {
        (MarkupFormat::LegacyHtml, QualityTier::LegacyPgHtml)
    };

    // Collect ToC target IDs (`<a href="#link2HCH0001">`) to help identify chapter boundaries.
    let toc_targets = collect_toc_targets(&doc);

    let body_sel = Selector::parse("body").expect("valid selector");
    let Some(body) = doc.select(&body_sel).next() else {
        return segment_plain_text(raw_html, raw_bytes);
    };

    // Strategy A: Structured block containers (`div.chapter`, `div.preface`, `div.footnotes`, `section`, etc.)
    let mut raw_sections: Vec<RawSection> = Vec::new();
    let structured_containers = collect_structured_containers(body, &toc_targets);

    if !structured_containers.is_empty() {
        for el in structured_containers {
            if is_pg_boilerplate(el) {
                continue;
            }
            let (division, kind, title) = classify_element(el);
            let (text, html, pages, has_verse, has_drama) = extract_element_content(el);
            if text.trim().is_empty() {
                continue;
            }
            raw_sections.push(RawSection {
                division,
                kind,
                title,
                text,
                html,
                page_numbers: pages,
                has_verse,
                has_drama,
            });
        }
    }

    // Strategy B: Legacy HTML without container `<div>`s — walk direct children of `<body>`,
    // stripping `*** START/END OF ... ***` markers and splitting on `<h2>`/`<h3>` headings.
    if raw_sections.is_empty() {
        raw_sections = extract_heading_split_sections(body);
    }

    // Fallback: single bodymatter section if nothing else matched.
    if raw_sections.is_empty() {
        let (text, html, pages, has_verse, has_drama) = extract_element_content(body);
        let stripped = strip_pg_text_boilerplate(&text);
        if !stripped.trim().is_empty() {
            raw_sections.push(RawSection {
                division: SegmentDivision::Bodymatter,
                kind: SegmentKind::Body,
                title: None,
                text: stripped,
                html,
                page_numbers: pages,
                has_verse,
                has_drama,
            });
        }
    }

    finalize_extracted(raw_bytes, raw_sections, markup_format, quality_tier)
}

/// Process plain-text Project Gutenberg files (Tier 4 fallback) with boilerplate stripping,
/// Chapter Captor-style heading detection, and verse-protection heuristics.
pub fn segment_plain_text(raw_text: &str, raw_bytes: Vec<u8>) -> ExtractedText {
    let cleaned = strip_pg_text_boilerplate(raw_text);
    let normalized = cleaned.replace("\r\n", "\n").replace('\r', "\n");

    let lines: Vec<&str> = normalized.lines().collect();
    let mut raw_sections: Vec<RawSection> = Vec::new();
    let mut current_title: Option<String> = None;
    let mut current_div = SegmentDivision::Bodymatter;
    let mut current_kind = SegmentKind::Body;
    let mut current_lines: Vec<&str> = Vec::new();

    for line in lines {
        let trimmed = line.trim();
        if let Some((div, kind, heading)) = detect_plain_heading(trimmed) {
            flush_plain_section(
                &mut raw_sections,
                current_div,
                current_kind,
                current_title.take(),
                &mut current_lines,
            );
            current_div = div;
            current_kind = kind;
            current_title = Some(heading);
        } else {
            current_lines.push(line);
        }
    }
    flush_plain_section(
        &mut raw_sections,
        current_div,
        current_kind,
        current_title.take(),
        &mut current_lines,
    );

    if raw_sections.is_empty() && !normalized.trim().is_empty() {
        let (text, html, has_verse) = format_plain_paragraphs(&normalized);
        raw_sections.push(RawSection {
            division: SegmentDivision::Bodymatter,
            kind: SegmentKind::Body,
            title: None,
            text,
            html,
            page_numbers: Vec::new(),
            has_verse,
            has_drama: false,
        });
    }

    finalize_extracted(
        raw_bytes,
        raw_sections,
        MarkupFormat::PlainText,
        QualityTier::PlainText,
    )
}

struct RawSection {
    division: SegmentDivision,
    kind: SegmentKind,
    title: Option<String>,
    text: String,
    html: String,
    page_numbers: Vec<String>,
    has_verse: bool,
    has_drama: bool,
}

fn finalize_extracted(
    raw_bytes: Vec<u8>,
    raw_sections: Vec<RawSection>,
    markup_format: MarkupFormat,
    quality_tier: QualityTier,
) -> ExtractedText {
    let mut segments = Vec::with_capacity(raw_sections.len());
    let mut plain_parts = Vec::with_capacity(raw_sections.len());
    let mut html_parts = Vec::with_capacity(raw_sections.len() + 2);
    html_parts.push("<article class=\"cdb-work\">".to_string());

    let mut offset = 0i64;
    let mut has_verse = false;
    let mut has_drama = false;
    let mut has_paratext = false;
    let mut bodymatter_count = 0i64;

    for (idx, sec) in raw_sections.into_iter().enumerate() {
        let trimmed_text = sec.text.trim().to_string();
        if trimmed_text.is_empty() {
            continue;
        }
        has_verse |= sec.has_verse;
        has_drama |= sec.has_drama;
        if sec.division != SegmentDivision::Bodymatter {
            has_paratext = true;
        } else {
            bodymatter_count += 1;
        }

        let words = count_words(&trimmed_text);
        let char_len = trimmed_text.chars().count() as i64;
        let sec_html = format!(
            "<section class=\"cdb-segment\" data-index=\"{idx}\" data-division=\"{}\" data-kind=\"{}\">{}</section>",
            sec.division.as_str(),
            sec.kind.as_str(),
            sec.html
        );
        html_parts.push(sec_html.clone());
        plain_parts.push(trimmed_text.clone());

        segments.push(Segment {
            segment_idx: idx as i64,
            division: sec.division,
            kind: sec.kind,
            title: sec.title,
            word_count: words,
            char_offset: offset,
            char_len,
            text: trimmed_text,
            html: Some(sec_html),
            page_numbers: sec.page_numbers,
        });

        offset += char_len + 2; // +2 for "\n\n" separator
    }

    html_parts.push("</article>".to_string());

    let plain_text = plain_parts.join("\n\n");
    let clean_html = html_parts.join("\n");
    let word_count = count_words(&plain_text);
    let char_count = plain_text.chars().count() as i64;
    let minhash_hex = compute_minhash_hex(&plain_text);

    ExtractedText {
        raw_bytes,
        clean_html,
        plain_text,
        tei_xml: None,
        segments,
        markup_format,
        quality_tier,
        word_count,
        char_count,
        chapter_count: bodymatter_count,
        has_verse,
        has_drama,
        has_paratext,
        minhash_hex,
    }
}

fn select_any(doc: &Html, selector: &str) -> bool {
    Selector::parse(selector)
        .map(|s| doc.select(&s).next().is_some())
        .unwrap_or(false)
}

fn is_pg_boilerplate(el: ElementRef<'_>) -> bool {
    let v = el.value();
    if let Some(id) = v.id() {
        let lower = id.to_ascii_lowercase();
        if lower == "pg-header"
            || lower == "pg-footer"
            || lower == "pg-machine-header"
            || lower == "pg-start-separator"
            || lower == "pg-end-separator"
        {
            return true;
        }
    }
    v.classes().any(|c| {
        let l = c.to_ascii_lowercase();
        l == "pg-boilerplate" || l == "pgheader" || l == "pgfooter"
    })
}

fn collect_toc_targets(doc: &Html) -> HashSet<String> {
    let mut set = HashSet::new();
    if let Ok(sel) = Selector::parse("a[href^=\"#\"]") {
        for a in doc.select(&sel) {
            if let Some(href) = a.value().attr("href")
                && let Some(id) = href.strip_prefix('#')
                && !id.is_empty()
                && !id.starts_with("page_")
                && !id.starts_with("pg-")
            {
                set.insert(id.to_string());
            }
        }
    }
    set
}

fn collect_structured_containers<'a>(
    body: ElementRef<'a>,
    toc_targets: &HashSet<String>,
) -> Vec<ElementRef<'a>> {
    let mut out = Vec::new();
    for child in body.children() {
        let Some(el) = ElementRef::wrap(child) else {
            continue;
        };
        if is_pg_boilerplate(el) {
            continue;
        }
        let tag = el.value().name();
        if matches!(tag, "div" | "section") {
            let is_structural = el.value().classes().any(|c| {
                matches!(
                    c.to_ascii_lowercase().as_str(),
                    "chapter"
                        | "preface"
                        | "dedication"
                        | "toc"
                        | "frontmatter"
                        | "backmatter"
                        | "footnotes"
                        | "appendix"
                        | "epilogue"
                        | "poem"
                        | "letter"
                )
            }) || el.value().id().is_some_and(|id| toc_targets.contains(id));

            if is_structural {
                out.push(el);
            }
        }
    }
    out
}

fn classify_element(el: ElementRef<'_>) -> (SegmentDivision, SegmentKind, Option<String>) {
    let classes: Vec<String> = el
        .value()
        .classes()
        .map(|c| c.to_ascii_lowercase())
        .collect();

    let heading_text = find_first_heading(el);
    let heading_lower = heading_text
        .as_deref()
        .unwrap_or_default()
        .to_ascii_lowercase();

    if classes.iter().any(|c| c == "toc")
        || heading_lower == "contents"
        || heading_lower == "table of contents"
    {
        return (SegmentDivision::Frontmatter, SegmentKind::Toc, heading_text);
    }
    if classes.iter().any(|c| c == "dedication") || heading_lower.starts_with("dedication") {
        return (
            SegmentDivision::Frontmatter,
            SegmentKind::Dedication,
            heading_text,
        );
    }
    if classes.iter().any(|c| c == "preface" || c == "frontmatter")
        || heading_lower.starts_with("preface")
        || heading_lower.starts_with("préface")
        || heading_lower.starts_with("foreword")
        || heading_lower.starts_with("etymology")
        || heading_lower.starts_with("extracts")
        || heading_lower.starts_with("dramatis personae")
    {
        return (
            SegmentDivision::Frontmatter,
            SegmentKind::Preface,
            heading_text,
        );
    }
    if classes.iter().any(|c| c == "footnotes") || heading_lower.starts_with("footnote") {
        return (
            SegmentDivision::Backmatter,
            SegmentKind::Footnote,
            heading_text,
        );
    }
    if classes
        .iter()
        .any(|c| c == "appendix" || c == "epilogue" || c == "backmatter")
        || heading_lower.starts_with("appendix")
        || heading_lower.starts_with("epilogue")
        || heading_lower.starts_with("afterword")
    {
        return (
            SegmentDivision::Backmatter,
            SegmentKind::Appendix,
            heading_text,
        );
    }
    if heading_lower.starts_with("act ") || heading_lower == "prologue" {
        return (SegmentDivision::Bodymatter, SegmentKind::Act, heading_text);
    }
    if heading_lower.starts_with("scene ") {
        return (
            SegmentDivision::Bodymatter,
            SegmentKind::Scene,
            heading_text,
        );
    }
    if heading_lower.starts_with("letter ") {
        return (
            SegmentDivision::Bodymatter,
            SegmentKind::Letter,
            heading_text,
        );
    }
    if classes.iter().any(|c| c == "poem") || is_primarily_poem(el) {
        return (SegmentDivision::Bodymatter, SegmentKind::Poem, heading_text);
    }

    (
        SegmentDivision::Bodymatter,
        SegmentKind::Chapter,
        heading_text,
    )
}

fn find_first_heading(el: ElementRef<'_>) -> Option<String> {
    let sel = Selector::parse("h2, h3, h4, h1").ok()?;
    el.select(&sel)
        .next()
        .map(|h| collapse_ws(&h.text().collect::<String>()))
        .filter(|s| !s.is_empty())
}

fn is_primarily_poem(el: ElementRef<'_>) -> bool {
    let Ok(poem_sel) = Selector::parse("div.poem, div.stanza") else {
        return false;
    };
    let Ok(p_sel) = Selector::parse("p") else {
        return false;
    };
    el.select(&poem_sel).next().is_some() && el.select(&p_sel).next().is_none()
}

/// Extract clean text (preserving verse line breaks, stripping print page numbers into `pages`),
/// normalized inner HTML, page numbers, and verse/drama flags from a container element.
fn extract_element_content(el: ElementRef<'_>) -> (String, String, Vec<String>, bool, bool) {
    let mut text_blocks: Vec<String> = Vec::new();
    let mut html_blocks: Vec<String> = Vec::new();
    let mut pages: Vec<String> = Vec::new();
    let mut has_verse = false;
    let mut has_drama = false;

    collect_node_content(
        el,
        &mut text_blocks,
        &mut html_blocks,
        &mut pages,
        &mut has_verse,
        &mut has_drama,
    );

    let plain = text_blocks
        .into_iter()
        .filter(|b| !b.trim().is_empty())
        .collect::<Vec<_>>()
        .join("\n\n");
    let html = html_blocks.join("\n");
    (plain, html, pages, has_verse, has_drama)
}

fn collect_node_content(
    el: ElementRef<'_>,
    text_blocks: &mut Vec<String>,
    html_blocks: &mut Vec<String>,
    pages: &mut Vec<String>,
    has_verse: &mut bool,
    has_drama: &mut bool,
) {
    for child in el.children() {
        let Some(child_el) = ElementRef::wrap(child) else {
            continue;
        };
        if is_pg_boilerplate(child_el) {
            continue;
        }
        let tag = child_el.value().name();
        let classes: Vec<String> = child_el
            .value()
            .classes()
            .map(|c| c.to_ascii_lowercase())
            .collect();

        if classes.iter().any(|c| c == "drama" || c == "stage") {
            *has_drama = true;
        }

        match tag {
            "h1" | "h2" | "h3" | "h4" => {
                extract_page_anchors(child_el, pages);
                let txt = extract_inline_text_without_pageno(child_el);
                let txt = collapse_ws(&txt);
                if !txt.is_empty() {
                    text_blocks.push(txt.clone());
                    html_blocks.push(format!("<{tag}>{}</{tag}>", escape_html(&txt)));
                }
            }
            "hr" => {
                html_blocks.push("<hr class=\"scene-break\"/>".to_string());
                text_blocks.push("* * *".to_string());
            }
            "div" if classes.iter().any(|c| c == "poem" || c == "stanza") => {
                *has_verse = true;
                extract_page_anchors(child_el, pages);
                let verse_text = extract_verse_text(child_el);
                if !verse_text.is_empty() {
                    text_blocks.push(verse_text.clone());
                    let html_lines: Vec<String> = verse_text
                        .lines()
                        .map(|l| format!("<span class=\"verse-line\">{}</span>", escape_html(l)))
                        .collect();
                    html_blocks.push(format!(
                        "<div class=\"poem\">{}</div>",
                        html_lines.join("<br/>\n")
                    ));
                }
            }
            "p" | "blockquote" | "li" => {
                extract_page_anchors(child_el, pages);
                let txt = collapse_ws(&extract_inline_text_without_pageno(child_el));
                if !txt.is_empty() {
                    text_blocks.push(txt.clone());
                    let cls_attr = if classes.iter().any(|c| c == "drama") {
                        " class=\"drama\""
                    } else if classes.iter().any(|c| c == "stage") {
                        " class=\"stage\""
                    } else {
                        ""
                    };
                    html_blocks.push(format!("<{tag}{cls_attr}>{}</{tag}>", escape_html(&txt)));
                }
            }
            "ul" | "ol" | "div" | "section" => {
                collect_node_content(
                    child_el,
                    text_blocks,
                    html_blocks,
                    pages,
                    has_verse,
                    has_drama,
                );
            }
            _ => {}
        }
    }
}

fn extract_page_anchors(el: ElementRef<'_>, pages: &mut Vec<String>) {
    if let Ok(sel) = Selector::parse("a.x-ebookmaker-pageno, span.pagenum, a.pagenum") {
        for a in el.select(&sel) {
            if let Some(id) = a.value().id()
                && let Some(num) = id.strip_prefix("page_")
            {
                pages.push(num.to_string());
                continue;
            }
            if let Some(title) = a.value().attr("title") {
                let cleaned = title.trim_matches(|c| c == '[' || c == ']' || c == ' ');
                if !cleaned.is_empty() {
                    pages.push(cleaned.to_string());
                }
            }
        }
    }
}

fn extract_inline_text_without_pageno(el: ElementRef<'_>) -> String {
    let mut out = String::new();
    for node in el.children() {
        match node.value() {
            Node::Text(t) => out.push_str(t),
            Node::Element(elem) => {
                let is_pageno = elem
                    .classes()
                    .any(|c| matches!(c, "x-ebookmaker-pageno" | "pagenum"));
                if !is_pageno && let Some(child_el) = ElementRef::wrap(node) {
                    out.push_str(&extract_inline_text_without_pageno(child_el));
                }
            }
            _ => {}
        }
    }
    out
}

fn extract_verse_text(el: ElementRef<'_>) -> String {
    let mut lines: Vec<String> = Vec::new();
    let mut current = String::new();

    fn walk_verse(el: ElementRef<'_>, lines: &mut Vec<String>, current: &mut String) {
        for child in el.children() {
            match child.value() {
                Node::Text(t) => current.push_str(t),
                Node::Element(elem) => {
                    if elem.name() == "br" {
                        let trimmed = collapse_ws(current);
                        if !trimmed.is_empty() {
                            lines.push(trimmed);
                        }
                        current.clear();
                        continue;
                    }
                    let is_stanza = elem.classes().any(|c| c == "stanza");
                    if let Some(child_el) = ElementRef::wrap(child) {
                        walk_verse(child_el, lines, current);
                    }
                    if is_stanza {
                        let trimmed = collapse_ws(current);
                        if !trimmed.is_empty() {
                            lines.push(trimmed);
                        }
                        current.clear();
                        if !lines.last().is_some_and(String::is_empty) {
                            lines.push(String::new());
                        }
                    }
                }
                _ => {}
            }
        }
    }

    walk_verse(el, &mut lines, &mut current);
    let tail = collapse_ws(&current);
    if !tail.is_empty() {
        lines.push(tail);
    }
    while lines.last().is_some_and(String::is_empty) {
        lines.pop();
    }
    lines.join("\n")
}

/// Strategy B for legacy PG HTML without `<div class="chapter">`:
/// walks direct children of `<body>`, ignores text before START / after END markers,
/// and starts a new segment on each `<h2>` or `<h3>`.
fn extract_heading_split_sections(body: ElementRef<'_>) -> Vec<RawSection> {
    let mut children: Vec<ElementRef<'_>> = body
        .children()
        .filter_map(ElementRef::wrap)
        .filter(|el| !is_pg_boilerplate(*el))
        .collect();

    // Find START / END marker indices if present.
    let start_idx = children
        .iter()
        .position(|el| is_start_marker(&el.text().collect::<String>()));
    let end_idx = children
        .iter()
        .rposition(|el| is_end_marker(&el.text().collect::<String>()));

    let start = start_idx.map(|i| i + 1).unwrap_or(0);
    let end = end_idx.unwrap_or(children.len());
    if start < end && end <= children.len() {
        children = children[start..end].to_vec();
    }

    let mut sections: Vec<RawSection> = Vec::new();
    let mut cur_title: Option<String> = None;
    let mut cur_div = SegmentDivision::Bodymatter;
    let mut cur_kind = SegmentKind::Chapter;
    let mut cur_text_parts: Vec<String> = Vec::new();
    let mut cur_html_parts: Vec<String> = Vec::new();
    let mut cur_pages: Vec<String> = Vec::new();
    let mut cur_verse = false;
    let mut cur_drama = false;

    for el in children {
        let tag = el.value().name();
        if matches!(tag, "h2" | "h3") {
            if !cur_text_parts.is_empty() {
                sections.push(RawSection {
                    division: cur_div,
                    kind: cur_kind,
                    title: cur_title.take(),
                    text: cur_text_parts.join("\n\n"),
                    html: cur_html_parts.join("\n"),
                    page_numbers: std::mem::take(&mut cur_pages),
                    has_verse: cur_verse,
                    has_drama: cur_drama,
                });
                cur_text_parts.clear();
                cur_html_parts.clear();
                cur_verse = false;
                cur_drama = false;
            }
            let heading = collapse_ws(&el.text().collect::<String>());
            if let Some((d, k, h)) = classify_heading_text(&heading) {
                cur_div = d;
                cur_kind = k;
                cur_title = Some(h);
            } else {
                cur_div = SegmentDivision::Bodymatter;
                cur_kind = SegmentKind::Chapter;
                cur_title = Some(heading.clone());
            }
            cur_html_parts.push(format!("<{tag}>{}</{tag}>", escape_html(&heading)));
            cur_text_parts.push(heading);
        } else if tag == "h1" {
            // Skip document title header before first chapter.
            continue;
        } else {
            extract_page_anchors(el, &mut cur_pages);
            let txt = collapse_ws(&extract_inline_text_without_pageno(el));
            if !txt.is_empty() {
                cur_text_parts.push(txt.clone());
                cur_html_parts.push(format!("<p>{}</p>", escape_html(&txt)));
            }
        }
    }

    if !cur_text_parts.is_empty() {
        sections.push(RawSection {
            division: cur_div,
            kind: cur_kind,
            title: cur_title,
            text: cur_text_parts.join("\n\n"),
            html: cur_html_parts.join("\n"),
            page_numbers: cur_pages,
            has_verse: cur_verse,
            has_drama: cur_drama,
        });
    }

    sections
}

fn is_start_marker(s: &str) -> bool {
    let u = s.to_ascii_uppercase();
    u.contains("*** START OF") && u.contains("PROJECT GUTENBERG")
}

fn is_end_marker(s: &str) -> bool {
    let u = s.to_ascii_uppercase();
    u.contains("*** END OF") && u.contains("PROJECT GUTENBERG")
}

/// Strip Project Gutenberg legal header & footer from plain text.
pub fn strip_pg_text_boilerplate(text: &str) -> String {
    let lines: Vec<&str> = text.lines().collect();
    let start = lines
        .iter()
        .position(|l| is_start_marker(l))
        .map(|i| i + 1)
        .unwrap_or(0);
    let end = lines
        .iter()
        .rposition(|l| is_end_marker(l))
        .unwrap_or(lines.len());
    if start < end {
        lines[start..end].join("\n")
    } else {
        text.to_string()
    }
}

fn heading_regex() -> &'static Regex {
    static RE: OnceLock<Regex> = OnceLock::new();
    RE.get_or_init(|| {
        Regex::new(
            r"(?i)^(CHAPTER|CHAPITRE|STAVE|BOOK|PART|LETTER|ACT|SCENE|CANTO|SECTION|SONNET)\s+([IVXLCDM]+|\d+|ONE|TWO|THREE|FOUR|FIVE|SIX|SEVEN|EIGHT|NINE|TEN|THE\s+FIRST|THE\s+SECOND|THE\s+THIRD)\b.*$",
        )
        .expect("valid heading regex")
    })
}

fn detect_plain_heading(trimmed: &str) -> Option<(SegmentDivision, SegmentKind, String)> {
    if trimmed.is_empty() || trimmed.len() > 110 {
        return None;
    }
    if let Some(res) = classify_heading_text(trimmed) {
        return Some(res);
    }
    if heading_regex().is_match(trimmed) {
        let lower = trimmed.to_ascii_lowercase();
        let kind = if lower.starts_with("act ") {
            SegmentKind::Act
        } else if lower.starts_with("scene ") {
            SegmentKind::Scene
        } else if lower.starts_with("letter ") {
            SegmentKind::Letter
        } else {
            SegmentKind::Chapter
        };
        return Some((SegmentDivision::Bodymatter, kind, trimmed.to_string()));
    }
    None
}

fn classify_heading_text(trimmed: &str) -> Option<(SegmentDivision, SegmentKind, String)> {
    let lower = trimmed.trim_end_matches('.').to_ascii_lowercase();
    match lower.as_str() {
        "preface" | "the preface" | "préface" | "foreword" | "introduction" => Some((
            SegmentDivision::Frontmatter,
            SegmentKind::Preface,
            trimmed.to_string(),
        )),
        "dedication" => Some((
            SegmentDivision::Frontmatter,
            SegmentKind::Dedication,
            trimmed.to_string(),
        )),
        "contents" | "table of contents" => Some((
            SegmentDivision::Frontmatter,
            SegmentKind::Toc,
            trimmed.to_string(),
        )),
        "epilogue" | "appendix" | "afterword" => Some((
            SegmentDivision::Backmatter,
            SegmentKind::Appendix,
            trimmed.to_string(),
        )),
        "footnotes" | "notes" => Some((
            SegmentDivision::Backmatter,
            SegmentKind::Footnote,
            trimmed.to_string(),
        )),
        _ => None,
    }
}

fn flush_plain_section(
    out: &mut Vec<RawSection>,
    division: SegmentDivision,
    kind: SegmentKind,
    title: Option<String>,
    lines: &mut Vec<&str>,
) {
    let raw = lines.join("\n");
    lines.clear();
    if raw.trim().is_empty() {
        return;
    }
    let (body_text, mut html, has_verse) = format_plain_paragraphs(&raw);
    if body_text.trim().is_empty() {
        return;
    }
    if let Some(ref t) = title {
        html = format!("<h2>{}</h2>\n{html}", escape_html(t));
    }
    let final_kind = if has_verse && kind == SegmentKind::Body {
        SegmentKind::Poem
    } else {
        kind
    };
    out.push(RawSection {
        division,
        kind: final_kind,
        title,
        text: body_text,
        html,
        page_numbers: Vec::new(),
        has_verse,
        has_drama: false,
    });
}

/// Unwrap wrapped prose paragraphs while protecting verse stanzas using line-length
/// and indentation heuristics (short multi-line stanzas keep their line breaks).
fn format_plain_paragraphs(raw: &str) -> (String, String, bool) {
    let mut text_blocks = Vec::new();
    let mut html_blocks = Vec::new();
    let mut has_verse = false;

    for block in raw.split("\n\n") {
        let non_empty: Vec<&str> = block
            .lines()
            .map(str::trim_end)
            .filter(|l| !l.trim().is_empty())
            .collect();
        if non_empty.is_empty() {
            continue;
        }

        if looks_like_verse(&non_empty) {
            has_verse = true;
            let joined = non_empty
                .iter()
                .map(|l| l.trim())
                .collect::<Vec<_>>()
                .join("\n");
            let html_lines: Vec<String> = non_empty
                .iter()
                .map(|l| {
                    format!(
                        "<span class=\"verse-line\">{}</span>",
                        escape_html(l.trim())
                    )
                })
                .collect();
            text_blocks.push(joined);
            html_blocks.push(format!(
                "<div class=\"poem\">{}</div>",
                html_lines.join("<br/>\n")
            ));
        } else {
            let prose = non_empty
                .iter()
                .map(|l| l.trim())
                .collect::<Vec<_>>()
                .join(" ");
            let prose = collapse_ws(&prose);
            text_blocks.push(prose.clone());
            html_blocks.push(format!("<p>{}</p>", escape_html(&prose)));
        }
    }

    (text_blocks.join("\n\n"), html_blocks.join("\n"), has_verse)
}

fn looks_like_verse(lines: &[&str]) -> bool {
    if lines.len() < 2 {
        return false;
    }
    let lengths: Vec<usize> = lines.iter().map(|l| l.trim().chars().count()).collect();
    let max_len = *lengths.iter().max().unwrap_or(&0);
    let mean_len = lengths.iter().sum::<usize>() as f64 / lengths.len() as f64;

    // Wrapped PG prose lines typically run 65-75 chars; verse stanzas are shorter
    // and commonly start lines with uppercase letters or indentation.
    let capitalized_lines = lines
        .iter()
        .filter(|l| l.trim().chars().next().is_some_and(char::is_uppercase))
        .count();
    let indented_lines = lines
        .iter()
        .filter(|l| l.starts_with("  ") || l.starts_with('\t'))
        .count();

    (max_len <= 64
        && mean_len <= 58.0
        && (capitalized_lines * 2 >= lines.len() || indented_lines > 0))
        || (lines.len() >= 3 && max_len <= 55 && capitalized_lines == lines.len())
}

fn collapse_ws(s: &str) -> String {
    s.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn count_words(s: &str) -> i64 {
    s.split_whitespace().count() as i64
}

fn escape_html(s: &str) -> String {
    s.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
}
