use askama::Template;
use axum::extract::{Path, Query, State};
use axum::http::{StatusCode, header};
use axum::response::{Html, IntoResponse, Response};
use axum_extra::extract::cookie::CookieJar;
use corpus_core::{
    AnnotationSummary, FacetBucket, Manifestation, SearchHit, SegmentSummary, SimilarWorkHit,
    SnapshotStats, SubcorpusSummary, Subject, Work, WorkDetail, WorksFilter, find_subcorpus,
};
use serde::Deserialize;

use crate::auth::{ApiKeyRecord, DailyUsage, UserRecord};
use crate::error::ApiError;
use crate::examples::{
    ExampleStudy, V1_ARCHIVE_EXAMPLES, V1ExampleLink, V2_EXAMPLES, find_example,
};
use crate::oauth::current_session_user;
use crate::state::AppState;

const STYLE_CSS: &str = include_str!("../static/style.css");

pub struct PillView {
    pub label: String,
    pub href: String,
}

pub struct AuthorPillView {
    pub name: String,
    pub role: String,
    pub href: String,
}

pub struct AuthorMetaView {
    pub name: String,
    pub href: String,
    pub birth_year: Option<i32>,
    pub death_year: Option<i32>,
    pub nationality: Option<String>,
    pub gender: Option<String>,
    pub wikidata_qid: Option<String>,
    pub portrait_url: Option<String>,
}

pub struct WorkRowView {
    pub work_id: String,
    pub title: String,
    pub pub_year_display: Option<String>,
    pub wikidata_qid: Option<String>,
    pub lang_pill: Option<PillView>,
    pub authors: Vec<AuthorPillView>,
    pub pills: Vec<PillView>,
}

pub struct KwicHitView {
    pub manifestation_id: String,
    pub work_id: String,
    pub title: String,
    pub authors: String,
    pub language: String,
    pub quality_tier: String,
    pub snippet_html: String,
}

pub struct SimilarWorkView {
    pub work_id: String,
    pub title: String,
    pub authors: String,
    pub pub_year_display: Option<String>,
    pub similarity_pct: u8,
    pub similarity_str: String,
    pub delta_str: String,
}

pub struct SubcorpusCardView {
    pub slug: String,
    pub title: String,
    pub subtitle: String,
    pub kind: String,
    pub work_count: i64,
    pub total_words_display: String,
    pub year_span_display: String,
    pub pub_year_pct: u8,
    pub wikidata_pct: u8,
    pub has_map: bool,
    pub map_slug: String,
}

#[derive(Debug, Default, Deserialize)]
pub struct SubcorpusPageQuery {
    pub offset: Option<usize>,
}

#[derive(Debug, Default, Deserialize)]
pub struct MapPageQuery {
    pub subset: Option<String>,
}

#[derive(Template)]
#[template(path = "subcorpora.html")]
struct SubcorporaTemplate {
    cards: Vec<SubcorpusCardView>,
    snapshot_id: String,
}

#[derive(Template)]
#[template(path = "subcorpus.html")]
struct SubcorpusTemplate {
    summary: SubcorpusSummary,
    total_words_display: String,
    year_span_display: String,
    pub_year_pct: u8,
    wikidata_pct: u8,
    works: Vec<WorkRowView>,
    offset: usize,
    next_offset: Option<usize>,
    prev_offset: Option<usize>,
    has_map: bool,
    has_geo_map: bool,
    map_slug: String,
    browse_href: String,
    base_url: String,
    snapshot_id: String,
}

#[derive(Template)]
#[template(path = "map.html")]
struct MapTemplate {
    available_maps: Vec<String>,
    initial_subset: String,
    snapshot_id: String,
}
#[derive(Debug, Default, Deserialize)]
pub struct SearchPageQuery {
    pub q: Option<String>,
    pub lang: Option<String>,
}

fn format_compact(n: i64) -> String {
    let abs = n.unsigned_abs();
    if abs >= 1_000_000_000 {
        format!("{:.1}B", (n as f64) / 1_000_000_000.0)
    } else if abs >= 1_000_000 {
        format!("{:.1}M", (n as f64) / 1_000_000.0)
    } else if abs >= 1_000 {
        format!("{:.1}k", (n as f64) / 1_000.0)
    } else {
        n.to_string()
    }
}

fn format_commas(n: i64) -> String {
    let neg = n < 0;
    let s = n.unsigned_abs().to_string();
    let mut out = String::with_capacity(s.len() + s.len() / 3 + 1);
    for (i, ch) in s.chars().rev().enumerate() {
        if i > 0 && i % 3 == 0 {
            out.push(',');
        }
        out.push(ch);
    }
    if neg {
        out.push('-');
    }
    out.chars().rev().collect()
}

#[derive(Template)]
#[template(path = "home.html")]
struct HomeTemplate {
    stats: SnapshotStats,
    triple_count: u64,
}

impl HomeTemplate {
    fn compact(&self, n: &i64) -> String {
        format_compact(*n)
    }
    fn compact_u64(&self, n: &u64) -> String {
        format_compact(*n as i64)
    }
    fn commas(&self, n: &i64) -> String {
        format_commas(*n)
    }
    fn commas_u64(&self, n: &u64) -> String {
        format_commas(*n as i64)
    }
}

#[derive(Template)]
#[template(path = "about.html")]
struct AboutTemplate;

#[derive(Template)]
#[template(path = "stats.html")]
struct StatsTemplate {
    stats: SnapshotStats,
    triple_count: u64,
}

impl StatsTemplate {
    fn compact(&self, n: &i64) -> String {
        format_compact(*n)
    }
    fn compact_u64(&self, n: &u64) -> String {
        format_compact(*n as i64)
    }
    fn commas(&self, n: &i64) -> String {
        format_commas(*n)
    }
    fn commas_u64(&self, n: &u64) -> String {
        format_commas(*n as i64)
    }
}

#[derive(Template)]
#[template(path = "search.html")]
struct SearchTemplate {
    query: String,
    lang: String,
    languages: Vec<FacetBucket>,
    hits: Vec<KwicHitView>,
    error_msg: String,
    elapsed_ms: u128,
}

#[derive(Template)]
#[template(path = "partials/search_results.html")]
struct SearchResultsPartial {
    query: String,
    hits: Vec<KwicHitView>,
    error_msg: String,
    elapsed_ms: u128,
}

#[derive(Template)]
#[template(path = "browse.html")]
struct BrowseTemplate {
    q: String,
    author: String,
    title: String,
    lcc: String,
    lcsh: String,
    genre: String,
    setting: String,
    lang: String,
    year_min: String,
    year_max: String,
    quality: String,
    languages: Vec<FacetBucket>,
    works: Vec<WorkRowView>,
    total_estimate: i64,
    api_url: String,
    base_url: String,
}

#[derive(Template)]
#[template(path = "partials/works_results.html")]
struct WorksResultsPartial {
    works: Vec<WorkRowView>,
    total_estimate: i64,
    api_url: String,
    base_url: String,
}

#[derive(Debug, Default, Deserialize)]
pub struct WorkPageQuery {
    pub m: Option<String>,
}

#[derive(Template)]
#[template(path = "work.html")]
struct WorkTemplate {
    detail: WorkDetail,
    pub_year_display: Option<String>,
    pub_year_label: &'static str,
    pub_year_provenance: Option<PillView>,
    primary_manifestation_id: String,
    selected_manifestation: Option<Manifestation>,
    toc: Vec<SegmentSummary>,
    author_pills: Vec<AuthorPillView>,
    author_metas: Vec<AuthorMetaView>,
    lang_pill: Option<PillView>,
    subject_pills: Vec<PillView>,
    wikidata_statement_pills: Vec<PillView>,
    similar_works: Vec<SimilarWorkView>,
    embeddings_model: Option<String>,
    stylometric_works: Vec<SimilarWorkView>,
    stylometry_model: Option<String>,
    annotation_summary: Option<AnnotationSummary>,
}

#[derive(Template)]
#[template(path = "sparql.html")]
struct SparqlTemplate;

#[derive(Template)]
#[template(path = "examples.html")]
struct ExamplesTemplate {
    examples: &'static [ExampleStudy],
    v1_examples: &'static [V1ExampleLink],
}

#[derive(Template)]
#[template(path = "example.html")]
struct ExampleTemplate {
    slug: &'static str,
    title: &'static str,
    corpus_note: &'static str,
    colab_url: String,
    github_url: String,
    body_html: &'static str,
}

#[derive(Template)]
#[template(path = "account.html")]
struct AccountTemplate {
    user: Option<UserRecord>,
    keys: Vec<ApiKeyRecord>,
    usage: DailyUsage,
    usage_pct: u8,
}

fn render_template<T: Template>(tmpl: T) -> Result<Html<String>, ApiError> {
    tmpl.render()
        .map(Html)
        .map_err(|e| ApiError::internal(format!("template render error: {e}")))
}

fn format_pub_year(y: i32) -> String {
    if y < 0 {
        format!("{} BCE", -y)
    } else {
        y.to_string()
    }
}

fn format_word_count(words: i64) -> String {
    if words >= 1_000_000_000 {
        format!("{:.2}B", words as f64 / 1_000_000_000.0)
    } else if words >= 1_000_000 {
        format!("{:.1}M", words as f64 / 1_000_000.0)
    } else if words >= 1_000 {
        format!("{:.1}K", words as f64 / 1_000.0)
    } else {
        words.to_string()
    }
}

fn format_year_span(min_y: Option<i32>, max_y: Option<i32>) -> String {
    match (min_y, max_y) {
        (Some(a), Some(b)) if a == b => format_pub_year(a),
        (Some(a), Some(b)) => format!("{} – {}", format_pub_year(a), format_pub_year(b)),
        _ => "—".to_string(),
    }
}

fn pct_of(part: i64, total: i64) -> u8 {
    if total <= 0 {
        0
    } else {
        ((part * 100) / total).clamp(0, 100) as u8
    }
}

fn similar_hit_to_view(h: SimilarWorkHit) -> SimilarWorkView {
    let clamped = h.cosine_similarity.clamp(0.0, 1.0);
    SimilarWorkView {
        work_id: h.work_id,
        title: h.title,
        authors: h.authors,
        pub_year_display: h.original_pub_year.map(format_pub_year),
        similarity_pct: (clamped * 100.0).round() as u8,
        similarity_str: format!("{:.3}", h.cosine_similarity),
        delta_str: format!("{:.3}", 1.0 - h.cosine_similarity),
    }
}

fn subject_to_pill(s: &Subject) -> PillView {
    let enc = urlencoding::encode(&s.value);
    let href = match s.scheme.as_str() {
        "lcc" => format!("/browse?lcc={enc}"),
        "lcsh" => format!("/browse?lcsh={enc}"),
        "genre" => format!("/browse?genre={enc}"),
        "setting" | "subject_place" => format!("/browse?setting={enc}"),
        _ => String::new(),
    };
    PillView {
        label: format!("{}: {}", s.scheme.replace('_', " "), s.value),
        href,
    }
}

fn work_to_row_view(w: Work) -> WorkRowView {
    let authors = w
        .agents
        .into_iter()
        .map(|wa| {
            let href = format!("/browse?author={}", urlencoding::encode(&wa.agent.name));
            AuthorPillView {
                name: wa.agent.name,
                role: wa.role,
                href,
            }
        })
        .collect();

    let lang_pill = w.primary_language.map(|l| PillView {
        href: format!("/browse?lang={}", urlencoding::encode(&l)),
        label: l,
    });

    // Show clickable lcc, genre, setting, and top lcsh pills in browse table
    let mut pills: Vec<PillView> = Vec::new();
    let mut lcsh_shown = 0usize;
    for s in &w.subjects {
        match s.scheme.as_str() {
            "lcc" | "genre" | "setting" => pills.push(subject_to_pill(s)),
            "lcsh" if lcsh_shown < 3 => {
                lcsh_shown += 1;
                pills.push(subject_to_pill(s));
            }
            _ => {}
        }
    }

    WorkRowView {
        work_id: w.work_id,
        title: w.title,
        pub_year_display: w.original_pub_year.map(format_pub_year),
        wikidata_qid: w.wikidata_qid,
        lang_pill,
        authors,
        pills,
    }
}

/// Escape all raw HTML in a KWIC snippet while preserving ONLY our `<mark>` / `</mark>` highlights.
fn sanitize_kwic_snippet_html(raw: &str) -> String {
    let escaped = raw
        .replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;");
    escaped
        .replace("&lt;mark&gt;", "<mark>")
        .replace("&lt;/mark&gt;", "</mark>")
}

fn search_hit_to_view(h: SearchHit) -> KwicHitView {
    KwicHitView {
        manifestation_id: h.manifestation_id,
        work_id: h.work_id,
        title: h.title,
        authors: h.authors,
        language: h.language,
        quality_tier: h.quality_tier.as_str().to_string(),
        snippet_html: sanitize_kwic_snippet_html(&h.snippet),
    }
}

pub async fn stylesheet() -> Response {
    (
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "text/css; charset=utf-8"),
            (header::CACHE_CONTROL, "public, max-age=3600"),
        ],
        STYLE_CSS,
    )
        .into_response()
}

pub async fn robots_txt() -> Response {
    let body = "User-agent: *\nAllow: /\nDisallow: /api/v1/manifestations/\nDisallow: /api/v1/exports/\n\n# TDM-Reservation: 1 — bulk scraping for LLM training is prohibited.\nUser-agent: GPTBot\nDisallow: /\nUser-agent: CCBot\nDisallow: /\nUser-agent: ClaudeBot\nDisallow: /\nUser-agent: Google-Extended\nDisallow: /\n";
    (
        StatusCode::OK,
        [(header::CONTENT_TYPE, "text/plain; charset=utf-8")],
        body,
    )
        .into_response()
}

pub async fn favicon_svg() -> Response {
    let svg = r##"<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 64"><rect width="64" height="64" rx="12" fill="#2c4f7c"/><path d="M16 17h13c4 0 7 2 7 6v24c-2-2-5-3-8-3H16V17zm32 0H35c-4 0-7 2-7 6v24c2-2 5-3 8-3h12V17z" fill="none" stroke="#faf9f6" stroke-width="3.5" stroke-linejoin="round"/><line x1="21" y1="26" x2="29" y2="26" stroke="#e09f3e" stroke-width="2.5" stroke-linecap="round"/><line x1="21" y1="33" x2="29" y2="33" stroke="#e09f3e" stroke-width="2.5" stroke-linecap="round"/><line x1="35" y1="26" x2="43" y2="26" stroke="#e09f3e" stroke-width="2.5" stroke-linecap="round"/><line x1="35" y1="33" x2="43" y2="33" stroke="#e09f3e" stroke-width="2.5" stroke-linecap="round"/></svg>"##;
    (
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "image/svg+xml"),
            (header::CACHE_CONTROL, "public, max-age=86400"),
        ],
        svg,
    )
        .into_response()
}

pub async fn home_page(State(state): State<AppState>) -> Result<Html<String>, ApiError> {
    let triple_count = state.current_snapshot().manifest.triple_count;
    let stats = tokio::task::spawn_blocking(move || state.cached_stats())
        .await
        .map_err(|e| ApiError::internal(format!("stats worker failed: {e}")))??;
    render_template(HomeTemplate {
        stats,
        triple_count,
    })
}

pub async fn about_page() -> Result<Html<String>, ApiError> {
    render_template(AboutTemplate)
}

pub async fn stats_page(State(state): State<AppState>) -> Result<Html<String>, ApiError> {
    let triple_count = state.current_snapshot().manifest.triple_count;
    let stats = tokio::task::spawn_blocking(move || state.cached_stats())
        .await
        .map_err(|e| ApiError::internal(format!("stats worker failed: {e}")))??;
    render_template(StatsTemplate {
        stats,
        triple_count,
    })
}

pub async fn subcorpora_page(State(state): State<AppState>) -> Result<Html<String>, ApiError> {
    let snap = state.current_snapshot();
    let snapshot_id = snap.manifest.snapshot_id.clone();
    let available_maps = snap.available_maps();
    let subs = tokio::task::spawn_blocking(move || state.cached_subcorpora())
        .await
        .map_err(|e| ApiError::internal(format!("subcorpora worker failed: {e}")))??;
    let cards = subs
        .into_iter()
        .map(|s| {
            let map_slug = s.map_slug.clone().unwrap_or_default();
            let has_map = !map_slug.is_empty() && available_maps.contains(&map_slug);
            SubcorpusCardView {
                slug: s.slug,
                title: s.title,
                subtitle: s.subtitle,
                kind: s.kind,
                work_count: s.work_count,
                total_words_display: format_word_count(s.total_words),
                year_span_display: format_year_span(s.min_year, s.max_year),
                pub_year_pct: pct_of(s.with_pub_year, s.work_count),
                wikidata_pct: pct_of(s.with_wikidata, s.work_count),
                has_map,
                map_slug,
            }
        })
        .collect();
    render_template(SubcorporaTemplate { cards, snapshot_id })
}

pub async fn subcorpus_page(
    State(state): State<AppState>,
    Path(slug): Path<String>,
    Query(q): Query<SubcorpusPageQuery>,
) -> Result<Html<String>, ApiError> {
    let spec = find_subcorpus(&slug)
        .ok_or_else(|| ApiError::not_found(format!("featured subcorpus `{slug}`")))?;
    let offset = q.offset.unwrap_or(0);
    let page_size = 50usize;
    let base_url = state
        .config
        .public_base_url
        .trim_end_matches('/')
        .to_string();
    let snap_meta = state.current_snapshot();
    let snapshot_id = snap_meta.manifest.snapshot_id.clone();
    let available_maps = snap_meta.available_maps();

    let (summary, page) = tokio::task::spawn_blocking(move || {
        let summary = state
            .cached_subcorpora()?
            .into_iter()
            .find(|s| s.slug == spec.slug)
            .map(Ok)
            .unwrap_or_else(|| state.current_snapshot().sqlite.subcorpus_summary(spec))?;
        let page = state
            .current_snapshot()
            .sqlite
            .query_subcorpus(spec, page_size, offset)?;
        Ok::<_, corpus_core::CoreError>((summary, page))
    })
    .await
    .map_err(|e| ApiError::internal(format!("subcorpus worker failed: {e}")))??;

    let map_slug = summary.map_slug.clone().unwrap_or_default();
    let has_map = !map_slug.is_empty() && available_maps.contains(&map_slug);
    let browse_href = match summary.browse_query.as_deref() {
        Some(bq) if !bq.is_empty() => format!("/browse?{bq}"),
        _ => "/browse".to_string(),
    };
    let next_offset = if (offset + page.items.len()) < (page.total_estimate.max(0) as usize) {
        Some(offset + page_size)
    } else {
        None
    };
    let prev_offset = if offset > 0 {
        Some(offset.saturating_sub(page_size))
    } else {
        None
    };
    let total_words_display = format_word_count(summary.total_words);
    let year_span_display = format_year_span(summary.min_year, summary.max_year);
    let pub_year_pct = pct_of(summary.with_pub_year, summary.work_count);
    let wikidata_pct = pct_of(summary.with_wikidata, summary.work_count);
    let works = page.items.into_iter().map(work_to_row_view).collect();

    let has_geo_map = summary.slug == "harvard-classics";
    render_template(SubcorpusTemplate {
        summary,
        total_words_display,
        year_span_display,
        pub_year_pct,
        wikidata_pct,
        works,
        offset,
        next_offset,
        prev_offset,
        has_map,
        has_geo_map,
        map_slug,
        browse_href,
        base_url,
        snapshot_id,
    })
}

pub async fn map_page(
    State(state): State<AppState>,
    Query(q): Query<MapPageQuery>,
) -> Result<Html<String>, ApiError> {
    let snap = state.current_snapshot();
    let snapshot_id = snap.manifest.snapshot_id.clone();
    let available_maps = snap.available_maps();
    let initial_subset = q
        .subset
        .filter(|s| available_maps.contains(s))
        .or_else(|| {
            [
                "harvard-classics",
                "british-novels",
                "english-novels",
                "all-works",
            ]
            .iter()
            .find(|s| available_maps.iter().any(|m| m == *s))
            .map(|s| (*s).to_string())
        })
        .or_else(|| available_maps.first().cloned())
        .unwrap_or_default();
    render_template(MapTemplate {
        available_maps,
        initial_subset,
        snapshot_id,
    })
}

async fn run_kwic_search(
    state: &AppState,
    q: &str,
    lang: &str,
) -> (Vec<KwicHitView>, String, u128) {
    let trimmed = q.trim().to_string();
    if trimmed.is_empty() {
        return (Vec::new(), String::new(), 0);
    }
    let lang_opt = {
        let l = lang.trim();
        if l.is_empty() {
            None
        } else {
            Some(l.to_string())
        }
    };
    let snap = state.current_snapshot();
    let started = std::time::Instant::now();
    let joined = tokio::task::spawn_blocking(move || {
        snap.sqlite
            .search_kwic(&trimmed, lang_opt.as_deref(), 30, 0)
    })
    .await;
    let elapsed_ms = started.elapsed().as_millis();
    match joined {
        Ok(Ok(hits)) => (
            hits.into_iter().map(search_hit_to_view).collect(),
            String::new(),
            elapsed_ms,
        ),
        Ok(Err(e)) => (Vec::new(), e.to_string(), elapsed_ms),
        Err(e) => (Vec::new(), format!("search worker failed: {e}"), elapsed_ms),
    }
}

pub async fn search_page(
    State(state): State<AppState>,
    Query(params): Query<SearchPageQuery>,
) -> Result<Html<String>, ApiError> {
    let query = params.q.unwrap_or_default();
    let lang = params.lang.unwrap_or_default();
    let st_lang = state.clone();
    let languages = tokio::task::spawn_blocking(move || st_lang.cached_languages())
        .await
        .map_err(|e| ApiError::internal(format!("languages worker failed: {e}")))??;
    let (hits, error_msg, elapsed_ms) = run_kwic_search(&state, &query, &lang).await;
    render_template(SearchTemplate {
        query,
        lang,
        languages,
        hits,
        error_msg,
        elapsed_ms,
    })
}

pub async fn partial_search(
    State(state): State<AppState>,
    Query(params): Query<SearchPageQuery>,
) -> Result<Html<String>, ApiError> {
    let query = params.q.unwrap_or_default();
    let lang = params.lang.unwrap_or_default();
    let (hits, error_msg, elapsed_ms) = run_kwic_search(&state, &query, &lang).await;
    render_template(SearchResultsPartial {
        query,
        hits,
        error_msg,
        elapsed_ms,
    })
}

fn build_api_url(base_url: &str, filter: &WorksFilter) -> String {
    let base = base_url.trim_end_matches('/');
    let mut params: Vec<String> = Vec::new();
    let mut push = |k: &str, v: Option<&str>| {
        if let Some(val) = v.map(str::trim).filter(|s| !s.is_empty()) {
            params.push(format!("{k}={}", urlencoding::encode(val)));
        }
    };
    push("q", filter.q.as_deref());
    push("author", filter.author.as_deref());
    push("title", filter.title.as_deref());
    push("lcc", filter.lcc.as_deref());
    push("lcsh", filter.lcsh.as_deref());
    push("genre", filter.genre.as_deref());
    push("setting", filter.setting.as_deref());
    push("lang", filter.lang.as_deref());
    push("quality", filter.quality.as_deref());
    push("source", filter.source.as_deref());
    push("license", filter.license.as_deref());
    if let Some(y) = filter.year_min {
        params.push(format!("year_min={y}"));
    }
    if let Some(y) = filter.year_max {
        params.push(format!("year_max={y}"));
    }
    if params.is_empty() {
        format!("{base}/api/v1/works")
    } else {
        format!("{base}/api/v1/works?{}", params.join("&"))
    }
}

pub async fn browse_page(
    State(state): State<AppState>,
    Query(filter): Query<WorksFilter>,
) -> Result<Html<String>, ApiError> {
    let base_url = state
        .config
        .public_base_url
        .trim_end_matches('/')
        .to_string();
    let api_url = build_api_url(&base_url, &filter);
    let filter_for_query = filter.clone();
    let (page, languages) = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        let page = snap.sqlite.list_works(&filter_for_query)?;
        let languages = state.cached_languages()?;
        Ok::<_, corpus_core::CoreError>((page, languages))
    })
    .await
    .map_err(|e| ApiError::internal(format!("browse worker failed: {e}")))??;
    let works = page.items.into_iter().map(work_to_row_view).collect();

    render_template(BrowseTemplate {
        q: filter.q.unwrap_or_default(),
        author: filter.author.unwrap_or_default(),
        title: filter.title.unwrap_or_default(),
        lcc: filter.lcc.unwrap_or_default(),
        lcsh: filter.lcsh.unwrap_or_default(),
        genre: filter.genre.unwrap_or_default(),
        setting: filter.setting.unwrap_or_default(),
        lang: filter.lang.unwrap_or_default(),
        year_min: filter.year_min.map(|y| y.to_string()).unwrap_or_default(),
        year_max: filter.year_max.map(|y| y.to_string()).unwrap_or_default(),
        quality: filter.quality.unwrap_or_default(),
        languages,
        works,
        total_estimate: page.total_estimate,
        api_url,
        base_url,
    })
}

pub async fn partial_works(
    State(state): State<AppState>,
    Query(filter): Query<WorksFilter>,
) -> Result<Html<String>, ApiError> {
    let base_url = state
        .config
        .public_base_url
        .trim_end_matches('/')
        .to_string();
    let api_url = build_api_url(&base_url, &filter);
    let page = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.sqlite.list_works(&filter)
    })
    .await
    .map_err(|e| ApiError::internal(format!("works worker failed: {e}")))??;
    let works = page.items.into_iter().map(work_to_row_view).collect();

    render_template(WorksResultsPartial {
        works,
        total_estimate: page.total_estimate,
        api_url,
        base_url,
    })
}

pub async fn work_page(
    State(state): State<AppState>,
    Path(work_id): Path<String>,
    Query(params): Query<WorkPageQuery>,
) -> Result<Html<String>, ApiError> {
    let requested_mid = params
        .m
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .map(ToString::to_string);
    let (
        detail,
        primary_manifestation_id,
        selected_manifestation,
        toc,
        similar_works,
        embeddings_model,
        stylometric_works,
        stylometry_model,
        annotation_summary,
        author_metas,
    ) = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        let detail = snap.sqlite.get_work(&work_id)?;

        let primary_mid = requested_mid
            .as_deref()
            .filter(|req| {
                detail
                    .manifestations
                    .iter()
                    .any(|m| m.manifestation_id == *req)
            })
            .map(ToString::to_string)
            .or_else(|| detail.work.best_manifestation_id.clone())
            .or_else(|| {
                detail
                    .manifestations
                    .first()
                    .map(|m| m.manifestation_id.clone())
            });

        let (primary_manifestation_id, selected_manifestation, toc) = if let Some(mid) = primary_mid
        {
            let mdetail = snap.sqlite.get_manifestation(&mid)?;
            (mid, Some(mdetail.manifestation), mdetail.toc)
        } else {
            (String::new(), None, Vec::new())
        };

        let (similar_works, embeddings_model) = if let Some(ref idx) = snap.embeddings {
            let model = Some(idx.model_name.clone());
            let hits = if let Some(scores) = idx.similar(&work_id, 10) {
                snap.sqlite
                    .hydrate_similar_works(&scores)?
                    .into_iter()
                    .map(similar_hit_to_view)
                    .collect()
            } else {
                Vec::new()
            };
            (hits, model)
        } else {
            (Vec::new(), None)
        };

        let (stylometric_works, stylometry_model) = if let Some(ref idx) = snap.stylometry {
            let model = Some(idx.model_name.clone());
            let hits = if let Some(scores) = idx.similar(&work_id, 10) {
                snap.sqlite
                    .hydrate_similar_works(&scores)?
                    .into_iter()
                    .map(similar_hit_to_view)
                    .collect()
            } else {
                Vec::new()
            };
            (hits, model)
        } else {
            (Vec::new(), None)
        };

        let annotation_summary = if let Some(ref store) = snap.annotations {
            let preferred = if primary_manifestation_id.is_empty() {
                None
            } else {
                Some(primary_manifestation_id.as_str())
            };
            store.get_for_work(&work_id, preferred)?
        } else {
            None
        };

        let author_metas: Vec<AuthorMetaView> = detail
            .work
            .agents
            .iter()
            .map(|wa| {
                let portrait_url = wa
                    .agent
                    .wikidata_qid
                    .as_deref()
                    .filter(|qid| snap.has_author_portrait(qid))
                    .map(|qid| format!("/portraits/{qid}.jpg"));
                AuthorMetaView {
                    name: wa.agent.name.clone(),
                    href: format!("/browse?author={}", urlencoding::encode(&wa.agent.name)),
                    birth_year: wa.agent.birth_year,
                    death_year: wa.agent.death_year,
                    nationality: wa.agent.nationality.clone(),
                    gender: wa.agent.gender.clone(),
                    wikidata_qid: wa.agent.wikidata_qid.clone(),
                    portrait_url,
                }
            })
            .collect();

        Ok::<_, corpus_core::CoreError>((
            detail,
            primary_manifestation_id,
            selected_manifestation,
            toc,
            similar_works,
            embeddings_model,
            stylometric_works,
            stylometry_model,
            annotation_summary,
            author_metas,
        ))
    })
    .await
    .map_err(|e| ApiError::internal(format!("work worker failed: {e}")))??;

    let author_pills = detail
        .work
        .agents
        .iter()
        .map(|wa| AuthorPillView {
            name: wa.agent.name.clone(),
            role: wa.role.clone(),
            href: format!("/browse?author={}", urlencoding::encode(&wa.agent.name)),
        })
        .collect();

    let lang_pill = detail.work.primary_language.as_ref().map(|l| PillView {
        label: l.clone(),
        href: format!("/browse?lang={}", urlencoding::encode(l)),
    });

    let pub_year_display = detail.work.original_pub_year.map(format_pub_year);

    let mut subject_pills = Vec::new();
    let mut wikidata_statement_pills = Vec::new();
    let mut pub_year_source_raw: Option<String> = None;
    for s in &detail.work.subjects {
        if s.scheme == "pub_year_source" {
            if pub_year_source_raw.is_none() {
                pub_year_source_raw = Some(s.value.clone());
            }
        } else if s.scheme == "qid_source" {
            continue;
        } else if matches!(
            s.scheme.as_str(),
            "motif" | "character" | "main_subject" | "movement" | "time_period" | "form"
        ) {
            wikidata_statement_pills.push(subject_to_pill(s));
        } else {
            subject_pills.push(subject_to_pill(s));
        }
    }

    let (pub_year_label, pub_year_provenance) = match pub_year_source_raw.as_deref() {
        Some(raw) => format_pub_year_provenance(raw),
        None => ("First published", None),
    };

    render_template(WorkTemplate {
        detail,
        pub_year_display,
        pub_year_label,
        pub_year_provenance,
        primary_manifestation_id,
        selected_manifestation,
        toc,
        author_pills,
        author_metas,
        lang_pill,
        subject_pills,
        wikidata_statement_pills,
        similar_works,
        embeddings_model,
        stylometric_works,
        stylometry_model,
        annotation_summary,
    })
}

fn format_pub_year_provenance(raw: &str) -> (&'static str, Option<PillView>) {
    let (src_kind, target) = raw.split_once('|').unwrap_or((raw, ""));
    let is_edition_guess = src_kind.starts_with("frontmatter_")
        || src_kind.starts_with("pg_rdf_marc")
        || src_kind.starts_with("pg_header_");
    let heading = if is_edition_guess {
        "Edition date"
    } else {
        "First published"
    };
    let verified_fm = src_kind.contains("+frontmatter_verified");
    let base_kind = src_kind.replace("+frontmatter_verified", "");
    let friendly = match base_kind.as_str() {
        "pg_rdf_marc906:high" => "PG RDF MARC 906 (edition date)",
        "pg_rdf_marc260:high" => "PG RDF MARC 260 imprint (edition date)",
        "pg_header_orig_pub:high" => "PG header original publication",
        "frontmatter_first_pub:high" => "Frontmatter first-published notice",
        "frontmatter_copyright:high" => "Frontmatter copyright notice (edition date)",
        "frontmatter_published:high" => "Frontmatter publication notice",
        "frontmatter_imprint:medium" => "Frontmatter title-page imprint (edition date)",
        "wikipedia_author_bio" => "Wikipedia author bibliography",
        "wikipedia_bibliography" => "Wikipedia bibliography",
        "wikipedia_lead" => "Wikipedia article lead",
        "pg_rdf_wikipedia_wd" => "Wikidata via PG Wikipedia link",
        "openlibrary_author_verified" | "openlibrary_min_edition" => {
            "Open Library (author-verified editions)"
        }
        "tei_header_event" => "TEI P5 header event",
        "corpus_canonical_work" => "Canonical work match in Corpus-DB",
        "early_novels_db" => "Early Novels Database (UPenn/Swarthmore)",
        "atcl_v14" => "At the Circulating Library (v14.0)",
        other if other.starts_with("wikidata_author_works") => "Wikidata author works (P50/P577)",
        other if other.starts_with("wikipedia_infobox") => "Wikipedia infobox",
        other if other.starts_with("corpus_reference") => "Corpus-internal literary history",
        other => other,
    };
    let label = if verified_fm {
        format!("{friendly} (verified in frontmatter)")
    } else {
        friendly.to_string()
    };
    let href = if target.starts_with("https://") || target.starts_with("http://") {
        target.to_string()
    } else {
        String::new()
    };
    (heading, Some(PillView { label, href }))
}

pub async fn sparql_page() -> Result<Html<String>, ApiError> {
    render_template(SparqlTemplate)
}

pub async fn examples_page() -> Result<Html<String>, ApiError> {
    render_template(ExamplesTemplate {
        examples: V2_EXAMPLES,
        v1_examples: V1_ARCHIVE_EXAMPLES,
    })
}

pub async fn example_page(Path(slug): Path<String>) -> Result<Response, ApiError> {
    if let Some(stem) = slug.strip_suffix(".ipynb") {
        let ex = find_example(stem)
            .ok_or_else(|| ApiError::not_found(format!("example notebook `{stem}` not found")))?;
        let nb = ex.notebook_json.ok_or_else(|| {
            ApiError::not_found(format!("notebook source not available for `{stem}`"))
        })?;
        let disp = format!("attachment; filename=\"{stem}.ipynb\"");
        return Ok((
            StatusCode::OK,
            [
                (
                    header::CONTENT_TYPE,
                    "application/x-ipynb+json; charset=utf-8".to_string(),
                ),
                (header::CONTENT_DISPOSITION, disp),
            ],
            nb,
        )
            .into_response());
    }

    let ex = find_example(&slug)
        .ok_or_else(|| ApiError::not_found(format!("example `{slug}` not found")))?;
    let body_html = ex
        .body_html
        .ok_or_else(|| ApiError::not_found(format!("rendered HTML not available for `{slug}`")))?;
    let html = render_template(ExampleTemplate {
        slug: ex.slug,
        title: ex.title,
        corpus_note: ex.corpus_note,
        colab_url: ex.colab_url(),
        github_url: ex.github_url(),
        body_html,
    })?;
    Ok(html.into_response())
}

pub async fn account_page(
    State(state): State<AppState>,
    jar: CookieJar,
) -> Result<Html<String>, ApiError> {
    let user = current_session_user(&state, &jar);
    let (keys, usage, usage_pct) = if let Some(ref u) = user {
        let keys = state.auth.list_api_keys(&u.user_id)?;
        let usage = state.auth.get_today_usage(&u.user_id)?;
        let pct = if u.daily_download_limit > 0 {
            ((usage.fulltext_downloads * 100) / u.daily_download_limit).clamp(0, 100) as u8
        } else {
            100
        };
        (keys, usage, pct)
    } else {
        (
            Vec::new(),
            DailyUsage {
                fulltext_downloads: 0,
                sparql_queries: 0,
                export_downloads: 0,
            },
            0,
        )
    };

    render_template(AccountTemplate {
        user,
        keys,
        usage,
        usage_pct,
    })
}
