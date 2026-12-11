use askama::Template;
use axum::extract::{Path, Query, State};
use axum::http::{StatusCode, header};
use axum::response::{Html, IntoResponse, Response};
use axum_extra::extract::cookie::CookieJar;
use corpus_core::{FacetBucket, SegmentSummary, SnapshotStats, Work, WorkDetail, WorksFilter};

use crate::auth::{ApiKeyRecord, DailyUsage, UserRecord};
use crate::error::ApiError;
use crate::oauth::current_session_user;
use crate::state::AppState;

const STYLE_CSS: &str = include_str!("../static/style.css");

#[derive(Template)]
#[template(path = "home.html")]
struct HomeTemplate {
    stats: SnapshotStats,
    triple_count: u64,
}

#[derive(Template)]
#[template(path = "browse.html")]
struct BrowseTemplate {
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
    works: Vec<Work>,
    total_estimate: i64,
    api_url: String,
    base_url: String,
}

#[derive(Template)]
#[template(path = "partials/works_results.html")]
struct WorksResultsPartial {
    works: Vec<Work>,
    total_estimate: i64,
    api_url: String,
    base_url: String,
}

#[derive(Template)]
#[template(path = "work.html")]
struct WorkTemplate {
    detail: WorkDetail,
    primary_manifestation_id: String,
    toc: Vec<SegmentSummary>,
}

#[derive(Template)]
#[template(path = "sparql.html")]
struct SparqlTemplate;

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

pub async fn home_page(State(state): State<AppState>) -> Result<Html<String>, ApiError> {
    let snap = state.current_snapshot();
    let stats = snap.sqlite.stats()?;
    render_template(HomeTemplate {
        stats,
        triple_count: snap.manifest.triple_count,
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
    push("author", filter.author.as_deref());
    push("title", filter.title.as_deref());
    push("lcc", filter.lcc.as_deref());
    push("lcsh", filter.lcsh.as_deref());
    push("genre", filter.genre.as_deref());
    push("setting", filter.setting.as_deref());
    push("lang", filter.lang.as_deref());
    push("quality", filter.quality.as_deref());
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
    let snap = state.current_snapshot();
    let page = snap.sqlite.list_works(&filter)?;
    let languages = snap.sqlite.facets("languages", 30)?;
    let base_url = state
        .config
        .public_base_url
        .trim_end_matches('/')
        .to_string();
    let api_url = build_api_url(&base_url, &filter);

    render_template(BrowseTemplate {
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
        works: page.items,
        total_estimate: page.total_estimate,
        api_url,
        base_url,
    })
}

pub async fn partial_works(
    State(state): State<AppState>,
    Query(filter): Query<WorksFilter>,
) -> Result<Html<String>, ApiError> {
    let snap = state.current_snapshot();
    let page = snap.sqlite.list_works(&filter)?;
    let base_url = state
        .config
        .public_base_url
        .trim_end_matches('/')
        .to_string();
    let api_url = build_api_url(&base_url, &filter);

    render_template(WorksResultsPartial {
        works: page.items,
        total_estimate: page.total_estimate,
        api_url,
        base_url,
    })
}

pub async fn work_page(
    State(state): State<AppState>,
    Path(work_id): Path<String>,
) -> Result<Html<String>, ApiError> {
    let snap = state.current_snapshot();
    let detail = snap.sqlite.get_work(&work_id)?;

    let (primary_manifestation_id, toc) = if let Some(first) = detail.manifestations.first() {
        let mdetail = snap.sqlite.get_manifestation(&first.manifestation_id)?;
        (first.manifestation_id.clone(), mdetail.toc)
    } else {
        (String::new(), Vec::new())
    };

    render_template(WorkTemplate {
        detail,
        primary_manifestation_id,
        toc,
    })
}

pub async fn sparql_page() -> Result<Html<String>, ApiError> {
    render_template(SparqlTemplate)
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
