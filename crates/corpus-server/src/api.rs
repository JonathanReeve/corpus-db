use std::time::Duration;

use axum::Json;
use axum::extract::{Path, Query, State};
use axum::http::{HeaderMap, HeaderName, HeaderValue, StatusCode, header};
use axum::response::{Html, IntoResponse, Response};
use corpus_core::{
    AnnotationSummary, CorpusCharts, EnrichmentCoverage, EntitySpan, FacetBucket, LabeledCount,
    ManifestationDetail, Page, SearchHit, Segment, SimilarWorkHit, SnapshotStats, SubcorpusDetail,
    SubcorpusSummary, TokenAnnotation, Work, WorkDetail, WorkMetric, WorksFilter, find_subcorpus,
};
use serde::{Deserialize, Serialize};
use utoipa::{OpenApi, ToSchema};

use crate::auth::{AuthenticatedKey, QuotaStatus};
use crate::error::{ApiError, ErrorBody, ErrorEnvelope};
use crate::sparql::execute_sandboxed_sparql;
use crate::state::AppState;

static HDR_BUDGET_LIMIT: HeaderName = HeaderName::from_static("x-daily-budget-limit");
static HDR_BUDGET_REMAINING: HeaderName = HeaderName::from_static("x-daily-budget-remaining");
static HDR_RATE_LIMIT: HeaderName = HeaderName::from_static("x-ratelimit-limit");
static HDR_MANIFESTATION_ID: HeaderName = HeaderName::from_static("x-corpus-manifestation-id");

#[derive(OpenApi)]
#[openapi(
    info(
        title = "Corpus-DB v2 API",
        version = "2.0.0",
        description = "Open literary corpus database REST + sandboxed SPARQL API. Metadata browsing and KWIC concordance search are public; full-text downloads, chapter endpoints, bulk Parquet/N-Quads exports, and SPARQL require a free researcher API key (ORCID or GitHub sign-in + non-LLM research pledge)."
    ),
    paths(
        health,
        list_works,
        get_work,
        get_work_best_manifestation,
        get_work_text,
        get_work_html,
        get_work_chapters,
        get_work_tei,
        get_work_annotations,
        get_work_conllu,
        get_work_entities,
        similar_works,
        get_author_stylometry,
        get_anonymous_forensics,
        get_string_of_pearls_stylometry,
        get_henry_james_stylometry,
        get_author_portrait,
        list_subcorpora,
        get_subcorpus,
        get_subcorpus_geo,
        list_map_subsets,
        get_map_points,
        get_manifestation,
        get_manifestation_text,
        get_manifestation_html,
        get_manifestation_chapters,
        get_manifestation_chapter_by_idx,
        get_manifestation_tei,
        get_manifestation_annotations,
        get_manifestation_conllu,
        get_manifestation_entities,
        search_kwic,
        get_facets,
        get_stats_charts,
        post_sparql,
        list_exports,
        download_export,
    ),
    components(schemas(
        HealthResponse,
        ExportFileInfo,
        ExportsListResponse,
        SparqlJsonRequest,
        ErrorEnvelope,
        ErrorBody,
        Work,
        WorkDetail,
        SimilarWorkHit,
        AnnotationSummary,
        AnnotationManifestResponse,
        TokenAnnotation,
        EntitySpan,
        SubcorpusSummary,
        SubcorpusDetail,
        ManifestationDetail,
        SearchHit,
        FacetBucket,
        Segment,
        SnapshotStats,
        WorksFilter,
        CorpusCharts,
        LabeledCount,
        WorkMetric,
        EnrichmentCoverage,
    ))
)]
pub struct ApiDoc;

#[derive(Debug, Serialize, ToSchema)]
pub struct HealthResponse {
    pub status: &'static str,
    pub version: &'static str,
    pub snapshot_id: String,
    pub built_at: String,
    pub work_count: u64,
    pub manifestation_count: u64,
    pub triple_count: u64,
}

#[derive(Debug, Deserialize)]
pub struct SearchQuery {
    pub q: String,
    pub lang: Option<String>,
    pub limit: Option<usize>,
    pub offset: Option<usize>,
}

#[derive(Debug, Deserialize)]
pub struct FacetQuery {
    pub limit: Option<usize>,
}

#[derive(Debug, Deserialize)]
pub struct SubcorpusQuery {
    pub limit: Option<usize>,
    pub offset: Option<usize>,
}

#[derive(Debug, Deserialize)]
pub struct SimilarQuery {
    pub space: Option<String>,
    pub k: Option<usize>,
}

#[derive(Debug, Default, Deserialize)]
pub struct AnnotationsQuery {
    /// Output format: omit (or `summary`) for metadata JSON; `conllu`, `parquet`, or `json` (requires API key).
    pub format: Option<String>,
    /// Optional division filter (e.g. `bodymatter`, `frontmatter`, `backmatter`).
    pub division: Option<String>,
    /// Optional zero-based segment/chapter index filter.
    pub segment_idx: Option<i32>,
    /// Token offset for `format=json` pagination.
    pub offset: Option<usize>,
    /// Token limit for `format=json` (max 100,000; default 10,000).
    pub limit: Option<usize>,
}

#[derive(Debug, Default, Deserialize)]
pub struct EntitiesQuery {
    /// Output format: `json` (default) or `csv`.
    pub format: Option<String>,
    /// Optional division filter (e.g. `bodymatter`).
    pub division: Option<String>,
    /// Optional zero-based segment/chapter index filter.
    pub segment_idx: Option<i32>,
    /// Optional NER label filter (e.g. `PERSON`, `GPE`, `LOC`, `ORG`, `DATE`).
    pub label: Option<String>,
}

#[derive(Debug, Serialize, ToSchema)]
pub struct AnnotationManifestResponse {
    pub summary: AnnotationSummary,
    pub available_formats: Vec<&'static str>,
    pub conllu_url: String,
    pub parquet_url: String,
    pub tokens_json_url: String,
    pub entities_url: String,
}

#[derive(Debug, Deserialize)]
pub struct MapPointsQuery {
    pub subset: Option<String>,
}

#[derive(Debug, Deserialize, ToSchema)]
pub struct SparqlJsonRequest {
    pub query: String,
}

#[derive(Debug, Serialize, ToSchema)]
pub struct ExportFileInfo {
    pub filename: String,
    pub url: String,
    pub sha256: Option<String>,
    pub size_bytes: u64,
    pub content_type: &'static str,
}

#[derive(Debug, Serialize, ToSchema)]
pub struct ExportsListResponse {
    pub snapshot_id: String,
    pub files: Vec<ExportFileInfo>,
}

fn client_ip_key(headers: &HeaderMap) -> String {
    if let Some(xff) = headers.get("x-forwarded-for").and_then(|v| v.to_str().ok())
        && let Some(first) = xff
            .split(',')
            .next()
            .map(str::trim)
            .filter(|s| !s.is_empty())
    {
        return first.to_string();
    }
    if let Some(xri) = headers.get("x-real-ip").and_then(|v| v.to_str().ok())
        && !xri.trim().is_empty()
    {
        return xri.trim().to_string();
    }
    "local".to_string()
}

fn check_anon_rate_limit(state: &AppState, headers: &HeaderMap) -> Result<(), ApiError> {
    if let Some(raw_key) = extract_api_key(headers)
        && let Ok(Some(authed)) = state.auth.authenticate_api_key(&raw_key)
    {
        return state.key_limiter.check(&authed.key_id).map_err(|retry| {
            ApiError::TooManyRequests {
                retry_after_secs: retry,
                message: "API key rate limit exceeded; slow down slightly and retry".to_string(),
            }
        });
    }
    let key = client_ip_key(headers);
    state
        .anon_limiter
        .check(&key)
        .map_err(|retry| ApiError::TooManyRequests {
            retry_after_secs: retry,
            message: "anonymous request rate limit exceeded; sign in for a higher researcher quota"
                .to_string(),
        })
}

fn extract_api_key(headers: &HeaderMap) -> Option<String> {
    if let Some(val) = headers.get("x-api-key").and_then(|v| v.to_str().ok()) {
        let t = val.trim();
        if !t.is_empty() {
            return Some(t.to_string());
        }
    }
    if let Some(auth) = headers
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        && let Some(tok) = auth
            .strip_prefix("Bearer ")
            .or_else(|| auth.strip_prefix("bearer "))
    {
        let t = tok.trim();
        if !t.is_empty() {
            return Some(t.to_string());
        }
    }
    None
}

fn require_api_key(state: &AppState, headers: &HeaderMap) -> Result<AuthenticatedKey, ApiError> {
    let raw_key = extract_api_key(headers).ok_or_else(|| {
        ApiError::unauthorized(
            "API key required (pass `Authorization: Bearer <key>` or `X-API-Key: <key>`). Obtain a free researcher key at /account.",
        )
    })?;
    let authed = state
        .auth
        .authenticate_api_key(&raw_key)?
        .ok_or_else(|| ApiError::unauthorized("invalid or revoked API key"))?;
    if authed.user.pledge_accepted_at.is_none() {
        return Err(ApiError::forbidden(
            "research use pledge must be accepted at /account before using full-text endpoints",
        ));
    }
    state
        .key_limiter
        .check(&authed.key_id)
        .map_err(|retry| ApiError::TooManyRequests {
            retry_after_secs: retry,
            message: "per-minute API key rate limit exceeded".to_string(),
        })?;
    Ok(authed)
}

fn consume_budget(
    state: &AppState,
    authed: &AuthenticatedKey,
    resource: &str,
) -> Result<QuotaStatus, ApiError> {
    match state
        .auth
        .consume_fulltext_budget(&authed.user.user_id, authed.user.daily_download_limit)?
    {
        Some(quota) => {
            state.auth.record_audit(
                Some(&authed.user.user_id),
                Some(&authed.key_id),
                "fulltext_download",
                Some(resource),
                200,
            );
            Ok(quota)
        }
        None => {
            state.auth.record_audit(
                Some(&authed.user.user_id),
                Some(&authed.key_id),
                "fulltext_budget_exhausted",
                Some(resource),
                429,
            );
            Err(ApiError::TooManyRequests {
                retry_after_secs: 3600,
                message: format!(
                    "daily full-text download budget of {} reached (resets at 00:00 UTC)",
                    authed.user.daily_download_limit
                ),
            })
        }
    }
}

fn attach_quota_headers(resp: &mut Response, quota: QuotaStatus, rpm: u32) {
    if let Ok(v) = HeaderValue::from_str(&quota.limit.to_string()) {
        resp.headers_mut().insert(HDR_BUDGET_LIMIT.clone(), v);
    }
    if let Ok(v) = HeaderValue::from_str(&quota.remaining.to_string()) {
        resp.headers_mut().insert(HDR_BUDGET_REMAINING.clone(), v);
    }
    if let Ok(v) = HeaderValue::from_str(&rpm.to_string()) {
        resp.headers_mut().insert(HDR_RATE_LIMIT.clone(), v);
    }
}

/// Liveness and active snapshot health check (used by `deploy-rs` and monitoring).
#[utoipa::path(
    get,
    path = "/api/v1/health",
    responses((status = 200, description = "Server healthy", body = HealthResponse))
)]
pub async fn health(State(state): State<AppState>) -> Json<HealthResponse> {
    let snap = state.current_snapshot();
    Json(HealthResponse {
        status: "ok",
        version: env!("CARGO_PKG_VERSION"),
        snapshot_id: snap.manifest.snapshot_id.clone(),
        built_at: snap.manifest.built_at.to_rfc3339(),
        work_count: snap.manifest.work_count,
        manifestation_count: snap.manifest.manifestation_count,
        triple_count: snap.manifest.triple_count,
    })
}

/// Filter and browse canonical Works with cursor-based pagination.
#[utoipa::path(
    get,
    path = "/api/v1/works",
    responses(
        (status = 200, description = "Paginated works", body = Page<Work>),
        (status = 400, description = "Invalid filter", body = ErrorEnvelope)
    )
)]
pub async fn list_works(
    State(state): State<AppState>,
    headers: HeaderMap,
    Query(filter): Query<WorksFilter>,
) -> Result<Json<Page<Work>>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let page = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.sqlite.list_works(&filter)
    })
    .await
    .map_err(|e| ApiError::internal(format!("works worker failed: {e}")))??;
    Ok(Json(page))
}

/// Fetch a single Work and all of its ranked Manifestations.
/// Supports `Accept: application/ld+json` for Schema.org JSON-LD.
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}",
    params(("work_id" = String, Path, description = "Canonical work ID")),
    responses(
        (status = 200, description = "Work detail", body = WorkDetail),
        (status = 404, description = "Work not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let base_url = state.config.public_base_url.clone();
    let detail = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.sqlite.get_work(&work_id)
    })
    .await
    .map_err(|e| ApiError::internal(format!("work worker failed: {e}")))??;

    let wants_jsonld = headers
        .get(header::ACCEPT)
        .and_then(|v| v.to_str().ok())
        .is_some_and(|a| a.contains("application/ld+json"));

    if wants_jsonld {
        let ld = detail.to_jsonld(&base_url);
        let body =
            serde_json::to_string_pretty(&ld).map_err(|e| ApiError::internal(e.to_string()))?;
        return Ok((
            StatusCode::OK,
            [(header::CONTENT_TYPE, "application/ld+json; charset=utf-8")],
            body,
        )
            .into_response());
    }

    Ok(Json(detail).into_response())
}

/// Find nearest canonical works in semantic (`Qwen3` neural embeddings) or stylometric (`Cosine / Würzburg Delta`) space.
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/similar",
    params(
        ("work_id" = String, Path, description = "Canonical work ID"),
        ("space" = Option<String>, Query, description = "Similarity space: `semantic` (default) or `stylometric` (alias: `stylo`, `cosine_delta`)"),
        ("k" = Option<usize>, Query, description = "Number of neighbors (1–50, default 15)")
    ),
    responses(
        (status = 200, description = "Top-K nearest canonical works", body = Vec<SimilarWorkHit>),
        (status = 400, description = "Unsupported similarity space", body = ErrorEnvelope)
    )
)]
pub async fn similar_works(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
    Query(q): Query<SimilarQuery>,
) -> Result<Json<Vec<SimilarWorkHit>>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let space = q
        .space
        .unwrap_or_else(|| "semantic".to_string())
        .to_ascii_lowercase();
    let use_stylometry = match space.as_str() {
        "semantic" => false,
        "stylometric" | "stylo" | "cosine_delta" => true,
        _ => {
            return Err(ApiError::bad_request(format!(
                "unsupported similarity space `{space}`; available: semantic, stylometric"
            )));
        }
    };
    let k = q.k.unwrap_or(15).clamp(1, 50);
    let hits = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        let idx_opt = if use_stylometry {
            snap.stylometry.as_ref()
        } else {
            snap.embeddings.as_ref()
        };
        let Some(idx) = idx_opt else {
            return Ok(Vec::new());
        };
        let Some(scores) = idx.similar(&work_id, k) else {
            return Ok(Vec::new());
        };
        snap.sqlite.hydrate_similar_works(&scores)
    })
    .await
    .map_err(|e| ApiError::internal(format!("similar worker failed: {e}")))??;
    Ok(Json(hits))
}

/// List all curated and declarative featured subcorpora with live snapshot counts.
#[utoipa::path(
    get,
    path = "/api/v1/subcorpora",
    responses((status = 200, description = "Featured subcorpora summaries", body = Vec<SubcorpusSummary>))
)]
pub async fn list_subcorpora(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Json<Vec<SubcorpusSummary>>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let subs = tokio::task::spawn_blocking(move || state.cached_subcorpora())
        .await
        .map_err(|e| ApiError::internal(format!("subcorpora worker failed: {e}")))??;
    Ok(Json(subs))
}

/// Fetch a featured subcorpus summary and paginated list of included canonical works.
#[utoipa::path(
    get,
    path = "/api/v1/subcorpora/{slug}",
    params(("slug" = String, Path, description = "Featured subcorpus slug")),
    responses(
        (status = 200, description = "Subcorpus detail and works", body = SubcorpusDetail),
        (status = 404, description = "Subcorpus not found", body = ErrorEnvelope)
    )
)]
pub async fn get_subcorpus(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(slug): Path<String>,
    Query(q): Query<SubcorpusQuery>,
) -> Result<Json<SubcorpusDetail>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let spec = find_subcorpus(&slug)
        .ok_or_else(|| ApiError::not_found(format!("featured subcorpus `{slug}`")))?;
    let limit = q.limit.unwrap_or(50).clamp(1, 200);
    let offset = q.offset.unwrap_or(0);
    let detail = tokio::task::spawn_blocking(move || {
        let summary = state
            .cached_subcorpora()?
            .into_iter()
            .find(|s| s.slug == spec.slug)
            .map(Ok)
            .unwrap_or_else(|| state.current_snapshot().sqlite.subcorpus_summary(spec))?;
        let works = state
            .current_snapshot()
            .sqlite
            .query_subcorpus(spec, limit, offset)?;
        Ok::<_, corpus_core::CoreError>(SubcorpusDetail { summary, works })
    })
    .await
    .map_err(|e| ApiError::internal(format!("subcorpus worker failed: {e}")))??;
    Ok(Json(detail))
}

const HARVARD_CLASSICS_GEO_JSON: &str = include_str!("../static/geo/harvard-classics.json");
const AUTHOR_STYLOMETRY_JSON: &str = include_str!("../static/stylometry/author-stylometry.json");
const ANONYMOUS_FORENSICS_JSON: &str =
    include_str!("../static/stylometry/anonymous-forensics.json");

const STRING_OF_PEARLS_JSON: &str =
    include_str!("../static/stylometry/string-of-pearls.json");

const HENRY_JAMES_JSON: &str =
    include_str!("../static/stylometry/henry-james.json");

/// Return precomputed open-set stylometric forensics (Cosine Delta, General Imposters,
/// MFW pastiche sweeps, and pronoun-masked segment trajectories) for anonymous Victorian
/// and Edwardian novels.
#[utoipa::path(
    get,
    path = "/api/v1/stylometry/anonymous-forensics",
    responses(
        (status = 200, description = "Anonymous Victorian/Edwardian stylometry forensics dataset (JSON)", content_type = "application/json")
    )
)]
pub async fn get_anonymous_forensics(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "application/json; charset=utf-8"),
            (header::CACHE_CONTROL, "public, max-age=3600"),
        ],
        ANONYMOUS_FORENSICS_JSON,
    )
        .into_response())
}

/// Return precomputed Rymer vs. Prest vs. Grey stylometric forensics for
/// *The String of Pearls* (Sweeney Todd), *Varney the Vampire*, and *Newgate: A Romance*.
#[utoipa::path(
    get,
    path = "/api/v1/stylometry/string-of-pearls",
    responses(
        (status = 200, description = "String of Pearls & Varney the Vampire penny-blood stylometry dataset (JSON)", content_type = "application/json")
    )
)]
pub async fn get_string_of_pearls_stylometry(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "application/json; charset=utf-8"),
            (header::CACHE_CONTROL, "public, max-age=3600"),
        ],
        STRING_OF_PEARLS_JSON,
    )
        .into_response())
}

/// Return precomputed diachronic stylometry, macro-etymological proportions,
/// 1897 dictation-shift metrics, and extracted passages across 27 Henry James works (1871–1917).
#[utoipa::path(
    get,
    path = "/api/v1/stylometry/henry-james",
    responses(
        (status = 200, description = "Henry James diachronic stylometry & macro-etymology dataset (JSON)", content_type = "application/json")
    )
)]
pub async fn get_henry_james_stylometry(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "application/json; charset=utf-8"),
            (header::CACHE_CONTROL, "public, max-age=3600"),
        ],
        HENRY_JAMES_JSON,
    )
        .into_response())
}

/// Return precomputed author-level stylometric centroids summary, Cosine Delta pairwise distances,
/// PCA/t-SNE/MDS coordinates, nearest neighbors, and Wikidata portrait metadata.
#[utoipa::path(
    get,
    path = "/api/v1/stylometry/authors",
    responses(
        (status = 200, description = "Author-level stylometry dataset (JSON)", content_type = "application/json")
    )
)]
pub async fn get_author_stylometry(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let from_snap = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.load_author_stylometry_json()
    })
    .await
    .map_err(|e| ApiError::internal(format!("author stylometry worker failed: {e}")))??;

    let body = from_snap.unwrap_or_else(|| AUTHOR_STYLOMETRY_JSON.to_string());
    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "application/json; charset=utf-8"),
            (header::CACHE_CONTROL, "public, max-age=3600"),
        ],
        body,
    )
        .into_response())
}

/// Serve a stored cropped author portrait from `<snapshot>/portraits/` by Wikidata QID
/// (`Q5686.jpg` for 200x200 JPEG, or `Q5686.webp` for 84x84 circular RGBA WebP thumbnail).
#[utoipa::path(
    get,
    path = "/portraits/{filename}",
    params(("filename" = String, Path, description = "Portrait filename (`<QID>.jpg` or `<QID>.webp`)")),
    responses(
        (status = 200, description = "Author portrait image"),
        (status = 400, description = "Invalid filename", body = ErrorEnvelope),
        (status = 404, description = "Portrait not found", body = ErrorEnvelope)
    )
)]
pub async fn get_author_portrait(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(filename): Path<String>,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let (qid, webp_thumb, content_type) = if let Some(q) = filename.strip_suffix(".jpg") {
        (q.to_string(), false, "image/jpeg")
    } else if let Some(q) = filename.strip_suffix(".webp") {
        (q.to_string(), true, "image/webp")
    } else {
        return Err(ApiError::bad_request(
            "portrait filename must end in `.jpg` or `.webp`",
        ));
    };

    let bytes = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.load_author_portrait(&qid, webp_thumb)
    })
    .await
    .map_err(|e| ApiError::internal(format!("portrait worker failed: {e}")))??;

    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, content_type),
            (header::CACHE_CONTROL, "public, max-age=86400"),
        ],
        bytes,
    )
        .into_response())
}

/// Return curated historical geographic origin coordinates for a featured subcorpus (when available).
#[utoipa::path(
    get,
    path = "/api/v1/subcorpora/{slug}/geo",
    params(("slug" = String, Path, description = "Featured subcorpus slug (e.g. `harvard-classics`)")),
    responses(
        (status = 200, description = "Geographic origin records for subcorpus works", content_type = "application/json"),
        (status = 404, description = "Geographic dataset not available for subcorpus", body = ErrorEnvelope)
    )
)]
pub async fn get_subcorpus_geo(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(slug): Path<String>,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    match slug.as_str() {
        "harvard-classics" => Ok((
            StatusCode::OK,
            [(header::CONTENT_TYPE, "application/json; charset=utf-8")],
            HARVARD_CLASSICS_GEO_JSON,
        )
            .into_response()),
        _ => Err(ApiError::not_found(format!(
            "geographic origin map not available for subcorpus `{slug}`"
        ))),
    }
}

/// List available precomputed interactive 2D literary map subsets for the active snapshot.
#[utoipa::path(
    get,
    path = "/api/v1/map/subsets",
    responses((status = 200, description = "Available map subset slugs", body = Vec<String>))
)]
pub async fn list_map_subsets(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Json<Vec<String>>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let slugs = state.current_snapshot().available_maps();
    Ok(Json(slugs))
}

/// Fetch precomputed 2D UMAP + PaCMAP projection points for a literary map subset.
#[utoipa::path(
    get,
    path = "/api/v1/map/points",
    responses(
        (status = 200, description = "Precomputed 2D scatter plot payload (JSON)"),
        (status = 404, description = "Map subset not found", body = ErrorEnvelope)
    )
)]
pub async fn get_map_points(
    State(state): State<AppState>,
    headers: HeaderMap,
    Query(q): Query<MapPointsQuery>,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let subset = q
        .subset
        .unwrap_or_else(|| "harvard-classics".to_string())
        .trim()
        .to_ascii_lowercase();
    let json = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.load_map_points(&subset)
    })
    .await
    .map_err(|e| ApiError::internal(format!("map worker failed: {e}")))??;
    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, "application/json; charset=utf-8"),
            (header::CACHE_CONTROL, "public, max-age=3600"),
        ],
        json,
    )
        .into_response())
}

/// Fetch full provenance, license, statistics, and chapter ToC for a Manifestation (no full text).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}",
    params(("id" = String, Path, description = "Manifestation ID (e.g. pg:1342)")),
    responses(
        (status = 200, description = "Manifestation detail", body = ManifestationDetail),
        (status = 404, description = "Manifestation not found", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
) -> Result<Json<ManifestationDetail>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let detail = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.sqlite.get_manifestation(&id)
    })
    .await
    .map_err(|e| ApiError::internal(format!("manifestation worker failed: {e}")))??;
    Ok(Json(detail))
}

/// Full-text BM25 search returning KWIC concordance snippets.
#[utoipa::path(
    get,
    path = "/api/v1/search",
    responses(
        (status = 200, description = "KWIC search hits", body = Vec<SearchHit>),
        (status = 400, description = "Malformed search query", body = ErrorEnvelope)
    )
)]
pub async fn search_kwic(
    State(state): State<AppState>,
    headers: HeaderMap,
    Query(q): Query<SearchQuery>,
) -> Result<Json<Vec<SearchHit>>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let snap = state.current_snapshot();
    let raw_q = q.q;
    let lang = q.lang;
    let limit = q.limit.unwrap_or(20);
    let offset = q.offset.unwrap_or(0);
    let hits = tokio::task::spawn_blocking(move || {
        snap.sqlite
            .search_kwic(&raw_q, lang.as_deref(), limit, offset)
    })
    .await
    .map_err(|e| ApiError::internal(format!("search worker failed: {e}")))??;
    Ok(Json(hits))
}

/// Aggregated facet counts for `subjects`, `lcsh`, `lcc`, `languages`, `genres`, `settings`, `sources`, `licenses`, `quality`.
#[utoipa::path(
    get,
    path = "/api/v1/facets/{field}",
    params(("field" = String, Path, description = "Facet field name")),
    responses(
        (status = 200, description = "Facet buckets", body = Vec<FacetBucket>),
        (status = 400, description = "Unsupported facet field", body = ErrorEnvelope)
    )
)]
pub async fn get_facets(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(field): Path<String>,
    Query(q): Query<FacetQuery>,
) -> Result<Json<Vec<FacetBucket>>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let limit = q.limit.unwrap_or(50);
    let buckets = tokio::task::spawn_blocking(move || {
        let snap = state.current_snapshot();
        snap.sqlite.facets(&field, limit)
    })
    .await
    .map_err(|e| ApiError::internal(format!("facets worker failed: {e}")))??;
    Ok(Json(buckets))
}

/// Aggregated corpus chart statistics (chapter/word rankings, decades, languages, LCC, genres, enrichment).
#[utoipa::path(
    get,
    path = "/api/v1/stats/charts",
    responses((status = 200, description = "Aggregated corpus charts", body = CorpusCharts))
)]
pub async fn get_stats_charts(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Json<CorpusCharts>, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let charts = tokio::task::spawn_blocking(move || state.cached_charts())
        .await
        .map_err(|e| ApiError::internal(format!("stats task failed: {e}")))??;
    Ok(Json(charts))
}

/// Download clean plain text for a manifestation (API key + daily download budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/text",
    params(("id" = String, Path, description = "Manifestation ID")),
    responses(
        (status = 200, description = "Clean UTF-8 plain text", content_type = "text/plain"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Manifestation not found", body = ErrorEnvelope),
        (status = 429, description = "Daily download budget exhausted", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_text(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let id_for_read = id.clone();
    let st_read = state.clone();
    let text = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        snap.load_plain_text(&id_for_read)
    })
    .await
    .map_err(|e| ApiError::internal(format!("text worker failed: {e}")))??;
    let quota = consume_budget(&state, &authed, &format!("text:{id}"))?;

    let mut resp = (
        StatusCode::OK,
        [(header::CONTENT_TYPE, "text/plain; charset=utf-8")],
        text,
    )
        .into_response();
    attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
    Ok(resp)
}

/// Download normalized semantic HTML5 for a manifestation (API key + daily download budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/html",
    params(("id" = String, Path, description = "Manifestation ID")),
    responses(
        (status = 200, description = "Clean semantic HTML5", content_type = "text/html"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Manifestation not found", body = ErrorEnvelope),
        (status = 429, description = "Daily download budget exhausted", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_html(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let id_for_read = id.clone();
    let st_read = state.clone();
    let html = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        snap.load_clean_html(&id_for_read)
    })
    .await
    .map_err(|e| ApiError::internal(format!("html worker failed: {e}")))??;
    let quota = consume_budget(&state, &authed, &format!("html:{id}"))?;

    let mut resp = (
        StatusCode::OK,
        [(header::CONTENT_TYPE, "text/html; charset=utf-8")],
        html,
    )
        .into_response();
    attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
    Ok(resp)
}

/// Download all structural chapters/segments as JSON (API key + daily download budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/chapters",
    params(("id" = String, Path, description = "Manifestation ID")),
    responses(
        (status = 200, description = "Segmented chapters/paratext", body = Vec<Segment>),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Manifestation not found", body = ErrorEnvelope),
        (status = 429, description = "Daily download budget exhausted", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_chapters(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let id_for_read = id.clone();
    let st_read = state.clone();
    let segs = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        snap.load_segments(&id_for_read)
    })
    .await
    .map_err(|e| ApiError::internal(format!("chapters worker failed: {e}")))??;
    let quota = consume_budget(&state, &authed, &format!("chapters:{id}"))?;

    let mut resp = Json(segs).into_response();
    attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
    Ok(resp)
}

/// Download a single chapter/segment by zero-based index (API key + daily download budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/chapters/{idx}",
    params(
        ("id" = String, Path, description = "Manifestation ID"),
        ("idx" = usize, Path, description = "Zero-based segment index")
    ),
    responses(
        (status = 200, description = "Single segment", body = Segment),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Segment not found", body = ErrorEnvelope),
        (status = 429, description = "Daily download budget exhausted", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_chapter_by_idx(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path((id, idx)): Path<(String, usize)>,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let id_for_read = id.clone();
    let st_read = state.clone();
    let segs = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        snap.load_segments(&id_for_read)
    })
    .await
    .map_err(|e| ApiError::internal(format!("chapter worker failed: {e}")))??;
    let seg = segs
        .into_iter()
        .nth(idx)
        .ok_or_else(|| ApiError::not_found(format!("segment {idx} not found in `{id}`")))?;
    let quota = consume_budget(&state, &authed, &format!("chapter:{id}:{idx}"))?;

    let mut resp = Json(seg).into_response();
    attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
    Ok(resp)
}

/// Download original TEI P5 XML when available for a manifestation (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/tei",
    params(("id" = String, Path, description = "Manifestation ID")),
    responses(
        (status = 200, description = "TEI P5 XML", content_type = "application/tei+xml"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "TEI not available", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_tei(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let id_for_read = id.clone();
    let st_read = state.clone();
    let tei = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        snap.load_tei(&id_for_read)
    })
    .await
    .map_err(|e| ApiError::internal(format!("tei worker failed: {e}")))??;
    let quota = consume_budget(&state, &authed, &format!("tei:{id}"))?;

    let mut resp = (
        StatusCode::OK,
        [(header::CONTENT_TYPE, "application/tei+xml; charset=utf-8")],
        tei,
    )
        .into_response();
    attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
    Ok(resp)
}

fn attach_manifestation_header(resp: &mut Response, mid: &str) {
    if let Ok(v) = HeaderValue::from_str(mid) {
        resp.headers_mut().insert(HDR_MANIFESTATION_ID.clone(), v);
    }
}

fn annotation_manifest_response(summary: AnnotationSummary) -> AnnotationManifestResponse {
    let enc_mid = urlencoding::encode(&summary.manifestation_id);
    AnnotationManifestResponse {
        conllu_url: format!("/api/v1/manifestations/{enc_mid}/conllu"),
        parquet_url: format!("/api/v1/manifestations/{enc_mid}/annotations?format=parquet"),
        tokens_json_url: format!("/api/v1/manifestations/{enc_mid}/annotations?format=json"),
        entities_url: format!("/api/v1/manifestations/{enc_mid}/entities"),
        available_formats: vec!["conllu", "parquet", "json", "entities"],
        summary,
    }
}

fn csv_escape(s: &str) -> String {
    if s.contains([',', '"', '\n', '\r']) {
        format!("\"{}\"", s.replace('"', "\"\""))
    } else {
        s.to_string()
    }
}

async fn resolve_best_mid(state: &AppState, work_id: String) -> Result<String, ApiError> {
    let st = state.clone();
    tokio::task::spawn_blocking(move || {
        let snap = st.current_snapshot();
        snap.resolve_best_manifestation_id(&work_id)
    })
    .await
    .map_err(|e| ApiError::internal(format!("resolve best manifestation failed: {e}")))?
    .map_err(Into::into)
}

async fn serve_annotations_for_summary(
    state: AppState,
    headers: HeaderMap,
    summary: AnnotationSummary,
    q: AnnotationsQuery,
) -> Result<Response, ApiError> {
    let fmt = q
        .format
        .as_deref()
        .unwrap_or("summary")
        .trim()
        .to_ascii_lowercase();
    if fmt.is_empty() || fmt == "summary" || fmt == "meta" {
        check_anon_rate_limit(&state, &headers)?;
        let mid = summary.manifestation_id.clone();
        let mut resp = Json(annotation_manifest_response(summary)).into_response();
        attach_manifestation_header(&mut resp, &mid);
        return Ok(resp);
    }

    let authed = require_api_key(&state, &headers)?;
    let mid = summary.manifestation_id.clone();
    let division = q.division.clone();
    let segment_idx = q.segment_idx;
    let offset = q.offset.unwrap_or(0);
    let limit = Some(q.limit.unwrap_or(10_000).clamp(1, 100_000));
    let st_read = state.clone();
    let summary_for_read = summary.clone();

    match fmt.as_str() {
        "conllu" | "conll" | "conll-u" => {
            let conllu = tokio::task::spawn_blocking(move || {
                let snap = st_read.current_snapshot();
                let store = snap.annotations.as_ref().ok_or_else(|| {
                    corpus_core::CoreError::NotFound(
                        "linguistic annotations not available in this snapshot".to_string(),
                    )
                })?;
                store.export_conllu(&summary_for_read, division.as_deref(), segment_idx)
            })
            .await
            .map_err(|e| ApiError::internal(format!("conllu worker failed: {e}")))??;
            let quota = consume_budget(&state, &authed, &format!("conllu:{mid}"))?;
            let safe_name = mid.replace([':', '/', '\\'], "_");
            let disp = format!("inline; filename=\"{safe_name}.conllu\"");
            let mut resp = (
                StatusCode::OK,
                [
                    (
                        header::CONTENT_TYPE,
                        "text/plain; charset=utf-8".to_string(),
                    ),
                    (header::CONTENT_DISPOSITION, disp),
                ],
                conllu,
            )
                .into_response();
            attach_manifestation_header(&mut resp, &mid);
            attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
            Ok(resp)
        }
        "parquet" => {
            let bytes = tokio::task::spawn_blocking(move || {
                let snap = st_read.current_snapshot();
                let store = snap.annotations.as_ref().ok_or_else(|| {
                    corpus_core::CoreError::NotFound(
                        "linguistic annotations not available in this snapshot".to_string(),
                    )
                })?;
                store.read_parquet_bytes(&summary_for_read)
            })
            .await
            .map_err(|e| ApiError::internal(format!("parquet annotation worker failed: {e}")))??;
            let quota = consume_budget(&state, &authed, &format!("ann_parquet:{mid}"))?;
            let safe_name = mid.replace([':', '/', '\\'], "_");
            let disp = format!("attachment; filename=\"{safe_name}.tokens.parquet\"");
            let mut resp = (
                StatusCode::OK,
                [
                    (
                        header::CONTENT_TYPE,
                        "application/vnd.apache.parquet".to_string(),
                    ),
                    (header::CONTENT_DISPOSITION, disp),
                ],
                bytes,
            )
                .into_response();
            attach_manifestation_header(&mut resp, &mid);
            attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
            Ok(resp)
        }
        "json" | "tokens" => {
            let tokens = tokio::task::spawn_blocking(move || {
                let snap = st_read.current_snapshot();
                let store = snap.annotations.as_ref().ok_or_else(|| {
                    corpus_core::CoreError::NotFound(
                        "linguistic annotations not available in this snapshot".to_string(),
                    )
                })?;
                store.export_tokens(
                    &summary_for_read,
                    division.as_deref(),
                    segment_idx,
                    offset,
                    limit,
                )
            })
            .await
            .map_err(|e| ApiError::internal(format!("tokens json worker failed: {e}")))??;
            let quota = consume_budget(&state, &authed, &format!("ann_json:{mid}"))?;
            let mut resp = Json(tokens).into_response();
            attach_manifestation_header(&mut resp, &mid);
            attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
            Ok(resp)
        }
        _ => Err(ApiError::bad_request(format!(
            "unsupported annotation format `{fmt}`; available: summary, conllu, parquet, json"
        ))),
    }
}

async fn serve_entities_for_summary(
    state: AppState,
    headers: HeaderMap,
    summary: AnnotationSummary,
    q: EntitiesQuery,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let fmt = q
        .format
        .as_deref()
        .unwrap_or("json")
        .trim()
        .to_ascii_lowercase();
    if fmt != "json" && fmt != "csv" {
        return Err(ApiError::bad_request(format!(
            "unsupported entities format `{fmt}`; available: json, csv"
        )));
    }
    let mid = summary.manifestation_id.clone();
    let division = q.division.clone();
    let segment_idx = q.segment_idx;
    let label = q.label.clone();
    let st_read = state.clone();
    let entities = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        let store = snap.annotations.as_ref().ok_or_else(|| {
            corpus_core::CoreError::NotFound(
                "linguistic annotations not available in this snapshot".to_string(),
            )
        })?;
        store.export_entities(&summary, division.as_deref(), segment_idx, label.as_deref())
    })
    .await
    .map_err(|e| ApiError::internal(format!("entities worker failed: {e}")))??;
    let quota = consume_budget(&state, &authed, &format!("entities:{mid}"))?;

    let mut resp = if fmt == "csv" {
        let mut csv = String::from(
            "text,label,segment_idx,division,sent_id,tok_start,tok_end,char_start,char_end\n",
        );
        for e in &entities {
            use std::fmt::Write as _;
            let _ = writeln!(
                csv,
                "{},{},{},{},{},{},{},{},{}",
                csv_escape(&e.text),
                csv_escape(&e.label),
                e.segment_idx,
                csv_escape(&e.division),
                e.sent_id,
                e.tok_start,
                e.tok_end,
                e.char_start,
                e.char_end,
            );
        }
        (
            StatusCode::OK,
            [(header::CONTENT_TYPE, "text/csv; charset=utf-8")],
            csv,
        )
            .into_response()
    } else {
        Json(entities).into_response()
    };
    attach_manifestation_header(&mut resp, &mid);
    attach_quota_headers(&mut resp, quota, authed.user.rate_limit_rpm);
    Ok(resp)
}

/// Inspect or download precomputed SpaCy linguistic annotations for a manifestation.
/// Returns public metadata JSON by default; pass `?format=conllu|parquet|json` with an API key to download token-level annotations.
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/annotations",
    params(
        ("id" = String, Path, description = "Manifestation ID"),
        ("format" = Option<String>, Query, description = "Output format: omit/`summary` (public metadata), `conllu`, `parquet`, or `json` (API key)"),
        ("division" = Option<String>, Query, description = "Optional division filter (`bodymatter`, `frontmatter`, `backmatter`)"),
        ("segment_idx" = Option<i32>, Query, description = "Optional zero-based chapter/segment index"),
        ("offset" = Option<usize>, Query, description = "Token offset for `format=json`"),
        ("limit" = Option<usize>, Query, description = "Token limit for `format=json` (max 100,000)")
    ),
    responses(
        (status = 200, description = "Annotation metadata summary or token export", body = AnnotationManifestResponse),
        (status = 404, description = "Annotations not found for manifestation", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_annotations(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
    Query(q): Query<AnnotationsQuery>,
) -> Result<Response, ApiError> {
    let id_for_lookup = id.clone();
    let st_lookup = state.clone();
    let summary = tokio::task::spawn_blocking(move || {
        let snap = st_lookup.current_snapshot();
        let Some(ref store) = snap.annotations else {
            return Ok(None);
        };
        store.get_for_manifestation(&id_for_lookup)
    })
    .await
    .map_err(|e| ApiError::internal(format!("annotation lookup failed: {e}")))??
    .ok_or_else(|| {
        ApiError::not_found(format!(
            "precomputed linguistic annotations not available for manifestation `{id}`"
        ))
    })?;
    serve_annotations_for_summary(state, headers, summary, q).await
}

/// Download precomputed SpaCy linguistic annotations for a manifestation in standard Universal Dependencies CoNLL-U format (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/conllu",
    params(
        ("id" = String, Path, description = "Manifestation ID"),
        ("division" = Option<String>, Query, description = "Optional division filter (`bodymatter`, `frontmatter`, `backmatter`)"),
        ("segment_idx" = Option<i32>, Query, description = "Optional zero-based chapter/segment index")
    ),
    responses(
        (status = 200, description = "Universal Dependencies CoNLL-U text", content_type = "text/plain"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Annotations not available", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_conllu(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
    Query(mut q): Query<AnnotationsQuery>,
) -> Result<Response, ApiError> {
    q.format = Some("conllu".to_string());
    get_manifestation_annotations(State(state), headers, Path(id), Query(q)).await
}

/// Download extracted Named Entity spans (PERSON, GPE, LOC, ORG, DATE, etc.) for a manifestation (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/manifestations/{id}/entities",
    params(
        ("id" = String, Path, description = "Manifestation ID"),
        ("format" = Option<String>, Query, description = "`json` (default) or `csv`"),
        ("division" = Option<String>, Query, description = "Optional division filter (`bodymatter`)"),
        ("segment_idx" = Option<i32>, Query, description = "Optional chapter/segment index"),
        ("label" = Option<String>, Query, description = "Optional NER label filter (e.g. `PERSON`, `GPE`)")
    ),
    responses(
        (status = 200, description = "Extracted Named Entity spans", body = Vec<EntitySpan>),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Annotations not available", body = ErrorEnvelope)
    )
)]
pub async fn get_manifestation_entities(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(id): Path<String>,
    Query(q): Query<EntitiesQuery>,
) -> Result<Response, ApiError> {
    let id_for_lookup = id.clone();
    let st_lookup = state.clone();
    let summary = tokio::task::spawn_blocking(move || {
        let snap = st_lookup.current_snapshot();
        let Some(ref store) = snap.annotations else {
            return Ok(None);
        };
        store.get_for_manifestation(&id_for_lookup)
    })
    .await
    .map_err(|e| ApiError::internal(format!("annotation lookup failed: {e}")))??
    .ok_or_else(|| {
        ApiError::not_found(format!(
            "precomputed linguistic annotations not available for manifestation `{id}`"
        ))
    })?;
    serve_entities_for_summary(state, headers, summary, q).await
}

/// Resolve and return metadata + Table of Contents for a canonical work's highest-ranked ("best") manifestation.
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/best",
    params(("work_id" = String, Path, description = "Canonical work ID")),
    responses(
        (status = 200, description = "Best manifestation detail and ToC", body = ManifestationDetail),
        (status = 404, description = "Work or manifestation not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_best_manifestation(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
) -> Result<Response, ApiError> {
    check_anon_rate_limit(&state, &headers)?;
    let mid = resolve_best_mid(&state, work_id).await?;
    let mid_for_read = mid.clone();
    let st_read = state.clone();
    let detail = tokio::task::spawn_blocking(move || {
        let snap = st_read.current_snapshot();
        snap.sqlite.get_manifestation(&mid_for_read)
    })
    .await
    .map_err(|e| ApiError::internal(format!("best manifestation worker failed: {e}")))??;
    let mut resp = Json(detail).into_response();
    attach_manifestation_header(&mut resp, &mid);
    Ok(resp)
}

/// Download clean plain text for a canonical work's best manifestation (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/text",
    params(("work_id" = String, Path, description = "Canonical work ID")),
    responses(
        (status = 200, description = "Clean UTF-8 plain text of best manifestation", content_type = "text/plain"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Work not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_text(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
) -> Result<Response, ApiError> {
    let mid = resolve_best_mid(&state, work_id).await?;
    let mut resp = get_manifestation_text(State(state), headers, Path(mid.clone())).await?;
    attach_manifestation_header(&mut resp, &mid);
    Ok(resp)
}

/// Download clean semantic HTML5 for a canonical work's best manifestation (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/html",
    params(("work_id" = String, Path, description = "Canonical work ID")),
    responses(
        (status = 200, description = "Clean semantic HTML5 of best manifestation", content_type = "text/html"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Work not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_html(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
) -> Result<Response, ApiError> {
    let mid = resolve_best_mid(&state, work_id).await?;
    let mut resp = get_manifestation_html(State(state), headers, Path(mid.clone())).await?;
    attach_manifestation_header(&mut resp, &mid);
    Ok(resp)
}

/// Download structural chapters/segments JSON for a canonical work's best manifestation (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/chapters",
    params(("work_id" = String, Path, description = "Canonical work ID")),
    responses(
        (status = 200, description = "Segmented chapters/paratext of best manifestation", body = Vec<Segment>),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Work not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_chapters(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
) -> Result<Response, ApiError> {
    let mid = resolve_best_mid(&state, work_id).await?;
    let mut resp = get_manifestation_chapters(State(state), headers, Path(mid.clone())).await?;
    attach_manifestation_header(&mut resp, &mid);
    Ok(resp)
}

/// Download original TEI P5 XML for a canonical work's best manifestation when available (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/tei",
    params(("work_id" = String, Path, description = "Canonical work ID")),
    responses(
        (status = 200, description = "TEI P5 XML of best manifestation", content_type = "application/tei+xml"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "TEI not available", body = ErrorEnvelope)
    )
)]
pub async fn get_work_tei(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
) -> Result<Response, ApiError> {
    let mid = resolve_best_mid(&state, work_id).await?;
    let mut resp = get_manifestation_tei(State(state), headers, Path(mid.clone())).await?;
    attach_manifestation_header(&mut resp, &mid);
    Ok(resp)
}

/// Inspect or download precomputed SpaCy linguistic annotations for a canonical work (resolves best annotated manifestation automatically).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/annotations",
    params(
        ("work_id" = String, Path, description = "Canonical work ID"),
        ("format" = Option<String>, Query, description = "Output format: omit/`summary` (public metadata), `conllu`, `parquet`, or `json` (API key)"),
        ("division" = Option<String>, Query, description = "Optional division filter (`bodymatter`, `frontmatter`, `backmatter`)"),
        ("segment_idx" = Option<i32>, Query, description = "Optional chapter/segment index"),
        ("offset" = Option<usize>, Query, description = "Token offset for `format=json`"),
        ("limit" = Option<usize>, Query, description = "Token limit for `format=json` (max 100,000)")
    ),
    responses(
        (status = 200, description = "Annotation metadata summary or token export", body = AnnotationManifestResponse),
        (status = 404, description = "Work or annotations not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_annotations(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
    Query(q): Query<AnnotationsQuery>,
) -> Result<Response, ApiError> {
    let wid_lookup = work_id.clone();
    let st_lookup = state.clone();
    let summary = tokio::task::spawn_blocking(move || {
        let snap = st_lookup.current_snapshot();
        let detail = snap.sqlite.get_work(&wid_lookup)?;
        let Some(ref store) = snap.annotations else {
            return Ok(None);
        };
        store.get_for_work(&wid_lookup, detail.work.best_manifestation_id.as_deref())
    })
    .await
    .map_err(|e| ApiError::internal(format!("work annotation lookup failed: {e}")))??
    .ok_or_else(|| {
        ApiError::not_found(format!(
            "precomputed linguistic annotations not available for work `{work_id}`"
        ))
    })?;
    serve_annotations_for_summary(state, headers, summary, q).await
}

/// Download precomputed SpaCy linguistic annotations for a canonical work in standard CoNLL-U format (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/conllu",
    params(
        ("work_id" = String, Path, description = "Canonical work ID"),
        ("division" = Option<String>, Query, description = "Optional division filter (`bodymatter`)"),
        ("segment_idx" = Option<i32>, Query, description = "Optional chapter/segment index")
    ),
    responses(
        (status = 200, description = "Universal Dependencies CoNLL-U text", content_type = "text/plain"),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Work or annotations not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_conllu(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
    Query(mut q): Query<AnnotationsQuery>,
) -> Result<Response, ApiError> {
    q.format = Some("conllu".to_string());
    get_work_annotations(State(state), headers, Path(work_id), Query(q)).await
}

/// Download extracted Named Entity spans for a canonical work (API key + daily budget).
#[utoipa::path(
    get,
    path = "/api/v1/works/{work_id}/entities",
    params(
        ("work_id" = String, Path, description = "Canonical work ID"),
        ("format" = Option<String>, Query, description = "`json` (default) or `csv`"),
        ("division" = Option<String>, Query, description = "Optional division filter (`bodymatter`)"),
        ("segment_idx" = Option<i32>, Query, description = "Optional chapter/segment index"),
        ("label" = Option<String>, Query, description = "Optional NER label filter (e.g. `PERSON`, `GPE`)")
    ),
    responses(
        (status = 200, description = "Extracted Named Entity spans", body = Vec<EntitySpan>),
        (status = 401, description = "Missing or invalid API key", body = ErrorEnvelope),
        (status = 404, description = "Work or annotations not found", body = ErrorEnvelope)
    )
)]
pub async fn get_work_entities(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(work_id): Path<String>,
    Query(q): Query<EntitiesQuery>,
) -> Result<Response, ApiError> {
    let wid_lookup = work_id.clone();
    let st_lookup = state.clone();
    let summary = tokio::task::spawn_blocking(move || {
        let snap = st_lookup.current_snapshot();
        let detail = snap.sqlite.get_work(&wid_lookup)?;
        let Some(ref store) = snap.annotations else {
            return Ok(None);
        };
        store.get_for_work(&wid_lookup, detail.work.best_manifestation_id.as_deref())
    })
    .await
    .map_err(|e| ApiError::internal(format!("work entities lookup failed: {e}")))??
    .ok_or_else(|| {
        ApiError::not_found(format!(
            "precomputed linguistic annotations not available for work `{work_id}`"
        ))
    })?;
    serve_entities_for_summary(state, headers, summary, q).await
}

/// Sandboxed read-only SPARQL 1.1/1.2 endpoint over Oxigraph (API key required).
/// Blocks updates and federated `SERVICE` clauses, enforces `LIMIT <= 5000`, and applies an 8s timeout.
#[utoipa::path(
    post,
    path = "/api/v1/sparql",
    request_body(content = String, content_type = "application/sparql-query"),
    responses(
        (status = 200, description = "SPARQL results JSON or N-Triples"),
        (status = 400, description = "Invalid SPARQL query", body = ErrorEnvelope),
        (status = 401, description = "API key required", body = ErrorEnvelope),
        (status = 403, description = "Forbidden SPARQL feature (e.g. SERVICE)", body = ErrorEnvelope),
        (status = 504, description = "SPARQL query timeout", body = ErrorEnvelope)
    )
)]
pub async fn post_sparql(
    State(state): State<AppState>,
    headers: HeaderMap,
    raw_str: String,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let ct = headers
        .get(header::CONTENT_TYPE)
        .and_then(|v| v.to_str().ok())
        .unwrap_or("application/sparql-query")
        .to_ascii_lowercase();

    let query_str = if ct.contains("application/json") {
        let req: SparqlJsonRequest = serde_json::from_str(&raw_str)
            .map_err(|e| ApiError::bad_request(format!("invalid JSON body: {e}")))?;
        req.query
    } else if ct.contains("application/x-www-form-urlencoded") {
        let pairs: Vec<(String, String)> = url::form_urlencoded::parse(raw_str.as_bytes())
            .into_owned()
            .collect();
        pairs
            .into_iter()
            .find(|(k, _)| k == "query")
            .map(|(_, v)| v)
            .ok_or_else(|| ApiError::bad_request("missing `query` form parameter"))?
    } else {
        raw_str
    };

    let snap = state.current_snapshot();
    let rdf = snap.rdf.clone();
    let out = execute_sandboxed_sparql(
        rdf,
        &query_str,
        state.config.sparql_max_limit,
        Duration::from_secs(state.config.sparql_timeout_secs),
        &state.sparql_sem,
    )
    .await?;

    let _ = state.auth.record_sparql_query(&authed.user.user_id);
    state.auth.record_audit(
        Some(&authed.user.user_id),
        Some(&authed.key_id),
        "sparql_query",
        None,
        200,
    );

    Ok((
        StatusCode::OK,
        [(header::CONTENT_TYPE, out.content_type)],
        out.body,
    )
        .into_response())
}

/// List available static bulk snapshot exports (`works.parquet`, `manifestations.parquet`, `graph.nq.zst`).
#[utoipa::path(
    get,
    path = "/api/v1/exports",
    responses(
        (status = 200, description = "Available static exports", body = ExportsListResponse),
        (status = 401, description = "API key required", body = ErrorEnvelope)
    )
)]
pub async fn list_exports(
    State(state): State<AppState>,
    headers: HeaderMap,
) -> Result<Json<ExportsListResponse>, ApiError> {
    let _authed = require_api_key(&state, &headers)?;
    let snap = state.current_snapshot();
    let base = state.config.public_base_url.trim_end_matches('/');

    let specs = [
        ("works.parquet", "application/vnd.apache.parquet"),
        ("manifestations.parquet", "application/vnd.apache.parquet"),
        ("graph.nq.zst", "application/zstd"),
        ("embeddings_works.parquet", "application/vnd.apache.parquet"),
    ];
    let mut files = Vec::new();
    for (fname, ct) in specs {
        if let Ok(path) = snap.export_path(fname) {
            let size_bytes = std::fs::metadata(&path).map(|m| m.len()).unwrap_or(0);
            let sha256 = snap
                .manifest
                .files
                .get(&format!("exports/{fname}"))
                .cloned();
            files.push(ExportFileInfo {
                filename: fname.to_string(),
                url: format!("{base}/api/v1/exports/{fname}"),
                sha256,
                size_bytes,
                content_type: ct,
            });
        }
    }

    Ok(Json(ExportsListResponse {
        snapshot_id: snap.manifest.snapshot_id.clone(),
        files,
    }))
}

/// Download a static bulk export file (API key required).
#[utoipa::path(
    get,
    path = "/api/v1/exports/{filename}",
    params(("filename" = String, Path, description = "Export filename")),
    responses(
        (status = 200, description = "Binary export file"),
        (status = 401, description = "API key required", body = ErrorEnvelope),
        (status = 404, description = "Export file not found", body = ErrorEnvelope)
    )
)]
pub async fn download_export(
    State(state): State<AppState>,
    headers: HeaderMap,
    Path(filename): Path<String>,
) -> Result<Response, ApiError> {
    let authed = require_api_key(&state, &headers)?;
    let snap = state.current_snapshot();
    let path = snap.export_path(&filename)?;
    let bytes = tokio::fs::read(&path)
        .await
        .map_err(|e| ApiError::internal(format!("failed to read export: {e}")))?;

    let ct = if filename.ends_with(".parquet") {
        "application/vnd.apache.parquet"
    } else {
        "application/zstd"
    };

    let _ = state.auth.record_export_download(&authed.user.user_id);
    state.auth.record_audit(
        Some(&authed.user.user_id),
        Some(&authed.key_id),
        "export_download",
        Some(&filename),
        200,
    );

    Ok((
        StatusCode::OK,
        [
            (header::CONTENT_TYPE, ct.to_string()),
            (
                header::CONTENT_DISPOSITION,
                format!("attachment; filename=\"{filename}\""),
            ),
        ],
        bytes,
    )
        .into_response())
}

/// Serve auto-generated OpenAPI 3.1 JSON specification.
pub async fn openapi_json() -> Json<utoipa::openapi::OpenApi> {
    Json(ApiDoc::openapi())
}

/// Serve interactive Scalar API Explorer at `/docs`.
pub async fn scalar_docs() -> Html<&'static str> {
    Html(
        r#"<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8"/>
  <meta name="viewport" content="width=device-width, initial-scale=1"/>
  <title>Corpus-DB v2 API Documentation</title>
</head>
<body>
  <script id="api-reference" data-url="/api/v1/openapi.json"></script>
  <script src="https://cdn.jsdelivr.net/npm/@scalar/api-reference"></script>
</body>
</html>"#,
    )
}
