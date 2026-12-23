//! Corpus-DB v2 HTTP server: Axum REST API, sandboxed SPARQL, ORCID/GitHub OAuth2,
//! daily full-text download budgets, SIGHUP atomic snapshot reloads, and Askama+HTMX Web UI.

pub mod api;
pub mod auth;
pub mod config;
pub mod error;
pub mod examples;
pub mod oauth;
pub mod ratelimit;
pub mod sparql;
pub mod state;
pub mod web;

use std::net::SocketAddr;

use anyhow::Result;
use axum::Router;
use axum::http::{HeaderName, HeaderValue};
use axum::routing::{get, post};
use tower_http::compression::CompressionLayer;
use tower_http::cors::CorsLayer;
use tower_http::set_header::SetResponseHeaderLayer;
use tower_http::trace::TraceLayer;
use tracing::{error, info};

pub use config::ServerConfig;
pub use state::AppState;

pub fn version() -> &'static str {
    env!("CARGO_PKG_VERSION")
}

/// Construct the complete Axum router (reusable by both binary and integration tests).
pub fn build_router(state: AppState) -> Router {
    let tdm_header = HeaderName::from_static("tdm-reservation");
    let tdm_value = HeaderValue::from_static("1");

    let mut router = Router::new()
        // Public Web UI (Askama + HTMX)
        .route("/", get(web::home_page))
        .route("/about", get(web::about_page))
        .route("/stats", get(web::stats_page))
        .route("/subcorpora", get(web::subcorpora_page))
        .route("/subcorpora/{slug}", get(web::subcorpus_page))
        .route("/map", get(web::map_page))
        .route("/search", get(web::search_page))
        .route("/partials/search", get(web::partial_search))
        .route("/browse", get(web::browse_page))
        .route("/partials/works", get(web::partial_works))
        .route("/works/{work_id}", get(web::work_page))
        .route("/sparql", get(web::sparql_page))
        .route("/account", get(web::account_page))
        .route("/docs", get(api::scalar_docs))
        .route("/static/style.css", get(web::stylesheet))
        .route("/portraits/{filename}", get(api::get_author_portrait))
        .route("/robots.txt", get(web::robots_txt))
        .route("/favicon.svg", get(web::favicon_svg))
        .route("/favicon.ico", get(web::favicon_svg))
        // OAuth2 & Account management
        .route("/auth/login/orcid", get(oauth::login_orcid))
        .route("/auth/callback/orcid", get(oauth::callback_orcid))
        .route("/auth/login/github", get(oauth::login_github))
        .route("/auth/callback/github", get(oauth::callback_github))
        .route("/auth/dev-login", post(oauth::dev_login))
        .route("/auth/logout", post(oauth::logout))
        .route("/account/pledge", post(oauth::accept_pledge))
        .route("/account/keys", post(oauth::issue_api_key))
        .route("/account/keys/{key_id}/revoke", post(oauth::revoke_api_key))
        // Greenfield REST API v1
        .route("/api/v1/health", get(api::health))
        .route("/api/v1/openapi.json", get(api::openapi_json))
        .route("/api/v1/works", get(api::list_works))
        .route("/api/v1/works/{work_id}", get(api::get_work))
        .route(
            "/api/v1/works/{work_id}/best",
            get(api::get_work_best_manifestation),
        )
        .route("/api/v1/works/{work_id}/text", get(api::get_work_text))
        .route("/api/v1/works/{work_id}/html", get(api::get_work_html))
        .route(
            "/api/v1/works/{work_id}/chapters",
            get(api::get_work_chapters),
        )
        .route("/api/v1/works/{work_id}/tei", get(api::get_work_tei))
        .route(
            "/api/v1/works/{work_id}/annotations",
            get(api::get_work_annotations),
        )
        .route("/api/v1/works/{work_id}/conllu", get(api::get_work_conllu))
        .route(
            "/api/v1/works/{work_id}/entities",
            get(api::get_work_entities),
        )
        .route("/api/v1/works/{work_id}/similar", get(api::similar_works))
        .route(
            "/api/v1/stylometry/authors",
            get(api::get_author_stylometry),
        )
        .route(
            "/api/v1/stylometry/anonymous-forensics",
            get(api::get_anonymous_forensics),
        )
        .route(
            "/api/v1/stylometry/string-of-pearls",
            get(api::get_string_of_pearls_stylometry),
        )
        .route(
            "/api/v1/stylometry/henry-james",
            get(api::get_henry_james_stylometry),
        )
        .route("/api/v1/subcorpora", get(api::list_subcorpora))
        .route("/api/v1/subcorpora/{slug}", get(api::get_subcorpus))
        .route("/api/v1/subcorpora/{slug}/geo", get(api::get_subcorpus_geo))
        .route("/api/v1/map/subsets", get(api::list_map_subsets))
        .route("/api/v1/map/points", get(api::get_map_points))
        .route("/api/v1/manifestations/{id}", get(api::get_manifestation))
        .route(
            "/api/v1/manifestations/{id}/text",
            get(api::get_manifestation_text),
        )
        .route(
            "/api/v1/manifestations/{id}/html",
            get(api::get_manifestation_html),
        )
        .route(
            "/api/v1/manifestations/{id}/chapters",
            get(api::get_manifestation_chapters),
        )
        .route(
            "/api/v1/manifestations/{id}/chapters/{idx}",
            get(api::get_manifestation_chapter_by_idx),
        )
        .route(
            "/api/v1/manifestations/{id}/tei",
            get(api::get_manifestation_tei),
        )
        .route(
            "/api/v1/manifestations/{id}/annotations",
            get(api::get_manifestation_annotations),
        )
        .route(
            "/api/v1/manifestations/{id}/conllu",
            get(api::get_manifestation_conllu),
        )
        .route(
            "/api/v1/manifestations/{id}/entities",
            get(api::get_manifestation_entities),
        )
        .route("/api/v1/search", get(api::search_kwic))
        .route("/api/v1/facets/{field}", get(api::get_facets))
        .route("/api/v1/stats/charts", get(api::get_stats_charts))
        .route("/api/v1/sparql", post(api::post_sparql))
        .route("/api/v1/exports", get(api::list_exports))
        .route("/api/v1/exports/{filename}", get(api::download_export));

    if state.config.enable_examples {
        router = router
            .route("/examples", get(web::examples_page))
            .route("/examples/{slug}", get(web::example_page));
    }

    router
        .layer(SetResponseHeaderLayer::overriding(tdm_header, tdm_value))
        .layer(CompressionLayer::new())
        .layer(CorsLayer::permissive())
        .layer(TraceLayer::new_for_http())
        .with_state(state)
}

/// Start the HTTP server with SIGHUP atomic snapshot reload and graceful shutdown on SIGTERM/SIGINT.
pub async fn serve(config: ServerConfig) -> Result<()> {
    let bind: SocketAddr = config.bind;
    let state = AppState::initialize(config)?;
    state.spawn_cache_warmup();
    let reload_state = state.clone();

    // Spawn SIGHUP watcher for zero-downtime blue/green snapshot reloads on Unix.
    #[cfg(unix)]
    tokio::spawn(async move {
        use tokio::signal::unix::{SignalKind, signal};
        let Ok(mut sighup) = signal(SignalKind::hangup()) else {
            return;
        };
        while sighup.recv().await.is_some() {
            match reload_state.reload_snapshot() {
                Ok(id) => {
                    info!(snapshot_id = %id, "SIGHUP snapshot reload complete");
                    reload_state.spawn_cache_warmup();
                }
                Err(e) => {
                    error!(error = %e, "SIGHUP snapshot reload failed; keeping previous snapshot")
                }
            }
        }
    });

    let app = build_router(state);
    let listener = tokio::net::TcpListener::bind(bind).await?;
    info!(%bind, "corpus-server listening");

    axum::serve(listener, app)
        .with_graceful_shutdown(shutdown_signal())
        .await?;
    Ok(())
}

async fn shutdown_signal() {
    let ctrl_c = async {
        let _ = tokio::signal::ctrl_c().await;
    };
    #[cfg(unix)]
    let terminate = async {
        use tokio::signal::unix::{SignalKind, signal};
        if let Ok(mut sigterm) = signal(SignalKind::terminate()) {
            let _ = sigterm.recv().await;
        }
    };
    #[cfg(not(unix))]
    let terminate = std::future::pending::<()>();

    tokio::select! {
        _ = ctrl_c => {},
        _ = terminate => {},
    }
    info!("shutdown signal received, draining connections");
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use axum::body::Body;
    use axum::http::{Request, StatusCode, header};
    use corpus_ingest::{BuildConfig, GutenbergAdapter, build_snapshot};
    use http_body_util::BodyExt;
    use tempfile::TempDir;
    use tower::ServiceExt;

    use super::*;

    fn fixtures_dir() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("..")
            .join("..")
            .join("fixtures")
    }

    fn setup_test_app(daily_limit: i64) -> (TempDir, AppState, Router) {
        let tmp = TempDir::new().expect("tempdir");
        let snap_dir = tmp.path().join("snapshot");
        let auth_db = tmp.path().join("state/auth.sqlite");

        let fixtures = fixtures_dir();
        let mut build_cfg = BuildConfig::new(&snap_dir);
        build_cfg.snapshot_id = "server-test-001".to_string();
        build_cfg.wikidata_path = Some(fixtures.join("enrichment/wikidata_sample.ndjson"));
        build_cfg.openlibrary_path =
            Some(fixtures.join("enrichment/openlibrary_works_sample.tsv.gz"));

        let adapter = GutenbergAdapter;
        build_snapshot(&[(&adapter, &fixtures.join("pg"))], &build_cfg).expect("build snapshot");

        let mut cfg = ServerConfig::for_testing(snap_dir, auth_db);
        cfg.default_daily_download_limit = daily_limit;
        let state = AppState::initialize(cfg).expect("init state");
        let router = build_router(state.clone());
        (tmp, state, router)
    }

    async fn body_string(resp: axum::response::Response) -> String {
        let bytes = resp.into_body().collect().await.unwrap().to_bytes();
        String::from_utf8(bytes.to_vec()).unwrap()
    }

    #[tokio::test]
    async fn full_api_auth_quota_sparql_and_webui_integration() {
        let (_tmp, _state, app) = setup_test_app(2);

        // 1. Health check
        let resp = app
            .clone()
            .oneshot(Request::get("/api/v1/health").body(Body::empty()).unwrap())
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::OK);
        assert_eq!(resp.headers().get("tdm-reservation").unwrap(), "1");
        let health: serde_json::Value = serde_json::from_str(&body_string(resp).await).unwrap();
        assert_eq!(health["work_count"], 12);

        // 2. Missing work -> clean 404 JSON (no panics!)
        let resp = app
            .clone()
            .oneshot(
                Request::get("/api/v1/works/w:does-not-exist")
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::NOT_FOUND);
        let err: serde_json::Value = serde_json::from_str(&body_string(resp).await).unwrap();
        assert_eq!(err["error"]["code"], "not_found");

        // 3. Work JSON-LD content negotiation
        let resp = app
            .clone()
            .oneshot(
                Request::get("/api/v1/works/wd:Q170583")
                    .header(header::ACCEPT, "application/ld+json")
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::OK);
        let ld: serde_json::Value = serde_json::from_str(&body_string(resp).await).unwrap();
        assert_eq!(ld["@type"], "Book");
        assert_eq!(ld["name"], "Pride and Prejudice");

        // 4. Malformed FTS5 query -> clean 400 JSON
        let resp = app
            .clone()
            .oneshot(
                Request::get("/api/v1/search?q=***:::")
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::BAD_REQUEST);

        // 5. Valid KWIC search -> 200 with snippet
        let resp = app
            .clone()
            .oneshot(
                Request::get("/api/v1/search?q=Netherfield")
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::OK);
        let hits: serde_json::Value = serde_json::from_str(&body_string(resp).await).unwrap();
        assert_eq!(hits.as_array().unwrap().len(), 1);

        // 6. Unauthenticated full-text rejected with 401
        let resp = app
            .clone()
            .oneshot(
                Request::get("/api/v1/manifestations/pg:1342/text")
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::UNAUTHORIZED);

        // 7. Dev OAuth mock login -> accept pledge -> issue API key
        let resp = app
            .clone()
            .oneshot(
                Request::post("/auth/dev-login")
                    .header(header::CONTENT_TYPE, "application/json")
                    .body(Body::from(
                        r#"{"provider":"orcid","subject":"0000-0002-1234-5678","display_name":"Dr. Ada Lovelace"}"#,
                    ))
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::OK);
        let set_cookie = resp
            .headers()
            .get(header::SET_COOKIE)
            .unwrap()
            .to_str()
            .unwrap()
            .split(';')
            .next()
            .unwrap()
            .to_string();

        // Issuing key BEFORE pledge -> 403
        let resp = app
            .clone()
            .oneshot(
                Request::post("/account/keys")
                    .header(header::COOKIE, &set_cookie)
                    .header(header::CONTENT_TYPE, "application/x-www-form-urlencoded")
                    .body(Body::from("label=test"))
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::FORBIDDEN);

        // Accept pledge
        let resp = app
            .clone()
            .oneshot(
                Request::post("/account/pledge")
                    .header(header::COOKIE, &set_cookie)
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::SEE_OTHER);

        // Issue API key
        let resp = app
            .clone()
            .oneshot(
                Request::post("/account/keys")
                    .header(header::COOKIE, &set_cookie)
                    .header(header::CONTENT_TYPE, "application/x-www-form-urlencoded")
                    .body(Body::from("label=Dissertation"))
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(resp.status(), StatusCode::CREATED);
        let key_json: serde_json::Value = serde_json::from_str(&body_string(resp).await).unwrap();
        let api_key = key_json["api_key"].as_str().unwrap().to_string();
        assert!(api_key.starts_with("cdb_live_"));

        // 8. Daily full-text download budget enforcement (limit = 2)
        let r1 = app
            .clone()
            .oneshot(
                Request::get("/api/v1/manifestations/pg:1342/text")
                    .header("X-API-Key", &api_key)
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(r1.status(), StatusCode::OK);
        assert_eq!(r1.headers().get("x-daily-budget-remaining").unwrap(), "1");
        assert!(body_string(r1).await.contains("universally acknowledged"));

        let r2 = app
            .clone()
            .oneshot(
                Request::get("/api/v1/manifestations/pg:1342/chapters")
                    .header(header::AUTHORIZATION, format!("Bearer {api_key}"))
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(r2.status(), StatusCode::OK);
        assert_eq!(r2.headers().get("x-daily-budget-remaining").unwrap(), "0");

        // 3rd request MUST hit 429 Too Many Requests!
        let r3 = app
            .clone()
            .oneshot(
                Request::get("/api/v1/manifestations/pg:1342/html")
                    .header("X-API-Key", &api_key)
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(r3.status(), StatusCode::TOO_MANY_REQUESTS);

        // 9. Sandboxed SPARQL: valid query succeeds, SERVICE blocked with 403, UPDATE blocked with 400
        let sp_ok = app
            .clone()
            .oneshot(
                Request::post("/api/v1/sparql")
                    .header("X-API-Key", &api_key)
                    .header(header::CONTENT_TYPE, "application/sparql-query")
                    .body(Body::from(
                        "PREFIX dcterms: <http://purl.org/dc/terms/> SELECT ?t WHERE { GRAPH <urn:corpus:canonical> { ?w dcterms:title ?t } } LIMIT 5",
                    ))
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(sp_ok.status(), StatusCode::OK);
        assert!(body_string(sp_ok).await.contains("bindings"));

        let sp_svc = app
            .clone()
            .oneshot(
                Request::post("/api/v1/sparql")
                    .header("X-API-Key", &api_key)
                    .header(header::CONTENT_TYPE, "application/sparql-query")
                    .body(Body::from(
                        "SELECT * WHERE { SERVICE <http://example.org/sparql> { ?s ?p ?o } }",
                    ))
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(sp_svc.status(), StatusCode::FORBIDDEN);

        let sp_upd = app
            .clone()
            .oneshot(
                Request::post("/api/v1/sparql")
                    .header("X-API-Key", &api_key)
                    .header(header::CONTENT_TYPE, "application/sparql-query")
                    .body(Body::from("DROP ALL"))
                    .unwrap(),
            )
            .await
            .unwrap();
        assert_eq!(sp_upd.status(), StatusCode::BAD_REQUEST);

        // 10. OpenAPI 3.1 + Scalar Docs + Web UI & HTMX partial checks
        for path in [
            "/api/v1/openapi.json",
            "/api/v1/stats/charts",
            "/api/v1/subcorpora",
            "/api/v1/subcorpora/british-novels",
            "/api/v1/subcorpora/harvard-classics",
            "/api/v1/map/subsets",
            "/api/v1/works/wd:Q170583/similar",
            "/api/v1/stylometry/authors",
            "/api/v1/stylometry/anonymous-forensics",
            "/docs",
            "/",
            "/about",
            "/stats",
            "/subcorpora",
            "/subcorpora/harvard-classics",
            "/subcorpora/british-novels",
            "/map",
            "/search?q=Netherfield",
            "/partials/search?q=Netherfield",
            "/browse",
            "/browse?q=Austen",
            "/partials/works?lcsh=Gothic&year_min=&year_max=",
            "/partials/works?lcc=PR",
            "/works/wd:Q170583",
            "/sparql",
            "/account",
            "/static/style.css",
            "/robots.txt",
        ] {
            let resp = app
                .clone()
                .oneshot(Request::get(path).body(Body::empty()).unwrap())
                .await
                .unwrap();
            assert_eq!(resp.status(), StatusCode::OK, "route {path} failed");
        }
    }

    #[tokio::test]
    async fn concurrent_requests_and_atomic_snapshot_reload() {
        let (_tmp, state, app) = setup_test_app(100);

        // Fire 32 concurrent requests mixing valid works, missing 404s, searches, and reload
        let mut handles = Vec::new();
        for i in 0..32 {
            let app_clone = app.clone();
            handles.push(tokio::spawn(async move {
                let uri = match i % 4 {
                    0 => "/api/v1/works?lcc=PR",
                    1 => "/api/v1/works/w:missing-concurrent",
                    2 => "/api/v1/search?q=London",
                    _ => "/api/v1/health",
                };
                let resp = app_clone
                    .oneshot(Request::get(uri).body(Body::empty()).unwrap())
                    .await
                    .unwrap();
                let expected = if i % 4 == 1 {
                    StatusCode::NOT_FOUND
                } else {
                    StatusCode::OK
                };
                assert_eq!(resp.status(), expected, "concurrent request {i} ({uri})");
            }));
        }

        // Trigger atomic snapshot reload concurrently with live traffic
        let reloaded_id = state.reload_snapshot().expect("atomic reload");
        assert_eq!(reloaded_id, "server-test-001");

        for h in handles {
            h.await.expect("task join");
        }
    }
}
