use axum::Json;
use axum::extract::{Path, Query, State};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Redirect, Response};
use axum_extra::extract::cookie::{Cookie, CookieJar, SameSite};
use serde::{Deserialize, Serialize};

use crate::auth::UserRecord;
use crate::error::ApiError;
use crate::state::AppState;

pub const SESSION_COOKIE: &str = "cdb_session";

pub fn current_session_user(state: &AppState, jar: &CookieJar) -> Option<UserRecord> {
    let token = jar.get(SESSION_COOKIE)?.value();
    state.auth.verify_session(token).ok().flatten()
}

fn build_session_cookie(token: String, secure: bool) -> Cookie<'static> {
    Cookie::build((SESSION_COOKIE, token))
        .path("/")
        .http_only(true)
        .same_site(SameSite::Lax)
        .secure(secure)
        .build()
}

fn is_https(base_url: &str) -> bool {
    base_url.starts_with("https://")
}

/// Start ORCID OAuth2 authorization code flow.
pub async fn login_orcid(State(state): State<AppState>) -> Result<Response, ApiError> {
    let client_id = state.config.orcid_client_id.as_deref().ok_or_else(|| {
        ApiError::bad_request(
            "ORCID OAuth is not configured on this server (missing ORCID_CLIENT_ID)",
        )
    })?;
    let csrf_state = state.auth.create_oauth_state("orcid", Some("/account"))?;
    let redirect_uri = format!(
        "{}/auth/callback/orcid",
        state.config.public_base_url.trim_end_matches('/')
    );
    let host = if state.config.orcid_sandbox {
        "https://sandbox.orcid.org"
    } else {
        "https://orcid.org"
    };
    let authorize_url = format!(
        "{host}/oauth/authorize?client_id={}&response_type=code&scope=/authenticate&redirect_uri={}&state={}",
        urlencoding::encode(client_id),
        urlencoding::encode(&redirect_uri),
        urlencoding::encode(&csrf_state),
    );
    Ok(Redirect::temporary(&authorize_url).into_response())
}

/// Start GitHub OAuth2 authorization code flow.
pub async fn login_github(State(state): State<AppState>) -> Result<Response, ApiError> {
    let client_id = state.config.github_client_id.as_deref().ok_or_else(|| {
        ApiError::bad_request(
            "GitHub OAuth is not configured on this server (missing GITHUB_CLIENT_ID)",
        )
    })?;
    let csrf_state = state.auth.create_oauth_state("github", Some("/account"))?;
    let redirect_uri = format!(
        "{}/auth/callback/github",
        state.config.public_base_url.trim_end_matches('/')
    );
    let authorize_url = format!(
        "https://github.com/login/oauth/authorize?client_id={}&redirect_uri={}&scope=read:user%20user:email&state={}",
        urlencoding::encode(client_id),
        urlencoding::encode(&redirect_uri),
        urlencoding::encode(&csrf_state),
    );
    Ok(Redirect::temporary(&authorize_url).into_response())
}

#[derive(Debug, Deserialize)]
pub struct OAuthCallbackQuery {
    pub code: String,
    pub state: String,
}

#[derive(Debug, Deserialize)]
struct OrcidTokenResponse {
    orcid: String,
    name: Option<String>,
}

pub async fn callback_orcid(
    State(state): State<AppState>,
    jar: CookieJar,
    Query(q): Query<OAuthCallbackQuery>,
) -> Result<(CookieJar, Redirect), ApiError> {
    let oauth_state = state
        .auth
        .consume_oauth_state(&q.state, "orcid")?
        .ok_or_else(|| ApiError::unauthorized("invalid or expired OAuth state"))?;

    let client_id = state
        .config
        .orcid_client_id
        .as_deref()
        .ok_or_else(|| ApiError::internal("ORCID client_id missing"))?;
    let client_secret = state
        .config
        .orcid_client_secret
        .as_deref()
        .ok_or_else(|| ApiError::internal("ORCID client_secret missing"))?;

    let host = if state.config.orcid_sandbox {
        "https://sandbox.orcid.org"
    } else {
        "https://orcid.org"
    };
    let redirect_uri = format!(
        "{}/auth/callback/orcid",
        state.config.public_base_url.trim_end_matches('/')
    );

    let resp = state
        .http_client
        .post(format!("{host}/oauth/token"))
        .header("Accept", "application/json")
        .form(&[
            ("client_id", client_id),
            ("client_secret", client_secret),
            ("grant_type", "authorization_code"),
            ("code", q.code.as_str()),
            ("redirect_uri", redirect_uri.as_str()),
        ])
        .send()
        .await
        .map_err(|e| ApiError::internal(format!("ORCID token exchange failed: {e}")))?;

    if !resp.status().is_success() {
        return Err(ApiError::unauthorized("ORCID authorization code rejected"));
    }

    let token_data: OrcidTokenResponse = resp
        .json()
        .await
        .map_err(|e| ApiError::internal(format!("invalid ORCID response: {e}")))?;

    let display = token_data
        .name
        .filter(|n| !n.trim().is_empty())
        .unwrap_or_else(|| format!("ORCID {}", token_data.orcid));

    let user = state
        .auth
        .upsert_oauth_user("orcid", &token_data.orcid, &display, None, None)?;
    let session_token = state.auth.create_session(&user.user_id)?;
    let cookie = build_session_cookie(session_token, is_https(&state.config.public_base_url));
    let dest = oauth_state
        .redirect_to
        .unwrap_or_else(|| "/account".to_string());
    Ok((jar.add(cookie), Redirect::to(&dest)))
}

#[derive(Debug, Deserialize)]
struct GithubTokenResponse {
    access_token: String,
}

#[derive(Debug, Deserialize)]
struct GithubUserResponse {
    id: u64,
    login: String,
    name: Option<String>,
    email: Option<String>,
    company: Option<String>,
}

pub async fn callback_github(
    State(state): State<AppState>,
    jar: CookieJar,
    Query(q): Query<OAuthCallbackQuery>,
) -> Result<(CookieJar, Redirect), ApiError> {
    let oauth_state = state
        .auth
        .consume_oauth_state(&q.state, "github")?
        .ok_or_else(|| ApiError::unauthorized("invalid or expired OAuth state"))?;

    let client_id = state
        .config
        .github_client_id
        .as_deref()
        .ok_or_else(|| ApiError::internal("GitHub client_id missing"))?;
    let client_secret = state
        .config
        .github_client_secret
        .as_deref()
        .ok_or_else(|| ApiError::internal("GitHub client_secret missing"))?;

    let token_resp = state
        .http_client
        .post("https://github.com/login/oauth/access_token")
        .header("Accept", "application/json")
        .form(&[
            ("client_id", client_id),
            ("client_secret", client_secret),
            ("code", q.code.as_str()),
        ])
        .send()
        .await
        .map_err(|e| ApiError::internal(format!("GitHub token exchange failed: {e}")))?;

    if !token_resp.status().is_success() {
        return Err(ApiError::unauthorized("GitHub authorization code rejected"));
    }

    let tok: GithubTokenResponse = token_resp
        .json()
        .await
        .map_err(|e| ApiError::internal(format!("invalid GitHub token response: {e}")))?;

    let profile_resp = state
        .http_client
        .get("https://api.github.com/user")
        .bearer_auth(&tok.access_token)
        .header("Accept", "application/vnd.github+json")
        .send()
        .await
        .map_err(|e| ApiError::internal(format!("GitHub profile fetch failed: {e}")))?;

    if !profile_resp.status().is_success() {
        return Err(ApiError::unauthorized("GitHub profile fetch failed"));
    }

    let gh: GithubUserResponse = profile_resp
        .json()
        .await
        .map_err(|e| ApiError::internal(format!("invalid GitHub profile JSON: {e}")))?;

    let display = gh.name.filter(|s| !s.trim().is_empty()).unwrap_or(gh.login);
    let user = state.auth.upsert_oauth_user(
        "github",
        &gh.id.to_string(),
        &display,
        gh.email.as_deref(),
        gh.company.as_deref(),
    )?;
    let session_token = state.auth.create_session(&user.user_id)?;
    let cookie = build_session_cookie(session_token, is_https(&state.config.public_base_url));
    let dest = oauth_state
        .redirect_to
        .unwrap_or_else(|| "/account".to_string());
    Ok((jar.add(cookie), Redirect::to(&dest)))
}

#[derive(Debug, Deserialize)]
pub struct DevLoginRequest {
    pub provider: Option<String>,
    pub subject: String,
    pub display_name: String,
    pub email: Option<String>,
}

/// Dev/test-only mock login endpoint (strictly disabled unless `config.dev_auth_enabled == true`).
pub async fn dev_login(
    State(state): State<AppState>,
    jar: CookieJar,
    Json(req): Json<DevLoginRequest>,
) -> Result<(CookieJar, Json<UserRecord>), ApiError> {
    if !state.config.dev_auth_enabled {
        return Err(ApiError::not_found("route not found"));
    }
    let provider = req.provider.as_deref().unwrap_or("orcid");
    let user = state.auth.upsert_oauth_user(
        provider,
        &req.subject,
        &req.display_name,
        req.email.as_deref(),
        None,
    )?;
    let token = state.auth.create_session(&user.user_id)?;
    let cookie = build_session_cookie(token, is_https(&state.config.public_base_url));
    Ok((jar.add(cookie), Json(user)))
}

pub async fn logout(State(state): State<AppState>, jar: CookieJar) -> (CookieJar, Redirect) {
    if let Some(c) = jar.get(SESSION_COOKIE) {
        let _ = state.auth.delete_session(c.value());
    }
    let removal = Cookie::build((SESSION_COOKIE, "")).path("/").build();
    (jar.remove(removal), Redirect::to("/"))
}

pub async fn accept_pledge(
    State(state): State<AppState>,
    jar: CookieJar,
) -> Result<Response, ApiError> {
    let user = current_session_user(&state, &jar)
        .ok_or_else(|| ApiError::unauthorized("sign in required"))?;
    state.auth.accept_pledge(&user.user_id)?;
    state
        .auth
        .record_audit(Some(&user.user_id), None, "pledge_accepted", None, 200);
    Ok(Redirect::to("/account").into_response())
}

#[derive(Debug, Deserialize)]
pub struct CreateKeyForm {
    pub label: Option<String>,
}

#[derive(Debug, Serialize)]
pub struct IssuedKeyResponse {
    pub key_id: String,
    pub key_prefix: String,
    pub label: String,
    pub api_key: String,
}

pub async fn issue_api_key(
    State(state): State<AppState>,
    jar: CookieJar,
    axum::Form(form): axum::Form<CreateKeyForm>,
) -> Result<(StatusCode, Json<IssuedKeyResponse>), ApiError> {
    let user = current_session_user(&state, &jar)
        .ok_or_else(|| ApiError::unauthorized("sign in required"))?;
    if user.pledge_accepted_at.is_none() {
        return Err(ApiError::forbidden(
            "you must accept the non-LLM research use pledge before creating an API key",
        ));
    }
    let label = form.label.as_deref().unwrap_or("Research Key");
    let (rec, plaintext) = state.auth.create_api_key(&user.user_id, label)?;
    state.auth.record_audit(
        Some(&user.user_id),
        Some(&rec.key_id),
        "api_key_created",
        None,
        201,
    );
    Ok((
        StatusCode::CREATED,
        Json(IssuedKeyResponse {
            key_id: rec.key_id,
            key_prefix: rec.key_prefix,
            label: rec.label,
            api_key: plaintext,
        }),
    ))
}

pub async fn revoke_api_key(
    State(state): State<AppState>,
    jar: CookieJar,
    Path(key_id): Path<String>,
) -> Result<Response, ApiError> {
    let user = current_session_user(&state, &jar)
        .ok_or_else(|| ApiError::unauthorized("sign in required"))?;
    let revoked = state.auth.revoke_api_key(&user.user_id, &key_id)?;
    if !revoked {
        return Err(ApiError::not_found("API key not found"));
    }
    state.auth.record_audit(
        Some(&user.user_id),
        Some(&key_id),
        "api_key_revoked",
        None,
        200,
    );
    Ok(Redirect::to("/account").into_response())
}
