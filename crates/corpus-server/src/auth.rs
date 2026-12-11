use std::path::Path;

use anyhow::{Context, Result};
use chrono::{Duration, Utc};
use r2d2::Pool;
use r2d2_sqlite::SqliteConnectionManager;
use rand::RngCore;
use rusqlite::{OptionalExtension, params};
use serde::Serialize;
use sha2::{Digest, Sha256};
use uuid::Uuid;

pub const AUTH_STATE_SCHEMA: &str = include_str!("../../../migrations/auth_state.sql");

#[derive(Debug, Clone, Serialize)]
pub struct UserRecord {
    pub user_id: String,
    pub provider: String,
    pub provider_subject: String,
    pub display_name: String,
    pub email: Option<String>,
    pub affiliation: Option<String>,
    pub pledge_accepted_at: Option<String>,
    pub is_admin: bool,
    pub is_active: bool,
    pub daily_download_limit: i64,
    pub rate_limit_rpm: u32,
    pub created_at: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct ApiKeyRecord {
    pub key_id: String,
    pub user_id: String,
    pub key_prefix: String,
    pub label: String,
    pub created_at: String,
    pub last_used_at: Option<String>,
    pub revoked_at: Option<String>,
}

#[derive(Debug, Clone)]
pub struct AuthenticatedKey {
    pub key_id: String,
    pub user: UserRecord,
}

#[derive(Debug, Clone, Copy, Serialize)]
pub struct QuotaStatus {
    pub used: i64,
    pub limit: i64,
    pub remaining: i64,
}

#[derive(Debug, Clone, Copy, Serialize)]
pub struct DailyUsage {
    pub fulltext_downloads: i64,
    pub sparql_queries: i64,
    pub export_downloads: i64,
}

#[derive(Debug, Clone)]
pub struct OAuthStateRecord {
    pub provider: String,
    pub redirect_to: Option<String>,
}

/// Stateful authentication, API key, and daily quota store (`state/auth.sqlite`).
#[derive(Clone)]
pub struct AuthStore {
    pool: Pool<SqliteConnectionManager>,
    default_daily_limit: i64,
}

impl AuthStore {
    pub fn open(path: &Path, default_daily_limit: i64) -> Result<Self> {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent)
                .with_context(|| format!("failed to create auth state dir {}", parent.display()))?;
        }
        let manager = SqliteConnectionManager::file(path).with_init(|conn| {
            conn.execute_batch(
                "PRAGMA foreign_keys = ON;
                 PRAGMA journal_mode = WAL;
                 PRAGMA busy_timeout = 5000;",
            )
        });
        let pool = Pool::builder().max_size(8).build(manager)?;
        {
            let conn = pool.get()?;
            conn.execute_batch(AUTH_STATE_SCHEMA)?;
        }
        Ok(Self {
            pool,
            default_daily_limit,
        })
    }

    pub fn upsert_oauth_user(
        &self,
        provider: &str,
        provider_subject: &str,
        display_name: &str,
        email: Option<&str>,
        affiliation: Option<&str>,
    ) -> Result<UserRecord> {
        let now = Utc::now().to_rfc3339();
        let conn = self.pool.get()?;
        let existing: Option<String> = conn
            .query_row(
                "SELECT user_id FROM users WHERE provider = ?1 AND provider_subject = ?2",
                params![provider, provider_subject],
                |r| r.get(0),
            )
            .optional()?;

        let user_id = if let Some(uid) = existing {
            conn.execute(
                "UPDATE users SET display_name = ?1, email = COALESCE(?2, email),
                 affiliation = COALESCE(?3, affiliation), updated_at = ?4
                 WHERE user_id = ?5",
                params![display_name, email, affiliation, now, uid],
            )?;
            uid
        } else {
            let uid = Uuid::new_v4().to_string();
            conn.execute(
                "INSERT INTO users (
                    user_id, provider, provider_subject, display_name, email, affiliation,
                    daily_download_limit, rate_limit_rpm, created_at, updated_at
                 ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, 120, ?8, ?8)",
                params![
                    uid,
                    provider,
                    provider_subject,
                    display_name,
                    email,
                    affiliation,
                    self.default_daily_limit,
                    now,
                ],
            )?;
            uid
        };

        self.get_user(&user_id)?
            .context("upserted user disappeared")
    }

    pub fn get_user(&self, user_id: &str) -> Result<Option<UserRecord>> {
        let conn = self.pool.get()?;
        let user = conn
            .query_row(
                "SELECT user_id, provider, provider_subject, display_name, email, affiliation,
                        pledge_accepted_at, is_admin, is_active, daily_download_limit,
                        rate_limit_rpm, created_at
                 FROM users WHERE user_id = ?1",
                params![user_id],
                row_to_user,
            )
            .optional()?;
        Ok(user)
    }

    pub fn list_users(&self) -> Result<Vec<UserRecord>> {
        let conn = self.pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT user_id, provider, provider_subject, display_name, email, affiliation,
                    pledge_accepted_at, is_admin, is_active, daily_download_limit,
                    rate_limit_rpm, created_at
             FROM users ORDER BY created_at DESC",
        )?;
        let rows = stmt
            .query_map([], row_to_user)?
            .collect::<std::result::Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    pub fn accept_pledge(&self, user_id: &str) -> Result<()> {
        let now = Utc::now().to_rfc3339();
        let conn = self.pool.get()?;
        conn.execute(
            "UPDATE users SET pledge_accepted_at = COALESCE(pledge_accepted_at, ?1), updated_at = ?1
             WHERE user_id = ?2",
            params![now, user_id],
        )?;
        Ok(())
    }

    pub fn set_user_quota(&self, user_id: &str, daily_limit: i64, rpm: u32) -> Result<bool> {
        let now = Utc::now().to_rfc3339();
        let conn = self.pool.get()?;
        let updated = conn.execute(
            "UPDATE users SET daily_download_limit = ?1, rate_limit_rpm = ?2, updated_at = ?3
             WHERE user_id = ?4",
            params![daily_limit, i64::from(rpm), now, user_id],
        )?;
        Ok(updated > 0)
    }

    pub fn create_oauth_state(&self, provider: &str, redirect_to: Option<&str>) -> Result<String> {
        let state = random_hex(24);
        let expires = (Utc::now() + Duration::minutes(15)).to_rfc3339();
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO oauth_states (state, provider, redirect_to, expires_at)
             VALUES (?1, ?2, ?3, ?4)",
            params![state, provider, redirect_to, expires],
        )?;
        Ok(state)
    }

    pub fn consume_oauth_state(
        &self,
        state: &str,
        expected_provider: &str,
    ) -> Result<Option<OAuthStateRecord>> {
        let conn = self.pool.get()?;
        let now = Utc::now().to_rfc3339();
        let rec: Option<(String, Option<String>, String)> = conn
            .query_row(
                "SELECT provider, redirect_to, expires_at FROM oauth_states WHERE state = ?1",
                params![state],
                |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
            )
            .optional()?;

        conn.execute("DELETE FROM oauth_states WHERE state = ?1", params![state])?;

        match rec {
            Some((prov, redirect_to, expires_at))
                if prov == expected_provider && expires_at > now =>
            {
                Ok(Some(OAuthStateRecord {
                    provider: prov,
                    redirect_to,
                }))
            }
            _ => Ok(None),
        }
    }

    pub fn create_session(&self, user_id: &str) -> Result<String> {
        let token = random_hex(32);
        let hash = sha256_hex(&token);
        let now = Utc::now();
        let expires = now + Duration::days(14);
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO sessions (session_token_hash, user_id, expires_at, created_at)
             VALUES (?1, ?2, ?3, ?4)",
            params![hash, user_id, expires.to_rfc3339(), now.to_rfc3339()],
        )?;
        Ok(token)
    }

    pub fn verify_session(&self, token: &str) -> Result<Option<UserRecord>> {
        let hash = sha256_hex(token);
        let now = Utc::now().to_rfc3339();
        let conn = self.pool.get()?;
        let user = conn
            .query_row(
                "SELECT u.user_id, u.provider, u.provider_subject, u.display_name, u.email,
                        u.affiliation, u.pledge_accepted_at, u.is_admin, u.is_active,
                        u.daily_download_limit, u.rate_limit_rpm, u.created_at
                 FROM sessions s
                 JOIN users u ON u.user_id = s.user_id
                 WHERE s.session_token_hash = ?1 AND s.expires_at > ?2 AND u.is_active = 1",
                params![hash, now],
                row_to_user,
            )
            .optional()?;
        Ok(user)
    }

    pub fn delete_session(&self, token: &str) -> Result<()> {
        let hash = sha256_hex(token);
        let conn = self.pool.get()?;
        conn.execute(
            "DELETE FROM sessions WHERE session_token_hash = ?1",
            params![hash],
        )?;
        Ok(())
    }

    /// Issue a new API key. The plaintext secret is returned ONLY once at creation time;
    /// only its SHA-256 hash and non-sensitive prefix are persisted.
    pub fn create_api_key(&self, user_id: &str, label: &str) -> Result<(ApiKeyRecord, String)> {
        let secret_hex = random_hex(32);
        let plaintext = format!("cdb_live_{secret_hex}");
        let prefix = plaintext[..17].to_string(); // "cdb_live_" + 8 hex chars
        let key_hash = sha256_hex(&plaintext);
        let key_id = Uuid::new_v4().to_string();
        let now = Utc::now().to_rfc3339();
        let clean_label = if label.trim().is_empty() {
            "Default Research Key".to_string()
        } else {
            label.trim().chars().take(80).collect()
        };

        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO api_keys (key_id, user_id, key_prefix, key_hash, label, created_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
            params![key_id, user_id, prefix, key_hash, clean_label, now],
        )?;

        let rec = ApiKeyRecord {
            key_id,
            user_id: user_id.to_string(),
            key_prefix: prefix,
            label: clean_label,
            created_at: now,
            last_used_at: None,
            revoked_at: None,
        };
        Ok((rec, plaintext))
    }

    pub fn list_api_keys(&self, user_id: &str) -> Result<Vec<ApiKeyRecord>> {
        let conn = self.pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT key_id, user_id, key_prefix, label, created_at, last_used_at, revoked_at
             FROM api_keys WHERE user_id = ?1 ORDER BY created_at DESC",
        )?;
        let rows = stmt
            .query_map(params![user_id], row_to_api_key)?
            .collect::<std::result::Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    pub fn list_all_api_keys(&self) -> Result<Vec<ApiKeyRecord>> {
        let conn = self.pool.get()?;
        let mut stmt = conn.prepare(
            "SELECT key_id, user_id, key_prefix, label, created_at, last_used_at, revoked_at
             FROM api_keys ORDER BY created_at DESC",
        )?;
        let rows = stmt
            .query_map([], row_to_api_key)?
            .collect::<std::result::Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    pub fn revoke_api_key(&self, user_id: &str, key_id: &str) -> Result<bool> {
        let now = Utc::now().to_rfc3339();
        let conn = self.pool.get()?;
        let n = conn.execute(
            "UPDATE api_keys SET revoked_at = COALESCE(revoked_at, ?1)
             WHERE key_id = ?2 AND user_id = ?3",
            params![now, key_id, user_id],
        )?;
        Ok(n > 0)
    }

    pub fn admin_revoke_key(&self, key_id: &str) -> Result<bool> {
        let now = Utc::now().to_rfc3339();
        let conn = self.pool.get()?;
        let n = conn.execute(
            "UPDATE api_keys SET revoked_at = COALESCE(revoked_at, ?1)
             WHERE key_id = ?2 OR key_prefix = ?2",
            params![now, key_id],
        )?;
        Ok(n > 0)
    }

    /// Authenticate a presented bearer/header API key.
    pub fn authenticate_api_key(&self, raw_key: &str) -> Result<Option<AuthenticatedKey>> {
        let trimmed = raw_key.trim();
        if trimmed.is_empty() {
            return Ok(None);
        }
        let key_hash = sha256_hex(trimmed);
        let conn = self.pool.get()?;
        let found: Option<(String, UserRecord)> = conn
            .query_row(
                "SELECT k.key_id, u.user_id, u.provider, u.provider_subject, u.display_name,
                        u.email, u.affiliation, u.pledge_accepted_at, u.is_admin, u.is_active,
                        u.daily_download_limit, u.rate_limit_rpm, u.created_at
                 FROM api_keys k
                 JOIN users u ON u.user_id = k.user_id
                 WHERE k.key_hash = ?1 AND k.revoked_at IS NULL AND u.is_active = 1",
                params![key_hash],
                |row| {
                    let key_id: String = row.get(0)?;
                    let user = UserRecord {
                        user_id: row.get(1)?,
                        provider: row.get(2)?,
                        provider_subject: row.get(3)?,
                        display_name: row.get(4)?,
                        email: row.get(5)?,
                        affiliation: row.get(6)?,
                        pledge_accepted_at: row.get(7)?,
                        is_admin: row.get::<_, i32>(8)? != 0,
                        is_active: row.get::<_, i32>(9)? != 0,
                        daily_download_limit: row.get(10)?,
                        rate_limit_rpm: row.get::<_, i64>(11)?.max(1) as u32,
                        created_at: row.get(12)?,
                    };
                    Ok((key_id, user))
                },
            )
            .optional()?;

        if let Some((ref key_id, _)) = found {
            let now = Utc::now().to_rfc3339();
            let _ = conn.execute(
                "UPDATE api_keys SET last_used_at = ?1 WHERE key_id = ?2",
                params![now, key_id],
            );
        }

        Ok(found.map(|(key_id, user)| AuthenticatedKey { key_id, user }))
    }

    /// Atomically consume 1 unit of a user's daily full-text download budget.
    /// Returns `Ok(Some(status))` if allowed, or `Ok(None)` if the daily budget is exhausted.
    pub fn consume_fulltext_budget(
        &self,
        user_id: &str,
        daily_limit: i64,
    ) -> Result<Option<QuotaStatus>> {
        let today = Utc::now().format("%Y-%m-%d").to_string();
        let mut conn = self.pool.get()?;
        let tx = conn.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;

        tx.execute(
            "INSERT OR IGNORE INTO daily_usage (user_id, usage_date, fulltext_downloads, sparql_queries, export_downloads)
             VALUES (?1, ?2, 0, 0, 0)",
            params![user_id, today],
        )?;

        let current: i64 = tx.query_row(
            "SELECT fulltext_downloads FROM daily_usage WHERE user_id = ?1 AND usage_date = ?2",
            params![user_id, today],
            |r| r.get(0),
        )?;

        if current >= daily_limit {
            tx.commit()?;
            return Ok(None);
        }

        let next = current + 1;
        tx.execute(
            "UPDATE daily_usage SET fulltext_downloads = ?1 WHERE user_id = ?2 AND usage_date = ?3",
            params![next, user_id, today],
        )?;
        tx.commit()?;

        Ok(Some(QuotaStatus {
            used: next,
            limit: daily_limit,
            remaining: (daily_limit - next).max(0),
        }))
    }

    pub fn record_sparql_query(&self, user_id: &str) -> Result<()> {
        let today = Utc::now().format("%Y-%m-%d").to_string();
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO daily_usage (user_id, usage_date, fulltext_downloads, sparql_queries, export_downloads)
             VALUES (?1, ?2, 0, 1, 0)
             ON CONFLICT(user_id, usage_date) DO UPDATE SET sparql_queries = sparql_queries + 1",
            params![user_id, today],
        )?;
        Ok(())
    }

    pub fn record_export_download(&self, user_id: &str) -> Result<()> {
        let today = Utc::now().format("%Y-%m-%d").to_string();
        let conn = self.pool.get()?;
        conn.execute(
            "INSERT INTO daily_usage (user_id, usage_date, fulltext_downloads, sparql_queries, export_downloads)
             VALUES (?1, ?2, 0, 0, 1)
             ON CONFLICT(user_id, usage_date) DO UPDATE SET export_downloads = export_downloads + 1",
            params![user_id, today],
        )?;
        Ok(())
    }

    pub fn get_today_usage(&self, user_id: &str) -> Result<DailyUsage> {
        let today = Utc::now().format("%Y-%m-%d").to_string();
        let conn = self.pool.get()?;
        let row = conn
            .query_row(
                "SELECT fulltext_downloads, sparql_queries, export_downloads
                 FROM daily_usage WHERE user_id = ?1 AND usage_date = ?2",
                params![user_id, today],
                |r| {
                    Ok(DailyUsage {
                        fulltext_downloads: r.get(0)?,
                        sparql_queries: r.get(1)?,
                        export_downloads: r.get(2)?,
                    })
                },
            )
            .optional()?;
        Ok(row.unwrap_or(DailyUsage {
            fulltext_downloads: 0,
            sparql_queries: 0,
            export_downloads: 0,
        }))
    }

    pub fn record_audit(
        &self,
        user_id: Option<&str>,
        key_id: Option<&str>,
        action: &str,
        resource: Option<&str>,
        status_code: u16,
    ) {
        if let Ok(conn) = self.pool.get() {
            let now = Utc::now().to_rfc3339();
            let _ = conn.execute(
                "INSERT INTO audit_log (occurred_at, user_id, key_id, action, resource, status_code)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
                params![now, user_id, key_id, action, resource, i32::from(status_code)],
            );
        }
    }
}

fn row_to_user(row: &rusqlite::Row<'_>) -> rusqlite::Result<UserRecord> {
    Ok(UserRecord {
        user_id: row.get(0)?,
        provider: row.get(1)?,
        provider_subject: row.get(2)?,
        display_name: row.get(3)?,
        email: row.get(4)?,
        affiliation: row.get(5)?,
        pledge_accepted_at: row.get(6)?,
        is_admin: row.get::<_, i32>(7)? != 0,
        is_active: row.get::<_, i32>(8)? != 0,
        daily_download_limit: row.get(9)?,
        rate_limit_rpm: row.get::<_, i64>(10)?.max(1) as u32,
        created_at: row.get(11)?,
    })
}

fn row_to_api_key(row: &rusqlite::Row<'_>) -> rusqlite::Result<ApiKeyRecord> {
    Ok(ApiKeyRecord {
        key_id: row.get(0)?,
        user_id: row.get(1)?,
        key_prefix: row.get(2)?,
        label: row.get(3)?,
        created_at: row.get(4)?,
        last_used_at: row.get(5)?,
        revoked_at: row.get(6)?,
    })
}

fn random_hex(num_bytes: usize) -> String {
    let mut buf = vec![0u8; num_bytes];
    rand::rng().fill_bytes(&mut buf);
    hex::encode(buf)
}

fn sha256_hex(input: &str) -> String {
    let mut hasher = Sha256::new();
    hasher.update(input.as_bytes());
    hex::encode(hasher.finalize())
}
