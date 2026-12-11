use std::sync::Arc;

use anyhow::Result;
use arc_swap::ArcSwap;
use corpus_core::Snapshot;
use tokio::sync::Semaphore;
use tracing::info;

use crate::auth::AuthStore;
use crate::config::ServerConfig;
use crate::ratelimit::KeyedLimiter;

/// Shared application state for `corpus-server`.
/// Supports zero-downtime atomic snapshot swaps via `ArcSwap<Snapshot>` on `SIGHUP`.
#[derive(Clone)]
pub struct AppState {
    pub snapshot: Arc<ArcSwap<Snapshot>>,
    pub auth: AuthStore,
    pub config: ServerConfig,
    pub anon_limiter: KeyedLimiter,
    pub key_limiter: KeyedLimiter,
    pub sparql_sem: Arc<Semaphore>,
    pub http_client: reqwest::Client,
}

impl AppState {
    pub fn initialize(config: ServerConfig) -> Result<Self> {
        let snap = Snapshot::open(&config.snapshot_dir)?;
        let auth = AuthStore::open(&config.auth_db_path, config.default_daily_download_limit)?;
        let anon_limiter = KeyedLimiter::per_minute(config.anon_rpm);
        let key_limiter = KeyedLimiter::per_minute(120);
        let sparql_sem = Arc::new(Semaphore::new(config.sparql_max_concurrency.max(1)));
        let http_client = reqwest::Client::builder()
            .user_agent("corpus-db-server/2.0 (+https://corpus-db.org)")
            .build()?;

        Ok(Self {
            snapshot: Arc::new(ArcSwap::from_pointee(snap)),
            auth,
            config,
            anon_limiter,
            key_limiter,
            sparql_sem,
            http_client,
        })
    }

    pub fn current_snapshot(&self) -> arc_swap::Guard<Arc<Snapshot>> {
        self.snapshot.load()
    }

    /// Re-open `config.snapshot_dir` (e.g., after `releases/current` symlink flip)
    /// and atomically swap it into live request handlers with zero downtime.
    pub fn reload_snapshot(&self) -> Result<String> {
        let next = Snapshot::open(&self.config.snapshot_dir)?;
        let next_id = next.manifest.snapshot_id.clone();
        self.snapshot.store(Arc::new(next));
        info!(snapshot_id = %next_id, "atomically reloaded corpus snapshot");
        Ok(next_id)
    }
}
