use std::sync::{Arc, RwLock};

use anyhow::Result;
use arc_swap::ArcSwap;
use corpus_core::{CoreResult, CorpusCharts, Snapshot};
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
    charts_cache: Arc<RwLock<Option<(String, CorpusCharts)>>>,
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
            charts_cache: Arc::new(RwLock::new(None)),
        })
    }

    pub fn current_snapshot(&self) -> arc_swap::Guard<Arc<Snapshot>> {
        self.snapshot.load()
    }

    /// Return cached chart aggregations for the active snapshot, computing once per snapshot ID.
    pub fn cached_charts(&self) -> CoreResult<CorpusCharts> {
        let snap = self.current_snapshot();
        let snap_id = snap.manifest.snapshot_id.clone();
        if let Ok(guard) = self.charts_cache.read()
            && let Some((ref cached_id, ref charts)) = *guard
            && cached_id == &snap_id
        {
            return Ok(charts.clone());
        }
        let charts = snap.sqlite.compute_charts()?;
        if let Ok(mut guard) = self.charts_cache.write() {
            *guard = Some((snap_id, charts.clone()));
        }
        Ok(charts)
    }

    /// Re-open `config.snapshot_dir` (e.g., after `releases/current` symlink flip)
    /// and atomically swap it into live request handlers with zero downtime.
    pub fn reload_snapshot(&self) -> Result<String> {
        let next = Snapshot::open(&self.config.snapshot_dir)?;
        let next_id = next.manifest.snapshot_id.clone();
        self.snapshot.store(Arc::new(next));
        if let Ok(mut guard) = self.charts_cache.write() {
            *guard = None;
        }
        info!(snapshot_id = %next_id, "atomically reloaded corpus snapshot");
        Ok(next_id)
    }
}
