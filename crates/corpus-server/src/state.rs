use std::sync::{Arc, RwLock};

use anyhow::Result;
use arc_swap::ArcSwap;
use corpus_core::{
    CoreResult, CorpusCharts, FacetBucket, Snapshot, SnapshotStats, SubcorpusSummary,
    featured_subcorpora,
};
use tokio::sync::Semaphore;
use tracing::{info, warn};

use crate::auth::AuthStore;
use crate::config::ServerConfig;
use crate::ratelimit::KeyedLimiter;

type SnapshotCache<T> = Arc<RwLock<Option<(String, T)>>>;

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
    stats_cache: SnapshotCache<SnapshotStats>,
    languages_cache: SnapshotCache<Vec<FacetBucket>>,
    charts_cache: SnapshotCache<CorpusCharts>,
    subcorpora_cache: SnapshotCache<Vec<SubcorpusSummary>>,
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
            stats_cache: Arc::new(RwLock::new(None)),
            languages_cache: Arc::new(RwLock::new(None)),
            charts_cache: Arc::new(RwLock::new(None)),
            subcorpora_cache: Arc::new(RwLock::new(None)),
        })
    }

    pub fn current_snapshot(&self) -> arc_swap::Guard<Arc<Snapshot>> {
        self.snapshot.load()
    }

    /// Return cached snapshot stats, computing once per snapshot ID.
    pub fn cached_stats(&self) -> CoreResult<SnapshotStats> {
        let snap = self.current_snapshot();
        let snap_id = snap.manifest.snapshot_id.clone();
        if let Ok(guard) = self.stats_cache.read()
            && let Some((ref cached_id, ref stats)) = *guard
            && cached_id == &snap_id
        {
            return Ok(stats.clone());
        }
        let stats = snap.sqlite.stats()?;
        if let Ok(mut guard) = self.stats_cache.write() {
            *guard = Some((snap_id, stats.clone()));
        }
        Ok(stats)
    }

    /// Return cached top-30 language facet buckets, computing once per snapshot ID.
    pub fn cached_languages(&self) -> CoreResult<Vec<FacetBucket>> {
        let snap = self.current_snapshot();
        let snap_id = snap.manifest.snapshot_id.clone();
        if let Ok(guard) = self.languages_cache.read()
            && let Some((ref cached_id, ref langs)) = *guard
            && cached_id == &snap_id
        {
            return Ok(langs.clone());
        }
        let langs = snap.sqlite.facets("languages", 30)?;
        if let Ok(mut guard) = self.languages_cache.write() {
            *guard = Some((snap_id, langs.clone()));
        }
        Ok(langs)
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

    /// Return cached summaries for all featured subcorpora, computing once per snapshot ID.
    pub fn cached_subcorpora(&self) -> CoreResult<Vec<SubcorpusSummary>> {
        let snap = self.current_snapshot();
        let snap_id = snap.manifest.snapshot_id.clone();
        if let Ok(guard) = self.subcorpora_cache.read()
            && let Some((ref cached_id, ref subs)) = *guard
            && cached_id == &snap_id
        {
            return Ok(subs.clone());
        }
        let mut out = Vec::new();
        for spec in featured_subcorpora() {
            out.push(snap.sqlite.subcorpus_summary(spec)?);
        }
        if let Ok(mut guard) = self.subcorpora_cache.write() {
            *guard = Some((snap_id, out.clone()));
        }
        Ok(out)
    }

    /// Pre-warm immutable snapshot caches in a background thread so cold requests stay fast.
    pub fn spawn_cache_warmup(&self) {
        let state = self.clone();
        tokio::task::spawn_blocking(move || {
            if let Err(e) = state.cached_stats() {
                warn!(error = %e, "background stats warmup failed");
            }
            if let Err(e) = state.cached_languages() {
                warn!(error = %e, "background languages warmup failed");
            }
            if let Err(e) = state.cached_charts() {
                warn!(error = %e, "background charts warmup failed");
            }
            if let Err(e) = state.cached_subcorpora() {
                warn!(error = %e, "background subcorpora warmup failed");
            }
            info!("background snapshot cache warmup complete");
        });
    }

    /// Re-open `config.snapshot_dir` (e.g., after `releases/current` symlink flip)
    /// and atomically swap it into live request handlers with zero downtime.
    pub fn reload_snapshot(&self) -> Result<String> {
        let next = Snapshot::open(&self.config.snapshot_dir)?;
        let next_id = next.manifest.snapshot_id.clone();
        self.snapshot.store(Arc::new(next));
        if let Ok(mut guard) = self.stats_cache.write() {
            *guard = None;
        }
        if let Ok(mut guard) = self.languages_cache.write() {
            *guard = None;
        }
        if let Ok(mut guard) = self.charts_cache.write() {
            *guard = None;
        }
        if let Ok(mut guard) = self.subcorpora_cache.write() {
            *guard = None;
        }
        info!(snapshot_id = %next_id, "atomically reloaded corpus snapshot");
        Ok(next_id)
    }
}
