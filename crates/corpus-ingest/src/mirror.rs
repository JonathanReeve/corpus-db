use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Context, Result, bail};
use tracing::{info, warn};

/// Default Project Gutenberg generated EPUB/HTML5/RDF mirrors in priority order.
/// `rsync.ibiblio.org` is the main PG rsync mirror (typically ~3x faster than `aleph`/`pglaf`).
pub const DEFAULT_PG_MIRRORS: &[&str] = &[
    "rsync.ibiblio.org::gutenberg-epub",
    "aleph.gutenberg.org::gutenberg-epub",
    "gutenberg.pglaf.org::gutenberg-epub",
];

#[derive(Debug, Clone)]
pub struct MirrorConfig {
    pub destination: PathBuf,
    pub mirrors: Vec<String>,
    pub dry_run: bool,
    pub bwlimit_kbps: Option<u32>,
    pub max_files: Option<usize>,
}

impl MirrorConfig {
    pub fn new(destination: impl Into<PathBuf>) -> Self {
        Self {
            destination: destination.into(),
            mirrors: DEFAULT_PG_MIRRORS
                .iter()
                .map(|s| (*s).to_string())
                .collect(),
            dry_run: false,
            bwlimit_kbps: Some(4096),
            max_files: None,
        }
    }
}

/// Build the exact `rsync` argument list for mirroring PG HTML5 (`pg*-images.html`) + RDF (`pg*.rdf`).
/// Note: `pg*-images.html` contains zero embedded images (it only references external `images/` files,
/// which we exclude) and is PG `ebookmaker`'s canonical HTML5 output for all text ebooks.
pub fn build_rsync_args(mirror: &str, cfg: &MirrorConfig) -> Vec<String> {
    let mut args = vec![
        "-avz".to_string(),
        "--del".to_string(),
        "--prune-empty-dirs".to_string(),
        "--exclude=images/".to_string(),
        "--include=*/".to_string(),
        "--include=pg*-images.html".to_string(),
        "--include=pg*.rdf".to_string(),
        "--exclude=*".to_string(),
    ];
    if cfg.dry_run {
        args.push("--dry-run".to_string());
    }
    if let Some(kbps) = cfg.bwlimit_kbps {
        args.push(format!("--bwlimit={kbps}"));
    }
    args.push(mirror.to_string());
    args.push(cfg.destination.display().to_string());
    args
}

/// Run `rsync` against the mirror list with automatic fallback if the primary mirror is down.
pub fn run_pg_mirror(cfg: &MirrorConfig) -> Result<String> {
    std::fs::create_dir_all(&cfg.destination)
        .with_context(|| format!("failed to create mirror dir {}", cfg.destination.display()))?;

    let mut last_err = None;
    for mirror in &cfg.mirrors {
        let args = build_rsync_args(mirror, cfg);
        info!(mirror = %mirror, dest = %cfg.destination.display(), dry_run = cfg.dry_run, "syncing Project Gutenberg mirror");
        let status = Command::new("rsync").args(&args).status();
        match status {
            Ok(s) if s.success() => {
                info!(mirror = %mirror, "Project Gutenberg mirror sync succeeded");
                return Ok(mirror.clone());
            }
            Ok(s) => {
                warn!(mirror = %mirror, code = ?s.code(), "mirror rsync failed, trying next fallback");
                last_err = Some(anyhow::anyhow!("rsync exited with status {s} on {mirror}"));
            }
            Err(e) => {
                warn!(mirror = %mirror, error = %e, "failed to invoke rsync");
                last_err = Some(e.into());
            }
        }
    }

    match last_err {
        Some(e) => Err(e),
        None => bail!("no mirrors configured"),
    }
}

/// Validate a local mirror directory (offline mode while upstream PG is unavailable).
pub fn verify_local_mirror(dir: &Path) -> Result<()> {
    if !dir.exists() || !dir.is_dir() {
        bail!(
            "local corpus source directory does not exist: {}",
            dir.display()
        );
    }
    Ok(())
}
