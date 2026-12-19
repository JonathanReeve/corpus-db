use std::net::SocketAddr;
use std::path::PathBuf;
use std::process::Command;

use anyhow::{Context, Result, bail};
use clap::{Parser, Subcommand};
use corpus_core::{
    Snapshot, SqliteIndex, WorksFilter, export_manifestations_parquet, export_works_parquet,
    sha256_file,
};
use corpus_ingest::{
    BuildConfig, GutenbergAdapter, MirrorConfig, TeiIngestOptions, build_snapshot,
    ingest_tei_manifest_with_options, resegment_tei_manifestations, run_pg_mirror,
};
use corpus_server::auth::AuthStore;
use corpus_server::{ServerConfig, serve};
use tracing_subscriber::EnvFilter;

#[derive(Debug, Parser)]
#[command(
    name = "corpus-db",
    version,
    about = "Corpus-DB v2 CLI — ETL snapshot builder, mirror runner, verifier, publisher, and query tool"
)]
struct Cli {
    #[command(subcommand)]
    cmd: Cmd,
}

#[derive(Debug, Subcommand)]
enum Cmd {
    /// Mirror Project Gutenberg HTML5, RDF, and plain-text fallback via rsync
    Mirror {
        #[arg(long)]
        dest: PathBuf,
        #[arg(long)]
        mirror: Vec<String>,
        #[arg(long, default_value_t = false)]
        dry_run: bool,
        #[arg(long)]
        bwlimit_kbps: Option<u32>,
    },

    /// Build a complete, verified immutable snapshot directory (`releases/<id>/`)
    Build {
        /// Path to Project Gutenberg mirror directory containing `pg*.rdf` & HTML/TXT files
        #[arg(long)]
        source_dir: PathBuf,
        /// Output snapshot directory
        #[arg(long)]
        output_dir: PathBuf,
        /// Optional snapshot ID (defaults to UTC timestamp)
        #[arg(long)]
        snapshot_id: Option<String>,
        /// Optional Wikidata NDJSON (.ndjson or .ndjson.gz) enrichment dump
        #[arg(long)]
        wikidata: Option<PathBuf>,
        /// Optional Open Library works dump (.tsv or .txt.gz)
        #[arg(long)]
        openlibrary: Option<PathBuf>,
        /// Optional cap on number of records (useful for benchmarking subsets)
        #[arg(long)]
        max_records: Option<usize>,
        /// Skip re-decompressing every zstd blob at the end of build (still verifies DBs & exports)
        #[arg(long, default_value_t = false)]
        fast_verify: bool,
    },

    /// Incrementally ingest TEI P5 editions from a JSON manifest into an existing snapshot
    IngestTei {
        /// Existing snapshot directory containing `index.sqlite`, `blobs/`, and `oxigraph/`
        #[arg(long)]
        snapshot_dir: PathBuf,
        /// Path to declarative TEI manifest JSON produced by `tools/mirror_tei.py`
        #[arg(long)]
        manifest: PathBuf,
        /// Skip writing RDF quads into Oxigraph (useful for rapid dry-runs)
        #[arg(long, default_value_t = false)]
        skip_rdf: bool,
        /// Only update `meta.sqlite` (or `--meta-db`) and `blobs/`, skipping `index.sqlite` FTS5 and Oxigraph
        #[arg(long, default_value_t = false)]
        meta_only: bool,
        /// Optional staging SQLite metadata DB path (e.g. `meta.sqlite.stage`)
        #[arg(long)]
        meta_db: Option<PathBuf>,
    },

    /// Verify checksums, zstd blobs, SQLite index, and Oxigraph store of a snapshot
    Verify {
        #[arg(long)]
        snapshot_dir: PathBuf,
    },

    /// Re-export `works.parquet` and `manifestations.parquet` from a SQLite metadata/index DB
    RefreshExports {
        /// Path to `meta.sqlite` or `index.sqlite`
        #[arg(long)]
        db: PathBuf,
        /// Directory where `works.parquet` and `manifestations.parquet` will be written
        #[arg(long)]
        out_dir: PathBuf,
    },

    /// Re-segment stored TEI manifestations (e.g. DraCor) from their `tei_blob_sha256` blobs
    ResegmentTei {
        /// Path to `meta.sqlite`
        #[arg(long)]
        db: PathBuf,
        /// Directory containing existing `tei_blob_sha256` blobs
        #[arg(long)]
        blob_dir: PathBuf,
        /// Directory where updated segment/HTML blobs will be written
        #[arg(long)]
        out_blob_dir: PathBuf,
        /// Source ID prefix to re-segment (e.g. `dracor-`)
        #[arg(long, default_value = "dracor-")]
        source_prefix: String,
    },

    /// Publish a verified local snapshot to a remote VPS and atomically swap `releases/current`
    Publish {
        /// Local snapshot directory (e.g. ./releases/2026-12-11T000000Z)
        #[arg(long)]
        snapshot_dir: PathBuf,
        /// SSH target host (e.g. jon@corpus-db.org)
        #[arg(long)]
        host: String,
        /// Remote releases base directory
        #[arg(long, default_value = "/var/lib/corpus-db/releases")]
        remote_releases_dir: String,
        /// Dry-run: print commands without modifying the remote server
        #[arg(long, default_value_t = false)]
        dry_run: bool,
    },

    /// Run the HTTP/SPARQL server locally
    Serve {
        #[arg(long, default_value = "127.0.0.1:8080")]
        bind: SocketAddr,
        #[arg(long)]
        snapshot_dir: PathBuf,
        #[arg(long, default_value = "./state/auth.sqlite")]
        auth_db: PathBuf,
        #[arg(long, default_value = "http://127.0.0.1:8080")]
        public_base_url: String,
        #[arg(long, default_value_t = false)]
        dev_auth: bool,
    },

    /// Query works from a local snapshot (outputs JSON or NDJSON for pipelines/Nushell)
    Query {
        #[arg(long)]
        snapshot_dir: PathBuf,
        #[arg(long)]
        author: Option<String>,
        #[arg(long)]
        title: Option<String>,
        #[arg(long)]
        lcc: Option<String>,
        #[arg(long)]
        lcsh: Option<String>,
        #[arg(long)]
        lang: Option<String>,
        #[arg(long)]
        year_min: Option<i32>,
        #[arg(long)]
        year_max: Option<i32>,
        #[arg(long)]
        genre: Option<String>,
        #[arg(long)]
        setting: Option<String>,
        #[arg(long)]
        quality: Option<String>,
        #[arg(long, default_value_t = 50)]
        limit: usize,
        #[arg(long, default_value_t = false)]
        ndjson: bool,
    },

    /// Run BM25 KWIC concordance search against a local snapshot
    Search {
        #[arg(long)]
        snapshot_dir: PathBuf,
        /// Search query string
        query: String,
        #[arg(long)]
        lang: Option<String>,
        #[arg(long, default_value_t = 20)]
        limit: usize,
        #[arg(long, default_value_t = false)]
        ndjson: bool,
    },

    /// Dump chapters/segments JSON for a manifestation from a local snapshot
    Chapters {
        #[arg(long)]
        snapshot_dir: PathBuf,
        /// Manifestation ID (e.g. pg:1342)
        manifestation_id: String,
        #[arg(long, default_value_t = false)]
        ndjson: bool,
    },

    /// Manage researcher API keys and quotas in `state/auth.sqlite`
    Keys {
        #[arg(long, default_value = "/var/lib/corpus-db/state/auth.sqlite")]
        auth_db: PathBuf,
        #[command(subcommand)]
        action: KeysCmd,
    },
}

#[derive(Debug, Subcommand)]
enum KeysCmd {
    /// List all API keys
    List,
    /// Issue a new API key (creates/updates user and accepts pledge for workshops/admins)
    Issue {
        #[arg(long, default_value = "admin")]
        provider: String,
        #[arg(long)]
        subject: String,
        #[arg(long)]
        display_name: String,
        #[arg(long, default_value = "CLI Issued Key")]
        label: String,
        #[arg(long)]
        daily_limit: Option<i64>,
    },
    /// Adjust a user's daily download budget and RPM limit
    Grant {
        #[arg(long)]
        user_id: String,
        #[arg(long)]
        daily_limit: i64,
        #[arg(long, default_value_t = 120)]
        rpm: u32,
    },
    /// Revoke an API key by key_id or key_prefix
    Revoke {
        #[arg(long)]
        key_id: String,
    },
}

#[tokio::main]
async fn main() -> Result<()> {
    let env_filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new("corpus_cli=info,corpus_ingest=info,corpus_core=info"));
    tracing_subscriber::fmt()
        .with_writer(std::io::stderr)
        .with_env_filter(env_filter)
        .init();

    let cli = Cli::parse();

    match cli.cmd {
        Cmd::Mirror {
            dest,
            mirror,
            dry_run,
            bwlimit_kbps,
        } => {
            let mut cfg = MirrorConfig::new(dest);
            if !mirror.is_empty() {
                cfg.mirrors = mirror;
            }
            cfg.dry_run = dry_run;
            if bwlimit_kbps.is_some() {
                cfg.bwlimit_kbps = bwlimit_kbps;
            }
            let used = run_pg_mirror(&cfg)?;
            println!("{}", serde_json::json!({ "status": "ok", "mirror": used }));
        }

        Cmd::Build {
            source_dir,
            output_dir,
            snapshot_id,
            wikidata,
            openlibrary,
            max_records,
            fast_verify,
        } => {
            let mut cfg = BuildConfig::new(&output_dir);
            if let Some(id) = snapshot_id {
                cfg.snapshot_id = id;
            }
            cfg.wikidata_path = wikidata;
            cfg.openlibrary_path = openlibrary;
            cfg.max_records = max_records;
            cfg.fast_verify = fast_verify;

            let adapter = GutenbergAdapter;
            let report = build_snapshot(&[(&adapter, &source_dir)], &cfg)?;
            println!(
                "{}",
                serde_json::to_string_pretty(&serde_json::json!({
                    "manifest": report.manifest,
                    "skipped_non_pd": report.skipped_non_pd,
                    "skipped_no_content": report.skipped_no_content,
                    "skipped_errors": report.skipped_errors,
                    "enriched_wikidata": report.enriched_wikidata,
                    "enriched_openlibrary": report.enriched_openlibrary,
                }))?
            );
        }

        Cmd::IngestTei {
            snapshot_dir,
            manifest,
            skip_rdf,
            meta_only,
            meta_db,
        } => {
            let report = ingest_tei_manifest_with_options(
                &snapshot_dir,
                &manifest,
                &TeiIngestOptions {
                    skip_rdf,
                    meta_only,
                    meta_db_override: meta_db,
                },
            )?;
            println!("{}", serde_json::to_string_pretty(&report)?);
        }

        Cmd::Verify { snapshot_dir } => {
            let manifest = Snapshot::verify(&snapshot_dir)?;
            println!("{}", serde_json::to_string_pretty(&manifest)?);
        }

        Cmd::RefreshExports { db, out_dir } => {
            let sqlite = SqliteIndex::open_read_only(&db)?;
            let works_path = out_dir.join("works.parquet");
            let manifs_path = out_dir.join("manifestations.parquet");
            let works_rows = export_works_parquet(&sqlite, &works_path)?;
            let manifs_rows = export_manifestations_parquet(&sqlite, &manifs_path)?;
            let works_sha = sha256_file(&works_path)?;
            let manifs_sha = sha256_file(&manifs_path)?;
            println!(
                "{}",
                serde_json::to_string_pretty(&serde_json::json!({
                    "works_rows": works_rows,
                    "works_sha256": works_sha,
                    "manifestations_rows": manifs_rows,
                    "manifestations_sha256": manifs_sha,
                }))?
            );
        }

        Cmd::ResegmentTei {
            db,
            blob_dir,
            out_blob_dir,
            source_prefix,
        } => {
            let report =
                resegment_tei_manifestations(&db, &blob_dir, &out_blob_dir, &source_prefix)?;
            println!("{}", serde_json::to_string_pretty(&report)?);
        }

        Cmd::Publish {
            snapshot_dir,
            host,
            remote_releases_dir,
            dry_run,
        } => {
            let manifest = Snapshot::verify(&snapshot_dir)
                .context("refusing to publish: local snapshot verification failed")?;
            let snap_id = &manifest.snapshot_id;
            let remote_target = format!("{remote_releases_dir}/{snap_id}");
            let src_slash = format!("{}/", snapshot_dir.display());
            let remote_dest = format!("{host}:{remote_target}/");

            let swap_script = format!(
                "set -euo pipefail; \
                 corpus-db verify --snapshot-dir '{remote_target}'; \
                 ln -sfn '{remote_target}' '{remote_releases_dir}/current.next'; \
                 mv -Tf '{remote_releases_dir}/current.next' '{remote_releases_dir}/current'; \
                 sudo systemctl reload-or-restart corpus-db"
            );

            if dry_run {
                println!(
                    "{}",
                    serde_json::to_string_pretty(&serde_json::json!({
                        "dry_run": true,
                        "snapshot_id": snap_id,
                        "rsync": ["rsync", "-az", "--delete", "--info=progress2", src_slash, remote_dest],
                        "ssh_swap": ["ssh", host, swap_script],
                    }))?
                );
                return Ok(());
            }

            let rsync_status = Command::new("rsync")
                .args([
                    "-az",
                    "--delete",
                    "--info=progress2",
                    &src_slash,
                    &remote_dest,
                ])
                .status()
                .context("failed to invoke rsync")?;
            if !rsync_status.success() {
                bail!("rsync upload failed with status {rsync_status}");
            }

            let ssh_status = Command::new("ssh")
                .args([&host, &swap_script])
                .status()
                .context("failed to invoke ssh")?;
            if !ssh_status.success() {
                bail!("remote verify/swap failed with status {ssh_status}");
            }
            println!(
                "{}",
                serde_json::json!({ "status": "published", "snapshot_id": snap_id, "host": host })
            );
        }

        Cmd::Serve {
            bind,
            snapshot_dir,
            auth_db,
            public_base_url,
            dev_auth,
        } => {
            let mut cfg = ServerConfig::for_testing(snapshot_dir, auth_db);
            cfg.bind = bind;
            cfg.public_base_url = public_base_url;
            cfg.dev_auth_enabled = dev_auth;
            serve(cfg).await?;
        }

        Cmd::Query {
            snapshot_dir,
            author,
            title,
            lcc,
            lcsh,
            lang,
            year_min,
            year_max,
            genre,
            setting,
            quality,
            limit,
            ndjson,
        } => {
            let snap = Snapshot::open(&snapshot_dir)?;
            let page = snap.sqlite.list_works(&WorksFilter {
                author,
                title,
                lcc,
                lcsh,
                lang,
                year_min,
                year_max,
                genre,
                setting,
                quality,
                limit: Some(limit),
                ..Default::default()
            })?;
            if ndjson {
                for w in &page.items {
                    println!("{}", serde_json::to_string(w)?);
                }
            } else {
                println!("{}", serde_json::to_string_pretty(&page)?);
            }
        }

        Cmd::Search {
            snapshot_dir,
            query,
            lang,
            limit,
            ndjson,
        } => {
            let snap = Snapshot::open(&snapshot_dir)?;
            let hits = snap.sqlite.search_kwic(&query, lang.as_deref(), limit, 0)?;
            if ndjson {
                for h in &hits {
                    println!("{}", serde_json::to_string(h)?);
                }
            } else {
                println!("{}", serde_json::to_string_pretty(&hits)?);
            }
        }

        Cmd::Chapters {
            snapshot_dir,
            manifestation_id,
            ndjson,
        } => {
            let snap = Snapshot::open(&snapshot_dir)?;
            let segs = snap.load_segments(&manifestation_id)?;
            if ndjson {
                for s in &segs {
                    println!("{}", serde_json::to_string(s)?);
                }
            } else {
                println!("{}", serde_json::to_string_pretty(&segs)?);
            }
        }

        Cmd::Keys { auth_db, action } => {
            let auth = AuthStore::open(&auth_db, 1000)?;
            match action {
                KeysCmd::List => {
                    let keys = auth.list_all_api_keys()?;
                    println!("{}", serde_json::to_string_pretty(&keys)?);
                }
                KeysCmd::Issue {
                    provider,
                    subject,
                    display_name,
                    label,
                    daily_limit,
                } => {
                    let user =
                        auth.upsert_oauth_user(&provider, &subject, &display_name, None, None)?;
                    auth.accept_pledge(&user.user_id)?;
                    if let Some(lim) = daily_limit {
                        auth.set_user_quota(&user.user_id, lim, user.rate_limit_rpm)?;
                    }
                    let (rec, plaintext) = auth.create_api_key(&user.user_id, &label)?;
                    println!(
                        "{}",
                        serde_json::to_string_pretty(&serde_json::json!({
                            "user_id": user.user_id,
                            "key_id": rec.key_id,
                            "key_prefix": rec.key_prefix,
                            "api_key": plaintext,
                        }))?
                    );
                }
                KeysCmd::Grant {
                    user_id,
                    daily_limit,
                    rpm,
                } => {
                    let ok = auth.set_user_quota(&user_id, daily_limit, rpm)?;
                    if !ok {
                        bail!("user `{user_id}` not found");
                    }
                    println!(
                        "{}",
                        serde_json::json!({ "status": "updated", "user_id": user_id, "daily_limit": daily_limit, "rpm": rpm })
                    );
                }
                KeysCmd::Revoke { key_id } => {
                    let ok = auth.admin_revoke_key(&key_id)?;
                    if !ok {
                        bail!("key `{key_id}` not found");
                    }
                    println!(
                        "{}",
                        serde_json::json!({ "status": "revoked", "key_id": key_id })
                    );
                }
            }
        }
    }

    Ok(())
}
