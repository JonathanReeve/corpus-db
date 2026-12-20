use std::net::SocketAddr;
use std::path::PathBuf;

use anyhow::Result;
use clap::Parser;
use corpus_server::{ServerConfig, serve};
use tracing_subscriber::EnvFilter;

#[derive(Debug, Parser)]
#[command(name = "corpus-server", about = "Corpus-DB v2 HTTP & SPARQL server")]
struct Cli {
    #[arg(long, env = "CORPUS_BIND", default_value = "127.0.0.1:8080")]
    bind: SocketAddr,

    #[arg(
        long,
        env = "CORPUS_SNAPSHOT_DIR",
        default_value = "/var/lib/corpus-db/releases/current"
    )]
    snapshot_dir: PathBuf,

    #[arg(
        long,
        env = "CORPUS_AUTH_DB",
        default_value = "/var/lib/corpus-db/state/auth.sqlite"
    )]
    auth_db: PathBuf,

    #[arg(
        long,
        env = "CORPUS_PUBLIC_BASE_URL",
        default_value = "https://corpus-db.org"
    )]
    public_base_url: String,

    #[arg(long, env = "CORPUS_COOKIE_SECRET_FILE")]
    cookie_secret_file: Option<PathBuf>,

    #[arg(long, env = "ORCID_CLIENT_ID")]
    orcid_client_id: Option<String>,

    #[arg(long, env = "ORCID_CLIENT_SECRET_FILE")]
    orcid_client_secret_file: Option<PathBuf>,

    #[arg(long, env = "ORCID_SANDBOX", default_value_t = false)]
    orcid_sandbox: bool,

    #[arg(long, env = "GITHUB_CLIENT_ID")]
    github_client_id: Option<String>,

    #[arg(long, env = "GITHUB_CLIENT_SECRET_FILE")]
    github_client_secret_file: Option<PathBuf>,

    #[arg(long, env = "CORPUS_ANON_RPM", default_value_t = 60)]
    anon_rpm: u32,

    #[arg(long, env = "CORPUS_DAILY_LIMIT", default_value_t = 1000)]
    daily_limit: i64,

    #[arg(long, env = "CORPUS_SPARQL_TIMEOUT_SECS", default_value_t = 8)]
    sparql_timeout_secs: u64,

    #[arg(long, env = "CORPUS_SPARQL_MAX_LIMIT", default_value_t = 5000)]
    sparql_max_limit: usize,

    #[arg(long, env = "CORPUS_DEV_AUTH", default_value_t = false)]
    dev_auth: bool,

    #[arg(long, env = "CORPUS_ENABLE_EXAMPLES", default_value_t = false)]
    enable_examples: bool,

    #[arg(long, env = "CORPUS_LOG_JSON", default_value_t = false)]
    log_json: bool,
}

fn read_secret_file(path: Option<PathBuf>, fallback_env: &str) -> Option<String> {
    if let Some(p) = path
        && let Ok(s) = std::fs::read_to_string(&p)
    {
        let trimmed = s.trim().to_string();
        if !trimmed.is_empty() {
            return Some(trimmed);
        }
    }
    std::env::var(fallback_env)
        .ok()
        .filter(|s| !s.trim().is_empty())
}

#[tokio::main(flavor = "multi_thread", worker_threads = 4)]
async fn main() -> Result<()> {
    let cli = Cli::parse();

    let env_filter = EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| EnvFilter::new("corpus_server=info,tower_http=info"));
    if cli.log_json {
        tracing_subscriber::fmt()
            .json()
            .with_env_filter(env_filter)
            .init();
    } else {
        tracing_subscriber::fmt().with_env_filter(env_filter).init();
    }

    let cookie_secret = read_secret_file(cli.cookie_secret_file, "CORPUS_COOKIE_SECRET")
        .unwrap_or_else(|| "ephemeral-dev-cookie-secret".to_string());

    let cfg = ServerConfig {
        bind: cli.bind,
        snapshot_dir: cli.snapshot_dir,
        auth_db_path: cli.auth_db,
        public_base_url: cli.public_base_url,
        cookie_secret,
        orcid_client_id: cli.orcid_client_id,
        orcid_client_secret: read_secret_file(cli.orcid_client_secret_file, "ORCID_CLIENT_SECRET"),
        orcid_sandbox: cli.orcid_sandbox,
        github_client_id: cli.github_client_id,
        github_client_secret: read_secret_file(
            cli.github_client_secret_file,
            "GITHUB_CLIENT_SECRET",
        ),
        anon_rpm: cli.anon_rpm,
        sparql_timeout_secs: cli.sparql_timeout_secs,
        sparql_max_limit: cli.sparql_max_limit,
        sparql_max_concurrency: 4,
        default_daily_download_limit: cli.daily_limit,
        dev_auth_enabled: cli.dev_auth,
        enable_examples: cli.enable_examples,
    };

    serve(cfg).await
}
