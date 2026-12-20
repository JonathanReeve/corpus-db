use std::net::SocketAddr;
use std::path::PathBuf;

/// Runtime configuration for `corpus-server`.
#[derive(Debug, Clone)]
pub struct ServerConfig {
    pub bind: SocketAddr,
    pub snapshot_dir: PathBuf,
    pub auth_db_path: PathBuf,
    pub public_base_url: String,
    pub cookie_secret: String,
    pub orcid_client_id: Option<String>,
    pub orcid_client_secret: Option<String>,
    pub orcid_sandbox: bool,
    pub github_client_id: Option<String>,
    pub github_client_secret: Option<String>,
    pub anon_rpm: u32,
    pub sparql_timeout_secs: u64,
    pub sparql_max_limit: usize,
    pub sparql_max_concurrency: usize,
    pub default_daily_download_limit: i64,
    /// Only enable in local dev/test environments to permit mock login without external OAuth providers.
    pub dev_auth_enabled: bool,
    /// Only expose /examples pages when explicitly enabled (local review until examples are finalized).
    pub enable_examples: bool,
}

impl ServerConfig {
    pub fn for_testing(snapshot_dir: PathBuf, auth_db_path: PathBuf) -> Self {
        Self {
            bind: "127.0.0.1:0".parse().expect("valid addr"),
            snapshot_dir,
            auth_db_path,
            public_base_url: "http://localhost:8080".to_string(),
            cookie_secret: "test-cookie-secret-do-not-use-in-prod-0123456789".to_string(),
            orcid_client_id: None,
            orcid_client_secret: None,
            orcid_sandbox: true,
            github_client_id: None,
            github_client_secret: None,
            anon_rpm: 600,
            sparql_timeout_secs: 8,
            sparql_max_limit: 5000,
            sparql_max_concurrency: 4,
            default_daily_download_limit: 1000,
            dev_auth_enabled: true,
            enable_examples: true,
        }
    }
}
