{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.corpus-db;
in
{
  options.services.corpus-db = {
    enable = lib.mkEnableOption "Corpus-DB v2 literary corpus server";

    package = lib.mkOption {
      type = lib.types.package;
      description = "The corpus-server package to run.";
    };

    bind = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1:8080";
      description = "Listen address for corpus-server (kept on loopback behind Caddy).";
    };

    snapshotDir = lib.mkOption {
      type = lib.types.path;
      default = "/var/lib/corpus-db/releases/current";
      description = "Path to active immutable snapshot directory (or symlink flipped atomically).";
    };

    authDbPath = lib.mkOption {
      type = lib.types.path;
      default = "/var/lib/corpus-db/state/auth.sqlite";
      description = "Path to mutable SQLite database for users, sessions, API keys, and daily quotas.";
    };

    publicBaseUrl = lib.mkOption {
      type = lib.types.str;
      default = "https://corpus-db.org";
      description = "Public external base URL for OAuth callbacks, JSON-LD IDs, and code snippets.";
    };

    cookieSecretFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = "Path to out-of-band root-only secret file (e.g. /etc/corpus-db/secrets/cookie-secret) containing the session cookie signing secret.";
    };

    environmentFile = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "Optional systemd EnvironmentFile path (prefix with '-' for optional, e.g. '-/etc/corpus-db/secrets/server.env') for out-of-band secrets without storing ciphertext in Git.";
    };

    orcidClientId = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "ORCID OAuth2 client ID.";
    };

    orcidClientSecretFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = "Path to secret file containing the ORCID OAuth2 client secret.";
    };

    orcidSandbox = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Use sandbox.orcid.org instead of production orcid.org.";
    };

    githubClientId = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "GitHub OAuth2 client ID.";
    };

    githubClientSecretFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = "Path to secret file containing the GitHub OAuth2 client secret.";
    };

    anonRpm = lib.mkOption {
      type = lib.types.ints.positive;
      default = 60;
      description = "Anonymous per-IP requests per minute limit.";
    };

    dailyDownloadLimit = lib.mkOption {
      type = lib.types.ints.positive;
      default = 1000;
      description = "Default daily full-text download budget per authenticated researcher.";
    };

    sparqlTimeoutSecs = lib.mkOption {
      type = lib.types.ints.positive;
      default = 8;
      description = "Hard wall-clock timeout in seconds for SPARQL queries.";
    };

    sparqlMaxLimit = lib.mkOption {
      type = lib.types.ints.positive;
      default = 5000;
      description = "Maximum auto-clamped LIMIT for SPARQL queries.";
    };

    memoryMax = lib.mkOption {
      type = lib.types.str;
      default = "3G";
      description = "systemd MemoryMax cgroup cap to protect VPS stability.";
    };

    devAuth = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Enable dev/test mock login endpoint (NEVER enable in production).";
    };
  };

  config = lib.mkIf cfg.enable {
    users.users.corpus-db = {
      isSystemUser = true;
      group = "corpus-db";
    };
    users.groups.corpus-db = { };

    systemd.services.corpus-db = {
      description = "Corpus-DB v2 Literary Corpus Server";
      after = [ "network.target" ];
      wantedBy = [ "multi-user.target" ];

      environment =
        {
          CORPUS_BIND = cfg.bind;
          CORPUS_SNAPSHOT_DIR = toString cfg.snapshotDir;
          CORPUS_AUTH_DB = toString cfg.authDbPath;
          CORPUS_PUBLIC_BASE_URL = cfg.publicBaseUrl;
          CORPUS_ANON_RPM = toString cfg.anonRpm;
          CORPUS_DAILY_LIMIT = toString cfg.dailyDownloadLimit;
          CORPUS_SPARQL_TIMEOUT_SECS = toString cfg.sparqlTimeoutSecs;
          CORPUS_SPARQL_MAX_LIMIT = toString cfg.sparqlMaxLimit;
          CORPUS_LOG_JSON = "true";
          RUST_LOG = "corpus_server=info,tower_http=info";
        }
        // lib.optionalAttrs (cfg.orcidClientId != null) {
          ORCID_CLIENT_ID = cfg.orcidClientId;
        }
        // lib.optionalAttrs cfg.orcidSandbox {
          ORCID_SANDBOX = "true";
        }
        // lib.optionalAttrs (cfg.githubClientId != null) {
          GITHUB_CLIENT_ID = cfg.githubClientId;
        }
        // lib.optionalAttrs cfg.devAuth {
          CORPUS_DEV_AUTH = "true";
        }
        // lib.optionalAttrs (cfg.cookieSecretFile != null) {
          CORPUS_COOKIE_SECRET_FILE = "%d/cookie-secret";
        }
        // lib.optionalAttrs (cfg.orcidClientSecretFile != null) {
          ORCID_CLIENT_SECRET_FILE = "%d/orcid-client-secret";
        }
        // lib.optionalAttrs (cfg.githubClientSecretFile != null) {
          GITHUB_CLIENT_SECRET_FILE = "%d/github-client-secret";
        };

      serviceConfig = {
        Type = "simple";
        ExecStart = "${cfg.package}/bin/corpus-server";
        ExecReload = "${pkgs.coreutils}/bin/kill -HUP $MAINPID";
        Restart = "on-failure";
        RestartSec = "3s";

        User = "corpus-db";
        Group = "corpus-db";
        StateDirectory = "corpus-db/state";
        StateDirectoryMode = "0750";

        LoadCredential =
          lib.optional (cfg.cookieSecretFile != null) "cookie-secret:${cfg.cookieSecretFile}"
          ++ lib.optional (
            cfg.orcidClientSecretFile != null
          ) "orcid-client-secret:${cfg.orcidClientSecretFile}"
          ++ lib.optional (
            cfg.githubClientSecretFile != null
          ) "github-client-secret:${cfg.githubClientSecretFile}";
      }
      // lib.optionalAttrs (cfg.environmentFile != null) {
        EnvironmentFile = cfg.environmentFile;
      }
      // {

        # Resource & security hardening
        MemoryMax = cfg.memoryMax;
        CPUQuota = "200%";
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        PrivateDevices = true;
        NoNewPrivileges = true;
        LockPersonality = true;
        RestrictRealtime = true;
        RestrictSUIDSGID = true;
        CapabilityBoundingSet = "";
        ReadOnlyPaths = [ (toString (dirOf cfg.snapshotDir)) ];
      };
    };
  };
}
