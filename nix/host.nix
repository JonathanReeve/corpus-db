# Portable NixOS VPS configuration for Corpus-DB v2 (2 GB+ RAM, 55 GB root + optional Vultr Block Storage).
{
  lib,
  modulesPath,
  pkgs,
  corpusServerPkg,
  corpusCliPkg,
  macroetymPkg,
  openBookshelvesPkg,
  ...
}:
let
  domain = "corpus-db.org";
  macroetymDomain = "macro-etym.org";
  enableMacroetymPublicDomain = true;
  openBookshelvesDomain = "open-bookshelves.org";
  # Flip to false if deploying before open-bookshelves.org DNS A/AAAA points at this VPS.
  enableOpenBookshelvesPublicDomain = true;
  anubisPort = 8923;
  appPort = 8081;
  openBookshelvesPort = 8082;
  macroetymPort = 8501;
  goaccessPort = 8089;
  goaccessReportScript = pkgs.writeShellApplication {
    name = "update-goaccess-reports";
    runtimeInputs = with pkgs; [
      coreutils
      goaccess
    ];
    text = ''
      set -euo pipefail
      HTML_DIR="/var/lib/goaccess/html"
      LOG_DIR="/var/log/caddy"
      mkdir -p "$HTML_DIR"

      render_site() {
        local slug="$1"
        local title="$2"
        shift 2
        local files=()
        for f in "$@"; do
          if [ -s "$f" ]; then
            files+=("$f")
          fi
        done

        if [ "''${#files[@]}" -eq 0 ]; then
          cat > "$HTML_DIR/''${slug}.html" <<EOF
<!DOCTYPE html>
<html lang="en"><head><meta charset="utf-8"><title>''${title}</title>
<style>body{font-family:system-ui,sans-serif;background:#0f172a;color:#e2e8f0;padding:3rem;max-width:680px;margin:auto;}a{color:#38bdf8;}</style>
</head><body><h1>''${title}</h1><p>No log entries recorded yet. Check back after the first HTTP requests arrive.</p><p><a href="/">← Back to Analytics Hub</a></p></body></html>
EOF
          return 0
        fi

        goaccess "''${files[@]}" \
          --log-format=CADDY \
          --ignore-crawlers \
          --anonymize-ip \
          --html-report-title="''${title}" \
          -o "$HTML_DIR/.''${slug}.tmp.html"
        mv "$HTML_DIR/.''${slug}.tmp.html" "$HTML_DIR/''${slug}.html"
      }

      shopt -s nullglob
      render_site "corpus-db" "corpus-db.org — Analytics" "$LOG_DIR"/corpus-db*.log
      render_site "macro-etym" "macro-etym.org — Analytics" "$LOG_DIR"/macro-etym*.log
      render_site "open-bookshelves" "open-bookshelves.org — Analytics" "$LOG_DIR"/open-bookshelves*.log
      render_site "all" "All Sites Combined — Analytics" "$LOG_DIR"/corpus-db*.log "$LOG_DIR"/macro-etym*.log "$LOG_DIR"/open-bookshelves*.log "$LOG_DIR"/access.log

      UPDATED="$(date -u '+%Y-%m-%d %H:%M UTC')"
      cat > "$HTML_DIR/index.html" <<EOF
<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width,initial-scale=1">
  <title>Server Analytics Hub (GoAccess)</title>
  <style>
    body { font-family: system-ui, -apple-system, sans-serif; background: #0b1120; color: #e2e8f0; margin: 0; padding: 3rem 1.5rem; }
    main { max-width: 760px; margin: 0 auto; }
    h1 { font-size: 1.75rem; margin-bottom: 0.4rem; }
    .sub { color: #94a3b8; margin-bottom: 2rem; font-size: 0.95rem; }
    .grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap: 1rem; }
    a.card { display: block; padding: 1.25rem 1.4rem; background: #1e293b; border: 1px solid #334155; border-radius: 12px; color: #f8fafc; text-decoration: none; transition: border-color 0.15s, transform 0.15s; }
    a.card:hover { border-color: #38bdf8; transform: translateY(-2px); }
    .card h2 { margin: 0 0 0.35rem; font-size: 1.1rem; color: #38bdf8; }
    .card p { margin: 0; font-size: 0.88rem; color: #cbd5e1; }
    footer { margin-top: 2rem; font-size: 0.82rem; color: #64748b; }
  </style>
</head>
<body>
  <main>
    <h1>Privacy-First Server Analytics</h1>
    <p class="sub">Generated from Caddy JSON logs with GoAccess (zero cookies, zero JS trackers, IPs anonymized, crawlers filtered). Updated ''${UPDATED}.</p>
    <div class="grid">
      <a class="card" href="/all.html"><h2>All Three Domains</h2><p>Combined traffic across corpus-db.org, macro-etym.org &amp; open-bookshelves.org</p></a>
      <a class="card" href="/corpus-db.html"><h2>corpus-db.org</h2><p>Literary corpus web UI &amp; /api/v1/* endpoints</p></a>
      <a class="card" href="/macro-etym.html"><h2>macro-etym.org</h2><p>Macro-Etymological Analyzer Streamlit app</p></a>
      <a class="card" href="/open-bookshelves.html"><h2>open-bookshelves.org</h2><p>Open Bookshelves intertextual graph &amp; Explorer API</p></a>
    </div>
    <footer>Served on loopback 127.0.0.1:8089 only — refreshed every 15 minutes by goaccess-reports.timer.</footer>
  </main>
</body>
</html>
EOF
    '';
  };
  sshKeys = [
    "ssh-rsa AAAAB3NzaC1yc2EAAAABIwAAAQEAuEaxTj1/UVvyXMOMq354epTabzXPPqRCQDlo/vXXHQgqZ9dd4lTU/ol5g59Rmd80WFHvzJFSieJ1a0weXJ8wu9xY6gbjitGaKPlyFQZfwynXeC8jwTRDgih5fjYXBbnIRtRvpSiXkC+jAH019UbgiFRr9Fg5g582iFpXYiIpa2dLnXRs0Sz6sbzoeJL0t566Zt/s8QvfBfzlXvM9AFkHdO+Z88LS4Hh8BN75+9tpkrrQQNOium2gqhHKGpCP0Xf6zPVYJYfpGFOhjKYnl2jihAwHLPHb+dcGdq4Uyj59SEJBtsRPvu3+82X8vFdUmdE22uTzFaw8JJ+rNuYfiAf/tw== jon.reeve@gmail.com"
    "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDqm3Uw8BKvlpTxvcPFUYt3uQ8V72odts2hqStl7CgZ8G4hXlQIc6m1BWaePq1beRCIHEj+h4Of5XiA/nsUk080ff6FwTM6i82P4TE59sbn4Qwtwu/+xNHUO6j3kfIRhR3amIsEeRdpDaX42YvVqVtquCNHQmcqeTSNqfwUKkZKP51tNqvGumPGbtcnQEYEeGOrOv0LOQ4YC83zjnOSYuWfwZ9QxI0FNi9QGG61BtZWmv2pML+AjuGKwaXQsGkFk2Z0JYCyQdYYeOq6jWrefdAAzbPUN9p8QSP5890tS7GgC9f8yQCspz7Ru92/9JO7pM9CthF/PLYIQHa7YIUvLNBN jon@jon-laptop"
  ];
in
{
  imports = [
    (modulesPath + "/profiles/qemu-guest.nix")
    ./module.nix
    ./disko.nix
  ];

  networking.hostName = "corpus-db";
  networking.useDHCP = lib.mkDefault true;
  services.qemuGuest.enable = true;
  time.timeZone = "America/New_York";
  i18n.defaultLocale = "en_US.UTF-8";

  boot.loader.grub = {
    enable = true;
    efiSupport = true;
    efiInstallAsRemovable = true;
  };

  zramSwap = {
    enable = true;
    memoryPercent = 25;
  };

  swapDevices = [
    {
      device = "/var/lib/swapfile";
      size = 2048;
    }
  ];

  # Attached Vultr Block Storage volume (formatted with `mkfs.ext4 -L corpus-data /dev/vdb1`).
  # `nofail` lets the host boot cleanly even before the volume is attached/formatted.
  fileSystems."/var/lib/corpus-db" = {
    device = "/dev/disk/by-label/corpus-data";
    fsType = "ext4";
    options = [
      "noatime"
      "nofail"
      "x-systemd.device-timeout=5s"
    ];
  };

  environment.systemPackages = with pkgs; [
    corpusCliPkg
    macroetymPkg
    openBookshelvesPkg
    goaccess
    git
    rsync
    sqlite
    zstd
    jq
    htop
    vim
  ];

  # Secrets live ONLY on the server in /etc/corpus-db/secrets/server.env (chmod 0600, root:root)
  # and are NEVER committed to Git. See DEPLOY.md for out-of-band provisioning over PQ-safe SSH.

  # Corpus-DB v2 Rust server (loopback only)
  services.corpus-db = {
    enable = true;
    package = corpusServerPkg;
    bind = "127.0.0.1:${toString appPort}";
    publicBaseUrl = "https://${domain}";
    snapshotDir = "/var/lib/corpus-db/releases/current";
    authDbPath = "/var/lib/corpus-db/state/auth.sqlite";
    environmentFile = "-/etc/corpus-db/secrets/server.env";
    memoryMax = "1536M";
  };

  # Macro-Etymological Analyzer Streamlit server (loopback only, co-hosted behind Caddy)
  # Bump memoryMax to "2500M" after upgrading the VPS to 4 GB RAM.
  services.macroetym = {
    enable = true;
    package = macroetymPkg;
    bind = "127.0.0.1";
    port = macroetymPort;
    dataDir = "/var/lib/macroetym";
    dbPath = "/var/lib/macroetym/etymology.sqlite";
    textsDir = "/var/lib/macroetym/texts";
    precomputedCacheDir = "/var/lib/macroetym/cache";
    maxUploadSizeMb = 10;
    memoryMax = "1536M";
  };

  # Open Bookshelves intertextual knowledge graph server (loopback only, read-only Oxigraph behind Caddy)
  services.open-bookshelves = {
    enable = true;
    package = openBookshelvesPkg;
    bind = "127.0.0.1";
    port = openBookshelvesPort;
    dataDir = "/var/lib/open-bookshelves";
    publicBaseUrl = "https://${openBookshelvesDomain}";
    readOnly = true;
    memoryMax = "768M";
    cpuQuota = "150%";
  };

  # Anubis Proof-of-Work challenge proxy — ONLY for human browser HTML routes
  services.anubis.instances.corpus-db = {
    enable = true;
    settings = {
      BIND_NETWORK = "tcp";
      BIND = "127.0.0.1:${toString anubisPort}";
      METRICS_BIND_NETWORK = "tcp";
      METRICS_BIND = "127.0.0.1:9093";
      TARGET = "http://127.0.0.1:${toString appPort}";
      DIFFICULTY = 4;
      SERVE_ROBOTS_TXT = false;
    };
  };

  # Caddy reverse proxy: auto-TLS (ECDSA P-384), JSON access logs, .php probe drop, split API vs browser traffic
  services.caddy = {
    enable = true;
    logFormat = "level INFO";
    globalConfig = ''
      key_type p384
    '';
    virtualHosts =
      {
        ${domain} = {
          extraConfig = ''
            encode zstd gzip

            log {
              output file /var/log/caddy/corpus-db.log {
                mode 0640
                roll_size 50MiB
                roll_keep 20
                roll_keep_for 2160h
              }
              format json
            }

            header {
              TDM-Reservation "1"
              X-Content-Type-Options "nosniff"
              X-Frame-Options "DENY"
              Referrer-Policy "strict-origin-when-cross-origin"
            }

            # Immediately reject WordPress / PHP / dotfile scanner noise
            @probes {
              path *.php /wp-admin* /wp-login* /wp-content* /xmlrpc.php /.env /.git*
            }
            handle @probes {
              respond 404
            }

            # Helpful HTTP 410 Gone migration guide for legacy Corpus-DB v1 API scripts (/api/author/*, /api/id/*, /api/subject/*)
            @legacy_api {
              path /api /api/*
              not path /api/v1/*
            }
            handle @legacy_api {
              header Content-Type "application/json; charset=utf-8"
              header Deprecation "true"
              header Link `<https://corpus-db.org/docs>; rel="successor-version"`
              respond `{"error":"api_v1_retired","status":410,"message":"The legacy Corpus-DB v1 API (/api/id/*, /api/author/*, /api/subject/*) has been retired and replaced by Corpus-DB v2 (/api/v1/*). Please see the new documentation.","docs":"https://corpus-db.org/docs","openapi":"https://corpus-db.org/api/v1/openapi.json","migration":{"/api/id/<pg_id>":"/api/v1/manifestations/pg:<pg_id>","/api/id/<pg_id>/fulltext":"/api/v1/manifestations/pg:<pg_id>/text","/api/author/<name>":"/api/v1/works?author=<name>","/api/subject/<subject>":"/api/v1/works?subject=<subject>"}}` 410
            }

            # Programmatic API, OAuth callbacks, static CSS, portraits, robots.txt bypass Anubis PoW
            @direct {
              path /api/v1/* /auth/* /static/* /portraits/* /robots.txt
            }
            handle @direct {
              reverse_proxy 127.0.0.1:${toString appPort}
            }

            # Human browser HTML routes go through Anubis PoW
            handle {
              reverse_proxy 127.0.0.1:${toString anubisPort} {
                header_up X-Real-Ip {remote_host}
              }
            }
          '';
        };
      }
      // lib.optionalAttrs enableMacroetymPublicDomain {
        ${macroetymDomain} = {
          extraConfig = ''
            encode zstd gzip

            log {
              output file /var/log/caddy/macro-etym.log {
                mode 0640
                roll_size 50MiB
                roll_keep 20
                roll_keep_for 2160h
              }
              format json
            }

            header {
              TDM-Reservation "1"
              X-Content-Type-Options "nosniff"
              X-Frame-Options "SAMEORIGIN"
              Referrer-Policy "strict-origin-when-cross-origin"
            }

            # Serve robots.txt and sitemap.xml directly from the packaged static assets
            @static_seo {
              path /robots.txt /sitemap.xml
            }
            handle @static_seo {
              root * ${macroetymPkg}/share/macroetym
              file_server
            }

            @probes {
              path *.php /wp-admin* /wp-login* /wp-content* /xmlrpc.php /.env /.git*
            }
            handle @probes {
              respond 404
            }

            handle {
              reverse_proxy 127.0.0.1:${toString macroetymPort}
            }
          '';
        };

        "www.${macroetymDomain}" = {
          extraConfig = ''
            redir https://${macroetymDomain}{uri} permanent
          '';
        };
      }
      // lib.optionalAttrs enableOpenBookshelvesPublicDomain {
        ${openBookshelvesDomain} = {
          extraConfig = ''
            encode zstd gzip

            log {
              output file /var/log/caddy/open-bookshelves.log {
                mode 0640
                roll_size 50MiB
                roll_keep 20
                roll_keep_for 2160h
              }
              format json
            }

            header {
              TDM-Reservation "1"
              X-Content-Type-Options "nosniff"
              X-Frame-Options "SAMEORIGIN"
              Referrer-Policy "strict-origin-when-cross-origin"
            }

            @probes {
              path *.php /wp-admin* /wp-login* /wp-content* /xmlrpc.php /.env /.git*
            }
            handle @probes {
              respond 404
            }

            handle {
              reverse_proxy 127.0.0.1:${toString openBookshelvesPort}
            }
          '';
        };

        "www.${openBookshelvesDomain}" = {
          extraConfig = ''
            redir https://${openBookshelvesDomain}{uri} permanent
          '';
        };
      }
      // {
        # Private loopback-only GoAccess analytics hub (access via: ssh -L 8089:127.0.0.1:8089 jon@corpus-db.org)
        ":${toString goaccessPort}" = {
          extraConfig = ''
            bind 127.0.0.1
            root * /var/lib/goaccess/html
            file_server
          '';
        };
      };
  };

  # Privacy-first GoAccess analytics report generator (runs every 15 minutes against Caddy JSON logs)
  systemd.services.goaccess-reports = {
    description = "Generate GoAccess HTML analytics dashboards from Caddy JSON logs";
    after = [ "caddy.service" ];
    serviceConfig = {
      Type = "oneshot";
      User = "caddy";
      Group = "caddy";
      ExecStart = "${goaccessReportScript}/bin/update-goaccess-reports";
      MemoryMax = "256M";
      CPUQuota = "50%";
      ProtectSystem = "strict";
      ProtectHome = true;
      PrivateTmp = true;
      NoNewPrivileges = true;
      ReadOnlyPaths = [ "/var/log/caddy" ];
      ReadWritePaths = [ "/var/lib/goaccess" ];
    };
  };

  systemd.timers.goaccess-reports = {
    description = "Refresh GoAccess analytics dashboards every 15 minutes";
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnBootSec = "2min";
      OnUnitActiveSec = "15min";
      Persistent = true;
    };
  };

  # CrowdSec IPS watching SSH & Caddy JSON access logs
  services.crowdsec = {
    enable = true;
    autoUpdateService = true;
    extraGroups = [
      "systemd-journal"
      "caddy"
    ];
    readOnlyPaths = [ "/var/log/caddy" ];
    hub.collections = [
      "crowdsecurity/linux"
      "crowdsecurity/sshd"
      "crowdsecurity/caddy"
      "crowdsecurity/http-cve"
    ];
    settings = {
      config.api.server.enable = true;
      acquisitions = [
        {
          source = "journalctl";
          journalctl_filter = [ "_SYSTEMD_UNIT=sshd.service" ];
          labels.type = "syslog";
        }
        {
          filenames = [
            "/var/log/caddy/access.log"
            "/var/log/caddy/corpus-db.log"
            "/var/log/caddy/macro-etym.log"
            "/var/log/caddy/open-bookshelves.log"
          ];
          labels.type = "caddy";
        }
      ];
    };
  };

  services.crowdsec-firewall-bouncer.enable = true;

  # Immediately firewall-ban automated scanners probing PHP, WordPress, dotfiles, or Vite /@fs/ paths
  environment.etc."crowdsec/scenarios/local-php-probe-ban.yaml".text = ''
    type: leaky
    name: local/php-wp-probe-ban
    description: "Ban scanners probing .php, WordPress, .env, .git, .svn, or /@fs/ paths (none of which exist on this host)"
    filter: >-
      evt.Meta.service == 'http' &&
      (
        Lower(evt.Meta.http_path) endsWith '.php' ||
        Lower(evt.Meta.http_path) contains '/wp-admin' ||
        Lower(evt.Meta.http_path) contains '/wp-login' ||
        Lower(evt.Meta.http_path) contains '/wp-content' ||
        Lower(evt.Meta.http_path) contains '/wp-includes' ||
        Lower(evt.Meta.http_path) contains '/.env' ||
        Lower(evt.Meta.http_path) contains '/.git' ||
        Lower(evt.Meta.http_path) contains '/.svn' ||
        Lower(evt.Meta.http_path) contains '/@fs/' ||
        Lower(evt.Meta.http_path) contains 'wlwmanifest.xml'
      )
    groupby: "evt.Meta.source_ip"
    capacity: 1
    leakspeed: "10m"
    blackhole: 10m
    labels:
      remediation: true
      classification:
        - attack.T1595
      behavior: "http:scan"
      label: "PHP / WordPress / Dotfile Scanner"
      spoofable: 0
      service: http
      confidence: 3
  '';

  # Hardened SSH & strict firewall (only 22, 80, 443)
  services.openssh = {
    enable = true;
    settings = {
      PermitRootLogin = "prohibit-password";
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
    };
  };

  networking.firewall = {
    enable = true;
    allowedTCPPorts = [
      22
      80
      443
    ];
  };

  users.users.root.openssh.authorizedKeys.keys = sshKeys;

  users.users.jon = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    openssh.authorizedKeys.keys = sshKeys;
  };

  security.sudo.wheelNeedsPassword = false;

  # Allow unprivileged snapshot/data uploads, and keep root-only secrets dir
  systemd.tmpfiles.rules = [
    "d /etc/corpus-db/secrets 0700 root root -"
    "d /var/lib/corpus-db 0755 root root -"
    "d /var/lib/corpus-db/releases 0755 jon users -"
    "d /var/lib/macroetym 0755 jon users -"
    "d /var/lib/macroetym/texts 0755 jon users -"
    "d /var/lib/macroetym/cache 0755 jon users -"
    "d /var/lib/open-bookshelves 0755 jon users -"
    "d /var/lib/open-bookshelves/graphs 0755 jon users -"
    "d /var/lib/open-bookshelves/covers 0755 jon users -"
    "d /var/lib/open-bookshelves/store 0755 jon users -"
    "d /var/lib/goaccess 0750 caddy caddy -"
    "d /var/lib/goaccess/html 0750 caddy caddy -"
    "d /var/log/caddy 0750 caddy caddy -"
    "z /var/log/caddy/*.log 0640 caddy caddy -"
  ];

  nix.settings = {
    experimental-features = [
      "nix-command"
      "flakes"
    ];
    trusted-users = [
      "root"
      "@wheel"
    ];
    auto-optimise-store = true;
  };

  system.stateVersion = "25.05";
}
