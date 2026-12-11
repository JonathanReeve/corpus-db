# Portable NixOS VPS configuration for Corpus-DB v2 (4-8 GB RAM, 100-200 GB disk).
{
  config,
  lib,
  pkgs,
  corpusServerPkg,
  corpusCliPkg,
  ...
}:
let
  domain = "corpus-db.org";
  anubisPort = 8923;
  appPort = 8080;
in
{
  imports = [
    ./module.nix
    ./disko.nix
  ];

  networking.hostName = "corpus-db";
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

  environment.systemPackages = with pkgs; [
    corpusCliPkg
    git
    rsync
    sqlite
    zstd
    jq
    htop
    vim
  ];

  # Declarative secrets via agenix (populate nix/secrets/*.age before deploying)
  age.secrets = lib.mkIf (builtins.pathExists ./secrets/cookie-secret.age) {
    cookie-secret.file = ./secrets/cookie-secret.age;
    orcid-client-secret.file = ./secrets/orcid-client-secret.age;
    github-client-secret.file = ./secrets/github-client-secret.age;
  };

  # Corpus-DB v2 Rust server (loopback only)
  services.corpus-db = {
    enable = true;
    package = corpusServerPkg;
    bind = "127.0.0.1:${toString appPort}";
    publicBaseUrl = "https://${domain}";
    snapshotDir = "/var/lib/corpus-db/releases/current";
    authDbPath = "/var/lib/corpus-db/state/auth.sqlite";
    cookieSecretFile =
      if builtins.pathExists ./secrets/cookie-secret.age then
        config.age.secrets.cookie-secret.path
      else
        null;
    orcidClientSecretFile =
      if builtins.pathExists ./secrets/orcid-client-secret.age then
        config.age.secrets.orcid-client-secret.path
      else
        null;
    githubClientSecretFile =
      if builtins.pathExists ./secrets/github-client-secret.age then
        config.age.secrets.github-client-secret.path
      else
        null;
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

  # Caddy reverse proxy: auto-TLS, JSON access logs, .php probe drop, split API vs browser traffic
  services.caddy = {
    enable = true;
    logFormat = "level INFO";
    virtualHosts.${domain} = {
      extraConfig = ''
        encode zstd gzip

        log {
          output file /var/log/caddy/access.log {
            roll_size 50MiB
            roll_keep 10
            roll_keep_for 720h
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

        # Programmatic API, OAuth callbacks, static CSS, robots.txt bypass Anubis PoW
        @direct {
          path /api/v1/* /auth/* /static/* /robots.txt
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
          filenames = [ "/var/log/caddy/access.log" ];
          labels.type = "caddy";
        }
      ];
    };
  };

  services.crowdsec-firewall-bouncer.enable = true;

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

  users.users.jon = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    openssh.authorizedKeys.keys = [
      "ssh-rsa AAAAB3NzaC1yc2EAAAABIwAAAQEAuEaxTj1/UVvyXMOMq354epTabzXPPqRCQDlo/vXXHQgqZ9dd4lTU/ol5g59Rmd80WFHvzJFSieJ1a0weXJ8wu9xY6gbjitGaKPlyFQZfwynXeC8jwTRDgih5fjYXBbnIRtRvpSiXkC+jAH019UbgiFRr9Fg5g582iFpXYiIpa2dLnXRs0Sz6sbzoeJL0t566Zt/s8QvfBfzlXvM9AFkHdO+Z88LS4Hh8BN75+9tpkrrQQNOium2gqhHKGpCP0Xf6zPVYJYfpGFOhjKYnl2jihAwHLPHb+dcGdq4Uyj59SEJBtsRPvu3+82X8vFdUmdE22uTzFaw8JJ+rNuYfiAf/tw== jon.reeve@gmail.com"
      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDqm3Uw8BKvlpTxvcPFUYt3uQ8V72odts2hqStl7CgZ8G4hXlQIc6m1BWaePq1beRCIHEj+h4Of5XiA/nsUk080ff6FwTM6i82P4TE59sbn4Qwtwu/+xNHUO6j3kfIRhR3amIsEeRdpDaX42YvVqVtquCNHQmcqeTSNqfwUKkZKP51tNqvGumPGbtcnQEYEeGOrOv0LOQ4YC83zjnOSYuWfwZ9QxI0FNi9QGG61BtZWmv2pML+AjuGKwaXQsGkFk2Z0JYCyQdYYeOq6jWrefdAAzbPUN9p8QSP5890tS7GgC9f8yQCspz7Ru92/9JO7pM9CthF/PLYIQHa7YIUvLNBN jon@jon-laptop"
    ];
  };

  security.sudo.wheelNeedsPassword = false;

  # Allow unprivileged snapshot uploads into /var/lib/corpus-db/releases
  systemd.tmpfiles.rules = [
    "d /var/lib/corpus-db 0755 root root -"
    "d /var/lib/corpus-db/releases 0755 jon users -"
    "d /var/log/caddy 0750 caddy caddy -"
  ];

  nix.settings = {
    experimental-features = [
      "nix-command"
      "flakes"
    ];
    auto-optimise-store = true;
  };

  system.stateVersion = "25.05";
}
