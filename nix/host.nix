# Portable NixOS VPS configuration for Corpus-DB v2 (2 GB+ RAM, 55 GB root + optional Vultr Block Storage).
{
  lib,
  modulesPath,
  pkgs,
  corpusServerPkg,
  corpusCliPkg,
  macroetymPkg,
  ...
}:
let
  domain = "corpus-db.org";
  macroetymDomain = "macro-etym.org";
  enableMacroetymPublicDomain = true;
  anubisPort = 8923;
  appPort = 8081;
  macroetymPort = 8501;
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
    "d /var/log/caddy 0750 caddy caddy -"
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
