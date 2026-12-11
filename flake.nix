{
  description = "Corpus-DB v2 — Modern open literary corpus database, API, and ETL pipeline";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    crane.url = "github:ipetkov/crane";
    flake-utils.url = "github:numtide/flake-utils";
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    deploy-rs = {
      url = "github:serokell/deploy-rs";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      crane,
      flake-utils,
      agenix,
      disko,
      deploy-rs,
    }:
    let
      supportedSystems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      perSystem = flake-utils.lib.eachSystem supportedSystems (
        system:
        let
          pkgs = import nixpkgs { inherit system; };
          inherit (pkgs) lib;
          craneLib = crane.mkLib pkgs;

          # Include SQL migrations, Askama templates, static assets, and offline fixtures in source
          sqlFilter = path: _type: builtins.match ".*\\.sql$" path != null;
          assetFilter =
            path: _type:
            builtins.match ".*\\.(html|css|js|svg|txt|rdf|json|jsonl|ndjson|tsv|gz)$" path != null;
          src = lib.cleanSourceWith {
            src = ./.;
            filter =
              path: type:
              (sqlFilter path type)
              || (assetFilter path type)
              || (craneLib.filterCargoSources path type);
          };

          commonArgs = {
            inherit src;
            pname = "corpus-db";
            version = "2.0.0-alpha.1";
            strictDeps = true;
            nativeBuildInputs = with pkgs; [
              pkg-config
              clang
              cmake
              perl
            ];
            buildInputs = with pkgs; [
              sqlite
              zstd
              llvmPackages.libclang.lib
            ] ++ lib.optionals stdenv.hostPlatform.isDarwin [
              libiconv
            ];
            LIBCLANG_PATH = "${pkgs.llvmPackages.libclang.lib}/lib";
            ZSTD_SYS_USE_PKG_CONFIG = "1";
          };

          cargoArtifacts = craneLib.buildDepsOnly commonArgs;

          corpus-server = craneLib.buildPackage (
            commonArgs
            // {
              inherit cargoArtifacts;
              pname = "corpus-server";
              cargoExtraArgs = "-p corpus-server";
              doCheck = false;
            }
          );

          corpus-cli = craneLib.buildPackage (
            commonArgs
            // {
              inherit cargoArtifacts;
              pname = "corpus-cli";
              cargoExtraArgs = "-p corpus-cli";
              doCheck = false;
            }
          );
        in
        {
          checks = {
            inherit corpus-server corpus-cli;

            corpus-clippy = craneLib.cargoClippy (
              commonArgs
              // {
                inherit cargoArtifacts;
                cargoClippyExtraArgs = "--all-targets -- --deny warnings";
              }
            );

            corpus-fmt = craneLib.cargoFmt {
              inherit src;
              pname = "corpus-db";
              version = "2.0.0-alpha.1";
            };

            corpus-nextest = craneLib.cargoNextest (
              commonArgs
              // {
                inherit cargoArtifacts;
                partitions = 1;
                partitionType = "count";
              }
            );
          }
          // lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
            vm-test = import ./nix/vm-test.nix {
              inherit pkgs;
              corpusServerPkg = corpus-server;
              corpusCliPkg = corpus-cli;
              fixturesSrc = ./fixtures;
            };
          };

          packages = {
            inherit corpus-server corpus-cli;
            default = corpus-server;
          };

          devShells.default = craneLib.devShell {
            checks = { };
            packages =
              with pkgs;
              [
                rust-analyzer
                cargo-nextest
                pkg-config
                clang
                cmake
                perl
                sqlite
                zstd
                duckdb
                nushell
                rsync
                caddy
              ]
              ++ lib.optionals stdenv.hostPlatform.isLinux [
                anubis
                crowdsec
              ];
            LIBCLANG_PATH = "${pkgs.llvmPackages.libclang.lib}/lib";
            ZSTD_SYS_USE_PKG_CONFIG = "1";
          };
        }
      );
      nixosSystem = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = {
          corpusServerPkg = perSystem.packages.x86_64-linux.corpus-server;
          corpusCliPkg = perSystem.packages.x86_64-linux.corpus-cli;
        };
        modules = [
          agenix.nixosModules.default
          disko.nixosModules.disko
          ./nix/host.nix
        ];
      };
    in
    perSystem
    // {
      nixosModules.default = import ./nix/module.nix;

      nixosConfigurations.corpus-db = nixosSystem;

      deploy.nodes.corpus-db = {
        hostname = "corpus-db.org";
        sshUser = "jon";
        user = "root";
        magicRollback = true;
        autoRollback = true;
        profiles.system = {
          path = deploy-rs.lib.x86_64-linux.activate.nixos nixosSystem;
        };
      };
    };
}
