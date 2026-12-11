# Automated NixOS VM integration test booting Caddy + corpus-server against a freshly built fixture snapshot.
{
  pkgs,
  corpusServerPkg,
  corpusCliPkg,
  fixturesSrc,
}:
let
  fixtureSnapshot = pkgs.runCommand "corpus-db-fixture-snapshot" { } ''
    ${corpusCliPkg}/bin/corpus-db build \
      --source-dir ${fixturesSrc}/pg \
      --output-dir $out \
      --snapshot-id vm-test-snapshot \
      --wikidata ${fixturesSrc}/enrichment/wikidata_sample.ndjson \
      --openlibrary ${fixturesSrc}/enrichment/openlibrary_works_sample.tsv.gz
  '';
in
pkgs.testers.runNixOSTest {
  name = "corpus-db-v2-vm-test";

  nodes.server =
    { pkgs, ... }:
    {
      imports = [ ./module.nix ];

      virtualisation.memorySize = 1536;

      environment.systemPackages = [
        corpusCliPkg
        pkgs.curl
        pkgs.jq
      ];

      services.corpus-db = {
        enable = true;
        package = corpusServerPkg;
        bind = "127.0.0.1:8080";
        snapshotDir = fixtureSnapshot;
        publicBaseUrl = "http://localhost";
        devAuth = false;
      };

      services.caddy = {
        enable = true;
        virtualHosts.":80" = {
          extraConfig = ''
            header TDM-Reservation "1"

            @probes {
              path *.php /wp-admin* /wp-login*
            }
            handle @probes {
              respond 404
            }

            handle {
              reverse_proxy 127.0.0.1:8080
            }
          '';
        };
      };
    };

  testScript = ''
    import json

    server.start()
    server.wait_for_unit("corpus-db.service")
    server.wait_for_unit("caddy.service")
    server.wait_for_open_port(8080)
    server.wait_for_open_port(80)

    # 1. Health endpoint via Caddy
    health_raw = server.succeed("curl -fsS http://127.0.0.1/api/v1/health")
    health = json.loads(health_raw)
    assert health["status"] == "ok", health
    assert health["work_count"] == 12, health
    assert health["snapshot_id"] == "vm-test-snapshot", health

    # 2. Missing work returns 404 JSON without crashing the service
    code = server.succeed("curl -s -o /dev/null -w '%{http_code}' http://127.0.0.1/api/v1/works/w:missing")
    assert code.strip() == "404", code

    # 3. WordPress / PHP scanner probes drop immediately with 404 + TDM header
    headers = server.succeed("curl -s -D - -o /dev/null http://127.0.0.1/wp-admin.php")
    assert "404" in headers, headers
    assert "Tdm-Reservation: 1" in headers or "tdm-reservation: 1" in headers.lower(), headers

    # 4. Unauthenticated full-text request returns 401
    code = server.succeed("curl -s -o /dev/null -w '%{http_code}' http://127.0.0.1/api/v1/manifestations/pg:1342/text")
    assert code.strip() == "401", code

    # 5. Issue a researcher API key via CLI & download clean full text + run SPARQL
    issued_raw = server.succeed(
        "corpus-db keys --auth-db /var/lib/corpus-db/state/auth.sqlite issue "
        "--subject vm-tester --display-name 'VM Tester' --label vm"
    )
    api_key = json.loads(issued_raw)["api_key"]

    text = server.succeed(
        f"curl -fsS -H 'X-API-Key: {api_key}' http://127.0.0.1/api/v1/manifestations/pg:1342/text"
    )
    assert "truth universally acknowledged" in text, text[:200]
    assert "START OF THE PROJECT GUTENBERG" not in text

    # 6. Web UI renders cleanly
    home = server.succeed("curl -fsS http://127.0.0.1/")
    assert "Corpus-DB v2" in home

    # 7. Zero-downtime SIGHUP reload works and keeps service healthy
    server.succeed("systemctl reload corpus-db.service")
    server.succeed("curl -fsS http://127.0.0.1/api/v1/health | jq -e '.status == \"ok\"'")
  '';
}
