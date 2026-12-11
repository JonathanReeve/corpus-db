use std::path::PathBuf;
use std::process::Command;

use tempfile::TempDir;

fn corpus_db_bin() -> PathBuf {
    PathBuf::from(env!("CARGO_BIN_EXE_corpus-db"))
}

fn fixtures_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("..")
        .join("fixtures")
}

#[test]
fn cli_build_verify_query_search_chapters_keys_and_publish_dry_run() {
    let tmp = TempDir::new().expect("tempdir");
    let snap_dir = tmp.path().join("releases/cli-test-001");
    let auth_db = tmp.path().join("state/auth.sqlite");
    let fixtures = fixtures_dir();

    // 1. Build snapshot
    let out = Command::new(corpus_db_bin())
        .args([
            "build",
            "--source-dir",
            fixtures.join("pg").to_str().unwrap(),
            "--output-dir",
            snap_dir.to_str().unwrap(),
            "--snapshot-id",
            "cli-test-001",
            "--wikidata",
            fixtures
                .join("enrichment/wikidata_sample.ndjson")
                .to_str()
                .unwrap(),
            "--openlibrary",
            fixtures
                .join("enrichment/openlibrary_works_sample.tsv.gz")
                .to_str()
                .unwrap(),
        ])
        .output()
        .expect("run build");
    assert!(
        out.status.success(),
        "build failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let build_json: serde_json::Value =
        serde_json::from_slice(&out.stdout).expect("build JSON output");
    assert_eq!(build_json["manifest"]["work_count"], 12);
    assert_eq!(build_json["skipped_non_pd"], 1);

    // 2. Verify snapshot
    let out = Command::new(corpus_db_bin())
        .args(["verify", "--snapshot-dir", snap_dir.to_str().unwrap()])
        .output()
        .expect("run verify");
    assert!(out.status.success());

    // 3. Query NDJSON (Nushell-friendly)
    let out = Command::new(corpus_db_bin())
        .args([
            "query",
            "--snapshot-dir",
            snap_dir.to_str().unwrap(),
            "--lcc",
            "PR",
            "--year-min",
            "1800",
            "--year-max",
            "1899",
            "--ndjson",
        ])
        .output()
        .expect("run query");
    assert!(out.status.success());
    let lines: Vec<&str> = std::str::from_utf8(&out.stdout)
        .unwrap()
        .lines()
        .filter(|l| !l.trim().is_empty())
        .collect();
    assert!(
        lines.len() >= 4,
        "expected >=4 19th-c. PR works, got {}",
        lines.len()
    );

    // 4. KWIC Search
    let out = Command::new(corpus_db_bin())
        .args([
            "search",
            "--snapshot-dir",
            snap_dir.to_str().unwrap(),
            "Ishmael",
        ])
        .output()
        .expect("run search");
    assert!(out.status.success());
    let hits: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(hits.as_array().unwrap().len(), 1);

    // 5. Chapters JSON
    let out = Command::new(corpus_db_bin())
        .args([
            "chapters",
            "--snapshot-dir",
            snap_dir.to_str().unwrap(),
            "pg:1342",
        ])
        .output()
        .expect("run chapters");
    assert!(out.status.success());
    let segs: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(segs.as_array().unwrap().len() >= 5);

    // 6. Publish dry-run
    let out = Command::new(corpus_db_bin())
        .args([
            "publish",
            "--snapshot-dir",
            snap_dir.to_str().unwrap(),
            "--host",
            "jon@corpus-db.org",
            "--dry-run",
        ])
        .output()
        .expect("run publish dry-run");
    assert!(out.status.success());
    let pub_json: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(pub_json["dry_run"], true);

    // 7. Keys issue -> list -> grant -> revoke
    let out = Command::new(corpus_db_bin())
        .args([
            "keys",
            "--auth-db",
            auth_db.to_str().unwrap(),
            "issue",
            "--subject",
            "cli-tester",
            "--display-name",
            "CLI Researcher",
            "--label",
            "CLI Key",
        ])
        .output()
        .expect("run keys issue");
    assert!(out.status.success());
    let issued: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    let user_id = issued["user_id"].as_str().unwrap();
    let key_id = issued["key_id"].as_str().unwrap();
    assert!(issued["api_key"].as_str().unwrap().starts_with("cdb_live_"));

    let out = Command::new(corpus_db_bin())
        .args([
            "keys",
            "--auth-db",
            auth_db.to_str().unwrap(),
            "grant",
            "--user-id",
            user_id,
            "--daily-limit",
            "5000",
            "--rpm",
            "240",
        ])
        .output()
        .expect("run keys grant");
    assert!(out.status.success());

    let out = Command::new(corpus_db_bin())
        .args([
            "keys",
            "--auth-db",
            auth_db.to_str().unwrap(),
            "revoke",
            "--key-id",
            key_id,
        ])
        .output()
        .expect("run keys revoke");
    assert!(out.status.success());
}
