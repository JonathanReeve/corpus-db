-- Corpus-DB v2 Read-Only Snapshot Index Schema (SQLite + FTS5)
-- Part of each immutable release snapshot (/var/lib/corpus-db/releases/<id>/index.sqlite)

PRAGMA foreign_keys = ON;

CREATE TABLE IF NOT EXISTS snapshot_meta (
    key TEXT PRIMARY KEY,
    value TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS works (
    work_id TEXT PRIMARY KEY,
    title TEXT NOT NULL,
    sort_title TEXT NOT NULL,
    original_pub_year INTEGER,
    wikidata_qid TEXT,
    openlibrary_key TEXT,
    viaf_id TEXT,
    primary_language TEXT,
    description TEXT,
    best_manifestation_id TEXT,
    best_quality_rank INTEGER NOT NULL DEFAULT 0,
    total_downloads INTEGER NOT NULL DEFAULT 0
);

CREATE INDEX IF NOT EXISTS idx_works_pub_year ON works(original_pub_year);
CREATE INDEX IF NOT EXISTS idx_works_language ON works(primary_language);
CREATE INDEX IF NOT EXISTS idx_works_wikidata ON works(wikidata_qid);
CREATE INDEX IF NOT EXISTS idx_works_downloads ON works(total_downloads DESC, work_id ASC);
CREATE INDEX IF NOT EXISTS idx_works_sort_title ON works(sort_title, work_id);

CREATE TABLE IF NOT EXISTS agents (
    agent_id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    sort_name TEXT NOT NULL,
    birth_year INTEGER,
    death_year INTEGER,
    wikidata_qid TEXT,
    viaf_id TEXT,
    gender TEXT,
    nationality TEXT
);

CREATE INDEX IF NOT EXISTS idx_agents_name ON agents(name COLLATE NOCASE);
CREATE INDEX IF NOT EXISTS idx_agents_sort_name ON agents(sort_name COLLATE NOCASE);

CREATE TABLE IF NOT EXISTS work_agents (
    work_id TEXT NOT NULL REFERENCES works(work_id) ON DELETE CASCADE,
    agent_id TEXT NOT NULL REFERENCES agents(agent_id) ON DELETE CASCADE,
    role TEXT NOT NULL,
    PRIMARY KEY (work_id, agent_id, role)
);

CREATE INDEX IF NOT EXISTS idx_work_agents_agent ON work_agents(agent_id, role);

CREATE TABLE IF NOT EXISTS work_subjects (
    work_id TEXT NOT NULL REFERENCES works(work_id) ON DELETE CASCADE,
    scheme TEXT NOT NULL,
    value TEXT NOT NULL,
    PRIMARY KEY (work_id, scheme, value)
);

CREATE INDEX IF NOT EXISTS idx_work_subjects_scheme_value ON work_subjects(scheme, value COLLATE NOCASE);
CREATE INDEX IF NOT EXISTS idx_work_subjects_work ON work_subjects(work_id, scheme);

CREATE TABLE IF NOT EXISTS expressions (
    expression_id TEXT PRIMARY KEY,
    work_id TEXT NOT NULL REFERENCES works(work_id) ON DELETE CASCADE,
    language TEXT NOT NULL,
    translator TEXT,
    spelling_variant TEXT
);

CREATE INDEX IF NOT EXISTS idx_expressions_work ON expressions(work_id);
CREATE INDEX IF NOT EXISTS idx_expressions_lang ON expressions(language);

CREATE TABLE IF NOT EXISTS manifestations (
    manifestation_id TEXT PRIMARY KEY,
    expression_id TEXT NOT NULL REFERENCES expressions(expression_id) ON DELETE CASCADE,
    work_id TEXT NOT NULL REFERENCES works(work_id) ON DELETE CASCADE,
    source_id TEXT NOT NULL,
    source_record_id TEXT NOT NULL,
    source_url TEXT,
    title TEXT NOT NULL,
    language TEXT NOT NULL,
    license_spdx TEXT NOT NULL,
    license_category TEXT NOT NULL,
    us_public_domain INTEGER NOT NULL DEFAULT 1,
    rights_statement TEXT,
    markup_format TEXT NOT NULL,
    quality_tier TEXT NOT NULL,
    quality_rank INTEGER NOT NULL,
    word_count INTEGER NOT NULL DEFAULT 0,
    char_count INTEGER NOT NULL DEFAULT 0,
    chapter_count INTEGER NOT NULL DEFAULT 0,
    has_verse INTEGER NOT NULL DEFAULT 0,
    has_drama INTEGER NOT NULL DEFAULT 0,
    has_paratext INTEGER NOT NULL DEFAULT 0,
    minhash_hex TEXT,
    issued_date TEXT,
    downloads INTEGER NOT NULL DEFAULT 0,
    raw_blob_sha256 TEXT,
    clean_html_blob_sha256 TEXT,
    plain_text_blob_sha256 TEXT,
    segments_blob_sha256 TEXT,
    tei_blob_sha256 TEXT
);

CREATE INDEX IF NOT EXISTS idx_manifestations_work ON manifestations(work_id, quality_rank DESC);
CREATE INDEX IF NOT EXISTS idx_manifestations_source ON manifestations(source_id, source_record_id);
CREATE INDEX IF NOT EXISTS idx_manifestations_license ON manifestations(license_category, license_spdx);
CREATE INDEX IF NOT EXISTS idx_manifestations_quality ON manifestations(quality_tier, quality_rank DESC);
CREATE INDEX IF NOT EXISTS idx_manifestations_lang ON manifestations(language);

CREATE TABLE IF NOT EXISTS segments_toc (
    manifestation_id TEXT NOT NULL REFERENCES manifestations(manifestation_id) ON DELETE CASCADE,
    segment_idx INTEGER NOT NULL,
    division TEXT NOT NULL,
    kind TEXT NOT NULL,
    title TEXT,
    word_count INTEGER NOT NULL DEFAULT 0,
    char_offset INTEGER NOT NULL DEFAULT 0,
    char_len INTEGER NOT NULL DEFAULT 0,
    PRIMARY KEY (manifestation_id, segment_idx)
);

CREATE VIRTUAL TABLE IF NOT EXISTS texts_fts USING fts5(
    manifestation_id UNINDEXED,
    work_id UNINDEXED,
    title,
    authors,
    subjects,
    body,
    tokenize = 'unicode61 remove_diacritics 2'
);
