use std::path::PathBuf;

use corpus_core::{Snapshot, WorksFilter};
use nu_plugin::{
    EngineInterface, EvaluatedCall, MsgPackSerializer, Plugin, PluginCommand, SimplePluginCommand,
    serve_plugin,
};
use nu_protocol::{Category, LabeledError, Record, Signature, SyntaxShape, Type, Value};

struct CorpusDbPlugin;

impl Plugin for CorpusDbPlugin {
    fn version(&self) -> String {
        env!("CARGO_PKG_VERSION").to_string()
    }

    fn commands(&self) -> Vec<Box<dyn PluginCommand<Plugin = Self>>> {
        vec![
            Box::new(CorpusWorksCmd),
            Box::new(CorpusSearchCmd),
            Box::new(CorpusChaptersCmd),
        ]
    }
}

struct CorpusWorksCmd;

impl SimplePluginCommand for CorpusWorksCmd {
    type Plugin = CorpusDbPlugin;

    fn name(&self) -> &str {
        "corpus works"
    }

    fn description(&self) -> &str {
        "Query works from a local Corpus-DB v2 snapshot as a structured Nushell table"
    }

    fn signature(&self) -> Signature {
        Signature::build(PluginCommand::name(self))
            .required_named(
                "snapshot-dir",
                SyntaxShape::Filepath,
                "Path to immutable Corpus-DB snapshot directory",
                Some('s'),
            )
            .named("author", SyntaxShape::String, "Filter by author name", None)
            .named("title", SyntaxShape::String, "Filter by title", None)
            .named("lcc", SyntaxShape::String, "Filter by LCC prefix", None)
            .named("lcsh", SyntaxShape::String, "Filter by LCSH subject", None)
            .named("lang", SyntaxShape::String, "Filter by language code", None)
            .named("genre", SyntaxShape::String, "Filter by genre", None)
            .named("setting", SyntaxShape::String, "Filter by narrative setting", None)
            .named("year-min", SyntaxShape::Int, "Minimum publication year", None)
            .named("year-max", SyntaxShape::Int, "Maximum publication year", None)
            .named("limit", SyntaxShape::Int, "Maximum rows to return (default 50)", Some('l'))
            .input_output_type(Type::Nothing, Type::table())
            .category(Category::Database)
    }

    fn run(
        &self,
        _plugin: &CorpusDbPlugin,
        _engine: &EngineInterface,
        call: &EvaluatedCall,
        _input: &Value,
    ) -> Result<Value, LabeledError> {
        let span = call.head;
        let snap_dir: String = call.get_flag("snapshot-dir")?.ok_or_else(|| {
            LabeledError::new("missing --snapshot-dir").with_label("required", span)
        })?;
        let filter = WorksFilter {
            author: call.get_flag("author")?,
            title: call.get_flag("title")?,
            lcc: call.get_flag("lcc")?,
            lcsh: call.get_flag("lcsh")?,
            lang: call.get_flag("lang")?,
            genre: call.get_flag("genre")?,
            setting: call.get_flag("setting")?,
            year_min: call.get_flag::<i64>("year-min")?.map(|v| v as i32),
            year_max: call.get_flag::<i64>("year-max")?.map(|v| v as i32),
            limit: call.get_flag::<i64>("limit")?.map(|v| v.max(1) as usize),
            ..Default::default()
        };

        let snap = Snapshot::open(&PathBuf::from(snap_dir))
            .map_err(|e| LabeledError::new(e.to_string()).with_label("snapshot error", span))?;
        let page = snap
            .sqlite
            .list_works(&filter)
            .map_err(|e| LabeledError::new(e.to_string()).with_label("query error", span))?;

        let rows: Vec<Value> = page
            .items
            .into_iter()
            .map(|w| {
                let mut rec = Record::new();
                rec.push("work_id", Value::string(w.work_id, span));
                rec.push("title", Value::string(w.title, span));
                rec.push(
                    "original_pub_year",
                    match w.original_pub_year {
                        Some(y) => Value::int(i64::from(y), span),
                        None => Value::nothing(span),
                    },
                );
                rec.push(
                    "primary_language",
                    match w.primary_language {
                        Some(l) => Value::string(l, span),
                        None => Value::nothing(span),
                    },
                );
                rec.push(
                    "wikidata_qid",
                    match w.wikidata_qid {
                        Some(q) => Value::string(q, span),
                        None => Value::nothing(span),
                    },
                );
                rec.push(
                    "best_manifestation_id",
                    match w.best_manifestation_id {
                        Some(m) => Value::string(m, span),
                        None => Value::nothing(span),
                    },
                );
                rec.push("total_downloads", Value::int(w.total_downloads, span));
                let authors: Vec<Value> = w
                    .agents
                    .into_iter()
                    .map(|a| Value::string(a.agent.name, span))
                    .collect();
                rec.push("authors", Value::list(authors, span));
                Value::record(rec, span)
            })
            .collect();

        Ok(Value::list(rows, span))
    }
}

struct CorpusSearchCmd;

impl SimplePluginCommand for CorpusSearchCmd {
    type Plugin = CorpusDbPlugin;

    fn name(&self) -> &str {
        "corpus search"
    }

    fn description(&self) -> &str {
        "Run BM25 KWIC concordance search against a local Corpus-DB v2 snapshot"
    }

    fn signature(&self) -> Signature {
        Signature::build(PluginCommand::name(self))
            .required("query", SyntaxShape::String, "Full-text search query")
            .required_named(
                "snapshot-dir",
                SyntaxShape::Filepath,
                "Path to immutable Corpus-DB snapshot directory",
                Some('s'),
            )
            .named("lang", SyntaxShape::String, "Optional language filter", None)
            .named("limit", SyntaxShape::Int, "Maximum hits (default 20)", Some('l'))
            .input_output_type(Type::Nothing, Type::table())
            .category(Category::Database)
    }

    fn run(
        &self,
        _plugin: &CorpusDbPlugin,
        _engine: &EngineInterface,
        call: &EvaluatedCall,
        _input: &Value,
    ) -> Result<Value, LabeledError> {
        let span = call.head;
        let query: String = call.req(0)?;
        let snap_dir: String = call.get_flag("snapshot-dir")?.ok_or_else(|| {
            LabeledError::new("missing --snapshot-dir").with_label("required", span)
        })?;
        let lang: Option<String> = call.get_flag("lang")?;
        let limit = call
            .get_flag::<i64>("limit")?
            .map(|v| v.max(1) as usize)
            .unwrap_or(20);

        let snap = Snapshot::open(&PathBuf::from(snap_dir))
            .map_err(|e| LabeledError::new(e.to_string()).with_label("snapshot error", span))?;
        let hits = snap
            .sqlite
            .search_kwic(&query, lang.as_deref(), limit, 0)
            .map_err(|e| LabeledError::new(e.to_string()).with_label("search error", span))?;

        let rows: Vec<Value> = hits
            .into_iter()
            .map(|h| {
                let mut rec = Record::new();
                rec.push("manifestation_id", Value::string(h.manifestation_id, span));
                rec.push("work_id", Value::string(h.work_id, span));
                rec.push("title", Value::string(h.title, span));
                rec.push("authors", Value::string(h.authors, span));
                rec.push("language", Value::string(h.language, span));
                rec.push("quality_tier", Value::string(h.quality_tier.as_str(), span));
                rec.push("rank", Value::float(h.rank, span));
                rec.push("snippet", Value::string(h.snippet, span));
                Value::record(rec, span)
            })
            .collect();

        Ok(Value::list(rows, span))
    }
}

struct CorpusChaptersCmd;

impl SimplePluginCommand for CorpusChaptersCmd {
    type Plugin = CorpusDbPlugin;

    fn name(&self) -> &str {
        "corpus chapters"
    }

    fn description(&self) -> &str {
        "Extract segmented chapters/paratext for a manifestation (or piped works table)"
    }

    fn signature(&self) -> Signature {
        Signature::build(PluginCommand::name(self))
            .optional(
                "manifestation_id",
                SyntaxShape::String,
                "Manifestation ID (optional when piping rows from `corpus works`)",
            )
            .required_named(
                "snapshot-dir",
                SyntaxShape::Filepath,
                "Path to immutable Corpus-DB snapshot directory",
                Some('s'),
            )
            .input_output_type(Type::Any, Type::table())
            .category(Category::Database)
    }

    fn run(
        &self,
        _plugin: &CorpusDbPlugin,
        _engine: &EngineInterface,
        call: &EvaluatedCall,
        input: &Value,
    ) -> Result<Value, LabeledError> {
        let span = call.head;
        let snap_dir: String = call.get_flag("snapshot-dir")?.ok_or_else(|| {
            LabeledError::new("missing --snapshot-dir").with_label("required", span)
        })?;
        let snap = Snapshot::open(&PathBuf::from(snap_dir))
            .map_err(|e| LabeledError::new(e.to_string()).with_label("snapshot error", span))?;

        let mut ids: Vec<String> = Vec::new();
        if let Some(arg_id) = call.opt::<String>(0)? {
            ids.push(arg_id);
        } else {
            collect_manifestation_ids(input, &mut ids);
        }

        if ids.is_empty() {
            return Err(LabeledError::new(
                "provide a manifestation_id argument or pipe rows containing `best_manifestation_id` / `manifestation_id`",
            )
            .with_label("missing manifestation ID", span));
        }

        let mut rows = Vec::new();
        for mid in ids {
            let segs = snap
                .load_segments(&mid)
                .map_err(|e| LabeledError::new(e.to_string()).with_label("load segments", span))?;
            for s in segs {
                let mut rec = Record::new();
                rec.push("manifestation_id", Value::string(mid.clone(), span));
                rec.push("segment_idx", Value::int(s.segment_idx, span));
                rec.push("division", Value::string(s.division.as_str(), span));
                rec.push("kind", Value::string(s.kind.as_str(), span));
                rec.push(
                    "title",
                    match s.title {
                        Some(t) => Value::string(t, span),
                        None => Value::nothing(span),
                    },
                );
                rec.push("word_count", Value::int(s.word_count, span));
                rec.push("text", Value::string(s.text, span));
                rows.push(Value::record(rec, span));
            }
        }

        Ok(Value::list(rows, span))
    }
}

fn collect_manifestation_ids(val: &Value, out: &mut Vec<String>) {
    match val {
        Value::List { vals, .. } => {
            for v in vals {
                collect_manifestation_ids(v, out);
            }
        }
        Value::Record { val: rec, .. } => {
            if let Some(Value::String { val: s, .. }) = rec
                .get("manifestation_id")
                .or_else(|| rec.get("best_manifestation_id"))
            {
                out.push(s.clone());
            }
        }
        Value::String { val: s, .. } => out.push(s.clone()),
        _ => {}
    }
}

fn main() {
    serve_plugin(&CorpusDbPlugin, MsgPackSerializer);
}
