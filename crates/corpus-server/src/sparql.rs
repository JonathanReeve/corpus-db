use std::time::Duration;

use corpus_core::RdfStore;
use oxigraph::sparql::QueryResults;
use oxigraph::sparql::results::QueryResultsFormat;
use spargebra::Query;
use spargebra::algebra::GraphPattern;

use crate::error::ApiError;

#[derive(Debug, Clone)]
pub struct SparqlOutput {
    pub content_type: &'static str,
    pub body: String,
}

/// Validate and sandbox a SPARQL query string:
/// 1. Rejects SPARQL Update operations (only `SELECT`, `ASK`, `CONSTRUCT`, `DESCRIBE` parse as `spargebra::Query`).
/// 2. Rejects any federated `SERVICE` clause recursively across the algebra AST.
/// 3. Enforces a hard `LIMIT <= max_limit` on `SELECT` and `CONSTRUCT` queries.
pub fn validate_and_clamp_sparql(raw_query: &str, max_limit: usize) -> Result<Query, ApiError> {
    let trimmed = raw_query.trim();
    if trimmed.is_empty() {
        return Err(ApiError::bad_request("SPARQL query must not be empty"));
    }
    if trimmed.len() > 16_384 {
        return Err(ApiError::bad_request(
            "SPARQL query exceeds maximum size of 16 KiB",
        ));
    }

    let mut query = Query::parse(trimmed, None)
        .map_err(|e| ApiError::bad_request(format!("SPARQL syntax error: {e}")))?;

    match &mut query {
        Query::Select { pattern, .. } => {
            reject_service(pattern)?;
            enforce_limit(pattern, max_limit);
        }
        Query::Construct { pattern, .. } => {
            reject_service(pattern)?;
            enforce_limit(pattern, max_limit);
        }
        Query::Ask { pattern, .. } => {
            reject_service(pattern)?;
        }
        Query::Describe { pattern, .. } => {
            reject_service(pattern)?;
            enforce_limit(pattern, max_limit);
        }
    }

    Ok(query)
}

fn reject_service(pattern: &GraphPattern) -> Result<(), ApiError> {
    match pattern {
        GraphPattern::Service { .. } => Err(ApiError::forbidden(
            "federated SERVICE queries are disabled on this endpoint",
        )),
        GraphPattern::Bgp { .. } | GraphPattern::Path { .. } | GraphPattern::Values { .. } => {
            Ok(())
        }
        GraphPattern::Join { left, right }
        | GraphPattern::LeftJoin { left, right, .. }
        | GraphPattern::Union { left, right }
        | GraphPattern::Minus { left, right }
        | GraphPattern::Lateral { left, right } => {
            reject_service(left)?;
            reject_service(right)
        }
        GraphPattern::Graph { inner, .. }
        | GraphPattern::Filter { inner, .. }
        | GraphPattern::Extend { inner, .. }
        | GraphPattern::OrderBy { inner, .. }
        | GraphPattern::Project { inner, .. }
        | GraphPattern::Distinct { inner }
        | GraphPattern::Reduced { inner }
        | GraphPattern::Slice { inner, .. }
        | GraphPattern::Group { inner, .. } => reject_service(inner),
    }
}

fn enforce_limit(pattern: &mut GraphPattern, max_limit: usize) {
    match pattern {
        GraphPattern::Slice { length, .. } => {
            *length = Some(match *length {
                Some(existing) => existing.min(max_limit),
                None => max_limit,
            });
        }
        _ => {
            let owned = std::mem::replace(
                pattern,
                GraphPattern::Bgp {
                    patterns: Vec::new(),
                },
            );
            *pattern = GraphPattern::Slice {
                inner: Box::new(owned),
                start: 0,
                length: Some(max_limit),
            };
        }
    }
}

/// Execute a validated SPARQL query against Oxigraph on a blocking thread pool
/// with a strict wall-clock timeout and concurrency cap.
pub async fn execute_sandboxed_sparql(
    rdf: RdfStore,
    raw_query: &str,
    max_limit: usize,
    timeout: Duration,
    sem: &tokio::sync::Semaphore,
) -> Result<SparqlOutput, ApiError> {
    let clamped = validate_and_clamp_sparql(raw_query, max_limit)?;
    let query_str = clamped.to_string();

    let _permit = tokio::time::timeout(Duration::from_secs(2), sem.acquire())
        .await
        .map_err(|_| ApiError::TooManyRequests {
            retry_after_secs: 2,
            message: "SPARQL execution queue is busy; please retry shortly".to_string(),
        })?
        .map_err(|_| ApiError::internal("SPARQL semaphore closed"))?;

    let handle = tokio::task::spawn_blocking(move || -> Result<SparqlOutput, ApiError> {
        let results = rdf
            .inner()
            .query(&query_str)
            .map_err(|e| ApiError::bad_request(format!("SPARQL execution error: {e}")))?;

        match results {
            QueryResults::Solutions(_) | QueryResults::Boolean(_) => {
                let mut buf = Vec::new();
                results
                    .write(&mut buf, QueryResultsFormat::Json)
                    .map_err(|e| ApiError::internal(format!("SPARQL serialization error: {e}")))?;
                let body = String::from_utf8(buf)
                    .map_err(|e| ApiError::internal(format!("invalid UTF-8: {e}")))?;
                Ok(SparqlOutput {
                    content_type: "application/sparql-results+json",
                    body,
                })
            }
            QueryResults::Graph(triples) => {
                let mut lines = Vec::new();
                for (count, triple_res) in triples.enumerate() {
                    if count >= max_limit {
                        break;
                    }
                    let t = triple_res
                        .map_err(|e| ApiError::internal(format!("SPARQL graph error: {e}")))?;
                    lines.push(format!("{t} ."));
                }
                Ok(SparqlOutput {
                    content_type: "application/n-triples; charset=utf-8",
                    body: lines.join("\n"),
                })
            }
        }
    });

    match tokio::time::timeout(timeout, handle).await {
        Ok(Ok(res)) => res,
        Ok(Err(join_err)) => Err(ApiError::internal(format!(
            "SPARQL worker failed: {join_err}"
        ))),
        Err(_) => Err(ApiError::GatewayTimeout(format!(
            "SPARQL query exceeded timeout of {}s",
            timeout.as_secs()
        ))),
    }
}
