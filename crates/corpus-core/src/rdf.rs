use std::fs::File;
use std::io::Write;
use std::path::Path;

use oxigraph::io::RdfFormat;
use oxigraph::store::Store;
use oxrdf::vocab::{rdf, xsd};
use oxrdf::{GraphName, Literal, NamedNode, Quad, Subject as RdfSubject, Term};

use crate::error::{CoreError, CoreResult};
use crate::model::{Expression, Manifestation, Work};

pub mod ns {
    pub const CDB: &str = "https://corpus-db.org/ns/v2#";
    pub const CDB_RES: &str = "https://corpus-db.org/resource/";
    pub const BF: &str = "http://id.loc.gov/ontologies/bibframe/";
    pub const LRM: &str = "http://iflastandards.info/ns/lrm/lrmer/";
    pub const DCTERMS: &str = "http://purl.org/dc/terms/";
    pub const SCHEMA: &str = "https://schema.org/";
    pub const OWL: &str = "http://www.w3.org/2002/07/owl#";
    pub const WD: &str = "http://www.wikidata.org/entity/";

    pub const GRAPH_CANONICAL: &str = "urn:corpus:canonical";
    pub const GRAPH_GUTENBERG: &str = "urn:corpus:gutenberg";
    pub const GRAPH_WIKIDATA: &str = "urn:corpus:wikidata";
    pub const GRAPH_OPENLIBRARY: &str = "urn:corpus:openlibrary";
}

/// Wrapper around Oxigraph (RocksDB) supporting bulk loading at ETL time
/// and read-only serving at runtime.
#[derive(Clone)]
pub struct RdfStore {
    store: Store,
}

impl RdfStore {
    pub fn open_read_write(path: &Path) -> CoreResult<Self> {
        let store = Store::open(path).map_err(|e| CoreError::Rdf(e.to_string()))?;
        Ok(Self { store })
    }

    pub fn open_read_only(path: &Path) -> CoreResult<Self> {
        let store = Store::open_read_only(path).map_err(|e| CoreError::Rdf(e.to_string()))?;
        Ok(Self { store })
    }

    pub fn in_memory() -> CoreResult<Self> {
        let store = Store::new().map_err(|e| CoreError::Rdf(e.to_string()))?;
        Ok(Self { store })
    }

    pub fn inner(&self) -> &Store {
        &self.store
    }

    /// High-throughput, low-RAM bulk ingestion via Oxigraph's `bulk_loader()`.
    pub fn bulk_load_quads<I>(&self, quads: I) -> CoreResult<usize>
    where
        I: IntoIterator<Item = Quad>,
    {
        let loader = self.store.bulk_loader();
        let mut count = 0usize;
        let mut batch = Vec::with_capacity(10_000);
        for q in quads {
            batch.push(q);
            count += 1;
            if batch.len() >= 10_000 {
                loader
                    .load_quads(std::mem::take(&mut batch))
                    .map_err(|e| CoreError::Rdf(e.to_string()))?;
            }
        }
        if !batch.is_empty() {
            loader
                .load_quads(batch)
                .map_err(|e| CoreError::Rdf(e.to_string()))?;
        }
        Ok(count)
    }

    pub fn len(&self) -> CoreResult<usize> {
        self.store.len().map_err(|e| CoreError::Rdf(e.to_string()))
    }

    pub fn is_empty(&self) -> CoreResult<bool> {
        self.store
            .is_empty()
            .map_err(|e| CoreError::Rdf(e.to_string()))
    }

    /// Stream the entire RDF dataset to a zstd-compressed N-Quads file (`graph.nq.zst`).
    pub fn export_nquads_zst(&self, out_path: &Path) -> CoreResult<u64> {
        if let Some(parent) = out_path.parent() {
            std::fs::create_dir_all(parent)?;
        }
        let file = File::create(out_path)?;
        let mut encoder = zstd::Encoder::new(file, 3)?;
        self.store
            .dump_to_writer(RdfFormat::NQuads, &mut encoder)
            .map_err(|e| CoreError::Rdf(e.to_string()))?;
        let mut file = encoder.finish()?;
        file.flush()?;
        Ok(self.len()? as u64)
    }
}

fn iri(s: &str) -> CoreResult<NamedNode> {
    NamedNode::new(s).map_err(|e| CoreError::Rdf(format!("invalid IRI `{s}`: {e}")))
}

fn safe_segment(id: &str) -> String {
    id.chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || matches!(c, '-' | '_' | '.' | ':') {
                c
            } else {
                '_'
            }
        })
        .collect()
}

/// Emit canonical LRM / BIBFRAME 2.0 WEMI RDF quads into `<urn:corpus:canonical>`.
pub fn work_to_canonical_quads(
    work: &Work,
    expressions: &[Expression],
    manifestations: &[Manifestation],
) -> CoreResult<Vec<Quad>> {
    let g = GraphName::NamedNode(iri(ns::GRAPH_CANONICAL)?);
    let mut quads = Vec::new();

    let work_node = iri(&format!(
        "{}work/{}",
        ns::CDB_RES,
        safe_segment(&work.work_id)
    ))?;
    let work_subj = RdfSubject::NamedNode(work_node.clone());

    let p_type = rdf::TYPE.into_owned();
    let p_title = iri(&format!("{}title", ns::DCTERMS))?;
    let p_lang = iri(&format!("{}language", ns::DCTERMS))?;
    let p_creator = iri(&format!("{}creator", ns::DCTERMS))?;
    let p_subject = iri(&format!("{}subject", ns::DCTERMS))?;
    let p_license = iri(&format!("{}license", ns::DCTERMS))?;
    let p_same_as = iri(&format!("{}sameAs", ns::OWL))?;
    let p_pub_year = iri(&format!("{}originalPubYear", ns::CDB))?;
    let p_genre = iri(&format!("{}genre", ns::CDB))?;
    let p_setting = iri(&format!("{}narrativeSetting", ns::CDB))?;
    let p_character = iri(&format!("{}character", ns::CDB))?;
    let p_lcc = iri(&format!("{}lcc", ns::CDB))?;
    let p_lcsh = iri(&format!("{}lcsh", ns::CDB))?;
    let p_has_expr = iri(&format!("{}hasExpression", ns::CDB))?;
    let p_has_manif = iri(&format!("{}hasManifestation", ns::CDB))?;
    let p_canon_manif = iri(&format!("{}canonicalManifestation", ns::CDB))?;
    let p_quality = iri(&format!("{}qualityTier", ns::CDB))?;
    let p_source = iri(&format!("{}source", ns::CDB))?;
    let p_words = iri(&format!("{}wordCount", ns::CDB))?;
    let p_chapters = iri(&format!("{}chapterCount", ns::CDB))?;
    let p_has_repr = iri(&format!("{}hasRepresentation", ns::CDB))?;
    let p_sha256 = iri(&format!("{}sha256", ns::CDB))?;
    let p_repr_kind = iri(&format!("{}representationKind", ns::CDB))?;
    let p_name = iri(&format!("{}name", ns::SCHEMA))?;
    let p_birth = iri(&format!("{}birthYear", ns::CDB))?;
    let p_death = iri(&format!("{}deathYear", ns::CDB))?;
    let p_gender = iri(&format!("{}gender", ns::CDB))?;
    let p_nationality = iri(&format!("{}nationality", ns::CDB))?;

    // Work types (cdb:Work + bf:Work)
    quads.push(Quad::new(
        work_subj.clone(),
        p_type.clone(),
        Term::NamedNode(iri(&format!("{}Work", ns::CDB))?),
        g.clone(),
    ));
    quads.push(Quad::new(
        work_subj.clone(),
        p_type.clone(),
        Term::NamedNode(iri(&format!("{}Work", ns::BF))?),
        g.clone(),
    ));
    quads.push(Quad::new(
        work_subj.clone(),
        p_title.clone(),
        Term::Literal(Literal::new_simple_literal(&work.title)),
        g.clone(),
    ));

    if let Some(year) = work.original_pub_year {
        quads.push(Quad::new(
            work_subj.clone(),
            p_pub_year,
            Term::Literal(Literal::new_typed_literal(
                year.to_string(),
                xsd::INTEGER.into_owned(),
            )),
            g.clone(),
        ));
    }

    if let Some(qid) = &work.wikidata_qid {
        quads.push(Quad::new(
            work_subj.clone(),
            p_same_as.clone(),
            Term::NamedNode(iri(&format!("{}{}", ns::WD, qid))?),
            g.clone(),
        ));
    }

    if let Some(ol) = &work.openlibrary_key {
        quads.push(Quad::new(
            work_subj.clone(),
            p_same_as.clone(),
            Term::NamedNode(iri(&format!("https://openlibrary.org{ol}"))?),
            g.clone(),
        ));
    }

    if let Some(lang) = &work.primary_language {
        quads.push(Quad::new(
            work_subj.clone(),
            p_lang.clone(),
            Term::Literal(Literal::new_simple_literal(lang)),
            g.clone(),
        ));
    }

    if let Some(best_id) = &work.best_manifestation_id {
        let best_node = iri(&format!(
            "{}manifestation/{}",
            ns::CDB_RES,
            safe_segment(best_id)
        ))?;
        quads.push(Quad::new(
            work_subj.clone(),
            p_canon_manif,
            Term::NamedNode(best_node),
            g.clone(),
        ));
    }

    // Agents
    for wa in &work.agents {
        let agent_node = iri(&format!(
            "{}agent/{}",
            ns::CDB_RES,
            safe_segment(&wa.agent.agent_id)
        ))?;
        let agent_subj = RdfSubject::NamedNode(agent_node.clone());
        quads.push(Quad::new(
            work_subj.clone(),
            p_creator.clone(),
            Term::NamedNode(agent_node),
            g.clone(),
        ));
        quads.push(Quad::new(
            agent_subj.clone(),
            p_type.clone(),
            Term::NamedNode(iri(&format!("{}Person", ns::SCHEMA))?),
            g.clone(),
        ));
        quads.push(Quad::new(
            agent_subj.clone(),
            p_name.clone(),
            Term::Literal(Literal::new_simple_literal(&wa.agent.name)),
            g.clone(),
        ));
        if let Some(y) = wa.agent.birth_year {
            quads.push(Quad::new(
                agent_subj.clone(),
                p_birth.clone(),
                Term::Literal(Literal::new_typed_literal(
                    y.to_string(),
                    xsd::INTEGER.into_owned(),
                )),
                g.clone(),
            ));
        }
        if let Some(y) = wa.agent.death_year {
            quads.push(Quad::new(
                agent_subj.clone(),
                p_death.clone(),
                Term::Literal(Literal::new_typed_literal(
                    y.to_string(),
                    xsd::INTEGER.into_owned(),
                )),
                g.clone(),
            ));
        }
        if let Some(gender) = &wa.agent.gender {
            quads.push(Quad::new(
                agent_subj.clone(),
                p_gender.clone(),
                Term::Literal(Literal::new_simple_literal(gender)),
                g.clone(),
            ));
        }
        if let Some(nat) = &wa.agent.nationality {
            quads.push(Quad::new(
                agent_subj.clone(),
                p_nationality.clone(),
                Term::Literal(Literal::new_simple_literal(nat)),
                g.clone(),
            ));
        }
        if let Some(qid) = &wa.agent.wikidata_qid {
            quads.push(Quad::new(
                agent_subj,
                p_same_as.clone(),
                Term::NamedNode(iri(&format!("{}{}", ns::WD, qid))?),
                g.clone(),
            ));
        }
    }

    // Subjects, genres, settings, characters
    for subj in &work.subjects {
        let pred = match subj.scheme.as_str() {
            "lcc" => p_lcc.clone(),
            "lcsh" => p_lcsh.clone(),
            "genre" => p_genre.clone(),
            "setting" => p_setting.clone(),
            "character" => p_character.clone(),
            _ => p_subject.clone(),
        };
        quads.push(Quad::new(
            work_subj.clone(),
            pred,
            Term::Literal(Literal::new_simple_literal(&subj.value)),
            g.clone(),
        ));
    }

    // Expressions
    for expr in expressions {
        let expr_node = iri(&format!(
            "{}expression/{}",
            ns::CDB_RES,
            safe_segment(&expr.expression_id)
        ))?;
        let expr_subj = RdfSubject::NamedNode(expr_node.clone());
        quads.push(Quad::new(
            work_subj.clone(),
            p_has_expr.clone(),
            Term::NamedNode(expr_node),
            g.clone(),
        ));
        quads.push(Quad::new(
            expr_subj.clone(),
            p_type.clone(),
            Term::NamedNode(iri(&format!("{}Expression", ns::LRM))?),
            g.clone(),
        ));
        quads.push(Quad::new(
            expr_subj,
            p_lang.clone(),
            Term::Literal(Literal::new_simple_literal(&expr.language)),
            g.clone(),
        ));
    }

    // Manifestations & Representations
    for m in manifestations {
        let expr_node = iri(&format!(
            "{}expression/{}",
            ns::CDB_RES,
            safe_segment(&m.expression_id)
        ))?;
        let manif_node = iri(&format!(
            "{}manifestation/{}",
            ns::CDB_RES,
            safe_segment(&m.manifestation_id)
        ))?;
        let manif_subj = RdfSubject::NamedNode(manif_node.clone());

        quads.push(Quad::new(
            RdfSubject::NamedNode(expr_node),
            p_has_manif.clone(),
            Term::NamedNode(manif_node.clone()),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_type.clone(),
            Term::NamedNode(iri(&format!("{}Manifestation", ns::CDB))?),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_type.clone(),
            Term::NamedNode(iri(&format!("{}Instance", ns::BF))?),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_title.clone(),
            Term::Literal(Literal::new_simple_literal(&m.title)),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_source.clone(),
            Term::Literal(Literal::new_simple_literal(&m.source_id)),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_quality.clone(),
            Term::Literal(Literal::new_simple_literal(m.quality_tier.as_str())),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_license.clone(),
            Term::Literal(Literal::new_simple_literal(&m.license_spdx)),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_words.clone(),
            Term::Literal(Literal::new_typed_literal(
                m.word_count.to_string(),
                xsd::INTEGER.into_owned(),
            )),
            g.clone(),
        ));
        quads.push(Quad::new(
            manif_subj.clone(),
            p_chapters.clone(),
            Term::Literal(Literal::new_typed_literal(
                m.chapter_count.to_string(),
                xsd::INTEGER.into_owned(),
            )),
            g.clone(),
        ));

        // Representation pointers
        let reprs = [
            ("raw", m.blobs.raw_sha256.as_deref()),
            ("clean_html", m.blobs.clean_html_sha256.as_deref()),
            ("plain_text", m.blobs.plain_text_sha256.as_deref()),
            ("segments_json", m.blobs.segments_sha256.as_deref()),
            ("tei", m.blobs.tei_sha256.as_deref()),
        ];
        for (kind, sha_opt) in reprs {
            if let Some(sha) = sha_opt {
                let repr_node = iri(&format!(
                    "{}representation/{}/{}",
                    ns::CDB_RES,
                    safe_segment(&m.manifestation_id),
                    kind
                ))?;
                let repr_subj = RdfSubject::NamedNode(repr_node.clone());
                quads.push(Quad::new(
                    manif_subj.clone(),
                    p_has_repr.clone(),
                    Term::NamedNode(repr_node),
                    g.clone(),
                ));
                quads.push(Quad::new(
                    repr_subj.clone(),
                    p_type.clone(),
                    Term::NamedNode(iri(&format!("{}Representation", ns::CDB))?),
                    g.clone(),
                ));
                quads.push(Quad::new(
                    repr_subj.clone(),
                    p_repr_kind.clone(),
                    Term::Literal(Literal::new_simple_literal(kind)),
                    g.clone(),
                ));
                quads.push(Quad::new(
                    repr_subj,
                    p_sha256.clone(),
                    Term::Literal(Literal::new_simple_literal(sha)),
                    g.clone(),
                ));
            }
        }
    }

    Ok(quads)
}
