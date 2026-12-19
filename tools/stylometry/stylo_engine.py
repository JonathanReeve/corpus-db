#!/usr/bin/env python3
"""Pure-Python Stylometry Engine implementing `computationalstylistics/stylo` algorithms
directly over Corpus-DB v2's SpaCy Parquet token archive (zero re-tokenization!).

Supported token-counting modes (leveraging SpaCy `en_core_web_lg` columns):
  - `surface_lower`  : lowercased alphabetic surface forms (exact `stylo` baseline)
  - `surface_pos`    : `text.lower()/UPOS` — preserves tense/inflection while disambiguating
                       function-word homographs (that/SCONJ vs that/PRON vs that/DET,
                       to/PART vs to/ADP, her/PRON vs her/DET, well/ADV vs well/INTJ)
  - `lemma_pos`      : `lemma.lower()/UPOS` — collapses inflection ONLY within the same POS
                       (never conflates bear/NOUN with bear/VERB or will/AUX with will/NOUN)
  - `syntax_pos_dep` : UPOS bigrams + syntactic dependency relation labels (topic-free grammar)

Supported distance & attribution engines:
  - Cosine (Würzburg) Delta  [Evert et al. 2017; `stylo::dist.wurzburg`]
  - Burrows's Classic Delta  [Burrows 2002; `stylo::dist.delta`]
  - Eder's Delta             [Eder 2011; `stylo::dist.eder`]
  - Rolling / Chapter Linear SVM & Nearest Shrunken Centroids (NSC) [Eder 2016]
  - General Imposters (GI) verification [Koppel & Winter 2014; Kestemont et al. 2016]
"""

from __future__ import annotations

import argparse
import json
import math
import re
import sqlite3
import subprocess
from collections import Counter
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow.parquet as pq

WORD_RE = re.compile(r"[A-Za-z]+(?:'[A-Za-z]+)?")
EN_PRONOUNS = frozenset(
    {
        "i", "me", "my", "mine", "myself",
        "you", "your", "yours", "yourself", "yourselves",
        "he", "him", "his", "himself",
        "she", "her", "hers", "herself",
        "it", "its", "itself",
        "we", "us", "our", "ours", "ourselves",
        "they", "them", "their", "theirs", "themselves",
        "thou", "thee", "thy", "thine", "ye",
    }
)


# ---------------------------------------------------------------------------
# 1. Zero-re-tokenization feature extraction from SpaCy Parquet (+ blob fallback)
# ---------------------------------------------------------------------------

def extract_tokens_from_spacy_parquet(
    pq_path: Path,
    mode: str = "surface_lower",
    exclude_pronouns: bool = False,
    include_divisions: tuple[str, ...] = ("bodymatter",),
) -> dict[int, list[str]]:
    """Read token sequences grouped by `segment_idx` directly from a SpaCy Parquet blob."""
    cols = ["segment_idx", "division", "text", "lemma", "pos", "dep", "is_alpha"]
    tbl = pq.read_table(pq_path, columns=cols)
    seg_ids = tbl["segment_idx"].to_pylist()
    divs = tbl["division"].to_pylist()
    texts = tbl["text"].to_pylist()
    lemmas = tbl["lemma"].to_pylist()
    poss = tbl["pos"].to_pylist()
    deps = tbl["dep"].to_pylist()
    alphas = tbl["is_alpha"].to_pylist()

    div_set = set(include_divisions)
    by_seg: dict[int, list[str]] = {}
    prev_pos_by_seg: dict[int, str] = {}

    for sidx, div, txt, lem, pos, dep, is_a in zip(seg_ids, divs, texts, lemmas, poss, deps, alphas):
        if div not in div_set:
            continue
        if mode == "syntax_pos_dep":
            p_str = str(pos)
            d_str = str(dep)
            lst = by_seg.setdefault(int(sidx), [])
            lst.append(f"DEP:{d_str}")
            prev = prev_pos_by_seg.get(int(sidx))
            if prev is not None:
                lst.append(f"POS2:{prev}_{p_str}")
            prev_pos_by_seg[int(sidx)] = p_str
            continue

        if not is_a:
            continue
        low = txt.lower()
        if exclude_pronouns and (pos == "PRON" or low in EN_PRONOUNS):
            continue

        if mode == "surface_lower":
            tok = low
        elif mode == "surface_pos":
            tok = f"{low}/{pos}"
        elif mode == "lemma_pos":
            lem_low = (lem or low).lower()
            tok = f"{lem_low}/{pos}"
        else:
            raise ValueError(f"Unknown counting mode: {mode}")
        by_seg.setdefault(int(sidx), []).append(tok)

    return by_seg


def extract_tokens_from_segments_blob(
    seg_blob_path: Path,
    exclude_pronouns: bool = False,
    include_divisions: tuple[str, ...] = ("bodymatter",),
) -> tuple[dict[int, list[str]], dict[int, dict[str, Any]]]:
    """Fallback tokenizer on Corpus-DB `segments_blob_sha256` when SpaCy Parquet is absent."""
    raw = subprocess.check_output(["zstd", "-dc", str(seg_blob_path)])
    segs = json.loads(raw)
    div_set = set(include_divisions)
    by_seg: dict[int, list[str]] = {}
    meta: dict[int, dict[str, Any]] = {}
    for s in segs:
        sidx = int(s["segment_idx"])
        meta[sidx] = {
            "segment_idx": sidx,
            "division": s.get("division", "bodymatter"),
            "kind": s.get("kind", "chapter"),
            "title": s.get("title") or f"Segment {sidx}",
            "word_count": int(s.get("word_count") or 0),
        }
        if s.get("division") not in div_set:
            continue
        toks = [w.lower() for w in WORD_RE.findall(s.get("text") or "")]
        if exclude_pronouns:
            toks = [w for w in toks if w not in EN_PRONOUNS]
        by_seg[sidx] = toks
    return by_seg, meta


def load_segment_metadata(seg_blob_path: Path) -> dict[int, dict[str, Any]]:
    raw = subprocess.check_output(["zstd", "-dc", str(seg_blob_path)])
    segs = json.loads(raw)
    return {
        int(s["segment_idx"]): {
            "segment_idx": int(s["segment_idx"]),
            "division": s.get("division", "bodymatter"),
            "kind": s.get("kind", "chapter"),
            "title": s.get("title") or f"Segment {s['segment_idx']}",
            "word_count": int(s.get("word_count") or 0),
        }
        for s in segs
    }


# ---------------------------------------------------------------------------
# 2. Exact `stylo` feature matrix, culling, z-scoring & Delta metrics
# ---------------------------------------------------------------------------

def build_mfw_vocab(
    doc_counters: list[Counter[str]],
    doc_totals: list[int],
    mfw: int = 500,
    culling_pct: float = 0.0,
) -> list[str]:
    """Select top `mfw` features by mean relative frequency across documents (exact `stylo` convention),
    filtering out features appearing in fewer than `culling_pct`% of documents."""
    n_docs = len(doc_counters)
    min_docs = math.ceil((culling_pct / 100.0) * n_docs) if culling_pct > 0 else 1
    df: Counter[str] = Counter()
    rel_sum: Counter[str] = Counter()
    for cnt, tot in zip(doc_counters, doc_totals):
        if tot <= 0:
            continue
        inv = 1.0 / tot
        for tok, c in cnt.items():
            df[tok] += 1
            rel_sum[tok] += c * inv
    eligible = [(rel_sum[t] / n_docs, t) for t, d in df.items() if d >= min_docs]
    eligible.sort(key=lambda x: (-x[0], x[1]))
    return [t for _, t in eligible[:mfw]]


def vectorize_counters(
    doc_counters: list[Counter[str]],
    doc_totals: list[int],
    vocab: list[str],
) -> np.ndarray:
    """Return `(n_docs, len(vocab))` relative-frequency matrix (float64)."""
    X = np.zeros((len(doc_counters), len(vocab)), dtype=np.float64)
    vmap = {t: j for j, t in enumerate(vocab)}
    for i, (cnt, tot) in enumerate(zip(doc_counters, doc_totals)):
        if tot <= 0:
            continue
        inv = 1.0 / tot
        for t, c in cnt.items():
            j = vmap.get(t)
            if j is not None:
                X[i, j] = c * inv
    return X


def fit_zscore(X_train: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Column-wise mean and sample std (`ddof=1`, matching R `scale()`)."""
    mu = X_train.mean(axis=0)
    sd = X_train.std(axis=0, ddof=1)
    sd[sd < 1e-12] = 1.0
    return mu, sd


def apply_zscore(X: np.ndarray, mu: np.ndarray, sd: np.ndarray) -> np.ndarray:
    return (X - mu) / sd


def l2_normalize(Z: np.ndarray) -> np.ndarray:
    norms = np.linalg.norm(Z, axis=1, keepdims=True)
    return Z / np.maximum(norms, 1e-12)


def cosine_delta_dist(Z_a: np.ndarray, Z_b: np.ndarray) -> np.ndarray:
    """Würzburg / Cosine Delta (Evert et al. 2017; `stylo::dist.wurzburg`): 1 - cos(z_a, z_b)."""
    Ua = l2_normalize(Z_a)
    Ub = l2_normalize(Z_b)
    return 1.0 - (Ua @ Ub.T)


def burrows_delta_dist(Z_a: np.ndarray, Z_b: np.ndarray) -> np.ndarray:
    """Burrows's Classic Delta (2002; `stylo::dist.delta`): mean_j |z_aj - z_bj|."""
    # Broadcasted (na, nb)
    out = np.empty((len(Z_a), len(Z_b)), dtype=np.float64)
    for i in range(len(Z_a)):
        out[i] = np.mean(np.abs(Z_b - Z_a[i]), axis=1)
    return out


def eder_delta_dist(Z_a: np.ndarray, Z_b: np.ndarray) -> np.ndarray:
    """Eder's Delta (`stylo::dist.eder`): linearly rank-weighted Manhattan distance on z-scores."""
    n_feat = Z_a.shape[1]
    weights = (n_feat - np.arange(n_feat, dtype=np.float64) + 1.0) / n_feat
    out = np.empty((len(Z_a), len(Z_b)), dtype=np.float64)
    for i in range(len(Z_a)):
        out[i] = np.sum(np.abs(Z_b - Z_a[i]) * weights, axis=1)
    return out


def fit_linear_svm_l2(Z_train: np.ndarray, y_train: np.ndarray, C: float = 1.0):
    """L2-normalized Linear SVM (`stylo::rolling.classify(classification.method='svm')`)."""
    from sklearn.svm import LinearSVC

    clf = LinearSVC(C=C, dual="auto", random_state=42, max_iter=5000)
    clf.fit(l2_normalize(Z_train), y_train)
    return clf


def nearest_shrunken_centroid_scores(
    Z_train: np.ndarray,
    y_train: np.ndarray,
    Z_test: np.ndarray,
    shrink: float = 0.25,
) -> np.ndarray:
    """Binary Nearest Shrunken Centroids (Tibshirani / Eder 2016 `rolling.classify(..., 'nsc')`).
    Returns positive score for class 1, negative score for class 0.
    """
    U_tr = l2_normalize(Z_train)
    U_te = l2_normalize(Z_test)
    mu_all = U_tr.mean(axis=0)
    mu0 = U_tr[y_train == 0].mean(axis=0)
    mu1 = U_tr[y_train == 1].mean(axis=0)
    d0 = mu0 - mu_all
    d1 = mu1 - mu_all
    # Soft-threshold deviations by `shrink * std`
    sd = np.maximum(U_tr.std(axis=0, ddof=1), 1e-6)
    s0 = np.sign(d0) * np.maximum(0.0, np.abs(d0) - shrink * sd)
    s1 = np.sign(d1) * np.maximum(0.0, np.abs(d1) - shrink * sd)
    c0 = mu_all + s0
    c1 = mu_all + s1
    # Closer to c1 => positive score (dist0 - dist1)
    dist0 = np.linalg.norm(U_te - c0, axis=1)
    dist1 = np.linalg.norm(U_te - c1, axis=1)
    return dist0 - dist1


def general_imposters_score(
    Z_query: np.ndarray,
    Z_cand: np.ndarray,
    Z_imposters: np.ndarray,
    n_iter: int = 100,
    feat_frac: float = 0.5,
    n_imp_sample: int = 20,
    seed: int = 42,
) -> np.ndarray:
    """General Imposters (Koppel & Winter 2014 / Kestemont 2016) verification score in [0, 1].
    For each query row, returns the fraction of iterations where the nearest vector of `Z_cand`
    is closer in Cosine Delta than every sampled imposter vector.
    """
    rng = np.random.default_rng(seed)
    n_q, n_f = Z_query.shape
    k_f = max(10, int(n_f * feat_frac))
    k_imp = min(n_imp_sample, len(Z_imposters))
    wins = np.zeros(n_q, dtype=np.float64)
    for _ in range(n_iter):
        f_idx = rng.choice(n_f, size=k_f, replace=False)
        imp_idx = rng.choice(len(Z_imposters), size=k_imp, replace=False)
        d_cand = cosine_delta_dist(Z_query[:, f_idx], Z_cand[:, f_idx]).min(axis=1)
        d_imp = cosine_delta_dist(Z_query[:, f_idx], Z_imposters[imp_idx][:, f_idx]).min(axis=1)
        wins += (d_cand < d_imp).astype(np.float64)
    return wins / n_iter


# ---------------------------------------------------------------------------
# 3. Collaborative Authorship & Benchmark Runner (e.g. No Thoroughfare)
# ---------------------------------------------------------------------------

def load_author_solo_works(
    meta_con: sqlite3.Connection,
    ann_con: sqlite3.Connection,
    author_name: str,
    exclude_wids: set[str],
    min_words: int = 15000,
    max_works: int = 25,
) -> list[dict[str, Any]]:
    """Fetch solo-authored English works for `author_name` that already have SpaCy Parquet blobs."""
    rows = meta_con.execute(
        """
        SELECT w.work_id, w.title, w.original_pub_year, m.manifestation_id, m.word_count, m.segments_blob_sha256
        FROM works w
        JOIN work_agents wa ON wa.work_id = w.work_id AND wa.role = 'creator'
        JOIN agents a ON a.agent_id = wa.agent_id
        JOIN manifestations m ON m.work_id = w.work_id
        WHERE a.name = ?
          AND LOWER(m.language) = 'en'
          AND m.word_count >= ?
          AND (SELECT COUNT(*) FROM work_agents wa2 WHERE wa2.work_id = w.work_id AND wa2.role = 'creator') = 1
          AND NOT EXISTS (SELECT 1 FROM work_subjects ws WHERE ws.work_id = w.work_id AND ws.scheme = 'ml_form' AND ws.value = 'nonfiction')
        ORDER BY m.quality_rank DESC, m.word_count DESC
        """,
        (author_name, min_words),
    ).fetchall()

    # Map work_id -> SpaCy Parquet sha256
    ann_map = {
        r[0]: (r[1], r[2])
        for r in ann_con.execute(
            "SELECT work_id, manifestation_id, tokens_blob_sha256 FROM manifestation_annotations"
        ).fetchall()
    }

    seen: set[str] = set()
    out: list[dict[str, Any]] = []
    for wid, title, yr, mid, wc, seg_sha in rows:
        if wid in exclude_wids or wid in seen:
            continue
        if wid not in ann_map:
            continue
        # Skip omnibus / partial volume duplicates
        tl = (title or "").lower()
        if any(bad in tl for bad in ("complete works", "vol. ", "volume ", "collected works", "works of ")):
            continue
        seen.add(wid)
        out.append(
            {
                "work_id": wid,
                "title": title,
                "year": yr,
                "manifestation_id": ann_map[wid][0],
                "spacy_sha": ann_map[wid][1],
                "segments_sha": seg_sha,
                "word_count": wc,
                "author": author_name,
            }
        )
        if len(out) >= max_works:
            break
    return out


def run_collaborative_benchmark(
    snapshot_dir: Path,
    target_work_id: str,
    author_a: str,
    author_b: str,
    modes: list[str],
    mfw_list: list[int],
    window_words: int = 3000,
    step_words: int = 500,
    culling_pct: float = 10.0,
    exclude_pronouns: bool = False,
    out_json: Path | None = None,
) -> dict[str, Any]:
    meta_con = sqlite3.connect(f"file:{snapshot_dir / 'meta.sqlite'}?mode=ro", uri=True)
    ann_con = sqlite3.connect(f"file:{snapshot_dir / 'annotations' / 'annotations.sqlite'}?mode=ro", uri=True)
    ann_blobs = snapshot_dir / "annotations" / "blobs"
    text_blobs = snapshot_dir / "blobs"

    # Exclude all co-authored works by these authors from solo training baselines
    excl = {
        target_work_id,
        "wd:Q7045074",
        "w:pg:888",
        "w:pg:1406",
        "wd:Q7742035",
        "wd:Q53590",
    }
    works_a = load_author_solo_works(meta_con, ann_con, author_a, excl, min_words=15000, max_works=25)
    works_b = load_author_solo_works(meta_con, ann_con, author_b, excl, min_words=15000, max_works=25)

    # Target work info + SpaCy Parquet path
    t_row = meta_con.execute(
        """
        SELECT w.work_id, w.title, m.manifestation_id, m.segments_blob_sha256, m.word_count
        FROM works w JOIN manifestations m ON m.manifestation_id = w.best_manifestation_id
        WHERE w.work_id = ?
        """,
        (target_work_id,),
    ).fetchone()
    if not t_row:
        raise ValueError(f"Target work not found: {target_work_id}")
    t_ann = ann_con.execute(
        "SELECT tokens_blob_sha256 FROM manifestation_annotations WHERE work_id = ? LIMIT 1",
        (target_work_id,),
    ).fetchone()
    meta_con.close()
    ann_con.close()

    t_title, t_mid, t_seg_sha, t_wc = t_row[1], t_row[2], t_row[3], t_row[4]
    t_pq = (ann_blobs / t_ann[0][:2] / f"{t_ann[0]}.parquet") if t_ann else None
    t_seg_blob = text_blobs / t_seg_sha[:2] / f"{t_seg_sha}.zst"
    seg_meta = load_segment_metadata(t_seg_blob)

    print(
        f"Target: {target_work_id} \"{t_title}\" ({t_mid}, {t_wc:,d}w, spacy_parquet={'YES' if (t_pq and t_pq.exists()) else 'NO'})\n"
        f"Baselines (from SpaCy Parquet): {author_a} ({len(works_a)} solo works) vs. {author_b} ({len(works_b)} solo works)",
        flush=True,
    )

    report: dict[str, Any] = {
        "target": {"work_id": target_work_id, "title": t_title, "manifestation_id": t_mid, "word_count": t_wc},
        "author_a": author_a,
        "author_b": author_b,
        "n_train_a": len(works_a),
        "n_train_b": len(works_b),
        "cv_benchmarks": [],
        "chapter_attribution": {},
        "rolling_attribution": {},
    }

    train_works = works_a + works_b
    y_train = np.array([0] * len(works_a) + [1] * len(works_b), dtype=np.int32)

    for mode in modes:
        # Extract full-work token counters directly from SpaCy Parquet
        doc_counters: list[Counter[str]] = []
        doc_totals: list[int] = []
        for w in train_works:
            pqp = ann_blobs / w["spacy_sha"][:2] / f"{w['spacy_sha']}.parquet"
            by_seg = extract_tokens_from_spacy_parquet(
                pqp, mode=mode, exclude_pronouns=exclude_pronouns, include_divisions=("bodymatter",)
            )
            c: Counter[str] = Counter()
            tot = 0
            for toks in by_seg.values():
                c.update(toks)
                tot += len(toks)
            doc_counters.append(c)
            doc_totals.append(tot)

        # Target chapter tokens (include substantive narrative frontmatter like THE OVERTURE >= 500w)
        if t_pq and t_pq.exists():
            target_by_seg = extract_tokens_from_spacy_parquet(
                t_pq,
                mode=mode,
                exclude_pronouns=exclude_pronouns,
                include_divisions=("frontmatter", "bodymatter"),
            )
        else:
            target_by_seg, _ = extract_tokens_from_segments_blob(
                t_seg_blob,
                exclude_pronouns=exclude_pronouns,
                include_divisions=("frontmatter", "bodymatter"),
            )

        # Build substantive chapters (>= 400 tokens) + concatenated stream for rolling windows
        chapters: list[dict[str, Any]] = []
        stream_tokens: list[str] = []
        chapter_spans: list[tuple[int, int, str]] = []
        for sidx in sorted(target_by_seg.keys()):
            toks = target_by_seg[sidx]
            sm = seg_meta.get(sidx, {"title": f"Segment {sidx}", "division": "bodymatter", "word_count": len(toks)})
            if len(toks) < 400:
                continue
            start_pos = len(stream_tokens)
            stream_tokens.extend(toks)
            end_pos = len(stream_tokens)
            chapter_spans.append((start_pos, end_pos, sm["title"]))
            chapters.append(
                {
                    "segment_idx": sidx,
                    "division": sm["division"],
                    "title": sm["title"],
                    "word_count": sm["word_count"],
                    "token_count": len(toks),
                    "counter": Counter(toks),
                }
            )

        # 5-fold CV across MFW sizes to compare modes objectively
        print(f"\n=== MODE: {mode} (culling={culling_pct}%, exclude_pronouns={exclude_pronouns}) ===", flush=True)
        for mfw in mfw_list:
            # Leave-one-out / 5-fold CV on solo works
            rng = np.random.default_rng(42)
            idx_a = rng.permutation(np.where(y_train == 0)[0])
            idx_b = rng.permutation(np.where(y_train == 1)[0])
            folds_a = np.array_split(idx_a, 5)
            folds_b = np.array_split(idx_b, 5)
            correct_cos = correct_bur = correct_svm = correct_nsc = 0
            total_cv = len(train_works)

            for k in range(5):
                val_idx = np.concatenate([folds_a[k], folds_b[k]])
                tr_mask = np.ones(len(train_works), dtype=bool)
                tr_mask[val_idx] = False
                tr_idx = np.where(tr_mask)[0]

                v_fold = build_mfw_vocab(
                    [doc_counters[i] for i in tr_idx],
                    [doc_totals[i] for i in tr_idx],
                    mfw=mfw,
                    culling_pct=culling_pct,
                )
                X_tr = vectorize_counters([doc_counters[i] for i in tr_idx], [doc_totals[i] for i in tr_idx], v_fold)
                X_va = vectorize_counters([doc_counters[i] for i in val_idx], [doc_totals[i] for i in val_idx], v_fold)
                mu, sd = fit_zscore(X_tr)
                Z_tr = apply_zscore(X_tr, mu, sd)
                Z_va = apply_zscore(X_va, mu, sd)
                y_tr = y_train[tr_idx]
                y_va = y_train[val_idx]

                # Centroids in z-space
                c_tr = np.vstack([Z_tr[y_tr == 0].mean(axis=0), Z_tr[y_tr == 1].mean(axis=0)])
                pred_cos = cosine_delta_dist(Z_va, c_tr).argmin(axis=1)
                pred_bur = burrows_delta_dist(Z_va, c_tr).argmin(axis=1)
                svm = fit_linear_svm_l2(Z_tr, y_tr)
                pred_svm = svm.predict(l2_normalize(Z_va))
                pred_nsc = (nearest_shrunken_centroid_scores(Z_tr, y_tr, Z_va) > 0).astype(np.int32)

                correct_cos += int((pred_cos == y_va).sum())
                correct_bur += int((pred_bur == y_va).sum())
                correct_svm += int((pred_svm == y_va).sum())
                correct_nsc += int((pred_nsc == y_va).sum())

            cv_rec = {
                "mode": mode,
                "mfw": mfw,
                "acc_cosine_delta": round(correct_cos / total_cv, 4),
                "acc_burrows_delta": round(correct_bur / total_cv, 4),
                "acc_svm": round(correct_svm / total_cv, 4),
                "acc_nsc": round(correct_nsc / total_cv, 4),
            }
            report["cv_benchmarks"].append(cv_rec)
            print(
                f"  5-fold CV @ MFW={mfw:4d}: CosineDelta={cv_rec['acc_cosine_delta']*100:5.1f}% | "
                f"BurrowsDelta={cv_rec['acc_burrows_delta']*100:5.1f}% | "
                f"SVM={cv_rec['acc_svm']*100:5.1f}% | NSC={cv_rec['acc_nsc']*100:5.1f}%",
                flush=True,
            )

        # Fit final model at MFW=1000 (or max in mfw_list) on all solo works -> attribute target chapters & rolling windows!
        mfw_eval = 1000 if 1000 in mfw_list else mfw_list[-1]
        vocab = build_mfw_vocab(doc_counters, doc_totals, mfw=mfw_eval, culling_pct=culling_pct)
        X_tr = vectorize_counters(doc_counters, doc_totals, vocab)
        mu, sd = fit_zscore(X_tr)
        Z_tr = apply_zscore(X_tr, mu, sd)
        centroids = np.vstack([Z_tr[y_train == 0].mean(axis=0), Z_tr[y_train == 1].mean(axis=0)])
        svm = fit_linear_svm_l2(Z_tr, y_train)

        # Chapter-level attribution
        X_ch = vectorize_counters([c["counter"] for c in chapters], [c["token_count"] for c in chapters], vocab)
        Z_ch = apply_zscore(X_ch, mu, sd)
        d_cos = cosine_delta_dist(Z_ch, centroids)  # col 0 = author_a, col 1 = author_b
        d_bur = burrows_delta_dist(Z_ch, centroids)
        svm_m = svm.decision_function(l2_normalize(Z_ch))  # < 0 => author_a, > 0 => author_b
        nsc_s = nearest_shrunken_centroid_scores(Z_tr, y_train, Z_ch)  # < 0 => author_a, > 0 => author_b

        ch_rows = []
        print(f"\n  Chapter-level attribution ({mode}, MFW={mfw_eval}) | (<0 = {author_a.split(',')[0]}, >0 = {author_b.split(',')[0]}):")
        for i, ch in enumerate(chapters):
            # Positive margin = closer to author_b (Collins), negative = closer to author_a (Dickens)
            cos_margin = float(d_cos[i, 0] - d_cos[i, 1])
            bur_margin = float(d_bur[i, 0] - d_bur[i, 1])
            svm_val = float(svm_m[i])
            nsc_val = float(nsc_s[i])
            winner = author_b.split(",")[0] if (cos_margin > 0 and svm_val > 0) else (
                author_a.split(",")[0] if (cos_margin < 0 and svm_val < 0) else "MIXED"
            )
            rel = "HIGH" if ch["word_count"] >= 4000 else ("MED" if ch["word_count"] >= 2000 else "SHORT")
            print(
                f"    [{ch['segment_idx']:2d}] {ch['title'][:28]:28s} ({ch['word_count']:5,d}w {rel:5s}) | "
                f"CosΔ={cos_margin:+.3f} BurΔ={bur_margin:+.3f} SVM={svm_val:+.3f} NSC={nsc_val:+.3f} => {winner}",
                flush=True,
            )
            ch_rows.append(
                {
                    "segment_idx": ch["segment_idx"],
                    "title": ch["title"],
                    "word_count": ch["word_count"],
                    "reliability": rel,
                    "cosine_delta_margin": round(cos_margin, 4),
                    "burrows_delta_margin": round(bur_margin, 4),
                    "svm_margin": round(svm_val, 4),
                    "nsc_margin": round(nsc_val, 4),
                    "predicted": winner,
                }
            )
        report["chapter_attribution"][mode] = ch_rows

        # Rolling window attribution (Eder 2016)
        if len(stream_tokens) >= window_words:
            win_counters = []
            win_totals = []
            win_meta = []
            for start in range(0, len(stream_tokens) - window_words + 1, step_words):
                end = start + window_words
                mid_pos = (start + end) // 2
                ch_name = next((t for a, b, t in chapter_spans if a <= mid_pos < b), "")
                win_counters.append(Counter(stream_tokens[start:end]))
                win_totals.append(window_words)
                win_meta.append({"start_tok": start, "end_tok": end, "mid_frac": round(mid_pos / len(stream_tokens), 4), "chapter": ch_name})
            X_w = vectorize_counters(win_counters, win_totals, vocab)
            Z_w = apply_zscore(X_w, mu, sd)
            dw_cos = cosine_delta_dist(Z_w, centroids)
            w_svm = svm.decision_function(l2_normalize(Z_w))
            w_nsc = nearest_shrunken_centroid_scores(Z_tr, y_train, Z_w)
            roll_rows = []
            for i, wm in enumerate(win_meta):
                cm = float(dw_cos[i, 0] - dw_cos[i, 1])
                roll_rows.append(
                    {
                        **wm,
                        "cosine_delta_margin": round(cm, 4),
                        "svm_margin": round(float(w_svm[i]), 4),
                        "nsc_margin": round(float(w_nsc[i]), 4),
                    }
                )
            report["rolling_attribution"][mode] = roll_rows

    if out_json:
        out_json.parent.mkdir(parents=True, exist_ok=True)
        out_json.write_text(json.dumps(report, indent=2), encoding="utf-8")
        print(f"\nWrote stylometry report to {out_json}", flush=True)
    return report


def main() -> None:
    ap = argparse.ArgumentParser(description="Corpus-DB v2 SpaCy-backed Stylometry Engine")
    ap.add_argument("--snapshot-dir", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    ap.add_argument("--target", type=str, default="wd:Q7045074", help="Target work_id (default: No Thoroughfare)")
    ap.add_argument("--author-a", type=str, default="Dickens, Charles")
    ap.add_argument("--author-b", type=str, default="Collins, Wilkie")
    ap.add_argument(
        "--modes",
        nargs="+",
        default=["surface_lower", "surface_pos", "lemma_pos", "syntax_pos_dep"],
    )
    ap.add_argument("--mfw", nargs="+", type=int, default=[100, 300, 500, 1000, 2000])
    ap.add_argument("--culling", type=float, default=10.0)
    ap.add_argument("--exclude-pronouns", action="store_true")
    ap.add_argument("--window-words", type=int, default=3000)
    ap.add_argument("--step-words", type=int, default=500)
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/stylometry-no-thoroughfare.json"))
    args = ap.parse_args()

    run_collaborative_benchmark(
        snapshot_dir=args.snapshot_dir,
        target_work_id=args.target,
        author_a=args.author_a,
        author_b=args.author_b,
        modes=args.modes,
        mfw_list=args.mfw,
        window_words=args.window_words,
        step_words=args.step_words,
        culling_pct=args.culling,
        exclude_pronouns=args.exclude_pronouns,
        out_json=args.out,
    )


if __name__ == "__main__":
    main()
