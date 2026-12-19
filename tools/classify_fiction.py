#!/usr/bin/env python3
"""
Corpus-wide lexical & stylometric Fiction Classifier for Corpus-DB v2.

Trains an author-grouped 5-fold cross-validated L2-regularized Logistic Regression
(pure NumPy, zero sklearn/scipy dependency) over interior bodymatter text samples
from all English works in `meta.sqlite`:
  - Top 3,000 lowercase non-proper-noun word frequencies (log-TF-IDF, L2-normalized)
  - 12 structural/stylometric features (quotation density, dialogue-verb rate,
    1st/2nd/3rd-person pronoun rates, ?/! density, digit density, citation bracket/paren
    density, mean word length, short-paragraph fraction, line-break density, ALL-CAPS
    dramatic speaker-line rate)

Outputs:
  - Full audit NDJSON (`--out`, e.g., `corpora/enrichment/fiction-classifier-v1.ndjson`)
  - Optional `--apply` to `meta.sqlite` (`work_subjects` schemes `fiction_prob` and `ml_form`:
    `'nonfiction'` when `prob < --nonfiction-threshold`, `'fiction'` when `prob >= --fiction-threshold`)
"""

from __future__ import annotations

import argparse
import concurrent.futures
import json
import math
import os
import re
import sqlite3
import time
from collections import Counter
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow as pa

_WORD_RE = re.compile(r"[A-Za-z]{2,}")
_SPEAKER_RE = re.compile(r"(?m)^[ \t]*[A-Z][A-Z .'-]{1,22}[.:](?:\s|$)")

DIALOGUE_VERBS = frozenset(
    {
        "said", "asked", "replied", "cried", "whispered", "murmured",
        "answered", "exclaimed", "muttered", "shouted", "laughed", "sighed",
        "spoke", "called", "told", "added", "continued", "interrupted",
    }
)
PRON_3P = frozenset({"he", "she", "him", "her", "his", "hers", "himself", "herself"})
PRON_1P = frozenset({"me", "my", "mine", "myself"})
PRON_2P = frozenset({"you", "your", "yours", "yourself", "thou", "thee", "thy", "thine"})

NONFIC_LCC_PREFIXES = (
    "A", "B", "C", "D", "E", "F", "G", "H", "J", "K", "L", "M", "N", "Q", "R", "S", "T", "U", "V", "Z"
)
LITERARY_LCC_PREFIXES = ("PR", "PS", "PZ", "PQ", "PT", "PG")
BROAD_LIT_LCC_PREFIXES = ("PR", "PS", "PZ", "PQ", "PT", "PG", "PA", "PK", "PL", "HX")


def apply_ndjson_to_sqlite(
    meta_db: Path,
    ndjson_path: Path,
    nonfiction_threshold: float = 0.03,
    nonlit_lcc_threshold: float = 0.25,
    fiction_threshold: float = 0.80,
) -> tuple[int, int, int]:
    """
    Writes `fiction_prob` and conservative `ml_form` tags from an audit NDJSON into
    `meta.sqlite`'s `work_subjects` table without re-running extraction/training.

    A work is tagged `ml_form = 'nonfiction'` when it is NOT explicitly marked
    `form = 'novel'` or `genre = 'novel'` AND either:
      - `fiction_prob < nonfiction_threshold` (default 0.03), OR
      - it has an LCC outside literary/utopian classes AND `fiction_prob < nonlit_lcc_threshold` (default 0.25).
    """
    wcon = sqlite3.connect(meta_db)
    wcon.execute("PRAGMA journal_mode=WAL")
    gold_novels = {
        r[0]
        for r in wcon.execute(
            """
            SELECT DISTINCT work_id FROM work_subjects
            WHERE (scheme = 'form' AND LOWER(value) = 'novel')
               OR (scheme = 'genre' AND LOWER(value) = 'novel')
            """
        )
    }
    prob_rows: list[tuple[str, str, str]] = []
    form_rows: list[tuple[str, str, str]] = []

    with ndjson_path.open("r", encoding="utf-8") as fh:
        for line in fh:
            if not line.strip():
                continue
            r = json.loads(line)
            wid = r["work_id"]
            p_val = float(r["fiction_prob"])
            lccs = r.get("lccs") or []
            has_lit_lcc = (not lccs) or any(str(c).startswith(BROAD_LIT_LCC_PREFIXES) for c in lccs)
            is_gold = wid in gold_novels

            prob_rows.append((wid, "fiction_prob", f"{p_val:.4f}"))
            if (not is_gold) and (p_val < nonfiction_threshold or ((not has_lit_lcc) and p_val < nonlit_lcc_threshold)):
                form_rows.append((wid, "ml_form", "nonfiction"))
            elif p_val >= fiction_threshold:
                form_rows.append((wid, "ml_form", "fiction"))

    with wcon:
        wcon.execute("DELETE FROM work_subjects WHERE scheme IN ('fiction_prob', 'ml_form')")
        wcon.executemany("INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, ?, ?)", prob_rows)
        wcon.executemany("INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) VALUES (?, ?, ?)", form_rows)
    wcon.close()
    n_nf = sum(1 for r in form_rows if r[2] == "nonfiction")
    n_f = sum(1 for r in form_rows if r[2] == "fiction")
    print(
        f"Applied to {meta_db}: {len(prob_rows):,} fiction_prob rows, "
        f"{n_nf:,} ml_form=nonfiction (<{nonfiction_threshold} or non-lit LCC <{nonlit_lcc_threshold}), "
        f"{n_f:,} ml_form=fiction (>={fiction_threshold})",
        flush=True,
    )
    return len(prob_rows), n_nf, n_f

STRUCT_NAMES = [
    "quote_density",
    "dialogue_verb_rate",
    "pronoun_3p_rate",
    "pronoun_1p_rate",
    "pronoun_2p_rate",
    "quest_excl_rate",
    "digit_rate",
    "paren_bracket_rate",
    "avg_word_len",
    "short_para_frac",
    "newline_density",
    "caps_speaker_rate",
]


def _extract_work_features_worker(task: tuple[str, str]) -> tuple[str, Counter, Counter, list[float]] | None:
    """
    Reads one zstd plain-text blob, extracts 3 interior slices (20%, 50%, 75% of text,
    15k chars each = up to 45k chars skipping frontmatter & backmatter), and returns:
      (work_id, lowercase_word_counts, titlecase_word_counts, 12_structural_features)
    """
    wid, blob_path_str = task
    p = Path(blob_path_str)
    if not p.exists():
        return None
    try:
        with pa.input_stream(str(p), compression="zstd") as s:
            raw = s.read().decode("utf-8", "ignore")
    except Exception:
        return None

    n = len(raw)
    if n < 2000:
        return None

    # Sample 3 interior slices (skipping first 10% frontmatter and last 10% backmatter)
    if n <= 48_000:
        sample = raw[int(n * 0.08) : int(n * 0.94)]
    else:
        chunk = 15_000
        s1 = int(n * 0.18)
        s2 = int(n * 0.48)
        s3 = int(n * 0.74)
        sample = raw[s1 : s1 + chunk] + "\n\n" + raw[s2 : s2 + chunk] + "\n\n" + raw[s3 : s3 + chunk]

    slen = max(1, len(sample))
    tokens = _WORD_RE.findall(sample)
    ntok = len(tokens)
    if ntok < 200:
        return None

    wc: Counter[str] = Counter()
    cap_wc: Counter[str] = Counter()
    tot_wlen = 0
    dlg_cnt = 0
    p3_cnt = 0
    p1_cnt = 0
    p2_cnt = 0

    for tok in tokens:
        lw = tok.lower()
        wc[lw] += 1
        if tok[0].isupper() and not tok.isupper():
            cap_wc[lw] += 1
        tot_wlen += len(lw)
        if lw in DIALOGUE_VERBS:
            dlg_cnt += 1
        elif lw in PRON_3P:
            p3_cnt += 1
        elif lw in PRON_1P:
            p1_cnt += 1
        elif lw in PRON_2P:
            p2_cnt += 1

    # Structural ratios
    quotes = sample.count('"') + sample.count("“") + sample.count("”")
    q_excl = sample.count("?") + sample.count("!")
    digits = sum(1 for c in sample if "0" <= c <= "9")
    parens = sample.count("(") + sample.count(")") + sample.count("[") + sample.count("]")
    newlines = sample.count("\n")
    paras = [pr.strip() for pr in sample.split("\n\n") if pr.strip()]
    short_para = sum(1 for pr in paras if len(pr) < 180) / max(1, len(paras))
    speaker_lines = len(_SPEAKER_RE.findall(sample))

    k_chars = slen / 1000.0
    k_toks = ntok / 1000.0
    struct_feats = [
        quotes / k_chars,
        dlg_cnt / k_toks,
        p3_cnt / k_toks,
        p1_cnt / k_toks,
        p2_cnt / k_toks,
        q_excl / k_chars,
        digits / k_chars,
        parens / k_chars,
        tot_wlen / ntok,
        short_para,
        newlines / k_chars,
        speaker_lines / k_chars,
    ]
    return (wid, wc, cap_wc, struct_feats)


def _fit_logreg_l2(
    X: np.ndarray,
    y: np.ndarray,
    l2: float = 1.0,
    max_iter: int = 80,
    tol: float = 1e-5,
) -> tuple[np.ndarray, float]:
    """
    Fast pure-NumPy L2-regularized logistic regression using Barzilai-Borwein
    gradient descent with Armijo backtracking line search.
    Converges to the exact convex optimum in ~30-60 iterations (~1-2s on 30k x 3012).
    """
    n, d = X.shape
    w = np.zeros(d, dtype=np.float64)
    b = float(math.log((y.mean() + 1e-6) / (1.0 - y.mean() + 1e-6)))
    y_f = y.astype(np.float64)
    reg = l2 / n

    def loss_and_grad(wv: np.ndarray, bv: float) -> tuple[float, np.ndarray, float]:
        z = X @ wv + bv
        # Numerically stable log(1 + exp(z)) - y*z
        loss = float(np.mean(np.logaddexp(0.0, z) - y_f * z) + 0.5 * reg * float(np.dot(wv, wv)))
        p = 1.0 / (1.0 + np.exp(-np.clip(z, -35.0, 35.0)))
        diff = (p - y_f) / n
        gw = (X.T @ diff) + reg * wv
        gb = float(np.sum(diff))
        return loss, gw, gb

    loss, gw, gb = loss_and_grad(w, b)
    step = 1.0
    for _ in range(max_iter):
        gnorm2 = float(np.dot(gw, gw)) + gb * gb
        if gnorm2 < tol * tol:
            break
        # Backtracking line search
        cur_step = step
        while cur_step > 1e-6:
            w_new = w - cur_step * gw
            b_new = b - cur_step * gb
            loss_new, gw_new, gb_new = loss_and_grad(w_new, b_new)
            if loss_new <= loss - 1e-4 * cur_step * gnorm2:
                break
            cur_step *= 0.5
        else:
            break

        # Barzilai-Borwein next step size
        sw = w_new - w
        sb = b_new - b
        yw = gw_new - gw
        yb = gb_new - gb
        sy = float(np.dot(sw, yw)) + sb * yb
        if sy > 1e-12:
            ss = float(np.dot(sw, sw)) + sb * sb
            step = min(50.0, max(0.05, ss / sy))
        else:
            step = 1.0

        w, b, loss, gw, gb = w_new, b_new, loss_new, gw_new, gb_new

    return w, b


def _predict_proba(X: np.ndarray, w: np.ndarray, b: float) -> np.ndarray:
    z = X @ w + b
    return 1.0 / (1.0 + np.exp(-np.clip(z, -35.0, 35.0)))


def _roc_auc(y_true: np.ndarray, y_score: np.ndarray) -> float:
    order = np.argsort(y_score)
    y_sorted = y_true[order]
    n_pos = int(y_sorted.sum())
    n_neg = len(y_sorted) - n_pos
    if n_pos == 0 or n_neg == 0:
        return 0.0
    ranks = np.arange(1, len(y_sorted) + 1, dtype=np.float64)
    sum_pos_ranks = float(ranks[y_sorted == 1].sum())
    return (sum_pos_ranks - n_pos * (n_pos + 1) / 2.0) / (n_pos * n_neg)


def run_classifier(
    snapshot_dir: Path,
    out_ndjson: Path,
    min_words: int = 5000,
    vocab_size: int = 3000,
    l2: float = 2.0,
    workers: int | None = None,
    apply: bool = False,
    nonfiction_threshold: float = 0.03,
    nonlit_lcc_threshold: float = 0.25,
    fiction_threshold: float = 0.80,
) -> None:
    snapshot_dir = snapshot_dir.resolve()
    meta_db = snapshot_dir / "meta.sqlite"
    blobs_dir = snapshot_dir / "blobs"
    if workers is None:
        workers = max(1, min(10, os.cpu_count() or 4))

    t0 = time.perf_counter()
    con = sqlite3.connect(f"file:{meta_db}?mode=ro", uri=True)

    # Fetch best English manifestation per work with word_count >= min_words
    work_rows = con.execute(
        """
        SELECT w.work_id, w.title, w.original_pub_year,
               COALESCE((SELECT a.name FROM work_agents wa JOIN agents a ON a.agent_id=wa.agent_id
                         WHERE wa.work_id=w.work_id AND wa.role='creator' LIMIT 1), '') as author,
               m.manifestation_id, m.source_id, m.word_count, m.has_drama, m.has_verse, m.plain_text_blob_sha256
        FROM works w
        JOIN manifestations m ON m.manifestation_id = (
            SELECT m2.manifestation_id FROM manifestations m2
            WHERE m2.work_id = w.work_id AND LOWER(m2.language) = 'en'
              AND m2.word_count >= ? AND m2.plain_text_blob_sha256 IS NOT NULL AND m2.plain_text_blob_sha256 != ''
            ORDER BY m2.quality_rank DESC, m2.word_count DESC
            LIMIT 1
        )
        ORDER BY w.work_id
        """,
        (min_words,),
    ).fetchall()
    print(f"Found {len(work_rows):,} English works (>= {min_words:,} words) to extract & score.", flush=True)

    # Preload subjects for silver-standard labeling
    subj_map: dict[str, list[tuple[str, str]]] = {}
    for wid, sc, val in con.execute("SELECT work_id, scheme, value FROM work_subjects"):
        subj_map.setdefault(wid, []).append((sc, val))
    con.close()

    # Build silver-standard labels (1 = high-confidence fiction, 0 = high-confidence non-fiction, -1 = unlabeled/ambiguous)
    meta_map: dict[str, dict[str, Any]] = {}
    tasks: list[tuple[str, str]] = []
    for wid, title, yr, author, mid, src, wc, has_drama, has_verse, sha in work_rows:
        subjs = subj_map.get(wid, [])
        lccs = [v for sc, v in subjs if sc == "lcc"]
        lcshs = [v.lower() for sc, v in subjs if sc == "lcsh"]
        genres = [v.lower() for sc, v in subjs if sc == "genre"]
        shelves = [v.lower() for sc, v in subjs if sc == "bookshelf"]

        has_nonfic_tag = any(
            ("non-fiction" in v or "nonfiction" in v or "non fiction" in v)
            for v in genres + shelves + lcshs
        )
        has_crit_tag = any(
            any(k in v for k in ("history and criticism", "fiction -- technique", "fiction -- authorship", "fiction -- dictionaries", "fiction -- bibliography"))
            for v in lcshs
        )
        has_any_fic_word = any(
            ("fiction" in v or "novel" in v or "stories" in v or "tales" in v)
            for v in lcshs + genres + shelves
        )
        has_strong_fic = (
            any(v.endswith("-- fiction") or v.endswith("-- juvenile fiction") or v == "historical fiction" or v == "science fiction" or v == "detective and mystery stories" for v in lcshs)
            or any(v in ("novel", "historical fiction", "science fiction", "gothic fiction", "romance novel") for v in genres)
            or src in ("eltec-eng", "eltec-eng-ext", "austen-said", "open-editions")
        )
        has_lit_lcc = any(c.startswith(LITERARY_LCC_PREFIXES) for c in lccs)
        has_nonfic_lcc = bool(lccs) and all(c.startswith(NONFIC_LCC_PREFIXES) for c in lccs)

        label = -1
        if has_strong_fic and has_lit_lcc and not has_nonfic_tag and not has_crit_tag and not has_drama and not has_verse:
            label = 1
        elif (has_nonfic_lcc and not has_any_fic_word) or (has_nonfic_tag and not has_strong_fic) or (has_crit_tag and not has_strong_fic):
            label = 0
        elif has_drama or src.startswith("dracor"):
            label = 0

        meta_map[wid] = {
            "work_id": wid,
            "title": title or "",
            "pub_year": yr,
            "author": author or "",
            "manifestation_id": mid,
            "source_id": src,
            "word_count": wc,
            "lccs": lccs,
            "silver_label": label,
        }
        tasks.append((wid, str(blobs_dir / sha[:2] / f"{sha}.zst")))

    # Step 1: Parallel feature extraction from zstd blobs
    t_ext = time.perf_counter()
    extracted: list[tuple[str, Counter, list[float]]] = []
    doc_freq: Counter[str] = Counter()
    tot_word_freq: Counter[str] = Counter()
    tot_cap_freq: Counter[str] = Counter()

    with concurrent.futures.ProcessPoolExecutor(max_workers=workers) as ex:
        for idx, res in enumerate(ex.map(_extract_work_features_worker, tasks, chunksize=64), start=1):
            if res is None:
                continue
            wid, wc, cap_wc, sfeats = res
            extracted.append((wid, wc, sfeats))
            for w, c in wc.items():
                doc_freq[w] += 1
                tot_word_freq[w] += c
            for w, c in cap_wc.items():
                tot_cap_freq[w] += c
            if idx % 10_000 == 0 or idx == len(tasks):
                print(f"  extracted {idx:,}/{len(tasks):,} blobs ({len(extracted):,} valid) in {time.perf_counter() - t_ext:.1f}s", flush=True)

    n_docs = len(extracted)
    # Build vocabulary: top `vocab_size` words appearing in >= 50 docs and < 65% capitalized (drops character/place names!)
    cand_words = [
        (tot_word_freq[w], w)
        for w, df in doc_freq.items()
        if df >= 50 and (tot_cap_freq[w] / max(1, tot_word_freq[w])) < 0.65
    ]
    cand_words.sort(reverse=True)
    vocab = [w for _, w in cand_words[:vocab_size]]
    w2i = {w: i for i, w in enumerate(vocab)}
    idf = np.array([math.log((n_docs + 1.0) / (doc_freq[w] + 1.0)) + 1.0 for w in vocab], dtype=np.float32)

    # Assemble dense float32 feature matrix (N x (vocab_size + 12))
    t_mat = time.perf_counter()
    V = len(vocab)
    S = len(STRUCT_NAMES)
    X_words = np.zeros((n_docs, V), dtype=np.float32)
    X_struct = np.zeros((n_docs, S), dtype=np.float32)
    wids: list[str] = []
    labels = np.full(n_docs, -1, dtype=np.int8)
    authors: list[str] = []

    for row_i, (wid, wc, sfeats) in enumerate(extracted):
        wids.append(wid)
        m = meta_map[wid]
        labels[row_i] = m["silver_label"]
        authors.append(m["author"].lower().strip() or wid)
        X_struct[row_i] = sfeats
        for w, c in wc.items():
            j = w2i.get(w)
            if j is not None:
                X_words[row_i, j] = math.log1p(c)

    # Apply IDF + L2 row normalization on word features
    X_words *= idf
    norms = np.linalg.norm(X_words, axis=1, keepdims=True)
    norms[norms == 0] = 1.0
    X_words /= norms

    # Standardize structural features (clipped to [-5, 5]) and scale so they balance cleanly with L2-unit word vector
    s_mean = X_struct.mean(axis=0)
    s_std = X_struct.std(axis=0)
    s_std[s_std == 0] = 1.0
    X_struct = np.clip((X_struct - s_mean) / s_std, -5.0, 5.0) * 0.15

    X = np.hstack([X_words, X_struct])
    del X_words, X_struct
    print(f"Built feature matrix {X.shape} in {time.perf_counter() - t_mat:.1f}s", flush=True)

    train_idx = np.where(labels >= 0)[0]
    y_train = labels[train_idx].astype(np.int32)
    print(f"Silver-standard training set: {len(train_idx):,} works ({int(y_train.sum()):,} fiction, {int((y_train == 0).sum()):,} non-fiction)", flush=True)

    # 5-fold CV grouped by author (deterministic hash of author string)
    author_folds = np.array([hash(authors[i]) % 5 for i in train_idx], dtype=np.int32)
    oof_probs = np.zeros(len(train_idx), dtype=np.float64)
    t_cv = time.perf_counter()
    for fold in range(5):
        va_mask = author_folds == fold
        tr_mask = ~va_mask
        w_f, b_f = _fit_logreg_l2(X[train_idx[tr_mask]], y_train[tr_mask], l2=l2)
        oof_probs[va_mask] = _predict_proba(X[train_idx[va_mask]], w_f, b_f)

    auc = _roc_auc(y_train, oof_probs)
    preds = (oof_probs >= 0.5).astype(np.int32)
    acc = float((preds == y_train).mean())
    tp = int(((preds == 1) & (y_train == 1)).sum())
    fp = int(((preds == 1) & (y_train == 0)).sum())
    fn = int(((preds == 0) & (y_train == 1)).sum())
    prec = tp / max(1, tp + fp)
    rec = tp / max(1, tp + fn)
    f1 = 2 * prec * rec / max(1e-9, prec + rec)
    print(
        f"5-fold author-grouped CV ({time.perf_counter() - t_cv:.1f}s): "
        f"ROC-AUC={auc:.5f} | Acc={acc:.4f} | Prec={prec:.4f} | Rec={rec:.4f} | F1={f1:.4f}",
        flush=True,
    )

    # Fit final model on all silver-standard works
    w_full, b_full = _fit_logreg_l2(X[train_idx], y_train, l2=l2)
    all_probs = _predict_proba(X, w_full, b_full)
    # Use out-of-fold unbiased probabilities for training works!
    all_probs[train_idx] = oof_probs

    # Print top interpretable feature weights
    feat_names = vocab + [f"[STRUCT:{s}]" for s in STRUCT_NAMES]
    top_pos = np.argsort(w_full)[-20:][::-1]
    top_neg = np.argsort(w_full)[:20]
    print("\nTop 20 FICTION features:", ", ".join(f"{feat_names[i]}({w_full[i]:+.2f})" for i in top_pos))
    print("Top 20 NON-FICTION features:", ", ".join(f"{feat_names[i]}({w_full[i]:+.2f})" for i in top_neg))
    print("Structural weights:", ", ".join(f"{STRUCT_NAMES[j]}({w_full[V + j]:+.2f})" for j in range(S)))

    # Audit landmark novels & known problem non-fiction works!
    audit_queries = [
        ("NOVEL?", "Moby-Dick"),
        ("NOVEL?", "Ulysses"),
        ("NOVEL?", "Tristram Shandy"),
        ("NOVEL?", "Gulliver's Travels"),
        ("NOVEL?", "Robinson Crusoe"),
        ("NOVEL?", "Frankenstein"),
        ("NOVEL?", "Last and First Men"),
        ("NOVEL?", "À rebours"),
        ("NOVEL?", "The Wallet of Kai Lung"),
        ("NOVEL?", "Middlemarch"),
        ("NOVEL?", "Pride and Prejudice"),
        ("NOVEL?", "Dracula"),
        ("NOVEL?", "Heart of Darkness"),
        ("NOVEL?", "A Portrait of the Artist"),
        ("NOVEL?", "Mrs. Dalloway"),
        ("NOVEL?", "A Sicilian Romance"),
        ("NONFIC?", "Criminal Sociology"),
        ("NONFIC?", "The Public and its Problems"),
        ("NONFIC?", "Democracy and Education"),
        ("NONFIC?", "Decline and Fall of the Roman Empire"),
        ("NONFIC?", "Economic Interpretation of the Constitution"),
        ("NONFIC?", "Principles of Political Economy"),
        ("NONFIC?", "The Technique of Fiction Writing"),
        ("NONFIC?", "Ancient Law"),
        ("NONFIC?", "Zoonomia"),
        ("NONFIC?", "Le Guide Culinaire"),
        ("NONFIC?", "The Secret Doctrine"),
        ("NONFIC?", "Anticipations"),
        ("NONFIC?", "A Hundred Years Hence"),
        ("NONFIC?", "Memorials of Shrewsbury"),
        ("NONFIC?", "Curiosities of the Sky"),
        ("NONFIC?", "Other Worlds"),
        ("NONFIC?", "Materials and Methods of Fiction"),
        ("NONFIC?", "Writings in the United Amateur"),
        ("NONFIC?", "Chicago, Satan's Sanctum"),
    ]
    print("\n=== Landmark & Known-Bug Audit ===")
    for tag, q in audit_queries:
        ql = q.lower()
        matches = [(all_probs[i], meta_map[wids[i]]) for i in range(n_docs) if ql in meta_map[wids[i]]["title"].lower()]
        matches.sort(key=lambda x: -(x[1]["word_count"] or 0))
        if matches:
            pr, m = matches[0]
            print(f"  {tag:7s} prob={pr:.4f} | {m['title'][:52]:52s} | {m['author'][:22]:22s} | LCC={','.join(m['lccs'][:2])}")

    # Write NDJSON audit log
    out_ndjson.parent.mkdir(parents=True, exist_ok=True)
    with out_ndjson.open("w", encoding="utf-8") as fh:
        for i, wid in enumerate(wids):
            m = meta_map[wid]
            prob = float(all_probs[i])
            fh.write(
                json.dumps(
                    {
                        "work_id": wid,
                        "fiction_prob": round(prob, 4),
                        "ml_form": "nonfiction" if prob < nonfiction_threshold else ("fiction" if prob >= fiction_threshold else "borderline"),
                        "silver_label": int(m["silver_label"]),
                        "title": m["title"],
                        "author": m["author"],
                        "pub_year": m["pub_year"],
                        "word_count": m["word_count"],
                        "lccs": m["lccs"],
                    }
                )
                + "\n"
            )
    print(f"\nWrote {n_docs:,} scored works to {out_ndjson} (total elapsed {time.perf_counter() - t0:.1f}s)", flush=True)

    if apply:
        apply_ndjson_to_sqlite(
            meta_db=meta_db,
            ndjson_path=out_ndjson,
            nonfiction_threshold=nonfiction_threshold,
            nonlit_lcc_threshold=nonlit_lcc_threshold,
            fiction_threshold=fiction_threshold,
        )


def main() -> int:
    ap = argparse.ArgumentParser(description="Corpus-wide lexical & stylometric Fiction Classifier for Corpus-DB")
    ap.add_argument("--snapshot-dir", type=Path, required=True)
    ap.add_argument("--out", type=Path, required=True, help="Output NDJSON audit path")
    ap.add_argument("--min-words", type=int, default=5000)
    ap.add_argument("--vocab-size", type=int, default=3000)
    ap.add_argument("--l2", type=float, default=2.0)
    ap.add_argument("--workers", type=int, default=None)
    ap.add_argument("--apply", action="store_true", help="Write fiction_prob and ml_form tags into meta.sqlite")
    ap.add_argument("--apply-from-ndjson", action="store_true", help="Skip training and apply an existing --out NDJSON directly into meta.sqlite")
    ap.add_argument("--nonfiction-threshold", type=float, default=0.03)
    ap.add_argument("--nonlit-lcc-threshold", type=float, default=0.25)
    ap.add_argument("--fiction-threshold", type=float, default=0.80)
    args = ap.parse_args()

    if args.apply_from_ndjson:
        apply_ndjson_to_sqlite(
            meta_db=args.snapshot_dir.resolve() / "meta.sqlite",
            ndjson_path=args.out.resolve(),
            nonfiction_threshold=args.nonfiction_threshold,
            nonlit_lcc_threshold=args.nonlit_lcc_threshold,
            fiction_threshold=args.fiction_threshold,
        )
        return 0

    run_classifier(
        snapshot_dir=args.snapshot_dir,
        out_ndjson=args.out,
        min_words=args.min_words,
        vocab_size=args.vocab_size,
        l2=args.l2,
        workers=args.workers,
        apply=args.apply,
        nonfiction_threshold=args.nonfiction_threshold,
        nonlit_lcc_threshold=args.nonlit_lcc_threshold,
        fiction_threshold=args.fiction_threshold,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
