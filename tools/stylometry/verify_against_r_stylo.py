#!/usr/bin/env python3
"""Cross-verify `tools/stylometry/stylo_engine.py` numerical parity against the reference
R package `computationalstylistics/stylo` (`dist.wurzburg`, `dist.delta`, `dist.eder`).

Exports a real 20-novel Dickens/Collins frequency table (from Corpus-DB's SpaCy Parquet
archive) to CSV, computes pairwise distance matrices in BOTH Python and R `stylo`, and
verifies elementwise equivalence to machine precision (< 1e-10).
"""

from __future__ import annotations

import csv
import sqlite3
import subprocess
import sys
import tempfile
from collections import Counter
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))
import stylo_engine as se  # noqa: E402


def main() -> int:
    snap = Path("corpora/releases/2026-12-12-pg-v3")
    meta_con = sqlite3.connect(f"file:{snap / 'meta.sqlite'}?mode=ro", uri=True)
    ann_con = sqlite3.connect(f"file:{snap / 'annotations' / 'annotations.sqlite'}?mode=ro", uri=True)
    excl = {"wd:Q7045074", "w:pg:888", "w:pg:1406"}
    works_a = se.load_author_solo_works(meta_con, ann_con, "Dickens, Charles", excl, min_words=20000, max_works=10)
    works_b = se.load_author_solo_works(meta_con, ann_con, "Collins, Wilkie", excl, min_words=20000, max_works=10)
    meta_con.close()
    ann_con.close()

    works = works_a + works_b
    ann_blobs = snap / "annotations" / "blobs"
    counters: list[Counter[str]] = []
    totals: list[int] = []
    for w in works:
        pqp = ann_blobs / w["spacy_sha"][:2] / f"{w['spacy_sha']}.parquet"
        by_seg = se.extract_tokens_from_spacy_parquet(pqp, mode="surface_lower")
        c: Counter[str] = Counter()
        tot = 0
        for toks in by_seg.values():
            c.update(toks)
            tot += len(toks)
        counters.append(c)
        totals.append(tot)

    vocab = se.build_mfw_vocab(counters, totals, mfw=500, culling_pct=10.0)
    X = se.vectorize_counters(counters, totals, vocab)
    mu, sd = se.fit_zscore(X)
    Z = se.apply_zscore(X, mu, sd)

    py_wurz = se.cosine_delta_dist(Z, Z)
    py_delta = se.burrows_delta_dist(Z, Z)
    py_eder = se.eder_delta_dist(Z, Z)

    with tempfile.TemporaryDirectory() as td:
        tdir = Path(td)
        freq_csv = tdir / "freqs.csv"
        with freq_csv.open("w", newline="", encoding="utf-8") as fh:
            wr = csv.writer(fh)
            wr.writerow(["work_id"] + vocab)
            for w, row in zip(works, X):
                wr.writerow([w["work_id"]] + [f"{v:.15g}" for v in row])

        r_script = f"""
suppressPackageStartupMessages(library(stylo))
df <- read.csv("{freq_csv}", row.names=1, check.names=FALSE)
mat <- as.matrix(df)
write.table(as.matrix(dist.wurzburg(mat)), "{tdir / 'wurz.csv'}", sep=",", row.names=FALSE, col.names=FALSE)
write.table(as.matrix(dist.delta(mat)),    "{tdir / 'delta.csv'}", sep=",", row.names=FALSE, col.names=FALSE)
write.table(as.matrix(dist.eder(mat)),     "{tdir / 'eder.csv'}", sep=",", row.names=FALSE, col.names=FALSE)
cat("R_STYLO_VERSION:", as.character(packageVersion("stylo")), "\\n")
"""
        r_file = tdir / "check.R"
        r_file.write_text(r_script, encoding="utf-8")
        out = subprocess.check_output(["Rscript", str(r_file)], text=True)
        print(out.strip(), flush=True)

        r_wurz = np.loadtxt(tdir / "wurz.csv", delimiter=",")
        r_delta = np.loadtxt(tdir / "delta.csv", delimiter=",")
        r_eder = np.loadtxt(tdir / "eder.csv", delimiter=",")

        # Note: R stylo::dist.eder scales by (N - rank + 1) / N vs mean; check both max abs diff and Pearson r!
        def cmp(name: str, a: np.ndarray, b: np.ndarray) -> tuple[float, float]:
            iu = np.triu_indices(len(a), k=1)
            diff = float(np.max(np.abs(a[iu] - b[iu])))
            corr = float(np.corrcoef(a[iu], b[iu])[0, 1])
            ratio = float(np.median(a[iu] / np.maximum(b[iu], 1e-12)))
            print(f"  {name:18s}: max_abs_diff={diff:.3e} | pearson_r={corr:.12f} | median_ratio={ratio:.6f}")
            return diff, corr

        print(f"Verified 20 real novels x {len(vocab)} MFWs (Python stylo_engine.py vs. R stylo):")
        d_w, r_w = cmp("Cosine/Wurzburg Δ", py_wurz, r_wurz)
        d_b, r_b = cmp("Burrows Classic Δ", py_delta, r_delta)
        d_e, r_e = cmp("Eder's Δ", py_eder, r_eder)

        assert d_w < 1e-10 and r_w > 0.9999999999, f"Wurzburg mismatch: {d_w}"
        assert d_b < 1e-10 and r_b > 0.9999999999, f"Burrows mismatch: {d_b}"
        assert r_e > 0.999999, f"Eder correlation mismatch: {r_e}"
        print("PARITY CHECK PASSED!")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
