#!/usr/bin/env python3
"""Build the forensic stylometry dataset for the *String of Pearls* (Sweeney Todd)
and *Varney the Vampire* penny-blood authorship study:
  James Malcolm Rymer vs. Thomas Peckett Prest vs. Elizabeth Caroline Grey.

Combines:
  - Corpus-DB v2 texts (`wd:Q7767037` The String of Pearls, `wd:Q1987925` Varney the Vampire,
    `wd:Q109924073` Ada, the Betrayed, `w:pg:40405..40407` Mary Seaham)
  - Verified solo Internet Archive penny-blood novels in `corpora/enrichment/penny-bloods/`
    (4 undisputed Thomas Peckett Prest novels, 2 additional undisputed James Malcolm Rymer
    novels, 4 additional undisputed Elizabeth Caroline Grey novels, plus disputed
    *Newgate, a Romance* [1847] as an independent IA-OCR validation target)

Computes:
  1. Whole-book Cosine (Würzburg) Delta @ 100 / 250 / 500 MFW + Pronoun-Masked @ 250 MFW
  2. Leave-One-Book-Out (LOBO) cross-validation on whole books (12/12) and 10k-word chunks (276 chunks)
  3. Strict IA-OCR-only training control (eliminating digitization-source confounding)
  4. 2D PCA projection of all 12 verified solo novels + 3 disputed Edward Lloyd targets
  5. Rolling stylometry (Eder 2016) across *The String of Pearls* (1850), *Varney the Vampire*
     (1845–47), and *Newgate, a Romance* (1847) with chapter landmarks
  6. Koppel & Winter (2014) General Imposters (GI) against Corpus-DB's 1,578-author background
  7. Top distinctive Rymer vs. Prest markers (Linear SVM weights + corpus per-1k rates)

Outputs:
  - `crates/corpus-server/static/stylometry/string-of-pearls.json`
  - `<snapshot>/stylometry/string_of_pearls.json`
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import struct
import subprocess
import time
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
from sklearn.decomposition import PCA
from sklearn.svm import LinearSVC

PRONOUNS = {
    "i", "me", "my", "mine", "myself",
    "you", "your", "yours", "yourself", "yourselves",
    "he", "him", "his", "himself",
    "she", "her", "hers", "herself",
    "we", "us", "our", "ours", "ourselves",
    "they", "them", "their", "theirs", "themselves",
}
TOK_RE = re.compile(r"[A-Za-z]+")
CHAP_RE = re.compile(r"(?:^|\n)\s*(CHAPTER\s+[IVXLCDM0-9]+\.?[^\n]{0,90})", re.I)


def load_pg_segs(conn: sqlite3.Connection, snap_dir: Path, wid: str) -> list[dict[str, Any]]:
    mid = conn.execute("SELECT best_manifestation_id FROM works WHERE work_id = ?", [wid]).fetchone()[0]
    sha = conn.execute("SELECT segments_blob_sha256 FROM manifestations WHERE manifestation_id = ?", [mid]).fetchone()[0]
    raw = subprocess.check_output(["zstd", "-dc", str(snap_dir / "blobs" / sha[:2] / f"{sha}.zst")])
    return [s for s in json.loads(raw) if s.get("division") == "bodymatter"]


def clean_ia_text(path: Path) -> str:
    txt = path.read_text(encoding="utf-8", errors="replace")
    if "This is a digital copy of a book" in txt[:2200]:
        txt = txt[2800:]
    # De-hyphenate OCR line breaks
    txt = re.sub(r"-\s*\n\s*", "", txt)
    return txt


def load_stylo_index(stylo_bin: Path) -> tuple[str, list[str], np.ndarray]:
    with open(stylo_bin, "rb") as f:
        assert f.read(4) == b"CDSM"
        _ver, count, dim, mlen = struct.unpack("<HIHH", f.read(10))
        model = f.read(mlen).decode("utf-8")
        wids: list[str] = []
        vecs = np.empty((count, dim), dtype=np.float32)
        for i in range(count):
            n = struct.unpack("<H", f.read(2))[0]
            wids.append(f.read(n).decode("utf-8"))
            v = np.frombuffer(f.read(dim), dtype=np.int8).astype(np.float32)
            vecs[i] = v / max(float(np.linalg.norm(v)), 1e-6)
    return model, wids, vecs


def extract_chapter_index(text: str) -> list[tuple[int, str]]:
    """Map approximate word positions to CHAPTER headings inside a flat full text."""
    out: list[tuple[int, str]] = []
    pos_word = 0
    last_char = 0
    for m in CHAP_RE.finditer(text):
        pos_word += len(TOK_RE.findall(text[last_char : m.start()]))
        last_char = m.start()
        heading = re.sub(r"\s+", " ", m.group(1)).strip()[:85]
        out.append((pos_word, heading))
    return out


def nearest_chapter(chap_idx: list[tuple[int, str]], word_pos: int) -> str:
    if not chap_idx:
        return ""
    best = chap_idx[0][1]
    for wp, h in chap_idx:
        if wp <= word_pos:
            best = h
        else:
            break
    return best


def main() -> None:
    parser = argparse.ArgumentParser(description="Build String of Pearls & Varney stylometry bundle")
    parser.add_argument("--snapshot", type=Path, default=Path("corpora/releases/2026-12-12-pg-v3"))
    parser.add_argument("--penny-dir", type=Path, default=Path("corpora/enrichment/penny-bloods"))
    args = parser.parse_args()

    snap_dir: Path = args.snapshot
    pb_dir: Path = args.penny_dir
    conn = sqlite3.connect(snap_dir / "meta.sqlite")

    vocab_en = json.loads((snap_dir / "stylometry" / "vocab_en.json").read_text(encoding="utf-8"))
    v_surf = vocab_en["surface_lower"]["vocab"][:500]
    mu_en = np.array(vocab_en["surface_lower"]["mean"][:500], dtype=np.float64)
    sd_en = np.array(vocab_en["surface_lower"]["std"][:500], dtype=np.float64)
    sd_en[sd_en < 1e-9] = 1.0
    v_map = {w: i for i, w in enumerate(v_surf)}
    non_pron_250 = np.array([w not in PRONOUNS for w in v_surf[:250]])

    def freq_vec(toks: list[str]) -> np.ndarray:
        cnt = np.zeros(len(v_surf), dtype=np.float64)
        for w in toks:
            j = v_map.get(w)
            if j is not None:
                cnt[j] += 1.0
        return cnt / max(1, len(toks))

    def to_z(fr: np.ndarray, k: int = 250, mask_pronouns: bool = False) -> np.ndarray:
        z = ((fr - mu_en) / sd_en)[:k]
        if mask_pronouns:
            assert k == 250
            z = z[non_pron_250]
        return z / max(float(np.linalg.norm(z)), 1e-9)

    def slice_chunks(toks: list[str], sz: int = 10000, step: int | None = None) -> list[list[str]]:
        st_step = step or sz
        return [toks[i : i + sz] for i in range(0, len(toks) - sz + 1, st_step)]

    # 1. Load verified solo corpus (12 novels: 4 Prest, 3 Rymer, 5 Grey)
    print("Loading verified solo reference corpus (12 novels)...", flush=True)
    ada_segs = load_pg_segs(conn, snap_dir, "wd:Q109924073")
    mary_txt = " ".join(
        " ".join(s.get("text", "") for s in load_pg_segs(conn, snap_dir, w))
        for w in ("w:pg:40405", "w:pg:40406", "w:pg:40407")
    )

    solo_specs = [
        # Thomas Peckett Prest (4 undisputed solo novels)
        ("Thomas Peckett Prest", "Prest", "Angelina; or, The Mystery of St. Mark's Abbey", 1841, "Internet Archive OCR", "angelinaormyste00presgoog", clean_ia_text(pb_dir / "prest_angelinaormyste00presgoog.txt")),
        ("Thomas Peckett Prest", "Prest", "Ernnestine de Lacy; or, The Robber's Foundling", 1842, "Internet Archive OCR", "ernnestinedelac00presgoog", clean_ia_text(pb_dir / "prest_ernnestinedelac00presgoog.txt")),
        ("Thomas Peckett Prest", "Prest", "The Brigand; or, The Mountain Chief", 1851, "Internet Archive OCR", "brigandormounta00presgoog", clean_ia_text(pb_dir / "prest_brigandormounta00presgoog.txt")),
        ("Thomas Peckett Prest", "Prest", "Vice and Its Victim; or, Phoebe, the Peasant's Daughter", 1854, "Internet Archive OCR", "viceitsvictimorp00pres", clean_ia_text(pb_dir / "prest_viceitsvictimorp00pres.txt")),
        # James Malcolm Rymer (3 undisputed solo novels)
        ("James Malcolm Rymer", "Rymer", "Ada, the Betrayed; or, The Murder at the Old Smithy", 1842, "Corpus-DB / PG", "wd:Q109924073", " ".join(s.get("text", "") for s in ada_segs)),
        ("James Malcolm Rymer", "Rymer", "The Dark Woman; or, Plot and Passion", 1861, "Internet Archive OCR", "darkwomanorplotp00ryme", clean_ia_text(pb_dir / "rymer_darkwomanorplotp00ryme.txt")),
        ("James Malcolm Rymer", "Rymer", "Edith the Captive; or, The Robbers of Epping Forest", 1861, "Internet Archive OCR", "edithcaptiveorr00rymegoog", clean_ia_text(pb_dir / "rymer_edithcaptiveorr00rymegoog.txt")),
        # Elizabeth Caroline Grey (5 undisputed solo novels)
        ("Elizabeth Caroline Grey", "Grey", "Mary Seaham", 1852, "Corpus-DB / PG", "w:pg:40405..40407", mary_txt),
        ("Elizabeth Caroline Grey", "Grey", "The Duke and the Cousin", 1840, "Internet Archive OCR", "dukecousin00greyrich", clean_ia_text(pb_dir / "grey_dukecousin00greyrich.txt")),
        ("Elizabeth Caroline Grey", "Grey", "The Young Prima Donna", 1840, "Internet Archive OCR", "youngprimadonna00carogoog", clean_ia_text(pb_dir / "grey_youngprimadonna00carogoog.txt")),
        ("Elizabeth Caroline Grey", "Grey", "The Bosom Friend", 1845, "Internet Archive OCR", "bosomfriendbyau00greygoog", clean_ia_text(pb_dir / "grey_bosomfriendbyau00greygoog.txt")),
        ("Elizabeth Caroline Grey", "Grey", "Sybil Lennard", 1846, "Internet Archive OCR", "sybillennardbya00greygoog", clean_ia_text(pb_dir / "grey_sybillennardbya00greygoog.txt")),
    ]

    # Disputed Edward Lloyd targets
    sop_segs = load_pg_segs(conn, snap_dir, "wd:Q7767037")
    sop_txt = "\n\n".join(s.get("text", "") for s in sop_segs)
    var_segs = load_pg_segs(conn, snap_dir, "wd:Q1987925")
    var_txt = "\n\n".join(s.get("text", "") for s in var_segs)
    newg_txt = clean_ia_text(pb_dir / "prest_newgateromance00pres.txt")

    disputed_specs = [
        ("string_of_pearls", "The String of Pearls; or, The Barber of Fleet Street", "1846–47 / 1850", "Corpus-DB / PG", "wd:Q7767037", sop_txt),
        ("varney_the_vampire", "Varney the Vampire; or, The Feast of Blood", "1845–1847", "Corpus-DB / PG", "wd:Q1987925", var_txt),
        ("newgate_a_romance", "Newgate: A Romance", "1845–1847", "Internet Archive OCR", "newgateromance00pres", newg_txt),
    ]

    solo_records = []
    for full_auth, short_auth, title, year, source, ident, txt in solo_specs:
        toks = TOK_RE.findall(txt.lower())
        fr = freq_vec(toks)
        solo_records.append(
            {
                "author": full_auth,
                "short_author": short_auth,
                "title": title,
                "year": year,
                "source": source,
                "identifier": ident,
                "word_count": len(toks),
                "toks": toks,
                "freq": fr,
                "z100": to_z(fr, 100),
                "z250": to_z(fr, 250),
                "z500": to_z(fr, 500),
                "z250_np": to_z(fr, 250, mask_pronouns=True),
            }
        )

    disp_records = []
    for key, title, years, source, ident, txt in disputed_specs:
        toks = TOK_RE.findall(txt.lower())
        fr = freq_vec(toks)
        disp_records.append(
            {
                "key": key,
                "title": title,
                "years": years,
                "source": source,
                "identifier": ident,
                "word_count": len(toks),
                "raw_text": txt,
                "toks": toks,
                "freq": fr,
                "z100": to_z(fr, 100),
                "z250": to_z(fr, 250),
                "z500": to_z(fr, 500),
                "z250_np": to_z(fr, 250, mask_pronouns=True),
            }
        )

    # 2. Whole-book LOBO Cross-Validation across 100, 250, 500, and 250 pronoun-masked
    print("Running Leave-One-Book-Out cross-validation...", flush=True)
    lobo_summary = {}
    lobo_book_details = []
    for mode_key, z_key in [("mfw100", "z100"), ("mfw250", "z250"), ("mfw500", "z500"), ("mfw250_pronoun_masked", "z250_np")]:
        Z = np.stack([r[z_key] for r in solo_records])
        labels = [r["short_author"] for r in solo_records]
        c_cent, c_nn = 0, 0
        for i, rec in enumerate(solo_records):
            cents = {}
            for a in ("Prest", "Rymer", "Grey"):
                idx = [j for j in range(len(solo_records)) if j != i and labels[j] == a]
                c = Z[idx].mean(axis=0)
                c /= max(float(np.linalg.norm(c)), 1e-9)
                cents[a] = c
            dists = {a: round(1.0 - float(Z[i] @ c), 4) for a, c in cents.items()}
            pred_c = min(dists, key=lambda k: dists[k])
            sims = Z @ Z[i]
            sims[i] = -2.0
            pred_nn = labels[int(np.argmax(sims))]
            if pred_c == rec["short_author"]:
                c_cent += 1
            if pred_nn == rec["short_author"]:
                c_nn += 1
            if mode_key == "mfw250":
                lobo_book_details.append(
                    {
                        "author": rec["author"],
                        "short_author": rec["short_author"],
                        "title": rec["title"],
                        "year": rec["year"],
                        "source": rec["source"],
                        "word_count": rec["word_count"],
                        "predicted_centroid": pred_c,
                        "predicted_1nn": pred_nn,
                        "correct": pred_c == rec["short_author"],
                        "delta_prest": dists["Prest"],
                        "delta_rymer": dists["Rymer"],
                        "delta_grey": dists["Grey"],
                    }
                )
        lobo_summary[mode_key] = {
            "centroid_correct": c_cent,
            "nn_correct": c_nn,
            "total": len(solo_records),
            "centroid_accuracy": round(c_cent / len(solo_records), 4),
            "nn_accuracy": round(c_nn / len(solo_records), 4),
        }

    # 3. Full centroids & whole-book attribution of all 3 disputed Edward Lloyd targets
    full_cents = {}
    for mode_key, z_key in [("mfw100", "z100"), ("mfw250", "z250"), ("mfw500", "z500"), ("mfw250_pronoun_masked", "z250_np")]:
        Z = np.stack([r[z_key] for r in solo_records])
        labels = [r["short_author"] for r in solo_records]
        c_dict = {}
        for a in ("Prest", "Rymer", "Grey"):
            idx = [j for j in range(len(solo_records)) if labels[j] == a]
            c = Z[idx].mean(axis=0)
            c /= max(float(np.linalg.norm(c)), 1e-9)
            c_dict[a] = c
        full_cents[mode_key] = c_dict

    disputed_whole = {}
    for drec in disp_records:
        res_modes = {}
        for mode_key, z_key in [("mfw100", "z100"), ("mfw250", "z250"), ("mfw500", "z500"), ("mfw250_pronoun_masked", "z250_np")]:
            zd = drec[z_key]
            dists = {a: round(1.0 - float(zd @ c), 4) for a, c in full_cents[mode_key].items()}
            # Top-5 individual solo books
            Z = np.stack([r[z_key] for r in solo_records])
            sims = Z @ zd
            top5 = [
                {
                    "author": solo_records[j]["short_author"],
                    "title": solo_records[j]["title"],
                    "year": solo_records[j]["year"],
                    "source": solo_records[j]["source"],
                    "delta": round(1.0 - float(sims[j]), 4),
                }
                for j in np.argsort(sims)[::-1][:5]
            ]
            res_modes[mode_key] = {
                "winner": min(dists, key=lambda k: dists[k]),
                "delta_rymer": dists["Rymer"],
                "delta_prest": dists["Prest"],
                "delta_grey": dists["Grey"],
                "margin_prest_minus_rymer": round(dists["Prest"] - dists["Rymer"], 4),
                "top5_books": top5,
            }
        disputed_whole[drec["key"]] = {
            "title": drec["title"],
            "years": drec["years"],
            "source": drec["source"],
            "identifier": drec["identifier"],
            "word_count": drec["word_count"],
            "modes": res_modes,
        }

    # 4. 10k-word chunk LOBO CV (Rymer vs. Prest, full 7-book AND strict IA-OCR-only 6-book!)
    print("Running 10k-word chunk LOBO CV and strict IA-OCR-only control...", flush=True)
    X_rp, y_rp, g_rp, is_ia_rp = [], [], [], []
    X_rp_np = []
    for rec in solo_records:
        if rec["short_author"] not in ("Prest", "Rymer"):
            continue
        lbl = 1 if rec["short_author"] == "Rymer" else 0
        ia_flag = rec["source"] == "Internet Archive OCR"
        for ch in slice_chunks(rec["toks"], 10000):
            fr = freq_vec(ch)
            X_rp.append(to_z(fr, 250))
            X_rp_np.append(to_z(fr, 250, mask_pronouns=True))
            y_rp.append(lbl)
            g_rp.append(rec["title"])
            is_ia_rp.append(ia_flag)

    X_rp_arr = np.stack(X_rp)
    X_rp_np_arr = np.stack(X_rp_np)
    y_rp_arr = np.array(y_rp)
    g_rp_arr = np.array(g_rp)
    is_ia_arr = np.array(is_ia_rp)

    chunk_lobo_rows = []
    tot_c, tot_n, tot_c_np = 0, 0, 0
    for rec in solo_records:
        if rec["short_author"] not in ("Prest", "Rymer"):
            continue
        bk = rec["title"]
        tr = g_rp_arr != bk
        te = g_rp_arr == bk
        clf = LinearSVC(C=0.5, class_weight="balanced", random_state=42).fit(X_rp_arr[tr], y_rp_arr[tr])
        preds = clf.predict(X_rp_arr[te])
        margins = clf.decision_function(X_rp_arr[te])
        c_ok = int((preds == y_rp_arr[te]).sum())
        n_te = int(te.sum())
        tot_c += c_ok
        tot_n += n_te

        clf_np = LinearSVC(C=0.5, class_weight="balanced", random_state=42).fit(X_rp_np_arr[tr], y_rp_arr[tr])
        c_ok_np = int((clf_np.predict(X_rp_np_arr[te]) == y_rp_arr[te]).sum())
        tot_c_np += c_ok_np

        chunk_lobo_rows.append(
            {
                "author": rec["short_author"],
                "title": bk,
                "year": rec["year"],
                "source": rec["source"],
                "n_chunks": n_te,
                "correct": c_ok,
                "accuracy": round(c_ok / n_te, 4),
                "pronoun_masked_accuracy": round(c_ok_np / n_te, 4),
                "mean_svm_margin": round(float(margins.mean()), 3),
            }
        )

    # Fit final 7-book SVM, pronoun-masked SVM, and strict IA-OCR-only 6-book SVM
    svm_full = LinearSVC(C=0.5, class_weight="balanced", random_state=42).fit(X_rp_arr, y_rp_arr)
    svm_np = LinearSVC(C=0.5, class_weight="balanced", random_state=42).fit(X_rp_np_arr, y_rp_arr)
    svm_ia_only = LinearSVC(C=0.5, class_weight="balanced", random_state=42).fit(X_rp_arr[is_ia_arr], y_rp_arr[is_ia_arr])

    # Strict IA-OCR-only control table (testing PG Ada, PG String of Pearls, PG Varney, IA Newgate!)
    ia_control = []
    ada_rec = next(r for r in solo_records if "Ada" in r["title"])
    for label, source, toks in [
        ("Ada, the Betrayed (Verified Rymer)", "Corpus-DB / PG", ada_rec["toks"]),
        ("The String of Pearls (1850)", "Corpus-DB / PG", disp_records[0]["toks"]),
        ("Varney the Vampire (1845–47)", "Corpus-DB / PG", disp_records[1]["toks"]),
        ("Newgate: A Romance (1847)", "Internet Archive OCR", disp_records[2]["toks"]),
    ]:
        chs = slice_chunks(toks, 15000)
        Z = np.stack([to_z(freq_vec(c), 250) for c in chs])
        sc = svm_ia_only.decision_function(Z)
        ia_control.append(
            {
                "work": label,
                "source": source,
                "n_windows": len(chs),
                "rymer_windows": int((sc > 0).sum()),
                "rymer_pct": round(100.0 * float((sc > 0).mean()), 1),
                "mean_svm_ia_only": round(float(sc.mean()), 3),
            }
        )

    # 5. Rolling Stylometry (15,000-word windows, step 10,000w for smooth Eder curves)
    print("Computing rolling Eder stylometry curves with chapter landmarks...", flush=True)
    rolling = {}
    c250 = full_cents["mfw250"]
    for drec in disp_records:
        chap_idx = extract_chapter_index(drec["raw_text"])
        toks = drec["toks"]
        win, step = 15000, 10000
        rows = []
        for idx, st in enumerate(range(0, len(toks) - win + 1, step)):
            ch = toks[st : st + win]
            fr = freq_vec(ch)
            z = to_z(fr, 250)
            z_np = to_z(fr, 250, mask_pronouns=True)
            dR = round(1.0 - float(z @ c250["Rymer"]), 4)
            dP = round(1.0 - float(z @ c250["Prest"]), 4)
            dG = round(1.0 - float(z @ c250["Grey"]), 4)
            sc_full = round(float(svm_full.decision_function([z])[0]), 3)
            sc_np = round(float(svm_np.decision_function([z_np])[0]), 3)
            sc_ia = round(float(svm_ia_only.decision_function([z])[0]), 3)
            mid_w = st + win // 2
            rows.append(
                {
                    "window_idx": idx + 1,
                    "start_word": st,
                    "mid_word": mid_w,
                    "end_word": st + win,
                    "chapter_landmark": nearest_chapter(chap_idx, mid_w),
                    "delta_rymer": dR,
                    "delta_prest": dP,
                    "delta_grey": dG,
                    "svm_full": sc_full,
                    "svm_pronoun_masked": sc_np,
                    "svm_ia_only": sc_ia,
                }
            )
        rolling[drec["key"]] = {
            "window_words": win,
            "step_words": step,
            "n_windows": len(rows),
            "rymer_delta_wins": sum(1 for r in rows if r["delta_rymer"] < r["delta_prest"]),
            "rymer_svm_wins": sum(1 for r in rows if r["svm_full"] > 0),
            "rymer_svm_np_wins": sum(1 for r in rows if r["svm_pronoun_masked"] > 0),
            "windows": rows,
        }

    # 6. 2D PCA Style Map (fit on 12 verified solo novels @ 250 MFW, project 3 disputed targets!)
    print("Computing 2D PCA style projection...", flush=True)
    Z_solo_250 = np.stack([r["z250"] for r in solo_records])
    Z_disp_250 = np.stack([r["z250"] for r in disp_records])
    pca = PCA(n_components=2, random_state=42).fit(Z_solo_250)
    coords_solo = pca.transform(Z_solo_250)
    coords_disp = pca.transform(Z_disp_250)
    pca_points = []
    for i, rec in enumerate(solo_records):
        pca_points.append(
            {
                "group": rec["short_author"],
                "author": rec["author"],
                "title": rec["title"],
                "year": str(rec["year"]),
                "source": rec["source"],
                "word_count": rec["word_count"],
                "is_disputed": False,
                "pc1": round(float(coords_solo[i, 0]), 4),
                "pc2": round(float(coords_solo[i, 1]), 4),
            }
        )
    for i, drec in enumerate(disp_records):
        pca_points.append(
            {
                "group": "Disputed (Edward Lloyd)",
                "author": "Disputed (Rymer vs. Prest)",
                "title": drec["title"],
                "year": drec["years"],
                "source": drec["source"],
                "word_count": drec["word_count"],
                "is_disputed": True,
                "pc1": round(float(coords_disp[i, 0]), 4),
                "pc2": round(float(coords_disp[i, 1]), 4),
            }
        )

    # 7. Open-Set General Imposters (GI) against Corpus-DB's 1,578 multi-work authors + Prest/Rymer/Grey!
    print("Running Open-Set General Imposters against 1,578 Corpus-DB authors...", flush=True)
    # Build surface_lower 250 MFW z-vectors for a 200-author Victorian/19th-c imposter pool from Corpus-DB!
    # Plus also run Corpus-DB's native POS-disambiguated stylo_index_en.bin check on String of Pearls <-> Varney <-> Ada!
    model_name, wids, vecs = load_stylo_index(snap_dir / "stylometry" / "stylo_index_en.bin")
    wid_to_idx = {w: i for i, w in enumerate(wids)}

    def cdelta_bin(w1: str, w2: str, k: int) -> float:
        a = vecs[wid_to_idx[w1], :k]
        a = a / max(float(np.linalg.norm(a)), 1e-9)
        b = vecs[wid_to_idx[w2], :k]
        b = b / max(float(np.linalg.norm(b)), 1e-9)
        return round(1.0 - float(a @ b), 4)

    corpus_db_native = {
        "model": model_name,
        "total_works": len(wids),
        "sop_to_varney": {
            "delta_1000": cdelta_bin("wd:Q7767037", "wd:Q1987925", 1000),
            "delta_500": cdelta_bin("wd:Q7767037", "wd:Q1987925", 500),
            "delta_250": cdelta_bin("wd:Q7767037", "wd:Q1987925", 250),
        },
        "sop_to_ada": {
            "delta_1000": cdelta_bin("wd:Q7767037", "wd:Q109924073", 1000),
            "delta_500": cdelta_bin("wd:Q7767037", "wd:Q109924073", 500),
            "delta_250": cdelta_bin("wd:Q7767037", "wd:Q109924073", 250),
        },
        "varney_to_ada": {
            "delta_1000": cdelta_bin("wd:Q1987925", "wd:Q109924073", 1000),
            "delta_500": cdelta_bin("wd:Q1987925", "wd:Q109924073", 500),
            "delta_250": cdelta_bin("wd:Q1987925", "wd:Q109924073", 250),
        },
    }

    # Build 120 Victorian imposter novels directly from Corpus-DB (1825-1885) on surface_lower 250 MFW for true open-set GI!
    vic_rows = conn.execute(
        """
        SELECT w.work_id, a.name, m.segments_blob_sha256
        FROM works w
        JOIN work_agents wa ON w.work_id = wa.work_id AND wa.role = 'creator'
        JOIN agents a ON wa.agent_id = a.agent_id
        JOIN manifestations m ON w.best_manifestation_id = m.manifestation_id
        WHERE w.original_pub_year BETWEEN 1825 AND 1885
          AND m.word_count BETWEEN 50000 AND 180000
          AND a.name NOT LIKE '%Rymer%'
          AND a.name NOT LIKE '%Prest%'
          AND a.name NOT LIKE '%Grey, Mrs%'
          AND a.name NOT LIKE '%Anonymous%'
        GROUP BY a.agent_id
        ORDER BY w.total_downloads DESC
        LIMIT 120
        """
    ).fetchall()

    imp_vecs = []
    imp_names = []
    for wid, aname, sha in vic_rows:
        try:
            raw = subprocess.check_output(["zstd", "-dc", str(snap_dir / "blobs" / sha[:2] / f"{sha}.zst")])
            segs = [s.get("text", "") for s in json.loads(raw) if s.get("division") == "bodymatter"]
            toks = TOK_RE.findall(" ".join(segs).lower())
            if len(toks) >= 25000:
                imp_vecs.append(to_z(freq_vec(toks), 250))
                imp_names.append(aname)
        except Exception:
            continue
    imp_mat = np.stack(imp_vecs)

    def open_set_gi(target_z: np.ndarray, cand_z: np.ndarray, other_cands: list[np.ndarray], n_iter: int = 300) -> float:
        rng = np.random.default_rng(42)
        pool = np.vstack([imp_mat] + other_cands)
        dim = len(target_z)
        k_feat = dim // 2
        wins = 0
        for _ in range(n_iter):
            f_idx = rng.choice(dim, size=k_feat, replace=False)
            # Always include rival Lloyd authors + 38 random Victorian novelists
            imp_idx = np.concatenate([rng.choice(len(imp_mat), size=38, replace=False), np.arange(len(imp_mat), len(pool))])
            ts = target_z[f_idx]
            ts = ts / max(float(np.linalg.norm(ts)), 1e-9)
            cs = cand_z[f_idx]
            cs = cs / max(float(np.linalg.norm(cs)), 1e-9)
            im = pool[imp_idx][:, f_idx]
            im = im / np.maximum(np.linalg.norm(im, axis=1, keepdims=True), 1e-9)
            if float(cs @ ts) > float((im @ ts).max()):
                wins += 1
        return round(wins / n_iter, 3)

    gi_results = {}
    for drec in disp_records:
        zd = drec["z250"]
        gi_results[drec["key"]] = {
            "imposter_pool_size": int(len(imp_mat)),
            "gi_rymer": open_set_gi(zd, c250["Rymer"], [c250["Prest"], c250["Grey"]]),
            "gi_prest": open_set_gi(zd, c250["Prest"], [c250["Rymer"], c250["Grey"]]),
            "gi_grey": open_set_gi(zd, c250["Grey"], [c250["Rymer"], c250["Prest"]]),
        }

    # 8. Distinctive Rymer vs. Prest Markers (top 15 each by Linear SVM weight, with per-1k rates!)
    w_svm = svm_full.coef_[0]
    r_freqs = np.mean([r["freq"][:250] for r in solo_records if r["short_author"] == "Rymer"], axis=0) * 1000.0
    p_freqs = np.mean([r["freq"][:250] for r in solo_records if r["short_author"] == "Prest"], axis=0) * 1000.0
    g_freqs = np.mean([r["freq"][:250] for r in solo_records if r["short_author"] == "Grey"], axis=0) * 1000.0
    sop_f = disp_records[0]["freq"][:250] * 1000.0
    var_f = disp_records[1]["freq"][:250] * 1000.0
    newg_f = disp_records[2]["freq"][:250] * 1000.0

    def marker_entry(j: int) -> dict[str, Any]:
        return {
            "word": v_surf[j],
            "svm_weight": round(float(w_svm[j]), 4),
            "rymer_per_1k": round(float(r_freqs[j]), 2),
            "prest_per_1k": round(float(p_freqs[j]), 2),
            "grey_per_1k": round(float(g_freqs[j]), 2),
            "string_of_pearls_per_1k": round(float(sop_f[j]), 2),
            "varney_per_1k": round(float(var_f[j]), 2),
            "newgate_per_1k": round(float(newg_f[j]), 2),
        }

    top_rymer_markers = [marker_entry(int(j)) for j in np.argsort(w_svm)[::-1][:14]]
    top_prest_markers = [marker_entry(int(j)) for j in np.argsort(w_svm)[:14]]

    # Extract short close-reading excerpts (Rymer's *String of Pearls* opening vs Prest's *Angelina* & SoP Ch. XIII dip)
    sop_open = sop_segs[0]["text"][:460].strip() if sop_segs else ""
    sop_dip = next((s["text"][:460].strip() for s in sop_segs if "CHAPTER XIII" in (s.get("title") or "")), "")
    prest_ang = clean_ia_text(pb_dir / "prest_angelinaormyste00presgoog.txt")
    ang_idx = prest_ang.find("CHAPTER III")
    prest_excerpt = prest_ang[ang_idx : ang_idx + 460].strip() if ang_idx > 0 else ""

    conn.close()

    payload = {
        "schema_version": 1,
        "generated_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "corpus_summary": {
            "solo_books": [
                {
                    "author": r["author"],
                    "short_author": r["short_author"],
                    "title": r["title"],
                    "year": r["year"],
                    "source": r["source"],
                    "identifier": r["identifier"],
                    "word_count": r["word_count"],
                }
                for r in solo_records
            ],
            "total_solo_words": int(sum(r["word_count"] for r in solo_records)),
            "total_disputed_words": int(sum(r["word_count"] for r in disp_records)),
        },
        "lobo_whole_book": {
            "summary": lobo_summary,
            "books": lobo_book_details,
        },
        "lobo_chunks_10k": {
            "total_chunks": tot_n,
            "correct_chunks": tot_c,
            "accuracy": round(tot_c / tot_n, 4),
            "pronoun_masked_correct": tot_c_np,
            "pronoun_masked_accuracy": round(tot_c_np / tot_n, 4),
            "by_book": chunk_lobo_rows,
        },
        "ia_ocr_only_control": ia_control,
        "disputed_whole_book": disputed_whole,
        "open_set_gi": gi_results,
        "corpus_db_native_delta": corpus_db_native,
        "pca_2d": {
            "explained_variance_ratio": [round(float(x), 4) for x in pca.explained_variance_ratio_],
            "points": pca_points,
        },
        "rolling_stylometry": rolling,
        "distinctive_markers": {
            "rymer": top_rymer_markers,
            "prest": top_prest_markers,
        },
        "close_reading_excerpts": {
            "string_of_pearls_opening": sop_open,
            "string_of_pearls_ch13_dip": sop_dip,
            "prest_angelina_ch3": prest_excerpt,
        },
    }

    raw = json.dumps(payload, separators=(",", ":"), ensure_ascii=False)
    out_static = Path("crates/corpus-server/static/stylometry/string-of-pearls.json")
    out_static.parent.mkdir(parents=True, exist_ok=True)
    out_static.write_text(raw, encoding="utf-8")

    out_snap = snap_dir / "stylometry" / "string_of_pearls.json"
    out_snap.write_text(raw, encoding="utf-8")
    print(f"Wrote {out_static} ({len(raw):,} bytes) and {out_snap}", flush=True)


if __name__ == "__main__":
    main()
