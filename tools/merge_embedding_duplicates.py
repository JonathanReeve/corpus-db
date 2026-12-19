#!/usr/bin/env python3
"""Safely merge high-confidence duplicate Works discovered by `audit_embedding_duplicates.py`.

Strict multi-signal safety guardrails (designed for near-100% precision):
  Tier A (EXACT_TEXT_DUP):
    - `cos_sim >= 0.985` AND `minhash_jaccard >= 0.75`
    - Same language (or one side untitled/empty), word-count ratio >= 0.85
    - Rejects upstream PG catalog collisions where two completely unrelated books accidentally
      share identical PG body text (requires author surname match OR title token Jaccard >= 0.35
      OR one title is "No title"/empty).
  Tier B (HIGH_TEXT_OVERLAP — revised/re-proofread editions of the same work):
    - `cos_sim >= 0.985` AND `minhash_jaccard >= 0.45`
    - Same language, word-count ratio >= 0.75
    - Title token Jaccard >= 0.55 AND (same author surname OR one author is missing/Anonymous)
    - Not a multi-volume sibling (Vol. 1 vs Vol. 2 rejected).
  Tier C (CROSS_LANG_TRANSLATION — verified translations of canonical Wikidata Works):
    - `cos_sim >= 0.970`, one side is a canonical `wd:Q...` work, the other is a `w:pg:...` work
    - Author surnames match (or canonical work is anonymous like *One Thousand and One Nights*
      with strong title match like "arabian nights" / "aeneid" / "iliad" / "odyssey" / "don quixote")
    - Word-count ratio >= 0.45 (excludes tiny 5k-word abridgments/excerpts of 400k-word classics)
    - Excludes retellings/adaptations ("retold", "story of", "tales from", "wit and wisdom", "selections").

Canonical winner selection when merging Work B into Work A:
  1. Prefer `wd:Q...` canonical Wikidata Work over `w:pg:...`
  2. Else prefer higher `best_quality_rank` (e.g., `gold_tei`)
  3. Else prefer work with `original_pub_year` present
  4. Else prefer higher `total_downloads` / lower numeric ID.

Preserves ALL manifestations, expressions, agents, and subjects under the surviving canonical Work
via `UPDATE manifestations/expressions/work_agents/work_subjects` and logs every merge to NDJSON.
"""

from __future__ import annotations

import argparse
import json
import re
import sqlite3
import unicodedata
from collections import Counter, defaultdict
from pathlib import Path
from typing import Any

VOL_RE = re.compile(r"\b(?:vol(?:ume)?\.?\s*[ivx\d]+|part\s*[ivx\d]+|book\s*[ivx\d]+|tome\s*[ivx\d]+)\b", re.I)
ADAPTATION_RE = re.compile(
    r"\b(?:wit and wisdom|retold|story of|stories from|tales from|selections|abridged|companion|guide to|commentary|notes on|essay on)\b",
    re.I,
)
CLASSIC_TITLE_ALIASES: dict[str, tuple[str, ...]] = {
    "wd:Q60220": ("aeneid", "æneid", "eneid", "aeneids", "æneids"),
    "wd:Q8258": ("arabian nights", "thousand and one nights", "1001 nights"),
    "wd:Q480": ("don quixote", "don quijote"),
    "wd:Q8275": ("iliad", "iliade"),
    "wd:Q35160": ("odyssey", "odyssee"),
    "wd:Q40185": ("divine comedy", "inferno", "purgatorio", "paradiso"),
}


def norm_text(s: str) -> str:
    s = unicodedata.normalize("NFKD", s or "")
    s = "".join(ch for ch in s if not unicodedata.combining(ch)).lower()
    s = s.replace("æ", "ae").replace("œ", "oe")
    s = re.sub(r"[^a-z0-9\s]+", " ", s)
    return re.sub(r"\s+", " ", s).strip()


def surname(name: str) -> str:
    if not name:
        return ""
    low = name.strip().lower()
    if low in ("anonymous", "various", "unknown"):
        return ""
    if "," in name:
        return norm_text(name.split(",", 1)[0])
    toks = norm_text(name).split()
    return toks[-1] if toks else ""


def token_jaccard(a: str, b: str) -> float:
    sa = set(norm_text(a).split())
    sb = set(norm_text(b).split())
    if not sa or not sb:
        return 0.0
    return len(sa & sb) / len(sa | sb)


def is_vol_sibling(ta: str, tb: str) -> bool:
    va = [norm_text(x) for x in VOL_RE.findall(ta)]
    vb = [norm_text(x) for x in VOL_RE.findall(tb)]
    if (va or vb) and va != vb:
        return True
    return False


def qualify_merge(rec: dict[str, Any]) -> tuple[str | None, str]:
    cos = float(rec["cos_sim"])
    mh = rec.get("minhash_jaccard")
    a, b = rec["work_a"], rec["work_b"]
    ta, tb = a.get("title") or "", b.get("title") or ""
    wa, wb = int(a.get("word_count") or 0), int(b.get("word_count") or 0)
    ratio = min(wa, wb) / max(1, max(wa, wb))
    sa, sb = surname(a.get("author") or ""), surname(b.get("author") or "")
    same_auth = bool(sa and sb and sa == sb)
    one_missing_auth = (not sa) or (not sb)
    tj = token_jaccard(ta, tb)
    la, lb = (a.get("lang") or "").lower(), (b.get("lang") or "").lower()
    untitled = norm_text(ta) in ("", "no title") or norm_text(tb) in ("", "no title")

    # Never merge two distinct canonical Wikidata QIDs automatically (they represent distinct Wikidata works)
    if a["work_id"].startswith("wd:") and b["work_id"].startswith("wd:"):
        return None, "both_wikidata_qids"

    if is_vol_sibling(ta, tb):
        return None, "volume_sibling"

    # Tier A: Exact text duplicate (cos >= 0.985, MinHash >= 0.75, wc ratio >= 0.85)
    if mh is not None and cos >= 0.985 and mh >= 0.75 and ratio >= 0.85:
        if same_auth or tj >= 0.35 or untitled:
            if la == lb or untitled:
                return "TIER_A_EXACT_DUP", f"cos={cos:.4f},mh={mh:.2f},ratio={ratio:.2f},tj={tj:.2f}"
        return None, "pg_body_collision_diff_books"

    # Tier B: High text overlap revised/re-proofread edition (cos >= 0.985, MinHash >= 0.45, wc ratio >= 0.75)
    if mh is not None and cos >= 0.985 and mh >= 0.45 and ratio >= 0.75 and la == lb:
        if tj >= 0.55 and (same_auth or one_missing_auth):
            return "TIER_B_REVISED_EDITION", f"cos={cos:.4f},mh={mh:.2f},ratio={ratio:.2f},tj={tj:.2f}"

    # Tier C: Verified cross-language translation linked to a canonical wd:Q work
    if cos >= 0.970 and la and lb and la != lb and ratio >= 0.45:
        if a["work_id"].startswith("wd:") ^ b["work_id"].startswith("wd:"):
            wd_side, pg_side = (a, b) if a["work_id"].startswith("wd:") else (b, a)
            pg_t = pg_side.get("title") or ""
            if ADAPTATION_RE.search(pg_t):
                return None, "adaptation_or_selection"
            aliases = CLASSIC_TITLE_ALIASES.get(wd_side["work_id"], ())
            pg_norm = norm_text(pg_t)
            alias_hit = any(norm_text(al) in pg_norm for al in aliases)
            if (same_auth and (tj >= 0.35 or alias_hit)) or alias_hit:
                return "TIER_C_CROSS_LANG_TRANSLATION", f"cos={cos:.4f},ratio={ratio:.2f},alias={alias_hit}"

    return None, "below_guardrail"


class UnionFind:
    def __init__(self) -> None:
        self.parent: dict[str, str] = {}

    def find(self, x: str) -> str:
        while self.parent.get(x, x) != x:
            self.parent[x] = self.parent.get(self.parent[x], self.parent[x])
            x = self.parent[x]
        return x

    def union(self, a: str, b: str) -> None:
        ra, rb = self.find(a), self.find(b)
        if ra != rb:
            self.parent[rb] = ra


def choose_winner(con: sqlite3.Connection, wids: list[str]) -> str:
    ph = ",".join("?" for _ in wids)
    rows = con.execute(
        f"""
        SELECT work_id, original_pub_year, best_quality_rank, total_downloads,
               CASE WHEN title IS NULL OR LOWER(TRIM(title)) = 'no title' THEN 0 ELSE 1 END AS has_title
        FROM works WHERE work_id IN ({ph})
        """,
        wids,
    ).fetchall()
    # Sort descending by preference: wd:Q > has_title > quality_rank > has_pub_year > downloads > work_id asc
    rows.sort(
        key=lambda r: (
            1 if r[0].startswith("wd:") else 0,
            r[4],
            r[2] or 0,
            1 if r[1] is not None else 0,
            r[3] or 0,
            -len(r[0]),
        ),
        reverse=True,
    )
    return rows[0][0]


def merge_work_into(con: sqlite3.Connection, loser: str, winner: str) -> None:
    """Re-home all manifestations, expressions, agents, and subjects from `loser` into `winner`."""
    con.execute("UPDATE manifestations SET work_id = ? WHERE work_id = ?", (winner, loser))
    con.execute("UPDATE expressions SET work_id = ? WHERE work_id = ?", (winner, loser))
    con.execute(
        "INSERT OR IGNORE INTO work_agents (work_id, agent_id, role) SELECT ?, agent_id, role FROM work_agents WHERE work_id = ?",
        (winner, loser),
    )
    con.execute("DELETE FROM work_agents WHERE work_id = ?", (loser,))
    con.execute(
        "INSERT OR IGNORE INTO work_subjects (work_id, scheme, value) SELECT ?, scheme, value FROM work_subjects WHERE work_id = ?",
        (winner, loser),
    )
    con.execute("DELETE FROM work_subjects WHERE work_id = ?", (loser,))

    # Preserve metadata fields on winner if missing
    w_row = con.execute(
        "SELECT original_pub_year, openlibrary_key, viaf_id, description, total_downloads FROM works WHERE work_id = ?",
        (winner,),
    ).fetchone()
    l_row = con.execute(
        "SELECT original_pub_year, openlibrary_key, viaf_id, description, total_downloads FROM works WHERE work_id = ?",
        (loser,),
    ).fetchone()
    if w_row and l_row:
        pub_yr = w_row[0] if w_row[0] is not None else l_row[0]
        ol_key = w_row[1] or l_row[1]
        viaf = w_row[2] or l_row[2]
        desc = w_row[3] or l_row[3]
        dl = int(w_row[4] or 0) + int(l_row[4] or 0)
        best = con.execute(
            """
            SELECT manifestation_id, quality_rank FROM manifestations
            WHERE work_id = ?
            ORDER BY quality_rank DESC, word_count DESC
            LIMIT 1
            """,
            (winner,),
        ).fetchone()
        best_mid = best[0] if best else None
        best_rank = int(best[1]) if best else 0
        con.execute(
            """
            UPDATE works
            SET original_pub_year = ?, openlibrary_key = ?, viaf_id = ?, description = ?,
                total_downloads = ?, best_manifestation_id = ?, best_quality_rank = ?
            WHERE work_id = ?
            """,
            (pub_yr, ol_key, viaf, desc, dl, best_mid, best_rank, winner),
        )
    con.execute("DELETE FROM works WHERE work_id = ?", (loser,))


def main() -> None:
    ap = argparse.ArgumentParser(description="Merge verified high-confidence embedding+MinHash duplicate Works")
    ap.add_argument("--audit", type=Path, default=Path("corpora/enrichment/embedding-duplicates-audit.ndjson"))
    ap.add_argument("--db", type=Path, required=True)
    ap.add_argument("--out", type=Path, default=Path("corpora/enrichment/embedding-merges-v1.ndjson"))
    ap.add_argument("--apply", action="store_true")
    args = ap.parse_args()

    con = sqlite3.connect(str(args.db))
    existing = {r[0] for r in con.execute("SELECT work_id FROM works").fetchall()}

    tier_counts = Counter()
    reject_counts = Counter()
    accepted_edges: list[dict[str, Any]] = []
    uf = UnionFind()

    with args.audit.open("r", encoding="utf-8") as fh:
        for line in fh:
            if not line.strip():
                continue
            rec = json.loads(line)
            wa, wb = rec["work_a"]["work_id"], rec["work_b"]["work_id"]
            if wa not in existing or wb not in existing or wa == wb:
                continue
            tier, reason = qualify_merge(rec)
            if tier is None:
                reject_counts[reason] += 1
                continue
            tier_counts[tier] += 1
            uf.union(wa, wb)
            accepted_edges.append({"tier": tier, "reason": reason, **rec})

    # Group connected components, ensuring no component merges two distinct wd:Q works transitively
    comps: dict[str, set[str]] = defaultdict(set)
    for e in accepted_edges:
        wa, wb = e["work_a"]["work_id"], e["work_b"]["work_id"]
        comps[uf.find(wa)].add(wa)
        comps[uf.find(wb)].add(wb)

    merges: list[dict[str, Any]] = []
    skipped_multi_wd = 0
    for root, members in sorted(comps.items()):
        wd_members = [m for m in members if m.startswith("wd:")]
        if len(wd_members) > 1:
            skipped_multi_wd += 1
            continue
        winner = choose_winner(con, sorted(members))
        losers = sorted(m for m in members if m != winner)
        # Find supporting edge tiers
        member_edges = [
            e for e in accepted_edges if e["work_a"]["work_id"] in members and e["work_b"]["work_id"] in members
        ]
        tiers = sorted({e["tier"] for e in member_edges})
        max_cos = max(e["cos_sim"] for e in member_edges)
        max_mh = max((e["minhash_jaccard"] or 0.0) for e in member_edges)
        w_title = con.execute("SELECT title FROM works WHERE work_id = ?", (winner,)).fetchone()[0]
        for loser in losers:
            l_title = con.execute("SELECT title FROM works WHERE work_id = ?", (loser,)).fetchone()[0]
            merges.append(
                {
                    "winner": winner,
                    "winner_title": w_title,
                    "loser": loser,
                    "loser_title": l_title,
                    "tiers": tiers,
                    "max_cos_sim": max_cos,
                    "max_minhash_jaccard": max_mh,
                }
            )

    print(f"Qualified edges: {len(accepted_edges):,d} ({dict(tier_counts)})")
    print(f"Rejected pairs:  {dict(reject_counts)} | skipped transitive multi-QID clusters: {skipped_multi_wd}")
    print(f"Planned safe Work merges: {len(merges):,d} loser Works -> {len(comps) - skipped_multi_wd:,d} canonical Works")
    for m in merges[:25]:
        print(
            f"  [{','.join(m['tiers'])}] cos={m['max_cos_sim']:.4f} mh={m['max_minhash_jaccard']:.2f} | "
            f"{m['loser']} \"{m['loser_title'][:32]}\" -> {m['winner']} \"{m['winner_title'][:32]}\""
        )

    args.out.parent.mkdir(parents=True, exist_ok=True)
    with args.out.open("w", encoding="utf-8") as fh:
        for m in merges:
            fh.write(json.dumps(m, ensure_ascii=False) + "\n")
    print(f"Wrote merge manifest to {args.out}")

    if args.apply and merges:
        with con:
            for m in merges:
                merge_work_into(con, m["loser"], m["winner"])
        # Quick integrity verify
        qc = con.execute("PRAGMA quick_check").fetchone()[0]
        print(f"Applied {len(merges):,d} Work merges to {args.db} (PRAGMA quick_check = {qc})")
    con.close()


if __name__ == "__main__":
    main()
