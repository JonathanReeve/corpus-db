#!/usr/bin/env python3
"""Apply audited canonical work merges, Wikidata QIDs, and original publication years
for the Harvard Classics and Shakespeare featured subcorpora.

Idempotent: safe to re-run against both `meta.sqlite` and `index.sqlite`.
"""

import argparse
import sqlite3
import sys


# Merge/promote rules: (source_work_ids, target_work_id, wikidata_qid, title, original_pub_year)
# If target_work_id already exists, source_work_ids are merged into it.
# If target_work_id does not exist yet, the first present source is promoted to target_work_id
# and remaining sources are merged into it.
MERGE_RULES = [
    # --- Harvard Classics §3A merges ---
    (["w:pg:1004", "wd:Q16385607"], "wd:Q40185", "Q40185", "The Divine Comedy", 1320),
    (["w:pg:18466"], "wd:Q60220", "Q60220", "Aeneid", -19),
    (["w:pg:18201"], "wd:Q189811", "Q189811", "David Copperfield", 1850),
    (["w:pg:20916"], "wd:Q8258", "Q8258", "One Thousand and One Nights", None),
    (
        ["w:pg:2800", "w:pg:3434", "w:pg:7440", "w:pg:16955", "w:pg:19786"],
        "wd:Q428",
        "Q428",
        "Qur'an",
        631,
    ),
    (
        ["w:pg:779", "w:pg:811"],
        "wd:Q50919",
        "Q50919",
        "The Tragical History of Doctor Faustus",
        1604,
    ),
    (["w:pg:2782", "w:pg:6788"], "wd:Q937281", "Q937281", "William Tell", 1804),
    (
        ["w:pg:2811", "w:pg:3234"],
        "wd:Q2099521",
        "Q2099521",
        "Epistulae by Pliny the Younger",
        100,
    ),
    (["wd:Q13221881"], "wd:Q29478", "Q29478", "Faust", 1808),
    # --- Harvard Classics §3B verified QIDs & dates ---
    (["w:pg:3296"], "wd:Q372941", "Q372941", "Confessions", 397),
    (["w:pg:4081"], "wd:Q647411", "Q647411", "The Alchemist", 1610),
    (["w:pg:2062"], "wd:Q3535770", "Q3535770", "All for Love", 1678),
    (["w:pg:20288"], "wd:Q195219", "Q195219", "Edward II", 1594),
    (["w:pg:10850"], "wd:Q7182949", "Q7182949", "Philaster", 1620),
    (["w:pg:575"], "wd:Q3944819", "Q3944819", "Essays (Francis Bacon)", 1597),
    (["w:pg:586"], "wd:Q1771741", "Q1771741", "Religio Medici", 1643),
    (["w:pg:16643"], "wd:Q5399394", "Q5399394", "Essays: First Series", 1841),
    (["w:pg:1597"], "wd:Q5430998", "Q5430998", "Andersen's Fairy Tales", 1835),
    (
        ["w:pg:15868"],
        "wd:Q7750004",
        "Q7750004",
        "The Man Without a Country",
        1863,
    ),
    # --- Shakespeare canonical play & sonnet merges ---
    (
        ["w:pg:1120", "w:pg:1522", "w:pg:1785", "w:pg:2263"],
        "wd:Q215750",
        "Q215750",
        "Julius Caesar",
        1599,
    ),
    (
        ["w:pg:1136", "w:pg:1541", "w:pg:1802", "w:pg:2258"],
        "wd:Q672059",
        "Q672059",
        "Henry VIII",
        1613,
    ),
    (
        ["w:pg:1111", "w:pg:1512", "w:pg:1776", "w:pg:2250"],
        "wd:Q649562",
        "Q649562",
        "Richard II",
        1597,
    ),
    (
        ["w:pg:1041", "w:pg:1105"],
        "wd:Q662550",
        "Q662550",
        "Shakespeare's Sonnets",
        1609,
    ),
    # --- Wikimedia list-article mismatches (Q13406463) merged into true canonical works ---
    (["wd:Q6600332"], "wd:Q326914", "Q326914", "The Adventures of Tom Sawyer", 1876),
    (
        ["wd:Q784337", "wd:Q6645761"],
        "wd:Q8258",
        "Q8258",
        "One Thousand and One Nights",
        None,
    ),
]

# Direct date/title fixes for works already at their canonical work_id
DATE_FIXES = {
    # Harvard Classics §3B/§3C & classical works with modern OL reprint dates
    "w:pg:4028": (None, 1728),  # Autobiography of Benvenuto Cellini
    "w:pg:13139": (None, 1670),  # Walton's Lives
    "w:pg:21200": (None, -68),  # Letters of Cicero
    "w:pg:871": (None, 108),  # Golden Sayings of Epictetus
    "w:pg:13674": (None, 1910),  # HC Vol. 35 Chronicle and Romance
    "w:pg:5694": (None, 1910),  # HC Vol. 38 Scientific Papers
    "w:pg:21962": (None, 1910),  # HC Vol. 28 Essays English and American
    "w:pg:13182": (None, 1910),  # HC Vol. 39 Prefaces and Prologues
    "w:pg:5637": (None, 1910),  # HC Vol. 32 Literary and Philosophical Essays
    "w:pg:31": (None, -429),  # Plays of Sophocles
    "w:pg:7073": (None, -458),  # Specimens of Greek Tragedy
    "w:pg:13726": (None, -399),  # Apology, Crito, and Phaedo of Socrates
    "w:pg:1279": (None, 1786),  # Poems and Songs of Robert Burns
    "w:pg:4797": (None, 1839),  # Poetical Works of Shelley Vol. 1
    "w:pg:15043": (None, 1757),  # Edmund Burke Works Vol. 1 (Sublime and Beautiful)
    "w:pg:15679": (None, 1790),  # Edmund Burke Works Vol. 3 (Reflections on the Revolution in France)
    "w:pg:15701": (None, 1796),  # Edmund Burke Works Vol. 5 (Letters on a Regicide Peace)
    "wd:Q815376": (None, -405),  # The Frogs (Aristophanes)
    "wd:Q934597": (None, -405),  # The Bacchae (Euripides)
    "wd:Q546217": (None, 1642),  # Polyeucte (Corneille)
    "wd:Q138174": (None, 1635),  # Life is a Dream (Calderón)
    "wd:Q428132": (None, -43),  # Epistulae ad Familiares (Cicero)
    "wd:Q72309": (None, 1820),  # The Legend of Sleepy Hollow (Irving)
    "wd:Q131072": (None, -250),  # Ecclesiastes
    "wd:Q40309": (None, 85),  # Acts of the Apostles
    "wd:Q41064": (None, -500),  # Psalms
    "wd:Q865902": (None, -550),  # Aesop's Fables
    # Shakespeare plays with late OL edition dates
    "wd:Q506505": (None, 1623),  # The Comedy of Errors
    "wd:Q652011": (None, 1597),  # Richard III
    "wd:Q232042": (None, 1623),  # The Two Gentlemen of Verona
    "wd:Q183304": (None, 1609),  # Troilus and Cressida
    "wd:Q661222": (None, 1623),  # King John
    "wd:Q1236216": (None, 1594),  # Henry VI, Part 2
    "wd:Q1241754": (None, 1595),  # Henry VI, Part 3
}


def work_exists(con: sqlite3.Connection, work_id: str) -> bool:
    return (
        con.execute("SELECT 1 FROM works WHERE work_id = ?", (work_id,)).fetchone()
        is not None
    )


def recompute_work_aggregates(con: sqlite3.Connection, work_id: str) -> None:
    best = con.execute(
        """
        SELECT manifestation_id, quality_rank
        FROM manifestations
        WHERE work_id = ?
        ORDER BY quality_rank DESC, word_count DESC, downloads DESC, manifestation_id ASC
        LIMIT 1
        """,
        (work_id,),
    ).fetchone()
    tot_dl = con.execute(
        "SELECT COALESCE(SUM(downloads), 0) FROM manifestations WHERE work_id = ?",
        (work_id,),
    ).fetchone()[0]
    if best:
        con.execute(
            """
            UPDATE works
            SET best_manifestation_id = ?, best_quality_rank = ?, total_downloads = ?
            WHERE work_id = ?
            """,
            (best[0], best[1], tot_dl, work_id),
        )


def merge_into(con: sqlite3.Connection, src_id: str, dst_id: str) -> None:
    if src_id == dst_id or not work_exists(con, src_id):
        return
    # Move expressions & manifestations
    con.execute("UPDATE expressions SET work_id = ? WHERE work_id = ?", (dst_id, src_id))
    con.execute(
        "UPDATE manifestations SET work_id = ? WHERE work_id = ?", (dst_id, src_id)
    )
    # Copy agents & subjects
    con.execute(
        """
        INSERT OR IGNORE INTO work_agents (work_id, agent_id, role)
        SELECT ?, agent_id, role FROM work_agents WHERE work_id = ?
        """,
        (dst_id, src_id),
    )
    con.execute(
        """
        INSERT OR IGNORE INTO work_subjects (work_id, scheme, value)
        SELECT ?, scheme, value FROM work_subjects WHERE work_id = ?
        """,
        (dst_id, src_id),
    )
    # Fill description / openlibrary_key / primary_language if missing on target
    src_row = con.execute(
        "SELECT description, openlibrary_key, viaf_id, primary_language FROM works WHERE work_id = ?",
        (src_id,),
    ).fetchone()
    if src_row:
        con.execute(
            """
            UPDATE works
            SET description = COALESCE(description, ?),
                openlibrary_key = COALESCE(openlibrary_key, ?),
                viaf_id = COALESCE(viaf_id, ?),
                primary_language = COALESCE(primary_language, ?)
            WHERE work_id = ?
            """,
            (src_row[0], src_row[1], src_row[2], src_row[3], dst_id),
        )
    con.execute("DELETE FROM work_agents WHERE work_id = ?", (src_id,))
    con.execute("DELETE FROM work_subjects WHERE work_id = ?", (src_id,))
    con.execute("DELETE FROM works WHERE work_id = ?", (src_id,))


def patch_db(db_path: str) -> None:
    con = sqlite3.connect(db_path)
    con.execute("PRAGMA foreign_keys = OFF;")
    merged_count = 0
    promoted_count = 0
    date_fixed_count = 0

    with con:
        for sources, target_id, qid, title, pub_year in MERGE_RULES:
            present_sources = [s for s in sources if work_exists(con, s)]
            target_present = work_exists(con, target_id)

            if not target_present and present_sources:
                seed = present_sources[0]
                row = con.execute(
                    """
                    SELECT title, sort_title, original_pub_year, wikidata_qid, openlibrary_key,
                           viaf_id, primary_language, description, best_manifestation_id,
                           best_quality_rank, total_downloads
                    FROM works WHERE work_id = ?
                    """,
                    (seed,),
                ).fetchone()
                new_title = title or row[0]
                new_sort = new_title.lower()
                new_year = pub_year if pub_year is not None else row[2]
                con.execute(
                    """
                    INSERT INTO works (
                        work_id, title, sort_title, original_pub_year, wikidata_qid,
                        openlibrary_key, viaf_id, primary_language, description,
                        best_manifestation_id, best_quality_rank, total_downloads
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        target_id,
                        new_title,
                        new_sort,
                        new_year,
                        qid,
                        row[4],
                        row[5],
                        row[6],
                        row[7],
                        row[8],
                        row[9],
                        row[10],
                    ),
                )
                promoted_count += 1
                target_present = True

            if target_present:
                for src in present_sources:
                    merge_into(con, src, target_id)
                    merged_count += 1
                if title is not None:
                    con.execute(
                        "UPDATE works SET title = ?, sort_title = ? WHERE work_id = ?",
                        (title, title.lower(), target_id),
                    )
                if qid is not None:
                    con.execute(
                        "UPDATE works SET wikidata_qid = ? WHERE work_id = ?",
                        (qid, target_id),
                    )
                if pub_year is not None:
                    con.execute(
                        "UPDATE works SET original_pub_year = ? WHERE work_id = ?",
                        (pub_year, target_id),
                    )
                recompute_work_aggregates(con, target_id)

        for wid, (title, year) in DATE_FIXES.items():
            if not work_exists(con, wid):
                continue
            if title is not None:
                con.execute(
                    "UPDATE works SET title = ?, sort_title = ? WHERE work_id = ?",
                    (title, title.lower(), wid),
                )
            if year is not None:
                con.execute(
                    "UPDATE works SET original_pub_year = ? WHERE work_id = ?",
                    (year, wid),
                )
                date_fixed_count += 1

    con.close()
    print(
        f"Patched {db_path}: promoted={promoted_count}, merged={merged_count}, date_fixes={date_fixed_count}"
    )


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("dbs", nargs="+", help="SQLite database paths to patch")
    args = ap.parse_args()
    for db in args.dbs:
        patch_db(db)


if __name__ == "__main__":
    main()
