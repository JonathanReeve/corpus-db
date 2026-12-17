#!/usr/bin/env python3
"""Mirror open-licensed TEI P5 Git repositories (Open Editions, CDRH Austen Said, DraCor,
Walt Whitman Archive, ELTeC, etc.), pin exact Git commit SHAs and commit dates, and emit a
declarative `tei_manifest.json` consumed by `corpus-db ingest-tei`.

Every repository is shallow-cloned or fast-forwarded under `corpora/tei-mirror/<source>/<repo>`,
recording its exact commit SHA in both `manifestation_id` (`<source>:<slug>@<short_sha>`)
and commit-pinned `source_url` (`https://github.com/<org>/<repo>/blob/<full_sha>/<path>`).
"""

from __future__ import annotations

import argparse
import glob
import json
import os
import re
import subprocess
import urllib.request
import zipfile
from pathlib import Path
from typing import Any

# Curated Open Editions manifest (exact file structure + canonical Wikidata QIDs)
OPEN_EDITIONS_REPOS: list[dict[str, Any]] = [
    {
        "repo": "open-editions/corpus-austen-mansfield-park-tei",
        "slug": "mansfield-park",
        "title": "Mansfield Park",
        "author": "Austen, Jane",
        "qid": "Q469690",
        "year": 1814,
        "single": "mansfield-park.xml",
    },
    {
        "repo": "open-editions/corpus-austen-northanger-abbey-tei",
        "slug": "northanger-abbey",
        "title": "Northanger Abbey",
        "author": "Austen, Jane",
        "qid": "Q477508",
        "year": 1817,
        "single": "northanger-abbey.xml",
    },
    {
        "repo": "open-editions/corpus-eliot-middlemarch-tei",
        "slug": "middlemarch",
        "title": "Middlemarch",
        "author": "Eliot, George",
        "qid": "Q313129",
        "year": 1871,
        "parts_glob": "book[0-9].xml",
    },
    {
        "repo": "open-editions/corpus-joyce-dubliners-tei",
        "slug": "dubliners",
        "title": "Dubliners",
        "author": "Joyce, James",
        "qid": "Q459592",
        "year": 1914,
        "header": "header.xml",
        "parts_glob": "[0-9][0-9]_*.xml",
    },
    {
        "repo": "open-editions/corpus-joyce-finnegans-wake-tei",
        "slug": "finnegans-wake",
        "title": "Finnegans Wake",
        "author": "Joyce, James",
        "qid": "Q211079",
        "year": 1939,
        "single": "finnegans-wake-corrected.xml",
    },
    {
        "repo": "open-editions/corpus-joyce-portrait-TEI",
        "slug": "portrait",
        "title": "A Portrait of the Artist as a Young Man",
        "author": "Joyce, James",
        "qid": "Q465360",
        "year": 1916,
        "single": "portrait.xml",
    },
    {
        "repo": "open-editions/corpus-joyce-ulysses-tei",
        "slug": "ulysses",
        "title": "Ulysses",
        "author": "Joyce, James",
        "qid": "Q6511",
        "year": 1922,
        "header": "header.xml",
        "parts_glob": "u[0-9][0-9]_*.xml",
    },
    {
        "repo": "open-editions/corpus-trollope-warden-tei",
        "slug": "the-warden",
        "title": "The Warden",
        "author": "Trollope, Anthony",
        "qid": "Q3818437",
        "year": 1855,
        "single": "main.xml",
    },
]

# CDRH Austen Said (all 6 major novels, CC-BY-NC-SA-3.0 in TEI <availability>)
AUSTEN_SAID_QIDS: dict[str, tuple[str, str, int]] = {
    "aus.001": ("Q170583", "Pride and Prejudice", 1813),
    "aus.002": ("Q333179", "Persuasion", 1817),
    "aus.003": ("Q477508", "Northanger Abbey", 1817),
    "aus.004": ("Q274744", "Sense and Sensibility", 1811),
    "aus.005": ("Q223880", "Emma", 1815),
    "aus.006": ("Q469690", "Mansfield Park", 1814),
}

# Core DraCor corpora (each has a `tei/` directory with TEI P5 XML plays + Wikidata QIDs)
DRACOR_REPOS: list[tuple[str, str, str]] = [
    ("dracor-org/shakedracor", "shake", "CC-BY-NC-3.0"),
    ("dracor-org/engdracor", "eng", "CC0-1.0"),
    ("dracor-org/amdracor", "am", "CC0-1.0"),
    ("dracor-org/greekdracor", "greek", "CC0-1.0"),
    ("dracor-org/romdracor", "rom", "CC0-1.0"),
    ("dracor-org/fredracor", "fre", "CC0-1.0"),
    ("dracor-org/gerdracor", "ger", "CC0-1.0"),
    ("dracor-org/gershdracor", "gersh", "CC0-1.0"),
    ("dracor-org/rusdracor", "rus", "CC0-1.0"),
    ("dracor-org/itadracor", "ita", "CC0-1.0"),
    ("dracor-org/spandracor", "span", "CC0-1.0"),
    ("dracor-org/caldracor", "cal", "CC0-1.0"),
    ("dracor-org/ibsdracor", "ibs", "CC0-1.0"),
    ("dracor-org/dutchdracor", "dutch", "CC0-1.0"),
    ("dracor-org/lacydracor", "lacy", "GPL-3.0-or-later"),
    ("dracor-org/swedracor", "swe", "CC0-1.0"),
    ("dracor-org/poldracor", "pol", "CC0-1.0"),
    ("dracor-org/neolatdracor", "neolat", "CC0-1.0"),
]

# Wave 2: Walt Whitman Archive & ELTeC
WHITMAN_REPOS: list[tuple[str, str]] = [
    ("whitmanarchive/whitman-leaves_of_grass", "leaves-of-grass"),
    ("whitmanarchive/whitman-other_books", "other-books"),
]

# Curated Whitman Archive primary text metadata (skip anc.* editorial introductions)
WHITMAN_WORK_MAP: dict[str, tuple[str | None, int | None]] = {
    # All 7 historical Leaves of Grass editions map to the canonical Work wd:Q132042
    "ppp.00271": ("Q132042", 1855),  # 1855
    "ppp.00237": ("Q132042", 1855),  # 1856
    "ppp.01500": ("Q132042", 1855),  # 1860-61
    "ppp.00473": ("Q132042", 1855),  # 1867
    "ppp.00270": ("Q132042", 1855),  # 1871
    "ppp.01663": ("Q132042", 1855),  # 1881-82
    "ppp.00707": ("Q132042", 1855),  # 1891-92
    # Other books
    "ppp.01866": ("Q5309034", 1865),  # Drum-Taps (1865)
    "ppp.01865": ("Q5309034", 1865),  # Drum-Taps and Sequel to Drum-Taps
    "ppp.00005": (None, 1871),  # Democratic Vistas
    "ppp.01875": (None, 1875),  # Memoranda During the War
    "ppp.00004": (None, 1882),  # Specimen Days & Collect
    "ppp.01969": (None, 1888),  # November Boughs
    "ppp.00002": (None, 1889),  # Gems from Walt Whitman
    "ppp.01968": (None, 1891),  # Good-Bye My Fancy
    "ppp.00504": (None, 1892),  # Complete Prose Works
}

ELTEC_REPOS: list[tuple[str, str]] = [
    ("COST-ELTeC/ELTeC-eng", "eng"),
    ("COST-ELTeC/ELTeC-eng-ext", "eng-ext"),
    ("COST-ELTeC/ELTeC-fra", "fra"),
    ("COST-ELTeC/ELTeC-deu", "deu"),
    ("COST-ELTeC/ELTeC-spa", "spa"),
    ("COST-ELTeC/ELTeC-ita", "ita"),
    ("COST-ELTeC/ELTeC-por", "por"),
]

# Wave 3: Remaining COST-ELTeC European novel corpora (sparse-cloned level1/level0 only!)
ELTEC_MORE_REPOS: list[tuple[str, str]] = [
    ("COST-ELTeC/ELTeC-cze", "cze"),
    ("COST-ELTeC/ELTeC-fra-ext1", "fra-ext1"),
    ("COST-ELTeC/ELTeC-fra-ext2", "fra-ext2"),
    ("COST-ELTeC/ELTeC-fra-ext3", "fra-ext3"),
    ("COST-ELTeC/ELTeC-geo", "geo"),
    ("COST-ELTeC/ELTeC-gle", "gle"),
    ("COST-ELTeC/ELTeC-gre", "gre"),
    ("COST-ELTeC/ELTeC-gsw", "gsw"),
    ("COST-ELTeC/ELTeC-hrv", "hrv"),
    ("COST-ELTeC/ELTeC-hun", "hun"),
    ("COST-ELTeC/ELTeC-lav", "lav"),
    ("COST-ELTeC/ELTeC-lit", "lit"),
    ("COST-ELTeC/ELTeC-lit-ext", "lit-ext"),
    ("COST-ELTeC/ELTeC-nor", "nor"),
    ("COST-ELTeC/ELTeC-nor-ext", "nor-ext"),
    ("COST-ELTeC/ELTeC-pol", "pol"),
    ("COST-ELTeC/ELTeC-por-ext", "por-ext"),
    ("COST-ELTeC/ELTeC-rom", "rom"),
    ("COST-ELTeC/ELTeC-rom-ext", "rom-ext"),
    ("COST-ELTeC/ELTeC-rus", "rus"),
    ("COST-ELTeC/ELTeC-slv", "slv"),
    ("COST-ELTeC/ELTeC-srp", "srp"),
    ("COST-ELTeC/ELTeC-srp-ext", "srp-ext"),
    ("COST-ELTeC/ELTeC-swe", "swe"),
    ("COST-ELTeC/ELTeC-ukr", "ukr"),
]

# Wave 3: Perseus Digital Library & Open Greek and Latin (CTS TEI P5)
PERSEUS_REPOS: list[tuple[str, str, str, str]] = [
    ("PerseusDL/canonical-engLit", "perseus-eng", "en", "CC-BY-SA-4.0"),
    ("PerseusDL/canonical-latinLit", "perseus-lat", "la", "CC-BY-SA-4.0"),
    ("PerseusDL/canonical-greekLit", "perseus-grc", "grc", "CC-BY-SA-4.0"),
    ("OpenGreekAndLatin/First1KGreek", "first1k-greek", "grc", "CC-BY-SA-4.0"),
]


def git_mirror_repo(
    repo_slug: str,
    dest_dir: Path,
    no_pull: bool = False,
    sparse_paths: list[str] | None = None,
) -> tuple[str, str]:
    """Shallow-clone (optionally sparse) or update a GitHub repo and return (full_commit_sha, commit_iso_date)."""
    url = f"https://github.com/{repo_slug}.git"
    dest_dir.parent.mkdir(parents=True, exist_ok=True)
    if (dest_dir / ".git").exists():
        if not no_pull:
            subprocess.run(
                ["git", "-C", str(dest_dir), "pull", "--ff-only", "--quiet"],
                check=False,
            )
    else:
        if sparse_paths:
            subprocess.run(
                [
                    "git",
                    "clone",
                    "--depth",
                    "1",
                    "--filter=blob:none",
                    "--sparse",
                    "--quiet",
                    url,
                    str(dest_dir),
                ],
                check=True,
            )
            subprocess.run(
                ["git", "-C", str(dest_dir), "sparse-checkout", "set", *sparse_paths],
                check=True,
            )
        else:
            subprocess.run(
                ["git", "clone", "--depth", "1", "--quiet", url, str(dest_dir)],
                check=True,
            )
    sha = subprocess.check_output(
        ["git", "-C", str(dest_dir), "rev-parse", "HEAD"], text=True
    ).strip()
    date = subprocess.check_output(
        ["git", "-C", str(dest_dir), "show", "-s", "--format=%cs", "HEAD"], text=True
    ).strip()
    return sha, date


def collect_open_editions(mirror_root: Path, no_pull: bool = False) -> list[dict[str, Any]]:
    entries: list[dict[str, Any]] = []
    for spec in OPEN_EDITIONS_REPOS:
        repo = spec["repo"]
        slug = spec["slug"]
        dest = mirror_root / "open-editions" / repo.split("/", 1)[1]
        print(f"  [open-editions] mirroring {repo}...", flush=True)
        sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
        short = sha[:7]
        entry: dict[str, Any] = {
            "source_id": "open-editions",
            "source_record_id": f"{slug}@{short}",
            "manifestation_id": f"oe:{slug}@{short}",
            "source_url": f"https://github.com/{repo}/tree/{sha}",
            "issued_date": cdate,
            "default_license_spdx": "GPL-3.0-or-later",
            "wikidata_qid_override": spec["qid"],
            "title_override": spec["title"],
            "author_override": spec["author"],
            "language_override": "en",
            "original_pub_year_override": spec["year"],
        }
        if "single" in spec:
            p = dest / spec["single"]
            if p.exists():
                entry["tei_path"] = str(p.resolve())
                entry["source_url"] = f"https://github.com/{repo}/blob/{sha}/{spec['single']}"
                entries.append(entry)
        else:
            if "header" in spec and (dest / spec["header"]).exists():
                entry["header_path"] = str((dest / spec["header"]).resolve())
            parts = sorted(glob.glob(str(dest / spec["parts_glob"])))
            if parts:
                entry["part_paths"] = [str(Path(p).resolve()) for p in parts]
                entries.append(entry)
    return entries


def collect_austen_said(mirror_root: Path, no_pull: bool = False) -> list[dict[str, Any]]:
    repo = "CDRH/data_austen"
    dest = mirror_root / "austen-said" / "data_austen"
    print(f"  [austen-said] mirroring {repo}...", flush=True)
    sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
    short = sha[:7]
    entries: list[dict[str, Any]] = []
    for xml_path in sorted((dest / "source" / "tei").glob("aus.*.xml")):
        stem = xml_path.stem
        qid, title, year = AUSTEN_SAID_QIDS.get(stem, (None, None, None))
        entries.append(
            {
                "source_id": "austen-said",
                "source_record_id": f"{stem}@{short}",
                "manifestation_id": f"austen-said:{stem}@{short}",
                "source_url": f"https://github.com/{repo}/blob/{sha}/source/tei/{xml_path.name}",
                "issued_date": cdate,
                "tei_path": str(xml_path.resolve()),
                "default_license_spdx": None,  # strictly read CC-BY-NC-SA-3.0 from <availability>
                "wikidata_qid_override": qid,
                "title_override": title,
                "author_override": "Austen, Jane",
                "language_override": "en",
                "original_pub_year_override": year,
            }
        )
    return entries


def collect_dracor(
    mirror_root: Path, corpora_filter: set[str] | None = None, no_pull: bool = False
) -> list[dict[str, Any]]:
    entries: list[dict[str, Any]] = []
    for repo, short_corpus, fallback_lic in DRACOR_REPOS:
        if corpora_filter and short_corpus not in corpora_filter:
            continue
        dest = mirror_root / "dracor" / repo.split("/", 1)[1]
        print(f"  [dracor] mirroring {repo}...", flush=True)
        try:
            sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
        except Exception as e:
            print(f"    WARNING: failed to mirror {repo}: {e}", flush=True)
            continue
        short = sha[:7]
        tei_dir = dest / "tei"
        if not tei_dir.exists():
            continue
        xmls = sorted(tei_dir.glob("*.xml"))
        print(f"    -> {len(xmls):,d} TEI plays @ {short}", flush=True)
        for p in xmls:
            stem = p.stem
            entries.append(
                {
                    "source_id": f"dracor-{short_corpus}",
                    "source_record_id": f"{short_corpus}:{stem}@{short}",
                    "manifestation_id": f"dracor:{short_corpus}:{stem}@{short}",
                    "source_url": f"https://github.com/{repo}/blob/{sha}/tei/{p.name}",
                    "issued_date": cdate,
                    "tei_path": str(p.resolve()),
                    "default_license_spdx": fallback_lic,
                }
            )
    return entries


def collect_whitman(mirror_root: Path, no_pull: bool = False) -> list[dict[str, Any]]:
    entries: list[dict[str, Any]] = []
    for repo, sub in WHITMAN_REPOS:
        dest = mirror_root / "whitman-archive" / repo.split("/", 1)[1]
        print(f"  [whitman-archive] mirroring {repo}...", flush=True)
        try:
            sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
        except Exception as e:
            print(f"    WARNING: failed to mirror {repo}: {e}", flush=True)
            continue
        short = sha[:7]
        tei_dir = dest / "source" / "tei"
        if not tei_dir.exists():
            continue
        # Only primary published Whitman texts (ppp.*.xml under source/tei/, skipping anc.* intros and *_images.xml)
        kept = [
            p
            for p in sorted(tei_dir.glob("ppp.*.xml"))
            if not p.stem.endswith("_images")
        ]
        print(f"    -> {len(kept):,d} published TEI files @ {short}", flush=True)
        for p in kept:
            rel = p.relative_to(dest).as_posix()
            stem = re.sub(r"[^a-zA-Z0-9._-]+", "_", p.stem)
            qid, year = WHITMAN_WORK_MAP.get(stem, (None, None))
            entry: dict[str, Any] = {
                "source_id": "whitman-archive",
                "source_record_id": f"{sub}:{stem}@{short}",
                "manifestation_id": f"whitman:{sub}:{stem}@{short}",
                "source_url": f"https://github.com/{repo}/blob/{sha}/{rel}",
                "issued_date": cdate,
                "tei_path": str(p.resolve()),
                "default_license_spdx": "CC-BY-4.0",
                "author_override": "Whitman, Walt",
                "language_override": "en",
            }
            if qid:
                entry["wikidata_qid_override"] = qid
            if year:
                entry["original_pub_year_override"] = year
            entries.append(entry)
    return entries


def collect_eltec(
    mirror_root: Path,
    repos: list[tuple[str, str]] = ELTEC_REPOS,
    no_pull: bool = False,
) -> list[dict[str, Any]]:
    entries: list[dict[str, Any]] = []
    for repo, lang_tag in repos:
        dest = mirror_root / "eltec" / repo.split("/", 1)[1]
        print(f"  [eltec] mirroring {repo} (sparse level1/level0)...", flush=True)
        try:
            sha, cdate = git_mirror_repo(
                repo, dest, no_pull=no_pull, sparse_paths=["level1", "level0"]
            )
        except Exception as e:
            print(f"    WARNING: failed to mirror {repo}: {e}", flush=True)
            continue
        short = sha[:7]
        # Prefer level1 clean TEI P5 (level0 is simpler, level2 is POS-annotated)
        lvl = dest / "level1"
        if not lvl.exists() or not any(lvl.glob("*.xml")):
            lvl = dest / "level0"
        if not lvl.exists():
            continue
        xmls = sorted(lvl.glob("*.xml"))
        print(f"    -> {len(xmls):,d} TEI novels @ {short}", flush=True)
        for p in xmls:
            rel = p.relative_to(dest).as_posix()
            stem = p.stem
            entries.append(
                {
                    "source_id": f"eltec-{lang_tag}",
                    "source_record_id": f"{lang_tag}:{stem}@{short}",
                    "manifestation_id": f"eltec:{lang_tag}:{stem}@{short}",
                    "source_url": f"https://github.com/{repo}/blob/{sha}/{rel}",
                    "issued_date": cdate,
                    "tei_path": str(p.resolve()),
                    "default_license_spdx": "CC-BY-4.0",
                }
            )
    return entries


def collect_tcp(
    mirror_root: Path,
    repo: str,
    source_id: str,
    subdir: str,
    no_pull: bool = False,
) -> list[dict[str, Any]]:
    dest = mirror_root / "tcp" / repo.split("/", 1)[1]
    print(f"  [{source_id}] mirroring {repo}...", flush=True)
    sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
    short = sha[:7]
    root = dest / subdir if (dest / subdir).exists() else dest
    xmls = sorted(root.rglob("*.xml"))
    print(f"    -> {len(xmls):,d} TEI XML texts @ {short}", flush=True)
    entries: list[dict[str, Any]] = []
    for p in xmls:
        rel = p.relative_to(dest).as_posix()
        stem = re.sub(r"[^a-zA-Z0-9._-]+", "_", p.stem)
        entries.append(
            {
                "source_id": source_id,
                "source_record_id": f"{stem}@{short}",
                "manifestation_id": f"{source_id}:{stem}@{short}",
                "source_url": f"https://github.com/{repo}/blob/{sha}/{rel}",
                "issued_date": cdate,
                "tei_path": str(p.resolve()),
                "default_license_spdx": "CC0-1.0",
                "language_override": "en",
            }
        )
    return entries


def collect_iu_zip_repo(
    mirror_root: Path,
    repo: str,
    source_id: str,
    zip_name: str,
    default_lic: str,
    no_pull: bool = False,
) -> list[dict[str, Any]]:
    dest = mirror_root / "iu" / repo.split("/", 1)[1]
    print(f"  [{source_id}] mirroring {repo}...", flush=True)
    sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
    short = sha[:7]
    zp = dest / zip_name
    extracted = dest / "extracted"
    if not extracted.exists() or not any(extracted.rglob("*.xml")):
        # Handle Git LFS pointer transparently via GitHub media endpoint
        if zp.exists() and zp.stat().st_size < 1024:
            head = zp.read_bytes()[:120]
            if b"git-lfs.github.com" in head:
                media_url = f"https://media.githubusercontent.com/media/{repo}/{sha}/{zip_name}"
                print(f"    downloading LFS zip {media_url}...", flush=True)
                req = urllib.request.Request(media_url, headers={"User-Agent": "corpus-db/2.0"})
                with urllib.request.urlopen(req, timeout=180) as resp:
                    zp.write_bytes(resp.read())
        if not zp.exists() or not zipfile.is_zipfile(zp):
            print(f"    WARNING: {zp} is not a valid zip archive; skipping", flush=True)
            return []
        extracted.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(zp) as zf:
            for member in zf.infolist():
                if member.filename.lower().endswith(".xml") and not member.is_dir():
                    target = extracted / Path(member.filename).name
                    target.write_bytes(zf.read(member))
    xmls = sorted(extracted.rglob("*.xml"))
    print(f"    -> {len(xmls):,d} TEI XML texts @ {short}", flush=True)
    entries: list[dict[str, Any]] = []
    for p in xmls:
        stem = re.sub(r"[^a-zA-Z0-9._-]+", "_", p.stem)
        entries.append(
            {
                "source_id": source_id,
                "source_record_id": f"{stem}@{short}",
                "manifestation_id": f"{source_id}:{stem}@{short}",
                "source_url": f"https://github.com/{repo}/blob/{sha}/{zip_name}",
                "issued_date": cdate,
                "tei_path": str(p.resolve()),
                "default_license_spdx": default_lic,
                "language_override": "en",
            }
        )
    return entries


def collect_perseus(mirror_root: Path, no_pull: bool = False) -> list[dict[str, Any]]:
    entries: list[dict[str, Any]] = []
    for repo, source_id, lang, lic in PERSEUS_REPOS:
        dest = mirror_root / "perseus" / repo.split("/", 1)[1]
        print(f"  [{source_id}] mirroring {repo}...", flush=True)
        try:
            sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull)
        except Exception as e:
            print(f"    WARNING: failed to mirror {repo}: {e}", flush=True)
            continue
        short = sha[:7]
        data_dir = dest / "data"
        if not data_dir.exists():
            data_dir = dest
        xmls = [
            p
            for p in sorted(data_dir.rglob("*.xml"))
            if p.name != "__cts__.xml" and not p.name.startswith(".")
        ]
        print(f"    -> {len(xmls):,d} TEI XML texts @ {short}", flush=True)
        for p in xmls:
            rel = p.relative_to(dest).as_posix()
            stem = re.sub(r"[^a-zA-Z0-9._-]+", "_", p.stem)
            entries.append(
                {
                    "source_id": source_id,
                    "source_record_id": f"{stem}@{short}",
                    "manifestation_id": f"{source_id}:{stem}@{short}",
                    "source_url": f"https://github.com/{repo}/blob/{sha}/{rel}",
                    "issued_date": cdate,
                    "tei_path": str(p.resolve()),
                    "default_license_spdx": lic,
                    "language_override": lang if source_id == "perseus-eng" else None,
                }
            )
    return entries


def collect_elte_poetry(mirror_root: Path, no_pull: bool = False) -> list[dict[str, Any]]:
    repo = "ELTE-DH/poetry-corpus"
    dest = mirror_root / "elte" / "poetry-corpus"
    print(f"  [elte-poetry] mirroring {repo} (sparse level1)...", flush=True)
    sha, cdate = git_mirror_repo(repo, dest, no_pull=no_pull, sparse_paths=["level1"])
    short = sha[:7]
    lvl = dest / "level1"
    xmls = sorted(lvl.rglob("*.xml")) if lvl.exists() else []
    print(f"    -> {len(xmls):,d} TEI XML poems @ {short}", flush=True)
    entries: list[dict[str, Any]] = []
    for p in xmls:
        rel = p.relative_to(dest).as_posix()
        stem = re.sub(r"[^a-zA-Z0-9._-]+", "_", p.stem)
        entries.append(
            {
                "source_id": "elte-poetry",
                "source_record_id": f"{stem}@{short}",
                "manifestation_id": f"elte:poetry:{stem}@{short}",
                "source_url": f"https://github.com/{repo}/blob/{sha}/{rel}",
                "issued_date": cdate,
                "tei_path": str(p.resolve()),
                "default_license_spdx": "CC-BY-4.0",
                "language_override": "hu",
            }
        )
    return entries


def main() -> None:
    ap = argparse.ArgumentParser(description="Mirror open TEI P5 repositories and build tei_manifest.json")
    ap.add_argument("--dest", type=Path, default=Path("corpora/tei-mirror"))
    ap.add_argument(
        "--sources",
        nargs="+",
        default=["open-editions", "austen-said", "dracor"],
        choices=[
            "open-editions",
            "austen-said",
            "dracor",
            "whitman",
            "eltec",
            "eltec-more",
            "ecco-tcp",
            "evans-tcp",
            "vwwp",
            "indiana-authors",
            "wright",
            "perseus",
            "elte-poetry",
        ],
    )
    ap.add_argument("--dracor-only", nargs="*", default=None, help="Optional subset of DraCor short names (e.g. shake eng am greek rom)")
    ap.add_argument("--no-pull", action="store_true", help="Do not git pull existing mirrored repos; regenerate manifest from local checkout")
    ap.add_argument("--out", type=Path, default=None)
    args = ap.parse_args()

    dest = args.dest.resolve()
    dest.mkdir(parents=True, exist_ok=True)
    all_entries: list[dict[str, Any]] = []

    if "open-editions" in args.sources:
        all_entries.extend(collect_open_editions(dest, no_pull=args.no_pull))
    if "austen-said" in args.sources:
        all_entries.extend(collect_austen_said(dest, no_pull=args.no_pull))
    if "dracor" in args.sources:
        filt = set(args.dracor_only) if args.dracor_only else None
        all_entries.extend(collect_dracor(dest, corpora_filter=filt, no_pull=args.no_pull))
    if "whitman" in args.sources:
        all_entries.extend(collect_whitman(dest, no_pull=args.no_pull))
    if "eltec" in args.sources:
        all_entries.extend(collect_eltec(dest, repos=ELTEC_REPOS, no_pull=args.no_pull))
    if "eltec-more" in args.sources:
        all_entries.extend(collect_eltec(dest, repos=ELTEC_MORE_REPOS, no_pull=args.no_pull))
    if "ecco-tcp" in args.sources:
        all_entries.extend(
            collect_tcp(dest, "Text-Creation-Partnership/ECCO-TCP", "ecco-tcp", "ecco_all", no_pull=args.no_pull)
        )
    if "evans-tcp" in args.sources:
        all_entries.extend(
            collect_tcp(dest, "Text-Creation-Partnership/Evans-TCP", "evans-tcp", "evans", no_pull=args.no_pull)
        )
    if "vwwp" in args.sources:
        all_entries.extend(
            collect_iu_zip_repo(
                dest, "iulibdcs/Victorian-Women-Writers-Project", "vwwp", "vwwp_tei.zip", "CC-BY-4.0", no_pull=args.no_pull
            )
        )
    if "indiana-authors" in args.sources:
        all_entries.extend(
            collect_iu_zip_repo(
                dest, "iulibdcs/Indiana-Authors-and-Their-Books", "indiana-authors", "inauthors_tei.zip", "CC-BY-4.0", no_pull=args.no_pull
            )
        )
    if "wright" in args.sources:
        all_entries.extend(
            collect_iu_zip_repo(
                dest, "iulibdcs/Wright-American-Fiction", "wright", "wright_tei.zip", "LicenseRef-US-Public-Domain", no_pull=args.no_pull
            )
        )
    if "perseus" in args.sources:
        all_entries.extend(collect_perseus(dest, no_pull=args.no_pull))
    if "elte-poetry" in args.sources:
        all_entries.extend(collect_elte_poetry(dest, no_pull=args.no_pull))

    out_path = args.out or (dest / "tei_manifest.json")
    out_path.write_text(json.dumps({"entries": all_entries}, indent=2), encoding="utf-8")
    print(f"\nWrote {len(all_entries):,d} commit-pinned TEI entries to {out_path}", flush=True)


if __name__ == "__main__":
    main()
