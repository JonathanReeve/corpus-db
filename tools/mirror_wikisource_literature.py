#!/usr/bin/env python3
"""Mirror all book-length & multi-genre literature from English Wikisource into TEI P5 XML
and emit a `TeiIngestManifest` JSON ready for `corpus-db ingest-tei`.

Covers ALL publication years across five literary genre families:
  - novel (Novels, Novels by genre/country, Three-volume/Epistolary/Satirical/Serialized/etc.)
  - novella (Novellas)
  - short-story-collection (Collections of short stories, Folk tales, Fables, Fairy tale collections)
  - drama (Plays, Plays by genre/country/date/movement, Collections of plays, Ancient/Elizabethan/Modern drama)
  - poetry (Collections of poetry, Poems by form [epic/narrative/sonnets], Prose poems)

Fast & Wikimedia-friendly architecture:
  - Full `cmcontinue` MediaWiki category pagination + 1-level subcategory expansion
  - Batch-fetches chapter & ProofreadPage `Page:` wikitext 50 pages per HTTP request
    via `action=query` (50x fewer requests than `action=parse`), assembling `<pages index=... from=... to=.../>`
    transclusions locally with `<noinclude>` stripping and `{{hws}}/{{hwe}}` hyphen rejoining
  - Falls back to `action=parse` only for complex section transclusions (`fromsection`/`tosection`)
  - Preserves verse line breaks (`<lg><l>`) inside `<poem>` / `{{poem}}` / `.poem` blocks
  - Resumable: caches `discovery.json` & `skipped.json`, writes TEI XML atomically, reuses `--reuse-dir`
"""

from __future__ import annotations

import argparse
import concurrent.futures
import hashlib
import html as html_mod
import json
import os
import re
import threading
import time
import urllib.error
import urllib.parse
import urllib.request
from collections import Counter
from pathlib import Path
from typing import Any
from xml.sax.saxutils import escape as xml_escape

WS_API = "https://en.wikisource.org/w/api.php"
UA = "Corpus-DB/2.0 (https://corpus-db.org; jon.reeve@gmail.com) wikisource-literature-mirror"

# Subcategories to exclude during 1-level expansion (reference stubs, periodicals, meta categories)
EXCLUDE_SUBCAT_FRAGMENTS = (
    "encyclop",
    "biographies",
    "in periodicals",
    "adapted into",
    "based on films",
    "scholars",
    "criticism",
    "history of",
    "poets in",
    "written by children",
    "by theme",
    "by religion",
)

# Ordered by priority when a page appears in multiple genre categories
GENRE_SEEDS: list[tuple[str, list[str], list[str]]] = [
    (
        "novel",
        [
            "Category:Novels",
            "Category:Collaborative novels",
            "Category:Epistolary novels",
            "Category:Satirical novels",
            "Category:Serialized novels",
            "Category:Three-volume novels",
            "Category:Unfinished novels",
            "Category:World War I novels",
        ],
        [
            "Category:Novels by genre",
            "Category:Novels by country",
        ],
    ),
    (
        "novella",
        [
            "Category:Novellas",
        ],
        [],
    ),
    (
        "short-story-collection",
        [
            "Category:Collections of short stories",
            "Category:Short story collections",
            "Category:Fairy tale collections",
            "Category:Folk tales",
            "Category:Fables",
        ],
        [
            "Category:Collections of short stories",
        ],
    ),
    (
        "drama",
        [
            "Category:Plays",
            "Category:Collections of plays",
            "Category:Ancient drama",
            "Category:Medieval drama",
            "Category:Elizabethan drama",
            "Category:Modern drama",
            "Category:Masques",
        ],
        [
            "Category:Plays by genre",
            "Category:Plays by country",
            "Category:Plays by date",
            "Category:Plays by movement",
        ],
    ),
    (
        "poetry",
        [
            "Category:Collections of poetry",
            "Category:Epic poems",
            "Category:Narrative poems",
            "Category:Long poems",
            "Category:Sonnet sequences",
            "Category:Prose poems",
        ],
        [
            "Category:Collections of poetry",
        ],
    ),
]

GENRE_MIN_WORDS: dict[str, int] = {
    "novel": 8000,
    "novella": 3500,
    "short-story-collection": 2500,
    "drama": 1200,
    "poetry": 400,
}

GENRE_TEI_TERMS: dict[str, list[str]] = {
    "novel": ["Fiction", "Novel"],
    "novella": ["Fiction", "Novella"],
    "short-story-collection": ["Fiction", "Short stories"],
    "drama": ["Drama", "Play"],
    "poetry": ["Poetry", "Verse"],
}


class RateLimiter:
    def __init__(self, rps: float) -> None:
        self._min_interval = 1.0 / max(rps, 0.25)
        self._lock = threading.Lock()
        self._next_allowed = 0.0

    def wait(self) -> None:
        with self._lock:
            now = time.monotonic()
            if now < self._next_allowed:
                sleep_for = self._next_allowed - now
                self._next_allowed += self._min_interval
            else:
                sleep_for = 0.0
                self._next_allowed = now + self._min_interval
        if sleep_for > 0:
            time.sleep(sleep_for)

    def backoff(self, seconds: float) -> None:
        with self._lock:
            now = time.monotonic()
            self._next_allowed = max(self._next_allowed, now + seconds)


LIMITER = RateLimiter(2.5)


def get_json(params: dict[str, str], retries: int = 6) -> dict[str, Any]:
    url = WS_API + "?" + urllib.parse.urlencode(params)
    for attempt in range(retries):
        LIMITER.wait()
        try:
            req = urllib.request.Request(
                url,
                headers={
                    "User-Agent": UA,
                    "Accept": "application/json",
                },
            )
            with urllib.request.urlopen(req, timeout=40) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            if attempt == retries - 1:
                raise
            retry_after = e.headers.get("Retry-After") if e.headers else None
            wait_s = float(retry_after) if (retry_after and retry_after.isdigit()) else min(60.0, 3.0 * (2**attempt))
            LIMITER.backoff(wait_s)
            time.sleep(wait_s)
        except Exception:
            if attempt == retries - 1:
                raise
            time.sleep(min(25.0, 2.0 * (attempt + 1)))
    return {}


def list_category_members(cat_title: str, cmtype: str = "page", max_pages: int = 20000) -> list[dict[str, Any]]:
    out: list[dict[str, Any]] = []
    cont: str | None = None
    while len(out) < max_pages:
        params = {
            "action": "query",
            "list": "categorymembers",
            "cmtitle": cat_title,
            "cmlimit": "500",
            "cmtype": cmtype,
            "format": "json",
            "formatversion": "2",
        }
        if cont:
            params["cmcontinue"] = cont
        d = get_json(params)
        members = d.get("query", {}).get("categorymembers", [])
        out.extend(members)
        cont = d.get("continue", {}).get("cmcontinue")
        if not cont or not members:
            break
    return out


def parse_pub_year(wt: str) -> int | None:
    m = re.search(r"\|\s*year\s*=\s*([^\n|}]+)", wt, re.I)
    if not m:
        return None
    raw = m.group(1).strip()
    if not raw:
        return None
    bce = re.search(r"(\d{1,4})\s*(?:B\.?C\.?E?\.?)", raw, re.I)
    if bce:
        yr = -int(bce.group(1))
        if -1500 <= yr <= -1:
            return yr
    y4 = re.search(r"\b(1\d{3}|20[0-2]\d)\b", raw)
    if y4:
        return int(y4.group(1))
    y_early = re.search(r"\b([1-9]\d{2})\b", raw)
    if y_early:
        return int(y_early.group(1))
    return None


def parse_author(wt: str) -> str | None:
    m = re.search(r"\|\s*(?:override_)?author\s*=\s*([^\n|}]+)", wt, re.I)
    if not m:
        return None
    raw = m.group(1)
    raw = re.sub(r"<!--.*?-->", "", raw, flags=re.DOTALL)
    raw = re.sub(r"\[\[[^\]|]+\|([^\]]+)\]\]|\[\[([^\]]+)\]\]", lambda g: g.group(1) or g.group(2), raw)
    raw = re.sub(r"Author:", "", raw, flags=re.I)
    raw = re.sub(r"\{\{[^}]+\}\}", "", raw)
    raw = raw.strip(" []'\"")
    if not raw or raw.lower() in ("anonymous", "unknown", "various", "various authors", "?", "none"):
        return None
    if len(raw) > 120:
        return None
    return raw


def extract_subpage_links(page_title: str, wikitext: str) -> list[str]:
    """Extract ordered subpage targets (`[[/Subpage]]` or `[[Page/Subpage]]`) from wikitext."""
    out: list[str] = []
    seen: set[str] = set()
    esc_base = re.escape(page_title)
    pat = re.compile(rf"\[\[(?:/([^\]|#]+)|{esc_base}/([^\]|#]+))(?:#[^\]|]*)?(?:\|[^\]]+)?\]\]")
    for m in pat.finditer(wikitext):
        sub = (m.group(1) or m.group(2) or "").strip().rstrip("/")
        if not sub:
            continue
        if any(sub.lower().startswith(p) for p in ("image:", "file:", "category:", "author:")):
            continue
        full = f"{page_title}/{sub}"
        if full not in seen:
            seen.add(full)
            out.append(full)
    return out


def discover_all_literature(genres_filter: set[str] | None = None) -> list[dict[str, Any]]:
    page_genre: dict[str, str] = {}

    for genre, direct_cats, expand_roots in GENRE_SEEDS:
        if genres_filter and genre not in genres_filter:
            continue
        cats: set[str] = set(direct_cats)
        for root in expand_roots:
            subcats = list_category_members(root, cmtype="subcat", max_pages=1000)
            for sc in subcats:
                title = sc.get("title", "")
                low = title.lower()
                if title.startswith("Category:") and not any(bad in low for bad in EXCLUDE_SUBCAT_FRAGMENTS):
                    cats.add(title)

        g_count = 0
        for cat in sorted(cats):
            members = list_category_members(cat, cmtype="page", max_pages=20000)
            for c in members:
                if c.get("ns") != 0:
                    continue
                t = c.get("title", "")
                if not t or "/" in t:
                    continue
                if t not in page_genre:
                    page_genre[t] = genre
                    g_count += 1
        print(f"  Genre '{genre}': traversed {len(cats)} categories -> +{g_count:,d} unique root pages", flush=True)

    plist = sorted(page_genre.keys())
    print(f"Fetching root wikitext + Wikidata QIDs for {len(plist):,d} unique candidate pages...", flush=True)

    results: list[dict[str, Any]] = []
    skipped_disambig = 0
    skipped_redirect = 0
    for i in range(0, len(plist), 50):
        chunk = plist[i : i + 50]
        d = get_json(
            {
                "action": "query",
                "titles": "|".join(chunk),
                "prop": "revisions|pageprops",
                "rvprop": "content",
                "rvslots": "main",
                "ppprop": "wikibase_item",
                "format": "json",
                "formatversion": "2",
            }
        )
        for p in d.get("query", {}).get("pages", []):
            if p.get("missing"):
                continue
            revs = p.get("revisions", [])
            if not revs:
                continue
            wt = revs[0].get("slots", {}).get("main", {}).get("content", "")
            low = wt.lower()
            if low.lstrip().startswith("#redirect"):
                skipped_redirect += 1
                continue
            if ("{{versions" in low or "{{disambig" in low or "{{similar" in low) and (
                "<pages" not in low and "[[/" not in wt
            ):
                skipped_disambig += 1
                continue

            ptitle = p["title"]
            genre = page_genre.get(ptitle, "novel")
            results.append(
                {
                    "page_title": ptitle,
                    "clean_title": re.sub(r"\s*\([^)]*\)\s*$", "", ptitle).strip(),
                    "genre": genre,
                    "author": parse_author(wt),
                    "pub_year": parse_pub_year(wt),
                    "qid": p.get("pageprops", {}).get("wikibase_item"),
                    "subpages": extract_subpage_links(ptitle, wt),
                    "root_wikitext": wt,
                }
            )
        if (i // 50) % 20 == 19:
            print(f"  Inspected {min(i + 50, len(plist)):,d}/{len(plist):,d} pages -> {len(results):,d} kept", flush=True)

    print(
        f"Discovery complete: {len(results):,d} literary candidates "
        f"(skipped {skipped_disambig:,d} version/disambig pages, {skipped_redirect:,d} redirects)",
        flush=True,
    )
    by_g = Counter(r["genre"] for r in results)
    for g, cnt in by_g.most_common():
        dated = sum(1 for r in results if r["genre"] == g and r["pub_year"] is not None)
        print(f"  {g:24s}: {cnt:6,d} candidates ({dated:6,d} dated)", flush=True)
    return results


# --- Fast local wikitext & ProofreadPage <pages> assembler ---

_PAGES_TAG_RE = re.compile(r"<pages\b([^>]*)/?>", re.IGNORECASE | re.DOTALL)
_ATTR_RE = re.compile(r'(\w+)\s*=\s*(?:"([^"]*)"|\'([^\']*)\'|([^\s/>]+))')


def fetch_wikitext_map(titles: list[str]) -> dict[str, str]:
    out: dict[str, str] = {}
    # Deduplicate while preserving order
    uniq = list(dict.fromkeys(titles))
    for i in range(0, len(uniq), 50):
        chunk = uniq[i : i + 50]
        d = get_json(
            {
                "action": "query",
                "titles": "|".join(chunk),
                "prop": "revisions",
                "rvprop": "content",
                "rvslots": "main",
                "redirects": "1",
                "format": "json",
                "formatversion": "2",
            }
        )
        # Map normalized/redirected titles back to requested names
        norm_map = {n["to"]: n["from"] for n in d.get("query", {}).get("normalized", [])}
        redir_map = {r["to"]: r["from"] for r in d.get("query", {}).get("redirects", [])}
        for p in d.get("query", {}).get("pages", []):
            revs = p.get("revisions", [])
            if not revs:
                continue
            wt = revs[0].get("slots", {}).get("main", {}).get("content", "")
            t = p["title"]
            out[t] = wt
            if t in redir_map:
                out[redir_map[t]] = wt
            if t in norm_map:
                out[norm_map[t]] = wt
    return out


def strip_templates(wt: str) -> str:
    """Iteratively simplify/strip MediaWiki `{{...}}` templates while keeping visible text."""
    # Rejoin ProofreadPage hyphenated words across page boundaries first:
    # {{hws|begin|full}} ... {{hwe|end|full}} -> full
    wt = re.sub(
        r"\{\{\s*(?:hws|hyphenated word start)\s*\|[^|}]*\|\s*([^|}]+?)\s*\}\}\s*\{\{\s*(?:hwe|hyphenated word end)\s*\|[^}]*\}\}",
        r"\1",
        wt,
        flags=re.IGNORECASE,
    )
    wt = re.sub(
        r"\{\{\s*(?:hws|hyphenated word start)\s*\|\s*([^|}]+?)(?:\|[^}]*)?\}\}",
        r"\1",
        wt,
        flags=re.IGNORECASE,
    )
    wt = re.sub(
        r"\{\{\s*(?:hwe|hyphenated word end)\s*\|\s*([^|}]+?)(?:\|[^}]*)?\}\}",
        r"\1",
        wt,
        flags=re.IGNORECASE,
    )
    # Drop-initial / small-caps / formatting templates that wrap visible text in param 1 or 2
    wt = re.sub(
        r"\{\{\s*(?:dropinitial|di|initial|lettrine|sc|small-caps|smallcaps|smaller|larger|x-larger|xx-larger|c|center|right|left|u|underline|overfloat|font-size|block center|bc|blockquote|quote|indent|hanging indent|hi|sp|letter-spacing|italic|bold|gothic|blackletter|rom|em|strong)\s*\|\s*(?:[a-z0-9_-]+=[^|}]*\|\s*)*([^{}|]+?)\s*(?:\|[^{}]*)?\}\}",
        r"\1",
        wt,
        flags=re.IGNORECASE,
    )
    # Remove known boilerplate/header/footer/layout templates cleanly
    for _ in range(4):
        new_wt = re.sub(r"\{\{[^{}]*\}\}", "", wt)
        if new_wt == wt:
            break
        wt = new_wt
    return wt


def wikitext_to_blocks(wt: str) -> list[tuple[str, Any]]:
    """Convert raw Wikisource wikitext into ordered ('p', text) and ('lg', [lines]) blocks."""
    # Strip <noinclude>...</noinclude>, HTML comments, <ref>...</ref>, <style>, categories
    s = re.sub(r"<noinclude\b[^>]*>.*?</noinclude>", "", wt, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<!--.*?-->", "", s, flags=re.DOTALL)
    s = re.sub(r"<ref\b[^>]*>.*?</ref>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<ref\b[^>]*/\s*>", "", s, flags=re.IGNORECASE)
    s = re.sub(r"<style\b[^>]*>.*?</style>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"</?(?:includeonly|onlyinclude|section|span|div|center|big|small|font|sup|sub|table|tr|td|th)\b[^>]*>", "", s, flags=re.IGNORECASE)
    s = re.sub(r"\[\[\s*(?:Category|File|Image):[^\]]+\]\]", "", s, flags=re.IGNORECASE)

    # Extract <poem>...</poem> blocks via placeholders so line breaks are preserved
    poems: list[list[list[str]]] = []

    def _stash_poem(m: re.Match[str]) -> str:
        inner = strip_templates(m.group(1))
        inner = re.sub(r"\[\[[^\]|]+\|([^\]]+)\]\]|\[\[([^\]]+)\]\]", lambda g: g.group(1) or g.group(2), inner)
        inner = re.sub(r"'{2,5}", "", inner)
        inner = re.sub(r"<br\s*/?>", "\n", inner, flags=re.IGNORECASE)
        inner = re.sub(r"<[^>]+>", "", inner)
        inner = html_mod.unescape(inner)
        stanzas: list[list[str]] = []
        for st in re.split(r"\n\s*\n", inner):
            lines = [re.sub(r"\s+", " ", ln.lstrip(": ")).strip() for ln in st.splitlines()]
            lines = [ln for ln in lines if ln]
            if lines:
                stanzas.append(lines)
        idx = len(poems)
        poems.append(stanzas)
        return f"\n\n__POEM_BLOCK_{idx}__\n\n"

    s = re.sub(r"<poem\b[^>]*>(.*?)</poem>", _stash_poem, s, flags=re.DOTALL | re.IGNORECASE)
    s = strip_templates(s)
    # Wiki links & inline formatting
    s = re.sub(r"\[\[[^\]|]+\|([^\]]+)\]\]|\[\[([^\]]+)\]\]", lambda g: g.group(1) or g.group(2), s)
    s = re.sub(r"\[https?://[^\s\]]+\s+([^\]]+)\]", r"\1", s)
    s = re.sub(r"\[https?://[^\]]+\]", "", s)
    s = re.sub(r"'{2,5}", "", s)
    s = re.sub(r"^\s*={2,6}\s*(.*?)\s*={2,6}\s*$", r"\n\n\1\n\n", s, flags=re.MULTILINE)
    s = re.sub(r"^\s*[-*_]{4,}\s*$", "", s, flags=re.MULTILINE)
    s = re.sub(r"<br\s*/?>", "\n", s, flags=re.IGNORECASE)
    s = re.sub(r"<[^>]+>", " ", s)
    s = html_mod.unescape(s)

    bad_phrases = (
        "this work is in the public domain",
        "retrieved from",
        "sister projects",
        "layout 2",
        "text quality",
        "wikisource",
    )

    blocks: list[tuple[str, Any]] = []
    for para in re.split(r"\n\s*\n+", s):
        para = para.strip()
        if not para:
            continue
        pm = re.fullmatch(r"__POEM_BLOCK_(\d+)__", para)
        if pm:
            for stanza in poems[int(pm.group(1))]:
                blocks.append(("lg", stanza))
            continue
        txt = re.sub(r"\s+", " ", para).strip()
        if not txt or len(txt) < 2:
            continue
        if any(b in txt.lower() for b in bad_phrases):
            continue
        blocks.append(("p", txt))
    return blocks


def _slice_section(body: str, fromsec: str, tosec: str, onlysec: str, is_first: bool, is_last: bool) -> str:
    """Apply ProofreadPage `<section begin=.../> ... <section end=.../>` slicing locally."""
    if onlysec:
        esc = re.escape(onlysec)
        m = re.search(
            rf"<section\s+begin\s*=\s*['\"]?{esc}['\"]?\s*/?>(.*?)<section\s+end\s*=\s*['\"]?{esc}['\"]?\s*/?>",
            body,
            flags=re.DOTALL | re.IGNORECASE,
        )
        if m:
            return m.group(1).strip()
        # Handle begin without end (section continues to end of page)
        mb = re.search(rf"<section\s+begin\s*=\s*['\"]?{esc}['\"]?\s*/?>(.*)", body, flags=re.DOTALL | re.IGNORECASE)
        if mb:
            return mb.group(1).strip()
        return body

    res = body
    if is_first and fromsec:
        esc = re.escape(fromsec)
        mb = re.search(rf"<section\s+begin\s*=\s*['\"]?{esc}['\"]?\s*/?>", res, flags=re.IGNORECASE)
        if mb:
            res = res[mb.end() :]
    if is_last and tosec:
        esc = re.escape(tosec)
        me = re.search(rf"<section\s+end\s*=\s*['\"]?{esc}['\"]?\s*/?>", res, flags=re.IGNORECASE)
        if me:
            res = res[: me.start()]
    return res.strip()


def _parse_pages_specs(wt: str, max_pages: int = 800) -> tuple[list[tuple[re.Match[str], str, list[int], str, str, str]], bool]:
    """Parse all `<pages ...>` tags in wikitext. Returns `(specs, needs_parse_fallback)`."""
    tags = list(_PAGES_TAG_RE.finditer(wt))
    if not tags:
        return [], False
    specs: list[tuple[re.Match[str], str, list[int], str, str, str]] = []
    total_pages = 0
    for m in tags:
        attrs = {k.lower(): (v1 or v2 or v3 or "") for k, v1, v2, v3 in _ATTR_RE.findall(m.group(1))}
        if "step" in attrs:
            return [], True
        idx = attrs.get("index", "").strip()
        if not idx:
            return [], True
        nums: list[int] = []
        if "include" in attrs:
            for part in attrs["include"].split(","):
                part = part.strip()
                if "-" in part:
                    a, b = part.split("-", 1)
                    if a.strip().isdigit() and b.strip().isdigit():
                        nums.extend(range(int(a), int(b) + 1))
                elif part.isdigit():
                    nums.append(int(part))
        elif attrs.get("from", "").isdigit() and attrs.get("to", "").isdigit():
            a, b = int(attrs["from"]), int(attrs["to"])
            if 0 < a <= b and (b - a) <= max_pages:
                nums = list(range(a, b + 1))
            else:
                return [], True
        else:
            return [], True

        if "exclude" in attrs:
            excl: set[int] = set()
            for part in attrs["exclude"].split(","):
                part = part.strip()
                if "-" in part:
                    a, b = part.split("-", 1)
                    if a.strip().isdigit() and b.strip().isdigit():
                        excl.update(range(int(a), int(b) + 1))
                elif part.isdigit():
                    excl.add(int(part))
            nums = [n for n in nums if n not in excl]

        if not nums or total_pages + len(nums) > max_pages:
            return [], True
        total_pages += len(nums)
        specs.append(
            (
                m,
                idx,
                nums,
                attrs.get("fromsection", "").strip(),
                attrs.get("tosection", "").strip(),
                attrs.get("onlysection", "").strip(),
            )
        )
    return specs, False


def expand_pages_tags_locally(
    wt: str,
    prefetched_pages: dict[str, str] | None = None,
    max_pages: int = 800,
) -> tuple[str | None, bool]:
    """Expand `<pages ...>` tags locally using prefetched or batch-fetched `Page:X.djvu/N` pages."""
    specs, needs_fallback = _parse_pages_specs(wt, max_pages=max_pages)
    if needs_fallback:
        return None, True
    if not specs:
        return wt, False

    pmap = prefetched_pages if prefetched_pages is not None else {}
    missing = [f"Page:{idx}/{n}" for _, idx, nums, _, _, _ in specs for n in nums if f"Page:{idx}/{n}" not in pmap]
    if missing:
        pmap = {**pmap, **fetch_wikitext_map(missing)}

    out_parts: list[str] = []
    last = 0
    for m, idx, nums, fromsec, tosec, onlysec in specs:
        out_parts.append(wt[last : m.start()])
        joined: list[str] = []
        n_total = len(nums)
        for pos, n in enumerate(nums):
            pwt = pmap.get(f"Page:{idx}/{n}", "")
            if not pwt:
                continue
            body = re.sub(r"<noinclude\b[^>]*>.*?</noinclude>", "", pwt, flags=re.DOTALL | re.IGNORECASE).strip()
            body = _slice_section(body, fromsec, tosec, onlysec, pos == 0, pos == n_total - 1)
            if body:
                joined.append(body)
        combined = ""
        for chunk in joined:
            if not combined:
                combined = chunk
            elif combined.endswith(("{{hws|", "-")) or not chunk.startswith(("===", "<poem", "{{c", "\n")):
                combined += " " + chunk
            else:
                combined += "\n\n" + chunk
        out_parts.append(combined)
        last = m.end()
    out_parts.append(wt[last:])
    return "".join(out_parts), False


def html_to_blocks(raw_html: str) -> list[tuple[str, Any]]:
    """Fallback HTML->blocks converter for `action=parse`."""
    s = re.sub(r"<style\b[^>]*>.*?</style>", "", raw_html, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(r"<script\b[^>]*>.*?</script>", "", s, flags=re.DOTALL | re.IGNORECASE)
    s = re.sub(
        r"<div[^>]*class=\"[^\"]*(?:wst-header|ws-noexport|noprint|printfooter|catlinks|mw-editsection|toc|licenseContainer)[^\"]*\"[^>]*>.*?</div>",
        "",
        s,
        flags=re.DOTALL | re.IGNORECASE,
    )
    s = re.sub(
        r"<table[^>]*class=\"[^\"]*(?:headertemplate|footertemplate|wst-header|licensetpl)[^\"]*\"[^>]*>.*?</table>",
        "",
        s,
        flags=re.DOTALL | re.IGNORECASE,
    )
    s = re.sub(
        r"<span[^>]*class=\"[^\"]*(?:pagenum|mw-editsection|ws-pagenum)[^\"]*\"[^>]*>.*?</span>",
        "",
        s,
        flags=re.DOTALL | re.IGNORECASE,
    )
    s = re.sub(r"<sup[^>]*class=\"reference\"[^>]*>.*?</sup>", "", s, flags=re.DOTALL | re.IGNORECASE)

    blocks: list[tuple[str, Any]] = []
    token_re = re.compile(
        r"(<div[^>]*class=\"[^\"]*\bpoem\b[^\"]*\"[^>]*>.*?</div>)"
        r"|(<(?:p|blockquote|h[2-4]|li|dd|dt)\b[^>]*>.*?</(?:p|blockquote|h[2-4]|li|dd|dt)>)",
        flags=re.DOTALL | re.IGNORECASE,
    )
    bad_phrases = (
        "this work is in the public domain",
        "retrieved from",
        "sister projects",
        "layout 2",
        "text quality",
        "wikisource",
    )
    for m in token_re.finditer(s):
        poem_html = m.group(1)
        if poem_html:
            inner = re.sub(r"<br\s*/?>", "\n", poem_html, flags=re.IGNORECASE)
            inner = re.sub(r"</p>", "\n\n", inner, flags=re.IGNORECASE)
            inner = re.sub(r"<[^>]+>", "", inner)
            inner = html_mod.unescape(inner)
            for stanza in re.split(r"\n\s*\n", inner):
                lines = [re.sub(r"\s+", " ", ln).strip() for ln in stanza.splitlines()]
                lines = [ln for ln in lines if ln and not any(b in ln.lower() for b in bad_phrases)]
                if lines:
                    blocks.append(("lg", lines))
            continue

        prose_html = m.group(2)
        if prose_html:
            txt = re.sub(r"<[^>]+>", " ", prose_html)
            txt = html_mod.unescape(txt)
            txt = re.sub(r"\s+", " ", txt).strip()
            if not txt:
                continue
            if any(bad in txt.lower() for bad in bad_phrases):
                continue
            blocks.append(("p", txt))
    return blocks


def fetch_page_html(title: str) -> str:
    d = get_json({"action": "parse", "page": title, "prop": "text", "format": "json", "formatversion": "2"})
    return d.get("parse", {}).get("text", "")


def make_slug(page_title: str, used: set[str]) -> str:
    base = re.sub(r"[^a-z0-9]+", "-", page_title.lower()).strip("-")[:56]
    if not base:
        base = "work"
    slug = base
    if slug in used:
        h = hashlib.sha1(page_title.encode("utf-8")).hexdigest()[:6]
        slug = f"{base}-{h}"
    used.add(slug)
    return slug


def build_tei_xml(work: dict[str, Any], sections: list[tuple[str | None, list[tuple[str, Any]]]], source_url: str) -> str:
    title = xml_escape(work["clean_title"])
    author_el = f"\n        <author>{xml_escape(work['author'])}</author>" if work.get("author") else ""
    yr = work.get("pub_year")
    date_el = f'\n          <date when="{yr}">{yr}</date>' if yr is not None else ""
    qid_el = (
        f'\n  <standOff><listRelation><relation name="wikidata" active="{xml_escape(source_url)}" passive="http://www.wikidata.org/entity/{work["qid"]}"/></listRelation></standOff>'
        if work.get("qid")
        else ""
    )
    terms = GENRE_TEI_TERMS.get(work["genre"], ["Literature"])
    terms_xml = "\n          ".join(f"<term>{xml_escape(t)}</term>" for t in terms)

    div_type = "act" if work["genre"] == "drama" else ("poem" if work["genre"] == "poetry" else "chapter")
    divs: list[str] = []
    for head, blocks in sections:
        head_xml = f"\n        <head>{xml_escape(head)}</head>" if head else ""
        parts: list[str] = []
        for btype, payload in blocks:
            if btype == "lg":
                ls = "\n          ".join(f"<l>{xml_escape(ln)}</l>" for ln in payload)
                parts.append(f"<lg>\n          {ls}\n        </lg>")
            else:
                parts.append(f"<p>{xml_escape(payload)}</p>")
        if parts:
            body_inner = "\n        ".join(parts)
            divs.append(f'      <div type="{div_type}">{head_xml}\n        {body_inner}\n      </div>')
    body_xml = "\n".join(divs)

    return f"""<?xml version="1.0" encoding="UTF-8"?>
<TEI xml:lang="en" xmlns="http://www.tei-c.org/ns/1.0">
  <teiHeader>
    <fileDesc>
      <titleStmt>
        <title type="main">{title}</title>{author_el}
      </titleStmt>
      <publicationStmt>
        <publisher>English Wikisource</publisher>
        <availability status="free">
          <licence target="https://creativecommons.org/licenses/by-sa/4.0/">CC-BY-SA-4.0 / US Public Domain (proofread on English Wikisource)</licence>
        </availability>
      </publicationStmt>
      <sourceDesc>
        <bibl>{date_el}
          <ref target="{xml_escape(source_url)}">English Wikisource</ref>
        </bibl>
      </sourceDesc>
    </fileDesc>
    <profileDesc>
      <langUsage><language ident="en">English</language></langUsage>
      <textClass>
        <keywords>
          {terms_xml}
        </keywords>
      </textClass>
    </profileDesc>
  </teiHeader>{qid_el}
  <text>
    <body>
{body_xml}
    </body>
  </text>
</TEI>
"""


def count_block_words(sections: list[tuple[str | None, list[tuple[str, Any]]]]) -> int:
    total = 0
    for _, blocks in sections:
        for btype, payload in blocks:
            if btype == "lg":
                total += sum(len(ln.split()) for ln in payload)
            else:
                total += len(payload.split())
    return total


def mirror_one_work(
    work: dict[str, Any],
    slug: str,
    tei_dir: Path,
    reuse_dir: Path | None,
    max_subpages: int,
) -> dict[str, Any]:
    ptitle = work["page_title"]
    tei_path = tei_dir / f"{slug}.xml"
    source_url = "https://en.wikisource.org/wiki/" + urllib.parse.quote(ptitle.replace(" ", "_"))

    if tei_path.exists() and tei_path.stat().st_size > 200:
        return {"status": "cached", "slug": slug, "tei_path": tei_path, "source_url": source_url, "work": work}
    if reuse_dir is not None:
        old_p = reuse_dir / f"{slug}.xml"
        if old_p.exists() and old_p.stat().st_size > 200:
            tei_path.write_bytes(old_p.read_bytes())
            return {"status": "reused", "slug": slug, "tei_path": tei_path, "source_url": source_url, "work": work}

    subs: list[str] = work.get("subpages") or []
    leaf_pages: list[str] = []
    wt_map: dict[str, str] = {}

    if subs:
        if len(subs) > max_subpages:
            return {"status": "skip", "reason": f"too_many_top_subpages:{len(subs)}", "slug": slug, "work": work}
        wt_map = fetch_wikitext_map(subs)
        nested_to_fetch: list[str] = []
        for sp in subs:
            sp_wt = wt_map.get(sp, "")
            nested = extract_subpage_links(sp, sp_wt)
            if nested:
                leaf_pages.extend(nested)
                nested_to_fetch.extend(nested)
            else:
                leaf_pages.append(sp)
        if len(leaf_pages) > max_subpages:
            return {"status": "skip", "reason": f"too_many_leaf_subpages:{len(leaf_pages)}", "slug": slug, "work": work}
        if nested_to_fetch:
            wt_map.update(fetch_wikitext_map(nested_to_fetch))
    else:
        leaf_pages = [ptitle]
        if work.get("root_wikitext"):
            wt_map[ptitle] = work["root_wikitext"]
        else:
            wt_map = fetch_wikitext_map([ptitle])

    # Pre-fetch all ProofreadPage `Page:` pages needed across ALL chapters in one batched pass (50/req!)
    all_book_pages: list[str] = []
    for lp in leaf_pages:
        wt = wt_map.get(lp, "")
        if wt and "<pages" in wt.lower():
            specs, fb = _parse_pages_specs(wt)
            if not fb and specs:
                for _, idx, nums, _, _, _ in specs:
                    for n in nums:
                        all_book_pages.append(f"Page:{idx}/{n}")
    prefetched_pages = fetch_wikitext_map(all_book_pages) if all_book_pages else {}

    sections: list[tuple[str | None, list[tuple[str, Any]]]] = []
    for lp in leaf_pages:
        wt = wt_map.get(lp, "")
        blocks: list[tuple[str, Any]] = []
        needs_parse = False
        if wt:
            expanded, needs_parse = expand_pages_tags_locally(wt, prefetched_pages=prefetched_pages)
            if not needs_parse and expanded is not None:
                blocks = wikitext_to_blocks(expanded)
                if sum(len(p.split()) if t == "p" else sum(len(x.split()) for x in p) for t, p in blocks) < 40 and (
                    "{{:" in wt or "{{#lst" in wt.lower() or "<pages" in wt.lower()
                ):
                    needs_parse = True
        else:
            needs_parse = True

        if needs_parse:
            try:
                html = fetch_page_html(lp)
                blocks = html_to_blocks(html)
            except Exception:
                continue

        if blocks:
            head = lp.split("/", 1)[1].replace("/", " — ") if "/" in lp else None
            sections.append((head, blocks))

    wc = count_block_words(sections)
    min_w = GENRE_MIN_WORDS.get(work["genre"], 1500)
    if wc < min_w:
        return {"status": "skip", "reason": f"short_stub:{wc}w<{min_w}w", "slug": slug, "work": work}

    xml_str = build_tei_xml(work, sections, source_url)
    tmp_path = tei_dir / f".{slug}.xml.tmp"
    tmp_path.write_text(xml_str, encoding="utf-8")
    os.replace(tmp_path, tei_path)
    return {
        "status": "saved",
        "slug": slug,
        "tei_path": tei_path,
        "source_url": source_url,
        "work": work,
        "sections": len(sections),
        "words": wc,
    }


def main() -> None:
    ap = argparse.ArgumentParser(description="Mirror all English Wikisource literature into TEI P5 XML")
    ap.add_argument("--out-dir", type=Path, default=Path("corpora/tei-mirror/wikisource-literature"))
    ap.add_argument("--reuse-dir", type=Path, default=Path("corpora/tei-mirror/wikisource-pre1850/tei"))
    ap.add_argument("--genres", type=str, default="", help="Optional comma-separated genre subset")
    ap.add_argument("--workers", type=int, default=3, help="Concurrent API workers (rate-limited globally)")
    ap.add_argument("--rps", type=float, default=2.5, help="Global API requests per second cap")
    ap.add_argument("--max-subpages", type=int, default=200, help="Skip mega-anthologies above N subpages")
    ap.add_argument("--discover-only", action="store_true", help="Only run category discovery and save discovery.json")
    ap.add_argument("--refresh-discovery", action="store_true", help="Ignore cached discovery.json")
    ap.add_argument("--limit", type=int, default=0, help="Optional cap for testing")
    args = ap.parse_args()

    global LIMITER
    LIMITER = RateLimiter(args.rps)

    args.out_dir.mkdir(parents=True, exist_ok=True)
    tei_dir = args.out_dir / "tei"
    tei_dir.mkdir(parents=True, exist_ok=True)
    disc_path = args.out_dir / "discovery.json"
    skip_path = args.out_dir / "skipped.json"

    genres_filter = {g.strip() for g in args.genres.split(",") if g.strip()} or None

    if disc_path.exists() and not args.refresh_discovery:
        works: list[dict[str, Any]] = json.loads(disc_path.read_text(encoding="utf-8"))
        print(f"Loaded {len(works):,d} cached candidates from {disc_path}", flush=True)
        if genres_filter:
            works = [w for w in works if w["genre"] in genres_filter]
    else:
        works = discover_all_literature(genres_filter)
        disc_path.write_text(json.dumps(works, ensure_ascii=False), encoding="utf-8")

    if args.discover_only:
        return

    if args.limit > 0:
        works = works[: args.limit]

    skip_cache: dict[str, str] = {}
    if skip_path.exists():
        try:
            skip_cache = json.loads(skip_path.read_text(encoding="utf-8"))
        except Exception:
            skip_cache = {}

    used_slugs: set[str] = set()
    plan: list[tuple[dict[str, Any], str]] = []
    for w in works:
        slug = make_slug(w["page_title"], used_slugs)
        plan.append((w, slug))

    reuse_dir = args.reuse_dir if (args.reuse_dir and args.reuse_dir.exists()) else None
    manifest_entries: list[dict[str, Any]] = []
    counts = Counter()
    t0 = time.monotonic()

    todo: list[tuple[dict[str, Any], str]] = []
    for w, slug in plan:
        tei_path = tei_dir / f"{slug}.xml"
        source_url = "https://en.wikisource.org/wiki/" + urllib.parse.quote(w["page_title"].replace(" ", "_"))
        if tei_path.exists() and tei_path.stat().st_size > 200:
            counts["cached"] += 1
            manifest_entries.append(_make_manifest_entry(w, slug, tei_path, source_url))
        elif slug in skip_cache:
            counts["skip_cached"] += 1
        else:
            todo.append((w, slug))

    print(
        f"Mirroring {len(todo):,d} works ({counts['cached']:,d} cached, {counts['skip_cached']:,d} known skips) "
        f"with {args.workers} workers @ {args.rps:.1f} req/s...",
        flush=True,
    )

    done_n = 0
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.workers) as pool:
        futs = {
            pool.submit(mirror_one_work, w, slug, tei_dir, reuse_dir, args.max_subpages): (w, slug)
            for w, slug in todo
        }
        for fut in concurrent.futures.as_completed(futs):
            w, slug = futs[fut]
            done_n += 1
            try:
                res = fut.result()
            except Exception as e:
                counts["error"] += 1
                print(f"  [{done_n}/{len(todo)}] ERR {w['page_title'][:45]}: {e}", flush=True)
                continue

            st = res["status"]
            counts[st] += 1
            if st in ("saved", "cached", "reused"):
                manifest_entries.append(_make_manifest_entry(w, slug, res["tei_path"], res["source_url"]))
                if st == "saved" and (done_n <= 20 or done_n % 25 == 0):
                    elapsed = time.monotonic() - t0
                    rate = done_n / max(elapsed, 0.1)
                    print(
                        f"  [{done_n:,d}/{len(todo):,d}] SAVED [{w['genre'][:6]}] {w['page_title'][:38]:38s} "
                        f"({str(w.get('pub_year') or '????'):4s}) | {res['sections']}s, {res['words']:,d}w "
                        f"({rate:.2f} works/s)",
                        flush=True,
                    )
            else:
                skip_cache[slug] = res.get("reason", "skipped")

            if done_n % 50 == 0:
                skip_path.write_text(json.dumps(skip_cache, ensure_ascii=False, indent=2), encoding="utf-8")
                _write_manifest(args.out_dir / "manifest.json", manifest_entries)

    skip_path.write_text(json.dumps(skip_cache, ensure_ascii=False, indent=2), encoding="utf-8")
    manifest_entries.sort(key=lambda e: e["source_record_id"])
    manifest_path = args.out_dir / "manifest.json"
    _write_manifest(manifest_path, manifest_entries)

    by_genre = Counter()
    slug_to_genre = {slug: w["genre"] for w, slug in plan}
    for e in manifest_entries:
        by_genre[slug_to_genre.get(e["source_record_id"], "unknown")] += 1

    print(
        f"\nWikisource literature mirror complete: {len(manifest_entries):,d} TEI works ready in {manifest_path} "
        f"(saved={counts['saved']:,d}, reused={counts['reused']:,d}, cached={counts['cached']:,d}, "
        f"skipped={counts['skip'] + counts['skip_cached']:,d}, errors={counts['error']:,d})",
        flush=True,
    )
    for g, cnt in by_genre.most_common():
        print(f"  {g:24s}: {cnt:6,d} TEI works", flush=True)


def _make_manifest_entry(work: dict[str, Any], slug: str, tei_path: Path, source_url: str) -> dict[str, Any]:
    return {
        "source_id": "wikisource",
        "source_record_id": slug,
        "manifestation_id": f"wikisource:{slug}",
        "source_url": source_url,
        "issued_date": None,
        "tei_path": str(tei_path.resolve()),
        "header_path": None,
        "part_paths": [],
        "default_license_spdx": "CC-BY-SA-4.0",
        "wikidata_qid_override": work.get("qid"),
        "title_override": work["clean_title"],
        "author_override": work.get("author"),
        "language_override": "en",
        "original_pub_year_override": work.get("pub_year"),
    }


def _write_manifest(path: Path, entries: list[dict[str, Any]]) -> None:
    tmp = path.with_suffix(".json.tmp")
    tmp.write_text(json.dumps({"entries": entries}, indent=2), encoding="utf-8")
    os.replace(tmp, path)


if __name__ == "__main__":
    main()
