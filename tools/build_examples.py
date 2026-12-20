#!/usr/bin/env python3
"""Execute Jupyter notebooks in examples/ and export clean theme-aware HTML fragments
for crates/corpus-server/static/examples/<slug>.html.

Usage:
    nix develop .#examples --command python3 tools/build_examples.py
    nix develop .#examples --command python3 tools/build_examples.py austen-said-speech-and-fid
"""

from __future__ import annotations

import html
import json
import sys
from pathlib import Path

import mistune
import nbformat
from nbconvert.preprocessors import ExecutePreprocessor
from pygments import highlight
from pygments.formatters import HtmlFormatter
from pygments.lexers import PythonLexer, get_lexer_by_name

REPO_ROOT = Path(__file__).resolve().parent.parent
EXAMPLES_DIR = REPO_ROOT / "examples"
OUT_HTML_DIR = REPO_ROOT / "crates" / "corpus-server" / "static" / "examples"

_md = mistune.create_markdown(
    escape=False,
    plugins=["table", "strikethrough", "url"],
)


def render_output(out: dict) -> str:
    otype = out.get("output_type")
    if otype == "stream":
        text = "".join(out.get("text", ""))
        if not text.strip():
            return ""
        return f'<pre class="nb-stdout">{html.escape(text)}</pre>'

    if otype in ("display_data", "execute_result"):
        data = out.get("data", {})
        if "image/png" in data:
            b64 = "".join(data["image/png"]).strip()
            return (
                '<figure class="nb-figure">'
                f'<img src="data:image/png;base64,{b64}" alt="Notebook chart output" loading="lazy"/>'
                "</figure>"
            )
        if "image/svg+xml" in data:
            svg = "".join(data["image/svg+xml"])
            return f'<figure class="nb-figure nb-svg">{svg}</figure>'
        if "text/html" in data:
            raw_html = "".join(data["text/html"])
            return f'<div class="nb-html-out">{raw_html}</div>'
        if "text/plain" in data:
            text = "".join(data["text/plain"])
            if text.strip() and not text.strip().startswith("<Figure "):
                return f'<pre class="nb-stdout">{html.escape(text)}</pre>'
        return ""

    if otype == "error":
        ename = html.escape(out.get("ename", "Error"))
        evalue = html.escape(out.get("evalue", ""))
        return f'<pre class="nb-error">{ename}: {evalue}</pre>'

    return ""


def export_notebook_html(nb: nbformat.NotebookNode) -> str:
    parts: list[str] = ['<article class="nb-article">']
    for idx, cell in enumerate(nb.cells):
        ctype = cell.get("cell_type")
        source = "".join(cell.get("source", ""))
        if ctype == "markdown":
            if not source.strip():
                continue
            rendered = _md(source)
            parts.append(f'<section class="nb-markdown">{rendered}</section>')
        elif ctype == "code":
            code_html = ""
            if source.strip():
                escaped = html.escape(source)
                exec_cnt = cell.get("execution_count")
                badge = f"In [{exec_cnt}]" if exec_cnt is not None else f"Code {idx + 1}"
                code_html = (
                    '<details class="nb-code-wrap" open>'
                    f'<summary class="nb-code-header"><span>{badge}</span>'
                    '<button type="button" class="copy-btn" onclick="event.preventDefault(); copySnippet(this)">Copy</button>'
                    "</summary>"
                    '<div class="code-block">'
                    f'<pre><code class="language-python">{escaped}</code></pre>'
                    "</div>"
                    "</details>"
                )
            out_parts = [render_output(o) for o in cell.get("outputs", [])]
            out_html = "\n".join(p for p in out_parts if p)
            if code_html or out_html:
                parts.append(f'<section class="nb-cell">{code_html}{out_html}</section>')
    parts.append("</article>")
    return "\n".join(parts)


def build_one(nb_path: Path, execute: bool = True) -> None:
    print(f"Building {nb_path.name} (execute={execute})...", flush=True)
    nb = nbformat.read(nb_path, as_version=4)
    if execute:
        ep = ExecutePreprocessor(timeout=300, kernel_name="python3")
        ep.preprocess(nb, {"metadata": {"path": str(REPO_ROOT)}})
        nbformat.write(nb, nb_path)

    OUT_HTML_DIR.mkdir(parents=True, exist_ok=True)
    out_html = OUT_HTML_DIR / f"{nb_path.stem}.html"
    fragment = export_notebook_html(nb)
    out_html.write_text(fragment, encoding="utf-8")
    print(f"  Wrote {out_html} ({len(fragment):,} bytes)", flush=True)


def main() -> None:
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    no_exec = "--no-execute" in sys.argv[1:]
    if args:
        targets = [EXAMPLES_DIR / (a if a.endswith(".ipynb") else f"{a}.ipynb") for a in args]
    else:
        targets = sorted(EXAMPLES_DIR.glob("*.ipynb"))
    if not targets:
        print("No notebooks found in examples/", file=sys.stderr)
        sys.exit(1)
    for nb_path in targets:
        build_one(nb_path, execute=not no_exec)


if __name__ == "__main__":
    main()
