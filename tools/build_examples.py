#!/usr/bin/env python3
"""Execute Jupyter notebooks in examples/ and export clean, theme-aware HTML fragments
with Pygments syntax highlighting and interactive Plotly charts for
crates/corpus-server/static/examples/<slug>.html.

Usage:
    nix develop .#examples --command python3 tools/build_examples.py
    nix develop .#examples --command python3 tools/build_examples.py no-thoroughfare-stylometry
"""

from __future__ import annotations

import base64
import html
import json
import re
import sys
from pathlib import Path

import mistune
import nbformat
import numpy as np
from nbconvert.preprocessors import ExecutePreprocessor
from pygments import highlight
from pygments.formatters import HtmlFormatter
from pygments.lexers import PythonLexer

REPO_ROOT = Path(__file__).resolve().parent.parent
EXAMPLES_DIR = REPO_ROOT / "examples"
OUT_HTML_DIR = REPO_ROOT / "crates" / "corpus-server" / "static" / "examples"

_md = mistune.create_markdown(
    escape=False,
    plugins=["table", "strikethrough", "url"],
)
_py_lexer = PythonLexer()
_pyg_fmt = HtmlFormatter(nowrap=True)

_DISPLAY_MATH_RE = re.compile(r"\$\$(.+?)\$\$", flags=re.S)
_INLINE_MATH_RE = re.compile(r"(?<!\$)\$(?!\$)([^$\n]+?)(?<!\$)\$(?!\$)")


def render_markdown_with_math(source: str) -> str:
    """Protect LaTeX $$...$$ and $...$ spans from Mistune so underscores/backslashes
    survive verbatim for KaTeX auto-render."""
    stash: list[str] = []

    def _stash_display(m: re.Match[str]) -> str:
        idx = len(stash)
        stash.append(f"\\[{m.group(1)}\\]")
        return f"@@MATHBLOCK{idx}@@"

    def _stash_inline(m: re.Match[str]) -> str:
        idx = len(stash)
        stash.append(f"\\({m.group(1)}\\)")
        return f"@@MATHINLINE{idx}@@"

    protected = _DISPLAY_MATH_RE.sub(_stash_display, source)
    protected = _INLINE_MATH_RE.sub(_stash_inline, protected)
    rendered = _md(protected)
    for idx, tex in enumerate(stash):
        rendered = rendered.replace(f"@@MATHBLOCK{idx}@@", html.escape(tex))
        rendered = rendered.replace(f"@@MATHINLINE{idx}@@", html.escape(tex))
    return rendered


def _decode_plotly_bdata(obj):
    """Recursively decode Plotly 6 typed-array dicts ({dtype, bdata}) into plain JSON lists
    so charts render cleanly across all Plotly.js versions."""
    if isinstance(obj, dict):
        if "bdata" in obj and "dtype" in obj and len(obj) <= 3:
            arr = np.frombuffer(base64.b64decode(obj["bdata"]), dtype=np.dtype(obj["dtype"]))
            if "shape" in obj:
                shape = tuple(int(s.strip()) for s in str(obj["shape"]).split(","))
                arr = arr.reshape(shape)
            return arr.tolist()
        return {k: _decode_plotly_bdata(v) for k, v in obj.items()}
    if isinstance(obj, list):
        return [_decode_plotly_bdata(v) for v in obj]
    return obj


def render_output(out: dict, plot_counter: list[int]) -> str:
    otype = out.get("output_type")
    if otype == "stream":
        text = "".join(out.get("text", ""))
        if not text.strip():
            return ""
        return f'<pre class="nb-stdout">{html.escape(text)}</pre>'

    if otype in ("display_data", "execute_result"):
        data = out.get("data", {})
        if "application/vnd.plotly.v1+json" in data:
            plot_counter[0] += 1
            div_id = f"nb-plotly-{plot_counter[0]}"
            spec = _decode_plotly_bdata(data["application/vnd.plotly.v1+json"])
            # Avoid closing </script> inside JSON payloads
            spec_json = json.dumps(spec, separators=(",", ":")).replace("</", "<\\/")
            return (
                f'<div class="nb-plotly-wrap">'
                f'<div id="{div_id}" class="nb-plotly"></div>'
                f'<script>(function(){{'
                f'var spec={spec_json};'
                f'var layout=Object.assign({{autosize:true}},spec.layout||{{}});'
                f'var cfg=Object.assign({{responsive:true,displaylogo:false}},spec.config||{{}});'
                f'function render(){{if(window.Plotly){{Plotly.newPlot("{div_id}",spec.data||[],layout,cfg);}}else{{setTimeout(render,50);}}}}'
                f'if(document.readyState==="loading"){{document.addEventListener("DOMContentLoaded",render);}}else{{render();}}'
                f'}})();</script>'
                f'</div>'
            )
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
    plot_counter = [0]
    for idx, cell in enumerate(nb.cells):
        ctype = cell.get("cell_type")
        source = "".join(cell.get("source", ""))
        if ctype == "markdown":
            if not source.strip():
                continue
            rendered = render_markdown_with_math(source)
            parts.append(f'<section class="nb-markdown">{rendered}</section>')
        elif ctype == "code":
            code_html = ""
            if source.strip():
                highlighted = highlight(source, _py_lexer, _pyg_fmt)
                exec_cnt = cell.get("execution_count")
                badge = f"In [{exec_cnt}]" if exec_cnt is not None else f"Code {idx + 1}"
                code_html = (
                    '<details class="nb-code-wrap" open>'
                    f'<summary class="nb-code-header"><span>{badge}</span>'
                    '<button type="button" class="copy-btn" onclick="event.preventDefault(); copySnippet(this)">Copy</button>'
                    "</summary>"
                    '<div class="code-block">'
                    f'<pre class="pyg"><code class="pyg-code">{highlighted}</code></pre>'
                    "</div>"
                    "</details>"
                )
            out_parts = [render_output(o, plot_counter) for o in cell.get("outputs", [])]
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
