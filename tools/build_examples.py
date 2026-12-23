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
_HEADING_RE = re.compile(r"<(h[23])>(.*?)</\1>", flags=re.S | re.I)
_H1_RE = re.compile(r"(<h1[^>]*>.*?</h1>)", flags=re.S | re.I)
_TAG_STRIP_RE = re.compile(r"<[^>]+>")


def _slugify_heading(inner_html: str, used: set[str]) -> str:
    plain = html.unescape(_TAG_STRIP_RE.sub("", inner_html)).strip().lower()
    slug = re.sub(r"[^a-z0-9]+", "-", plain).strip("-") or "section"
    base = slug
    n = 2
    while slug in used:
        slug = f"{base}-{n}"
        n += 1
    used.add(slug)
    return slug


def _sanitize_math(expr: str) -> str:
    # TeX treats '@' as a letter inside control sequences (\makeatletter), so \Delta@250
    # fails to parse in KaTeX; normalize to standard subscript notation \Delta_{250}.
    return re.sub(r"\\Delta@([0-9]+)", r"\\Delta_{\1}", expr)


def render_markdown_with_math(source: str) -> str:
    """Protect LaTeX $$...$$ and $...$ spans from Mistune so underscores/backslashes
    survive verbatim for KaTeX auto-render."""
    stash: list[str] = []

    def _stash_display(m: re.Match[str]) -> str:
        idx = len(stash)
        stash.append(f"\\[{_sanitize_math(m.group(1))}\\]")
        return f"@@MATHBLOCK{idx}@@"

    def _stash_inline(m: re.Match[str]) -> str:
        idx = len(stash)
        stash.append(f"\\({_sanitize_math(m.group(1))}\\)")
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
                f'<div class="nb-plotly-wrap" style="position:relative;">'
                f'<div id="{div_id}" class="nb-plotly"></div>'
                f'<script>(function(){{'
                f'var spec={spec_json};'
                f'var layout=Object.assign({{autosize:true}},spec.layout||{{}});'
                f'var cfg=Object.assign({{responsive:true,displaylogo:false}},spec.config||{{}});'
                f'function getPxUnit(gd){{'
                f'var xa=gd._fullLayout&&gd._fullLayout.xaxis,ya=gd._fullLayout&&gd._fullLayout.yaxis;'
                f'if(!xa||!ya||!xa.range||!ya.range)return 0;'
                f'var pxX=xa._length/Math.max(1e-9,Math.abs(xa.range[1]-xa.range[0]));'
                f'var pxY=ya._length/Math.max(1e-9,Math.abs(ya.range[1]-ya.range[0]));'
                f'return Math.min(pxX,pxY);'
                f'}}'
                f'function syncPortraitHover(gd){{'
                f'if(!gd||!gd._fullLayout||!gd._fullLayout.meta||!gd._fullLayout.meta.portraitHoverScale)return;'
                f'var pxUnit=getPxUnit(gd);if(!pxUnit)return;'
                f'var idxs=[],sizes=[];'
                f'(gd.data||[]).forEach(function(tr,ti){{'
                f'if(tr.meta&&tr.meta.portraitDataSizes){{'
                f'var s=tr.meta.portraitDataSizes.map(function(ds,j){{'
                f'return ds>0?Math.max(20,Math.round(ds*pxUnit+8)):(tr.meta.baseSizes?tr.meta.baseSizes[j]:13);'
                f'}});'
                f'idxs.push(ti);sizes.push(s);'
                f'}}}});'
                f'if(idxs.length)Plotly.restyle(gd,{{"marker.size":sizes}},idxs);'
                f'}}'
                f'function installPortraitTooltip(gd){{'
                f'if(!document.getElementById("nb-portrait-tip-style")){{'
                f'var st=document.createElement("style");st.id="nb-portrait-tip-style";'
                f'st.textContent=".nb-portrait-chart .hoverlayer{{opacity:0!important;pointer-events:none!important;}}'
                f'.nb-portrait-tip{{position:absolute;z-index:30;pointer-events:none;display:none;max-width:320px;'
                f'background:rgba(255,255,255,0.97);color:#0f172a;border:1px solid #cbd5e1;border-left:4px solid #1d4ed8;'
                f'border-radius:8px;padding:9px 12px;font:12.5px/1.45 Inter,system-ui,-apple-system,sans-serif;'
                f'box-shadow:0 10px 26px rgba(15,23,42,0.16);backdrop-filter:blur(4px);}}'
                f'@media(prefers-color-scheme:dark){{.nb-portrait-tip{{background:rgba(15,23,42,0.96);color:#f1f5f9;border-color:#334155;box-shadow:0 10px 26px rgba(0,0,0,0.45);}}}}";'
                f'document.head.appendChild(st);'
                f'}}'
                f'gd.classList.add("nb-portrait-chart");'
                f'var wrap=gd.parentElement;'
                f'var tip=document.createElement("div");tip.className="nb-portrait-tip";wrap.appendChild(tip);'
                f'gd.on("plotly_hover",function(ev){{'
                f'if(!ev||!ev.points||!ev.points.length)return;'
                f'var pt=ev.points[0],tr=pt.data||{{}};'
                f'var htmlStr=pt.customdata||pt.text||"";'
                f'if(!htmlStr||typeof htmlStr!=="string"){{tip.style.display="none";return;}}'
                f'var accent=(tr.meta&&tr.meta.accentColor)||(tr.marker&&typeof tr.marker.color==="string"?tr.marker.color:"#1d4ed8");'
                f'tip.style.borderLeftColor=accent;tip.innerHTML=htmlStr;tip.style.display="block";'
                f'var xa=gd._fullLayout.xaxis,ya=gd._fullLayout.yaxis;'
                f'var cx=xa._offset+xa.l2p(pt.x),cy=ya._offset+ya.l2p(pt.y);'
                f'var ds=(tr.meta&&tr.meta.portraitDataSizes)?tr.meta.portraitDataSizes[pt.pointIndex]:0;'
                f'var pxUnit=getPxUnit(gd);'
                f'var rPx=ds>0?(ds*pxUnit)/2:9;'
                f'var gap=12,tw=tip.offsetWidth||280,th=tip.offsetHeight||120;'
                f'var cw=wrap.clientWidth||gd.clientWidth||900,ch=wrap.clientHeight||gd.clientHeight||700;'
                f'var left,top;'
                f'if(cx+rPx+gap+tw<=cw-8){{left=cx+rPx+gap;top=Math.max(8,Math.min(ch-th-8,cy-th/2));}}'
                f'else if(cx-rPx-gap-tw>=8){{left=cx-rPx-gap-tw;top=Math.max(8,Math.min(ch-th-8,cy-th/2));}}'
                f'else if(cy+rPx+gap+th<=ch-8){{left=Math.max(8,Math.min(cw-tw-8,cx-tw/2));top=cy+rPx+gap;}}'
                f'else{{left=Math.max(8,Math.min(cw-tw-8,cx-tw/2));top=Math.max(8,cy-rPx-gap-th);}}'
                f'tip.style.left=Math.round(left)+"px";tip.style.top=Math.round(top)+"px";'
                f'}});'
                f'gd.on("plotly_unhover",function(){{tip.style.display="none";}});'
                f'gd.on("plotly_relayout",function(){{tip.style.display="none";syncPortraitHover(gd);}});'
                f'}}'
                f'function render(){{if(window.Plotly){{Plotly.newPlot("{div_id}",spec.data||[],layout,cfg).then(function(gd){{'
                f'if(layout.meta&&layout.meta.portraitHoverScale){{'
                f'syncPortraitHover(gd);installPortraitTooltip(gd);'
                f'window.addEventListener("resize",function(){{syncPortraitHover(gd);}});'
                f'}}}});}}else{{setTimeout(render,50);}}}}'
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
    used_slugs: set[str] = set()
    toc_entries: list[tuple[str, str]] = []

    def _inject_heading_ids(rendered_html: str) -> str:
        def _repl(m: re.Match[str]) -> str:
            tag, inner = m.group(1).lower(), m.group(2)
            slug = _slugify_heading(inner, used_slugs)
            if tag == "h2":
                toc_entries.append((slug, inner.strip()))
            return f'<{tag} id="{slug}">{inner}</{tag}>'

        return _HEADING_RE.sub(_repl, rendered_html)

    for idx, cell in enumerate(nb.cells):
        ctype = cell.get("cell_type")
        source = "".join(cell.get("source", ""))
        if ctype == "markdown":
            if not source.strip():
                continue
            rendered = _inject_heading_ids(render_markdown_with_math(source))
            parts.append(f'<section class="nb-markdown">{rendered}</section>')
        elif ctype == "code":
            code_html = ""
            if source.strip():
                highlighted = highlight(source, _py_lexer, _pyg_fmt)
                exec_cnt = cell.get("execution_count")
                badge = f"In [{exec_cnt}]" if exec_cnt is not None else f"Code {idx + 1}"
                n_lines = len(source.strip().splitlines())
                line_label = "1 line" if n_lines == 1 else f"{n_lines} lines"
                code_html = (
                    '<details class="nb-code-wrap">'
                    '<summary class="nb-code-header">'
                    '<span class="nb-code-toggle">'
                    '<span class="nb-code-caret" aria-hidden="true">&#9656;</span>'
                    '<span class="nb-code-label-closed">Show code</span>'
                    '<span class="nb-code-label-open">Hide code</span>'
                    f'<span class="nb-code-meta">&middot; {badge} &middot; {line_label}</span>'
                    '</span>'
                    '<button type="button" class="copy-btn" onclick="event.preventDefault(); event.stopPropagation(); copySnippet(this)">Copy</button>'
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

    if len(toc_entries) >= 3:
        items_html = "".join(
            f'<li><a href="#{slug}">{label}</a></li>' for slug, label in toc_entries
        )
        toc_html = (
            '<nav class="nb-toc" aria-label="Contents">'
            '<div class="nb-toc-title">Sections</div>'
            f'<ol class="nb-toc-list">{items_html}</ol>'
            "</nav>"
        )
        # Insert directly after the opening <h1> in the first markdown cell when present
        inserted = False
        for i in range(1, len(parts)):
            if _H1_RE.search(parts[i]):
                parts[i] = _H1_RE.sub(r"\1" + toc_html, parts[i], count=1)
                inserted = True
                break
        if not inserted:
            parts.insert(1, toc_html)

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
