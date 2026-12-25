#!/usr/bin/env python3
"""Places the SVG figures of the rendered page in the page itself, so that their text uses the page's typeface."""
import base64
import os
import re
import sys
from pathlib import Path

IMG = re.compile(r'<img\b([^>]*?)\bsrc="data:image/svg\+xml;base64,([^"]+)"([^>]*)>', re.S)
ATTR = lambda name: re.compile(r'\b' + name + r'="([^"]*)"')


def inline_one(svg: str, n: int, alt: str, cls: str, style: str) -> str:
    svg = re.sub(r"<\?xml[^>]*\?>", "", svg)
    svg = re.sub(r"<!DOCTYPE[^>]*>", "", svg).strip()
    svg = re.sub(r"@font-face\s*\{[^{}]*\}", "", svg)
    svg = re.sub(r"<style\b[^>]*>\s*(?:<!\[CDATA\[\s*\]\]>)?\s*</style>", "", svg)
    p = f"arcfig{n}-"
    svg = re.sub(r"""\bid=(['"])""", lambda m: f"id={m.group(1)}{p}", svg)
    svg = svg.replace("url(#", f"url(#{p}")
    svg = re.sub(r"""\b((?:xlink:)?href)=(['"])#""", lambda m: f"{m.group(1)}={m.group(2)}#{p}", svg)
    alt_q = alt.replace("&", "&amp;").replace("'", "&#39;").replace('"', "&quot;")
    st = "width:100%;height:auto;display:block;" + style

    def root(m):
        attrs = re.sub(r"""\s(width|height)=(['"])[^'"]*\2""", "", m.group(1))
        return f"<svg{attrs} role='img' aria-label='{alt_q}' class='{cls} arc-inline-svg' style='{st}'>"
    return re.sub(r"<svg\b([^>]*)>", root, svg, count=1)

_LB = re.compile(r'<a href="(?!#arcfigbox)([^"]*)"((?:[^>"]|"[^"]*")*\bclass="[^"]*\blightbox\b[^"]*"(?:[^>"]|"[^"]*")*)>\s*'
                 r'(<svg\b(?:(?!</a>).)*</svg>)(\s*)</a>', re.S)


def fix_lightbox(s: str) -> tuple[str, int]:
    start = len(re.findall(r'id="arcfigbox-\d+"', s))
    n = 0

    def rep(m):
        nonlocal n
        n += 1
        k = start + n
        return (f'<a href="#arcfigbox-{k}" data-type="inline" data-width="95vw" data-height="auto"{m.group(2)}>'
                f'<span id="arcfigbox-{k}" style="display:block;background:#fff">{m.group(3)}</span></a>')
    s = _LB.sub(rep, s)
    if n and "ginlined-content>span>svg" not in s:
        s = s.replace("</head>", "<style>.ginlined-content>span>svg,.ginlined-content>svg{width:100%;height:auto;max-height:82vh}"
                      "</style></head>", 1)
    return s, n


def process(path: Path) -> int:
    s = path.read_text(encoding="utf-8")
    count = 0

    def rep(m):
        nonlocal count
        attrs = m.group(1) + " " + m.group(3)
        alt = (ATTR("alt").search(attrs) or [None, ""])[1]
        cls = (ATTR("class").search(attrs) or [None, ""])[1]
        style = (ATTR("style").search(attrs) or [None, ""])[1]
        try:
            svg = base64.b64decode(m.group(2)).decode("utf-8")
        except Exception:
            return m.group(0)
        count += 1
        return inline_one(svg, count, alt, cls, style)

    s2 = IMG.sub(rep, s)
    s2, nlb = fix_lightbox(s2)
    if count or nlb:
        path.write_text(s2, encoding="utf-8")
    return count


if __name__ == "__main__":
    files = sys.argv[1:] or [f for f in os.environ.get("QUARTO_PROJECT_OUTPUT_FILES", "").splitlines() if f.strip()]
    for f in files:
        p = Path(f)
        if p.suffix == ".html" and p.exists():
            print(f"inline_svg: {p.name}: {process(p)} SVG figures placed in the page")
