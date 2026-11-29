#!/usr/bin/env python3
"""house_style_normalize.py — ARC BPJS thematic-report house-style enforcer (idempotent).

Fixes two RECURRING render problems automatically so you never hand-fix them again:
  1) Em dash (—, U+2014) overuse → replace with comma. En dash (–, U+2013) is KEPT
     (it is the correct range glyph: A15–A19, 5–14, 2015–2024).
  2) Run-on numbered/lettered point-lists inside callout boxes (ktr-box/warn-box/
     data-box/def-box) → insert <br> before each "(1)/(2)/(a)/(b)…" marker so the
     points break onto their own lines (= visible numbering).

Run it on the .Rmd BEFORE every render:
    python3 house_style_normalize.py report.Rmd && Rscript -e 'rmarkdown::render("report.Rmd")'
Idempotent: running twice changes nothing.
"""
import re, sys

# Code regions must be left untouched: a comma-spacing rule that rewrites
# `big.mark=","` -> `big.mark=", "` silently corrupts number formatting
# (numbers render as "1, 234"). So we protect fenced ```...``` blocks and
# inline `...` spans, normalize ONLY the prose between them, then restore.
_FENCE = re.compile(r'^[ \t]*```.*?(?:\n```[ \t]*$|\Z)', re.DOTALL | re.MULTILINE)
_INLINE = re.compile(r'`[^`\n]*`')

def _prose_fixes(text: str) -> str:
    # 1) em dash -> comma (with optional surrounding spaces); tidy punctuation
    text = re.sub(r'\s*—\s*', ', ', text)
    text = re.sub(r',\s*,', ',', text)        # collapse ", ,"/",,"
    text = re.sub(r'\s+,', ',', text)         # no space before comma
    # ensure space after comma, EXCEPT between digits (English thousands
    # separator: "100,000" must stay intact, never "100, 000")
    text = re.sub(r',(?=[^\s\d])', ', ', text)
    return text

def normalize(text: str) -> str:
    # ---- protect code (fenced blocks + inline spans) with placeholders ----
    stash = []
    def hide(m):
        stash.append(m.group(0))
        return f'\x00{len(stash)-1}\x00'
    text = _FENCE.sub(hide, text)
    text = _INLINE.sub(hide, text)

    text = _prose_fixes(text)

    # 2) <br> before inline list markers, ONLY inside callout-box lines, idempotent.
    #    Matches a "(N)" / "(letter)" marker that follows real text and is not already
    #    preceded by <br> or '>'. Leaves already-formatted <b>(1)</b>/<br>(1) alone.
    marker = re.compile(r'(?<!<br>)(?<![>\s])\s+(\((?:[1-9]|[a-h])\))\s+')
    def fix(line: str) -> str:
        if 'box"' not in line:                # only callout divs carry class="…box"
            return line
        return marker.sub(r'<br>\1 ', line)
    text = '\n'.join(fix(l) for l in text.split('\n'))

    # ---- restore protected code verbatim ----
    text = re.sub(r'\x00(\d+)\x00', lambda m: stash[int(m.group(1))], text)
    return text

if __name__ == '__main__':
    if len(sys.argv) < 2:
        sys.exit('usage: house_style_normalize.py <file.Rmd> [more.Rmd ...]')
    for f in sys.argv[1:]:
        s = open(f, encoding='utf-8').read()
        out = normalize(s)
        if out != s:
            open(f, 'w', encoding='utf-8').write(out)
            print('normalized:', f)
        else:
            print('already clean:', f)
