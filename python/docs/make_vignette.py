"""Writes docs/vignette.ipynb, the counterpart of R's vignette (bartMachine/vignettes/bartMachine.Rnw), without outputs, from docs/vignette.src.md.

    python docs/make_vignette.py           # then docs/check_vignette.py runs it and compares its numbers with R's

docs/vignette.src.md is the vignette as Markdown; edit it, never the notebook. It becomes the notebook's cells, in order, numbered cell0, cell1, ...:

    ```python ... ```           a code cell. A line <!-- R: N --> right after it puts r_line N in the cell's metadata: the line of the block of
                                R's vignette whose numbers the cell prints (docs/check_vignette.py compares them by that line)
    <!-- theory overview -->    up to <!-- end theory overview -->: a markdown cell of the overview of BART, copied from bindings/vignette/theory.md
    <!-- theory appendix -->    up to <!-- end theory appendix -->: a markdown cell of the appendix, copied from the same file
    <!-- cell -->               ends a markdown cell, where two follow each other
    anything else               markdown; the lines between two of the above are one cell (blank lines at its ends dropped). Other fences (```)
                                stay in the markdown

The theory is never written by hand: the text between its markers in docs/vignette.src.md is replaced by the current theory.md each time (and the
file rewritten if it was out of date). The first line of docs/vignette.src.md, a comment that names this script, is not part of the vignette."""
import json
import re
from pathlib import Path

HERE = Path(__file__).resolve().parent
SOURCE = HERE / "vignette.src.md"
THEORY = (HERE.parent.parent / "bindings" / "vignette" / "theory.md").read_text()
_body = THEORY.split("-->", 1)[1]
_first, _appendix = _body.split("\n# Sampling to Modify Tree Structure", 1)
_appendix = "# Sampling to Modify Tree Structure" + _appendix
THEORY_OVERVIEW = _first.strip()
THEORY_APPENDIX = _appendix.strip()
PARTS = {
    "overview": "# Overview of BART\n\n" + THEORY_OVERVIEW.split("\n", 1)[1],
    "appendix": "# Appendix: " + THEORY_APPENDIX.split("\n", 1)[0].lstrip("# ") + "\n" + THEORY_APPENDIX.split("\n", 1)[1],
}
PART_BEGIN = re.compile(r"^<!-- theory (\w+) -->$")
R_LINE = re.compile(r"^<!-- R: (\d+) -->$")
CELL_BREAK = "<!-- cell -->"


def fill_theory(text):
    """The source with the current theory between its markers."""
    return re.sub(r"(?ms)^(<!-- theory (\w+) -->\n).*?^(<!-- end theory \2 -->)$", lambda m: m[1] + PARTS[m[2]].strip("\n") + "\n" + m[3], text)


HELPER = "<!-- helper -->"


def cells_of(text):
    lines = text.split("\n")
    # the header lines of the file (this script's, and that of scripts/vignette/vignette_source.py, which writes the file) are not prose
    while lines and lines[0].startswith("<!--") and ("make_vignette.py" in lines[0] or "vignette_source.py" in lines[0]):
        lines = lines[1:]
    cells, prose = [], []

    def md(source):
        cells.append({"cell_type": "markdown", "id": f"cell{len(cells)}", "metadata": {}, "source": source.strip("\n")})

    def end_prose():
        if "\n".join(prose).strip():
            md("\n".join(prose))
        prose.clear()

    i = 0
    while i < len(lines):
        line = lines[i]
        if line == "```python":
            # a line <!-- helper --> right before the block (code that reads data or records numbers, not a feature): the cell's tag
            # "helper", which the web page shows collapsed (scripts/vignette/build_language_pages.py); the line itself stays out
            helper = bool(prose) and prose[-1] == HELPER
            if helper:
                prose.pop()
            end_prose()
            j = lines.index("```", i + 1)
            source, metadata, i = "\n".join(lines[i + 1:j]), ({"tags": ["helper"]} if helper else {}), j + 1
            if i < len(lines) and R_LINE.match(lines[i]):
                metadata, i = {**metadata, "r_line": int(R_LINE.match(lines[i])[1])}, i + 1
            cells.append({"cell_type": "code", "id": f"cell{len(cells)}", "metadata": metadata, "execution_count": None, "outputs": [],
                          "source": source.strip("\n")})
            continue
        part = PART_BEGIN.match(line)
        if part:
            end_prose()
            end = lines.index(f"<!-- end theory {part[1]} -->", i + 1)
            md(PARTS[part[1]])
            i = end + 1
            continue
        if line == CELL_BREAK:
            end_prose()
        else:
            prose.append(line)
        i += 1
    end_prose()
    return cells


text = SOURCE.read_text()
filled = fill_theory(text)
if filled != text:
    SOURCE.write_text(filled)
    print("docs/vignette.src.md: theory updated from bindings/vignette/theory.md")
cells = cells_of(filled)
notebook = {
    "cells": cells,
    "metadata": {"kernelspec": {"display_name": "Python 3", "language": "python", "name": "python3"}, "language_info": {"name": "python"}},
    "nbformat": 4,
    "nbformat_minor": 5,
}
(HERE / "vignette.ipynb").write_text(json.dumps(notebook, indent=1) + "\n")
print(f"wrote docs/vignette.ipynb: {len(cells)} cells")
