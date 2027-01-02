#!/usr/bin/env python3
"""Writes calibration.md, the section "Calibration and Other Packages" of R's vignette, and references.md, the works that it cites, as Markdown,
for the vignettes of the other languages: python3 make_calibration.py

The study concerns the engine, which every language shares, so the section is the same in every vignette: scripts/vignette/vignette_source.py puts
calibration.md in the place of the line <!-- include calibration.md --> of vignette.src.md. Needs pandoc. Tables become pipe tables with plain text
(a table of LaTeX with two rows of headings gets one), their math as Unicode; references to sections become their titles; citations are rendered
as text. Run it again when that section or a citation of R/vignettes/bartMachine.Rnw changes, then `vignette_source.py assemble`; do not edit
the two files by hand."""
import re
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
RNW = ROOT / "R" / "vignettes" / "bartMachine.Rnw"
sys.path.insert(0, str(ROOT / "scripts" / "vignette"))
from vignette_source import tex_to_text  # noqa: E402

text = RNW.read_text()
start, end = text.index("\\section{Calibration and Other Packages}"), text.index("\\section{Interoperability}")
body = re.sub(r"^%.*\n", "", text[start:end], flags=re.M)
# the titles of the vignettes of the other languages where they differ from R's
TITLES = {"sec:extensions": "Extensions of the model", "sec:wrappers": "Models built on the fits", "subsec:chains": "Multiple chains", "sec:languages": "Other languages",
          "subsec:cov_prior": "Informed prior information on covariates", "subsec:causal": "Causal effects"}
titles = {m[2]: re.sub(r"\\(?:pkg|proglang)\{([^}]*)\}", r"\1", m[1])
          for m in re.finditer(r"\\(?:sub)*section(?:\[[^\]]*\])?\{((?:[^{}]|\{[^{}]*\})*)\}((?:\\label\{[^}]*\})+)", text)}
title_of = {label: title for labels, title in titles.items() for label in re.findall(r"\\label\{([^}]*)\}", labels)} | TITLES
numbers = {label: j + 1 for j, label in enumerate(re.findall(r"\\label\{(tab:[^}]*)\}", body))}

MACROS = [(r"\\cprob\{([^{}]*)\}\{([^{}]*)\}", r"P(\1 | \2)"), (r"\\prob\{([^{}]*)\}", r"P(\1)"), (r"\\x\b", "x"), (r"\\sigsq(?:mu)?\b", r"\\sigma^2"),
          (r"\\geq?\b", "≥"), (r"\\leq?\b", "≤"), (r"\{,\}", ",")]


def plain(tex):
    """The text of a table's cell or a caption's math"""
    for pattern, replacement in MACROS:
        tex = re.sub(pattern, replacement, tex)
    return tex_to_text(tex)


def sentence(title):
    """R's titles have capitals, those of the other vignettes only the first letter"""
    words = title.split(" ")
    return " ".join([words[0]] + [w if w == "Python" else w.lower() for w in words[1:]])


def cell(tex):
    tex = re.sub(r"\$([^$]*)\$", lambda m: plain(m[1]), tex.strip())
    tex = re.sub(r"\\q?quad\b\s*", "– ", tex)
    for _ in range(3):
        tex = re.sub(r"\\(?:pkg|proglang|texttt|code|textbf|emph|textit)\{((?:[^{}]|\{[^{}]*\})*)\}", r"\1", tex)
    tex = re.sub(r"\\qu\{([^{}]*)\}", r'"\1"', tex)
    return tex.replace("\\_", "_").replace("\\%", "%").replace("{,}", ",").replace("--", "–").replace("~", " ").replace("|", "\\|").strip()


def row(line):
    """The cells of a row; the text of a \\multicolumn stands in the first of its columns, the others have (None, text)"""
    cells = []
    for part in re.split(r"(?<!\\)&", line):
        m = re.match(r"\s*\\multicolumn\{(\d+)\}\{[^}]*\}\{(.*)\}\s*$", part, re.S)
        if m:
            cells += [cell(m[2])] + [(None, cell(m[2]))] * (int(m[1]) - 1)
        else:
            cells.append(cell(part))
    return cells


def table(m):
    block = m[0]
    label = re.search(r"\\label\{(tab:[^}]*)\}", block)[1]
    inner = re.search(r"\\begin\{tabular\}\{(?:[^{}]|\{[^{}]*\})*\}(.*?)\\end\{tabular\}", block, re.S)[1]
    caption = re.search(r"\\caption\{((?:[^{}]|\{(?:[^{}]|\{(?:[^{}]|\{[^{}]*\})*\})*\})*)\}", block, re.S)[1]
    parts = [[row(line) for line in re.split(r"\\\\", part) if line.strip()] for part in inner.split("\\hline") if part.strip()]
    width = max(len(r) for part in parts for r in part)
    heads = [""] * width
    for r in parts[0]:  # the rows of headings, one above the other, as one
        for j, c in enumerate(r):
            c = c[1] if isinstance(c, tuple) else c
            heads[j] = f"{heads[j]} {c}".strip()
    out = ["| " + " | ".join(heads) + " |", "|" + "---|" * width]
    for r in (r for part in parts[1:] for r in part):
        cells = ["" if isinstance(c, tuple) else c for c in r] + [""] * (width - len(r))
        if sum(isinstance(c, tuple) for c in r) >= width - 1:  # a heading within the table
            cells[0] = f"**{cells[0]}**"
        out.append("| " + " | ".join(cells) + " |")
    tables.append("\n".join(out))
    return f"\n\nTABLE{len(tables) - 1}TABLE\n\n\\textbf{{Table {numbers[label]}.}} {caption}\n\n"


tables = []
body = re.sub(r"\\begin\{table\}.*?\\end\{table\}", table, body, flags=re.S)
body = re.sub(r"Tables?~\\ref\{(tab:[^}]*)\} and~\\ref\{(tab:[^}]*)\}", lambda m: f"Tables {numbers[m[1]]} and {numbers[m[2]]}", body)
body = re.sub(r"Table~\\ref\{(tab:[^}]*)\}", lambda m: f"Table {numbers[m[1]]}", body)
body = re.sub(r"(?:Sections?|and)~\\ref\{([^}]*)\}", lambda m: ("and " if m[0].startswith("and") else "") + "\\emph{" + sentence(title_of[m[1]]) + "}", body)
assert "\\ref" not in body, re.findall(r".{40}\\ref\{[^}]*\}", body)
body = re.sub(r"\\label\{[^}]*\}", "", body)
body = re.sub(r"\\(pkg|proglang)\{([^}]*)\}", r"\2", body)
body = re.sub(r"\\(sub)*section\[[^\]]*\]", lambda m: m[0].split("[")[0], body)
macros = "\n".join(line for line in text.split("\n") if re.match(r"\\(re)?newcommand|\\def|\\DeclareMathOperator", line) and "\\renewcommand{\\_}" not in line)


def pandoc(content, *options):
    with tempfile.NamedTemporaryFile("w", suffix=".tex", delete=False) as f:
        f.write(macros + "\n\\begin{document}\n" + content + "\n\\end{document}\n")
    out = subprocess.run(["pandoc", "-f", "latex", "-t", "markdown-citations+tex_math_dollars-raw_tex-raw_attribute-header_attributes-bracketed_spans"
                          "-native_spans-fenced_divs-native_divs-smart", "--citeproc", "--bibliography", str(RNW.parent / "v70i04.bib"), "--wrap=none",
                          *options, f.name], capture_output=True, text=True, check=True).stdout
    Path(f.name).unlink()
    return out.replace("’", "'").replace("“", '"').replace("”", '"')  # as in the rest of the vignettes


md = pandoc(body, "--metadata=suppress-bibliography:true")
md = re.sub(r"^TABLE(\d+)TABLE$", lambda m: tables[int(m[1])], md, flags=re.M)
md = re.sub(r"^-   ", "- ", md, flags=re.M)
md = re.sub(r"^    (?=\S)", "  ", md, flags=re.M)
md = re.sub(r"\n{3,}", "\n\n", md)
md = re.sub(r"^(#+ )(.*)$", lambda m: m[1] + sentence(m[2]), md, flags=re.M)
md = re.sub(r"\\mathbb\{P\}\\left\(([^$]*?)~\|~([^$]*?)\\right\)", r"P(\1 \\mid \2)", md)
md = md.split("\n", 1)[1]  # the title is a heading of vignette.src.md, as DocC and the others have their own levels
(HERE / "calibration.md").write_text("<!-- Made by bindings/vignette/make_calibration.py from R/vignettes/bartMachine.Rnw: do not edit. -->\n" + md.strip("\n") + "\n")
print(f"calibration.md: {md.count(chr(10))} lines, {len(tables)} tables")

keys = sorted({key.strip() for group in re.findall(r"\\cite\w*\*?(?:\[[^\]]*\])*\{([^}]*)\}", re.sub(r"^%.*\n", "", text, flags=re.M)) for key in group.split(",")})
references = pandoc("\\nocite{" + ",".join(keys) + "}")
(HERE / "references.md").write_text("<!-- Made by bindings/vignette/make_calibration.py from R/vignettes/bartMachine.Rnw and v70i04.bib: do not edit. -->\n"
                                    + re.sub(r"\n{3,}", "\n\n", re.sub(r"^</?div.*$", "", references, flags=re.M)).strip("\n") + "\n")
print(f"references.md: {len(keys)} works")
