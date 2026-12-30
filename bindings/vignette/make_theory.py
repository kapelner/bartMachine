#!/usr/bin/env python3
"""Writes theory.md, the parts of R's vignette that do not depend on the language (the overview of BART and the appendix on the
Metropolis-Hastings steps), as Markdown with $...$ math, for the vignettes of the other languages: python3 make_theory.py

Needs pandoc. Equations keep the numbers of R's vignette; references to sections of R's vignette become their titles; citations are rendered
from its bibliography. Run it again when those parts of R/vignettes/bartMachine.Rnw change; do not edit theory.md by hand."""
import re
import subprocess
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
RNW = HERE.parent.parent / "R" / "vignettes" / "bartMachine.Rnw"
BIB = RNW.parent / "v70i04.bib"
text = RNW.read_text()
lines = text.split("\n")

# numbers of the numbered equations (bneqn), in the order of the document; titles of the sections
eq_number, n = {}, 0
document = text[text.index("\\section{Introduction}"):]  # without the definition of \\bneqn, which is no equation
for m in re.finditer(r"\\begin\{eqnarray\}|\\bneqn|\\begin\{equation\}|\\label\{(eq:[^}]*)\}", document):
    if m.group(1) is None:
        n += 1
    else:
        eq_number[m.group(1)] = n
titles = {}
for m in re.finditer(r"\\(?:sub)*section\*?\{((?:[^{}]|\{[^{}]*\})*)\}\s*\\label\{([^}]*)\}", text):
    titles[m.group(2)] = re.sub(r"\\pkg\{([^}]*)\}", r"\1", m.group(1))


def find(pattern):
    return next(i for i, l in enumerate(lines) if re.match(pattern, l))


overview = find(r"\\section\{Overview of BART\}")
body = lines[overview:next(i for i in range(overview + 1, len(lines)) if lines[i].startswith("\\section"))]  # up to the next section, whatever its title
body += lines[find(r"\\section\{Sampling to Modify Tree Structure\}"):find(r"\\end\{appendix\}")]
body = "\n".join(body)
body = re.sub(r"\\ref\{(eq:[^}]*)\}", lambda m: f"({eq_number[m.group(1)]})", body)
body = re.sub(r"\\ref\{([^}]*)\}", lambda m: "\\emph{" + titles.get(m.group(1), m.group(1)) + "}", body)
body = re.sub(r"\\label\{(eq:[^}]*)\}", lambda m: f"\\tag{{{eq_number[m.group(1)]}}}", body)
body = re.sub(r"\\label\{[^}]*\}", "", body)
macros = "\n".join(l for l in lines if re.match(r"\\(re)?newcommand|\\def|\\DeclareMathOperator", l))
with tempfile.NamedTemporaryFile("w", suffix=".tex", delete=False) as f:
    f.write(macros + "\n\\begin{document}\n" + body + "\n\\end{document}\n")
md = subprocess.run(["pandoc", "-f", "latex", "-t", "markdown-citations+tex_math_dollars-raw_tex-raw_attribute-header_attributes-bracketed_spans"
                     "-native_spans-fenced_divs-native_divs", "--citeproc", "--bibliography", str(BIB), "--wrap=none", f.name],
                    capture_output=True, text=True, check=True).stdout
md = re.sub(r"\s*\$\$(.*?)\$\$\s*", lambda m: "\n\n$$" + m.group(1).strip("\n") + "$$\n\n", md, flags=re.S)  # display math on its own lines
md = re.sub(r"^</?div[^>]*>\s*$", "", md, flags=re.M)


def tag_after_aligned(m):
    """MathJax refuses \\tag inside an aligned environment (LaTeX too), so an equation's number goes after \\end{aligned}"""
    body = m.group(1)
    tags = re.findall(r"\\tag\{[^}]*\}", body)
    if not tags or "\\end{aligned}" not in body:
        return m.group(0)
    body = re.sub(r"[ \t]*\\tag\{[^}]*\}[ \t]*\n?", "", body)
    return "$$" + body.replace("\\end{aligned}", "\\end{aligned}" + "".join(tags)) + "$$"


md = re.sub(r"\$\$(.*?)\$\$", tag_after_aligned, md, flags=re.S)
md = re.sub(r"<span[^>]*>(.*?)</span>", r"\1", md)
md = re.sub(r"\n\nAlbert, J", "\n\n## References\n\nAlbert, J", md, count=1)
md = re.sub(r"\n{3,}", "\n\n", md)
md = md.replace("# The **bartMachine** Package\n", "")
head = ("<!-- Made by bindings/vignette/make_theory.py from R/vignettes/bartMachine.Rnw: do not edit. Equation numbers are those of R's "
        "vignette; sections named in quotes are sections of the vignette. -->\n\n")
(HERE / "theory.md").write_text(head + md.strip() + "\n")
print(f"theory.md: {md.count(chr(10))} lines, {md.count('$$') // 2} displayed equations, {len(eq_number)} numbered in R's vignette")
