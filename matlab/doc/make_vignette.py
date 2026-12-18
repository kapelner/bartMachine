"""Puts the overview of BART and the appendix of bindings/vignette/theory.md into doc/Vignette.m, as MATLAB publishing markup, between its lines
"% BEGIN THEORY overview ..." / "% END THEORY overview" and the same for "appendix". Run it whenever theory.md changes:

    python3 doc/make_vignette.py

Markdown headings become sections (%%; publishing has one level, so headings below the second become bold lines), paragraphs become comment
lines, display math becomes a paragraph "$$ ... $$" (MATLAB's LaTeX has no \\tag, so equation numbers follow the equation), emphasis becomes
publishing's _..._ and *...*."""
import re
import textwrap
from pathlib import Path

HERE = Path(__file__).resolve().parent
THEORY = HERE.parent.parent / "bindings" / "vignette" / "theory.md"
VIGNETTE = HERE / "Vignette.m"


def inline(text):
    """Emphasis and links of Markdown in publishing markup, outside of $...$"""
    parts = re.split(r"(\$[^$]+\$)", text)
    return "".join(math(part) if part.startswith("$") else inline_text(part) for part in parts)


def inline_text(text):
    text = re.sub(r"\*\*(.+?)\*\*", r"*\1*", text)
    text = re.sub(r"(?<![*\w])\*([^*\s][^*]*?)\*(?![*\w])", r"_\1_", text)
    text = re.sub(r"\[([^\]]+)\]\((https?://[^)]+)\)", r"<\2 \1>", text)
    return text


# MATLAB's LaTeX interpreter, by which publish renders equations, has core LaTeX only: no amsmath, amssymb or amsbsy
MATH = [
    (r"\\boldsymbol\{", r"\\mathbf{"),
    (r"\\text\{", r"\\mbox{"),
    (r"\\mathbb\{([A-Za-z])\}", r"\\mathrm{\1}"),
    (r"\\begin\{aligned\}", r"\\begin{array}{rcl}"),
    (r"\\end\{aligned\}", r"\\end{array}"),
    (r"\\dfrac\{", r"\\frac{"),
]


def math(text):
    for pattern, replacement in MATH:
        text = re.sub(pattern, replacement, text)
    return text


def markup(md):
    out = []
    for block in re.split(r"\n\s*\n", md.strip()):
        block = block.strip()
        if not block:
            continue
        if block.startswith("$$"):
            formula = " ".join(line.strip() for line in block.strip("$").split("\n") if line.strip())
            tag = re.search(r"\\tag\{([^}]*)\}", formula)
            formula = re.sub(r"\s*\\tag\{[^}]*\}\s*", " ", formula).strip()
            if tag:
                formula += rf" \qquad ({tag.group(1)})"
            out += ["%", "% $$" + globals()["math"](formula) + "$$"]
            continue
        heading = re.match(r"^(#+)\s+(.*)$", block)
        if heading:
            level, title = len(heading.group(1)), heading.group(2).strip()
            if level <= 2:
                out += ["", "%% " + title]
            else:
                out += ["%", "% *" + title + "*"]
            continue
        lines = block.split("\n")
        if all(re.match(r"^\s*(?:[-*]|\d+\.)\s", line) or line.startswith("  ") for line in lines):
            out.append("%")
            for line in lines:
                item = re.sub(r"^\s*(?:[-*]|\d+\.)\s+", "", line).strip()
                if re.match(r"^\s*(?:[-*]|\d+\.)\s", line):
                    out.append("% * " + inline(item))
                else:
                    out[-1] += " " + inline(item)
            out.append("%")
            continue
        paragraph = inline(" ".join(line.strip() for line in lines))
        out.append("%")
        out += ["% " + line for line in textwrap.wrap(paragraph, 140, break_long_words=False, break_on_hyphens=False)]
    # a section starts right after its %% line
    text = "\n".join(out).strip("\n")
    return re.sub(r"(%% [^\n]*)\n%\n", r"\1\n", text)


def main():
    body = THEORY.read_text().split("-->", 1)[1]
    overview, appendix = body.split("\n# Sampling to Modify Tree Structure", 1)
    parts = {
        "overview": markup(overview),
        "appendix": markup("# Appendix: Sampling to Modify Tree Structure" + appendix),
    }
    text = VIGNETTE.read_text()
    for name, content in parts.items():
        pattern = re.compile(rf"(% BEGIN THEORY {name}[^\n]*\n).*?(% END THEORY {name})", re.S)
        if not pattern.search(text):
            raise SystemExit(f"Vignette.m has no markers for the {name}")
        text = pattern.sub(lambda m: m.group(1) + content + "\n" + m.group(2), text)
    VIGNETTE.write_text(text)
    print("doc/Vignette.m: theory from bindings/vignette/theory.md put in")


if __name__ == "__main__":
    main()
