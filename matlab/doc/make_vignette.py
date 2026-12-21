"""Writes doc/Vignette.m, the vignette as a script in MATLAB's publishing markup, from doc/vignette.src.md, the same vignette in Markdown, and
puts the overview of BART and the appendix of bindings/vignette/theory.md into both. Run it whenever either changes:

    python3 doc/make_vignette.py

vignette.src.md, block by block:

    # Title, ## Section        a section (%% Title); publishing has one level, so both are sections
    a paragraph               comment lines (% ...), one per line of the Markdown, so the line breaks of the Markdown are kept; a paragraph
                              that follows code starts a section without a title (%%). `code` becomes |code|, **bold** *bold*, *italic*
                              _italic_, [text](url) <url text>; <url> stays, and $math$ is made fit for MATLAB's LaTeX as in the theory
    - item, - item            a list: an item per comment line (% * item), as publishing wants them
    $$ ... $$                 display math: as in the theory, below
    ```matlab ... ```         code of the script, as it is; a block right after another is put in a section without a title of its own
    ``` ... ```               text shown as code in the page but not run (publishing's preformatted text, "%   ...")
    <!-- R: N ... -->         after a block: the lines of R's vignette whose numbers the block checks. They must be the line numbers that the
                              block's check(N, ...), showSummary(model, N) and ruleLines = [...] name (this script fails otherwise), and they
                              are not written into Vignette.m
    <!-- theory overview -->  up to <!-- end theory overview -->, and the same for "appendix": the theory, which this script copies in from
                              theory.md (in vignette.src.md as Markdown, in Vignette.m between the lines "% BEGIN THEORY overview ..." and
                              "% END THEORY overview", converted as below). Never edit it by hand
    any other <!-- ... -->    line: left out of Vignette.m

The theory's Markdown becomes markup thus: headings become sections (%%; headings below the second become bold lines), paragraphs become comment
lines wrapped at 140 characters, display math becomes a paragraph "$$ ... $$" (MATLAB's LaTeX has no \\tag, so equation numbers follow the
equation), emphasis becomes publishing's _..._ and *...* (there, as always, **bold** comes out italic). The theory's `code` is left as it is."""
import re
import textwrap
from pathlib import Path

HERE = Path(__file__).resolve().parent
THEORY = HERE.parent.parent / "bindings" / "vignette" / "theory.md"
VIGNETTE = HERE / "Vignette.m"
SOURCE = HERE / "vignette.src.md"
LIST_ITEM = re.compile(r"^\s*(?:[-*]|\d+\.)\s+")
THEORY_MARK = "% BEGIN THEORY {} (made by doc/make_vignette.py from bindings/vignette/theory.md: do not edit)"


def inline(text):
    """Emphasis and links of Markdown in publishing markup, outside of $...$"""
    parts = re.split(r"(\$[^$]+\$)", text)
    return "".join(math(part) if part.startswith("$") else inline_text(part) for part in parts)


def inline_text(text, bold_first=True):
    """bold_first (the theory's, as it has always been made): **x** becomes *x* and then _x_, italic"""
    if bold_first:
        text = re.sub(r"\*\*(.+?)\*\*", r"*\1*", text)
    text = re.sub(r"(?<![*\w])\*([^*\s][^*]*?)\*(?![*\w])", r"_\1_", text)
    if not bold_first:
        text = re.sub(r"\*\*(.+?)\*\*", r"*\1*", text)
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


def display(block):
    """Display math ($$ ... $$, over one or more lines) as a comment line of publishing markup"""
    formula = " ".join(line.strip() for line in block.strip().strip("$").split("\n") if line.strip())
    tag = re.search(r"\\tag\{([^}]*)\}", formula)
    formula = re.sub(r"\s*\\tag\{[^}]*\}\s*", " ", formula).strip()
    if tag:
        formula += rf" \qquad ({tag.group(1)})"
    return "% $$" + math(formula) + "$$"


def markup(md):
    out = []
    for block in re.split(r"\n\s*\n", md.strip()):
        block = block.strip()
        if not block:
            continue
        if block.startswith("$$"):
            out += ["%", display(block)]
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


def prose(text):
    """A paragraph of vignette.src.md in publishing markup: `code` becomes |code|, then as in inline(), outside of code and $...$. Publishing
    reads every $...$ as LaTeX and has no escape for a dollar sign, so an escaped amount (\\$2,180) is written "2,180 dollars"."""
    text = re.sub(r"\\\$([0-9](?:[0-9,.]*[0-9])?)", r"\1 dollars", text).replace("\\$", "dollars")
    parts = re.split(r"(\$[^$]+\$|`[^`]+`)", text)
    return "".join(math(part) if part.startswith("$") else "|" + part[1:-1] + "|" if part.startswith("`") else inline_text(part, False)
                   for part in parts)


def r_lines(code):
    """The lines of R's vignette that a block of code checks, in order"""
    found = []
    pattern = r"\bcheck\((\d+),|\bshowSummary\([^,()]+, (\d+)|\bruleLines = \[([\d ]+)\]"
    for match in re.finditer(pattern, "\n".join(code)):
        for number in " ".join(group for group in match.groups() if group).split():
            if number not in found:
                found.append(number)
    return found


def blocks(lines):
    """vignette.src.md as (kind, data): heading, prose (its lines), pre (its lines), code (its lines), theory (its name)"""
    out, i = [], 0
    while i < len(lines):
        line = lines[i]
        theory = re.match(r"^<!-- theory (\w+) -->$", line)
        if theory:
            end = f"<!-- end theory {theory.group(1)} -->"
            i = lines.index(end, i) + 1
            out.append(("theory", theory.group(1)))
        elif line.startswith("```"):
            end = next(k for k in range(i + 1, len(lines)) if lines[k].startswith("```"))
            kind = {"```matlab": "code", "```": "pre"}.get(line.rstrip())
            if kind is None:
                raise SystemExit(f"vignette.src.md, line {i + 1}: a block must be ```matlab (code) or ``` (text shown as code)")
            out.append((kind, lines[i + 1:end]))
            i = end + 1
        elif re.match(r"^<!-- R:", line):
            given = line[len("<!-- R:"):].replace("-->", "").split()
            if not out or out[-1][0] != "code" or given != r_lines(out[-1][1]):
                raise SystemExit(f"vignette.src.md, line {i + 1}: {line} does not name the lines that the block above checks")
            i += 1
        elif line.startswith("<!--") or not line.strip():
            i += 1
        elif line.startswith("#"):
            out.append(("heading", line.lstrip("#").strip()))
            i += 1
        else:
            end = next((k for k in range(i, len(lines)) if not lines[k].strip() or lines[k].startswith(("```", "<!--", "#"))), len(lines))
            out.append(("prose", lines[i:end]))
            i = end
    return out


def script(parts, theory):
    """Vignette.m from the blocks of vignette.src.md"""
    out, previous = [], None
    for kind, data in parts:
        if kind == "heading":
            out += ([""] if out else []) + ["%% " + data]
        elif kind in ("prose", "pre"):
            if previous == "code":
                out += ["", "%%"]
            elif previous in ("prose", "pre"):
                out.append("%")
            if kind == "pre":
                out += ["%   " + line for line in data]
            elif data[0].startswith("$$"):
                out.append(display("\n".join(data)))
            elif LIST_ITEM.match(data[0]):  # a list: an item per line, as publishing has it
                items = []
                for line in data:
                    if LIST_ITEM.match(line):
                        items.append(LIST_ITEM.sub("", line).strip())
                    else:
                        items[-1] += " " + line.strip()
                out += ["% * " + prose(item) for item in items]
            else:
                out += ["% " + line for line in prose("\n".join(line.strip() for line in data)).split("\n")]
        elif kind == "code":
            out += ["", "%%", ""] if previous == "code" else [""]
            out += data
        elif kind == "theory":
            out += ["", THEORY_MARK.format(data), theory[data], f"% END THEORY {data}"]
        previous = kind
    return "\n".join(out) + "\n"


def main():
    body = THEORY.read_text().split("-->", 1)[1]
    overview, appendix = body.split("\n# Sampling to Modify Tree Structure", 1)
    markdown = {"overview": overview.strip("\n"), "appendix": ("# Sampling to Modify Tree Structure" + appendix).strip("\n")}
    source = SOURCE.read_text()
    for name, content in markdown.items():  # the theory in vignette.src.md, as theory.md has it now
        pattern = re.compile(rf"(<!-- theory {name} -->\n).*?(<!-- end theory {name} -->)", re.S)
        if not pattern.search(source):
            raise SystemExit(f"vignette.src.md has no markers for the {name}")
        source = pattern.sub(lambda m: m.group(1) + content + "\n" + m.group(2), source)
    SOURCE.write_text(source)
    theory = {
        "overview": markup(overview),
        "appendix": markup("# Appendix: Sampling to Modify Tree Structure" + appendix),
    }
    VIGNETTE.write_text(script(blocks(source.split("\n")), theory))
    print("doc/Vignette.m: written from doc/vignette.src.md, with the theory of bindings/vignette/theory.md")


if __name__ == "__main__":
    main()
