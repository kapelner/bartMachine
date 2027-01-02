#!/usr/bin/env python3
"""One source for the vignettes of the other languages: bindings/vignette/vignette.src.md. Each language's vignette.md is generated from it.

    python3 scripts/vignette/vignette_source.py assemble [LANG...]   write each language's vignette.md from the source (default: every language)
    python3 scripts/vignette/vignette_source.py check [LANG...]      fail if a vignette.md is not what the source gives (edited by hand); without
                                                                     LANG also if the page on the burn-in is not (burn_in_page.py)
    python3 scripts/vignette/vignette_source.py add LANG...          add languages (in LANGUAGES, with a vignette of their own) to the source
    python3 scripts/vignette/vignette_source.py split LANG...        write the source anew from the vignettes of these languages: this loses the
                                                                     edits made in the source that the vignettes don't show (names chosen by hand)

Edit the source, run `assemble`, then each language's own vignette runner, which runs the code, writes the outputs under the blocks and checks
every number against R's. Never edit a generated vignette.md. The theory stays in R's vignette (bindings/vignette/make_theory.py).

The source is Markdown with a few additions, so it still reads as a document on GitHub:

    <!-- only go rust -->        the lines up to <!-- end only --> are for these languages alone (code blocks, a sentence about one API).
    <!-- end only -->            Every line outside such a region is in every language's vignette.
    {{go rust: text}}            inside a paragraph or list item: text for these languages alone (an API name, a clause); the others get nothing
    {{lang}}                     the language's value of the name in LANGUAGES below ("Go", "Rust", "Java")
    {{arg num_samples}}          R's name of an argument, or {{fn bart_machine_cv}} of a function, in the language's case style, as `code` (vignette_names.json
                                 first, where a language spells one in another way, under this name)
    <!-- output -->              where the runner puts what the code block above prints (a ```text block, after a blank line in some languages).
                                 assemble carries it over from the current vignette.md when the code above it is unchanged, else writes none:
                                 the runner adds it
    <!-- include FILE -->        the lines of FILE, beside the source, but its comments: what is made from R's vignette for all languages
                                 (bindings/vignette/make_calibration.py); its headings are one level deeper for Swift, as all of DocC's
    <!-- part NAME -->           the lines up to <!-- end part --> are also in Julia's vignette, which has a file of its own (its examples run in
                                 Documenter's blocks): assemble writes them there between <!-- shared: NAME ... --> and <!-- end of shared -->
    <!-- generated -->           between the markers of a part that a runner copies in (the theory): carried over from the current vignette.md

Tables are pipe tables. MATLAB's publishing and Stata's help files have none: there assemble writes them as text in columns.

{{...}} is read in prose only, never in code blocks. assemble wraps paragraphs and list items at 150 characters; their line breaks in the source
do not matter."""
import difflib
import json
import re
import subprocess
import sys
import textwrap
import unicodedata
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent.parent
SOURCE = ROOT / "bindings" / "vignette" / "vignette.src.md"
NAMES_FILE = ROOT / "bindings" / "vignette" / "vignette_names.json"  # {{name}} of the API, per language: written by split, read by assemble
NAMES = {}
WIDTH = 150
TABLE_WIDTH = 110  # of a table written as text in columns

# language: (its vignette, the fence of its code blocks, the values of {{name}}, options). The files of Ruby, JavaScript, Python, MATLAB and Stata
# are the input of their own builders (which add the outputs, or make the notebook, Vignette.m or the help file); math "plain": inline $...$ becomes Unicode text, for documentation tools that show no formulas (YARD,
# DocC); display math is kept. A sub- or superscript that Unicode cannot write becomes <sub>/<sup> where "html" is set, else _(...) / ^(...).
LANGUAGES = {
    "go": ("go/docs/vignette.md", "go", {"lang": "Go"}, {}),
    "rust": ("rust/docs/vignette.md", "rust", {"lang": "Rust"}, {}),
    "java": ("java/docs/vignette.md", "java", {"lang": "Java"}, {}),
    "csharp": ("csharp/docs/vignette.md", "csharp", {"lang": "C#"}, {}),
    "php": ("php/docs/vignette.md", "php", {"lang": "PHP"}, {}),
    "erlang": ("erlang/guides/vignette.md", "erlang", {"lang": "Erlang"}, {}),
    "ruby": ("ruby/guide/vignette.src.md", "ruby", {"lang": "Ruby"}, {"math": "plain", "html": True}),
    "javascript": ("javascript/docs/vignette.src.md", "js", {"lang": "JavaScript"}, {"math": "plain", "html": True}),
    "swift": ("swift/Sources/BartMachine/BartMachine.docc/Vignette.md", "swift", {"lang": "Swift"}, {"math": "plain"}),
    "python": ("python/docs/vignette.src.md", "python", {"lang": "Python"}, {}),
    "matlab": ("matlab/doc/vignette.src.md", "matlab", {"lang": "MATLAB"}, {"tables": "pre"}),
    "stata": ("stata/tests/vignette.src.md", "stata", {"lang": "Stata"}, {"math": "plain", "tables": "smcl"}),
}
# Julia's vignette is a file of its own, with the parts of the source that are marked for it
JULIA = ("julia/docs/src/vignette.md", "julia", {"lang": "Julia"}, {})
ONLY = re.compile(r"^<!-- only ([a-z ]+) -->$")
END_ONLY = "<!-- end only -->"
OUTPUT = "<!-- output -->"
GENERATED = "<!-- generated -->"
PART = re.compile(r"^<!-- part ([\w-]+) -->$")
END_PART_OF_SOURCE = "<!-- end part -->"
SHARED = re.compile(r"(<!-- shared: ([\w-]+) [^\n]*-->\n).*?(<!-- end of shared -->)", re.S)
INCLUDE = re.compile(r"^<!-- include ([\w.]+) -->$")
BEGIN_PART = re.compile(r"^<!-- theory")
END_PART = re.compile(r"^<!-- end (of )?theory")
HEADER = "<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->"
LIST_ITEM = re.compile(r"^(\s*)([-*+]|\d+[.)]) +")
# a line of a paragraph must not start with these, or Markdown reads it as something else
RISKY = re.compile(r"^([-*+] |\d+[.)] |#|>|\||<|```|\$\$|=+$|-+$)")
SPAN = re.compile(r"\{\{([a-z]+(?: [a-z]+)*): (.*?)\}\}", re.S)
VAR = re.compile(r"\{\{(\w+)\}\}")
STYLED = re.compile(r"\{\{(arg|fn) (\w+)\}\}")


def norm(text):
    """Runs of spaces, tabs and newlines as one space (not str.split(), which would also take non-breaking spaces)."""
    return re.sub(r"[ \t\n]+", " ", text).strip()


def page_of(lang):
    return ROOT / settings_of(lang)[0]


def settings_of(lang):
    return JULIA if lang == "julia" else LANGUAGES[lang]


# ---- units: the pieces a vignette is made of -----------------------------------------------------------------------------------------------
# ("code", lines) a fenced block; ("prose", text) a paragraph on one line; ("item", indent, marker, text) a list item on one line;
# ("line", text) any other line, kept as it is (blank lines, headings, comments, tables, display math, directives)

def units_of(lines):
    units, i = [], 0
    while i < len(lines):
        line = lines[i]
        if line.startswith("```"):
            j = next((k for k in range(i + 1, len(lines)) if lines[k].startswith("```")), len(lines) - 1)
            units.append(("code", tuple(lines[i:j + 1])))
            i = j + 1
            continue
        if line.startswith("$$") and (line.count("$$") == 1 or line.strip() == "$$"):  # display math over several lines: kept as it is
            j = next((k for k in range(i + 1, len(lines)) if "$$" in lines[k]), len(lines) - 1)
            units += [("line", l) for l in lines[i:j + 1]]
            i = j + 1
            continue
        m = LIST_ITEM.match(line)
        if m:
            text, j, width = line[m.end():], i + 1, len(m[0])
            while j < len(lines) and lines[j].strip() and lines[j].startswith(" " * width) and not LIST_ITEM.match(lines[j]) \
                    and not lines[j].strip().startswith("```"):
                text += " " + lines[j].strip()
                j += 1
            if any(lines[k].endswith("  ") or lines[k].endswith("\\") for k in range(i, j)):
                units += [("line", l) for l in lines[i:j]]
            else:
                units.append(("item", m[1], m[2], norm(text)))
            i = j
            continue
        if not line.strip() or line.startswith("<!--") or RISKY.match(line) or line.startswith("    ") or line.startswith("\t"):
            units.append(("line", line))
            i += 1
            continue
        j = i + 1
        while j < len(lines) and lines[j].strip() and not lines[j].startswith("```") and not lines[j].startswith("<!--") \
                and not RISKY.match(lines[j]) and not LIST_ITEM.match(lines[j]):
            j += 1
        if any(lines[k].endswith("  ") or lines[k].endswith("\\") for k in range(i, j)):  # hard line breaks: keep the lines
            units += [("line", l) for l in lines[i:j]]
        else:
            units.append(("prose", norm(" ".join(lines[i:j]))))
        i = j
    return units


def tokens(text):
    """The words of a text, a span of inline math ($...$) or code (`...`) kept as one word, as a line break inside one may change it."""
    out, cur = [], None
    for w in text.split(" "):
        cur = w if cur is None else cur + " " + w
        if (len(re.findall(r"(?<!\\)\$", cur)) % 2 == 0) and cur.count("`") % 2 == 0:
            out.append(cur)
            cur = None
    if cur is not None:
        out.append(cur)
    return out


def wrap(text, first, rest, width=WIDTH):
    """Greedy wrapping that never starts a line with something Markdown would read as a new block."""
    lines, cur, empty = [], first, True
    for w in tokens(text):
        if empty:
            cur, empty = cur + w, False
        elif len(cur) + 1 + len(w) > width:
            lines.append(cur)
            cur = rest + w
        else:
            cur += " " + w
    lines.append(cur)
    for k in range(1, len(lines)):  # a risky start: move the last word of the line before onto it
        while RISKY.match(lines[k][len(rest):]) and " " in lines[k - 1].strip():
            head, last = lines[k - 1].rsplit(" ", 1)
            lines[k - 1], lines[k] = head, rest + last + " " + lines[k][len(rest):]
    return lines


def lines_of(units, width=WIDTH):
    out = []
    for u in units:
        if u[0] == "code":
            out += list(u[1])
        elif u[0] == "prose":
            out += wrap(u[1], "", "", width)
        elif u[0] == "item":
            first = u[1] + u[2] + " "
            out += wrap(u[3], first, " " * len(first), width)
        else:
            out.append(u[1])
    return out


# ---- outputs and generated parts -----------------------------------------------------------------------------------------------------------

def take_generated(units, fence):
    """Replaces each output block (```text right after a code block of the language) by <!-- output --> and each generated part by
    <!-- generated -->; returns the units and what was taken: outputs keyed by the code block above, parts by their first marker."""
    out, outs, parts, i = [], {}, {}, 0
    while i < len(units):
        u = units[i]
        if u[0] == "code" and u[1][0] == "```" + fence:
            out.append(u)
            # the output: a ```text block right after the code, or after blank lines (Java, C#, PHP and Swift put one between); the blank lines
            # belong to the output, as their runners write them only with one
            j = i + 1
            while j < len(units) and units[j] == ("line", ""):
                j += 1
            if j < len(units) and units[j][0] == "code" and units[j][1][0] == "```text":
                if len(units[j][1]) > 2:  # an empty ```text block (an output never written) is no output
                    outs.setdefault(u[1], []).append(units[i + 1:j + 1])
                out.append(("line", OUTPUT))
                i = j + 1
                continue
            i += 1
            continue
        if u[0] == "line" and BEGIN_PART.match(u[1]):
            j = next(k for k in range(i + 1, len(units)) if units[k][0] == "line" and END_PART.match(units[k][1]))
            parts[u[1]] = units[i + 1:j]
            out += [u, ("line", GENERATED), units[j]]
            i = j + 1
            continue
        out.append(u)
        i += 1
    return out, outs, parts


def put_generated(units, outs, parts, fence):
    out, last_code, prev = [], None, None
    for u in units:
        if u[0] == "code" and u[1][0] == "```" + fence:
            last_code = u[1]
        if u == ("line", OUTPUT):  # the output carried over, with its blank lines; none (the runner writes it) if the code changed
            carried = outs.get(last_code)
            if carried:
                out += carried.pop(0)
        elif u == ("line", GENERATED):
            out += parts.get(prev, [])
        else:
            out.append(u)
        prev = u[1] if u[0] == "line" else None
    return out


# ---- plain math: inline TeX as Unicode text ------------------------------------------------------------------------------------------------
GREEK = {n: c for n, c in zip(
    "alpha beta gamma delta epsilon varepsilon zeta eta theta vartheta iota kappa lambda mu nu xi pi rho sigma tau upsilon phi varphi chi psi "
    "omega Gamma Delta Theta Lambda Xi Pi Sigma Phi Psi Omega".split(),
    "αβγδεεζηθϑικλμνξπρστυφφχψωΓΔΘΛΞΠΣΦΨΩ")}
SYMBOLS = {"times": "×", "cdot": "·", "le": "≤", "leq": "≤", "ge": "≥", "geq": "≥", "neq": "≠", "ne": "≠", "approx": "≈", "sim": "~",
           "pm": "±", "infty": "∞", "ldots": "…", "dots": "…", "cdots": "⋯", "in": "∈", "notin": "∉", "mid": "|", "to": "→", "rightarrow": "→",
           "leftarrow": "←", "propto": "∝", "sum": "∑", "prod": "∏", "int": "∫", "partial": "∂", "nabla": "∇", "ell": "ℓ", "log": "log",
           "exp": "exp", "sin": "sin", "cos": "cos", "min": "min", "max": "max", "Pr": "Pr", "lvert": "|", "rvert": "|", "vert": "|", "%": "%", "{": "{", "}": "}",
           ",": " ", ";": " ", ":": " ", "!": "", "quad": " ", "qquad": "  ", " ": " ", "left": "", "right": "", "big": "", "Big": ""}
SUP = dict(zip("0123456789+-=()niTt", "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻⁼⁽⁾ⁿⁱᵀᵗ"))
SUB = dict(zip("0123456789+-=()aeoxijklmnpstuvr", "₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎ₐₑₒₓᵢⱼₖₗₘₙₚₛₜᵤᵥᵣ"))
STYLES = ("text", "mathrm", "mathbf", "boldsymbol", "mathcal", "mathbb", "mathit", "operatorname", "textrm", "mathsf", "bm")
LEFTOVERS = set()


def _group(t, i):
    """The argument at t[i]: a {...} group or one character (or command); returns (argument, index after it)."""
    if i < len(t) and t[i] == "{":
        depth, j = 0, i
        while j < len(t):
            depth += {"{": 1, "}": -1}.get(t[j], 0)
            if depth == 0:
                return t[i + 1:j], j + 1
            j += 1
        return t[i + 1:], len(t)
    if i < len(t) and t[i] == "\\":
        m = re.match(r"\\([A-Za-z]+|.)", t[i:])
        return m[0], i + len(m[0])
    return t[i:i + 1], i + 1


def tex_to_text(t, html=False):
    out, i = [], 0
    while i < len(t):
        c = t[i]
        if c == "\\":
            m = re.match(r"\\([A-Za-z]+|.)", t[i:])
            name, i = m[1], i + len(m[0])
            if name in GREEK:
                out.append(GREEK[name])
            elif name in SYMBOLS:
                out.append(SYMBOLS[name])
            elif name in STYLES:
                arg, i = _group(t, i)
                out.append(tex_to_text(arg, html))
            elif name in ("hat", "widehat"):
                arg, i = _group(t, i)
                out.append(tex_to_text(arg, html) + "\u0302")
            elif name in ("bar", "overline"):
                arg, i = _group(t, i)
                out.append(tex_to_text(arg, html) + "\u0304")
            elif name == "tilde":
                arg, i = _group(t, i)
                out.append(tex_to_text(arg, html) + "\u0303")
            elif name == "sqrt":
                arg, i = _group(t, i)
                a = tex_to_text(arg, html)
                out.append("√" + (a if len(a) == 1 else "(" + a + ")"))
            elif name in ("frac", "dfrac", "tfrac"):
                a, i = _group(t, i)
                b, i = _group(t, i)
                a, b = tex_to_text(a, html), tex_to_text(b, html)
                wrap = lambda x: x if re.fullmatch(r"[\w.]+", x) else "(" + x + ")"
                out.append(wrap(a) + "/" + wrap(b))
            else:
                LEFTOVERS.add("\\" + name)
                out.append(name)
        elif c in "^_":
            arg, i = _group(t, i + 1)
            a = tex_to_text(arg, html)
            table = SUP if c == "^" else SUB
            if a and all(ch in table for ch in a):
                out.append("".join(table[ch] for ch in a))
            elif html:
                out.append(("<sup>" if c == "^" else "<sub>") + a + ("</sup>" if c == "^" else "</sub>"))
            else:
                out.append(c + (a if len(a) == 1 else "(" + a + ")"))
        elif c in "{}":
            i += 1
        else:
            out.append(c)
            i += 1
    return re.sub(r" {2,}", " ", "".join(out))


def plain_math(text, html=False):
    """Inline math ($...$, not $$) of a paragraph as text; code spans are left alone."""
    pieces = re.split(r"(`[^`]*`)", text)
    for k in range(0, len(pieces), 2):
        pieces[k] = re.sub(r"(?<![\\$])\$(?!\$)([^$]+?)(?<!\\)\$(?!\$)", lambda m: tex_to_text(m[1].strip(), html), pieces[k])
    return "".join(pieces)


# ---- the language's text from the source ---------------------------------------------------------------------------------------------------

def values_of(lang):
    return {**NAMES.get(lang, {}), **settings_of(lang)[2]}


def smcl_escape(text):
    return text.replace("{", "\0").replace("}", "{c )-}").replace("\0", "{c -(}")


def table_as_text(rows, kind):
    """A pipe table as text in columns: a preformatted block (MATLAB) or SMCL lines (Stata)"""
    rows = [[re.sub(r"\*\*|`", "", c).strip() for c in re.split(r"(?<!\\)\|", r.strip()[1:-1])] for r in rows]
    rows = [[tex_to_text(re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", c).replace("$", "").replace("\\|", "|")) for c in r] for r in rows]
    del rows[1]
    heading = [sum(map(bool, r)) == 1 and bool(r[0]) for r in rows]  # a heading within the table runs over the columns
    display = lambda c: sum(not unicodedata.combining(ch) for ch in c)  # noqa: E731
    limit = max(display(c) for r in rows for c in r)
    while True:  # narrower columns, whose cells take several lines, until the table fits
        cells = [[textwrap.wrap(c, limit, break_long_words=False, break_on_hyphens=False) or [""] for c in r] for r in rows]
        widths = [max(display(l) for r, h in zip(cells, heading) if not h for l in r[j]) for j in range(len(rows[0]))]
        if sum(widths) + 2 * len(widths) <= TABLE_WIDTH or limit <= 8:
            break
        limit -= 1
    lines = []
    for r, h, whole in zip(cells, heading, rows):
        if h:
            lines.append(whole[0])
        for k in range(0 if h else max(map(len, r))):
            lines.append("  ".join(c + " " * (w - display(c)) for c, w in zip([l[k] if k < len(l) else "" for l in r], widths)).rstrip())
        if r is cells[0]:
            lines.append("-" * (sum(widths) + 2 * (len(widths) - 1)))
    if kind == "smcl":
        return [("line", "<!-- smcl:     " + smcl_escape(l) + " -->") for l in lines]
    return [("code", ("```", *lines, "```"))]


def tables_as_text(units, kind):
    """Tables as above; and a block of shell or R code, which Stata's help file does not run, as SMCL lines too, for MATLAB without a language"""
    out, i = [], 0
    while i < len(units):
        j = i
        if units[i][0] == "code" and units[i][1][0] in ("```sh", "```r"):
            shown = units[i][1][1:-1]
            out += [("line", "<!-- smcl:     " + smcl_escape(l) + " -->") for l in shown] if kind == "smcl" else [("code", ("```", *shown, "```"))]
            i += 1
            continue
        while j < len(units) and units[j][0] == "line" and units[j][1].startswith("|"):
            j += 1
        if j > i + 1:
            out += table_as_text([u[1] for u in units[i:j]], kind)
            i = j
        else:
            out.append(units[i])
            i += 1
    return out


def styled(lang, kind, name):
    """R's name of an argument or a function in the language's case style"""
    if name in NAMES.get(lang, {}):
        return NAMES[lang][name]
    camel = re.sub(r"_(\w)", lambda m: m[1].upper(), name)
    pascal = camel[0].upper() + camel[1:]
    if kind == "arg" and lang == "matlab":
        return f"`'{pascal}'`"
    if kind == "arg" and lang == "ruby":
        return f"`{name}:`"
    return "`" + (pascal if lang in ("go", "csharp") else camel if lang in ("java", "javascript", "php", "swift", "matlab") else name) + "`"


def for_language(lang, text, values):
    text = STYLED.sub(lambda m: styled(lang, m[1], m[2]), text)
    def value(m):
        if m[1] not in values:
            sys.exit(f"{{{{{m[1]}}}}} has no value for {lang}: add it to {NAMES_FILE.name}")
        return values[m[1]]
    text = VAR.sub(value, text)
    text = SPAN.sub(lambda m: m[2] if lang in m[1].split() else "", text)
    return norm(text)


def read_source(lang, source_lines, part=None):
    """The units of a language's vignette; with part, those of this part alone"""
    values, options = values_of(lang), settings_of(lang)[3]
    html = bool(options.get("html"))
    plain = (lambda t: plain_math(t, html)) if options.get("math") == "plain" else (lambda t: t)
    kept, region, here = [], None, part is None
    for n, line in enumerate(source_lines, 1):
        m = PART.match(line)
        if m or line == END_PART_OF_SOURCE:
            if region is not None:
                sys.exit(f"{SOURCE.name}:{n}: a part begins or ends inside an <!-- only -->")
            here = part is None or bool(m and m[1] == part)
            continue
        m = INCLUDE.match(line)
        if m:
            if here and (region is None or region):
                shared = [l for l in (SOURCE.parent / m[1]).read_text().rstrip("\n").split("\n") if not l.startswith("<!--")]
                kept += [re.sub(r"^#+ ", lambda h: "#" + h[0], l) for l in shared] if lang == "swift" else shared
            continue
        m = ONLY.match(line)
        if m:
            if region is not None:
                sys.exit(f"{SOURCE.name}:{n}: <!-- only --> inside another")
            region = lang in m[1].split()
            continue
        if line == END_ONLY:
            if region is None:
                sys.exit(f"{SOURCE.name}:{n}: <!-- end only --> without <!-- only -->")
            region = None
            continue
        if here and (region is None or region):
            kept.append(line)
    if region is not None:
        sys.exit(f"{SOURCE.name}: an <!-- only --> is not closed")
    units = []
    for u in units_of(kept):
        if u[0] == "prose":
            t = for_language(lang, u[1], values)
            if t:
                units.append(("prose", plain(t)))
        elif u[0] == "item":
            units.append(("item", u[1], u[2], plain(for_language(lang, u[3], values))))
        elif u[0] == "line" and not u[1].startswith("<!--"):
            t = VAR.sub(lambda m: values[m[1]], u[1])
            units.append(("line", plain(t) if t.startswith("|") else t))
        else:
            units.append(u)
    return tables_as_text(units, options["tables"]) if "tables" in options else units


def assemble_julia(source_lines):
    """Julia's vignette with its shared parts written anew"""
    def fill(m):
        units = read_source("julia", source_lines, m[2])
        if not units:
            sys.exit(f"{JULIA[0]}: {SOURCE.name} has no part {m[2]}")
        return m[1] + "\n".join(lines_of(units)).strip("\n") + "\n" + m[3]
    return SHARED.sub(fill, page_of("julia").read_text())


def assemble_one(lang, source_lines):
    if lang == "julia":
        return assemble_julia(source_lines)
    fence = LANGUAGES[lang][1]
    units = read_source(lang, source_lines)
    page = page_of(lang)
    old = page.read_text().split("\n") if page.exists() else []
    old = [l for l in old if l != HEADER]
    _, outs, _ = take_generated(units_of(old), fence)
    parts, i = {}, 0  # the generated parts line for line, as their runner wrote them
    while i < len(old):
        if BEGIN_PART.match(old[i]):
            j = next(k for k in range(i + 1, len(old)) if END_PART.match(old[k]))
            parts[old[i]] = [("line", l) for l in old[i + 1:j]]
            i = j
        i += 1
    lines = lines_of(put_generated(units, outs, parts, fence))
    at = 1 if lines and lines[0].startswith("# ") else 0  # after the title (a DocC article must start with it), else first
    return "\n".join(lines[:at] + [HEADER] + lines[at:])


# ---- migration: the source from the current vignettes --------------------------------------------------------------------------------------

def to_placeholders(u, values):
    def sub(t):
        for name, value in values.items():
            t = re.sub(r"\b" + re.escape(value) + r"\b", "{{" + name + "}}", t)
        return t
    if u[0] == "prose":
        return ("prose", sub(u[1]))
    if u[0] == "item":
        return ("item", u[1], u[2], sub(u[3]))
    if u[0] == "line" and u[1].startswith("#"):  # headings
        return ("line", sub(u[1]))
    return u


def text_of(u):
    return u[1] if u[0] == "prose" else u[3] if u[0] == "item" else None


def similarity(a, b):
    if a == b:
        return 1.0
    if a[0] != b[0] or a[0] not in ("prose", "item") or (a[0] == "item" and a[1:3] != b[1:3]):
        return 0.0
    return difflib.SequenceMatcher(None, text_of(a).split(" "), text_of(b).split(" "), autojunk=False).ratio()


def align(slots, units, lang):
    """Needleman-Wunsch of the slots (dict language -> unit) and the units of a new language: a pair scores its similarity if at least
    0.5 (equal units score 1), gaps score 0. Returns the merged slots."""
    n, m = len(slots), len(units)
    ref = [s[next(iter(s))] for s in slots]
    score = [[0.0] * (m + 1) for _ in range(n + 1)]
    move = [[2] * (m + 1) for _ in range(n + 1)]  # 0 both, 1 the slot alone, 2 the unit alone
    for i in range(1, n + 1):
        move[i][0] = 1
        row, up, mrow = score[i], score[i - 1], move[i]
        r = ref[i - 1]
        for j in range(1, m + 1):
            best, mv = up[j], 1
            if row[j - 1] > best:
                best, mv = row[j - 1], 2
            u = units[j - 1]
            s = 1.0 if r == u else (similarity(r, u) if r[0] == u[0] and r[0] in ("prose", "item") else 0.0)
            if s >= 0.5 and up[j - 1] + s > best:
                best, mv = up[j - 1] + s, 0
            row[j], mrow[j] = best, mv
    out, i, j = [], n, m
    while i > 0 or j > 0:
        mv = move[i][j] if i > 0 and j > 0 else (1 if i > 0 else 2)
        if mv == 0:
            s = dict(slots[i - 1])
            s[lang] = units[j - 1]
            out.append(s)
            i, j = i - 1, j - 1
        elif mv == 1:
            out.append(slots[i - 1])
            i -= 1
        else:
            out.append({lang: units[j - 1]})
            j -= 1
    return out[::-1]


def name_key(spellings):
    """The {{name}} for an API name spelled differently in each language (a dict language -> spelling), registered in NAMES; None if no
    consistent name can be made."""
    base = next((spellings[l] for l in ("rust", "erlang", "ruby") if l in spellings), next(iter(spellings.values()))).strip("[]`")
    base = re.sub(r"^\w+::(?=[a-z])", "", base)  # Options::replicates -> replicates
    base = re.sub(r"^(Bart(Machine)?(::|\.)|bm\.|bartmachine[:.])", "", base)
    base = re.sub(r"\(.*$", "", base)
    base = re.sub(r"(?<=[a-z0-9])(?=[A-Z])", "_", base).lower()
    base = re.sub(r"\W+", "_", base).strip("_")
    if not base or not re.fullmatch(r"[a-z]\w*", base):
        return None
    for n in range(1, 10):
        key = base if n == 1 else f"{base}_{n}"
        if key in ("lang",):
            continue
        if all(NAMES.get(l, {}).get(key, spellings[l]) == spellings[l] for l in spellings):
            for l, v in spellings.items():
                NAMES.setdefault(l, {})[key] = v
            return key
    return None


API = re.compile(r"^(\(?)(\[?`[^`]+`\]?)([^`\w\]]*)$")  # an API name as code (or a rustdoc link), with punctuation around it


def merge_words(per_lang, langs):
    """One text with {{...: ...}} spans and {{name}}s from the texts of several languages, or None if they are too different or a span would
    be ambiguous."""
    rep = []
    for lang in langs:
        words = per_lang[lang].split(" ")
        if not rep:
            rep = [[w, {lang}] for w in words]
            continue
        sm = difflib.SequenceMatcher(None, [r[0] for r in rep], words, autojunk=False)
        new = []
        for tag, a0, a1, b0, b1 in sm.get_opcodes():
            if tag == "equal":
                for r in rep[a0:a1]:
                    r[1].add(lang)
                new += rep[a0:a1]
            else:
                new += rep[a0:a1] + [[w, {lang}] for w in words[b0:b1]]
        rep = new
    everyone = set(langs)
    if sum(1 for r in rep if r[1] == everyone) < 0.6 * max(len(per_lang[l].split(" ")) for l in langs):
        return None
    plain_langs = {l for l in langs if LANGUAGES[l][3].get("math") == "plain"}
    pieces, i = [], 0
    while i < len(rep):
        if rep[i][1] == everyone:
            pieces.append(rep[i][0])
            i += 1
            continue
        j = i
        while j < len(rep) and rep[j][1] != everyone:
            j += 1
        texts = {l: " ".join(r[0] for r in rep[i:j] if l in r[1]) for l in langs}
        # a language whose math is made plain shares the text of another that gives the same once made plain
        for l in plain_langs:
            for o in langs:
                if o not in plain_langs and texts[o] != texts[l] and plain_math(texts[o]) == texts[l]:
                    texts[l] = texts[o]
                    break
        groups = {}
        for l in langs:
            groups.setdefault(texts[l], []).append(l)
        if len(groups) == 1:
            if texts[langs[0]]:
                pieces.append(texts[langs[0]])
        else:
            m = {l: API.match(texts[l]) for l in langs}
            key = None
            if all(m.values()) and len({(x[1], x[3]) for x in m.values()}) == 1 and all("{{" not in x[2] for x in m.values()):
                key = name_key({l: m[l][2] for l in langs})
            if key:
                x = m[langs[0]]
                pieces.append(x[1] + "{{" + key + "}}" + x[3])
            else:
                for text, ls in groups.items():
                    if text:
                        if "{{" in VAR.sub("", text) or "}}" in VAR.sub("", text):
                            return None
                        pieces.append("{{" + " ".join(ls) + ": " + text + "}}")
        i = j
    merged = " ".join(pieces)
    for l in langs:
        values = values_of(l)
        got, want = for_language(l, merged, values), norm(VAR.sub(lambda m: values[m[1]], per_lang[l]))
        if l in plain_langs:
            got, want = plain_math(got), plain_math(want)
        if got != want:
            return None
    return merged


def units_of_language(lang):
    """The units of a language's current vignette, outputs and generated parts taken out, its name as {{lang}}."""
    _, fence, values, _ = LANGUAGES[lang]
    lines = [l for l in page_of(lang).read_text().split("\n") if l != HEADER]
    units, _, _ = take_generated(units_of(lines), fence)
    if any(text_of(u) and "{{" in text_of(u) for u in units):
        sys.exit(f"{lang}: a paragraph already has '{{{{'")
    return [to_placeholders(u, values) for u in units]


def split(langs):
    slots = None
    for lang in langs:
        units = units_of_language(lang)
        slots = [{lang: u} for u in units] if slots is None else align(slots, units, lang)
    emit(slots, langs)


def slots_from_source(source_lines, langs):
    """The source as slots (language -> unit), each language's text expanded but for {{lang}}, in the order of the source."""
    slots, region, chunk = [], None, []

    def expand(u, lang):
        if u[0] not in ("prose", "item"):
            return u
        values = {**values_of(lang), "lang": "\x00"}  # {{lang}} stays, as \x00 while the spans are read
        t = VAR.sub(lambda m: values.get(m[1], m[0]), text_of(u))
        t = norm(SPAN.sub(lambda m: m[2] if lang in m[1].split() else "", t)).replace("\x00", "{{lang}}")
        return ("prose", t) if u[0] == "prose" else ("item", u[1], u[2], t)

    def close(ls):
        for u in units_of(chunk):
            slot = {l: expand(u, l) for l in ls}
            slot = {l: v for l, v in slot.items() if v[0] not in ("prose", "item") or text_of(v)}
            if slot:
                slots.append(slot)
        chunk.clear()

    for line in source_lines:
        m = ONLY.match(line)
        if m:
            close(langs)
            region = [l for l in langs if l in m[1].split()]
            continue
        if line == END_ONLY:
            close(region)
            region = None
            continue
        chunk.append(line)
    close(langs)
    return slots


def add(new):
    """Adds languages to the source: each is aligned to the source as it stands, whose languages keep their alignment."""
    old = [l for l in LANGUAGES if l not in new]
    slots = slots_from_source(SOURCE.read_text().split("\n"), old)
    before = {l: assemble_one(l, SOURCE.read_text().split("\n")) for l in old}
    for lang in new:
        slots = align(slots, units_of_language(lang), lang)
    emit(slots, old + new)
    after = SOURCE.read_text().split("\n")
    changed = [l for l in old if assemble_one(l, after) != before[l]]
    if changed:
        sys.exit("adding changed the vignettes of " + ", ".join(changed) + ": not expected; the source was written, compare it with git diff")


def emit(slots, langs):
    everyone = set(langs)
    out, pending, stats = [], [], {"shared": 0, "merged": 0, "only": 0}

    def flush():
        k = 0
        while k < len(pending):  # consecutive units for the same languages go in one region
            ls = pending[k][0]
            j = k
            while j < len(pending) and pending[j][0] == ls:
                j += 1
            out.append("<!-- only " + " ".join(l for l in langs if l in ls) + " -->")
            out.extend(lines_of([p[1] for p in pending[k:j]]))
            out.append(END_ONLY)
            k = j
        pending.clear()

    def counts(u):
        return u[0] != "line" or bool(u[1].strip())

    for slot in slots:
        present = [l for l in langs if l in slot]
        units = [slot[l] for l in present]
        if set(slot) == everyone and all(u == units[0] for u in units):
            flush()
            out.extend(lines_of([units[0]]))
            stats["shared"] += counts(units[0])
            continue
        first = units[0]
        if len(present) > 1 and first[0] in ("prose", "item") and all(u[0] == first[0] and (u[0] == "prose" or u[1:3] == first[1:3]) for u in units) \
                and len(set(units)) > 1:
            texts = {l: text_of(slot[l]) for l in present}
            make = (lambda t: ("prose", t)) if first[0] == "prose" else (lambda t: ("item", first[1], first[2], t))
            merged = merge_words(texts, present)
            if merged is not None:
                if set(slot) == everyone:
                    flush()
                    out.extend(lines_of([make(merged)]))
                else:
                    pending.append((frozenset(present), make(merged)))
                stats["merged"] += 1
                continue
            # not one text for all: the largest groups of languages that merge, each in its region
            clusters = []
            for l in present:
                for c in clusters:
                    m = merge_words({k: texts[k] for k in c[0] + [l]}, c[0] + [l])
                    if m is not None:
                        c[0].append(l)
                        c[1] = m
                        break
                else:
                    clusters.append([[l], texts[l]])
            for ls, t in clusters:
                pending.append((frozenset(ls), make(t)))
                stats["merged" if len(ls) > 1 else "only"] += 1
            continue
        by_text = {}  # different in some language: each text for the languages that have it
        for l in langs:
            if l in slot:
                by_text.setdefault(slot[l], []).append(l)
        for u, ls in by_text.items():
            pending.append((frozenset(ls), u))
            stats["only"] += counts(u)
    flush()
    SOURCE.write_text("\n".join(out))
    used = set(VAR.findall("\n".join(out)))  # names no longer in the source are dropped
    NAMES_FILE.write_text(json.dumps({l: dict(sorted((k, v) for k, v in NAMES[l].items() if k in used)) for l in langs if l in NAMES},
                                     indent=1, ensure_ascii=False) + "\n")
    total = sum(stats.values())
    print(f"wrote {SOURCE}: {total} units; {stats['shared']} the same in {', '.join(langs)}, {stats['merged']} shared with {{{{...: ...}}}} "
          f"spans, {stats['only']} for some languages only ({100 * (stats['shared'] + stats['merged']) / max(total, 1):.0f}% shared)")


def main():
    if len(sys.argv) < 2 or sys.argv[1] not in ("assemble", "check", "split", "add"):
        sys.exit(__doc__)
    command, langs = sys.argv[1], sys.argv[2:] or list(LANGUAGES) + (["julia"] if sys.argv[1] in ("assemble", "check") else [])
    unknown = [l for l in langs if l not in LANGUAGES and not (l == "julia" and command in ("assemble", "check"))]
    if unknown:
        sys.exit(f"unknown language(s): {', '.join(unknown)}; known: {', '.join(LANGUAGES)}")
    if NAMES_FILE.exists():
        NAMES.update(json.loads(NAMES_FILE.read_text()))
    if command == "split":
        NAMES.clear()
        split(langs)
        return
    if command == "add":
        if not sys.argv[2:]:
            sys.exit("add LANG...: the languages to add")
        add(langs)
        return
    source_lines = SOURCE.read_text().split("\n")
    stale = []
    for lang in langs:
        text = assemble_one(lang, source_lines)
        page = page_of(lang)
        if command == "assemble":
            if not page.exists() or page.read_text() != text:
                page.write_text(text)
                print(f"wrote {page.relative_to(ROOT)}")
        elif not page.exists() or page.read_text() != text:
            stale.append(lang)
    if stale:
        sys.exit("RESULT vignette-source fail: not what bindings/vignette/vignette.src.md gives (edited by hand, or assemble not run): "
                 + ", ".join(settings_of(l)[0] for l in stale))
    if command == "check":
        print("RESULT vignette-source ok " + " ".join(langs))
        if not sys.argv[2:]:  # the page on the burn-in shows the example of every vignette
            sys.exit(subprocess.run([sys.executable, str(Path(__file__).with_name("burn_in_page.py")), "check"]).returncode)


if __name__ == "__main__":
    main()
