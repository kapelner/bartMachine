r"""The text of help bartmachine_vignette as Markdown: stata/tests/vignette.src.md <-> stata/tests/vignette_help.smcl.

    python stata/tests/vignette_markdown.py            # writes vignette_help.smcl from vignette.src.md
    python stata/tests/vignette_markdown.py --check    # fails if vignette_help.smcl is not what vignette.src.md gives
    python stata/tests/vignette_markdown.py --split    # writes vignette.src.md from vignette_help.smcl (migration; overwrites it)

vignette_run.py calls markdown_to_smcl() before it writes the help file, so vignette.src.md is the text to edit; vignette_help.smcl, the
template whose "{* block N}" lines write_help() replaces by the commands of block N of bartmachine_vignette.do and their outputs, is made
from it. The Markdown is that of the vignettes of the other languages (bindings/vignette/vignette.src.md), with these rules:

    <!-- smcl: TEXT -->        a line of SMCL written as it is: the header ({smcl}, comments, viewer lines), {marker}, the {p2col} table
    <!-- smcl version -->      the line "{* *! version ...}{...}" of the current vignette_help.smcl, kept: scripts/sync_version.py updates it there
    # Heading                  {title:Heading}
    ## Heading                 a run-in heading: the next paragraph starts with {bf:Heading.}
    a paragraph                {pstd} ... {p_end}, its line breaks kept (the Viewer reflows a paragraph)
    - item (2 spaces to go on) {p 4 6 2}- ... {p_end}
    $$TeX$$ (a line)           {p 8 8 2} the formula as Unicode text {p_end}; \tag{N} becomes (N)
    ```stata ... ``` + <!-- R: N -->
                               {* block N}: the commands of block N of the do-file (the block after "* ==> N", "setup" for the lines before
                               the first), checked against the do-file; blank lines between two such blocks are left out
    `x`  *x*  **x**            {cmd:x}  {it:x}  {bf:x}
    [text](url)  <url>         {browse "url":text}  {browse "url"}
    [`x`](help:x)  [x](help:x) {helpb x}  {help x}
    <span class="err">x</span> {err:x}
    $...$                      inline TeX, as Unicode text (plain_math of scripts/vignette/vignette_source.py), as SMCL shows no formulas
    \$  { }                    $  {c -(} {c )-}
"""
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
STATA = HERE.parent
REPO = STATA.parent
DO_FILE = STATA / "bartmachine_vignette.do"
MARKDOWN = HERE / "vignette.src.md"
TEMPLATE = HERE / "vignette_help.smcl"

sys.path.insert(0, str(REPO / "scripts" / "vignette"))
from vignette_source import plain_math, tex_to_text  # noqa: E402  (the same Unicode text as the vignettes of Ruby, JavaScript and Swift)

RAW = re.compile(r"^<!-- smcl: (.*) -->$")
VERSION = "<!-- smcl version -->"
VERSION_LINE = re.compile(r"^\{\* \*! version .*$", re.M)
MARKER = re.compile(r"^<!-- R: (\S+) -->$")
DISPLAY = re.compile(r"^\$\$(.+)\$\$$")
ITEM = re.compile(r"^- ")


def do_blocks():
    """{name: [lines]}: the commands of each block of the do-file as write_help() shows them (without comments and blank lines)."""
    blocks, current = {}, "setup"
    for line in DO_FILE.read_text().split("\n"):
        m = re.match(r"\* ==> (\S+)", line)
        if m:
            current = m.group(1)
            continue
        if line.strip() and not line.lstrip().startswith("*"):
            blocks.setdefault(current, []).append(line.rstrip())
    return blocks


# ---- Markdown -> SMCL ----------------------------------------------------------------------------------------------------------------------

def escape(text):
    return text.replace("{", "\x00").replace("}", "{c )-}").replace("\x00", "{c -(}")


INLINE = re.compile(
    r"\[`(?P<helpb>[^`]+)`\]\(help:(?P=helpb)\)"
    r"|\[(?P<help>[^\]]+)\]\(help:(?P=help)\)"
    r"|`(?P<code>[^`]+)`"
    r"|\[(?P<text>[^\]]+)\]\((?P<url>[^)\s]+)\)"
    r"|<(?P<bare>https?://[^>\s]+)>"
    r"|<span\s+class=\"err\">(?P<err>.+?)</span>"
    r"|\*\*(?P<bf>.+?)\*\*"
    r"|(?<![\w*])\*(?P<it>[^*\s](?:[^*]*?[^*\s])?)\*(?![\w*])"
    r"|\\(?P<lit>[$*_`\[\]<>\\])",
    re.S)


def help_link(command):
    """What {helpb} takes to link a command: its name, or page##command:command if its help is a part of another command's page."""
    if (HERE.parent / f"{command}.sthlp").exists():
        return command
    pages = [f.stem for f in sorted(HERE.parent.glob("*.sthlp")) if f"{{marker {command}}}" in f.read_text(encoding="utf-8")]
    assert len(pages) == 1, f"the help of {command} is in {pages or 'no page'}"
    return f"{pages[0]}##{command}:{command}"


def inline(text):
    """A paragraph's Markdown (line breaks kept) as SMCL. A line break inside a directive becomes a space."""
    one = lambda s: s.replace("\n", " ")  # noqa: E731
    out, pos = [], 0
    for m in INLINE.finditer(text):
        out.append(escape(text[pos:m.start()]))
        pos = m.end()
        if m["helpb"] is not None:
            out.append("{helpb " + help_link(one(m["helpb"])) + "}")
        elif m["help"] is not None:
            out.append("{help " + one(m["help"]) + "}")
        elif m["code"] is not None:
            out.append("{cmd:" + escape(one(m["code"])) + "}")
        elif m["url"] is not None:
            out.append('{browse "' + m["url"] + '":' + one(inline(m["text"])) + "}")
        elif m["bare"] is not None:
            out.append('{browse "' + m["bare"] + '"}')
        elif m["err"] is not None:
            out.append("{err:" + one(inline(m["err"])) + "}")
        elif m["bf"] is not None:
            out.append("{bf:" + one(inline(m["bf"])) + "}")
        elif m["it"] is not None:
            out.append("{it:" + one(inline(m["it"])) + "}")
        else:
            out.append(escape(m["lit"]))
    out.append(escape(text[pos:]))
    return "".join(out)


def markdown_to_smcl(markdown, blocks=None, version_line=None):
    blocks = do_blocks() if blocks is None else blocks
    if version_line is None:
        version_line = VERSION_LINE.search(TEMPLATE.read_text())[0]
    lines = markdown.split("\n")
    out, i, runin = [], 0, None
    while i < len(lines):
        line = lines[i]
        if line.startswith("```"):
            j = next(k for k in range(i + 1, len(lines)) if lines[k].startswith("```"))
            code = lines[i + 1:j]
            k = j + 1
            while k < len(lines) and not lines[k].strip():
                k += 1
            m = MARKER.match(lines[k]) if k < len(lines) else None
            assert line == "```stata" and m, f"line {i + 1}: a code block must be ```stata, followed by <!-- R: N -->"
            name = m[1]
            assert name in blocks, f"line {i + 1}: the do-file has no block {name}"
            assert code == blocks[name], f"line {i + 1}: block {name} differs from the do-file:\n" + "\n".join(code) + "\n---\n" + \
                "\n".join(blocks[name])
            out.append("{* block " + name + "}")
            i = k + 1
            # blank lines up to the next code block are left out
            k = i
            while k < len(lines) and not lines[k].strip():
                k += 1
            if k < len(lines) and lines[k].startswith("```"):
                i = k
            continue
        m = RAW.match(line)
        if m:
            out.append(m[1])
            i += 1
            continue
        if line == VERSION:
            out.append(version_line)
            i += 1
            continue
        if line.startswith("<!-- Generated from bindings/vignette/vignette.src.md"):  # the header of scripts/vignette/vignette_source.py
            i += 1
            continue
        if re.match(r"#{2,} ", line):  # ##, ### and deeper: a run-in bold heading (SMCL has one level of titles)
            assert runin is None, f"line {i + 1}: two headings in a row"
            runin = line.lstrip("#").strip()
            i += 1
            while i < len(lines) and not lines[i].strip():
                i += 1
            continue
        if line.startswith("# "):
            out.append("{title:" + escape(line[2:].strip()) + "}")
            i += 1
            continue
        if not line.strip():
            out.append("")
            i += 1
            continue
        m = DISPLAY.match(line)
        if m:
            tex = re.sub(r"\\tag\{([^}]*)\}", "", m[1])
            tag = re.search(r"\\tag\{([^}]*)\}", m[1])
            out.append("{p 8 8 2}" + escape(tex_to_text(tex.strip()).strip()) + (f"   ({tag[1]})" if tag else "") + "{p_end}")
            i += 1
            continue
        item = ITEM.match(line)
        j = i + 1
        if item:
            while j < len(lines) and lines[j].startswith("  ") and lines[j].strip():
                j += 1
            text = plain_math("\n".join([line[item.end():]] + [l.strip() for l in lines[i + 1:j]]))
            out += ("{p 4 6 2}- " + inline(text) + "{p_end}").split("\n")
            i = j
            continue
        j = i
        while j < len(lines) and lines[j].strip() and not lines[j].startswith(("```", "#", "<!--", "$$")) and not ITEM.match(lines[j]):
            j += 1
        text = plain_math("\n".join(lines[i:j]))
        if runin is not None:
            text = "**" + runin + ".** " + text
            runin = None
        out += ["{pstd}"] + (inline(text) + "{p_end}").split("\n")
        assert j > i, f"line {i + 1}: {line}"
        i = j
    assert runin is None, "a heading at the end"
    return "\n".join(out)


# ---- SMCL -> Markdown (the migration) ------------------------------------------------------------------------------------------------------

def smcl_inline(text):
    text = re.sub(r"\{cmd:([^{}]*(?:\{c [^{}]*\}[^{}]*)*)\}", lambda m: "`" + m[1].replace("{c -(}", "{").replace("{c )-}", "}") + "`", text)
    text = re.sub(r"\{helpb \w+##(\w+):\1\}", r"[`\1`](help:\1)", text)
    text = re.sub(r"\{helpb ([^}]+)\}", r"[`\1`](help:\1)", text)
    text = re.sub(r"\{help ([^}]+)\}", r"[\1](help:\1)", text)
    text = re.sub(r'\{browse "([^"]+)":([^}]+)\}', r"[\2](\1)", text)
    text = re.sub(r'\{browse "([^"]+)"\}', r"<\1>", text)
    text = re.sub(r"\{err:([^}]*)\}", r'<span class="err">\1</span>', text)
    text = re.sub(r"\{bf:([^}]*)\}", r"**\1**", text)
    text = re.sub(r"\{it:([^}]*)\}", r"*\1*", text)
    # the literals, outside code spans
    pieces = re.split(r"(`[^`]*`)", text)
    for k in range(0, len(pieces), 2):
        pieces[k] = pieces[k].replace("$", "\\$").replace("{c -(}", "{").replace("{c )-}", "}")
        assert not re.search(r"\{[a-z]", pieces[k]), pieces[k]
    return "".join(pieces)


def smcl_to_markdown(smcl, blocks=None):
    blocks = do_blocks() if blocks is None else blocks
    lines = smcl.split("\n")
    out, i = [], 0
    while i < len(lines):
        line = lines[i]
        m = re.match(r"^\{\* block (\S+)\}$", line)
        if m:
            if out and MARKER.match(out[-1]):
                out.append("")
            out += ["```stata"] + blocks[m[1]] + ["```", "<!-- R: " + m[1] + " -->"]
        elif line.startswith("{title:"):
            out.append("# " + line[len("{title:"):-1].replace("{c -(}", "{").replace("{c )-}", "}"))
        elif line == "{pstd}":
            j = i + 1
            while not lines[j].endswith("{p_end}"):
                j += 1
            para = lines[i + 1:j + 1]
            para[-1] = para[-1][:-len("{p_end}")]
            m = re.match(r"^\{bf:([^}]*)\.\} ", para[0])
            if m:
                out += ["## " + m[1], ""]
                para[0] = para[0][m.end():]
            out += smcl_inline("\n".join(para)).split("\n")
            i = j
        elif VERSION_LINE.match(line):
            out.append(VERSION)
        elif line.startswith("{"):
            out.append("<!-- smcl: " + line + " -->")
        else:
            assert not line.strip(), line
            out.append(line)
        i += 1
    return "\n".join(out)


def write_template():
    """vignette_help.smcl from vignette.src.md (written only if it changes)."""
    smcl = markdown_to_smcl(MARKDOWN.read_text())
    if not TEMPLATE.exists() or TEMPLATE.read_text() != smcl:
        TEMPLATE.write_text(smcl)


def main():
    if "--split" in sys.argv:
        MARKDOWN.write_text(smcl_to_markdown(TEMPLATE.read_text()))
    elif "--check" in sys.argv:
        if TEMPLATE.read_text() != markdown_to_smcl(MARKDOWN.read_text()):
            sys.exit("vignette_help.smcl is not what vignette.src.md gives: run python stata/tests/vignette_markdown.py")
    else:
        write_template()


if __name__ == "__main__":
    main()
