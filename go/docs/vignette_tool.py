#!/usr/bin/env python3
"""Keeps the vignette (docs/vignette.md) and its test (vignette_test.go) together:

    python3 docs/vignette_tool.py theory          copies the parts of bindings/vignette/theory.md between the markers of the vignette
    python3 docs/vignette_tool.py test            writes the blocks of Go of the vignette into the test: those that begin with func or type at the level
                                                  of the file, the others into the function vignette(), each followed by endBlock() with the lines of
                                                  R's vignette named in the comment <!-- R: ... --> after the block
    python3 docs/vignette_tool.py outputs FILE    puts the outputs that the test wrote (VIGNETTE_OUTPUTS=FILE) under the blocks

The test checks that its blocks are those of the vignette and that the outputs are those shown, so a change of either fails it until this is run."""
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
PAGE = HERE / "vignette.md"
TEST = HERE.parent / "vignette_test.go"
THEORY = HERE.parent.parent / "bindings" / "vignette" / "theory.md"


def theory():
    text = THEORY.read_text()
    appendix = text.index("\n# Sampling to Modify Tree Structure")
    overview = text[text.index("# Overview of BART"):appendix].split("\nThe package **bartMachine** provides")[0]
    parts = {"overview": overview.strip(), "appendix": text[appendix:].strip()}
    page = re.sub(r"(<!-- theory.md: (\w+) .*?-->\n).*?(<!-- end of theory.md -->)", lambda m: m[1] + parts[m[2]] + "\n" + m[3], PAGE.read_text(), flags=re.S)
    PAGE.write_text(page)


def blocks():
    page = PAGE.read_text()
    found = []
    for m in re.finditer(r"^```go\n(.*?)^```\n(?:```text\n.*?^```\n)?(?:<!-- R: ([\d ]+) -->\n)?", page, flags=re.S | re.M):
        code_lines = [l for l in m[1].split("\n") if not l.startswith("//")]
        found.append((m[1], m.start(), m.end(), [int(l) for l in (m[2] or "").split()], code_lines[0].startswith(("func ", "type "))))
    return page, found


def test():
    _, found = blocks()
    top, body = [], []
    for code, _, _, lines, top_level in found:
        if top_level:
            top += code.rstrip("\n").split("\n") + [""]
        else:
            body += ["\t" + l if l else "" for l in code.rstrip("\n").split("\n")]
            body += [f"\tendBlock({', '.join(map(str, lines))})", ""]
    source = TEST.read_text()
    source = re.sub(r"(// TOP-LEVEL BLOCKS\n).*?(// END OF TOP-LEVEL BLOCKS\n)", lambda m: m[1] + "\n".join(top) + "\n" + m[2], source, flags=re.S)
    source = re.sub(r"(\t// BLOCKS\n).*?(\t// END OF BLOCKS\n)", lambda m: m[1] + "\n".join(body) + m[2], source, flags=re.S)
    TEST.write_text(source)


def outputs(file):
    printed = re.split(r"^----- block \d+\n", Path(file).read_text(), flags=re.M)[1:]
    page, found = blocks()
    body = [b for b in found if not b[4]]
    assert len(printed) == len(body), (len(printed), len(body))
    texts = iter(printed)
    pieces, last = [], 0
    for code, start, end, lines, top_level in found:
        text = "" if top_level else next(texts)
        pieces.append(page[last:start])
        pieces.append("```go\n" + code + "```\n" + (f"```text\n{text}```\n" if text else "") + (f"<!-- R: {' '.join(map(str, lines))} -->\n" if lines else ""))
        last = end
    pieces.append(page[last:])
    PAGE.write_text("".join(pieces))


if __name__ == "__main__":
    {"theory": theory, "test": test, "outputs": lambda: outputs(sys.argv[2])}[sys.argv[1]]()
