#!/usr/bin/env python3
"""Keeps the vignette (guides/vignette.md) up to date; its test (test/bartmachine_vignette_tests.erl) runs its blocks:

    python3 guides/vignette_tool.py theory          copies the parts of bindings/vignette/theory.md between the markers of the vignette
    python3 guides/vignette_tool.py outputs FILE    puts the outputs that the test wrote (VIGNETTE_OUTPUTS=FILE) under the blocks

The test checks that the outputs are those shown, so a change of the code fails it until this is run."""
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
PAGE = HERE / "vignette.md"
THEORY = HERE.parent.parent / "bindings" / "vignette" / "theory.md"


def theory():
    text = THEORY.read_text()
    appendix = text.index("\n# Sampling to Modify Tree Structure")
    overview = text[text.index("# Overview of BART"):appendix].split("\nThe package **bartMachine** provides")[0]
    parts = {"overview": overview.strip(), "appendix": text[appendix:].strip()}
    PAGE.write_text(re.sub(r"(<!-- theory.md: (\w+) .*?-->\n).*?(<!-- end of theory.md -->)", lambda m: m[1] + parts[m[2]] + "\n" + m[3],
                           PAGE.read_text(), flags=re.S))


def outputs(file):
    printed = re.split(r"^----- block \d+\n", Path(file).read_text(), flags=re.M)[1:]
    page = PAGE.read_text()
    found = list(re.finditer(r"^```erlang\n(.*?)^```\n(?:```text\n.*?^```\n)?(<!-- R: [\d ]+ -->\n)?", page, flags=re.S | re.M))
    assert len(printed) == len(found), (len(printed), len(found))
    pieces, last = [], 0
    for m, text in zip(found, printed):
        pieces += [page[last:m.start()], "```erlang\n" + m[1] + "```\n" + (f"```text\n{text}```\n" if text else "") + (m[2] or "")]
        last = m.end()
    PAGE.write_text("".join(pieces) + page[last:])


if __name__ == "__main__":
    {"theory": theory, "outputs": lambda: outputs(sys.argv[2])}[sys.argv[1]]()
