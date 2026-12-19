#!/usr/bin/env python3
"""Keeps the vignette (guides/vignette.md) up to date; its test (test/bartmachine_vignette_tests.erl) runs its blocks:

    python3 guides/vignette_tool.py theory          copies the parts of bindings/vignette/theory.md between the markers of the vignette
    python3 guides/vignette_tool.py outputs FILE    puts the outputs that the test wrote (VIGNETTE_OUTPUTS=FILE) under the blocks, then
                                                  rebuilds the documentation (`rebar3 ex_doc`, into doc/), whose page Vignette is made from
                                                  the vignette, so that it is never older than the vignette; not on CI (the variable CI set),
                                                  where the documentation is built by its own step
    python3 guides/vignette_tool.py site            only that rebuild

The test checks that the outputs are those shown, so a change of the code fails it until this is run."""
import os
import re
import subprocess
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


def site():
    """Rebuilds doc/ with ex_doc (rebar3 ex_doc), as the vignette is one of its pages; on CI the documentation is built elsewhere"""
    if os.environ.get("CI"):
        print("CI: the documentation is built by its own step, not here")
        return
    result = subprocess.run(["rebar3", "ex_doc"], cwd=HERE.parent)
    if result.returncode != 0:
        sys.exit("rebar3 ex_doc failed: doc/ still has the vignette as it was before (the plugin rebar3_ex_doc needs Hex, or its cache)")


if __name__ == "__main__":
    {"theory": theory, "outputs": lambda: (outputs(sys.argv[2]), site()), "site": site}[sys.argv[1]]()
