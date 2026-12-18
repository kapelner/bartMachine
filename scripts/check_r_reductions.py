#!/usr/bin/env python3
"""Results must have the same bits on every platform, and the bindings for other languages reproduce R's results from the engine. R's
mean(), colMeans(), rowMeans(), colSums() and rowSums() (and so apply(..., mean)) sum in long double: 80 bits on x86-64 Linux, 128 on
aarch64 Linux, 64 on macOS arm64 and Windows. So a reduction of doubles in the R layer gives other last bits on other platforms. In the
files of the models that the bindings reproduce, every such call must either be done by the engine (a plain double sum in a fixed order,
e.g. bart_summarize_rows_cpp()) or carry the marker "#same bits:" with the reason it cannot matter, such as printing only, or a sum of
integers or of logicals, which is exact."""
import os
import re
import sys

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "bartMachine", "R")
# Every file of bartMachine/R is checked, so a new one is covered without anyone remembering to add it, except these older ones, whose
# reductions are still to move into the engine (ROADMAP.md, 2.3.0, "Defaults"): remove a file from the list once it is done.
EXEMPT = {"bart_package_builders.R", "bart_package_plots.R", "bart_package_convergence.R", "bart_package_f_tests.R", "bart_package_inits.R",
          "bart_package_variable_selection.R", "bart_tree_illustrations.R", "RcppExports.R"}
REDUCTION = re.compile(r"\b(mean|colMeans|rowMeans|colSums|rowSums|sum|cumsum|prod|var|sd|weighted\.mean)\s*\(")


def code_of(line):
    """The line without a comment (a # outside of a string) and without the contents of strings: escaped characters inside quotes are
    skipped, and an R raw string r"(...)" (also with [] or {}, dashes and the prefix R) is a string up to its closing delimiter."""
    out, i, n = [], 0, len(line)
    closing = {"(": ")", "[": "]", "{": "}"}
    while i < n:
        ch = line[i]
        if ch in "rR" and i + 1 < n and line[i + 1] in "\"'" and (i == 0 or not (line[i - 1].isalnum() or line[i - 1] in "._")):
            quote, j = line[i + 1], i + 2
            dashes = 0
            while j < n and line[j] == "-":
                dashes, j = dashes + 1, j + 1
            if j < n and line[j] in closing:
                end = closing[line[j]] + "-" * dashes + quote
                k = line.find(end, j + 1)
                i = n if k < 0 else k + len(end)
                continue
        if ch in "\"'":
            j = i + 1
            while j < n and line[j] != ch:
                j += 2 if line[j] == "\\" else 1
            i = j + 1
            continue
        if ch == "#":
            break
        out.append(ch)
        i += 1
    return "".join(out)

root = os.environ.get("BARTMACHINE_R", ROOT)
problems = []
for name in sorted(os.listdir(root)):
    if not name.endswith(".R") or name in EXEMPT:
        continue
    path = os.path.join(root, name)
    with open(path, encoding="utf-8") as f:
        for number, line in enumerate(f, 1):
            if line.lstrip().startswith("#"):
                continue
            if REDUCTION.search(code_of(line)) and "#same bits:" not in line:
                problems.append(f"bartMachine/R/{name}:{number}: {line.strip()}")
for p in problems:
    print(p)
if problems:
    print(f"check_r_reductions: {len(problems)} reduction(s) in R whose bits differ between platforms: do them in the engine, or mark the line "
          "\"#same bits: <why it cannot matter>\"")
else:
    print("check_r_reductions: ok")
sys.exit(1 if problems else 0)
