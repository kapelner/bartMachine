"""Helpers of the test do-files that run in real Stata (stata_*.do, run by run_in_stata.py): exact comparisons with the files of bindings/reference,
called from `python:` lines. A failed check raises, which stops the do-file with an error, so the test fails."""
import csv
import re
import sys
from pathlib import Path

import sfi

REPO = Path(sfi.Macro.getGlobal("BM_REPO"))
REFERENCE = REPO / "bindings" / "reference"


def read_csv(path, convert=float):
    with open(path, newline="") as f:
        rows = list(csv.reader(f))
    return {name: [None if v == "" else convert(v) for v in values] for name, values in zip(rows[0], zip(*rows[1:]))}


def column(var, touse=None):
    values = sfi.Data.get(var=var, selectvar=touse if touse else -1, missingval=None)
    return [v[0] if isinstance(v, list) else v for v in values]


def check(condition, message):
    if not condition:
        raise AssertionError(message)
    sfi.SFIToolkit.displayln(f"ok: {message}")


def equal_to_file(var, path, name, first=None, touse=None):
    """The variable equals the column of the CSV file exactly (missing = empty field), in its first `first` observations"""
    got = column(var, touse)
    want = read_csv(REFERENCE / path)[name]
    if first is not None:
        got, want = got[:first], want[:first]
    bad = [i for i, (a, b) in enumerate(zip(got, want)) if a != b]
    check(len(got) == len(want) and not bad, f"{var} equals {path}:{name} exactly ({len(want)} values; first difference at {bad[:1]})")


def equal_to_lines(var, path, label, first):
    """The variable equals the numbers of the line `label` of a predictions.txt file of the reference (inf: Stata's missing)"""
    for line in (REFERENCE / path).read_text().splitlines():
        name, *values = line.split(" ")
        if name == label:
            want = [float(v) for v in values]
            break
    else:
        raise AssertionError(f"{label} is not in {path}")
    got = [float("inf") if v is None else v for v in column(var)[:first]]
    check(got == want, f"{var} equals {path}:{label} exactly")


def same_bytes(file, reference):
    check(Path(file).read_bytes() == (REFERENCE / reference).read_bytes(), f"{file} has the bytes of {reference}")


def package():
    """bartmachine_stata as the ado files import it: the copy that net install put on the ado path"""
    import os

    sfi.SFIToolkit.stata("quietly findfile bartmachine_stata.py")
    folder = os.path.dirname(os.path.abspath(sfi.SFIToolkit.macroExpand("`r(fn)'")))
    if folder not in sys.path:
        sys.path.insert(0, folder)
    import bartmachine_stata

    return bartmachine_stata


def stata_options(kind, extra_line=None):
    """options.txt of the reference as a user of Stata types them, into the local macro bm_test_options"""
    bartmachine_stata = package()

    stata_name = {python: (name, how) for name, (python, how) in bartmachine_stata.ENGINE_OPTIONS.items()}
    words = []
    for line in (REFERENCE / kind / "options.txt").read_text().splitlines():
        if "=" not in line:
            continue
        assignment, _, note = line.partition(" ")
        python, value = assignment.split("=")
        if python == "classification":
            if value == "1":
                words.append("classification")
            continue
        if note:
            if extra_line and extra_line in note:
                words.append(f"timepoints({value})")
            continue
        name, how = stata_name[python]
        if how == "flag":
            words.append(name if value == "1" else ("no" + name if value == "0" else ""))
        else:
            words.append(f"{name}({value})")
    sfi.Macro.setLocal("bm_test_options", " ".join(w for w in words if w))


def masked(text):
    return re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)


def summary_in_log(log, reference):
    """The summary that a text log caught (from its line "bartMachine ..." up to the next command) equals a summary_*.txt of the reference, the
    time of the build masked"""
    lines = Path(log).read_text().splitlines()
    first = next(i for i, line in enumerate(lines) if line.startswith("bartMachine "))
    shown = []
    for line in lines[first:]:
        if line.startswith(". ") or line.startswith("------") or line.startswith("      name:"):  # the next command, or the end of the log
            break
        shown.append(line.rstrip())
    while shown and not shown[-1]:
        shown.pop()
    want = [line.rstrip() for line in (REFERENCE / reference).read_text().rstrip("\n").splitlines()]
    check(masked("\n".join(shown)) == masked("\n".join(want)), f"the summary shown equals {reference} (build time masked)")


def help_text_is_clean(path):
    """The text of a help file that translate rendered: not empty, and without SMCL that was not understood (a {directive...} left as it is)"""
    text = Path(path).read_text(errors="replace")
    left = re.findall(r"\{(?:p|cmd|opt|opth|it|bf|synopt|synopthdr|synoptline|p2col|p2colset|p2colreset|title|pstd|phang|phang2|help|helpb|"
                      r"browse|marker|viewerjumpto|vieweralsosee|err|res|txt|hline|c|space|smcl|dlgtab|depvar|varlist|ifin|newvar)\b[^}\n]*\}", text)
    check(len(text.strip()) > 200 and not left, f"{Path(path).name}: rendered, no SMCL left over{'' if not left else ': ' + ', '.join(left[:3])}")
