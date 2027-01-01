"""Helpers of the test do-files that run in real Stata (stata_*.do, run by run_in_stata.py): exact comparisons with the files of bindings/reference,
called from `python:` lines. A failed check raises, which stops the do-file with an error, so the test fails."""
import csv
import re
from pathlib import Path

import sfi

REPO = Path(sfi.Macro.getGlobal("BM_REPO"))
REFERENCE = REPO / "bindings" / "reference"


def read_csv(path, convert=float):
    with open(path, newline="", encoding="utf-8") as f:
        rows = list(csv.reader(f))
    return {name: [None if v == "" else convert(v) for v in values] for name, values in zip(rows[0], zip(*rows[1:]))}


def column(var, touse=None):
    """The variable in all observations (or those of touse), None where it is missing. (selectvar=-1 would leave out the missing ones.)"""
    values = sfi.Data.get(var=var, selectvar=touse)
    values = [v[0] if isinstance(v, list) else v for v in values]
    return [None if not isinstance(v, str) and v >= sfi.Missing.getValue() else v for v in values]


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
    for line in (REFERENCE / path).read_text(encoding="utf-8").splitlines():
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


def engine_options():
    """Stata's name of every option of the engine -> (the engine's name, its kind), from the plugin"""
    import json

    for command in ("_bartmachine_run load", "plugin call _bartmachine_plugin, begin describe", "plugin call _bartmachine_plugin, run",
                    "plugin call _bartmachine_plugin, finish"):
        sfi.SFIToolkit.stata(command)
    return json.loads(sfi.Macro.getLocal("bm_description"))["engine_options"]


def stata_options(kind, extra_line=None, without=()):
    """options.txt of the reference as a user of Stata types them, into the local macro bm_test_options"""
    stata_name = {python: (name, how) for name, (python, how) in engine_options().items()}
    words = []
    for line in (REFERENCE / kind / "options.txt").read_text(encoding="utf-8").splitlines():
        if "=" not in line:
            continue
        assignment, _, note = line.partition(" ")
        python, value = assignment.split("=")
        if python in without:
            continue
        if python == "classification":
            if value == "1":
                words.append("classification")
            continue
        if note:
            if extra_line and extra_line in note:
                words.append(f"num_time_points({value})")
            continue
        name, how = stata_name[python]
        if how == "flag":
            words.append(name if value == "1" else ("no" + name if value == "0" else ""))
        else:
            words.append(f"{name}({value})")
    sfi.Macro.setLocal("bm_test_options", " ".join(w for w in words if w))


def masked(text):
    return re.sub(r"built in (?:[0-9.e-]+|<time>) (secs|mins)", "built in TIME", text)


def summary_in_log(log, reference):
    """The summary that a text log caught (from its line "bartMachine ..." up to the next command) equals a summary_*.txt of the reference, the
    time of the build masked"""
    lines = Path(log).read_text(encoding="utf-8").splitlines()
    first = next(i for i, line in enumerate(lines) if line.startswith("bartMachine "))
    shown = []
    for line in lines[first:]:
        if line.startswith(". ") or line.startswith("------") or line.startswith("      name:"):  # the next command, or the end of the log
            break
        shown.append(line.rstrip())
    while shown and not shown[-1]:
        shown.pop()
    want = [line.rstrip() for line in (REFERENCE / reference).read_text(encoding="utf-8").rstrip("\n").splitlines()]
    check(masked("\n".join(shown)) == masked("\n".join(want)), f"the summary shown equals {reference} (build time masked)")


def help_text_is_clean(path):
    """The text of a help file that translate rendered: not empty, and without SMCL that was not understood (a {directive...} left as it is)"""
    text = Path(path).read_text(encoding="utf-8", errors="replace")
    left = re.findall(r"\{(?:p|cmd|opt|opth|it|bf|synopt|synopthdr|synoptline|p2col|p2colset|p2colreset|title|pstd|phang|phang2|help|helpb|"
                      r"browse|marker|viewerjumpto|vieweralsosee|err|res|txt|hline|c|space|smcl|dlgtab|depvar|varlist|ifin|newvar)\b[^}\n]*\}", text)
    check(len(text.strip()) > 200 and not left, f"{Path(path).name}: rendered, no SMCL left over{'' if not left else ': ' + ', '.join(left[:3])}")


def text_in_log(log, reference, start):
    """The text that a text log caught from its line that starts with `start` up to the next command equals a file of the reference, line for
    line (trailing blanks aside)"""
    lines = Path(log).read_text(encoding="utf-8").splitlines()
    first = next(i for i, line in enumerate(lines) if line.startswith(start))
    shown = []
    for line in lines[first:]:
        if line.startswith(". ") or line.startswith("------") or line.startswith("      name:"):
            break
        shown.append(line.rstrip())
    while shown and not shown[-1]:
        shown.pop()
    want = [line.rstrip() for line in (REFERENCE / reference).read_text(encoding="utf-8").rstrip("\n").splitlines()]
    check(shown == want, f"the text shown equals {reference}")


def reference_values(path):
    """A values file of the reference: name, then its numbers, a line per result"""
    out = {}
    for line in (REFERENCE / path).read_text(encoding="utf-8").splitlines():
        name, *numbers = line.split(" ")
        out[name] = [float(v) for v in numbers]
    return out


def _same(got, want):
    return len(got) == len(want) and all(a == b or (a is None and b != b) for a, b in zip(got, want))


def matrix_equals(matrix, path, name, column=None, by_columns=False, tolerance=0):
    """A column of a Stata matrix (by its column name), or the whole matrix read column by column, equals a result of a values file exactly
    (Stata's missing = NaN)"""
    values = [[None if v >= sfi.Missing.getValue() else v for v in row] for row in sfi.Matrix.get(matrix)]
    if column is not None:
        j = list(sfi.Matrix.getColNames(matrix)).index(column)
        got = [row[j] for row in values]
    else:
        got = [values[i][j] for j in range(len(values[0])) for i in range(len(values))] if by_columns else [v for row in values for v in row]
    want = reference_values(path)[name]
    if tolerance:
        check(len(got) == len(want) and all(abs(a - b) <= tolerance * abs(b) for a, b in zip(got, want)), f"{matrix} equals {path}:{name} to {tolerance}")
        return
    check(_same(got, want), f"{matrix}{'' if column is None else ' ' + column} equals {path}:{name} exactly")


def equal_to_values(variables, path, name, first=None):
    """The variables, one after the other (each in its first `first` observations), equal a result of a values file exactly"""
    got = [v for var in ([variables] if isinstance(variables, str) else variables) for v in column(var)[:first]]
    check(_same(got, reference_values(path)[name]), f"{variables} equals {path}:{name} exactly")


def cv_equals(kind, name):
    """e(cv_stats), e(cv_trials), the variable fold and the predictions of the chosen model at the first 9 observations equal the results `name` of
    studies/<kind>.txt"""
    path = f"studies/{kind}.txt"
    want = reference_values(path)
    for matrix, prefix in (("e(cv_stats)", ""), ("e(cv_trials)", "trial_")):
        if prefix and name in ("cv", "cv_more"):
            continue
        for column_name in sfi.Matrix.getColNames(matrix):
            if f"{name}.{prefix}{column_name}" in want:
                matrix_equals(matrix, path, f"{name}.{prefix}{column_name}", column=column_name)
    equal_to_values("fold", path, f"{name}.folds")
    sfi.SFIToolkit.stata("predict __cv_p")
    equal_to_values("__cv_p", path, f"{name}.prediction", first=9)
    sfi.SFIToolkit.stata("drop __cv_p")


def same_leaf_equals(kind, sample, tree):
    """r(same_leaf) of that sample (1 or 2) and tree at the first 9 observations equals R's node_prediction_training_data_indices()"""
    want = reference_values(f"nodes/{kind}.txt")["same_leaf_samples_1_2"]  # 9 rows x 2 samples x trees x training rows
    got = sfi.Matrix.get("r(same_leaf)")
    trees = int(sfi.Scalar.getValue("r(num_trees)"))
    right = all(got[i][j] == want[i + 9 * (sample - 1 + 2 * (tree - 1 + trees * j))] for i in range(9) for j in range(len(got[0])))
    check(right and len(want) == 18 * trees * len(got[0]), f"r(same_leaf) of sample {sample} and tree {tree} is R's")


def message(folder, name, file="messages.txt"):
    """The lines of the text `name` of <folder>/<file>, the time of a build masked"""
    out, inside = [], False
    for line in (REFERENCE / folder / file).read_text(encoding="utf-8").splitlines():
        if line.startswith("== "):
            inside = line == f"== {name}"
        elif inside:
            out.append(masked(line.rstrip()))
    while out and folder != "studies" and not out[-1]:  # an empty line before the next name
        out.pop()
    return out


def lines_in_log(log, name, folder="studies", file="messages.txt"):
    """The text `name` of <folder>/<file> is in the log, line for line (the time of a build masked)"""
    want = [line.rstrip() for line in message(folder, name, file)]
    shown = [masked(line.rstrip()) for line in Path(log).read_text(encoding="utf-8").splitlines()]
    found = any(shown[i:i + len(want)] == want for i in range(len(shown)))
    check(bool(want) and found, f"{log} has the text {name} of {folder}/{file}")


def has_md5(file, folder, name):
    """The MD5 sum of the file is the text `name` of <folder>/messages.txt"""
    import hashlib

    check([hashlib.md5(Path(file).read_bytes()).hexdigest()] == message(folder, name), f"{file} has the MD5 sum {name} of {folder}/messages.txt")


def csv_equals(file, columns, path, name):
    """The columns of a CSV file, one after the other, equal a result of a values file exactly"""
    got = read_csv(file)
    check(_same([v for c in columns.split() for v in got[c]], reference_values(path)[name]), f"{file}: {columns} equals {path}:{name} exactly")


def scalar_equals(scalar, path, name):
    got, want = sfi.Scalar.getValue(scalar), reference_values(path)[name][0]
    check(got == want, f"{scalar} equals {path}:{name} exactly ({got!r}, {want!r})")


_estimates = {}


def _all_of_e():
    """Everything in e() but the functions: name -> value"""
    out = {}
    for kind in ("scalars", "macros", "matrices"):
        sfi.SFIToolkit.stata(f"global BM_NAMES : e({kind})")
        for name in sfi.Macro.getGlobal("BM_NAMES").split():
            e = f"e({name})"
            out[name] = (sfi.Scalar.getValue(e) if kind == "scalars" else sfi.Macro.getGlobal(e) if kind == "macros"
                         else (sfi.Matrix.get(e), sfi.Matrix.getRowNames(e), sfi.Matrix.getColNames(e)))
    return out


def keep_estimates(key):
    _estimates[key] = _all_of_e()


def same_estimates(key, cmdline):
    """e() after bart_machine_wait is what the waiting command posted (keep_estimates), but for the command line and that there is no e(sample)"""
    want, got = dict(_estimates[key]), _all_of_e()
    want.update(cmdline=cmdline, has_esample="0")
    different = sorted(name for name in want.keys() | got.keys() if want.get(name) != got.get(name))
    check(len(got) > 12 and not different, f"e() of {got.get('cmd')} is the same after bart_machine_wait ({len(got)} results; different: {different})")


def same_text(a, b):
    """Two text logs show the same, the time of a build masked"""
    def shown(log):
        lines = [masked(line.rstrip()) for line in Path(log).read_text(encoding="utf-8").splitlines()]
        lines = lines[next(i for i, line in enumerate(lines) if line.strip().startswith("opened on:")) + 1:]
        return [line for line in lines[:next(i for i, line in enumerate(lines) if line.startswith("      name:"))] if line and not line.startswith(("note: ", ". "))]
    first, second = shown(a), shown(b)
    check(len(first) > 5 and first == second, f"{a} and {b} show the same ({len(first)} lines; first difference: {next((p for p in zip(first, second) if p[0] != p[1]), None)})")
