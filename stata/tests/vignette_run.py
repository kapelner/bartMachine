"""Runs bartmachine_vignette.do without Stata, writes its outputs into bartmachine_vignette.sthlp, and compares its numbers with R's.

    python stata/tests/vignette_run.py            # runs the do-file, writes the help file and the theory, compares with R's numbers
    python stata/tests/vignette_run.py --no-run   # only compares the numbers of the last run (stata/tests/_vignette/numbers.json)
    python stata/tests/vignette_run.py --no-run --help-only   # and writes the help file from the outputs of the last run, without running

The text of the help file is stata/tests/vignette.src.md (Markdown); vignette_markdown.py makes the template vignette_help.smcl from it, which
this script does first (in every mode but --compare-dump).

There is no Stata here, so this script reads the do-file and plays the part of Stata for it:

- Every command of the package (bart_machine, predict after it, k_fold_cv, cov_importance_test, ...) runs through the compiled plugin that
  its ado file calls, with the local macros that the ado file sets, against the stand-in for Stata of tests/host.py. What the ado file itself displays and returns after the call (the header of a model, r() and e()) is done here
  as the ado file says.
- Stata's own commands that the do-file uses (import delimited, egen rowmiss, generate, replace, summarize, display, regress, swilk, ttest,
  tabulate, list, ...) are computed here in Python, for the few forms that the do-file uses. Their output is shown in a plain form, not in
  Stata's layout. swilk and ttest are computed with SciPy (R's algorithms); Stata's swilk may differ from R's shapiro.test in the last digits.

So the outputs in the help file are those of the package's plugin, not of Stata. The numbers are recorded by the line of the block of R's
vignette (the "* ==> N" lines of the do-file) and compared with bindings/vignette/r_outputs.txt, as python/docs/check_vignette.py does for the
notebook of the Python package: the same SPEC, the same rule (a number agrees if it rounds to R's printed one, to R's digits). Exits with 1 if a
number differs or is missing."""
import copy
import csv
import json
import os
import re
import shutil
import sys
import tempfile
import time
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
STATA = HERE.parent
REPO = STATA.parent
sys.path.insert(0, str(HERE))

import host  # noqa: E402  (the stand-in for Stata)

import vignette_markdown  # noqa: E402  (beside this script)

DO_FILE = STATA / "bartmachine_vignette.do"
HELP_SOURCE = HERE / "vignette_help.smcl"
HELP = STATA / "bartmachine_vignette.sthlp"
THEORY = STATA / "bartmachine_vignette_theory.md"
WORK = HERE / "_vignette"
NUMBERS = WORK / "numbers.json"
R_OUTPUTS = REPO / "bindings" / "vignette" / "r_outputs.txt"
MISSING = host.MISSING


# ---------------------------------------------------------------------------------------------------------------------------------------------
# The data, as the stand-in holds them

def state():
    return host.state


def is_missing(v):
    return v == "" if isinstance(v, str) else (v is None or v != v or v >= MISSING)


def column(name):
    """A variable as a NumPy array: floats with NaN for missing, or objects (strings) for a string variable"""
    values = state().variables[name]
    if values and isinstance(values[0], str):
        return np.array(values, dtype=object)
    return np.array([np.nan if v >= MISSING else v for v in values], dtype=np.float64)


def store(name, values, rows=None):
    """Sets a numeric variable (new or not) from an array, NaN as missing; rows: only those (a boolean mask)"""
    s = state()
    values = np.broadcast_to(np.asarray(values, dtype=np.float64), (s.obs,))
    old = s.variables.get(name)
    new = []
    for i in range(s.obs):
        if rows is not None and not rows[i]:
            new.append(old[i] if old is not None else MISSING)
        else:
            new.append(MISSING if values[i] != values[i] else float(values[i]))
    s.variables[name] = new


def visible():
    return [name for name in state().variables if not name.startswith("__")]


class Interpreter:
    def __init__(self, work):
        self.work = work
        self.locals = {}
        self.r = {}
        self.e = {}
        self.matrices = {}  # by name; r() and e() matrices are in self.r, self.e
        self.stored = {}
        self.saved = []
        self.datasets = {}  # those of save, by name
        self.esample = None  # a boolean mask of the observations of the current data, or None
        self.out = []
        self.quiet = False
        self.temp = 0

    # ---- output
    def say(self, text=""):
        if not self.quiet:
            self.out.extend(str(text).split("\n"))

    # ---- macros
    def expand(self, line):
        def value(m):
            name = m.group(1)
            inner = re.fullmatch(r"([rec])\((\w+)\)", name)
            if inner:
                where = {"r": self.r, "e": self.e}.get(inner.group(1))
                if inner.group(1) == "c":
                    return {"tmpdir": str(self.work)}[inner.group(2)]
                v = where.get(inner.group(2), "")
                return number_text(v) if isinstance(v, float) else str(v)
            return self.locals.get(name, "")
        for _ in range(5):  # nested macros
            new = re.sub(r"`([^`'\"]*)'", value, line)
            if new == line:
                break
            line = new
        return line

    # ---- expressions: Stata's, for the forms the do-file uses, evaluated with NumPy over the observations
    def evaluate(self, text, scalar=False):
        text = text.strip()
        names = {}

        def matrix_element(m):
            key = f"__m{len(names)}"
            names[key] = (m.group(1), m.group(2))
            return key
        text = re.sub(r"rowsof\((\w+)\)", lambda m: str(len(self.matrices[m.group(1)]["values"])), text)
        expr = re.sub(r"\b([A-Z][A-Z0-9_]*)\[([^\]]*)\]", matrix_element, text)
        expr = re.sub(r"!missing\((\w+)\)", r"(\1 == \1)", expr)  # NaN is missing here, and differs from itself
        expr = re.sub(r"\b([re])\((\w+)\)", lambda m: f"__{m.group(1)}['{m.group(2)}']", expr)
        expr = expr.replace("^", "**")
        # the value of one observation: a variable[number], of variables only (a matrix has a name in capitals)
        for name, i in re.findall(r"\b([a-z_]\w*)\[(\d+)\]", expr):
            expr = expr.replace(f"{name}[{i}]", repr(float(column(name)[int(i) - 1])))
        if " | " in expr:
            expr = "(" + ") | (".join(expr.split(" | ")) + ")"
        if " & " in expr:
            expr = "(" + ") & (".join(expr.split(" & ")) + ")"
        env = {"abs": np.abs, "sqrt": np.sqrt, "exp": np.exp, "ln": np.log, "mod": np.mod, "cond": lambda c, a, b: np.where(c, a, b), "__r": self.r,
               "__e": self.e, "_n": np.arange(1, state().obs + 1, dtype=np.float64)}
        for key, (matrix, index) in names.items():
            i, j = [int(self.evaluate(part, scalar=True)) for part in split_top(index)]
            env[key] = self.matrices[matrix]["values"][i - 1][j - 1]
        if not scalar:
            for name in visible():
                if re.search(rf"\b{name}\b", expr):
                    env[name] = column(name)
        result = eval(expr, env)  # noqa: S307  (the do-file of this package)
        if isinstance(result, np.ndarray) and result.dtype == bool:
            result = result.astype(np.float64)
        return result

    def rows(self, words):
        """The observations of `if exp` and `in a/b` at the end of a command: (the rest of the words, a boolean mask or None)"""
        text = " ".join(words)
        mask = None
        m = re.search(r"\bin (\d+)(?:/(\d+))?", text)
        if m:
            first, last = int(m.group(1)), int(m.group(2) or m.group(1))
            mask = np.zeros(state().obs, dtype=bool)
            mask[first - 1:last] = True
            text = text[: m.start()] + text[m.end():]
        m = re.search(r"\bif (.*)$", text)
        if m:
            condition = np.asarray(self.evaluate(m.group(1)), dtype=np.float64) != 0
            mask = condition if mask is None else mask & condition
            text = text[: m.start()]
        return text.strip(), mask

    def touse(self, mask, default_esample=True):
        """The variable marksample makes, as __touse"""
        s = state()
        if mask is None:
            mask = np.ones(s.obs, dtype=bool)
            if default_esample and self.e.get("has_esample") == "1" and self.esample is not None and len(self.esample) == s.obs:
                mask = self.esample.copy()
        s.variables["__touse"] = [1.0 if v else 0.0 for v in mask]
        return mask

    # ---- the package's commands, as their ado files call the plugin
    def call(self, command, **macros):
        s = state()
        s.locals = {"bm_" + k: str(v) for k, v in macros.items()}
        for j, name in enumerate(("m_inclusion", "m_importance", "m_mean", "m_sd", "m_select", "m_permuted", "m_cv", "m_rmse", "m_pd", "m_results", "m_counts", "m_tests",
                                   "m_errors", "m_confusion")):
            s.locals.setdefault("bm_" + name, f"__00000{j}")
        s.displayed, s.errors = [], []
        host.run(command)
        shown = "".join(s.displayed).rstrip("\n")
        if s.locals.get("bm_rc") != "0":
            raise RuntimeError(f"{command} failed: {''.join(s.errors)}")
        if shown:
            self.say(shown)
        return {k[3:]: v for k, v in s.locals.items()}

    def matrix_of(self, macros, macro):
        m = state().matrices[macros[macro]]
        values = [[None if v >= MISSING else v for v in row] for row in m["values"]]
        return {"values": values, "rows": list(m["rows"]), "cols": list(m["cols"])}

    def post_model(self, macros, esample, cmd_line):
        self.e = {"N": float(macros["n"]) if macros["n"] not in ("", ".") else None, "cmd": "bart_machine", "has_esample": "1" if esample is not None else "0"}
        for name in ("classification", "class0", "class1", "num_trees", "num_samples", "num_chains", "num_burn_in", "thin", "num_features", "rhat",
                     "sigsq_mean", "ess_bulk", "ess_tail", "usemissing", "num_classes"):
            v = macros[name]
            self.e[name] = None if v in ("", ".") else float(v)
        self.e.update(classes=macros.get("classes", ""), method=macros.get("method", ""), engine_version=macros["engine"], features=macros["features"], factorvars=macros["factorvars_out"],
                      indepvars=macros["indepvars_out"], depvar=macros["depvar_out"], model_name=macros["name"], cmdline=cmd_line)
        self.e["inclusion"] = self.matrix_of(macros, "m_inclusion")
        self.esample = esample
        self.display_model()

    def display_model(self, probrule="0.5"):
        e = self.e
        self.say("")
        if e.get("num_classes") is not None and e["num_classes"] >= 3:
            self.say(f"Bayesian additive regression trees: {e['num_classes']:.0f} classes ({e['method']}){'':7s} Number of obs = {e['N']:8.0f}")
            self.say(f"Classes of {e['depvar']}: {e['classes']}")
        elif e["classification"] == 1:
            self.say(f"Bayesian additive regression trees: classification{'':7s} Number of obs = {e['N']:8.0f}")
            self.say(f"Probability modelled: {e['depvar']} = {number_text(e['class1'])}")
        else:
            n = "" if e["N"] is None else f"{e['N']:8.0f}"
            self.say(f"Bayesian additive regression trees: regression{'':11s} Number of obs = {n}")
            self.say(f"Response: {e['depvar']}")
        self.say(f"Predictors: {e['indepvars']}")
        self.say("   ".join(f"{label} = {number_text(e[name])}" for label, name in  # "." for what a model with three or more classes does not tell
                            (("Trees", "num_trees"), ("draws", "num_samples"), ("chains", "num_chains"), ("burn-in", "num_burn_in"))))
        number = lambda name, digits: "     ." if e[name] is None else f"{e[name]:6.{digits}f}"  # noqa: E731  (few draws have none: missing in Stata)
        what = "Convergence (number of leaves):" if e["classification"] == 1 else "Convergence (sigma^2):"
        self.say(f"{what}  R-hat = {number('rhat', 3)}   ESS bulk = {number('ess_bulk', 0)}   ESS tail = {number('ess_tail', 0)}")
        if e["rhat"] is not None and 1.05 < e["rhat"]:
            self.say("note: R-hat is above 1.05; the chains may not agree. Consider a longer num_burn_in() or more num_samples().")
        self.say(f"Model {e['model_name']} is in memory (engine {e['engine_version']}); see help bartmachine for what can be done with it.")
        # as Display in bart_machine.ado: R's summary() of a regression or a classification of two classes
        if not (e.get("num_classes") is not None and 3 <= e["num_classes"]):
            before = len(self.out)
            self.call("summary", model=e["model_name"], probrule=probrule)
            self.last_summary = "\n".join(self.out[before:]).split("\n")

    def varlist(self, words):
        """unab: names, and ranges a-b in the order of the dataset"""
        names, order = [], visible()
        for word in words:
            if "-" in word and not word.startswith("-"):
                a, b = word.split("-")
                names += order[order.index(a): order.index(b) + 1]
            else:
                names.append(word)
        return names

    def bart_machine(self, rest, line, command="fit"):
        spec, _, options = rest.partition(",")
        spec, mask = self.rows(spec.split())
        terms = spec.split()
        depvar, factorvars, indepvars = terms[0], [], []
        for term in terms[1:]:
            factor = term.startswith("i.")
            for v in self.varlist([term[2:] if factor else term]):
                if factor or isinstance(state().variables[v][0], str):
                    factorvars.append(v)
                indepvars.append(v)
        mask = self.touse(mask, default_esample=False) & ~np.isnan(column(depvar))
        self.touse(mask, default_esample=False)
        macros = self.call(command, depvar=depvar, indepvars=" ".join(dict.fromkeys(indepvars)), factorvars=" ".join(dict.fromkeys(factorvars)),
                           touse="__touse", options=options.strip(), **({"m_cv_stats": "__cv_stats", "m_cv_trials": "__cv_trials"} if command == "fit_cv" else {}))
        if macros.get("building") == "1":  # nowait: there is no model yet, which bart_machine_wait posts
            self.e, self.esample = {}, None
            return
        self.post_model(macros, mask, line)
        if macros.get("has_cv_stats") == "1":
            self.e["cv_stats"] = self.matrix_of(macros, "m_cv_stats")

    def model_command(self, command, words, extra, display=None):
        text = " ".join(words)
        head, _, options = text.partition(",")
        head, mask = self.rows(head.split())
        self.touse(mask)
        macros = self.call(command, touse="__touse", model=self.e.get("model_name", ""), options=options.strip(), clevel="95", **extra(head))
        if display:
            display(macros)
        return macros

    def list_matrix(self, m, fmt="%9.4f", title=None):
        if title:
            self.say(title)
        width = max([len(r) for r in m["rows"]] + [8])
        wide = [max(12, len(c) + 2) for c in m["cols"]]
        self.say(" " * (width + 1) + "".join(f"{c:>{w}s}" for c, w in zip(m["cols"], wide)))
        for name, row in zip(m["rows"], m["values"]):
            self.say(f"{name:>{width}s} " + "".join(f"{format_number(fmt, v):>{w}s}" for v, w in zip(row, wide)))

    # ---- one line of the do-file
    def run(self, line, block=None):
        quiet_before = self.quiet
        words = line.split()
        if words and words[0] in ("quietly", "qui"):
            self.quiet = True
            line = line.split(None, 1)[1]
        try:
            self._run(line)
        finally:
            self.quiet = quiet_before

    def _run(self, raw):
        line = self.expand(raw)
        command = re.match(r"[^\s,]+", line).group(0)
        rest = line[len(command):].strip()
        words = [command] + rest.split()
        s = state()
        if command == "set" and rest.split()[:1] == ["type"]:  # set type double: the stand-in keeps every number as a double anyway
            return
        if command == "set" and rest.split()[:1] == ["obs"]:  # more observations: missing, and not of the estimation sample
            more = int(rest.split()[1]) - s.obs
            assert more >= 0, raw
            for values in s.variables.values():
                values.extend(["" if values and isinstance(values[0], str) else MISSING] * more)
            if self.esample is not None:
                self.esample = np.concatenate([self.esample, np.zeros(more, dtype=bool)])
            s.obs += more
            return
        if command in ("version",):
            return
        if command == "clear":
            s.variables, s.obs, s.var_labels, s.value_labels = {}, 0, {}, {}
            self.esample = None
            if rest == "all":
                self.e, self.r, self.stored, self.matrices = {}, {}, {}, {}
            return
        if command == "local":
            m = re.match(r"(\w+)\s*=\s*(.*)$", rest)
            if m:
                self.locals[m.group(1)] = number_text(float(self.evaluate(m.group(2), scalar=True)))
                return
            m = re.match(r"(\w+)\s*:\s*list\s+(\w+)\s*-\s*(\w+)$", rest)
            if m:
                drop = set(self.locals.get(m.group(3), "").split())
                self.locals[m.group(1)] = " ".join(w for w in self.locals.get(m.group(2), "").split() if w not in drop)
                return
            m = re.match(r"(\w+)\s*:\s*word\s+(\d+)\s+of\s+(.*)$", rest)
            if m:
                self.locals[m.group(1)] = m.group(3).split()[int(m.group(2)) - 1]
                return
            m = re.match(r"(\w+)\s*:\s*display\s+(.*)$", rest)
            if m:
                self.locals[m.group(1)] = "".join(int(n) * t for n, t in re.findall(r'_dup\((\d+)\)\s*"([^"]*)"', m.group(2)))
                return
            m = re.match(r"(\w+)\s*:\s*list\s+sort\s+(\w+)$", rest)
            if m:
                self.locals[m.group(1)] = " ".join(sorted(self.locals.get(m.group(2), "").split()))
                return
            m = re.match(r'(\w+)\s*:\s*dir\s+"([^"]*)"\s+files\s+"([^"]*)"$', rest)
            if m:  # the names of the files, each in quotes, as Stata gives them
                self.locals[m.group(1)] = " ".join(f'"{path.name}"' for path in sorted(Path(m.group(2)).glob(m.group(3))))
                return
            name, _, value = rest.partition(" ")
            self.locals[name] = value.strip().strip('"')
            return
        if command == "tempfile":
            self.temp += 1
            self.locals[rest] = str(self.work / f"temp{self.temp}")
            return
        if command == "import":
            m = re.match(r'delimited using "?([^",]+)"?\s*,\s*clear$', rest)
            self.import_csv(m.group(1))
            return
        if command == "egen":
            m = re.match(r"(\w+)\s*=\s*rowmiss\(_all\)$", rest)
            names = visible()
            counts = [sum(is_missing(s.variables[v][i]) for v in names) for i in range(s.obs)]
            store(m.group(1), counts)
            return
        if command == "drop":
            if rest.startswith("if "):
                _, mask = self.rows(words[1:])
                self.keep(~mask)
            else:
                for v in self.varlist(rest.split()):
                    del s.variables[v]
                    s.var_labels.pop(v, None)
            return
        if command == "ds":
            m = re.match(r"(.*),\s*not$", rest)
            drop = set(self.varlist(m.group(1).split()))
            self.r = {"varlist": " ".join(v for v in visible() if v not in drop)}
            return
        if command == "preserve":
            self.saved.append((copy.deepcopy((s.variables, s.obs, s.var_labels, s.value_labels)), None if self.esample is None else self.esample.copy()))
            return
        if command == "restore":
            if rest.replace(" ", "") == ",preserve":  # the data as they were, which stay kept for another restore
                self.saved.append((copy.deepcopy(self.saved[-1][0]), None if self.saved[-1][1] is None else self.saved[-1][1].copy()))
            (s.variables, s.obs, s.var_labels, s.value_labels), self.esample = self.saved.pop()
            return
        if command in ("summarize", "sum"):
            head, _, options = rest.partition(",")
            head, mask = self.rows(head.split())
            for name in self.varlist(head.split()):
                x = column(name)
                x = x[(mask if mask is not None else np.ones(len(x), bool)) & ~np.isnan(x)]
                self.r = {"N": float(len(x)), "sum": float(x.sum()), "mean": float(x.mean()), "Var": float(x.var(ddof=1)) if len(x) > 1 else None,
                          "sd": float(x.std(ddof=1)) if len(x) > 1 else None, "min": float(x.min()), "max": float(x.max())}
                if "meanonly" not in options:
                    self.say(f"    Variable |        Obs        Mean    Std. dev.       Min        Max")
                    self.say(f"{name[-12:]:>12s} | {len(x):10d} {x.mean():11.7g} {self.r['sd']:11.7g} {x.min():10.7g} {x.max():10.7g}")
            return
        if command in ("display", "di"):
            self.say(self.display(rest))
            return
        if command in ("generate", "gen", "replace"):
            m = re.match(r"(?:double\s+)?(\w+)\s*=\s*(.*)$", rest)
            name, expr = m.group(1), m.group(2)
            expr, mask = self.rows(expr.split())
            numbered = re.fullmatch(r'"(\w+)" \+ string\(_n\)', expr.strip())
            if numbered:  # a string variable: a text and the number of the observation
                s.variables[name] = [f"{numbered.group(1)}{i + 1}" if mask is None or mask[i] else "" for i in range(s.obs)]
                return
            earlier = re.fullmatch(r"(\w+)\[_n - (\d+)\]", expr.strip())
            if earlier:  # the value of an earlier observation, of a variable of numbers or of texts
                source, lag = list(s.variables[earlier.group(1)]), int(earlier.group(2))
                assert command == "replace" and mask is not None and np.flatnonzero(mask).min() >= lag, raw
                for i in np.flatnonzero(mask):
                    s.variables[name][i] = source[i - lag]
                return
            if expr.strip() == ".":
                values = np.full(s.obs, np.nan)
            else:
                values = self.evaluate(expr)
            store(name, values, mask)
            return
        if command in ("foreach", "while"):
            raise AssertionError(f"{command} is run as a block")
        if command == "sleep":  # milliseconds
            time.sleep(float(rest) / 1000)
            return
        if command == "sort":
            order = np.argsort(column(rest), kind="stable")
            for name, values in s.variables.items():
                s.variables[name] = [values[i] for i in order]
            if self.esample is not None:
                self.esample = self.esample[order]
            return
        if command == "correlate":
            a, b = [column(name) for name in rest.split()]
            self.r = {"N": float(len(a)), "rho": float(np.corrcoef(a, b)[0, 1])}
            self.say(f"correlation of {rest.split()[0]} and {rest.split()[1]}: {self.r['rho']:.4f}")
            return
        if command == "save":  # a dataset, which the stand-in keeps in memory
            self.datasets[rest.split(",")[0].strip()] = copy.deepcopy((s.variables, s.obs, s.var_labels, s.value_labels))
            return
        if command == "use":
            s.variables, s.obs, s.var_labels, s.value_labels = copy.deepcopy(self.datasets[rest.split(",")[0].strip()])
            self.esample = None
            return
        if command == "append":  # append using "file": the observations of a dataset after those in memory, missing where one has no such variable
            variables, obs, _, _ = self.datasets[re.match(r"using\s+(.*)$", rest).group(1).strip()]
            for name in dict.fromkeys([*s.variables, *variables]):
                have = s.variables.get(name, [MISSING] * s.obs) + list(variables.get(name, [MISSING] * obs))
                assert len({isinstance(v, str) for v in have}) == 1, f"{raw}: {name} is a string in one of the two"
                s.variables[name] = have
            s.obs += obs
            self.esample = None
            return
        if command == "bysort":  # bysort group (within): replace v = v[1], and generate v = _N - 1
            group, within, what, name, value = re.match(r"(\w+) \((\w+)\): (generate|replace) (\w+) = (.*)$", rest).groups()
            order = np.lexsort((column(within), column(group)))
            for other, values in s.variables.items():
                s.variables[other] = [values[i] for i in order]
            groups = column(group)
            _, first, number, sizes = np.unique(groups, return_index=True, return_inverse=True, return_counts=True)
            if value == "_N - 1":
                store(name, sizes[number] - 1)
            else:
                assert value == f"{name}[1]", raw
                store(name, column(name)[first[number]])
            self.esample = None
            return
        if command == "gsort":  # gsort -v: the largest first, missing values last
            x = column(re.match(r"-(\w+)$", rest).group(1))
            order = np.argsort(np.where(np.isnan(x), np.inf, -x), kind="stable")
            for name, values in s.variables.items():
                s.variables[name] = [values[i] for i in order]
            return
        if command == "svmat":  # svmat double M, names(stub): the columns of a matrix as variables stub1, stub2, ...
            matrix, stub = re.match(r"double (\w+), names\((\w+)\)$", rest).groups()
            rows = self.matrices[matrix]["values"]
            for j in range(len(rows[0])):
                store(f"{stub}{j + 1}", [row[j] for row in rows] + [np.nan] * (s.obs - len(rows)))
            return
        if command == "expand":  # expand 2, generate(copy): every observation twice, the copies after all others
            new = re.match(r"2\s*,\s*generate\((\w+)\)$", rest).group(1)
            for values in s.variables.values():
                values.extend(list(values))
            s.variables[new] = [0.0] * s.obs + [1.0] * s.obs
            if self.esample is not None:
                self.esample = np.concatenate([self.esample, np.zeros(s.obs, dtype=bool)])
            s.obs *= 2
            return
        if command == "format":  # format x %21.15g, for export delimited, datafmt
            names, self.datafmt = rest.rsplit(None, 1)
            return
        if command == "export":
            m = re.match(r'delimited (.*) using "?([^",]+?)"?\s*,\s*datafmt replace$', rest)
            names, digits = self.varlist(m.group(1).split()), int(re.match(r"%\d+\.(\d+)g", self.datafmt).group(1))
            lines = [",".join(names)] + [",".join(f"{s.variables[name][i]:.{digits}g}" for name in names) for i in range(s.obs)]
            Path(m.group(2)).write_text("\n".join(lines) + "\n")
            return
        if command == "encode":
            m = re.match(r"(\w+)\s*,\s*generate\((\w+)\)$", rest)
            source, target = m.group(1), m.group(2)
            levels = sorted({v for v in s.variables[source] if v != ""})
            codes = {text: float(j + 1) for j, text in enumerate(levels)}
            s.variables[target] = [codes[v] if v != "" else MISSING for v in s.variables[source]]
            s.value_labels[target] = {int(c): t for t, c in codes.items()}
            s.var_labels[target] = target
            return
        if command == "label":
            m = re.match(r"values\s+(\w+)\s+(\w+)$", rest)
            s.var_labels[m.group(1)] = m.group(2)
            return
        if command == "regress":
            self.regress(rest)
            return
        if command == "estimates":
            action, name = rest.split()
            if action == "store":
                self.stored[name] = (copy.deepcopy(self.e), None if self.esample is None else self.esample.copy())
            else:
                self.e, self.esample = copy.deepcopy(self.stored[name][0]), self.stored[name][1]
                if self.esample is not None and len(self.esample) != s.obs:  # other data in memory now: Stata has no e(sample) of them
                    self.esample = None
            return
        if command == "matrix":
            m = re.match(r"(\w+) = J\((\d+), (\d+), \.\)$", rest)
            if m:  # a matrix of missing values
                num_rows, num_cols = int(m.group(2)), int(m.group(3))
                self.matrices[m.group(1)] = {"values": [[MISSING] * num_cols for _ in range(num_rows)], "rows": [f"r{i + 1}" for i in range(num_rows)],
                                             "cols": [f"c{j + 1}" for j in range(num_cols)]}
                return
            m = re.match(r"(row|col)names (\w+) = (.*)$", rest)
            if m:
                self.matrices[m.group(2)][m.group(1) + "s"] = m.group(3).split()
                return
            m = re.match(r"(\w+)\[(\d+), (\d+)\] = (.*)$", rest)
            if m:
                self.matrices[m.group(1)]["values"][int(m.group(2)) - 1][int(m.group(3)) - 1] = float(self.evaluate(m.group(4), scalar=True))
                return
            m = re.match(r"(\w+)\s*=\s*(\w+)\[1\.\.\., (\d+)\.\.(\d+)\]$", rest)
            if m:  # some columns of a matrix
                given, chosen = self.matrices[m.group(2)], slice(int(m.group(3)) - 1, int(m.group(4)))
                self.matrices[m.group(1)] = {"values": [row[chosen] for row in given["values"]], "rows": list(given["rows"]), "cols": given["cols"][chosen]}
                return
            m = re.match(r"(?:list\s+)?(\w+|[re]\(\w+\))(?:\s*=\s*([re])\((\w+)\))?\s*(?:,\s*format\((%[\d.]+f)\))?$", rest)
            if words[1] == "list":
                name = m.group(1)
                inner = re.fullmatch(r"([re])\((\w+)\)", name)
                matrix = ({"r": self.r, "e": self.e}[inner.group(1)][inner.group(2)]) if inner else self.matrices[name]
                self.list_matrix(matrix, m.group(4) or "%9.4f")
            else:
                self.matrices[m.group(1)] = copy.deepcopy({"r": self.r, "e": self.e}[m.group(2)][m.group(3)])
            return
        if command == "list":
            head, mask = self.rows(words[1:])
            names = self.varlist(head.split())
            wide = [max(14, len(n) + 2) for n in names]
            self.say("     " + "".join(f"{n:>{w}s}" for n, w in zip(names, wide)))
            # without in or if, every observation, as Stata lists them
            for i in (range(state().obs) if mask is None else np.flatnonzero(mask)):
                self.say(f"{i + 1:4d}." + "".join(f"{self.shown(n, i):>{w}s}" for n, w in zip(names, wide)))
            return
        if command == "checksum":
            path = Path(rest.strip().strip('"'))
            # r(checksum) is computed for no file here: that of a downloaded file is taken from the do-file, whose size is checked
            known = dict(re.findall(r"checksum \"[^\"]*?([\w.]+)\"\nassert r\(filelen\) == \d+ & r\(checksum\) == (\d+)", DO_FILE.read_text()))
            self.r = {"filelen": float(path.stat().st_size), "checksum": float(known.get(path.name, "nan"))}
            return
        if command == "capture":  # capture mkdir "folder" and capture confirm file "file"
            what, path = re.match(r'(mkdir|confirm file) "(.*)"$', rest).groups()
            self.rc = 0 if Path(path).exists() else 601
            if what == "mkdir":
                Path(path).mkdir(exist_ok=True)
            return
        if command == "if":  # if _rc copy "url" "file"
            url, path = re.match(r'_rc copy "(.*)" "(.*)"$', rest).groups()
            if self.rc:
                import urllib.request

                urllib.request.urlretrieve(url, path)
            return
        if command == "copy":
            source, target = re.match(r"(\S+)\s+([^\s,]+)\s*,\s*replace$", rest).groups()
            shutil.copyfile(source, target)
            return
        if command == "erase":
            Path(rest.strip().strip('"')).unlink()
            return
        if command == "assert":
            assert self.evaluate(rest, scalar=True), raw
            return
        if command == "count":
            _, mask = self.rows(words[1:])
            self.r = {"N": float(mask.sum())}
            self.say(f"  {int(mask.sum())}")
            return
        if command in ("tabulate", "tab"):
            a, b = rest.split()
            self.tabulate(a, b)
            return
        if command == "swilk":
            self.swilk(rest)
            return
        if command == "ttest":
            self.ttest(rest)
            return
        if command == "predict":
            self.predict(rest)
            return
        if command == "bart_machine_cv":
            self.bart_machine(rest, line, "fit_cv")
            return
        if command == "bart_machine":
            if not rest.strip() or rest.strip().startswith(","):  # replay
                m = re.search(r"prob_rule_class\(([^)]*)\)", rest)
                self.display_model(m.group(1) if m else "0.5")
                return
            self.bart_machine(rest, line)
            return
        handler = getattr(self, "cmd_" + command, None)
        if handler is None:
            raise NotImplementedError(f"the runner does not know the command of: {raw}")
        handler(words[1:])

    # ---- Stata's commands, computed here
    def import_csv(self, path):
        with open(path, newline="") as f:
            rows = list(csv.reader(f))
        s = state()
        s.variables, s.var_labels, s.value_labels = {}, {}, {}
        s.obs = len(rows) - 1
        for j, name in enumerate(rows[0]):
            values = [row[j] for row in rows[1:]]
            try:
                # as Stata's import delimited: the name without the characters a name cannot have (ph.ecog: phecog)
                s.variables[re.sub(r"[^a-z0-9_]", "", name.lower())] = [MISSING if v in ("", "NA") else float(v) for v in values]
            except ValueError:
                s.variables[name.lower()] = values
        self.esample = None

    def keep(self, mask):
        s = state()
        for name in list(s.variables):
            s.variables[name] = [v for v, k in zip(s.variables[name], mask) if k]
        if self.esample is not None:
            self.esample = self.esample[mask]
        s.obs = int(np.sum(mask))

    def shown(self, name, i):
        s = state()
        v = s.variables[name][i]
        if isinstance(v, str):
            return v
        if v >= MISSING:
            return "."
        label = s.value_labels.get(s.var_labels.get(name, ""), {})
        if int(v) == v and int(v) in label:
            return label[int(v)]
        return f"{v:.7g}"

    def display(self, text):
        out, i = [], 0
        fmt = None
        while i < len(text):
            if text[i].isspace():
                i += 1
            elif text.startswith("`\"", i):  # compound double quotes: the text may have quotes of its own
                j = text.index("\"'", i + 2)
                out.append(text[i + 2:j])
                i = j + 2
            elif text[i] == '"':
                j = text.index('"', i + 1)
                out.append(text[i + 1:j])
                i = j + 1
            elif text[i] == "%":
                m = re.match(r"%[\d.]+[fg]", text[i:])
                fmt = m.group(0)
                i += len(fmt)
            else:
                j = text.find('"', i)
                j = len(text) if j < 0 else j
                k = text.find("%", i)
                j = j if k < 0 else min(j, k)
                expr = text[i:j].strip()
                value = float(self.evaluate(expr, scalar=True))
                out.append(format_number(fmt, value) if fmt else f"{value:.8g}")
                fmt = None
                i = j
        return "".join(out)

    def regress(self, rest):
        terms = rest.split()
        y = column(terms[0])
        design = [np.ones(state().obs)]
        for term in terms[1:]:
            if term.startswith("i."):
                x = column(term[2:])
                levels = sorted(set(x[~np.isnan(x)]))
                design += [np.where(np.isnan(x), np.nan, x == level) for level in levels[1:]]  # the first level is the base
            else:
                design.append(column(term))
        F = np.column_stack(design)
        complete = np.isfinite(F).all(axis=1) & np.isfinite(y)
        coef, *_ = np.linalg.lstsq(F[complete], y[complete], rcond=None)
        fitted = F @ coef
        residuals = y - fitted
        rank = np.linalg.matrix_rank(F[complete])
        rss = float(np.sum(residuals[complete] ** 2))
        self.e = {"cmd": "regress", "N": float(complete.sum()), "rss": rss, "df_r": float(complete.sum() - rank), "__residuals": np.where(complete, residuals, np.nan)}
        self.esample = complete
        self.say(f"(regress computed by the runner: N = {int(complete.sum())}, rank = {rank}, RSS = {rss:.6g})")

    def swilk(self, name):
        from scipy import stats

        x = column(name)
        x = x[~np.isnan(x)]
        result = stats.shapiro(x)
        self.r = {"N": float(len(x)), "W": float(result.statistic), "p": float(result.pvalue)}
        self.say(f"Shapiro-Wilk test of {name}: N = {len(x)}, W = {result.statistic:.5f}, Prob = {result.pvalue:.5f}")
        self.say("  (computed by the runner with SciPy, which follows R's shapiro.test; Stata's swilk was not run)")

    def ttest(self, rest):
        from scipy import stats

        name = rest.split("==")[0].strip()
        x = column(name)
        x = x[~np.isnan(x)]
        result = stats.ttest_1samp(x, 0)
        self.r = {"N_1": float(len(x)), "mu_1": float(x.mean()), "t": float(result.statistic), "p": float(result.pvalue)}
        self.say(f"One-sample t test of {name} = 0: N = {len(x)}, mean = {x.mean():.6g}, t = {result.statistic:.4f}, Pr(|T| > |t|) = {result.pvalue:.5f}")
        self.say("  (computed by the runner with SciPy; Stata's ttest was not run)")

    def tabulate(self, a, b):
        s = state()
        xa, xb = column(a), column(b)
        keep = ~np.isnan(xa) & ~np.isnan(xb)
        la = sorted(set(xa[keep]))
        lb = sorted(set(xb[keep]))
        counts = np.array([[np.sum((xa == u) & (xb == v)) for v in lb] for u in la])
        label = lambda var, v: s.value_labels.get(s.var_labels.get(var, ""), {}).get(int(v), f"{v:g}")  # noqa: E731
        self.say(f"{a:>12s} | " + "".join(f"{label(b, v):>10s}" for v in lb) + f"{'Total':>10s}")
        for u, row in zip(la, counts):
            self.say(f"{label(a, u):>12s} | " + "".join(f"{c:10d}" for c in row) + f"{row.sum():10d}")
        self.say(f"{'Total':>12s} | " + "".join(f"{c:10d}" for c in counts.sum(axis=0)) + f"{counts.sum():10d}")
        self.r = {"N": float(counts.sum()), "__counts": counts}

    # ---- the package's commands
    def predict(self, rest):
        head, _, options = rest.partition(",")
        head, mask = self.rows(head.split())
        newvars = head.split()
        if self.e.get("cmd") == "regress":
            assert options.strip() == "residuals"
            store(newvars[0], self.e["__residuals"])
            return
        self.touse(mask, default_esample=False)
        self.call("predict", newvars=" ".join(newvars), touse="__touse", model=self.e["model_name"], options=options.strip(), clevel="95")

    def cmd_k_fold_cv(self, words):
        def returned(macros):
            self.r = {"best": float(macros["best"]), "best_loss": float(macros["best_loss"]), "num_points": float(macros["num_points"]),
                      "num_folds": float(macros["num_folds"]), "loss": macros["loss"], "best_options": macros["best_options"],
                      "cv": self.matrix_of(macros, "m_cv")}
        self.model_command("cv", words, lambda head: {}, returned)

    def cmd_rmse_by_num_trees(self, words):
        def returned(macros):
            self.r = {"insample": float(macros["insample"]), "treecounts": macros["treecounts"], "rmse": self.matrix_of(macros, "m_rmse")}
            self.list_matrix(self.r["rmse"], "%9.4f", "RMSE of each replicate (rows) by number of trees (columns)")
        self.model_command("rmse", words, lambda head: {}, returned)

    def cmd_investigate_var_importance(self, words):
        def returned(macros):
            self.r = {"replicated": float(macros["replicated"]), "features": macros["features"], "importance": self.matrix_of(macros, "m_importance")}
            title = "Inclusion proportions: mean and standard deviation over the models" if macros["replicated"] == "1" else "Inclusion proportions of the model"
            self.list_matrix(self.r["importance"], "%9.4f", title)
        self.model_command("importance", words, lambda head: {}, returned)

    def cmd_interaction_investigator(self, words):
        def returned(macros):
            self.r = {"replicated": float(macros["replicated"]), "features": macros["features"], "mean": self.matrix_of(macros, "m_mean")}
            self.say("Interaction counts: mean over the models (r(sd): their standard deviation)")
            self.say("(the matrix of 10 x 10 means is not shown here; the graph shows the largest)")
        self.model_command("interactions", words, lambda head: {}, returned)

    def cmd_var_selection_by_permute(self, words):
        def returned(macros):
            self.r = {"global_max_cutoff": float(macros["global_max_cutoff"]), "features": macros["features"], "local": macros["local"],
                      "global_se": macros["global_se"], "global_max": macros["global_max"], "selection": self.matrix_of(macros, "m_select")}
        self.model_command("select", words, lambda head: {}, returned)

    def cmd_var_selection_by_permute_cv(self, words):
        def returned(macros):
            self.r = {"num_folds": float(macros["num_folds"]), "features": macros["features"], "important_vars": macros["important_vars"],
                      "best_method": macros["best_method"], "errors": self.matrix_of(macros, "m_errors"), "selection": self.matrix_of(macros, "m_select")}
        self.model_command("select_cv", words, lambda head: {}, returned)

    def cmd_get_var_props_over_chain(self, words):
        macros = self.call("var_props", model=self.e["model_name"], options=" ".join(words).lstrip(", "))
        self.r = {"features": macros["features"], "importance": self.matrix_of(macros, "m_importance")}
        self.list_matrix(self.r["importance"], "%9.4f", "Inclusion proportions of the model")

    def cmd_cov_importance_test(self, words):
        def returned(macros):
            self.r = {"p": float(macros["p"]), "fit": float(macros["fit"]), "num_permutations": float(macros["num_permutations"]), "tested": macros["tested"]}
        self.model_command("permtest", words, lambda head: {"vars": head}, returned)

    def cmd_linearity_test(self, words):
        def returned(macros):
            self.r = {"p": float(macros["p"]), "fit": float(macros["fit"]), "num_permutations": float(macros["num_permutations"])}
        self.model_command("linearity", words, lambda head: {}, returned)

    def cmd_pd_plot(self, words):
        def returned(macros):
            self.r = {"num_values": float(macros["num_values"]), "level": float(macros["level"]), "feature": macros["feature_out"], "pd": self.matrix_of(macros, "m_pd")}
            self.list_matrix(self.r["pd"], "%9.4f", f"Partial dependence on {macros['feature_out']}: posterior mean and {macros['level']}% credible interval")
            self.draw("pd_plot", macros)
        self.model_command("pd", words, lambda head: {"feature": head}, returned)

    def draw(self, kind, macros):
        """The graph that the ado file draws from the plugin's commands, if there is one"""
        count = int(macros["num_commands"])
        if count:
            self.graphs.append((kind, host.graph_data(count)[1]))

    def cmd_plot_convergence_diagnostics(self, words):
        self.model_command("plot_convergence", words, lambda head: {}, lambda macros: self.draw("plot_convergence_diagnostics", macros))

    def cmd_plot_y_vs_yhat(self, words):
        self.model_command("plot_y_vs_yhat", words, lambda head: {}, lambda macros: self.draw("plot_y_vs_yhat", macros))

    def cmd_check_assumption(self, words):
        def returned(macros):
            self.r = {"num_tests": float(macros["num_tests"]), "min_p": float(macros["min_p"]), "names": macros["test_names"], "tests": self.matrix_of(macros, "m_tests")}
            self.draw("check_assumption", macros)
        self.model_command("check", words, lambda head: {"kind": head}, returned)

    # ---- the checks of the predictions, of the estimation sample (check_extrapolation: of the observations chosen, against that sample)
    def check_of_predictions(self, command, words, matrices=(), scalars=()):
        s = state()
        head, _, options = " ".join(words).partition(",")
        head, mask = self.rows(head.split())
        assert not head and self.e.get("has_esample") == "1" and self.esample is not None and len(self.esample) == s.obs, command
        given = {}
        if command == "check_extrapolation":
            s.variables["__esample"] = [1.0 if v else 0.0 for v in self.esample]
            given["esample"] = "__esample"
            self.touse(mask, default_esample=False)
        else:
            assert mask is None, "if and in choose new data"
            self.touse(None)
        for name in matrices:  # the plugin makes those that the model has
            s.matrices.pop(f"__check_{name}", None)
            given[f"m_{name}"] = f"__check_{name}"
        macros = self.call(command, touse="__touse", model=self.e["model_name"], options=options.strip(), clevel="95", **given)
        self.r = {"N": float(macros["n"]), **{name: float(macros[name]) for name in scalars}}
        self.r.update({name: self.matrix_of(macros, f"m_{name}") for name in matrices if f"__check_{name}" in s.matrices})
        if macros.get("num_commands", "0") != "0":  # log_predictive_density has no graph
            self.draw(command, macros)

    def cmd_check_calibration(self, words):
        self.check_of_predictions("check_calibration", words, ("table", "bins", "histogram", "coverage", "coverage_by_prediction", "calibration_error"))

    def cmd_log_predictive_density(self, words):
        self.check_of_predictions("log_predictive_density", words, scalars=("log_density", "se", "mean"))

    def cmd_check_posterior_predictive(self, words):
        self.check_of_predictions("check_posterior_predictive", words, ("table", "replicated"))

    def cmd_check_systematic_error_regions(self, words):
        self.check_of_predictions("check_systematic_error_regions", words, ("table",))

    def cmd_check_extrapolation(self, words):
        self.check_of_predictions("check_extrapolation", words, ("table", "feature_weights"), ("threshold",))

    def cmd_check_causal_assumptions(self, words):
        self.check_of_predictions("check_causal_assumptions", words, ("overlap", "balance", "sensitivity", "benchmarks"))

    def cmd_check_survival_predictions(self, words):
        self.check_of_predictions("check_survival_predictions", words, ("summary", "risk_groups", "brier", "curves"))

    # ---- models that are built in the background
    def of_build(self, command, words, **given):
        return self.call(command, options=" ".join(words).lstrip(", ").strip(), **given)

    def cmd_bart_machine_progress(self, words):
        macros = self.of_build("progress", words, m_iterations="__iterations", m_num_iterations="__num_iterations", m_convergence="__convergence")
        self.r = {name: None if macros[name] in ("", ".") else float(macros[name]) for name in ("num_samples_completed", "num_samples", "progress", "done", "stopped",
                                                                                           "failed", "sampling_error")}
        if macros["has_convergence"] == "1":
            self.r["convergence"] = self.matrix_of(macros, "m_convergence")

    def cmd_bart_machine_watch(self, words):  # as the ado file: a graph at every look, until the build has ended; the last one is kept
        while True:
            macros = self.of_build("watch", words)
            if macros["done"] == "1":
                self.draw("bart_machine_watch", macros)
                return
            self.of_build("watch_wait", words)

    def cmd_bart_machine_stop(self, words):
        self.of_build("stop", words)

    def cmd_bart_machine_wait(self, words):
        self.post_model(self.of_build("wait", words), None, "bart_machine_wait " + " ".join(words))

    # ---- what the models with more than trees have: files of draws, which the do-file reads
    def draws_to_file(self, command, words):
        m = re.match(r'using\s+"?([^",]+?)"?\s*(?:,\s*(.*))?$', " ".join(words))
        macros = self.call(command, model=self.e["model_name"], file=m.group(1), options=m.group(2) or "", clevel="95")
        self.r = {"num_draws": float(macros["num_draws"]), "filename": macros["file_out"]}

    def cmd_get_linear_part(self, words):
        self.draws_to_file("linear_part", words)

    def cmd_get_cutpoints(self, words):
        self.draws_to_file("cutpoints", words)

    def cmd_get_error_density(self, words):
        self.draws_to_file("error_density", words)

    def cmd_bart_machine_aft_survival(self, words):
        def returned(macros):
            self.r = {"num_times": float(macros["num_times"]), "num_rows": float(macros["num_rows"]), "survival": self.matrix_of(macros, "m_survival")}
        self.model_command("aft_survival", words, lambda head: {"m_survival": "__aft_survival", "m_rmst": "__aft_rmst"}, returned)

    def cmd_bartmachine_curves(self, words):
        def returned(macros):
            self.r = {**{name: float(macros[name]) for name in ("num_times", "num_rows", "rmst_horizon")}, "rmst": self.matrix_of(macros, "m_rmst")}
        self.model_command("curves", words, lambda head: {"m_survival": "__curves_survival", "m_incidence": "__curves_incidence", "m_rmst": "__curves_rmst"}, returned)

    def cmd_bart_machine_hazard_ratio(self, words):
        def returned(macros):
            self.r = {**{name: float(macros[name]) for name in ("estimate", "median", "lower", "upper", "level")}, "hazard_ratio": self.matrix_of(macros, "m_results")}
            self.list_matrix(self.r["hazard_ratio"], "%9.4f")
        self.model_command("hazard_ratio", words, lambda head: {"m_results": "__hazard_ratio"}, returned)

    def cmd_bart_machine_arr(self, words):
        def returned(macros):
            self.r = {"num_models": float(macros["num_models"]), "arr": macros["arr"]}
        self.model_command("arr", words, lambda head: {"names": head}, returned)

    def cmd_bartmachine_graph(self, words):
        text = " ".join(words)
        kind = text.split(",")[0].split()[0]
        rest = text[len(kind):]

        self.model_command("graph", rest.split(), lambda head: {"kind": kind}, lambda macros: self.draw(kind, macros))

    def cmd_bart_predict_for_test_data(self, words):
        # as bart_predict_for_test_data.ado: marksample of the two variables (an observation with either missing is left out by the plugin too)
        head, _, options = " ".join(words).partition(",")
        head, mask = self.rows(head.split())
        self.touse(mask, default_esample=False)
        macros = self.call("errors", varlist=" ".join(self.varlist(head.split())), touse="__touse", options=options.strip(), m_counts="__errors_counts",
                           model=self.e.get("model_name", ""))
        self.r = {"N": float(macros["n"])}
        if macros["classification"] == "1":
            self.r.update({name: float(macros[name]) for name in ("misclassification_error", "brier_score", "log_loss")})
            self.r["counts"] = self.matrix_of(macros, "m_counts")
        else:
            self.r.update({name: float(macros[name]) for name in ("L1_err", "L2_err", "rmse", "PseudoRsq")})

    def cmd_bartmachine_draws(self, words):
        m = re.match(r'using\s+"?([^",]+)"?\s*(?:,\s*(.*))?$', " ".join(words))
        macros = self.call("draws", model=self.e["model_name"], file=m.group(1), options=m.group(2) or "")
        self.r = {"num_draws": float(macros["num_draws"]), "filename": macros["file_out"]}

    def cmd_bart_machine_save(self, words):
        m = re.match(r'using\s+"?([^",]+)"?\s*(?:,\s*(.*))?$', " ".join(words))
        macros = self.call("save", model=self.e["model_name"], file=m.group(1), options=m.group(2) or "")
        self.r = {"filename": macros["file_out"]}

    def cmd_bartmachine_drop(self, words):
        macros = self.call("drop", names=" ".join(words), model=self.e.get("model_name", ""))
        self.say(f"dropped: {macros['dropped']}")
        self.r = {"dropped": macros["dropped"]}

    def cmd_bart_machine_load(self, words):
        m = re.match(r'using\s+"?([^",]+)"?\s*(?:,\s*(.*))?$', " ".join(words))
        macros = self.call("use", file=m.group(1), options=m.group(2) or "")
        self.post_model(macros, None, "bart_machine_load " + " ".join(words))


    # ---- the models built on the fits: as bart_machine_causal.ado and the others parse their variables and post e()
    def wrapper_model(self, command, words, two):
        text = " ".join(words)
        spec, _, options = text.partition(",")
        spec, mask = self.rows(spec.split())
        terms = spec.split()
        depvar, second = terms[0], terms[1] if two else ""
        factorvars, indepvars = [], []
        for term in terms[2 if two else 1:]:
            factor = term.startswith("i.")
            for v in self.varlist([term[2:] if factor else term]):
                if factor or isinstance(state().variables[v][0], str):
                    factorvars.append(v)
                indepvars.append(v)
        mask = self.touse(mask, default_esample=False) & ~np.isnan(column(depvar))
        if second:
            mask &= ~np.isnan(column(second))
        self.touse(mask, default_esample=False)
        macros = self.call(command, depvar=depvar, secondvar=second, indepvars=" ".join(indepvars), factorvars=" ".join(factorvars), touse="__touse",
                           options=options.strip(), clevel="95", m_results="__results")
        number = lambda v: None if v in ("", ".") else float(v)  # noqa: E731
        results = self.matrix_of(macros, "m_results")
        self.e = {"cmd": f"bart_machine_{command}", "N": number(macros["n"]), "num_trees": number(macros["num_trees"]),
                  "num_samples": number(macros["num_samples"]), "level": number(macros["level"]), "num_flagged": number(macros["num_flagged"]),
                  "num_treated": number(macros["num_treated"]), "kind": macros["kind"], "roles": macros["roles"], "model_name": macros["name"],
                  "depvar": macros["depvar_out"], "secondvar": macros["secondvar_out"], "has_esample": "1",
                  {"causal": "estimates", "bcf": "estimates", "hurdle": "counts", "count": "results"}.get(command, "times"): results}
        self.esample = mask
        self.say("")
        kind = f"a model of counts ({macros['family']})" if command == "count" else macros["kind"]
        self.say(f"BART: {kind}{'':20s} Number of obs = {self.e['N']:8.0f}")
        self.say(f"Forests: {macros['roles']}   trees = {self.e['num_trees']:.0f}   draws = {self.e['num_samples']:.0f}")
        if command in ("causal", "bcf"):
            self.list_matrix(results, "%9.4f")

    def cmd_bart_machine_causal(self, words):
        self.wrapper_model("causal", words, True)

    def cmd_bart_machine_bcf(self, words):
        self.wrapper_model("bcf", words, True)

    def cmd_bart_machine_recurrent(self, words):
        self.wrapper_model("recurrent", words, True)

    def cmd_bart_machine_count(self, words):
        self.wrapper_model("count", words, False)

    def cmd_bart_machine_survival(self, words):
        self.wrapper_model("survival", words, True)

    def cmd_bart_machine_competing_risks(self, words):
        self.wrapper_model("competing_risks", words, True)

    def cmd_bart_machine_hurdle(self, words):
        self.wrapper_model("hurdle", words, False)


def split_top(text):
    parts, depth, current = [], 0, ""
    for c in text:
        if c == "," and depth == 0:
            parts.append(current)
            current = ""
            continue
        depth += c == "("
        depth -= c == ")"
        current += c
    return parts + [current]


def number_text(v):
    if v is None:
        return "."
    v = float(v)
    if v == int(v) and abs(v) < 1e15:
        return str(int(v))
    return repr(v)


def format_number(fmt, v):
    if v is None or v != v:
        return "."
    m = re.fullmatch(r"%(\d*)\.(\d+)([fg])", fmt)
    width, digits, kind = m.group(1), int(m.group(2)), m.group(3)
    if kind == "g" and digits == 0:
        return f"{v:{width}.8g}".strip()
    return f"{v:{width}.{digits}{kind}}".strip()


# ---------------------------------------------------------------------------------------------------------------------------------------------
# The do-file, in blocks

def blocks_of(text):
    """[(name, [lines])]: the lines before the first "* ==> N" line are the block "setup". A foreach or while loop is one line, with the lines of its body."""
    blocks, name, lines = [], "setup", []
    source = text.split("\n")
    i = 0
    while i < len(source):
        line = source[i].rstrip()
        m = re.match(r"\* ==> (\S+)", line)
        if m:
            blocks.append((name, lines))
            name, lines = m.group(1), []
        elif line.startswith(("foreach ", "while ")):
            body = []
            i += 1
            while source[i].rstrip() != "}":
                body.append(source[i])
                i += 1
            lines.append((line, body))
        elif line.strip() and not line.lstrip().startswith("*"):
            lines.append((line, None))
        i += 1
    blocks.append((name, lines))
    return blocks


def run_body(interp, body):
    """The lines of a loop, which may have loops of their own, indented by four spaces"""
    i = 0
    while i < len(body):
        line = body[i].strip()
        if line.startswith(("foreach ", "while ")):
            indent = body[i][: len(body[i]) - len(body[i].lstrip())]
            end = next(k for k in range(i + 1, len(body)) if body[k].rstrip() == indent + "}")
            run_block(interp, [(line, body[i + 1:end])])
            i = end
        else:
            interp.run(line)
        i += 1


def run_block(interp, lines):
    for line, body in lines:
        if body is None:
            interp.run(line)
            continue
        m = re.match(r"while !(\S+) \{$", line)
        if m:
            while float(interp.expand(m.group(1))) == 0:
                run_body(interp, body)
            continue
        m = re.match(r"foreach (\w+) of local (\w+) \{$", line)
        if m:
            values = [v[0] or v[1] for v in re.findall(r'"([^"]*)"|(\S+)', interp.locals.get(m.group(2), ""))]
        else:
            m = re.match(r"foreach (\w+) of varlist (.*)\{$", interp.expand(line))
            if m:
                values = interp.varlist(m.group(2).split())
            else:
                m = re.match(r"foreach (\w+) in (.*)\{$", line)
                values = m.group(2).split()
        for v in values:
            interp.locals[m.group(1)] = v
            run_body(interp, body)


# ---------------------------------------------------------------------------------------------------------------------------------------------
# What is recorded for the comparison with R, by block: the numbers as the do-file shows them (in e(), r(), the data or its output)

def record_all(interp, block, numbers, data=None):
    def check(line, **values):
        for name, v in values.items():
            if isinstance(v, list) and v and isinstance(v[0], str):
                numbers.setdefault(str(line), {})[name] = v
            else:
                numbers.setdefault(str(line), {})[name] = np.asarray(v, dtype=float).ravel().tolist()

    def rows_of(matrix, *names):
        """The columns of these names of a matrix in r(), row by row"""
        m = interp.r[matrix]
        return [[row[m["cols"].index(name)] for name in names] for row in m["values"]]

    if data is None:
        data = {name: column(name) for name in visible()} if state().obs else {}
    out = "\n".join(interp.block_out)

    if block in ("638", "2470", "3689", "3758"):
        # R's print(model): the summary that the output of the fit, or of its replay, ends with
        lines = list(interp.last_summary)
        while lines and not lines[0].strip():
            lines.pop(0)
        check(block, summary=lines)
    elif block == "694" or block == "804":
        values = {name: interp.errors[name] for name in ("L1_err", "L2_err", "rmse", "PseudoRsq")}
        if block == "694":
            values["y_hat"] = data["oof1"]
        check(block, **values)
    elif block in ("780", "3678"):
        best = dict(re.findall(r"(\w+)\(([^)]*)\)", interp.locals["best"]))
        if block == "780":
            check(block, k=float(best["k"]), nu=float(best["nu"]), q=float(best["q"]), num_trees=float(best["num_trees"]))
        else:
            check(block, k=float(best["k"]), num_trees=float(best["num_trees"]))
            cv = interp.cv_classification
            order = sorted(range(len(cv["values"])), key=lambda j: cv["values"][j][-1])
            check(3718, table=[[cv["values"][j][0], cv["values"][j][1], cv["values"][j][2]] for j in order])
    elif block == "819":
        check(block, min_oos_error=interp.alpha_losses)
    elif block == "890":
        check(block, y_hat=data["yhat_cv"][:7])
    elif block in ("921", "981", "1119", "1133", "1176", "1191"):
        # row by row, without the degrees of freedom of the tests that have none (R's normality has no such column)
        check(block, table=[v for row in interp.r["tests"]["values"] for v in row if v is not None])
    elif block == "1155":
        check(block, rmse=interp.held_out_rmse)
    elif block in ("1874", "1903", "3917"):
        check(block, table=[v for row in rows_of("table", "statistic", "df", "p_value", "n") for v in row if v is not None])
    elif block == "1969":
        check(block, table=rows_of("table", "observed", "mean", "lower", "upper", "p_value", "num_draws"))
    elif block == "1989":
        check(block, table=interp.log_densities)
    elif block == "2011":
        check(block, table=rows_of("table", "n", "mean_error", "p_value"))
    elif block == "2042":
        check(block, table=rows_of("table", "dissimilarity", "nearest"))
    elif block == "4250":
        check(block, balance=rows_of("balance", "difference", "weighted_difference"))
    elif block == "4259":
        check(block, sensitivity=rows_of("sensitivity", "estimate", "lower", "strength_estimate", "strength_interval")[0])
    elif block == "4267":
        check(block, benchmarks=rows_of("benchmarks", "difference", "effect", "bias"))
    elif block == "4431":
        summary = rows_of("summary", "estimate", "lower", "upper")
        check(block, concordance=summary[0], brier=[row[0] for row in summary[1:]],
              risk_groups=rows_of("risk_groups", "n", "observed", "expected", "statistic", "p_value"))
    elif block == "2290":
        check(block, pval=interp.r["p"])
    elif block == "1321":
        check(block, sigsq_rhat=interp.stored["fr"][0]["rhat"], sigsq_ess_bulk=interp.stored["fr"][0]["ess_bulk"], sigsq_ess_tail=interp.stored["fr"][0]["ess_tail"])
    elif block == "1413":
        smooth, jumps = interp.matrices["BURN"]["values"]
        check(block, smooth=smooth, jumps=jumps)
    elif block == "1471":
        check(block, sigsq=[interp.e["rhat"], interp.e["ess_bulk"], interp.e["ess_tail"]])
    elif block == "1725":
        check(block, ci=[data["ci_lo"][99], data["ci_hi"][99]])
    elif block == "1733":
        check(block, pi=[data["pi_lo"][99], data["pi_hi"][99]])
    elif block == "1771":
        check(block, coverage=np.mean(data["covered"]))
    elif block == "1778":
        check(block, coverage=np.mean(data["covered_y"]))
    elif block == "2104":
        m = interp.r["importance"]
        order = sorted(range(len(m["rows"])), key=lambda j: -m["values"][j][0])[:5]
        check(block, props=[m["values"][j][0] for j in order], names=[m["rows"][j] for j in order])
    elif block == "2214":
        check(block, pvals=interp.permtest_p)
    elif block == "2347":
        pd = interp.matrices["PD"]["values"]
        check(block, prices=[np.exp(pd[0][1]), np.exp(pd[-1][1])])
    elif block == "2504":
        check(block, names=interp.locals["new"].split())
    elif block == "2537":
        check(block, ci=[data["lo"][19], data["hi"][19]])
    elif block == "2545":
        check(block, ci=interp.lo_m)
    elif block == "2575":
        m = interp.r["selection"]
        by_share = lambda column: [m["rows"][j] for j in sorted(range(len(m["rows"])), key=lambda j: -m["values"][j][0]) if m["values"][j][column] == 1]  # noqa: E731
        check(2575, names=by_share(4))
        check(2585, names=by_share(5))
        check(2591, names=by_share(6))
    elif block == "2638":
        check(block, best_method=[interp.r["best_method"]], names=interp.r["important_vars"].split())
    elif block == "2765":  # the variables that the block lists: R's names are X1, X2, ...
        check(block, weights=data["w2"][:7], names=[str(name).upper() for name in data["feature"][:7]])
    elif block in ("2731", "2740", "2758", "2880", "2891", "2917", "2933", "3427"):
        check(block, rmse=interp.last_rmse)
    elif block == "3465":
        check(block, y_hat=data["yhat_demo"][:4])
    elif block == "5358":
        check(block, y_hat=data["yhat"][:4])
    elif block == "3542":
        check(block, size=interp.filelen / 1e6, same=float(interp.r["N"] == 0))
    elif block == "3626":
        check(block, same=float(interp.r["N"] == 0))
    elif block == "3790":
        # R's table from the counts of the engine (r(counts) of bart_predict_for_test_data), its errors computed as R does
        counts = np.array(interp.errors["counts"]["values"], dtype=float)
        table = np.zeros((3, 3))
        table[:2, :2] = counts
        table[:2, 2] = [counts[0, 1] / counts[0].sum(), counts[1, 0] / counts[1].sum()]
        table[2, :2] = [counts[1, 0] / counts[:, 0].sum(), counts[0, 1] / counts[:, 1].sum()]
        table[2, 2] = (counts[0, 1] + counts[1, 0]) / counts.sum()
        table = table.round(3)
        check(block, table=table)
    elif block == "3800":
        check(block, brier_score=interp.brier, log_loss=interp.logloss)
    elif block == "3821":
        labels = {1.0: "No", 2.0: "Yes"}
        check(block, prob=data["pr"][:2])
        check(3827, labels=[labels[v] for v in data["c"][:2]])
    elif block == "3850":
        check(block, pval=interp.r["p"])
    elif block == "3898":
        check(block, ci=[data["lo"][0], data["hi"][0], data["lo"][1], data["hi"][1]])
    elif block in ("4171", "4584"):
        m = interp.e["estimates"]["values"]
        check(block, estimates=m)
        if block == "4171":
            check(block, treated=interp.e["num_treated"], flagged=interp.e["num_flagged"])
            check(4204, tidy=m)
    elif block == "4376":
        check(block, times=interp.e["times"]["values"][0][:6], survival=[data[f"s{j}"][i] for i in range(2) for j in range(1, 7)])
    elif block == "4391":
        check(block, median=np.column_stack([data[f"c_median_{what}"] for what in ("estimate", "lower", "upper")]))
    elif block == "4399":
        check(block, rmst=np.column_stack([data[f"c_rmst_{what}"] for what in ("mean", "sd", "lower", "upper")]))
    elif block == "4418":
        check(block, average=[interp.r[name] for name in ("estimate", "median", "lower", "upper")])
    elif block == "4470":
        times = interp.e["times"]["values"][0]
        check(block, times=[times[4], times[9], times[14]], incidence=[data[f"r_i{cause}_{j}"][i] for cause in (1, 2) for i in range(2) for j in (5, 10, 15)])
    elif block == "4507":
        check(block, table=[data[name][i] for i in range(3) for name in ("x", "end_time", "observed", "expected", "lower", "upper")])
    elif block == "4541":
        names = ("yhat", "ci_lo", "ci_hi", "pi_lo", "pi_hi", "pzero", "pmean")
        check(block, summary=[data[n][i] for i in range(2) for n in names])
    elif block == "1588":
        check(block, rhat=interp.matrices["C"]["values"][0][0], sampling_error=interp.r["sampling_error"])
    elif block == "1657":
        check(block, natural=[interp.e["num_samples"], interp.e["rhat"], interp.e["ess_bulk"], interp.r["rmse"]])
    elif block == "1681":
        check(block, same=float(interp.r["N"] == 0))
    elif block in ("2970", "3400", "4335"):  # R's quantiles of the draws
        name, variable = {"2970": ("beta", "beta_x1"), "3400": ("kappa", "dispersion"), "4335": ("ate", "ate")}[block]
        check(block, **{name: np.quantile(data[variable], [0.025, 0.5, 0.975])})
    elif block == "2987":
        check(block, correlation=interp.r["rho"])
    elif block == "3010":
        check(block, table=[data["aft"], data["naive"]])
    elif block in ("3042", "3052", "3095", "3287", "3337", "3384", "4111"):  # the variables that the block lists, observation by observation
        name, variables = {"3042": ("survival", ["c_s1", "c_s2", "c_s3", "c_s4"]),
                           "3052": ("median", ["c_median_estimate", "c_median_lower", "c_median_upper"]),
                           "3095": ("pi", ["pi_lower", "pi_upper"]), "3287": ("table", ["q05", "true_q05", "q95", "true_q95"]),
                           "3337": ("table", ["grid", "truth", "density", "ci_lower_bd", "ci_upper_bd"]),
                           "3384": ("table", ["truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"]),
                           "4111": ("probabilities", ["poor", "fair", "good", "excellent"])}[block]
        check(block, **{name: np.column_stack([data[v] for v in variables])})
    elif block == "3082":
        check(block, sd=data["sd_hat"])
    elif block == "3157":
        check(block, errors=[np.sqrt(np.mean((data["f"] - data[f"yhat_{model}"]) ** 2)) for model in ("plain", "het")])
    elif block == "3172":
        check(block, coverage=[np.mean(data[f"inside_{model}"][data["third"] == t]) for model in ("plain", "het") for t in (1, 2, 3)])
    elif block in ("3195", "3209"):
        check(block, table=[v for row in interp.r["tests"]["values"] for v in row if v is not None])
    elif block == "3311":
        check(block, beyond=[np.mean(data["below"]), np.mean(data["above"])])
    elif block == "3355":
        check(block, misses=[np.mean(data[f"{side}_{model}"]) for model in ("any_shape", "normal") for side in ("below", "above")])
    elif block == "3966":
        check(block, probabilities=[[data[v][i] for v in ("setosa", "versicolor", "virginica")] for i in (0, 19, 39)])
    elif block in ("3980", "4015"):
        check(block, errors=[interp.r[name] for name in ("misclassification_error", "brier_score", "log_loss")])
    elif block == "4046":
        m = interp.matrices["S"]
        check(block, cv_stats=[[row[m["cols"].index(name)] for name in ("k", "num_trees", "brier_score", "log_loss")] for row in m["values"]])
    elif block == "4059":
        m = interp.r["pd"]
        value, of, mean = (m["cols"].index(name) for name in ("value", "class", "mean"))
        check(block, pd=[row[mean] for row in sorted(m["values"], key=lambda row: (row[value], row[of]))])
    elif block == "4072":
        check(block, p_value=interp.r["p"])
    elif block == "4126":
        check(block, cutpoints=[np.mean(data[f"cutpoint{j}"]) for j in (1, 2, 3)])
    elif block == "4303":
        check(block, estimates=interp.e["estimates"]["values"], treated=interp.e["num_treated"], flagged=interp.e["num_flagged"])
    elif block == "4350":
        check(block, effects=data["effect"])
    elif block == "4602":
        check(block, range=[np.nanmin(data["cate"]), np.nanmax(data["cate"])])


def run_do_file():
    shutil.rmtree(WORK, ignore_errors=True)
    WORK.mkdir(parents=True)
    # the do-file runs in stata/ of the repository and reads ../bindings/vignette/data: a folder of its own with a link to bindings
    root = Path(tempfile.mkdtemp(prefix="bartmachine_vignette_"))
    (root / "stata").mkdir()
    (root / "bindings").symlink_to(REPO / "bindings")
    os.chdir(root / "stata")
    host.state.reset()
    host._call("drop", names="_all")
    os.environ.setdefault("BARTMACHINE_THREADS", "1")
    interp = Interpreter(root / "stata")
    interp.threads = os.environ["BARTMACHINE_THREADS"]
    interp.graphs = []
    numbers, outputs = {}, {}
    until = sys.argv[sys.argv.index("--until") + 1] if "--until" in sys.argv else None  # for debugging: stop after this block
    for name, lines in blocks_of(DO_FILE.read_text()):
        if until is not None and name == "stop":
            break
        interp.out = []
        interp.block_out = interp.out
        if name == "3678":
            interp.cv_classification = None
        for line, body in lines:
            run_block(interp, [(line, body)])
            # what the recording needs from the middle of a block
            if line.startswith("k_fold_cv") and "loss_function(brier)" in line and "k_cvs" in line:
                interp.cv_classification = interp.r["cv"]
            if line.startswith("k_fold_cv") and "alpha_cvs(0.5)" in line:
                interp.alpha_losses = [interp.r["best_loss"]]
            if line.startswith("k_fold_cv") and "alpha_cvs(0.95)" in line:
                interp.alpha_losses.append(interp.r["best_loss"])
            if "e(sigsq_mean)" in line:
                interp.sigsq_mean = interp.e["sigsq_mean"]
            if line.startswith("quietly regress") and name == "638":
                interp.sig_sq_est = interp.e["rss"] / (interp.e["N"] - 1)
            if line.startswith("checksum"):
                interp.filelen = interp.r["filelen"]
            if line.startswith("bart_predict_for_test_data"):
                interp.errors = dict(interp.r)
                interp.last_rmse = interp.r.get("rmse")
                if name == "1155":
                    interp.held_out_rmse = getattr(interp, "held_out_rmse", []) + [interp.r["rmse"]]
                interp.brier, interp.logloss = interp.r.get("brier_score"), interp.r.get("log_loss")
            if line.startswith("log_predictive_density"):
                interp.log_densities = getattr(interp, "log_densities", []) + [[interp.r[value] for value in ("log_density", "se", "mean", "N")]]
            if line.startswith("cov_importance_test") and name == "2214":
                interp.permtest_p = getattr(interp, "permtest_p", []) + [interp.r["p"]]
            if line.startswith("predict lo_m hi_m"):
                interp.lo_m = [column("lo_m")[19], column("hi_m")[19]]
        if name == "setup":
            # the number of threads changes no result; the machine of this run allows so many
            interp.locals["threads"] = interp.threads
        outputs[name] = "\n".join(interp.out).strip("\n")
        record_all(interp, name, numbers)
        print(f"block {name}: done", flush=True)
        if name == until:
            break
    os.chdir(STATA)
    shutil.rmtree(root, ignore_errors=True)
    NUMBERS.write_text(json.dumps(numbers, indent=1))
    (WORK / "outputs.json").write_text(json.dumps(outputs, indent=1))
    (WORK / "graphs.json").write_text(json.dumps(interp.graphs, indent=1))
    return outputs


# ---------------------------------------------------------------------------------------------------------------------------------------------
# The help file: the text of vignette_help.smcl with every "{* block N}" replaced by the code of block N of the do-file and its output

def smcl_escape(text):
    return text.replace("{", "\x00").replace("}", "{c )-}").replace("\x00", "{c -(}")


def write_help(outputs):
    blocks = dict(blocks_of(DO_FILE.read_text()))
    source_lines = {}
    current = "setup"
    for line in DO_FILE.read_text().split("\n"):
        m = re.match(r"\* ==> (\S+)", line)
        if m:
            current = m.group(1)
            continue
        source_lines.setdefault(current, []).append(line)

    def block(m):
        name = m.group(1)
        assert name in blocks, name
        code = [line for line in source_lines[name] if line.strip() and not line.lstrip().startswith("*")]
        shown = []
        for line in code:
            # a line inside a loop or a python: block keeps its indentation
            shown.append("{p 8 12 2}{cmd:" + ("" if line.startswith(" ") else ". ") + smcl_escape(line) + "}{p_end}")
        text = outputs.get(name, "")
        if text:
            shown.append("")
            shown += ["    " + smcl_escape(line) for line in text.split("\n")]
            shown.append("")
        return "\n".join(shown)

    help_text = re.sub(r"\{\* block (\S+)\}", block, HELP_SOURCE.read_text())
    # R's summary says how long the fit took: a help file that differs only there is kept as it was
    masked = lambda text: re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)  # noqa: E731
    if not HELP.exists() or masked(HELP.read_text()) != masked(help_text):
        HELP.write_text(help_text)


def write_theory():
    theory = (REPO / "bindings" / "vignette" / "theory.md").read_text()
    head = ("<!-- Copied by stata/tests/vignette_run.py from bindings/vignette/theory.md, which bindings/vignette/make_theory.py makes from R's "
            "vignette: do not edit. It is the theory of help bartmachine_vignette, whose SMCL cannot show math. -->\n\n")
    THEORY.write_text(head + theory.split("-->", 1)[1].lstrip("\n"))


# ---------------------------------------------------------------------------------------------------------------------------------------------
# The comparison with R's numbers: the SPEC of python/docs/check_vignette.py (copied: each package is self-contained)

SPEC = {
    "921": {"table": ("rows_named", r"^\d+\s")},
    "981": {"table": ("rows_named", r"^\d+\s")},
    "1119": {"table": ("rows_named", r"^\d+\s")},
    "1133": {"table": ("rows_named", r"^\d+\s")},
    "1155": {"rmse": ("all", [0, None])},
    "1176": {"table": ("rows_named", r"^\d+\s")},
    "1191": {"table": ("rows_named", r"^\d+\s")},
    "638": {"summary": ("summary", None)},
    "694": {
        "y_hat": ("re_block", r"\$y_hat\n(.*?)\n\n"),
        "L1_err": ("re", r"\$L1_err\n\[1\] ([\d.]+)"),
        "L2_err": ("re", r"\$L2_err\n\[1\] ([\d.]+)"),
        "rmse": ("re", r"\$rmse\n\[1\] ([\d.]+)"),
        "PseudoRsq": ("re", r"\$PseudoRsq\n\[1\] ([\d.]+)"),
    },
    "780": {"k": ("re", r"CV win: k: ([\d.]+)"), "nu": ("re", r"CV win: k: [\d.]+ nu, q: ([\d.]+),"),
            "q": ("re", r"CV win: k: [\d.]+ nu, q: [\d.]+, ([\d.]+)"),
            "num_trees": ("re", r"CV win: .* m: (\d+)")},
    "804": {
        "L1_err": ("re", r"\$L1_err\n\[1\] ([\d.]+)"),
        "L2_err": ("re", r"\$L2_err\n\[1\] ([\d.]+)"),
        "rmse": ("re", r"\$rmse\n\[1\] ([\d.]+)"),
        "PseudoRsq": ("re", r"\$PseudoRsq\n\[1\] ([\d.]+)"),
    },
    "819": {"min_oos_error": ("all", [2, None])},
    "890": {"y_hat": ("all", [0, None])},
    "2290": {"pval": ("re", r"\[1\] ([\d.]+)")},
    "1321": {"sigsq_rhat": ("re", r"sigsq\s+R-hat\s+([\d.]+)"), "sigsq_ess_bulk": ("re", r"sigsq\s+R-hat\s+[\d.]+\s+ESS bulk\s+(\d+)"),
            "sigsq_ess_tail": ("re", r"sigsq\s+R-hat\s+[\d.]+\s+ESS bulk\s+\d+\s+ESS tail\s+(\d+)")},
    "1413": {"smooth": ("re", r"smooth\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)"), "jumps": ("re", r"jumps\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "1471": {"sigsq": ("re", r"\n1\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    # Building in the background
    "1588": {"rhat": ("re", r"(\S+e[-+]\d+)\s+\S+e[-+]\d+"), "sampling_error": ("re", r"\S+e[-+]\d+\s+(\S+e[-+]\d+)")},
    "1657": {"natural": ("re", r"natural end\s+(\d+)\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "1681": {"same": ("logical", None)},
    "1725": {"ci": ("all", [0, None])},
    "1733": {"pi": ("all", [0, None])},
    "1771": {"coverage": ("all", [0, None])},
    "1778": {"coverage": ("all", [0, None])},
    "1874": {"table": ("rows_named", r"^\d+\s")},
    "1903": {"table": ("rows_named", r"^\d+\s")},
    "1969": {"table": ("rows_named", r"^\d+\s")},
    "1989": {"table": ("re", r"(?:poisson|nb)\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+(\d+)")},
    "2011": {"table": ("re", r"[<>]=? [\d.]+\s+(\d+)\s+([-\d.]+)\s+([\d.]+)")},
    "2042": {"table": ("re", r"([\d.]+)\s+(?:TRUE|FALSE)\s+(\d+)")},
    "2104": {"props": ("all", [0, None]), "names": ("names_row", None)},
    "2214": {"pvals": ("re", r"p_val =\s+([\d.e-]+)")},
    "2347": {"prices": ("text_tens", ["9390", "11580"])},
    "2470": {"summary": ("summary", None)},
    "2504": {"names": ("text_words", ["engine_location_rear", "engine_type_rotor", "fuel_system_4bbl", "fuel_system_spfi", "M_normalized_losses",
                                      "M_bore", "M_stroke", "M_horsepower", "M_peak_rpm"])},
    "2537": {"ci": ("all", [0, None])},
    "2545": {"ci": ("all", [0, None])},
    "2575": {"names": ("words", None)},
    "2585": {"names": ("words", None)},
    "2591": {"names": ("words", None)},
    "2638": {"best_method": ("words", r"\$best_method\n(.*?)\n\n"), "names": ("words", r"\$important_vars_cv\n(.*?)\n\n")},
    "2731": {"rmse": ("all", [-1, None])},
    "2740": {"rmse": ("all", [0, None])},
    "2758": {"rmse": ("all", [-1, None])},
    "2765": {"weights": ("rows", r"^\d\."), "names": ("names_row", None)},
    "2880": {"rmse": ("all", [-1, None])},
    "2891": {"rmse": ("all", [0, None])},
    "2917": {"rmse": ("all", [-1, None])},
    "2933": {"rmse": ("all", [0, None])},
    # Extensions of the model
    "2970": {"beta": ("all", [-3, None])},
    "2987": {"correlation": ("all", [0, None])},
    "3010": {"table": ("re", r"(?:aft|naive)\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "3042": {"survival": ("rows", r"^\[\d+,\]")},
    "3052": {"median": ("rows_named", r"^\d+\s")},
    "3082": {"sd": ("all", [0, None])},
    "3095": {"pi": ("rows", r"^\[\d+,\]")},
    "3157": {"errors": ("all", [0, None])},
    "3172": {"coverage": ("re", r"(?:plain|heteroskedastic)\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)")},
    "3195": {"table": ("rows_named", r"^\d+\s")},
    "3209": {"table": ("rows_named", r"^\d+\s")},
    "3287": {"table": ("rows_named", r"^\d+\s")},
    "3311": {"beyond": ("all", [0, None])},
    "3337": {"table": ("rows_named", r"^\d+\s")},
    "3355": {"misses": ("re", r"(?:any_shape|normal)\s+([\d.]+)\s+([\d.]+)")},
    "3384": {"table": ("rows_named", r"^\d+\s")},
    "3400": {"kappa": ("all", [-3, None])},
    "3427": {"rmse": ("all", [-1, None])},
    "3465": {"y_hat": ("all", [0, None])},
    "5358": {"y_hat": ("all", [0, None])},
    "3542": {"size": ("all", [0, 1]), "same": ("logical", None)},
    # repository does not hold: not compared
    "3626": {"same": ("logical", None)},
    "3678": {"k": ("re", r"CV win: k: ([\d.]+)"), "num_trees": ("re", r"CV win: .* m: (\d+)")},
    "3689": {"summary": ("summary", None)},
    "3718": {"table": ("table", None)},
    "3758": {"summary": ("summary", None)},
    "3790": {"table": ("table", None)},
    "3800": {"brier_score": ("re", r"\$brier_score\n\[1\] ([\d.]+)"), "log_loss": ("re", r"\$log_loss\n\[1\] ([\d.]+)")},
    "3821": {"prob": ("all", [0, None])},
    "3827": {"labels": ("labels", None)},
    "3850": {"pval": ("re", r"p_val =\s+([\d.e-]+)")},
    "3898": {"ci": ("all", [0, None])},
    "3917": {"table": ("rows_named", r"^\d+\s")},
    # More than two classes, ordinal responses
    "3966": {"probabilities": ("rows", r"^\[\d+,\]")},
    "3980": {"errors": ("all", [0, None])},
    "4015": {"errors": ("all", [0, None])},
    "4046": {"cv_stats": ("rows", r"^\[\d+,\]")},
    "4059": {"pd": ("rows", r"^\[\d+,\]")},
    "4072": {"p_value": ("all", [0, None])},
    "4111": {"probabilities": ("rows", r"^\[\d+,\]")},
    "4126": {"cutpoints": ("all", [-3, None])},
    # Models built on the fits (4491: predict has no standard deviation of the expected number of events)
    "4171": {"estimates": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)"), "treated": ("re", r"\((\d+) treated\)"),
             "flagged": ("re", r"flags (\d+) units")},
    "4204": {"tidy": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)")},
    "4250": {"balance": ("re", r"x\d\s+([-\d.]+)\s+([-\d.]+)")},
    "4259": {"sensitivity": ("all", [1, None])},
    "4267": {"benchmarks": ("re", r"x\d\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)")},
    "4303": {"estimates": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)"), "treated": ("re", r"\((\d+) treated\)"),
             "flagged": ("re", r"flags (\d+) units")},
    "4335": {"ate": ("all", [-3, None])},
    "4350": {"effects": ("all", [0, None])},
    "4376": {"times": ("re_block", r"^([^\n]*)\n"), "survival": ("rows", r"^\[\d+,\]")},
    "4391": {"median": ("rows_cols", (r"^\d+\s", [1, 2, 3]))},
    "4399": {"rmst": ("rows_cols", (r"^\d+\s", [1, 2, 3, 4]))},
    "4418": {"average": ("re", r"average\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+([-\d.]+)")},
    "4431": {"concordance": ("re", r"concordance\s+([\d.]+)\s+([\d.]+)\s+([\d.]+)"),
             "brier": ("re", r"(?:integrated_brier|integrated_brier_km|scaled_brier)\s+([\d.]+)"),
             "risk_groups": ("re", r"(?:risk\)|\n\s+2|\n\s+all)\s+(\d+)\s+(\d+)\s+([\d.]+)\s+([-\d.]+)\s+([\d.]+)")},
    "4470": {"times": ("re_block", r", , event_1\n\n([^\n]*)\n"), "incidence": ("rows", r"^\[\d+,\]")},
    "4507": {"table": ("rows_cols", (r"^\d+\s", [1, 2, 3, 4, 6, 7]))},
    "4541": {"summary": ("rows_cols", (r"^\d+\s", [1, 2, 3, 4, 5, 6, 7]))},
    "4584": {"estimates": ("re", r"AT[ETC]\s+([-\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+([-\d.]+)\s+(\d+)")},
    "4602": {"range": ("all", [0, None])},
}
NUMBER = r"-?\d+(?:\.\d+)?(?:e[-+]?\d+)?"


def r_blocks():
    """{line: what R prints now} from r_outputs.txt"""
    blocks = {}
    for part in re.split(r"^##### line ", R_OUTPUTS.read_text(), flags=re.M)[1:]:
        line = part.split(None, 1)[0]
        if "----- now\n" in part:  # the file also lists the blocks without their outputs: those are not R's outputs
            blocks[line] = part.split("----- now\n", 1)[1]
    return blocks


def numbers_of(text):
    text = re.sub(r"\[\d*,?\d*\]", " ", text)
    return re.findall(NUMBER, text)


def r_values(spec, text):
    """R's printed values, as strings"""
    how, arg = spec
    if how == "re":
        found = re.findall(arg, text, flags=re.S)
        return [v for item in found for v in (item if isinstance(item, tuple) else (item,))]
    if how == "re_block":
        match = re.search(arg, text + "\n\n", flags=re.S)
        return numbers_of(match.group(1)) if match else []
    if how == "all":
        values = numbers_of(text)
        return values[arg[0]:arg[1]]
    if how == "rows":  # the numbers of the lines that the pattern matches (a matrix's rows), without R's row labels
        return [v for line in text.split("\n") if re.match(arg, line) for v in numbers_of(line)]
    if how == "rows_named":  # the same without the first number of each line (a data frame's row name)
        return [v for line in text.split("\n") if re.match(arg, line) for v in numbers_of(line)[1:]]
    if how == "rows_cols":  # of the lines that the pattern matches, the numbers at these positions (0: the row name of a data frame)
        pattern, columns = arg
        return [numbers_of(line)[j] for line in text.split("\n") if re.match(pattern, line) for j in columns]
    if how == "words":
        words = re.findall(r'"([^"]*)"', re.search(arg, text + "\n\n", flags=re.S).group(1) if arg else text)
        return [re.sub(r"^important_vars_(\w+)_names$", r"\1", word) for word in words]  # a rule of selection, as the packages name it
    if how == "names_row":
        lines = [line for line in text.strip().split("\n") if re.search("[A-Za-z]", line)]
        return lines[-1].split() if lines else []
    if how == "summary":  # the text of R's print(model), from its first line, without the blank lines at its end
        lines = text.split("\n")
        first = next((i for i, l in enumerate(lines) if l.startswith("bartMachine v")), len(lines))
        lines = lines[first:]
        while lines and not lines[-1].strip():
            lines.pop()
        return lines
    if how == "logical":
        return ["1" if "TRUE" in text else "0"]
    if how == "labels":
        lines = [line for line in text.strip().split("\n") if line.strip() and not line.startswith("Levels")]
        return lines[0].replace("[1]", "").split() if lines else []
    if how == "table":  # a matrix that R prints with a header: the numbers of its rows
        rows = [line for line in text.split("\n") if re.match(r"\s*(actual |use errors|\[\d+,\])", line)]
        values = []
        for row in rows:
            values += numbers_of(re.sub(r"^\S*(?:actual|use) \S*|^\[\d+,\]", "", row.strip()))
        return values
    raise ValueError(how)


def agrees(value, printed):
    """Whether value rounds to R's printed number, to its digits"""
    mantissa, _, exponent = printed.partition("e")
    decimals = len(mantissa.split(".")[1]) if "." in mantissa else 0
    unit = 10.0 ** (int(exponent or 0) - decimals)  # of the last printed digit
    return abs(value - float(printed)) <= 0.5 * unit * (1 + 1e-9)


def compare(numbers):
    blocks = r_blocks()
    failures = 0
    for line, specs in SPEC.items():
        for name, spec in specs.items():
            ours = numbers.get(line, {}).get(name)
            if ours is None:
                print(f"MISSING  line {line} {name}: the vignette did not record it")
                failures += 1
                continue
            how = spec[0]
            if how in ("text", "text_words", "text_tens"):
                printed, source = spec[1], "R's text"
            elif line not in blocks:
                print(f"NO R     line {line} {name}: not in r_outputs.txt (yet)")
                failures += 1
                continue
            else:
                printed, source = r_values(spec, blocks[line]), "r_outputs"
            if how == "summary":  # the whole text, line by line, with the time of the build masked
                masked = lambda lines: [re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", l) for l in lines]  # noqa: E731
                ours = list(ours)
                while ours and not ours[-1].strip():
                    ours.pop()
                ok = masked(ours) == masked(printed)
                if not ok:
                    for a, b in zip(masked(ours) + [""] * len(printed), masked(printed) + [""] * len(ours)):
                        if a != b:
                            print(f"         ours: {a!r}\n         R:    {b!r}")
                            break
                print(f"{'same' if ok else 'DIFFERS':8s} line {line} {name} ({source}): {len(printed)} lines of R's print(model)")
                failures += not ok
                continue
            if how in ("words", "names_row", "labels", "text_words"):
                ok = [str(v) for v in ours] == printed
            elif how == "text_tens":  # R's text rounds these to tens of dollars
                ok = len(ours) == len(printed) and all(abs(v - float(p)) <= 5 for v, p in zip(ours, printed))
            else:
                ok = len(ours) == len(printed) and all(agrees(v, p) for v, p in zip(ours, printed))
            failures += not ok
            shown = ours if len(ours) <= 8 else ours[:4] + ["..."]
            r_shown = printed if len(printed) <= 8 else printed[:4] + ["..."]
            print(f"{'same' if ok else 'DIFFERS':8s} line {line} {name} ({source}): ours {shown}, R {r_shown}")
    return failures


# Numbers of R's that the Stata vignette leaves out, with the reason; they are listed, and not counted as differences
LEFT_OUT = {}  # none since the output of bart_machine shows R's summary from the engine


class Recorded:
    """What vignette_hook.py kept of a block in real Stata, with the attributes of the Interpreter that record_all reads"""

    def __init__(self, block):
        self.e = block["e"]
        self.r = block["r"]
        self.locals = block["locals"]
        self.matrices = block["matrices"]
        self.block_out = []
        for name, value in block["state"].items():
            setattr(self, name, value)


def numbers_of_dump(path):
    """The vignette's numbers from the dump of a run in real Stata (stata/tests/run_in_stata.py vignette), recorded as for this script's own run"""
    dump = json.loads(Path(path).read_text())
    numbers = {}
    for name, block in dump["blocks"].items():
        data = {var: np.array(values, dtype=object) if any(isinstance(v, str) for v in values) else
                np.array([np.nan if v is None else v for v in values], dtype=np.float64) for var, values in block["data"].items()}
        record_all(Recorded(block), name, numbers, data)
    return numbers


def compare_stata(numbers):
    for (line, name), reason in LEFT_OUT.items():
        SPEC[line].pop(name)
        print(f"LEFT OUT line {line} {name}: {reason}")
    return compare(numbers)


def main():
    if "--compare-dump" in sys.argv:  # the numbers of a run in real Stata, against R's
        failures = compare_stata(numbers_of_dump(sys.argv[sys.argv.index("--compare-dump") + 1]))
        print("every number that the vignette shows equals R's" if failures == 0 else f"{failures} number(s) differ or are missing")
        sys.exit(1 if failures else 0)
    vignette_markdown.write_template()  # vignette_help.smcl from vignette.src.md
    write_theory()
    if "--no-run" not in sys.argv:
        outputs = run_do_file()
        write_help(outputs)
    elif "--help-only" in sys.argv:
        write_help(json.loads((WORK / "outputs.json").read_text()))
    failures = compare_stata(json.loads(NUMBERS.read_text()))
    print(f"{failures} number(s) differ or are missing" if failures else "every number that the vignette shows equals R's")
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
