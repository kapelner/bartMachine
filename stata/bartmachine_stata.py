"""bartMachine for Stata: everything that the ado files do, in Python, on the Python package `bartmachine`.

Run in StataNow 19.5 MP on Linux (tests/run_in_stata.py), and tested with pytest against a stand-in for Stata's module `sfi`
(tests/fake_sfi/sfi.py); not yet tried in Stata 16 to 18, on Windows or on macOS. TESTED.md lists what is still unverified.

How the ado files use it. Each ado file parses only what Stata must parse (the variables, `if`, `in`, `using`), puts its arguments into local
macros whose names start with `bm_`, and calls `run("<command>")`. The function of the command reads those macros, reads the data one variable
at a time, and gives results back as local macros (`bm_...`), as matrices under the temporary names that the ado file made, and as new variables.
The ado file then posts them to e() or r(). `run` always sets the local macro `bm_rc`: 0, or the return code with which the ado file exits after
the message was shown.

All options after the comma are parsed here and not by Stata's `syntax`, so that the parsing is tested: an option is `name` or `name(value)`,
in lowercase, and cannot be abbreviated.

Fitted models live in this module, in `_MODELS`, by name: Stata keeps one Python session until `python clear` or its exit. e(model_name)
holds the name, so `estimates store` and `estimates restore` work as long as the model was not dropped or replaced.

The binding holds no statistics: even the summary of the cross-validation in `cv` (RMSE, or the share misclassified, Brier score or log loss, of
the out-of-fold predictions of each point of the grid) comes from the engine's errors, as R's. The quantiles at which `pd` evaluates a variable are those of R's pd_plot()."""
import inspect
import json
import math
import os
import re
import sys

import sfi

VERSION = "2.3.0-beta"
ISSUES = "https://github.com/kapelner/bartMachine/issues"
STATA_MISSING = 8.98846567431158e307  # Stata's `.`; the extended missing values .a to .z are larger
MATRIX_ROWS = 800  # the largest matrix of Stata/BE; longer results are not returned as matrices
DEFAULT_MODEL = "bartmachine"


class StataError(Exception):
    """An error that the ado file reports with Stata's return code rc."""

    def __init__(self, rc, message):
        super().__init__(message)
        self.rc = rc


# ---- Stata's side: macros, messages


def _get(name):
    """A local macro of the ado file that called; "" if it is not set."""
    value = sfi.Macro.getLocal(name)
    return "" if value is None else str(value).strip()


def _set(name, value):
    sfi.Macro.setLocal(name, _text(value))


def _text(value):
    """A number as Stata reads it back exactly, a missing value as `.`."""
    if isinstance(value, str):
        return value
    if value is None:
        return "."
    if isinstance(value, bool):
        return "1" if value else "0"
    if isinstance(value, int):
        return str(value)
    value = float(value)
    if not math.isfinite(value):
        return "."
    return repr(value)


def _say(text=""):
    sfi.SFIToolkit.displayln(text)


def _poll():
    # so that Stata's window is redrawn during a long call; whether the Break key reaches Python as KeyboardInterrupt was not checked
    poll = getattr(sfi.SFIToolkit, "pollnow", None)
    if poll is not None:
        poll()


def _progress(log):
    """What the engine calls with the share of the work that is done: a dot per tenth, as Stata's commands show their iterations."""
    shown = [0]

    def report(share):
        _poll()
        if log:
            dots = int(min(max(share, 0.0), 1.0) * 10)
            if dots > shown[0]:
                sfi.SFIToolkit.display("." * (dots - shown[0]))
                shown[0] = dots
        return None

    def finish():
        if log and shown[0]:
            _say("")

    return report, finish


def _bm():
    try:
        import bartmachine
    except ImportError as error:
        raise StataError(
            601,
            "the Python package bartmachine is not installed in the Python that Stata uses (see {bf:python query}): "
            f"install it there with: pip install bartmachine  ({error})",
        ) from None
    return bartmachine


# ---- Options: `name` or `name(value)`, parsed here

# Stata's name of every option of the engine -> (its name in bartmachine.default_options(), kind). The defaults are the engine's and are not
# written down here: an option that is not given is not passed.
ENGINE_OPTIONS = {
    "trees": ("num_trees", "int"),
    "burnin": ("num_burn_in", "int"),
    "samples": ("num_samples", "int"),
    "alpha": ("alpha", "real"),
    "beta": ("beta", "real"),
    "k": ("k", "real"),
    "q": ("q", "real"),
    "nu": ("nu", "real"),
    "mhprobsteps": ("mh_prob_steps", "reals"),
    "chains": ("num_chains", "int"),
    "thin": ("thin", "int"),
    "numcuts": ("num_cuts", "int"),
    "dispersedstarts": ("dispersed_starts", "flag"),
    "changeanynode": ("change_any_node", "flag"),
    "samplek": ("sample_k", "flag"),
    "sparse": ("sparse", "flag"),
    "warmstart": ("num_warm_start", "int"),
    "factororders": ("factor_orders", "int"),
    "usemissing": ("use_missing_data", "flag"),
    "missingindicators": ("missing_indicators", "flag"),
    "ssqy": ("s_sq_y", "word"),
    "sigsqest": ("sig_sq_est", "real"),
    "seed": ("seed", "int"),
    "covpriorvec": ("cov_prior_vec", "reals"),
    "interactionconstraints": ("interaction_constraints", "groups"),
    "keepleafyavg": ("keep_leaf_y_avg", "flag"),
}
# Options of every command that computes
COMMON_OPTIONS = {"threads": "int", "nolog": "flag", "log": "flag"}


def split_options(text):
    """`a b(1 2) c("x y")` -> [("a", None), ("b", "1 2"), ("c", '"x y"')]"""
    out, i, n = [], 0, len(text)
    while i < n:
        if text[i].isspace() or text[i] == ",":
            i += 1
            continue
        match = re.compile(r"[A-Za-z_][A-Za-z0-9_]*").match(text, i)
        if not match:
            raise StataError(198, f"option {text[i:].split()[0]} not allowed")
        name, i = match.group(0), match.end()
        value = None
        if i < n and text[i] == "(":
            depth, quoted, start = 1, False, i + 1
            i += 1
            while i < n and depth:
                c = text[i]
                if c == '"':
                    quoted = not quoted
                elif not quoted and c == "(":
                    depth += 1
                elif not quoted and c == ")":
                    depth -= 1
                i += 1
            if depth:
                raise StataError(198, f"option {name}(): unbalanced parentheses")
            value = text[start : i - 1].strip()
        out.append((name, value))
    return out


def _number(name, text, integer=False):
    try:
        if integer:
            value = float(text)
            if value != int(value):
                raise ValueError
            return int(value)
        return float(text)
    except (TypeError, ValueError):
        what = "an integer" if integer else "a number"
        raise StataError(198, f"option {name}() takes {what}, not `{text}'") from None


def numlist(name, text, integer=False):
    """Numbers separated by blanks or commas; `a/b` counts from a to b by 1 and `a(d)b` by d, as in Stata's numlists (its other forms are not read)."""
    out = []
    for token in text.replace(",", " ").split():
        stepped = re.fullmatch(r"([^()/]+)\(([^()]+)\)([^()/]+)", token)
        ranged = re.fullmatch(r"([^()/]+)/([^()/]+)", token)
        if stepped or ranged:
            first = _number(name, (stepped or ranged).group(1))
            step = _number(name, stepped.group(2)) if stepped else 1.0
            last = _number(name, (stepped or ranged).group(3 if stepped else 2))
            if step <= 0 or last < first:
                raise StataError(198, f"option {name}(): `{token}' is not an increasing range")
            count = int(math.floor((last - first) / step + 1e-9)) + 1
            out.extend(first + j * step for j in range(count))
        else:
            out.append(_number(name, token))
    if not out:
        raise StataError(198, f"option {name}() is empty")
    if integer:
        for value in out:
            if value != int(value):
                raise StataError(198, f"option {name}() takes integers, not {_text(value)}")
        return [int(value) for value in out]
    return out


def _convert(name, kind, value):
    if kind == "flag":
        if value is not None:
            raise StataError(198, f"option {name} takes no value")
        return True
    if value is None or value == "":
        raise StataError(198, f"option {name}() needs a value")
    if kind == "int":
        return _number(name, value, integer=True)
    if kind == "real":
        return _number(name, value)
    if kind == "reals":
        return numlist(name, value)
    if kind == "ints":
        return numlist(name, value, integer=True)
    if kind == "word":
        word = value.strip().strip('"')
        if not word or len(word.split()) != 1:
            raise StataError(198, f"option {name}() takes one word")
        return word
    if kind == "words":
        return value.replace('"', " ").split()
    if kind == "groups":  # interactionconstraints(x1 x2, x3 group): the groups of variables that may interact
        groups = [group.split() for group in value.split(",")]
        if not all(groups):
            raise StataError(198, f"option {name}(): an empty group")
        return groups
    raise AssertionError(kind)


def read_options(text, own, engine=True):
    """The options of a command: (its own, by Stata's name; those of the engine, by the engine's name).

    own: name -> kind of the options of the command. A flag of the engine can be turned off with `no<name>`."""
    mine, for_engine, seen = {}, {}, set()
    allowed = dict(own)
    for name, value in split_options(text):
        name = name.lower()
        if name in seen:
            raise StataError(198, f"option {name} given twice")
        seen.add(name)
        if name in allowed:
            mine[name] = _convert(name, allowed[name], value)
        elif engine and name in ENGINE_OPTIONS:
            python_name, kind = ENGINE_OPTIONS[name]
            for_engine[python_name] = _convert(name, kind, value)
        elif engine and name.startswith("no") and ENGINE_OPTIONS.get(name[2:], ("", ""))[1] == "flag":
            if value is not None:
                raise StataError(198, f"option {name} takes no value")
            for_engine[ENGINE_OPTIONS[name[2:]][0]] = False
        else:
            raise StataError(198, f"option {name}{'()' if value is not None else ''} not allowed")
    return mine, for_engine


def _threads(mine):
    """threads(#), else the environment variable BARTMACHINE_THREADS, else all processors (None)."""
    if "threads" in mine:
        if mine["threads"] < 1:
            raise StataError(198, "option threads() takes a positive integer")
        return mine["threads"]
    given = os.environ.get("BARTMACHINE_THREADS", "")
    return int(given) if given.isdigit() and int(given) > 0 else None


def _log(mine):
    return "nolog" not in mine


def _level(mine):
    """level(#), else Stata's c(level), which the ado file passes in bm_clevel: in percent. The confidence level (conf_level) is a hundredth of it."""
    if "level" in mine:
        level = mine["level"]
    else:
        level = _number("level", _get("bm_clevel") or "95")
    if not 10 <= level < 100:
        raise StataError(198, "option level() must be between 10 and 99.99")
    return level


# ---- Data


def _flat(values):
    # Stata's documentation says that Data.get() returns a list of lists for several variables. Nobody could check here whether one variable
    # comes back as a flat list or as a list with one value per observation, so both are taken.
    return [v[0] if isinstance(v, (list, tuple)) else v for v in values]


def _variables():
    return [sfi.Data.getVarName(i) for i in range(sfi.Data.getVarCount())]


def _need(names):
    have = set(_variables())
    for name in names:
        if name not in have:
            raise StataError(111, f"variable {name} not found")


def _raw(var, touse):
    return _flat(sfi.Data.get(var=var, selectvar=touse, missingval=float("nan")))


def _is_missing(value):
    # missingval= asks for NaN; without it Stata gives the huge doubles that it uses for . and .a to .z, which are caught as well
    return value is None or value != value or value >= STATA_MISSING


def _numeric(var, touse):
    """A numeric variable in the observations of touse: floats, NaN for Stata's missing values."""
    values = _raw(var, touse)
    if any(isinstance(v, str) for v in values):
        raise StataError(109, f"variable {var} is a string variable: write it as a factor, i.{var}")
    return [float("nan") if _is_missing(v) else float(v) for v in values]


def number_text(value):
    """A number as the text of a factor's level: without trailing zeros, 3 and not 3.0."""
    if value == int(value) and abs(value) < 1e15:
        return str(int(value))
    return repr(float(value))


def _factor(var, touse):
    """A factor in the observations of touse: texts, None for missing values. The texts are the variable's value labels where it has them, else
    its numbers without trailing zeros, else the strings themselves."""
    values = _raw(var, touse)
    if any(isinstance(v, str) for v in values):
        return [None if v == "" else v for v in values]
    labels = {}
    label_name = sfi.ValueLabel.getVarValueLabel(var)
    if label_name:
        labels = {float(value): str(text) for value, text in sfi.ValueLabel.getValueLabels(label_name).items()}
    out = []
    for v in values:
        if _is_missing(v):
            out.append(None)
        else:
            out.append(labels.get(float(v)) or number_text(float(v)))
    return out


def _predictors(indepvars, factorvars, touse):
    """The predictors as bartmachine takes them, a dict of columns, and the observations (from 0, among those of touse) with a missing value."""
    import numpy as np

    _need(indepvars)
    X, incomplete, where = {}, set(), {}
    for var in indepvars:
        if var in factorvars:
            column = _factor(var, touse)
            missing = [i for i, v in enumerate(column) if v is None]
            X[var] = column
        else:
            column = _numeric(var, touse)
            missing = [i for i, v in enumerate(column) if v != v]
            X[var] = np.array(column, dtype=np.float64)
        if missing:
            where[var] = len(missing)
            incomplete.update(missing)
    return X, sorted(incomplete), where


def _rows(X, keep):
    import numpy as np

    return {name: (column[keep] if isinstance(column, np.ndarray) else [column[i] for i in keep]) for name, column in X.items()}


# ---- Models


class Fitted:
    """A model with what its file does not hold: the roles of the variables and the two classes."""

    def __init__(self, model, depvar, indepvars, factorvars, classes, options, num_rows, second=""):
        self.model = model
        self.second = second  # the treatment of a causal model, the event of a survival model
        self.depvar = depvar  # "" for a model from a file without its JSON file
        self.indepvars = list(indepvars)
        self.factorvars = list(factorvars)
        self.classes = None if classes is None else tuple(float(c) for c in classes)
        self.options = dict(options)  # the engine's options as given at the fit, by the engine's names
        self.num_rows = num_rows
        self.results = {}  # the last result of the commands, which bartmachine_graph draws
        self.labels = None  # the value labels of the two classes of a classification (class1, class0), if the response has them

    @property
    def use_missing(self):
        return bool(self.options.get("use_missing_data"))

    @property
    def kind(self):
        """"regression" or "classification", "multiclass", or the kind of a model built on the fits ("causal", "survival", ...)"""
        if hasattr(self.model, "classification"):
            return "classification" if self.model.classification else "regression"
        if hasattr(self.model, "num_classes"):
            return "multiclass"
        return self.model.kind


_MODELS = {}
_PENDING = {}  # the graph that bartmachine_graph is drawing: its data and commands


def _model(name=None, any_kind=False):
    """The model of that name (by default that of e(model_name)). any_kind: also a multiclass model or a model built on the fits, which only
    predict, bartmachine_save and bartmachine_drop take."""
    fitted = _any_model(name)
    if not any_kind and fitted.kind not in ("regression", "classification"):
        raise StataError(198, f"the model is a {fitted.kind} model: this command is for the regressions and classifications of bartmachine")
    return fitted


def _any_model(name=None):
    name = _get("bm_model") if name is None else name
    if not name:
        raise StataError(301, "last estimates not found: fit a model with bartmachine, or load one with bartmachine_use")
    if name not in _MODELS:
        raise StataError(
            301,
            f"the model {name} is not in memory: models live in Stata's Python session and are lost by python clear, "
            "by bartmachine_drop and when Stata exits. Fit it again, or load it with bartmachine_use",
        )
    return _MODELS[name]


def _model_name(mine):
    name = mine.get("name", DEFAULT_MODEL)
    if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]{0,31}", name):
        raise StataError(198, f"option name(): {name} is not a valid name")
    return name


def stripe_names(names):
    """Names for the rows or columns of a Stata matrix: letters, digits and _ only, at most 32 characters, all different."""
    out, seen = [], set()
    for name in names:
        clean = re.sub(r"[^A-Za-z0-9_]", "_", str(name))[:32] or "_"
        if clean[0].isdigit():
            clean = ("_" + clean)[:32]
        candidate, j = clean, 1
        while candidate in seen:
            j += 1
            suffix = f"_{j}"
            candidate = clean[: 32 - len(suffix)] + suffix
        seen.add(candidate)
        out.append(candidate)
    return out


def _matrix(name, rows, row_names, col_names):
    """Makes the Stata matrix `name` (a temporary name of the ado file). None and numbers that are not finite become Stata's missing value."""
    if not name:
        raise StataError(198, "the ado file gave no name for a matrix (a bug: please report it)")
    missing = sfi.Missing.getValue()
    values = [[missing if (v is None or not math.isfinite(v)) else float(v) for v in row] for row in rows]
    sfi.Matrix.create(name, len(values), len(values[0]), 0)
    sfi.Matrix.store(name, values)
    sfi.Matrix.setRowNames(name, stripe_names(row_names))
    sfi.Matrix.setColNames(name, stripe_names(col_names))


def _model_results(name, fitted):
    """What bartmachine and bartmachine_use post to e()."""
    model = fitted.model
    if fitted.kind == "multiclass":
        features = list(model.features)
        classes = " ".join(number_text(float(c)) if _is_number(c) else str(c) for c in model.classes)
        _set("bm_name", name)
        _set("bm_n", fitted.num_rows)
        _set("bm_classification", 1)
        _set("bm_class0", None)
        _set("bm_class1", None)
        _set("bm_num_trees", model.num_trees)
        _set("bm_num_samples", model.num_samples)
        _set("bm_num_chains", fitted.options.get("num_chains"))
        _set("bm_num_burn_in", fitted.options.get("num_burn_in"))
        _set("bm_thin", fitted.options.get("thin"))
        _set("bm_num_features", len(features))
        _set("bm_rhat", None)
        _set("bm_sigsq_mean", None)
        _set("bm_ess_bulk", None)
        _set("bm_ess_tail", None)
        _set("bm_engine", _bm().engine_version())
        _set("bm_depvar_out", fitted.depvar)
        _set("bm_indepvars_out", " ".join(fitted.indepvars))
        _set("bm_factorvars_out", " ".join(fitted.factorvars))
        _set("bm_features", " ".join(features))
        _set("bm_usemissing", fitted.use_missing)
        _set("bm_num_classes", model.num_classes)
        _set("bm_method", model.method)
        _set("bm_classes", classes)
        _matrix(_get("bm_m_inclusion"), [[None]], ["proportion"], ["none"])  # a multiclass model has no single inclusion proportions
        return
    _set("bm_num_classes", 2 if model.classification else None)
    _set("bm_method", "")
    _set("bm_classes", "")
    convergence = model.convergence()
    features = list(model.features)
    _set("bm_name", name)
    _set("bm_n", fitted.num_rows)
    _set("bm_classification", model.classification)
    _set("bm_class0", None if fitted.classes is None else fitted.classes[0])
    _set("bm_class1", None if fitted.classes is None else fitted.classes[1])
    _set("bm_num_trees", model.num_trees)
    _set("bm_num_samples", model.num_samples)
    _set("bm_num_chains", model.num_chains)
    _set("bm_num_burn_in", model.num_burn_in)
    _set("bm_thin", model.thin)
    _set("bm_num_features", len(features))
    _set("bm_rhat", convergence.rhat)
    # the average of the draws of sigma^2, by the engine's reduction, which adds in R's order: the bits of R's summary
    _set("bm_sigsq_mean", None if model.classification else float(_bm()._core.reduce(model.sigsqs, False, True, False)[0]))
    _set("bm_ess_bulk", convergence.ess_bulk)
    _set("bm_ess_tail", convergence.ess_tail)
    _set("bm_engine", _bm().engine_version())
    _set("bm_depvar_out", fitted.depvar)
    _set("bm_indepvars_out", " ".join(fitted.indepvars))
    _set("bm_factorvars_out", " ".join(fitted.factorvars))
    _set("bm_features", " ".join(features))
    _set("bm_usemissing", fitted.use_missing)
    proportions = model.inclusion_proportions()
    _matrix(_get("bm_m_inclusion"), [[proportions[f] for f in features]], ["proportion"], features)


def _value_texts(var, values):
    """value -> its value label, if the variable has a label for every one of the values; else None"""
    label_name = sfi.ValueLabel.getVarValueLabel(var)
    if not label_name:
        return None
    labels = {float(value): str(text) for value, text in sfi.ValueLabel.getValueLabels(label_name).items()}
    if not all(float(v) in labels for v in values) or len({labels[float(v)] for v in set(values)}) != len(set(values)):
        return None
    return {float(v): labels[float(v)] for v in set(values)}


def _class_value(fitted, label):
    """The value of the response for a class of a multiclass model: by its value label, else the number it is"""
    values = getattr(fitted, "values", None) or {}
    if label in values:
        return values[label]
    if _is_number(label):
        return float(label)
    raise StataError(198, f"the class {label} is not a number of the response: load the model with depvar() of a variable that has it as a value label")


def _is_number(value):
    try:
        float(value)
        return True
    except (TypeError, ValueError):
        return False


def _response(fitted_or_depvar, touse):
    depvar = fitted_or_depvar
    y = _numeric(depvar, touse)
    if any(v != v for v in y):
        raise StataError(416, f"missing values in the response {depvar}")
    return y


def fit():
    """bartmachine depvar indepvars [if] [in] [, options]"""
    import numpy as np

    bm = _bm()
    depvar = _get("bm_depvar")
    indepvars = _get("bm_indepvars").split()
    factorvars = _get("bm_factorvars").split()
    touse = _get("bm_touse")
    mine, options = read_options(
        _get("bm_options"),
        {"classification": "flag", "positive": "real", "name": "word", "method": "word", "classorder": "reals", "referenceclass": "real",
         "array": "int", **COMMON_OPTIONS},
    )
    name = _model_name(mine)
    _set("bm_arr", "")
    if "array" in mine and mine["array"] < 1:
        raise StataError(198, "array() must be at least 1")
    if not indepvars:
        raise StataError(102, "too few variables specified: bartmachine needs a response and at least one predictor")
    if depvar in indepvars:
        raise StataError(198, f"the response {depvar} is also a predictor")
    if "positive" in mine and "classification" not in mine:
        raise StataError(198, "option positive() needs option classification")
    for group in options.get("interaction_constraints", []):
        for var in group:
            if var not in indepvars:
                raise StataError(198, f"option interactionconstraints(): {var} is not a predictor")
    _need([depvar])
    X, incomplete, where = _predictors(indepvars, factorvars, touse)
    y = _response(depvar, touse)
    if not y:
        raise StataError(2000, "no observations")
    if incomplete and not options.get("use_missing_data"):
        counts = ", ".join(f"{var} ({count})" for var, count in where.items())
        raise StataError(
            416,
            f"missing values in the predictors: {counts}. Give the option usemissing, with which the trees handle missing values, "
            "or leave those observations out with if",
        )
    classification = "classification" in mine
    multiclass = {"method": "method", "classorder": "class_order", "referenceclass": "reference_class"}
    if classification and "positive" not in mine and len(set(y)) > 2:
        if "array" in mine:
            raise StataError(198, "option array() is for regressions and classifications of two classes")
        given = {python: mine[name] for name, python in multiclass.items() if name in mine}
        # with value labels on every value the classes are the labels, as R's factor levels are; else the numbers
        texts = _value_texts(depvar, y)
        response = np.array(y, dtype=np.float64) if texts is None else np.array([texts[v] for v in y], dtype=object)
        if texts is not None:
            for key in ("class_order", "reference_class"):
                if key in given:
                    values = given[key] if isinstance(given[key], list) else [given[key]]
                    mapped = [texts.get(float(v), v) for v in values]
                    given[key] = mapped if isinstance(given[key], list) else mapped[0]
        report, finish = _progress(_log(mine))
        try:
            model = bm.fit_multiclass(X, response, num_threads=_threads(mine), progress=report, **given, **options)
        finally:
            finish()
        fitted = Fitted(model, depvar, indepvars, factorvars, None, options, len(y))
        fitted.values = None if texts is None else {text: value for value, text in texts.items()}
        _MODELS[name] = fitted
        _model_results(name, fitted)
        return
    for stata_name in multiclass:
        if stata_name in mine:
            raise StataError(198, f"option {stata_name}() is for responses of three or more classes, with the option classification")
    report, finish = _progress(_log(mine))
    try:
        arguments = dict(classification=classification, positive_class=mine.get("positive"), num_threads=_threads(mine), progress=report, **options)
        if "array" in mine:
            # R's bartMachineArr(fit, R = array): the fit and array - 1 replicates, kept as name, name_2, ..., for predict, average()
            models = bm.fit_array(X, np.array(y, dtype=np.float64), mine["array"], **arguments)
        else:
            models = [bm.fit(X, np.array(y, dtype=np.float64), **arguments)]
    finally:
        finish()
    model = models[0]
    texts = _value_texts(depvar, y) if classification else None
    labels = None if texts is None or model.classes is None else [texts[float(model.classes[1])], texts[float(model.classes[0])]]
    names = [name] + [f"{name}_{j}" for j in range(2, len(models) + 1)]
    for other, more in zip(names[1:], models[1:]):
        _MODELS[other] = Fitted(more, depvar, indepvars, factorvars, more.classes, options, len(y))
    fitted = Fitted(model, depvar, indepvars, factorvars, model.classes, options, len(y))
    fitted.labels = labels
    _MODELS[name] = fitted
    _model_results(name, fitted)
    if len(models) > 1:
        _set("bm_arr", " ".join(names))
        _say(f"(an array of {len(models)} models, as R's bartMachineArr: {' '.join(names)}; predict newvar, average(`e(arr)') averages them)")


def _training_data(fitted, touse, options):
    """The data of the commands that fit models again: X, y and what says whether it is a classification."""
    import numpy as np

    if not fitted.depvar:
        raise StataError(198, "the model was loaded from a file without its response: give bartmachine_use the option depvar()")
    _need([fitted.depvar])
    X, incomplete, where = _predictors(fitted.indepvars, fitted.factorvars, touse)
    y = _response(fitted.depvar, touse)
    if not y:
        raise StataError(2000, "no observations")
    if incomplete and not options.get("use_missing_data"):
        counts = ", ".join(f"{var} ({count})" for var, count in where.items())
        raise StataError(416, f"missing values in the predictors: {counts}. Leave those observations out with if")
    kind = {"classification": fitted.model.classification}
    if fitted.model.classification:
        if fitted.classes is None:
            raise StataError(198, "the model was loaded without its classes: give bartmachine_use the option classes()")
        kind["positive_class"] = fitted.classes[1]
    return X, np.array(y, dtype=np.float64), kind


def _refit_options(fitted, given):
    """The options of the fit, changed by those given to this command. A fit whose chains followed its threads (no chains()) is refitted with as
    many chains as it has, so that the results do not depend on the threads of the later command (R takes its cores at that time)."""
    options = dict(fitted.options)
    if options.get("num_chains") is None and getattr(fitted.model, "num_chains", None):
        options["num_chains"] = fitted.model.num_chains
    return {**options, **given}


# ---- predict


def predict():
    """predict newvar(s) [if] [in] [, mean | pr | class | credible | prediction | draws  level(#) probrule(#) average(names) threads(#)]"""
    import numpy as np

    fitted = _model(any_kind=True)
    if fitted.kind not in ("regression", "classification"):
        return _predict_other(fitted)
    model = fitted.model
    newvars = _get("bm_newvars").split()
    touse = _get("bm_touse")
    if len(newvars) > 2:
        raise StataError(103, "too many variables specified")
    kinds = ("mean", "pr", "class", "credible", "prediction", "draws")
    own = {kind: "flag" for kind in kinds}
    own.update({"level": "real", "probrule": "real", "average": "words", "threads": "int"})
    mine, _ = read_options(_get("bm_options"), own, engine=False)
    chosen = [kind for kind in kinds if kind in mine]
    if len(chosen) > 1:
        raise StataError(198, f"only one of {', '.join(chosen)} is allowed")
    kind = chosen[0] if chosen else "mean"
    if kind == "pr":
        if not model.classification:
            raise StataError(198, "option pr is for classifications; the model is a regression")
        kind = "mean"
    if kind == "class" and not model.classification:
        raise StataError(198, "option class is for classifications; the model is a regression")
    if kind == "class" and fitted.classes is None:
        raise StataError(198, "the model was loaded without its classes: give bartmachine_use the option classes()")
    if kind == "prediction" and model.classification:
        raise StataError(198, "prediction intervals are for regressions; the model is a classification")
    if "probrule" in mine and kind != "class":
        raise StataError(198, "option probrule() needs option class")
    # average(names): the average of the posterior means of these models, by the engine (R's predict() of a bartMachineArr)
    averaged = []
    if "average" in mine:
        if kind != "mean":
            raise StataError(198, "option average() gives the average of posterior means (or probabilities): not with " + kind)
        if not mine["average"]:
            raise StataError(198, "average() needs the names of models")
        for name in mine["average"]:
            other = _model(name)
            if other.model.classification != model.classification:
                current = _get("bm_model")
                raise StataError(198, f"the model {name} is a {'classification' if other.model.classification else 'regression'}, and {current} is not")
            averaged.append(other.model)
    wanted = 2 if kind in ("credible", "prediction") else 1
    if len(newvars) != wanted:
        what = "two new variables, for the lower and the upper end" if wanted == 2 else "one new variable"
        raise StataError(103 if len(newvars) > wanted else 102, f"option {kind} needs {what}")
    percent = _level(mine)
    conf_level = percent / 100.0
    threads = _threads(mine)

    X, incomplete, _ = _predictors(fitted.indepvars, fitted.factorvars, touse)
    rows = len(next(iter(X.values())))
    # Without usemissing the model cannot predict where a predictor is missing: those observations get missing values, as predict does in Stata
    skipped = set() if fitted.use_missing else set(incomplete)
    keep = [i for i in range(rows) if i not in skipped]
    at = _rows(X, keep) if skipped else X

    if kind == "draws":
        names = [f"{newvars[0]}{j + 1}" for j in range(model.num_samples)]
        labels = []
    else:
        names = newvars
    have = set(_variables())
    for name in names:
        if name in have:
            raise StataError(110, f"variable {name} already defined")
        if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]{0,31}", name):
            raise StataError(198, f"{name} invalid name")

    what = "Pr" if model.classification else "f"
    percent = _g(percent)
    columns = []
    if keep:
        if kind == "mean" and averaged:
            columns = [_bm().average_prediction(averaged, at, num_threads=threads)]
        elif kind == "mean":
            columns = [model.predict(at, num_threads=threads)]
        elif kind == "class":
            columns = [model.predict_class(at, prob_rule=mine.get("probrule", 0.5), num_threads=threads)]
        elif kind == "credible":
            columns = list(model.credible_intervals(at, conf_level=conf_level, num_threads=threads).T)
        elif kind == "prediction":
            columns = list(model.prediction_intervals(at, conf_level=conf_level, num_threads=threads).T)
        else:
            columns = list(model.posterior(at, num_threads=threads).T)
    if kind == "mean":
        labels = [f"Pr({fitted.depvar or 'y'} = {number_text(fitted.classes[1])})" if fitted.classes else "Posterior mean"]
        if model.classification and not fitted.classes:
            labels = ["Pr(second class)"]
        if averaged:
            labels = [f"Average of {labels[0][0].lower()}{labels[0][1:]} over {len(averaged)} models"]
    elif kind == "class":
        labels = ["Predicted class"]
    elif kind == "credible":
        labels = [f"{percent}% credible interval of {what}, {end}" for end in ("lower end", "upper end")]
    elif kind == "prediction":
        labels = [f"{percent}% prediction interval, {end}" for end in ("lower end", "upper end")]

    missing = sfi.Missing.getValue()
    for j, name in enumerate(names):
        sfi.Data.addVarDouble(name)
        if rows:
            values = [missing] * rows
            if keep:
                for i, v in zip(keep, np.asarray(columns[j], dtype=np.float64).tolist()):
                    values[i] = v if math.isfinite(v) else missing
            sfi.Data.store(name, None, values, touse)
    _set("bm_labels", _label_list(labels))
    if skipped:
        _say(f"({len(skipped)} missing value{'s' if len(skipped) != 1 else ''} generated: predictors are missing and the model was fitted without usemissing)")
    if kind == "draws":
        _say(f"({len(names)} variables created: {names[0]} to {names[-1]}, one for each posterior draw)")


# ---- The models of three or more classes, and those built on the fits

# What predict computes for each kind: name -> (number of new variables, the result of the engine and its column(s))
PREDICTIONS = {
    "causal": {"cate": 1, "credible": 2, "mu0": 1, "mu1": 1},
    "survival": {"rmst": 1, "credible": 2, "median": 1, "survival": 1},
    "competing_risks": {"rmst": 1, "credible": 2, "median": 1, "survival": 1},
    "hurdle": {"mean": 1, "credible": 2, "prediction": 2, "probzero": 1, "positive": 1},
}


def _label_list(labels):
    """The labels of new variables as one macro of quoted words, which the ado file takes apart with `: word # of`"""
    return " ".join('"' + label.replace('"', "'") + '"' for label in labels)


def _new_variables(names):
    have = set(_variables())
    for name in names:
        if name in have:
            raise StataError(110, f"variable {name} already defined")
        if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]{0,31}", name):
            raise StataError(198, f"{name} invalid name")


def _store(names, columns, keep, rows, touse):
    import numpy as np

    missing = sfi.Missing.getValue()
    for j, name in enumerate(names):
        sfi.Data.addVarDouble(name)
        if rows:
            values = [missing] * rows
            for i, v in zip(keep, np.asarray(columns[j], dtype=np.float64).tolist()):
                values[i] = v if math.isfinite(v) else missing
            sfi.Data.store(name, None, values, touse)


def _predict_other(fitted):
    """predict after a multiclass model (pr: a new variable per class; class) or a model built on the fits (see PREDICTIONS)"""
    model = fitted.model
    newvars = _get("bm_newvars").split()
    touse = _get("bm_touse")
    kind = fitted.kind
    if kind == "multiclass":
        mine, _ = read_options(_get("bm_options"), {"pr": "flag", "class": "flag", "threads": "int"}, engine=False)
        if "pr" in mine and "class" in mine:
            raise StataError(198, "only one of pr and class is allowed")
        what = "class" if "class" in mine else "pr"
        wanted = 1 if what == "class" else model.num_classes
    else:
        if kind not in PREDICTIONS:
            raise StataError(198, f"predict does not take a {kind} model")
        own = {name: "flag" for name in PREDICTIONS[kind]}
        if "survival" in own:
            own["survival"] = "int"
            own["horizon"] = "real"
        own.update({"level": "real", "threads": "int"})
        mine, _ = read_options(_get("bm_options"), own, engine=False)
        chosen = [name for name in PREDICTIONS[kind] if name in mine]
        if len(chosen) > 1:
            raise StataError(198, f"only one of {', '.join(chosen)} is allowed")
        what = chosen[0] if chosen else next(iter(PREDICTIONS[kind]))
        wanted = PREDICTIONS[kind][what]
    if len(newvars) != wanted:
        raise StataError(103 if len(newvars) > wanted else 102, f"{what} needs {wanted} new variable{'s' if wanted != 1 else ''}")
    _new_variables(newvars)
    threads = _threads(mine)
    X, incomplete, _ = _predictors(fitted.indepvars, fitted.factorvars, touse)
    rows = len(next(iter(X.values())))
    skipped = set() if fitted.use_missing else set(incomplete)
    keep = [i for i in range(rows) if i not in skipped]
    at = _rows(X, keep) if skipped else X
    labels = []
    columns = [[] for _ in newvars]
    if keep:
        if kind == "multiclass":
            if what == "pr":
                p = model.predict(at, num_threads=threads)
                columns = [p[:, k] for k in range(model.num_classes)]
                labels = [f"Pr({fitted.depvar or 'y'} = {number_text(float(c)) if _is_number(c) else c})" for c in model.classes]
            else:
                columns = [[_class_value(fitted, c) for c in model.predict_class(at, num_threads=threads)]]
                labels = ["Predicted class"]
        else:
            conf_level = _level(mine) / 100.0
            if kind == "causal":
                r = model.predict(at, conf_level=conf_level, num_threads=threads)
                columns = {"cate": [r["cate_mean"]], "credible": [r["cate_lower"], r["cate_upper"]], "mu0": [r["mu_0"]], "mu1": [r["mu_1"]]}[what]
                labels = {"cate": ["Conditional average treatment effect"], "credible": ["CATE, lower end", "CATE, upper end"],
                          "mu0": ["E(y | x, untreated)"], "mu1": ["E(y | x, treated)"]}[what]
            elif kind in ("survival", "competing_risks"):
                r = model.predict(at, horizon=mine.get("horizon"), conf_level=conf_level, num_threads=threads)
                if what == "survival":
                    position = mine["survival"]
                    times = r["times"]
                    if not 1 <= position <= len(times):
                        raise StataError(198, f"the option survival takes a position in the grid of times, from 1 to {len(times)}")
                    columns = [r["survival_mean"][position - 1, :]]
                    labels = [f"Survival at t = {_g(float(times[position - 1]))}"]
                else:
                    columns = {"rmst": [r["rmst_mean"]], "credible": [r["rmst_lower"], r["rmst_upper"]], "median": [r["median_estimate"]]}[what]
                    labels = {"rmst": ["Restricted mean survival time"], "credible": ["RMST, lower end", "RMST, upper end"],
                              "median": ["Median survival time"]}[what]
            else:
                r = model.predict(at, conf_level=conf_level, num_threads=threads)
                columns = {"mean": [r["mean"]], "credible": [r["lower"], r["upper"]], "prediction": [r["pi_lower"], r["pi_upper"]],
                           "probzero": [r["prob_zero"]], "positive": [r["positive_mean"]]}[what]
                labels = {"mean": ["E(y | x)"], "credible": ["E(y | x), lower end", "E(y | x), upper end"],
                          "prediction": ["Prediction interval, lower end", "Prediction interval, upper end"], "probzero": ["Pr(y = 0 | x)"],
                          "positive": ["E(y | x, y > 0)"]}[what]
    _store(newvars, columns, keep, rows, touse)
    _set("bm_labels", _label_list(labels))
    if skipped:
        _say(f"({len(skipped)} missing value{'s' if len(skipped) != 1 else ''} generated: predictors are missing and the model was fitted without usemissing)")


def _wrapper_results(name, fitted):
    """What bartmachine_causal, bartmachine_survival, bartmachine_competing_risks, bartmachine_hurdle and bartmachine_use post to e()"""
    model = fitted.model
    summary = model.summary()
    _set("bm_name", name)
    _set("bm_kind", model.kind)
    _set("bm_n", fitted.num_rows)
    _set("bm_num_trees", next(iter(model.num_trees.values())))
    _set("bm_num_samples", model.num_samples)
    _set("bm_roles", " ".join(model.roles))
    _set("bm_engine", _bm().engine_version())
    _set("bm_depvar_out", fitted.depvar)
    _set("bm_secondvar_out", fitted.second)
    _set("bm_indepvars_out", " ".join(fitted.indepvars))
    _set("bm_factorvars_out", " ".join(fitted.factorvars))
    _set("bm_usemissing", fitted.use_missing)
    _set("bm_level", 100 * float(summary["conf_level"][0]))
    if model.kind == "causal":
        e = summary["estimates"]
        rows = [[*e[i, :4].tolist(), float(summary["num_averaged"][i])] for i in range(3)]
        _matrix(_get("bm_m_results"), rows, ["ATE", "ATT", "ATC"], ["estimate", "sd", "lower", "upper", "n"])
        _set("bm_num_flagged", summary["num_flagged"][0])
        _set("bm_num_treated", summary["num_treated"][0])
    elif model.kind in ("survival", "competing_risks"):
        times = summary["times"].tolist()
        _matrix(_get("bm_m_results"), [times], ["time"], [f"t{j + 1}" for j in range(len(times))])
        _set("bm_num_flagged", None)
        _set("bm_num_treated", None)
    else:
        _matrix(_get("bm_m_results"), [[float(summary["num_rows"][0]), float(summary["num_zeros"][0])]], ["count"], ["rows", "zeros"])
        _set("bm_num_flagged", None)
        _set("bm_num_treated", None)


def _wrapper_fit(kind):
    import numpy as np

    bm = _bm()
    depvar = _get("bm_depvar")
    second = _get("bm_secondvar")
    indepvars = _get("bm_indepvars").split()
    factorvars = _get("bm_factorvars").split()
    touse = _get("bm_touse")
    own = {"name": "word", "level": "real", **COMMON_OPTIONS}
    if kind == "causal":
        own.update({"propensity": "word", "nopropensity": "flag", "binary": "flag", "overlaprule": "word", "overlapcut": "real", "excludeflagged": "flag"})
    elif kind == "hurdle":
        own.update({"nologtransform": "flag"})
    else:
        own.update({"timepoints": "int"})
    mine, options = read_options(_get("bm_options"), own)
    name = _model_name(mine)
    if not indepvars:
        raise StataError(102, "too few variables specified: give at least one covariate")
    for var in [depvar, second]:
        if var and var in indepvars:
            raise StataError(198, f"{var} is also a covariate")
    _need([v for v in (depvar, second) if v])
    X, incomplete, where = _predictors(indepvars, factorvars, touse)
    if incomplete and not options.get("use_missing_data"):
        counts = ", ".join(f"{var} ({count})" for var, count in where.items())
        raise StataError(416, f"missing values in the covariates: {counts}. Give the option usemissing, or leave those observations out with if")
    y = np.array(_response(depvar, touse), dtype=np.float64)
    if not len(y):
        raise StataError(2000, "no observations")
    common = {"conf_level": _level(mine) / 100.0 if "level" in mine else None, "num_threads": _threads(mine)}
    report, finish = _progress(_log(mine))
    try:
        if kind == "causal":
            treatment = np.array(_response(second, touse), dtype=np.float64)
            if "propensity" in mine and "nopropensity" in mine:
                raise StataError(198, "only one of propensity() and nopropensity is allowed")
            propensity = None
            if "nopropensity" in mine:
                propensity = False
            elif "propensity" in mine:
                propensity = np.array(_response(mine["propensity"], touse), dtype=np.float64)
            model = bm.fit_causal(X, treatment, y, binary="binary" in mine or None, propensity=propensity, overlap_rule=mine.get("overlaprule"),
                                  overlap_cut=mine.get("overlapcut"), exclude_flagged="excludeflagged" in mine or None, progress=report, **common,
                                  **options)
        elif kind in ("survival", "competing_risks"):
            event = np.array(_response(second, touse), dtype=np.float64)
            if not np.all(event == np.round(event)):
                raise StataError(198, f"the event variable {second} must be whole numbers: 0 for censored, else the type of event")
            fitter = bm.fit_survival if kind == "survival" else bm.fit_competing_risks
            model = fitter(X, y, event.astype(int), num_time_points=mine.get("timepoints"), progress=report, **common, **options)
        else:
            model = bm.fit_hurdle(X, y, log_transform=False if "nologtransform" in mine else None, progress=report, **common, **options)
    except ValueError as error:
        raise StataError(198, str(error)) from None
    finally:
        finish()
    fitted = Fitted(model, depvar, indepvars, factorvars, None, options, len(y), second)
    _MODELS[name] = fitted
    _wrapper_results(name, fitted)


def causal():
    """bartmachine_causal depvar treatvar covariates [if] [in] [, options]"""
    _wrapper_fit("causal")


def survival():
    """bartmachine_survival timevar eventvar covariates [if] [in] [, options]"""
    _wrapper_fit("survival")


def competing_risks():
    """bartmachine_competing_risks timevar eventvar covariates [if] [in] [, options]"""
    _wrapper_fit("competing_risks")


def hurdle():
    """bartmachine_hurdle depvar covariates [if] [in] [, options]"""
    _wrapper_fit("hurdle")


# ---- Importance, interactions, selection, tests


def importance():
    """bartmachine_importance [if] [in] [, replicates(#) counttrees options]"""
    fitted = _model()
    mine, given = read_options(_get("bm_options"), {"replicates": "int", "counttrees": "flag", **COMMON_OPTIONS})
    if "replicates" not in mine:
        if given or "counttrees" in mine:
            raise StataError(198, "options of the models and counttrees need replicates(#), with which models are fitted again")
        proportions = fitted.model.inclusion_proportions()
        features = list(proportions)
        _matrix(_get("bm_m_importance"), [[proportions[f]] for f in features], features, ["proportion"])
        _set("bm_replicated", 0)
        _set("bm_features", " ".join(features))
        return
    options = _refit_options(fitted, given)
    X, y, kind = _training_data(fitted, _get("bm_touse"), options)
    report, finish = _progress(_log(mine))
    try:
        result = _bm().var_importance(
            X, y, num_replicates=mine["replicates"], count_trees="counttrees" in mine, num_threads=_threads(mine), progress=report, **kind, **options
        )
    finally:
        finish()
    fitted.results["importance"] = result
    mean, sd = result.mean, result.sd
    _matrix(_get("bm_m_importance"), [[mean[f], sd[f]] for f in result.features], result.features, ["mean", "sd"])
    _set("bm_replicated", 1)
    _set("bm_features", " ".join(result.features))


def interactions():
    """bartmachine_interactions [if] [in] [, replicates(#) options]"""
    fitted = _model()
    mine, given = read_options(_get("bm_options"), {"replicates": "int", **COMMON_OPTIONS})
    if "replicates" not in mine:
        if given:
            raise StataError(198, "options of the models need replicates(#), with which models are fitted again")
        features = list(fitted.model.features)
        _matrix(_get("bm_m_mean"), fitted.model.interaction_counts().tolist(), features, features)
        _set("bm_replicated", 0)
        _set("bm_features", " ".join(features))
        return
    options = _refit_options(fitted, given)
    X, y, kind = _training_data(fitted, _get("bm_touse"), options)
    report, finish = _progress(_log(mine))
    try:
        result = _bm().interactions(X, y, num_replicates=mine["replicates"], num_threads=_threads(mine), progress=report, **kind, **options)
    finally:
        finish()
    fitted.results["interactions"] = result
    _matrix(_get("bm_m_mean"), result.mean.tolist(), result.features, result.features)
    _matrix(_get("bm_m_sd"), result.sd.tolist(), result.features, result.features)
    _set("bm_replicated", 1)
    _set("bm_features", " ".join(result.features))


def select():
    """bartmachine_select [if] [in] [, replicates(#) permutations(#) seltrees(#) selalpha(#) options]"""
    fitted = _model()
    own = {"replicates": "int", "permutations": "int", "seltrees": "int", "selalpha": "real", **COMMON_OPTIONS}
    mine, given = read_options(_get("bm_options"), own)
    options = _refit_options(fitted, given)
    X, y, kind = _training_data(fitted, _get("bm_touse"), options)
    # The number of trees of the selection is its own (seltrees(), 20 by default in bartmachine), not that of the model
    options.pop("num_trees", None)
    arguments = {}
    for stata, python in (("replicates", "num_replicates"), ("permutations", "num_permutations"), ("seltrees", "num_trees"), ("selalpha", "alpha")):
        if stata in mine:
            arguments[python] = mine[stata]
    report, finish = _progress(_log(mine))
    try:
        result = _bm().select_variables(X, y, num_threads=_threads(mine), progress=report, options=options, **kind, **arguments)
    finally:
        finish()
    fitted.results["select"] = result
    features = list(result.inclusion_proportions)
    rows = [
        [
            result.inclusion_proportions[f], result.local_cutoffs[f], result.global_max_cutoff, result.global_se_cutoffs[f],
            float(f in result.local), float(f in result.global_max), float(f in result.global_se),
        ]
        for f in features
    ]
    columns = ["proportion", "local_cutoff", "global_max_cutoff", "global_se_cutoff", "local", "global_max", "global_se"]
    _matrix(_get("bm_m_select"), rows, features, columns)
    _set("bm_features", " ".join(features))
    _set("bm_local", " ".join(result.local))
    _set("bm_global_max", " ".join(result.global_max))
    _set("bm_global_se", " ".join(result.global_se))
    _set("bm_global_max_cutoff", result.global_max_cutoff)
    _say("Variables selected (features of the model: a factor has one per level)")
    _say(f"  local rule:      {' '.join(result.local) or '(none)'}")
    _say(f"  global SE rule:  {' '.join(result.global_se) or '(none)'}")
    _say(f"  global max rule: {' '.join(result.global_max) or '(none)'}")


def permtest():
    """bartmachine_permtest [varlist] [if] [in] [, permutations(#) stopalpha(#) options]"""
    fitted = _model()
    mine, given = read_options(_get("bm_options"), {"permutations": "int", "stopalpha": "real", **COMMON_OPTIONS})
    columns = [term[2:] if term.startswith("i.") else term for term in _get("bm_vars").split()]
    for var in columns:
        if var not in fitted.indepvars:
            raise StataError(198, f"{var} is not a predictor of the model: they are {' '.join(fitted.indepvars)}")
    options = _refit_options(fitted, given)
    X, y, kind = _training_data(fitted, _get("bm_touse"), options)
    arguments = {"num_permutations": mine["permutations"]} if "permutations" in mine else {}
    if "stopalpha" in mine:
        arguments["stop_alpha"] = mine["stopalpha"]
    report, finish = _progress(_log(mine))
    try:
        result = _bm().permutation_test(X, y, columns or None, num_threads=_threads(mine), progress=report, **kind, **arguments, **options)
    finally:
        finish()
    _permtest_results(fitted, result, columns)


def _permtest_results(fitted, result, columns, what=None):
    """What bartmachine_permtest and bartmachine_linearity return and show"""
    fitted.results["permtest"] = result
    fits = result.permuted_fits.tolist()
    _set("bm_p", result.p_value)
    _set("bm_fit", result.fit)
    _set("bm_num_permutations", len(fits))
    _set("bm_tested", " ".join(columns))
    _set("bm_has_matrix", 0)
    if 0 < len(fits) <= MATRIX_ROWS:
        _matrix(_get("bm_m_permuted"), [[v] for v in fits], [f"p{j + 1}" for j in range(len(fits))], ["fit"])
        _set("bm_has_matrix", 1)
    measure = "share misclassified" if result.classification else "pseudo R-squared"
    _say(what or f"Permutation test of {'all predictors' if not columns else ' '.join(columns)}")
    _say(f"  {measure} of the model: {result.fit:.4f}")
    _say(f"  permutations: {len(fits)}    p-value: {result.p_value:.4f}")


def linearity():
    """bartmachine_linearity [if] [in] [, permutations(#) stopalpha(#) options]: R's linearity_test() of the response of the model on its predictors:
    a model of the residuals of the least-squares regression, and the permutation test of all predictors of it"""
    fitted = _model()
    if fitted.model.classification:
        raise StataError(198, "the linearity test is for regressions; the model is a classification")
    mine, given = read_options(_get("bm_options"), {"permutations": "int", "stopalpha": "real", **COMMON_OPTIONS})
    options = _refit_options(fitted, given)
    X, y, _ = _training_data(fitted, _get("bm_touse"), options)
    bm = _bm()
    residuals = bm.ols_residuals(X, y)
    arguments = {"num_permutations": mine["permutations"]} if "permutations" in mine else {}
    if "stopalpha" in mine:
        arguments["stop_alpha"] = mine["stopalpha"]
    report, finish = _progress(_log(mine))
    try:
        result = bm.permutation_test(X, residuals, None, classification=False, num_threads=_threads(mine), progress=report, **arguments, **options)
    finally:
        finish()
    _permtest_results(fitted, result, [], "Linearity test: permutation test of all predictors in a model of the residuals of the linear regression")


def convergence():
    """bartmachine_convergence [if] [in] [, numrows(#) rows(numlist) rhatthreshold(#) gewekefrac1(#) gewekefrac2(#) gewekezthreshold(#)
    maxrowsshown(#) threads(#)]: R's bart_machine_convergence_diagnostics() and its print()"""
    fitted = _model()
    own = {"numrows": "int", "rows": "ints", "rhatthreshold": "real", "gewekefrac1": "real", "gewekefrac2": "real", "gewekezthreshold": "real",
           "maxrowsshown": "int", "threads": "int"}
    mine, _ = read_options(_get("bm_options"), own, engine=False)
    arguments = {python: mine[stata] for stata, python in (("rhatthreshold", "rhat_threshold"), ("gewekefrac1", "geweke_frac1"),
                                                           ("gewekefrac2", "geweke_frac2"), ("gewekezthreshold", "geweke_z_threshold"))
                 if stata in mine}
    X = None
    if fitted.num_rows and mine.get("numrows") != 0:
        # the training data: the estimation sample, or the observations of if and in, which must be those of the fit
        X, incomplete, _ = _predictors(fitted.indepvars, fitted.factorvars, _get("bm_touse"))
        n = len(next(iter(X.values()))) if X else 0
        if n != fitted.num_rows:
            raise StataError(198, f"the model was fitted to {fitted.num_rows} observations and {n} are selected: give those of the fit (if, in)")
    elif "rows" in mine:
        raise StataError(198, "rows() needs the training data, which a model loaded from a file does not have")
    if "rows" in mine:
        arguments["rows"] = mine["rows"]
    elif "numrows" in mine:
        arguments["num_rows"] = mine["numrows"]
    diagnostics = fitted.model.convergence_diagnostics(X, num_threads=_threads(mine), **arguments)
    fitted.results["convergence_diagnostics"] = diagnostics
    r = diagnostics.results
    names = ["quantity", "row", "rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag"]
    count = len(r["quantity"])
    label = {0: "sigsq", 1: "k", 2: "num_leaves"}
    stripe = [f"row{int(row)}" if int(q) == 3 else label[int(q)] for q, row in zip(r["quantity"], r["row"])]
    _set("bm_has_matrix", 0)
    if count <= MATRIX_ROWS:
        _matrix(_get("bm_m_diagnostics"), [[float(r[name][i]) for name in names] for i in range(count)], stripe, names)
        _set("bm_has_matrix", 1)
    _set("bm_max_rhat", float(r["max_rhat"][0]))
    _set("bm_converged", float(r["converged"][0]))
    _set("bm_num_chains", float(r["num_chains"][0]))
    _set("bm_draws_per_chain", float(r["draws_per_chain"][0]))
    _set("bm_rows", " ".join(str(int(v)) for v in r["rows"]))
    for line in diagnostics.text(mine.get("maxrowsshown", 10)).rstrip("\n").split("\n"):
        _say(line)


def nodes():
    """bartmachine_nodes [if] [in] [, sample(#)]: R's extract_raw_node_data(g = #), a row per node of the trees of posterior sample #, in
    r(nodes); with the training data (the estimation sample) the numbers of records and the posterior moments of the leaves"""
    fitted = _model()
    mine, _ = read_options(_get("bm_options"), {"sample": "int"}, engine=False)
    sample = mine.get("sample", 1)
    if not 1 <= sample <= fitted.model.num_samples:
        raise StataError(198, f"sample() must be between 1 and {fitted.model.num_samples}")
    X = None
    if fitted.num_rows:
        X, _, _ = _predictors(fitted.indepvars, fitted.factorvars, _get("bm_touse"))
        if not X or len(next(iter(X.values()))) != fitted.num_rows:
            X = None
    table = fitted.model.node_table(sample - 1, X)
    names = list(table)
    count = len(table["tree"])
    if count > MATRIX_ROWS:
        raise StataError(198, f"the trees of the sample have {count} nodes, more than a matrix holds ({MATRIX_ROWS})")
    _matrix(_get("bm_m_nodes"), [[float(table[name][i]) for name in names] for i in range(count)], [f"n{i + 1}" for i in range(count)], names)
    _set("bm_num_nodes", count)
    _set("bm_num_leaves", int(sum(table["is_leaf"])))
    _set("bm_sample", sample)
    _set("bm_with_data", 0 if X is None else 1)
    _say(f"Nodes of the trees of posterior sample {sample}: {count} ({int(sum(table['is_leaf']))} leaves) in r(nodes)"
         + ("" if X is not None else "; without the training data, no numbers of records or posterior moments"))


def weights():
    """bartmachine_weights [if] [in]: R's get_projection_weights(): the weight of every training observation (the estimation sample) in the
    prediction at each observation of if and in, in r(weights)"""
    fitted = _model()
    if not fitted.num_rows or _get("bm_esample") == "":
        raise StataError(198, "the projection weights need the training data: the estimation sample of a fit in this session")
    mine, _ = read_options(_get("bm_options"), {"threads": "int"}, engine=False)
    training, _, _ = _predictors(fitted.indepvars, fitted.factorvars, _get("bm_esample"))
    if len(next(iter(training.values()))) != fitted.num_rows:
        raise StataError(198, "the estimation sample changed since the fit")
    at, _, _ = _predictors(fitted.indepvars, fitted.factorvars, _get("bm_touse"))
    rows = len(next(iter(at.values())))
    if rows > MATRIX_ROWS or fitted.num_rows > MATRIX_ROWS:
        raise StataError(198, f"r(weights) would have more than {MATRIX_ROWS} rows or columns: select fewer observations with if or in")
    w = fitted.model.projection_weights(training, at, num_threads=_threads(mine))
    _matrix(_get("bm_m_weights"), w.tolist(), [f"r{i + 1}" for i in range(rows)], [f"t{j + 1}" for j in range(fitted.num_rows)])
    _set("bm_num_rows", rows)
    _say(f"Projection weights of {fitted.num_rows} training observations at {rows} observations in r(weights)")


def cv():
    """bartmachine_cv [if] [in] [, kgrid() qgrid() nugrid() nuqgrid() alphagrid() treesgrid() folds(#) foldvar(varname) loss() generate(stub)
    options]"""
    import itertools

    import numpy as np

    fitted = _model()
    grids = {"kgrid": "k", "qgrid": "q", "nugrid": "nu", "alphagrid": "alpha", "treesgrid": "num_trees"}
    own = {name: ("ints" if name == "treesgrid" else "reals") for name in grids}
    own.update({"nuqgrid": "reals", "folds": "int", "foldvar": "word", "generate": "word", "loss": "word", **COMMON_OPTIONS})
    mine, given = read_options(_get("bm_options"), own)
    touse = _get("bm_touse")
    options = _refit_options(fitted, given)
    grid = {python: mine[stata] for stata, python in grids.items() if stata in mine}
    if "nuqgrid" in mine:
        # pairs of nu and q, as R's nu_q_cvs: the points are then every combination in R's order (alpha slowest, then k, the pairs, the trees)
        pairs = mine["nuqgrid"]
        if len(pairs) % 2 or "nu" in grid or "q" in grid:
            raise StataError(198, "nuqgrid() takes pairs of nu and q, and not together with nugrid() or qgrid()")
        lists = [("alpha", grid.get("alpha")), ("k", grid.get("k")), ("nuq", list(zip(pairs[0::2], pairs[1::2]))), ("num_trees", grid.get("num_trees"))]
        lists = [(name, values) for name, values in lists if values is not None]
        points = []
        for values in itertools.product(*(v for _, v in lists)):
            point = {}
            for (name, _), value in zip(lists, values):
                if name == "nuq":
                    point["nu"], point["q"] = value
                else:
                    point[name] = value
            points.append(point)
        grid = points
    names = list(grid[0]) if isinstance(grid, list) else list(grid)
    for python in names:
        options.pop(python, None)  # the grid has the values of this option
    classification = fitted.model.classification
    loss = mine.get("loss", "misclassification" if classification else "rmse")
    if loss not in (("misclassification", "brier", "log") if classification else ("rmse",)):
        raise StataError(198, "loss() must be misclassification, brier or log for a classification, and rmse for a regression")
    X, y, kind = _training_data(fitted, touse, options)
    arguments = {}
    if "foldvar" in mine:
        _need([mine["foldvar"]])
        folds = _numeric(mine["foldvar"], touse)
        if any(v != v or v != int(v) or v < 1 for v in folds):
            raise StataError(198, f"foldvar(): {mine['foldvar']} must hold the fold of every observation, 1, 2, ...")
        arguments["folds"] = [int(v) for v in folds]
        arguments["num_folds"] = mine.get("folds", max(arguments["folds"]))
    elif "folds" in mine:
        arguments["num_folds"] = mine["folds"]
    stub = mine.get("generate")
    report, finish = _progress(_log(mine))
    try:
        result = _bm().cross_validate(X, y, grid, num_threads=_threads(mine), progress=report, **kind, **arguments, **options)
    finally:
        finish()
    predictions = np.asarray(result.predictions, dtype=np.float64)
    # the loss of the out-of-fold predictions of every point of the grid, by the engine (R's bits)
    if classification:
        actual = (y == fitted.classes[1]).astype(np.float64)
        key = {"misclassification": "misclassification_error", "brier": "brier_score", "log": "log_loss"}[loss]
        losses = [float(_bm().classification_errors(actual, predictions[:, j])[key]) for j in range(predictions.shape[1])]
    else:
        losses = [float(_bm().regression_errors(y, predictions[:, j])["rmse"]) for j in range(predictions.shape[1])]
    stata_name = {python: stata[: -len("grid")] for stata, python in grids.items()}
    grid_names = names
    names = [stata_name[python] for python in grid_names]
    rows = [[float(point[python]) for python in grid_names] + [losses[j]] for j, point in enumerate(result.points)]
    best = min(range(len(losses)), key=lambda j: (losses[j], j))
    _matrix(_get("bm_m_cv"), rows, [f"point{j + 1}" for j in range(len(rows))], names + [loss])
    _set("bm_loss", loss)
    _set("bm_best", best + 1)
    _set("bm_best_loss", losses[best])
    _set("bm_num_points", len(rows))
    _set("bm_num_folds", arguments.get("num_folds", inspect.signature(_bm().cross_validate).parameters["num_folds"].default))
    _set("bm_best_options", " ".join(f"{stata_name[python]}({_g(result.points[best][python])})" for python in grid_names))
    if stub:
        new = [f"{stub}{j + 1}" for j in range(len(rows))]
        have = set(_variables())
        for name in new:
            if name in have:
                raise StataError(110, f"variable {name} already defined")
        for j, name in enumerate(new):
            sfi.Data.addVarDouble(name)
            sfi.Data.store(name, None, predictions[:, j].tolist(), touse)
    _say(f"Cross-validation: {len(rows)} point{'s' if len(rows) != 1 else ''} of the grid, loss: {loss}")
    for j, point in enumerate(result.points):
        settings = " ".join(f"{stata_name[python]}({_g(point[python])})" for python in grid_names) or "(the options of the model)"
        _say(f"  {j + 1:3d}  {settings:<40s} {losses[j]:.7g}{'  <- smallest' if j == best and len(rows) > 1 else ''}")


def rmse():
    """bartmachine_rmse [if] [in] [, treecounts(numlist) replicates(#) insample holdoutshare(#) options]"""
    fitted = _model()
    own = {"treecounts": "ints", "replicates": "int", "insample": "flag", "holdoutshare": "real", **COMMON_OPTIONS}
    mine, given = read_options(_get("bm_options"), own)
    if fitted.model.classification:
        raise StataError(198, "the RMSE by number of trees is for regressions; the model is a classification")
    if "num_trees" in given:
        raise StataError(198, "the numbers of trees are given in treecounts(), not in trees()")
    options = _refit_options(fitted, given)
    options.pop("num_trees", None)
    X, y, _ = _training_data(fitted, _get("bm_touse"), options)
    arguments = {}
    for stata, python in (("replicates", "num_replicates"), ("holdoutshare", "holdout_share")):
        if stata in mine:
            arguments[python] = mine[stata]
    positional = (mine["treecounts"],) if "treecounts" in mine else ()
    report, finish = _progress(_log(mine))
    try:
        result = _bm().rmse_by_num_trees(
            X, y, *positional, in_sample="insample" in mine, num_threads=_threads(mine), progress=report, **arguments, **options
        )
    finally:
        finish()
    fitted.results["rmse"] = result
    rmses = result.rmses.tolist()
    _matrix(_get("bm_m_rmse"), rmses, [f"replicate{j + 1}" for j in range(len(rmses))], [f"trees{m}" for m in result.tree_counts])
    _set("bm_treecounts", " ".join(str(m) for m in result.tree_counts))
    _set("bm_insample", result.in_sample)


def pd():
    """bartmachine_pd feature [if] [in] [, values(numlist) level(#) threads(#)]"""
    import numpy as np

    bm = _bm()
    fitted = _model()
    model = fitted.model
    mine, _ = read_options(_get("bm_options"), {"values": "reals", "level": "real", "threads": "int"}, engine=False)
    feature = _get("bm_feature")
    touse = _get("bm_touse")
    features = list(model.features)
    if len(feature.split()) != 1:
        raise StataError(198, f"give one feature of the model: they are {' '.join(features)}")
    if feature not in features:
        raise StataError(198, f"{feature} is not a feature of the model: they are {' '.join(features)}")
    percent = _level(mine)
    conf_level = percent / 100.0
    X, incomplete, _ = _predictors(fitted.indepvars, fitted.factorvars, touse)
    rows = len(next(iter(X.values())))
    if incomplete and not fitted.use_missing:
        keep = [i for i in range(rows) if i not in set(incomplete)]
        X = _rows(X, keep)
        rows = len(keep)
    if not rows:
        raise StataError(2000, "no observations")
    if "values" in mine:
        values = mine["values"]
    elif feature in fitted.indepvars and feature not in fitted.factorvars:
        # as R's pd_plot(): the quantiles 5%, 10%, 20%, ..., 90%, 95% of the variable (R's quantile(), type 7, which is numpy's default)
        column = X[feature][~np.isnan(X[feature])]
        if not len(column):
            raise StataError(2000, f"{feature} has no values in these observations")
        values = np.unique(np.quantile(column, bm.plots.PD_QUANTILES)).tolist()
    else:
        values = [0.0, 1.0]  # an indicator of a level of a factor, or of a missing value
    threads = _threads(mine)
    figure = bm.plots.partial_dependence(model, X, feature, values, conf_level=conf_level, num_threads=threads)
    fitted.results["pd"] = figure
    numbers = pd_numbers(figure.description)
    _matrix(_get("bm_m_pd"), [list(row) for row in zip(*numbers.values())], [f"v{j + 1}" for j in range(len(values))], list(numbers))
    _set("bm_feature_out", feature)
    _set("bm_num_values", len(values))
    _set("bm_level", _g(percent))


def pd_numbers(description):
    """The numbers of the figure of a partial dependence, which the engine computed: the values, the mean and the ends of the interval."""
    out = {}
    for layer in description[0]["panels"][0]["layers"]:
        if layer["type"] == "ribbon":
            out["value"], out["lower"], out["upper"] = layer["x"], layer["y"], layer["y_end"]
        elif layer["type"] == "points":
            out["mean"] = layer["y"]
    if set(out) != {"value", "mean", "lower", "upper"} or len({len(v) for v in out.values()}) != 1:
        raise StataError(198, "the figure of the partial dependence is not as this version expects: update bartmachine for Stata")
    return {name: out[name] for name in ("value", "mean", "lower", "upper")}


# ---- Files


def _json_path(path):
    return path + ".json"


def _model_path(path):
    return path if os.path.splitext(path)[1] else path + ".bart"


def save():
    """bartmachine_save using filename [, replace]"""
    fitted = _model(any_kind=True)
    mine, _ = read_options(_get("bm_options"), {"replace": "flag"}, engine=False)
    path = _model_path(_get("bm_file"))
    if os.path.exists(path) and "replace" not in mine:
        raise StataError(602, f"file {path} already exists: give the option replace")
    fitted.model.save(path)
    # The model file is the engine's and is read by its packages for every language. It holds neither the classes nor which Stata variable
    # was what, so these are written beside it.
    beside = {
        "format": 1,
        "written_by": f"bartmachine for Stata {VERSION}",
        "kind": fitted.kind,
        "classification": fitted.kind in ("classification", "multiclass"),
        "classes": None if fitted.classes is None else list(fitted.classes),
        "depvar": fitted.depvar,
        "indepvars": fitted.indepvars,
        "factorvars": fitted.factorvars,
        "secondvar": fitted.second,
        "options": fitted.options,
        "num_rows": fitted.num_rows,
    }
    with open(_json_path(path), "w", encoding="utf-8") as f:
        json.dump(beside, f, indent=1)
        f.write("\n")
    _set("bm_file_out", path)
    _say(f"model saved in {path}, with the classes and the roles of the variables in {_json_path(path)}")


def use():
    """bartmachine_use using filename [, name(name) classes(# #) depvar(varname)]"""
    bm = _bm()
    mine, _ = read_options(_get("bm_options"), {"name": "word", "classes": "reals", "depvar": "word"}, engine=False)
    name = _model_name(mine)
    path = _model_path(_get("bm_file"))
    if not os.path.exists(path):
        raise StataError(601, f"file {path} not found")
    beside = {}
    if os.path.exists(_json_path(path)):
        with open(_json_path(path), encoding="utf-8") as f:
            beside = json.load(f)
    classes = mine.get("classes", beside.get("classes"))
    if classes is not None and (len(classes) != 2 or classes[0] == classes[1]):
        raise StataError(198, "option classes() takes the two values of the response, that whose probability is predicted last")
    try:
        model = bm.load(path)
    except Exception as error:
        raise StataError(610, f"{path} is not a model of bartMachine: {error}") from None
    if not isinstance(model, bm.BartMachine):
        columns = model.columns
        fitted = Fitted(model, mine.get("depvar", beside.get("depvar", "")), list(columns),
                        [column for column, levels in columns.items() if levels is not None],
                        None, beside.get("options") or {"use_missing_data": getattr(model, "use_missing_data", False)}, beside.get("num_rows"),
                        beside.get("secondvar", ""))
        _MODELS[name] = fitted
        if fitted.kind == "multiclass":
            _set("bm_kind", "multiclass")
            _model_results(name, fitted)
        else:
            _wrapper_results(name, fitted)
        return
    _set("bm_kind", "")
    if classes is not None and not model.classification:
        if "classes" in mine:
            raise StataError(198, "option classes() is for classifications; the model is a regression")
        classes = None
    if classes is not None:
        model = bm.from_bytes(model.to_bytes(), [float(classes[0]), float(classes[1])])
    columns = model.columns
    options = beside.get("options")
    if options is None:
        # A model of another language: the file does not say whether it was built with use_missing_data. Ask the model, with one row of
        # missing values, since predict leaves out the observations that a model cannot take.
        try:
            model.predict({column: [None] if levels is not None else [float("nan")] for column, levels in columns.items()}, num_threads=1)
            options = {"use_missing_data": True}
        except ValueError:
            options = {}
    fitted = Fitted(
        model,
        mine.get("depvar", beside.get("depvar", "")),
        list(columns),  # the model file has the names of the columns and which are factors
        [column for column, levels in columns.items() if levels is not None],
        classes,
        options,
        beside.get("num_rows"),  # None: not known, e(N) is then missing
    )
    _MODELS[name] = fitted
    _model_results(name, fitted)
    if model.classification and classes is None:
        _say("note: the file has no classes (it was not saved by Stata): predict gives probabilities of the second class; for the option")
        _say("      class of predict, and for the commands that fit again, give classes(# #)")


def draws():
    """bartmachine_draws using filename [, sigsq | splits  replace]: the posterior draws as a CSV file"""
    fitted = _model()
    model = fitted.model
    mine, _ = read_options(_get("bm_options"), {"sigsq": "flag", "splits": "flag", "replace": "flag"}, engine=False)
    if "sigsq" in mine and "splits" in mine:
        raise StataError(198, "only one of sigsq and splits is allowed")
    path = _get("bm_file")
    if not os.path.splitext(path)[1]:
        path += ".csv"
    if os.path.exists(path) and "replace" not in mine:
        raise StataError(602, f"file {path} already exists: give the option replace")
    if "splits" in mine:
        header = stripe_names(model.features)
        rows = model.split_counts().tolist()
    else:
        if model.classification:
            raise StataError(198, "a classification has no sigma^2: give the option splits for the numbers of splits")
        header = ["sigsq"]
        rows = [[v] for v in model.sigsqs.tolist()]
    with open(path, "w", encoding="utf-8", newline="\n") as f:
        f.write(",".join(["draw"] + header) + "\n")
        for j, row in enumerate(rows):
            f.write(",".join([str(j + 1)] + [_text(v) if v == v else "" for v in row]) + "\n")
    _set("bm_file_out", path)
    _set("bm_num_draws", len(rows))
    _say(f"{len(rows)} draws written to {path}: read them with import delimited")


def drop():
    """bartmachine_drop [name ... | _all]: frees models"""
    names = _get("bm_names").split()
    if not names:
        names = [_get("bm_model")] if _get("bm_model") else []
    if names == ["_all"]:
        names = list(_MODELS)
    for name in names:
        if name not in _MODELS:
            raise StataError(111, f"model {name} not found")
    for name in names:
        del _MODELS[name]
    _set("bm_dropped", " ".join(names))


# ---- Graphs: from the description of a figure (bindings/plot/README.md of the repository) to Stata's graph commands


def _rgb(color, alpha=1.0):
    """"#RRGGBB" -> Stata's "R G B", with %opacity if it is not opaque."""
    if not re.fullmatch(r"#[0-9A-Fa-f]{6}", color or ""):
        raise ValueError(f"not a color: {color!r}")
    text = " ".join(str(int(color[i : i + 2], 16)) for i in (1, 3, 5))
    if alpha is not None and alpha < 1:
        text += f"%{int(round(100 * max(alpha, 0.0)))}"
    return f'"{text}"'


def _g(value):
    """A number in a graph command."""
    value = float(value)
    if value == int(value) and abs(value) < 1e15:
        return str(int(value))
    return repr(value)


def _clean(text):
    # Texts go into Stata commands between double quotes and through a local macro: a double quote would end the text, and ` and $ would be
    # taken for macros. They are replaced; that changes such a text, which is rare in the names of variables and levels.
    return str(text).replace('"', "'").replace("`", "'").replace("$", "")


def _quoted(text):
    """A text of several lines as Stata takes it: "line 1" "line 2"."""
    return " ".join(f'"{_clean(line)}"' for line in str(text).split("\n"))


def _line_width(mm):
    return "thin" if mm <= 0.3 else "medium" if mm <= 0.6 else "medthick" if mm <= 1.0 else "thick"


def _mark_size(mm):
    return "vsmall" if mm <= 1.0 else "small" if mm <= 1.6 else "medsmall" if mm <= 2.5 else "medium"


_SYMBOLS = {"circle": "O", "open_circle": "Oh", "cross": "X", "star": "+"}


def _finite(values):
    return [v for v in values if v is not None and math.isfinite(v)]


def _panel_command(panel, data, prefix, name, nodraw):
    """One `twoway` command for a panel; its variables are added to data."""
    layers = panel["layers"]

    def column(suffix, values):
        variable = f"{prefix}_{suffix}"
        if variable in data:
            raise ValueError(f"two columns {variable}")
        data[variable] = [None if (v is None or not math.isfinite(v)) else float(v) for v in values]
        return variable

    # the range of the data, for lines across the panel and segments to its edge
    xs, ys = [], []
    for layer in layers:
        kind = layer["type"]
        if kind in ("points", "line", "ribbon", "errorbars", "segments", "bars"):
            half = layer["bar_width"] / 2 if kind == "bars" else 0.0
            xs += [v - half for v in _finite(layer["x"])] + [v + half for v in _finite(layer["x"])] + _finite(layer["x_end"] if kind == "segments" else [])
            ys += _finite(layer["y"]) + (_finite(layer["y_end"]) if kind in ("ribbon", "errorbars", "segments") else [])
            if kind == "bars":
                ys.append(0.0)
        elif kind == "hlines":
            ys += _finite(layer["y"])
        elif kind == "vlines":
            xs += _finite(layer["x"])
    x_low, x_high = panel["x_limits"]
    y_low, y_high = panel["y_limits"]
    categories = panel["categories"]
    if categories:
        x_low, x_high = 0.4, len(categories) + 0.6
    x_from = x_low if x_low is not None else min(xs, default=0.0)
    x_to = x_high if x_high is not None else max(xs, default=1.0)
    if x_to <= x_from:
        x_to = x_from + 1.0
    y_top = y_high if y_high is not None else max(ys, default=1.0)

    plots, options, merged = [], [], set()
    for number, layer in enumerate(layers, 1):
        kind, tag = layer["type"], f"l{number}"
        color = layer["color"]
        pattern = "dash" if layer["dashed"] else "solid"
        width = _line_width(layer["size"])
        if kind == "points":
            ok = [i for i, (a, b) in enumerate(zip(layer["x"], layer["y"])) if a is not None and b is not None and math.isfinite(a) and math.isfinite(b)]
            colors = layer["colors"] or [color] * len(layer["x"])
            shapes = layer["shapes"] or [layer["shape"]] * len(layer["x"])
            groups = {}
            for i in ok:
                groups.setdefault((colors[i], shapes[i]), []).append(i)
            for g, ((group_color, shape), members) in enumerate(groups.items(), 1):
                if shape not in _SYMBOLS:
                    raise ValueError(f"this version does not know the shape {shape!r}: update bartmachine for Stata")
                suffix = f"{tag}g{g}" if len(groups) > 1 else tag
                x = column(suffix + "_x", [layer["x"][i] for i in members])
                y = column(suffix + "_y", [layer["y"][i] for i in members])
                plots.append(
                    f"(scatter {y} {x}, msymbol({_SYMBOLS[shape]}) mcolor({_rgb(group_color, layer['alpha'])}) msize({_mark_size(layer['size'])}))"
                )
        elif kind == "line":
            # Lines of the same look that follow one another (one per tree in the convergence plots) are one plot, with a missing value between
            # them, at which cmissing(n) breaks the line: a twoway command of hundreds of plots would be slow, and may be too long
            look = (color, layer["alpha"], pattern, width)
            if number in merged:
                continue
            xs_line, ys_line = list(layer["x"]), list(layer["y"])
            for later in range(number + 1, len(layers) + 1):
                other = layers[later - 1]
                if other["type"] != "line" or (other["color"], other["alpha"], "dash" if other["dashed"] else "solid", _line_width(other["size"])) != look:
                    break
                merged.add(later)
                xs_line += [None] + list(other["x"])
                ys_line += [None] + list(other["y"])
            x, y = column(tag + "_x", xs_line), column(tag + "_y", ys_line)
            plots.append(f"(line {y} {x}, lcolor({_rgb(color, layer['alpha'])}) lpattern({pattern}) lwidth({width}) cmissing(n))")
        elif kind == "hlines":
            values = _finite(layer["y"])
            if values:
                options.append(f"yline({' '.join(_g(v) for v in values)}, lcolor({_rgb(color)}) lpattern({pattern}) lwidth({width}))")
        elif kind == "vlines":
            values = _finite(layer["x"])
            if values:
                options.append(f"xline({' '.join(_g(v) for v in values)}, lcolor({_rgb(color)}) lpattern({pattern}) lwidth({width}))")
        elif kind == "abline":
            plots.append(
                f"(function y = ({_g(layer['intercept'])}) + ({_g(layer['slope'])})*x, range({_g(x_from)} {_g(x_to)}) "
                f"lcolor({_rgb(color)}) lpattern({pattern}) lwidth({width}))"
            )
        elif kind == "segments":
            # an end that is not finite goes to the edge of the panel: here to the largest y of the panel
            ends = [y_top if (v is None or not math.isfinite(v)) else v for v in layer["y_end"]]
            y, x = column(tag + "_y", layer["y"]), column(tag + "_x", layer["x"])
            y2, x2 = column(tag + "_y2", ends), column(tag + "_x2", layer["x_end"])
            plots.append(f"(pcspike {y} {x} {y2} {x2}, lcolor({_rgb(color)}) lwidth({width}))")
        elif kind == "bars":
            x, y = column(tag + "_x", layer["x"]), column(tag + "_y", layer["y"])
            edge = _rgb(color) if layer["outline"] else _rgb(layer["fill"])
            plots.append(f"(bar {y} {x}, barwidth({_g(layer['bar_width'])}) fcolor({_rgb(layer['fill'])}) lcolor({edge}) lwidth({width}))")
        elif kind == "errorbars":
            y, y2, x = column(tag + "_y", layer["y"]), column(tag + "_y2", layer["y_end"]), column(tag + "_x", layer["x"])
            plots.append(f"(rcap {y} {y2} {x}, lcolor({_rgb(color)}) lwidth({width}))")
        elif kind == "ribbon":
            y, y2, x = column(tag + "_y", layer["y"]), column(tag + "_y2", layer["y_end"]), column(tag + "_x", layer["x"])
            plots.append(f"(rarea {y} {y2} {x}, fcolor({_rgb(layer['fill'], layer['alpha'])}) lwidth(none))")
        else:
            raise ValueError(f"this version does not know the layer {kind!r}: update bartmachine for Stata")

    legend = panel["legend"]
    if legend and legend["entries"]:
        # Each key of the legend is a plot of its own without points (a variable of missing values), so that the keys are those of the figure
        # whatever the layers are
        empty = column("na", [])
        order = []
        for entry in legend["entries"]:
            symbol = _SYMBOLS.get(entry["shape"], "O")
            if legend["lines"]:
                plots.append(f"(connected {empty} {empty}, msymbol({symbol}) mcolor({_rgb(entry['color'])}) lcolor({_rgb(entry['color'])}))")
            else:
                plots.append(f"(scatter {empty} {empty}, msymbol({symbol}) mcolor({_rgb(entry['color'])}))")
            order.append(f'{len(plots)} "{_clean(entry["label"]).replace(chr(10), " ")}"')
        title = f" title({_quoted(legend['title'])}, size(small))" if legend["title"] else ""
        options.append(f"legend(order({' '.join(order)}){title} position(3) cols(1))")
    else:
        options.append("legend(off)")
    if not plots:
        # only lines across the panel: twoway needs a plot
        empty = column("none", [])
        plots.append(f"(scatter {empty} {empty})")

    if panel["title"]:
        options.append(f"title({_quoted(panel['title'])}, position(11) size(medsmall))")
    if panel["subtitle"]:
        options.append(f"subtitle({_quoted(panel['subtitle'])}, position(11) size(small))")
    options.append(f"xtitle({_quoted(panel['x_label'])})")
    options.append(f"ytitle({_quoted(panel['y_label'])})")
    if categories:
        labels = " ".join(f'{i} "{_clean(label).replace(chr(10), " ")}"' for i, label in enumerate(categories, 1))
        options.append(f"xlabel({labels}, angle(90))")
        options.append(f"xscale(range(0.4 {_g(len(categories) + 0.6)}))")
    else:
        scale = _scale(x_low, x_high)
        if scale:
            options.append(f"xscale(range({scale}))")
    scale = _scale(y_low, y_high)
    if scale:
        options.append(f"yscale(range({scale}))")
    if panel["theme"] == "gray":
        options.append('plotregion(fcolor("235 235 235"))')
    options.append("graphregion(fcolor(white))")
    options.append(f"name({name}, replace)")
    if nodraw:
        options.append("nodraw")
    return f"twoway {' '.join(plots)}, {' '.join(options)}"


def _scale(low, high):
    """The limits of an axis, with the 5% that ggplot2 leaves on either side. Stata's range() only widens an axis; it never cuts data off."""
    if low is not None and high is not None:
        pad = 0.05 * (high - low)
        return f"{_g(low - pad)} {_g(high + pad)}"
    if low is not None or high is not None:
        return _g(low if low is not None else high)
    return ""


def graph_commands(description, name="bartmachine", columns=1):
    """From the description of a figure, `bartmachine.Figure.description`, to what draws it in Stata: (data, commands).

    data: new variables, name -> values (None: missing), all of the same length. commands: one `twoway` per panel, named `name`, and for several
    panels a `graph combine` of them (then they are called `name_1`, `name_2`, ... and are not drawn by themselves). columns: how many parts
    of the figure are side by side."""
    if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]{0,27}", name):
        raise StataError(198, f"{name} is not a valid name for a graph (at most 28 characters)")
    panels = [panel for part in description for panel in part["panels"]]
    if not panels:
        raise ValueError("the figure has no panels")
    stacked = any(len(part["panels"]) > 1 for part in description)
    data, commands, names = {}, [], []
    for i, panel in enumerate(panels, 1):
        graph_name = f"{name}_{i}" if len(panels) > 1 else name
        commands.append(_panel_command(panel, data, f"p{i}", graph_name, nodraw=len(panels) > 1))
        names.append(graph_name)
    if len(panels) > 1:
        cols = 1 if stacked else max(1, min(columns, len(panels)))
        commands.append(f"graph combine {' '.join(names)}, cols({cols}) graphregion(fcolor(white)) name({name}, replace)")
    length = max((len(v) for v in data.values()), default=0)
    length = max(length, 1)
    for variable, values in data.items():
        values.extend([None] * (length - len(values)))
    return data, commands


GRAPH_KINDS = ("convergence", "errors", "yvsyhat", "sigsq", "pd", "importance", "interactions", "rmse", "permtest", "select")
_CONVERGENCE_PLOTS = {"sigsqs": "sigsqs", "mhacceptance": "mh_acceptance", "numnodes": "num_nodes", "treedepths": "tree_depths"}


def _figure(kind, fitted, mine, touse):
    bm = _bm()
    model = fitted.model
    threads = _threads(mine)

    def allowed(*names):
        for name in mine:
            if name not in names + ("name", "threads"):
                raise StataError(198, f"option {name} is not allowed with the graph {kind}")

    def data():
        import numpy as np

        if not fitted.depvar:
            raise StataError(198, "the model was loaded from a file without its response: give bartmachine_use the option depvar()")
        _need([fitted.depvar])
        X, incomplete, _ = _predictors(fitted.indepvars, fitted.factorvars, touse)
        y = _numeric(fitted.depvar, touse)
        # observations that the model cannot predict, or without a response, are left out of the graph
        out = set(i for i, v in enumerate(y) if v != v)
        if not fitted.use_missing:
            out.update(incomplete)
        keep = [i for i in range(len(y)) if i not in out]
        if not keep:
            raise StataError(2000, "no observations")
        return _rows(X, keep), np.array(y, dtype=np.float64)[keep]

    def last(what, command):
        if what not in fitted.results:
            raise StataError(198, f"run {command} first: this graph shows its last result")
        return fitted.results[what]

    if kind == "convergence":
        allowed("plots")
        plots = [_CONVERGENCE_PLOTS.get(p) for p in mine.get("plots", list(_CONVERGENCE_PLOTS))]
        if None in plots:
            raise StataError(198, f"option plots() takes any of {' '.join(_CONVERGENCE_PLOTS)}")
        if model.classification and "plots" not in mine:
            plots.remove("sigsqs")
        if not model.num_iterations:
            raise StataError(198, "a model that was loaded from a file has no record of its sampler: fit it again for this graph")
        return bm.plots.convergence_diagnostics(model, plots)
    if kind == "errors":
        allowed("against")
        X, y = data()
        return bm.plots.error_assumptions(model, X, y, against=mine.get("against", "fitted"), num_threads=threads)
    if kind == "yvsyhat":
        allowed("intervals", "level", "outofsample")
        intervals = mine.get("intervals", "none")
        if intervals not in ("none", "credible", "prediction"):
            raise StataError(198, "option intervals() takes none, credible or prediction")
        X, y = data()
        return bm.plots.y_vs_yhat(
            model, X, y, intervals=None if intervals == "none" else intervals, conf_level=_level(mine) / 100.0, in_sample="outofsample" not in mine,
            num_threads=threads,
        )
    if kind == "sigsq":
        allowed("level", "sigma")
        return bm.plots.sigsqs_histogram(model, conf_level=_level(mine) / 100.0, sigma="sigma" in mine)
    if kind == "pd":
        allowed()
        return last("pd", "bartmachine_pd")
    if kind == "importance":
        allowed("numplot")
        return last("importance", "bartmachine_importance, replicates(#)").figure(mine.get("numplot"))
    if kind == "interactions":
        allowed("numplot")
        result = last("interactions", "bartmachine_interactions, replicates(#)")
        return result.figure(mine["numplot"]) if "numplot" in mine else result.figure()
    if kind == "rmse":
        allowed()
        return last("rmse", "bartmachine_rmse").figure()
    if kind == "permtest":
        allowed()
        return last("permtest", "bartmachine_permtest").figure()
    if kind == "select":
        allowed("numplot")
        return last("select", "bartmachine_select").figure(mine.get("numplot"))
    raise StataError(198, f"there is no graph {kind}: they are {' '.join(GRAPH_KINDS)}")


def graph():
    """bartmachine_graph kind [if] [in] [, options]: computes the figure. The ado file then empties the dataset (under preserve) and calls
    graph_data(), which fills it with the numbers of the figure and gives the commands that draw it."""
    fitted = _model()
    kind = _get("bm_kind").lower()
    own = {
        "name": "word", "threads": "int", "level": "real", "intervals": "word", "against": "word", "sigma": "flag", "plots": "words",
        "numplot": "int", "outofsample": "flag",
    }
    mine, _ = read_options(_get("bm_options"), own, engine=False)
    if len(kind.split()) != 1:
        raise StataError(198, f"give one kind of graph: {' '.join(GRAPH_KINDS)}")
    _PENDING.clear()
    try:
        figure = _figure(kind, fitted, mine, _get("bm_touse"))
    except ValueError as error:
        raise StataError(198, str(error)) from None
    # how many parts are side by side is not in the description of a figure
    columns = getattr(figure, "columns", None) or getattr(figure, "_columns", 1)
    data, commands = graph_commands(figure.description, mine.get("name", "bartmachine"), columns)
    _PENDING.update(data=data, commands=commands)
    _set("bm_num_commands", len(commands))


def graph_data():
    """Fills the empty dataset with the numbers of the figure and puts the commands that draw it into bm_cmd1, bm_cmd2, ..."""
    if not _PENDING:
        raise StataError(198, "there is no graph to draw (a bug: please report it)")
    data, commands = _PENDING["data"], _PENDING["commands"]
    if sfi.Data.getVarCount() or sfi.Data.getObsTotal():
        raise StataError(4, "the dataset is not empty (a bug: please report it)")
    missing = sfi.Missing.getValue()
    length = len(next(iter(data.values())))
    sfi.Data.setObsTotal(length)
    for variable, values in data.items():
        sfi.Data.addVarDouble(variable)
        sfi.Data.store(variable, None, [missing if v is None else v for v in values], None)
    for i, command in enumerate(commands, 1):
        _set("bm_cmd" + str(i), command)
    _PENDING.clear()


# ---- What the ado files call

def errors():
    """bartmachine_errors depvar prediction [if] [in] [, classification positive(#) probrule(#)]: the errors of predictions, as R computes them"""
    import numpy as np

    mine, _ = read_options(_get("bm_options"), {"classification": "flag", "positive": "real", "probrule": "real"}, engine=False)
    names = _get("bm_varlist").split()
    if len(names) != 2:
        raise StataError(198, "give two variables: the outcome and its prediction (or, with classification, the probability)")
    if "classification" not in mine and ("positive" in mine or "probrule" in mine):
        raise StataError(198, "positive() and probrule() are for classification")
    if not 0 <= mine.get("probrule", 0.5) <= 1:
        raise StataError(198, "probrule() must be between 0 and 1")
    _need(names)
    touse = _get("bm_touse")
    y, prediction = (np.array(_numeric(name, touse)) for name in names)
    keep = ~(np.isnan(y) | np.isnan(prediction))
    y, prediction = y[keep], prediction[keep]
    if not len(y):
        raise StataError(2000, "no observations")
    _set("bm_n", len(y))
    if "classification" not in mine:
        result = _bm().regression_errors(y, prediction)
        _set("bm_L1_err", result["L1_err"])
        _set("bm_L2_err", result["L2_err"])
        _set("bm_rmse", result["rmse"])
        _set("bm_PseudoRsq", result["PseudoRsq"])
        _set("bm_classification", 0)
        _say(f"Errors of {names[1]} for {names[0]} ({len(y)} observations), as R's:")
        _say(f"  L1_err = {result['L1_err']:.7g}   L2_err = {result['L2_err']:.7g}   rmse = {result['rmse']:.7g}   PseudoRsq = {result['PseudoRsq']:.7g}")
        return
    positive = mine.get("positive", 1.0)
    rule = mine.get("probrule", 0.5)
    # the class of the probabilities (R's first level) is 1, the others 0; it is predicted where its probability is above probrule (prob_rule_class)
    result = _bm().classification_errors(y == positive, prediction, prob_rule=rule)
    counts = result["counts"].tolist()
    _matrix(_get("bm_m_counts"), [[float(v) for v in row] for row in counts], ["positive", "other"], ["positive", "other"])
    _set("bm_misclassification_error", result["misclassification_error"])
    _set("bm_brier_score", result["brier_score"])
    _set("bm_log_loss", result["log_loss"])
    _set("bm_classification", 1)
    _say(f"Errors of the probabilities {names[1]} of {names[0]} == {_g(positive)} ({len(y)} observations), as R's:")
    _say(f"  actual by predicted (that class first): {counts[0][0]} {counts[0][1]} / {counts[1][0]} {counts[1][1]}")
    _say(f"  misclassification_error = {result['misclassification_error']:.7g}   brier_score = {result['brier_score']:.7g}   "
         f"log_loss = {result['log_loss']:.7g}")


def summary():
    """After a fit, bartmachine_use and on replay (bartmachine [, probrule(#)]): R's summary() (print()) of the model, line for line, from the
    engine. probrule() is for a classification of two classes."""
    fitted = _model(any_kind=True)
    model = fitted.model
    rule = float(_get("bm_probrule") or 0.5)
    if not 0 <= rule <= 1:
        raise StataError(198, "probrule() must be between 0 and 1")
    if fitted.kind == "multiclass":
        text = model.summary()
    elif fitted.kind not in ("regression", "classification"):  # a model built on the fits
        text = model.summary_text()
    else:
        labels = []
        if model.classification:
            if fitted.labels is not None:
                labels = list(fitted.labels)
            elif fitted.classes is not None:
                labels = [number_text(fitted.classes[1]), number_text(fitted.classes[0])]
        text = model.summary(labels or None, prob_rule=rule)
    _say("")
    for line in text.rstrip("\n").split("\n"):
        _say(line)


def _install_advice(python, want):
    """The exact commands that install the Python package bartmachine into this Python, or into a virtual environment of it"""
    venv = os.path.join(os.path.expanduser("~"), "bartmachine-venv")
    venv_python = os.path.join(venv, "Scripts", "python.exe") if os.name == "nt" else os.path.join(venv, "bin", "python")
    for line in [
        "         To fix it, install the package into this Python (in a terminal, not in Stata):",
        f'             "{python}" -m pip install "bartmachine=={want}.*"',
        '         If pip refuses because this Python is "externally managed" (the system Python of Debian, Ubuntu, Fedora or Homebrew),',
        "         make a virtual environment, install the package there and give it to Stata:",
        f'             "{python}" -m venv "{venv}"',
        f'             "{venv_python}" -m pip install "bartmachine=={want}.*"',
        "         and in Stata:",
        f'             python set exec "{venv_python}", permanently',
        "         then restart Stata and run bartmachine, setup again. -python search- lists the Pythons that Stata can find.",
    ]:
        _say(line)


def setup():
    """bartmachine, setup: the checks that need Python (bartmachine.ado checked Stata, the Python that Stata uses, and that it starts): the package
    bartmachine imports, its major.minor is this package's, and a tiny fit works. It installs nothing."""
    python = _get("bm_python")
    want = ".".join(VERSION.split("-")[0].split(".")[:2])
    _set("bm_setup_ok", 0)
    _set("bm_setup_version", "")
    try:
        import bartmachine
    except Exception as error:  # noqa: BLE001  (not installed, or its compiled engine does not load in this Python)
        _say(f"  [fail] the Python package bartmachine does not import in this Python: {type(error).__name__}: {error}")
        _install_advice(python, want)
        return
    version = str(getattr(bartmachine, "__version__", ""))
    _set("bm_setup_version", version)
    _say(f"  [ok]   the Python package bartmachine {version} imports")
    if ".".join(version.split(".")[:2]) != want:
        _say(f"  [fail] bartmachine {version} is not of the version this package needs ({want}.x, the engine of bartMachine {want})")
        _install_advice(python, want)
        return
    _say(f"  [ok]   its version goes with this package ({VERSION}: {want}.x)")
    try:
        x = [i / 19 for i in range(20)]
        model = bartmachine.fit({"x": x}, [2 * v for v in x], num_trees=5, num_burn_in=10, num_samples=10, num_chains=1, seed=1, num_threads=1)
        model.predict({"x": [0.5]}, num_threads=1)
    except Exception as error:  # noqa: BLE001
        _say(f"  [fail] a tiny fit does not work: {type(error).__name__}: {error}")
        _say("         Please report it, with the output of -python query-, at https://github.com/kapelner/bartMachine/issues")
        return
    _say("  [ok]   a tiny fit works")
    _say("Everything is in place: bartmachine is ready.")
    _set("bm_setup_ok", 1)


COMMANDS = {
    "fit": fit, "predict": predict, "importance": importance, "interactions": interactions, "select": select, "permtest": permtest, "cv": cv,
    "rmse": rmse, "pd": pd, "save": save, "use": use, "draws": draws, "drop": drop, "graph": graph, "graph_data": graph_data,
    "causal": causal, "survival": survival, "competing_risks": competing_risks, "hurdle": hurdle, "errors": errors, "summary": summary, "setup": setup,
    "linearity": linearity, "convergence": convergence, "nodes": nodes, "weights": weights,
}


def run(command):
    """Runs a command for an ado file and sets its local macro bm_rc: 0, or the return code to exit with after the message was shown."""
    _set("bm_rc", "198")
    # every ado file puts the folder of this file at the front of sys.path: keep one copy
    sys.path[:] = list(dict.fromkeys(sys.path))
    try:
        COMMANDS[command]()
        _set("bm_rc", "0")
    except StataError as error:
        sfi.SFIToolkit.errprintln(str(error))
        _set("bm_rc", str(error.rc))
    except KeyboardInterrupt:
        sfi.SFIToolkit.errprintln("--Break--")
        _set("bm_rc", "1")
    except Exception as error:  # the engine's and the Python package's messages, as they are
        if os.environ.get("BARTMACHINE_STATA_DEBUG"):
            raise
        if type(error).__name__ == "Interrupted":
            sfi.SFIToolkit.errprintln("--Break--")
            _set("bm_rc", "1")
            return
        sfi.SFIToolkit.errprintln(f"bartmachine: {error}")
        _set("bm_rc", "198")
