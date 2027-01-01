"""The crash corpus in Stata's plugin: runs the cases and writes what the plugin makes of them (../README.md has the format). Stata is not involved: the stand-in of
the package's tests, stata/tests/host.py, calls the plugin as the ado files do. Data that no dataset of Stata can hold are refused here, "Stata cannot hold ...".

    python run.py CORPUS_DIR RESULTS_FILE [FIRST_CASE]"""
import hashlib
import math
import os
import re
import sys
import tempfile

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), *[os.pardir] * 4, "stata", "tests"))
import host  # noqa: E402

corpus, results_file, first = sys.argv[1], sys.argv[2], int(sys.argv[3]) if len(sys.argv) > 3 else 0
out = open(results_file, "a", encoding="utf-8", newline="\n")
RESERVED = re.compile(r"_all|_b|byte|_coef|_cons|double|float|if|in|int|long|_n|_N|_pi|_pred|_rc|_skip|str\d+|strL|using|with")


class CannotHold(Exception):
    pass


def say(*fields):
    out.write("\t".join(str(f).replace("\t", " ").replace("\n", " ").replace("\r", " ") for f in fields) + "\n")
    out.flush()  # a crash must not lose what came before it


def read_table(lines, at):
    """The columns from the line after the head, until a line that is none: numbers, or the strings of a factor, "" where it is missing"""
    columns = {}
    while lines[at][0] in ("number", "factor"):
        kind, name, *values = lines[at]
        if kind == "number":
            columns[name] = [float(v) for v in values]
        else:
            k = int(values[0])
            levels = values[1:1 + k]
            if "" in levels:  # said when the data are given to Stata
                columns[name] = CannotHold(f'Stata cannot hold an empty string that is not a missing value, a level of "{name}"')
            else:
                columns[name] = ["" if c == "-1" else levels[int(c)] for c in values[1 + k:]]
        at += 1
    return columns, at


def read(path):
    with open(path, encoding="utf-8", newline="\n") as f:
        return [line.rstrip("\n").split("\t") for line in f]


def cases():
    lines, at = read(os.path.join(corpus, "cases.txt")), 0
    while at < len(lines):
        case = dict(zip(("id", "dataset", "model", "function"), lines[at][1:]), arguments={}, levels=None, constraints=[], event_times=[])
        at += 1
        while lines[at][0] != "end":
            kind, name, *values = lines[at]
            at += 1
            if kind in ("training", "odd"):
                case[kind], at = read_table(lines, at)
            elif kind == "rows":
                case["rows"] = [int(v) for v in [name, *values]]
            elif kind in ("events", "groups"):
                for _ in range(int(values[0])):
                    if kind == "events":
                        case["event_times"].append([float(v) for v in lines[at][1:]])
                    else:
                        case["constraints"].append(lines[at][1:])
                    at += 1
            elif kind == "classes":
                k = int(values[0])
                case["levels"], case["arguments"][name] = values[1:1 + k], [int(v) + 1 for v in values[1 + k:]]  # a variable 1, 2, ... with value labels
            else:
                case["arguments"][name] = values
        at += 1
        yield case


def set_data(columns, labels=None):
    for name, values in columns.items():
        if not re.fullmatch(r"[^\W\d]\w{0,31}", name) or RESERVED.fullmatch(name):
            raise CannotHold(f'Stata cannot hold a variable of the name "{name}"')
        if isinstance(values, CannotHold):
            raise values
        for v in values:
            if not isinstance(v, str) and (math.isinf(v) or v >= host.MISSING):
                raise CannotHold(f'Stata cannot hold the number {v!r} of "{name}"')
    rows = max(len(v) for v in columns.values())
    host.state.reset()
    host.state.set_data({**columns, "touse_": [1.0] * rows}, labels)


def histories(columns, event_times, end_time):
    """An observation per event and one at the end of the follow-up of each row"""
    rows = [(i, t, e) for i, times in enumerate(event_times) for t, e in [*[(t, 1) for t in times], (end_time[i], 0)]]
    long = {name: v if isinstance(v, CannotHold) else [v[i] for i, _, _ in rows] for name, v in columns.items()}
    return {**long, "id_": [i for i, _, _ in rows], "time_": [t for _, t, _ in rows], "event_": [e for _, _, e in rows]}


class Model:
    """A model in the plugin's memory"""

    def __init__(self, name, call, conf_level, **macros):
        self.name, self.level = name, repr(100 * conf_level)  # as R: predictions have the level of the fit
        host._call(call, touse="touse_", m_inclusion="inclusion_", m_results="results_", m_cv_stats="stats_", m_cv_trials="trials_", clevel=self.level, **macros)
        self.num_times = len(host.state.matrices["results_"]["values"][0]) if "results_" in host.state.matrices else 0

    def predict(self, options, count=1):
        """The new variables, each a list"""
        new = [f"new{j}_" for j in range(count)]
        host._call("predict", model=self.name, newvars=" ".join(new), options=options, touse="touse_", clevel=self.level)
        values = [host.state.column(v) for v in new]
        for v in new:
            del host.state.variables[v]
        return values


COMMANDS = {"bart_machine": "fit", "bart_machine_extended": "fit", "bart_machine_multiclass": "fit", "bart_machine_ordinal": "fit", "bart_machine_cv": "fit_cv"}
FLAGS = ("impute", "log_transform", "keep_leaf_y_avg", "change_any_node", "dispersed_starts", "missing_indicators", "nonparametric_errors", "sample_k", "sparse", "use_missing_data", "heteroskedastic")


def conf_level_of(case):
    return float(case["arguments"].get("conf_level", ["0.95"])[0])


def fit(case, X, num_threads, name):
    a = dict(case["arguments"])
    function = case["function"]
    words = [f"name({name})", f"threads({num_threads})", "nolog"]
    columns, labels, roles = dict(X), None, {"depvar": "y_"}
    if case["levels"]:
        labels = {"y_": {k + 1: level for k, level in enumerate(case["levels"])}}
        words.append({"bart_machine": "classification positive(1)", "bart_machine_ordinal": "ordinal"}.get(function, "classification"))
    if case["constraints"]:
        words.append(f"interaction_constraints({', '.join(' '.join(group) for group in case['constraints'])})")
    if function == "bart_machine_recurrent":
        columns = histories(X, case["event_times"], [float(v) for v in a.pop("end_time")])
        roles = {"depvar": "time_", "secondvar": "event_"}
        words.append("id(id_)")
    elif "time" in a:
        roles = {"depvar": "time_", "secondvar": "event_"}
        columns["time_"], columns["event_"] = [[float(v) for v in a.pop(v)] for v in ("time", "event")]
    else:
        columns["y_"] = [float(v) for v in a.pop("y")]
        if "treatment" in a:
            columns["treatment_"] = [float(v) for v in a.pop("treatment")]
            roles["secondvar"] = "treatment_"
    if "nu_cvs" in a:
        words.append(f"nu_q_cvs({a.pop('nu_cvs')[0]} {a.pop('q_cvs')[0]})")
        columns["folds_"] = [float(v) + 1 for v in a.pop("folds_vec")]
        words.append("folds_vec(folds_)")
    for variable in ("exposure", "censored"):
        if variable in a:
            columns[variable + "_"] = [float(v) for v in a.pop(variable)]
            words.append(f"{variable}({variable}_)")
    conf_level = conf_level_of(case)
    if "conf_level" in a:
        words.append(f"level({100 * float(a.pop('conf_level')[0])!r})")
    for off in ("impute", "log_transform"):  # on without an option
        if a.get(off) == ["1"]:
            del a[off]
    for option, values in a.items():
        words.append(("" if values == ["1"] else "no") + option if option in FLAGS else f"{option}({' '.join(values)})")
    set_data(columns, labels)
    factors = " ".join(v for v in X if isinstance(X[v][0], str))
    return Model(name, COMMANDS.get(function) or function.removeprefix("bart_machine_"), conf_level, indepvars=" ".join(X), factorvars=factors, options=" ".join(words), **roles)


def by_row(columns):
    return [v for row in zip(*columns) for v in row]


def predictions(case, m, X):
    function = case["function"]
    if function == "bart_machine_recurrent":
        set_data(histories(X, [case["event_times"][i] for i in case["rows"]], [float(case["arguments"]["end_time"][i]) for i in case["rows"]]))
        expected, ids = m.predict("expected")[0], host.state.column("id_")
        return {"expected_mean": [expected[ids.index(i)] for i in range(len(case["rows"]))]}
    set_data(X)
    if function in ("bart_machine_multiclass", "bart_machine_ordinal"):
        return {"mean" if function == "bart_machine_multiclass" else "class_probs": by_row(m.predict("pr", len(case["levels"])))}
    if function in ("bart_machine_survival", "bart_machine_competing_risks"):
        times = range(1, m.num_times + 1)
        r = {"survival_mean": by_row([m.predict(f"survival({t})")[0] for t in times])}
        if function == "bart_machine_survival":
            lower, upper = zip(*[m.predict(f"survival({t}) credible", 2) for t in times])
            return {**r, "survival_lower": by_row(lower), "survival_upper": by_row(upper)}
        return {**r, "incidence_mean": [v for cause in (1, 2) for v in by_row([m.predict(f"incidence({t}) cause({cause})")[0] for t in times])]}
    if function in ("bart_machine_causal", "bart_machine_bcf"):
        r = {"cate_mean": m.predict("cate")[0]}
        if function == "bart_machine_causal":
            return {**r, "mu_0": m.predict("mu0")[0], "mu_1": m.predict("mu1")[0]}
        return {**r, **dict(zip(("cate_lower", "cate_upper"), m.predict("credible", 2)))}
    at = " exposure(1)" if function == "bart_machine_count" else ""
    r = {"mean": m.predict("mean" + at)[0], **dict(zip(("lower", "upper"), m.predict("credible" + at, 2)))}
    if function in ("bart_machine_count", "bart_machine_hurdle"):
        r.update(zip(("pi_lower", "pi_upper"), m.predict("prediction" + at, 2)))
        if function == "bart_machine_count":
            r["prob_zero"] = m.predict("probzero" + at)[0]
    elif not case["levels"] and "quantile" not in case["arguments"]:
        r.update(zip(("prediction_lower", "prediction_upper"), m.predict("prediction", 2)))
    return r


def attempt(what, action):
    try:
        return action()
    except host.StataError as e:  # an option that the plugin does not know is an argument that this runner does not know
        say(what, "error" if what == "fit" and re.fullmatch(r"option \S+ not allowed", str(e)) else "refused", e)
    except CannotHold as e:  # the plugin's own errors are above; a crash ends the process
        say(what, "refused", e)
    except Exception as e:
        say(what, "error", f"{type(e).__name__}: {e}")
    return None


def saved(m, what, path):
    host._call("save", model=m.name, file=path, options="replace")
    with open(path, "rb") as f:
        say(what, "sha256", hashlib.sha256(f.read()).hexdigest())
    return path


def write_predictions(what, case, m, X):
    for name, values in predictions(case, m, X).items():
        say(what, name, *["NaN" if v is None else repr(v) for v in values])


with tempfile.TemporaryDirectory() as folder:
    path = os.path.join(folder, "m.bart")
    for case in cases():
        if int(case["id"]) < first:
            continue
        say("case", case["id"], case["dataset"], case["model"])
        X = read_table(read(os.path.join(corpus, "data", case["dataset"] + ".txt")), 1)[0]
        m = attempt("fit", lambda: fit(case, X, 2, "fitted"))
        if m is not None:
            say("fit", "ok")
            for what in ("training", "odd"):
                attempt(what, lambda: write_predictions(what, case, m, case[what]))
            if "factor_orders" not in case["arguments"]:  # no language can write a model with them
                if attempt("saved", lambda: saved(m, "saved", path)):
                    loaded = attempt("loaded", lambda: Model("loaded", "use", conf_level_of(case), file=path, options="name(loaded)"))
                    if loaded is not None:
                        attempt("loaded", lambda: write_predictions("loaded", case, loaded, case["training"]))
                attempt("threads", lambda: saved(fit(case, X, 1, "again"), "threads", path))
            if len(X) > 1 and attempt("lacking", lambda: predictions(case, m, dict(list(case["training"].items())[1:]))) is not None:
                say("lacking", "ok")
            if attempt("text", lambda: host._call("summary", model=m.name, probrule="0.5")) is not None:
                say("text", "ok")
            host._call("drop", names="_all")
        say("end")
say("finished")
