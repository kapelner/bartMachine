"""The crash corpus in Python: runs the cases and writes what the package makes of them (README.md has the format). The template for the other languages.

    python run.py CORPUS_DIR RESULTS_FILE [FIRST_CASE]"""
import hashlib
import math
import os
import sys
import tempfile
import warnings

import numpy as np
import pandas as pd

import bartmachine as bm

corpus, results_file, first = sys.argv[1], sys.argv[2], int(sys.argv[3]) if len(sys.argv) > 3 else 0
out = open(results_file, "a", encoding="utf-8", newline="\n")


def say(*fields):
    out.write("\t".join(str(f).replace("\t", " ").replace("\n", " ").replace("\r", " ") for f in fields) + "\n")
    out.flush()  # a crash must not lose what came before it


def read_table(lines, at):
    """The columns from the line after the head, until a line that is none"""
    columns = {}
    while lines[at][0] in ("number", "factor"):
        f = lines[at]
        if f[0] == "number":
            columns[f[1]] = [float(v) for v in f[2:]]  # NaN is a missing value
        else:
            k = int(f[2])
            columns[f[1]] = pd.Categorical.from_codes([int(c) for c in f[3 + k:]], categories=f[3:3 + k])
        at += 1
    return pd.DataFrame(columns), at


def read(path):
    with open(path, encoding="utf-8", newline="\n") as f:
        return [line.rstrip("\n").split("\t") for line in f]


def cases():
    lines, at = read(os.path.join(corpus, "cases.txt")), 0
    while at < len(lines):
        case = dict(zip(("id", "dataset", "model", "function"), lines[at][1:]), arguments={}, classes={})
        at += 1
        while lines[at][0] != "end":
            kind, name, *values = lines[at]
            at += 1
            if kind in ("training", "odd"):
                case[kind], at = read_table(lines, at)
            elif kind == "rows":
                case["rows"] = [int(v) for v in [name, *values]]
            elif kind in ("events", "groups"):
                case["arguments"][name] = [[v if kind == "groups" else float(v) for v in lines[at + i][1:] if v != ""] for i in range(int(values[0]))]
                at += int(values[0])
            elif kind == "classes":
                k = int(values[0])
                case["classes"][name] = values[1:1 + k]
                case["arguments"][name] = [int(v) for v in values[1 + k:]]
            else:
                convert = {"real": float, "integer": int, "flag": lambda v: v == "1", "text": str}[kind.removesuffix("s")]
                case["arguments"][name] = [convert(v) for v in values] if kind.endswith("s") or len(values) > 1 else convert(values[0])
        at += 1
        yield case


def arguments_of(case):
    """The arguments of a case by this package's names, the response and the like among them"""
    a = dict(case["arguments"])
    for name in ("cov_prior_vec", "linear_covariates"):  # a weight, or a name, alone is a vector too
        if name in a and not isinstance(a[name], list):
            a[name] = [a[name]]
    if "nu_cvs" in a:
        a["nu_q_cvs"] = list(zip(a.pop("nu_cvs"), a.pop("q_cvs")))
        a["k_folds"] = 2
    for name, levels in case["classes"].items():
        labels = [levels[c] for c in a[name]]
        if case["function"] == "bart_machine":
            a["positive_class"] = levels[0]  # R predicts the probability of the first level
            a[name] = labels
        elif case["function"] == "bart_machine_ordinal":
            a[name], a["levels"] = labels, levels
        else:
            a[name] = labels
    return a


def fit(case, X, num_threads):
    a, function = arguments_of(case), getattr(bm, case["function"])
    first_arguments = {"bart_machine_causal": ("treatment", "y"), "bart_machine_bcf": ("treatment", "y"), "bart_machine_survival": ("time", "event"),
                       "bart_machine_competing_risks": ("time", "event"), "bart_machine_recurrent": ("event_times", "end_time")}.get(case["function"], ("y",))
    m = function(X, *[a.pop(name) for name in first_arguments], num_threads=num_threads, **a)
    return m.model if case["function"] == "bart_machine_cv" else m


def numbers(v):
    """Row by row"""
    return [float(x) for x in (v.ravel() if hasattr(v, "ravel") else v)]


def predictions(case, m, X):
    function, a = case["function"], case["arguments"]
    if function == "bart_machine" or function == "bart_machine_cv":
        ci = m.calc_credible_intervals(X)
        r = {"mean": m.predict(X), "lower": ci[:, 0], "upper": ci[:, 1]}
        if not m.classification:
            pi = m.calc_prediction_intervals(X)
            r["prediction_lower"], r["prediction_upper"] = pi[:, 0], pi[:, 1]
        return r
    if function == "bart_machine_multiclass":
        return {"mean": m.predict(X)}
    if function == "bart_machine_recurrent":
        r = m.predict(X, [a["event_times"][i] for i in case["rows"]], [a["end_time"][i] for i in case["rows"]])
        return {"expected_mean": r["expected_mean"]}
    if function == "bart_machine_bcf":
        r = m.bcf_effects(X)
    elif function == "bart_machine_count":
        r = m.predict(X, exposure=1.0)
    else:
        r = m.predict(X)
    wanted = {"bart_machine_extended": ("mean", "lower", "upper", "prediction_lower", "prediction_upper"), "bart_machine_ordinal": ("class_probs",),
              "bart_machine_count": ("mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero"), "bart_machine_hurdle": ("mean", "lower", "upper", "pi_lower", "pi_upper"),
              "bart_machine_survival": ("survival_mean", "survival_lower", "survival_upper"), "bart_machine_competing_risks": ("survival_mean", "incidence_mean"),
              "bart_machine_causal": ("cate_mean", "mu_0", "mu_1"), "bart_machine_bcf": ("cate_mean", "cate_lower", "cate_upper")}[function]
    picked = {name: r[name] for name in wanted if name in r}
    if function in ("bart_machine_survival", "bart_machine_competing_risks"):  # times x rows (x events): here row by row
        n = len(X)
        for name, v in picked.items():
            picked[name] = [float(v[t, e * n + i]) for e in range(v.shape[1] // n) for i in range(n) for t in range(v.shape[0])]
    return picked


def analysis(case, m, X, name, values):
    """{result: numbers, a matrix column by column} of an analysis function, on one thread as R's: refits of a classification have a chain per thread"""
    a = arguments_of(case)
    y, seed, one = a.pop("y"), dict(seed=1, num_threads=1), dict(num_threads=1)
    kind = {"positive_class": a.pop("positive_class")} if "positive_class" in a else {}
    fewer = {k: v for k, v in a.items() if k != "num_trees"}
    column = lambda check, names, **more: {**{n: check.table[n] for n in names if n in check.table}, **{n: check.results[n] for n in more if n in check.results}}
    permuted = lambda t: {"fit": [t.fit], "permuted_fits": t.permuted_fits, "p_value": [t.p_value]}
    if name == "get_var_counts_over_chain":
        return {t: m.get_var_counts_over_chain(t) for t in ("splits", "trees")}
    if name == "get_var_props_over_chain":
        return {t: list(m.get_var_props_over_chain(t).values()) for t in ("splits", "trees")}
    if name == "get_sigsqs":
        return {"sigsqs": m.get_sigsqs()}
    if name == "bart_machine_convergence_diagnostics":
        d = m.bart_machine_convergence_diagnostics(X, num_rows=5, **one)
        return {n: d[n] for n in ("rhat", "ess_bulk", "ess_tail", "geweke_z_max", "max_rhat")}
    if name == "check_assumption_homoskedasticity":
        t = m.check_assumption_homoskedasticity(X, num_permutations=3, num_trees=5, plot=False, **seed)
        return {"statistic": t.table["statistic"], "p_value": t.table["p_value"], "residuals": t.residuals}
    if name == "check_assumption_independence":
        t = m.check_assumption_independence(order=list(range(len(X), 0, -1)), num_permutations=9, bart_permutations=3, num_trees=5, **seed)
        return {n: t.table[n] for n in ("statistic", "p_value")}
    if name == "check_assumption_error_normality":
        t = m.check_assumption_error_normality(plot=False)
        return {n: t.table[n] for n in ("statistic", "p_value")}
    if name == "check_calibration":
        return column(m.check_calibration(X, k_folds=2, num_bins=5, plot=False, **seed), ("statistic", "p_value"), folds=1, pit=1, p_hat=1)
    if name == "log_predictive_density":
        return column(m.log_predictive_density(X, k_folds=2, **seed), ("log_density", "se", "mean"), pointwise=1)
    if name == "check_posterior_predictive":
        t = m.check_posterior_predictive(X, statistics=["mean", "variance", "min", "max"], num_draws=20, plot=False, **seed)
        return column(t, ("observed", "mean", "lower", "upper", "p_value"), replicated=1)
    if name == "check_systematic_error_regions":
        t = m.check_systematic_error_regions(X, num_sign_flips=9, k_folds=2, plot=False, **seed)
        return column(t, ("n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"), errors=1)
    if name == "check_extrapolation":
        return column(m.check_extrapolation(X, case["odd"], plot=False, **one), ("dissimilarity", "flagged"), threshold=1)
    if name == "cov_importance_test":
        return permuted(bm.cov_importance_test(X, y, values[0], num_permutations=3, **kind, **a, **one))
    if name == "linearity_test":
        return permuted(bm.linearity_test(X, y, num_permutations=3, **a, **one))
    if name == "k_fold_cv":
        r = bm.k_fold_cv(X, y, k_folds=2, **kind, **a, **one)
        return {"predictions": r.predictions, "folds": r.folds, **r.errors}
    if name == "investigate_var_importance":
        return {"mean": list(bm.investigate_var_importance(X, y, num_replicates=2, num_trees=5, **kind, **fewer, **one).mean.values())}
    if name == "interaction_investigator":
        return {"mean": bm.interaction_investigator(X, y, num_replicates=2, num_trees=5, **kind, **fewer, **one).mean}
    if name == "var_selection_by_permute":
        s = bm.var_selection_by_permute(X, y, num_replicates=2, num_permutations=3, num_trees=5, options=a, **kind, **one)
        return {"inclusion": list(s.inclusion_proportions.values())}
    if name == "rmse_by_num_trees":
        return {"rmses": bm.rmse_by_num_trees(X, y, [2, 5], num_replicates=1, **fewer, **one).rmses}
    if name == "pd_plot":
        return {"averages": m.pd_plot(X, values[0], [float(v) for v in values[1:]], plot=False, **one).averages}
    if name == "get_projection_weights":
        return {"weights": m.get_projection_weights(X, case["training"], **one)}
    if name == "tidy.bartMachine":
        return {n: v for n, v in m.tidy().items() if n != "term"}
    if name == "glance.bartMachine":
        return {n: [v] for n, v in m.glance().items() if n != "pred_type"}
    if name == "bartMachineArr":
        return {"mean": bm.predict_bart_machine_arr(bm.bart_machine_arr(X, y, 2, **kind, **a, **one), case["training"], **one)}
    raise NameError(f"the runner does not know the analysis {name}")


def write_analysis(case, m, X, name, values):
    for result, v in analysis(case, m, X, name, values).items():
        say("fn:" + name, result, *map(text_of, np.ravel(np.asarray(v, dtype=float), order="F")))


def text_of(v):
    return "NaN" if math.isnan(v) else ("Inf" if v > 0 else "-Inf") if math.isinf(v) else repr(float(v))


def attempt(what, action):
    try:
        return action()
    except Exception as e:  # the package's own errors; a crash ends the process
        unknown = isinstance(e, TypeError) and ("there is no option" in str(e) or "unexpected keyword argument" in str(e))  # an argument of the corpus
        internal = unknown or isinstance(e, (AttributeError, IndexError, KeyError, NameError, AssertionError, ZeroDivisionError, UnicodeError))
        say(what, "error" if internal else "refused", f"{type(e).__name__}: {e}" if internal else e)
        return None


def saved(m, what):
    with tempfile.TemporaryDirectory() as folder:
        path = os.path.join(folder, "m.bart")
        m.bart_machine_save(path)
        with open(path, "rb") as f:
            say(what, "sha256", hashlib.sha256(f.read()).hexdigest())
        return bm.bart_machine_load(path)


def write_predictions(what, case, m, X):
    for name, values in predictions(case, m, X).items():
        say(what, name, *map(text_of, numbers(values)))


warnings.simplefilter("ignore")
tables, analyses = {}, {}
for number, *analysis_of_case in read(os.path.join(corpus, "analyses.txt")):
    analyses.setdefault(number, []).append(analysis_of_case)
for case in cases():
    if int(case["id"]) < first:
        continue
    say("case", case["id"], case["dataset"], case["model"])
    if case["dataset"] not in tables:
        tables[case["dataset"]] = read_table(read(os.path.join(corpus, "data", case["dataset"] + ".txt")), 1)[0]
    X = tables[case["dataset"]]
    m = attempt("fit", lambda: fit(case, X, 2))  # of a cross-validation, its model
    if m is not None:
        say("fit", "ok")
        for what in ("training", "odd"):
            attempt(what, lambda: write_predictions(what, case, m, case[what]))
        if "factor_orders" not in case["arguments"]:  # no language can write a model with them
            loaded = attempt("saved", lambda: saved(m, "saved"))
            if loaded is not None:
                attempt("loaded", lambda: write_predictions("loaded", case, loaded, case["training"]))
            again = attempt("threads", lambda: fit(case, X, 1))
            if again is not None:
                attempt("threads", lambda: saved(again, "threads"))
        for name, *values in analyses.get(case["id"], []):
            attempt("fn:" + name, lambda: write_analysis(case, m, X, name, values))
        if X.shape[1] > 1 and attempt("lacking", lambda: predictions(case, m, case["training"].iloc[:, 1:])) is not None:
            say("lacking", "ok")
        if attempt("text", lambda: m.summary()) is not None:
            say("text", "ok")
    say("end")
say("finished")
