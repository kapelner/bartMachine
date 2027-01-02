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


def matrix(macro, *columns):
    """Columns of a matrix that a command returned, by their names, or all of it column by column"""
    m = host.state.matrices[macro + "_"]
    return [None if row[j] >= host.MISSING else row[j] for j, name in enumerate(m["cols"]) if not columns or name in columns for row in m["values"]]


def draws_of(command, path, **macros):
    """What a command writes as a CSV file, without the numbers of the draws, column by column"""
    host._call(command, file=path, **macros)
    rows = [line.split(",")[1:] for line in open(path, encoding="utf-8").read().splitlines()[1:]]
    return [float(v) if v else None for column in zip(*rows) for v in column]


def analysis(case, m, X, name, values, path):
    """{result: numbers, a matrix column by column} of an analysis function, on one thread as R's: refits of a classification have a chain per thread"""
    levels, rows = case["levels"], len(next(v for v in X.values()))
    data = {**X, "y_": [float(v) for v in case["arguments"]["y"]], "order_": list(range(rows, 0, -1))}
    labels = {"y_": {k + 1: level for k, level in enumerate(levels)}} if levels else None
    new = {"check_extrapolation": "odd", "get_projection_weights": "training", "bartMachineArr": "training"}.get(name)
    fitted = rows
    if new:  # new rows are observations of the same dataset
        more = len(next(v for v in case[new].values()))
        data = {v: data[v] + case[new][v] if v in X else data[v] + [None] * more for v in data}
        rows += more
    set_data(data, labels)
    of_fit, others = [[float((i < fitted) == given) for i in range(rows)] for given in (True, False)]
    host.state.variables.update(esample_=of_fit, touse_=of_fit)

    def call(command, options="", **macros):
        return host._call(command, **{**dict(model=m.name, touse="touse_", clevel="95", options=f"{options} threads(1)"), **macros})

    numbers = lambda returned, *names: [None if returned[n] == "." else float(returned[n]) for n in names]
    made = lambda *names: [v for n in names if n in host.state.variables for v in host.state.column(n)]
    table = lambda macro, *names: {n: matrix(macro, n) for n in names}
    folds = "k_folds(2) seed(1) generate(kept) nolog"
    if name == "get_var_counts_over_chain":
        return {t: draws_of("var_counts", path, model=m.name, options=f"type({t}) replace") for t in ("splits", "trees")}
    if name == "get_var_props_over_chain":
        r = {}
        for t in ("splits", "trees"):
            host._call("var_props", model=m.name, options=f"type({t})", m_importance="importance_")
            r[t] = matrix("importance")
        return r
    if name == "get_sigsqs":
        return {"sigsqs": draws_of("sigsqs", path, model=m.name, options="replace")}
    if name == "bart_machine_convergence_diagnostics":
        r = call("convergence", "num_rows(5)", m_diagnostics="diagnostics_")
        return {**table("diagnostics", "rhat", "ess_bulk", "ess_tail", "geweke_z_max"), "max_rhat": numbers(r, "max_rhat")}
    if name.startswith("check_assumption_"):
        kind = name.removeprefix("check_assumption_")
        options = {"homoskedasticity": "num_permutations(3) num_trees(5) seed(1) generate(kept) noplot nolog", "error_normality": "noplot",
                   "independence": "order(order_) num_permutations(9) bart_permutations(3) num_trees(5) seed(1) nolog"}[kind]
        call("check", options, kind=kind, m_tests="tests_")
        return {**table("tests", "statistic", "p_value"), **({"residuals": made("kept")} if kind == "homoskedasticity" else {})}
    if name == "check_calibration":
        call(name, f"{folds} num_bins(5) noplot", m_table="table_", m_bins="bins_", m_histogram="histogram_", m_coverage="coverage_", m_calibration_error="error_")
        return {**table("table", "statistic", "p_value"), "folds": made("kept_folds"), **({"p_hat": made("kept_p_hat1", "kept_p_hat2")} if levels else {"pit": made("kept_pit")})}
    if name == "log_predictive_density":
        r = call(name, folds)
        return {**{n: numbers(r, n) for n in ("log_density", "se", "mean")}, "pointwise": made("kept_pointwise")}
    if name == "check_posterior_predictive":
        call(name, "statistics(mean variance min max) num_draws(20) seed(1) noplot nolog", m_table="table_", m_replicated="replicated_")
        return {**table("table", "observed", "mean", "lower", "upper", "p_value"), "replicated": matrix("replicated")}
    if name == "check_systematic_error_regions":
        call(name, f"{folds} num_sign_flips(9) noplot", m_table="table_")
        return {**table("table", "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"), "errors": made("kept_errors")}
    if name == "check_extrapolation":
        host.state.variables["touse_"] = others
        r = call(name, "noplot nolog", esample="esample_", m_table="table_", m_feature_weights="weights_")
        return {**table("table", "dissimilarity", "flagged"), "threshold": numbers(r, "threshold")}
    if name in ("cov_importance_test", "linearity_test"):
        command, tested = ("permtest", dict(vars=values[0])) if name == "cov_importance_test" else ("linearity", {})
        r = call(command, "num_permutations(3) nolog", m_permuted="permuted_", **tested)
        return {"fit": numbers(r, "fit"), "permuted_fits": matrix("permuted"), "p_value": numbers(r, "p")}
    if name == "k_fold_cv":
        call("cv", "k_folds(2) generate(oof_) genfolds(folds_) nolog", m_cv="cv_", m_errors="errors_", m_confusion="confusion_")
        return {"predictions": made("oof_1"), "folds": [v - 1 for v in made("folds_")],  # from 1 here
                **table("errors", *(("brier_score", "log_loss") if levels else ("rmse", "L1_err")))}
    if name == "investigate_var_importance":
        call("importance", "num_replicates(2) num_trees(5) nolog", m_importance="importance_")
        return {"mean": matrix("importance", "mean")}
    if name == "interaction_investigator":
        call("interactions", "num_replicates(2) num_trees(5) nolog", m_mean="mean_", m_sd="sd_")
        return {"mean": matrix("mean")}
    if name == "var_selection_by_permute":
        call("select", "num_replicates(2) num_permutations(3) num_trees(5) nolog", m_select="select_")
        return {"inclusion": matrix("select", "proportion")}
    if name == "rmse_by_num_trees":
        call("rmse", "num_trees(2 5) num_replicates(1) nolog", m_rmse="rmse_")
        return {"rmses": matrix("rmse")}
    if name == "get_projection_weights":
        host.state.variables["touse_"] = others
        call("weights", esample="esample_", m_weights="weights_")
        return {"weights": matrix("weights")}
    if name in ("tidy.bartMachine", "glance.bartMachine"):
        r = call("summary_values", m_k="k_", m_confusion="confusion_", m_tidy="tidy_")
        if name == "tidy.bartMachine":
            return table("tidy", "inclusion_proportion", "count")
        of_r = {"nobs": "n", "num_predictors": "p", "r.squared": "PseudoRsq"}
        return {n: numbers(r, of_r.get(n, n)) for n in ("nobs", "num_predictors", "num_trees", "num_samples", "num_chains", "rhat",
                                                        *(("misclassification_error",) if levels else ("sigma", "rmse", "r.squared")))}
    if name == "bartMachineArr":
        models = call("arr", "nolog", names="2")["arr"]
        set_data(case["training"])
        return {"mean": m.predict(f"average({models}) threads(1)")[0]}
    raise NameError(f"the runner does not know the analysis {name}")


def write_analysis(case, m, X, name, values, path):
    for result, v in analysis(case, m, X, name, values, path).items():
        say("fn:" + name, result, *map(text_of, v))


def text_of(v):
    return "NaN" if v is None else repr(v)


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
        say(what, name, *map(text_of, values))


with tempfile.TemporaryDirectory() as folder:
    path = os.path.join(folder, "m.bart")
    analyses = {}
    for number, *analysis_of_case in read(os.path.join(corpus, "analyses.txt")):
        analyses.setdefault(number, []).append(analysis_of_case)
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
            for name, *values in analyses.get(case["id"], []):
                if name != "pd_plot":  # it gives the mean and the interval of the averages, not their draws
                    attempt("fn:" + name, lambda: write_analysis(case, m, X, name, values, os.path.join(folder, "draws.csv")))
            if len(X) > 1 and attempt("lacking", lambda: predictions(case, m, dict(list(case["training"].items())[1:]))) is not None:
                say("lacking", "ok")
            if attempt("text", lambda: host._call("summary", model=m.name, probrule="0.5")) is not None:
                say("text", "ok")
            host._call("drop", names="_all")
        say("end")
say("finished")
