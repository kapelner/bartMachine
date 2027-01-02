"""The models whose sampler does more than the trees and Bayesian causal forests against what R gives (bindings/reference/extended), and recurrent events,
the cumulative incidences of competing risks and the survival curves against bindings/reference/wrappers, through the functions the ado files call: the bytes
of the files, every number that the commands give with ==, and R's texts (with 2 threads, the build time masked)"""
import csv
import hashlib
import math
import re

import pytest

import host
from conftest import REFERENCE
from test_diagnostics import column_of, same, values_file
from test_wrappers import WRAPPERS, expected, stata_options

FOLDER = REFERENCE / "extended"
OPTIONS = "num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog"


def data():
    with open(WRAPPERS / "data.csv", newline="", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    out = {name: [r[name] if name == "g" else float(r[name]) for r in rows] for name in rows[0]}
    y = out["y"]
    out["logtime"] = [float(v) for v in (FOLDER / "censored_response.txt").read_text().split()[1:]]
    out["cens"] = [1.0 - e for e in out["event"]]
    out["upper"] = [v + (0.5 if i % 3 == 0 else 0) for i, v in enumerate(y)]
    out["level"] = [1.0 if v <= 0.8 else 2.0 if v <= 1.6 else 3.0 for v in y]
    out["score"] = [0.3 + 0.4 * v for v in out["x1"]]
    return out


LABELS = {"level": {1: "low", 2: "mid", 3: "high"}}
DATA = data()
N = len(DATA["y"])
NEW = {name: values[:9] + values[:1] for name, values in DATA.items()}
MODELS = {
    "mixed": ("y", "linear_covariates(x2) random_intercepts(g)"),
    "mixed_class": ("event", "classification random_intercepts(g)"),
    "censored": ("logtime", "censored(cens)"),
    "interval": ("y", "linear_covariates(x2) y_upper(upper)"),
    "ordinal": ("level", "ordinal linear_covariates(x2)"),
    "ordinal_cloglog": ("level", "ordinal ordinal_link(cloglog)"),
    "heteroskedastic": ("y", "heteroskedastic num_variance_trees(5)"),
    "heteroskedastic_prior": ("y", "heteroskedastic num_variance_trees(5) variance_prior_sd(0.5)"),
    "of_log": ("time", "response_transform(log)"),
    "of_log_mixed": ("time", "response_transform(log) linear_covariates(x2) random_intercepts(g) heteroskedastic num_variance_trees(5)"),
}


def texts_file():
    out, name = {}, None
    for line in (FOLDER / "messages.txt").read_text(encoding="utf-8").splitlines():
        if line.startswith("== "):
            name = line[3:]
            out[name] = []
        else:
            out[name].append(line)
    return {name: "\n".join(lines).strip("\n") for name, lines in out.items()}


TEXTS = texts_file()


def summary(stata, model):
    shown = stata.ok("summary", model=model, probrule="0.5").shown.strip("\n")
    return re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", shown)


def fit(stata, name, more="threads(2)"):
    depvar, options = MODELS[name]
    stata.set_data(DATA, LABELS)
    return stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} {more}")


def predicted(stata, model, options, count=1, draws=False):
    """The new variables of predict, one after the other"""
    names = [f"v{j}" for j in range(count)] if not draws else ["d"]
    stata.ok("predict", newvars=" ".join(names), model=model, options=options, clevel="95")
    made = names if not draws else [f"d{j}" for j in range(1, 101)]
    out = [v for name in made for v in stata.column(name)]
    for name in made:
        del stata.state.variables[name]
    return out


def draws_file(stata, model, what, path):
    command, options = ("draws", "effects replace") if what == "effects" else (what, "replace")
    stata.ok(command, model=model, file=str(path), options=options)
    with open(path, newline="") as f:
        header, *rows = csv.reader(f)
    return header[1:], [float(row[j]) for j in range(1, len(header)) for row in rows]


PRINTED = (FOLDER / "convergence_messages.txt").read_text(encoding="utf-8")


def same_diagnostics(stata, result, name):
    expected = {key.removeprefix(name + "."): v for key, v in values_file(FOLDER / "convergence.txt").items() if key.startswith(name + ".")}
    values, _, cols = stata.matrix("m_diagnostics")
    assert cols == ["quantity", "row", "rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag"]
    for j, column in enumerate(cols):
        assert same(column_of(values, j), expected[column]), (name, column)
    assert float(result.macros["max_rhat"]) == expected["max_rhat"][0]
    assert result.macros["rows"] == " ".join(str(int(v)) for v in expected["rows"])
    assert f"== {name}\n{result.shown}== " in PRINTED + "== "


@pytest.mark.parametrize("name", MODELS)
def test_the_convergence_diagnostics_are_of_the_whole_model(stata, name):
    fit(stata, name)
    same_diagnostics(stata, stata.ok("convergence", model="bartmachine", options="threads(2)"), name)
    if name == "mixed":
        few = "rows(5 1 60 22 37) rhat_threshold(1.05) geweke_frac1(0.2) geweke_frac2(0.4) geweke_z_threshold(1) max_rows_shown(1)"
        same_diagnostics(stata, stata.ok("convergence", model="bartmachine", options=few), "mixed_rows")
    if name in ("mixed", "ordinal", "of_log"):
        stata.ok("use", file=str(FOLDER / f"{name}.bart"), options="name(loaded)", m_results="__res")
        same_diagnostics(stata, stata.ok("convergence", model="loaded"), name + "_loaded")
        assert stata.call("convergence", model="loaded", options="rows(1)").rc == 198


@pytest.mark.parametrize("name", MODELS)
def test_the_models_are_rs(stata, name, tmp_path):
    want = values_file(FOLDER / f"{name}.txt")
    result = fit(stata, name)
    ordinal, binary = name.startswith("ordinal"), name == "mixed_class"
    kind = {"mixed": "random_intercepts", "mixed_class": "random_intercepts", "interval": "linear_part", "heteroskedastic_prior": "heteroskedastic", "of_log": "log_response",
            "of_log_mixed": "log_response"}.get(name, "ordinal" if ordinal else name)
    if "heteroskedastic" in name or name == "of_log_mixed":  # sigma^2 is a constant there; the noise is checked against the predictions
        sds = predicted(stata, "bartmachine", "sd")
        s = stata.ok("summary_values", model="bartmachine", options="").macros
        assert result.macros["sigsq_mean"] == s["sigsq_mean"] == s["sigma"] == "."
        assert float(s["noise_sd_min"]) == min(sds) and float(s["noise_sd_max"]) == max(sds)
        assert float(s["noise_sd_min"]) < float(s["noise_sd_median"]) < float(s["noise_sd_max"])
    assert result.macros["method"] == kind and result.macros["num_classes"] == ("3" if ordinal else "2" if binary else ".")
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    assert (tmp_path / "m.bart").read_bytes() == (FOLDER / f"{name}.bart").read_bytes()
    fit(stata, name, "threads(1) name(one)")
    stata.ok("save", model="one", file=str(tmp_path / "one.bart"), options="")
    assert (tmp_path / "one.bart").read_bytes() == (tmp_path / "m.bart").read_bytes()
    loaded = stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res")
    assert loaded.macros["kind"] == "" and loaded.macros["method"] == kind
    # the reference's tenth row is the first with, where g is a group, a new one
    stata.set_data({**NEW, "g": [*NEW["g"][:9], "d"]} if "mixed" in name else NEW, LABELS)
    for model, state in (("bartmachine", "fit"), ("loaded", "loaded")):
        assert summary(stata, model) == TEXTS[f"{name}.{state}"]
        compared = {}
        compared["mean"] = predicted(stata, model, "mean")
        lower_upper = predicted(stata, model, "credible", 2)
        compared["lower"], compared["upper"] = lower_upper[:10], lower_upper[10:]
        compared["draws"] = predicted(stata, model, "draws", draws=True)
        if ordinal:
            compared["class_probs"] = predicted(stata, model, "pr", 3)
            compared["class"] = [v - 1 for v in predicted(stata, model, "class")]
            compared["cutpoints"] = draws_file(stata, model, "cutpoints", tmp_path / "d.csv")[1]
            of_high = predicted(stata, model, "draws outcome(3)", draws=True)
            assert all(abs(sum(of_high[i::10]) / 100 - want["class_probs"][20 + i]) < 1e-12 for i in range(10))
        elif binary:
            assert predicted(stata, model, "class prob_rule_class(0.7)") == [float(p > 0.7) for p in want["mean"]]
        else:
            ends = predicted(stata, model, "prediction", 2)
            compared["prediction_lower"], compared["prediction_upper"] = ends[:10], ends[10:]
            compared["sd_mean"], compared["sd_draws"] = predicted(stata, model, "sd"), predicted(stata, model, "sddraws", draws=True)
        if "beta" in want or "tau_sq" in want:
            header, numbers = draws_file(stata, model, "linear_part", tmp_path / "d.csv")
            parts = {"beta": ["beta_x2"], "random_intercepts": ["intercept_a", "intercept_b", "intercept_c"], "tau_sq": ["tau_sq"]}
            assert header == [column for part, columns in parts.items() if part in want for column in columns]
            assert numbers == [v for part in parts if part in want for v in want[part]]
            compared.update({part: want[part] for part in parts if part in want})
        else:
            assert stata.call("linear_part", model=model, file=str(tmp_path / "none"), options="").rc == 198
        for key, numbers in compared.items():
            assert same(numbers, want[key]), (state, key)
        assert {key for key in want if not key.startswith("aft.")} == set(compared)
        # what is asked about the trees
        stata.ok("var_props", model=model, options="")
        assert abs(sum(v[0] for v in stata.matrix("m_importance")[0]) - 1) < 1e-12
        again = ordinal and model == "bartmachine"  # an ordinal model of this session, whose link is known, can be fitted again (test_ordinal.py)
        assert stata.call("importance", model=model, options="num_replicates(2)").rc == (0 if again else 198)
        if name not in ("of_log", "heteroskedastic", "heteroskedastic_prior"):  # which k_fold_cv can fit again
            assert stata.call("cv", model=model, options="k_folds(2)").rc == (0 if again else 198)


def test_models_of_the_logarithm_of_the_response(stata, tmp_path):
    want = values_file(FOLDER / "of_log_cv.txt")
    with_folds = {**DATA, "fold": [1.0 + i % 3 for i in range(N)], "zero": [0.0, *DATA["time"][1:]]}
    fit(stata, "of_log")
    for threads in (1, 3):
        stata.set_data(with_folds)
        stata.ok("cv", model="bartmachine", options=f"folds_vec(fold) generate(oof) threads({threads}) nolog")
        assert stata.column("oof1") == want["cv.y_hat"]
        errors, _, names = stata.matrix("m_errors")
        assert {f"cv.{name}": [value] for name, value in zip(names, errors[0])} == {key: v for key, v in want.items() if key.startswith("cv.") and key != "cv.y_hat"}
    # a loaded model, whose options are given again, and a plain one with the option
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded) depvar(time)", m_results="__res")
    given = "num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7)"
    fit(stata, "heteroskedastic")
    stata.ok("fit", depvar="time", indepvars="x1 x2 g", factorvars="g", options=f"{OPTIONS} name(plain)")
    for model, more in (("loaded", given), ("plain", "response_transform(log)")):
        stata.set_data(with_folds)
        stata.ok("cv", model=model, options=f"folds_vec(fold) generate(oof) {more} nolog")
        assert stata.column("oof1") == want["cv.y_hat"], model
    result = stata.ok("fit_cv", depvar="time", indepvars="x1 x2 g", factorvars="g",
                      options="num_trees_cvs(5 10) k_cvs(2 3) nu_q_cvs(3 0.9) folds_vec(fold) response_transform(log) num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog")
    assert result.macros["method"] == "log_response"
    stats, _, names = stata.matrix("m_cv_stats")
    assert [row[names.index(name)] for name in ("k", "nu", "q", "num_trees", "oos_error", "alpha") for row in stats] == want["tuned.stats"]
    stata.set_data({name: values[:9] for name, values in DATA.items()})
    assert predicted(stata, "bartmachine", "mean") == want["tuned.mean"]
    # with noise that depends on the predictors
    stata.set_data(with_folds)
    noise = "heteroskedastic num_variance_trees(5) loss_function(log_density)"
    stata.ok("cv", model="plain", options=f"folds_vec(fold) generate(oof) pointwise_log_density(ld) response_transform(log) {noise} nolog")
    assert stata.column("oof1") == want["cv_hetero.y_hat"] and stata.column("ld1") == want["cv_hetero.pointwise_log_density"]
    errors, _, names = stata.matrix("m_errors")
    assert {f"cv_hetero.{name}": [value] for name, value in zip(names, errors[0])} == {
        key: v for key, v in want.items() if key.startswith("cv_hetero.") and key not in ("cv_hetero.y_hat", "cv_hetero.pointwise_log_density")}
    result = stata.ok("fit_cv", depvar="time", indepvars="x1 x2 g", factorvars="g",
                      options="num_trees_cvs(5 10) k_cvs(2 3) nu_q_cvs(3 0.9) heteroskedastic_cvs(0 1) num_variance_trees(5) folds_vec(fold) response_transform(log) "
                              "num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog")
    stats, _, names = stata.matrix("m_cv_stats")
    columns = ("k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic")
    assert [row[names.index(name)] for name in columns for row in stats] == want["tuned_hetero.stats"]
    assert ("heteroskedastic" in result.macros["best_options"].split()) == (want["tuned_hetero.stats"][6 * len(stats)] == 1)
    stata.set_data({name: values[:9] for name, values in DATA.items()})
    assert predicted(stata, "bartmachine", "mean") == want["tuned_hetero.mean"]

    # the residuals are those of the logarithm, and the check still sees that the data changed
    stata.set_data(DATA)
    for name in ("of_log", "of_log_mixed"):
        fit(stata, name)
        stata.ok("check", model="bartmachine", kind="error_normality", options="")
        stata.set_data({column: values[::-1] for column, values in DATA.items()})
        assert stata.call("check", model="bartmachine", kind="error_normality", options="").rc == 459

    stata.set_data(with_folds, LABELS)

    def refused(message, depvar, options, command="fit"):
        result = stata.call(command, depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} nolog")
        assert result.rc == 198 and message in result.error, result.error

    refused("needs y > 0", "zero", "response_transform(log)")
    refused("for regression", "event", "response_transform(log) classification")
    refused("for regression", "level", "response_transform(log) ordinal")
    refused("does not support censored", "time", "response_transform(log) censored(cens)")
    refused('"none" or "log"', "time", "response_transform(sqrt)")
    refused("needs y > 0", "zero", "response_transform(log)", "fit_cv")
    # the other commands that fit models again refuse it
    assert stata.call("importance", model="plain", options="num_replicates(2) response_transform(log)").rc == 198


def test_curves_of_a_censored_model_are_rs(stata, tmp_path):
    want = {key[4:]: v for key, v in values_file(FOLDER / "censored.txt").items() if key.startswith("aft.")}
    fit(stata, "censored")
    stata.set_data(NEW)
    result = stata.ok("aft_survival", model="bartmachine", options="times(0.5 1 2) generate(c) draws threads(2)", clevel="95")
    values, _, cols = stata.matrix("m_survival")
    assert column_of(values, 0) == [0.5, 1, 2] and cols == ["time", "mean", "lower", "upper"]
    assert column_of(values, 1) == want.pop("average_survival_mean")
    assert stata.matrix("m_rmst")[0][0][0] == want.pop("average_rmst_mean")[0]
    assert [float(result.macros["rmst_horizon"])] == want.pop("rmst_horizon")
    for what, mark in (("mean", ""), ("lower", "_l"), ("upper", "_u")):  # times x rows
        by_time = [stata.column(f"c_s{mark}{t}") for t in (1, 2, 3)]
        assert [by_time[t][i] for i in range(10) for t in range(3)] == want.pop(f"survival_{what}")
    for what in ("median", "rmst"):
        assert [v for d in range(1, 101) for v in stata.column(f"c_{what}{d}")] == want.pop(what)
    for what in list(want):
        assert stata.column(f"c_{what}") == want.pop(what), what
    stata.set_data({name: values[:3] for name, values in DATA.items()} | {"g": ["a", "b", "z"]})
    assert "    g_z" in stata.ok("aft_survival", model="bartmachine", options="times(1 2) verbose", clevel="95").shown.split("\n")
    for bad in ("", "times(0.5 1) draws", "times(1 0.5)"):
        assert stata.call("aft_survival", model="bartmachine", options=bad, clevel="95").rc == 198
    result = stata.call("curves", model="bartmachine", options="", clevel="95")
    assert result.rc == 198 and "bart_machine_aft_survival" in result.error
    fit(stata, "mixed")
    assert stata.call("aft_survival", model="bartmachine", options="times(1 2)", clevel="95").rc == 198


def test_refusals_and_stopping(stata):
    stata.set_data(DATA, LABELS)

    def refused(options, message, depvar="y", rc=198):
        result = stata.call("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} threads(1)")
        assert result.rc == rc and message in result.error, result.error

    refused("linear_covariates(x9)", "not a predictor")
    refused("linear_covariates(g)", "numbers")
    refused("linear_covariates(x1 x1)", "twice")
    refused("linear_covariates(x1 x2) random_intercepts(g)", "at least one predictor")
    refused("censored(cens) y_upper(upper)", "only one of")
    refused("y_upper(x1)", "below y", depvar="time")
    refused("censored(nosuch)", "not found", rc=111)
    refused("classification heteroskedastic", "for regressions", depvar="event")
    refused("ordinal censored(cens)", "for regressions", depvar="level")
    refused("ordinal", "", depvar="event")
    refused("ordinal ordinal_link(logit)", "probit or cloglog", depvar="level")
    refused("ordinal ordinal_link(cloglog) linear_covariates(x2)", "", depvar="level")
    refused("ordinal_link(probit)", "needs option ordinal")
    refused("num_variance_trees(5)", "needs option heteroskedastic")
    refused("variance_prior_sd(0.5)", "needs option heteroskedastic")
    refused("heteroskedastic variance_prior_sd(11)", "between 0.01 and 10")
    refused("heteroskedastic array(2)", "not allowed")
    assert host.model_names() == set()
    stata.state.polls, stata.state.break_at_poll = 0, 3
    result = stata.call("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options="heteroskedastic num_samples(1000000) num_chains(1) threads(1) nolog")
    stata.state.break_at_poll = 0
    assert result.rc == 1 and host.model_names() == set()


def test_groups_of_numbers_and_what_new_data_lack(stata):
    codes = {"a": 1.0, "b": 2.0, "c": 3.0}
    stata.set_data({**DATA, "group": [codes[g] for g in DATA["g"]]})
    stata.ok("fit", depvar="y", indepvars="x1 x2 group", factorvars="", options=f"random_intercepts(group) {OPTIONS}")
    stata.set_data({"x1": [0.5, 0.5], "x2": [0.5, 0.5], "group": [1.0, 9.0]})
    result = stata.ok("predict", newvars="p", model="bartmachine", options="verbose", clevel="95")
    assert None not in stata.column("p") and result.shown.count("group") <= 1
    stata.set_data({**DATA, "group": [codes[g] for g in DATA["g"]]})
    stata.ok("fit", depvar="x1", indepvars="x2 group", factorvars="group", options="linear_covariates(x2) num_trees(5) num_burn_in(5) num_samples(10) num_chains(1) seed(1) nolog")
    stata.set_data({"x2": [0.5, 0.5], "group": [1.0, 2.0]})
    result = stata.ok("predict", newvars="q", model="bartmachine", options="verbose", clevel="95")
    assert result.shown == ""


# ---- Bayesian causal forests


@pytest.mark.parametrize("name", ["bcf", "bcf_given"])
def test_causal_forests_are_rs(stata, name, tmp_path):
    given, want = name == "bcf_given", values_file(FOLDER / f"{name}.txt")
    stata.set_data(DATA)
    options = f"num_effect_trees(5) {OPTIONS}" + (" propensity(score)" if given else "")
    result = stata.ok("bcf", depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", options=f"{options} threads(2) generate(t)", m_results="__res")
    # the averages, and the results at the training observations
    values, rows, cols = stata.matrix("m_results")
    assert rows == ["ATE", "ATT", "ATC"] and cols == ["estimate", "sd", "lower", "upper", "n"]
    assert same([values[i][j] for j in range(4) for i in range(3)], want["causal.estimates"]) and column_of(values, 4) == want["causal.num_averaged"]
    assert (result.macros["kind"], result.macros["num_trees"], result.macros["num_effect_trees"], result.macros["level"]) == ("bcf", "10", "5", "95")
    assert float(result.macros["num_flagged"]) == want["causal.num_flagged"][0] and float(result.macros["num_treated"]) == sum(DATA["treatment"])
    for what in ("sd_factual", "sd_counterfactual", "flagged"):
        assert stata.column(f"t_{what}") == want[f"causal.{what}"]
    assert stata.column("t_propensity") == want["propensity"]
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    file = (tmp_path / "m.bart").read_bytes()
    assert file == (FOLDER / "bcf_given.bart").read_bytes() if given else hashlib.md5(file).hexdigest() == TEXTS["bcf.md5"]
    loaded = stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res")
    assert loaded.macros["kind"] == "bcf"
    stata.set_data({column: values[:9] for column, values in DATA.items()})
    scores = " propensity(score)" if given else ""
    for model, state in (("bartmachine", "fit"), ("loaded", "loaded")):
        assert summary(stata, model) == TEXTS[f"{name}.{state}"]
        assert predicted(stata, model, "cate" + scores) == want["cate_mean"]
        assert predicted(stata, model, "credible" + scores, 2) == want["cate_lower"] + want["cate_upper"]
        assert predicted(stata, model, "mu0" + scores) == want["mu_0"] and predicted(stata, model, "mu1" + scores) == want["mu_1"]
        header, numbers = draws_file(stata, model, "effects", tmp_path / "d.csv")
        assert header == (["ate", "att", "atc"] if state == "fit" else ["ate"]) and numbers[:100] == want["ate_draws_training"]
        if state == "fit":
            assert numbers[100:200] == want["causal.att_draws"]
        if given:
            result = stata.call("predict", newvars="p", model=model, options="cate", clevel="95")
            assert result.rc == 198 and "propensity scores" in result.error
    stata.set_data({**{column: values[:3] for column, values in DATA.items()}, "g": ["a", "b", "z"]})
    result = stata.ok("predict", newvars="p", model="bartmachine", options="verbose" + scores, clevel="95")
    assert "    g_z" in result.shown.split("\n")


def test_causal_forests_impute_missing_covariates(stata, tmp_path):
    holes = {**DATA, "x1": [None if i % 7 == 0 else v for i, v in enumerate(DATA["x1"])], "g": ["" if i % 9 == 0 else v for i, v in enumerate(DATA["g"])]}
    stata.set_data(holes)  # with given scores: the last bits of estimated ones differ between the fit and its observations as new data
    fitted = stata.ok("bcf", depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", options=f"num_effect_trees(5) propensity(score) {OPTIONS} generate(t)", m_results="__res")
    missing = [sum(v in (None, "") for v in holes[name]) for name in ("x1", "g")]
    assert fitted.macros["n"] == str(N) and f"missing values imputed: {missing[0]} of x1, {missing[1]} of g" in summary(stata, "bartmachine")
    assert all(abs(a - b) < 1e-10 for a, b in zip(predicted(stata, "bartmachine", "cate propensity(score)"), stata.column("t_cate_mean")))  # an effect at every observation
    checked = stata.ok("check_causal_assumptions", model="bartmachine", options="k_folds(2) seed(1) noplot nolog", clevel="95")
    assert checked.macros["n"] == str(N)
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res")
    refused = stata.call("predict", newvars="p", model="loaded", options="cate propensity(score)", clevel="95")
    assert refused.rc == 198 and "no models to impute" in refused.error
    stata.set_data({name: values[:5] for name, values in DATA.items()})
    assert predicted(stata, "loaded", "cate propensity(score)") == predicted(stata, "bartmachine", "cate propensity(score)")
    stata.set_data({**{name: values[:2] for name, values in DATA.items()}, "x2": [None, 0.5]})
    refused = stata.call("predict", newvars="p", model="bartmachine", options="cate propensity(score)", clevel="95")
    assert refused.rc == 198 and '"x2" has missing values here and had none' in refused.error


def test_refusals_of_causal_forests(stata):
    stata.set_data({**DATA, "one": [1.0] * N, "hole": [None, *DATA["x1"][1:]]})
    common = dict(depvar="y", factorvars="g", m_results="__res")
    assert "both values" in stata.call("bcf", secondvar="one", indepvars="x1 x2 g", options=OPTIONS, **common).error
    assert stata.call("bcf", secondvar="treatment", indepvars="hole x2 g", options=f"noimpute {OPTIONS}", **common).rc == 198
    assert stata.call("bcf", secondvar="treatment", indepvars="x1 x2 g", options=f"overlap_rule(max) {OPTIONS}", **common).rc == 198
    # the engine's defaults of this model, R's, and not those of a plain one
    result = stata.ok("bcf", secondvar="treatment", indepvars="x1 x2 g", options="propensity(score) num_burn_in(5) num_samples(10) num_chains(1) seed(1) nolog", **common)
    assert (result.macros["num_trees"], result.macros["num_effect_trees"]) == ("200", "50")
    assert stata.call("curves", model="bartmachine", options="", clevel="95").rc == 198


# ---- Recurrent events: an observation per event and one at the end of the follow-up


def histories(subjects=None):
    """The data of the reference as a user of Stata has them"""
    with open(WRAPPERS / "event_times.csv", newline="", encoding="utf-8") as f:
        times = [(int(r["subject"]), float(r["time"])) for r in csv.DictReader(f)]
    out = {name: [] for name in ("id", "t", "ev", "x1", "x2", "g")}
    for i in range(N if subjects is None else subjects):
        mine = [t for subject, t in times if subject == i + 1]
        records = [(t, 1.0) for t in mine]
        if DATA["end_time"][i] not in mine:
            records.append((DATA["end_time"][i], 0.0))
        for t, event in reversed(records):  # their order does not matter
            for name, value in (("id", float(i + 1)), ("t", t), ("ev", event), ("x1", DATA["x1"][i]), ("x2", DATA["x2"][i]), ("g", DATA["g"][i])):
                out[name].append(value)
    return out


def test_recurrent_events_are_rs(stata, tmp_path):
    want = {key.split(".")[1]: v for key, v in expected(WRAPPERS / "recurrent_predictions.txt").items()}
    stata.set_data(histories())
    result = stata.ok("recurrent", depvar="t", secondvar="ev", indepvars="x1 x2 g", factorvars="g", options=f"id(id) {stata_options(WRAPPERS / 'options.txt')}",
                      m_results="__res")
    assert result.macros["kind"] == "recurrent" and result.macros["num_subjects"] == str(N) and int(result.macros["n"]) == len(histories()["id"])
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    assert (tmp_path / "m.bart").read_bytes() == (WRAPPERS / "recurrent.bart").read_bytes()
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res")
    grid = stata.matrix("m_results")[0][0]
    first = histories(10)
    for model, state in (("bartmachine", "fit"), ("loaded", "loaded")):
        text = (WRAPPERS / f"summary_recurrent_{state}.txt").read_text(encoding="utf-8")
        assert stata.ok("summary", model=model, probrule="0.5").shown.strip("\n") == text.strip("\n")
        stata.set_data(first)
        of_subject = [int(i) - 1 for i in first["id"]]
        stata.ok("predict", newvars="e", model=model, options="", clevel="95")
        assert stata.column("e") == [want["expected_mean"][i] for i in of_subject]
        stata.ok("predict", newvars="lo hi", model=model, options="credible", clevel="95")
        assert stata.column("lo") == [want["expected_lower"][i] for i in of_subject] and stata.column("hi") == [want["expected_upper"][i] for i in of_subject]
        result = stata.ok("records", model=model, file=str(tmp_path / "r.csv"), options="replace", clevel="95")
        with open(tmp_path / "r.csv", newline="") as f:
            rows = list(csv.DictReader(f))
        assert int(result.macros["num_records"]) == len(rows) == len(want["record_subject"]) and result.macros["num_subjects"] == "10"
        names = {"event": "record_y", "num_previous": "record_num_previous", "time_since": "record_time_since", "intensity": "intensity_mean",
                 "intensity_sd": "intensity_sd", "intensity_lower": "intensity_lower", "intensity_upper": "intensity_upper", "cumulative": "cumulative_mean",
                 "cumulative_lower": "cumulative_lower", "cumulative_upper": "cumulative_upper"}
        for column, name in names.items():
            assert [float(r[column]) for r in rows] == want[name], name
        assert [float(r["id"]) - 1 for r in rows] == want["record_subject"]
        assert [float(r["time"]) for r in rows] == [grid[int(k) - 1] for k in want["record_time"]]


def test_refusals_of_recurrent_events(stata, tmp_path):
    long = histories()
    common = dict(depvar="t", secondvar="ev", indepvars="x1 x2 g", factorvars="g", m_results="__res")
    stata.set_data(long)
    assert "id(varname) is required" in stata.call("recurrent", options=OPTIONS, **common).error
    stata.set_data({**long, "x1": [0.9, *long["x1"][1:]]})
    assert "differs between the observations" in stata.call("recurrent", options=f"id(id) {OPTIONS}", **common).error
    stata.set_data({**long, "ev": [2.0, *long["ev"][1:]]})
    assert "must be 1 for an event" in stata.call("recurrent", options=f"id(id) {OPTIONS}", **common).error
    # a file of another language does not say which variables hold the histories
    stata.set_data(histories(10))
    stata.ok("use", file=str(WRAPPERS / "recurrent.bart"), options="", m_results="__res")
    result = stata.call("predict", newvars="e", model="bartmachine", options="", clevel="95")
    assert result.rc == 198 and "id(), depvar() and event()" in result.error
    stata.ok("use", file=str(WRAPPERS / "recurrent.bart"), options="id(id) depvar(t) event(ev)", m_results="__res")
    stata.ok("predict", newvars="e", model="bartmachine", options="", clevel="95")


# ---- The curves of survival and competing risks


@pytest.mark.parametrize("kind", ["survival", "competing_risks"])
def test_curves_and_cumulative_incidences_are_rs(stata, kind):
    want = {key.split(".")[1]: v for key, v in expected(WRAPPERS / f"{kind}_predictions.txt").items() if key.startswith("curves.")}
    stata.ok("use", file=str(WRAPPERS / f"{kind}.bart"), options="", m_results="__res")
    stata.set_data({name: values[:10] for name, values in DATA.items()})
    result = stata.ok("curves", model="bartmachine", options="generate(c) draws threads(2)", clevel="95")
    K, causes = len(want["times"]), 2 if kind == "competing_risks" else 0
    compared = {"times", "rmst_horizon"}
    assert float(result.macros["rmst_horizon"]) == want["rmst_horizon"][0] and result.macros["num_times"] == str(K)
    ends = (("mean", ""), ("lower", "_l"), ("upper", "_u"))
    values = stata.matrix("m_survival")[0]
    assert column_of(values, 0) == want["times"]
    infinite = lambda numbers: [math.inf if v is None else v for v in numbers]  # noqa: E731
    for j, (what, mark) in enumerate(ends):
        assert column_of(values, j + 1) == want[f"average_survival_{what}"]
        by_time = [stata.column(f"c_s{mark}{t}") for t in range(1, K + 1)]
        assert [by_time[t][i] for i in range(10) for t in range(K)] == want[f"survival_{what}"]
        compared |= {f"average_survival_{what}", f"survival_{what}"}
        if causes:
            rows = stata.matrix("m_incidence")[0]
            assert column_of(rows, j + 2) == want[f"average_incidence_{what}"]
            assert column_of(rows, 0) == [1] * K + [2] * K and column_of(rows, 1) == want["times"] * 2
            by_time = [[stata.column(f"c_i{c}{mark}_{t}") for t in range(1, K + 1)] for c in (1, 2)]
            assert [by_time[c][t][i] for c in range(2) for i in range(10) for t in range(K)] == want[f"incidence_{what}"]
            compared |= {f"average_incidence_{what}", f"incidence_{what}"}
    for j, what in enumerate(("mean", "sd", "lower", "upper")):
        assert stata.matrix("m_rmst")[0][0][j] == want[f"average_rmst_{what}"][0]
        assert stata.column(f"c_rmst_{what}") == want[f"rmst_{what}"]
        compared |= {f"average_rmst_{what}", f"rmst_{what}"}
    for what in ("estimate", "lower", "upper"):
        assert infinite(stata.column(f"c_median_{what}")) == want[f"median_{what}"]
        compared.add(f"median_{what}")
    for what in ("median", "rmst"):
        assert infinite([v for d in range(1, 101) for v in stata.column(f"c_{what}{d}")]) == want[what]
        compared.add(what)
    # the draws of the averages are the only results that the commands do not give
    assert set(want) - compared == {"average_survival", "average_hazard", "average_incidence"}
    # predict, at one time of the grid
    at_third = [want["survival_lower"][2 + K * i] for i in range(10)] + [want["survival_upper"][2 + K * i] for i in range(10)]
    assert predicted(stata, "bartmachine", "survival(3) credible", 2) == at_third
    if causes:
        second = K * 10
        assert predicted(stata, "bartmachine", "incidence(3) cause(2)") == [want["incidence_mean"][second + 2 + K * i] for i in range(10)]
        assert predicted(stata, "bartmachine", "incidence(1)") == [want["incidence_mean"][K * i] for i in range(10)]
        for bad in ("incidence(0)", f"incidence({K + 1})", "incidence(1) cause(3)", "cause(1)", "incidence(1) survival(1)"):
            assert stata.call("predict", newvars="p", model="bartmachine", options=bad, clevel="95").rc == 198, bad
    else:
        assert stata.call("predict", newvars="p", model="bartmachine", options="incidence(1)", clevel="95").rc == 198
    assert stata.call("curves", model="bartmachine", options="times(1)", clevel="95").rc == 198


@pytest.mark.parametrize("kind", ["survival", "competing_risks"])
def test_the_hazard_ratio_is_rs(stata, kind):
    want = {key.split(".")[1]: v for key, v in expected(WRAPPERS / f"{kind}_predictions.txt").items() if key.startswith("hazard_ratio.")}
    stata.ok("use", file=str(WRAPPERS / f"{kind}.bart"), options="", m_results="__res")
    stata.set_data({name: values[:20] for name, values in DATA.items()} | {"first": [1.0] * 10 + [0.0] * 10})
    result = stata.ok("hazard_ratio", model="bartmachine", options="over(first) threads(1)", clevel="95")
    values, rows, cols = stata.matrix("m_results")
    assert cols == ["time", "estimate", "median", "lower", "upper"] and rows[-1] == "average" and values[-1][0] is None
    assert len(values) == int(result.macros["num_times"]) + 1 and None not in column_of(values[:-1], 0)
    for j, what in enumerate(("mean", "median", "lower", "upper")):
        assert column_of(values, j + 1) == want.pop(what)
        assert float(result.macros["estimate" if what == "mean" else what]) == values[-1][j + 1]
    assert not want and result.macros["num_rows_1"] == result.macros["num_rows_0"] == "10"
    for bad in ("", "over(first) event(3)", "over(x1)"):
        assert stata.call("hazard_ratio", model="bartmachine", options=bad, clevel="95").rc == 198, bad
    stata.set_data({name: values[:5] for name, values in DATA.items()} | {"first": [1.0] * 5})
    assert stata.call("hazard_ratio", model="bartmachine", options="over(first)", clevel="95").rc == 2000


def test_a_causal_model_with_given_scores_predicts_with_scores(stata):
    stata.set_data(DATA)
    stata.ok("causal", depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", options=f"propensity(score) {OPTIONS}", m_results="__res")
    assert stata.call("predict", newvars="p", model="bartmachine", options="cate", clevel="95").rc == 198
    stata.ok("predict", newvars="p", model="bartmachine", options="cate new_propensity(score)", clevel="95")
    assert None not in stata.column("p")
