"""check_assumption, bartmachine_summary, generate() of bart_machine_causal and the messages of the models with more than trees against what R gives
(bindings/reference/checks, make_checks_reference.R), through the functions the ado files call: numbers with ==, but R's own shapiro.test() and t.test() to
1e-9, and texts line for line"""
import math

import pytest

import host
from conftest import REFERENCE, THREADS, TOUSE, reference
from test_diagnostics import column_of, fit, same, values_file
from test_extended import DATA, LABELS, MODELS, OPTIONS

FOLDER = REFERENCE / "checks"
TESTS = ["breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates", "shapiro_wilk",
         "t_test_mean_zero"]
WANT = values_file(FOLDER / "regression.txt")


def close(actual, expected):
    return len(actual) == len(expected) and all(abs(a - e) <= 1e-9 * abs(e) for a, e in zip(actual, expected))


def same_check(stata, name, result, residuals):
    values, rows, cols = stata.matrix("m_tests")
    assert cols == ["statistic", "df", "p_value", "n"] and [TESTS.index(row) for row in rows] == WANT[f"{name}.test"]
    for j, column in enumerate(cols):
        if column == "df" and name == "normality":
            assert column_of(values, j) == [None, None]
        else:
            assert (close if name == "normality" else same)(column_of(values, j), WANT[f"{name}.{column}"]), (name, column)
    assert stata.column(residuals) == WANT[f"{name}.residuals"] and result.macros["test_names"] == " ".join(rows)


def test_the_checks_are_rs(stata):
    ref = reference("regression")
    stata.set_data({**ref.columns, "time": WANT["order"]})
    stata.ok("fit", depvar="y", indepvars="x1 x2 group", factorvars="group", options=f"{ref.options} threads(2) nolog")

    def check(kind, options="", **more):
        return stata.ok("check", kind=kind, model="bartmachine", options=f"{options} threads({THREADS}) nolog", **more)

    small = "num_permutations(19) num_trees(5) seed(3)"
    same_check(stata, "homoskedasticity", check("homoskedasticity", small + " generate(e1)"), "e1")
    same_check(stata, "homoskedasticity_folds", check("homoskedasticity", small + " residuals(out_of_fold) k_folds(4) generate(e2)"), "e2")
    assert float(check("homoskedasticity", small + " tests(white)").macros["min_p"]) == WANT["homoskedasticity.p_value"][1]
    structures = "order(time) groups(group) coordinates(x1 x2) num_permutations(99) bart_permutations(19) num_trees(5) seed(4)"
    same_check(stata, "independence", check("independence", structures + " generate(e3)"), "e3")
    same_check(stata, "independence_some", check("independence", structures + " tests(morans_i ljung_box) max_lag(3) k_neighbors(4) generate(e4)"), "e4")
    result = check("error_normality", "generate(e5)")
    same_check(stata, "normality", result, "e5")
    assert "shapiro_wilk" in result.shown

    def refused(kind, options, rc=198):
        result = stata.call("check", kind=kind, model="bartmachine", options=options)
        assert result.rc == rc, (kind, options, result.error)
        return result.error

    refused("variance", "")
    assert "structure" in refused("independence", "")
    assert "no test nothing" in refused("homoskedasticity", "tests(nothing)")
    for kind, options in (("homoskedasticity", "k_folds(3)"), ("homoskedasticity", "residuals(out_of_fold) k_folds(1)"), ("homoskedasticity", "order(time)"), ("error_normality", "seed(1)"), ("normality", ""), ("homoskedasticity", "residuals(all)"),
                          ("independence", "order(time) residuals(out_of_fold)"), ("independence", "order(time) max_lag(0)"), ("independence", "order(time) tests(groups)")):
        refused(kind, options)
    stata.state.break_at_poll = 1
    assert stata.call("check", kind="homoskedasticity", model="bartmachine", options=small).rc == 1
    stata.state.break_at_poll = 0
    # data that were sorted since the fit
    backwards = {name: values[::-1] for name, values in ref.columns.items()}
    stata.set_data(backwards)
    assert "order changed" in refused("error_normality", "", rc=459)
    stata.set_data(ref.columns, touse=[1.0] * 10 + [0.0] * (len(ref.columns["y"]) - 10))
    refused("error_normality", "", rc=459)
    stata.set_data(ref.columns)
    stata.ok("use", file=str(ref.path), options="name(loaded)")
    assert stata.call("check", kind="error_normality", model="loaded", options="").rc == 198


def test_the_check_with_missing_values_is_rs(stata):
    columns = {**reference("classification").columns, "y": WANT["y_missing"]}
    stata.set_data(columns)
    stata.ok("fit", depvar="y", indepvars="x1 x2 group", factorvars="group",
             options="num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(12) use_missing_data missing_indicators threads(2) nolog")
    result = stata.ok("check", kind="homoskedasticity", model="bartmachine", options="num_permutations(19) num_trees(5) seed(3) generate(e) nolog")
    same_check(stata, "homoskedasticity_missing", result, "e")


def same_summary(stata, want, name, model="bartmachine"):
    """Every number of the reference is among the results, and the others are missing"""
    result = stata.ok("summary_values", model=model, options="")
    expected = {key[len(name) + 1 :]: values for key, values in want.items() if key.startswith(name + ".")}
    assert expected
    for key in ("n", "p", "num_trees", "num_burn_in", "num_samples", "num_chains", "thin", "use_missing_data", "rhat", "sampling_error", "sig_sq_est", "sigsq_mean", "noise_sd_min", "noise_sd_median", "noise_sd_max", "L1_err", "L2_err", "rmse",
                "PseudoRsq", "normality_p_val", "zero_mean_p_val", "misclassification_error"):
        got = result.macros[key]
        actual = [math.nan if got == "." else float(got)]
        assert (close if key.endswith("_p_val") and key in expected else same)(actual, expected.pop(key, [math.nan])), (name, key)
    if "k" in expected:
        assert stata.matrix("m_k")[0] == [expected.pop("k")]
    if "confusion_matrix" in expected:
        values = stata.matrix("m_confusion")[0]
        assert same([values[i][j] for j in range(len(values)) for i in range(len(values))], expected.pop("confusion_matrix"))
    assert set(expected) <= {"num_cores"}
    return result


@pytest.mark.parametrize("kind", ["regression", "classification"])
def test_the_summary_is_rs(stata, kind):
    ref, want = reference(kind), values_file(FOLDER / f"{kind}.txt")
    fit(stata, ref)
    result = same_summary(stata, want, "summary")
    assert result.macros["pred_type"] == kind and float(result.macros["time_to_build"]) >= 0
    if kind == "regression":
        assert float(result.macros["sigma"]) == want["glance.sigma"][0]
    features = stata.ok("var_props", model="bartmachine", options="").macros["features"].split()
    for name, options in (("tidy", ""), ("tidy_trees", "type(trees)")):
        stata.ok("summary_values", model="bartmachine", options=options)
        values, rows, cols = stata.matrix("m_tidy")
        assert cols == ["inclusion_proportion", "count"] and [features.index(row) for row in rows] == want[f"{name}.term"]
        assert column_of(values, 0) == want[f"{name}.inclusion_proportion"] and column_of(values, 1) == want[f"{name}.count"]
    stata.ok("use", file=str(ref.path), options="name(loaded)" + (" classes(0 1)" if ref.classification else ""))
    same_summary(stata, want, "summary_loaded", "loaded")
    assert stata.call("summary_values", model="bartmachine", options="level(80)").rc == 198
    # R's bart_predict_for_test_data(), here of the training data: the errors are those of R's summary
    errors = stata.ok("errors", varlist="y", model="bartmachine", options="generate(predicted) threads(2)")
    assert stata.column("predicted") == ref.predictions["mean"]
    if kind == "regression":
        for name in ("L1_err", "L2_err", "rmse", "PseudoRsq"):
            assert close([float(errors.macros[name])], want[f"summary.{name}"]), name
    else:
        assert [float(errors.macros["misclassification_error"])] == want["summary.misclassification_error"]
        confusion = want["summary.confusion_matrix"]  # 3 x 3 by columns, with the errors in the margins
        assert stata.matrix("m_counts")[0] == [[confusion[0], confusion[3]], [confusion[1], confusion[4]]]
        assert stata.call("errors", varlist="x1", model="bartmachine", options="").error.startswith("x1 has levels the model was not trained on: ")
        assert stata.call("errors", varlist="y", model="bartmachine", options="classification").rc == 198
    assert stata.call("errors", varlist="y predicted", model="bartmachine", options="generate(again)").rc == 198


def held_out(stata, want, name, response):
    """The errors of bartmachine_summary at observations given as test data are R's"""
    result = stata.ok("summary_values", model="bartmachine", options="threads(2)", depvar=response)
    expected = {key[len(name) + 1 :]: values for key, values in want.items() if key.startswith(name + ".")}
    assert len(expected) == 3
    macros = {"held_out_misclassification_error": "held_out_error", "held_out_brier_score": "held_out_brier"}
    for key in ("held_out_n", "held_out_rmse", "held_out_coverage", *macros):
        got = result.macros[macros.get(key, key)]
        assert same([math.nan if got == "." else float(got)], expected.get(key, [math.nan])), (name, key)
    assert result.shown.startswith("held-out statistics (n = ")
    return result.shown


@pytest.mark.parametrize("kind", ["regression", "classification"])
def test_the_held_out_errors_are_rs(stata, kind):
    ref = reference(kind)
    fit(stata, ref)
    stata.state.variables["reversed"] = stata.state.variables["y"][::-1]
    shown = held_out(stata, values_file(FOLDER / f"{kind}.txt"), "errors", "reversed")
    text = (REFERENCE / kind / "summary_held_out.txt").read_text()
    assert shown.rstrip("\n") == text[text.index("held-out statistics") :].rstrip("\n")


@pytest.mark.parametrize("name", ["mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log"])
def test_the_held_out_errors_of_the_extended_models_are_rs(stata, name):
    depvar, options = MODELS[name]
    stata.set_data(DATA, LABELS)
    stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} threads(2)")
    stata.state.variables["reversed"] = stata.state.variables[depvar][::-1]
    assert ("on the scale of y" in held_out(stata, values_file(FOLDER / "extended.txt"), f"errors_{name}", "reversed")) == (name == "of_log")


def test_a_censored_model_has_no_held_out_error(stata):
    depvar, options = MODELS["censored"]
    stata.set_data(DATA, LABELS)
    stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} threads(2)")
    assert "censored" in stata.call("summary_values", model="bartmachine", options="", depvar=depvar).error


@pytest.mark.parametrize("name", ["mixed", "mixed_class", "censored", "ordinal", "heteroskedastic"])
def test_the_extended_models_are_rs(stata, name):
    lines = (FOLDER / "messages.txt").read_text(encoding="utf-8").split("== ")
    texts = {part.split("\n", 1)[0]: part.split("\n", 1)[1] for part in lines if part}
    depvar, options = MODELS[name]
    stata.set_data(DATA, LABELS)
    result = stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} threads(2) verbose")
    assert result.shown.startswith(texts[name])
    quiet = stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} threads(2)")
    assert quiet.shown == ""  # nothing without verbose
    same_summary(stata, values_file(FOLDER / "extended.txt"), f"summary_{name}")
    checked = stata.call("check", kind="error_normality", model="bartmachine", options="generate(e)")
    if name in ("mixed", "censored", "heteroskedastic"):
        want = values_file(FOLDER / "extended.txt")
        assert checked.rc == 0, checked.error
        values, rows, _ = stata.matrix("m_tests")
        assert [TESTS.index(row) for row in rows] == want[f"normality_{name}.test"]
        for j, column in ((0, "statistic"), (2, "p_value"), (3, "n")):
            assert close(column_of(values, j), want[f"normality_{name}.{column}"]), column
        assert max(abs(a - b) for a, b in zip(stata.column("e"), want[f"normality_{name}.residuals"], strict=True)) < 1e-12
    else:
        assert checked.rc == 198 and "regression" in checked.error
    if name == "ordinal":
        for other in ("interval", "ordinal_cloglog"):
            its_depvar, its_options = MODELS[other]
            its = dict(depvar=its_depvar, indepvars="x1 x2 g", factorvars="g")
            assert stata.ok("fit", options=f"{its_options} {OPTIONS} threads(2) verbose", **its).shown.startswith(texts[other]), other
            assert stata.ok("fit", options=f"{its_options} {OPTIONS} threads(2)", **its).shown == "", other
        more = f"{OPTIONS} dispersed_starts thin(2) num_cuts(20) sig_sq_est(2) use_missing_data missing_indicators verbose".replace("num_trees(10)", "num_trees(7)")
        its = dict(depvar="event", indepvars="x1 x2 g", factorvars="g", integer="1")
        assert stata.ok("fit", options=f"random_intercepts(g) {more}", **its).shown.startswith(texts["mixed_options"])
        assert stata.ok("fit", options=f"random_intercepts(g) {more}".replace(" verbose", ""), **its).shown == ""
    if name == "mixed":
        few = "num_trees(5) num_effect_trees(2) num_burn_in(5) num_samples(10) num_chains(1) seed(7) verbose nolog"
        given = dict(depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", m_results="__res")
        assert stata.ok("bcf", options=few, **given).shown.startswith(texts["bcf"])
        assert stata.ok("bcf", options=few.replace("verbose ", ""), **given).shown == ""
        assert "propensity scores..." not in stata.ok("bcf", options=few + " propensity(score)", **given).shown


def test_the_effects_of_a_causal_model_are_rs(stata):
    want = values_file(FOLDER / "causal.txt")
    stata.ok("use", file=str(REFERENCE / "wrappers" / "causal.bart"), options="", m_results="__res")
    for name, options in (("tidy", ""), ("tidy_80", "level(80)")):
        assert stata.ok("summary_values", model="bartmachine", options=options).macros["pred_type"] == "causal"
        values, rows, cols = stata.matrix("m_tidy")
        assert rows == ["ATE", "ATT", "ATC"] and cols == ["estimate", "std_error", "conf_low", "conf_high", "n"]
        for j, column in enumerate(("estimate", "std.error", "conf.low", "conf.high", "n")):
            assert column_of(values, j) == want[f"{name}.{column}"], (name, column)
    # and of a causal forest that leaves flagged units out
    stata.set_data(DATA)
    stata.ok("bcf", depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g",
             options=f"num_effect_trees(5) {OPTIONS} threads(2) propensity(score) overlap_cut(0.1) exclude_flagged", m_results="__res")
    for name, options in (("forest", ""), ("forest_80", "level(80)")):
        stata.ok("summary_values", model="bartmachine", options=options)
        values, _, _ = stata.matrix("m_tidy")
        for j, column in enumerate(("estimate", "std.error", "conf.low", "conf.high", "n")):
            assert column_of(values, j) == want[f"{name}.{column}"], (name, column)
    # generate(): R's augment()
    stata.set_data(DATA)
    stata.ok("causal", depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", options=f"generate(a) {OPTIONS}", m_results="__res")
    for what, option in (("cate", "cate"), ("mu_0", "mu0"), ("mu_1", "mu1")):
        stata.ok("predict", newvars=f"p_{what}", model="bartmachine", options=option, clevel="95")
        assert all(abs(a - b) < 1e-9 for a, b in zip(stata.column(f"a_{what}"), stata.column(f"p_{what}")))
    fitted, zero, one = stata.column("a_fitted"), stata.column("a_mu_0"), stata.column("a_mu_1")
    assert fitted == [b if z == 1 else a for z, a, b in zip(DATA["treatment"], zero, one)] and set(stata.column("a_flagged")) <= {0.0, 1.0}
    assert stata.call("survival", depvar="time", secondvar="event", indepvars="x1", options="generate(a)", m_results="__res").rc == 198


def test_setup_says_how_the_engine_was_compiled(stata):
    macros = stata.ok("setup").macros
    assert macros["setup_compiler"] and macros["setup_kernels"] and macros["setup_openmp"] in ("true", "false")


def test_what_predict_gives_after_three_or_more_classes(stata):
    from test_wrappers import expected

    folder = REFERENCE / "multiclass"
    want = {key: v for key, v in expected(folder / "probit_independent_predictions.txt").items()}
    columns = reference_multiclass()
    stata.ok("use", file=str(folder / "probit_independent.bart"), options="")
    stata.set_data({name: values[:10] for name, values in columns.items()})
    model = host.model()
    first = {name: columns[name][:10] for name in ("x1", "x2", "g")}
    mean, ends, draws = model.predict(first), model.calc_credible_intervals(first, conf_level=0.9), model.bart_machine_get_posterior(first)
    # hi, lo, mid are not numbers: a model from a file does not know which values of the response they were
    assert want and stata.call("predict", newvars="l u", model="bartmachine", options="credible outcome(1)", clevel="95").rc == 198
    stata.set_data({**columns, "y": [{"hi": 1.0, "lo": 2.0, "mid": 3.0}[v] for v in columns["y"]]}, {"y": {1: "hi", 2: "lo", 3: "mid"}})
    stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options="classification multiclass_method(probit_independent) num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog")
    assert host.model().to_bytes() == model.to_bytes()
    stata.state.obs = 90
    for k in range(3):
        stata.ok("predict", newvars=f"l{k} u{k}", model="bartmachine", options=f"credible outcome({k + 1}) level(90)", clevel="95")
        assert stata.column(f"l{k}")[:10] == ends[:, 0, k].tolist() and stata.column(f"u{k}")[:10] == ends[:, 1, k].tolist()
        stata.ok("predict", newvars=f"d{k}_", model="bartmachine", options=f"draws outcome({k + 1})", clevel="95")
        assert [stata.column(f"d{k}_{g}")[:10] for g in range(1, 101)] == draws[:, :, k].T.tolist()
    for bad in ("credible", "draws", "credible outcome(4)", "pr outcome(1)"):
        assert stata.call("predict", newvars="a b" if "credible" in bad else "a", model="bartmachine", options=bad, clevel="95").rc != 0, bad
    # the errors of all rows, as the multiclass model of Python gives them
    stata.ok("predict", newvars="p1 p2 p3", model="bartmachine", options="pr", clevel="95")
    assert stata.column("p1")[:10] == mean[:, 0].tolist()
    result = stata.ok("errors", varlist="y p1 p2 p3", model="bartmachine", options="classification")
    everything = {name: columns[name] for name in ("x1", "x2", "g")}
    r = model.errors(columns["y"], model.predict(everything))
    assert [float(result.macros[name]) for name in ("misclassification_error", "brier_score", "log_loss")] == [float(r[name][0]) for name in ("misclassified", "brier", "log_loss")]
    assert stata.matrix("m_counts")[0] == r["counts"].tolist()
    again = stata.ok("errors", varlist="y p3 p1 p2", options="classification outcomes(3 1 2)")
    assert again.macros["brier_score"] == result.macros["brier_score"]
    assert stata.call("errors", varlist="y p1 p2 p3", options="classification").rc == 198
    # the response alone: the model predicts, and generate() keeps its probabilities
    by_model = stata.ok("errors", varlist="y", model="bartmachine", options="generate(q)")
    for name in ("n", "num_classes", "misclassification_error", "brier_score", "log_loss"):
        assert by_model.macros[name] == result.macros[name], name
    assert stata.matrix("m_counts")[0] == r["counts"].tolist()
    assert [stata.column(f"q{k}") for k in (1, 2, 3)] == [stata.column(f"p{k}") for k in (1, 2, 3)]
    assert stata.call("errors", varlist="y p1 p2 p3", options="classification outcomes(1 2 4)").rc == 198


def reference_multiclass():
    from conftest import read

    columns = read(REFERENCE / "multiclass" / "data.csv", str)
    return {"x1": [float(v) for v in columns["x1"]], "x2": [float(v) for v in columns["x2"]], "g": columns["g"], "y": columns["y"]}


def test_the_draws_of_effects_and_of_hurdle_models(stata, tmp_path):
    from test_extended import draws_file, predicted

    stata.set_data(DATA)
    given = dict(depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", m_results="__res")
    X = {name: DATA[name] for name in ("x1", "x2", "g")}
    for command, extra in (("causal", ""), ("bcf", "num_effect_trees(5)")):
        stata.ok(command, options=f"{extra} {OPTIONS}", **given)
        model = host.model()
        assert predicted(stata, "bartmachine", "draws", draws=True) == (model.bcf_effects(X) if command == "bcf" else model.predict(X))["cate_draws"].ravel(order="F").tolist()
        header, numbers = draws_file(stata, "bartmachine", "effects", tmp_path / f"{command}.csv")
        assert header == ["ate", "att", "atc"] and numbers[:100] == model.summary_values()["ate_draws"].ravel().tolist()
        stata.ok("summary_values", model="bartmachine", options="")
        values, rows, _ = stata.matrix("m_tidy")
        assert rows == ["ATE", "ATT", "ATC"] and abs(values[0][0] - sum(numbers[:100]) / 100) < 1e-12
        stata.ok("summary_values", model="bartmachine", options="level(95)")
        assert stata.matrix("m_tidy")[0] == values
        stata.ok("summary_values", model="bartmachine", options="level(80)")
        at_80 = stata.matrix("m_tidy")[0]
        stata.ok(command, options=f"{extra} {OPTIONS} level(80)", **given)  # by default the level of the fit
        stata.ok("summary_values", model="bartmachine", options="")
        assert stata.matrix("m_tidy")[0] == at_80 and at_80[0][2] > values[0][2]
    stata.ok("hurdle", depvar="y_hurdle", indepvars="x1 x2 g", factorvars="g", options=OPTIONS, m_results="__res")
    r = host.model().predict(X, keep_draws=True, seed=5)
    assert predicted(stata, "bartmachine", "draws", draws=True) == r["mean_draws"].ravel(order="F").tolist()
    assert predicted(stata, "bartmachine", "predictivedraws seed(5)", draws=True) == r["predictive_draws"].ravel(order="F").tolist()
    assert predicted(stata, "bartmachine", "prediction seed(5)", 2) == [*r["pi_lower"], *r["pi_upper"]]
    assert stata.call("predict", newvars="p", model="bartmachine", options="mean seed(5)", clevel="95").rc == 198


def test_simulated_prediction_intervals_and_the_graph_of_an_extended_model(stata):
    ref = reference("regression")
    fit(stata, ref)
    X = {name: ref.columns[name] for name in ("x1", "x2", "group")}
    stata.ok("predict", newvars="l u", model="bartmachine", options="prediction", clevel="95")
    assert stata.column("l") == host.model().calc_prediction_intervals(X)[:, 0].tolist()
    stata.ok("predict", newvars="ls us", model="bartmachine", options="prediction num_draws_per_row(500)", clevel="95")
    assert stata.column("ls") != stata.column("l") and all(a < b for a, b in zip(stata.column("ls"), stata.column("us")))
    assert stata.call("predict", newvars="p", model="bartmachine", options="mean num_draws_per_row(5)", clevel="95").rc == 198
    depvar, options = MODELS["heteroskedastic"]
    stata.set_data(DATA, LABELS)
    stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS}")
    result = stata.draw("plot_y_vs_yhat", "intervals(prediction)")
    assert result.rc == 0 and result.commands
    assert stata.draw("errors").rc == 198


def test_large_results_go_to_a_file(stata, tmp_path):
    import csv

    ref = reference("regression")
    fit(stata, ref)
    n = len(ref.columns["y"])
    for command, matrix, extra in (("weights", "m_weights", ""), ("nodes", "m_nodes", ""), ("leaves", "m_same", "same ")):
        stata.ok(command, model="bartmachine", options=extra, esample=TOUSE)
        values, _, cols = stata.matrix(matrix)
        path = tmp_path / f"{command}.csv"
        result = stata.ok(command, model="bartmachine", options=extra, file=str(path), esample=TOUSE)
        with open(path, newline="") as f:
            header, *rows = csv.reader(f)
        assert header == cols and [[None if v == "" else float(v) for v in row] for row in rows] == values and result.macros["file_out"] == str(path)
        assert stata.call(command, model="bartmachine", options=extra, file=str(path), esample=TOUSE).rc == 602
        stata.ok(command, model="bartmachine", options=extra + "replace", file=str(path), esample=TOUSE)
        assert stata.call(command, model="bartmachine", options=extra + "replace", esample=TOUSE).rc == 198
    assert stata.call("leaves", model="bartmachine", options="", file=str(tmp_path / "x.csv"), esample=TOUSE).rc == 198  # only with same
    # more training observations than a matrix has columns
    many = {name: values * 14 for name, values in ref.columns.items()}
    stata.set_data(many)
    stata.ok("fit", depvar="y", indepvars="x1 x2 group", factorvars="group", options="num_trees(5) num_burn_in(5) num_samples(5) num_chains(1) seed(1) nolog")
    stata.set_data(many, touse=[1.0] * (14 * n))
    result = stata.call("weights", model="bartmachine", options="", esample=TOUSE)
    assert result.rc == 198 and "using" in result.error
    stata.ok("weights", model="bartmachine", options="", file=str(tmp_path / "many.csv"), esample=TOUSE)
    with open(tmp_path / "many.csv", newline="") as f:
        header, first, *_ = csv.reader(f)
    assert len(header) == 14 * n and abs(sum(map(float, first)) - 1) < 1e-9
    result = stata.call("leaves", model="bartmachine", options="same", esample=TOUSE)
    assert result.rc == 198 and "using" in result.error
    stata.ok("leaves", model="bartmachine", options="same", file=str(tmp_path / "same.csv"), esample=TOUSE)
    with open(tmp_path / "same.csv", newline="") as f:
        header, first, *rest = csv.reader(f)
    assert len(header) == 14 * n and len(rest) == 14 * n - 1 and first[0] == "5"  # an observation is in its own leaf in all 5 trees


@pytest.mark.parametrize("method", ["sequential", "probit_independent", "probit"])
def test_importance_the_permutation_test_and_partial_dependence_of_three_classes_are_rs(stata, method, tmp_path):
    from test_studies import multiclass_options

    want = values_file(FOLDER / "multiclass.txt")
    columns, labels, options = multiclass_options(method)
    stata.set_data(columns, labels=labels)
    stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=options)
    forests = {"sequential": [2, 3], "probit_independent": [1, 2, 3], "probit": [1, 3]}[method]
    for name, given in (("importance", ""), ("importance_trees", "type(trees)")):
        result = stata.ok("importance", model="bartmachine", options=given)
        values, rows, cols = stata.matrix("m_importance")
        key = f"{name}_{method}"
        terms = [int(j) for j in want[f"{key}.term"]]
        assert cols == ["mean"] + [f"class{k}" for k in forests] and rows == result.macros["features"].split()
        assert [values[j][0] for j in terms] == want[f"{key}.mean"]
        assert [v for j in terms for v in values[j][1:]] == want[f"{key}.by_forest"]
    drawn = stata.draw("investigate_var_importance", "num_var_plot(3)")
    assert drawn.rc == 0 and drawn.commands
    for name, tested in (("test_g", "i.g"), ("test_all", "")):
        for threads in (1, 2):
            result = stata.ok("permtest", vars=tested, model="bartmachine", options=f"num_permutations(7) nolog threads({threads})")
            key = f"{name}_{method}"
            assert [float(result.macros["fit"])] == want[f"{key}.fit"] and [float(result.macros["p"])] == want[f"{key}.p_value"]
            assert column_of(stata.matrix("m_permuted")[0], 0) == want[f"{key}.permuted_fits"]
            assert "multiclass Brier score" in result.shown
    drawn = stata.draw("cov_importance_test")
    assert drawn.rc == 0 and drawn.commands
    at = want[f"pd_{method}.values"]
    stata.ok("pd", feature="x1", model="bartmachine", options=f"values({' '.join(map(str, at))}) level(90) threads(2)", clevel="95")
    values, rows, cols = stata.matrix("m_pd")
    assert cols == ["value", "mean", "lower", "upper", "class"] and rows[:4] == ["v1_hi", "v2_hi", "v3_hi", "v1_lo"]
    draws = want[f"pd_{method}.draws"]  # values x draws x classes
    for i, row in enumerate(values):
        v, k = i % 3, i // 3
        of_row = sorted(draws[v + 3 * (g + 100 * k)] for g in range(100))
        assert row[0] == at[v] and row[4] == k + 1 and abs(row[1] - sum(of_row) / 100) < 1e-12
        for column, share in ((2, 0.05), (3, 0.95)):  # R's quantile()
            place = share * 99
            low = int(place)
            assert abs(row[column] - (of_row[low] + (place - low) * (of_row[low + 1] - of_row[low]))) < 1e-12
    drawn = stata.draw_pd("x1", f"values({' '.join(map(str, at))}) threads(2)")
    assert drawn.rc == 0 and sum("twoway" in command for command in drawn.commands) >= 3
    for command, given in (("importance", dict(options="num_replicates(3)")), ("var_props", dict(options="")), ("permtest", dict(vars="", options="stop_alpha(0.1)")),
                           ("interactions", dict(options=""))):
        assert stata.call(command, model="bartmachine", **given).rc == 198, (command, given)
    assert stata.draw("plot_y_vs_yhat").rc == 198
    # a model from a file: the same importance, and with the data in memory the same test
    stata.ok("importance", model="bartmachine", options="type(trees)")
    shares = stata.matrix("m_importance")[0]
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)")
    stata.ok("importance", model="loaded", options="type(trees)")
    assert stata.matrix("m_importance")[0] == shares
    again = stata.ok("permtest", vars="", model="loaded", options="num_permutations(7) nolog threads(2)")
    assert [float(again.macros["fit"])] == want[f"test_all_{method}.fit"]
