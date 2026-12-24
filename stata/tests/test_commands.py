"""Every function that an ado file calls, at least once, with small models, and the errors."""
import json
import math

import pytest

import host
from conftest import SMALL, STATA, THREADS, read, small_data

REFIT = f"threads({THREADS}) nolog"
FEATURES = ["a", "b", "g_u", "g_v", "g_w"]


# ---- Options


def test_options_are_split_and_converted(stata, tmp_path):
    """The options reach the engine under its names: they are in the file beside the model"""
    stata.set_data(small_data())
    text = ("NUM_TREES(10) num_burn_in(5) num_samples(10) num_chains(1) seed(3) use_missing_data nosparse mh_prob_steps(1 2 3), k( 2.5 ) threads(1) s_sq_y(var) "
            'interaction_constraints(a b, g) cov_prior_vec(1/3) sig_sq_est(1e-2) name("m1") nolog')
    stata.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=text)
    stata.ok("save", model="m1", file=str(tmp_path / "m"), options="")
    assert json.loads((tmp_path / "m.bart.json").read_text(encoding="utf-8"))["options"] == {
        "num_trees": 10, "num_burn_in": 5, "num_samples": 10, "num_chains": 1, "seed": 3, "use_missing_data": True, "sparse": False,
        "mh_prob_steps": [1.0, 2.0, 3.0], "k": 2.5, "s_sq_y": "var", "interaction_constraints": [["a", "b"], ["g"]], "cov_prior_vec": [1.0, 2.0, 3.0],
        "sig_sq_est": 0.01,
    }
    # numlists: blanks or commas, a/b and a(d)b
    result = stata.ok("rmse", model="m1", options="num_trees(1 2, 4/6 10(5)20) num_replicates(1) threads(1) nolog")
    assert result.macros["treecounts"] == "1 2 4 5 6 10 15 20"
    assert "takes integers" in stata.call("rmse", model="m1", options="num_trees(1.5)").error
    assert "not an increasing range" in stata.call("rmse", model="m1", options="num_trees(5/1)").error


@pytest.mark.parametrize(
    "text, message",
    [
        ("trees(10)", "option trees() not allowed"),
        ("num_trees(ten)", "takes an integer"),
        ("num_trees(2.5)", "takes an integer"),
        ("num_trees", "needs a value"),
        ("use_missing_data(1)", "takes no value"),
        ("k(1) k(2)", "given twice"),
        ("k(1", "unbalanced"),
        ("(3)", "not allowed"),
        ("nok", "option nok not allowed"),
        ("mh_prob_steps()", "needs a value"),
    ],
)
def test_bad_options_are_errors(stata, text, message):
    stata.set_data(small_data())
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=text)
    assert result.rc == 198 and message in result.error


def test_every_option_of_the_engine_has_a_stata_option():
    import bartmachine

    engine = set(bartmachine.default_options())
    assert {python for python, _ in host.ENGINE_OPTIONS.values()} == engine
    for name in host.ENGINE_OPTIONS:
        assert name == host.ENGINE_OPTIONS[name][0]  # R's name
    # a flag that is on by default would need its no<name> form in the help file
    for name, (python, kind) in host.ENGINE_OPTIONS.items():
        if kind == "flag":
            # on by default: the help file must name its no<name> form; sample_k and sparse are -1 by default (it
            # depends on the kind of model), and sparse and nosparse set it to 1 and 0
            default = bartmachine.default_options()[python]
            if default is not False and default != -1:
                assert default is True and f"{{opt no{name}}}" in (STATA / "bart_machine.sthlp").read_text(encoding="utf-8"), name


def labels(result):
    """The labels of the new variables of predict, from the macro of quoted words that the ado file takes apart"""
    import re

    return re.findall(r'"([^"]*)"', result.macros["labels"])


def test_factor_levels_and_names(stata):
    """The levels of a numeric factor are its numbers without trailing zeros; the names of matrices are letters, digits and _, at most 32 and all different"""
    levels = [3.0, -2.0, 2.5, 0.1, 1e20, 123456789.125]
    stata.set_data({"y": [float(i % 7) for i in range(60)], "g": [levels[i % 6] for i in range(60)]})
    result = stata.ok("fit", depvar="y", indepvars="g", factorvars="g", options=SMALL)
    assert set(result.macros["features"].split()) == {"g_3", "g_-2", "g_2.5", "g_0.1", "g_1e+20", "g_123456789.125"}
    texts = ["2.5", "2 5", "x" * 40 + "a", "x" * 40 + "b", "caf\u00e9"]
    stata.set_data({"y": [float(i % 7) for i in range(60)], "g": [texts[i % 5] for i in range(60)]})
    stata.ok("fit", depvar="y", indepvars="g", factorvars="g", options=SMALL)
    assert stata.matrix("m_inclusion")[2] == ["g_2_5", "g_2_5_2", "g_caf_", "g_" + "x" * 30, "g_" + "x" * 28 + "_2"]


# ---- Fit


def test_fit_gives_what_the_ado_file_posts(regression):
    macros = regression.fitted.macros
    assert macros["name"] == "bartmachine"
    assert (macros["n"], macros["num_trees"], macros["num_samples"], macros["num_chains"], macros["num_burn_in"], macros["thin"]) == (
        "70", "10", "40", "2", "20", "1",
    )
    assert macros["features"].split() == FEATURES and macros["num_features"] == "5"
    assert (macros["depvar_out"], macros["indepvars_out"], macros["factorvars_out"]) == ("y", "a b g", "g")
    assert (macros["classification"], macros["class0"], macros["class1"], macros["usemissing"]) == ("0", ".", ".", "0")
    assert float(macros["rhat"]) > 0.9 and float(macros["ess_bulk"]) > 1 and float(macros["ess_tail"]) > 1
    assert macros["engine"].count(".") == 2
    values, rows, cols = regression.matrix("m_inclusion")
    assert rows == ["proportion"] and cols == FEATURES
    assert math.isclose(sum(values[0]), 1.0)


def test_sigsq_mean_is_the_engine_reduce_of_the_draws(regression):
    """e(sigsq_mean): the average of the draws of sigma^2 by the engine's reduction (R's bits), not by Stata's summarize"""
    import numpy as np
    from bartmachine import _core

    x = np.array([[1.0, np.nan], [np.nan, np.nan], [2.0, np.nan]])  # the reduction the package uses: NaN skipped, none left NaN, rows summed
    means = _core.reduce(x, False, True, True)
    assert means[0] == 1.5 and np.isnan(means[1]) and _core.reduce(x, True, False, True).tolist() == [1.0, 0.0, 2.0]
    sigsqs = host.model("bartmachine").get_sigsqs()
    assert float(regression.fitted.macros["sigsq_mean"]) == _core.reduce(sigsqs, False, True, False)[0]


def test_sigsq_mean_is_missing_for_a_classification(classification):
    assert classification.fitted.macros["sigsq_mean"] == "."


def test_fit_is_the_fit_of_the_python_package(regression, tmp_path):
    import bartmachine
    import numpy as np

    data = small_data()
    X = {"a": np.array(data["a"]), "b": np.array(data["b"]), "g": data["g"]}
    model = bartmachine.bart_machine(X, np.array(data["y"]), num_trees=10, num_burn_in=20, num_samples=40, num_chains=2, seed=3, num_threads=THREADS)
    regression.ok("save", file=str(tmp_path / "m"), model="bartmachine", options="")
    assert (tmp_path / "m.bart").read_bytes() == model.to_bytes()


def test_fit_uses_only_the_observations_of_touse_and_factor_numbers(stata):
    data = small_data()
    data["g"] = [{"u": 1.0, "v": 2.5, "w": 3.0}[v] for v in data["g"]]  # a numeric factor without labels: its levels are the numbers as text
    stata.set_data(data, touse=[i % 7 != 0 for i in range(70)])
    result = stata.ok("fit", depvar="y", indepvars="a g", factorvars="g", options=SMALL + " name(second)")
    assert result.macros["n"] == "60" and result.macros["name"] == "second"
    assert result.macros["features"].split() == ["a", "g_1", "g_2.5", "g_3"]
    assert stata.matrix("m_inclusion")[2] == ["a", "g_1", "g_2_5", "g_3"]
    stata.ok("predict", newvars="m", model="second", options=f"threads({THREADS})", clevel="95")
    column = stata.column("m")  # predicted in the observations of touse, missing in the others
    assert [v is None for v in column] == [i % 7 == 0 for i in range(70)]


def test_classification_and_the_positive_class(classification):
    macros = classification.fitted.macros
    assert (macros["classification"], macros["class0"], macros["class1"]) == ("1", "0", "1")
    classification.ok("predict", newvars="p", model="bartmachine", options=f"pr threads({THREADS})", clevel="95")
    classification.ok("predict", newvars="k", model="bartmachine", options=f"class threads({THREADS})", clevel="95")
    classification.ok("predict", newvars="k9", model="bartmachine", options=f"class prob_rule_class(0.9) threads({THREADS})", clevel="95")
    p, k, k9 = classification.column("p"), classification.column("k"), classification.column("k9")
    assert all(0 <= v <= 1 for v in p)
    assert k == [float(v > 0.5) for v in p] and k9 == [float(v > 0.9) for v in p]
    # the other class as the one whose probability is predicted: the probabilities are those of a model of 1 - c
    other = classification.ok("fit", depvar="c", indepvars="a b g", factorvars="g", options="classification positive(0) name(other) " + SMALL)
    assert (other.macros["class0"], other.macros["class1"]) == ("1", "0")
    result = classification.ok("predict", newvars="q", model="other", options=f"threads({THREADS})", clevel="95")
    assert labels(result) == ["Pr(c = 0)"]
    q = classification.column("q")
    assert all(0 <= v <= 1 for v in q) and sum((a > 0.5) != (b > 0.5) for a, b in zip(p, q)) > 60


def test_missing_values(stata):
    data = small_data()
    data["a"][3] = None
    data["g"][5] = None
    stata.set_data(data)
    result = stata.call("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL)
    assert result.rc == 416 and "a (1), g (1)" in result.error and "use_missing_data" in result.error
    result = stata.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL + " use_missing_data missing_indicators")
    assert result.macros["usemissing"] == "1" and "M_a" in result.macros["features"].split()
    stata.ok("predict", newvars="m", model="bartmachine", options=f"threads({THREADS})", clevel="95")
    assert all(v is not None for v in stata.column("m"))
    # a model without use_missing_data gives missing predictions where a predictor is missing, as predict does in Stata
    stata.set_data(small_data())
    stata.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL)
    stata.ok("predict", newvars="full", model="bartmachine", options=f"threads({THREADS})", clevel="95")
    full = stata.column("full")
    stata.set_data(data)
    result = stata.ok("predict", newvars="lo hi", model="bartmachine", options=f"credible level(90) threads({THREADS})", clevel="95")
    assert "(2 missing values generated" in result.shown
    assert labels(result)[0] == "90% credible interval of f, lower end"
    lo = stata.column("lo")
    assert [i for i, v in enumerate(lo) if v is None] == [3, 5]
    stata.ok("predict", newvars="m", model="bartmachine", options=f"threads({THREADS})", clevel="95")
    assert [v for i, v in enumerate(stata.column("m")) if i not in (3, 5)] == [v for i, v in enumerate(full) if i not in (3, 5)]
    # a missing response is an error here: the ado file leaves such observations out before (markout)
    data = small_data()
    data["y"][0] = None
    stata.set_data(data)
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL)
    assert result.rc == 416 and "response" in result.error


def test_predict_if_and_in(regression):
    regression.set_data(small_data(), touse=[i < 10 for i in range(70)])
    regression.ok("predict", newvars="m", model="bartmachine", options=f"mean threads({THREADS})", clevel="95")
    column = regression.column("m")
    assert all(v is not None for v in column[:10]) and all(v is None for v in column[10:])
    regression.set_data(small_data(), touse=[0] * 70)
    regression.ok("predict", newvars="none", model="bartmachine", options="", clevel="95")
    assert regression.column("none") == [None] * 70


def test_errors_of_fit_and_predict(regression):
    stata = regression
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options="tree(10)")
    assert result.rc == 198 and "option tree() not allowed" in result.error
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options="num_trees(-3) nolog")
    assert result.rc == 198 and "num_trees must be at least 1" in result.error  # the engine's message
    result = stata.call("fit", depvar="y", indepvars="a nosuch", factorvars="", options=SMALL)
    assert result.rc == 111 and "variable nosuch not found" in result.error
    result = stata.call("fit", depvar="y", indepvars="a y", factorvars="", options=SMALL)
    assert result.rc == 198 and "also a predictor" in result.error
    result = stata.call("fit", depvar="y", indepvars="", factorvars="", options=SMALL)
    assert result.rc == 102
    result = stata.call("fit", depvar="y", indepvars="a g", factorvars="", options=SMALL)
    assert result.rc == 109 and "i.g" in result.error
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL + " positive(1)")
    assert result.rc == 198 and "classification" in result.error
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options="classification positive(1) " + SMALL)
    assert result.rc == 198 and "two classes" in result.error  # many values and positive(): a classification of two classes is meant
    result = stata.call("fit", depvar="c", indepvars="a b", factorvars="", options="classification positive(7) " + SMALL)
    assert result.rc == 198 and "positive()" in result.error
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL + " name(1bad)")
    assert result.rc == 198
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL + " interaction_constraints(a z)")
    assert result.rc == 198 and "z is not a predictor" in result.error
    stata.set_data(small_data(), touse=[0] * 70)
    assert stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL).rc == 2000
    stata.set_data(small_data())

    # predict: a variable of the model that the data do not have
    data = small_data()
    del data["b"]
    stata.set_data(data)
    result = stata.call("predict", newvars="m", model="bartmachine", options="", clevel="95")
    assert result.rc == 111 and "variable b not found" in result.error
    stata.set_data(small_data())
    for options, newvars, rc, message in [
        ("pr", "m", 198, "regression"),
        ("class", "m", 198, "regression"),
        ("mean draws", "m", 198, "only one of"),
        ("credible", "m", 102, "two new variables"),
        ("", "m n", 103, "one new variable"),
        ("prob_rule_class(0.3)", "m", 198, "needs option class"),
        ("level(5)", "m", 198, "level"),
        ("num_trees(5)", "m", 198, "option num_trees() not allowed"),
        ("", "a", 110, "already defined"),
        ("draws", "y4x", 198, None),
    ]:
        result = stata.call("predict", newvars=newvars, model="bartmachine", options=options, clevel="95")
        if message is None:
            assert result.rc == 0  # y4x1, ... are new
            continue
        assert result.rc == rc and message in result.error, (options, result.error)
    stata.set_data({**small_data(), "d7": [0.0] * 70})
    result = stata.call("predict", newvars="d", model="bartmachine", options="draws", clevel="95")
    assert result.rc == 110 and "d7 already defined" in result.error and "d1" not in stata.state.variables


def test_models_by_name_and_drop(regression):
    stata = regression
    assert stata.call("predict", newvars="m", model="", options="", clevel="95").rc == 301
    assert stata.call("predict", newvars="m", model="nosuch", options="", clevel="95").rc == 301
    stata.ok("fit", depvar="y", indepvars="a", factorvars="", options=SMALL + " name(two)")
    assert host.model_names() == {"bartmachine", "two"}
    assert stata.call("drop", names="three", model="bartmachine").rc == 111
    assert stata.ok("drop", names="", model="two").macros["dropped"] == "two"
    # a model that was dropped cannot be used
    result = stata.call("predict", newvars="m", model="two", options="", clevel="95")
    assert result.rc == 301 and "not in memory" in result.error
    assert stata.ok("drop", names="_all", model="").macros["dropped"] == "bartmachine"
    assert not host.model_names()
    assert stata.call("importance", model="bartmachine", options="").rc == 301


def test_stopping_a_fit(stata):
    """Break: the plugin looks at Stata's flag while the engine works, ends the call and gives return code 1, as Stata does after Break"""
    stata.set_data(small_data())
    long = f"num_trees(200) num_samples(200000) num_chains(1) threads({THREADS}) nolog"
    stata.state.break_at_poll = 3
    result = stata.call("fit", depvar="y", indepvars="a b", factorvars="", options=long)
    assert result.rc == 1 and "Break" in result.error
    assert not host.model_names()
    # and the next command works
    stata.state.break_at_poll = 0
    stata.ok("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL)


def test_progress_is_shown_and_polls(stata):
    stata.set_data(small_data())
    result = stata.ok("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL.replace(" nolog", ""))
    assert result.shown.startswith(".") and result.shown.count(".") == 10 and result.shown.endswith("\n")
    assert stata.state.polls > 0
    result = stata.ok("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL)
    assert result.shown == ""


def test_an_unknown_command_is_an_error(stata):
    result = stata.call("nosuch")
    assert result.rc == 198 and "different versions" in result.error


def test_an_update_needs_a_restart(stata):
    """After net install the plugin in memory is that of before: the ado files notice"""
    assert host.plugin_call({}, [], "version", "9.9.9") == 498
    assert "restart Stata" in "".join(host.state.errors)


# ---- Postestimation


def test_importance(regression):
    regression.ok("var_props", model="bartmachine", options="")
    values, rows, cols = regression.matrix("m_importance")
    assert rows == FEATURES and cols == ["proportion"]
    assert [v[0] for v in values] == regression.matrix("m_inclusion")[0][0]
    regression.ok("var_props", model="bartmachine", options="type(trees)")
    assert [v[0] for v in regression.matrix("m_importance")[0]] != [v[0] for v in values]
    regression.ok("var_props", model="bartmachine", options="type(splits)")
    assert regression.matrix("m_importance")[0] == values
    for bad in ("num_trees(5)", "type(leaves)", "num_replicates(2)"):
        assert regression.call("var_props", model="bartmachine", options=bad).rc == 198, bad
    assert regression.call("importance", model="bartmachine", options=f"num_replicates(2) splitprobs {REFIT}").rc == 198
    result = regression.ok("importance", model="bartmachine", options=f"num_replicates(3) num_trees(5) type(trees) {REFIT}")
    values, rows, cols = regression.matrix("m_importance")
    assert rows == FEATURES and cols == ["mean", "sd"] and result.macros["replicated"] == "1"
    assert math.isclose(sum(v[0] for v in values), 1.0) and all(v[1] >= 0 for v in values)
    regression.ok("importance", model="bartmachine", options=f"num_trees(5) {REFIT}")  # R's 5 models
    by_default = regression.matrix("m_importance")[0]
    regression.ok("importance", model="bartmachine", options=f"num_replicates(5) type(splits) num_trees(5) {REFIT}")
    assert regression.matrix("m_importance")[0] == by_default
    result = regression.call("importance", model="bartmachine", options=f"num_replicates(1) {REFIT}")
    assert result.rc == 198 and "at least 2" in result.error


def test_interactions(regression):
    result = regression.ok("interactions", model="bartmachine", options="")
    values, rows, cols = regression.matrix("m_mean")
    assert rows == FEATURES and cols == FEATURES and result.macros["replicated"] == "0"
    assert all(v is not None and v == int(v) for row in values for v in row)
    result = regression.ok("interactions", model="bartmachine", options=f"num_replicates(2) {REFIT}")
    mean, sd = regression.matrix("m_mean")[0], regression.matrix("m_sd")[0]
    assert result.macros["replicated"] == "1"
    assert mean[0][0] is not None and mean[1][0] is None and sd[4][0] is None  # the upper triangle; the rest is missing


def test_select(regression):
    # without the sparse prior (the default since engine 2.3.0), which with 5 trees and 2 replicates leaves the strong feature a unchosen too often
    result = regression.ok("select", model="bartmachine", options=f"num_replicates(2) num_permutations(19) num_trees(5) alpha(0.05) nosparse {REFIT}")
    values, rows, cols = regression.matrix("m_select")
    assert rows == FEATURES and cols == ["proportion", "local_cutoff", "global_max_cutoff", "global_se_cutoff", "local", "global_max", "global_se"]
    assert math.isclose(sum(v[0] for v in values), 1.0)
    for j, rule in ((4, "local"), (5, "global_max"), (6, "global_se")):
        assert [f for f, v in zip(FEATURES, values) if v[j] == 1.0] == result.macros[rule].split()
    assert set(result.macros["global_max"].split()) <= set(result.macros["local"].split())
    assert "a" in result.macros["local"].split()
    assert float(result.macros["global_max_cutoff"]) == values[0][2]
    assert "local rule:" in result.shown


def test_permutation_test(regression):
    result = regression.ok("permtest", vars="a", model="bartmachine", options=f"num_permutations(9) {REFIT}")
    assert result.macros["p"] == "0.1" and result.macros["num_permutations"] == "9" and result.macros["tested"] == "a"
    values, rows, cols = regression.matrix("m_permuted")
    assert len(values) == 9 and cols == ["fit"] and all(v[0] < float(result.macros["fit"]) for v in values)
    result = regression.ok("permtest", vars="", model="bartmachine", options=f"num_permutations(4) {REFIT}")
    assert result.macros["tested"] == "" and "all predictors" in result.shown
    result = regression.ok("permtest", vars="i.g b", model="bartmachine", options=f"num_permutations(4) {REFIT}")
    assert result.macros["tested"] == "g b"
    result = regression.call("permtest", vars="y", model="bartmachine", options=REFIT)
    assert result.rc == 198 and "not a predictor" in result.error


def test_cross_validation(regression):
    import numpy as np

    result = regression.ok("cv", model="bartmachine", options=f"k_cvs(1 3) num_trees_cvs(5 10) k_folds(3) generate(oof) {REFIT}")
    values, rows, cols = regression.matrix("m_cv")
    assert cols == ["k", "num_trees", "rmse"] and rows == ["point1", "point2", "point3", "point4"]
    assert [v[:2] for v in values] == [[1, 5], [1, 10], [3, 5], [3, 10]]
    import bartmachine

    y = np.array(regression.column("y"))
    for j, row in enumerate(values):  # the loss is the engine's RMSE (R's bits) of the out-of-fold predictions, which generate() keeps
        assert row[2] == bartmachine.regression_errors(y, regression.column(f"oof{j + 1}"))["rmse"]
    best = int(result.macros["best"])
    assert values[best - 1][2] == min(v[2] for v in values) == float(result.macros["best_loss"])
    assert result.macros["best_options"] == f"k({int(values[best - 1][0])}) num_trees({int(values[best - 1][1])})"
    assert (result.macros["loss"], result.macros["num_points"], result.macros["num_folds"]) == ("rmse", "4", "3")
    # folds from a variable; without a grid, the model's own options
    regression.set_data({**small_data(), "fold": [1 + i % 2 for i in range(70)]})
    result = regression.ok("cv", model="bartmachine", options=f"folds_vec(fold) {REFIT}")
    values, rows, cols = regression.matrix("m_cv")
    assert cols == ["rmse"] and len(values) == 1 and result.macros["num_folds"] == "2"
    regression.set_data({**small_data(), "fold": [0.5] * 70})
    assert regression.call("cv", model="bartmachine", options=f"folds_vec(fold) {REFIT}").rc == 198
    assert regression.call("cv", model="bartmachine", options=f"folds_vec(nosuch) {REFIT}").rc == 111
    assert regression.call("cv", model="bartmachine", options=f"k_cvs() {REFIT}").rc == 198


def test_cross_validation_of_a_classification(classification):
    result = classification.ok("cv", model="bartmachine", options=f"k_cvs(2) k_folds(2) loss_function(misclassification) generate(p) {REFIT}")
    values, _, cols = classification.matrix("m_cv")
    assert cols == ["k", "misclassification"] and result.macros["loss"] == "misclassification"
    import bartmachine
    import numpy as np

    p, c = classification.column("p1"), classification.column("c")
    share = bartmachine.classification_errors(np.array(c) == 1.0, p)["misclassification_error"]
    assert share == sum((a > 0.5) != (b == 1.0) for a, b in zip(p, c)) / 70 and values[0][1] == round(share, 3)  # rounded as R's k_fold_cv()
    assert values[0][1] < 0.4
    # R's errors and the counts of its confusion matrix, with another threshold; the default loss is R's, the Brier score
    result = classification.ok("cv", model="bartmachine", options=f"k_cvs(2) k_folds(2) prob_rule_class(0.3) {REFIT}")
    expected = bartmachine.classification_errors(np.array(c) == 1.0, p, 0.3)
    errors, _, names = classification.matrix("m_errors")
    assert names == ["misclassification_error", "brier_score", "log_loss"] and errors[0][1:] == [expected["brier_score"], expected["log_loss"]]
    assert errors[0][0] == round(expected["misclassification_error"], 3) and result.macros["loss"] == "brier"
    assert [row[:2] for row in classification.matrix("m_confusion")[0][:2]] == expected["counts"].tolist()


def test_predict_average_is_the_engines(regression):
    """predict, average(names): the engine's average of the models' posterior means (R's predict() of a bartMachineArr)"""
    import bartmachine
    import numpy as np

    regression.ok("predict", newvars="one", model="bartmachine", options="", clevel="95")
    regression.ok("predict", newvars="twice", model="bartmachine", options="average(bartmachine bartmachine)", clevel="95")
    assert regression.column("twice") == regression.column("one")
    regression.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL.replace("seed(3)", "seed(99)") + " name(other)")
    regression.ok("predict", newvars="both", model="bartmachine", options="average(bartmachine other)", clevel="95")
    first, other = host.model("bartmachine"), host.model("other")
    data = small_data()
    X = {"a": np.array(data["a"]), "b": np.array(data["b"]), "g": data["g"]}
    assert regression.column("both") == bartmachine.predict_bart_machine_arr([first, other], X).tolist()
    assert regression.column("both") != regression.column("one")
    # other predictors, a classification, or another kind of prediction are refused
    regression.ok("fit", depvar="y", indepvars="a b", factorvars="", options=SMALL + " name(fewer)")
    assert regression.call("predict", newvars="x1", model="bartmachine", options="average(bartmachine fewer)", clevel="95").rc != 0
    regression.ok("fit", depvar="c", indepvars="a b g", factorvars="g", options="classification " + SMALL + " name(cls)")
    assert regression.call("predict", newvars="x2", model="bartmachine", options="average(bartmachine cls)", clevel="95").rc == 198
    assert regression.call("predict", newvars="x3 x4", model="bartmachine", options="credible average(other)", clevel="95").rc == 198
    assert regression.call("predict", newvars="x5", model="bartmachine", options="average(nosuch)", clevel="95").rc == 301


def test_errors_are_those_of_the_engine(regression):
    """bart_predict_for_test_data: R's names, the engine's numbers, =="""
    import bartmachine
    import numpy as np

    regression.ok("predict", newvars="yhat", model="bartmachine", options="", clevel="95")
    y, yhat = regression.column("y"), regression.column("yhat")
    result = regression.ok("errors", varlist="y yhat", options="")
    expected = bartmachine.regression_errors(y, yhat)
    assert result.macros["classification"] == "0" and result.macros["n"] == "70"
    assert {name: float(result.macros[name]) for name in expected} == expected
    assert "PseudoRsq" in result.shown
    # a classification: the probability of positive(); prob_rule_class() moves the threshold, the counts are actual by predicted, that class first
    p = [0.1 + 0.8 * (i % 7) / 6 for i in range(70)]
    c = [1.0 if i % 3 else 2.0 for i in range(70)]
    regression.set_data({**small_data(), "p": p, "cls": c})
    for rule in (0.5, 0.7):
        result = regression.ok("errors", varlist="cls p", options=f"classification positive(1) prob_rule_class({rule})", m_counts="__counts")
        expected = bartmachine.classification_errors(np.array(c) == 1.0, p, prob_rule_class=rule)
        assert [float(result.macros[k]) for k in ("misclassification_error", "brier_score", "log_loss")] == [
            expected[k] for k in ("misclassification_error", "brier_score", "log_loss")]
        assert regression.matrix("m_counts")[0] == expected["counts"].tolist()
    assert regression.call("errors", varlist="y yhat p", options="").rc == 198
    assert regression.call("errors", varlist="y yhat", options="prob_rule_class(0.5)").rc == 198
    assert regression.call("errors", varlist="cls p", options="classification prob_rule_class(2)").rc == 198


def test_cross_validation_with_pairs_of_nu_and_q(regression):
    """nu_q_cvs() pairs nu and q, as R's nu_q_cvs: the points are every k with every pair (then num_trees), in R's order"""
    import bartmachine
    import numpy as np

    result = regression.ok("cv", model="bartmachine", options=f"k_cvs(1 3) nu_q_cvs(3 0.9 10 0.75) num_trees_cvs(5 10) k_folds(3) {REFIT}")
    values, rows, cols = regression.matrix("m_cv")
    assert cols == ["k", "nu", "q", "num_trees", "rmse"] and len(rows) == 8
    assert [v[:4] for v in values] == [[k, nu, q, m] for k in (1, 3) for nu, q in ((3, 0.9), (10, 0.75)) for m in (5, 10)]
    assert result.macros["best_options"].startswith("k(") and " nu(" in result.macros["best_options"] and " q(" in result.macros["best_options"]
    # the same out-of-fold errors as the Python package with these points
    data = small_data()
    X = {"a": np.array(data["a"]), "b": np.array(data["b"]), "g": data["g"]}
    points = [{"k": k, "nu": nu, "q": q, "num_trees": m} for k in (1, 3) for nu, q in ((3, 0.9), (10, 0.75)) for m in (5, 10)]
    cv = bartmachine.k_fold_cv(X, np.array(data["y"]), points, k_folds=3, num_threads=THREADS, num_burn_in=20, num_samples=40, num_chains=2, seed=3)
    assert [v[4] for v in values] == [bartmachine.regression_errors(data["y"], column)["rmse"] for column in cv.predictions.T]
    for bad in ("nu_q_cvs(3 0.9 10)", "nu_q_cvs(3 0.9) nu_cvs(3)", "nu_q_cvs(3 0.9) q_cvs(0.9)", "loss_function(brier)"):
        assert regression.call("cv", model="bartmachine", options=f"{bad} k_folds(3) {REFIT}").rc == 198, bad


def test_cross_validation_of_a_classification_by_brier_score_and_log_loss(classification):
    import bartmachine
    import numpy as np

    for loss in ("brier", "log"):
        result = classification.ok("cv", model="bartmachine", options=f"k_cvs(1 2) k_folds(2) loss_function({loss}) generate(p{loss}) {REFIT}")
        values, _, cols = classification.matrix("m_cv")
        assert cols == ["k", loss] and result.macros["loss"] == loss
        target = (np.array(classification.column("c")) == 1.0).astype(float)
        for j, row in enumerate(values):
            p = np.array(classification.column(f"p{loss}{j + 1}"))
            # the engine's (R's bits), which agree with the definitions
            assert row[1] == bartmachine.classification_errors(target, p)["brier_score" if loss == "brier" else "log_loss"]
            if loss == "brier":
                assert np.isclose(row[1], np.mean((p - target) ** 2), rtol=1e-12, atol=0)
            else:
                q = np.clip(p, 1e-15, 1 - 1e-15)
                assert np.isclose(row[1], -np.mean(target * np.log(q) + (1 - target) * np.log(1 - q)), rtol=1e-12, atol=0)
    assert classification.call("cv", model="bartmachine", options=f"loss_function(rmse) k_folds(2) {REFIT}").rc == 198


def test_rmse_by_number_of_trees(regression):
    result = regression.ok("rmse", model="bartmachine", options=f"num_trees(5 10) num_replicates(2) holdout_share(0.4) {REFIT}")
    values, rows, cols = regression.matrix("m_rmse")
    assert rows == ["replicate1", "replicate2"] and cols == ["trees5", "trees10"]
    assert all(0 < v < 5 for row in values for v in row)
    assert (result.macros["treecounts"], result.macros["insample"]) == ("5 10", "0")
    result = regression.ok("rmse", model="bartmachine", options=f"num_trees(5) num_replicates(2) in_sample {REFIT}")
    assert result.macros["insample"] == "1"
    result = regression.call("rmse", model="bartmachine", options=f"trees(5) {REFIT}")
    assert result.rc == 198 and "option trees() not allowed" in result.error
    regression.ok("fit", depvar="c", indepvars="a b g", factorvars="g", options="classification name(cls) " + SMALL)
    assert regression.call("rmse", model="cls", options=REFIT).rc == 198


def test_partial_dependence(regression):
    import bartmachine
    import numpy as np

    result = regression.ok("pd", feature="a", model="bartmachine", options=f"threads({THREADS})", clevel="95")
    values, rows, cols = regression.matrix("m_pd")
    assert cols == ["value", "mean", "lower", "upper"] and result.macros["num_values"] == "11" and result.macros["feature_out"] == "a"
    a = np.array(regression.column("a"))
    assert [v[0] for v in values] == np.unique(np.quantile(a, bartmachine.plots.PD_QUANTILES)).tolist()
    assert all(v[2] <= v[1] <= v[3] for v in values)
    assert values[-1][1] - values[0][1] > 2  # y = 4 a + ...
    # at given values, with another level: the means are those of the draws of the Python package
    result = regression.ok("pd", feature="a", model="bartmachine", options=f"values(0.2 0.8) level(80) threads({THREADS})", clevel="95")
    values = regression.matrix("m_pd")[0]
    data = small_data()
    X = {"a": np.array(data["a"]), "b": np.array(data["b"]), "g": data["g"]}
    draws = host.model("bartmachine").pd_plot(X, "a", [0.2, 0.8], plot=False, num_threads=THREADS).averages
    assert [v[0] for v in values] == [0.2, 0.8] and result.macros["level"] == "80"
    assert np.allclose([v[1] for v in values], draws.mean(axis=1), rtol=1e-12)
    # an indicator of a factor's level
    regression.ok("pd", feature="g_w", model="bartmachine", options=f"threads({THREADS})", clevel="95")
    values = regression.matrix("m_pd")[0]
    assert [v[0] for v in values] == [0.0, 1.0] and values[1][1] > values[0][1]
    result = regression.call("pd", feature="g", model="bartmachine", options="", clevel="95")
    assert result.rc == 198 and "g_u g_v g_w" in result.error
    assert regression.call("pd", feature="a b", model="bartmachine", options="", clevel="95").rc == 198


def test_save_and_use(classification, tmp_path):
    stata = classification
    stata.ok("predict", newvars="p", model="bartmachine", options=f"threads({THREADS})", clevel="95")
    stata.ok("predict", newvars="k", model="bartmachine", options=f"class threads({THREADS})", clevel="95")
    path = tmp_path / "model.bart"
    stata.ok("save", file=str(path), model="bartmachine", options="")
    result = stata.call("save", file=str(path), model="bartmachine", options="")
    assert result.rc == 602 and "replace" in result.error
    stata.ok("save", file=str(path), model="bartmachine", options="replace")
    beside = json.loads((tmp_path / "model.bart.json").read_text(encoding="utf-8"))
    assert beside["classes"] == [0.0, 1.0] and beside["depvar"] == "c" and beside["indepvars"] == ["a", "b", "g"]
    assert beside["factorvars"] == ["g"] and beside["options"]["num_trees"] == 10 and beside["classification"] is True
    # the model file itself is the engine's, which every language reads
    import bartmachine

    assert bartmachine.bart_machine_load(path).to_bytes() == path.read_bytes()

    stata.ok("drop", names="_all", model="")
    result = stata.ok("use", file=str(path), options="name(back)")
    assert (result.macros["name"], result.macros["class0"], result.macros["class1"], result.macros["depvar_out"]) == ("back", "0", "1", "c")
    assert result.macros["n"] == "70" and "no classes" not in result.shown
    stata.ok("predict", newvars="p2", model="back", options=f"threads({THREADS})", clevel="95")
    stata.ok("predict", newvars="k2", model="back", options=f"class threads({THREADS})", clevel="95")
    assert stata.column("p2") == stata.column("p") and stata.column("k2") == stata.column("k")
    # the commands that fit again work from a model of a file, with the options of its fit
    stata.ok("permtest", vars="a", model="back", options=f"num_permutations(3) {REFIT}")
    result = stata.call("plot_convergence", model="back", options="", clevel="95")
    assert result.rc == 198 and "no record of its sampler" in result.error

    # without the JSON file (a model of another language): the file has the classes, and the response is given
    result = stata.call("use", file=str(path), options="classes(1 0)")
    assert result.rc == 198 and "in the other order" in result.error
    (tmp_path / "model.bart.json").unlink()
    result = stata.ok("use", file=str(tmp_path / "model"), options="")
    assert (result.macros["class0"], result.macros["class1"]) == ("0", "1") and "no classes" not in result.shown
    result = stata.call("use", file=str(path), options="classes(1 0)")
    assert result.rc == 198 and 'the classes of the model are "1", whose probability it predicts, and "0"' in result.error and "in the other order" in result.error
    assert stata.call("use", file=str(path), options="classes(2 3)").rc == 198
    # classes that are not numbers, as of a model from Python: their values are given, and the output says which is which
    model = bartmachine.bart_machine_load(path)
    named = tmp_path / "named.bart"
    named.write_bytes(bartmachine.from_bytes(model.to_bytes(2), classes=["no", "yes"]).to_bytes())
    result = stata.ok("use", file=str(named), options="")
    assert result.macros["class1"] == "." and 'the classes of the file are "no" and "yes"' in result.shown
    assert stata.call("predict", newvars="k3", model="bartmachine", options="class", clevel="95").rc == 198
    assert '1 the class "yes", whose probability is predicted' in stata.ok("use", file=str(named), options="classes(0 1)").shown
    stata.ok("predict", newvars="k4", model="bartmachine", options=f"class threads({THREADS})", clevel="95")
    assert stata.column("k4") == stata.column("k")
    stata.ok("save", file=str(tmp_path / "named_again.bart"), model="bartmachine", options="")
    assert (tmp_path / "named_again.bart").read_bytes() == named.read_bytes()
    result = stata.ok("use", file=str(path), options="")
    result = stata.call("permtest", vars="", model="bartmachine", options=REFIT)
    assert result.rc == 198 and "depvar()" in result.error
    stata.ok("use", file=str(path), options="classes(0 1) depvar(c)")
    stata.ok("predict", newvars="k3", model="bartmachine", options=f"class threads({THREADS})", clevel="95")
    assert stata.column("k3") == stata.column("k")
    stata.ok("permtest", vars="", model="bartmachine", options=f"num_permutations(3) num_trees(5) num_burn_in(10) num_samples(20) {REFIT}")

    assert stata.call("use", file=str(tmp_path / "nosuch.bart"), options="").rc == 601
    (tmp_path / "bad.bart").write_bytes(b"not a model")
    assert stata.call("use", file=str(tmp_path / "bad.bart"), options="").rc == 610
    assert stata.call("use", file=str(path), options="classes(1 1)").rc == 198


def test_draws(classification, tmp_path):
    stata = classification
    stata.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL + " name(reg)")
    result = stata.ok("sigsqs", file=str(tmp_path / "s.csv"), model="reg", options="")
    table = read(tmp_path / "s.csv")
    assert result.macros["num_draws"] == "40" and table["draw"] == list(range(1, 41))
    assert table["sigsq"] == host.model("reg").get_sigsqs().tolist()
    assert stata.call("sigsqs", file=str(tmp_path / "s.csv"), model="reg", options="").rc == 602
    stata.ok("var_counts", file=str(tmp_path / "s.csv"), model="reg", options="replace")
    assert list(read(tmp_path / "s.csv", int)) == ["draw"] + FEATURES
    assert stata.call("sigsqs", file=str(tmp_path / "c.csv"), model="bartmachine", options="").rc == 198
    assert stata.call("draws", file=str(tmp_path / "c.csv"), model="bartmachine", options="").rc == 198
    assert stata.call("draws", file=str(tmp_path / "c.csv"), model="bartmachine", options="concentrations effects").rc == 198
    assert stata.call("linear_part", file=str(tmp_path / "c.csv"), model="bartmachine", options="").rc == 198
    assert stata.call("cutpoints", file=str(tmp_path / "c.csv"), model="bartmachine", options="").rc == 198


def test_options_with_lists_reach_the_engine(stata):
    stata.set_data(small_data())
    result = stata.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL + " cov_prior_vec(5 1 1) mh_prob_steps(2 2 5) s_sq_y(var) interaction_constraints(a g, b)")
    assert result.macros["features"].split() == FEATURES
    stata.ok("interactions", model="bartmachine", options="")
    counts = stata.matrix("m_mean")[0]
    assert counts[0][1] == 0 and counts[1][2] == 0  # a and b, and b and g, may not interact
    result = stata.call("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL + " cov_prior_vec(5 1)")
    assert result.rc == 198 and result.error.startswith("bartmachine: ")


# ---- bart_machine_build_info


def test_setup(stata):
    import bartmachine

    result = stata.ok("setup")
    assert result.macros["setup_version"] == host.VERSION and result.macros["setup_engine"] == bartmachine.engine_version()


def test_the_choice_of_a_gpu(stata):
    assert stata.ok("set_gpu", names="off").macros["gpu_status"] == "CPU (no GPU was asked for)"
    assert stata.ok("set_gpu", names="").macros["gpu_status"]
    assert stata.ok("gpu_status").macros["gpu_status"]
    assert int(stata.ok("gpu_devices").macros["num_gpus"]) >= 0
    result = stata.call("set_gpu", names="cuda")
    assert result.rc != 0 and "gpu must be auto, off" in result.error
    stata.ok("set_gpu", names="off")
