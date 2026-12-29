"""What is done with many ordinal models, and their partial dependence, against what R gives (bindings/reference/ordinal, make_ordinal_reference.R): every number that the
commands give with ==, whatever the number of threads"""
import pytest

import host
from conftest import REFERENCE
from test_diagnostics import column_of, same, values_file
from test_extended import DATA, LABELS
from test_studies import RULES, by_columns, check_cv

FOLDER = REFERENCE / "ordinal"
SAMPLER = "num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog"
CASES = {"plain": "ordinal", "mixed": "ordinal linear_covariates(x2) random_intercepts(g)", "cloglog": "ordinal ordinal_link(cloglog)"}
MORE = "alpha_cvs(0.95 0.5) num_cuts_cvs(0 20)"
VARIABLES = dict(depvar="level", indepvars="x1 x2 g", factorvars="g")


def texts():
    parts = ("\n" + (FOLDER / "messages.txt").read_text(encoding="utf-8")).split("\n== ")[1:]
    return {name: text.strip("\n") for name, text in (part.split("\n", 1) for part in parts)}


def fit(stata, name, extra=""):
    stata.set_data(DATA, LABELS)
    return stata.ok("fit", **VARIABLES, options=f"{CASES[name]} num_trees(10) {SAMPLER} threads(2) {extra}")


def fit_cv(stata, name, extra):
    grid = "num_trees_cvs(5 10) k_folds(3)" + ("" if name == "cloglog" else " k_cvs(1 2)")
    stata.set_data(DATA, LABELS)
    return stata.ok("fit_cv", **VARIABLES, options=f"{CASES[name]} {grid} {SAMPLER} threads(2) {extra}")


def predicted(stata, count, options):
    names = [f"v{j}" for j in range(count)]
    stata.ok("predict", newvars=" ".join(names), model="bartmachine", options=options, clevel="95")
    return [stata.column(v) for v in names]


@pytest.mark.parametrize("name", CASES)
def test_k_fold_cv_is_rs(stata, name):
    want = values_file(FOLDER / f"{name}.txt")
    fit(stata, name)
    for threads in (1, 2):
        stata.set_data(DATA, LABELS)
        result = stata.ok("cv", model="bartmachine", options=f"k_folds(3) generate(p) genfolds(fold) threads({threads}) nolog")
        assert [v for j in (1, 2, 3) for v in stata.column(f"p{j}")] == want["k_fold.phat"]
        assert same(stata.column("fold"), want["k_fold.folds"])
        values, _, cols = stata.matrix("m_errors")
        assert cols == ["misclassification_error", "ranked_probability_score", "brier_score", "log_loss"]
        for j, column in enumerate(cols):
            assert [values[0][j]] == want[f"k_fold.{column}"]
        values, rows, cols = stata.matrix("m_confusion")
        assert by_columns(values) == want["k_fold.confusion_matrix"]
        assert rows == ["p1_actual_low", "p1_actual_mid", "p1_actual_high", "p1_error"] and cols == ["predicted_low", "predicted_mid", "predicted_high", "error"]
        assert result.macros["loss"] == "rps" and [float(result.macros["best_loss"])] == want["k_fold.ranked_probability_score"]
    stata.set_data(DATA, LABELS)
    result = stata.ok("cv", model="bartmachine", options="num_trees_cvs(5 10) k_folds(3) generate(p) loss_function(log) threads(2) nolog")
    assert [v for j in (4, 5, 6) for v in stata.column(f"p{j}")] == want["k_fold.phat"]
    assert column_of(stata.matrix("m_cv")[0], 1)[1] == want["k_fold.log_loss"][0]


@pytest.mark.parametrize("name", CASES)
def test_bart_machine_cv_is_rs(stata, name):
    want = values_file(FOLDER / f"{name}.txt")
    flags = "sparse_cvs(1 0)" + ("" if name == "cloglog" else " sample_k_cvs(0 1)")
    for what in ("cv", "cv_more", "random", "halving", "bayesopt", "cv_flags"):
        extra = {"cv": "", "cv_flags": flags, "cv_more": f"{MORE} cv_chain_share(0.5) loss_function(log)"}.get(what, f"search({what}) search_budget(4)")
        result = fit_cv(stata, name, extra + " genfolds(fold)")
        assert result.macros["method"] == "ordinal"
        compared = check_cv(stata, what, want)
        assert [v for column in predicted(stata, 3, "pr") for v in column[:9]] == want[f"{what}.prediction"]
        assert compared == {key for key in want if key.startswith(what + ".")}
        if what == "cv":  # later commands fit it again with the chosen setting
            assert "nu(" not in result.macros["best_options"] and "num_trees(" in result.macros["best_options"]
            chosen = host.model("bartmachine").to_bytes()
            stata.set_data(DATA, LABELS)
            stata.ok("fit", **VARIABLES, options=f"{CASES[name]} {result.macros['best_options']} {SAMPLER} threads(2) name(again)")
            assert host.model("again").to_bytes() == chosen
    said = {what: fit_cv(stata, name, extra + " verbose").shown for what, extra in (("cv", ""), ("cv_random", f"{MORE} search(random) search_budget(3)"), ("cv_flags", flags))}
    for what, shown in said.items():
        assert "\n".join(line for line in shown.split("\n") if line.startswith("  bartMachine CV")) == texts()[f"{name}.{what}"]


@pytest.mark.parametrize("name", CASES)
def test_the_covariate_test_is_rs(stata, name):
    want = values_file(FOLDER / f"{name}.txt")
    fit(stata, name)
    tests = {"x1": ("x1", "num_permutations(5)"), "all": ("", "num_permutations(5)"),
             "stop": ("x1" if name == "mixed" else "x1 x2", "num_permutations(19) stop_alpha(0.15)")}
    if name == "mixed":
        tests.update(linear=("x2", "num_permutations(5)"), groups=("i.g", "num_permutations(5)"))
    for what, (tested, options) in tests.items():
        for threads in (1, 2):
            result = stata.ok("permtest", vars=tested, model="bartmachine", options=f"{options} nolog threads({threads})")
            assert [float(result.macros["fit"])] == want[f"test_{what}.fit"] and [float(result.macros["p"])] == want[f"test_{what}.p_value"]
            assert column_of(stata.matrix("m_permuted")[0], 0) == want[f"test_{what}.permuted_fits"]
            assert "ranked probability score" in result.shown
    drawn = stata.draw("cov_importance_test")
    assert drawn.rc == 0 and drawn.commands


@pytest.mark.parametrize("name", CASES)
def test_partial_dependence_is_rs(stata, name):
    want = values_file(FOLDER / f"{name}.txt")
    fit(stata, name)
    for what, feature in [("pd", "x1")] + ([("pd_linear", "x2")] if name == "mixed" else []):
        at, draws = want[f"{what}.values"], 100
        drawn = stata.draw_pd(feature, f"values({' '.join(map(repr, at))}) threads(2)")
        assert drawn.rc == 0 and drawn.commands
        values, _, cols = stata.matrix("m_pd")
        assert cols == ["value", "mean", "lower", "upper", "class"] and column_of(values, 0) == at * 3
        assert column_of(values, 4) == [float(k) for k in (1, 2, 3) for _ in at]
        averages, v = want[f"{what}.averages"], len(at)
        for k in range(3):
            for i in range(v):
                mean = sum(averages[i + v * t + v * draws * k] for t in range(draws)) / draws
                assert abs(values[i + v * k][1] - mean) < 1e-12
        latent, _, cols = stata.matrix("m_latent")
        assert cols == ["value", "mean"] and column_of(latent, 0) == at
        assert all(abs(latent[i][1] - sum(want[f"{what}.latent"][i::v]) / draws) < 1e-12 for i in range(v))
    assert stata.call("pd", feature="g", model="bartmachine", options="noplot", clevel="95").rc == 198


@pytest.mark.parametrize("name", CASES)
def test_importance_and_selection_are_rs(stata, name):
    want = values_file(FOLDER / f"{name}.txt")
    fit(stata, name)
    features = ["x1"] if name == "mixed" else ["x1", "x2", "g_a", "g_b", "g_c"]
    p = len(features)
    for key, options in (("inclusion", ""), ("inclusion_trees", "type(trees)")):
        result = stata.ok("importance", model="bartmachine", options=f"num_replicates(3) num_trees(5) {options} threads(2) nolog")
        assert result.macros["features"].split() == features
        means = column_of(stata.matrix("m_importance")[0], 0)
        assert all(abs(means[j] - sum(want[key][3 * j:3 * j + 3]) / 3) < 1e-15 for j in range(p))
    stata.ok("interactions", model="bartmachine", options="num_replicates(3) num_trees(5) threads(2) nolog")
    for matrix, key in (("m_mean", "interactions.mean"), ("m_sd", "interactions.sd")):
        assert same(by_columns(stata.matrix(matrix)[0]), want[key])
    options = "num_replicates(2) num_permutations(19) num_trees(5) threads(2) nolog"
    result = stata.ok("select", model="bartmachine", options=options)
    values, _, _ = stata.matrix("m_select")
    assert column_of(values, 0) == want["select.inclusion"]
    assert [v for j in (4, 5, 6) for v in column_of(values, j)] == want["select.chosen"]
    assert result.macros["local"].split() == [f for f, chosen in zip(features, want["select.chosen"]) if chosen]
    for kind in ("investigate_var_importance", "interaction_investigator", "var_selection_by_permute"):
        drawn = stata.draw(kind)
        assert drawn.rc == 0 and drawn.commands
    result = stata.ok("select_cv", model="bartmachine", options=f"{options} k_folds(3) num_trees_final(10)")
    assert by_columns(stata.matrix("m_errors")[0]) == want["selection.error_by_method"]
    assert [RULES.index(result.macros["best_method"])] == want["selection.best_method"]
    assert [features.index(f) for f in result.macros["important_vars"].split()] == want["selection.important_vars_cv"]


def test_refusals(stata, tmp_path):
    fit(stata, "cloglog")

    def refused(command, part, **given):
        result = stata.call(command, model="bartmachine", **given)
        assert result.rc == 198 and part in result.error, result.error

    refused("cv", "no nu and q", options="nu_cvs(3) nolog")
    refused("cv", "loss_function() must be", options="loss_function(rmse) nolog")
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res")
    result = stata.call("permtest", vars="", model="loaded", options="nolog")
    assert result.rc == 198
    options = f"num_trees_cvs(5) {SAMPLER} threads(2)"
    for more, part in (("linear_covariates(x2)", "need option ordinal"), ("ordinal ordinal_link(cloglog) k_cvs(1 2)", "k has no effect"),
                       ("ordinal loss_function(rmse)", "loss_function() must be")):
        result = stata.call("fit_cv", **VARIABLES, options=f"{options} {more}")
        assert result.rc != 0 and part in result.error, result.error
    # the ranked probability score is for ordinal responses only
    result = stata.call("fit_cv", depvar="event", indepvars="x1 x2 g", factorvars="g", options=f"{options} classification loss_function(rps)")
    assert result.rc == 198 and "loss_function() must be" in result.error
