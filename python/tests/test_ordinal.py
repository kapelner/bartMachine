"""What is done with many ordinal models (cross-validation, the covariate test, importance, selection) and their partial dependence, against what R gives
(bindings/reference/ordinal, make_ordinal_reference.R): every number with ==, with 2 threads as there"""
import contextlib
import io

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE
from test_diagnostics import values_file
from test_extended import LEVEL, LEVELS, OPTIONS, X

FOLDER = REFERENCE / "ordinal"
MODELS = {"plain": {}, "mixed": {"linear_covariates": "x2", "random_intercepts": "g"}, "cloglog": {"ordinal_link": "cloglog"}}
SMALL = {name: value for name, value in OPTIONS.items() if name != "num_trees"}
NINE = {name: values[:9] for name, values in X.items()}
RULES = ("local", "global_max", "global_se")


@pytest.fixture(scope="module", params=MODELS)
def name(request):
    return request.param


@pytest.fixture(scope="module")
def want(name):
    return values_file(FOLDER / f"{name}.txt")


@pytest.fixture(scope="module")
def given(name):
    return {**SMALL, **MODELS[name], "levels": LEVELS, "num_threads": 2}


def equal(want, got):
    np.testing.assert_array_equal(np.asarray(want, dtype=float).ravel(), np.asarray(got, dtype=float).ravel(order="F"))


def test_k_fold_cv(want, given):
    for threads in (1, 2):
        r = bartmachine.k_fold_cv(X, LEVEL, k_folds=3, num_trees=10, **{**given, "num_threads": threads})
        equal(want["k_fold.phat"], r.predictions)
        equal(want["k_fold.folds"], r.folds + 1)
        equal(want["k_fold.y_hat"], r.predictions[:, :, 0].argmax(axis=1))
        equal(want["k_fold.confusion_matrix"], r.confusion_matrix[0])
        for what in ("misclassification_error", "ranked_probability_score", "brier_score", "log_loss"):
            equal(want["k_fold." + what], r.errors[what])
        equal(r.oos_error, r.errors["ranked_probability_score"])
        assert r.best == 0 and r.confusion_labels == ("low", "mid", "high")
    grid = bartmachine.k_fold_cv(X, LEVEL, {"num_trees": [5, 10], "alpha": [0.95]}, k_folds=3, loss_function="log", **given)
    equal(want["k_fold.phat"], grid.predictions[:, :, 1])
    equal(grid.oos_error, grid.errors["log_loss"])


def test_bart_machine_cv(name, want, given):
    texts, at = {}, None
    for line in (FOLDER / "messages.txt").read_text().splitlines():
        if line.startswith("== "):
            texts[at := line[3:]] = []
        else:
            texts[at].append(line)
    cv = dict(num_trees_cvs=[5, 10], k_folds=3, **({} if name == "cloglog" else {"k_cvs": [1, 2]}))
    more = dict(alpha_cvs=[0.95, 0.5], num_cuts_cvs=[None, 20])
    flags = dict(sparse_cvs=[True, False], **({} if name == "cloglog" else {"sample_k_cvs": [False, True]}))
    for what, extra in {"cv": {}, "cv_more": {**more, "cv_chain_share": 0.5, "loss_function": "log"}, "random": {"search": "random", "search_budget": 4},
                        "halving": {"search": "halving", "search_budget": 4}, "bayesopt": {"search": "bayesopt", "search_budget": 4}, "cv_flags": flags}.items():
        r = bartmachine.bart_machine_cv(X, LEVEL, **cv, **extra, **given)
        assert isinstance(r.model, bartmachine.ExtendedModel) and r.model.ordinal and r.model.classes == LEVELS
        equal(want[what + ".folds"], r.folds + 1)
        equal(want[what + ".prediction"], r.model.predict(NINE, num_threads=2)["class_probs"])
        for column, values in {**r.cv_stats, **{"trial_" + c: v for c, v in (r.cv_trials or {}).items()}}.items():
            if f"{what}.{column}" in want:
                equal(want[f"{what}.{column}"], values)
    for what, extra in {"cv": {}, "cv_random": {**more, "search": "random", "search_budget": 3}, "cv_flags": flags}.items():
        said = io.StringIO()
        with contextlib.redirect_stdout(said):
            bartmachine.bart_machine_cv(X, LEVEL, verbose=True, **cv, **extra, **given)
        assert [line for line in said.getvalue().splitlines() if line.startswith("  bartMachine CV")] == texts[f"{name}.{what}"]


def test_cov_importance_test(name, want, given):
    tests = {"x1": ("x1", 5, None), "all": (None, 5, None), "stop": ("x1" if name == "mixed" else ["x1", "x2"], 19, 0.15)}
    if name == "mixed":
        tests.update(linear=("x2", 5, None), groups=("g", 5, None))
    for what, (covariates, num_permutations, stop_alpha) in tests.items():
        for threads in (1, 2):
            t = bartmachine.cov_importance_test(X, LEVEL, covariates, num_permutations=num_permutations, stop_alpha=stop_alpha, num_trees=10,
                                                **{**given, "num_threads": threads})
            equal(want[f"test_{what}.fit"], t.fit)
            equal(want[f"test_{what}.permuted_fits"], t.permuted_fits)
            equal(want[f"test_{what}.p_value"], t.p_value)
    assert t.ordinal and "Ranked Probability Scores" in t.figure().description[0]["panels"][0]["title"]


def test_pd_plot(name, want, given):
    model = bartmachine.bart_machine_ordinal(X, LEVEL, num_trees=10, **given)
    for what, j in {"pd": "x1", **({"pd_linear": "x2"} if name == "mixed" else {})}.items():
        for m in (model, bartmachine.from_bytes(model.to_bytes())):
            pd = m.pd_plot(X, j, want[what + ".values"], plot=False, num_threads=2)
            assert pd.averages.shape == (3, 100, 3) and pd.figure is None
            equal(want[what + ".averages"], pd.averages)
            equal(want[what + ".latent"], pd.latent)
    figure = model.pd_plot(X, "x1", [0.2, 0.8]).figure
    assert [panel["title"] for panel in figure.description[0]["panels"]] == LEVELS
    with pytest.raises(ValueError, match="g"):
        model.pd_plot(X, "g", [0.2])


def test_importance_interactions_and_selection(name, want, given):
    r = bartmachine.investigate_var_importance(X, LEVEL, num_replicates=3, num_trees=5, **given)
    assert r.features == (["x1"] if name == "mixed" else ["x1", "x2", "g_a", "g_b", "g_c"])
    equal(want["inclusion"], r.proportions)
    equal(want["inclusion_trees"], bartmachine.investigate_var_importance(X, LEVEL, num_replicates=3, num_trees=5, type="trees", **given).proportions)
    r.figure()
    r = bartmachine.interaction_investigator(X, LEVEL, num_replicates=3, num_trees=5, **given)
    equal(want["interactions.mean"], r.mean)
    equal(want["interactions.sd"], r.sd)
    options = {"num_trees": 10, **{key: value for key, value in given.items() if key != "num_threads"}}
    r = bartmachine.var_selection_by_permute(X, LEVEL, num_replicates=2, num_permutations=19, num_trees=5, num_threads=2, options=options)
    equal(want["select.inclusion"], list(r.inclusion_proportions.values()))
    chosen = np.array(want["select.chosen"]).reshape(3, -1)
    for m, rule in enumerate((r.local, r.global_max, r.global_se)):
        assert set(rule) == {feature for feature, yes in zip(r.inclusion_proportions, chosen[m]) if yes}
    r = bartmachine.var_selection_by_permute_cv(X, LEVEL, k_folds=3, num_replicates=2, num_permutations=19, num_trees=5, num_trees_final=10, num_threads=2, options=options)
    equal(want["selection.error_by_method"], np.column_stack([r.error_by_method[rule] for rule in RULES]))
    assert r.best_method == RULES[int(want["selection.best_method"][0])]
    assert r.important_vars_cv == [list(r.inclusion_proportions)[int(j)] for j in want["selection.important_vars_cv"]]


def test_an_ordered_categorical_needs_no_levels():
    pd = pytest.importorskip("pandas")
    y = pd.Series(pd.Categorical(LEVEL, categories=LEVELS, ordered=True))
    options = dict(num_trees=5, num_threads=2, **SMALL)
    np.testing.assert_array_equal(bartmachine.k_fold_cv(X, y, k_folds=2, **options).predictions, bartmachine.k_fold_cv(X, LEVEL, k_folds=2, levels=LEVELS, **options).predictions)
    assert bartmachine.cov_importance_test(X, y, "x1", num_permutations=2, **options).ordinal


def test_errors():
    options = dict(num_trees=5, **SMALL)
    with pytest.raises(TypeError, match="levels"):
        bartmachine.k_fold_cv(X, LEVEL == "low", ordinal_link="cloglog", **options)
    with pytest.raises(ValueError, match="classification"):
        bartmachine.k_fold_cv(X, LEVEL, levels=LEVELS, classification=True, **options)
    with pytest.raises(ValueError, match="nu and q"):
        bartmachine.k_fold_cv(X, LEVEL, {"nu": [3]}, levels=LEVELS, **options)
    with pytest.raises(ValueError, match="for ordinal responses"):
        bartmachine.k_fold_cv(X, LEVEL == "low", loss_function="rps", **options)
    with pytest.raises(ValueError, match="k has no effect"):
        bartmachine.bart_machine_cv(X, LEVEL, levels=LEVELS, ordinal_link="cloglog", k_cvs=[1, 2], **SMALL)
    with pytest.raises(ValueError, match="regression"):
        bartmachine.bart_machine_cv(X, LEVEL, levels=LEVELS, nu_q_cvs=[(3, 0.9)], **SMALL)
    with pytest.raises(ValueError, match="ordinal"):
        bartmachine.bart_machine_extended(X, (LEVEL == "low").astype(float), linear_covariates="x2", **options).pd_plot(X, "x1", [0.5])
    with pytest.raises(bartmachine.Interrupted):
        bartmachine.cov_importance_test(X, LEVEL, levels=LEVELS, progress=lambda share: False, **options)
