"""``summarize_posterior_via`` against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R): every number with ==, and R's two warnings"""
import warnings

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE
from test_diagnostics import same, values_file
from test_extended import OF, OPTIONS, X, Y

FOLDER = REFERENCE / "posterior_summary"
WANT = values_file(FOLDER / "numbers.txt")
WARNINGS = (FOLDER / "warnings.txt").read_text(encoding="utf-8").splitlines()
VIA = ("mean", "median", "mode")
ERRORS = ("L1_err", "L2_err", "rmse")
MODELS = {"upper": "quantile/upper.bart", "heteroskedastic": "extended/heteroskedastic.bart", "of_log": "extended/of_log.bart", "unreliable": "posterior_summary/unreliable.bart"}


def told(call):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        value = call()
    assert all(w.category is RuntimeWarning and w.filename == __file__ for w in caught)  # at the line of the user
    return value, [str(w.message) for w in caught]


@pytest.mark.parametrize("via", VIA)
def test_a_plain_model(regression, via):
    ref = regression
    model = bartmachine.bart_machine_load(REFERENCE / "regression" / "model.bart")
    for num_threads in (1, 3):
        assert same(model.predict(ref.X, summarize_posterior_via=via, num_threads=num_threads), WANT[f"regression.{via}"])
    test = model.bart_predict_for_test_data(ref.X, ref.y[::-1], summarize_posterior_via=via)
    assert same(test["y_hat"], WANT[f"regression.{via}"]) and all(same(test[what], WANT[f"test.{via}.{what}"]) for what in ERRORS)


@pytest.mark.parametrize("name", MODELS)
def test_models_with_additions(name):
    model = bartmachine.bart_machine_load(REFERENCE / MODELS[name])
    for via in VIA:
        r, said = told(lambda: model.predict(X, summarize_posterior_via=via))  # the warning comes without verbose
        assert same(r["y_hat"], WANT[f"{name}.{via}"]) and same(r["mean"], WANT[f"{name}.mean"])
        assert said == ([WARNINGS[0]] if (name, via) == ("unreliable", "mean") else [])
        assert ("unreliable_means" in r) == (via == "mean" and model.log_response)
        if name == "upper":
            test = model.bart_predict_for_test_data(X, Y[::-1], summarize_posterior_via=via)
            assert all(same(test[what], WANT[f"test_upper.{via}.{what}"]) for what in ("check_loss", "PseudoR1", "share_below"))
    if model.log_response:  # the held-out RMSE is that of the means
        bad, given = name == "unreliable", dict(new_data=X, new_y=OF["time"])
        values, said = told(lambda: model.summary_values(**given))
        assert said == WARNINGS[:bad] and values["unreliable_means"] == (WANT["unreliable_means"][0] if bad else 0) and isinstance(values["unreliable_means"], int)
        assert told(lambda: model.summary(**given))[1] == WARNINGS[:bad]
        assert told(lambda: bartmachine.plots.plot_y_vs_yhat(model, X, OF["time"], intervals="prediction"))[1] == WARNINGS[:bad]
    if name == "unreliable":
        assert same(told(lambda: model.predict(X))[0]["unreliable_means"], WANT["unreliable_means"])
        assert told(lambda: model.bart_machine_get_sd_posterior(X))[1] == []  # gives no means


def test_k_fold_cv():
    folds = np.arange(len(Y)) % 3
    noise = dict(heteroskedastic=True, num_variance_trees=5)
    cases = {"cv": (Y, {}), "cv_hetero": (Y, noise), "cv_log": (OF["time"], dict(response_transform="log")),
             "cv_unreliable": (OF["time"], dict(response_transform="log", variance_prior_sd=10, **noise))}
    for name, (y, given) in cases.items():
        for via in VIA:
            cv, said = told(lambda: bartmachine.k_fold_cv(X, y, k_folds=3, folds_vec=folds, summarize_posterior_via=via, **given, **OPTIONS))
            assert same(cv.predictions, WANT[f"{name}.{via}.y_hat"]) and all(same(cv.errors[what], WANT[f"{name}.{via}.{what}"]) for what in (*ERRORS, "PseudoRsq"))
            assert said == ([WARNINGS[1]] if (name, via) == ("cv_unreliable", "mean") else [])


def test_what_is_refused(classification):
    no = "is for regression: the predictions of this model are the posterior means of class probabilities"
    ref, y = classification, Y > np.median(Y)
    model = bartmachine.bart_machine_load(REFERENCE / "classification" / "model.bart")
    ordinal = bartmachine.bart_machine_load(REFERENCE / "extended" / "ordinal.bart")
    for call in (lambda: model.predict(ref.X, summarize_posterior_via="median"), lambda: ordinal.predict(X, summarize_posterior_via="mode"),
                 lambda: bartmachine.k_fold_cv(X, y, summarize_posterior_via="median", **OPTIONS)):
        with pytest.raises(ValueError, match=no):
            call()
    with pytest.raises(ValueError, match="must be .*mean.*median.*mode"):
        bartmachine.k_fold_cv(X, Y, summarize_posterior_via="average", **OPTIONS)
