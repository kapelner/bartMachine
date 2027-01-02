"""Quantile models (``quantile``) against what R gives (bindings/reference/quantile, make_quantile_reference.R): the bytes of the files, every number with ==, and R's
texts (with 2 threads, the build time masked)"""
import math
import pickle
import re

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE
from test_diagnostics import same, values_file
from test_extended import NEW, OF, OPTIONS, X, Y

FOLDER = REFERENCE / "quantile"
MODELS = {"upper": dict(quantile=0.8), "upper_k2": dict(quantile=0.8, k=2), "mixed": dict(quantile=0.3, linear_covariates="x2", random_intercepts="g")}
ERRORS = ("check_loss", "PseudoR1", "share_below")


def text_of(name):
    found = re.search(rf"^== {re.escape(name)}\n(.*?)(?=^== |\Z)", (FOLDER / "messages.txt").read_text(), re.M | re.S)
    assert found is not None
    return found.group(1)


@pytest.mark.parametrize("name", MODELS)
def test_the_models_are_rs(name, tmp_path):
    given, want, file = MODELS[name], values_file(FOLDER / f"{name}.txt"), (FOLDER / f"{name}.bart").read_bytes()
    fitted = bartmachine.bart_machine(X, Y, num_threads=2, **given, **OPTIONS)
    assert isinstance(fitted, bartmachine.ExtendedModel) and fitted.kind == "quantile"
    assert fitted.to_bytes() == file == bartmachine.bart_machine_extended(X, Y, num_threads=1, **given, **OPTIONS).to_bytes()
    fitted.bart_machine_save(tmp_path / "m.bart")
    loaded = bartmachine.bart_machine_load(tmp_path / "m.bart")
    assert loaded.to_bytes() == file and pickle.loads(pickle.dumps(fitted)).to_bytes() == file
    new = {**NEW, "g": [*NEW["g"][:9], "d"]} if name == "mixed" else NEW  # the reference's tenth row: a new group
    for model, state in ((fitted, "fit"), (loaded, "loaded")):
        assert model.quantile == given["quantile"]
        predicted = model.predict(new, keep_draws=True, num_threads=2)
        assert np.array_equal(predicted.pop("y_hat"), predicted["mean"])
        assert set(predicted) == {"mean", "lower", "upper", "draws"} and all(same(v, want[key]) for key, v in predicted.items())
        if name == "mixed":
            assert all(same(v, want[key]) for key, v in model.get_linear_part().items())
        assert same(model.trees.get_sigsqs(), want["sigsqs"])
        assert re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", model.summary()) == text_of(f"{name}.{state}")
        test = model.bart_predict_for_test_data(X, Y[::-1])
        assert list(test) == ["y_hat", *ERRORS, "e"] and all(same(v, want["test." + key]) for key, v in test.items())
        values, glance = model.summary_values(), model.glance()
        assert not {"rmse", "L1_err", "PseudoRsq", "normality_p_val"} & set(values)
        for key in ("sigsq_mean", "quantile", "prior_k", *((*ERRORS, "rhat", "sig_sq_est") if state == "fit" else ())):
            assert same(values[key], want["summary." + key])
        assert list(glance)[-7:] == ["rhat", "sigma", "rmse", "r.squared", "quantile", "check_loss", "pseudo.r1"]
        for key in ("sigma", "rmse", "r.squared", "quantile", *(("rhat", "check_loss", "pseudo.r1") if state == "fit" else ())):
            assert same(glance[key], want["glance." + key])
        for refused in (lambda: model.trees.calc_prediction_intervals(X), lambda: model.check_assumption_error_normality(plot=False),
                        lambda: model.summary(new_data=X, new_y=Y), lambda: model.plot_y_vs_yhat(X, Y, intervals="prediction")):
            with pytest.raises(ValueError, match="does not support .*quantile models"):
                refused()
    assert {key: fitted.fit_results()[key].item() for key in ERRORS} == {key: want["summary." + key][0] for key in ERRORS}
    assert str(fitted.bart_machine_convergence_diagnostics(X, num_threads=2)) == text_of(f"{name}.convergence")


def test_k_fold_cv_gives_the_check_loss():
    want, folds = values_file(FOLDER / "cv.txt"), np.arange(len(Y)) % 3
    for name, given in (("upper", {}), ("upper_k2", {"k": 2})):
        cv = bartmachine.k_fold_cv(X, Y, k_folds=3, folds_vec=folds, quantile=0.8, **given, **OPTIONS)
        assert set(cv.errors) == set(ERRORS) and same(cv.predictions, want[f"{name}.y_hat"])
        assert all(same(cv.errors[key], want[f"{name}.{key}"]) for key in ERRORS) and np.array_equal(cv.oos_error, cv.errors["check_loss"])
    grid = bartmachine.k_fold_cv(X, Y, {"k": [2, 5]}, k_folds=3, folds_vec=folds, quantile=0.8, **OPTIONS)
    assert same(grid.errors["check_loss"], want["upper_k2.check_loss"] + want["upper.check_loss"])


def test_the_default_of_k_is_5_with_a_quantile_only():
    def file(**given):
        return bartmachine.bart_machine(X, Y, **given, **OPTIONS).to_bytes()

    assert file(quantile=0.8) == file(quantile=0.8, k=5) == file(quantile=0.8, k=None) != file(quantile=0.8, k=2)
    assert file() == file(k=2) == file(quantile=None) and bartmachine.default_options()["quantile"] is None


def test_what_a_quantile_model_cannot_do_is_refused():
    def refused(match, *args, kind=ValueError, function=bartmachine.bart_machine, **given):
        with pytest.raises(kind, match=match):
            function(X, *(args or (Y,)), **{"quantile": 0.5, **OPTIONS, **given})

    for bad in (0, 1, -0.1, 1.1, math.nan):
        refused("strictly between 0 and 1", quantile=bad)
        refused("strictly between 0 and 1", quantile=bad, function=bartmachine.k_fold_cv)
    refused("quantile", quantile="0.5", kind=TypeError)
    refused("censored", censored=OF["event"] == 0)
    refused("censored", y_upper=Y + 1)
    refused("heteroskedastic", heteroskedastic=True)
    refused(r"exp\(\) of the predictions", response_transform="log")
    refused("num_warm_start", num_warm_start=2)
    refused("must be numeric", np.where(Y > 1, "a", "b"))
    refused("check loss", function=bartmachine.bart_machine_cv, k_folds=2, num_trees=None)  # the grid has the numbers of trees
    refused("does not support quantile models", function=bartmachine.cov_importance_test, num_permutations=2)
    refused("not possible for this kind", OF["treatment"], Y, function=bartmachine.bart_machine_causal)
    plain = bartmachine.bart_machine_extended(X, Y, linear_covariates="x2", **OPTIONS)
    assert plain.quantile is None
    with pytest.raises(ValueError, match="for quantile models"):
        plain.bart_predict_for_test_data(X, Y)
