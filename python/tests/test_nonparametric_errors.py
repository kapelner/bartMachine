"""Models with nonparametric errors against what R gives (bindings/reference/dpm, make_dpm_reference.R): the bytes of the files, every number with ==, and
R's texts (with 2 threads, the build time masked)"""
import csv
import math
import pickle
import re

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE
from test_diagnostics import same, values_file

FOLDER = REFERENCE / "dpm"
with open(REFERENCE / "wrappers" / "data.csv", newline="") as _f:
    ROWS = list(csv.DictReader(_f))
X = {"x1": [float(r["x1"]) for r in ROWS], "x2": [float(r["x2"]) for r in ROWS], "g": [r["g"] for r in ROWS]}
MISSING = {**X, "x2": [math.nan if i % 7 == 2 else v for i, v in enumerate(X["x2"])]}
Y = np.array([float(r["y"]) for r in ROWS])
OPTIONS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, seed=7)
MODELS = {
    "plain": (X, {}),
    "linear": (X, dict(linear_covariates="x2", error_prior={"nu": 5, "q": 0.9, "mean_scale": 5, "concentration": 0.7})),
    "missing": (MISSING, dict(use_missing_data=True, error_prior={"max_clusters": 20, "power": 0})),
    "mean": (X, dict(s_sq_y="var")),
}


def texts_file():
    out = {}
    for block in ("\n" + (FOLDER / "messages.txt").read_text()).split("\n== ")[1:]:
        name, _, text = block.partition("\n")
        out[name] = text.rstrip("\n") if block.endswith("\n") else text
    return out


def same_text(name, text):
    assert re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", text).rstrip("\n") == texts_file()[name].rstrip("\n")


@pytest.mark.parametrize("name", MODELS)
def test_the_models_are_rs(name, tmp_path):
    data, options = MODELS[name]
    file, want = (FOLDER / f"{name}.bart").read_bytes(), values_file(FOLDER / f"{name}.txt")
    fitted = bartmachine.bart_machine(data, Y, nonparametric_errors=True, num_threads=2, **OPTIONS, **options)
    assert isinstance(fitted, bartmachine.ExtendedModel) and fitted.to_bytes() == file
    assert bartmachine.bart_machine_extended(data, Y, nonparametric_errors=True, num_threads=1, **OPTIONS, **options).to_bytes() == file
    fitted.bart_machine_save(tmp_path / "m.bart")
    loaded = bartmachine.bart_machine_load(tmp_path / "m.bart")
    assert isinstance(loaded, bartmachine.ExtendedModel) and loaded.to_bytes() == file
    new = {key: values[:9] for key, values in data.items()}
    for model, state in ((fitted, "fit"), (loaded, "loaded"), (pickle.loads(pickle.dumps(fitted)), "loaded")):
        assert model.kind == "nonparametric_errors" and model.nonparametric_errors and not model.heteroskedastic
        got = model.predict(new, keep_draws=True, num_threads=2)
        for key in ("mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper"):
            assert same(got[key], want[key]), key
        got = model.predict(new, conf_level=0.8, num_threads=1)
        assert same(got["prediction_lower"], want["prediction_80_lower"]) and same(got["prediction_upper"], want["prediction_80_upper"])
        errors = model.get_error_density(num_threads=2)
        assert list(errors) == ["grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"]
        assert errors["intervals"].shape == (201, 2) and errors["density_posterior_samples"].shape == (201, 100)
        for key in ("grid", "density", "intervals", "num_clusters", "concentration"):
            assert same(errors[key], want["density." + key]), key
        errors = model.get_error_density([-1, -0.5, 0, 0.5, 1], conf_level=0.8, num_threads=1)
        for key in ("density", "intervals", "density_posterior_samples"):
            assert same(errors[key], want["density_at." + key]), key
        assert same(model.trees.get_sigsqs(), want["sigsqs"])
        if name == "linear":
            assert same(model.get_linear_part()["beta"], want["beta"])
        same_text(f"{name}.{state}", model.summary())
        held_out = model.summary_values(new_data=data, new_y=Y[::-1], num_threads=2)
        assert all(same([held_out[key]], want["errors." + key]) for key in ("held_out_n", "held_out_rmse", "held_out_coverage"))
        with pytest.raises(ValueError, match="not built with heteroskedastic = True"):
            model.bart_machine_get_sd_posterior(new)
    if name == "plain":
        same_text("plain.held_out", fitted.summary(new_data=data, new_y=Y[::-1]))
    values = fitted.summary_values()
    assert "normality_p_val" not in values
    for key in ("sigsq_mean", "num_clusters_mean", "rmse", "PseudoRsq", "rhat"):
        assert same([values[key]], want["summary." + key]), key
    assert values["zero_mean_p_val"] == pytest.approx(want["summary.zero_mean_p_val"][0], rel=1e-9)  # R's own t-test
    assert fitted.glance()["sigma"] == math.sqrt(values["sigsq_mean"])
    diagnostics = fitted.bart_machine_convergence_diagnostics(data, num_threads=2)
    assert same(diagnostics["rhat"], want["convergence.rhat"]) and same([diagnostics["max_rhat"]], want["convergence.max_rhat"])
    same_text(f"{name}.convergence", str(diagnostics))
    with pytest.raises(ValueError, match="does not assume normal errors"):
        fitted.check_assumption_error_normality(plot=False)
    for check in (lambda: fitted.trees.check_assumption_homoskedasticity(data), lambda: fitted.trees.check_assumption_independence(order=Y)):
        with pytest.raises(ValueError, match="nonparametric_errors"):
            check()


def test_what_is_refused():
    def refused(match, y=Y, error=ValueError, fit=bartmachine.bart_machine, **options):
        with pytest.raises(error, match=match):
            fit(X, y, **{"nonparametric_errors": True, **OPTIONS, **options})

    refused("heteroskedastic", heteroskedastic=True)
    refused("random_intercepts", random_intercepts="g")
    refused("censored", censored=Y > 1)
    refused("response_transform", y=np.exp(Y), response_transform="log")
    refused("num_warm_start", num_warm_start=2)
    refused("numeric response", y=np.where(Y > 1, "a", "b"))
    refused("numeric response", y=np.digitize(Y, [0.8, 1.6]), fit=bartmachine.bart_machine_ordinal, levels=[0, 1, 2])
    refused("above 2", error_prior={"nu": 2})
    refused("it has df", error_prior={"df": 2})
    refused("finite", error_prior={"nu": math.nan})
    refused("max_clusters", error_prior={"max_clusters": 1})
    refused("wrong type", error=TypeError, error_prior=3)
    refused("only used with", nonparametric_errors=False, error_prior={"nu": 5})
    for fit in (bartmachine.k_fold_cv, bartmachine.cov_importance_test, bartmachine.investigate_var_importance,
                bartmachine.interaction_investigator, bartmachine.bart_machine_arr):
        refused("nonparametric_errors", fit=fit)
    with pytest.raises(ValueError, match="nonparametric_errors"):  # num_trees of OPTIONS is what the cross-validation chooses
        bartmachine.bart_machine_cv(X, Y, nonparametric_errors=True, num_trees_cvs=[10], num_burn_in=50, num_samples=100, seed=7)
    with pytest.raises(ValueError, match="nonparametric_errors"):
        bartmachine.var_selection_by_permute(X, Y, options={"nonparametric_errors": True, "num_burn_in": 50, "num_samples": 100})
    plain = bartmachine.bart_machine(X, Y, linear_covariates="x2", nonparametric_errors=False, **OPTIONS)
    assert not plain.nonparametric_errors
    with pytest.raises(ValueError, match="not built with nonparametric_errors"):
        plain.get_error_density()
    model = bartmachine.from_bytes((FOLDER / "plain.bart").read_bytes())
    with pytest.raises(ValueError, match="grid"):
        model.get_error_density([])
    with pytest.raises(ValueError, match="conf_level"):
        model.get_error_density(conf_level=1)
