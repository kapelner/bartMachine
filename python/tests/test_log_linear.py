"""The log-linear models (Murray 2021): counts (bart_machine_count) and the multiclass method "logit", against what R gives (bindings/reference/log_linear,
make_log_linear_reference.R): the files' bytes, every number with == and R's texts."""
import pickle
import re

import numpy as np
import pytest

import bartmachine
import test_multiclass
from conftest import REFERENCE, read

FOLDER = REFERENCE / "log_linear"
SETTINGS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, seed=7)
DATA = read(FOLDER / "data.csv", str)
X = {"x1": [float(v) for v in DATA["x1"]], "x2": [float(v) for v in DATA["x2"]], "g": DATA["g"]}
MISSING = dict(X, x2=[np.nan if i % 3 == 0 else v for i, v in enumerate(X["x2"])])
EXPOSURE, POISSON, NB = (np.array([float(v) for v in DATA[name]]) for name in ("exposure", "y_poisson", "y_nb"))
CASES = {
    "poisson": (X, POISSON, dict(exposure=EXPOSURE)),
    "negative_binomial": (X, NB, dict(family="negative_binomial", exposure=EXPOSURE, prior_sd=0.7, dispersion_prior=(4, 2), conf_level=0.9)),
    "poisson_missing": (MISSING, POISSON, dict(use_missing_data=True, missing_indicators=True, k=3, cov_prior_vec=[1, 2, 1, 1, 1, 1], interaction_constraints=[["x1"], ["x2", "g"]])),
}


def numbers(name):
    return {line.split(" ")[0]: [float(v) for v in line.split(" ")[1:]] for line in (FOLDER / f"{name}.txt").read_text().splitlines()}


def texts():
    out, name = {}, None
    for line in (FOLDER / "messages.txt").read_text().splitlines():
        if line.startswith("== "):
            name = line[3:]
            out[name] = []
        else:
            out[name].append(line)
    return out


TEXTS = texts()


def lines(text):
    return re.sub(r"built in [0-9.]+ secs", "built in <time> secs", text).rstrip("\n").split("\n")


def said(name):
    return "\n".join(TEXTS[name]).rstrip("\n").split("\n")


def same(want, prefix, got):
    names = [name for name in want if name.startswith(prefix)]
    assert names
    for name in names:
        assert np.asarray(got[name[len(prefix):]], dtype=float).ravel(order="F").tolist() == want[name], name


def first(data, k=10):
    return {name: values[:k] for name, values in data.items()}


def fit(name, num_threads=1, **more):
    data, y, options = CASES[name]
    return bartmachine.bart_machine_count(data, y, num_threads=num_threads, **{**SETTINGS, **options, **more})


@pytest.mark.parametrize("name", CASES)
def test_counts_are_rs(name, tmp_path):
    want, file = numbers(name), FOLDER / f"{name}.bart"
    data, _, options = CASES[name]
    fits = [fit(name, threads) for threads in (1, 4)]
    loaded = bartmachine.bart_machine_load(file)
    for model in fits:
        assert lines(model.summary()) == lines(str(model)) == said(f"{name}.fit")
        results = model.fit_results()
        assert set(results) == ({"dispersion_trace"} if name == "negative_binomial" else set())
        if results:
            assert results["dispersion_trace"].shape == (101, 2) and results["dispersion_trace"].ravel(order="F").tolist() == want["dispersion_trace"]
    assert loaded.summary().splitlines() == said(f"{name}.loaded") and loaded.fit_results() == {}
    exposure = None if "exposure" not in options else EXPOSURE[:10]
    for model in (*fits, loaded, pickle.loads(pickle.dumps(loaded))):
        assert isinstance(model, bartmachine.CountModel) and model.kind == "count" and model.roles == ["intensity"]
        assert model.to_bytes() == file.read_bytes()
        assert model.family == ("negative_binomial" if name == "negative_binomial" else "poisson") and model.conf_level == options.get("conf_level", 0.95)
        for threads in (1, 4):
            expected = model.predict(first(data), exposure=exposure, keep_draws=True, num_threads=threads)
            assert expected["mean_draws"].shape == (10, 100)
            same(want, "expected.", expected)
        rates = model.predict(first(data), conf_level=0.8)
        assert "mean_draws" not in rates
        same(want, "rates.", rates)
        s = model.summary_values()
        same(want, "summary.", {**s, "n": s["num_rows"]})
        assert s["dispersion"].tolist() == want.get("dispersion", [])
    fits[0].bart_machine_save(tmp_path / "m.bart")
    assert (tmp_path / "m.bart").read_bytes() == file.read_bytes()


def test_one_exposure_stands_for_all_rows():
    model = bartmachine.bart_machine_load(FOLDER / "poisson.bart")
    ten, each = model.predict(first(X), exposure=10), model.predict(first(X), exposure=[10] * 10)
    assert all(np.array_equal(ten[name], each[name]) for name in ten)
    assert np.allclose(ten["mean"], 10 * model.predict(first(X))["mean"], rtol=1e-12, atol=0)
    with pytest.warns(UserWarning, match="more"):
        model.predict({**first(X), "more": [1] * 10}, verbose=True)


def test_wrong_input_to_a_count_model_is_an_error():
    def refused(match, y=POISSON, data=X, error=ValueError, **options):
        with pytest.raises(error, match=match):
            bartmachine.bart_machine_count(data, y, num_threads=1, **{**SETTINGS, **options})

    refused("whole numbers", y=POISSON + 0.5)
    refused("not negative", y=-POISSON)
    refused("All counts are 0", y=0 * POISSON)
    refused("per row", y=POISSON[1:])
    refused("exposure must be positive", exposure=-EXPOSURE)
    refused("exposure must have a value per row", exposure=EXPOSURE[1:])
    refused("family", family="binomial")
    refused("prior_sd", prior_sd=0)
    refused("dispersion_prior", dispersion_prior=[1])
    refused("dispersion_prior", dispersion_prior=[0, 3])
    refused("does not support sample_k", sample_k=True)
    refused("does not support num_warm_start", num_warm_start=5)
    refused("does not support dispersed_starts", dispersed_starts=True)
    refused("error variance", q=0.99)
    refused("missing", data=MISSING)
    refused("interrupted", error=bartmachine.Interrupted, progress=lambda share: False)
    model = bartmachine.bart_machine_load(FOLDER / "poisson.bart")
    with pytest.raises(ValueError, match="positive"):
        model.predict(first(X), exposure=0)
    with pytest.raises(ValueError, match="no column"):
        model.predict({"x1": [0.1]})
    with pytest.raises(ValueError, match="count model"):
        bartmachine.HurdleModel(model._core)


def test_logit_is_rs(tmp_path, capsys):
    want, file, data, y = numbers("logit"), FOLDER / "logit.bart", test_multiclass.X, test_multiclass.Y
    fits = [bartmachine.bart_machine(data, y, multiclass_method="logit", num_threads=threads, verbose=threads == 1, **SETTINGS) for threads in (1, 4)]
    assert lines(capsys.readouterr().out) == said("logit.messages")
    loaded = bartmachine.bart_machine_load(file)
    assert loaded.summary().rstrip("\n").split("\n") == said("logit.loaded")
    for model in fits:
        assert lines(model.summary()) == said("logit.fit")
        same(want, "fit.", model.fit_results())
        d = model.bart_machine_convergence_diagnostics(data, num_rows=5)
        assert lines(str(d)) == said("logit.convergence")
        same(want, "convergence.", d)
    for model in (*fits, loaded):
        assert model.method == "logit" and model.kind == "multiclass_logit" and model.to_bytes() == file.read_bytes()
        assert model.class_order == model.classes and model.reference_class is None and model.covariances().size == 0
        assert model.predict(first(data)).ravel(order="F").tolist() == want["probabilities.mean"]
        assert model.bart_machine_get_posterior(first(data)).ravel(order="F").tolist() == want["probabilities.draws"]
        assert model.calc_credible_intervals(first(data)).ravel(order="F").tolist() == want["credible_intervals"]
        for prefix, kind in (("importance.", "splits"), ("importance_trees.", "trees")):
            importance = model.investigate_var_importance(type=kind)
            assert np.asarray(importance.by_forest).ravel(order="F").tolist() == want[prefix + "by_forest"]
            assert importance.forests == model.classes
        pd = model.pd_plot(data, "x1", want["pd.values"], plot=False)
        assert pd.averages.ravel(order="F").tolist() == want["pd.draws"]
        s = model.summary_values(new_data=data, new_y=y[::-1])
        for name in ("held_out_misclassification_error", "held_out_brier_score"):
            assert [float(s[name])] == want[f"errors.{name}"]
    test = bartmachine.cov_importance_test(data, y, "g", num_permutations=7, multiclass_method="logit", num_threads=2, **SETTINGS)
    assert [test.fit] == want["test_g.fit"] and list(test.permuted_fits) == want["test_g.permuted_fits"] and [test.p_value] == want["test_g.p_value"]


def test_cross_validation_of_logit_is_rs(capsys):
    want, data, y = numbers("logit"), test_multiclass.X, test_multiclass.Y
    options = {name: value for name, value in SETTINGS.items() if name != "num_trees"}
    cv = bartmachine.bart_machine_cv(data, y, multiclass_method="logit", num_trees_cvs=[5, 10], folds_vec=[int(v) - 1 for v in want["cv.folds"]], k_folds=3, num_threads=2, verbose=True,
                                     **options)
    assert cv.model.method == "logit" and set(cv.cv_stats["k"]) == {1, 2, 3.5}
    same(want, "cv.", {**cv.cv_stats, "folds": np.asarray(cv.folds) + 1, "mean": cv.model.predict(first(data))})
    assert lines(capsys.readouterr().out)[:len(said("logit.cv"))] == said("logit.cv")
    for option in (dict(sample_k=True), dict(num_warm_start=5), dict(dispersed_starts=True)):
        with pytest.raises(ValueError, match=f"does not support {next(iter(option))}"):
            bartmachine.bart_machine_cv(data, y, multiclass_method="logit", num_trees_cvs=5, k_folds=2, num_threads=1, **{**options, **option})
        with pytest.raises(ValueError, match=f"does not support {next(iter(option))}"):
            bartmachine.bart_machine(data, y, multiclass_method="logit", num_threads=1, **{**options, **option})
    for option in (dict(class_order=["hi", "lo"]), dict(reference_class="lo")):
        with pytest.raises(ValueError, match="only"):
            bartmachine.bart_machine(data, y, multiclass_method="logit", num_threads=1, **{**options, **option})
