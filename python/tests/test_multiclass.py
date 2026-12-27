"""Multiclass classification against bindings/reference/multiclass: fitted with its data and settings each method gives the bytes of
<method>.bart and the numbers of the "fit." lines; loaded, every other number of <method>_predictions.txt, exactly."""
import pickle
import re

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE, read, typed

FOLDER = REFERENCE / "multiclass"
METHODS = ["sequential", "probit_independent", "probit"]


def settings():
    """options.txt: name=value lines; the lines with a colon are notes (the classes, and the settings of a method)"""
    common, notes = {}, {}
    for line in (FOLDER / "options.txt").read_text().splitlines():
        if ":" in line:
            key, _, value = line.partition(":")
            notes[key.strip()] = value.strip()
        elif "=" in line:
            name, value = line.split("=")
            common[name] = int(value)
    return common, notes


COMMON, NOTES = settings()
COMMON = typed(COMMON)
DATA = read(FOLDER / "data.csv", str)
X = {"x1": [float(v) for v in DATA["x1"]], "x2": [float(v) for v in DATA["x2"]], "g": DATA["g"]}
Y = DATA["y"]


def method_options(method):
    """The note of a method, e.g. "class_order lo, mid, hi" or "reference_class lo" """
    if method not in NOTES:
        return {}
    name, _, value = NOTES[method].partition(" ")
    labels = [v.strip() for v in value.split(",")]
    return {name: labels if name == "class_order" else labels[0]}


def fit(method, num_threads=1, **extra):
    return bartmachine.bart_machine_multiclass(X, Y, multiclass_method=method, num_threads=num_threads, **method_options(method), **COMMON, **extra)


def expected(method):
    out = {}
    for line in (FOLDER / f"{method}_predictions.txt").read_text().splitlines():
        label, *values = line.split(" ")
        out[label] = [float(v) for v in values]
    return out


def first(k=10):
    return {name: values[:k] for name, values in X.items()}


@pytest.fixture(scope="module", params=METHODS)
def method(request):
    return request.param


def test_fitting_gives_the_bytes_and_the_fit_results_of_the_reference(method, tmp_path):
    want = expected(method)
    for threads in (1, 4):
        model = fit(method, num_threads=threads)
        assert model.to_bytes() == (FOLDER / f"{method}.bart").read_bytes(), threads
        results = model.fit_results()
        for name in ("p_hat_train", "counts", "misclassified", "brier", "log_loss"):
            assert results[name].ravel(order="F").tolist() == want[f"fit.{name}"], name
    model.bart_machine_save(tmp_path / "m.bart")
    assert (tmp_path / "m.bart").read_bytes() == (FOLDER / f"{method}.bart").read_bytes()


def test_loading_gives_every_number_of_the_reference(method):
    model = bartmachine.bart_machine_load(FOLDER / f"{method}.bart")
    assert isinstance(model, bartmachine.MulticlassModel)
    assert model.method == method and model.kind == f"multiclass_{method}"
    assert model.classes == sorted(set(Y))
    assert model.fit_results() == {}
    want = expected(method)
    for threads in (1, 4):
        assert model.predict(first(), num_threads=threads).ravel(order="F").tolist() == want["probabilities.mean"]
        assert model.bart_machine_get_posterior(first(), num_threads=threads).ravel(order="F").tolist() == want["probabilities.draws"]
        assert model.calc_credible_intervals(first(), conf_level=0.95, num_threads=threads).ravel(order="F").tolist() == want["credible_intervals"]


def test_the_summary_is_rs(method):
    """R's print(model) of the fit (the build time masked) and of the file loaded, line for line"""
    def masked(text):
        return re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)

    model = fit(method)
    assert masked(model.summary()) == masked((FOLDER / f"summary_{method}_fit.txt").read_text())
    assert str(model) == model.summary()
    assert bartmachine.bart_machine_load(FOLDER / f"{method}.bart").summary() == (FOLDER / f"summary_{method}_loaded.txt").read_text()


def test_what_a_model_holds(method):
    model = fit(method)
    assert (model.num_classes, model.num_samples, model.num_trees) == (3, 100, 10)
    assert model.columns == {"x1": None, "x2": None, "g": sorted(set(DATA["g"]))}
    assert model.features[:2] == ["x1", "x2"]
    if method == "sequential":
        assert model.class_order == ["lo", "mid", "hi"]
    if method == "probit":
        assert model.reference_class == "lo"
        assert model.covariances().shape == (2, 2, 100)
    else:
        assert model.reference_class is None and model.covariances().size == 0
    labels = model.predict_class(first())
    assert set(labels) <= set(model.classes)
    errors = model.errors(Y[:10], model.predict(first()))
    assert errors["counts"].shape == (3, 3) and errors["counts"].sum() == 10
    known, results = model.bart_predict_for_test_data(X, Y), model.fit_results()
    assert list(known) == ["y_hat", "p_hat", "counts", "misclassified", "brier", "log_loss"] and np.array_equal(known["p_hat"], model.predict(X))
    assert known["y_hat"].tolist() == model.predict_class(X).tolist() and np.array_equal(known["counts"], results["counts"])
    assert all(np.allclose(known[name], results[name], rtol=1e-12, atol=0) for name in ("misclassified", "brier", "log_loss"))
    with pytest.raises(ValueError, match="levels the model was not trained on: nope"):
        model.bart_predict_for_test_data(first(1), ["nope"])
    copy = pickle.loads(pickle.dumps(model))
    assert copy.to_bytes() == model.to_bytes() and copy.classes == model.classes
    assert "classes" in repr(model)


def test_fit_makes_a_multiclass_model_for_three_classes():
    model = bartmachine.bart_machine(X, Y, num_threads=1, **COMMON)
    assert isinstance(model, bartmachine.MulticlassModel) and model.method == "probit_independent"
    assert model.to_bytes() == (FOLDER / "probit_independent.bart").read_bytes()
    numbers = bartmachine.bart_machine(X, [{"hi": 3, "lo": 1, "mid": 2}[v] for v in Y], classification=True, num_threads=1, **{**COMMON, "num_samples": 20})
    assert numbers.classes == [1, 2, 3]
    assert isinstance(bartmachine.bart_machine(X, np.arange(len(Y), dtype=float), num_threads=1, num_samples=20, num_trees=5), bartmachine.BartMachine)


def test_refusals():
    with pytest.raises(ValueError, match="at least 3"):
        bartmachine.bart_machine_multiclass(X, ["a", "b"] * (len(Y) // 2))
    with pytest.raises(ValueError, match="not a class"):
        bartmachine.bart_machine_multiclass(X, Y, multiclass_method="sequential", class_order=["lo", "nope"])
    with pytest.raises(ValueError, match="class_order is only"):
        bartmachine.bart_machine_multiclass(X, Y, class_order=["lo", "mid", "hi"], **COMMON, num_threads=1)
    with pytest.raises(ValueError, match="method"):
        bartmachine.bart_machine_multiclass(X, Y, multiclass_method="softmax")
    with pytest.raises(TypeError, match="three or more"):
        bartmachine.bart_machine(X, np.arange(len(Y), dtype=float), multiclass_method="probit")
    with pytest.raises(ValueError, match="missing"):
        bartmachine.bart_machine_multiclass(dict(X, x1=[np.nan] + X["x1"][1:]), Y, **COMMON, num_threads=1)
    with pytest.raises(ValueError, match="multiclass"):
        bartmachine.CausalModel.from_bytes((FOLDER / "probit.bart").read_bytes())
    with pytest.raises(ValueError):
        bartmachine.MulticlassModel.from_bytes((REFERENCE / "regression" / "model.bart").read_bytes())
    with pytest.raises(ValueError, match="labels"):
        bartmachine.bart_machine_load(FOLDER / "probit.bart", classes=["a", "b"])


def test_progress_and_stopping():
    shares = []
    fit("sequential", progress=shares.append)
    assert shares and shares == sorted(shares)
    with pytest.raises(bartmachine.Interrupted):
        fit("probit", progress=lambda share: False)
