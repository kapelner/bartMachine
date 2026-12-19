"""The reference models of bindings/reference, which every language reproduces bit by bit"""
import re

import numpy as np
import pytest

import bartmachine
from conftest import THREADS


@pytest.fixture(scope="module", params=[1, 4], ids=["1 thread", "4 threads"])
def fitted(request, ref):
    return bartmachine.fit(ref.X, ref.y, classification=ref.classification, num_threads=request.param, **ref.options), request.param


def check(model, ref, num_threads):
    expected = ref.predictions
    assert model.predict(ref.X, num_threads=num_threads).tolist() == expected["mean"]
    credible = model.credible_intervals(ref.X, num_threads=num_threads)
    assert credible.T.tolist() == [expected["credible_lower"], expected["credible_upper"]]
    if ref.classification:
        assert len(model.sigsqs) == 0
        with pytest.raises(ValueError, match="prediction intervals are not possible"):
            model.prediction_intervals(ref.X)
    else:
        future = model.prediction_intervals(ref.X, num_threads=num_threads)
        assert future.T.tolist() == [expected["prediction_lower"], expected["prediction_upper"]]
        assert model.sigsqs.tolist() == ref.sigsqs
    assert model.posterior(ref.X, num_threads=num_threads)[0].tolist() == ref.posterior_row1
    assert model.features == list(ref.split_counts)
    assert model.split_counts().T.tolist() == list(ref.split_counts.values())


def test_fit_reproduces_the_reference(fitted, ref):
    model, num_threads = fitted
    check(model, ref, num_threads)


def test_saving_gives_the_same_bytes(fitted, ref, tmp_path):
    model, _ = fitted
    assert model.to_bytes() == ref.bytes
    model.save(tmp_path / "model.bart")
    assert (tmp_path / "model.bart").read_bytes() == ref.bytes


def test_an_array_of_models_reproduces_r(ref):
    """The fit and 2 replicates (R's bartMachineArr(fit, R = 3)), averaged: R's predict_bartMachineArr, bit for bit"""
    models = bartmachine.fit_array(ref.X, ref.y, 3, classification=ref.classification, num_threads=THREADS, **ref.options)
    assert len(models) == 3 and models[0].to_bytes() == ref.bytes and models[1].to_bytes() != models[2].to_bytes()
    assert bartmachine.average_prediction(models, ref.X, num_threads=THREADS).tolist() == ref.array_predictions


def masked(text):
    return re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)


def test_the_summary_is_rs(ref):
    """summary() of the reference fit (1 thread) and of model.bart loaded: R's print(model), line for line (the build time masked)"""
    folder = ref.path.parent
    labels = ["1", "0"] if ref.classification else None
    model = bartmachine.fit(ref.X, ref.y, classification=ref.classification, num_threads=1, **ref.options)
    assert model._core.num_rows == len(ref.y)
    assert masked(model.summary(labels)) == masked((folder / "summary_fit.txt").read_text())
    assert str(model) == model.summary()
    if ref.classification:
        assert model.summary() == model.summary(["1", "0"])  # the classes 0.0 and 1.0 print as R's levels
        assert masked(model.summary(labels, prob_rule=0.7)) == masked((folder / "summary_fit_prob_rule_0.7.txt").read_text())
    loaded = bartmachine.load(ref.path)
    assert loaded._core.num_rows == 0
    assert masked(loaded.summary(labels)) == masked((folder / "summary_loaded.txt").read_text())
    assert repr(loaded).startswith("<bartmachine.BartMachine:")


def test_the_file_of_the_reference_loads(ref):
    model = bartmachine.load(ref.path)
    check(model, ref, 1)
    assert model.to_bytes() == ref.bytes
    assert model.classification == ref.classification
    assert (model.num_trees, model.num_samples) == (10, 100)
    assert model.columns == {"x1": None, "x2": None, "group": ["blue", "green", "red"]}


def test_the_version_1_file_of_the_reference_loads(ref):
    """model_v1.bart, the layout of bartMachine 2.2, predicts the same as the reference"""
    model = bartmachine.load(ref.path.with_name("model_v1.bart"))
    check(model, ref, 1)
    assert model.to_bytes() == ref.bytes
    assert model.to_bytes(version=1) == ref.path.with_name("model_v1.bart").read_bytes()


def test_pandas_gives_the_same_model(ref):
    pd = pytest.importorskip("pandas")
    frame = pd.DataFrame(ref.X)
    model = bartmachine.fit(frame, ref.y, classification=ref.classification, num_threads=THREADS, **ref.options)
    assert model.to_bytes() == ref.bytes
    frame["group"] = pd.Categorical(frame["group"], categories=["red", "blue", "green"])
    frame["x2"] = frame["x2"].astype("Float64")
    model = bartmachine.fit(frame, pd.Series(ref.y), classification=ref.classification, num_threads=THREADS, **ref.options)
    assert model.to_bytes() == ref.bytes
    assert np.array_equal(model.predict(frame[["group", "x2", "x1"]]), ref.predictions["mean"])
