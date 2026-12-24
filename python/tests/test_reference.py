"""The reference models of bindings/reference, which every language reproduces bit by bit"""
import re

import numpy as np
import pytest

import bartmachine
from conftest import THREADS


@pytest.fixture(scope="module", params=[1, 4], ids=["1 thread", "4 threads"])
def fitted(request, ref):
    return bartmachine.bart_machine(ref.X, ref.y, classification=ref.classification, num_threads=request.param, **ref.options), request.param


def check(model, ref, num_threads):
    expected = ref.predictions
    assert model.predict(ref.X, num_threads=num_threads).tolist() == expected["mean"]
    credible = model.calc_credible_intervals(ref.X, num_threads=num_threads)
    assert credible.T.tolist() == [expected["credible_lower"], expected["credible_upper"]]
    if ref.classification:
        assert len(model.get_sigsqs()) == 0
        with pytest.raises(ValueError, match="prediction intervals are not possible"):
            model.calc_prediction_intervals(ref.X)
    else:
        future = model.calc_prediction_intervals(ref.X, num_threads=num_threads)
        assert future.T.tolist() == [expected["prediction_lower"], expected["prediction_upper"]]
        assert model.get_sigsqs().tolist() == ref.sigsqs
    assert model.bart_machine_get_posterior(ref.X, num_threads=num_threads)[0].tolist() == ref.posterior_row1
    assert model.features == list(ref.split_counts)
    assert model.get_var_counts_over_chain().T.tolist() == list(ref.split_counts.values())


def test_fit_reproduces_the_reference(fitted, ref):
    model, num_threads = fitted
    check(model, ref, num_threads)


def test_saving_gives_the_same_bytes(fitted, ref, tmp_path):
    model, _ = fitted
    assert model.to_bytes() == ref.bytes
    model.bart_machine_save(tmp_path / "model.bart")
    assert (tmp_path / "model.bart").read_bytes() == ref.bytes


def test_an_array_of_models_reproduces_r(ref):
    """The fit and 2 replicates (R's bartMachineArr(fit, R = 3)), averaged: R's predict_bartMachineArr, bit for bit"""
    models = bartmachine.bart_machine_arr(ref.X, ref.y, 3, classification=ref.classification, num_threads=THREADS, **ref.options)
    assert len(models) == 3 and models[0].to_bytes() == ref.bytes and models[1].to_bytes() != models[2].to_bytes()
    assert bartmachine.predict_bart_machine_arr(models, ref.X, num_threads=THREADS).tolist() == ref.array_predictions


def masked(text):
    return re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)


def test_the_summary_is_rs(ref):
    """summary() of the reference fit (1 thread) and of model.bart loaded: R's print(model), line for line (the build time masked)"""
    folder = ref.path.parent
    labels = ["1", "0"] if ref.classification else None
    model = bartmachine.bart_machine(ref.X, ref.y, classification=ref.classification, num_threads=1, **ref.options)
    assert model._core.num_rows == len(ref.y)
    assert masked(model.summary(labels)) == masked((folder / "summary_fit.txt").read_text())
    assert str(model) == model.summary()
    if ref.classification:
        assert model.summary() == model.summary(["1", "0"])  # the classes 0.0 and 1.0 print as R's levels
        assert masked(model.summary(labels, prob_rule_class=0.7)) == masked((folder / "summary_fit_prob_rule_0.7.txt").read_text())
    loaded = bartmachine.bart_machine_load(ref.path)
    assert loaded._core.num_rows == 0
    assert masked(loaded.summary(labels)) == masked((folder / "summary_loaded.txt").read_text())
    assert repr(loaded).startswith("<bartmachine.BartMachine:")


def test_the_file_of_the_reference_loads(ref):
    model = bartmachine.bart_machine_load(ref.path)
    check(model, ref, 1)
    assert model.to_bytes() == ref.bytes
    assert model.classification == ref.classification
    assert (model.num_trees, model.num_samples) == (10, 100)
    assert model.columns == {"x1": None, "x2": None, "group": ["blue", "green", "red"]}


def test_predictions_for_test_data_are_rs(ref):
    """bart_predict_for_test_data(): the reference's predictions, and the errors that the engine gives of them"""
    model, want = bartmachine.bart_machine_load(ref.path), np.array(ref.predictions["mean"])
    got = model.bart_predict_for_test_data(ref.X, ref.y, num_threads=THREADS)
    if not ref.classification:
        assert list(got) == ["y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq", "e"] and np.array_equal(got["y_hat"], want) and np.array_equal(got["e"], ref.y - want)
        assert {name: got[name] for name in ("L1_err", "L2_err", "rmse", "PseudoRsq")} == bartmachine.regression_errors(ref.y, want)
        return
    for rule in (0.5, 0.7):
        got = model.bart_predict_for_test_data(ref.X, ref.y, prob_rule_class=rule)
        errors = bartmachine.classification_errors(ref.y, want, rule)
        assert list(got) == ["y_hat", "p_hat", *errors] and np.array_equal(got["p_hat"], want) and got["y_hat"].tolist() == ["1" if p > rule else "0" for p in want]
        assert np.array_equal(got["counts"], errors["counts"]) and all(got[name] == errors[name] for name in errors if name != "counts")
    named = bartmachine.bart_machine_load(ref.path.with_name("model_v2.bart"), classes=["no", "yes"]).bart_predict_for_test_data(ref.X, np.where(ref.y == 1, "yes", "no"))
    assert named["log_loss"] == bartmachine.classification_errors(ref.y, want)["log_loss"] and set(named["y_hat"]) <= {"no", "yes"}
    with pytest.raises(ValueError, match="levels the model was not trained on: maybe. Drop those rows"):
        model.bart_predict_for_test_data(ref.X, ["maybe"] * len(ref.y))


def test_the_version_1_file_of_the_reference_loads(ref):
    """model_v1.bart, the layout of bartMachine 2.2, predicts the same as the reference"""
    model = bartmachine.bart_machine_load(ref.path.with_name("model_v1.bart"))
    check(model, ref, 1)
    if ref.classification:  # without labels, which the user gives
        assert model.classes is None and model.to_bytes() == ref.path.with_name("model_v2.bart").read_bytes()
        model = bartmachine.bart_machine_load(ref.path.with_name("model_v1.bart"), classes=(0, 1))
    assert model.to_bytes() == ref.bytes
    assert model.to_bytes(version=1) == ref.path.with_name("model_v1.bart").read_bytes()


def test_the_file_without_labels_loads(ref):
    """model_v2.bart, a classification without the labels of its classes, as the development versions of 2.3.0 wrote it"""
    if not ref.classification:
        return
    path = ref.path.with_name("model_v2.bart")
    model = bartmachine.bart_machine_load(path)
    check(model, ref, 1)
    assert model.classes is None and model.to_bytes() == path.read_bytes()
    assert bartmachine.bart_machine_load(ref.path).classes == ("0", "1")
    assert bartmachine.bart_machine_load(path, classes=(0, 1)).to_bytes() == ref.bytes


def test_pandas_gives_the_same_model(ref):
    pd = pytest.importorskip("pandas")
    frame = pd.DataFrame(ref.X)
    model = bartmachine.bart_machine(frame, ref.y, classification=ref.classification, num_threads=THREADS, **ref.options)
    assert model.to_bytes() == ref.bytes
    frame["group"] = pd.Categorical(frame["group"], categories=["red", "blue", "green"])
    frame["x2"] = frame["x2"].astype("Float64")
    model = bartmachine.bart_machine(frame, pd.Series(ref.y), classification=ref.classification, num_threads=THREADS, **ref.options)
    assert model.to_bytes() == ref.bytes
    assert np.array_equal(model.predict(frame[["group", "x2", "x1"]]), ref.predictions["mean"])
