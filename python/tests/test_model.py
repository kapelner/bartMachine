import copy
import os
import pickle
import signal
import subprocess
import sys
import threading
import time

import numpy as np
import pytest
from conftest import SMALL, THREADS

import bartmachine


@pytest.fixture(scope="module")
def model(data):
    return bartmachine.bart_machine(*data, **SMALL)


def test_versions_and_defaults():
    # the package's major.minor is the engine's (2.4.x holds the engine of 2.4); the patch number is the package's own
    assert bartmachine.__version__.split(".")[:2] == bartmachine.engine_version().split(".")[:2]
    assert bartmachine.engine_version().count(".") == 2
    defaults = bartmachine.default_options()
    assert set(defaults) == set(bartmachine.Options.__annotations__)
    assert defaults["num_trees"] == 50 and defaults["seed"] is None and defaults["mh_prob_steps"] == (2.5, 2.5, 4)


def test_giving_the_defaults_changes_nothing(data, model):
    assert bartmachine.bart_machine(*data, **{**bartmachine.default_options(), **SMALL}).to_bytes() == model.to_bytes()


def test_results_have_the_documented_shapes(data, model):
    X, _ = data
    assert model.features == ["x1", "x2", "x3"] and model.columns == {"x1": None, "x2": None, "x3": None}
    assert model.predict(X).shape == (80,)
    draws = model.bart_machine_get_posterior(X)
    assert draws.shape == (80, 40)
    np.testing.assert_allclose(draws.mean(axis=1), model.predict(X), rtol=1e-12)
    credible, future = model.calc_credible_intervals(X, conf_level=0.5), model.calc_prediction_intervals(X, conf_level=0.5)
    assert credible.shape == future.shape == (80, 2)
    assert np.diff(future).mean() > np.diff(credible).mean() and (np.diff(credible) >= 0).all()
    simulated = model.calc_prediction_intervals(X, conf_level=0.5, num_draws_per_row=50)
    assert simulated.shape == (80, 2) and not np.array_equal(simulated, future)
    assert model.get_sigsqs().shape == (40,)
    assert model.get_var_counts_over_chain().shape == (40, 3)
    proportions = model.get_var_props_over_chain()
    assert sum(proportions.values()) == pytest.approx(1) and max(proportions, key=proportions.get) == "x1"
    counts = model.interaction_counts()
    assert counts.shape == (3, 3) and (np.tril(counts, -1) == 0).all()
    convergence = model.convergence()
    assert convergence.rhat > 0.9 and convergence.ess_bulk > 0 and convergence.ess_tail > 0
    assert "regression, 10 trees, 40 draws, 3 features" in repr(model)


def test_partial_dependence(data, model):
    X, _ = data
    by_name = model.pd_plot(X, "x1", [0.1, 0.9], plot=False).averages
    assert by_name.shape == (2, 40) and by_name[1].mean() > by_name[0].mean() + 1
    assert np.array_equal(by_name, model.pd_plot(X, 0, np.array([0.1, 0.9]), plot=False).averages)
    fixed = X.copy()
    fixed[:, 0] = 0.1
    np.testing.assert_allclose(by_name[0], model.bart_machine_get_posterior(fixed).mean(axis=0), rtol=1e-12)
    for wrong in ("x9", 3, -1):
        with pytest.raises(ValueError, match="there is no feature"):
            model.pd_plot(X, wrong, [1])
    with pytest.raises(ValueError, match="no value"):
        model.pd_plot(X, 0, [])


def test_every_option_is_used(data):
    X, y = data
    base = bartmachine.bart_machine(X, y, **SMALL).to_bytes()
    changes = dict(
        num_trees=11, num_burn_in=21, num_samples=42, alpha=0.5, beta=1.0, k=3.0, q=0.75, nu=10.0, mh_prob_steps=(1, 1, 1), num_chains=1, thin=2,
        num_cuts=5, dispersed_starts=True, change_any_node=True, sample_k=1, sparse=False, num_warm_start=2, s_sq_y="var", sig_sq_est=5.0, seed=4,
        cov_prior_vec=[1, 5, 1], interaction_constraints=[["x1"], [1, 2]],
    )
    for name, value in changes.items():
        assert bartmachine.bart_machine(X, y, **{**SMALL, name: value}).to_bytes() != base, name
    missing = X.copy()
    missing[::5, 1] = np.nan
    plain = bartmachine.bart_machine(missing, y, use_missing_data=True, **SMALL)
    assert bartmachine.bart_machine(missing, y, use_missing_data=True, missing_indicators=True, **SMALL).features == ["x1", "x2", "x3", "M_x2"]
    assert plain.features == ["x1", "x2", "x3"]
    levels = {"x": X[:, 0], "f": [f"level {i % 7}" for i in range(80)]}
    assert bartmachine.bart_machine(levels, y, factor_orders=3, **SMALL).features == ["x", "f_order_1", "f_order_2", "f_order_3"]
    assert set(changes) | {"use_missing_data", "missing_indicators", "factor_orders", "keep_leaf_y_avg", "response_transform", "quantile", "nonparametric_errors", "error_prior", "constant_variance_share"} == set(bartmachine.default_options())


def test_interaction_constraints_hold(data):
    X, y = data
    additive = bartmachine.bart_machine(X, y + 5 * X[:, 0] * X[:, 1], interaction_constraints=[["x1"], ["x2"], ["x3"]], **SMALL)
    assert np.triu(additive.interaction_counts(), 1).sum() == 0


def test_missing_values_and_levels_of_new_data(classification):
    ref = classification
    model = bartmachine.bart_machine_load(ref.path)
    full = dict(zip(ref.X, zip(*[(0.5025, 0.1026, None), (0.5, 0.2, "red"), (0.1, 0.3, "green"), (0.7, 0.3, "blue")])))
    together = model.predict(full)
    for i in range(4):  # rows do not depend on each other, whatever levels the others have
        assert model.predict({name: [values[i]] for name, values in full.items()})[0] == together[i]
    unseen = {"x1": [0.5025], "x2": [0.1026], "group": ["violet"]}
    none_of_them = model.predict(unseen)[0]
    assert none_of_them != together[0]  # a level that the model does not know is not a missing value
    assert none_of_them == model.predict({**unseen, "group": ["another"]})[0]


def test_missing_values_of_pandas(classification):
    pd = pytest.importorskip("pandas")
    ref = classification
    for dtype in ("object", "category", "string", "str"):
        frame = pd.DataFrame({**ref.X, "group": pd.Series(ref.X["group"], dtype=dtype)})
        frame["x1"] = frame["x1"].astype("Float64")
        assert bartmachine.bart_machine_load(ref.path).predict(frame).tolist() == ref.predictions["mean"], dtype
    only_missing = pd.DataFrame({"x1": [0.5025], "x2": [0.1026], "group": pd.Series([np.nan], dtype=float)})
    assert bartmachine.bart_machine_load(ref.path).predict(only_missing)[0] == bartmachine.bart_machine_load(ref.path).predict({"x1": [0.5025], "x2": [0.1026], "group": [None]})[0]


def test_kinds_of_columns():
    from bartmachine._data import column

    assert column("a", [True, False, None])[1].tolist()[:2] == [1, 0] and np.isnan(column("a", [True, False, None])[1][2])
    assert column("a", np.array([1, 2], dtype=np.uint8))[1].tolist() == [1, 2]
    assert column("a", ["é", "z", "a", "Z"])[2] == ["Z", "a", "z", "é"]  # by bytes
    masked = np.ma.array([1.0, 2.0], mask=[False, True])
    assert np.isnan(column("a", masked)[1][1])
    assert np.isnan(column("a", [None, None])[1]).all()
    assert column("a", [None, None], True)[1].tolist() == [-1, -1]
    for wrong in (["a", 1], [1j, 2], [b"x"], "abc", 5, [object()]):
        with pytest.raises(TypeError):
            column("a", wrong)
    pd = pytest.importorskip("pandas")
    name, codes, levels = column("a", pd.Series(pd.Categorical([10, 9, None], categories=[9, 10, 11])))
    assert levels == ["10", "11", "9"] and codes.tolist() == [0, 2, -1]
    with pytest.raises(TypeError):
        column("a", pd.Series(pd.to_datetime(["2026-01-01"])))
    with pytest.raises(ValueError, match="same as text"):
        column("a", pd.Series(pd.Categorical([1, "1"])))


def test_classes(data):
    X, y = data
    labels = np.where(y > y.mean(), "yes", "no")
    model = bartmachine.bart_machine(X, labels, **SMALL)
    assert model.classification and model.classes == ("no", "yes")
    p = model.predict(X)
    assert p[y > y.mean()].mean() > 0.7 > 0.3 > p[y <= y.mean()].mean()
    assert (model.predict_class(X) == labels).mean() > 0.8
    other = bartmachine.bart_machine(X, labels, positive_class="no", **SMALL)
    assert other.classes == ("yes", "no") and other.predict(X)[y > y.mean()].mean() < 0.3
    assert bartmachine.bart_machine(X, y > y.mean(), **SMALL).classes == (False, True)
    numbers = bartmachine.bart_machine(X, np.where(y > y.mean(), 7, 3), classification=True, **SMALL)
    assert numbers.classes == (3, 7) and numbers.to_bytes(version=2) == model.to_bytes(version=2)
    with pytest.raises(ValueError, match="two classes"):
        bartmachine.bart_machine(X, ["a"] * 80, **SMALL)
    assert isinstance(bartmachine.bart_machine(X, ["a", "b", "c"] * 26 + ["a", "b"], **SMALL), bartmachine.MulticlassModel)  # three classes
    with pytest.raises(ValueError, match="positive_class"):
        bartmachine.bart_machine(X, labels, positive_class="maybe", **SMALL)
    with pytest.raises(ValueError, match="missing"):
        bartmachine.bart_machine(X, [None, *labels[1:]], **SMALL)


def test_pickle_and_copy(data, model):
    X, y = data
    for again in (pickle.loads(pickle.dumps(model)), copy.deepcopy(model), copy.copy(model)):
        assert again.to_bytes() == model.to_bytes()
    classifier = bartmachine.bart_machine(X, y > 2, **SMALL)
    assert pickle.loads(pickle.dumps(classifier)).classes == (False, True)


def test_cross_validation(data):
    X, y = data
    folds = np.arange(80) % 4  # from 0
    cv = bartmachine.k_fold_cv(X, y, {"k": [1, 2, 3], "num_trees": [5, 10]}, k_folds=4, folds_vec=folds, **SMALL)
    assert len(cv.points) == 6 and cv.points[1] == {"k": 1, "num_trees": 10} and cv.predictions.shape == (80, 6)
    assert np.sqrt(((cv.predictions - y[:, None]) ** 2).mean(axis=0)).max() < y.std()
    one = bartmachine.k_fold_cv(X, y, k_folds=4, folds_vec=folds, **{**SMALL, "num_threads": 1})
    assert one.points == [{}] and np.array_equal(one.predictions[:, 0], cv.predictions[:, 3])  # k = 2 and 10 trees are the options
    random = bartmachine.k_fold_cv(X, y, k_folds=3, **SMALL)
    assert np.array_equal(random.predictions, bartmachine.k_fold_cv(X, y, k_folds=3, **SMALL).predictions)
    # a list of points: the same as the product it lists, and pairs that no product makes (R's nu_q_cvs)
    listed = bartmachine.k_fold_cv(X, y, list(cv.points), k_folds=4, folds_vec=folds, **SMALL)
    assert listed.points == cv.points and np.array_equal(listed.predictions, cv.predictions)
    pairs = [{"nu": 3, "q": 0.9}, {"nu": 3, "q": 0.99}, {"nu": 10, "q": 0.75}]
    paired = bartmachine.k_fold_cv(X, y, pairs, k_folds=4, folds_vec=folds, **SMALL)
    assert paired.points == pairs and paired.predictions.shape == (80, 3)
    with pytest.raises(ValueError, match="same names"):
        bartmachine.k_fold_cv(X, y, [{"k": 1}, {"nu": 3}], **SMALL)
    with pytest.raises(ValueError, match="no points"):
        bartmachine.k_fold_cv(X, y, [], **SMALL)
    with pytest.raises(ValueError, match="cannot be in the grid"):
        bartmachine.k_fold_cv(X, y, {"thin": [1]}, **SMALL)
    with pytest.raises(ValueError, match="fold must be"):
        bartmachine.k_fold_cv(X, y, k_folds=4, folds_vec=folds + 1, **SMALL)  # 4 is not a fold
    with pytest.raises(ValueError, match="fold must be"):
        bartmachine.k_fold_cv(X, y, k_folds=4, folds_vec=folds - 1, **SMALL)


def test_permutation_test(data):
    X, y = data
    matters = bartmachine.cov_importance_test(X, y, "x1", num_permutations=19, **SMALL)
    assert matters.p_value == 0.05 and 0 < matters.fit <= 1 and matters.permuted_fits.shape == (19,)
    assert matters.p_value == (np.sum(matters.permuted_fits >= matters.fit) + 1) / 20
    assert bartmachine.cov_importance_test(X, y, ["x2", 2], num_permutations=9, **SMALL).p_value > 0.1
    assert bartmachine.cov_importance_test(X, y, num_permutations=9, **SMALL).p_value == 0.1
    with pytest.raises(ValueError, match="there is no column"):
        bartmachine.cov_importance_test(X, y, "x7", **SMALL)


def test_variable_selection(data):
    options = {name: value for name, value in SMALL.items() if name not in ("num_threads", "num_trees")}
    chosen = bartmachine.var_selection_by_permute(*data, num_replicates=3, num_permutations=30, num_trees=10, num_threads=THREADS, options=options)
    assert set(chosen.inclusion_proportions) == {"x1", "x2", "x3"}
    assert "x1" in chosen.local and "x1" in chosen.global_max and "x1" in chosen.global_se
    with pytest.raises(ValueError):
        bartmachine.var_selection_by_permute(*data, alpha=2, options=options)


def test_errors(data, model):
    X, y = data
    with pytest.raises(ValueError, match="num_trees must be at least 1"):
        bartmachine.bart_machine(X, y, num_trees=0)
    with pytest.raises(ValueError, match="factor_orders"):
        bartmachine.bart_machine(X, y, factor_orders=-1)
    with pytest.raises(ValueError, match="s_sq_y"):
        bartmachine.bart_machine(X, y, s_sq_y="ols")
    with pytest.raises(TypeError, match="no option 'trees'"):
        bartmachine.bart_machine(X, y, trees=5)
    with pytest.raises(TypeError, match="num_trees has a value of the wrong type"):
        bartmachine.bart_machine(X, y, num_trees="many")
    with pytest.raises(TypeError, match="seed has a value"):
        bartmachine.bart_machine(X, y, seed=2**40)
    with pytest.raises(ValueError, match="80 rows and the response 79"):
        bartmachine.bart_machine(X, y[:-1])
    with pytest.raises(ValueError, match="different lengths"):
        bartmachine.bart_machine({"a": [1, 2], "b": [1]}, [1, 2])
    with pytest.raises(ValueError, match="matrix"):
        bartmachine.bart_machine(X[:, 0], y)
    with pytest.raises(TypeError, match="numeric"):
        bartmachine.bart_machine([["a", "b"], ["c", "d"]], [1, 2])
    with pytest.raises(ValueError, match="response has missing"):
        bartmachine.bart_machine(X, [np.nan, *y[1:]])
    missing = X.copy()
    missing[0, 0] = np.nan
    with pytest.raises(ValueError, match="use_missing_data"):
        bartmachine.bart_machine(missing, y)
    with pytest.raises(ValueError, match="use_missing_data"):
        model.predict(missing)
    with pytest.raises(ValueError, match="2 columns and the model was built with 3"):
        model.predict(X[:, :2])
    with pytest.raises(ValueError, match='no column "x2"'):
        model.predict({"x1": [1], "x3": [1]})
    with pytest.raises(ValueError, match="must not be a factor"):
        model.predict({"x1": [1], "x2": ["a"], "x3": [1]})
    with pytest.raises(ValueError, match="data are empty"):
        model.predict(np.empty((0, 3)))
    with pytest.raises(ValueError, match="conf_level"):
        model.calc_credible_intervals(X, conf_level=95)
    with pytest.raises(ValueError, match="not a file"):
        bartmachine.from_bytes(b"something else")
    with pytest.raises(ValueError, match="damaged"):
        bartmachine.from_bytes(model.to_bytes()[:-9])
    with pytest.raises(FileNotFoundError):
        bartmachine.bart_machine_load("there is no such file")
    with pytest.raises(ValueError, match="no classes"):
        bartmachine.from_bytes(model.to_bytes(), classes=("a", "b"))


def test_the_file_has_the_labels(data):
    X, y = data
    labels = np.where(y > y.mean(), "yes", "no")
    model = bartmachine.bart_machine(X, labels, **SMALL)
    saved = model.to_bytes()
    loaded = bartmachine.from_bytes(saved)
    assert loaded.classes == ("no", "yes") and loaded.to_bytes() == saved
    assert (loaded.predict_class(X) == model.predict_class(X)).all() and np.array_equal(loaded.predict(X), model.predict(X))
    assert loaded.bart_predict_for_test_data(X, labels)["log_loss"] == model.bart_predict_for_test_data(X, labels)["log_loss"]
    # the class whose probability is predicted is not the last in sorted order
    other = bartmachine.from_bytes(bartmachine.bart_machine(X, labels, positive_class="no", **SMALL).to_bytes())
    assert other.classes == ("yes", "no")
    # labels that contradict the file
    assert bartmachine.from_bytes(saved, classes=("no", "yes")).classes == ("no", "yes")
    with pytest.raises(ValueError, match='the classes of the model are "yes", whose probability it predicts, and "no".*in the other order'):
        bartmachine.from_bytes(saved, classes=("yes", "no"))
    with pytest.raises(ValueError, match='the labels given are "b" and "a"'):
        bartmachine.from_bytes(saved, classes=("a", "b"))
    # labels are text in the file: given again they have their types, and pickle keeps them
    for kinds, texts in (((3, 7), ("3", "7")), ((False, True), ("False", "True")), ((0.5, 2.0), ("0.5", "2")), (("", "\u662f \U0001f333"), ("", "\u662f \U0001f333"))):
        typed = bartmachine.bart_machine(X, np.array(kinds, dtype=object)[(y > y.mean()).astype(int)].tolist(), classification=True, **SMALL)
        assert typed.classes == kinds and bartmachine.from_bytes(typed.to_bytes()).classes == texts
        assert bartmachine.from_bytes(typed.to_bytes(), classes=kinds).classes == kinds
        assert pickle.loads(pickle.dumps(typed)).classes == kinds


def test_files_without_labels(data):
    X, y = data
    model = bartmachine.bart_machine(X, np.where(y > y.mean(), "yes", "no"), **SMALL)
    for version in (1, 2):
        saved = model.to_bytes(version)
        loaded = bartmachine.from_bytes(saved)
        assert loaded.classes is None and np.array_equal(loaded.predict(X), model.predict(X)) and loaded.to_bytes(version) == saved
        assert loaded.to_bytes() == model.to_bytes(2)  # still without labels
        with pytest.raises(ValueError, match="no labels of its classes"):
            loaded.predict_class(X)
        named = bartmachine.from_bytes(saved, classes=["no", "yes"])
        assert (named.predict_class(X) == model.predict_class(X)).all() and named.to_bytes() == model.to_bytes()
    with pytest.raises(ValueError, match="version"):
        loaded.to_bytes(3)


@pytest.mark.parametrize("labels", [[], [b"a"], [b"a", b"b", b"c"], [b"a", b"a"], [b"a", b"\xff"], [b"\xc3(", b"a"], [b"a\0b", b"a"], None])
def test_damaged_labels_are_refused(data, labels):
    X, y = data
    model = bartmachine.bart_machine(X, np.where(y > y.mean(), "b", "a"), **SMALL)
    head = model.to_bytes()[:-26]  # without the number of labels, and the two with their lengths
    size = lambda n: n.to_bytes(8, "little")
    tail = size(2) + size(1) + b"b" + size(10**6) + b"a" if labels is None else size(len(labels)) + b"".join(size(len(v)) + v for v in labels)
    with pytest.raises(ValueError, match="label|cut short"):
        bartmachine.from_bytes(head + tail)


def test_progress_stops_a_fit(data):
    shares = []
    bartmachine.bart_machine(*data, progress=shares.append, **{**SMALL, "num_samples": 2000})
    assert shares and shares == sorted(shares) and 0 <= shares[0] <= shares[-1] <= 1
    with pytest.raises(bartmachine.Interrupted):
        bartmachine.bart_machine(*data, progress=lambda share: False, **{**SMALL, "num_samples": 10**6})

    def broken(share):
        raise KeyError("of the user")

    with pytest.raises(KeyError, match="of the user"):
        bartmachine.bart_machine(*data, progress=broken, **{**SMALL, "num_samples": 10**6})


@pytest.mark.skipif(sys.platform == "win32", reason="there is no os.kill with SIGINT")
@pytest.mark.parametrize("what", ["fit", "predict"])
def test_ctrl_c(data, model, what):
    X, y = data
    many = np.random.default_rng(1).uniform(size=(5 * 10**6, 3))
    calls = {"fit": lambda: bartmachine.bart_machine(X, y, **{**SMALL, "num_samples": 10**6}), "predict": lambda: [model.predict(many, num_threads=1) for _ in range(100)]}
    threading.Timer(0.7, os.kill, (os.getpid(), signal.SIGINT)).start()
    start = time.monotonic()
    with pytest.raises(KeyboardInterrupt):
        calls[what]()
    assert time.monotonic() - start < 10


def test_models_are_used_by_several_threads(data, model):
    X, _ = data
    expected, results = model.predict(X), []
    threads = [threading.Thread(target=lambda: results.append(model.predict(X, num_threads=1))) for _ in range(8)]
    for t in threads:
        t.start()
    for t in threads:
        t.join()
    assert len(results) == 8 and all(np.array_equal(r, expected) for r in results)


def test_the_package_does_not_import_pandas_or_sklearn():
    code = "import sys, bartmachine; bartmachine.bart_machine([[1, 2], [3, 4], [5, 7]], [1, 2, 3], num_samples=5, num_threads=1); print('pandas' in sys.modules, 'sklearn' in sys.modules)"
    out = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True, check=True).stdout
    assert out.split() == ["False", "False"]


def test_errors_are_the_engines():
    """regression_errors and classification_errors: R's names, and the numbers of the engine's errors (R's bart_errors_cpp) with =="""
    from bartmachine import _core

    y, prediction = [1.0, 2.0, 3.0, 5.0], [1.0, 2.5, 4.0, 4.0]
    errors = bartmachine.regression_errors(y, prediction)
    assert list(errors) == ["L1_err", "L2_err", "rmse", "PseudoRsq"]
    assert list(errors.values()) == _core.regression_errors(y, prediction)
    assert errors["L1_err"] == 2.5 and errors["L2_err"] == 2.25 and errors["rmse"] == np.sqrt(2.25 / 4)
    assert np.isclose(errors["PseudoRsq"], 1 - 2.25 / 8.75, rtol=1e-15)
    actual, prob = [True, False, True, False, True], [0.9, 0.2, 0.4, 0.6, 0.7]
    errors = bartmachine.classification_errors(actual, prob)
    counts, values = _core.classification_errors([1.0, 0.0, 1.0, 0.0, 1.0], prob, 0.5)
    assert errors["counts"].tolist() == counts.tolist() == [[2, 1], [1, 1]]  # actual by predicted, the class of the probabilities first
    assert [errors[k] for k in ("misclassification_error", "brier_score", "log_loss")] == values and errors["misclassification_error"] == 0.4
    assert np.isclose(errors["brier_score"], np.mean((np.array(prob) - np.array(actual)) ** 2), rtol=1e-15)
    assert bartmachine.classification_errors(actual, prob, prob_rule_class=0.65)["counts"].tolist() == [[2, 1], [0, 2]]
    with pytest.raises(ValueError, match="one prediction"):
        bartmachine.regression_errors(y, prediction[:3])
    with pytest.raises(ValueError, match="for the class"):
        bartmachine.classification_errors([2, 0], [0.1, 0.2])


def test_cross_validated_errors_are_the_engines(data):
    """The errors of out-of-fold predictions, as R's k_fold_cv reports them, from the engine"""
    from bartmachine import _core

    X, y = data
    cv = bartmachine.k_fold_cv(X, y, k_folds=3, **SMALL)
    errors = bartmachine.regression_errors(y, cv.predictions[:, 0])
    assert list(errors.values()) == _core.regression_errors(y.tolist(), cv.predictions[:, 0].tolist())
    assert np.isclose(errors["rmse"], np.sqrt(np.mean((cv.predictions[:, 0] - y) ** 2)), rtol=1e-12)


def test_average_prediction_is_the_engines(data):
    """predict_bart_machine_arr: R's predict() of a bartMachineArr, by the engine"""
    from bartmachine import _core

    X, y = data
    first = bartmachine.bart_machine(X, y, **SMALL)
    second = bartmachine.bart_machine(X, y, **{**SMALL, "seed": SMALL.get("seed", 1) + 1})
    assert np.array_equal(bartmachine.predict_bart_machine_arr([first, first], X), first.predict(X))
    assert np.array_equal(bartmachine.predict_bart_machine_arr([first], X), first.predict(X))
    table, rows = first._table(X)
    both = bartmachine.predict_bart_machine_arr([first, second], X, num_threads=THREADS)
    assert np.array_equal(both, _core.average_prediction([first._core, second._core], table, rows, 1))
    assert not np.array_equal(both, first.predict(X)) and np.allclose(both, (first.predict(X) + second.predict(X)) / 2, rtol=1e-12)
    # models of other columns, or a regression with a classification, are refused
    other = bartmachine.bart_machine(X[:, :2], y, **SMALL)
    with pytest.raises(ValueError):
        bartmachine.predict_bart_machine_arr([first, other], X)
    classifier = bartmachine.bart_machine(X, y > np.median(y), **SMALL)
    with pytest.raises(ValueError):
        bartmachine.predict_bart_machine_arr([first, classifier], X)
    with pytest.raises(ValueError):
        bartmachine.predict_bart_machine_arr([], X)
