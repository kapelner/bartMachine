"""The checks of the assumptions about the noise, the list of R's summary(), tidy(), glance() and augment(), and the messages of the extended models, against
what R gives (bindings/reference/checks, make_checks_reference.R): numbers with ==, but R's own shapiro.test() and t.test() to 1e-9"""
import json
import math
import re

import numpy as np
import pytest

import bartmachine
import test_extended
import test_multiclass
from conftest import REFERENCE, THREADS, reference
from test_diagnostics import same, values_file

FOLDER = REFERENCE / "checks"
NUMBERS = {name: values_file(FOLDER / f"{name}.txt") for name in ("regression", "classification", "multiclass", "extended", "causal")}
FROM_R = ("normality_p_val", "zero_mean_p_val")


def close(actual, expected):
    return np.allclose(np.ravel(actual), np.ravel(expected), rtol=1e-9, atol=0)


@pytest.fixture(scope="module")
def regression():
    ref = reference("regression")
    return ref, bartmachine.bart_machine(ref.X, ref.y, num_threads=2, **ref.options)


def check(want, name, got):
    names = [n for n, _ in bartmachine._checks.TESTS]
    assert [names.index(t) for t in got.table["test"]] == want[f"{name}.test"]
    for column in ("statistic", "df", "p_value", "n"):
        if f"{name}.{column}" in want:
            matches = close if name == "normality" else same
            assert matches(got.table[column], want[f"{name}.{column}"]), (name, column)
        else:
            assert column not in got.table
    assert same(got.residuals, want[f"{name}.residuals"])


@pytest.mark.parametrize("num_threads", [1, THREADS])
def test_the_checks_are_rs(regression, num_threads):
    ref, model = regression
    want = NUMBERS["regression"]
    small = dict(num_permutations=19, num_trees=5, seed=3, num_threads=num_threads)
    got = model.check_assumption_homoskedasticity(ref.X, **small)
    check(want, "homoskedasticity", got)
    assert np.allclose(ref.y - got.fitted, got.residuals, atol=1e-12)
    check(want, "homoskedasticity_folds", model.check_assumption_homoskedasticity(ref.X, residuals="out_of_fold", k_folds=4, **small))
    white = model.check_assumption_homoskedasticity(ref.X, tests="white", **small)
    assert white.p_values == {"white": want["homoskedasticity.p_value"][1]}
    structures = dict(order=want["order"], groups=ref.X["group"], coordinates=np.column_stack([ref.X["x1"], ref.X["x2"]]))
    small = dict(num_permutations=99, bart_permutations=19, num_trees=5, seed=4, num_threads=num_threads)
    got = model.check_assumption_independence(**structures, **small)
    check(want, "independence", got)
    assert got.table["structure"] == ["order"] * 3 + ["groups"] * 2 + ["coordinates"] * 2
    check(want, "independence_some", model.check_assumption_independence(**structures, tests=["morans_i", "ljung_box"], max_lag=3, k_neighbors=4, **small))
    assert list(model.check_assumption_independence(groups=ref.X["group"], **small).p_values) == ["groups", "bart_groups"]
    check(want, "normality", model.check_assumption_error_normality())


def test_the_check_with_missing_values_is_rs():
    X, want = reference("classification").X, NUMBERS["regression"]
    model = bartmachine.bart_machine(X, want["y_missing"], num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, seed=12, use_missing_data=True,
                            missing_indicators=True, num_threads=2)
    check(want, "homoskedasticity_missing", model.check_assumption_homoskedasticity(X, num_permutations=19, num_trees=5, seed=3))


def test_the_checks_draw_the_plots_of_r(regression, monkeypatch, recwarn):
    plt = pytest.importorskip("matplotlib.pyplot")
    ref, model = regression
    X, quick = ref.X, dict(tests="white", seed=1)
    calls = {
        "QQ": lambda **o: model.check_assumption_error_normality(**o),
        "Fitted Values": lambda **o: model.check_assumption_homoskedasticity(X, **quick, **o),
        "Actual Values": lambda **o: model.check_assumption_homoskedasticity(X, hetero_plot="ys", **quick, **o),
    }
    for title, call in calls.items():
        plt.close("all")
        got = call()
        (panel,), drawn = got.figure.description[0]["panels"], plt.get_fignums()
        assert len(drawn) == 1 and got.figure.png(300, 200)
        assert ("Assessment of Heteroskedasticity" in panel["title"]) == (title != "QQ") and (title == "QQ" or panel["x_label"] == title)
        plt.close("all")
        without = call(plot=False)
        assert without.figure is None and not plt.get_fignums() and without.table == got.table and same(without.residuals, got.residuals.tolist())
    # the plot is of the residuals that were tested, out of fold against the out-of-fold fitted values
    def points(check):
        return max((layer for layer in check.figure.description[0]["panels"][0]["layers"] if "y" in layer), key=lambda layer: len(layer["y"]))
    inside, folds = calls["Fitted Values"](), calls["Fitted Values"](residuals="out_of_fold", k_folds=3)
    assert inside.residuals.tolist() != folds.residuals.tolist()
    for got in (inside, folds):
        assert points(got)["y"] == got.residuals.tolist() and points(got)["x"] == got.fitted.tolist() and np.allclose(got.fitted + got.residuals, ref.y)
    against_y = calls["Actual Values"](residuals="out_of_fold", k_folds=3)
    assert points(against_y)["y"] == folds.residuals.tolist() and np.allclose(points(against_y)["x"], ref.y, rtol=1e-12)
    assert model.check_assumption_independence(order=ref.y, tests="ljung_box").figure is None
    with pytest.raises(ValueError, match="hetero_plot"):
        model.check_assumption_homoskedasticity(X, hetero_plot="x")
    assert not [w for w in recwarn if "matplotlib" in str(w.message)]
    monkeypatch.setitem(__import__("sys").modules, "matplotlib.pyplot", None)  # as if it were not installed
    with pytest.warns(UserWarning, match="matplotlib is not installed") as said:
        got = model.check_assumption_error_normality()
    assert said[0].filename == __file__ and got.table["test"] == ["shapiro_wilk", "t_test_mean_zero"] and got.figure.png(300, 200)
    plt.close("all")


def test_the_old_names_are_gone():
    functions = [
        "fit", "fit_multiclass", "fit_extended", "fit_ordinal", "fit_cv", "fit_array", "fit_causal", "fit_survival", "fit_competing_risks",
        "fit_recurrent", "fit_hurdle", "fit_bcf", "average_prediction", "cross_validate", "select_variables", "select_variables_cv",
        "permutation_test", "var_importance", "interactions", "model_matrix", "build_info", "load"
    ]
    methods = [
        "check_homoskedasticity", "check_independence", "check_error_normality", "plot_error_assumptions", "load", "save", "posterior",
        "credible_intervals", "prediction_intervals", "partial_dependence", "plot_partial_dependence", "sigsqs", "split_counts",
        "inclusion_proportions", "linear_part", "cutpoints", "aft_survival", "node_table", "same_leaf", "projection_weights",
        "convergence_diagnostics", "hazard_ratio", "summary_text", "var_importance"
    ]
    assert not [name for name in functions if hasattr(bartmachine, name) or name in bartmachine.__all__] and all(hasattr(bartmachine, name) for name in bartmachine.__all__)
    for kind in ("BartMachine", "MulticlassModel", "ExtendedModel", "BcfModel", "CausalModel", "SurvivalModel", "RecurrentModel", "HurdleModel"):
        assert not [name for name in methods if hasattr(getattr(bartmachine, kind), name)], kind
    assert not hasattr(bartmachine.BcfModel, "predict")
    for name in ("error_assumptions", "convergence_diagnostics", "y_vs_yhat", "partial_dependence"):
        assert not hasattr(bartmachine.plots, name)


def test_what_the_checks_refuse_and_show(regression):
    ref, model = regression
    lines = str(model.check_assumption_error_normality()).split("\n")
    assert len(lines) == 3 and lines[0].split() == ["test", "statistic", "p_value", "n"] and lines[1].split()[0] == "shapiro_wilk"
    with pytest.raises(ValueError, match="no test 'nothing'"):
        model.check_assumption_homoskedasticity(ref.X, tests=["nothing"])
    with pytest.raises(ValueError, match="k_folds"):
        model.check_assumption_homoskedasticity(ref.X, residuals="out_of_fold", k_folds=1)
    with pytest.raises(ValueError, match="structure"):
        model.check_assumption_independence()
    with pytest.raises(ValueError, match="order"):
        model.check_assumption_independence(order=[1, 2])
    with pytest.raises(ValueError, match="missing"):
        model.check_assumption_independence(groups=[None, *ref.X["group"][1:]])
    with pytest.raises(bartmachine.Interrupted):
        model.check_assumption_homoskedasticity(ref.X, progress=lambda share: False)
    loaded = bartmachine.from_bytes(model.to_bytes())
    for call in (lambda: loaded.check_assumption_homoskedasticity(ref.X), loaded.check_assumption_error_normality, lambda: loaded.check_assumption_independence(order=ref.y)):
        with pytest.raises(ValueError, match="loaded model"):
            call()


def same_values(want, name, got):
    """Every number of the reference is in the dict, and nothing else but what is not a number of R's list"""
    prefix = name + "."
    expected = {key[len(prefix):]: values for key, values in want.items() if key.startswith(prefix)}
    assert expected and set(got) - set(expected) <= {"version", "pred_type", "rhat_of", "time_to_build", "num_cores", "multiclass_method", "classes"}
    for key, values in expected.items():
        actual = np.ravel(np.asarray(got[key], dtype=float), order="F")
        assert (close if key in FROM_R else same)(actual, values), (name, key)


@pytest.mark.parametrize("kind", ["regression", "classification"])
def test_summary_values_tidy_and_glance_are_rs(kind):
    ref, want = reference(kind), NUMBERS[kind]
    model = bartmachine.bart_machine(ref.X, ref.y, classification=ref.classification or None, num_threads=2, **ref.options)
    values, loaded = model.summary_values(), bartmachine.from_bytes(model.to_bytes()).summary_values()
    same_values(want, "summary", values)
    same_values(want, "summary_loaded", loaded)
    assert (values["pred_type"], values["version"]) == (kind, bartmachine.engine_version()) and values["time_to_build"] >= 0 and values["use_missing_data"] is ref.classification
    assert math.isnan(loaded["time_to_build"]) and "rmse" not in loaded
    for name, type_ in (("tidy", "splits"), ("tidy_trees", "trees")):
        tidy = model.tidy(type_)
        assert [model.features.index(term) for term in tidy["term"]] == want[f"{name}.term"]
        assert tidy["inclusion_proportion"] == want[f"{name}.inclusion_proportion"] and tidy["count"] == want[f"{name}.count"]
    same_values(want, "glance", model.glance())
    assert math.isnan(bartmachine.from_bytes(model.to_bytes()).glance()["nobs"])
    with pytest.raises(ValueError, match="type"):
        model.tidy("nodes")
    if ref.classification:
        with pytest.raises(ValueError, match="regression"):
            model.check_assumption_error_normality()


def held_out(want, name, model, X, y):
    """The errors of summary() at data given as test data are R's, in the list and in the text"""
    given = {"new_data": X, "new_y": y[::-1]}
    got = {key: value for key, value in model.summary_values(num_threads=2, **given).items() if key.startswith("held_out")}
    same_values(want, name, got)
    assert {key: value for key, value in model.summary_values(num_threads=2, **given).items() if key not in got}.keys() == {
        *model.summary_values(), *(["unreliable_means"] if name == "errors_of_log" else [])}
    text = model.summary(**given)
    assert "held-out error:" not in text and f"held-out statistics (n = {len(y)}" in text and "held-out error:" in model.summary()
    return text


@pytest.mark.parametrize("kind", ["regression", "classification"])
def test_the_held_out_errors_are_rs(kind):
    ref = reference(kind)
    y = np.asarray(ref.y)
    model = bartmachine.bart_machine(ref.X, y, classification=ref.classification or None, num_threads=2, **ref.options)
    text = held_out(NUMBERS[kind], "errors", model, ref.X, y)
    lines = [line for line in (REFERENCE / kind / "summary_held_out.txt").read_text().splitlines() if not line.startswith("built in")]
    assert [line for line in text.splitlines() if not line.startswith("built in")] == lines
    assert model.summary_values()["rhat_of"] == "f(x)"
    for given in ({"new_data": ref.X}, {"new_y": y}):
        with pytest.raises(ValueError, match="both new_data and new_y"):
            model.summary(**given)
    with pytest.raises(ValueError, match="one value for every row"):
        model.summary(new_data=ref.X, new_y=y[1:])


@pytest.mark.parametrize("name", ["mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log"])
def test_the_held_out_errors_of_the_extended_models_are_rs(name):
    model = test_extended.MODELS[name](num_threads=2, **test_extended.OPTIONS)
    y = {"mixed_class": test_extended.OF["event"], "ordinal": test_extended.LEVEL, "of_log": test_extended.OF["time"]}.get(name, test_extended.Y)
    text = held_out(NUMBERS["extended"], f"errors_{name}", model, test_extended.X, y)
    assert ("on the scale of y" in text) == (name == "of_log")


def test_a_censored_model_has_no_held_out_error():
    model = test_extended.MODELS["censored"](num_threads=2, **test_extended.OPTIONS)
    assert "held-out error:" not in model.summary()
    with pytest.raises(ValueError, match="censored"):
        model.summary(new_data=test_extended.X, new_y=test_extended.Y)


def messages():
    texts = {}
    for line in (FOLDER / "messages.txt").read_text().splitlines():
        if line.startswith("== "):
            key = line[3:]
            texts[key] = []
        else:
            texts[key].append(line)
    return texts


def test_the_messages_of_more_options_are_rs(capsys):
    texts = messages()
    for name in ("interval", "ordinal_cloglog"):
        test_extended.MODELS[name](num_threads=2, verbose=True, **test_extended.OPTIONS)
        assert capsys.readouterr().out.rstrip("\n").split("\n") == texts[name]
    options = {**test_extended.OPTIONS, "num_trees": 7}
    bartmachine.bart_machine_extended(test_extended.X, test_extended.OF["event"].astype(int), random_intercepts="g", dispersed_starts=True, thin=2, num_cuts=20, sig_sq_est=2.0,
                             use_missing_data=True, missing_indicators=True, verbose=True, **options)
    assert capsys.readouterr().out.rstrip("\n").split("\n") == texts["mixed_options"]


def test_the_plot_of_y_against_the_fit_of_an_extended_model():
    X, y = test_extended.X, test_extended.Y
    model = test_extended.MODELS["heteroskedastic"](num_threads=2, **test_extended.OPTIONS)
    r = model.predict(X, conf_level=0.9)
    for intervals, kind, lower, upper in ((None, 0, [], []), ("credible", 1, r["lower"], r["upper"]), ("prediction", 2, r["prediction_lower"], r["prediction_upper"])):
        want = bartmachine._core.figure_y_vs_yhat(y.tolist(), r["mean"].tolist(), list(lower), list(upper), kind, 0.9, True)
        assert bartmachine.plots.plot_y_vs_yhat(model, X, y, intervals=intervals, conf_level=0.9).description[0] == json.loads(want.to_json())
    with pytest.raises(ValueError, match="regression"):
        bartmachine.plots.plot_y_vs_yhat(test_extended.MODELS["ordinal"](num_threads=2, **test_extended.OPTIONS), X, y)


def test_tidy_and_augment_of_a_causal_forest():
    X, z, y = test_extended.X, test_extended.OF["treatment"], test_extended.Y
    want = values_file(REFERENCE / "extended" / "bcf.txt")
    model = bartmachine.bart_machine_bcf(X, z, y, num_effect_trees=5, num_threads=2, **test_extended.OPTIONS)
    for tidy in (model.tidy(), model.tidy(0.95)):
        assert same(np.concatenate([tidy[c] for c in ("estimate", "std.error", "conf.low", "conf.high")]), want["causal.estimates"])
        assert tidy["term"] == ["ATE", "ATT", "ATC"] and same(tidy["n"], want["causal.num_averaged"])
    assert (model.tidy(0.5)["conf.low"] > model.tidy()["conf.low"]).all()
    data, r = model.augment(X, z), model.fit_results()
    assert same(data[".cate"], r["cate_mean"]) and same(data[".fitted"], np.where(z == 1, r["mu_1"], r["mu_0"])) and same(data[".flagged"], r["flagged"].tolist())
    loaded = bartmachine.from_bytes(model.to_bytes())
    for call in (loaded.tidy, lambda: loaded.augment(X, z)):
        with pytest.raises(ValueError, match="loaded"):
            call()
    # with units flagged and left out of the averages, where the ATE is not the mean effect over all units
    want, x1 = NUMBERS["causal"], np.asarray(X["x1"], dtype=float)
    some = bartmachine.bart_machine_bcf(X, z, y, propensity=0.3 + 0.4 * x1, num_effect_trees=5, exclude_flagged=True, overlap_cut=0.1, num_threads=2,
                               **test_extended.OPTIONS)
    assert same(some.summary_values()["num_flagged"], want["forest.num_flagged"])
    for name, tidy in (("forest", some.tidy()), ("forest", some.tidy(0.95)), ("forest_80", some.tidy(0.8))):
        assert all(same(tidy[c], want[f"{name}.{c}"]) for c in ("estimate", "std.error", "conf.low", "conf.high", "n")), name


@pytest.mark.parametrize("name", ["mixed", "mixed_class", "censored", "ordinal", "heteroskedastic"])
def test_the_extended_models_are_rs(name, capsys):
    texts = messages()
    model = test_extended.MODELS[name](num_threads=2, verbose=True, **test_extended.OPTIONS)
    assert capsys.readouterr().out.rstrip("\n").split("\n") == texts[name]
    test_extended.MODELS[name](num_threads=2, **test_extended.OPTIONS)
    assert capsys.readouterr() == ("", "")  # nothing without verbose
    same_values(NUMBERS["extended"], f"summary_{name}", model.summary_values())
    if name in ("mixed", "censored", "heteroskedastic"):  # as in R, of the residuals of the whole model
        got = model.check_assumption_error_normality()
        for column in ("statistic", "p_value", "n"):
            assert close(got.table[column], NUMBERS["extended"][f"normality_{name}.{column}"]), column
        assert np.allclose(got.residuals, NUMBERS["extended"][f"normality_{name}.residuals"], rtol=1e-12, atol=0)
        with pytest.raises(ValueError, match="linear part"):
            model.trees.check_assumption_independence(order=test_extended.X["x1"])
    else:
        with pytest.raises(ValueError, match="regression"):
            model.check_assumption_error_normality()
    glance = model.glance()
    assert glance["nobs"] == test_extended.N and glance["pred_type"] == {"mixed_class": "classification", "ordinal": "ordinal"}.get(name, "regression")
    assert math.isnan(glance["rhat"]) == (name == "ordinal") and model.tidy()["count"] == model.trees.tidy()["count"]
    if name == "mixed":
        options = {**test_extended.OPTIONS, "num_trees": 5, "num_effect_trees": 2, "num_burn_in": 5, "num_samples": 10, "verbose": True}
        given = (test_extended.X, test_extended.OF["treatment"], test_extended.Y)
        bartmachine.bart_machine_bcf(*given, **options)
        assert capsys.readouterr().out.rstrip("\n").split("\n") == texts["bcf"]
        bartmachine.bart_machine_bcf(*given, propensity=np.full(test_extended.N, 0.5), **options)
        assert capsys.readouterr().out == ""
        bartmachine.bart_machine_bcf(*given, **{**options, "verbose": False})
        assert capsys.readouterr() == ("", "")


def test_tidy_and_augment_of_a_causal_model():
    want = NUMBERS["causal"]
    model = bartmachine.bart_machine_load(REFERENCE / "wrappers" / "causal.bart")
    for name, conf_level in (("tidy", None), ("tidy_80", 0.8)):
        got = model.tidy(conf_level)
        assert got.pop("term") == ["ATE", "ATT", "ATC"]
        for column, values in got.items():
            assert same(values, want[f"{name}.{column}"]), column
    X, z = test_extended.X, test_extended.OF["treatment"]
    with pytest.raises(ValueError, match="loaded"):
        model.augment(X, z)
    fitted = bartmachine.bart_machine_causal(X, z, test_extended.Y, num_trees=5, num_burn_in=10, num_samples=20, num_chains=1, seed=1)
    data, r = fitted.augment(X, z), fitted.fit_results()
    assert list(data)[:4] == ["x1", "x2", "g", ".treatment"] and same(data[".cate"], r["cate_mean"])
    assert all(f == (one if t else zero) for t, f, one, zero in zip(z, data[".fitted"], r["mu_1"], r["mu_0"]))
    pd = pytest.importorskip("pandas")
    frame = fitted.augment(pd.DataFrame(X), z)
    assert list(frame.columns) == list(data) and frame[".flagged"].dtype == bool


def test_summary_values_of_a_multiclass_model():
    for method in test_multiclass.METHODS:
        values = test_multiclass.fit(method, num_threads=2).summary_values()
        same_values(NUMBERS["multiclass"], f"summary_{method}", values)
        assert (values["multiclass_method"], values["classes"]) == (method, ["hi", "lo", "mid"])
        held_out(NUMBERS["multiclass"], f"errors_{method}", test_multiclass.fit(method, num_threads=2), test_multiclass.X, np.asarray(test_multiclass.Y))


@pytest.mark.parametrize("method", test_multiclass.METHODS)
def test_importance_partial_dependence_and_the_permutation_test_of_a_multiclass_model(method, tmp_path):
    want, X, y = NUMBERS["multiclass"], test_multiclass.X, test_multiclass.Y
    model = test_multiclass.fit(method, num_threads=2)
    labels = {"sequential": ["lo vs later", "mid vs later"], "probit_independent": ["hi", "lo", "mid"], "probit": ["hi", "mid"]}[method]
    for m in (model, bartmachine.from_bytes(model.to_bytes())):
        for name, type_ in (("importance", "splits"), ("importance_trees", "trees")):
            got = m.investigate_var_importance(type=type_)
            order = np.argsort(-got.means, kind="stable")
            assert same(order, want[f"{name}_{method}.term"]) and got.forests == labels
            assert same(got.means[order], want[f"{name}_{method}.mean"]) and same(got.by_forest[:, order], want[f"{name}_{method}.by_forest"])
            assert got.features == model.features and list(got.mean.values()) == got.means.tolist()
    panel = got.figure(2).description[0]["panels"][0]
    assert "average over the forests" in panel["y_label"]
    values = want[f"pd_{method}.values"]
    for num_threads in (1, 2):
        draws = model.pd_plot(X, "x1", values, plot=False, num_threads=num_threads).averages
        assert draws.shape == (3, model.num_samples, 3) and same(draws, want[f"pd_{method}.draws"])
    plt = pytest.importorskip("matplotlib.pyplot")
    plt.close("all")
    dependence = model.pd_plot(X, 0, values, conf_level=0.9)
    assert same(dependence.values, values) and [p["title"] for p in dependence.figure.description[0]["panels"]] == model.classes
    assert len(plt.gcf().axes) == 3 and got.plot() is not None
    with pytest.raises(ValueError, match="feature"):
        model.pd_plot(X, "nope", values)

    options = {"multiclass_method": method, **test_multiclass.method_options(method), **test_multiclass.COMMON}
    for name, columns, title in (("test_g", "g", "importance of covariate(s): g (multiclass)"), ("test_all", None, "omnibus test for covariate importance (multiclass)")):
        for num_threads in (1, 2):
            t = bartmachine.cov_importance_test(X, y, columns, num_permutations=7, num_threads=num_threads, **options)
            assert (t.fit, t.p_value) == (want[f"{name}_{method}.fit"][0], want[f"{name}_{method}.p_value"][0]) and same(t.permuted_fits, want[f"{name}_{method}.permuted_fits"])
        assert t.multiclass and t.num_rows == len(y) and title in t.figure().description[0]["panels"][0]["title"] and t.plot() is not None
    with pytest.raises(ValueError, match="stop_alpha"):
        bartmachine.cov_importance_test(X, y, "g", stop_alpha=0.1, **options)
    with pytest.raises(bartmachine.Interrupted):
        bartmachine.cov_importance_test(X, y, num_permutations=7, progress=lambda share: False, **options)


def test_build_info():
    info = bartmachine.bart_machine_build_info()
    assert list(info) == ["version", "compiler", "openmp", "kernels", "fast_math"] and info["fast_math"] is False
    assert info["version"] == bartmachine.engine_version() and re.search(r"\w", info["compiler"])


def test_gpu(monkeypatch):
    monkeypatch.setenv("BARTMACHINE_GPU_LIBRARY", "/no/such/library")
    try:
        bartmachine.set_bart_machine_gpu("off")
        assert bartmachine.bart_machine_gpu_status() == "CPU (no GPU was asked for)"
        bartmachine.set_bart_machine_gpu()
        assert bartmachine.bart_machine_gpu_status().startswith("CPU (") and "library" in bartmachine.bart_machine_gpu_status()
        assert bartmachine.bart_machine_gpu_devices() == []
        with pytest.raises(ValueError, match="gpu must be auto, off"):
            bartmachine.set_bart_machine_gpu("cuda")
    finally:
        bartmachine.set_bart_machine_gpu("off")
