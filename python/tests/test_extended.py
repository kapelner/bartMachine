"""The models whose sampler does more than the trees, and Bayesian causal forests, against what R gives (bindings/reference/extended,
make_extended_reference.R): the bytes of the files, every number with ==, and R's texts (with 2 threads, the build time masked)"""
import csv
import hashlib
import math
import pickle
import re
import warnings

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE
from test_diagnostics import first, same, same_results, values_file

FOLDER = REFERENCE / "extended"
with open(REFERENCE / "wrappers" / "data.csv", newline="") as _f:
    ROWS = list(csv.DictReader(_f))
N = len(ROWS)
OF = {name: np.array([float(r[name]) for r in ROWS]) for name in ROWS[0] if name != "g"}
X = {"x1": OF["x1"].tolist(), "x2": OF["x2"].tolist(), "g": [r["g"] for r in ROWS]}
Y = OF["y"]
LOG_TIME = np.array(values_file(FOLDER / "censored_response.txt")["log_time"])
LEVEL = np.where(Y <= 0.8, "low", np.where(Y <= 1.6, "mid", "high"))
LEVELS = ["low", "mid", "high"]
OPTIONS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, seed=7)
NEW = {name: values[:9] + values[:1] for name, values in X.items()}

MODELS = {
    "mixed": lambda **o: bartmachine.bart_machine(X, Y, linear_covariates="x2", random_intercepts="g", **o),
    "mixed_class": lambda **o: bartmachine.bart_machine(X, OF["event"], classification=True, random_intercepts="g", **o),
    "censored": lambda **o: bartmachine.bart_machine_extended(X, LOG_TIME, censored=OF["event"] == 0, **o),
    "interval": lambda **o: bartmachine.bart_machine_extended(X, Y, y_upper=Y + np.where(np.arange(N) % 3 == 0, 0.5, 0), linear_covariates=["x2"], **o),
    "ordinal": lambda **o: bartmachine.bart_machine_ordinal(X, LEVEL, LEVELS, linear_covariates=["x2"], **o),
    "ordinal_cloglog": lambda **o: bartmachine.bart_machine_ordinal(X, LEVEL.tolist(), LEVELS, ordinal_link="cloglog", **o),
    "heteroskedastic": lambda **o: bartmachine.bart_machine(X, Y, heteroskedastic=True, num_variance_trees=5, **o),
    "heteroskedastic_prior": lambda **o: bartmachine.bart_machine(X, Y, heteroskedastic=True, num_variance_trees=5, variance_prior_sd=0.5, **o),
    "of_log": lambda **o: bartmachine.bart_machine(X, OF["time"], response_transform="log", **o),
    "of_log_mixed": lambda **o: bartmachine.bart_machine_extended(X, OF["time"], linear_covariates="x2", random_intercepts="g", heteroskedastic=True,
                                                               num_variance_trees=5, response_transform="log", **o),
}
KINDS = {"mixed": "random_intercepts", "mixed_class": "random_intercepts", "censored": "censored", "interval": "linear_part", "ordinal": "ordinal",
         "ordinal_cloglog": "ordinal", "heteroskedastic": "heteroskedastic", "heteroskedastic_prior": "heteroskedastic", "of_log": "log_response", "of_log_mixed": "log_response"}


def texts_file():
    out, name = {}, None
    for line in (FOLDER / "messages.txt").read_text().splitlines():
        if line.startswith("== "):
            name = line[3:]
            out[name] = []
        else:
            out[name].append(line)
    return out


TEXTS = texts_file()


def same_text(name, text):
    assert re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", text).split("\n")[:-1] == TEXTS[name]


@pytest.fixture(scope="module", params=MODELS)
def name(request):
    return request.param


@pytest.fixture(scope="module")
def fitted(name):
    return MODELS[name](num_threads=2, **OPTIONS)


def test_the_models_are_rs(name, fitted, tmp_path):
    file, want = (FOLDER / f"{name}.bart").read_bytes(), values_file(FOLDER / f"{name}.txt")
    assert fitted.to_bytes() == file == MODELS[name](num_threads=1, **OPTIONS).to_bytes()
    fitted.bart_machine_save(tmp_path / "m.bart")
    loaded = bartmachine.bart_machine_load(tmp_path / "m.bart")
    assert isinstance(loaded, bartmachine.ExtendedModel) and loaded.to_bytes() == file
    new = {**NEW, "g": [*NEW["g"][:9], "d"]} if "mixed" in name else NEW  # the reference's tenth row: a new group
    for model, state in ((fitted, "fit"), (loaded, "loaded")):
        compared = set()

        def check(prefix, results):
            for key, values in results.items():
                if prefix + key in want:
                    assert same(values, want[prefix + key]), (state, prefix + key)
                    compared.add(prefix + key)

        assert model.kind == KINDS[name] and model.num_samples == 100 and set(model.columns) == set(X)
        assert model.censored == (name in ("censored", "interval")) and model.heteroskedastic == (name in ("heteroskedastic", "heteroskedastic_prior", "of_log_mixed"))
        assert model.log_response == name.startswith("of_log")
        predictions = model.predict(new, keep_draws=True, num_threads=2)
        check("", predictions)
        assert set(predictions) - set(want) <= {"class_draws", "y_hat", "unreliable_means"}
        if "y_hat" in predictions:
            assert predictions["y_hat"].tolist() == predictions["mean"].tolist()
        if model.heteroskedastic:
            assert same(model.bart_machine_get_sd_posterior(new, num_threads=2), want["sd_draws"])
        else:
            with pytest.raises(ValueError, match="not built with heteroskedastic = True"):
                model.bart_machine_get_sd_posterior(new)
        assert not {"draws", "sd_draws", "class_draws"} & set(model.predict(new, num_threads=1))
        if "beta" in want or "tau_sq" in want:
            check("", model.get_linear_part())
        else:
            with pytest.raises(ValueError, match="neither"):
                model.get_linear_part()
        if model.ordinal:
            check("", {"cutpoints": model.get_cutpoints()})
            assert model.classes == LEVELS and model.predict_class(new).tolist() == [LEVELS[int(k)] for k in want["class"]]
        else:
            with pytest.raises(ValueError, match="ordinal"):
                model.get_cutpoints()
        if name == "censored":
            check("aft.", model.bart_machine_aft_survival(NEW, [0.5, 1, 2], keep_draws=True, num_threads=2))
        elif name != "interval":
            with pytest.raises(ValueError):
                model.bart_machine_aft_survival(NEW, [0.5, 1, 2])
        assert compared == set(want)
        same_text(f"{name}.{state}", model.summary())
        assert str(model) == model.summary() and repr(model).startswith("<bartmachine.ExtendedModel")
        trees = model.trees
        assert isinstance(trees, bartmachine.BartMachine) and trees.get_var_counts_over_chain().sum() > 0
        assert len(trees.columns) == 3 - len(model.linear_covariates) - (model.random_intercepts is not None)
    results = fitted.fit_results()
    assert loaded.fit_results() == {} and len(results["in_sample_mean"]) == N
    if not fitted.log_response:  # there it is on the scale of log(y)
        assert np.allclose(results["in_sample_mean"], fitted.predict(X)["mean"], rtol=1e-12, atol=0)
    copy = pickle.loads(pickle.dumps(fitted))
    assert copy.to_bytes() == file and copy.classes == fitted.classes


def diagnostics_of_r(name):
    prefix = name + "."
    return {key[len(prefix):]: v for key, v in values_file(FOLDER / "convergence.txt").items() if key.startswith(prefix)}


PRINTED = (FOLDER / "convergence_messages.txt").read_text()


def same_diagnostics(diagnostics, name, max_rows_shown=10):
    expected = diagnostics_of_r(name)
    assert set(diagnostics.results) == set(expected)
    same_results(diagnostics, expected)
    text = diagnostics.text(max_rows_shown)
    assert f"== {name}\n{text}" in PRINTED and (PRINTED.endswith(text) or f"{text}== " in PRINTED)


def test_convergence_diagnostics_are_of_the_whole_model(name, fitted):
    """f(x) has the linear part and the random intercepts, as R's (convergence.txt)"""
    for threads in (1, 2):
        same_diagnostics(fitted.bart_machine_convergence_diagnostics(X, num_threads=threads), name)
    if name in ("mixed", "ordinal", "of_log"):
        same_diagnostics(bartmachine.bart_machine_load(FOLDER / f"{name}.bart").bart_machine_convergence_diagnostics(), name + "_loaded")
    if name == "mixed":
        same_diagnostics(fitted.bart_machine_convergence_diagnostics(X, rows=[4, 0, 59, 21, 36], rhat_threshold=1.05, geweke_frac1=0.2, geweke_frac2=0.4,
                                                                     geweke_z_threshold=1), "mixed_rows", 1)
        with pytest.raises(ValueError, match="training data"):
            fitted.bart_machine_convergence_diagnostics(rows=[1])
        with pytest.raises(ValueError):
            fitted.bart_machine_convergence_diagnostics({"x1": X["x1"], "g": X["g"]})
        for part, given in (("linear", dict(linear_covariates="x2")), ("intercepts", dict(random_intercepts="g"))):
            same_diagnostics(bartmachine.bart_machine(X, Y, num_threads=2, **given, **OPTIONS).bart_machine_convergence_diagnostics(X), part)


def test_what_the_models_hold():
    mixed = MODELS["mixed"](num_threads=2, **OPTIONS)
    assert mixed.linear_covariates == ["x2"] and mixed.random_intercepts == "g" and mixed.groups == ["a", "b", "c"] and mixed.classes is None
    with pytest.raises(ValueError, match="regression"):
        mixed.predict_class(NEW)
    binary = MODELS["mixed_class"](num_threads=2, **OPTIONS)
    assert binary.classification and binary.classes == [0.0, 1.0]
    p = binary.predict(NEW)["mean"]
    assert binary.predict_class(NEW, prob_rule_class=0.7).tolist() == (p > 0.7).astype(float).tolist()
    assert bartmachine.from_bytes(binary.to_bytes()).classes == ["0", "1"]


def test_an_ordered_categorical_is_an_ordinal_response():
    pd = pytest.importorskip("pandas")
    y = pd.Series(pd.Categorical(LEVEL, categories=LEVELS, ordered=True))
    file = (FOLDER / "ordinal.bart").read_bytes()
    for fit in (bartmachine.bart_machine, bartmachine.bart_machine_ordinal):
        assert fit(pd.DataFrame(X), y, linear_covariates=["x2"], num_threads=2, **OPTIONS).to_bytes() == file
    assert bartmachine.bart_machine(X, y, ordinal_link="cloglog", num_threads=2, **OPTIONS).to_bytes() == (FOLDER / "ordinal_cloglog.bart").read_bytes()
    assert isinstance(bartmachine.bart_machine(X, y.cat.as_unordered(), num_threads=2, **OPTIONS), bartmachine.MulticlassModel)
    tuned = bartmachine.bart_machine_cv(X, y, num_trees_cvs=[10], k_cvs=[2], num_threads=2, **{k: v for k, v in OPTIONS.items() if k != "num_trees"})
    assert isinstance(tuned.model, bartmachine.ExtendedModel) and tuned.model.kind == "ordinal"
    with pytest.raises(TypeError, match="ordinal"):
        bartmachine.bart_machine(X, y, heteroskedastic=True)


def test_a_matrix_of_predictors():
    M = np.column_stack([OF["x1"], OF["x2"]])
    model = bartmachine.bart_machine(M, Y, linear_covariates="x2", num_threads=2, **OPTIONS)
    mean = model.predict(M[:5])["mean"]
    assert mean.tolist() == model.predict({"x2": M[:5, 1], "x1": M[:5, 0]})["mean"].tolist() == pickle.loads(pickle.dumps(model)).predict(M[:5])["mean"].tolist()
    loaded = bartmachine.from_bytes(model.to_bytes())
    with pytest.raises(ValueError, match="order of the columns"):
        loaded.predict(M[:5])
    assert loaded.predict({"x2": M[:5, 1], "x1": M[:5, 0]})["mean"].tolist() == mean.tolist()


def warnings_of(f):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        f()
    return [(str(w.message), w.filename) for w in caught]


def test_warnings_about_new_data(name, fitted):
    more = {**first(X, 3), "extra": [1, 2, 3]}
    assert warnings_of(lambda: fitted.predict(more)) == []
    said = [text for text, _ in warnings_of(lambda: fitted.predict(X, verbose=True))]
    assert [text.partition(", so")[0] for text in said] == (
        ["The predictions of 2 of the 80 rows are posterior means that a few extreme draws rule"] if name == "of_log_mixed" else [])
    (text, where), = warnings_of(lambda: fitted.predict(more, verbose=True))
    assert "    extra" in text.split("\n") and where == __file__


def test_refusals():
    def refused(match, y=Y, error=ValueError, **given):
        with pytest.raises(error, match=match):
            bartmachine.bart_machine_extended(X, y, num_threads=1, **{**OPTIONS, **given})

    refused("none of the parts")
    refused("x9", linear_covariates="x9")
    refused("numbers", linear_covariates="g")
    refused("twice", linear_covariates=["x1", "x1"])
    refused("factor", random_intercepts="x1")
    refused("below y", y_upper=Y - 1)
    refused("at least one predictor", linear_covariates=["x1", "x2"], random_intercepts="g")
    refused("not both", censored=[True] * N, y_upper=Y)
    refused("True or False", censored=[True])
    refused("per row", y_upper=[1.0])
    refused("no option", error=TypeError, linear=["x1"])
    refused("interrupted", error=bartmachine.Interrupted, heteroskedastic=True, progress=lambda share: False)
    with pytest.raises(ValueError):
        bartmachine.bart_machine_extended(X, OF["event"], classification=True, heteroskedastic=True, **OPTIONS)
    with pytest.raises(ValueError, match="every level|occur"):
        bartmachine.bart_machine_ordinal(X, LEVEL, [*LEVELS, "top"], **OPTIONS)
    with pytest.raises(ValueError, match="not one of the levels"):
        bartmachine.bart_machine_ordinal(X, LEVEL, ["low", "mid"], **OPTIONS)
    with pytest.raises(ValueError, match="ordinal_link must be"):
        bartmachine.bart_machine_ordinal(X, LEVEL, LEVELS, ordinal_link="logit", **OPTIONS)
    with pytest.raises(ValueError, match="give the levels"):
        bartmachine.bart_machine_ordinal(X, LEVEL, **OPTIONS)
    with pytest.raises(ValueError):
        bartmachine.bart_machine_ordinal(X, LEVEL, LEVELS, ordinal_link="cloglog", linear_covariates="x2", **OPTIONS)
    with pytest.raises(TypeError, match="bart_machine_ordinal"):
        bartmachine.bart_machine(X, Y, ordinal_link="cloglog", **OPTIONS)
    with pytest.raises(ValueError, match="another kind"):
        bartmachine.ExtendedModel.from_bytes((FOLDER / "bcf_given.bart").read_bytes())
    with pytest.raises(ValueError, match="only a classification"):
        bartmachine.bart_machine_load(FOLDER / "mixed_class.bart", classes=[0, 1])


# ---- Bayesian causal forests

SCORES = 0.3 + 0.4 * OF["x1"]


def forest(given, **more):
    return bartmachine.bart_machine_bcf(X, OF["treatment"], Y, propensity=SCORES if given else None, num_effect_trees=5, **{**OPTIONS, **more})


@pytest.mark.parametrize("name", ["bcf", "bcf_given"])
def test_causal_forests_are_rs(name, tmp_path):
    given, want = name == "bcf_given", values_file(FOLDER / f"{name}.txt")
    shares = []
    fitted = forest(given, num_threads=2, progress=shares.append)
    assert shares == sorted(shares) and shares[-1] <= 1
    file = fitted.to_bytes()
    assert file == forest(given, num_threads=1).to_bytes()
    if given:
        assert file == (FOLDER / "bcf_given.bart").read_bytes()
    else:
        assert hashlib.md5(file).hexdigest() == TEXTS["bcf.md5"][0]
    fitted.bart_machine_save(tmp_path / "m.bart")
    loaded = bartmachine.bart_machine_load(tmp_path / "m.bart")
    nine, scores = first(X, 9), SCORES[:9] if given else None
    for model, state in ((fitted, "fit"), (loaded, "loaded")):
        effects = model.bcf_effects(nine, propensity=scores, num_threads=2)
        for key in ("ate_draws", "cate_mean", "cate_draws", "cate_lower", "cate_upper", "mu_0", "mu_1"):
            assert same(effects[key], want[key]), key
        summary = model.summary_values()
        assert same(summary["ate_draws"], want["ate_draws_training"])
        assert summary["num_units"].tolist() == [N] and summary["num_treated"].tolist() == [OF["treatment"].sum()]
        same_text(f"{name}.{state}", str(model))
        assert (model.kind, model.num_samples, model.num_trees, model.num_effect_trees, model.estimated_propensity) == ("bcf", 100, 10, 5, not given)
        assert model.columns == {"x1": None, "x2": None, "g": ["a", "b", "c"]}
        (text, where), = warnings_of(lambda: model.bcf_effects({**nine, "extra": [1.0] * 9}, propensity=scores, verbose=True))
        assert "    extra" in text.split("\n") and where == __file__
    got = {**fitted.summary_values(), **fitted.fit_results()}
    for key in ("estimates", "num_averaged", "num_flagged", "att_draws", "sd_factual", "sd_counterfactual", "flagged"):
        assert same(got[key], want["causal." + key]), key
    assert same(got["propensity"], want["propensity"]) and fitted.estimates["estimate"][0] == got["estimates"][0, 0]
    assert loaded.fit_results() == {}
    with pytest.raises(ValueError, match="only the draws"):
        loaded.estimates
    if given:
        with pytest.raises(ValueError, match="propensity scores"):
            fitted.bcf_effects(nine)
    assert pickle.loads(pickle.dumps(fitted)).to_bytes() == file


def test_causal_forests_impute_missing_covariates(tmp_path):
    holes = {**X, "x1": [math.nan if i % 7 == 0 else v for i, v in enumerate(X["x1"])], "g": [None if i % 9 == 0 else v for i, v in enumerate(X["g"])]}
    few = {**OPTIONS, "num_samples": 20}
    given = dict(num_effect_trees=5, propensity=SCORES, num_threads=2, **few)  # the last bits of estimated scores differ between the fit and its rows as new data
    model = bartmachine.bart_machine_bcf(holes, OF["treatment"], Y, **given)
    missing = [sum(v is None or v != v for v in holes[name]) for name in ("x1", "g")]
    assert f"missing values imputed: {missing[0]} of x1, {missing[1]} of g" in model.summary()
    assert np.allclose(model.bcf_effects(holes, propensity=SCORES)["cate_mean"], model.fit_results()["cate_mean"], rtol=0, atol=1e-10)
    new = {name: values[:3] for name, values in X.items()}
    gaps = {**new, "x1": [math.nan, 0.5, 0.5], "g": [None, *new["g"][1:]]}
    scores = SCORES[:3]
    assert np.isfinite(model.bcf_effects(gaps, propensity=scores)["cate_draws"]).all()
    with pytest.raises(ValueError, match='"x2" has missing values here and had none'):
        model.bcf_effects({**new, "x2": [math.nan, 0.5, 0.5]}, propensity=scores)
    model.bart_machine_save(tmp_path / "m.bart")
    loaded = bartmachine.bart_machine_load(tmp_path / "m.bart")
    assert loaded.bcf_effects(new, propensity=scores)["cate_mean"].tolist() == model.bcf_effects(new, propensity=scores)["cate_mean"].tolist()
    with pytest.raises(ValueError, match="no models to impute"):
        loaded.bcf_effects(gaps, propensity=scores)
    assert np.isfinite(model.check_causal_assumptions(holes, k_folds=2, plot=False, seed=1).sensitivity["estimate"]).all()


def test_a_covariate_called_propensity(tmp_path):
    named, text = {**X, "propensity": X["x1"]}, '"propensity" is called "x_propensity"'
    made = []
    (warning, where), = warnings_of(lambda: made.append(bartmachine.bart_machine_bcf(named, OF["treatment"], Y, num_effect_trees=5, **OPTIONS)))
    assert text in warning and where == __file__
    build = bartmachine.bart_machine_bcf(named, OF["treatment"], Y, num_effect_trees=5, wait=False, **OPTIONS)
    (warning, where), = warnings_of(build.bart_machine_wait)
    assert text in warning and where == __file__
    made[0].bart_machine_save(tmp_path / "m.bart")
    new = {name: values[:5] for name, values in named.items()}
    assert warnings_of(lambda: made.append(bartmachine.bart_machine_load(tmp_path / "m.bart"))) == []
    assert made[1].bcf_effects(new)["cate_mean"].tolist() == made[0].bcf_effects(new)["cate_mean"].tolist()
    assert warnings_of(lambda: made[0].bcf_effects(new, verbose=True)) == []


def test_refusals_of_causal_forests():
    with pytest.raises(ValueError, match="both values"):
        bartmachine.bart_machine_bcf(X, np.ones(N), Y, **OPTIONS)
    with pytest.raises(ValueError, match="missing"):
        bartmachine.bart_machine_bcf({**X, "x1": [math.nan, *X["x1"][1:]]}, OF["treatment"], Y, impute=False, **OPTIONS)
    with pytest.raises(ValueError, match="overlap_rule"):
        forest(True, overlap_rule="max")
    with pytest.raises(bartmachine.Interrupted):
        forest(True, progress=lambda share: False)
    with pytest.raises(ValueError):
        bartmachine.BcfModel.from_bytes((REFERENCE / "wrappers" / "causal.bart").read_bytes())
    # the defaults are those of R's bart_machine_bcf() (the engine's), not those of a plain model
    small = bartmachine.bart_machine_bcf(X, OF["treatment"], Y, propensity=SCORES, num_burn_in=5, num_samples=10, num_chains=1, seed=1)
    assert (small.num_trees, small.num_effect_trees) == (200, 50)


def test_the_prior_of_the_variance_forest():
    fit = MODELS["heteroskedastic"]
    assert fit(variance_prior_sd=1.5, **OPTIONS).to_bytes() == fit(**OPTIONS).to_bytes()
    assert MODELS["heteroskedastic_prior"](**OPTIONS).summary_values()["variance_prior_sd"] == 0.5 and "variance_prior_sd" not in fit(**OPTIONS).summary_values()
    model, noise = fit(**OPTIONS), ("noise_sd_min", "noise_sd_median", "noise_sd_max")
    values, glance, sds = model.summary_values(), model.glance(), model.predict(X)["sd_mean"]
    assert math.isnan(values["sigsq_mean"]) and math.isnan(glance["sigma"])
    assert [values[name] for name in noise] == [glance[name] for name in noise] == [sds.min(), np.median(sds), sds.max()]
    assert all(math.isnan(bartmachine.bart_machine_load(FOLDER / "heteroskedastic.bart").glance()[name]) for name in noise)
    for wrong in (0, 0.001, 11, math.nan):
        with pytest.raises(ValueError, match="between 0.01 and 10"):
            fit(variance_prior_sd=wrong, **OPTIONS)
    few = {"num_burn_in": 5, "num_samples": 10, "num_chains": 1, "seed": 1, "variance_prior_sd": 0.5}
    for call in (lambda: bartmachine.bart_machine(X, Y, random_intercepts="g", **few), lambda: bartmachine.k_fold_cv(X, Y, **few),
                 lambda: bartmachine.bart_machine_cv(X, Y, num_trees_cvs=[5], k_cvs=[2], **few)):
        with pytest.raises(ValueError, match="needs heteroskedastic = TRUE"):
            call()


def test_models_of_log_y():
    """``response_transform="log"``: cross-validation against R's, and what it refuses"""
    want = values_file(FOLDER / "of_log_cv.txt")
    time, folds = OF["time"], np.arange(N) % 3
    cv = bartmachine.k_fold_cv(X, time, k_folds=3, folds_vec=folds, response_transform="log", **OPTIONS)
    assert same(cv.predictions, want["cv.y_hat"])
    for name in ("L1_err", "L2_err", "rmse", "PseudoRsq"):
        assert same(cv.errors[name], want[f"cv.{name}"])
    given = {name: value for name, value in OPTIONS.items() if name != "num_trees"}
    tuned = bartmachine.bart_machine_cv(X, time, num_trees_cvs=[5, 10], k_cvs=[2, 3], nu_q_cvs=[(3, 0.9)], k_folds=3, folds_vec=folds, response_transform="log", **given)
    assert same(np.concatenate([tuned.cv_stats[name] for name in ("k", "nu", "q", "num_trees", "oos_error", "alpha")]), want["tuned.stats"])
    assert isinstance(tuned.model, bartmachine.ExtendedModel) and tuned.model.log_response
    assert same(tuned.model.predict({name: values[:9] for name, values in X.items()})["mean"], want["tuned.mean"])

    forest = {"num_variance_trees": 5, "response_transform": "log", "k_folds": 3, "folds_vec": folds}
    cv = bartmachine.k_fold_cv(X, time, heteroskedastic=True, loss_function="log_density", **forest, **OPTIONS)
    assert same(cv.predictions, want["cv_hetero.y_hat"]) and same(cv.pointwise_log_density, want["cv_hetero.pointwise_log_density"])
    for name, values in cv.errors.items():
        assert same(values, want[f"cv_hetero.{name}"])
    tuned = bartmachine.bart_machine_cv(X, time, num_trees_cvs=[5, 10], k_cvs=[2, 3], nu_q_cvs=[(3, 0.9)], heteroskedastic_cvs=[False, True], **forest, **given)
    columns = ("k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic")
    assert same(np.concatenate([tuned.cv_stats[name] for name in columns]), want["tuned_hetero.stats"])
    assert tuned.model.log_response and tuned.model.heteroskedastic == (tuned.cv_stats["heteroskedastic"][0] == 1)
    assert same(tuned.model.predict({name: values[:9] for name, values in X.items()})["mean"], want["tuned_hetero.mean"])

    model = MODELS["of_log"](**OPTIONS)
    assert model.log_response and not MODELS["heteroskedastic"](**OPTIONS).log_response
    assert not hasattr(bartmachine.bart_machine(X, time, response_transform="none", **OPTIONS), "log_response")
    of_log = bartmachine.bart_machine(X, np.log(time), **OPTIONS)
    np.testing.assert_allclose(model.predict(X)["mean"], np.exp(of_log.bart_machine_get_posterior(X) + of_log.get_sigsqs() / 2).mean(axis=1), rtol=1e-10)
    with pytest.raises(ValueError, match="needs y > 0"):
        bartmachine.bart_machine(X, time - time.min(), response_transform="log", **OPTIONS)
    with pytest.raises(ValueError, match="for regression"):
        bartmachine.bart_machine(X, LEVEL == "low", response_transform="log", **OPTIONS)
    with pytest.raises(ValueError, match="censored"):
        bartmachine.bart_machine(X, time, censored=OF["event"] == 0, response_transform="log", **OPTIONS)
    with pytest.raises(ValueError, match='"none" or "log"'):
        bartmachine.bart_machine(X, time, response_transform="sqrt", **OPTIONS)
    with pytest.raises(ValueError, match="response_transform"):  # what would ignore it refuses it
        bartmachine.cov_importance_test(X, time, num_permutations=2, response_transform="log", **OPTIONS)
