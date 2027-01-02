"""The checks of fitted models against what R gives (bindings/reference/diagnostics, make_diagnostics_reference.R): every number and text with ==. The models and
the arguments are those of cpp_tests/test_model_checks.py."""
import copy
import inspect
import math
import pickle

import numpy as np
import pytest

import bartmachine
from bartmachine import _core
from conftest import REFERENCE, THREADS, read
from test_diagnostics import same, values_file

FOLDER = REFERENCE / "diagnostics"
PARTS = ("calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival")
WANT = {f"{part}/{name}": values for part in PARTS for prefix in ("", "more_") for name, values in values_file(FOLDER / f"{prefix}{part}.txt").items()}


def texts_of(*files):
    out = {}
    for file in files:
        for line in (FOLDER / f"{file}.txt").read_text().splitlines():
            if line.startswith("== "):
                lines = out[line[3:]] = []
            else:
                lines.append(line)
    return out


TEXTS, PRINTED = texts_of("texts", "more_texts"), texts_of("printed")

DATA = read(REFERENCE / "wrappers" / "data.csv", str)
OF = {name: [float(v) for v in values] for name, values in DATA.items() if name != "g"}
N, G, NAN, INF = len(DATA["g"]), DATA["g"], math.nan, math.inf
X = {"x1": OF["x1"], "x2": OF["x2"], "g": G}
INCOMPLETE = {"x1": [NAN if i in range(2, 73, 10) else v for i, v in enumerate(OF["x1"])], "x2": OF["x2"], "g": [None if i in range(4, 65, 20) else v for i, v in enumerate(G)]}
COUNTS, EVENT = [float(round(3 * v)) for v in OF["y_hurdle"]], [int(v) for v in OF["event"]]
LEVELS = ["low", "mid", "high"]
LABELS = [LEVELS[(v > 0.8) + (v > 1.6)] for v in OF["y"]]
# of the multiclass models, whose classes are sorted here: names as long as those of the reference and in its order
SORTED = {"low": "abc", "mid": "bcd", "high": "high"}
SORTED_LABELS = [SORTED[v] for v in LABELS]
UPPER = [t if e else INF for t, e in zip(OF["time"], EVENT)]
GIVEN_SCORES = [0.3 + 0.4 * v for v in OF["x1"]]
FOLDS = [7, 2, 9, 2] * 20
SETTINGS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=1, seed=11, num_threads=THREADS)
OPTIONS = dict(seed=3, num_threads=THREADS, plot=False)
LINEAR = dict(linear_covariates=["x2"])


def rev(values):
    return list(reversed(values))


def extended(y, **given):
    return bartmachine.bart_machine_extended(X, y, **{**SETTINGS, **given})


def multiclass(method, **given):
    return bartmachine.bart_machine_multiclass(X, SORTED_LABELS, multiclass_method=method, **given, **SETTINGS)


EVENT_LABELS = dict(classification=True, positive_class=1)
MAKE = {
    "regression": lambda: bartmachine.bart_machine(X, OF["y"], **SETTINGS),
    "heteroskedastic": lambda: extended(OF["y"], heteroskedastic=True, num_variance_trees=5),
    "nonparametric": lambda: extended(OF["y"], nonparametric_errors=True),
    "log": lambda: extended(OF["time"], response_transform="log"),
    "mixed": lambda: extended(OF["y"], random_intercepts="g", **LINEAR),
    "censored": lambda: extended(OF["time"], y_upper=UPPER),
    "poisson": lambda: bartmachine.bart_machine_count(X, COUNTS, **SETTINGS),
    "negative_binomial": lambda: bartmachine.bart_machine_count(X, COUNTS, family="negative_binomial", exposure=[1 + v for v in OF["x1"]], **SETTINGS),
    "hurdle": lambda: bartmachine.bart_machine_hurdle(X, OF["y_hurdle"], **SETTINGS),
    "class": lambda: bartmachine.bart_machine(X, EVENT, **EVENT_LABELS, **SETTINGS),
    "ordinal": lambda: bartmachine.bart_machine_ordinal(X, LABELS, LEVELS, **SETTINGS),
    "class_parts": lambda: extended(EVENT, random_intercepts="g", **EVENT_LABELS, **LINEAR),
    "ordinal_parts": lambda: bartmachine.bart_machine_ordinal(X, LABELS, LEVELS, **LINEAR, **SETTINGS),
    "log_parts": lambda: extended(OF["time"], response_transform="log", heteroskedastic=True, num_variance_trees=5, **LINEAR),
    "incomplete": lambda: bartmachine.bart_machine(INCOMPLETE, OF["y"], use_missing_data=True, missing_indicators=True, **SETTINGS),
    "quantile": lambda: extended(OF["y"], quantile=0.3, k=5.0),
    "settings": lambda: bartmachine.bart_machine(X, OF["y"], **{**SETTINGS, "s_sq_y": "var", "num_trees": 5, "num_chains": 2}),
    "multiclass": lambda: multiclass("probit_independent"),
    "sequential": lambda: multiclass("sequential"),
    "probit": lambda: multiclass("probit", num_mc=50),
    "logit": lambda: multiclass("logit"),
    "survival": lambda: bartmachine.bart_machine_survival(X, OF["time"], EVENT, **SETTINGS),
    "survival_grid": lambda: bartmachine.bart_machine_survival(X, OF["time"], EVENT, num_time_points=8, **SETTINGS),
    # log() of another platform can differ from that of the reference by a last bit
    "aft": lambda: extended(WANT["survival/aft.response"], y_upper=[t if e else INF for t, e in zip(WANT["survival/aft.response"], EVENT)]),
    "causal": lambda: bartmachine.bart_machine_causal(X, OF["treatment"], OF["y"], **SETTINGS),
    "causal_binary": lambda: bartmachine.bart_machine_causal(X, OF["treatment"], OF["event"], binary=True, **SETTINGS),
    "causal_none": lambda: bartmachine.bart_machine_causal(X, OF["treatment"], OF["y"], propensity=False, conf_level=0.9, **SETTINGS),
    "causal_scores": lambda: bartmachine.bart_machine_causal(X, OF["treatment"], OF["y"], propensity=GIVEN_SCORES, **SETTINGS),
    "bcf": lambda: bartmachine.bart_machine_bcf(X, OF["treatment"], OF["y"], num_effect_trees=5, **SETTINGS),
}
RESPONSES = dict(regression=OF["y"], heteroskedastic=OF["y"], nonparametric=OF["y"], log=OF["time"], mixed=OF["y"], censored=OF["time"], poisson=COUNTS, negative_binomial=COUNTS,
                 hurdle=OF["y_hurdle"], ordinal=LABELS, multiclass=SORTED_LABELS, class_parts=EVENT, log_parts=OF["time"], incomplete=OF["y"], **{"class": EVENT})
MADE = {}


def model(name):
    if name not in MADE:
        MADE[name] = MAKE[name]()
    return MADE[name]


def table_of(name):
    return INCOMPLETE if name == "incomplete" else X


def new_arguments(name):
    out = dict(new_data=table_of(name), new_y=rev(RESPONSES[name]))
    if name in ("poisson", "negative_binomial"):
        out["new_exposure"] = [1 + v for v in OF["x2"]]
    if name == "censored":
        out["new_y_upper"] = rev(UPPER)
    return out


def compare(part, name, check, columns):
    """columns: the result's name in the reference and in the check ("table.column", or a vector)"""
    for to, of in columns.items():
        table, _, column = of.partition(".")
        got = check.results[table]
        assert same(got[column] if column else got, WANT[f"{part}/{name}.{to}"]), (part, name, to)


def printed(key, check, digits=None):
    if key in PRINTED:
        text = check.text(digits) if digits else str(check)
        if key.endswith("multiclass"):
            text = text.replace("abc", "low").replace("bcd", "mid")
        assert text.split("\n") == PRINTED[key] + ([""] if digits else [])
        return True
    return False


TESTS = {"statistic": "table.statistic", "df": "table.df", "p_value": "table.p_value"}


def compare_calibration(name, check):
    compare("calibration", name, check, TESTS)
    assert check.table["n"] == [N] * len(check.table["n"]) and all(type(n) is int for n in check.table["n"])
    if f"calibration/{name}.folds" in WANT:
        compare("calibration", name, check, {"folds": "folds"})
    else:
        assert "folds" not in check.results
    if "pit" in check.results:
        assert check.table["test"] == ["location", "spread", "skewness", "omnibus"]
        compare("calibration", name, check, {"pit": "pit", "density": "histogram.density"})
        shown = [9, 24, 49, 74, 89, 94, 98]
        for to, column in {"coverage": "coverage", "coverage_lower": "lower", "coverage_upper": "upper"}.items():
            assert same([check.coverage[column][i] for i in shown], WANT[f"calibration/{name}.{to}"])
        for end in ("lower", "upper"):
            assert same(check.histogram[end][:1], WANT[f"calibration/{name}.density_{end}"])
        return
    assert check.levels in (["1", "0"] if "class" in name.split("_") else LEVELS, list(SORTED.values()))
    assert same([check.levels.index(v) for v in check.bins["level"]], WANT[f"calibration/{name}.bin_level"])
    compare("calibration", name, check, {"predicted": "bins.predicted", "observed": "bins.observed", "lower": "bins.lower", "upper": "bins.upper", "bin_n": "bins.n",
                                         "calibration_error": "calibration_error", "p_hat": "p_hat"})


DENSITY = {"log_density": "table.log_density", "se": "table.se", "mean": "table.mean", "pointwise": "pointwise"}
# those of the package: soft splits are R's only
HELD_OUT = sorted(name for name in {key.split("/")[1].removesuffix(".pointwise") for key in WANT if key.startswith("density/") and key.endswith(".pointwise")}
                  if name not in ("soft", "settings") and name.removesuffix("_new") in MAKE)


@pytest.mark.parametrize("name", HELD_OUT)
def test_calibration_and_log_predictive_density_are_rs(name):
    base = name.removesuffix("_new")
    given = new_arguments(base) if base != name else dict(k_folds=3)
    training = None if base != name else table_of(base)  # new data need no training data
    check = model(base).check_calibration(training, num_bins=5, **given, **OPTIONS)
    compare_calibration(name, check)
    printed(f"calibration.{name}", check)
    check = model(base).log_predictive_density(training, **given, seed=3, num_threads=THREADS)
    compare("density", name, check, DENSITY)
    printed(f"density.{name}", check)
    assert check.figures == {} and check.figure is None
    with pytest.raises(ValueError, match="no plot"):
        check.plot()


def test_the_folds_given_and_leave_one_out():
    compare_calibration("given_folds", model("regression").check_calibration(X, num_bins=5, folds_vec=FOLDS, **OPTIONS))
    compare("density", "settings", model("settings").log_predictive_density(X, k_folds=INF, seed=3, num_threads=THREADS), DENSITY)


PREDICTIVE = {"observed": "table.observed", "mean": "table.mean", "lower": "table.lower", "upper": "table.upper", "p_value": "table.p_value", "replicated": "replicated"}


@pytest.mark.parametrize("name", ["regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"])
def test_the_posterior_predictive_check_is_rs(name):
    statistics = ["mean", "variance", "skewness", "min", "max", "share_zeros"]
    for how, key in (("in_sample", name), ("out_of_fold", f"{name}_folds")):
        check = model(name).check_posterior_predictive(X, statistics=statistics, predictions=how, k_folds=3, num_draws=40, **OPTIONS)
        compare("predictive", key, check, PREDICTIVE)
        assert check.table["statistic"] == statistics and check.table["num_draws"] == [40] * 6 and check.replicated.shape == (40, 6)


def test_the_statistics_of_r_and_of_the_user():
    for name, base in (("log_parts", "log_parts"), ("poisson_default", "poisson")):
        check = model(base).check_posterior_predictive(X, **OPTIONS)
        compare("predictive", name, check, PREDICTIVE)
        assert check.table["statistic"] == TEXTS[f"predictive.{name}"]
    assert printed("predictive.poisson_default", check)

    def squares(y):
        return sum(v * v for v in y.tolist())

    m = model("poisson")
    given = dict(num_draws=40, conf_level=0.8, **OPTIONS)
    # names and functions together. The names of the reference are "above" for the first and "max" for the fourth, which a dict gives for some of them only
    check = m.check_posterior_predictive(X, statistics={"above": lambda y: np.mean(y > 2), "max": "max"}, **given)
    assert check.table["statistic"] == ["above", "max"]
    assert same(check.table["observed"], WANT["predictive/functions.observed"][:2]) and same(check.table["mean"], WANT["predictive/functions.mean"][:2])
    assert same(check.replicated, WANT["predictive/functions.replicated"][:80])
    check = m.check_posterior_predictive(X, statistics=["max", "min", squares], **given)
    assert check.table["statistic"] == ["max", "min", "statistic_3"]
    assert same([check.table["mean"][2]], [WANT["predictive/functions.mean"][2]]) and same(check.replicated[:, 2], WANT["predictive/functions.replicated"][80:120])
    alone = m.check_posterior_predictive(X, statistics=squares, **given)
    assert alone.table["statistic"] == ["statistic_1"] and alone.table["p_value"] == check.table["p_value"][2:]
    # what a function does to its argument stays there
    spoiled = m.check_posterior_predictive(X, statistics=[lambda y: y.sort() or y[-1], lambda y: y[0]], **given)
    assert spoiled.table["observed"] == [max(COUNTS), COUNTS[0]]
    for wrong in (lambda y: y, lambda y: "many", lambda y: None):
        with pytest.raises(ValueError, match='The statistic "odd" must return one number for a vector of responses.'):
            m.check_posterior_predictive(X, statistics={"odd": wrong}, **given)
    with pytest.raises(ValueError, match="not defined for the data or for a simulated set: odd"):
        m.check_posterior_predictive(X, statistics={"odd": lambda y: NAN}, **given)
    with pytest.raises(ZeroDivisionError):
        m.check_posterior_predictive(X, statistics=lambda y: 1 / 0, **given)
    with pytest.raises(TypeError, match="a name or a function"):
        m.check_posterior_predictive(X, statistics=[3], **given)


SURVIVAL = {"estimate": "summary.estimate", "lower": "summary.lower", "upper": "summary.upper", "n": "risk_groups.n", "observed": "risk_groups.observed",
            "expected": "risk_groups.expected", "statistic": "risk_groups.statistic", "p_value": "risk_groups.p_value", "time": "brier.time", "brier": "brier.brier",
            "brier_km": "brier.brier_km", "scaled_brier": "brier.scaled_brier", "predicted": "curves.predicted", "km": "curves.observed", "km_lower": "curves.lower",
            "km_upper": "curves.upper", "at_risk": "curves.at_risk"}
NEW_SUBJECTS = dict(new_data=X, new_time=rev(OF["time"]), new_event=rev(EVENT))


@pytest.mark.parametrize("name, base, given", [
    ("discrete", "survival", dict(k_folds=3)), ("grid", "survival_grid", dict(k_folds=3, times=[0.5, 1.0, 2.0])), ("aft", "aft", dict(k_folds=3)),
    ("new", "survival", dict(num_groups=2, **NEW_SUBJECTS)), ("aft_new", "aft", NEW_SUBJECTS), ("time", "censored", dict(k_folds=3, log_scale=False)),
    ("time_new", "censored", dict(log_scale=False, times=[0.5, 1.0], num_groups=1, **NEW_SUBJECTS)),
    ("settings", "survival", dict(conf_level=0.8, num_groups=5, folds_vec=FOLDS))])
def test_the_check_of_survival_predictions_is_rs(name, base, given):
    check = model(base).check_survival_predictions(None if "new_data" in given else X, **given, **OPTIONS)
    compare("survival", name, check, SURVIVAL)
    if name == "grid":
        compare("survival", name, check, {"survival": "survival"})
    printed(f"survival.{name}", check)
    printed(f"survival.{name}.digits5", check, 5)
    assert list(check.figures) == ["brier", "risk_groups"] and check.figure is None


@pytest.mark.parametrize("name, base, given", [
    ("folds", "causal", dict(k_folds=3)), ("model", "causal", dict(propensity="model", estimand="ATT")), ("given", "causal", dict(propensity=GIVEN_SCORES, estimand="ATC")),
    ("binary", "causal_binary", dict(k_folds=3)), ("bcf", "bcf", dict(k_folds=3)), ("scores", "causal_scores", dict(k_folds=3)), ("none", "causal_none", dict(k_folds=3))])
def test_the_check_of_causal_assumptions_is_rs(name, base, given):
    check = model(base).check_causal_assumptions(X, **given, **OPTIONS)
    keys = [key.removeprefix(f"causal/{name}.") for key in WANT if key.startswith(f"causal/{name}.")]
    assert keys
    compare("causal", name, check, {key: key for key in keys})
    printed(f"causal.{name}", check)
    printed(f"causal.{name}.digits5", check, 5)
    assert list(check.figures) == ["overlap", "balance", "sensitivity"] and check.estimand == given.get("estimand", "ATE")


REGIONS = {"n": "table.n", "mean_error": "table.mean_error", "lower": "table.lower", "upper": "table.upper", "statistic": "table.statistic", "p_value": "table.p_value",
           "share_of_mse": "table.share_of_mse", "errors": "errors", "region_of_record": "region_of_record"}
REGION_CASES = {"regression": {}, "class": {}, "poisson": {}, "hurdle": {}, "mixed": {}, "incomplete": {}, "deep": dict(new_data=X, new_y=rev(OF["y"]), max_depth=3, min_size=5),
                "elsewhere": dict(search_in={"time": OF["time"], "end_time": OF["end_time"]}),
                **{f"{name}_new": {k: v for k, v in new_arguments(name).items() if k != "new_y_upper"} for name in ("negative_binomial", "hurdle", "class", "censored")}}


@pytest.mark.parametrize("name", REGION_CASES)
def test_the_regions_of_systematic_errors_are_rs(name):
    base = "regression" if name in ("deep", "elsewhere") else name.removesuffix("_new")
    check = model(base).check_systematic_error_regions(table_of(base), num_sign_flips=39, k_folds=3, **REGION_CASES[name], **OPTIONS)
    compare("regions", name, check, REGIONS)
    assert check.table["region"] == TEXTS[f"regions.{name}"]
    printed(f"regions.{name}", check)


@pytest.mark.parametrize("name", ["regression", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete", "multiclass"])
def test_the_check_of_extrapolation_is_rs(name):
    far = {"x1": [-1.0, 0.2, 0.5, 3.0, 0.7], "x2": [0.5, 0.5, 9.0, -9.0, 0.1], "g": G[:5]}
    new = {key: values[:5] for key, values in INCOMPLETE.items()} if name == "incomplete" else far
    check = model(name).check_extrapolation(table_of(name), new, plot=False, num_threads=THREADS)
    compare("extrapolation", name, check, {"dissimilarity": "table.dissimilarity", "training": "training", "threshold": "threshold", "weights": "weights"})
    assert [NAN if v is None else float(v) for v in check.table["flagged"]] == WANT[f"extrapolation/{name}.flagged"] and all(v in (True, False, None) for v in check.table["flagged"])
    assert [row + 1 for row in check.table["nearest"]] == WANT[f"extrapolation/{name}.nearest"]  # an index of a row is from 0 here
    assert check.table["outside"] == TEXTS[f"extrapolation.{name}"]
    assert len(check.features) == len(check.weights)
    printed(f"extrapolation.{name}", check)


def test_extrapolation_of_a_model_without_splits_weighs_all_predictors_alike():
    y = [float(i % 7) for i in range(len(OF["x1"]))]
    m = bartmachine.bart_machine(X, y, alpha=1e-12, num_trees=3, num_burn_in=5, num_samples=10, num_chains=1, seed=1)
    check = m.check_extrapolation(X, {"x1": [0.5, 90.0], "x2": [0.5, 0.5], "g": G[:2]}, plot=False, num_threads=THREADS)
    assert list(check.weights) == [1.0] * len(check.weights)
    assert check.table["dissimilarity"][0] < check.table["dissimilarity"][1] and check.table["flagged"][1] is True


def test_the_result_can_be_copied_and_read_as_a_data_frame():
    pd = pytest.importorskip("pandas")
    check = model("ordinal").check_calibration(X, k_folds=3, **OPTIONS)
    for again in (copy.deepcopy(check), pickle.loads(pickle.dumps(check))):
        assert str(again) == str(check) and same(again.p_hat, check.p_hat.ravel(order="F").tolist()) and again.figure.to_json() == check.figure.to_json()
    assert pd.DataFrame(check.table).shape == (6, 6) and {"table", "bins", "p_hat", "text", "figure"} <= set(dir(check)) and "check_calibration" in repr(check)
    with pytest.raises(AttributeError, match="gave no 'pit'"):
        check.pit
    frame = pd.DataFrame(X)
    assert str(model("regression").check_calibration(frame, new_data=frame, new_y=pd.Series(OF["y"]), **OPTIONS)) == \
        str(model("regression").check_calibration(new_data=X, new_y=OF["y"], **OPTIONS))


def test_labels():
    m = model("class")
    want = m.check_calibration(new_data=X, new_y=EVENT, **OPTIONS).text()
    for y in ([str(v) for v in EVENT], np.array(EVENT) == 1, np.array(EVENT, dtype=float)):  # by the value or by the text of the class
        assert m.check_calibration(new_data=X, new_y=y, **OPTIONS).text() == want
    for name in ("class", "ordinal", "class_parts"):
        with pytest.raises(ValueError, match="new_y has levels the model was not trained on: other, 7."):
            model(name).check_calibration(new_data=X, new_y=["other", 7] * (N // 2), **OPTIONS)
    with pytest.raises(ValueError, match="new_y must have a value, not missing, for each row of new_data"):
        m.check_calibration(new_data=X, new_y=[None, *EVENT[1:]], **OPTIONS)


def refused(words, call, *args, **given):
    with pytest.raises(ValueError) as found:
        call(*args, **{**OPTIONS, **given})
    assert words in str(found.value), found.value


def test_what_the_engine_refuses():
    r, main = model("regression"), "needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model."
    other = "needs the training data, which a model loaded from a file does not have: rebuild the model."
    y = rev(OF["y"])
    for name in ("regression", "mixed", "log", "class", "ordinal", "poisson", "hurdle"):
        loaded = bartmachine.from_bytes(model(name).to_bytes())
        words = other if isinstance(loaded, bartmachine.WrapperModel) else main
        refused("check_calibration() " + words, loaded.check_calibration, X)
        refused("check_calibration() " + words, loaded.check_calibration)
        # the model itself still predicts new data
        if f"calibration/{name}_new.statistic" in WANT:
            compare("calibration", f"{name}_new", loaded.check_calibration(num_bins=5, **new_arguments(name), **OPTIONS), TESTS)
    survival, causal = (bartmachine.from_bytes(model(name).to_bytes()) for name in ("survival", "causal"))
    refused("check_survival_predictions() " + other, survival.check_survival_predictions, X)
    compare("survival", "new", survival.check_survival_predictions(num_groups=2, **NEW_SUBJECTS, **OPTIONS), SURVIVAL)
    refused("check_causal_assumptions() " + other, causal.check_causal_assumptions, X)
    with pytest.raises(ValueError, match="needs the training data"):
        bartmachine.from_bytes(r.to_bytes()).check_extrapolation(X, X)
    refused("give the table the model was fitted to", r.check_calibration)
    refused("Give new_data and new_y together.", r.check_calibration, X, new_y=y)
    refused("for each row of new_data", r.check_calibration, new_data=X, new_y=y[:5])
    refused("new_exposure is for count models.", r.check_calibration, new_data=X, new_y=y, new_exposure=1)
    refused("new_data has rows with missing values", r.check_calibration, new_data=INCOMPLETE, new_y=y)
    refused("new_y must be positive", model("log").check_calibration, new_data=X, new_y=[0.0] * N)
    refused("does not support quantile models", model("quantile").check_calibration, X)
    refused("k_folds must be at least 2", r.check_calibration, X, k_folds=81)
    refused("folds_vec must have at least two folds.", r.check_calibration, X, folds_vec=[4] * N)
    refused("folds_vec must have the fold of each", r.check_calibration, X, folds_vec=[1, 2])
    refused("folds_vec must be whole numbers", r.check_calibration, X, folds_vec=[0.5] * N)
    refused("conf_level", r.check_calibration, X, conf_level=1.0)
    refused("num_bins", r.check_calibration, X, num_bins=1)
    refused("see check_calibration()", model("class").check_posterior_predictive, X)
    refused("does not support censored responses", model("censored").check_posterior_predictive, X)
    refused("statistics must have names of statistics", r.check_posterior_predictive, X, statistics=["median"])
    refused("predictions must be", r.check_posterior_predictive, X, predictions="both")
    refused("have an error per level", model("ordinal").check_systematic_error_regions, X)
    refused("search_in must have a row for each of the 80 records; it has 5.", r.check_systematic_error_regions, X, search_in={"a": [1.0] * 5})
    refused("see check_survival_predictions().", model("survival").check_calibration, X)
    refused("needs a model of bart_machine_survival()", r.check_survival_predictions, X)
    refused("new_event must be 1 (or TRUE) for an event", model("survival").check_survival_predictions, **{**NEW_SUBJECTS, "new_event": [2] * N})
    refused("Give new_data, new_time and new_event together.", model("survival").check_survival_predictions, X, new_time=OF["time"])
    refused("above 0 and below 1", model("causal").check_causal_assumptions, X, propensity=[0.0] * N)
    refused("a score, not missing, for each of the 80 training rows", model("causal").check_causal_assumptions, X, propensity=[0.5])
    refused("propensity = FALSE", model("causal_none").check_causal_assumptions, X, propensity="model")
    refused('propensity must be a score for each training row, or "model"', model("causal").check_causal_assumptions, X, propensity="other")
    refused('estimand must be "ATE", "ATT" or "ATC"', model("causal").check_causal_assumptions, X, estimand="ate")
    refused('this object has the class "bartMachineCount"', model("poisson").check_causal_assumptions, X)
    with pytest.raises(ValueError, match="for models of bartMachine"):
        model("poisson").check_extrapolation(X, X, plot=False)
    with pytest.raises(ValueError, match="new_data"):
        r.check_extrapolation(X, plot=False)
    with pytest.raises(TypeError, match="new_y must be numeric"):
        r.check_calibration(new_data=X, new_y=G, plot=False)


def test_the_progress_function_stops_a_check_and_verbose_prints(capsys):
    m, shares = model("regression"), []
    with pytest.raises(bartmachine.Interrupted):
        m.check_calibration(X, progress=lambda share: False, **OPTIONS)
    with pytest.raises(KeyError):
        m.check_calibration(X, progress=lambda share: {}["nothing"], **OPTIONS)
    assert not capsys.readouterr().out
    m.log_predictive_density(X, k_folds=3, seed=3, verbose=True, progress=shares.append)
    said = capsys.readouterr().out.splitlines()
    assert shares and said and all(line.startswith("log_predictive_density: ") for line in said)


def test_one_thread_gives_what_more_give():
    for name in ("mixed", "ordinal", "poisson"):
        one, more = (model(name).check_calibration(X, k_folds=3, seed=3, plot=False, num_threads=threads) for threads in (1, max(THREADS, 2)))
        assert one.text() == more.text() and one.table["statistic"] == more.table["statistic"]


def test_the_defaults_are_the_engines():
    for name, value in _core.default_check_options().items():
        found = [p[name].default for p in (inspect.signature(f).parameters for n, f in inspect.getmembers(bartmachine.BartMachine, inspect.isfunction)
                                           if n in ("check_calibration", "check_posterior_predictive", "check_survival_predictions", "check_systematic_error_regions"))
                 if name in p]
        assert found and set(found) == {value}, name


def test_the_plots():
    plt = pytest.importorskip("matplotlib.pyplot")
    given = dict(seed=3, num_threads=THREADS)
    checks = {
        "calibration of classes": (lambda **o: model("ordinal").check_calibration(X, k_folds=3, **given, **o), [3]),
        "calibration": (lambda **o: model("regression").check_calibration(X, k_folds=3, **given, **o), [2]),
        "predictive": (lambda **o: model("poisson").check_posterior_predictive(X, **given, **o), [4]),
        "survival": (lambda **o: model("survival").check_survival_predictions(X, k_folds=3, **given, **o), [1, 3]),
        "causal": (lambda **o: model("causal").check_causal_assumptions(X, propensity="model", **given, **o), [None] * 3),
        "regions": (lambda **o: model("mixed").check_systematic_error_regions(X, k_folds=3, **given, **o), [1]),
        "extrapolation": (lambda **o: model("mixed").check_extrapolation(X, X, num_threads=THREADS, **o), [1]),
    }
    for what, (call, panels) in checks.items():
        plt.close("all")
        check = call()  # drawn by default, as in R
        assert len(plt.get_fignums()) == len(panels) == len(check.figures), what
        for figure, number in zip(check.figures.values(), panels):
            (part,) = figure.description
            assert number in (None, len(part["panels"])) and figure.png()[:4] == b"\x89PNG"
        drawn = check.plot()
        for figure, one in zip(check.figures.values(), drawn.values() if len(panels) > 1 else [drawn]):
            for panel, ax in zip(figure.description[0]["panels"], one.axes):
                assert ax.get_title(loc="left").startswith(panel["title"])
                names = panel.get("y_categories")
                if names:
                    assert [t.get_text() for t in ax.get_yticklabels()] == names
                said = [label for layer in panel["layers"] if layer["type"] == "texts" for label in layer["labels"]]
                assert [t.get_text() for t in ax.texts] == said
                if panel.get("y_absolute"):
                    assert ax.yaxis.get_major_formatter()(-2.5, 0) == "2.5"
                if panel["legend"]:
                    assert [t.get_text() for t in ax.get_legend().get_texts()] == [e["label"] for e in panel["legend"]["entries"]]
        plt.close("all")
        call(plot=False)
        assert not plt.get_fignums()
    ax = model("class").check_calibration(X, k_folds=3, plot=False, **given).plot().axes[0]  # the points are above the lines, as in R
    assert max(points.get_zorder() for points in ax.collections) > max(line.get_zorder() for line in ax.lines)
    ax = model("causal").check_causal_assumptions(X, propensity="model", plot=False, **given).figures["balance"].draw().axes[0]
    assert ax.get_xlim()[0] < 0  # so that a point at the limit, 0, is seen as a whole
    _, ax = plt.subplots()
    assert model("mixed").check_extrapolation(X, X, plot=False).plot(ax) is ax.figure
    with pytest.raises(ValueError, match="cannot be drawn into one Axes"):
        model("causal").check_causal_assumptions(X, k_folds=3, plot=False).plot(ax)
    plt.close("all")
