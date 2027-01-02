"""The checks of models (check_calibration, log_predictive_density, check_posterior_predictive, check_survival_predictions, check_causal_assumptions,
check_systematic_error_regions, check_extrapolation) against what R gives (bindings/reference/diagnostics, make_diagnostics_reference.R), through the functions the ado files
call: every number with == (Stata's missing is NaN) and every text line for line. The models and arguments are those of cpp_tests/test_model_checks.py."""
import re
from types import SimpleNamespace

import pytest

import host
from conftest import REFERENCE, STATA, THREADS, TOUSE, Stata, read
from test_diagnostics import column_of, same, values_file

FOLDER = REFERENCE / "diagnostics"
PARTS = ("calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival")
WANT = {f"{part}/{name}": values for part in PARTS for prefix in ("", "more_") for name, values in values_file(FOLDER / f"{prefix}{part}.txt").items()}


def texts_file(path):
    out = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.startswith("== "):
            lines = out[line[3:]] = []
        else:
            lines.append(line)
    return out


TEXTS = {("print/" if file == "printed" else "") + name: lines for file in ("texts", "more_texts", "printed") for name, lines in texts_file(FOLDER / f"{file}.txt").items()}
# What Stata cannot reach: no language has soft splits, bart_machine has no option for num_mc of the probit method, and statistics that are functions have no form in Stata
UNREACHED = re.compile(r"(\w+/soft\.|\w+/probit(_new)?\.|predictive/functions\.|predictive\.functions$|print/predictive\.functions$)")
COMMANDS = ("check_calibration", "log_predictive_density", "check_posterior_predictive", "check_survival_predictions", "check_causal_assumptions", "check_systematic_error_regions",
            "check_extrapolation")
DATA = read(REFERENCE / "wrappers" / "data.csv", str)
OF = {name: [float(v) for v in values] for name, values in DATA.items() if name != "g"}
N = len(OF["y"])
LEVEL = [0 if v <= 0.8 else 1 if v <= 1.6 else 2 for v in OF["y"]]
CODES = {"low": 0, "mid": 1, "high": 2}
SMALL = "num_trees(10) num_burn_in(50) num_samples(100) num_chains(1) seed(11)"
COUNTS = [float(round(3 * v)) for v in OF["y_hurdle"]]
RESPONSES = {**OF, "count": COUNTS, "level": LEVEL, "log_time": WANT["survival/aft.response"]}  # log() of another platform may differ in the last bit
XS = {"indepvars": "x1 x2 g", "factorvars": "g"}
# every model: the command of the plugin, the outcome, the options (and the second variable)
MODELS = {
    "regression": ("fit", "y", ""),
    "heteroskedastic": ("fit", "y", "heteroskedastic num_variance_trees(5)"),
    "nonparametric": ("fit", "y", "nonparametric_errors"),
    "log": ("fit", "time", "response_transform(log)"),
    "mixed": ("fit", "y", "linear_covariates(x2) random_intercepts(g)"),
    "censored": ("fit", "time", "y_upper(upper)"),
    "poisson": ("count", "count", ""),
    "negative_binomial": ("count", "count", "family(negative_binomial) exposure(exposure1)"),
    "hurdle": ("hurdle", "y_hurdle", ""),
    "class": ("fit", "event", "classification"),
    "ordinal": ("fit", "level", "ordinal"),
    "multiclass": ("fit", "level", "classification multiclass_method(probit_independent)"),
    "class_parts": ("fit", "event", "classification linear_covariates(x2) random_intercepts(g)"),
    "ordinal_parts": ("fit", "level", "ordinal linear_covariates(x2)"),
    "log_parts": ("fit", "time", "response_transform(log) heteroskedastic num_variance_trees(5) linear_covariates(x2)"),
    "incomplete": ("fit", "y", "use_missing_data missing_indicators"),
    "sequential": ("fit", "level", "classification multiclass_method(sequential)"),
    "logit": ("fit", "level", "classification multiclass_method(logit)"),
    "quantile": ("fit", "y", "quantile(0.3) k(5)"),
    "settings": ("fit", "y", "s_sq_y(var) num_trees(5) num_chains(2)"),
    "discrete": ("survival", "time", "", "event"),
    "grid": ("survival", "time", "num_time_points(8)", "event"),
    "aft": ("fit", "log_time", "y_upper(log_upper)"),
    "causal": ("causal", "y", "", "treatment"),
    "causal_binary": ("causal", "event", "binary", "treatment"),
    "causal_scores": ("causal", "y", "propensity(given)", "treatment"),
    "causal_none": ("causal", "y", "nopropensity level(90)", "treatment"),
    "bcf": ("bcf", "y", "num_effect_trees(5)", "treatment"),
}
used = set()


def tempnames(command):
    """The matrices for which the ado file has a temporary name"""
    return re.findall(r"\bbm_(m_\w+)", re.search(r"^ +tempname (.*)$", (STATA / f"{command}.ado").read_text(encoding="utf-8"), re.M).group(1)) if command != "log_predictive_density" else []


def columns(incomplete=False):
    """The observations of the data (1 to 80), then the 5 far ones of check_extrapolation, whose responses are missing"""
    x1, g = list(OF["x1"]), list(DATA["g"])
    if incomplete:
        for i in range(2, 73, 10):
            x1[i] = None
        for i in range(4, 65, 20):
            g[i] = ""
    out = {"x1": x1 + [-1.0, 0.2, 0.5, 3.0, 0.7], "x2": OF["x2"] + [0.5, 0.5, 9.0, -9.0, 0.1], "g": g + DATA["g"][:5]}
    upper = [t if e else None for t, e in zip(OF["time"], OF["event"])]
    more = {**{k: v for k, v in RESPONSES.items() if k not in out}, "upper": upper, "log_upper": [t if e else None for t, e in zip(RESPONSES["log_time"], OF["event"])],
            "exposure1": [1 + v for v in OF["x1"]], "exposure2": [1 + v for v in OF["x2"]], "folds_vec": [7, 2, 9, 2] * 20, "given": [0.3 + 0.4 * v for v in OF["x1"]],
            "one_fold": [4] * N, "zero": [0] * N}
    for name in ("y", "time", "y_hurdle", "event", "count", "level", "upper"):
        more["new_" + name] = more[name][::-1]
    more["new_half"], more["new_other"] = [0.5] * N, [3] * N
    return {**out, **{name: [None if v is None else float(v) for v in values] + [None] * 5 for name, values in more.items()}}


LABELS = {name: {0: "low", 1: "mid", 2: "high"} for name in ("level", "new_level")}
# The classes of a multiclass model are in the order of their labels here; that of the reference is low, mid, high: the last is called more
MULTICLASS = ("multiclass", "sequential", "logit")
OF_CLASSES = {name: {0: "low", 1: "mid", 2: "more"} for name in LABELS}
ALL = [1.0] * N + [0.0] * 5


class Checks(Stata):
    """The commands on models that are fitted once"""

    fitted = set()

    def data_of(self, model, touse=None):
        self.set_data(columns(model == "incomplete"), OF_CLASSES if model in MULTICLASS else LABELS, touse or ALL)

    def fit(self, name):
        if name not in self.fitted:
            command, depvar, options, *second = MODELS[name]
            self.data_of(name)
            given = " ".join(word for word in SMALL.split() if word.split("(")[0] + "(" not in options)
            self.ok(command, depvar=depvar, options=f"{options} {given} name({name}) threads({THREADS}) nolog", clevel="95", **XS, **dict(zip(["secondvar"], second)))
            self.fitted.add(name)

    def run(self, command, model, options="", rows=None, threads=THREADS, **macros):
        """The check as its ado file calls it. The results by R's names: numbers by column, and what generate() keeps"""
        self.fit(model)
        self.data_of(model, rows)
        stub = "" if command == "check_posterior_predictive" else "generate(k)"
        seed = "" if command == "check_extrapolation" else "seed(3)"
        self.state.matrices = {}
        result = self.call(command, model=model, options=f"{options} {seed} {stub} threads({threads}) nolog", clevel="95", **macros)
        if result.rc != 0:
            return result
        out = {}
        for name in [m for m in host.state.matrices]:
            macro = next(k for k, v in self.state.locals.items() if v == name and k.startswith("bm_m_"))[3:]
            assert macro in tempnames(command), f"{command}.ado has no name for {macro}"
            values, names, cols = self.matrix(macro)
            result.macros["rows_" + macro[2:]] = names
            for j, column in enumerate(cols):
                out[f"{macro[2:]}.{column}"] = column_of(values, j)
        result.numbers, result.kept = out, {name[2:]: self.column(name) for name in self.state.variables if name.startswith("k_")}
        return result


@pytest.fixture(scope="module")
def checks():
    host.state.reset()
    host._call("drop", names="_all")
    Checks.fitted = set()
    return Checks()


def same_as(name, values):
    used.add(name)
    assert same(values, WANT[name]), (name, values[:5], WANT[name][:5])


def same_text(name, lines):
    used.add(name)
    assert lines == TEXTS[name], name


def shown(name, result):
    if name in TEXTS:
        lines = re.sub(r"\bmore\b", "high", result.shown).split("\n")[:-1]
        assert lines[:len(TEXTS[name])] == TEXTS[name], (name, result.shown)
        used.add(name)


def in_order(result, name, count):
    """The variables <name>1, <name>2, ... of generate(), one after the other"""
    return [v for j in range(1, count + 1) for v in result.kept[f"{name}{j}"][:N]]


def new_arguments(name):
    """The outcome of the new data, and the options"""
    more = {"poisson": "new_exposure(exposure2)", "negative_binomial": "new_exposure(exposure2)", "censored": "new_y_upper(new_upper)"}
    return "new_" + MODELS[name][1], more.get(name, "")


def quoted(text):
    return re.findall(r'"([^"]*)"', text)


OF_CALIBRATION = [name.split("/")[1][:-len(".pointwise")] for name in WANT if name.startswith("density/") and name.endswith(".pointwise") and not UNREACHED.match(name)]
SOME = [9, 24, 49, 74, 89, 94, 98]  # the levels of the coverage in the reference files


def same_calibration(name, result):
    want = f"calibration/{name}."
    tests = {column: result.numbers["table." + column] for column in ("statistic", "df", "p_value")}
    for column, values in tests.items():
        same_as(want + column, values)
    assert set(result.numbers["table.n"]) == {N} and result.macros["n"] == str(N)
    if want + "folds" in WANT:
        same_as(want + "folds", result.kept["folds"][:N])
    else:
        assert "folds" not in result.kept
    if "pit" in result.kept:
        assert result.macros["rows_table"] == ["location", "spread", "skewness", "omnibus", "coverage"] and result.macros["levels"] == ""
        same_as(want + "pit", result.kept["pit"][:N])
        same_as(want + "density", result.numbers["histogram.density"])
        assert result.numbers["histogram.from"] == [b / 5 for b in range(5)] and result.numbers["histogram.to"] == [(b + 1) / 5 for b in range(5)]
        for end in ("lower", "upper"):
            assert len(set(result.numbers["histogram." + end])) == 1
            same_as(want + "density_" + end, result.numbers["histogram." + end][:1])
        for column in ("from", "to", "n", "coverage", "lower", "upper"):
            same_as(want + "group_" + column, result.numbers["coverage_by_prediction." + column])
        for to, column in {"coverage": "coverage", "coverage_lower": "lower", "coverage_upper": "upper"}.items():
            same_as(want + to, [result.numbers["coverage." + column][i] for i in SOME])
        assert result.numbers["coverage.level"] == [i / 100 for i in range(1, 100)]
        return
    levels = [level.replace("more", "high") for level in quoted(result.macros["levels"])]
    assert levels == (["1", "0"] if "class" in name.split("_") else ["low", "mid", "high"])
    of_two = len(levels) == 2
    assert [row.replace("more", "high") for row in result.macros["rows_table"]] == [("_1" if of_two else level) + "_" + test for level in (levels[:1] if of_two else levels) for test in ("location", "spread")]
    # one level: every row of the bins has the same text
    same_as(want + "bin_level", [v - 1 for v in result.numbers["bins.level"]])
    for to, column in {"predicted": "predicted", "observed": "observed", "lower": "lower", "upper": "upper", "bin_n": "n"}.items():
        same_as(want + to, result.numbers["bins." + column])
    same_as(want + "calibration_error", result.numbers["calibration_error.calibration_error"])
    same_as(want + "p_hat", in_order(result, "p_hat", len(levels)))


@pytest.mark.parametrize("name", OF_CALIBRATION)
def test_calibration_and_density_are_rs(checks, name):
    if name == "settings":
        result = checks.run("log_predictive_density", name, "k_folds(inf)")
    else:
        base = name[:-4] if name.endswith("_new") else name
        depvar, options = new_arguments(base) if base != name else ("", "k_folds(3)")
        result = checks.run("check_calibration", base, "num_bins(5) " + options, depvar=depvar)
        assert result.rc == 0, result.error
        same_calibration(name, result)
        shown("print/calibration." + name, result)
        assert result.macros["num_commands"] != "0"
        result = checks.run("log_predictive_density", base, options, depvar=depvar)
    assert result.rc == 0, result.error
    for column in ("log_density", "se", "mean"):
        same_as(f"density/{name}.{column}", [float(result.macros[column])])
    same_as(f"density/{name}.pointwise", result.kept["pointwise"][:N])
    shown("print/density." + name, result)


def test_the_folds_given_are_used(checks):
    same_calibration("given_folds", checks.run("check_calibration", "regression", "num_bins(5) folds_vec(folds_vec)"))
    same_calibration("given_groups", checks.run("check_calibration", "regression", "num_bins(5) k_folds(3) num_groups(3) coverage_level(0.8)"))


PREDICTIVE = ("observed", "mean", "lower", "upper", "p_value")


def same_predictive(name, result):
    assert result.rc == 0, result.error
    for column in PREDICTIVE:
        same_as(f"predictive/{name}.{column}", result.numbers["table." + column])
    names = result.macros["statistics"].split()
    assert result.macros["rows_table"] == names
    same_as(f"predictive/{name}.replicated", [v for statistic in names for v in result.numbers["replicated." + statistic]])


@pytest.mark.parametrize("name", ["regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"])
def test_the_posterior_predictive_check_is_rs(checks, name, tmp_path):
    six = "mean variance skewness min max share_zeros"
    result = checks.run("check_posterior_predictive", name, f"statistics({six}) num_draws(40)", file=str(tmp_path / "sets"))
    same_predictive(name, result)
    assert result.macros["statistics"] == six and result.numbers["table.num_draws"] == [40] * 6
    of_file = read(tmp_path / "sets.csv")
    assert list(of_file) == six.split() and same([v for column in of_file.values() for v in column], WANT[f"predictive/{name}.replicated"])
    assert "option replace" in checks.run("check_posterior_predictive", name, "num_draws(40)", file=str(tmp_path / "sets")).error
    result = checks.run("check_posterior_predictive", name, f"statistics({six}) num_draws(40) predictions(out_of_fold) k_folds(3)")
    same_predictive(name + "_folds", result)


def test_the_default_statistics_are_rs(checks):
    for name, model in (("log_parts", "log_parts"), ("poisson_default", "poisson")):
        result = checks.run("check_posterior_predictive", model)
        same_predictive(name, result)
        same_text("predictive." + name, result.macros["statistics"].split())
        shown("print/predictive." + name, result)
    # more sets than a matrix of Stata/BE has rows
    result = checks.run("check_posterior_predictive", "settings", "num_draws(1000)")
    assert result.rc == 0 and result.numbers["table.num_draws"][0] <= 1000


SURVIVAL = {"estimate": "summary.estimate", "n": "risk_groups.n", "observed": "risk_groups.observed", "expected": "risk_groups.expected", "statistic": "risk_groups.statistic",
            "p_value": "risk_groups.p_value", "time": "brier.time", "brier": "brier.brier", "brier_km": "brier.brier_km", "scaled_brier": "brier.scaled_brier",
            "lower": "summary.lower", "upper": "summary.upper", "predicted": "curves.predicted", "km": "curves.observed", "km_lower": "curves.lower", "km_upper": "curves.upper",
            "at_risk": "curves.at_risk"}
NEW_TIMES = {"depvar": "new_time", "secondvar": "new_event"}
OF_SURVIVAL = [("discrete", "discrete", "k_folds(3)", {}), ("grid", "grid", "k_folds(3) times(0.5 1 2)", {}), ("aft", "aft", "k_folds(3)", {}),
               ("new", "discrete", "num_groups(2)", NEW_TIMES), ("aft_new", "aft", "", NEW_TIMES), ("time", "censored", "k_folds(3) nolog_scale", {}),
               ("time_new", "censored", "nolog_scale times(0.5 1.0) num_groups(1)", NEW_TIMES),
               ("settings", "discrete", "level(80) num_groups(5) folds_vec(folds_vec)", {})]


@pytest.mark.parametrize("name, model, options, new", OF_SURVIVAL, ids=[row[0] for row in OF_SURVIVAL])
def test_the_survival_check_is_rs(checks, name, model, options, new):
    result = checks.run("check_survival_predictions", model, options, **new)
    assert result.rc == 0, result.error
    for to, column in SURVIVAL.items():
        same_as(f"survival/{name}.{to}", result.numbers[column])
    used.add("survival/aft.response")
    if name == "grid":
        same_as("survival/grid.survival", in_order(result, "survival", 3))
    assert result.macros["rows_summary"] == ["concordance", "integrated_brier", "integrated_brier_km", "scaled_brier"]
    if name == "discrete":
        assert result.macros["rows_risk_groups"] == ["_1_highest_risk", "_2", "_3_lowest_risk", "all"] and set(result.numbers["curves.group"]) == {1, 2, 3}
    assert ("folds" in result.kept) == (not new) and result.macros["title"] in result.shown
    shown("print/survival." + name, result)
    if f"print/survival.{name}.digits5" in TEXTS:
        shown(f"print/survival.{name}.digits5", checks.run("check_survival_predictions", model, options + " digits(5)", **new))


OF_CAUSES = [("folds", "causal", "k_folds(3)"), ("model", "causal", "propensity(model) estimand(ATT)"), ("given", "causal", "propensity(given) estimand(atc)"),
             ("binary", "causal_binary", "k_folds(3)"), ("bcf", "bcf", "k_folds(3)"), ("scores", "causal_scores", "k_folds(3)"), ("none", "causal_none", "k_folds(3)")]


@pytest.mark.parametrize("name, model, options", OF_CAUSES, ids=[row[0] for row in OF_CAUSES])
def test_the_causal_check_is_rs(checks, name, model, options):
    result = checks.run("check_causal_assumptions", model, options)
    assert result.rc == 0, result.error
    for key in [k for k in WANT if k.startswith(f"causal/{name}.")]:
        result_name = key[len(f"causal/{name}."):]
        same_as(key, result.kept[result_name][:N] if result_name in ("propensity", "weights") else result.numbers[result_name])
    assert result.macros["estimand"] == {"model": "ATT", "given": "ATC"}.get(name, "ATE") and result.macros["propensity_source"] and result.macros["title"] in result.shown
    shown("print/causal." + name, result)
    if f"print/causal.{name}.digits5" in TEXTS:
        shown(f"print/causal.{name}.digits5", checks.run("check_causal_assumptions", model, options + " digits(5)"))


OF_REGIONS = [("regression", "regression", ""), ("class", "class", ""), ("poisson", "poisson", ""), ("hurdle", "hurdle", ""), ("deep", "regression", "max_depth(3) min_size(5)"),
              ("elsewhere", "regression", "search_in(time end_time)"), ("mixed", "mixed", ""), ("incomplete", "incomplete", "")] + [
              (name + "_new", name, "") for name in ("negative_binomial", "hurdle", "class", "censored")]


@pytest.mark.parametrize("name, model, options", OF_REGIONS, ids=[row[0] for row in OF_REGIONS])
def test_the_regions_are_rs(checks, name, model, options):
    depvar, more = new_arguments(model) if name.endswith("_new") or name == "deep" else ("", "k_folds(3)")
    result = checks.run("check_systematic_error_regions", model, f"num_sign_flips(39) {options} {more if model != 'censored' else ''}", depvar=depvar)
    assert result.rc == 0, result.error
    for column in ("n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"):
        same_as(f"regions/{name}.{column}", result.numbers["table." + column])
    for kept in ("errors", "region_of_record"):
        same_as(f"regions/{name}.{kept}", result.kept[kept][:N])
    same_text("regions." + name, quoted(result.macros["regions"]))
    assert result.macros["rows_table"] == [f"region{i + 1}" for i in range(len(TEXTS["regions." + name]))]
    shown("print/regions." + name, result)


@pytest.mark.parametrize("name", ["regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"])
def test_the_extrapolation_is_rs(checks, name):
    rows = [1.0] * 5 + [0.0] * N if name == "incomplete" else [0.0] * N + [1.0] * 5
    at = slice(0, 5) if name == "incomplete" else slice(N, N + 5)
    checks.fit(name)
    checks.data_of(name)
    checks.state.variables["fitted"] = [float(v) for v in ALL]
    kept_data = checks.data_of
    checks.data_of = lambda model, touse=None: (kept_data(model, touse), checks.state.variables.update(fitted=[float(v) for v in ALL]))
    try:
        result = checks.run("check_extrapolation", name, rows=rows, esample="fitted")
    finally:
        del checks.data_of
    assert result.rc == 0, result.error
    want = f"extrapolation/{name}."
    for column in ("dissimilarity", "flagged", "nearest"):
        same_as(want + column, result.numbers["table." + column])
        assert result.kept[column][at] == result.numbers["table." + column]
    same_as(want + "training", result.kept["training"][:N])
    same_as(want + "threshold", [float(result.macros["threshold"])])
    same_as(want + "weights", result.numbers["feature_weights.weight"])
    known = quoted(result.macros["outside"])
    same_text("extrapolation." + name, ["" if v is None else known[int(v) - 1] for v in result.kept["outside"][at]] if "outside" in result.kept else [""] * 5)
    assert result.macros["rows_table"] == [f"obs{i + 1}" for i in range(at.start, at.stop)]
    shown("print/extrapolation." + name, result)


def test_nothing_of_the_reference_is_left_out(request):
    """Runs last of the comparisons: every number and text that Stata can reach was compared"""
    if len(request.session.items) < 60:
        pytest.skip("only with the other tests of this file")
    left = [name for name in [*WANT, *TEXTS] if name not in used and not UNREACHED.match(name)]
    assert not left, left


def refused(checks, words, command, model, options="", rc=198, **macros):
    result = checks.run(command, model, options, **macros)
    assert result.rc == rc and words in result.error, (command, model, options, result.rc, result.error)


def test_what_a_check_refuses(checks):
    calibration, predictive, regions = "check_calibration", "check_posterior_predictive", "check_systematic_error_regions"
    survival, causal, extrapolation = "check_survival_predictions", "check_causal_assumptions", "check_extrapolation"
    r = "regression"
    refused(checks, "check_calibration() does not support survival models: see check_survival_predictions().", calibration, "discrete")
    refused(checks, "check_calibration() does not support quantile models (this one was built with quantile = 0.3)", calibration, "quantile")
    refused(checks, 'this object has the class "bartMachineBCF"', calibration, "bcf")
    refused(checks, "log_predictive_density() does not support survival models", "log_predictive_density", "discrete")
    refused(checks, "for the probabilities of a classification model see check_calibration().", predictive, "class")
    refused(checks, "check_posterior_predictive() does not support censored responses", predictive, "censored")
    refused(checks, "statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)", predictive, r, "statistics(median)")
    refused(checks, "binary classification models, not for ordinal ones, which have an error per level.", regions, "ordinal")
    refused(checks, "does not support censored responses, whose errors are not known", regions, "censored")
    refused(checks, "needs a model of bart_machine_survival()", survival, r)
    refused(checks, "There are no events, so there is nothing to compare", survival, "discrete", depvar="new_time", secondvar="zero")
    refused(checks, "new_event must be 1 (or TRUE) for an event", survival, "discrete", depvar="new_time", secondvar="new_other")
    refused(checks, "times must be positive and increase", survival, "discrete", "times(2 1)")
    refused(checks, "propensity = FALSE", causal, "causal_none", "propensity(model)")
    refused(checks, "above 0 and below 1", causal, "causal", "propensity(zero)")
    refused(checks, 'this object has the class "bartMachineCount"', causal, "poisson")
    refused(checks, "for models of bartMachine()", extrapolation, "poisson", esample=TOUSE)
    # new data
    refused(checks, "new_y must be positive: the model is one of log(y).", calibration, "log", depvar="zero")
    refused(checks, "new_y must have whole numbers: the model is of counts.", calibration, "poisson", depvar="new_half")
    refused(checks, "new_other has levels the model was not trained on: 3", calibration, "multiclass", depvar="new_other")
    refused(checks, "new_exposure is for count models.", calibration, r, "new_exposure(1)", depvar="new_y")
    refused(checks, "new_y_upper is for models built with censored or y_upper", calibration, r, "new_y_upper(new_y)", depvar="new_y")
    refused(checks, "new_exposure() is for new data", calibration, "poisson", "new_exposure(exposure2)")
    refused(checks, "new_y_upper() is for new data", "log_predictive_density", "censored", "new_y_upper(upper)")
    # settings
    folds = "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out)."
    refused(checks, folds, calibration, r, "k_folds(81)")
    refused(checks, folds, calibration, r, "k_folds(1)")
    refused(checks, "folds_vec must have at least two folds.", calibration, r, "folds_vec(one_fold)")
    refused(checks, "must hold the fold of every observation of the fit", calibration, r, "folds_vec(new_half)")
    refused(checks, "level() must be between 10", calibration, r, "level(100)")
    refused(checks, "num_bins", calibration, r, "num_bins(1)")
    refused(checks, "num_groups must be at least 1", survival, "discrete", "num_groups(0)")
    refused(checks, "max_depth must be from 1 to 10", regions, r, "max_depth(11)")
    refused(checks, "min_size() must be at least 2", regions, r, "min_size(0)")
    refused(checks, "num_sign_flips must be at least 1", regions, r, "num_sign_flips(0)")
    # the command's own
    refused(checks, "estimand() must be ATE, ATT or ATC", causal, "causal", "estimand(all)")
    refused(checks, "predictions() must be in_sample or out_of_fold", predictive, r, "predictions(new)")
    refused(checks, "digits() must be between 1 and 15", calibration, r, "digits(0) k_folds(2)")
    refused(checks, "name() is for the graph", calibration, r, "k_folds(2) noplot name(g)")
    refused(checks, "option verbose not allowed", calibration, r, "verbose")
    refused(checks, "string variable", regions, r, "search_in(g)", rc=109)
    refused(checks, "variable nothing not found", calibration, r, "folds_vec(nothing)", rc=111)
    checks.fit(r)
    checks.data_of(r)
    checks.state.variables["k_pit"] = [0.0] * (N + 5)
    assert checks.call(calibration, model=r, options="generate(k) k_folds(2) nolog", clevel="95").rc == 110


def test_search_in_takes_factors(checks):
    result = checks.run("check_systematic_error_regions", "regression", "num_sign_flips(19) k_folds(3) search_in(i.g x2) noplot")
    assert result.rc == 0, result.error
    assert result.macros["num_commands"] == "0" and all(re.search(r"\bg_|x2", region) for region in quoted(result.macros["regions"]))


def test_new_data_with_missing_values(checks):
    """Observations without the outcome or a predictor that the model needs are left out, as Stata's estimation commands do"""
    checks.fit("regression")
    checks.data_of("regression", [1.0] * (N + 5))  # the last 5 have no response
    result = checks.ok("check_calibration", model="regression", depvar="new_y", options="num_bins(5) seed(3) generate(k) nolog", clevel="95")
    assert "(5 of the observations chosen left out" in result.shown and result.macros["n"] == str(N)
    assert same(checks.column("k_pit"), WANT["calibration/regression_new.pit"] + [None] * 5)
    assert checks.call("check_calibration", model="regression", depvar="new_y", options="nolog", clevel="95", touse="zero").rc == 2000
    # the data of the fit in another order would be paired with other responses
    checks.set_data({name: values[:N][::-1] for name, values in columns().items()}, LABELS)
    for command in COMMANDS[:3]:
        assert "order changed" in checks.call(command, model="regression", options="nolog", clevel="95").error
    checks.data_of("regression", [1.0] * 10 + [0.0] * (N - 5))
    assert checks.call("check_calibration", model="regression", options="nolog", clevel="95").rc == 459


def test_a_loaded_model_checks_new_data_only(checks, tmp_path):
    main = "() needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model."
    other = "() needs the training data, which a model loaded from a file does not have: rebuild the model."

    def again(name):
        checks.fit(name)
        checks.data_of(name)
        path = str(tmp_path / f"{name}.bart")
        checks.ok("save", model=name, file=path, options="")
        checks.ok("use", file=path, options="name(loaded)")
        checks.fitted.add("loaded")

    for name in ("regression", "mixed", "log", "class", "ordinal", "multiclass", "poisson", "hurdle"):
        again(name)
        refused(checks, "check_calibration" + (other if name in ("poisson", "hurdle") else main), "check_calibration", "loaded")
        depvar, options = new_arguments(name)
        result = checks.run("check_calibration", "loaded", "num_bins(5) " + options, depvar=depvar)
        assert result.rc == 0, result.error
        same_calibration(name + "_new", result)
        if f"regions/{name}_new.statistic" in WANT:
            result = checks.run("check_systematic_error_regions", "loaded", "num_sign_flips(39) " + options, depvar=depvar)
            assert same(result.numbers["table.statistic"], WANT[f"regions/{name}_new.statistic"])
        if name == "regression":
            refused(checks, "check_extrapolation" + main, "check_extrapolation", "loaded", esample=TOUSE)
        if name == "poisson":
            refused(checks, "check_posterior_predictive" + other, "check_posterior_predictive", "loaded")
    again("discrete")
    refused(checks, "check_survival_predictions" + other, "check_survival_predictions", "loaded")
    result = checks.run("check_survival_predictions", "loaded", "num_groups(2)", **NEW_TIMES)
    assert same(result.numbers["summary.estimate"], WANT["survival/new.estimate"])
    again("causal")
    refused(checks, "check_causal_assumptions" + other, "check_causal_assumptions", "loaded")


def test_break_stops_every_check(checks):
    for command, model in zip(COMMANDS, ("regression", "multiclass", "mixed", "discrete", "causal", "hurdle", "regression")):
        checks.fit(model)
        checks.data_of(model)
        checks.state.polls, checks.state.break_at_poll = 0, 1
        try:
            options = "predictions(out_of_fold) nolog" if command == "check_posterior_predictive" else "nolog"
            result = checks.call(command, model=model, options=options, clevel="95", esample=TOUSE)
        finally:
            checks.state.break_at_poll = 0
        assert result.rc == 1 and "--Break--" in result.error, command


def test_the_threads_do_not_matter(checks):
    one, two = (checks.run("check_calibration", "mixed", "k_folds(3)", threads=t) for t in (1, 2))
    assert one.numbers == two.numbers and one.kept == two.kept and one.shown == two.shown


def test_the_graphs(checks):
    """Every figure becomes graph commands, a graph per figure; tests/stata_model_checks.do draws them in Stata"""
    for command, model, options, names in (
            ("check_calibration", "regression", "k_folds(3)", ["g_1", "g_2", "g_3", "g"]), ("check_calibration", "ordinal", "k_folds(3)", ["g_1", "g_2", "g_3", "g"]),
            ("check_posterior_predictive", "poisson", "", ["g_1", "g_2", "g_3", "g_4", "g"]),
            ("check_survival_predictions", "discrete", "k_folds(3)", ["g_brier", "g_risk_groups_1", "g_risk_groups_2", "g_risk_groups_3", "g_risk_groups"]),
            ("check_causal_assumptions", "causal", "propensity(model)", ["g_overlap", "g_balance", "g_sensitivity"]),
            ("check_systematic_error_regions", "mixed", "k_folds(3)", ["g"]), ("check_extrapolation", "mixed", "", ["g"])):
        result = checks.run(command, model, options + " name(g)", esample=TOUSE)
        assert result.rc == 0, result.error
        data, commands = host.graph_data(int(result.macros["num_commands"]))
        assert [re.search(r"name\((\w+), replace\)", text).group(1) for text in commands] == names, command
        for text in commands:
            assert all(name in data for name in re.findall(r"\bp\d+_\w+", text))
        if command == "check_posterior_predictive":  # the observed share of zeros, 0.5, is beyond the bars; four panels make the graph higher
            assert float(re.search(r"xscale\(range\(\S+ ([\d.]+)\)\)", commands[0]).group(1)) > 0.5 and "ysize(8.8)" in commands[-1]
            assert commands[0].index("(bar ") < commands[0].index("(pcspike ")  # the line stands before the bars
        if command == "check_causal_assumptions":
            overlap, balance, sensitivity = commands
            assert re.search(r'ylabel\([^)]*-\d+\S* "\d', overlap)  # the counts of the untreated go down, without their sign
            assert re.search(r'ylabel\(1 `?"', balance) and "angle(horizontal)" in balance
            assert "text(" in sensitivity and "lpattern(dash)" in sensitivity
        if command == "check_systematic_error_regions":
            assert re.search(r'ylabel\(1 `""[^"]*" "', commands[0])  # labels of two lines
