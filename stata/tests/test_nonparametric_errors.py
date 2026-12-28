"""Models with nonparametric errors against what R gives (bindings/reference/dpm, make_dpm_reference.R), through the functions the ado files call: the bytes of the
files, every number that the commands give with ==, and R's texts (with 2 threads, the build time masked)"""
import csv
import re

import pytest

from conftest import REFERENCE
from test_diagnostics import same, values_file
from test_extended import DATA, OPTIONS, predicted, summary

FOLDER = REFERENCE / "dpm"
MISSING = {**DATA, "x2": [None if i % 7 == 2 else v for i, v in enumerate(DATA["x2"])]}
MODELS = {
    "plain": (DATA, ""),
    "linear": (DATA, "linear_covariates(x2) error_prior(nu(5) q(0.9) mean_scale(5) concentration(0.7))"),
    "missing": (MISSING, "use_missing_data error_prior(max_clusters(20) power(0))"),
    "mean": (DATA, "s_sq_y(var)"),
}
TEXTS = {name: text.strip("\n") for name, text in re.findall(r"^== (\S+)\n(.*?)(?=^== |\Z)", (FOLDER / "messages.txt").read_text(encoding="utf-8"), re.M | re.S)}


def on_2_cores(text):
    """The number of cores of a summary masked, which is 1 without OpenMP: R's texts have 2"""
    return re.sub(r"(built in \S+ secs) on [0-9]+ cores?,", r"\1 on 2 cores,", text)


def csv_columns(path):
    with open(path, newline="") as f:
        header, *rows = csv.reader(f)
    return {name: [float(row[j]) for row in rows] for j, name in enumerate(header)}


@pytest.mark.parametrize("name", MODELS)
def test_the_models_are_rs(stata, name, tmp_path):
    data, options = MODELS[name]
    want = values_file(FOLDER / f"{name}.txt")
    file = (FOLDER / f"{name}.bart").read_bytes()
    for model, threads in (("one", 1), ("bartmachine", 2)):
        stata.set_data(data)
        result = stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=f"nonparametric_errors {options} {OPTIONS} threads({threads}) name({model})")
        assert result.macros["method"] == "nonparametric_errors" and [float(result.macros["sigsq_mean"])] == want["summary.sigsq_mean"]
        stata.ok("save", model=model, file=str(tmp_path / f"{model}.bart"), options="")
        assert (tmp_path / f"{model}.bart").read_bytes() == file
    result = stata.ok("convergence", model="bartmachine", options="threads(2)")
    assert result.shown.strip("\n") == TEXTS[f"{name}.convergence"]
    result = stata.call("check", model="bartmachine", kind="error_normality", options="")
    assert result.rc == 198 and "does not assume normal errors" in result.error
    stata.ok("use", file=str(FOLDER / f"{name}.bart"), options="name(loaded)", m_results="__res")
    for model, state in (("bartmachine", "fit"), ("loaded", "loaded")):
        stata.set_data({column: values[:9] for column, values in data.items()})
        assert on_2_cores(summary(stata, model)) == TEXTS[f"{name}.{state}"]
        assert same(predicted(stata, model, "mean"), want["mean"])
        assert same(predicted(stata, model, "credible", 2), want["lower"] + want["upper"])
        assert same(predicted(stata, model, "prediction", 2), want["prediction_lower"] + want["prediction_upper"])
        assert same(predicted(stata, model, "prediction level(80)", 2), want["prediction_80_lower"] + want["prediction_80_upper"])
        assert same(predicted(stata, model, "draws", draws=True), want["draws"])
        # the density of the errors, a row per point
        path = tmp_path / "density.csv"
        result = stata.ok("error_density", model=model, file=str(path), options="replace", clevel="95")
        got = csv_columns(path)
        assert list(got) == ["grid", "density", "ci_lower_bd", "ci_upper_bd"] and (result.macros["num_points"], result.macros["num_draws"]) == ("201", "100")
        assert got["grid"] == want["density.grid"] and got["density"] == want["density.density"]
        assert got["ci_lower_bd"] + got["ci_upper_bd"] == want["density.intervals"]
        assert [float(result.macros["num_clusters_mean"])] == want["summary.num_clusters_mean"]
        stata.ok("error_density", model=model, file=str(path), options="grid(-1(0.5)1) level(80) replace", clevel="95")
        got = csv_columns(path)
        assert got["density"] == want["density_at.density"] and got["ci_lower_bd"] + got["ci_upper_bd"] == want["density_at.intervals"]
        # and a row per draw
        stata.ok("error_density", model=model, file=str(path), options="grid(-1 -0.5 0 0.5 1) draws replace", clevel="95")
        got = csv_columns(path)
        assert list(got) == ["draw", "num_clusters", "concentration", *(f"density{i}" for i in range(1, 6))]
        assert got["num_clusters"] == want["density.num_clusters"] and got["concentration"] == want["density.concentration"]
        assert [v for draw in zip(*(got[f"density{i}"] for i in range(1, 6))) for v in draw] == want["density_at.density_posterior_samples"]
        stata.ok("sigsqs", model=model, file=str(path), options="replace")
        assert csv_columns(path)["sigsq"] == want["sigsqs"]
        if "beta" in want:
            stata.ok("linear_part", model=model, file=str(path), options="replace")
            assert csv_columns(path)["beta_x2"] == want["beta"]
    values = stata.ok("summary_values", model="bartmachine", options="", clevel="95").macros
    for key in ("sigsq_mean", "num_clusters_mean", "rmse", "rhat"):
        assert [float(values[key])] == want["summary." + key], key
    assert abs(float(values["zero_mean_p_val"]) - want["summary.zero_mean_p_val"][0]) < 1e-9  # R's own t-test
    assert values["normality_p_val"] == "."


def test_what_is_refused(stata, tmp_path):
    stata.set_data({**DATA, "high": [float(v > 1) for v in DATA["y"]]})

    def refused(options, message, depvar="y", command="fit", rc=198):
        result = stata.call(command, depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} threads(1)")
        assert result.rc == rc and message in result.error, result.error

    refused("nonparametric_errors heteroskedastic", "heteroskedastic")
    refused("nonparametric_errors random_intercepts(g)", "random_intercepts")
    refused("nonparametric_errors censored(cens)", "censored")
    refused("nonparametric_errors response_transform(log)", "response_transform", depvar="time")
    refused("nonparametric_errors num_warm_start(2)", "num_warm_start")
    refused("nonparametric_errors classification", "numeric response", depvar="high")
    refused("nonparametric_errors error_prior(nu(2))", "above 2")
    refused("nonparametric_errors error_prior(df(2))", "it has df")
    refused("nonparametric_errors error_prior(nu)", "parts with their values")
    refused("error_prior(nu(5))", "only used with")
    result = stata.call("fit_cv", depvar="y", indepvars="x1 x2 g", factorvars="g", options="nonparametric_errors num_trees_cvs(5) k_cvs(2) k_folds(2) seed(1) nolog threads(1)")
    assert result.rc == 198 and "nonparametric_errors" in result.error
    stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=f"nonparametric_errors {OPTIONS}")
    for command, options in (("cv", "k_folds(2)"), ("importance", "num_replicates(2)"), ("permtest", "num_permutations(2)")):
        assert stata.call(command, model="bartmachine", options=options).rc == 198
    path = str(tmp_path / "d.csv")
    stata.ok("error_density", model="bartmachine", file=path, options="", clevel="95")
    assert stata.call("error_density", model="bartmachine", file=path, options="", clevel="95").rc == 602  # it is there
    for options in ("", "nononparametric_errors", "linear_covariates(x2)"):
        stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS}")
        result = stata.call("error_density", model="bartmachine", file=path, options="replace", clevel="95")
        assert result.rc == 198 and "nonparametric_errors" in result.error
