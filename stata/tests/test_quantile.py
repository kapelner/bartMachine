"""The models of a quantile (option quantile()) against what R gives (bindings/reference/quantile, make_quantile_reference.R), through the functions the ado files
call: the bytes of the files, every number with ==, and R's texts (with 2 threads, the build time masked)"""
import re

import pytest

from conftest import REFERENCE
from test_diagnostics import values_file
from test_extended import DATA, LABELS, N, NEW, OPTIONS, draws_file, predicted, summary

FOLDER = REFERENCE / "quantile"
MODELS = {"upper": "quantile(0.8)", "upper_k2": "quantile(0.8) k(2)", "mixed": "quantile(0.3) linear_covariates(x2) random_intercepts(g)"}
ERRORS = ("check_loss", "PseudoR1", "share_below")


def on_2_cores(text):
    """The number of cores of a summary masked, which is 1 without OpenMP: R's texts have 2"""
    return re.sub(r"(built in \S+ secs) on [0-9]+ cores?,", r"\1 on 2 cores,", text)


def text_of(name):
    found = re.search(rf"^== {re.escape(name)}\n(.*?)(?=^== |\Z)", (FOLDER / "messages.txt").read_text(encoding="utf-8"), re.M | re.S)
    return found.group(1).strip("\n")


def fit(stata, options, more="threads(2)", depvar="y"):
    stata.set_data({**DATA, "back": DATA["y"][::-1], "fold": [1.0 + i % 3 for i in range(N)]}, LABELS)
    return stata.ok("fit", depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} {OPTIONS} {more}")


def number(result, name):
    text = result.macros[name]
    return None if text == "." else float(text)


@pytest.mark.parametrize("name", MODELS)
def test_the_models_are_rs(stata, name, tmp_path):
    want, file = values_file(FOLDER / f"{name}.txt"), (FOLDER / f"{name}.bart").read_bytes()
    assert fit(stata, MODELS[name]).macros["method"] == "quantile"
    fit(stata, MODELS[name], "threads(1) name(one)")
    for model in ("bartmachine", "one"):
        stata.ok("save", model=model, file=str(tmp_path / f"{model}.bart"), options="")
        assert (tmp_path / f"{model}.bart").read_bytes() == file
    assert stata.ok("use", file=str(FOLDER / f"{name}.bart"), options="name(loaded)", m_results="__res").macros["method"] == "quantile"
    for model, state in (("bartmachine", "fit"), ("loaded", "loaded")):
        stata.set_data({**NEW, "g": [*NEW["g"][:9], "d"]} if name == "mixed" else NEW, LABELS)
        assert on_2_cores(summary(stata, model)) == text_of(f"{name}.{state}")
        assert predicted(stata, model, "mean") == want["mean"]
        assert predicted(stata, model, "credible", 2) == want["lower"] + want["upper"]
        assert predicted(stata, model, "draws", draws=True) == want["draws"]
        for what in ("prediction", "sd", "sddraws"):
            result = stata.call("predict", newvars="a b"[:3 if what == "prediction" else 1], model=model, options=what, clevel="95")
            assert result.rc == 198 and "does not support quantile models" in result.error
        if name == "mixed":
            assert draws_file(stata, model, "linear_part", tmp_path / "d.csv")[1] == want["beta"] + want["random_intercepts"] + want["tau_sq"]
        values = stata.ok("summary_values", model=model, options="")
        for key in ("quantile", "prior_k", "sigsq_mean", *((*ERRORS, "rhat", "sig_sq_est") if state == "fit" else ())):
            assert number(values, key) == want[f"summary.{key}"][0], key
        assert [number(values, key) for key in ("sigma", "rmse", "L1_err", "PseudoRsq", "normality_p_val")] == [None] * 5
        stata.set_data({**DATA, "back": DATA["y"][::-1]}, LABELS)
        errors = stata.ok("errors", varlist="back", model=model, options="generate(predicted) threads(2)")
        assert stata.column("predicted") == want["test.y_hat"] and errors.macros["classification"] == "0"
        assert [number(errors, key) for key in ERRORS] == [want[f"test.{key}"][0] for key in ERRORS]
        assert [number(errors, key) for key in ("L1_err", "L2_err", "rmse", "PseudoRsq")] == [None] * 4
        assert stata.call("check", model=model, kind="error_normality", options="").rc != 0
        assert stata.call("importance", model=model, options="num_replicates(2)").rc == 198


def test_k_fold_cv_gives_the_check_loss(stata, tmp_path):
    want = values_file(FOLDER / "cv.txt")
    given = "num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7)"
    for name in ("upper", "upper_k2"):
        fit(stata, MODELS[name])
        # a loaded model, whose other options are given again, and a plain one with the option
        stata.ok("use", file=str(FOLDER / f"{name}.bart"), options="name(loaded) depvar(y)", m_results="__res")
        stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=f"{OPTIONS} name(plain)")
        for model, more in (("bartmachine", ""), ("loaded", given), ("plain", MODELS[name])):
            stata.ok("cv", model=model, options=f"folds_vec(fold) generate(oof) {more} nolog")
            assert stata.column("oof1") == want[f"{name}.y_hat"], model
            del stata.state.variables["oof1"]
            errors, _, names = stata.matrix("m_errors")
            assert dict(zip(names, errors[0])) == {key: want[f"{name}.{key}"][0] for key in ERRORS}


def test_the_default_of_k_and_what_is_refused(stata, tmp_path):
    def file(options):
        fit(stata, options)
        stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="replace")
        return (tmp_path / "m.bart").read_bytes()

    assert file("quantile(0.8)") == file("quantile(0.8) k(5)") != file("quantile(0.8) k(2)")
    assert file("") == file("k(2)")

    def refused(message, options, depvar="y", command="fit"):
        result = stata.call(command, depvar=depvar, indepvars="x1 x2 g", factorvars="g", options=f"{options} nolog")
        assert result.rc == 198 and message in result.error, result.error

    for bad in ("0", "1", "-0.1", "1.1"):
        refused("strictly between 0 and 1", f"quantile({bad})")
    refused("censored", "quantile(0.5) censored(cens)", "time")
    refused("heteroskedastic", "quantile(0.5) heteroskedastic")
    refused("exp() of the predictions", "quantile(0.5) response_transform(log)", "time")
    refused("num_warm_start", "quantile(0.5) num_warm_start(2)")
    refused("must be numeric", "quantile(0.5) classification", "event")
    refused("must be numeric", "quantile(0.5) ordinal", "level")
    refused("check loss", "quantile(0.5)", command="fit_cv")
