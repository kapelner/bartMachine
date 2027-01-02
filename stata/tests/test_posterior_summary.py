"""The option summarize_posterior_via() against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R), through the functions the ado files call: every
number with ==, and R's two warnings"""
import pytest

from conftest import REFERENCE, read
from test_diagnostics import values_file
from test_extended import DATA, LABELS, N, OPTIONS

FOLDER = REFERENCE / "posterior_summary"
WANT = values_file(FOLDER / "numbers.txt")
WARNINGS = (FOLDER / "warnings.txt").read_text(encoding="utf-8").splitlines()
VIA = ("mean", "median", "mode")
MODELS = {"upper": "quantile/upper.bart", "heteroskedastic": "extended/heteroskedastic.bart", "of_log": "extended/of_log.bart", "unreliable": "posterior_summary/unreliable.bart"}


def same(result, names, want):
    assert [float(result.macros[name]) for name in names] == [WANT[f"{want}.{name}"][0] for name in names]


@pytest.mark.parametrize("name", MODELS)
def test_models_with_additions(stata, name):
    stata.ok("use", file=str(REFERENCE / MODELS[name]), options="name(loaded)", m_results="__res")
    for via in VIA:
        stata.set_data({**DATA, "back": DATA["y"][::-1]}, LABELS)
        result = stata.ok("predict", newvars="p", model="loaded", options=f"summarize_posterior_via({via}) threads(2)", clevel="95")
        assert stata.column("p") == WANT[f"{name}.{via}"]
        assert result.shown.strip() == (WARNINGS[0] if (name, via) == ("unreliable", "mean") else "")
        assert f"Posterior {via}" in result.macros["labels"]
        if name == "upper":
            same(stata.ok("errors", varlist="back", model="loaded", options=f"summarize_posterior_via({via})"), ("check_loss", "PseudoR1", "share_below"), f"test_upper.{via}")
    if name in ("of_log", "unreliable"):  # the held-out RMSE is that of the means
        bad = name == "unreliable"
        shown = stata.ok("summary_values", model="loaded", options="threads(2)", depvar="time").shown
        assert shown.startswith("held-out statistics (n = ") and shown.count("rows are posterior means") == bad and (WARNINGS[0] in shown) == bad
    result = stata.call("predict", newvars="a b", model="loaded", options="credible summarize_posterior_via(median)", clevel="95")
    assert result.rc == 198 and "is of the prediction" in result.error


def test_a_plain_model(stata):
    data = read(REFERENCE / "regression" / "data.csv", str)
    columns = {"x1": [float(v) for v in data["x1"]], "x2": [float(v) for v in data["x2"]], "group": data["group"], "back": [float(v) for v in data["y"][::-1]]}
    stata.ok("use", file=str(REFERENCE / "regression" / "model.bart"), options="name(loaded)", m_results="__res")
    for via in VIA:
        stata.set_data(columns)
        stata.ok("predict", newvars="p", model="loaded", options=f"summarize_posterior_via({via})", clevel="95")
        assert stata.column("p") == WANT[f"regression.{via}"]
        same(stata.ok("errors", varlist="back", model="loaded", options=f"summarize_posterior_via({via})"), ("L1_err", "L2_err", "rmse"), f"test.{via}")
    result = stata.call("predict", newvars="q", model="loaded", options="summarize_posterior_via(average)", clevel="95")
    assert result.rc == 198 and "must be mean, median or mode" in result.error


def test_k_fold_cv(stata):
    noise = "heteroskedastic num_variance_trees(5)"
    cases = {"cv": ("y", ""), "cv_hetero": ("y", noise), "cv_log": ("time", "response_transform(log)"),
             "cv_unreliable": ("time", f"response_transform(log) {noise} variance_prior_sd(10)")}
    for name, (y, given) in cases.items():
        stata.set_data({**DATA, "fold": [1.0 + i % 3 for i in range(N)]}, LABELS)
        stata.ok("fit", depvar=y, indepvars="x1 x2 g", factorvars="g", options=f"{OPTIONS} {given}")
        for via in VIA:
            result = stata.ok("cv", model="bartmachine", options=f"folds_vec(fold) generate(oof) summarize_posterior_via({via}) nolog")
            assert stata.column("oof1") == WANT[f"{name}.{via}.y_hat"]
            del stata.state.variables["oof1"]
            errors, _, names = stata.matrix("m_errors")
            assert dict(zip(names, errors[0])) == {key: WANT[f"{name}.{via}.{key}"][0] for key in ("L1_err", "L2_err", "rmse", "PseudoRsq")}
            assert (WARNINGS[1] in result.shown) == ((name, via) == ("cv_unreliable", "mean"))
        assert stata.draw("plot_y_vs_yhat", "intervals(prediction) threads(2)").shown.count("rows are posterior means") == (name == "cv_unreliable")
    stata.ok("fit", depvar="event", indepvars="x1 x2 g", factorvars="g", options=f"{OPTIONS} classification")
    for command, more in (("cv", {}), ("predict", dict(newvars="c", clevel="95"))):
        result = stata.call(command, model="bartmachine", options="summarize_posterior_via(median)", **more)
        assert result.rc == 198 and "is for regressions" in result.error
