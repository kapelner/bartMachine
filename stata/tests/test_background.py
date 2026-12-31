"""Models that are built in the background: the option nowait, bart_machine_progress, bart_machine_stop and bart_machine_wait, through the functions the ado files call"""
import time

import pytest

LONG = 2_000_000  # far more samples than any test waits for
OPTIONS = "num_trees(10) num_burn_in(20) num_chains(1) seed(3) threads(2) nolog"
N = 120
PART = {by: [i * by % 1 for i in range(1, N + 1)] for by in (0.6180339887, 0.7548776662, 0.5698402910)}
A, B, NOISE = PART.values()
Y = [1 + 5 * a + e for a, e in zip(A, NOISE)]
DATA = {"y": Y, "a": A, "b": B, "two": [float(v > 4) for v in Y], "three": [1.0 + (v > 3) + (v > 5) for v in Y], "lost": [float(v > 5) for v in Y]}
KINDS = {"regression": ("y", ""), "thin": ("y", "thin(2)"), "classes": ("two", "classification"), "quantile": ("y", "quantile(0.8)"),
         "log": ("y", "response_transform(log)"), "nonparametric": ("y", "nonparametric_errors"), "heteroskedastic": ("y", "heteroskedastic"),
         "linear": ("y", "linear_covariates(b)"), "censored": ("y", "censored(lost)"), "ordinal": ("three", "ordinal")}


def fit(stata, depvar="y", options="", samples=40, call="ok"):
    stata.set_data(DATA)
    return getattr(stata, call)("fit", depvar=depvar, indepvars="a b", factorvars="", options=f"{OPTIONS} num_samples({samples}) {options}")


def bytes_of(stata, name, folder):
    path = folder / f"{name}.bart"
    stata.ok("save", model=name, file=str(path), options="replace")
    return path.read_bytes()


def until_samples(stata, name, num=5):
    give_up = time.monotonic() + 60
    while float(stata.ok("progress", options=f"name({name})").macros["num_samples_completed"]) < num and time.monotonic() < give_up:
        time.sleep(0.01)


@pytest.mark.parametrize("kind", KINDS)
def test_the_model_is_that_of_a_fit_that_waits(stata, kind, tmp_path):
    depvar, options = KINDS[kind]
    waited = fit(stata, depvar, f"{options} name(waited)")
    began = fit(stata, depvar, f"{options} name(built) nowait")
    assert began.macros["building"] == "1" and "in the background" in began.shown and "building" not in waited.macros
    assert stata.call("predict", newvars="p", model="built", options="mean").rc == 301  # no model yet
    stata.set_data({"other": [1.0]})  # the data may go
    done = stata.ok("wait", options="name(built)")
    for name in ("num_samples", "num_chains", "classification", "num_classes", "method", "classes", "class0", "class1", "features", "indepvars_out", "depvar_out", "n", "rhat", "sigsq_mean"):
        assert done.macros[name] == waited.macros[name], name
    assert bytes_of(stata, "built", tmp_path) == bytes_of(stata, "waited", tmp_path)
    now = stata.ok("progress", options="name(built)")
    assert [now.macros[m] for m in ("progress", "num_samples_completed", "done", "stopped", "failed", "time_remaining")] == ["1", "40", "1", "0", "0", "."]
    assert "40 / 40 draws after the burn-in" in now.shown
    assert stata.ok("wait", options="name(built)").macros["name"] == "built"  # again
    stata.ok("drop", names="built waited")
    assert stata.call("progress", options="name(built)").rc == 301


@pytest.mark.parametrize("options", ["", "thin(3)", "heteroskedastic"])
def test_a_stopped_model_is_that_of_a_shorter_run(stata, options, tmp_path):
    fit(stata, options=f"{options} nowait name(early)", samples=LONG)
    until_samples(stata, "early")
    now = stata.ok("progress", options="name(early)")
    assert now.macros["done"] == "0" and 0 < float(now.macros["progress"]) < 1 and float(now.macros["time_remaining"]) > 0
    values, rows, _ = stata.matrix("m_iterations")
    assert len(values) == 1 and rows == ["chain1"] and values[0][0] >= 5
    assert "Stopping" in stata.ok("stop", options="name(early)").shown
    samples = int(stata.ok("wait", options="name(early)").macros["num_samples"])
    assert 5 <= samples < LONG
    fit(stata, options=f"{options} name(shorter)", samples=samples)
    assert bytes_of(stata, "early", tmp_path) == bytes_of(stata, "shorter", tmp_path)
    assert "Nothing to stop" in stata.ok("stop", options="name(early)").shown
    assert stata.ok("progress", options="name(early)").macros["stopped"] == "1"
    stata.ok("drop", names="early shorter")


def test_the_commands_that_fit_again_have_the_draws_of_a_stopped_model(stata):
    fit(stata, options="nowait", samples=LONG)
    until_samples(stata, "bartmachine", 50)
    stata.ok("stop", options="")
    stata.ok("wait", options="")
    stata.set_data(DATA)
    began = time.monotonic()
    stata.ok("cv", model="bartmachine", options="k_cvs(2) k_folds(2) nolog threads(2)", clevel="95")
    assert time.monotonic() - began < 60  # and not two million


@pytest.mark.parametrize("kind", ["regression", "classes", "log", "heteroskedastic", "ordinal"])
def test_the_checks_are_those_of_a_model_that_waited(stata, kind):
    depvar, options = KINDS[kind]
    fit(stata, depvar, f"{options} name(waited)")
    fit(stata, depvar, f"{options} name(built) nowait")
    stata.ok("wait", options="name(built)")
    stata.set_data(DATA)
    shown = [stata.ok("check_calibration", model=name, options="k_folds(2) seed(5) threads(2) nolog noplot", clevel="95").shown for name in ("waited", "built")]
    assert shown[0] == shown[1] and shown[0]
    stata.set_data({**DATA, "a": B})
    assert stata.call("check_calibration", model="built", options="k_folds(2) nolog noplot", clevel="95").rc == 459
    stata.ok("drop", names="built waited")


def test_stopped_in_the_burn_in_there_is_no_model(stata):
    stata.set_data(DATA)
    stata.ok("fit", depvar="y", indepvars="a", factorvars="", options=f"num_trees(10) num_burn_in({LONG}) num_samples(10) num_chains(1) seed(1) nowait name(none)")
    stata.ok("stop", options="name(none)")
    result = stata.call("wait", options="name(none)")
    assert result.rc == 198 and "burn-in" in result.error
    stata.ok("drop", names="none")


def test_dropping_and_replacing(stata):
    for _ in range(3):
        fit(stata, options="nowait name(again)", samples=LONG)  # each takes the place of the one before
    fit(stata, options="name(again)")  # so does a model
    assert stata.call("wait", options="name(again)").rc == 301
    fit(stata, options="nowait name(gone)", samples=LONG)
    assert "gone" in stata.ok("drop", names="_all").macros["dropped"].split()


def test_what_is_refused(stata):
    three = fit(stata, "three", "classification nowait", call="call")
    assert three.rc == 198 and "unordered classes" in three.error
    stata.set_data(DATA)
    cv = stata.call("fit_cv", depvar="y", indepvars="a b", factorvars="", options=f"{OPTIONS} nowait")
    assert cv.rc == 198 and "nowait" in cv.error
    wrong = fit(stata, options="nowait num_trees(0)", call="call")
    assert wrong.rc == 198 and "num_trees" in wrong.error
    fit(stata, options="name(whole)")
    result = stata.call("wait", options="name(whole)")
    assert result.rc == 301 and "complete already" in result.error
