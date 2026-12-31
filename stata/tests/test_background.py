"""Models that are built in the background: the option nowait, bart_machine_progress, bart_machine_watch, bart_machine_stop and bart_machine_wait, through the functions the ado files call"""
import time

import pytest

import host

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


def watch(stata, options):
    """One look of bart_machine_watch: the macros, and the commands and numbers of its graph (None: no chain has begun)"""
    now = stata.ok("watch", options=options)
    count = int(now.macros["num_commands"])
    return now, host.graph_data(count) if count else None


@pytest.mark.parametrize("kind", ["regression", "classes", "heteroskedastic", "linear", "ordinal"])
def test_a_build_that_is_watched_is_that_of_a_fit(stata, kind, tmp_path):
    depvar, options = KINDS[kind]
    fit(stata, depvar, f"{options} name(waited)", samples=300)
    fit(stata, depvar, f"{options} name(built) nowait", samples=300)
    done = "0"
    while done == "0":  # as bart_machine_watch.ado
        now, graph = watch(stata, "name(built) time_delay_in_seconds(0.1)")
        done = now.macros["done"]
        if done == "0":
            stata.ok("watch_wait", options="name(built) time_delay_in_seconds(0.1)")
    assert "300 / 300 draws after the burn-in" in now.shown and now.macros["name"] == "built" and now.macros["once"] == "0"
    data, commands = graph
    assert len(commands) == 1 and commands[0].startswith("twoway (line ") and "name(bartmachine, replace)" in commands[0]
    assert ('title("Sigsq by MCMC Iteration"' if kind in ("regression", "linear") else 'title("Number of Leaves by MCMC Iteration"') in commands[0]
    assert 'subtitle("Split R-hat (ESS): f(x) ' in commands[0] and "xline(20, " in commands[0]
    iterations = [v for v in data["p1_l1_x"] if v is not None]
    assert max(iterations) <= 320 and len(iterations) > 200  # but for what is beyond the limits of the axis, at the start
    stata.ok("wait", options="name(built)")
    assert bytes_of(stata, "built", tmp_path) == bytes_of(stata, "waited", tmp_path)
    stata.ok("drop", names="built waited")


def test_watching_a_build_that_runs(stata):
    fit(stata, options="nowait name(early)", samples=LONG)
    until_samples(stata, "early")
    now, graph = watch(stata, "name(early) once")
    assert now.macros["done"] == "0" and now.macros["once"] == "1" and graph is not None
    stata.state.polls, stata.state.break_at_poll = 0, 2
    try:
        assert stata.call("watch_wait", options="name(early) time_delay_in_seconds(60)").rc == 1  # Break
    finally:
        stata.state.break_at_poll = 0
    macros = stata.ok("progress", options="name(early)").macros
    assert macros["done"] == "0" and macros["stopped"] == "0"  # the build goes on
    for wrong in ("0", "0.05", "-1"):
        result = stata.call("watch", options=f"name(early) time_delay_in_seconds({wrong})")
        assert result.rc == 198 and "time_delay_in_seconds" in result.error
    stata.ok("drop", names="early")
    fit(stata, "three", "classification nowait name(several)")
    result = stata.call("watch", options="name(several) once")
    assert result.rc == 198 and "There is nothing to plot: this kind of model does not show its draws while it is built." in result.error
    stata.ok("drop", names="several")
    assert stata.call("watch", options="name(early)").rc == 301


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
    wrong = fit(stata, options="nowait num_trees(0)", call="call")
    assert wrong.rc == 198 and "num_trees" in wrong.error
    fit(stata, options="name(whole)")
    result = stata.call("wait", options="name(whole)")
    assert result.rc == 301 and "complete already" in result.error


# ---- the models that have several forests or fits, and cross-validations: as python/tests/test_background_kinds.py

THREADS = "threads(2) nolog"
SMALL = f"num_trees(8) num_burn_in(20) seed(3) {THREADS}"
WHOLE = [int(4 * v) for v in B]
MORE = {**DATA, "z": [float(v < 0.3 + 0.4 * b) for v, b in zip(NOISE, B)], "time": [1.0 + w for w in WHOLE], "event": [float(v < 0.7) for v in NOISE],
        "cause": [float(int(3 * v)) for v in NOISE], "zeros": [0.0 if v > 0.6 else y for v, y in zip(B, Y)], "count": [float(int(3 * a + 2 * v)) for a, v in zip(A, NOISE)],
        "scores": [0.3 + 0.4 * b for b in B], "exposure": [1 + b for b in B], "above": [2.0 if y > 4 else 1.0 for y in Y],
        "varying": [5 * a + (e - 0.5) * (6 if b > 0.5 else 0.2) for a, b, e in zip(A, B, NOISE)]}
# of recurrent events: 60 subjects with two records each, an event in the first of some and the end of the follow-up in the second
LONG_DATA = {"who": [float(i // 2) for i in range(N)], "time": [float(1 + i % 2 * 2) for i in range(N)], "event": [float(i % 2 == 0 and i % 6 != 0) for i in range(N)],
             "a": [A[i // 2] for i in range(N)], "b": [B[i // 2] for i in range(N)]}
# kind: the command of the plugin, the response, the second variable, the options
SEVERAL = {
    **{method: ("fit", "three", "", f"classification multiclass_method({method})") for method in ("sequential", "probit_independent", "probit", "logit")},
    "survival": ("survival", "time", "event", ""), "competing_risks": ("competing_risks", "time", "cause", ""), "recurrent": ("recurrent", "time", "event", "id(who)"),
    "hurdle": ("hurdle", "zeros", "", ""), "count": ("count", "count", "", "family(negative_binomial) exposure(exposure)"), "causal_without_scores": ("causal", "y", "z", "nopropensity"),
}
CAUSAL = {"causal": ("causal", "y", "z", "level(90)"), "bcf": ("bcf", "y", "z", "num_effect_trees(5) level(90)")}
GIVEN = {"options", "depvar", "secondvar", "indepvars", "factorvars", "touse", "integer"}


def begin(stata, kind, options, call="ok"):
    command, depvar, second, own = {**SEVERAL, **CAUSAL}[kind]
    stata.set_data(LONG_DATA if kind == "recurrent" else MORE)
    return getattr(stata, call)(command, depvar=depvar, secondvar=second, indepvars="a b", factorvars="", options=f"{SMALL} {own} {options}")


def posted(stata, result, but=()):
    """All that the ado file posts to e(): its macros and matrices"""
    macros = {name: value for name, value in result.macros.items() if name not in GIVEN and name not in but and not name.startswith("m_")}
    return macros, {name: stata.matrix(name) for name in ("m_inclusion", "m_results", "m_cv_stats", "m_cv_trials") if stata.state.locals["bm_" + name] in stata.state.matrices}


def same_file(stata, a, b, folder):
    assert bytes_of(stata, a, folder) == bytes_of(stata, b, folder)


@pytest.mark.parametrize("num_chains", [1, 2])
@pytest.mark.parametrize("kind", [*SEVERAL, *CAUSAL])
def test_a_model_of_several_forests_is_that_of_a_fit_that_waits(stata, kind, num_chains, tmp_path):
    options = f"num_samples(31) num_chains({num_chains})"
    want = posted(stata, begin(stata, kind, f"{options} name(waited)"), but={"name"})
    began = begin(stata, kind, f"{options} name(built) nowait")
    assert began.macros["building"] == "1" and "in the background" in began.shown
    stata.state.matrices.clear()
    stata.set_data({"other": [1.0]})
    command = SEVERAL.get(kind, CAUSAL.get(kind))[0]
    who = stata.ok("built_by", options="name(built)").macros
    assert who["builder"] == ("bart_machine" if command == "fit" else f"bart_machine_{command}") and who["name"] == "built"
    for _ in range(2):  # and again
        assert posted(stata, stata.ok("wait", options="name(built)"), but={"name"}) == want
    same_file(stata, "built", "waited", tmp_path)
    now = stata.ok("progress", options="name(built)").macros
    assert [now[m] for m in ("progress", "num_samples_completed", "done", "stopped", "failed")] == ["1", "31", "1", "0", "0"]
    assert now["has_convergence"] == "0" and now["sampling_error"] == now["cross_validated"] == "."
    stata.ok("drop", names="built waited")


@pytest.mark.parametrize("num_chains", [1, 2])
@pytest.mark.parametrize("kind", SEVERAL)
def test_a_stopped_model_of_several_forests_is_that_of_a_shorter_run(stata, kind, num_chains, tmp_path):
    begin(stata, kind, f"num_samples({LONG}) num_chains({num_chains}) name(early) nowait")
    until_samples(stata, "early")
    stata.ok("stop", options="name(early)")
    samples = int(stata.ok("wait", options="name(early)").macros["num_samples"])
    assert 2 <= samples < LONG
    got, same = bytes_of(stata, "early", tmp_path), False
    for chains in range(1, num_chains + 1):  # a chain that had not begun is left out where the forests are updated in turn
        begin(stata, kind, f"num_samples({samples}) num_chains({chains}) name(shorter)")
        same = same or bytes_of(stata, "shorter", tmp_path) == got
    assert same
    stata.ok("drop", names="early shorter")


@pytest.mark.parametrize("kind", CAUSAL)
def test_a_stopped_causal_model_has_all_of_its_propensity_scores(stata, kind):
    # the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
    begin(stata, kind, f"num_samples({20_000 if kind == 'causal' else LONG}) num_chains(1) name(early) nowait")
    until_samples(stata, "early")
    stata.ok("stop", options="name(early)")
    done = stata.ok("wait", options="name(early)")
    assert int(done.macros["num_samples"]) >= 5 and "propensity" in done.macros["roles"]
    values, rows, _ = stata.matrix("m_results")
    assert rows == ["ATE", "ATT", "ATC"] and all(v is not None for row in values for v in row)
    if kind == "bcf":  # whose propensity model has the same length in the shorter run
        begin(stata, kind, f"num_samples({done.macros['num_samples']}) num_chains(1) name(shorter)")
        assert stata.matrix("m_results")[0] == values
    stata.ok("drop", names="_all")


def test_stopped_too_early_there_is_no_model_of_several_forests(stata):
    for kind in SEVERAL:
        command, depvar, second, own = SEVERAL[kind]
        stata.set_data(LONG_DATA if kind == "recurrent" else MORE)
        stata.ok(command, depvar=depvar, secondvar=second, indepvars="a b", factorvars="", options=f"num_trees(8) {THREADS} {own} num_samples(10) num_burn_in({LONG}) name(none) nowait")
        stata.ok("stop", options="name(none)")
        result = stata.call("wait", options="name(none)")
        assert result.rc == 198 and "burn-in" in result.error, kind
        assert stata.ok("progress", options="name(none)").macros["failed"] == "0"
    for kind, (command, depvar, second, own) in CAUSAL.items():
        stata.set_data(MORE)
        stata.ok(command, depvar=depvar, secondvar=second, indepvars="a b", factorvars="", options=f"num_trees(8) {THREADS} {own} num_samples({LONG}) num_burn_in({LONG}) name(none) nowait")
        stata.ok("stop", options="name(none)")
        result = stata.call("wait", options="name(none)")
        # the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        assert result.rc == 198 and ("propensity scores" in result.error or (kind == "bcf" and "burn-in" in result.error)), kind
    stata.ok("drop", names="none")


def test_the_progress_of_several_forests(stata):
    begin(stata, "competing_risks", f"num_samples({LONG}) num_chains(2) name(p) nowait")
    until_samples(stata, "p", 1)
    now = stata.ok("progress", options="name(p)")
    assert "% of the work" in now.shown and now.macros["models"] == "event_1 event_2" and now.macros["num_iterations"] == "."
    values, rows, columns = stata.matrix("m_iterations")
    assert rows == ["chain1", "chain2"] and columns == ["event_1", "event_2"] and len(values) == 2 and len(values[0]) == 2
    assert stata.matrix("m_num_iterations")[2] == columns and all(v > 0 for v in stata.matrix("m_num_iterations")[0][0])
    assert 0 < float(now.macros["progress"]) < 1 and float(now.macros["time_remaining"]) > 0
    begin(stata, "causal", f"num_samples({LONG}) num_chains(1) name(p) nowait")
    give_up = time.monotonic() + 60
    while time.monotonic() < give_up:
        now = stata.ok("progress", options="name(p) noconvergence").macros
        if stata.matrix("m_iterations")[0][0][0] > 100:
            break
        time.sleep(0.01)
    assert now["models"] == "propensity outcome" and now["num_samples_completed"] == "0" and 0 < float(now["progress"]) < 0.5
    for kind, models in (("sequential", '"1 vs later" "2 vs later"'), ("hurdle", "zero positive"), ("probit", "")):
        begin(stata, kind, "num_samples(10) num_chains(2) name(p) nowait")
        now = stata.ok("progress", options="name(p)").macros
        assert now["models"] == models and (now["num_iterations"] == ".") == (models != ""), kind
        assert stata.matrix("m_iterations")[1] == ["chain1", "chain2"]
    stata.ok("drop", names="p")


def test_the_convergence_so_far(stata):
    options = "num_burn_in(20) num_samples(60) num_chains(2)"

    def build(depvar, own):
        stata.set_data(MORE)
        stata.ok("fit", depvar=depvar, indepvars="a b", factorvars="", options=f"num_trees(10) seed(3) {THREADS} {own} name(c) nowait")

    build("y", options)
    stata.ok("wait", options="name(c)")
    now = stata.ok("progress", options="name(c)")
    values, rows, columns = stata.matrix("m_convergence")
    assert rows == ["f_x", "sigsq"] and columns == ["rhat", "ess_bulk", "ess_tail"]
    assert [now.macros[m] for m in ("has_convergence", "conv_reason", "conv_num_rows", "conv_num_chains", "conv_num_draws", "conv_every")] == ["1", "", "50", "2", "30", "1"]
    assert float(now.macros["sampling_error"]) > 0
    assert "Split R-hat (ESS): f(x) " in now.shown and "; 2 chains of 30 draws." in now.shown and "Sampling error of the mean prediction: 0." in now.shown
    assert float(stata.ok("summary_values", model="c", options="").macros["rhat"]) == values[0][0]
    quiet = stata.ok("progress", options="name(c) noconvergence")
    assert quiet.macros["has_convergence"] == "0" and quiet.macros["sampling_error"] == "." and "R-hat" not in quiet.shown
    build("y", options.replace("num_burn_in(20)", f"num_burn_in({LONG})"))
    now = stata.ok("progress", options="name(c)")
    assert now.macros["conv_reason"] == "too few draws after the burn-in" and now.macros["sampling_error"] == "."
    assert stata.matrix("m_convergence")[0][0] == [None, None, None]
    build("three", f"{options} ordinal")
    stata.ok("wait", options="name(c)")
    now = stata.ok("progress", options="name(c)")
    assert stata.matrix("m_convergence")[1] == ["f_x"] and now.macros["sampling_error"] == "." and "Sampling error" not in now.shown
    stata.ok("drop", names="c")


def test_dropped_builds_of_every_kind_end(stata):
    began = time.monotonic()
    for kind in [*SEVERAL, *CAUSAL]:
        begin(stata, kind, f"num_samples({LONG}) name(gone) nowait")
    stata.ok("drop", names="gone")
    assert time.monotonic() - began < 60


def test_mistakes_are_found_at_the_start(stata):
    for kind in [*SEVERAL, *CAUSAL]:
        wrong = begin(stata, kind, "num_samples(-3) nowait name(wrong)", call="call")
        assert wrong.rc == 198 and "num_samples" in wrong.error, kind
    stata.set_data({**MORE, "zeros": [0.0] * (N - 2) + [1.0, 2.0]})  # which the engine finds
    few = stata.call("hurdle", depvar="zeros", indepvars="a b", options=f"{SMALL} nowait name(wrong)")
    assert few.rc == 198 and "at least 5 positive" in few.error
    for kind in CAUSAL:
        new = begin(stata, kind, "generate(g) nowait name(wrong)", call="call")
        assert new.rc == 198 and "nowait" in new.error and "generate" in new.error
    new = begin_cv(stata, "y", "genfolds(g) nowait name(wrong)", call="call")
    assert new.rc == 198 and "nowait" in new.error and "folds_vec" in new.error
    assert stata.call("wait", options="name(wrong)").rc == 301


# ---- cross-validations

def begin_cv(stata, depvar, options, call="ok", samples=30):
    stata.set_data(MORE)
    grid = "" if "k_cvs(" in options else "k_cvs(1 2)"
    return getattr(stata, call)("fit_cv", depvar=depvar, indepvars="a b", factorvars="",
                                options=f"num_trees_cvs(4 8) {grid} k_folds(2) num_burn_in(20) num_samples({samples}) seed(3) {THREADS} {options}")


CVS = [("y", ""), ("y", "noshare_models num_cuts_cvs(0 5) sparse_cvs(0 1)"), ("y", "sample_k_cvs(0 1) num_chains(2)"), ("y", "search(random) search_budget(3) alpha_cvs(0.5 0.95)"),
       ("y", "search(halving) search_budget(3)"), ("y", "search(bayesopt) search_budget(4)"), ("y", "loss_function(log_density)"), ("two", "classification"),
       ("above", "classification loss_function(misclassification)"), ("varying", "heteroskedastic_cvs(0 1) num_variance_trees(5)"), ("y", "heteroskedastic_cvs(0 1)"),
       ("varying", "heteroskedastic variance_prior_sd(0.4)"), ("y", "response_transform(log)"), ("three", "ordinal"), ("three", "ordinal search(random) search_budget(3)"),
       ("three", "classification"), ("three", "classification multiclass_method(sequential) loss_function(log)")]


@pytest.mark.parametrize("depvar, options", CVS)
def test_a_cross_validation_gives_what_one_that_waits_gives(stata, depvar, options, tmp_path):
    options = options if "num_chains" in options else f"{options} num_chains(1)"
    waited = begin_cv(stata, depvar, f"{options} name(waited)")
    want = posted(stata, waited, but={"name"})
    assert waited.macros["has_cv_stats"] == "1"
    began = begin_cv(stata, depvar, f"{options} name(built) nowait")
    assert began.macros["building"] == "1"
    stata.state.matrices.clear()
    assert stata.ok("built_by", options="name(built)").macros["builder"] == "bart_machine_cv"
    for _ in range(2):
        done = stata.ok("wait", options="name(built)")
        assert posted(stata, done, but={"name"}) == want
        assert "Cross-validation: " in done.shown
    same_file(stata, "built", "waited", tmp_path)
    now = stata.ok("progress", options="name(built)").macros
    assert now["progress"] == now["cross_validated"] == "1" and now["num_samples_completed"] == "30" and now["has_convergence"] == "0"
    # the commands that fit again take the chosen setting
    if depvar == "y" and not options.strip().startswith(("response", "hetero")):
        stata.set_data(MORE)
        errors = []
        for name in ("waited", "built"):
            stata.ok("cv", model=name, options=f"k_folds(2) seed(5) {THREADS}", clevel="95")
            errors.append(stata.matrix("m_cv"))
        assert errors[0] == errors[1]
    stata.ok("drop", names="built waited")


def test_a_stopped_cross_validation(stata, tmp_path):
    began = begin_cv(stata, "y", "num_chains(1) name(early) nowait verbose", samples=LONG)
    assert began.shown.startswith("bartMachine cross-validates in the background...\nThe model early")
    now = stata.ok("progress", options="name(early)").macros
    assert float(now["cross_validated"]) < 1 and now["num_samples_completed"] == "0"
    stata.ok("stop", options="name(early)")
    result = stata.call("wait", options="name(early)")
    assert result.rc == 198 and "during the cross-validation" in result.error
    # few and short chains in the folds, so that the last model is the long one
    for depvar, own in (("y", ""), ("varying", "heteroskedastic num_variance_trees(5)")):
        begin_cv(stata, depvar, f"cv_chain_share(0.0001) num_chains(1) {own} name(early) nowait", samples=LONG)
        until_samples(stata, "early")
        stata.ok("stop", options="name(early)")
        done = stata.ok("wait", options="name(early)").macros
        assert 5 <= int(done["num_samples"]) < LONG and len(stata.matrix("m_cv_stats")[0]) == int(done["num_settings"])
        stata.set_data(MORE)
        stata.ok("fit", depvar=depvar, indepvars="a b", factorvars="",
                 options=f"{done['best_options']} num_burn_in(20) num_samples({done['num_samples']}) num_chains(1) seed(3) {THREADS} name(shorter)")
        same_file(stata, "early", "shorter", tmp_path)
    stata.ok("drop", names="early shorter")
