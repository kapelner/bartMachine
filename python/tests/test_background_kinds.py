"""wait=False of the models that have several forests or fits, and of cross-validations (test_background.py has the others), as R's test-background-models.R and
test-background-cv.R"""
import gc
import os
import pickle
import time

import numpy as np
import pandas as pd
import pytest

import bartmachine

LONG = 400_000  # far more draws than any test waits for
THREADS = int(os.environ.get("BARTMACHINE_THREADS", 2))
rng = np.random.default_rng(1)
n = 120
X = pd.DataFrame(rng.uniform(size=(n, 3)), columns=["a", "b", "c"])
y = 5 * X["a"].to_numpy() + rng.normal(size=n, scale=0.3)
binary = np.where(y > 2.5, "high", "low")
classes = np.array(["a", "b", "c"])[np.digitize(y + rng.normal(size=n), [1.5, 3.5])]
ordered = pd.Series(pd.Categorical(classes, ["a", "b", "c"], ordered=True))
varying = 5 * X["a"].to_numpy() + rng.normal(size=n) * np.where(X["b"] > 0.5, 3, 0.1)
treatment = (rng.uniform(size=n) < 0.3 + 0.4 * X["b"].to_numpy()).astype(float)
times = rng.integers(1, 5, n).astype(float)
histories = [[1.0, 2.0] if t > 2 else [] for t in times]
SETTINGS = dict(num_trees=8, num_burn_in=20, seed=3, num_threads=THREADS)


def kind(function, *data, **own):
    return lambda **more: function(X, *data, **{**SETTINGS, **own, **more})


KINDS = {
    **{method: kind(bartmachine.bart_machine, classes, multiclass_method=method) for method in ("sequential", "probit_independent", "probit", "logit")},
    "survival": kind(bartmachine.bart_machine_survival, times, (rng.uniform(size=n) < 0.7).astype(int)),
    "competing_risks": kind(bartmachine.bart_machine_competing_risks, times, rng.integers(0, 3, n)),
    "recurrent": kind(bartmachine.bart_machine_recurrent, histories, times),
    "hurdle": kind(bartmachine.bart_machine_hurdle, np.where(classes == "a", 0, np.abs(y) + 0.1)),
    "count": kind(bartmachine.bart_machine_count, rng.poisson(np.exp(X["a"])), family="negative_binomial"),
    "causal_without_scores": kind(bartmachine.bart_machine_causal, treatment, y, propensity=False),
}
CAUSAL = {
    "causal": kind(bartmachine.bart_machine_causal, treatment, y),
    "bcf": kind(bartmachine.bart_machine_bcf, treatment, y, num_effect_trees=5),
}


def until(build, reached):
    give_up = time.monotonic() + 60
    while not reached(build.bart_machine_progress(convergence=False)) and time.monotonic() < give_up:
        time.sleep(0.01)


def stop_after_samples(build, num=5):
    until(build, lambda now: now.num_samples_completed >= num)
    return build.bart_machine_stop().bart_machine_wait()


def same_results(a, b):
    assert a.keys() == b.keys()
    for name in a:
        np.testing.assert_array_equal(a[name], b[name], err_msg=name)


def same_model(a, b):
    assert type(a) is type(b)
    assert a.to_bytes() == b.to_bytes()
    if hasattr(a, "fit_results"):
        same_results(a.fit_results(), b.fit_results())


@pytest.mark.parametrize("num_chains", [1, 2])
@pytest.mark.parametrize("name", [*KINDS, *CAUSAL])
def test_the_model_is_that_of_a_fit_that_waits(name, num_chains):
    fit = {**KINDS, **CAUSAL}[name]
    build = fit(num_samples=31, num_chains=num_chains, wait=False)
    assert isinstance(build, bartmachine.BartMachineBuild)
    model = build.bart_machine_wait()
    assert build.bart_machine_wait() is model
    same_model(model, fit(num_samples=31, num_chains=num_chains))
    now = build.bart_machine_progress()
    assert now.progress == 1 and now.num_samples_completed == 31 and now.done and not now.stopped
    assert now.convergence is None and now.sampling_error is None and now.cross_validated is None
    assert pickle.loads(pickle.dumps(model)).num_samples == 31


@pytest.mark.parametrize("num_chains", [1, 2])
@pytest.mark.parametrize("name", KINDS)
def test_a_stopped_model_is_that_of_a_shorter_run(name, num_chains):
    fit = KINDS[name]
    build = fit(num_samples=LONG, num_chains=num_chains, wait=False)
    model = stop_after_samples(build)
    assert 2 <= model.num_samples < LONG
    # a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
    shorter = [fit(num_samples=model.num_samples, num_chains=chains) for chains in range(1, num_chains + 1)]
    same_model(model, next((m for m in shorter if m.to_bytes() == model.to_bytes()), shorter[-1]))
    assert build.bart_machine_progress().stopped


@pytest.mark.parametrize("name", CAUSAL)
def test_a_stopped_causal_model_has_all_of_its_propensity_scores(name):
    fit = CAUSAL[name]
    # the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
    model = stop_after_samples(fit(num_samples=20_000 if name == "causal" else LONG, num_chains=1, wait=False))
    assert model.num_samples >= 5
    fitted = model.fit_results()
    shorter = fit(num_samples=model.num_samples, num_chains=1, propensity=fitted["propensity"])
    same_results(fitted, shorter.fit_results())
    if name == "causal":
        np.testing.assert_array_equal(model.predict(X)["cate_mean"], shorter.predict(X, new_propensity=fitted["propensity"])["cate_mean"])


def test_stopped_before_there_is_a_model_is_an_error():
    for fit in KINDS.values():
        build = fit(num_samples=10, num_burn_in=LONG, wait=False).bart_machine_stop()
        with pytest.raises(RuntimeError, match="burn-in"):
            build.bart_machine_wait()
        assert build.bart_machine_progress().failed is False
    for name, fit in CAUSAL.items():  # the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        with pytest.raises(RuntimeError, match="propensity scores" if name == "causal" else "propensity scores|burn-in"):
            fit(num_samples=LONG, num_burn_in=LONG, num_chains=1, wait=False).bart_machine_stop().bart_machine_wait()
    build = CAUSAL["bcf"](num_samples=10, num_burn_in=LONG, num_chains=1, wait=False)  # the scores are there, but the outcome model is in its burn-in
    until(build, lambda now: now.iterations[0, 1] > 0)
    with pytest.raises(RuntimeError, match="burn-in"):
        build.bart_machine_stop().bart_machine_wait()


def test_the_progress_of_several_forests(capsys):
    build = KINDS["competing_risks"](num_samples=LONG, num_chains=2, wait=False)
    until(build, lambda now: now.num_samples_completed > 0)
    now = build.bart_machine_progress(verbose=True)
    assert "% of the work" in capsys.readouterr().out
    assert now.models == ("event_1", "event_2") and now.iterations.shape == (2, 2) and len(now.num_iterations) == 2
    assert 0 < now.progress < 1 and now.time_remaining_estimate > 0
    assert "background" in str(build)
    build = CAUSAL["causal"](num_samples=LONG, num_chains=1, wait=False)
    until(build, lambda now: now.iterations[0, 0] > 100)
    now = build.bart_machine_progress()
    assert now.models == ("propensity", "outcome") and now.num_samples_completed == 0 and 0 < now.progress < 0.5
    assert KINDS["sequential"](num_samples=10, wait=False).bart_machine_progress().models == ("a vs later", "b vs later")
    assert KINDS["hurdle"](num_samples=10, wait=False).bart_machine_progress().models == ("zero", "positive")
    one = KINDS["probit"](num_samples=10, num_chains=2, wait=False).bart_machine_progress()
    assert one.models is None and one.iterations.shape == (2,) and isinstance(one.num_iterations, int)


def test_builds_that_nothing_refers_to():
    before = time.monotonic()
    for fit in [*KINDS.values(), *CAUSAL.values()]:
        fit(num_samples=LONG, wait=False)
    gc.collect()
    assert time.monotonic() - before < 60


def test_mistakes_are_found_at_the_start():
    with pytest.raises(ValueError, match="at least 5 positive"):  # which the engine finds
        bartmachine.bart_machine_hurdle(X, np.r_[np.zeros(n - 2), 1, 2], wait=False)
    for fit in [*KINDS.values(), *CAUSAL.values()]:
        with pytest.raises(TypeError, match="wait"):
            fit(wait=None)
        with pytest.raises(ValueError, match="progress"):
            fit(wait=False, progress=lambda share: True)
        with pytest.raises(ValueError, match="num_trees"):
            fit(num_trees=0, wait=False)


# ---- the convergence of the builds that show their draws

def test_the_convergence_so_far(capsys):
    options = dict(num_trees=10, num_burn_in=20, num_samples=60, num_chains=2, seed=3, num_threads=THREADS)
    build = bartmachine.bart_machine(X, y, wait=False, **options)
    model = build.bart_machine_wait()
    now = build.bart_machine_progress(verbose=True)
    seen = now.convergence
    assert seen.diagnostics["quantity"] == ["f(x)", "sigma^2"] and seen.reason is None and seen.every == 1
    assert (seen.num_rows, seen.num_chains, seen.num_draws_per_chain) == (50, 2, 30)
    assert seen.diagnostics["rhat"][0] == model.summary_values()["rhat"]
    assert now.sampling_error > 0
    out = capsys.readouterr().out
    assert "Split R-hat (ESS): f(x) " in out and "; 2 chains of 30 draws.\n" in out
    assert "Sampling error of the mean prediction: 0." in out and " of the variance of y (2 chains).\n" in out
    quiet = build.bart_machine_progress(convergence=False)
    assert quiet.convergence is None and quiet.sampling_error is None
    build = bartmachine.bart_machine(X, y, wait=False, **{**options, "num_burn_in": LONG})
    now = build.bart_machine_progress()
    assert now.convergence.reason == "too few draws after the burn-in" and now.sampling_error is None
    assert "Split R-hat: not known (too few draws after the burn-in)." in str(build)
    of_levels = bartmachine.bart_machine(X, ordered, wait=False, **options)
    of_levels.bart_machine_wait()
    now = of_levels.bart_machine_progress()
    assert now.convergence.diagnostics["quantity"] == ["f(x)"] and now.sampling_error is None and "Sampling error" not in str(of_levels)


# ---- cross-validations

def cv(response, **more):
    return bartmachine.bart_machine_cv(X, response, **{**dict(num_trees_cvs=[4, 8], k_cvs=[1, 2], k_folds=2, num_burn_in=20, num_samples=30, seed=3, num_chains=1,
                                                             num_threads=THREADS), **more})


def same_cv(a, b):
    assert a.cv_stats.keys() == b.cv_stats.keys() and (a.cv_trials is None) == (b.cv_trials is None)
    same_results(a.cv_stats, b.cv_stats)
    if a.cv_trials is not None:
        same_results(a.cv_trials, b.cv_trials)
    np.testing.assert_array_equal(a.folds, b.folds)
    assert type(a.model) is type(b.model) and a.model.to_bytes() == b.model.to_bytes() and a.model.classes == b.model.classes


@pytest.mark.parametrize("response, options", [
    (y, {}), (y, dict(share_models=False, num_cuts_cvs=[None, 5], sparse_cvs=[True, False])), (y, dict(sample_k_cvs=[False, True], num_chains=2)),
    (y, dict(search="random", search_budget=3, alpha_cvs=[0.5, 0.95])), (y, dict(search="halving", search_budget=3)), (y, dict(search="bayesopt", search_budget=4)),
    (y, dict(cv_chain_share=0.5)), (y, dict(loss_function="log_density")), (binary, {}), (binary, dict(loss_function="misclassification")),
    (varying, dict(heteroskedastic_cvs=[False, True])), (y, dict(heteroskedastic_cvs=[False, True])), (varying, dict(heteroskedastic=True, variance_prior_sd=0.4)),
    (np.exp(y / 5), dict(response_transform="log")), (np.exp(varying / 5), dict(response_transform="log", heteroskedastic_cvs=[False, True])),
    (ordered, {}), (ordered, dict(search="random", search_budget=3)), (classes, {}), (classes, dict(multiclass_method="sequential", loss_function="log")),
])
def test_a_cross_validation_gives_what_one_that_waits_gives(response, options):
    build = cv(response, wait=False, **options)
    fit = build.bart_machine_wait()
    assert isinstance(fit, bartmachine.CvFit)
    same_cv(fit, cv(response, **options))
    now = build.bart_machine_progress()
    assert now.progress == 1 and now.cross_validated == 1 and now.num_samples_completed == 30 and now.convergence is None


def test_the_number_of_draws_can_depend_on_what_is_chosen():
    # the default number of draws is 1500 if k is drawn, else 1000
    options = dict(num_trees_cvs=[4], k_cvs=[2], sample_k_cvs=[True, False], num_samples=None)
    build = cv(binary, wait=False, **options)
    fit = build.bart_machine_wait()
    same_cv(fit, cv(binary, **options))
    now = build.bart_machine_progress()
    assert now.num_samples == now.num_samples_completed == fit.model.num_samples and now.progress == 1


def test_a_stopped_cross_validation(capsys):
    build = cv(y, num_samples=LONG, wait=False, verbose=True)
    assert capsys.readouterr().out == "bartMachine cross-validates in the background...\n"
    now = build.bart_machine_progress()
    assert now.cross_validated < 1 and now.num_samples_completed == 0
    build.bart_machine_stop()
    with pytest.raises(RuntimeError, match="during the cross-validation"):
        build.bart_machine_wait()
    # few and short chains in the folds, so that the last model is the long one
    for response, own in ((y, {}), (varying, dict(heteroskedastic=True, num_variance_trees=5))):
        fit = stop_after_samples(cv(response, num_samples=LONG, cv_chain_share=0.0001, wait=False, **own))
        assert 5 <= fit.model.num_samples < LONG and len(fit.cv_stats["k"]) == (12 if not own else 4)
        best = {name: float(fit.cv_stats[name][0]) for name in ("k", "nu", "q", "alpha")}
        shorter = bartmachine.bart_machine(X, response, num_trees=int(fit.cv_stats["num_trees"][0]), num_burn_in=20, num_samples=fit.model.num_samples, seed=3, num_chains=1,
                                           num_threads=THREADS, **best, **own)
        assert fit.model.to_bytes() == shorter.to_bytes()


def test_mistakes_in_a_cross_validation_are_found_at_the_start():
    with pytest.raises(ValueError):
        cv(y, k_cvs=[-1], wait=False)
    with pytest.raises(ValueError, match="grid only"):
        cv(classes, search="random", wait=False)
    with pytest.raises(TypeError, match="wait"):
        cv(y, wait=None)
    with pytest.raises(ValueError):
        cv(binary, loss_function="log_density", wait=False)
