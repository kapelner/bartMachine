"""Models that are built in the background: wait=False and BartMachineBuild"""
import gc
import os
import pickle
import signal
import sys
import threading
import time

import numpy as np
import pandas as pd
import pytest

import bartmachine
from bartmachine import bart_machine, bart_machine_ordinal

LONG = 2_000_000  # far more samples than any test waits for
THREADS = int(os.environ.get("BARTMACHINE_THREADS", 2))
rng = np.random.default_rng(5)
X = pd.DataFrame(rng.uniform(size=(120, 3)), columns=["a", "b", "c"])
y = 1 + 5 * X["a"].to_numpy() + rng.uniform(size=120)
binary = np.where(y > 4, "high", "low")
ordered = pd.Series(pd.cut(y, [0, 3, 5, 9], labels=["low", "mid", "high"]))


def fit(response=y, **more):
    return bart_machine(X, response, **{**dict(num_trees=10, num_burn_in=20, num_samples=40, num_chains=2, seed=3, num_threads=THREADS), **more})


def until_samples(build, num=5):
    give_up = time.monotonic() + 60
    while build.bart_machine_progress().num_samples_completed < num and time.monotonic() < give_up:
        time.sleep(0.01)


@pytest.mark.parametrize("response, options", [
    (y, {}), (y, dict(thin=2)), (binary, {}), (ordered, {}), (y, dict(heteroskedastic=True)), (y, dict(linear_covariates=["b"])), (y, dict(quantile=0.8)),
    (y, dict(nonparametric_errors=True)), (y, dict(response_transform="log")), (y, dict(censored=y > 5)),
])
def test_the_model_is_that_of_a_fit_that_waits(response, options):
    build = fit(response, wait=False, **options)
    assert isinstance(build, bartmachine.BartMachineBuild)
    model = build.bart_machine_wait()
    waited = fit(response, **options)
    assert type(model) is type(waited)
    assert model.to_bytes() == waited.to_bytes()
    assert model.classes == waited.classes
    np.testing.assert_array_equal(np.asarray(model.predict(X)["mean"] if isinstance(model, bartmachine.ExtendedModel) else model.predict(X)),
                                  np.asarray(waited.predict(X)["mean"] if isinstance(waited, bartmachine.ExtendedModel) else waited.predict(X)))


@pytest.mark.parametrize("options", [{}, dict(thin=3), dict(heteroskedastic=True)])
def test_a_stopped_model_is_that_of_a_shorter_run(options):
    build = fit(num_samples=LONG, num_chains=1, wait=False, **options)
    until_samples(build)
    assert build.bart_machine_stop() is build
    model = build.bart_machine_wait()
    assert 5 <= model.num_samples < LONG
    assert model.to_bytes() == fit(num_samples=model.num_samples, num_chains=1, **options).to_bytes()
    assert build.bart_machine_progress().stopped and pickle.loads(pickle.dumps(model)).num_samples == model.num_samples
    assert model.summary()


def test_the_progress_is_told(capsys):
    build = fit(num_samples=LONG, wait=False)
    until_samples(build)
    now = build.bart_machine_progress()
    assert not now.done and not now.stopped and not now.failed and 0 < now.progress < 1 and now.time_remaining_estimate > 0
    assert len(now.iterations) == 2 and now.num_iterations > LONG / 2 and now.num_samples == LONG
    assert capsys.readouterr().out == ""
    build.bart_machine_progress(verbose=True)
    assert "draws after the burn-in" in capsys.readouterr().out
    assert "bart_machine_wait() returns the model" in str(build)
    build.bart_machine_stop(verbose=True)
    assert capsys.readouterr().out.startswith("Stopping")
    model = build.bart_machine_wait()
    assert build.bart_machine_wait() is model
    now = build.bart_machine_progress()
    assert now.done and now.stopped and now.time_remaining_estimate is None
    build.bart_machine_stop(verbose=True)
    assert capsys.readouterr().out.startswith("Nothing to stop")
    build = fit(num_samples=41, wait=False)
    build.bart_machine_wait()
    now = build.bart_machine_progress()
    assert now.progress == 1 and now.num_samples_completed == 41 and now.done and not now.stopped


def test_stopped_in_the_burn_in_is_an_error():
    build = fit(num_burn_in=LONG, num_samples=10, wait=False)
    build.bart_machine_stop()
    with pytest.raises(RuntimeError, match="burn-in"):
        build.bart_machine_wait()


def test_builds_that_nothing_refers_to():
    before = time.monotonic()
    for _ in range(5):
        fit(num_samples=LONG, wait=False)
    gc.collect()
    assert time.monotonic() - before < 30


def test_the_data_may_change_after_the_start():
    changing, response = X.to_numpy().copy(), y.copy()
    build = bart_machine(changing, response, num_trees=10, num_burn_in=20, num_samples=300, num_chains=1, seed=3, wait=False)
    changing[:] = 0
    response[:] = 0
    assert build.bart_machine_wait().to_bytes() == bart_machine(X.to_numpy(), y, num_trees=10, num_burn_in=20, num_samples=300, num_chains=1, seed=3).to_bytes()


def test_other_threads_run_while_one_waits():
    build = fit(num_samples=LONG, wait=False)
    until_samples(build)
    done = []
    waiting = threading.Thread(target=lambda: done.append(build.bart_machine_wait()))
    waiting.start()
    time.sleep(0.05)
    assert waiting.is_alive()  # and this thread runs
    build.bart_machine_stop()
    waiting.join()
    assert len(done) == 1


@pytest.mark.skipif(sys.platform == "win32", reason="signals")
def test_ctrl_c_ends_the_waiting_and_not_the_build():
    build = fit(num_samples=LONG, wait=False)
    threading.Timer(0.3, lambda: os.kill(os.getpid(), signal.SIGINT)).start()
    with pytest.raises(KeyboardInterrupt):
        build.bart_machine_wait()
    assert not build.bart_machine_progress().done


@pytest.mark.skipif(not hasattr(os, "fork"), reason="there is no fork")
@pytest.mark.filterwarnings("ignore::DeprecationWarning")
def test_a_fork_cannot_use_a_build():
    build = fit(num_samples=LONG, wait=False)
    child = os.fork()
    if child == 0:
        code = 1
        try:
            build.bart_machine_progress()
        except RuntimeError as e:
            code = 0 if "another process" in str(e) else 2
        del build  # must not wait for a thread that is not there
        os._exit(code)
    assert os.waitstatus_to_exitcode(os.waitpid(child, 0)[1]) == 0
    assert not build.bart_machine_progress().done


def test_what_is_refused():
    with pytest.raises(ValueError, match="unordered classes"):
        fit(np.array(["a", "b", "c"] * 40), wait=False)
    with pytest.raises(ValueError, match="progress"):
        fit(wait=False, progress=lambda share: True)
    with pytest.raises(TypeError, match="wait"):
        fit(wait=None)
    with pytest.raises(TypeError, match="wait"):
        bartmachine.bart_machine_cv(X, y, wait=False)
    with pytest.raises(TypeError, match="wait"):
        bartmachine.k_fold_cv(X, y, wait=False)
    with pytest.raises(ValueError, match="num_trees"):  # at the start
        fit(num_trees=0, wait=False)
    with pytest.raises(TypeError, match="pickled"):
        pickle.dumps(fit(wait=False))


def test_an_ordinal_model_by_its_levels():
    labels = list(ordered.astype(str))
    options = dict(num_trees=10, num_burn_in=20, num_samples=40, num_chains=2, seed=3)
    build = bart_machine_ordinal(X, labels, ["low", "mid", "high"], wait=False, **options)
    assert build.bart_machine_wait().to_bytes() == bart_machine_ordinal(X, labels, ["low", "mid", "high"], **options).to_bytes()
