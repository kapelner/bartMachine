"""Models that are built in the background: ``wait=False`` of :func:`bartmachine.bart_machine` and its relatives (R's ``wait = FALSE``). The engine has the thread."""
from __future__ import annotations

import math
import time
from collections.abc import Callable
from dataclasses import dataclass
from typing import Any

import numpy as np
from numpy.typing import NDArray

from . import _core
from ._model import Progress, _say


@dataclass(frozen=True)
class BuildConvergence:
    """The convergence of the draws after the burn-in so far, the same number from every chain: the list ``convergence`` of R's ``bart_machine_progress()``."""

    #: of ``"f(x)"``, the largest R-hat and the smallest effective sizes of ``num_rows`` training rows, and, if the model has a single one, of ``"sigma^2"``: the columns
    #: ``quantity``, ``rhat``, ``ess_bulk`` and ``ess_tail``
    diagnostics: dict[str, Any]
    num_rows: int
    num_chains: int
    num_draws_per_chain: int
    every: int  #: if more than 1, only 1 of every so many of these draws was used
    reason: str | None  #: why there are no numbers; None if there are


@dataclass(frozen=True)
class BuildProgress:
    """How far a build is: what R's ``bart_machine_progress()`` returns."""

    iterations: NDArray[np.int64]  #: how many each chain has done, burn-in included; with several models, a row per chain and a column per model
    num_iterations: int | tuple[int, ...]  #: how many each will do; with several models, a number for each
    num_samples_completed: int  #: the draws after the burn-in so far, of all chains; with several models, those that all have, and for causal effects those of the outcome model
    num_samples: int  #: the draws that were asked for
    progress: float  #: the share of the iterations that is done; with several models or a cross-validation, about the share of all the work
    done: bool  #: whether nothing runs any more
    stopped: bool  #: whether :meth:`BartMachineBuild.bart_machine_stop` ended the build
    failed: bool  #: whether it ended by an error, which :meth:`BartMachineBuild.bart_machine_wait` raises
    time_elapsed_in_min: float
    time_remaining_estimate: float | None  #: in minutes; None before the first iteration, after a stop and when done
    models: tuple[str, ...] | None = None  #: the names of the models, if there are several: the columns of ``iterations``
    #: of a cross-validation, about the share of it that is done; ``iterations`` and ``num_samples_completed`` are those of the model after it
    cross_validated: float | None = None
    convergence: BuildConvergence | None = None  #: None also for the kinds of model that do not show their draws
    #: of the mean prediction, as a share of the variance of y. It falls as chains or draws are added and is no sign of convergence. None if it is not known
    sampling_error: float | None = None
    #: what :meth:`BartMachineBuild.bart_machine_watch` returns has the draws of every iteration of every chain so far, burn-in included, R's data frame ``draws`` as columns:
    #: ``chain`` (from 1), ``iteration`` (from 0, the start), ``sigsq`` (if the model has a single sigma^2) and ``num_leaves`` (of all trees)
    draws: dict[str, NDArray[Any]] | None = None


def _progress_of(now: list[tuple[str, Any]]) -> BuildProgress:
    """What the engine says of a build, as the class"""
    of = dict(now)
    remaining = float(of["time_remaining_estimate"][0])
    num_iterations = tuple(int(n) for n in of["num_iterations"])
    seen, error = None, float(of["sampling_error"][0]) if "sampling_error" in of else math.nan
    if "convergence_quantity" in of:
        def number(name: str) -> int:
            return int(of[f"convergence_{name}"][0])

        seen = BuildConvergence({"quantity": list(of["convergence_quantity"]), **{name: of[f"convergence_{name}"] for name in ("rhat", "ess_bulk", "ess_tail")}},
                                num_rows=number("num_rows"), num_chains=number("num_chains"), num_draws_per_chain=number("num_draws_per_chain"), every=number("every"),
                                reason=of["convergence_reason"][0] or None)
    return BuildProgress(
        iterations=of["iterations"].astype(np.int64), num_iterations=num_iterations if "models" in of else num_iterations[0],
        num_samples_completed=int(of["num_samples_completed"][0]), num_samples=int(of["num_samples"][0]), progress=float(of["progress"][0]), done=bool(of["done"][0]),
        stopped=bool(of["stopped"][0]), failed=bool(of["failed"][0]), time_elapsed_in_min=float(of["time_elapsed_in_min"][0]),
        time_remaining_estimate=None if math.isnan(remaining) else remaining, models=tuple(of["models"]) if "models" in of else None,
        cross_validated=float(of["cross_validated"][0]) if "cross_validated" in of else None, convergence=seen, sampling_error=None if math.isnan(error) else error,
        draws=_draws_of(of) if "draws_chain" in of else None)


def _draws_of(of: dict[str, Any]) -> dict[str, NDArray[Any]]:
    out: dict[str, NDArray[Any]] = {name: of[f"draws_{name}"].astype(np.int64) for name in ("chain", "iteration")}
    if "draws_sigsq" in of:
        out["sigsq"] = of["draws_sigsq"]
    out["num_leaves"] = of["draws_num_leaves"].astype(np.int64)
    return out


class BartMachineBuild:
    """A model that is being built in the background, made by ``wait=False`` of :func:`bartmachine.bart_machine` and the other functions
    that build a model. It is not a model yet: :meth:`bart_machine_wait` returns that. ``print()`` shows how far it is. The build ends with the
    program, or when nothing refers to this object any more; it cannot be pickled or used in a forked process, the model can."""

    def __init__(self, core: _core.ModelBuild, complete: Callable[[Any], Any]) -> None:
        self._core = core
        self._complete: Callable[[Any], Any] | None = complete
        self._model: Any = None

    def __str__(self) -> str:
        return _core.build_text(self._core.progress(True, False), True).rstrip("\n")

    def __reduce__(self) -> tuple[Any, ...]:
        raise TypeError("a build cannot be pickled or copied: the model that bart_machine_wait() returns can")

    def bart_machine_progress(self, *, verbose: bool = False, convergence: bool = True) -> BuildProgress:
        """How far the model is, and how well its chains agree so far (R's ``bart_machine_progress()``).

        :param verbose: also print it, as R does.
        :param convergence: whether to calculate the convergence and the sampling error, which can take a second or two when there are many draws. Only the models of
            :func:`bartmachine.bart_machine` for up to two classes, :func:`bartmachine.bart_machine_extended` and :func:`bartmachine.bart_machine_ordinal` have them. They only
            inform: a small R-hat does not prove convergence, and stopping when it looks good makes it too optimistic."""
        now = self._core.progress(convergence, False)
        if verbose:
            _say(_core.build_text(now, False))
        return _progress_of(now)

    def bart_machine_watch(self, time_delay_in_seconds: float | None = 5, *, verbose: bool = False) -> BuildProgress:
        """Plots the draws so far with matplotlib, and renews the plot until the build has ended (R's ``bart_machine_watch()``): sigma^2, or the number of leaves of a model
        without a single one, of every chain by iteration, with a gray line at the end of the burn-in and the convergence so far as subtitle. One window is used, or in Jupyter
        one output. Ctrl+C ends the watching, not the build. Watching does not change the model.

        :param time_delay_in_seconds: the time between two plots, at least 0.1. None plots once and returns.
        :param verbose: also print the progress at every plot, as R does.
        :return: the progress as of the last plot, with its ``draws``.
        :raises ValueError: for the kinds of model that do not show their draws while they are built, those without a convergence in :meth:`bart_machine_progress`."""
        if time_delay_in_seconds is not None and not (isinstance(time_delay_in_seconds, (int, float, np.integer, np.floating))
                                                      and 0.1 <= time_delay_in_seconds < math.inf):
            raise ValueError("time_delay_in_seconds must be a number of at least 0.1, or None to plot once")
        from .plots import LiveFigure

        live = LiveFigure()
        try:
            while True:
                now = self._core.progress(True, True)
                if verbose:
                    _say(_core.build_text(now, False))
                figure = _core.figure_build_draws(now)
                if figure is not None:
                    live.show(figure)
                progress = _progress_of(now)
                if progress.done or time_delay_in_seconds is None:
                    return progress
                until = time.monotonic() + float(time_delay_in_seconds)
                while not self._core.wait(min(0.1, max(0.0, until - time.monotonic()))) and time.monotonic() < until:
                    live.answer()
        finally:
            live.finish()

    def bart_machine_stop(self, *, verbose: bool = False) -> BartMachineBuild:
        """Ends the build early and returns it at once (R's ``bart_machine_stop()``): :meth:`bart_machine_wait` then gives the model with the draws that were made after
        the burn-in, the same number from every chain. The chains that are behind the furthest one first catch up with it; the last ones that are less than half as far are left out.
        It is the model that a run with its ``seed``, ``num_chains`` and ``num_samples`` gives. A build that has ended stays as it is.

        The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the
        model of a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.

        :param verbose: also print what R prints."""
        was_running = self._core.stop()
        if verbose:
            _say(_core.build_stop_text(was_running))
        return self

    def bart_machine_wait(self) -> Any:
        """Waits until the model is built and returns it (R's ``bart_machine_wait()``), the same one every time: what the function that started it returns with ``wait=True``, a
        :class:`bartmachine.CvFit` of a cross-validation. With a ``seed`` it is the model that ``wait=True``
        gives. Other threads of Python run meanwhile. Ctrl+C ends the waiting, not the build.

        :raises RuntimeError: if the build failed, or was stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a
            cross-validation."""
        self._core.wait(-1)
        complete = self._complete
        if complete is not None:
            model = complete(self._core.model())
            if self._complete is not None:  # no other thread was first
                self._model, self._complete = model, None
        return self._model


def refuse_in_background(wait: bool, progress: Progress | None) -> None:
    """Checks ``wait``, and that nothing is asked for that the background cannot do"""
    if not isinstance(wait, (bool, np.bool_)):
        raise TypeError("wait must be True or False")
    if not wait and progress is not None:
        raise ValueError("progress is not called with wait=False: ask bart_machine_progress() of the build instead")
