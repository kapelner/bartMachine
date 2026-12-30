"""Models that are built in the background: ``wait=False`` of :func:`bartmachine.bart_machine` and its relatives (R's ``wait = FALSE``). The engine has the thread."""
from __future__ import annotations

import math
from collections.abc import Callable
from dataclasses import dataclass
from typing import Any

import numpy as np
from numpy.typing import NDArray

from . import _core
from ._model import Progress, _say


@dataclass(frozen=True)
class BuildProgress:
    """How far a build is: what R's ``bart_machine_progress()`` returns."""

    iterations: NDArray[np.int64]  #: how many each chain has done, burn-in included
    num_iterations: int  #: how many each will do
    num_samples_completed: int  #: the draws after the burn-in so far, of all chains
    num_samples: int  #: the draws that were asked for
    progress: float  #: the share of the iterations that is done
    done: bool  #: whether nothing runs any more
    stopped: bool  #: whether :meth:`BartMachineBuild.bart_machine_stop` ended the build
    failed: bool  #: whether it ended by an error, which :meth:`BartMachineBuild.bart_machine_wait` raises
    time_elapsed_in_min: float
    time_remaining_estimate: float | None  #: in minutes; None before the first iteration, after a stop and when done


class BartMachineBuild:
    """A model that is being built in the background, made by ``wait=False`` of :func:`bartmachine.bart_machine`, :func:`bartmachine.bart_machine_extended` and
    :func:`bartmachine.bart_machine_ordinal`. It is not a model yet: :meth:`bart_machine_wait` returns that. ``print()`` shows how far it is. The build ends with the
    program, or when nothing refers to this object any more; it cannot be pickled or used in a forked process, the model can."""

    def __init__(self, core: _core.ModelBuild, complete: Callable[[Any], Any]) -> None:
        self._core = core
        self._complete: Callable[[Any], Any] | None = complete
        self._model: Any = None

    def __str__(self) -> str:
        return _core.build_text(self._core.progress(), True).rstrip("\n")

    def __reduce__(self) -> tuple[Any, ...]:
        raise TypeError("a build cannot be pickled or copied: the model that bart_machine_wait() returns can")

    def bart_machine_progress(self, *, verbose: bool = False) -> BuildProgress:
        """How far the model is (R's ``bart_machine_progress()``).

        :param verbose: also print it, as R does."""
        now = self._core.progress()
        if verbose:
            _say(_core.build_text(now, False))
        of = dict(now)
        remaining = float(of["time_remaining_estimate"][0])
        return BuildProgress(
            iterations=of["iterations"].astype(np.int64), num_iterations=int(of["num_iterations"][0]), num_samples_completed=int(of["num_samples_completed"][0]),
            num_samples=int(of["num_samples"][0]), progress=float(of["progress"][0]), done=bool(of["done"][0]), stopped=bool(of["stopped"][0]),
            failed=bool(of["failed"][0]), time_elapsed_in_min=float(of["time_elapsed_in_min"][0]), time_remaining_estimate=None if math.isnan(remaining) else remaining)

    def bart_machine_stop(self, *, verbose: bool = False) -> BartMachineBuild:
        """Ends the build early and returns it at once (R's ``bart_machine_stop()``): :meth:`bart_machine_wait` then gives the model with the draws that were made after
        the burn-in, the same number from every chain. The chains that are behind the furthest one first catch up with it; the last ones that are less than half as far are left out.
        It is the model that a run with its ``seed``, ``num_chains`` and ``num_samples`` gives. A build that has ended stays as it is.

        :param verbose: also print what R prints."""
        was_running = self._core.stop()
        if verbose:
            _say(_core.build_stop_text(was_running))
        return self

    def bart_machine_wait(self) -> Any:
        """Waits until the model is built and returns it (R's ``bart_machine_wait()``), the same one every time. With a ``seed`` it is the model that ``wait=True``
        gives. Other threads of Python run meanwhile. Ctrl+C ends the waiting, not the build.

        :raises RuntimeError: if the build failed, or was stopped before the burn-in was over: there are no draws then."""
        self._core.wait()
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
