"""The models built on the existing fits (engine 2.3.0): causal effects, survival and competing risks, recurrent events, hurdle and count models. They are R's
``bart_machine_causal()``, ``bart_machine_survival()``, ``bart_machine_competing_risks()``, ``bart_machine_recurrent()``,
``bart_machine_hurdle()`` and ``bart_machine_count()``; the engine computes everything, and the files are those of R's ``bart_machine_save()``."""
from __future__ import annotations

import math
import os
from collections.abc import Mapping, Sequence
from pathlib import Path
from typing import Any, ClassVar, TypeVar, Unpack

import numpy as np
from numpy.typing import NDArray

from . import _core
from ._background import BartMachineBuild, refuse_in_background
from ._data import Table, _is_frame, new_table, training_table
from ._model_checks import ModelChecks
from ._model import Options, Progress, _fitted, _options, _threads, _warn_of_new_data

Floats = NDArray[np.float64]
#: Results of the engine by name, each a NumPy array with its dimensions (a vector, or a matrix: rows, then columns)
Results = dict[str, Floats]

_KINDS = {"causal": 10, "survival": 11, "competing_risks": 12, "recurrent": 13, "hurdle": 14, "count": 15}


def _results(pairs: list[tuple[str, Floats]]) -> Results:
    results = {name: values for name, values in pairs}
    if "record_time" in results:  # the C interface gives the position in the grid from 1; Python indexes from 0
        results["record_time"] = results["record_time"] - 1
    return results


def _vector(name: str, values: Any, num_rows: int) -> Floats:
    array = np.asarray(values)
    if array.ndim != 1 or len(array) != num_rows:
        raise ValueError(f"{name} must have a value per row of the data ({num_rows})")
    if array.dtype.kind not in "biuf":
        raise TypeError(f"{name} must be numeric")
    numbers = np.ascontiguousarray(array, dtype=np.float64)
    if np.isnan(numbers).any():
        raise ValueError(f"{name} has missing values")
    return numbers


def _histories(event_times: Sequence[Sequence[float]], end_time: Any, num_rows: int) -> tuple[NDArray[np.int32], Floats, Floats]:
    """The event times of each subject as the engine takes them: offsets and one array of times"""
    if isinstance(event_times, (str, bytes)) or len(event_times) != num_rows:
        raise ValueError(f"event_times must have a sequence of times per row of the data ({num_rows})")
    lists = [np.asarray(times, dtype=np.float64).ravel() for times in event_times]
    offsets = np.zeros(num_rows + 1, dtype=np.int32)
    offsets[1:] = np.cumsum([len(t) for t in lists])
    flat = np.concatenate(lists) if lists else np.zeros(0)
    if np.isnan(flat).any():
        raise ValueError("event_times have missing values")
    return offsets, np.ascontiguousarray(flat), _vector("end_time", end_time, num_rows)


def _wrapper(**given: Any) -> dict[str, Any]:
    known = _core.default_wrapper_options()
    out: dict[str, Any] = {}
    for name, value in given.items():
        assert name in known, name
        if value is not None:
            out[name] = [float(v) for v in value] if name in ("added_weights", "propensity_scores", "exposure", "dispersion_prior") else value
    return out


W = TypeVar("W", bound="WrapperModel")


class WrapperModel(ModelChecks):
    """What the models built on the existing fits have in common. Made by the ``bart_machine_...`` functions, :func:`bartmachine.bart_machine_load` or
    :func:`bartmachine.from_bytes`; it cannot be changed, and can be pickled and copied. New data, ``X`` in the methods, are as for
    :class:`bartmachine.BartMachine`: the columns of the training data by name or, for a matrix, in their order; ``verbose`` of the predictions
    warns, as in :meth:`bartmachine.BartMachine.predict`, of columns and levels that the training data did not have."""

    _kinds: ClassVar[tuple[str, ...]] = ()

    def __init__(self, core: _core.WrapperModel) -> None:
        kind = _core.kind_name(core.kind)
        if self._kinds and kind not in self._kinds:
            raise ValueError(f"the model is a {kind} model, not a {' or '.join(self._kinds)} model")
        self._core = core

    def __repr__(self) -> str:
        return f"<bartmachine.{type(self).__name__}: {self.kind}, forests {', '.join(self.roles)}, {self.num_samples} draws, {len(self.features)} features>"

    def __reduce__(self) -> tuple[Any, ...]:
        return _wrapper_from_bytes, (self.to_bytes(),)

    @classmethod
    def from_bytes(cls: type[W], data: bytes) -> W:
        """A model of this class from :meth:`to_bytes` (or a file of R's ``bart_machine_save()``); a model of another kind is refused."""
        return cls(_core.WrapperModel.deserialize(data))

    # ---- What is in it

    def __str__(self) -> str:
        return self.summary()

    @property
    def kind(self) -> str:
        """``"causal"``, ``"survival"``, ``"competing_risks"``, ``"recurrent"``, ``"hurdle"`` or ``"count"``."""
        return _core.kind_name(self._core.kind)

    @property
    def columns(self) -> dict[str, list[str] | None]:
        """The columns of the covariates: the levels of a factor, None for numbers."""
        return dict(self._core.columns)

    @property
    def features(self) -> list[str]:
        """The features of the covariates (their model matrix), which the forests split on besides the columns the model adds."""
        return self._core.features

    @property
    def use_missing_data(self) -> bool:
        return self._core.use_missing_data

    @property
    def roles(self) -> list[str]:
        """The forests by role: ``outcome`` and ``propensity`` (causal), ``event_1``, ... (survival, competing risks), ``intensity``
        (recurrent, count), ``zero`` and ``positive`` (hurdle)."""
        return self._core.roles

    @property
    def num_samples(self) -> int:
        """The posterior draws of each forest."""
        return self._core.num_samples

    @property
    def num_trees(self) -> dict[str, int]:
        """The trees of each forest, by role."""
        return {role: self._core.num_trees(role) for role in self.roles}

    @property
    def conf_level(self) -> float:
        """That of the intervals at fitting time (R's ``conf_level``), the default of the predictions' intervals."""
        return float(self.summary_values()["conf_level"][0])

    def summary_values(self) -> Results:
        """What the file holds besides the forests, by name: what R's ``print()`` and ``$estimates`` show (estimates, the grid of times,
        counts, the settings of the kind)."""
        return _results(self._core.summary())

    def summary(self) -> str:
        """The text that R prints, line for line. ``print(model)`` shows it."""
        return self._core.summary_text()

    def fit_results(self) -> Results:
        """What only fitting gives, at the rows of the training data (empty after loading). Causal: ``cate_draws`` (rows x draws),
        ``cate_mean``, ``cate_sd``, ``cate_lower``, ``cate_upper``, ``mu_0``, ``mu_1``, ``sd_0``, ``sd_1``, ``sd_factual``,
        ``sd_counterfactual``, ``flagged``, ``propensity`` (if estimated or given). Survival, competing risks and recurrent: the person-time
        records ``record_subject`` (from 0), ``record_time`` (the position in the grid ``times``, from 0), ``record_y`` and, for recurrent events,
        ``record_num_previous``, ``record_time_since``. Negative binomial counts: ``dispersion_trace``, kappa in every iteration ((iterations + 1) x chains)."""
        return _results(self._core.fit_results())

    def _table(self, X: Any, verbose: bool = False) -> tuple[Table, int]:
        table = new_table(X, self._core.columns)
        if verbose:
            _warn_of_new_data(self._core, X)
        return table

    def _conf_level(self, conf_level: float | None) -> float:
        return self.conf_level if conf_level is None else float(conf_level)

    # ---- Files

    def to_bytes(self) -> bytes:
        """The model as a file of version 3 of the engine's format, which R's ``bart_machine_load()`` and every language's package read. It
        holds neither the training data nor :meth:`fit_results`."""
        return self._core.serialize()

    def bart_machine_save(self, path: str | os.PathLike[str]) -> None:
        """R's ``bart_machine_save()``: writes :meth:`to_bytes` to a file."""
        Path(path).write_bytes(self.to_bytes())


def tidy_effects(s: Results, conf_level: float) -> dict[str, Any]:
    """R's ``tidy()`` of the average effects, from the summary of a causal model or a causal forest"""
    ate = s["averaged_ate_draws" if "averaged_ate_draws" in s else "ate_draws"]  # of a causal forest "ate_draws" has the units left out as flagged too
    e = _core.summarize_draws(np.stack([ate.ravel(), s["att_draws"].ravel(), s["atc_draws"].ravel()]), conf_level)
    return {"term": ["ATE", "ATT", "ATC"], "estimate": e[:, 0], "std.error": e[:, 1], "conf.low": e[:, 2], "conf.high": e[:, 3],
            "n": s["num_averaged"].astype(np.int64)}


def augment_effects(r: Results, X: Any, treatment: Sequence[float] | Floats) -> Any:
    """R's ``augment()`` from the results at the training rows"""
    if "cate_mean" not in r:
        raise ValueError("a loaded model has no results at the training data: use predict()")
    rows = len(r["cate_mean"])
    z = _vector("treatment", treatment, rows)
    table, given = training_table(X)
    if given != rows:
        raise ValueError(f"the model was fitted to {rows} rows and X has {given}")
    added = {".treatment": z, ".fitted": np.where(z == 1, r["mu_1"], r["mu_0"]), ".mu_0": r["mu_0"], ".mu_1": r["mu_1"], ".cate": r["cate_mean"],
             ".cate_sd": r["cate_sd"], ".cate_lower": r["cate_lower"], ".cate_upper": r["cate_upper"], ".flagged": r["flagged"].astype(bool)}
    if _is_frame(X):
        return X.assign(**added)
    columns = dict(X) if isinstance(X, Mapping) else {c[0]: c[1] for c in table}
    return {**columns, **added}


class CausalModel(WrapperModel):
    """Causal effects of a binary treatment (Hill 2011; R: ``bart_machine_causal()``), made by :func:`bart_machine_causal`."""

    _kinds = ("causal",)

    @property
    def estimates(self) -> dict[str, Any]:
        """R's ``$estimates``: the columns ``estimand`` (ATE, ATT, ATC), ``estimate``, ``sd``, ``lower``, ``upper`` and ``n`` (the units
        averaged), e.g. for ``pandas.DataFrame(model.estimates)``."""
        s = self.summary_values()
        e = s["estimates"]
        return {"estimand": ["ATE", "ATT", "ATC"], "estimate": e[:, 0], "sd": e[:, 1], "lower": e[:, 2], "upper": e[:, 3], "n": s["num_averaged"].astype(np.int64)}

    def tidy(self, conf_level: float | None = None) -> dict[str, Any]:
        """R's ``tidy()``: :attr:`estimates` under the names of broom (``term``, ``estimate``, ``std.error``, ``conf.low``, ``conf.high``, ``n``), with intervals
        of any level.

        :param conf_level: by default that of the model."""
        return tidy_effects(self.summary_values(), self._conf_level(conf_level))

    def augment(self, X: Any, treatment: Sequence[float] | Floats) -> Any:
        """R's ``augment()``: the training data with the columns ``.treatment``, ``.fitted`` (the mean of the unit's own arm), ``.mu_0``, ``.mu_1``, ``.cate``,
        ``.cate_sd``, ``.cate_lower``, ``.cate_upper`` and ``.flagged`` (no overlap). A DataFrame if X is one, else a dict of columns. The model does not keep its
        data, so give those of the fit; a loaded model has no results at them: use :meth:`predict`.

        :param X: the covariates of the fit.
        :param treatment: the treatment of the fit."""
        return augment_effects(self.fit_results(), X, treatment)

    def predict(self, X: Any, *, new_propensity: Sequence[float] | Floats | None = None, conf_level: float | None = None,
                num_threads: int | None = None, verbose: bool = False) -> Results:
        """The individual (conditional) effects at the rows of X: ``cate_draws`` (rows x draws), ``cate_mean``, ``cate_sd``, ``cate_lower``,
        ``cate_upper``, ``mu_0``, ``mu_1``, ``sd_0``, ``sd_1``.

        :param new_propensity: the propensity scores of the rows, if the model was given scores when it was fitted (and only then).
        :param conf_level: of the intervals; by default that of the model."""
        table, rows = self._table(X, verbose)
        scores = None if new_propensity is None else _vector("new_propensity", new_propensity, rows)
        return _results(self._core.causal_effects(table, rows, scores, self._conf_level(conf_level), _threads(num_threads)))


class SurvivalModel(WrapperModel):
    """A discrete-time survival model (Sparapani et al. 2016) or, with more than one type of event, competing risks (R:
    ``bart_machine_survival()``, ``bart_machine_competing_risks()``), made by :func:`bart_machine_survival` or :func:`bart_machine_competing_risks`."""

    _kinds = ("survival", "competing_risks")

    @property
    def times(self) -> Floats:
        """The grid of times."""
        return self.summary_values()["times"]

    @property
    def num_events(self) -> int:
        """The number of types of event (1 for survival)."""
        return len(self.roles)

    def predict(self, X: Any, *, rmst_horizon: float | None = None, conf_level: float | None = None, num_threads: int | None = None,
                verbose: bool = False) -> Results:
        """The curves at the rows of X on the grid of K times: ``times``; ``survival_mean``, ``survival_lower``, ``survival_upper`` (K x rows);
        for competing risks ``incidence_mean``, ``incidence_lower``, ``incidence_upper`` (K x rows * events, event after event); ``rmst`` and
        ``median`` (rows x draws); ``median_estimate``, ``median_lower``, ``median_upper`` (inf where the curve stays above 1/2);
        ``average_survival`` (K x draws), ``average_incidence``, ``average_hazard`` (K x draws * events); as R's ``predict()`` summarizes
        them, ``rmst_mean``, ``rmst_sd``, ``rmst_lower``, ``rmst_upper``, ``average_rmst_mean``, ``_sd``, ``_lower``, ``_upper``,
        ``rmst_horizon``, ``average_survival_mean``, ``_lower``, ``_upper`` and, for competing risks, ``average_incidence_mean``, ``_lower``,
        ``_upper`` (K x events).

        :param rmst_horizon: the end of the restricted mean survival time; by default the last time of the grid, and at most that."""
        table, rows = self._table(X, verbose)
        end = math.nan if rmst_horizon is None else float(rmst_horizon)
        return _results(self._core.event_curves(table, rows, end, self._conf_level(conf_level), _threads(num_threads)))

    def bart_machine_hazard_ratio(self, new_data_1: Any, new_data_0: Any, *, event: int = 1, conf_level: float | None = None, num_threads: int | None = None,
                     verbose: bool = False) -> Results:
        """The ratio of the average hazard of the type of event (from 1) over the rows of new_data_1 to that over the rows of new_data_0, at each time of the
        grid and, in the last element, of their sums over the grid (R: ``bart_machine_hazard_ratio()``): ``mean``, ``median``, ``lower``, ``upper``."""
        one, zero = self._table(new_data_1, verbose), self._table(new_data_0, verbose)
        return _results(self._core.hazard_ratio(*one, *zero, int(event), self._conf_level(conf_level), _threads(num_threads)))


class RecurrentModel(WrapperModel):
    """Recurrent events (Sparapani et al. 2020; R: ``bart_machine_recurrent()``), made by :func:`bart_machine_recurrent`."""

    _kinds = ("recurrent",)

    @property
    def times(self) -> Floats:
        """The grid of times."""
        return self.summary_values()["times"]

    def predict(self, X: Any, event_times: Sequence[Sequence[float]], end_time: Sequence[float] | Floats, *, conf_level: float | None = None,
                num_threads: int | None = None, verbose: bool = False) -> Results:
        """For subjects with covariates X and their histories (the times of their events, increasing, and the ends of their follow-up): per
        record (subject and grid time of its follow-up) ``record_subject`` (from 0), ``record_time`` (the position in ``times``, from 0), ``record_y``,
        ``record_num_previous``, ``record_time_since``, ``intensity_mean``, ``intensity_sd``, ``intensity_lower``, ``intensity_upper``,
        ``cumulative_mean``, ``cumulative_lower``, ``cumulative_upper``; per subject ``expected_draws`` (subjects x draws), ``expected_mean``,
        ``expected_sd``, ``expected_lower``, ``expected_upper``: the expected number of events up to the end of the follow-up."""
        table, rows = self._table(X, verbose)
        histories = _histories(event_times, end_time, rows)
        return _results(self._core.recurrent(table, rows, *histories, self._conf_level(conf_level), _threads(num_threads)))


class HurdleModel(WrapperModel):
    """A two-part (hurdle) model of a response with zeros (R: ``bart_machine_hurdle()``), made by :func:`bart_machine_hurdle`."""

    _kinds = ("hurdle",)

    def predict(self, X: Any, *, conf_level: float | None = None, seed: int | None = None, keep_draws: bool = False,
                num_threads: int | None = None, verbose: bool = False) -> Results:
        """At the rows of X: ``mean``, ``sd``, ``lower``, ``upper`` of E(y | x); ``pi_lower``, ``pi_upper``, the prediction interval of a new
        response; ``prob_zero``; ``positive_mean``; with ``keep_draws`` also ``mean_draws`` and ``predictive_draws`` (rows x draws).

        :param seed: of the predictive draws; by default the model's seed (or a fresh one if it had none)."""
        table, rows = self._table(X, verbose)
        return _results(self._core.hurdle(table, rows, self._conf_level(conf_level), seed, bool(keep_draws), _threads(num_threads)))


def _exposures(exposure: Any, num_rows: int) -> Floats | None:
    """A number per row, or one for all of them"""
    if exposure is None:
        return None
    return _vector("exposure", np.full(num_rows, exposure) if np.ndim(exposure) == 0 else exposure, num_rows)


class CountModel(WrapperModel):
    """Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R: ``bart_machine_count()``), made by :func:`bart_machine_count`.
    :meth:`summary_values` has ``base_rate`` (the overall rate), ``prior_sd`` (as used), ``dispersion`` (the draws of kappa; empty for Poisson) and, for the negative
    binomial, ``dispersion_mean``, ``dispersion_lower`` and ``dispersion_upper``."""

    _kinds = ("count",)

    @property
    def family(self) -> str:
        """``"poisson"`` or ``"negative_binomial"``."""
        return COUNT_FAMILIES[int(self.summary_values()["negative_binomial"][0])]

    def predict(self, X: Any, *, exposure: float | Sequence[float] | Floats | None = None, conf_level: float | None = None, keep_draws: bool = False,
                num_threads: int | None = None, verbose: bool = False) -> Results:
        """At the rows of X: ``mean``, ``sd``, ``lower``, ``upper`` of the expected count; ``pi_lower``, ``pi_upper``, the prediction interval of a new count, from
        its exact posterior predictive distribution (whole numbers, so it covers at least ``conf_level``); ``prob_zero``, the probability that it is 0; with
        ``keep_draws`` also ``mean_draws`` (rows x draws).

        :param exposure: the exposure of every row, or one number for all; by default 1, so that the expected count is the rate per unit of exposure. The model
            does not keep its data: for the training rows, give their exposures.
        :param conf_level: of the intervals; by default that of the model."""
        table, rows = self._table(X, verbose)
        return _results(self._core.count(table, rows, _exposures(exposure, rows), self._conf_level(conf_level), bool(keep_draws), _threads(num_threads)))


#: The families of :func:`bart_machine_count`
COUNT_FAMILIES = ("poisson", "negative_binomial")

_CLASSES: dict[str, type[WrapperModel]] = {"causal": CausalModel, "survival": SurvivalModel, "competing_risks": SurvivalModel,
                                           "recurrent": RecurrentModel, "hurdle": HurdleModel, "count": CountModel}


def _wrapper_from_bytes(data: bytes) -> WrapperModel:
    core = _core.WrapperModel.deserialize(data)
    return _CLASSES[_core.kind_name(core.kind)](core)


def _covariates(X: Any, options: dict[str, Any], added: Sequence[str] = ()) -> tuple[Table, int, dict[str, Any]]:
    """The table, its rows and the options. added: the columns the model adds after the covariates, which interaction_constraints may number, from the
    number of covariates on, or name, unless a covariate has the name: it is then that covariate."""
    table, rows = training_table(X)
    return table, rows, _options(options, [c[0] for c in table] + list(added))


def bart_machine_causal(
    X: Any,
    treatment: Sequence[float] | NDArray[Any],
    y: Sequence[float] | NDArray[Any],
    *,
    binary: bool | None = None,
    propensity: bool | Sequence[float] | NDArray[Any] | None = None,
    overlap_rule: str | None = None,
    overlap_cut: float | None = None,
    exclude_flagged: bool | None = None,
    event_level: str | None = None,
    conf_level: float | None = None,
    added_weights: Sequence[float] | None = None,
    sparse_covariates_only: bool | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """Causal effects of a binary treatment (R: ``bart_machine_causal()``): a BART model of y given the covariates and the treatment (and
    the propensity score), whose differences at treatment 1 and 0 are the effects.

    :param X: the covariates, as for :func:`bartmachine.bart_machine`. One of numbers that has the name of a column that the model adds (below), here and in the other functions, is
        called ``x_<name>`` in the trees, with a warning; new data keep the name.
    :param treatment: 0 or 1 per row (both must occur).
    :param y: the response; 0 or 1 with ``binary``.
    :param binary: y is 0/1 and the effects are differences of P(y = 1).
    :param propensity: True (the engine's default): a probit model of the treatment, whose posterior mean becomes a covariate; False: none;
        or the propensity scores of the rows.
    :param overlap_rule: which units lack overlap (Hill and Su 2013): ``"sd"`` (the default) or ``"chisq"``.
    :param overlap_cut: the cut of that rule; by default 1 for sd and 0.05 for chisq.
    :param exclude_flagged: leave the units without overlap out of the averages.
    :param event_level: for display: the level of a binary response that is coded 1.
    :param conf_level: of the intervals at fitting time (R's ``conf_level``; 0.95 by default).
    :param added_weights: with ``cov_prior_vec``, the weights of the columns the model adds: ``treatment`` and, with a propensity score,
        ``propensity_score``.
    :param sparse_covariates_only: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each. For observational studies with a numeric response and many covariates of which few are expected to matter; off by default. It cannot
        be combined with ``sparse=False`` or ``added_weights``.
    :param verbose: taken by all functions that fit, but R prints nothing when it builds this model or the others here, and neither does this.
    :param wait: as for :func:`bartmachine.bart_machine`: False returns a :class:`bartmachine.BartMachineBuild` at once, here and in the other functions.
    :param options: those of :func:`bartmachine.bart_machine` (:class:`bartmachine.Options`), for every forest; ``sparse`` is off here unless it is given; ``factor_orders`` is not taken. The groups
        of ``interaction_constraints`` may name the columns the model adds (``"treatment"``, ``"propensity_score"``; ``"time"`` for survival and
        competing risks; ``"time"``, ``"num_previous"``, ``"time_since"`` for recurrent events), or number them after the covariates, which is the only way to
        mean them if a covariate has the name; an added column that no group names interacts with every column."""
    refuse_in_background(wait, progress)
    table, rows, given = _covariates(X, dict(options), ["treatment"] + ([] if propensity is False else ["propensity_score"]))
    if overlap_rule is not None and overlap_rule not in ("sd", "chisq"):
        raise ValueError('overlap_rule must be "sd" or "chisq"')
    mode: int | None = None
    scores = None
    if propensity is not None:
        if isinstance(propensity, (bool, np.bool_)):
            mode = 1 if propensity else 0
        else:
            mode, scores = 2, _vector("propensity", propensity, rows)
    wrapper = _wrapper(binary=binary, propensity=mode, propensity_scores=scores, overlap_chisq=None if overlap_rule is None else overlap_rule == "chisq",
                       overlap_cut=overlap_cut, exclude_flagged=exclude_flagged, event_level=event_level, conf_level=conf_level, added_weights=added_weights,
                       sparse_covariates_only=sparse_covariates_only)
    args = (table, rows, _vector("treatment", treatment, rows), _vector("y", y, rows), given, wrapper, _threads(num_threads))
    return _fitted(CausalModel)(_core.WrapperModel.fit_causal(*args, progress)) if wait else BartMachineBuild(_core.ModelBuild.fit_causal(*args), _fitted(CausalModel))


def _events(X: Any, time: Any, event: Any, num_time_points: int | None, conf_level: float | None, added_weights: Sequence[float] | None,
            num_threads: int | None, progress: Progress | None, wait: bool, options: dict[str, Any], competing: bool) -> Any:
    refuse_in_background(wait, progress)
    table, rows, given = _covariates(X, options, ["time"])
    codes = np.asarray(event)
    if codes.ndim != 1 or len(codes) != rows:
        raise ValueError(f"event must have a value per row of the data ({rows})")
    if codes.dtype.kind not in "biuf" or (codes.dtype.kind == "f" and not np.all(np.isfinite(codes) & (codes == np.round(codes)))):
        raise TypeError("event must be whole numbers: 0 for censored, else the type of event")
    codes = np.ascontiguousarray(codes, dtype=np.int32)
    if not competing and not np.isin(codes, (0, 1)).all():
        raise ValueError("event must be 0 (censored) or 1: for more types of event, use bart_machine_competing_risks")
    if competing and codes.max(initial=0) < 2:
        raise ValueError("competing risks need at least two types of event (codes 1 and 2): for one, use bart_machine_survival")
    wrapper = _wrapper(num_time_points=num_time_points, conf_level=conf_level, added_weights=added_weights)
    args = (table, rows, _vector("time", time, rows), codes, given, wrapper, _threads(num_threads))
    if wait:
        return _fitted(SurvivalModel, 4)(_core.WrapperModel.fit_events(*args, progress))
    return BartMachineBuild(_core.ModelBuild.fit_events(*args), _fitted(SurvivalModel))


def bart_machine_survival(
    X: Any,
    time: Sequence[float] | NDArray[Any],
    event: Sequence[int] | NDArray[Any],
    *,
    num_time_points: int | None = None,
    conf_level: float | None = None,
    added_weights: Sequence[float] | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """A discrete-time survival model (Sparapani et al. 2016; R: ``bart_machine_survival()``): a probit BART model of an event at each time
    of a grid, given the covariates and the time.

    :param time: positive, per row: of the event or of censoring.
    :param event: 1 for an event, 0 for censored.
    :param num_time_points: the grid has so many quantiles of the times; by default every distinct time.
    :param added_weights: with ``cov_prior_vec``, the weight of the column ``time``.
    :param options: as in :func:`bart_machine_causal`."""
    return _events(X, time, event, num_time_points, conf_level, added_weights, num_threads, progress, wait, dict(options), False)


def bart_machine_competing_risks(
    X: Any,
    time: Sequence[float] | NDArray[Any],
    event: Sequence[int] | NDArray[Any],
    *,
    num_time_points: int | None = None,
    conf_level: float | None = None,
    added_weights: Sequence[float] | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """Competing risks (R: ``bart_machine_competing_risks()``): as :func:`bart_machine_survival`, with event 0 for censored and 1, ..., C for the type
    of event (each must occur, C at least 2), a model per type."""
    return _events(X, time, event, num_time_points, conf_level, added_weights, num_threads, progress, wait, dict(options), True)


def bart_machine_recurrent(
    X: Any,
    event_times: Sequence[Sequence[float]],
    end_time: Sequence[float] | NDArray[Any],
    *,
    num_time_points: int | None = None,
    conf_level: float | None = None,
    added_weights: Sequence[float] | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """Recurrent events (Sparapani et al. 2020; R: ``bart_machine_recurrent()``): a probit BART model of an event at each time of a grid,
    given the covariates, the time, the number of earlier events and the time since the last.

    :param event_times: per subject (row of X), the times of its events, increasing and not after its end_time (possibly none).
    :param end_time: per subject, the end of its follow-up.
    :param added_weights: with ``cov_prior_vec``, the weights of ``time``, ``num_previous`` and ``time_since``."""
    refuse_in_background(wait, progress)
    table, rows, given = _covariates(X, dict(options), ["time", "num_previous", "time_since"])
    histories = _histories(event_times, end_time, rows)
    wrapper = _wrapper(num_time_points=num_time_points, conf_level=conf_level, added_weights=added_weights)
    args = (table, rows, *histories, given, wrapper, _threads(num_threads))
    return _fitted(RecurrentModel)(_core.WrapperModel.fit_recurrent(*args, progress)) if wait else BartMachineBuild(_core.ModelBuild.fit_recurrent(*args), _fitted(RecurrentModel))


def bart_machine_hurdle(
    X: Any,
    y: Sequence[float] | NDArray[Any],
    *,
    log_transform: bool | None = None,
    conf_level: float | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """A two-part (hurdle) model (R: ``bart_machine_hurdle()``): a probit BART model of whether y is zero, and a BART regression of the
    positive values.

    :param y: not negative, with zeros and at least 5 positive values.
    :param log_transform: model the positive part on the log scale (the engine's default: True)."""
    refuse_in_background(wait, progress)
    table, rows, given = _covariates(X, dict(options))
    wrapper = _wrapper(log_transform=log_transform, conf_level=conf_level)
    args = (table, rows, _vector("y", y, rows), given, wrapper, _threads(num_threads))
    return HurdleModel(_core.WrapperModel.fit_hurdle(*args, progress)) if wait else BartMachineBuild(_core.ModelBuild.fit_hurdle(*args), HurdleModel)


def bart_machine_count(
    X: Any,
    y: Sequence[float] | NDArray[Any],
    *,
    family: str = "poisson",
    exposure: Sequence[float] | NDArray[Any] | None = None,
    prior_sd: float | None = None,
    dispersion_prior: Sequence[float] | None = None,
    conf_level: float | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """Regression of counts with log-linear BART (Murray 2021; R: ``bart_machine_count()``): the logarithm of the rate is a sum of trees. The mean of row i is its
    exposure times the overall rate times f(x_i).

    :param y: the counts: whole numbers, not negative and not all 0.
    :param family: ``"poisson"``, or ``"negative_binomial"`` for counts that vary more: the variance is mean + mean^2 / kappa.
    :param exposure: a positive number per row, the time or the population that the counts are of; by default 1 each.
    :param prior_sd: the prior standard deviation of the logarithm of the rate; by default from the counts and ``k``.
    :param dispersion_prior: negative binomial: two positive numbers a and b, kappa / (1 + kappa) ~ Beta(a, b) (the engine's default: 5, 3).
    :param options: those of :func:`bartmachine.bart_machine`, but ``sample_k=True``, ``num_warm_start`` and ``dispersed_starts``, and those of the error variance (``q``,
        ``nu``, ``s_sq_y``, ``sig_sq_est``), which a count model does not have."""
    refuse_in_background(wait, progress)
    if family not in COUNT_FAMILIES:
        raise ValueError(f"family must be one of {', '.join(COUNT_FAMILIES)}")
    if dispersion_prior is not None and len(dispersion_prior) != 2:
        raise ValueError("dispersion_prior must be two positive numbers")
    table, rows, given = _covariates(X, dict(options))
    e = None if exposure is None else _vector("exposure", exposure, rows)
    if prior_sd is not None and not prior_sd > 0:
        raise ValueError("prior_sd must be a positive number")
    wrapper = _wrapper(negative_binomial=family == "negative_binomial", exposure=e, prior_sd=prior_sd, dispersion_prior=dispersion_prior, conf_level=conf_level)
    args = (table, rows, _vector("y", y, rows), given, wrapper, _threads(num_threads))
    return CountModel(_core.WrapperModel.fit_count(*args, progress)) if wait else BartMachineBuild(_core.ModelBuild.fit_count(*args), CountModel)


def is_wrapper_kind(data: bytes) -> bool:
    """Whether the bytes are a model file of one of these kinds (version 3) and not of a regression or classification"""
    return bool(_core.kind_of(data) in _KINDS.values())
