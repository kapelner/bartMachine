"""R's checks of fitted models: ``check_calibration()``, ``log_predictive_density()``, ``check_posterior_predictive()``, ``check_survival_predictions()``,
``check_causal_assumptions()``, ``check_systematic_error_regions()`` and ``check_extrapolation()``. The engine computes the numbers, the texts and the figures."""
from __future__ import annotations

from collections.abc import Callable, Mapping, Sequence
from typing import Any

import numpy as np
from numpy.typing import NDArray

from . import _core
from . import plots as _plots
from ._checks import draw_or_warn
from ._data import Table, _missing, column, training_table

Floats = NDArray[np.float64]
#: A statistic of :meth:`ModelChecks.check_posterior_predictive`: a name, or a function that gets the responses and returns a number
Statistic = str | Callable[[Floats], float]

ESTIMANDS = ("ATE", "ATT", "ATC")
_WHOLE_COLUMNS = ("n", "num_draws", "at_risk", "nearest", "outside")
_WHOLE_ARRAYS = ("folds", "region_of_record")
_NUMBERS = ("conf_level", "coverage_level", "threshold", "sd_y")  # one number each
_TEXTS = ("check", "title", "estimand", "propensity_source")  # one text each
_FIGURES = {"check_survival_predictions": ("brier", "risk_groups"), "check_causal_assumptions": ("overlap", "balance", "sensitivity")}


def _table_column(check: str, name: str, values: Any) -> list[Any]:
    given: list[Any] = values if isinstance(values, list) else values.tolist()
    if values is given:
        return list(given)
    if name == "flagged" and check == "check_extrapolation":
        return [None if v != v else bool(v) for v in given]
    if name in _WHOLE_COLUMNS:
        first = 1 if name == "nearest" else 0  # an index of a training row, which the engine counts from 1
        return [v if v != v else int(v) - first for v in given]
    return given


class ModelCheck:
    """What a check of a fitted model gives, such as :meth:`BartMachine.check_calibration`. ``print()`` shows R's text.

    Its attributes are R's tables and vectors, under R's names, which :attr:`results` lists and the methods explain. A table is a dict with a list per column, e.g. for
    ``pandas.DataFrame(check.table)``; vectors and matrices are arrays. NaN is R's NA. Regions and folds are numbered from 1, as in R and in the text; rows from 0."""

    results: dict[str, Any]
    """Everything by name: ``check.results["table"]`` is ``check.table``."""

    def __init__(self, pairs: list[tuple[str, Any]]) -> None:
        self._pairs = pairs
        by_name = dict(pairs)
        check = by_name["check"][0]
        self.results = {}
        for name, values in pairs:
            table, _, of = name.partition(".")
            if of:
                self.results.setdefault(table, {})[of] = _table_column(check, of, values)
            elif name in _TEXTS:
                self.results[name] = values[0]
            elif name in _NUMBERS:
                self.results[name] = float(values[0])
            else:
                self.results[name] = values.astype(np.int32) if name in _WHOLE_ARRAYS else values

    def __getattr__(self, name: str) -> Any:
        if not name.startswith("_") and name != "results":  # these are missing only while an object is copied
            if name in self.results:
                return self.results[name]
            raise AttributeError(f"{self.results['check']}() gave no {name!r}: there are {', '.join(self.results)}")
        raise AttributeError(name)

    def __dir__(self) -> list[str]:
        return [*super().__dir__(), *self.results]

    def __repr__(self) -> str:
        return f"<bartmachine.ModelCheck: {self.results['check']}>"

    def text(self, digits: int | None = None) -> str:
        """The text that R prints of the result, line for line.

        :param digits: the significant digits; by default R's, 3 of the checks of survival and causal models and 7 of the others."""
        return _core.check_text(self._pairs, 0 if digits is None else int(digits))

    def __str__(self) -> str:
        return self.text().removesuffix("\n")

    @property
    def figures(self) -> dict[str, _plots.Figure]:
        """The plots of R's function by name: ``brier`` and ``risk_groups`` of the check of survival predictions, ``overlap``, ``balance`` and ``sensitivity`` of that of
        causal assumptions, one called ``check`` of the others, and none of the log predictive density."""
        parts = _core.check_figures(self._pairs)
        names = _FIGURES.get(self.results["check"], ("check",))
        return {name: _plots.Figure([part], height=_plots.height_of(part)) for name, part in zip(names, parts)}

    @property
    def figure(self) -> _plots.Figure | None:
        """The plot of a check that has one; None if there is none or, see :attr:`figures`, several."""
        figures = self.figures
        return next(iter(figures.values())) if len(figures) == 1 else None

    def plot(self, ax: Any = None) -> Any:
        """Draws the plots with matplotlib, each as a figure of its own, and returns the :class:`matplotlib.figure.Figure`, or a dict of them where there are several.

        :param ax: an Axes to draw into, if there is one plot with one panel."""
        figures = self.figures
        if not figures:
            raise ValueError(f"{self.results['check']}() has no plot")
        if ax is not None and len(figures) > 1:
            raise ValueError(f"there are {len(figures)} plots, which cannot be drawn into one Axes: draw one of `figures`")
        drawn = {name: figure.draw(ax) for name, figure in figures.items()}
        return drawn if len(drawn) > 1 else next(iter(drawn.values()))


def _floats(name: str, values: Any) -> list[float]:
    """Numbers, or one, with NaN for the missing ones, about which the engine decides"""
    given = column(name, [values] if np.ndim(values) == 0 else values)
    if len(given) != 2:
        raise TypeError(f"{name} must be numeric")
    out: list[float] = given[1].tolist()
    return out


def _codes(labels: Sequence[Any], new_y: Any) -> list[float]:
    """The number of each label, by its value or its text; NaN: missing"""
    from ._model import _label  # here, as that module imports this one

    given = np.asarray(new_y, dtype=object).ravel()
    by_value, by_text = ({key(v): k for k, v in enumerate(labels)} for key in (lambda v: v, _label))
    codes, unknown = [], []
    for value, missing in zip(given.tolist(), _missing(given).tolist()):
        code = np.nan if missing else by_value.get(value, by_text.get(_label(value)))
        if code is None:
            unknown.append(_label(value))
        else:
            codes.append(float(code))
    if unknown:
        raise ValueError(f"new_y has levels the model was not trained on: {', '.join(dict.fromkeys(unknown))}.")
    return codes


def _whole(name: str, values: Any) -> list[int]:
    numbers = np.array(_floats(name, values))
    if not np.all(np.isfinite(numbers) & (numbers == np.round(numbers))):
        raise ValueError(f"{name} must be whole numbers, without missing values")
    return [int(v) for v in numbers]


def _statistics(given: Any) -> tuple[list[str], list[str], list[Callable[[Floats], Any]]]:
    """The statistics as the engine takes them ("": a function), the names that the user gave ("": none), and the functions"""
    if isinstance(given, Mapping):
        names, chosen = [str(name) for name in given], list(given.values())
    else:
        chosen = [given] if isinstance(given, str) or callable(given) else list(given)
        names = [""] * len(chosen)
    for statistic in chosen:
        if not isinstance(statistic, str) and not callable(statistic):
            raise TypeError(f"a statistic is a name or a function, not {statistic!r}")
    if not chosen or "" in chosen:
        raise ValueError("statistics must have names of statistics or functions")
    return ["" if callable(s) else s for s in chosen], names, [s for s in chosen if callable(s)]


def _value(function: Callable[[Floats], Any], name: str, responses: Floats) -> float:
    value = np.asarray(function(responses))
    if value.size != 1 or value.dtype.kind not in "biuf":
        raise ValueError(f'The statistic "{name}" must return one number for a vector of responses.')
    return float(value.item())


def _finished(pairs: list[tuple[str, Any]], functions: list[Callable[[Floats], Any]]) -> list[tuple[str, Any]]:
    """The check of predictive distributions with the values of the user's functions, which the engine leaves to the caller"""
    open_ = dict(pairs)
    names = [name for name, own in zip(open_["statistics"], open_["is_function"]) if own]
    observed = [_value(f, name, open_["y"].copy()) for f, name in zip(functions, names)]
    replicated = [_value(f, name, simulated.copy()) for f, name in zip(functions, names) for simulated in open_["replicates"].T]
    return _core.finish_posterior_predictive(pairs, observed, replicated)


def _progress(what: str, progress: Callable[[float], bool | None] | None, verbose: bool) -> Callable[[float], bool | None] | None:
    if not verbose:
        return progress
    shown = -1

    def say(share: float) -> bool | None:
        nonlocal shown
        if int(10 * share) > shown:
            shown = int(10 * share)
            print(f"{what}: {10 * shown}%", flush=True)
        return None if progress is None else progress(share)

    return say


class ModelChecks:
    """R's checks of fitted models, which every kind of model has as methods. Which models a check is for is said there; the others are refused, with R's message."""

    def _table(self, X: Any, verbose: bool = False) -> tuple[Table, int]:
        raise NotImplementedError

    def _labels_of_checks(self) -> Sequence[Any] | None:
        """The labels of a classification in the order of their numbers in the engine; None: the response is a number"""
        return None

    def _check(self, check: str, X: Any, new_data: Any, plot: bool, num_threads: int | None, progress: Any = None, verbose: bool = False, search_in: Any = None,
               functions: list[Callable[[Floats], Any]] | None = None, **given: Any) -> ModelCheck:
        from ._model import _threads  # here, as that module imports this one

        numbers: dict[str, Any] = {name: value for name, value in given.items() if value is not None}
        labels = self._labels_of_checks()
        for name in ("new_exposure", "new_y_upper", "new_time", "times", "propensity", "new_y"):
            if name in numbers:
                numbers[name] = _codes(labels, numbers[name]) if name == "new_y" and labels is not None else _floats(name, numbers[name])
        if "new_event" in numbers:  # what is not a whole number is no event either, and refused by the engine as -1 is
            numbers["new_event"] = [int(v) if v in (0, 1) else -1 for v in _floats("new_event", numbers["new_event"])]
        if "folds_vec" in numbers:
            numbers["folds_vec"] = _whole("folds_vec", numbers["folds_vec"])
        model = getattr(self, "_core")  # of another type in each class
        pairs = _core.check_model(check, model, None if X is None else self._table(X), None if new_data is None else self._table(new_data),
                                  None if search_in is None else training_table(search_in), numbers, _threads(num_threads), _progress(check, progress, verbose))
        result = ModelCheck(_finished(pairs, functions) if functions else pairs)
        if plot:
            for figure in result.figures.values():
                draw_or_warn(figure, 3)
        return result

    def check_calibration(
        self, X: Any = None, *, new_data: Any = None, new_y: Any = None, new_exposure: Any = None, new_y_upper: Any = None, k_folds: float = 5, folds_vec: Any = None,
        num_bins: int = 10, num_groups: int = 4, coverage_level: float = 0.9, conf_level: float = 0.95, seed: int | None = None, plot: bool = True, verbose: bool = False,
        num_threads: int | None = None, progress: Callable[[float], bool | None] | None = None,
    ) -> ModelCheck:
        """R's ``check_calibration()``: whether the predicted probabilities, or the predictive distribution of a regression, count or hurdle model, agree with responses that
        the model did not see: each fold of the training data predicted by a model of the others or, with new_data, those. For all models but quantile, survival and causal ones.

        Classes: ``table`` (``level``, ``test``, ``statistic``, ``df``, ``p_value``, ``n``), ``bins`` (the mean predicted probability and the observed share by bin: ``level``,
        ``predicted``, ``observed``, ``lower``, ``upper``, ``n``), ``calibration_error`` (one per level in ``shown_levels``: the mean distance of ``observed`` from ``predicted``, weighted by ``n``) and ``p_hat`` (records x ``levels``). Others: ``table`` (the
        same without ``level``), ``pit`` (where each response falls in its predictive distribution, between 0 and 1: uniform for a calibrated model), ``histogram`` of these
        (``from``, ``to``, ``density``, ``lower``, ``upper``), ``coverage`` of the prediction intervals (``level``, ``coverage``, ``lower``, ``upper``)
        and ``coverage_by_prediction``, that of the intervals of ``coverage_level`` by the size of the prediction (``from``, ``to``, ``n``, ``coverage``, ``lower``, ``upper``). Small p-values say that the
        model is not calibrated. ``folds`` has the fold of every training row.

        The tests but ``coverage`` are averages over the records: prediction intervals that are too wide for small
        predictions and too narrow for large ones can pass them. ``coverage`` and the table ``coverage_by_prediction``
        look at groups of records by the size of the held-out prediction (4, ``num_groups``): whether the 90%
        intervals (``coverage_level``) contain 90% of the responses in each. If they do not, fit a heteroskedastic
        model, whose intervals follow the noise.

        :param X: the training data, which the model does not keep; not needed with new_data, nor of use for a model from a file.
        :param new_data: data that the model was not fitted to (this is not checked), with their responses.
        :param new_y: the responses; for classes labels of the model, or 1 and 0 if it has none.
        :param new_exposure: count models: the exposures of new_data, or one number for all.
        :param new_y_upper: models with censoring: the upper ends of the responses, infinite if right-censored; by default all are observed.
        :param k_folds: the number of random folds; ``math.inf`` leaves out one row at a time.
        :param folds_vec: a whole number per training row, its fold, instead of random ones.
        :param num_bins: of the probabilities or of the histogram.
        :param num_groups: the groups by the size of the prediction, for the coverage in each; not of classes.
        :param coverage_level: the level of the prediction intervals whose coverage is given by group.
        :param conf_level: of the intervals.
        :param seed: of the folds and their models.
        :param plot: draw the plot with matplotlib (without it there is a warning and no drawing); the result has it as ``figure`` in any case.
        :param verbose: print the progress.
        :param progress: called now and then with the share of the work that is done; the work stops if it returns False."""
        return self._check("check_calibration", X, new_data, plot, num_threads, progress, verbose, new_y=new_y, new_exposure=new_exposure, new_y_upper=new_y_upper,
                           k_folds=float(k_folds), folds_vec=folds_vec, num_bins=int(num_bins), num_groups=int(num_groups),
                           coverage_level=float(coverage_level), conf_level=float(conf_level), seed=seed)

    def log_predictive_density(
        self, X: Any = None, *, new_data: Any = None, new_y: Any = None, new_exposure: Any = None, new_y_upper: Any = None, k_folds: float = 5, folds_vec: Any = None,
        seed: int | None = None, verbose: bool = False, num_threads: int | None = None, progress: Callable[[float], bool | None] | None = None,
    ) -> ModelCheck:
        """R's ``log_predictive_density()``: the sum of the logarithms of the predictive densities (probabilities, of classes and counts) of responses that the model did not see,
        for comparing models of the same responses; the larger the better. Give both models the same ``folds_vec``, and see the differences of their ``pointwise``. For the models of
        :meth:`check_calibration`, whose parameters it has.

        ``table`` has one row: ``log_density``, its standard error ``se``, ``mean`` (per record) and ``n``; ``pointwise`` a number per record."""
        return self._check("log_predictive_density", X, new_data, False, num_threads, progress, verbose, new_y=new_y, new_exposure=new_exposure, new_y_upper=new_y_upper,
                           k_folds=float(k_folds), folds_vec=folds_vec, seed=seed)

    def check_posterior_predictive(
        self, X: Any = None, *, statistics: Statistic | Sequence[Statistic] | Mapping[str, Statistic] | None = None, predictions: str = "in_sample", k_folds: float = 5,
        folds_vec: Any = None, num_draws: int = 1000, conf_level: float = 0.95, seed: int | None = None, plot: bool = True, verbose: bool = False,
        num_threads: int | None = None, progress: Callable[[float], bool | None] | None = None,
    ) -> ModelCheck:
        """R's ``check_posterior_predictive()``: whether responses that the fitted model simulates look like the observed ones, judged by statistics of them. For regressions
        (not of a quantile, nor of censored responses), count and hurdle models.

        ``table``: ``statistic``, ``observed``, the ``mean`` and the interval ``lower``, ``upper`` of the simulated values, ``p_value`` (two-sided) and ``num_draws``;
        ``replicated`` has the simulated values (sets x statistics).

        :param X: the training data. A model from a file cannot be checked.
        :param statistics: of ``"mean"``, ``"variance"``, ``"skewness"``, ``"min"``, ``"max"`` and ``"share_zeros"``, and functions that get an array of responses and return a
            number; a dict gives them names. By default those that the model does not fit by itself.
        :param predictions: ``"in_sample"``, or ``"out_of_fold"``: each fold is simulated by a model of the others.
        :param num_draws: the simulated sets of responses.
        :param k_folds: see :meth:`check_calibration` for the other parameters."""
        if predictions not in ("in_sample", "out_of_fold"):
            raise ValueError('predictions must be "in_sample" or "out_of_fold"')
        chosen, names, functions = ([], [], []) if statistics is None else _statistics(statistics)
        return self._check("check_posterior_predictive", X, None, plot, num_threads, progress, verbose, functions=functions, statistics=chosen, statistic_names=names,
                           out_of_fold=predictions == "out_of_fold", k_folds=float(k_folds), folds_vec=folds_vec, num_draws=int(num_draws), conf_level=float(conf_level), seed=seed)

    def check_survival_predictions(
        self, X: Any = None, *, new_data: Any = None, new_time: Any = None, new_event: Any = None, times: Any = None, num_groups: int = 3, log_scale: bool = True,
        k_folds: float = 5, folds_vec: Any = None, conf_level: float = 0.95, seed: int | None = None, plot: bool = True, verbose: bool = False,
        num_threads: int | None = None, progress: Callable[[float], bool | None] | None = None,
    ) -> ModelCheck:
        """R's ``check_survival_predictions()``: how well the predicted survival curves of subjects that the model did not see rank the subjects and agree with what happened. For
        models of :func:`bart_machine_survival`, and regressions with right-censored responses.

        ``summary``: ``measure`` (``concordance``, ``integrated_brier``, ``integrated_brier_km``, that of the Kaplan-Meier curve, which knows no covariates, and ``scaled_brier``),
        ``estimate``, ``lower``, ``upper``; ``risk_groups``: ``group``, ``n``, ``observed`` and ``expected`` events, ``statistic``, ``p_value``; ``brier``: ``time``, ``brier``,
        ``brier_km``, ``scaled_brier``; ``curves``: ``group``, ``time``, ``predicted``, ``observed`` (Kaplan-Meier), ``lower``, ``upper``, ``at_risk``; and ``survival``, the predicted
        probabilities (subjects x times).

        :param X: the training data; not needed with new_data.
        :param new_data: subjects that the model was not fitted to.
        :param new_time: their times, of the event or of censoring.
        :param new_event: 1 for an event, 0 for censored.
        :param times: at which the curves are compared, increasing; by default chosen from the data.
        :param num_groups: the groups by predicted risk.
        :param log_scale: a regression with censored responses is of the logarithm of the time; False: of the time itself.
        :param k_folds: see :meth:`check_calibration` for the other parameters."""
        return self._check("check_survival_predictions", X, new_data, plot, num_threads, progress, verbose, new_time=new_time, new_event=new_event, times=times,
                           num_groups=int(num_groups), log_scale=bool(log_scale), k_folds=float(k_folds), folds_vec=folds_vec, conf_level=float(conf_level), seed=seed)

    def check_causal_assumptions(
        self, X: Any = None, *, estimand: str = "ATE", propensity: Any = None, k_folds: float = 5, folds_vec: Any = None, conf_level: float | None = None,
        seed: int | None = None, plot: bool = True, num_threads: int | None = None, progress: Callable[[float], bool | None] | None = None,
    ) -> ModelCheck:
        """R's ``check_causal_assumptions()``: overlap of the treated and the control units, balance of the covariates after weighting by the propensity score, and how strong an
        unmeasured confounder would have to be to explain the effect away. For models of :func:`bart_machine_causal` and :func:`bart_machine_bcf`.

        ``overlap``: ``arm``, ``n``, ``effective_n``, ``min``, ``median``, ``max`` of the propensity scores, ``outside`` (units beyond the scores of the other arm), ``flagged``;
        ``balance``: ``covariate``, ``mean_treated``, ``mean_control``, ``difference`` (standardized), ``weighted_difference``, ``variance_ratio``, ``weighted_variance_ratio``;
        ``sensitivity``: ``estimand``, ``estimate``, ``lower``, ``upper``, the bias (``bias_estimate``, ``bias_interval``) and the strength of a confounder
        (``strength_estimate``, ``strength_interval``) that would take the estimate, or the end of its interval, to 0; ``benchmarks``: what leaving out each covariate would do
        (``covariate``, ``difference``, ``effect``, ``bias``); ``propensity`` and ``weights`` per unit.

        :param X: the covariates of the fit. A model from a file cannot be checked.
        :param estimand: ``"ATE"``, ``"ATT"`` or ``"ATC"``, which the weights are for.
        :param propensity: a score per training row, or ``"model"`` for those of the model; by default the scores given to the model, or else estimated out of fold.
        :param conf_level: by default that of the model.
        :param k_folds: see :meth:`check_calibration` for the other parameters."""
        if estimand not in ESTIMANDS:
            raise ValueError('estimand must be "ATE", "ATT" or "ATC"')
        of_model = isinstance(propensity, str)
        if of_model and propensity != "model":
            raise ValueError('propensity must be a score for each training row, or "model"')
        return self._check("check_causal_assumptions", X, None, plot, num_threads, progress, estimand=ESTIMANDS.index(estimand), model_propensity=of_model,
                           propensity=None if of_model else propensity, k_folds=float(k_folds), folds_vec=folds_vec,
                           conf_level=None if conf_level is None else float(conf_level), seed=seed)

    def check_systematic_error_regions(
        self, X: Any = None, *, new_data: Any = None, new_y: Any = None, new_exposure: Any = None, search_in: Any = None, max_depth: int = 2, min_size: int | None = None,
        num_sign_flips: int = 199, k_folds: float = 5, folds_vec: Any = None, conf_level: float = 0.95, seed: int | None = None, plot: bool = True, verbose: bool = False,
        num_threads: int | None = None, progress: Callable[[float], bool | None] | None = None,
    ) -> ModelCheck:
        """R's ``check_systematic_error_regions()``: regions of the predictors in which the model predicts too low or too high on average, found by a small tree of the errors
        at rows that the model did not see. For regressions (not of a quantile, nor of censored responses), two classes, count and hurdle models.

        ``table``: ``region`` (its rule), ``n``, ``mean_error`` (response minus prediction), ``lower``, ``upper``, ``statistic``, ``p_value`` (which allows for the search)
        and ``share_of_mse``; ``errors`` and ``region_of_record`` (from 1, the row of the table) have a value per record.

        :param X: the training data; not needed with new_data.
        :param new_data: data that the model was not fitted to, with ``new_y`` and, of count models, ``new_exposure``, as for :meth:`check_calibration`.
        :param search_in: other columns to look for regions in, such as variables that are not in the model, with a row per record.
        :param max_depth: of the tree.
        :param min_size: the fewest records of a region; by default the larger of 10 and 5% of the records.
        :param num_sign_flips: the random changes of the signs of the errors that the p-values come from.
        :param k_folds: see :meth:`check_calibration` for the other parameters."""
        return self._check("check_systematic_error_regions", X, new_data, plot, num_threads, progress, verbose, search_in, new_y=new_y, new_exposure=new_exposure,
                           max_depth=int(max_depth), min_size=None if min_size is None else int(min_size), num_sign_flips=int(num_sign_flips), k_folds=float(k_folds),
                           folds_vec=folds_vec, conf_level=float(conf_level), seed=seed)

    def check_extrapolation(self, X: Any = None, new_data: Any = None, *, plot: bool = True, num_threads: int | None = None) -> ModelCheck:
        """R's ``check_extrapolation()``: which new rows are unlike the training data, so that their predictions are extrapolations. The distance to the nearest training row weighs
        each feature by how much the model uses it. For all models but count, hurdle, survival and causal ones.

        ``table`` has a row per row of new_data: ``dissimilarity``, ``flagged`` (above ``threshold``; None: not known), ``nearest`` (the most similar training row, from 0) and
        ``outside`` (the numeric predictors beyond their training range); ``training`` has the dissimilarity of every training row from the others, and ``weights`` the weight of
        each of ``features``.

        :param X: the training data. A model from a file cannot be checked.
        :param new_data: the rows that are to be predicted.
        :param plot: see :meth:`check_calibration`."""
        return self._check("check_extrapolation", X, new_data, plot, num_threads)
