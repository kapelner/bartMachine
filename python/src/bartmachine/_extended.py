"""The models of engine 2.3.0 whose sampler does more than the trees: a linear part and random intercepts, censored and ordinal responses, heteroskedastic
noise (R's ``bartMachine()`` with ``linear_covariates``, ``random_intercepts``, ``censored`` / ``y_upper``, an ordered factor, ``heteroskedastic``), and
Bayesian causal forests (R's ``bart_machine_bcf()``). The engine computes everything, and the files are those of R's ``bart_machine_save()``."""
from __future__ import annotations

import math
import os
from collections.abc import Callable, Mapping, Sequence
from pathlib import Path
from typing import Any, Unpack

import numpy as np
from numpy.typing import NDArray

from . import _core
from . import plots as _plots
from ._background import BartMachineBuild, refuse_in_background
from ._checks import AssumptionCheck, draw_or_warn, error_normality, glance_of, summary_values_of
from ._data import Table, _is_frame, _pandas, new_table, training_table
from ._model import (BartMachine, ConvergenceDiagnostics, Options, PartialDependence, Progress, _both_given, _codes_of_two_classes, _column_number, _diagnose, _fitted,
                     _illustrate, _known_labels, _label, _numbers, _options, _Problem, _say, _threads, _warn_of_new_data, _warn_of_unreliable_means)
from ._model_checks import ModelChecks
from ._wrappers import Results, _vector, augment_effects, tidy_effects

Floats = NDArray[np.float64]
Ints = NDArray[np.int32]

LINKS = ("probit", "cloglog")
#: The options of these models besides those of :class:`bartmachine.Options`, which :func:`bartmachine.bart_machine` takes too
EXTENDED_OPTIONS = ("linear_covariates", "random_intercepts", "censored", "y_upper", "heteroskedastic", "num_variance_trees", "variance_prior_sd", "ordinal_link")
_EXTENDED_KINDS = (30, 31, 32, 33, 35, 36, 37, 38)
_BCF_KIND = 34


def is_extended_kind(data: bytes) -> bool:
    return _core.kind_of(data) in _EXTENDED_KINDS


def is_bcf_kind(data: bytes) -> bool:
    return _core.kind_of(data) == _BCF_KIND


def ordered_levels(y: Any) -> list[Any] | None:
    """The categories of an ordered pandas categorical with three or more, from the lowest (R's ordered factor); None for anything else"""
    pd = _pandas()
    if pd is None or not isinstance(getattr(y, "dtype", None), pd.CategoricalDtype) or not y.dtype.ordered or len(y.dtype.categories) < 3:
        return None
    return list(y.dtype.categories)


def _results(pairs: list[tuple[str, Floats]]) -> Results:
    return {name: values for name, values in pairs}


class _NewData:
    """The columns that new data must have, and what they are"""

    def __init__(self, core: Any, columns: list[tuple[str, list[str] | None]], in_order: bool) -> None:
        self.core, self.columns, self.in_order = core, columns, in_order

    def table(self, X: Any, verbose: bool) -> tuple[Table, int]:
        if not self.in_order and not (_is_frame(X) or hasattr(X, "keys")):
            raise ValueError("a model that was loaded does not know the order of the columns of its training data: give a DataFrame or a dict of columns")
        table = new_table(X, self.columns)
        if verbose:
            _warn_of_new_data(self, X)
        return table

    def new_data_warning(self, table: Table, rows: int) -> str:
        text: str = self.core.new_data_warning(table, rows)
        return text


class ExtendedModel(ModelChecks):
    """A model whose sampler does more than the trees, made by :func:`bart_machine_extended`, :func:`bart_machine_ordinal`, :func:`bartmachine.bart_machine` (with their options, or an
    ordered categorical), :func:`bartmachine.bart_machine_load` or :func:`bartmachine.from_bytes`. It cannot be changed, and can be pickled and copied.

    New data, ``X`` in the methods, are as for :class:`bartmachine.BartMachine`, with every column of the training data, also those of the linear part and
    the random intercepts; a loaded model needs them by name. A group that the training data did not have gets the intercept 0, and the variance of
    the intercepts as further noise."""

    def __init__(self, core: _core.ExtendedModel, classes: Sequence[Any] | None = None, order: Sequence[str] | None = None) -> None:
        self._core = core
        self._trees = core.trees()
        if classes is None and core.labels:
            classes = core.labels if core.ordinal else [core.labels[1], core.labels[0]]
        self._classes = None if classes is None else list(classes)
        known: dict[str, list[str] | None] = dict(self._trees.columns)
        known.update({name: None for name in core.linear_covariates})
        if core.random_intercepts:
            known[core.random_intercepts] = core.groups
        self._order = None if order is None else list(order)
        self._new = _NewData(core, [(name, known[name]) for name in (known if order is None else order)], order is not None)

    def __repr__(self) -> str:
        return f"<bartmachine.ExtendedModel: {self.kind}, {self._trees.num_trees} trees, {self.num_samples} draws>"

    def __str__(self) -> str:
        return self.summary()

    def __reduce__(self) -> tuple[Any, ...]:
        return _extended_from_bytes, (self.to_bytes(), self._classes, self._order)

    @classmethod
    def from_bytes(cls, data: bytes) -> ExtendedModel:
        """A model from :meth:`to_bytes` or a file of R's ``bart_machine_save()``; a model of another kind is refused."""
        return cls(_core.ExtendedModel.deserialize(data))

    # ---- What is in it

    @property
    def kind(self) -> str:
        """The most specific part: ``"quantile"``, ``"log_response"``, ``"ordinal"``, ``"nonparametric_errors"``, ``"heteroskedastic"``, ``"random_intercepts"``, ``"linear_part"`` or ``"censored"``, in this order. The parts
        can be combined: see the other properties."""
        return _core.kind_name(self._core.kind)

    @property
    def classification(self) -> bool:
        """Whether the response has two classes; an ordinal model is none."""
        return self._core.classification

    @property
    def ordinal(self) -> bool:
        return self._core.ordinal

    @property
    def censored(self) -> bool:
        return self._core.censored

    @property
    def heteroskedastic(self) -> bool:
        return self._core.heteroskedastic

    @property
    def log_response(self) -> bool:
        """Whether it is a model of log(y) (``response_transform="log"``): the predictions, their draws and the intervals are on the scale of y; the standard deviation of
        the noise, the linear part, :attr:`trees`, the summary and the checks of the noise are on that of log(y)."""
        return self._core.log_response

    @property
    def quantile(self) -> float | None:
        """The probability of the quantile that a quantile model (``quantile``) is of, else None: the predictions, their draws and the credible intervals are of that
        quantile of y. The sigma^2 of :attr:`trees` is then the variance of the working (asymmetric Laplace) errors, not that of the noise."""
        value = self._core.quantile
        return None if math.isnan(value) else value

    @property
    def nonparametric_errors(self) -> bool:
        """Whether the errors are a Dirichlet-process mixture of normals (``nonparametric_errors=True``). ``mean`` of the predictions is then E(y | x), in every draw f(x)
        plus the mean of the errors; the prediction intervals are quantiles of the mixture; and where sigma^2 is for normal errors is the variance of the errors."""
        return self._core.nonparametric_errors

    @property
    def num_samples(self) -> int:
        """The number of posterior draws."""
        return self._core.num_samples

    @property
    def classes(self) -> list[Any] | None:
        """The labels of an ordinal model, from the lowest, or the two of a classification, that whose probability is predicted last (of a loaded model as
        texts); None for a regression."""
        return None if self._classes is None else list(self._classes)

    @property
    def linear_covariates(self) -> list[str]:
        """The columns that enter linearly."""
        return self._core.linear_covariates

    @property
    def random_intercepts(self) -> str | None:
        """The column whose levels have random intercepts, or None."""
        return self._core.random_intercepts or None

    @property
    def groups(self) -> list[str]:
        """The levels of :attr:`random_intercepts`."""
        return self._core.groups

    @property
    def columns(self) -> dict[str, list[str] | None]:
        """The columns that new data need: the levels of a factor, None for numbers."""
        return dict(self._new.columns)

    @property
    def trees(self) -> BartMachine:
        """The trees as a model of their own, for what is asked about trees: features, split counts and shares, tree depths, the draws of sigma^2, the record
        of the sampler. Its predictions leave the other parts of the model out."""
        return BartMachine(self._trees)

    def bart_machine_convergence_diagnostics(
        self,
        X: Any = None,
        *,
        num_rows: int | None = None,
        rows: Sequence[int] | None = None,
        rhat_threshold: float = 1.01,
        geweke_frac1: float = 0.1,
        geweke_frac2: float = 0.5,
        geweke_z_threshold: float = 1.96,
        num_threads: int | None = None,
    ) -> ConvergenceDiagnostics:
        """R's ``bart_machine_convergence_diagnostics()``; ``print()`` of the result is R's text. The arguments are those of
        :meth:`bartmachine.BartMachine.bart_machine_convergence_diagnostics`. f(x) is that of the whole model, with the linear part and the random intercepts (so X
        needs their columns), unlike that of :attr:`trees`: the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y).

        The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
        the printed line says; look at that of f(x).
        """
        return ConvergenceDiagnostics(_diagnose(self._core, lambda X: self._new.table(X, False), X, num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2,
                                                geweke_z_threshold, num_threads))

    def get_linear_part(self) -> Results:
        """R's ``get_linear_part()``, what the model has of: ``beta`` (``num_samples`` x linear covariates, per unit of each), ``random_intercepts``
        (``num_samples`` x groups) and ``tau_sq`` (``num_samples``, their variance), on the scale of the response or, for classes, the probit scale."""
        return _results(self._core.linear_part())

    def get_cutpoints(self) -> Floats:
        """R's ``get_cutpoints()``: the draws of the cutpoints of an ordinal model, ``num_samples`` x (levels - 1)."""
        return _results(self._core.cutpoints())["cutpoints"]

    def get_error_density(self, grid: Sequence[float] | Floats | None = None, *, conf_level: float = 0.95, num_threads: int | None = None) -> Results:
        """R's ``get_error_density()`` of a model with ``nonparametric_errors=True``: the density of the errors y - E(y | x), on the scale of the response. The results:
        ``grid``; ``density``, its posterior mean at the grid, which is the predictive density of an error; ``intervals`` (points x 2), its central credible intervals;
        ``density_posterior_samples`` (points x ``num_samples``); and by draw ``num_clusters``, the number of clusters of the training rows, and ``concentration``.

        :param grid: the errors at which the density is wanted; by default 201 equally spaced points between the 0.001 and the 0.999 quantile of an error.
        :param conf_level: of the credible intervals of the density."""
        at = [] if grid is None else np.asarray(grid, dtype=np.float64).ravel().tolist()
        if grid is not None and not at:
            raise ValueError("the grid must have a point")
        return _results(self._core.error_density(at, float(conf_level), _threads(num_threads)))

    def fit_results(self) -> Results:
        """What only fitting gives (empty after loading): ``in_sample_mean`` and, for an ordinal model, ``class_probs`` (rows x levels), ``class`` (from 0)
        and ``misclassification_error``; for a quantile model ``check_loss``, ``PseudoR1`` and ``share_below`` (see :meth:`bart_predict_for_test_data`)."""
        return _results(self._core.fit_results())

    def _held_out(self, new_data: Any, new_y: Any, num_threads: int | None) -> list[tuple[str, Floats]] | None:
        if not _both_given(new_data, new_y):
            return None
        if self.ordinal:
            labels = [_label(v) for v in self._classes or []]
            given = [_label(v) for v in np.asarray(new_y).ravel().tolist()]
            _known_labels(given, labels)
            y = np.array([labels.index(v) for v in given], dtype=np.float64)
        else:
            y = _codes_of_two_classes(new_y, self._classes) if self.classification else _numbers(new_y, "new_y")
        errors = self._core.held_out_errors(*self._new.table(new_data, False), y, _threads(num_threads))
        for name, values in errors:
            if name == "unreliable_means":
                _warn_of_unreliable_means(values[0], len(y))
        return errors

    def summary(self, *, new_data: Any = None, new_y: Any = None, num_threads: int | None = None) -> str:
        """R's ``summary()`` (and ``print()``) of the model, line for line. ``print(model)`` shows it.

        :param new_data: rows that the model was not fitted to, for the held-out errors, as in :meth:`bartmachine.BartMachine.summary`: on the scale of y for a
            model of log(y); an ordinal model has the share misclassified and the multiclass Brier score; an error for a censored model and for a quantile model, whose
            errors :meth:`bart_predict_for_test_data` gives. For a model of log(y) a ``RuntimeWarning`` says if a few extreme draws rule some of the means, and so the RMSE.
        :param new_y: their responses, for classes the labels of :attr:`classes`."""
        held_out = self._held_out(new_data, new_y, num_threads)
        return self._core.summary() if held_out is None else _core.summary_with_held_out(self._core.summary(), held_out)

    def summary_values(self, *, new_data: Any = None, new_y: Any = None, num_threads: int | None = None) -> dict[str, Any]:
        """The numbers of :meth:`summary` by R's names, as :meth:`bartmachine.BartMachine.summary_values`. An ordinal model has no ``rhat``, and its
        ``misclassification_error`` is not rounded. ``rhat`` is of the whole f(x), with the linear part and the random intercepts.
        With ``new_data`` a model of log(y) also has ``unreliable_means``, as :meth:`predict`, with its warning."""
        kind = "ordinal" if self.ordinal else "classification" if self.classification else "regression"
        pairs = self._core.summary_values() + (self._held_out(new_data, new_y, num_threads) or [])
        return summary_values_of(pairs, _core.engine_version, kind, None if self.ordinal else "f(x)")

    def tidy(self, type: str = "splits") -> dict[str, list[Any]]:
        """R's ``tidy()``: how much the trees use each feature, as :meth:`bartmachine.BartMachine.tidy`."""
        return self.trees.tidy(type)

    def glance(self) -> dict[str, Any]:
        """R's ``glance()``, as :meth:`bartmachine.BartMachine.glance`; ordinal: ``misclassification_error``, and ``rhat`` is NaN."""
        return glance_of(self.summary_values())

    # ---- Predictions

    def _table(self, X: Any, verbose: bool = False) -> tuple[Table, int]:
        return self._new.table(X, verbose)

    def _labels_of_checks(self) -> Sequence[Any] | None:
        if not self.ordinal and not self.classification:
            return None
        return (0, 1) if self._classes is None else self._classes

    def predict(
        self, X: Any, *, conf_level: float = 0.95, keep_draws: bool = False, summarize_posterior_via: str = "mean", num_threads: int | None = None, verbose: bool = False
    ) -> Results:
        """At the rows of X: ``mean`` (the response, the probability of ``classes[1]``, or the latent mean of an ordinal model) and its credible interval
        ``lower``, ``upper``. Regression: ``y_hat``, the prediction, which is the mean unless ``summarize_posterior_via`` says otherwise; ``prediction_lower``, ``prediction_upper``, the interval of a new response, and ``sd_mean``, the posterior mean of the
        standard deviation of the noise. A quantile model has none of these three: for an interval that contains a new response with probability 0.9, fit two models,
        with ``quantile=0.05`` and ``quantile=0.95``, and take the predictions of both. Ordinal: ``class_probs`` (rows x levels) and ``class`` (the most probable level, from 0).

        :param keep_draws: also ``draws`` (rows x ``num_samples``), ``sd_draws`` (regression, the same shape) and ``class_draws`` (ordinal, rows x
            (``num_samples`` * levels), level after level).
        :param summarize_posterior_via: of a regression, what ``y_hat`` is of the posterior draws of a row: ``"mean"``, ``"median"`` or ``"mode"``, the peak of a kernel density of
            them, as in R. For a model of log(y) whose noise depends on the predictors (``response_transform="log"``, ``heteroskedastic=True``) use the median: a few extreme draws
            can make the mean far too large. ``unreliable_means``, of a model of log(y) with ``"mean"``, is the number of rows where they do, and a
            ``RuntimeWarning`` says so.
        :param verbose: warn, as R does, of columns and levels that the training data did not have."""
        r = _results(self._core.predict(*self._new.table(X, verbose), float(conf_level), bool(keep_draws), _threads(num_threads), summarize_posterior_via))
        if "unreliable_means" in r:
            _warn_of_unreliable_means(r["unreliable_means"][0], len(r["mean"]))
        return r

    def predict_class(self, X: Any, *, prob_rule_class: float = 0.5, num_threads: int | None = None, verbose: bool = False) -> NDArray[Any]:
        """The label of each row: the most probable level of an ordinal model or, for two classes, ``classes[1]`` where its probability is above
        ``prob_rule_class``."""
        if self._classes is None:
            raise ValueError("the model is a regression")
        r = _results(self._core.predict(*self._new.table(X, verbose), 0.95, False, _threads(num_threads), "mean"))
        labels: NDArray[Any] = np.array(self._classes)[(r["class"] if self.ordinal else r["mean"] > prob_rule_class).astype(int)]
        return labels

    def bart_predict_for_test_data(
        self, new_data: Any, new_y: Any, *, summarize_posterior_via: str = "mean", num_threads: int | None = None, verbose: bool = False
    ) -> dict[str, Any]:
        """R's ``bart_predict_for_test_data()`` of a quantile model: ``y_hat``, the predicted quantile at rows whose response is known; ``check_loss``, the mean check loss;
        ``PseudoR1``, 1 minus its ratio to that of the sample quantile of new_y (Koenker and Machado 1999); ``share_below``, the share of the responses at most their
        prediction, about :attr:`quantile` for a good model; and ``e``, the errors ``new_y - y_hat``. The errors of the other models are those of
        :meth:`summary_values` with new_data and new_y. ``summarize_posterior_via``: as in :meth:`predict`, of the draws of the quantile."""
        if self.quantile is None:
            raise ValueError("bart_predict_for_test_data is for quantile models here: summary_values(new_data=, new_y=) has the errors of the others")
        y = _numbers(new_y, "new_y")
        predicted = self.predict(new_data, summarize_posterior_via=summarize_posterior_via, num_threads=num_threads, verbose=verbose)["y_hat"]
        errors = _core.quantile_errors(y, predicted, self.quantile)
        return {"y_hat": predicted, **dict(zip(("check_loss", "PseudoR1", "share_below"), errors)), "e": y - predicted}

    def bart_machine_get_sd_posterior(self, new_data: Any, *, num_threads: int | None = None, verbose: bool = False) -> Floats:
        """R's ``bart_machine_get_sd_posterior()``: the posterior draws of the standard deviation of the noise of a heteroskedastic model at each row, rows x
        ``num_samples``. Their mean over the draws is R's ``sd_hat``.

        This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
        largest and median posterior mean of it over the training rows.
        """
        if not self.heteroskedastic:
            raise ValueError("This model was not built with heteroskedastic = True.")
        return _results(self._core.predict(*self._new.table(new_data, verbose), 0.95, True, _threads(num_threads), "mean"))["sd_draws"]

    def check_assumption_error_normality(self, *, plot: bool = True) -> AssumptionCheck:
        """The tests of R's ``check_assumption_error_normality()`` of a regression, as :meth:`bartmachine.BartMachine.check_assumption_error_normality`."""
        return error_normality(self.trees._core, plot)

    def plot_y_vs_yhat(self, X: Any, y: Any, *, intervals: str | None = None, conf_level: float = 0.95, in_sample: bool = True, ax: Any = None,
                       num_threads: int | None = None) -> Any:
        """The fitted against the actual values of a regression (R: ``plot_y_vs_yhat``), as :meth:`bartmachine.BartMachine.plot_y_vs_yhat`."""
        return _plots.plot_y_vs_yhat(self, X, y, intervals=intervals, conf_level=conf_level, in_sample=in_sample, num_threads=num_threads).draw(ax)

    def pd_plot(
        self, X: Any, j: int | str, values: Sequence[float] | Floats, *, conf_level: float = 0.95, plot: bool = True, ax: Any = None,
        num_threads: int | None = None, verbose: bool = False,
    ) -> PartialDependence:
        """R's ``pd_plot()`` of an ordinal model: the average probability of every level over the rows of X if ``j`` had each of the values in all of them (``averages``:
        values x ``num_samples`` x levels), the same of the latent mean (``latent``: values x ``num_samples``), whose larger values mean higher levels, and the plot of
        the probabilities, a panel per level.

        :param j: a feature of :attr:`trees` (its name or number), or the name of one of the :attr:`linear_covariates`. The other arguments are those of
            :meth:`bartmachine.BartMachine.pd_plot`."""
        if not self.ordinal:
            raise ValueError("pd_plot is for ordinal models here: R has none for the others with additions to the sampler")
        return _ordinal_pd_plot(self, X, j, values, conf_level, plot, ax, num_threads, verbose)

    def bart_machine_aft_survival(
        self,
        X: Any,
        times: Sequence[float] | Floats,
        *,
        log_scale: bool = True,
        rmst_horizon: float | None = None,
        conf_level: float = 0.95,
        keep_draws: bool = False,
        num_threads: int | None = None,
        verbose: bool = False,
    ) -> Results:
        """R's ``bart_machine_aft_survival()``: the survival curves of a censored model of a time (an accelerated failure time model) at the rows of X. The names
        are those of :meth:`bartmachine.SurvivalModel.predict`: ``times``; ``survival_mean``, ``survival_lower``, ``survival_upper`` (times x rows);
        ``median_estimate``, ``median_lower``, ``median_upper``, ``rmst_mean``, ``rmst_sd``, ``rmst_lower``, ``rmst_upper`` (per row);
        ``average_rmst_mean``, ``_sd``, ``_lower``, ``_upper``; ``rmst_horizon``; ``average_survival_mean``, ``_lower``, ``_upper`` (per time); with
        ``keep_draws`` also ``median`` and ``rmst`` (rows x ``num_samples``).

        :param times: increasing, and positive with ``log_scale``.
        :param log_scale: the response of the model is the logarithm of the time (else the time itself).
        :param rmst_horizon: the end of the restricted mean survival time; by default the last of ``times``."""
        end = math.nan if rmst_horizon is None else float(rmst_horizon)
        return _results(self._core.aft_survival(*self._new.table(X, verbose), [float(t) for t in times], bool(log_scale), end, float(conf_level),
                                                bool(keep_draws), _threads(num_threads)))

    # ---- Files

    def to_bytes(self) -> bytes:
        """The model as a file of version 3 of the engine's format, which R's ``bart_machine_load()`` and every language's package read."""
        return self._core.serialize()

    def bart_machine_save(self, path: str | os.PathLike[str]) -> None:
        """R's ``bart_machine_save()``: writes :meth:`to_bytes` to a file."""
        Path(path).write_bytes(self.to_bytes())


def _ordinal_pd_plot(model: ExtendedModel, X: Any, j: int | str, values: Sequence[float] | Floats, conf_level: float, plot: bool, ax: Any,
                     num_threads: int | None, verbose: bool) -> PartialDependence:
    names = [*model.trees.features, *model.linear_covariates]
    number, at = _column_number(j, names, "feature"), [float(v) for v in values]
    found = _results(model._core.partial_dependence(*model._new.table(X, verbose), number, at, _threads(num_threads)))
    averages = found["averages"].reshape((len(at), model.num_samples, -1), order="F")
    figure = None
    if plot:
        figure = _plots._partial_dependence(model, at, averages, names[number], conf_level)
        draw_or_warn(figure, 3, ax)
    return PartialDependence(np.array(at), averages, figure, found["latent"])


def _extended_from_bytes(data: bytes, classes: Sequence[Any] | None, order: Sequence[str] | None) -> ExtendedModel:
    return ExtendedModel(_core.ExtendedModel.deserialize(data), classes, order)


def _parts(linear_covariates: Sequence[str] | str | None, random_intercepts: str | None, names: Sequence[str]) -> dict[str, Any]:
    out: dict[str, Any] = {}
    if linear_covariates is not None:
        out["linear_covariates"] = [linear_covariates] if isinstance(linear_covariates, str) else [str(c) for c in linear_covariates]
    if random_intercepts is not None:
        out["random_intercepts"] = str(random_intercepts)
    for name in [*out.get("linear_covariates", []), *([out["random_intercepts"]] if random_intercepts is not None else [])]:
        if name not in names:
            raise ValueError(f'there is no column "{name}"')
    return out


def _completion(classes: Sequence[Any] | None, names: Sequence[str], illustrations: bool, verbose: bool) -> Callable[[_core.ExtendedModel], ExtendedModel]:
    """What makes the model of what the engine built"""
    def complete(core: _core.ExtendedModel) -> ExtendedModel:
        _illustrate(core.trees(), illustrations, verbose)
        return ExtendedModel(core, classes, names)
    return complete


def bart_machine_extended(
    X: Any,
    y: Any,
    *,
    linear_covariates: Sequence[str] | str | None = None,
    random_intercepts: str | None = None,
    censored: Sequence[bool] | NDArray[Any] | None = None,
    y_upper: Sequence[float] | Floats | None = None,
    heteroskedastic: bool = False,
    num_variance_trees: int | None = None,
    variance_prior_sd: float | None = None,
    prob_rule_class: float | None = None,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    print_tree_illustrations: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """R's ``bartMachine()`` with a linear part, random intercepts, a censored response or heteroskedastic noise. The parts can be combined, but censoring
    and heteroskedastic noise need a regression. :func:`bartmachine.bart_machine` calls it when it is given one of these options; an ordinal response is
    :func:`bart_machine_ordinal`'s. At least one part must be given, or ``response_transform="log"``, which combines with all but censoring, or
    ``quantile``, which combines with linear covariates and random intercepts, or ``nonparametric_errors=True``, which combines with linear covariates only.

    :param linear_covariates: names of numeric columns that enter linearly; the trees do not split on them.
    :param random_intercepts: the name of a factor (texts or a categorical) whose levels have random intercepts; the trees do not split on it either.
    :param censored: whether the response of each row is right censored: it is then at least y.
    :param y_upper: instead, the response of each row lies between y and this: equal where it is observed exactly, infinite where it is right censored.
    :param heteroskedastic: the standard deviation of the noise depends on the predictors, by a forest of its own.
    :param num_variance_trees: the trees of that forest (50).
    :param variance_prior_sd: how much the standard deviation s(x) of the noise may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10 (1.5). With a
        probability of about 95% s(x) is a priori within a factor of exp(variance_prior_sd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic
        models only.
    :param prob_rule_class: for two classes: the probability above which the class is predicted in the confusion matrix of the summary (0.5).
    :param verbose: print what R's ``bartMachine(verbose = TRUE)`` prints before the sampler starts.
    :param print_tree_illustrations: as for :func:`bartmachine.bart_machine`: the trees of f(x), without the other parts of the model.
    :param wait: as for :func:`bartmachine.bart_machine`: False returns a :class:`BartMachineBuild` at once.
    :param options: those of :func:`bartmachine.bart_machine`. ``cov_prior_vec`` and ``interaction_constraints`` are on all columns of X; the constraints must not
        name one that the trees do not split on."""
    refuse_in_background(wait, progress)
    problem = _Problem(X, y, classification, positive_class, options)
    extended = _parts(linear_covariates, random_intercepts, problem.names)
    if censored is not None:
        if y_upper is not None:
            raise ValueError("give censored or y_upper, not both")
        flags = np.asarray(censored)
        if flags.ndim != 1 or len(flags) != len(problem.y) or not np.isin(flags, (0, 1)).all():
            raise ValueError(f"censored must be True or False for every row of the data ({len(problem.y)})")
        extended["y_upper"] = np.where(flags.astype(bool), np.inf, problem.y).tolist()
    elif y_upper is not None:
        extended["y_upper"] = _vector("y_upper", y_upper, len(problem.y)).tolist()
    if heteroskedastic:
        extended["heteroskedastic"] = True
    if num_variance_trees is not None:
        extended["num_variance_trees"] = int(num_variance_trees)
    if variance_prior_sd is not None:
        extended["variance_prior_sd"] = float(variance_prior_sd)
    if prob_rule_class is not None:
        extended["prob_rule"] = float(prob_rule_class)
    if problem.classes is not None:
        extended["labels"] = [_label(problem.classes[1]), _label(problem.classes[0])]
    if verbose:
        table, y_values, classes, given = problem.args
        _say(_core.ExtendedModel.fit_messages(table, len(y_values), classes, given, extended, False, problem.target_level,
                                              problem.integer_response and given.get("response_transform") != "log"))
    complete = _completion(problem.classes, problem.names, print_tree_illustrations, verbose)
    if not wait:
        return BartMachineBuild(_core.ModelBuild.fit_extended(*problem.args, extended, _threads(num_threads)), complete)
    return complete(_core.ExtendedModel.fit(*problem.args, extended, _threads(num_threads), progress))


class _OrdinalProblem:
    """An ordinal response with its data and settings as the engine takes them"""

    def __init__(self, X: Any, y: Any, levels: Sequence[Any] | None, ordinal_link: str | None, linear_covariates: Sequence[str] | str | None,
                 random_intercepts: str | None, options: Mapping[str, Any]) -> None:
        ordinal_link = "probit" if ordinal_link is None else ordinal_link
        if levels is None:
            levels = ordered_levels(y)
            if levels is None:
                raise ValueError("give the levels of y from the lowest to the highest (or an ordered pandas categorical with three or more)")
        if ordinal_link not in LINKS:
            raise ValueError(f"ordinal_link must be one of {', '.join(LINKS)}")
        self.labels = labels = list(levels)
        number = {label: k for k, label in enumerate(labels)}
        if len(number) != len(labels):
            raise ValueError("two levels are the same")
        values = np.asarray(y)
        if values.ndim != 1:
            raise ValueError("y must have one dimension")
        try:
            self.codes = np.fromiter((number[v] for v in values.tolist()), dtype=np.int32, count=len(values))
        except KeyError as e:
            raise ValueError(f"{e.args[0]!r} in y is missing or not one of the levels") from None
        self.table, rows = training_table(X)
        if rows != len(self.codes):
            raise ValueError(f"the data have {rows} rows and the response {len(self.codes)} values")
        self.names = names = [c[0] for c in self.table]
        self.extended: dict[str, Any] = {**_parts(linear_covariates, random_intercepts, names), "ordinal_link": LINKS.index(ordinal_link), "labels": [_label(v) for v in labels]}
        self.options = _options(options, names)

    @property
    def args(self) -> tuple[Table, Ints, dict[str, Any], dict[str, Any]]:
        return self.table, self.codes, self.options, self.extended


def ordinal_problem(X: Any, y: Any, options: dict[str, Any], classification: bool | None, positive_class: Any) -> _OrdinalProblem | None:
    """The problem if y is ordinal: an ordered categorical, or with levels among the options, from which those of :class:`bartmachine.OrdinalOptions` that are not of
    :class:`bartmachine.Options` are taken. Else None, and an error if one of them is given."""
    own = {name: options.pop(name, None) for name in ("levels", "ordinal_link", "linear_covariates", "random_intercepts")}
    if own["levels"] is None and (ordered_levels(y) is None or classification is False or positive_class is not None):  # as bart_machine
        for name, value in own.items():
            if value is not None:
                raise TypeError(f"{name} is for an ordinal response here: an ordered pandas categorical, or any labels with levels from the lowest to the highest")
        return None
    if classification is not None or positive_class is not None:
        raise ValueError("classification and positive_class are for a response of two classes, and y is ordinal")
    return _OrdinalProblem(X, y, own["levels"], own["ordinal_link"], own["linear_covariates"], own["random_intercepts"], options)


def bart_machine_ordinal(
    X: Any,
    y: Any,
    levels: Sequence[Any] | None = None,
    *,
    ordinal_link: str = "probit",
    linear_covariates: Sequence[str] | str | None = None,
    random_intercepts: str | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    print_tree_illustrations: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """A model of an ordinal response with three or more levels (R's ``bartMachine()`` with an ordered factor). :func:`bartmachine.bart_machine` calls it when y is an
    ordered pandas categorical.

    :param levels: the labels from the lowest to the highest, each of which must occur in y; not needed for an ordered pandas categorical.
    :param ordinal_link: ``"probit"`` or ``"cloglog"``, the cumulative complementary log-log link, which takes neither of the next two.
    :param linear_covariates: as for :func:`bart_machine_extended`.
    :param random_intercepts: as for :func:`bart_machine_extended`.
    :param verbose: as for :func:`bart_machine_extended`.
    :param print_tree_illustrations: as for :func:`bart_machine_extended`.
    :param wait: as for :func:`bart_machine_extended`.
    :param options: those of :func:`bartmachine.bart_machine`."""
    refuse_in_background(wait, progress)
    problem = _OrdinalProblem(X, y, levels, ordinal_link, linear_covariates, random_intercepts, options)
    if verbose:
        _say(_core.ExtendedModel.fit_messages(problem.table, len(problem.codes), False, problem.options, problem.extended, True, "1", False))
    complete = _completion(problem.labels, problem.names, print_tree_illustrations, verbose)
    if not wait:
        return BartMachineBuild(_core.ModelBuild.fit_ordinal(*problem.args, _threads(num_threads)), complete)
    return complete(_core.ExtendedModel.fit_ordinal(*problem.args, _threads(num_threads), progress))


class BcfModel(ModelChecks):
    """A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R: ``bart_machine_bcf()``), y = mu(x, propensity) + b(x) * treatment + noise, made by
    :func:`bart_machine_bcf`, :func:`bartmachine.bart_machine_load` or :func:`bartmachine.from_bytes`. It cannot be changed, and can be pickled and copied."""

    def __init__(self, core: _core.BcfModel) -> None:
        self._core = core
        self._new = _NewData(core, core.columns, True)

    def __repr__(self) -> str:
        return f"<bartmachine.BcfModel: {self.num_trees} and {self.num_effect_trees} trees, {self.num_samples} draws>"

    def __str__(self) -> str:
        return self.summary()

    def __reduce__(self) -> tuple[Any, ...]:
        return BcfModel.from_bytes, (self.to_bytes(),)

    @classmethod
    def from_bytes(cls, data: bytes) -> BcfModel:
        """A model from :meth:`to_bytes` or a file of R's ``bart_machine_save()``; a model of another kind is refused."""
        return cls(_core.BcfModel.deserialize(data))

    @property
    def kind(self) -> str:
        """``"bcf"``"""
        return _core.kind_name(_BCF_KIND)

    @property
    def num_samples(self) -> int:
        """The number of posterior draws."""
        return self._core.num_samples

    @property
    def num_trees(self) -> int:
        """The trees of mu."""
        return self._core.num_trees

    @property
    def num_effect_trees(self) -> int:
        """The trees of the effect b."""
        return self._core.num_effect_trees

    @property
    def estimated_propensity(self) -> bool:
        """Whether the model has a model of the propensity score; else it was given the scores, and new rows need theirs."""
        return self._core.estimated_propensity

    @property
    def columns(self) -> dict[str, list[str] | None]:
        """The columns of the covariates: the levels of a factor, None for numbers."""
        return dict(self._core.columns)

    @property
    def estimates(self) -> dict[str, Any]:
        """The average effects over the units, the treated and the others, as :attr:`bartmachine.CausalModel.estimates` (R's ``bart_machine_causal(method =
        "bcf")``). A loaded model has only the draws of the first, ``summary_values()["ate_draws"]``."""
        s = self.summary_values()
        if "estimates" not in s:
            raise ValueError('a loaded model has only the draws of the average effect: summary_values()["ate_draws"]')
        e = s["estimates"]
        return {"estimand": ["ATE", "ATT", "ATC"], "estimate": e[:, 0], "sd": e[:, 1], "lower": e[:, 2], "upper": e[:, 3], "n": s["num_averaged"].astype(np.int64)}

    def tidy(self, conf_level: float | None = None) -> dict[str, Any]:
        """R's ``tidy()`` of ``bart_machine_causal(method = "bcf")``: :attr:`estimates` under the names of broom, as :meth:`bartmachine.CausalModel.tidy`.

        :param conf_level: of the intervals; by default that of the fit. A loaded model has not the draws that this needs."""
        e = self.estimates
        if conf_level is not None:
            return tidy_effects(self.summary_values(), float(conf_level))
        return {"term": e["estimand"], "estimate": e["estimate"], "std.error": e["sd"], "conf.low": e["lower"], "conf.high": e["upper"], "n": e["n"]}

    def augment(self, X: Any, treatment: Sequence[float] | Floats) -> Any:
        """R's ``augment()`` of ``bart_machine_causal(method = "bcf")``: the training data with the effects, as :meth:`bartmachine.CausalModel.augment`."""
        return augment_effects(self.fit_results(), X, treatment)

    def summary_values(self) -> Results:
        """``num_units``, ``num_treated`` and ``ate_draws``, the draws of the average effect over the training rows; not of a loaded model also
        ``averaged_ate_draws`` (without the units that ``exclude_flagged`` leaves out), ``att_draws``,
        ``atc_draws``, ``estimates`` (ATE, ATT, ATC x mean, sd, lower, upper), ``num_averaged`` and ``num_flagged``."""
        return _results(self._core.summary())

    def fit_results(self) -> Results:
        """What only fitting gives, at the training rows (empty after loading), by the names of :meth:`bartmachine.CausalModel.fit_results`: ``cate_draws``
        (rows x draws), ``cate_mean``, ``cate_sd``, ``cate_lower``, ``cate_upper``, ``mu_0``, ``mu_1``, ``sd_0``, ``sd_1``, ``sd_factual``,
        ``sd_counterfactual``, ``flagged``, ``propensity``."""
        return _results(self._core.fit_results())

    def summary(self) -> str:
        """The text that R prints, line for line. ``print(model)`` shows it."""
        return self._core.summary_text()

    def _table(self, X: Any, verbose: bool = False) -> tuple[Table, int]:
        return self._new.table(X, verbose)

    def bcf_effects(self, X: Any, *, propensity: Sequence[float] | Floats | None = None, conf_level: float = 0.95, num_threads: int | None = None,
                verbose: bool = False) -> Results:
        """The effects b(x) at the rows of X (R's ``bcf_effects()``), whose missing values are imputed if the fit imputed those of the same covariates: ``ate_draws``, the draws of their average, and as :meth:`bartmachine.CausalModel.predict`
        ``cate_draws`` (rows x draws), ``cate_mean``, ``cate_sd``, ``cate_lower``, ``cate_upper``, ``mu_0``, ``mu_1``, ``sd_0``, ``sd_1``.

        :param propensity: the propensity scores of the rows, if the model was given scores when it was fitted (and only then).
        :param verbose: warn, as R does, of columns and levels that the training data did not have."""
        table, rows = self._new.table(X, verbose)
        scores = None if propensity is None else _vector("propensity", propensity, rows)
        return _results(self._core.effects(table, rows, scores, float(conf_level), _threads(num_threads)))

    def to_bytes(self) -> bytes:
        """The model as a file of version 3 of the engine's format, which R's ``bart_machine_load()`` and every language's package read."""
        return self._core.serialize()

    def bart_machine_save(self, path: str | os.PathLike[str]) -> None:
        """R's ``bart_machine_save()``: writes :meth:`to_bytes` to a file."""
        Path(path).write_bytes(self.to_bytes())


def bart_machine_bcf(
    X: Any,
    treatment: Sequence[float] | NDArray[Any],
    y: Sequence[float] | NDArray[Any],
    *,
    propensity: Sequence[float] | Floats | None = None,
    num_effect_trees: int | None = None,
    effect_alpha: float | None = None,
    effect_beta: float | None = None,
    effect_k: float | None = None,
    overlap_rule: str | None = None,
    overlap_cut: float | None = None,
    exclude_flagged: bool | None = None,
    conf_level: float | None = None,
    impute: bool = True,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """A Bayesian causal forest (R: ``bart_machine_bcf()``): the effect of a binary treatment has a forest of its own, with a prior of shallower trees, and
    the rest a forest mu of the covariates and the propensity score.

    :param X: the covariates, as for :func:`bartmachine.bart_machine`. One of numbers called ``propensity``, as the column that the model adds, is called
        ``x_propensity`` in the trees, with a warning; new data keep the name.
    :param treatment: 0 or 1 per row (both must occur).
    :param propensity: the propensity scores of the rows; by default a probit model of the treatment estimates them.
    :param num_effect_trees: the trees of the effect (50).
    :param effect_alpha: with ``effect_beta`` and ``effect_k`` the prior of these trees (0.25, 3 and 2).
    :param effect_beta: see ``effect_alpha``.
    :param effect_k: see ``effect_alpha``.
    :param overlap_rule: which units lack overlap, for the averages: ``"sd"`` (the default) or ``"chisq"``, as for :func:`bart_machine_causal`.
    :param overlap_cut: the cut of that rule; by default 1 for sd and 0.05 for chisq.
    :param exclude_flagged: leave the units without overlap out of the averages.
    :param conf_level: of the intervals at fitting time (0.95).
    :param impute: if True, missing values of a covariate are imputed: each covariate that has some is predicted from the other covariates by a model (of 250 samples) of the rows that have
        it, a number by its posterior mean and a factor by its most probable level among the 10 most frequent. Never from the treatment or the response, which would bias the effects. These models also
        impute new data. The uncertainty of the imputed values is not part of that of the effects. If False, missing values are an error. The models are in the object, not in
        its file (nor in a pickle or a copy): a model read from it needs new data without missing values. (:func:`bartmachine.bart_machine_causal` can also let the trees use
        the missing values: ``use_missing_data=True``.)
    :param verbose: print, as R, that the propensity scores are estimated, if they are.
    :param wait: as for :func:`bart_machine_extended`.
    :param options: those of :func:`bartmachine.bart_machine`, for mu. Their defaults are R's of this model: 200 trees, 500 iterations of burn-in, 1000 samples."""
    refuse_in_background(wait, progress)
    table, rows = training_table(X)
    if overlap_rule is not None and overlap_rule not in ("sd", "chisq"):
        raise ValueError('overlap_rule must be "sd" or "chisq"')
    bcf = {"num_effect_trees": num_effect_trees, "effect_alpha": effect_alpha, "effect_beta": effect_beta, "effect_k": effect_k,
           "overlap_chisq": None if overlap_rule is None else overlap_rule == "chisq", "overlap_cut": overlap_cut, "exclude_flagged": exclude_flagged,
           "conf_level": conf_level, "impute": bool(impute), "propensity_scores": None if propensity is None else _vector("propensity", propensity, rows).tolist()}
    z, response = _vector("treatment", treatment, rows), _vector("y", y, rows)
    given, bcf = _options(options, [c[0] for c in table]), {name: value for name, value in bcf.items() if value is not None}
    if verbose:
        _say(_core.BcfModel.fit_messages(given, bcf))
    args = (table, rows, z, response, given, bcf, _threads(num_threads))
    return _fitted(BcfModel)(_core.BcfModel.fit(*args, progress)) if wait else BartMachineBuild(_core.ModelBuild.fit_bcf(*args), _fitted(BcfModel))
