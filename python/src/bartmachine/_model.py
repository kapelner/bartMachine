from __future__ import annotations

import itertools
import math
import os
import sys
import warnings
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, NamedTuple, TypedDict, Unpack

import numpy as np
from numpy.typing import NDArray

from . import _core
from . import plots as _plots
from ._checks import (HOMOSKEDASTICITY_TESTS, INDEPENDENCE_TESTS, AssumptionCheck, check_of, codes_of_groups, codes_of_tests, draw_or_warn, error_normality, glance_of,
                      summary_values_of, with_hetero_plot)
from ._data import Table, given_table, new_table, response, training_table
from ._model_checks import ModelChecks

Floats = NDArray[np.float64]
Ints = NDArray[np.int32]
#: Called now and then with the share of the work that is done. The work stops if it returns False (not None) or raises.
Progress = Callable[[float], bool | None]


class Options(TypedDict, total=False):
    """The options of a model. An option that is not given, or None, has the engine's default: see :func:`default_options`."""

    num_trees: int | None  #: trees in the sum
    num_burn_in: int | None  #: first iterations of every chain, which are dropped
    num_samples: int | None  #: posterior draws that are kept, in all chains together. 0 (the default): 1500 for binary classification with a sampled k, else 1000
    alpha: float | None  #: base of the prior probability that a node is split
    beta: float | None  #: how fast that probability falls with the depth of the node
    k: float | None  #: shrinkage of the leaf values: larger is smoother. The default is 2, and 5 with ``quantile``
    q: float | None  #: quantile of the prior of sigma^2 at which the estimate from the data is put (regression)
    nu: float | None  #: degrees of freedom of the prior of sigma^2 (regression)
    mh_prob_steps: Sequence[float] | None  #: how often the sampler tries to grow, prune and change a tree: three weights
    num_chains: int | None  #: independent chains; 0: one per thread. Set it, with seed, for the same model on every machine
    thin: int | None  #: keep every thin-th draw of a chain
    num_cuts: int | None  #: split values from a grid of so many in the range of a column; 0: those of the data
    dispersed_starts: bool | None  #: start the chains from trees drawn from the prior
    change_any_node: bool | None  #: the change step may alter any split and not only the lowest ones
    sample_k: int | bool | None  #: draw the shrinkage along with the trees, k being the start: 1 (True) always, 0 (False) never, -1 (the default) for classification only
    #: learn which predictors to split on (Linero's sparse Dirichlet prior), for many predictors of which few matter: 1 (True), 0 (False), or -1 (the default):
    #: on, but off in :func:`bart_machine_causal`, whose small average effects it shrinks
    sparse: int | bool | None
    num_warm_start: int | None  #: so many burn-in iterations build every tree anew from its root, to start from good trees
    factor_orders: int | None  #: split a factor of many levels by so many random orders of its levels; 0: an indicator per level
    use_missing_data: bool | None  #: let the trees send missing values left or right; without it they are an error
    missing_indicators: bool | None  #: with use_missing_data, also add a column that says where each column is missing
    s_sq_y: str | None  #: the estimate for the prior of sigma^2: "mse" of a linear regression ("var" if that leaves fewer than a fifth of the rows as degrees of freedom), "mse_df", its squared residuals divided by the degrees of freedom, or "var", the variance of y
    sig_sq_est: float | None  #: that estimate itself, on the scale of y
    #: ``"none"`` (the default), or ``"log"``: a regression of log(y), y > 0, whose predictions, intervals and errors of :func:`k_fold_cv` are on the scale of y. For
    #: :func:`bart_machine`, :func:`bart_machine_extended`, :func:`bart_machine_cv` and :func:`k_fold_cv`; elsewhere give log(y) as the response
    response_transform: str | None
    #: a probability strictly between 0 and 1: a regression of that quantile of y instead of its mean, e.g. 0.5 for the median (quantile BART). For :func:`bart_machine`,
    #: :func:`bart_machine_extended` and :func:`k_fold_cv`, whose errors are then the check loss. Not to be confused with ``q``
    quantile: float | None
    #: the errors of a regression are not assumed normal: their distribution, the same at every x, is a Dirichlet-process mixture of normals, estimated with the trees.
    #: For :func:`bart_machine` and :func:`bart_machine_extended`, with ``linear_covariates`` or without; see :meth:`ExtendedModel.get_error_density`
    nonparametric_errors: bool | None
    #: with nonparametric_errors, any of the parts of its prior: ``nu`` (10; above 2), ``q`` (0.95), ``mean_scale`` (10), ``max_clusters`` (a tenth of the number of
    #: rows, rounded down, at least 2), ``power`` (0.5) and ``concentration`` (sampled unless it is given). ``nu`` and ``q`` of the model itself are not used
    error_prior: Mapping[str, float] | None
    seed: int | None  #: of the random numbers; without it every fit differs
    cov_prior_vec: Sequence[float] | None  #: a weight per column of the data: how often it is proposed for a split
    interaction_constraints: Sequence[Sequence[int | str]] | None  #: groups of columns (names or numbers from 0) that may interact
    keep_leaf_y_avg: bool | None  #: the kept trees also hold the average response in every leaf (for :meth:`BartMachine.extract_raw_node_data`); changes no draw


class OrdinalOptions(Options, total=False):
    """What the functions that build many models of the data take: the options, and for an ordinal response the arguments of :func:`bart_machine_ordinal`"""

    levels: Sequence[Any] | None  #: the labels from the lowest to the highest, which make y ordinal; not needed for an ordered pandas categorical
    ordinal_link: str | None  #: ``"probit"`` (the default) or ``"cloglog"``
    linear_covariates: Sequence[str] | str | None  #: columns that enter linearly
    random_intercepts: str | None  #: the factor whose levels have random intercepts


def default_options() -> dict[str, Any]:
    """The options of a model and their defaults, as the engine has them. None: not set."""
    return _core.default_options()


def _threads(num_threads: int | None) -> int:
    if num_threads is not None:
        return int(num_threads)
    if hasattr(os, "sched_getaffinity"):
        return len(os.sched_getaffinity(0))
    return os.cpu_count() or 1


def _column_number(which: int | str, names: Sequence[str], what: str = "column") -> int:
    if isinstance(which, str):
        if which not in names:
            raise ValueError(f'there is no {what} "{which}"')
        return names.index(which)
    number = int(which)
    if not 0 <= number < len(names):
        raise ValueError(f"there is no {what} number {number}: they are 0, ..., {len(names) - 1}")
    return number


def _options(given: Mapping[str, Any], names: Sequence[str]) -> dict[str, Any]:
    known = default_options()
    for name in given:
        if name not in known:
            raise TypeError(f"there is no option {name!r}; the options are {', '.join(known)}")
    out = {name: value for name, value in given.items() if value is not None}
    for name in ("mh_prob_steps", "cov_prior_vec"):
        if name in out:
            out[name] = [float(v) for v in out[name]]
    if isinstance(out.get("sparse"), np.bool_):
        out["sparse"] = bool(out["sparse"])
    if "interaction_constraints" in out:
        out["interaction_constraints"] = [[_column_number(c, names) for c in group] for group in out["interaction_constraints"]]
    return out


def _say(text: str) -> None:
    """Prints a text of the engine, which ends its lines itself"""
    print(text, end="", flush=True)


NO_ILLUSTRATIONS = "print_tree_illustrations is not available for models of three or more classes"


def _illustrate(core: _core.BartModel, wanted: bool, verbose: bool) -> None:
    """Draws the trees of a model that was just built, for ``print_tree_illustrations=True``"""
    if wanted:
        if verbose:
            _say(_core.tree_illustrations_message(core))
        _core.print_tree_illustrations(core)


def _warn_of_new_data(core: Any, X: Any) -> None:
    """R's warning about features of new data that the training data did not have (``verbose`` of the predictions)"""
    given = given_table(X, core.columns)
    text = "" if given is None else core.new_data_warning(*given)
    if text:
        warnings.warn(text, stacklevel=4)


def _fitted(make: Callable[[Any], Any], stacklevel: int = 3) -> Callable[[Any], Any]:
    """What makes the model of one that the engine just fitted, with its warning about covariates that are called as a column that the model adds"""

    def complete(core: Any) -> Any:
        text = core.fit_warning()
        if text:
            warnings.warn(text, stacklevel=stacklevel)
        return make(core)

    return complete


def _warn_of_few_permutations(num_permutations: int, alpha: float) -> None:
    text = _core.permutations_warning(num_permutations, alpha)
    if text:
        warnings.warn(text, stacklevel=3)


def _warn_of_unreliable_means(num_unreliable: float, num_rows: int) -> None:
    """R's warning about posterior means of a model of log(y) that a few extreme draws rule, always and not only with verbose, as in R: such a mean can be wrong by many orders
    of magnitude. At the first line outside the package, which may have called it through another of its functions."""
    text = _core.unreliable_means_warning(int(num_unreliable), num_rows)
    if text:
        frame, level = sys._getframe(1), 2
        while frame.f_back is not None and str(frame.f_globals.get("__name__")).partition(".")[0] == __package__:
            frame, level = frame.f_back, level + 1
        warnings.warn(text, RuntimeWarning, stacklevel=level)


#: What the choice among classification models minimizes (R's ``loss_function``), and the searches, by the engine's numbers
LOSSES = ("brier", "log", "misclassification", "rps", "rmse", "log_density")  # which of them y allows is checked by the engine
SEARCHES = ("grid", "random", "halving", "bayesopt")


def _one_of(value: str, known: Sequence[str], name: str) -> int:
    if value not in known:
        raise ValueError(f"{name} must be one of {', '.join(known)}")
    return known.index(value)


def _folds(folds: Sequence[int] | NDArray[Any] | None, num_folds: int) -> list[int]:
    """The folds, given from 0, as the engine numbers them, from 1; none: at random"""
    if folds is None:
        return []
    fold = [int(f) for f in folds]
    if not fold:
        raise ValueError("folds is empty")
    if any(not 0 <= f < num_folds for f in fold):
        raise ValueError("fold must be 0, ..., k_folds - 1")
    return [f + 1 for f in fold]


def _folds_of(results: Mapping[str, Floats]) -> Ints:
    """The folds of the engine's results, from 0"""
    return results["folds"].astype(np.int32) - 1


class _Problem:
    """Training data and settings as the engine takes them"""

    def __init__(self, X: Any, y: Any, classification: bool | None, positive_class: Any, options: Mapping[str, Any]) -> None:
        self.table: Table
        self.table, rows = training_table(X)
        self.y, self.classes = response(y, classification, positive_class)
        if len(self.y) != rows:
            raise ValueError(f"the data have {rows} rows and the response {len(self.y)} values")
        self.names = [c[0] for c in self.table]
        self.options = _options(options, self.names)
        kind = getattr(getattr(y, "dtype", None), "kind", None) or np.asarray(y).dtype.kind
        # what the messages say of the response: the label whose probability is predicted, and whether a regression has whole numbers
        self.target_level = "1" if self.classes is None else _label(self.classes[1])
        self.integer_response = self.classes is None and kind in ("i", "u")

    def messages(self) -> str:
        """What R prints before the sampler starts (``verbose = TRUE``)"""
        return _core.fit_messages(self.table, len(self.y), self.classes is not None, self.options, self.target_level, self.integer_response)

    @property
    def args(self) -> tuple[Table, Floats, bool, dict[str, Any]]:
        return self.table, self.y, self.classes is not None, self.options


class Convergence(NamedTuple):
    """Of the draws of sigma^2 or, for classification, of the number of leaves. NaN where they cannot be computed."""

    rhat: float  #: split R-hat, which is close to 1 (below 1.01, or at least 1.05) if the chains agree
    ess_bulk: float  #: effective number of independent draws, for means
    ess_tail: float  #: the same for the ends of intervals


#: Results of the convergence diagnostics that are indexes: from 1 in the engine (as R's), from 0 here
_CONVERGENCE_INDEXES = ("row", "rows", "chains_f")


def _diagnose(core: Any, table_of: Callable[[Any], tuple[Table, int]], X: Any, num_rows: int | None, rows: Sequence[int] | None, rhat_threshold: float,
              geweke_frac1: float, geweke_frac2: float, geweke_z_threshold: float, num_threads: int | None) -> dict[str, Floats]:
    """The convergence diagnostics of a model of either kind"""
    table, n = (None, 0) if X is None else table_of(X)
    if rows is not None:
        chosen = [int(r) for r in rows]
        if X is not None and any(not 0 <= r < n for r in chosen):
            raise ValueError(f"the rows must be between 0 and {n - 1}, the last row of the training data")
        chosen = [r + 1 for r in chosen]  # the engine numbers them from 1
        count = len(chosen)
    else:
        chosen = []
        count = (0 if X is None else 50) if num_rows is None else int(num_rows)
    if (count > 0 or chosen) and X is None:
        raise ValueError("checking f(x) needs the training data X (or num_rows=0)")
    out = core.convergence_diagnostics(table, n, count, chosen, float(rhat_threshold), float(geweke_frac1), float(geweke_frac2),
                                       float(geweke_z_threshold), _threads(num_threads))
    return _shift_indexes(dict(out), -1)


def _shift_indexes(results: Mapping[str, Floats], by: int) -> dict[str, Floats]:
    """The results with their indexes moved by ``by`` (NaN stays NaN)"""
    return {name: values + by if name in _CONVERGENCE_INDEXES else values for name, values in results.items()}


@dataclass(frozen=True)
class ConvergenceDiagnostics:
    """R's ``bart_machine_convergence_diagnostics()``: R-hat (rank-normalised split), bulk and tail ESS and Geweke z-scores of sigma^2
    (regression), k (if sampled), the number of leaves and f(x) at rows of the training data, with the flags. ``print()`` shows R's text.

    :attr:`results` has an entry per result under R's names: per quantity (sigma^2, k, number of leaves, then the rows) ``quantity`` (0 sigma^2,
    1 k, 2 number of leaves, 3 f(x), 5 tau^2 of random intercepts), ``row`` (the row number from 0; NaN but for f(x)), ``rhat``, ``ess_bulk``, ``ess_tail``, ``flag``,
    ``geweke_z_max``, ``geweke_flag``, ``geweke_z`` (quantities x chains); and ``max_rhat``, ``converged``, ``num_chains``, ``draws_per_chain``,
    ``thin``, ``draws_per_chain_f``, ``chains_f`` (the chains used for f(x), from 0), ``rows`` (from 0), ``rhat_threshold``, ``geweke_frac``,
    ``geweke_z_threshold``, ``dispersed_starts``, ``classification``. NaN is R's NA. The printed text numbers the rows from 1, as R's does.
    Of an :class:`ExtendedModel` also ``log_response``: 1 where f(x) is on the scale of log(y).

    Of a :class:`MulticlassModel`, the quantities are the number of leaves of every forest (2) and the probability of every class at the rows (4; all
    rows of the first class first), and there is one more result: ``class``, the number (from 0, in ``classes``) of the class of each quantity."""

    results: dict[str, Floats]
    model: Any = field(default=None, repr=False)  #: the :class:`MulticlassModel` they are of; None for the other models

    def text(self, max_rows_shown: int = 10) -> str:
        """R's ``print()`` of the diagnostics, line for line (its row numbers are from 1, as R's); ``max_rows_shown``: rows of f(x) named among
        those flagged."""
        text = _core.convergence_text if self.model is None else self.model._core.convergence_text
        out: str = text(list(_shift_indexes(self.results, 1).items()), int(max_rows_shown))
        return out

    def __str__(self) -> str:
        return self.text()

    def __getitem__(self, name: str) -> Floats:
        return self.results[name]


class BartMachine(ModelChecks):
    """A fitted model, made by :func:`bart_machine`, :func:`bart_machine_load` or :func:`from_bytes`.

    It cannot be changed and can be used by several threads at once. New data, ``X`` in the methods, are a DataFrame or a dict with the columns of
    the training data by name, in any order, or a matrix with the same columns in the same order. Models can be pickled and copied."""

    def __init__(self, core: _core.BartModel, classes: Sequence[Any] | None = None) -> None:
        if classes is not None:
            if not core.classification:
                raise ValueError("a regression has no classes")
            if len(classes) != 2 or classes[0] == classes[1]:
                raise ValueError("classes must be two different labels")
            core.set_labels([_label(classes[1]), _label(classes[0])])  # an error if the file has others
        elif core.labels:
            classes = (core.labels[1], core.labels[0])
        self._core = core
        self._classes: tuple[Any, Any] | None = None if classes is None else (classes[0], classes[1])

    def __repr__(self) -> str:
        kind = "classification" if self.classification else "regression"
        return f"<bartmachine.BartMachine: {kind}, {self.num_trees} trees, {self.num_samples} draws, {len(self.features)} features>"

    def __str__(self) -> str:
        return self.summary()

    def _held_out(self, new_data: Any, new_y: Any, prob_rule_class: float, num_threads: int | None) -> list[tuple[str, Floats]] | None:
        if not _both_given(new_data, new_y):
            return None
        y = _codes_of_two_classes(new_y, self._classes) if self.classification else _numbers(new_y, "new_y")
        return self._core.held_out_errors(*self._table(new_data), y, float(prob_rule_class), _threads(num_threads))

    def summary(self, labels: Sequence[Any] | None = None, prob_rule_class: float = 0.5, *, new_data: Any = None, new_y: Any = None,
                num_threads: int | None = None) -> str:
        """R's ``summary()`` (and ``print()``) of the model, line for line: the settings, the size of the training data, the time it took, sigma^2
        before and after, the largest split R-hat of f(x) at 50 training rows, and the in-sample errors with the tests of the residuals or, for classification, the confusion matrix.
        ``print(model)`` shows it. A loaded model has no in-sample information, as in R.

        :param labels: for classification, the names of the class whose probability is predicted and of the other (R's levels coded 1 and 0); by
            default :attr:`classes` (second, then first), or "1" and "0" if the model has none.
        :param prob_rule_class: the class is predicted where its probability is above this, for the confusion matrix.
        :param new_data: test data, rows that the model was not fitted to (this is not checked), for the held-out errors, as in R: the RMSE and the coverage of
            the 95% prediction intervals or, for classification, the share misclassified and the Brier score.
        :param new_y: their responses, as for :meth:`bart_predict_for_test_data`."""
        held_out = self._held_out(new_data, new_y, prob_rule_class, num_threads)
        if labels is None:
            names = [] if self._classes is None or not self.classification else [_label(self._classes[1]), _label(self._classes[0])]
        else:
            names = [_label(v) for v in labels]
            if len(names) != 2:
                raise ValueError("labels must be the names of the two classes: that whose probability is predicted, then the other")
        text = self._core.summary(names, float(prob_rule_class))
        return text if held_out is None else _core.summary_with_held_out(text, held_out)

    def summary_values(self, prob_rule_class: float = 0.5, *, new_data: Any = None, new_y: Any = None, num_threads: int | None = None) -> dict[str, Any]:
        """The numbers of :meth:`summary`, unrounded, by R's names (the list that R's ``summary()`` returns): ``version``, ``pred_type``, ``rhat_of`` (what
        ``rhat`` is of: ``"f(x)"``, the largest over 50 training rows; ``rhat`` is NaN for a loaded model), ``n``, ``p`` (the features), ``num_trees``, ``num_burn_in``, ``num_samples``, ``num_chains``, ``num_cores``,
        ``thin``, ``time_to_build`` (seconds), ``use_missing_data``, ``rhat``, ``sampling_error`` (that of the mean prediction, as a share of the variance of the response;
        NaN with one chain, a censored response or a loaded model) and, if it was sampled, ``k`` (posterior mean and 95% interval); regression:
        ``sig_sq_est``, ``sigsq_mean``
        (of a heteroskedastic model NaN, and then ``noise_sd_min``, ``noise_sd_median``, ``noise_sd_max``: the
        smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows),
        ``L1_err``, ``L2_err``, ``rmse``, ``PseudoRsq``, ``normality_p_val``, ``zero_mean_p_val``; classification:
        ``confusion_matrix`` (3 x 3: the actual classes in rows, the class whose probability is predicted first, the shares of errors in the margins) and
        ``misclassification_error``. What a loaded model does not know is NaN or not there, as in R.

        With ``new_data`` and ``new_y`` also ``held_out_n`` and ``held_out_rmse``, ``held_out_coverage`` or, for classification,
        ``held_out_misclassification_error``, ``held_out_brier_score``.

        The parameters are those of :meth:`summary`."""
        pairs = self._core.summary_values(float(prob_rule_class)) + (self._held_out(new_data, new_y, prob_rule_class, num_threads) or [])
        return summary_values_of(pairs, _core.engine_version, "classification" if self.classification else "regression", "f(x)")

    def tidy(self, type: str = "splits") -> dict[str, list[Any]]:
        """R's ``tidy()``: a row per feature, the most used first, as the columns ``term``, ``inclusion_proportion`` and ``count``, e.g. for
        ``pandas.DataFrame(model.tidy())``.

        :param type: ``"splits"``, or ``"trees"`` to count the trees that use the feature."""
        trees = bool(_one_of(type, ("splits", "trees"), "type"))
        features, shares = self.features, self._core.inclusion_shares(trees)
        counts = self._core.inclusion_counts(trees).sum(axis=0).tolist()
        order = sorted(range(len(features)), key=lambda j: -shares[j])  # stable: ties in the order of the features
        return {"term": [features[j] for j in order], "inclusion_proportion": [shares[j] for j in order], "count": [counts[j] for j in order]}

    def glance(self) -> dict[str, Any]:
        """R's ``glance()``, one row about the model: ``pred_type``, ``nobs``, ``num_predictors``, ``num_trees``, ``num_samples``, ``num_chains``, ``rhat`` and
        ``sigma``, ``rmse``, ``r.squared`` (regression) or ``misclassification_error``. NaN: a loaded model does not know it."""
        return glance_of(self.summary_values())

    # ---- The assumptions about the noise

    def check_assumption_homoskedasticity(
        self, X: Any, *, tests: Sequence[str] | str | None = None, residuals: str = "in_sample", k_folds: int = 5, num_permutations: int = 50,
        num_trees: int = 20, seed: int | None = None, hetero_plot: str = "yhats", plot: bool = True, num_threads: int | None = None,
        progress: Progress | None = None,
    ) -> AssumptionCheck:
        """R's ``check_assumption_homoskedasticity()``: tests of whether the noise of a regression has the same variance everywhere, as the model assumes. Small
        p-values say that it has not; :func:`bart_machine` with ``heteroskedastic=True`` then models the variance. For a model that was fitted, not loaded.

        :param X: the training data.
        :param tests: of ``"breusch_pagan"`` (the squared residuals on the predictors, by least squares), ``"white"`` (on the fitted values and their squares) and
            ``"bart"`` (a BART model of them, compared with those of permutations); by default all.
        :param residuals: ``"in_sample"``, or ``"out_of_fold"`` for those of models of ``k_folds`` folds, which reject too often.
        :param num_permutations: of the test ``"bart"``, whose models have ``num_trees`` trees.
        :param seed: of the folds and of the test ``"bart"``.
        :param hetero_plot: draw the residuals that were tested against the fitted values that they are of (``"yhats"``) or against the response (``"ys"``).
        :param plot: draw them with matplotlib (without it there is a warning and no drawing); the result has the plot as ``figure``."""
        folds = int(k_folds) if _one_of(residuals, ("in_sample", "out_of_fold"), "residuals") else 0
        if folds < 2 and residuals == "out_of_fold":
            raise ValueError("k_folds must be at least 2")
        against = _one_of(hetero_plot, ("yhats", "ys"), "hetero_plot")
        check = check_of(self._core.check_homoskedasticity(*self._table(X), codes_of_tests(tests, HOMOSKEDASTICITY_TESTS), folds, int(num_permutations),
                                                           int(num_trees), seed, _threads(num_threads), progress))
        return with_hetero_plot(check, against) if plot else check

    def check_assumption_independence(
        self, *, order: Any = None, groups: Any = None, coordinates: Any = None, tests: Sequence[str] | str | None = None, max_lag: int | None = None,
        k_neighbors: int = 8, num_permutations: int = 199, bart_permutations: int = 39, num_trees: int = 20, seed: int | None = None,
        num_threads: int | None = None, progress: Progress | None = None,
    ) -> AssumptionCheck:
        """R's ``check_assumption_independence()``: tests of whether the noise of the rows of a regression is independent, along the structures that are given (at
        least one). Small p-values say that it is not. For a model that was fitted, not loaded.

        :param order: a number per row of the training data, by which they are sorted, such as the time: the tests ``"ljung_box"``, ``"durbin_watson"``, ``"bart_order"``.
        :param groups: the group of each row, such as the person or the site: ``"groups"`` (the intraclass correlation) and ``"bart_groups"``.
        :param coordinates: rows x dimensions, such as the place: ``"morans_i"`` and ``"bart_coordinates"``.
        :param tests: some of these; by default every one that the structures allow.
        :param max_lag: of the Ljung-Box test; by default the smaller of 10 and a fifth of the number of rows.
        :param k_neighbors: the nearest neighbours of a row, for Moran's I.
        :param num_permutations: of the Durbin-Watson, the group and Moran's I tests.
        :param bart_permutations: the permuted fits of each ``"bart_..."`` test, whose models have ``num_trees`` trees.
        :param seed: of the permutations and the BART models."""
        if max_lag is not None and int(max_lag) < 1:
            raise ValueError("max_lag must be at least 1")
        at = np.empty((0, 0)) if coordinates is None else np.asarray(coordinates, dtype=np.float64)
        if at.ndim == 1:
            at = at[:, None]
        rows = {name: len(given) for name, given in (("order", order), ("groups", groups), ("coordinates", None if coordinates is None else at)) if given is not None}
        for name, count in rows.items():
            if count != self.num_rows and self.num_rows > 0:
                raise ValueError(f"{name} must have a value for each of the {self.num_rows} training rows; it has {count}")
        pairs = self._core.check_independence(
            [] if order is None else np.asarray(order, dtype=np.float64).tolist(), [] if groups is None else codes_of_groups(groups), at.ravel(order="F").tolist(),
            at.shape[1], codes_of_tests(tests, INDEPENDENCE_TESTS), 0 if max_lag is None else int(max_lag), int(k_neighbors), int(num_permutations),
            int(bart_permutations), int(num_trees), seed, _threads(num_threads), progress)
        return check_of(pairs, structures=True)

    def check_assumption_error_normality(self, *, plot: bool = True) -> AssumptionCheck:
        """The tests of R's ``check_assumption_error_normality()``: Shapiro and Wilk's of normal noise (``"shapiro_wilk"``) and the t-test of a mean of zero
        (``"t_test_mean_zero"``), of the in-sample residuals of a regression that was fitted, not loaded.

        :param plot: draw the normal QQ plot of the residuals with matplotlib (without it there is a warning and no drawing); the result has it as ``figure``."""
        return error_normality(self._core, plot)

    def __reduce__(self) -> tuple[Any, ...]:
        return from_bytes, (self.to_bytes(), self._classes)

    # ---- What is in it

    @property
    def classification(self) -> bool:
        return self._core.classification

    @property
    def classes(self) -> tuple[Any, Any] | None:
        """The labels of the two classes; :meth:`predict` gives the probability of the second. Of a loaded model they are the strings that its file
        holds, unless it was loaded with ``classes``. None for a regression, and for a model from a file without labels (see :func:`from_bytes`)."""
        return self._classes

    @property
    def num_trees(self) -> int:
        return self._core.num_trees

    @property
    def num_rows(self) -> int:
        """The rows of the training data; 0 for a loaded model, which does not know them (as in R)."""
        return int(self._core.num_rows)

    @property
    def num_samples(self) -> int:
        """The number of posterior draws."""
        return self._core.num_samples

    @property
    def columns(self) -> dict[str, list[str] | None]:
        """The columns of the training data: the levels of a factor, None for numbers."""
        return dict(self._core.columns)

    @property
    def features(self) -> list[str]:
        """What the trees split on: the numeric columns, an indicator ``<column>_<level>`` per level of each factor and, with
        ``missing_indicators``, ``M_<feature>`` for those with missing values."""
        return self._core.features

    def get_sigsqs(self) -> Floats:
        """R's ``get_sigsqs()``: the draws of sigma^2, the variance of the errors (regression; empty for classification)."""
        return self._core.sigsqs

    def get_var_counts_over_chain(self, type: str = "splits") -> Ints:
        """R's ``get_var_counts_over_chain()``: the number of splits on each feature in each draw, ``num_samples`` x features.

        :param type: ``"splits"``, or ``"trees"`` for the number of trees that split on the feature."""
        return self._core.inclusion_counts(bool(_one_of(type, ("splits", "trees"), "type")))

    def get_var_props_over_chain(self, type: str = "splits") -> dict[str, float]:
        """R's ``get_var_props_over_chain()``: the share of all splits that are on each feature, a measure of its importance.

        :param type: ``"splits"``, or ``"trees"`` for the share in the counts of the trees that use the features."""
        return dict(zip(self.features, self._core.inclusion_shares(bool(_one_of(type, ("splits", "trees"), "type")))))

    def split_probabilities(self) -> dict[str, float]:
        """The posterior means of the probabilities with which the sparse prior proposes each feature for a split (R's ``fit$split_probs``). An
        error for a model without that prior (``sparse=False``), and for one that was loaded, which does not keep them."""
        return dict(zip(self.features, self._core.split_probabilities().tolist()))

    def split_concentrations(self) -> Floats:
        """The draws of the concentration of the Dirichlet distribution of :meth:`split_probabilities` after every iteration of every chain, the
        burn-in included: (``num_iterations`` + 1) x chains, the first row being the start (R's ``fit$split_concentrations``). Errors as there."""
        return self._core.split_concentrations()

    def interaction_counts(self) -> Ints:
        """How many trees split on one feature below a split on the other: features x features, upper triangle."""
        return self._core.interaction_counts()

    def convergence(self) -> Convergence:
        """Whether the chains agree and how many independent draws they are worth."""
        return Convergence(*self._core.convergence())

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
        """R's ``bart_machine_convergence_diagnostics()``, with R's defaults; ``print()`` of the result is R's text.

        R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically
        1.3 to 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits
        from bad ones. Worry if the predictions, or their error out of sample, change from seed to seed; then
        use more chains or draws.

        :param X: the training data, needed to check f(x) at its rows (a model does not keep them); without it f(x) is not checked.
        :param num_rows: so many evenly spaced rows of X to check (R's default 50, and 0 without X).
        :param rows: the row numbers to check instead, from 0 (as in the results; the printed text numbers them from 1, as R's)."""
        return ConvergenceDiagnostics(_diagnose(self._core, self._table, X, num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold,
                                                num_threads))

    def leaves(self, X: Any) -> Ints:
        """The leaf that every row reaches in every tree, by its position in the tree (the ``node`` of :meth:`extract_raw_node_data`, from 0 at the root):
        rows x ``num_samples`` x ``num_trees``."""
        return self._core.leaves(*self._table(X))

    def node_prediction_training_data_indices(self, X_train: Any, X_new: Any = None) -> NDArray[np.bool_]:
        """R's ``node_prediction_training_data_indices()``: True where a row of X_new (by default the training data) and a training row reach
        the same leaf of a tree, new rows x ``num_samples`` x ``num_trees`` x training rows. X_train must be the data the model was fitted to,
        which a model does not keep."""
        training, n = self._table(X_train)
        other, m = (None, 0) if X_new is None else self._table(X_new)
        return self._core.same_leaf(training, n, other, m).view(np.bool_)

    def get_projection_weights(
        self, X_train: Any, X_new: Any = None, *, regression_kludge: bool = False, y_train: Any = None, num_threads: int | None = None
    ) -> Floats:
        """R's ``get_projection_weights()``: the weight of every training row in the prediction at every row of X_new (by default the training
        data), new rows x training rows. X_train must be the data the model was fitted to.

        :param regression_kludge: as in R, times the slope of the least-squares line of the predictions at X_new on the averages of the training
            responses with these weights (regression only).
        :param y_train: the response the model was fitted to, which ``regression_kludge`` needs."""
        if regression_kludge and y_train is None:
            raise ValueError("regression_kludge needs y_train, the response the model was fitted to")
        y = np.ascontiguousarray(_numbers(y_train, "y_train")) if regression_kludge else None
        training, n = self._table(X_train)
        other, m = (None, 0) if X_new is None else self._table(X_new)
        return self._core.projection_weights(training, n, other, m, _threads(num_threads), y)

    def extract_raw_node_data(self, g: int = 0, X_train: Any = None) -> dict[str, Floats]:
        """R's ``extract_raw_node_data()`` of posterior sample ``g`` (from 0; R's is from 1): a row per node, the trees in order and the nodes of a tree
        root first, as columns ``tree`` (from 0), ``node`` (the position in the tree, from 0 at the root), ``depth`` (0 at the root),
        ``is_leaf``, ``left`` (the node of the left daughter, NaN for a leaf; the right is the next), ``split_feature`` (from 0, in
        :attr:`features`; NaN for a leaf), ``split_value``, ``missing_right``, ``leaf_value``, ``num_records``, ``y_avg``, ``posterior_mean``,
        ``posterior_variance`` (NaN where not defined). With X_train, the data the model was fitted to, the numbers of records and the posterior
        moments of the leaves (the mean needs ``keep_leaf_y_avg``)."""
        training, n = (None, 0) if X_train is None else self._table(X_train)
        return self._core.node_table(training, n, int(g))

    def tree_depths(self) -> Ints:
        """The depth of the deepest leaf of every tree: ``num_samples`` x ``num_trees``."""
        return self._core.tree_shapes()[0]

    def tree_num_nodes(self) -> Ints:
        """The number of nodes of every tree: ``num_samples`` x ``num_trees``."""
        return self._core.tree_shapes()[1]

    @property
    def num_iterations(self) -> int:
        """The iterations of each chain, the burn-in included, if the model has the record of its sampler; 0 for a model that was loaded."""
        return self._core.num_iterations

    @property
    def num_chains(self) -> int:
        return self._core.num_chains

    @property
    def num_burn_in(self) -> int:
        return self._core.num_burn_in

    @property
    def thin(self) -> int:
        return self._core.thin

    def sigsq_record(self) -> Floats:
        """sigma^2 after every iteration of every chain, the burn-in included: (``num_iterations`` + 1) x chains, the first row being the start.
        Empty for a classification and for a model that was loaded."""
        return self._core.sigsq_record()

    def acceptance_record(self) -> Floats:
        """The share of the trees whose proposal was accepted, by iteration and chain, as :meth:`sigsq_record`."""
        return self._core.acceptance_record()

    # ---- Plots with matplotlib; :mod:`bartmachine.plots` has the same figures without it

    def plot_convergence_diagnostics(self, plots: Sequence[str] = ("sigsqs", "mh_acceptance", "num_nodes", "tree_depths")) -> Any:
        """Draws :func:`bartmachine.plots.plot_convergence_diagnostics` and returns the matplotlib figure."""
        return _plots.plot_convergence_diagnostics(self, plots).draw()

    def plot_y_vs_yhat(
        self, X: Any, y: Any, *, intervals: str | None = None, conf_level: float = 0.95, in_sample: bool = True, ax: Any = None,
        num_threads: int | None = None,
    ) -> Any:
        """Draws :func:`bartmachine.plots.plot_y_vs_yhat` and returns the matplotlib figure."""
        return _plots.plot_y_vs_yhat(self, X, y, intervals=intervals, conf_level=conf_level, in_sample=in_sample, num_threads=num_threads).draw(ax)

    def plot_sigsqs_histogram(self, *, conf_level: float = 0.95, sigma: bool = False, ax: Any = None) -> Any:
        """Draws :func:`bartmachine.plots.sigsqs_histogram` and returns the matplotlib figure."""
        return _plots.sigsqs_histogram(self, conf_level=conf_level, sigma=sigma).draw(ax)

    def pd_plot(
        self, X: Any, j: int | str, values: Sequence[float] | Floats, *, conf_level: float = 0.95, plot: bool = True, ax: Any = None,
        num_threads: int | None = None, verbose: bool = False,
    ) -> PartialDependence:
        """R's ``pd_plot()``: the average prediction over the rows of X if the feature ``j`` had each of the values in all of them, and its plot with a credible
        interval. For classification on the probit scale.

        :param j: the feature, a name or number (from 0) of :attr:`features`.
        :param values: R takes the quantiles :data:`bartmachine.plots.PD_QUANTILES` of the feature: ``np.unique(np.quantile(x, bartmachine.plots.PD_QUANTILES))``.
        :param conf_level: of the interval in the plot.
        :param plot: draw it with matplotlib (without it there is a warning and no drawing); the result has the plot as ``figure``.
        :param ax: an Axes to draw into; by default a new figure is made."""
        return _pd_plot(self, X, j, values, conf_level, plot, ax, num_threads, verbose)

    # ---- Predictions

    def _table(self, X: Any, verbose: bool = False) -> tuple[Table, int]:
        table = new_table(X, self._core.columns)
        if verbose:
            _warn_of_new_data(self._core, X)
        return table

    def _labels_of_checks(self) -> Sequence[Any] | None:
        if not self.classification:
            return None
        return (0, 1) if self._classes is None else self._classes

    def predict(self, X: Any, *, summarize_posterior_via: str = "mean", num_threads: int | None = None, verbose: bool = False) -> Floats:
        """The posterior mean at each row: of the response or, for classification, of the probability of ``classes[1]``.

        :param summarize_posterior_via: of a regression, what is given of the posterior draws of each row: ``"mean"``, ``"median"`` or ``"mode"``, the peak of a kernel density
            of them, as in R. The three are close for these models; they can differ much for one of log(y) (:meth:`ExtendedModel.predict`).
        :param verbose: here and in the other predictions, warn as R does of columns, and levels of factors, that the training data did not have.
            They are ignored in any case."""
        return self._core.predict(*self._table(X, verbose), _threads(num_threads), summarize_posterior_via)

    def predict_class(self, X: Any, *, prob_rule_class: float = 0.5, num_threads: int | None = None, verbose: bool = False) -> NDArray[Any]:
        """The label of each row: ``classes[1]`` where its probability is above ``prob_rule_class``."""
        if not self.classification:
            raise ValueError("the model is a regression")
        if self._classes is None:
            raise ValueError("the file of the model has no labels of its classes: give them to bart_machine_load() or from_bytes()")
        probabilities = self._core.predict(*self._table(X, verbose), _threads(num_threads), "mean")
        labels: NDArray[Any] = np.array(self._classes)[(probabilities > prob_rule_class).astype(int)]
        return labels

    def bart_machine_get_posterior(self, X: Any, *, num_threads: int | None = None, verbose: bool = False) -> Floats:
        """R's ``bart_machine_get_posterior()``: every posterior draw of f, or of the probability: rows x ``num_samples``."""
        return self._core.posterior(*self._table(X, verbose), _threads(num_threads))

    def calc_credible_intervals(self, X: Any, *, conf_level: float = 0.95, num_threads: int | None = None, verbose: bool = False) -> Floats:
        """R's ``calc_credible_intervals()``: the ends of central intervals for f, or for the probability: rows x 2."""
        return self._core.credible_intervals(*self._table(X, verbose), conf_level, _threads(num_threads))

    def calc_prediction_intervals(
        self, X: Any, *, conf_level: float = 0.95, num_draws_per_row: int = 0, num_threads: int | None = None, verbose: bool = False
    ) -> Floats:
        """R's ``calc_prediction_intervals()``: the ends of central intervals for a new response at each row, rows x 2 (regression). They are the exact
        quantiles of the posterior predictive distribution or, with ``num_draws_per_row``, those of so many simulated responses."""
        return self._core.prediction_intervals(*self._table(X, verbose), conf_level, num_draws_per_row, _threads(num_threads))

    def bart_predict_for_test_data(
        self, new_data: Any, new_y: Any, *, prob_rule_class: float = 0.5, summarize_posterior_via: str = "mean", num_threads: int | None = None,
        verbose: bool = False
    ) -> dict[str, Any]:
        """R's ``bart_predict_for_test_data()``: the predictions for data whose response is known, and their errors. Regression: ``y_hat``, what
        :func:`regression_errors` gives and ``e``, the errors ``new_y - y_hat``. Classification: ``y_hat`` (the labels predicted), ``p_hat`` (the probabilities of ``classes[1]``) and what
        :func:`classification_errors` gives.

        :param new_y: the responses; for classification the labels of :attr:`classes`, or 1 and 0 if the model has none (1 is the class
            whose probability is predicted).
        :param prob_rule_class: as in :meth:`predict_class`.
        :param summarize_posterior_via: as in :meth:`predict`; the errors are those of these predictions."""
        predicted = self.predict(new_data, summarize_posterior_via=summarize_posterior_via, num_threads=num_threads, verbose=verbose)
        if not self.classification:
            return {"y_hat": predicted, **regression_errors(new_y, predicted), "e": _numbers(new_y, "new_y") - predicted}
        classes = (0, 1) if self._classes is None else self._classes
        errors = classification_errors(_codes_of_two_classes(new_y, self._classes), predicted, prob_rule_class)
        return {"y_hat": np.array(classes)[(predicted > prob_rule_class).astype(int)], "p_hat": predicted, **errors}

    # ---- Files

    def to_bytes(self, version: int | None = None) -> bytes:
        """The model in the engine's format, which its versions for all languages read. It has the labels of the classes, as text, but not the
        training data.

        :param version: of the format. By default that which holds all of the model: 3 for a classification with labels, else 2. 2 has compact trees, and
            1 is the layout of bartMachine 2.2, for programs that read only that; neither holds labels. Every version of this package reads all of them."""
        return self._core.serialize(0 if version is None else int(version))

    def bart_machine_save(self, path: str | os.PathLike[str], version: int | None = None) -> None:
        """R's ``bart_machine_save()``: writes :meth:`to_bytes` (of that version) to a file, which :func:`bart_machine_load` reads. Labels that are not strings come
        back as strings, ``1`` as ``"1"``; pickle keeps them as they are."""
        Path(path).write_bytes(self.to_bytes(version))


@dataclass(frozen=True)
class PartialDependence:
    """What ``pd_plot`` of a model gives."""

    values: Floats  #: the values of the feature
    #: the average predictions: values x ``num_samples`` and, of a model of three or more classes, x classes; quantiles over the draws give an interval
    averages: Floats = field(repr=False)
    figure: _plots.Figure | None = field(default=None, repr=False)  #: the plot, unless ``plot=False``; of three or more classes a panel each
    latent: Floats | None = field(default=None, repr=False)  #: of an ordinal model: the average latent mean, values x ``num_samples``


def _pd_plot(model: Any, X: Any, j: int | str, values: Sequence[float] | Floats, conf_level: float, plot: bool, ax: Any, num_threads: int | None,
             verbose: bool) -> PartialDependence:
    number = _column_number(j, model.features, "feature")
    at = [float(v) for v in values]
    averages = model._core.partial_dependence(*model._table(X, verbose), number, at, _threads(num_threads))
    figure = None
    if plot:
        figure = _plots._partial_dependence(model, at, averages, model.features[number], conf_level)
        draw_or_warn(figure, 3, ax)
    return PartialDependence(np.array(at), averages, figure)


def _both_given(new_data: Any, new_y: Any) -> bool:
    if (new_data is None) != (new_y is None):
        raise ValueError("The held-out error needs both new_data and new_y.")
    return new_data is not None


def _codes_of_two_classes(new_y: Any, given: Sequence[Any] | None) -> Floats:
    """1.0 where the label is that whose probability is predicted; given: None for a model loaded without its labels, which are then 0 and 1"""
    classes = (0, 1) if given is None else given
    actual = np.asarray(new_y).ravel().tolist()
    _known_labels(actual, classes)
    return np.array([label == classes[1] or _label(label) == _label(classes[1]) for label in actual], dtype=np.float64)


def _known_labels(given: Sequence[Any], classes: Sequence[Any]) -> None:
    unknown = [_label(v) for v in dict.fromkeys(given) if v not in classes and _label(v) not in [_label(c) for c in classes]]
    if unknown:
        raise ValueError(f"new_y has levels the model was not trained on: {', '.join(unknown)}. Drop those rows.")


def _label(value: Any) -> str:
    """A class as R prints its level: 1 and not 1.0"""
    if isinstance(value, (float, np.floating)) and float(value).is_integer():
        return str(int(value))
    return str(value)


def from_bytes(data: bytes, classes: Sequence[Any] | None = None) -> Any:
    """A model from the bytes of a model file, of any kind: a :class:`BartMachine` for a regression or classification, a :class:`MulticlassModel` for three or more classes, else the class of its kind (:class:`CausalModel`, :class:`SurvivalModel`,
    :class:`RecurrentModel`, :class:`HurdleModel`, :class:`CountModel`, :class:`ExtendedModel`, :class:`BcfModel`).
    classes: the two labels of a classification whose file has none (of bartMachine 2.2, or saved with ``version`` 1 or 2), the one whose probability is predicted
    last. For a file with labels they are not needed, and must be the same in the same order, else it is an error; the model then has them with
    their types, such as numbers."""
    from ._extended import BcfModel, ExtendedModel, is_bcf_kind, is_extended_kind
    from ._multiclass import MulticlassModel, is_multiclass_kind
    from ._wrappers import _wrapper_from_bytes, is_wrapper_kind

    if is_multiclass_kind(data):
        if classes is not None:
            raise ValueError("a multiclass model holds the labels of its classes")
        return MulticlassModel.from_bytes(data)
    for is_kind, make in ((is_wrapper_kind, _wrapper_from_bytes), (is_extended_kind, ExtendedModel.from_bytes), (is_bcf_kind, BcfModel.from_bytes)):
        if is_kind(data):
            if classes is not None:
                raise ValueError("only a classification has classes")
            return make(data)
    return BartMachine(_core.BartModel.deserialize(data), classes)


def bart_machine_load(path: str | os.PathLike[str], classes: Sequence[Any] | None = None) -> Any:
    """A model from a file that ``bart_machine_save`` of any kind of model, this engine in another language or
    R's ``bart_machine_save()`` wrote, of any kind, as :func:`from_bytes`. classes: as in :func:`from_bytes`."""
    return from_bytes(Path(path).read_bytes(), classes)


def bart_machine(
    X: Any,
    y: Any,
    *,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    print_tree_illustrations: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """Fits a BART model: a :class:`BartMachine` or, if y has more than two classes, a :class:`MulticlassModel` (as :func:`bart_machine_multiclass`, whose
    options it then takes too).

    As R's ``bartMachine()``, it also makes the models whose sampler does more than the trees, of class :class:`ExtendedModel`: of an ordered pandas categorical
    with three or more categories (:func:`bart_machine_ordinal`), and with ``linear_covariates``, ``random_intercepts``, ``censored`` or ``y_upper``, or
    ``heteroskedastic`` (:func:`bart_machine_extended`), whose options it then takes too, models of log(y) with ``response_transform="log"``, of a quantile of y
    with ``quantile``, and those with ``nonparametric_errors=True``.

    :param X: the predictors: a numeric matrix, whose columns are then called x1, x2, ..., a pandas DataFrame, or a dict of columns. Columns of
        texts and categoricals are factors. NaN, None and pandas's NA are missing values, which need ``use_missing_data=True``.
    :param y: the response: numbers for a regression; texts, booleans or a categorical with two values for a classification.
    :param classification: whether numbers in y are classes. By default the type of y decides.
    :param positive_class: the class whose probability is predicted. By default the second of the two in sorted order.
    :param num_threads: by default as many as there are processors.
    :param progress: called now and then with the share of the work that is done; if it returns False, :class:`Interrupted` is raised.
    :param verbose: print what R's ``bartMachine(verbose = TRUE)`` prints before the sampler starts (the settings, and warnings about the data).
    :param print_tree_illustrations: also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by side:
        ``BART_sample_00001.png``, ``BART_sample_00002.png``, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and
        there are as many files as samples: use it with few trees and samples. Not for three or more classes, as in R.
    :param wait: False returns at once, a :class:`BartMachineBuild`, while the model is built in the background: its ``bart_machine_progress()`` tells how
        far it is, ``bart_machine_stop()`` ends it early and ``bart_machine_wait()`` returns the model. Without
        ``progress``.
    :param options: see :class:`Options`.

    Ctrl+C stops the fit, as every long call of this package, with KeyboardInterrupt. The same data, options, ``seed`` and ``num_chains`` give the same model
    on every machine and for any number of threads."""
    from ._background import BartMachineBuild, refuse_in_background
    from ._extended import EXTENDED_OPTIONS, bart_machine_extended, bart_machine_ordinal, ordered_levels
    from ._multiclass import MULTICLASS_OPTIONS, bart_machine_multiclass, is_multiclass

    refuse_in_background(wait, progress)
    given: dict[str, Any] = dict(options)
    extended = {name: given.pop(name) for name in EXTENDED_OPTIONS if name in given}
    extended = {name: value for name, value in extended.items() if value is not None and value is not False}
    if ordered_levels(y) is not None and classification is not False and positive_class is None:
        for name in extended:
            if name not in ("linear_covariates", "random_intercepts", "ordinal_link"):
                raise TypeError(f"{name} is for regressions, and y is ordinal")
        return bart_machine_ordinal(X, y, num_threads=num_threads, progress=progress, verbose=verbose,
                                    print_tree_illustrations=print_tree_illustrations, wait=wait, **extended, **given)
    several = is_multiclass(y, classification, positive_class)  # first, as in R: the engine refuses what is for a regression in R's words
    if extended or not several and (given.get("response_transform") == "log" or given.get("quantile") is not None or given.get("nonparametric_errors")):
        if "ordinal_link" in extended:
            raise TypeError("ordinal_link is for an ordinal response, an ordered pandas categorical: for others use bart_machine_ordinal")
        if several:
            raise ValueError("Multiclass models do not support linear_covariates, random_intercepts, censoring or heteroskedastic = TRUE.")
        return bart_machine_extended(X, y, classification=classification, positive_class=positive_class, num_threads=num_threads, progress=progress, verbose=verbose,
                            print_tree_illustrations=print_tree_illustrations, wait=wait, **extended, **given)
    if several:
        if print_tree_illustrations:
            raise ValueError(NO_ILLUSTRATIONS)
        return bart_machine_multiclass(X, y, num_threads=num_threads, progress=progress, verbose=verbose, wait=wait, **given)
    for name in MULTICLASS_OPTIONS:
        if given.get(name) is not None:
            raise TypeError(f"{name} is an option of models of three or more classes, and y has fewer")
        given.pop(name, None)
    problem = _Problem(X, y, classification, positive_class, given)
    if verbose:
        _say(problem.messages())
    classes = problem.classes

    def complete(core: _core.BartModel) -> BartMachine:
        _illustrate(core, print_tree_illustrations, verbose)
        return BartMachine(core, classes)

    if not wait:
        return BartMachineBuild(_core.ModelBuild.fit(*problem.args, _threads(num_threads)), complete)
    return complete(_core.BartModel.fit(*problem.args, _threads(num_threads), progress))


def bart_machine_arr(
    X: Any,
    y: Any,
    num_models: int = 10,
    *,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    **options: Unpack[Options],
) -> list[BartMachine]:
    """R's ``bartMachineArr(bartMachine(X, y, ...), R = num_models)``: the model that :func:`bart_machine` gives and ``num_models - 1`` more of the same data
    and options with other trees (the engine's replicates, whose seeds follow from ``seed``), bit for bit. :func:`predict_bart_machine_arr` averages
    their predictions as R's ``predict()`` of a ``bartMachineArr``. ``progress`` is called for the first model, then for the others; ``verbose`` is that
    of the first model."""
    if num_models < 1:
        raise ValueError("num_models must be at least 1")
    problem = _Problem(X, y, classification, positive_class, dict(options))
    if problem.classes is not None and len(problem.classes) != 2:
        raise ValueError("an array of models is for regressions and classifications of two classes")
    if verbose:
        _say(problem.messages())
    first = BartMachine(_core.BartModel.fit(*problem.args, _threads(num_threads), progress), problem.classes)
    more = _core.BartModel.replicates(*problem.args, num_models - 1, _threads(num_threads), progress) if num_models > 1 else []
    return [first] + [BartMachine(core, problem.classes) for core in more]


def predict_bart_machine_arr(models: Sequence[BartMachine], X: Any, *, num_threads: int | None = None, verbose: bool = False) -> Floats:
    """The average of the predictions of several models at the rows of X, by the engine (R's ``predict()`` of a ``bartMachineArr``): of the
    response or, for classification, of the probability of ``classes[1]``. The models must have the same columns (as models of the same data do)
    and be all regressions or all classifications. ``verbose`` is as in :meth:`BartMachine.predict`."""
    models = list(models)
    if not models or not all(isinstance(m, BartMachine) for m in models):
        raise ValueError("give one or more models (BartMachine)")
    table, rows = models[0]._table(X, verbose)
    return _core.average_prediction([m._core for m in models], table, rows, _threads(num_threads))


def regression_errors(y: Any, prediction: Any) -> dict[str, float]:
    """The errors of predictions of y, by the engine, with the bits of R's (the in-sample errors of a model, ``k_fold_cv``): ``L1_err`` (the sum of
    the absolute errors), ``L2_err`` (the sum of their squares), ``rmse`` and ``PseudoRsq`` (1 - L2 / the sum of squares of y around its mean)."""
    l1, l2, rmse, rsq = _core.regression_errors(_numbers(y, "y"), _numbers(prediction, "prediction"))
    return {"L1_err": l1, "L2_err": l2, "rmse": rmse, "PseudoRsq": rsq}


def classification_errors(y: Any, prob: Any, prob_rule_class: float = 0.5) -> dict[str, Any]:
    """The errors of the probabilities of a class, by the engine, with the bits of R's (``k_fold_cv``, the confusion matrix of a model).

    :param y: True (or 1) where the row is of the class whose probability ``prob`` is, False (0) otherwise.
    :param prob_rule_class: the class is predicted where its probability is above this.
    :returns: ``counts`` (2 x 2, actual by predicted, that class first), ``misclassification_error`` (the share), ``brier_score`` and ``log_loss``."""
    actual = _numbers(y, "y")
    if not np.isin(actual, (0.0, 1.0)).all():
        raise ValueError("y must be 1 (or True) for the class of the probabilities and 0 (False) otherwise")
    counts, (misclassified, brier, log_loss) = _core.classification_errors(actual, _numbers(prob, "prob"), float(prob_rule_class))
    return {"counts": counts, "misclassification_error": misclassified, "brier_score": brier, "log_loss": log_loss}


def _numbers(x: Any, name: str) -> Floats:
    out = np.asarray(x, dtype=np.float64)
    if out.ndim != 1:
        raise ValueError(f"{name} must be a vector")
    return out


@dataclass(frozen=True)
class CrossValidation:
    points: list[dict[str, float]]  #: the combinations of hyperparameters
    #: rows x points: the predictions of models that did not see the row (of two classes: the probability of ``confusion_labels[0]``, by default the second in sorted order); ordinal: rows x levels x points, the probabilities of the levels (R's ``phat``)
    predictions: Floats
    folds: Ints  #: the fold of every row, from 0
    #: per point, by R's names: ``L1_err``, ``L2_err``, ``rmse``, ``PseudoRsq`` or, for classification, ``misclassification_error`` (rounded to 3
    #: decimals, as in R), ``brier_score``, ``log_loss``; ordinal also ``ranked_probability_score``; with ``quantile`` only ``check_loss``, ``PseudoR1``, ``share_below``;
    #: with ``loss_function="log_density"`` also ``log_density``, the mean log predictive density of the responses (larger is better)
    errors: dict[str, Floats]
    oos_error: Floats  #: per point, the error that ``best`` minimizes: the RMSE, the check loss with ``quantile`` or that of ``loss_function`` (minus ``log_density``)
    best: int | None  #: the point (from 0) with the smallest ``oos_error``, the first of ties; None if it is defined for none
    #: classification: points x 3 x 3, as R prints it: the actual classes in rows and the predicted in columns, in the order of ``confusion_labels``,
    #: and the shares of errors in the margins; None for a regression
    #: ordinal: points x (levels + 1) x (levels + 1), in the order of the levels
    confusion_matrix: Floats | None = None
    confusion_labels: tuple[Any, ...] | None = None  #: the class whose probability is predicted, then the other; ordinal: the levels from the lowest
    pointwise_log_density: Floats | None = None  #: with ``loss_function="log_density"``, rows x points: the log predictive density of every response, on the scale of y


def k_fold_cv(
    X: Any,
    y: Any,
    grid: Mapping[str, Sequence[float]] | Sequence[Mapping[str, float]] | None = None,
    *,
    k_folds: int = 5,
    folds_vec: Sequence[int] | NDArray[Any] | None = None,
    loss_function: str | None = None,
    prob_rule_class: float = 0.5,
    heteroskedastic: bool = False,
    num_variance_trees: int | None = None,
    variance_prior_sd: float | None = None,
    summarize_posterior_via: str = "mean",
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[OrdinalOptions],
) -> CrossValidation:
    """Out-of-fold predictions and their errors for every combination of values of hyperparameters (R's ``k_fold_cv()`` at each). As in R, the models
    of the folds of a regression have one chain unless ``num_chains`` is given. :func:`bart_machine_cv` also builds the model with the best setting.

    :param grid: None: one point, the options as they are. Or lists of values for any of ``k``, ``q``, ``nu``, ``alpha`` and ``num_trees``, whose every combination is a point (the first
        name varies slowest), or a list of points, each a dict of such values (e.g. to pair ``nu`` and ``q``, as R's ``nu_q_cvs``); the others are as
        in the options.
    :param folds_vec: the fold, 0, ..., ``k_folds`` - 1, of every row; by default at random.
    :param loss_function: for classification, the error that decides which point is the best: ``"brier"`` (the default), ``"log"`` or ``"misclassification"``; for an
        ordinal response also ``"rps"``, the ranked probability score, which is then the default: the sum over the cutpoints of the Brier scores of P(y <= level).
        For regression ``"rmse"`` (the default) or ``"log_density"``, minus the mean log predictive density of the responses, which judges the whole predictive
        distribution; the models of the folds then have other seeds, as in R.
    :param heteroskedastic: for regression: the models have a noise whose standard deviation depends on the predictors, as in :func:`bart_machine_extended`; ``nu`` and
        ``q`` have no effect on them.
    :param num_variance_trees: the trees of that forest (50).
    :param variance_prior_sd: the prior of that forest, as in :func:`bart_machine_extended` (1.5).
    :param prob_rule_class: the class is predicted where its probability is above this, for the confusion matrix and the misclassification error (not
        of an ordinal response, whose most probable level is predicted).
    :param summarize_posterior_via: for regression: whether the prediction of a row is the ``"mean"``, the ``"median"`` or the ``"mode"`` of its posterior draws, as in
        :meth:`BartMachine.predict`. The errors are those of these predictions. A ``RuntimeWarning`` says if a few extreme draws rule some of the means
        of models of log(y), which can then be far too large: use the median.
    :param options: those of the models. An ordinal response (an ordered pandas categorical with three or more categories, or any labels with ``levels``) takes those of
        :func:`bart_machine_ordinal` too, and has no ``nu`` and ``q`` in the grid."""
    from ._extended import ordinal_problem

    settings: dict[str, Any] = dict(options)
    ordinal = ordinal_problem(X, y, settings, classification, positive_class)
    points: list[dict[str, float]]
    if grid is None or isinstance(grid, Mapping):
        given = dict(grid or {})
        points = [dict(zip(given, values)) for values in itertools.product(*given.values())]
        names = list(given)
    else:
        points = [dict(point) for point in grid]
        if not points:
            raise ValueError("the grid has no points")
        names = list(points[0])
        for point in points:
            if set(point) != set(names):
                raise ValueError("every point of the grid must have the same names")
    for name in names:
        if name not in ("k", "q", "nu", "alpha", "num_trees"):
            raise ValueError(f"{name!r} cannot be in the grid: it can have k, q, nu, alpha and num_trees")
    columns = {name: [p[name] for p in points] for name in names}
    if ordinal is not None:
        if heteroskedastic:
            raise ValueError("heteroskedastic needs a numeric response")
        if summarize_posterior_via != "mean":
            raise ValueError("summarize_posterior_via is for regression: the predictions of this model are the posterior means of class probabilities")
        r = dict(_core.ordinal_k_fold_cv(*ordinal.args, columns, len(points), _folds(folds_vec, k_folds), k_folds,
                                         _one_of("rps" if loss_function is None else loss_function, LOSSES, "loss"), _threads(num_threads), progress))
        return CrossValidation(points, r["phat"].reshape((len(ordinal.codes), len(ordinal.labels), len(points)), order="F"), _folds_of(r),
                               {name: r[name] for name in ("misclassification_error", "ranked_probability_score", "brier_score", "log_loss")}, r["oos_error"],
                               None if math.isnan(r["best"][0]) else int(r["best"][0]), np.stack(np.split(r["confusion_matrix"], len(points), axis=1)),
                               tuple(ordinal.labels))
    problem = _Problem(X, y, classification, positive_class, settings)
    loss = _one_of("brier" if loss_function is None else loss_function, LOSSES, "loss")
    if heteroskedastic or variance_prior_sd is not None:  # which the engine refuses without heteroskedastic models
        if problem.classes is not None:
            raise ValueError("heteroskedastic needs a numeric response")
        table, response, _, model_options = problem.args
        results = dict(_core.regression_k_fold_cv(table, response, model_options, _variance_forest(heteroskedastic, num_variance_trees, variance_prior_sd), columns, len(points),
                                                  _folds(folds_vec, k_folds), k_folds, loss, _threads(num_threads), progress, summarize_posterior_via))
    else:
        results = dict(_core.k_fold_cv(*problem.args, columns, len(points), _folds(folds_vec, k_folds), k_folds, loss, float(prob_rule_class), _threads(num_threads),
                                       progress, summarize_posterior_via))
    if "unreliable_means" in results:
        _warn_of_unreliable_means(results["unreliable_means"].max(), len(results["folds"]))
    best = float(results["best"][0])
    of_kind = (("misclassification_error", "brier_score", "log_loss") if problem.classes is not None
               else ("L1_err", "L2_err", "rmse", "PseudoRsq") if problem.options.get("quantile") is None else ("check_loss", "PseudoR1", "share_below"))
    if "log_density" in results:
        of_kind = (*of_kind, "log_density")
    confusion = None if problem.classes is None else np.stack(np.split(results["confusion_matrix"], len(points), axis=1))
    return CrossValidation(points, results["y_hat"], _folds_of(results), {name: results[name] for name in of_kind}, results["oos_error"],
                           None if math.isnan(best) else int(best), confusion, None if problem.classes is None else (problem.classes[1], problem.classes[0]),
                           results.get("pointwise_log_density"))


def _variance_forest(heteroskedastic: bool, num_variance_trees: int | None, variance_prior_sd: float | None) -> dict[str, Any]:
    return {"heteroskedastic": heteroskedastic, **({} if num_variance_trees is None else {"num_variance_trees": int(num_variance_trees)}),
            **({} if variance_prior_sd is None else {"variance_prior_sd": float(variance_prior_sd)})}


@dataclass(frozen=True)
class CvFit:
    """What :func:`bart_machine_cv` gives: the model, and how its setting was chosen."""

    model: Any  #: of all rows with the best setting: a :class:`BartMachine`, a :class:`MulticlassModel` for three or more classes, or an :class:`ExtendedModel` of an ordinal y, of log(y) or with ``heteroskedastic`` noise
    #: the settings tried, in the order of their errors, the chosen one first (R's ``cv_stats``), as columns: ``k``, ``nu``, ``q``, ``num_trees``,
    #: ``oos_error``, ``percent_diff`` (from the lowest; for ``"log_density"`` that of the exponentials), ``alpha``, ``num_cuts`` (NaN: the values of the data), ``share`` (of the length of the chains
    #: that the error is from; only settings with 1 are chosen), and with two values of ``sample_k_cvs``, ``sparse_cvs`` or ``heteroskedastic_cvs`` also ``sample_k``,
    #: ``sparse`` or ``heteroskedastic`` (1 or 0). Of several classes: ``k``, ``num_trees``, ``alpha``, ``brier_score``, ``log_loss``,
    #: ``misclassification_error``, ``oos_error``, ``percent_diff``
    cv_stats: dict[str, Floats]
    folds: Ints  #: the fold of every row, from 0
    #: of a search, its trials in their order (R's ``cv_trials``), as columns: ``k``, ``nu``, ``q``, ``alpha``, ``num_trees``, ``share``,
    #: ``oos_error``, ``round``, ``num_cuts``; None for a grid
    cv_trials: dict[str, Floats] | None = None


def _cv_fit(model: Any, results: Mapping[str, Floats]) -> CvFit:
    trials = {name.removeprefix("trial_"): values for name, values in results.items() if name.startswith("trial_")}
    stats = {name: values for name, values in results.items() if name != "folds" and not name.startswith("trial_")}
    return CvFit(model, stats, _folds_of(results), trials or None)


def bart_machine_cv(
    X: Any,
    y: Any,
    *,
    num_trees_cvs: Sequence[int] | None = None,
    k_cvs: Sequence[float] | None = None,
    nu_q_cvs: Sequence[tuple[float, float]] | None = None,
    alpha_cvs: Sequence[float] | None = None,
    num_cuts_cvs: Sequence[int | None] | None = None,
    sample_k_cvs: Sequence[bool] | None = None,
    sparse_cvs: Sequence[bool] | None = None,
    heteroskedastic_cvs: Sequence[bool] | None = None,
    k_folds: int | None = None,
    folds_vec: Sequence[int] | NDArray[Any] | None = None,
    loss_function: str | None = None,
    prob_rule_class: float | None = None,
    search: str | None = None,
    search_budget: int | None = None,
    cv_chain_share: float | None = None,
    share_models: bool | None = None,
    heteroskedastic: bool | None = None,
    num_variance_trees: int | None = None,
    variance_prior_sd: float | None = None,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    print_tree_illustrations: bool = False,
    wait: bool = True,
    **options: Unpack[OrdinalOptions],
) -> Any:
    """R's ``bartMachineCV()``: tries settings of the hyperparameters by cross-validation and builds the model of all rows with the best one. What is
    not given has the engine's default, which is R's.

    :param num_trees_cvs: numbers of trees (by default 50 and 200).
    :param k_cvs: values of k (by default 2, 3, 5; for classification and ordinal responses 0.5, 1, 2, for ``"logit"`` 1, 2, 3.5, or only 2 if k is drawn or the link is ``"cloglog"``, which has no k).
    :param nu_q_cvs: pairs of nu and q, for regression only (by default (3, 0.9), (3, 0.99), (10, 0.75)).
    :param alpha_cvs: values of alpha (by default that of the options).
    :param num_cuts_cvs: values of num_cuts, None or 0 for the values of the data (by default that of the options).
    :param sample_k_cvs: ``[False, True]`` compares a k that is drawn with the trees with the fixed values of k; it is one more setting for each
        combination of the others. By default ``sample_k`` is that of the options. Not for more than two unordered classes; nor is the next.
    :param sparse_cvs: ``[True, False]`` compares models with and without the sparse prior, twice the grid. By default ``sparse`` is that of the options.
    :param heteroskedastic_cvs: ``[False, True]`` compares regressions with a constant variance of the noise with those of ``heteroskedastic``, by ``"log_density"`` unless
        ``loss_function`` says otherwise. The latter have no prior on sigma^2, so only the first pair of ``nu_q_cvs`` is tried with them.
    :param k_folds: 5 by default.
    :param folds_vec: the fold, 0, ..., ``k_folds`` - 1, of every row; by default at random, from the seed.
    :param loss_function: what classification minimizes: ``"brier"`` (the default), ``"log"`` or ``"misclassification"``. For regression ``"rmse"`` (the default) or
        ``"log_density"``, minus the mean log predictive density of the held-out responses, which also judges the noise. For an ordinal response also ``"rps"``, the ranked probability score, which is then the default.
    :param prob_rule_class: the probability above which the class is predicted, for the misclassification loss (0.5).
    :param search: ``"grid"`` (the default) tries every combination; ``"random"``, ``"halving"`` and ``"bayesopt"`` search between the smallest and
        the largest of the values.
    :param search_budget: the work of a search, in settings; by default the size of the grid.
    :param cv_chain_share: the share of the burn-in and the samples that the models of the folds have (1).
    :param share_models: settings that differ in (nu, q) only share their models where that is accurate (True).
    :param heteroskedastic: True for a regression whose models all have a noise whose standard deviation depends on the predictors (:func:`bart_machine_extended`).
    :param num_variance_trees: the trees of the forest of that standard deviation (50).
    :param variance_prior_sd: the prior of that forest, as in :func:`bart_machine_extended` (1.5).
    :param progress: as in :func:`bart_machine`, for the folds and the final model together.
    :param verbose: print what R's ``bartMachineCV(verbose = TRUE)`` prints of the settings and of the final model.
    :param print_tree_illustrations: as in :func:`bart_machine`, for the final model.
    :param wait: False returns at once, a :class:`BartMachineBuild` as of :func:`bart_machine`, whose ``bart_machine_wait()`` returns the :class:`CvFit`. A stop during the
        cross-validation leaves nothing; after it, only the final model has fewer draws.
    :param options: as in :func:`bart_machine`, but for ``num_trees``, ``k``, ``nu`` and ``q``, which are chosen here.

    A y of three or more classes gives a multiclass model (whose options it then takes too), with a grid of ``num_trees_cvs``, ``k_cvs`` and
    ``alpha_cvs`` only. With ``response_transform="log"`` the model is an :class:`ExtendedModel`, and the errors are those of log(y), as in R, but ``"log_density"`` is of the density of y. A heteroskedastic model is an :class:`ExtendedModel` too. An ordinal response (an ordered pandas categorical with three or more categories, or any labels with ``levels``) gives an
    :class:`ExtendedModel`, takes the options of :func:`bart_machine_ordinal` and every search, and has no ``nu_q_cvs``."""
    from ._background import BartMachineBuild, refuse_in_background
    from ._extended import ExtendedModel, ordinal_problem
    from ._multiclass import MULTICLASS_OPTIONS, MulticlassModel, _MulticlassProblem, is_multiclass

    refuse_in_background(wait, progress)
    given: dict[str, Any] = dict(options)
    for name, instead in (("num_trees", "num_trees_cvs"), ("k", "k_cvs"), ("nu", "nu_q_cvs"), ("q", "nu_q_cvs")):
        if given.get(name) is not None:
            raise TypeError(f"{name} is chosen by the cross-validation: give its values as {instead}")
    ordinal = ordinal_problem(X, y, given, classification, positive_class)
    cv: dict[str, Any] = {}
    if num_trees_cvs is not None:
        cv["num_trees_cvs"] = [int(v) for v in num_trees_cvs]
    if k_cvs is not None:
        cv["k_cvs"] = [float(v) for v in k_cvs]
    if nu_q_cvs is not None:
        cv["nu_cvs"], cv["q_cvs"] = [float(nu) for nu, _ in nu_q_cvs], [float(q) for _, q in nu_q_cvs]
    if alpha_cvs is not None:
        cv["alpha_cvs"] = [float(v) for v in alpha_cvs]
    if num_cuts_cvs is not None:
        cv["num_cuts_cvs"] = [0 if v is None else int(v) for v in num_cuts_cvs]
    for flag, values_of_flag in (("sample_k", sample_k_cvs), ("sparse", sparse_cvs)):
        if values_of_flag is not None:
            if given.get(flag) is not None:
                raise TypeError(f"give {flag}_cvs or {flag}, not both")
            cv[f"{flag}_cvs"] = [int(v) for v in values_of_flag]
    if heteroskedastic_cvs is not None:
        if heteroskedastic is not None:
            raise TypeError("give heteroskedastic_cvs or heteroskedastic, not both")
        cv["heteroskedastic_cvs"] = [int(v) for v in heteroskedastic_cvs]
    elif heteroskedastic:
        cv["heteroskedastic_cvs"] = [1]
    for name, values in cv.items():
        if not values:  # which the engine would take for its default
            raise ValueError(f"{name} is empty")
    if k_folds is not None:
        cv["num_folds"] = int(k_folds)
    if folds_vec is not None:
        cv["folds"] = _folds(folds_vec, 5 if k_folds is None else int(k_folds))
    if ordinal is not None:
        cv["loss"] = _one_of("rps" if loss_function is None else loss_function, LOSSES, "loss")
    elif loss_function is not None:
        cv["loss"] = _one_of(loss_function, LOSSES, "loss")
    if search is not None:
        cv["search"] = _one_of(search, SEARCHES, "search")
    for name, value in (("prob_rule", prob_rule_class), ("search_budget", search_budget), ("cv_chain_share", cv_chain_share), ("share_models", share_models)):
        if value is not None:
            cv[name] = value
    model: Any

    def illustrate(model: Any) -> None:
        if print_tree_illustrations:
            _illustrate((model if isinstance(model, BartMachine) else model.trees)._core, True, verbose)

    def in_background(core: _core.ModelBuild, model_of: Callable[[Any], Any]) -> BartMachineBuild:
        def complete(built: Any) -> CvFit:
            model = model_of(built)
            illustrate(model)
            return _cv_fit(model, dict(core.stats()))

        if verbose:
            _say("bartMachine cross-validates in the background...\n")
        return BartMachineBuild(core, complete)

    if ordinal is not None:
        if not wait:
            return in_background(_core.ModelBuild.fit_ordinal_cv(*ordinal.args, cv, _threads(num_threads)), lambda core: ExtendedModel(core, ordinal.labels, ordinal.names))
        if verbose:
            _say(_core.ordinal_cv_try_messages(ordinal.options, ordinal.extended, cv))
        extended, results, said = _core.fit_ordinal_cv(*ordinal.args, cv, _threads(num_threads), progress)
        model = ExtendedModel(extended, ordinal.labels, ordinal.names)
    elif is_multiclass(y, classification, positive_class):
        if print_tree_illustrations:
            raise ValueError(NO_ILLUSTRATIONS)
        several = _MulticlassProblem(X, y, **given)
        if not wait:
            return in_background(_core.ModelBuild.fit_multiclass_cv(*several.args, cv, _threads(num_threads)), lambda core: MulticlassModel(core, several.labels))
        if verbose:
            _say(_core.multiclass_cv_try_messages(several.options, several.multiclass, cv))
        multiclass, results, said = _core.fit_multiclass_cv(*several.args, cv, _threads(num_threads), progress)
        model = MulticlassModel(multiclass, several.labels)
    else:
        for name in MULTICLASS_OPTIONS:
            if given.pop(name, None) is not None:
                raise TypeError(f"{name} is an option of models of three or more classes, and y has fewer")
        problem = _Problem(X, y, classification, positive_class, given)
        of_log = given.get("response_transform") == "log"
        if verbose and wait:
            _say(_core.cv_try_messages(problem.classes is not None, problem.options, cv))
        if variance_prior_sd is not None and problem.classes is not None:
            raise ValueError("variance_prior_sd needs a numeric response")
        noise = (1 in cv.get("heteroskedastic_cvs", ()) or variance_prior_sd is not None) and problem.classes is None
        table, response, _, model_options = problem.args
        if not wait:
            if noise or of_log and problem.classes is None:
                build = _core.ModelBuild.fit_regression_cv(table, response, model_options, _variance_forest(False, num_variance_trees, variance_prior_sd) if noise else {}, cv,
                                                           _threads(num_threads))
            else:
                build = _core.ModelBuild.fit_cv(*problem.args, cv, _threads(num_threads))
            return in_background(build, lambda core: BartMachine(core, problem.classes) if isinstance(core, _core.BartModel) else ExtendedModel(core, None, problem.names))
        if noise:
            plain, other, results, said = _core.fit_regression_cv(table, response, model_options, _variance_forest(False, num_variance_trees, variance_prior_sd), cv,
                                                                  _threads(num_threads), progress, problem.integer_response)
            model = BartMachine(plain, None) if plain is not None else ExtendedModel(other, None, problem.names)  # type: ignore[arg-type]
        elif of_log:
            log_core, results, said = _core.fit_extended_cv(*problem.args, cv, _threads(num_threads), progress)
            model = ExtendedModel(log_core, None, problem.names)
        else:
            core, results, said = _core.fit_cv(*problem.args, cv, _threads(num_threads), progress, problem.target_level, problem.integer_response)
            model = BartMachine(core, problem.classes)
    if verbose:
        _say(said)
    illustrate(model)
    return _cv_fit(model, dict(results))


@dataclass(frozen=True)
class PermutationTest:
    fit: float  #: of the model to its training data: the pseudo R^2 or, for classification, the share misclassified; three or more classes: the Brier score; ordinal: the ranked probability score
    permuted_fits: Floats  #: of the models of permuted data
    p_value: float  #: (b + 1) / (number of permutations + 1), where b of them fit at least as well
    classification: bool = False
    num_rows: int = 0  #: of the data
    columns: tuple[str, ...] = ()  #: the columns that were tested; none: all, by permuting the response
    multiclass: bool = False  #: whether the response has three or more classes
    ordinal: bool = False  #: whether the response is ordinal

    def figure(self, title: str | None = None) -> _plots.Figure:
        """The fits of the permuted models and that of the model (R: ``cov_importance_test``)."""
        if title is None:
            title = "bartMachine omnibus test for covariate importance" if not self.columns else "bartMachine test for importance of covariate(s)"
            if self.multiclass:
                title += f"{': ' if self.columns else ''}{', '.join(self.columns)} (multiclass)"
        fits = self.permuted_fits.tolist()
        if self.multiclass:
            return _plots.Figure([_core.figure_multiclass_permutation_test(self.fit, fits, self.p_value, title)])
        if self.ordinal:
            return _plots.Figure([_core.figure_ordinal_permutation_test(self.fit, fits, self.p_value, title)])
        return _plots.Figure([_core.figure_permutation_test(self.fit, fits, self.p_value, self.classification, self.num_rows, title)])

    def plot(self, ax: Any = None, title: str | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(title).draw(ax)


def cov_importance_test(
    X: Any,
    y: Any,
    covariates: Sequence[int | str] | int | str | None = None,
    *,
    num_permutations: int = 100,
    stop_alpha: float | None = None,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Any,
) -> PermutationTest:
    """Tests whether columns of the data matter for the response, given the others: their rows are permuted together. Without covariates the response
    is permuted, which tests all of them. With three or more classes in y the fits are the in-sample multiclass Brier scores, and the options may also be
    those of :func:`bart_machine_multiclass`; there is no ``stop_alpha`` then, as in R. With an ordinal y (an ordered pandas categorical, or any labels with ``levels``)
    the fits are the in-sample ranked probability scores, small for a good fit, the options may also be those of :func:`bart_machine_ordinal`, and the covariates
    also the linear ones and the column of the random intercepts.

    This is the test for whether a column matters given the others; a factor is permuted as a whole. The
    p-value does not say how much it matters: for that, compare the error out of sample (``k_fold_cv``) with
    and without the column.

    :param stop_alpha: R's ``stop_alpha``: stop early once so many permutations fit at least as well that the p-value cannot fall below it
        (the sequential p-value of Besag and Clifford 1991); ``permuted_fits`` is shorter then. None: all permutations."""
    from ._extended import ordinal_problem
    from ._multiclass import _MulticlassProblem, is_multiclass

    ordinal = ordinal_problem(X, y, options, classification, positive_class)
    which = [] if covariates is None else [covariates] if isinstance(covariates, (int, str, np.integer)) else list(covariates)
    if covariates is not None and not which:
        raise ValueError("covariates is empty: leave it out to test all columns")
    if ordinal is not None:
        numbers = [_column_number(c, ordinal.names) for c in which]
        stop_after = 0 if stop_alpha is None else _core.permutation_stop_after(float(stop_alpha), int(num_permutations))
        found = _core.ordinal_permutation_test(*ordinal.args, numbers, num_permutations, _threads(num_threads), progress, stop_after)
        return PermutationTest(*found, True, len(ordinal.codes), tuple(ordinal.names[j] for j in numbers), ordinal=True)
    if is_multiclass(y, classification, positive_class):
        if stop_alpha is not None:
            raise ValueError("stop_alpha is for responses of two classes or numbers: with three or more classes every permutation is done")
        several = _MulticlassProblem(X, y, **options)
        numbers = [_column_number(c, several.names) for c in which]
        found = _core.multiclass_permutation_test(*several.args, numbers, num_permutations, _threads(num_threads), progress)
        return PermutationTest(*found, True, len(several.codes), tuple(several.names[j] for j in numbers), True)
    problem = _Problem(X, y, classification, positive_class, options)
    numbers = [_column_number(c, problem.names) for c in which]
    stop_after = 0 if stop_alpha is None else _core.permutation_stop_after(float(stop_alpha), int(num_permutations))
    result = _core.permutation_test(*problem.args, numbers, num_permutations, _threads(num_threads), progress, stop_after)
    return PermutationTest(*result, problem.classes is not None, len(problem.y), tuple(problem.names[j] for j in numbers))


def ols_residuals(X: Any, y: Any) -> Floats:
    """The residuals of the least-squares regression of y on the model matrix of X (:func:`dummify_data`), as R's ``linearity_test()`` takes
    them: NaN for rows with missing values, which the regression leaves out."""
    table, _ = training_table(X)
    return _core.ols_residuals(table, np.ascontiguousarray(y, dtype=np.float64))


def linearity_test(
    X: Any,
    y: Any,
    *,
    num_permutations: int = 100,
    stop_alpha: float | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> PermutationTest:
    """R's ``linearity_test(X = X, y = y)``: whether y depends on X beyond a linear model. BART is fitted to the residuals of the least-squares
    regression (:func:`ols_residuals`), and its pseudo R^2 is compared with those of models of ``num_permutations`` null draws of them, as in the
    omnibus :func:`cov_importance_test`. A regression only; neither X nor y may have missing values.

    The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage),
    and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random
    sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not
    (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire
    2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the
    leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5%
    in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.

    :param stop_alpha: as in :func:`cov_importance_test`: stop early once so many null draws fit at least as well that the p-value cannot fall
        below it; ``permuted_fits`` is shorter then. None: all draws.
    """
    problem = _Problem(X, y, False, None, options)
    stop_after = 0 if stop_alpha is None else _core.permutation_stop_after(float(stop_alpha), int(num_permutations))
    table, response, _, given = problem.args
    result = _core.linearity_test(table, response, given, num_permutations, _threads(num_threads), progress, stop_after)
    return PermutationTest(*result, False, len(problem.y), ())


def dummify_data(X: Any, *, classification: bool = False, **options: Unpack[Options]) -> tuple[Floats, list[str]]:
    """R's ``dummify_data()``: the matrix the trees of a model of X with these options split on (an indicator per level of a factor, and
    with ``use_missing_data`` and ``missing_indicators`` the indicators of missing values), NaN where a value is missing, and the names of its
    columns (the model's ``features``)."""
    table, rows = training_table(X)
    names = [c[0] for c in table]
    return _core.model_matrix(table, rows, bool(classification), _options(options, names))


@dataclass(frozen=True)
class SelectedVariables:
    inclusion_proportions: dict[str, float]  #: the average share of the splits on every feature
    local: list[str]  #: the features chosen by the local rule, the least strict one
    global_max: list[str]  #: by the global max rule, the strictest
    global_se: list[str]  #: by the global SE rule
    local_cutoffs: dict[str, float]  #: what the share of each feature must exceed to be chosen by the local rule
    global_max_cutoff: float  #: the same for all features, by the global max rule
    global_se_cutoffs: dict[str, float]  #: and of each feature by the global SE rule

    def figure(self, num_var_plot: int | None = None) -> _plots.Figure:
        """The shares of the features with what they must exceed, by the local and by the global rules (R: ``var_selection_by_permute``).
        num_var_plot: only so many of the features with the largest shares."""
        features = list(self.inclusion_proportions)
        chosen = [[features.index(name) for name in rule] for rule in (self.local, self.global_max, self.global_se)]
        return _plots.Figure([
            _core.figure_variable_selection(
                features, list(self.inclusion_proportions.values()), chosen[0], chosen[1], chosen[2], list(self.local_cutoffs.values()), self.global_max_cutoff,
                list(self.global_se_cutoffs.values()), len(features) if num_var_plot is None else num_var_plot,
            )
        ])

    def plot(self, num_var_plot: int | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_var_plot).draw()


def var_selection_by_permute(
    X: Any,
    y: Any,
    *,
    num_replicates: int = 10,
    num_permutations: int = 100,
    num_trees: int = 20,
    alpha: float = 0.05,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    options: OrdinalOptions | None = None,
) -> SelectedVariables:
    """Chooses the features that are split on more often than if the response had nothing to do with them (Bleich et al. 2014).

    Here ``num_trees`` and ``alpha`` belong to the selection: few trees make the features compete, and ``alpha`` is its level, which needs at least
    1 / alpha - 1 permutations. The options of the models are therefore given together, as a dict. The models always have uniform split
    probabilities, so ``sparse`` among them is ignored: the sparse prior piles the splits of every model, null ones included, onto a few
    features, which raises the cutoffs until hardly anything is selected.

    How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
    (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
    with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
    useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in
    classification 40-65%, where the local rule found 60-90%. The error rates kept to ``alpha`` in every setting. This is a property of the
    procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any
    false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.

    Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take
    most of the splits, push the others below their own proportions under permuted responses, however much
    they matter; and every level of a factor is judged by itself. To ask whether a column matters, use
    ``cov_importance_test``.
    :func:`var_selection_by_permute_cv` chooses the rule by cross-validation.

    As in R, the models have one chain for a regression and one per thread for a classification, whatever ``num_chains`` says, at most 250
    iterations of burn-in and at least 100 samples; so the result for a classification depends on ``num_threads``, also with a seed.

    An ordinal response (an ordered pandas categorical, or any labels with ``levels`` among the options) takes the options of :func:`bart_machine_ordinal` too. The
    selection is among the features of the trees: linear covariates and random intercepts are in every model. As in R the models have one chain per thread then, so the
    result depends on ``num_threads``.

    ``verbose``: warn, as R does, if there are too few permutations for any variable to be selected at this ``alpha``."""
    from ._extended import ordinal_problem

    given: dict[str, Any] = dict(options or {})
    ordinal = ordinal_problem(X, y, given, classification, positive_class)
    if verbose:
        _warn_of_few_permutations(num_permutations, alpha)
    features, inclusion, local, global_max, global_se, local_cutoff, global_max_cutoff, global_se_cutoff = (
        _core.select_variables(*_Problem(X, y, classification, positive_class, given).args, num_replicates, num_permutations, num_trees, alpha, _threads(num_threads),
                               progress)
        if ordinal is None
        else _core.ordinal_select_variables(*ordinal.args, num_replicates, num_permutations, num_trees, alpha, _threads(num_threads), progress)
    )
    names = [[features[j] for j in rule] for rule in (local, global_max, global_se)]
    return SelectedVariables(
        dict(zip(features, inclusion.tolist())), names[0], names[1], names[2], dict(zip(features, local_cutoff.tolist())), global_max_cutoff,
        dict(zip(features, global_se_cutoff.tolist())),
    )


#: The rules of :func:`var_selection_by_permute`, by the engine's numbers
RULES = ("local", "global_max", "global_se")


@dataclass(frozen=True)
class SelectedVariablesCV:
    best_method: str  #: the rule whose features predict best out of fold: ``"local"``, ``"global_max"`` or ``"global_se"``
    important_vars_cv: list[str]  #: the features that this rule selects from all rows, in the order of their names (possibly none)
    error_by_method: dict[str, Floats]  #: per rule and fold: the squared errors or, for classification, the number of rows misclassified; ordinal: the sums of
    #: the ranked probability scores of the rows
    folds: Ints  #: the fold of every row, from 0
    inclusion_proportions: dict[str, float]  #: the average share of the splits on every feature, of all rows
    selected: dict[str, list[str]]  #: per rule, the features it selects from all rows


def var_selection_by_permute_cv(
    X: Any,
    y: Any,
    *,
    k_folds: int = 5,
    folds_vec: Sequence[int] | NDArray[Any] | None = None,
    num_replicates: int = 5,
    num_permutations: int = 100,
    num_trees: int = 20,
    alpha: float = 0.05,
    num_trees_final: int = 50,
    prob_rule_class: float = 0.5,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    options: OrdinalOptions | None = None,
) -> SelectedVariablesCV:
    """R's ``var_selection_by_permute_cv()``: which of the three rules of :func:`var_selection_by_permute` selects the features that predict best out of fold,
    and what that rule selects from all rows. As in R, the models that select have one chain for a regression and one per thread for a classification,
    whose result therefore depends on ``num_threads``. For an ordinal response (as in :func:`var_selection_by_permute`) the error is the ranked probability score. The arguments are those of :func:`var_selection_by_permute`, and:

    :param folds_vec: the fold, 0, ..., ``k_folds`` - 1, of every row; by default at random, from the seed.
    :param num_trees_final: the trees of the models that predict the left-out rows from the selected features.
    :param prob_rule_class: the probability above which a class is predicted."""
    from ._extended import ordinal_problem

    given: dict[str, Any] = dict(options or {})
    ordinal = ordinal_problem(X, y, given, classification, positive_class)
    if verbose:
        _warn_of_few_permutations(num_permutations, alpha)
    selection = (_folds(folds_vec, k_folds), k_folds, num_replicates, num_permutations, num_trees, alpha, num_trees_final)
    if ordinal is None:
        problem = _Problem(X, y, classification, positive_class, given)
        features, pairs = _core.select_variables_cv(*problem.args, *selection, prob_rule_class, _threads(num_threads), progress)
    else:
        features, pairs = _core.ordinal_select_variables_cv(*ordinal.args, *selection, _threads(num_threads), progress)
    r = dict(pairs)
    return SelectedVariablesCV(
        RULES[int(r["best_method"][0])], [features[int(j)] for j in r["important_vars_cv"]],
        {rule: r["error_by_method"][:, m] for m, rule in enumerate(RULES)}, _folds_of(r), dict(zip(features, r["inclusion"].tolist())),
        {rule: [features[j] for j in np.flatnonzero(r["chosen"][:, m])] for m, rule in enumerate(RULES)},
    )


@dataclass(frozen=True)
class VarImportance:
    features: list[str]
    proportions: Floats  #: models x features: the share of each feature in every model

    @property
    def mean(self) -> dict[str, float]:
        """The average share of each feature (the engine's column means, R's bit for bit)."""
        return dict(zip(self.features, _core.reduce(self.proportions, False, True, False).tolist()))

    @property
    def sd(self) -> dict[str, float]:
        """The standard deviation of the shares between the models."""
        return dict(zip(self.features, self.proportions.std(axis=0, ddof=1).tolist()))

    def figure(self, num_var_plot: int | None = None) -> _plots.Figure:
        """The average shares with their standard errors, largest first (R: ``investigate_var_importance``)."""
        count = len(self.features) if num_var_plot is None else num_var_plot
        return _plots.Figure([
            _core.figure_var_importance(self.features, list(self.mean.values()), list(self.sd.values()), len(self.proportions), count)
        ])

    def plot(self, ax: Any = None, num_var_plot: int | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_var_plot).draw(ax)


def investigate_var_importance(
    X: Any,
    y: Any,
    *,
    num_replicates: int = 5,
    type: str = "splits",
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[OrdinalOptions],
) -> VarImportance:
    """How much of the splits each feature gets, in several models of the data (R: ``investigate_var_importance``). An ordinal response (an ordered pandas
    categorical, or any labels with ``levels``) takes the options of :func:`bart_machine_ordinal` too; its linear covariates and random intercepts are no features.

    The proportions say how the trees use the features, not whether a feature matters: a factor has a
    proportion per level (add them up for the column), and strong features take splits from the others. To ask
    whether a column matters, use ``cov_importance_test``.

    :param type: ``"splits"``, or ``"trees"`` to count the trees that use a feature.
    :param options: as in :func:`bart_machine`, but ``num_trees`` is 20 by default here: few trees make the features compete for the splits."""
    from ._extended import ordinal_problem

    if num_replicates < 2:
        raise ValueError("num_replicates must be at least 2")
    given: dict[str, Any] = {"num_trees": 20, **options}
    ordinal = ordinal_problem(X, y, given, classification, positive_class)
    count_trees = bool(_one_of(type, ("splits", "trees"), "type"))
    if ordinal is not None:
        return VarImportance(*_core.ordinal_replicate_inclusion(*ordinal.args, num_replicates, count_trees, _threads(num_threads), progress))
    problem = _Problem(X, y, classification, positive_class, given)
    return VarImportance(*_core.replicate_inclusion(*problem.args, num_replicates, count_trees, _threads(num_threads), progress))


@dataclass(frozen=True)
class Interactions:
    features: list[str]
    mean: Floats  #: features x features, upper triangle (the rest NaN): how often two features interact, on average over the models
    sd: Floats  #: the standard deviation between the models
    num_replicates: int

    def figure(self, num_var_plot: int = 50) -> _plots.Figure:
        """The pairs that interact most, with their standard errors (R: ``interaction_investigator``)."""
        mean, sd = self.mean.ravel(order="F").tolist(), self.sd.ravel(order="F").tolist()
        return _plots.Figure([_core.figure_interactions(self.features, mean, sd, self.num_replicates, num_var_plot)])

    def plot(self, ax: Any = None, num_var_plot: int = 50) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_var_plot).draw(ax)


def interaction_investigator(
    X: Any,
    y: Any,
    *,
    num_replicates: int = 5,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[OrdinalOptions],
) -> Interactions:
    """How often pairs of features are split on in the same tree, one below the other, in several models of the data (R:
    ``interaction_investigator``). ``num_trees`` is 20 by default here. Ordinal responses are as in :func:`investigate_var_importance`."""
    from ._extended import ordinal_problem

    if num_replicates < 2:
        raise ValueError("num_replicates must be at least 2")
    given: dict[str, Any] = {"num_trees": 20, **options}
    ordinal = ordinal_problem(X, y, given, classification, positive_class)
    if ordinal is not None:
        return Interactions(*_core.ordinal_replicate_interactions(*ordinal.args, num_replicates, _threads(num_threads), progress), num_replicates)
    problem = _Problem(X, y, classification, positive_class, given)
    return Interactions(*_core.replicate_interactions(*problem.args, num_replicates, _threads(num_threads), progress), num_replicates)


@dataclass(frozen=True)
class RmseByNumTrees:
    tree_counts: list[int]  #: the numbers of trees
    rmses: Floats  #: replicates x numbers of trees
    in_sample: bool

    def figure(self) -> _plots.Figure:
        """The average RMSE with its spread for every number of trees (R: ``rmse_by_num_trees``)."""
        return _plots.Figure([_core.figure_rmse_by_num_trees(self.tree_counts, self.rmses.ravel(order="F").tolist(), len(self.rmses), self.in_sample)])

    def plot(self, ax: Any = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure().draw(ax)


def rmse_by_num_trees(  # type: ignore[misc]  # num_trees is one number in the options and several here
    X: Any,
    y: Any,
    num_trees: Sequence[int] = (5, 10, 20, 30, 40, 50, 100, 150, 200),
    *,
    num_replicates: int = 4,
    in_sample: bool = False,
    holdout_share: float = 0.3,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> RmseByNumTrees:
    """The error of regressions with each of several numbers of trees (``num_trees``), on rows that are held out at random or, with ``in_sample``, on
    the training data (R: ``rmse_by_num_trees``)."""
    problem = _Problem(X, y, False, None, options)
    counts = [int(m) for m in num_trees]
    rmses = _core.rmse_by_num_trees(problem.table, problem.y, problem.options, counts, num_replicates, in_sample, holdout_share, _threads(num_threads), progress)
    return RmseByNumTrees(counts, rmses, in_sample)
