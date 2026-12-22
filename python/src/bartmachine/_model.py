from __future__ import annotations

import itertools
import os
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import Any, NamedTuple, TypedDict, Unpack

import numpy as np
from numpy.typing import NDArray

from . import _core
from . import plots as _plots
from ._data import Table, new_table, response, training_table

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
    k: float | None  #: shrinkage of the leaf values: larger is smoother
    q: float | None  #: quantile of the prior of sigma^2 at which the estimate from the data is put (regression)
    nu: float | None  #: degrees of freedom of the prior of sigma^2 (regression)
    mh_prob_steps: Sequence[float] | None  #: how often the sampler tries to grow, prune and change a tree: three weights
    num_chains: int | None  #: independent chains; 0: one per thread. Set it, with seed, for the same model on every machine
    thin: int | None  #: keep every thin-th draw of a chain
    num_cuts: int | None  #: split values from a grid of so many in the range of a column; 0: those of the data
    dispersed_starts: bool | None  #: start the chains from trees drawn from the prior
    change_any_node: bool | None  #: the change step may alter any split and not only the lowest ones
    sample_k: int | bool | None  #: draw the shrinkage along with the trees, k being the start: 1 (True) always, 0 (False) never, -1 (the default) for classification only
    sparse: bool | None  #: learn which predictors to split on (Linero's sparse Dirichlet prior, the default), for many predictors of which few matter
    num_warm_start: int | None  #: so many burn-in iterations build every tree anew from its root, to start from good trees
    factor_orders: int | None  #: split a factor of many levels by so many random orders of its levels; 0: an indicator per level
    use_missing_data: bool | None  #: let the trees send missing values left or right; without it they are an error
    missing_indicators: bool | None  #: with use_missing_data, also add a column that says where each column is missing
    s_sq_y: str | None  #: the estimate for the prior of sigma^2: "mse" of a linear regression, or "var", the variance of y
    sig_sq_est: float | None  #: that estimate itself, on the scale of y
    seed: int | None  #: of the random numbers; without it every fit differs
    cov_prior_vec: Sequence[float] | None  #: a weight per column of the data: how often it is proposed for a split
    interaction_constraints: Sequence[Sequence[int | str]] | None  #: groups of columns (names or numbers from 0) that may interact
    keep_leaf_y_avg: bool | None  #: the kept trees also hold the average response in every leaf (for :meth:`BartMachine.node_table`); changes no draw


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
    if "interaction_constraints" in out:
        out["interaction_constraints"] = [[_column_number(c, names) for c in group] for group in out["interaction_constraints"]]
    return out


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


def _shift_indexes(results: Mapping[str, Floats], by: int) -> dict[str, Floats]:
    """The results with their indexes moved by ``by`` (NaN stays NaN)"""
    return {name: values + by if name in _CONVERGENCE_INDEXES else values for name, values in results.items()}


@dataclass(frozen=True)
class ConvergenceDiagnostics:
    """R's ``bart_machine_convergence_diagnostics()``: R-hat (rank-normalised split), bulk and tail ESS and Geweke z-scores of sigma^2
    (regression), k (if sampled), the number of leaves and f(x) at rows of the training data, with the flags. ``print()`` shows R's text.

    :attr:`results` has an entry per result under R's names: per quantity (sigma^2, k, number of leaves, then the rows) ``quantity`` (0 sigma^2,
    1 k, 2 number of leaves, 3 f(x)), ``row`` (the row number from 0; NaN but for f(x)), ``rhat``, ``ess_bulk``, ``ess_tail``, ``flag``,
    ``geweke_z_max``, ``geweke_flag``, ``geweke_z`` (quantities x chains); and ``max_rhat``, ``converged``, ``num_chains``, ``draws_per_chain``,
    ``thin``, ``draws_per_chain_f``, ``chains_f`` (the chains used for f(x), from 0), ``rows`` (from 0), ``rhat_threshold``, ``geweke_frac``,
    ``geweke_z_threshold``, ``dispersed_starts``, ``classification``. NaN is R's NA. The printed text numbers the rows from 1, as R's does."""

    results: dict[str, Floats]

    def text(self, max_rows_shown: int = 10) -> str:
        """R's ``print()`` of the diagnostics, line for line (its row numbers are from 1, as R's); ``max_rows_shown``: rows of f(x) named among
        those flagged."""
        return _core.convergence_text(list(_shift_indexes(self.results, 1).items()), int(max_rows_shown))

    def __str__(self) -> str:
        return self.text()

    def __getitem__(self, name: str) -> Floats:
        return self.results[name]


class BartMachine:
    """A fitted model, made by :func:`fit`, :func:`load` or :func:`from_bytes`.

    It cannot be changed and can be used by several threads at once. New data, ``X`` in the methods, are a DataFrame or a dict with the columns of
    the training data by name, in any order, or a matrix with the same columns in the same order. Models can be pickled and copied."""

    def __init__(self, core: _core.BartModel, classes: Sequence[Any] | None = None) -> None:
        if classes is not None:
            if not core.classification:
                raise ValueError("a regression has no classes")
            if len(classes) != 2 or classes[0] == classes[1]:
                raise ValueError("classes must be two different labels")
        self._core = core
        self._classes: tuple[Any, Any] | None = None if classes is None else (classes[0], classes[1])

    def __repr__(self) -> str:
        kind = "classification" if self.classification else "regression"
        return f"<bartmachine.BartMachine: {kind}, {self.num_trees} trees, {self.num_samples} draws, {len(self.features)} features>"

    def __str__(self) -> str:
        return self.summary()

    def summary(self, labels: Sequence[Any] | None = None, prob_rule: float = 0.5) -> str:
        """R's ``summary()`` (and ``print()``) of the model, line for line: the settings, the size of the training data, the time it took, sigma^2
        before and after, the split R-hat, and the in-sample errors with the tests of the residuals or, for classification, the confusion matrix.
        ``print(model)`` shows it. A loaded model has no in-sample information, as in R.

        :param labels: for classification, the names of the class whose probability is predicted and of the other (R's levels coded 1 and 0); by
            default :attr:`classes` (second, then first), or "1" and "0" if the model was loaded without them.
        :param prob_rule: the class is predicted where its probability is above this, for the confusion matrix (R's ``prob_rule_class``)."""
        if labels is None:
            names = [] if self._classes is None or not self.classification else [_label(self._classes[1]), _label(self._classes[0])]
        else:
            names = [_label(v) for v in labels]
            if len(names) != 2:
                raise ValueError("labels must be the names of the two classes: that whose probability is predicted, then the other")
        return self._core.summary(names, float(prob_rule))

    def __reduce__(self) -> tuple[Any, ...]:
        return from_bytes, (self.to_bytes(), self._classes)

    # ---- What is in it

    @property
    def classification(self) -> bool:
        return self._core.classification

    @property
    def classes(self) -> tuple[Any, Any] | None:
        """The labels of the two classes; :meth:`predict` gives the probability of the second. None for a regression, and for a model that was
        loaded without them."""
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

    @property
    def sigsqs(self) -> Floats:
        """The draws of sigma^2, the variance of the errors (regression; empty for classification)."""
        return self._core.sigsqs

    def split_counts(self) -> Ints:
        """The number of splits on each feature in each draw: ``num_samples`` x features."""
        return self._core.split_counts()

    def inclusion_proportions(self) -> dict[str, float]:
        """The share of all splits that are on each feature, a measure of its importance."""
        counts = self._core.split_counts().sum(axis=0, dtype=np.float64)
        with np.errstate(invalid="ignore"):  # NaN if no tree has a split
            return dict(zip(self.features, (counts / counts.sum()).tolist()))

    def interaction_counts(self) -> Ints:
        """How many trees split on one feature below a split on the other: features x features, upper triangle."""
        return self._core.interaction_counts()

    def convergence(self) -> Convergence:
        """Whether the chains agree and how many independent draws they are worth."""
        return Convergence(*self._core.convergence())

    def convergence_diagnostics(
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

        :param X: the training data, needed to check f(x) at its rows (a model does not keep them); without it f(x) is not checked.
        :param num_rows: so many evenly spaced rows of X to check (R's default 50, and 0 without X).
        :param rows: the row numbers to check instead, from 0 (as in the results; the printed text numbers them from 1, as R's)."""
        table, n = (None, 0) if X is None else self._table(X)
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
        out = self._core.convergence_diagnostics(table, n, count, chosen, float(rhat_threshold), float(geweke_frac1), float(geweke_frac2),
                                                 float(geweke_z_threshold), _threads(num_threads))
        return ConvergenceDiagnostics(_shift_indexes(dict(out), -1))

    def leaves(self, X: Any) -> Ints:
        """The leaf that every row reaches in every tree, by its position in the tree (the ``node`` of :meth:`node_table`, from 0 at the root):
        rows x ``num_samples`` x ``num_trees``."""
        return self._core.leaves(*self._table(X))

    def same_leaf(self, X_train: Any, X_new: Any = None) -> NDArray[np.bool_]:
        """R's ``node_prediction_training_data_indices()``: True where a row of X_new (by default the training data) and a training row reach
        the same leaf of a tree, new rows x ``num_samples`` x ``num_trees`` x training rows. X_train must be the data the model was fitted to,
        which a model does not keep."""
        training, n = self._table(X_train)
        other, m = (None, 0) if X_new is None else self._table(X_new)
        return self._core.same_leaf(training, n, other, m).view(np.bool_)

    def projection_weights(self, X_train: Any, X_new: Any = None, *, num_threads: int | None = None) -> Floats:
        """R's ``get_projection_weights()``: the weight of every training row in the prediction at every row of X_new (by default the training
        data), new rows x training rows. X_train must be the data the model was fitted to."""
        training, n = self._table(X_train)
        other, m = (None, 0) if X_new is None else self._table(X_new)
        return self._core.projection_weights(training, n, other, m, _threads(num_threads))

    def node_table(self, sample: int = 0, X_train: Any = None) -> dict[str, Floats]:
        """R's ``extract_raw_node_data()`` of posterior sample ``sample`` (from 0): a row per node, the trees in order and the nodes of a tree
        root first, as columns ``tree`` (from 0), ``node`` (the position in the tree, from 0 at the root), ``depth`` (0 at the root),
        ``is_leaf``, ``left`` (the node of the left daughter, NaN for a leaf; the right is the next), ``split_feature`` (from 0, in
        :attr:`features`; NaN for a leaf), ``split_value``, ``missing_right``, ``leaf_value``, ``num_records``, ``y_avg``, ``posterior_mean``,
        ``posterior_variance`` (NaN where not defined). With X_train, the data the model was fitted to, the numbers of records and the posterior
        moments of the leaves (the mean needs ``keep_leaf_y_avg``)."""
        training, n = (None, 0) if X_train is None else self._table(X_train)
        return self._core.node_table(training, n, int(sample))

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

    def plot_error_assumptions(self, X: Any, y: Any, *, against: str = "fitted", num_threads: int | None = None) -> Any:
        """Draws :func:`bartmachine.plots.error_assumptions` and returns the matplotlib figure."""
        return _plots.error_assumptions(self, X, y, against=against, num_threads=num_threads).draw()

    def plot_convergence_diagnostics(self, plots: Sequence[str] = ("sigsqs", "mh_acceptance", "num_nodes", "tree_depths")) -> Any:
        """Draws :func:`bartmachine.plots.convergence_diagnostics` and returns the matplotlib figure."""
        return _plots.convergence_diagnostics(self, plots).draw()

    def plot_y_vs_yhat(
        self, X: Any, y: Any, *, intervals: str | None = None, conf_level: float = 0.95, in_sample: bool = True, ax: Any = None,
        num_threads: int | None = None,
    ) -> Any:
        """Draws :func:`bartmachine.plots.y_vs_yhat` and returns the matplotlib figure."""
        return _plots.y_vs_yhat(self, X, y, intervals=intervals, conf_level=conf_level, in_sample=in_sample, num_threads=num_threads).draw(ax)

    def plot_sigsqs_histogram(self, *, conf_level: float = 0.95, sigma: bool = False, ax: Any = None) -> Any:
        """Draws :func:`bartmachine.plots.sigsqs_histogram` and returns the matplotlib figure."""
        return _plots.sigsqs_histogram(self, conf_level=conf_level, sigma=sigma).draw(ax)

    def plot_partial_dependence(
        self, X: Any, feature: int | str, values: Sequence[float] | Floats, *, conf_level: float = 0.95, ax: Any = None, num_threads: int | None = None
    ) -> Any:
        """Draws :func:`bartmachine.plots.partial_dependence` and returns the matplotlib figure."""
        return _plots.partial_dependence(self, X, feature, values, conf_level=conf_level, num_threads=num_threads).draw(ax)

    # ---- Predictions

    def _table(self, X: Any) -> tuple[Table, int]:
        return new_table(X, self._core.columns)

    def predict(self, X: Any, *, num_threads: int | None = None) -> Floats:
        """The posterior mean at each row: of the response or, for classification, of the probability of ``classes[1]``."""
        return self._core.predict(*self._table(X), _threads(num_threads))

    def predict_class(self, X: Any, *, prob_rule: float = 0.5, num_threads: int | None = None) -> NDArray[Any]:
        """The label of each row: ``classes[1]`` where its probability is above ``prob_rule`` (R's ``prob_rule_class``)."""
        if not self.classification:
            raise ValueError("the model is a regression")
        if self._classes is None:
            raise ValueError("the model was loaded without the labels of its classes: give them to load() or from_bytes()")
        labels: NDArray[Any] = np.array(self._classes)[(self.predict(X, num_threads=num_threads) > prob_rule).astype(int)]
        return labels

    def posterior(self, X: Any, *, num_threads: int | None = None) -> Floats:
        """Every posterior draw of f, or of the probability: rows x ``num_samples``."""
        return self._core.posterior(*self._table(X), _threads(num_threads))

    def credible_intervals(self, X: Any, *, conf_level: float = 0.95, num_threads: int | None = None) -> Floats:
        """The ends of central intervals for f, or for the probability: rows x 2."""
        return self._core.credible_intervals(*self._table(X), conf_level, _threads(num_threads))

    def prediction_intervals(self, X: Any, *, conf_level: float = 0.95, num_draws_per_row: int = 0, num_threads: int | None = None) -> Floats:
        """The ends of central intervals for a new response at each row: rows x 2 (regression). They are the exact quantiles of the posterior
        predictive distribution or, with ``num_draws_per_row``, those of so many simulated responses."""
        return self._core.prediction_intervals(*self._table(X), conf_level, num_draws_per_row, _threads(num_threads))

    def partial_dependence(self, X: Any, feature: int | str, values: Sequence[float] | Floats, *, num_threads: int | None = None) -> Floats:
        """The average prediction over the rows of X if the feature (a name or number of :attr:`features`) had each of the values in all of them:
        values x ``num_samples``, so that quantiles over a row give an interval. For classification on the probit scale."""
        number = _column_number(feature, self.features, "feature")
        return self._core.partial_dependence(*self._table(X), number, [float(v) for v in values], _threads(num_threads))

    # ---- Files

    def to_bytes(self, version: int = 2) -> bytes:
        """The model in the engine's format, which its versions for all languages read. It has neither the training data nor the labels of
        the classes.

        :param version: of the format: 2 (the default) has compact trees; 1 is the layout of bartMachine 2.2, for programs that read only
            that. Every version of this package reads both."""
        return self._core.serialize(int(version))

    def save(self, path: str | os.PathLike[str], version: int = 2) -> None:
        """Writes :meth:`to_bytes` (of that version) to a file. Note the labels of the classes, which the file does not hold, and give them to
        :func:`load`; pickle keeps them."""
        Path(path).write_bytes(self.to_bytes(version))


def _label(value: Any) -> str:
    """A class as R prints its level: 1 and not 1.0"""
    if isinstance(value, (float, np.floating)) and float(value).is_integer():
        return str(int(value))
    return str(value)


def from_bytes(data: bytes, classes: Sequence[Any] | None = None) -> Any:
    """A model from the bytes of a model file, of any kind: a :class:`BartMachine` for a regression or classification (version 1 or 2 of the
    format), a :class:`MulticlassModel` for three or more classes, else the class of its kind (:class:`CausalModel`, :class:`SurvivalModel`,
    :class:`RecurrentModel`, :class:`HurdleModel`).
    classes: the two labels of a classification, the one whose probability is predicted last."""
    from ._multiclass import MulticlassModel, is_multiclass_kind
    from ._wrappers import _wrapper_from_bytes, is_wrapper_kind

    if is_multiclass_kind(data):
        if classes is not None:
            raise ValueError("a multiclass model holds the labels of its classes")
        return MulticlassModel.from_bytes(data)
    if is_wrapper_kind(data):
        if classes is not None:
            raise ValueError("only a classification has classes")
        return _wrapper_from_bytes(data)
    return BartMachine(_core.BartModel.deserialize(data), classes)


def load(path: str | os.PathLike[str], classes: Sequence[Any] | None = None) -> Any:
    """A model from a file that :meth:`BartMachine.save` (or the ``save`` of a model of another kind), this engine in another language or
    R's ``bart_machine_save()`` wrote, of any kind, as :func:`from_bytes`. classes: as in :func:`from_bytes`."""
    return from_bytes(Path(path).read_bytes(), classes)


def fit(
    X: Any,
    y: Any,
    *,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> Any:
    """Fits a BART model: a :class:`BartMachine` or, if y has more than two classes, a :class:`MulticlassModel` (as :func:`fit_multiclass`, whose
    options it then takes too).

    :param X: the predictors: a numeric matrix, whose columns are then called x1, x2, ..., a pandas DataFrame, or a dict of columns. Columns of
        texts and categoricals are factors. NaN, None and pandas's NA are missing values, which need ``use_missing_data=True``.
    :param y: the response: numbers for a regression; texts, booleans or a categorical with two values for a classification.
    :param classification: whether numbers in y are classes. By default the type of y decides.
    :param positive_class: the class whose probability is predicted. By default the second of the two in sorted order.
    :param num_threads: by default as many as there are processors.
    :param progress: called now and then with the share of the work that is done; if it returns False, :class:`Interrupted` is raised.
    :param options: see :class:`Options`.

    Ctrl+C stops the fit, as every long call of this package, with KeyboardInterrupt. The same data, options, ``seed`` and ``num_chains`` give the same model
    on every machine and for any number of threads."""
    from ._multiclass import MULTICLASS_OPTIONS, fit_multiclass, is_multiclass

    given: dict[str, Any] = dict(options)
    if is_multiclass(y, classification, positive_class):
        return fit_multiclass(X, y, num_threads=num_threads, progress=progress, **given)
    for name in MULTICLASS_OPTIONS:
        if given.get(name) is not None:
            raise TypeError(f"{name} is an option of models of three or more classes, and y has fewer")
        given.pop(name, None)
    problem = _Problem(X, y, classification, positive_class, given)
    return BartMachine(_core.BartModel.fit(*problem.args, _threads(num_threads), progress), problem.classes)


def fit_array(
    X: Any,
    y: Any,
    num_models: int = 10,
    *,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> list[BartMachine]:
    """R's ``bartMachineArr(bartMachine(X, y, ...), R = num_models)``: the model that :func:`fit` gives and ``num_models - 1`` more of the same data
    and options with other trees (the engine's replicates, whose seeds follow from ``seed``), bit for bit. :func:`average_prediction` averages
    their predictions as R's ``predict()`` of a ``bartMachineArr``. ``progress`` is called for the first model, then for the others."""
    if num_models < 1:
        raise ValueError("num_models must be at least 1")
    problem = _Problem(X, y, classification, positive_class, dict(options))
    if problem.classes is not None and len(problem.classes) != 2:
        raise ValueError("an array of models is for regressions and classifications of two classes")
    first = BartMachine(_core.BartModel.fit(*problem.args, _threads(num_threads), progress), problem.classes)
    more = _core.BartModel.replicates(*problem.args, num_models - 1, _threads(num_threads), progress) if num_models > 1 else []
    return [first] + [BartMachine(core, problem.classes) for core in more]


def average_prediction(models: Sequence[BartMachine], X: Any, *, num_threads: int | None = None) -> Floats:
    """The average of the predictions of several models at the rows of X, by the engine (R's ``predict()`` of a ``bartMachineArr``): of the
    response or, for classification, of the probability of ``classes[1]``. The models must have the same columns (as models of the same data do)
    and be all regressions or all classifications."""
    models = list(models)
    if not models or not all(isinstance(m, BartMachine) for m in models):
        raise ValueError("give one or more models (BartMachine)")
    table, rows = models[0]._table(X)
    return _core.average_prediction([m._core for m in models], table, rows, _threads(num_threads))


def regression_errors(y: Any, prediction: Any) -> dict[str, float]:
    """The errors of predictions of y, by the engine, with the bits of R's (the in-sample errors of a model, ``k_fold_cv``): ``L1_err`` (the sum of
    the absolute errors), ``L2_err`` (the sum of their squares), ``rmse`` and ``PseudoRsq`` (1 - L2 / the sum of squares of y around its mean)."""
    l1, l2, rmse, rsq = _core.regression_errors(_numbers(y, "y"), _numbers(prediction, "prediction"))
    return {"L1_err": l1, "L2_err": l2, "rmse": rmse, "PseudoRsq": rsq}


def classification_errors(y: Any, prob: Any, prob_rule: float = 0.5) -> dict[str, Any]:
    """The errors of the probabilities of a class, by the engine, with the bits of R's (``k_fold_cv``, the confusion matrix of a model).

    :param y: True (or 1) where the row is of the class whose probability ``prob`` is, False (0) otherwise.
    :param prob_rule: the class is predicted where its probability is above this (R's ``prob_rule_class``).
    :returns: ``counts`` (2 x 2, actual by predicted, that class first), ``misclassification_error`` (the share), ``brier_score`` and ``log_loss``."""
    actual = _numbers(y, "y")
    if not np.isin(actual, (0.0, 1.0)).all():
        raise ValueError("y must be 1 (or True) for the class of the probabilities and 0 (False) otherwise")
    counts, (misclassified, brier, log_loss) = _core.classification_errors(actual, _numbers(prob, "prob"), float(prob_rule))
    return {"counts": counts, "misclassification_error": misclassified, "brier_score": brier, "log_loss": log_loss}


def _numbers(x: Any, name: str) -> Floats:
    out = np.asarray(x, dtype=np.float64)
    if out.ndim != 1:
        raise ValueError(f"{name} must be a vector")
    return out


@dataclass(frozen=True)
class CrossValidation:
    points: list[dict[str, float]]  #: the combinations of hyperparameters
    predictions: Floats  #: rows x points: the predictions of models that did not see the row


def cross_validate(
    X: Any,
    y: Any,
    grid: Mapping[str, Sequence[float]] | Sequence[Mapping[str, float]] | None = None,
    *,
    num_folds: int = 5,
    folds: Sequence[int] | NDArray[Any] | None = None,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> CrossValidation:
    """Out-of-fold predictions for every combination of values of hyperparameters, for a comparison by any loss.

    :param grid: lists of values for any of ``k``, ``q``, ``nu``, ``alpha`` and ``num_trees``, whose every combination is a point (the first
        name varies slowest), or a list of points, each a dict of such values (e.g. to pair ``nu`` and ``q``, as R's ``nu_q_cvs``); the others are as
        in the options.
    :param folds: the fold, 0, ..., ``num_folds`` - 1, of every row; by default at random."""
    problem = _Problem(X, y, classification, positive_class, options)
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
    fold = [] if folds is None else [int(f) for f in folds]
    if folds is not None and not fold:
        raise ValueError("folds is empty")
    if any(not 0 <= f < num_folds for f in fold):
        raise ValueError("fold must be 0, ..., num_folds - 1")
    fold = [f + 1 for f in fold]  # the engine numbers the folds from 1
    predictions = _core.cross_validate(*problem.args, columns, len(points), fold, num_folds, _threads(num_threads), progress)
    return CrossValidation(points, predictions)


@dataclass(frozen=True)
class PermutationTest:
    fit: float  #: of the model to its training data: the pseudo R^2 or, for classification, the share misclassified
    permuted_fits: Floats  #: of the models of permuted data
    p_value: float  #: (b + 1) / (number of permutations + 1), where b of them fit at least as well
    classification: bool = False
    num_rows: int = 0  #: of the data
    columns: tuple[str, ...] = ()  #: the columns that were tested; none: all, by permuting the response

    def figure(self, title: str | None = None) -> _plots.Figure:
        """The fits of the permuted models and that of the model (R: ``cov_importance_test``)."""
        if title is None:
            title = "bartMachine omnibus test for covariate importance" if not self.columns else "bartMachine test for importance of covariate(s)"
        fits = self.permuted_fits.tolist()
        return _plots.Figure([_core.figure_permutation_test(self.fit, fits, self.p_value, self.classification, self.num_rows, title)])

    def plot(self, ax: Any = None, title: str | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(title).draw(ax)


def permutation_test(
    X: Any,
    y: Any,
    columns: Sequence[int | str] | int | str | None = None,
    *,
    num_permutations: int = 100,
    stop_alpha: float | None = None,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> PermutationTest:
    """Tests whether columns of the data matter for the response, given the others: their rows are permuted together. Without columns the response
    is permuted, which tests all of them.

    :param stop_alpha: R's ``stop_alpha``: stop early once so many permutations fit at least as well that the p-value cannot fall below it
        (the sequential p-value of Besag and Clifford 1991); ``permuted_fits`` is shorter then. None: all permutations."""
    problem = _Problem(X, y, classification, positive_class, options)
    which = [] if columns is None else [columns] if isinstance(columns, (int, str, np.integer)) else list(columns)
    if columns is not None and not which:
        raise ValueError("columns is empty: leave it out to test all columns")
    numbers = [_column_number(c, problem.names) for c in which]
    stop_after = 0 if stop_alpha is None else _core.permutation_stop_after(float(stop_alpha), int(num_permutations))
    result = _core.permutation_test(*problem.args, numbers, num_permutations, _threads(num_threads), progress, stop_after)
    return PermutationTest(*result, problem.classes is not None, len(problem.y), tuple(problem.names[j] for j in numbers))


def ols_residuals(X: Any, y: Any) -> Floats:
    """The residuals of the least-squares regression of y on the model matrix of X (:func:`model_matrix`), as R's ``linearity_test()`` takes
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
    omnibus :func:`permutation_test`. A regression only; neither X nor y may have missing values.

    The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage),
    and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random
    sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not
    (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire
    2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the
    leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5%
    in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.

    :param stop_alpha: as in :func:`permutation_test`: stop early once so many null draws fit at least as well that the p-value cannot fall
        below it; ``permuted_fits`` is shorter then. None: all draws.
    """
    problem = _Problem(X, y, False, None, options)
    stop_after = 0 if stop_alpha is None else _core.permutation_stop_after(float(stop_alpha), int(num_permutations))
    table, response, _, given = problem.args
    result = _core.linearity_test(table, response, given, num_permutations, _threads(num_threads), progress, stop_after)
    return PermutationTest(*result, False, len(problem.y), ())


def model_matrix(X: Any, *, classification: bool = False, **options: Unpack[Options]) -> tuple[Floats, list[str]]:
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

    def figure(self, num_plot: int | None = None) -> _plots.Figure:
        """The shares of the features with what they must exceed, by the local and by the global rules (R: ``var_selection_by_permute``).
        num_plot: only so many of the features with the largest shares."""
        features = list(self.inclusion_proportions)
        chosen = [[features.index(name) for name in rule] for rule in (self.local, self.global_max, self.global_se)]
        return _plots.Figure([
            _core.figure_variable_selection(
                features, list(self.inclusion_proportions.values()), chosen[0], chosen[1], chosen[2], list(self.local_cutoffs.values()), self.global_max_cutoff,
                list(self.global_se_cutoffs.values()), len(features) if num_plot is None else num_plot,
            )
        ])

    def plot(self, num_plot: int | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_plot).draw()


def select_variables(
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
    options: Options | None = None,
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
    false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter."""
    problem = _Problem(X, y, classification, positive_class, options or {})
    features, inclusion, local, global_max, global_se, local_cutoff, global_max_cutoff, global_se_cutoff = _core.select_variables(
        *problem.args, num_replicates, num_permutations, num_trees, alpha, _threads(num_threads), progress
    )
    names = [[features[j] for j in rule] for rule in (local, global_max, global_se)]
    return SelectedVariables(
        dict(zip(features, inclusion.tolist())), names[0], names[1], names[2], dict(zip(features, local_cutoff.tolist())), global_max_cutoff,
        dict(zip(features, global_se_cutoff.tolist())),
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

    def figure(self, num_plot: int | None = None) -> _plots.Figure:
        """The average shares with their standard errors, largest first (R: ``investigate_var_importance``)."""
        count = len(self.features) if num_plot is None else num_plot
        return _plots.Figure([
            _core.figure_var_importance(self.features, list(self.mean.values()), list(self.sd.values()), len(self.proportions), count)
        ])

    def plot(self, ax: Any = None, num_plot: int | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_plot).draw(ax)


def var_importance(
    X: Any,
    y: Any,
    *,
    num_replicates: int = 5,
    count_trees: bool = False,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> VarImportance:
    """How much of the splits each feature gets, in several models of the data (R: ``investigate_var_importance``).

    :param count_trees: count the trees that use a feature and not its splits.
    :param options: as in :func:`fit`, but ``num_trees`` is 20 by default here: few trees make the features compete for the splits."""
    problem = _Problem(X, y, classification, positive_class, {"num_trees": 20, **options})
    if num_replicates < 2:
        raise ValueError("num_replicates must be at least 2")
    return VarImportance(*_core.replicate_inclusion(*problem.args, num_replicates, count_trees, _threads(num_threads), progress))


@dataclass(frozen=True)
class Interactions:
    features: list[str]
    mean: Floats  #: features x features, upper triangle (the rest NaN): how often two features interact, on average over the models
    sd: Floats  #: the standard deviation between the models
    num_replicates: int

    def figure(self, num_plot: int = 50) -> _plots.Figure:
        """The pairs that interact most, with their standard errors (R: ``interaction_investigator``)."""
        mean, sd = self.mean.ravel(order="F").tolist(), self.sd.ravel(order="F").tolist()
        return _plots.Figure([_core.figure_interactions(self.features, mean, sd, self.num_replicates, num_plot)])

    def plot(self, ax: Any = None, num_plot: int = 50) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_plot).draw(ax)


def interactions(
    X: Any,
    y: Any,
    *,
    num_replicates: int = 5,
    classification: bool | None = None,
    positive_class: Any = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> Interactions:
    """How often pairs of features are split on in the same tree, one below the other, in several models of the data (R:
    ``interaction_investigator``). ``num_trees`` is 20 by default here."""
    problem = _Problem(X, y, classification, positive_class, {"num_trees": 20, **options})
    if num_replicates < 2:
        raise ValueError("num_replicates must be at least 2")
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


def rmse_by_num_trees(
    X: Any,
    y: Any,
    tree_counts: Sequence[int] = (5, 10, 20, 30, 40, 50, 100, 150, 200),
    *,
    num_replicates: int = 4,
    in_sample: bool = False,
    holdout_share: float = 0.3,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> RmseByNumTrees:
    """The error of regressions with each of several numbers of trees (``tree_counts``), on rows that are held out at random or, with ``in_sample``, on
    the training data (R: ``rmse_by_num_trees``)."""
    if options.get("num_trees") is not None:
        raise ValueError("the numbers of trees are given as tree_counts, not as the option num_trees")
    problem = _Problem(X, y, False, None, options)
    counts = [int(m) for m in tree_counts]
    rmses = _core.rmse_by_num_trees(problem.table, problem.y, problem.options, counts, num_replicates, in_sample, holdout_share, _threads(num_threads), progress)
    return RmseByNumTrees(counts, rmses, in_sample)
