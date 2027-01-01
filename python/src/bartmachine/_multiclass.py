"""Classification with three or more classes (engine 2.3.0; R's bartMachine() with a factor of more than two levels): BART for each class, by one of
three methods, whose file holds the labels of the classes."""
from __future__ import annotations

import os
import sys
from collections.abc import Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Unpack

import numpy as np
from numpy.typing import NDArray

from . import _core
from . import plots as _plots
from ._background import BartMachineBuild, refuse_in_background
from ._checks import summary_values_of
from ._data import _missing, new_table, training_table
from ._model import (
    ConvergenceDiagnostics, Options, PartialDependence, Progress, _both_given, _diagnose, _known_labels, _one_of, _options, _pd_plot, _say, _threads, _warn_of_new_data,
)
from ._model_checks import ModelChecks

Floats = NDArray[np.float64]
Results = dict[str, Floats]

METHODS = ("sequential", "probit_independent", "probit", "logit")
#: The options of multiclass models besides those of :class:`bartmachine.Options`
MULTICLASS_OPTIONS = ("multiclass_method", "class_order", "reference_class", "gamma_variance", "phi_df", "phi_scale", "num_mc")


def _labels_of(y: Any) -> tuple[NDArray[Any], list[Any]] | None:
    """The values of y and its sorted classes (numbers by value, texts by their bytes), or None if y cannot be classes"""
    pd = sys.modules.get("pandas")
    if pd is not None and isinstance(y, pd.Series) and isinstance(y.dtype, pd.CategoricalDtype):
        values = y.astype(object).to_numpy()
    else:
        values = np.asarray(y)
    if values.ndim != 1:
        raise ValueError("y must have one dimension")
    if values.dtype.kind == "O" and _missing(values).any():
        raise ValueError("the response has missing values")
    if values.dtype.kind == "f" and np.isnan(values).any():
        raise ValueError("the response has missing values")
    distinct = set(values.tolist())
    if all(isinstance(v, str) for v in distinct):
        return values, sorted(distinct)  # code points: the order of the bytes in UTF-8
    if all(isinstance(v, (bool, int, float, np.integer, np.floating)) for v in distinct):
        return values, sorted(distinct)
    raise TypeError("the classes must be all texts or all numbers")


def is_multiclass(y: Any, classification: bool | None, positive_class: Any) -> bool:
    """Whether y makes a model of three or more classes: classes (by its type or classification) with more than two values"""
    if classification is False or positive_class is not None:
        return False
    found = _labels_of(y)
    if found is None:
        return False
    values, labels = found
    numeric = values.dtype.kind in "iuf" or (values.dtype.kind == "O" and not all(isinstance(v, str) for v in labels))
    if numeric and not classification:
        return False
    return len(labels) > 2


def _text(label: Any) -> str:
    if isinstance(label, (np.integer, int)) and not isinstance(label, bool):
        return str(int(label))
    if isinstance(label, (np.floating, float)):
        return repr(float(label))
    return str(label)


@dataclass(frozen=True)
class MulticlassImportance:
    """Of :meth:`MulticlassModel.investigate_var_importance`"""

    features: list[str]
    forests: list[str]  #: the class of every forest; for the sequential method "<class> vs later"
    by_forest: Floats  #: forests x features: the share of each feature in every forest
    means: Floats  #: of ``by_forest`` over the forests

    @property
    def mean(self) -> dict[str, float]:
        """The average share of each feature over the forests."""
        return dict(zip(self.features, self.means.tolist()))

    def figure(self, num_var_plot: int | None = None) -> _plots.Figure:
        """The average shares, largest first (R: ``investigate_var_importance``)."""
        return _plots.Figure([_core.figure_multiclass_var_importance(self.features, self.means.tolist(), len(self.features) if num_var_plot is None else num_var_plot)])

    def plot(self, ax: Any = None, num_var_plot: int | None = None) -> Any:
        """Draws :meth:`figure` with matplotlib and returns its figure."""
        return self.figure(num_var_plot).draw(ax)


class MulticlassModel(ModelChecks):
    """A model of three or more classes, made by :func:`bart_machine_multiclass`, :func:`bartmachine.bart_machine` (with more than two classes in y),
    :func:`bartmachine.bart_machine_load` or :func:`bartmachine.from_bytes`. It cannot be changed, and can be pickled and copied. The file holds the labels of the
    classes as texts, so a loaded model has them. New data are as for :class:`bartmachine.BartMachine`."""

    def __init__(self, core: _core.Multiclass, labels: Sequence[Any] | None = None) -> None:
        self._core = core
        self._labels = list(core.class_labels) if labels is None else list(labels)

    def __repr__(self) -> str:
        return f"<bartmachine.MulticlassModel: {self.method}, {self.num_classes} classes, {self.num_trees} trees, {self.num_samples} draws, {len(self.features)} features>"

    def __str__(self) -> str:
        return self.summary()

    def _labels_of_checks(self) -> Sequence[Any] | None:
        return self._labels

    def _codes(self, y: Any) -> NDArray[np.int32]:
        index = {label: k for k, label in enumerate(self._labels)}
        texts = {_text(label): k for k, label in enumerate(self._labels)}
        try:
            return np.array([index[v] if v in index else texts[_text(v)] for v in np.asarray(y).tolist()], dtype=np.int32)
        except KeyError as e:
            raise ValueError(f"{e.args[0]!r} is not a class of the model") from None

    def _held_out(self, new_data: Any, new_y: Any, num_threads: int | None) -> list[tuple[str, Floats]] | None:
        if not _both_given(new_data, new_y):
            return None
        return self._core.held_out_errors(*self._table(new_data), self._codes(new_y), _threads(num_threads))

    def summary(self, *, new_data: Any = None, new_y: Any = None, num_threads: int | None = None) -> str:
        """R's ``summary()`` (and ``print()``) of the model, line for line: the method, the order of the classes or the reference class and the mean
        covariance of the utilities, the size of the training data, the time it took and the in-sample confusion matrix. ``print(model)`` shows it.
        A loaded model has no in-sample information, as in R.

        :param new_data: rows that the model was not fitted to, for the held-out share misclassified and multiclass Brier score, as in R.
        :param new_y: their classes."""
        held_out = self._held_out(new_data, new_y, num_threads)
        return self._core.summary() if held_out is None else _core.summary_with_held_out(self._core.summary(), held_out)

    def summary_values(self, *, new_data: Any = None, new_y: Any = None, num_threads: int | None = None) -> dict[str, Any]:
        """The numbers of :meth:`summary` by R's names (the list that R's ``summary()`` returns): ``version``, ``pred_type``, ``multiclass_method``, ``classes``,
        ``n``, ``num_trees``, ``num_burn_in``, ``num_samples``, ``time_to_build`` (seconds) and, of a model that was not loaded, ``confusion_matrix``
        ((classes + 1) x (classes + 1): actual by predicted, the shares of errors in the margins). NaN: a loaded model does not know it.
        With ``new_data`` and ``new_y`` also ``held_out_n``, ``held_out_misclassification_error`` and ``held_out_brier_score``."""
        out = summary_values_of(self._core.summary_values() + (self._held_out(new_data, new_y, num_threads) or []), _core.engine_version, "multiclass")
        return {**out, "multiclass_method": self.method, "classes": self.classes}

    def __reduce__(self) -> tuple[Any, ...]:
        return _from_bytes_with_labels, (self.to_bytes(), self._labels)

    @classmethod
    def from_bytes(cls, data: bytes) -> MulticlassModel:
        """A model from :meth:`to_bytes` or a multiclass file of R's ``bart_machine_save()``; a model of another kind is refused."""
        return cls(_core.Multiclass.deserialize(data))

    # ---- What is in it

    @property
    def kind(self) -> str:
        """``"multiclass_sequential"``, ``"multiclass_probit_independent"``, ``"multiclass_probit"`` or ``"multiclass_logit"``."""
        return _core.kind_name(self._core.kind)

    @property
    def method(self) -> str:
        """``"sequential"``, ``"probit_independent"``, ``"probit"`` or ``"logit"``."""
        return METHODS[self._core.method]

    @property
    def classes(self) -> list[Any]:
        """The labels of the classes, in the order of the columns of the probabilities: those of the fit (sorted), or the texts the file holds."""
        return list(self._labels)

    @property
    def num_classes(self) -> int:
        return self._core.num_classes

    @property
    def num_samples(self) -> int:
        return self._core.num_samples

    @property
    def num_trees(self) -> int:
        """The trees of every forest."""
        return self._core.num_trees

    @property
    def columns(self) -> dict[str, list[str] | None]:
        return dict(self._core.columns)

    @property
    def features(self) -> list[str]:
        return self._core.features

    @property
    def class_order(self) -> list[Any]:
        """The class of every forest, then the last class: for the sequential method the order of the binary models; for the probit the classes of the
        utilities, then the reference class; for probit_independent and logit the class of every forest."""
        return [self._labels[c] for c in self._core.class_order]

    @property
    def reference_class(self) -> Any:
        """The class whose utility is 0 (the probit method); None for the others."""
        code = self._core.reference_class
        return None if code < 0 else self._labels[code]

    def fit_results(self) -> Results:
        """What only fitting gives (empty after loading): ``p_hat_train`` (rows x classes), the in-sample errors ``counts`` (classes x classes,
        actual by predicted), ``misclassified``, ``brier``, ``log_loss``, ``num_leaves_<f>`` per forest ((iterations + 1) x chains) and, for the
        probit, ``sigma22``."""
        return {name: values for name, values in self._core.fit_results()}

    def covariances(self) -> Floats:
        """The probit method: the covariance of the utilities in every kept draw, (classes - 1) x (classes - 1) x ``num_samples``, in the order
        of :attr:`class_order`; empty for the others."""
        return self._core.covariances()

    def investigate_var_importance(self, *, type: str = "splits") -> MulticlassImportance:
        """How much of the splits of every forest each feature gets, and the average over the forests (R: ``investigate_var_importance()`` of a multiclass
        model). R fits no other models here, unlike :func:`bartmachine.investigate_var_importance`, so there is no standard deviation.

        :param type: ``"splits"``, or ``"trees"`` to count the trees that use a feature."""
        r = dict(self._core.inclusion(bool(_one_of(type, ("splits", "trees"), "type"))))
        later = " vs later" if self.method == "sequential" else ""
        forests = [self._core.class_labels[int(c)] + later for c in r["forest_class"]]
        return MulticlassImportance(self.features, forests, r["by_forest"], r["mean"])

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
        """R's ``bart_machine_convergence_diagnostics()`` of the number of leaves of every forest and of the probability of every class at rows of the
        training data; ``print()`` of the result is R's text. The arguments are those of :meth:`bartmachine.BartMachine.bart_machine_convergence_diagnostics`. A
        loaded model has no record of its chains, which is an error."""
        return ConvergenceDiagnostics(_diagnose(self._core, self._table, X, num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold,
                                                num_threads), self)

    # ---- Predictions

    def _table(self, X: Any, verbose: bool = False) -> tuple[Any, int]:
        table = new_table(X, self._core.columns)
        if verbose:
            _warn_of_new_data(self._core, X)
        return table

    def predict(self, X: Any, *, num_threads: int | None = None, verbose: bool = False) -> Floats:
        """The posterior mean of the probability of each class: rows x classes (columns in the order of :attr:`classes`). ``verbose``, here and in the
        other predictions, is as in :meth:`bartmachine.BartMachine.predict`."""
        mean, _ = self._core.probabilities(*self._table(X, verbose), _threads(num_threads), False)
        return mean

    def predict_class(self, X: Any, *, num_threads: int | None = None, verbose: bool = False) -> NDArray[Any]:
        """The most probable class of each row."""
        mean, _ = self._core.probabilities(*self._table(X, verbose), _threads(num_threads), False)
        labels: NDArray[Any] = np.array(self._labels, dtype=object)[np.argmax(mean, axis=1)]
        return labels

    def bart_machine_get_posterior(self, X: Any, *, num_threads: int | None = None, verbose: bool = False) -> Floats:
        """R's ``bart_machine_get_posterior()``: every posterior draw of the probabilities: rows x ``num_samples`` x classes."""
        _, draws = self._core.probabilities(*self._table(X, verbose), _threads(num_threads), True)
        assert draws is not None
        return draws

    def calc_credible_intervals(self, X: Any, *, conf_level: float = 0.95, num_threads: int | None = None, verbose: bool = False) -> Floats:
        """R's ``calc_credible_intervals()``: the ends of central intervals for each class probability: rows x 2 x classes."""
        return self._core.credible_intervals(*self._table(X, verbose), float(conf_level), _threads(num_threads))

    def pd_plot(
        self, X: Any, j: int | str, values: Sequence[float] | Floats, *, conf_level: float = 0.95, plot: bool = True, ax: Any = None,
        num_threads: int | None = None, verbose: bool = False,
    ) -> PartialDependence:
        """R's ``pd_plot()``: the average probability of every class over the rows of X if the feature ``j`` had each of the values in all of them (``averages``:
        values x ``num_samples`` x classes), and its plot, a panel per class. The arguments are those of :meth:`bartmachine.BartMachine.pd_plot`."""
        return _pd_plot(self, X, j, values, conf_level, plot, ax, num_threads, verbose)

    def bart_predict_for_test_data(self, new_data: Any, new_y: Any, *, num_threads: int | None = None, verbose: bool = False) -> dict[str, Any]:
        """R's ``bart_predict_for_test_data()``: the predictions for data whose classes are known, and their errors: ``y_hat`` (the most probable class of
        each row), ``p_hat`` (rows x classes) and what :meth:`errors` gives.

        :param new_y: labels of :attr:`classes`."""
        _known_labels(np.asarray(new_y).tolist(), self._labels)
        p_hat = self.predict(new_data, num_threads=num_threads, verbose=verbose)
        return {"y_hat": np.array(self._labels, dtype=object)[np.argmax(p_hat, axis=1)], "p_hat": p_hat, **self.errors(new_y, p_hat)}

    def errors(self, y: Any, probabilities: Floats) -> Results:
        """The errors of probabilities (rows x classes) for the classes y (labels of :attr:`classes`): ``counts`` (actual by predicted),
        ``misclassified``, ``brier``, ``log_loss``."""
        return {name: values for name, values in _core.Multiclass.errors(self._codes(y), np.asarray(probabilities, dtype=np.float64), self.num_classes)}

    # ---- Files

    def to_bytes(self) -> bytes:
        """The model as a file of the engine's format (version 3, with the labels of the classes), which R and every language's package read."""
        return self._core.serialize()

    def bart_machine_save(self, path: str | os.PathLike[str]) -> None:
        """R's ``bart_machine_save()``: writes :meth:`to_bytes` to a file."""
        Path(path).write_bytes(self.to_bytes())


def _from_bytes_with_labels(data: bytes, labels: Sequence[Any]) -> MulticlassModel:
    return MulticlassModel(_core.Multiclass.deserialize(data), labels)


def is_multiclass_kind(data: bytes) -> bool:
    return bool(_core.kind_of(data) in (20, 21, 22, 23))


class _MulticlassProblem:
    """Training data and settings of a multiclass model as the engine takes them"""

    def __init__(self, X: Any, y: Any, *, multiclass_method: str | None = None, class_order: Sequence[Any] | None = None, reference_class: Any = None,
                 gamma_variance: float | None = None, phi_df: float | None = None, phi_scale: float | None = None, num_mc: int | None = None,
                 **options: Any) -> None:
        found = _labels_of(y)
        assert found is not None
        values, self.labels = found
        if len(self.labels) < 3:
            raise ValueError(f"a multiclass model needs at least 3 classes, and y has {len(self.labels)}: use bart_machine for 2")
        number = {label: k for k, label in enumerate(self.labels)}
        self.codes = np.fromiter((number[v] for v in values.tolist()), dtype=np.int32, count=len(values))
        self.table, rows = training_table(X)
        if rows != len(self.codes):
            raise ValueError(f"the data have {rows} rows and the response {len(self.codes)} values")
        self.names = [c[0] for c in self.table]
        self.options = _options(options, self.names)
        self.multiclass: dict[str, Any] = {}
        if multiclass_method is not None:
            if multiclass_method not in METHODS:
                raise ValueError(f"multiclass_method must be one of {', '.join(METHODS)}")
            self.multiclass["method"] = METHODS.index(multiclass_method)

        def code_of(label: Any, what: str) -> int:
            if label in number:
                return number[label]
            raise ValueError(f"{what} {label!r} is not a class of y")

        if class_order is not None:
            self.multiclass["class_order"] = [code_of(c, "the class") for c in class_order]
        if reference_class is not None:
            self.multiclass["reference_class"] = code_of(reference_class, "reference_class")
        for name, value in (("gamma_variance", gamma_variance), ("phi_df", phi_df), ("phi_scale", phi_scale), ("num_mc", num_mc)):
            if value is not None:
                self.multiclass[name] = value

    @property
    def args(self) -> tuple[Any, NDArray[np.int32], list[str], dict[str, Any], dict[str, Any]]:
        return self.table, self.codes, [_text(label) for label in self.labels], self.options, self.multiclass


def bart_machine_multiclass(
    X: Any,
    y: Any,
    *,
    multiclass_method: str | None = None,
    class_order: Sequence[Any] | None = None,
    reference_class: Any = None,
    gamma_variance: float | None = None,
    phi_df: float | None = None,
    phi_scale: float | None = None,
    num_mc: int | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    verbose: bool = False,
    wait: bool = True,
    **options: Unpack[Options],
) -> Any:
    """A model of three or more classes (R: ``bartMachine()`` with a factor of more than two levels). :func:`bartmachine.bart_machine` calls it when y has
    more than two classes.

    :param y: the class of every row: texts or numbers, three or more different ones. They are sorted (texts by their bytes, numbers by value).
    :param multiclass_method: ``"probit_independent"`` (the engine's default, as R's): a probit BART model per class, normalized; ``"sequential"``: binary
        models of one class against the rest, one after the other; ``"probit"``: the multinomial probit with correlated utilities; ``"logit"``: multinomial logistic
        regression with log-linear BART (Murray 2021), which takes no ``sample_k=True``, ``num_warm_start`` or ``dispersed_starts``.
    :param class_order: the sequential method: the classes in the order of the binary models (all, or all but the last).
    :param reference_class: the probit method: the class whose utility is 0 (by default the last).
    :param gamma_variance: the probit method: with ``phi_df`` and ``phi_scale``, the prior of the covariance of the utilities (by default the
        engine's).
    :param phi_df: see ``gamma_variance``.
    :param phi_scale: see ``gamma_variance``.
    :param num_mc: the probit method: the normal vectors that simulate the probabilities of a prediction.
    :param verbose: print what R's ``bartMachine(verbose = TRUE)`` prints when it starts to build the model.
    :param wait: as for :func:`bartmachine.bart_machine`: False returns a :class:`bartmachine.BartMachineBuild` at once.
    :param options: those of :func:`bartmachine.bart_machine` (:class:`bartmachine.Options`), for every forest."""
    refuse_in_background(wait, progress)
    problem = _MulticlassProblem(X, y, multiclass_method=multiclass_method, class_order=class_order, reference_class=reference_class, gamma_variance=gamma_variance,
                                 phi_df=phi_df, phi_scale=phi_scale, num_mc=num_mc, **options)
    if verbose:
        _say(_core.multiclass_fit_messages(len(problem.labels), problem.options, problem.multiclass))
    if not wait:
        return BartMachineBuild(_core.ModelBuild.fit_multiclass(*problem.args, _threads(num_threads)), lambda core: MulticlassModel(core, problem.labels))
    return MulticlassModel(_core.Multiclass.fit(*problem.args, _threads(num_threads), progress), problem.labels)
