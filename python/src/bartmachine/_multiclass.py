"""Classification with three or more classes (engine 2.3.0; R's bartMachine() with a factor of more than two levels): BART for each class, by one of
three methods, whose file holds the labels of the classes."""
from __future__ import annotations

import os
import sys
from collections.abc import Sequence
from pathlib import Path
from typing import Any, Unpack

import numpy as np
from numpy.typing import NDArray

from . import _core
from ._data import _missing, new_table, training_table
from ._model import Options, Progress, _options, _threads

Floats = NDArray[np.float64]
Results = dict[str, Floats]

METHODS = ("sequential", "probit_independent", "probit")
#: The options of multiclass models besides those of :class:`bartmachine.Options`
MULTICLASS_OPTIONS = ("method", "class_order", "reference_class", "gamma_variance", "phi_df", "phi_scale", "num_mc")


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


class MulticlassModel:
    """A model of three or more classes, made by :func:`fit_multiclass`, :func:`bartmachine.fit` (with more than two classes in y),
    :func:`bartmachine.load` or :func:`bartmachine.from_bytes`. It cannot be changed, and can be pickled and copied. The file holds the labels of the
    classes as texts, so a loaded model has them. New data are as for :class:`bartmachine.BartMachine`."""

    def __init__(self, core: _core.Multiclass, labels: Sequence[Any] | None = None) -> None:
        self._core = core
        self._labels = list(core.class_labels) if labels is None else list(labels)

    def __repr__(self) -> str:
        return f"<bartmachine.MulticlassModel: {self.method}, {self.num_classes} classes, {self.num_trees} trees, {self.num_samples} draws, {len(self.features)} features>"

    def __str__(self) -> str:
        return self.summary()

    def summary(self) -> str:
        """R's ``summary()`` (and ``print()``) of the model, line for line: the method, the order of the classes or the reference class and the mean
        covariance of the utilities, the size of the training data, the time it took and the in-sample confusion matrix. ``print(model)`` shows it.
        A loaded model has no in-sample information, as in R."""
        return self._core.summary()

    def __reduce__(self) -> tuple[Any, ...]:
        return _from_bytes_with_labels, (self.to_bytes(), self._labels)

    @classmethod
    def from_bytes(cls, data: bytes) -> MulticlassModel:
        """A model from :meth:`to_bytes` or a multiclass file of R's ``bart_machine_save()``; a model of another kind is refused."""
        return cls(_core.Multiclass.deserialize(data))

    @classmethod
    def load(cls, path: str | os.PathLike[str]) -> MulticlassModel:
        return cls.from_bytes(Path(path).read_bytes())

    # ---- What is in it

    @property
    def kind(self) -> str:
        """``"multiclass_sequential"``, ``"multiclass_probit_independent"`` or ``"multiclass_probit"``."""
        return _core.kind_name(self._core.kind)

    @property
    def method(self) -> str:
        """``"sequential"``, ``"probit_independent"`` or ``"probit"``."""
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
        utilities, then the reference class; for probit_independent the class of every forest."""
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

    # ---- Predictions

    def _table(self, X: Any) -> tuple[Any, int]:
        return new_table(X, self._core.columns)

    def predict(self, X: Any, *, num_threads: int | None = None) -> Floats:
        """The posterior mean of the probability of each class: rows x classes (columns in the order of :attr:`classes`)."""
        mean, _ = self._core.probabilities(*self._table(X), _threads(num_threads), False)
        return mean

    def predict_class(self, X: Any, *, num_threads: int | None = None) -> NDArray[Any]:
        """The most probable class of each row."""
        labels: NDArray[Any] = np.array(self._labels, dtype=object)[np.argmax(self.predict(X, num_threads=num_threads), axis=1)]
        return labels

    def posterior(self, X: Any, *, num_threads: int | None = None) -> Floats:
        """Every posterior draw of the probabilities: rows x ``num_samples`` x classes."""
        _, draws = self._core.probabilities(*self._table(X), _threads(num_threads), True)
        assert draws is not None
        return draws

    def credible_intervals(self, X: Any, *, conf_level: float = 0.95, num_threads: int | None = None) -> Floats:
        """The ends of central intervals for each class probability: rows x 2 x classes."""
        return self._core.credible_intervals(*self._table(X), float(conf_level), _threads(num_threads))

    def errors(self, y: Any, probabilities: Floats) -> Results:
        """The errors of probabilities (rows x classes) for the classes y (labels of :attr:`classes`): ``counts`` (actual by predicted),
        ``misclassified``, ``brier``, ``log_loss``."""
        index = {label: k for k, label in enumerate(self._labels)}
        texts = {_text(label): k for k, label in enumerate(self._labels)}
        try:
            codes = np.array([index[v] if v in index else texts[_text(v)] for v in np.asarray(y).tolist()], dtype=np.int32)
        except KeyError as e:
            raise ValueError(f"{e.args[0]!r} is not a class of the model") from None
        return {name: values for name, values in _core.Multiclass.errors(codes, np.asarray(probabilities, dtype=np.float64), self.num_classes)}

    # ---- Files

    def to_bytes(self) -> bytes:
        """The model as a file of the engine's format (version 3, with the labels of the classes), which R and every language's package read."""
        return self._core.serialize()

    def save(self, path: str | os.PathLike[str]) -> None:
        Path(path).write_bytes(self.to_bytes())


def _from_bytes_with_labels(data: bytes, labels: Sequence[Any]) -> MulticlassModel:
    return MulticlassModel(_core.Multiclass.deserialize(data), labels)


def is_multiclass_kind(data: bytes) -> bool:
    return bool(_core.kind_of(data) in (20, 21, 22))


def fit_multiclass(
    X: Any,
    y: Any,
    *,
    method: str | None = None,
    class_order: Sequence[Any] | None = None,
    reference_class: Any = None,
    gamma_variance: float | None = None,
    phi_df: float | None = None,
    phi_scale: float | None = None,
    num_mc: int | None = None,
    num_threads: int | None = None,
    progress: Progress | None = None,
    **options: Unpack[Options],
) -> MulticlassModel:
    """A model of three or more classes (R: ``bartMachine()`` with a factor of more than two levels). :func:`bartmachine.fit` calls it when y has
    more than two classes.

    :param y: the class of every row: texts or numbers, three or more different ones. They are sorted (texts by their bytes, numbers by value).
    :param method: ``"probit_independent"`` (the engine's default, as R's): a probit BART model per class, normalized; ``"sequential"``: binary
        models of one class against the rest, one after the other; ``"probit"``: the multinomial probit with correlated utilities.
    :param class_order: the sequential method: the classes in the order of the binary models (all, or all but the last).
    :param reference_class: the probit method: the class whose utility is 0 (by default the last).
    :param gamma_variance: the probit method: with ``phi_df`` and ``phi_scale``, the prior of the covariance of the utilities (by default the
        engine's).
    :param phi_df: see ``gamma_variance``.
    :param phi_scale: see ``gamma_variance``.
    :param num_mc: the probit method: the normal vectors that simulate the probabilities of a prediction.
    :param options: those of :func:`bartmachine.fit` (:class:`bartmachine.Options`), for every forest."""
    found = _labels_of(y)
    assert found is not None
    values, labels = found
    if len(labels) < 3:
        raise ValueError(f"a multiclass model needs at least 3 classes, and y has {len(labels)}: use fit for 2")
    number = {label: k for k, label in enumerate(labels)}
    codes = np.fromiter((number[v] for v in values.tolist()), dtype=np.int32, count=len(values))
    table, rows = training_table(X)
    if rows != len(codes):
        raise ValueError(f"the data have {rows} rows and the response {len(codes)} values")
    given = _options(options, [c[0] for c in table])
    multiclass: dict[str, Any] = {}
    if method is not None:
        if method not in METHODS:
            raise ValueError(f"method must be one of {', '.join(METHODS)}")
        multiclass["method"] = METHODS.index(method)

    def code_of(label: Any, what: str) -> int:
        if label in number:
            return number[label]
        raise ValueError(f"{what} {label!r} is not a class of y")

    if class_order is not None:
        multiclass["class_order"] = [code_of(c, "the class") for c in class_order]
    if reference_class is not None:
        multiclass["reference_class"] = code_of(reference_class, "reference_class")
    for name, value in (("gamma_variance", gamma_variance), ("phi_df", phi_df), ("phi_scale", phi_scale), ("num_mc", num_mc)):
        if value is not None:
            multiclass[name] = value
    core = _core.Multiclass.fit(table, codes, [_text(label) for label in labels], given, multiclass, _threads(num_threads), progress)
    return MulticlassModel(core, labels)
