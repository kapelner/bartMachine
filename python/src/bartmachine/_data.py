"""Turns data of Python into tables of the engine: a list with (name, float64 array) or (name, int32 codes, levels) per column."""
from __future__ import annotations

import sys
from collections.abc import Mapping, Sequence
from typing import Any

import numpy as np
from numpy.typing import NDArray

Column = tuple[str, NDArray[np.float64]] | tuple[str, NDArray[np.int32], list[str]]
Table = list[Column]


def _pandas() -> Any:
    """pandas if the program uses it. Data can only be of pandas if it was imported."""
    return sys.modules.get("pandas")


def _is_frame(x: Any) -> bool:
    pd = _pandas()
    return pd is not None and isinstance(x, pd.DataFrame)


def _missing(values: NDArray[Any]) -> NDArray[np.bool_]:
    """Of an array of objects: where they are None, NaN, or pandas's NA or NaT."""
    pd = _pandas()
    if pd is not None:
        return np.asarray(pd.isna(values), dtype=bool)
    return np.fromiter((v is None or (isinstance(v, (float, np.floating)) and v != v) for v in values), dtype=bool, count=len(values))


def _factor(name: str, labels: NDArray[Any], missing: NDArray[np.bool_]) -> Column:
    # the order of code points is that of the bytes in UTF-8
    levels = sorted(set(labels[~missing].tolist()))
    number = {level: i for i, level in enumerate(levels)}
    codes = np.fromiter((-1 if m else number[v] for v, m in zip(labels.tolist(), missing.tolist())), dtype=np.int32, count=len(labels))
    return (name, codes, levels)


def _categorical(name: str, categories: Sequence[Any], codes: NDArray[Any]) -> Column:
    """The levels are the declared categories, used or not, as text."""
    texts = [str(c) for c in categories]
    levels = sorted(set(texts))
    if len(levels) != len(texts):
        raise ValueError(f'two categories of column "{name}" are the same as text')
    place = np.array([levels.index(t) for t in texts] + [-1], dtype=np.int32)  # the last is that of the code -1, a missing value
    return (name, place[codes], levels)


def column(name: str, values: Any, is_factor: bool | None = None) -> Column:
    """A column of a table. is_factor is what the model expects, which decides only where all values are missing."""
    pd = _pandas()
    if pd is not None and isinstance(values, (pd.Series, pd.Index, pd.api.extensions.ExtensionArray)):
        series = pd.Series(values)
        if isinstance(series.dtype, pd.CategoricalDtype):
            return _categorical(name, list(series.cat.categories), series.cat.codes.to_numpy())
        if pd.api.types.is_bool_dtype(series.dtype) or (pd.api.types.is_numeric_dtype(series.dtype) and not pd.api.types.is_complex_dtype(series.dtype)):
            return _number_or_all_missing(name, series.to_numpy(dtype=np.float64, na_value=np.nan), is_factor)
        values = series.to_numpy(dtype=object) if pd.api.types.is_string_dtype(series.dtype) else series.to_numpy()
    if isinstance(values, np.ma.MaskedArray):
        filled = values.astype(object)
        filled[np.ma.getmaskarray(values)] = None
        values = np.asarray(filled)
    array = values if isinstance(values, np.ndarray) else np.array(_list(name, values), dtype=object)
    if array.ndim != 1:
        raise ValueError(f'column "{name}" must have one dimension')
    if array.dtype.kind in "biuf":
        return _number_or_all_missing(name, np.ascontiguousarray(array, dtype=np.float64), is_factor)
    if array.dtype.kind in "UT":
        array = array.astype(object)
    if array.dtype.kind == "O":
        missing = _missing(array)
        given = array[~missing].tolist()
        if all(isinstance(v, str) for v in given) and (given or is_factor):
            return _factor(name, array, missing)
        if all(isinstance(v, (bool, int, float, np.bool_, np.integer, np.floating)) for v in given):
            numbers = np.full(len(array), np.nan)
            numbers[~missing] = given
            return (name, numbers)
        raise TypeError(f'column "{name}" must have only numbers or only texts (and missing values)')
    raise TypeError(f'column "{name}" has the type {array.dtype}, which is neither numbers nor texts')


def _number_or_all_missing(name: str, numbers: NDArray[np.float64], is_factor: bool | None) -> Column:
    if is_factor and np.isnan(numbers).all():
        return (name, np.full(len(numbers), -1, dtype=np.int32), [])
    return (name, numbers)


def _list(name: str, values: Any) -> list[Any]:
    if isinstance(values, (str, bytes)) or not hasattr(values, "__iter__"):
        raise TypeError(f'column "{name}" must be a sequence')
    return list(values)


def _named_columns(x: Any) -> dict[str, Any] | None:
    if _is_frame(x):
        names = [str(c) for c in x.columns]
        columns = [x.iloc[:, j] for j in range(x.shape[1])]
    elif isinstance(x, Mapping):
        names, columns = [str(c) for c in x], list(x.values())
    else:
        return None
    if len(set(names)) != len(names):
        raise ValueError("two columns of the data have the same name")
    return dict(zip(names, columns))


def _matrix(x: Any) -> NDArray[np.float64]:
    if isinstance(x, np.ma.MaskedArray):
        return np.asarray(np.ma.filled(x.astype(np.float64), np.nan))
    array = np.asarray(x)
    if array.ndim != 2:
        raise ValueError("the data must be a matrix with a row per observation, a dict of columns or a DataFrame")
    if array.dtype.kind == "O":
        array = np.where(_missing(array.ravel()).reshape(array.shape), np.nan, array)
    elif array.dtype.kind not in "biuf":
        raise TypeError("a matrix of predictors must be numeric: give columns of texts in a dict or a DataFrame")
    return np.asarray(array, dtype=np.float64)


def _checked(table: Table) -> tuple[Table, int]:
    rows = {len(c[1]) for c in table}
    if len(rows) > 1:
        raise ValueError("the columns of the data have different lengths")
    return table, rows.pop() if rows else 0


def training_table(x: Any) -> tuple[Table, int]:
    """The table and its number of rows. The columns of a matrix are called x1, x2, ..."""
    named = _named_columns(x)
    if named is not None:
        return _checked([column(name, values) for name, values in named.items()])
    m = _matrix(x)
    return [(f"x{j + 1}", np.ascontiguousarray(m[:, j])) for j in range(m.shape[1])], m.shape[0]


def new_table(x: Any, columns: Sequence[tuple[str, list[str] | None]]) -> tuple[Table, int]:
    """The columns of a model in new data, by name or, for a matrix, which has no names, by position."""
    named = _named_columns(x)
    if named is not None:
        for name, _ in columns:
            if name not in named:
                raise ValueError(f'the data have no column "{name}"')
        return _checked([column(name, named[name], levels is not None) for name, levels in columns])
    m = _matrix(x)
    if m.shape[1] != len(columns):
        raise ValueError(f"the data have {m.shape[1]} columns and the model was built with {len(columns)}")
    return _checked([column(name, np.ascontiguousarray(m[:, j]), levels is not None) for j, (name, levels) in enumerate(columns)])


def given_table(x: Any, columns: Sequence[tuple[str, list[str] | None]]) -> tuple[Table, int] | None:
    """All columns of new data, also those the model does not have; None for a matrix, which can have no others. An extra column that is neither numbers
    nor texts is passed on by its name only."""
    named = _named_columns(x)
    if named is None:
        return None
    expected = dict(columns)
    table: Table = [column(name, values, expected[name] is not None) for name, values in named.items() if name in expected]
    rows = len(table[0][1]) if table else 0
    for name, values in named.items():
        if name not in expected:
            nothing: Column = (name, np.zeros(rows))
            try:
                extra = column(name, values)
            except (TypeError, ValueError):
                extra = nothing
            table.append(extra if len(extra[1]) == rows else nothing)
    return table, rows


def response(y: Any, classification: bool | None, positive_class: Any) -> tuple[NDArray[np.float64], tuple[Any, Any] | None]:
    """The response as numbers and, for classification, the two labels, the second being the one whose probability is predicted."""
    pd = _pandas()
    if pd is not None and isinstance(y, pd.Series):
        numeric = pd.api.types.is_numeric_dtype(y.dtype) and not pd.api.types.is_bool_dtype(y.dtype)
        array = y.to_numpy(dtype=np.float64, na_value=np.nan) if numeric and y.isna().any() else np.asarray(y)
    else:
        array = np.asarray(y)
    if array.ndim != 1:
        raise ValueError("y must have one dimension")
    if array.dtype.kind == "O":
        missing = _missing(array)
        if all(isinstance(v, (int, float, np.integer, np.floating)) and not isinstance(v, bool) for v in array[~missing]):
            array = np.where(missing, np.nan, array).astype(np.float64)
        elif missing.any():
            raise ValueError("the response has missing values")
    if classification is None:
        classification = positive_class is not None or array.dtype.kind not in "iuf"
    if not classification:
        if array.dtype.kind not in "iufb":
            raise TypeError("the response of a regression must be numeric")
        return np.array(array, dtype=np.float64, order="C"), None
    if array.dtype.kind == "f" and np.isnan(array).any():
        raise ValueError("the response has missing values")
    classes = sorted(set(array.tolist()))
    if len(classes) != 2:
        raise ValueError(f"the response of a classification must have two classes, and has {len(classes)}")
    if positive_class is not None:
        if positive_class not in classes:
            raise ValueError(f"positive_class is {positive_class!r}, and the classes are {classes[0]!r} and {classes[1]!r}")
        classes.sort(key=lambda c: bool(c == positive_class))
    return np.array([float(v == classes[1]) for v in array.tolist()]), (classes[0], classes[1])
