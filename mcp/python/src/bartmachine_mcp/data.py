"""The data of the tools: tables from inline JSON or CSV files, read as the R server reads them, and numbers for the answers.

A table is a dict of columns; a column is a list of floats (NaN: missing) or a list of texts (None: missing). Booleans become the texts FALSE and TRUE,
as in the factors that R makes of them, so that model files mean the same in every server."""
from __future__ import annotations

import csv
import math
import os
import re
from collections.abc import Iterable, Sequence
from typing import Any

Column = list[float] | list[str | None]
Table = dict[str, Column]

NUMBER = re.compile(r"[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?|[+-]?Inf|NaN")
LOGICAL = {"T": "TRUE", "TRUE": "TRUE", "true": "TRUE", "True": "TRUE", "F": "FALSE", "FALSE": "FALSE", "false": "FALSE", "False": "FALSE"}


class ToolError(Exception):
    """An error whose message tells the caller of a tool what to change"""


def text(value: Any) -> str:
    """A number as R writes the level of a factor: 1 and not 1.0"""
    if isinstance(value, bool):
        return "TRUE" if value else "FALSE"
    if isinstance(value, float) and value.is_integer() and abs(value) < 1e15:
        return str(int(value))
    return repr(value) if isinstance(value, float) else str(value)


def is_text(column: Column) -> bool:
    return any(isinstance(v, str) for v in column)


def is_missing(value: Any) -> bool:
    return value is None or (isinstance(value, float) and math.isnan(value))


def _json_column(name: str, values: Sequence[Any]) -> Column:
    given = [v for v in values if v is not None]
    if any(not isinstance(v, (str, bool, int, float)) for v in given):
        raise ToolError(f'column "{name}" must have only numbers, texts, booleans and null')
    if any(isinstance(v, str) for v in given) or (given and all(isinstance(v, bool) for v in given)):
        return [None if v is None else text(v) for v in values]
    return [math.nan if v is None else float(v) for v in values]


def _csv_column(cells: Sequence[str]) -> Column:
    """The type of a column as R's read.csv finds it: NA is missing, and so is an empty cell among numbers or logicals"""
    given = [c.strip() for c in cells if c.strip() not in ("", "NA")]
    if given and all(c in LOGICAL for c in given):
        return [LOGICAL.get(c.strip()) for c in cells]
    if all(NUMBER.fullmatch(c) for c in given):
        return [float(c.strip()) if c.strip() not in ("", "NA") else math.nan for c in cells]
    return [None if c == "NA" else c for c in cells]


def read_csv(path: str, what: str) -> Table:
    if not os.path.isfile(path):
        raise ToolError(f"{what}_csv_path: no file at {path}")
    try:
        with open(path, encoding="utf-8-sig", newline="") as file:
            rows = [row for row in csv.reader(file) if row]
    except UnicodeDecodeError:
        raise ToolError(f"{what}_csv_path: {path} is not a text file in UTF-8") from None
    if not rows:
        raise ToolError(f"{what}_csv_path: {path} is empty")
    names = rows[0]
    if len(set(names)) != len(names):
        raise ToolError(f"{what}_csv_path: two columns of {path} have the same name")
    for i, row in enumerate(rows[1:], start=1):
        if len(row) != len(names):
            raise ToolError(f"{what}_csv_path: data row {i} of {path} has {len(row)} cells and the header {len(names)}")
    return {name: _csv_column([row[j] for row in rows[1:]]) for j, name in enumerate(names)}


def table_of(data: Any, path: str | None, what: str = "data") -> Table:
    if path is not None:
        table = read_csv(path, what)
    elif isinstance(data, list):
        if any(not isinstance(row, dict) for row in data):
            raise ToolError(f'{what}: the rows must be objects, such as {{"x1": 1, "y": 2}}')
        names = list(dict.fromkeys(name for row in data for name in row))
        table = {name: _json_column(name, [row.get(name) for row in data]) for name in names}
    elif isinstance(data, dict):
        columns = {name: values if isinstance(values, list) else [values] for name, values in data.items()}
        if len({len(values) for values in columns.values()}) > 1:
            raise ToolError(f"{what}: the columns have different lengths")
        table = {name: _json_column(name, values) for name, values in columns.items()}
    else:
        raise ToolError(f'give the {what}, either inline as "{what}" or as a file in "{what}_csv_path"')
    if num_rows(table) == 0:
        raise ToolError(f"the {what} have no rows")
    return table


def num_rows(table: Table) -> int:
    return len(next(iter(table.values()))) if table else 0


def column_of(table: Table, name: str, argument: str) -> Column:
    if name not in table:
        raise ToolError(f'{argument}: no column named "{name}"; the columns are {", ".join(table)}')
    return table[name]


def numbers_of(table: Table, name: str, argument: str) -> list[float]:
    """A numeric column without missing values"""
    column = column_of(table, name, argument)
    if any(not isinstance(v, float) or math.isnan(v) for v in column):
        raise ToolError(f'{argument}: the column "{name}" must have numbers without missing values')
    return column  # type: ignore[return-value]


def predictors_of(table: Table, names: Sequence[str] | None, used: Iterable[str | None]) -> Table:
    """The columns given, or every column but the ones used otherwise"""
    used = set(used)
    wanted = list(names) if names else [name for name in table if name not in used]
    unknown = [name for name in wanted if name not in table]
    if unknown:
        raise ToolError(f"predictors: no column(s) {', '.join(unknown)}")
    clash = [name for name in wanted if name in used]
    if clash:
        raise ToolError(f"predictors: {', '.join(clash)} is used otherwise in this model")
    if not wanted:
        raise ToolError("predictors: no predictor columns are left")
    return {name: table[name] for name in wanted}


def new_predictors(columns: dict[str, list[str] | None], table: Table) -> tuple[Table, list[str]]:
    """The columns of a model in new data, and warnings about values it has not seen"""
    lacking = [name for name in columns if name not in table]
    if lacking:
        raise ToolError(f"the data lack the predictor column(s) {', '.join(lacking)} that the model was fit with")
    out: Table = {}
    warnings = []
    for name, levels in columns.items():
        values = table[name]
        if levels is None:
            if is_text(values):
                raise ToolError(f'the column "{name}" must have numbers, as in the data the model was fit with')
            out[name] = [math.nan if v is None else v for v in values]  # type: ignore[assignment]
        else:
            texts = [None if is_missing(v) else text(v) for v in values]
            unseen = sorted({v for v in texts if v is not None and v not in levels})
            if unseen:
                warnings.append(f'column "{name}": the model has not seen the value(s) {", ".join(unseen[:10])}')
            out[name] = texts
    return out, warnings


def histories_of(arguments: dict[str, Any], table: Table) -> list[list[float]]:
    """Event times per row: an array of arrays, or a column of times separated by ';'"""
    given = arguments.get("event_times")
    if given is not None:
        histories = [h if isinstance(h, list) else [h] for h in given]
    elif arguments.get("event_times_column") is not None:
        name = arguments["event_times_column"]
        cells = ["" if is_missing(v) else text(v) for v in column_of(table, name, "event_times_column")]
        histories = [[t for t in cell.split(";") if t.strip()] for cell in cells]
    else:
        raise ToolError('give each row\'s event times: "event_times" (an array of arrays, one per row) or "event_times_column" (times separated by ";")')
    if len(histories) != num_rows(table):
        raise ToolError(f"event_times has {len(histories)} entries but the data have {num_rows(table)} rows")
    try:
        return [[float(t) for t in history] for history in histories]
    except (TypeError, ValueError):
        raise ToolError("event_times: every time must be a number") from None


def write_csv(path: str, rows: Sequence[dict[str, Any]]) -> None:
    with open(path, "w", encoding="utf-8", newline="") as file:
        writer = csv.writer(file, quoting=csv.QUOTE_NONNUMERIC, lineterminator="\n")
        writer.writerow(rows[0])
        for row in rows:
            writer.writerow(["" if is_missing(v) else v for v in row.values()])


def for_json(value: Any) -> Any:
    """An answer with 8 significant digits, as the R server's, and null for what is not a finite number"""
    if isinstance(value, dict):
        return {str(k): for_json(v) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [for_json(v) for v in value]
    if hasattr(value, "tolist"):  # NumPy's arrays and numbers
        return for_json(value.tolist())
    if isinstance(value, float):
        if not math.isfinite(value):
            return None
        rounded = float(f"{value:.8g}")
        return int(rounded) if rounded.is_integer() and abs(rounded) < 1e15 else rounded
    return value
