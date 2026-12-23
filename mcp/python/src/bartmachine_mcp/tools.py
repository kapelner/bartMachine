"""The tools, on the package bartmachine. Their names, arguments and answers are those of the R server (bartMachine/inst/mcp/bartmachine_mcp.R); the
definitions are in tools.json, of which mcp/javascript/lib/ has a copy."""
from __future__ import annotations

import json
import math
import os
import re
import struct
import sys
import warnings as python_warnings
import zlib
from collections.abc import Callable
from dataclasses import dataclass, field
from importlib.resources import files
from typing import Any

import bartmachine as bm
import numpy as np

from .data import Table, ToolError, column_of, histories_of, is_missing, is_text, new_predictors, num_rows, numbers_of, predictors_of, table_of, text, write_csv

DEFINITIONS: list[dict[str, Any]] = json.loads(files(__package__).joinpath("tools.json").read_text(encoding="utf-8"))

R_SERVER = 'the R server has it (Rscript -e "bartMachine::mcp_serve()")'
#: What only the R server has: tools, and arguments of tools
NOT_HERE = frozenset({"check_assumption_homoskedasticity", "check_assumption_independence"})
R_ARGUMENTS = {
    "fit_model": {
        "ordered_levels": "ordinal models", "ordinal_link": "ordinal models", "censored_column": "censored regression", "upper_column": "censored regression",
        "heteroskedastic": "heteroskedastic noise", "linear_covariates": "a linear part", "random_intercepts": "random intercepts",
    },
    "predict": {"times": "survival curves of a censored regression", "log_scale": "survival curves of a censored regression"},
    "load_model": {"allow_rds": "reading RDS files"},
}
R_VALUES = {("fit_causal", "method", "bcf"): "the Bayesian causal forest", ("save_model", "format", "rds"): "the format rds"}

BART_OPTIONS = ("num_trees", "num_burn_in", "num_samples", "num_chains", "seed", "k", "alpha", "beta", "q", "nu", "sparse", "use_missing_data", "missing_indicators")
PD_QUANTILES = (0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95)
#: The quantities of the convergence diagnostics by the package's codes, under R's names; 3 is f(x) at a training row
QUANTITIES = ("sigsq", "k", "num_leaves")
MAX_DIAGNOSTICS = 20  # lines of the table in an answer, as in R's server
MAGIC = b"BARTMOD\n"

Arguments = dict[str, Any]
Rows = list[dict[str, Any]]


@dataclass
class Fitted:
    """A model of the session. Those that were loaded have no data and no settings."""

    model: Any
    kind: str
    labels: list[str] = field(default_factory=list)  # classification: the class whose probability is predicted, and the other
    prob_rule: float = 0.5
    X: Table | None = None
    y: Any = None
    settings: dict[str, Any] = field(default_factory=dict)
    fit_errors: dict[str, Any] = field(default_factory=dict)  # of the training data


@dataclass
class Drawn:
    """The answer of a tool with its plot, as a PNG file"""

    answer: Any
    png: bytes


def with_plot(a: Arguments, answer: Any, figure: Callable[[], bm.Figure | Stacked], width: int = 800, height: int = 600) -> Any:
    """The answer, and the figure if the call asks for it: not by default, since an image costs the client far more than the numbers"""
    return Drawn(answer, figure().png(width, height)) if a.get("plot") else answer


def undrawn(make: Callable[[], Any]) -> Any:
    """What a function of the package returns that also draws its plot with matplotlib, or warns that it cannot: only the figure in the result is wanted"""
    with python_warnings.catch_warnings():
        python_warnings.simplefilter("ignore")
        result = make()
    if "matplotlib.pyplot" in sys.modules:
        sys.modules["matplotlib.pyplot"].close("all")
    return result


class Stacked:
    """Figures one above the other, as one picture"""

    def __init__(self, *figures: bm.Figure) -> None:
        self.figures = figures

    def png(self, width: int, height: int) -> bytes:
        pixels = np.concatenate([figure.pixels(width, height // len(self.figures)) for figure in self.figures])
        rows = np.concatenate([np.zeros((len(pixels), 1), dtype=np.uint8), pixels.reshape(len(pixels), -1)], axis=1)  # a filter byte before every row: none

        def chunk(kind: bytes, data: bytes) -> bytes:
            return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))

        header = struct.pack(">IIBBBBB", width, len(pixels), 8, 6, 0, 0, 0)  # 8 bits per channel, RGBA
        return b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header) + chunk(b"IDAT", zlib.compress(rows.tobytes(), 9)) + chunk(b"IEND", b"")


def width_for(f: Fitted) -> int:
    """Room for a name per predictor under the axis"""
    return min(1600, max(800, 100 + 20 * len(f.model.features)))


TYPES: dict[str, Callable[[Any], bool]] = {
    "string": lambda v: isinstance(v, str),
    "boolean": lambda v: isinstance(v, bool),
    "integer": lambda v: isinstance(v, (int, float)) and not isinstance(v, bool) and math.isfinite(v) and v == int(v),
    "number": lambda v: isinstance(v, (int, float)) and not isinstance(v, bool),
    "array": lambda v: isinstance(v, list),
    "object": lambda v: isinstance(v, dict),
}


def checked(tool: str, given: Any) -> Arguments:
    """The arguments that are given (null: not given), of the types that the definition asks for"""
    if not isinstance(given, dict):
        raise ToolError("the arguments must be an object")
    schema = next(d["inputSchema"] for d in DEFINITIONS if d["name"] == tool)
    out: Arguments = {}
    for name, value in given.items():
        if value is None:
            continue
        only_r = R_ARGUMENTS.get(tool, {}).get(name)
        if only_r is not None:
            if value is False:
                continue
            raise ToolError(f"{name}: {only_r} is not available in this server; {R_SERVER}")
        if name not in schema["properties"]:
            raise ToolError(f"{tool} has no argument {name}; it takes {', '.join(schema['properties']) or 'none'}")
        wanted = schema["properties"][name]
        if isinstance(value, str) and (tool, name, value) in R_VALUES:
            raise ToolError(f"{name}: {R_VALUES[tool, name, value]} is not available in this server; {R_SERVER}")
        types = wanted["type"] if isinstance(wanted["type"], list) else [wanted["type"]]
        if not any(TYPES[t](value) for t in types):
            raise ToolError(f"{name} must be of type {' or '.join(types)}")
        if types == ["array"] and wanted["items"]["type"] == "string":
            value = [v if isinstance(v, str) else text(v) for v in value]
        if "enum" in wanted and value not in wanted["enum"]:
            raise ToolError(f"{name} must be one of {', '.join(wanted['enum'])}")
        out[name] = int(value) if types == ["integer"] else value
    lacking = [name for name in schema.get("required", []) if name not in out]
    if lacking:
        raise ToolError(f"{tool} needs {', '.join(lacking)}")
    return out


def bart_settings(a: Arguments) -> dict[str, Any]:
    # one chain unless asked for more, so that a seed gives the same model for any number of threads
    return {"seed": 1, "num_chains": 1, **{name: a[name] for name in BART_OPTIONS if name in a}}


def conf_level_of(a: Arguments, default: float = 0.95) -> float:
    level = float(a.get("conf_level", default))
    if not 0 < level < 1:
        raise ToolError("conf_level must be between 0 and 1")
    return level


def table_rows(**columns: Any) -> Rows:
    """Columns as an array of row objects"""
    lists = {name: np.asarray(values).tolist() for name, values in columns.items()}
    return [dict(zip(lists, row)) for row in zip(*lists.values())]


def summary_rows(r: dict[str, Any], prefix: str, sd: bool = True) -> Rows:
    return table_rows(estimate=r[f"{prefix}_mean"], **({"sd": r[f"{prefix}_sd"]} if sd else {}), lower=r[f"{prefix}_lower"], upper=r[f"{prefix}_upper"])


def rows_of(table: Table, rows: list[int]) -> Table:
    return {name: [column[i] for i in rows] for name, column in table.items()}  # type: ignore[misc]


def classes_of(y: list[Any]) -> list[Any]:
    """The values of a response in order: numbers by value (whole ones as integers), texts by their bytes"""
    return sorted(set(y))


def class_values(column: Any) -> list[Any]:
    return [int(v) if isinstance(v, float) and v.is_integer() else v for v in column]


def shuffled_folds(classes: list[int], num_folds: int, seed: int) -> list[int]:
    """A fold per row, at random and balanced over the classes (the generator is mulberry32, as in the JavaScript server)"""
    state = seed & 0xFFFFFFFF

    def uniform() -> float:
        nonlocal state
        state = (state + 0x6D2B79F5) & 0xFFFFFFFF
        t = ((state ^ (state >> 15)) * (state | 1)) & 0xFFFFFFFF
        t ^= (t + (((t ^ (t >> 7)) * (t | 61)) & 0xFFFFFFFF)) & 0xFFFFFFFF
        return ((t ^ (t >> 14)) & 0xFFFFFFFF) / 4294967296

    order = list(range(len(classes)))
    for i in range(len(order) - 1, 0, -1):
        j = int(uniform() * (i + 1))
        order[i], order[j] = order[j], order[i]
    order.sort(key=lambda i: classes[i])
    folds = [0] * len(order)
    for place, i in enumerate(order):
        folds[i] = place % num_folds
    return folds


def confusion(classes: list[str], actual: list[int], predicted: list[int]) -> Rows:
    counts = np.zeros((len(classes), len(classes)), dtype=int)
    np.add.at(counts, (actual, predicted), 1)
    return [{"actual": c, **{f"predicted {d}": int(n) for d, n in zip(classes, row)}} for c, row in zip(classes, counts)]


def multiclass_errors(classes: list[str], codes: list[int], p: Any) -> dict[str, Any]:
    n = len(codes)
    of_actual = p[np.arange(n), codes]
    predicted = p.argmax(axis=1).tolist()
    with np.errstate(divide="ignore"):
        log_loss = float(-np.log(of_actual).mean())
    return {
        "confusion_matrix": confusion(classes, codes, predicted),
        "misclassification_error": sum(a != b for a, b in zip(codes, predicted)) / n,
        "brier_score": float((p**2).sum(axis=1).mean() - 2 * of_actual.mean() + 1),
        "log_loss": log_loss,
    }


def printed_number(printed: str, label: str) -> float | None:
    """A number that only the printed summary has"""
    found = re.search(re.escape(label) + r"\s*([-+.\deE]+)", printed)
    return float(found.group(1)) if found else None


class Session:
    """The models that this process holds, under the ids that the fit tools return, and the tools that work on them"""

    def __init__(self, num_threads: int = 2) -> None:
        self.threads: dict[str, Any] = {"num_threads": num_threads}
        self.models: dict[str, Fitted] = {}
        self.saved_labels: dict[str, list[str]] = {}  # class labels of models saved in this session, by file
        self.count = 0
        self.tools: dict[str, Callable[[Arguments], Any]] = {d["name"]: getattr(self, d["name"]) for d in DEFINITIONS}

    def call(self, name: str, arguments: Any) -> Any:
        if name in NOT_HERE:
            raise ToolError(f"{name} is not available in this server; {R_SERVER}")
        return self.tools[name](checked(name, arguments))

    # ---- Models

    def _add(self, fitted: Fitted) -> dict[str, Any]:
        summary = self._summary("", fitted)  # first: a model whose summary fails is not kept
        self.count += 1
        id = f"m{self.count}"
        self.models[id] = fitted
        return {**summary, "model_id": id}

    def _get(self, a: Arguments, tool: str = "", kinds: tuple[str, ...] = ()) -> Fitted:
        id = a["model_id"]
        if id not in self.models:
            raise ToolError(f'unknown model_id "{id}"; list_models shows the models of this session')
        fitted = self.models[id]
        if kinds and fitted.kind not in kinds:
            raise ToolError(f"{tool} works on {' or '.join(kinds)} models; this one is {fitted.kind}")
        return fitted

    def _get_with_data(self, a: Arguments, tool: str, kinds: tuple[str, ...]) -> Fitted:
        fitted = self._get(a, tool, kinds)
        if fitted.X is None:
            raise ToolError(f"{tool} needs the training data, which a loaded model does not have: fit the model again")
        return fitted

    @staticmethod
    def _without_trees(fitted: Fitted) -> dict[str, Any]:
        """The settings for the functions that fit more models of the same data with numbers of trees of their own"""
        return {name: value for name, value in fitted.settings.items() if name != "num_trees"}

    @staticmethod
    def _response(fitted: Fitted) -> dict[str, Any]:
        """How the functions of the package shall take the response"""
        return {"classification": True, "positive_class": fitted.labels[0]} if fitted.kind == "classification" else {"classification": False}

    def _summary(self, id: str, f: Fitted) -> dict[str, Any]:
        m = f.model
        s: dict[str, Any] = {"model_id": id, "kind": f.kind}
        if f.kind in ("regression", "classification", "multiclass"):
            s |= {
                "task": f.kind, "n": None if f.X is None else num_rows(f.X), "num_predictors": len(m.columns), "predictors": list(m.columns), "num_trees": m.num_trees,
                "num_burn_in": f.settings.get("num_burn_in", 250) if f.X is not None else None, "num_samples": m.num_samples,
                "num_chains": f.settings.get("num_chains"),
            }
            if f.kind == "regression":
                s["training_rmse"], s["training_pseudo_r2"] = f.fit_errors.get("rmse"), f.fit_errors.get("PseudoRsq")
                s["sigma_estimate"] = math.sqrt(float(np.mean(m.get_sigsqs())))
            else:
                if f.kind == "multiclass":
                    s["classes"], s["multiclass_method"] = [text(c) for c in m.classes], m.method
                else:
                    s["target_level"] = f.labels[0]
                s["training_misclassification"] = f.fit_errors.get("misclassification_error")
            return {name: value for name, value in s.items() if value is not None}
        numbers = m.summary_values()
        one = {name: values.ravel()[0].item() for name, values in numbers.items() if values.size == 1}
        s["num_samples"] = m.num_samples
        if f.kind == "causal":
            s |= {"method": "s_learner", "estimates": table_rows(**m.estimates), "num_flagged": int(one["num_flagged"])}
        elif f.kind == "hurdle":
            s |= {"n": int(one["num_rows"]), "num_zeros": int(one["num_zeros"]), "log_transform": bool(one["log_transform"])}
        else:
            counts: dict[str, Any] = {"subjects": int(one["num_subjects"]), "records": int(one["num_records"])}
            if f.kind == "recurrent":
                counts["events"] = int(one["num_events"])
            else:
                counts["censored"] = int(one["num_censored"])
                events = [int(v) for v in numbers["event_counts"]]
                counts["events"] = events if f.kind == "competing_risks" else events[0]
            s |= {"counts": counts, "num_grid_times": len(m.times), "first_time": min(m.times), "last_time": max(m.times), "num_event_types": len(m.roles)}
        return {**s, "conf_level": m.conf_level, "covariates": list(m.columns)}

    # ---- Fits

    def _frame(self, a: Arguments) -> Table:
        return table_of(a.get("data"), a.get("data_csv_path"))

    @staticmethod
    def _labelled(a: Arguments, column: Any) -> bool:
        """Whether a response is one of classes: text, boolean, or only the values 0 and 1"""
        return is_text(column) or all(v in (0, 1) for v in column)

    def _classification(self, column: Any) -> tuple[list[Any], list[Any]]:
        """The class of every row and the classes in order"""
        if any(is_missing(v) or v == "" for v in column):
            raise ToolError("the response has missing values: drop those rows first")
        y = class_values(column)
        classes = classes_of(y)
        if len(classes) < 2:
            raise ToolError("classification needs a response with at least two values; this one has 1")
        return y, classes

    @staticmethod
    def _labels(classes: list[Any]) -> list[str]:
        """The class whose probability is predicted, as in R: "1" of 0 and 1, else the first; and the other"""
        labels = [text(c) for c in classes]
        return ["1", "0"] if labels == ["0", "1"] else labels

    def fit_model(self, a: Arguments) -> Any:
        table = self._frame(a)
        column = column_of(table, a["response"], "response")
        X = predictors_of(table, a.get("predictors"), [a["response"]])
        task = a.get("task", "auto")
        if any(is_missing(v) for v in column):
            raise ToolError("the response has missing values: drop those rows first")
        settings = bart_settings(a)
        if a.get("tune"):
            fixed = [name for name in ("k", "nu", "q") if name in settings]
            if fixed:
                raise ToolError(f"tune chooses {', '.join(fixed)}: leave it out, or fit without tune")
        elif "k_folds" in a:
            raise ToolError("k_folds is for tune: set tune to true, or use cross_validate")
        multiclass: dict[str, Any] = {name: a[name] for name in ("multiclass_method", "class_order", "reference_class") if name in a}
        rule = float(a.get("prob_rule_class", 0.5))
        if task == "regression" or (task == "auto" and not self._labelled(a, column)):
            if is_text(column):
                raise ToolError(f'regression needs a numeric response; "{a["response"]}" is not')
            self._no_options_of_classes(multiclass, a)
            return self._add(self._fit_plain(X, column, "regression", [], rule, settings, a))
        y, classes = self._classification(column)
        if len(classes) == 2:
            self._no_options_of_classes(multiclass, {})
            labels = self._labels(classes)
            return self._add(self._fit_plain(X, [text(v) for v in y], "classification", labels, rule, settings, a))
        if "prob_rule_class" in a:
            raise ToolError("prob_rule_class is for a response of two classes")
        by_text = {text(c): c for c in classes}
        for name in ("class_order", "reference_class"):
            if name in multiclass:
                given = multiclass[name] if isinstance(multiclass[name], list) else [multiclass[name]]
                unknown = [c for c in given if c not in by_text]
                if unknown:
                    raise ToolError(f"{name}: the response has no class {', '.join(unknown)}; its classes are {', '.join(by_text)}")
                multiclass[name] = [by_text[c] for c in given] if name == "class_order" else by_text[given[0]]
        if a.get("tune"):
            settings |= self._tune_multiclass(X, y, classes, {**settings, **multiclass}, a.get("k_folds", 5))
        model = bm.bart_machine_multiclass(X, self._array(y), **settings, **multiclass, **self.threads)
        error = float(model.fit_results()["misclassified"].ravel()[0])
        return self._add(Fitted(model, "multiclass", X=X, y=y, settings=settings, fit_errors={"misclassification_error": error}))

    @staticmethod
    def _no_options_of_classes(multiclass: dict[str, Any], a: Arguments) -> None:
        if multiclass:
            raise ToolError(f"{', '.join(multiclass)}: only for a response of more than two classes")
        if "prob_rule_class" in a:
            raise ToolError("prob_rule_class is for a response of two classes")

    @staticmethod
    def _array(y: list[Any]) -> Any:
        return np.array(y, dtype=object) if any(isinstance(v, str) for v in y) else np.array(y)

    def _fit_plain(self, X: Table, y: Any, kind: str, labels: list[str], rule: float, settings: dict[str, Any], a: Arguments) -> Fitted:
        fitted = Fitted(None, kind, labels, rule, X, self._array(y), settings)
        if a.get("tune"):
            settings |= self._tune(fitted, a.get("k_folds", 5))
        fitted.model = bm.bart_machine(X, fitted.y, **self._response(fitted), **settings, **self.threads)
        fitted.fit_errors = self._errors(fitted, fitted.model.predict(X, **self.threads))
        return fitted

    def _errors(self, f: Fitted, prediction: Any) -> dict[str, Any]:
        """Of predictions of the training response"""
        if f.kind == "regression":
            return bm.regression_errors(f.y, prediction)
        e = bm.classification_errors(f.y == f.labels[0], prediction, f.prob_rule)
        rows = [{"actual": c, **{f"predicted {d}": int(n) for d, n in zip(f.labels, row)}} for c, row in zip(f.labels, e["counts"])]
        return {"confusion_matrix": rows, **{name: e[name] for name in ("misclassification_error", "brier_score", "log_loss")}}

    def _tune(self, f: Fitted, k_folds: int) -> dict[str, Any]:
        """R's bartMachineCV: the grid point with the smallest out-of-fold RMSE or Brier score"""
        self._check_folds(k_folds, len(f.y))
        trees = [f.settings["num_trees"]] if "num_trees" in f.settings else [50, 200]
        if f.kind == "regression":
            grid = [{"num_trees": m, "nu": nu, "q": q, "k": k} for k in (2, 3, 5) for nu, q in ((3, 0.9), (3, 0.99), (10, 0.75)) for m in trees]
        else:
            grid = [{"num_trees": m} for m in trees]  # the sampler finds k itself (sample_k, the default for classification)
        cv = bm.k_fold_cv(f.X, f.y, grid, k_folds=k_folds, **self._response(f), **self._without_trees(f), **self.threads)
        loss = "rmse" if f.kind == "regression" else "brier_score"
        losses = [self._errors(f, cv.predictions[:, j])[loss] for j in range(len(grid))]
        return grid[int(np.argmin(losses))]

    def _out_of_fold(self, X: Table, y: list[Any], classes: list[Any], settings: dict[str, Any], k_folds: int) -> dict[str, Any]:
        """The errors of a multiclass model in k-fold cross-validation"""
        codes = [classes.index(v) for v in y]
        if min(codes.count(c) for c in range(len(classes))) < 2:
            raise ToolError("cross-validation needs at least two rows of every class")
        folds = np.array(shuffled_folds(codes, k_folds, int(settings["seed"])))
        p = np.zeros((len(y), len(classes)))
        for fold in range(k_folds):
            out = np.flatnonzero(folds == fold).tolist()
            into = np.flatnonzero(folds != fold).tolist()
            if out:
                model = bm.bart_machine_multiclass(rows_of(X, into), self._array([y[i] for i in into]), **settings, **self.threads)
                p[out] = model.predict(new_predictors(model.columns, rows_of(X, out))[0], **self.threads)
        return multiclass_errors([text(c) for c in classes], codes, p)

    def _tune_multiclass(self, X: Table, y: list[Any], classes: list[Any], settings: dict[str, Any], k_folds: int) -> dict[str, Any]:
        self._check_folds(k_folds, len(y))
        grid = [{"num_trees": m} for m in ([settings["num_trees"]] if "num_trees" in settings else [50, 200])]
        return min(grid, key=lambda point: self._out_of_fold(X, y, classes, {**settings, **point}, k_folds)["brier_score"])

    @staticmethod
    def _check_folds(k_folds: int, n: int) -> None:
        if not 2 <= k_folds <= n:
            raise ToolError("k_folds must be at least 2 and at most the number of rows")

    def fit_causal(self, a: Arguments) -> Any:
        table = self._frame(a)
        column, treated = column_of(table, a["response"], "response"), column_of(table, a["treatment"], "treatment")
        X = predictors_of(table, a.get("predictors"), [a["response"], a["treatment"]])
        if any(is_missing(v) for v in [*column, *treated]):
            raise ToolError("the response and the treatment must have no missing values: drop those rows first")
        groups = classes_of(list(treated))
        if len(groups) != 2:
            raise ToolError(f"treatment: the column must have two values, for control and treated; it has {len(groups)}")
        given: dict[str, Any] = {name: a[name] for name in ("propensity", "exclude_flagged") if name in a}
        y: Any
        if is_text(column):
            levels = classes_of(list(column))
            if len(levels) != 2:
                raise ToolError(f"response: the outcome must be numeric or have two values; it has {len(levels)}")
            event = a.get("event_level", levels[1])
            if event not in levels:
                raise ToolError(f"event_level must be one of {', '.join(levels)}")
            given |= {"binary": True, "event_level": event}
            y = [float(v == event) for v in column]
        else:
            if "event_level" in a:
                raise ToolError("event_level is only for a text or boolean response")
            y = column
        model = bm.bart_machine_causal(X, [float(v == groups[1]) for v in treated], y, conf_level=conf_level_of(a), **given, **bart_settings(a), **self.threads)
        return self._add(Fitted(model, "causal"))

    def _grid(self, a: Arguments) -> dict[str, Any]:
        points = {"num_time_points": a["num_time_points"]} if "num_time_points" in a else {}
        return {**points, "conf_level": conf_level_of(a), **bart_settings(a), **self.threads}

    def fit_survival(self, a: Arguments) -> Any:
        table = self._frame(a)
        time = numbers_of(table, a["time"], "time")
        codes = {"TRUE": 1.0, "FALSE": 0.0}
        event = [codes.get(v, v) if isinstance(v, str) else v for v in column_of(table, a["event"], "event")]
        if any(not isinstance(v, float) or not v.is_integer() or v < 0 for v in event):
            raise ToolError("event: the column must have whole numbers without missing values: 0 for censored, 1, ..., C for the type of event")
        X = predictors_of(table, a.get("predictors"), [a["time"], a["event"]])
        competing = max(event) > 1  # type: ignore[type-var, operator]
        fit = bm.bart_machine_competing_risks if competing else bm.bart_machine_survival
        return self._add(Fitted(fit(X, time, [int(v) for v in event], **self._grid(a)), "competing_risks" if competing else "survival"))  # type: ignore[arg-type]

    def fit_recurrent(self, a: Arguments) -> Any:
        table = self._frame(a)
        end = numbers_of(table, a["end_time"], "end_time")
        histories = histories_of(a, table)
        X = predictors_of(table, a.get("predictors"), [a["end_time"], a.get("event_times_column")])
        return self._add(Fitted(bm.bart_machine_recurrent(X, histories, end, **self._grid(a)), "recurrent"))

    def fit_hurdle(self, a: Arguments) -> Any:
        table = self._frame(a)
        y = numbers_of(table, a["response"], "response")
        X = predictors_of(table, a.get("predictors"), [a["response"]])
        given = {"log_transform": a["log_transform"]} if "log_transform" in a else {}
        return self._add(Fitted(bm.bart_machine_hurdle(X, y, conf_level=conf_level_of(a), **given, **bart_settings(a), **self.threads), "hurdle"))

    # ---- Predictions

    def predict(self, a: Arguments) -> Any:
        f = self._get(a)
        m = f.model
        table = self._frame(a)
        X, warnings = new_predictors(m.columns, table)
        extra: dict[str, Any] = {"warnings": warnings} if warnings else {}
        kinds_of = {"intervals": ("regression",), "type": ("classification", "multiclass"), "rmst_horizon": ("survival", "competing_risks"),
                    "propensity_column": ("causal",), "end_time": ("recurrent",), "event_times": ("recurrent",), "event_times_column": ("recurrent",)}
        for name, kinds in kinds_of.items():
            if name in a and f.kind not in kinds and a[name] != "none":
                raise ToolError(f"{name} is for {' or '.join(kinds)} models; this one is {f.kind}")
        rows: Rows
        if f.kind == "regression":
            columns = {"prediction": m.predict(X, **self.threads)}
            intervals = a.get("intervals", "none")
            if intervals != "none":
                find, prefix = (m.calc_credible_intervals, "ci") if intervals == "credible" else (m.calc_prediction_intervals, "pi")
                ends = find(X, conf_level=conf_level_of(a), **self.threads)
                columns |= {f"{prefix}_lower": ends[:, 0], f"{prefix}_upper": ends[:, 1]}
            rows, note = table_rows(**columns), "posterior mean of f(x)"
        elif f.kind == "classification":
            p = m.predict(X, **self.threads)
            if a.get("type", "prob") == "prob":
                rows, note = table_rows(prediction=p), f'probability of "{f.labels[0]}"'
            else:
                rows, note = [{"prediction": f.labels[0 if v > f.prob_rule else 1]} for v in p], "predicted class"
        elif f.kind == "multiclass":
            p, classes = m.predict(X, **self.threads), [text(c) for c in m.classes]
            if a.get("type", "prob") == "prob":
                rows, note = [dict(zip(classes, row)) for row in p.tolist()], "probability of each class (one column per class)"
            else:
                rows, note = [{"prediction": classes[j]} for j in p.argmax(axis=1)], "predicted class (the most probable)"
        elif f.kind == "causal":
            scores = numbers_of(table, a["propensity_column"], "propensity_column") if "propensity_column" in a else None
            r = m.predict(X, new_propensity=scores, conf_level=conf_level_of(a), **self.threads)
            rows = [{**row, "mu_0": mu_0, "mu_1": mu_1} for row, mu_0, mu_1 in zip(summary_rows(r, "cate"), r["mu_0"].tolist(), r["mu_1"].tolist())]
            note = "conditional average treatment effect at each row (estimate, sd, interval), and the predicted outcome without (mu_0) and with (mu_1) treatment"
        elif f.kind == "recurrent":
            if "end_time" not in a:
                raise ToolError("end_time: recurrent-event predictions need the column of the new rows' end of follow-up")
            r = m.predict(X, histories_of(a, table), numbers_of(table, a["end_time"], "end_time"), conf_level=conf_level_of(a), **self.threads)
            rows = summary_rows(r, "expected")
            extra["records"] = table_rows(
                subject=r["record_subject"].astype(int) + 1, time=m.times[r["record_time"].astype(int)], num_previous=r["record_num_previous"],
                time_since=r["record_time_since"], y=r["record_y"], intensity=r["intensity_mean"], intensity_lower=r["intensity_lower"],
                intensity_upper=r["intensity_upper"], cumulative=r["cumulative_mean"], cumulative_lower=r["cumulative_lower"], cumulative_upper=r["cumulative_upper"])
            note = "expected number of events of each row by its end time; records holds the intensity and cumulative events at each grid time"
        elif f.kind == "hurdle":
            r = m.predict(X, conf_level=conf_level_of(a), **self.threads)
            rows = table_rows(y_hat=r["mean"], ci_lower=r["lower"], ci_upper=r["upper"], pi_lower=r["pi_lower"], pi_upper=r["pi_upper"],
                              prob_zero=r["prob_zero"], positive_mean=r["positive_mean"])
            note = "y_hat = E(y | x) with credible (ci_) and prediction (pi_) intervals, prob_zero = P(y = 0 | x), positive_mean = E(y | x, y > 0)"
        else:
            return self._curves(f, a, X, extra)
        if "output_csv_path" in a:
            write_csv(a["output_csv_path"], rows)
            extra.pop("records", None)
            return {"rows": len(rows), "columns": list(rows[0]), "written_to": a["output_csv_path"], "prediction_is": note, **extra}
        return {"prediction_is": note, "predictions": rows, **extra}

    def _curves(self, f: Fitted, a: Arguments, X: Table, extra: dict[str, Any]) -> Any:
        """Predictions of survival and competing risks"""
        r = f.model.predict(X, rmst_horizon=a.get("rmst_horizon"), conf_level=conf_level_of(a), **self.threads)
        times, n = r["times"], num_rows(X)
        out: dict[str, Any] = {
            "prediction_is": "survival curves: survival[row][time] at the grid times; also median survival (null: the curve stays above 1/2) and RMST per row",
            "times": times, "survival": r["survival_mean"].T, "survival_lower": r["survival_lower"].T, "survival_upper": r["survival_upper"].T,
        }
        average = r["average_survival_mean"], r["average_survival_lower"], r["average_survival_upper"]
        out["average_survival"] = table_rows(time=times, estimate=average[0], lower=average[1], upper=average[2])
        if f.kind == "competing_risks":
            causes = range(f.model.num_events)
            for name, part in (("incidence", "mean"), ("incidence_lower", "lower"), ("incidence_upper", "upper")):  # times x (rows of cause 1, rows of cause 2, ...)
                out[name] = {f"cause_{c + 1}": r[f"incidence_{part}"][:, c * n:(c + 1) * n].T for c in causes}
            out["average_incidence"] = [
                {"event": c + 1, **row} for c in causes
                for row in table_rows(time=times, **{to: r[f"average_incidence_{part}"][:, c] for to, part in (("estimate", "mean"), ("lower", "lower"), ("upper", "upper"))})
            ]
        out["median_survival"] = table_rows(estimate=r["median_estimate"], lower=r["median_lower"], upper=r["median_upper"])
        out |= {"rmst": summary_rows(r, "rmst"), "average_rmst": summary_rows(r, "average_rmst"), "rmst_horizon": r["rmst_horizon"][0]}
        if "output_csv_path" in a:  # the main table: a row per row and time
            rows = [{"row": i + 1, "time": t, "survival": r["survival_mean"][j, i], "survival_lower": r["survival_lower"][j, i], "survival_upper": r["survival_upper"][j, i],
                     **{f"incidence_cause_{c + 1}": r["incidence_mean"][j, c * n + i] for c in range(f.model.num_events) if f.kind == "competing_risks"}}
                    for i in range(n) for j, t in enumerate(times)]
            write_csv(a["output_csv_path"], [{k: v if isinstance(v, int) else float(v) for k, v in row.items()} for row in rows])
            return {"rows": len(rows), "columns": list(rows[0]), "written_to": a["output_csv_path"], "prediction_is": "survival curves, a line per row and grid time",
                    **{name: out[name] for name in ("median_survival", "rmst", "rmst_horizon")}, **extra}
        return {**out, **extra}

    def hazard_ratio(self, a: Arguments) -> Any:
        f = self._get(a, "hazard_ratio", ("survival", "competing_risks"))
        groups = [new_predictors(f.model.columns, table_of(a.get(name), a.get(f"{name}_csv_path"), name)) for name in ("data_1", "data_0")]
        event = a.get("event", 1)
        if not 1 <= event <= f.model.num_events:
            raise ToolError(f"event must be a type of event of the model: 1 to {f.model.num_events}")
        r = f.model.bart_machine_hazard_ratio(groups[0][0], groups[1][0], event=event, conf_level=conf_level_of(a, f.model.conf_level), **self.threads)
        times = [text(float(t)) for t in f.model.times] + ["average"]
        warnings = groups[0][1] + groups[1][1]
        return {"hazard_ratio": table_rows(time=times, estimate=r["mean"], median=r["median"], lower=r["lower"], upper=r["upper"]),
                "note": 'one row per grid time and a last row "average"; estimate is the posterior mean of the ratio', **({"warnings": warnings} if warnings else {})}

    # ---- What is in a model

    def _printed(self, f: Fitted) -> str:
        return str(f.model.summary(labels=f.labels, prob_rule_class=f.prob_rule) if f.kind == "classification" else f.model)

    def summarize_model(self, a: Arguments) -> Any:
        f = self._get(a)
        if a.get("plot"):
            if f.kind != "regression":
                raise ToolError(f"plot: the plot of the fitted against the actual values is for regression models; this one is {f.kind}")
            self._get_with_data(a, "the plot of the fitted against the actual values", ("regression",))
        m, s, printed = f.model, self._summary(a["model_id"], f), self._printed(f)
        if f.kind in ("regression", "classification"):
            c = m.convergence()
            numbers: dict[str, Any] = {
                "version": bm.engine_version(), "pred_type": f.kind, "n": s.get("n"), "p": len(m.features), "num_trees": m.num_trees, "num_burn_in": s.get("num_burn_in"),
                "num_samples": m.num_samples, "num_chains": s.get("num_chains"), "rhat": c.rhat, "rhat_of": "sigsq" if f.kind == "regression" else "num leaves",
            }
            if f.kind == "regression":
                numbers["sigsq_mean"] = float(np.mean(m.get_sigsqs()))
            numbers |= f.fit_errors
            if f.kind == "regression" and f.X is not None:
                numbers["normality_p_val"] = printed_number(printed, "normality of residuals:")
                numbers["zero_mean_p_val"] = printed_number(printed, "zero-mean noise:")
            counts = m.get_var_counts_over_chain().sum(axis=0).tolist()
            terms = [{"term": name, "inclusion_proportion": share, "count": count} for (name, share), count in zip(m.get_var_props_over_chain().items(), counts)]
            s |= {"summary": {name: v for name, v in numbers.items() if v is not None}, "inclusion": sorted(terms, key=lambda t: -t["count"])[:20]}
        return with_plot(a, {**s, "printed_summary": printed.rstrip()}, lambda: bm.plots.plot_y_vs_yhat(m, f.X, f.y, **self.threads), 700, 700)

    def variable_importance(self, a: Arguments) -> Any:
        f = self._get_with_data(a, "variable_importance", ("regression", "classification"))
        imp = bm.investigate_var_importance(f.X, f.y, num_replicates=a.get("num_replicates", 5), **self._response(f), **self._without_trees(f), **self.threads)
        rows = table_rows(predictor=imp.features, inclusion_proportion=list(imp.mean.values()), sd=list(imp.sd.values()))
        return with_plot(a, {"importance": sorted(rows, key=lambda r: -r["inclusion_proportion"])}, imp.figure, width_for(f))

    def variable_selection(self, a: Arguments) -> Any:
        f = self._get_with_data(a, "variable_selection", ("regression", "classification"))
        permutations = a.get("num_permutations", 50)
        options: Any = {**self._without_trees(f), **({"num_chains": 1} if f.kind == "regression" else {})}  # as in R
        found = bm.var_selection_by_permute(f.X, f.y, num_permutations=permutations, num_replicates=a.get("num_replicates", 5), **self._response(f),
                                            options=options, **self.threads)
        note = "local is the most inclusive rule, global_max the most conservative"
        if permutations < 19:
            note += "; with fewer than 19 permutations no rule keeps its level of 5%: use more"
        answer = {"selected_local": found.local, "selected_global_max": found.global_max, "selected_global_se": found.global_se, "note": note}
        return with_plot(a, answer, found.figure, width_for(f), 800)

    def importance_test(self, a: Arguments) -> Any:
        f = self._get_with_data(a, "importance_test", ("regression", "classification"))
        tested = a.get("predictors") or None
        unknown = [name for name in tested or [] if name not in f.model.columns]
        if unknown:
            raise ToolError(f"predictors: the model has no predictor {', '.join(unknown)}; it has {', '.join(f.model.columns)}")
        if f.prob_rule != 0.5:
            raise ToolError("importance_test compares classes at a probability of 0.5: fit the model without prob_rule_class")
        t = bm.cov_importance_test(f.X, f.y, tested, num_permutations=a.get("num_permutations", 100), **self._response(f), **f.settings, **self.threads)
        shares = (0, 0.05, 0.5, 0.95, 1)
        answer = {"pval": t.p_value, "observed_error_estimate": t.fit,
                  "permuted_error": dict(zip(("0%", "5%", "50%", "95%", "100%"), np.quantile(t.permuted_fits, shares).tolist())),
                  "tested": tested or "all predictors (omnibus)",
                  "note": "the error is the pseudo-R^2 for regression and the misclassification error for classification; a small pval means the predictors matter"}
        return with_plot(a, answer, t.figure)

    def error_assumptions(self, a: Arguments) -> Any:
        f = self._get_with_data(a, "error_assumptions", ("regression",))
        fitted = f.model.predict(f.X, **self.threads)
        residuals = f.y - fitted
        fitted = np.array([float(f"{v:.12g}") for v in fitted])  # rows with the same trees, whose sums can differ in the last bit, share a bin
        ends = np.unique(np.quantile(fitted, np.linspace(0, 1, 11)))
        bins = np.clip(np.searchsorted(ends, fitted, side="left") - 1, 0, max(len(ends) - 2, 0))
        spread = []
        for b in range(max(len(ends) - 1, 1)):
            inside = residuals[bins == b]
            if len(inside):
                low, high = ends[b], ends[min(b + 1, len(ends) - 1)]
                spread.append({"fitted_decile": f"{'[' if b == 0 else '('}{low:.3g},{high:.3g}]", "mean_fitted": float(fitted[bins == b].mean()),
                               "residual_sd": float(inside.std(ddof=1)) if len(inside) > 1 else None, "n": len(inside)})
        answer = {"normality_pval": printed_number(self._printed(f), "normality of residuals:"), "residual_sd": float(residuals.std(ddof=1)), "residual_sd_by_fitted": spread,
                  "note": "a small normality_pval (Shapiro-Wilk, to 5 decimals) suggests non-normal errors; a residual_sd that grows or shrinks across deciles suggests heteroskedasticity"}

        def figure() -> Stacked:  # the plots of the package's two checks; the test that is not shown is the quickest
            normality = undrawn(lambda: f.model.check_assumption_error_normality())
            spread_check = undrawn(lambda: f.model.check_assumption_homoskedasticity(f.X, tests="white", **self.threads))
            return Stacked(normality.figure, spread_check.figure)

        return with_plot(a, answer, figure, 700, 900)

    def convergence_diagnostics(self, a: Arguments) -> Any:
        f = self._get(a, "convergence_diagnostics", ("regression", "classification"))
        if f.X is None:
            raise ToolError("a loaded model has no record of its chains: refit it with num_chains = 4 to check convergence")
        if f.settings["num_chains"] == 1:
            raise ToolError("this model has one chain: refit with num_chains = 4 to check convergence")
        r = f.model.bart_machine_convergence_diagnostics(f.X, **self.threads).results
        one = {name: float(np.ravel(r[name])[0]) for name in ("converged", "max_rhat", "rhat_threshold", "num_chains", "draws_per_chain")}
        table = table_rows(
            quantity=[f"f(x_{int(row) + 1})" if code == 3 else QUANTITIES[int(code)] for code, row in zip(r["quantity"], r["row"])],
            row=r["row"] + 1,  # from 1, as in R
            rhat=r["rhat"], ess_bulk=r["ess_bulk"], ess_tail=r["ess_tail"], flag=r["flag"] == 1, geweke_z_max=r["geweke_z_max"], geweke_flag=r["geweke_flag"] == 1)
        good = None if math.isnan(one["converged"]) else one["converged"] == 1
        answer = {**one, "converged": good, "diagnostics": table[:MAX_DIAGNOSTICS],
                  "advice": "converged" if good else "not converged: refit with larger num_burn_in and num_samples"}
        return with_plot(a, answer, lambda: bm.plots.plot_convergence_diagnostics(f.model), 1000, 750)

    def partial_dependence(self, a: Arguments) -> Any:
        f = self._get_with_data(a, "partial_dependence", ("regression", "classification"))
        name, level = a["predictor"], conf_level_of(a)
        assert f.X is not None
        columns = f.model.columns
        numeric = [c for c, levels in columns.items() if levels is None]
        indicators = {f"{c}_{v}": (c, v) for c, levels in columns.items() if levels is not None for v in levels}
        if name in numeric:
            x = np.array(f.X[name], dtype=float)
        elif name in indicators:
            column, value = indicators[name]
            x = np.array([math.nan if v is None else float(v == value) for v in f.X[column]])
        else:
            raise ToolError(f'predictor: "{name}" is not one of {", ".join([*numeric, *indicators])}')
        values = np.unique(np.quantile(x[~np.isnan(x)], PD_QUANTILES))
        if len(values) < 2:
            raise ToolError(f'"{name}" has the same value at all the quantiles: there is no dependence to show')
        result = undrawn(lambda: f.model.pd_plot(f.X, name, values, conf_level=level, plot=bool(a.get("plot")), **self.threads))
        draws = result.averages
        lower, upper = np.quantile(draws, ((1 - level) / 2, 1 - (1 - level) / 2), axis=1)
        out = {"predictor": name, "partial_dependence": table_rows(value=values, average_prediction=draws.mean(axis=1), lower=lower, upper=upper)}
        if f.kind == "classification":
            out["note"] = f'on the probit scale of the probability of "{f.labels[0]}"'
        return with_plot(a, out, lambda: result.figure)

    def cross_validate(self, a: Arguments) -> Any:
        table = self._frame(a)
        column = column_of(table, a["response"], "response")
        X = predictors_of(table, None, [a["response"]])
        if any(is_missing(v) for v in column):
            raise ToolError("the response has missing values: drop those rows first")
        folds = a.get("k_folds", 5)
        self._check_folds(folds, len(column))
        settings = {"num_trees": 50, **bart_settings(a)}
        if self._labelled(a, column):
            y, classes = self._classification(column)
            if len(classes) > 2:
                return {"task": "multiclass", **self._out_of_fold(X, y, classes, settings, folds)}
            f = Fitted(None, "classification", self._labels(classes), X=X, y=self._array([text(v) for v in y]), settings=settings)
        else:
            f = Fitted(None, "regression", X=X, y=self._array(column), settings=settings)
        cv = bm.k_fold_cv(f.X, f.y, k_folds=folds, **self._response(f), **settings, **self.threads)
        return {"task": f.kind, **self._errors(f, cv.predictions[:, 0])}

    def linearity_test(self, a: Arguments) -> Any:
        table = self._frame(a)
        y = numbers_of(table, a["response"], "response")
        X = predictors_of(table, a.get("predictors"), [a["response"]])
        t = bm.linearity_test(X, y, num_permutations=a.get("num_permutations", 100), **bart_settings(a), **self.threads)
        answer = {"pval": t.p_value, "observed_error_estimate": t.fit,
                  "note": "a small pval means BART finds structure in the linear model's residuals, i.e. the relationship is not linear"}
        return with_plot(a, answer, t.figure)

    # ---- Files

    def save_model(self, a: Arguments) -> Any:
        f, path = self._get(a), a["path"]
        f.model.bart_machine_save(path)
        out: dict[str, Any] = {"saved": path, "format": "bart"}
        if f.kind == "classification":
            out["class_labels"] = f.labels
            self.saved_labels[os.path.realpath(path)] = f.labels
        return out

    def load_model(self, a: Arguments) -> Any:
        path = a["path"]
        if not os.path.isfile(path):
            raise ToolError(f"path: no file at {path}")
        with open(path, "rb") as file:
            data = file.read()
        if not data.startswith(MAGIC):
            raise ToolError(f"the file is not a bartMachine model file; if it is an RDS file, {R_SERVER.replace('has it', 'reads it')}")
        try:
            model = bm.from_bytes(data)
            if isinstance(model, (bm.BcfModel, bm.ExtendedModel)):  # the package has them, the tools of this server do not yet
                raise ValueError(f"its kind is {model.kind}")
        except (ValueError, RuntimeError) as e:
            raise ToolError(f"the model cannot be loaded here: {e}. Models that only R fits (Bayesian causal forests, ordinal, censored, ...) load in the R server") from None
        given = a.get("class_labels")
        if isinstance(model, bm.BartMachine):
            if not model.classification:
                f = Fitted(model, "regression")
            else:
                labels = given or self.saved_labels.get(os.path.realpath(path))
                if given is not None and (len(given) != 2 or given[0] == given[1]):
                    raise ToolError("class_labels must be the two labels, the one whose probability the model predicts first")
                out = self._add(Fitted(model, "classification", labels or ["1", "0"]))
                return out if labels else {**out, "note": "the file has no class labels, so they are 1 (whose probability is predicted) and 0: give class_labels for others"}
        else:
            f = Fitted(model, "multiclass" if isinstance(model, bm.MulticlassModel) else model.kind)
        if given is not None:
            raise ToolError("class_labels is only for a classification of two classes")
        return self._add(f)

    def list_models(self, a: Arguments) -> Any:
        return [self._summary(id, f) for id, f in self.models.items()]
