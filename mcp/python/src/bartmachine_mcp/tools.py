"""The tools, on the package bartmachine. Their names, arguments and answers are those of the R server (R/inst/mcp/bartmachine_mcp.R); the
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
#: The arguments that only the R server has
R_ARGUMENTS = {"load_model": {"allow_rds": "reading RDS files"}}
R_VALUES = {("save_model", "format", "rds"): "the format rds"}

#: What a Bayesian causal forest does not take (R's BCF_ARGUMENTS has the others)
NOT_FOR_BCF = ("sparse", "sparse_covariates_only", "use_missing_data", "missing_indicators")
#: The names by which R's server takes a text column for true
TRUE_TEXTS = ("TRUE", "true", "1", "yes")
#: The arguments that cross_validate takes for an ordinal model only
ORDINAL_PARTS = ("ordinal_link", "linear_covariates", "random_intercepts")
#: The tools for the mean of y, which refuse a quantile model
NOT_FOR_QUANTILES = ("variable_importance", "variable_selection", "importance_test", "error_assumptions", "check_assumption_homoskedasticity",
                     "check_assumption_independence", "partial_dependence")
#: The errors of a quantile model: the mean check loss, the pseudo R^1 and the share of the responses at most their prediction
QUANTILE_ERRORS = ("check_loss", "PseudoR1", "share_below")
#: The arguments of a model whose noise varies, which tune and cross_validate take too
NOISE = ("heteroskedastic", "variance_prior_sd")
#: The arguments of fit_model that make the sampler do more than the trees
ADDITIONS = ("censored_column", "upper_column", *NOISE, "nonparametric_errors", "error_prior", "linear_covariates", "random_intercepts")
BART_OPTIONS = ("num_trees", "num_burn_in", "num_samples", "num_chains", "seed", "k", "alpha", "beta", "q", "nu", "sparse", "use_missing_data", "missing_indicators")
#: Of a model of log(y) (response_transform log), whose predictions are on the scale of y and all else about log(y)
LOG_SCALE = "log(y): these numbers are about the model of log(y), so they do not compare with those of a model of y; predict and cross_validate are on the scale of y"
NO_PREDICTION_INTERVALS = ("intervals: a quantile model has no prediction intervals; for an interval that contains a new y with probability 0.9, fit two models, "
                           "with quantile 0.05 and 0.95, and take their predictions")
UNRELIABLE_MEANS = ("the predictions of {} rows are posterior means that a few extreme draws rule, so they can be far too large: use "
                    "summarize_posterior_via median")
ORDINAL_DEPENDENCE = "average_prediction is the average probability of the level; in latent it is the average latent mean, whose larger values mean higher levels"
CALIBRATED_CLASSES = ("bins has groups of rows with similar probabilities: observed is the share with the level, with its interval; calibration_error is the mean distance of "
                      "observed from predicted. location: is the level as frequent as predicted; spread: positive for probabilities too close to 0 and 1, negative for too cautious ones")
CALIBRATED_INTERVALS = ("coverage: the share of the responses in the central prediction interval of each level, with its interval. location: positive for responses above their "
                        "predictions; spread: positive for intervals that are too narrow, negative for too wide; omnibus: these and skewness together. coverage_by_prediction and the test "
                        "coverage: the share in the 90% intervals, in groups by the size of the prediction; a small p_value: they do not hold for small or for large predictions, "
                        "and heteroskedastic may help")
DENSITIES = ("log_density is a sum over the rows; compare it only between models of the same rows and response, with the same seed and k_folds. A difference within about 2 of its "
             "difference_se of 0 decides nothing")
SHOWN_LEVELS = (0.5, 0.8, 0.9, 0.95)  # of the coverage of the prediction intervals in an answer
PD_QUANTILES = (0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95)
#: The quantities of the convergence diagnostics by the package's codes, under R's names; 3 is f(x) at a training row
QUANTITIES = {0: "sigsq", 1: "k", 2: "num_leaves", 5: "tau_sq"}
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
    X: Table | None = None  # the data of the fit without the response, of the kinds whose tools need them
    y: Any = None
    settings: dict[str, Any] = field(default_factory=dict)
    fit_errors: dict[str, Any] = field(default_factory=dict)  # of the training data
    multiclass: dict[str, Any] = field(default_factory=dict)  # the options of a multiclass model besides the settings
    ordinal: dict[str, Any] = field(default_factory=dict)  # the levels of an ordinal model and its options besides the settings
    conf_level: float = 0.95  # of the intervals of a Bayesian causal forest
    log: bool = False  # a model of log(y); y is the response as it was given
    y_upper: Any = None  # of a censored regression: the upper ends of y, infinite where it is right-censored

    @property
    def extended(self) -> bool:
        """Whether the package has it as an ExtendedModel: one with additions to the sampler, or a model of log(y) or of a quantile"""
        return isinstance(self.model, bm.ExtendedModel)

    @property
    def quantile(self) -> float | None:
        """The probability of a quantile model"""
        return self.model.quantile if self.extended else None

    @property
    def additions(self) -> bool:
        """Whether the sampler does more than the trees: a linear part, random intercepts, censoring, heteroskedastic noise, nonparametric errors, an ordinal response"""
        m = self.model
        return self.extended and bool(m.linear_covariates or m.random_intercepts or m.censored or m.heteroskedastic or m.nonparametric_errors or m.ordinal)

    @property
    def modelled(self) -> Any:
        """The training response on the scale on which it is modelled"""
        return np.log(self.y) if self.log else self.y

    @property
    def trees(self) -> Any:
        """The trees as a plain model"""
        return self.model.trees if self.extended else self.model

    def fitted(self, threads: dict[str, Any]) -> Any:
        """The predictions of the training response, on the scale on which it is modelled"""
        if self.log:
            return self.model.fit_results()["in_sample_mean"]
        p = self.model.predict(self.X, **threads)
        return p["mean"] if self.extended else p


@dataclass
class Drawn:
    """The answer of a tool with its plot, as a PNG file"""

    answer: Any
    png: bytes


def with_plot(a: Arguments, answer: Any, figure: Callable[[], bm.Figure | Stacked], width: int = 800, height: int = 600) -> Any:
    """The answer, and the figure if the call asks for it: not by default, since an image costs the client far more than the numbers"""
    return Drawn(answer, figure().png(width, height)) if a.get("plot") else answer


def counting_unreliable_means(make: Callable[[], Any]) -> tuple[Any, list[str]]:
    """What a function of the package returns, and its warning about unreliable means, if it gave it, in the words of this server. Its other warnings are given again, for the log."""
    with python_warnings.catch_warnings(record=True) as caught:
        python_warnings.simplefilter("always")
        result = make()
    unreliable = []
    for w in caught:
        found = re.match(r"The predictions of (\d+) of the \d+ rows are posterior means", str(w.message))
        if found:
            unreliable.append(UNRELIABLE_MEANS.format(found[1]))
        else:
            python_warnings.warn_explicit(w.message, w.category, w.filename, w.lineno)
    return result, unreliable


def undrawn(make: Callable[[], Any]) -> Any:
    """What a function of the package returns that also draws its plot with matplotlib, or warns that it cannot: only the figure in the result is wanted"""
    with python_warnings.catch_warnings():
        python_warnings.simplefilter("ignore")
        result = make()
    if "matplotlib.pyplot" in sys.modules:
        sys.modules["matplotlib.pyplot"].close("all")
    return result


class Stacked:
    """Figures one above the other, as one picture. heights: in pixels; by default all have the same share of the picture"""

    def __init__(self, *figures: bm.Figure, heights: list[int] | None = None) -> None:
        self.figures, self.heights = figures, heights

    def png(self, width: int, height: int) -> bytes:
        heights = self.heights or [height // len(self.figures)] * len(self.figures)
        pixels = np.concatenate([figure.pixels(width, h) for figure, h in zip(self.figures, heights)])
        rows = np.concatenate([np.zeros((len(pixels), 1), dtype=np.uint8), pixels.reshape(len(pixels), -1)], axis=1)  # a filter byte before every row: none

        def chunk(kind: bytes, data: bytes) -> bytes:
            return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))

        header = struct.pack(">IIBBBBB", width, len(pixels), 8, 6, 0, 0, 0)  # 8 bits per channel, RGBA
        return b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header) + chunk(b"IDAT", zlib.compress(rows.tobytes(), 9)) + chunk(b"IEND", b"")


def with_plots(a: Arguments, answer: Any, check: bm.ModelCheck, *heights: int) -> Any:
    """The answer with the plots of a check of a model, of these heights, if the call asks for them"""
    return with_plot(a, answer, lambda: Stacked(*check.figures.values(), heights=list(heights)))


def with_scale(f: Fitted, answer: dict[str, Any]) -> dict[str, Any]:
    """The answer, which says so if it is about log(y)"""
    return {**answer, "scale": LOG_SCALE} if f.log else answer


def wants_log(a: Arguments, column: Any, regression: bool) -> bool:
    """Whether the call asks for a model of log(y), after checking that the response can have one"""
    if a.get("response_transform", "none") == "none":
        return False
    if "censored_column" in a or "upper_column" in a:
        raise ToolError("response_transform log does not take censored_column or upper_column: give the logarithm of the response (and of the upper ends) instead")
    if not regression:
        raise ToolError("response_transform: only for a regression")
    not_positive = sum(v <= 0 for v in column)
    if not_positive:
        raise ToolError(f"response_transform log needs a response above 0, but {not_positive} of the {len(column)} values are not; for a response with zeros use fit_hurdle")
    return True


def wants_quantile(a: Arguments, regression: bool) -> dict[str, float]:
    """The option of a quantile model if the call asks for one, after checking that the other arguments and the response allow it"""
    if "quantile" not in a:
        return {}
    if not 0 < a["quantile"] < 1:
        raise ToolError("quantile must be a number strictly between 0 and 1")
    if not regression:
        raise ToolError("quantile: only for a regression")
    if "censored_column" in a or "upper_column" in a:
        raise ToolError("quantile does not take censored_column or upper_column")
    if a.get("heteroskedastic"):
        raise ToolError("quantile does not take heteroskedastic: each quantile has trees of its own, so it needs no model of the variance")
    if a.get("response_transform") == "log":
        raise ToolError("quantile does not take response_transform log: give the logarithm of the response instead, and take exp() of the predictions and the credible intervals")
    if a.get("tune"):
        raise ToolError("quantile does not take tune: compare settings with cross_validate, which takes quantile and gives the check loss")
    return {"quantile": float(a["quantile"])}


def noise_advice(f: Fitted) -> str:
    """What to try when a check of the noise fails"""
    if f.log:
        return "fit_model heteroskedastic true, with response_transform log"
    return "fit_model heteroskedastic true or, for a positive right-skewed response, response_transform log"


def width_for(f: Fitted) -> int:
    """Room for a name per predictor under the axis"""
    return min(1600, max(800, 100 + 20 * len(f.trees.features)))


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
        items = wanted.get("items", {})
        if types == ["array"] and items.get("type") == "string":
            value = [v if isinstance(v, str) else text(v) for v in value]
        choices = wanted.get("enum") or items.get("enum")
        if choices and any(v not in choices for v in (value if types == ["array"] else [value])):
            raise ToolError(f"{name} must be {'among' if types == ['array'] else 'one of'} {', '.join(choices)}")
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
        self.count = 0
        self.tools: dict[str, Callable[[Arguments], Any]] = {d["name"]: getattr(self, d["name"]) for d in DEFINITIONS}

    def call(self, name: str, arguments: Any) -> Any:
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
        if fitted.quantile is not None and tool in NOT_FOR_QUANTILES:
            raise ToolError(f"{tool} does not take quantile models; this one is of the {text(fitted.quantile)} quantile")
        if fitted.X is None:
            raise ToolError(f"{tool} needs the training data, which a loaded model does not have: fit the model again")
        return fitted

    def _get_plain(self, a: Arguments, tool: str, kinds: tuple[str, ...]) -> Fitted:
        """A model that its data and settings give again, for the tools that fit more of them"""
        fitted = self._get_with_data(a, tool, kinds)
        if fitted.additions and fitted.kind != "ordinal":
            raise ToolError(f"{tool} does not take models with linear_covariates, random_intercepts, censoring, heteroskedastic noise or nonparametric_errors")
        return fitted

    @staticmethod
    def _without_trees(fitted: Fitted) -> dict[str, Any]:
        """The settings for the functions that fit more models of the same data with numbers of trees of their own"""
        return {name: value for name, value in fitted.settings.items() if name != "num_trees"}

    @staticmethod
    def _response(fitted: Fitted) -> dict[str, Any]:
        """How the functions of the package shall take the response, and for an ordinal model its parts"""
        if fitted.kind == "ordinal":
            return fitted.ordinal
        return {"classification": True, "positive_class": fitted.labels[0]} if fitted.kind == "classification" else {"classification": False}

    def _summary(self, id: str, f: Fitted) -> dict[str, Any]:
        m = f.model
        s: dict[str, Any] = {"model_id": id, "kind": f.kind}
        if f.kind in ("regression", "classification", "multiclass", "ordinal"):
            s |= {
                "task": f.kind, "n": None if f.X is None else num_rows(f.X), "num_predictors": len(m.columns), "predictors": list(m.columns), "num_trees": f.trees.num_trees,
                "num_burn_in": f.settings.get("num_burn_in", 250) if f.X is not None else None, "num_samples": m.num_samples,
                "num_chains": f.settings.get("num_chains"),
            }
            if f.kind == "regression":
                if f.log:
                    s = with_scale(f, {**s, "response_transform": "log"})
                if f.quantile is None:
                    s["training_rmse"], s["training_pseudo_r2"] = f.fit_errors.get("rmse"), f.fit_errors.get("PseudoRsq")
                    if f.extended and m.heteroskedastic:  # its sigma is a constant; a loaded model does not know the noise of its training rows
                        s |= {name: value for name, value in m.summary_values().items() if name.startswith("noise_sd_") and not math.isnan(value)}
                    else:
                        s["sigma_estimate"] = math.sqrt(float(np.mean(f.trees.get_sigsqs())))
                else:  # no sigma: that of the model is not the noise's
                    s |= {"quantile": f.quantile, "k": m.summary_values().get("prior_k"), "training_check_loss": f.fit_errors.get("check_loss"),
                          "training_pseudo_r1": f.fit_errors.get("PseudoR1"), "training_share_below": f.fit_errors.get("share_below")}
                if f.extended and m.censored:
                    s["censored"] = True
                if f.extended and m.nonparametric_errors:
                    s |= {"nonparametric_errors": True, "mean_num_clusters": m.summary_values()["num_clusters_mean"]}
            else:
                if f.kind == "multiclass":
                    s["classes"], s["multiclass_method"] = [text(c) for c in m.classes], m.method
                elif f.kind == "ordinal":
                    s["classes"] = m.classes
                else:
                    s["target_level"] = f.labels[0]
                s["training_misclassification"] = f.fit_errors.get("misclassification_error")
            return {name: value for name, value in s.items() if value is not None}
        numbers = m.summary_values()
        if isinstance(m, bm.BcfModel):
            covariates = {"covariates": list(m.columns)}
            if f.kind == "causal":
                return {**s, "num_samples": m.num_samples, "method": "bcf", "estimates": table_rows(**m.estimates),
                        "num_flagged": int(numbers["num_flagged"].ravel()[0]), "conf_level": f.conf_level, **covariates}
            draws = numbers["ate_draws"].ravel()
            lower, upper = np.quantile(draws, (0.025, 0.975))
            return {**s, "num_samples": m.num_samples, "ate": draws.mean(), "ate_lower": lower, "ate_upper": upper, "num_trees": m.num_trees,
                    "num_effect_trees": m.num_effect_trees, **covariates}
        one = {name: values.ravel()[0].item() for name, values in numbers.items() if values.size == 1}
        s["num_samples"] = m.num_samples
        if f.kind == "causal":
            s |= {"method": "s_learner", "estimates": table_rows(**m.estimates), "num_flagged": int(one["num_flagged"])}
        elif f.kind == "hurdle":
            s |= {"n": int(one["num_rows"]), "num_zeros": int(one["num_zeros"]), "log_transform": bool(one["log_transform"])}
        elif f.kind == "count":
            s |= {"n": int(one["num_rows"]), "family": m.family, "base_rate": one["base_rate"], "prior_sd": one["prior_sd"]}
            if m.family == "negative_binomial":
                s |= {"dispersion": one["dispersion_mean"], "dispersion_lower": one["dispersion_lower"], "dispersion_upper": one["dispersion_upper"]}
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
        X = predictors_of(table, a.get("predictors"), [a["response"], a.get("censored_column"), a.get("upper_column")])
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
        parts = self._parts(a, table, X)
        if "ordered_levels" in a:
            wants_quantile(a, False)
            wants_log(a, column, False)
            self._no_options_of_classes(multiclass, a)
            return self._add(self._fit_ordinal(X, column, parts, settings, a))
        if "ordinal_link" in a:
            raise ToolError("ordinal_link is for an ordinal model: give ordered_levels, the levels of the response from lowest to highest")
        if set(parts) - set(NOISE) and a.get("tune") and "quantile" not in a:
            raise ToolError(f"tune does not take models with {', '.join(name for name in ADDITIONS if name in a and name not in NOISE)}: fit without tune")
        rule = float(a.get("prob_rule_class", 0.5))
        if task == "regression" or (task == "auto" and not self._labelled(a, column)):
            if is_text(column):
                raise ToolError(f'regression needs a numeric response; "{a["response"]}" is not')
            self._no_options_of_classes(multiclass, a)
            quantile = wants_quantile(a, True)
            return self._add(self._fit_plain(X, column, "regression", [], rule, settings, a, {**parts, **quantile}, wants_log(a, column, True)))
        wants_quantile(a, False)
        wants_log(a, column, False)
        only_regression = [name for name in ("censored_column", "upper_column", "heteroskedastic", "nonparametric_errors", "error_prior") if a.get(name)]
        if only_regression:
            raise ToolError(f"{', '.join(only_regression)}: only for a regression")
        y, classes = self._classification(column)
        if parts and len(classes) > 2:
            raise ToolError(f"{', '.join(name for name in ADDITIONS if name in a)}: not for a response of more than two classes, unless ordered_levels makes the model ordinal")
        if len(classes) == 2:
            self._no_options_of_classes(multiclass, {})
            labels = self._labels(classes)
            return self._add(self._fit_plain(X, [text(v) for v in y], "classification", labels, rule, settings, a, parts))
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
        return self._add(Fitted(model, "multiclass", X=X, y=y, settings=settings, fit_errors={"misclassification_error": error}, multiclass=multiclass))

    @staticmethod
    def _noise(a: Arguments) -> dict[str, Any]:
        """The forest of the variance of the noise, if the call asks for it, with its prior"""
        if "variance_prior_sd" in a and not a.get("heteroskedastic"):
            raise ToolError("variance_prior_sd needs heteroskedastic true")
        return {name: a[name] for name in NOISE if name in a} if a.get("heteroskedastic") else {}

    @staticmethod
    def _parts(a: Arguments, table: Table, X: Table) -> dict[str, Any]:
        """The additions to the sampler that the call asks for, as the package takes them"""
        out: dict[str, Any] = {}
        if "censored_column" in a and "upper_column" in a:
            raise ToolError("give censored_column or upper_column, not both")
        if "censored_column" in a:
            out["censored"] = Session._censored(table, a["censored_column"])
        if "upper_column" in a:
            out["y_upper"] = numbers_of(table, a["upper_column"], "upper_column")
        out |= Session._noise(a)
        if a.get("nonparametric_errors"):
            out["nonparametric_errors"] = True
        if a.get("error_prior"):
            out["error_prior"] = a["error_prior"]
        linear = a.get("linear_covariates") or []
        for argument, names in (("linear_covariates", linear), ("random_intercepts", [a["random_intercepts"]] if "random_intercepts" in a else [])):
            unknown = [name for name in names if name not in X]
            if unknown:
                raise ToolError(f"{argument}: no predictor {', '.join(unknown)}; the predictors are {', '.join(X)}")
        if linear:
            out["linear_covariates"] = linear
        if "random_intercepts" in a:
            name = out["random_intercepts"] = a["random_intercepts"]
            X[name] = [None if is_missing(v) else text(v) for v in X[name]]  # numbers are labels of groups here
        return out

    def _fit_ordinal(self, X: Table, column: Any, parts: dict[str, Any], settings: dict[str, Any], a: Arguments) -> Fitted:
        for name in ("censored_column", "upper_column", "heteroskedastic", "nonparametric_errors", "error_prior"):
            if a.get(name):
                raise ToolError(f"{name}: only for a regression")
        y, ordinal = self._ordered(column, a, parts)
        if a.get("tune"):  # R's bartMachineCV: the setting with the smallest out-of-fold ranked probability score
            folds = a.get("k_folds", 5)
            self._check_folds(folds, len(y))
            trees = {"num_trees_cvs": [settings.pop("num_trees")]} if "num_trees" in settings else {}
            cv = bm.bart_machine_cv(X, y, k_folds=folds, **trees, **ordinal, **settings, **self.threads)
            model = cv.model
            settings["num_trees"] = int(cv.cv_stats["num_trees"][0])
            if ordinal.get("ordinal_link") != "cloglog":  # which has no k
                settings["k"] = float(cv.cv_stats["k"][0])
        else:
            model = bm.bart_machine_ordinal(X, y, **ordinal, **settings, **self.threads)
        error = float(model.fit_results()["misclassification_error"].ravel()[0])
        return Fitted(model, "ordinal", X=X, y=y, settings=settings, fit_errors={"misclassification_error": error}, ordinal=ordinal)

    @staticmethod
    def _ordered(column: Any, a: Arguments, parts: dict[str, Any]) -> tuple[list[str], dict[str, Any]]:
        """The response of an ordinal model as texts, and its levels, link and parts as the package takes them"""
        levels = a["ordered_levels"]
        if len(levels) < 3 or len(set(levels)) < len(levels):
            raise ToolError("ordered_levels must be three or more different levels; a response of two is a classification without it")
        y = [text(v) for v in column]
        unlisted = [v for v in dict.fromkeys(y) if v not in levels]
        if unlisted:
            raise ToolError(f"ordered_levels: the response has values not listed: {', '.join(unlisted)}")
        return y, {"levels": levels, **({"ordinal_link": a["ordinal_link"]} if "ordinal_link" in a else {}), **parts}

    @staticmethod
    def _no_options_of_classes(multiclass: dict[str, Any], a: Arguments) -> None:
        if multiclass:
            raise ToolError(f"{', '.join(multiclass)}: only for a response of more than two classes")
        if "prob_rule_class" in a:
            raise ToolError("prob_rule_class is for a response of two classes")

    @staticmethod
    def _array(y: list[Any]) -> Any:
        return np.array(y, dtype=object) if any(isinstance(v, str) for v in y) else np.array(y)

    def _fit_plain(self, X: Table, y: Any, kind: str, labels: list[str], rule: float, settings: dict[str, Any], a: Arguments,
                   parts: dict[str, Any], log: bool = False) -> Fitted:
        upper = [math.inf if c else v for c, v in zip(parts["censored"], y)] if "censored" in parts else parts.get("y_upper")
        fitted = Fitted(None, kind, labels, rule, X, self._array(y), settings, log=log, y_upper=upper)
        if a.get("tune"):
            settings |= self._tune(fitted, a.get("k_folds", 5), {name: parts[name] for name in NOISE if name in parts})
        if parts or log:
            given = {**parts, **({"response_transform": "log"} if log else {}), **({"prob_rule_class": rule} if kind == "classification" else {})}
            fitted.model = bm.bart_machine_extended(X, fitted.y, **self._response(fitted), **given, **settings, **self.threads)
        else:
            fitted.model = bm.bart_machine(X, fitted.y, **self._response(fitted), **settings, **self.threads)
        if fitted.quantile is None:
            fitted.fit_errors = self._errors(fitted, fitted.modelled, fitted.fitted(self.threads))
        else:
            found = fitted.model.fit_results()
            fitted.fit_errors = {name: float(np.ravel(found[name])[0]) for name in QUANTILE_ERRORS}
        return fitted

    def _errors(self, f: Fitted, y: Any, prediction: Any) -> dict[str, Any]:
        """Of predictions of the training response y, on the same scale"""
        if f.kind == "regression":
            return bm.regression_errors(y, prediction)
        e = bm.classification_errors(y == f.labels[0], prediction, f.prob_rule)
        rows = [{"actual": c, **{f"predicted {d}": int(n) for d, n in zip(f.labels, row)}} for c, row in zip(f.labels, e["counts"])]
        return {"confusion_matrix": rows, **{name: e[name] for name in ("misclassification_error", "brier_score", "log_loss")}}

    def _tune(self, f: Fitted, k_folds: int, noise: dict[str, Any]) -> dict[str, Any]:
        """R's bartMachineCV: the grid point with the smallest out-of-fold RMSE (of log(y) for a model of it, as in R) or Brier score. nu and q have no
        effect on a heteroskedastic model (noise)"""
        self._check_folds(k_folds, len(f.y))
        trees = [f.settings["num_trees"]] if "num_trees" in f.settings else [50, 200]
        if f.kind == "regression":
            grid = [{"num_trees": m, "nu": nu, "q": q, "k": k} for k in (2, 3, 5) for nu, q in (((3, 0.9),) if noise else ((3, 0.9), (3, 0.99), (10, 0.75))) for m in trees]
        else:
            grid = [{"num_trees": m} for m in trees]  # the sampler finds k itself (sample_k, the default for classification)
        cv = bm.k_fold_cv(f.X, f.modelled, grid, k_folds=k_folds, **self._response(f), **self._without_trees(f), **noise, **self.threads)
        loss = "rmse" if f.kind == "regression" else "brier_score"
        losses = [self._errors(f, f.modelled, cv.predictions[:, j])[loss] for j in range(len(grid))]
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
        if a.get("method") == "bcf":
            return self._fit_bcf(a, X, [float(v == groups[1]) for v in treated], column)
        given: dict[str, Any] = {name: a[name] for name in ("propensity", "exclude_flagged", "sparse_covariates_only") if name in a}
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
        return self._add(Fitted(model, "causal", X=X))

    def _fit_bcf(self, a: Arguments, X: Table, treated: list[float], y: Any) -> Any:
        if is_text(y) or "event_level" in a:
            raise ToolError("method bcf fits a numeric response; use method s_learner for a binary one")
        if a.get("propensity") is False:
            raise ToolError("method bcf needs the propensity score, which it estimates: leave propensity out")
        others = [name for name in NOT_FOR_BCF if name in a]
        if others:
            raise ToolError(f"method bcf does not take {', '.join(others)}")
        level = conf_level_of(a)
        given = {"exclude_flagged": a["exclude_flagged"]} if "exclude_flagged" in a else {}
        model = bm.bart_machine_bcf(X, treated, y, conf_level=level, **given, **bart_settings(a), **self.threads)
        return self._add(Fitted(model, "causal", X=X, conf_level=level))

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
        return self._add(Fitted(fit(X, time, [int(v) for v in event], **self._grid(a)), "competing_risks" if competing else "survival", X=X))  # type: ignore[arg-type]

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
        return self._add(Fitted(bm.bart_machine_hurdle(X, y, conf_level=conf_level_of(a), **given, **bart_settings(a), **self.threads), "hurdle", X=X, y=y))

    def fit_count(self, a: Arguments) -> Any:
        table = self._frame(a)
        y = numbers_of(table, a["response"], "response")
        X = predictors_of(table, a.get("predictors"), [a["response"], a.get("exposure_column")])
        given = {name: a[name] for name in ("family", "prior_sd", "dispersion_prior") if name in a}
        if "exposure_column" in a:
            given["exposure"] = numbers_of(table, a["exposure_column"], "exposure_column")
        return self._add(Fitted(bm.bart_machine_count(X, y, conf_level=conf_level_of(a), **given, **bart_settings(a), **self.threads), "count", X=X, y=y))

    # ---- Predictions

    def predict(self, a: Arguments) -> Any:
        f = self._get(a)
        m = f.model
        table = self._frame(a)
        X, warnings = new_predictors(m.columns, table)
        extra: dict[str, Any] = {"warnings": warnings} if warnings else {}
        kinds_of = {"intervals": ("regression",), "summarize_posterior_via": ("regression",), "type": ("classification", "multiclass", "ordinal"), "propensity_column": ("causal", "bcf"),
                    "rmst_horizon": ("survival", "competing_risks", *(("regression",) if "times" in a else ())),
                     "end_time": ("recurrent",), "event_times": ("recurrent",), "event_times_column": ("recurrent",), "exposure_column": ("count",)}
        for name, kinds in kinds_of.items():
            if name in a and f.kind not in kinds and a[name] not in ("none", "mean"):
                raise ToolError(f"{name} is for {' or '.join(kinds)} models; this one is {f.kind}")
        if "times" in a:
            if not (f.extended and m.censored):
                raise ToolError("times: only a censored regression model (fit_model with censored_column) gives survival curves")
            if a.get("intervals", "none") != "none":
                raise ToolError("intervals: the survival curves have their own; leave it out with times")
            r = m.bart_machine_aft_survival(X, a["times"], log_scale=a.get("log_scale", True), rmst_horizon=a.get("rmst_horizon"), conf_level=conf_level_of(a), **self.threads)
            return self._curves(f, a, X, extra, r, "survival curves of an accelerated failure time model")
        if "log_scale" in a:
            raise ToolError("log_scale is for the survival curves of a censored regression: give times too")
        rows: Rows
        via = a.get("summarize_posterior_via", "mean")
        if f.extended and f.kind != "ordinal":
            r, unreliable = counting_unreliable_means(lambda: m.predict(X, conf_level=conf_level_of(a), summarize_posterior_via=via, **self.threads))
            if unreliable:
                extra["warnings"] = [*extra.get("warnings", []), *unreliable]
        if f.kind == "regression":
            columns = {"prediction": r["y_hat"] if f.extended else m.predict(X, summarize_posterior_via=via, **self.threads)}
            intervals = a.get("intervals", "none")
            if intervals == "prediction" and f.quantile is not None:
                raise ToolError(NO_PREDICTION_INTERVALS)
            if intervals != "none" and f.extended:
                prefix, of = ("ci", "") if intervals == "credible" else ("pi", "prediction_")
                columns |= {f"{prefix}_lower": r[f"{of}lower"], f"{prefix}_upper": r[f"{of}upper"]}
            elif intervals != "none":
                find, prefix = (m.calc_credible_intervals, "ci") if intervals == "credible" else (m.calc_prediction_intervals, "pi")
                ends = find(X, conf_level=conf_level_of(a), **self.threads)
                columns |= {f"{prefix}_lower": ends[:, 0], f"{prefix}_upper": ends[:, 1]}
            rows = table_rows(**columns)
            note = (f"posterior {via} of E(y | x), on the scale of y (the model is one of log(y))" if f.log
                    else f"posterior {via} of f(x)" if f.quantile is None else f"posterior {via} of the {text(f.quantile)} quantile of y given x")
        elif f.kind == "classification":
            p = r["mean"] if f.extended else m.predict(X, **self.threads)
            if a.get("type", "prob") == "prob":
                rows, note = table_rows(prediction=p), f'probability of "{f.labels[0]}"'
            else:
                rows, note = [{"prediction": f.labels[0 if v > f.prob_rule else 1]} for v in p], "predicted class"
        elif f.kind in ("multiclass", "ordinal"):
            p, classes = m.predict(X, **self.threads), [text(c) for c in m.classes]
            p = p["class_probs"] if f.kind == "ordinal" else p
            if a.get("type", "prob") == "prob":
                rows, note = [dict(zip(classes, row)) for row in p.tolist()], "probability of each class (one column per class)"
            else:
                rows, note = [{"prediction": classes[j]} for j in p.argmax(axis=1)], "predicted class (the most probable)"
        elif f.kind == "causal":
            scores = numbers_of(table, a["propensity_column"], "propensity_column") if "propensity_column" in a else None
            if isinstance(m, bm.BcfModel):
                r = m.bcf_effects(X, propensity=scores, conf_level=conf_level_of(a), **self.threads)
            else:
                r = m.predict(X, new_propensity=scores, conf_level=conf_level_of(a), **self.threads)
            rows = [{**row, "mu_0": mu_0, "mu_1": mu_1} for row, mu_0, mu_1 in zip(summary_rows(r, "cate"), r["mu_0"].tolist(), r["mu_1"].tolist())]
            note = "conditional average treatment effect at each row (estimate, sd, interval), and the predicted outcome without (mu_0) and with (mu_1) treatment"
        elif f.kind == "bcf":
            scores = numbers_of(table, a["propensity_column"], "propensity_column") if "propensity_column" in a else None
            r = m.bcf_effects(X, propensity=scores, conf_level=conf_level_of(a), **self.threads)
            rows, extra["ate"] = table_rows(cate=r["cate_mean"], lower=r["cate_lower"], upper=r["cate_upper"]), float(r["ate_draws"].mean())
            note = "treatment effect b(x) at each row with its credible interval; ate is their mean"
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
        elif f.kind == "count":
            exposure = numbers_of(table, a["exposure_column"], "exposure_column") if "exposure_column" in a else None
            r = m.predict(X, exposure=exposure, conf_level=conf_level_of(a), **self.threads)
            rows = table_rows(y_hat=r["mean"], ci_lower=r["lower"], ci_upper=r["upper"], pi_lower=r["pi_lower"], pi_upper=r["pi_upper"], prob_zero=r["prob_zero"])
            note = (f"y_hat = expected count{' for an exposure of 1' if exposure is None else ''} with credible (ci_) and prediction (pi_, of a new count) intervals, "
                    "prob_zero = P(y = 0 | x)")
        else:
            r = m.predict(X, rmst_horizon=a.get("rmst_horizon"), conf_level=conf_level_of(a), **self.threads)
            return self._curves(f, a, X, extra, r, "survival curves: survival[row][time] at the grid times, each value up to the next one; also median survival (null: the curve stays above 1/2) and RMST per row, and average_survival and average_rmst over the rows")
        if "output_csv_path" in a:
            write_csv(a["output_csv_path"], rows)
            extra.pop("records", None)
            return {"rows": len(rows), "columns": list(rows[0]), "written_to": a["output_csv_path"], "prediction_is": note, **extra}
        return {"prediction_is": note, "predictions": rows, **extra}

    def _curves(self, f: Fitted, a: Arguments, X: Table, extra: dict[str, Any], r: Any, note: str) -> Any:
        """Predictions of survival, competing risks and censored regressions"""
        times, n = r["times"], num_rows(X)
        out: dict[str, Any] = {
            "prediction_is": note,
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
            return {"rows": len(rows), "columns": list(rows[0]), "written_to": a["output_csv_path"], "prediction_is": "survival curves, a line per row and time" if f.extended else "survival curves, a line per row and grid time",
                    **{name: out[name] for name in ("average_survival", "average_incidence", "median_survival", "rmst", "average_rmst", "rmst_horizon") if name in out}, **extra}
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
        return str(f.model.summary(labels=f.labels, prob_rule_class=f.prob_rule) if f.kind == "classification" and not f.extended else f.model)

    def summarize_model(self, a: Arguments) -> Any:
        f = self._get(a)
        if a.get("plot"):
            if f.kind != "regression":
                raise ToolError(f"plot: the plot of the fitted against the actual values is for regression models; this one is {f.kind}")
            self._get_with_data(a, "the plot of the fitted against the actual values", ("regression",))
        m, s, printed = f.model, self._summary(a["model_id"], f), self._printed(f)
        if f.extended:
            t = m.tidy()
            s |= {"summary": {**m.summary_values(), **f.fit_errors}, "inclusion": table_rows(**t)[:20]}
        elif f.kind in ("regression", "classification"):
            values = m.summary_values()
            numbers: dict[str, Any] = {
                "version": bm.engine_version(), "pred_type": f.kind, "n": s.get("n"), "p": len(m.features), "num_trees": m.num_trees, "num_burn_in": s.get("num_burn_in"),
                "num_samples": m.num_samples, "num_chains": s.get("num_chains"), "rhat": values["rhat"], "rhat_of": values["rhat_of"],
                "sampling_error": values.get("sampling_error"),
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
        if self._get(a).kind == "multiclass":  # of the model's own forests, as in R: no other models, so no sd
            f = self._get(a)
            shares = f.model.investigate_var_importance()
            rows = table_rows(predictor=shares.features, inclusion_proportion=list(shares.mean.values()))
            return with_plot(a, {"importance": sorted(rows, key=lambda r: -r["inclusion_proportion"])}, shares.figure, width_for(f))
        f = self._get_plain(a, "variable_importance", ("regression", "classification", "multiclass", "ordinal"))
        imp = bm.investigate_var_importance(f.X, f.modelled, num_replicates=a.get("num_replicates", 5), **self._response(f), **self._without_trees(f), **self.threads)
        rows = table_rows(predictor=imp.features, inclusion_proportion=list(imp.mean.values()), sd=list(imp.sd.values()))
        return with_plot(a, with_scale(f, {"importance": sorted(rows, key=lambda r: -r["inclusion_proportion"])}), imp.figure, width_for(f))

    def variable_selection(self, a: Arguments) -> Any:
        f = self._get_plain(a, "variable_selection", ("regression", "classification", "ordinal"))
        permutations = a.get("num_permutations", 50)
        # as in R; the package gives those of an ordinal response, also as in R, a chain per thread, whatever num_chains is
        options: Any = {**self._without_trees(f), **({"num_chains": 1} if f.kind == "regression" else {}), **f.ordinal}
        found = bm.var_selection_by_permute(f.X, f.modelled, num_permutations=permutations, num_replicates=a.get("num_replicates", 5),
                                            **({} if f.kind == "ordinal" else self._response(f)), options=options, **self.threads)
        note = "local is the most inclusive rule, global_max the most conservative"
        if permutations < 19:
            note += "; with fewer than 19 permutations no rule keeps its level of 5%: use more"
        answer = {"selected_local": found.local, "selected_global_max": found.global_max, "selected_global_se": found.global_se, "note": note}
        return with_plot(a, with_scale(f, answer), found.figure, width_for(f), 800)

    def importance_test(self, a: Arguments) -> Any:
        f = self._get_plain(a, "importance_test", ("regression", "classification", "multiclass", "ordinal"))
        tested = a.get("predictors") or None
        unknown = [name for name in tested or [] if name not in f.model.columns]
        if unknown:
            raise ToolError(f"predictors: the model has no predictor {', '.join(unknown)}; it has {', '.join(f.model.columns)}")
        if f.prob_rule != 0.5:
            raise ToolError("importance_test compares classes at a probability of 0.5: fit the model without prob_rule_class")
        of_classes = f.kind == "multiclass"
        y, response = (self._array(f.y), {"classification": True}) if of_classes else (f.modelled, self._response(f))
        t = bm.cov_importance_test(f.X, y, tested, num_permutations=a.get("num_permutations", 100), **response, **f.settings, **f.multiclass, **self.threads)
        shares = (0, 0.05, 0.5, 0.95, 1)
        error = {"multiclass": "the multiclass Brier score", "ordinal": "the ranked probability score"}.get(
            f.kind, "the pseudo-R^2 for regression and the misclassification error for classification")
        answer = {"pval": t.p_value, "observed_error_estimate": t.fit,
                  "permuted_error": dict(zip(("0%", "5%", "50%", "95%", "100%"), np.quantile(t.permuted_fits, shares).tolist())),
                  "tested": tested or "all predictors (omnibus)",
                  "note": f"the error is {error}; a small pval means the predictors matter"}
        return with_plot(a, with_scale(f, answer), t.figure)

    def error_assumptions(self, a: Arguments) -> Any:
        f = self._get_with_data(a, "error_assumptions", ("regression",))
        if f.additions and a.get("plot"):
            raise ToolError("plot: not for models with linear_covariates, random_intercepts, censoring, heteroskedastic noise or nonparametric_errors; call the tool without plot for the numbers")
        fitted = f.fitted(self.threads)
        residuals = f.modelled - fitted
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
        normality = undrawn(lambda: f.model.check_assumption_error_normality(plot=bool(a.get("plot"))))
        answer = {"normality_pval": normality.p_values["shapiro_wilk"], "residual_sd": float(residuals.std(ddof=1)), "residual_sd_by_fitted": spread,
                  "note": "a small normality_pval (Shapiro-Wilk) suggests non-normal errors; a residual_sd that grows or shrinks across deciles suggests heteroskedasticity: "
                          f"try {noise_advice(f)}"}

        def figure() -> Stacked:  # the plots of the package's two checks; the test that is not shown is the quickest
            spread_check = undrawn(lambda: f.trees.check_assumption_homoskedasticity(f.X, tests="white", **self.threads))
            return Stacked(normality.figure, spread_check.figure)

        return with_plot(a, with_scale(f, answer), figure, 700, 900)

    def error_density(self, a: Arguments) -> Any:
        f = self._get(a, "error_density", ("regression",))
        if not (f.extended and f.model.nonparametric_errors):
            raise ToolError("error_density is for models fitted with nonparametric_errors")
        d = f.model.get_error_density(a.get("grid"), conf_level=a.get("conf_level", 0.95), **self.threads)
        rows = table_rows(error=d["grid"].tolist(), density=d["density"].tolist(), lower=d["intervals"][:, 0].tolist(), upper=d["intervals"][:, 1].tolist())
        return {"density": rows if "grid" in a else rows[::10], "error_sd": math.sqrt(float(np.mean(f.trees.get_sigsqs()))),
                "mean_num_clusters": float(np.mean(d["num_clusters"])),
                "note": "density is the predictive density of an error; a normal density with standard deviation error_sd has its peak at 0 with the height 0.399 / error_sd"}

    def check_assumption_homoskedasticity(self, a: Arguments) -> Any:
        f = self._get_plain(a, "check_assumption_homoskedasticity", ("regression",))
        check = undrawn(lambda: f.trees.check_assumption_homoskedasticity(
            f.X, tests=a.get("tests") or None, num_permutations=a.get("num_permutations", 50), seed=a.get("seed", 1), plot=bool(a.get("plot")), **self.threads))
        answer = {"tests": table_rows(**check.table),
                  "note": "statistic: n R^2 (df degrees of freedom) for breusch_pagan and white, the pseudo-R^2 of the BART model of the squared residuals for bart; "
                          f"after a small p_value try {noise_advice(f)}"}
        return with_plot(a, with_scale(f, answer), lambda: check.figure)

    def check_assumption_independence(self, a: Arguments) -> Any:
        f = self._get_plain(a, "check_assumption_independence", ("regression",))
        assert f.X is not None
        X, n = f.X, len(f.y)

        def values_of(argument: str) -> Any:
            """A column of the training data by its name, or a value per training row"""
            given = a[argument]
            if isinstance(given, list) and len(given) == 1 and n != 1:
                given = given[0]
            if isinstance(given, str):
                if given not in X:
                    raise ToolError(f'{argument} names no column of the training data: "{given}"; they are {", ".join(X)}')
                return X[given]
            return table_of({argument: given}, None)[argument]

        structures: dict[str, Any] = {}
        if "order" in a:
            structures["order"] = values_of("order")
            if is_text(structures["order"]):
                raise ToolError("order must be numeric (a time or a sequence number)")
        if "groups" in a:
            structures["groups"] = values_of("groups")
        if "coordinates" in a:
            given = a["coordinates"]
            if given and all(isinstance(v, str) for v in given):
                unknown = [name for name in given if name not in X]
                if unknown:
                    raise ToolError(f"coordinates names columns that the training data do not have: {', '.join(unknown)}")
                points = [list(point) for point in zip(*(X[name] for name in given))]
            else:
                points = [point if isinstance(point, list) else [point] for point in given]
            if len(points) != n or len({len(point) for point in points}) != 1 or any(isinstance(v, bool) or not isinstance(v, (int, float)) for point in points for v in point):
                raise ToolError(f"coordinates must be numeric, without missing values, with a row for each of the {n} training rows")
            structures["coordinates"] = points
        if not structures:
            raise ToolError("give the structure along which rows could be dependent: order, groups or coordinates")
        for name, values in structures.items():
            if len(values) != n:
                raise ToolError(f"{name} must have a value for each of the {n} training rows; it has {len(values)}")
            if any(is_missing(v) for value in values for v in (value if isinstance(value, list) else [value])):
                raise ToolError(f"{name} must not have missing values")
        if "groups" in structures and len(set(structures["groups"])) < 2:
            raise ToolError("groups must have at least two groups")
        neighbors = a.get("k_neighbors", 8)
        if "coordinates" in structures and neighbors >= n:
            raise ToolError(f"k_neighbors must be less than the number of rows, {n}")
        check = f.trees.check_assumption_independence(**structures, max_lag=a.get("max_lag"), k_neighbors=neighbors, seed=a.get("seed", 1), **self.threads)
        return with_scale(f, {"tests": table_rows(**check.table), "note": "a small p_value: the noise is not independent along that structure"})

    # ---- The checks of fitted models: the engine says what a check cannot do

    @staticmethod
    def _censored(table: Table, name: str) -> list[bool]:
        """Whether each row of a column of the data is right-censored"""
        flags = column_of(table, name, "censored_column")
        if any(is_missing(v) for v in flags):
            raise ToolError("censored_column: the column has missing values: drop those rows first")
        return [v in TRUE_TEXTS if isinstance(v, str) else v != 0 for v in flags]

    def _checked_rows(self, f: Fitted, a: Arguments) -> tuple[dict[str, Any], dict[str, Any]]:
        """The data that a check shall predict, as the package takes them (none: the folds of the training data), and what is to be said of them"""
        if "data" not in a and "data_csv_path" not in a:
            idle = [name for name in ("response", "exposure_column", "censored_column", "upper_column") if name in a]
            if idle:
                raise ToolError(f"{', '.join(idle)}: only with data")
            return {}, {}
        if "response" not in a:
            raise ToolError("response: with data, the column of the responses")
        if "censored_column" in a and "upper_column" in a:
            raise ToolError("give censored_column or upper_column, not both")
        table = self._frame(a)
        X, warnings = new_predictors(f.model.columns, table)
        y = column_of(table, a["response"], "response")
        out: dict[str, Any] = {"new_data": X, "new_y": [None if is_missing(v) else text(v) for v in y] if f.kind in ("classification", "multiclass", "ordinal") else y}
        if "exposure_column" in a:
            out["new_exposure"] = numbers_of(table, a["exposure_column"], "exposure_column")
        if "censored_column" in a:
            out["new_y_upper"] = [math.inf if c else v for c, v in zip(self._censored(table, a["censored_column"]), y)]
        if "upper_column" in a:
            out["new_y_upper"] = numbers_of(table, a["upper_column"], "upper_column")
        return out, {"warnings": warnings} if warnings else {}

    def _settings_of_check(self, a: Arguments, plot: bool = True) -> dict[str, Any]:
        return {"k_folds": a.get("k_folds", 5), "seed": a.get("seed", 1), **({"plot": False, "conf_level": a.get("conf_level", 0.95)} if plot else {}), **self.threads}

    def check_calibration(self, a: Arguments) -> Any:
        f = self._get(a)
        rows, extra = self._checked_rows(f, a)
        check = f.model.check_calibration(f.X, **rows, **self._settings_of_check(a))
        tests = table_rows(**check.table)
        if "bins" in check.results:
            shown = check.shown_levels
            answer = {"tests": tests, "bins": table_rows(**check.bins), "calibration_error": dict(zip(shown, check.calibration_error.tolist())), "note": CALIBRATED_CLASSES}
        else:
            coverage = [row for row in table_rows(**check.coverage) if row["level"] in SHOWN_LEVELS]
            answer = {"tests": tests, "coverage": coverage, "coverage_by_prediction": table_rows(**check.coverage_by_prediction),
                      "pit_histogram": table_rows(**check.histogram), "note": CALIBRATED_INTERVALS}
        return with_plots(a, {**answer, **extra}, check, max(600, 230 * (len(shown) if "bins" in check.results else 3)))

    @staticmethod
    def _same_responses(one: Fitted, other: Fitted) -> None:
        """The densities of two models are compared row by row, so their training rows must be the same, in the same order"""
        if len(one.y) != len(other.y):
            raise ToolError(f"compare_with: the models are of {len(one.y)} and {len(other.y)} rows; both must be of the same rows and response")
        ends = [f.y if f.y_upper is None else f.y_upper for f in (one, other)]
        if any(text(v) != text(w) for v, w in [*zip(one.y, other.y), *zip(*ends)]):
            raise ToolError("compare_with: the models have different responses, or the same in another order; both must be of the same rows and response")

    def log_predictive_density(self, a: Arguments) -> Any:
        fits = [self._get({"model_id": a[name]}) for name in ("model_id", "compare_with") if name in a]
        if len(fits) == 2 and "data" not in a and "data_csv_path" not in a and all(f.y is not None for f in fits):
            self._same_responses(*fits)
        found, answer = [], {}
        for f in fits:
            rows, extra = self._checked_rows(f, a)
            found.append(f.model.log_predictive_density(f.X, **rows, **self._settings_of_check(a, plot=False)))
            answer |= extra
        answer |= table_rows(**found[0].table)[0]
        if len(found) == 2:
            by_row = found[0].pointwise - found[1].pointwise
            answer |= {"compared_with": table_rows(**found[1].table), "difference": float(by_row.sum()),
                       "difference_se": math.sqrt(len(by_row)) * float(by_row.std(ddof=1)) if len(by_row) > 1 else None}
        return {**answer, "note": DENSITIES}

    def check_posterior_predictive(self, a: Arguments) -> Any:
        f = self._get(a)
        check = f.model.check_posterior_predictive(f.X, statistics=a.get("statistics") or None, conf_level=a.get("conf_level", 0.95), seed=a.get("seed", 1), plot=False,
                                                   **self.threads)
        answer = {"statistics": table_rows(**check.table), "note": "mean, lower and upper are of the simulated responses; a small p_value: the observed value is unusual among them"}
        return with_plots(a, answer, check, max(600, 230 * len(answer["statistics"])))

    def check_survival_predictions(self, a: Arguments) -> Any:
        f = self._get(a)
        given: dict[str, Any] = {name: a[name] for name in ("times", "num_groups", "log_scale") if name in a}
        extra: dict[str, Any] = {}
        if "data" in a or "data_csv_path" in a:
            if "time" not in a or "event" not in a:
                raise ToolError("time and event: with data, the columns of the times and of the events")
            table = self._frame(a)
            X, warnings = new_predictors(f.model.columns, table)
            events = [{"TRUE": 1.0, "FALSE": 0.0}.get(v, math.nan) if isinstance(v, str) else v for v in column_of(table, a["event"], "event")]
            given |= {"new_data": X, "new_time": numbers_of(table, a["time"], "time"), "new_event": events}
            extra = {"warnings": warnings} if warnings else {}
        elif "time" in a or "event" in a:
            raise ToolError("time and event are for data")
        check = f.model.check_survival_predictions(f.X, **given, **self._settings_of_check(a))
        answer = {name: table_rows(**check.results[name]) for name in ("summary", "risk_groups", "brier")}
        note = ("a scaled_brier of 0 or less: no better than the Kaplan-Meier curve; observed and expected are numbers of events by group of predicted risk, and a small p_value says "
                "that they disagree")
        return with_plots(a, {**answer, "note": note, **extra}, check, 350, max(300, 230 * len(set(check.curves["group"]))))

    def check_causal_assumptions(self, a: Arguments) -> Any:
        f = self._get(a, "check_causal_assumptions", ("causal",))
        check = f.model.check_causal_assumptions(f.X, estimand=a.get("estimand", "ATE"), **{**self._settings_of_check(a), "conf_level": a.get("conf_level")})
        answer = {name: table_rows(**check.results[name]) for name in ("overlap", "balance", "sensitivity", "benchmarks")}
        note = ("overlap: effective_n is the number of units after weighting, outside the number with a propensity score beyond the range of the other arm, "
                "flagged the number that the overlap rule of the fit flags (num_flagged). bias_estimate and bias_interval, in units of the effect: the bias "
                "that would move the estimate, or the end of its interval, to 0 (0: the interval contains it); compare their sizes with the bias that leaving "
                "out each covariate would give (benchmarks: difference between the arms and effect on the response, in standard deviations; a positive bias "
                "means that the effect would be estimated too large, a negative one too small)")
        return with_plots(a, {**answer, "note": note}, check, 350, max(350, 100 + 25 * len(answer["balance"])), 350)

    def check_systematic_error_regions(self, a: Arguments) -> Any:
        f = self._get(a)
        given, extra = self._checked_rows(f, a)
        if a.get("search_in"):
            table = self._frame(a) if given else f.X or {}
            unknown = [name for name in a["search_in"] if name not in table]
            if unknown and table:  # of a loaded model without data the engine says what is missing
                raise ToolError(f"search_in: no column(s) {', '.join(unknown)}")
            given["search_in"] = {name: table[name] for name in a["search_in"]} if table else None
        check = f.model.check_systematic_error_regions(f.X, **given, max_depth=a.get("max_depth", 2), **self._settings_of_check(a))
        answer = {"regions": table_rows(**check.table), "note": "mean_error is response minus prediction: positive where the model predicts too low"}
        return with_plots(a, with_scale(f, {**answer, **extra}), check, max(600, 100 + 80 * len(answer["regions"])))

    def check_extrapolation(self, a: Arguments) -> Any:
        f = self._get(a)
        X, warnings = new_predictors(f.model.columns, self._frame(a))
        check = f.model.check_extrapolation(f.X, X, plot=False, **self.threads)
        t = check.table
        rows = [{"row": i + 1, "dissimilarity": d, "flagged": flagged, "nearest_training_row": nearest + 1, "outside": outside}
                for i, (d, flagged, nearest, outside) in enumerate(zip(t["dissimilarity"], t["flagged"], t["nearest"], t["outside"])) if flagged or outside]
        answer = {"n": len(t["flagged"]), "num_flagged": sum(v is True for v in t["flagged"]), "num_outside": sum(v != "" for v in t["outside"]), "threshold": check.threshold,
                  "rows": rows, "note": "rows has the rows that are flagged (dissimilarity above threshold) or have predictors outside their training range (outside), numbered from 1 "
                                        "like the training rows", **({"warnings": warnings} if warnings else {})}
        return with_plots(a, answer, check, 600)

    def convergence_diagnostics(self, a: Arguments) -> Any:
        f = self._get(a, "convergence_diagnostics", ("regression", "classification", "ordinal"))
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
        advice = "converged"
        if good is None:
            advice = "R-hat not available: each chain needs at least 4 draws after burn-in"
        elif not good:
            advice = "not converged, which is common for BART: a longer burn-in can predict better or worse"
            if "censored" not in r:
                advice += "; compare settings by their held-out error (cross_validate where it takes the model, or predict at rows left out of the fit), not by R-hat"
        answer = {**one, "converged": good, "diagnostics": table[:MAX_DIAGNOSTICS], "advice": advice}
        return with_plot(a, with_scale(f, answer), lambda: bm.plots.plot_convergence_diagnostics(f.trees), 1000, 750)

    def partial_dependence(self, a: Arguments) -> Any:
        f = self._get_plain(a, "partial_dependence", ("regression", "classification", "ordinal"))
        name, level = a["predictor"], conf_level_of(a)
        assert f.X is not None
        columns = f.model.columns
        numeric = [c for c, levels in columns.items() if levels is None]
        group = f.ordinal.get("random_intercepts")  # not among the predictors of the trees
        indicators = {f"{c}_{v}": (c, v) for c, levels in columns.items() if levels is not None and c != group for v in levels}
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
        result = undrawn(lambda: (f.model if f.kind == "ordinal" else f.trees).pd_plot(f.X, name, values, conf_level=level, plot=bool(a.get("plot")), **self.threads))

        def band(draws: Any) -> Rows:
            """The averages of values x draws, with their intervals"""
            lower, upper = np.quantile(draws, ((1 - level) / 2, 1 - (1 - level) / 2), axis=1)
            return table_rows(value=values, average_prediction=draws.mean(axis=1), lower=lower, upper=upper)

        if f.kind == "ordinal":
            of_levels = [{"level": c, **row} for i, c in enumerate(f.ordinal["levels"]) for row in band(result.averages[:, :, i])]
            answer = {"predictor": name, "partial_dependence": of_levels, "latent": band(result.latent), "note": ORDINAL_DEPENDENCE}
            return with_plot(a, answer, lambda: result.figure)
        out: dict[str, Any] = {"predictor": name, "partial_dependence": band(result.averages)}
        if f.kind == "classification":
            out["note"] = f'on the probit scale of the probability of "{f.labels[0]}"'
        if f.log:
            out["note"] = "the average prediction of log(y): a difference of d between two values multiplies y by exp(d)"
        return with_plot(a, with_scale(f, out), lambda: result.figure)

    def cross_validate(self, a: Arguments) -> Any:
        table = self._frame(a)
        column = column_of(table, a["response"], "response")
        X = predictors_of(table, None, [a["response"]])
        if any(is_missing(v) for v in column):
            raise ToolError("the response has missing values: drop those rows first")
        folds = a.get("k_folds", 5)
        self._check_folds(folds, len(column))
        settings = {"num_trees": 50, **bart_settings(a)}
        noise = [name for name in ("heteroskedastic", "log_density") if a.get(name)]
        via = a.get("summarize_posterior_via", "mean")
        if "ordered_levels" in a:
            if via != "mean":
                raise ToolError("summarize_posterior_via is for regression models; this one is ordinal")
            if noise:
                raise ToolError(f"{', '.join(noise)}: only for a regression")
            wants_quantile(a, False)
            wants_log(a, column, False)
            y, ordinal = self._ordered(column, a, self._parts(a, table, X))
            p = bm.k_fold_cv(X, y, k_folds=folds, **ordinal, **settings, **self.threads)
            codes = [ordinal["levels"].index(v) for v in y]
            return {"task": "ordinal", "confusion_matrix": confusion(ordinal["levels"], codes, p.predictions[:, :, 0].argmax(axis=1).tolist()),
                    **{name: float(p.errors[name][0]) for name in ("misclassification_error", "ranked_probability_score", "brier_score", "log_loss")}}
        only_ordinal = [name for name in ORDINAL_PARTS if name in a]
        if only_ordinal:
            raise ToolError(f"{', '.join(only_ordinal)}: cross_validate takes these for an ordinal model only: give ordered_levels, the levels of the response from lowest to highest")
        labelled = self._labelled(a, column)
        quantile = wants_quantile(a, not labelled)
        given = {"response_transform": "log"} if wants_log(a, column, not labelled) else {}
        if noise and labelled:
            raise ToolError(f"{', '.join(noise)}: only for a regression")
        if via != "mean" and labelled:
            raise ToolError("summarize_posterior_via is for regression models; this one is classification")
        if quantile and noise:
            raise ToolError(f"quantile does not take {', '.join(noise)}: a quantile model is not one of the distribution of the response")
        more: dict[str, Any] = {**self._noise(a), **({"loss_function": "log_density"} if "log_density" in noise else {}),
                                **({"summarize_posterior_via": via} if via != "mean" else {})}
        if labelled:
            y, classes = self._classification(column)
            if len(classes) > 2:
                return {"task": "multiclass", **self._out_of_fold(X, y, classes, settings, folds)}
            f = Fitted(None, "classification", self._labels(classes), X=X, y=self._array([text(v) for v in y]), settings=settings)
        else:
            f = Fitted(None, "regression", X=X, y=self._array(column), settings=settings)
        cv, unreliable = counting_unreliable_means(lambda: bm.k_fold_cv(f.X, f.y, k_folds=folds, **self._response(f), **settings, **given, **quantile, **more, **self.threads))
        if quantile:
            return {"task": f.kind, **{name: float(cv.errors[name][0]) for name in QUANTILE_ERRORS}, **quantile}
        said = {**given, "scale": "y: the errors of predictions of y, which compare with those of a model of y"} if given else {}
        density = {"log_density": float(cv.errors["log_density"][0])} if "log_density" in noise else {}
        return {"task": f.kind, **self._errors(f, f.y, cv.predictions[:, 0]), **density, **said, **({"warnings": unreliable} if unreliable else {})}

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
        if f.kind == "causal" and isinstance(f.model, bm.BcfModel):
            out["note"] = "a causal model of method bcf is saved as its Bayesian causal forest: it loads as a model of kind bcf"
        if f.kind == "classification" and not f.extended:  # the file of a model with additions has its labels
            out["class_labels"] = f.labels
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
        except (ValueError, RuntimeError) as e:
            raise ToolError(f"the model cannot be loaded: {e}") from None
        given = a.get("class_labels")
        if isinstance(model, bm.BartMachine):
            if not model.classification:
                f = Fitted(model, "regression")
            else:
                if given is not None:  # for a file without labels; those that contradict the file are an error
                    if len(given) != 2 or given[0] == given[1]:
                        raise ToolError("class_labels must be the two labels, the one whose probability the model predicts first")
                    try:
                        model = bm.from_bytes(data, classes=(given[1], given[0]))
                    except ValueError as e:
                        raise ToolError(f"the model cannot be loaded: {e}") from None
                labels = [model.classes[1], model.classes[0]] if model.classes else ["1", "0"]
                out = self._add(Fitted(model, "classification", labels))
                return out if model.classes else {**out, "note": "the file has no class labels, so they are 1 (whose probability is predicted) and 0: give class_labels for others"}
        elif isinstance(model, bm.ExtendedModel):
            labels = [text(c) for c in reversed(model.classes or [])] if model.classification else []
            f = Fitted(model, "ordinal" if model.ordinal else "classification" if model.classification else "regression", labels, log=model.log_response)
        else:
            f = Fitted(model, "multiclass" if isinstance(model, bm.MulticlassModel) else model.kind)
        if given is not None:
            raise ToolError("class_labels is only for a classification of two classes")
        return self._add(f)

    def list_models(self, a: Arguments) -> Any:
        return [self._summary(id, f) for id, f in self.models.items()]
