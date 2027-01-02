"""What R's ``summary()``, ``tidy()`` and ``glance()`` return, and R's checks of the assumptions about the noise. The engine computes everything."""
from __future__ import annotations

import math
import warnings
from collections.abc import Sequence
from dataclasses import dataclass, field, replace
from typing import Any

import numpy as np
from numpy.typing import NDArray

from . import _core
from . import plots as _plots
from ._data import _missing

Floats = NDArray[np.float64]

#: The tests by their numbers in the engine's results: R's name, and the structure of the rows that a test of independence needs
TESTS = _core.assumption_tests()
HOMOSKEDASTICITY_TESTS = ("breusch_pagan", "white", "bart")
INDEPENDENCE_TESTS = tuple(name for name, structure in TESTS if structure)
_COUNTS = ("n", "p", "num_trees", "num_burn_in", "num_samples", "num_chains", "num_cores", "thin", "held_out_n", "unreliable_means")


@dataclass(frozen=True)
class AssumptionCheck:
    """The tests of an assumption about the noise of a regression, made by :meth:`BartMachine.check_assumption_homoskedasticity`,
    :meth:`BartMachine.check_assumption_independence` and :meth:`BartMachine.check_assumption_error_normality`. ``print()`` shows the table."""

    table: dict[str, list[Any]]
    """A list per column of R's table, with a value per test, e.g. for ``pandas.DataFrame(check.table)``: ``test``, ``structure`` (independence: ``"order"``,
    ``"groups"`` or ``"coordinates"``), ``statistic``, ``df`` (NaN: none; not in the check of normality), ``p_value`` and ``n``, the rows used."""
    residuals: Floats = field(repr=False)  #: the residuals that were tested, one per row of the training data
    fitted: Floats | None = field(default=None, repr=False)  #: the check of homoskedasticity: the fitted values
    figure: _plots.Figure | None = field(default=None, repr=False)
    """The plot of R's function, unless ``plot=False``: the normal QQ plot of the residuals, or the residuals against the fitted values. None for independence."""

    @property
    def p_values(self) -> dict[str, float]:
        """The p-value of every test, by its name"""
        return dict(zip(self.table["test"], self.table["p_value"]))

    def __str__(self) -> str:
        cells = [[name, *(v if isinstance(v, str) else "" if v != v else f"{v:.5g}" for v in values)] for name, values in self.table.items()]
        widths = [max(map(len, column)) for column in cells]
        return "\n".join("  ".join(column[i].rjust(width) for column, width in zip(cells, widths)) for i in range(len(cells[0])))


def check_of(pairs: list[tuple[str, Floats]], structures: bool = False) -> AssumptionCheck:
    got = dict(pairs)
    codes = got["test"].astype(int).tolist()
    table: dict[str, list[Any]] = {"test": [TESTS[code][0] for code in codes]}
    if structures:
        table["structure"] = [TESTS[code][1] for code in codes]
    for name in ("statistic", "df", "p_value"):
        if name in got:
            table[name] = got[name].tolist()
    table["n"] = got["n"].astype(int).tolist()
    return AssumptionCheck(table, got["residuals"], got.get("fitted"))


def draw_or_warn(figure: _plots.Figure, level: int, ax: Any = None) -> None:
    """Draws the figure with matplotlib, or warns if that is not installed; level: how far up the caller of the package is"""
    try:
        figure.draw(ax)
    except ImportError:
        warnings.warn("the plot is not drawn, as matplotlib is not installed; the result has it as `figure`, whose png() needs no matplotlib", stacklevel=level + 1)


def _drawn(check: AssumptionCheck, part: _core.Figure, level: int) -> AssumptionCheck:
    """The check with its figure, drawn"""
    figure = _plots.Figure([part])
    draw_or_warn(figure, level + 1)
    return replace(check, figure=figure)


def error_normality(core: _core.BartModel, plot: bool) -> AssumptionCheck:
    check = check_of(core.check_error_normality())
    return _drawn(check, _core.figure_residuals_qq(check.residuals.tolist()), 3) if plot else check


def with_hetero_plot(check: AssumptionCheck, against: int) -> AssumptionCheck:
    """The residuals that were tested, against their fitted values (0; out of fold if they are) or the response (1)"""
    assert check.fitted is not None
    x = check.fitted + check.residuals if against else check.fitted
    return _drawn(check, _core.figure_residuals_vs(x.tolist(), check.residuals.tolist(), against == 0), 3)


def codes_of_tests(tests: Sequence[str] | str | None, known: Sequence[str]) -> list[int]:
    """The numbers of the tests; none: all of them"""
    if tests is None:
        return []
    names = [tests] if isinstance(tests, str) else list(tests)
    if not names:
        raise ValueError("tests is empty")
    for name in names:
        if name not in known:
            raise ValueError(f"there is no test {name!r}: they are {', '.join(known)}")
    return [next(code for code, test in enumerate(TESTS) if test[0] == name) for name in names]


def codes_of_groups(groups: Any) -> list[int]:
    """A number from 0 per row, in the order of the sorted labels"""
    labels = np.asarray(groups)
    if labels.ndim != 1:
        raise ValueError("groups must have one dimension")
    if _missing(labels.astype(object)).any():
        raise ValueError("groups must not have missing values")
    values = labels.tolist()
    number = {label: code for code, label in enumerate(sorted(set(values)))}
    return [number[v] for v in values]


def summary_values_of(pairs: list[tuple[str, Floats]], version: str, pred_type: str, rhat_of: str | None = None) -> dict[str, Any]:
    out: dict[str, Any] = {"version": version, "pred_type": pred_type}
    if rhat_of is not None:
        out["rhat_of"] = rhat_of
    for name, values in pairs:
        if values.size > 1:
            out[name] = values
            continue
        value = float(values.item())
        out[name] = bool(value) if name == "use_missing_data" else int(value) if name in _COUNTS and not math.isnan(value) else value
    return out


def glance_of(values: dict[str, Any]) -> dict[str, Any]:
    """R's ``glance()``, made of ``summary_values()``; NaN: not known"""
    out = {"pred_type": values["pred_type"], "nobs": values["n"], "num_predictors": values["p"]}
    out.update({name: values[name] for name in ("num_trees", "num_samples", "num_chains")})
    out["rhat"] = values.get("rhat", math.nan)
    if values["pred_type"] == "regression":
        out["sigma"] = math.sqrt(values["sigsq_mean"]) if "sigsq_mean" in values else math.nan
        out["rmse"] = values.get("rmse", math.nan)
        out["r.squared"] = values.get("PseudoRsq", math.nan)
        if "quantile" in values:
            out.update({"sigma": math.nan, "quantile": values["quantile"], "check_loss": values.get("check_loss", math.nan), "pseudo.r1": values.get("PseudoR1", math.nan)})
        out.update({name: values[name] for name in ("noise_sd_min", "noise_sd_median", "noise_sd_max") if name in values})
    else:
        out["misclassification_error"] = values.get("misclassification_error", math.nan)
    return out
