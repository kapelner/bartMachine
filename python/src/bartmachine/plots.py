"""The plots of the R package, each as a :class:`Figure`. The engine describes a figure; matplotlib draws it, or the engine renders it itself.

The figures of results are their ``figure()``: :class:`bartmachine.VarImportance`, :class:`bartmachine.MulticlassImportance`, :class:`bartmachine.Interactions`,
:class:`bartmachine.RmseByNumTrees`, :class:`bartmachine.PermutationTest` and :class:`bartmachine.SelectedVariables`."""
from __future__ import annotations

import json
import math
import os
import struct
import zlib
from collections.abc import Sequence
from pathlib import Path
from typing import TYPE_CHECKING, Any

import numpy as np
from numpy.typing import NDArray

from . import _core

if TYPE_CHECKING:
    from ._extended import ExtendedModel
    from ._model import BartMachine
    from ._multiclass import MulticlassModel

__all__ = ["PD_QUANTILES", "Figure", "plot_convergence_diagnostics", "plot_y_vs_yhat", "sigsqs_histogram"]

MM = 72 / 25.4  # points per millimeter: the sizes of the description are ggplot2's, in mm
_MARKERS: dict[str, Any] = {"circle": "o", "open_circle": "o", "cross": "x", "star": (8, 2, 0), "none": "none"}


class Figure:
    """A plot of this package: one of the figures of the R package, or several side by side.

    It needs no plotting library: :meth:`png` and :meth:`pixels` are rendered by the engine, and Jupyter shows a figure by itself. :meth:`draw` draws it
    with matplotlib, for a figure that can be changed and combined with others."""

    def __init__(self, parts: Sequence[_core.Figure], columns: int = 1, height: int = 600) -> None:
        """height: the pixels of :meth:`png`, and what follows from them for :meth:`draw`, unless other sizes are given there"""
        self._height = height
        self._parts = list(parts)
        self._columns = max(1, min(columns, len(self._parts)))

    @property
    def columns(self) -> int:
        """How many parts are side by side; :attr:`description` has a dict per part, row by row."""
        return self._columns

    @property
    def description(self) -> list[dict[str, Any]]:
        """What is drawn, a dict per part: panels of layers with their titles and limits, as bindings/plot/README.md of the repository explains."""
        return [json.loads(part.to_json()) for part in self._parts]

    def to_json(self) -> str:
        return json.dumps(self.description)

    def pixels(self, width: int = 800, height: int | None = None, scale: float = 1.0) -> NDArray[np.uint8]:
        """The figure as height x width x 4 numbers (red, green, blue, alpha), rendered by the engine. scale enlarges texts, marks and lines. The height is 600
        by default, and more for the checks of models with several panels."""
        height = self._height if height is None else height
        rows = math.ceil(len(self._parts) / self._columns)
        w, h = width // self._columns, height // rows
        out = np.full((h * rows, w * self._columns, 4), 255, dtype=np.uint8)
        for i, part in enumerate(self._parts):
            r, c = divmod(i, self._columns)
            out[r * h : (r + 1) * h, c * w : (c + 1) * w] = part.render(w, h, scale)
        return out

    def png(self, width: int = 800, height: int | None = None, scale: float = 1.0) -> bytes:
        """A PNG file of :meth:`pixels`."""
        pixels = self.pixels(width, height, scale)
        rows = np.concatenate([np.zeros((pixels.shape[0], 1), dtype=np.uint8), pixels.reshape(pixels.shape[0], -1)], axis=1)  # a filter byte per row: none

        def chunk(kind: bytes, data: bytes) -> bytes:
            return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))

        header = struct.pack(">IIBBBBB", pixels.shape[1], pixels.shape[0], 8, 6, 0, 0, 0)  # 8 bits per channel, RGBA
        return b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header) + chunk(b"IDAT", zlib.compress(rows.tobytes(), 9)) + chunk(b"IEND", b"")

    def save(self, path: str | os.PathLike[str], width: int = 800, height: int | None = None, scale: float = 1.0) -> None:
        """Writes :meth:`png` to a file."""
        Path(path).write_bytes(self.png(width, height, scale))

    def _repr_png_(self) -> bytes:
        return self.png(scale=1.0)

    def draw(self, ax: Any = None, *, figsize: tuple[float, float] | None = None) -> Any:
        """Draws the figure with matplotlib and returns the :class:`matplotlib.figure.Figure`.

        :param ax: an Axes to draw into, for a figure with one panel; by default a new figure is made.
        :param figsize: of the new figure, in inches."""
        import matplotlib.pyplot as plt

        panels = [(i, panel) for i, part in enumerate(self.description) for panel in part["panels"]]
        if ax is not None:
            if len(panels) != 1:
                raise ValueError(f"this figure has {len(panels)} panels and cannot be drawn into one Axes")
            _draw_panel(ax, panels[0][1])
            return ax.figure
        rows = math.ceil(len(self._parts) / self._columns)
        figure = plt.figure(figsize=figsize or (6.5 * self._columns, 4.8 * rows * self._height / 600), layout="constrained")
        cells = figure.subfigures(rows, self._columns, squeeze=False) if len(self._parts) > 1 else np.array([[figure]])
        for i, part in enumerate(self.description):
            cell = cells[divmod(i, self._columns)]
            for axes, panel in zip(np.atleast_1d(cell.subplots(len(part["panels"]), 1)), part["panels"]):
                _draw_panel(axes, panel)
        return figure


class LiveFigure:
    """One matplotlib figure that is drawn again and again, for :meth:`bartmachine.BartMachineBuild.bart_machine_watch`"""

    def __init__(self) -> None:
        import matplotlib.pyplot as plt  # at once: nothing can be shown without it

        self._plt = plt
        self._figure: Any = None
        self._output: Any = None  # of a notebook that shows figures as pictures

    def show(self, part: _core.Figure) -> None:
        plt = self._plt
        if self._figure is None or not plt.fignum_exists(self._figure.number):  # the first, or the window was closed
            self._figure = plt.figure(figsize=(8, 5.5), layout="constrained")
        self._figure.clear()
        Figure([part]).draw(self._figure.add_subplot())
        backend = str(plt.get_backend()).lower()
        if "inline" in backend:
            from IPython.display import display

            if self._output is None:
                self._output = display(self._figure, display_id=True)
            else:
                self._output.update(self._figure)
            return
        if self._figure.canvas.required_interactive_framework is not None or "nbagg" in backend or "ipympl" in backend:
            self._figure.show()
        self._figure.canvas.draw()
        self.answer()

    def answer(self) -> None:
        """Lets the window react, to being moved for instance"""
        if self._figure is not None and self._plt.fignum_exists(self._figure.number):
            self._figure.canvas.flush_events()

    def finish(self) -> None:
        if self._output is not None:  # else the notebook shows it a second time
            self._plt.close(self._figure)


def height_of(part: _core.Figure) -> int:
    """The pixels that a figure of the checks of models needs: about 230 per panel"""
    return max(600, 230 * len(json.loads(part.to_json())["panels"]))


def _numbers(values: Sequence[float | None]) -> NDArray[np.float64]:
    return np.array([np.nan if v is None else v for v in values], dtype=np.float64)


def _draw_panel(ax: Any, panel: dict[str, Any]) -> None:
    from matplotlib.lines import Line2D

    minimal = panel["theme"] == "minimal"
    ax.set_facecolor("white" if minimal else "#EBEBEB")
    ax.grid(True, color="#EBEBEB" if minimal else "white", linewidth=0.8)
    ax.set_axisbelow(True)
    for spine in ax.spines.values():
        spine.set_visible(False)
    if minimal:
        ax.tick_params(length=0)
    to_edge = []  # segments that go on to the edge of the panel, drawn when the limits are known
    for depth, layer in enumerate(panel["layers"]):
        before, order = set(ax.get_children()), 2 + depth / 1000  # each layer above those before it; matplotlib puts every line above every point
        kind, color, width = layer["type"], layer["color"], MM * layer["size"]
        style = "--" if layer["dashed"] else "-"
        x, y = _numbers(layer["x"]), _numbers(layer["y"])
        x_end, y_end = _numbers(layer["x_end"]), _numbers(layer["y_end"])
        if kind == "points":
            ok = np.isfinite(x) & np.isfinite(y)
            colors = np.array(layer["colors"])[ok] if layer["colors"] else np.full(int(ok.sum()), color)
            shapes = np.array(layer["shapes"])[ok] if layer["shapes"] else np.full(int(ok.sum()), layer["shape"])
            for shape in dict.fromkeys(shapes.tolist()):
                which = shapes == shape
                if shape in ("cross", "star"):  # marks of lines only
                    ax.scatter(x[ok][which], y[ok][which], s=width**2, marker=_MARKERS[shape], c=colors[which], linewidths=0.8, alpha=layer["alpha"])
                else:
                    faces = "none" if shape == "open_circle" else colors[which]
                    ax.scatter(x[ok][which], y[ok][which], s=width**2, marker="o", facecolors=faces, edgecolors=colors[which], linewidths=0.8,
                               alpha=layer["alpha"])
        elif kind == "line":
            ax.plot(x, y, color=color, linewidth=width, linestyle=style, alpha=layer["alpha"])
        elif kind == "hlines":
            for value in y[np.isfinite(y)]:
                ax.axhline(value, color=color, linewidth=width, linestyle=style)
        elif kind == "vlines":
            for value in x[np.isfinite(x)]:
                ax.axvline(value, color=color, linewidth=width, linestyle=style)
        elif kind == "abline":
            ax.axline((0, layer["intercept"]), slope=layer["slope"], color=color, linewidth=width, linestyle=style)
        elif kind == "segments":
            for a, b, c, d in zip(x, y, x_end, layer["y_end"]):
                if d is None or not math.isfinite(d):
                    to_edge.append((a, b, c, color, width, order))
                else:
                    ax.plot([a, c], [b, d], color=color, linewidth=width)
        elif kind == "bars":
            ax.bar(x, y, width=layer["bar_width"], color=layer["fill"], edgecolor=color if layer["outline"] else "none", linewidth=width)
        elif kind == "errorbars":
            half = layer["bar_width"] / 2
            ax.vlines(x, y, y_end, color=color, linewidth=width)
            ax.hlines(np.concatenate([y, y_end]), np.tile(x - half, 2), np.tile(x + half, 2), color=color, linewidth=width)
        elif kind == "ribbon":
            ax.fill_between(x, y, y_end, color=layer["fill"], alpha=layer["alpha"], linewidth=0)
        elif kind == "texts":
            for a, b, label in zip(x, y, layer["labels"]):
                if math.isfinite(a) and math.isfinite(b):
                    ax.annotate(label, (a, b), xytext=(0, 3), textcoords="offset points", ha="center", va="bottom", color=color, fontsize="x-small", clip_on=True)
        else:
            raise ValueError(f"this version does not know the layer {kind!r}: update bartmachine")
        for artist in ax.get_children():
            if artist not in before:
                artist.set_zorder(order)
    # ggplot2 leaves 5% of the range on either side of the limits, given or from the data
    ax.margins(0.05)
    for limits, get, set_ in ((panel["x_limits"], ax.get_xlim, ax.set_xlim), (panel["y_limits"], ax.get_ylim, ax.set_ylim)):
        low, high = limits
        if low is not None and high is not None:
            pad = 0.05 * (high - low)
            set_(low - pad, high + pad)
        elif low is not None or high is not None:
            shown = get()
            margin = 0.05 * (shown[1] - shown[0]) / 1.1  # of the data, which are inside it
            low, high = shown[0] + margin if low is None else low, shown[1] - margin if high is None else high
            pad = 0.05 * (high - low)
            set_(low - pad, high + pad)
    if panel["categories"]:
        count = len(panel["categories"])
        ax.set_xticks(range(1, count + 1), panel["categories"], rotation=90)
        ax.set_xlim(0.4, count + 0.6)
    y_categories = panel.get("y_categories", [])
    if y_categories:
        ax.set_yticks(range(1, len(y_categories) + 1), y_categories)
        ax.set_ylim(0.4, len(y_categories) + 0.6)
    if panel.get("y_absolute", False):
        ax.yaxis.set_major_formatter(lambda value, _: f"{abs(value):g}")
    bottom, top = ax.get_ylim()
    for a, b, c, color, width, order in to_edge:
        ax.plot([a, c], [b, top], color=color, linewidth=width, zorder=order)
    ax.set_ylim(bottom, top)
    title = panel["title"] + ("\n" + panel["subtitle"] if panel["subtitle"] else "")
    ax.set_title(title, loc="left", fontsize="medium")
    ax.set_xlabel(panel["x_label"])
    ax.set_ylabel(panel["y_label"])
    legend = panel["legend"]
    if legend:
        keys = [
            Line2D([], [], color=e["color"], marker=_MARKERS[e["shape"]], markerfacecolor="none" if e["shape"] == "open_circle" else e["color"],
                   linestyle=("--" if e.get("dashed", False) else "-") if legend["lines"] else "none", label=e["label"])
            for e in legend["entries"]
        ]
        ax.legend(handles=keys, title=legend["title"] or None, loc="center left", bbox_to_anchor=(1.01, 0.5), frameon=False)


# ---- The figures, named after what they show. Each returns a Figure; the methods plot_... of the models and results draw them with matplotlib.


def _regression(model: BartMachine, what: str) -> None:
    if model.classification:
        raise ValueError(f"{what} is for regression models")


_CONVERGENCE = {
    "sigsqs": _core.figure_sigsq_trace,
    "mh_acceptance": _core.figure_acceptance,
    "num_nodes": _core.figure_tree_num_nodes,
    "tree_depths": _core.figure_tree_depths,
}


def plot_convergence_diagnostics(model: BartMachine, plots: Sequence[str] = ("sigsqs", "mh_acceptance", "num_nodes", "tree_depths")) -> Figure:
    """How the sampler went (R: ``plot_convergence_diagnostics``): sigma^2 by iteration (regression), the share of the trees whose proposals were
    accepted, and the numbers of nodes and the depths of the trees. A model that was loaded from a file has no record of its sampler: fit it again."""
    for name in plots:
        if name not in _CONVERGENCE:
            raise ValueError(f"there is no plot {name!r}: they are {', '.join(_CONVERGENCE)}")
    wanted = [name for name in plots if not (name == "sigsqs" and model.classification)]
    if not wanted:
        raise ValueError("a classification has no sigma^2 to plot")
    return Figure([_CONVERGENCE[name](model._core) for name in wanted], columns=2 if len(wanted) > 1 else 1)


def plot_y_vs_yhat(
    model: BartMachine | ExtendedModel, X: Any, y: Any, *, intervals: str | None = None, conf_level: float = 0.95, in_sample: bool = True, num_threads: int | None = None
) -> Figure:
    """The fitted against the actual values of a regression (R: ``plot_y_vs_yhat``), with ``intervals="credible"`` or ``"prediction"`` and whether each
    covers the actual value. in_sample: whether X, y are the training data, for the title."""
    if model.classification or getattr(model, "ordinal", False):  # ordinal: of an ExtendedModel
        raise ValueError("the plot of y against its fit is for regression models")
    kinds = {None: 0, "credible": 1, "prediction": 2}
    if intervals not in kinds:
        raise ValueError('intervals must be None, "credible" or "prediction"')
    actual = np.asarray(y, dtype=np.float64).tolist()
    ends = np.empty((0, 2))
    from ._extended import ExtendedModel  # here, as that module imports this one

    if isinstance(model, ExtendedModel):  # its predictions hold everything
        given = model.predict(X, conf_level=conf_level, num_threads=num_threads)
        if intervals == "prediction" and model.quantile is not None:
            raise ValueError("plot_y_vs_yhat does not support prediction intervals of quantile models: fit two models, one for each end")
        if intervals is not None:
            names = ("lower", "upper") if intervals == "credible" else ("prediction_lower", "prediction_upper")
            ends = np.column_stack([given[name] for name in names])
        return Figure([_core.figure_y_vs_yhat(actual, given["mean"].tolist(), ends[:, 0].tolist(), ends[:, 1].tolist(), kinds[intervals], conf_level, in_sample)])
    if intervals == "credible":
        ends = model.calc_credible_intervals(X, conf_level=conf_level, num_threads=num_threads)
    elif intervals == "prediction":
        ends = model.calc_prediction_intervals(X, conf_level=conf_level, num_threads=num_threads)
    fitted = model.predict(X, num_threads=num_threads).tolist()
    return Figure([_core.figure_y_vs_yhat(actual, fitted, ends[:, 0].tolist(), ends[:, 1].tolist(), kinds[intervals], conf_level, in_sample)])


def sigsqs_histogram(model: BartMachine, *, conf_level: float = 0.95, sigma: bool = False) -> Figure:
    """The posterior draws of sigma^2, or of sigma, with their mean and a credible interval (R: ``get_sigsqs(plot_hist = TRUE)``)."""
    _regression(model, "the histogram of sigma^2")
    return Figure([_core.figure_sigsq_histogram(model._core, conf_level, sigma)])


#: The quantiles at which R's ``pd_plot`` evaluates a feature
PD_QUANTILES = (0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95)


def _partial_dependence(model: BartMachine | MulticlassModel | ExtendedModel, at: list[float], draws: NDArray[np.float64], name: str, conf_level: float) -> Figure:
    """The figure of ``pd_plot`` from the averages at the values; of a multiclass model a panel per class"""
    from ._multiclass import MulticlassModel

    given = draws.ravel(order="F").tolist()
    from ._extended import ExtendedModel

    if isinstance(model, MulticlassModel):
        return Figure([_core.figure_multiclass_partial_dependence(at, given, model.num_samples, model._core.class_labels, conf_level, name)])
    if isinstance(model, ExtendedModel):  # an ordinal one
        return Figure([_core.figure_multiclass_partial_dependence(at, given, model.num_samples, model._core.labels, conf_level, name)])
    return Figure([_core.figure_partial_dependence(at, given, model.num_samples, conf_level, name, model.classification)])
