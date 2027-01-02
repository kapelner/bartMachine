"""The tests run the compiled plugin against a stand-in for Stata (host.py). No Stata is involved: see ../TESTED.md."""
import csv
import os
import sys
from pathlib import Path
from types import SimpleNamespace

import pytest

HERE = Path(__file__).resolve().parent
STATA = HERE.parent
sys.path.insert(0, str(HERE))

import host  # noqa: E402

# bindings/reference of the repository
REFERENCE = Path(os.environ.get("BARTMACHINE_REFERENCE", STATA.parent / "bindings" / "reference"))
# BARTMACHINE_THREADS: what scripts/dev/compute_slot.sh allows on a shared machine
THREADS = int(os.environ.get("BARTMACHINE_THREADS", 2))
SMALL = f"num_trees(10) num_burn_in(20) num_samples(40) num_chains(2) seed(3) threads({THREADS}) nolog"
TOUSE = "__touse"
# The temporary names that the ado files make for matrices (tempname), by the local macro that holds them
MATRICES = ("m_inclusion", "m_importance", "m_mean", "m_sd", "m_select", "m_permuted", "m_cv", "m_rmse", "m_pd", "m_latent", "m_diagnostics", "m_nodes", "m_weights", "m_results",
            "m_counts", "m_cv_stats", "m_cv_trials", "m_errors", "m_confusion", "m_leaves", "m_same",
            "m_survival", "m_incidence", "m_rmst", "m_tests", "m_tidy", "m_k", "m_iterations", "m_num_iterations", "m_convergence", "m_table", "m_bins", "m_histogram", "m_coverage", "m_coverage_by_prediction", "m_calibration_error", "m_replicated", "m_summary",
            "m_risk_groups", "m_brier", "m_curves", "m_overlap", "m_balance", "m_sensitivity", "m_benchmarks", "m_feature_weights")


class Stata:
    """What an ado file does around its calls of the plugin."""

    state = host.state

    def set_data(self, columns, labels=None, touse=None):
        rows = len(next(iter(columns.values())))
        columns = dict(columns)
        columns[TOUSE] = [1.0] * rows if touse is None else [float(v) for v in touse]
        self.state.set_data(columns, labels)

    def call(self, command, **macros):
        """Sets the local macros bm_<name> as the ado file would, runs the command, and returns rc, the macros and the messages."""
        self.state.locals = {"bm_" + name: str(value) for name, value in macros.items()}
        self.state.locals.setdefault("bm_touse", TOUSE)
        for j, name in enumerate(MATRICES):
            self.state.locals.setdefault("bm_" + name, f"__00000{j}")
        self.state.displayed, self.state.errors = [], []
        host.run(command)
        return SimpleNamespace(
            rc=int(self.state.locals["bm_rc"]),
            macros={name[3:]: value for name, value in self.state.locals.items()},
            shown="".join(self.state.displayed),
            error="".join(self.state.errors),
        )

    def ok(self, command, **macros):
        result = self.call(command, **macros)
        assert result.rc == 0, result.error
        return result

    def matrix(self, macro):
        """A matrix by the macro of its temporary name: (values with None for missing, row names, column names)."""
        m = self.state.matrices[self.state.locals["bm_" + macro]]
        values = [[None if v >= host.MISSING else v for v in row] for row in m["values"]]
        return values, m["rows"], m["cols"]

    def column(self, name):
        return self.state.column(name)

    def draw(self, kind, options="", model="bartmachine"):
        """A command that draws (plot_convergence, plot_y_vs_yhat, else a kind of bartmachine_graph): computes the figure, empties the dataset as `preserve` and `drop _all` do, lets the plugin fill it, and returns the
        new dataset and the commands; then the dataset is put back as `restore` does."""
        given = {} if kind.startswith("plot_") else {"kind": kind}
        return self._drawn(self.call(kind if kind.startswith("plot_") else "graph", options=options, model=model, clevel="95", **given))

    def draw_pd(self, feature, options="", model="bartmachine"):
        """pd_plot: the numbers, and its plot as `draw` gives one (no commands without a plot)"""
        return self._drawn(self.call("pd", feature=feature, options=options, model=model, clevel="95"))

    def _drawn(self, result):
        if result.rc == 0:
            count = int(result.macros["num_commands"])
            result.data, result.commands = host.graph_data(count) if count else (None, [])
        return result

    def draw_check(self, kind, options="", model="bartmachine"):
        """check_assumption: the tests, and its plot as `draw` gives one (no commands without a plot)"""
        return self._drawn(self.call("check", kind=kind, options=options, model=model))


@pytest.fixture
def stata():
    host.state.reset()
    host._call("drop", names="_all")
    return Stata()


def read(path, convert=float):
    with open(path, newline="", encoding="utf-8") as f:
        rows = list(csv.reader(f))
    return {name: [None if v == "" else convert(v) for v in values] for name, values in zip(rows[0], zip(*rows[1:]))}


def reference(kind):
    folder = REFERENCE / kind
    data = read(folder / "data.csv", str)
    settings = dict(line.split("=") for line in (folder / "options.txt").read_text(encoding="utf-8").split())
    classification = settings.pop("classification", "0") == "1"
    # the options as a user of Stata types them
    stata_name = {python: (name, kind) for name, (python, kind) in host.ENGINE_OPTIONS.items()}
    words = ["classification"] if classification else []
    for python, value in settings.items():
        name, option_kind = stata_name[python]
        if option_kind == "flag":
            if value == "1":
                words.append(name)
        else:
            words.append(f"{name}({value})")
    return SimpleNamespace(
        kind=kind,
        columns={
            "x1": [None if v is None else float(v) for v in data["x1"]],
            "x2": [None if v is None else float(v) for v in data["x2"]],
            "group": data["group"],
            "y": [float(v) for v in data["y"]],
        },
        options=" ".join(words),
        classification=classification,
        predictions=read(folder / "predictions.csv"),
        posterior_row1=read(folder / "posterior_row1.csv")["draw"],
        sigsqs=None if classification else read(folder / "sigsqs.csv")["sigsq"],
        split_counts=read(folder / "split_counts.csv", int),
        bytes=(folder / "model.bart").read_bytes(),
        path=folder / "model.bart",
    )


@pytest.fixture(scope="session", params=["regression", "classification"])
def ref(request):
    return reference(request.param)


def small_data(rows=70, seed=1):
    """A small regression with two numbers and a factor."""
    import numpy as np

    rng = np.random.default_rng(seed)
    a, b = rng.uniform(size=rows), rng.uniform(size=rows)
    g = [["u", "v", "w"][i % 3] for i in range(rows)]
    y = 4 * a + np.array([0.0, 1.0, 2.0])[np.arange(rows) % 3] + rng.normal(scale=0.2, size=rows)
    return {"y": y.tolist(), "a": a.tolist(), "b": b.tolist(), "g": g, "c": (y > np.median(y)).astype(float).tolist()}


@pytest.fixture
def regression(stata):
    """Stata with the small data and a regression fitted to them."""
    stata.set_data(small_data())
    stata.fitted = stata.ok("fit", depvar="y", indepvars="a b g", factorvars="g", options=SMALL)
    return stata


@pytest.fixture
def classification(stata):
    stata.set_data(small_data())
    stata.fitted = stata.ok("fit", depvar="c", indepvars="a b g", factorvars="g", options="classification " + SMALL)
    return stata
