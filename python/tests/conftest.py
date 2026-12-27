import csv
import os
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

os.environ.setdefault("MPLBACKEND", "Agg")  # the checks of the noise draw

# bindings/reference of the repository
REFERENCE = Path(os.environ.get("BARTMACHINE_REFERENCE", Path(__file__).resolve().parents[2] / "bindings" / "reference"))


def read(path, convert=float):
    with open(path, newline="") as f:
        rows = list(csv.reader(f))
    return {name: [None if v == "" else convert(v) for v in values] for name, values in zip(rows[0], zip(*rows[1:]))}


def typed(options):
    """Values of options.txt (numbers) as the options take them: true or false where the engine's default is a boolean"""
    import bartmachine

    defaults = bartmachine.default_options()
    return {name: bool(v) if isinstance(defaults.get(name), bool) else v for name, v in options.items()}


def reference(kind):
    folder = REFERENCE / kind
    data = read(folder / "data.csv", str)
    X = {"x1": [None if v is None else float(v) for v in data["x1"]], "x2": [float(v) for v in data["x2"]], "group": data["group"]}
    y = np.array([float(v) for v in data["y"]])
    options = {name: int(value) for name, value in (line.split("=") for line in (folder / "options.txt").read_text().split())}
    classification = bool(options.pop("classification", 0))
    options = typed(options)
    return SimpleNamespace(
        kind=kind, X=X, y=y, options=options, classification=classification,
        predictions=read(folder / "predictions.csv"),
        array_predictions=read(folder / "array_predictions.csv")["mean"],
        posterior_row1=read(folder / "posterior_row1.csv")["draw"],
        sigsqs=None if classification else read(folder / "sigsqs.csv")["sigsq"],
        split_counts=read(folder / "split_counts.csv", int),
        bytes=(folder / "model.bart").read_bytes(), path=folder / "model.bart",
    )


@pytest.fixture(scope="session", params=["regression", "classification"])
def ref(request):
    return reference(request.param)


@pytest.fixture(scope="session")
def regression():
    return reference("regression")


@pytest.fixture(scope="session")
def classification():
    return reference("classification")


# BARTMACHINE_THREADS: what scripts/dev/compute_slot.sh allows on a shared machine
THREADS = int(os.environ.get("BARTMACHINE_THREADS", 2))
SMALL = dict(num_trees=10, num_burn_in=20, num_samples=40, num_chains=2, seed=3, num_threads=THREADS)


@pytest.fixture(scope="session")
def data():
    rng = np.random.default_rng(1)
    X = rng.uniform(size=(80, 3))
    return X, 4 * X[:, 0] + rng.normal(scale=0.2, size=80)
