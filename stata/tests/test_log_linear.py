"""The log-linear models (bart_machine_count, and bart_machine with multiclass_method(logit)), through the functions that their ado files call, against
bindings/reference/log_linear, which R wrote: the fits and the loaded files, what predict gives and what is shown."""
import csv
import re

import pytest

from conftest import REFERENCE, read
from test_extended import predicted
from test_wrappers import expected, multiclass_data, shown

FOLDER = REFERENCE / "log_linear"
SETTINGS = "num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7) threads(2) nolog"
VARIABLES = dict(indepvars="x1 x2 g", factorvars="g", m_results="__res")
COUNTS = {"poisson": ("y_poisson", "exposure(exposure)", 95),
          "negative_binomial": ("y_nb", "family(negative_binomial) exposure(exposure) prior_sd(0.7) dispersion_prior(4 2) level(90)", 90)}


def texts():
    out, name = {}, None
    for line in (FOLDER / "messages.txt").read_text(encoding="utf-8").splitlines():
        if line.startswith("== "):
            name = line[3:]
            out[name] = []
        else:
            out[name].append(line)
    return {name: "\n".join(lines).strip("\n") for name, lines in out.items()}


def without_time(text):
    return re.sub(r"built in [0-9.]+ secs", "built in <time> secs", text)


def count_data():
    data = read(FOLDER / "data.csv", str)
    return {name: values if name == "g" else [float(v) for v in values] for name, values in data.items()}


FIRST = [1] * 10 + [0] * 70


@pytest.mark.parametrize("family", list(COUNTS))
def test_counts_are_rs(stata, family, tmp_path):
    response, options, level = COUNTS[family]
    want, said = expected(FOLDER / f"{family}.txt"), texts()
    stata.set_data(count_data())
    result = stata.ok("count", depvar=response, options=f"{options} {SETTINGS}", **VARIABLES)
    assert result.macros["kind"] == "count" and result.macros["family"] == family and int(result.macros["n"]) == 80
    assert shown(stata, "bartmachine") == said[f"{family}.fit"]
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    assert (tmp_path / "m.bart").read_bytes() == (FOLDER / f"{family}.bart").read_bytes()
    loaded = stata.ok("use", file=str(FOLDER / f"{family}.bart"), options="name(loaded)", m_results="__res")
    assert loaded.macros["kind"] == "count" and shown(stata, "loaded") == said[f"{family}.loaded"]
    stata.set_data(count_data(), touse=FIRST)
    for model in ("bartmachine", "loaded"):
        def rows(options, count=1):
            values = predicted(stata, model, options, count)
            return [v for j in range(count) for v in values[80 * j:80 * j + 10]]
        its = f"exposure(exposure) level({level})"
        assert rows(f"mean {its}") == want["expected.mean"] and rows(f"probzero {its}") == want["expected.prob_zero"]
        assert rows(f"credible {its}", 2) == want["expected.lower"] + want["expected.upper"]
        assert rows(f"prediction {its}", 2) == want["expected.pi_lower"] + want["expected.pi_upper"]
        assert rows("mean") == rows("mean exposure(1)") == want["rates.mean"]  # without exposure() the rates
        assert rows("prediction level(80)", 2) == want["rates.pi_lower"] + want["rates.pi_upper"]
        path = tmp_path / f"{model}.csv"
        if family == "poisson":
            assert stata.call("draws", model=model, file=str(path), options="dispersion replace").rc == 198
        else:
            stata.ok("draws", model=model, file=str(path), options="dispersion replace")
            with open(path, newline="") as f:
                header, *lines = csv.reader(f)
            assert header[1:] == ["dispersion"] and [float(line[1]) for line in lines] == want["dispersion"]


def test_wrong_input_to_a_count_model_is_refused(stata):
    data = count_data()
    data["half"], data["zero"], data["negative"] = [v + 0.5 for v in data["y_nb"]], [0.0] * 80, [-v for v in data["exposure"]]
    stata.set_data(data)

    def refused(says, options="", depvar="y_poisson"):
        result = stata.call("count", depvar=depvar, options=f"{options} {SETTINGS}", **VARIABLES)
        assert result.rc != 0 and says in result.error, (says, result.rc, result.error)
    refused("whole numbers", depvar="half")
    refused("All counts are 0", depvar="zero")
    refused("exposure must be positive", "exposure(negative)")
    refused("also a covariate", "exposure(x1)")
    refused("poisson or negative_binomial", "family(binomial)")
    refused("two positive numbers", "family(negative_binomial) dispersion_prior(1)")
    refused("does not support sample_k", "sample_k")
    refused("error variance", "q(0.8)")
    stata.ok("count", depvar="y_poisson", options=SETTINGS, **VARIABLES)
    assert stata.call("predict", newvars="p", model="bartmachine", options="mean exposure(0)", clevel="95").rc != 0
    assert stata.call("predict", newvars="p", model="bartmachine", options="positive", clevel="95").rc == 198


def test_logit_is_rs(stata, tmp_path):
    want, said = expected(FOLDER / "logit.txt"), texts()
    columns, labels, _ = multiclass_data()
    stata.set_data(columns, labels)
    result = stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=f"{SETTINGS} classification multiclass_method(logit)")
    assert result.macros["method"] == "logit"
    assert without_time(shown(stata, "bartmachine")) == said["logit.fit"]
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    assert (tmp_path / "m.bart").read_bytes() == (FOLDER / "logit.bart").read_bytes()
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(again)", m_results="__res")
    assert without_time(shown(stata, "again")) == said["logit.loaded"]
    n = len(columns["y"])
    stata.set_data(columns, labels, touse=[1] * 10 + [0] * (n - 10))
    for model in ("bartmachine", "again"):
        values = predicted(stata, model, "pr", 3)
        assert [v for j in range(3) for v in values[n * j:n * j + 10]] == want["probabilities.mean"]
    stata.set_data(columns, labels)
    assert stata.call("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=f"{SETTINGS} classification multiclass_method(logit) sample_k").rc != 0


def test_a_count_model_with_missing_values_is_loaded(stata):
    stata.set_data(count_data())
    assert stata.ok("use", file=str(FOLDER / "poisson_missing.bart"), options="name(holes)", m_results="__res").macros["kind"] == "count"
    data = count_data()
    data["x2"] = [None if i % 3 == 0 else v for i, v in enumerate(data["x2"])]
    stata.set_data(data, touse=FIRST)
    assert predicted(stata, "holes", "mean")[:10] == expected(FOLDER / "poisson_missing.txt")["rates.mean"]
