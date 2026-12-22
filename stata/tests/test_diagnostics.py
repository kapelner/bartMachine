"""bart_machine_convergence, linearity_test, cov_importance_test's stop_alpha(), extract_raw_node_data and get_projection_weights against the
references R wrote in bindings/reference (make_convergence_reference.R, make_nodes_reference.R), through the functions the ado files call.
Numbers with ==, text line for line."""
import csv
import math

import pytest

from conftest import REFERENCE, THREADS, reference


def values_file(path):
    out = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        name, *numbers = line.split(" ")
        out[name] = [float(v) for v in numbers]
    return out


def same(actual, expected):
    return len(actual) == len(expected) and all(a == e or ((a is None or math.isnan(a)) and math.isnan(e)) for a, e in zip(actual, expected))


def fit(stata, ref, extra=""):
    stata.set_data(ref.columns)
    stata.ok("fit", depvar="y", indepvars="x1 x2 group", factorvars="group", options=f"{ref.options} {extra} threads({THREADS}) nolog")


def column_of(values, j):
    return [row[j] for row in values]


def test_convergence_is_rs(stata, ref):
    folder = ref.path.parent
    fit(stata, ref)
    result = stata.ok("convergence", model="bartmachine", options=f"threads({THREADS})")
    assert result.shown == (folder / "convergence_fit.txt").read_text(encoding="utf-8")
    expected = values_file(folder / "convergence_fit_values.txt")
    values, rows, cols = stata.matrix("m_diagnostics")
    assert cols == ["quantity", "row", "rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag"]
    for j, name in enumerate(cols):
        assert same(column_of(values, j), expected[name]), name
    assert float(result.macros["max_rhat"]) == expected["max_rhat"][0]
    assert result.macros["rows"] == " ".join(str(int(v)) for v in expected["rows"])
    if not ref.classification:
        result = stata.ok("convergence", model="bartmachine",
                          options="rows(5 1 60 22 37) rhat_threshold(1.05) geweke_frac1(0.2) geweke_frac2(0.4) geweke_z_threshold(1) max_rows_shown(1) threads(1)")
        assert result.shown == (folder / "convergence_rows.txt").read_text(encoding="utf-8")
    # model.bart loaded: no training data, as R's num_rows = 0
    stata.ok("use", file=str(ref.path), options="name(loaded)" + (" classes(0 1)" if ref.classification else ""))
    result = stata.ok("convergence", model="loaded")
    assert result.shown == (folder / "convergence_loaded.txt").read_text(encoding="utf-8")
    assert stata.call("convergence", model="loaded", options="rows(1)").rc == 198


def test_convergence_needs_the_observations_of_the_fit(stata):
    regression = reference("regression")
    fit(stata, regression)
    stata.set_data(regression.columns, touse=[1.0] * 10 + [0.0] * (len(regression.columns["y"]) - 10))
    result = stata.call("convergence", model="bartmachine")
    assert result.rc == 198 and "fitted to" in result.error


def test_nodes_and_weights_are_rs(stata, ref):
    expected = values_file(REFERENCE / "nodes" / f"{ref.kind}.txt")
    fit(stata, ref, "keepleafyavg")
    for sample in (1, 40):
        result = stata.ok("nodes", model="bartmachine", options=f"sample({sample})")
        values, _, cols = stata.matrix("m_nodes")
        assert cols == [name.split(".", 1)[1] for name in expected if name.startswith(f"nodes_{sample}.")]
        for j, name in enumerate(cols):
            assert same(column_of(values, j), expected[f"nodes_{sample}.{name}"]), name
        assert result.macros["with_data"] == "1"
    assert stata.call("nodes", model="bartmachine", options="sample(0)").rc == 198
    # the projection weights at the first 9 observations, of the estimation sample
    n = len(ref.columns["y"])
    columns = {**ref.columns, "es": [1.0] * n}
    stata.set_data(columns, touse=[1.0] * 9 + [0.0] * (n - 9))
    stata.ok("weights", model="bartmachine", esample="es", options=f"threads({THREADS})")
    values, _, _ = stata.matrix("m_weights")
    assert same([values[i][j] for j in range(n) for i in range(9)], expected["projection_weights"])
    assert stata.call("weights", model="bartmachine", esample="").rc == 198


def test_early_stop_and_linearity_are_rs(stata):
    regression = reference("regression")
    expected = values_file(REFERENCE / "nodes" / "regression.txt")
    fit(stata, regression)
    result = stata.ok("permtest", model="bartmachine", vars="x2", options=f"num_permutations(19) stop_alpha(0.2) threads({THREADS})")
    assert float(result.macros["p"]) == expected["permutation.p_value"][0] and float(result.macros["fit"]) == expected["permutation.fit"][0]
    assert same(column_of(stata.matrix("m_permuted")[0], 0), expected["permutation.permuted_fits"])
    # linearity_test of end_time of wrappers/data.csv on x1, x2, g
    with open(REFERENCE / "wrappers" / "data.csv", newline="", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    stata.set_data({"x1": [float(r["x1"]) for r in rows], "x2": [float(r["x2"]) for r in rows], "g": [r["g"] for r in rows],
                    "end_time": [float(r["end_time"]) for r in rows]})
    stata.ok("fit", depvar="end_time", indepvars="x1 x2 g", factorvars="g", options="num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(11) nolog")
    expected = values_file(REFERENCE / "nodes" / "linearity.txt")
    result = stata.ok("linearity", model="bartmachine", options=f"num_permutations(19) stop_alpha(0.2) threads({THREADS})")
    assert float(result.macros["p"]) == expected["permutation.p_value"][0] and float(result.macros["fit"]) == expected["permutation.fit"][0]
    assert int(result.macros["num_permutations"]) < 19
    assert same(column_of(stata.matrix("m_permuted")[0], 0), expected["permutation.permuted_fits"])


def test_linearity_is_for_regressions(stata):
    fit(stata, reference("classification"))
    result = stata.call("linearity", model="bartmachine")
    assert result.rc == 198 and "regressions" in result.error
