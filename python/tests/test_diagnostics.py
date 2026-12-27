"""Convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix, against the references R
wrote in bindings/reference (make_convergence_reference.R, make_nodes_reference.R): numbers with ==, text line for line"""
import csv
import math

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE, THREADS


def values_file(path):
    """name, then its numbers (nan: NA), a line per result"""
    out = {}
    for line in path.read_text().splitlines():
        name, *numbers = line.split(" ")
        out[name] = [float(v) for v in numbers]
    return out


def same(actual, expected):
    actual = np.asarray(actual, dtype=float).ravel(order="F").tolist()
    return len(actual) == len(expected) and all(a == e or (math.isnan(a) and math.isnan(e)) for a, e in zip(actual, expected))


def same_results(diagnostics, expected):
    assert list(diagnostics.results) == list(expected)
    for name, numbers in expected.items():
        if name in ("row", "rows", "chains_f"):
            numbers = [v - 1 for v in numbers]  # R's (and the reference's) indexes are from 1, the package's from 0 (NaN stays NaN)
        assert same(diagnostics[name], numbers), name


# ---- convergence diagnostics (R's bart_machine_convergence_diagnostics() and its print())


def test_convergence_diagnostics_are_rs(ref):
    folder = ref.path.parent
    model = bartmachine.bart_machine(ref.X, ref.y, classification=ref.classification, num_threads=THREADS, **ref.options)
    diagnostics = model.bart_machine_convergence_diagnostics(ref.X, num_threads=THREADS)
    same_results(diagnostics, values_file(folder / "convergence_fit_values.txt"))
    assert str(diagnostics) == diagnostics.text(10) == (folder / "convergence_fit.txt").read_text()
    loaded = bartmachine.bart_machine_load(ref.path).bart_machine_convergence_diagnostics()
    same_results(loaded, values_file(folder / "convergence_loaded_values.txt"))
    assert str(loaded) == (folder / "convergence_loaded.txt").read_text()
    if not ref.classification:
        rows = model.bart_machine_convergence_diagnostics(ref.X, rows=[4, 0, 59, 21, 36], rhat_threshold=1.05, geweke_frac1=0.2, geweke_frac2=0.4,
                                             geweke_z_threshold=1, num_threads=1)
        same_results(rows, values_file(folder / "convergence_rows_values.txt"))
        assert rows.text(max_rows_shown=1) == (folder / "convergence_rows.txt").read_text()
        # indexes from 0: the rows asked for, the first row of f(x) and the chains; the text keeps R's numbers from 1
        assert rows["rows"].tolist() == [4, 0, 59, 21, 36] and rows["row"][rows["quantity"] == 3][0] == 4
        assert rows["chains_f"].min() == 0
        with pytest.raises(ValueError, match="between 0 and"):
            model.bart_machine_convergence_diagnostics(ref.X, rows=[len(ref.y)])
        uneven = bartmachine.bart_machine(ref.X, ref.y, num_threads=2, **{**ref.options, "num_chains": 3, "thin": 2, "dispersed_starts": True})
        diagnostics = uneven.bart_machine_convergence_diagnostics(ref.X, num_rows=7, num_threads=1)
        same_results(diagnostics, values_file(folder / "convergence_uneven_values.txt"))
        assert str(diagnostics) == (folder / "convergence_uneven.txt").read_text()


def test_convergence_diagnostics_refusals(regression):
    loaded = bartmachine.bart_machine_load(regression.path)
    with pytest.raises(ValueError, match="training data"):
        loaded.bart_machine_convergence_diagnostics(rows=[1])
    with pytest.raises(ValueError):
        loaded.bart_machine_convergence_diagnostics(geweke_frac1=0.6)
    with pytest.raises(ValueError):
        loaded.bart_machine_convergence_diagnostics(rhat_threshold=0.99)


# ---- the nodes, the model matrix, the linearity test and the early stop (nodes/)


@pytest.fixture(scope="module")
def nodes(ref):
    model = bartmachine.bart_machine(ref.X, ref.y, classification=ref.classification, num_threads=THREADS, keep_leaf_y_avg=True, **ref.options)
    return model, values_file(REFERENCE / "nodes" / f"{ref.kind}.txt")


def first(X, k):
    return {name: values[:k] for name, values in X.items()}


def test_residuals_and_model_matrix_are_rs(ref, nodes):
    _, expected = nodes
    assert same(bartmachine.ols_residuals(ref.X, ref.y), expected["ols_residuals"])
    matrix, features = bartmachine.dummify_data(ref.X)
    assert features == ["x1", "x2", "group_blue", "group_green", "group_red"] and same(matrix, expected["model_matrix"])


def test_nodes_are_rs(ref, nodes):
    model, expected = nodes
    assert model.to_bytes() == ref.bytes  # the averages of the leaves are kept in memory only, and no draw changes
    assert model.predict(ref.X).tolist() == ref.predictions["mean"]
    new = first(ref.X, 9)
    for threads in (1, 3):
        assert same(model.get_projection_weights(ref.X, new, num_threads=threads), expected["projection_weights"])
    same_leaf = model.node_prediction_training_data_indices(ref.X, new)
    assert same_leaf.dtype == np.bool_ and same_leaf.shape == (9, model.num_samples, model.num_trees, len(ref.y))
    assert same(same_leaf.sum(axis=3), expected["same_leaf_counts"])
    assert same(same_leaf[:, :2], expected["same_leaf_samples_1_2"])
    # the leaves of the rows, which reach the same leaf where node_prediction_training_data_indices says so
    leaves = model.leaves(ref.X)
    assert leaves.shape == (len(ref.y), model.num_samples, model.num_trees)
    assert np.array_equal(same_leaf, leaves[:9, :, :, None] == np.moveaxis(leaves, 0, -1)[None])
    assert np.array_equal(model.node_prediction_training_data_indices(ref.X), leaves[:, :, :, None] == np.moveaxis(leaves, 0, -1)[None])
    # numbered from 0: the first tree, the root, the leaves and the split features
    first_tree = model.extract_raw_node_data(0)
    assert first_tree["tree"][0] == 0 and first_tree["node"][0] == 0 and first_tree["depth"][0] == 0 and leaves.min() == 0
    splits = first_tree["split_feature"][first_tree["is_leaf"] == 0]
    assert splits.min() >= 0 and splits.max() < len(model.features) and np.isnan(first_tree["split_feature"][first_tree["is_leaf"] == 1]).all()
    for sample in (1, 40):  # the reference's samples are R's, from 1; its tree, node, left and split_feature are from 0 as here
        table = model.extract_raw_node_data(sample - 1, ref.X)
        names = [name.split(".", 1)[1] for name in expected if name.startswith(f"nodes_{sample}.")]
        assert list(table) == names
        for name in names:
            assert same(table[name], expected[f"nodes_{sample}.{name}"]), name
    without = model.extract_raw_node_data(39)
    assert np.isnan(without["num_records"]).all() and np.isnan(without["posterior_variance"]).all()
    assert same(without["leaf_value"], expected["nodes_40.leaf_value"])
    loaded = bartmachine.bart_machine_load(ref.path)
    table = loaded.extract_raw_node_data(39, ref.X)
    assert same(table["num_records"], expected["nodes_40.num_records"]) and same(table["leaf_value"], expected["nodes_40.leaf_value"])
    assert same(loaded.get_projection_weights(ref.X, new), expected["projection_weights"])


def test_refusals_of_the_node_functions(ref, nodes):
    model, _ = nodes
    with pytest.raises(ValueError):
        model.node_prediction_training_data_indices(first(ref.X, 10))  # not the training data
    with pytest.raises(ValueError):
        model.extract_raw_node_data(model.num_samples)


def test_the_early_stop_is_rs(regression, nodes):
    if "permutation.fit" not in nodes[1]:
        pytest.skip("only the regression has a permutation test")
    _, expected = nodes
    options = {**regression.options, "keep_leaf_y_avg": True}
    for threads in (1, 3):
        result = bartmachine.cov_importance_test(regression.X, regression.y, "x2", num_permutations=19, stop_alpha=0.2, num_threads=threads, **options)
        assert [result.fit, result.p_value] == [expected["permutation.fit"][0], expected["permutation.p_value"][0]]
        assert result.permuted_fits.tolist() == expected["permutation.permuted_fits"]
    everything = bartmachine.cov_importance_test(regression.X, regression.y, "x2", num_permutations=19, num_threads=2, **options)
    assert len(everything.permuted_fits) == 19
    with pytest.raises(ValueError):
        bartmachine.cov_importance_test(regression.X, regression.y, "x2", num_permutations=19, stop_alpha=1.5, **options)


def test_the_linearity_test_is_rs():
    with open(REFERENCE / "wrappers" / "data.csv", newline="") as f:
        rows = list(csv.DictReader(f))
    X = {"x1": [float(r["x1"]) for r in rows], "x2": [float(r["x2"]) for r in rows], "g": [r["g"] for r in rows]}
    y = np.array([float(r["end_time"]) for r in rows])
    expected = values_file(REFERENCE / "nodes" / "linearity.txt")
    assert same(bartmachine.ols_residuals(X, y), expected["ols_residuals"])
    for threads in (1, 4):
        result = bartmachine.linearity_test(X, y, num_permutations=19, stop_alpha=0.2, num_threads=threads, num_trees=10, num_burn_in=50,
                                            num_samples=100, num_chains=2, seed=11)
        assert len(result.permuted_fits) < 19 and result.columns == ()
        assert [result.fit, result.p_value] == [expected["permutation.fit"][0], expected["permutation.p_value"][0]]
        assert result.permuted_fits.tolist() == expected["permutation.permuted_fits"]
