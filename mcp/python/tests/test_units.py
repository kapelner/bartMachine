"""What does not need a running server: reading data, and the calculations that the engine does not do. ../../test_server.py tests the tools."""
import json
import math
import warnings
from pathlib import Path

import bartmachine
import numpy as np
import pytest
from bartmachine_mcp import __version__, data, tools
from bartmachine_mcp.server import Server

MCP = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("case", json.loads((MCP / "csv_cases.json").read_text(encoding="utf-8")), ids=lambda c: c["what"])
def test_csv(case, tmp_path):
    path = tmp_path / "data.csv"
    path.write_bytes(case["csv"].encode("utf-8"))
    if "error" in case:
        with pytest.raises(data.ToolError, match=case["error"]):
            data.table_of(None, str(path))
        return
    table = data.table_of(None, str(path))
    assert {name: [None if data.is_missing(v) else v for v in column] for name, column in table.items()} == case["columns"]
    assert [name for name, column in table.items() if data.is_text(column)] == case["text"]


def test_a_written_table_reads_back(tmp_path):
    path = str(tmp_path / "out.csv")
    data.write_csv(path, [{"a": 'x, "y"', "b": 0.1}, {"a": "z", "b": math.nan}])
    table = data.table_of(None, path)
    assert table["a"] == ['x, "y"', "z"] and table["b"][0] == 0.1 and math.isnan(table["b"][1])


def test_inline_data():
    assert data.table_of([{"x": 1, "f": True}, {"x": None, "f": False}, {"g": "a"}], None)["f"] == ["TRUE", "FALSE", None]
    assert data.table_of({"x": [1, "b"]}, None)["x"] == ["1", "b"]
    for bad in ([1, 2], {"x": [1, 2], "y": [1]}, [{"x": [1]}], []):
        with pytest.raises(data.ToolError):
            data.table_of(bad, None)


def test_answers_have_8_digits_and_no_infinities():
    assert data.for_json({"x": np.array([1 / 3, math.inf, 2.0]), "n": np.int64(3)}) == {"x": [0.33333333, None, 2], "n": 3}


def test_errors_of_classes_are_the_engines():
    rng = np.random.default_rng(1)
    x, codes = rng.random((40, 2)), np.arange(40) % 3
    labels = ["a", "b", "c"]
    y = [labels[c] for c in codes]
    model = bartmachine.bart_machine(x, y, num_trees=5, num_burn_in=10, num_samples=20, seed=1, num_chains=1)
    p = model.predict(x)
    engine, ours = model.errors(y, p), tools.multiclass_errors(labels, codes.tolist(), p)
    for name, of_engine in (("misclassification_error", "misclassified"), ("brier_score", "brier"), ("log_loss", "log_loss")):
        assert ours[name] == pytest.approx(engine[of_engine].ravel()[0], rel=1e-12), name


def test_folds_are_balanced_and_those_of_the_javascript_server():
    classes = [i % 3 for i in range(12)]
    folds = tools.shuffled_folds(classes, 4, 1)
    assert folds == json.loads((MCP / "folds_case.json").read_text())
    for c in range(3):
        assert len({f for f, k in zip(folds, classes) if k == c}) == 4


def test_a_plot_that_fails_is_a_tool_error(monkeypatch):
    server = Server()

    def call(name, **arguments):
        return server.handle({"jsonrpc": "2.0", "id": 1, "method": "tools/call", "params": {"name": name, "arguments": arguments}})["result"]

    rows = [{"x": i / 40, "y": i % 7} for i in range(40)]
    assert not call("fit_model", data=rows, response="y", num_trees=5, num_burn_in=10, num_samples=20)["isError"]
    assert [c["type"] for c in call("partial_dependence", model_id="m1", predictor="x", plot=True)["content"]] == ["text", "image"]
    for error in (RuntimeError, KeyError):  # one of the engine, and a defect

        def fails(*_, error=error):
            raise error("no picture")

        monkeypatch.setattr(bartmachine.Figure, "png", fails)
        result = call("partial_dependence", model_id="m1", predictor="x", plot=True)
        assert result["isError"] and [c["type"] for c in result["content"]] == ["text"] and "no picture" in result["content"][0]["text"]
        assert not call("partial_dependence", model_id="m1", predictor="x")["isError"]


def test_the_copies_agree():
    assert (MCP / "javascript/lib/tools.json").read_bytes() == (MCP / "python/src/bartmachine_mcp/tools.json").read_bytes(), "copy tools.json to mcp/javascript/lib/"
    for path in ("python/manifest.json", "javascript/manifest.json", "javascript/package.json"):
        assert json.loads((MCP / path).read_text(encoding="utf-8"))["version"] == __version__, path


def test_only_the_warning_about_means_is_taken_out():
    def make():
        warnings.warn("The predictions of 3 of the 20 rows are posterior means that a few extreme draws rule", RuntimeWarning, stacklevel=1)
        warnings.warn("something else", UserWarning, stacklevel=1)
        return 7

    with pytest.warns(UserWarning, match="something else") as caught:
        result, unreliable = tools.counting_unreliable_means(make)
    assert result == 7 and len(caught) == 1
    assert unreliable == [tools.UNRELIABLE_MEANS.format("3")]
