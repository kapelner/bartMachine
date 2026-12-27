"""The reference models of bindings/reference, which every language reproduces bit by bit: here through the plugin,
from a dataset of the stand-in for Stata. Every comparison is ==, with no tolerance."""
import hashlib
import shutil

import pytest

import host
from conftest import THREADS, read

# group as numbers with value labels, in an order that is not that of the levels: the levels are the labels, sorted by their bytes
CODES = {"red": 1, "blue": 2, "green": 3}


def load(stata, ref, group="string"):
    columns = dict(ref.columns)
    labels = None
    if group == "labelled":
        columns["group"] = [None if v is None else CODES[v] for v in columns["group"]]
        labels = {"group": {code: text for text, code in CODES.items()}}
    stata.set_data(columns, labels)


def fit(stata, ref, threads=THREADS):
    return stata.ok("fit", depvar="y", indepvars="x1 x2 group", factorvars="group", options=f"{ref.options} threads({threads}) nolog")


def check_predictions(stata, ref, threads=THREADS):
    expected = ref.predictions
    stata.ok("predict", newvars="m", model="bartmachine", options=f"threads({threads})", clevel="95")
    assert stata.column("m") == expected["mean"]
    stata.ok("predict", newvars="lo hi", model="bartmachine", options=f"credible threads({threads})", clevel="95")
    assert stata.column("lo") == expected["credible_lower"]
    assert stata.column("hi") == expected["credible_upper"]
    if ref.classification:
        result = stata.call("predict", newvars="plo phi", model="bartmachine", options="prediction", clevel="95")
        assert result.rc == 198 and "regressions" in result.error
    else:
        stata.ok("predict", newvars="plo phi", model="bartmachine", options=f"prediction level(95) threads({threads})", clevel="90")
        assert stata.column("plo") == expected["prediction_lower"]
        assert stata.column("phi") == expected["prediction_upper"]
    stata.ok("predict", newvars="d", model="bartmachine", options=f"draws threads({threads})", clevel="95")
    assert [stata.column(f"d{j + 1}")[0] for j in range(len(ref.posterior_row1))] == ref.posterior_row1
    assert f"d{len(ref.posterior_row1) + 1}" not in stata.state.variables


def test_the_summary_is_rs(stata, ref, tmp_path):
    """The output after a fit and on replay: R's print(model) of the reference fit (1 thread) and of model.bart loaded, the build time masked"""
    import re

    mask = lambda text: re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)  # noqa: E731
    folder = ref.path.parent
    load(stata, ref)
    fit(stata, ref, threads=1)
    shown = stata.ok("summary", model="bartmachine", probrule="0.5").shown
    assert mask(shown.lstrip("\n")) == mask((folder / "summary_fit.txt").read_text(encoding="utf-8")).rstrip("\n") + "\n"
    if ref.classification:
        shown = stata.ok("summary", model="bartmachine", probrule="0.7").shown
        assert mask(shown.lstrip("\n")) == mask((folder / "summary_fit_prob_rule_0.7.txt").read_text(encoding="utf-8")).rstrip("\n") + "\n"
    assert stata.call("summary", model="bartmachine", probrule="2").rc == 198
    shutil.copy(ref.path, tmp_path / "model.bart")
    stata.ok("use", file=str(tmp_path / "model.bart"), options="name(loaded)" + (" classes(0 1)" if ref.classification else ""))
    shown = stata.ok("summary", model="loaded", probrule="0.5").shown
    assert mask(shown.lstrip("\n")) == mask((folder / "summary_loaded.txt").read_text(encoding="utf-8")).rstrip("\n") + "\n"


def test_an_array_reproduces_r(stata, ref):
    """bart_machine_arr 3: the fit and 2 more models (R's bartMachineArr(fit, R = 3)); predict, average(): R's predict_bartMachineArr, bit for bit"""
    load(stata, ref)
    fit(stata, ref)
    result = stata.ok("arr", model="bartmachine", names="3", options=f"threads({THREADS}) nolog")
    assert result.macros["arr"] == "bartmachine bartmachine_2 bartmachine_3" and result.macros["num_models"] == "3"
    stata.ok("predict", newvars="avg", model="bartmachine", options=f"average({result.macros['arr']}) threads({THREADS})", clevel="95")
    assert stata.column("avg") == read(ref.path.parent / "array_predictions.csv")["mean"]
    assert stata.ok("arr", model="bartmachine", names="1", options="nolog").macros["arr"] == "bartmachine"
    for bad, options in (("0", ""), ("x", ""), ("1.5", ""), ("2", "num_trees(5)")):
        assert stata.call("arr", model="bartmachine", names=bad, options=options).rc == 198, (bad, options)


@pytest.mark.parametrize("group", ["string", "labelled"])
def test_fit_reproduces_the_reference(stata, ref, group, tmp_path):
    load(stata, ref, group)
    result = fit(stata, ref)
    assert result.macros["n"] == str(len(ref.columns["y"]))
    assert result.macros["features"].split() == list(ref.split_counts)
    assert (result.macros["num_trees"], result.macros["num_samples"], result.macros["num_chains"]) == ("10", "100", "2")
    assert result.macros["classification"] == ("1" if ref.classification else "0")
    check_predictions(stata, ref)

    # saving gives the bytes of the reference, so that every other language reads the model
    saved = stata.ok("save", file=str(tmp_path / "model.bart"), model="bartmachine", options="")
    assert (tmp_path / "model.bart").read_bytes() == ref.bytes
    assert hashlib.sha256((tmp_path / "model.bart").read_bytes()).hexdigest() in (ref.path.parent.parent / "SHA256SUMS").read_text(encoding="utf-8")
    assert saved.macros["file_out"] == str(tmp_path / "model.bart")

    # the draws of sigma^2 and the numbers of splits
    stata.ok("var_counts", file=str(tmp_path / "splits.csv"), model="bartmachine", options="")
    assert {k: v for k, v in read(tmp_path / "splits.csv", int).items() if k != "draw"} == ref.split_counts
    if not ref.classification:
        stata.ok("sigsqs", file=str(tmp_path / "sigsq"), model="bartmachine", options="")
        assert read(tmp_path / "sigsq.csv")["sigsq"] == ref.sigsqs


@pytest.mark.parametrize("threads", [1, 4])
def test_any_number_of_threads_gives_the_same_model(stata, ref, threads, tmp_path):
    load(stata, ref)
    fit(stata, ref, threads)
    stata.ok("save", file=str(tmp_path / "model"), model="bartmachine", options="")
    assert (tmp_path / "model.bart").read_bytes() == ref.bytes
    stata.ok("predict", newvars="m", model="bartmachine", options=f"threads({threads})", clevel="95")
    assert stata.column("m") == ref.predictions["mean"]


@pytest.mark.parametrize("group", ["string", "labelled"])
def test_the_file_of_the_reference_loads_and_predicts_the_same(stata, ref, group, tmp_path):
    load(stata, ref, group)
    shutil.copy(ref.path, tmp_path / "model.bart")  # without a JSON file beside it, as another language saves it
    result = stata.ok("use", file=str(tmp_path / "model.bart"), options="")
    assert result.macros["indepvars_out"] == "x1 x2 group"
    assert result.macros["factorvars_out"] == "group"
    assert result.macros["classification"] == ("1" if ref.classification else "0")
    assert "no classes" not in result.shown
    if ref.classification:  # the file has the names of the classes, which are numbers
        assert (result.macros["class0"], result.macros["class1"]) == ("0", "1")
    check_predictions(stata, ref, 1)
    stata.ok("save", file=str(tmp_path / "again.bart"), model="bartmachine", options="")
    assert (tmp_path / "again.bart").read_bytes() == ref.bytes


@pytest.mark.parametrize("group", ["string", "labelled"])
def test_the_version_1_file_of_the_reference_loads(stata, ref, group, tmp_path):
    """model_v1.bart is the same fit in the layout of bartMachine 2.2: it loads, predicts the same numbers, and saving it writes the bytes of
    model.bart, once the classes of a classification, which version 1 does not have, are given. (bart_machine_save does not write version 1.)"""
    load(stata, ref, group)
    shutil.copy(ref.path.with_name("model_v1.bart"), tmp_path / "model_v1.bart")
    result = stata.ok("use", file=str(tmp_path / "model_v1.bart"), options="")
    assert result.macros["indepvars_out"] == "x1 x2 group"
    assert result.macros["classification"] == ("1" if ref.classification else "0")
    assert ("no classes" in result.shown) == ref.classification
    check_predictions(stata, ref, 1)
    stata.ok("save", file=str(tmp_path / "again.bart"), model="bartmachine", options="")
    if ref.classification:
        assert (tmp_path / "again.bart").read_bytes() == ref.path.with_name("model_v2.bart").read_bytes()
        assert "no classes" in stata.ok("use", file=str(ref.path.with_name("model_v2.bart")), options="").shown
        assert "no classes" not in stata.ok("use", file=str(ref.path.with_name("model_v2.bart")), options="classes(0 1)").shown
        stata.ok("save", file=str(tmp_path / "again.bart"), model="bartmachine", options="replace")
    assert (tmp_path / "again.bart").read_bytes() == ref.bytes


def test_extended_missing_values_are_missing(stata, ref, tmp_path):
    """.a to .z, which are larger than `.`, are missing values as well"""
    load(stata, ref, "labelled")
    for values in stata.state.variables.values():
        values[:] = [v * 1.0001 if v >= host.MISSING else v for v in values]
    fit(stata, ref)
    stata.ok("save", file=str(tmp_path / "model.bart"), model="bartmachine", options="")
    assert (tmp_path / "model.bart").read_bytes() == ref.bytes
