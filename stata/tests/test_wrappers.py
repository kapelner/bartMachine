"""The models built on the fits and the models of three or more classes, through the functions that their ado files call, against
bindings/reference/wrappers and bindings/reference/multiclass: the fits give the bytes of the reference files, and predict gives their numbers."""
import re

import pytest

import host
from conftest import REFERENCE, read

WRAPPERS = REFERENCE / "wrappers"
MULTICLASS = REFERENCE / "multiclass"


def stata_options(path, extra_line=None):
    """options.txt as a user of Stata types them; the lines with a note are kept only if the note mentions extra_line"""
    stata_name = {python: (name, kind) for name, (python, kind) in host.ENGINE_OPTIONS.items()}
    words = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if "=" not in line or ":" in line:
            continue
        assignment, _, note = line.partition(" ")
        python, value = assignment.split("=")
        if note:
            if extra_line is None or extra_line not in note:
                continue
            words.append(f"num_time_points({value})")
            continue
        name, kind = stata_name[python]
        if kind == "flag":
            # sample_k is -1 (the engine's default) or 1 or 0; sparse is 1 or 0
            if value == "1":
                words.append(name)
            elif value == "0":
                words.append("no" + name)
        else:
            words.append(f"{name}({value})")
    return " ".join(words) + " threads(1) nolog"


def wrapper_data():
    data = read(WRAPPERS / "data.csv", str)
    columns = {name: [float(v) for v in data[name]] for name in ("x1", "x2", "treatment", "y", "time", "event", "cause", "y_hurdle")}
    columns["g"] = data["g"]
    return columns


FITS = {
    "causal": ("causal", dict(depvar="y", secondvar="treatment")),
    "survival": ("survival", dict(depvar="time", secondvar="event")),
    "competing_risks": ("competing_risks", dict(depvar="time", secondvar="cause")),
    "hurdle": ("hurdle", dict(depvar="y_hurdle", secondvar="")),
}


def shown(stata, model):
    """The summary that the ado files show after a fit or bart_machine_load, without the line breaks around it"""
    return stata.ok("summary", model=model, probrule="0.5").shown.strip("\n")


def expected(path):
    out = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        label, *values = line.split(" ")
        out[label] = [float(v) for v in values]
    return out


@pytest.mark.parametrize("kind", list(FITS))
def test_a_fit_gives_the_bytes_of_the_reference_and_predict_its_numbers(stata, kind, tmp_path):
    command, roles = FITS[kind]
    stata.set_data(wrapper_data(), touse=[1] * 10 + [0] * 70)
    stata.set_data(wrapper_data())
    options = stata_options(WRAPPERS / "options.txt", "survival" if kind in ("survival", "competing_risks") else None)
    result = stata.ok(command, indepvars="x1 x2 g", factorvars="g", options=options, m_results="__res", **roles)
    assert result.macros["kind"] == kind and int(result.macros["n"]) == 80
    # what the output of the fit, and of bart_machine_load, ends with: R's print(model)
    assert shown(stata, "bartmachine") == (WRAPPERS / f"summary_{kind}_fit.txt").read_text(encoding="utf-8").rstrip("\n")
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    assert (tmp_path / "m.bart").read_bytes() == (WRAPPERS / f"{kind}.bart").read_bytes()
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res")
    assert shown(stata, "loaded") == (WRAPPERS / f"summary_{kind}_loaded.txt").read_text(encoding="utf-8").rstrip("\n")
    # predict at the first 10 rows, with the coverage of the reference (0.95)
    stata.set_data(wrapper_data(), touse=[1] * 10 + [0] * 70)
    want = expected(WRAPPERS / f"{kind}_predictions.txt")
    chosen = {"causal": ("cate", "effects.cate_mean"), "survival": ("rmst", "curves.rmst_mean"), "competing_risks": ("median", "curves.median_estimate"),
              "hurdle": ("probzero", "hurdle.prob_zero")}[kind]
    stata.ok("predict", model="bartmachine", newvars="p", options=f"{chosen[0]} level(95)")
    got = stata.column("p")[:10]
    assert [v if v is not None else float("inf") for v in got] == want[chosen[1]]
    stata.ok("predict", model="bartmachine", newvars="lo hi", options="credible level(95)")
    lower = {"causal": "effects.cate_lower", "survival": "curves.rmst_lower", "competing_risks": "curves.rmst_lower", "hurdle": "hurdle.lower"}[kind]
    assert stata.column("lo")[:10] == want[lower]
    assert stata.column("p")[10:] == [None] * 70


def test_sparse_is_off_by_default_for_causal_effects_only(stata, tmp_path):
    stata.set_data(wrapper_data())
    given = stata_options(WRAPPERS / "options.txt")
    assert " sparse " in f" {given} "

    def saved(kind, sparse):
        command, roles = FITS[kind]
        words = [w for w in given.split() if w != "sparse"] + [sparse]
        stata.ok(command, indepvars="x1 x2 g", factorvars="g", options=" ".join(words), m_results="__res", **roles)
        (tmp_path / "s.bart").unlink(missing_ok=True)
        stata.ok("save", model="bartmachine", file=str(tmp_path / "s.bart"), options="")
        return (tmp_path / "s.bart").read_bytes()

    for kind, by_default, other in (("causal", "nosparse", "sparse"), ("hurdle", "sparse", "nosparse")):
        assert saved(kind, "sparse") == (WRAPPERS / f"{kind}.bart").read_bytes()
        assert saved(kind, "") == saved(kind, by_default) != saved(kind, other)


def test_the_sparse_prior_for_the_covariates_only(stata, tmp_path):
    stata.set_data(wrapper_data())
    given = stata_options(WRAPPERS / "options.txt")
    fit = dict(depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", m_results="__res")
    unset = " ".join(w for w in given.split() if w != "sparse")
    for options in (given, unset):  # sparse need not be given
        stata.ok("causal", options=f"{options} sparse_covariates_only", **fit)
        (tmp_path / "s.bart").unlink(missing_ok=True)
        stata.ok("save", model="bartmachine", file=str(tmp_path / "s.bart"), options="")
        assert (tmp_path / "s.bart").read_bytes() == (WRAPPERS / "causal_sparse_x.bart").read_bytes()
    stata.set_data(wrapper_data(), touse=[1] * 10 + [0] * 70)
    stata.ok("use", file=str(WRAPPERS / "causal_sparse_x.bart"), options="name(loaded)", m_results="__res")
    stata.ok("predict", model="loaded", newvars="p", options="cate level(95)")
    assert stata.column("p")[:10] == expected(WRAPPERS / "causal_sparse_x_predictions.txt")["effects.cate_mean"]
    stata.set_data(wrapper_data())
    refused = stata.call("causal", options=f"{unset} nosparse sparse_covariates_only", **fit)
    assert refused.rc == 198 and "cannot be combined with sparse = FALSE" in refused.shown + refused.error


def test_the_estimates_of_a_causal_model_and_the_grid_of_a_survival_model(stata):
    stata.set_data(wrapper_data())
    stata.ok("causal", depvar="y", secondvar="treatment", indepvars="x1 x2 g", factorvars="g", options=stata_options(WRAPPERS / "options.txt"),
             m_results="__res")
    values, rows, cols = stata.matrix("m_results")
    assert rows == ["ATE", "ATT", "ATC"] and cols == ["estimate", "sd", "lower", "upper", "n"]
    stata.ok("survival", depvar="time", secondvar="event", indepvars="x1 x2 g", factorvars="g",
             options=stata_options(WRAPPERS / "options.txt", "survival"), m_results="__res")
    values, _, _ = stata.matrix("m_results")
    assert values[0] == expected(WRAPPERS / "survival_predictions.txt")["curves.times"]


def test_errors_of_the_models_built_on_the_fits(stata):
    stata.set_data(wrapper_data())
    common = dict(indepvars="x1 x2 g", factorvars="g", m_results="__res")
    assert "bart_machine_competing_risks" in stata.call("survival", depvar="time", secondvar="cause", options="num_trees(5) nolog", **common).error
    assert stata.call("causal", depvar="y", secondvar="treatment", options="propensity(x1) nopropensity nolog", **common).rc == 198
    assert stata.call("hurdle", depvar="y_hurdle", secondvar="", options="num_time_points(4)", **common).rc == 198
    assert stata.call("causal", depvar="y", secondvar="treatment", options="overlap_rule(max) num_trees(5) nolog", **common).rc == 198
    stata.ok("hurdle", depvar="y_hurdle", secondvar="", options="num_trees(5) num_samples(20) num_burn_in(10) nolog", **common)
    assert stata.call("importance", model="bartmachine", options="").rc == 198  # a command of the plain models
    assert stata.call("predict", model="bartmachine", newvars="a", options="rmst").rc == 198
    assert stata.call("predict", model="bartmachine", newvars="a b", options="mean").rc == 103


@pytest.mark.parametrize("name, command, roles, own, predict", [
    ("treatment", "causal", ("y", "z"), "", "cate"), ("propensity_score", "causal", ("y", "z"), "", "cate"), ("time", "survival", ("t", "event"), "", "rmst"),
    ("time", "competing_risks", ("t", "cause"), "", "rmst"), ("num_previous", "recurrent", ("t", "event"), "id(who)", "expected"), ("propensity", "bcf", ("y", "z"), "num_effect_trees(5)", "cate")])
def test_a_covariate_with_the_name_of_an_added_column(stata, name, command, roles, own, predict, tmp_path):
    data = wrapper_data()
    data.update(z=data.pop("treatment"), t=data.pop("time"), who=[float(i) for i in range(len(data["y"]))])
    given = dict(depvar=roles[0], secondvar=roles[1], factorvars="", m_results="__res")
    small = f"{own} num_trees(5) num_burn_in(10) num_samples(20) num_chains(1) seed(1) threads(1) nolog"

    def fit(covariate, more=""):
        """What the fit shows, and the predictions of the model and of its file"""
        columns = {covariate if column == "x1" else column: values for column, values in data.items()}
        stata.set_data(columns)
        shown = stata.ok(command, indepvars=f"{covariate} x2", options=f"{small} {more}", **given).shown
        out = []
        (tmp_path / "m.bart").unlink(missing_ok=True)
        stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
        assert stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)", m_results="__res").shown == ""
        for model in ("bartmachine", "loaded"):
            stata.ok("predict", model=model, newvars=f"p_{model}", options=predict, clevel="95")
            out.append(stata.column(f"p_{model}"))
        return shown, out

    plain, numbers = fit("x1")
    shown, got = fit(name)
    assert plain == "" and f'"{name}" is called "x_{name}"' in shown
    assert got == numbers and got[0] == got[1]  # the name changes nothing but the name
    if command != "bcf":  # in a constraint the name is the covariate, and 3, after the two covariates, the first column that the model adds
        added = {"causal": "treatment", "survival": "time", "competing_risks": "time", "recurrent": "time"}[command]
        assert fit(name, f"interaction_constraints({name} 3, x2)")[1] == fit("x1", f"interaction_constraints(x1 {added}, x2)")[1]
    columns = {name if column == "x1" else column: values for column, values in data.items()}
    stata.set_data(columns)
    stata.ok(command, indepvars=f"{name} x2", options=f"{small} name(built) nowait", **given)
    assert f'"{name}" is called "x_{name}"' in stata.ok("wait", options="name(built)", m_results="__res").shown
    assert stata.ok("wait", options="name(built)", m_results="__res").shown == ""


def multiclass_data():
    data = read(MULTICLASS / "data.csv", str)
    labels = sorted(set(data["y"]))
    codes = {label: float(k + 1) for k, label in enumerate(labels)}
    columns = {"x1": [float(v) for v in data["x1"]], "x2": [float(v) for v in data["x2"]], "g": data["g"], "y": [codes[v] for v in data["y"]]}
    return columns, {"y": {value: label for label, value in codes.items()}}, codes


def multiclass_notes():
    notes = {}
    for line in (MULTICLASS / "options.txt").read_text(encoding="utf-8").splitlines():
        if ":" in line:
            key, _, value = line.partition(":")
            notes[key.strip()] = value.strip()
    return notes


@pytest.mark.parametrize("method", ["sequential", "probit_independent", "probit"])
def test_three_classes_give_the_bytes_of_the_reference(stata, method, tmp_path):
    columns, labels, codes = multiclass_data()
    stata.set_data(columns, labels)
    options = stata_options(MULTICLASS / "options.txt") + f" classification multiclass_method({method})"
    note = multiclass_notes().get(method)
    if note:
        name, _, value = note.partition(" ")
        numbers = " ".join(str(int(codes[label.strip()])) for label in value.split(","))
        options += f" {name}({numbers})"
    result = stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=options)
    assert result.macros["num_classes"] == "3" and result.macros["method"] == method and result.macros["classes"] == "hi lo mid"
    mask = lambda text: re.sub(r"built in [0-9.]+ (secs|mins)", "built in TIME", text)  # noqa: E731
    assert mask(shown(stata, "bartmachine")) == mask((MULTICLASS / f"summary_{method}_fit.txt").read_text(encoding="utf-8")).rstrip("\n")
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    assert (tmp_path / "m.bart").read_bytes() == (MULTICLASS / f"{method}.bart").read_bytes()
    stata.set_data(columns, labels, touse=[1] * 10 + [0] * (len(columns["y"]) - 10))
    stata.ok("predict", model="bartmachine", newvars="p1 p2 p3", options="pr")
    got = stata.column("p1")[:10] + stata.column("p2")[:10] + stata.column("p3")[:10]
    assert got == expected(MULTICLASS / f"{method}_predictions.txt")["probabilities.mean"]
    stata.ok("predict", model="bartmachine", newvars="c", options="class")
    assert set(stata.column("c")[:10]) <= {1.0, 2.0, 3.0}
    assert stata.call("predict", model="bartmachine", newvars="p1x p2x", options="pr").rc == 102
    # bart_machine_load gives the model back, with its classes
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(again)", m_results="__res")
    assert stata.state.locals["bm_kind"] == "multiclass"
    assert shown(stata, "again") == (MULTICLASS / f"summary_{method}_loaded.txt").read_text(encoding="utf-8").rstrip("\n")


def test_a_model_built_on_the_fits_is_saved_and_loaded(stata, tmp_path):
    stata.set_data(wrapper_data())
    stata.ok("hurdle", depvar="y_hurdle", secondvar="", indepvars="x1 x2 g", factorvars="g", options=stata_options(WRAPPERS / "options.txt"),
             m_results="__res")
    stata.ok("save", model="bartmachine", file=str(tmp_path / "h.bart"), options="")
    loaded = stata.ok("use", file=str(tmp_path / "h.bart"), options="name(h2)", m_results="__res")
    assert loaded.macros["kind"] == "hurdle"
    stata.ok("predict", model="h2", newvars="m", options="mean")
