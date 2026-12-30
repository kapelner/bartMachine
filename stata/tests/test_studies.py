"""Messages, cross-validation, the search for hyperparameters, tree counts, split probabilities, the scaled projection weights and the diagnostics of
multiclass models against what R gives (bindings/reference/studies, make_studies_reference.R), through the functions the ado files call: numbers with ==,
but the scaled weights to 1e-10, and texts line for line. The leaves and the model matrix against bindings/reference/nodes."""
import csv
import re
import zlib

import pytest

import host
from conftest import REFERENCE, SMALL, THREADS, reference, small_data
from test_diagnostics import column_of, same, values_file
from test_wrappers import multiclass_data, multiclass_notes

FOLDER = REFERENCE / "studies"
GRID = {"regression": "num_trees_cvs(5 10) k_cvs(2 3) nu_q_cvs(3 0.9 10 0.75) k_folds(3)", "classification": "num_trees_cvs(5 10) k_cvs(2 3) k_folds(3)"}
MORE = "alpha_cvs(0.95 0.5) num_cuts_cvs(0 20)"
NOISE = "heteroskedastic_cvs(0 1) num_variance_trees(5)"
RULES = ["local", "global_max", "global_se"]


def texts_file():
    out, name = {}, None
    for line in (FOLDER / "messages.txt").read_text().splitlines():
        if line.startswith("== "):
            name = line[3:]
            out[name] = []
        else:
            out[name].append(line)
    return out


TEXTS = texts_file()


def lines(text):
    return text.rstrip("\n").split("\n")


def by_columns(values):
    return [row[j] for j in range(len(values[0])) for row in values]


def options_of(ref, extra="", trees=False, threads=THREADS):
    options = ref.options if trees else re.sub(r"\bnum_trees\(\d+\) ?", "", ref.options)
    return f"{options} threads({threads}) nolog {extra}"


def variables(ref):
    return dict(depvar="y", indepvars="x1 x2 group", factorvars="group")


def fit(stata, ref, extra=""):
    stata.set_data(ref.columns)
    return stata.ok("fit", **variables(ref), options=options_of(ref, extra, trees=True))


def fit_cv(stata, ref, extra):
    return stata.ok("fit_cv", **variables(ref), options=options_of(ref, f"{GRID[ref.kind]} {extra}"))


@pytest.fixture
def expected(ref):
    return values_file(FOLDER / f"{ref.kind}.txt")


def check_cv(stata, name, expected):
    """e(cv_stats), e(cv_trials), the folds and the predictions of the chosen model at the first 9 rows; returns the names that were compared"""
    compared = {f"{name}.folds", f"{name}.prediction"}
    assert same(stata.column("fold"), expected[f"{name}.folds"])
    for macro, prefix in (("m_cv_stats", ""), ("m_cv_trials", "trial_")):
        if macro == "m_cv_trials" and stata.state.locals["bm_has_cv_trials"] != "1":
            continue
        values, _, cols = stata.matrix(macro)
        for j, column in enumerate(cols):
            key = f"{name}.{prefix}{column}"
            if key in expected:
                assert same(column_of(values, j), expected[key]), key
                compared.add(key)
    return compared


@pytest.mark.parametrize("name", ["cv", "cv_more", "random", "halving", "bayesopt", "cv_flags", "flags_random"])
def test_fit_cv_is_rs(stata, ref, expected, name):
    stata.set_data(ref.columns)
    extra = "" if name == "cv" else f"search({name}) search_budget(6)"
    if name == "cv_more":
        extra = f"{MORE} cv_chain_share(0.5)" + (" loss_function(log)" if ref.classification else "")
    if "flags" in name:
        extra = "sample_k_cvs(0 1) sparse_cvs(1 0)" + (" search(random) search_budget(2)" if name == "flags_random" else "")
    result = fit_cv(stata, ref, extra + " genfolds(fold)")
    compared = check_cv(stata, name, expected)
    assert result.shown.startswith("Cross-validation: ") and result.macros["has_cv_trials"] == ("1" if name in ("random", "halving", "bayesopt", "flags_random") else "0")
    stata.ok("predict", newvars="p", model="bartmachine", options="", clevel="95")
    assert stata.column("p")[:9] == expected[f"{name}.prediction"]
    assert compared == {key for key in expected if key.startswith(name + ".")}
    if name == "cv_flags":  # the options that ref.options has already are left out, as an option cannot be given twice
        chosen = result.macros["best_options"].split()
        assert {"sample_k", "nosample_k"} & set(chosen) and {"sparse", "nosparse"} & set(chosen)
        others = " ".join(word for word in options_of(ref).split() if word.removeprefix("no") not in ("sample_k", "sparse"))
        stata.ok("fit", **variables(ref), options=f"{others} {' '.join(chosen)} name(again)")
        assert host.model("again").to_bytes() == host.model("bartmachine").to_bytes()
    if name == "cv":  # a model like any other, which later commands fit again with the chosen setting
        stata.ok("fit", **variables(ref), options=options_of(ref, f"{result.macros['best_options']} name(again)"))
        assert host.model("again").to_bytes() == host.model("bartmachine").to_bytes()
        assert float(result.macros["best_loss"]) == expected["cv.oos_error"][0] and int(result.macros["num_settings"]) == len(expected["cv.k"])
        stata.ok("importance", model="bartmachine", options=f"num_replicates(2) threads({THREADS}) nolog")


NOISE_CASES = {"cv_density": "loss_function(log_density)", "density_bayesopt": "loss_function(log_density) search(bayesopt) search_budget(6)", "cv_hetero": NOISE,
               "hetero_random": f"{NOISE} search(random) search_budget(2) loss_function(rmse)", "cv_all_hetero": "heteroskedastic num_variance_trees(5)",
               "cv_hetero_prior": f"{NOISE} variance_prior_sd(0.5)"}


@pytest.mark.parametrize("name", NOISE_CASES)
def test_the_noise_in_fit_cv_is_rs(stata, ref, expected, name, tmp_path):
    if ref.classification:
        return
    stata.set_data(ref.columns)
    result = fit_cv(stata, ref, NOISE_CASES[name] + " genfolds(fold)")
    compared = check_cv(stata, name, expected)
    heteroskedastic = name == "cv_all_hetero" or expected.get(f"{name}.heteroskedastic", [0])[0] == 1
    assert (result.macros["method"] == "heteroskedastic") == heteroskedastic
    assert result.macros["best_options"].endswith(" heteroskedastic num_variance_trees(5)" + (" variance_prior_sd(0.5)" if name == "cv_hetero_prior" else "")) == heteroskedastic
    stata.ok("predict", newvars="p", model="bartmachine", options="", clevel="95")
    assert stata.column("p")[:9] == expected[f"{name}.prediction"]
    assert compared == {key for key in expected if key.startswith(name + ".")}
    if name == "cv_all_hetero":  # which bart_machine fits again with the chosen setting
        stata.ok("fit", **variables(ref), options=options_of(ref, f"{result.macros['best_options']} name(again)"))
        for model in ("bartmachine", "again"):
            stata.ok("save", model=model, file=str(tmp_path / f"{model}.bart"), options="")
        assert (tmp_path / "again.bart").read_bytes() == (tmp_path / "bartmachine.bart").read_bytes()


def test_refusals_of_fit_cv(stata, ref):
    stata.set_data(ref.columns)
    for bad, message in (("num_trees(5)", "num_trees_cvs()"), ("k(2)", "k_cvs()"), ("q(0.9)", "nu_q_cvs()"), ("search(genetic)", "search() must be"), ("loss_function(l2)", "loss_function() must be"),
                         ("search_budget(3)", "search_budget"), ("k_folds(1)", "num_folds"), ("array(2)", "array() not allowed"), ("nu_q_cvs(3)", "pairs"),
                         ("folds_vec(x1)", "must hold the fold"), ("genfolds(1a)", "invalid name"),
                         ("heteroskedastic heteroskedastic_cvs(0 1)", "not both"), ("num_variance_trees(5)", "needs option heteroskedastic"),
                         ("variance_prior_sd(0.5)", "needs option heteroskedastic")):
        result = stata.call("fit_cv", **variables(ref), options=options_of(ref, bad))
        assert result.rc == 198 and message in result.error, (bad, result.error)
    if ref.classification:
        result = stata.call("fit_cv", **variables(ref), options=options_of(ref, "nu_q_cvs(3 0.9)"))
        assert result.rc == 198 and "regression only" in result.error
        for bad, message in (("loss_function(rmse)", "for a regression"), ("loss_function(log_density)", "for a regression"), ("heteroskedastic", "for regression"),
                             ("heteroskedastic_cvs(0 1)", "for regression")):
            result = stata.call("fit_cv", **variables(ref), options=options_of(ref, bad))
            assert result.rc == 198 and message in result.error, (bad, result.error)
    assert host.model_names() == set()
    # the Break key
    stata.state.polls, stata.state.break_at_poll = 0, 3
    result = stata.call("fit_cv", **variables(ref), options=options_of(ref, GRID[ref.kind] + " num_samples(100000)").replace("num_samples(100) ", ""))
    stata.state.break_at_poll = 0
    assert result.rc == 1 and host.model_names() == set()


def test_cv_is_rs(stata, ref, expected):
    fit(stata, ref)
    for name, chains in (("k_fold", ""), ("k_fold_one_chain", "num_chains(0)" if ref.classification else "num_chains(1)")):
        for threads in (1, 3) if not chains else (2,):  # with num_chains(0) a classification has a chain per thread
            stata.set_data(ref.columns)
            result = stata.ok("cv", model="bartmachine", options=f"k_folds(5) generate(oof) genfolds(fold) {chains} threads({threads}) nolog")
            compared = {f"{name}.y_hat", f"{name}.folds"}
            assert same(stata.column("oof1"), expected[f"{name}.y_hat"]) and same(stata.column("fold"), expected[f"{name}.folds"])
            values, _, cols = stata.matrix("m_errors")
            for j, column in enumerate(cols):
                assert same([values[0][j]], expected[f"{name}.{column}"])
                compared.add(f"{name}.{column}")
            assert (result.macros["has_confusion"] == "1") == ref.classification and result.macros["best"] == "1"
            if ref.classification:
                values, rows, cols = stata.matrix("m_confusion")
                assert same(by_columns(values), expected[f"{name}.confusion_matrix"])
                assert rows == ["p1_actual_1", "p1_actual_0", "p1_error"] and cols == ["predicted_1", "predicted_0", "error"]
                compared.add(f"{name}.confusion_matrix")
            loss = "brier" if ref.classification else "rmse"
            assert result.macros["loss"] == loss and float(result.macros["best_loss"]) == expected[f"{name}.{'brier_score' if ref.classification else 'rmse'}"][0]
            assert compared == {key for key in expected if key.startswith(name + ".")}


def test_log_densities_in_cv_are_rs(stata, ref, expected):
    fit(stata, ref)
    common = f"k_folds(5) threads({THREADS}) nolog"
    if ref.classification:
        for bad, message in (("loss_function(log_density)", "for a regression"), ("heteroskedastic", "for regressions")):
            result = stata.call("cv", model="bartmachine", options=f"{bad} {common}")
            assert result.rc == 198 and message in result.error
        return
    fit(stata, ref, "heteroskedastic num_variance_trees(5) name(varying)")
    fit(stata, ref, "heteroskedastic num_variance_trees(5) variance_prior_sd(0.5) name(prior)")
    for name, model, more in (("k_fold_density", "bartmachine", ""), ("k_fold_hetero", "bartmachine", "heteroskedastic num_variance_trees(5)"), ("k_fold_hetero", "varying", ""),
                              ("k_fold_hetero_prior", "varying", "variance_prior_sd(0.5)"), ("k_fold_hetero_prior", "prior", "")):
        stata.set_data(ref.columns)
        result = stata.ok("cv", model=model, options=f"loss_function(log_density) generate(oof) genfolds(fold) pointwise_log_density(ld) {more} {common}")
        values, _, cols = stata.matrix("m_errors")
        found = {f"{name}.{column}": [value] for column, value in zip(cols, values[0])}
        found |= {f"{name}.y_hat": stata.column("oof1"), f"{name}.folds": stata.column("fold"), f"{name}.pointwise_log_density": stata.column("ld1")}
        assert set(found) == {key for key in expected if key.startswith(name + ".")}
        assert all(same(value, expected[key]) for key, value in found.items())
        assert result.macros["loss"] == "log_density" and float(result.macros["best_loss"]) == -expected[f"{name}.log_density"][0]
    for bad, message in (("num_variance_trees(5)", "needs option heteroskedastic"), ("pointwise_log_density(ld)", "needs loss_function(log_density)")):
        result = stata.call("cv", model="bartmachine", options=f"{bad} {common}")
        assert result.rc == 198 and message in result.error


def test_select_is_rs(stata, ref, expected):
    fit(stata, ref)
    stata.ok("select", model="bartmachine", options="num_replicates(2) num_permutations(39) num_trees(10) num_chains(5) threads(2) nolog")  # with R's chains all the same
    values, rows, cols = stata.matrix("m_select")
    assert cols == ["proportion", "local_cutoff", "global_max_cutoff", "global_se_cutoff", "local", "global_max", "global_se"]
    column = by_columns(values)
    p = len(rows)
    for j, name in enumerate(("inclusion", "local_cutoffs", "global_max_cutoff", "global_se_cutoffs")):
        assert column[j * p:(j + 1) * p] == (expected["select." + name] * p if name == "global_max_cutoff" else expected["select." + name])
    assert column[4 * p:] == expected["select.chosen"]


def test_select_cv_is_rs(stata, ref, expected):
    fit(stata, ref)
    result = stata.ok("select_cv", model="bartmachine",
                      options=f"k_folds(3) num_replicates(2) num_permutations(39) num_trees(10) num_trees_final(10) genfolds(fold) threads(2) nolog")  # a chain per thread
    values, rows, cols = stata.matrix("m_errors")
    assert rows == ["fold1", "fold2", "fold3"] and cols == RULES
    assert same(by_columns(values), expected["selection.error_by_method"])
    assert [RULES.index(result.macros["best_method"])] == expected["selection.best_method"]
    features = result.macros["features"].split()
    assert [features.index(f) for f in result.macros["important_vars"].split()] == expected["selection.important_vars_cv"]
    values, _, cols = stata.matrix("m_select")
    assert cols == ["proportion", *RULES]
    chosen = [f for f, row in zip(features, values) if row[1 + RULES.index(result.macros["best_method"])] == 1]
    assert sorted(chosen) == sorted(result.macros["important_vars"].split()) and set(stata.column("fold")) == {1, 2, 3}


def test_counts_probabilities_and_weights_are_rs(stata, ref, expected, tmp_path):
    fit(stata, ref)
    for name, option in (("tree_shares", "type(trees)"), ("split_shares", "")):
        stata.ok("var_props", model="bartmachine", options=f"{option} splitprobs")
        values, _, cols = stata.matrix("m_importance")
        assert cols == ["proportion", "split_prob"]
        assert same(column_of(values, 0), expected[name]) and same(column_of(values, 1), expected["split_probs"])

    def written(command, options, first_column):
        stata.ok(command, model="bartmachine", file=str(tmp_path / "draws.csv"), options=options + " replace")
        with open(tmp_path / "draws.csv", newline="") as f:
            header, *rows = csv.reader(f)
        assert header[0] == first_column
        return header[1:], [[float(v) for v in row] for row in rows]

    _, rows = written("var_counts", "type(trees)", "draw")
    assert by_columns([row[1:] for row in rows]) == expected["tree_counts"] and rows[0][0] == 1
    header, rows = written("draws", "concentrations", "iteration")
    assert by_columns([row[1:] for row in rows]) == expected["split_concentrations"] and header == ["chain1", "chain2"] and rows[0][0] == 0
    # refusals: without the sparse prior, or loaded
    path = tmp_path / "model.bart"
    stata.ok("save", model="bartmachine", file=str(path), options="")
    stata.ok("use", file=str(path), options="name(loaded)")
    stata.ok("fit", **variables(ref), options=options_of(ref, "nosparse name(uniform)", trees=True))
    for model in ("loaded", "uniform"):
        result = stata.call("var_props", model=model, options="splitprobs")
        assert result.rc == 198 and "no split probabilities" in result.error
        assert stata.call("draws", model=model, file=str(tmp_path / "none"), options="concentrations").rc == 198
    for bad in ("", "type(trees)", "sigsq", "concentrations effects"):
        assert stata.call("draws", model="bartmachine", file=str(tmp_path / "none"), options=bad).rc == 198
    # R's regression_kludge
    n = len(ref.columns["y"])
    stata.set_data({**ref.columns, "es": [1.0] * n}, touse=[1.0] * 9 + [0.0] * (n - 9))
    result = stata.call("weights", model="bartmachine", esample="es", options="regression_kludge")
    if ref.classification:
        assert result.rc == 198 and "regression" in result.error
        return
    assert result.rc == 0, result.error
    got, want = by_columns(stata.matrix("m_weights")[0]), expected["scaled_weights"]
    assert len(got) == len(want) and all(abs(a - b) <= 1e-10 * abs(b) for a, b in zip(got, want))


# ---- the leaves and the model matrix


def test_leaves_are_rs(stata, ref):
    fit(stata, ref)
    n = len(ref.columns["y"])
    X = {name: ref.columns[name] for name in ("x1", "x2", "group")}
    leaves = host.model("bartmachine").leaves(X)
    trees = leaves.shape[2]
    nodes = values_file(REFERENCE / "nodes" / f"{ref.kind}.txt")
    S = leaves.shape[1]
    first_two = nodes["same_leaf_samples_1_2"]  # R's array: 9 rows x 2 samples x trees x training rows
    for sample in (1, 2, S):
        stata.set_data({**ref.columns, "es": [1.0] * n}, touse=[1.0] * 9 + [0.0] * (n - 9))
        result = stata.ok("leaves", model="bartmachine", esample="es", options=f"sample({sample}) same generate(leaf)")
        values, rows, cols = stata.matrix("m_leaves")
        assert values == leaves[:9, sample - 1, :].tolist() and len(rows) == 9 and cols[0] == "tree1" and len(cols) == trees
        assert stata.column("leaf2")[:9] == leaves[:9, sample - 1, 1].tolist() and stata.column("leaf2")[9] is None
        assert (result.macros["sample"], result.macros["num_rows"], result.macros["num_trees"]) == (str(sample), "9", str(trees))
        shared = stata.matrix("m_same")[0]
        # R's counts of the training rows in the same leaf, summed over the trees: 9 rows x samples x trees
        assert [sum(row) for row in shared] == [sum(nodes["same_leaf_counts"][i + 9 * (sample - 1 + S * m)] for m in range(trees)) for i in range(9)]
        if sample <= 2:
            for tree in (1, trees):
                stata.ok("leaves", model="bartmachine", esample="es", options=f"sample({sample}) same tree({tree})")
                want = [[first_two[i + 9 * (sample - 1 + 2 * (tree - 1 + trees * j))] for j in range(n)] for i in range(9)]
                assert stata.matrix("m_same")[0] == want
    for bad in ("sample(0)", f"sample({S + 1})", "tree(1)", "same tree(0)", f"same tree({trees + 1})"):
        assert stata.call("leaves", model="bartmachine", esample="es", options=bad).rc == 198, bad
    assert stata.call("leaves", model="bartmachine", esample="", options="same").rc == 198


def test_dummify_is_rs(stata, ref):
    stata.set_data(ref.columns)
    nodes = values_file(REFERENCE / "nodes" / f"{ref.kind}.txt")
    result = stata.ok("dummify", indepvars="x1 x2 group", factorvars="group", options="generate(d)")
    features = ["x1", "x2", "group_blue", "group_green", "group_red"]
    assert result.macros["features"].split() == features and result.macros["created"] == "d1 d2 d3 d4 d5" and result.macros["num_features"] == "5"
    assert re.findall(r'"([^"]*)"', result.macros["labels"]) == features
    assert same([v for j in range(1, 6) for v in stata.column(f"d{j}")], nodes["model_matrix"])
    if ref.classification:
        result = stata.ok("dummify", indepvars="x1 x2 group", factorvars="group", options="generate(m) use_missing_data missing_indicators")
        assert "M_x1" in result.macros["features"].split()
    assert stata.call("dummify", indepvars="x1", factorvars="", options="").rc == 198
    assert stata.call("dummify", indepvars="x1", factorvars="", options="generate(d)").rc == 110


# ---- messages and warnings


def test_messages_of_a_fit_are_rs(stata, ref):
    assert fit(stata, ref).shown == ""
    assert lines(fit(stata, ref, "verbose").shown) == TEXTS[f"{ref.kind}.fit"]
    more = "num_trees(7) dispersed_starts thin(2) num_cuts(20) verbose" + ("" if ref.classification else " sig_sq_est(2)")
    result = stata.ok("fit", **variables(ref), options=options_of(ref, more))
    assert lines(result.shown) == TEXTS[f"{ref.kind}.fit_all"]
    if ref.classification:
        stata.set_data(ref.columns, labels={"y": {0: "well", 1: "sick"}})
        result = stata.ok("fit", **variables(ref), options=options_of(ref, "verbose", trees=True))
        assert '"sick" is considered the target level' in result.shown
        return
    result = stata.ok("fit", **variables(ref), integer="1", options=options_of(ref, "verbose", trees=True))
    assert "The response y is integer" in result.shown
    stata.set_data({name: values[:4] for name, values in ref.columns.items()})
    result = stata.ok("fit", **variables(ref), options="num_trees(5) num_burn_in(5) num_samples(10) num_chains(1) seed(1) nolog verbose")
    assert lines(result.shown) == TEXTS["few_rows.fit"]


def test_messages_of_fit_cv_are_rs(stata, ref):
    stata.set_data(ref.columns)
    flags = "sample_k_cvs(0 1) sparse_cvs(1 0)"
    for name, extra in (("cv", ""), ("cv_random", f"{MORE} search(random) search_budget(3)"), ("cv_flags", flags),
                        ("flags_random", f"{flags} num_cuts_cvs(0 20) search(random)"), ("cv_hetero", NOISE),
                        ("hetero_random", f"{NOISE} num_cuts_cvs(0 20) search(random) loss_function(rmse)")):
        if ref.classification and "hetero" in name:
            continue
        assert "bartMachine CV" not in fit_cv(stata, ref, extra).shown
        shown = lines(fit_cv(stata, ref, extra + " verbose").shown)
        said = [line for line in shown if not line.startswith("Cross-validation: ")]  # the package's own line
        want = TEXTS[f"{ref.kind}.{name}"]
        assert said[: len(want)] == want and len(said) == len(shown) - 1
        assert said[len(want)].startswith("bartMachine initializing with") and said[-1].startswith("Now building bartMachine for")


def test_the_warning_about_new_levels(stata, ref):
    fit(stata, ref)
    rows = {name: values[:3] for name, values in ref.columns.items()}
    stata.set_data({**rows, "group": ["violet", "blue", "red"]})
    kinds = {"mean": "a", "credible": "b c", "draws": "d", "prediction": "e f"}
    for kind, names in kinds.items():
        if kind == "prediction" and ref.classification:
            continue
        result = stata.ok("predict", newvars=names, model="bartmachine", options=f"{kind} verbose", clevel="95")
        assert "    group_violet" in lines(result.shown), kind  # predict takes only the model's variables, so not R's "extra"
        assert result.shown.startswith(TEXTS[f"{ref.kind}.new_data"][0]) and TEXTS[f"{ref.kind}.new_data"][-1] in result.shown
    assert stata.ok("predict", newvars="g", model="bartmachine", options="", clevel="95").shown == ""
    stata.set_data(rows)
    assert stata.ok("predict", newvars="h", model="bartmachine", options="verbose", clevel="95").shown == ""


def test_the_warning_of_too_few_permutations_is_rs(regression):
    small = f"num_trees(5) num_replicates(2) num_burn_in(10) num_samples(20) threads({THREADS}) nolog"
    for command, more in (("select", ""), ("select_cv", "k_folds(2) num_trees_final(5)")):
        for name, text in TEXTS.items():
            if name.startswith("permutations."):
                permutations, alpha = name.split(".", 1)[1].split("_")
                options = f"num_permutations({permutations}) alpha({alpha}) {small} {more}"
                # (var_selection_by_permute then refuses a level of 0)
                result = regression.call(command, model="bartmachine", options=options + " verbose")
                assert lines(result.shown)[: len(text)] == text and (result.rc == 0 or float(alpha) == 0)
                assert text[0] not in regression.call(command, model="bartmachine", options=options).shown


def test_verbose_of_a_wrapper_model(stata):
    data = small_data()
    data["y"] = [0.0 if i % 4 == 0 else abs(v) + 1 for i, v in enumerate(data["y"])]
    stata.set_data(data)
    assert stata.ok("hurdle", depvar="y", indepvars="a b g", factorvars="g", options=SMALL + " verbose").shown == ""  # as R
    stata.set_data({**{name: values[:2] for name, values in data.items()}, "g": ["u", "z"]})
    result = stata.ok("predict", newvars="p", model="bartmachine", options="verbose", clevel="95")
    assert "    g_z" in lines(result.shown)


# ---- three or more classes


def multiclass_options(method, trees="num_trees(10)"):
    columns, labels, codes = multiclass_data()
    note = multiclass_notes().get(method, "")
    name, _, value = note.partition(" ")
    names = [v.strip() for v in value.split(",")]
    extra = "" if not note else f"class_order({' '.join(str(codes[v]) for v in names)})" if name == "class_order" else f"reference_class({codes[names[0]]})"
    return columns, labels, f"classification multiclass_method({method}) {extra} {trees} num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog threads({THREADS})"


@pytest.mark.parametrize("method", ["sequential", "probit_independent", "probit"])
def test_multiclass_convergence_is_rs(stata, method, tmp_path):
    expected = values_file(FOLDER / "multiclass.txt")
    columns, labels, options = multiclass_options(method)
    stata.set_data(columns, labels=labels)
    stata.ok("fit", depvar="y", indepvars="x1 x2 g", factorvars="g", options=options)
    result = stata.ok("convergence", model="bartmachine", options=f"num_rows(4) threads({THREADS})")
    assert lines(result.shown) == TEXTS[f"multiclass.convergence_{method}"]
    values, rows, cols = stata.matrix("m_diagnostics")
    prefix = f"convergence_{method}."
    for key in (key for key in expected if key.startswith(prefix) and not key.endswith("max_rhat")):
        assert same(column_of(values, cols.index(key.removeprefix(prefix))), expected[key]), key
    assert float(result.macros["max_rhat"]) == expected[prefix + "max_rhat"][0]
    assert cols[-1] == "class" and {row[-1] for row in values} <= {1, 2, 3} and rows[0].startswith("num_leaves_") and rows[-1].startswith("row90_")
    stata.ok("save", model="bartmachine", file=str(tmp_path / "m.bart"), options="")
    stata.ok("use", file=str(tmp_path / "m.bart"), options="name(loaded)")
    result = stata.call("convergence", model="loaded", options="num_rows(4)")
    assert result.rc == 198 and "no record" in result.error


def test_multiclass_fit_cv_is_rs(stata):
    expected = {name: values for name, values in values_file(FOLDER / "multiclass.txt").items() if name.startswith("cv.")}
    columns, labels, options = multiclass_options("probit_independent", trees="")
    for threads in (1, 3):
        stata.set_data(columns, labels=labels)
        result = stata.ok("fit_cv", depvar="y", indepvars="x1 x2 g", factorvars="g",
                          options=options.replace(f"threads({THREADS})", f"threads({threads})") + " num_trees_cvs(5 10) k_cvs(1 2) k_folds(3) genfolds(fold) verbose")
        compared = check_cv(stata, "cv", expected)
        assert compared == set(expected)
        said = [line for line in lines(result.shown) if not line.startswith("Cross-validation: ")]
        assert said == TEXTS["multiclass.cv"] + TEXTS["multiclass.fit"]
        stata.ok("predict", newvars="p1 p2 p3", model="bartmachine", options="pr", clevel="95")
        assert [v for j in (1, 2, 3) for v in stata.column(f"p{j}")[:9]] == expected["cv.prediction"]
    result = stata.call("fit_cv", depvar="y", indepvars="x1 x2 g", factorvars="g", options=options + " search(random)")
    assert result.rc == 198 and "grid" in result.error


# ---- the trees drawn to files


def png_size(path):
    """The width and the height of a PNG file, which must decode"""
    data = path.read_bytes()
    assert data[:8] == b"\x89PNG\r\n\x1a\n" and data[37:41] == b"PLTE" and data[817:821] == b"IDAT"
    width, height, size = (int.from_bytes(data[at:at + 4], "big") for at in (16, 20, 813))
    assert len(zlib.decompress(data[821:821 + size])) == height * (width + 1)
    return width, height


def test_print_tree_illustrations(stata, tmp_path, monkeypatch):
    ref = reference("regression")
    sizes = [tuple(int(v) for v in line.split("\t")[3:]) for line in (REFERENCE / "illustrations" / "layouts.txt").read_text().splitlines()
             if line.startswith("size\tsmall\t")]
    assert len(sizes) == 4
    monkeypatch.chdir(tmp_path)
    names = [f"BART_sample_{g:05d}.png" for g in range(1, 5)]

    def written():
        out = sorted(p.name for p in tmp_path.iterdir())
        found = {name: png_size(tmp_path / name) for name in out}
        for name in out:
            (tmp_path / name).unlink()
        return found

    stata.set_data(ref.columns)
    options = "num_trees(3) num_burn_in(50) num_samples(4) num_chains(1) seed(5) nolog"
    stata.ok("fit", **variables(ref), options=options)
    assert written() == {}
    result = stata.ok("fit", **variables(ref), options=options + " print_tree_illustrations verbose")
    assert result.shown.endswith("printing the illustrations of the trees of 4 posterior samples, which is slow...\n")
    assert written() == dict(zip(names, sizes))
    few = " num_burn_in(5) num_samples(2) num_chains(1) seed(1) nolog print_tree_illustrations"
    stata.ok("fit", **variables(ref), options="num_trees(2) heteroskedastic" + few)
    assert list(written()) == names[:2]
    stata.ok("fit_cv", **variables(ref), options="num_trees_cvs(2) k_cvs(2) k_folds(2)" + few)
    assert list(written()) == names[:2]
    # with response_transform(log), by the fit and by the cross-validation: once
    stata.set_data({**ref.columns, "y": [v - min(ref.columns["y"]) + 1 for v in ref.columns["y"]]})
    stata.ok("fit", **variables(ref), options=options + " response_transform(log) print_tree_illustrations")
    of_log = [tuple(int(v) for v in line.split("\t")[3:]) for line in (REFERENCE / "illustrations" / "layouts.txt").read_text().splitlines()
              if line.startswith("size\tsmall_log\t")]
    assert written() == dict(zip(names, of_log, strict=True))
    result = stata.ok("fit_cv", **variables(ref), options="num_trees_cvs(2) k_cvs(2) k_folds(2) response_transform(log) verbose" + few)
    assert result.shown.count("printing the illustrations of the trees of 2 posterior samples") == 1
    assert list(written()) == names[:2]
    stata.set_data({**ref.columns, "y": [0.0 if v < 5 else 1.0 if v < 9 else 2.0 for v in ref.columns["y"]]})
    stata.ok("fit", **variables(ref), options="num_trees(2) ordinal" + few)
    assert list(written()) == names[:2]
    stata.ok("fit_cv", **variables(ref), options="num_trees_cvs(2) k_cvs(2) k_folds(2) ordinal" + few)
    assert list(written()) == names[:2]
    for command in ("fit", "fit_cv"):
        refused = stata.call(command, **variables(ref), options="classification" + few)
        assert refused.rc == 198 and "print_tree_illustrations" in refused.error
    assert written() == {}
