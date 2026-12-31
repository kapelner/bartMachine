"""Messages, cross-validation, the search for hyperparameters, tree counts, split probabilities, the scaled projection weights and the diagnostics of
multiclass models, against what R gives (bindings/reference/studies, make_studies_reference.R): numbers with ==, but the scaled weights to 1e-10, and
texts line for line"""
import math
import pickle
import warnings
from types import SimpleNamespace

import numpy as np
import pytest

import bartmachine
import test_multiclass
from conftest import REFERENCE, SMALL, THREADS, reference
from test_diagnostics import first, same, values_file

FOLDER = REFERENCE / "studies"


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


class Expected:
    """The results of a file, which notes those that were compared"""

    def __init__(self, kind):
        self.values, self.compared = values_file(FOLDER / f"{kind}.txt"), set()

    def names(self, prefix):
        return [name for name in self.values if name.startswith(prefix)]

    def check(self, name, actual):
        self.compared.add(name)
        assert same(actual, self.values[name]), name


@pytest.fixture(scope="module", params=["regression", "classification"])
def case(request):
    ref = reference(request.param)
    options = {**ref.options, "num_threads": THREADS}
    options.pop("num_trees")
    grid = {"num_trees_cvs": [5, 10], "k_cvs": [2, 3], "k_folds": 3}
    if not ref.classification:
        grid["nu_q_cvs"] = [(3, 0.9), (10, 0.75)]
    expected = Expected(ref.kind)
    yield SimpleNamespace(kind=ref.kind, X=ref.X, y=ref.y, classification=ref.classification, options=options, grid=grid, expected=expected)
    if not request.session.testsfailed and not request.config.option.keyword:
        assert set(expected.values) == expected.compared


MORE = {"alpha_cvs": [0.95, 0.5], "num_cuts_cvs": [None, 20]}
FLAGS = {"sample_k_cvs": [False, True], "sparse_cvs": [True, False]}


@pytest.fixture(scope="module")
def model(case):
    return bartmachine.bart_machine(case.X, case.y, classification=case.classification, num_trees=10, **case.options)


# ---- cross-validation


def test_cross_validate_is_rs(case):
    for name, chains in (("k_fold", 2), ("k_fold_one_chain", None)):
        for threads in (1, 3) if chains else (2,):  # without num_chains a classification has one chain per thread
            options = {**case.options, "num_chains": chains, "num_threads": threads, "num_trees": 10}
            cv = bartmachine.k_fold_cv(case.X, case.y, k_folds=5, classification=case.classification, **options)
            case.expected.check(f"{name}.y_hat", cv.predictions)
            case.expected.check(f"{name}.folds", cv.folds + 1)
            for error, values in cv.errors.items():
                case.expected.check(f"{name}.{error}", values)
            if case.classification:
                case.expected.check(f"{name}.confusion_matrix", cv.confusion_matrix[0])
                assert cv.confusion_labels == (1.0, 0.0) and cv.confusion_matrix.shape == (1, 3, 3)
            else:
                assert cv.confusion_matrix is None and cv.confusion_labels is None
            assert cv.best == 0 and same(cv.oos_error, cv.errors["brier_score" if case.classification else "rmse"].tolist())


def test_the_best_point_of_cross_validate(data):
    X, y = data
    folds = np.arange(80) % 4
    cv = bartmachine.k_fold_cv(X, y, {"k": [1, 5], "num_trees": [1, 10]}, k_folds=4, folds_vec=folds, **SMALL)
    assert np.array_equal(cv.folds, folds) and cv.best == np.argmin(cv.errors["rmse"]) and same(cv.oos_error, cv.errors["rmse"].tolist())
    labels = np.where(y > 2, "yes", "no")
    for loss, name in (("brier", "brier_score"), ("log", "log_loss"), ("misclassification", "misclassification_error")):
        cv = bartmachine.k_fold_cv(X, labels, {"k": [1, 5]}, k_folds=4, folds_vec=folds, loss_function=loss, prob_rule_class=0.4, **SMALL)
        assert cv.best == np.argmin(cv.oos_error)
        assert np.allclose(cv.oos_error, cv.errors[name], atol=0.0005 if loss == "misclassification" else 0)  # that error is rounded, as in R
    assert cv.confusion_labels == ("yes", "no") and cv.confusion_matrix.shape == (2, 3, 3)
    counts = bartmachine.classification_errors(labels == "yes", cv.predictions[:, 1], 0.4)["counts"]
    assert np.array_equal(cv.confusion_matrix[1][:2, :2], counts)
    with pytest.raises(ValueError, match="loss must be one of"):
        bartmachine.k_fold_cv(X, labels, loss_function="Brier", **SMALL)
    with pytest.raises(ValueError, match="prob_rule"):
        bartmachine.k_fold_cv(X, labels, prob_rule_class=2, **SMALL)


CASES = {"cv": {}, "cv_more": {**MORE, "cv_chain_share": 0.5}, "random": {"search": "random", "search_budget": 6},
         "halving": {"search": "halving", "search_budget": 6}, "bayesopt": {"search": "bayesopt", "search_budget": 6},
         "cv_flags": FLAGS, "flags_random": {**FLAGS, "search": "random", "search_budget": 2}}


def without_flags(options):
    """The options of the reference without sample_k and sparse, which cannot be given together with sample_k_cvs and sparse_cvs"""
    return {name: value for name, value in options.items() if name not in ("sample_k", "sparse")}


def test_a_flag_and_its_values_are_not_given_together(case):
    for name in ("sample_k", "sparse"):
        with pytest.raises(TypeError, match="not both"):
            bartmachine.bart_machine_cv(case.X, case.y, **{name: True, f"{name}_cvs": [True, False]})


@pytest.mark.parametrize("name", CASES)
def test_fit_cv_is_rs(case, name):
    given = dict(CASES[name])
    if name == "cv_more" and case.classification:
        given["loss_function"] = "log"
    shares = []
    options = without_flags(case.options) if "flags" in name else case.options
    fit = bartmachine.bart_machine_cv(case.X, case.y, classification=case.classification, progress=shares.append, **case.grid, **given, **options)
    assert shares and shares == sorted(shares) and 0 <= shares[0] and shares[-1] <= 1
    for key in case.expected.names(name + "."):
        what = key.split(".")[1]
        if what == "folds":
            actual = fit.folds + 1
        elif what == "prediction":
            actual = fit.model.predict(first(case.X, 9))
        elif what.startswith("trial_"):
            actual = fit.cv_trials[what.removeprefix("trial_")]
        else:
            actual = fit.cv_stats[what]
        case.expected.check(key, actual)
    assert (fit.cv_trials is None) == ("search" not in given) and fit.model.num_trees == fit.cv_stats["num_trees"][0]
    if name == "cv":  # a model like any other
        best = {what: fit.cv_stats[what][0] for what in ("k", "nu", "q")}
        again = bartmachine.bart_machine(case.X, case.y, classification=case.classification, num_trees=fit.model.num_trees, **best, **case.options)
        assert again.to_bytes() == fit.model.to_bytes()


NOISE = {"heteroskedastic_cvs": [False, True], "num_variance_trees": 5}
NOISE_CASES = {"cv_density": {"loss_function": "log_density"}, "density_bayesopt": {"loss_function": "log_density", "search": "bayesopt", "search_budget": 6},
               "cv_hetero": NOISE, "hetero_random": {**NOISE, "search": "random", "search_budget": 2, "loss_function": "rmse"},
               "cv_all_hetero": {"heteroskedastic": True, "num_variance_trees": 5}, "cv_hetero_prior": {**NOISE, "variance_prior_sd": 0.5}}


@pytest.mark.parametrize("name", NOISE_CASES)
def test_the_noise_in_cross_validation_is_rs(case, name):
    if case.classification:
        return
    given = NOISE_CASES[name]
    fit = bartmachine.bart_machine_cv(case.X, case.y, **case.grid, **given, **case.options)
    heteroskedastic = name == "cv_all_hetero" or fit.cv_stats.get("heteroskedastic", [0])[0] == 1
    assert isinstance(fit.model, bartmachine.ExtendedModel if heteroskedastic else bartmachine.BartMachine)
    for key in case.expected.names(name + "."):
        what = key.split(".")[1]
        if what == "prediction":
            actual = fit.model.predict(first(case.X, 9))
            actual = actual["mean"] if heteroskedastic else actual
        else:
            actual = fit.folds + 1 if what == "folds" else fit.cv_trials[what.removeprefix("trial_")] if what.startswith("trial_") else fit.cv_stats[what]
        case.expected.check(key, actual)


def test_log_densities_in_k_fold_cv_are_rs(case):
    if case.classification:
        return
    for name, given in (("k_fold_density", {}), ("k_fold_hetero", {"heteroskedastic": True, "num_variance_trees": 5}),
                        ("k_fold_hetero_prior", {"heteroskedastic": True, "num_variance_trees": 5, "variance_prior_sd": 0.5})):
        cv = bartmachine.k_fold_cv(case.X, case.y, k_folds=5, loss_function="log_density", num_trees=10, **given, **case.options)
        case.expected.check(f"{name}.y_hat", cv.predictions)
        case.expected.check(f"{name}.folds", cv.folds + 1)
        case.expected.check(f"{name}.pointwise_log_density", cv.pointwise_log_density)
        assert set(cv.errors) == {"L1_err", "L2_err", "rmse", "PseudoRsq", "log_density"} and same(cv.oos_error, (-cv.errors["log_density"]).tolist())
        for error, values in cv.errors.items():
            case.expected.check(f"{name}.{error}", values)
    assert bartmachine.k_fold_cv(case.X, case.y, num_trees=5, **case.options).pointwise_log_density is None


def test_fit_cv_refusals(case):
    def refused(error, match, **given):
        with pytest.raises(error, match=match):
            bartmachine.bart_machine_cv(case.X, case.y, classification=case.classification, **{**case.options, **given})

    refused(ValueError, "search_budget", search_budget=3)
    refused(ValueError, "folds", k_folds=1)
    refused(ValueError, "search must be one of", search="genetic")
    refused(ValueError, "loss must be one of", loss_function="RMSE")
    refused(ValueError, "for ordinal responses", loss_function="rps")
    refused(TypeError, "not both", heteroskedastic=True, heteroskedastic_cvs=[False, True])
    refused(ValueError, "heteroskedastic_cvs", heteroskedastic_cvs=[True, True])
    refused(ValueError, "k_cvs is empty", k_cvs=[])
    refused(ValueError, "fold must be", folds_vec=[5] * len(case.y))
    refused(TypeError, "num_trees_cvs", num_trees=5)
    refused(TypeError, "nu_q_cvs", q=0.9)
    refused(TypeError, "three or more classes", multiclass_method="probit")
    refused(TypeError, "search_budget has a value", search="random", search_budget="many")
    if case.classification:
        refused(ValueError, "regression only", nu_q_cvs=[(3, 0.9)])
        for loss in ("rmse", "log_density"):
            refused(ValueError, "for regression", loss_function=loss)
            with pytest.raises(ValueError, match="for regression"):
                bartmachine.k_fold_cv(case.X, case.y, loss_function=loss, classification=True, **case.options)
        refused(ValueError, "for regression", heteroskedastic_cvs=[False, True])
        refused(ValueError, "for regression", heteroskedastic=True)
        with pytest.raises(ValueError, match="numeric response"):
            bartmachine.k_fold_cv(case.X, case.y, heteroskedastic=True, classification=True, **case.options)
    refused(bartmachine.Interrupted, "interrupted", progress=lambda share: False, **case.grid)
    calls = []

    def later(share):
        calls.append(share)
        return share < 0.3

    refused(bartmachine.Interrupted, "interrupted", progress=later, **case.grid)
    assert calls[-1] >= 0.3


def test_select_variables_is_rs(case):
    options = {**case.options, "num_trees": 10}
    del options["num_threads"]
    for own in ({}, {"num_chains": 5}):  # R's models have one chain for a regression and one per thread for a classification, whatever the options say
        s = bartmachine.var_selection_by_permute(case.X, case.y, classification=case.classification, num_replicates=2, num_permutations=39, num_trees=10,
                                                 num_threads=2, options={**options, **own})
        case.expected.check("select.inclusion", list(s.inclusion_proportions.values()))
        case.expected.check("select.chosen", [float(f in rule) for rule in (s.local, s.global_max, s.global_se) for f in s.inclusion_proportions])
        case.expected.check("select.local_cutoffs", list(s.local_cutoffs.values()))
        case.expected.check("select.global_max_cutoff", [s.global_max_cutoff])
        case.expected.check("select.global_se_cutoffs", list(s.global_se_cutoffs.values()))


def test_select_variables_cv_is_rs(case):
    options = {**case.options, "num_trees": 10}
    del options["num_threads"]
    s = bartmachine.var_selection_by_permute_cv(case.X, case.y, classification=case.classification, k_folds=3, num_replicates=2, num_permutations=39,
                                        num_trees=10, num_trees_final=10, num_threads=2, options=options)  # a classification has a chain per thread
    rules = ["local", "global_max", "global_se"]
    features = list(s.inclusion_proportions)
    case.expected.check("selection.error_by_method", np.column_stack([s.error_by_method[rule] for rule in rules]))
    case.expected.check("selection.best_method", [rules.index(s.best_method)])
    case.expected.check("selection.important_vars_cv", [features.index(name) for name in s.important_vars_cv])
    assert s.important_vars_cv == sorted(s.selected[s.best_method]) and s.folds.min() == 0 and s.folds.max() == 2


def test_select_variables_cv_finds_x1(data):
    X, y = data
    options = {name: value for name, value in SMALL.items() if name not in ("num_threads", "num_trees")}
    given = dict(num_replicates=2, num_permutations=30, num_trees=10, num_trees_final=10, num_threads=THREADS, options=options)
    s = bartmachine.var_selection_by_permute_cv(X, y, k_folds=3, folds_vec=np.arange(80) % 3, **given)
    assert s.important_vars_cv[0] == "x1" and all("x1" in names for names in s.selected.values()) and np.array_equal(s.folds, np.arange(80) % 3)
    with pytest.raises(bartmachine.Interrupted):
        bartmachine.var_selection_by_permute_cv(X, y, k_folds=3, progress=lambda share: False, **given)
    with pytest.raises(ValueError):
        bartmachine.var_selection_by_permute_cv(X, y, k_folds=1, **given)


# ---- what is in a model


def test_tree_counts_and_the_sparse_prior_are_rs(case, model):
    case.expected.check("tree_counts", model.get_var_counts_over_chain(type="trees"))
    for name, trees in (("tree_shares", "trees"), ("split_shares", "splits")):
        shares = model.get_var_props_over_chain(trees)
        assert list(shares) == model.features
        case.expected.check(name, list(shares.values()))
    assert np.all(model.get_var_counts_over_chain() >= model.get_var_counts_over_chain("trees"))
    for call in (model.get_var_counts_over_chain, model.get_var_props_over_chain):
        with pytest.raises(ValueError, match="type"):
            call("nodes")
    probabilities = model.split_probabilities()
    assert list(probabilities) == model.features
    case.expected.check("split_probs", list(probabilities.values()))
    concentrations = model.split_concentrations()
    assert concentrations.shape == (model.num_iterations + 1, 2)
    case.expected.check("split_concentrations", concentrations)
    loaded = bartmachine.from_bytes(model.to_bytes())
    assert loaded.get_var_props_over_chain("trees") == model.get_var_props_over_chain("trees")
    uniform = bartmachine.bart_machine(case.X, case.y, classification=case.classification, num_trees=5, **{**case.options, "sparse": False})
    for other in (loaded, uniform):
        with pytest.raises(ValueError, match="no split probabilities"):
            other.split_probabilities()
        with pytest.raises(ValueError, match="no split probabilities"):
            other.split_concentrations()


def test_scaled_projection_weights_are_rs(case, model):
    new = first(case.X, 9)
    if case.classification:
        with pytest.raises(ValueError, match="regression"):
            model.get_projection_weights(case.X, new, regression_kludge=True, y_train=case.y)
        return
    weights = model.get_projection_weights(case.X, new, regression_kludge=True, y_train=case.y)
    expected = np.array(case.expected.values["scaled_weights"]).reshape(weights.shape, order="F")
    case.expected.compared.add("scaled_weights")
    assert np.all(np.abs(weights - expected) <= 1e-10 * np.abs(expected))
    with pytest.raises(ValueError, match="needs y_train"):
        model.get_projection_weights(case.X, new, regression_kludge=True)
    with pytest.raises(ValueError, match="element per row"):
        model.get_projection_weights(case.X, new, regression_kludge=True, y_train=case.y[:-1])


# ---- messages and warnings


def test_messages_of_a_fit_are_rs(case, capsys):
    options = {**case.options, "classification": case.classification}
    quiet = bartmachine.bart_machine(case.X, case.y, num_trees=10, **options)
    assert capsys.readouterr().out == ""
    loud = bartmachine.bart_machine(case.X, case.y, num_trees=10, verbose=True, **options)
    said = capsys.readouterr()
    # the reference's response is 1 and 0, whose level coded 1 is "1"
    assert lines(said.out) == TEXTS[f"{case.kind}.fit"] and said.err == "" and quiet.to_bytes() == loud.to_bytes()
    more = {"sig_sq_est": 2.0} if not case.classification else {}
    bartmachine.bart_machine(case.X, case.y, num_trees=7, dispersed_starts=True, thin=2, num_cuts=20, verbose=True, **more, **options)
    assert lines(capsys.readouterr().out) == TEXTS[f"{case.kind}.fit_all"]
    if case.classification:
        labels = np.where(case.y == 1, "sick", "well")
        bartmachine.bart_machine(case.X, labels, positive_class="sick", num_trees=5, verbose=True, **case.options)
        assert '"sick" is considered the target level' in capsys.readouterr().out
        return
    few = {name: values[:4] for name, values in case.X.items()}
    small = dict(num_trees=5, num_burn_in=5, num_samples=10, num_chains=1, seed=1, num_threads=1)
    bartmachine.bart_machine(few, case.y[:4], verbose=True, **small)
    assert lines(capsys.readouterr().out) == TEXTS["few_rows.fit"]
    bartmachine.bart_machine(case.X, np.arange(len(case.y)), verbose=True, **small)
    assert "The response y is integer" in capsys.readouterr().out
    bartmachine.bart_machine_arr(case.X, case.y, 2, verbose=True, **{**small, "num_trees": 10})
    assert lines(capsys.readouterr().out) == TEXTS["regression.fit"]


def test_messages_of_fit_cv_are_rs(case, capsys):
    options = {**case.options, "classification": case.classification}
    bartmachine.bart_machine_cv(case.X, case.y, **case.grid, **options)
    assert capsys.readouterr().out == ""
    for name, given in (("cv_flags", FLAGS), ("flags_random", {**FLAGS, "num_cuts_cvs": [None, 20], "search": "random"})):
        bartmachine.bart_machine_cv(case.X, case.y, verbose=True, **case.grid, **given, **without_flags(options))
        expected = TEXTS[f"{case.kind}.{name}"]
        assert lines(capsys.readouterr().out)[: len(expected)] == expected
    if not case.classification:
        for name, given in (("cv_hetero", NOISE), ("hetero_random", {**NOISE, "num_cuts_cvs": [None, 20], "search": "random", "loss_function": "rmse"})):
            bartmachine.bart_machine_cv(case.X, case.y, verbose=True, **case.grid, **given, **options)
            expected = TEXTS[f"{case.kind}.{name}"]
            assert lines(capsys.readouterr().out)[: len(expected)] == expected
    for name, given in (("cv", {}), ("cv_random", {**MORE, "search": "random", "search_budget": 3})):
        tuned = bartmachine.bart_machine_cv(case.X, case.y, verbose=True, **case.grid, **given, **options)
        said, expected = lines(capsys.readouterr().out), TEXTS[f"{case.kind}.{name}"]
        assert said[: len(expected)] == expected
        # then the messages of the model that is built: those of a fit with the chosen setting, which gives the same model
        best = {key: tuned.cv_stats[key][0] for key in ("k", "nu", "q", "alpha", "num_trees", "num_cuts") if key in tuned.cv_stats}
        best = {key: int(v) if key.startswith("num_") else float(v) for key, v in best.items() if not np.isnan(v)}
        again = bartmachine.bart_machine(case.X, case.y, verbose=True, **{**best, "num_cuts": best.get("num_cuts") or None}, **options)
        assert said[len(expected):] == lines(capsys.readouterr().out) and tuned.model.to_bytes() == again.to_bytes()


def warnings_of(f):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        f()
    return [(str(w.message), w.filename) for w in caught]


def test_warnings_about_new_data_are_rs(case, model):
    new = {**first(case.X, 3), "extra": [1, 2, 3], "group": ["violet", "blue", "red"]}
    values = [0.2, 0.4]
    calls = [model.predict, model.bart_machine_get_posterior, model.calc_credible_intervals, lambda X, **more: model.pd_plot(X, "x1", values, plot=False, **more),
             lambda X, **more: bartmachine.predict_bart_machine_arr([model], X, **more)]
    if not case.classification:
        calls.append(model.calc_prediction_intervals)
    else:
        labelled = bartmachine.from_bytes(model.to_bytes(), classes=(0, 1))
        calls.append(labelled.predict_class)
    for call in calls:
        assert warnings_of(lambda: call(new)) == [] and warnings_of(lambda: call(first(case.X, 3), verbose=True)) == []
        (text, _), = warnings_of(lambda: call(new, verbose=True))
        assert lines(text) == TEXTS[f"{case.kind}.new_data"]
    (_, where), = warnings_of(lambda: model.predict(new, verbose=True))
    assert where == __file__  # the warning points to the caller
    strange = {**new, "extra": [object(), 1, "a"]}  # a column that is neither numbers nor texts is ignored too
    (text, _), = warnings_of(lambda: model.predict(strange, verbose=True))
    assert lines(text) == TEXTS[f"{case.kind}.new_data"]


def test_the_warning_of_too_few_permutations_is_rs(data):
    from bartmachine import _core

    for name, text in TEXTS.items():
        if name.startswith("permutations."):
            permutations, alpha = name.split(".", 1)[1].split("_")
            assert [_core.permutations_warning(int(permutations), float(alpha))] == text
    options = {name: value for name, value in SMALL.items() if name not in ("num_threads", "num_trees")}
    given = dict(num_replicates=2, num_permutations=10, num_trees=5, num_threads=THREADS, options=options)
    for select in (bartmachine.var_selection_by_permute, lambda *a, **b: bartmachine.var_selection_by_permute_cv(*a, k_folds=2, num_trees_final=5, **b)):
        assert warnings_of(lambda: select(*data, **given)) == []
        assert [text for text, _ in warnings_of(lambda: select(*data, verbose=True, **given))] == TEXTS["permutations.10_0.05"]
        assert warnings_of(lambda: select(*data, verbose=True, **{**given, "num_permutations": 19})) == []


def test_verbose_of_the_other_models(capsys):
    X = {"x1": np.linspace(0, 1, 40), "g": ["a", "b"] * 20}
    y = np.where(np.arange(40) % 4 == 0, 0, 1 + X["x1"])
    model = bartmachine.bart_machine_hurdle(X, y, verbose=True, **SMALL)
    assert capsys.readouterr().out == ""  # as R, which prints nothing here
    new = {"x1": [0.5], "g": ["c"], "z": ["d"]}
    assert warnings_of(lambda: model.predict(new)) == []
    (text, _), = warnings_of(lambda: model.predict(new, verbose=True))
    assert "g_c" in text and "z_d" in text


# ---- several classes


@pytest.fixture(scope="module")
def several():
    return Expected("multiclass")


@pytest.mark.parametrize("method", test_multiclass.METHODS)
def test_multiclass_convergence_is_rs(several, method):
    model = test_multiclass.fit(method, num_threads=THREADS)
    for threads in (1, 3):
        d = model.bart_machine_convergence_diagnostics(test_multiclass.X, num_rows=4, num_threads=threads)
        for name in several.names(f"convergence_{method}."):
            what = name.split(".")[1]
            several.check(name, d[what] + 1 if what == "row" else d[what])
    assert lines(str(d)) == TEXTS[f"multiclass.convergence_{method}"] and lines(d.text(10)) == lines(str(d)) and len(lines(d.text(1))) == len(lines(str(d)))
    assert len(d["class"]) == len(d["rhat"]) and set(d["class"][d["quantity"] == 4]) == {0, 1, 2}
    assert str(pickle.loads(pickle.dumps(d))) == str(d)
    leaves = model.bart_machine_convergence_diagnostics()  # without the data, the numbers of leaves only
    assert set(leaves["quantity"]) == {2}
    with pytest.raises(ValueError, match="between 0 and"):
        model.bart_machine_convergence_diagnostics(test_multiclass.X, rows=[90])
    with pytest.raises(ValueError, match="no record"):
        bartmachine.from_bytes(model.to_bytes()).bart_machine_convergence_diagnostics(test_multiclass.X, num_rows=4)


def test_multiclass_fit_cv_is_rs(several, capsys):
    X, y = test_multiclass.X, test_multiclass.Y
    options = {**test_multiclass.COMMON}
    options.pop("num_trees")
    given = dict(num_trees_cvs=[5, 10], k_cvs=[1, 2], k_folds=3, **options)
    for threads in (1, 3):
        fit = bartmachine.bart_machine_cv(X, y, num_threads=threads, verbose=threads == 3, **given)
        for name in several.names("cv."):
            what = name.split(".")[1]
            actual = fit.folds + 1 if what == "folds" else fit.model.predict(first(X, 9)) if what == "prediction" else fit.cv_stats[what]
            several.check(name, actual)
        assert isinstance(fit.model, bartmachine.MulticlassModel) and fit.cv_trials is None
        said = capsys.readouterr().out
        assert (lines(said) == TEXTS["multiclass.cv"] + TEXTS["multiclass.fit"]) if threads == 3 else said == ""
    with pytest.raises(ValueError, match="grid"):
        bartmachine.bart_machine_cv(X, y, search="random", **given)
    with pytest.raises(bartmachine.Interrupted):
        bartmachine.bart_machine_cv(X, y, progress=lambda share: False, **given)


def test_verbose_of_multiclass(capsys):
    small = dict(num_trees=5, num_burn_in=5, num_samples=10, seed=7, num_chains=1, num_threads=1)
    model = bartmachine.bart_machine(test_multiclass.X, test_multiclass.Y, verbose=True, **small)
    assert lines(capsys.readouterr().out) == TEXTS["multiclass.fit"]
    new = {**test_multiclass.first(2), "more": [1, 2]}
    for call in (model.predict, model.predict_class, model.bart_machine_get_posterior, model.calc_credible_intervals):
        assert warnings_of(lambda: call(new)) == []
        (text, _), = warnings_of(lambda: call(new, verbose=True))
        assert "    more" in lines(text)
    assert math.isclose(model.predict(new).sum(), 2)
