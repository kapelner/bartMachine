"""The models built on the existing fits (causal effects, survival, competing risks, recurrent events, hurdle) against bindings/reference/wrappers:
fitted with its data and settings they give the bytes of <kind>.bart, and loaded they give every number of <kind>_predictions.txt exactly."""
import math
import pickle
import warnings

import numpy as np
import pytest

import bartmachine
from conftest import REFERENCE, THREADS, read, typed

FOLDER = REFERENCE / "wrappers"
KINDS = ["causal", "survival", "competing_risks", "recurrent", "hurdle"]


def settings():
    """options.txt: name=value per line; a note in parentheses says which kinds a line is for"""
    common, events = {}, {}
    for line in (FOLDER / "options.txt").read_text().splitlines():
        if not line.strip():
            continue
        assignment, _, note = line.partition(" ")
        name, value = assignment.split("=")
        (events if note else common)[name] = int(value)
    return common, events


COMMON, EVENTS = settings()
COMMON = typed(COMMON)
DATA = read(FOLDER / "data.csv", str)
N = len(DATA["x1"])
X = {"x1": [float(v) for v in DATA["x1"]], "x2": [float(v) for v in DATA["x2"]], "g": DATA["g"]}


def numbers(name):
    return np.array([float(v) for v in DATA[name]])


def histories():
    times = read(FOLDER / "event_times.csv")
    out = [[] for _ in range(N)]
    for subject, t in zip(times["subject"], times["time"]):
        out[int(subject) - 1].append(t)
    return out


HISTORIES = histories()


def rows(lo, hi):
    return {name: values[lo:hi] for name, values in X.items()}


def fit(kind, num_threads=THREADS, **extra):
    options = dict(COMMON, num_threads=num_threads, **extra)
    if kind == "causal":
        return bartmachine.bart_machine_causal(X, numbers("treatment"), numbers("y"), **options)
    if kind == "survival":
        return bartmachine.bart_machine_survival(X, numbers("time"), numbers("event").astype(int), **EVENTS, **options)
    if kind == "competing_risks":
        return bartmachine.bart_machine_competing_risks(X, numbers("time"), numbers("cause").astype(int), **EVENTS, **options)
    if kind == "recurrent":
        return bartmachine.bart_machine_recurrent(X, HISTORIES, numbers("end_time"), **options)
    return bartmachine.bart_machine_hurdle(X, numbers("y_hurdle"), **options)


def expected(kind):
    """<what>.<name> -> its numbers, as written (inf for infinity)"""
    out = {}
    for line in (FOLDER / f"{kind}_predictions.txt").read_text().splitlines():
        label, *values = line.split(" ")
        out[label] = [float(v) for v in values]  # float() reads "inf" and every shortest repr exactly
        if label.endswith(".record_time"):
            # the reference files hold the C interface's position in the grid, from 1; the package gives it from 0
            out[label] = [v - 1 for v in out[label]]
    return out


def predictions(model, kind):
    first = rows(0, 10)
    if kind == "causal":
        return {"effects": model.predict(first, conf_level=0.95, num_threads=1)}
    if kind in ("survival", "competing_risks"):
        return {"curves": model.predict(first, conf_level=0.95, num_threads=1),
                "hazard_ratio": model.bart_machine_hazard_ratio(first, rows(10, 20), event=1, conf_level=0.95, num_threads=1)}
    if kind == "recurrent":
        return {"recurrent": model.predict(first, HISTORIES[:10], numbers("end_time")[:10], conf_level=0.95, num_threads=1)}
    return {"hurdle": model.predict(first, conf_level=0.95, num_threads=1)}


def flat(results):
    """Column-major, as the C interface orders the numbers"""
    return {name: np.asarray(values).ravel(order="F").tolist() for name, values in results.items()}


@pytest.fixture(scope="module", params=KINDS)
def kind(request):
    return request.param


@pytest.fixture(scope="module")
def fitted(kind):
    return fit(kind)


def test_fitting_gives_the_bytes_of_the_reference(kind, fitted, tmp_path):
    reference = (FOLDER / f"{kind}.bart").read_bytes()
    assert fitted.kind == kind
    assert fitted.to_bytes() == reference
    fitted.bart_machine_save(tmp_path / "m.bart")
    assert (tmp_path / "m.bart").read_bytes() == reference


def test_loading_gives_every_number_of_the_reference(kind):
    model = bartmachine.bart_machine_load(FOLDER / f"{kind}.bart")
    assert model.kind == kind
    assert model.fit_results() == {}
    want = expected(kind)
    got = {f"{label}.{name}": values for label, results in predictions(model, kind).items() for name, values in flat(results).items()}
    assert list(got) == list(want)
    for name in want:
        assert got[name] == want[name], name  # exact: no tolerance


def test_the_printed_summary_is_rs(kind, fitted):
    """R's print(model) of the fit and of the file loaded, line for line"""
    assert fitted.summary() == (FOLDER / f"summary_{kind}_fit.txt").read_text()
    assert str(fitted) == fitted.summary()
    assert bartmachine.bart_machine_load(FOLDER / f"{kind}.bart").summary() == (FOLDER / f"summary_{kind}_loaded.txt").read_text()
    assert repr(fitted).startswith("<bartmachine.")


def test_one_and_four_threads_give_the_same(kind, fitted):
    assert fit(kind, num_threads=1).to_bytes() == fitted.to_bytes()
    assert fit(kind, num_threads=4).to_bytes() == fitted.to_bytes()
    a, b = flat(next(iter(predictions(fitted, kind).values()))), None
    model = bartmachine.from_bytes(fitted.to_bytes())
    first = rows(0, 10)
    if kind == "causal":
        b = flat(model.predict(first, num_threads=4))
    elif kind == "recurrent":
        b = flat(model.predict(first, HISTORIES[:10], numbers("end_time")[:10], num_threads=4))
    else:
        b = flat(model.predict(first, num_threads=4))
    assert a == b


def test_what_a_model_holds(kind, fitted):
    roles = {"causal": ["outcome", "propensity"], "survival": ["event_1"], "competing_risks": ["event_1", "event_2"], "recurrent": ["intensity"],
             "hurdle": ["zero", "positive"]}[kind]
    assert fitted.roles == roles
    assert fitted.num_trees == {role: 10 for role in roles}
    assert fitted.num_samples == 100
    assert fitted.columns == {"x1": None, "x2": None, "g": ["a", "b", "c"]}
    assert fitted.features == ["x1", "x2", "g_a", "g_b", "g_c"]
    assert fitted.conf_level == 0.95
    assert not fitted.use_missing_data
    assert "conf_level" in fitted.summary_values()
    results = fitted.fit_results()
    if kind == "causal":
        assert results["cate_draws"].shape == (N, 100)
        assert set(results) >= {"cate_mean", "sd_factual", "flagged", "propensity"}
        e = fitted.estimates
        assert e["estimand"] == ["ATE", "ATT", "ATC"] and e["estimate"].shape == (3,)
    elif kind in ("survival", "competing_risks", "recurrent"):
        assert set(results) >= {"record_subject", "record_time", "record_y"}
        assert results["record_time"][0] == 0  # the first record of the first subject is at times[0]
        assert len(fitted.times) == (8 if kind != "recurrent" else len(fitted.summary_values()["times"]))
    else:
        assert results == {}
    copy = pickle.loads(pickle.dumps(fitted))
    assert type(copy) is type(fitted) and copy.to_bytes() == fitted.to_bytes()
    assert kind in repr(fitted)


def test_the_package_load_dispatches_on_the_kind():
    assert isinstance(bartmachine.bart_machine_load(FOLDER / "causal.bart"), bartmachine.CausalModel)
    assert isinstance(bartmachine.bart_machine_load(FOLDER / "survival.bart"), bartmachine.SurvivalModel)
    assert isinstance(bartmachine.bart_machine_load(FOLDER / "competing_risks.bart"), bartmachine.SurvivalModel)
    assert isinstance(bartmachine.bart_machine_load(FOLDER / "recurrent.bart"), bartmachine.RecurrentModel)
    assert isinstance(bartmachine.bart_machine_load(FOLDER / "hurdle.bart"), bartmachine.HurdleModel)
    assert isinstance(bartmachine.bart_machine_load(REFERENCE / "regression" / "model.bart"), bartmachine.BartMachine)
    with pytest.raises(ValueError, match="only a classification"):
        bartmachine.bart_machine_load(FOLDER / "hurdle.bart", classes=["a", "b"])


def test_refusals():
    # the function of a wrong kind
    with pytest.raises(ValueError, match="survival model, not a causal"):
        bartmachine.CausalModel.from_bytes((FOLDER / "survival.bart").read_bytes())
    with pytest.raises(ValueError, match="hurdle model"):
        bartmachine.RecurrentModel.from_bytes((FOLDER / "hurdle.bart").read_bytes())
    with pytest.raises(ValueError):
        bartmachine.HurdleModel.from_bytes((REFERENCE / "regression" / "model.bart").read_bytes())
    with pytest.raises(ValueError, match="another kind"):
        bartmachine.bart_machine_load(FOLDER / "causal.bart")._core.event_curves([], 0, math.nan, 0.95, 1)
    # a missing value without use_missing_data
    holes = dict(X, x1=[math.nan] + X["x1"][1:])
    with pytest.raises(ValueError, match="missing"):
        bartmachine.bart_machine_hurdle(holes, numbers("y_hurdle"), **COMMON, num_threads=1)
    model = bartmachine.bart_machine_load(FOLDER / "hurdle.bart")
    with pytest.raises(ValueError, match="missing"):
        model.predict({"x1": [math.nan], "x2": [0.5], "g": ["a"]})
    # bad options
    with pytest.raises(TypeError, match="no option"):
        bartmachine.bart_machine_hurdle(X, numbers("y_hurdle"), num_tree=10)
    with pytest.raises(ValueError, match="factor_orders"):
        bartmachine.bart_machine_hurdle(X, numbers("y_hurdle"), factor_orders=2, **COMMON, num_threads=1)
    with pytest.raises(ValueError, match="conf_level"):
        bartmachine.bart_machine_hurdle(X, numbers("y_hurdle"), conf_level=1.5, **COMMON, num_threads=1)
    with pytest.raises(ValueError, match="overlap_rule"):
        bartmachine.bart_machine_causal(X, numbers("treatment"), numbers("y"), overlap_rule="max")
    with pytest.raises(ValueError, match="bart_machine_competing_risks"):
        bartmachine.bart_machine_survival(X, numbers("time"), numbers("cause").astype(int))
    with pytest.raises(ValueError, match="bart_machine_survival"):
        bartmachine.bart_machine_competing_risks(X, numbers("time"), numbers("event").astype(int))
    with pytest.raises(ValueError, match="added_weights"):
        bartmachine.bart_machine_survival(X, numbers("time"), numbers("event").astype(int), added_weights=[1.0], **COMMON, num_threads=1)
    with pytest.raises(ValueError, match="per row"):
        bartmachine.bart_machine_hurdle(X, numbers("y_hurdle")[:5])
    with pytest.raises(ValueError, match="propensity"):
        bartmachine.bart_machine_load(FOLDER / "causal.bart").predict(rows(0, 3), new_propensity=[0.5, 0.5, 0.5])
    with pytest.raises(ValueError, match="no column"):
        model.predict({"x1": [0.1], "g": ["a"]})


def test_wrapper_options_change_the_model():
    base = fit("hurdle", num_threads=1).to_bytes()
    assert fit("hurdle", num_threads=1, log_transform=False).to_bytes() != base
    assert fit("hurdle", num_threads=1, log_transform=True).to_bytes() == base  # the default, given
    causal = fit("causal", num_threads=1, propensity=False)
    assert causal.roles == ["outcome"] and "propensity" not in causal.fit_results()
    given = fit("causal", num_threads=1, propensity=np.full(N, 0.5), overlap_rule="chisq", exclude_flagged=True)
    assert given.roles == ["outcome"]
    effects = given.predict(rows(0, 4), new_propensity=[0.5] * 4, conf_level=0.5)
    assert effects["cate_draws"].shape == (4, 100)
    assert np.all(effects["cate_lower"] <= effects["cate_upper"])
    weights = fit("survival", num_threads=1, cov_prior_vec=[1, 1, 1], added_weights=[2.0])
    assert weights.to_bytes() != (FOLDER / "survival.bart").read_bytes()
    curves = fit("survival", num_threads=1).predict(rows(0, 3), rmst_horizon=0.5)
    assert curves["rmst_horizon"].tolist() == [0.5]
    # a group may name a column the model adds: the treatment alone, so every unit has the same effect
    alone = fit("causal", num_threads=1, interaction_constraints=[["x1", "x2", "g", "propensity_score"], ["treatment"]])
    cate = alone.fit_results()["cate_mean"]
    assert np.allclose(cate, cate[0], rtol=0, atol=1e-12)
    with pytest.raises(ValueError, match="no column"):
        fit("causal", num_threads=1, propensity=False, interaction_constraints=[["x1", "propensity_score"]])
    draws = bartmachine.bart_machine_load(FOLDER / "hurdle.bart").predict(rows(0, 3), keep_draws=True, seed=11)
    assert draws["predictive_draws"].shape == (3, 100)


def test_the_sparse_prior_for_the_covariates_only():
    want = expected("causal_sparse_x")
    for threads in (1, 4):
        model = fit("causal", num_threads=threads, sparse_covariates_only=True)
        assert model.to_bytes() == (FOLDER / "causal_sparse_x.bart").read_bytes()
    got = {f"effects.{name}": values for name, values in flat(predictions(bartmachine.bart_machine_load(FOLDER / "causal_sparse_x.bart"), "causal")["effects"]).items()}
    assert got == want
    assert fit("causal", num_threads=1, sparse=None, sparse_covariates_only=True).to_bytes() == model.to_bytes()  # sparse need not be given
    assert fit("causal", num_threads=1, sparse_covariates_only=False).to_bytes() == (FOLDER / "causal.bart").read_bytes()
    with pytest.raises(ValueError, match="cannot be combined with sparse = FALSE"):
        fit("causal", num_threads=1, sparse=False, sparse_covariates_only=True)
    with pytest.raises(ValueError, match="of the covariates only"):
        fit("causal", num_threads=1, cov_prior_vec=[1, 1, 1], added_weights=[1, 1], sparse_covariates_only=True)


def test_progress_and_stopping():
    shares = []
    fit("hurdle", num_threads=1, progress=shares.append)
    assert shares and shares[-1] <= 1 and shares == sorted(shares)
    with pytest.raises(bartmachine.Interrupted):
        fit("survival", num_threads=1, progress=lambda share: False)


def test_version_one_and_two_of_the_plain_model_file(tmp_path):
    for kind in ("regression", "classification"):
        folder = REFERENCE / kind
        classes = {"classes": (0, 1)} if kind == "classification" else {}  # which version 1 does not hold
        v1, v2 = bartmachine.bart_machine_load(folder / "model_v1.bart", **classes), bartmachine.bart_machine_load(folder / "model.bart")
        assert v1.to_bytes() == (folder / "model.bart").read_bytes()
        assert v2.to_bytes(version=1) == (folder / "model_v1.bart").read_bytes()
        v2.bart_machine_save(tmp_path / "v1.bart", version=1)
        assert (tmp_path / "v1.bart").read_bytes() == (folder / "model_v1.bart").read_bytes()
        with pytest.raises(ValueError):
            v2.to_bytes(version=4 if classes else 3)


def test_sparse_is_off_by_default_for_causal_effects_only():
    """R's default: the unset sparse is off for bart_machine_causal(), in both of its models, and on for the others"""
    unset = {name: value for name, value in COMMON.items() if name != "sparse"}
    assert bartmachine.default_options()["sparse"] == -1

    def causal(**more):
        return bartmachine.bart_machine_causal(X, numbers("treatment"), numbers("y"), num_threads=THREADS, **unset, **more).to_bytes()

    def hurdle(**more):
        return bartmachine.bart_machine_hurdle(X, numbers("y_hurdle"), num_threads=THREADS, **unset, **more).to_bytes()

    assert causal() == causal(sparse=False) == causal(sparse=None) == causal(sparse=np.False_)
    assert causal(sparse=True) == causal(sparse=1) == (FOLDER / "causal.bart").read_bytes() != causal()
    assert hurdle() == hurdle(sparse=True) == (FOLDER / "hurdle.bart").read_bytes() != hurdle(sparse=False)
    with pytest.raises(ValueError, match="sparse"):
        causal(sparse=2)


NAMED = {"causal": "treatment", "survival": "time", "competing_risks": "time", "recurrent": "num_previous"}


@pytest.mark.parametrize("of", NAMED)
def test_a_covariate_with_the_name_of_an_added_column(of, tmp_path, monkeypatch):
    plain = fit(of, num_threads=1)
    monkeypatch.setitem(X, NAMED[of], X["x1"])  # fit() takes X
    monkeypatch.delitem(X, "x1")
    calls = []
    with pytest.warns(UserWarning) as caught:
        # the name is the covariate, and the added column is given by its number, here the first after the three covariates
        calls += [fit(of, num_threads=1), fit(of, num_threads=1, interaction_constraints=[[NAMED[of], "x2", "g", 3]])]
    assert len(caught) == 2 and f'"{NAMED[of]}" is called "x_{NAMED[of]}"' in str(caught[0].message)
    model = calls[0]
    assert {f"x_{NAMED[of]}", "x2"} <= set(model.features) and [name for name in model.columns if name == NAMED[of]]
    new = rows(0, 4)
    more = (HISTORIES[:4], numbers("end_time")[:4]) if of == "recurrent" else ()
    model.bart_machine_save(tmp_path / "m.bart")
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        loaded = bartmachine.bart_machine_load(tmp_path / "m.bart")
        got, again = flat(model.predict(new, *more, verbose=True)), flat(loaded.predict(new, *more))
    assert str(got) == str(again)
    assert len(plain.features) == len(model.features)
    factor = {**X, NAMED[of]: X["g"]}  # a factor has other names in the trees: nothing to rename
    monkeypatch.setitem(X, NAMED[of], factor[NAMED[of]])
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        fit(of, num_threads=1)
