"""The functions of the C interface added in 2.3.0 for messages, cross-validation, the search for hyperparameters, tree counts, split probabilities and
multiclass diagnostics, against bindings/reference/studies (what R gives, make_studies_reference.R), bit for bit but for scaled_weights, with
nothing but ctypes: python3 test_studies.py <library> <bindings/reference>"""
import csv

from c_interface import *

expected = {(kind, name): numbers for kind in ("regression", "classification", "multiclass")
            for name, numbers in numbers_in(reference / "studies" / f"{kind}.txt").items()}
texts = texts_in(reference / "studies" / "messages.txt")
compared = set()


def same(kind, name, values, tolerance=0.0):
    compared.add((kind, name))
    assert differs(expected[kind, name], values, tolerance) is None, (kind, name, differs(expected[kind, name], values, tolerance))


def same_text(name, text):
    compared.add(name)
    assert text.rstrip("\n").split("\n") == texts[name], (name, text, texts[name])


def options_of(kind):
    o = options_default(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1,
                        seed={"regression": 11, "classification": 12, "multiclass": 7}[kind])
    if kind == "classification":
        o.classification = o.use_missing_data = o.missing_indicators = 1
    return o


def cv_options(**given):
    cv = CvOptions()
    lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
    for key, value in given.items():
        if isinstance(value, list):
            setattr(cv, key, array(i32 if key in ("num_trees_cvs", "num_cuts_cvs", "sample_k_cvs", "sparse_cvs", "heteroskedastic_cvs", "folds") else f64, value))
            if key != "folds":
                setattr(cv, {"nu_cvs": "num_nu_q_cvs", "q_cvs": "num_nu_q_cvs"}.get(key, "num_" + key), len(value))
        else:
            setattr(cv, key, value)
    return cv


def data_of(kind):
    rows = list(csv.DictReader(open(reference / kind / "data.csv")))
    columns = {}
    for name in rows[0]:
        values = [r[name] for r in rows]
        factor = name in ("group", "g") or (kind == "multiclass" and name == "y")
        columns[name] = [math.nan if v == "" else v if factor else float(v) for v in values]
    y = columns.pop("y")
    return columns, y


def noise_of_regression(data, first, y, o, grid):
    """The log density as the loss, and heteroskedastic models"""
    kind = "regression"
    noise = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(noise), c.c_size_t(c.sizeof(noise)))
    noise.num_variance_trees = 5
    for name, heteroskedastic, prior in (("k_fold_density", 0, 1.5), ("k_fold_hetero", 1, 1.5), ("k_fold_hetero_prior", 1, 0.5)):
        noise.heteroskedastic, noise.variance_prior_sd = heteroskedastic, prior
        for threads in (1, 3):
            r = ptr()
            check(lib.bart_regression_k_fold_cv(data, y, c.byref(o), c.byref(noise), None, None, 5, 5, threads, None, None, c.byref(r)))
            got = results(r)
            for (k, key) in expected:
                if k == kind and key.startswith(name + "."):
                    same(kind, key, got[key.split(".")[1]])
            assert got["oos_error"] == [-got["log_density"][0]]
            lib.bart_results_free(r)
            if not heteroskedastic:
                check(lib.bart_k_fold_cv(data, y, c.byref(o), None, None, 5, 5, f64(0.5), threads, None, None, c.byref(r)))
                assert results(r) == got
                lib.bart_results_free(r)
    noise.heteroskedastic = 0
    both = dict(heteroskedastic_cvs=[0, 1])
    cases = {"cv_density": dict(loss=5), "density_bayesopt": dict(loss=5, search=3, search_budget=6), "cv_hetero": both,
             "cv_hetero_prior": both, "hetero_random": dict(both, search=1, search_budget=2, loss=4), "cv_all_hetero": dict(heteroskedastic_cvs=[1])}
    for name, given in cases.items():
        cv, plain, extended, stats, shares = cv_options(**grid, **given), ptr(), ptr(), ptr(), []
        noise.variance_prior_sd = 0.5 if name == "cv_hetero_prior" else 1.5
        check(lib.bart_fit_regression_cv(data, y, c.byref(o), c.byref(noise), c.byref(cv), 2, Progress(lambda share, user: shares.append(share) or 0), None,
                                         c.byref(plain), c.byref(extended), c.byref(stats)))
        assert shares == sorted(shares) and 0 <= shares[0] and shares[-1] <= 1, (name, shares)
        got = results(stats)
        chosen = given.get("heteroskedastic_cvs") == [1] or got.get("heteroskedastic", [0])[0] == 1
        assert bool(extended) == chosen and bool(plain) != chosen
        if chosen:
            r = ptr()
            check(lib.bart_extended_predict(extended, first, f64(0.95), 0, 2, c.byref(r)))
            got["prediction"] = results(r)["mean"]
            lib.bart_results_free(r)
        else:
            prediction = (f64 * 9)()
            check(lib.bart_predict(plain, first, 2, prediction))
            got["prediction"] = list(prediction)
        for (k, key) in expected:
            if k == kind and key.startswith(name + "."):
                same(kind, key, got[key.split(".")[1]])
        lib.bart_free(plain)
        lib.bart_extended_free(extended)
        lib.bart_results_free(stats)
    for name, given in (("cv_hetero", both), ("hetero_random", dict(both, num_cuts_cvs=[0, 20], search=1, loss=4))):
        cv, plain, extended, stats = cv_options(**grid, **given), ptr(), ptr(), ptr()
        tried = text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), None)
        check(lib.bart_fit_regression_cv(data, y, c.byref(o), c.byref(noise), c.byref(cv), 2, None, None, c.byref(plain), c.byref(extended), c.byref(stats)))
        same_text(f"{kind}.{name}", tried + text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), stats))
        lib.bart_free(plain)
        lib.bart_extended_free(extended)
        lib.bart_results_free(stats)
    # heteroskedastic = 1 is the one value 1
    noise.heteroskedastic = 1
    plain, extended, stats = ptr(), ptr(), ptr()
    check(lib.bart_fit_regression_cv(data, y, c.byref(o), c.byref(noise), c.byref(cv_options(**grid)), 2, None, None, c.byref(plain), c.byref(extended), c.byref(stats)))
    same(kind, "cv_all_hetero.oos_error", results(stats)["oos_error"])
    lib.bart_extended_free(extended)
    lib.bart_results_free(stats)
    refused(lib.bart_fit_regression_cv(data, y, c.byref(o), c.byref(noise), c.byref(cv_options(**both)), 1, None, None, c.byref(plain), c.byref(extended), None), "not both")
    noise.heteroskedastic, noise.variance_prior_sd = 0, 0.5  # the prior of a forest that no model has
    refused(lib.bart_fit_regression_cv(data, y, c.byref(o), c.byref(noise), c.byref(cv_options(**grid)), 1, None, None, c.byref(plain), c.byref(extended), None), "needs heteroskedastic")
    refused(lib.bart_regression_k_fold_cv(data, y, c.byref(o), c.byref(noise), None, None, 5, 0, 1, None, None, c.byref(ptr())), "needs heteroskedastic")
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(**both)), 1, None, None, c.byref(plain), None), "bart_fit_regression_cv")


def study(kind):
    columns, y = data_of(kind)
    n = len(y)
    data, first, y = table_of(columns, n), table_of(columns, 9), array(f64, y)
    regression = kind == "regression"
    o = options_of(kind)
    for name, chains in (("k_fold", 2), ("k_fold_one_chain", 0)):
        o.num_chains = chains
        for threads in (2,) if chains == 0 else (1, 3):  # with 0 chains a classification has one per thread
            r = ptr()
            check(lib.bart_k_fold_cv(data, y, c.byref(o), None, None, 5, 0, f64(0.5), threads, None, None, c.byref(r)))
            got = results(r)
            for (k, key) in expected:
                if k == kind and key.startswith(name + "."):
                    same(kind, key, got[key.split(".")[1]])
            assert got["best"] == [0.0] and got["oos_error"] == got["rmse" if regression else "brier_score"]
            lib.bart_results_free(r)
    o.num_chains = 2

    grid = dict(num_trees_cvs=[5, 10], k_cvs=[2.0, 3.0], num_folds=3)
    if regression:
        grid.update(nu_cvs=[3.0, 10.0], q_cvs=[0.9, 0.75])
    more = dict(alpha_cvs=[0.95, 0.5], num_cuts_cvs=[0, 20])
    flags = dict(sample_k_cvs=[0, 1], sparse_cvs=[1, 0])
    cases = {"cv": {}, "cv_more": dict(more, cv_chain_share=0.5, loss=0 if regression else 1), "random": dict(search=1, search_budget=6),
             "halving": dict(search=2, search_budget=6), "bayesopt": dict(search=3, search_budget=6), "cv_flags": flags,
             "flags_random": dict(flags, search=1, search_budget=2)}
    for name, given in cases.items():
        cv = cv_options(**grid, **given)
        model, stats, shares = ptr(), ptr(), []
        check(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv), 2, Progress(lambda share, user: shares.append(share) or 0), None, c.byref(model), c.byref(stats)))
        assert shares == sorted(shares) and 0 <= shares[0] and shares[-1] <= 1, (name, shares)
        got = results(stats)
        prediction = (f64 * 9)()
        check(lib.bart_predict(model, first, 2, prediction))
        got["prediction"] = list(prediction)
        for (k, key) in expected:
            if k == kind and key.startswith(name + "."):
                same(kind, key, got[key.split(".")[1]])
        lib.bart_free(model)
        lib.bart_results_free(stats)
    if regression:
        noise_of_regression(data, first, y, o, grid)
    cv = cv_options(**grid)
    tried = text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), None)
    model, stats = ptr(), ptr()
    check(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv), 2, None, None, c.byref(model), c.byref(stats)))
    same_text(kind + ".cv", tried + text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), stats))
    lib.bart_free(model)
    lib.bart_results_free(stats)
    cv = cv_options(**grid, **more, search=1, search_budget=3)
    tried = text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), None)
    check(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv), 2, None, None, c.byref(model), c.byref(stats)))
    same_text(kind + ".cv_random", tried + text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), stats))
    lib.bart_free(model)
    lib.bart_results_free(stats)
    for name, given in (("cv_flags", flags), ("flags_random", dict(flags, num_cuts_cvs=[0, 20], search=1))):
        cv = cv_options(**grid, **given)
        tried = text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), None)
        check(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv), 2, None, None, c.byref(model), c.byref(stats)))
        same_text(f"{kind}.{name}", tried + text_of(lib.bart_cv_messages, c.byref(o), c.byref(cv), stats))
        lib.bart_free(model)
        lib.bart_results_free(stats)
    # one value is the option
    results_of = []
    for given, sparse in ((dict(sparse_cvs=[0]), -1), ({}, 0)):
        other = options_of(kind)
        other.num_chains, other.sparse = 2, sparse
        check(lib.bart_fit_cv(data, y, c.byref(other), c.byref(cv_options(**grid, **given)), 2, None, None, c.byref(model), c.byref(stats)))
        results_of.append(results(stats))
        lib.bart_free(model)
        lib.bart_results_free(stats)
    assert str(results_of[0]) == str(results_of[1]) and "sparse" not in results_of[0]  # as text: NaN is not equal to itself
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(sparse_cvs=[1, 1])), 1, None, None, c.byref(model), None), "sparse_cvs")
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(sample_k_cvs=[2])), 1, None, None, c.byref(model), None), "sample_k_cvs")
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(search_budget=3)), 1, None, None, c.byref(model), None), "search_budget")
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(num_folds=1)), 1, None, None, c.byref(model), None), "num_folds")
    if not regression:
        for bad in (dict(loss=5), dict(loss=4), dict(heteroskedastic_cvs=[0, 1])):
            refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(**bad)), 1, None, None, c.byref(model), None), "regression")
        refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(nu_cvs=[3.0], q_cvs=[0.9])), 1, None, None, c.byref(model), None), "regression only")
    assert lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(**grid)), 1, Progress(lambda share, user: 1), None, c.byref(model), None) == 3

    p = i32(0)
    check(lib.bart_count_features(data, c.byref(o), c.byref(p)))
    p = p.value
    # with these settings of the options, which the models that select do not have: R's have 1 chain (regression) or one per thread, and at least 100 samples
    for changed in ({}, {"num_chains": 5}, {"num_samples": 20, "num_burn_in": 50}):
        if kind == "classification" and "num_samples" in changed:
            continue  # the chains would share other numbers of samples
        other = options_of(kind)
        for key, value in changed.items():
            setattr(other, key, value)
        inclusion, chosen, local, se, most = (f64 * p)(), (i32 * (3 * p))(), (f64 * p)(), (f64 * p)(), f64()
        check(lib.bart_select_variables_with_cutoffs(data, y, c.byref(other), 2, 39, 10, f64(0.05), 2, None, None, inclusion, chosen, local, c.byref(most), se))
        for key, value in (("inclusion", inclusion), ("chosen", chosen), ("local_cutoffs", local), ("global_max_cutoff", [most.value]), ("global_se_cutoffs", se)):
            same(kind, "select." + key, list(value))
    r = ptr()
    check(lib.bart_select_variables_cv(data, y, c.byref(o), None, 3, 2, 39, 10, f64(0.05), 10, f64(0.5), 2, None, None, c.byref(r)))
    got = results(r)
    for key in ("error_by_method", "best_method", "important_vars_cv"):
        same(kind, "selection." + key, got[key])
    lib.bart_results_free(r)

    check(lib.bart_fit(data, y, c.byref(o), 2, None, None, c.byref(model)))
    p, S = lib.bart_num_features(model), 100
    counts, shares = (i32 * (S * p))(), (f64 * p)()
    check(lib.bart_inclusion_counts(model, 1, counts))
    same(kind, "tree_counts", list(counts))
    for name, trees in (("tree_shares", 1), ("split_shares", 0)):
        check(lib.bart_inclusion_shares(model, trees, shares))
        same(kind, name, list(shares))
    check(lib.bart_split_probabilities(model, shares))
    same(kind, "split_probs", list(shares))
    concentrations = (f64 * ((lib.bart_num_iterations(model) + 1) * 2))()
    check(lib.bart_split_concentrations(model, concentrations))
    same(kind, "split_concentrations", list(concentrations))
    weights = (f64 * (9 * n))()
    if regression:
        check(lib.bart_scaled_projection_weights(model, data, y, first, 2, weights))
        same(kind, "scaled_weights", list(weights), 1e-10)
    else:
        refused(lib.bart_scaled_projection_weights(model, data, y, first, 2, weights), "regression")

    new = {name: values[:3] for name, values in columns.items()}
    new.update(extra=[1.0, 2.0, 3.0], group=["violet", "blue", "red"])
    same_text(kind + ".new_data", text_of(lib.bart_new_data_warning, model, table_of(new, 3)))
    assert text_of(lib.bart_new_data_warning, model, first) == ""
    size = c.c_size_t()
    check(lib.bart_serialize(model, None, c.byref(size)))
    stored, loaded = c.create_string_buffer(size.value), ptr()
    check(lib.bart_serialize(model, stored, c.byref(size)))
    check(lib.bart_deserialize(stored, size, c.byref(loaded)))
    refused(lib.bart_split_probabilities(loaded, shares), "loaded")
    lib.bart_free(loaded)
    lib.bart_free(model)

    same_text(kind + ".fit", text_of(lib.bart_fit_messages, data, c.byref(o), None, 0))
    o.num_trees, o.dispersed_starts, o.thin, o.num_cuts = 7, 1, 2, 20
    if regression:
        o.sig_sq_est = 2
    same_text(kind + ".fit_all", text_of(lib.bart_fit_messages, data, c.byref(o), b"1", 0))
    if regression:
        o = options_of(kind)
        o.num_trees = 5
        same_text("few_rows.fit", text_of(lib.bart_fit_messages, table_of({k: v[:4] for k, v in columns.items()}, 4), c.byref(o), None, 0))
        assert "The response y is integer" in text_of(lib.bart_fit_messages, data, c.byref(o), None, 1)


study("regression")
study("classification")

columns, y = data_of("multiclass")
labels = sorted(set(y))
data, first, y = table_of(columns, len(y)), table_of(columns, 9), array(i32, [labels.index(v) for v in y])
names = (c.c_char_p * 3)(*[l.encode() for l in labels])
o = options_of("multiclass")
for method, name in enumerate(("sequential", "probit_independent", "probit")):
    mo = MulticlassOptions()
    lib.bart_multiclass_options_default(c.byref(mo), c.c_size_t(c.sizeof(mo)))
    mo.method = method
    if method == 0:
        mo.class_order, mo.num_class_order = array(i32, [labels.index(l) for l in ("lo", "mid", "hi")]), 3
    if method == 2:
        mo.reference_class = labels.index("lo")
    model, r = ptr(), ptr()
    check(lib.bart_fit_multiclass(data, y, names, 3, c.byref(o), c.byref(mo), 2, None, None, c.byref(model)))
    check(lib.bart_multiclass_convergence_diagnostics(model, data, 4, None, f64(1.01), f64(0.1), f64(0.5), f64(1.96), 2, c.byref(r)))
    got = results(r)
    for (kind, key) in expected:
        if key.startswith(f"convergence_{name}."):
            same(kind, key, got[key.split(".")[1]])
    assert len(got["class"]) == len(got["rhat"])
    same_text(f"multiclass.convergence_{name}", text_of(lib.bart_multiclass_convergence_text, model, r, 10))
    lib.bart_results_free(r)
    assert text_of(lib.bart_multiclass_new_data_warning, model, data) == ""
    size = c.c_size_t()
    check(lib.bart_multiclass_serialize(model, None, c.byref(size)))
    stored, loaded = c.create_string_buffer(size.value), ptr()
    check(lib.bart_multiclass_serialize(model, stored, c.byref(size)))
    check(lib.bart_multiclass_deserialize(stored, size, c.byref(loaded)))
    refused(lib.bart_multiclass_convergence_diagnostics(loaded, data, 4, None, f64(1.01), f64(0.1), f64(0.5), f64(1.96), 2, c.byref(r)), "no record")
    lib.bart_multiclass_free(loaded)
    lib.bart_multiclass_free(model)
same_text("multiclass.fit", text_of(lib.bart_multiclass_fit_messages, 3, None))
cv = cv_options(num_trees_cvs=[5, 10], k_cvs=[1.0, 2.0], num_folds=3)
for threads in (1, 3):
    model, stats = ptr(), ptr()
    check(lib.bart_fit_multiclass_cv(data, y, names, 3, c.byref(o), None, c.byref(cv), threads, None, None, c.byref(model), c.byref(stats)))
    got = results(stats)
    mean = (f64 * 27)()
    check(lib.bart_multiclass_probabilities(model, first, 1, mean, None))
    got["prediction"] = list(mean)
    for (kind, key) in expected:
        if kind == "multiclass" and key.startswith("cv."):
            same(kind, key, got[key.split(".")[1]])
    same_text("multiclass.cv", text_of(lib.bart_multiclass_cv_messages, c.byref(o), None, c.byref(cv), None) +
              text_of(lib.bart_multiclass_cv_messages, c.byref(o), None, c.byref(cv), stats))
    lib.bart_multiclass_free(model)
    lib.bart_results_free(stats)
for bad, says in ((dict(loss=3), "ordinal"), (dict(loss=5), "regression"), (dict(heteroskedastic_cvs=[0, 1]), "regression")):
    refused(lib.bart_fit_multiclass_cv(data, y, names, 3, c.byref(o), None, c.byref(cv_options(**bad)), 1, None, None, c.byref(model), None), says)
refused(lib.bart_fit_multiclass_cv(data, y, names, 3, c.byref(o), None, c.byref(cv_options(search=1)), 1, None, None, c.byref(model), None), "grid")

for name in texts:
    if name.startswith("permutations."):
        B, alpha = name.split(".", 1)[1].split("_")
        same_text(name, text_of(lib.bart_permutations_warning, int(B), f64(float(alpha))))
assert text_of(lib.bart_permutations_warning, 19, f64(0.05)) == ""
left = (set(expected) | set(texts)) - compared
assert not left, left
print(f"{len(compared)} results and texts are as in R")
