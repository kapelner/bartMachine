"""The functions of the C interface added in 2.3.0 for messages, cross-validation, the search for hyperparameters, tree counts, split probabilities and
multiclass diagnostics, against bindings/reference/studies (what R gives, make_studies_reference.R), bit for bit but for scaled_weights, with
nothing but ctypes: python3 test_studies.py <library> <bindings/reference>"""
import csv
import ctypes as c
import math
import sys
from pathlib import Path

lib = c.CDLL(sys.argv[1])
reference = Path(sys.argv[2])
i32, f64, ptr = c.c_int32, c.c_double, c.c_void_p


class Options(c.Structure):
    _fields_ = [("size", c.c_size_t), ("classification", i32), ("num_trees", i32), ("num_burn_in", i32), ("num_samples", i32), ("alpha", f64), ("beta", f64),
                ("k", f64), ("q", f64), ("nu", f64), ("mh_prob_steps", f64 * 3), ("num_chains", i32), ("thin", i32), ("num_cuts", i32), ("dispersed_starts", i32),
                ("change_any_node", i32), ("sample_k", i32), ("sparse", i32), ("num_warm_start", i32), ("factor_orders", i32), ("use_missing_data", i32),
                ("missing_indicators", i32), ("s_sq_y", i32), ("sig_sq_est", f64), ("has_seed", i32), ("seed", i32), ("cov_prior_vec", ptr),
                ("num_interaction_groups", i32), ("interaction_group_starts", ptr), ("interaction_columns", ptr), ("keep_leaf_y_avg", i32)]


class CvOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("num_trees_cvs", ptr), ("num_num_trees_cvs", i32), ("k_cvs", ptr), ("num_k_cvs", i32), ("nu_cvs", ptr), ("q_cvs", ptr),
                ("num_nu_q_cvs", i32), ("alpha_cvs", ptr), ("num_alpha_cvs", i32), ("num_cuts_cvs", ptr), ("num_num_cuts_cvs", i32), ("folds", ptr),
                ("num_folds", i32), ("search", i32), ("search_budget", i32), ("loss", i32), ("prob_rule", f64), ("cv_chain_share", f64), ("share_models", i32)]


class MulticlassOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("method", i32), ("class_order", ptr), ("num_class_order", i32), ("reference_class", i32), ("gamma_variance", f64),
                ("phi_df", f64), ("phi_scale", f64), ("num_mc", i32)]


for name in ("bart_table_new", "bart_results_values", "bart_results_name"):
    getattr(lib, name).restype = ptr
lib.bart_last_error.restype = c.c_char_p
lib.bart_results_length.restype = c.c_int64
Progress = c.CFUNCTYPE(c.c_int, f64, ptr)
kept = []  # what the library reads later


def check(status):
    if status != 0:
        raise RuntimeError(lib.bart_last_error().decode())


def refused(status, *words):
    assert status == 1, status
    assert all(w in lib.bart_last_error().decode() for w in words), lib.bart_last_error()


def array(kind, values):
    kept.append((kind * len(values))(*values))
    return c.cast(kept[-1], ptr)


def table_of(columns, n):
    t = ptr(lib.bart_table_new(n))
    for name, values in columns.items():
        if any(isinstance(v, str) for v in values):
            levels = sorted({v for v in values if isinstance(v, str)})
            codes = [levels.index(v) if isinstance(v, str) else -1 for v in values]
            check(lib.bart_table_add_factor(t, name.encode(), array(i32, codes[:n]), (c.c_char_p * len(levels))(*[l.encode() for l in levels]), len(levels)))
        else:
            check(lib.bart_table_add_numbers(t, name.encode(), array(f64, values[:n])))
    return t


def results(r):
    out = {}
    for i in range(lib.bart_results_count(r)):
        values = c.cast(ptr(lib.bart_results_values(r, i)), c.POINTER(f64))
        out[c.string_at(lib.bart_results_name(r, i)).decode()] = values[:lib.bart_results_length(r, i)]
    return out


def text_of(f, *args):
    size = c.c_size_t()
    check(f(*args, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(f(*args, buffer, c.byref(size)))
    return buffer.value.decode()


expected = {}
for kind in ("regression", "classification", "multiclass"):
    for row in (reference / "studies" / f"{kind}.txt").read_text().splitlines():
        name, *numbers = row.split(" ")
        expected[kind, name] = [float(v) for v in numbers]
texts, name = {}, None
for row in (reference / "studies" / "messages.txt").read_text().splitlines():
    if row.startswith("== "):
        name = row[3:]
        texts[name] = []
    else:
        texts[name].append(row)
compared = set()


def same(kind, name, values, tolerance=0.0):
    want = expected[kind, name]
    compared.add((kind, name))
    assert len(want) == len(values), (kind, name, len(want), len(values))
    for i, (a, b) in enumerate(zip(want, values)):
        assert a == b or (math.isnan(a) and math.isnan(b)) or abs(a - b) <= tolerance * abs(a), (kind, name, i, a, b)


def same_text(name, text):
    compared.add(name)
    assert text.rstrip("\n").split("\n") == texts[name], (name, text, texts[name])


def options_of(kind):
    o = Options()
    lib.bart_options_default(c.byref(o), c.c_size_t(c.sizeof(o)))
    o.num_trees, o.num_burn_in, o.num_samples, o.num_chains, o.has_seed = 10, 50, 100, 2, 1
    o.seed = {"regression": 11, "classification": 12, "multiclass": 7}[kind]
    if kind == "classification":
        o.classification = o.use_missing_data = o.missing_indicators = 1
    return o


def cv_options(**given):
    cv = CvOptions()
    lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
    for key, value in given.items():
        if isinstance(value, list):
            setattr(cv, key, array(i32 if key in ("num_trees_cvs", "num_cuts_cvs", "folds") else f64, value))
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
    cases = {"cv": {}, "cv_more": dict(more, cv_chain_share=0.5, loss=0 if regression else 1), "random": dict(search=1, search_budget=6),
             "halving": dict(search=2, search_budget=6), "bayesopt": dict(search=3, search_budget=6)}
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
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(search_budget=3)), 1, None, None, c.byref(model), None), "search_budget")
    refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(num_folds=1)), 1, None, None, c.byref(model), None), "num_folds")
    if not regression:
        refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(nu_cvs=[3.0], q_cvs=[0.9])), 1, None, None, c.byref(model), None), "regression only")
    assert lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv_options(**grid)), 1, Progress(lambda share, user: 1), None, c.byref(model), None) == 3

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
refused(lib.bart_fit_multiclass_cv(data, y, names, 3, c.byref(o), None, c.byref(cv_options(search=1)), 1, None, None, c.byref(model), None), "grid")

for name in texts:
    if name.startswith("permutations."):
        B, alpha = name.split(".", 1)[1].split("_")
        same_text(name, text_of(lib.bart_permutations_warning, int(B), f64(float(alpha))))
assert text_of(lib.bart_permutations_warning, 19, f64(0.05)) == ""
left = (set(expected) | set(texts)) - compared
assert not left, left
print(f"{len(compared)} results and texts are as in R")
