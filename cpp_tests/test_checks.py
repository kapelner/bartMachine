"""The functions of the C interface added in 2.3.0 for the assumptions about the noise, the list of R's summary(), tidy() and glance(), and the messages of the
models with additions to the sampler, against bindings/reference/checks (what R gives, make_checks_reference.R), with nothing but ctypes:
python3 test_checks.py <library> <bindings/reference>. Every number is compared bit for bit but the p-values of R's shapiro.test() and t.test() and their
statistics (1e-9)."""
import csv

from c_interface import *

lib.bart_assumption_test_name.restype = lib.bart_assumption_test_structure.restype = c.c_char_p
Progress = c.CFUNCTYPE(c.c_int, f64, ptr)
FROM_R = ("normality_p_val", "zero_mean_p_val")
folder = reference / "checks"


class BcfOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("num_effect_trees", i32), ("effect_alpha", f64), ("effect_beta", f64), ("effect_k", f64), ("propensity_scores", ptr),
                ("overlap_chisq", i32), ("overlap_cut", f64), ("exclude_flagged", i32), ("conf_level", f64)]


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def data_of(path):
    rows = list(csv.DictReader(open(path)))
    return {name: [math.nan if r[name] == "" else r[name] if name in ("group", "g") or (name == "y" and not r[name][0].isdigit() and r[name][0] != "-")
                   else float(r[name]) for r in rows] for name in rows[0]}


compared = set()


def same(want, name, got, tolerances={}):
    """Every result `name`.<what> of the reference is in got, and nothing else is but `extra`"""
    expected = {key[len(name) + 1:]: v for key, v in want.items() if key.startswith(name + ".")}
    assert expected, name
    for what, numbers in expected.items():
        assert what in got, (name, what, list(got))
        difference = differs(numbers, got[what], tolerances.get(what, 1e-9 if what in FROM_R else 0.0))
        assert difference is None, (name, what, difference)
        compared.add((id(want), name + "." + what))
    return set(got) - set(expected)


def fit(table, y, **given):
    model = ptr()
    o = options_default(**{**dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1), **given})
    check(lib.bart_fit(table, array(f64, y), c.byref(o), 2, None, None, c.byref(model)))
    return model


def loaded(model):
    size = c.c_size_t()
    check(lib.bart_serialize(model, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(lib.bart_serialize(model, buffer, c.byref(size)))
    out = ptr()
    check(lib.bart_deserialize(buffer.raw, size, c.byref(out)))
    return out


def summary_and_broom(want, model, regression):
    """summary(), and glance() and tidy() made of it as bart.h says"""
    s = call(lib.bart_summary_values, model, f64(0.5))
    assert same(want, "summary", s) == {"time_to_build", "num_cores"} and s["time_to_build"][0] >= 0
    from_file = loaded(model)
    s_loaded = call(lib.bart_summary_values, from_file, f64(0.5))
    assert same(want, "summary_loaded", s_loaded) <= {"time_to_build", "num_cores"} and math.isnan(s_loaded["time_to_build"][0])
    glance = {"nobs": s["n"], "num_predictors": s["p"], **{k: s[k] for k in ("num_trees", "num_samples", "num_chains", "rhat")}}
    glance.update({"sigma": [math.sqrt(s["sigsq_mean"][0])], "rmse": s["rmse"], "r.squared": s["PseudoRsq"]} if regression
                  else {"misclassification_error": s["misclassification_error"]})
    assert same(want, "glance", glance) == set()
    G, p = lib.bart_num_samples(model), lib.bart_num_features(model)
    for name, trees in (("tidy", 0), ("tidy_trees", 1)):
        shares, counts = (f64 * p)(), (i32 * (G * p))()
        check(lib.bart_inclusion_shares(model, trees, shares))
        check(lib.bart_inclusion_counts(model, trees, counts))
        term = sorted(range(p), key=lambda j: -shares[j])
        same(want, name, {"term": term, "inclusion_proportion": [shares[j] for j in term], "count": [sum(counts[G * j:G * (j + 1)]) for j in term]})
    refused(lib.bart_summary_values(model, f64(1), c.byref(ptr())), "prob_rule")


def summary_with_errors(summary, errors):
    held_out = ptr()
    check(errors(c.byref(held_out)))
    out = text_of(lib.bart_summary_with_held_out, summary.encode(), held_out)
    lib.bart_results_free(held_out)
    return out


def held_out(want, model, table, y, folder):
    """the held-out errors at the rows of the table with the response in reverse order, and R's text with them"""
    reverse = array(f64, y[::-1])
    for threads in (1, 3):
        assert same(want, "errors", call(lib.bart_held_out_errors, model, table, reverse, f64(0.5), threads)) == set()
    text = summary_with_errors(text_of(lib.bart_summary, model, None, None, f64(0.5)),
                               lambda out: lib.bart_held_out_errors(model, table, reverse, f64(0.5), 2, out))
    r = open(reference / folder / "summary_held_out.txt").read()
    build = lambda t: [line for line in t.splitlines() if not line.startswith(("built in", "bartMachine v"))]
    assert build(text) == build(r), (text, r)
    refused(lib.bart_held_out_errors(model, table, array(f64, [math.nan] * len(y)), f64(0.5), 1, c.byref(ptr())), "missing")


# regression: the checks
want = numbers_in(folder / "regression.txt")
columns = data_of(reference / "regression" / "data.csv")
y = columns.pop("y")
n = len(y)
data = table_of(columns, n)
seed3, seed4 = array(i32, [3]), array(i32, [4])
model = fit(data, y, seed=11)


def homoskedasticity(model, table, folds=0, tests=(), threads=2, progress=None):
    return call(lib.bart_check_homoskedasticity, model, table, array(i32, tests) if tests else None, len(tests), folds, 19, 5, seed3, threads, progress, None)


for threads in (1, 3):
    shares = []
    report = Progress(lambda share, user: shares.append(share) or 0)
    got = homoskedasticity(model, data, threads=threads, progress=report)
    assert same(want, "homoskedasticity", got) == {"fitted"}
    assert all(abs(a - b - e) < 1e-12 for a, b, e in zip(y, got["fitted"], got["residuals"]))
    assert same(want, "homoskedasticity_folds", homoskedasticity(model, data, folds=4, threads=threads, progress=report)) == {"fitted"}
    assert shares and all(0 <= s <= 1 + 1e-12 for s in shares)
# the tests asked for, in the order of the enum; the columns of the table in another order
some = homoskedasticity(model, table_of(dict(reversed(columns.items())), n), tests=(2, 0))
assert some["test"] == [0, 2] and some["p_value"] == [want["homoskedasticity.p_value"][i] for i in (0, 2)]
assert same(want, "homoskedasticity_chains", homoskedasticity(fit(data, y, seed=11, num_chains=0), data, folds=4, tests=(1,))) == {"fitted"}
with_missing = table_of({k: v for k, v in data_of(reference / "classification" / "data.csv").items() if k != "y"}, len(want["y_missing"]))
missing_model = fit(with_missing, want["y_missing"], seed=12, use_missing_data=1, missing_indicators=1)
assert same(want, "homoskedasticity_missing", homoskedasticity(missing_model, with_missing)) == {"fitted"}

order, coordinates = array(f64, want["order"]), array(f64, columns["x1"] + columns["x2"])
# codes with a gap: only their order matters
group = array(i32, [{"blue": 0, "green": 3, "red": 7}[g] for g in columns["group"]])


def independence(tests=(), max_lag=0, k=8, order=order, group=group, coordinates=coordinates, model=model, threads=2):
    return (model, order, group, coordinates, 2, array(i32, tests) if tests else None, len(tests), max_lag, k, 99, 19, 5, seed4, threads, None, None)


for threads in (1, 3):
    assert same(want, "independence", call(lib.bart_check_independence, *independence(threads=threads))) == set()
assert same(want, "independence_some", call(lib.bart_check_independence, *independence((8, 3), 3, 4))) == set()
got = call(lib.bart_check_independence, *independence(order=None, coordinates=None))
assert got["test"] == [6, 7] and got["p_value"] == want["independence.p_value"][3:5]
assert same(want, "normality", call(lib.bart_check_error_normality, model), {"statistic": 1e-9, "p_value": 1e-9}) == set()

names = [lib.bart_assumption_test_name(i) for i in range(-1, 13)]
assert names == [None, b"breusch_pagan", b"white", b"bart", b"ljung_box", b"durbin_watson", b"bart_order", b"groups", b"bart_groups", b"morans_i",
                 b"bart_coordinates", b"shapiro_wilk", b"t_test_mean_zero", None]
assert [lib.bart_assumption_test_structure(i) for i in (0, 3, 7, 9, 12)] == [b"", b"order", b"groups", b"coordinates", None]

# what is refused, and a check that is stopped
none = c.byref(ptr())
from_file = loaded(model)
refused(lib.bart_check_homoskedasticity(from_file, data, None, 0, 0, 19, 5, seed3, 1, None, None, none), "loaded model")
refused(lib.bart_check_homoskedasticity(model, data, array(i32, [3]), 1, 0, 19, 5, seed3, 1, None, None, none), "ljung_box")
refused(lib.bart_check_homoskedasticity(model, data, None, 0, 1, 19, 5, seed3, 1, None, None, none), "num_folds")
refused(lib.bart_check_homoskedasticity(model, table_of(columns, 9), None, 0, 0, 19, 5, seed3, 1, None, None, none), "rows")
refused(lib.bart_check_independence(*independence(order=None, group=None, coordinates=None), none), "structure")
refused(lib.bart_check_independence(*independence((3,), order=None), none), "ljung_box", "order")
refused(lib.bart_check_independence(*independence(group=array(i32, [0] * n)), none), "two groups")
refused(lib.bart_check_independence(*independence(group=array(i32, [-1] + [0, 1] * (n // 2))), none), "missing")
refused(lib.bart_check_independence(*independence(order=array(f64, [math.nan] * n)), none), "missing")
refused(lib.bart_check_independence(*independence(k=n), none), "k_neighbors")
refused(lib.bart_check_error_normality(from_file, none), "loaded model")
assert lib.bart_check_homoskedasticity(model, data, None, 0, 0, 19, 5, seed3, 1, Progress(lambda share, user: 1), None, none) == 3

summary_and_broom(want, model, True)
assert call(lib.bart_summary_values, fit(data, y, seed=11, sig_sq_est=2.7), f64(0.5))["sig_sq_est"] == [2.7]
held_out(want, model, data, y, "regression")
# the sampling error of the mean prediction, where there is none: the reasons that R gives (its numbers are in the references)
for m, reason in ((fit(data, y, seed=11, num_chains=1), "one chain cannot show it: see num_chains"), (loaded(model), "a loaded model has no training data"),
                  (fit(data, y, seed=11, num_samples=4), "too few draws per chain")):
    assert math.isnan(call(lib.bart_summary_values, m, f64(0.5))["sampling_error"][0]), reason
    assert f"\nsampling error of the mean prediction: NA ({reason}) \n" in text_of(lib.bart_summary, m, None, None, f64(0.5)), reason
assert len(compared) == len(want) - 2  # y_missing and order are given

# classification
want = numbers_in(folder / "classification.txt")
columns = data_of(reference / "classification" / "data.csv")
y = columns.pop("y")
data = table_of(columns, len(y))
model = fit(data, y, seed=12, classification=1, use_missing_data=1, missing_indicators=1)
summary_and_broom(want, model, False)
held_out(want, model, data, y, "classification")
refused(lib.bart_held_out_errors(model, data, array(f64, [2.0] * len(y)), f64(0.5), 1, c.byref(ptr())), "0 or 1")
refused(lib.bart_check_homoskedasticity(model, data, None, 0, 0, 19, 5, seed3, 1, None, None, none), "regression")
refused(lib.bart_check_independence(*independence(model=model), none), "regression")
refused(lib.bart_check_error_normality(model, none), "regression")

# multiclass
want = numbers_in(folder / "multiclass.txt")
columns = data_of(reference / "multiclass" / "data.csv")
labels = ["hi", "lo", "mid"]
code_list = [labels.index(v) for v in columns.pop("y")]
codes = array(i32, code_list)
data = table_of(columns, 90)
o = options_default(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7)
for code, method in enumerate(("sequential", "probit_independent", "probit")):
    mo = MulticlassOptions()
    lib.bart_multiclass_options_default(c.byref(mo), c.c_size_t(c.sizeof(mo)))
    mo.method = code
    if method == "sequential":
        mo.class_order, mo.num_class_order = array(i32, [1, 2, 0]), 3
    if method == "probit":
        mo.reference_class = 1
    m = ptr()
    check(lib.bart_fit_multiclass(data, codes, (c.c_char_p * 3)(b"hi", b"lo", b"mid"), 3, c.byref(o), c.byref(mo), 2, None, None, c.byref(m)))
    assert same(want, f"summary_{method}", call(lib.bart_multiclass_summary_values, m)) == {"time_to_build"}
    got = call(lib.bart_multiclass_held_out_errors, m, data, array(i32, code_list[::-1]), 2)
    assert same(want, f"errors_{method}", got) == set()
    text = summary_with_errors(text_of(lib.bart_multiclass_summary, m), lambda out: lib.bart_multiclass_held_out_errors(m, data, codes, 2, out))
    assert "held-out statistics (n = 90):\n misclassification error = " in text and "held-out error:" not in text
    # importance, the permutation test and partial dependence
    p, figure = lib.bart_multiclass_num_features(m), ptr()
    lib.bart_multiclass_feature_name.restype = c.c_char_p
    features = (c.c_char_p * p)(*[lib.bart_multiclass_feature_name(m, j) for j in range(p)])
    for name, trees in (("importance", 0), ("importance_trees", 1)):
        got = call(lib.bart_multiclass_inclusion, m, trees)
        F = len(got["forest_class"])
        term = sorted(range(p), key=lambda j: -got["mean"][j])
        assert same(want, f"{name}_{method}", {"term": term, "mean": [got["mean"][j] for j in term],
                                               "by_forest": [v for j in term for v in got["by_forest"][F * j:F * (j + 1)]]}) == set()
        assert got["forest_class"] == {"sequential": [1, 2], "probit_independent": [0, 1, 2], "probit": [0, 2]}[method]
    check(lib.bart_plot_multiclass_var_importance(features, array(f64, got["mean"]), p, 0, c.byref(figure)))
    assert "average over the forests" in text_of(lib.bart_figure_json, figure)
    class_names = (c.c_char_p * 3)(b"hi", b"lo", b"mid")
    for name, columns_permuted in (("test_g", [list(columns).index("g")]), ("test_all", [])):
        for threads in (1, 2):
            fitted, permuted, p_value, shares = f64(), (f64 * 7)(), f64(), []
            check(lib.bart_multiclass_permutation_test(data, codes, class_names, 3, c.byref(o), c.byref(mo), array(i32, columns_permuted) if columns_permuted else None,
                                                       len(columns_permuted), 7, threads, Progress(lambda share, user: shares.append(share) or 0), None,
                                                       c.byref(fitted), permuted, c.byref(p_value)))
            assert same(want, f"{name}_{method}", {"fit": [fitted.value], "permuted_fits": permuted[:], "p_value": [p_value.value]}) == set()
            assert shares == sorted(shares) and shares[-1] == 1 and len(shares) > 7
    check(lib.bart_plot_multiclass_permutation_test(fitted, permuted, 7, p_value, b"title", c.byref(figure)))
    assert "Null Samples of Multiclass Brier Scores" in text_of(lib.bart_figure_json, figure)
    values = array(f64, want[f"pd_{method}.values"])
    averages = (f64 * (3 * 100 * 3))()
    for threads in (1, 2):
        check(lib.bart_multiclass_partial_dependence(m, data, 0, values, 3, threads, averages))
        assert same(want, f"pd_{method}", {"values": want[f"pd_{method}.values"], "draws": averages[:]}) == set()
    check(lib.bart_plot_multiclass_partial_dependence(values, 3, averages, 100, class_names, 3, f64(0.95), b"x1", c.byref(figure)))
    description = text_of(lib.bart_figure_json, figure)
    assert description.count("class probability") == 3 and all(f'"title":"{label}"' in description.replace(": ", ":") for label in labels), description[:300]
    refused(lib.bart_multiclass_partial_dependence(m, data, p, values, 3, 1, averages), "feature")
    refused(lib.bart_multiclass_permutation_test(data, codes, class_names, 3, c.byref(o), c.byref(mo), array(i32, [9]), 1, 7, 1, None, None, None, None, None), "column")
    assert lib.bart_multiclass_permutation_test(data, codes, class_names, 3, c.byref(o), c.byref(mo), None, 0, 7, 1, Progress(lambda share, user: 1), None, None, None, None) == 3

# the additions to the sampler: the list of summary(), and what R prints before it samples
want, texts = numbers_in(folder / "extended.txt"), texts_in(folder / "messages.txt")
columns = data_of(reference / "wrappers" / "data.csv")
data = table_of({k: columns[k] for k in ("x1", "x2", "g")}, len(columns["y"]))
level = [0 if v <= 0.8 else 1 if v <= 1.6 else 2 for v in columns["y"]]
linear = c.cast((c.c_char_p * 1)(b"x2"), ptr)
log_time = [float(v) for v in (reference / "extended" / "censored_response.txt").read_text().split()[1:]]
for name, y, given in (("mixed", columns["y"], dict(linear_covariates=linear, num_linear_covariates=1, random_intercepts=b"g")),
                       ("mixed_class", columns["event"], dict(random_intercepts=b"g")),
                       ("censored", log_time, dict(y_upper=array(f64, [math.inf if e == 0 else v for v, e in zip(log_time, columns["event"])]))),
                       ("ordinal", None, dict(linear_covariates=linear, num_linear_covariates=1)),
                       ("heteroskedastic", columns["y"], dict(heteroskedastic=1, num_variance_trees=5)),
                       ("of_log", columns["time"], {})):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    for key, value in given.items():
        setattr(e, key, value)
    o.classification = name == "mixed_class"
    o.response_transform = int(name == "of_log")
    m = ptr()
    if y is None:
        check(lib.bart_fit_ordinal(data, array(i32, level), (c.c_char_p * 3)(b"low", b"mid", b"high"), 3, c.byref(o), c.byref(e), 2, None, None, c.byref(m)))
    else:
        check(lib.bart_fit_extended(data, array(f64, y), None, c.byref(o), c.byref(e), 2, None, None, c.byref(m)))
    reverse = array(f64, (level if y is None else y)[::-1])
    if name == "ordinal":
        assert "sampling error" not in text_of(lib.bart_extended_summary, m) and "sampling_error" not in call(lib.bart_extended_summary_values, m)
    if name != "ordinal":  # the rhat of the summary is the largest of f(x), with its linear part and random intercepts, of the diagnostics
        d = call(lib.bart_extended_convergence_diagnostics, m, data, 50, None, f64(1.01), f64(0.1), f64(0.5), f64(1.96), 2)
        of_f = max(v for v, q in zip(d["rhat"], d["quantity"]) if q == 3)
        assert call(lib.bart_extended_summary_values, m)["rhat"] == [of_f], (name, of_f)
        assert f"split R-hat for f(x), largest of 50 training rows: {of_f:.3f} (2 chains)" in text_of(lib.bart_extended_summary, m), name
    # k_fold_cv() refuses all but ordinal, heteroskedastic and of_log: the text names it only there
    size = c.c_size_t()
    check(lib.bart_extended_serialize(m, None, c.byref(size)))
    file = c.create_string_buffer(size.value)
    check(lib.bart_extended_serialize(m, file, c.byref(size)))
    loaded = ptr()
    check(lib.bart_extended_deserialize(file, size, c.byref(loaded)))
    both = "can predict better or worse:\n  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.\n"
    ends = {"censored": "can predict better or worse.\n", "ordinal": both, "heteroskedastic": both, "of_log": both}
    for model in (m, loaded):
        trees, d = ptr(), ptr()
        check(lib.bart_extended_trees(model, c.byref(trees)))
        check(lib.bart_convergence_diagnostics(trees, None, 0, None, f64(1.0), f64(0.1), f64(0.5), f64(1.96), 2, c.byref(d)))
        said = text_of(lib.bart_convergence_text, d, 10)
        assert said.endswith(ends.get(name, "can predict better or worse:\n  compare settings by their held-out error (test data), not by R-hat.\n")), (name, said)
        assert name != "censored" or "held-out" not in said, said
    if name == "censored":
        refused(lib.bart_extended_held_out_errors(m, data, reverse, 1, c.byref(ptr())), "censored")
        text = text_of(lib.bart_extended_summary, m)  # so neither its R-hat line nor another points to that error
        assert "> 1.01, common for BART: see bart_machine_convergence_diagnostics() \n" in text and "held-out" not in text, text
        assert "\nsampling error of the mean prediction: NA (the variance of a censored response is not known) \n" in text, text
    else:
        assert same(want, f"errors_{name}", call(lib.bart_extended_held_out_errors, m, data, reverse, 2)) == ({"unreliable_means"} if name == "of_log" else set())
        text = summary_with_errors(text_of(lib.bart_extended_summary, m), lambda out: lib.bart_extended_held_out_errors(m, data, reverse, 2, out))
        assert ("held-out statistics (n = 80, on the scale of y):" if name == "of_log" else "held-out statistics (n = 80):") in text, text
    if name == "of_log":
        continue
    assert same(want, f"summary_{name}", call(lib.bart_extended_summary_values, m)) == {"time_to_build", "num_cores"}, name
    said = text_of(lib.bart_extended_fit_messages, data, c.byref(o), c.byref(e), int(y is None), None, 0)
    assert said.rstrip("\n").split("\n") == texts[name], (name, said, texts[name])
    trees = ptr()
    check(lib.bart_extended_trees(m, c.byref(trees)))
    if name in ("mixed", "censored", "heteroskedastic"):  # as in R, of the whole model's residuals
        assert same(want, f"normality_{name}", call(lib.bart_check_error_normality, trees), {"statistic": 1e-9, "p_value": 1e-9, "residuals": 1e-12}) == set()
        refused(lib.bart_check_independence(*independence(model=trees), none), "linear part")
    if name == "mixed":
        said = text_of(lib.bart_extended_fit_messages, data, c.byref(o), c.byref(e), 0, None, 1)
        assert "integer" in said
# the messages of the other kinds of response, and of the options that have one
for name, ordinal, integer, options, given in (("interval", 0, 0, {}, dict(linear_covariates=linear, num_linear_covariates=1, y_upper=array(f64, columns["y"]))),
                                               ("ordinal_cloglog", 1, 0, {}, dict(ordinal_link=1)),
                                               ("mixed_options", 0, 1, dict(num_trees=7, dispersed_starts=1, thin=2, num_cuts=20, sig_sq_est=2.0, use_missing_data=1,
                                                                            missing_indicators=1), dict(random_intercepts=b"g"))):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    for key, value in given.items():
        setattr(e, key, value)
    said = text_of(lib.bart_extended_fit_messages, data, c.byref(options_default(**{**dict(num_trees=10), **options})), c.byref(e), ordinal, None, integer)
    assert said.rstrip("\n").split("\n") == texts[name], (name, said, texts[name])
assert set(texts) == {"mixed", "mixed_class", "censored", "ordinal", "heteroskedastic", "interval", "ordinal_cloglog", "mixed_options", "bcf"}
bo, b = Options(), BcfOptions()
lib.bart_bcf_options_default(c.byref(bo), c.c_size_t(c.sizeof(bo)), c.byref(b), c.c_size_t(c.sizeof(b)))
assert text_of(lib.bart_bcf_fit_messages, c.byref(b)).rstrip("\n").split("\n") == texts["bcf"]
b.propensity_scores = array(f64, [0.5])
assert text_of(lib.bart_bcf_fit_messages, c.byref(b)) == "" and numbers_in(folder / "causal.txt")["bcf_given_message_lines"] == [0]

# tidy() of a causal model, from its file
want = numbers_in(folder / "causal.txt")
causal = ptr()
check(lib.bart_wrapper_load(str(reference / "wrappers" / "causal.bart").encode(), c.byref(causal)))
s = call(lib.bart_wrapper_summary, causal)
rows = [v for draws in zip(s["ate_draws"], s["att_draws"], s["atc_draws"]) for v in draws]
for name, conf_level in (("tidy", 0.95), ("tidy_80", 0.8)):
    out = (f64 * 12)()
    check(lib.bart_summarize_draws(array(f64, rows), 3, 100, f64(conf_level), out))
    same(want, name, {"estimate": out[:3], "std.error": out[3:6], "conf.low": out[6:9], "conf.high": out[9:], "n": s["num_averaged"]})
# and of a causal forest that leaves flagged units out: its ATE is that of averaged_ate_draws, not of ate_draws
bo.num_trees, bo.num_burn_in, bo.num_samples, bo.num_chains, bo.has_seed, bo.seed = 10, 50, 100, 2, 1, 7
b.num_effect_trees, b.overlap_cut, b.exclude_flagged, b.propensity_scores = 5, 0.1, 1, array(f64, [0.3 + 0.4 * v for v in columns["x1"]])
forest = ptr()
check(lib.bart_fit_bcf(data, array(f64, columns["treatment"]), array(f64, columns["y"]), c.byref(bo), c.byref(b), 2, None, None, c.byref(forest)))
s = call(lib.bart_bcf_results, forest)
assert s["num_flagged"] == want["forest.num_flagged"] and 0 < s["num_flagged"][0] < len(columns["y"]) and s["averaged_ate_draws"] != s["ate_draws"]
rows_forest = [v for draws in zip(s["averaged_ate_draws"], s["att_draws"], s["atc_draws"]) for v in draws]
for name, conf_level in (("forest", 0.95), ("forest_80", 0.8)):
    check(lib.bart_summarize_draws(array(f64, rows_forest), 3, 100, f64(conf_level), out))
    same(want, name, {"num_flagged": s["num_flagged"], "estimate": out[:3], "std.error": out[3:6], "conf.low": out[6:9], "conf.high": out[9:], "n": s["num_averaged"]})
refused(lib.bart_summarize_draws(None, 3, 100, f64(0.5), out), "no draws")
refused(lib.bart_summarize_draws(array(f64, rows), 3, 100, f64(1.5), out), "conf_level")

info = dict(line.split("=", 1) for line in text_of(lib.bart_build_info).splitlines())
lib.bart_version.restype = c.c_char_p
assert list(info) == ["version", "compiler", "openmp", "kernels", "fast_math"] and info["version"] == lib.bart_version().decode() and info["fast_math"] == "false"
# the summary names the threads that the engine used: one without OpenMP, whatever it was given. The number of chains follows the number given, with and without it,
# so that the results are the same, and the summary shows it where the two differ
o = options_default(num_trees=5, num_burn_in=20, num_samples=30, has_seed=1, seed=3)
three = ptr()
check(lib.bart_fit(data, array(f64, columns["y"]), c.byref(o), 3, None, None, c.byref(three)))
cores = 3 if info["openmp"] == "true" else 1
assert (" on 3 cores, 5 trees," if cores == 3 else " on 1 core, 3 chains, 5 trees,") in text_of(lib.bart_summary, three, None, None, f64(0.5))
s = call(lib.bart_summary_values, three, f64(0.5))
assert s["num_cores"] == [cores] and s["num_chains"] == [3], (s["num_cores"], s["num_chains"])
print("ok")
