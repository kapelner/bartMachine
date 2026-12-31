"""What the C interface does with many ordinal models (bart_ordinal_k_fold_cv() and the functions after it in bart.h), against bindings/reference/ordinal (what R gives,
make_ordinal_reference.R): every number bit for bit, with nothing but ctypes: python3 test_ordinal.py <library> <bindings/reference>"""
import csv

from c_interface import *


class ExtendedOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("linear_covariates", ptr), ("num_linear_covariates", i32), ("random_intercepts", c.c_char_p), ("y_upper", ptr),
                ("heteroskedastic", i32), ("num_variance_trees", i32), ("ordinal_link", i32), ("prob_rule", f64)]


RPS = 3
folder = reference / "ordinal"
texts = texts_in(folder / "messages.txt")
rows = list(csv.DictReader(open(reference / "wrappers" / "data.csv")))
n = len(rows)
columns = {"x1": [float(r["x1"]) for r in rows], "x2": [float(r["x2"]) for r in rows], "g": [r["g"] for r in rows]}
data, nine = table_of(columns, n), table_of({name: values[:9] for name, values in columns.items()}, 9)
level = array(i32, [0 if float(r["y"]) <= 0.8 else 1 if float(r["y"]) <= 1.6 else 2 for r in rows])
labels = (c.c_char_p * 3)(b"low", b"mid", b"high")
quiet = Progress(lambda share, user: 0)
num_compared, failures = 0, []


def same(name, wanted, values):
    global num_compared
    num_compared += 1
    found = differs(wanted, values)
    if found is not None:
        failures.append((name, found))


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def compare(name, e):
    want = numbers_in(folder / f"{name}.txt")
    o = options_default(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7)
    given = (data, level, labels, 3, c.byref(o), c.byref(e))
    size = c.c_size_t()
    check(lib.bart_ordinal_feature_names_of(data, c.byref(o), c.byref(e), None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(lib.bart_ordinal_feature_names_of(data, c.byref(o), c.byref(e), buffer, c.byref(size)))
    features = buffer.raw.decode().split("\0")[:-1]
    assert features == (["x1"] if name == "mixed" else ["x1", "x2", "g_a", "g_b", "g_c"]), features

    for threads in (1, 2):
        got = call(lib.bart_ordinal_k_fold_cv, *given, None, None, 3, RPS, threads, quiet, None)
        for what in ("phat", "y_hat", "folds", "confusion_matrix", "misclassification_error", "ranked_probability_score", "brier_score", "log_loss"):
            same(f"{name}: k_fold.{what}", want["k_fold." + what], got[what])
        assert got["best"] == [0] and got["oos_error"] == got["ranked_probability_score"]

    cv = CvOptions()
    lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
    cv.loss, cv.num_folds = RPS, 3
    cv.num_trees_cvs, cv.num_num_trees_cvs = array(i32, [5, 10]), 2
    if name != "cloglog":
        cv.k_cvs, cv.num_k_cvs = array(f64, [1, 2]), 2

    def tuned(what, messages=None):
        model, stats, shares = ptr(), ptr(), []
        if messages is not None:
            said = text_of(lib.bart_ordinal_cv_messages, c.byref(o), c.byref(e), c.byref(cv), None)
        check(lib.bart_fit_ordinal_cv(*given, c.byref(cv), 2, Progress(lambda share, user: shares.append(share) or 0), None, c.byref(model), c.byref(stats)))
        assert shares == sorted(shares) and 0 <= shares[0] and shares[-1] <= 1
        if messages is not None:
            said += text_of(lib.bart_ordinal_cv_messages, c.byref(o), c.byref(e), c.byref(cv), stats)
            assert said.split("\n")[:-1] == texts[messages], (messages, said, texts[messages])
        got = results(stats)
        got["prediction"] = call(lib.bart_extended_predict, model, nine, f64(0.95), 0, 2)["class_probs"]
        for key in want:
            if key.startswith(what + "."):
                same(f"{name}: {key}", want[key], got[key[len(what) + 1:]])
        lib.bart_results_free(stats)
        lib.bart_extended_free(model)

    tuned("cv", name + ".cv")
    for method, number in (("random", 1), ("halving", 2), ("bayesopt", 3)):
        cv.search, cv.search_budget = number, 4
        tuned(method)
    cv.alpha_cvs, cv.num_alpha_cvs, cv.num_cuts_cvs, cv.num_num_cuts_cvs = array(f64, [0.95, 0.5]), 2, array(i32, [0, 20]), 2
    cv.search, cv.search_budget = 1, 3
    tuned("none", name + ".cv_random")
    cv.search, cv.search_budget, cv.loss, cv.cv_chain_share = 0, 0, 1, 0.5
    tuned("cv_more")
    cv.loss, cv.cv_chain_share, cv.alpha_cvs, cv.num_cuts_cvs = 3, 1, None, None
    cv.sparse_cvs, cv.num_sparse_cvs = array(i32, [1, 0]), 2
    if name != "cloglog":
        cv.sample_k_cvs, cv.num_sample_k_cvs = array(i32, [0, 1]), 2
    tuned("cv_flags", name + ".cv_flags")

    def test(what, tested, num_permutations=5, stop_alpha=math.nan):
        stop, fit, p, done, permuted = i32(), f64(), f64(), i32(), (f64 * num_permutations)()
        check(lib.bart_permutation_stop_after(f64(stop_alpha), num_permutations, c.byref(stop)))
        for threads in (1, 2):
            check(lib.bart_ordinal_permutation_test(*given, array(i32, tested) if tested else None, len(tested), num_permutations, stop, threads, quiet, None, c.byref(fit),
                                                    permuted, c.byref(done), c.byref(p)))
            same(f"{name}: test_{what}", want[f"test_{what}.fit"] + want[f"test_{what}.permuted_fits"] + want[f"test_{what}.p_value"],
                 [fit.value, *permuted[:done.value], p.value])
        figure = ptr()
        check(lib.bart_plot_ordinal_permutation_test(fit, permuted, done, p, b"title", c.byref(figure)))
        assert "Null Samples of Ranked Probability Scores" in text_of(lib.bart_figure_json, figure)
        lib.bart_figure_free(figure)

    test("x1", [0])
    test("all", [])
    test("stop", [0] if name == "mixed" else [0, 1], 19, 0.15)
    if name == "mixed":
        test("linear", [1])
        test("groups", [2])

    model = ptr()
    check(lib.bart_fit_ordinal(*given, 2, None, None, c.byref(model)))
    for what, feature in (("pd", 0), ("pd_linear", 1)):
        if what + ".values" in want:
            values = want[what + ".values"]
            for threads in (1, 2):
                got = call(lib.bart_ordinal_partial_dependence, model, data, feature, array(f64, values), len(values), threads)
                same(f"{name}: {what}.averages", want[what + ".averages"], got["averages"])
                same(f"{name}: {what}.latent", want[what + ".latent"], got["latent"])
            figure = ptr()
            check(lib.bart_plot_multiclass_partial_dependence(array(f64, values), len(values), array(f64, got["averages"]), 100, labels, 3, f64(0.95), b"x1", c.byref(figure)))
            lib.bart_figure_free(figure)
    refused(lib.bart_ordinal_partial_dependence(model, data, len(features) + (name == "mixed"), array(f64, [0.5]), 1, 1, c.byref(ptr())), "feature")
    lib.bart_extended_free(model)

    o.num_trees = 5
    for threads in (1, 2):
        same(f"{name}: inclusion", want["inclusion"], call(lib.bart_ordinal_replicate_inclusion, *given, 3, 0, threads, quiet, None)["inclusion"])
        got = call(lib.bart_ordinal_replicate_interactions, *given, 3, threads, quiet, None)
        same(f"{name}: interactions.mean", want["interactions.mean"], got["mean"])
        same(f"{name}: interactions.sd", want["interactions.sd"], got["sd"])
    same(f"{name}: inclusion_trees", want["inclusion_trees"], call(lib.bart_ordinal_replicate_inclusion, *given, 3, 1, 2, quiet, None)["inclusion"])
    o.num_trees = 10
    got = call(lib.bart_ordinal_select_variables, *given, 2, 19, 5, f64(0.05), 2, quiet, None)
    same(f"{name}: select.inclusion", want["select.inclusion"], got["inclusion"])
    same(f"{name}: select.chosen", want["select.chosen"], got["chosen"])
    assert len(got["local_cutoffs"]) == len(got["global_se_cutoffs"]) == len(features) and len(got["global_max_cutoff"]) == 1
    got = call(lib.bart_ordinal_select_variables_cv, *given, None, 3, 2, 19, 5, f64(0.05), 10, 2, quiet, None)
    for what in ("error_by_method", "best_method", "important_vars_cv"):
        same(f"{name}: selection.{what}", want["selection." + what], got[what])


def extended_options(**values):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    for key, value in values.items():
        setattr(e, key, value)
    return e


linear = (c.c_char_p * 1)(b"x2")
compare("plain", extended_options())
compare("mixed", extended_options(linear_covariates=c.cast(linear, ptr), num_linear_covariates=1, random_intercepts=b"g"))
compare("cloglog", extended_options(ordinal_link=1))

# refusals
o, e, r, m = options_default(num_trees=5, num_burn_in=5, num_samples=10, num_chains=1, has_seed=1, seed=7), extended_options(), ptr(), ptr()
given = (data, level, labels, 3, c.byref(o), c.byref(e))
refused(lib.bart_ordinal_k_fold_cv(*given, None, None, 1, RPS, 1, None, None, c.byref(r)), "num_folds")
refused(lib.bart_ordinal_k_fold_cv(*given, None, None, 3, 4, 1, None, None, c.byref(r)), "loss")
refused(lib.bart_ordinal_permutation_test(*given, array(i32, [3]), 1, 2, 0, 1, None, None, None, None, None, None), "no such column")
y = array(f64, [float(row["y"]) for row in rows])
refused(lib.bart_k_fold_cv(data, y, c.byref(o), None, None, 3, RPS, f64(0.5), 1, None, None, c.byref(r)), "ordinal")
cv = CvOptions()
lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
cv.loss = RPS
refused(lib.bart_fit_cv(data, y, c.byref(o), c.byref(cv), 1, None, None, c.byref(m), None), "ordinal")
cv.nu_cvs, cv.q_cvs, cv.num_nu_q_cvs = array(f64, [3]), array(f64, [0.9]), 1
refused(lib.bart_fit_ordinal_cv(*given, c.byref(cv), 1, None, None, c.byref(m), None), "regression only")
e.ordinal_link, cv.num_nu_q_cvs, cv.nu_cvs, cv.q_cvs, cv.k_cvs, cv.num_k_cvs = 1, 0, None, None, array(f64, [1, 2]), 2
refused(lib.bart_fit_ordinal_cv(*given, c.byref(cv), 1, None, None, c.byref(m), None), "k has no effect")
e.ordinal_link = 0
assert lib.bart_ordinal_k_fold_cv(*given, None, None, 3, RPS, 1, Progress(lambda share, user: 1), None, c.byref(r)) == 3
check(lib.bart_fit_ordinal_cv(*given, None, 2, None, None, c.byref(m), c.byref(r)))  # R's defaults
assert sorted(set(results(r)["k"])) == [0.5, 1, 2] and sorted(set(results(r)["num_trees"])) == [50, 200]
lib.bart_results_free(r)
lib.bart_extended_free(m)
for failure in failures:
    print(*failure, sep="\n  ")
if failures:
    sys.exit(f"{len(failures)} of {num_compared} results differ from R's")
print(f"{num_compared} results of ordinal models are as in R")
