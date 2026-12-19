"""Writes the reference models of multiclass classification (the three methods): python3 make_multiclass_reference.py <libbart.so>.
check_multiclass_in_r.R checks that R fits the same files and predicts the same numbers."""
import ctypes as c
import math
import random
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent / "multiclass"
lib = c.CDLL(sys.argv[1])
I, D = c.c_int32, c.c_double


class Options(c.Structure):
    _fields_ = ([("size", c.c_size_t)] + [(n, I) for n in ("classification", "num_trees", "num_burn_in", "num_samples")]
                + [(n, D) for n in ("alpha", "beta", "k", "q", "nu")] + [("mh_prob_steps", D * 3)]
                + [(n, I) for n in ("num_chains", "thin", "num_cuts", "dispersed_starts", "change_any_node", "sample_k", "sparse", "num_warm_start",
                                    "factor_orders", "use_missing_data", "missing_indicators", "s_sq_y")]
                + [("sig_sq_est", D), ("has_seed", I), ("seed", I), ("cov_prior_vec", c.POINTER(D)), ("num_interaction_groups", I),
                   ("interaction_group_starts", c.POINTER(I)), ("interaction_columns", c.POINTER(I))])


class WrapperOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("conf_level", D), ("added_weights", c.POINTER(D)), ("num_added_weights", I), ("binary", I),
                ("propensity", I), ("propensity_scores", c.POINTER(D)), ("overlap_chisq", I), ("overlap_cut", D), ("exclude_flagged", I),
                ("event_level", c.c_char_p), ("num_time_points", I), ("log_transform", I)]


lib.bart_table_new.restype = c.c_void_p
lib.bart_last_error.restype = lib.bart_version.restype = lib.bart_results_name.restype = c.c_char_p
lib.bart_results_values.restype = c.POINTER(D)
lib.bart_results_length.restype = c.c_int64
keep = []


def check(status):
    if status:
        raise RuntimeError(lib.bart_last_error().decode())


def text(v):
    # %.17g, which every language's parser reads back exactly (R's misreads some of Python's shortest decimals by 1 ulp)
    return "%.17g" % float(v)


def results(r):
    out = {}
    for i in range(lib.bart_results_count(r)):
        out[lib.bart_results_name(r, i).decode()] = lib.bart_results_values(r, i)[:lib.bart_results_length(r, i)]
    lib.bart_results_free(r)
    return out


class MulticlassOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("method", I), ("class_order", c.POINTER(I)), ("num_class_order", I), ("reference_class", I),
                ("gamma_variance", D), ("phi_df", D), ("phi_scale", D), ("num_mc", I)]


# 90 rows: x1, x2 (numbers), g (a factor with the levels a, b, c) and the class (the labels "lo", "mid", "hi"; sorted: hi, lo, mid)
random.seed(2027)
n = 90
x1 = [round(random.random(), 4) for _ in range(n)]
x2 = [round(random.random(), 4) for _ in range(n)]
g = [random.choice("abc") for _ in range(n)]
labels = ["hi", "lo", "mid"]


def label(a, b, h):
    u = [a + random.gauss(0, 0.2), b + 0.3 * (h == "c") + random.gauss(0, 0.2)]
    return "lo" if u[0] < 0.35 else ("mid" if u[1] < 0.6 else "hi")


y = [label(a, b, h) for a, b, h in zip(x1, x2, g)]
HERE.mkdir(exist_ok=True)
with open(HERE / "data.csv", "w", newline="\n") as f:
    f.write("x1,x2,g,y\n")
    for i in range(n):
        f.write(f"{text(x1[i])},{text(x2[i])},{g[i]},{y[i]}\n")
settings = {"num_trees": 10, "num_burn_in": 50, "num_samples": 100, "num_chains": 2, "seed": 7, "sparse": 1, "sample_k": -1}
(HERE / "options.txt").write_text("".join(f"{k}={v}\n" for k, v in settings.items())
                                  + "classes: hi, lo, mid (sorted), coded 0, 1, 2\nsequential: class_order lo, mid, hi\nprobit: reference_class lo\n",
                                  newline="\n")


def table(rows):
    k = len(rows)
    t = c.c_void_p(lib.bart_table_new(k))
    a, b = (D * k)(*[x1[i] for i in rows]), (D * k)(*[x2[i] for i in rows])
    codes = (I * k)(*["abc".index(g[i]) for i in rows])
    keep.extend([a, b, codes])
    check(lib.bart_table_add_numbers(t, b"x1", a))
    check(lib.bart_table_add_numbers(t, b"x2", b))
    check(lib.bart_table_add_factor(t, b"g", codes, (c.c_char_p * 3)(b"a", b"b", b"c"), 3))
    return t


X, first = table(range(n)), table(range(10))
o = Options()
lib.bart_options_default(c.byref(o), c.c_size_t(c.sizeof(Options)))
for k, v in settings.items():
    setattr(o, k, v)
o.has_seed = 1
codes = (I * n)(*[labels.index(v) for v in y])
for method, name in ((0, "sequential"), (1, "probit_independent"), (2, "probit")):
    mo = MulticlassOptions()
    lib.bart_multiclass_options_default(c.byref(mo), c.c_size_t(c.sizeof(MulticlassOptions)))
    mo.method = method
    order = (I * 3)(1, 2, 0)
    if method == 0:
        mo.class_order, mo.num_class_order = order, 3
    if method == 2:
        mo.reference_class = 1
    m = c.c_void_p()
    check(lib.bart_fit_multiclass(X, codes, (c.c_char_p * 3)(*[v.encode() for v in labels]), 3, c.byref(o), c.byref(mo), 1, None, None, c.byref(m)))
    check(lib.bart_multiclass_save(m, str(HERE / f"{name}.bart").encode()))
    r = c.c_void_p()
    check(lib.bart_multiclass_fit_results(m, c.byref(r)))
    fit = results(r)
    lib.bart_multiclass_free(m)
    check(lib.bart_multiclass_load(str(HERE / f"{name}.bart").encode(), c.byref(m)))
    S = lib.bart_multiclass_num_samples(m)
    mean, draws, intervals = (D * 30)(), (D * (10 * S * 3))(), (D * 60)()
    check(lib.bart_multiclass_probabilities(m, first, 1, mean, draws))
    check(lib.bart_multiclass_credible_intervals(m, first, D(0.95), 1, intervals))
    with open(HERE / f"{name}_predictions.txt", "w", newline="\n") as f:
        f.write("probabilities.mean " + " ".join(text(v) for v in mean) + "\n")
        f.write("probabilities.draws " + " ".join(text(v) for v in draws) + "\n")
        f.write("credible_intervals " + " ".join(text(v) for v in intervals) + "\n")
        for key in ("p_hat_train", "counts", "misclassified", "brier", "log_loss"):
            f.write(f"fit.{key} " + " ".join(text(v) for v in fit[key]) + "\n")
    lib.bart_multiclass_free(m)
print("made with the engine", lib.bart_version().decode())
