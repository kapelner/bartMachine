"""Quantile models through the C interface (bart_fit_extended() and bart_k_fold_cv() with the option quantile), against bindings/reference/quantile (what R gives,
make_quantile_reference.R): the same model files, predictions and texts, bit for bit, with nothing but ctypes: python3 test_quantile.py <library> <bindings/reference>"""
import csv
import re

from c_interface import *


class ExtendedOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("linear_covariates", ptr), ("num_linear_covariates", i32), ("random_intercepts", c.c_char_p), ("y_upper", ptr),
                ("heteroskedastic", i32), ("num_variance_trees", i32), ("ordinal_link", i32), ("prob_rule", f64)]


for name in ("bart_extended_quantile", "bart_extended_prior_k"):
    getattr(lib, name).restype = f64
folder = reference / "quantile"
texts = texts_in(folder / "messages.txt")
rows = list(csv.DictReader(open(reference / "wrappers" / "data.csv")))
n = len(rows)
of = {name: [float(r[name]) for r in rows] for name in rows[0] if name != "g"}
columns = {"x1": of["x1"], "x2": of["x2"], "g": [r["g"] for r in rows]}
data, y = table_of(columns, n), array(f64, of["y"])
new = table_of({name: values[:9] + values[:1] for name, values in columns.items()}, 10)
with_new_group = ptr(lib.bart_table_new(10))
for name in ("x1", "x2"):
    check(lib.bart_table_add_numbers(with_new_group, name.encode(), array(f64, columns[name][:9] + columns[name][:1])))
check(lib.bart_table_add_factor(with_new_group, b"g", array(i32, ["abc".index(v) for v in columns["g"][:9]] + [3]), (c.c_char_p * 4)(b"a", b"b", b"c", b"d"), 4))
SETTINGS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7)
failures, num_compared = [], 0


def same(model, want, name, values, tolerance=0.0):
    global num_compared
    num_compared += 1
    found = differs(want[name], values, tolerance)
    if found is not None:
        failures.append((model, name, found))


def same_text(name, text):
    global num_compared
    num_compared += 1
    text = re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", text)
    if text.split("\n")[:-1] != texts[name]:
        failures.append((name, text, "\n".join(texts[name])))


def parts(**given):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    for key, value in given.items():
        setattr(e, key, value)
    return e


def bytes_of(model):
    size = c.c_size_t()
    check(lib.bart_extended_serialize(model, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(lib.bart_extended_serialize(model, buffer, c.byref(size)))
    return buffer.raw


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def fit(settings, extended_options, threads=2, response=y):
    model = ptr()
    check(lib.bart_fit_extended(data, response, None, c.byref(settings), c.byref(extended_options), threads, None, None, c.byref(model)))
    return model


names = (c.c_char_p * 1)(b"x2")
MIXED = dict(linear_covariates=c.cast(names, ptr), num_linear_covariates=1, random_intercepts=b"g")
default = options_default()
assert math.isnan(default.k) and math.isnan(default.quantile)
backwards = of["y"][::-1]
errors = (f64 * 3)()
for name, given, extended_options, k in (("upper", dict(quantile=0.8), parts(), 5), ("upper_k2", dict(quantile=0.8, k=2), parts(), 2),
                                         ("mixed", dict(quantile=0.3), parts(**MIXED), 5)):
    want, file = numbers_in(folder / f"{name}.txt"), (folder / f"{name}.bart").read_bytes()
    settings = options_default(**SETTINGS, **given)
    for threads in (1, 2):
        model = fit(settings, extended_options, threads)
        assert bytes_of(model) == file, f"{name}: the model file differs from R's"
    if k == 5:  # the default, given
        assert bytes_of(fit(options_default(**SETTINGS, **given, k=5), extended_options)) == file
    loaded, kind = ptr(), i32()
    check(lib.bart_kind_of(file, c.c_size_t(len(file)), c.byref(kind)))
    assert kind.value == 37 and lib.bart_extended_kind(model) == 37
    check(lib.bart_extended_deserialize(file, c.c_size_t(len(file)), c.byref(loaded)))
    assert bytes_of(loaded) == file
    for m, state in ((model, "fit"), (loaded, "loaded")):
        assert lib.bart_extended_quantile(m) == given["quantile"] and lib.bart_extended_prior_k(m) == k
        got = call(lib.bart_extended_predict, m, with_new_group if name == "mixed" else new, f64(0.95), 1, 2)
        assert set(got) == {"mean", "lower", "upper", "draws", "y_hat"}  # no prediction intervals, and no standard deviation of the noise
        assert got.pop("y_hat") == got["mean"]
        for key in got:
            same(name, want, key, got[key])
        if name == "mixed":
            for key, values in call(lib.bart_extended_linear_part, m).items():
                same(name, want, key, values)
        same_text(f"{name}.{state}", text_of(lib.bart_extended_summary, m))
        at = call(lib.bart_extended_predict, m, data, f64(0.95), 0, 2)["mean"]
        same(name, want, "test.y_hat", at)
        same(name, want, "test.e", [a - b for a, b in zip(backwards, at)])
        check(lib.bart_quantile_errors(array(f64, backwards), array(f64, at), n, f64(given["quantile"]), errors))
        for value, key in zip(errors, ("check_loss", "PseudoR1", "share_below")):
            same(name, want, "test." + key, [value])
        values = call(lib.bart_extended_summary_values, m)
        fitted = call(lib.bart_extended_fit_results, m)
        assert not {"L1_err", "L2_err", "rmse", "PseudoRsq", "normality_p_val", "zero_mean_p_val"} & set(values)
        for key in ("quantile", "prior_k", "sigsq_mean"):
            same(name, want, "summary." + key, values[key])
        for key in ("check_loss", "PseudoR1", "share_below"):
            if m is model:
                same(name, want, "summary." + key, values[key])
                assert fitted[key] == values[key]
            else:
                assert key not in values and not fitted
        if m is model:
            same(name, want, "summary.rhat", values["rhat"])
            same(name, want, "summary.sig_sq_est", values["sig_sq_est"])
        # the trees, whose sigma^2 is that of the working errors
        trees = ptr()
        check(lib.bart_extended_trees(m, c.byref(trees)))
        sigsqs = (f64 * 100)()
        check(lib.bart_sigsqs(trees, sigsqs))
        same(name, want, "sigsqs", list(sigsqs))
        # what R refuses
        out, r = (f64 * (n * n))(), ptr()
        no = "does not support quantile models (this one was built with quantile = " + str(given["quantile"]) + ")"
        refused(lib.bart_prediction_intervals(trees, data, f64(0.95), 0, 1, out), no, "fit two models")
        refused(lib.bart_projection_weights(trees, data, None, 1, out), no)
        refused(lib.bart_check_error_normality(trees, c.byref(r)), no, "normal errors")
        refused(lib.bart_extended_held_out_errors(m, data, y, 1, c.byref(r)), no, "check loss")
        lib.bart_free(trees)
    r = ptr()
    check(lib.bart_extended_convergence_diagnostics(model, data, 50, None, f64(1.01), f64(0.1), f64(0.5), f64(1.96), 2, c.byref(r)))
    same_text(f"{name}.convergence", text_of(lib.bart_convergence_text, r, 10))
    lib.bart_results_free(r)
    lib.bart_extended_free(model)
    lib.bart_extended_free(loaded)

# k_fold_cv(), also over a grid, whose k wins
want, folds = numbers_in(folder / "cv.txt"), array(i32, [1 + i % 3 for i in range(n)])


class Grid(c.Structure):
    _fields_ = [("num_points", i32), ("k", ptr), ("q", ptr), ("nu", ptr), ("alpha", ptr), ("num_trees", ptr)]


def cross_validate(settings, grid=None, threads=2, response=y):
    shares = []
    got = call(lambda r: lib.bart_k_fold_cv(data, response, c.byref(settings), grid, folds, 3, 0, f64(0.5), threads,
                                            Progress(lambda share, user: shares.append(share) or 0), None, r))
    assert shares == sorted(shares) and 0 < shares[-1] <= 1
    return got


for name, given in (("upper", {}), ("upper_k2", dict(k=2))):
    for threads in (1, 3):
        got = cross_validate(options_default(**SETTINGS, quantile=0.8, **given), threads=threads)
        assert not {"L1_err", "L2_err", "rmse", "PseudoRsq"} & set(got) and got["k"] == [given.get("k", 5)] and got["oos_error"] == got["check_loss"]
        for key in ("y_hat", "check_loss", "PseudoR1", "share_below"):
            same("cv", want, f"{name}.{key}", got[key])
got = cross_validate(options_default(**SETTINGS, quantile=0.8), c.byref(Grid(2, array(f64, [2, math.nan]))))
assert got["y_hat"] == want["upper_k2.y_hat"] + want["upper.y_hat"] and got["check_loss"] == want["upper_k2.check_loss"] + want["upper.check_loss"]
assert got["k"] == [2, 5] and got["best"] == [float(got["check_loss"][1] < got["check_loss"][0])]

# k is 2 without a quantile, for every model, and any k that is given stays
one, two = ptr(), ptr()
check(lib.bart_fit(data, y, c.byref(options_default(**SETTINGS)), 1, None, None, c.byref(one)))
check(lib.bart_fit(data, y, c.byref(options_default(**SETTINGS, k=2)), 1, None, None, c.byref(two)))
size = c.c_size_t()
pair = []
for m in (one, two):
    check(lib.bart_serialize(m, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(lib.bart_serialize(m, buffer, c.byref(size)))
    pair.append(buffer.raw)
assert pair[0] == pair[1]

# refusals, with R's words
model, r = ptr(), ptr()


def refuse(*words, extended_options=None, **given):
    settings = options_default(**{**SETTINGS, "quantile": 0.5, **given})
    refused(lib.bart_fit_extended(data, y, None, c.byref(settings), None if extended_options is None else c.byref(extended_options), 1, None, None, c.byref(model)), *words)


for bad in (0, 1, -0.1, 1.1, math.inf):
    refuse("quantile must be strictly between 0 and 1", quantile=bad)
    refused(lib.bart_k_fold_cv(data, y, c.byref(options_default(**SETTINGS, quantile=bad)), None, folds, 3, 0, f64(0.5), 1, None, None, c.byref(r)), "strictly between 0 and 1")
refuse("does not support censored or y_upper", extended_options=parts(y_upper=array(f64, [v + 1 for v in of["y"]])))
refuse("does not support heteroskedastic", extended_options=parts(heteroskedastic=1))
refuse("exp() of the predictions", response_transform=1)
refuse("does not support num_warm_start", num_warm_start=2)
refuse("y must be numeric", classification=1)
refuse("k must be positive", k=0)
o = options_default(**SETTINGS, quantile=0.5)
level = array(i32, [i % 3 for i in range(n)])
labels = (c.c_char_p * 3)(b"a", b"b", b"c")
refused(lib.bart_fit_ordinal(data, level, labels, 3, c.byref(o), None, 1, None, None, c.byref(model)), "y must be numeric")
refused(lib.bart_fit_multiclass(data, level, labels, 3, c.byref(o), None, 1, None, None, c.byref(model)), "y must be numeric")
refused(lib.bart_fit(data, y, c.byref(o), 1, None, None, c.byref(model)), "bart_machine_extended")
no = "does not support quantile models"
refused(lib.bart_replicates(data, y, c.byref(o), 1, 1, None, None, c.byref(model)), no)
refused(lib.bart_fit_cv(data, y, c.byref(o), None, 1, None, None, c.byref(model), None), "bartMachineCV", no, "check loss")
refused(lib.bart_fit_extended_cv(data, y, c.byref(o), None, 1, None, None, c.byref(model), None), "bartMachineCV", no, "check loss")
value, out = f64(), (f64 * (9 * n))()
refused(lib.bart_permutation_test(data, y, c.byref(o), None, 0, 2, 1, None, None, c.byref(value), out, c.byref(value)), no)
refused(lib.bart_replicate_inclusion(data, y, c.byref(o), 1, 0, 1, None, None, out), no)
refused(lib.bart_replicate_interactions(data, y, c.byref(o), 1, 1, None, None, out, out), no)
refused(lib.bart_select_variables(data, y, c.byref(o), 1, 2, 5, f64(0.05), 1, None, None, out, (i32 * 100)()), no)
refused(lib.bart_rmse_by_num_trees(data, y, c.byref(o), array(i32, [5]), 1, 1, 1, f64(0.2), 1, None, None, out), no)
refused(lib.bart_fit_bcf(data, array(f64, of["treatment"]), y, c.byref(o), None, 1, None, None, c.byref(model)), no)
refused(lib.bart_fit_causal(data, array(f64, of["treatment"]), y, c.byref(o), None, 1, None, None, c.byref(model)), "not possible for this kind")
refused(lib.bart_quantile_errors(y, y, n, f64(1), errors), "strictly between 0 and 1")
damaged = file.replace(b"quantile", b"quantilo")
assert damaged != file and lib.bart_extended_deserialize(damaged, c.c_size_t(len(damaged)), c.byref(model)) != 0
for failure in failures:
    print(*failure, sep="\n  ")
if failures:
    sys.exit(f"{len(failures)} of {num_compared} results and texts differ from R's")
print(f"{num_compared} results, texts and the files of 3 models are as in R")
