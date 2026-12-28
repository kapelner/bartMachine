"""Models with nonparametric errors (nonparametric_errors and error_prior_... of bart_options, bart_extended_error_density()) through the C interface, against
bindings/reference/dpm (what R gives, make_dpm_reference.R): the same model files, numbers and texts, bit for bit:
python3 test_nonparametric_errors.py <library> <bindings/reference>"""
import csv
import re

from c_interface import *


class ExtendedOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("linear_covariates", ptr), ("num_linear_covariates", i32), ("random_intercepts", c.c_char_p), ("y_upper", ptr),
                ("heteroskedastic", i32), ("num_variance_trees", i32), ("ordinal_link", i32), ("prob_rule", f64)]


folder = reference / "dpm"
texts = texts_in(folder / "messages.txt")
rows = list(csv.DictReader(open(reference / "wrappers" / "data.csv")))
n = len(rows)
y = [float(r["y"]) for r in rows]
columns = {"x1": [float(r["x1"]) for r in rows], "x2": [float(r["x2"]) for r in rows], "g": [r["g"] for r in rows]}
with_missing = {**columns, "x2": [math.nan if i % 7 == 2 else v for i, v in enumerate(columns["x2"])]}
data = table_of(columns, n)
ys, backwards = array(f64, y), array(f64, y[::-1])
num_compared = 0
failures = []


def options(**given):
    return options_default(**{**dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7, nonparametric_errors=1), **given})


def extended_options(**given):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    for key, value in given.items():
        setattr(e, key, value)
    return e


def x2_is_linear():
    kept.append((c.c_char_p * 1)(b"x2"))
    return extended_options(linear_covariates=c.cast(kept[-1], ptr), num_linear_covariates=1)


def fit(o, e=None, table=data, response=ys, threads=1, progress=None):
    model = ptr()
    status = lib.bart_fit_extended(table, response, None, c.byref(o), None if e is None else c.byref(e), threads, progress, None, c.byref(model))
    return status, model


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def bytes_of(model):
    size = c.c_size_t()
    check(lib.bart_extended_serialize(model, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(lib.bart_extended_serialize(model, buffer, c.byref(size)))
    return buffer.raw


def compare(where, want, got, tolerance=0.0):
    global num_compared
    num_compared += 1
    found = differs(want, got, tolerance)
    if found is not None:
        failures.append((*where, found))


def compare_text(name, text):
    global num_compared
    num_compared += 1
    if re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", text).split("\n")[:-1] != texts[name]:
        failures.append((name, text, "\n".join(texts[name])))


MODELS = {"plain": ({}, None, columns), "linear": (dict(error_prior_nu=5, error_prior_q=0.9, error_prior_mean_scale=5, error_prior_concentration=0.7), x2_is_linear(), columns),
          "missing": (dict(use_missing_data=1, error_prior_max_clusters=20, error_prior_power=0), None, with_missing), "mean": (dict(s_sq_y=1), None, columns)}
nan = f64(math.nan)
for name, (given, e, values) in MODELS.items():
    want = numbers_in(folder / f"{name}.txt")
    file = (folder / f"{name}.bart").read_bytes()
    table, new = table_of(values, n), table_of(values, 9)
    for threads in (1, 2):
        shares = []
        status, model = fit(options(**given), e, table, ys, threads, Progress(lambda share, user: shares.append(share) or 0))
        check(status)
        assert shares == sorted(shares) and 0 < shares[-1] <= 1
        if bytes_of(model) != file:
            failures.append((name, "the model file differs from R's"))
        if threads == 1:
            lib.bart_extended_free(model)
    loaded = ptr()
    check(lib.bart_extended_deserialize(file, c.c_size_t(len(file)), c.byref(loaded)))
    assert bytes_of(loaded) == file
    for m, state in ((model, "fit"), (loaded, "loaded")):
        assert lib.bart_extended_kind(m) == 38 and lib.bart_extended_has_nonparametric_errors(m) == 1 and lib.bart_extended_is_heteroskedastic(m) == 0
        got = call(lib.bart_extended_predict, m, new, f64(0.95), 1, 2)
        for key in ("mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper"):
            compare((name, state, key), want[key], got[key])
        got = call(lib.bart_extended_predict, m, new, f64(0.8), 0, 1)
        for key in ("lower", "upper"):
            compare((name, state, key), want["prediction_80_" + key], got["prediction_" + key])
        for threads in (1, 2):
            got = call(lib.bart_extended_error_density, m, None, 0, f64(0.95), threads)
            assert list(got) == ["grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"]
            assert len(got["density_posterior_samples"]) == 201 * 100
            for key in ("grid", "density", "intervals", "num_clusters", "concentration"):
                compare((name, state, "density." + key), want["density." + key], got[key])
            got = call(lib.bart_extended_error_density, m, array(f64, [-1, -0.5, 0, 0.5, 1]), 5, f64(0.8), threads)
            for key in ("density", "intervals", "density_posterior_samples"):
                compare((name, state, "density_at." + key), want["density_at." + key], got[key])
        if e is not None:
            compare((name, state, "beta"), want["beta"], call(lib.bart_extended_linear_part, m)["beta"])
        errors = ptr()
        check(lib.bart_extended_held_out_errors(m, table, backwards, 2, c.byref(errors)))
        for key, value in results(errors).items():
            compare((name, state, "errors." + key), want["errors." + key], value)
        text = text_of(lib.bart_extended_summary, m)
        compare_text(f"{name}.{state}", text)
        if name == "plain" and state == "fit":
            compare_text("plain.held_out", text_of(lib.bart_summary_with_held_out, text.encode(), errors))
        lib.bart_results_free(errors)
        # the trees: the draws of sigma^2 are the variances of the errors
        trees, sigsqs = ptr(), (f64 * 100)()
        check(lib.bart_extended_trees(m, c.byref(trees)))
        check(lib.bart_sigsqs(trees, sigsqs))
        compare((name, state, "sigsqs"), want["sigsqs"], list(sigsqs))
        refused(lib.bart_check_error_normality(trees, c.byref(ptr())), "does not assume normal errors" if state == "fit" else "loaded")
        lib.bart_free(trees)
    got = call(lib.bart_extended_summary_values, model)
    expected = {key[8:] for key in want if key.startswith("summary.")}
    assert expected == set(got) - {"time_to_build", "num_cores"} and "num_cores" in got, expected ^ set(got)  # num_cores: 1 without OpenMP
    for key in expected:
        compare((name, "summary." + key), want["summary." + key], got[key], 1e-9 if key == "zero_mean_p_val" else 0.0)  # R's own t-test
    assert "normality_p_val" not in got and "num_clusters_mean" in call(lib.bart_extended_summary_values, loaded)
    r = ptr()
    check(lib.bart_extended_convergence_diagnostics(model, table, 50, None, f64(1.01), f64(0.1), f64(0.5), f64(1.96), 2, c.byref(r)))
    got = results(r)
    for key in ("max_rhat", "rhat", "ess_bulk", "ess_tail"):
        compare((name, "convergence." + key), want["convergence." + key], got[key])
    compare_text(f"{name}.convergence", text_of(lib.bart_convergence_text, r, 10))
    lib.bart_results_free(r)
    for m in (model, loaded):
        lib.bart_extended_free(m)

lib.bart_kind_name.restype = c.c_char_p
lib.bart_kind_of.argtypes = None
assert lib.bart_kind_name(38) == b"nonparametric_errors"
file = (folder / "plain.bart").read_bytes()
refused(lib.bart_deserialize(file, c.c_size_t(len(file)), c.byref(ptr())), "another kind")
refused(lib.bart_wrapper_deserialize(file, c.c_size_t(len(file)), c.byref(ptr())), "nonparametric_errors")

# what the defaults are written out: the same model
status, model = fit(options(error_prior_nu=10, error_prior_q=0.95, error_prior_mean_scale=10, error_prior_max_clusters=n // 10, error_prior_power=0.5))
check(status)
assert bytes_of(model) == file

# refusals
kept.append((c.c_char_p * 1)(b"g"))
for e, word in ((extended_options(heteroskedastic=1), "heteroskedastic"), (extended_options(random_intercepts=b"g"), "random_intercepts"),
                (extended_options(y_upper=ys), "censored")):
    refused(fit(options(), e)[0], "nonparametric_errors = TRUE does not go with " + word)
refused(fit(options(response_transform=1))[0], "response_transform")
refused(fit(options(num_warm_start=2), extended_options(heteroskedastic=1))[0], "heteroskedastic", ", nor with num_warm_start.")
refused(fit(options(classification=1), None, data, array(f64, [i % 2 for i in range(n)]))[0], "numeric response")
for key, bad, word in (("nu", 2, "above 2"), ("nu", math.inf, "nu"), ("q", 1, "q must"), ("mean_scale", 0, "mean_scale"), ("max_clusters", 1, "max_clusters"),
                       ("max_clusters", 2.5, "max_clusters"), ("power", -1, "power"), ("concentration", 0, "concentration")):
    refused(fit(options(**{"error_prior_" + key: bad}))[0], word)
refused(fit(options(nonparametric_errors=0, error_prior_nu=5), x2_is_linear())[0], "only used with nonparametric_errors")
o, out = options(), ptr()
refused(lib.bart_fit(data, ys, c.byref(o), 1, None, None, c.byref(out)), "nonparametric_errors")
refused(lib.bart_fit(data, ys, c.byref(options(nonparametric_errors=0, error_prior_q=0.5)), 1, None, None, c.byref(out)), "error_prior")
refused(lib.bart_k_fold_cv(data, ys, c.byref(o), None, None, 3, 0, f64(0.5), 1, None, None, c.byref(out)), "nonparametric_errors")
refused(lib.bart_fit_cv(data, ys, c.byref(o), None, 1, None, None, c.byref(out), None), "nonparametric_errors")
o.response_transform = 1
refused(lib.bart_fit_extended_cv(data, array(f64, [math.exp(v) for v in y]), c.byref(o), None, 1, None, None, c.byref(out), None), "nonparametric_errors")
o.response_transform = 0
refused(lib.bart_fit_ordinal(data, array(i32, [i % 3 for i in range(n)]), (c.c_char_p * 3)(b"a", b"b", b"c"), 3, c.byref(o), None, 1, None, None, c.byref(out)),
        "numeric response")
refused(lib.bart_fit_multiclass(data, array(i32, [i % 3 for i in range(n)]), (c.c_char_p * 3)(b"a", b"b", b"c"), 3, c.byref(o), None, 1, None, None, c.byref(out)),
        "nonparametric_errors")
refused(lib.bart_fit_bcf(data, array(f64, [i % 2 for i in range(n)]), ys, c.byref(o), None, 1, None, None, c.byref(out)), "nonparametric_errors")
refused(lib.bart_fit_causal(data, array(f64, [i % 2 for i in range(n)]), ys, c.byref(o), None, 1, None, None, c.byref(out)), "nonparametric_errors")
refused(lib.bart_extended_error_density(model, None, 0, f64(1), 1, c.byref(out)), "conf_level")
refused(lib.bart_extended_error_density(model, array(f64, [math.nan]), 1, f64(0.9), 1, c.byref(out)), "finite")
refused(lib.bart_extended_error_density(model, ys, 0, f64(0.9), 1, c.byref(out)), "point")
status, linear = fit(options(nonparametric_errors=0), x2_is_linear())
check(status)
assert lib.bart_extended_has_nonparametric_errors(linear) == 0
refused(lib.bart_extended_error_density(linear, None, 0, f64(0.95), 1, c.byref(out)), "not built with nonparametric_errors")
# a program compiled with bart.h of 2.3.0, whose options are shorter, has normal errors
short = options(error_prior_nu=1)
short.size = Options.quantile.offset
status, old = fit(short, x2_is_linear())
check(status)
assert bytes_of(old) == bytes_of(linear)
for m in (model, linear, old):
    lib.bart_extended_free(m)

for failure in failures:
    print(*failure, sep="\n  ")
if failures:
    sys.exit(f"{len(failures)} of {num_compared} results and texts differ from R's")
print(f"{num_compared} results and texts, and the files of {len(MODELS)} models, are as in R")
