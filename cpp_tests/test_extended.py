"""The models of the C interface whose sampler does more than the trees (bart_fit_extended(), bart_fit_ordinal(), bart_fit_bcf()), against
bindings/reference/extended (what R gives, make_extended_reference.R): the same model files, predictions and texts, bit for bit, with nothing but
ctypes: python3 test_extended.py <library> <bindings/reference>"""
import csv
import hashlib
import re

from c_interface import *


class BcfOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("num_effect_trees", i32), ("effect_alpha", f64), ("effect_beta", f64), ("effect_k", f64), ("propensity_scores", ptr),
                ("overlap_chisq", i32), ("overlap_cut", f64), ("exclude_flagged", i32), ("conf_level", f64)]


for name in ("label", "random_intercepts", "group", "linear_covariate"):
    getattr(lib, "bart_extended_" + name).restype = c.c_char_p
folder = reference / "extended"
texts = texts_in(folder / "messages.txt")
rows = list(csv.DictReader(open(reference / "wrappers" / "data.csv")))
n = len(rows)
of = {name: [float(r[name]) for r in rows] for name in rows[0] if name != "g"}
columns = {"x1": of["x1"], "x2": of["x2"], "g": [r["g"] for r in rows]}
data = table_of(columns, n)
new_columns = {name: values[:9] + values[:1] for name, values in columns.items()}
new = table_of(new_columns, 10)
LEVELS = ["a", "b", "c"]
with_new_group = ptr(lib.bart_table_new(10))
check(lib.bart_table_add_numbers(with_new_group, b"x1", array(f64, new_columns["x1"])))
check(lib.bart_table_add_numbers(with_new_group, b"x2", array(f64, new_columns["x2"])))
check(lib.bart_table_add_factor(with_new_group, b"g", array(i32, [LEVELS.index(v) for v in new_columns["g"][:9]] + [3]),
                                (c.c_char_p * 4)(b"a", b"b", b"c", b"d"), 4))
o = options_default(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7)
num_compared = 0
current = ""  # the model that is compared


failures = []


def same(reference_numbers, name, values, tolerance=0.0):
    global num_compared
    num_compared += 1
    found = differs(reference_numbers[name], values, tolerance)
    if found is not None:
        failures.append((current, name, found))


def same_text(name, text):
    global num_compared
    num_compared += 1
    text = re.sub(r"built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", text)
    if text.split("\n")[:-1] != texts[name]:
        failures.append((name, text, "\n".join(texts[name])))


def names(*values):
    kept.append((c.c_char_p * len(values))(*values))
    return c.cast(kept[-1], ptr)


def extended_options(**given):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    assert e.num_variance_trees == 50 and e.prob_rule == 0.5
    for key, value in given.items():
        if key == "linear_covariates":
            e.linear_covariates, e.num_linear_covariates = names(*value), len(value)
        else:
            setattr(e, key, value)
    return e


DIAGNOSTICS = ("quantity", "row", "rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag", "geweke_z", "max_rhat", "converged", "num_chains", "draws_per_chain", "thin",
               "draws_per_chain_f", "chains_f", "rows", "rhat_threshold", "geweke_frac", "geweke_z_threshold", "dispersed_starts", "classification", "log_response")
diagnostics_of_r, printed_by_r = numbers_in(folder / "convergence.txt"), texts_in(folder / "convergence_messages.txt")
diagnosed = set()


def same_convergence(name, model, training, num_rows=50, rows=None, thresholds=(1.01, 0.1, 0.5, 1.96), shown=10):
    """bart_extended_convergence_diagnostics() of the model and their text are R's, with 1 and with 2 threads"""
    global num_compared
    diagnosed.add(name)
    for threads in (1, 2):
        r = ptr()
        check(lib.bart_extended_convergence_diagnostics(model, training, num_rows, rows, *map(f64, thresholds), threads, c.byref(r)))
        got = results(r)
        text = text_of(lib.bart_convergence_text, r, shown)
        lib.bart_results_free(r)
        expected = DIAGNOSTICS + tuple(key for key in ("censored", "k_fold_cv") if f"{name}.{key}" in diagnostics_of_r)  # these only where they say something
        assert set(got) == set(expected), (name, set(got) ^ set(expected))
        num_compared += len(got) + 1
        for key in expected:
            found = differs(diagnostics_of_r[f"{name}.{key}"], got[key])
            if found is not None:
                failures.append(("convergence " + name, key, found))
        if text.split("\n")[:-1] != printed_by_r[name]:
            failures.append(("convergence " + name, text, "\n".join(printed_by_r[name])))


def bytes_of(serialize, model):
    size = c.c_size_t()
    check(serialize(model, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(serialize(model, buffer, c.byref(size)))
    return buffer.raw


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def extended(name, y, extended_options, kind, level=None, labels=None, classification=0):
    global current
    current = name
    want = numbers_in(folder / f"{name}.txt")
    file = (folder / f"{name}.bart").read_bytes()
    o.classification = classification
    label_names = None if labels is None else (c.c_char_p * len(labels))(*labels)
    rows_at = with_new_group if extended_options.random_intercepts else new
    for threads in (1, 2):
        model, shares = ptr(), []
        report = Progress(lambda share, user: shares.append(share) or 0)
        if level is None:
            check(lib.bart_fit_extended(data, array(f64, y), label_names, c.byref(o), c.byref(extended_options), threads, report, None, c.byref(model)))
        else:
            check(lib.bart_fit_ordinal(data, array(i32, level), label_names, len(labels), c.byref(o), c.byref(extended_options), threads, report, None, c.byref(model)))
        assert all(0 <= s <= 1 for s in shares)
        if bytes_of(lib.bart_extended_serialize, model) != file:
            failures.append((name, "the model file differs from R's"))
        if threads == 1:
            lib.bart_extended_free(model)
    loaded = ptr()
    check(lib.bart_extended_deserialize(file, c.c_size_t(len(file)), c.byref(loaded)))
    assert bytes_of(lib.bart_extended_serialize, loaded) == file
    for m, state in ((model, "fit"), (loaded, "loaded")):
        assert lib.bart_extended_is_log_response(m) == (kind == 36)
        assert lib.bart_extended_kind(m) == kind and lib.bart_extended_num_samples(m) == 100
        got = call(lib.bart_extended_predict, m, rows_at, f64(0.95), 1, 2)
        for key in ("mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper", "sd_mean", "sd_draws", "class_probs", "class"):
            assert (key in want) == (key in got), (name, key)
            if key in want:
                same(want, key, got[key])
        assert "draws" not in call(lib.bart_extended_predict, m, rows_at, f64(0.95), 0, 1)
        if "beta" in want or "tau_sq" in want:
            part = call(lib.bart_extended_linear_part, m)
            assert set(part) == {"beta", "random_intercepts", "tau_sq"} & set(want)
            for key in part:
                same(want, key, part[key])
        else:
            refused(lib.bart_extended_linear_part(m, c.byref(ptr())), "neither")
        if "cutpoints" in want:
            same(want, "cutpoints", call(lib.bart_extended_cutpoints, m)["cutpoints"])
        else:
            refused(lib.bart_extended_cutpoints(m, c.byref(ptr())), "ordinal")
        if name == "censored":
            got = call(lib.bart_extended_aft_survival, m, new, array(f64, [0.5, 1.0, 2.0]), 3, 1, f64(math.nan), f64(0.95), 1, 2)
            for key in want:
                if key.startswith("aft."):
                    same(want, key, got[key[4:]])
        else:
            assert (lib.bart_extended_is_censored(m) == 1) == (name == "interval")
        same_text(f"{name}.{state}", text_of(lib.bart_extended_summary, m))
        # the trees alone
        trees = ptr()
        check(lib.bart_extended_trees(m, c.byref(trees)))
        p = lib.bart_num_features(trees)
        assert lib.bart_num_columns(trees) == 3 - lib.bart_extended_num_linear_covariates(m) - (lib.bart_extended_random_intercepts(m) is not None)
        split = (i32 * (100 * p))()
        check(lib.bart_split_counts(trees, split))
        assert sum(split) > 0
        lib.bart_free(trees)
    same_convergence(name, model, data)
    if name + "_loaded" in printed_by_r:
        same_convergence(name + "_loaded", loaded, None, 0)
    fitted = call(lib.bart_extended_fit_results, model)
    if kind == 36:  # on the logarithmic scale
        assert abs(sum(fitted["in_sample_mean"]) - sum(map(math.log, y))) < 0.05 * n
        assert not call(lib.bart_extended_fit_results, loaded)
        lib.bart_extended_free(loaded)
        return model
    assert len(fitted["in_sample_mean"]) == n and not call(lib.bart_extended_fit_results, loaded)
    in_sample = call(lib.bart_extended_predict, model, data, f64(0.95), 0, 2)
    # the engine standardizes the linear covariates and turns them back for the in-sample means, which rounds: then not to the last bit
    same(fitted, "in_sample_mean", in_sample["mean"], 1e-12 if "beta" in want else 0.0)
    assert text_of(lib.bart_extended_new_data_warning, model, data) == ""
    lib.bart_extended_free(loaded)
    o.classification = 0
    return model


lib.bart_kind_name.restype = c.c_char_p
assert [lib.bart_kind_name(kind).decode() for kind in range(30, 38)] == ["linear_part", "random_intercepts", "ordinal", "heteroskedastic", "bcf", "censored", "log_response", "quantile"]
y = of["y"]
m = extended("mixed", y, extended_options(linear_covariates=[b"x2"], random_intercepts=b"g"), 31)
assert [lib.bart_extended_group(m, i) for i in range(4)] == [b"a", b"b", b"c", None] and lib.bart_extended_linear_covariate(m, 0) == b"x2"
more = {name: values[:3] for name, values in columns.items()}
more.update(extra=[1.0, 2.0, 3.0])
assert "extra" in text_of(lib.bart_extended_new_data_warning, m, table_of(more, 3))
same_convergence("mixed_rows", m, data, 5, array(i32, [5, 1, 60, 22, 37]), (1.05, 0.2, 0.4, 1), 1)
r = ptr()
defaults = [f64(v) for v in (1.01, 0.1, 0.5, 1.96)]
refused(lib.bart_extended_convergence_diagnostics(m, None, 50, None, *defaults, 1, c.byref(r)), "training data")
refused(lib.bart_extended_convergence_diagnostics(m, table_of({k: v for k, v in columns.items() if k != "x2"}, n), 50, None, *defaults, 1, c.byref(r)), "x2")
refused(lib.bart_extended_convergence_diagnostics(m, new, 50, None, *defaults, 1, c.byref(r)), "must have the rows")
refused(lib.bart_extended_convergence_diagnostics(m, data, 1, array(i32, [n + 1]), *defaults, 1, c.byref(r)), "between 1 and")
lib.bart_extended_free(m)
m = extended("mixed_class", of["event"], extended_options(random_intercepts=b"g"), 31, classification=1)
assert lib.bart_extended_is_classification(m) == 1 and [lib.bart_extended_label(m, i) for i in range(2)] == [b"1", b"0"]
lib.bart_extended_free(m)
logs = [float(v) for v in (folder / "censored_response.txt").read_text().split()[1:]]
censored = extended_options(y_upper=array(f64, [t if e else math.inf for t, e in zip(logs, of["event"])]))
lib.bart_extended_free(extended("censored", logs, censored, 35))
upper = extended_options(linear_covariates=[b"x2"], y_upper=array(f64, [v + (0.5 if i % 3 == 0 else 0) for i, v in enumerate(y)]))
lib.bart_extended_free(extended("interval", y, upper, 30))
level, labels = [0 if v <= 0.8 else 1 if v <= 1.6 else 2 for v in y], [b"low", b"mid", b"high"]
m = extended("ordinal", None, extended_options(linear_covariates=[b"x2"]), 32, level=level, labels=labels)
assert [lib.bart_extended_label(m, i) for i in range(3)] == labels
lib.bart_extended_free(m)
lib.bart_extended_free(extended("ordinal_cloglog", None, extended_options(ordinal_link=1), 32, level=level, labels=labels))
lib.bart_extended_free(extended("heteroskedastic", y, extended_options(heteroskedastic=1, num_variance_trees=5), 33))

# the convergence diagnostics of a linear part and of random intercepts alone, and of chains of unequal length that are thinned and draw k
for name, parts, settings, num_rows in (("linear", dict(linear_covariates=[b"x2"]), {}, 50), ("intercepts", dict(random_intercepts=b"g"), {}, 50),
                                        ("mixed_uneven", dict(linear_covariates=[b"x2"], random_intercepts=b"g"), dict(num_chains=3, thin=2, dispersed_starts=1, sample_k=1), 7)):
    model = ptr()
    settings = options_default(**{**dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7), **settings})
    check(lib.bart_fit_extended(data, array(f64, y), None, c.byref(settings), c.byref(extended_options(**parts)), 2, None, None, c.byref(model)))
    same_convergence(name, model, data, num_rows)
    lib.bart_extended_free(model)

# models of log(y) (response_transform)
o.response_transform = 1
lib.bart_extended_free(extended("of_log", of["time"], extended_options(), 36))
lib.bart_extended_free(extended("of_log_mixed", of["time"], extended_options(linear_covariates=[b"x2"], random_intercepts=b"g", heteroskedastic=1, num_variance_trees=5), 36))
want, current, times = numbers_in(folder / "of_log_cv.txt"), "of_log_cv", array(f64, of["time"])
folds = array(i32, [1 + i % 3 for i in range(n)])
for threads in (1, 3):
    shares = []
    got = call(lambda r: lib.bart_k_fold_cv(data, times, c.byref(o), None, folds, 3, 0, f64(0.5), threads, Progress(lambda share, user: shares.append(share) or 0), None, r))
    assert shares == sorted(shares) and 0 < shares[-1] <= 1
    for key in ("y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq"):
        same(want, "cv." + key, got[key])
cv = CvOptions()
lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
cv.num_trees_cvs, cv.num_num_trees_cvs, cv.k_cvs, cv.num_k_cvs = c.cast(array(i32, [5, 10]), ptr), 2, c.cast(array(f64, [2, 3]), ptr), 2
cv.nu_cvs, cv.q_cvs, cv.num_nu_q_cvs, cv.folds, cv.num_folds = c.cast(array(f64, [3]), ptr), c.cast(array(f64, [0.9]), ptr), 1, c.cast(folds, ptr), 3
model, stats = ptr(), ptr()
check(lib.bart_fit_extended_cv(data, times, c.byref(o), c.byref(cv), 2, None, None, c.byref(model), c.byref(stats)))
got = results(stats)
same(want, "tuned.stats", [v for key in ("k", "nu", "q", "num_trees", "oos_error", "alpha") for v in got[key]])
same(want, "tuned.mean", call(lib.bart_extended_predict, model, table_of(columns, 9), f64(0.95), 0, 1)["mean"])
assert lib.bart_extended_kind(model) == 36
lib.bart_results_free(stats)
lib.bart_extended_free(model)
# the same with a variance forest: judged by the density of y, and compared with models without one
noise = extended_options(heteroskedastic=1, num_variance_trees=5)
got = call(lambda r: lib.bart_regression_k_fold_cv(data, times, c.byref(o), c.byref(noise), None, folds, 3, 5, 2, None, None, r))
for key in ("y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq", "log_density", "pointwise_log_density"):
    same(want, "cv_hetero." + key, got[key])
assert got["oos_error"] == [-got["log_density"][0]]
# the start of the chains at a constant variance; a comparison takes it for the heteroskedastic models, and models of constant variance refuse it
o.constant_variance_share = 0.5
got = call(lambda r: lib.bart_regression_k_fold_cv(data, times, c.byref(o), c.byref(noise), None, folds, 3, 5, 2, None, None, r))
same(want, "cv_share.pointwise_log_density", got["pointwise_log_density"])
assert got["pointwise_log_density"] != want["cv_hetero.pointwise_log_density"]
refused(lib.bart_k_fold_cv(data, times, c.byref(o), None, folds, 3, 0, f64(0.5), 1, None, None, c.byref(ptr())), "constant_variance_share is for heteroskedastic")
o.response_transform = 0
refused(lib.bart_fit(data, times, c.byref(o), 1, None, None, c.byref(ptr())), "constant_variance_share is for heteroskedastic")
plain_y = array(f64, y)
shared = call(lambda r: lib.bart_regression_k_fold_cv(data, plain_y, c.byref(o), c.byref(noise), None, folds, 3, 5, 2, None, None, r))
cv.heteroskedastic_cvs, cv.num_heteroskedastic_cvs, noise.heteroskedastic = c.cast(array(i32, [0, 1]), ptr), 2, 0
plain = ptr()
check(lib.bart_fit_regression_cv(data, plain_y, c.byref(o), c.byref(noise), c.byref(cv), 2, None, None, c.byref(plain), c.byref(model), c.byref(stats)))
assert bool(plain) != bool(model)
lib.bart_results_free(stats)
lib.bart_extended_free(model)
lib.bart_free(plain)
model, stats, noise.heteroskedastic = ptr(), ptr(), 1
o.constant_variance_share = 1
refused(lib.bart_fit_extended(data, plain_y, None, c.byref(o), c.byref(noise), 1, None, None, c.byref(model)), "below 1")
o.constant_variance_share = 0
assert shared["y_hat"] != call(lambda r: lib.bart_regression_k_fold_cv(data, plain_y, c.byref(o), c.byref(noise), None, folds, 3, 5, 2, None, None, r))["y_hat"]
o.response_transform, noise.heteroskedastic = 1, 0
plain = ptr()
check(lib.bart_fit_regression_cv(data, times, c.byref(o), c.byref(noise), c.byref(cv), 2, None, None, c.byref(plain), c.byref(model), c.byref(stats)))
got = results(stats)
same(want, "tuned_hetero.stats", [v for key in ("k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic") for v in got[key]])
same(want, "tuned_hetero.mean", call(lib.bart_extended_predict, model, table_of(columns, 9), f64(0.95), 0, 1)["mean"])
assert lib.bart_extended_kind(model) == 36 and lib.bart_extended_is_heteroskedastic(model) == got["heteroskedastic"][0] and not plain
lib.bart_results_free(stats)
lib.bart_extended_free(model)
refused(lib.bart_fit_extended(data, array(f64, [0.0] + of["time"][1:]), None, c.byref(o), None, 1, None, None, c.byref(model)), "needs y > 0")
refused(lib.bart_fit_extended(data, times, None, c.byref(o), c.byref(censored), 1, None, None, c.byref(model)), "does not support censored")
refused(lib.bart_fit(data, times, c.byref(o), 1, None, None, c.byref(ptr())), "response_transform")
o.classification = 1
refused(lib.bart_fit_extended(data, array(f64, of["event"]), None, c.byref(o), None, 1, None, None, c.byref(model)), "for regression")
o.classification, o.response_transform = 0, 0
refused(lib.bart_fit_extended_cv(data, times, c.byref(o), None, 1, None, None, c.byref(model), None), "response_transform")

# refusals
model, ys = ptr(), array(f64, y)


def fit(e, response=ys, labels=None):
    return lib.bart_fit_extended(data, response, labels, c.byref(o), c.byref(e), 1, None, None, c.byref(model))


refused(fit(extended_options()), "none of the parts")
refused(fit(extended_options(linear_covariates=[b"x9"])), "x9")
refused(fit(extended_options(linear_covariates=[b"g"])), "numbers")
refused(fit(extended_options(linear_covariates=[b"x1", b"x1"])), "twice")
refused(fit(extended_options(random_intercepts=b"x1")), "factor")
refused(fit(extended_options(y_upper=array(f64, [v - 1 for v in y]))), "below y")
refused(fit(extended_options(linear_covariates=[b"x1", b"x2"], random_intercepts=b"g")), "at least one predictor")
refused(lib.bart_fit_ordinal(data, array(i32, [0, 1] * (n // 2)), names(b"a", b"b", b"c"), 3, c.byref(o), None, 1, None, None, c.byref(model)), "every level")
assert lib.bart_fit_extended(data, ys, None, c.byref(o), c.byref(extended_options(heteroskedastic=1)), 1, Progress(lambda share, user: 1), None, c.byref(model)) == 3

# Bayesian causal forests
for name, given in (("bcf", None), ("bcf_given", [0.3 + 0.4 * v for v in columns["x1"]])):
    want, file = numbers_in(folder / f"{name}.txt"), None if name == "bcf" else (folder / f"{name}.bart").read_bytes()
    current = name
    bo, b = Options(), BcfOptions()
    lib.bart_bcf_options_default(c.byref(bo), c.c_size_t(c.sizeof(bo)), c.byref(b), c.c_size_t(c.sizeof(b)))
    assert (bo.num_trees, bo.num_burn_in, bo.num_samples, b.num_effect_trees) == (200, 500, 1000, 50)
    bo.num_trees, bo.num_burn_in, bo.num_samples, bo.num_chains, bo.has_seed, bo.seed, b.num_effect_trees = 10, 50, 100, 2, 1, 7, 5
    b.propensity_scores = None if given is None else array(f64, given)
    for threads in (1, 2):
        shares = []
        check(lib.bart_fit_bcf(data, array(f64, of["treatment"]), ys, c.byref(bo), c.byref(b), threads, Progress(lambda share, user: shares.append(share) or 0),
                               None, c.byref(model)))
        assert shares == sorted(shares) and shares[-1] <= 1
        made = bytes_of(lib.bart_bcf_serialize, model)
        if file is None:  # R's is too large to keep: its MD5 sum
            assert hashlib.md5(made).hexdigest() == texts["bcf.md5"][0], "bcf: the model file differs from R's"
            file = made
        assert made == file, f"{name}: the model file differs from R's"
    nine = table_of(columns, 9)
    scores = None if given is None else array(f64, given[:9])
    loaded = ptr()
    check(lib.bart_bcf_deserialize(file, c.c_size_t(len(file)), c.byref(loaded)))
    assert bytes_of(lib.bart_bcf_serialize, loaded) == file
    for m, state in ((model, "fit"), (loaded, "loaded")):
        got = call(lib.bart_bcf_effects, m, nine, scores, f64(0.95), 2)
        for key in ("ate_draws", "cate_mean", "cate_draws", "cate_lower", "cate_upper", "mu_0", "mu_1"):
            same(want, key, got[key])
        got = call(lib.bart_bcf_results, m)
        same(want, "ate_draws_training", got["ate_draws"])
        assert got["num_units"] == [n] and got["num_treated"] == [sum(of["treatment"])]
        same_text(f"{name}.{state}", text_of(lib.bart_bcf_summary_text, m))
        assert lib.bart_bcf_num_columns(m) == 3 and lib.bart_bcf_estimated_propensity(m) == (given is None)
        assert text_of(lib.bart_bcf_new_data_warning, m, nine) == ""
        assert "original training data:\n    extra\n" in text_of(lib.bart_bcf_new_data_warning, m, table_of(more, 3))
    got = {**call(lib.bart_bcf_results, model), **call(lib.bart_bcf_fit_results, model)}
    for key in ("estimates", "num_averaged", "num_flagged", "att_draws", "sd_factual", "sd_counterfactual", "flagged"):
        same(want, "causal." + key, got[key])
    same(want, "propensity", got["propensity"])
    assert not call(lib.bart_bcf_fit_results, loaded)
    if given is not None:
        refused(lib.bart_bcf_effects(model, nine, None, f64(0.95), 1, c.byref(ptr())), "propensity scores")
    refused(lib.bart_wrapper_deserialize(file, c.c_size_t(len(file)), c.byref(ptr())), "bcf")
    refused(lib.bart_extended_deserialize(file, c.c_size_t(len(file)), c.byref(ptr())), "another kind")
    lib.bart_bcf_free(loaded)
    lib.bart_bcf_free(model)
refused(lib.bart_fit_bcf(data, array(f64, [1.0] * n), ys, c.byref(bo), None, 1, None, None, c.byref(model)), "both values")
assert diagnosed == set(printed_by_r), "not every model of convergence_messages.txt was compared"
for failure in failures:
    print(*failure, sep="\n  ")
if failures:
    sys.exit(f"{len(failures)} of {num_compared} results and texts differ from R's")
print(f"{num_compared} results, texts and the files of 11 models are as in R")
