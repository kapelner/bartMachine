"""The log-linear models (counts: bart_fit_count(); classes: BART_MULTICLASS_LOGIT) through the C interface, against bindings/reference/log_linear (what R gives,
make_log_linear_reference.R), with nothing but ctypes: python3 test_log_linear.py <library> <bindings/reference>. Every number, text and file is compared exactly."""
import csv
import re

from c_interface import *

folder = reference / "log_linear"
texts = texts_in(folder / "messages.txt")
seen = set()


class WrapperOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("conf_level", f64), ("added_weights", ptr), ("num_added_weights", i32), ("binary", i32), ("propensity", i32),
                ("propensity_scores", ptr), ("overlap_chisq", i32), ("overlap_cut", f64), ("exclude_flagged", i32), ("event_level", c.c_char_p),
                ("num_time_points", i32), ("log_transform", i32), ("negative_binomial", i32), ("exposure", ptr), ("prior_sd", f64), ("dispersion_prior", f64 * 2)]


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def same(want, prefix, got, others=()):
    expected = {key[len(prefix):]: v for key, v in want.items() if key.startswith(prefix)}
    assert expected, prefix
    for what, numbers in expected.items():
        difference = differs(numbers, got[what])
        assert difference is None, (prefix, what, difference)
    assert set(got) - set(expected) == set(others), (prefix, set(got) - set(expected))


def same_text(name, text):
    seen.add(name)
    text = re.sub(r"built in [0-9.]+ secs", "built in <time> secs", text)
    assert text.rstrip("\n").split("\n") == "\n".join(texts[name]).rstrip("\n").split("\n"), (name, text, texts[name])


def bytes_of(serialize, model):
    size = c.c_size_t()
    check(serialize(model, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(serialize(model, buffer, c.byref(size)))
    return buffer.raw[:size.value]


def data_of(name):
    rows = list(csv.DictReader(open(reference / name / "data.csv")))
    return {key: [r[key] if key == "g" or name == "multiclass" and key == "y" else float(r[key]) for r in rows] for key in rows[0]}


SETTINGS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7)
none = c.byref(ptr())

# ---- counts
d = data_of("log_linear")
n = len(d["g"])
assert n == 80
X = {k: d[k] for k in ("x1", "x2", "g")}
missing = dict(X, x2=[math.nan if i % 3 == 0 else v for i, v in enumerate(d["x2"])])
exposure = array(f64, d["exposure"])


def count_options(**given):
    w = WrapperOptions()
    lib.bart_wrapper_options_default(c.byref(w), c.c_size_t(c.sizeof(w)))
    assert w.negative_binomial == 0 and w.exposure is None and math.isnan(w.prior_sd) and list(w.dispersion_prior) == [5, 3]
    for key, value in given.items():
        setattr(w, key, value)
    return w


CASES = {
    "poisson": (X, d["y_poisson"], {}, dict(exposure=exposure)),
    "negative_binomial": (X, d["y_nb"], {}, dict(exposure=exposure, negative_binomial=1, prior_sd=0.7, dispersion_prior=(f64 * 2)(4, 2), conf_level=0.9)),
    "poisson_missing": (missing, d["y_poisson"], dict(use_missing_data=1, missing_indicators=1, k=3, cov_prior_vec=array(f64, [1, 2, 1, 1, 1, 1]), num_interaction_groups=2,
                                                     interaction_group_starts=array(i32, [0, 1, 3]), interaction_columns=array(i32, [0, 1, 2])), {}),
}
for name, (columns, y, options, given) in CASES.items():
    want = numbers_in(folder / f"{name}.txt")
    file = (folder / f"{name}.bart").read_bytes()
    kind = i32()
    check(lib.bart_kind_of(file, c.c_size_t(len(file)), c.byref(kind)))
    assert kind.value == 15
    data, first = table_of(columns, n), table_of(columns, 10)
    w = count_options(**given)
    level = f64(given.get("conf_level", 0.95))
    loaded = ptr()
    check(lib.bart_wrapper_deserialize(file, c.c_size_t(len(file)), c.byref(loaded)))
    assert bytes_of(lib.bart_wrapper_serialize, loaded) == file
    models = [loaded]
    for threads in (1, 3):
        shares = []
        model = ptr()
        check(lib.bart_fit_count(data, array(f64, y), c.byref(options_default(**SETTINGS, **options)), c.byref(w), threads,
                                 Progress(lambda share, _: shares.append(share) or 0), None, c.byref(model)))
        assert shares and all(0 <= s <= 1 for s in shares)
        assert bytes_of(lib.bart_wrapper_serialize, model) == file, (name, threads)
        same_text(f"{name}.fit", text_of(lib.bart_wrapper_summary_text, model))
        trace = call(lib.bart_wrapper_fit_results, model)
        assert trace == ({"dispersion_trace": want["dispersion_trace"]} if name == "negative_binomial" else {}), name
        models.append(model)
    same_text(f"{name}.loaded", text_of(lib.bart_wrapper_summary_text, loaded))
    assert call(lib.bart_wrapper_fit_results, loaded) == {}
    for model in models:
        assert lib.bart_wrapper_kind(model) == 15 and lib.bart_wrapper_num_roles(model) == 1 and lib.bart_wrapper_num_trees(model, 0) == 10
        its = given.get("exposure")
        same(want, "expected.", call(lib.bart_wrapper_count, model, first, its, level, 1, 2))
        same(want, "rates.", call(lib.bart_wrapper_count, model, first, None, f64(0.8), 0, 1))
        s = call(lib.bart_wrapper_summary, model)
        assert s.pop("negative_binomial") == [float(name == "negative_binomial")] and s.pop("dispersion") == want.get("dispersion", [])
        assert s.pop("conf_level") == [level.value] and s.pop("dispersion_prior") == ([4, 2] if name == "negative_binomial" else [5, 3])
        s["n"] = s.pop("num_rows")
        same(want, "summary.", s, ["ln_base_rate"])
    refused(lib.bart_wrapper_hurdle(loaded, first, f64(0.95), None, 0, 1, none), "another kind")
    refused(lib.bart_wrapper_count(loaded, first, array(f64, [1.0] * 9 + [0.0]), f64(0.95), 0, 1, none), "exposure must be positive.")
    refused(lib.bart_wrapper_count(loaded, first, None, f64(1), 0, 1, none), "conf_level")
    refused(lib.bart_wrapper_count(loaded, table_of({"x1": X["x1"]}, 10), None, f64(0.95), 0, 1, none), "x2")
    if name != "poisson_missing":
        refused(lib.bart_wrapper_count(loaded, table_of(missing, 10), None, f64(0.95), 0, 1, none), "missing values")

lib.bart_kind_name.restype = c.c_char_p
assert lib.bart_kind_name(15) == b"count" and lib.bart_kind_name(23) == b"multiclass_logit"


def count_refused(*words, y=d["y_poisson"], table=X, options={}, **given):
    model = ptr()
    refused(lib.bart_fit_count(table_of(table, n), array(f64, y), c.byref(options_default(**{**SETTINGS, **options})), c.byref(count_options(**given)), 1, None, None,
                               c.byref(model)), *words)
    assert not model.value


count_refused("y must have whole numbers: it is a response of counts.", y=[v + 0.5 for v in d["y_poisson"]])
count_refused("not negative", y=[-v for v in d["y_poisson"]])
count_refused("finite", y=[math.nan] + d["y_poisson"][1:])
count_refused("All counts are 0, so there is nothing to model.", y=[0.0] * n)
count_refused("exposure must be positive.", exposure=array(f64, [-v for v in d["exposure"]]))
count_refused("exposure must be positive.", exposure=array(f64, [math.inf] * n))
count_refused("prior_sd", prior_sd=-1.0)
count_refused("dispersion_prior", dispersion_prior=(f64 * 2)(0, 3))
count_refused("missing", table=missing)
count_refused("A count model does not support sample_k.", options=dict(sample_k=1))
count_refused("A count model does not support num_warm_start, dispersed_starts.", options=dict(num_warm_start=5, dispersed_starts=1))
count_refused("q is for the error variance of a regression, which a count model does not have.", options=dict(q=0.99))
count_refused("nu, sig_sq_est are for the error variance", options=dict(nu=10.0, sig_sq_est=2.0))
count_refused("classification", options=dict(classification=1))
model = ptr()
assert lib.bart_fit_count(table_of(X, n), array(f64, d["y_poisson"]), c.byref(options_default(**SETTINGS)), None, 1, Progress(lambda share, _: 1), None, c.byref(model)) == 3

# ---- classes
want = numbers_in(folder / "logit.txt")
file = (folder / "logit.bart").read_bytes()
m = data_of("multiclass")
labels = sorted(set(m["y"]))
names = (c.c_char_p * 3)(*[l.encode() for l in labels])
codes = [labels.index(v) for v in m["y"]]
n, S, K = len(codes), 100, 3
y = array(i32, codes)
X = {k: m[k] for k in ("x1", "x2", "g")}
data, first = table_of(X, n), table_of(X, 10)
o = options_default(**SETTINGS)
mo = MulticlassOptions()
lib.bart_multiclass_options_default(c.byref(mo), c.c_size_t(c.sizeof(mo)))
mo.method = 3
same_text("logit.messages", text_of(lib.bart_multiclass_fit_messages, 3, c.byref(mo)))
loaded = ptr()
check(lib.bart_multiclass_deserialize(file, c.c_size_t(len(file)), c.byref(loaded)))
same_text("logit.loaded", text_of(lib.bart_multiclass_summary, loaded))
models = [loaded]
for threads in (1, 3):
    model = ptr()
    check(lib.bart_fit_multiclass(data, y, names, 3, c.byref(o), c.byref(mo), threads, None, None, c.byref(model)))
    models.append(model)
    same_text("logit.fit", text_of(lib.bart_multiclass_summary, model))
    fitted = call(lib.bart_multiclass_fit_results, model)
    for what in ("p_hat_train", "counts", "misclassified", "brier", "log_loss"):
        assert fitted[what] == want["fit." + what], what
    diagnostics = ptr()
    check(lib.bart_multiclass_convergence_diagnostics(model, data, 5, None, f64(1.01), f64(0.1), f64(0.5), f64(1.96), threads, c.byref(diagnostics)))
    got = results(diagnostics)
    for what in ("rhat", "ess_bulk", "ess_tail"):
        assert differs(want["convergence." + what], got[what]) is None, what
    same_text("logit.convergence", text_of(lib.bart_multiclass_convergence_text, model, diagnostics, 10))
for model in models:
    assert bytes_of(lib.bart_multiclass_serialize, model) == file
    assert lib.bart_multiclass_kind(model) == 23 and lib.bart_multiclass_method(model) == 3 and lib.bart_multiclass_reference_class(model) == -1
    order = (i32 * 3)()
    assert lib.bart_multiclass_class_order(model, order) == 3 and list(order) == [0, 1, 2]
    mean, draws, ends = (f64 * (10 * K))(), (f64 * (10 * S * K))(), (f64 * (10 * 2 * K))()
    check(lib.bart_multiclass_probabilities(model, first, 2, mean, draws))
    check(lib.bart_multiclass_credible_intervals(model, first, f64(0.95), 2, ends))
    assert list(mean) == want["probabilities.mean"] and list(draws) == want["probabilities.draws"] and list(ends) == want["credible_intervals"]
    for prefix, trees in (("importance.", 0), ("importance_trees.", 1)):
        same(want, prefix, call(lib.bart_multiclass_inclusion, model, trees), ["forest_class"])
    averages = (f64 * (3 * S * K))()
    check(lib.bart_multiclass_partial_dependence(model, data, 0, array(f64, want["pd.values"]), 3, 2, averages))
    assert list(averages) == want["pd.draws"]
    same(want, "errors.", call(lib.bart_multiclass_held_out_errors, model, data, array(i32, codes[::-1]), 2))
refused(lib.bart_multiclass_covariances(loaded, (f64 * 400)()), "probit")
fit, permuted, p_value = f64(), (f64 * 7)(), f64()
check(lib.bart_multiclass_permutation_test(data, y, names, 3, c.byref(o), c.byref(mo), array(i32, [2]), 1, 7, 2, None, None, c.byref(fit), permuted, c.byref(p_value)))
assert [fit.value] == want["test_g.fit"] and list(permuted) == want["test_g.permuted_fits"] and [p_value.value] == want["test_g.p_value"]

cv = CvOptions()
lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
cv.num_trees_cvs, cv.num_num_trees_cvs = array(i32, [5, 10]), 2
cv.folds, cv.num_folds = array(i32, [int(v) for v in want["cv.folds"]]), 3
for threads in (1, 3):
    model, stats = ptr(), ptr()
    check(lib.bart_fit_multiclass_cv(data, y, names, 3, c.byref(o), c.byref(mo), c.byref(cv), threads, None, None, c.byref(model), c.byref(stats)))
    got = results(stats)
    assert set(got["k"]) == {1, 2, 3.5}
    check(lib.bart_multiclass_probabilities(model, first, 1, mean, None))
    same(want, "cv.", dict(got, mean=list(mean)))
    same_text("logit.cv", text_of(lib.bart_multiclass_cv_messages, c.byref(o), c.byref(mo), c.byref(cv), None) +
              text_of(lib.bart_multiclass_cv_messages, c.byref(o), c.byref(mo), c.byref(cv), stats))

for setting in ("sample_k", "num_warm_start", "dispersed_starts"):
    bad = options_default(**SETTINGS, **{setting: 1})
    words = f'multiclass_method = "logit" does not support {setting}.'
    refused(lib.bart_fit_multiclass(data, y, names, 3, c.byref(bad), c.byref(mo), 1, None, None, none), words)
    refused(lib.bart_fit_multiclass_cv(data, y, names, 3, c.byref(bad), c.byref(mo), c.byref(cv), 1, None, None, none, None), words)
mo.reference_class = 1
refused(lib.bart_fit_multiclass(data, y, names, 3, c.byref(o), c.byref(mo), 1, None, None, none), "reference_class is only for the probit method")
mo.reference_class, mo.class_order, mo.num_class_order = -1, array(i32, [1, 2, 0]), 3
refused(lib.bart_fit_multiclass(data, y, names, 3, c.byref(o), c.byref(mo), 1, None, None, none), "class_order is only for the sequential method")
mo.num_class_order, mo.method = 0, 4
refused(lib.bart_fit_multiclass(data, y, names, 3, c.byref(o), c.byref(mo), 1, None, None, none), "_LOGIT")
assert seen == set(texts), set(texts) - seen
print("ok")
