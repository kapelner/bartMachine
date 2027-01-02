"""summarize_posterior_via through the C interface (bart_predict_via(), bart_extended_predict_via(), bart_k_fold_cv_via(), bart_unreliable_means_warning()), against
bindings/reference/posterior_summary (what R gives, make_posterior_summary_reference.R), bit for bit: python3 test_posterior_summary.py <library> <bindings/reference>"""
import csv

from c_interface import *

VIA = ("mean", "median", "mode")  # BART_SUMMARIZE_VIA_...
folder = reference / "posterior_summary"
want, warnings = numbers_in(folder / "numbers.txt"), (folder / "warnings.txt").read_text(encoding="utf-8").splitlines()


def read(name):
    rows = list(csv.DictReader(open(reference / name / "data.csv")))
    return {c: [r[c] if c in ("g", "group") else float(r[c]) for r in rows] for c in rows[0]}, len(rows)


d, n = read("wrappers")
plain, num_plain = read("regression")
data, y, time = table_of({name: d[name] for name in ("x1", "x2", "g")}, n), array(f64, d["y"]), array(f64, d["time"])
plain_data = table_of({name: plain[name] for name in ("x1", "x2", "group")}, num_plain)
num_compared, compared = 0, set()


def same(name, values):
    global num_compared
    num_compared += 1
    compared.add(name)
    assert list(values) == want[name], name


def warning(num_unreliable, num_rows):
    return text_of(lib.bart_unreliable_means_warning, num_unreliable, num_rows).rstrip("\n")


def call(f, *args):
    r = ptr()
    check(f(*args, c.byref(r)))
    out = results(r)
    lib.bart_results_free(r)
    return out


def load(path, loader):
    file, model = path.read_bytes(), ptr()
    check(loader(file, c.c_size_t(len(file)), c.byref(model)))
    return model


regression = load(reference / "regression" / "model.bart", lib.bart_deserialize)
out, errors = (f64 * num_plain)(), (f64 * 4)()
for code, via in enumerate(VIA):
    for threads in (1, 3):
        check(lib.bart_predict_via(regression, plain_data, code, threads, out))
        same(f"regression.{via}", out)
    check(lib.bart_regression_errors(array(f64, plain["y"][::-1]), out, num_plain, errors))
    for value, what in zip(errors, ("L1_err", "L2_err", "rmse")):
        same(f"test.{via}.{what}", [value])
check(lib.bart_predict(regression, plain_data, 2, out))
same("regression.mean", out)

models = {"upper": "quantile/upper.bart", "heteroskedastic": "extended/heteroskedastic.bart", "of_log": "extended/of_log.bart", "unreliable": "posterior_summary/unreliable.bart"}
for name, file in models.items():
    model = load(reference / file, lib.bart_extended_deserialize)
    before = call(lib.bart_extended_predict, model, data, f64(0.95), 1, 2)
    for code, via in enumerate(VIA):
        for threads in (1, 3):
            r = call(lib.bart_extended_predict_via, model, data, f64(0.95), 1, code, threads)
            same(f"{name}.{via}", r["y_hat"])
        assert r["mean"] == before["mean"] == before["y_hat"] and r["draws"] == before["draws"] and r["lower"] == before["lower"]
        assert ("unreliable_means" in r) == (via == "mean" and name in ("of_log", "unreliable"))
        if name == "upper":
            check(lib.bart_quantile_errors(array(f64, d["y"][::-1]), array(f64, r["y_hat"]), n, f64(0.8), errors))
            for value, what in zip(errors, ("check_loss", "PseudoR1", "share_below")):
                same(f"test_upper.{via}.{what}", [value])
    if name == "of_log":
        assert before["unreliable_means"] == [0]
    if name == "unreliable":
        same("unreliable_means", before["unreliable_means"])
        assert warning(int(before["unreliable_means"][0]), n) == warnings[0]
    if name in ("of_log", "unreliable"):  # the held-out RMSE is that of these means
        held_out = call(lib.bart_extended_held_out_errors, model, data, time, 2)
        assert list(held_out) == ["held_out_n", "held_out_rmse", "held_out_coverage", "unreliable_means"]
        assert held_out["unreliable_means"] == before["unreliable_means"]
    lib.bart_extended_free(model)
assert warning(0, n) == ""


# k_fold_cv()
class Grid(c.Structure):
    _fields_ = [("num_points", i32), ("k", ptr), ("q", ptr), ("nu", ptr), ("alpha", ptr), ("num_trees", ptr)]


def noise(**given):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    e.heteroskedastic, e.num_variance_trees = 1, 5
    for key, value in given.items():
        setattr(e, key, value)
    return c.byref(e)


SETTINGS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=2, has_seed=1, seed=7)
folds = array(i32, [1 + i % 3 for i in range(n)])


def cross_validate(response, code, extended=None, grid=None, threads=2, loss=0, **given):
    settings = options_default(**SETTINGS, **given)
    return call(lib.bart_k_fold_cv_via, data, response, c.byref(settings), extended, grid, folds, 3, loss, f64(0.5), code, threads, None, None)


CASES = {"cv": (y, None, {}), "cv_hetero": (y, noise(), {}), "cv_log": (time, None, dict(response_transform=1)),
         "cv_unreliable": (time, noise(variance_prior_sd=10.0), dict(response_transform=1))}
for name, (response, extended, given) in CASES.items():
    for code, via in enumerate(VIA):
        for threads in (1, 3):
            r = cross_validate(response, code, extended, threads=threads, **given)
            for what in ("y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq"):
                same(f"{name}.{via}.{what}", r[what])
        assert r["oos_error"] == r["rmse"]
        assert ("unreliable_means" in r) == (via == "mean" and bool(given))
        if name == "cv_unreliable" and via == "mean":
            same("cv_unreliable_means", r["unreliable_means"])
            assert warning(int(r["unreliable_means"][0]), n) == warnings[1]
# the mean is what the functions without the argument give
settings = options_default(**SETTINGS)
same("cv.mean.y_hat", call(lib.bart_k_fold_cv, data, y, c.byref(settings), None, folds, 3, 0, f64(0.5), 2, None, None)["y_hat"])
same("cv_hetero.mean.y_hat", call(lib.bart_regression_k_fold_cv, data, y, c.byref(settings), noise(), None, folds, 3, 0, 2, None, None)["y_hat"])
# each point of a grid as by itself, also points that share their models with the mean
k, nu, q = array(f64, [2, 2, 2]), array(f64, [3, 3, 10]), array(f64, [0.9, 0.99, 0.75])
for code in (1, 2):
    both = cross_validate(y, code, grid=c.byref(Grid(3, k, q, nu, None, None)))
    assert both["y_hat"] == sum((cross_validate(y, code, nu=a, q=b)["y_hat"] for a, b in ((3.0, 0.9), (3.0, 0.99), (10.0, 0.75))), [])
assert compared == set(want), set(want) - compared

# refusals
r = ptr()
no = "is for regression: the predictions of this model are the posterior means of class probabilities"
classes = load(reference / "classification" / "model.bart", lib.bart_deserialize)
refused(lib.bart_predict_via(classes, plain_data, 1, 1, out), no)
refused(lib.bart_predict_via(regression, plain_data, 3, 1, out), "summarize_posterior_via")
refused(lib.bart_k_fold_cv_via(data, array(f64, d["event"]), c.byref(options_default(**SETTINGS, classification=1)), None, None, folds, 3, 0, f64(0.5), 2, 1, None, None, c.byref(r)), no)
ordinal = load(reference / "extended" / "ordinal.bart", lib.bart_extended_deserialize)
refused(lib.bart_extended_predict_via(ordinal, data, f64(0.95), 0, 2, 1, c.byref(r)), no)
assert "y_hat" not in call(lib.bart_extended_predict_via, ordinal, data, f64(0.95), 0, 0, 1)
refused(lib.bart_k_fold_cv_via(data, y, c.byref(settings), None, None, folds, 3, 0, f64(0.5), -1, 1, None, None, c.byref(r)), "summarize_posterior_via")
print(f"{num_compared} results and 2 warnings are as in R")
