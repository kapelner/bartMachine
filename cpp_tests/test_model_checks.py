"""The checks of fitted models (bart_check_calibration() and its relatives) through the C interface, against bindings/reference/diagnostics (what R gives,
make_diagnostics_reference.R): every number and text, bit for bit, with nothing but ctypes: python3 test_model_checks.py <library> <bindings/reference>"""
import csv

from c_interface import *

MODEL, EXTENDED, MULTICLASS, WRAPPER, BCF = range(5)


class ExtendedOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("linear_covariates", ptr), ("num_linear_covariates", i32), ("random_intercepts", c.c_char_p), ("y_upper", ptr),
                ("heteroskedastic", i32), ("num_variance_trees", i32), ("ordinal_link", i32), ("prob_rule", f64)]


class BcfOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("num_effect_trees", i32), ("effect_alpha", f64), ("effect_beta", f64), ("effect_k", f64), ("propensity_scores", ptr),
                ("overlap_chisq", i32), ("overlap_cut", f64), ("exclude_flagged", i32), ("conf_level", f64)]


class CheckOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("new_data", ptr), ("new_y", ptr), ("num_new_y", i32), ("new_exposure", ptr), ("num_new_exposure", i32), ("new_y_upper", ptr),
                ("num_new_y_upper", i32), ("new_time", ptr), ("num_new_time", i32), ("new_event", ptr), ("num_new_event", i32), ("k_folds", f64), ("folds_vec", ptr),
                ("num_folds_vec", i32), ("conf_level", f64), ("has_seed", i32), ("seed", i32), ("num_bins", i32), ("statistics", ptr), ("statistic_names", ptr),
                ("num_statistics", i32), ("out_of_fold", i32), ("num_draws", i32), ("times", ptr), ("num_times", i32), ("num_groups", i32), ("log_scale", i32),
                ("estimand", i32), ("model_propensity", i32), ("propensity", ptr), ("num_propensity", i32), ("search_in", ptr), ("max_depth", i32), ("min_size", i32),
                ("num_sign_flips", i32), ("coverage_level", f64)]


lib.bart_results_num_texts.restype = c.c_int64
lib.bart_results_text.restype = c.c_char_p
lib.bart_results_text.argtypes = [ptr, i32, c.c_int64]
failures, num_compared, threads, used = [], 0, 2, set()


def strings(values):
    kept.append((c.c_char_p * len(values))(*[None if v is None else v.encode() for v in values]))
    return c.cast(kept[-1], ptr)


def options(**given):
    """The options of a check, with the seed 3; a list is an array with its length"""
    o = CheckOptions()
    lib.bart_check_options_default(c.byref(o), c.c_size_t(c.sizeof(o)))
    o.has_seed, o.seed = 1, 3
    for key, value in given.items():
        if key in ("statistics", "statistic_names"):
            setattr(o, key, strings(value))
            o.num_statistics = len(value)
        elif isinstance(value, list):
            setattr(o, key, array(i32 if key in ("new_event", "folds_vec") else f64, value))
            setattr(o, "num_" + key, len(value))
        else:
            setattr(o, key, value)
    return o


class Check:
    """The results of a check: numbers and texts by name"""

    def __init__(self, handle):
        self.handle, self.numbers, self.texts = handle, {}, {}
        for i, (name, values) in enumerate(results(handle).items()):
            count = lib.bart_results_num_texts(handle, i)
            if count > 0:
                assert values == []
                self.texts[name] = [lib.bart_results_text(handle, i, j).decode() for j in range(count)]
            else:
                self.numbers[name] = values

    def text(self, digits=0):
        return text_of(lib.bart_check_text, self.handle, digits)


def run(function, model, training, **given):
    r = ptr()
    progress = [] if function == "bart_check_extrapolation" else [None, None]
    check(getattr(lib, function)(model[0], model[1], training, c.byref(options(**given)), threads, *progress, c.byref(r)))
    return Check(r)


def refuse(function, model, training, *words, **given):
    r = ptr()
    progress = [] if function == "bart_check_extrapolation" else [None, None]
    refused(getattr(lib, function)(model[0], model[1], training, c.byref(options(**given)), threads, *progress, c.byref(r)), *words)


folder = reference / "diagnostics"
want, want_text = {}, {}
for part in ("calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival"):
    for prefix in ("", "more_"):
        for name, values in numbers_in(folder / f"{prefix}{part}.txt").items():
            want[f"{part}/{name}"] = values
for file in ("texts", "more_texts", "printed"):
    for name, lines in texts_in(folder / f"{file}.txt").items():
        want_text[("print/" if file == "printed" else "") + name] = lines


def same(name, values, tolerance=0.0):
    global num_compared
    num_compared += 1
    used.add(name)
    found = differs(want[name], values, tolerance)
    if found is not None:
        failures.append((name, found))


def same_text(name, lines):
    global num_compared
    num_compared += 1
    used.add(name)
    if lines != want_text[name]:
        failures.append((name, "\n".join(lines), "\n".join(want_text[name])))


def same_columns(part, name, found, columns):
    for to, of in columns.items():
        same(f"{part}/{name}.{to}", found.numbers[of])


rows = list(csv.DictReader(open(reference / "wrappers" / "data.csv")))
n = len(rows)
of = {name: [float(r[name]) for r in rows] for name in rows[0] if name != "g"}
g = [r["g"] for r in rows]
data = table_of({"x1": of["x1"], "x2": of["x2"], "g": g}, n)
NA = float("nan")
missing_x1, missing_g = list(of["x1"]), list(g)
for i in range(2, 73, 10):
    missing_x1[i] = NA
for i in range(4, 65, 20):
    missing_g[i] = NA
incomplete = table_of({"x1": missing_x1, "x2": of["x2"], "g": missing_g}, n)
SETTINGS = dict(num_trees=10, num_burn_in=50, num_samples=100, num_chains=1, has_seed=1, seed=11)
counts = [float(round(3 * v)) for v in of["y_hurdle"]]  # both round half to even, but no value is half
event = [int(v) for v in of["event"]]
level = [0 if v <= 0.8 else 1 if v <= 1.6 else 2 for v in of["y"]]
INF = float("inf")
upper = [t if e else INF for t, e in zip(of["time"], event)]


def plain(y, **given):
    m = ptr()
    check(lib.bart_fit(given.pop("data", data), array(f64, y), c.byref(options_default(**{**SETTINGS, **given})), threads, None, None, c.byref(m)))
    return MODEL, m


def extended(y, ordinal=False, labels=None, **given):
    e = ExtendedOptions()
    lib.bart_extended_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    names = {f[0] for f in ExtendedOptions._fields_}
    for key in [k for k in given if k in names]:
        setattr(e, key, given.pop(key))
    o, m = options_default(**{**SETTINGS, **given}), ptr()
    texts = None if labels is None else strings(labels)
    if ordinal:
        check(lib.bart_fit_ordinal(data, array(i32, y), texts, len(labels), c.byref(o), c.byref(e), threads, None, None, c.byref(m)))
    else:
        check(lib.bart_fit_extended(data, array(f64, y), texts, c.byref(o), c.byref(e), threads, None, None, c.byref(m)))
    return EXTENDED, m


def multiclass(method, **given):
    e = MulticlassOptions()
    lib.bart_multiclass_options_default(c.byref(e), c.c_size_t(c.sizeof(e)))
    e.method = method
    for key, value in given.items():
        setattr(e, key, value)
    m = ptr()
    check(lib.bart_fit_multiclass(data, array(i32, level), strings(LEVELS), 3, c.byref(options_default(**SETTINGS)), c.byref(e), threads, None, None, c.byref(m)))
    return MULTICLASS, m


def wrapper(function, *responses, **given):
    w = WrapperOptions()
    lib.bart_wrapper_options_default(c.byref(w), c.c_size_t(c.sizeof(w)))
    for key, value in given.items():
        setattr(w, key, value)
    m = ptr()
    check(getattr(lib, function)(data, *responses, c.byref(options_default(**SETTINGS)), c.byref(w), threads, None, None, c.byref(m)))
    return WRAPPER, m


LEVELS = ["low", "mid", "high"]
x2 = strings(["x2"])
linear = dict(linear_covariates=x2, num_linear_covariates=1)
exposure = [1 + v for v in of["x1"]]
models = {
    "regression": plain(of["y"]),
    "heteroskedastic": extended(of["y"], heteroskedastic=1, num_variance_trees=5),
    "nonparametric": extended(of["y"], nonparametric_errors=1),
    "log": extended(of["time"], response_transform=1),
    "mixed": extended(of["y"], random_intercepts=b"g", **linear),
    "censored": extended(of["time"], y_upper=array(f64, upper)),
    "poisson": wrapper("bart_fit_count", array(f64, counts)),
    "negative_binomial": wrapper("bart_fit_count", array(f64, counts), negative_binomial=1, exposure=array(f64, exposure)),
    "hurdle": wrapper("bart_fit_hurdle", array(f64, of["y_hurdle"])),
    "class": plain(of["event"], classification=1),
    "ordinal": extended(level, ordinal=True, labels=LEVELS),
    "multiclass": multiclass(1),
    "class_parts": extended(of["event"], classification=1, random_intercepts=b"g", **linear),
    "ordinal_parts": extended(level, ordinal=True, labels=LEVELS, **linear),
    "log_parts": extended(of["time"], response_transform=1, heteroskedastic=1, num_variance_trees=5, **linear),
    "incomplete": plain(of["y"], data=incomplete, use_missing_data=1, missing_indicators=1),
    "sequential": multiclass(0),
    "probit": multiclass(2, num_mc=50),
    "logit": multiclass(3),
    "quantile": extended(of["y"], quantile=0.3, k=5.0),
    "settings": plain(of["y"], s_sq_y=1, num_trees=5, num_chains=2),
}
table_for = {"incomplete": incomplete}


def rev(v):
    return list(reversed(v))


responses = dict(regression=of["y"], heteroskedastic=of["y"], nonparametric=of["y"], log=of["time"], mixed=of["y"], censored=of["time"], poisson=counts, negative_binomial=counts,
                 hurdle=of["y_hurdle"], ordinal=level, multiclass=level, class_parts=of["event"], log_parts=of["time"], incomplete=of["y"])
responses["class"] = of["event"]


def new_arguments(name):
    out = dict(new_data=table_for.get(name, data), new_y=[float(v) for v in rev(responses[name])])
    if name in ("poisson", "negative_binomial"):
        out["new_exposure"] = [1 + v for v in of["x2"]]
    if name == "censored":
        out["new_y_upper"] = rev(upper)
    return out


folds_vec = [7, 2, 9, 2] * 20
SOME = [9, 24, 49, 74, 89, 94, 98]  # the levels of the coverage in the reference files
TESTS = {"statistic": "table.statistic", "df": "table.df", "p_value": "table.p_value"}


def same_calibration(name, found):
    same_columns("calibration", name, found, TESTS)
    assert found.numbers["table.n"] == [n] * len(found.numbers["table.n"])
    if f"calibration/{name}.folds" in want:
        same_columns("calibration", name, found, {"folds": "folds"})
    else:
        assert "folds" not in found.numbers
    if "pit" in found.numbers:
        assert found.texts["table.test"] == ["location", "spread", "skewness", "omnibus", "coverage"]
        same_columns("calibration", name, found, {"pit": "pit", "density": "histogram.density"})
        bins = len(found.numbers["histogram.from"])
        assert found.numbers["histogram.from"] == [b / bins for b in range(bins)] and found.numbers["histogram.to"] == [(b + 1) / bins for b in range(bins)]
        for end in ("lower", "upper"):
            assert len(set(found.numbers["histogram." + end])) == 1
            same(f"calibration/{name}.density_{end}", found.numbers["histogram." + end][:1])
        for to, column in {"coverage": "coverage", "coverage_lower": "lower", "coverage_upper": "upper"}.items():
            same(f"calibration/{name}.{to}", [found.numbers["coverage." + column][i] for i in SOME])
        assert found.numbers["coverage.level"] == [i / 100 for i in range(1, 100)]
        same_columns("calibration", name, found, {"group_" + column: "coverage_by_prediction." + column for column in ("from", "to", "n", "coverage", "lower", "upper")})
        assert found.numbers["coverage_level"] == [0.8 if name == "given_groups" else 0.9]
        return
    levels = found.texts["levels"]
    assert levels == (["1", "0"] if "class" in name.split("_") else LEVELS)
    assert found.texts["table.level"] == [l for l in found.texts["shown_levels"] for _ in range(2)]
    same(f"calibration/{name}.bin_level", [float(levels.index(v)) for v in found.texts["bins.level"]])
    same_columns("calibration", name, found, {"predicted": "bins.predicted", "observed": "bins.observed", "lower": "bins.lower", "upper": "bins.upper", "bin_n": "bins.n",
                                              "calibration_error": "calibration_error", "p_hat": "p_hat"})


def same_density(name, found):
    same_columns("density", name, found, {"log_density": "table.log_density", "se": "table.se", "mean": "table.mean", "pointwise": "pointwise"})


def of_calibration_and_density():
    for name in want:
        part, rest = name.split("/")
        if part != "density" or not rest.endswith(".pointwise"):
            continue
        name = rest[:-len(".pointwise")]
        if name == "soft":  # no language has soft splits
            used.update(w for w in want if w.split("/")[1].startswith("soft."))
            continue
        if name == "settings":
            same_density(name, run("bart_log_predictive_density", models[name], data, k_folds=INF))
            continue
        base = name[:-4] if name.endswith("_new") else name
        training = table_for.get(base, data)
        arguments = new_arguments(base) if base != name else dict(k_folds=3)
        # new data need no training data
        found = run("bart_check_calibration", models[base], None if base != name else training, num_bins=5, **arguments)
        same_calibration(name, found)
        if "print/calibration." + name in want_text:
            same_text("print/calibration." + name, found.text().split("\n")[:-1])
        found = run("bart_log_predictive_density", models[base], None if base != name else training, **arguments)
        same_density(name, found)
        if "print/density." + name in want_text:
            same_text("print/density." + name, found.text().split("\n")[:-1])
    same_calibration("given_folds", run("bart_check_calibration", models["regression"], data, num_bins=5, folds_vec=folds_vec))
    found = run("bart_check_calibration", models["regression"], data, num_bins=5, k_folds=3, num_groups=3, coverage_level=0.8)
    same_calibration("given_groups", found)
    assert "\nshare of the responses in the 80% prediction interval, by the size of the prediction:\n  from   to  n coverage lower upper\n" in found.text()


PREDICTIVE = {"observed": "table.observed", "mean": "table.mean", "lower": "table.lower", "upper": "table.upper", "p_value": "table.p_value", "replicated": "replicated"}


def of_predictive():
    all_of_them = ["mean", "variance", "skewness", "min", "max", "share_zeros"]
    for name in ("regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"):
        for how in (0, 1):
            found = run("bart_check_posterior_predictive", models[name], data, statistics=all_of_them, out_of_fold=how, k_folds=3, num_draws=40)
            same_columns("predictive", name + ("_folds" if how else ""), found, PREDICTIVE)
            assert found.texts["table.statistic"] == all_of_them and found.numbers["table.num_draws"] == [40] * 6
    for name, model in (("log_parts", "log_parts"), ("poisson_default", "poisson")):
        found = run("bart_check_posterior_predictive", models[model], data)
        same_columns("predictive", name, found, PREDICTIVE)
        same_text("predictive." + name, found.texts["table.statistic"])
    same_text("print/predictive.poisson_default", found.text().split("\n")[:-1])
    # functions of the user's: the simulated responses out, the values in
    given = dict(statistics=[None, "max", None, "min", "max"], statistic_names=["above", None, None, "max", None], num_draws=40, conf_level=0.8)
    open_ = run("bart_check_posterior_predictive", models["poisson"], data, **given)
    y, sets = open_.numbers["y"], [open_.numbers["replicates"][i * n:(i + 1) * n] for i in range(40)]
    assert y == counts and open_.numbers["is_function"] == [1, 0, 1, 0, 0]
    functions = [lambda v: sum(a > 2 for a in v) / len(v), lambda v: sum(a * a for a in v)]
    out = ptr()
    observed, values = array(f64, [f(y) for f in functions]), array(f64, [f(s) for f in functions for s in sets])
    refused(lib.bart_finish_posterior_predictive(open_.handle, observed, values, 1, c.byref(out)), "a value of each")
    refused(lib.bart_finish_posterior_predictive(open_.handle, array(f64, [NA, 1.0]), values, 2, c.byref(out)), "not defined for the data or for a simulated set: above.")
    size = c.c_size_t()
    refused(lib.bart_check_text(open_.handle, 0, None, c.byref(size)), "not finished")
    check(lib.bart_finish_posterior_predictive(open_.handle, observed, values, 2, c.byref(out)))
    found = Check(out)
    same_columns("predictive", "functions", found, PREDICTIVE)
    same_text("predictive.functions", found.texts["table.statistic"])
    same_text("print/predictive.functions", found.text().split("\n")[:-1])


SURVIVAL = {"estimate": "summary.estimate", "n": "risk_groups.n", "observed": "risk_groups.observed", "expected": "risk_groups.expected", "statistic": "risk_groups.statistic",
            "p_value": "risk_groups.p_value", "time": "brier.time", "brier": "brier.brier", "brier_km": "brier.brier_km", "scaled_brier": "brier.scaled_brier",
            "lower": "summary.lower", "upper": "summary.upper", "predicted": "curves.predicted", "km": "curves.observed", "km_lower": "curves.lower", "km_upper": "curves.upper",
            "at_risk": "curves.at_risk"}


def of_survival():
    time, codes = array(f64, of["time"]), array(i32, event)
    discrete, grid = wrapper("bart_fit_events", time, codes), wrapper("bart_fit_events", time, codes, num_time_points=8)
    # log() of another platform can differ from that of the reference by a last bit
    log_time = want["survival/aft.response"]
    used.add("survival/aft.response")
    aft = extended(log_time, y_upper=array(f64, [t if e else INF for t, e in zip(log_time, event)]))
    new = dict(new_data=data, new_time=rev(of["time"]), new_event=rev(event))
    of_time = models["censored"]
    for name, model, arguments in (("discrete", discrete, dict(k_folds=3)), ("grid", grid, dict(k_folds=3, times=[0.5, 1.0, 2.0])), ("aft", aft, dict(k_folds=3)),
                                   ("new", discrete, dict(num_groups=2, **new)), ("aft_new", aft, new), ("time", of_time, dict(k_folds=3, log_scale=0)),
                                   ("time_new", of_time, dict(log_scale=0, times=[0.5, 1.0], num_groups=1, **new)),
                                   ("settings", discrete, dict(conf_level=0.8, num_groups=5, folds_vec=folds_vec))):
        found = run("bart_check_survival_predictions", model, None if "new_data" in arguments else data, **arguments)
        same_columns("survival", name, found, SURVIVAL)
        if name == "grid":
            same("survival/grid.survival", found.numbers["survival"])
        for digits, key in ((0, name), (5, name + ".digits5")):
            if "print/survival." + key in want_text:
                same_text("print/survival." + key, found.text(digits).split("\n")[:-1])
    what = "bart_check_survival_predictions"
    refuse(what, discrete, data, "Give new_data, new_time and new_event together.", new_time=[1.0] * n)
    refuse(what, discrete, None, "There are no events, so there is nothing to compare", **{**new, "new_event": [0] * n})
    refuse(what, discrete, None, "new_event must be 1 (or TRUE) for an event", **{**new, "new_event": [2] * n})
    refuse(what, models["regression"], data, "needs a model of bart_machine_survival()")
    refuse("bart_check_calibration", discrete, data, "check_calibration() does not support survival models: see check_survival_predictions().")
    return discrete


def of_causal():
    def causal(y, **given):
        return wrapper("bart_fit_causal", array(f64, of["treatment"]), array(f64, y), **given)

    b, o = BcfOptions(), options_default()
    lib.bart_bcf_options_default(c.byref(o), c.c_size_t(c.sizeof(o)), c.byref(b), c.c_size_t(c.sizeof(b)))
    b.num_effect_trees = 5
    for key, value in SETTINGS.items():
        setattr(o, key, value)
    m = ptr()
    check(lib.bart_fit_bcf(data, array(f64, of["treatment"]), array(f64, of["y"]), c.byref(o), c.byref(b), threads, None, None, c.byref(m)))
    given = [0.3 + 0.4 * v for v in of["x1"]]
    effect = causal(of["y"])
    for name, model, arguments in (("folds", effect, dict(k_folds=3)), ("model", effect, dict(model_propensity=1, estimand=1)), ("given", effect, dict(propensity=given, estimand=2)),
                                   ("binary", causal(of["event"], binary=1), dict(k_folds=3)), ("bcf", (BCF, m), dict(k_folds=3)),
                                   ("scores", causal(of["y"], propensity=2, propensity_scores=array(f64, given)), dict(k_folds=3)),
                                   ("none", causal(of["y"], propensity=0, conf_level=0.9), dict(k_folds=3))):
        found = run("bart_check_causal_assumptions", model, data, **arguments)
        for key in [k for k in want if k.startswith(f"causal/{name}.")]:
            same(key, found.numbers[key[len(f"causal/{name}."):]])
        for digits, key in ((0, name), (5, name + ".digits5")):
            if "print/causal." + key in want_text:
                same_text("print/causal." + key, found.text(digits).split("\n")[:-1])
    what = "bart_check_causal_assumptions"
    refuse(what, causal(of["y"], propensity=0), data, "propensity = FALSE", model_propensity=1)
    refuse(what, effect, data, "above 0 and below 1", propensity=[0.0] * n)
    refuse(what, effect, data, "a score, not missing, for each of the 80 training rows", propensity=[0.5])
    refuse(what, models["poisson"], data, 'this object has the class "bartMachineCount"')
    refuse("bart_check_calibration", (BCF, m), data, 'this object has the class "bartMachineBCF"')
    return effect


REGIONS = {"n": "table.n", "mean_error": "table.mean_error", "lower": "table.lower", "upper": "table.upper", "statistic": "table.statistic", "p_value": "table.p_value",
           "share_of_mse": "table.share_of_mse", "errors": "errors", "region_of_record": "region_of_record"}


def of_regions_and_extrapolation():
    elsewhere = table_of({"time": of["time"], "end_time": of["end_time"]}, n)
    regions = {"regression": {}, "class": {}, "poisson": {}, "hurdle": {}, "deep": dict(new_data=data, new_y=rev(of["y"]), max_depth=3, min_size=5), "elsewhere": dict(search_in=elsewhere),
               "mixed": {}, "incomplete": {}}
    for name in ("negative_binomial", "hurdle", "class", "censored"):
        regions[name + "_new"] = {k: v for k, v in new_arguments(name).items() if k != "new_y_upper"}
    for name, arguments in regions.items():
        base = "regression" if name in ("deep", "elsewhere") else name[:-4] if name.endswith("_new") else name
        found = run("bart_check_systematic_error_regions", models[base], table_for.get(base, data), num_sign_flips=39, k_folds=3, **arguments)
        same_columns("regions", name, found, REGIONS)
        same_text("regions." + name, found.texts["table.region"])
        if "print/regions." + name in want_text:
            same_text("print/regions." + name, found.text().split("\n")[:-1])
    far = table_of({"x1": [-1.0, 0.2, 0.5, 3.0, 0.7], "x2": [0.5, 0.5, 9.0, -9.0, 0.1], "g": g[:5]}, 5)
    if len(set(g[:5])) < 3:  # the levels of the training data
        far = ptr(lib.bart_table_new(5))
        check(lib.bart_table_add_numbers(far, b"x1", array(f64, [-1.0, 0.2, 0.5, 3.0, 0.7])))
        check(lib.bart_table_add_numbers(far, b"x2", array(f64, [0.5, 0.5, 9.0, -9.0, 0.1])))
        check(lib.bart_table_add_factor(far, b"g", array(i32, ["abc".index(v) for v in g[:5]]), (c.c_char_p * 3)(b"a", b"b", b"c"), 3))
    first = ptr(lib.bart_table_new(5))
    check(lib.bart_table_add_numbers(first, b"x1", array(f64, missing_x1[:5])))
    check(lib.bart_table_add_numbers(first, b"x2", array(f64, of["x2"][:5])))
    check(lib.bart_table_add_factor(first, b"g", array(i32, [-1 if v != v else "abc".index(v) for v in missing_g[:5]]), (c.c_char_p * 3)(b"a", b"b", b"c"), 3))
    for name in ("regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"):
        found = run("bart_check_extrapolation", models[name], table_for.get(name, data), new_data=first if name == "incomplete" else far)
        same_columns("extrapolation", name, found, {"dissimilarity": "table.dissimilarity", "flagged": "table.flagged", "nearest": "table.nearest", "training": "training",
                                                    "threshold": "threshold", "weights": "weights"})
        same_text("extrapolation." + name, found.texts["table.outside"])
        if "print/extrapolation." + name in want_text:
            same_text("print/extrapolation." + name, found.text().split("\n")[:-1])


def loaded(model):
    kind, m = model
    name = {MODEL: "bart", EXTENDED: "bart_extended", MULTICLASS: "bart_multiclass", WRAPPER: "bart_wrapper"}[kind]
    size, out = c.c_size_t(), ptr()
    check(getattr(lib, name + "_serialize")(m, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(getattr(lib, name + "_serialize")(m, buffer, c.byref(size)))
    check(getattr(lib, name + "_deserialize")(buffer, size, c.byref(out)))
    return kind, out


def of_refusals(discrete, effect):
    calibration, predictive, regions = "bart_check_calibration", "bart_check_posterior_predictive", "bart_check_systematic_error_regions"
    y = rev(of["y"])
    main = "needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model."
    other = "needs the training data, which a model loaded from a file does not have: rebuild the model."
    for name in ("regression", "mixed", "log", "class", "ordinal", "multiclass", "poisson", "hurdle"):
        again = loaded(models[name])
        refuse(calibration, again, data, "check_calibration() " + (other if again[0] == WRAPPER else main))
        # the model itself still predicts new data
        arguments = new_arguments(name)
        if f"calibration/{name}_new.statistic" in want:
            same(f"calibration/{name}_new.statistic", run(calibration, again, None, num_bins=5, **arguments).numbers["table.statistic"])
    refuse("bart_check_survival_predictions", loaded(discrete), data, "check_survival_predictions() " + other)
    # so do the checks of the error regions and of survival
    for name in ("class", "hurdle"):
        arguments = {k: v for k, v in new_arguments(name).items() if k != "new_y_upper"}
        same(f"regions/{name}_new.statistic", run(regions, loaded(models[name]), None, num_sign_flips=39, **arguments).numbers["table.statistic"])
    new = run("bart_check_survival_predictions", loaded(discrete), None, num_groups=2, new_data=data, new_time=rev(of["time"]), new_event=rev(event))
    same("survival/new.estimate", new.numbers["summary.estimate"])
    # a loaded model knows that it is censored, and takes new_y_upper as the model itself does
    again, arguments = loaded(models["censored"]), new_arguments("censored")
    for function in (calibration, "bart_log_predictive_density"):
        first, second = (run(function, m, None, **arguments).numbers for m in (models["censored"], again))
        assert first and repr(first) == repr(second), function  # repr: NaN equal to NaN, every other number in all its digits
    refuse("bart_check_causal_assumptions", loaded(effect), data, "check_causal_assumptions() " + other)
    refuse(predictive, loaded(models["poisson"]), data, other)
    refuse("bart_check_extrapolation", loaded(models["regression"]), data, "check_extrapolation() " + main, new_data=data)
    r = models["regression"]
    refuse(calibration, r, None, "give the table the model was fitted to")
    refuse(calibration, r, data, "Give new_data and new_y together.", new_y=y)
    refuse(calibration, r, data, "new_y must have a value, not missing, for each row of new_data.", new_data=data, new_y=y[:5])
    refuse(calibration, r, data, "new_y_upper is for models built with censored or y_upper", new_data=data, new_y=y, new_y_upper=y)
    refuse(calibration, r, data, "new_exposure is for count models.", new_data=data, new_y=y, new_exposure=[1.0])
    refuse(calibration, r, data, "new_data has rows with missing values", new_data=incomplete, new_y=y)
    refuse(calibration, models["log"], data, "new_y must be positive: the model is one of log(y).", new_data=data, new_y=[0.0] * n)
    refuse(calibration, models["poisson"], data, "new_y must have whole numbers: the model is of counts.", new_data=data, new_y=[0.5] * n)
    refuse(calibration, models["multiclass"], data, "new_y has levels the model was not trained on", new_data=data, new_y=[3.0] * n)
    refuse(calibration, models["quantile"], data, "check_calibration() does not support quantile models (this one was built with quantile = 0.3): it models one quantile")
    refuse(calibration, r, data, "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).", k_folds=81)
    refuse(calibration, r, data, "k_folds must be at least 2", k_folds=NA)
    refuse(calibration, r, data, "folds_vec must have at least two folds.", folds_vec=[4] * n)
    refuse(calibration, r, data, "folds_vec must have the fold of each of the 80 training rows", folds_vec=[1, 2])
    refuse(calibration, r, data, "conf_level", conf_level=1.0)
    refuse(calibration, r, data, "num_bins", num_bins=1)
    refuse(calibration, r, data, "num_groups must be at least 1", num_groups=0)
    refuse(calibration, r, data, "coverage_level must be between 0 and 1", coverage_level=1.0)
    refuse(predictive, models["class"], data, "for the probabilities of a classification model see check_calibration().")
    refuse(predictive, models["censored"], data, "check_posterior_predictive() does not support censored responses")
    refuse(predictive, r, data, "statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)", statistics=["median"])
    refuse(regions, models["ordinal"], data, "binary classification models, not for ordinal ones, which have an error per level.")
    refuse(regions, models["censored"], data, "does not support censored responses, whose errors are not known")
    refuse(regions, r, data, "search_in must have a row for each of the 80 records; it has 5.", search_in=table_of({"a": [1.0] * 5}, 5))
    refuse("bart_check_extrapolation", models["poisson"], data, "for models of bartMachine()", new_data=data)
    refuse("bart_check_extrapolation", r, data, "new_data")
    small, out = CheckOptions(), ptr()
    lib.bart_check_options_default(c.byref(small), c.c_size_t(8))
    small.size = 8
    refused(lib.bart_check_calibration(MODEL, r[1], data, c.byref(small), 1, None, None, c.byref(out)), "bart_check_options_default()")
    refused(lib.bart_check_calibration(9, r[1], data, None, 1, None, None, c.byref(out)), "model_type")
    refused(lib.bart_check_calibration(MODEL, None, data, None, 1, None, None, c.byref(out)), "there is no model")
    # the progress function stops it, whatever the model
    stop = Progress(lambda share, user: 1)
    for name in ("regression", "mixed", "ordinal", "multiclass", "poisson", "hurdle"):
        assert lib.bart_check_calibration(*models[name], data, None, 1, stop, None, c.byref(out)) == 3, name
    assert lib.bart_check_causal_assumptions(*effect, data, None, 1, stop, None, c.byref(out)) == 3


def of_figures(discrete, effect):
    """Every figure is made; plot_gallery draws them"""
    checks = [(run("bart_check_calibration", models["ordinal"], data, k_folds=3), 1), (run("bart_check_calibration", models["regression"], data, k_folds=3), 1),
              (run("bart_check_posterior_predictive", models["poisson"], data), 1), (run("bart_check_survival_predictions", discrete, data, k_folds=3), 2),
              (run("bart_check_causal_assumptions", effect, data, model_propensity=1), 3), (run("bart_check_systematic_error_regions", models["mixed"], data, k_folds=3), 1),
              (run("bart_check_extrapolation", models["mixed"], data, new_data=data), 1), (run("bart_log_predictive_density", models["mixed"], data, k_folds=3), 0)]
    import json
    for found, number in checks:
        assert lib.bart_num_check_figures(found.handle) == number
        for which in range(number):
            figure = ptr()
            check(lib.bart_plot_check(found.handle, which, c.byref(figure)))
            described = json.loads(text_of(lib.bart_figure_json, figure))
            assert described["panels"] and all(p["layers"] for p in described["panels"])
            lib.bart_figure_free(figure)
        refused(lib.bart_plot_check(found.handle, number, c.byref(ptr())), "no such figure")
    assert lib.bart_num_check_figures(None) == -1


of_calibration_and_density()
of_predictive()
discrete = of_survival()
effect = of_causal()
of_regions_and_extrapolation()
of_refusals(discrete, effect)
of_figures(discrete, effect)
one = repr(run("bart_check_calibration", models["mixed"], data, k_folds=3).numbers)  # as text: a NaN is not equal to itself
threads = 1
assert repr(run("bart_check_calibration", models["mixed"], data, k_folds=3).numbers) == one
# a model of log(y) that cross-validation chose, of one point here, keeps its data for the checks as the same model fitted directly
cv, tuned, stats = CvOptions(), ptr(), ptr()
lib.bart_cv_options_default(c.byref(cv), c.c_size_t(c.sizeof(cv)))
cv.num_trees_cvs, cv.num_num_trees_cvs, cv.k_cvs, cv.num_k_cvs = array(i32, [SETTINGS["num_trees"]]), 1, array(f64, [2.0]), 1
cv.nu_cvs, cv.q_cvs, cv.num_nu_q_cvs, cv.num_folds = array(f64, [3.0]), array(f64, [0.9]), 1, 3
check(lib.bart_fit_extended_cv(data, array(f64, of["time"]), c.byref(options_default(**{**SETTINGS, "response_transform": 1})), c.byref(cv), threads, None, None, c.byref(tuned), c.byref(stats)))
for function in ("bart_check_calibration", "bart_log_predictive_density", "bart_check_posterior_predictive"):
    first, second = (repr(run(function, m, data).numbers) for m in (models["log"], (EXTENDED, tuned)))
    assert first == second, function
left = sorted(set(want) - used) + sorted(set(want_text) - used)
assert not left, ("not compared", left)
for name, *found in failures[:25]:
    print("DIFFERS", name, *found, sep="\n  " if len(found) > 1 else " ")
print(f"{num_compared} results compared with R, {len(failures)} differ")
sys.exit(1 if failures else 0)
