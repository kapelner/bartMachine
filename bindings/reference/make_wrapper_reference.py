"""Writes the reference models of the models built on the existing fits (causal effects, survival, competing risks, recurrent events,
hurdle): python3 make_wrapper_reference.py <libbart.so>. check_wrappers_in_r.R checks that R fits the same files and predicts the same
numbers."""
import ctypes as c
import math
import random
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent / "wrappers"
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
                ("event_level", c.c_char_p), ("num_time_points", I), ("log_transform", I),
                ("negative_binomial", I), ("exposure", c.POINTER(D)), ("prior_sd", D), ("dispersion_prior", D * 2), ("sparse_covariates_only", I)]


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


# the data: 80 subjects with x1, x2 (numbers) and g (a factor)
random.seed(2026)
n = 80
x1 = [round(random.random(), 4) for _ in range(n)]
x2 = [round(random.random(), 4) for _ in range(n)]
g = [random.choice("abc") for _ in range(n)]
z = [int(random.random() < 1 / (1 + math.exp(-(a - 0.5)))) for a in x1]
y = [round(2 * b + t * (1 + a) + random.gauss(0, 0.3), 4) for a, b, t in zip(x1, x2, z)]
time = [round(random.expovariate(math.exp(a)), 3) + 0.01 for a in x1]
event = [int(random.random() < 0.7) for _ in range(n)]
cause = [0 if e == 0 else 1 + int(random.random() < b) for e, b in zip(event, x2)]
end_time = [round(random.uniform(2, 5), 2) for _ in range(n)]
histories = []
for a, end in zip(x1, end_time):
    k = int(random.random() * (2 + 2 * a))
    histories.append(sorted({round(random.uniform(0, end), 2) for _ in range(k)}))
yh = [round(math.exp(b + random.gauss(0, 0.3)), 4) if random.random() < 1 / (1 + math.exp(-(2 * a - 1))) else 0.0 for a, b in zip(x1, x2)]

HERE.mkdir(exist_ok=True)
columns = {"x1": x1, "x2": x2, "g": g, "treatment": z, "y": y, "time": time, "event": event, "cause": cause, "end_time": end_time, "y_hurdle": yh}
with open(HERE / "data.csv", "w", newline="\n") as f:
    f.write(",".join(columns) + "\n")
    for i in range(n):
        f.write(",".join(v[i] if isinstance(v[i], str) else text(v[i]) if isinstance(v[i], float) else str(v[i]) for v in columns.values()) + "\n")
with open(HERE / "event_times.csv", "w", newline="\n") as f:
    f.write("subject,time\n")
    for i, h in enumerate(histories):
        for t in h:
            f.write(f"{i + 1},{text(t)}\n")
settings = {"num_trees": 10, "num_burn_in": 50, "num_samples": 100, "num_chains": 2, "seed": 7, "sparse": 1, "sample_k": -1}
(HERE / "options.txt").write_text("".join(f"{k}={v}\n" for k, v in settings.items()) + "num_time_points=8 (survival and competing risks)\n",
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


X, first, second = table(range(n)), table(range(10)), table(range(10, 20))
o = Options()
lib.bart_options_default(c.byref(o), c.c_size_t(c.sizeof(Options)))
for k, v in settings.items():
    setattr(o, k, v)
o.has_seed = 1
w = WrapperOptions()
lib.bart_wrapper_options_default(c.byref(w), c.c_size_t(c.sizeof(WrapperOptions)))


def results(r):
    out = {}
    for i in range(lib.bart_results_count(r)):
        out[lib.bart_results_name(r, i).decode()] = lib.bart_results_values(r, i)[:lib.bart_results_length(r, i)]
    lib.bart_results_free(r)
    return out


def finish(name, m, predictions):
    check(lib.bart_wrapper_save(m, str(HERE / f"{name}.bart").encode()))
    loaded = c.c_void_p()
    check(lib.bart_wrapper_load(str(HERE / f"{name}.bart").encode(), c.byref(loaded)))
    with open(HERE / f"{name}_predictions.txt", "w", newline="\n") as f:
        for label, r in predictions(loaded):
            for key, values in results(r).items():
                f.write(f"{label}.{key} " + " ".join(text(v) for v in values) + "\n")
    lib.bart_wrapper_free(loaded)
    lib.bart_wrapper_free(m)


m, r = c.c_void_p(), c.c_void_p()
check(lib.bart_fit_causal(X, (D * n)(*z), (D * n)(*y), c.byref(o), c.byref(w), 1, None, None, c.byref(m)))


def causal(model):
    check(lib.bart_wrapper_causal_effects(model, first, None, D(0.95), 1, c.byref(r)))
    yield "effects", r


finish("causal", m, causal)
w.sparse_covariates_only = 1
check(lib.bart_fit_causal(X, (D * n)(*z), (D * n)(*y), c.byref(o), c.byref(w), 1, None, None, c.byref(m)))
finish("causal_sparse_covariates_only", m, causal)
w.sparse_covariates_only = 0
w.num_time_points = 8
for name, codes in (("survival", event), ("competing_risks", cause)):
    check(lib.bart_fit_events(X, (D * n)(*time), (I * n)(*codes), c.byref(o), c.byref(w), 1, None, None, c.byref(m)))

    def events(model):
        check(lib.bart_wrapper_event_curves(model, first, D(math.nan), D(0.95), 1, c.byref(r)))
        yield "curves", r
        check(lib.bart_wrapper_hazard_ratio(model, first, second, 1, D(0.95), 1, c.byref(r)))
        yield "hazard_ratio", r

    finish(name, m, events)
w.num_time_points = 0
offsets = [0]
for h in histories:
    offsets.append(offsets[-1] + len(h))
flat = [t for h in histories for t in h]
check(lib.bart_fit_recurrent(X, (I * (n + 1))(*offsets), (D * len(flat))(*flat), (D * n)(*end_time), c.byref(o), c.byref(w), 1, None, None,
                             c.byref(m)))


def recurrent(model):
    check(lib.bart_wrapper_recurrent(model, first, (I * 11)(*offsets[:11]), (D * len(flat))(*flat), (D * 10)(*end_time[:10]), D(0.95), 1,
                                     c.byref(r)))
    yield "recurrent", r


finish("recurrent", m, recurrent)
check(lib.bart_fit_hurdle(X, (D * n)(*yh), c.byref(o), c.byref(w), 1, None, None, c.byref(m)))


def hurdle(model):
    check(lib.bart_wrapper_hurdle(model, first, D(0.95), None, 0, 1, c.byref(r)))
    yield "hurdle", r


finish("hurdle", m, hurdle)
print("made with the engine", lib.bart_version().decode())
