#!/usr/bin/env python3
"""Writes the reference models that the tests of every binding reproduce: python3 make_reference.py <libbart.so>

Run it only when the engine's seeded results change on purpose, and commit what it writes. See README.md."""
import ctypes as c
import math
import random
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.argv, library = sys.argv[:1], sys.argv[1]
I, D = c.c_int32, c.c_double


class Options(c.Structure):
    _fields_ = ([("size", c.c_size_t)] + [(n, I) for n in ("classification", "num_trees", "num_burn_in", "num_samples")]
                + [(n, D) for n in ("alpha", "beta", "k", "q", "nu")] + [("mh_prob_steps", D * 3)]
                + [(n, I) for n in ("num_chains", "thin", "num_cuts", "dispersed_starts", "change_any_node", "sample_k", "sparse", "num_warm_start",
                                    "factor_orders", "use_missing_data", "missing_indicators", "s_sq_y")]
                + [("sig_sq_est", D), ("has_seed", I), ("seed", I), ("cov_prior_vec", c.POINTER(D)), ("num_interaction_groups", I),
                   ("interaction_group_starts", c.POINTER(I)), ("interaction_columns", c.POINTER(I))])


lib = c.CDLL(library)
lib.bart_table_new.restype = c.c_void_p
lib.bart_last_error.restype = lib.bart_version.restype = lib.bart_feature_name.restype = c.c_char_p


def check(status):
    if status:
        raise RuntimeError(lib.bart_last_error().decode())


def text(v):
    # %.17g, which every language's parser reads back exactly (R's misreads some of Python's shortest decimals by 1 ulp)
    return "" if v is None or (isinstance(v, float) and math.isnan(v)) else "%.17g" % v if isinstance(v, float) else str(v)


def write(path, header, columns):
    lines = [",".join(header)] + [",".join(text(v) for v in row) for row in zip(*columns)]
    path.write_text("\n".join(lines) + "\n", newline="\n")


def make(name, names, columns, y, settings):
    to = HERE / name
    to.mkdir(exist_ok=True)
    n = len(y)
    write(to / "data.csv", names + ["y"], columns + [y])
    (to / "options.txt").write_text("".join(f"{k}={v}\n" for k, v in settings.items()), newline="\n")
    table, keep = c.c_void_p(lib.bart_table_new(n)), []
    for column, values in zip(names, columns):
        if any(isinstance(v, str) for v in values):
            levels = sorted({v for v in values if v is not None})
            codes = (I * n)(*[-1 if v is None else levels.index(v) for v in values])
            check(lib.bart_table_add_factor(table, column.encode(), codes, (c.c_char_p * len(levels))(*[v.encode() for v in levels]), len(levels)))
        else:
            keep.append((D * n)(*values))
            check(lib.bart_table_add_numbers(table, column.encode(), keep[-1]))
    options = Options()
    lib.bart_options_default(c.byref(options), c.c_size_t(c.sizeof(Options)))
    for k, v in settings.items():
        setattr(options, k, v)
    options.has_seed = 1
    model, response = c.c_void_p(), (D * n)(*[float(v) for v in y])
    check(lib.bart_fit(table, response, c.byref(options), 1, None, None, c.byref(model)))
    draws, features = lib.bart_num_samples(model), lib.bart_num_features(model)
    mean, credible, future = (D * n)(), (D * (2 * n))(), (D * (2 * n))()
    check(lib.bart_predict(model, table, 1, mean))
    check(lib.bart_credible_intervals(model, table, D(0.95), 1, credible))
    header, results = ["mean", "credible_lower", "credible_upper"], [mean[:], credible[:n], credible[n:]]
    if not settings.get("classification"):
        check(lib.bart_prediction_intervals(model, table, D(0.95), 0, 1, future))
        header, results = header + ["prediction_lower", "prediction_upper"], results + [future[:n], future[n:]]
        sigsqs = (D * draws)()
        check(lib.bart_sigsqs(model, sigsqs))
        write(to / "sigsqs.csv", ["sigsq"], [sigsqs[:]])
    write(to / "predictions.csv", header, results)
    # R's bartMachineArr(model, R = 3): the model and 2 replicates, their predictions averaged
    replicates, average = (c.c_void_p * 2)(), (D * n)()
    check(lib.bart_replicates(table, response, c.byref(options), 2, 1, None, None, replicates))
    check(lib.bart_average_prediction((c.c_void_p * 3)(model, replicates[0], replicates[1]), 3, table, 1, average))
    write(to / "array_predictions.csv", ["mean"], [average[:]])
    for r in replicates:
        lib.bart_free(c.c_void_p(r))
    posterior = (D * (n * draws))()
    check(lib.bart_posterior(model, table, 1, posterior))
    write(to / "posterior_row1.csv", ["draw"], [posterior[::n]])
    counts = (I * (draws * features))()
    check(lib.bart_split_counts(model, counts))
    write(to / "split_counts.csv", [lib.bart_feature_name(model, j).decode() for j in range(features)],
          [counts[j * draws:(j + 1) * draws] for j in range(features)])
    if settings.get("classification"):
        # without labels, as a fit of 0/1 codes through the C interface is saved (version 2), then with those of R's factor(y, levels = c(1, 0))
        check(lib.bart_save(model, str(to / "model_v2.bart").encode()))
        check(lib.bart_set_labels(model, (c.c_char_p * 2)(b"1", b"0")))
    check(lib.bart_save(model, str(to / "model.bart").encode()))
    check(lib.bart_save_version(model, str(to / "model_v1.bart").encode(), 1))
    lib.bart_free(model)
    lib.bart_table_free(table)


random.seed(2026)
n = 60
x1, x2 = [round(random.random(), 4) for _ in range(n)], [round(random.random(), 4) for _ in range(n)]
group = [random.choice(["red", "green", "blue"]) for _ in range(n)]
y = [round(10 * math.sin(math.pi * a * b) + 3 * (g == "red") + random.gauss(0, 0.5), 4) for a, b, g in zip(x1, x2, group)]
small = {"num_trees": 10, "num_burn_in": 50, "num_samples": 100, "num_chains": 2, "sparse": 1, "sample_k": -1}  # the 2.3.0 defaults, written out for readers of options.txt
make("regression", ["x1", "x2", "group"], [x1, x2, group], y, {**small, "seed": 11})
m1 = [math.nan if i % 9 == 0 else v for i, v in enumerate(x1)]
mg = [None if i % 13 == 0 else g for i, g in enumerate(group)]
make("classification", ["x1", "x2", "group"], [m1, x2, mg], [int(v > 5) for v in y],
     {**small, "seed": 12, "classification": 1, "use_missing_data": 1, "missing_indicators": 1})
print("made with the engine", lib.bart_version().decode())
