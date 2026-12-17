"""Fits and uses a model through the C interface from Python, with nothing but ctypes: python3 test_from_python.py <library>"""
import ctypes as c
import math
import random
import sys

lib = c.CDLL(sys.argv[1])


class Options(c.Structure):
    _fields_ = [("size", c.c_size_t), ("classification", c.c_int32), ("num_trees", c.c_int32), ("num_burn_in", c.c_int32),
                ("num_samples", c.c_int32), ("alpha", c.c_double), ("beta", c.c_double), ("k", c.c_double),
                ("q", c.c_double), ("nu", c.c_double), ("mh_prob_steps", c.c_double * 3), ("num_chains", c.c_int32),
                ("thin", c.c_int32), ("num_cuts", c.c_int32), ("dispersed_starts", c.c_int32), ("change_any_node", c.c_int32), ("sample_k", c.c_int32), ("sparse", c.c_int32),
                ("num_warm_start", c.c_int32), ("factor_orders", c.c_int32),
                ("use_missing_data", c.c_int32), ("missing_indicators", c.c_int32), ("s_sq_y", c.c_int32),
                ("sig_sq_est", c.c_double), ("has_seed", c.c_int32), ("seed", c.c_int32), ("cov_prior_vec", c.POINTER(c.c_double)),
                ("num_interaction_groups", c.c_int32), ("interaction_group_starts", c.POINTER(c.c_int32)),
                ("interaction_columns", c.POINTER(c.c_int32))]


lib.bart_table_new.restype = c.c_void_p
lib.bart_last_error.restype = c.c_char_p
lib.bart_version.restype = c.c_char_p
Progress = c.CFUNCTYPE(c.c_int, c.c_double, c.c_void_p)


def check(status):
    if status != 0:
        raise RuntimeError(lib.bart_last_error().decode())


random.seed(1)
n = 300
x = [[random.random() for _ in range(n)] for _ in range(3)]
y = [10 * math.sin(math.pi * x[0][i] * x[1][i]) + 5 * x[2][i] + random.gauss(0, 0.5) for i in range(n)]
numbers = [(c.c_double * n)(*col) for col in x]
table = c.c_void_p(lib.bart_table_new(n))
for name, col in zip([b"x1", b"x2", b"x3"], numbers):
    check(lib.bart_table_add_numbers(table, name, col))
options = Options()
lib.bart_options_default(c.byref(options), c.c_size_t(c.sizeof(Options)))
assert options.size == c.sizeof(Options) and options.num_trees == 50
options.has_seed, options.seed = 1, 1

shares = []
model = c.c_void_p()
check(lib.bart_fit(table, (c.c_double * n)(*y), c.byref(options), 2, Progress(lambda share, user: shares.append(share) or 0), None,
                   c.byref(model)))
mean, interval = (c.c_double * n)(), (c.c_double * (2 * n))()
check(lib.bart_predict(model, table, 2, mean))
check(lib.bart_prediction_intervals(model, table, c.c_double(0.95), 500, 2, interval))
rmse = math.sqrt(sum((a - b) ** 2 for a, b in zip(mean, y)) / n)
covered = sum(interval[i] <= y[i] <= interval[n + i] for i in range(n)) / n
assert rmse < 0.6, rmse
assert covered > 0.9, covered
try:
    options.alpha = 2
    check(lib.bart_fit(table, (c.c_double * n)(*y), c.byref(options), 2, None, None, c.byref(c.c_void_p())))
    raise AssertionError("alpha = 2 was accepted")
except RuntimeError as e:
    assert "alpha" in str(e)
lib.bart_free(model)
lib.bart_table_free(table)
print(f"bart {lib.bart_version().decode()} from Python {sys.version.split()[0]}: RMSE {rmse:.3f}, {covered:.0%} of the intervals cover, "
      f"{len(shares)} calls of the progress function")
