"""The C interface, which the packages of all languages are layers over, predicts on a GPU, chosen by bart_set_gpu():
python3 test_gpu_from_python.py <library> <GPU library> (that of fake_gpu.cpp, whose GPU is the CPU, or of gpu/build.sh)"""
import ctypes as c
import os
import random
import sys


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


lib = c.CDLL(sys.argv[1])
lib.bart_table_new.restype = c.c_void_p
lib.bart_last_error.restype = c.c_char_p
random.seed(1)
columns = []  # the table reads the numbers where they are
N, SAMPLES = 3000, 400  # 60 million trees times rows: enough for the GPU to be used


def check(status):
    if status != 0:
        raise RuntimeError(lib.bart_last_error().decode())


def table_of(rows):
    table = c.c_void_p(lib.bart_table_new(rows))
    for name in (b"x1", b"x2"):
        columns.append((c.c_double * rows)(*[random.random() for _ in range(rows)]))
        check(lib.bart_table_add_numbers(table, name, columns[-1]))
    return table


options = Options()
lib.bart_options_default(c.byref(options), c.c_size_t(c.sizeof(Options)))
options.num_burn_in, options.num_samples = 50, SAMPLES
y = (c.c_double * 200)(*[random.gauss(0, 1) for _ in range(200)])
model, train, new = c.c_void_p(), table_of(200), table_of(N)
check(lib.bart_fit(train, y, c.byref(options), 1, None, None, c.byref(model)))


def predictions():
    draws, mean, intervals = (c.c_double * (N * SAMPLES))(), (c.c_double * N)(), (c.c_double * (2 * N))()
    check(lib.bart_posterior(model, new, 2, draws))
    check(lib.bart_predict(model, new, 2, mean))
    check(lib.bart_credible_intervals(model, new, c.c_double(0.95), 2, intervals))
    return bytes(draws), bytes(mean), bytes(intervals)


on_cpu = predictions()
os.environ.update(BARTMACHINE_GPU_LIBRARY=sys.argv[2], FAKE_GPUS="nvidia:cuda:1")


def text_of(function):
    size = c.c_size_t()
    check(function(None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(function(buffer, c.byref(size)))
    return buffer.value.decode()


assert text_of(lib.bart_gpu_status) == "CPU (no GPU was asked for)"
assert lib.bart_set_gpu(b"cuda") != 0 and "gpu must be auto, off" in lib.bart_last_error().decode()
check(lib.bart_set_gpu(b"auto"))
devices = [line.split("\t") for line in text_of(lib.bart_gpu_devices).splitlines()]
assert devices and all(len(d) == 6 and int(d[5]) > 0 for d in devices), devices
assert text_of(lib.bart_gpu_status).endswith("not used yet")
on_gpu = predictions()
status = text_of(lib.bart_gpu_status)
assert status.startswith(devices[0][0]), status
print(devices, status)
assert on_gpu == on_cpu, "a GPU with double precision must give the same bits"
fake = c.CDLL(sys.argv[2])
if hasattr(fake, "fake_gpu_calls"):
    calls = fake.fake_gpu_calls()
    assert calls >= 2, f"the GPU was asked {calls} times"
    print(f"the GPU was asked {calls} times, and gave the bits of the CPU")
lib.bart_free(model)
lib.bart_table_free(train)
lib.bart_table_free(new)
