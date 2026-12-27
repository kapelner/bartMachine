#!/usr/bin/env python3
"""Loads a built libbart with nothing but ctypes and checks it against the reference model, exactly (==):

    python3 scripts/check_native_library.py LIBRARY [REFERENCE_DIR]

REFERENCE_DIR defaults to bindings/reference/regression. The library loads model.bart and predicts the rows of data.csv: the posterior means, the
95% credible intervals and the exact 95% prediction intervals must be those of predictions.csv to the last bit. This is what the release
workflows run on each platform's runner (.github/workflows/native-libraries.yml), outside the build environment, so that a library that needs a
runtime the user's machine lacks (libgomp, libomp, vcomp140.dll, MinGW's DLLs) fails here."""
import csv
import ctypes
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def main():
    if len(sys.argv) not in (2, 3):
        sys.exit(__doc__)
    library = Path(sys.argv[1]).resolve()
    ref = Path(sys.argv[2]) if len(sys.argv) == 3 else ROOT / "bindings" / "reference" / "regression"
    # On Windows, Python (3.8+) looks for the DLL's dependencies only in the system's folders and the DLL's own, not on PATH: a runtime of
    # MinGW or MSVC that is not linked in fails here, as it would for a user.
    lib = ctypes.CDLL(str(library))
    lib.bart_version.restype = ctypes.c_char_p
    lib.bart_last_error.restype = ctypes.c_char_p
    lib.bart_table_new.restype = ctypes.c_void_p
    lib.bart_table_new.argtypes = [ctypes.c_int32]
    lib.bart_table_free.argtypes = [ctypes.c_void_p]
    lib.bart_table_add_numbers.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.POINTER(ctypes.c_double)]
    lib.bart_table_add_factor.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.POINTER(ctypes.c_int32),
                                          ctypes.POINTER(ctypes.c_char_p), ctypes.c_int32]
    lib.bart_load.argtypes = [ctypes.c_char_p, ctypes.POINTER(ctypes.c_void_p)]
    lib.bart_free.argtypes = [ctypes.c_void_p]
    lib.bart_predict.argtypes = [ctypes.c_void_p, ctypes.c_void_p, ctypes.c_int32, ctypes.POINTER(ctypes.c_double)]
    lib.bart_credible_intervals.argtypes = [ctypes.c_void_p, ctypes.c_void_p, ctypes.c_double, ctypes.c_int32,
                                            ctypes.POINTER(ctypes.c_double)]
    lib.bart_prediction_intervals.argtypes = [ctypes.c_void_p, ctypes.c_void_p, ctypes.c_double, ctypes.c_int32, ctypes.c_int32,
                                              ctypes.POINTER(ctypes.c_double)]

    def ok(status, what):
        if status != 0:
            sys.exit(f"{what} failed ({status}): {lib.bart_last_error().decode()}")

    print(f"{library}: engine {lib.bart_version().decode()}")
    with open(ref / "data.csv", newline="") as f:
        rows = list(csv.DictReader(f))
    with open(ref / "predictions.csv", newline="") as f:
        want = list(csv.DictReader(f))
    n = len(rows)
    doubles = ctypes.c_double * n
    x1 = doubles(*(float(r["x1"]) for r in rows))
    x2 = doubles(*(float(r["x2"]) for r in rows))
    levels = sorted({r["group"] for r in rows}, key=str.encode)
    codes = (ctypes.c_int32 * n)(*(levels.index(r["group"]) for r in rows))
    names = (ctypes.c_char_p * len(levels))(*(level.encode() for level in levels))

    model = ctypes.c_void_p()
    ok(lib.bart_load(str(ref / "model.bart").encode(), ctypes.byref(model)), "bart_load")
    table = lib.bart_table_new(n)
    ok(lib.bart_table_add_numbers(table, b"x1", x1), "bart_table_add_numbers")
    ok(lib.bart_table_add_numbers(table, b"x2", x2), "bart_table_add_numbers")
    ok(lib.bart_table_add_factor(table, b"group", codes, names, len(levels)), "bart_table_add_factor")
    mean, credible, prediction = doubles(), (ctypes.c_double * (2 * n))(), (ctypes.c_double * (2 * n))()
    ok(lib.bart_predict(model, table, 2, mean), "bart_predict")
    ok(lib.bart_credible_intervals(model, table, 0.95, 2, credible), "bart_credible_intervals")
    ok(lib.bart_prediction_intervals(model, table, 0.95, 0, 2, prediction), "bart_prediction_intervals")
    lib.bart_table_free(table)
    lib.bart_free(model)

    got = {"mean": list(mean)}
    # num_rows x 2, column-major: the lower ends, then the upper ends
    for name, values in (("credible", credible), ("prediction", prediction)):
        got[name + "_lower"], got[name + "_upper"] = list(values[:n]), list(values[n:])
    differ = 0
    for column, values in got.items():
        for i, (g, w) in enumerate(zip(values, (float(r[column]) for r in want))):
            if g != w:
                differ += 1
                if differ <= 10:
                    print(f"row {i + 1}, {column}: {g!r}, want {w!r}")
    if differ:
        sys.exit(f"{differ} of {5 * n} numbers differ from {ref / 'predictions.csv'}")
    print(f"all {5 * n} numbers equal those of {ref / 'predictions.csv'}")


if __name__ == "__main__":
    main()
