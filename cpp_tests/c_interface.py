"""The C interface through ctypes, for test_studies.py and test_extended.py: python3 test_....py <library> <bindings/reference>"""
import ctypes as c
import math
import sys
from pathlib import Path

lib = c.CDLL(sys.argv[1])
reference = Path(sys.argv[2])
i32, f64, ptr = c.c_int32, c.c_double, c.c_void_p


class Options(c.Structure):
    _fields_ = [("size", c.c_size_t), ("classification", i32), ("num_trees", i32), ("num_burn_in", i32), ("num_samples", i32), ("alpha", f64), ("beta", f64),
                ("k", f64), ("q", f64), ("nu", f64), ("mh_prob_steps", f64 * 3), ("num_chains", i32), ("thin", i32), ("num_cuts", i32), ("dispersed_starts", i32),
                ("change_any_node", i32), ("sample_k", i32), ("sparse", i32), ("num_warm_start", i32), ("factor_orders", i32), ("use_missing_data", i32),
                ("missing_indicators", i32), ("s_sq_y", i32), ("sig_sq_est", f64), ("has_seed", i32), ("seed", i32), ("cov_prior_vec", ptr),
                ("num_interaction_groups", i32), ("interaction_group_starts", ptr), ("interaction_columns", ptr), ("keep_leaf_y_avg", i32), ("response_transform", i32),
                # added in 2.4.0
                ("quantile", f64), ("nonparametric_errors", i32), ("error_prior_nu", f64), ("error_prior_q", f64), ("error_prior_mean_scale", f64),
                ("error_prior_max_clusters", f64), ("error_prior_power", f64), ("error_prior_concentration", f64)]


class CvOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("num_trees_cvs", ptr), ("num_num_trees_cvs", i32), ("k_cvs", ptr), ("num_k_cvs", i32), ("nu_cvs", ptr), ("q_cvs", ptr),
                ("num_nu_q_cvs", i32), ("alpha_cvs", ptr), ("num_alpha_cvs", i32), ("num_cuts_cvs", ptr), ("num_num_cuts_cvs", i32), ("folds", ptr),
                ("num_folds", i32), ("search", i32), ("search_budget", i32), ("loss", i32), ("prob_rule", f64), ("cv_chain_share", f64), ("share_models", i32),
                # added in 2.4.0
                ("sample_k_cvs", ptr), ("num_sample_k_cvs", i32), ("sparse_cvs", ptr), ("num_sparse_cvs", i32),
                ("heteroskedastic_cvs", ptr), ("num_heteroskedastic_cvs", i32)]


class ExtendedOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("linear_covariates", ptr), ("num_linear_covariates", i32), ("random_intercepts", c.c_char_p), ("y_upper", ptr),
                ("heteroskedastic", i32), ("num_variance_trees", i32), ("ordinal_link", i32), ("prob_rule", f64),
                ("variance_prior_sd", f64)]  # added in 2.4.0: the tests with a struct of their own that lacks it are programs compiled before


class MulticlassOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("method", i32), ("class_order", ptr), ("num_class_order", i32), ("reference_class", i32), ("gamma_variance", f64),
                ("phi_df", f64), ("phi_scale", f64), ("num_mc", i32)]


class WrapperOptions(c.Structure):
    _fields_ = [("size", c.c_size_t), ("conf_level", f64), ("added_weights", ptr), ("num_added_weights", i32), ("binary", i32), ("propensity", i32),
                ("propensity_scores", ptr), ("overlap_chisq", i32), ("overlap_cut", f64), ("exclude_flagged", i32), ("event_level", c.c_char_p),
                ("num_time_points", i32), ("log_transform", i32), ("negative_binomial", i32), ("exposure", ptr), ("prior_sd", f64), ("dispersion_prior", f64 * 2), ("sparse_covariates_only", i32)]


for name in ("bart_table_new", "bart_results_values", "bart_results_name"):
    getattr(lib, name).restype = ptr
lib.bart_last_error.restype = c.c_char_p
lib.bart_results_length.restype = c.c_int64
Progress = c.CFUNCTYPE(c.c_int, f64, ptr)
kept = []  # what the library reads later


def check(status):
    if status != 0:
        raise RuntimeError(lib.bart_last_error().decode())


def refused(status, *words):
    assert status == 1, status
    assert all(w in lib.bart_last_error().decode() for w in words), lib.bart_last_error()


def array(kind, values):
    kept.append((kind * len(values))(*values))
    return c.cast(kept[-1], ptr)


def table_of(columns, n):
    t = ptr(lib.bart_table_new(n))
    for name, values in columns.items():
        if any(isinstance(v, str) for v in values):
            levels = sorted({v for v in values if isinstance(v, str)})
            codes = [levels.index(v) if isinstance(v, str) else -1 for v in values]
            check(lib.bart_table_add_factor(t, name.encode(), array(i32, codes[:n]), (c.c_char_p * len(levels))(*[l.encode() for l in levels]), len(levels)))
        else:
            check(lib.bart_table_add_numbers(t, name.encode(), array(f64, values[:n])))
    return t


def results(r):
    out = {}
    for i in range(lib.bart_results_count(r)):
        values = c.cast(ptr(lib.bart_results_values(r, i)), c.POINTER(f64))
        out[c.string_at(lib.bart_results_name(r, i)).decode()] = values[:lib.bart_results_length(r, i)]
    return out


def text_of(f, *args):
    size = c.c_size_t()
    check(f(*args, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(f(*args, buffer, c.byref(size)))
    return buffer.value.decode()


def options_default(**given):
    o = Options()
    lib.bart_options_default(c.byref(o), c.c_size_t(c.sizeof(o)))
    for key, value in given.items():
        setattr(o, key, value)
    return o


def numbers_in(path):
    """The lines "<name> <numbers>" of a reference file"""
    return {row.split(" ")[0]: [float(v) for v in row.split(" ")[1:]] for row in path.read_text().splitlines()}


def texts_in(path):
    """The texts of a reference file, each after a line "== <name>" """
    texts, name = {}, None
    for row in path.read_text().splitlines():
        if row.startswith("== "):
            name = row[3:]
            texts[name] = []
        else:
            texts[name].append(row)
    return texts


def differs(want, values, tolerance=0.0):
    """The first position at which the numbers are not those of the reference, or None"""
    if len(want) != len(values):
        return f"{len(want)} numbers, not {len(values)}"
    for i, (a, b) in enumerate(zip(want, values)):
        if not (a == b or (math.isnan(a) and math.isnan(b)) or abs(a - b) <= tolerance * abs(a)):
            return i, a, b
    return None
