"""Runs inside real Stata, from the driver that run_in_stata.py makes of bartmachine_vignette.do: after each line of the do-file (after_line) and at
the end of each block (end_block) it keeps what vignette_run.record_all needs, and at the end (finish) writes it to a JSON file. vignette_run.py
--compare-dump FILE then records the vignette's numbers from it with the same code as for its own run, and compares them with R's."""
import json
import math

import sfi

# the variables, e(), r() and local macros that vignette_run.record_all reads (the names it uses)
VARIABLES = ["oof1", "yhat_cv", "ci_lo", "ci_hi", "pi_lo", "pi_hi", "covered", "covered_y", "lo", "hi", "yhat_demo", "pr", "c", "yhat", "pzero", "pmean", "cate",
             "ate", "beta_x1", "dispersion", "aft", "naive", "sd_hat", "f", "yhat_plain", "yhat_het", "inside_plain", "inside_het", "third", "below", "above",
             "below_any_shape", "above_any_shape", "below_normal", "above_normal", "q05", "true_q05", "q95", "true_q95", "grid", "truth", "density",
             "ci_lower_bd", "ci_upper_bd", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "setosa", "versicolor", "virginica",
             "poor", "fair", "good", "excellent", "effect", "feature", "w2", "c_rmst_mean", "c_rmst_sd", "c_rmst_lower", "c_rmst_upper",
             "x", "end_time", "observed", "expected", "lower", "upper"]
VARIABLES += [f"s{j}" for j in range(1, 7)] + [f"c_s{j}" for j in range(1, 5)] + [f"c_median_{what}" for what in ("estimate", "lower", "upper")]
VARIABLES += [f"cutpoint{j}" for j in range(1, 4)] + [f"r_i{cause}_{j}" for cause in (1, 2) for j in (5, 10, 15)]
E_NAMES = ["rhat", "ess_bulk", "ess_tail", "num_treated", "num_flagged", "estimates", "times", "sigsq_mean", "N", "num_classes"]
R_NAMES = ["p", "importance", "selection", "cv", "best_loss", "N", "filelen", "L1_err", "L2_err", "rmse", "PseudoRsq", "misclassification_error",
           "brier_score", "log_loss", "counts", "best_options", "tests", "table", "log_density", "se", "mean", "balance", "sensitivity", "benchmarks", "summary",
           "risk_groups", "pd", "rho", "sampling_error", "best_method", "important_vars", "estimate", "median", "lower", "upper"]
LOCALS = ["best", "new"]
MATRICES = ["PD", "C", "S"]

DUMP = {"blocks": {}}
STATE = {}


def number(v):
    if v is None or (isinstance(v, float) and (math.isnan(v) or sfi.Missing.isMissing(v))):
        return None
    return v


def matrix(name):
    try:
        values = sfi.Matrix.get(name)
    except Exception:  # noqa: BLE001  (no such matrix)
        return None
    if values is None:
        return None
    rows, cols = sfi.Matrix.getRowNames(name), sfi.Matrix.getColNames(name)
    return {"values": [[number(v) for v in row] for row in values], "rows": list(rows), "cols": list(cols)}


def returned(kind, name):
    """r(name) or e(name): a matrix, a scalar or a macro; None if there is none"""
    m = matrix(f"{kind}({name})")
    if m is not None:
        return m
    try:
        v = sfi.Scalar.getValue(f"{kind}({name})")
    except Exception:  # noqa: BLE001
        v = None
    if v is not None and not sfi.Missing.isMissing(v):
        return v
    text = sfi.SFIToolkit.macroExpand(f"`{kind}({name})'")
    return text if text else None


def snapshot(kind, names):
    return {name: returned(kind, name) for name in names}


def variable(name):
    try:
        index = sfi.Data.getVarIndex(name)
    except Exception:  # noqa: BLE001
        return None
    if index < 0:
        return None
    values = sfi.Data.get(var=name, missingval=None)
    flat = [v[0] if isinstance(v, list) else v for v in values]
    return [v if isinstance(v, str) else number(v) for v in flat]


def summary_text(probrule):
    """The summary that the output of bart_machine (a fit or its replay) ends with, from the log of a replay. r() stays as it was."""
    import os
    import tempfile

    path = os.path.join(tempfile.gettempdir(), f"bartmachine_hook_{os.getpid()}.txt")
    run = sfi.SFIToolkit.stata
    run("_return hold bm_hook")
    run(f'quietly log using "{path}", text replace name(bm_hook)')
    run(f"bart_machine, prob_rule_class({probrule})")
    run("quietly log close bm_hook")
    run("_return restore bm_hook")
    with open(path) as f:
        lines = f.read().split("\n")
    os.remove(path)
    first = next(i for i, line in enumerate(lines) if line.startswith("bartMachine v"))
    return [""] + [line for line in lines[first:] if not line.startswith("      name:  bm_hook")]


LAST_R = {}  # r() as the stand-in of vignette_run keeps it: the last value each name had; a command that returns nothing (the graphs) clears none


def after_line(block, encoded):
    import base64

    line = base64.b64decode(encoded).decode().strip()
    for name, value in snapshot("r", R_NAMES).items():
        if value is not None:
            LAST_R[name] = value
    if line.startswith("k_fold_cv") and "loss_function(brier)" in line and "k_cvs" in line:
        STATE["cv_classification"] = returned("r", "cv")
    if line.startswith("k_fold_cv") and "alpha_cvs(0.5)" in line:
        STATE["alpha_losses"] = [returned("r", "best_loss")]
    if line.startswith("k_fold_cv") and "alpha_cvs(0.95)" in line:
        STATE.setdefault("alpha_losses", []).append(returned("r", "best_loss"))
    if "e(sigsq_mean)" in line:
        STATE["sigsq_mean"] = returned("e", "sigsq_mean")
    if line.startswith("checksum"):
        STATE["filelen"] = returned("r", "filelen")
    if line.startswith("bart_predict_for_test_data"):
        STATE["errors"] = snapshot("r", R_NAMES)
        STATE["last_rmse"] = STATE["errors"]["rmse"]
        if block == "1155":
            STATE["held_out_rmse"] = STATE.get("held_out_rmse", []) + [STATE["errors"]["rmse"]]
        STATE["brier"], STATE["logloss"] = STATE["errors"]["brier_score"], STATE["errors"]["log_loss"]
    if line.startswith("log_predictive_density"):
        STATE["log_densities"] = STATE.get("log_densities", []) + [[returned("r", value) for value in ("log_density", "se", "mean", "N")]]
    if line.startswith("cov_importance_test") and block == "2179":
        STATE["permtest_p"] = STATE.get("permtest_p", []) + [returned("r", "p")]
    if line.startswith("predict lo_m hi_m"):
        lo, hi = variable("lo_m"), variable("hi_m")
        STATE["lo_m"] = [lo[19], hi[19]]
    if line.startswith("estimates store "):
        name = line.split()[2]
        STATE.setdefault("stored", {})[name] = [snapshot("e", ["rhat", "ess_bulk", "ess_tail"]), None]
    words = line.replace(",", " , ").split()
    if words and words[0] == "bart_machine" and "nowait" not in words:  # with nowait there is no model yet, which bart_machine_wait posts
        # a fit or its replay: the output ends with R's summary, for a regression or a classification of two classes
        num_classes = returned("e", "num_classes")
        if not (isinstance(num_classes, float) and num_classes >= 3):
            rule = "0.5"
            if "prob_rule_class(" in line:
                rule = line.split("prob_rule_class")[1].split("(")[1].split(")")[0]
            STATE["last_summary"] = summary_text(rule)


def end_block(block):
    DUMP["blocks"][block] = {
        "data": {name: values for name in VARIABLES if (values := variable(name)) is not None},
        "e": snapshot("e", E_NAMES),
        "r": {**LAST_R, **{k: v for k, v in snapshot("r", R_NAMES).items() if v is not None}},
        "locals": {name: sfi.Macro.getLocal(name) for name in LOCALS},
        "matrices": {name: m for name in MATRICES if (m := matrix(name)) is not None},
        "state": json.loads(json.dumps(STATE, default=str)),
    }


def finish(path):
    with open(path, "w") as f:
        json.dump(DUMP, f)
    sfi.SFIToolkit.displayln(f"vignette dump: {len(DUMP['blocks'])} blocks in {path}")
