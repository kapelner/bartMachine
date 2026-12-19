*! version 2.3.0-beta  18dec2026  bartMachine for Stata: the errors of predictions, as R computes them
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_errors, rclass
    version 16
    syntax varlist(min=2 max=2 numeric) [if] [in] [, *]
    marksample touse
    local bm_varlist `varlist'
    local bm_touse `touse'
    local bm_options `"`options'"'
    tempname bm_m_counts
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("errors")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar N = `bm_n'
    if "`bm_classification'" == "1" {
        return scalar misclassification_error = `bm_misclassification_error'
        return scalar brier_score = `bm_brier_score'
        return scalar log_loss = `bm_log_loss'
        return matrix counts = `bm_m_counts'
    }
    else {
        return scalar L1_err = `bm_L1_err'
        return scalar L2_err = `bm_L2_err'
        return scalar rmse = `bm_rmse'
        return scalar PseudoRsq = `bm_PseudoRsq'
    }
end
