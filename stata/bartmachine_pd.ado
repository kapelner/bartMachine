*! version 2.3.0-beta  18dec2026  bartMachine for Stata: partial dependence
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_pd, rclass
    version 16
    syntax anything(name=feature id="feature") [if] [in] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" & "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_feature `feature'
    local bm_options `"`options'"'
    local bm_clevel = c(level)
    tempname bm_m_pd
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("pd")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    display as text "Partial dependence on `bm_feature_out': posterior mean and `bm_level'% credible interval"
    matrix list `bm_m_pd', noheader format(%9.4f)
    return scalar num_values = `bm_num_values'
    return scalar level = `bm_level'
    return local feature "`bm_feature_out'"
    return matrix pd = `bm_m_pd'
end
