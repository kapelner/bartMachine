*! version 2.3.0-beta  18dec2026  bartMachine for Stata: interactions of the features
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_interactions, rclass
    version 16
    syntax [if] [in] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" & "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    tempname bm_m_mean bm_m_sd
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("interactions")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar replicated = `bm_replicated'
    return local features `"`bm_features'"'
    if "`bm_replicated'" == "1" {
        display as text "Interaction counts: mean over the models (r(sd): their standard deviation)"
        matrix list `bm_m_mean', noheader format(%9.2f)
        return matrix mean = `bm_m_mean'
        return matrix sd = `bm_m_sd'
    }
    else {
        display as text "Interaction counts of the model"
        matrix list `bm_m_mean', noheader format(%9.0f)
        return matrix counts = `bm_m_mean'
    }
end
