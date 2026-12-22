*! version 2.3.0-beta  22dec2026  bartMachine for Stata: projection weights
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_weights, rclass
    version 16
    syntax [if] [in] [, *]
    * The observations to weigh: those of if and in; without them, the estimation sample. The training data: the estimation sample.
    marksample touse, novarlist
    local bm_esample
    if "`e(has_esample)'" == "1" {
        tempvar esample
        quietly generate byte `esample' = e(sample)
        local bm_esample `esample'
        if `"`if'`in'"' == "" {
            quietly replace `touse' = 0 if !e(sample)
        }
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    tempname bm_m_weights
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("weights")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_rows = `bm_num_rows'
    return matrix weights = `bm_m_weights'
end
