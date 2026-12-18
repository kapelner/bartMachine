*! version 0.1.0-beta  18dec2026  bartMachine for Stata: posterior draws as a CSV file
*! NOT YET RUN IN STATA (the maintainer has no licence): this file was written with care but never executed.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_draws, rclass
    version 16
    syntax using/ [, *]
    local bm_model `"`e(model_name)'"'
    local bm_file `"`using'"'
    local bm_options `"`options'"'
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("draws")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_draws = `bm_num_draws'
    return local filename `"`bm_file_out'"'
end
