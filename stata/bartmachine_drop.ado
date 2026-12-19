*! version 2.3.0-beta  18dec2026  bartMachine for Stata: free models
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_drop, rclass
    version 16
    syntax [anything(name=names id="names of models")]
    local bm_model `"`e(model_name)'"'
    local bm_names `names'
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("drop")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    if "`bm_dropped'" != "" {
        display as text "dropped: `bm_dropped'"
    }
    return local dropped "`bm_dropped'"
end
