*! version 2.3.0-beta  22dec2026  bartMachine for Stata: predict after bartmachine
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_p
    version 14
    * The storage type that predict passes on is ignored: the new variables are doubles
    * Two new variables at most, except for the probabilities of three or more classes (one per class)
    syntax newvarlist(min=1) [if] [in] [, *]
    marksample touse, novarlist
    local bm_newvars `varlist'
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    local bm_clevel = c(level)
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin predict
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    local j 0
    foreach v of local varlist {
        local ++j
        local label : word `j' of `bm_labels'
        if `"`label'"' != "" {
            label variable `v' `"`label'"'
        }
    }
end
