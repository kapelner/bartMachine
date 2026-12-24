*! version 2.3.0-beta  22dec2026  bartMachine for Stata: inclusion proportions
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define investigate_var_importance, rclass
    version 14
    syntax [if] [in] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" & "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    tempname bm_m_importance
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin importance
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    if "`bm_replicated'" == "1" {
        display as text "Inclusion proportions: mean and standard deviation over the models"
    }
    else {
        display as text "Inclusion proportions: mean over the forests of the model, and those of each class"
    }
    matrix list `bm_m_importance', noheader format(%9.4f)
    return scalar replicated = `bm_replicated'
    return local features `"`bm_features'"'
    return matrix importance = `bm_m_importance'
end
