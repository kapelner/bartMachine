*! version 2.3.0-beta  22dec2026  bartMachine for Stata: RMSE by number of trees
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define rmse_by_num_trees, rclass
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
    tempname bm_m_rmse
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin rmse
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    display as text "RMSE of each replicate (rows) by number of trees (columns)"
    matrix list `bm_m_rmse', noheader format(%9.4f)
    return scalar insample = `bm_insample'
    return local treecounts "`bm_treecounts'"
    return matrix rmse = `bm_m_rmse'
end
