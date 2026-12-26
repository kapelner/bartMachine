*! version 2.3.0-beta  22dec2026  bartMachine for Stata: more models of the same data and options
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_arr, rclass
    version 14
    syntax [anything(name=models id="number of models")] [, *]
    * The observations are those of the fit, else (after bart_machine_load) all of them
    marksample touse, novarlist
    if "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_names `models'
    local bm_options `"`options'"'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin arr
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_models = `bm_num_models'
    return local arr "`bm_arr'"
end
