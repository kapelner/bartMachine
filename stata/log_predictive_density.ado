*! version 2.4.0-beta  30dec2026  bartMachine for Stata: the log predictive density of held-out or new data
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define log_predictive_density, rclass
    version 14
    syntax [varlist(default=none max=1 numeric)] [if] [in] [, *]
    * With the outcome: new data, the observations chosen. Without it: those of the fit, each predicted by a model of the other folds
    if "`varlist'" == "" {
        if `"`if'`in'"' != "" {
            display as error "if and in choose new data: name their outcome too"
            exit 198
        }
        tempvar touse
        quietly generate byte `touse' = e(sample)
        * after bart_machine_wait: all, and the plugin compares them with those of the fit
        if "`e(has_esample)'" == "0" {
            quietly replace `touse' = 1
        }
    }
    else {
        marksample touse, novarlist
    }
    local bm_depvar `varlist'
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    local bm_stata = c(stata_version)
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin log_predictive_density
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar N = `bm_n'
    return scalar log_density = `bm_log_density'
    return scalar se = `bm_se'
    return scalar mean = `bm_mean'
end
