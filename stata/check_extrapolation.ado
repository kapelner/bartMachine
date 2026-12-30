*! version 2.4.0-beta  30dec2026  bartMachine for Stata: new observations unlike those of the fit
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define check_extrapolation, rclass
    version 14
    syntax [if] [in] [, *]
    * The new data are the observations chosen; those of the fit have to be in memory too
    marksample touse, novarlist
    tempvar esample
    quietly generate byte `esample' = e(sample)
    * after bart_machine_wait: all, and the plugin compares them with those of the fit
    if "`e(has_esample)'" == "0" {
        quietly replace `esample' = 1
    }
    local bm_esample `esample'
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    local bm_stata = c(stata_version)
    tempname bm_m_table bm_m_feature_weights
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin check_extrapolation
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar N = `bm_n'
    return scalar threshold = `bm_threshold'
    return local outside `"`bm_outside'"'
    * r(table) is left out where it would have more than 800 rows
    capture return matrix table = `bm_m_table'
    return matrix feature_weights = `bm_m_feature_weights'
    if `"`bm_labelled'"' != "" {
        * the predictors outside their range, as value labels (those of an older variable of that name go)
        capture label drop `bm_labelled'
        local i = 0
        foreach names of local bm_outside {
            local ++i
            label define `bm_labelled' `i' `"`names'"', add
        }
        label values `bm_labelled' `bm_labelled'
    }
    if "`bm_num_commands'" == "0" {
        exit
    }

    * Then the data are set aside, the empty dataset gets the numbers of the figure, and the plugin gives the graph
    * commands one by one, which are run here; restore (also after an error) brings the data back
    preserve
    quietly drop _all
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin graph_data
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    forvalues i = 1/`bm_num_commands' {
        plugin call _bartmachine_plugin, graph_command `i'
        `bm_command'
    }
    restore
end
