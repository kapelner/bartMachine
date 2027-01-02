*! version 2.4.0-beta  30dec2026  bartMachine for Stata: whether the predicted probabilities or distributions fit the data
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define check_calibration, rclass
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
    local bm_clevel = c(level)
    tempname bm_m_table bm_m_bins bm_m_histogram bm_m_coverage bm_m_coverage_by_prediction bm_m_calibration_error
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin check_calibration
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar N = `bm_n'
    return local levels `"`bm_levels'"'
    * a matrix is left out where there is none for the model, or where it would have more than 800 rows
    capture return matrix table = `bm_m_table'
    capture return matrix bins = `bm_m_bins'
    capture return matrix histogram = `bm_m_histogram'
    capture return matrix coverage = `bm_m_coverage'
    capture return matrix coverage_by_prediction = `bm_m_coverage_by_prediction'
    capture return matrix calibration_error = `bm_m_calibration_error'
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
