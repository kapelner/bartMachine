*! version 2.4.0-beta  30dec2026  bartMachine for Stata: overlap, balance and sensitivity to an unmeasured confounder
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define check_causal_assumptions, rclass
    version 14
    syntax [, *]
    * The observations are those of the fit
    tempvar touse
    quietly generate byte `touse' = e(sample)
    * after bart_machine_wait: all, and the plugin compares them with those of the fit
    if "`e(has_esample)'" == "0" {
        quietly replace `touse' = 1
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    local bm_stata = c(stata_version)
    local bm_clevel = c(level)
    tempname bm_m_overlap bm_m_balance bm_m_sensitivity bm_m_benchmarks
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin check_causal_assumptions
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar N = `bm_n'
    return local title "`bm_title'"
    return local estimand "`bm_estimand'"
    return local propensity_source "`bm_propensity_source'"
    * a matrix is left out where it would have more than 800 rows
    capture return matrix overlap = `bm_m_overlap'
    capture return matrix balance = `bm_m_balance'
    capture return matrix sensitivity = `bm_m_sensitivity'
    capture return matrix benchmarks = `bm_m_benchmarks'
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
