*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the hazard ratio of two sets of observations
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_hazard_ratio, rclass
    version 14
    syntax [if] [in] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" {
        quietly count if e(sample)
        if r(N) > 0 {
            quietly replace `touse' = 0 if !e(sample)
        }
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    local bm_clevel = c(level)
    tempname bm_m_results
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin hazard_ratio
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar estimate = `bm_estimate'
    return scalar median = `bm_median'
    return scalar lower = `bm_lower'
    return scalar upper = `bm_upper'
    return scalar level = `bm_level'
    return scalar num_times = `bm_num_times'
    return scalar num_rows_1 = `bm_num_rows_1'
    return scalar num_rows_0 = `bm_num_rows_0'
    if "`bm_has_matrix'" == "1" {
        matrix list `bm_m_results', noheader format(%9.4f)
        return matrix hazard_ratio = `bm_m_results'
    }
end
