*! version 2.3.0-beta  22dec2026  bartMachine for Stata: survival curves and cumulative incidences
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_curves, rclass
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
    tempname bm_m_survival bm_m_incidence bm_m_rmst
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin curves
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_times = `bm_num_times'
    return scalar num_rows = `bm_num_rows'
    return scalar rmst_horizon = `bm_rmst_horizon'
    return matrix rmst = `bm_m_rmst'
    if "`bm_has_incidence'" == "1" {
        return matrix incidence = `bm_m_incidence'
    }
    if "`bm_has_matrix'" == "1" {
        return matrix survival = `bm_m_survival'
    }
end
