*! version 2.3.0-beta  22dec2026  bartMachine for Stata: linearity test
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_linearity, rclass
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
    tempname bm_m_permuted
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_load
    plugin call _bartmachine_plugin, begin linearity
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar p = `bm_p'
    return scalar fit = `bm_fit'
    return scalar num_permutations = `bm_num_permutations'
    if "`bm_has_matrix'" == "1" {
        return matrix permuted = `bm_m_permuted'
    }
end
