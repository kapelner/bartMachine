*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the assumptions about the noise
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define check_assumption, rclass
    version 14
    syntax anything(name=kind id="error_normality, homoskedasticity or independence") [, *]
    * The observations are those of the fit
    if "`e(has_esample)'" != "1" {
        display as error "check_assumption needs a model that bart_machine fitted in this session"
        exit 301
    }
    tempvar touse
    quietly generate byte `touse' = e(sample)
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_kind `kind'
    local bm_options `"`options'"'
    local bm_stata = c(stata_version)
    tempname bm_m_tests
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin check
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_tests = `bm_num_tests'
    return scalar min_p = `bm_min_p'
    return local names "`bm_test_names'"
    return matrix tests = `bm_m_tests'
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
