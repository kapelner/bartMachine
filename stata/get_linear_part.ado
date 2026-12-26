*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the posterior draws of the linear part and the random intercepts as a CSV file
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define get_linear_part, rclass
    version 14
    syntax using/ [, *]
    local bm_model `"`e(model_name)'"'
    local bm_file `"`using'"'
    local bm_options `"`options'"'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin linear_part
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_draws = `bm_num_draws'
    return local filename `"`bm_file_out'"'
end
