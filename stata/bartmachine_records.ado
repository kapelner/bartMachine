*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the intensities of recurrent events by subject and time
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_records, rclass
    version 14
    syntax [if] [in] using/ [, *]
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
    local bm_file `"`using'"'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin records
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_records = `bm_num_records'
    return scalar num_subjects = `bm_num_subjects'
    return local filename `"`bm_file_out'"'
end
