*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the leaves that observations reach, and share with the training observations
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define node_prediction_training_data, rclass
    version 14
    syntax [if] [in] [using/] [, *]
    * The observations: those of if and in; without them, the estimation sample. The training data: the estimation sample.
    marksample touse, novarlist
    local bm_esample
    if "`e(has_esample)'" == "1" {
        tempvar esample
        quietly generate byte `esample' = e(sample)
        local bm_esample `esample'
        if `"`if'`in'"' == "" {
            quietly replace `touse' = 0 if !e(sample)
        }
    }
    local bm_touse `touse'
    local bm_file `"`using'"'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    tempname bm_m_leaves bm_m_same
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin leaves
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_trees = `bm_num_trees'
    return scalar num_rows = `bm_num_rows'
    return scalar sample = `bm_sample'
    if "`bm_has_same'" == "1" {
        return matrix same_leaf = `bm_m_same'
    }
    if `"`bm_file_out'"' != "" {
        return local filename `"`bm_file_out'"'
    }
    if "`bm_has_matrix'" == "1" {
        return matrix leaves = `bm_m_leaves'
    }
end
