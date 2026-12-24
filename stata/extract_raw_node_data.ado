*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the nodes of the trees
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define extract_raw_node_data, rclass
    version 14
    syntax [if] [in] [using/] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" & "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_file `"`using'"'
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    tempname bm_m_nodes
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin nodes
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar num_nodes = `bm_num_nodes'
    return scalar num_leaves = `bm_num_leaves'
    return scalar sample = `bm_sample'
    return scalar with_data = `bm_with_data'
    if "`bm_has_matrix'" == "1" {
        return matrix nodes = `bm_m_nodes'
    }
    else {
        return local filename `"`bm_file_out'"'
    }
end
