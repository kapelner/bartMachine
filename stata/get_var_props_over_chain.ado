*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the share of the splits of the model on each feature
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define get_var_props_over_chain, rclass
    version 14
    syntax [, *]
    local bm_model `"`e(model_name)'"'
    local bm_options `"`options'"'
    tempname bm_m_importance
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin var_props
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    display as text "Inclusion proportions of the model"
    matrix list `bm_m_importance', noheader format(%9.4f)
    return local features `"`bm_features'"'
    return matrix importance = `bm_m_importance'
end
