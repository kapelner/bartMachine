*! version 2.3.0-beta  22dec2026  bartMachine for Stata: partial dependence
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define pd_plot, rclass
    version 14
    syntax anything(name=feature id="feature") [if] [in] [, *]
    * The observations: those of if and in; without them, the estimation sample if the model was fitted in this session
    marksample touse, novarlist
    if `"`if'`in'"' == "" & "`e(has_esample)'" == "1" {
        quietly replace `touse' = 0 if !e(sample)
    }
    local bm_touse `touse'
    local bm_model `"`e(model_name)'"'
    local bm_feature `feature'
    local bm_options `"`options'"'
    local bm_clevel = c(level)
    local bm_stata = c(stata_version)
    tempname bm_m_pd bm_m_latent
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin pd
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    display as text "Partial dependence on `bm_feature_out': posterior mean and `bm_level'% credible interval"
    matrix list `bm_m_pd', noheader format(%9.4f)
    return scalar num_values = `bm_num_values'
    return scalar level = `bm_level'
    return local feature "`bm_feature_out'"
    return matrix pd = `bm_m_pd'
    if "`bm_has_latent'" == "1" {
        return matrix latent = `bm_m_latent'
    }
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
