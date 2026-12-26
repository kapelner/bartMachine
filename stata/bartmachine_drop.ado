*! version 2.3.0-beta  22dec2026  bartMachine for Stata: free models
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_drop, rclass
    version 14
    syntax [anything(name=names id="names of models")]
    local bm_model `"`e(model_name)'"'
    local bm_names `names'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin drop
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    if "`bm_dropped'" != "" {
        display as text "dropped: `bm_dropped'"
    }
    return local dropped "`bm_dropped'"
end
