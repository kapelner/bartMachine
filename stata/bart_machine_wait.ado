*! version 2.4.0-beta  29dec2026  bartMachine for Stata: wait for a model that is built in the background
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_wait, eclass
    version 14
    syntax [, *]
    local bm_options `"`options'"'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin built_by
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    * the command that began the build waits for it, and posts and shows the model as without nowait
    `bm_builder', built(`bm_name')
    ereturn local cmdline `"bart_machine_wait `0'"'
end
