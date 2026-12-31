*! version 2.4.0-beta  31dec2026  bartMachine for Stata: plots the draws of a model while it is built in the background
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_watch, rclass
    version 14
    syntax [, *]
    local bm_options `"`options'"'
    local bm_stata = c(stata_version)
    local more 1
    while `more' {
        * One look. The work is done by the plugin: _bartmachine_run.ado explains the four calls
        _bartmachine_run load
        plugin call _bartmachine_plugin, begin watch
        _bartmachine_run
        plugin call _bartmachine_plugin, finish
        if "`bm_rc'" != "0" {
            exit `bm_rc'
        }
        * there is nothing to draw before the first iteration
        if `bm_num_commands' > 0 {
            DrawWatched `bm_num_commands'
        }
        local more = !`bm_done' & !`bm_once'
        if `more' {
            WaitWatched, `options'
        }
    }
    * what bart_machine_progress stores
    quietly bart_machine_progress, name(`bm_name')
    return add
end

* Draws the graph that the plugin has prepared, into the window of the one before it
program define DrawWatched
    version 14
    args commands
    * The data are set aside, the empty dataset gets the numbers of the figure, and the plugin gives the graph commands one by one,
    * which are run here; restore (also after an error or Break) brings the data back
    preserve
    quietly drop _all
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin graph_data
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    forvalues i = 1/`commands' {
        plugin call _bartmachine_plugin, graph_command `i'
        `bm_command'
    }
    restore
end

* Until the next look, or the end of the build. Break ends the watching, and not the build
program define WaitWatched
    version 14
    syntax [, *]
    local bm_options `"`options'"'
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin watch_wait
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
end
