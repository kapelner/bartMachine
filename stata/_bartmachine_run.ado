*! version 2.3.0-beta  22dec2026  bartMachine for Stata: loads the plugin and runs its commands
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
* A plugin can neither create variables and matrices nor read value labels. So the plugin says what it needs, in local macros of this program, and
* this program gives it: see plugin/host.hpp. An ado file calls it between "begin" and "finish", with its own local macros:
*     _bartmachine_run load
*     plugin call _bartmachine_plugin, begin <command>
*     _bartmachine_run
*     plugin call _bartmachine_plugin, finish
* The helpers are one file, as net install takes at most 100 (tests/test_static.py).

* bartmachine.plugin holds the engine; net install takes the one of this computer (bartmachine.pkg). Every ado file calls it, so it has to be defined
* outside of programs: Stata keeps what an ado file or its programs define to that file. LoadPlugin runs this file as a do-file for that.
if "`1'" == "plugin" {
    program _bartmachine_plugin, plugin using("bartmachine.plugin")
    exit
}

program define _bartmachine_run
    version 14
    if "`0'" == "load" {
        LoadPlugin
        exit
    }
    local variables
    local bm_passed
    while 1 {
        * runs the command; the first time it stops at the data that it needs
        plugin call _bartmachine_plugin `variables', run
        if "`bm_state'" != "need" {
            continue, break
        }
        if "`bm_new'" != "" {
            confirm new variable `bm_new'
        }
        local variables
        local bm_passed
        foreach item of local bm_need {
            local v = substr("`item'", 3, .)
            capture confirm variable `v', exact
            if _rc {
                display as error "variable `v' not found"
                exit 111
            }
            if substr("`item'", 1, 2) == "v:" {
                local variables `variables' `v'
                local bm_passed `bm_passed' `item'
            }
            else {
                * its value labels, as a string variable
                tempvar text
                capture decode `v', generate(`text')
                if _rc {
                    local bm_passed `bm_passed' x:`v'
                }
                else {
                    local variables `variables' `text'
                    local bm_passed `bm_passed' `item'
                }
            }
        }
    }
    if "`bm_state'" != "create" {
        * the message was shown, and "finish" gives the return code to the ado file
        exit
    }
    forvalues i = 1/`bm_num_matrices' {
        plugin call _bartmachine_plugin, matrix `i'
        * A square matrix is filled with a column too many, which is then dropped: Stata 14 before its update of March 2016 changes [j,i] too
        * when a plugin stores [i,j] of a symmetric matrix, and the square matrix of missing values is symmetric
        local columns = `bm_cols' + (`bm_rows' == `bm_cols')
        if c(stata_version) < 16 & max(`bm_rows', `columns') > c(matsize) {
            capture set matsize `=max(`bm_rows', `columns')'
        }
        matrix `bm_name' = J(`bm_rows', `columns', .)
        plugin call _bartmachine_plugin, fill `i'
        if `columns' > `bm_cols' {
            matrix `bm_name' = `bm_name'[1..., 1..`bm_cols']
        }
        matrix rownames `bm_name' = `bm_rownames'
        matrix colnames `bm_name' = `bm_colnames'
    }
    if "`bm_create'" != "" {
        if `bm_num_obs' > 0 {
            quietly set obs `bm_num_obs'
        }
        confirm new variable `bm_create'
        local made
        foreach v of local bm_create {
            capture generate double `v' = .
            if _rc {
                local rc = _rc
                if "`made'" != "" {
                    drop `made'
                }
                display as error "the new variable `v' could not be made"
                exit `rc'
            }
            local made `made' `v'
        }
        plugin call _bartmachine_plugin `bm_create', store
    }
end

program define LoadPlugin
    version 14
    local wanted "2.3.0-beta"
    capture plugin call _bartmachine_plugin, version "`wanted'"
    if _rc == 199 {
        * Not loaded, or unloaded by clear all: running this file with the argument plugin defines it. It keeps its models as long as Stata runs.
        capture findfile _bartmachine_run.ado
        capture run `"`r(fn)'"' plugin
        capture plugin call _bartmachine_plugin, version "`wanted'"
    }
    if _rc == 498 {
        plugin call _bartmachine_plugin, version "`wanted'"
    }
    if _rc {
        display as error "the plugin of bartmachine for this computer (`c(os)', `c(machine_type)') is not installed or could not be loaded."
        display as error "It exists for Windows and Linux (64-bit x86-64) and for macOS (Apple Silicon and Intel), Stata 14.1 or later."
        display as error "Install the package again with net install; {help bartmachine##install:help bartmachine} says more."
        exit 601
    }
end
