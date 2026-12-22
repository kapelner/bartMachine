*! version 2.3.0-beta  22dec2026  bartMachine for Stata: the model matrix of predictors
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_dummify, rclass
    version 14
    * Everything after the comma is parsed in the plugin (plugin/commands.cpp), where the parsing is tested
    syntax anything(name=rest id="varlist") [if] [in] [, *]

    * A predictor is a variable or i.variable (a factor); string variables are factors, as for bartmachine
    local indepvars
    local factorvars
    while `"`rest'"' != "" {
        gettoken term rest : rest
        local isfactor 0
        if substr(`"`term'"', 1, 2) == "i." {
            local term = substr(`"`term'"', 3, .)
            local isfactor 1
        }
        if strpos(`"`term'"', ".") | strpos(`"`term'"', "#") | strpos(`"`term'"', "(") {
            display as error `"`term': a predictor is written as varname or i.varname; other operators are not allowed"'
            exit 198
        }
        unab vars : `term'
        foreach v of local vars {
            capture confirm string variable `v'
            if `isfactor' | !_rc {
                local factorvars `factorvars' `v'
            }
            local indepvars `indepvars' `v'
        }
    }
    local indepvars : list uniq indepvars
    local factorvars : list uniq factorvars

    marksample touse, novarlist
    local bm_indepvars `indepvars'
    local bm_factorvars `factorvars'
    local bm_touse `touse'
    local bm_options `"`options'"'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_load
    plugin call _bartmachine_plugin, begin dummify
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    local j 0
    foreach v of local bm_labels {
        local ++j
        local name : word `j' of `bm_created'
        label variable `name' `"`v'"'
    }
    return scalar num_features = `bm_num_features'
    return local features `"`bm_features'"'
    return local varlist "`bm_created'"
end
