*! version 2.4.0-beta  22dec2026  bartMachine for Stata: Bayesian causal forests
*! BETA: run in StataNow 19.5 MP on Linux and Windows; not yet tried in Stata 14 to 18 or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bart_machine_bcf, eclass
    version 14
    local was_built = replay() & strpos(`"`0'"', "built(") > 0
    tempname bm_m_results
    if !`was_built' {
        * Everything after the comma is parsed in the plugin (plugin/commands.cpp), where the parsing is tested
        syntax anything(name=spec id="varlist") [if] [in] [, *]
        gettoken depvar rest : spec
        unab depvar : `depvar', max(1)
        confirm numeric variable `depvar'
        gettoken secondvar rest : rest
        unab secondvar : `secondvar', max(1)
        confirm numeric variable `secondvar'
        * The covariates: a variable or i.variable (a factor); string variables are factors
        local indepvars
        local factorvars
        while `"`rest'"' != "" {
            gettoken term rest : rest
            local isfactor 0
            if substr(`"`term'"', 1, 2) == "i." {
                local term = substr(`"`term'"', 3, .)
                local isfactor 1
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
        markout `touse' `depvar' `secondvar'

        local bm_depvar `depvar'
        local bm_secondvar `secondvar'
        local bm_indepvars `indepvars'
        local bm_factorvars `factorvars'
        local bm_touse `touse'
        local bm_options `"`options'"'
        local bm_clevel = c(level)
        * The work is done by the plugin: _bartmachine_run.ado explains the four calls
        _bartmachine_run load
        plugin call _bartmachine_plugin, begin bcf
        _bartmachine_run
        plugin call _bartmachine_plugin, finish
        if "`bm_rc'" != "0" {
            exit `bm_rc'
        }
    }
    else {
        * built(name), from bart_machine_wait: that model was built in the background, and is posted as one that was waited for. There is no e(sample),
        * as the data in memory may be others by now
        syntax, built(name)
        local bm_options name(`built')
        * The work is done by the plugin: _bartmachine_run.ado explains the four calls
        _bartmachine_run load
        plugin call _bartmachine_plugin, begin wait
        _bartmachine_run
        plugin call _bartmachine_plugin, finish
        if "`bm_rc'" != "0" {
            exit `bm_rc'
        }
    }
    if "`bm_building'" == "1" {
        * the option nowait: there is no model yet, which bart_machine_wait posts
        ereturn clear
        exit
    }

    if `was_built' {
        ereturn clear
        ereturn scalar N = `bm_n'
        ereturn local has_esample "0"
    }
    else {
        ereturn post, esample(`touse') obs(`bm_n')
    }
    ereturn scalar num_trees = `bm_num_trees'
    ereturn scalar num_effect_trees = `bm_num_effect_trees'
    ereturn scalar num_samples = `bm_num_samples'
    ereturn scalar level = `bm_level'
    ereturn scalar usemissing = `bm_usemissing'
    ereturn matrix estimates = `bm_m_results'
    ereturn scalar num_flagged = `bm_num_flagged'
    ereturn scalar num_treated = `bm_num_treated'
    ereturn local kind "`bm_kind'"
    ereturn local roles "`bm_roles'"
    ereturn local engine_version "`bm_engine'"
    ereturn local factorvars "`bm_factorvars_out'"
    ereturn local indepvars "`bm_indepvars_out'"
    ereturn local secondvar "`bm_secondvar_out'"
    ereturn local depvar "`bm_depvar_out'"
    ereturn local model_name "`bm_name'"
    ereturn local title "BART: a Bayesian causal forest"
    ereturn local predict "bartmachine_p"
    ereturn local cmdline `"bart_machine_bcf `0'"'
    ereturn local cmd "bart_machine_bcf"
    display ""
    display as text "BART: a Bayesian causal forest (`bm_kind')" _col(58) "Number of obs = " as result %8.0f e(N)
    display as text "Forests: " as result "`bm_roles'" as text "   trees = " as result e(num_trees) as text "   draws = " as result e(num_samples)
    matrix list e(estimates), noheader format(%9.4f)
    display as text "Model " as result "`bm_name'" as text " is in memory; see {help bart_machine_bcf} for predict."
    * what print() of R shows of the model, from the engine
    local bm_model `bm_name'
    local bm_probrule 0.5
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_run load
    plugin call _bartmachine_plugin, begin summary
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
end
