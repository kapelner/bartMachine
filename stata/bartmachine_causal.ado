*! version 2.3.0-beta  18dec2026  bartMachine for Stata: causal effects of a binary treatment
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_causal, eclass
    version 16
    * Everything after the comma is parsed in Python (bartmachine_stata.py), where the parsing is tested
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
    tempname bm_m_results
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("causal")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }

    ereturn post, esample(`touse') obs(`bm_n')
    ereturn scalar num_trees = `bm_num_trees'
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
    ereturn local title "BART: causal effects of a binary treatment"
    ereturn local predict "bartmachine_p"
    ereturn local cmdline `"bartmachine_causal `0'"'
    ereturn local cmd "bartmachine_causal"
    display ""
    display as text "BART: causal effects of a binary treatment (`bm_kind')" _col(58) "Number of obs = " as result %8.0f e(N)
    display as text "Forests: " as result "`bm_roles'" as text "   trees = " as result e(num_trees) as text "   draws = " as result e(num_samples)
    matrix list e(estimates), noheader format(%9.4f)
    display as text "Model " as result "`bm_name'" as text " is in memory; see {help bartmachine_causal} for predict."
    * what print() of R shows of the model, from the engine
    local bm_model `bm_name'
    local bm_probrule 0.5
    local bm_rc 198
    python: bartmachine_stata.run("summary")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
end
