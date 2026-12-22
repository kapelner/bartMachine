*! version 2.3.0-beta  18dec2026  bartMachine for Stata: load a model from a file
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine_use, eclass
    version 16
    syntax using/ [, *]
    local bm_file `"`using'"'
    local bm_options `"`options'"'
    tempname bm_m_inclusion bm_m_results
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
    python: bartmachine_stata.run("use")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }

    if !inlist("`bm_kind'", "", "multiclass") {
        * a model built on the fits: causal effects, survival, competing risks or a hurdle model
        ereturn clear
        ereturn scalar N = `bm_n'
        ereturn scalar num_trees = `bm_num_trees'
        ereturn scalar num_samples = `bm_num_samples'
        ereturn scalar level = `bm_level'
        ereturn scalar usemissing = `bm_usemissing'
        ereturn scalar num_flagged = `bm_num_flagged'
        ereturn scalar num_treated = `bm_num_treated'
        ereturn matrix results = `bm_m_results'
        ereturn local kind "`bm_kind'"
        ereturn local roles "`bm_roles'"
        ereturn local engine_version "`bm_engine'"
        ereturn local factorvars "`bm_factorvars_out'"
        ereturn local indepvars "`bm_indepvars_out'"
        ereturn local secondvar "`bm_secondvar_out'"
        ereturn local depvar "`bm_depvar_out'"
        ereturn local model_name "`bm_name'"
        ereturn local predict "bartmachine_p"
        ereturn local cmdline `"bartmachine_use `0'"'
        ereturn local cmd "bartmachine_`bm_kind'"
        display as text "Model " as result "`bm_name'" as text " (`bm_kind', forests `bm_roles') loaded; see {help bartmachine_use}."
        * what print() of R shows of the model, from the engine
        local bm_model `bm_name'
        local bm_probrule 0.5
        local bm_rc 198
        python: bartmachine_stata.run("summary")
        if "`bm_rc'" != "0" {
            exit `bm_rc'
        }
        exit
    }
    ereturn clear
    ereturn scalar N = `bm_n'
    ereturn scalar classification = `bm_classification'
    ereturn scalar class0 = `bm_class0'
    ereturn scalar class1 = `bm_class1'
    ereturn scalar num_trees = `bm_num_trees'
    ereturn scalar num_samples = `bm_num_samples'
    ereturn scalar num_chains = `bm_num_chains'
    ereturn scalar num_burn_in = `bm_num_burn_in'
    ereturn scalar thin = `bm_thin'
    ereturn scalar num_features = `bm_num_features'
    ereturn scalar rhat = `bm_rhat'
    ereturn scalar sigsq_mean = `bm_sigsq_mean'
    ereturn scalar ess_bulk = `bm_ess_bulk'
    ereturn scalar ess_tail = `bm_ess_tail'
    ereturn scalar usemissing = `bm_usemissing'
    ereturn scalar num_classes = `bm_num_classes'
    ereturn local classes "`bm_classes'"
    ereturn local method "`bm_method'"
    ereturn local engine_version "`bm_engine'"
    ereturn local features `"`bm_features'"'
    ereturn local factorvars "`bm_factorvars_out'"
    ereturn local indepvars "`bm_indepvars_out'"
    ereturn local depvar "`bm_depvar_out'"
    ereturn local model_name "`bm_name'"
    ereturn local title "Bayesian additive regression trees"
    ereturn local predict "bartmachine_p"
    ereturn matrix inclusion = `bm_m_inclusion'
    ereturn local has_esample "0"
    ereturn local cmdline `"bartmachine_use `0'"'
    ereturn local cmd "bartmachine"
    bartmachine
end
