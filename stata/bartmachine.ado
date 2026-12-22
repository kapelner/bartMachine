*! version 2.3.0-beta  22dec2026  bartMachine for Stata: Bayesian additive regression trees
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 14 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine, eclass
    version 14
    if replay() {
        syntax [, PROBrule(real 0.5) SETUP]
        if "`setup'" != "" {
            * bartmachine, setup: checks that the plugin is there and that its engine works (r(ok), r(bartmachine_version), r(engine_version))
            Setup
            exit
        }
        if "`e(cmd)'" != "bartmachine" {
            error 301
        }
        Display, probrule(`probrule')
        exit
    }

    * Everything after the comma is parsed in the plugin (plugin/commands.cpp), where the parsing is tested
    syntax anything(name=spec id="varlist") [if] [in] [, *]

    * The response and the predictors. A predictor is a variable or i.variable (a factor); string variables are factors.
    * Other factor-variable and time-series operators are not understood.
    gettoken depvar rest : spec
    unab depvar : `depvar', max(1)
    capture confirm numeric variable `depvar'
    if _rc {
        display as error "the response `depvar' must be a numeric variable"
        exit 109
    }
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

    * The observations: those of if and in with a response. Missing predictors are an error unless the option usemissing is given.
    marksample touse, novarlist
    markout `touse' `depvar'

    * whether the response has a storage type of integers, for the messages of verbose
    local bm_integer = inlist("`: type `depvar''", "byte", "int", "long")
    local bm_depvar `depvar'
    local bm_indepvars `indepvars'
    local bm_factorvars `factorvars'
    local bm_touse `touse'
    local bm_options `"`options'"'
    tempname bm_m_inclusion
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_load
    plugin call _bartmachine_plugin, begin fit
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }

    ereturn post, esample(`touse') obs(`bm_n')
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
    ereturn local arr "`bm_arr'"
    ereturn local title "Bayesian additive regression trees"
    ereturn local predict "bartmachine_p"
    ereturn matrix inclusion = `bm_m_inclusion'
    ereturn local has_esample "1"
    ereturn local cmdline `"bartmachine `0'"'
    ereturn local cmd "bartmachine"
    Display
end

program define Display
    version 14
    syntax [, probrule(real 0.5)]
    display ""
    if e(num_classes) >= 3 & e(num_classes) < . {
        display as text "Bayesian additive regression trees: `e(num_classes)' classes (`e(method)')" _col(58) "Number of obs = " as result %8.0f e(N)
        display as text "Classes of `e(depvar)': " as result "`e(classes)'"
    }
    else if e(classification) == 1 {
        display as text "Bayesian additive regression trees: classification" _col(58) "Number of obs = " as result %8.0f e(N)
        display as text "Probability modelled: `e(depvar)' = " as result e(class1)
    }
    else {
        display as text "Bayesian additive regression trees: regression" _col(58) "Number of obs = " as result %8.0f e(N)
        display as text "Response: " as result "`e(depvar)'"
    }
    display as text "Predictors: " as result "`e(indepvars)'"
    display as text "Trees = " as result e(num_trees) as text "   draws = " as result e(num_samples) as text "   chains = " as result e(num_chains) as text "   burn-in = " as result e(num_burn_in)
    if e(classification) == 1 {
        display as text "Convergence (number of leaves):" _continue
    }
    else {
        display as text "Convergence (sigma^2):" _continue
    }
    display as text "  R-hat = " as result %6.3f e(rhat) as text "   ESS bulk = " as result %6.0f e(ess_bulk) as text "   ESS tail = " as result %6.0f e(ess_tail)
    if e(rhat) > 1.05 & e(rhat) < . {
        display as text "note: R-hat is above 1.05; the chains may not agree. Consider a longer burnin() or more samples()."
    }
    display as text "Model " as result "`e(model_name)'" as text " is in memory (engine `e(engine_version)'); see {help bartmachine} for what can be done with it."
    * the summary() of R (what its print() shows), from the engine: settings, size, time, sigma^2, R-hat and the in-sample errors or the confusion
    * matrix (for two classes with the threshold of probrule())
    local bm_model `"`e(model_name)'"'
    local bm_probrule `probrule'
    * The work is done by the plugin: _bartmachine_run.ado explains the four calls
    _bartmachine_load
    plugin call _bartmachine_plugin, begin summary
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
end

* bartmachine, setup: each check on a line. It installs nothing.
program define Setup, rclass
    version 14
    return scalar ok = 0
    display as text _newline "bartmachine setup check"
    display as text "  [ok]   Stata `c(stata_version)' (14.1 or later is needed) on `c(os)', `c(machine_type)'"
    capture noisily _bartmachine_load
    if _rc {
        display as error "  [fail] the plugin of bartmachine does not load"
        exit
    }
    display as text "  [ok]   the plugin loads, and is of the version of these commands"
    plugin call _bartmachine_plugin, begin setup
    _bartmachine_run
    plugin call _bartmachine_plugin, finish
    return local bartmachine_version "`bm_setup_version'"
    return local engine_version "`bm_setup_engine'"
    return local compiler "`bm_setup_compiler'"
    return local openmp "`bm_setup_openmp'"
    return local kernels "`bm_setup_kernels'"
    if "`bm_rc'" != "0" {
        display as error "  [fail] a tiny fit does not work. Please report it, with the output of -about-, at"
        display as error "         https://github.com/kapelner/bartMachine/issues"
        exit
    }
    display as text "  [ok]   a tiny fit works (bartmachine `bm_setup_version', engine `bm_setup_engine')"
    display as text "Everything is in place: bartmachine is ready."
    return scalar ok = 1
end
