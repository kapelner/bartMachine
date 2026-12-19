*! version 2.3.0-beta  18dec2026  bartMachine for Stata: Bayesian additive regression trees
*! BETA: run in StataNow 19.5 MP on Linux; not yet tried in Stata 16 to 18, on Windows or on macOS. Reports are welcome.
*! Please report what fails: https://github.com/kapelner/bartMachine/issues
program define bartmachine, eclass
    version 16
    if replay() {
        syntax [, PROBrule(real 0.5) SETUP]
        if "`setup'" != "" {
            * bartmachine, setup: checks that Stata, its Python and the Python package bartmachine work together (r(ok), r(python),
            * r(bartmachine_version)); it installs nothing
            Setup
            exit
        }
        if "`e(cmd)'" != "bartmachine" {
            error 301
        }
        Display, probrule(`probrule')
        exit
    }

    * Everything after the comma is parsed in Python (bartmachine_stata.py), where the parsing is tested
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

    local bm_depvar `depvar'
    local bm_indepvars `indepvars'
    local bm_factorvars `factorvars'
    local bm_touse `touse'
    local bm_options `"`options'"'
    tempname bm_m_inclusion
    * The work is done by bartmachine_stata.py, which was installed beside this file: its folder is put on the Python
    * path (sys.path), and its function sets the local macro bm_rc and the other bm_ macros used below. (Never run in Stata.)
    local bm_rc 198
    LoadPython
    * The Python package bartmachine is installed apart from these files (pip), so the two can drift apart: its major and minor version must be
    * those of this file (2.3.0-beta goes with 2.3.x, the engine of 2.3). A missing package is reported by bartmachine_stata.run with the pip command.
    local py_want
    local py_version
    python: sfi.Macro.setLocal("py_want", ".".join(bartmachine_stata.VERSION.split("-")[0].split(".")[:2]))
    python: import importlib.util; sfi.Macro.setLocal("py_version", str(__import__("bartmachine").__version__) if importlib.util.find_spec("bartmachine") else "")
    if "`py_version'" != "" & !strmatch("`py_version'", "`py_want'.*") {
        display as error "the Python package bartmachine is version `py_version', but this bartmachine for Stata needs version `py_want'.x;"
        display as error `"install it in the Python that Stata uses (see python query) with: pip install "bartmachine==`py_want'.*""'
        exit 498
    }
    python: bartmachine_stata.run("fit")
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
    version 16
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
    * the summary() of R (what its print() shows) of a regression or a classification of two classes, from the engine: settings, size, time,
    * sigma^2, R-hat and the in-sample errors or the confusion matrix (with the threshold of probrule())
    if !(e(num_classes) >= 3 & e(num_classes) < .) {
        local bm_model `"`e(model_name)'"'
        local bm_probrule `probrule'
        local bm_rc 198
        LoadPython
        python: bartmachine_stata.run("summary")
        if "`bm_rc'" != "0" {
            exit `bm_rc'
        }
    }
end

* bartmachine_stata.py, installed beside this file: its folder is put on the Python path (sys.path) and the module is imported
program define LoadPython
    version 16
    quietly findfile bartmachine_stata.py
    local bm_pyfile `"`r(fn)'"'
    python: import sys, os, sfi
    python: sys.path.insert(0, os.path.dirname(os.path.abspath(sfi.Macro.getLocal("bm_pyfile"))))
    python: import bartmachine_stata
end

* bartmachine, setup: each check on a line, and for a failure the exact fix for this machine. It never installs anything.
program define Setup, rclass
    version 16
    display as text _newline "bartmachine setup check"
    if c(stata_version) < 16 {
        display as error "  [fail] Stata `c(stata_version)': bartmachine needs Stata 16 or later"
        return scalar ok = 0
        return local python ""
        return local bartmachine_version ""
        exit
    }
    display as text "  [ok]   Stata `c(stata_version)' (16 or later is needed)"
    capture quietly python query
    local exec `"`r(execpath)'"'
    local pyversion `"`r(version)'"'
    if _rc | `"`exec'"' == "" {
        display as error "  [fail] Stata has no Python. Install Python 3.11 or later (from python.org, or with the package manager of the system), then"
        display as error "         find it with -python search- and set it with:"
        display as error `"             python set exec "/full/path/to/python", permanently"'
        display as error "         restart Stata, and run bartmachine, setup again."
        return scalar ok = 0
        return local python ""
        return local bartmachine_version ""
        exit
    }
    display as text `"  [ok]   Python configured: `exec' (version `pyversion'; -python query- shows it, -python set exec- changes it)"'
    capture python: import sys
    if _rc {
        display as error `"  [fail] the Python `exec' does not start from Stata. Choose another with -python search- and"'
        display as error `"             python set exec "/full/path/to/python", permanently"'
        display as error "         then restart Stata (a Python cannot be changed after it started in a session)."
        return scalar ok = 0
        return local python `"`exec'"'
        return local bartmachine_version ""
        exit
    }
    display as text "  [ok]   that Python starts from Stata"
    local bm_python `"`exec'"'
    local bm_rc 198
    LoadPython
    python: bartmachine_stata.run("setup")
    if "`bm_rc'" != "0" {
        exit `bm_rc'
    }
    return scalar ok = `bm_setup_ok'
    return local python `"`exec'"'
    return local bartmachine_version "`bm_setup_version'"
end
