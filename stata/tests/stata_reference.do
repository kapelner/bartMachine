* The reference models of bindings/reference in real Stata: a fit (1 thread) gives the bytes of model.bart and R's summary; bart_machine_load of
* model.bart predicts predictions.csv exactly; saving the loaded model gives its bytes again. Every comparison is exact.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
* the reference data as doubles, as every language reads them (import delimited stores floats otherwise)
set type double

foreach kind in regression classification {
    import delimited using "$BM_REPO/bindings/reference/`kind'/data.csv", clear
    python: h.stata_options("`kind'")
    * the fit: the bytes of model.bart, and R's print() of it
    log using "summary_fit_`kind'.txt", text replace name(summary)
    bart_machine y x1 x2 group, `bm_test_options' threads(1) nolog
    log close summary
    python: h.summary_in_log("summary_fit_`kind'.txt", "`kind'/summary_fit.txt")
    if "`kind'" == "classification" {
        log using "summary_07.txt", text replace name(summary)
        bart_machine, prob_rule_class(0.7)
        log close summary
        python: h.summary_in_log("summary_07.txt", "classification/summary_fit_prob_rule_0.7.txt")
    }
    bart_machine_save using "fit_`kind'.bart", replace
    python: h.same_bytes("fit_`kind'.bart", "`kind'/model.bart")
    predict m_fit
    python: h.equal_to_file("m_fit", "`kind'/predictions.csv", "mean")

    * model.bart of the reference, as another language saved it (no JSON file beside it)
    copy "$BM_REPO/bindings/reference/`kind'/model.bart" "loaded_`kind'.bart", replace
    if "`kind'" == "classification" {
        local classes classes(0 1)
    }
    log using "summary_loaded_`kind'.txt", text replace name(summary)
    bart_machine_load using "loaded_`kind'.bart", name(loaded) `classes'
    log close summary
    python: h.summary_in_log("summary_loaded_`kind'.txt", "`kind'/summary_loaded.txt")
    predict m
    python: h.equal_to_file("m", "`kind'/predictions.csv", "mean")
    predict lo hi, credible
    python: h.equal_to_file("lo", "`kind'/predictions.csv", "credible_lower")
    python: h.equal_to_file("hi", "`kind'/predictions.csv", "credible_upper")
    if "`kind'" == "regression" {
        predict plo phi, prediction
        python: h.equal_to_file("plo", "`kind'/predictions.csv", "prediction_lower")
        python: h.equal_to_file("phi", "`kind'/predictions.csv", "prediction_upper")
    }
    bart_machine_save using "again_`kind'.bart", replace
    python: h.same_bytes("again_`kind'.bart", "`kind'/model.bart")
    * the version 1 file of 2.2 is read too
    copy "$BM_REPO/bindings/reference/`kind'/model_v1.bart" "v1_`kind'.bart", replace
    bart_machine_load using "v1_`kind'.bart", name(v1) `classes'
    predict m_v1
    python: h.equal_to_file("m_v1", "`kind'/predictions.csv", "mean")
    bartmachine_drop _all
    local classes
}
