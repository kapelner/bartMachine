* The models built on the fits of bindings/reference/wrappers in real Stata: each fit (1 thread) gives the bytes of <kind>.bart, and predict at
* the first 10 rows the numbers of <kind>_predictions.txt; a saved model is used again.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
* the reference data as doubles, as every language reads them (import delimited stores floats otherwise)
set type double

local causal_cmd causal
local causal_roles y treatment
local causal_stat cate
local causal_line effects.cate_mean
local causal_lower effects.cate_lower
local survival_cmd survival
local survival_roles time event
local survival_stat rmst
local survival_line curves.rmst_mean
local survival_lower curves.rmst_lower
local competing_risks_cmd competing_risks
local competing_risks_roles time cause
local competing_risks_stat median
local competing_risks_line curves.median_estimate
local competing_risks_lower curves.rmst_lower
local hurdle_cmd hurdle
local hurdle_roles y_hurdle
local hurdle_stat probzero
local hurdle_line hurdle.prob_zero
local hurdle_lower hurdle.lower

foreach kind in causal survival competing_risks hurdle {
    import delimited using "$BM_REPO/bindings/reference/wrappers/data.csv", clear
    if inlist("`kind'", "survival", "competing_risks") {
        python: h.stata_options("wrappers", "survival")
    }
    else {
        python: h.stata_options("wrappers")
    }
    log using "summary_fit_`kind'.txt", text replace name(summary)
    bart_machine_``kind'_cmd' ``kind'_roles' x1 x2 g, `bm_test_options' threads(1) nolog
    log close summary
    python: h.summary_in_log("summary_fit_`kind'.txt", "wrappers/summary_`kind'_fit.txt")
    bart_machine_save using "`kind'.bart", replace
    python: h.same_bytes("`kind'.bart", "wrappers/`kind'.bart")
    predict p in 1/10, ``kind'_stat' level(95)
    python: h.equal_to_lines("p", "wrappers/`kind'_predictions.txt", "``kind'_line'", 10)
    predict lo hi in 1/10, credible level(95)
    python: h.equal_to_lines("lo", "wrappers/`kind'_predictions.txt", "``kind'_lower'", 10)
    * saved and used again: the same predictions
    log using "summary_loaded_`kind'.txt", text replace name(summary)
    bart_machine_load using "`kind'.bart", name(again)
    log close summary
    python: h.summary_in_log("summary_loaded_`kind'.txt", "wrappers/summary_`kind'_loaded.txt")
    predict p2 in 1/10, ``kind'_stat' level(95)
    assert p2 == p in 1/10
    bartmachine_drop _all
}
