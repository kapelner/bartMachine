* The checks of models in real Stata against bindings/reference/diagnostics (make_diagnostics_reference.R): numbers with ==, the texts line for line, new data, a loaded
* model, what generate() keeps, and every graph drawn and exported. tests/test_model_checks.py compares all kinds of model without Stata.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
set type double
import delimited using "$BM_REPO/bindings/reference/wrappers/data.csv", clear
generate long row = _n
generate new_y = y[_N + 1 - _n]
generate new_time = time[_N + 1 - _n]
generate new_event = event[_N + 1 - _n]
generate count = round(3 * y_hurdle)
generate byte level = cond(y <= 0.8, 0, cond(y <= 1.6, 1, 2))
label define level 0 "low" 1 "mid" 2 "high"
label values level level
generate upper = cond(event == 1, time, .)
local small num_trees(10) num_burn_in(50) num_samples(100) num_chains(1) seed(11) nolog
local more seed(3) threads(2) nolog

* a regression: out of fold, new data, the text, and what generate() keeps
bart_machine y x1 x2 g, `small'
log using calibration.txt, text replace name(checks)
check_calibration, k_folds(3) num_bins(5) `more' generate(c) name(g_calibration)
log close checks
python: h.lines_in_log("calibration.txt", "calibration.regression", "diagnostics", "printed.txt")
quietly check_calibration, k_folds(3) num_bins(5) `more' noplot
assert r(N) == 80
python: h.matrix_equals("r(table)", "diagnostics/calibration.txt", "regression.statistic", column="statistic")
python: h.matrix_equals("r(table)", "diagnostics/calibration.txt", "regression.df", column="df")
python: h.matrix_equals("r(histogram)", "diagnostics/calibration.txt", "regression.density", column="density")
python: h.equal_to_values("c_pit", "diagnostics/calibration.txt", "regression.pit")
python: h.equal_to_values("c_folds", "diagnostics/calibration.txt", "regression.folds")
graph export calibration.png, name(g_calibration) replace width(1000)
check_calibration new_y, num_bins(5) `more' generate(n) noplot
python: h.equal_to_values("n_pit", "diagnostics/calibration.txt", "regression_new.pit")
log_predictive_density, k_folds(3) `more' generate(d)
python: h.scalar_equals("r(log_density)", "diagnostics/density.txt", "regression.log_density")
python: h.equal_to_values("d_pointwise", "diagnostics/density.txt", "regression.pointwise")
check_systematic_error_regions, num_sign_flips(39) k_folds(3) `more' generate(e) name(g_regions)
assert `: word count `r(regions)'' == rowsof(r(table)) & `"`: word 2 of `r(regions)''"' == "x1 > 0.2999 & x1 <= 0.4791"
python: h.matrix_equals("r(table)", "diagnostics/regions.txt", "regression.p_value", column="p_value")
python: h.equal_to_values("e_region_of_record", "diagnostics/regions.txt", "regression.region_of_record")
graph export regions.png, name(g_regions) replace width(1000)

* the user's data are as they were; if without an outcome, and other data than those of the fit, are errors
assert row == _n & _N == 80
capture check_calibration in 1/10
assert _rc == 198
gsort -row
capture check_calibration, `more'
assert _rc == 459
sort row

* observations far from those of the fit, below them in the same dataset
set obs 85
replace x1 = real(word("-1 .2 .5 3 .7", _n - 80)) in 81/85
replace x2 = real(word(".5 .5 9 -9 .1", _n - 80)) in 81/85
replace g = g[_n - 80] in 81/85
check_extrapolation in 81/85, threads(2) generate(far) name(g_far)
python: h.matrix_equals("r(table)", "diagnostics/extrapolation.txt", "regression.dissimilarity", column="dissimilarity")
python: h.matrix_equals("r(feature_weights)", "diagnostics/extrapolation.txt", "regression.weights")
decode far_outside, generate(outside)
assert outside[81] == "x1" & outside[82] == "" & outside[83] == "x2" & outside[84] == "x1, x2" & far_training[1] < . & far_training[81] >= .
graph export extrapolation.png, name(g_far) replace width(1000)
drop in 81/85
drop far_* outside

* a loaded model checks new data only
bart_machine_save using checked, replace
bart_machine_load using checked, name(again)
capture noisily check_calibration, `more'
assert _rc == 198
check_calibration new_y, num_bins(5) `more' noplot
python: h.matrix_equals("r(table)", "diagnostics/calibration.txt", "regression_new.p_value", column="p_value")

* three classes, with value labels: the classes are in the order of these
label define level 2 "more", modify
bart_machine level x1 x2 g, classification multiclass_method(probit_independent) `small'
check_calibration, k_folds(3) num_bins(5) `more' generate(p) name(g_classes)
assert `"`r(levels)'"' == `""low" "mid" "more""'
python: h.matrix_equals("r(table)", "diagnostics/calibration.txt", "multiclass.statistic", column="statistic")
python: h.equal_to_values(["p_p_hat1", "p_p_hat2", "p_p_hat3"], "diagnostics/calibration.txt", "multiclass.p_hat")
graph export classes.png, name(g_classes) replace width(1000)

* counts
bart_machine_count count x1 x2 g, `small'
log using predictive.txt, text replace name(checks)
check_posterior_predictive using sets, replace `more' name(g_predictive)
log close checks
python: h.lines_in_log("predictive.txt", "predictive.poisson_default", "diagnostics", "printed.txt")
quietly check_posterior_predictive, `more' noplot
python: h.matrix_equals("r(replicated)", "diagnostics/more_predictive.txt", "poisson_default.replicated", by_columns=True)
graph export predictive.png, name(g_predictive) replace width(1000)

* survival
bart_machine_survival time event x1 x2 g, `small'
check_survival_predictions, k_folds(3) `more' name(g_times)
python: h.matrix_equals("r(summary)", "diagnostics/survival.txt", "discrete.estimate", column="estimate")
python: h.matrix_equals("r(curves)", "diagnostics/survival.txt", "discrete.km", column="observed")
* without windows only the graph shown last can be exported
foreach part in brier risk_groups {
    graph display g_times_`part'
    graph export `part'.png, name(g_times_`part') replace width(1000)
}
capture check_survival_predictions new_time
assert _rc == 102
check_survival_predictions new_time new_event, num_groups(2) `more' noplot
python: h.matrix_equals("r(summary)", "diagnostics/survival.txt", "new.estimate", column="estimate")

* causal effects
bart_machine_causal y treatment x1 x2 g, `small'
log using causal.txt, text replace name(checks)
check_causal_assumptions, propensity(model) estimand(ATT) `more' generate(k) name(g_causal)
log close checks
python: h.lines_in_log("causal.txt", "causal.model", "diagnostics", "printed.txt")
python: h.equal_to_values("k_weights", "diagnostics/causal.txt", "model.weights")
foreach part in overlap balance sensitivity {
    graph display g_causal_`part'
    graph export `part'.png, name(g_causal_`part') replace width(1000)
}
