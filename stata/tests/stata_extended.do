* The models whose sampler does more than the trees, Bayesian causal forests, recurrent events, and the curves of survival and competing risks in real Stata,
* against bindings/reference/extended and wrappers: the bytes of the files, the numbers of predict and of the other commands exactly, R's texts.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
set type double
set linesize 255
local options num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog threads(2)

import delimited using "$BM_REPO/bindings/reference/wrappers/data.csv", clear
generate double logtime = .
python: sfi.Data.store("logtime", None, h.reference_values("extended/censored_response.txt")["log_time"])
generate byte cens = 1 - event
generate upper = y + cond(mod(_n, 3) == 1, 0.5, 0)
generate byte level = cond(y <= 0.8, 1, cond(y <= 1.6, 2, 3))
label define levels 1 "low" 2 "mid" 3 "high"
label values level levels
generate score = 0.3 + 0.4 * x1
save extended_data, replace

* ---- nonparametric errors, against bindings/reference/dpm
log using "fit_dpm.txt", text replace name(said)
bart_machine y x1 x2 g, nonparametric_errors `options'
log close said
python: h.lines_in_log("fit_dpm.txt", "plain.fit", "dpm")
bart_machine_save using "dpm.bart", replace
python: h.same_bytes("dpm.bart", "dpm/plain.bart")
get_error_density using errors, replace level(95)
python: h.csv_equals("errors.csv", "grid", "dpm/plain.txt", "density.grid")
python: h.csv_equals("errors.csv", "density", "dpm/plain.txt", "density.density")
python: h.csv_equals("errors.csv", "ci_lower_bd ci_upper_bd", "dpm/plain.txt", "density.intervals")

* ---- linear part, random intercepts, censored, ordinal and heteroskedastic models
local mixed y x1 x2 g, linear_covariates(x2) random_intercepts(g)
local mixed_class event x1 x2 g, classification random_intercepts(g)
local censored logtime x1 x2 g, censored(cens)
local interval y x1 x2 g, linear_covariates(x2) y_upper(upper)
local ordinal level x1 x2 g, ordinal linear_covariates(x2)
local ordinal_cloglog level x1 x2 g, ordinal ordinal_link(cloglog)
local heteroskedastic y x1 x2 g, heteroskedastic num_variance_trees(5)
local heteroskedastic_prior y x1 x2 g, heteroskedastic num_variance_trees(5) variance_prior_sd(0.5)
local of_log time x1 x2 g, response_transform(log)
local of_log_mixed time x1 x2 g, response_transform(log) linear_covariates(x2) random_intercepts(g) heteroskedastic num_variance_trees(5)
foreach name in mixed mixed_class censored interval ordinal ordinal_cloglog heteroskedastic heteroskedastic_prior of_log of_log_mixed {
    use extended_data, clear
    log using "fit_`name'.txt", text replace name(said)
    bart_machine ``name'' `options'
    log close said
    python: h.lines_in_log("fit_`name'.txt", "`name'.fit", "extended")
    * the convergence diagnostics, whose f(x) is that of the whole model
    quietly bart_machine_convergence
    python: h.matrix_equals("r(diagnostics)", "extended/convergence.txt", "`name'.rhat", column="rhat")
    python: h.matrix_equals("r(diagnostics)", "extended/convergence.txt", "`name'.geweke_z_max", column="geweke_z_max")
    bart_machine_save using "`name'.bart", replace
    python: h.same_bytes("`name'.bart", "extended/`name'.bart")
    log using "loaded_`name'.txt", text replace name(said)
    bart_machine_load using "`name'.bart", name(again)
    log close said
    python: h.lines_in_log("loaded_`name'.txt", "`name'.loaded", "extended")

    * the ten rows of the reference: the first nine, and the first again, where g has random intercepts with a new level
    keep in 1/9
    expand 2 in 1
    if inlist("`name'", "mixed", "mixed_class", "of_log_mixed") {
        replace g = "d" in 10
    }
    predict m, mean
    python: h.equal_to_values("m", "extended/`name'.txt", "mean")
    predict lo hi, credible
    python: h.equal_to_values("lo", "extended/`name'.txt", "lower")
    python: h.equal_to_values("hi", "extended/`name'.txt", "upper")
    predict d, draws
    python: h.equal_to_values(["d%d" % j for j in range(1, 101)], "extended/`name'.txt", "draws")
    if inlist("`name'", "ordinal", "ordinal_cloglog") {
        predict p1 p2 p3, pr
        python: h.equal_to_values(["p1", "p2", "p3"], "extended/`name'.txt", "class_probs")
        predict c, class
        replace c = c - 1
        python: h.equal_to_values("c", "extended/`name'.txt", "class")
        get_cutpoints using cutpoints, replace
        python: h.csv_equals("cutpoints.csv", "cutpoint1 cutpoint2", "extended/`name'.txt", "cutpoints")
    }
    else if "`name'" != "mixed_class" {
        predict plo phi, prediction
        python: h.equal_to_values(["plo"], "extended/`name'.txt", "prediction_lower")
        python: h.equal_to_values(["phi"], "extended/`name'.txt", "prediction_upper")
        predict s, sd
        python: h.equal_to_values("s", "extended/`name'.txt", "sd_mean")
        predict sd_, sddraws
        python: h.equal_to_values(["sd_%d" % j for j in range(1, 101)], "extended/`name'.txt", "sd_draws")
    }
    if inlist("`name'", "mixed", "interval", "ordinal", "of_log_mixed") {
        get_linear_part using linear, replace
        python: h.csv_equals("linear.csv", "beta_x2", "extended/`name'.txt", "beta")
    }
    if "`name'" == "mixed" {
        python: h.csv_equals("linear.csv", "intercept_a intercept_b intercept_c", "extended/mixed.txt", "random_intercepts")
        python: h.csv_equals("linear.csv", "tau_sq", "extended/mixed.txt", "tau_sq")
    }
    if "`name'" == "censored" {
        bart_machine_aft_survival, times(0.5 1 2) generate(c)
        assert r(num_rows) == 10 & r(num_times) == 3
        python: h.matrix_equals("r(survival)", "extended/censored.txt", "aft.average_survival_mean", column="mean")
        python: h.equal_to_values("c_median_estimate", "extended/censored.txt", "aft.median_estimate")
        python: h.equal_to_values("c_rmst_mean", "extended/censored.txt", "aft.rmst_mean")
    }
    get_var_props_over_chain
    bartmachine_drop _all
}

* ---- Bayesian causal forests, with estimated and with given propensity scores
foreach name in bcf bcf_given {
    use extended_data, clear
    local scores = cond("`name'" == "bcf_given", "propensity(score)", "")
    log using "fit_`name'.txt", text replace name(said)
    bart_machine_bcf y treatment x1 x2 g, num_effect_trees(5) `scores' generate(t) `options'
    log close said
    python: h.lines_in_log("fit_`name'.txt", "`name'.fit", "extended")
    matrix averages = e(estimates)
    matrix averages = averages[1..., 1..4]
    python: h.matrix_equals("averages", "extended/`name'.txt", "causal.estimates", by_columns=True)
    python: h.equal_to_values("t_propensity", "extended/`name'.txt", "propensity")
    python: h.equal_to_values("t_flagged", "extended/`name'.txt", "causal.flagged")
    bart_machine_save using "`name'.bart", replace
    if "`name'" == "bcf_given" {
        python: h.same_bytes("bcf_given.bart", "extended/bcf_given.bart")
    }
    else {
        python: h.has_md5("bcf.bart", "extended", "bcf.md5")
    }
    bartmachine_draws using effects, effects replace
    python: h.csv_equals("effects.csv", "ate", "extended/`name'.txt", "ate_draws_training")
    log using "loaded_`name'.txt", text replace name(said)
    bart_machine_load using "`name'.bart", name(again)
    log close said
    python: h.lines_in_log("loaded_`name'.txt", "`name'.loaded", "extended")
    predict cate in 1/9, cate `scores'
    python: h.equal_to_values("cate", "extended/`name'.txt", "cate_mean", first=9)
    predict lo hi in 1/9, credible `scores'
    python: h.equal_to_values("lo", "extended/`name'.txt", "cate_lower", first=9)
    python: h.equal_to_values("hi", "extended/`name'.txt", "cate_upper", first=9)
    bartmachine_drop _all
}

* ---- recurrent events: an observation per event, and one at the end of the follow-up of those that do not end with an event
use extended_data, clear
generate id = _n
keep id end_time x1 x2 g
save subjects, replace
import delimited using "$BM_REPO/bindings/reference/wrappers/event_times.csv", clear
rename (subject time) (id t)
generate byte event = 1
save events, replace
merge m:1 id using subjects, nogenerate keep(match)
save histories, replace
use subjects, clear
generate t = end_time
merge 1:1 id t using events, nogenerate keep(master)
replace event = 0
append using histories
python: h.stata_options("wrappers")
log using fit_recurrent.txt, text replace name(summary)
bart_machine_recurrent t event x1 x2 g, id(id) `bm_test_options' threads(1) nolog
log close summary
assert e(num_subjects) == 80 & "`e(cmd)'" == "bart_machine_recurrent"
python: h.summary_in_log("fit_recurrent.txt", "wrappers/summary_recurrent_fit.txt")
bart_machine_save using recurrent.bart, replace
python: h.same_bytes("recurrent.bart", "wrappers/recurrent.bart")
log using loaded_recurrent.txt, text replace name(summary)
bart_machine_load using recurrent.bart, name(again)
log close summary
python: h.summary_in_log("loaded_recurrent.txt", "wrappers/summary_recurrent_loaded.txt")
keep if id <= 10
sort id t
bartmachine_records using intensities, replace
assert r(num_subjects) == 10 & r(num_records) == 946
foreach pair in "event record_y" "intensity intensity_mean" "intensity_lower intensity_lower" "cumulative_upper cumulative_upper" {
    gettoken column line : pair
    python: h.csv_equals("intensities.csv", "`column'", "wrappers/recurrent_predictions.txt", "recurrent." + "`line'".strip())
}
predict n
predict nlo nhi, credible
by id: keep if _n == 1
python: h.equal_to_lines("n", "wrappers/recurrent_predictions.txt", "recurrent.expected_mean", 10)
python: h.equal_to_lines("nlo", "wrappers/recurrent_predictions.txt", "recurrent.expected_lower", 10)
python: h.equal_to_lines("nhi", "wrappers/recurrent_predictions.txt", "recurrent.expected_upper", 10)
import delimited using intensities.csv, clear
assert _N == 946

* ---- all curves of survival and competing risks, with the cumulative incidences
foreach kind in survival competing_risks {
    use extended_data, clear
    bart_machine_load using "$BM_REPO/bindings/reference/wrappers/`kind'.bart"
    keep in 1/10
    bartmachine_curves, generate(c)
    python: h.matrix_equals("r(survival)", "wrappers/`kind'_predictions.txt", "curves.average_survival_mean", column="mean")
    if "`kind'" == "competing_risks" {
        python: h.matrix_equals("r(incidence)", "wrappers/`kind'_predictions.txt", "curves.average_incidence_mean", column="mean")
        python: h.matrix_equals("r(incidence)", "wrappers/`kind'_predictions.txt", "curves.average_incidence_lower", column="lower")
        predict i, incidence(3) cause(2)
        assert i == c_i2_3
        predict ilo ihi, credible incidence(3) cause(2)
        assert ilo == c_i2_l_3 & ihi == c_i2_u_3
    }
    predict s, survival(3)
    assert s == c_s3
    generate byte first = _n <= 5
    bart_machine_hazard_ratio, over(first)
    assert rowsof(r(hazard_ratio)) == r(num_times) + 1 & r(num_rows_1) == 5
    python: h.equal_to_lines("c_rmst_mean", "wrappers/`kind'_predictions.txt", "curves.rmst_mean", 10)
}

* ---- after three or more classes: intervals, draws and errors; the draws of effects and of hurdle models; results larger than a matrix
import delimited using "$BM_REPO/bindings/reference/multiclass/data.csv", clear
encode y, generate(class)
bart_machine class x1 x2 g, classification num_trees(5) num_burn_in(5) num_samples(10) num_chains(1) seed(7) nolog
predict double p1 p2 p3, pr
predict double lo hi, credible outcome(2)
assert lo <= hi & lo < .
predict double d, draws outcome(2)
egen double average = rowmean(d1-d10)
assert reldif(average, p2) < 1e-12
bart_predict_for_test_data class p1 p2 p3, classification
assert r(num_classes) == 3 & rowsof(r(counts)) == 3 & r(brier_score) < .
use extended_data, clear
local small num_trees(5) num_burn_in(5) num_samples(10) num_chains(1) seed(7) nolog
bart_machine_causal y treatment x1 x2 g, `small'
predict double e, draws
predict double effect, cate
egen double average = rowmean(e1-e10)
assert reldif(average, effect) < 1e-9
bartmachine_draws using effects, effects replace
confirm file effects.csv
bart_machine_hurdle y_hurdle x1 x2 g, `small'
predict double h, predictivedraws seed(3)
assert h10 < .
bart_machine y x1 x2 g, `small'
predict double pl pu, prediction num_draws_per_row(100)
assert pl < pu
get_projection_weights in 1/3 using weights, replace
assert r(num_rows) == 3 & "`r(filename)'" == "weights.csv"
extract_raw_node_data using nodes, replace
assert "`r(filename)'" == "nodes.csv"
node_prediction_training_data in 1/3 using leaves, same replace
assert "`r(filename)'" == "leaves.csv"
import delimited using leaves.csv, clear
assert _N == 3 & c(k) == 80 & t1[1] == 5
import delimited using weights.csv, clear
egen double total = rowtotal(t*)
assert _N == 3 & reldif(total, 1) < 1e-6

* ---- the importance, the partial dependence and the permutation test of three classes, with their graphs
import delimited using "$BM_REPO/bindings/reference/multiclass/data.csv", clear
encode y, generate(class)
bart_machine class x1 x2 g, classification multiclass_method(probit_independent) num_trees(10) num_burn_in(50) num_samples(100) num_chains(2) seed(7) nolog
investigate_var_importance
assert colsof(r(importance)) == 4
bartmachine_graph investigate_var_importance
cov_importance_test g, num_permutations(7) nolog
python: h.scalar_equals("r(p)", "checks/multiclass.txt", "test_g_probit_independent.p_value")
python: h.scalar_equals("r(fit)", "checks/multiclass.txt", "test_g_probit_independent.fit")
bartmachine_graph cov_importance_test
pd_plot x1, values(0.1 0.5 0.9)
assert rowsof(r(pd)) == 9 & colsof(r(pd)) == 5
