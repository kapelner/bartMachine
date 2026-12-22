* The models whose sampler does more than the trees, Bayesian causal forests, recurrent events, and the curves of survival and competing risks in real Stata,
* against bindings/reference/extended and wrappers: the bytes of the files, the numbers of predict and of the other commands exactly, R's texts.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h
set type double
set linesize 255
local options trees(10) burnin(50) samples(100) chains(2) seed(7) nolog threads(2)

import delimited using "$BM_REPO/bindings/reference/wrappers/data.csv", clear
generate logtime = ln(time)
generate byte cens = 1 - event
generate upper = y + cond(mod(_n, 3) == 1, 0.5, 0)
generate byte level = cond(y <= 0.8, 1, cond(y <= 1.6, 2, 3))
label define levels 1 "low" 2 "mid" 3 "high"
label values level levels
generate score = 0.3 + 0.4 * x1
save extended_data, replace

* ---- linear part, random intercepts, censored, ordinal and heteroskedastic models
local mixed y x1 x2 g, linearcovariates(x2) randomintercepts(g)
local mixed_class event x1 x2 g, classification randomintercepts(g)
local censored logtime x1 x2 g, censored(cens)
local interval y x1 x2 g, linearcovariates(x2) yupper(upper)
local ordinal level x1 x2 g, ordinal linearcovariates(x2)
local ordinal_cloglog level x1 x2 g, ordinal link(cloglog)
local heteroskedastic y x1 x2 g, heteroskedastic variancetrees(5)
foreach name in mixed mixed_class censored interval ordinal ordinal_cloglog heteroskedastic {
    use extended_data, clear
    log using "fit_`name'.txt", text replace name(said)
    bartmachine ``name'' `options'
    log close said
    python: h.lines_in_log("fit_`name'.txt", "`name'.fit", "extended")
    bartmachine_save using "`name'.bart", replace
    python: h.same_bytes("`name'.bart", "extended/`name'.bart")
    log using "loaded_`name'.txt", text replace name(said)
    bartmachine_use using "`name'.bart", name(again)
    log close said
    python: h.lines_in_log("loaded_`name'.txt", "`name'.loaded", "extended")

    * the ten rows of the reference: the first nine, and the first again, where g has random intercepts with a new level
    keep in 1/9
    expand 2 in 1
    if inlist("`name'", "mixed", "mixed_class") {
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
        bartmachine_draws using cutpoints, cutpoints replace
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
    if inlist("`name'", "mixed", "interval", "ordinal") {
        bartmachine_draws using linear, linear replace
        python: h.csv_equals("linear.csv", "beta_x2", "extended/`name'.txt", "beta")
    }
    if "`name'" == "mixed" {
        python: h.csv_equals("linear.csv", "intercept_a intercept_b intercept_c", "extended/mixed.txt", "random_intercepts")
        python: h.csv_equals("linear.csv", "tau_sq", "extended/mixed.txt", "tau_sq")
    }
    if "`name'" == "censored" {
        bartmachine_curves, times(0.5 1 2) generate(c)
        assert r(num_rows) == 10 & r(num_times) == 3
        python: h.matrix_equals("r(survival)", "extended/censored.txt", "aft.average_survival_mean", column="mean")
        python: h.equal_to_values("c_median_estimate", "extended/censored.txt", "aft.median_estimate")
        python: h.equal_to_values("c_rmst_mean", "extended/censored.txt", "aft.rmst_mean")
    }
    bartmachine_importance
    bartmachine_drop _all
}

* ---- Bayesian causal forests, with estimated and with given propensity scores
foreach name in bcf bcf_given {
    use extended_data, clear
    local scores = cond("`name'" == "bcf_given", "propensity(score)", "")
    log using "fit_`name'.txt", text replace name(said)
    bartmachine_bcf y treatment x1 x2 g, effecttrees(5) `scores' generate(t) `options'
    log close said
    python: h.lines_in_log("fit_`name'.txt", "`name'.fit", "extended")
    matrix averages = e(estimates)
    matrix averages = averages[1..., 1..4]
    python: h.matrix_equals("averages", "extended/`name'.txt", "causal.estimates", by_columns=True)
    python: h.equal_to_values("t_propensity", "extended/`name'.txt", "propensity")
    python: h.equal_to_values("t_flagged", "extended/`name'.txt", "causal.flagged")
    bartmachine_save using "`name'.bart", replace
    if "`name'" == "bcf_given" {
        python: h.same_bytes("bcf_given.bart", "extended/bcf_given.bart")
    }
    else {
        python: h.has_md5("bcf.bart", "extended", "bcf.md5")
    }
    bartmachine_draws using effects, effects replace
    python: h.csv_equals("effects.csv", "ate", "extended/`name'.txt", "ate_draws_training")
    log using "loaded_`name'.txt", text replace name(said)
    bartmachine_use using "`name'.bart", name(again)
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
bartmachine_recurrent t event x1 x2 g, id(id) `bm_test_options' threads(1) nolog
log close summary
assert e(num_subjects) == 80 & "`e(cmd)'" == "bartmachine_recurrent"
python: h.summary_in_log("fit_recurrent.txt", "wrappers/summary_recurrent_fit.txt")
bartmachine_save using recurrent.bart, replace
python: h.same_bytes("recurrent.bart", "wrappers/recurrent.bart")
log using loaded_recurrent.txt, text replace name(summary)
bartmachine_use using recurrent.bart, name(again)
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
    bartmachine_use using "$BM_REPO/bindings/reference/wrappers/`kind'.bart"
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
    bartmachine_hazard_ratio, over(first)
    assert rowsof(r(hazard_ratio)) == r(num_times) + 1 & r(num_rows_1) == 5
    python: h.equal_to_lines("c_rmst_mean", "wrappers/`kind'_predictions.txt", "curves.rmst_mean", 10)
}

* ---- after three or more classes: intervals, draws and errors; the draws of effects and of hurdle models; results larger than a matrix
import delimited using "$BM_REPO/bindings/reference/multiclass/data.csv", clear
encode y, generate(class)
bartmachine class x1 x2 g, classification trees(5) burnin(5) samples(10) chains(1) seed(7) nolog
predict double p1 p2 p3, pr
predict double lo hi, credible outcome(2)
assert lo <= hi & lo < .
predict double d, draws outcome(2)
egen double average = rowmean(d1-d10)
assert reldif(average, p2) < 1e-12
bartmachine_errors class p1 p2 p3, classification
assert r(num_classes) == 3 & rowsof(r(counts)) == 3 & r(brier_score) < .
use extended_data, clear
local small trees(5) burnin(5) samples(10) chains(1) seed(7) nolog
bartmachine_causal y treatment x1 x2 g, `small'
predict double e, draws
predict double effect, cate
egen double average = rowmean(e1-e10)
assert reldif(average, effect) < 1e-9
bartmachine_draws using effects, effects replace
confirm file effects.csv
bartmachine_hurdle y_hurdle x1 x2 g, `small'
predict double h, predictivedraws seed(3)
assert h10 < .
bartmachine y x1 x2 g, `small'
predict double pl pu, prediction drawsperrow(100)
assert pl < pu
bartmachine_weights in 1/3 using weights, replace
assert r(num_rows) == 3 & "`r(filename)'" == "weights.csv"
bartmachine_nodes using nodes, replace
assert "`r(filename)'" == "nodes.csv"
bartmachine_leaves in 1/3 using leaves, same replace
assert "`r(filename)'" == "leaves.csv"
import delimited using leaves.csv, clear
assert _N == 3 & c(k) == 80 & t1[1] == 5
import delimited using weights.csv, clear
egen double total = rowtotal(t*)
assert _N == 3 & reldif(total, 1) < 1e-6

* ---- the importance, the partial dependence and the permutation test of three classes, with their graphs
import delimited using "$BM_REPO/bindings/reference/multiclass/data.csv", clear
encode y, generate(class)
bartmachine class x1 x2 g, classification method(probit_independent) trees(10) burnin(50) samples(100) chains(2) seed(7) nolog
bartmachine_importance
assert colsof(r(importance)) == 4
bartmachine_graph importance
bartmachine_permtest g, permutations(7) nolog
python: h.scalar_equals("r(p)", "checks/multiclass.txt", "test_g_probit_independent.p_value")
python: h.scalar_equals("r(fit)", "checks/multiclass.txt", "test_g_probit_independent.fit")
bartmachine_graph permtest
bartmachine_pd x1, values(0.1 0.5 0.9)
assert rowsof(r(pd)) == 9 & colsof(r(pd)) == 5
bartmachine_graph pd
