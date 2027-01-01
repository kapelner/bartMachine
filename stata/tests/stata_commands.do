* Each command's main path in real Stata, with what it returns checked against the Python package, and every graph exported to a file.
python: import sys, sfi; sys.path.insert(0, sfi.Macro.getGlobal("BM_REPO") + "/stata/tests"); import stata_helpers as h

local small num_trees(10) num_burn_in(20) num_samples(40) num_chains(2) seed(3) threads($BM_THREADS) nolog
sysuse auto, clear

* ---- a regression, its replay with R's summary, and what it posts
bart_machine price mpg weight length turn i.foreign, `small'
python: import bartmachine, numpy as np
assert e(N) == 74 & e(num_trees) == 10 & e(num_samples) == 40 & e(num_chains) == 2 & e(classification) == 0
assert "`e(cmd)'" == "bart_machine" & "`e(model_name)'" == "bartmachine" & e(num_features) == 6
display "`e(features)'"
assert e(rhat) < . & e(sigsq_mean) > 0
matrix list e(inclusion)
log using replay.txt, text replace name(replay)
bart_machine
log close replay
python: text = open("replay.txt").read(); h.check("bartMachine v2.4.0 for regression" in text and "n = 74 and p = 6" in text, "the replay shows R's summary")

* ---- predict: every kind, equal to the Python package's numbers
predict yhat
predict lo hi, credible level(90)
predict plo phi, prediction
predict draw, draws
confirm variable draw1 draw40
capture confirm variable draw41
assert _rc
assert lo <= yhat & yhat <= hi & plo <= lo & hi <= phi
bart_predict_for_test_data price yhat
assert r(N) == 74 & r(L1_err) > 0 & r(rmse) > 0 & r(PseudoRsq) < 1
scalar by_hand = r(rmse)
bart_predict_for_test_data price, generate(by_model)
assert r(rmse) == by_hand & by_model == yhat
python: e = bartmachine.regression_errors(np.array(h.column("price"), float), np.array(h.column("yhat"))); h.check(sfi.Scalar.getValue("r(rmse)") == e["rmse"], "r(rmse) is the engine's")

* ---- the commands that fit more models
get_var_props_over_chain
matrix list r(importance)
investigate_var_importance, num_replicates(3) num_trees(5)
assert r(replicated) == 1
interaction_investigator, num_replicates(3) num_trees(5)
matrix list r(mean)
pd_plot weight, values(2000 3000 4000)
assert r(num_values) == 3
matrix list r(pd)
cov_importance_test weight, num_permutations(9)
assert r(p) > 0 & r(p) <= 1
var_selection_by_permute, num_replicates(2) num_permutations(20)
display "local: `r(local)'"
k_fold_cv, k_cvs(1 3) num_trees_cvs(5 10) k_folds(3) generate(oof)
assert r(num_points) == 4 & r(best) >= 1 & r(best) <= 4
matrix list r(cv)
python: h.check(sfi.Scalar.getValue("r(best_loss)") == min(bartmachine.regression_errors(np.array(h.column("price"), float), np.array(h.column(f"oof{j}")))["rmse"] for j in range(1, 5)), "the best loss is the engine's RMSE of its out-of-fold predictions")
rmse_by_num_trees, num_trees(5 10) num_replicates(2)
matrix list r(rmse)
get_sigsqs using draws_sigsq, replace
assert r(num_draws) == 40
get_var_counts_over_chain using draws_splits, replace
get_var_counts_over_chain using draws_trees, type(trees) replace

* ---- the graphs, each exported to a file
foreach kind in convergence yvsyhat pd {
    if "`kind'" == "convergence" {
        plot_convergence_diagnostics, name(g_convergence)
    }
    else if "`kind'" == "yvsyhat" {
        plot_y_vs_yhat, name(g_yvsyhat)
    }
    else {
        pd_plot weight, values(2000 3000 4000) name(g_pd)
        assert rowsof(r(pd)) == 3
    }
    graph export "graph_`kind'.png", name(g_`kind') replace width(600)
    confirm file "graph_`kind'.png"
}
foreach kind in sigsqs investigate_var_importance interaction_investigator rmse_by_num_trees cov_importance_test var_selection_by_permute {
    bartmachine_graph `kind', name(g_`kind')
    graph export "graph_`kind'.png", name(g_`kind') replace width(600)
    confirm file "graph_`kind'.png"
}
local obs = _N
check_assumption error_normality, name(g_normality)
assert rowsof(r(tests)) == 2 & _N == `obs'
graph export graph_normality.png, name(g_normality) replace width(600)
check_assumption homoskedasticity, tests(white) name(g_variance) nolog
graph export graph_variance.png, name(g_variance) replace width(600)
confirm file graph_normality.png
confirm file graph_variance.png
check_assumption error_normality, noplot name(g_none)
capture graph describe g_none
assert _rc
plot_y_vs_yhat, intervals(prediction) name(g_pi)
graph export graph_pi.png, name(g_pi) replace width(600)

* ---- save, drop, use: the same predictions
bart_machine_save using auto_model, replace
confirm file auto_model.bart
bartmachine_drop
bart_machine_load using auto_model
predict yhat2
assert yhat2 == yhat
log using use_replay.txt, text replace name(replay)
bart_machine
log close replay
python: text = open("use_replay.txt").read(); h.check("n = unknown (loaded from a model file)" in text, "a loaded model has no in-sample information, as in R")

* ---- an array of models (R's bartMachineArr) and the average of their predictions
bart_machine price mpg weight length turn i.foreign, name(arr) `small'
bart_machine_arr 3, nolog
assert "`r(arr)'" == "arr arr_2 arr_3" & r(num_models) == 3
predict avg, average(`r(arr)')
python: h.check(all(v is not None for v in h.column("avg")), "predict, average() gives every observation a value")

* ---- classification: probability, class, the confusion matrix of the summary with a threshold, the errors
bart_machine foreign mpg weight price, classification `small' name(cls)
assert e(classification) == 1 & e(class1) == 1
predict pr, pr
predict cl, class
bart_predict_for_test_data foreign pr, classification positive(1)
assert r(misclassification_error) >= 0 & r(brier_score) >= 0
matrix list r(counts)
log using cls_replay.txt, text replace name(replay)
bart_machine, prob_rule_class(0.7)
log close replay
python: text = open("cls_replay.txt").read(); h.check("bartMachine v2.4.0 for classification" in text and "confusion matrix:" in text and "predicted Foreign" in text, "the classification summary names the classes by their value labels")
k_fold_cv, k_cvs(1 2) k_folds(2)
assert "`r(loss)'" == "brier"
matrix list r(confusion)

* ---- three classes
generate quality = cond(rep78 <= 2, 1, cond(rep78 == 3, 2, 3)) if rep78 < .
bart_machine quality mpg weight price, classification `small' name(three)
assert e(num_classes) == 3
predict q1 q2 q3, pr
assert abs(q1 + q2 + q3 - 1) < 1e-9 if quality < .
predict qhat, class

* ---- missing values in the predictors
bart_machine price mpg weight i.rep78, use_missing_data missing_indicators `small' name(withmissing)
predict ymiss
assert ymiss < .

* ---- built in the background: the data may go meanwhile, and a stopped model is the current one
bart_machine price mpg weight, `small' name(waited)
scalar whole = e(sigsq_mean)
bart_machine price mpg weight, `small' name(built) nowait
assert "`e(cmd)'" == ""
bart_machine_wait, name(built)
assert e(sigsq_mean) == whole & e(num_samples) == 40 & "`e(model_name)'" == "built" & "`e(has_esample)'" == "0"
check_calibration, k_folds(2) seed(1) threads($BM_THREADS) nolog noplot
assert r(N) == _N
bart_machine price mpg weight, num_trees(10) num_burn_in(20) num_samples(2000000) num_chains(2) seed(3) threads($BM_THREADS) name(early) nowait
preserve
clear
sleep 500
bart_machine_progress, name(early)
assert r(done) == 0 & r(progress) > 0 & r(progress) < 1 & r(num_samples) == 2000000 & rowsof(r(iterations)) == 2
* the graph of the draws so far, in the empty dataset, which stays as it is
bart_machine_watch, name(early) once
assert r(done) == 0 & r(num_samples) == 2000000 & rowsof(r(convergence)) == 2 & c(k) == 0
graph describe bartmachine
capture noisily bart_machine_watch, name(early) time_delay_in_seconds(0.01)
assert _rc == 198
bart_machine_watch, name(built) time_delay_in_seconds(0.5)
assert r(done) == 1 & r(stopped) == 0
bart_machine_stop, name(early)
bart_machine_wait, name(early)
assert e(num_samples) > 0 & e(num_samples) < 2000000
restore
predict yearly
assert yearly < .

bartmachine_drop _all
