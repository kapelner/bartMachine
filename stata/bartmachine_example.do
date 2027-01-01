* bartmachine_example.do: every command of bartMachine for Stata, on the automobile data that come with Stata.
*
* BETA: this do-file runs in StataNow 19.5 MP on Linux and Windows (stata/TESTED.md); not yet tried in Stata 14 to 18
* or on macOS. If a line fails, please report it, with the message, at
* https://github.com/kapelner/bartMachine/issues
*
* Needs Stata 14.1 or later.
* The whole file fits a few hundred small models; it should take a few minutes.

version 14
clear all
sysuse auto

* ---- A regression. seed() and num_chains() together make the fit reproducible on every machine.
bart_machine price mpg weight length turn i.foreign, seed(1) num_chains(4)

* Whether the installation works, and how the engine was compiled (R's bart_machine_build_info())
bart_machine_build_info

* Whether predictions use a GPU (they do not by default): the GPUs of this computer, the choice, and what is used
bart_machine_gpu_devices
set_bart_machine_gpu off
bart_machine_gpu_status

* The model again, and what it stored
bart_machine
ereturn list
matrix list e(inclusion)

* Predictions: posterior mean, 90% credible interval of the regression function, 95% prediction interval
predict yhat
predict lo hi, credible level(90)
predict plo phi, prediction
* Every posterior draw of the regression function, in draw1, draw2, ...
predict draw, draws
summarize yhat lo hi plo phi draw1 draw2
* The errors in the training data (L1, L2, RMSE, pseudo R-squared), as R's summary computes them: of the model's predictions, and of any given ones
bart_predict_for_test_data price
bart_predict_for_test_data price yhat
drop draw*

* Has the sampler converged? e(rhat) should be near 1; the graph shows sigma^2 and the trees by iteration.
display e(rhat) "  " e(ess_bulk) "  " e(ess_tail)
plot_convergence_diagnostics
* Are the errors normal, with the same variance everywhere?
check_assumption error_normality
* Fitted against actual values, with intervals
plot_y_vs_yhat, intervals(prediction) name(fit)
* The posterior of sigma^2
bartmachine_graph sigsqs
get_sigsqs using bm_sigsq, replace
get_var_counts_over_chain using bm_splits, replace
get_var_counts_over_chain using bm_trees, type(trees) replace
bartmachine_draws using bm_concentrations, concentrations replace

* ---- Which predictors matter
get_var_props_over_chain, type(trees) splitprobs
investigate_var_importance, num_replicates(5) num_trees(20)
bartmachine_graph investigate_var_importance
interaction_investigator
interaction_investigator, num_replicates(5) num_trees(20)
bartmachine_graph interaction_investigator, num_var_plot(10)

* Two more models of the same data and options, and the average of the predictions of the three (R's bartMachineArr())
bart_machine_arr 3
predict yhat_average, average(`r(arr)')

* Partial dependence of the price on the weight
pd_plot weight
pd_plot weight, values(2000(500)4500) level(90)

* A permutation test of weight and length together, and of all predictors
cov_importance_test weight length, num_permutations(50)
display r(p)
bartmachine_graph cov_importance_test
cov_importance_test, num_permutations(50)

* Is the price linear in the predictors? (R's linearity_test(), stopped early once it cannot reject)
linearity_test, num_permutations(99) stop_alpha(0.05)
display r(p)

* R's convergence diagnostics, the nodes of the trees of the first posterior sample and the projection weights at 3 cars
bart_machine_convergence
extract_raw_node_data, g(1)
display r(num_nodes)
get_projection_weights in 1/3
get_projection_weights in 1/3, regression_kludge
* The leaves of these cars in the trees of the first posterior sample, and the training cars in the same leaf of its first tree
node_prediction_training_data in 1/3, same tree(1)
matrix list r(leaves)

* Variable selection by permutation (Bleich et al. 2014)
var_selection_by_permute, num_replicates(5) num_permutations(40)
display "`r(local)'"
bartmachine_graph var_selection_by_permute
* Which of its three rules predicts best
var_selection_by_permute_cv, k_folds(3) num_replicates(2) num_permutations(20)
display "`r(best_method)': `r(important_vars)'"

* ---- How well does it predict? Cross-validation over a grid, and the error by number of trees
k_fold_cv, k_cvs(2 3 5) num_trees_cvs(20 50) k_folds(5)
matrix list r(cv)
display "`r(best_options)'"
matrix list r(errors)
rmse_by_num_trees, num_trees(10 50 100) num_replicates(3)
bartmachine_graph rmse_by_num_trees
* The same choice and the model with the best setting in one command, as R's bartMachineCV(); and a search between the values
bart_machine_cv price mpg weight length turn i.foreign, k_cvs(2 3) num_trees_cvs(20 50) nu_q_cvs(3 0.9) k_folds(3) seed(1) num_chains(2) name(best)
matrix list e(cv_stats)
predict yhat_best
bart_machine_cv price mpg weight, k_cvs(1 5) num_trees_cvs(10 50) search(random) search_budget(4) k_folds(3) seed(1) num_chains(2) name(searched)
matrix list e(cv_trials)
* The matrix that the trees split on
dummify_data mpg i.foreign i.rep78, generate(feature)
describe feature*
drop feature* yhat_best
* back to the first model
quietly bart_machine price mpg weight length turn i.foreign, seed(1) num_chains(4) nolog

* ---- The assumptions about the noise, and the numbers of the summary
check_assumption homoskedasticity, seed(1)
check_assumption independence, order(mpg) groups(foreign) coordinates(weight length) seed(1)
check_assumption error_normality, generate(residual)
matrix list r(tests)
* ---- Checks of the model: its predictive distribution, out of fold; simulated prices; regions of systematic errors, also in variables that it was not given
check_calibration, seed(1) name(calibration)
matrix list r(table)
log_predictive_density, seed(1)
check_posterior_predictive, statistics(skewness max) num_draws(200) seed(1) name(predictive)
check_systematic_error_regions, search_in(headroom trunk) seed(1) name(regions)
quietly bart_machine price mpg weight length in 1/50, seed(1) num_chains(4) name(first50) nolog
check_calibration price in 51/74, seed(1) noplot
check_extrapolation in 51/74, generate(far) name(far)
quietly bart_machine price mpg weight length turn i.foreign, seed(1) num_chains(4) nolog
bartmachine_summary
display r(rmse) "  " r(PseudoRsq)

* ---- Saving the model, and using it again (also from R, Python and the other languages of bartMachine)
bart_machine_save using bm_auto, replace
bartmachine_drop
bart_machine_load using bm_auto
predict yhat2
assert yhat2 == yhat

* ---- Missing values: rep78 is missing in five cars. With use_missing_data the trees split on missingness.
bart_machine price mpg weight i.rep78, verbose use_missing_data missing_indicators seed(1) num_chains(4) name(withmissing)
predict yhat_missing

* ---- Classification: the probability that a car is foreign
bart_machine foreign mpg weight price, classification seed(1) num_chains(4) name(cls)
predict pr, pr
predict class, class verbose
tabulate foreign class
k_fold_cv, k_cvs(1 2 3)

* ---- Three classes: rep78 grouped into poor (1, 2), fair (3) and good (4, 5); a probability per class
generate quality = cond(rep78 <= 2, 1, cond(rep78 == 3, 2, 3)) if rep78 < .
bart_machine quality mpg weight price, classification seed(1) num_chains(4) name(three)
bart_machine_convergence, num_rows(5)
predict p1 p2 p3, pr
predict quality_hat, class
predict lo3 hi3, credible outcome(3)
bart_predict_for_test_data quality p1 p2 p3, classification
bart_machine quality mpg weight price, classification multiclass_method(sequential) class_order(3 2 1) seed(1) num_chains(4) name(sequential)

* ---- The models built on the fits. These data have no treatment, times or zeros of their own: they are made up here.
set seed 1
generate treated = runiform() < invlogit((mpg - 21) / 5)
generate price_k = price / 1000 + 2 * treated
bart_machine_causal price_k treated mpg weight i.foreign, seed(1) num_chains(4) name(causal)
matrix list e(estimates)
predict cate, cate
predict cate_low cate_high, credible
check_causal_assumptions, seed(1) name(causes)
matrix list r(balance)

* Bayesian causal forests give the effect a forest of its own
bart_machine_bcf price_k treated mpg weight i.foreign, num_trees(50) num_burn_in(100) num_samples(200) seed(1) num_chains(2) name(bcf) generate(b)
predict cate_bcf, cate
bartmachine_draws using bm_effects, effects replace

generate time = rexponential(exp(-(weight - 3000) / 1000))
generate died = runiform() < 0.7
bart_machine_survival time died mpg weight, num_time_points(10) seed(1) num_chains(4) name(survival)
predict rmst
predict s3, survival(3)
bartmachine_curves, generate(c)
matrix list r(survival)
drop c_*
check_survival_predictions, num_groups(2) seed(1) name(times)
matrix list r(summary)
generate cause = died * (1 + (runiform() < 0.5))
bart_machine_competing_risks time cause mpg weight, num_time_points(10) seed(1) num_chains(4) name(risks)
predict i3, incidence(3) cause(2)
predict i3_low i3_high, credible incidence(3) cause(2)
bartmachine_curves
matrix list r(incidence)
bart_machine_hazard_ratio, over(foreign) event(2)
matrix list r(hazard_ratio)

* ---- More than trees: a linear part, random intercepts, a censored time, unequal variances, and an ordinal response
bart_machine price mpg weight turn i.rep78 if rep78 < ., linear_covariates(weight) random_intercepts(rep78) seed(1) num_chains(4) name(mixed)
predict price_mixed
get_linear_part using bm_linear, replace
generate logtime = ln(time)
generate lost = 1 - died
bart_machine logtime mpg weight, censored(lost) seed(1) num_chains(4) name(aft)
bart_machine_aft_survival in 1/5, times(0.5 1 2) generate(aft)
bart_machine price mpg weight i.foreign, heteroskedastic num_variance_trees(20) seed(1) num_chains(4) name(unequal)
predict noise, sd
bart_machine rep78 mpg weight price if rep78 >= 3, ordinal seed(1) num_chains(4) name(ordinal)
predict r3 r4 r5, pr
get_cutpoints using bm_cutpoints, replace
bart_machine price mpg weight i.foreign, nonparametric_errors seed(1) num_chains(4) name(free)
get_error_density using bm_error_density, replace

* ---- A model that is built in the background, and stopped early with the draws that there are
bart_machine price mpg weight i.foreign, num_samples(1000000) seed(1) num_chains(2) name(early) nowait
sleep 1000
bart_machine_progress, name(early)
display "share done: " r(progress)
* the draws of every chain so far; without once the graph is renewed until the model is done, or Break is pressed
bart_machine_watch, name(early) once
bart_machine_stop, name(early)
bart_machine_wait, name(early)
display "draws: " e(num_samples)
bart_machine_cv price mpg weight i.foreign, k_cvs(2 5) num_trees_cvs(20 50) seed(1) num_chains(2) name(chosen) nowait
bart_machine_wait, name(chosen)
matrix list e(cv_stats)

generate repairs = cond(runiform() < 0.4, 0, exp(rnormal(mpg / 20, 0.3)))
bart_machine_hurdle repairs mpg weight i.foreign, seed(1) num_chains(4) name(hurdle)
predict pzero, probzero
bart_machine_save using bm_hurdle, replace
bart_machine_load using bm_hurdle, name(hurdle2)
predict mean2, mean

generate years = 1 + 3 * runiform()
generate claims = rpoisson(years * exp(mpg / 20 - 1))
bart_machine_count claims mpg weight i.foreign, exposure(years) family(negative_binomial) seed(1) num_chains(4) name(counts)
predict nlower nupper, prediction exposure(10)
predict nzero, probzero exposure(years)
bartmachine_draws using bm_dispersion, dispersion replace

* ---- Recurrent events: an observation per repair of a car, and one at the end of its follow-up
preserve
keep make mpg weight foreign
generate id = _n
expand 1 + rpoisson(0.5 + mpg / 40)
bysort id: generate when = sum(ceil(4 * runiform()))
by id: generate byte repair = _n < _N
bart_machine_recurrent when repair mpg weight i.foreign, id(id) num_trees(20) seed(1) num_chains(2) name(recurrent)
predict expected
bartmachine_records using bm_records in 1/20, replace
restore

* Several models are now in memory; free them
bartmachine_drop _all
