* bartmachine_vignette.do: the vignette of the R package bartMachine (Kapelner and Bleich 2016, Journal of Statistical Software 70(4),
* https://doi.org/10.18637/jss.v070.i04, brought up to date for version 2.3.0), with the same data, settings and seeds, in Stata.
* The text that goes with it is the help file: help bartmachine_vignette.
*
* BETA: this do-file runs in StataNow 19.5 MP on Linux and Windows, where its numbers equal R's (stata/TESTED.md); not yet tried in
* Stata 14 to 18 or on macOS. The outputs in help bartmachine_vignette are those of these commands through the
* plugin that the ado files call, run with a stand-in for Stata by stata/tests/vignette_run.py; the outputs of
* Stata's own commands there (import, generate, summarize, regress, swilk, ttest, tabulate, ...) were computed by that script in Python.
* If a line fails, please report it, with the message, at https://github.com/kapelner/bartMachine/issues
*
* Needs Stata 14.1 or later. Run it from the folder
* stata/ of a checkout of the repository, which has the data of R's vignette in ../bindings/vignette/data. The classification part
* downloads the data Pima.te (of the R package MASS, under the GPL) once. The whole file fits about two thousand models; on one
* processor it takes about a quarter of an hour.

version 14
clear all
* numbers as doubles, as in R: import delimited and generate store floats otherwise, which would change the data and so the models
set type double
local data "../bindings/vignette/data"
* threads(): any number gives the same results; num_chains() is what R's vignette sets (R: one chain per core, on 4 cores)
local threads 4

* ==> 582 The automobile data, without the rows that have missing values (R: na.omit). String variables are factors.
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
ds log_price, not
local predictors `r(varlist)'

* ==> 614 A model with the default settings (4 threads, as R's 4 cores: the summary says so; the model does not depend on them)
bart_machine log_price `predictors', seed(1) threads(4) nolog
local features_complete `e(features)'
estimates store default

* ==> 634 R's print(bart_machine): the summary of the model, line for line, from the engine; bart_machine without a varlist shows it again
estimates restore default
bart_machine

* ==> 686 Out-of-sample errors by 10-fold cross-validation. As R's k_fold_cv, the folds come from the seed and, for a regression, the
* models of the folds have one chain.
k_fold_cv, k_folds(10) num_chains(1) generate(oof) nolog
list oof1 in 1/7
* the errors of the out-of-fold predictions, by the engine, as R's k_fold_cv
bart_predict_for_test_data log_price oof1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)

* ==> 725 The out-of-sample RMSE by the number of trees, with the defaults of the Python package (up to 200 trees, 4 replicates)
rmse_by_num_trees, nolog
bartmachine_graph rmse_by_num_trees

* ==> 772 R's bartMachineCV: the grid of k, the pairs of nu and q, and the numbers of trees; then the winner is fitted
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1) nolog
local best `r(best_options)'
display "the winner: `best'"
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
estimates store cv

* ==> 796 Its out-of-sample errors, by the same 10 folds
k_fold_cv, k_folds(10) num_chains(1) generate(oofcv) nolog
* the errors of the out-of-fold predictions, by the engine, as R's k_fold_cv
bart_predict_for_test_data log_price oofcv1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)

* ==> 811 alpha cross-validated too: the lowest out-of-fold RMSE at alpha 0.5 and at 0.95. (The models of the folds are shared by the
* points that differ only in nu and q, never across values of alpha, so a grid per value of alpha gives the same errors as one grid.)
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.5) num_chains(1) nolog
display "alpha 0.5:  " %9.7f r(best_loss)
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.95) num_chains(1) nolog
display "alpha 0.95: " %9.7f r(best_loss)

* ==> 882 Predictions of the first seven cars
predict yhat_cv in 1/7
list yhat_cv in 1/7

* ==> 913 R's check_assumption_error_normality
check_assumption error_normality, name(normality)

* ==> 973 R's check_assumption_homoskedasticity
check_assumption homoskedasticity, seed(1) name(variance) threads(`threads') nolog

* ==> 1109 R's check_assumption_independence: the body styles as groups
check_assumption independence, groups(body_style) seed(1) threads(`threads') nolog

* ==> 1123 Scores of the students of 30 schools, drawn by R with set.seed(7)
preserve
import delimited using "`data'/independence_groups.csv", clear
bart_machine score hours prior, seed(7) num_chains(1) threads(`threads') name(students) nolog
check_assumption independence, groups(school) seed(7) threads(`threads') nolog

* ==> 1145 A random intercept for each school, on held-out students
generate held_out = mod(_n, 5) == 0
bart_machine score hours prior if held_out == 0, seed(7) num_chains(1) threads(`threads') name(plain_s) nolog
predict plain_mean if held_out == 1
bart_machine score hours prior school if held_out == 0, random_intercepts(school) seed(7) num_chains(1) threads(`threads') name(intercept_s) nolog
predict intercept_mean if held_out == 1
bart_predict_for_test_data score plain_mean if held_out == 1
display "out-of-sample RMSE, plain:             " %5.3f r(rmse)
bart_predict_for_test_data score intercept_mean if held_out == 1
display "out-of-sample RMSE, random intercepts: " %5.3f r(rmse)

* ==> 1166 Daily readings whose noise is autocorrelated, drawn by R with set.seed(8)
import delimited using "`data'/independence_order.csv", clear
generate day = _n
bart_machine ozone temperature wind, seed(8) num_chains(1) threads(`threads') name(days) nolog
check_assumption independence, order(day) seed(8) threads(`threads') nolog

* ==> 1181 Plots of land that share a surface; then the automobile data and their model again
import delimited using "`data'/independence_coordinates.csv", clear
bart_machine yield rain slope, seed(8) num_chains(1) threads(`threads') name(land) nolog
check_assumption independence, coordinates(east north) seed(8) threads(`threads') nolog
restore
estimates restore cv

* ==> 2169 R's linearity_test(X, y, seed = 1): a model of the default settings of the residuals of least squares, against sign-flip null draws
estimates restore default
linearity_test, threads(`threads') nolog
estimates restore cv

* ==> 1250 The plots of convergence
plot_convergence_diagnostics

* ==> 1311 Several chains: the Friedman function, n = 500, p = 10, drawn by R with set.seed(12)
import delimited using "`data'/friedman_chains.csv", clear
bart_machine y x1-x10, num_chains(4) dispersed_starts seed(1) threads(`threads') name(fr) nolog
estimates store fr
plot_convergence_diagnostics

* ==> 1425 Thinning: 20 iterations for every draw kept
bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog
display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)

* ==> 1620 Credible and prediction intervals for the 100th car of the training data
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
estimates restore cv
predict ci_lo ci_hi in 100, credible
list ci_lo ci_hi in 100

* ==> 1628
predict pi_lo pi_hi in 100, prediction
list pi_lo pi_hi in 100

* ==> 1666 How often they contain their target: 10,000 new observations of the Friedman function (drawn by R with set.seed(13))
import delimited using "`data'/friedman_intervals_test.csv", clear
estimates restore fr
predict ci_lo ci_hi, credible
generate covered = ci_lo <= f & f <= ci_hi
summarize covered

* ==> 1673
predict pi_lo pi_hi, prediction
generate covered_y = pi_lo <= y & y <= pi_hi
summarize covered_y

* ==> 1680 The first 500, against the response and, for the credible intervals, against the true f
plot_y_vs_yhat in 1/500, intervals(prediction) outofsample
preserve
replace y = f
plot_y_vs_yhat in 1/500, intervals(credible) outofsample
restore

* ==> 1769 Checks of the predictions. The PIT of the automobile data under the cross-validated model, which is fitted again, as other data were
* in memory since and a check needs the estimation sample (the same seed gives the same model)
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
quietly bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
estimates store cv
check_calibration, seed(1) threads(`threads') noplot nolog

* ==> 1790 Counts that vary more than a Poisson distribution allows, drawn by R with set.seed(1)
preserve
import delimited using "`data'/counts.csv", clear
quietly bart_machine_count y x1 x2, family(negative_binomial) seed(1) num_chains(4) threads(`threads') name(nb) nolog
estimates store nb
quietly check_calibration, seed(1) threads(`threads') name(calibration_nb) nolog
quietly bart_machine_count y x1 x2, seed(1) num_chains(4) threads(`threads') name(poisson) nolog
check_calibration, seed(1) threads(`threads') name(calibration_poisson) nolog

* ==> 1848 Responses simulated from the Poisson model against the observed ones
check_posterior_predictive, seed(1) threads(`threads') noplot nolog

* ==> 1868 The log predictive density of the Poisson model, then that of the negative binomial one
log_predictive_density, seed(1) threads(`threads') nolog
estimates restore nb
log_predictive_density, seed(1) threads(`threads') nolog

* ==> 1890 A model that is given one of three predictors (R's data, drawn with set.seed(1)): where it errs in one direction
import delimited using "`data'/error_regions.csv", clear
quietly bart_machine y x1, seed(1) num_chains(4) threads(`threads') name(without_x2_x3) nolog
check_systematic_error_regions, search_in(x1 x2 x3) seed(1) threads(`threads') noplot nolog

* ==> 1921 The automobile data and their model again, and three new cars below them: the first three with other horsepower and width
restore
estimates restore cv
set obs 163
foreach v of varlist `predictors' {
    replace `v' = `v'[_n - 160] in 161/163
}
replace horsepower = cond(_n == 161, 100, cond(_n == 162, 200, 600)) in 161/163
replace width = cond(_n == 163, 90, 66) in 161/163
check_extrapolation in 161/163, threads(`threads') noplot nolog

* ==> 1954 Inclusion proportions, averaged over 20 models of 20 trees with the settings of the cross-validated model. The commands that
* fit models again need the estimation sample, so the model is fitted again on these data (the same seed gives the same model).
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
investigate_var_importance, num_replicates(20) num_trees(20) nolog
bartmachine_graph investigate_var_importance

* ==> 1983 Counting the trees that use a predictor instead of its splits
investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog
matrix list r(importance), format(%5.3f)

* ==> 2093 Permutation tests of covariates, with the settings of the cross-validated model
cov_importance_test width, nolog
bartmachine_graph cov_importance_test
cov_importance_test body_style, nolog
bartmachine_graph cov_importance_test
cov_importance_test width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog
bartmachine_graph cov_importance_test
cov_importance_test, nolog
bartmachine_graph cov_importance_test

* ==> 2226 Partial dependence at the 5%, 10%, 20%, ..., 90% and 95% quantiles, and the prices at the ends
pd_plot horsepower
matrix PD = r(pd)
display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])
pd_plot stroke

* ==> 2278 The trees of a small model, a picture per posterior sample (BART_sample_00001.png, ...), of which the first is kept
quietly bart_machine log_price `predictors', num_trees(3) num_samples(4) num_chains(1) seed(10) nolog print_tree_illustrations
local pictures : dir "." files "BART_sample_*.png"
local pictures : list sort pictures
display `"`pictures'"'
copy BART_sample_00001.png tree_illustrations.png, replace
foreach picture of local pictures {
    erase "`picture'"
}

* ==> 2349 All 201 cars: missing values in the trees, and an indicator of missingness for each column that has missing values
import delimited using "`data'/automobile.csv", clear
* the output of the fit ends with R's print() of the model
bart_machine log_price `predictors', use_missing_data missing_indicators seed(1) threads(4) name(missing) nolog

* ==> 2381 The nine new features
local new_features `e(features)'
local new : list new_features - features_complete
display "`new'"

* ==> 2414 Without the indicators: the credible interval of the 20th car, and with two of its values missing
bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog
predict lo hi in 20, credible
list lo hi in 20

* ==> 2422
preserve
replace curb_weight = . in 20
replace symboling = . in 20
predict lo_m hi_m in 20, credible
list lo_m hi_m in 20
restore

* ==> 2452 Variable selection: the models of permuted responses have one chain, as R's
var_selection_by_permute, num_chains(1) nolog
bartmachine_graph var_selection_by_permute

* ==> 2608 An informed prior: the Friedman function with 5 useful and 95 useless predictors (drawn by R with set.seed(11))
import delimited using "`data'/friedman_informed_train.csv", clear
local prior : display _dup(5) "10 " _dup(95) "1 "
* both fits fix the weights with nosparse; see the sparse prior, the default since 2.3.0, below
bart_machine y x1-x100, nosparse seed(1) num_chains(4) threads(`threads') name(uninformed) nolog
estimates store uninformed
bart_machine y x1-x100, cov_prior_vec(`prior') nosparse seed(1) num_chains(4) threads(`threads') name(informed) nolog
estimates store informed
bart_machine y x1-x100, sparse seed(1) num_chains(4) threads(`threads') name(sparse) nolog
estimates store sparse
import delimited using "`data'/friedman_informed_test.csv", clear
estimates restore uninformed
predict yhat_u
bart_predict_for_test_data y yhat_u
display "RMSE, uninformed: " %9.7f r(rmse)

* ==> 2617
estimates restore informed
predict yhat_i
bart_predict_for_test_data y yhat_i
display "RMSE, informed: " %9.7f r(rmse)

* ==> 2635
estimates restore sparse
predict yhat_s
bart_predict_for_test_data y yhat_s
display "RMSE, sparse prior: " %9.7f r(rmse)

* ==> 2694 Interactions: the Friedman function with 10 covariates (drawn by R with set.seed(12)), averaged over 25 models of 20 trees
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(fr10) nolog
estimates store fr10
interaction_investigator, num_replicates(25) num_trees(20) nolog
bartmachine_graph interaction_investigator, num_var_plot(10)

* ==> 2757 Interaction constraints: only x1 and x2 may interact
bart_machine y x1-x10, interaction_constraints(x1 x2, x3, x4, x5) seed(1) num_chains(4) threads(`threads') name(constrained) nolog
estimates store constrained
import delimited using "`data'/friedman_interactions_test.csv", clear
estimates restore fr10
predict yhat_d
bart_predict_for_test_data y yhat_d
display "RMSE, default: " %9.7f r(rmse)

* ==> 2768
estimates restore constrained
predict yhat_c
bart_predict_for_test_data y yhat_c
display "RMSE, constrained: " %9.7f r(rmse)

* ==> 2794 Split values from a grid of 100 cuts: three heavy-tailed predictors (drawn by R with set.seed(2))
import delimited using "`data'/heavy_tailed_train.csv", clear
bart_machine y x1 x2 x3, seed(2) num_chains(4) threads(`threads') name(heavy) nolog
estimates store heavy
bart_machine y x1 x2 x3, num_cuts(100) seed(2) num_chains(4) threads(`threads') name(grid) nolog
estimates store grid
import delimited using "`data'/heavy_tailed_test.csv", clear
estimates restore heavy
predict yhat_h
bart_predict_for_test_data y yhat_h
display "RMSE, default: " %9.5f r(rmse)

* ==> 2810
estimates restore grid
predict yhat_g
bart_predict_for_test_data y yhat_g
display "RMSE, grid of 100 cuts: " %9.5f r(rmse)

* ==> 3162 Averaging several models: R's bartMachineArr(bart_machine, R = 10), the fit and 9 more models of the same data and options (bit for
* bit as R's), and the average of their predictions at the 1,000 test observations, as R's predict_bartMachineArr
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(arr) nolog
bart_machine_arr 10, nolog
local arr `r(arr)'
import delimited using "`data'/friedman_interactions_test.csv", clear
predict yhat_arr, average(`arr')
bart_predict_for_test_data y yhat_arr
display "RMSE of the average of the 10 models: " %9.6f r(rmse)

* ==> 3200 Saving a model in the file that every language reads, and using it again: R's bartMachine(X, y, seed = 1) on the Friedman data,
* bart_machine_save() and bart_machine_load() (the file is R's, byte for byte)
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(demo) nolog
predict yhat_fit in 1/4
local model "bart_demo.bart"
bart_machine_save using "`model'", replace
bartmachine_drop demo
bart_machine_load using "`model'", name(demo)
predict yhat_demo in 1/4
list yhat_demo in 1/4

* ==> 3277 The size of the file in MB (R's file.size() / 1e6), and whether the loaded model predicts as the fitted one did
checksum "`model'"
display "size of the file: " %8.5f r(filelen) / 1e6 " MB"
count if yhat_demo != yhat_fit in 1/4

* ==> 3361 Reproducibility: with seed() and num_chains(), the number of threads does not matter
bart_machine y x1-x10, num_chains(4) seed(1) threads(4) name(four) nolog
predict p_four
bart_machine y x1-x10, num_chains(4) seed(1) threads(1) name(one) nolog
predict p_one
count if p_four != p_one

* ==> 3413 Classification: Pima.te of the R package MASS (GPL), downloaded once from Rdatasets and checked
capture mkdir "`data'/downloaded"
capture confirm file "`data'/downloaded/Pima.te.csv"
if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv" "`data'/downloaded/Pima.te.csv"
checksum "`data'/downloaded/Pima.te.csv"
assert r(filelen) == 10808 & r(checksum) == 100676406
import delimited using "`data'/downloaded/Pima.te.csv", clear
drop rownames
* type is No or Yes; encode makes the numbers 1 (No) and 2 (Yes). R's target, whose probability is modelled, is No: positive(1).
encode type, generate(diabetes)
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) num_chains(4) threads(`threads') nolog
* R's bartMachineCV for classification: the number of trees by the out-of-fold Brier score, with k = 2 as the start (a classification draws k
* with the trees by default since 2.3.0); the fold models have 4 chains
k_fold_cv, k_cvs(2) num_trees_cvs(50 200) loss_function(brier) nolog
local best `r(best_options)'
display "the winner: `best'"
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) `best' seed(1) threads(4) name(pima) nolog
estimates store pima

* ==> 3424 R's print(bart_machine_cv): its summary, with the confusion matrix in the training data (the classes named by their value labels)
estimates restore pima
bart_machine

* ==> 3491 Predicting No only where its probability is above 0.7, with a model of the default settings, as R builds it
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog
estimates store pima07
* R's print() of the model built with prob_rule_class = 0.7: the confusion matrix with that threshold
bart_machine, prob_rule_class(0.7)

* ==> 3521 Out of sample, by 10-fold cross-validation: the confusion matrix, the Brier score and the log loss. R's k_fold_cv builds models of
* the default settings, as the model of the threshold above
estimates restore pima07
k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog
* the counts, the Brier score and the log loss of the out-of-fold probabilities of No, by the engine, as R's k_fold_cv
bart_predict_for_test_data diabetes oofp1, classification positive(1)
matrix list r(counts)

* ==> 3531
display "brier_score = " %9.7f r(brier_score)
display "log_loss = " %9.7f r(log_loss)

* ==> 3552 Probabilities (of No) and classes of the first two women
estimates restore pima
predict pr in 1/2
predict c in 1/2, class
label values c diabetes
list pr c in 1/2

* ==> 3581 The permutation test of age: the statistic is now the share misclassified
cov_importance_test age, nolog
bartmachine_graph cov_importance_test

* ==> 3603 Partial dependence on glucose, on the probit scale of No
pd_plot glu

* ==> 3629 Credible intervals on the probability scale
predict lo hi in 1/2, credible
list lo hi in 1/2

* ==> 3648 Whether the probabilities of No are right
check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog

* ==> 3879 Models built on the fits. Causal effects of a binary treatment (R's data, drawn with set.seed(1))
import delimited using "`data'/causal.csv", clear
bart_machine_causal y z x1 x2, seed(1) num_chains(4) threads(`threads') name(causal) nolog
display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"

* ==> 3912 R's tidy table holds the same estimates, with more digits
matrix list e(estimates), format(%10.7f)

* ==> 3953 What the effects rest on: the balance of the covariates before and after weighting (columns 3 and 4 of r(balance)). The command draws
* the graphs causal_overlap, causal_balance and causal_sensitivity
quietly check_causal_assumptions, seed(1) threads(`threads') name(causal) nolog
matrix BALANCE = r(balance)
matrix BALANCE = BALANCE[1..., 3..4]
matrix list BALANCE, format(%12.9f)

* ==> 3962 The sensitivity of the average effect (ATE) to an unmeasured confounder
matrix S = r(sensitivity)
display "estimate = " %8.6f S[1,1] "   lower = " %8.6f S[1,2]
display "strength_estimate = " %9.7f S[1,6] "   strength_interval = " %8.6f S[1,7]

* ==> 3970 The observed covariates as benchmarks
matrix list r(benchmarks), format(%11.8f)

* ==> 4079 Survival: lung of the R package survival (LGPL), downloaded once from Rdatasets and checked
capture mkdir "`data'/downloaded"
capture confirm file "`data'/downloaded/lung.csv"
if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv" "`data'/downloaded/lung.csv"
checksum "`data'/downloaded/lung.csv"
assert r(filelen) == 7252 & r(checksum) == 741066387
import delimited using "`data'/downloaded/lung.csv", clear
drop rownames inst phkarno patkarno mealcal wtloss
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
generate died = status == 2
bart_machine_survival time died age sex phecog, num_time_points(20) seed(1) num_chains(4) threads(`threads') name(surv) nolog
matrix list e(times)
* a man and a woman of 62 with ph.ecog (phecog: import delimited drops the dot) 1: the first two observations, changed (preserve keeps the data)
preserve
drop if _n > 2
replace age = 62
replace sex = _n
replace phecog = 1
predict s1, survival(1)
predict s2, survival(2)
predict s3, survival(3)
predict s4, survival(4)
predict s5, survival(5)
predict s6, survival(6)
list s1 s2 s3 s4 s5 s6

* ==> 4094 Median survival times (missing where the curve stays above 1/2)
predict median, median
list median

* ==> 4102 The restricted mean survival time over the first year, and its credible interval
predict rmst, rmst rmst_horizon(365)
predict rmst_lo rmst_hi, credible rmst_horizon(365)
list rmst rmst_lo rmst_hi

* ==> 4134 The predictions against what happened. All patients are back in memory first; with the option preserve they stay kept for the restore
* below
restore, preserve
check_survival_predictions, seed(1) threads(`threads') noplot nolog

* ==> 4173 Competing risks (R's data, drawn with set.seed(2)): the grid of 15 times
restore
import delimited using "`data'/competing_risks.csv", clear
bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog
matrix list e(times)

* ==> 4244 Responses with many zeros (R's data, drawn with set.seed(4)): predictions at x1 = 0.1 and 0.9, x2 = 0.5
import delimited using "`data'/hurdle.csv", clear
bart_machine_hurdle y x1 x2, seed(1) num_chains(4) threads(`threads') name(hurdle) nolog
drop if _n > 2
replace x1 = cond(_n == 1, 0.1, 0.9)
replace x2 = 0.5
predict yhat, mean
predict ci_lo ci_hi, credible
predict pi_lo pi_hi, prediction
predict pzero, probzero
predict pmean, positive
list yhat ci_lo ci_hi pi_lo pi_hi pzero pmean

* ==> 4287 Prior weights, constraints and missing values (R's data, drawn with set.seed(5)): a quarter of x2 is missing, and the treatment is in
* a group of its own, so it interacts with no covariate
import delimited using "`data'/wrapper_options.csv", clear
bart_machine_causal y z x1 x2, use_missing_data interaction_constraints(x1 x2 propensity_score, treatment) seed(1) num_chains(4) threads(`threads') name(options) nolog

* ==> 4305 Every unit has the same effect
predict cate, cate
summarize cate
