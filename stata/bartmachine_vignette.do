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

* ==> 586 The automobile data, without the rows that have missing values (R: na.omit). String variables are factors.
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
ds log_price, not
local predictors `r(varlist)'

* ==> 618 A model with the default settings (4 threads, as R's 4 cores: the summary says so; the model does not depend on them)
bart_machine log_price `predictors', seed(1) threads(4) nolog
local features_complete `e(features)'
estimates store default

* ==> 638 R's print(bart_machine): the summary of the model, line for line, from the engine; bart_machine without a varlist shows it again
estimates restore default
bart_machine

* ==> 694 Out-of-sample errors by 10-fold cross-validation. As R's k_fold_cv, the folds come from the seed and, for a regression, the
* models of the folds have one chain.
k_fold_cv, k_folds(10) num_chains(1) generate(oof) nolog
list oof1 in 1/7
* the errors of the out-of-fold predictions, by the engine, as R's k_fold_cv
bart_predict_for_test_data log_price oof1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)

* ==> 733 The out-of-sample RMSE by the number of trees, with the defaults of the Python package (up to 200 trees, 4 replicates)
rmse_by_num_trees, nolog
bartmachine_graph rmse_by_num_trees

* ==> 780 R's bartMachineCV: the grid of k, the pairs of nu and q, and the numbers of trees; then the winner is fitted
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1) nolog
local best `r(best_options)'
display "the winner: `best'"
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
estimates store cv

* ==> 804 Its out-of-sample errors, by the same 10 folds
k_fold_cv, k_folds(10) num_chains(1) generate(oofcv) nolog
* the errors of the out-of-fold predictions, by the engine, as R's k_fold_cv
bart_predict_for_test_data log_price oofcv1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)

* ==> 819 alpha cross-validated too: the lowest out-of-fold RMSE at alpha 0.5 and at 0.95. (The models of the folds are shared by the
* points that differ only in nu and q, never across values of alpha, so a grid per value of alpha gives the same errors as one grid.)
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.5) num_chains(1) nolog
display "alpha 0.5:  " %9.7f r(best_loss)
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.95) num_chains(1) nolog
display "alpha 0.95: " %9.7f r(best_loss)

* ==> 890 Predictions of the first seven cars
predict yhat_cv in 1/7
list yhat_cv in 1/7

* ==> 921 R's check_assumption_error_normality
check_assumption error_normality, name(normality)

* ==> 981 R's check_assumption_homoskedasticity
check_assumption homoskedasticity, seed(1) name(variance) threads(`threads') nolog

* ==> 1119 R's check_assumption_independence: the body styles as groups
check_assumption independence, groups(body_style) seed(1) threads(`threads') nolog

* ==> 1133 Scores of the students of 30 schools, drawn by R with set.seed(7)
preserve
import delimited using "`data'/independence_groups.csv", clear
bart_machine score hours prior, seed(7) num_chains(1) threads(`threads') name(students) nolog
check_assumption independence, groups(school) seed(7) threads(`threads') nolog

* ==> 1155 A random intercept for each school, on held-out students
generate held_out = mod(_n, 5) == 0
bart_machine score hours prior if held_out == 0, seed(7) num_chains(1) threads(`threads') name(plain_s) nolog
predict plain_mean if held_out == 1
bart_machine score hours prior school if held_out == 0, random_intercepts(school) seed(7) num_chains(1) threads(`threads') name(intercept_s) nolog
predict intercept_mean if held_out == 1
bart_predict_for_test_data score plain_mean if held_out == 1
display "out-of-sample RMSE, plain:             " %5.3f r(rmse)
bart_predict_for_test_data score intercept_mean if held_out == 1
display "out-of-sample RMSE, random intercepts: " %5.3f r(rmse)

* ==> 1176 Daily readings whose noise is autocorrelated, drawn by R with set.seed(8)
import delimited using "`data'/independence_order.csv", clear
generate day = _n
bart_machine ozone temperature wind, seed(8) num_chains(1) threads(`threads') name(days) nolog
check_assumption independence, order(day) seed(8) threads(`threads') nolog

* ==> 1191 Plots of land that share a surface; then the automobile data and their model again
import delimited using "`data'/independence_coordinates.csv", clear
bart_machine yield rain slope, seed(8) num_chains(1) threads(`threads') name(land) nolog
check_assumption independence, coordinates(east north) seed(8) threads(`threads') nolog
restore
estimates restore cv

* ==> 2274 R's linearity_test(X, y, seed = 1): a model of the default settings of the residuals of least squares, against sign-flip null draws
estimates restore default
linearity_test, threads(`threads') nolog
estimates restore cv

* ==> 1260 The plots of convergence
plot_convergence_diagnostics

* ==> 1321 Several chains: the Friedman function, n = 500, p = 10, drawn by R with set.seed(12)
import delimited using "`data'/friedman_chains.csv", clear
bart_machine y x1-x10, num_chains(4) dispersed_starts seed(1) threads(`threads') name(fr) nolog
estimates store fr
plot_convergence_diagnostics

* ==> 1471 Thinning: 20 iterations for every draw kept
bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog
display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)

* ==> 1413 The burn-in by cross-validation with the same folds: a smooth response and one with jumps, drawn by R with set.seed(1)
import delimited using "`data'/burn_in.csv", clear
generate fold = mod(_n - 1, 5) + 1
matrix BURN = J(2, 3, .)
matrix rownames BURN = smooth jumps
matrix colnames BURN = b250 b1000 b4000
foreach i in 1 2 {
    local y : word `i' of smooth jumps
    quietly bart_machine `y' x1-x10, num_chains(4) seed(1) threads(`threads') name(burn) nolog
    foreach j in 1 2 3 {
        local b : word `j' of 250 1000 4000
        quietly k_fold_cv, folds_vec(fold) num_burn_in(`b') num_chains(4) nolog
        matrix BURN[`i', `j'] = r(best_loss)
    }
}
matrix list BURN, format(%5.3f)

* ==> background_start Building in the background: with nowait the command returns at once
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
local long num_samples(4000) thin(100) num_chains(4) seed(1)
bart_machine log_price `predictors', `long' threads(`threads') name(natural) nolog nowait

* ==> background_progress How far it is, every two seconds (sleep counts milliseconds)
local done 0
while !`done' {
    sleep 2000
    quietly bart_machine_progress, name(natural)
    local done = r(done)
}

* ==> background_wait The finished model becomes the active one
quietly bart_machine_wait, name(natural)
estimates store natural

* ==> 1588 The R-hat of f(x) and the sampling error of the finished model
quietly bart_machine_progress, name(natural)
matrix C = r(convergence)
display "R-hat of f(x): " %10.6f C[1,1] "   sampling error: " %13.11f r(sampling_error)

* ==> background_watch The draws of a build, plotted until it has ended
quietly bart_machine log_price `predictors', num_samples(4000) num_chains(4) seed(1) threads(`threads') name(watched) nolog nowait
quietly bart_machine_watch, name(watched)

* ==> background_stop The same model, stopped by hand
quietly bart_machine log_price `predictors', `long' threads(`threads') name(manual) nolog nowait
sleep 2000
quietly bart_machine_stop, name(manual)
quietly bart_machine_wait, name(manual)
assert e(num_samples) > 0 & e(num_samples) < 4000
estimates store manual

* ==> 1657 The model that ended by itself
estimates restore natural
predict yhat_natural
bart_predict_for_test_data log_price yhat_natural
display "draws " e(num_samples) "   R-hat " %4.2f e(rhat) "   ESS bulk " %7.2f e(ess_bulk) "   RMSE " %5.3f r(rmse)

* ==> 1681 The stopped model is that of a run with so many draws: no observation with another prediction
estimates restore manual
predict yhat_manual
local shorter num_samples(`e(num_samples)') thin(100) num_chains(`e(num_chains)') seed(1)
quietly bart_machine log_price `predictors', `shorter' threads(`threads') name(again) nolog
predict yhat_again
count if yhat_again != yhat_manual

* ==> 1725 Credible and prediction intervals for the 100th car of the training data
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
estimates restore cv
predict ci_lo ci_hi in 100, credible
list ci_lo ci_hi in 100

* ==> 1733
predict pi_lo pi_hi in 100, prediction
list pi_lo pi_hi in 100

* ==> 1771 How often they contain their target: 10,000 new observations of the Friedman function (drawn by R with set.seed(13))
import delimited using "`data'/friedman_intervals_test.csv", clear
estimates restore fr
predict ci_lo ci_hi, credible
generate covered = ci_lo <= f & f <= ci_hi
summarize covered

* ==> 1778
predict pi_lo pi_hi, prediction
generate covered_y = pi_lo <= y & y <= pi_hi
summarize covered_y

* ==> 1785 The first 500, against the response and, for the credible intervals, against the true f
plot_y_vs_yhat in 1/500, intervals(prediction) outofsample
preserve
replace y = f
plot_y_vs_yhat in 1/500, intervals(credible) outofsample
restore

* ==> 1874 Checks of the predictions. The PIT of the automobile data under the cross-validated model, which is fitted again, as other data were
* in memory since and a check needs the estimation sample (the same seed gives the same model)
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
quietly bart_machine log_price `predictors', `best' seed(1) threads(4) name(cv) nolog
estimates store cv
check_calibration, seed(1) threads(`threads') noplot nolog

* ==> 1895 Counts that vary more than a Poisson distribution allows, drawn by R with set.seed(1)
preserve
import delimited using "`data'/counts.csv", clear
quietly bart_machine_count y x1 x2, family(negative_binomial) seed(1) threads(4) name(nb) nolog
estimates store nb
quietly check_calibration, seed(1) threads(`threads') name(calibration_nb) nolog
quietly bart_machine_count y x1 x2, seed(1) threads(4) name(poisson) nolog
check_calibration, seed(1) threads(`threads') name(calibration_poisson) nolog

* ==> 1953 Responses simulated from the Poisson model against the observed ones
check_posterior_predictive, seed(1) threads(`threads') noplot nolog

* ==> 1973 The log predictive density of the Poisson model, then that of the negative binomial one
log_predictive_density, seed(1) threads(`threads') nolog
estimates restore nb
log_predictive_density, seed(1) threads(`threads') nolog

* ==> 1995 A model that is given one of three predictors (R's data, drawn with set.seed(1)): where it errs in one direction
import delimited using "`data'/error_regions.csv", clear
quietly bart_machine y x1, seed(1) threads(4) name(without_x2_x3) nolog
check_systematic_error_regions, search_in(x1 x2 x3) seed(1) threads(`threads') noplot nolog

* ==> 2026 The automobile data and their model again, and three new cars below them: the first three with other horsepower and width
restore
estimates restore cv
set obs 163
foreach v of varlist `predictors' {
    replace `v' = `v'[_n - 160] in 161/163
}
replace horsepower = cond(_n == 161, 100, cond(_n == 162, 200, 600)) in 161/163
replace width = cond(_n == 163, 90, 66) in 161/163
check_extrapolation in 161/163, threads(`threads') noplot nolog

* ==> 2059 Inclusion proportions, averaged over 20 models of 20 trees with the settings of the cross-validated model. The commands that
* fit models again need the estimation sample, so the model is fitted again on these data (the same seed gives the same model).
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
investigate_var_importance, num_replicates(20) num_trees(20) nolog
bartmachine_graph investigate_var_importance

* ==> 2088 Counting the trees that use a predictor instead of its splits
investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog
matrix list r(importance), format(%5.3f)

* ==> 2198 Permutation tests of covariates, with the settings of the cross-validated model
cov_importance_test width, nolog
bartmachine_graph cov_importance_test
cov_importance_test body_style, nolog
bartmachine_graph cov_importance_test
cov_importance_test width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog
bartmachine_graph cov_importance_test
cov_importance_test, nolog
bartmachine_graph cov_importance_test

* ==> 2331 Partial dependence at the 5%, 10%, 20%, ..., 90% and 95% quantiles, and the prices at the ends
pd_plot horsepower
matrix PD = r(pd)
display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])
pd_plot stroke

* ==> 2383 The trees of a small model, a picture per posterior sample (BART_sample_00001.png, ...), of which the first is kept
quietly bart_machine log_price `predictors', num_trees(3) num_samples(4) num_chains(1) seed(10) nolog print_tree_illustrations
local pictures : dir "." files "BART_sample_*.png"
local pictures : list sort pictures
display `"`pictures'"'
copy BART_sample_00001.png tree_illustrations.png, replace
foreach picture of local pictures {
    erase "`picture'"
}

* ==> 2454 All 201 cars: missing values in the trees, and an indicator of missingness for each column that has missing values
import delimited using "`data'/automobile.csv", clear
* the output of the fit ends with R's print() of the model
bart_machine log_price `predictors', use_missing_data missing_indicators seed(1) threads(4) name(missing) nolog

* ==> 2488 The nine new features
local new_features `e(features)'
local new : list new_features - features_complete
display "`new'"

* ==> 2521 Without the indicators: the credible interval of the 20th car, and with two of its values missing
bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog
predict lo hi in 20, credible
list lo hi in 20

* ==> 2529
preserve
replace curb_weight = . in 20
replace symboling = . in 20
predict lo_m hi_m in 20, credible
list lo_m hi_m in 20
restore

* ==> 2559 Variable selection: the models of permuted responses have one chain, as R's
var_selection_by_permute, num_chains(1) nolog
bartmachine_graph var_selection_by_permute

* ==> 2622 The best of the three rules, by cross-validation
var_selection_by_permute_cv, nolog

* ==> 2715 An informed prior: the Friedman function with 5 useful and 95 useless predictors (drawn by R with set.seed(11))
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

* ==> 2724
estimates restore informed
predict yhat_i
bart_predict_for_test_data y yhat_i
display "RMSE, informed: " %9.7f r(rmse)

* ==> 2742
estimates restore sparse
predict yhat_s
bart_predict_for_test_data y yhat_s
display "RMSE, sparse prior: " %9.7f r(rmse)

* ==> 2749 The weights of the sparse prior: the posterior means of the split probabilities, the second column of the matrix
quietly get_var_props_over_chain, splitprobs
matrix W = r(importance)
svmat double W, names(w)
generate feature = "x" + string(_n) if _n <= 100
gsort -w2
list feature w2 in 1/7

* ==> 2801 Interactions: the Friedman function with 10 covariates (drawn by R with set.seed(12)), averaged over 25 models of 20 trees
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(fr10) nolog
estimates store fr10
interaction_investigator, num_replicates(25) num_trees(20) nolog
bartmachine_graph interaction_investigator, num_var_plot(10)

* ==> 2864 Interaction constraints: only x1 and x2 may interact
bart_machine y x1-x10, interaction_constraints(x1 x2, x3, x4, x5) seed(1) num_chains(4) threads(`threads') name(constrained) nolog
estimates store constrained
import delimited using "`data'/friedman_interactions_test.csv", clear
estimates restore fr10
predict yhat_d
bart_predict_for_test_data y yhat_d
display "RMSE, default: " %9.7f r(rmse)

* ==> 2875
estimates restore constrained
predict yhat_c
bart_predict_for_test_data y yhat_c
display "RMSE, constrained: " %9.7f r(rmse)

* ==> 2901 Split values from a grid of 100 cuts: three heavy-tailed predictors (drawn by R with set.seed(2))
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

* ==> 2917
estimates restore grid
predict yhat_g
bart_predict_for_test_data y yhat_g
display "RMSE, grid of 100 cuts: " %9.5f r(rmse)

* ==> 2954 Extensions. A linear part and random intercepts: R's quantile() of the 1,000 draws of the slope, whose numbers lie between two draws
import delimited using "`data'/random_intercepts.csv", clear
quietly bart_machine y x1 x2 g, linear_covariates(x1) random_intercepts(g) seed(1) num_chains(1) threads(`threads') name(mixed) nolog
get_linear_part using linear_part, replace
import delimited using linear_part.csv, clear
sort beta_x1
display "0.025 quantile: " %8.6f beta_x1[25] + 0.975 * (beta_x1[26] - beta_x1[25])
display "median:         " %8.6f (beta_x1[500] + beta_x1[501]) / 2
display "0.975 quantile: " %8.6f beta_x1[975] + 0.025 * (beta_x1[976] - beta_x1[975])

* ==> 2971 The correlation of the true intercepts with the means of the draws
foreach g in a b c d e f g h {
    summarize intercept_`g', meanonly
    local mean_`g' = r(mean)
}
import delimited using "`data'/random_intercepts_groups.csv", clear
generate estimate = .
foreach g in a b c d e f g h {
    replace estimate = `mean_`g'' if g == "`g'"
}
quietly correlate intercept estimate
display "correlation: " %5.3f r(rho)

* ==> 2994 Censored responses
import delimited using "`data'/censored.csv", clear
quietly bart_machine y x1 x2, censored(censored) seed(2) num_chains(1) threads(`threads') name(aft) nolog
estimates store aft
quietly bart_machine y x1 x2, seed(2) num_chains(1) threads(`threads') name(naive) nolog
estimates store naive
clear
set obs 3
generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
generate x2 = 0.5
predict naive
estimates restore aft
predict aft
list x1 aft naive

* ==> 3026 The survival curves at the times 5, 10, 20 and 40
quietly bart_machine_aft_survival in 1/3, times(5 10 20 40) generate(c)
list c_s1 c_s2 c_s3 c_s4

* ==> 3036 The median survival times
list c_median_estimate c_median_lower c_median_upper

* ==> 3066 Heteroskedastic BART: the standard deviation of the noise at three new observations
import delimited using "`data'/heteroskedastic.csv", clear
quietly bart_machine y x1 x2, heteroskedastic seed(4) num_chains(1) threads(`threads') name(noisy) nolog
clear
set obs 3
generate x1 = 0.5
generate x2 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
predict sd_hat, sd
list x2 sd_hat

* ==> 3079 Their prediction intervals
predict pi_lower pi_upper, prediction
list x2 pi_lower pi_upper

* ==> 3100 Noise that grows with x1: a model with one variance and a heteroskedastic one
import delimited using "`data'/growing_noise_train.csv", clear
quietly bart_machine y x1 x2 x3, heteroskedastic seed(6) num_chains(1) threads(`threads') name(het) nolog
estimates store het
quietly bart_machine y x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain) nolog
estimates store plain

* ==> heteroskedastic_plot The residuals of the model with one variance
quietly check_assumption homoskedasticity, tests(white) name(heteroskedastic_residuals) threads(`threads') nolog

* ==> 3141 The error of the mean in 2,000 new observations
preserve
import delimited using "`data'/growing_noise_test.csv", clear
generate f = 5 * x1 + 3 * x2
foreach model in plain het {
    estimates restore `model'
    predict yhat_`model'
    predict lower_`model' upper_`model', prediction
    quietly bart_predict_for_test_data f yhat_`model'
    display "`model': error of the mean " %5.3f r(rmse)
}

* ==> 3156 The coverage of the prediction intervals by thirds of the noise, as R's cut() at its quantiles makes them
generate s = 0.05 + 2.5 * x1^2
sort s
generate third = cond(_n <= 667, 1, cond(_n <= 1333, 2, 3))
foreach model in plain het {
    generate inside_`model' = lower_`model' <= y & y <= upper_`model'
    foreach t in 1 2 3 {
        quietly summarize inside_`model' if third == `t'
        display "`model', third `t' of the noise: " %5.3f r(mean)
    }
}

* ==> 3179 The three tests of constant variance
restore
estimates restore plain
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog

* ==> 3193 and on data whose noise is constant
quietly bart_machine y_flat x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain_flat) nolog
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog

* ==> log_response A model of log(y), which predicts y
quietly bart_machine y_mult x1 x2 x3, response_transform(log) seed(8) num_chains(1) threads(`threads') name(of_log) nolog
import delimited using "`data'/growing_noise_test.csv", clear
predict yhat
predict pi_lower pi_upper, prediction

* ==> 3271 Quantiles: the 0.05 and the 0.95 quantile, and the true ones
import delimited using "`data'/skewed_train.csv", clear
quietly bart_machine y_skew x1 x2, quantile(0.05) seed(11) num_chains(1) threads(`threads') name(q05) nolog
estimates store q05
quietly bart_machine y_skew x1 x2, quantile(0.95) seed(11) num_chains(1) threads(`threads') name(q95) nolog
estimates store q95
clear
set obs 3
generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
generate x2 = 0.5
predict q95
generate true_q95 = 4 * x1 - (0.5 + x1) * ln(0.05)
estimates restore q05
predict q05
generate true_q05 = 4 * x1 - (0.5 + x1) * ln(0.95)
list q05 true_q05 q95 true_q95

* ==> 3295 The shares of new responses beyond them
import delimited using "`data'/skewed_test.csv", clear
predict q05
estimates restore q95
predict q95
generate below = y_skew < q05
generate above = y_skew > q95
summarize below above

* ==> 3321 Errors of any shape: the density of the errors
import delimited using "`data'/skewed_train.csv", clear
quietly bart_machine y_exp x1 x2, nonparametric_errors seed(12) num_chains(1) threads(`threads') name(any_shape) nolog
estimates store any_shape
quietly bart_machine y_exp x1 x2, seed(12) num_chains(1) threads(`threads') name(normal) nolog
estimates store normal
estimates restore any_shape
get_error_density using errors, grid(-1.5 -0.75 0 1 3) replace
import delimited using errors.csv, clear
generate truth = cond(grid >= -1, exp(-(grid + 1)), 0)
list grid truth density ci_lower_bd ci_upper_bd

* ==> 3339 The shares of new responses below and above the prediction intervals
import delimited using "`data'/skewed_test.csv", clear
foreach model in any_shape normal {
    estimates restore `model'
    predict lower_`model' upper_`model', prediction
    generate below_`model' = y_exp < lower_`model'
    generate above_`model' = y_exp > upper_`model'
}
summarize below_any_shape above_any_shape below_normal above_normal

* ==> 3368 Counts, with an exposure
import delimited using "`data'/visits.csv", clear
bart_machine_count visits x1 x2, family(negative_binomial) exposure(hours) seed(13) num_chains(1) threads(`threads') name(visits) nolog
clear
set obs 3
generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
generate x2 = 0.5
generate hours = cond(_n == 3, 4, 1)
generate truth = hours * exp(1 + x1)
predict y_hat, exposure(hours)
predict ci_lower ci_upper, credible exposure(hours)
predict pi_lower pi_upper, prediction exposure(hours)
predict prob_zero, probzero exposure(hours)
list truth y_hat ci_lower ci_upper pi_lower pi_upper prob_zero

* ==> 3384 The dispersion kappa, with R's quantile()
bartmachine_draws using kappa, dispersion replace
import delimited using kappa.csv, clear
sort dispersion
display "0.025 quantile: " %4.2f dispersion[25] + 0.975 * (dispersion[26] - dispersion[25])
display "median:         " %4.2f (dispersion[500] + dispersion[501]) / 2
display "0.975 quantile: " %4.2f dispersion[975] + 0.025 * (dispersion[976] - dispersion[975])

* ==> 3411 Averaging several models: R's bartMachineArr(bart_machine, R = 10), the fit and 9 more models of the same data and options (bit for
* bit as R's), and the average of their predictions at the 1,000 test observations, as R's predict_bartMachineArr
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(arr) nolog
bart_machine_arr 10, nolog
local arr `r(arr)'
import delimited using "`data'/friedman_interactions_test.csv", clear
predict yhat_arr, average(`arr')
bart_predict_for_test_data y yhat_arr
display "RMSE of the average of the 10 models: " %9.6f r(rmse)

* ==> 3449 Saving a model in the file that every language reads, and using it again: R's bartMachine(X, y, seed = 1) on the Friedman data,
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

* ==> 3526 The size of the file in MB (R's file.size() / 1e6), and whether the loaded model predicts as the fitted one did
checksum "`model'"
display "size of the file: " %8.5f r(filelen) / 1e6 " MB"
count if yhat_demo != yhat_fit in 1/4

* ==> 3610 Reproducibility: with seed() and num_chains(), the number of threads does not matter
bart_machine y x1-x10, num_chains(4) seed(1) threads(4) name(four) nolog
predict p_four
bart_machine y x1-x10, num_chains(4) seed(1) threads(1) name(one) nolog
predict p_one
count if p_four != p_one

* ==> 3662 Classification: Pima.te of the R package MASS (GPL), downloaded once from Rdatasets and checked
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

* ==> 3673 R's print(bart_machine_cv): its summary, with the confusion matrix in the training data (the classes named by their value labels)
estimates restore pima
bart_machine

* ==> 3742 Predicting No only where its probability is above 0.7, with a model of the default settings, as R builds it
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog
estimates store pima07
* R's print() of the model built with prob_rule_class = 0.7: the confusion matrix with that threshold
bart_machine, prob_rule_class(0.7)

* ==> 3774 Out of sample, by 10-fold cross-validation: the confusion matrix, the Brier score and the log loss. R's k_fold_cv builds models of
* the default settings, as the model of the threshold above
estimates restore pima07
k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog
* the counts, the Brier score and the log loss of the out-of-fold probabilities of No, by the engine, as R's k_fold_cv
bart_predict_for_test_data diabetes oofp1, classification positive(1)
matrix list r(counts)

* ==> 3784
display "brier_score = " %9.7f r(brier_score)
display "log_loss = " %9.7f r(log_loss)

* ==> 3805 Probabilities (of No) and classes of the first two women
estimates restore pima
predict pr in 1/2
predict c in 1/2, class
label values c diabetes
list pr c in 1/2

* ==> 3834 The permutation test of age: the statistic is now the share misclassified
cov_importance_test age, nolog
bartmachine_graph cov_importance_test

* ==> 3856 Partial dependence on glucose, on the probit scale of No
pd_plot glu

* ==> 3882 Credible intervals on the probability scale
predict lo hi in 1/2, credible
list lo hi in 1/2

* ==> 3901 Whether the probabilities of No are right
check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog

* ==> 3950 More than two classes: iris, split as R splits it
import delimited using "`data'/iris_test.csv", clear
encode species, generate(class)
quietly save iris_test, replace
import delimited using "`data'/iris_train.csv", clear
encode species, generate(class)
local measures sepallength sepalwidth petallength petalwidth
quietly bart_machine class `measures', classification multiclass_method(sequential) seed(1) num_chains(1) threads(`threads') name(sequential) nolog
preserve
use iris_test, clear
predict setosa versicolor virginica, pr
list setosa versicolor virginica if _n == 1 | _n == 20 | _n == 40

* ==> 3964 The errors in the test data
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore

* ==> 3999 Multinomial logistic regression with log-linear trees
quietly bart_machine class `measures', classification multiclass_method(logit) seed(1) num_chains(1) threads(`threads') name(logit) nolog
preserve
use iris_test, clear
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore

* ==> 4030 Cross-validation
quietly bart_machine_cv class `measures', classification num_trees_cvs(20 50) k_cvs(1 2) k_folds(3) seed(1) num_chains(1) threads(`threads') name(cv_iris) nolog
matrix S = e(cv_stats)
matrix list S, format(%6.3f)

* ==> 4043 Partial dependence of the three probabilities, at the 0.1, 0.5 and 0.9 quantile
quietly bart_machine class `measures', classification seed(1) num_chains(1) threads(`threads') name(iris) nolog
pd_plot petallength, values(1.4 4.4 5.81) noplot

* ==> 4056 The test of the petal width
cov_importance_test petalwidth, num_permutations(20) nolog
display "p = " %10.8f r(p)

* ==> 4095 An ordinal response
import delimited using "`data'/ordinal.csv", clear
generate grade = cond(y == "poor", 1, cond(y == "fair", 2, cond(y == "good", 3, 4)))
quietly bart_machine grade x1 x2, ordinal seed(3) num_chains(1) threads(`threads') name(ordinal) nolog
clear
set obs 2
generate x1 = cond(_n == 1, 0.1, 0.9)
generate x2 = 0.5
predict poor fair good excellent, pr
list poor fair good excellent

* ==> 4110 The means of the draws of its cutpoints
get_cutpoints using cutpoints, replace
import delimited using cutpoints.csv, clear
summarize cutpoint1 cutpoint2 cutpoint3

* ==> 4155 Models built on the fits. Causal effects of a binary treatment (R's data, drawn with set.seed(1))
import delimited using "`data'/causal.csv", clear
bart_machine_causal y z x1 x2, seed(1) num_chains(4) threads(`threads') name(causal) nolog
display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"

* ==> 4188 R's tidy table holds the same estimates, with more digits
matrix list e(estimates), format(%10.7f)

* ==> 4234 What the effects rest on: the balance of the covariates before and after weighting (columns 3 and 4 of r(balance)). The command draws
* the graphs causal_overlap, causal_balance and causal_sensitivity
quietly check_causal_assumptions, seed(1) threads(`threads') name(causal) nolog
matrix BALANCE = r(balance)
matrix BALANCE = BALANCE[1..., 3..4]
matrix list BALANCE, format(%12.9f)

* ==> 4243 The sensitivity of the average effect (ATE) to an unmeasured confounder
matrix S = r(sensitivity)
display "estimate = " %8.6f S[1,1] "   lower = " %8.6f S[1,2]
display "strength_estimate = " %9.7f S[1,6] "   strength_interval = " %8.6f S[1,7]

* ==> 4251 The observed covariates as benchmarks
matrix list r(benchmarks), format(%11.8f)

* ==> 4287 A Bayesian causal forest of the causal data
import delimited using "`data'/causal.csv", clear
bart_machine_bcf y z x1 x2, seed(1) num_chains(4) threads(`threads') name(bcf) nolog

* ==> 4319 and of data whose propensity scores are known
import delimited using "`data'/bcf.csv", clear
quietly bart_machine_bcf y z x1 x2, propensity(propensity) seed(5) num_chains(1) threads(`threads') name(forest) nolog
preserve
bartmachine_draws using effects, effects replace
import delimited using effects.csv, clear
sort ate
display "0.025 quantile: " %4.2f ate[25] + 0.975 * (ate[26] - ate[25])
display "median:         " %4.2f (ate[500] + ate[501]) / 2
display "0.975 quantile: " %4.2f ate[975] + 0.025 * (ate[976] - ate[975])

* ==> 4334 The effects at two new observations
restore
drop if _n > 2
replace x1 = 0.5
replace x2 = cond(_n == 1, 0.1, 0.9)
replace propensity = 0.5
predict effect, cate propensity(propensity)
list x1 x2 effect

* ==> 4360 Survival: lung of the R package survival (LGPL), downloaded once from Rdatasets and checked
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
bart_machine_survival time died age sex phecog, num_time_points(20) seed(1) threads(4) name(surv) nolog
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

* ==> 4375 Median survival times and their intervals (missing where the curve stays above 1/2), and what the next block lists
bartmachine_curves, generate(c) rmst_horizon(365)
list c_median_estimate c_median_lower c_median_upper

* ==> 4383 The restricted mean survival time over the first year, with its standard deviation and credible interval
list c_rmst_mean c_rmst_sd c_rmst_lower c_rmst_upper

* ==> 4402 The hazard ratio of women (sex 2) to men: all patients, back in memory, once as men and once as women. With the option preserve they stay
* kept for the restores below
restore, preserve
expand 2, generate(woman)
replace sex = 1 + woman
bart_machine_hazard_ratio if !missing(woman), over(woman)

* ==> 4415 The predictions against what happened
restore, preserve
check_survival_predictions, seed(1) threads(`threads') noplot nolog

* ==> 4454 Competing risks (R's data, drawn with set.seed(2)): the grid of 15 times, and the cumulative incidences of both causes for two subjects
restore
import delimited using "`data'/competing_risks.csv", clear
bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog
matrix list e(times)
drop if _n > 2
replace x1 = cond(_n == 1, 0.9, 0.1)
replace x2 = cond(_n == 1, 0.1, 0.9)
bartmachine_curves, generate(r)
list r_i1_5 r_i1_10 r_i1_15
list r_i2_5 r_i2_10 r_i2_15

* ==> 4491 Recurrent events (R's data, drawn with set.seed(3)): an observation for each event and one for the end of each follow-up
import delimited using "`data'/recurrent.csv", clear
generate subject = _n
generate time = end_time
generate event = 0
tempfile ends
save "`ends'"
import delimited using "`data'/recurrent_events.csv", clear
generate event = 1
append using "`ends'"
bysort subject (event): replace x = x[1]
bysort subject (event): generate observed = _N - 1
bart_machine_recurrent time event x, id(subject) seed(1) num_chains(4) threads(`threads') name(recurrent) nolog
predict expected
predict lower upper, credible
drop if event == 1
list x end_time observed expected lower upper in 1/3

* ==> 4525 Responses with many zeros (R's data, drawn with set.seed(4)): predictions at x1 = 0.1 and 0.9, x2 = 0.5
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

* ==> 4568 Prior weights, constraints and missing values (R's data, drawn with set.seed(5)): a quarter of x2 is missing, and the treatment is in
* a group of its own, so it interacts with no covariate
import delimited using "`data'/wrapper_options.csv", clear
bart_machine_causal y z x1 x2, use_missing_data interaction_constraints(x1 x2 propensity_score, treatment) seed(1) num_chains(4) threads(`threads') name(options) nolog

* ==> 4586 Every unit has the same effect
predict cate, cate
summarize cate

* ==> 5342 The model file, from any language, and the first four rows of its data, written with 15 significant digits as R's write.csv does
import delimited using "`data'/friedman_interactions_train.csv", clear
drop if _n > 4
format x1-x10 %21.15g
export delimited x1-x10 using "x_new.csv", datafmt replace
bart_machine_load using "`model'", name(shared)
import delimited using "x_new.csv", clear
predict yhat
list yhat
