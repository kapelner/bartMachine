* bartmachine_vignette.do: the vignette of the R package bartMachine (Kapelner and Bleich 2016, Journal of Statistical Software 70(4),
* https://doi.org/10.18637/jss.v070.i04, brought up to date for version 2.3.0), with the same data, settings and seeds, in Stata.
* The text that goes with it is the help file: help bartmachine_vignette.
*
* BETA 0.1.0: this do-file has not yet been run in Stata. It was written by a maintainer without a Stata licence. The outputs in
* help bartmachine_vignette are those of these commands through the Python layer that the ado files call (bartmachine_stata.py), run
* with a stand-in for Stata's module sfi by stata/tests/vignette_run.py; the outputs of Stata's own commands there (import, generate,
* summarize, regress, swilk, ttest, tabulate, ...) were computed by that script in Python, not by Stata. If a line fails, please report
* it, with the message, at https://github.com/kapelner/bartMachine/issues
*
* Needs Stata 16 or later and the Python package: pip install bartmachine (into the Python of -python query-). Run it from the folder
* stata/ of a checkout of the repository, which has the data of R's vignette in ../bindings/vignette/data. The classification part
* downloads the data Pima.te (of the R package MASS, under the GPL) once. The whole file fits about two thousand models; on one
* processor it takes about a quarter of an hour.

version 16
clear all
local data "../bindings/vignette/data"
* threads(): any number gives the same results; chains() is what R's vignette sets (R: one chain per core, on 4 cores)
local threads 4

* ==> 548 The automobile data, without the rows that have missing values (R: na.omit). String variables are factors.
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
ds log_price, not
local predictors `r(varlist)'

* ==> 580 A model with the default settings
bartmachine log_price `predictors', seed(1) chains(4) threads(`threads') nolog
local features_complete `e(features)'
estimates store default

* ==> 599 What R's summary of a model prints: the estimate of sigma^2 by least squares that sets its prior, the average of the
* sigma^2 draws, their split R-hat, the errors in the training data and two tests of the residuals
foreach v of varlist fuel_type aspiration body_style wheel_drive engine_location engine_type fuel_system {
    encode `v', generate(`v'_n)
}
quietly regress log_price symboling normalized_losses num_doors wheel_base length width height curb_weight num_cylinders engine_size bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg i.fuel_type_n i.aspiration_n i.body_style_n i.wheel_drive_n i.engine_location_n i.engine_type_n i.fuel_system_n
display "sigsq est for y beforehand: " %5.3f e(rss) / (e(N) - 1)
estimates restore default
display "avg sigsq estimate after burn-in: " %7.5f e(sigsq_mean)
display "split R-hat for sigsq: " %5.3f e(rhat)
predict yhat
generate e = log_price - yhat
* the errors in the training data, by the engine, as R's summary computes them
bartmachine_errors log_price yhat
display "L1 = " %5.2f r(L1_err) "   L2 = " %5.2f r(L2_err) "   rmse = " %5.2f r(rmse) "   Pseudo-Rsq = " %6.4f r(PseudoRsq)
swilk e
ttest e == 0

* ==> 651 Out-of-sample errors by 10-fold cross-validation. As R's k_fold_cv, the folds come from the seed and, for a regression, the
* models of the folds have one chain.
bartmachine_cv, folds(10) chains(1) generate(oof) nolog
list oof1 in 1/7
* the errors of the out-of-fold predictions, by the engine, as R's k_fold_cv
bartmachine_errors log_price oof1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)

* ==> 690 The out-of-sample RMSE by the number of trees, with the defaults of the Python package (up to 200 trees, 4 replicates)
bartmachine_rmse, nolog
bartmachine_graph rmse

* ==> 737 R's bartMachineCV: the grid of k, the pairs of nu and q, and the numbers of trees; then the winner is fitted
bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) chains(1) nolog
local best `r(best_options)'
display "the winner: `best'"
bartmachine log_price `predictors', `best' seed(1) chains(4) threads(`threads') name(cv) nolog
estimates store cv

* ==> 761 Its out-of-sample errors, by the same 10 folds
bartmachine_cv, folds(10) chains(1) generate(oofcv) nolog
* the errors of the out-of-fold predictions, by the engine, as R's k_fold_cv
bartmachine_errors log_price oofcv1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)

* ==> 776 alpha cross-validated too: the lowest out-of-fold RMSE at alpha 0.5 and at 0.95. (The models of the folds are shared by the
* points that differ only in nu and q, never across values of alpha, so a grid per value of alpha gives the same errors as one grid.)
bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) alphagrid(0.5) chains(1) nolog
display "alpha 0.5:  " %9.7f r(best_loss)
bartmachine_cv, kgrid(2 3 5) nuqgrid(3 0.9 3 0.99 10 0.75) treesgrid(50 200) alphagrid(0.95) chains(1) nolog
display "alpha 0.95: " %9.7f r(best_loss)

* ==> 828 Predictions of the first seven cars
predict yhat_cv in 1/7
list yhat_cv in 1/7

* ==> 851 The QQ plot of the residuals (with the p-value of the Shapiro-Wilk test) and the residuals against the fitted values
bartmachine_graph errors

* ==> 891 R's linearity_test: a model of the residuals of least squares, and the permutation test of all its predictors
quietly regress log_price symboling normalized_losses num_doors wheel_base length width height curb_weight num_cylinders engine_size bore stroke compression_ratio horsepower peak_rpm city_mpg highway_mpg i.fuel_type_n i.aspiration_n i.body_style_n i.wheel_drive_n i.engine_location_n i.engine_type_n i.fuel_system_n
predict ols_res, residuals
bartmachine ols_res `predictors', seed(1) chains(4) threads(`threads') name(linearity) nolog
bartmachine_permtest, nolog
estimates restore cv

* ==> 911 The plots of convergence
bartmachine_graph convergence

* ==> 972 Several chains: the Friedman function, n = 500, p = 10, drawn by R with set.seed(12)
import delimited using "`data'/friedman_chains.csv", clear
bartmachine y x1-x10, chains(4) dispersedstarts seed(1) threads(`threads') name(fr) nolog
estimates store fr
bartmachine_graph convergence

* ==> 1086 Thinning: 20 iterations for every draw kept
bartmachine y x1-x10, chains(4) dispersedstarts thin(20) seed(1) threads(`threads') name(thin) nolog
display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)

* ==> 1136 Credible and prediction intervals for the 100th car of the training data
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
estimates restore cv
predict ci_lo ci_hi in 100, credible
list ci_lo ci_hi in 100

* ==> 1144
predict pi_lo pi_hi in 100, prediction
list pi_lo pi_hi in 100

* ==> 1182 How often they contain their target: 10,000 new observations of the Friedman function (drawn by R with set.seed(13))
import delimited using "`data'/friedman_intervals_test.csv", clear
estimates restore fr
predict ci_lo ci_hi, credible
generate covered = ci_lo <= f & f <= ci_hi
summarize covered

* ==> 1189
predict pi_lo pi_hi, prediction
generate covered_y = pi_lo <= y & y <= pi_hi
summarize covered_y

* ==> 1196 The first 500, against the response and, for the credible intervals, against the true f
bartmachine_graph yvsyhat in 1/500, intervals(prediction) outofsample
preserve
replace y = f
bartmachine_graph yvsyhat in 1/500, intervals(credible) outofsample
restore

* ==> 1283 Inclusion proportions, averaged over 20 models of 20 trees with the settings of the cross-validated model. The commands that
* fit models again need the estimation sample, so the model is fitted again on these data (the same seed gives the same model).
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
bartmachine log_price `predictors', `best' seed(1) chains(4) threads(`threads') name(cv) nolog
bartmachine_importance, replicates(20) trees(20) nolog
bartmachine_graph importance

* ==> 1312 Counting the trees that use a predictor instead of its splits
bartmachine_importance, replicates(5) trees(20) counttrees nolog
matrix list r(importance), format(%5.3f)

* ==> 1415 Permutation tests of covariates, with the settings of the cross-validated model
bartmachine_permtest width, nolog
bartmachine_graph permtest
bartmachine_permtest body_style, nolog
bartmachine_graph permtest
bartmachine_permtest width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog
bartmachine_graph permtest
bartmachine_permtest, nolog
bartmachine_graph permtest

* ==> 1505 Partial dependence at the 5%, 10%, 20%, ..., 90% and 95% quantiles, and the prices at the ends
bartmachine_pd horsepower
matrix PD = r(pd)
display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])
bartmachine_graph pd
bartmachine_pd stroke
bartmachine_graph pd

* ==> 1562 All 201 cars: missing values in the trees, and an indicator of missingness for each column that has missing values
import delimited using "`data'/automobile.csv", clear
bartmachine log_price `predictors', usemissing missingindicators seed(1) chains(4) threads(`threads') name(missing) nolog
display "n = " e(N) ", p = " e(num_features)
display "avg sigsq estimate after burn-in: " %7.5f e(sigsq_mean)
display "split R-hat for sigsq: " %5.3f e(rhat)
predict yhat
generate e = log_price - yhat
* the errors in the training data, by the engine, as R's summary computes them
bartmachine_errors log_price yhat
display "L1 = " %5.2f r(L1_err) "   L2 = " %5.2f r(L2_err) "   rmse = " %5.2f r(rmse) "   Pseudo-Rsq = " %6.4f r(PseudoRsq)
swilk e
ttest e == 0

* ==> 1592 The nine new features
local new_features `e(features)'
local new : list new_features - features_complete
display "`new'"

* ==> 1627 Without the indicators: the credible interval of the 20th car, and with two of its values missing
bartmachine log_price `predictors', usemissing seed(1) chains(4) threads(`threads') name(missing2) nolog
predict lo hi in 20, credible
list lo hi in 20

* ==> 1635
preserve
replace curb_weight = . in 20
replace symboling = . in 20
predict lo_m hi_m in 20, credible
list lo_m hi_m in 20
restore

* ==> 1665 Variable selection: the models of permuted responses have one chain, as R's
bartmachine_select, chains(1) nolog
bartmachine_graph select

* ==> 1811 An informed prior: the Friedman function with 5 useful and 95 useless predictors (drawn by R with set.seed(11))
import delimited using "`data'/friedman_informed_train.csv", clear
local prior : display _dup(5) "10 " _dup(95) "1 "
* both fits fix the weights with nosparse; see the sparse prior, the default since 2.3.0, below
bartmachine y x1-x100, nosparse seed(1) chains(4) threads(`threads') name(uninformed) nolog
estimates store uninformed
bartmachine y x1-x100, covpriorvec(`prior') nosparse seed(1) chains(4) threads(`threads') name(informed) nolog
estimates store informed
bartmachine y x1-x100, sparse seed(1) chains(4) threads(`threads') name(sparse) nolog
estimates store sparse
import delimited using "`data'/friedman_informed_test.csv", clear
estimates restore uninformed
predict yhat_u
bartmachine_errors y yhat_u
display "RMSE, uninformed: " %9.7f r(rmse)

* ==> 1820
estimates restore informed
predict yhat_i
bartmachine_errors y yhat_i
display "RMSE, informed: " %9.7f r(rmse)

* ==> 1838
estimates restore sparse
predict yhat_s
bartmachine_errors y yhat_s
display "RMSE, sparse prior: " %9.7f r(rmse)

* ==> 1897 Interactions: the Friedman function with 10 covariates (drawn by R with set.seed(12)), averaged over 25 models of 20 trees
import delimited using "`data'/friedman_interactions_train.csv", clear
bartmachine y x1-x10, seed(1) chains(4) threads(`threads') name(fr10) nolog
estimates store fr10
bartmachine_interactions, replicates(25) trees(20) nolog
bartmachine_graph interactions, numplot(10)

* ==> 1960 Interaction constraints: only x1 and x2 may interact
bartmachine y x1-x10, interactionconstraints(x1 x2, x3, x4, x5) seed(1) chains(4) threads(`threads') name(constrained) nolog
estimates store constrained
import delimited using "`data'/friedman_interactions_test.csv", clear
estimates restore fr10
predict yhat_d
bartmachine_errors y yhat_d
display "RMSE, default: " %9.7f r(rmse)

* ==> 1971
estimates restore constrained
predict yhat_c
bartmachine_errors y yhat_c
display "RMSE, constrained: " %9.7f r(rmse)

* ==> 1997 Split values from a grid of 100 cuts: three heavy-tailed predictors (drawn by R with set.seed(2))
import delimited using "`data'/heavy_tailed_train.csv", clear
bartmachine y x1 x2 x3, seed(2) chains(4) threads(`threads') name(heavy) nolog
estimates store heavy
bartmachine y x1 x2 x3, numcuts(100) seed(2) chains(4) threads(`threads') name(grid) nolog
estimates store grid
import delimited using "`data'/heavy_tailed_test.csv", clear
estimates restore heavy
predict yhat_h
bartmachine_errors y yhat_h
display "RMSE, default: " %9.5f r(rmse)

* ==> 2013
estimates restore grid
predict yhat_g
bartmachine_errors y yhat_g
display "RMSE, grid of 100 cuts: " %9.5f r(rmse)

* ==> 2285 Averaging several models: R's bartMachineArr(bart_machine, R = 10), the fit and 9 more models of the same data and options (bit for
* bit as R's), and the average of their predictions at the 1,000 test observations, as R's predict_bartMachineArr
import delimited using "`data'/friedman_interactions_train.csv", clear
bartmachine y x1-x10, array(10) seed(1) chains(4) threads(`threads') name(arr) nolog
local arr `e(arr)'
import delimited using "`data'/friedman_interactions_test.csv", clear
predict yhat_arr, average(`arr')
bartmachine_errors y yhat_arr
display "RMSE of the average of the 10 models: " %9.6f r(rmse)

* ==> 2319 Saving a model in the file that every language reads, and using it again: R's bartMachine(X, y, seed = 1) on the Friedman data,
* bart_machine_save() and bart_machine_load() (the file is R's, byte for byte)
import delimited using "`data'/friedman_interactions_train.csv", clear
bartmachine y x1-x10, seed(1) chains(4) threads(`threads') name(demo) nolog
predict yhat_fit in 1/4
local model "bart_demo.bart"
bartmachine_save using "`model'", replace
bartmachine_drop demo
bartmachine_use using "`model'", name(demo)
predict yhat_demo in 1/4
list yhat_demo in 1/4

* ==> 2396 The size of the file in MB (R's file.size() / 1e6), and whether the loaded model predicts as the fitted one did
checksum "`model'"
display "size of the file: " %8.5f r(filelen) / 1e6 " MB"
count if yhat_demo != yhat_fit in 1/4

* ==> 2480 Reproducibility: with seed() and chains(), the number of threads does not matter
bartmachine y x1-x10, chains(4) seed(1) threads(4) name(four) nolog
predict p_four
bartmachine y x1-x10, chains(4) seed(1) threads(1) name(one) nolog
predict p_one
count if p_four != p_one

* ==> 2533 Classification: Pima.te of the R package MASS (GPL), downloaded once from Rdatasets and checked
python:
import hashlib, os, urllib.request
url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
path = os.path.join("..", "bindings", "vignette", "data", "downloaded", "Pima.te.csv")
if not os.path.exists(path):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    urllib.request.urlretrieve(url, path)
with open(path, "rb") as f:
    digest = hashlib.sha256(f.read()).hexdigest()
if digest != expected:
    raise RuntimeError(f"{url} has changed: SHA-256 {digest}, expected {expected}")
end
import delimited using "`data'/downloaded/Pima.te.csv", clear
drop rownames
* type is No or Yes; encode makes the numbers 1 (No) and 2 (Yes). R's target, whose probability is modelled, is No: positive(1).
encode type, generate(diabetes)
bartmachine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) chains(4) threads(`threads') nolog
* R's bartMachineCV for classification: the number of trees by the out-of-fold Brier score, with k = 2 as the start (a classification draws k
* with the trees by default since 2.3.0); the fold models have 4 chains
bartmachine_cv, kgrid(2) treesgrid(50 200) loss(brier) nolog
local best `r(best_options)'
display "the winner: `best'"
bartmachine diabetes npreg glu bp skin bmi ped age, classification positive(1) `best' seed(1) chains(4) threads(`threads') name(pima) nolog
estimates store pima

* ==> 2544 The confusion matrix in the training data
* R's confusion matrix: the counts of the engine, No (whose probability is modelled) first
predict p_in
bartmachine_errors diabetes p_in, classification positive(1)
matrix list r(counts)

* ==> 2609 Predicting No only where its probability is above 0.7, with a model of the default settings, as R builds it
bartmachine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) chains(4) threads(`threads') name(pima07) nolog
estimates store pima07
predict p_in7
bartmachine_errors diabetes p_in7, classification positive(1) probrule(0.7)
matrix list r(counts)

* ==> 2639 Out of sample, by 10-fold cross-validation: the confusion matrix, the Brier score and the log loss. R's k_fold_cv builds models of
* the default settings, as the model of the threshold above
estimates restore pima07
bartmachine_cv, folds(10) loss(brier) generate(oofp) nolog
* the counts, the Brier score and the log loss of the out-of-fold probabilities of No, by the engine, as R's k_fold_cv
bartmachine_errors diabetes oofp1, classification positive(1)
matrix list r(counts)

* ==> 2649
display "brier_score = " %9.7f r(brier_score)
display "log_loss = " %9.7f r(log_loss)

* ==> 2670 Probabilities (of No) and classes of the first two women
estimates restore pima
predict pr in 1/2
predict c in 1/2, class
label values c diabetes
list pr c in 1/2

* ==> 2698 The permutation test of age: the statistic is now the share misclassified
bartmachine_permtest age, nolog
bartmachine_graph permtest

* ==> 2720 Partial dependence on glucose, on the probit scale of No
bartmachine_pd glu
bartmachine_graph pd

* ==> 2746 Credible intervals on the probability scale
predict lo hi in 1/2, credible
list lo hi in 1/2

* ==> 2927 Models built on the fits. Causal effects of a binary treatment (R's data, drawn with set.seed(1))
import delimited using "`data'/causal.csv", clear
bartmachine_causal y z x1 x2, seed(1) chains(4) threads(`threads') name(causal) nolog
display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"

* ==> 2960 R's tidy table holds the same estimates, with more digits
matrix list e(estimates), format(%10.7f)

* ==> 3008 Survival: lung of the R package survival (LGPL), downloaded once from Rdatasets and checked
python:
import hashlib, os, urllib.request
url = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
expected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
path = os.path.join("..", "bindings", "vignette", "data", "downloaded", "lung.csv")
if not os.path.exists(path):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    urllib.request.urlretrieve(url, path)
with open(path, "rb") as f:
    digest = hashlib.sha256(f.read()).hexdigest()
if digest != expected:
    raise RuntimeError(f"{url} has changed: SHA-256 {digest}, expected {expected}")
end
import delimited using "`data'/downloaded/lung.csv", clear
drop rownames inst ph_karno pat_karno meal_cal wt_loss
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
generate died = status == 2
bartmachine_survival time died age sex ph_ecog, timepoints(20) seed(1) chains(4) threads(`threads') name(surv) nolog
matrix list e(times)
* a man and a woman of 62 with ph.ecog 1: the first two observations, changed (preserve keeps the data)
preserve
drop if _n > 2
replace age = 62
replace sex = _n
replace ph_ecog = 1
predict s1, survival(1)
predict s2, survival(2)
predict s3, survival(3)
predict s4, survival(4)
predict s5, survival(5)
predict s6, survival(6)
list s1 s2 s3 s4 s5 s6

* ==> 3023 Median survival times (missing where the curve stays above 1/2)
predict median, median
list median

* ==> 3031 The restricted mean survival time over the first year, and its credible interval
predict rmst, rmst horizon(365)
predict rmst_lo rmst_hi, credible horizon(365)
list rmst rmst_lo rmst_hi

* ==> 3072 Competing risks (R's data, drawn with set.seed(2)): the grid of 15 times
restore
import delimited using "`data'/competing_risks.csv", clear
bartmachine_competing_risks time cause x1 x2, timepoints(15) seed(1) chains(4) threads(`threads') name(risks) nolog
matrix list e(times)

* ==> 3143 Responses with many zeros (R's data, drawn with set.seed(4)): predictions at x1 = 0.1 and 0.9, x2 = 0.5
import delimited using "`data'/hurdle.csv", clear
bartmachine_hurdle y x1 x2, seed(1) chains(4) threads(`threads') name(hurdle) nolog
drop if _n > 2
replace x1 = cond(_n == 1, 0.1, 0.9)
replace x2 = 0.5
predict yhat, mean
predict ci_lo ci_hi, credible
predict pi_lo pi_hi, prediction
predict pzero, probzero
predict pmean, positive
list yhat ci_lo ci_hi pi_lo pi_hi pzero pmean

* ==> 3186 Prior weights, constraints and missing values (R's data, drawn with set.seed(5)): a quarter of x2 is missing, and the treatment is in
* a group of its own, so it interacts with no covariate
import delimited using "`data'/wrapper_options.csv", clear
bartmachine_causal y z x1 x2, usemissing interactionconstraints(x1 x2 propensity_score, treatment) seed(1) chains(4) threads(`threads') name(options) nolog

* ==> 3204 Every unit has the same effect
predict cate, cate
summarize cate
