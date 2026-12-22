* bartmachine_example.do: every command of bartMachine for Stata, on the automobile data that come with Stata.
*
* BETA: this do-file runs in StataNow 19.5 MP on Linux (stata/tests/run_in_stata.py); not yet tried in Stata 14 to 18,
* on Windows or on macOS. If a line fails, please report it, with the message, at
* https://github.com/kapelner/bartMachine/issues
*
* Needs Stata 14.1 or later.
* The whole file fits a few hundred small models; it should take a few minutes.

version 14
clear all
sysuse auto

* ---- A regression. seed() and chains() together make the fit reproducible on every machine.
bartmachine price mpg weight length turn i.foreign, seed(1) chains(4)

* The model again, and what it stored
bartmachine
ereturn list
matrix list e(inclusion)

* Predictions: posterior mean, 90% credible interval of the regression function, 95% prediction interval
predict yhat
predict lo hi, credible level(90)
predict plo phi, prediction
* Every posterior draw of the regression function, in draw1, draw2, ...
predict draw, draws
summarize yhat lo hi plo phi draw1 draw2
* The errors in the training data (L1, L2, RMSE, pseudo R-squared), as R's summary computes them
bartmachine_errors price yhat
drop draw*

* Has the sampler converged? e(rhat) should be near 1; the graph shows sigma^2 and the trees by iteration.
display e(rhat) "  " e(ess_bulk) "  " e(ess_tail)
bartmachine_graph convergence
* Are the errors normal, with the same variance everywhere?
bartmachine_check normality
* Fitted against actual values, with intervals
bartmachine_graph yvsyhat, intervals(prediction) name(fit)
* The posterior of sigma^2
bartmachine_graph sigsq
bartmachine_draws using bm_sigsq, sigsq replace
bartmachine_draws using bm_splits, splits replace
bartmachine_draws using bm_trees, splits counttrees replace
bartmachine_draws using bm_concentrations, concentrations replace

* ---- Which predictors matter
bartmachine_importance, counttrees splitprobs
bartmachine_importance, replicates(5) trees(20)
bartmachine_graph importance
bartmachine_interactions
bartmachine_interactions, replicates(5) trees(20)
bartmachine_graph interactions, numplot(10)

* Partial dependence of the price on the weight
bartmachine_pd weight
bartmachine_graph pd
bartmachine_pd weight, values(2000(500)4500) level(90)

* A permutation test of weight and length together, and of all predictors
bartmachine_permtest weight length, permutations(50)
display r(p)
bartmachine_graph permtest
bartmachine_permtest, permutations(50)

* Is the price linear in the predictors? (R's linearity_test(), stopped early once it cannot reject)
bartmachine_linearity, permutations(99) stopalpha(0.05)
display r(p)

* R's convergence diagnostics, the nodes of the trees of the first posterior sample and the projection weights at 3 cars
bartmachine_convergence
bartmachine_nodes, sample(1)
display r(num_nodes)
bartmachine_weights in 1/3
bartmachine_weights in 1/3, regressionkludge
* The leaves of these cars in the trees of the first posterior sample, and the training cars in the same leaf of its first tree
bartmachine_leaves in 1/3, same tree(1)
matrix list r(leaves)

* Variable selection by permutation (Bleich et al. 2014)
bartmachine_select, replicates(5) permutations(40)
display "`r(local)'"
bartmachine_graph select
* Which of its three rules predicts best
bartmachine_select_cv, folds(3) replicates(2) permutations(20)
display "`r(best_method)': `r(important_vars)'"

* ---- How well does it predict? Cross-validation over a grid, and the error by number of trees
bartmachine_cv, kgrid(2 3 5) treesgrid(20 50) folds(5)
matrix list r(cv)
display "`r(best_options)'"
matrix list r(errors)
bartmachine_rmse, treecounts(10 50 100) replicates(3)
bartmachine_graph rmse
* The same choice and the model with the best setting in one command, as R's bartMachineCV(); and a search between the values
bartmachine_fit_cv price mpg weight length turn i.foreign, kgrid(2 3) treesgrid(20 50) nuqgrid(3 0.9) folds(3) seed(1) chains(2) name(best)
matrix list e(cv_stats)
predict yhat_best
bartmachine_fit_cv price mpg weight, kgrid(1 5) treesgrid(10 50) search(random) searchbudget(4) folds(3) seed(1) chains(2) name(searched)
matrix list e(cv_trials)
* The matrix that the trees split on
bartmachine_dummify mpg i.foreign i.rep78, generate(feature)
describe feature*
drop feature* yhat_best
* back to the first model
quietly bartmachine price mpg weight length turn i.foreign, seed(1) chains(4) nolog

* ---- The assumptions about the noise, and the numbers of the summary
bartmachine_check homoskedasticity, seed(1)
bartmachine_check independence, order(mpg) groups(foreign) coordinates(weight length) seed(1)
bartmachine_check normality, generate(residual)
matrix list r(tests)
bartmachine_summary
display r(rmse) "  " r(PseudoRsq)

* ---- Saving the model, and using it again (also from R, Python and the other languages of bartMachine)
bartmachine_save using bm_auto, replace
bartmachine_drop
bartmachine_use using bm_auto
predict yhat2
assert yhat2 == yhat

* ---- Missing values: rep78 is missing in five cars. With usemissing the trees split on missingness.
bartmachine price mpg weight i.rep78, verbose usemissing missingindicators seed(1) chains(4) name(withmissing)
predict yhat_missing

* ---- Classification: the probability that a car is foreign
bartmachine foreign mpg weight price, classification seed(1) chains(4) name(cls)
predict pr, pr
predict class, class verbose
tabulate foreign class
bartmachine_cv, kgrid(1 2 3)

* ---- Three classes: rep78 grouped into poor (1, 2), fair (3) and good (4, 5); a probability per class
generate quality = cond(rep78 <= 2, 1, cond(rep78 == 3, 2, 3)) if rep78 < .
bartmachine quality mpg weight price, classification seed(1) chains(4) name(three)
bartmachine_convergence, numrows(5)
predict p1 p2 p3, pr
predict quality_hat, class
predict lo3 hi3, credible outcome(3)
bartmachine_errors quality p1 p2 p3, classification
bartmachine quality mpg weight price, classification method(sequential) classorder(3 2 1) seed(1) chains(4) name(sequential)

* ---- The models built on the fits. These data have no treatment, times or zeros of their own: they are made up here.
set seed 1
generate treated = runiform() < invlogit((mpg - 21) / 5)
generate price_k = price / 1000 + 2 * treated
bartmachine_causal price_k treated mpg weight i.foreign, seed(1) chains(4) name(causal)
matrix list e(estimates)
predict cate, cate
predict cate_low cate_high, credible

* Bayesian causal forests give the effect a forest of its own
bartmachine_bcf price_k treated mpg weight i.foreign, trees(50) burnin(100) samples(200) seed(1) chains(2) name(bcf) generate(b)
predict cate_bcf, cate
bartmachine_draws using bm_effects, effects replace

generate time = rexponential(exp(-(weight - 3000) / 1000))
generate died = runiform() < 0.7
bartmachine_survival time died mpg weight, timepoints(10) seed(1) chains(4) name(survival)
predict rmst
predict s3, survival(3)
bartmachine_curves, generate(c)
matrix list r(survival)
drop c_*
generate cause = died * (1 + (runiform() < 0.5))
bartmachine_competing_risks time cause mpg weight, timepoints(10) seed(1) chains(4) name(risks)
predict i3, incidence(3) cause(2)
predict i3_low i3_high, credible incidence(3) cause(2)
bartmachine_curves
matrix list r(incidence)
bartmachine_hazard_ratio, over(foreign) event(2)
matrix list r(hazard_ratio)

* ---- More than trees: a linear part, random intercepts, a censored time, unequal variances, and an ordinal response
bartmachine price mpg weight turn i.rep78 if rep78 < ., linearcovariates(weight) randomintercepts(rep78) seed(1) chains(4) name(mixed)
predict price_mixed
bartmachine_draws using bm_linear, linear replace
generate logtime = ln(time)
generate lost = 1 - died
bartmachine logtime mpg weight, censored(lost) seed(1) chains(4) name(aft)
bartmachine_curves in 1/5, times(0.5 1 2) generate(aft)
bartmachine price mpg weight i.foreign, heteroskedastic variancetrees(20) seed(1) chains(4) name(unequal)
predict noise, sd
bartmachine rep78 mpg weight price if rep78 >= 3, ordinal seed(1) chains(4) name(ordinal)
predict r3 r4 r5, pr
bartmachine_draws using bm_cutpoints, cutpoints replace

generate repairs = cond(runiform() < 0.4, 0, exp(rnormal(mpg / 20, 0.3)))
bartmachine_hurdle repairs mpg weight i.foreign, seed(1) chains(4) name(hurdle)
predict pzero, probzero
bartmachine_save using bm_hurdle, replace
bartmachine_use using bm_hurdle, name(hurdle2)
predict mean2, mean

* ---- Recurrent events: an observation per repair of a car, and one at the end of its follow-up
preserve
keep make mpg weight foreign
generate id = _n
expand 1 + rpoisson(0.5 + mpg / 40)
bysort id: generate when = sum(ceil(4 * runiform()))
by id: generate byte repair = _n < _N
bartmachine_recurrent when repair mpg weight i.foreign, id(id) trees(20) seed(1) chains(2) name(recurrent)
predict expected
bartmachine_records using bm_records in 1/20, replace
restore

* Several models are now in memory; free them
bartmachine_drop _all
