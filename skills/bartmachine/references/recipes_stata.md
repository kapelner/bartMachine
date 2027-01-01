# bartMachine recipes in Stata (the `bartmachine` package, 2.4.0-beta)

The Stata package runs the engine of R's bartMachine in a plugin: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. The commands have the names of R's functions (the fit is `bart_machine`) and the options those of R's
arguments (`num_trees()`, `num_burn_in()`, `num_samples()`, `num_chains()`, `prob_rule_class()`), never abbreviated, but `level()` in percent for `conf_level`, and `threads()`
instead of `set_bart_machine_num_cores()`. A predictor is a variable, or `i.varname` for a factor; string variables are factors. Every block below is
run, in order, as one do-file by `scripts/dev/run test-lang stata` where Stata is installed.

## 0. Setup and example data

```stata
clear all
set seed 1
set obs 200
generate double x1 = runiform()
generate double x2 = runiform()
generate double x3 = runiform()
generate g = substr("abc", ceil(3 * runiform()), 1)                          // a string variable is a factor
generate double y = 10 * sin(_pi * x1 * x2) + 20 * (x3 - 0.5)^2 + rnormal()
generate byte train = _n <= 150
```

## 1. Regression: fit, predict, intervals

```stata
bart_machine y x1 x2 x3 g if train, seed(1) num_chains(4) nolog                  // defaults: 50 trees, 250 burn-in, 1000 samples; shows R's print()
predict double yhat if !train
predict double lo hi if !train, credible level(95)                          // the interval of f(x)
predict double plo phi if !train, prediction level(95)                      // the interval of a new y
assert plo <= lo & hi <= phi if !train
bart_predict_for_test_data y if !train                                      // the model's predictions and their errors: r(rmse), ...; or of given ones:
bart_predict_for_test_data y yhat if !train
display "test RMSE " r(rmse)
```

## 2. Classification

```stata
generate byte high = x1 + rnormal(0, 0.2) > 0.5
bart_machine high x1 x2 x3 g if train, classification seed(1) num_chains(4) name(classifier) nolog
predict double phigh if !train, pr                                          // the probability of e(class1), the larger value; positive(#) for the other
predict byte highhat if !train, class prob_rule_class(0.5)
assert inrange(phigh, 0, 1) if !train
* three or more values: a multiclass model, a probability per class; multiclass_method(logit): multinomial logistic regression
generate byte level3 = 1 + (x1 > 1/3) + (x1 > 2/3)
bart_machine level3 x1 x2 x3 g if train, classification num_trees(20) seed(1) num_chains(4) name(three) nolog
predict double p1 p2 p3 if !train, pr
assert abs(p1 + p2 + p3 - 1) < 1e-9 if !train
investigate_var_importance                                                      // the shares of the splits, averaged over the forests, and by forest
pd_plot x1, values(0.1 0.5 0.9)                                      // the average probability of every class; it also draws it (noplot: it does not)
assert rowsof(r(pd)) == 9
cov_importance_test x1, num_permutations(9) nolog                              // r(p)
assert r(p) <= 1
```

## 3. Tuning by cross-validation

```stata
quietly bart_machine y x1 x2 x3 g if train, seed(1) num_chains(2) nolog
k_fold_cv, num_trees_cvs(20 50) k_cvs(2 3) k_folds(5) nolog                  // R's k_fold_cv() at every point, for the model in memory
display "best: `r(best_options)'"
matrix list r(errors)
```

R's `bartMachineCV()` also fits the model with the best setting, and can search between the values instead of trying them all:

```stata
bart_machine_cv y x1 x2 x3 g if train, num_trees_cvs(20 50) k_cvs(2 3) nu_q_cvs(3 0.9) k_folds(3) seed(1) num_chains(2) nolog
matrix list e(cv_stats)                                                     // the settings tried, best first
predict double yhat_best if !train                                          // a model like any other
bart_machine_cv y x1 x2 x3 g if train, num_trees_cvs(20 50) k_cvs(2 5) k_folds(3) search(random) search_budget(4) seed(1) num_chains(2) nolog
matrix list e(cv_trials)                                                    // also search(halving) and search(bayesopt)
```

## 4. Which predictors matter

```stata
quietly bart_machine y x1 x2 x3 g if train, seed(1) num_chains(2) nolog
investigate_var_importance, num_replicates(5) nolog                                 // R's investigate_var_importance()
get_var_props_over_chain, type(trees) splitprobs                               // of the model: the share of the trees; the sparse prior's probabilities
var_selection_by_permute, num_replicates(5) num_permutations(20) nolog
display "selected (local rule): `r(local)'"
var_selection_by_permute_cv, k_folds(3) num_replicates(2) num_permutations(20) nolog        // R's var_selection_by_permute_cv(): which rule to trust
display "`r(best_method)': `r(important_vars)'"
cov_importance_test x3, num_permutations(20) nolog                             // R's cov_importance_test()
display "p-value for x3: " r(p)
```

## 5. Convergence

```stata
quietly bart_machine y x1 x2 x3 g if train, seed(1) num_chains(4) nolog
bartmachine_summary y if !train                                              // r(rhat), the largest of f(x), is often above 1.01; the held-out error r(held_out_rmse) decides
bart_machine_convergence                                                     // R's text; also after a model of three or more classes
bartmachine_summary                                                         // the numbers of the summary: r(rmse), r(PseudoRsq), r(tidy), ...
```

The assumptions about the noise (R's `check_assumption_*()`); a small p-value speaks against them:

```stata
check_assumption homoskedasticity, num_permutations(19) seed(1) noplot nolog    // by default this and error_normality draw the residuals
check_assumption independence, groups(g) bart_permutations(19) seed(1) nolog   // also order(varname) and coordinates(varlist)
check_assumption error_normality, noplot
matrix list r(tests)
```

## 6. Partial dependence

```stata
pd_plot x1, values(0.1 0.3 0.5 0.7 0.9)
matrix list r(pd)                                                           // value, mean, lower, upper
```

## 7. R's messages and warnings

```stata
bart_machine y x1 x2 x3 g if train, num_trees(10) seed(1) num_chains(2) verbose nolog   // what R prints before the sampler starts
preserve
replace g = "d" in 151
predict double yd if !train, verbose                                        // a level that the training data did not have
restore
```

## 8. Saving and loading (the file R and every other language reads)

```stata
tempfile model
quietly bart_machine y x1 x2 x3 g if train, seed(1) num_chains(4) nolog
bart_machine_save using "`model'.bart", replace                              // in R: bart_machine_load(path)
bart_machine_load using "`model'.bart", name(loaded)
predict double yhat2 if !train
assert yhat2 == yhat if !train
```

## 9. Causal effects of a binary treatment

```stata
generate byte z = runiform() < invlogit(3 * (x1 - 0.5))                     // treatment, more likely when x1 is large
generate double yobs = y + z * (1 + 2 * x2)                                 // effect 1 + 2 x2, average 2
bart_machine_causal yobs z x1 x2 x3 g, seed(1) num_chains(2) name(causal) nolog
matrix list e(estimates)                                                    // ATE, ATT, ATC: estimate, sd, lower, upper, n
predict double effect, cate
```

A Bayesian causal forest gives the effect a forest of its own:

```stata
bart_machine_bcf yobs z x1 x2 x3 g, num_trees(50) num_burn_in(100) num_samples(200) seed(1) num_chains(2) name(forest) generate(b) nolog   // R's bart_machine_bcf()
matrix list e(estimates)
predict double effect_bcf, cate
```

## 10. Survival, competing risks and recurrent events

```stata
generate time = ceil(10 * rexponential(1) / exp(-2 + x1))
generate censor = 5 + floor(55 * runiform())
generate byte event = time <= censor
generate obstime = min(time, censor)
bart_machine_survival obstime event x1 x2 x3 g, num_time_points(15) seed(1) num_chains(2) name(survival) nolog
predict double rmst in 1/3
predict double s5 in 1/3, survival(5)                                       // at the fifth time of e(times)
generate byte cause = cond(event == 0, 0, cond(x2 > 0.5, 1, 2))
bart_machine_competing_risks obstime cause x1 x2 x3 g, num_time_points(15) seed(1) num_chains(2) name(risks) nolog
predict double i5 in 1/3, incidence(5) cause(2)                             // the cumulative incidence of cause 2 at that time
bartmachine_curves                                                          // all curves on average: r(survival), r(incidence), r(rmst)
generate byte high1 = x1 > 0.5
bart_machine_hazard_ratio, over(high1) event(2)                              // two sets of rows: r(hazard_ratio) by time, r(estimate) overall
preserve                                                                    // recurrent events: an observation per event, and one at the end
keep x1 x2 x3 g
generate id = _n
expand 1 + rpoisson(1 + x1)
bysort id: generate when = sum(ceil(4 * runiform()))                         // at most one event of a subject at each time of the grid
by id: generate byte again = _n < _N
bart_machine_recurrent when again x1 x2 x3 g, id(id) num_trees(20) seed(1) num_chains(2) name(recurrent) nolog
predict double expected                                                     // events up to the end of the follow-up
restore
```

## 11. Zeros and positive values: hurdle models

```stata
generate double amount = cond(runiform() < invlogit(2 * (2 * x1 - 1)), exp(1 + x2 + rnormal(0, 0.5)), 0)
bart_machine_hurdle amount x1 x2 x3 g if train, seed(1) num_chains(2) name(hurdle) nolog
predict double pzero if !train, probzero
assert inrange(pzero, 0, 1) if !train
```

## 12. More than trees: linear parts, random intercepts, censored, ordinal and heteroskedastic responses

```stata
bart_machine y x1 x2 x3 g if train, linear_covariates(x2) random_intercepts(g) seed(1) num_chains(2) name(mixed) nolog
predict double mixed_hat if !train
tempfile parts
get_linear_part using "`parts'.csv"                               // the draws of beta, of the intercepts and of their variance
generate double logtime = ln(obstime)
generate byte lost = 1 - event
bart_machine logtime x1 x2 x3 g, censored(lost) seed(1) num_chains(2) name(aft) nolog
bart_machine_aft_survival in 1/3, times(5 10 20) generate(aft)                     // the survival curves of the accelerated failure time model
bart_machine level3 x1 x2 x3 g if train, ordinal seed(1) num_chains(2) name(ordinal) nolog
predict double o1 o2 o3 if !train, pr
bart_machine y x1 x2 x3 g if train, heteroskedastic seed(1) num_chains(2) name(unequal) nolog
predict double noise if !train, sd                                          // the standard deviation of the noise at each observation
bart_machine y x1 x2 x3 g if train, quantile(0.9) seed(1) num_chains(2) name(q90) nolog    // the 0.9 quantile of y instead of its mean; k is 5 by default here
bart_predict_for_test_data y if !train                                          // the check loss instead of the RMSE; no prediction intervals
display "test check loss " r(check_loss)
bart_machine y x1 x2 x3 g if train, nonparametric_errors seed(1) num_chains(2) name(free) nolog      // errors of any distribution, the same for all
get_error_density using errors, replace                                     // their density; the prediction intervals are of the same mixture
bartmachine_drop _all
```

## 13. Counts: Poisson and negative binomial models

```stata
generate years = 1 + 3 * runiform()                                  // the exposure: the time, or the population, that a count is of
generate claims = rpoisson(years * exp(x1 + x2))
bart_machine_count claims x1 x2 x3 g if train, exposure(years) family(negative_binomial) seed(1) num_chains(2) name(counts) nolog
predict nlower nupper if !train, prediction exposure(10)                       // the prediction interval of a new count over 10 years
assert nlower <= nupper if !train
```

## 14. Checks of a fitted model

Without an outcome a check refits the model to the folds of its own data; with one it is about new data. `help check_calibration` has all seven.

```stata
quietly bart_machine y x1 x2 x3 g if train, seed(1) num_chains(2) name(checked) nolog
check_calibration y if !train, noplot nolog                             // are the predictive distributions right? r(table) has the tests, r(coverage) the intervals
log_predictive_density, k_folds(3) seed(1) nolog                          // larger is better; the same seed() gives other models the same folds
display "log density " r(log_density) ", standard error " r(se)
check_posterior_predictive, statistics(skewness max) seed(1) noplot nolog    // do simulated responses look like the observed ones?
check_systematic_error_regions, k_folds(3) seed(1) noplot nolog            // where are the predictions too low (mean_error > 0) or too high?
check_extrapolation if !train, generate(far) noplot nolog                  // far_flagged: observations unlike those of the fit
count if far_flagged == 1
quietly bart_machine_survival obstime event x1 x2, num_time_points(8) seed(1) num_chains(2) name(times) nolog
check_survival_predictions, k_folds(3) seed(1) noplot nolog               // concordance, Brier score, observed and expected events by group of risk
```

## 15. Building in the background: progress, and stopping early

For a fit of minutes or hours: the option `nowait` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bart_machine_stop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bart_machine_wait` fails.
The other commands that build a model take it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.
`e()` has the results of the model from `bart_machine_wait` on. The data may change meanwhile.

```stata
bart_machine y x1 x2 x3 g if train, num_samples(1000000) num_chains(2) seed(1) threads(2) name(early) nowait
local completed 0
while `completed' < 1000 {
    sleep 50                                                                 // milliseconds; or other work
    quietly bart_machine_progress, name(early) noconvergence                 // without the convergence, which takes longer
    local completed = r(num_samples_completed)
}
bart_machine_progress, name(early)                                           // how far it is, and R-hat so far: r(progress), r(convergence), ...
bart_machine_stop, name(early)                                               // enough; leave it out for all draws
bart_machine_wait, name(early)                                               // waits for the end, shows the model and makes it the current one
assert e(num_samples) > 0 & e(num_samples) < 1000000
predict double yearly if !train
```
