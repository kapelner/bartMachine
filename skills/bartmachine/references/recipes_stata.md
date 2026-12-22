# bartMachine recipes in Stata (the `bartmachine` package, 2.3.0-beta)

The Stata package runs the engine of R's bartMachine in a plugin: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`, in Stata's style: options in lowercase without underscores (`trees()`,
`burnin()`, `samples()`, `chains()`), never abbreviated, `level()` in percent for `conf_level`, `probrule()` for `prob_rule_class`, and `threads()`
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
bartmachine y x1 x2 x3 g if train, seed(1) chains(4) nolog                  // defaults: 50 trees, 250 burn-in, 1000 samples; shows R's print()
predict double yhat if !train
predict double lo hi if !train, credible level(95)                          // the interval of f(x)
predict double plo phi if !train, prediction level(95)                      // the interval of a new y
assert plo <= lo & hi <= phi if !train
bartmachine_errors y yhat if !train                                         // r(rmse), ... as R computes them
display "test RMSE " r(rmse)
```

## 2. Classification

```stata
generate byte high = x1 + rnormal(0, 0.2) > 0.5
bartmachine high x1 x2 x3 g if train, classification seed(1) chains(4) name(classifier) nolog
predict double phigh if !train, pr                                          // the probability of e(class1), the larger value; positive(#) for the other
predict byte highhat if !train, class probrule(0.5)
assert inrange(phigh, 0, 1) if !train
* three or more values: a multiclass model, a probability per class
generate byte level3 = 1 + (x1 > 1/3) + (x1 > 2/3)
bartmachine level3 x1 x2 x3 g if train, classification trees(20) seed(1) chains(4) name(three) nolog
predict double p1 p2 p3 if !train, pr
assert abs(p1 + p2 + p3 - 1) < 1e-9 if !train
```

## 3. Tuning by cross-validation

```stata
quietly bartmachine y x1 x2 x3 g if train, seed(1) chains(2) nolog
bartmachine_cv, treesgrid(20 50) kgrid(2 3) folds(5) nolog                  // R's k_fold_cv() at every point, for the model in memory
display "best: `r(best_options)'"
matrix list r(errors)
```

R's `bartMachineCV()` also fits the model with the best setting, and can search between the values instead of trying them all:

```stata
bartmachine_fit_cv y x1 x2 x3 g if train, treesgrid(20 50) kgrid(2 3) nuqgrid(3 0.9) folds(3) seed(1) chains(2) nolog
matrix list e(cv_stats)                                                     // the settings tried, best first
predict double yhat_best if !train                                          // a model like any other
bartmachine_fit_cv y x1 x2 x3 g if train, treesgrid(20 50) kgrid(2 5) folds(3) search(random) searchbudget(4) seed(1) chains(2) nolog
matrix list e(cv_trials)                                                    // also search(halving) and search(bayesopt)
```

## 4. Which predictors matter

```stata
quietly bartmachine y x1 x2 x3 g if train, seed(1) chains(2) nolog
bartmachine_importance, replicates(5) nolog                                 // R's investigate_var_importance()
bartmachine_importance, counttrees splitprobs                               // of the model: the share of the trees; the sparse prior's probabilities
bartmachine_select, replicates(5) permutations(20) nolog
display "selected (local rule): `r(local)'"
bartmachine_select_cv, folds(3) replicates(2) permutations(20) nolog        // R's var_selection_by_permute_cv(): which rule to trust
display "`r(best_method)': `r(important_vars)'"
bartmachine_permtest x3, permutations(20) nolog                             // R's cov_importance_test()
display "p-value for x3: " r(p)
```

## 5. Convergence

```stata
quietly bartmachine y x1 x2 x3 g if train, seed(1) chains(4) nolog
display "R-hat " e(rhat) ", ESS " e(ess_bulk)
if e(rhat) > 1.05 {
    display "not converged: raise burnin() and samples()"
}
bartmachine_convergence                                                     // R's text; also after a model of three or more classes
```

## 6. Partial dependence

```stata
bartmachine_pd x1, values(0.1 0.3 0.5 0.7 0.9)
matrix list r(pd)                                                           // value, mean, lower, upper
```

## 7. R's messages and warnings

```stata
bartmachine y x1 x2 x3 g if train, trees(10) seed(1) chains(2) verbose nolog   // what R prints before the sampler starts
preserve
replace g = "d" in 151
predict double yd if !train, verbose                                        // a level that the training data did not have
restore
```

## 8. Saving and loading (the file R and every other language reads)

```stata
tempfile model
quietly bartmachine y x1 x2 x3 g if train, seed(1) chains(4) nolog
bartmachine_save using "`model'.bart", replace                              // in R: bart_machine_load(path)
bartmachine_use using "`model'.bart", name(loaded)
predict double yhat2 if !train
assert yhat2 == yhat if !train
```

## 9. Causal effects of a binary treatment

```stata
generate byte z = runiform() < invlogit(3 * (x1 - 0.5))                     // treatment, more likely when x1 is large
generate double yobs = y + z * (1 + 2 * x2)                                 // effect 1 + 2 x2, average 2
bartmachine_causal yobs z x1 x2 x3 g, seed(1) chains(2) name(causal) nolog
matrix list e(estimates)                                                    // ATE, ATT, ATC: estimate, sd, lower, upper, n
predict double effect, cate
```

## 10. Survival and competing risks

R's recurrent-event model is not offered in Stata: the Python package has it.

```stata
generate time = ceil(10 * rexponential(1) / exp(-2 + x1))
generate censor = 5 + floor(55 * runiform())
generate byte event = time <= censor
generate obstime = min(time, censor)
bartmachine_survival obstime event x1 x2 x3 g, timepoints(15) seed(1) chains(2) name(survival) nolog
predict double rmst in 1/3
predict double s5 in 1/3, survival(5)                                       // at the fifth time of e(times)
generate byte cause = cond(event == 0, 0, cond(x2 > 0.5, 1, 2))
bartmachine_competing_risks obstime cause x1 x2 x3 g, timepoints(15) seed(1) chains(2) name(risks) nolog
```

## 11. Zeros and positive values: hurdle models

```stata
generate double amount = cond(runiform() < invlogit(2 * (2 * x1 - 1)), exp(1 + x2 + rnormal(0, 0.5)), 0)
bartmachine_hurdle amount x1 x2 x3 g if train, seed(1) chains(2) name(hurdle) nolog
predict double pzero if !train, probzero
assert inrange(pzero, 0, 1) if !train
bartmachine_drop _all
```
