# Changes of bartmachine for Stata

## 2.3.0-beta (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: every 2.3.x holds the
engine of 2.3, gives the same results for a given seed and reads and writes R 2.3's model file; the patch number is this package's own.

- **A native package.** The engine is in a plugin of Stata (one per platform, which `net install` chooses), so the package no longer needs Python, the
  Python package `bartmachine` or `python set exec`, and works from Stata 14.1 on. The commands, options and results are the same. New: models
  outlive `clear all` and `discard`; the Break key ends every call; `bartmachine_use` finds the values of a response with value labels of three or
  more classes, which `bartmachine_save` now writes beside the model. `bartmachine, setup` returns `r(engine_version)`, and no longer `r(python)`.
- `bartmachine` takes `linearcovariates()`, `randomintercepts()`, `censored()` or `yupper()`, `heteroskedastic` with `variancetrees()`, and `ordinal` with `link()`:
  R's `bartMachine()` with a linear part, random intercepts, a censored response, unequal variances or an ordered factor. `predict` gives their predictions, with `sd`,
  `sddraws` and `outcome()`; `bartmachine_draws` has `linear` and `cutpoints`.
- `bartmachine_bcf`: Bayesian causal forests (R's `bart_machine_bcf()`); `bartmachine_draws, effects`.
- `bartmachine_recurrent`: recurrent events (R's `bart_machine_recurrent()`), with `bartmachine_records`.
- `bartmachine_curves`: survival curves, cumulative incidences, medians and restricted means, after survival, competing risks and a censored model (R's
  `bart_machine_aft_survival()`). `predict` after competing risks: `incidence(#)` with `cause(#)`; `credible` with `survival(#)` or `incidence(#)`.
- `bartmachine_check homoskedasticity`, `independence` and `normality`: R's `check_assumption_*()`, `r(tests)`; the first and the last draw R's plots of the
  residuals (`noplot`, `heteroplot()`), so `bartmachine_graph errors`, which drew both, is gone. `bartmachine_summary`: the numbers of R's
  `summary()` and `glance()` as `r()` results, and `r(tidy)`, R's `tidy()`, also after `bartmachine_causal`, which has `generate(stub)`, R's `augment()`.
  `bartmachine, setup` also returns how the engine was compiled. `verbose` of the models with more than trees and of `bartmachine_bcf` prints R's lines.
- `predict` after three or more classes: `credible` and `draws` of the probability of `outcome(#)`; after causal models and forests `draws`; after hurdle models `draws`,
  `predictivedraws` and `seed(#)`; after a regression `prediction drawsperrow(#)`. `bartmachine_errors depvar p1 p2 p3, classification` for three or more classes.
  `bartmachine_draws, effects` also after `bartmachine_causal`; `bartmachine_summary` also after `bartmachine_bcf`; `bartmachine_graph yvsyhat` for the regressions with more than trees.
- `bartmachine_pd`, `bartmachine_importance` and `bartmachine_permtest`, with their graphs, after three or more classes (R's `pd_plot()`, `investigate_var_importance()` and
  `cov_importance_test()` of such models).
- `bartmachine_weights`, `bartmachine_nodes` and `bartmachine_leaves, same` write their results to a CSV file with `using`, for more than the 800 rows or columns of a matrix.
- `bartmachine_hazard_ratio, over(varname)`: the hazard ratio of two sets of observations, after survival and competing risks (R's `bart_machine_hazard_ratio()`).
- `predict ..., propensity(varname)` after `bartmachine_causal` with given scores, which was an error before.
- `bartmachine_fit_cv` (R's `bartMachineCV()`): the model whose hyperparameters cross-validate best, over a grid or with `search(random|halving|bayesopt)`,
  with `e(cv_stats)` and `e(cv_trials)`; for three or more classes too. `bartmachine_select_cv` (R's `var_selection_by_permute_cv()`).
- `bartmachine_cv` is R's `k_fold_cv()` at every point: also `r(errors)`, `r(confusion)`, `probrule()` and `genfolds()`. **Changed:** the default loss of a
  classification is `brier`, as R's (was `misclassification`), so `r(best_loss)` and possibly `r(best)` differ, and
  `loss(misclassification)` is rounded to 3 decimals, as R's; the predictions do not change.
- `verbose` (off by default): R's messages before a fit, and its warnings about new levels in `predict` and about too few permutations.
- `bartmachine_leaves` (R's `node_prediction_training_data_indices()`) and `bartmachine_dummify` (R's `dummify_data()`).
- `bartmachine_importance, counttrees splitprobs` of the fitted model; `bartmachine_draws, splits counttrees` and `concentrations`;
  `bartmachine_weights, regressionkludge`; `bartmachine_convergence` after a model of three or more classes.
- New commands: `bartmachine_convergence` (R's `bart_machine_convergence_diagnostics()` and its print(), line for line; `r(diagnostics)`),
  `bartmachine_linearity` (R's `linearity_test()` of the fitted regression), `bartmachine_nodes, sample(#)` (R's `extract_raw_node_data()`,
  `r(nodes)`) and `bartmachine_weights` (R's `get_projection_weights()`, `r(weights)`); `bartmachine_permtest, stopalpha(#)` (R's early
  stop); the option `keepleafyavg` of `bartmachine`.
- `bartmachine_linearity` draws its null by sign flips of the leverage-scaled OLS residuals, re-projected on the design, as R's
  `linearity_test()` now does (`bart_linearity_test()`), not by permuting the residuals, so it keeps its level under heteroskedastic noise.
- Option names follow R's 2.1.0 scheme where Stata has its own: `predict ..., class probrule(#)` (was `threshold(#)`, now as in `bartmachine`
  and `bartmachine_errors`), and `bartmachine_rmse, treecounts(numlist)` with `r(treecounts)` (was `sizes()`, `r(sizes)`) and `holdoutshare(#)` (was `holdout(#)`), R's `holdout_share`. The confidence
  level stays Stata's `level(#)`, in percent.
- The output of `bartmachine` (a fit, or its replay `bartmachine [, probrule(#)]`, and `bartmachine_use`) ends with R's `summary()` of the
  model, line for line, from the engine (the classes named by their value labels). The vignette shows it for R's summaries.
- The output for three or more classes and that of `bartmachine_causal`, `bartmachine_survival`, `bartmachine_competing_risks`,
  `bartmachine_hurdle` and `bartmachine_use` of their models end with R's `print()` of the model too.
- `bartmachine ..., array(#)`: R's `bartMachineArr(fit, R = #)`, the fit and the engine's replicates, bit for bit, kept as name, name_2, ...
  (`e(arr)`); `predict newvar, average(`e(arr)')` is R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `predict newvar, average(names)`: the average of the posterior means of several models in memory, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `bartmachine_errors depvar prediction [, classification positive(#) probrule(#)]`: the errors as R computes them, by the engine, in r()
  with R's names (`r(L1_err)`, `r(L2_err)`, `r(rmse)`, `r(PseudoRsq)`; `r(misclassification_error)`, `r(brier_score)`, `r(log_loss)`,
  `r(counts)`). The losses of `bartmachine_cv` are the engine's too, and the vignette uses the command in place of `summarize`.
- `e(sigsq_mean)`: the average of the draws of sigma^2 by the engine's reduction, with the bits of R's summary (the vignette shows it in place
  of `summarize` of the draws); the mean shares of `bartmachine_importance` are the engine's too.
- `interactionconstraints()` of the models built on the fits may name the columns that a model adds (`treatment`, `propensity_score`, `time`);
  `e(num_treated)`; `predict ..., rmst horizon(#)` (and with `credible`) for the restricted mean survival time up to a horizon.

- Three or more classes: `bartmachine` with `classification` and a response of three or more values fits a multiclass model (as R's
  `bartMachine()`), with `method()`, `classorder()` and `referenceclass()`; the value labels of the response, where it has them, are the classes.
  `predict` makes a variable per class (`pr`) or the most probable class (`class`). e(num_classes), e(classes), e(method).
- `bartmachine_causal`, `bartmachine_survival`, `bartmachine_competing_risks` and `bartmachine_hurdle`, the models built on the fits of
  bartMachine 2.3.0, with `predict`, `bartmachine_save`, `bartmachine_use` and `bartmachine_drop`.
- `predict` takes as many new variables as a multiclass model has classes; the labels of new variables come back in one macro.
- `sparse` is on by default (engine 2.3.0; `nosparse` turns it off); `samplek` and `nosamplek` set sample_k to 1 and 0 (by default the engine
  draws it for classification only).

A beta from GitHub only: **run in StataNow 19.5 MP on Linux**, where its test suite passes; not yet tried in Stata 14 to 18, on Windows or on
macOS (see `TESTED.md`). Reports of what fails and what works are welcome at https://github.com/kapelner/bartMachine/issues.

- `bartmachine`: regression and classification with every option of the engine, factors from `i.` terms and string variables, missing values
  with `usemissing`.
- `predict`: posterior means and probabilities, classes, credible and prediction intervals, posterior draws.
- `bartmachine_importance`, `bartmachine_interactions`, `bartmachine_pd`, `bartmachine_select`, `bartmachine_permtest`, `bartmachine_cv`,
  `bartmachine_rmse`.
- `bartmachine_graph`: the ten figures of the R package as Stata graphs.
- `bartmachine_save` and `bartmachine_use`: model files that every language of bartMachine reads; `bartmachine_draws`; `bartmachine_drop`.
- Help files for every command and `bartmachine_example.do`.
- The vignette of R's package in Stata: `bartmachine_vignette.do` and `help bartmachine_vignette`, with the outputs of its commands, and the theory in `bartmachine_vignette_theory.md`. `stata/tests/vignette_run.py` runs it and compares its
  numbers with R's.
- `bartmachine_cv`: `nuqgrid()`, pairs of nu and q as R's `nu_q_cvs`, and `loss(brier|log|misclassification)` for classifications; the losses
  are shown with 7 significant digits.
