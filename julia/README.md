# BartMachine.jl

Bayesian additive regression trees (BART) for Julia: regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A thin layer over
the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in every
language that the engine has a package for.

```julia
using BartMachine

model = bart_machine(X, y; seed = 1, num_chains = 4)    # X: a DataFrame, any table of Tables.jl, or a matrix
model                                                      # the REPL shows R's print() of the model; summary(model) gives it
predict(model, X_new)
calc_prediction_intervals(model, X_new)
plot_y_vs_yhat(y, predict(model, X))                       # shows itself in a notebook; plot(figure) with Plots.jl
bart_machine_save(model, "model.bart")                     # read by R, Python, Rust, ... too
```

The manual is in `docs/` (Documenter.jl): a guide whose examples run when it is built, the plots, the counterpart of R's vignette (whose numbers are
compared with R's while it is built) and the reference.

## Causal effects, survival, hurdles, and three or more classes

The models of bartMachine 2.3.0 built on the same forests, as R's `bart_machine_causal()`, `bart_machine_survival()`, ..., and multiclass
classification:

```julia
causal = bart_machine_causal(X, treatment, y; seed = 1, num_chains = 2)
summary_values(causal).estimates                      # ATE, ATT, ATC by mean, sd, lower, upper
survival = bart_machine_survival(X, time, event; num_time_points = 8)
predict(survival, X_new).survival_mean           # times × rows; also rmst, median, ...
bart_machine_save(survival, "survival.bart"); bart_machine_load("survival.bart")   # any kind of model file
multi = bart_machine(X, labels)                     # three or more classes: a BartMulticlassModel, as in R
predict(multi, X_new)                               # the probability of every class
```

Also `bart_machine_competing_risks`, `bart_machine_recurrent`, `bart_machine_hurdle`, `bart_machine_count(X, y; family = :negative_binomial, exposure = years)` and `bart_machine_multiclass(X, y; multiclass_method = :sequential, ...)` (or `:logit`, ...). `bytes(model; version = 1)`
gives a plain model as bartMachine 2.2 wrote it.

Models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors`
or an ordered factor, and Bayesian causal forests (`bart_machine_bcf()`):

```julia
grouped = bart_machine_extended(X, y; linear_covariates = ["age"], random_intercepts = "school")
extended_predictions(grouped, X_new)                  # mean, intervals, the standard deviation of the noise; get_linear_part(grouped)
predict(bart_machine(X, y; quantile = 0.9), X_new)     # the 0.9 quantile of y instead of its mean; no prediction intervals
skewed = bart_machine(X, y; nonparametric_errors = true); get_error_density(skewed).density   # errors that are not normal
aft = bart_machine_extended(X, log.(time); censored = event .== 0); bart_machine_aft_survival(aft, X_new, [1, 2, 5])
class_probabilities(bart_machine_ordinal(X, grade, ["low", "mid", "high"]), X_new)
tuned = bart_machine_cv(X, grade; levels = ["low", "mid", "high"]).model; pd_plot(tuned, X, "age", [30, 50, 70])
cov_importance_test(X, grade, ["age"]; levels = ["low", "mid", "high"], num_permutations = 100).p_value
forest = bart_machine_bcf(X, treatment, y); bcf_effects(forest, X_new).cate_mean; summary_values(forest).estimates
```

The functions have the names of R's, with R's arguments. With `levels`, those of an ordinal response from the lowest to the highest, `k_fold_cv`, `bart_machine_cv`,
`cov_importance_test`, `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv` do what R does with an ordered factor,
also with `linear_covariates` and `random_intercepts`; they compare models by the ranked probability score (`loss_function = :rps`).

## Building in the background

With `wait = false`, as R's `wait = FALSE`, `bart_machine` and the other functions that build a model, `bart_machine_cv` among them, return at once, and the chains run in the background on
threads of the engine:

```julia
build = bart_machine(X, y; num_samples = 100_000, seed = 1, num_chains = 4, wait = false)
bart_machine_progress(build).progress       # also iterations, num_samples_completed, time_remaining_estimate, convergence, sampling_error; print(build)
bart_machine_watch(now -> display(now.figure), build; time_delay_in_seconds = 1)   # the draws of every chain, plotted again and again until they are done
bart_machine_stop(build)                    # enough: use the draws that there are
model = bart_machine_wait(build)            # Julia's other tasks run meanwhile
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its `num_samples` and chains gives. Stopped in the burn-in there is
none, and `bart_machine_wait` throws. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and
`bart_machine_cv` its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. The convergence and the sampling error are
those of the models of `bart_machine` (up to two classes), `bart_machine_extended` and `bart_machine_ordinal`; they can take a second or two, so a loop that polls asks with `convergence = false`.

## MLJ

`BartRegressor` and `BartClassifier` (two or more classes) are model types of [MLJ](https://juliaml.ai): its evaluation, tuning and pipelines work with them. Their hyperparameters are
the options of `bart_machine`, and they give the same models.

```julia
using MLJ; import BartMachine                       # both export predict
model = BartMachine.BartRegressor(num_trees = 50, num_chains = 4, seed = 1)
mach = machine(model, X, y) |> fit!                 # columns Continuous, Count, Multiclass or OrderedFactor
predict_mean(mach, X_new)                           # exactly BartMachine.predict; predict gives distributions
BartMachine.calc_prediction_intervals(fitted_params(mach).model, X_new)
evaluate(model, X, y; resampling = CV(), measure = rms)
```

The page MLJ of the manual shows cross-validation, tuning with `TunedModel`, classes and saving. `using BartMachine` alone loads only MLJModelInterface, not MLJ.

## Tuning, selection and messages, as in R

| R | Here |
|---|---|
| `k_fold_cv()` | `k_fold_cv(X, y; grid, k_folds, folds_vec, loss_function, prob_rule_class, heteroskedastic, num_variance_trees, variance_prior_sd)`: out-of-fold predictions, R's errors, the folds and `best` |
| `bartMachineCV()` | `bart_machine_cv(X, y; num_trees_cvs, k_cvs, nu_q_cvs, ..., search = :bayesopt, search_budget)`: `model`, `cv_stats`, `folds`, `cv_trials` |
| `var_selection_by_permute_cv()` | `var_selection_by_permute_cv(X, y; k_folds)`: `best_method`, `important_vars_cv`, `error_by_method`, `folds` |
| `get_var_counts_over_chain(type = "trees")` | `get_var_counts_over_chain(model; type = :trees)`, `get_var_props_over_chain(model; type = :trees)` |
| `fit$split_probs`, `fit$split_concentrations` | `split_probabilities(model)`, `split_concentrations(model)` |
| `get_projection_weights(regression_kludge = TRUE)` | `get_projection_weights(model, X, X_new; regression_kludge = true, y)` |
| `check_assumption_*()` | `check_assumption_homoskedasticity(model, X)`, `check_assumption_independence(model; order, groups, coordinates)`, `check_assumption_error_normality(model)`: a `table` with a row per test, and R's plot as `figure` (not for independence) |
| `check_calibration()`, `log_predictive_density()`, `check_posterior_predictive()`, `check_survival_predictions()`, `check_causal_assumptions()`, `check_systematic_error_regions()` | the same names: `check_calibration(model, X)`, or `check_calibration(model; new_data, new_y)`: a `BartCheck` with R's tables, text and plots; `statistics` of `check_posterior_predictive` can be your own functions |
| `check_extrapolation(model, new_data)` | `check_extrapolation(model, X, new_data)` |
| `print(check, digits = )` | `summary(check; digits)`; the REPL shows it |
| `summary()`'s list, `tidy()`, `glance()`, `augment()` | `summary_values(model)`, `tidy(model)`, `glance(model)`, `augment(causal, X, treatment)` |
| `verbose = TRUE` | `verbose = true` prints R's messages; R's warnings, such as unknown features of new data, are Julia's (`@warn`). Off by default |
| `print_tree_illustrations = TRUE` | `print_tree_illustrations = true` draws the trees of a new model to PNG files in the working directory, one per posterior sample. Off by default |

## Indexing

Every index the package takes or returns is from 1, as Julia indexes: posterior samples (`extract_raw_node_data(model; g = 1)`), the trees, nodes,
daughters and split features of `extract_raw_node_data` (the root of the first tree is tree 1, node 1), the leaf numbers of `leaves`, the rows of
`bart_machine_convergence_diagnostics` (`rows`, `row`, `chains_f`), the fold labels of `k_fold_cv` (1, ..., k), the subjects of the person-time records
(`record_subject`), `best` of `k_fold_cv` (a point of the grid), `class` of the diagnostics of a multiclass model and of the predictions of an ordinal one and the positions in the grid of times (`record_time`). `NaN` marks none (the `left` and `split_feature` of a leaf). The depth of
a node is a count, not an index: 0 at the root. The model files and the other languages' packages are unaffected.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## In a checkout of the repository

The package gets the engine from `bartmachine_jll`, which Yggdrasil builds (`yggdrasil/`). Until that is registered, a stand-in in `dev/` uses a
library compiled here:

```sh
julia julia/dev/build.jl                                  # compiles the engine into julia/dev/lib
julia --project=julia -e 'using Pkg; Pkg.test()'
```

or set `BARTMACHINE_LIBRARY` to the path of a library that you built (`cmake -S bindings/c -B build && cmake --build build`).

To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4). doi:10.18637/jss.v070.i04

MIT license.
