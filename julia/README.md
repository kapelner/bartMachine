# BartMachine.jl

Bayesian additive regression trees (BART) for Julia: regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A thin layer over
the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in every
language that the engine has a package for.

```julia
using BartMachine

model = fit(BartModel, X, y; seed = 1, num_chains = 4)    # X: a DataFrame, any table of Tables.jl, or a matrix
model                                                      # the REPL shows R's print() of the model; summary_text(model) gives it
predict(model, X_new)
prediction_intervals(model, X_new)
plot_y_vs_yhat(y, predict(model, X))                       # shows itself in a notebook; plot(figure) with Plots.jl
write("model.bart", model)                                 # read by R, Python, Rust, ... too
```

The manual is in `docs/` (Documenter.jl): a guide whose examples run when it is built, the plots, the counterpart of R's vignette (whose numbers are
compared with R's while it is built) and the reference.

## Causal effects, survival, hurdles, and three or more classes

The models of bartMachine 2.3.0 built on the same forests, as R's `bart_machine_causal()`, `bart_machine_survival()`, ..., and multiclass
classification:

```julia
causal = fit_causal(X, treatment, y; seed = 1, num_chains = 2)
model_summary(causal).estimates                      # ATE, ATT, ATC by mean, sd, lower, upper
survival = fit_survival(X, time, event; num_time_points = 8)
event_curves(survival, X_new).survival_mean           # times × rows; also rmst, median, ...
write("survival.bart", survival); load_model("survival.bart")   # any kind of model file
multi = fit(BartModel, X, labels)                     # three or more classes: a BartMulticlassModel, as in R
class_probabilities(multi, X_new)
```

Also `fit_competing_risks`, `fit_recurrent`, `fit_hurdle` and `fit(BartMulticlassModel, X, y; method = :sequential, ...)`. `bytes(model; version = 1)`
gives a plain model as bartMachine 2.2 wrote it.

Models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`
or an ordered factor, and Bayesian causal forests (`bart_machine_bcf()`):

```julia
grouped = fit_extended(X, y; linear_covariates = ["age"], random_intercepts = "school")
extended_predictions(grouped, X_new)                  # mean, intervals, the standard deviation of the noise; linear_part(grouped)
aft = fit_extended(X, log.(time); censored = event .== 0); aft_survival(aft, X_new, [1, 2, 5])
class_probabilities(fit_ordinal(X, grade, ["low", "mid", "high"]), X_new)
forest = fit_bcf(X, treatment, y); causal_effects(forest, X_new).cate_mean; model_summary(forest).estimates
```

## Tuning, selection and messages, as in R

| R | Here |
|---|---|
| `k_fold_cv()` | `cross_validate(X, y; grid, folds, loss, prob_rule)`: out-of-fold predictions, R's errors, the folds and `best` |
| `bartMachineCV()` | `fit_cv(X, y; num_trees_cvs, k_cvs, nu_q_cvs, ..., search = :bayesopt, search_budget)`: `model`, `cv_stats`, `folds`, `cv_trials` |
| `var_selection_by_permute_cv()` | `select_variables_cv(X, y; num_folds)`: `best_method`, `important_vars_cv`, `error_by_method`, `folds` |
| `get_var_counts_over_chain(type = "trees")` | `split_counts(model; count_trees = true)`, `inclusion_proportions(model; count_trees = true)` |
| `fit$split_probs`, `fit$split_concentrations` | `split_probabilities(model)`, `split_concentrations(model)` |
| `get_projection_weights(regression_kludge = TRUE)` | `projection_weights(model, X, X_new; regression_kludge = true, y)` |
| `check_assumption_*()` | `check_assumption_homoskedasticity(model, X)`, `check_assumption_independence(model; order, groups, coordinates)`, `check_assumption_error_normality(model)`: a `table` with a row per test, and R's plot as `figure` (not for independence) |
| `summary()`'s list, `tidy()`, `glance()`, `augment()` | `summary_values(model)`, `tidy(model)`, `glance(model)`, `augment(causal, X, treatment)` |
| `verbose = TRUE` | `verbose = true` prints R's messages; R's warnings, such as unknown features of new data, are Julia's (`@warn`). Off by default |

## Indexing

Every index the package takes or returns is from 1, as Julia indexes: posterior samples (`node_table(model; sample = 1)`), the trees, nodes,
daughters and split features of `node_table` (the root of the first tree is tree 1, node 1), the leaf numbers of `leaves`, the rows of
`convergence_diagnostics` (`rows`, `row`, `chains_f`), the fold labels of `cross_validate` (1, ..., k), the subjects of the person-time records
(`record_subject`), `best` of `cross_validate` (a point of the grid), `class` of the diagnostics of a multiclass model and of the predictions of an ordinal one and the positions in the grid of times (`record_time`). `NaN` marks none (the `left` and `split_feature` of a leaf). The depth of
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
