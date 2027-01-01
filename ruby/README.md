# bartmachine for Ruby

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation and partial dependence. The gem is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) for Ruby: the same data, options and seed give the same model, bit for bit, as in R, Python,
JavaScript, MATLAB and the other languages, and a model saved in one is read by all.

```ruby
require "bartmachine"

data = { "age" => [31, 45, 27, 52, 38, 61], "group" => %w[a b a c b c] }
model = BartMachine.bart_machine(data, [4.1, 6.3, 3.2, 8.8, 5.0, 9.9], seed: 1, num_chains: 4)

model.predict({ "age" => [40], "group" => ["a"] })                          # the posterior mean
model.calc_prediction_intervals({ "age" => [40], "group" => ["a"] }, conf_level: 0.9)
model.bart_machine_save("model.bart")                                       # for any language
```

## Installing

    gem install bartmachine

(once the gem is on RubyGems.org). The engine is compiled on installation: a C++17 compiler is needed, and OpenMP if the chains are to run in
parallel (`brew install libomp` on macOS; without it everything runs on one thread, with the same results). Ruby 3.2 or later.

## Documentation

- [The guide](guide/guide.md): a worked regression with intervals and checks of convergence, classification, missing values, variable importance
  and selection, cross-validation, partial dependence, plots, saving models, more than two classes, causal effects, survival, recurrent events and hurdle models, speed
  and how to cite. Its outputs are real: `rake guide` runs it.
- [The vignette](guide/vignette.md): the counterpart of the vignette of the R package, with its data, settings and seeds, section by section, and the
  same numbers as R's (`python3 guide/check_vignette.py` builds it and compares them), with [its theory](guide/vignette_theory.md): the overview of
  BART and the appendix on the Metropolis-Hastings steps, with their formulas.
- The API, with YARD: `rake doc`, then `doc/index.html`.

## What is in it

The functions have the names of R's, with R's arguments.

| | |
|---|---|
| `BartMachine.bart_machine`, `.bart_machine_load`, `.from_bytes` | models, of class `BartMachine::Model` (`bart_machine_load` returns the class of a file's kind) |
| `Model#predict`, `#predict_class`, `#bart_machine_get_posterior`, `#calc_credible_intervals`, `#calc_prediction_intervals`, `#pd_plot`, `#bart_predict_for_test_data` | predictions, partial dependence, the errors for new data |
| `Model#get_sigsqs`, `#get_var_counts_over_chain`, `#get_var_props_over_chain`, `#interaction_counts`, `#convergence`, `#tree_depths`, `#sigsq_record` | what is in a model |
| `Model#summary`, `#to_s` (`puts model`) | R's `summary()` / `print()` of a model, line for line (`inspect` stays one line) |
| `BartMachine.regression_errors`, `.classification_errors`, `.predict_bart_machine_arr`, `.bart_machine_arr` | R's errors, the average of several models, R's `bartMachineArr` |
| `BartMachine.bart_machine_cv` | R's `bartMachineCV()`: the model with the setting that cross-validates best, on a grid or by a search |
| `BartMachine.k_fold_cv`, `.var_selection_by_permute_cv`, `.cov_importance_test`, `.var_selection_by_permute`, `.investigate_var_importance`, `.interaction_investigator`, `.rmse_by_num_trees` | many models |
| `Model#bart_machine_convergence_diagnostics`, `BartMachine.linearity_test`, `.ols_residuals`, `.dummify_data` | R's convergence diagnostics (`puts` prints R's text), linearity test and model matrix |
| `Model#check_assumption_homoskedasticity`, `#check_assumption_independence`, `#check_assumption_error_normality` | R's tests of the assumptions about the noise; the first and the last also have R's plot, `figure` |
| `#check_calibration`, `#check_posterior_predictive`, `#log_predictive_density`, `#check_systematic_error_regions`, `#check_extrapolation`, `#check_survival_predictions`, `#check_causal_assumptions` of every kind of model | R's checks of fitted models: `puts check` prints R's text, `check.table` has the numbers, `figure` or `figures` R's plots |
| `Model#summary_values`, `#tidy`, `#glance`, `CausalModel#tidy`, `#augment`, `BartMachine.bart_machine_build_info` | the numbers of R's `summary()`, and R's `tidy()`, `glance()` and `augment()` |
| `Model#leaves`, `#node_prediction_training_data_indices`, `#get_projection_weights`, `#extract_raw_node_data` | the nodes of the trees and the training rows they hold |
| `BartMachine::Plots`, and `figure` of the results | the plots of the R package, as PNG files or pixels |
| `print_tree_illustrations: true` of the functions that fit | the trees of the new model as PNG files in the working directory, one per posterior sample |
| `BartMachine.bart_machine_multiclass`, `MulticlassModel` | three or more classes (`bart_machine` makes one when y has more than two) |
| `BartMachine.bart_machine_extended`, `.bart_machine_ordinal`, `ExtendedModel` | a linear part, random intercepts, censored and ordinal responses, unequal noise (below) |
| `BartMachine.bart_machine_bcf`, `BcfModel` | Bayesian causal forests |
| `BartMachine.bart_machine_causal`, `.bart_machine_survival`, `.bart_machine_competing_risks`, `.bart_machine_recurrent`, `.bart_machine_hurdle`, `.bart_machine_count` | the models built on the fits (below) |

### Building in the background

With `wait: false`, R's `wait = FALSE`, `bart_machine` and the other functions that build a model, `bart_machine_cv` among them, return a `BartMachineBuild` at once, and the chains run in
the background, on threads of the engine:

```ruby
build = BartMachine.bart_machine(x, y, num_samples: 100_000, seed: 1, num_chains: 4, wait: false)
build.bart_machine_progress.progress                          # also num_samples_completed, time_remaining_estimate, convergence, sampling_error; puts build
build.bart_machine_watch(time_delay_in_seconds: 1) { |now| now.figure.save("build.png") }   # plots the draws of every chain, again and again until they are done
build.bart_machine_stop                                       # enough: use the draws that there are
model = build.bart_machine_wait                               # other Ruby threads run meanwhile
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in there is none, and
`bart_machine_wait` raises. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and
`bart_machine_cv` its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. `bart_machine_wait` returns what
`wait: true` returns, of `bart_machine_cv` a `FitCV`. The convergence and the sampling error are those of models with one forest, or with the parts of `bart_machine_extended` and
`bart_machine_ordinal`; `convergence: false` leaves them out, as they can take a second or two when there are many draws. The same models can be watched: `bart_machine_watch`, R's function of this
name, gives its block the plot of sigma^2, or the number of leaves, of every chain by iteration until the build has ended or the block returns `false`. `time_delay_in_seconds: nil` plots once. It
returns the last progress, with its `figure` and `draws`.

### Stopping, errors and files

Ctrl+C, `Timeout` and `Thread#raise` stop every long call, and other Ruby threads run during it. Errors of the engine are `ArgumentError` with
its message; a `progress` function that returns `false` raises `BartMachine::Interrupted`.

`bart_machine_save(path, version: 1)` writes the layout of bartMachine 2.2 instead of version 2 (compact trees, the default); `bart_machine_load` reads both.

### Tuning, and R's messages

```ruby
tuned = BartMachine.bart_machine_cv(x, y, num_trees_cvs: [50, 200], k_cvs: [2, 3, 5], seed: 1, verbose: true)   # also search: "random", "halving", "bayesopt"; sample_k_cvs, sparse_cvs, heteroskedastic_cvs
tuned.model.predict(x_new)                                    # a model of all rows, like any other
tuned.cv_stats                                                # the settings tried, best first, with their errors

cv = BartMachine.k_fold_cv(x, y, { k: [2, 3, 5] }, seed: 1)
cv.errors["rmse"]                                             # R's errors of the out-of-fold predictions; cv.best is the best point's number
```

For regression, `loss_function: "log_density"` of both chooses by minus the mean log predictive density of the held-out responses, on the scale of y, which judges the whole predictive
distribution, not only its mean; `cv.errors["log_density"]` and `cv.pointwise_log_density` have the densities. `heteroskedastic_cvs: [false, true]` compares models with a constant
variance of the noise with heteroskedastic ones, by that loss unless another is given, and `tuned.model` is an `ExtendedModel` if the latter win.

`verbose: true` (off by default) prints what R prints before a model is built, or of the settings that `bart_machine_cv` tries, to `$stdout`; the predictions and
the variable selection then give R's warnings with `warn`: of columns and levels that the training data did not have, and of too few permutations.

### More than two classes

A response with three or more classes makes a `BartMachine::MulticlassModel`, as R's `bartMachine()` does: `multiclass_method:` `"probit_independent"` (the
default), `"sequential"` (with `class_order:`), `"probit"` (with `reference_class:`) or `"logit"` (multinomial logistic regression). `predict` gives a row of class probabilities per row,
`bart_machine_get_posterior` and `calc_credible_intervals` their draws and intervals, `predict_class` the most probable class. The file holds the labels of the classes.
`investigate_var_importance` is the share of every feature in the splits of each forest, `pd_plot` the probability of every
class along a feature, and `BartMachine.cov_importance_test` takes such a response too (its fits are Brier scores).

```ruby
model = BartMachine.bart_machine(x, species, seed: 1, num_chains: 4)    # species: three or more labels
model.predict(x_new)                                          # [[p_1, p_2, p_3], ...] in the order of model.classes
BartMachine.bart_machine_load("model.bart").predict_class(x_new)          # a saved model keeps the labels
model.investigate_var_importance.mean                                     # the features that the trees split on
model.pd_plot(x, "x1", [0.1, 0.5, 0.9]).figure.save("pd.png")  # a panel per class
BartMachine.cov_importance_test(x, species, "x1", num_permutations: 20, seed: 1).p_value
```

### Causal effects, survival, recurrent events, hurdle models and counts

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
`bart_machine_hurdle()` and `bart_machine_count()`, computed by the same engine: the files they save are those of R's `bart_machine_save()`, in both directions. Each takes
the covariates as `bart_machine` does, every option of `bart_machine` and options of its own; results are Hashes under R's names (a matrix is an Array of rows).

```ruby
causal = BartMachine.bart_machine_causal(x, treatment, y, seed: 1, num_chains: 4) # propensity score estimated by default
causal.estimates                                                         # ATE, ATT, ATC: estimate, sd, lower, upper, n
causal.predict(x_new)["cate_mean"]                                       # individual effects

survival = BartMachine.bart_machine_survival(x, time, event, num_time_points: 20, seed: 1, num_chains: 4)
survival.predict(x_new)["rmst_mean"]                                     # also survival_mean (a row per grid time), median_estimate, ...
survival.bart_machine_hazard_ratio(x_treated, x_control)["mean"]

hurdle = BartMachine.bart_machine_hurdle(x, amount, seed: 1, num_chains: 4)
hurdle.bart_machine_save("hurdle.bart")
BartMachine.bart_machine_load("hurdle.bart").predict(x_new)["prob_zero"]

counts = BartMachine.bart_machine_count(x, claims, exposure: years, family: "negative_binomial", seed: 1, num_chains: 4)
counts.predict(x_new, exposure: 10)                                      # mean, lower, upper, pi_lower, pi_upper, prob_zero of a new count
```

`bart_machine_competing_risks` takes event codes 1, 2, ... (0: censored); `bart_machine_recurrent(x, event_times, end_time)` takes each subject's event times. No
plots are offered for these models yet. The guide has a section on them.

### More than trees: linear parts, groups, censored and ordinal responses, unequal noise, causal forests

R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` / `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` or an ordered factor, and `bart_machine_bcf()`:

```ruby
mixed = BartMachine.bart_machine_extended(x, y, linear_covariates: ["dose"], random_intercepts: "clinic", seed: 1, num_chains: 4)
mixed.predict(x_new)["mean"]                                             # also lower, upper, prediction_lower, prediction_upper, sd_mean
mixed.get_linear_part["beta"]                                                # the draws of the slopes; mixed.trees is the model of the trees
puts mixed.bart_machine_convergence_diagnostics(x)                           # R's text; f(x) has the linear part and the intercepts

q90 = BartMachine.bart_machine(x, y, quantile: 0.9, seed: 1, num_chains: 4)       # the 0.9 quantile of y instead of its mean; no prediction intervals

aft = BartMachine.bart_machine_extended(x, log_time, censored: lost, seed: 1, num_chains: 4)
aft.bart_machine_aft_survival(x_new, [1, 2, 5])["survival_mean"]                      # a row per time

ordinal = BartMachine.bart_machine_ordinal(x, grade, %w[low middle high], seed: 1, num_chains: 4)
ordinal.predict_class(x_new)
ordinal.pd_plot(x, "dose", [0, 1, 2]).figure                            # the partial dependence of every level's probability
BartMachine.bart_machine_cv(x, grade, levels: %w[low middle high], seed: 1).model        # and the others that take levels: (below)

forest = BartMachine.bart_machine_bcf(x, treatment, y, seed: 1, num_chains: 4)    # propensity scores estimated by default
forest.estimates                                                         # ATE, ATT, ATC
forest.bcf_effects(x_new)["cate_mean"]                                   # individual effects
```

With `levels:`, the values of an ordinal response from the lowest to the highest, `k_fold_cv`, `bart_machine_cv`, `cov_importance_test`, `investigate_var_importance`,
`interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv` do what R does with an ordered factor, also with `linear_covariates:` and `random_intercepts:`.
They compare models by the ranked probability score (`"rps"`), which is aware of the order of the levels.

## Indexing

Indexes are from 0, as Ruby's: every index the gem takes or returns (posterior samples, trees, nodes, leaves, features and columns by
number, rows, chains, the folds of `k_fold_cv`). In `extract_raw_node_data` the first tree is 0, the root is node 0 and `split_feature` counts the
columns of `features` from 0; `leaves` gives the same node numbers. `bart_machine_convergence_diagnostics` takes and returns rows (and `chains_f`) from 0,
while its printed text numbers rows from 1, as R's does. `depth` is not an index: it counts from 0 at the root. Event codes (1, 2, ... for the
types of event) are labels, not indexes. So are the numbers of folds and regions in the results of the checks of fitted models, from 1 as in R; "nearest" of
`check_extrapolation` is an index of a row, from 0. `record_time` of the person-time records is from 0 too: the position in the grid `times`, so
`times[record_time]` is the time of a record.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Developing

    bundle install
    bundle exec rake vendor    # copies the engine from the repository into ext/bartmachine/engine
    bundle exec rake test      # compiles and runs the tests, the reference models of ../bindings/reference included
    bundle exec rake guide doc

[TESTED.md](TESTED.md) says what was run, and where. The gem's version is its own; `BartMachine.engine_version` is that of the engine.

## Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

MIT license. The compiled engine contains parts of Eigen (MPL 2.0), Boost (BSL 1.0) and xoshiro (public domain): see
`ext/bartmachine/engine/LICENSES`.
