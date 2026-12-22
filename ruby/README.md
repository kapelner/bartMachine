# bartmachine for Ruby

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation and partial dependence. The gem is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) for Ruby: the same data, options and seed give the same model, bit for bit, as in R, Python,
JavaScript, MATLAB and the other languages, and a model saved in one is read by all.

```ruby
require "bartmachine"

data = { "age" => [31, 45, 27, 52, 38, 61], "group" => %w[a b a c b c] }
model = BartMachine.fit(data, [4.1, 6.3, 3.2, 8.8, 5.0, 9.9], seed: 1, num_chains: 4)

model.predict({ "age" => [40], "group" => ["a"] })                          # the posterior mean
model.prediction_intervals({ "age" => [40], "group" => ["a"] }, conf_level: 0.9)
model.save("model.bart")                                                    # for any language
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

| | |
|---|---|
| `BartMachine.fit`, `.load`, `.from_bytes` | models, of class `BartMachine::Model` (`load` returns the class of a file's kind) |
| `Model#predict`, `#predict_class`, `#posterior`, `#credible_intervals`, `#prediction_intervals`, `#partial_dependence` | predictions |
| `Model#sigsqs`, `#split_counts`, `#inclusion_proportions`, `#interaction_counts`, `#convergence`, `#tree_depths`, `#sigsq_record` | what is in a model |
| `Model#summary`, `#to_s` (`puts model`) | R's `summary()` / `print()` of a model, line for line (`inspect` stays one line) |
| `BartMachine.regression_errors`, `.classification_errors`, `.average_prediction`, `.fit_array` | R's errors, the average of several models, R's `bartMachineArr` |
| `BartMachine.fit_cv` | R's `bartMachineCV()`: the model with the setting that cross-validates best, on a grid or by a search |
| `BartMachine.cross_validate`, `.select_variables_cv`, `.permutation_test`, `.select_variables`, `.var_importance`, `.interactions`, `.rmse_by_num_trees` | many models |
| `Model#convergence_diagnostics`, `BartMachine.linearity_test`, `.ols_residuals`, `.model_matrix` | R's convergence diagnostics (`puts` prints R's text), linearity test and model matrix |
| `Model#check_assumption_homoskedasticity`, `#check_assumption_independence`, `#check_assumption_error_normality` | R's tests of the assumptions about the noise; the first and the last also have R's plot, `figure` |
| `Model#summary_values`, `#tidy`, `#glance`, `CausalModel#tidy`, `#augment`, `BartMachine.build_info` | the numbers of R's `summary()`, and R's `tidy()`, `glance()` and `augment()` |
| `Model#leaves`, `#same_leaf`, `#projection_weights`, `#node_table` | the nodes of the trees and the training rows they hold |
| `BartMachine::Plots`, and `figure` of the results | the plots of the R package, as PNG files or pixels |
| `BartMachine.fit_multiclass`, `MulticlassModel` | three or more classes (`fit` makes one when y has more than two) |
| `BartMachine.fit_extended`, `.fit_ordinal`, `ExtendedModel` | a linear part, random intercepts, censored and ordinal responses, unequal noise (below) |
| `BartMachine.fit_bcf`, `BcfModel` | Bayesian causal forests |
| `BartMachine.fit_causal`, `.fit_survival`, `.fit_competing_risks`, `.fit_recurrent`, `.fit_hurdle` | the models built on the fits (below) |

Ctrl+C, `Timeout` and `Thread#raise` stop every long call, and other Ruby threads run during it. Errors of the engine are `ArgumentError` with
its message; a `progress` function that returns `false` raises `BartMachine::Interrupted`.

`save(path, version: 1)` writes the layout of bartMachine 2.2 instead of version 2 (compact trees, the default); `load` reads both.

### Tuning, and R's messages

```ruby
tuned = BartMachine.fit_cv(x, y, num_trees_cvs: [50, 200], k_cvs: [2, 3, 5], seed: 1, verbose: true)   # also search: "random", "halving", "bayesopt"
tuned.model.predict(x_new)                                    # a model of all rows, like any other
tuned.cv_stats                                                # the settings tried, best first, with their errors

cv = BartMachine.cross_validate(x, y, { k: [2, 3, 5] }, seed: 1)
cv.errors["rmse"]                                             # R's errors of the out-of-fold predictions; cv.best is the best point's number
```

`verbose: true` (off by default) prints what R prints before a model is built, or of the settings that `fit_cv` tries, to `$stdout`; the predictions and
the variable selection then give R's warnings with `warn`: of columns and levels that the training data did not have, and of too few permutations.

### More than two classes

A response with three or more classes makes a `BartMachine::MulticlassModel`, as R's `bartMachine()` does: `method:` `"probit_independent"` (the
default), `"sequential"` (with `class_order:`) or `"probit"` (with `reference_class:`). `predict` gives a row of class probabilities per row,
`posterior` and `credible_intervals` their draws and intervals, `predict_class` the most probable class. The file holds the labels of the classes.
`var_importance` is the share of every feature in the splits of each forest, `partial_dependence` (drawn by `Plots.partial_dependence`) the probability of every
class along a feature, and `BartMachine.permutation_test` takes such a response too (its fits are Brier scores).

```ruby
model = BartMachine.fit(x, species, seed: 1, num_chains: 4)    # species: three or more labels
model.predict(x_new)                                          # [[p_1, p_2, p_3], ...] in the order of model.classes
BartMachine.load("model.bart").predict_class(x_new)          # a saved model keeps the labels
model.var_importance.mean                                     # the features that the trees split on
BartMachine::Plots.partial_dependence(model, x, "x1", [0.1, 0.5, 0.9]).save("pd.png")  # a panel per class
BartMachine.permutation_test(x, species, "x1", num_permutations: 20, seed: 1).p_value
```

### Causal effects, survival, recurrent events and hurdle models

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()` and
`bart_machine_hurdle()`, computed by the same engine: the files they save are those of R's `bart_machine_save()`, in both directions. Each takes
the covariates as `fit` does, every option of `fit` and options of its own; results are Hashes under R's names (a matrix is an Array of rows).

```ruby
causal = BartMachine.fit_causal(x, treatment, y, seed: 1, num_chains: 4) # propensity score estimated by default
causal.estimates                                                         # ATE, ATT, ATC: estimate, sd, lower, upper, n
causal.predict(x_new)["cate_mean"]                                       # individual effects

survival = BartMachine.fit_survival(x, time, event, num_time_points: 20, seed: 1, num_chains: 4)
survival.predict(x_new)["rmst_mean"]                                     # also survival_mean (a row per grid time), median_estimate, ...
survival.hazard_ratio(x_treated, x_control)["mean"]

hurdle = BartMachine.fit_hurdle(x, amount, seed: 1, num_chains: 4)
hurdle.save("hurdle.bart")
BartMachine.load("hurdle.bart").predict(x_new)["prob_zero"]
```

`fit_competing_risks` takes event codes 1, 2, ... (0: censored); `fit_recurrent(x, event_times, end_time)` takes each subject's event times. No
plots are offered for these models yet. The guide has a section on them.

### More than trees: linear parts, groups, censored and ordinal responses, unequal noise, causal forests

R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` / `y_upper`, `heteroskedastic` or an ordered factor, and `bart_machine_bcf()`:

```ruby
mixed = BartMachine.fit_extended(x, y, linear_covariates: ["dose"], random_intercepts: "clinic", seed: 1, num_chains: 4)
mixed.predict(x_new)["mean"]                                             # also lower, upper, prediction_lower, prediction_upper, sd_mean
mixed.linear_part["beta"]                                                # the draws of the slopes; mixed.trees is the model of the trees

aft = BartMachine.fit_extended(x, log_time, censored: lost, seed: 1, num_chains: 4)
aft.aft_survival(x_new, [1, 2, 5])["survival_mean"]                      # a row per time

ordinal = BartMachine.fit_ordinal(x, grade, %w[low middle high], seed: 1, num_chains: 4)
ordinal.predict_class(x_new)

forest = BartMachine.fit_bcf(x, treatment, y, seed: 1, num_chains: 4)    # propensity scores estimated by default
forest.estimates                                                         # ATE, ATT, ATC
forest.predict(x_new)["cate_mean"]                                       # individual effects
```

## Indexing

Indexes are from 0, as Ruby's: every index the gem takes or returns (posterior samples, trees, nodes, leaves, features and columns by
number, rows, chains, the folds of `cross_validate`). In `node_table` the first tree is 0, the root is node 0 and `split_feature` counts the
columns of `features` from 0; `leaves` gives the same node numbers. `convergence_diagnostics` takes and returns rows (and `chains_f`) from 0,
while its printed text numbers rows from 1, as R's does. `depth` is not an index: it counts from 0 at the root. Event codes (1, 2, ... for the
types of event) are labels, not indexes. `record_time` of the person-time records is from 0 too: the position in the grid `times`, so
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
