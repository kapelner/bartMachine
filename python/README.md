# bartmachine for Python

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation and partial dependence. The package is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) behind NumPy: the same data, options and seed give the same model, bit for bit, as in R,
JavaScript, Ruby, MATLAB and the other languages, and a model saved in one is read by all.

```python
import bartmachine

model = bartmachine.bart_machine(X, y, seed=1, num_chains=4)       # X: an array, a DataFrame or a dict of columns
model.predict(X_new)                                      # the posterior mean
model.calc_prediction_intervals(X_new, conf_level=0.9)           # for new responses
model.calc_credible_intervals(X_new)                           # for the regression function
model.plot_convergence_diagnostics()                      # with matplotlib
model.bart_machine_save("model.bart")                                  # for any language
```

With scikit-learn:

```python
from bartmachine.sklearn import BartRegressor, BartClassifier

BartRegressor(num_trees=100, random_state=1, n_jobs=4).fit(X, y).predict(X_new)
```

## Installing

```
pip install bartmachine                              # once the package is on PyPI
pip install "bartmachine[pandas,sklearn]" matplotlib   # what it uses if it is there
```

Python 3.11 or later; NumPy is the only requirement. From a checkout of the repository, with a C++17 compiler and CMake:

```
python3 bindings/vendor.py python/engine
pip install ./python
```

## Documentation

- [The guide](docs/guide.ipynb), a notebook that was run: a worked regression with intervals and checks of convergence, classification, missing
  values and factors, variable importance and selection, partial dependence, cross-validation, scikit-learn, saving models and sharing them with
  other languages, more than two classes, causal effects, survival, recurrent events and hurdle models, speed and threads, and how to cite.
- [The vignette](docs/vignette.ipynb), the counterpart of the R package's vignette, with its sections, data, seeds and numbers (and its theory of
  BART); `python docs/check_vignette.py` runs it and compares every number with R's.
- The reference, with Sphinx: `pip install "./python[docs]"`, then `sphinx-build -W -b html python/docs python/docs/_build/html`.

## What is in it

| | |
|---|---|
| `bart_machine`, `bart_machine_load`, `from_bytes` | models, of class `BartMachine` (`bart_machine_load` returns the class of a file's kind) |
| `predict`, `predict_class`, `bart_machine_get_posterior`, `calc_credible_intervals`, `calc_prediction_intervals`, `bart_predict_for_test_data` (with the errors), `pd_plot` | predictions |
| `get_sigsqs`, `get_var_counts_over_chain`, `get_var_props_over_chain` (both also by trees, `type="trees"`), `interaction_counts`, `convergence`, `tree_depths`, `sigsq_record` | what is in a model |
| `split_probabilities`, `split_concentrations` | the split probabilities of the sparse prior and the draws of their concentration |
| `summary()`, `print(model)` | R's `summary()` / `print()` of a model, line for line (`repr` stays one line) |
| `regression_errors`, `classification_errors`, `predict_bart_machine_arr`, `bart_machine_arr` | R's errors, the average of several models, R's `bartMachineArr` |
| `wait=False` of the functions that fit, `BartMachineBuild` with `bart_machine_progress`, `bart_machine_watch`, `bart_machine_stop`, `bart_machine_wait` | models built in the background (below) |
| `bart_machine_cv` | R's `bartMachineCV()`: the model with the best hyperparameters, over a grid or by a random, halving or Bayesian search |
| `var_selection_by_permute_cv` | which rule of variable selection predicts best, and what it selects |
| `k_fold_cv`, `cov_importance_test` (with `stop_alpha`), `linearity_test`, `var_selection_by_permute`, `investigate_var_importance`, `interaction_investigator`, `rmse_by_num_trees` | many models |
| `bart_machine_convergence_diagnostics` | the diagnostics of the chains, printed as R prints it |
| `check_assumption_homoskedasticity`, `check_assumption_independence`, `check_assumption_error_normality` | R's `check_assumption_*()`: tests of the assumptions about the noise; the first and the last also draw R's plot (`plot=False`: not) |
| `check_calibration`, `log_predictive_density`, `check_posterior_predictive`, `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions`, `check_extrapolation` | R's checks of fitted models, methods of every kind of model: tables, R's text (`print`) and R's plots, in a `ModelCheck` |
| `summary_values`, `tidy`, `glance`, `CausalModel.tidy`, `CausalModel.augment`, `bart_machine_build_info` | the numbers of R's `summary()`, and R's `tidy()`, `glance()`, `augment()` |
| `leaves`, `node_prediction_training_data_indices`, `get_projection_weights`, `extract_raw_node_data`, `dummify_data`, `ols_residuals` | the nodes of the trees and the data the trees see (R's functions of these names) |
| `plot_...` methods, `bartmachine.plots`, `Figure` | the plots of the R package, with matplotlib or as PNG files without it |
| `print_tree_illustrations=True` of the functions that fit | the trees of the new model as PNG files in the working directory, one per posterior sample |
| `bartmachine.sklearn.BartRegressor`, `BartClassifier` | estimators for scikit-learn |
| `bart_machine_multiclass`, `MulticlassModel` | three or more classes (`bart_machine` makes one when y has more than two) |
| `bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent`, `bart_machine_hurdle`, `bart_machine_count` | the models built on the fits (below) |
| `bart_machine_extended`, `bart_machine_ordinal`, `ExtendedModel` | a linear part, random intercepts, censored and ordinal responses, noise that varies (below; `bart_machine` makes them too) |
| `bart_machine_bcf`, `BcfModel` | Bayesian causal forests, R's `bart_machine_bcf()` (below) |

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

The options of a model have the engine's defaults (`bartmachine.default_options()`, where 0 in `num_samples` and `num_chains` and -1 in `sparse` and `sample_k` mean that the kind of model decides; see `Options`). Python's global lock is released while the engine works,
Ctrl+C stops every long call, models can be pickled, and the package has type hints.

`bart_machine_save(path, version=1)` writes the layout of bartMachine 2.2 instead of version 2 (compact trees, the default); `bart_machine_load` reads both.

### Choosing hyperparameters

`bart_machine_cv` is R's `bartMachineCV()`: it tries settings by cross-validation and builds the model of all rows with the best one. `k_fold_cv` is R's,
at every point of a grid: the out-of-fold predictions, their errors under R's names, the folds and the best point.

```python
cv = bartmachine.bart_machine_cv(X, y, k_cvs=[2, 3, 5], num_trees_cvs=[50, 200], seed=1, num_chains=4)   # also nu_q_cvs, alpha_cvs, num_cuts_cvs, sample_k_cvs, sparse_cvs, heteroskedastic_cvs
cv.model.predict(X_new)                                                    # a model like any other
pd.DataFrame(cv.cv_stats)                                                  # the settings tried, best first
bartmachine.bart_machine_cv(X, y, search="halving", search_budget=8, seed=1).cv_trials   # or "random", "bayesopt": a search between the values
```

### Building in the background

With `wait=False`, `bart_machine` and the other functions that build a model, `bart_machine_cv` among them, return a `BartMachineBuild` at once and the chains run in the background, on threads
of the engine, while Python is free. Its `bart_machine_wait` returns what `wait=True` returns, a model or, for `bart_machine_cv`, a `CvFit`, which with a `seed` is the one that `wait=True` gives.

```python
build = bartmachine.bart_machine(X, y, num_samples=100_000, seed=1, num_chains=4, wait=False)
build.bart_machine_progress().progress                                     # also iterations, num_samples_completed, time_remaining_estimate, convergence, sampling_error; print(build)
build.bart_machine_watch(time_delay_in_seconds=1)                          # plots the draws of the chains until they are done; Ctrl+C ends the watching only
build.bart_machine_stop()                                                  # enough: use the draws that there are
model = build.bart_machine_wait()
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its `num_samples` and chains gives. Stopped in the burn-in, it has
none, and `bart_machine_wait` raises. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and
`bart_machine_cv` its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. A build ends when nothing refers to
it any more. The convergence and the sampling error are those of models with one forest, or with the parts of `bart_machine_extended` and `bart_machine_ordinal`. Unlike a stop, a `progress` function that returns `False` gives a fit up.

### Messages

`verbose=True` prints what R's `verbose = TRUE` prints before a model is built (`bart_machine`, `bart_machine_multiclass`, `bart_machine_arr`, `bart_machine_cv`), and gives R's warnings
as Python's: of columns and levels in new data that the training data did not have (all predictions), and of too few permutations
(`var_selection_by_permute`, `var_selection_by_permute_cv`). It is off by default. `bart_machine_cv` prints the settings, the chosen one and then the lines of the final model.
Of the next sections, only the models of more than two classes print something when they are fitted; the predictions of all warn.

### More than two classes

A response with three or more classes makes a `MulticlassModel`, as R's `bartMachine()` does: `multiclass_method` `"probit_independent"` (the default),
`"sequential"` (with `class_order`), `"probit"` (with `reference_class`) or `"logit"` (multinomial logistic regression, Murray 2021). `predict` gives rows x classes of probabilities, `bart_machine_get_posterior` and
`calc_credible_intervals` their draws and intervals, `predict_class` the most probable class. The file holds the labels of the classes. `investigate_var_importance()`
is the share of every feature in the splits of each forest, `pd_plot` gives and draws the probability of every class along a
feature, and `cov_importance_test` takes such a response too (its fits are Brier scores).

```python
model = bartmachine.bart_machine(X, species, seed=1, num_chains=4)      # species: three or more labels
model.predict(X_new)                                         # rows x classes, in the order of model.classes
bartmachine.bart_machine_load("model.bart").predict_class(X_new)         # a saved model keeps the labels
model.investigate_var_importance().plot()                                # the features that the trees split on
model.pd_plot(X, "x1", [0.1, 0.5, 0.9])                      # a panel per class
bartmachine.cov_importance_test(X, species, "x1", num_permutations=20, seed=1).p_value
```

### Causal effects, survival, recurrent events, hurdle models and counts

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
`bart_machine_hurdle()` and `bart_machine_count()`, computed by the same engine: the files they save are those of R's `bart_machine_save()`, in both directions. Each takes
the covariates as `bart_machine` does, every option of `bart_machine` and options of its own; results are dicts of NumPy arrays under R's names.

```python
causal = bartmachine.bart_machine_causal(X, treatment, y, seed=1, num_chains=4)     # propensity score estimated by default
causal.estimates                                                           # ATE, ATT, ATC: estimate, sd, lower, upper, n
causal.predict(X_new)["cate_mean"]                                         # individual effects

survival = bartmachine.bart_machine_survival(X, time, event, num_time_points=20, seed=1, num_chains=4)
curves = survival.predict(X_new)                                           # survival_mean (times x rows), rmst_mean, median_estimate, ...
survival.bart_machine_hazard_ratio(X_new.assign(dose=1), X_new.assign(dose=0))["mean"]

hurdle = bartmachine.bart_machine_hurdle(X, amount, seed=1, num_chains=4)
hurdle.bart_machine_save("hurdle.bart"); bartmachine.bart_machine_load("hurdle.bart").predict(X_new)["prob_zero"]

counts = bartmachine.bart_machine_count(X, claims, exposure=years, family="negative_binomial", seed=1, num_chains=4)
counts.predict(X_new, exposure=10)                                         # mean, lower, upper, pi_lower, pi_upper, prob_zero of a new count
```

A covariate of numbers with the name of a column that the model adds, such as `time`, is called `x_time` in the trees, with a warning; new data keep the name.

`bart_machine_competing_risks` takes event codes 1, 2, ... (0: censored); `bart_machine_recurrent(X, event_times, end_time)` takes each subject's event times. No
plots are offered for these models yet.

### Linear parts, groups, censored and ordinal responses, noise that varies

The additions to the sampler of R's `bartMachine()`, as options of `bart_machine` or with `bart_machine_extended`; they can be combined, but censoring and heteroskedastic
noise need a regression. An ordered pandas categorical with three or more categories makes an ordinal model; `bart_machine_ordinal` takes the levels instead.

```python
model = bartmachine.bart_machine(X, y, linear_covariates=["dose"], random_intercepts="school", seed=1, num_chains=4)
model.get_linear_part()["beta"]                                                # draws x linear covariates; also random_intercepts, tau_sq
model.predict(X_new)                                                       # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
bartmachine.bart_machine(X, y, heteroskedastic=True, seed=1).predict(X_new)["sd_mean"]          # the noise's standard deviation; its draws: bart_machine_get_sd_posterior

aft = bartmachine.bart_machine(X, np.log(time), censored=event == 0, seed=1)        # or y_upper: the response lies between y and y_upper
aft.bart_machine_aft_survival(X_new, [1, 2, 5])["survival_mean"]                        # times x rows

ordinal = bartmachine.bart_machine_ordinal(X, grade, ["low", "mid", "high"], seed=1)   # ordinal_link="cloglog" for the other link
ordinal.predict(X_new)["class_probs"]; ordinal.predict_class(X_new); ordinal.get_cutpoints()
ordinal.pd_plot(X, "age", [30, 50, 70]).averages                                       # values x draws x levels, with the plot
tuned = bartmachine.bart_machine_cv(X, grade, levels=["low", "mid", "high"], seed=1).model
bartmachine.cov_importance_test(X, grade, "age", levels=["low", "mid", "high"], seed=1).p_value
```

With `levels` (or an ordered pandas categorical) `k_fold_cv`, `bart_machine_cv`, `cov_importance_test`, `investigate_var_importance`, `interaction_investigator`,
`var_selection_by_permute` and `var_selection_by_permute_cv` do what R does with an ordered factor; `ordinal_link`, `linear_covariates` and `random_intercepts` are options of the
models. They compare models by the ranked probability score, `loss_function="rps"`, which is aware of the order of the levels.

`model.bart_machine_convergence_diagnostics(X)` checks the chains as R does, f(x) with the linear part and the intercepts. `model.trees` is the forest as a `BartMachine`, for what is
asked about trees (split counts, inclusion proportions).

### A quantile instead of the mean

`quantile=0.9` models the 0.9 quantile of y instead of its mean (quantile BART), alone or with `linear_covariates` and `random_intercepts`; `k` is then 5 unless you give it. There
are credible but no prediction intervals: for an interval of a new y, fit a model for each end. `bart_predict_for_test_data` and `k_fold_cv` give the check loss.

```python
model = bartmachine.bart_machine(X, y, quantile=0.9, seed=1, num_chains=4)
model.predict(X_new)                                                       # mean: the quantile; lower, upper
```

### Errors that are not normal

`nonparametric_errors=True` models the errors of a regression by a Dirichlet-process mixture of normals, so they may be skewed, have several modes or heavy tails, with
the same distribution at every x. The prediction intervals are those of the mixture. It goes with `linear_covariates` only; `error_prior` sets R's parts of the prior.

```python
model = bartmachine.bart_machine(X, y, nonparametric_errors=True, seed=1, num_chains=4)  # error_prior={"nu": 3, "q": 0.9}
model.predict(X_new)                                                       # mean: E(y | x); prediction_lower, prediction_upper
errors = model.get_error_density()                                         # grid, density, intervals, num_clusters, ...
```

### Bayesian causal forests

`bart_machine_bcf`, as in R: the effect of a binary treatment has a forest of its own. Its defaults are R's of this model (200 and 50 trees, 500
iterations of burn-in), and the propensity scores are estimated if they are not given. Missing values of the covariates, also of new rows, are predicted from the other
covariates; with `impute=False` they are an error.

```python
bcf = bartmachine.bart_machine_bcf(X, treatment, y, seed=1, num_chains=4)           # or propensity=scores
bcf.estimates                                                              # ATE, ATT, ATC, as of bart_machine_causal
bcf.bcf_effects(X_new)["cate_mean"]                                            # individual effects (with propensity=, if the scores were given)
```

## Indexing

Indexes are from 0, as Python's: every index the package takes or returns (posterior samples, trees, nodes, leaves, features and columns by
number, rows, chains, folds, the `best` point of `k_fold_cv`). In `extract_raw_node_data` the first tree is 0, the root is node 0 and `split_feature` counts the
columns of `features` from 0; `leaves` gives the same node numbers. `bart_machine_convergence_diagnostics` takes and returns rows (and `chains_f`) from 0,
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

```
python3 bindings/vendor.py python/engine
pip install -e "./python[test,docs]"     # or: pip install --no-build-isolation ./python
pytest python/tests                      # the reference models of bindings/reference included
python python/docs/make_guide_notebook.py python/docs/guide.ipynb   # the guide, without outputs; then:
jupyter nbconvert --to notebook --execute --inplace python/docs/guide.ipynb
mypy --config-file python/pyproject.toml python/src/bartmachine
```

[TESTED.md](TESTED.md) says what was run, and where. The package's version is its own; `bartmachine.engine_version()` is that of the engine.

## Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

MIT license. The compiled engine contains parts of Boost (BSL 1.0) and xoshiro (public domain): see `engine/LICENSES`.
