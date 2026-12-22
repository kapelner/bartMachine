# bartmachine for Python

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation and partial dependence. The package is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) behind NumPy: the same data, options and seed give the same model, bit for bit, as in R,
JavaScript, Ruby, MATLAB and the other languages, and a model saved in one is read by all.

```python
import bartmachine

model = bartmachine.fit(X, y, seed=1, num_chains=4)       # X: an array, a DataFrame or a dict of columns
model.predict(X_new)                                      # the posterior mean
model.prediction_intervals(X_new, conf_level=0.9)           # for new responses
model.credible_intervals(X_new)                           # for the regression function
model.plot_convergence_diagnostics()                      # with matplotlib
model.save("model.bart")                                  # for any language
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
| `fit`, `load`, `from_bytes` | models, of class `BartMachine` (`load` returns the class of a file's kind) |
| `predict`, `predict_class`, `posterior`, `credible_intervals`, `prediction_intervals`, `partial_dependence` | predictions |
| `sigsqs`, `split_counts`, `inclusion_proportions` (both also by trees, `count_trees=True`), `interaction_counts`, `convergence`, `tree_depths`, `sigsq_record` | what is in a model |
| `split_probabilities`, `split_concentrations` | the split probabilities of the sparse prior and the draws of their concentration |
| `summary()`, `print(model)` | R's `summary()` / `print()` of a model, line for line (`repr` stays one line) |
| `regression_errors`, `classification_errors`, `average_prediction`, `fit_array` | R's errors, the average of several models, R's `bartMachineArr` |
| `fit_cv` | R's `bartMachineCV()`: the model with the best hyperparameters, over a grid or by a random, halving or Bayesian search |
| `select_variables_cv` | R's `var_selection_by_permute_cv()` |
| `cross_validate`, `permutation_test` (with `stop_alpha`), `linearity_test`, `select_variables`, `var_importance`, `interactions`, `rmse_by_num_trees` | many models |
| `convergence_diagnostics` | R's `bart_machine_convergence_diagnostics()`, printed as R prints it |
| `leaves`, `same_leaf`, `projection_weights`, `node_table`, `model_matrix`, `ols_residuals` | the nodes of the trees and the data the trees see (R's `extract_raw_node_data()`, `get_projection_weights()`, `dummify_data()`, ...) |
| `plot_...` methods, `bartmachine.plots`, `Figure` | the plots of the R package, with matplotlib or as PNG files without it |
| `bartmachine.sklearn.BartRegressor`, `BartClassifier` | estimators for scikit-learn |
| `fit_multiclass`, `MulticlassModel` | three or more classes (`fit` makes one when y has more than two) |
| `fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent`, `fit_hurdle` | the models built on the fits (below) |

The options of a model have the engine's defaults (`bartmachine.default_options()`). Python's global lock is released while the engine works,
Ctrl+C stops every long call, models can be pickled, and the package has type hints.

`save(path, version=1)` writes the layout of bartMachine 2.2 instead of version 2 (compact trees, the default); `load` reads both.

### Choosing hyperparameters

`fit_cv` is R's `bartMachineCV()`: it tries settings by cross-validation and builds the model of all rows with the best one. `cross_validate` is R's
`k_fold_cv()` at every point of a grid: the out-of-fold predictions, their errors under R's names, the folds and the best point.

```python
cv = bartmachine.fit_cv(X, y, k_cvs=[2, 3, 5], num_trees_cvs=[50, 200], seed=1, num_chains=4)   # also nu_q_cvs, alpha_cvs, num_cuts_cvs
cv.model.predict(X_new)                                                    # a model like any other
pd.DataFrame(cv.cv_stats)                                                  # the settings tried, best first
bartmachine.fit_cv(X, y, search="halving", search_budget=8, seed=1).cv_trials   # or "random", "bayesopt": a search between the values
```

### Messages

`verbose=True` prints what R's `verbose = TRUE` prints before a model is built (`fit`, `fit_multiclass`, `fit_array`, `fit_cv`), and gives R's warnings
as Python's: of columns and levels in new data that the training data did not have (all predictions), and of too few permutations
(`select_variables`, `select_variables_cv`). It is off by default. The models of the next sections print nothing when they are fitted, as in R.

### More than two classes

A response with three or more classes makes a `MulticlassModel`, as R's `bartMachine()` does: `method` `"probit_independent"` (the default),
`"sequential"` (with `class_order`) or `"probit"` (with `reference_class`). `predict` gives rows x classes of probabilities, `posterior` and
`credible_intervals` their draws and intervals, `predict_class` the most probable class. The file holds the labels of the classes.

```python
model = bartmachine.fit(X, species, seed=1, num_chains=4)      # species: three or more labels
model.predict(X_new)                                         # rows x classes, in the order of model.classes
bartmachine.load("model.bart").predict_class(X_new)         # a saved model keeps the labels
```

### Causal effects, survival, recurrent events and hurdle models

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()` and
`bart_machine_hurdle()`, computed by the same engine: the files they save are those of R's `bart_machine_save()`, in both directions. Each takes
the covariates as `fit` does, every option of `fit` and options of its own; results are dicts of NumPy arrays under R's names.

```python
causal = bartmachine.fit_causal(X, treatment, y, seed=1, num_chains=4)     # propensity score estimated by default
causal.estimates                                                           # ATE, ATT, ATC: estimate, sd, lower, upper, n
causal.predict(X_new)["cate_mean"]                                         # individual effects

survival = bartmachine.fit_survival(X, time, event, num_time_points=20, seed=1, num_chains=4)
curves = survival.predict(X_new)                                           # survival_mean (times x rows), rmst_mean, median_estimate, ...
survival.hazard_ratio(X_new.assign(dose=1), X_new.assign(dose=0))["mean"]

hurdle = bartmachine.fit_hurdle(X, amount, seed=1, num_chains=4)
hurdle.save("hurdle.bart"); bartmachine.load("hurdle.bart").predict(X_new)["prob_zero"]
```

`fit_competing_risks` takes event codes 1, 2, ... (0: censored); `fit_recurrent(X, event_times, end_time)` takes each subject's event times. No
plots are offered for these models yet.

## Indexing

Indexes are from 0, as Python's: every index the package takes or returns (posterior samples, trees, nodes, leaves, features and columns by
number, rows, chains, folds, the `best` point of `cross_validate`). In `node_table` the first tree is 0, the root is node 0 and `split_feature` counts the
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

MIT license. The compiled engine contains parts of Eigen (MPL 2.0), Boost (BSL 1.0) and xoshiro (public domain): see `engine/LICENSES`.
