"""Writes python/docs/guide.ipynb without outputs; nbconvert then runs it in place:

    python python/docs/make_guide_notebook.py python/docs/guide.ipynb
    jupyter nbconvert --to notebook --execute --inplace python/docs/guide.ipynb
"""
import json
import sys

cells = []


def md(text):
    cells.append({"cell_type": "markdown", "metadata": {}, "source": text.strip("\n")})


def code(text):
    cells.append({"cell_type": "code", "metadata": {}, "execution_count": None, "outputs": [], "source": text.strip("\n")})


md("""
# A guide to bartmachine

This notebook is the long document of the Python package, the counterpart of the vignette of the R package bartMachine. Every cell was run when the
documentation was built, so the outputs are real. The fits are small so that the notebook runs in under a minute on one processor.

## What BART is

Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus noise,
$y = \\sum_{t=1}^m T_t(x) + \\varepsilon$ with $\\varepsilon \\sim N(0, \\sigma^2)$. A prior keeps every tree small, so each explains a little, and a
Markov chain Monte Carlo sampler draws trees and $\\sigma^2$ from their posterior distribution. The result is not one fitted function but many draws of
it. Their average is the prediction, and their spread says how sure the model is: credible intervals for the regression function and prediction
intervals for new observations come with the fit and need no further assumptions. For a two-class response the same trees model the probit of the
probability of one class.

`bartmachine` puts the C++ engine of the R package bartMachine (Kapelner and Bleich 2016) behind NumPy. The engine is the same in every language it is
offered in: the same data, options and seed give the same model, bit for bit, in R, Python, JavaScript, Ruby, MATLAB and the others.

## Installing

The package needs only NumPy. pandas, scikit-learn and matplotlib are used if they are there: for data frames, for the estimators of
`bartmachine.sklearn`, and for the `plot_...` methods.

```
pip install bartmachine                      # once the package is on PyPI
pip install "bartmachine[pandas,sklearn]" matplotlib
```

From a checkout of the repository, with a C++17 compiler and CMake:

```
python3 bindings/vendor.py python/engine     # copies the engine's sources into the package
pip install ./python
```
""")

code("""
import numpy as np
import pandas as pd
import matplotlib
matplotlib.rcParams["figure.dpi"] = 80

import bartmachine

bartmachine.__version__, bartmachine.engine_version()
""")

md("""
## A regression

The data are Friedman's (1991): five predictors matter, in a way that no linear model finds, and five do not.
""")

code("""
rng = np.random.default_rng(1)
n = 300
X = pd.DataFrame(rng.uniform(size=(n, 10)), columns=[f"x{j}" for j in range(1, 11)])
f = 10 * np.sin(np.pi * X.x1 * X.x2) + 20 * (X.x3 - 0.5) ** 2 + 10 * X.x4 + 5 * X.x5
y = f + rng.normal(size=n)

train, test = np.arange(n) < 200, np.arange(n) >= 200
model = bartmachine.bart_machine(X[train], y[train], seed=1, num_chains=4, num_threads=2)
print(model)   # R's print(model): its summary, from the engine (also model.summary()); repr(model) is one line
""")

md("""
`seed` and `num_chains` together make the model reproducible: the same on every machine and for any number of threads. Without `num_chains` there is
one chain per thread, so the model would depend on the machine. The options and their defaults, which are the engine's:
""")

code("bartmachine.default_options()")

md("""
`predict` gives the posterior mean. A model takes new data as a DataFrame or a dict with the training columns by name, in any order, or as a matrix
with the same columns in the same order.
""")

code("""
y_hat = model.predict(X[test])
rmse = bartmachine.regression_errors(y[test], y_hat)["rmse"]   # also L1_err, L2_err and PseudoRsq, as R computes them
print(f"RMSE on the held-out rows: {rmse:.2f} (the noise has standard deviation 1; a constant prediction gives {y[test].std():.2f})")
""")

md("""
### Intervals

A **credible interval** is for the regression function $f(x)$, a **prediction interval** for a new response at $x$, which also has the noise. The
prediction intervals are the exact quantiles of the posterior predictive distribution.
""")

code("""
credible = model.calc_credible_intervals(X[test], conf_level=0.95)
prediction = model.calc_prediction_intervals(X[test], conf_level=0.95)
print("first rows: f, its credible interval, y, its prediction interval")
print(np.column_stack([f[test], credible, y[test], prediction])[:4].round(2))
print(f"credible intervals that hold f:   {np.mean((credible[:, 0] <= f[test]) & (f[test] <= credible[:, 1])):.0%}")
print(f"prediction intervals that hold y: {np.mean((prediction[:, 0] <= y[test]) & (y[test] <= prediction[:, 1])):.0%}")
""")

md("""
The draws themselves are there too, a row per observation, for any other summary:
""")

code("""
draws = model.bart_machine_get_posterior(X[test])
draws.shape, float((draws[0] > 15).mean())   # the posterior probability that f at the first row is above 15
""")

code("figure = model.plot_y_vs_yhat(X[test], y[test], intervals=\"prediction\", in_sample=False)")

md("""
### Has the sampler converged?

`convergence()` gives the split $\\hat R$ of Vehtari et al. (2021) and the effective sample sizes of the draws of $\\sigma^2$. An $\\hat R$ close to 1
(below 1.01 is the usual rule, and no more than 1.05) says that the chains agree.

A larger value, as here, says that the chains still differ in their $\\sigma^2$ after the burn-in. This diagnostic flags many BART fits whose
predictions are good all the same, as this one's are, so do not choose the burn-in by it alone: compare the error on held-out data for a few values
of `num_burn_in`, or use `num_warm_start=10`, which starts the chains from good trees.
""")

code("model.convergence()")

md("""
`bart_machine_convergence_diagnostics`, as in R, gives also the bulk and tail ESS and Geweke z-scores of the number of leaves
and of f(x) at rows of the training data (which a model does not keep, so they are given), printed as R prints them; the numbers are in `results`.
""")

code("print(model.bart_machine_convergence_diagnostics(X[train], num_rows=20))")

md("""
The trees themselves: `extract_raw_node_data(g, X_train)` gives a row per node of a posterior draw's trees, and
`get_projection_weights(X_train, X_new)` how much each training row weighs in each prediction.
""")

code("""
nodes = model.extract_raw_node_data(0, X[train])
print(len(nodes["tree"]), "nodes in the trees of the first draw,", int(nodes["is_leaf"].sum()), "of them leaves")
weights = model.get_projection_weights(X[train], X[test][:3])
print(weights.shape, weights.sum(axis=1))
""")

code("figure = model.plot_convergence_diagnostics()")

md("""
The four plots are those of R's `plot_convergence_diagnostics`: $\\sigma^2$ by iteration (burn-in and chains are marked), the share of the proposals
that were accepted, and the sizes and depths of the trees.

The assumptions about the errors, normality and equal variance, are checked with the residuals: each check returns its tests and draws the plot of R's function.
""")

code("print(model.check_assumption_error_normality())")

code("print(model.check_assumption_homoskedasticity(X[train], num_permutations=19, seed=1))")

code("figure = model.plot_sigsqs_histogram()")

md("""
## Checking the model

Before the intervals of a model are reported, they should be checked on observations that the model did not see. `check_calibration` predicts each of five folds of the training data by a
model of the other four, or takes held-out data. Below 0, `spread` says that the prediction intervals are too wide, above 0 that they are too narrow; a small p-value, that this is not chance.
The plot has the places of the responses in their predictive distributions, which should be alike everywhere between 0 and 1, and the coverage of the intervals of every level.
""")

code("""
calibration = model.check_calibration(X[train], seed=1)
print(calibration)
""")

code("pd.DataFrame(calibration.coverage).iloc[[49, 79, 94]]  # the central intervals of 50, 80 and 95%")

md("""
`check_systematic_error_regions` looks for regions of the predictors where the predictions are too low or too high on average, and `check_extrapolation` for new observations that are
unlike the training data: those outside the range of a predictor, or further from the training data than these are from each other. `log_predictive_density` compares models, and
`check_posterior_predictive`, `check_survival_predictions` and `check_causal_assumptions` ask what matters for counts, survival and causal effects. Each result has tables, R's text and R's plots.
""")

code("""
print(model.check_systematic_error_regions(X[train], seed=1, plot=False))

far = X[test].copy()
far.iloc[:3, 0] += 2
extrapolation = model.check_extrapolation(X[train], far, plot=False)
print(pd.DataFrame(extrapolation.table).head(6))
""")

md("""
## Classification

A response with two labels makes a classification. Strings, booleans and categoricals are labels; numbers are with `classification=True`.
`predict` gives the probability of the second label in sorted order, here `"low"`, unless `positive_class` names the other.
""")

code("""
labels = np.where(y > np.median(y), "high", "low")
classifier = bartmachine.bart_machine(X[train], labels[train], seed=1, num_chains=4, num_threads=2)
p = classifier.predict(X[test])
print(classifier.classes, p[:5].round(3))
errors = bartmachine.classification_errors(labels[test] == classifier.classes[1], p)   # the class whose probability p is
print("accuracy:", 1 - errors["misclassification_error"], " Brier score:", round(errors["brier_score"], 4), " log loss:", round(errors["log_loss"], 4))
classifier.calc_credible_intervals(X[test])[:3].round(3)   # for the probability
""")

md("""
## Missing values and factors

Columns of strings and pandas categoricals are factors: the trees split on an indicator per level. Missing values (`NaN`, `None`, `pd.NA`) are an
error unless `use_missing_data=True`. With it, every split also learns to which side the missing values go, so no imputation is needed (Kapelner and
Bleich 2015), and with `missing_indicators=True` the trees can also split on whether a value is missing.
""")

code("""
data = X.iloc[:, :5].copy()
data["group"] = rng.choice(["a", "b", "c"], size=n)
data.loc[rng.uniform(size=n) < 0.15, "x4"] = np.nan
data.loc[rng.uniform(size=n) < 0.05, "group"] = None
y_groups = y + 3 * (data.group == "c")

with_missing = bartmachine.bart_machine(data[train], y_groups[train], use_missing_data=True, missing_indicators=True, seed=1, num_chains=4, num_threads=2)
print(with_missing.features)
print(with_missing.columns)
bartmachine.regression_errors(y_groups[test], with_missing.predict(data[test]))["rmse"]
""")

md("""
New data may have missing values anywhere, and levels that the model has not seen. Such a level is none of the model's levels, which is not the same
as a missing value.
""")

code("""
new = pd.DataFrame({"x1": [0.5, 0.5], "x2": [0.5, 0.5], "x3": [0.5, 0.5], "x4": [np.nan, 0.5], "x5": [0.5, np.nan], "group": ["c", "new level"]})
with_missing.predict(new)
""")

md("""
## Which predictors matter

The **inclusion proportion** of a feature is its share of all splits. It is a description, not a test.
""")

code("pd.Series(model.get_var_props_over_chain()).round(3)")

md("""
`investigate_var_importance` averages the shares over several models with few trees, where the features have to compete for the splits, and gives their spread.
""")

code("""
importance = bartmachine.investigate_var_importance(X[train], y[train], num_replicates=5, num_trees=20, seed=1, num_chains=2, num_threads=2)
figure = importance.plot()
""")

md("""
A **permutation test** asks whether columns matter given the others: their rows are permuted together, the model is built again, and the fit of the
real model is compared with the fits of the permuted ones (`cov_importance_test`).
""")

code("""
small = dict(num_trees=20, num_burn_in=100, num_samples=200, num_chains=2, seed=1, num_threads=2)
for columns in ("x4", ["x6", "x7", "x8", "x9", "x10"]):
    test_result = bartmachine.cov_importance_test(X[train], y[train], columns, num_permutations=39, **small)
    print(columns, "pseudo R^2", round(test_result.fit, 3), "p-value", test_result.p_value)
figure = test_result.plot()
""")

md("""
`linearity_test` asks whether a linear model misses something: BART is fitted to the residuals of the least-squares
regression, and models of null draws of them say whether the covariates explain them. The draws are sign flips, not permutations: each
residual keeps its record and its size and gets a random sign, which holds under heteroskedastic noise too. `stop_alpha` ends the test early once
it cannot reject.
""")

code("""
test_result = bartmachine.linearity_test(X[train], y[train], num_permutations=39, stop_alpha=0.05, **small)
print("pseudo R^2 of the residuals", round(test_result.fit, 3), "p-value", test_result.p_value, "after", len(test_result.permuted_fits), "permutations")
""")

md("""
**Variable selection** (Bleich et al. 2014) compares each feature's share of the splits with its shares when the response is permuted, by three rules
of increasing strictness: local, global SE and global max. The options of the models are given together as a dict, because `num_trees` and `alpha`
belong to the selection here.
""")

code("""
chosen = bartmachine.var_selection_by_permute(X[train], y[train], num_replicates=5, num_permutations=40, num_trees=20, alpha=0.05, num_threads=2,
                                      options=dict(num_burn_in=100, num_samples=200, num_chains=2, seed=1))
print("local:     ", chosen.local)
print("global SE: ", chosen.global_se)
print("global max:", chosen.global_max)
figure = chosen.plot()
""")

md("""
`interaction_investigator` counts how often two features are split on in the same tree, one below the other. In Friedman's
function only `x1` and `x2` interact.
""")

code("""
pairs = bartmachine.interaction_investigator(X[train], y[train], num_replicates=5, num_trees=20, seed=1, num_chains=2, num_threads=2)
figure = pairs.plot(num_var_plot=8)
""")

md("""
## Partial dependence

The partial dependence of the prediction on a feature is its average over the data if the feature had a given value in every row. With the draws
it has a credible interval. `pd_plot` gives the draws and the plot; R's evaluates it at these quantiles of the feature:
""")

code("""
values = np.unique(np.quantile(X.x3, bartmachine.plots.PD_QUANTILES))
dependence = model.pd_plot(X[train], "x3", values)   # draws the plot, unless plot=False
print(dependence.averages.shape)       # values x draws
""")

md("""
## Cross-validation

`k_fold_cv` gives out-of-fold predictions for every combination of hyperparameters of a grid (`k`, `q`, `nu`, `alpha` and `num_trees`); any loss
can then compare them.
""")

code("""
cv = bartmachine.k_fold_cv(X[train], y[train], {"k": [1, 2, 3, 5], "num_trees": [20, 50]}, k_folds=5, num_burn_in=100, num_samples=200,
                                num_chains=2, seed=1, num_threads=2)
errors = np.array([bartmachine.regression_errors(y[train], column)["rmse"] for column in cv.predictions.T])
table = pd.DataFrame(cv.points).assign(rmse=errors.round(3))
table.sort_values("rmse").head(4)
""")

code("""
by_trees = bartmachine.rmse_by_num_trees(X[train], y[train], [5, 10, 20, 50, 100], num_replicates=3, num_burn_in=100, num_samples=200, num_chains=2,
                                         seed=1, num_threads=2)
figure = by_trees.plot()
""")

md("""
## scikit-learn

`BartRegressor` and `BartClassifier` are estimators for scikit-learn's pipelines, searches and scorers. Their parameters are the options, with
scikit-learn's names `random_state` and `n_jobs`. `num_chains` is 4 by default there, so that `n_jobs` does not change the model. After `fit`,
`model_` is the model of this guide.
""")

code("""
from sklearn.model_selection import cross_val_score
from bartmachine.sklearn import BartClassifier, BartRegressor

regressor = BartRegressor(num_burn_in=100, num_samples=200, random_state=1, n_jobs=2)
print("R^2 in 3 folds:", cross_val_score(regressor, X, y, cv=3).round(3))
regressor.fit(X[train], y[train]).calc_prediction_intervals(X[test])[:2].round(2)
""")

md("""
## Saving models, and sharing them with other languages

`bart_machine_save` writes a model in the engine's own format, which the packages for all languages read: a model built in Python predicts the same numbers in
JavaScript, Ruby, MATLAB and the others. The file holds the trees, what is needed to predict and the labels of the
classes, as strings, but not the training data. Pickle keeps labels that are not strings as they are.
""")

code("""
import os, pickle, tempfile

path = os.path.join(tempfile.mkdtemp(), "model.bart")
model.bart_machine_save(path)
loaded = bartmachine.bart_machine_load(path)
print(os.path.getsize(path), "bytes;", "same predictions:", np.array_equal(loaded.predict(X[test]), y_hat))

again = bartmachine.from_bytes(classifier.to_bytes())
print(again.classes, pickle.loads(pickle.dumps(classifier)).classes)
""")

md("""
A loaded model predicts and gives intervals, split counts and the draws of $\\sigma^2$. It has no record of its sampler, so the convergence plots
need the model that was fitted.

`bart_machine_save` and `to_bytes` write version 2 of the format, with compact trees. `version=1` writes the layout of bartMachine 2.2, for programs that read
only that; `bart_machine_load` reads both, and a model reads back the same from either:
""")

code("""
v1 = model.to_bytes(version=1)
print(len(v1), "bytes in version 1,", len(model.to_bytes()), "in version 2;",
      "same predictions:", np.array_equal(bartmachine.from_bytes(v1).predict(X[test]), y_hat))
""")

md("""
## More than two classes

A response with three or more classes makes a `MulticlassModel`, as R's `bartMachine()` does with a factor of more than two levels (or call
`bart_machine_multiclass`). `multiclass_method` is `"probit_independent"` (the default, as in R: a probit model per class, normalized), `"sequential"` (binary models
one after the other, in `class_order`) or `"probit"` (the multinomial probit, with a `reference_class`). The file holds the labels of the classes,
so a loaded model has them.
""")

code("""
size = np.where(X.x1 + X.x2 < 0.8, "small", np.where(X.x1 + X.x2 < 1.2, "medium", "large"))
multi = bartmachine.bart_machine(X[train], size[train], num_trees=20, seed=1, num_chains=2, num_threads=2)
print(multi, multi.classes)
print(pd.DataFrame(multi.predict(X[test].head(3)), columns=multi.classes).round(2))
e = multi.errors(size[test], multi.predict(X[test]))
print(f"misclassified out of sample: {e['misclassified'][0]:.3f}, Brier score: {e['brier'][0]:.3f}")
print(bartmachine.from_bytes(multi.to_bytes()).predict_class(X[test].head(3)))
""")

md("""
## Causal effects, survival, recurrent events and hurdle models

Five models of bartMachine 2.3.0 are built on these fits, as in R: `bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`,
`bart_machine_recurrent` and `bart_machine_hurdle`. Each takes the covariates as `bart_machine` does, its responses, every option of `bart_machine` (for each of its forests) and options
of its own. Results come back as dicts of NumPy arrays under the engine's names, which are R's where R has them; `pandas.DataFrame` turns those of one
length into a table. Saved models are files of version 3 of the format, which R's `bart_machine_load()` reads too, and `bartmachine.bart_machine_load` returns the
right class for a file of any kind.

The effect of a binary treatment on a response, with a probit model of the propensity score (Hill 2011):
""")

code("""
rng = np.random.default_rng(3)
n = 200
W = pd.DataFrame({"age": rng.uniform(20, 70, n), "dose": rng.uniform(0, 1, n), "site": rng.choice(["north", "south"], n)})
treated = (rng.uniform(size=n) < 1 / (1 + np.exp(-(W.dose - 0.5) * 3))).astype(float)
outcome = W.age / 20 + treated * (1 + W.dose) + rng.normal(scale=0.5, size=n)
small = dict(num_trees=20, num_burn_in=100, num_samples=200, num_chains=2, seed=1, num_threads=2)

causal = bartmachine.bart_machine_causal(W, treated, outcome, **small)
print(causal)
pd.DataFrame(causal.estimates).round(3)
""")

code("""
effects = causal.predict(W.head(5))
pd.DataFrame({k: effects[k] for k in ("cate_mean", "cate_lower", "cate_upper", "mu_0", "mu_1")}).round(2)
""")

md("""
Survival on a grid of times (Sparapani et al. 2016): the curves of new rows, the median survival time (`inf` where a curve stays above 1/2), the
restricted mean survival time, and hazard ratios between two sets of rows. With event codes 1, 2, ... `bart_machine_competing_risks` models each type of event
and adds the cumulative incidence.
""")

code("""
time = np.round(rng.exponential(1 / np.exp(W.dose)), 3) + 0.01
event = (rng.uniform(size=n) < 0.7).astype(int)
survival = bartmachine.bart_machine_survival(W, time, event, num_time_points=10, **small)
curves = survival.predict(W.head(3))
print("grid:", curves["times"].round(2))
print("survival of row 1:", curves["survival_mean"][:, 0].round(3))
print("RMST:", curves["rmst_mean"].round(3), "median:", curves["median_estimate"].round(3))
high, low = W.assign(dose=0.9), W.assign(dose=0.1)
print("hazard ratio of dose 0.9 to 0.1 over the grid:", survival.bart_machine_hazard_ratio(high, low)["mean"][-1].round(3))

cause = np.where(event == 0, 0, 1 + (rng.uniform(size=n) < W.dose))
risks = bartmachine.bart_machine_competing_risks(W, time, cause, num_time_points=10, **small)
print(risks.roles, risks.predict(W.head(1))["incidence_mean"].shape)  # grid x (rows x types of event)
""")

md("""
Recurrent events (Sparapani et al. 2020) take each subject's event times and end of follow-up; predictions take new histories. A hurdle model is a
probit model of a zero and a regression of the positive values:
""")

code("""
end = np.round(rng.uniform(2, 5, n), 2)
histories = [np.unique(rng.uniform(0.01, e, rng.poisson(1 + d)).round(2)) for e, d in zip(end, W.dose)]  # increasing
recurrent = bartmachine.bart_machine_recurrent(W, histories, end, **small)  # the grid: every distinct time
expected = recurrent.predict(W.head(3), histories[:3], end[:3])
print("expected events by the end of follow-up:", expected["expected_mean"].round(2), "observed:", [len(h) for h in histories[:3]])

amount = np.where(rng.uniform(size=n) < W.dose, np.exp(rng.normal(W.age / 50, 0.3)), 0.0)
hurdle = bartmachine.bart_machine_hurdle(W, amount, **small)
p = hurdle.predict(W.head(5))
pd.DataFrame({k: p[k] for k in ("mean", "lower", "upper", "prob_zero", "positive_mean")}).round(3)
""")

code("""
path = os.path.join(tempfile.mkdtemp(), "hurdle.bart")
hurdle.bart_machine_save(path)
again = bartmachine.bart_machine_load(path)
print(type(again).__name__, again.kind, "same predictions:", np.array_equal(again.predict(W.head(5))["mean"], p["mean"]))
""")

md("""
`summary_values()` holds what the file stores besides the trees (for the causal model the estimates, for survival the grid and the counts) and
`fit_results()` what only fitting gives at the training rows (for the causal model the individual effects, for survival the person-time records); a
loaded model has no `fit_results()`.

## Speed and threads

The chains run in parallel, one per thread, and so do predictions and the functions that build many models. `num_threads` is the number of processors
by default. Python's global lock is released while the engine works, so other threads go on, and Ctrl+C stops every long call. A `progress` function
gets the share of the work that is done, and stops it by returning `False`:
""")

code("""
import time

shares = []
start = time.perf_counter()
bartmachine.bart_machine(X[train], y[train], seed=1, num_chains=4, num_threads=2, progress=shares.append)
print(f"{time.perf_counter() - start:.2f} s for 200 rows, 10 columns, 50 trees, 4 chains of 250 + 250 iterations on 2 threads; {len(shares)} reports")

try:
    bartmachine.bart_machine(X[train], y[train], num_samples=10**7, progress=lambda share: share < 0.0001)
except bartmachine.Interrupted as stopped:
    print("stopped:", type(stopped).__name__)
""")

md("""
More chains than threads take longer, since every chain repeats the burn-in; fewer leave processors idle. With thousands of rows, prefer several
chains of fewer draws each to one long chain.

## How to cite

Please cite the article that describes the method and its implementation:

> Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
> 70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

and, for the method, Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian Additive Regression Trees. *The Annals of Applied
Statistics*, 4(1), 266-298. For missing data: Kapelner and Bleich (2015), *Canadian Journal of Statistics* 43(2). For variable selection: Bleich,
Kapelner, George and Jensen (2014), *The Annals of Applied Statistics* 8(3).
""")

notebook = {
    "cells": cells,
    "metadata": {"kernelspec": {"display_name": "Python 3", "language": "python", "name": "python3"}, "language_info": {"name": "python"}},
    "nbformat": 4,
    "nbformat_minor": 5,
}
for i, cell in enumerate(cells):
    cell["id"] = f"cell-{i}"
with open(sys.argv[1], "w") as out:
    json.dump(notebook, out, indent=1)
    out.write("\n")
