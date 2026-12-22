# bartMachine recipes in Python (the `bartmachine` package, 2.3.0)

The Python package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names, `prob_rule` for
`prob_rule_class`, and `num_threads` on each call instead of `set_bart_machine_num_cores()`. Every block below is run, in order, by
`scripts/dev/run test-lang python`, so the recipes cannot go stale.

## 0. Setup and example data

```python
import numpy as np
import pandas as pd
import bartmachine

rng = np.random.default_rng(1)
n = 200
X = pd.DataFrame({"x1": rng.uniform(size=n), "x2": rng.uniform(size=n), "x3": rng.uniform(size=n),
                  "g": rng.choice(["a", "b", "c"], size=n)})                 # text columns become factors, as in R
y = (10 * np.sin(np.pi * X.x1 * X.x2) + 20 * (X.x3 - 0.5) ** 2).to_numpy() + rng.normal(size=n)
train, test = np.arange(150), np.arange(150, n)
```

## 1. Regression: fit, predict, intervals

```python
fit = bartmachine.fit(X.iloc[train], y[train], seed=1, num_threads=2)    # defaults: 50 trees, 250 burn-in, 1000 samples
print(fit)                                                               # R's print(), line for line
yhat = fit.predict(X.iloc[test])
ci = fit.credible_intervals(X.iloc[test], conf_level=0.95)              # rows x 2: the interval of f(x)
pi = fit.prediction_intervals(X.iloc[test], conf_level=0.95)            # rows x 2: the interval of a new y
assert ci.shape == (len(test), 2) and np.all(pi[:, 0] <= ci[:, 0]) and np.all(ci[:, 1] <= pi[:, 1])
print("test RMSE", np.sqrt(np.mean((y[test] - yhat) ** 2)))
```

## 2. Classification

```python
y_class = np.where(X.x1 + rng.normal(scale=0.2, size=n) > 0.5, "high", "low")
fit_class = bartmachine.fit(X.iloc[train], y_class[train], seed=1)
print(fit_class.classes)                                   # the labels; predict() gives the probability of classes[1]
p_high = fit_class.predict(X.iloc[test])
labels = fit_class.predict_class(X.iloc[test], prob_rule=0.5)
assert set(labels) <= {"high", "low"} and np.all((0 <= p_high) & (p_high <= 1))
# more than two classes: a multiclass model, rows x classes of probabilities
y3 = np.array(["low", "mid", "high"])[np.minimum(2, (3 * X.x1).astype(int))]
fit3 = bartmachine.fit(X.iloc[train], y3[train], seed=1, num_trees=20)
assert np.allclose(fit3.predict(X.iloc[test]).sum(axis=1), 1)
print(fit3.var_importance().mean)                          # which features split; .figure() / .plot() draws it
fit3.partial_dependence(X.iloc[train], "x1", [0.2, 0.8])   # values x draws x classes; plot_partial_dependence draws it
```

## 3. Tuning by cross-validation

```python
cv = bartmachine.cross_validate(X.iloc[train], y[train], {"num_trees": [20, 50], "k": [2, 3]}, num_folds=5, seed=1)
best = cv.points[cv.best]                                                # the smallest RMSE of the out-of-fold predictions
print(cv.errors["rmse"], "best", best)
fit_best = bartmachine.fit(X.iloc[train], y[train], seed=1, **{k: (int(v) if k == "num_trees" else v) for k, v in best.items()})
```

R's `bartMachineCV()` does both steps, and can search between the values instead of trying them all:

```python
tuned = bartmachine.fit_cv(X.iloc[train], y[train], num_trees_cvs=[20, 50], k_cvs=[2, 3], nu_q_cvs=[(3, 0.9)], num_folds=3, seed=1)
print(pd.DataFrame(tuned.cv_stats))                                      # the settings tried, best first
assert tuned.model.num_trees == tuned.cv_stats["num_trees"][0]           # tuned.model is a model of all rows, like any other
searched = bartmachine.fit_cv(X.iloc[train], y[train], num_trees_cvs=[20, 50], k_cvs=[2, 5], num_folds=3, search="random", search_budget=4, seed=1)
print(pd.DataFrame(searched.cv_trials))                                  # also search="halving" or "bayesopt"
```

## 4. Which predictors matter

```python
imp = bartmachine.var_importance(X.iloc[train], y[train], num_replicates=5, seed=1)   # R's investigate_var_importance
print(sorted(imp.mean.items(), key=lambda kv: -kv[1])[:3])
sel = bartmachine.select_variables(X.iloc[train], y[train], num_permutations=20, num_replicates=5, options={"seed": 1})
print("selected (local rule):", sel.local)
test_x3 = bartmachine.permutation_test(X.iloc[train], y[train], ["x3"], num_permutations=20, seed=1)   # R's cov_importance_test
print("p-value for x3:", test_x3.p_value)
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```python
sel_cv = bartmachine.select_variables_cv(X.iloc[train], y[train], num_folds=3, num_replicates=2, num_permutations=20, options={"seed": 1})
print(sel_cv.best_method, sel_cv.important_vars_cv)                      # R's var_selection_by_permute_cv
print(fit.inclusion_proportions(count_trees=True))
print(fit.split_probabilities())
```

## 5. Convergence

```python
fit_chains = bartmachine.fit(X.iloc[train], y[train], seed=1, num_chains=4)
c = fit_chains.convergence()          # R-hat and effective sample sizes (R's bart_machine_convergence_diagnostics gives more)
print(c)
if c.rhat > 1.05:
    print("not converged: raise num_burn_in and num_samples")
print(fit_chains.convergence_diagnostics(X.iloc[train]))     # R's text; a model of three or more classes has it too
```

The assumptions about the noise (R's `check_assumption_*()`), where a small p-value speaks against them, and the numbers of R's `summary()`, `tidy()` and `glance()`:

```python
print(fit_chains.check_assumption_homoskedasticity(X.iloc[train], num_permutations=19, seed=1))         # constant variance
print(fit_chains.check_assumption_independence(groups=X.g.iloc[train], bart_permutations=19, seed=1))   # also order= and coordinates=
print(fit_chains.check_assumption_error_normality().p_values)
print(fit_chains.summary_values()["rmse"], fit_chains.glance()["r.squared"])
print(pd.DataFrame(fit_chains.tidy()).head(3))
```

## 6. Partial dependence

```python
values = np.quantile(X.x1, [0.1, 0.3, 0.5, 0.7, 0.9])
pd_draws = fit.partial_dependence(X.iloc[train], "x1", values)     # values x num_samples
pd_mean = pd_draws.mean(axis=1)
pd_band = np.quantile(pd_draws, [0.025, 0.975], axis=1)
assert pd_draws.shape[0] == len(values)
```

## 7. R's messages and warnings

```python
import warnings
bartmachine.fit(X.iloc[train], y[train], seed=1, num_trees=10, verbose=True)          # prints what R prints before the sampler starts
with warnings.catch_warnings(record=True) as caught:
    warnings.simplefilter("always")
    fit.predict(X.iloc[test].assign(g="d"), verbose=True)                             # a level that the training data did not have
assert "g_d" in str(caught[0].message)
```

## 8. Saving and loading (the file R and every other language reads)

```python
import os, tempfile
path = os.path.join(tempfile.mkdtemp(), "model.bart")
fit.save(path)                                      # in R: bart_machine_load(path)
loaded = bartmachine.load(path)
assert np.array_equal(loaded.predict(X.iloc[test]), yhat)
```

## 9. Causal effects of a binary treatment

```python
z = rng.binomial(1, 1 / (1 + np.exp(-(X.x1 - 0.5) * 3)))       # treatment, more likely when x1 is large
y_obs = y + z * (1 + 2 * X.x2)                                 # effect 1 + 2 x2, average 2
causal = bartmachine.fit_causal(X, z, y_obs, seed=1, num_trees=50)
print(causal.estimates)                                        # ATE, ATT, ATC: estimate, sd, lower, upper, n
cate = causal.predict(X.iloc[test])["cate_mean"]               # effects at new rows
assert len(cate) == len(test)
```

## 10. Survival, competing risks and recurrent events

```python
time = np.ceil(rng.exponential(scale=1 / np.exp(-2 + X.x1)) * 10)
censor = rng.integers(5, 60, size=n)
obs_time, event = np.minimum(time, censor), (time <= censor).astype(int)
surv = bartmachine.fit_survival(X, obs_time, event, num_time_points=15, seed=1, num_trees=50)
curves = surv.predict(X.iloc[test[:3]])            # survival_mean (times x rows), rmst_mean, median_estimate, ...
print(sorted(curves))
hr = surv.hazard_ratio(X.iloc[test][X.x1.iloc[test] > 0.5], X.iloc[test][X.x1.iloc[test] <= 0.5])
cause = np.where(event == 0, 0, np.where(X.x2 > 0.5, 1, 2))
cr = bartmachine.fit_competing_risks(X, obs_time, cause, num_time_points=15, seed=1, num_trees=50)
end_time = rng.integers(10, 30, size=n)
event_times = [[t for t in range(1, e + 1) if rng.uniform() < 0.05 + 0.2 * X.x1.iloc[i]] for i, e in enumerate(end_time)]
rec = bartmachine.fit_recurrent(X, event_times, end_time, seed=1, num_trees=50)
rp = rec.predict(X.iloc[test], [event_times[i] for i in test], end_time[test])   # new rows need their histories
```

## 11. Zeros and positive values: hurdle models

```python
amount = np.where(rng.uniform(size=n) < 1 / (1 + np.exp(-(2 * X.x1 - 1) * 2)), np.exp(1 + X.x2 + rng.normal(scale=0.5, size=n)), 0)
hurdle = bartmachine.fit_hurdle(X.iloc[train], amount[train], seed=1, num_trees=50)
hp = hurdle.predict(X.iloc[test])                  # E(y | x) with intervals, prob_zero, the positive mean
assert np.all((0 <= hp["prob_zero"]) & (hp["prob_zero"] <= 1))
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

```python
grouped = bartmachine.fit(X.iloc[train], y[train], linear_covariates=["x2"], random_intercepts="g", seed=1, num_trees=50)
print(grouped.linear_part()["beta"].mean(axis=0))              # the coefficient of x2; also random_intercepts and tau_sq
gp = grouped.predict(X.iloc[test])                             # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
assert np.all(gp["prediction_lower"] <= gp["lower"])
aft = bartmachine.fit(X, np.log(obs_time), censored=event == 0, seed=1, num_trees=50)       # an accelerated failure time model
assert aft.aft_survival(X.iloc[test], [5, 10, 20])["survival_mean"].shape == (3, len(test))
ordered = bartmachine.fit_ordinal(X.iloc[train], y3[train], ["low", "mid", "high"], seed=1, num_trees=50)   # the levels from the lowest
assert np.allclose(ordered.predict(X.iloc[test])["class_probs"].sum(axis=1), 1) and ordered.cutpoints().shape[1] == 2
print(ordered.predict_class(X.iloc[test[:5]]))                 # fit() does the same with an ordered pandas categorical
```

## 13. A Bayesian causal forest

```python
forest = bartmachine.fit_bcf(X, z, y_obs, seed=1, num_trees=50, num_effect_trees=20, num_burn_in=250)   # defaults: 200 and 50 trees, 500
print(forest)                                                  # R's print() of a bart_machine_bcf
print(forest.estimates)                                        # ATE, ATT, ATC: estimate, sd, lower, upper, n
assert len(forest.predict(X.iloc[test])["cate_mean"]) == len(test)
```
