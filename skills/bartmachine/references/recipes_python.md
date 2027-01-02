# bartMachine recipes in Python (the `bartmachine` package, 2.4.0)

The Python package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's names for functions and arguments, and
`num_threads` on each call instead of `set_bart_machine_num_cores()`. Every block below is run, in order, by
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
fit = bartmachine.bart_machine(X.iloc[train], y[train], seed=1, num_threads=2)    # defaults: 50 trees, 250 burn-in, 1000 samples
print(fit)                                                               # R's print(), line for line
yhat = fit.predict(X.iloc[test])
ci = fit.calc_credible_intervals(X.iloc[test], conf_level=0.95)              # rows x 2: the interval of f(x)
pi = fit.calc_prediction_intervals(X.iloc[test], conf_level=0.95)            # rows x 2: the interval of a new y
assert ci.shape == (len(test), 2) and np.all(pi[:, 0] <= ci[:, 0]) and np.all(ci[:, 1] <= pi[:, 1])
checked = fit.bart_predict_for_test_data(X.iloc[test], y[test])          # the predictions and their errors in one call
print("test RMSE", checked["rmse"])
assert np.array_equal(checked["y_hat"], yhat)
```

## 2. Classification

```python
y_class = np.where(X.x1 + rng.normal(scale=0.2, size=n) > 0.5, "high", "low")
fit_class = bartmachine.bart_machine(X.iloc[train], y_class[train], seed=1)
print(fit_class.classes)                                   # the labels; predict() gives the probability of classes[1]
p_high = fit_class.predict(X.iloc[test])
labels = fit_class.predict_class(X.iloc[test], prob_rule_class=0.5)
assert set(labels) <= {"high", "low"} and np.all((0 <= p_high) & (p_high <= 1))
# more than two classes: a multiclass model, rows x classes of probabilities; its multiclass method logit is multinomial logistic regression
y3 = np.array(["low", "mid", "high"])[np.minimum(2, (3 * X.x1).astype(int))]
fit3 = bartmachine.bart_machine(X.iloc[train], y3[train], seed=1, num_trees=20)
assert np.allclose(fit3.predict(X.iloc[test]).sum(axis=1), 1)
print(fit3.investigate_var_importance().mean)                          # which features split; .figure() / .plot() draws it
fit3.pd_plot(X.iloc[train], "x1", [0.2, 0.8])               # draws it, a panel per class; .averages: values x draws x classes
```

## 3. Tuning by cross-validation

```python
cv = bartmachine.k_fold_cv(X.iloc[train], y[train], {"num_trees": [20, 50], "k": [2, 3]}, k_folds=5, seed=1)
best = cv.points[cv.best]                                                # the smallest RMSE of the out-of-fold predictions
print(cv.errors["rmse"], "best", best)
fit_best = bartmachine.bart_machine(X.iloc[train], y[train], seed=1, **{k: (int(v) if k == "num_trees" else v) for k, v in best.items()})
```

R's `bartMachineCV()` does both steps, and can search between the values instead of trying them all:

```python
tuned = bartmachine.bart_machine_cv(X.iloc[train], y[train], num_trees_cvs=[20, 50], k_cvs=[2, 3], nu_q_cvs=[(3, 0.9)], k_folds=3, seed=1)
print(pd.DataFrame(tuned.cv_stats))                                      # the settings tried, best first
assert tuned.model.num_trees == tuned.cv_stats["num_trees"][0]           # tuned.model is a model of all rows, like any other
searched = bartmachine.bart_machine_cv(X.iloc[train], y[train], num_trees_cvs=[20, 50], k_cvs=[2, 5], k_folds=3, search="random", search_budget=4, seed=1)
print(pd.DataFrame(searched.cv_trials))                                  # also search="halving" or "bayesopt"
# choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
by_density = bartmachine.bart_machine_cv(X.iloc[train], y[train], num_trees_cvs=[20], k_cvs=[2], nu_q_cvs=[(3, 0.9)], sample_k_cvs=[False, True],
                                         heteroskedastic_cvs=[False, True], loss_function="log_density", k_folds=3, seed=1)
print(pd.DataFrame(by_density.cv_stats))                                 # for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigate_var_importance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`var_selection_by_permute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `cov_importance_test`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```python
imp = bartmachine.investigate_var_importance(X.iloc[train], y[train], num_replicates=5, seed=1)
print(sorted(imp.mean.items(), key=lambda kv: -kv[1])[:3])
sel = bartmachine.var_selection_by_permute(X.iloc[train], y[train], num_permutations=20, num_replicates=5, options={"seed": 1})
print("selected (local rule):", sel.local)
test_x3 = bartmachine.cov_importance_test(X.iloc[train], y[train], ["x3"], num_permutations=20, seed=1)
print("p-value for x3:", test_x3.p_value)
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```python
sel_cv = bartmachine.var_selection_by_permute_cv(X.iloc[train], y[train], k_folds=3, num_replicates=2, num_permutations=20, options={"seed": 1})
print(sel_cv.best_method, sel_cv.important_vars_cv)
print(fit.get_var_props_over_chain(type="trees"))
print(fit.split_probabilities())
```

## 5. Convergence

```python
fit_chains = bartmachine.bart_machine(X.iloc[train], y[train], seed=1, num_chains=4)
print(fit_chains.summary(new_data=X.iloc[test], new_y=y[test]))          # R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
print(fit_chains.bart_machine_convergence_diagnostics(X.iloc[train]))     # R's text; a model of three or more classes has it too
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
pd_draws = fit.pd_plot(X.iloc[train], "x1", values).averages       # values x num_samples; draws R's plot too (plot=False: not)
pd_mean = pd_draws.mean(axis=1)
pd_band = np.quantile(pd_draws, [0.025, 0.975], axis=1)
assert pd_draws.shape[0] == len(values)
```

## 7. R's messages and warnings

```python
import warnings
bartmachine.bart_machine(X.iloc[train], y[train], seed=1, num_trees=10, verbose=True)          # prints what R prints before the sampler starts
with warnings.catch_warnings(record=True) as caught:
    warnings.simplefilter("always")
    fit.predict(X.iloc[test].assign(g="d"), verbose=True)                             # a level that the training data did not have
assert "g_d" in str(caught[0].message)
```

## 8. Saving and loading (the file R and every other language reads)

```python
import os, tempfile
path = os.path.join(tempfile.mkdtemp(), "model.bart")
fit.bart_machine_save(path)                                      # in R: bart_machine_load(path)
loaded = bartmachine.bart_machine_load(path)
assert np.array_equal(loaded.predict(X.iloc[test]), yhat)
```

## 9. Causal effects of a binary treatment

```python
z = rng.binomial(1, 1 / (1 + np.exp(-(X.x1 - 0.5) * 3)))       # treatment, more likely when x1 is large
y_obs = y + z * (1 + 2 * X.x2)                                 # effect 1 + 2 x2, average 2
causal = bartmachine.bart_machine_causal(X, z, y_obs, seed=1, num_trees=50)
print(causal.estimates)                                        # ATE, ATT, ATC: estimate, sd, lower, upper, n
cate = causal.predict(X.iloc[test])["cate_mean"]               # effects at new rows
assert len(cate) == len(test)
# many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
print(bartmachine.bart_machine_causal(X, z, y_obs, sparse_covariates_only=True, seed=1, num_trees=50).estimates)
```

## 10. Survival, competing risks and recurrent events

```python
time = np.ceil(rng.exponential(scale=1 / np.exp(-2 + X.x1)) * 10)
censor = rng.integers(5, 60, size=n)
obs_time, event = np.minimum(time, censor), (time <= censor).astype(int)
surv = bartmachine.bart_machine_survival(X, obs_time, event, num_time_points=15, seed=1, num_trees=50)
curves = surv.predict(X.iloc[test[:3]])            # survival_mean (times x rows), rmst_mean, median_estimate, ...
print(sorted(curves))
hr = surv.bart_machine_hazard_ratio(X.iloc[test][X.x1.iloc[test] > 0.5], X.iloc[test][X.x1.iloc[test] <= 0.5])
cause = np.where(event == 0, 0, np.where(X.x2 > 0.5, 1, 2))
cr = bartmachine.bart_machine_competing_risks(X, obs_time, cause, num_time_points=15, seed=1, num_trees=50)
end_time = rng.integers(10, 30, size=n)
event_times = [[t for t in range(1, e + 1) if rng.uniform() < 0.05 + 0.2 * X.x1.iloc[i]] for i, e in enumerate(end_time)]
rec = bartmachine.bart_machine_recurrent(X, event_times, end_time, seed=1, num_trees=50)
rp = rec.predict(X.iloc[test], [event_times[i] for i in test], end_time[test])   # new rows need their histories
```

## 11. Zeros and positive values: hurdle models

```python
amount = np.where(rng.uniform(size=n) < 1 / (1 + np.exp(-(2 * X.x1 - 1) * 2)), np.exp(1 + X.x2 + rng.normal(scale=0.5, size=n)), 0)
hurdle = bartmachine.bart_machine_hurdle(X.iloc[train], amount[train], seed=1, num_trees=50)
hp = hurdle.predict(X.iloc[test])                  # E(y | x) with intervals, prob_zero, the positive mean
assert np.all((0 <= hp["prob_zero"]) & (hp["prob_zero"] <= 1))
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

`pd_plot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interaction_investigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedastic_cvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```python
grouped = bartmachine.bart_machine(X.iloc[train], y[train], linear_covariates=["x2"], random_intercepts="g", seed=1, num_trees=50)
print(grouped.get_linear_part()["beta"].mean(axis=0))              # the coefficient of x2; also random_intercepts and tau_sq
gp = grouped.predict(X.iloc[test])                             # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
assert np.all(gp["prediction_lower"] <= gp["lower"])
noisy = bartmachine.bart_machine(X.iloc[train], y[train], heteroskedastic=True, seed=1, num_trees=50)   # variance_prior_sd=0.75 (default 1.5) lets the noise vary less
print(noisy.bart_machine_get_sd_posterior(X.iloc[test[:3]]).mean(axis=1))   # the noise's standard deviation at each row (from rows x draws)
free = bartmachine.bart_machine(X.iloc[train], y[train], nonparametric_errors=True, seed=1, num_trees=50)   # errors of any distribution, the same at every x
print(free.get_error_density()["density"].max())                              # their density at ["grid"]; the prediction intervals are of the same mixture
aft = bartmachine.bart_machine(X, np.log(obs_time), censored=event == 0, seed=1, num_trees=50)       # an accelerated failure time model; y_upper= for intervals
assert aft.bart_machine_aft_survival(X.iloc[test], [5, 10, 20])["survival_mean"].shape == (3, len(test))
ordered = bartmachine.bart_machine_ordinal(X.iloc[train], y3[train], ["low", "mid", "high"], seed=1, num_trees=50)   # the levels from the lowest
assert np.allclose(ordered.predict(X.iloc[test])["class_probs"].sum(axis=1), 1) and ordered.get_cutpoints().shape[1] == 2
print(ordered.predict_class(X.iloc[test[:5]]))                 # bart_machine() does the same with an ordered pandas categorical
q90 = bartmachine.bart_machine(X.iloc[train], y[train], quantile=0.9, seed=1, num_trees=50)    # the 0.9 quantile of y instead of its mean; k is 5 by default here
tested = q90.bart_predict_for_test_data(X.iloc[test], y[test])  # y_hat, and check_loss, PseudoR1 and share_below instead of rmse; no prediction intervals:
# models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
assert tested["check_loss"] > 0
```

## 13. A Bayesian causal forest

```python
forest = bartmachine.bart_machine_bcf(X, z, y_obs, seed=1, num_trees=50, num_effect_trees=20, num_burn_in=250)   # defaults: 200 and 50 trees, 500
print(forest)                                                  # R's print() of a bart_machine_bcf
print(forest.estimates)                                        # ATE, ATT, ATC: estimate, sd, lower, upper, n
assert len(forest.bcf_effects(X.iloc[test])["cate_mean"]) == len(test)
```

## 14. Counts: Poisson and negative binomial models

```python
years = rng.uniform(1, 4, size=n)                                # the exposure of each row: the time, or the population, that its count is of
claims = rng.poisson(years * np.exp(X.x1 + X.x2))
counts = bartmachine.bart_machine_count(X.iloc[train], claims[train], exposure=years[train], family="negative_binomial", seed=1, num_trees=50)
print(counts)                                                    # R's text: the overall rate and kappa, the variance is mean + mean^2 / kappa ("poisson", the default: the mean)
cp = counts.predict(X.iloc[test], exposure=10)                   # of a new count over 10 years: mean, lower, upper, pi_lower, pi_upper, prob_zero
assert np.all((cp["pi_lower"] <= cp["mean"]) & (cp["mean"] <= cp["pi_upper"]))
```

## 15. Checking a model before its numbers are reported

A passed `check_calibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic=True`, recipe 12).

```python
fit = bartmachine.bart_machine(X.iloc[train], y[train], seed=1, num_trees=50)
calibration = fit.check_calibration(X.iloc[train], seed=1, plot=False)     # by 5 folds, for which the model is refitted: do its prediction intervals contain
print(calibration)                                                         # the share that they state? Of classes: are the probabilities right? Small p-values: no
print(pd.DataFrame(calibration.coverage).query("level in (0.5, 0.8, 0.95)"))
fit.check_calibration(new_data=X.iloc[test], new_y=y[test], plot=False)    # with held-out rows nothing is refitted
regions = fit.check_systematic_error_regions(X.iloc[train], seed=1, plot=False)
print(regions)                                                             # where the predictions are too low (mean_error > 0) or too high
lowest_first = np.argsort(y[train] - regions.errors)                       # by the predictions of the folds, which are those of the calibration (the same seed)
inside = np.abs(calibration.pit - 0.5) <= 0.45                             # the share of y inside its 90% interval, by quarter of the prediction, from the lowest:
print([round(inside[quarter].mean(), 2) for quarter in np.array_split(lowest_first, 4)])
beyond = fit.check_extrapolation(X.iloc[train], X.iloc[test].assign(x1=2.0), plot=False)   # which new rows are unlike the training data
assert all("x1" in names for names in beyond.table["outside"])
poisson = bartmachine.bart_machine_count(X.iloc[train], claims[train], exposure=years[train], seed=1, num_trees=50)
print(poisson.check_posterior_predictive(X.iloc[train], statistics={"share_zeros": "share_zeros", "above_9": lambda v: np.mean(v > 9)}, seed=1, plot=False))
a, b = (m.log_predictive_density(X.iloc[train], seed=1).pointwise for m in (counts, poisson))   # the same seed: the same folds
print((a - b).sum(), "se", np.sqrt(len(a)) * (a - b).std(ddof=1))          # above 0: the first predicts better; within about 2 se: no difference to speak of
print(surv.check_survival_predictions(X, seed=1, plot=False))              # concordance, Brier score, observed and expected events by risk group
print(causal.check_causal_assumptions(X, seed=1, plot=False))              # overlap, balance, and how strong a confounder would explain the effect away
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `wait=False` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bart_machine_stop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bart_machine_wait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```python
import time

build = bartmachine.bart_machine(X.iloc[train], y[train], num_samples=1_000_000, num_chains=2, seed=1, num_threads=2, wait=False)
while build.bart_machine_progress(convergence=False).num_samples_completed < 1000:    # without the convergence, which takes longer
    time.sleep(0.01)                                                       # or other work
print(build)                                                               # how far it is, as text
now = build.bart_machine_progress()                                        # also time_remaining_estimate (minutes), sampling_error, done
print(now.progress, now.convergence.diagnostics["rhat"])                   # R-hat of f(x) and sigma^2 of the draws so far
build.bart_machine_stop()                                                  # enough; leave it out for all draws
early = build.bart_machine_wait()                                          # waits for the end, and gives the model
assert 0 < early.num_samples < 1_000_000 and len(early.predict(X.iloc[test])) == len(test)
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `use_missing_data` a missing value is an error, but in
`bart_machine_bcf`, which has no such option and predicts missing covariates from the others by default.
`missing_indicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```python
X_missing = X.copy()
X_missing.loc[rng.choice(n, size=40, replace=False), "x1"] = np.nan        # None and pd.NA are missing too, also in a factor
fit_missing = bartmachine.bart_machine(X_missing.iloc[train], y[train], use_missing_data=True, missing_indicators=True, seed=1, num_trees=50)
print(fit_missing.features)                                                # M_x1 is the indicator
assert np.all(np.isfinite(fit_missing.predict(X_missing.iloc[test])))      # new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `response_transform="log"` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```python
price = np.exp(1 + 2 * X.x1 + X.x2 + rng.normal(scale=0.3, size=n)).to_numpy()
fit_log = bartmachine.bart_machine(X.iloc[train], price[train], response_transform="log", seed=1, num_trees=50)
of_price = fit_log.predict(X.iloc[test])                                   # mean (of price, not of its logarithm), lower, upper, prediction_lower, prediction_upper, ...
assert np.all(of_price["mean"] > 0) and np.all(of_price["prediction_lower"] > 0)
for transform in ("log", "none"):                                          # both errors are on the scale of price
    print(transform, bartmachine.k_fold_cv(X, price, k_folds=3, response_transform=transform, seed=1, num_trees=50).errors["rmse"])
price_median = fit_log.predict(X.iloc[test], summarize_posterior_via="median")["y_hat"]
# with heteroskedastic=True as well always take the median of the draws, also in k_fold_cv and bart_predict_for_test_data: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```python
pairs = bartmachine.interaction_investigator(X.iloc[train], y[train], num_replicates=3, seed=1)
i, j = np.unravel_index(np.nanargmax(pairs.mean), pairs.mean.shape)        # .mean: features x features, the upper triangle
print("split on together most often:", pairs.features[i], pairs.features[j])    # counts, no test; .plot() draws them
# x1 and x2 may interact, the others only add up; a group per column gives an additive model
constrained = bartmachine.bart_machine(X.iloc[train], y[train], interaction_constraints=[["x1", "x2"], ["x3"], ["g"]], seed=1, num_trees=50)
# prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By default the
# data change them (sparse=True); sparse=False keeps them as they are
weighted = bartmachine.bart_machine(X.iloc[train], y[train], cov_prior_vec=[3, 3, 1, 1], sparse=False, seed=1, num_trees=50)
print([m.bart_predict_for_test_data(X.iloc[test], y[test])["rmse"] for m in (constrained, weighted)])
linear = bartmachine.linearity_test(X.iloc[train], y[train], num_permutations=20, seed=1)
print(linear.p_value)                                                      # small: y depends on X in a way that a linear model misses. Large: a linear model may do
assert 0 < linear.p_value <= 1
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```python
draws = fit.bart_machine_get_posterior(X.iloc[test])                       # rows x draws of f(x)
difference = draws[0] - draws[1]
print(np.quantile(difference, [0.025, 0.975]), (difference > 0).mean())    # a credible interval of f(row 0) - f(row 1), and the posterior probability that it is positive
several = bartmachine.bart_machine_arr(X.iloc[train], y[train], 3, seed=1, num_trees=50)     # 3 models of the same data: predictions that depend less on the seed
averaged = bartmachine.predict_bart_machine_arr(several, X.iloc[test])     # for intervals use num_chains=4 instead: more draws of one model
weights = fit.get_projection_weights(X.iloc[train], X.iloc[test[:3]])      # new rows x training rows: how much each training row counts in a prediction
print(np.argsort(-weights[0])[:5])                                         # the training rows that the prediction of the first row leans on most
assert draws.shape[0] == len(averaged) == len(test) and weights.shape == (3, len(train))
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```python
bartmachine.set_bart_machine_gpu("auto")                                   # or "nvidia", "amd", "intel", "apple"; for all models of the process
print(bartmachine.bart_machine_gpu_devices())                              # the GPUs found: empty without the library
yhat_gpu = fit.predict(X.iloc[test])
print(bartmachine.bart_machine_gpu_status())                               # the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
bartmachine.set_bart_machine_gpu("off")                                    # the default
assert np.allclose(yhat_gpu, fit.predict(X.iloc[test]), rtol=1e-5)
```
