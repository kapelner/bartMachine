# bartMachine recipes in Ruby (the gem `bartmachine`, 2.4.0)

The gem runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model files are
those of R's `bart_machine_save()`. The functions and their arguments have R's names (`bindings/LANGUAGES.md`),
with `num_threads:` on each call instead of `set_bart_machine_num_cores()`. Every index is from 0. Every block below is run, in order, by
`scripts/dev/run test-lang ruby`, so the recipes cannot go stale.

## 0. Setup and example data

```ruby
require "bartmachine"
require "tmpdir"

rng = Random.new(1)
normal = -> { Math.sqrt(-2 * Math.log(1 - rng.rand)) * Math.cos(2 * Math::PI * rng.rand) }
check = ->(ok) { ok or raise "a recipe is wrong" }
n = 200
x = { "x1" => Array.new(n) { rng.rand }, "x2" => Array.new(n) { rng.rand }, "x3" => Array.new(n) { rng.rand },
      "g" => Array.new(n) { %w[a b c].sample(random: rng) } }                      # columns of texts become factors, as in R
y = Array.new(n) { |i| 10 * Math.sin(Math::PI * x["x1"][i] * x["x2"][i]) + 20 * (x["x3"][i] - 0.5)**2 + normal.call }
rows = ->(data, range) { data.transform_values { |column| column[range] } }
x_train, x_test, y_train, y_test = rows.call(x, 0...150), rows.call(x, 150...n), y[0...150], y[150...n]
```

## 1. Regression: fit, predict, intervals

```ruby
fit = BartMachine.bart_machine(x_train, y_train, seed: 1, num_threads: 2)          # defaults: 50 trees, 250 burn-in, 1000 samples
puts fit                                                                  # R's print(), line for line
y_hat = fit.predict(x_test)
ci = fit.calc_credible_intervals(x_test, conf_level: 0.95)                     # [lower, upper] per row: the interval of f(x)
pi = fit.calc_prediction_intervals(x_test, conf_level: 0.95)                   # the interval of a new y
check.call(ci.zip(pi).all? { |c, p| p[0] <= c[0] && c[1] <= p[1] })
puts "test RMSE #{fit.bart_predict_for_test_data(x_test, y_test)["rmse"]}"       # the predictions with R's errors of them
```

## 2. Classification

```ruby
label = x["x1"].map { |v| v + 0.2 * normal.call > 0.5 ? "high" : "low" }
classifier = BartMachine.bart_machine(x_train, label[0...150], positive_class: "high", seed: 1)
p_high = classifier.predict(x_test)                                       # of positive_class, by default the second label in sorted order
check.call(p_high.all? { |p| p.between?(0, 1) })
p classifier.predict_class(x_test, prob_rule_class: 0.5).tally
# more than two classes: a multiclass model, a row of class probabilities per row; its multiclass method logit is multinomial logistic regression
level = x["x1"].map { |v| %w[low mid high][(3 * v).floor] }
multi = BartMachine.bart_machine(x_train, level[0...150], seed: 1, num_trees: 20)
check.call(multi.predict(x_test).all? { |row| (row.sum - 1).abs < 1e-9 })
p multi.investigate_var_importance.mean                                               # which features split; .figure draws it
multi.pd_plot(x_train, "x1", [0.2, 0.8]).averages                         # [value][draw][class]; .figure has a panel per class
```

## 3. Tuning by cross-validation

```ruby
cv = BartMachine.k_fold_cv(x_train, y_train, { num_trees: [20, 50], k: [2, 3] }, k_folds: 5, seed: 1)
best = cv.points[cv.best]                                                 # the smallest RMSE of the out-of-fold predictions
p cv.errors["rmse"], best
fit_best = BartMachine.bart_machine(x_train, y_train, seed: 1, **best)
```

R's `bartMachineCV()` does both steps, and can search between the values instead of trying them all:

```ruby
tuned = BartMachine.bart_machine_cv(x_train, y_train, num_trees_cvs: [20, 50], k_cvs: [2, 3], nu_q_cvs: [[3, 0.9]], k_folds: 3, seed: 1)
p tuned.cv_stats                                                          # the settings tried, best first
check.call(tuned.model.num_trees == tuned.cv_stats["num_trees"].first)    # tuned.model is a model of all rows, like any other
searched = BartMachine.bart_machine_cv(x_train, y_train, num_trees_cvs: [20, 50], k_cvs: [2, 5], k_folds: 3, search: "random", search_budget: 4, seed: 1)
p searched.cv_trials                                                      # also search: "halving" or "bayesopt"
# choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
by_density = BartMachine.bart_machine_cv(x_train, y_train, num_trees_cvs: [20], k_cvs: [2], nu_q_cvs: [[3, 0.9]], sample_k_cvs: [false, true],
                                         heteroskedastic_cvs: [false, true], loss_function: "log_density", k_folds: 3, seed: 1)
p by_density.cv_stats                                                     # for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigate_var_importance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`var_selection_by_permute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `cov_importance_test`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```ruby
importance = BartMachine.investigate_var_importance(x_train, y_train, num_replicates: 5, seed: 1)        # R's investigate_var_importance
p importance.mean.max_by(3, &:last)
chosen = BartMachine.var_selection_by_permute(x_train, y_train, num_permutations: 20, num_replicates: 5, options: { seed: 1 })
puts "selected (local rule): #{chosen.local}"
test_x3 = BartMachine.cov_importance_test(x_train, y_train, "x3", num_permutations: 20, seed: 1) # R's cov_importance_test
puts "p-value for x3: #{test_x3.p_value}"
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```ruby
chosen_cv = BartMachine.var_selection_by_permute_cv(x_train, y_train, k_folds: 3, num_replicates: 2, num_permutations: 20, options: { seed: 1 })
p chosen_cv.best_method, chosen_cv.important_vars_cv                      # R's var_selection_by_permute_cv
p fit.get_var_props_over_chain(type: "trees")
p fit.split_probabilities
```

## 5. Convergence

```ruby
fit_chains = BartMachine.bart_machine(x_train, y_train, seed: 1, num_chains: 4)
puts fit_chains.summary(new_data: x_test, new_y: y_test)                 # R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
puts fit_chains.bart_machine_convergence_diagnostics(x_train)                          # R's text; a model of three or more classes has it too
```

The assumptions about the noise (R's `check_assumption_*()`), where a small p-value speaks against them, and the numbers of R's `summary()`, `tidy()` and `glance()`:

```ruby
puts fit_chains.check_assumption_homoskedasticity(x_train, num_permutations: 19, seed: 1)                      # constant variance
puts fit_chains.check_assumption_independence(groups: x_train["g"], bart_permutations: 19, seed: 1)            # also order: and coordinates:
p fit_chains.check_assumption_error_normality.p_values
puts fit_chains.summary_values["rmse"], fit_chains.glance["r.squared"], fit_chains.tidy["term"].first
```

## 6. Partial dependence

```ruby
values = [0.1, 0.3, 0.5, 0.7, 0.9]
draws = fit.pd_plot(x_train, "x1", values).averages                       # a row of num_samples draws per value
means = draws.map { |row| row.sum / row.size }
check.call(means.size == values.size)
```

## 7. R's messages and warnings

```ruby
BartMachine.bart_machine(x_train, y_train, seed: 1, num_trees: 20, verbose: true)  # what R's bartMachine(verbose = TRUE) prints before the sampler starts
fit.predict(x_test.merge("extra" => [1] * 50), verbose: true)             # warns: "extra" was not in the training data and is ignored
```

## 8. Saving and loading (the file R and every other language reads)

```ruby
path = File.join(Dir.mktmpdir, "model.bart")
fit.bart_machine_save(path)                                               # in R: bart_machine_load(path)
check.call(BartMachine.bart_machine_load(path).predict(x_test) == y_hat)
```

## 9. Causal effects of a binary treatment

```ruby
z = x["x1"].map { |v| rng.rand < 1 / (1 + Math.exp(-3 * (v - 0.5))) ? 1 : 0 }    # treatment, more likely when x1 is large
y_obs = Array.new(n) { |i| y[i] + z[i] * (1 + 2 * x["x2"][i]) }                  # effect 1 + 2 x2, average 2
causal = BartMachine.bart_machine_causal(x, z, y_obs, seed: 1)
p causal.estimates                                                               # ATE, ATT, ATC: estimate, sd, lower, upper, n
check.call(causal.predict(x_test)["cate_mean"].size == 50)                       # effects at new rows
# many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
p BartMachine.bart_machine_causal(x, z, y_obs, sparse_covariates_only: true, seed: 1).estimates
```

## 10. Survival, competing risks and recurrent events

```ruby
time = x["x1"].map { |v| (-Math.log(1 - rng.rand) / Math.exp(-2 + v) * 10).ceil.clamp(1, nil) }
censor = Array.new(n) { rng.rand(5...60) }
obs_time, event = time.zip(censor).map(&:min), time.zip(censor).map { |t, c| t <= c ? 1 : 0 }
survival = BartMachine.bart_machine_survival(x, obs_time, event, num_time_points: 15, seed: 1)
p survival.predict(rows.call(x_test, 0...3)).keys                                # survival_mean (times x rows), rmst_mean, median_estimate, ...
ratio = survival.bart_machine_hazard_ratio(x_test.merge("x1" => [0.9] * 50), x_test.merge("x1" => [0.1] * 50))
puts "hazard ratio of x1 = 0.9 to 0.1: #{ratio["mean"].last}"
cause = event.each_with_index.map { |e, i| e.zero? ? 0 : (x["x2"][i] > 0.5 ? 1 : 2) }
risks = BartMachine.bart_machine_competing_risks(x, obs_time, cause, num_time_points: 15, seed: 1)
check.call(risks.num_events == 2)
end_time = Array.new(n) { rng.rand(10...30) }
event_times = end_time.each_with_index.map { |e, i| (1..e).select { rng.rand < 0.05 + 0.2 * x["x1"][i] } }
recurrent = BartMachine.bart_machine_recurrent(x, event_times, end_time, seed: 1)
expected = recurrent.predict(x_test, event_times[150...n], end_time[150...n])["expected_mean"]    # new rows need their histories
check.call(expected.size == 50)
```

## 11. Zeros and positive values: hurdle models

```ruby
amount = Array.new(n) { |i| rng.rand < 1 / (1 + Math.exp(-2 * (2 * x["x1"][i] - 1))) ? Math.exp(1 + x["x2"][i] + 0.5 * normal.call) : 0 }
hurdle = BartMachine.bart_machine_hurdle(x_train, amount[0...150], seed: 1)
prediction = hurdle.predict(x_test)                                              # E(y | x) with intervals, prob_zero, the positive mean
check.call(prediction["prob_zero"].all? { |p| p.between?(0, 1) })
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

`pd_plot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interaction_investigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedastic_cvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```ruby
mixed = BartMachine.bart_machine_extended(x_train, y_train, linear_covariates: ["x3"], random_intercepts: "g", seed: 1)    # R's arguments of these names
prediction = mixed.predict(x_test)                                               # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
check.call(prediction["mean"].size == 50)
p mixed.get_linear_part["beta"].sum(&:first) / mixed.num_samples                     # the slope of x3
log_time, censored = obs_time.map { |t| Math.log(t) }, event.map(&:zero?)        # censored responses (y_upper: for intervals): an accelerated failure time model
aft = BartMachine.bart_machine_extended(x, log_time, censored: censored, seed: 1)
p aft.bart_machine_aft_survival(x_test, [1, 5, 10])["average_survival_mean"]
ordinal = BartMachine.bart_machine_ordinal(x_train, level[0...150], %w[low mid high], seed: 1)       # the levels from the lowest
p ordinal.predict_class(x_test).tally
noisy = BartMachine.bart_machine_extended(x_train, y_train, heteroskedastic: true, seed: 1)     # the noise's sd depends on x; variance_prior_sd: 0.75 (default 1.5): less
check.call(noisy.bart_machine_get_sd_posterior(x_test).size == 50)               # its draws, a row per row
q90 = BartMachine.bart_machine(x_train, y_train, quantile: 0.9, seed: 1)          # the 0.9 quantile of y instead of its mean; k is 5 by default here
check.call(q90.bart_predict_for_test_data(x_test, y_test)["check_loss"] > 0)     # instead of rmse; no prediction intervals:
# models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
free = BartMachine.bart_machine(x_train, y_train, nonparametric_errors: true, seed: 1)          # errors of any distribution, the same at every x
check.call(free.get_error_density["density"].size == 201)                        # their density at "grid"; the prediction intervals are of the same mixture
```

## 13. A Bayesian causal forest

```ruby
forest = BartMachine.bart_machine_bcf(x, z, y_obs, num_trees: 50, num_burn_in: 250, seed: 1)          # R's bart_machine_bcf; the effect has trees of its own
puts forest, forest.estimates                                                    # ATE, ATT, ATC
check.call(forest.bcf_effects(x_test)["cate_mean"].size == 50)
```

## 14. Counts: Poisson and negative binomial models

```ruby
years = Array.new(n) { 1 + 3 * rng.rand }                                         # the exposure: the time, or the population, of a count
claims = Array.new(n) { |i| (years[i] * Math.exp(x["x1"][i] + x["x2"][i]) + rng.rand).floor }
counts = BartMachine.bart_machine_count(x_train, claims[0...150], exposure: years[0...150], family: "negative_binomial", seed: 1)
prediction = counts.predict(x_test, exposure: 10)                                # of a new count over 10 years: mean, lower, upper, pi_lower, ...
check.call(prediction["mean"].zip(prediction["pi_upper"]).all? { |mean, upper| mean <= upper })
```

## 15. Checking a model before its numbers are reported

Before probabilities, intervals or effects are reported. R's checks of fitted models, of any kind of model; they predict out of fold, or new data (`new_data:`, `new_y:`, with `nil` for the training data):

A passed `check_calibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic: true`, recipe 12).

```ruby
calibration = fit_chains.check_calibration(x_train, k_folds: 3, seed: 1)     # small p-values speak against the predictive distributions
puts calibration                                                             # R's text; .table has the columns, .figure R's plot
puts fit_chains.check_posterior_predictive(x_train, statistics: ["variance", { largest: ->(y) { y.max } }], seed: 1)     # a statistic of your own
regions = fit_chains.check_systematic_error_regions(x_train, k_folds: 3, seed: 1)
puts regions                                                                 # where the predictions are too low or too high
inside = calibration.pit.map { |v| (v - 0.5).abs <= 0.45 }                   # the share of y inside its 90% interval, by quarter of the prediction, from the lowest:
lowest_first = (0...150).sort_by { |i| y_train[i] - regions.errors[i] }      # by the predictions of the folds (the same seed: the same folds)
p lowest_first.each_slice(38).map { |quarter| quarter.count { |i| inside[i] }.fdiv(quarter.size).round(2) }
puts fit_chains.check_extrapolation(x_train, x_test).table["flagged"].count(true)     # new rows unlike the training data
puts fit_chains.log_predictive_density(nil, new_data: x_test, new_y: y_test).table["mean"].first     # to compare models
puts survival.check_survival_predictions(x, k_folds: 3, seed: 1)                 # concordance, Brier score, observed and expected events by group of risk
puts causal.check_causal_assumptions(x, seed: 1)                             # overlap, balance, and how strong a confounder would explain the effect away
raise "calibration" unless calibration.table["p_value"].all? { |p| p >= 0 } && calibration.figure
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `wait: false` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bart_machine_stop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bart_machine_wait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```ruby
build = BartMachine.bart_machine(x_train, y_train, num_samples: 1_000_000, num_chains: 2, seed: 1, num_threads: 2, wait: false)
sleep 0.01 while build.bart_machine_progress(convergence: false).num_samples_completed < 1000    # or other work; without the convergence, which takes longer
puts build                                                                # how far it is, as text
so_far = build.bart_machine_progress                                      # also time_remaining_estimate (minutes), convergence (R-hat so far), done
puts "#{so_far.progress} #{so_far.sampling_error}"
build.bart_machine_stop                                                   # enough; leave it out for all draws
early = build.bart_machine_wait                                           # waits for the end, and gives the model
check.call(early.num_samples.between?(1, 999_999) && early.predict(x_test).length == y_test.length)
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `use_missing_data` a missing value is an error, but in
`bart_machine_bcf`, which has no such option and predicts missing covariates from the others by default.
`missing_indicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```ruby
holed = x.merge("x1" => x["x1"].map { |v| rng.rand < 0.2 ? nil : v })            # nil and NaN are missing, also in a factor
of_missing = BartMachine.bart_machine(rows.call(holed, 0...150), y_train, use_missing_data: true, missing_indicators: true, seed: 1, num_trees: 50)
p of_missing.features                                                            # M_x1 is the indicator
check.call(of_missing.predict(rows.call(holed, 150...n)).all?(&:finite?))        # new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `response_transform: "log"` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```ruby
price = Array.new(n) { |i| Math.exp(1 + 2 * x["x1"][i] + x["x2"][i] + 0.3 * normal.call) }
of_log = BartMachine.bart_machine(x_train, price[0...150], response_transform: "log", seed: 1, num_trees: 50)
of_price = of_log.predict(x_test)              # mean (of price, not of its logarithm), lower, upper, prediction_lower, prediction_upper, sd_mean
check.call(of_price["mean"].all?(&:positive?) && of_price["prediction_lower"].all?(&:positive?))
%w[log none].each do |transform|               # both errors are on the scale of price
  p transform, BartMachine.k_fold_cv(x, price, k_folds: 3, response_transform: transform, seed: 1, num_trees: 50).errors["rmse"]
end
price_median = of_log.predict(x_test, summarize_posterior_via: "median")["y_hat"]
# with heteroskedastic: true as well always take the median of the draws, also in k_fold_cv and bart_predict_for_test_data: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```ruby
pairs = BartMachine.interaction_investigator(x_train, y_train, num_replicates: 3, seed: 1)
counts = pairs.mean.flat_map.with_index { |row, i| row.map.with_index { |v, j| [v, pairs.features[i], pairs.features[j]] } }
p counts.reject { |v, *| v.nan? }.max_by(3, &:first)      # the pairs that are split on together most often (mean: the upper triangle). Counts, no test
# x1 and x2 may interact, the others only add up; a group per column gives an additive model
constrained = BartMachine.bart_machine(x_train, y_train, interaction_constraints: [%w[x1 x2], %w[x3], %w[g]], seed: 1, num_trees: 50)
# prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By default the
# data change them (sparse: true); sparse: false keeps them as they are
weighted = BartMachine.bart_machine(x_train, y_train, cov_prior_vec: [3, 3, 1, 1], sparse: false, seed: 1, num_trees: 50)
p([constrained, weighted].map { |m| m.bart_predict_for_test_data(x_test, y_test)["rmse"] })
linear = BartMachine.linearity_test(x_train, y_train, num_permutations: 20, seed: 1)
p linear.p_value                               # small: y depends on x in a way that a linear model misses. Large: a linear model may do
check.call(linear.p_value.positive? && linear.p_value <= 1)
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```ruby
draws = fit.bart_machine_get_posterior(x_test)                                   # rows x draws of f(x)
difference = draws[0].zip(draws[1]).map { |a, b| a - b }.sort
p difference[(0.025 * difference.size).to_i], difference[(0.975 * difference.size).to_i]     # a credible interval of f(row 0) - f(row 1)
p difference.count(&:positive?).fdiv(difference.size)                            # the posterior probability that f(row 0) is the larger
several = BartMachine.bart_machine_arr(x_train, y_train, 3, seed: 1, num_trees: 50)     # 3 models of the same data: predictions that depend less on the seed
averaged = BartMachine.predict_bart_machine_arr(several, x_test)                 # for intervals use num_chains: 4 instead: more draws of one model
weights = fit.get_projection_weights(x_train, rows.call(x, 150...153))           # new rows x training rows: how much each training row counts in a prediction
p weights[0].each_with_index.max_by(5, &:first).map(&:last)                      # the training rows that the prediction of the first row leans on most
check.call(draws.size == 50 && averaged.size == 50 && weights.size == 3 && weights[0].size == 150)
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```ruby
BartMachine.set_bart_machine_gpu("auto")                                         # or "nvidia", "amd", "intel", "apple"; for all models of the process
p BartMachine.bart_machine_gpu_devices                                           # the GPUs found: empty without the library
y_hat_gpu = fit.predict(x_test)
puts BartMachine.bart_machine_gpu_status                                         # the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
BartMachine.set_bart_machine_gpu("off")                                          # the default
check.call(y_hat_gpu.zip(fit.predict(x_test)).all? { |a, b| (a - b).abs < 1e-4 })
```
