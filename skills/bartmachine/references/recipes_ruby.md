# bartMachine recipes in Ruby (the gem `bartmachine`, 2.3.0)

The gem runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model files are
those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names as keywords, `prob_rule:` for `prob_rule_class`,
and `num_threads:` on each call instead of `set_bart_machine_num_cores()`. Every index is from 0. Every block below is run, in order, by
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
fit = BartMachine.fit(x_train, y_train, seed: 1, num_threads: 2)          # defaults: 50 trees, 250 burn-in, 1000 samples
puts fit                                                                  # R's print(), line for line
y_hat = fit.predict(x_test)
ci = fit.credible_intervals(x_test, conf_level: 0.95)                     # [lower, upper] per row: the interval of f(x)
pi = fit.prediction_intervals(x_test, conf_level: 0.95)                   # the interval of a new y
check.call(ci.zip(pi).all? { |c, p| p[0] <= c[0] && c[1] <= p[1] })
puts "test RMSE #{BartMachine.regression_errors(y_test, y_hat)["rmse"]}"
```

## 2. Classification

```ruby
label = x["x1"].map { |v| v + 0.2 * normal.call > 0.5 ? "high" : "low" }
classifier = BartMachine.fit(x_train, label[0...150], positive_class: "high", seed: 1)
p_high = classifier.predict(x_test)                                       # of positive_class, by default the second label in sorted order
check.call(p_high.all? { |p| p.between?(0, 1) })
p classifier.predict_class(x_test, prob_rule: 0.5).tally
# more than two classes: a multiclass model, a row of class probabilities per row
level = x["x1"].map { |v| %w[low mid high][(3 * v).floor] }
multi = BartMachine.fit(x_train, level[0...150], seed: 1, num_trees: 20)
check.call(multi.predict(x_test).all? { |row| (row.sum - 1).abs < 1e-9 })
p multi.var_importance.mean                                               # which features split; .figure draws it
multi.partial_dependence(x_train, "x1", [0.2, 0.8])                       # [value][draw][class]; Plots.partial_dependence draws it
```

## 3. Tuning by cross-validation

```ruby
cv = BartMachine.cross_validate(x_train, y_train, { num_trees: [20, 50], k: [2, 3] }, num_folds: 5, seed: 1)
best = cv.points[cv.best]                                                 # the smallest RMSE of the out-of-fold predictions
p cv.errors["rmse"], best
fit_best = BartMachine.fit(x_train, y_train, seed: 1, **best)
```

R's `bartMachineCV()` does both steps, and can search between the values instead of trying them all:

```ruby
tuned = BartMachine.fit_cv(x_train, y_train, num_trees_cvs: [20, 50], k_cvs: [2, 3], nu_q_cvs: [[3, 0.9]], num_folds: 3, seed: 1)
p tuned.cv_stats                                                          # the settings tried, best first
check.call(tuned.model.num_trees == tuned.cv_stats["num_trees"].first)    # tuned.model is a model of all rows, like any other
searched = BartMachine.fit_cv(x_train, y_train, num_trees_cvs: [20, 50], k_cvs: [2, 5], num_folds: 3, search: "random", search_budget: 4, seed: 1)
p searched.cv_trials                                                      # also search: "halving" or "bayesopt"
```

## 4. Which predictors matter

```ruby
importance = BartMachine.var_importance(x_train, y_train, num_replicates: 5, seed: 1)        # R's investigate_var_importance
p importance.mean.max_by(3, &:last)
chosen = BartMachine.select_variables(x_train, y_train, num_permutations: 20, num_replicates: 5, options: { seed: 1 })
puts "selected (local rule): #{chosen.local}"
test_x3 = BartMachine.permutation_test(x_train, y_train, "x3", num_permutations: 20, seed: 1) # R's cov_importance_test
puts "p-value for x3: #{test_x3.p_value}"
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```ruby
chosen_cv = BartMachine.select_variables_cv(x_train, y_train, num_folds: 3, num_replicates: 2, num_permutations: 20, options: { seed: 1 })
p chosen_cv.best_method, chosen_cv.important_vars_cv                      # R's var_selection_by_permute_cv
p fit.inclusion_proportions(count_trees: true)
p fit.split_probabilities
```

## 5. Convergence

```ruby
fit_chains = BartMachine.fit(x_train, y_train, seed: 1, num_chains: 4)
c = fit_chains.convergence                                                # R-hat and effective sample sizes
puts "not converged: raise num_burn_in and num_samples" if c.rhat > 1.05
puts fit_chains.convergence_diagnostics(x_train)                          # R's text; a model of three or more classes has it too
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
draws = fit.partial_dependence(x_train, "x1", values)                     # a row of num_samples draws per value
means = draws.map { |row| row.sum / row.size }
check.call(means.size == values.size)
```

## 7. R's messages and warnings

```ruby
BartMachine.fit(x_train, y_train, seed: 1, num_trees: 20, verbose: true)  # what R's bartMachine(verbose = TRUE) prints before the sampler starts
fit.predict(x_test.merge("extra" => [1] * 50), verbose: true)             # warns: "extra" was not in the training data and is ignored
```

## 8. Saving and loading (the file R and every other language reads)

```ruby
path = File.join(Dir.mktmpdir, "model.bart")
fit.save(path)                                                            # in R: bart_machine_load(path)
check.call(BartMachine.load(path).predict(x_test) == y_hat)
```

## 9. Causal effects of a binary treatment

```ruby
z = x["x1"].map { |v| rng.rand < 1 / (1 + Math.exp(-3 * (v - 0.5))) ? 1 : 0 }    # treatment, more likely when x1 is large
y_obs = Array.new(n) { |i| y[i] + z[i] * (1 + 2 * x["x2"][i]) }                  # effect 1 + 2 x2, average 2
causal = BartMachine.fit_causal(x, z, y_obs, seed: 1)
p causal.estimates                                                               # ATE, ATT, ATC: estimate, sd, lower, upper, n
check.call(causal.predict(x_test)["cate_mean"].size == 50)                       # effects at new rows
```

## 10. Survival, competing risks and recurrent events

```ruby
time = x["x1"].map { |v| (-Math.log(1 - rng.rand) / Math.exp(-2 + v) * 10).ceil.clamp(1, nil) }
censor = Array.new(n) { rng.rand(5...60) }
obs_time, event = time.zip(censor).map(&:min), time.zip(censor).map { |t, c| t <= c ? 1 : 0 }
survival = BartMachine.fit_survival(x, obs_time, event, num_time_points: 15, seed: 1)
p survival.predict(rows.call(x_test, 0...3)).keys                                # survival_mean (times x rows), rmst_mean, median_estimate, ...
ratio = survival.hazard_ratio(x_test.merge("x1" => [0.9] * 50), x_test.merge("x1" => [0.1] * 50))
puts "hazard ratio of x1 = 0.9 to 0.1: #{ratio["mean"].last}"
cause = event.each_with_index.map { |e, i| e.zero? ? 0 : (x["x2"][i] > 0.5 ? 1 : 2) }
risks = BartMachine.fit_competing_risks(x, obs_time, cause, num_time_points: 15, seed: 1)
check.call(risks.num_events == 2)
end_time = Array.new(n) { rng.rand(10...30) }
event_times = end_time.each_with_index.map { |e, i| (1..e).select { rng.rand < 0.05 + 0.2 * x["x1"][i] } }
recurrent = BartMachine.fit_recurrent(x, event_times, end_time, seed: 1)
expected = recurrent.predict(x_test, event_times[150...n], end_time[150...n])["expected_mean"]    # new rows need their histories
check.call(expected.size == 50)
```

## 11. Zeros and positive values: hurdle models

```ruby
amount = Array.new(n) { |i| rng.rand < 1 / (1 + Math.exp(-2 * (2 * x["x1"][i] - 1))) ? Math.exp(1 + x["x2"][i] + 0.5 * normal.call) : 0 }
hurdle = BartMachine.fit_hurdle(x_train, amount[0...150], seed: 1)
prediction = hurdle.predict(x_test)                                              # E(y | x) with intervals, prob_zero, the positive mean
check.call(prediction["prob_zero"].all? { |p| p.between?(0, 1) })
```

## 12. Linear parts, groups, censored and ordinal responses, unequal noise

```ruby
mixed = BartMachine.fit_extended(x_train, y_train, linear_covariates: ["x3"], random_intercepts: "g", seed: 1)    # R's arguments of these names
prediction = mixed.predict(x_test)                                               # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
check.call(prediction["mean"].size == 50)
p mixed.linear_part["beta"].sum(&:first) / mixed.num_samples                     # the slope of x3
log_time, censored = obs_time.map { |t| Math.log(t) }, event.map(&:zero?)        # censored responses: an accelerated failure time model
aft = BartMachine.fit_extended(x, log_time, censored: censored, seed: 1)
p aft.aft_survival(x_test, [1, 5, 10])["average_survival_mean"]
ordinal = BartMachine.fit_ordinal(x_train, level[0...150], %w[low mid high], seed: 1)       # the levels from the lowest
p ordinal.predict_class(x_test).tally
# also heteroskedastic: true, for noise whose standard deviation depends on the predictors
```

## 13. Bayesian causal forests

```ruby
forest = BartMachine.fit_bcf(x, z, y_obs, num_trees: 50, num_burn_in: 250, seed: 1)          # R's bart_machine_bcf; the effect has trees of its own
puts forest, forest.estimates                                                    # ATE, ATT, ATC
check.call(forest.predict(x_test)["cate_mean"].size == 50)
```
