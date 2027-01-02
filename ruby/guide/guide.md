# A guide to the bartmachine gem

This is the long document of the gem, the counterpart of the vignette of the R package bartMachine. It is made from `guide/guide.src.md` (edit that file, not this one) by
`ruby guide/build.rb`, which runs every Ruby block in order and puts what it printed below it, so the outputs are real. The fits are small so that the
guide builds in well under a minute on one processor.

## What BART is

Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus noise:
y = T_1(x) + ... + T_m(x) + e, with e normal with variance sigma^2. A prior keeps every tree small, so each explains a little, and a Markov chain
Monte Carlo sampler draws trees and sigma^2 from their posterior distribution. The result is not one fitted function but many draws of it. Their
average is the prediction, and their spread says how sure the model is: credible intervals for the regression function and prediction intervals for
new observations come with the fit. For a response with two classes the same trees model the probit of the probability of one class.

The gem puts the C++ engine of the R package bartMachine (Kapelner and Bleich 2016) behind plain Ruby objects. The engine is the same in every
language it is offered in: the same data, options and seed give the same model, bit for bit, in R, Python, JavaScript, Ruby, MATLAB and the others.

## Installing

    gem install bartmachine        # once the gem is on RubyGems.org

The gem compiles the engine when it is installed, which takes a few minutes and needs a C++17 compiler (g++ 9 or clang 10 and later) and the
headers of Ruby. With OpenMP (part of gcc; `brew install libomp` on macOS) the chains run in parallel; without it everything works on one thread
with the same results. From a checkout of the repository:

    cd ruby
    bundle install
    bundle exec rake vendor      # copies the engine's sources into ext/ (needs python3, and R with BH and dqrng)
    bundle exec rake test

```ruby
require "bartmachine"

puts BartMachine::VERSION, BartMachine.engine_version
```

```
2.4.0
2.4.0
```

## Data

Data are a Hash with a column per name, or anything else with `keys` and `to_h`, such as a data frame of the gem rover-df. Rows of numbers work
too: an Array of Arrays, a `Matrix` or a `Numo::NArray`; their columns are then called x1, x2, ... A column of Strings or Symbols is a factor.
`nil` and NaN are missing values.

The data of this guide are Friedman's (1991): five predictors matter, in a way that no linear model finds, and five do not.

```ruby
random = Random.new(1)
normal = -> { Math.sqrt(-2 * Math.log(1 - random.rand)) * Math.cos(2 * Math::PI * random.rand) }
n = 300
x = (1..10).to_h { |j| ["x#{j}", Array.new(n) { random.rand }] }
f = Array.new(n) { |i| 10 * Math.sin(Math::PI * x["x1"][i] * x["x2"][i]) + 20 * (x["x3"][i] - 0.5)**2 + 10 * x["x4"][i] + 5 * x["x5"][i] }
y = f.map { |v| v + normal.call }

rows = ->(data, range) { data.transform_values { |values| values[range] } }
train, test = 0...200, 200...300
x_train, x_test = rows.call(x, train), rows.call(x, test)
puts "#{x.size} columns, #{y[train].size} rows to fit and #{y[test].size} to test"
```

```
10 columns, 200 rows to fit and 100 to test
```

## A regression

```ruby
model = BartMachine.bart_machine(x_train, y[train], seed: 1, num_chains: 4, num_threads: 2)
p model    # one line
puts model # R's print(model): its summary, from the engine (also model.summary)
```

```
#<BartMachine::Model regression, 50 trees, 1000 draws, 10 features>
bartMachine v2.4.0 for regression

training data size: n = 200 and p = 10 
built in 0 secs on 2 cores, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 6.124 
avg sigsq estimate after burn-in: 0.99771 
split R-hat for f(x), largest of 50 training rows: 1.707 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.0017 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 91.47 
 L2 = 67.74 
 rmse = 0.58 
 Pseudo-Rsq = 0.9878
p-val for shapiro-wilk test of normality of residuals: 0.12688 
p-val for zero-mean noise: 0.99455 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

`seed` and `num_chains` together make the model reproducible: the same on every machine and for any number of threads. Without `num_chains` there
is one chain per thread, so the model would depend on the machine. These are the options and their defaults, which are the engine's:

```ruby
BartMachine.default_options.each_slice(4) { |part| puts part.map { |name, value| "#{name}: #{value.inspect}" }.join(", ") }
```

```
num_trees: 50, num_burn_in: 250, num_samples: 0, alpha: 0.95
beta: 2.0, k: 2.0, q: 0.9, nu: 3.0
num_chains: 0, thin: 1, num_cuts: 0, dispersed_starts: false
change_any_node: false, sample_k: -1, sparse: -1, num_warm_start: 0
factor_orders: 0, use_missing_data: false, missing_indicators: false, mh_prob_steps: [2.5, 2.5, 4.0]
keep_leaf_y_avg: false, s_sq_y: "mse", response_transform: "none", nonparametric_errors: false
error_prior: nil, sig_sq_est: nil, seed: nil, cov_prior_vec: nil
interaction_constraints: nil, quantile: nil
```

| Option | Meaning |
|---|---|
| `num_trees` | trees in the sum |
| `num_burn_in` | first iterations of every chain, which are dropped |
| `num_samples` | posterior draws that are kept, in all chains together. 0 (the default): 1500 for binary classification with a sampled k, else 1000 |
| `alpha`, `beta` | the prior probability that a node at depth d is split is alpha (1 + d)^(-beta) |
| `k` | shrinkage of the leaf values: larger is smoother. The default is 2, and 5 with `quantile` |
| `q`, `nu` | the prior of sigma^2: the quantile at which the estimate from the data is put, and its degrees of freedom (regression) |
| `mh_prob_steps` | how often the sampler tries to grow, prune and change a tree: three weights |
| `num_chains` | independent chains; 0: one per thread |
| `thin` | keep every thin-th draw of a chain |
| `num_cuts` | split values from a grid of so many in the range of a column; 0: those of the data |
| `dispersed_starts` | start the chains from trees drawn from the prior |
| `change_any_node` | the change step may alter any split and not only the lowest ones |
| `sample_k` | draw the shrinkage along with the trees, `k` being the start: 1 (or true) always, 0 (or false) never, -1 (the default) for classification only |
| `sparse` | learn which predictors to split on (Linero's sparse prior), for many predictors of which few matter: 1 (or true), 0 (or false), or -1 (the default): on, but off for `bart_machine_causal`, whose small average effects it shrinks |
| `num_warm_start` | so many burn-in iterations build every tree anew from its root, to start from good trees |
| `factor_orders` | split a factor of many levels by so many random orders of its levels; 0: an indicator per level |
| `use_missing_data` | let the trees send missing values left or right; without it they are an error |
| `missing_indicators` | with `use_missing_data`, also add a feature that says where each feature is missing |
| `s_sq_y` | the estimate for the prior of sigma^2: `"mse"` of a linear regression (`"var"` if that leaves fewer than a fifth of the rows as degrees of freedom), `"mse_df"`, its squared residuals divided by the degrees of freedom, or `"var"`, the variance of y |
| `response_transform` | `"none"`, or `"log"`: a regression of log(y), y above 0, whose predictions, intervals and errors of `k_fold_cv` are on the scale of y; for `bart_machine`, `bart_machine_extended`, `bart_machine_cv` and `k_fold_cv`, and an error elsewhere |
| `quantile` | a probability strictly between 0 and 1: a regression of that quantile of y instead of its mean, such as 0.5 for the median (quantile BART); for `bart_machine`, `bart_machine_extended` and `k_fold_cv`, whose errors are then the check loss, and an error elsewhere. Not to be confused with `q` |
| `nonparametric_errors` | `true`: the errors of a regression are a Dirichlet-process mixture of normals instead of normal; for `bart_machine` and `bart_machine_extended` |
| `error_prior` | with it, any of the parts of its prior: `{ nu: 10, q: 0.95, mean_scale: 10, max_clusters: n / 10, power: 0.5 }` are the defaults, and `concentration` is sampled unless it is given |
| `sig_sq_est` | that estimate itself, on the scale of y |
| `seed` | of the random numbers; without it every fit differs |
| `cov_prior_vec` | a weight per column of the data: how often it is proposed for a split |
| `interaction_constraints` | groups of columns (names or numbers from 0) that may interact |

`predict` gives the posterior mean. New data have the columns of the training data by name, in any order, or, as rows of numbers, in the same order.

```ruby
y_hat = model.predict(x_test)
rmse = BartMachine.regression_errors(y[test], y_hat)["rmse"] # also L1_err, L2_err and PseudoRsq, as R computes them
puts format("RMSE on the held-out rows: %.2f (the noise has standard deviation 1)", rmse)
```

```
RMSE on the held-out rows: 1.35 (the noise has standard deviation 1)
```

### Intervals

A credible interval is for the regression function f(x), a prediction interval for a new response at x, which also has the noise. The prediction
intervals are the exact quantiles of the posterior predictive distribution.

```ruby
credible = model.calc_credible_intervals(x_test, conf_level: 0.95)
prediction = model.calc_prediction_intervals(x_test, conf_level: 0.95)
3.times do |i|
  puts format("f = %5.2f in [%5.2f, %5.2f]   y = %5.2f in [%5.2f, %5.2f]", f[200 + i], *credible[i], y[200 + i], *prediction[i])
end
share = ->(ends, values) { ends.zip(values).count { |(low, high), v| v.between?(low, high) }.fdiv(values.size) }
puts format("credible intervals that hold f: %.0f%%, prediction intervals that hold y: %.0f%%", 100 * share.call(credible, f[test]),
            100 * share.call(prediction, y[test]))
```

```
f = 10.11 in [ 7.76, 12.59]   y = 11.84 in [ 7.11, 13.32]
f = 15.26 in [12.68, 17.02]   y = 14.93 in [11.82, 17.54]
f = 11.63 in [10.43, 13.76]   y = 11.38 in [ 9.56, 14.69]
credible intervals that hold f: 100%, prediction intervals that hold y: 97%
```

The draws themselves are there too, a row per observation, for any other summary:

```ruby
draws = model.bart_machine_get_posterior(x_test)
puts "#{draws.size} rows of #{draws.first.size} draws; P(f > 15) at the first row: #{draws.first.count { |v| v > 15 }.fdiv(draws.first.size)}"
```

```
100 rows of 1000 draws; P(f > 15) at the first row: 0.0
```

### Has the sampler converged?

`convergence` gives the split R-hat of Vehtari et al. (2021) and the effective sample sizes of the draws of sigma^2. An R-hat close to 1 (below
1.01 is the usual rule, and no more than 1.05) says that the chains agree.

A larger value, as here, says that the chains still differ in their sigma^2 after the burn-in. This diagnostic flags many BART fits whose
predictions are good all the same, as this one's are, so do not choose the burn-in by it alone: compare the error on held-out data for a few
values of `num_burn_in`, or use `num_warm_start: 10`, which starts the chains from good trees.

```ruby
p model.convergence
puts format("sigma^2: mean %.2f over %d draws", model.get_sigsqs.sum / model.get_sigsqs.size, model.get_sigsqs.size)
```

```
#<struct BartMachine::Convergence rhat=1.646085803200585, ess_bulk=6.800744427468185, ess_tail=17.003481773016993>
sigma^2: mean 1.00 over 1000 draws
```

`bart_machine_convergence_diagnostics` is R's `bart_machine_convergence_diagnostics()`: R-hat, effective sample sizes and Geweke z-scores of sigma^2, the
number of leaves and f(x) at rows of the training data (which a model does not keep, so they are given), and `puts` prints R's text.

```ruby
puts model.bart_machine_convergence_diagnostics(x_train, num_rows: 20)
```

```
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, all started from stumps
  sigsq        R-hat   1.646  ESS bulk       7  ESS tail      17  Geweke max|z|  8.53  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.097  ESS bulk      34  ESS tail      71  Geweke max|z|  5.12  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 20 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.186, max 1.707;  ESS bulk: min 6;  ESS tail: min 30
    20 of 20 rows with R-hat > 1.01: 1 (1.707), 116 (1.703), 85 (1.464), 22 (1.428), 95 (1.418), 158 (1.319), 200 (1.245), 137 (1.242), 11 (1.222), 127 (1.188), ...
    Geweke max|z|: median 3.91, max 8.58;  18 of 20 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 20 of 22 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

### Plots

Ruby has no graphics of its own, so the engine draws the plots of the R package itself. Every plot is a `BartMachine::Figure`: `png` and `save` give a
PNG file, `pixels` the raw RGBA bytes, `image` a `ChunkyPNG::Image` if that gem is loaded, and `description` what is drawn, for a plotting library.

```ruby
plots = BartMachine::Plots
figures = {
  "convergence.png" => plots.plot_convergence_diagnostics(model),
  "errors.png" => model.check_assumption_error_normality.figure,
  "fit.png" => plots.plot_y_vs_yhat(model, x_test, y[test], intervals: :prediction, in_sample: false),
  "sigsqs.png" => plots.sigsqs_histogram(model)
}
figures.each { |name, figure| figure.save(File.join(IMAGES, name), width: 900, height: 600) }
p figures["fit.png"]
```

```
#<BartMachine::Figure Out-of-Sample Fitted vs. Actual Values>
```

![Fitted against actual values with prediction intervals](images/fit.png)

The convergence diagnostics are those of R's `plot_convergence_diagnostics`: sigma^2 by iteration (burn-in and chains are marked), the share of
the proposals that were accepted, and the sizes and depths of the trees.

![Convergence diagnostics](images/convergence.png)

The normal QQ plot of the residuals is the `figure` of `check_assumption_error_normality`; that of `check_assumption_homoskedasticity(x_train)` shows them against
the fitted values (out of fold, if it tests those):

![Normal QQ plot of the residuals](images/errors.png)

![Posterior of sigma^2](images/sigsqs.png)

### Tests of the assumptions about the noise

`check_assumption_homoskedasticity`, `check_assumption_independence` and `check_assumption_error_normality` are R's `check_assumption_*()`. Small p-values speak against constant variance,
independence (along an `order:`, `groups:` or `coordinates:` of the rows) and normal noise.

```ruby
puts model.check_assumption_homoskedasticity(x_train, tests: %w[breusch_pagan white])
puts model.check_assumption_error_normality
```

```
         test  statistic  df  p_value    n
breusch_pagan     8.9778  10  0.53421  200
        white   0.077065   2   0.9622  200
            test   statistic  p_value    n
    shapiro_wilk     0.98899  0.12688  200
t_test_mean_zero  -0.0068444  0.99455  200
```

`summary_values` has the numbers of R's `summary()`; `tidy` and `glance` are R's `tidy()` and `glance()`.

```ruby
puts model.glance
```

```
{"pred_type" => "regression", "nobs" => 200, "num_predictors" => 10, "num_trees" => 50, "num_samples" => 1000, "num_chains" => 4, "rhat" => 1.7067926359229237, "sigma" => 0.9988525759130551, "rmse" => 0.5819817735736497, "r.squared" => 0.9877610447018708}
```

### Is the model right?

R's checks of fitted models are methods of every kind of model. They predict every row by a model of the other folds (`k_folds:`), or predict new data (`new_data:`, `new_y:`), and give R's numbers for
the same seed. `check_calibration` asks whether the responses are where their predictive distributions have them (or, of a classification, whether the predicted probabilities are the shares
that occur); small p-values speak against it. `check_posterior_predictive` compares statistics of the responses, also functions of yours, with those of responses that the model simulates.
`check_systematic_error_regions` looks for regions where the predictions are too low or too high on average, `check_extrapolation` for new rows that are unlike the training data, and
`log_predictive_density` compares models. `check_survival_predictions` and `check_causal_assumptions` are for models of survival and of causal effects.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

`puts` prints a check as R does. `table` has the numbers, a Hash with an Array per column, and `figure` is R's plot.

```ruby
puts model.check_calibration(x_train, seed: 1)
spread = ->(values) { values.max - values.min }
check = model.check_posterior_predictive(x_train, statistics: ["skewness", { spread: spread }], seed: 1)
check.table.values_at("statistic", "observed", "lower", "upper").transpose.each { |name, *numbers| puts "#{name}: %.2f, simulated %.2f to %.2f" % numbers }
```

```
      test  statistic df   p_value   n
1 location -0.2961786 NA 0.7670937 200
2   spread -0.3258167 NA 0.7445630 200
3 skewness -0.8075102 NA 0.4193726 200
4  omnibus  0.8459510  3 0.8384475 200
5 coverage  1.2210012  3 0.7479719 200

share of the responses in the 90% prediction interval, by the size of the prediction:
  from   to  n coverage lower upper
  1.44 10.6 50     0.90 0.786 0.957
 10.70 14.7 50     0.92 0.812 0.968
 14.72 17.6 50     0.94 0.838 0.979
 17.73 24.7 50     0.88 0.762 0.944
skewness: -0.15, simulated -0.27 to -0.02
spread: 25.17, simulated 23.37 to 28.67
```

## Classification

A response with two labels makes a classification. Strings, Symbols and `true`/`false` are labels; numbers are with `classification: true`.
`predict` gives the probability of the second label in sorted order, here `"low"`, unless `positive_class:` names the other.

```ruby
median = y.sort[n / 2]
labels = y.map { |v| v > median ? "high" : "low" }
classifier = BartMachine.bart_machine(x_train, labels[train], positive_class: "high", seed: 1, num_chains: 4, num_threads: 2)
p classifier.classes
p classifier.predict(x_test).first(4).map { |v| v.round(3) }
errors = BartMachine.classification_errors(labels[test].map { |v| v == "high" }, classifier.predict(x_test)) # "high": the class of the probabilities
puts format("accuracy: %.3f, Brier score: %.4f, log loss: %.4f", 1 - errors["misclassification_error"], errors["brier_score"], errors["log_loss"])
p classifier.calc_credible_intervals(x_test).first.map { |v| v.round(3) } # for the probability
```

```
["low", "high"]
[0.081, 0.549, 0.04, 0.23]
accuracy: 0.890, Brier score: 0.0814, log loss: 0.2732
[0.0, 0.606]
```

## Missing values and factors

A column of Strings is a factor: the trees split on an indicator per level. Missing values are an error unless `use_missing_data: true`. With it,
every split also learns to which side the missing values go, so no imputation is needed (Kapelner and Bleich 2015), and with
`missing_indicators: true` the trees can also split on whether a value is missing.

```ruby
data = x.slice("x1", "x2", "x3", "x4", "x5").transform_values(&:dup)
data["group"] = Array.new(n) { %w[a b c].sample(random: random) }
n.times do |i|
  data["x4"][i] = nil if random.rand < 0.15
  data["group"][i] = nil if random.rand < 0.05
end
y_groups = y.each_with_index.map { |v, i| v + (data["group"][i] == "c" ? 3 : 0) }

with_missing = BartMachine.bart_machine(rows.call(data, train), y_groups[train], use_missing_data: true, missing_indicators: true, seed: 1, num_chains: 4,
                                                                         num_threads: 2)
p with_missing.features
p with_missing.columns
```

```
["x1", "x2", "x3", "x4", "x5", "group_a", "group_b", "group_c", "M_x4", "M_group_a", "M_group_b", "M_group_c"]
{"x1" => nil, "x2" => nil, "x3" => nil, "x4" => nil, "x5" => nil, "group" => ["a", "b", "c"]}
```

New data may have missing values anywhere, and levels that the model has not seen. Such a level is none of the model's levels, which is not the
same as a missing value.

```ruby
new_rows = { "x1" => [0.5, 0.5], "x2" => [0.5, 0.5], "x3" => [0.5, 0.5], "x4" => [nil, 0.5], "x5" => [0.5, nil], "group" => ["c", "new level"] }
p with_missing.predict(new_rows).map { |v| v.round(2) }
```

```
[18.66, 13.74]
```

## Which predictors matter

The inclusion proportion of a feature is its share of all splits. It is a description, not a test.

```ruby
puts model.get_var_props_over_chain.map { |name, share| format("%s %.3f", name, share) }.join("  ")
```

```
x1 0.324  x2 0.230  x3 0.169  x4 0.151  x5 0.087  x6 0.003  x7 0.004  x8 0.001  x9 0.017  x10 0.014
```

`investigate_var_importance` averages the shares over several models with few trees, where the features have to compete for the splits, and gives their spread
(R: `investigate_var_importance`).

```ruby
small = { num_burn_in: 100, num_samples: 200, num_chains: 2, seed: 1, num_threads: 2 }
importance = BartMachine.investigate_var_importance(x_train, y[train], num_replicates: 5, num_trees: 20, **small)
puts importance.mean.sort_by { |_, share| -share }.first(5).map { |name, share| format("%s %.3f (sd %.3f)", name, share, importance.sd[name]) }
importance.figure.save(File.join(IMAGES, "importance.png"), width: 900, height: 500)
```

```
x4 0.235 (sd 0.020)
x2 0.232 (sd 0.042)
x1 0.200 (sd 0.031)
x3 0.184 (sd 0.044)
x5 0.105 (sd 0.008)
```

![Inclusion proportions](images/importance.png)

A permutation test asks whether columns matter given the others: their rows are permuted together, the model is built again, and the fit of the
real model is compared with the fits of the permuted ones (R: `cov_importance_test`).

```ruby
["x4", %w[x6 x7 x8 x9 x10]].each do |columns|
  test_result = BartMachine.cov_importance_test(x_train, y[train], columns, num_permutations: 39, num_trees: 20, **small)
  puts format("%-28s pseudo R^2 %.3f, p-value %.3f", Array(columns).join(" "), test_result.fit, test_result.p_value)
end
```

```
x4                           pseudo R^2 0.961, p-value 0.025
x6 x7 x8 x9 x10              pseudo R^2 0.961, p-value 0.475
```

With `stop_alpha:` the test stops as soon as the p-value cannot fall below it (R's early stop). `linearity_test` (R's) asks whether y
depends on x beyond a linear model: it tests all columns on the residuals of the least-squares regression, against models of those
residuals with random signs (sign flips, not permutations, so heteroskedastic noise does not look like non-linearity).

```ruby
linear = BartMachine.linearity_test(x_train, y[train], num_permutations: 39, stop_alpha: 0.05, num_trees: 20, **small)
puts format("linearity test: p-value %.3f after %d permutations", linear.p_value, linear.permuted_fits.size)
```

```
linearity test: p-value 0.025 after 39 permutations
```

Variable selection (Bleich et al. 2014) compares each feature's share of the splits with its shares when the response is permuted, by three rules
of increasing strictness: local, global SE and global max. The options of the models are given together as `options:`, because `num_trees` and
`alpha` belong to the selection here.

```ruby
chosen = BartMachine.var_selection_by_permute(x_train, y[train], num_replicates: 5, num_permutations: 40, num_trees: 20, alpha: 0.05, num_threads: 2,
                                                         options: { num_burn_in: 100, num_samples: 200, num_chains: 2, seed: 1 })
puts "local:      #{chosen.local.join(" ")}", "global SE:  #{chosen.global_se.join(" ")}", "global max: #{chosen.global_max.join(" ")}"
chosen.figure.save(File.join(IMAGES, "selection.png"), width: 900, height: 700)
```

```
local:      x4 x1 x3 x2
global SE:  x4 x1 x3 x2
global max: x4 x1 x3 x2
```

![Variable selection](images/selection.png)

`interaction_investigator` counts how often two features are split on in the same tree, one below the other, as in R. In Friedman's
function only x1 and x2 interact.

```ruby
pairs = BartMachine.interaction_investigator(x_train, y[train], num_replicates: 5, num_trees: 20, **small)
largest = pairs.features.each_index.to_a.combination(2).max_by { |i, j| pairs.mean[i][j] }
puts "the pair that interacts most: #{largest.map { |i| pairs.features[i] }.join(" and ")}"
pairs.figure(num_var_plot: 8).save(File.join(IMAGES, "interactions.png"), width: 900, height: 500)
```

```
the pair that interacts most: x1 and x2
```

![Interactions](images/interactions.png)

Which of the three rules to trust? `var_selection_by_permute_cv` (R: `var_selection_by_permute_cv`) lets cross-validation decide. The splits can also be counted by the trees
that use a feature, and the sparse prior has probabilities of its own:

```ruby
chosen_cv = BartMachine.var_selection_by_permute_cv(x_train, y[train], k_folds: 3, num_replicates: 2, num_permutations: 20, num_threads: small[:num_threads],
                                                               options: small.except(:num_threads))
puts "#{chosen_cv.best_method}: #{chosen_cv.important_vars_cv.join(", ")}"
puts "trees that use x4: #{model.get_var_props_over_chain(type: "trees")["x4"].round(3)}, split probability: #{model.split_probabilities["x4"].round(3)}"
```

```
local: x1, x2, x3, x4, x5
trees that use x4: 0.16, split probability: 0.149
```

## Partial dependence

The partial dependence of the prediction on a feature is its average over the data if the feature had a given value in every row. With the draws
it has a credible interval. R's `pd_plot` evaluates it at quantiles of the feature:

```ruby
sorted = x_train["x3"].sort
values = BartMachine::Plots::PD_QUANTILES.map { |q| sorted[(q * (sorted.size - 1)).round] }
dependence = model.pd_plot(x_train, "x3", values)
pd_draws = dependence.averages
puts "#{pd_draws.size} values x #{pd_draws.first.size} draws"
puts values.zip(pd_draws).map { |v, row| format("%.2f: %.1f", v, row.sum / row.size) }.join("  ")
dependence.figure.save(File.join(IMAGES, "pd.png"), width: 900, height: 500)
```

```
11 values x 1000 draws
0.08: 15.7  0.13: 15.4  0.22: 14.3  0.32: 13.6  0.43: 13.0  0.51: 12.8  0.61: 12.9  0.72: 13.3  0.79: 14.4  0.88: 16.3  0.94: 16.6
```

![Partial dependence on x3](images/pd.png)

## Cross-validation

`k_fold_cv` gives out-of-fold predictions for every combination of hyperparameters of a grid (`k`, `q`, `nu`, `alpha` and `num_trees`), with their errors
as R's `k_fold_cv()` computes them, and the number of the best point:

```ruby
cv = BartMachine.k_fold_cv(x_train, y[train], { k: [1, 2, 3, 5], num_trees: [20, 50] }, k_folds: 5, **small)
cv.points.zip(cv.oos_error).sort_by(&:last).first(4).each { |point, error| puts format("%-28s RMSE %.3f", point, error) }
puts "best: #{cv.points[cv.best]}"
```

```
{k: 2, num_trees: 50}        RMSE 1.623
{k: 3, num_trees: 50}        RMSE 1.653
{k: 5, num_trees: 50}        RMSE 1.672
{k: 2, num_trees: 20}        RMSE 1.824
best: {k: 2, num_trees: 50}
```

`bart_machine_cv` also builds the model of all rows with the best setting (R's `bartMachineCV()`). With `search:` it looks between the smallest and the largest of the values
instead of trying each: `"random"`, `"halving"` or `"bayesopt"`, with the work of `search_budget:` settings. `verbose: true` prints R's messages:

```ruby
tuned = BartMachine.bart_machine_cv(x_train, y[train], num_trees_cvs: [20, 50], k_cvs: [2, 5], nu_q_cvs: [[3, 0.9]], k_folds: 3, search: "random", search_budget: 3,
                                              verbose: true, **small)
stats = tuned.cv_stats
puts stats["k"].zip(stats["num_trees"], stats["oos_error"]).map { |k, m, error| format("k %.2f, %d trees: RMSE %.3f", k, m, error) }
puts tuned.model.inspect
```

```
  bartMachine CV searches (random) with the work of 3 settings
  bartMachine CV win: k: 3.65 nu, q: 3, 0.9 m: 35 
bartMachine initializing with 35 trees...
bartMachine vars checked...
bartMachine factors created...
bartMachine before preprocess...
bartMachine after preprocess... 10 total features...
bartMachine sigsq estimated...
Now building bartMachine for regression...
k 3.65, 35 trees: RMSE 1.750
k 2.33, 39 trees: RMSE 1.885
k 2.92, 23 trees: RMSE 2.038
#<BartMachine::Model regression, 35 trees, 200 draws, 10 features>
```

`rmse_by_num_trees` compares numbers of trees on rows that are held out at random (R: `rmse_by_num_trees`):

```ruby
by_trees = BartMachine.rmse_by_num_trees(x_train, y[train], [5, 10, 20, 50, 100], num_replicates: 3, **small)
puts by_trees.tree_counts.zip(by_trees.rmses.transpose).map { |m, errors_of| format("%d trees: %.2f", m, errors_of.sum / errors_of.size) }.join("  ")
by_trees.figure.save(File.join(IMAGES, "rmse.png"), width: 900, height: 500)
```

```
5 trees: 2.71  10 trees: 2.30  20 trees: 1.71  50 trees: 1.83  100 trees: 1.67
```

![RMSE by number of trees](images/rmse.png)

## Saving models, and sharing them with other languages

`bart_machine_save` writes a model in the engine's own format, which the packages for all languages read: a model built in Ruby predicts the same numbers in
Python, JavaScript, MATLAB and the others. The file holds the trees, what is needed to predict and the labels of the
classes, as texts, but not the training data. `Marshal` keeps labels that are not Strings as they are.

```ruby
require "tmpdir"

path = File.join(Dir.mktmpdir, "model.bart")
model.bart_machine_save(path)
loaded = BartMachine.bart_machine_load(path)
puts "#{File.size(path)} bytes; same predictions: #{loaded.predict(x_test) == y_hat}"

again = BartMachine.from_bytes(classifier.to_bytes)
p again.classes, Marshal.load(Marshal.dump(classifier)).classes
```

```
1331576 bytes; same predictions: true
["low", "high"]
["low", "high"]
```

A loaded model predicts and gives intervals, split counts and the draws of sigma^2. It has no record of its sampler, so the convergence plots
need the model that was fitted.

`bart_machine_save` and `to_bytes` write version 2 of the format, with compact trees, or for a classification version 3, with the labels of its classes. `version: 1` writes the layout of bartMachine 2.2, for programs that
read only that; `bart_machine_load` reads both:

```ruby
v1 = model.to_bytes(version: 1)
puts "#{v1.bytesize} bytes in version 1, #{model.to_bytes.bytesize} in version 2; same predictions: #{BartMachine.from_bytes(v1).predict(x_test) == y_hat}"
```

```
3776384 bytes in version 1, 1331576 in version 2; same predictions: true
```

## More than two classes

A response with three or more classes makes a `MulticlassModel`, as R's `bartMachine()` does with a factor of more than two levels (or call
`BartMachine.bart_machine_multiclass`). `multiclass_method:` is `"probit_independent"` (the default, as in R: a probit model per class, normalized), `"sequential"`
(binary models one after the other, in `class_order:`) `"probit"` (the multinomial probit, with a `reference_class:`) or
`"logit"` (multinomial logistic regression, Murray 2021). The file holds the labels
of the classes, so a loaded model has them.

```ruby
size = Array.new(n) { |i| s = x["x1"][i] + x["x2"][i]; s < 0.8 ? "small" : (s < 1.2 ? "medium" : "large") }
multi = BartMachine.bart_machine(rows.call(x, train), size[train], num_trees: 20, seed: 1, num_chains: 2, num_threads: 2)
p multi, multi.classes
p multi.predict(rows.call(x, 200...203)).map { |row| row.map { |v| v.round(2) } }, multi.predict_class(rows.call(x, 200...203))
e = multi.errors(size[test], multi.predict(x_test))
puts format("misclassified out of sample: %.3f, Brier score: %.3f", e["misclassified"][0], e["brier"][0])
p BartMachine.from_bytes(multi.to_bytes).predict_class(rows.call(x, 200...203))
```

```
#<BartMachine::MulticlassModel probit_independent, 3 classes, 20 trees, 1000 draws, 10 features>
["large", "medium", "small"]
[[0.26, 0.43, 0.31], [0.01, 0.4, 0.6], [0.5, 0.47, 0.04]]
["medium", "small", "large"]
misclassified out of sample: 0.110, Brier score: 0.215
["medium", "small", "large"]
```

R's `investigate_var_importance()`, `pd_plot()` and `cov_importance_test()` of such a model: the share of every feature in the splits of each forest, the
probability of every class along a feature (whose `figure` has a panel per class) and the permutation test, of the Brier score.

```ruby
importance = multi.investigate_var_importance
p importance.forests, importance.mean.transform_values { |v| v.round(3) }
draws = multi.pd_plot(rows.call(x, train), "x1", [0.1, 0.9]).averages   # [value][draw][class]
p draws.map { |of_value| of_value.transpose.map { |v| (v.sum / v.size).round(2) } }
t = BartMachine.cov_importance_test(rows.call(x, train), size[train], "x1", num_permutations: 9, num_trees: 20, seed: 1, num_chains: 2, num_threads: 2)
puts format("Brier score %.3f, p-value %.1f", t.fit, t.p_value)
```

```
["large", "medium", "small"]
{"x1" => 0.322, "x2" => 0.338, "x3" => 0.008, "x4" => 0.014, "x5" => 0.077, "x6" => 0.007, "x7" => 0.064, "x8" => 0.012, "x9" => 0.137, "x10" => 0.022}
[[0.03, 0.3, 0.67], [0.71, 0.21, 0.08]]
Brier score 0.127, p-value 0.1
```

## Causal effects, survival, recurrent events, hurdle models and counts

Six models of bartMachine 2.3 are built on these fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
`bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`: `BartMachine.bart_machine_causal`, `bart_machine_survival`,
`bart_machine_competing_risks`, `bart_machine_recurrent`, `bart_machine_hurdle` and `bart_machine_count` (Poisson or
negative binomial counts, with the exposures of the rows: `predict(x, exposure: 10)`). Each takes the covariates as `bart_machine` does, its responses, every option of `bart_machine` (for each
of its forests) and options of its own. Results are Hashes under the engine's names, which are R's where R has them: a vector is an Array, a matrix
an Array of rows. Saved models are files of version 3 of the format, which R's `bart_machine_load()` reads too, and `BartMachine.bart_machine_load` returns the
right class for a file of any kind.

The effect of a binary treatment, with a probit model of the propensity score (Hill 2011):

```ruby
units = 200
w = { "age" => Array.new(units) { 20 + 50 * random.rand }, "dose" => Array.new(units) { random.rand }, "site" => Array.new(units) { %w[north south].sample(random: random) } }
treated = w["dose"].map { |d| random.rand < 1 / (1 + Math.exp(-(d - 0.5) * 3)) ? 1 : 0 }
outcome = Array.new(units) { |i| w["age"][i] / 20 + treated[i] * (1 + w["dose"][i]) + 0.5 * normal.call }
small = { num_trees: 20, num_burn_in: 100, num_samples: 200, num_chains: 2, seed: 1, num_threads: 2 }
first = ->(k) { w.transform_values { |v| v.first(k) } }

causal = BartMachine.bart_machine_causal(w, treated, outcome, **small)
p causal
e = causal.estimates
e["estimand"].each_with_index { |name, i| puts format("%s %6.3f (%.3f, %.3f), n = %d", name, e["estimate"][i], e["lower"][i], e["upper"][i], e["n"][i]) }
effects = causal.predict(first.call(3))
puts "individual effects: #{effects["cate_mean"].map { |v| v.round(2) }}"
```

```
#<BartMachine::CausalModel causal, forests outcome, propensity, 200 draws, 4 features>
ATE  1.578 (1.423, 1.731), n = 200
ATT  1.659 (1.484, 1.823), n = 106
ATC  1.487 (1.337, 1.647), n = 94
individual effects: [1.57, 1.8, 1.81]
```

Survival on a grid of times (Sparapani et al. 2016): the curves of new rows, the median survival time (`Infinity` where a curve stays above 1/2),
the restricted mean survival time, and hazard ratios between two sets of rows. With event codes 1, 2, ... `bart_machine_competing_risks` models each
type of event and adds the cumulative incidence.

```ruby
time = w["dose"].map { |d| (-Math.log(1 - random.rand) / Math.exp(d)).round(3) + 0.01 }
event = Array.new(units) { random.rand < 0.7 ? 1 : 0 }
survival = BartMachine.bart_machine_survival(w, time, event, num_time_points: 10, **small)
curves = survival.predict(first.call(3))
puts "grid: #{curves["times"].map { |t| t.round(2) }}"
puts "survival of row 1: #{curves["survival_mean"].map { |r| r[0].round(3) }}"
puts "RMST: #{curves["rmst_mean"].map { |v| v.round(3) }}, median: #{curves["median_estimate"].map { |v| v.round(3) }}"
high, low = w.merge("dose" => [0.9] * units), w.merge("dose" => [0.1] * units)
puts "hazard ratio of dose 0.9 to 0.1 over the grid: #{survival.bart_machine_hazard_ratio(high, low)["mean"].last.round(3)}"

cause = event.each_with_index.map { |ev, i| ev.zero? ? 0 : (random.rand < w["dose"][i] ? 2 : 1) }
risks = BartMachine.bart_machine_competing_risks(w, time, cause, num_time_points: 10, **small)
p risks.roles
```

```
grid: [0.08, 0.15, 0.23, 0.32, 0.42, 0.54, 0.72, 1.0, 1.45, 3.2]
survival of row 1: [0.913, 0.852, 0.797, 0.722, 0.655, 0.558, 0.462, 0.371, 0.258, 0.101]
RMST: [1.283, 1.257, 1.081], median: [0.72, 0.72, 0.535]
hazard ratio of dose 0.9 to 0.1 over the grid: 1.16
["event_1", "event_2"]
```

Recurrent events (Sparapani et al. 2020) take each subject's event times and end of follow-up, and predictions take new histories. A hurdle
model is a probit model of a zero and a regression of the positive values:

```ruby
finish = Array.new(units) { (2 + 3 * random.rand).round(2) }
histories = finish.map { |e| Array.new((2 * random.rand).floor) { (0.01 + (e - 0.01) * random.rand).round(2) }.uniq.sort }
recurrent = BartMachine.bart_machine_recurrent(w, histories, finish, **small) # the grid: every distinct time
expected = recurrent.predict(first.call(3), histories.first(3), finish.first(3))
puts "expected events by the end of follow-up: #{expected["expected_mean"].map { |v| v.round(2) }}, observed: #{histories.first(3).map(&:size)}"

amount = Array.new(units) { |i| random.rand < w["dose"][i] ? Math.exp(w["age"][i] / 50 + 0.3 * normal.call) : 0.0 }
hurdle = BartMachine.bart_machine_hurdle(w, amount, **small)
h = hurdle.predict(first.call(3))
%w[mean lower upper prob_zero positive_mean].each { |k| puts format("%-14s %s", k, h[k].map { |v| v.round(3) }) }

path = File.join(Dir.mktmpdir, "hurdle.bart")
hurdle.bart_machine_save(path)
again = BartMachine.bart_machine_load(path)
puts "#{again.class}, same predictions: #{again.predict(first.call(3))["mean"] == h["mean"]}"
```

```
expected events by the end of follow-up: [0.71, 1.4, 0.4], observed: [0, 0, 0]
mean           [1.0, 2.294, 1.957]
lower          [0.461, 1.727, 1.547]
upper          [1.642, 2.78, 2.476]
prob_zero      [0.62, 0.194, 0.07]
positive_mean  [2.628, 2.845, 2.105]
BartMachine::HurdleModel, same predictions: true
```

`summary_values` holds what the file stores besides the trees (for the causal model the estimates, for survival the grid and the counts) and
`fit_results` what only fitting gives at the training rows (for the causal model the individual effects, for survival the person-time
records); a loaded model has no `fit_results`. `puts model` prints R's `print()` of the model (also `summary`).

## Linear parts, groups, censored and ordinal responses, unequal noise

`bart_machine_extended` adds to the trees what R's `bartMachine()` has under the same names: columns that enter linearly (`linear_covariates:`), an intercept for every
level of a factor (`random_intercepts:`), responses known only to lie above a value (`censored:`) or in an interval (`y_upper:`), and noise whose standard
deviation depends on the predictors (`heteroskedastic: true`). The parts can be combined. The predictions are a Hash of named results:

```ruby
school = Array.new(n) { %w[a b c d].sample(random: random) }
scores = Array.new(n) { |i| y[i] + { "a" => -3, "b" => -1, "c" => 1, "d" => 3 }[school[i]] }
pupils = x.slice("x1", "x2", "x3", "x4", "x5").merge("school" => school)
mixed = BartMachine.bart_machine_extended(rows.call(pupils, train), scores[train], linear_covariates: ["x4"], random_intercepts: "school", **small)
part = mixed.get_linear_part
puts format("slope of x4: %.2f", part["beta"].sum(&:first) / mixed.num_samples)
mixed.groups.each_with_index { |g, j| puts format("intercept of school %s: %.2f", g, part["random_intercepts"].sum { |draw| draw[j] } / mixed.num_samples) }
p mixed.predict(rows.call(pupils, test)).keys
```

```
slope of x4: 10.49
intercept of school a: -3.83
intercept of school b: -1.34
intercept of school c: 0.39
intercept of school d: 3.02
["mean", "lower", "upper", "prediction_lower", "prediction_upper", "sd_mean", "y_hat"]
```

A model of censored times takes their logarithm; `bart_machine_aft_survival` turns its predictions into survival curves:

```ruby
time = f.map { |v| Math.exp(v / 10 + 0.3 * normal.call) }
limit = Array.new(n) { 1 + 8 * random.rand }
aft = BartMachine.bart_machine_extended(x_train, time.zip(limit).first(200).map { |pair| Math.log(pair.min) }, censored: time.zip(limit).first(200).map { |t, l| t > l }, **small)
curves = aft.bart_machine_aft_survival(rows.call(x, 200..200), [1, 2, 4, 8])
puts curves["survival_mean"].map { |row| row.first.round(3) }.inspect
```

```
[1.0, 0.906, 0.242, 0.005]
```

`bart_machine_ordinal` models a response of ordered levels, given from the lowest:

```ruby
level = y.map { |v| v < 11 ? "low" : v < 17 ? "middle" : "high" }
ordinal = BartMachine.bart_machine_ordinal(x_train, level[train], %w[low middle high], **small)
right = ordinal.predict_class(x_test).zip(level[test]).count { |a, b| a == b }
puts "#{right} of #{level[test].size} levels are predicted right"
puts ordinal.predict(rows.call(x, 200..202))["class_probs"].map { |row| row.map { |v| v.round(3) }.inspect }
```

```
78 of 100 levels are predicted right
[0.597, 0.382, 0.021]
[0.016, 0.453, 0.531]
[0.2, 0.728, 0.073]
```

## Errors that are not normal

`nonparametric_errors: true` (R's option) models the errors by a Dirichlet-process mixture of normals, estimated with the trees: they may be skewed, have several modes or
heavy tails, but their distribution is the same at every x. The model is an `ExtendedModel`; its predictions are E(y | x) and its prediction intervals are quantiles of the
mixture. `get_error_density` gives the estimated density of the errors with its credible intervals, and the number of clusters in every draw. It goes with
`linear_covariates:`, but with none of the other parts, nor with `response_transform:` or `num_warm_start:`.

## Bayesian causal forests

`bart_machine_bcf` (R: `bart_machine_bcf`) gives the effect of a binary treatment trees of its own, shallower than those of the rest, so that the effect is not shrunk
towards what the covariates do to the response. Without `propensity:` it estimates the propensity scores first. Missing values of the covariates, also of new rows, are
imputed from the other covariates by models of their own (`impute: false`: they are an error); the file of a model does not hold these, so a loaded model needs rows without missing values.

```ruby
treatment = Array.new(n) { |i| random.rand < 0.3 + 0.4 * x["x4"][i] ? 1 : 0 }
outcome = Array.new(n) { |i| y[i] + treatment[i] * (2 + 2 * x["x1"][i]) }          # the average effect is about 3
forest = BartMachine.bart_machine_bcf(x, treatment, outcome, num_trees: 50, num_effect_trees: 20, num_burn_in: 100, num_samples: 200, num_chains: 2, seed: 1)
puts forest
e = forest.estimates
puts e["estimand"].each_index.map { |j| format("%s %.2f [%.2f, %.2f]", e["estimand"][j], e["estimate"][j], e["lower"][j], e["upper"][j]) }
puts forest.bcf_effects(rows.call(x, 0...3))["cate_mean"].map { |v| v.round(2) }.inspect
```

```
Bayesian causal forest (bartMachine) with 50 trees for mu(x) and 20 for the effect b(x)
training rows: 300  treated: 166 
ATE (mean of b(x) over the training rows): 3.003, 95% interval [2.71, 3.377]
ATE 3.00 [2.71, 3.38]
ATT 3.11 [2.83, 3.42]
ATC 2.87 [2.43, 3.33]
[2.8, 3.62, 2.49]
```

Models of both kinds are saved and loaded as the others, and R reads their files.

## Speed and threads

The chains run in parallel, one per thread, and so do predictions and the functions that build many models. `num_threads` is the number of
processors by default. Ruby's global lock is released while the engine works, so other threads go on, and Ctrl+C, `Timeout` and `Thread#raise`
stop every long call. A `progress` function gets the share of the work that is done, and stops it by returning `false`:

```ruby
shares = []
start = Process.clock_gettime(Process::CLOCK_MONOTONIC)
BartMachine.bart_machine(x_train, y[train], seed: 1, num_chains: 4, num_threads: 2, progress: ->(share) { shares << share })
seconds = Process.clock_gettime(Process::CLOCK_MONOTONIC) - start
puts format("%.2f s for 200 rows, 10 columns, 50 trees, 4 chains of 250 + 250 iterations on 2 threads; %d reports", seconds, shares.size)

begin
  BartMachine.bart_machine(x_train, y[train], num_samples: 10_000_000, progress: ->(share) { share < 0.0001 })
rescue BartMachine::Interrupted => e
  puts "stopped: #{e.class}"
end
```

```
0.03 s for 200 rows, 10 columns, 50 trees, 4 chains of 250 + 250 iterations on 2 threads; 1 reports
stopped: BartMachine::Interrupted
```

More chains than threads take longer, since every chain repeats the burn-in; fewer leave processors idle. With thousands of rows, prefer several
chains of fewer draws each to one long chain. Data are converted from Ruby Arrays on every call, which costs more than the engine's work for
small predictions: predict many rows in one call.

## How to cite

Please cite the article that describes the method and its implementation:

> Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
> 70(4), 1-40. doi:10.18637/jss.v070.i04

and, for the method, Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian Additive Regression Trees. *The Annals of Applied
Statistics*, 4(1), 266-298. For missing data: Kapelner and Bleich (2015), *Canadian Journal of Statistics* 43(2). For variable selection: Bleich,
Kapelner, George and Jensen (2014), *The Annals of Applied Statistics* 8(3).
