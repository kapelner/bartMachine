# bartmachine: the vignette in Ruby

This is the counterpart, for the Ruby gem `bartmachine`, of the vignette of the R package bartMachine (Kapelner and Bleich 2016, *Journal of
Statistical Software* 70(4), <https://doi.org/10.18637/jss.v070.i04>, brought up to date for version 2.3.0). It has the same sections, data,
settings and seeds, with Ruby code. It is made from `guide/vignette.src.md` (edit that file, not this one) by `ruby -Ilib guide/build_vignette.rb`, which runs every Ruby block in
order and puts what it printed below it, so the outputs are real. The engine is the same C++ code in both languages, so every number below equals the
number that R's vignette prints: `guide/check_vignette.py` builds this file and compares them. Where the gem lacks a function of R's, the text says so.

The sections that do not depend on the language, the overview of BART (its model, priors, posterior and classification) and the appendix on the
Metropolis-Hastings steps, are in [vignette_theory.md](vignette_theory.md), with their mathematics: YARD does not show formulas, GitHub does. The
build copies that file from the repository (`bindings/vignette/theory.md`); it is not written by hand.

## Introduction

Ensemble-of-trees methods such as random forests and stochastic gradient boosting are popular choices for forecasting in regression and
classification. Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) depart from them in that they rest on a Bayesian
probability model rather than a pure algorithm. bartMachine implements BART in C++, with many features for data analysis: credible and prediction
intervals, convergence diagnostics, variable importance and permutation tests, interaction detection, variable selection (Bleich et al. 2014),
informed priors on covariates, missing data (Kapelner and Bleich 2015), and models that can be saved and read in every language of the package.

The gem puts that engine behind plain Ruby objects. Data are a Hash with a column per name (Arrays); a column of Strings is a factor, and `nil` is a
missing value. Results are Arrays and Hashes. Ruby has no graphics of its own, so the engine draws the plots of the R package as PNG files.

    gem install bartmachine        # once the gem is on RubyGems.org

From a checkout of the repository: `cd ruby; bundle install; bundle exec rake compile` (see the README).

To cite the gem or this vignette, please cite the article above.

## Overview of BART

See [vignette_theory.md](vignette_theory.md), sections "Overview of BART", "Priors and Likelihood", "Posterior Distribution and Prediction" and "BART
for Classification". In short: y = T_1(x) + ... + T_m(x) + e, a sum of m regression trees plus normal noise with variance sigma^2; priors keep every
tree small, and a Metropolis-within-Gibbs sampler draws the trees and sigma^2 from their posterior, one tree at a time on the residuals of the others.
For a response with two classes the sum of trees is the probit of the probability of one of them.

## Speed, threads and chains

The engine is parallelized with OpenMP: a model's Gibbs chains run on separate threads, and so do the blocks of records of predictions and
intervals, and the many models of cross-validation, the permutation tests and variable selection. Each chain draws `num_samples / num_chains`
(rounded up) posterior samples after its own burn-in of `num_burn_in` iterations; the samples of all chains are pooled.

In R, the number of cores is set once for the session (`set_bart_machine_num_cores(4)`), and a model built without `num_chains` gets one chain per
core. In Ruby every call that computes takes `num_threads:` (by default as many as there are processors), and the number of chains is an option of
the model, `num_chains:`, which is 1 unless given. **The number of threads never changes a result; the number of chains does.** R's vignette runs on
4 cores, so every model below that R builds with its default number of chains is built here with `num_chains: 4`, and the models that R's functions
build with one chain (the fold models of cross-validation for regression, and the models on permuted responses for variable selection) get
`num_chains: 1`. With a `seed:` and `num_chains:`, a model is the same on every machine, for any number of threads, and in every language.

Every long call can be stopped with Ctrl+C, `Timeout` or `Thread#kill`, and a `progress:` function can report on it or stop it. Models are freed by the
garbage collector. R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it.

## Features for regression

### Computing parameters

We load the gem. The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`), written by R with 17 significant digits so
that every language reads the same numbers. The automobile data (from the UCI Machine Learning Repository, n = 201, first explored by Kibler et al.
1989) has 25 features and the log price of each car; we drop the rows with missing values for now (41 rows, retained later). R drops the levels of a
factor that no remaining row has; the gem takes the levels of a factor from the values that its rows have, so it does the same.

Below, `THREADS` is the number of threads this machine allows: a shared machine says so in `BARTMACHINE_THREADS`.

```ruby
require "bartmachine"
require "csv"
require "digest"
require "fileutils"
require "json"
require "net/http"
require "tmpdir"

DATA_DIR = File.expand_path("../../bindings/vignette/data", __dir__)
THREADS = Integer(ENV.fetch("BARTMACHINE_THREADS", Etc.nprocessors))

# the numbers that guide/check_vignette.py compares with R's, by the line of the block of R's vignette
NUMBERS = {}
def check(line, **values)
  values.each do |name, v|
    v = Array(v).flatten
    NUMBERS[line.to_s] ||= {}
    NUMBERS[line.to_s][name.to_s] = v.first.is_a?(String) ? v : v.map { |x| x == true ? 1.0 : x == false ? 0.0 : x.to_f }
  end
end

# A CSV file as a Hash of columns: a column is numeric if every value that is there reads as a number; an empty value is missing (nil)
def read(name)
  table = CSV.read(File.join(DATA_DIR, name), headers: true)
  table.headers.to_h do |column|
    values = table[column].map { |v| v.nil? || v.empty? ? nil : v }
    numeric = values.compact.all? { |v| Float(v, exception: false) }
    [column, numeric ? values.map { |v| v && Float(v) } : values]
  end
end

# the rows without missing values (R's na.omit())
def complete(data)
  keep = data.values.first.each_index.select { |i| data.values.all? { |column| !column[i].nil? } }
  data.transform_values { |column| column.values_at(*keep) }
end

def rows(data, indices) = data.transform_values { |column| column.values_at(*indices) }
def without(data, *names) = data.reject { |name, _| names.include?(name) }
def mean(v) = v.sum / v.size

automobile = complete(read("automobile.csv"))
y = automobile["log_price"]
x = without(automobile, "log_price")
puts "bartmachine #{BartMachine::VERSION}, engine #{BartMachine.engine_version}; #{y.size} rows, #{x.size} columns"
```

```
bartmachine 0.1.0, engine 2.3.0; 160 rows, 24 columns
```

### Model building

The default hyperparameters follow Chipman et al. (2010): m = 50 trees, alpha = 0.95, beta = 2, k = 2, q = 0.9, nu = 3, the GROW / PRUNE / CHANGE
steps with probabilities 28% / 28% / 44%, 250 burn-in iterations and 1,000 posterior samples. `BartMachine.default_options` lists them all.

```ruby
bart_machine = BartMachine.fit(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
p bart_machine
```

```
#<BartMachine::Model regression, 50 trees, 1000 draws, 41 features>
```

R's `print` of a model summarizes it. The Ruby model has the parts; the function below puts them together as R does: the estimate of sigma^2 by
ordinary least squares that sets the prior of sigma^2 (computed here in plain Ruby, as the engine computes it: with a missing value replaced by the
mean of its column, and the variance of the residuals with divisor n - 1), the average of the sigma^2 draws (by `BartMachine.reduce`, the engine's
sums and means, which add in R's order, so that the bits match), their split R-hat over the chains, and
the in-sample errors with the t-test of zero mean of the residuals. The gem has no Shapiro-Wilk test of its own; the engine computes it for the QQ plot
of the residuals (`BartMachine::Plots.error_assumptions`), whose title gives its p value to 3 decimals, and we read it from there.

```ruby
# The model's features as numbers: numeric columns, a 0/1 column per level of a factor, and M_<column>, whether a value is missing
def design(model, x)
  columns = {}
  x.each do |name, values|
    if values.compact.first.is_a?(String)
      values.compact.uniq.each { |level| columns["#{name}_#{level}"] = values.map { |v| v.nil? ? nil : (v == level ? 1.0 : 0.0) } }
    else
      columns[name] = values
    end
    columns["M_#{name}"] = values.map { |v| v.nil? ? 1.0 : 0.0 }
  end
  model.features.map do |feature|
    column = columns.fetch(feature)
    present = column.compact
    column.map { |v| v.nil? ? mean(present) : v }   # a missing value is replaced by the mean of its column
  end
end

# The residuals of least squares with an intercept, by modified Gram-Schmidt, which skips columns that the others already span
def ols_residuals(model, x, y)
  r = y.map(&:to_f)
  basis = []
  ([Array.new(y.size, 1.0)] + design(model, x)).each do |column|
    v = column.dup
    norm0 = Math.sqrt(v.sum { |e| e * e })
    2.times { basis.each { |q| d = q.zip(v).sum { |a, b| a * b }; v = v.zip(q).map { |a, b| a - d * b } } }
    norm = Math.sqrt(v.sum { |e| e * e })
    next if norm <= 1e-9 * [norm0, 1e-300].max

    q = v.map { |e| e / norm }
    basis << q
    d = q.zip(r).sum { |a, b| a * b }
    r = r.zip(q).map { |a, b| a - d * b }
  end
  r
end

def variance(v) = v.sum { |e| (e - mean(v))**2 } / (v.size - 1)

# The regularized incomplete beta function I_x(a, b), by its continued fraction (Numerical Recipes)
def incomplete_beta(x, a, b)
  return 0.0 if x <= 0
  return 1.0 if x >= 1

  front = Math.exp(Math.lgamma(a + b)[0] - Math.lgamma(a)[0] - Math.lgamma(b)[0] + a * Math.log(x) + b * Math.log(1 - x))
  return 1 - incomplete_beta(1 - x, b, a) if x > (a + 1) / (a + b + 2)

  c, d = 1.0, 1 - (a + b) * x / (a + 1)
  d = 1 / d
  f = d
  (1..300).each do |m|
    2.times do |odd|
      num = odd.zero? ? m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m)) : -(a + m) * (a + b + m) * x / ((a + 2 * m) * (a + 2 * m + 1))
      d = 1 / (1 + num * d)
      c = 1 + num / c
      f *= c * d
    end
    break if (c * d - 1).abs < 1e-15
  end
  front * f / a
end

# The p value of the t-test that the mean of v is 0 (R's t.test)
def t_test(v)
  t = mean(v) / Math.sqrt(variance(v) / v.size)
  df = v.size - 1.0
  incomplete_beta(df / (df + t * t), df / 2, 0.5)
end

def shapiro_from_figure(model, x, y)
  title = BartMachine::Plots.error_assumptions(model, x, y, num_threads: THREADS).description.first["panels"].first["title"]
  Float(title[/normality of residuals: ([\d.e-]+)/, 1])
end

def summary(model, x, y, line)
  y_hat = model.predict(x, num_threads: THREADS)
  e = y.zip(y_hat).map { |a, b| a - b }
  errors = BartMachine.regression_errors(y, y_hat) # by the engine, as R's
  r = model.convergence
  numbers = { sig_sq_est: variance(ols_residuals(model, x, y)), sigsq: BartMachine.reduce(model.sigsqs, of_rows: false, mean: true)[0], rhat: r.rhat,
              L1: errors["L1_err"], L2: errors["L2_err"], rmse: errors["rmse"], rsq: errors["PseudoRsq"],
              shapiro3: shapiro_from_figure(model, x, y), ttest: t_test(e) }
  check(line, **numbers)
  puts "bartmachine for regression: n = #{y.size}, p = #{model.features.size}, #{model.num_trees} trees, #{model.num_chains} chains, " \
       "#{model.num_burn_in} burn-in and #{model.num_samples} posterior samples"
  puts format("sigsq est for y beforehand: %.3f", numbers[:sig_sq_est])
  puts format("avg sigsq estimate after burn-in: %.5f", numbers[:sigsq])
  puts format("split R-hat for sigsq: %.3f (%d chains)", r.rhat, model.num_chains)
  puts format("in-sample statistics: L1 = %.2f, L2 = %.2f, rmse = %.2f, Pseudo-Rsq = %.4f", *numbers.values_at(:L1, :L2, :rmse, :rsq))
  puts format("p-val for shapiro-wilk test of normality of residuals: %.3f (to 3 decimals, from the QQ plot)", numbers[:shapiro3])
  puts format("p-val for zero-mean noise: %.5f", numbers[:ttest])
end

summary(bart_machine, x, y, 599)
```

```
bartmachine for regression: n = 160, p = 41, 50 trees, 4 chains, 250 burn-in and 1000 posterior samples
sigsq est for y beforehand: 0.014
avg sigsq estimate after burn-in: 0.00756
split R-hat for sigsq: 1.259 (4 chains)
in-sample statistics: L1 = 7.99, L2 = 0.64, rmse = 0.06, Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.037 (to 3 decimals, from the QQ plot)
p-val for zero-mean noise: 0.98717
```

The model has 41 features, as in R: the numeric columns and one indicator per level of each factor. The split R-hat above 1.01 says that the chains
disagree (see "Multiple chains and convergence diagnostics" below). Normality of the residuals is rejected at the 5% level (R gives p = 0.00545);
the next sections look at it more closely, for a better model.

Out-of-sample statistics come from k-fold cross-validation. `BartMachine.cross_validate` returns the out-of-fold predictions of every point of a grid
of hyperparameters (here one point, the defaults), for a comparison by any loss. As R's `k_fold_cv`, it draws the folds from the seed; for a
regression R builds the fold models with one chain, so we give `num_chains: 1`.

```ruby
# L1, L2, RMSE and pseudo-R^2, by the engine as R's
def errors(y, y_hat) = BartMachine.regression_errors(y, y_hat).transform_keys(&:to_sym)

cv = BartMachine.cross_validate(x, y, num_folds: 10, seed: 1, num_chains: 1, num_threads: THREADS)
y_hat = cv.predictions.map(&:first)
oos = errors(y, y_hat)
check(651, y_hat: y_hat, **oos)
p y_hat.first(7).map { |v| v.round(6) }
p oos.transform_values { |v| v.round(7) }
```

```
[9.368162, 9.821278, 9.844347, 9.904186, 9.633653, 9.653557, 9.82217]
{L1_err: 15.7880918, L2_err: 2.6568461, rmse: 0.1288615, PseudoRsq: 0.9141678}
```

The pseudo-R^2 is lower out of sample than in sample, so the model overfits slightly (the training sets of cross-validation are also 10% smaller).
Folds can also be given, as `folds:` (the fold of every row).

How the number of trees m affects the out-of-sample error is shown by `BartMachine.rmse_by_num_trees`, which builds models with each number of trees
on random splits of the data. R's figure was made with 200 replicates and up to 5,000 trees, which takes about an hour; below are the gem's defaults
(up to 200 trees, 4 replicates), with R's settings for these models.

```ruby
IMAGES = File.join(__dir__, "images")
def picture(figure, name, width: 900, height: 600)
  figure.save(File.join(IMAGES, "vignette_#{name}.png"), width: width, height: height)
end

rmses = BartMachine.rmse_by_num_trees(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
picture(rmses.figure, "rmse_by_num_trees", height: 500)
```

![RMSE by number of trees](images/vignette_rmse_by_num_trees.png)

The error falls quickly up to about m = 50 and only slowly after that, which is why 50 is the default.

Other hyperparameters may help. R's `bartMachineCV` builds the model with the lowest out-of-fold RMSE (5 folds) over a grid that crosses m in {50,
200}, k in {2, 3, 5} and (nu, q) in {(3, 0.90), (3, 0.99), (10, 0.75)}. The gem has no such function, but `cross_validate` does the work: a grid can
be an Array of points, which pairs nu with q, and the winner is then fitted with `fit`. As in R, the folds come from the seed, the fold models of a
regression have one chain, and settings that differ only in (nu, q) share one model per fold whose draws are reweighted. The list is in R's order
(the number of trees varying fastest), so that ties go the same way.

```ruby
NU_Q = [[3, 0.9], [3, 0.99], [10, 0.75]].freeze

def cv_model(x, y, k_cvs: [2, 3, 5], num_trees_cvs: [50, 200], alpha_cvs: [0.95], seed: 1, **options)
  points = alpha_cvs.product(k_cvs, NU_Q, num_trees_cvs).map { |alpha, k, (nu, q), m| { num_trees: m, nu: nu, q: q, k: k, alpha: alpha } }
  cv = BartMachine.cross_validate(x, y, points, num_folds: 5, seed: seed, num_chains: 1, num_threads: THREADS, **options)
  rmse = points.each_index.map { |j| BartMachine.regression_errors(y, cv.predictions.map { |row| row[j] })["rmse"] }
  best = rmse.each_index.min_by { |j| [rmse[j], j] }
  cv_stats = points.each_with_index.map { |point, j| point.merge(oos_error: rmse[j]) }.sort_by.with_index { |s, j| [s[:oos_error], j] }
  model = BartMachine.fit(x, y, seed: seed, num_chains: 4, num_threads: THREADS, **points[best], **options)
  [model, points[best], cv_stats]
end

bart_machine_cv, best, cv_stats = cv_model(x, y)
check(737, k: best[:k], nu: best[:nu], q: best[:q], num_trees: best[:num_trees])
p best
```

```
{num_trees: 200, nu: 3, q: 0.99, k: 2, alpha: 0.95}
```

The cross-validated model has more trees. Its in-sample errors are lower than those of the default model, and its out-of-sample errors are slightly
lower (this slightly favors it, as its hyperparameters were chosen on the same data):

```ruby
cv = BartMachine.cross_validate(x, y, num_folds: 10, seed: 1, num_chains: 1, k: 2, nu: 3, q: 0.99, num_trees: 200, num_threads: THREADS)
oos = errors(y, cv.predictions.map(&:first))
check(761, **oos)
p oos.transform_values { |v| v.round(7) }
```

```
{L1_err: 15.1241, L2_err: 2.3842899, rmse: 0.122073, PseudoRsq: 0.922973}
```

The hyperparameter alpha of the tree prior can be cross-validated too. Here we add the value 0.5, which favors smaller trees; the lowest out-of-fold
RMSE at each value of alpha:

```ruby
_, _, cv_stats_alpha = cv_model(x, y, alpha_cvs: [0.5, 0.95])
lowest = cv_stats_alpha.group_by { |s| s[:alpha] }.sort.to_h.transform_values { |stats| stats.map { |s| s[:oos_error] }.min }
check(776, min_oos_error: lowest.values)
p lowest.transform_values { |v| v.round(7) }
```

```
{0.5 => 0.136275, 0.95 => 0.1283312}
```

The default wins on these data. Each additional value multiplies the number of models built (here 36 points instead of 18). R's `bartMachineCV` can
also search ranges of hyperparameters at random, by successive halving or by Bayesian optimization (`search`); the gem has only the grid. The options
`sample_k:`, which draws k along with the trees (by default for classification only), and the others of R's version 2.3.0 are options of `fit`.

Predictions are made with `predict`. Below are those for the first seven observations.

```ruby
first7 = bart_machine_cv.predict(rows(x, 0...7), num_threads: THREADS)
check(828, y_hat: first7)
p first7.map { |v| v.round(6) }
```

```
[9.487417, 9.773217, 9.801512, 10.050428, 9.673369, 9.693852, 9.90826]
```

### Assumption checking

The mean-centeredness of the noise is the t-test of the summary above. Normality and heteroskedasticity are assessed by a QQ plot and a plot of the
residuals against the fitted values (R's `check_bart_error_assumptions`); the title of the QQ plot has the p value of the Shapiro-Wilk test.

```ruby
picture(BartMachine::Plots.error_assumptions(bart_machine_cv, x, y, num_threads: THREADS), "error_assumptions", width: 600, height: 900)
puts format("Shapiro-Wilk p value: %.3f", shapiro_from_figure(bart_machine_cv, x, y))
```

```
Shapiro-Wilk p value: 0.049
```

![Checks of the errors](images/vignette_error_assumptions.png)

The Shapiro-Wilk test just does not reject normality at the 5% level (p = 0.06); the QQ plot shows a mild departure, mostly in the lower tail, and
the residual plot shows little evidence of heteroskedasticity.

R's `linearity_test` checks an assumption of the *linear* model: it fits a linear model, builds a BART model on its residuals and runs the omnibus
test of "Variable effects" on that model; if the residuals can be predicted from the predictors, the relationship is not linear. In Ruby it is two
calls: the residuals of least squares on the model's features, and `BartMachine.permutation_test` without columns, which permutes the response. (R
computes the residuals in its engine; the Gram-Schmidt residuals above can differ from them in the last digits, which here changes no number that is
shown.)

```ruby
residuals = ols_residuals(bart_machine, x, y)
linearity = BartMachine.permutation_test(x, residuals, num_permutations: 100, seed: 1, num_chains: 4, num_threads: THREADS)
check(891, pval: linearity.p_value)
p linearity.p_value
```

```
0.009900990099009901
```

None of the 100 models built on permuted residuals predicted them as well as the model of the actual residuals, which gives the smallest p value
possible with 100 permutations, 1/101. So a linear model misses part of the relationship between the features and the log price.

BART also requires convergence of its Gibbs sampler, which can be inspected visually:

```ruby
picture(BartMachine::Plots.convergence_diagnostics(bart_machine_cv), "convergence_diagnostics", width: 1200, height: 840)
```

![Convergence diagnostics](images/vignette_convergence_diagnostics.png)

Top left: sigma^2 by iteration, the burn-in of the first chain and then the post-burn-in iterations of the four chains, with their average and a 95%
band. Top right: the share of accepted Metropolis-Hastings proposals across the trees, by iteration. Bottom: the average number of nodes and the
average depth of the trees, by iteration. Each plot seems to show a stationary process.

### Multiple chains and convergence diagnostics

The option `num_chains:` sets the number of chains. Each has its own burn-in of `num_burn_in` iterations and draws `num_samples / num_chains`
(rounded up) samples, which are pooled. With `dispersed_starts: true`, each chain starts from trees drawn from the prior instead of from stumps. When
the training set is large, several chains with fewer draws each are preferable to one long chain (Tan, Brooks and Roy 2024).

We illustrate with the Friedman function of "Informed prior information on covariates" below, with n = 500 and p = 10 predictors, five of which are
noise. R draws the data with its own random numbers (`set.seed(12)`), which no other language has, so they are read from the file that R wrote.

```ruby
friedman = read("friedman_chains.csv")
y_fr = friedman["y"]
x_fr = without(friedman, "y")
bart_machine_fr = BartMachine.fit(x_fr, y_fr, num_chains: 4, dispersed_starts: true, seed: 1, num_threads: THREADS)
c = bart_machine_fr.convergence
check(972, sigsq_rhat: c.rhat, sigsq_ess_bulk: c.ess_bulk, sigsq_ess_tail: c.ess_tail)
puts "#{bart_machine_fr.num_chains} chains of #{bart_machine_fr.num_samples / bart_machine_fr.num_chains} post burn-in draws each"
puts format("sigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f", c.rhat, c.ess_bulk, c.ess_tail)
```

```
4 chains of 250 post burn-in draws each
sigsq  R-hat 1.177  ESS bulk 16  ESS tail 42
```

`convergence` gives the rank-normalized split R-hat and the bulk and tail effective sample sizes (ESS) of Vehtari et al. (2021) for the draws of
sigma^2 (for classification, of the number of leaves). R's `bart_machine_convergence_diagnostics` reports them also for the number of leaves and for
f(x) at 50 training rows, with Geweke's z-scores; the gem does not have that function. Here the chains clearly disagree: the default 250 burn-in
iterations are not enough for chains that start far apart. A longer burn-in and longer chains are the remedy when R-hat is large. The plot shows the
slow descent of sigma^2 in the first chain:

```ruby
picture(BartMachine::Plots.convergence_diagnostics(bart_machine_fr), "convergence_diagnostics_chains", width: 1200, height: 840)
```

![Convergence diagnostics of four dispersed chains](images/vignette_convergence_diagnostics_chains.png)

With `thin: k`, a chain runs k Gibbs iterations after burn-in for every draw it keeps, so the same number of draws covers a longer stretch of the
chain, at about k times the sampling time but the same memory and prediction time:

```ruby
bart_machine_thin = BartMachine.fit(x_fr, y_fr, num_chains: 4, dispersed_starts: true, thin: 20, seed: 1, num_threads: THREADS)
c = bart_machine_thin.convergence
check(1086, sigsq: [c.rhat, c.ess_bulk, c.ess_tail])
puts format("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f", c.rhat, c.ess_bulk, c.ess_tail)
```

```
sigsq  rhat 1.17  ess_bulk 16.20  ess_tail 68.51
```

R-hat fell from 1.17 to 1.11 and the effective sample sizes rose, with the same 1,000 draws. The chains still do not agree fully, so thinning does
not replace a longer burn-in. With `num_warm_start: 5`, the first 5 burn-in iterations draw every tree from the root down (He and Hahn 2023), a faster
way to a good start.

### Credible intervals and prediction intervals

The posterior draws give credible intervals for f(x), the conditional expectation, and, combined with the normal noise, prediction intervals for a
new response: the posterior predictive distribution is an equal mixture of normal distributions, one per posterior sample, and the interval has its
quantiles as ends. For the 100th observation of the training data:

```ruby
ci = bart_machine_cv.credible_intervals(rows(x, [99]), coverage: 0.95, num_threads: THREADS)
pi = bart_machine_cv.prediction_intervals(rows(x, [99]), coverage: 0.95, num_threads: THREADS)
check(1136, ci: ci)
check(1144, pi: pi)
p ci.map { |row| row.map { |v| v.round(2) } }
p pi.map { |row| row.map { |v| v.round(2) } }
```

```
[[8.75, 8.99]]
[[8.66, 9.07]]
```

Both return an Array with a row per observation and its lower and upper ends. The prediction interval is wider, since it includes the noise.
`posterior` returns the draws of f(x) themselves (a row of 1,000 per observation), from which any posterior summary can be computed.

How often the intervals contain their target can be checked when f is known. We use the model of the Friedman function above and 10,000 new
observations (drawn by R with `set.seed(13)`, read from its file), and plot the first 500:

```ruby
test = read("friedman_intervals_test.csv")
y_test, f_test = test["y"], test["f"]
x_test = without(test, "y", "f")
covered = ->(ends, truth) { ends.zip(truth).count { |(lo, hi), v| lo <= v && v <= hi }.fdiv(truth.size) }
ci = bart_machine_fr.credible_intervals(x_test, num_threads: THREADS)
pred = bart_machine_fr.prediction_intervals(x_test, num_threads: THREADS)
check(1182, coverage: covered.call(ci, f_test))
check(1189, coverage: covered.call(pred, y_test))
p covered.call(ci, f_test)
p covered.call(pred, y_test)
first500 = rows(x_test, 0...500)
picture(BartMachine::Plots.y_vs_yhat(bart_machine_fr, first500, f_test.first(500), intervals: :credible, in_sample: false, num_threads: THREADS),
        "credible_intervals", width: 700, height: 600)
picture(BartMachine::Plots.y_vs_yhat(bart_machine_fr, first500, y_test.first(500), intervals: :prediction, in_sample: false, num_threads: THREADS),
        "prediction_intervals", width: 700, height: 600)
```

```
0.9733
0.9705
```

![Credible intervals for f(x), new observations](images/vignette_credible_intervals.png)
![Prediction intervals for y, new observations](images/vignette_prediction_intervals.png)

The 95% credible intervals contain the true f(x) for 95.46% of the new observations, and the 95% prediction intervals contain the new response for
96.70%. (In the plots, the horizontal axis is the true f(x) on the left and the actual y on the right.) Blue dots mark intervals that contain the value
on the horizontal axis, red crosses those that do not.

**Warning: use several chains for intervals.** With one chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data
sets of the Friedman function, 95% intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000, against
97% with `num_chains: 4` and the same total number of draws. Since `num_chains` is 1 by default in Ruby, give it whenever intervals matter.

### Variable importance

The inclusion proportion of a predictor is the share of all splitting rules of the posterior draws that split on it. `BartMachine.var_importance`
averages them over several models (R's `investigate_var_importance`), with 20 trees each so that the predictors compete for the splits, and the
options of the model:

```ruby
model_options = { k: 2, nu: 3, q: 0.99, num_chains: 4, seed: 1, num_threads: THREADS }   # those of bart_machine_cv, besides its number of trees
importance = BartMachine.var_importance(x, y, num_replicates: 20, **model_options)
picture(importance.figure, "var_importance", width: 1200, height: 600)
```

![Inclusion proportions](images/vignette_var_importance.png)

The segments atop the bars are 95% confidence intervals. Predictors with inclusion proportions of zero have only one value. With `count_trees: true`
(R's `type = "trees"`), the function instead counts, for each predictor, the trees that split on it at least once, so that predictors that trees split
on repeatedly count for less:

```ruby
vi = BartMachine.var_importance(x, y, count_trees: true, num_replicates: 5, **model_options)
top = vi.mean.sort_by.with_index { |(_, share), j| [-share, j] }.first(5).to_h
check(1312, props: top.values, names: top.keys)
p top.transform_values { |v| v.round(3) }
```

```
{"horsepower" => 0.089, "curb_weight" => 0.089, "width" => 0.074, "city_mpg" => 0.067, "length" => 0.061}
```

The counts per posterior draw are `split_counts` of a model.

### Variable effects

Does x_j affect the response, controlling for the other variables? We record the pseudo-R^2 of the model, then permute the column x_j, which destroys
any relationship between it and y, build a model of the permuted data, and record its "null" pseudo-R^2. Repeating this gives a null distribution;
the p value is the share of the samples, the model's own counted with them, whose pseudo-R^2 is at least as large: if b of B are, p = (b + 1) / (B +
1) (Phipson and Smyth 2010). For a set of covariates, their rows are permuted together, which keeps their collinearity (a factor's indicators are
permuted as a unit); permuting y instead tests all covariates at once (the omnibus test). The models of the null samples have the settings of the
model that is tested, including its number of chains:

```ruby
top_10 = %w[width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base]
cv_options = model_options.merge(num_trees: 200)
tests = {
  "width" => BartMachine.permutation_test(x, y, "width", **cv_options),
  "body_style" => BartMachine.permutation_test(x, y, "body_style", **cv_options),
  "the 10 most split-on" => BartMachine.permutation_test(x, y, top_10, **cv_options),
  "all covariates" => BartMachine.permutation_test(x, y, **cv_options)
}
check(1415, pvals: tests.values.map(&:p_value))
p tests.transform_values { |test| test.p_value.round(3) }
tests.each_with_index { |(name, test), j| picture(test.figure(title: name), "permutation_test_#{j + 1}", width: 700, height: 500) }
```

```
{"width" => 0.98, "body_style" => 0.525, "the 10 most split-on" => 0.03, "all covariates" => 0.01}
```

![width](images/vignette_permutation_test_1.png)
![body_style](images/vignette_permutation_test_2.png)
![The 10 most split-on](images/vignette_permutation_test_3.png)
![All covariates](images/vignette_permutation_test_4.png)

The bars are the pseudo-R^2 of the 100 null samples and the blue line that of the model. `width` has no significant effect (p = 0.98), even though
it is among the most important variables by inclusion proportions: this is an easy prediction problem with many collinear predictors, and when
`width` is permuted the model recovers its information from `length`, `curb_weight` and the other size-related predictors. `body_style` is not
significant either (p = 0.41). The ten most important variables together have an effect (p = 0.03), but not a strong one, because the statistic is
the *in-sample* pseudo-R^2, and a model of 200 trees fits its training data closely whatever its predictors are. A large p value is no proof that a
variable is useless. The omnibus test is significant (p < 0.01). R's `stop_alpha`, which ends a test early, is not in the gem.

### Partial dependence

The partial dependence function of Friedman (2001), f_j(x_j) = E over x_-j of f(x_j, x_-j), is estimated by the average prediction over the training
rows when x_j is set to a value in all of them; quantiles of the same average over the posterior draws give credible bands. As R's `pd_plot`, we
evaluate it at the 5%, 10%, 20%, ..., 90% and 95% quantiles of the predictor (R's default quantiles, type 7):

```ruby
def quantile(values, p)
  sorted = values.compact.sort
  h = (sorted.size - 1) * p
  lo = h.floor
  lo + 1 < sorted.size ? sorted[lo] + (h - lo) * (sorted[lo + 1] - sorted[lo]) : sorted[lo]
end

%w[horsepower stroke].each do |feature|
  values = BartMachine::Plots::PD_QUANTILES.map { |p| quantile(x[feature], p) }.uniq
  picture(BartMachine::Plots.partial_dependence(bart_machine_cv, x, feature, values, num_threads: THREADS), "pd_#{feature}", width: 700, height: 500)
end
horsepower = [0.05, 0.95].map { |p| quantile(x["horsepower"], p) }
# the means over the draws, as R's (by the engine)
prices = BartMachine.reduce(bart_machine_cv.partial_dependence(x, "horsepower", horsepower, num_threads: THREADS), of_rows: true, mean: true)
                    .map { |v| Math.exp(v) }
check(1505, prices: prices)
p prices.map { |v| v.round(-1) }
```

```
[9390, 11580]
```

![Partial dependence on horsepower](images/vignette_pd_horsepower.png)
![Partial dependence on stroke](images/vignette_pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to rise by about 2,180 dollars (from 9,390 to 11,580 dollars, the exponentials of the partial
dependence at the 5% and 95% quantiles), all else held constant. `stroke` has a very small, nonlinear effect. `partial_dependence` returns the
average for every posterior draw (a row of draws per value), for custom plots; R's `prop_data`, a random share of the rows, is a subset of the rows
here.

### Incorporating missing data

With `use_missing_data: true`, the trees send missing values left or right ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and
Bleich 2015), and `missing_indicators: true` adds an indicator of missingness for each column that has missing values. We now use all 201 cars:

```ruby
automobile_all = read("automobile.csv")
y = automobile_all["log_price"]
x = without(automobile_all, "log_price")
bart_machine = BartMachine.fit(x, y, use_missing_data: true, missing_indicators: true, seed: 1, num_chains: 4, num_threads: THREADS)
puts "Missing data feature ON: n = #{y.size}, p = #{bart_machine.features.size}"
summary(bart_machine, x, y, 1562)
```

```
Missing data feature ON: n = 201, p = 50
bartmachine for regression: n = 201, p = 50, 50 trees, 4 chains, 250 burn-in and 1000 posterior samples
sigsq est for y beforehand: 0.016
avg sigsq estimate after burn-in: 0.00879
split R-hat for sigsq: 1.409 (4 chains)
in-sample statistics: L1 = 10.90, L2 = 0.95, rmse = 0.07, Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.230 (to 3 decimals, from the QQ plot)
p-val for zero-mean noise: 0.94426
```

(For the least-squares estimate of sigma^2 in the summary, a missing value is replaced by the mean of its column, as the engine does. R gives p =
0.22455 for the Shapiro-Wilk test.) There are 41 more observations, and p has increased from 41 to 50. The nine new features are two levels of
`engine_location` and two of `fuel_system` that appear only in rows with missing values, and five indicators of missingness:

```ruby
complete_all = complete(automobile_all)
complete_features = BartMachine.fit(without(complete_all, "log_price"), complete_all["log_price"], num_samples: 10, num_burn_in: 10, seed: 1).features
new_features = bart_machine.features - complete_features
check(1592, names: new_features)
p new_features
```

```
["engine_location_rear", "engine_type_rotor", "fuel_system_4bbl", "fuel_system_spfi", "M_normalized_losses", "M_bore", "M_stroke", "M_horsepower", "M_peak_rpm"]
```

Missing data are also handled in prediction, and missingness widens the credible intervals. For the rest of this section we use a model without the
indicators. Suppose that `curb_weight` and `symboling` were unavailable for the 20th car:

```ruby
bart_machine = BartMachine.fit(x, y, use_missing_data: true, seed: 1, num_chains: 4, num_threads: THREADS)
x_star = rows(x, [19])
before = bart_machine.credible_intervals(x_star, num_threads: THREADS)
x_star = x_star.merge("curb_weight" => [nil], "symboling" => [nil])
after = bart_machine.credible_intervals(x_star, num_threads: THREADS)
check(1627, ci: before)
check(1635, ci: after)
p before.map { |row| row.map { |v| v.round(2) } }
p after.map { |row| row.map { |v| v.round(2) } }
```

```
[[8.62, 8.9]]
[[8.61, 9.31]]
```

To impute missing values instead, do so before calling `fit`.

### Variable selection

The procedures of Bleich et al. (2014) compare the inclusion proportions of the features (averaged over 10 models of 20 trees) with their null
distribution over 100 models of permuted responses, by three rules: Local (each feature against its own null distribution), Global Max (against the
maximum over all features) and Global SE (against a band of its own null mean and standard deviation with a multiplier shared by all). As R, the
models of permuted responses get one chain, and the options of the model:

```ruby
vs = BartMachine.select_variables(x, y, num_threads: THREADS, options: { use_missing_data: true, seed: 1, num_chains: 1 })
by_share = ->(names) { names.sort_by { |name| -vs.inclusion_proportions[name] } }
check(1665, names: by_share.call(vs.local))
check(1672, names: by_share.call(vs.global_max))
check(1678, names: by_share.call(vs.global_se))
p by_share.call(vs.local)
p by_share.call(vs.global_max)
p by_share.call(vs.global_se)
picture(vs.figure(num_plot: 30), "variable_selection", width: 1200, height: 900)
```

```
["body_style_convertible", "engine_type_l"]
[]
[]
```

![Variable selection](images/vignette_variable_selection.png)

The top panel shows the Local rule: a feature is chosen (a solid dot) if its proportion exceeds its green threshold. The bottom panel shows the
Global Max threshold (red line) and the Global SE thresholds (blue); features chosen by Global SE only are stars. R's `var_selection_by_permute_cv`,
which chooses among the three rules by cross-validation, is not in the gem.

### Informed prior information on covariates

Covariates believed to influence the response can a priori be proposed more often for splitting rules (Bleich et al. 2014). We use the Friedman
(1991) function, y = 10 sin(pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + e with e normal, sigma = 1, the five predictors that matter and 95 that
do not, 500 observations for training and 500 for testing (drawn by R with `set.seed(11)`). The weights are normalized internally into
probabilities; the five true covariates get ten times the weight of the others:

```ruby
p_true, p0 = 5, 95
prior = [10] * p_true + [1] * p0
train = read("friedman_informed_train.csv")
test = read("friedman_informed_test.csv")
y, x = train["y"], without(train, "y")
ytest, xtest = test["y"], without(test, "y")
def rmse(model, x, y) = BartMachine.regression_errors(y, model.predict(x, num_threads: THREADS))["rmse"]

bart_machine = BartMachine.fit(x, y, sparse: false, seed: 1, num_chains: 4, num_threads: THREADS)
bart_machine_informed = BartMachine.fit(x, y, cov_prior_vec: prior, sparse: false, seed: 1, num_chains: 4, num_threads: THREADS)
check(1811, rmse: rmse(bart_machine, xtest, ytest))
check(1820, rmse: rmse(bart_machine_informed, xtest, ytest))
p rmse(bart_machine, xtest, ytest)
p rmse(bart_machine_informed, xtest, ytest)
```

```
1.5705891833580345
1.247462207901768
```

A properly informed prior improves the out-of-sample predictions substantially. (Both fits fix the weights with `sparse: false`; see below for the
default.) Which predictors matter is often unknown. It can be learned: with `sparse: true`, the default since version 2.3.0 of the engine, the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on, and
`cov_prior_vec:` gives their prior means:

```ruby
bart_machine_sparse = BartMachine.fit(x, y, sparse: true, seed: 1, num_chains: 4, num_threads: THREADS)
check(1838, rmse: rmse(bart_machine_sparse, xtest, ytest))
p rmse(bart_machine_sparse, xtest, ytest)
```

```
1.2303993519948762
```

R also reports the posterior means of the weights (`bart_machine_sparse$fit$split_probs`), which single out the five predictors that matter; the gem
does not expose them. Their inclusion proportions tell the same story:

```ruby
p bart_machine_sparse.inclusion_proportions.sort_by.with_index { |(_, share), j| [-share, j] }.first(7).to_h.transform_values { |v| v.round(3) }
```

```
{"X1" => 0.295, "X2" => 0.26, "X4" => 0.161, "X3" => 0.146, "X5" => 0.09, "X14" => 0.008, "X7" => 0.007}
```

By default, the indicators of the levels of a factor share the weight of one column. With `factor_orders: 30`, every factor with more than two levels
is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random sets of levels (as in
flexBART, Deshpande 2025).

### Interaction effect detection

Two variables interact in a tree, in bartMachine's definition, if one is split on below the other along a path from the root to a leaf; the counts are
summed over the trees and the posterior draws. `BartMachine.interactions` averages them over several models (R's `interaction_investigator`). On the
Friedman function with 10 covariates (500 observations, drawn by R with `set.seed(12)`), averaged over 25 models of 20 trees:

```ruby
train = read("friedman_interactions_train.csv")
y, x = train["y"], without(train, "y")
bart_machine = BartMachine.fit(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
interactions = BartMachine.interactions(x, y, num_replicates: 25, seed: 1, num_chains: 4, num_threads: THREADS)
picture(interactions.figure(num_plot: 10), "interactions", width: 1200, height: 600)
```

![Interactions](images/vignette_interactions.png)

The interaction of x_1 and x_2 is the most important one and far ahead of all others: the model captures the single true interaction, the term
sin(pi x_1 x_2). The segments atop the bars are 95% confidence intervals; `interactions.mean` and `interactions.sd` have the numbers.

### Interaction constraints

The option `interaction_constraints:` restricts which predictors may interact: an Array of groups of columns (names, or numbers from 0 in Ruby).
Below splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are
unconstrained, and a group of one predictor makes its effect additive. Allowing only the interaction of x_1 and x_2, and comparing with the default
model on 1,000 test observations:

```ruby
test = read("friedman_interactions_test.csv")
ytest, xtest = test["y"], without(test, "y")
bart_machine_constrained = BartMachine.fit(x, y, interaction_constraints: [%w[X1 X2], ["X3"], ["X4"], ["X5"]], seed: 1, num_chains: 4,
                                                 num_threads: THREADS)
check(1960, rmse: rmse(bart_machine, xtest, ytest))
check(1971, rmse: rmse(bart_machine_constrained, xtest, ytest))
p rmse(bart_machine, xtest, ytest)
p rmse(bart_machine_constrained, xtest, ytest)
```

```
1.2183876365019883
1.1817426414450958
```

The noise predictors x_6, ..., x_10 belong to no group and remain unconstrained. Correct constraints improve the out-of-sample performance, as an
informed prior does.

### Split values from a grid

By default the split value of a rule is drawn from the distinct values of the predictor in the node. With `num_cuts:`, it is drawn from a grid of that
many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

```ruby
train = read("heavy_tailed_train.csv")
test = read("heavy_tailed_test.csv")
bart_machine_default = BartMachine.fit(without(train, "y"), train["y"], seed: 2, num_chains: 4, num_threads: THREADS)
bart_machine_grid = BartMachine.fit(without(train, "y"), train["y"], num_cuts: 100, seed: 2, num_chains: 4, num_threads: THREADS)
check(1997, rmse: rmse(bart_machine_default, without(test, "y"), test["y"]))
check(2013, rmse: rmse(bart_machine_grid, without(test, "y"), test["y"]))
p rmse(bart_machine_default, without(test, "y"), test["y"])
p rmse(bart_machine_grid, without(test, "y"), test["y"])
```

```
42.26120573106561
36.351886057144505
```

The RMSE here is dominated by a few extreme observations; for predictors without heavy tails the grid is neutral or slightly worse, so it is not the
default.

### Additions to the sampler

R's vignette next shows the additions to the sampler of version 2.3.0: a linear part and random intercepts, censored responses, ordinal responses,
heteroskedastic BART and Bayesian causal forests. The bindings do not wrap them yet, so they are left out here: each is a subsection of R's
vignette ("A Linear Part and Random Intercepts", "Censored Responses", "Ordinal Responses", "Heteroskedastic BART", "Bayesian Causal Forests").

### Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior of the sum of trees, so models built on the same data can differ somewhat.
Averaging the predictions of several models is a simple way to average over such modes (several chains do this within one model). R's
`bartMachineArr` builds `R` models (10 by default) with the settings of a given model; `BartMachine.fit_array` builds the same models from the data
and the options, the first being the model of `BartMachine.fit`, and `BartMachine.average_prediction` averages their predictions as R's
`predict_bartMachineArr`. On the Friedman data with 10 covariates and the 1,000 test observations of "Interaction constraints":

```ruby
train = read("friedman_interactions_train.csv")
y, x = train["y"], without(train, "y")
test = read("friedman_interactions_test.csv")
ytest, xtest = test["y"], without(test, "y")
bart_machine_arr = BartMachine.fit_array(x, y, 10, seed: 1, num_chains: 4, num_threads: THREADS) # R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = BartMachine.average_prediction(bart_machine_arr, xtest, num_threads: THREADS)
rmse_arr = Math.sqrt(mean(y_hat_arr.zip(ytest).map { |a, b| (a - b)**2 }))
check(2285, rmse: rmse_arr)
p rmse_arr
```

```
1.187794953540463
```

The RMSE is lower than that of the single model (above), at ten times the cost.

### Saving models, and reading them in every language

A model is saved in the engine's own file format, which every language of bartMachine reads: R with `bart_machine_load` (and writes with
`bart_machine_save`), and the packages for Python, JavaScript, MATLAB, Julia and the others. For the same data, options and seed every language
writes the same bytes, and a loaded model predicts bit for bit as the saved one did. This is the counterpart of R's "Model persistence" and
"Backwards compatibility" sections (R's `saveRDS` and its own export format concern R alone). `Marshal` works as well, and keeps the labels of the
classes.

```ruby
bart_machine = BartMachine.fit(x, y, seed: 1, num_chains: 4, num_threads: THREADS) # R's bartMachine(X, y, seed = 1), on the Friedman data above
path = File.join(Dir.mktmpdir, "bart_demo.bart")
bart_machine.save(path)                # R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = BartMachine.load(path)        # R's bart_machine_load("bart_demo.bart"), in this or any other language
first4 = loaded.predict(rows(x, 0...4), num_threads: THREADS)
size = File.size(path) / 1e6
same = first4 == bart_machine.predict(rows(x, 0...4), num_threads: THREADS)
check(2319, y_hat: first4)
check(2396, size: size, same: same ? 1 : 0)
p first4.map { |v| v.round(6) }
p [size, same]
```

```
[11.793451, 22.800002, 17.371068, 4.943553]
[1.29143, true]
```

The training data are the Friedman data above (n = 500, p = 10); the file is that of R, byte for byte, and its size is R's. The file has the trees,
the sigma^2 draws and how new data are made into the model's features; it has neither the training data nor the labels of the classes of a classification (give them to `load` as `classes:`). A loaded
model predicts and gives intervals, but functions that need the training data, and the plots of the sampler's record, need the model to be fitted
again.

### Reproducibility

The option `seed:` makes a model reproducible. Each chain has its own stream of the xoshiro256++ generator (Blackman and Vigna 2021) started from the
seed. With `num_chains:` given, a seeded model is identical for any number of threads: its draws, predictions, intervals and probabilities are the
same. The seed also determines everything that the functions of many models draw: folds, permutations, replicates.

```ruby
bm4 = BartMachine.fit(x, y, num_chains: 4, seed: 1, num_threads: 4)
bm1 = BartMachine.fit(x, y, num_chains: 4, seed: 1, num_threads: 1)
check(2480, same: bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1))
p bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1)
```

```
true
```

Without a seed, models get a random seed and differ from run to run. A model with a given seed is the same on every platform and in every language.

## Features for classification

The data are the 332 Pima women of `Pima.te` (R package MASS), of whom 109 were diagnosed with diabetes, with seven continuous predictors. MASS is
under the GPL, so the data are not copied into this repository: the code downloads them from the Rdatasets collection the first time and checks that
they are the very data that R's vignette uses.

```ruby
PIMA_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
PIMA_SHA256 = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
pima_file = File.join(DATA_DIR, "downloaded", "Pima.te.csv")
unless File.exist?(pima_file)
  FileUtils.mkdir_p(File.dirname(pima_file))
  File.binwrite(pima_file, Net::HTTP.get(URI(PIMA_URL)))
end
digest = Digest::SHA256.file(pima_file).hexdigest
raise "#{PIMA_URL} has changed: SHA-256 #{digest}, expected #{PIMA_SHA256}" unless digest == PIMA_SHA256

pima = without(read(File.join("downloaded", "Pima.te.csv")), "rownames")
x = without(pima, "type")
y = pima["type"]
p y.tally
```

```
{"Yes" => 109, "No" => 223}
```

Building a classification model has the same parameters except q and nu, since there is no sigma^2. In R, the probabilities are those of the first
level of the response factor, "No", the *target*; in Ruby, those of the second class in sorted order unless `positive_class:` says otherwise, so we
give `positive_class: "No"`. Since version 2.3.0 a classification draws k along with the trees by default (`sample_k`), so every model finds its own k, and R's `bartMachineCV`
for classification keeps k = 2 as the start and chooses m in {50, 200} by the out-of-fold Brier score (the
mean squared difference between the predicted probability and the 0/1 outcome); its fold models have one chain per core (4).

```ruby
def cv_model_classification(x, y, k_cvs: [2], num_trees_cvs: [50, 200], seed: 1, **options)
  points = k_cvs.product(num_trees_cvs).map { |k, m| { num_trees: m, k: k } }
  cv = BartMachine.cross_validate(x, y, points, num_folds: 5, seed: seed, num_chains: 4, num_threads: THREADS, **options)
  target = y.map { |v| v == options[:positive_class] ? 1.0 : 0.0 }
  brier = points.each_index.map { |j| BartMachine.classification_errors(target, cv.predictions.map { |row| row[j] })["brier_score"] }
  best = brier.each_index.min_by { |j| [brier[j], j] }
  cv_stats = points.each_with_index.map { |point, j| point.merge(oos_error: brier[j]) }.sort_by.with_index { |s, j| [s[:oos_error], j] }
  [BartMachine.fit(x, y, seed: seed, num_chains: 4, num_threads: THREADS, **points[best], **options), points[best], cv_stats]
end

bart_machine_cv, best, cv_stats = cv_model_classification(x, y, positive_class: "No")
check(2533, k: best[:k], num_trees: best[:num_trees])
p best
```

```
{num_trees: 50, k: 2}
```

```ruby
# R's confusion matrix, from the counts of the engine (actual x predicted, "No" first): the counts, the error of each actual class (model errors)
# and of each predicted class (use errors), computed as R does
def confusion_matrix(counts)
  c = counts.map { |row| row.map(&:to_f) }
  model_errors = [c[0][1] / (c[0][0] + c[0][1]), c[1][0] / (c[1][0] + c[1][1])]
  use_errors = [c[1][0] / (c[0][0] + c[1][0]), c[0][1] / (c[0][1] + c[1][1])]
  total = (c[0][1] + c[1][0]) / (c[0][0] + c[0][1] + c[1][0] + c[1][1])
  c.each_with_index.map { |row, i| row + [model_errors[i]] } + [use_errors + [total]]
end

def show_table(table)
  puts format("%-12s %13s %13s %13s", "", "predicted No", "predicted Yes", "model errors")
  ["actual No", "actual Yes", "use errors"].zip(table).each { |name, row| puts format("%-12s %13.3f %13.3f %13.3f", name, *row) }
end

def summary_classification(model, x, y, line, threshold: 0.5)
  puts "bartmachine for classification: n = #{y.size}, p = #{model.features.size}, #{model.num_trees} trees, #{model.num_chains} chains"
  puts format("split R-hat for num leaves: %.3f", model.convergence.rhat)
  table = confusion_matrix(BartMachine.classification_errors(y.map { |v| v == "No" }, model.predict(x, num_threads: THREADS), prob_rule: threshold)["counts"])
  check(line, rhat: model.convergence.rhat, table: table.map { |row| row.map { |v| v.round(3) } })
  show_table(table)
end

summary_classification(bart_machine_cv, x, y, 2544)
```

```
bartmachine for classification: n = 332, p = 7, 50 trees, 4 chains
split R-hat for num leaves: 1.090
              predicted No predicted Yes  model errors
actual No          212.000        11.000         0.049
actual Yes          36.000        73.000         0.330
use errors           0.145         0.131         0.142
```

For classification, R-hat is computed on the number of leaves. The out-of-fold Brier score of each point of the grid:

```ruby
check(2571, table: cv_stats.map { |s| [s[:k], s[:num_trees], s[:oos_error]] })
cv_stats.each { |s| puts format("k %3.1f  num_trees %3d  oos_error %.4f", s[:k], s[:num_trees], s[:oos_error]) }
```

```
k 2.0  num_trees  50  oos_error 0.1559
k 2.0  num_trees 200  oos_error 0.1569
```

A response of the numbers 0 and 1 is a regression unless `classification: true` is given; Strings, Symbols and
booleans with two values are classes.

The threshold of the probability of the target above which it is predicted (R's `prob_rule_class`) is the argument `threshold:` of `predict_class`.
The model above makes many errors for the true "Yes". Raising the threshold for predicting "No" predicts "Yes" more often; R builds a new model
with its default settings for it (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`), and so do we:

```ruby
bart_machine_07 = BartMachine.fit(x, y, positive_class: "No", seed: 1, num_chains: 4, num_threads: THREADS)
summary_classification(bart_machine_07, x, y, 2609, threshold: 0.7)
```

```
bartmachine for classification: n = 332, p = 7, 50 trees, 4 chains
split R-hat for num leaves: 1.090
              predicted No predicted Yes  model errors
actual No          177.000        46.000         0.206
actual Yes          13.000        96.000         0.119
use errors           0.068         0.324         0.178
```

This lowers the error for the "Yes" class, at the expense of the "No" class; the threshold can be cross-validated for the objective at hand.
Out-of-sample statistics by 10-fold cross-validation (R builds the fold models of a classification with one chain per core):

```ruby
cv = BartMachine.cross_validate(x, y, num_folds: 10, seed: 1, num_chains: 4, positive_class: "No", num_threads: THREADS)
p_no = cv.predictions.map(&:first)
oos = BartMachine.classification_errors(y.map { |v| v == "No" }, p_no) # the counts, Brier score and log loss, by the engine as R's
table = confusion_matrix(oos["counts"])
show_table(table)
brier, log_loss = oos.values_at("brier_score", "log_loss")
check(2639, table: table.map { |row| row.map { |v| v.round(3) } })
check(2649, brier_score: brier, log_loss: log_loss)
p({ brier_score: brier.round(7), log_loss: log_loss.round(7) })
```

```
              predicted No predicted Yes  model errors
actual No          199.000        24.000         0.108
actual Yes          46.000        63.000         0.422
use errors           0.188         0.276         0.211
{brier_score: 0.1504092, log_loss: 0.4653977}
```

Both probabilities (of the target "No") and labels can be predicted:

```ruby
first2 = rows(x, 0...2)
prob = bart_machine_cv.predict(first2, num_threads: THREADS)
labels = bart_machine_cv.predict_class(first2, num_threads: THREADS)
check(2670, prob: prob)
check(2676, labels: labels)
p prob.map { |v| v.round(3) }
p labels
```

```
[0.41, 0.892]
["Yes", "No"]
```

In the covariate tests of "Variable effects", the statistic is now the share misclassified, and the p value is the share of the samples, the model
counted with them, with a *lower or equal* error. For `age`:

```ruby
age_test = BartMachine.permutation_test(x, y, "age", positive_class: "No", **best, seed: 1, num_chains: 4, num_threads: THREADS)
check(2698, pval: age_test.p_value)
p age_test.p_value.round(3)
picture(age_test.figure(title: "age"), "permutation_test_age", width: 700, height: 500)
```

```
0.01
```

![The test of age](images/vignette_permutation_test_age.png)

The effect of `age` is not significant at the 5% level, although it comes close. (R compares the errors after rounding them to three decimals, the
gem without rounding; they agree here.) Partial dependence is now on the probit scale of the probability of the target:

```ruby
values = BartMachine::Plots::PD_QUANTILES.map { |p| quantile(x["glu"], p) }.uniq
picture(BartMachine::Plots.partial_dependence(bart_machine_cv, x, "glu", values, num_threads: THREADS), "pd_glu", width: 700, height: 500)
```

![Partial dependence on glu](images/vignette_pd_glu.png)

As glucose increases, the probit of "No" (not having diabetes) decreases roughly linearly. Credible intervals are on the probability scale of the
target; prediction intervals do not exist for classification:

```ruby
ci = bart_machine_cv.credible_intervals(first2, num_threads: THREADS)
check(2746, ci: ci)
p ci.map { |row| row.map { |v| v.round(3) } }
```

```
[[0.136, 0.737], [0.712, 0.99]]
```

`posterior` returns the draws of the probabilities.

### More than two classes

A response with three or more classes makes a model of three or more classes (`BartMachine.fit` with such a response, or
`BartMachine.fit_multiclass`), with R's methods `"sequential"`, `"probit_independent"` (the default) and `"probit"`. R's example draws a training
sample of the iris data with R's random numbers (`sample(150, 100)` after `set.seed(1)`), which no other language can draw, and the repository does
not hold that sample, so it is not repeated here; the gem's guide shows such a model.

## Models built on the fits

Version 2.3.0 adds five models that are built from the regression and classification models of the previous sections: causal effects of a treatment,
survival times, competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART
models to them and summarizes their posterior draws. All of this is done by the C++ engine, so the same models are in every language that the engine
is bound to: in Ruby `BartMachine.fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent` and `fit_hurdle`. They take the options of
`BartMachine.fit` that set the prior and the chains (`num_trees:`, `num_samples:`, `seed:`, ...), with the same defaults; as above, `num_chains: 4`
stands for R's 4 cores. Their results are Hashes of Arrays under R's names (a matrix is an Array of rows). Prior weights of the covariates, interaction
constraints and missing covariate values work as in `fit` (the last subsection). R draws the data of its examples with its random numbers; the
repository has them as CSV files.

### Causal effects of a treatment

`BartMachine.fit_causal` estimates the effect of a binary treatment z on a response as Hill (2011) proposed. The response surface f(x, z) is a BART
model with the treatment as one more covariate. Every unit is predicted under treatment and under control, and the differences f(x_i, 1) - f(x_i, 0)
of the posterior draws are draws of the individual (conditional) effects. Their averages over all units, the treated and the controls are draws of
the average effect (ATE), the average effect on the treated (ATT) and on the controls (ATC); they are averages over the units in the data. By default
a probit BART model of the treatment is fit first, and its posterior mean, the estimated propensity score, becomes a covariate of the response model,
which protects against the confounding that the regularization of the trees can cause (Hahn et al. 2020). A binary response is fit by
classification, and the effects are then differences of probabilities. The data are R's (`set.seed(1)`, n = 500):

```ruby
causal_data = read("causal.csv")
causal = BartMachine.fit_causal(causal_data.slice("x1", "x2"), causal_data["z"], causal_data["y"], seed: 1, num_chains: 4,
                                num_threads: THREADS)
s = causal.summary
puts "n = #{s["num_units"][0].to_i} (#{s["num_treated"][0].to_i} treated), propensity score as covariate: estimated"
puts "overlap rule \"sd\" flags #{s["num_flagged"][0].to_i} units"
e = causal.estimates
estimates = e["estimand"].each_index.map { |i| %w[estimate sd lower upper n].map { |k| e[k][i] } }
check(2927, estimates: estimates.flatten, treated: s["num_treated"], flagged: s["num_flagged"])
puts format("%-8s %8s %8s %8s %8s %4s", "estimand", "estimate", "sd", "lower", "upper", "n")
e["estimand"].each_with_index { |name, i| puts format("%-8s %8.3f %8.4f %8.3f %8.3f %4d", name, *estimates[i]) }
```

```
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 7 units
estimand estimate       sd    lower    upper    n
ATE         1.299   0.1027    1.092    1.498  500
ATT         1.307   0.1097    1.089    1.517  263
ATC         1.290   0.1082    1.081    1.509  237
```

`causal.fit_results` holds the posterior mean, standard deviation and credible interval of every unit's effect (`cate_mean`, ...) and their draws
(`cate_draws`); `causal.predict` gives them at new covariates. Where treated and control units do not overlap, a unit's counterfactual prediction is an
extrapolation and its posterior is much wider than that of its factual prediction. Units are flagged by the rules of Hill and Su (2013)
(`overlap_rule: "sd"` or `"chisq"`), and are left out of the averages with `exclude_flagged: true`. R's `generics::tidy` gives the estimates as a
data frame; in Ruby `causal.estimates` is a Hash of columns, here with broom's names and R's 7 digits:

```ruby
check(2960, tidy: estimates.flatten)
puts format("%-4s %10s %10s %10s %10s %4s", "term", "estimate", "std.error", "conf.low", "conf.high", "n")
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
```

```
term   estimate  std.error   conf.low  conf.high    n
ATE    1.298856  0.1027012   1.091851   1.498197  500
ATT    1.307159  0.1096629   1.089061   1.516982  263
ATC    1.289643  0.1081605   1.080963   1.509333  237
```

### Survival times

`BartMachine.fit_survival` fits survival times in discrete time (Sparapani et al. 2016). The distinct times, or `num_time_points:` quantiles of them,
form a grid t_1 < ... < t_K. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then
and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard h(t_j | x) = Phi(f(t_j, x)) without
assuming proportional hazards, and every posterior draw of f gives one of the survival function S(t_j | x) = prod over l <= j of (1 - h(t_l | x)). We
use the lung cancer data of the R package survival, which is under the LGPL: as `Pima.te`, they are downloaded from the Rdatasets collection the first
time and checked to be the very data of R's vignette.

```ruby
LUNG_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
LUNG_SHA256 = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
lung_file = File.join(DATA_DIR, "downloaded", "lung.csv")
unless File.exist?(lung_file)
  FileUtils.mkdir_p(File.dirname(lung_file))
  File.binwrite(lung_file, Net::HTTP.get(URI(LUNG_URL)))
end
digest = Digest::SHA256.file(lung_file).hexdigest
raise "#{LUNG_URL} has changed: SHA-256 #{digest}, expected #{LUNG_SHA256}" unless digest == LUNG_SHA256
lung = read(File.join("downloaded", "lung.csv")).slice("time", "status", "age", "sex", "ph.ecog")
lung = rows(lung, lung["time"].each_index.select { |i| lung.values.all? { |column| !column[i].nil? } })
x = lung.slice("age", "sex", "ph.ecog")
surv = BartMachine.fit_survival(x, lung["time"], lung["status"].map { |v| v == 2 ? 1 : 0 }, num_time_points: 20, seed: 1, num_chains: 4,
                                num_threads: THREADS)
new = { "age" => [62, 62], "sex" => [1, 2], "ph.ecog" => [1, 1] }
curves = surv.predict(new, horizon: 365, num_threads: THREADS)
times = curves["times"].first(6)
survival = [0, 1].map { |row| curves["survival_mean"].first(6).map { |time_row| time_row[row] } }
check(3008, times: times, survival: survival.flatten)
puts times.map { |t| format("%7g", t) }.join
survival.each { |row| puts row.map { |v| format("%7.3f", v) }.join }
```

```
     53     81    107    145    167    181
  0.939  0.881  0.828  0.775  0.724  0.679
  0.970  0.939  0.911  0.880  0.851  0.824
```

```ruby
median = [0, 1].map { |i| %w[median_estimate median_lower median_upper].map { |k| curves[k][i] } }
check(3023, median: median.flatten)
median.each { |row| p row }
```

```
[284.0, 210.0, 363.0]
[457.0, 332.0, 624.0]
```

```ruby
rmst = [0, 1].map { |i| %w[rmst_mean rmst_sd rmst_lower rmst_upper].map { |k| curves[k][i] } }
check(3031, rmst: rmst.flatten)
rmst.each { |row| p row.map { |v| v.round(1) } }
```

```
[257.5, 15.6, 226.9, 287.0]
[301.4, 14.5, 271.4, 328.3]
```

The rows are the posterior survival curves of a man and a woman of 62, their median survival times in days with 95% credible intervals, and their
restricted mean survival times over the first year. `surv.hazard_ratio` gives the posterior of the ratio of the average hazards of two sets of
covariates at every grid time and, last, of the hazards summed over the grid (R's row `"average"`). With every patient's sex set to female and to male:

```ruby
hr = surv.hazard_ratio(x.merge("sex" => [2] * x["sex"].size), x.merge("sex" => [1] * x["sex"].size), num_threads: THREADS)
average = %w[mean median lower upper].map { |k| hr[k].last }
check(3050, average: average)
p average
```

```
[0.6878696377973924, 0.6786875498027725, 0.5031516439334676, 0.9258532979479079]
```

### Competing risks and recurrent events

`BartMachine.fit_competing_risks` takes an event code 0 for a censored time and 1, ..., C for the type of event (Sparapani et al. 2020). Model c fits
the probability of event c at a grid time for subjects at risk that had none of the events 1, ..., c - 1 then. The likelihood is a product over the
models, so their posteriors are independent and their draws can be paired. `predict` adds the cumulative incidence of each type of event,
`incidence_mean`: a row per grid time, and a column per row of the new data and type of event, type after type. In R's simulation (`set.seed(2)`) the
rate of event 1 grows with x_1 and that of event 2 with x_2; we show the 5th, 10th and 15th grid times:

```ruby
risks_data = read("competing_risks.csv")
risks = BartMachine.fit_competing_risks(risks_data.slice("x1", "x2"), risks_data["time"], risks_data["cause"].map(&:to_i), num_time_points: 15,
                                        seed: 1, num_chains: 4, num_threads: THREADS)
pred = risks.predict({ "x1" => [0.9, 0.1], "x2" => [0.1, 0.9] }, num_threads: THREADS)
at = [4, 9, 14]
incidence = (0...2).map { |c| (0...2).map { |row| at.map { |j| pred["incidence_mean"][j][(2 * c) + row] } } }
check(3072, times: at.map { |j| pred["times"][j] }, event_1: incidence[0].flatten, event_2: incidence[1].flatten)
incidence.each_with_index do |table, c|
  puts "event_#{c + 1}", at.map { |j| format("%11.7g", pred["times"][j]) }.join
  table.each { |row| puts row.map { |v| format("%11.3f", v) }.join }
end
```

```
event_1
  0.6254741   1.617369   12.76744
      0.324      0.660      0.846
      0.132      0.235      0.303
event_2
  0.6254741   1.617369   12.76744
      0.054      0.099      0.144
      0.297      0.546      0.689
```

`BartMachine.fit_recurrent` fits recurrent events (Sparapani et al. 2020). Each subject has a list of event times and an end of follow-up; its records
run to the end of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so
the intensity can depend on the history. `predict` gives the intensity at every record and its running sum, the expected number of events up to that
time given the history. R's data (`set.seed(3)`) have a subject per row and the event times in a file of their own:

```ruby
subjects = read("recurrent.csv")
events = read("recurrent_events.csv")
event_times = Array.new(subjects["x"].size) { [] }
events["subject"].zip(events["time"]).each { |i, t| event_times[i.to_i - 1] << t.to_f }
recurrent = BartMachine.fit_recurrent(subjects.slice("x"), event_times, subjects["end_time"], seed: 1, num_chains: 4, num_threads: THREADS)
expected = recurrent.predict(subjects.slice("x"), event_times, subjects["end_time"], num_threads: THREADS)
table = (0...3).map do |i|
  [subjects["x"][i], subjects["end_time"][i], event_times[i].size, *%w[expected_mean expected_sd expected_lower expected_upper].map { |k| expected[k][i] }]
end
check(3109, table: table.flatten)
table.each { |row| p row.map { |v| v.round(3) } }
```

```
[0.168, 23.0, 1, 0.883, 0.165, 0.545, 1.198]
[0.808, 29.0, 2, 3.689, 0.297, 3.131, 4.301]
[0.385, 42.0, 1, 2.184, 0.335, 1.459, 2.857]
```

### Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. `BartMachine.fit_hurdle` fits two models, as in the two-part models of Linero et al. (2020): probit BART of
whether y > 0, with probability p(x), and BART regression of log y on the rows with y > 0, with mean mu(x) and error variance sigma^2. Each pair of
posterior draws gives a draw of the mean response p(x) exp(mu(x) + sigma^2 / 2) and one from the posterior predictive distribution, which is zero with
probability 1 - p(x) and log-normal otherwise. The data are R's (`set.seed(4)`):

```ruby
hurdle_data = read("hurdle.csv")
hurdle = BartMachine.fit_hurdle(hurdle_data.slice("x1", "x2"), hurdle_data["y"], seed: 1, num_chains: 4, num_threads: THREADS)
h = hurdle.predict({ "x1" => [0.1, 0.9], "x2" => [0.5, 0.5] }, num_threads: THREADS)
names = %w[mean lower upper pi_lower pi_upper prob_zero positive_mean]
summary = [0, 1].map { |i| names.map { |k| h[k][i] } }
check(3143, summary: summary.flatten)
puts %w[y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean].join(" ")
summary.each { |row| puts row.map { |v| format("%.3f", v) }.join(" ") }
puts "y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both " \
     "rows, which have a zero with probability #{format("%.3f", h["prob_zero"][0])} and #{format("%.3f", h["prob_zero"][1])}."
```

```
y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean
1.407 0.632 2.599 0.000 9.076 0.741 5.417
3.351 2.293 4.765 0.000 9.533 0.183 4.102
y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.741 and 0.183.
```

### Prior weights, constraints and missing values

The options `cov_prior_vec:`, `interaction_constraints:`, `use_missing_data:` and `missing_indicators:` of `fit` work in all five models and apply to
every model each fits: the response and the propensity model of causal effects, the model of every type of event, both parts of the hurdle model. The
models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector with a
weight per column of the covariates gives the added columns weight 1; `added_weights:` sets theirs too. An added column that no group of
`interaction_constraints:` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column (by its name, or by its number after the covariates), which then belongs to the groups
that name it only. With `use_missing_data: true` the covariates may have missing values, which the trees handle as in `fit` (Kapelner and Bleich
2015) in the propensity model and the person-time records too. Here a quarter of `x2` is missing (empty fields of R's data, `set.seed(5)`), and the
treatment, in a group of its own, cannot interact with the covariates, so the response is additive in it and every unit has the same effect:

```ruby
options_data = read("wrapper_options.csv")
causal = BartMachine.fit_causal(options_data.slice("x1", "x2"), options_data["z"], options_data["y"], seed: 1, num_chains: 4, num_threads: THREADS,
                                use_missing_data: true, interaction_constraints: [%w[x1 x2 propensity_score], %w[treatment]])
e = causal.estimates
estimates = e["estimand"].each_index.map { |i| %w[estimate sd lower upper n].map { |k| e[k][i] } }
check(3186, estimates: estimates.flatten)
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
cate = causal.fit_results["cate_mean"]
check(3204, range: cate.minmax)
p cate.minmax
```

```
ATE    1.463629  0.1083797   1.245276   1.684756  500
ATT    1.463629  0.1083797   1.245276   1.684756  247
ATC    1.463629  0.1083797   1.245276   1.684756  253
[1.463628548893107, 1.4636285488931078]
```

### Interoperability with other languages

Every language of bartMachine reads and writes the model file of `bart_machine_save`, and a loaded model predicts bit for bit as the saved one. R's
example saves the model of "Model persistence" and writes its first four rows with `write.csv` (which keeps 15 significant digits) for another
language to predict; here the file saved above is loaded and predicts those rows, read back from such a CSV file:

```ruby
friedman = without(read("friedman_interactions_train.csv"), "y")
csv = File.join(Dir.mktmpdir, "x_new.csv")
# R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
CSV.open(csv, "w") do |out|
  out << friedman.keys
  4.times { |i| out << friedman.values.map { |column| format("%.15g", column[i]) } }
end
model = BartMachine.load(path) # the file of bart_machine_save, from R or any other language
x_new = CSV.read(csv, headers: true).then { |t| t.headers.to_h { |name| [name, t[name].map { |v| Float(v) }] } }
y_new = model.predict(x_new, num_threads: THREADS)
check(3373, y_hat: y_new)
p y_new.map { |v| v.round(6) }
```

```
[11.786411, 22.810381, 17.655042, 4.929971]
```

## Discussion

The gem gives Ruby the engine of the R package: the same models, bit for bit, for the same data, options and seed, and model files that every
language reads. What R's package does in R itself (the summaries of a model, the searches of `bartMachineCV`, `k_fold_cv`'s error statistics, the
linearity test) takes a few lines of Ruby on the out-of-fold predictions and permutation tests that the engine computes, as shown above. Not in the
gem: a Shapiro-Wilk test with more than the 3 decimals of the QQ plot's title, R's convergence diagnostics beyond sigma^2 (or the number of leaves),
the cross-validated choice among the variable selection rules, the posterior split probabilities of the
sparse prior, the hyperparameter searches other than a grid, and the additions to the sampler of version 2.3.0 (a linear part and random intercepts,
censored and ordinal responses, heteroskedastic BART, Bayesian causal forests), which join once the bindings wrap them. R's vignette also compares bartMachine with other BART packages in a calibration study (see R's vignette).

## Appendix: sampling to modify tree structure

See [vignette_theory.md](vignette_theory.md), section "Sampling to Modify Tree Structure": the grow, prune and change proposals and their
Metropolis-Hastings ratios.

```ruby
File.write(ENV["BARTMACHINE_VIGNETTE_NUMBERS"], JSON.generate(NUMBERS)) if ENV["BARTMACHINE_VIGNETTE_NUMBERS"]
```
