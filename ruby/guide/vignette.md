# The vignette: bartMachine in Ruby
<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->

This is the counterpart in Ruby of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression Trees*
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought up to
date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of the gem
`bartmachine`.

Every block of code below is run, in order and in one program, when this page is built. It is made from `guide/vignette.src.md` (edit that file, not this one) by
`ruby -Ilib guide/build_vignette.rb`. The output under a block is what it printed, and `guide/check_vignette.py`, which builds the page, compares
every number with the same number printed by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the
engine is the same, so the numbers are the same.

The overview of BART (the model, its priors, the posterior and classification) and the appendix on the Metropolis-Hastings steps do not depend on the
language: they are in [vignette_theory.md](vignette_theory.md), copied from R's vignette with its mathematics, which YARD does not show and GitHub
does. The build copies that file from the repository (`bindings/vignette/theory.md`); it is not written by hand.

Where the gem has no counterpart of an R function, this page says so; where a few lines of Ruby make one, they are shown. Left out, as they concern R
alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, the interoperability with other R
packages and the roadmap. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the repository's
`calibration-report.md`.

# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this gem
calls the same engine from Ruby through a C++ extension. Models are built, and everything computed from them, by the same code as in R: a model with a
seed and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals,
plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014),
informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

The gem puts that engine behind plain Ruby objects. Data are a Hash with a column per name (Arrays); a column of Strings is a factor, and `nil` is a
missing value. Results are Arrays and Hashes. Ruby has no graphics of its own, so the engine draws the plots of the R package as PNG files.

    gem install bartmachine        # once the gem is on RubyGems.org

From a checkout of the repository: `cd ruby; bundle install; bundle exec rake compile` (see the README).


# Overview of BART

See [vignette_theory.md](vignette_theory.md), sections "Overview of BART", "Priors and Likelihood", "Posterior Distribution and Prediction" and "BART
for Classification". In short: y = T_1(x) + ... + T_m(x) + e, a sum of m regression trees plus normal noise with variance sigma^2; priors keep every
tree small, and a Metropolis-within-Gibbs sampler draws the trees and sigma^2 from their posterior, one tree at a time on the residuals of the others.
For a response with two classes the sum of trees is the probit of the probability of one of them.

# The gem: speed and threads

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options decide this:

- `num_chains:`, the number of chains. Each runs its own burn-in of `num_burn_in` iterations and then draws `num_samples / num_chains` (rounded up)
  posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless `num_chains`
  is set.
- `num_threads:`, the number of threads of the engine (by default as many as there are processors), an argument of every call that computes. It does
  not change any result: with a `seed:` and `num_chains:`, a model is the same for every number of threads and on every machine.

R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it. A machine that runs several programs with bartMachine at once
should give each of them a thread or two.

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`num_chains: 4` where R leaves it to the number of cores, and the seeds that R gives. The models whose summary is printed instead have a chain per
thread on four threads (`num_threads: 4`), which is the same model, as R's summary mentions the chains only when they were set.

Every long call can be stopped with Ctrl+C, `Timeout` or `Thread#kill`, and a `progress:` function can report on it or stop it. Models are freed by
the garbage collector.

# Features for regression

We illustrate the gem with real and simulated data, first for regression. The data of R's vignette are in the repository as CSV files
(`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that every language reads the same numbers); those that R
simulates were drawn there with R's random numbers, which no other language has. `read` reads them: a column is numeric if every value that is there
reads as a number, and an empty field is missing (`nil`). Below, `THREADS` is the number of threads this machine allows: a shared machine says so in
`BARTMACHINE_THREADS`.

The following sections use a dataset of n = 201 automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and separate the predictors
from the response:

<!-- helper -->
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
# the engine's sums and means, R's bit for bit (internal to the gem, as Python's bartmachine._core.reduce)
def engine_reduce(x, **how) = BartMachine.const_get(:Data).reduce(x, **how)
```

```ruby
automobile = complete(read("automobile.csv"))
y = automobile["log_price"]
x = without(automobile, "log_price")
puts "bartmachine #{BartMachine::VERSION}, engine #{BartMachine.engine_version}; #{y.size} rows, #{x.size} columns"
```

```
bartmachine 2.3.0, engine 2.3.0; 160 rows, 24 columns
```

After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important *a
priori*. A default model:

```ruby
bart_machine = BartMachine.fit(x, y, seed: 1, num_threads: 4)
```

`BartMachine.default_options` lists the hyperparameters. The model is for regression because the response is numeric. `model.summary` (or
`puts model`) gives R's summary of a model (what R prints for `bart_machine`), line for line. The block below defines `summary`, which prints it, and
the functions that give the residuals of least squares, which the linearity test below needs, and the p value of the Shapiro-Wilk test that the figure
of the residuals shows:

<!-- helper -->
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

def shapiro_from_figure(model, x, y)
  title = BartMachine::Plots.error_assumptions(model, x, y, num_threads: THREADS).description.first["panels"].first["title"]
  Float(title[/normality of residuals: ([\d.e-]+)/, 1])
end

# R's print(model), by the engine
def summary(model, line, prob_rule: 0.5)
  text = model.summary(prob_rule: prob_rule)
  check(line, summary: text.chomp.split("\n", -1))
  puts text
end
```

```ruby
summary(bart_machine, 633)
```

```
bartMachine v2.3.0 for regression

training data size: n = 160 and p = 41 
built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.014 
avg sigsq estimate after burn-in: 0.00756 
split R-hat for sigsq: 1.259 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 

in-sample statistics:
 L1 = 7.99 
 L2 = 0.64 
 rmse = 0.06 
 Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.03686 
p-val for zero-mean noise: 0.98717 

```

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ² is based, line 7
the model's estimate of σ², the average of its draws, and line 8 the split R̂ of those draws across the four chains: values above 1.01 suggest that
the chains have not converged to the same distribution (see *Multiple chains and convergence diagnostics* below). Then come in-sample statistics and
tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for caution with
what relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. `BartMachine.cross_validate` gives the out-of-fold predictions of k-fold cross-validation;
R's `k_fold_cv` adds the errors, which `BartMachine.regression_errors` computes as R does. The folds are drawn from the seed, as in R. For regression,
the models of the folds have one chain each, as in R:

<!-- helper -->
```ruby
# L1, L2, RMSE and pseudo-R^2, by the engine as R's
def errors(y, y_hat) = BartMachine.regression_errors(y, y_hat).transform_keys(&:to_sym)
```

```ruby
cv = BartMachine.cross_validate(x, y, num_folds: 10, seed: 1, num_chains: 1, num_threads: THREADS)
y_hat = cv.predictions.map(&:first)
oos = errors(y, y_hat)
check(685, y_hat: y_hat, **oos)
p y_hat.first(7).map { |v| v.round(6) }
p oos.transform_values { |v| v.round(7) }
```

```
[9.368162, 9.821278, 9.844347, 9.904186, 9.633653, 9.653557, 9.82217]
{L1_err: 15.7880918, L2_err: 2.6568461, rmse: 0.1288615, PseudoRsq: 0.9141678}
```

The pseudo-R² is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). Folds can also
be given, as `folds:`, a fold number per row, to keep related rows together or to compare models on the same folds.

How does the number of trees m change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to 5,000
and 200 random splits of the data, which takes about an hour on ten cores. The gem has the same function, `BartMachine.rmse_by_num_trees`; this page
runs it with its defaults (up to 200 trees, 4 replicates) and R's settings for these models:

<!-- helper -->
```ruby
IMAGES = File.join(__dir__, "images")
def picture(figure, name, width: 900, height: 600)
  figure.save(File.join(IMAGES, "vignette_#{name}.png"), width: width, height: height)
end
```

```ruby
rmses = BartMachine.rmse_by_num_trees(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
picture(rmses.figure, "rmse_by_num_trees", height: 500)
```

![RMSE by number of trees](images/vignette_rmse_by_num_trees.png)

In R's figure the error falls quickly up to about m = 50 and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default m ∈ {50, 200}, k ∈ {2, 3, 5} and (ν, q) ∈ {(3, 0.90), (3, 0.99), (10, 0.75)}. `BartMachine.cross_validate` takes the points of the grid; the
rest is a few lines. The grid has R's order, in which m changes fastest, as ties go to the first point. The models of the folds have one chain, the
final model four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as
in R:

<!-- helper -->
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
```

```ruby
bart_machine_cv, best, cv_stats = cv_model(x, y)
check(771, k: best[:k], nu: best[:nu], q: best[:q], num_trees: best[:num_trees])
p best
```

```
{num_trees: 200, nu: 3, q: 0.99, k: 2, alpha: 0.95}
```

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

```ruby
cv = BartMachine.cross_validate(x, y, num_folds: 10, seed: 1, num_chains: 1, k: 2, nu: 3, q: 0.99, num_trees: 200, num_threads: THREADS)
oos = errors(y, cv.predictions.map(&:first))
check(795, **oos)
p oos.transform_values { |v| v.round(7) }
```

```
{L1_err: 15.1241, L2_err: 2.3842899, rmse: 0.122073, PseudoRsq: 0.922973}
```

The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5, which
favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of α shows that the default wins:

```ruby
_, _, cv_stats_alpha = cv_model(x, y, alpha_cvs: [0.5, 0.95])
lowest = cv_stats_alpha.group_by { |s| s[:alpha] }.sort.to_h.transform_values { |stats| stats.map { |s| s[:oos_error] }.min }
check(810, min_oos_error: lowest.values)
p lowest.transform_values { |v| v.round(7) }
```

```
{0.5 => 0.136275, 0.95 => 0.1283312}
```

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws k along with the trees, so that one model averages over it. The gem has the option `sample_k:`, but not the searches.

Predictions are made with `predict`. For the first seven automobiles:

```ruby
first7 = bart_machine_cv.predict(rows(x, 0...7), num_threads: THREADS)
check(862, y_hat: first7)
p first7.map { |v| v.round(6) }
```

```
[9.487417, 9.773217, 9.801512, 10.050428, 9.673369, 9.693852, 9.90826]
```

## Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. R has a function for each: `check_assumption_error_normality`, `check_assumption_homoskedasticity`,
`check_assumption_independence` and, for the sampler, `plot_convergence_diagnostics`. This section takes them in turn on the model of the automobile
data. (Whether a linear model would have been enough is a question about the linear model, not an assumption of BART: see *Is a linear model enough?*,
below.)

### Mean-zero and normal noise

Whether the noise has mean zero is the t-test of R's summary. Normality and heteroskedasticity can be seen in a QQ-plot of the residuals and in a plot
of the residuals against the fitted values; the title of the first has the p value of the Shapiro-Wilk test. The figures of the gem are drawn by the
engine, as those of R; here they are saved as PNG files beside this page (in `guide/images`):

```ruby
picture(BartMachine::Plots.error_assumptions(bart_machine_cv, x, y, num_threads: THREADS), "error_assumptions", width: 600, height: 900)
puts format("Shapiro-Wilk p value: %.3f", shapiro_from_figure(bart_machine_cv, x, y))
```

```
Shapiro-Wilk p value: 0.049
```

![Checks of the errors](images/vignette_error_assumptions.png)

The Shapiro-Wilk test just rejects normality at the 5% level (p = 0.049); the QQ-plot shows a mild departure, mostly in the lower tail. R's
`check_assumption_error_normality` returns the Shapiro-Wilk test and the t-test of mean zero as a data frame. (R's `check_bart_error_assumptions`,
which drew both plots before 2.3.0, still works, with a warning.)

### Constant variance

The spread of the residuals should not change with the fitted values, and in the second plot it does not visibly. A plot shows a fan plainly, but not
every kind of non-constant variance. R's `check_assumption_homoskedasticity` draws that plot and tests constant variance in three ways, each looking
for a different kind: Koenker's studentized form of the Breusch-Pagan test (the least-squares regression of the squared residuals on the predictors),
the special form of White's test (the same with the fitted values and their squares in place of the predictors), and a permutation test of a BART
model of the squared residuals on the predictors, which sees variance that depends on the predictors in any way. On the automobile data none of them
finds evidence against constant variance in R's vignette (p = 0.071, 0.56 and 0.49). The gem does not have these tests yet.

### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. R's `check_assumption_independence` takes three kinds: an order (the Ljung-Box test of the autocorrelation
of the residuals and the Durbin-Watson statistic), groups (the intraclass correlation of the residuals) and coordinates (Moran's I on the nearest
neighbours of each row), and for each also compares a BART model of the residuals on that structure with models of permuted residuals. The automobile
data have no order, but cars of the same body style could share something that the predictors miss; with the body style as the groups, R's vignette
finds no evidence of it (p = 0.39 and 0.575). It then simulates the scores of students of 30 schools, on which both tests reject, and a random
intercept for each school predicts much better. The gem does not have these tests yet.

### Is a linear model enough?

R's vignette has this test among its *Tests*, as it is not an assumption of BART; here it comes with the checks of the residuals.

The gem can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test` fits a
linear model, builds a model of its residuals and runs the test of all covariates (see *Does a variable matter?*) on it. In Ruby it is two calls: the
residuals of least squares on the model's features, and `BartMachine.permutation_test` without columns, which permutes the response. (R computes the
residuals in its engine; the Gram-Schmidt residuals above can differ from them in the last digits, which here changes no number that is shown.)

```ruby
residuals = ols_residuals(bart_machine, x, y)
linearity = BartMachine.permutation_test(x, residuals, num_permutations: 100, seed: 1, num_chains: 4, num_threads: THREADS)
check(1655, pval: linearity.p_value)
p linearity.p_value
```

```
0.009900990099009901
```

None of the 100 models built on permuted residuals predicted them as well as the model of the actual residuals (p = 1/101): a linear model misses part
of the relationship.

### Convergence

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots, and so does
`BartMachine::Plots.convergence_diagnostics`: the draws of σ² by iteration (the burn-in of the first chain, then the kept draws of each chain, with
their average and a 95% band), the share of accepted Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of
nodes and the average depth of the trees in each kept draw:

```ruby
picture(BartMachine::Plots.convergence_diagnostics(bart_machine_cv), "convergence_diagnostics", width: 1200, height: 840)
```

![Convergence diagnostics](images/vignette_convergence_diagnostics.png)

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare the chains are the subject of the
next section.

## Multiple chains and convergence diagnostics

`num_chains:` sets the number of chains. Each has its own burn-in of `num_burn_in` iterations and draws `num_samples / num_chains` (rounded up)
samples, which are pooled. With `dispersed_starts: true`, each chain starts from trees drawn from the tree prior instead of from stumps, so that the
chains start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al.
(2024) show that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and that splitting a
fixed budget of draws among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation (6) below) with n = 500 and p = 10 predictors, five of which are noise. `convergence` gives the
rank-normalized split R̂ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of σ²:

```ruby
friedman = read("friedman_chains.csv")
y_fr = friedman["y"]
x_fr = without(friedman, "y")
bart_machine_fr = BartMachine.fit(x_fr, y_fr, num_chains: 4, dispersed_starts: true, seed: 1, num_threads: THREADS)
c = bart_machine_fr.convergence
check(1147, sigsq_rhat: c.rhat, sigsq_ess_bulk: c.ess_bulk, sigsq_ess_tail: c.ess_tail)
puts "#{bart_machine_fr.num_chains} chains of #{bart_machine_fr.num_samples / bart_machine_fr.num_chains} post burn-in draws each"
puts format("sigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f", c.rhat, c.ess_bulk, c.ess_tail)
```

```
4 chains of 250 post burn-in draws each
sigsq  R-hat 1.177  ESS bulk 16  ESS tail 42
```

`convergence_diagnostics`, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of trees in each
iteration and for the posterior draws of f(x) at 50 evenly spaced training rows (from the training data, which a model does not keep), and for each
quantity the largest Geweke |z| over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with the mean of its
last 50%, and so works even with a single chain. Its text is R's `print()` of them:

```ruby
diagnostics_fr = bart_machine_fr.convergence_diagnostics(x_fr, num_threads: THREADS)
leaves = diagnostics_fr["quantity"].index(2)
f_x = diagnostics_fr["quantity"].each_index.select { |i| diagnostics_fr["quantity"][i] == 3 }
check(1147, num_leaves: %w[rhat ess_bulk ess_tail].map { |name| diagnostics_fr[name][leaves] },
            f_x_max_rhat: f_x.map { |i| diagnostics_fr["rhat"][i] }.max)
puts diagnostics_fr
```

```
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq        R-hat   1.177  ESS bulk      16  ESS tail      42  Geweke max|z| 10.60  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.288  ESS bulk      11  ESS tail      50  Geweke max|z|  5.59  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.314, max 1.790;  ESS bulk: min 6;  ESS tail: min 14
    50 of 50 rows with R-hat > 1.01: 480 (1.790), 21 (1.766), 235 (1.723), 327 (1.720), 32 (1.574), 469 (1.544), 276 (1.521), 72 (1.511), 11 (1.497), 82 (1.480), ...
    Geweke max|z|: median 5.51, max 17.84;  48 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 50 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree; consider a longer burn-in (num_burn_in) or more iterations.
```

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains are the remedy. The plot of the draws of σ² shows their slow descent in the
first chain:

```ruby
picture(BartMachine::Plots.convergence_diagnostics(bart_machine_fr), "convergence_diagnostics_chains", width: 1200, height: 840)
```

![Convergence diagnostics of four dispersed chains](images/vignette_convergence_diagnostics_chains.png)

Successive draws of a chain are strongly autocorrelated. With `thin: 20`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

```ruby
bart_machine_thin = BartMachine.fit(x_fr, y_fr, num_chains: 4, dispersed_starts: true, thin: 20, seed: 1, num_threads: THREADS)
c = bart_machine_thin.convergence
check(1261, sigsq: [c.rhat, c.ess_bulk, c.ess_tail])
puts format("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f", c.rhat, c.ess_bulk, c.ess_tail)
```

```
sigsq  rhat 1.17  ess_bulk 16.20  ess_tail 68.51
```

The first two rows of its `convergence_diagnostics`, as R's vignette shows them:

```ruby
diagnostics_thin = bart_machine_thin.convergence_diagnostics(x_fr, num_threads: THREADS)
check(1261, num_leaves: %w[rhat ess_bulk ess_tail].map { |name| diagnostics_thin[name][1] })
puts "  rhat ess_bulk ess_tail"
2.times { |i| puts format("%d %.2f %.2f %.2f", i + 1, diagnostics_thin["rhat"][i], diagnostics_thin["ess_bulk"][i], diagnostics_thin["ess_tail"][i]) }
```

```
  rhat ess_bulk ess_tail
1 1.17 16.20 68.51
2 1.05 63.85 596.95
```

The rows are σ² and the number of leaves. The R̂ of the number of leaves fell from 1.29 to 1.05 and that of σ² stayed at about 1.17 (1.18 without
thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so thinning does not
replace a longer burn-in. With `num_warm_start: 5`, the first 5 burn-in iterations instead draw every tree from the root down, scoring the split
values of all predictors (He and Hahn 2023), which can be a much faster way to a good start.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are *credible
intervals* for the conditional expectation of y. *Prediction intervals* for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:

```ruby
ci = bart_machine_cv.credible_intervals(rows(x, [99]), conf_level: 0.95, num_threads: THREADS)
pi = bart_machine_cv.prediction_intervals(rows(x, [99]), conf_level: 0.95, num_threads: THREADS)
check(1311, ci: ci)
check(1319, pi: pi)
p ci.map { |row| row.map { |v| v.round(2) } }
p pi.map { |row| row.map { |v| v.round(2) } }
```

```
[[8.75, 8.99]]
[[8.66, 9.07]]
```

Both return an Array with a row per observation and its lower and upper ends. The prediction interval is wider, as it has the noise too. `posterior`
returns the draws themselves, a row per row of the data and a column per draw, from which any posterior summary can be computed.

How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with `set.seed(13)`):

```ruby
test = read("friedman_intervals_test.csv")
y_test, f_test = test["y"], test["f"]
x_test = without(test, "y", "f")
covered = ->(ends, truth) { ends.zip(truth).count { |(lo, hi), v| lo <= v && v <= hi }.fdiv(truth.size) }
ci = bart_machine_fr.credible_intervals(x_test, num_threads: THREADS)
pred = bart_machine_fr.prediction_intervals(x_test, num_threads: THREADS)
check(1357, coverage: covered.call(ci, f_test))
check(1364, coverage: covered.call(pred, y_test))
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

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against the true f(x) and against y; a blue dot is a value inside its interval, a red cross one outside:

![Credible intervals for f(x), new observations](images/vignette_credible_intervals.png) ![Prediction intervals for y, new
observations](images/vignette_prediction_intervals.png)

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000; with
four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this gem one per thread.
Set `num_chains: 4` or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). `BartMachine.var_importance` builds those models, and its `figure` draws the averages
with 95% confidence intervals:

```ruby
model_options = { k: 2, nu: 3, q: 0.99, num_chains: 4, seed: 1, num_threads: THREADS }   # those of bart_machine_cv, besides its number of trees
importance = BartMachine.var_importance(x, y, num_replicates: 20, **model_options)
picture(importance.figure, "var_importance", width: 1200, height: 600)
```

![Inclusion proportions](images/vignette_var_importance.png)

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule, a predictor that a tree splits on many times (to fit a nonlinear effect, say) counts
once (`count_trees: true`, R's `type = "trees"`):

```ruby
vi = BartMachine.var_importance(x, y, count_trees: true, num_replicates: 5, **model_options)
top = vi.mean.sort_by.with_index { |(_, share), j| [-share, j] }.first(5).to_h
check(1487, props: top.values, names: top.keys)
p top.transform_values { |v| v.round(3) }
```

```
{"horsepower" => 0.089, "curb_weight" => 0.089, "width" => 0.074, "city_mpg" => 0.067, "length" => 0.061}
```

`split_counts` gives the number of splits on each feature in each posterior draw, and `inclusion_proportions` their shares.

## Tests

R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters (`cov_importance_test`), and whether a linear model would have captured the relationship (`linearity_test`,
which this vignette runs above, with the checks of the residuals). (The checks of BART's own assumptions are in *Assumption checking*.)

### Does a variable matter?

Does xⱼ affect the response, controlling for the other variables? We record the pseudo-R² of the model, then permute the column of xⱼ, which destroys
any relationship between xⱼ and y, build a model of the permuted data and record its "null" pseudo-R², and repeat. The p value is the share of the
models, the null ones and the model itself, whose pseudo-R² is at least as large: if b of B null samples are, p = (b + 1) / (B + 1), which is never
zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a set of covariates, the rows of their
columns are permuted together, which keeps the relations between them; to test all covariates, the response is permuted instead. The models of the
null samples have the settings of the model, including its number of chains.

```ruby
top_10 = %w[width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base]
cv_options = model_options.merge(num_trees: 200)
tests = {
  "width" => BartMachine.permutation_test(x, y, "width", **cv_options),
  "body_style" => BartMachine.permutation_test(x, y, "body_style", **cv_options),
  "the 10 most split-on" => BartMachine.permutation_test(x, y, top_10, **cv_options),
  "all covariates" => BartMachine.permutation_test(x, y, **cv_options)
}
check(1597, pvals: tests.values.map(&:p_value))
p tests.transform_values { |test| test.p_value.round(3) }
tests.each_with_index { |(name, test), j| picture(test.figure(title: name), "permutation_test_#{j + 1}", width: 700, height: 500) }
```

```
{"width" => 0.98, "body_style" => 0.525, "the 10 most split-on" => 0.03, "all covariates" => 0.01}
```

![width](images/vignette_permutation_test_1.png) ![body_style](images/vignette_permutation_test_2.png) ![The 10 most
split-on](images/vignette_permutation_test_3.png) ![All covariates](images/vignette_permutation_test_4.png)

`body_style` is a factor: its indicators are permuted together. Neither `width` (p = 0.98) nor `body_style` (p = 0.52) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample* pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be. The plots show the null samples and, as a blue line, the model.

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can `BartMachine.permutation_test` with `stop_alpha:`. The tests above build all the null
models, as R's vignette does.



## Partial dependence

How does xⱼ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$

is estimated by f̂ⱼ(xⱼ) = 1/n ∑ᵢ₌₁ⁿ f̂(xⱼ, x<sub>-j,i</sub>), the average prediction over the training data with xⱼ set to a value. As BART has a
posterior distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates it at the 5th, 10th, 20th,
..., 90th and 95th percentiles of the predictor, which `quantile` computes as R's `quantile` does:

<!-- helper -->
```ruby
def quantile(values, p)
  sorted = values.compact.sort
  h = (sorted.size - 1) * p
  lo = h.floor
  lo + 1 < sorted.size ? sorted[lo] + (h - lo) * (sorted[lo + 1] - sorted[lo]) : sorted[lo]
end
```

```ruby
%w[horsepower stroke].each do |feature|
  values = BartMachine::Plots::PD_QUANTILES.map { |p| quantile(x[feature], p) }.uniq
  picture(BartMachine::Plots.partial_dependence(bart_machine_cv, x, feature, values, num_threads: THREADS), "pd_#{feature}", width: 700, height: 500)
end
horsepower = [0.05, 0.95].map { |p| quantile(x["horsepower"], p) }
# the means over the draws, as R's (by the engine)
prices = engine_reduce(bart_machine_cv.partial_dependence(x, "horsepower", horsepower, num_threads: THREADS), of_rows: true, mean: true)
                    .map { |v| Math.exp(v) }
check(1712, prices: prices)
p prices.map { |v| v.round(-1) }
```

```
[9390, 11580]
```

![Partial dependence on horsepower](images/vignette_pd_horsepower.png) ![Partial dependence on stroke](images/vignette_pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.

`partial_dependence` returns the average for every posterior draw (a row per value and a column per draw), for plots of your own; R's `prop_data`, a
random share of the rows, is a subset of the rows here.

## Incorporating missing data

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. With `missing_indicators: true`,
indicators of the missing values are added to the predictors. A model of all 201 automobiles:

```ruby
automobile_all = read("automobile.csv")
y = automobile_all["log_price"]
x = without(automobile_all, "log_price")
bart_machine = BartMachine.fit(x, y, use_missing_data: true, missing_indicators: true, seed: 1, num_threads: 4)
puts "Missing data feature ON: n = #{y.size}, p = #{bart_machine.features.size}"
summary(bart_machine, 1769)
```

```
Missing data feature ON: n = 201, p = 50
bartMachine v2.3.0 for regression

Missing data feature ON
training data size: n = 201 and p = 50 
built in 0.1 secs on 4 cores, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.016 
avg sigsq estimate after burn-in: 0.00879 
split R-hat for sigsq: 1.409 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics() 

in-sample statistics:
 L1 = 10.9 
 L2 = 0.95 
 rmse = 0.07 
 Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.22953 
p-val for zero-mean noise: 0.94426 

```

The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```ruby
complete_all = complete(automobile_all)
complete_features = BartMachine.fit(without(complete_all, "log_price"), complete_all["log_price"], num_samples: 10, num_burn_in: 10, seed: 1).features
new_features = bart_machine.features - complete_features
check(1800, names: new_features)
p new_features
```

```
["engine_location_rear", "engine_type_rotor", "fuel_system_4bbl", "fuel_system_spfi", "M_normalized_losses", "M_bore", "M_stroke", "M_horsepower", "M_peak_rpm"]
```

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```ruby
bart_machine = BartMachine.fit(x, y, use_missing_data: true, seed: 1, num_chains: 4, num_threads: THREADS)
x_star = rows(x, [19])
before = bart_machine.credible_intervals(x_star, num_threads: THREADS)
x_star = x_star.merge("curb_weight" => [nil], "symboling" => [nil])
after = bart_machine.credible_intervals(x_star, num_threads: THREADS)
check(1834, ci: before)
check(1842, ci: after)
p before.map { |row| row.map { |v| v.round(2) } }
p after.map { |row| row.map { |v| v.round(2) } }
```

```
[[8.62, 8.9]]
[[8.61, 9.31]]
```

To impute missing values instead, do so before fitting.

## Variable selection

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the 1 - α quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

```ruby
vs = BartMachine.select_variables(x, y, num_threads: THREADS, options: { use_missing_data: true, seed: 1, num_chains: 1 })
by_share = ->(names) { names.sort_by { |name| -vs.inclusion_proportions[name] } }
check(1872, names: by_share.call(vs.local))
check(1882, names: by_share.call(vs.global_max))
check(1888, names: by_share.call(vs.global_se))
p by_share.call(vs.local)
p by_share.call(vs.global_max)
p by_share.call(vs.global_se)
picture(vs.figure(num_plot: 30), "variable_selection", width: 1200, height: 900)
```

```
["horsepower", "curb_weight", "city_mpg", "wheel_base", "width", "body_style_convertible", "engine_type_ohc", "engine_type_l"]
["horsepower", "curb_weight"]
["horsepower", "body_style_convertible"]
```

The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

![Variable selection](images/vignette_variable_selection.png)

In the top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to α in every setting. This is a property of the rules, not of their implementation
(the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection, which costs power
for weak effects, so the local rule is the one to use when weak effects matter.

Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation, and here it chooses the local rule; the gem does not have it, and it is more than a few lines, so it is left out.

## Informed prior information on covariates

Prior information about the predictors can be given as weights, which the engine normalizes into probabilities: covariates believed to matter are then
proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{6}$$

with 5 predictors that matter and 95 that do not, and σ = 1: 500 observations for training and 500 for testing (drawn by R with `set.seed(11)`). We
give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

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
check(2024, rmse: rmse(bart_machine, xtest, ytest))
check(2033, rmse: rmse(bart_machine_informed, xtest, ytest))
p rmse(bart_machine, xtest, ytest)
p rmse(bart_machine_informed, xtest, ytest)
```

```
1.5705891833580345
1.247462207901768
```

Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse: true` the weights are parameters with
the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then
their prior means:

```ruby
bart_machine_sparse = BartMachine.fit(x, y, sparse: true, seed: 1, num_chains: 4, num_threads: THREADS)
check(2051, rmse: rmse(bart_machine_sparse, xtest, ytest))
p rmse(bart_machine_sparse, xtest, ytest)
```

```
1.2303993519948762
```

The inclusion proportions of the sparse model show which predictors it uses:

```ruby
p bart_machine_sparse.inclusion_proportions.sort_by.with_index { |(_, share), j| [-share, j] }.first(7).to_h.transform_values { |v| v.round(3) }
```

```
{"X1" => 0.295, "X2" => 0.26, "X4" => 0.161, "X3" => 0.146, "X5" => 0.09, "X14" => 0.008, "X7" => 0.007}
```

In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for x₁, x₂, x₄, x₃ and x₅, and at most 0.007 for the others; the gem does not return them. By default the weights of the indicators of a
factor's levels are divided by the number of levels, so that a factor has the weight of a numeric column. With `factor_orders: 30`, every factor with
more than two levels is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random
sets of levels, as in flexBART (Deshpande 2025).

## Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on xⱼ we count the rules on xₖ
below it, adding the counts of (j, k) and (k, j). Summed over the trees and the posterior draws, and averaged over 25 models, they show which
interactions the model uses. On the Friedman function with 10 covariates (500 observations, drawn by R with `set.seed(12)`):

```ruby
train = read("friedman_interactions_train.csv")
y, x = train["y"], without(train, "y")
bart_machine = BartMachine.fit(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
interactions = BartMachine.interactions(x, y, num_replicates: 25, seed: 1, num_chains: 4, num_threads: THREADS)
picture(interactions.figure(num_plot: 10), "interactions", width: 1200, height: 600)
```

![Interactions](images/vignette_interactions.png)

The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂).
`BartMachine.interactions` is R's `interaction_investigator`; `interactions.mean` and `interactions.sd` have the numbers of the figure. Which of these
interactions are *significant* is not addressed here.

## Interaction constraints

`interaction_constraints:` restricts which predictors may interact: an Array of groups of columns (names, or numbers from 0). Below splits on
predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A
group of one predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction alone, and compare
with the default model on 1,000 test observations:

```ruby
test = read("friedman_interactions_test.csv")
ytest, xtest = test["y"], without(test, "y")
bart_machine_constrained = BartMachine.fit(x, y, interaction_constraints: [%w[X1 X2], ["X3"], ["X4"], ["X5"]], seed: 1, num_chains: 4,
                                                 num_threads: THREADS)
check(2173, rmse: rmse(bart_machine, xtest, ytest))
check(2184, rmse: rmse(bart_machine_constrained, xtest, ytest))
p rmse(bart_machine, xtest, ytest)
p rmse(bart_machine_constrained, xtest, ytest)
```

```
1.2183876365019883
1.1817426414450958
```

The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `num_cuts:` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

```ruby
train = read("heavy_tailed_train.csv")
test = read("heavy_tailed_test.csv")
bart_machine_default = BartMachine.fit(without(train, "y"), train["y"], seed: 2, num_chains: 4, num_threads: THREADS)
bart_machine_grid = BartMachine.fit(without(train, "y"), train["y"], num_cuts: 100, seed: 2, num_chains: 4, num_threads: THREADS)
check(2210, rmse: rmse(bart_machine_default, without(test, "y"), test["y"]))
check(2226, rmse: rmse(bart_machine_grid, without(test, "y"), test["y"]))
p rmse(bart_machine_default, without(test, "y"), test["y"])
p rmse(bart_machine_grid, without(test, "y"), test["y"])
```

```
42.26120573106561
36.351886057144505
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

## Additions to the sampler

R's vignette goes on with the additions to the sampler of bartMachine 2.3.0: a linear part with random intercepts, censored responses, ordinal
responses, heteroskedastic BART and Bayesian causal forests. The gem does not wrap them yet, so they are left out here.

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `BartMachine.fit_array` builds all 10 from the data and the options,
the first being the model of `BartMachine.fit`, and `BartMachine.average_prediction` averages the predictions as R does:

```ruby
train = read("friedman_interactions_train.csv")
y, x = train["y"], without(train, "y")
test = read("friedman_interactions_test.csv")
ytest, xtest = test["y"], without(test, "y")
bart_machine_arr = BartMachine.fit_array(x, y, 10, seed: 1, num_chains: 4, num_threads: THREADS) # R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = BartMachine.average_prediction(bart_machine_arr, xtest, num_threads: THREADS)
rmse_arr = Math.sqrt(mean(y_hat_arr.zip(ytest).map { |a, b| (a - b)**2 }))
check(2613, rmse: rmse_arr)
p rmse_arr
```

```
1.187794953540463
```

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

## Saving models, and sharing them with other languages

A model is written to a file (`save`), or turned into bytes (`to_bytes`), in the engine's own format, which the packages for every language read
alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, Python or Julia. The training data are not in the file,
nor the names of the two classes of a classification model (give them to `load` as `classes:`).

`Marshal` works as well, and keeps the labels of the classes.

```ruby
bart_machine = BartMachine.fit(x, y, seed: 1, num_chains: 4, num_threads: THREADS) # R's bartMachine(X, y, seed = 1), on the Friedman data above
path = File.join(Dir.mktmpdir, "bart_demo.bart")
bart_machine.save(path)                # R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = BartMachine.load(path)        # R's bart_machine_load("bart_demo.bart"), in this or any other language
first4 = loaded.predict(rows(x, 0...4), num_threads: THREADS)
size = File.size(path) / 1e6
same = first4 == bart_machine.predict(rows(x, 0...4), num_threads: THREADS)
check(2647, y_hat: first4)
check(2724, size: size, same: same ? 1 : 0)
p first4.map { |v| v.round(6) }
p [size, same]
```

```
[11.793451, 22.800002, 17.371068, 4.943553]
[1.29143, true]
```

For the same data, options and seed every language writes the same bytes: the file is that of R, byte for byte, and its size is R's.

The functions that need the training data, such as `BartMachine.cross_validate` and `BartMachine.permutation_test`, take it as an argument, so they
work with a model that was loaded, given the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does
not have is the record of its sampler (the burn-in and the acceptance of the proposals), which `BartMachine::Plots.convergence_diagnostics` needs.

## Reproducibility

The `seed:` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `num_chains:` a seeded model is the same for any number of threads, and on every platform:

```ruby
bm4 = BartMachine.fit(x, y, num_chains: 4, seed: 1, num_threads: 4)
bm1 = BartMachine.fit(x, y, num_chains: 4, seed: 1, num_threads: 1)
check(2808, same: bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1))
p bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1)
```

```
true
```

The seed also decides every random step of the functions that use it: the folds of `BartMachine.cross_validate`, the permutations of
`BartMachine.permutation_test` and `BartMachine.select_variables`, and the models of `BartMachine.var_importance` and `BartMachine.interactions`.
Calling one of them twice gives the same result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.

# Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette:

<!-- helper -->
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


A model for classification has the same settings except q and ν, as there is no σ². A response of two classes makes a classification model; it
predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. (In Ruby the target is the
second class in sorted order unless `positive_class:` says otherwise, so we give `positive_class: "No"`.) For classification, R's `bartMachineCV`
chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1 outcome), over m
∈ {50, 200}. Since bartMachine 2.3.0 a model for classification draws k (`sample_k`); its draws are more autocorrelated, so such a model keeps 1,500
posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed k. As k is sampled, R tries only k = 2, the start
of every chain; the models of the folds have four chains here:

<!-- helper -->
```ruby
def cv_model_classification(x, y, k_cvs: [2], num_trees_cvs: [50, 200], seed: 1, **options)
  points = k_cvs.product(num_trees_cvs).map { |k, m| { num_trees: m, k: k } }
  cv = BartMachine.cross_validate(x, y, points, num_folds: 5, seed: seed, num_chains: 4, num_threads: THREADS, **options)
  target = y.map { |v| v == options[:positive_class] ? 1.0 : 0.0 }
  brier = points.each_index.map { |j| BartMachine.classification_errors(target, cv.predictions.map { |row| row[j] })["brier_score"] }
  best = brier.each_index.min_by { |j| [brier[j], j] }
  cv_stats = points.each_with_index.map { |point, j| point.merge(oos_error: brier[j]) }.sort_by.with_index { |s, j| [s[:oos_error], j] }
  [BartMachine.fit(x, y, seed: seed, num_threads: 4, **points[best], **options), points[best], cv_stats]
end
```

```ruby
bart_machine_cv, best, cv_stats = cv_model_classification(x, y, positive_class: "No")
check(2861, k: best[:k], num_trees: best[:num_trees])
p best
```

```
{num_trees: 200, k: 2}
```

R's summary of a classification model gives the split R̂ of the number of leaves (there is no σ²) and the confusion matrix of the training data, with
the error rates of the rows and of the columns. `confusion_matrix` and `show_table` make the same table of other predictions (the out-of-fold ones
below):

<!-- helper -->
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
```

```ruby
summary(bart_machine_cv, 2872) # R's print(bart_machine_cv): its confusion matrix in the training data
```

```
bartMachine v2.3.0 for classification

k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
training data size: n = 332 and p = 7 
built in 0.5 secs on 4 cores, 200 trees, 250 burn-in and 1500 post. samples 

split R-hat for num leaves: 1.015 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()

confusion matrix:

           predicted No predicted Yes model errors
actual No       209.000        14.000        0.063
actual Yes       38.000        71.000        0.349
use errors        0.154         0.165        0.157

```

The out-of-fold Brier score of each grid point, from the lowest:

```ruby
check(2899, table: cv_stats.map { |s| [s[:k], s[:num_trees], s[:oos_error]] })
cv_stats.each { |s| puts format("k %3.1f  num_trees %3d  oos_error %.4f", s[:k], s[:num_trees], s[:oos_error]) }
```

```
k 2.0  num_trees 200  oos_error 0.1577
k 2.0  num_trees  50  oos_error 0.1580
```

With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

A response of the numbers 0 and 1 is a regression unless `classification: true` is given; Strings, Symbols and booleans with two values are classes.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels. The threshold (R's `prob_rule_class`) is the argument `prob_rule:` of `predict_class`:

```ruby
bart_machine_07 = BartMachine.fit(x, y, positive_class: "No", seed: 1, num_threads: 4)
summary(bart_machine_07, 2939, prob_rule: 0.7)
```

```
bartMachine v2.3.0 for classification

k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
training data size: n = 332 and p = 7 
built in 0.2 secs on 4 cores, 50 trees, 250 burn-in and 1500 post. samples 

split R-hat for num leaves: 1.065 (4 chains)  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()

confusion matrix:

           predicted No predicted Yes model errors
actual No       176.000        47.000        0.211
actual Yes       12.000        97.000        0.110
use errors        0.064         0.326        0.178

```

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```ruby
cv = BartMachine.cross_validate(x, y, num_folds: 10, seed: 1, num_chains: 4, positive_class: "No", num_threads: THREADS)
p_no = cv.predictions.map(&:first)
oos = BartMachine.classification_errors(y.map { |v| v == "No" }, p_no) # the counts, Brier score and log loss, by the engine as R's
table = confusion_matrix(oos["counts"])
show_table(table)
brier, log_loss = oos.values_at("brier_score", "log_loss")
check(2969, table: table.map { |row| row.map { |v| v.round(3) } })
check(2979, brier_score: brier, log_loss: log_loss)
p({ brier_score: brier.round(7), log_loss: log_loss.round(7) })
```

```
              predicted No predicted Yes  model errors
actual No          197.000        26.000         0.117
actual Yes          49.000        60.000         0.450
use errors           0.199         0.302         0.226
{brier_score: 0.148596, log_loss: 0.4595751}
```

Probabilities of "No" and class labels:

```ruby
first2 = rows(x, 0...2)
prob = bart_machine_cv.predict(first2, num_threads: THREADS)
labels = bart_machine_cv.predict_class(first2, num_threads: THREADS)
check(3000, prob: prob)
check(3006, labels: labels)
p prob.map { |v| v.round(3) }
p labels
```

```
[0.363, 0.902]
["Yes", "No"]
```

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```ruby
age_test = BartMachine.permutation_test(x, y, "age", positive_class: "No", **best, seed: 1, num_chains: 4, num_threads: THREADS)
check(3029, pval: age_test.p_value)
p age_test.p_value.round(3)
picture(age_test.figure(title: "age"), "permutation_test_age", width: 700, height: 500)
```

```
0.079
```

![The test of age](images/vignette_permutation_test_age.png)

R compares the errors after rounding them to three decimals, the gem without rounding; they agree here.

Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in `age`, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:

```ruby
values = BartMachine::Plots::PD_QUANTILES.map { |p| quantile(x["glu"], p) }.uniq
picture(BartMachine::Plots.partial_dependence(bart_machine_cv, x, "glu", values, num_threads: THREADS), "pd_glu", width: 700, height: 500)
```

![Partial dependence on glu](images/vignette_pd_glu.png)

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```ruby
ci = bart_machine_cv.credible_intervals(first2, num_threads: THREADS)
check(3077, ci: ci)
p ci.map { |row| row.map { |v| v.round(3) } }
```

```
[[0.106, 0.697], [0.698, 0.99]]
```

`posterior` returns the draws of the probabilities.

R's vignette then shows a model of three classes, the `iris` data of R, which are not among the data of this vignette; the gem has multiclass
classification (`BartMachine.fit` with a response of three or more classes, `BartMachine.fit_multiclass`), but this example is left out.

# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. In Ruby they are `BartMachine.fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent` and `fit_hurdle`.
Each takes the covariates as a Hash of columns, its responses and the options of `BartMachine.fit` that set the prior and the chains (`num_trees:`,
`num_samples:`, `seed:`, ...), with the same defaults; their results are Hashes of Arrays under R's names (a matrix is an Array of rows).

## Causal effects

The effects are estimated as Hill (2011) proposed: the response surface f(x, z) is a BART model with the treatment as one more covariate, every unit
is predicted under treatment and under control, and the differences f(xᵢ, 1) - f(xᵢ, 0) of the posterior draws are draws of the individual effects.
Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the
controls (ATC); they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated propensity score as a
covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A binary response is fit
by classification (`binary: true`), and the effects are then differences of probabilities.

A binary treatment z whose effect grows with x₂, and a confounder x₁ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):

```ruby
causal_data = read("causal.csv")
causal = BartMachine.fit_causal(causal_data.slice("x1", "x2"), causal_data["z"], causal_data["y"], seed: 1, num_chains: 4,
                                num_threads: THREADS)
s = causal.summary
puts "n = #{s["num_units"][0].to_i} (#{s["num_treated"][0].to_i} treated), propensity score as covariate: estimated"
puts "overlap rule \"sd\" flags #{s["num_flagged"][0].to_i} units"
e = causal.estimates
estimates = e["estimand"].each_index.map { |i| %w[estimate sd lower upper n].map { |k| e[k][i] } }
check(3258, estimates: estimates.flatten, treated: s["num_treated"], flagged: s["num_flagged"])
puts format("%-8s %8s %8s %8s %8s %4s", "estimand", "estimate", "sd", "lower", "upper", "n")
e["estimand"].each_with_index { |name, i| puts format("%-8s %8.3f %8.4f %8.3f %8.3f %4d", name, *estimates[i]) }
```

```
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 11 units
estimand estimate       sd    lower    upper    n
ATE         1.285   0.1055    1.086    1.484  500
ATT         1.303   0.1133    1.080    1.522  263
ATC         1.265   0.1114    1.050    1.477  237
```

The effect of the treatment is 1 + x₂, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here the same
table:

```ruby
check(3291, tidy: estimates.flatten)
puts format("%-4s %10s %10s %10s %10s %4s", "term", "estimate", "std.error", "conf.low", "conf.high", "n")
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
```

```
term   estimate  std.error   conf.low  conf.high    n
ATE    1.284945  0.1055155   1.085628   1.484092  500
ATT    1.302571  0.1133435   1.079901   1.521823  263
ATC    1.265386  0.1114281   1.050448   1.477195  237
```

`causal.predict` gives the individual effects at new rows, and `causal.fit_results` those at the training rows (`cate_mean`, `cate_lower`, ...).

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (`overlap_rule: "sd"` or `"chisq"`), and are left out of
the averages with `exclude_flagged: true`.

## Survival times

Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid t₁ < … <
t<sub>K</sub>. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0
otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard h(tⱼ | x) = Φ(f(tⱼ, x)) without assuming
proportional hazards, and every posterior draw of f gives one of the survival function S(tⱼ | x) = ∏<sub>l ≤ j</sub> (1 - h(tₗ | x)).

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times, with the time as a covariate:

<!-- helper -->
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
```

```ruby
x = lung.slice("age", "sex", "ph.ecog")
surv = BartMachine.fit_survival(x, lung["time"], lung["status"].map { |v| v == 2 ? 1 : 0 }, num_time_points: 20, seed: 1, num_chains: 4,
                                num_threads: THREADS)
new = { "age" => [62, 62], "sex" => [1, 2], "ph.ecog" => [1, 1] }
curves = surv.predict(new, horizon: 365, num_threads: THREADS)
times = curves["times"].first(6)
survival = [0, 1].map { |row| curves["survival_mean"].first(6).map { |time_row| time_row[row] } }
check(3339, times: times, survival: survival.flatten)
puts times.map { |t| format("%7g", t) }.join
survival.each { |row| puts row.map { |v| format("%7.3f", v) }.join }
```

```
     53     81    107    145    167    181
  0.937  0.880  0.824  0.771  0.722  0.677
  0.969  0.938  0.907  0.877  0.849  0.822
```

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

```ruby
median = [0, 1].map { |i| %w[median_estimate median_lower median_upper].map { |k| curves[k][i] } }
check(3354, median: median.flatten)
median.each { |row| p row }
```

```
[284.0, 210.0, 363.0]
[457.0, 301.0, 624.0]
```

The restricted mean survival time up to 365 days, the expected days alive in the first year:

```ruby
rmst = [0, 1].map { |i| %w[rmst_mean rmst_sd rmst_lower rmst_upper].map { |k| curves[k][i] } }
check(3362, rmst: rmst.flatten)
rmst.each { |row| p row.map { |v| v.round(1) } }
```

```
[256.0, 15.2, 224.5, 286.2]
[300.7, 15.4, 267.9, 327.9]
```

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last row):

```ruby
hr = surv.hazard_ratio(x.merge("sex" => [2] * x["sex"].size), x.merge("sex" => [1] * x["sex"].size), num_threads: THREADS)
average = %w[mean median lower upper].map { |k| hr[k].last }
check(3381, average: average)
p average
```

```
[0.6695903976242923, 0.6610069474565989, 0.5015584977311477, 0.8777567617551698]
```

Women die at about two thirds of the rate of men.

## Competing risks

The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause c gives the probability of an event of cause c at each time for the
subjects at risk who had none of the events of causes 1, …, c - 1 there (as R's `bart_machine_competing_risks`); the cumulative incidence of each
cause follows. 400 subjects with two causes whose hazards grow with x₁ and x₂ (drawn by R with `set.seed(2)`):

```ruby
risks_data = read("competing_risks.csv")
risks = BartMachine.fit_competing_risks(risks_data.slice("x1", "x2"), risks_data["time"], risks_data["cause"].map(&:to_i), num_time_points: 15,
                                        seed: 1, num_chains: 4, num_threads: THREADS)
pred = risks.predict({ "x1" => [0.9, 0.1], "x2" => [0.1, 0.9] }, num_threads: THREADS)
at = [4, 9, 14]
incidence = (0...2).map { |c| (0...2).map { |row| at.map { |j| pred["incidence_mean"][j][(2 * c) + row] } } }
check(3403, times: at.map { |j| pred["times"][j] }, event_1: incidence[0].flatten, event_2: incidence[1].flatten)
incidence.each_with_index do |table, c|
  puts "event_#{c + 1}", at.map { |j| format("%11.7g", pred["times"][j]) }.join
  table.each { |row| puts row.map { |v| format("%11.3f", v) }.join }
end
```

```
event_1
  0.6254741   1.617369   12.76744
      0.332      0.633      0.814
      0.120      0.223      0.291
event_2
  0.6254741   1.617369   12.76744
      0.062      0.112      0.169
      0.267      0.531      0.700
```

## Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. Its running sum over the records of a subject is the expected number of events up to that time given the history.

200 subjects followed for 20 to 60 days, with events whose daily probability grows with x (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events and the
time since the last as covariates; the expected numbers of events per subject follow:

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
check(3440, table: table.flatten)
table.each { |row| p row.map { |v| v.round(3) } }
```

```
[0.168, 23.0, 1, 0.828, 0.161, 0.499, 1.133]
[0.808, 29.0, 2, 3.651, 0.377, 2.955, 4.391]
[0.385, 42.0, 1, 2.121, 0.393, 1.281, 2.857]
```

## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y (the log scale is the default) on the rows with y > 0, with mean μ(x) and error variance σ².
Each pair of posterior draws gives a draw of the mean response p(x) exp(μ(x) + σ² / 2) and one from the posterior predictive distribution, which is
zero with probability 1 - p(x) and log-normal otherwise.

500 rows whose response is 0 with a probability that falls with x₁ (drawn by R with `set.seed(4)`):

```ruby
hurdle_data = read("hurdle.csv")
hurdle = BartMachine.fit_hurdle(hurdle_data.slice("x1", "x2"), hurdle_data["y"], seed: 1, num_chains: 4, num_threads: THREADS)
h = hurdle.predict({ "x1" => [0.1, 0.9], "x2" => [0.5, 0.5] }, num_threads: THREADS)
names = %w[mean lower upper pi_lower pi_upper prob_zero positive_mean]
summary = [0, 1].map { |i| names.map { |k| h[k][i] } }
check(3474, summary: summary.flatten)
puts %w[y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean].join(" ")
summary.each { |row| puts row.map { |v| format("%.3f", v) }.join(" ") }
puts "y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both " \
     "rows, which have a zero with probability #{format("%.3f", h["prob_zero"][0])} and #{format("%.3f", h["prob_zero"][1])}."
```

```
y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean
1.379 0.589 2.453 0.000 9.013 0.745 5.417
3.309 2.354 4.550 0.000 9.544 0.192 4.102
y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.745 and 0.192.
```

`y_hat` is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows. The
probability of a zero falls from 0.745 to 0.192 between the two rows.

## Prior weights, constraints and missing values

The models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector
with a weight per column of the covariates gives the added columns weight 1; `added_weights:` sets theirs too. An added column that no group of
`interaction_constraints:` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the covariates
and the hazard with time. A group may also name an added column, which then belongs to the groups that name it only. Missing values in the covariates
are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model and the person-time records too.

The options of the forests apply to every forest of a model: missing values in the covariates, prior weights and interaction constraints, which may
name the columns that the model adds (here `propensity_score` and `treatment`, numbered after the covariates). 500 rows with a constant effect of 1.5,
of which a quarter miss x₂ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the effect cannot depend on the covariates:

```ruby
options_data = read("wrapper_options.csv")
causal = BartMachine.fit_causal(options_data.slice("x1", "x2"), options_data["z"], options_data["y"], seed: 1, num_chains: 4, num_threads: THREADS,
                                use_missing_data: true, interaction_constraints: [%w[x1 x2 propensity_score], %w[treatment]])
e = causal.estimates
estimates = e["estimand"].each_index.map { |i| %w[estimate sd lower upper n].map { |k| e[k][i] } }
check(3517, estimates: estimates.flatten)
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
cate = causal.fit_results["cate_mean"]
check(3535, range: cate.minmax)
p cate.minmax
```

```
ATE    1.476154  0.1073488   1.269804   1.679612  500
ATT    1.476154  0.1073488   1.269804   1.679612  247
ATC    1.476154  0.1073488   1.269804   1.679612  253
[1.476154496616566, 1.4761544966165678]
```

The individual effects are all the same (the last line, their smallest and largest).

## Interoperability with other languages

R's vignette goes on to move the model saved above between languages: R saves it and writes the first four rows of its data to `x_new.csv` with
`write.csv`, which writes 15 significant digits, and every language predicts from that file the same four numbers, which differ a little from those
above because the rows were rounded. Here the rows are written as `write.csv` writes them, and read back:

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
check(3704, y_hat: y_new)
p y_new.map { |v| v.round(6) }
```

```
[11.786411, 22.810381, 17.655042, 4.929971]
```

# Discussion

The gem brings the engine of the R package to Ruby, with the same models, the same numbers and the same files. What R adds on top of the engine is
mostly a few lines of Ruby, as this page shows; what the gem does not have yet are the searches for hyperparameters, the cross-validated choice of a
variable selection rule, the posterior weights of the sparse prior, the tests of constant variance and of independence of R's
`check_assumption_homoskedasticity` and `check_assumption_independence`, a Shapiro-Wilk test with more than the 3 decimals of the QQ-plot's title, and
the additions to the sampler of R's version 2.3.0 (a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian
causal forests).

# Sampling to Modify Tree Structure

See [vignette_theory.md](vignette_theory.md), section "Sampling to Modify Tree Structure": the grow, prune and change proposals and their
Metropolis-Hastings ratios.

<!-- helper -->
```ruby
File.write(ENV["BARTMACHINE_VIGNETTE_NUMBERS"], JSON.generate(NUMBERS)) if ENV["BARTMACHINE_VIGNETTE_NUMBERS"]
```
