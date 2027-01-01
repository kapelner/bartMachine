# The vignette: bartMachine in Ruby
<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->

This is the counterpart in Ruby of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression Trees*
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought up to
date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of the gem
`bartmachine`.

Every block of code below is run, in order and in one program, when this page is built. It is made from `guide/vignette.src.md` by
`ruby -Ilib guide/build_vignette.rb`. The output under a block is what it printed, and `guide/check_vignette.py`, which builds the page, compares
every number with the same number printed by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the
engine is the same, so the numbers are the same.

The overview of BART (the model, its priors, the posterior and classification) and the appendix on the Metropolis-Hastings steps do not depend on the
language: they are in [vignette_theory.md](vignette_theory.md), copied from R's vignette with its mathematics, which YARD does not show and GitHub
does. The build copies that file from the repository (`bindings/vignette/theory.md`); it is not written by hand.

Where the gem has no counterpart of an R function, this page says so; where a few lines of Ruby make one, they are shown. Left out, as they concern R
alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, and the interoperability with other
R packages and with AI assistants. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the repository's
`calibration-report.md` (see *Calibration and other packages*).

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

# How bartMachine works

## Speed improvements and parallelization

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

## Missing data in bartMachine

R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand
2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and
indicators of missingness can be added as predictors. *Incorporating missing data* below shows it.

## Variable selection by permutation

R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the
predictors with their null distribution from models of permuted responses. *Selecting variables* below shows it, with its three rules.

# Fitting and checking a regression model

We illustrate the gem with real and simulated data, first for regression.

## Computing parameters

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`num_chains: 4` where R leaves it to the number of cores, and the seeds that R gives. The models whose summary is printed, and those whose predictions
are checked with models of folds, instead have a chain per thread on four threads (`num_threads: 4`), which is the same model, as R's summary mentions
the chains only when they were set, and the models of the folds have one chain only when they were not.

Every long call can be stopped with Ctrl+C, `Timeout` or `Thread#kill`, and a `progress:` function can report on it or stop it. Models are freed by
the garbage collector.

The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has. `read` reads
them: a column is numeric if every value that is there reads as a number, and an empty field is missing (`nil`). Below, `THREADS` is the number of
threads this machine allows: a shared machine says so in `BARTMACHINE_THREADS`.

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

After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important *a
priori*. A default model:

```ruby
bart_machine = BartMachine.bart_machine(x, y, seed: 1, num_threads: 4)
```

`BartMachine.default_options` lists the hyperparameters. The model is for regression because the response is numeric. `model.summary` (or
`puts model`) gives R's summary of a model (what R prints for `bart_machine`), line for line. The block below defines `summary`, which prints it:

<!-- helper -->
```ruby
# R's print(model), by the engine
def summary(model, line, prob_rule_class: 0.5)
  text = model.summary(prob_rule_class: prob_rule_class)
  check(line, summary: text.chomp.split("\n", -1))
  puts text
end
```

```ruby
summary(bart_machine, 638)
```

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ² is based, line 7
the model's estimate of σ², the average of its draws, and line 8 the largest split R̂ of f(x) at 50 training rows across the four chains: values above
1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains* below). Then come in-sample statistics and tests of
the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for caution with what
relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. `BartMachine.k_fold_cv` gives the out-of-fold predictions of k-fold cross-validation; R's
`k_fold_cv` adds the errors, which `BartMachine.regression_errors` computes as R does. The folds are drawn from the seed, as in R. For regression, the
models of the folds have one chain each, as in R:

<!-- helper -->
```ruby
# L1, L2, RMSE and pseudo-R^2, by the engine as R's
def errors(y, y_hat) = BartMachine.regression_errors(y, y_hat).transform_keys(&:to_sym)
```

```ruby
cv = BartMachine.k_fold_cv(x, y, k_folds: 10, seed: 1, num_chains: 1, num_threads: THREADS)
y_hat = cv.predictions.map(&:first)
oos = errors(y, y_hat)
check(694, y_hat: y_hat, **oos)
p y_hat.first(7).map { |v| v.round(6) }
p oos.transform_values { |v| v.round(7) }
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
default m ∈ {50, 200}, k ∈ {2, 3, 5} and (ν, q) ∈ {(3, 0.90), (3, 0.99), (10, 0.75)}. `BartMachine.k_fold_cv` takes the points of the grid; the rest
is a few lines. The grid has R's order, in which m changes fastest, as ties go to the first point. The models of the folds have one chain, the final
model four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as in R:

<!-- helper -->
```ruby
NU_Q = [[3, 0.9], [3, 0.99], [10, 0.75]].freeze

def cv_model(x, y, k_cvs: [2, 3, 5], num_trees_cvs: [50, 200], alpha_cvs: [0.95], seed: 1, **options)
  points = alpha_cvs.product(k_cvs, NU_Q, num_trees_cvs).map { |alpha, k, (nu, q), m| { num_trees: m, nu: nu, q: q, k: k, alpha: alpha } }
  cv = BartMachine.k_fold_cv(x, y, points, k_folds: 5, seed: seed, num_chains: 1, num_threads: THREADS, **options)
  rmse = points.each_index.map { |j| BartMachine.regression_errors(y, cv.predictions.map { |row| row[j] })["rmse"] }
  best = rmse.each_index.min_by { |j| [rmse[j], j] }
  cv_stats = points.each_with_index.map { |point, j| point.merge(oos_error: rmse[j]) }.sort_by.with_index { |s, j| [s[:oos_error], j] }
  model = BartMachine.bart_machine(x, y, seed: seed, num_threads: 4, **points[best], **options)
  [model, points[best], cv_stats]
end
```

```ruby
bart_machine_cv, best, cv_stats = cv_model(x, y)
check(780, k: best[:k], nu: best[:nu], q: best[:q], num_trees: best[:num_trees])
p best
```

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

```ruby
cv = BartMachine.k_fold_cv(x, y, k_folds: 10, seed: 1, num_chains: 1, k: 2, nu: 3, q: 0.99, num_trees: 200, num_threads: THREADS)
oos = errors(y, cv.predictions.map(&:first))
check(804, **oos)
p oos.transform_values { |v| v.round(7) }
```

The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5, which
favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of α shows that the default wins:

```ruby
_, _, cv_stats_alpha = cv_model(x, y, alpha_cvs: [0.5, 0.95])
lowest = cv_stats_alpha.group_by { |s| s[:alpha] }.sort.to_h.transform_values { |stats| stats.map { |s| s[:oos_error] }.min }
check(819, min_oos_error: lowest.values)
p lowest.transform_values { |v| v.round(7) }
```

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws k along with the trees, so that one model averages over it. The gem has the option `sample_k:`, and
`BartMachine.bart_machine_cv` has the searches.

Predictions are made with `predict`. For the first seven automobiles:

```ruby
first7 = bart_machine_cv.predict(rows(x, 0...7), num_threads: THREADS)
check(890, y_hat: first7)
p first7.map { |v| v.round(6) }
```

## Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The gem has a check for each assumption about the noise, with R's names: `check_assumption_error_normality`,
`check_assumption_homoskedasticity` and `check_assumption_independence`. For the sampler see *Convergence of the sampler* below. This section takes
the three in turn on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an
assumption of BART: see *Is a linear model enough?*, in *Tests*.)

### Mean-zero and normal noise

`check_assumption_error_normality` tests the residuals in two ways: the Shapiro-Wilk test of normality, and the t-test of a mean of zero, which is the
one in the model's summary. Its result has the tests and, as `figure`, the normal QQ-plot of the residuals, which the engine draws. Here it is saved
as a PNG file beside this page (in `guide/images`). The helper before the check only gathers the numbers for the comparison with R's vignette.

<!-- helper -->
```ruby
# the numbers of the tests of a check, row by row, without the degrees of freedom of the tests that have none
def table_rows(checked) = checked.table.values_at("statistic", "df", "p_value", "n").compact.transpose.flatten.reject { |v| v.to_f.nan? }
```

```ruby
normality = bart_machine_cv.check_assumption_error_normality
check(921, table: table_rows(normality))
puts normality
picture(normality.figure, "residuals_qq", width: 800, height: 600)
```

![Normal QQ-plot of the residuals](images/vignette_residuals_qq.png)

The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

### Constant variance

`check_assumption_homoskedasticity` takes the training data, which a model does not keep, and tests in three ways whether the noise has the same
variance everywhere. Its figure shows the residuals against the fitted values:

```ruby
variance = bart_machine_cv.check_assumption_homoskedasticity(x, seed: 1, num_threads: THREADS)
check(981, table: table_rows(variance))
puts variance
picture(variance.figure, "residuals_vs_fitted", width: 800, height: 600)
```

![Residuals against the fitted values](images/vignette_residuals_vs_fitted.png)

`df` is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
variance. The three tests each look for a different kind:

- `breusch_pagan`, Koenker's (1981) studentized form of the Breusch-Pagan test: nR² of the least-squares regression of the squared residuals on the
  predictors, which has a χ² distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance
  that changes linearly with the predictors, and is robust to non-normal noise.
- `white`, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
  that follows the mean, as a fan does.
- `bart`, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-R², with the same model fitted to
  permuted squared residuals, as the test of all covariates does (see *Does a variable matter?*). It sees variance that depends on the predictors in
  any way, also on a predictor that is not in the mean, at the cost of `num_permutations:` short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, `residuals: "out_of_fold"`, seem the better choice, as those in
the sample are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

| Standard deviation of the noise | Rows | Breusch-Pagan | White | BART |
|---|---|---|---|---|
| constant (should be about 5%), in-sample residuals | 200 | 5.5% | 5.0% | 4.0% |
| | 500 | 3.0% | 4.0% | 2.5% |
| constant, out-of-fold residuals | 200 | 9.5% | 8.0% | 12.5% |
| | 500 | 5.0% | 6.0% | 5.5% |
| a fan, `0.05 + 2.5 * x1^2` | 200 | 100% | 99% | 90% |
| | 500 | 100% | 100% | 100% |
| linear in `x1`, `0.5 + x1` | 200 | 97% | 87% | 47% |
| | 500 | 100% | 100% | 61% |
| U-shaped in `x1`, `0.2 + 2 * abs(x1 - 0.5)` | 200 | 10% | 74% | 59% |
| | 500 | 8% | 98% | 89% |
| U-shaped in `x3`, which is not in the mean, `0.2 + 2 * abs(x3 - 0.5)` | 200 | 10% | 4% | 69% |
| | 500 | 7% | 4% | 89% |

These are the shares of rejections at the 5% level. The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the models have the default settings
and one chain, and the BART test has 39 permutations. There were 200 data sets for each n under constant variance, and 100 for each design and n
otherwise; the other designs have in-sample residuals.

Choosing `heteroskedastic: true` because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when n is small. Since the heteroskedastic model contains the model with one σ², fitting it whenever prediction intervals matter is
a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. `check_assumption_independence` takes three kinds, each with a value per training row:

- `order:`, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
  Durbin-Watson statistic (Durbin and Watson 1950);
- `groups:`, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic
  is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;
- `coordinates:`, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The gem draws nothing here: `check_assumption_independence` gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

```ruby
by_body_style = bart_machine_cv.check_assumption_independence(groups: x["body_style"], seed: 1, num_threads: THREADS)
check(1119, table: table_rows(by_body_style))
puts by_body_style
```

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

```ruby
schools = read("independence_groups.csv")
student_options = { seed: 7, num_chains: 1, num_threads: THREADS }
students = BartMachine.bart_machine(without(schools, "school", "score"), schools["score"], **student_options)
by_school = students.check_assumption_independence(groups: schools["school"], seed: 7, num_threads: THREADS)
check(1133, table: table_rows(by_school))
puts by_school
```

Both tests reject, each with the smallest p value its permutations allow. The remedy is a random intercept for each school (`random_intercepts:`),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

```ruby
held_out, held_in = (0...300).partition { |i| i % 5 == 4 }
training, new_students = rows(schools, held_in), rows(schools, held_out)
plain_s = BartMachine.bart_machine(without(training, "school", "score"), training["score"], **student_options)
intercept_s = BartMachine.bart_machine_extended(without(training, "score"), training["score"], random_intercepts: "school", **student_options)
means = [plain_s.predict(without(new_students, "school", "score")), intercept_s.predict(without(new_students, "score"))["mean"]]
held_out_rmse = means.map { |m| BartMachine.regression_errors(new_students["score"], m)["rmse"] }
check(1155, rmse: held_out_rmse)
puts format("out-of-sample RMSE: plain %.3f, random intercepts %.3f", *held_out_rmse)
```

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

```ruby
readings = read("independence_order.csv")
day_model = BartMachine.bart_machine(without(readings, "ozone"), readings["ozone"], seed: 8, num_chains: 1, num_threads: THREADS)
by_day = day_model.check_assumption_independence(order: (1..200).to_a, seed: 8, num_threads: THREADS)
check(1176, table: table_rows(by_day))
puts by_day
```

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

```ruby
land_plots = read("independence_coordinates.csv")
land = BartMachine.bart_machine(without(land_plots, "east", "north", "yield"), land_plots["yield"], seed: 8, num_chains: 1, num_threads: THREADS)
by_place = land.check_assumption_independence(coordinates: land_plots["east"].zip(land_plots["north"]), seed: 8, num_threads: THREADS)
check(1191, table: table_rows(by_place))
puts by_place
```

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.


## Convergence of the sampler

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots, and so does
`BartMachine::Plots.plot_convergence_diagnostics`: the draws of σ² by iteration (the burn-in of the first chain, then the kept draws of each chain,
with their average and a 95% band), the share of accepted Metropolis-Hastings proposals in each iteration (a color per chain), and the average number
of nodes and the average depth of the trees in each kept draw:

```ruby
picture(BartMachine::Plots.plot_convergence_diagnostics(bart_machine_cv), "convergence_diagnostics", width: 1200, height: 840)
```

![Convergence diagnostics](images/vignette_convergence_diagnostics.png)

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

### Multiple chains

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
bart_machine_fr = BartMachine.bart_machine(x_fr, y_fr, num_chains: 4, dispersed_starts: true, seed: 1, num_threads: THREADS)
c = bart_machine_fr.convergence
check(1321, sigsq_rhat: c.rhat, sigsq_ess_bulk: c.ess_bulk, sigsq_ess_tail: c.ess_tail)
puts "#{bart_machine_fr.num_chains} chains of #{bart_machine_fr.num_samples / bart_machine_fr.num_chains} post burn-in draws each"
puts format("sigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f", c.rhat, c.ess_bulk, c.ess_tail)
```

`bart_machine_convergence_diagnostics`, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of trees in
each iteration and for the posterior draws of f(x) at 50 evenly spaced training rows (from the training data, which a model does not keep), and for
each quantity the largest Geweke |z| over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with the mean of
its last 50%, and so works even with a single chain. Its text is R's `print()` of them:

```ruby
diagnostics_fr = bart_machine_fr.bart_machine_convergence_diagnostics(x_fr, num_threads: THREADS)
leaves = diagnostics_fr["quantity"].index(2)
f_x = diagnostics_fr["quantity"].each_index.select { |i| diagnostics_fr["quantity"][i] == 3 }
check(1321, num_leaves: %w[rhat ess_bulk ess_tail].map { |name| diagnostics_fr[name][leaves] },
            f_x_max_rhat: f_x.map { |i| diagnostics_fr["rhat"][i] }.max)
puts diagnostics_fr
```

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on
held-out data. The plot of the draws of σ² shows their slow descent in the first chain:

```ruby
picture(BartMachine::Plots.plot_convergence_diagnostics(bart_machine_fr), "convergence_diagnostics_chains", width: 1200, height: 840)
```

![Convergence diagnostics of four dispersed chains](images/vignette_convergence_diagnostics_chains.png)

Successive draws of a chain are strongly autocorrelated. With `thin: 20`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

```ruby
bart_machine_thin = BartMachine.bart_machine(x_fr, y_fr, num_chains: 4, dispersed_starts: true, thin: 20, seed: 1, num_threads: THREADS)
c = bart_machine_thin.convergence
check(1436, sigsq: [c.rhat, c.ess_bulk, c.ess_tail])
puts format("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f", c.rhat, c.ess_bulk, c.ess_tail)
```

The first two rows of its `bart_machine_convergence_diagnostics`, as R's vignette shows them:

```ruby
diagnostics_thin = bart_machine_thin.bart_machine_convergence_diagnostics(x_fr, num_threads: THREADS)
check(1436, num_leaves: %w[rhat ess_bulk ess_tail].map { |name| diagnostics_thin[name][1] })
puts "  rhat ess_bulk ess_tail"
2.times { |i| puts format("%d %.2f %.2f %.2f", i + 1, diagnostics_thin["rhat"][i], diagnostics_thin["ess_bulk"][i], diagnostics_thin["ess_tail"][i]) }
```

The rows are σ² and the number of leaves. The R̂ of the number of leaves fell from 1.29 to 1.05 and that of σ² stayed at about 1.17 (1.18 without
thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so thinning does not
replace a longer burn-in. With `num_warm_start: 5`, the first 5 burn-in iterations instead draw every tree from the root down, scoring the split
values of all predictors (He and Hahn 2023), which can be a much faster way to a good start.

## Building in the background

Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so Ruby need not wait for the model: you can
see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the functions for it, in the order in
which you may need them:

- `BartMachine.bart_machine` with `wait: false` starts the chains and returns at once.
- `bart_machine_progress` tells how many draws there are, how long the rest will take and how well the chains agree so far.
- `bart_machine_watch` plots the draws and renews the plot until the build has ended.
- `bart_machine_stop` ends the chains early and keeps their draws.
- `bart_machine_wait` waits for the end and returns the model.

We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With `thin: 100` each chain runs for
100,250 iterations, which gives us some seconds to watch.

### A natural end

The call returns after a moment, long before the draws are made:

```ruby
start = -> { BartMachine.bart_machine(x, y, num_samples: 4000, thin: 100, num_chains: 4, seed: 1, num_threads: THREADS, wait: false) }
natural = start.call
```

`bart_machine_progress` can be called at any time. Here we look every two seconds until the chains are done:

```ruby
loop do
  sleep 2 # ... do something else ...
  now = natural.bart_machine_progress # now.progress, now.num_samples_completed, now.convergence, ...; verbose: true prints R's message
  break if now.done
end
```

The build also has a text for each look, the one that R prints. These were R's first and last:

```
833 / 4000 draws after the burn-in, 21.1% of the iterations in 2 seconds.
Estimated time until completion: 8 seconds.
Split R-hat (ESS): f(x) 1.036 (177), sigma^2 1.025 (269); 4 chains of 201 draws.
Sampling error of the mean prediction: 0.000047 of the variance of y (4 chains).
...
4000 / 4000 draws after the burn-in, 100% of the iterations in 10 seconds (done).
Split R-hat (ESS): f(x) 1.009 (867), sigma^2 1.005 (1188); 4 chains of 1000 draws.
Sampling error of the mean prediction: 0.0000076 of the variance of y (4 chains).
```

What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to
predict with before `bart_machine_wait` has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it,
only the waiting ends: the model is still being built.

```ruby
natural = natural.bart_machine_wait
```

### Convergence in the meantime

The last two lines of each message are about the draws made after the burn-in so far. The first gives the split R̂ and the effective sample size (ESS)
of *Multiple chains*, with the same number of draws from every chain: for f(x) at 50 training rows, of which it shows the largest R̂ and the smallest
ESS, and for σ². The second is the sampling error of the mean prediction. When the build is done, as in the last message above, the R̂ of f(x) and the
sampling error are those of the summary of the model. (While a long build runs, R̂ is of at most 20,000 of its draws.)

```ruby
errors_natural = natural.summary_values.slice("rhat", "sampling_error")
check(1553, **errors_natural.transform_keys(&:to_sym))
p errors_natural.transform_values { |v| format("%.6e", v) }
```

`bart_machine_progress` also returns these numbers. `bart_machine_watch` plots the draws of σ² so far and renews the plot every five seconds until the
build has ended; your function gets each plot, here to save it:

```ruby
build = BartMachine.bart_machine(x, y, num_samples: 4000, num_chains: 4, seed: 1, num_threads: THREADS, wait: false)
build.bart_machine_watch { |now| picture(now.figure, "background_watch", width: 1000, height: 570) }
```

![Draws of a build in the background](images/vignette_background_watch.png)

The figure is its last plot: σ² by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the R̂ and the
effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so their 1,000 draws
each agree less well (R̂ of f(x) 1.31) than those of the model above, which are 100 iterations apart. Interrupting the watching does not end the
build.

These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small R̂ does not prove
convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the
convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer
burn-in made the predictions worse for one function and better for another (the [vignette on the
burn-in](https://kapelner.github.io/bartMachine/articles/burn-in.html), whose studies were run in R on the same engine, has the details). If you stop
when R̂ looks good, that is optional stopping: the R̂ of the stopped model is then too optimistic.

### A manual stop

The same model again, but now we do not have the patience:

```ruby
manual = start.call
sleep 2
manual.bart_machine_stop
manual = manual.bart_machine_wait
raise "the model is not shorter" unless (1...4000).cover?(manual.num_samples)
```

The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
`bart_machine_wait` then gives an error.

### The two models

The model that ended by itself has all 4,000 draws. Here are their number, the R̂ and the effective sample size of σ², and the error in the training
data:

```ruby
sigsq = natural.convergence
rmse_train = natural.summary_values["rmse_train"]
check(1622, natural: [natural.num_samples, sigsq.rhat, sigsq.ess_bulk, rmse_train])
p [natural.num_samples, sigsq.rhat.round(2), sigsq.ess_bulk.round(2), rmse_train.round(3)]
```

When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an R̂ of 1.02 and an effective sample size of 314, and the same
error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the computer is
and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a run with that
many draws gives.

```ruby
again = BartMachine.bart_machine(x, y, num_samples: manual.num_samples, thin: 100, num_chains: manual.num_chains, seed: 1, num_threads: THREADS)
same = again.predict(x) == manual.predict(x)
check(1646, same: same)
p same
```

Four more things are good to know:

- A model can be saved when `bart_machine_wait` has returned it, not while it is built. The chains end with the program.
- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters
  and the models of *Models built on the fits*. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs
  the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the
  final model, and the propensity scores before the effects.
- Only `BartMachine.k_fold_cv` cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are *credible
intervals* for the conditional expectation of y. *Prediction intervals* for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:

```ruby
ci = bart_machine_cv.calc_credible_intervals(rows(x, [99]), conf_level: 0.95, num_threads: THREADS)
pi = bart_machine_cv.calc_prediction_intervals(rows(x, [99]), conf_level: 0.95, num_threads: THREADS)
check(1690, ci: ci)
check(1698, pi: pi)
p ci.map { |row| row.map { |v| v.round(2) } }
p pi.map { |row| row.map { |v| v.round(2) } }
```

Both return an Array with a row per observation and its lower and upper ends. The prediction interval is wider, as it has the noise too.
`bart_machine_get_posterior` returns the draws themselves, a row per row of the data and a column per draw, from which any posterior summary can be
computed.

How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with `set.seed(13)`):

```ruby
test = read("friedman_intervals_test.csv")
y_test, f_test = test["y"], test["f"]
x_test = without(test, "y", "f")
covered = ->(ends, truth) { ends.zip(truth).count { |(lo, hi), v| lo <= v && v <= hi }.fdiv(truth.size) }
ci = bart_machine_fr.calc_credible_intervals(x_test, num_threads: THREADS)
pred = bart_machine_fr.calc_prediction_intervals(x_test, num_threads: THREADS)
check(1736, coverage: covered.call(ci, f_test))
check(1743, coverage: covered.call(pred, y_test))
p covered.call(ci, f_test)
p covered.call(pred, y_test)
first500 = rows(x_test, 0...500)
picture(BartMachine::Plots.plot_y_vs_yhat(bart_machine_fr, first500, f_test.first(500), intervals: :credible, in_sample: false, num_threads: THREADS),
        "credible_intervals", width: 700, height: 600)
picture(BartMachine::Plots.plot_y_vs_yhat(bart_machine_fr, first500, y_test.first(500), intervals: :prediction, in_sample: false, num_threads: THREADS),
        "prediction_intervals", width: 700, height: 600)
```

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against the true f(x) and against y; a blue dot is a value inside its interval, a red cross one outside:

![Credible intervals for f(x), new observations](images/vignette_credible_intervals.png) ![Prediction intervals for y, new
observations](images/vignette_prediction_intervals.png)

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000; with
four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this gem one per thread.
Set `num_chains: 4` or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

## Checking the predictions

The checks of *Assumption checking* ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. A model does not keep its
training data, so the checks take them again. A result has R's tables, R's text, which is what it prints, and R's plot.

### Calibration

If the predictive distribution is right, a central interval of *every* level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). `check_calibration` computes the PIT of every row and tests its uniformity. For the cross-validated
model of the automobile data:

```ruby
calibration = bart_machine_cv.check_calibration(x, seed: 1, plot: false, num_threads: THREADS)
check(1839, table: table_rows(calibration))
puts calibration
```

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 53.1%, 81.2% and 91.9% of the
prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric
errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. `BartMachine.bart_machine_count`
fits Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with `set.seed(1)` (in
`data/counts.csv`), vary more than a Poisson distribution allows:

```ruby
count_data = read("counts.csv")
x_count, y_count = without(count_data, "y"), count_data["y"]
poisson = BartMachine.bart_machine_count(x_count, y_count, seed: 1, num_threads: 4)
negative_binomial = BartMachine.bart_machine_count(x_count, y_count, family: "negative_binomial", seed: 1, num_threads: 4)
calibration = poisson.check_calibration(x_count, seed: 1, num_threads: THREADS)
check(1860, table: table_rows(calibration))
puts calibration
picture(calibration.figure, "calibration_poisson", width: 800, height: 600)
picture(negative_binomial.check_calibration(x_count, seed: 1, num_threads: THREADS).figure, "calibration_negative_binomial", width: 800, height: 600)
```

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.

![Calibration of the Poisson model](images/vignette_calibration_poisson.png) ![Calibration of the negative binomial
model](images/vignette_calibration_negative_binomial.png)

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor; the tests of *Constant variance* look for that. In a small simulation in R (60 data
sets of 300 rows per model; `calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5%
level and found overdispersed counts always.

### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `check_posterior_predictive` gives:

```ruby
predictive = poisson.check_posterior_predictive(x_count, seed: 1, plot: false, num_threads: THREADS)
check(1918, table: predictive.table.values_at("observed", "mean", "lower", "upper", "p_value", "num_draws").transpose)
puts predictive
```

The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest p-value 0.79). `statistics:` takes other choices, also a function of yours. By default the simulated responses are in sample, since
out-of-fold ones, which need `k_folds:` fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, `log_predictive_density` adds up the logarithms of the densities that the models of the other
folds give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

```ruby
densities = [poisson, negative_binomial].map { |model| model.log_predictive_density(x_count, seed: 1, num_threads: THREADS) }
check(1938, table: densities.map { |density| density.table.values_at("log_density", "se", "mean", "n") })
puts densities
```

The same seed gives both models the same folds, so the two can be compared row by row: `pointwise` of a result has the log density of every one. The
negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling
(Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

### Where the model is wrong

A model can be calibrated on the whole and still predict too low in one part of the data. `check_systematic_error_regions` fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all p ≥ 0.865). In the next example, the model is
given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is 2 x₁ plus 3 where x₂ > 0.8
and x₃ > 0.7, plus standard normal noise:

<!-- helper -->
```ruby
# columns (by name) as R prints them: each number with the decimals that 7 significant digits of all the numbers of its column need
def show_columns(columns)
  cells = columns.map do |name, values|
    next [name, *values] if values.first.is_a?(String)

    decimals = values.map { |v| v.zero? ? 0 : format("%.*f", [6 - Math.log10(v.abs).floor, 0].max, v)[/\.(\d*?)0*\z/, 1].to_s.size }.max
    [name, *values.map { |v| format("%.*f", decimals, v) }]
  end
  widths = cells.map { |column| column.map(&:size).max }
  cells.transpose.each { |row| puts row.zip(widths).map { |cell, width| cell.rjust(width) }.join(" ") }
end
```

```ruby
region_data = read("error_regions.csv")
x_region = region_data.slice("x1")
without_x2_x3 = BartMachine.bart_machine(x_region, region_data["y"], seed: 1, num_threads: 4)
regions = without_x2_x3.check_systematic_error_regions(x_region, search_in: without(region_data, "y"), seed: 1, plot: false, num_threads: THREADS).table
check(1960, table: regions.values_at("n", "mean_error", "p_value").transpose)
show_columns(regions.slice("region", "n", "mean_error", "p_value"))
```

The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. `check_calibration` finds nothing wrong with
this model (omnibus p = 0.33): its σ² takes in what the mean leaves out. `search_in:` is what finds the region, as the errors do not depend on the
model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric about 0.
For others it is approximate: with a right model, the smallest p-value was below 0.05 in 13% of the simulated data sets for a binary response and in
10% for negative binomial counts, so for these take the regions as a hint.

### New rows far from the training data

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. `check_extrapolation` computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

```ruby
new_cars = rows(x, 0...3).merge("horsepower" => [100, 200, 600], "width" => [66, 66, 90])
extrapolation = bart_machine_cv.check_extrapolation(x, new_cars, plot: false, num_threads: THREADS)
nearest = extrapolation.table["nearest"].map { |row| row + 1 }   # R counts rows from 1
check(1991, table: extrapolation.table["dissimilarity"].zip(nearest))
puts extrapolation
```

The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval. The text counts the training rows from 1, as R does; the table of the result counts them from 0.

# Understanding a model

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). `BartMachine.investigate_var_importance` builds those models, and its `figure` draws
the averages with 95% confidence intervals:

```ruby
model_options = { k: 2, nu: 3, q: 0.99, num_chains: 4, seed: 1, num_threads: THREADS }   # those of bart_machine_cv, besides its number of trees
importance = BartMachine.investigate_var_importance(x, y, num_replicates: 20, **model_options)
picture(importance.figure, "var_importance", width: 1200, height: 600)
```

![Inclusion proportions](images/vignette_var_importance.png)

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule, a predictor that a tree splits on many times (to fit a nonlinear effect, say) counts
once (`type: "trees"`, R's `type = "trees"`):

```ruby
vi = BartMachine.investigate_var_importance(x, y, type: "trees", num_replicates: 5, **model_options)
top = vi.mean.sort_by.with_index { |(_, share), j| [-share, j] }.first(5).to_h
check(2053, props: top.values, names: top.keys)
p top.transform_values { |v| v.round(3) }
```

`get_var_counts_over_chain` gives the number of splits on each feature in each posterior draw, and `get_var_props_over_chain` their shares.

## Tests

R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters (`cov_importance_test`), and whether a linear model would have captured the relationship
(`linearity_test`). (The checks of BART's own assumptions are in *Assumption checking*.)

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
  "width" => BartMachine.cov_importance_test(x, y, "width", **cv_options),
  "body_style" => BartMachine.cov_importance_test(x, y, "body_style", **cv_options),
  "the 10 most split-on" => BartMachine.cov_importance_test(x, y, top_10, **cv_options),
  "all covariates" => BartMachine.cov_importance_test(x, y, **cv_options)
}
check(2163, pvals: tests.values.map(&:p_value))
p tests.transform_values { |test| test.p_value.round(3) }
tests.each_with_index { |(name, test), j| picture(test.figure(title: name), "permutation_test_#{j + 1}", width: 700, height: 500) }
```

![width](images/vignette_permutation_test_1.png) ![body_style](images/vignette_permutation_test_2.png) ![The 10 most
split-on](images/vignette_permutation_test_3.png) ![All covariates](images/vignette_permutation_test_4.png)

`body_style` is a factor: its indicators are permuted together. Neither `width` (p = 0.98) nor `body_style` (p = 0.53) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample* pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be. The plots show the null samples and, as a blue line, the model.

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can `BartMachine.cov_importance_test` with `stop_alpha:`. The tests above build all the null
models, as R's vignette does.

### Is a linear model enough?

The gem can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test`,
`BartMachine.linearity_test` here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null draws of the
residuals, as the test of all covariates (see *Does a variable matter?*) does. The null draws are not permutations but sign flips: each residual keeps
its record and its size, divided by √(1 - hᵢ) with hᵢ its leverage, and gets a random sign, and the regression on the design is taken once more. If
the noise is independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps its level
when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test, Hemerik,
Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second regression makes
the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983); without it the null models fitted the linear trend that the draws
had, and the test was conservative.

```ruby
linearity = BartMachine.linearity_test(x, y, num_permutations: 100, seed: 1, num_chains: 4, num_threads: THREADS)
check(2239, pval: linearity.p_value)
p linearity.p_value
```

None of the 100 models of null draws predicted them as well as the model of the actual residuals (p = 1/101, the smallest p value possible with 100
draws): a linear model misses part of the relationship.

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
  picture(bart_machine_cv.pd_plot(x, feature, values, num_threads: THREADS).figure, "pd_#{feature}", width: 700, height: 500)
end
horsepower = [0.05, 0.95].map { |p| quantile(x["horsepower"], p) }
# the means over the draws, as R's (by the engine)
prices = engine_reduce(bart_machine_cv.pd_plot(x, "horsepower", horsepower, plot: false, num_threads: THREADS).averages, of_rows: true, mean: true)
                    .map { |v| Math.exp(v) }
check(2296, prices: prices)
p prices.map { |v| v.round(-1) }
```

![Partial dependence on horsepower](images/vignette_pd_horsepower.png) ![Partial dependence on stroke](images/vignette_pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.

`partial_dependence` returns the average for every posterior draw (a row per value and a column per draw), for plots of your own; R's `prop_data`, a
random share of the rows, is a subset of the rows here.

## Drawing the trees

The sections above summarize a model over all its trees. The trees themselves can be drawn: with `print_tree_illustrations`, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`,
`BART_sample_00002.png`, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:

```ruby
BartMachine.bart_machine(x, y, num_trees: 3, num_samples: 4, num_chains: 1, seed: 10, print_tree_illustrations: true)
pictures = Dir["BART_sample_*.png"].sort
puts pictures.join(" ")
File.rename(pictures.first, File.join(IMAGES, "vignette_tree_illustrations.png"))
File.delete(*pictures.drop(1))
```

![The trees of the first posterior sample](images/vignette_tree_illustrations.png)

A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
a leaf (blue). A nominal predictor is split through the indicators of its levels, so `wheel_drive_fwd <= 0` sends the cars without front-wheel drive
to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice (m - 1 times)
the middle of the range of y, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a
model that handles missing values, the picture does not show the side to which a split sends them; `extract_raw_node_data` returns it, with everything
else about the nodes.

The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
censoring, heteroskedastic noise), whose picture has the trees of f only, and for the model that the cross-validated fit finally builds. Models of
more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it.

# Missing data and variable selection

This section fits models to data with missing values and selects the predictors that matter (the methods are in *Missing data in bartMachine* and
*Variable selection by permutation* above).

## Incorporating missing data

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. With `missing_indicators: true`,
indicators of the missing values are added to the predictors. A model of all 201 automobiles:

```ruby
automobile_all = read("automobile.csv")
y = automobile_all["log_price"]
x = without(automobile_all, "log_price")
bart_machine = BartMachine.bart_machine(x, y, use_missing_data: true, missing_indicators: true, seed: 1, num_threads: 4)
puts "Missing data feature ON: n = #{y.size}, p = #{bart_machine.features.size}"
summary(bart_machine, 2419)
```

The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```ruby
complete_all = complete(automobile_all)
complete_features = BartMachine.bart_machine(without(complete_all, "log_price"), complete_all["log_price"], num_samples: 10, num_burn_in: 10, seed: 1).features
new_features = bart_machine.features - complete_features
check(2453, names: new_features)
p new_features
```

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```ruby
bart_machine = BartMachine.bart_machine(x, y, use_missing_data: true, seed: 1, num_chains: 4, num_threads: THREADS)
x_star = rows(x, [19])
before = bart_machine.calc_credible_intervals(x_star, num_threads: THREADS)
x_star = x_star.merge("curb_weight" => [nil], "symboling" => [nil])
after = bart_machine.calc_credible_intervals(x_star, num_threads: THREADS)
check(2486, ci: before)
check(2494, ci: after)
p before.map { |row| row.map { |v| v.round(2) } }
p after.map { |row| row.map { |v| v.round(2) } }
```

To impute missing values instead, do so before fitting.

## Selecting variables

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the 1 - α quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

```ruby
vs = BartMachine.var_selection_by_permute(x, y, num_threads: THREADS, options: { use_missing_data: true, seed: 1, num_chains: 1 })
by_share = ->(names) { names.sort_by { |name| -vs.inclusion_proportions[name] } }
check(2524, names: by_share.call(vs.local))
check(2534, names: by_share.call(vs.global_max))
check(2540, names: by_share.call(vs.global_se))
p by_share.call(vs.local)
p by_share.call(vs.global_max)
p by_share.call(vs.global_se)
picture(vs.figure(num_var_plot: 30), "variable_selection", width: 1200, height: 900)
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
cross-validation, and here it chooses the local rule. The gem has it as `BartMachine.var_selection_by_permute_cv`, with R's results; it repeats the
selection in every fold, so this page does not run it.

# Priors and interactions

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

## Informed prior information on covariates

Prior information about the predictors can be given as weights, which the engine normalizes into probabilities: covariates believed to matter are then
proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$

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

bart_machine = BartMachine.bart_machine(x, y, sparse: false, seed: 1, num_chains: 4, num_threads: THREADS)
bart_machine_informed = BartMachine.bart_machine(x, y, cov_prior_vec: prior, sparse: false, seed: 1, num_chains: 4, num_threads: THREADS)
check(2680, rmse: rmse(bart_machine, xtest, ytest))
check(2689, rmse: rmse(bart_machine_informed, xtest, ytest))
p rmse(bart_machine, xtest, ytest)
p rmse(bart_machine_informed, xtest, ytest)
```

Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse: true` the weights are parameters with
the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then
their prior means:

```ruby
bart_machine_sparse = BartMachine.bart_machine(x, y, sparse: true, seed: 1, num_chains: 4, num_threads: THREADS)
check(2707, rmse: rmse(bart_machine_sparse, xtest, ytest))
p rmse(bart_machine_sparse, xtest, ytest)
```

The inclusion proportions of the sparse model show which predictors it uses:

```ruby
p bart_machine_sparse.get_var_props_over_chain.sort_by.with_index { |(_, share), j| [-share, j] }.first(7).to_h.transform_values { |v| v.round(3) }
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
bart_machine = BartMachine.bart_machine(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
interactions = BartMachine.interaction_investigator(x, y, num_replicates: 25, seed: 1, num_chains: 4, num_threads: THREADS)
picture(interactions.figure(num_var_plot: 10), "interactions", width: 1200, height: 600)
```

![Interactions](images/vignette_interactions.png)

The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂).
`BartMachine.interaction_investigator` is R's `interaction_investigator`; `interactions.mean` and `interactions.sd` have the numbers of the figure.
Which of these interactions are *significant* is not addressed here.

## Interaction constraints

`interaction_constraints:` restricts which predictors may interact: an Array of groups of columns (names, or numbers from 0). Below splits on
predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A
group of one predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction alone, and compare
with the default model on 1,000 test observations:

```ruby
test = read("friedman_interactions_test.csv")
ytest, xtest = test["y"], without(test, "y")
bart_machine_constrained = BartMachine.bart_machine(x, y, interaction_constraints: [%w[X1 X2], ["X3"], ["X4"], ["X5"]], seed: 1, num_chains: 4,
                                                 num_threads: THREADS)
check(2829, rmse: rmse(bart_machine, xtest, ytest))
check(2840, rmse: rmse(bart_machine_constrained, xtest, ytest))
p rmse(bart_machine, xtest, ytest)
p rmse(bart_machine_constrained, xtest, ytest)
```

The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `num_cuts:` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

```ruby
train = read("heavy_tailed_train.csv")
test = read("heavy_tailed_test.csv")
bart_machine_default = BartMachine.bart_machine(without(train, "y"), train["y"], seed: 2, num_chains: 4, num_threads: THREADS)
bart_machine_grid = BartMachine.bart_machine(without(train, "y"), train["y"], num_cuts: 100, seed: 2, num_chains: 4, num_threads: THREADS)
check(2866, rmse: rmse(bart_machine_default, without(test, "y"), test["y"]))
check(2882, rmse: rmse(bart_machine_grid, without(test, "y"), test["y"]))
p rmse(bart_machine_default, without(test, "y"), test["y"])
p rmse(bart_machine_grid, without(test, "y"), test["y"])
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

# Extensions of the model

This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

## A linear part and random intercepts

The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan: Y = Xₗᵢₙβ +
b<sub>g</sub> + f(x) + ε, with β ~ N(0, I) on standardized covariates, b<sub>g</sub> ~ N(0, τ²) and a half-Cauchy prior on τ. This prior is new in
version 2.4.0. The inverse gamma prior of τ² that version 2.3.0 had kept τ² too large: in simulations with 20 groups its 95% interval held the true
value in about 78% of the data sets, now in 92 to 97%. With many small groups that differ little τ² mixes slowly, so look at its effective sample size
(`bart_machine_convergence_diagnostics` reports it) before you use its interval.

Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in `linear_covariates:` and `random_intercepts:`
are then not predictors of the trees, which keeps β identified. Predictions, credible and prediction intervals include both parts; a group that is not
in the training data gets the intercept 0, and its prediction interval the extra variance τ². Here `x1` is linear and `g` has eight groups (300 rows
drawn by R with `set.seed(1)`; `get_linear_part` gives the draws of both parts):

```ruby
clinics = read("random_intercepts.csv")
one_chain = { num_chains: 1, num_threads: THREADS }
mixed = BartMachine.bart_machine_extended(without(clinics, "y"), clinics["y"], linear_covariates: ["x1"], random_intercepts: "g", seed: 1, **one_chain)
linear_part = mixed.get_linear_part
beta = [0.025, 0.5, 0.975].map { |p| quantile(linear_part["beta"].flatten, p) }
check(2919, beta: beta)
p beta.map { |v| v.round(6) }
```

```ruby
def correlation(a, b)
  da, db = [a, b].map { |v| v.map { |w| w - mean(v) } }
  da.zip(db).sum { |v, w| v * w } / Math.sqrt(da.sum { |v| v**2 } * db.sum { |v| v**2 })
end
true_intercepts = read("random_intercepts_groups.csv")["intercept"]
with_truth = correlation(true_intercepts, linear_part["random_intercepts"].transpose.map { |draws| mean(draws) })
check(2936, correlation: with_truth)
p with_truth.round(3)
```

The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
linear part is on the probit scale and the latent variables of the probit model carry it.

## Censored responses

For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
`censored:`; `y_upper:` instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

```ruby
times = read("censored.csv")
covariates = times.slice("x1", "x2")
aft = BartMachine.bart_machine_extended(covariates, times["y"], censored: times["censored"].map { |c| c == 1 }, seed: 2, **one_chain)
naive = BartMachine.bart_machine(covariates, times["y"], seed: 2, **one_chain)
grid = { "x1" => [0.1, 0.5, 0.9], "x2" => [0.5] * 3 }
at_grid = { "aft" => aft.predict(grid)["mean"], "naive" => naive.predict(grid) }
check(2959, table: at_grid.values)
p at_grid.transform_values { |row| row.map { |v| v.round(2) } }
```

`bart_machine_aft_survival` gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is
normal with the draw's mean f(x) and standard deviation σ, so S(t | x) is the mean over the draws of 1 - Φ((log t - f(x))/σ), the median survival time
of a draw is exp(f(x)), and the restricted mean survival time is the area under S (computed by the trapezoid rule on the given times). The
probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

```ruby
curves = aft.bart_machine_aft_survival(grid, [5, 10, 20, 40])
survival = curves["survival_mean"].transpose
check(2991, survival: survival)
survival.each { |row| p row.map { |v| v.round(3) } }
```

and the median survival times with their intervals:

```ruby
median = curves.values_at("median_estimate", "median_lower", "median_upper").transpose
check(3001, median: median)
median.each { |row| p row.map { |v| v.round(6) } }
```

The true median survival times are exp(1.2) = 3.3, exp(2) = 7.4 and exp(2.8) = 16.4.

For survival times, *Survival times* below models the hazard in discrete time instead.

## Heteroskedastic BART

With `heteroskedastic: true` the noise variance depends on x: s²(x) is the prior estimate of σ² times the product of the leaf values of a second
forest of `num_variance_trees:` trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the variance forest of stochtree.
The mean forest's leaf updates and Metropolis-Hastings ratios then weight each row by 1/s²(x), and the variance forest is updated in the same
iteration from the squared residuals, on the logarithmic scale. `variance_prior_sd:` sets how much the noise may vary a priori. Prediction intervals
use the s²(x) of each row, and `bart_machine_get_sd_posterior` gives the posterior of s(x). The mean of its draws at three new rows:

```ruby
noisy = read("heteroskedastic.csv")
het = BartMachine.bart_machine_extended(without(noisy, "y"), noisy["y"], heteroskedastic: true, seed: 4, **one_chain)
new_rows = { "x1" => [0.5] * 3, "x2" => [0.1, 0.5, 0.9] }
sd_hat = het.bart_machine_get_sd_posterior(new_rows).map { |draws| mean(draws) }
check(3031, sd: sd_hat)
p sd_hat.map { |v| v.round(2) }
```

and the prediction intervals there:

```ruby
intervals = het.predict(new_rows).values_at("prediction_lower", "prediction_upper").transpose
check(3044, pi: intervals)
intervals.each { |row| p row.map { |v| v.round(2) } }
```

The true standard deviations are 0.2, 0.6 and 1.0.

When the noise grows with a predictor, a model with one σ² is wrong in two ways. Its prediction intervals have one width everywhere, too wide where
the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the mean
is linear, 5x₁ + 3x₂, and the standard deviation is 0.05 + 2.5x₁², growing with x₁; x₃ is noise:

```ruby
growing, growing_test = read("growing_noise_train.csv"), read("growing_noise_test.csv")
x_growing, x_growing_test = growing.slice("x1", "x2", "x3"), growing_test.slice("x1", "x2", "x3")
plain = BartMachine.bart_machine(x_growing, growing["y"], seed: 6, **one_chain)
het = BartMachine.bart_machine_extended(x_growing, growing["y"], heteroskedastic: true, seed: 6, **one_chain)
```

The residual plot of the model with one σ² shows the problem at once: the residuals fan out as the fitted values grow, which they would not if the
noise had one variance.

```ruby
fan = plain.check_assumption_homoskedasticity(x_growing, tests: "white")
picture(fan.figure, "heteroskedastic_residuals", width: 800, height: 600)
```

![Residuals against fitted values of the model with one variance](images/vignette_heteroskedastic_residuals.png)

The spread of the residuals grows with the fitted values, the sign that `heteroskedastic: true` is needed. On new data, the heteroskedastic model
estimates the mean better, since it weights each row by 1/s²(x) (the error is that of the posterior mean against the true mean, which a simulation
knows):

```ruby
f_test = x_growing_test["x1"].zip(x_growing_test["x2"]).map { |x1, x2| (5 * x1) + (3 * x2) }
het_test = het.predict(x_growing_test)
errors_of_mean = { "plain" => plain.predict(x_growing_test), "heteroskedastic" => het_test["mean"] }
                 .transform_values { |y_hat| Math.sqrt(mean(f_test.zip(y_hat).map { |f, v| (f - v)**2 })) }
check(3106, errors: errors_of_mean.values)
p errors_of_mean.transform_values { |v| v.round(3) }
```

and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one σ² hold all of them where the
noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard deviations):

```ruby
noise = x_growing_test["x1"].map { |x1| 0.05 + (2.5 * x1**2) }
cuts = [quantile(noise, 1 / 3.0), quantile(noise, 2 / 3.0)]
thirds = noise.each_index.group_by { |i| cuts.count { |cut| noise[i] > cut } }.sort.map(&:last) # low, middle, high
coverage = lambda do |ends|
  thirds.map { |third| third.count { |i| growing_test["y"][i].between?(*ends[i]) } / third.size.to_f }
end
coverages = { "plain" => coverage.call(plain.calc_prediction_intervals(x_growing_test)),
              "heteroskedastic" => coverage.call(het_test.values_at("prediction_lower", "prediction_upper").transpose) }
check(3121, coverage: coverages.values)
p coverages.transform_values { |row| row.map { |v| v.round(3) } }
```

**The tests on these data.** The three tests of `check_assumption_homoskedasticity` are described, with their error rates, in *Constant variance*. On
the data of the example, all three reject constant variance, the BART test with the smallest p-value that 50 permutations allow:

```ruby
variance = plain.check_assumption_homoskedasticity(x_growing, seed: 6, num_threads: THREADS)
check(3144, table: table_rows(variance))
puts variance
```

and with the same predictors and constant noise none does:

```ruby
plain_flat = BartMachine.bart_machine(x_growing, growing["y_flat"], seed: 6, **one_chain)
variance_flat = plain_flat.check_assumption_homoskedasticity(x_growing, seed: 6, num_threads: THREADS)
check(3158, table: table_rows(variance_flat))
puts variance_flat
```

## Transforming the response

For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of log y. If the
effects and the noise are multiplicative, y = exp(f(x) + ε) with ε ~ N(0, σ²), the logarithm makes the noise constant and often the mean simpler,
which the variance forest cannot do. With `response_transform: "log"` the model is fitted to log y and predicts on the scale of y:

```ruby
log_fit = BartMachine.bart_machine_extended(x_growing, growing["y_mult"], response_transform: "log", seed: 8, **one_chain)
predicted = log_fit.predict(x_growing_test) # "mean", and the ends "prediction_lower" and "prediction_upper"
```

`predict` gives the conditional mean of y, which is exp(f(x) + σ² / 2), averaged over the posterior draws; the exponential of a prediction of log y
would only estimate the conditional median. `BartMachine.k_fold_cv` takes the same option, and its errors are on the scale of y too.

The table compares the three models on two simulations in which the spread of y grows with its mean. Where the effects are multiplicative, the model
of log y had the smallest error in all 20 data sets. Where the mean is additive on the scale of y, it had a larger error than the heteroskedastic
model in all 20.

| Data | Model | RMSE of the mean | Coverage of y | Width |
|---|---|---|---|---|
| multiplicative, `y = exp(0.7 * u(x) + e)` | one variance | 0.561 (0.020) | 89.2% | 2.81 |
| | heteroskedastic | 0.538 (0.010) | 89.4% | 2.59 |
| | model of log(y) | 0.308 (0.009) | 89.3% | 2.45 |
| additive, `y = g(x) + e` | one variance | 1.248 (0.023) | 89.6% | 12.89 |
| | heteroskedastic | 1.156 (0.016) | 89.3% | 12.54 |
| | model of log(y) | 1.582 (0.025) | 90.2% | 13.84 |

The RMSE is that of the estimated mean of y against the true one (standard error in parentheses); the coverage and the mean width are those of the 90%
prediction intervals, on the scale of y. The noise `e` has the standard deviation 0.5 in the first simulation and 0.25g(x) in the second; g is the
Friedman function of 10 uniform predictors and u = (g - 14.4) / 4.9. These are means over 20 data sets with 1,000 rows and 1,000 test rows, default
settings and one chain, run in R on the same engine.

The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one σ² in all 40 data sets.
Therefore try `heteroskedastic: true` first, since it keeps the scale of y; for a positive, right-skewed response fit the model of log y too, and keep
the one that predicts better out of sample, with both errors on the scale of y. For a response with zeros, *Responses with many zeros* has a model of
its own. With a model of log y, variable importance, interactions and covariate tests are about log y.

## Quantiles, errors of any shape and counts

The models so far describe the mean of a continuous response with normal noise. Three options, in Ruby since version 2.4.0, replace this part of the
model and keep the trees.

### Quantiles

With `quantile: p` the trees model the p quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric Laplace
distribution whose p quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals (Kozumi and
Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with `x1`: y = 4x₁ + (0.5 + x₁)E with E
exponential (500 rows drawn by R with `set.seed(11)`). The 0.05 and the 0.95 quantile at three new rows, each beside the true one:

```ruby
skewed, fresh = read("skewed_train.csv"), read("skewed_test.csv")
x_skew, x_fresh = skewed.slice("x1", "x2"), fresh.slice("x1", "x2")
q05, q95 = [0.05, 0.95].map { |p| BartMachine.bart_machine_extended(x_skew, skewed["y_skew"], quantile: p, seed: 11, **one_chain) }
three_rows = { "x1" => [0.1, 0.5, 0.9], "x2" => [0.5] * 3 }
truth = ->(p) { three_rows["x1"].map { |x1| (4 * x1) + ((0.5 + x1) * -Math.log(1 - p)) } }
quantiles = { "q05" => q05.predict(three_rows)["mean"], "true_q05" => truth.call(0.05), "q95" => q95.predict(three_rows)["mean"], "true_q95" => truth.call(0.95) }
check(3236, table: quantiles.values.transpose)
show_columns(quantiles.transform_values { |column| column.map { |v| v.round(2) } })
```

The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
and above the upper one:

```ruby
below = fresh["y_skew"].zip(q05.predict(x_fresh)["mean"]).count { |v, q| v < q } / 5000.0
above = fresh["y_skew"].zip(q95.predict(x_fresh)["mean"]).count { |v, q| v > q } / 5000.0
check(3260, beyond: [below, above])
p [below.round(3), above.round(3)]
```

About 7.5% of the responses are beyond each end instead of 5%, so the interval contains 85% of them, not 90%. With 500 rows, two quantiles this far
out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond it, here the upper one, is
uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a device and not a model of
the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the repository) the 95% intervals of
the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so their predictions can cross.
`BartMachine.k_fold_cv` reports the check loss, by which settings can be compared; the default of k is 5 for these models.

### Errors of any shape

If the shape of the noise is unknown but the same for all rows, `nonparametric_errors: true` estimates it along with the trees, as a Dirichlet-process
mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. `get_error_density` gives the estimated
density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its estimate and a 95%
credible interval:

```ruby
any_shape = BartMachine.bart_machine_extended(x_skew, skewed["y_exp"], nonparametric_errors: true, seed: 12, **one_chain)
errors_at = [-1.5, -0.75, 0.0, 1.0, 3.0]
density = any_shape.get_error_density(grid: errors_at)
shape = { "error" => errors_at, "truth" => errors_at.map { |e| e >= -1 ? Math.exp(-(e + 1)) : 0.0 }, "estimate" => density["density"],
          "ci_lower" => density["intervals"].map(&:first), "ci_upper" => density["intervals"].map(&:last) }
check(3286, table: shape.values.transpose)
show_columns(shape.transform_values { |column| column.map { |v| v.round(3) } })
```

We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
intervals:

```ruby
normal = BartMachine.bart_machine(x_skew, skewed["y_exp"], seed: 12, **one_chain)
misses = lambda do |ends|
  pairs = fresh["y_exp"].zip(ends)
  [pairs.count { |v, (lower, _)| v < lower } / 5000.0, pairs.count { |v, (_, upper)| v > upper } / 5000.0]
end
table = { "any_shape" => misses.call(any_shape.predict(x_fresh).values_at("prediction_lower", "prediction_upper").transpose),
          "normal" => misses.call(normal.calc_prediction_intervals(x_fresh)) }
check(3304, misses: table.values)
p table.transform_values { |row| row.map { |v| v.round(3) } }
```

The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at -1. The 95% prediction intervals of both models
contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use `quantile: p` or
`heteroskedastic: true` instead: the options cannot be combined.

### Counts

`BartMachine.bart_machine_count` fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson,
or with `family: "negative_binomial"` vary more, with variance μ + μ² / κ for the mean μ and a κ drawn with the trees. If the counts were made over
different times or populations, give these as `exposure:`. Here 500 counts of visits over 1 to 5 hours have the rate exp(1 + x₁) per hour and κ = 2;
the predictions are for 1, 1 and 4 hours:

```ruby
visits = read("visits.csv")
visit_model = BartMachine.bart_machine_count(visits.slice("x1", "x2"), visits["visits"], family: "negative_binomial", exposure: visits["hours"], seed: 13, **one_chain)
expected = visit_model.predict(three_rows, exposure: [1, 1, 4])
counts = { "truth" => three_rows["x1"].zip([1, 1, 4]).map { |x1, hours| hours * Math.exp(1 + x1) }, "y_hat" => expected["mean"], "ci_lower" => expected["lower"],
           "ci_upper" => expected["upper"], **expected.slice("pi_lower", "pi_upper", "prob_zero") }
check(3333, table: counts.values.transpose)
show_columns(counts.transform_values { |column| column.map { |v| v.round(2) } })
```

```ruby
kappa = [0.025, 0.5, 0.975].map { |p| quantile(visit_model.summary_values["dispersion"], p) }
check(3349, kappa: kappa)
p kappa.map { |v| v.round(2) }
```

`y_hat` is the expected count at the given exposure, with its credible interval; `pi_lower` and `pi_upper` are the ends of the prediction interval of
a new count, and `prob_zero` is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of κ. *Calibration* above
shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too (`logit`, in *More than
two classes*).

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `BartMachine.bart_machine_arr` builds all 10 from the data and the
options, the first being the model of `BartMachine.bart_machine`, and `BartMachine.predict_bart_machine_arr` averages the predictions as R does:

```ruby
train = read("friedman_interactions_train.csv")
y, x = train["y"], without(train, "y")
test = read("friedman_interactions_test.csv")
ytest, xtest = test["y"], without(test, "y")
bart_machine_arr = BartMachine.bart_machine_arr(x, y, 10, seed: 1, num_chains: 4, num_threads: THREADS) # R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = BartMachine.predict_bart_machine_arr(bart_machine_arr, xtest, num_threads: THREADS)
rmse_arr = Math.sqrt(mean(y_hat_arr.zip(ytest).map { |a, b| (a - b)**2 }))
check(3376, rmse: rmse_arr)
p rmse_arr
```

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

# Saving and reproducing

This section saves a model and reads it back, also in another language, and gets the same results again.

## Model persistence across sessions and languages

A model is written to a file (`bart_machine_save`), or turned into bytes (`to_bytes`), in the engine's own format, which the packages for every
language read alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, Python or Julia. The training data are not
in the file, nor the names of the two classes of a classification model (give them to `bart_machine_load` as `classes:`).

`Marshal` works as well, and keeps the labels of the classes.

```ruby
bart_machine = BartMachine.bart_machine(x, y, seed: 1, num_chains: 4, num_threads: THREADS) # R's bartMachine(X, y, seed = 1), on the Friedman data above
path = File.join(Dir.mktmpdir, "bart_demo.bart")
bart_machine.bart_machine_save(path)                # R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = BartMachine.bart_machine_load(path)        # R's bart_machine_load("bart_demo.bart"), in this or any other language
first4 = loaded.predict(rows(x, 0...4), num_threads: THREADS)
size = File.size(path) / 1e6
same = first4 == bart_machine.predict(rows(x, 0...4), num_threads: THREADS)
check(3414, y_hat: first4)
check(3491, size: size, same: same ? 1 : 0)
p first4.map { |v| v.round(6) }
p [size, same]
```

For the same data, options and seed every language writes the same bytes: the file is that of R, byte for byte, and its size is R's.

The functions that need the training data, such as `BartMachine.k_fold_cv` and `BartMachine.cov_importance_test`, take it as an argument, so they work
with a model that was loaded, given the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does not
have is the record of its sampler (the burn-in and the acceptance of the proposals), which `BartMachine::Plots.plot_convergence_diagnostics` needs.

## Reproducibility

The `seed:` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `num_chains:` a seeded model is the same for any number of threads, and on every platform:

```ruby
bm4 = BartMachine.bart_machine(x, y, num_chains: 4, seed: 1, num_threads: 4)
bm1 = BartMachine.bart_machine(x, y, num_chains: 4, seed: 1, num_threads: 1)
check(3575, same: bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1))
p bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1)
```

The seed also decides every random step of the functions that use it: the folds of `BartMachine.k_fold_cv`, the permutations of
`BartMachine.cov_importance_test` and `BartMachine.var_selection_by_permute`, and the models of `BartMachine.investigate_var_importance` and
`BartMachine.interaction_investigator`. Calling one of them twice gives the same result; to see how much a result varies, use another seed. Without a
seed, models differ from run to run.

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
  cv = BartMachine.k_fold_cv(x, y, points, k_folds: 5, seed: seed, num_chains: 4, num_threads: THREADS, **options)
  target = y.map { |v| v == options[:positive_class] ? 1.0 : 0.0 }
  brier = points.each_index.map { |j| BartMachine.classification_errors(target, cv.predictions.map { |row| row[j] })["brier_score"] }
  best = brier.each_index.min_by { |j| [brier[j], j] }
  cv_stats = points.each_with_index.map { |point, j| point.merge(oos_error: brier[j]) }.sort_by.with_index { |s, j| [s[:oos_error], j] }
  [BartMachine.bart_machine(x, y, seed: seed, num_threads: 4, **points[best], **options), points[best], cv_stats]
end
```

```ruby
bart_machine_cv, best, cv_stats = cv_model_classification(x, y, positive_class: "No")
check(3627, k: best[:k], num_trees: best[:num_trees])
p best
```

R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. `confusion_matrix` and `show_table` make the same table of other predictions (the out-of-fold ones below):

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
summary(bart_machine_cv, 3638) # R's print(bart_machine_cv): its confusion matrix in the training data
```

The out-of-fold Brier score of each grid point, from the lowest:

```ruby
check(3667, table: cv_stats.map { |s| [s[:k], s[:num_trees], s[:oos_error]] })
cv_stats.each { |s| puts format("k %3.1f  num_trees %3d  oos_error %.4f", s[:k], s[:num_trees], s[:oos_error]) }
```

With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

A response of the numbers 0 and 1 is a regression unless `classification: true` is given; Strings, Symbols and booleans with two values are classes.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels. The threshold (R's `prob_rule_class`) is the argument `prob_rule_class:` of `predict_class`:

```ruby
bart_machine_07 = BartMachine.bart_machine(x, y, positive_class: "No", seed: 1, num_threads: 4)
summary(bart_machine_07, 3707, prob_rule_class: 0.7)
```

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```ruby
cv = BartMachine.k_fold_cv(x, y, k_folds: 10, seed: 1, num_chains: 4, positive_class: "No", num_threads: THREADS)
p_no = cv.predictions.map(&:first)
oos = BartMachine.classification_errors(y.map { |v| v == "No" }, p_no) # the counts, Brier score and log loss, by the engine as R's
table = confusion_matrix(oos["counts"])
show_table(table)
brier, log_loss = oos.values_at("brier_score", "log_loss")
check(3739, table: table.map { |row| row.map { |v| v.round(3) } })
check(3749, brier_score: brier, log_loss: log_loss)
p({ brier_score: brier.round(7), log_loss: log_loss.round(7) })
```

Probabilities of "No" and class labels:

```ruby
first2 = rows(x, 0...2)
prob = bart_machine_cv.predict(first2, num_threads: THREADS)
labels = bart_machine_cv.predict_class(first2, num_threads: THREADS)
check(3770, prob: prob)
check(3776, labels: labels)
p prob.map { |v| v.round(3) }
p labels
```

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```ruby
age_test = BartMachine.cov_importance_test(x, y, "age", positive_class: "No", **best, seed: 1, num_chains: 4, num_threads: THREADS)
check(3799, pval: age_test.p_value)
p age_test.p_value.round(3)
picture(age_test.figure(title: "age"), "permutation_test_age", width: 700, height: 500)
```

![The test of age](images/vignette_permutation_test_age.png)

R compares the errors after rounding them to three decimals, the gem without rounding; they agree here.

Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in `age`, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:

```ruby
values = BartMachine::Plots::PD_QUANTILES.map { |p| quantile(x["glu"], p) }.uniq
picture(bart_machine_cv.pd_plot(x, "glu", values, num_threads: THREADS).figure, "pd_glu", width: 700, height: 500)
```

![Partial dependence on glu](images/vignette_pd_glu.png)

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```ruby
ci = bart_machine_cv.calc_credible_intervals(first2, num_threads: THREADS)
check(3847, ci: ci)
p ci.map { |row| row.map { |v| v.round(3) } }
```

`bart_machine_get_posterior` returns the draws of the probabilities.

Whether the probabilities mean what they say is checked by `check_calibration` (see *Calibration* above). For classification it compares the predicted
probability of the target level with its observed share:

```ruby
calibration = bart_machine_cv.check_calibration(x, seed: 1, num_threads: THREADS)
check(3866, table: table_rows(calibration))
puts calibration
picture(calibration.figure, "calibration_pima", width: 800, height: 600)
```

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

![Calibration of the classification model](images/vignette_calibration_pima.png)

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

## More than two classes

A response with K > 2 classes gives a multiclass model, chosen by `multiclass_method:`. `sequential` fits K-1 probit models: in the order of
`class_order:` (by default that of the classes), model k is fit to the records of classes k, …, K and gives qₖ(x) = P(Y = k | Y ≥ k, x), so that P(Y =
k | x) = qₖ(x) ∏<sub>j<k</sub> (1 - qⱼ(x)). The models have independent posteriors, so every combination of their draws is a posterior draw of the
class probabilities. `probit_independent` (the default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities Wₖ
~ N(Gₖ(x), 1), one sum of trees per class and no reference class, and `probit` the multinomial probit with K-1 correlated utilities relative to
`reference_class:` and their covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of
McCulloch, Polson and Rossi (2000), which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so
the Gibbs sampler draws from the exact posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and
credible intervals two ends per row and class.

The example is the `iris` data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
virginica at three test rows:

```ruby
iris_train, iris_test = read("iris_train.csv"), read("iris_test.csv")
x_iris, x_iris_test = without(iris_train, "Species"), without(iris_test, "Species")
one_chain = { num_chains: 1, num_threads: THREADS }
mc = BartMachine.bart_machine(x_iris, iris_train["Species"], multiclass_method: "sequential", seed: 1, **one_chain)
probabilities = mc.predict(rows(x_iris_test, [0, 19, 39]))
check(3915, probabilities: probabilities)
p mc.classes
probabilities.each { |row| p row.map { |v| v.round(3) } }
```

and the share of misclassified test rows, the multiclass Brier score and the log loss:

```ruby
test_errors = lambda do |model|
  model.bart_predict_for_test_data(x_iris_test, iris_test["Species"]).slice("misclassified", "brier", "log_loss").transform_values { |v| Array(v).first }
end
errors_mc = test_errors.call(mc)
check(3929, errors: errors_mc.values)
p errors_mc.transform_values { |v| v.round(3) }
```

With `probit_independent` the same split gives misclassification 0.040, Brier score 0.068 and log loss 0.166, and with `probit` 0.040, 0.058 and
0.131. The calibration study compares the methods in five simulations and on seven real data sets with 3 to 26 classes. In the simulations they are
practically equally accurate. On most of the real data one of the two probit methods is the best of the three; `sequential` is on `iris` and
`wine_red`, by little. The fit of `sequential` also depends on the order of the classes: in the study, reversing the order changed the probabilities
on average about as much as moving the reference class of `probit` did, by 0.05 at most. `sequential` is the fastest and `probit_independent` the
slowest, as it has to integrate for the class probabilities; the difference matters most with many classes. The default is nevertheless
`probit_independent`, which treats all classes alike; `sequential` suits classes with a natural order (such as ordered categories) and large problems
where time matters, and `probit` a few classes whose alternatives may be correlated.

A fourth method, `logit`, is multinomial logistic regression with log-linear trees (Murray 2021): P(Y = k | x) = fₖ(x) / ∑ₗ fₗ(x), with a sum of trees
for the logarithm of each fₖ. It treats all classes alike and needs no integration. On the same split:

```ruby
logit = BartMachine.bart_machine(x_iris, iris_train["Species"], multiclass_method: "logit", seed: 1, **one_chain)
errors_logit = test_errors.call(logit)
check(3964, errors: errors_logit.values)
p errors_logit.transform_values { |v| v.round(3) }
```

In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
class probabilities matter most, and compare it with the default on your own data.

The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
tries a grid of numbers of trees, k and α by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate test
compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report R̂ and the effective sample size of
the number of leaves of every forest and of every class probability at the rows they check.

The grid, with k, the number of trees, the Brier score and the log loss, the best setting first:

```ruby
cv = BartMachine.bart_machine_cv(x_iris, iris_train["Species"], num_trees_cvs: [20, 50], k_cvs: [1, 2], k_folds: 3, seed: 1, **one_chain)
settings = cv.cv_stats.slice("k", "num_trees", "brier_score", "log_loss")
check(3995, cv_stats: settings.values.transpose)
show_columns(settings.transform_values { |column| column.map { |v| v.to_f.round(3) } })
```

The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

```ruby
mc = BartMachine.bart_machine(x_iris, iris_train["Species"], seed: 1, **one_chain)
lengths = [0.1, 0.5, 0.9].map { |p| quantile(x_iris["Petal.Length"], p) }
average = mc.pd_plot(x_iris, "Petal.Length", lengths).averages.map { |draws| draws.transpose.map { |v| mean(v) } }
check(4008, pd: average)
average.each { |row| p row.map { |v| v.round(3) } }
```

And the p-value of the test of the petal width:

```ruby
width_test = BartMachine.cov_importance_test(x_iris, iris_train["Species"], "Petal.Width", num_permutations: 20, seed: 1, **one_chain)
check(4021, p_value: width_test.p_value)
p width_test.p_value.round(8)
```

All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

## Ordinal responses

An ordered response with three or more levels gives a cumulative probit model: level k is observed when cₖ₋₁ < f(x) + ε ≤ cₖ, ε ~ N(0, 1), with c₁ = 0
(the trees carry the location). The latent variables are drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the
logarithms of their gaps with the latent variables integrated out (Cowles 1996). The probit link is the default. `ordinal_link: "cloglog"` gives
instead the cumulative complementary log-log model, P(y ≤ k) = 1 - exp(-exp(cₖ - f(x))), as in Alam and Linero (2025): the sampler draws for each row
a latent exponential time with rate λ(x) = e<sup>-f(x)</sup> between e<sup>cₖ₋₁</sup> and e<sup>cₖ</sup>, and the trees' leaves are the logarithms of
gamma-distributed factors of λ, so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated
with one link, the 95% intervals of the class probabilities of the model with the other link cover too little, most of all in the outermost levels,
and the more so the more data there are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the
link; the error of the probabilities differs more, and increasingly with n.

`BartMachine.bart_machine_ordinal` fits these models. Here a grade from poor to excellent rises with `x1` (500 rows drawn by R with `set.seed(3)`).
The probabilities of the four levels at a low and a high `x1`:

```ruby
grades = read("ordinal.csv")
ordinal = BartMachine.bart_machine_ordinal(without(grades, "y"), grades["y"], %w[poor fair good excellent], seed: 3, **one_chain)
probabilities = ordinal.predict({ "x1" => [0.1, 0.9], "x2" => [0.5, 0.5] })["class_probs"]
check(4060, probabilities: probabilities)
probabilities.each { |row| p row.map { |v| v.round(3) } }
```

The posterior means of the cutpoints, which `get_cutpoints` gives:

```ruby
cutpoints = ordinal.get_cutpoints.transpose.map { |draws| mean(draws) }
check(4075, cutpoints: cutpoints)
p cutpoints.map { |v| v.round(2) }
```


# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. In Ruby they are `BartMachine.bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`,
`bart_machine_recurrent` and `bart_machine_hurdle`. Each takes the covariates as a Hash of columns, its responses and the options of
`BartMachine.bart_machine` that set the prior and the chains (`num_trees:`, `num_samples:`, `seed:`, ...), with the same defaults (but the sparse
prior, which is off for causal effects); their results are Hashes of Arrays under R's names (a matrix is an Array of rows).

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
causal = BartMachine.bart_machine_causal(causal_data.slice("x1", "x2"), causal_data["z"], causal_data["y"], seed: 1, num_chains: 4,
                                num_threads: THREADS)
s = causal.summary_values
puts "n = #{s["num_units"][0].to_i} (#{s["num_treated"][0].to_i} treated), propensity score as covariate: estimated"
puts "overlap rule \"sd\" flags #{s["num_flagged"][0].to_i} units"
e = causal.estimates
estimates = e["estimand"].each_index.map { |i| %w[estimate sd lower upper n].map { |k| e[k][i] } }
check(4120, estimates: estimates.flatten, treated: s["num_treated"], flagged: s["num_flagged"])
puts format("%-8s %8s %8s %8s %8s %4s", "estimand", "estimate", "sd", "lower", "upper", "n")
e["estimand"].each_with_index { |name, i| puts format("%-8s %8.3f %8.4f %8.3f %8.3f %4d", name, *estimates[i]) }
```

The effect of the treatment is 1 + x₂, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here the same
table:

```ruby
check(4153, tidy: estimates.flatten)
puts format("%-4s %10s %10s %10s %10s %4s", "term", "estimate", "std.error", "conf.low", "conf.high", "n")
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
```

`causal.predict` gives the individual effects at new rows, and `causal.fit_results` those at the training rows (`cate_mean`, `cate_lower`, ...).

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (`overlap_rule: "sd"` or `"chisq"`), and are left out of
the averages with `exclude_flagged: true`.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here (`sparse: false`), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior
can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their
stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so
set `sparse: true` if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated
absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

| Average effect | Sparse prior | Bias | RMSE | Coverage | Found |
|---|---|---|---|---|---|
| 0 | off (default) | 0.025 (0.005) | 0.176 | 96.4% | 3.6% |
| | on | 0.016 (0.003) | 0.112 | 99.2% | 0.8% |
| 0.5 | off (default) | -0.010 (0.005) | 0.185 | 95.1% | 72.7% |
| | on | -0.060 (0.006) | 0.211 | 92.4% | 51.6% |
| 1.5 | off (default) | -0.019 (0.006) | 0.190 | 95.3% | 100.0% |
| | on | -0.014 (0.005) | 0.177 | 95.9% | 99.8% |

Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. `check_causal_assumptions` looks at the first two, and says for the third,
which no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average
effect (ATE), and the observed covariates as benchmarks:

```ruby
assumptions = causal.check_causal_assumptions(causal_data.slice("x1", "x2"), seed: 1, num_threads: THREADS)
balance, benchmarks = assumptions.balance, assumptions.benchmarks
ate = assumptions.sensitivity.slice("estimate", "lower", "strength_estimate", "strength_interval").transform_values { |v| v.first(1) }   # its first row
check(4199, balance: balance.values_at("difference", "weighted_difference").transpose)
check(4208, sensitivity: ate.values)
check(4216, benchmarks: benchmarks.values_at("difference", "effect", "bias").transpose)
show_columns(balance.slice("covariate", "difference", "weighted_difference"))
puts
show_columns(ate)
puts
show_columns(benchmarks.slice("covariate", "difference", "effect", "bias"))
picture(assumptions.figures["sensitivity"], "causal_sensitivity", width: 800, height: 600)
```

The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of x₁ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07,
below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its
response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and*
change the response by 0.75 standard deviations for each of its own. The observed x₁ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

![Sensitivity of the average effect to an unmeasured confounder](images/vignette_causal_sensitivity.png)

In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.

## Bayesian causal forests

`BartMachine.bart_machine_bcf` fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020), Y = μ(x, π̂) + b(x)Z + ε for a binary treatment Z,
in one Gibbs sampler with two forests. The forest of the effect b(x) has 50 shallow trees (α = 0.25, β = 3), and its leaf updates weight each row by
Z², so only treated rows inform it. The propensity score π̂, estimated by a probit bartMachine unless it is given, is a predictor of μ. In R the
function for causal effects offers it too, as `method = "bcf"`; here it is this function that gives the same results.

On the data of *Causal effects*, f(x, 0) = μ(x) and f(x, 1) = μ(x) + b(x), whose second forest shrinks the effect toward homogeneity. The averages and
the overlap flags are as there:

```ruby
causal_data = read("causal.csv")
bcf = BartMachine.bart_machine_bcf(causal_data.slice("x1", "x2"), causal_data["z"], causal_data["y"], seed: 1, num_chains: 4, num_threads: THREADS)
check(4252, estimates: bcf.estimates.values_at("estimate", "sd", "lower", "upper", "n").transpose, treated: bcf.summary_values["num_treated"],
            flagged: bcf.summary_values["num_flagged"])
puts bcf
```

The second example has the true propensity scores (500 rows drawn by R with `set.seed(5)`). The 0.025, 0.5 and 0.975 quantiles of the draws of the
average effect:

```ruby
effects_data = read("bcf.csv")
forest = BartMachine.bart_machine_bcf(effects_data.slice("x1", "x2"), effects_data["z"], effects_data["y"], propensity: effects_data["propensity"], seed: 5,
                                      num_chains: 1, num_threads: THREADS)
ate = [0.025, 0.5, 0.975].map { |p| quantile(forest.summary_values["ate_draws"], p) }
check(4284, ate: ate)
p ate.map { |v| v.round(2) }
```

`bcf_effects` gives the effects at new rows:

```ruby
effects = forest.bcf_effects({ "x1" => [0.5, 0.5], "x2" => [0.1, 0.9] }, propensity: [0.5, 0.5])["cate_mean"]
check(4299, effects: effects)
p effects.map { |v| v.round(2) }
```

The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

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
surv = BartMachine.bart_machine_survival(x, lung["time"], lung["status"].map { |v| v == 2 ? 1 : 0 }, num_time_points: 20, seed: 1, num_threads: 4)
new = { "age" => [62, 62], "sex" => [1, 2], "ph.ecog" => [1, 1] }
curves = surv.predict(new, rmst_horizon: 365, num_threads: THREADS)
times = curves["times"].first(6)
survival = [0, 1].map { |row| curves["survival_mean"].first(6).map { |time_row| time_row[row] } }
check(4325, times: times, survival: survival.flatten)
puts times.map { |t| format("%7g", t) }.join
survival.each { |row| puts row.map { |v| format("%7.3f", v) }.join }
```

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

```ruby
median = [0, 1].map { |i| %w[median_estimate median_lower median_upper].map { |k| curves[k][i] } }
check(4340, median: median.flatten)
median.each { |row| p row }
```

The restricted mean survival time up to 365 days, the expected days alive in the first year:

```ruby
rmst = [0, 1].map { |i| %w[rmst_mean rmst_sd rmst_lower rmst_upper].map { |k| curves[k][i] } }
check(4348, rmst: rmst.flatten)
rmst.each { |row| p row.map { |v| v.round(1) } }
```

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last row):

```ruby
hr = surv.bart_machine_hazard_ratio(x.merge("sex" => [2] * x["sex"].size), x.merge("sex" => [1] * x["sex"].size), num_threads: THREADS)
average = %w[mean median lower upper].map { |k| hr[k].last }
check(4367, average: average)
p average
```

Women die at about two thirds of the rate of men.

**Checking the predictions.** `check_survival_predictions` predicts every patient out of fold and compares with what happened:

```ruby
followed = surv.check_survival_predictions(x, seed: 1, plot: false, num_threads: THREADS)
measures = followed.summary
check(4380, concordance: measures.values_at("estimate", "lower", "upper").map(&:first), brier: measures["estimate"].drop(1),
            risk_groups: followed.risk_groups.values_at("n", "observed", "expected", "statistic", "p_value").transpose)
puts followed
```

The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
may separate the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle, neither significant at 5%. A
plot shows the predicted curves of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but
not competing risks or recurrent events.

## Competing risks and recurrent events

Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
again.

### Competing risks

The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause c gives the probability of an event of cause c at each time for the
subjects at risk who had none of the events of causes 1, …, c - 1 there (as R's `bart_machine_competing_risks`); the cumulative incidence of each
cause follows. 400 subjects with two causes whose hazards grow with x₁ and x₂ (drawn by R with `set.seed(2)`):

```ruby
risks_data = read("competing_risks.csv")
risks = BartMachine.bart_machine_competing_risks(risks_data.slice("x1", "x2"), risks_data["time"], risks_data["cause"].map(&:to_i), num_time_points: 15,
                                        seed: 1, num_chains: 4, num_threads: THREADS)
pred = risks.predict({ "x1" => [0.9, 0.1], "x2" => [0.1, 0.9] }, num_threads: THREADS)
at = [4, 9, 14]
incidence = (0...2).map { |c| (0...2).map { |row| at.map { |j| pred["incidence_mean"][j][(2 * c) + row] } } }
check(4419, times: at.map { |j| pred["times"][j] }, event_1: incidence[0].flatten, event_2: incidence[1].flatten)
incidence.each_with_index do |table, c|
  puts "event_#{c + 1}", at.map { |j| format("%11.7g", pred["times"][j]) }.join
  table.each { |row| puts row.map { |v| format("%11.3f", v) }.join }
end
```

### Recurrent events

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
recurrent = BartMachine.bart_machine_recurrent(subjects.slice("x"), event_times, subjects["end_time"], seed: 1, num_chains: 4, num_threads: THREADS)
expected = recurrent.predict(subjects.slice("x"), event_times, subjects["end_time"], num_threads: THREADS)
table = (0...3).map do |i|
  [subjects["x"][i], subjects["end_time"][i], event_times[i].size, *%w[expected_mean expected_sd expected_lower expected_upper].map { |k| expected[k][i] }]
end
check(4456, table: table.flatten)
table.each { |row| p row.map { |v| v.round(3) } }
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
hurdle = BartMachine.bart_machine_hurdle(hurdle_data.slice("x1", "x2"), hurdle_data["y"], seed: 1, num_chains: 4, num_threads: THREADS)
h = hurdle.predict({ "x1" => [0.1, 0.9], "x2" => [0.5, 0.5] }, num_threads: THREADS)
names = %w[mean lower upper pi_lower pi_upper prob_zero positive_mean]
summary = [0, 1].map { |i| names.map { |k| h[k][i] } }
check(4490, summary: summary.flatten)
puts %w[y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean].join(" ")
summary.each { |row| puts row.map { |v| format("%.3f", v) }.join(" ") }
puts "y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both " \
     "rows, which have a zero with probability #{format("%.3f", h["prob_zero"][0])} and #{format("%.3f", h["prob_zero"][1])}."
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
causal = BartMachine.bart_machine_causal(options_data.slice("x1", "x2"), options_data["z"], options_data["y"], seed: 1, num_chains: 4, num_threads: THREADS,
                                use_missing_data: true, interaction_constraints: [%w[x1 x2 propensity_score], %w[treatment]])
e = causal.estimates
estimates = e["estimand"].each_index.map { |i| %w[estimate sd lower upper n].map { |k| e[k][i] } }
check(4533, estimates: estimates.flatten)
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
cate = causal.fit_results["cate_mean"]
check(4551, range: cate.minmax)
p cate.minmax
```

The individual effects are all the same (the last line, their smallest and largest).

# Calibration and other packages

R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's `calibration-report.md`.

# Interoperability

## Other languages

R's vignette moves the model of *Model persistence across sessions and languages* between languages: R saves it and writes the first four rows of its
data to `x_new.csv` with `write.csv`, which writes 15 significant digits, and every language predicts from that file the same four numbers, which
differ a little from those of the saved model above because the rows were rounded. Here the rows are written as `write.csv` writes them, and read
back:
```ruby
friedman = without(read("friedman_interactions_train.csv"), "y")
csv = File.join(Dir.mktmpdir, "x_new.csv")
# R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
CSV.open(csv, "w") do |out|
  out << friedman.keys
  4.times { |i| out << friedman.values.map { |column| format("%.15g", column[i]) } }
end
model = BartMachine.bart_machine_load(path) # the file of bart_machine_save, from R or any other language
x_new = CSV.read(csv, headers: true).then { |t| t.headers.to_h { |name| [name, t[name].map { |v| Float(v) }] } }
y_new = model.predict(x_new, num_threads: THREADS)
check(5307, y_hat: y_new)
p y_new.map { |v| v.round(6) }
```

# Discussion

The gem brings the engine of the R package to Ruby, with the same models, the same numbers and the same files. What R adds on top of the engine is
mostly a few lines of Ruby, as this page shows. Every function of R's package has a counterpart in the gem, under R's name in the style of Ruby;
`bindings/LANGUAGES.md` in the repository lists them, and the few things that only R has, such as drawing every tree to a file and the plots of
`check_assumption_independence`.

## Future work

R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and `ROADMAP.md` in the repository has
the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here. R's
package and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for
many classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately (`gpu/README.md` in the
repository); it is off by default, and models are always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version
2.5.0.

# Sampling to Modify Tree Structure

See [vignette_theory.md](vignette_theory.md), section "Sampling to Modify Tree Structure": the grow, prune and change proposals and their
Metropolis-Hastings ratios.

<!-- helper -->
```ruby
File.write(ENV["BARTMACHINE_VIGNETTE_NUMBERS"], JSON.generate(NUMBERS)) if ENV["BARTMACHINE_VIGNETTE_NUMBERS"]
```
