<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->
<!-- smcl: {smcl} -->
<!-- smcl version -->
<!-- smcl: {* Made by stata/tests/vignette_run.py from stata/tests/vignette.src.md (through vignette_help.smcl) and the outputs of bartmachine_vignette.do: do not edit.}{...} -->
<!-- smcl: {vieweralsosee "bartmachine" "help bartmachine"}{...} -->
<!-- smcl: {viewerjumpto "Fitting and checking a regression model" "bartmachine_vignette##regression"}{...} -->
<!-- smcl: {viewerjumpto "Features for classification" "bartmachine_vignette##classification"}{...} -->
<span class="err">BETA: this package and this vignette run in StataNow 19.5 MP on Linux and Windows, where the vignette's numbers equal R's;</span> <span
class="err">not yet tried in Stata 14 to 18 or on macOS.</span> The outputs below are those of the commands of `bartmachine_vignette.do` through the
plugin that the ado files call, run with a stand-in for Stata by `stata/tests/vignette_run.py`. The outputs of Stata's own commands (import, generate,
summarize, list, count, matrix list) were computed by that script in Python and are shown in a plain form, not in Stata's layout. Please report what
fails, and what works, at <https://github.com/kapelner/bartMachine/issues>.

# Title

<!-- smcl: {p2colset 5 29 31 2}{...} -->
<!-- smcl: {p2col:{cmd:bartmachine_vignette} {hline 2}}The vignette of bartMachine in Stata: BART for data analysis, with the examples of R's article{p_end} -->
<!-- smcl: {p2colreset}{...} -->

This is the counterpart in Stata of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression Trees*
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought up to
date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the commands and outputs of the Stata
package `bartmachine`.

Every block of commands below is in the do-file `bartmachine_vignette.do` (`net get bartmachine` copies it), in the order of this page. The output
under a block is what it printed when `stata/tests/vignette_run.py` ran it, and that script compares every number in it with the same number printed
by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the engine is the same, so the numbers are the
same.

Where the package has no counterpart of an R function, this page says so; where a few Stata commands make one, they are shown. Left out, as they
concern R alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, and the interoperability
with other R packages and with AI assistants. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the
repository's `calibration-report.md` (see *Calibration and other packages*).


# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this
package calls the same engine from Stata, as a plugin. Models are built, and everything computed from them, by the same code as in R: a model with a
seed and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals,
plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014),
informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

[bartmachine](help:bartmachine) describes the commands of the Stata package; it needs Stata 14.1 or later. Run the do-file from the folder `stata` of
a checkout of the repository, which has the data of R's vignette in `../bindings/vignette/data`.


# Overview of BART

BART models a response as a sum of many small regression trees plus normal noise, y = T₁(x) + … + Tₘ(x) + ε. Priors keep every tree small (a node at
depth d splits with probability α(1 + d)^(-β)), shrink the leaf values toward the center of the response (k sets how much), and put an inverse gamma
prior on the variance σ² of the noise (ν and q). A Gibbs sampler draws each tree in turn, given the others, by Metropolis-Hastings steps that grow,
prune or change it, and then σ². The draws after a burn-in are the posterior: their average is the prediction, and their spread gives credible
intervals. For two classes the trees model the probit of the probability of one of them.

SMCL shows no typeset formulas. The overview of BART of R's vignette, with its formulas, is in the Markdown file
[bartmachine_vignette_theory.md](https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md), beside this file in the
repository (copied there from R's vignette by a script), together with the appendix on the Metropolis-Hastings steps.


# How bartMachine works

## Speed improvements and parallelization

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options of every command that computes decide this:

- `num_chains()`, the number of chains. Each runs its own burn-in of `num_burn_in()` iterations and then draws `num_samples()`/`num_chains()` (rounded
  up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless
  `num_chains` is set.
- `threads()`, the number of threads of the engine (by default the environment variable `BARTMACHINE_THREADS`, or else all processors). It does not
  change any result: with `seed()` and `num_chains()`, a model is the same for every number of threads and on every machine.

## Missing data in bartMachine

R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand
2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and
indicators of missingness can be added as predictors. *Incorporating missing data* below shows it.

## Variable selection by permutation

R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the
predictors with their null distribution from models of permuted responses. *Selecting variables* below shows it, with its three rules.

<!-- smcl: {marker regression}{...} -->
# Fitting and checking a regression model

We illustrate the package with real and simulated data, first for regression.

## Computing parameters

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`num_chains(4)` where R leaves it to the number of cores, and the seeds that R gives; the models that R's functions build with one chain (the models
of the folds of cross-validation for a regression, the models of permuted responses of variable selection) get `num_chains(1)`. The models whose
summary is printed, and those whose predictions are checked with models of folds, instead have a chain per thread on four threads (`threads(4)`),
which is the same model, as R's summary mentions the chains only when they were set, and the models of the folds have one chain only when they were
not.

The Break key stops a fit. A machine that runs several programs with bartMachine at once should give each of them a thread or two.


The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that
every language reads the same numbers); those that R simulates were drawn there with R's random numbers, which no other language has.
`import delimited` reads them, and `set type double` keeps their numbers as doubles, as in R:

```stata
version 14
clear all
set type double
local data "../bindings/vignette/data"
local threads 4
```
<!-- R: setup -->

The following sections use a dataset of n = 201 automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and keep the names of the
predictors in a local macro:

```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
ds log_price, not
local predictors `r(varlist)'
```
<!-- R: 586 -->

String variables are factors. After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.

## Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important *a
priori*. A default model:

```stata
bart_machine log_price `predictors', seed(1) threads(4) nolog
local features_complete `e(features)'
estimates store default
```
<!-- R: 618 -->

The model is for regression because `classification` is not given. After its own header (the settings, and the R̂ and effective sample sizes of the
draws of σ²), the command prints R's summary of a model (what R prints for `bart_machine`), line for line, from the engine; `bart_machine` without a
varlist shows it again:

```stata
estimates restore default
bart_machine
```
<!-- R: 638 -->

In R's summary, line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time
it took to build the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ²
is based, line 7 the model's estimate of σ², the average of its draws, and line 8 the largest split R̂ of f(x) at 50 training rows across the four
chains: values above 1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains* below). Then come in-sample
statistics and tests of the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for
caution with what relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. [`k_fold_cv`](help:k_fold_cv) without a grid gives the out-of-fold predictions of k-fold
cross-validation (`generate()`); R's `k_fold_cv` adds the errors, which [`bart_predict_for_test_data`](help:bart_predict_for_test_data) computes as R
does. The folds are drawn from the seed, as in R. For regression, the models of the folds have one chain each, as in R:

```stata
k_fold_cv, k_folds(10) num_chains(1) generate(oof) nolog
list oof1 in 1/7
bart_predict_for_test_data log_price oof1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)
```
<!-- R: 694 -->

The pseudo-R² is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller).

How does the number of trees m change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to 5,000
and 200 random splits of the data, which takes about an hour on ten cores. The package has the same command,
[`rmse_by_num_trees`](help:rmse_by_num_trees); this page runs it with its defaults (up to 200 trees, 4 replicates):

```stata
rmse_by_num_trees, nolog
bartmachine_graph rmse_by_num_trees
```
<!-- R: 733 -->

In R's figure the error falls quickly up to about m = 50 and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default m ∈ {50, 200}, k ∈ {2, 3, 5} and (ν, q) ∈ {(3, 0.90), (3, 0.99), (10, 0.75)}. `k_fold_cv` takes the points of the grid (`k_cvs()`,
`nu_q_cvs()` for the pairs of ν and q, `num_trees_cvs()`) and returns the options of the winner in `r(best_options)`, with which the model is fitted
again. The grid has R's order, in which m changes fastest, as ties go to the first point; the models of the folds have one chain, the final model
four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as in R:

```stata
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1) nolog
local best `r(best_options)'
display "the winner: `best'"
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
estimates store cv
```
<!-- R: 780 -->

The winning model has more trees. Its in-sample statistics are better than those of the default model, and so is its out-of-sample error, assessed
with the same folds (which favors it slightly, as its hyperparameters were chosen on the same data):

```stata
k_fold_cv, k_folds(10) num_chains(1) generate(oofcv) nolog
bart_predict_for_test_data log_price oofcv1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)
```
<!-- R: 804 -->

The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too (`alpha_cvs()`). Adding the
value 0.5, which favors smaller trees, doubles the grid to 36 points, run here as two grids of 18, one per value of α (the models of the folds are
shared only by points that differ in (ν, q), so the errors are the same); the lowest out-of-sample RMSE at each value of α shows that the default
wins:

```stata
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.5) num_chains(1) nolog
display "alpha 0.5:  " %9.7f r(best_loss)
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.95) num_chains(1) nolog
display "alpha 0.95: " %9.7f r(best_loss)
```
<!-- R: 819 -->

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws k along with the trees, so that one model averages over it. The package has the option `sample_k`, and
[`bart_machine_cv`](help:bart_machine_cv) has the searches.

Predictions are made with `predict`. For the first seven automobiles:

```stata
predict yhat_cv in 1/7
list yhat_cv in 1/7
```
<!-- R: 890 -->

## Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The package has a check for each assumption about the noise, with R's names: `check_assumption error_normality`,
`check_assumption homoskedasticity` and `check_assumption independence`. Their help is that of [`check_assumption`](help:check_assumption). For the
sampler see *Convergence of the sampler* below. This section takes the three in turn on the model of the automobile data. (Whether a linear model
would have been enough is a question about the linear model, not an assumption of BART: see *Is a linear model enough?*, below.)

### Mean-zero and normal noise

`check_assumption error_normality` tests the residuals in two ways: the Shapiro-Wilk test of normality, and the t-test of a mean of zero, which is the
one in the model's summary. It shows the tests, which are then in `r(tests)`, and draws the normal QQ-plot of the residuals, as R does (`noplot`
leaves it out).

```stata
check_assumption error_normality, name(normality)
```
<!-- R: 921 -->

The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

### Constant variance

`check_assumption homoskedasticity` tests in three ways whether the noise has the same variance everywhere. It draws the residuals against the fitted
values:

```stata
check_assumption homoskedasticity, seed(1) name(variance) threads(`threads') nolog
```
<!-- R: 981 -->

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
  any way, also on a predictor that is not in the mean, at the cost of `num_permutations()` short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, `residuals(out_of_fold)`, seem the better choice, as those in
the sample are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

The shares of rejections at the 5% level, by Breusch-Pagan / White / BART:

- constant variance, which should give about 5%, with in-sample residuals: 5.5 / 5.0 / 4.0% with n = 200, and 3.0 / 4.0 / 2.5% with n = 500;
- the same with out-of-fold residuals: 9.5 / 8.0 / 12.5% with n = 200, and 5.0 / 6.0 / 5.5% with n = 500;
- a fan, σ = 0.05 + 2.5x₁²: 100 / 99 / 90% with n = 200, and 100 / 100 / 100% with n = 500;
- linear in x₁, σ = 0.5 + x₁: 97 / 87 / 47% with n = 200, and 100 / 100 / 61% with n = 500;
- U-shaped in x₁, σ = 0.2 + 2|x₁ - 0.5|: 10 / 74 / 59% with n = 200, and 8 / 98 / 89% with n = 500;
- U-shaped in x₃, which is not in the mean, σ = 0.2 + 2|x₃ - 0.5|: 10 / 4 / 69% with n = 200, and 7 / 4 / 89% with n = 500.

The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the models have the default settings and one chain, and the BART test has 39
permutations. There were 200 data sets for each n under constant variance, and 100 for each design and n otherwise; the other designs have in-sample
residuals.

Choosing `heteroskedastic` because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when n is small. Since the heteroskedastic model contains the model with one σ², fitting it whenever prediction intervals matter is
a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. `check_assumption independence` takes three kinds, each a variable of the data:

- `order()`, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
  Durbin-Watson statistic (Durbin and Watson 1950);
- `groups()`, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic
  is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups;
- `coordinates()`, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The package draws nothing here: `check_assumption independence` gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

```stata
check_assumption independence, groups(body_style) seed(1) threads(`threads') nolog
```
<!-- R: 1119 -->

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

```stata
preserve
import delimited using "`data'/independence_groups.csv", clear
bart_machine score hours prior, seed(7) num_chains(1) threads(`threads') name(students) nolog
check_assumption independence, groups(school) seed(7) threads(`threads') nolog
```
<!-- R: 1133 -->

Both tests reject, each with the smallest p value its permutations allow. The remedy is a random intercept for each school (`random_intercepts()`),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

```stata
generate held_out = mod(_n, 5) == 0
bart_machine score hours prior if held_out == 0, seed(7) num_chains(1) threads(`threads') name(plain_s) nolog
predict plain_mean if held_out == 1
bart_machine score hours prior school if held_out == 0, random_intercepts(school) seed(7) num_chains(1) threads(`threads') name(intercept_s) nolog
predict intercept_mean if held_out == 1
bart_predict_for_test_data score plain_mean if held_out == 1
display "out-of-sample RMSE, plain:             " %5.3f r(rmse)
bart_predict_for_test_data score intercept_mean if held_out == 1
display "out-of-sample RMSE, random intercepts: " %5.3f r(rmse)
```
<!-- R: 1155 -->

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

```stata
import delimited using "`data'/independence_order.csv", clear
generate day = _n
bart_machine ozone temperature wind, seed(8) num_chains(1) threads(`threads') name(days) nolog
check_assumption independence, order(day) seed(8) threads(`threads') nolog
```
<!-- R: 1176 -->

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

```stata
import delimited using "`data'/independence_coordinates.csv", clear
bart_machine yield rain slope, seed(8) num_chains(1) threads(`threads') name(land) nolog
check_assumption independence, coordinates(east north) seed(8) threads(`threads') nolog
restore
estimates restore cv
```
<!-- R: 1191 -->

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.

### Is a linear model enough?

R's vignette has this test among its *Tests*, as it is not an assumption of BART; here it comes with the checks of the residuals.

The package can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test`,
[`linearity_test`](help:linearity_test) here, fits a linear model, builds a model of its residuals and compares its fit with that of models of null
draws of the residuals, as the test of all covariates (see *Does a variable matter?*) does. The null draws are not permutations but sign flips: each
residual keeps its record and its size, divided by √(1 - hᵢ) with hᵢ its leverage, and gets a random sign, and the regression on the design is taken
once more. If the noise is independent and symmetric about 0, a random sign does not change its distribution, whatever its variance, so the test keeps
its level when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test,
Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and Flachaire 2008), and the second
regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983).

```stata
estimates restore default
linearity_test, threads(`threads') nolog
estimates restore cv
```
<!-- R: 2239 -->

None of the 100 models of null draws predicted them as well as the model of the actual residuals (p = 1/101, the smallest p value possible with 100
draws): a linear model misses part of the relationship.


## Convergence of the sampler

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots; the package has each of them: the draws of σ² by
iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the share of accepted
Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of nodes and the average depth of the trees in each kept
draw:

```stata
plot_convergence_diagnostics
```
<!-- R: 1260 -->

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

### Multiple chains

`num_chains()` sets the number of chains. Each has its own burn-in of `num_burn_in()` iterations and draws `num_samples()`/`num_chains()` (rounded up)
samples, which are pooled. With `dispersed_starts`, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains
start in different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show
that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and that splitting a fixed budget
of draws among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation (6) below) with n = 500 and p = 10 predictors, five of which are noise. The header of
`bart_machine` gives the rank-normalized split R̂ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of σ² (`e(rhat)`,
`e(ess_bulk)`, `e(ess_tail)`):

```stata
import delimited using "`data'/friedman_chains.csv", clear
bart_machine y x1-x10, num_chains(4) dispersed_starts seed(1) threads(`threads') name(fr) nolog
estimates store fr
plot_convergence_diagnostics
```
<!-- R: 1321 -->

R's `bart_machine_convergence_diagnostics` computes the same for the number of leaves of the sum of trees in each iteration and for the posterior
draws of f(x) at 50 evenly spaced training rows, and for each quantity the largest Geweke |z| over the chains, a within-chain test that compares the
mean of the first 10% of a chain's draws with the mean of its last 50%. In Stata, [`bart_machine_convergence`](help:bart_machine_convergence) after a
fit prints the same text as R. In R's vignette the R̂ of the number of leaves is 1.288, and that of f(x) up to 1.790.


Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on
held-out data. The plot of the draws of σ² shows their slow descent in the first chain.

Successive draws of a chain are strongly autocorrelated. With `thin(20)`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

```stata
bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog
display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)
```
<!-- R: 1436 -->


R̂ hardly changed (from 1.18 to 1.17), though the tail effective sample size rose from 42 to 69, with the same 1,000 draws (in R's vignette the R̂ of
the number of leaves fell from 1.29 to 1.05): the chains still do not agree, and thinning does not replace a longer burn-in. With `num_warm_start(5)`,
the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values of all predictors (He and Hahn 2023), which can be
a much faster way to a good start.

## Building in the background

Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so Stata need not wait for the model: you
can see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the commands for it, in the order in
which you may need them:

- `bart_machine` with the option `nowait` starts the chains and returns at once.
- `bart_machine_progress` tells how many draws there are, how long the rest will take and how well the chains agree so far.
- `bart_machine_watch` plots the draws and renews the plot until the build has ended.
- `bart_machine_stop` ends the chains early and keeps their draws.
- `bart_machine_wait` waits for the end and makes the model the active one.

We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With `thin(100)` each chain runs for
100,250 iterations, which gives us some seconds to watch.

### A natural end

The call returns after a moment, long before the draws are made:

```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
local long num_samples(4000) thin(100) num_chains(4) seed(1)
bart_machine log_price `predictors', `long' threads(`threads') name(natural) nolog nowait
```
<!-- R: background_start -->

`bart_machine_progress` can be called at any time. Here we look every two seconds until the chains are done:

```stata
local done 0
while !`done' {
    sleep 2000
    quietly bart_machine_progress, name(natural)
    local done = r(done)
}
```
<!-- R: background_progress -->

`bart_machine_progress` prints a message for each look (here `quietly` hides it, as its times differ from run to run): the draws so far, the time that
is left, the convergence and the sampling error.

What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to
predict with before `bart_machine_wait` has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it,
only the waiting ends: the model is still being built.

```stata
quietly bart_machine_wait, name(natural)
estimates store natural
```
<!-- R: background_wait -->

### Convergence in the meantime

The last two lines of each message are about the draws made after the burn-in so far. The first gives the split R̂ and the effective sample size (ESS)
of *Multiple chains*, with the same number of draws from every chain: for f(x) at 50 training rows, of which it shows the largest R̂ and the smallest
ESS, and for σ². The second is the sampling error of the mean prediction. When the build is done, as in the last message above, the R̂ of f(x) and the
sampling error are those of the summary of the model. (While a long build runs, R̂ is of at most 20,000 of its draws.)

```stata
quietly bart_machine_progress, name(natural)
matrix C = r(convergence)
display "R-hat of f(x): " %10.6f C[1,1] "   sampling error: " %13.11f r(sampling_error)
```
<!-- R: 1553 -->

`bart_machine_progress` also returns these numbers. `bart_machine_watch` plots the draws of σ² so far and renews the plot every five seconds until the
build has ended:

```stata
quietly bart_machine log_price `predictors', num_samples(4000) num_chains(4) seed(1) threads(`threads') name(watched) nolog nowait
quietly bart_machine_watch, name(watched)
```
<!-- R: background_watch -->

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

```stata
quietly bart_machine log_price `predictors', `long' threads(`threads') name(manual) nolog nowait
sleep 2000
quietly bart_machine_stop, name(manual)
quietly bart_machine_wait, name(manual)
assert e(num_samples) > 0 & e(num_samples) < 4000
estimates store manual
```
<!-- R: background_stop -->

The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
`bart_machine_wait` then gives an error.

### The two models

The model that ended by itself has all 4,000 draws. Here are their number, the R̂ and the effective sample size of σ², and the error in the training
data:

```stata
estimates restore natural
predict yhat_natural
bart_predict_for_test_data log_price yhat_natural
display "draws " e(num_samples) "   R-hat " %4.2f e(rhat) "   ESS bulk " %7.2f e(ess_bulk) "   RMSE " %5.3f r(rmse)
```
<!-- R: 1622 -->

When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an R̂ of 1.02 and an effective sample size of 314, and the same
error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the computer is
and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a run with that
many draws gives.

```stata
estimates restore manual
predict yhat_manual
local shorter num_samples(`e(num_samples)') thin(100) num_chains(`e(num_chains)') seed(1)
quietly bart_machine log_price `predictors', `shorter' threads(`threads') name(again) nolog
predict yhat_again
count if yhat_again != yhat_manual
```
<!-- R: 1646 -->

Four more things are good to know:

- A model can be saved when `bart_machine_wait` has returned it, not while it is built. The chains end with the program.
- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters
  and the models of *Models built on the fits*. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs
  the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the
  final model, and the propensity scores before the effects.
- Only `k_fold_cv` cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.

## Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are *credible
intervals* for the conditional expectation of y. *Prediction intervals* for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:

```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
estimates restore cv
predict ci_lo ci_hi in 100, credible
list ci_lo ci_hi in 100
```
<!-- R: 1690 -->

```stata
predict pi_lo pi_hi in 100, prediction
list pi_lo pi_hi in 100
```
<!-- R: 1698 -->

The prediction interval is wider, as it has the noise too. The Stata package does not give the posterior draws of f(x) themselves;
[`bartmachine_draws`](help:bartmachine_draws) writes those of σ² and of the numbers of splits.

How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with `set.seed(13)`):

```stata
import delimited using "`data'/friedman_intervals_test.csv", clear
estimates restore fr
predict ci_lo ci_hi, credible
generate covered = ci_lo <= f & f <= ci_hi
summarize covered
```
<!-- R: 1736 -->

```stata
predict pi_lo pi_hi, prediction
generate covered_y = pi_lo <= y & y <= pi_hi
summarize covered_y
```
<!-- R: 1743 -->

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against y and against the true f(x):

```stata
plot_y_vs_yhat in 1/500, intervals(prediction) outofsample
preserve
replace y = f
plot_y_vs_yhat in 1/500, intervals(credible) outofsample
restore
```
<!-- R: 1750 -->

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000; with
four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this package one per
thread. Set `num_chains(4)` or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

## Checking the predictions

The checks of *Assumption checking* ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. The checks are of the model in
memory; they show R's tables, which are then in `r()`, and draw R's plots (`noplot` leaves them out).

### Calibration

If the predictive distribution is right, a central interval of *every* level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). [`check_calibration`](help:check_calibration) computes the PIT of every row and tests its uniformity.
For the cross-validated model of the automobile data:

```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
quietly bart_machine log_price `predictors', `best' seed(1) threads(4) name(cv) nolog
estimates store cv
check_calibration, seed(1) threads(`threads') noplot nolog
```
<!-- R: 1839 -->

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 53.1%, 81.2% and 91.9% of the
prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric
errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. `bart_machine_count` fits Poisson
and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with `set.seed(1)` (in
`data/counts.csv`), vary more than a Poisson distribution allows:

```stata
preserve
import delimited using "`data'/counts.csv", clear
quietly bart_machine_count y x1 x2, family(negative_binomial) seed(1) threads(4) name(nb) nolog
estimates store nb
quietly check_calibration, seed(1) threads(`threads') name(calibration_nb) nolog
quietly bart_machine_count y x1 x2, seed(1) threads(4) name(poisson) nolog
check_calibration, seed(1) threads(`threads') name(calibration_poisson) nolog
```
<!-- R: 1860 -->

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor; the tests of *Constant variance* look for that. In a small simulation in R (60 data
sets of 300 rows per model; `calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5%
level and found overdispersed counts always.

### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `check_posterior_predictive` gives:

```stata
check_posterior_predictive, seed(1) threads(`threads') noplot nolog
```
<!-- R: 1918 -->

The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest p-value 0.79). `statistics()` takes other choices. By default the simulated responses are in sample, since out-of-fold ones, which need
`k_folds()` fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, `log_predictive_density` adds up the logarithms of the densities that the models of the other
folds give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

```stata
log_predictive_density, seed(1) threads(`threads') nolog
estimates restore nb
log_predictive_density, seed(1) threads(`threads') nolog
```
<!-- R: 1938 -->

The same seed gives both models the same folds, so the two can be compared row by row: `generate()` stores the log density of every one. The negative
binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling (Vehtari, Gelman
and Gabry 2017), whose weights can be unstable for models as flexible as BART.

### Where the model is wrong

A model can be calibrated on the whole and still predict too low in one part of the data. `check_systematic_error_regions` fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all p ≥ 0.865). In the next example, the model is
given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is 2 x₁ plus 3 where x₂ > 0.8
and x₃ > 0.7, plus standard normal noise:

```stata
import delimited using "`data'/error_regions.csv", clear
quietly bart_machine y x1, seed(1) threads(4) name(without_x2_x3) nolog
check_systematic_error_regions, search_in(x1 x2 x3) seed(1) threads(`threads') noplot nolog
```
<!-- R: 1960 -->

The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. [`check_calibration`](help:check_calibration)
finds nothing wrong with this model (omnibus p = 0.33): its σ² takes in what the mean leaves out. `search_in()` is what finds the region, as the
errors do not depend on the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors
that are symmetric about 0. For others it is approximate: with a right model, the smallest p-value was below 0.05 in 13% of the simulated data sets
for a binary response and in 10% for negative binomial counts, so for these take the regions as a hint.

### New rows far from the training data

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. `check_extrapolation` computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

```stata
restore
estimates restore cv
set obs 163
foreach v of varlist `predictors' {
    replace `v' = `v'[_n - 160] in 161/163
}
replace horsepower = cond(_n == 161, 100, cond(_n == 162, 200, 600)) in 161/163
replace width = cond(_n == 163, 90, 66) in 161/163
check_extrapolation in 161/163, threads(`threads') noplot nolog
```
<!-- R: 1991 -->

The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval.

# Understanding a model

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.

## Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). [`investigate_var_importance`](help:investigate_var_importance) builds those models,
and `bartmachine_graph investigate_var_importance` draws the averages with 95% confidence intervals. The commands that fit models again need the
estimation sample, so the model is fitted again on these data (the same seed gives the same model):

```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
investigate_var_importance, num_replicates(20) num_trees(20) nolog
bartmachine_graph investigate_var_importance
```
<!-- R: 2024 -->

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule (`type(trees)`; R: `type = "trees"`), a predictor that a tree splits on many times (to
fit a nonlinear effect, say) counts once:

```stata
investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog
matrix list r(importance), format(%5.3f)
```
<!-- R: 2053 -->

`bartmachine_draws, splits` writes the number of splits on each feature in each posterior draw.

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
null samples have the settings of the model, including its number of chains. `cov_importance_test` does this, and
`bartmachine_graph cov_importance_test` shows the null samples and the model:

```stata
cov_importance_test width, nolog
bartmachine_graph cov_importance_test
cov_importance_test body_style, nolog
bartmachine_graph cov_importance_test
cov_importance_test width curb_weight city_mpg length horsepower body_style engine_size highway_mpg peak_rpm wheel_base, nolog
bartmachine_graph cov_importance_test
cov_importance_test, nolog
bartmachine_graph cov_importance_test
```
<!-- R: 2163 -->

`body_style` is a factor: its indicators are permuted together. Neither `width` (p = 0.98) nor `body_style` (p = 0.53) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample* pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be.

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can `cov_importance_test` with `stop_alpha()`. The tests above build all the null models, as
R's vignette does.



## Partial dependence

How does xⱼ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$

is estimated by f̂ⱼ(xⱼ) = 1/n ∑ᵢ₌₁ⁿ f̂(xⱼ, x_(-j,i)), the average prediction over the training data with xⱼ set to a value. As BART has a posterior
distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates it at the 5th, 10th, 20th, ..., 90th
and 95th percentiles of the predictor, as [`pd_plot`](help:pd_plot) does, which also draws it:

```stata
pd_plot horsepower
matrix PD = r(pd)
display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])
pd_plot stroke
```
<!-- R: 2296 -->

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.

## Drawing the trees

The sections above summarize a model over all its trees. The trees themselves can be drawn: with `print_tree_illustrations`, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`,
`BART_sample_00002.png`, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:

```stata
quietly bart_machine log_price `predictors', num_trees(3) num_samples(4) num_chains(1) seed(10) nolog print_tree_illustrations
local pictures : dir "." files "BART_sample_*.png"
local pictures : list sort pictures
display `"`pictures'"'
copy BART_sample_00001.png tree_illustrations.png, replace
foreach picture of local pictures {
    erase "`picture'"
}
```
<!-- R: 2348 -->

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
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. In Stata `use_missing_data` turns this on
(without it, a missing predictor is an error). With `missing_indicators`, indicators of the missing values are added to the predictors. A model of all
201 automobiles:

```stata
import delimited using "`data'/automobile.csv", clear
bart_machine log_price `predictors', use_missing_data missing_indicators seed(1) threads(4) name(missing) nolog
```
<!-- R: 2419 -->

The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```stata
local new_features `e(features)'
local new : list new_features - features_complete
display "`new'"
```
<!-- R: 2453 -->

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```stata
bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog
predict lo hi in 20, credible
list lo hi in 20
```
<!-- R: 2486 -->

```stata
preserve
replace curb_weight = . in 20
replace symboling = . in 20
predict lo_m hi_m in 20, credible
list lo_m hi_m in 20
restore
```
<!-- R: 2494 -->

To impute missing values instead, do so before fitting.

## Selecting variables

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the 1 - α quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. [`var_selection_by_permute`](help:var_selection_by_permute) applies them, and
`bartmachine_graph var_selection_by_permute` draws the proportions and the cutoffs of the three rules. The models on permuted responses have one
chain, as in R:

```stata
var_selection_by_permute, num_chains(1) nolog
bartmachine_graph var_selection_by_permute
```
<!-- R: 2524 -->

Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation, and here it chooses the local rule. The package has it as [`var_selection_by_permute_cv`](help:var_selection_by_permute_cv), with
R's results; it repeats the selection in every fold, so this page does not run it.

# Priors and interactions

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

## Informed prior information on covariates

Prior information about the predictors can be given as weights (`cov_prior_vec()`), which the engine normalizes into probabilities: covariates
believed to matter are then proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$

with 5 predictors that matter and 95 that do not, and σ = 1: 500 observations for training and 500 for testing (drawn by R with `set.seed(11)`). We
give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

```stata
import delimited using "`data'/friedman_informed_train.csv", clear
local prior : display _dup(5) "10 " _dup(95) "1 "
bart_machine y x1-x100, nosparse seed(1) num_chains(4) threads(`threads') name(uninformed) nolog
estimates store uninformed
bart_machine y x1-x100, cov_prior_vec(`prior') nosparse seed(1) num_chains(4) threads(`threads') name(informed) nolog
estimates store informed
bart_machine y x1-x100, sparse seed(1) num_chains(4) threads(`threads') name(sparse) nolog
estimates store sparse
import delimited using "`data'/friedman_informed_test.csv", clear
estimates restore uninformed
predict yhat_u
bart_predict_for_test_data y yhat_u
display "RMSE, uninformed: " %9.7f r(rmse)
```
<!-- R: 2680 -->

```stata
estimates restore informed
predict yhat_i
bart_predict_for_test_data y yhat_i
display "RMSE, informed: " %9.7f r(rmse)
```
<!-- R: 2689 -->

Both models turn off the sparse prior (`nosparse`), which is on by default since bartMachine 2.3.0, so that the weights are the only prior
information. A correctly informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse` the weights
are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given
as above are then their prior means:

```stata
estimates restore sparse
predict yhat_s
bart_predict_for_test_data y yhat_s
display "RMSE, sparse prior: " %9.7f r(rmse)
```
<!-- R: 2707 -->

In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for x₁, x₂, x₄, x₃ and x₅, and at most 0.007 for the others; the package does not return them. By default the weights of the indicators of a
factor's levels are divided by the number of levels, so that a factor has the weight of a numeric column. With `factor_orders(30)`, every factor with
more than two levels is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random
sets of levels, as in flexBART (Deshpande 2025).

## Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on xⱼ we count the rules on xₖ
below it, adding the counts of (j, k) and (k, j). Summed over the trees and the posterior draws, and averaged over 25 models (of 20 trees, with
[`interaction_investigator`](help:interaction_investigator)), they show which interactions the model uses. On the Friedman function with 10 covariates
(500 observations, drawn by R with `set.seed(12)`):

```stata
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(fr10) nolog
estimates store fr10
interaction_investigator, num_replicates(25) num_trees(20) nolog
bartmachine_graph interaction_investigator, num_var_plot(10)
```
<!-- R: 2766 -->

The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂). Which of these
interactions are *significant* is not addressed here.

## Interaction constraints

`interaction_constraints()` restricts which predictors may interact: groups of predictors, separated by commas. Below splits on predictors of the
groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are unconstrained. A group of one
predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction alone, and compare with the
default model on 1,000 test observations:

```stata
bart_machine y x1-x10, interaction_constraints(x1 x2, x3, x4, x5) seed(1) num_chains(4) threads(`threads') name(constrained) nolog
estimates store constrained
import delimited using "`data'/friedman_interactions_test.csv", clear
estimates restore fr10
predict yhat_d
bart_predict_for_test_data y yhat_d
display "RMSE, default: " %9.7f r(rmse)
```
<!-- R: 2829 -->

```stata
estimates restore constrained
predict yhat_c
bart_predict_for_test_data y yhat_c
display "RMSE, constrained: " %9.7f r(rmse)
```
<!-- R: 2840 -->

The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.

## Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `num_cuts()` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

```stata
import delimited using "`data'/heavy_tailed_train.csv", clear
bart_machine y x1 x2 x3, seed(2) num_chains(4) threads(`threads') name(heavy) nolog
estimates store heavy
bart_machine y x1 x2 x3, num_cuts(100) seed(2) num_chains(4) threads(`threads') name(grid) nolog
estimates store grid
import delimited using "`data'/heavy_tailed_test.csv", clear
estimates restore heavy
predict yhat_h
bart_predict_for_test_data y yhat_h
display "RMSE, default: " %9.5f r(rmse)
```
<!-- R: 2866 -->

```stata
estimates restore grid
predict yhat_g
bart_predict_for_test_data y yhat_g
display "RMSE, grid of 100 cuts: " %9.5f r(rmse)
```
<!-- R: 2882 -->

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

# Extensions of the model

This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

## A linear part and random intercepts

The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan: Y = Xₗᵢₙβ + b_g +
f(x) + ε, with β ~ N(0, I) on standardized covariates, b_g ~ N(0, τ²) and a half-Cauchy prior on τ. This prior is new in version 2.4.0. The inverse
gamma prior of τ² that version 2.3.0 had kept τ² too large: in simulations with 20 groups its 95% interval held the true value in about 78% of the
data sets, now in 92 to 97%. With many small groups that differ little τ² mixes slowly, so look at its effective sample size
([`bart_machine_convergence`](help:bart_machine_convergence) reports it) before you use its interval.

Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in `linear_covariates()` and `random_intercepts()`
are then not predictors of the trees, which keeps β identified. Predictions, credible and prediction intervals include both parts; a group that is not
in the training data gets the intercept 0, and its prediction interval the extra variance τ². Here `x1` is linear and `g` has eight groups (300 rows
drawn by R with `set.seed(1)`; `get_linear_part` gives the draws of both parts):

```stata
import delimited using "`data'/random_intercepts.csv", clear
quietly bart_machine y x1 x2 g, linear_covariates(x1) random_intercepts(g) seed(1) num_chains(1) threads(`threads') name(mixed) nolog
get_linear_part using linear_part, replace
import delimited using linear_part.csv, clear
sort beta_x1
display "0.025 quantile: " %8.6f beta_x1[25] + 0.975 * (beta_x1[26] - beta_x1[25])
display "median:         " %8.6f (beta_x1[500] + beta_x1[501]) / 2
display "0.975 quantile: " %8.6f beta_x1[975] + 0.025 * (beta_x1[976] - beta_x1[975])
```
<!-- R: 2919 -->

```stata
foreach g in a b c d e f g h {
    summarize intercept_`g', meanonly
    local mean_`g' = r(mean)
}
import delimited using "`data'/random_intercepts_groups.csv", clear
generate estimate = .
foreach g in a b c d e f g h {
    replace estimate = `mean_`g'' if g == "`g'"
}
quietly correlate intercept estimate
display "correlation: " %5.3f r(rho)
```
<!-- R: 2936 -->

The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
linear part is on the probit scale and the latent variables of the probit model carry it.

## Censored responses

For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
`censored()`; `y_upper()` instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

```stata
import delimited using "`data'/censored.csv", clear
quietly bart_machine y x1 x2, censored(censored) seed(2) num_chains(1) threads(`threads') name(aft) nolog
estimates store aft
quietly bart_machine y x1 x2, seed(2) num_chains(1) threads(`threads') name(naive) nolog
estimates store naive
clear
set obs 3
generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
generate x2 = 0.5
predict naive
estimates restore aft
predict aft
list x1 aft naive
```
<!-- R: 2959 -->

`bart_machine_aft_survival` gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is
normal with the draw's mean f(x) and standard deviation σ, so S(t | x) is the mean over the draws of 1 - Φ((log t - f(x))/σ), the median survival time
of a draw is exp(f(x)), and the restricted mean survival time is the area under S (computed by the trapezoid rule on the given times). The
probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

```stata
quietly bart_machine_aft_survival in 1/3, times(5 10 20 40) generate(c)
list c_s1 c_s2 c_s3 c_s4
```
<!-- R: 2991 -->

and the median survival times with their intervals:

```stata
list c_median_estimate c_median_lower c_median_upper
```
<!-- R: 3001 -->

The true median survival times are exp(1.2) = 3.3, exp(2) = 7.4 and exp(2.8) = 16.4.

For survival times, *Survival times* below models the hazard in discrete time instead.

## Heteroskedastic BART

With `heteroskedastic` the noise variance depends on x: s²(x) is the prior estimate of σ² times the product of the leaf values of a second forest of
`num_variance_trees()` trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the variance forest of stochtree. The mean
forest's leaf updates and Metropolis-Hastings ratios then weight each row by 1/s²(x), and the variance forest is updated in the same iteration from
the squared residuals, on the logarithmic scale. `variance_prior_sd()` sets how much the noise may vary a priori. Prediction intervals use the s²(x)
of each row, and `predict, sddraws` gives the posterior of s(x). The mean of its draws at three new rows:

```stata
import delimited using "`data'/heteroskedastic.csv", clear
quietly bart_machine y x1 x2, heteroskedastic seed(4) num_chains(1) threads(`threads') name(noisy) nolog
clear
set obs 3
generate x1 = 0.5
generate x2 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
predict sd_hat, sd
list x2 sd_hat
```
<!-- R: 3031 -->

and the prediction intervals there:

```stata
predict pi_lower pi_upper, prediction
list x2 pi_lower pi_upper
```
<!-- R: 3044 -->

The true standard deviations are 0.2, 0.6 and 1.0.

When the noise grows with a predictor, a model with one σ² is wrong in two ways. Its prediction intervals have one width everywhere, too wide where
the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the mean
is linear, 5x₁ + 3x₂, and the standard deviation is 0.05 + 2.5x₁², growing with x₁; x₃ is noise:

```stata
import delimited using "`data'/growing_noise_train.csv", clear
quietly bart_machine y x1 x2 x3, heteroskedastic seed(6) num_chains(1) threads(`threads') name(het) nolog
estimates store het
quietly bart_machine y x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain) nolog
estimates store plain
```
<!-- R: 3065 -->

The residual plot of the model with one σ² shows the problem at once: the residuals fan out as the fitted values grow, which they would not if the
noise had one variance.

```stata
quietly check_assumption homoskedasticity, tests(white) name(heteroskedastic_residuals) threads(`threads') nolog
```
<!-- R: heteroskedastic_plot -->

The spread of the residuals grows with the fitted values, the sign that `heteroskedastic` is needed. On new data, the heteroskedastic model estimates
the mean better, since it weights each row by 1/s²(x) (the error is that of the posterior mean against the true mean, which a simulation knows):

```stata
preserve
import delimited using "`data'/growing_noise_test.csv", clear
generate f = 5 * x1 + 3 * x2
foreach model in plain het {
    estimates restore `model'
    predict yhat_`model'
    predict lower_`model' upper_`model', prediction
    quietly bart_predict_for_test_data f yhat_`model'
    display "`model': error of the mean " %5.3f r(rmse)
}
```
<!-- R: 3106 -->

and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one σ² hold all of them where the
noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard deviations):

```stata
generate s = 0.05 + 2.5 * x1^2
sort s
generate third = cond(_n <= 667, 1, cond(_n <= 1333, 2, 3))
foreach model in plain het {
    generate inside_`model' = lower_`model' <= y & y <= upper_`model'
    foreach t in 1 2 3 {
        quietly summarize inside_`model' if third == `t'
        display "`model', third `t' of the noise: " %5.3f r(mean)
    }
}
```
<!-- R: 3121 -->

**The tests on these data.** The three tests of `check_assumption homoskedasticity` are described, with their error rates, in *Constant variance*. On
the data of the example, all three reject constant variance, the BART test with the smallest p-value that 50 permutations allow:

```stata
restore
estimates restore plain
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog
```
<!-- R: 3144 -->

and with the same predictors and constant noise none does:

```stata
quietly bart_machine y_flat x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain_flat) nolog
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog
```
<!-- R: 3158 -->

## Transforming the response

For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of log y. If the
effects and the noise are multiplicative, y = exp(f(x) + ε) with ε ~ N(0, σ²), the logarithm makes the noise constant and often the mean simpler,
which the variance forest cannot do. With `response_transform(log)` the model is fitted to log y and predicts on the scale of y:

```stata
quietly bart_machine y_mult x1 x2 x3, response_transform(log) seed(8) num_chains(1) threads(`threads') name(of_log) nolog
import delimited using "`data'/growing_noise_test.csv", clear
predict yhat
predict pi_lower pi_upper, prediction
```
<!-- R: log_response -->

`predict` gives the conditional mean of y, which is exp(f(x) + σ² / 2), averaged over the posterior draws; the exponential of a prediction of log y
would only estimate the conditional median. `k_fold_cv` takes the same option, and its errors are on the scale of y too.

Two simulations compare the three models. Where the effects are multiplicative (y = exp(0.7u(x) + ε)), the model of log y had the smallest error in
all 20 data sets: an RMSE of the mean of 0.308, against 0.538 of the heteroskedastic model and 0.561 of that with one σ². Where the mean is additive
on the scale of y, it had a larger error than the heteroskedastic model in all 20: 1.582, against 1.156, and 1.248 with one σ². The 90% prediction
intervals of all three covered 89 to 90% of new responses. These are means over 20 data sets with 1,000 rows and 1,000 test rows, default settings and
one chain, run in R on the same engine.

The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one σ² in all 40 data sets.
Therefore try `heteroskedastic` first, since it keeps the scale of y; for a positive, right-skewed response fit the model of log y too, and keep the
one that predicts better out of sample, with both errors on the scale of y. For a response with zeros, *Responses with many zeros* has a model of its
own. With a model of log y, variable importance, interactions and covariate tests are about log y.

## Quantiles, errors of any shape and counts

The models so far describe the mean of a continuous response with normal noise. Three options, in Stata since version 2.4.0, replace this part of the
model and keep the trees.

### Quantiles

With `quantile(p)` the trees model the p quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric Laplace
distribution whose p quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals (Kozumi and
Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with `x1`: y = 4x₁ + (0.5 + x₁)E with E
exponential (500 rows drawn by R with `set.seed(11)`). The 0.05 and the 0.95 quantile at three new rows, each beside the true one:

```stata
import delimited using "`data'/skewed_train.csv", clear
quietly bart_machine y_skew x1 x2, quantile(0.05) seed(11) num_chains(1) threads(`threads') name(q05) nolog
estimates store q05
quietly bart_machine y_skew x1 x2, quantile(0.95) seed(11) num_chains(1) threads(`threads') name(q95) nolog
estimates store q95
clear
set obs 3
generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
generate x2 = 0.5
predict q95
generate true_q95 = 4 * x1 - (0.5 + x1) * ln(0.05)
estimates restore q05
predict q05
generate true_q05 = 4 * x1 - (0.5 + x1) * ln(0.95)
list q05 true_q05 q95 true_q95
```
<!-- R: 3236 -->

The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
and above the upper one:

```stata
import delimited using "`data'/skewed_test.csv", clear
predict q05
estimates restore q95
predict q95
generate below = y_skew < q05
generate above = y_skew > q95
summarize below above
```
<!-- R: 3260 -->

About 7.5% of the responses are beyond each end instead of 5%, so the interval contains 85% of them, not 90%. With 500 rows, two quantiles this far
out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond it, here the upper one, is
uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a device and not a model of
the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the repository) the 95% intervals of
the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so their predictions can cross.
`k_fold_cv` reports the check loss, by which settings can be compared; the default of k is 5 for these models.

### Errors of any shape

If the shape of the noise is unknown but the same for all rows, `nonparametric_errors` estimates it along with the trees, as a Dirichlet-process
mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. `get_error_density` gives the estimated
density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its estimate and a 95%
credible interval:

```stata
import delimited using "`data'/skewed_train.csv", clear
quietly bart_machine y_exp x1 x2, nonparametric_errors seed(12) num_chains(1) threads(`threads') name(any_shape) nolog
estimates store any_shape
quietly bart_machine y_exp x1 x2, seed(12) num_chains(1) threads(`threads') name(normal) nolog
estimates store normal
estimates restore any_shape
get_error_density using errors, grid(-1.5 -0.75 0 1 3) replace
import delimited using errors.csv, clear
generate truth = cond(grid >= -1, exp(-(grid + 1)), 0)
list grid truth density ci_lower_bd ci_upper_bd
```
<!-- R: 3286 -->

We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
intervals:

```stata
import delimited using "`data'/skewed_test.csv", clear
foreach model in any_shape normal {
    estimates restore `model'
    predict lower_`model' upper_`model', prediction
    generate below_`model' = y_exp < lower_`model'
    generate above_`model' = y_exp > upper_`model'
}
summarize below_any_shape above_any_shape below_normal above_normal
```
<!-- R: 3304 -->

The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at -1. The 95% prediction intervals of both models
contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use `quantile(p)` or
`heteroskedastic` instead: the options cannot be combined.

### Counts

`bart_machine_count` fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson, or with
`family(negative_binomial)` vary more, with variance μ + μ² / κ for the mean μ and a κ drawn with the trees. If the counts were made over different
times or populations, give these as `exposure()`. Here 500 counts of visits over 1 to 5 hours have the rate exp(1 + x₁) per hour and κ = 2; the
predictions are for 1, 1 and 4 hours:

```stata
import delimited using "`data'/visits.csv", clear
bart_machine_count visits x1 x2, family(negative_binomial) exposure(hours) seed(13) num_chains(1) threads(`threads') name(visits) nolog
clear
set obs 3
generate x1 = cond(_n == 1, 0.1, cond(_n == 2, 0.5, 0.9))
generate x2 = 0.5
generate hours = cond(_n == 3, 4, 1)
generate truth = hours * exp(1 + x1)
predict y_hat, exposure(hours)
predict ci_lower ci_upper, credible exposure(hours)
predict pi_lower pi_upper, prediction exposure(hours)
predict prob_zero, probzero exposure(hours)
list truth y_hat ci_lower ci_upper pi_lower pi_upper prob_zero
```
<!-- R: 3333 -->

```stata
bartmachine_draws using kappa, dispersion replace
import delimited using kappa.csv, clear
sort dispersion
display "0.025 quantile: " %4.2f dispersion[25] + 0.975 * (dispersion[26] - dispersion[25])
display "median:         " %4.2f (dispersion[500] + dispersion[501]) / 2
display "0.975 quantile: " %4.2f dispersion[975] + 0.025 * (dispersion[976] - dispersion[975])
```
<!-- R: 3349 -->

`y_hat` is the expected count at the given exposure, with its credible interval; `pi_lower` and `pi_upper` are the ends of the prediction interval of
a new count, and `prob_zero` is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of κ. *Calibration* above
shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too (`logit`, in *More than
two classes*).

## Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `bart_machine_arr 10` builds R's 9 more, bit for bit (the names of the
10 are in `r(arr)`), and `predict, average()` averages the predictions as R does, here at the 1,000 test observations of the interaction constraints:

```stata
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(arr) nolog
bart_machine_arr 10, nolog
local arr `r(arr)'
import delimited using "`data'/friedman_interactions_test.csv", clear
predict yhat_arr, average(`arr')
bart_predict_for_test_data y yhat_arr
display "RMSE of the average of the 10 models: " %9.6f r(rmse)
```
<!-- R: 3376 -->

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

# Saving and reproducing

This section saves a model and reads it back, also in another language, and gets the same results again.

## Model persistence across sessions and languages

A model is written to a file ([`bart_machine_save`](help:bart_machine_save)) in the engine's own format, which the packages for every language read
alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, Python or Julia.
[`bart_machine_load`](help:bart_machine_load) loads a model and makes it the current one. The training data are not in the file; `bart_machine_save`
writes the classes and the roles of the variables in a JSON file beside it. R's example fits `bartMachine(X, y, seed = 1)` to the Friedman data above
and saves it; the file written here is R's, byte for byte, so it has R's size, and the model loaded from it predicts R's numbers:

```stata
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(demo) nolog
predict yhat_fit in 1/4
local model "bart_demo.bart"
bart_machine_save using "`model'", replace
bartmachine_drop demo
bart_machine_load using "`model'", name(demo)
predict yhat_demo in 1/4
list yhat_demo in 1/4
```
<!-- R: 3414 -->

```stata
checksum "`model'"
display "size of the file: " %8.5f r(filelen) / 1e6 " MB"
count if yhat_demo != yhat_fit in 1/4
```
<!-- R: 3491 -->

The commands that fit models again (`k_fold_cv`, `cov_importance_test`, ...) take the data in memory, so they work with a model that was loaded, given
the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does not have is the record of its sampler (the
burn-in and the acceptance of the proposals).

## Reproducibility

`seed()` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started from
the seed, so that with `num_chains()` a seeded model is the same for any number of threads, and on every platform:

```stata
bart_machine y x1-x10, num_chains(4) seed(1) threads(4) name(four) nolog
predict p_four
bart_machine y x1-x10, num_chains(4) seed(1) threads(1) name(one) nolog
predict p_one
count if p_four != p_one
```
<!-- R: 3575 -->

The seed also decides every random step of the commands that use it: the folds of `k_fold_cv`, the permutations of `cov_importance_test` and
`var_selection_by_permute`, and the models of `investigate_var_importance` and `interaction_investigator`. Calling one of them twice gives the same
result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.


<!-- smcl: {marker classification}{...} -->
# Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time, and checked to be the data of R's vignette (by their SHA-256).

A model for classification has the same settings except q and ν, as there is no σ². With `classification`, a response of two values makes a
classification model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor:
`encode` gives "No" the code 1, which `positive(1)` names. For classification, R's `bartMachineCV` chooses the hyperparameters by the out-of-fold
Brier score (the mean squared difference between the predicted probability and the 0/1 outcome; `loss_function(brier)`), over m ∈ {50, 200}. Since
bartMachine 2.3.0 a model for classification draws k (`sample_k`); its draws are more autocorrelated, so such a model keeps 1,500 posterior samples by
default instead of 1,000, about as many effective draws as 1,000 with a fixed k. As k is sampled, R tries only k = 2, the start of every chain; the
models of the folds have four chains here:

```stata
capture mkdir "`data'/downloaded"
capture confirm file "`data'/downloaded/Pima.te.csv"
if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv" "`data'/downloaded/Pima.te.csv"
checksum "`data'/downloaded/Pima.te.csv"
assert r(filelen) == 10808 & r(checksum) == 100676406
import delimited using "`data'/downloaded/Pima.te.csv", clear
drop rownames
encode type, generate(diabetes)
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) num_chains(4) threads(`threads') nolog
k_fold_cv, k_cvs(2) num_trees_cvs(50 200) loss_function(brier) nolog
local best `r(best_options)'
display "the winner: `best'"
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) `best' seed(1) threads(4) name(pima) nolog
estimates store pima
```
<!-- R: 3627 -->

With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. `bart_predict_for_test_data` makes the same counts of other predictions (the out-of-fold ones below):

```stata
estimates restore pima
bart_machine
```
<!-- R: 3638 -->

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels (`prob_rule_class(0.7)`):

```stata
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog
estimates store pima07
bart_machine, prob_rule_class(0.7)
```
<!-- R: 3707 -->

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```stata
estimates restore pima07
k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog
bart_predict_for_test_data diabetes oofp1, classification positive(1)
matrix list r(counts)
```
<!-- R: 3739 -->

```stata
display "brier_score = " %9.7f r(brier_score)
display "log_loss = " %9.7f r(log_loss)
```
<!-- R: 3749 -->

Probabilities of "No" and class labels:

```stata
estimates restore pima
predict pr in 1/2
predict c in 1/2, class
label values c diabetes
list pr c in 1/2
```
<!-- R: 3770 -->

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```stata
cov_importance_test age, nolog
bartmachine_graph cov_importance_test
```
<!-- R: 3799 -->

Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in `age`, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:

```stata
pd_plot glu
```
<!-- R: 3821 -->

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```stata
predict lo hi in 1/2, credible
list lo hi in 1/2
```
<!-- R: 3847 -->

Whether the probabilities mean what they say is checked by [`check_calibration`](help:check_calibration) (see *Calibration* above). For classification
it compares the predicted probability of the target level with its observed share:

```stata
check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog
```
<!-- R: 3866 -->

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

## More than two classes

A response with K > 2 classes gives a multiclass model, chosen by `multiclass_method()`. `sequential` fits K-1 probit models: in the order of
`class_order()` (by default that of the classes), model k is fit to the records of classes k, …, K and gives qₖ(x) = P(Y = k | Y ≥ k, x), so that P(Y
= k | x) = qₖ(x) ∏_(j<k) (1 - qⱼ(x)). The models have independent posteriors, so every combination of their draws is a posterior draw of the class
probabilities. `probit_independent` (the default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities Wₖ ~
N(Gₖ(x), 1), one sum of trees per class and no reference class, and `probit` the multinomial probit with K-1 correlated utilities relative to
`reference_class()` and their covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of
McCulloch, Polson and Rossi (2000), which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so
the Gibbs sampler draws from the exact posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and
credible intervals two ends per row and class.

The example is the `iris` data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
virginica at three test rows:

```stata
import delimited using "`data'/iris_test.csv", clear
encode species, generate(class)
quietly save iris_test, replace
import delimited using "`data'/iris_train.csv", clear
encode species, generate(class)
local measures sepallength sepalwidth petallength petalwidth
quietly bart_machine class `measures', classification multiclass_method(sequential) seed(1) num_chains(1) threads(`threads') name(sequential) nolog
preserve
use iris_test, clear
predict setosa versicolor virginica, pr
list setosa versicolor virginica if _n == 1 | _n == 20 | _n == 40
```
<!-- R: 3915 -->

and the share of misclassified test rows, the multiclass Brier score and the log loss:

```stata
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore
```
<!-- R: 3929 -->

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

```stata
quietly bart_machine class `measures', classification multiclass_method(logit) seed(1) num_chains(1) threads(`threads') name(logit) nolog
preserve
use iris_test, clear
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore
```
<!-- R: 3964 -->

In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
class probabilities matter most, and compare it with the default on your own data.

The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
tries a grid of numbers of trees, k and α by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate test
compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report R̂ and the effective sample size of
the number of leaves of every forest and of every class probability at the rows they check.

The grid, with k, the number of trees, the Brier score and the log loss, the best setting first:

```stata
quietly bart_machine_cv class `measures', classification num_trees_cvs(20 50) k_cvs(1 2) k_folds(3) seed(1) num_chains(1) threads(`threads') name(cv_iris) nolog
matrix S = e(cv_stats)
matrix list S, format(%6.3f)
```
<!-- R: 3995 -->

The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

```stata
quietly bart_machine class `measures', classification seed(1) num_chains(1) threads(`threads') name(iris) nolog
pd_plot petallength, values(1.4 4.4 5.81) noplot
```
<!-- R: 4008 -->

And the p-value of the test of the petal width:

```stata
cov_importance_test petalwidth, num_permutations(20) nolog
display "p = " %10.8f r(p)
```
<!-- R: 4021 -->

All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

## Ordinal responses

An ordered response with three or more levels gives a cumulative probit model: level k is observed when cₖ₋₁ < f(x) + ε ≤ cₖ, ε ~ N(0, 1), with c₁ = 0
(the trees carry the location). The latent variables are drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the
logarithms of their gaps with the latent variables integrated out (Cowles 1996). The probit link is the default. `ordinal_link(cloglog)` gives instead
the cumulative complementary log-log model, P(y ≤ k) = 1 - exp(-exp(cₖ - f(x))), as in Alam and Linero (2025): the sampler draws for each row a latent
exponential time with rate λ(x) = e^(-f(x)) between e^(cₖ₋₁) and e^(cₖ), and the trees' leaves are the logarithms of gamma-distributed factors of λ,
so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the 95% intervals
of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the more data there
are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the probabilities
differs more, and increasingly with n.

The option `ordinal` of `bart_machine` fits these models. Here a grade from poor to excellent rises with `x1` (500 rows drawn by R with
`set.seed(3)`). The probabilities of the four levels at a low and a high `x1`:

```stata
import delimited using "`data'/ordinal.csv", clear
generate grade = cond(y == "poor", 1, cond(y == "fair", 2, cond(y == "good", 3, 4)))
quietly bart_machine grade x1 x2, ordinal seed(3) num_chains(1) threads(`threads') name(ordinal) nolog
clear
set obs 2
generate x1 = cond(_n == 1, 0.1, 0.9)
generate x2 = 0.5
predict poor fair good excellent, pr
list poor fair good excellent
```
<!-- R: 4060 -->

The posterior means of the cutpoints, which `get_cutpoints` gives:

```stata
get_cutpoints using cutpoints, replace
import delimited using cutpoints.csv, clear
summarize cutpoint1 cutpoint2 cutpoint3
```
<!-- R: 4075 -->


<!-- smcl: {marker wrappers}{...} -->
# Models built on the fits

bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
all in the C++ engine. In Stata they are [`bart_machine_causal`](help:bart_machine_causal), [`bart_machine_survival`](help:bart_machine_survival),
[`bart_machine_competing_risks`](help:bart_machine_competing_risks) and [`bart_machine_hurdle`](help:bart_machine_hurdle), with `predict` after them;
they take the options of [`bart_machine`](help:bart_machine) (`num_trees()`, `num_samples()`, `seed()`, ...) for every forest, and `num_chains(4)`
stands for R's 4 cores. R draws the data of its examples with its random numbers; the repository has them as CSV files.

## Causal effects

The effects are estimated as Hill (2011) proposed: the response surface f(x, z) is a BART model with the treatment as one more covariate, every unit
is predicted under treatment and under control, and the differences f(xᵢ, 1) - f(xᵢ, 0) of the posterior draws are draws of the individual effects.
Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the
controls (ATC), in `e(estimates)`; they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated
propensity score as a covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A
binary response is fit by classification (`binary`), and the effects are then differences of probabilities.

A binary treatment z whose effect grows with x₂, and a confounder x₁ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):

```stata
import delimited using "`data'/causal.csv", clear
bart_machine_causal y z x1 x2, seed(1) num_chains(4) threads(`threads') name(causal) nolog
display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"
```
<!-- R: 4120 -->

The effect of the treatment is 1 + x₂, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here the same
table:

```stata
matrix list e(estimates), format(%10.7f)
```
<!-- R: 4153 -->

`predict` with `cate` gives the individual effects.

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (`overlap_rule(sd)` or `overlap_rule(chisq)`), and are
left out of the averages with `exclude_flagged`.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here (`nosparse`), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior
can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their
stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so
set `sparse` if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated absent
and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

<!-- smcl:     Average effect  Sparse prior            Bias   RMSE  Coverage   Found -->
<!-- smcl:     --------------------------------------------------------------------- -->
<!-- smcl:     0               off (default)  0.025 (0.005)  0.176     96.4%    3.6% -->
<!-- smcl:                     on             0.016 (0.003)  0.112     99.2%    0.8% -->
<!-- smcl:     0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7% -->
<!-- smcl:                     on            -0.060 (0.006)  0.211     92.4%   51.6% -->
<!-- smcl:     1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0% -->
<!-- smcl:                     on            -0.014 (0.005)  0.177     95.9%   99.8% -->

Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. `check_causal_assumptions` looks at the first two, and says for the third,
which no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average
effect (ATE), and the observed covariates as benchmarks:

```stata
quietly check_causal_assumptions, seed(1) threads(`threads') name(causal) nolog
matrix BALANCE = r(balance)
matrix BALANCE = BALANCE[1..., 3..4]
matrix list BALANCE, format(%12.9f)
```
<!-- R: 4199 -->

```stata
matrix S = r(sensitivity)
display "estimate = " %8.6f S[1,1] "   lower = " %8.6f S[1,2]
display "strength_estimate = " %9.7f S[1,6] "   strength_interval = " %8.6f S[1,7]
```
<!-- R: 4208 -->

```stata
matrix list r(benchmarks), format(%11.8f)
```
<!-- R: 4216 -->

The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of x₁ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07,
below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its
response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and*
change the response by 0.75 standard deviations for each of its own. The observed x₁ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.

## Bayesian causal forests

[`bart_machine_bcf`](help:bart_machine_bcf) fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020), Y = μ(x, π̂) + b(x)Z + ε for a binary
treatment Z, in one Gibbs sampler with two forests. The forest of the effect b(x) has 50 shallow trees (α = 0.25, β = 3), and its leaf updates weight
each row by Z², so only treated rows inform it. The propensity score π̂, estimated by a probit bartMachine unless it is given, is a predictor of μ. In
R the function for causal effects offers it too, as `method = "bcf"`; here it is this function that gives the same results.

On the data of *Causal effects*, f(x, 0) = μ(x) and f(x, 1) = μ(x) + b(x), whose second forest shrinks the effect toward homogeneity. The averages and
the overlap flags are as there:

```stata
import delimited using "`data'/causal.csv", clear
bart_machine_bcf y z x1 x2, seed(1) num_chains(4) threads(`threads') name(bcf) nolog
```
<!-- R: 4252 -->

The second example has the true propensity scores (500 rows drawn by R with `set.seed(5)`). The 0.025, 0.5 and 0.975 quantiles of the draws of the
average effect:

```stata
import delimited using "`data'/bcf.csv", clear
quietly bart_machine_bcf y z x1 x2, propensity(propensity) seed(5) num_chains(1) threads(`threads') name(forest) nolog
preserve
bartmachine_draws using effects, effects replace
import delimited using effects.csv, clear
sort ate
display "0.025 quantile: " %4.2f ate[25] + 0.975 * (ate[26] - ate[25])
display "median:         " %4.2f (ate[500] + ate[501]) / 2
display "0.975 quantile: " %4.2f ate[975] + 0.025 * (ate[976] - ate[975])
restore
```
<!-- R: 4284 -->

`predict, cate` gives the effects at new rows:

```stata
drop if _n > 2
replace x1 = 0.5
replace x2 = cond(_n == 1, 0.1, 0.9)
replace propensity = 0.5
predict effect, cate propensity(propensity)
list x1 x2 effect
```
<!-- R: 4299 -->

The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

## Survival times

Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid t₁ < … < t_K.
Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0 otherwise, and the
grid time as one more covariate. Probit BART of these records models the discrete hazard h(tⱼ | x) = Φ(f(tⱼ, x)) without assuming proportional
hazards, and every posterior draw of f gives one of the survival function S(tⱼ | x) = ∏_(l ≤ j) (1 - h(tₗ | x)).

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times (`num_time_points(20)`), with the time as a covariate. `predict` gives the survival probability at a time of the
grid (`survival(#)`), the median survival time and the restricted mean survival time (RMST) up to a horizon (`rmst_horizon()`) with its credible
interval. The hazard ratio of two sets of rows is [`bart_machine_hazard_ratio`](help:bart_machine_hazard_ratio), and the standard deviation of the
RMST and the interval of the median are given by [`bartmachine_curves`](help:bartmachine_curves).

```stata
capture mkdir "`data'/downloaded"
capture confirm file "`data'/downloaded/lung.csv"
if _rc copy "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv" "`data'/downloaded/lung.csv"
checksum "`data'/downloaded/lung.csv"
assert r(filelen) == 7252 & r(checksum) == 741066387
import delimited using "`data'/downloaded/lung.csv", clear
drop rownames inst phkarno patkarno mealcal wtloss
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
generate died = status == 2
bart_machine_survival time died age sex phecog, num_time_points(20) seed(1) threads(4) name(surv) nolog
matrix list e(times)
preserve
drop if _n > 2
replace age = 62
replace sex = _n
replace phecog = 1
predict s1, survival(1)
predict s2, survival(2)
predict s3, survival(3)
predict s4, survival(4)
predict s5, survival(5)
predict s6, survival(6)
list s1 s2 s3 s4 s5 s6
```
<!-- R: 4325 -->

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time, a time of the grid:

```stata
predict median, median
list median
```
<!-- R: 4340 -->

The restricted mean survival time up to 365 days, the expected days alive in the first year, with its credible interval:

```stata
predict rmst, rmst rmst_horizon(365)
predict rmst_lo rmst_hi, credible rmst_horizon(365)
list rmst rmst_lo rmst_hi
```
<!-- R: 4348 -->

**Checking the predictions.** `check_survival_predictions` predicts every patient out of fold and compares with what happened:

```stata
restore, preserve
check_survival_predictions, seed(1) threads(`threads') noplot nolog
```
<!-- R: 4380 -->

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
cause follows (`predict, incidence(#)`). 400 subjects with two causes whose hazards grow with x₁ and x₂ (drawn by R with `set.seed(2)`), on R's grid
of 15 times:

```stata
restore
import delimited using "`data'/competing_risks.csv", clear
bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog
matrix list e(times)
```
<!-- R: 4419 -->

### Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. The command is [`bart_machine_recurrent`](help:bart_machine_recurrent), whose data are a history of event times per
subject.

## Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y (the log scale is the default) on the rows with y > 0, with mean μ(x) and error variance σ².
Each pair of posterior draws gives a draw of the mean response p(x) exp(μ(x) + σ² / 2) and one from the posterior predictive distribution, which is
zero with probability 1 - p(x) and log-normal otherwise.

500 rows whose response is 0 with a probability that falls with x₁ (drawn by R with `set.seed(4)`), predicted at x₁ = 0.1 and 0.9 with x₂ = 0.5:

```stata
import delimited using "`data'/hurdle.csv", clear
bart_machine_hurdle y x1 x2, seed(1) num_chains(4) threads(`threads') name(hurdle) nolog
drop if _n > 2
replace x1 = cond(_n == 1, 0.1, 0.9)
replace x2 = 0.5
predict yhat, mean
predict ci_lo ci_hi, credible
predict pi_lo pi_hi, prediction
predict pzero, probzero
predict pmean, positive
list yhat ci_lo ci_hi pi_lo pi_hi pzero pmean
```
<!-- R: 4490 -->

`yhat` (`predict` with `mean`) is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero
for both rows. The probability of a zero (`probzero`) falls from 0.745 to 0.192 between the two rows; `positive` gives the mean of the positive part.

## Prior weights, constraints and missing values

The models add columns after the covariates: `treatment` and `propensity_score`, or `time`. A prior vector with a weight per column of the covariates
gives the added columns weight 1. An added column that no group of `interaction_constraints()` names joins every group, so it interacts with every
covariate: by default the treatment effect can vary with the covariates and the hazard with time. A group may also name an added column, which then
belongs to the groups that name it only. Missing values in the covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in
the propensity model and the person-time records too.

The options of the forests apply to every forest of a model: missing values in the covariates (`use_missing_data`, `missing_indicators`), prior
weights (`cov_prior_vec()`) and interaction constraints, which may name the columns that the model adds (here `propensity_score` and `treatment`). 500
rows with a constant effect of 1.5, of which a quarter miss x₂ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the effect
cannot depend on the covariates:

```stata
import delimited using "`data'/wrapper_options.csv", clear
bart_machine_causal y z x1 x2, use_missing_data interaction_constraints(x1 x2 propensity_score, treatment) seed(1) num_chains(4) threads(`threads') name(options) nolog
```
<!-- R: 4533 -->

The individual effects are all the same:

```stata
predict cate, cate
summarize cate
```
<!-- R: 4551 -->

# Calibration and other packages

R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's `calibration-report.md`.

# Interoperability

## Other languages

R's vignette moves the model of *Model persistence across sessions and languages* between languages, through a file of four rows that R writes; that
example is not repeated here. Its other subsections, on other R packages and on AI assistants, concern R alone.

# Discussion

The package brings the engine of the R package to Stata, with the same models, the same numbers and the same files. What R adds on top of the engine
is mostly a few Stata commands, as this page shows. Every function of R's package has a counterpart in the package, under R's name in the style of
Stata; `bindings/LANGUAGES.md` in the repository lists them, and the few things that only R has, such as drawing every tree to a file and the plots of
`check_assumption_independence`.

## Future work

R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and `ROADMAP.md` in the repository has
the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here. R's
package and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for
many classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately (`gpu/README.md` in the
repository); it is off by default, and models are always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version
2.5.0.


# Also see

[bartmachine](help:bartmachine); the theory:
[bartmachine_vignette_theory.md](https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md)
