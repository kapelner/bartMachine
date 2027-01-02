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
date with version 2.4.0). Please cite that article. It has the same sections, data, settings and seeds, with the commands and outputs of the Stata
package `bartmachine`.

Every block of commands below is in the do-file `bartmachine_vignette.do` (`net get bartmachine` copies it), in the order of this page. The output
under a block is what it printed when `stata/tests/vignette_run.py` ran it, and that script compares every number in it with the same number printed
by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the engine is the same, so the numbers are the
same.



Where the package has no counterpart of an R function, this page says so; where a few Stata commands make one, they are shown. Only what needs R
itself is left out: how R's package is installed, and the R packages bartMan and bartXViz.

# Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. BART has done well in many simulations and applications, such as
predicting avalanches on mountain roads (Blattenberger and Fowles 2014), how transcription factors interact with DNA (Zhou and Liu 2008) and the
revenues of movies (Eliashberg, Hui and Zhang 2010). bartMachine was written for R; its engine is in C++, and this package calls the same engine from
Stata, as a plugin. Models are built, and everything computed from them, by the same code as in R: a model with a seed and a number of chains is the
same, bit for bit, in every language. Beside the model itself bartMachine offers credible and prediction intervals, plots for checking convergence,
variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014), informed priors on the predictors, and
missing values handled inside the trees (Kapelner and Bleich 2015).

bartMachine is a fast, easy-to-use machine learning package, rich in plots. It uses as many cores as desired: models are built in parallel, and so are
predictions, cross-validation, variable selection and many other features.

The engine does not depend on any language, and since version 2.3.0 it has a package in fourteen of them, with a C interface for any other. Every
package gives the same models for the same data, settings and seed, and all of them read and write the same model file, so a model fitted in one
language can be used in any other (see *Other languages*). The table lists the registry where each package is or will be published. Until then, each
is installed from its folder of the repository <https://github.com/kapelner/bartMachine>, named after its language. Each package has this vignette on
the website, <https://kapelner.github.io/bartMachine/>.

<!-- smcl:     Language        Package                                Registry -->
<!-- smcl:     -------------------------------------------------------------------------------------------- -->
<!-- smcl:     R               bartMachine                            CRAN -->
<!-- smcl:     Python          bartmachine                            PyPI -->
<!-- smcl:     JavaScript      bartmachine                            npm -->
<!-- smcl:     MATLAB, Octave  bartmachine                            MATLAB File Exchange, Octave Packages -->
<!-- smcl:     Julia           BartMachine                            the General registry -->
<!-- smcl:     Java            io.github.kapelner:bartmachine         Maven Central -->
<!-- smcl:     Ruby            bartmachine                            RubyGems.org -->
<!-- smcl:     C#              BartMachine                            NuGet -->
<!-- smcl:     Rust            bartmachine                            crates.io -->
<!-- smcl:     Go              github.com/kapelner/bartMachine/go/v2  the Go module proxy -->
<!-- smcl:     PHP             kapelner/bartmachine                   Packagist -->
<!-- smcl:     Stata           bartmachine                            GitHub (net install), SSC later -->
<!-- smcl:     Erlang, Elixir  bartmachine                            Hex -->
<!-- smcl:     Swift           BartMachine                            the Swift Package Index -->

[bartmachine](help:bartmachine) describes the commands of the Stata package; it needs Stata 14.1 or later. Run the do-file from the folder `stata` of
a checkout of the repository, which has the data of R's vignette in `../bindings/vignette/data`.



The original article (Kapelner and Bleich 2016) has been cited by about 400 works. Those that used the R package applied it, for instance, to choosing
between psychotherapies for depression (Cohen et al. 2020), dosing warfarin (Steiner et al. 2021), predicting childhood asthma (Ahmadiankalati et al.
2024), gait analysis in children with cerebral palsy (Schwartz et al. 2024), forecasting peak electricity load (Chen et al. 2016), the reliability of
power grids (Dehghani, Zamanian and Shafieezadeh 2021), energy savings in buildings (Touzani et al. 2019), the recovery of forests after fire (Sun et
al. 2021), measuring soil carbon (Goodwin et al. 2022), non-response in surveys (Küfner, Sakshaug and Zins 2022), the success of crowdfunding
campaigns (Blanchard et al. 2023), the effects of contact between ethnic groups (Asimovic, Ditlmann and Samii 2024) and the arrival time of solar
storms (Chen et al. 2025).

*Changes since the original publication* summarizes what is new since then. *Overview of BART* introduces the model, and *How bartMachine works* its
speed, its handling of missing data and its method of variable selection. *Fitting and checking a regression model* fits a model step by step and
checks its assumptions and convergence, and *Understanding a model* explores what the model has learned. *Missing data and variable selection* fits
data with missing values and selects variables, *Priors and interactions* shapes the prior and finds interactions, *Extensions of the model* extends
the model, and *Saving and reproducing* saves and reproduces models. *Features for classification* turns to classification, and *Models built on the
fits* to causal effects, survival, competing risks, recurrent events and responses with many zeros. *Calibration and other packages* introduces other
BART packages and summarizes a study that compares them, and *Interoperability* shows how models move between the languages and how AI assistants can
use the package. We conclude, with our plans, in the *Discussion*.

## Changes since the original publication

The original article describes version 1.2.1 of the R package, whose engine was written in Java. This is what has changed since. The package for Stata
came with version 2.3.0 and has all of it; the file `NEWS.md` of the R package has the full record.

- **A new engine.** Since version 2.0 the engine is written in C++, and needs no other software. Since version 2.1.0 all computation is done in the
  engine, which is why it could be given to other languages. The model is the same: before its random number generator was replaced, the new engine
  reproduced the trees of the old one exactly, on 32 models that cover all settings. The license is MIT.
- **Speed.** The engine has been rewritten for speed and memory (see *Speed improvements and parallelization*); in version 2.2.0 a fit takes half to
  four fifths of the time of version 2.1.0. Every function that builds many models (cross-validation, the permutation tests, variable selection, and
  the averages over replicates) builds them in parallel.
- **Corrected tests.** Version 2.1.0 corrected the omnibus test of all covariates for regression and the linearity test, which had rejected always in
  versions 1.4.2 to 2.0.0, the tests of several covariates, which are now permuted as a unit, the covariate tests for classification, the counts and
  standard errors of the interactions, and, for data with factors, which predictors the interaction constraints apply to.
- **Several chains and convergence diagnostics.** The number of chains does not have to equal the number of cores, and chains can start from trees
  drawn from the prior. The diagnostics report the split R̂, the bulk and tail effective sample sizes (Vehtari et al. 2021) and Geweke's (1992)
  z-scores, and the summary of a model shows its R̂ (see *Multiple chains*).
- **Building in the background.** A build can return at once while the chains run; the model can be followed, stopped early and then used (see
  *Building in the background*). New in version 2.4.0.
- **Reproducibility.** A seed makes a model reproducible on any number of cores and every platform, and also everything that is computed with it, such
  as the folds of cross-validation and the permutations of the tests (see *Reproducibility*).
- **Interaction constraints** restrict which predictors may interact, along the whole path from the root of a tree to a leaf (see *Interaction
  constraints*).
- **New priors and starts.** Since version 2.2.0 the sparse prior learns which predictors to split on (see *Informed prior information on
  covariates*), and k can be drawn along with the trees (see *Model building*); since version 2.3.0 both are defaults, the latter for classification
  with two classes only. Off by default: chains that start from good trees, and splits that separate sets of levels of a factor. Turn both off for the
  models of version 2.2.0.
- **Cross-validation.** The hyperparameters can be searched over ranges instead of trying every point of a grid, and covariate tests can stop early.
  For classification, they are chosen by the out-of-fold Brier score by default, with a new default grid for k. The tree prior's α can be
  cross-validated too. Since version 2.4.0 a drawn k can be compared with fixed ones, models with the sparse prior with models without it, and a
  constant with a varying noise variance, and a regression can be judged by the log predictive density.
- **Sampler options.** Chains can be thinned (see *Multiple chains*), and split values can be drawn from an evenly spaced grid (see *Split values from
  a grid*). The change proposal can alter any split of a tree (see *Sampling to Modify Tree Structure*).
- **Saving models.** Since version 2.3.0 a model is saved to a file, a fraction of the former size, that every language reads (see *Model persistence
  across sessions and languages*).
- **Tree proposals.** Version 1.4.5 corrected the Metropolis-Hastings ratios of the grow and prune steps and the tree prior: the grow step's leaf
  count is now the number of terminal nodes it can split, the probability of proposing a grow at a single root node is 1, and a terminal node that
  cannot be split has prior split probability zero. On a small problem whose posterior over trees can be enumerated, the total variation distance
  between the sampler's draws and the posterior fell from 0.18 to 0.004, and in an exact simulation-based calibration the share of extreme ranks of
  f(x) moved from 0.193 to 0.199 (0.200 expected), removing a small excess spread of the posterior draws.
- **New models (2.3.0; in this package with 2.4.0 at the latest).** More than two classes; models built on the fits for causal effects, survival,
  competing risks, recurrent events and responses with many zeros; a linear part and random intercepts, censored and ordinal responses,
  heteroskedastic BART, Bayesian causal forests, quantiles, errors of any shape and counts.
- **Other languages (2.3.0).** Packages for thirteen languages besides R on the same engine, which read and write the same model file (see *Other
  languages*).
- **Checks of the predictions (2.4.0).** Calibration, simulated against observed responses, regions of systematic error and extrapolation (see
  *Checking the predictions*), the assumptions behind a causal effect (see *Causal effects*) and survival predictions (see *Survival times*).
- **Priors (2.4.0).** The standard deviation of random intercepts has a half-Cauchy prior, which changes the results of all models with them (see *A
  linear part and random intercepts*). `variance_prior_sd()` sets how much the noise of a heteroskedastic model may vary a priori. The model of a
  causal effect can keep the treatment out of the sparse prior (`sparse_covariates_only`, see *Causal effects*).
- **Sampling error (2.4.0).** The summary of a model shows how far the mean prediction is still off because the draws are finite, if there are two
  chains or more (see *Model building*).
- **Exact prediction intervals.** Since version 2.2.0 they are the quantiles of the posterior predictive distribution instead of those of a simulation
  from it (see *Credible intervals and prediction intervals*).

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

The package divides its work among threads at the level of the chains, the predictions and the models of the functions that build many. A model holds
the entire posterior distribution of the tree ensembles, so predictions and everything else about the trees need no new run of the Gibbs sampler, and
it can be saved (see *Model persistence across sessions and languages*). *Calibration and other packages* reports its predictive accuracy on many data
sets.

## Speed improvements and parallelization

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
options of every command that computes decide this:

- `num_chains()`, the number of chains. Each runs its own burn-in of `num_burn_in()` iterations and then draws `num_samples()`/`num_chains()` (rounded
  up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless
  `num_chains` is set.
- `threads()`, the number of threads of the engine (by default the environment variable `BARTMACHINE_THREADS`, or else all processors). It does not
  change any result: with `seed()` and `num_chains()`, a model is the same for every number of threads and on every machine.

A machine that runs several programs with bartMachine at once should give each of them a thread or two. With the default 250 burn-in iterations, 1,000
posterior samples and four chains, each chain draws 500 samples: 250 for its burn-in and 250 that are kept. This has the drawback that the burn-in is
repeated in every chain (which suffers from Amdahl's law), but the chains are independent, so their pooled samples are less correlated, which may
predict better. Prediction and the other features scale with the number of cores without such diminishing returns.

The threads are provided by OpenMP (Dagum and Menon 1998), the standard interface for shared-memory parallelism in C++. Work is split into independent
units: a Gibbs chain when models are built, and a block of records for predictions and intervals. Each thread takes the next unit as soon as it has
finished one, so the cores stay busy even if some units take longer than others. A function that builds many models puts the chains of all of them in
one such queue. All threads read the same copy of the training data, and each chain has its own random number generator, so the results do not depend
on which thread does what. The threads work in slices of about 0.1 seconds, between which the engine checks whether the user has asked to stop. If the
engine was compiled without OpenMP, everything runs on one core with the same results.

A number of computational shortcuts make the sampler fast:

- The unfitted responses of each tree (Equation (4) of *Overview of BART*) need not be computed from all trees: a running vector is updated as the
  Gibbs sampler goes from tree to tree, and the residuals for the draw of σ² come from it too.
- The likelihood ratios are functions of the squared sums of the responses only, and do not need the sum of the squares (see *Sampling to Modify Tree
  Structure*).
- A tree proposal is made on the tree itself and undone if rejected, instead of on a copy. Candidate split values are found from ranks computed once
  per model. The running vectors are updated for one tree and prepared for the next in a single pass over the data, for which each tree stores the
  leaf of every observation in two bytes.
- The inner loops use the vector instructions of the processor, chosen when the program runs, in a way that gives the same results on every processor.
  The engine has its own exponential and logarithm, so that a model with a given seed has the same numbers on every platform.
- The roots of all trees share one list of the records. Folds of cross-validation and permuted predictors derive their ranks from those of the data
  instead of sorting again, and a permutation copies only the columns it permutes. Whether a proposed leaf could be split further is settled by a few
  of its records instead of their list, which makes fits for data with ties (integers, rounded values and the dummies of factors) about twice as fast.
- Prediction passes blocks of 64 records down a tree at a time. Most trees keep their splits from one posterior sample to the next; their records are
  not routed again, and for the posterior mean of a regression model such a run of trees is replaced by one tree with averaged leaf values, so that
  the predictions take a third of the time or less.

With these, a fit of version 2.2.0 takes 0.58 to 0.79 of the time of version 2.1.0 on one core, and 0.12 to 0.47 for data with ties. R keeps the data
of a prediction in memory for the next call, which its option `keep_in_memory` controls; here nothing of the data is kept between predictions, so
there is no such option.

The in-sample statistics of a model are its predictions of the training data ŷ, the residuals e = y - ŷ, the L₁ error ∑ |eᵢ|, the L₂ error ∑ eᵢ²,
the pseudo-R², which is 1 - L₂ / ∑ (yᵢ - ȳ)², and the root mean squared error √(L₂ / n).

[One figure](https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_full4.png) shows, and
[another](https://raw.githubusercontent.com/kapelner/bartMachine/master/R/vignettes/speed_zoomed4.png) for small samples, the time to build a model by
the number of records n, for a linear regression with 20 normal covariates and m = 50 trees. The timings are those of the original article, for
version 1.2.1 in Java on a computer with four cores, and are kept for the record; current versions are considerably faster. The engine no longer needs
the options of that version that they compare (`mem_cache_for_speed` and `run_in_sample`).

The time is approximately linear in n, and largely unaffected by the number of predictors (Chipman, George and McCulloch 2010). In version 1.2.1 four
cores instead of one saved about 30% of it, and leaving out the in-sample statistics about half.

## Missing data in bartMachine

The engine incorporates missing data natively into both model building and prediction (Kapelner and Bleich 2015). Of the ways to do so in tree-based
methods (reviewed by Ding and Simonoff 2010) it uses "Missing Incorporated in Attributes" (MIA; Twala, Jones and Hand 2008), which extends the
splitting rules to (a) also send the missing values to the left or to the right and (b) use missingness itself as a variable to split on. For a
predictor j and a split value x^*ᵢⱼ the rules are:

- If xᵢⱼ is missing, send it to the left; if it is present and xᵢⱼ ≤ x^*ᵢⱼ, send it to the left, otherwise to the right.
- If xᵢⱼ is missing, send it to the right; if it is present and xᵢⱼ ≤ x^*ᵢⱼ, send it to the left, otherwise to the right.
- If xᵢⱼ is missing, send it to the left; if it is present, send it to the right.

These rules are drawn uniformly during the grow and change steps. To split on missingness itself, dummy vectors of length n are made for the p
attributes, M₁, …, Mₚ, which are 1 where the entry is missing and 0 where it is present. The training matrix is augmented with them, which can
increase the number of predictors by up to a factor of 2; but BART's run time increases only negligibly in the number of covariates (Chipman, George
and McCulloch 2010, Section 6), which has been our experience with the augmented matrix too. *Incorporating missing data* below builds such a model.

## Variable selection by permutation

The variable selection of Bleich et al. (2014) suits problems where few of many covariates influence the response. It uses the *variable inclusion
proportions*: the proportion of times each predictor is chosen for a splitting rule among all splitting rules of the model (see *Variable
importance*). First the model's proportions are computed. Then the response is permuted, which breaks its relationship with the covariates, and the
model is built again; its proportions are "null" ones. Repeated many times, this gives a null distribution. Three rules, in the order of their
stringency, select from it:

- **Local**: select a predictor if its proportion exceeds the 1 - α quantile of its own null distribution, the observed proportion counted as one of
  its values.
- **Global SE**: select it if its proportion exceeds a threshold from the mean and the standard deviation of its own null distribution with a
  multiplier shared by all predictors. (Since version 2.2.0 the multiplier comes from null proportions that are standardized as the observed ones are,
  by all other values, so that this rule too selects any useless predictor with probability at most α.)
- **Global Max**: select it if its proportion exceeds the 1 - α quantile of the maximum of the null proportions over all predictors, the observed
  proportion again counted as one of its values.

With B permutations, the local and the global max rule select a proportion if at most α(B + 1) - 1 of the null values are at least as large, e.g., 4
of 100 for α = 0.05. At least 1/α - 1 permutations are therefore needed to select anything, 19 for α = 0.05. Bleich et al. (2014) and versions before
2.1.0 use the quantile of the null values alone, which can select a useless predictor slightly more often than α (Phipson and Smyth 2010).

The global SE rule is a compromise, but behaves more similarly to the global max rule. The best rule depends on how sparse the problem is, which is
often unknown, so cross-validation can choose it. That performs favorably compared to variable selection by the "importance scores" of random forests,
which rely on the loss of out-of-bag accuracy when the values of a predictor are shuffled (Bleich et al. 2014). *Selecting variables* below shows all
of this.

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

The line of the summary after the R̂ of f(x) is the sampling error of the mean prediction: how far, on average over the same 50 rows, the posterior
means are from those of infinitely many such chains, as a squared difference and a share of the variance of y. It is estimated from the variance
between the chains, and falls as chains or draws are added. It is not a sign of convergence, as it does not see what is left of the burn-in.

We recommend 50 trees as a starting point rather than the 200 of Chipman, George and McCulloch (2010): the performance is often similar, and time and
memory are much less. Large values of m do no harm, as the prior shrinks each tree more when there are more of them, but they bring little. For two
classes k is drawn with the trees by default, and for every model the probabilities with which the predictors are chosen for splits are learned from
the data (see *Informed prior information on covariates*). A model that takes long can be built in the background (see *Building in the background*).

**Cross-validation with less work.** With `cv_chain_share` of 1/3, the models that only compare settings have chains of a third of the length, and
only the chosen model gets full chains. `share_models`, when turned off, builds a model for every setting, also for those that differ only in (ν, q).
They are also built where too few of the reweighted draws would count.

**Searches.** A grid grows quickly with the number of hyperparameters. `search` searches the ranges of the values given instead, with a fixed amount
of work: a random search draws settings at random (Bergstra and Bengio 2012), successive halving starts many settings with short chains and keeps the
best third twice (Jamieson and Talwalkar 2016), and Bayesian optimization tries next what a Gaussian process fitted to the errors so far expects to
improve most (Jones, Schonlau and Welch 1998). `search_budget` is the work in settings, by default the size of the grid. In our experiments the
searches did not choose better than the grid within its own ranges, where the noise of the cross-validated error is what limits the choice, but they
did when more was searched.

**Drawing k.** With `sample_k` the variance σ_μ² of the leaf values, which k otherwise fixes, has an inverse gamma prior and is drawn in every Gibbs
iteration (He and Hahn 2023). The prior is conjugate, so given the trees and the values μ₁, …, μ_L of all their L leaves

$$\sigma_\mu^2 \sim \mathrm{InvGamma}\left(3,\, \beta_\mu\right), \qquad \sigma_\mu^2 \mid \mu_1, \ldots, \mu_L \sim \mathrm{InvGamma}\left(3 + \frac{L}{2},\, \beta_\mu + \frac{1}{2} \sum_{j=1}^{L} \mu_j^2\right).$$

Large leaf values thus raise σ_μ², which lowers k. Each draw corresponds to a k, which is 3 / (σ_μ √m) for classification and 0.5 / (σ_μ √m) for
regression, whose response is scaled to a range of 1. For regression β_μ is the variance of that response divided by 2m. For classification it is 18 /
(k² m) with the k given, so that the prior mean of σ_μ² is the variance that this k sets. For two classes a further step moves k and all leaf values
together, as k alone mixes slowly. On real classification data drawing k lowered the Brier score about as much as cross-validating k did, in a few
percent of the time. For regression it made little difference, so it is the default for two classes only.

**More to cross-validate (since version 2.4.0).** `sample_k_cvs` adds a drawn k to the fixed values, and `sparse_cvs` compares models with and without
the sparse prior. Neither is in the default grid: in a study on 31 simulated and real problems (`calibration/cv_grid_study` in the repository), adding
them, or k = 7, lowered the held-out error by at most 0.6% on average, within two standard errors of nothing, for 1.3 to 3.5 times the work. `predict`
and `k_fold_cv` can give the median or the mode of the posterior draws instead of their mean (`summarize_posterior_via()`; *Transforming the
response*).

**The loss.** By default a regression is judged by the out-of-fold RMSE, which sees only the predicted mean. With the log density as `loss_function`
(since version 2.4.0) it is judged by the whole predictive distribution, by the mean log predictive density of the held-out responses. On 29 simulated
and real problems (`calibration/cv_log_density`) this chose models whose held-out density was 5% higher on average, with a standard error as large, so
the RMSE remains the default. Neither loss can see credible intervals for f(x) that are too narrow.

When the responses of new data are known, `bart_predict_for_test_data` gives the predictions and their errors in one call.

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

The residuals are not the noise: BART shrinks them, and they depend on each other. In simulations with normal noise the Shapiro-Wilk test nevertheless
keeps its level, and loses little power against the same test applied to the noise itself, which only a simulation can do (`calibration/normality/` in
the repository). The t-test says nothing about the noise: the residuals of a BART model average almost exactly zero by construction, and it did not
reject once in these 1,400 data sets. The table has the percentage of data sets in which the Shapiro-Wilk test rejected at the 5% level:

<!-- smcl:     Noise                   Residuals, n = 200  Residuals, n = 500  The noise itself, n =  The noise itself, n = -->
<!-- smcl:                                                                     200                    500 -->
<!-- smcl:     ------------------------------------------------------------------------------------------------------------ -->
<!-- smcl:     normal (should be       5.0                 6.0                 4.5                    6.0 -->
<!-- smcl:     about 5%) -->
<!-- smcl:     t, 5 degrees of         69.0                95.0                80.0                   97.0 -->
<!-- smcl:     freedom -->
<!-- smcl:     t, 3 degrees of         95.0                100.0               99.0                   100.0 -->
<!-- smcl:     freedom -->
<!-- smcl:     skewed (chi-squared     100.0               100.0               100.0                  100.0 -->
<!-- smcl:     with 4 degrees of -->
<!-- smcl:     freedom, centered) -->
<!-- smcl:     5% of the records with  92.0                100.0               96.0                   100.0 -->
<!-- smcl:     4 times the sd -->
<!-- smcl:     uniform                 98.0                100.0               100.0                  100.0 -->

The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the noise has variance 1, and the models have one chain. There were 200 data sets with
normal noise and 100 with each other noise. The standard error is at most 1.7 points for normal noise and 4.6 otherwise.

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

Cross-validation can make the choice between one σ² and a varying one (since version 2.4.0): `heteroskedastic_cvs` compares both kinds of models by
their out-of-fold log predictive density. In a study on simulated and real data (`calibration/cv_log_density` in the repository) it took the
heteroskedastic model in every replicate where the noise varied clearly, in 25% where it varied little and in 1% where it was constant, and the 95%
prediction intervals covered 93% of the responses in the third of the rows with the most noise, against 85% with one σ².

The predicted mean can get worse or better. Where a small group of rows has responses far from the rest, the heteroskedastic model can explain them by
a large noise variance instead of a jump of the mean, and then gives them little weight. At the same settings its held-out RMSE was about 20% to 25%
higher on 2 of 10 real data sets and 29% lower on another, so compare the RMSE of both kinds of model when the predicted mean matters. A smaller
`variance_prior_sd()` (since version 2.4.0) can then help. It is the prior standard deviation of log s²(x), 1.5 by default, so that s(x) lies a priori
with a probability of about 95% within a factor of exp(1.5) = 4.5 of the prior estimate of σ; a smaller value pulls s(x) towards a constant. In a
study on 78 problems (`calibration/variance_prior_sd`) the held-out RMSE at 0.75 was 5% lower than at 1.5 on average and 2% lower on the real data
sets, but the 95% prediction intervals covered 92.8% instead of 94% of the responses in the third of the rows with the most noise.

For a positive, right-skewed response, a model of its logarithm is another remedy (see *Transforming the response*). The heteroskedastic model is not
for a response with many equal values, such as many zeros: where all responses of a region are equal, s(x) can shrink to almost 0 there, and new
responses that differ then have practically no density (`calibration/hetero_noise_collapse`). Use a hurdle model (see *Responses with many zeros*), a
model of counts (see *Counts*) or, for few ordered levels, an ordinal model (see *Ordinal responses*).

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

This table has the percentage of data sets in which each test rejected at the 5% level in the study named above:

<!-- smcl:     Structure    Test              Independent,  Independent,  Strong, n =  Strong, n =  Weak, n =  Weak, n = -->
<!-- smcl:                                    n = 200       n = 500       200          500          200        500 -->
<!-- smcl:     --------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     order        durbin_watson     4.5           6.5           100          100          72.6       98.6 -->
<!-- smcl:     order        ljung_box         4.0           5.5           100          100          35.8       83.5 -->
<!-- smcl:     order        bartₒrder         4.5           4.5           99           100          44.5       59.0 -->
<!-- smcl:     groups       groups            4.0           3.5           97           100          32.0       63.3 -->
<!-- smcl:     groups       bart_groups       4.5           3.0           94           100          28.3       55.1 -->
<!-- smcl:     coordinates  moransᵢ           6.5           2.5           100          100          75.1       98.4 -->
<!-- smcl:     coordinates  bart_coordinates  1.5           5.0           98           100          61.8       93.9 -->

Independent noise should give about 5 (200 data sets). Strong dependence (100 data sets) is an autocorrelation of 0.5, an intraclass correlation of
0.2, and a spatial Gaussian process with half of the variance. Weak dependence (1,000 data sets) is 0.2, 0.05 and a fifth of the variance. The
standard error is at most 1.8 points for independent noise, 2.4 for strong and 1.6 for weak dependence. For these designs the first test of each
structure was the most powerful; the BART tests are meant for other shapes too, such as a drift in time, which the designs do not contain.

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
<!-- R: 2290 -->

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
held-out data. In our calibration study (4 chains of the default lengths) the largest R̂ of a fit, over σ², the number of leaves and f(x), had a
median of 1.8 and 1.3 in two collections of real regressions and of 1.15 in binary classification. No value separates good fits from bad ones. Worry
if the predictions you report, or the held-out error, change noticeably with the seed, and then use more chains or more draws. The plot of the draws
of σ² shows their slow descent in the first chain.

Successive draws of a chain are strongly autocorrelated. With `thin(20)`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

```stata
bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog
display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)
```
<!-- R: 1471 -->


R̂ hardly changed (from 1.18 to 1.17), though the tail effective sample size rose from 42 to 69, with the same 1,000 draws (in R's vignette the R̂ of
the number of leaves fell from 1.29 to 1.05): the chains still do not agree, and thinning does not replace a longer burn-in. With `num_warm_start(5)`,
the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values of all predictors (He and Hahn 2023), which can be
a much faster way to a good start.

Chains that all start from stumps could in principle agree and still share the same bias. In our study on the data sets of *Calibration and other
packages*, however, chains started from stumps forgot their start within about 25 iterations, and `dispersed_starts`, used here, neither improved
accuracy nor made non-convergence more visible.

A longer burn-in brings the chains to the posterior, but that posterior need not predict better. On Friedman data with n = 200 and the defaults, σ²
keeps falling for 10,000 to 25,000 iterations and then stays near 0.56, although the true σ² is 1 (eight chains of 200,000 iterations, chain means
0.52 to 0.59). The trees do not grow meanwhile (about 124 leaves in all throughout); they fit more of the noise. This is the posterior of the model,
not a fault of the sampler: the sampler passes an exact check of σ² and of several trees on a small problem, and the R packages dbarts and BART drift
the same way, to a level that depends on the candidate split values (dbarts 0.69 with its grid of 100 cut points and 0.61 with all data values as cut
points, bartMachine 0.67 with `num_cuts()` of 100).

Over 20 such data sets, 20,000 burn-in iterations instead of 250 lowered the mean of σ² from 0.96 to 0.59 and the coverage of 95% prediction intervals
from 0.964 to 0.922 (standard error of the difference 0.005), and made the RMSE of f 2.5% worse. With n = 1,000 the RMSE was 13.5% worse and the
coverage fell from 0.972 to 0.940 (10 data sets; BART on one of them: 18% worse). With n = 200, 200 trees or the more informative prior on σ² of ν =
10 and q = 0.75 made the burn-in matter little (coverage 0.958 and 0.955, and 0.980 and 0.972), but not with n = 1,000 (RMSE 9% and 11% worse). So the
default burn-in of 250 iterations is not raised: a large R̂ of σ² at the default chain lengths is expected, and what to check is the held-out error
and the coverage. The code and results are in the repository, `calibration/sigma_drift/`. Why bartMachine does not find the end of the burn-in by
itself, and what to do instead, is told on [a page for all languages](https://kapelner.github.io/bartMachine/articles/burn-in.html).

Where 250 iterations are far too few, the start from good trees (`num_warm_start(5)`) helped as much as thousands more or beyond that: on a data set
with 1,000 predictors, of which three matter, the RMSE fell from 7.1 to 1.3, against 5.3 with 2,000 burn-in iterations.

Whether a longer burn-in helps on your data, cross-validation can tell. We compare 250, 1,000 and 4,000 burn-in iterations on 1,000 records of ten
predictors, for two responses: the smooth Friedman function, and a function with jumps and little noise. Every value gets the same five folds
(`folds_vec`), in which the rows take turns. The data are simulated by R and read from a file. The errors are out-of-fold RMSEs:

```stata
import delimited using "`data'/burn_in.csv", clear
generate fold = mod(_n - 1, 5) + 1
matrix BURN = J(2, 3, .)
matrix rownames BURN = smooth jumps
matrix colnames BURN = b250 b1000 b4000
foreach i in 1 2 {
    local y : word `i' of smooth jumps
    quietly bart_machine `y' x1-x10, num_chains(4) seed(1) threads(`threads') name(burn) nolog
    foreach j in 1 2 3 {
        local b : word `j' of 250 1000 4000
        quietly k_fold_cv, folds_vec(fold) num_burn_in(`b') num_chains(4) nolog
        matrix BURN[`i', `j'] = r(best_loss)
    }
}
matrix list BURN, format(%5.3f)
```
<!-- R: 1413 -->

For the smooth function, 4,000 iterations were the worst choice; for the one with jumps, 1,000 beat 250. Both results came back with three more seeds.
The small difference between 250 and 1,000 for the smooth function did not: it changed its sign. So trust a difference only if it comes back with
another seed.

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
<!-- R: 1588 -->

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
burn-in made the predictions worse for one function and better for another (the [page on the
burn-in](https://kapelner.github.io/bartMachine/articles/burn-in.html) has these studies). If you stop when R̂ looks good, that is optional stopping:
the R̂ of the stopped model is then too optimistic.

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
<!-- R: 1657 -->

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
<!-- R: 1681 -->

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
<!-- R: 1725 -->

```stata
predict pi_lo pi_hi in 100, prediction
list pi_lo pi_hi in 100
```
<!-- R: 1733 -->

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
<!-- R: 1771 -->

```stata
predict pi_lo pi_hi, prediction
generate covered_y = pi_lo <= y & y <= pi_hi
summarize covered_y
```
<!-- R: 1778 -->

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against y and against the true f(x):

```stata
plot_y_vs_yhat in 1/500, intervals(prediction) outofsample
preserve
replace y = f
plot_y_vs_yhat in 1/500, intervals(credible) outofsample
restore
```
<!-- R: 1785 -->

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 91% of the time for n = 250 and 86% for n = 1,000; with
four chains and the same number of draws, 98% and 97%. In R a model has one chain per core unless `num_chains` is set; in this package one per thread.
Set `num_chains(4)` or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

In the sample, prediction intervals cover too often, since the model was fit to the same responses; that is why new observations are used here.
*Calibration and other packages* reports the coverage over many data sets. One chain explores only part of the posterior, and the larger the data set,
the smaller that part. With one chain, prediction intervals also covered somewhat too little (92% and 94%, against 96% and 97% with four chains).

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
<!-- R: 1874 -->

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. `coverage` tests whether the 90% intervals hold equally for small and for large predictions; the table below the tests has their
coverage in four groups by the size of the prediction. None of the tests finds anything here: the 50%, 80% and 95% intervals of the held-out rows
contain 53.1%, 81.2% and 91.9% of the prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise or nonparametric errors, where a
test of normal residuals does not apply, and for counts. Models of a quantile have no predictive distribution and are refused. We use counts to show a
model that fails. `bart_machine_count` fits Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts
drawn by R with `set.seed(1)` (in `data/counts.csv`), vary more than a Poisson distribution allows:

```stata
preserve
import delimited using "`data'/counts.csv", clear
quietly bart_machine_count y x1 x2, family(negative_binomial) seed(1) threads(4) name(nb) nolog
estimates store nb
quietly check_calibration, seed(1) threads(`threads') name(calibration_nb) nolog
quietly bart_machine_count y x1 x2, seed(1) threads(4) name(poisson) nolog
check_calibration, seed(1) threads(`threads') name(calibration_poisson) nolog
```
<!-- R: 1903 -->

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The last panel has the share of the responses in the 90% interval for each group of predictions, which should be near 90% in
all of them. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor. `coverage` finds this where the noise changes with the size of the prediction; the
tests of *Constant variance* look for it in the predictors too. In a small simulation in R (60 data sets of 300 rows per model;
`calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5% level and found
overdispersed counts always.

### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `check_posterior_predictive` gives:

```stata
check_posterior_predictive, seed(1) threads(`threads') noplot nolog
```
<!-- R: 1969 -->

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
<!-- R: 1989 -->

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
<!-- R: 2011 -->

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
<!-- R: 2042 -->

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
<!-- R: 2075 -->

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule (`type(trees)`; R: `type = "trees"`), a predictor that a tree splits on many times (to
fit a nonlinear effect, say) counts once:

```stata
investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog
matrix list r(importance), format(%5.3f)
```
<!-- R: 2104 -->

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
<!-- R: 2214 -->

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

These tests are roughly analogous to those of least squares: that of one variable to the t-test, that of a set to the partial F-test, and that of all
covariates to the omnibus F-test, without the constraint of linearity. With the ten variables permuted, the median pseudo-R² is still 0.97, against
0.98 without. Their importance is much clearer out of sample, where permuting them raises the RMSE of 10-fold cross-validation by 38% (from 0.122 to
0.169). A p value near 1, as for `width`, is no error: a permuted column is unrelated to the other predictors and so can give the trees more ways to
fit the training data than a predictor that repeats what others say.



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
<!-- R: 2347 -->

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
<!-- R: 2399 -->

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
<!-- R: 2470 -->

The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```stata
local new_features `e(features)'
local new : list new_features - features_complete
display "`new'"
```
<!-- R: 2504 -->

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

```stata
bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog
predict lo hi in 20, credible
list lo hi in 20
```
<!-- R: 2537 -->

```stata
preserve
replace curb_weight = . in 20
replace symboling = . in 20
predict lo_m hi_m in 20, credible
list lo_m hi_m in 20
restore
```
<!-- R: 2545 -->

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
<!-- R: 2575 -->

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to α in every setting. This is a property of the rules, not of their implementation
(the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection, which costs power
for weak effects, so the local rule is the one to use when weak effects matter. Not selected does not mean unimportant: a few strong predictors take
most of the splits and push the others below the cutoffs, however much these matter. To ask whether a predictor matters, use the test of *Does a
variable matter?*.

Which rule is best depends on how sparse the problem is, which is usually unknown. [`var_selection_by_permute_cv`](help:var_selection_by_permute_cv)
(R's `var_selection_by_permute_cv`) chooses the rule by cross-validation on the out-of-sample RMSE (for classification, the number of
misclassifications): in each of 5 folds, every rule selects predictors without the rows of the fold, and a model of 50 trees of those predictors
predicts these rows. The best rule then selects from all rows:

```stata
var_selection_by_permute_cv, nolog
```
<!-- R: 2638 -->

On these data the best approach, as defined by the out-of-sample error, is the local rule. The models on permuted responses are built in parallel and
use the settings of the model and its prior on σ²; with a seed, the selection is reproducible.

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
<!-- R: 2731 -->

```stata
estimates restore informed
predict yhat_i
bart_predict_for_test_data y yhat_i
display "RMSE, informed: " %9.7f r(rmse)
```
<!-- R: 2740 -->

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
<!-- R: 2758 -->

The posterior means of the weights (R's `bart_machine_sparse$fit$split_probs`), the second column of the matrix of `get_var_props_over_chain` with the
option `splitprobs`, single out the five predictors that matter:

```stata
quietly get_var_props_over_chain, splitprobs
matrix W = r(importance)
svmat double W, names(w)
generate feature = "x" + string(_n) if _n <= 100
gsort -w2
list feature w2 in 1/7
```
<!-- R: 2765 -->

By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a numeric
column. With `factor_orders(30)`, every factor with more than two levels is represented by 30 numeric predictors instead, each with the levels in a
random order, so that a split separates two random sets of levels, as in flexBART (Deshpande 2025).

In our experiments the sparse prior lowered the RMSE by a third when 5 of 200 predictors matter, and did no harm when all do. A split on an indicator
separates one level of a factor from all others, which is slow when there are many levels that behave alike; in simulations with 200 levels
`factor_orders(30)` lowered the RMSE by about 40%.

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
<!-- R: 2817 -->

The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂). Which of these
interactions are *significant* is not addressed here.

Damien, Dellaportas, Polson and Stephens (2013) first considered two variables to interact if both appeared in a tree; here they must appear on one
downward path. A variable may interact with itself, for instance when the trees fit a linear effect.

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
<!-- R: 2880 -->

```stata
estimates restore constrained
predict yhat_c
bart_predict_for_test_data y yhat_c
display "RMSE, constrained: " %9.7f r(rmse)
```
<!-- R: 2891 -->

The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.

A predictor may appear in several groups, and a factor stands for all of its indicators. A group for every predictor alone gives a generalized
additive model, ∑ⱼ fⱼ(xⱼ).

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
<!-- R: 2917 -->

```stata
estimates restore grid
predict yhat_g
bart_predict_for_test_data y yhat_g
display "RMSE, grid of 100 cuts: " %9.5f r(rmse)
```
<!-- R: 2933 -->

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
4% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

The grid lowered the average RMSE of these 20 data sets by 23%. Many other implementations of BART use such a grid, usually with 100 cuts. It has few
cuts where the values are dense and many among the extreme values.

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
<!-- R: 2970 -->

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
<!-- R: 2987 -->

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
<!-- R: 3010 -->

`bart_machine_aft_survival` gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is
normal with the draw's mean f(x) and standard deviation σ, so S(t | x) is the mean over the draws of 1 - Φ((log t - f(x))/σ), the median survival time
of a draw is exp(f(x)), and the restricted mean survival time is the area under S (computed by the trapezoid rule on the given times). The
probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

```stata
quietly bart_machine_aft_survival in 1/3, times(5 10 20 40) generate(c)
list c_s1 c_s2 c_s3 c_s4
```
<!-- R: 3042 -->

and the median survival times with their intervals:

```stata
list c_median_estimate c_median_lower c_median_upper
```
<!-- R: 3052 -->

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
<!-- R: 3082 -->

and the prediction intervals there:

```stata
predict pi_lower pi_upper, prediction
list x2 pi_lower pi_upper
```
<!-- R: 3095 -->

The true standard deviations are 0.2, 0.6 and 1.0. The printed summary of such a model gives the smallest, the largest and the median of these
estimates over the training rows in place of an average σ²; the noise of any row is what `predict, sddraws` gives.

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
<!-- R: 3116 -->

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
<!-- R: 3157 -->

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
<!-- R: 3172 -->

**The tests on these data.** The three tests of `check_assumption homoskedasticity` are described, with their error rates, in *Constant variance*. On
the data of the example, all three reject constant variance, the BART test with the smallest p-value that 50 permutations allow:

```stata
restore
estimates restore plain
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog
```
<!-- R: 3195 -->

and with the same predictors and constant noise none does:

```stata
quietly bart_machine y_flat x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain_flat) nolog
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog
```
<!-- R: 3209 -->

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
would only estimate the conditional median. `k_fold_cv` takes the same option, and its errors are on the scale of y too. With `heteroskedastic` as
well, use `summarize_posterior_via(median)` in both functions (since version 2.4.0; `mode` is the third choice): the posterior mean of exp(f(x) +
s²(x) / 2) does not exist then, as the posterior of s²(x) has a heavy tail, and a few extreme draws can make their average far too large. A warning
says at how many rows they do.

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
<!-- R: 3287 -->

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
<!-- R: 3311 -->

About 8.7% of the responses are below the lower end and 7.9% above the upper one instead of 5%, so the interval contains 83% of them, not 90%. With
500 rows, two quantiles this far out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond
it, here the upper one, is uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a
device and not a model of the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the
repository) the 95% intervals of the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so
their predictions can cross. `k_fold_cv` reports the check loss, by which settings can be compared; the default of k is 5 for these models.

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
<!-- R: 3337 -->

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
<!-- R: 3355 -->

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
<!-- R: 3384 -->

```stata
bartmachine_draws using kappa, dispersion replace
import delimited using kappa.csv, clear
sort dispersion
display "0.025 quantile: " %4.2f dispersion[25] + 0.975 * (dispersion[26] - dispersion[25])
display "median:         " %4.2f (dispersion[500] + dispersion[501]) / 2
display "0.975 quantile: " %4.2f dispersion[975] + 0.025 * (dispersion[976] - dispersion[975])
```
<!-- R: 3400 -->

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
<!-- R: 3427 -->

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
<!-- R: 3465 -->

```stata
checksum "`model'"
display "size of the file: " %8.5f r(filelen) / 1e6 " MB"
count if yhat_demo != yhat_fit in 1/4
```
<!-- R: 3542 -->

The commands that fit models again (`k_fold_cv`, `cov_importance_test`, ...) take the data in memory, so they work with a model that was loaded, given
the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does not have is the record of its sampler (the
burn-in and the acceptance of the proposals).

## Backwards compatibility

Models of R's package from before version 2.0 were Java objects, which no current version can read. They can be converted without fitting them again.
Export the model in version 1.4.5 of R's package, the last one with the Java engine. Then import the file in the current version for R, and save it as
a model file, which `bart_machine_load` reads here:

<!-- smcl:     # in an R library with bartMachine 1.4.5 (needs Java) -->
<!-- smcl:     bart_machine <- readRDS("old_model.rds") -->
<!-- smcl:     bart_machine_export(bart_machine, "portable.rds") -->
<!-- smcl:      -->
<!-- smcl:     # in the current bartMachine for R (no Java) -->
<!-- smcl:     bart_machine_save(bart_machine_import("portable.rds"), "old_model.bart") -->

For a regression and a classification model with a factor and missing values, the predictions, probabilities and credible intervals after the
conversion were exactly those of version 1.4.5. The model must have been built with `serialize = TRUE`; otherwise its trees were never in the saved
file, and it has to be rebuilt. Version 1.4.5 also reads the models saved by versions 1.3.4 to 1.4.4. It needs Java 21 or later, and is on GitHub, not
on CRAN: `remotes::install_github("kapelner/bartMachine", ref = "v1.4.5", subdir = "bartMachine")`.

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
<!-- R: 3626 -->

The seed also decides every random step of the commands that use it: the folds of `k_fold_cv`, the permutations of `cov_importance_test` and
`var_selection_by_permute`, and the models of `investigate_var_importance` and `interaction_investigator`. Calling one of them twice gives the same
result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.


Without a number of chains a model has a chain per thread, so a seeded result is then reproducible for a given number of threads but differs between
numbers of threads. Results for a given seed can differ between versions, as some changed how random numbers are drawn; since version 2.2.0 a model
with a given seed is the same on every platform.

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
<!-- R: 3678 -->

With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. `bart_predict_for_test_data` makes the same counts of other predictions (the out-of-fold ones below):

```stata
estimates restore pima
bart_machine
```
<!-- R: 3689 -->

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels (`prob_rule_class(0.7)`):

```stata
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog
estimates store pima07
bart_machine, prob_rule_class(0.7)
```
<!-- R: 3758 -->

This lowers the error for "Yes" to 11%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits the
problem. Out-of-sample statistics, from 10-fold cross-validation:

```stata
estimates restore pima07
k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog
bart_predict_for_test_data diabetes oofp1, classification positive(1)
matrix list r(counts)
```
<!-- R: 3790 -->

```stata
display "brier_score = " %9.7f r(brier_score)
display "log_loss = " %9.7f r(log_loss)
```
<!-- R: 3800 -->

Probabilities of "No" and class labels:

```stata
estimates restore pima
predict pr in 1/2
predict c in 1/2, class
label values c diabetes
list pr c in 1/2
```
<!-- R: 3821 -->

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

```stata
cov_importance_test age, nolog
bartmachine_graph cov_importance_test
```
<!-- R: 3850 -->

Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in `age`, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:

```stata
pd_plot glu
```
<!-- R: 3872 -->

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

```stata
predict lo hi in 1/2, credible
list lo hi in 1/2
```
<!-- R: 3898 -->

Whether the probabilities mean what they say is checked by [`check_calibration`](help:check_calibration) (see *Calibration* above). For classification
it compares the predicted probability of the target level with its observed share:

```stata
check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog
```
<!-- R: 3917 -->

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

**More about these models.** The log loss or the misclassification rate can choose the hyperparameters instead of the Brier score (`loss_function`).
The misclassification rate ignores how good the predicted probabilities are and, rounded to three decimals, often ties across the grid. With a fixed k
the grid for k is {0.5, 1, 2}: a smaller k shrinks the probabilities less toward the middle, and in our benchmarks this grid lowered the Brier score
on held-out data by up to 16%. Before the threshold was raised, 34.9% of the true "Yes" were predicted as "No"; with 0.7 it is 11.0%.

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
<!-- R: 3966 -->

and the share of misclassified test rows, the multiclass Brier score and the log loss:

```stata
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore
```
<!-- R: 3980 -->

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
<!-- R: 4015 -->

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
<!-- R: 4046 -->

The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

```stata
quietly bart_machine class `measures', classification seed(1) num_chains(1) threads(`threads') name(iris) nolog
pd_plot petallength, values(1.4 4.4 5.81) noplot
```
<!-- R: 4059 -->

And the p-value of the test of the petal width:

```stata
cov_importance_test petalwidth, num_permutations(20) nolog
display "p = " %10.8f r(p)
```
<!-- R: 4072 -->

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
<!-- R: 4111 -->

The posterior means of the cutpoints, which `get_cutpoints` gives:

```stata
get_cutpoints using cutpoints, replace
import delimited using cutpoints.csv, clear
summarize cutpoint1 cutpoint2 cutpoint3
```
<!-- R: 4126 -->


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
<!-- R: 4171 -->

The effect of the treatment is 1 + x₂, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here the same
table:

```stata
matrix list e(estimates), format(%10.7f)
```
<!-- R: 4204 -->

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

Since version 2.4.0 there is a middle way for observational studies with many covariates of which few matter: with `sparse_covariates_only` the sparse
prior is used for the covariates, while the treatment and the propensity score keep a fixed share of the splits. In simulations with a numeric
response this lowered the RMSE of the average effect by 5 to 7% with 5 and 20 covariates and by about 20% with 100, at a similar coverage. It gained
little in randomized trials with few covariates, next to nothing for binary responses, and nothing where half of the covariates matter, so it is off
by default.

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
<!-- R: 4250 -->

```stata
matrix S = r(sensitivity)
display "estimate = " %8.6f S[1,1] "   lower = " %8.6f S[1,2]
display "strength_estimate = " %9.7f S[1,6] "   strength_interval = " %8.6f S[1,7]
```
<!-- R: 4259 -->

```stata
matrix list r(benchmarks), format(%11.8f)
```
<!-- R: 4267 -->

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
<!-- R: 4303 -->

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
```
<!-- R: 4335 -->

`predict, cate` gives the effects at new rows:

```stata
restore
drop if _n > 2
replace x1 = 0.5
replace x2 = cond(_n == 1, 0.1, 0.9)
replace propensity = 0.5
predict effect, cate propensity(propensity)
list x1 x2 effect
```
<!-- R: 4350 -->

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
interval. [`bartmachine_curves`](help:bartmachine_curves) gives all of these at once, with the interval of the median and the standard deviation of
the RMST.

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
<!-- R: 4376 -->

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

```stata
bartmachine_curves, generate(c) rmst_horizon(365)
list c_median_estimate c_median_lower c_median_upper
```
<!-- R: 4391 -->

The restricted mean survival time up to 365 days, the expected days alive in the first year:

```stata
list c_rmst_mean c_rmst_sd c_rmst_lower c_rmst_upper
```
<!-- R: 4399 -->

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last row). [`bart_machine_hazard_ratio`](help:bart_machine_hazard_ratio) gives it; here every patient is in the data once
as a man and once as a woman:

```stata
restore, preserve
expand 2, generate(woman)
replace sex = 1 + woman
bart_machine_hazard_ratio if !missing(woman), over(woman)
```
<!-- R: 4418 -->

Women die at about two thirds of the rate of men.

**Checking the predictions.** `check_survival_predictions` predicts every patient out of fold and compares with what happened:

```stata
restore, preserve
check_survival_predictions, seed(1) threads(`threads') noplot nolog
```
<!-- R: 4431 -->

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
cause follows (`predict, incidence(#)`, or `bartmachine_curves` for all times and causes). 400 subjects with two causes whose hazards grow with x₁ and
x₂ (drawn by R with `set.seed(2)`), on R's grid of 15 times; we list the incidences at the 5th, 10th and 15th:

```stata
restore
import delimited using "`data'/competing_risks.csv", clear
bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog
matrix list e(times)
drop if _n > 2
replace x1 = cond(_n == 1, 0.9, 0.1)
replace x2 = cond(_n == 1, 0.1, 0.9)
bartmachine_curves, generate(r)
list r_i1_5 r_i1_10 r_i1_15
list r_i2_5 r_i2_10 r_i2_15
```
<!-- R: 4470 -->

### Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. `predict` gives its running sum over the records of a subject up to the end of its follow-up, the expected number of its
events given the history.

200 subjects followed for 20 to 60 days, with events whose daily probability grows with x (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The data of [`bart_machine_recurrent`](help:bart_machine_recurrent) are as in Stata's multiple-record survival data:
an observation for each event of a subject, and one for the end of its follow-up. The model is a probit model of the intensity on the person-days,
with the time, the number of earlier events and the time since the last as covariates; the expected numbers of events of the first three subjects
follow (`predict` has no option for their posterior standard deviations, which R's table shows too; [`bartmachine_records`](help:bartmachine_records)
writes the intensities at every record to a file):

```stata
import delimited using "`data'/recurrent.csv", clear
generate subject = _n
generate time = end_time
generate event = 0
tempfile ends
save "`ends'"
import delimited using "`data'/recurrent_events.csv", clear
generate event = 1
append using "`ends'"
bysort subject (event): replace x = x[1]
bysort subject (event): generate observed = _N - 1
bart_machine_recurrent time event x, id(subject) seed(1) num_chains(4) threads(`threads') name(recurrent) nolog
predict expected
predict lower upper, credible
drop if event == 1
list x end_time observed expected lower upper in 1/3
```
<!-- R: 4507 -->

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
<!-- R: 4541 -->

`yhat` (`predict` with `mean`) is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero
for both rows. The probability of a zero (`probzero`) falls from 0.745 to 0.192 between the two rows; `positive` gives the mean of the positive part.

The prediction interval of a new response starts at zero for both rows, which have a zero with probability 0.745 and 0.192.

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
<!-- R: 4584 -->

The individual effects are all the same:

```stata
predict cate, cate
summarize cate
```
<!-- R: 4602 -->

# Calibration and other packages

A Bayesian model should be accurate and its intervals should cover at their stated rate. The `calibration` folder of the package's `git` repository
holds a study that checks both and compares bartMachine with other packages. This section introduces those packages and the design of the study, and
reports its results for version 2.3.0, together with those of smaller studies of the sampler, the tests and the other models.

## The packages compared

The study fits five other general-purpose R packages that implement the model of Chipman, George, and McCulloch (2010):

- BayesTree (Chipman and McCulloch 2016) is the original implementation, by the authors of the method. It does not keep the trees, so the test data
  must be given when the model is built.

- BART (Sparapani, Spanbauer, and McCulloch 2021) covers continuous, binary, categorical and time-to-event outcomes.

- dbarts (Dorie, Chipman, and McCulloch 2026) has a fast C++ sampler that can be updated from R and so embedded in larger Bayesian models.

- stochtree (Herren et al. 2026) supports supervised learning and causal inference, and can start its chains with the fast "grow-from-root" algorithm
  of XBART (He, Yalov, and Hahn 2019).

- flexBART (Deshpande et al. 2026) splits on sets of levels of a categorical predictor instead of on dummy variables (Deshpande 2025).

Packages that fit a different model, such as soft trees, are not part of the study. Linear regression and the random forests of randomForest (Liaw and
Wiener 2002) and ranger (Wright and Ziegler 2017) serve as references from outside BART. The models of *Models built on the fits* and the additions to
the sampler are compared with the functions of BART, dbarts and stochtree for the same models and, for causal effects, with bartCause, which builds on
dbarts, and the causal forests of grf.

Of the other languages for which bartMachine has a package (*Other languages*), we found maintained and released BART packages with an engine of their
own only in Python. Two of them are compared with bartmachine, the Python package of bartMachine:

- bartz (Petrillo 2024) fits the same model with JAX, which compiles it for the processor or for a GPU. The depth of its trees is limited, by default
  to 5.

- pymc-bart (Quiroga et al. 2022) makes BART a component of models written in PyMC, with any likelihood. It samples the trees by particle Gibbs.

## Design

Every BART package used 200 trees and four chains of 250 burn-in iterations and 250 kept draws. bartMachine was fit twice: at its other defaults,
which is what a user gets (and which for binary classification keep 1,500 draws instead of 1,000), and with the model that the other packages fit
(`sparse = FALSE, sample_k = FALSE`). Only the second fit is compared with them, and their priors were set to those of bartMachine wherever an
argument allows it, so that the comparison is of implementations. (Small differences remain, such as the candidate split values and the smallest leaf
that BART allows.) The data were:

- **Simulations** with a known f: the Friedman function (also with correlated predictors, many noise predictors, noise whose variance changes with a
  predictor, and heavy-tailed noise), and linear, step and sparse functions, for n = 250 and n = 1,000. There are versions for regression and for
  balanced and imbalanced classification. bartMachine at its defaults was fit to 100 replicates of each setting, and the other BART packages and the
  matched bartMachine to the first 10 of them. The other models have simulations of their own (*The other models*).

- **Real data**, by 10-fold cross-validation: 28 data sets of the repository, the 35 regression tasks of OpenML-CTR23 (Fischer et al. 2023) and 57
  binary classification tasks of PMLB (Olson et al. 2017). The other BART packages were run on the 28 repository data sets only, on 16 of them for
  three or five of the ten folds.

## Results

Unless another source is named, the numbers of this section are from the runs of December 23, 2026 with a development version of 2.3.0 (commit
`a5c75b0`) on GitHub's Linux machines with four cores. Two earlier runs (commits `ee7013c` and `ab89ff4`) gave the same regression, multiclass and
other models' results. Those of `bart_machine_causal` are of December 24 (commit `98d11ae`), with its new default. Every fit of the study keeps 1,000
draws, except that bartMachine at its defaults keeps 1,500 for two classes, as a user gets. With 1,000, as in the earlier runs, these models were as
accurate, but had fewer effective draws.

In the tables, "repository" is the 28 data sets of the package's repository, a number in parentheses is a standard error, and the coverage is that of
95% intervals, in percent. The "former defaults" are those of version 2.2.0 (`sparse = FALSE, sample_k = FALSE`).

### Regression

**Interval coverage.** Prediction intervals cover at their stated rate, in the simulations and on real data, and credible intervals are conservative
(Table 1; but see the warning about one chain in *Credible intervals and prediction intervals*). The coverage is an average over x. When the variance
of the noise is not constant, a single σ² cannot be right everywhere: the intervals are too wide where the noise is low and too narrow where it is
high, although the average looks fine. `heteroskedastic = TRUE` repairs this (Table 10).

<!-- smcl:                    Sets  Prediction  Prediction  Credible  Credible   Convergence  Convergence  Convergence -->
<!-- smcl:                          Median      Range       Median    Range      R̂            ESS          R̂ ≤ 1.1 -->
<!-- smcl:     ------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     Regression, simulations -->
<!-- smcl:     assumptions    6     94.8        94.5–97.9   98.7      97.2–99.8  1.04         92           14 -->
<!-- smcl:     hold, n = 250 -->
<!-- smcl:     assumptions    6     95.1        94.5–95.7   98.9      98.5–99.6  1.16         20           0 -->
<!-- smcl:     hold, n = -->
<!-- smcl:     1,000 -->
<!-- smcl:     heavy-tailed   2     95.3        95.3–95.3   98.4      98.3–98.6  1.12         45           0 -->
<!-- smcl:     noise -->
<!-- smcl:     unequal        1     93.1                    98.5                 1.16         20           0 -->
<!-- smcl:     variance, n = -->
<!-- smcl:     1,000 -->
<!-- smcl:     – least noisy  1     99.9 -->
<!-- smcl:     third -->
<!-- smcl:     – middle       1     95.1 -->
<!-- smcl:     noisy third -->
<!-- smcl:     – most noisy   1     84.4 -->
<!-- smcl:     third -->
<!-- smcl:     Regression, real data -->
<!-- smcl:     repository     21    94.5        91.4–99.0                        1.06         59           21 -->
<!-- smcl:     OpenML-CTR23   35    94.7        89.3–99.3                        1.23         14           6 -->
<!-- smcl:     Two classes, simulations -->
<!-- smcl:     balanced       16                            98.5      96.8–99.9  1.02         281          68 -->
<!-- smcl:     about 7%       16                            98.3      97.5–99.5  1.03         199          69 -->
<!-- smcl:     positives -->
<!-- smcl:     Two classes, real data -->
<!-- smcl:     repository     7                                                  1.19         19           14 -->
<!-- smcl:     PMLB           57                                                 1.03         122          42 -->

**Table 1.** Coverage of the 95% prediction intervals of y and credible intervals of f(x) or P(Y = 1 | x), in percent, and convergence, of bartMachine
at its defaults with 200 trees. "Sets" are settings of the simulations, with 100 data sets each, or real data sets, with 10 folds each; the median and
the range are over them. The thirds are those of the test data by the size of the noise. R̂ and ESS (effective draws, of 1,000 for regression and
1,500 for two classes) are medians for f(x); the last column is the percentage of fits whose largest R̂, over f(x), σ² and the number of leaves, is at
most 1.1. The standard error of the coverage in one setting is at most 0.4 points, and in one real data set at most 2.3.

**Accuracy against other BART packages.** With the same model and matched priors the packages are close (Table 2). In the simulations flexBART was
slightly but consistently more accurate than bartMachine, and on the median real data set bartMachine was slightly more accurate than each of the
others. (The 21 sets come from 15 sources; over these, only the difference from BART is clearly more than noise.) The small `cpu` data set, whose
predictors are heavy-tailed, stands apart: there only BART did worse than bartMachine. Split values from a grid (`num_cuts`, *Split values from a
grid*) are worth trying on such data. Follow-up experiments (Table 3) point to the prior of the split values, a part of the model that the settings do
not match. flexBART also allows splits that leave one side without records, which makes its trees effectively smaller; without such splits its
advantage in the simulations with 10 predictors disappeared. On six of the real data sets, all five packages were about as accurate as bartMachine
once their split values were spread evenly over the ranks of the data, as bartMachine's are, instead of over the range of the predictor. Neither prior
is better in general: on six other real sources bartMachine had no clear advantage over flexBART or dbarts. The simulated predictors are uniform, so
there the two are nearly the same. When we made them skewed, bartMachine's error was 9% below dbarts's if f varied evenly over the ranks of the
predictors, and 9% above it if f varied evenly over their range.

<!-- smcl:                                     bartMachine  BayesTree  BART      dbarts    stochtree  flexBART -->
<!-- smcl:     ----------------------------------------------------------------------------------------------- -->
<!-- smcl:     RMSE of bartMachine divided by the package's (below 1: bartMachine is better) -->
<!-- smcl:     16 simulations                               1.00       1.01      1.00      1.01       1.03 -->
<!-- smcl:     – bartMachine better                         8 of 16    6 of 16   8 of 16   4 of 16    3 of 16 -->
<!-- smcl:     21 real data sets                            0.98       0.98      0.99      0.98       0.99 -->
<!-- smcl:     – bartMachine better                         15 of 21   19 of 21  14 of 21  15 of 21   15 of 21 -->
<!-- smcl:     – cpu data, n = 209                          2.45       0.64      1.32      1.66       1.39 -->
<!-- smcl:     Each package -->
<!-- smcl:     Coverage of f, credible         98.4%        98.0%      97.6%     98.0%     98.0%      98.2% -->
<!-- smcl:     Coverage of y, prediction       94.7%        95.0%      94.8%     94.9%     95.0%      95.2% -->
<!-- smcl:     R̂ of σ², simulations            1.22         1.18       1.19      1.20      1.22       1.20 -->
<!-- smcl:     R̂ of f(x), simulations          1.20         1.19       1.23      1.20      1.26       1.23 -->
<!-- smcl:     Seconds per fit, n = 1,000      0.5          54.5       14.1      1.0       14.6       4.8 -->
<!-- smcl:     – bartMachine: % faster                      99%        97%       53%       97%        90% -->
<!-- smcl:     CPU seconds per fit, n = 1,000  1.6          54.5       14.1      3.7       55.7       4.8 -->
<!-- smcl:     – bartMachine: % faster                      97%        89%       57%       97%        67% -->
<!-- smcl:     Effective draws per CPU second  8.3          0.2        0.9       3.9       0.2        2.7 -->
<!-- smcl:     Peak memory in MB, n = 1,000    44           79         59        127       308        82 -->
<!-- smcl:     – bartMachine: % less RAM used               45%        25%       65%       86%        46% -->

**Table 2.** Regression: bartMachine and five other BART packages with the same model and matched settings (for bartMachine:
`sparse = FALSE, sample_k = FALSE`). The error ratios are medians over the settings or data sets, and for `cpu` the mean over five folds. RMSE is
against the true f in the simulations (10 data sets per setting) and out-of-sample on the real data (3 to 10 folds). Coverage, times, effective draws
of f(x) and memory are medians over the well-specified regression simulations (the last four with n = 1,000), and R̂ is the median over the fits of
all regression simulations; the intervals are at 95%. The chains of BayesTree and BART were run one after another, so compare their CPU seconds, which
add up all threads. "% faster" and "% less RAM used" are how much less time or memory bartMachine took, in percent of the package's.

<!-- smcl:     RMSE of bartMachine divided by that of        14 simulations  6 real data sets -->
<!-- smcl:     ------------------------------------------------------------------------------ -->
<!-- smcl:     flexBART                                      1.038 (0.004)   0.986 (0.006) -->
<!-- smcl:     – without padding of the range                1.007 (0.005)   0.988 (0.004) -->
<!-- smcl:     – splits between the node's data values only  1.001 (0.003)   1.003 (0.004) -->
<!-- smcl:     – predictors replaced by ranks                                0.998 (0.001) -->
<!-- smcl:     dbarts                                                        0.981 (0.008) -->
<!-- smcl:     – predictors replaced by ranks                                1.000 (0.002) -->

**Table 3.** Follow-up experiments on the split values: geometric means of RMSE ratios over the regression simulations with 10 predictors (10 new data
sets each) and over six real data sets without `cpu` (two repeats of five-fold cross-validation), with standard errors over settings or data sets.

**The defaults and other methods.** At its own defaults bartMachine is more accurate than Table 2 shows, because the sparse prior (*Informed prior
information on covariates*) ignores useless predictors: it beat the former defaults in every simulation, by most with 300 predictors (Table 4). (BART
offers a sparse prior too; it was not run.) It beat random forests in every simulation and on most of the OpenML-CTR23 tasks, but was only level with
randomForest on the repository data. It lost to randomForest by most on `forest_fires`, whose response is skewed and about half zeros, and on
`treemodel_high_p`, with as many predictors as records. Where f is linear, least squares is far better and should be used. The built-in handling of
missing values is about as good as mean imputation or better, and best where large responses made values more likely to be missing (*Incorporating
missing data*).

<!-- smcl:                             Data                         Sets  Median  Smallest  Largest  Below 1 -->
<!-- smcl:     ---------------------------------------------------------------------------------------------- -->
<!-- smcl:     bartMachine at its defaults, divided by -->
<!-- smcl:     randomForest            simulations                  16    0.40    0.21      0.88     16 of 16 -->
<!-- smcl:                             OpenML-CTR23                 35    0.91    0.16      1.34     25 of 35 -->
<!-- smcl:                             repository                   21    1.00    0.57      1.30     10 of 21 -->
<!-- smcl:     ranger                  simulations                  16    0.40    0.13      0.88     16 of 16 -->
<!-- smcl:                             OpenML-CTR23                 35    0.88    0.10      1.41     25 of 35 -->
<!-- smcl:                             repository                   21    0.97    0.25      1.09     14 of 21 -->
<!-- smcl:     least squares           simulations, nonlinear f     13    0.26    0.09      0.42     13 of 13 -->
<!-- smcl:                             simulations, linear f        2     2.77    2.19      3.35     0 of 2 -->
<!-- smcl:                             OpenML-CTR23                 35    0.71    0.06      1.54     31 of 35 -->
<!-- smcl:                             repository                   19    0.76    0.22      0.95     19 of 19 -->
<!-- smcl:     former defaults         simulations, 10 predictors   14    0.90    0.80      0.93     14 of 14 -->
<!-- smcl:                             simulations, 300 predictors  2     0.47    0.38      0.55     2 of 2 -->
<!-- smcl:     former defaults, tuned  simulations                  16    0.98    0.38      1.25     10 of 16 -->
<!-- smcl:     Former defaults tuned by bartMachineCV, divided by the same untuned -->
<!-- smcl:                             simulations                  16    0.93    0.68      1.02     13 of 16 -->
<!-- smcl:                             repository                   21    1.00    0.96      1.19     7 of 21 -->
<!-- smcl:     Built-in handling of missing values, divided by mean imputation -->
<!-- smcl:                             repository                   9     0.98    0.91      1.02     6 of 9 -->

**Table 4.** Regression: ratios of RMSEs (below 1: the first is better). The ratio of a simulated setting or a real data set is the mean over its data
sets or folds; the table shows the median, the smallest and the largest of these ratios, and in how many settings or data sets it was below 1.
Simulations: 100 data sets per setting against random forests and least squares, 10 against the former defaults.

### Classification

**Two classes.** The intervals of the probabilities are conservative in balanced and in imbalanced problems (Table 1). With the same model and matched
settings the BART packages are as close as in regression (Table 5), although on the `ionosphere` data bartMachine had the highest Brier score of the
six packages; it is the largest ratio of the repository data for each of them. At its defaults bartMachine beat the probability forest of ranger in
every simulation and on most real data sets. On two PMLB tasks it was no better than predicting the share of each class. The new defaults had a lower
Brier score than the former ones on `ionosphere` and the four letter recognition tasks of the repository, and a higher one on `breastcancer` and
`pima_tr2`, by differences within the noise. In the simulations they made little difference; the largest gains came with few useful predictors and
balanced classes.

<!-- smcl:                             Data                     Sets  Median  Smallest  Largest  Below 1 -->
<!-- smcl:     ------------------------------------------------------------------------------------------ -->
<!-- smcl:     bartMachine with the model of the other packages, divided by -->
<!-- smcl:     BayesTree               simulations              32    1.00    1.00      1.00     15 of 32 -->
<!-- smcl:                             repository               7     1.00    0.98      1.11     4 of 7 -->
<!-- smcl:     BART                    simulations              32    1.00    1.00      1.01     14 of 32 -->
<!-- smcl:                             repository               7     1.00    0.96      1.08     5 of 7 -->
<!-- smcl:     dbarts                  simulations              32    1.00    1.00      1.00     20 of 32 -->
<!-- smcl:                             repository               7     0.99    0.98      1.11     6 of 7 -->
<!-- smcl:     stochtree               simulations              32    1.00    0.98      1.00     16 of 32 -->
<!-- smcl:                             repository               7     0.97    0.95      1.09     4 of 7 -->
<!-- smcl:     flexBART                simulations              32    1.00    0.99      1.01     19 of 32 -->
<!-- smcl:                             repository               7     0.99    0.97      1.09     4 of 7 -->
<!-- smcl:     bartMachine at its defaults, divided by -->
<!-- smcl:     ranger                  simulations, balanced    16    0.94    0.75      0.98     16 of 16 -->
<!-- smcl:                             simulations, imbalanced  16    0.95    0.89      0.98     16 of 16 -->
<!-- smcl:                             PMLB                     57    0.93    0.00      1.31     50 of 57 -->
<!-- smcl:                             repository               7     0.91    0.76      1.09     6 of 7 -->
<!-- smcl:     share of each class     PMLB                     57    0.43    0.00      1.03     55 of 57 -->
<!-- smcl:                             repository               7     0.22    0.11      0.71     7 of 7 -->
<!-- smcl:     former defaults         simulations, balanced    16    0.99    0.92      1.00     16 of 16 -->
<!-- smcl:                             simulations, imbalanced  16    0.99    0.98      1.00     14 of 16 -->
<!-- smcl:                             repository               7     0.81    0.62      1.05     5 of 7 -->
<!-- smcl:     former defaults, tuned  simulations              32    0.99    0.94      1.00     31 of 32 -->
<!-- smcl:                             repository               7     0.98    0.85      1.06     4 of 7 -->
<!-- smcl:     Former defaults tuned by bartMachineCV, divided by the same untuned -->
<!-- smcl:                             simulations              32    1.00    0.97      1.03     4 of 32 -->
<!-- smcl:                             repository               7     0.79    0.63      1.00     6 of 7 -->

**Table 5.** Classification with two classes: ratios of Brier scores (below 1: the first is better), with the settings of Table 2. The ratio of a
simulated setting or a real data set is that of the mean scores over its data sets or folds; the table shows the median, the smallest and the largest
of these ratios, and in how many settings or data sets it was below 1. Simulations: 100 data sets per setting against ranger, 10 otherwise.

**More than two classes.** No method of *More than two classes* is best everywhere, and random forests are often better on real data (Table 6). In the
simulations every method beat ranger, by little, and the intervals of the class probabilities were conservative. On the real data the default,
`"probit_independent"`, beat ranger only on `waveform` and `digit_rec`, and lost by most on `glass`, `wine_red` and the 26 letters. It is also the
slowest method; `"sequential"` is the fastest. With `"sequential"` and the model of `BART::mbart`, the two packages had practically the same Brier
scores.

<!-- smcl:                        Classes  Brier       Brier   Brier   Brier   Seconds  Seconds  Seconds  Seconds -->
<!-- smcl:                                 score seq.  score   score   score   per fit  per fit  per fit  per fit -->
<!-- smcl:                                             indep.  probit  ranger  seq.     indep.   probit   ranger -->
<!-- smcl:     -------------------------------------------------------------------------------------------------- -->
<!-- smcl:     Simulations, 100 data sets -->
<!-- smcl:     independent        3        0.557       0.559   0.557   0.564   0.6      1.6      0.7      0.1 -->
<!-- smcl:     utilities -->
<!-- smcl:     correlated         3        0.437       0.442   0.440   0.453   0.5      1.4      0.6      0.1 -->
<!-- smcl:     utilities -->
<!-- smcl:     ordered            4        0.634       0.635   0.635   0.638   1.0      2.3      1.2      0.1 -->
<!-- smcl:     classes -->
<!-- smcl:     two rare           6        0.746       0.747   0.743   0.748   1.4      3.7      2.1      0.1 -->
<!-- smcl:     classes -->
<!-- smcl:     many               26       0.939       0.937           0.947   6.2      17.0              0.2 -->
<!-- smcl:     classes -->
<!-- smcl:     Real data, 10-fold cross-validation -->
<!-- smcl:     iris               3        0.065       0.071   0.069   0.060   0.6      0.9      0.6      0.0 -->
<!-- smcl:     waveform           3        0.211       0.205   0.210   0.237   1.5      3.3      1.9      0.3 -->
<!-- smcl:     vehicle            4        0.308       0.310   0.278   0.294   1.0      1.9      1.2      0.1 -->
<!-- smcl:     glass              6        0.436       0.423   0.388   0.347   0.7      1.2      0.9      0.0 -->
<!-- smcl:     wineᵣed            6        0.504       0.507   0.506   0.434   3.2      6.2      4.4      0.2 -->
<!-- smcl:     digitᵣec           10       0.088       0.085           0.121   4.8      9.9               0.2 -->
<!-- smcl:     letterrecognition  26       0.477       0.424           0.330   8.2      20.4              0.2 -->

**Table 6.** Multiclass Brier score (the sum over the classes of the squared errors of the probabilities, averaged over the records) and seconds per
fit with four chains, of `"sequential"` (seq.), `"probit_independent"` (indep., the default) and `"probit"` at bartMachine's defaults with 200 trees,
and of ranger. `"probit"` was not run with ten or more classes. The simulations have n = 500, the real data at most 2,000 records. The standard error
of a Brier score is at most 0.002 in the simulations and 0.025 on the real data. The 95% credible intervals of the class probabilities covered 95.8%
to 99.4% in the simulations.

### Packages in Python

This comparison was made entirely in Python: bartmachine (the engine of this package, called from Python), bartz 0.15.0 and pymc-bart 0.14.0 were fit
to the same data, each fit in a process of its own, on GitHub's Linux machines with four cores and no GPU (December 28, 2026, commit `4415b62`; 16 of
the 18 real data sets again the next day, after a correction of the study's code for pymc-bart that changed no result of the other packages). The
functions, sizes and settings of the simulations are those of the main study, with 10 data sets per setting drawn in Python; the real data are 12
regression and 6 classification sets of the repository, on 3 to 10 folds. bartz was given the priors of bartMachine. Those of pymc-bart cannot all be
matched: it sets the standard deviation of its leaf values itself, during the burn-in, and it centers f at the mean of y. It was fit twice, with the
trees, chains and iterations of the other packages, and with its own defaults (50 trees, of which a tenth is updated in an iteration, and 1,000
iterations of burn-in and 1,000 kept in each of four chains).

<!-- smcl:                                         bartmachine  bartz        pymc-bart same budget  pymc-bart its defaults -->
<!-- smcl:     ----------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     Error of bartmachine divided by the package's (below 1: bartmachine is better) -->
<!-- smcl:     RMSE, 16 simulations                             0.99         0.95                   0.81 -->
<!-- smcl:     – bartmachine better                             9 of 16      10 of 16               13 of 16 -->
<!-- smcl:     RMSE, 12 real data sets                          0.99         0.94                   0.87 -->
<!-- smcl:     – bartmachine better                             7 of 12      10 of 12               10 of 12 -->
<!-- smcl:     Brier score, 32 simulations                      1.00         1.00                   1.00 -->
<!-- smcl:     – bartmachine better                             18 of 32     24 of 32               11 of 32 -->
<!-- smcl:     Brier score, 6 real data sets                    1.00         1.15                   1.10 -->
<!-- smcl:     – bartmachine better                             2 of 6       1 of 6                 1 of 6 -->
<!-- smcl:     Each package -->
<!-- smcl:     Coverage of f, credible             98.6%        98.4%        95.5%                  91.7% -->
<!-- smcl:     Coverage of y, prediction           95.6%        95.4%        94.6%                  96.9% -->
<!-- smcl:     Coverage of P(Y = 1 | x), credible  98.4%        98.4%        90.0%                  95.6% -->
<!-- smcl:     R̂ of f(x), regression               1.23         1.22         1.13                   1.43 -->
<!-- smcl:     Seconds per fit, n = 1,000          0.3          8.2          71.4                   9.9 -->
<!-- smcl:     – compiled before                   0.3          2.7          73.6                   9.0 -->
<!-- smcl:     CPU seconds per fit, n = 1,000      1.1          19.0         194.3                  26.3 -->
<!-- smcl:     Effective draws per CPU second      10.5         0.6          0.1                    0.2 -->
<!-- smcl:     Peak memory in MB, n = 1,000        37           675          6,758                  912 -->
<!-- smcl:     Seconds per fit by the number of rows, Friedman function (compiled before) -->
<!-- smcl:     n = 1,000                           0.3 (0.3)    10.0 (2.7)   74 (78)                11 (10) -->
<!-- smcl:     n = 10,000                          2.0 (2.0)    15.4 (9.2)   415 (436)              45 (45) -->
<!-- smcl:     n = 100,000                         25.6 (24.5)  70.4 (61.9)  not run                not run -->

**Table 7.** BART packages in Python: bartmachine with the model of the other packages (`sparse=False, sample_k=False`), bartz and pymc-bart, the
latter with the same numbers of trees, chains and iterations (all trees updated in each) and with its defaults. The error ratios are medians over the
settings or data sets. Coverage is the median over the fits of the simulations, for regression the well-specified ones, and R̂ that of all regression
simulations; times, memory and effective draws of f(x) are medians over the well-specified regression simulations with n = 1,000. Seconds are for one
fit in a new process, including what the package compiles for the data but not its import; "compiled before" is the same fit repeated in that process.
The last rows are medians of three data sets.

**bartz** has the same model, and it agrees with bartmachine: errors, coverage and convergence are about the same (Table 7). The largest differences
on real data went both ways. On `cpu` the error of bartmachine was 21% higher, as against other packages with a grid of split values (Table 2), and on
`pole` 13% lower. bartmachine was faster at every size, but its lead shrinks as the data grow: a fit with 1,000 rows took bartz 34 times as long, or 9
times once it was compiled, and one with 100,000 rows 2.7 times as long. bartz is made for large data on a GPU, which was not tested here.

**pymc-bart** was more accurate where f is linear, with an error 32% below that of bartmachine for n = 1,000 (25% below that of its defaults). The
reason is the size of the leaf values: pymc-bart reduces their standard deviation during the burn-in, here to 0.4 of ours. In a follow-up on the same
data, bartmachine was as accurate with that standard deviation, which is k of about 5, and `sample_k=True` closed about 80% of the gap. Such a large k
is no better default: for n = 250 it raised the error by about 20% on the Friedman and step functions. `bartMachineCV` has k = 5 in its grid for
regression. pymc-bart was also more accurate in telling one letter from the others in `letterrecognition`: there the Brier score of bartmachine was 10
to 26% higher. The size of the leaf values does not explain this, and we do not know the reason. bartmachine at its defaults was better than pymc-bart
on all four letters. In regression bartmachine was mostly more accurate, most clearly on the real data. With 300 predictors the credible intervals of
f of pymc-bart covered only 80 to 83% of its values, and 59 to 69% at its defaults. It was also by far the slowest and used the most memory. Its
strength lies elsewhere, in likelihoods and models that the other packages do not offer. One correction was needed to compare it. Version 0.14.0
starts the tree sampler of every chain from the same seed and does not use PyMC's `random_seed` for it. As installed, the four chains of a
classification were copies of one another, so that R̂ could not show a lack of convergence. We gave each chain a seed of its own
(`calibration/python_bakeoff/check_seeds.py` shows both).

The defaults of bartmachine were again better than the model compared here, in all 16 settings of the regression simulations.

### The other models

Table 8 compares the models of *Extensions of the model* and *Models built on the fits* with the truth of simulations and with a package that fits the
same kind of model. Their credible intervals mostly cover too much rather than too little. With the same model, bartMachine was about as accurate as
the other packages: clearly better for heavily censored responses and with the variance forest, and at most slightly worse elsewhere. At its defaults
it was clearly more accurate than BART for survival, competing risks and recurrent events, also on the same 10 data sets. The comparisons with other
packages rest on 10 data sets each.

<!-- smcl:     Model            Estimated      Defaults  Defaults  Same model  Same model  Other      Other    Other -->
<!-- smcl:                                     RMSE      Cov.      RMSE        Cov.        package    package  package -->
<!-- smcl:                                                                                            RMSE     Cov. -->
<!-- smcl:     ------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     Causal,          unit           0.346     97.8      0.329       97.6        bartCause  0.342    96.1 -->
<!-- smcl:     nonlinear        effects -->
<!-- smcl:     Causal,          unit           0.352     98.5      0.395       96.9        bartCause  0.395    94.8 -->
<!-- smcl:     targeted         effects -->
<!-- smcl:     Causal,          unit           0.091     96.2      0.101       96.2        bartCause  0.099    92.9 -->
<!-- smcl:     binary y         effects -->
<!-- smcl:     Causal           unit           0.616     95.2      0.676       93.1        stochtree  0.715    87.2 -->
<!-- smcl:     forest           effects -->
<!-- smcl:     Survival         survival       0.085     97.5      0.097       99.0        BART       0.096    98.5 -->
<!-- smcl:                      curve -->
<!-- smcl:     Competing        incidence,     0.080     99.6      0.104       99.0        BART       0.102    99.2 -->
<!-- smcl:     risks            cause 1 -->
<!-- smcl:     Recurrent        intensity      0.025     99.6      0.039       99.1        BART       0.037    98.9 -->
<!-- smcl:     events -->
<!-- smcl:     Hurdle           mean of y      0.895     99.6 -->
<!-- smcl:     Censored,        f(x)           0.269     99.3      0.279       99.2        BART       1.404    56.0 -->
<!-- smcl:     61% -->
<!-- smcl:     Censored,        f(x)           0.194     99.4      0.184       99.6        BART       0.174    99.7 -->
<!-- smcl:     14% -->
<!-- smcl:     Random           f(x) + b_g     0.565     98.3      0.653       98.2        dbarts     0.645    97.9 -->
<!-- smcl:     intercepts -->
<!-- smcl:     Linear part      f(x)           0.204     99.4 -->
<!-- smcl:     Heteroskedastic  f(x)           0.436     98.5      0.506       98.3        stochtree  0.563    94.8 -->
<!-- smcl:     Ordinal,         probabilities  0.068     98.4 -->
<!-- smcl:     probit -->

**Table 8.** RMSE and coverage in percent of the 95% credible intervals, against the truth of simulations with n = 500 (survival and competing risks
300; recurrent events 150 subjects). "Defaults": bartMachine with 200 trees and otherwise its defaults, 100 data sets. "Same model": with the model of
the other package, on the first 10 data sets, as the other package. (For the Bayesian causal forest that is the default model on these 10 data sets.)
The functions are `bartc` of bartCause; `surv.bart`, `crisk.bart`, `pbart` and `abart` of BART; `rbart_vi` of dbarts; and `bcf` and `bart` of
stochtree.

**Causal effects.** The intervals of the average effect cover at about their stated rate over 100 data sets, although the estimates have a small bias
in two of the three simulations (Table 9). Under targeted selection, where treatment is more likely for units with a higher expected response, the
causal forest of grf, which is not a BART model, was strongly biased and its interval nearly always missed. Coverage from 10 data sets says little
more than that. The Bayesian causal forest (*Bayesian causal forests*) estimated the unit effects better than one forest with the treatment as a
predictor, by most when the effect was the same for all units.

<!-- smcl:     Simulation    Method         Sets  Average        Average      Average       Unit effects   Unit effects -->
<!-- smcl:                                        effect Bias    effect Cov.  effect Width  RMSE           Cov. -->
<!-- smcl:     -------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     bartₘachine_causal and other packages, n = 500 -->
<!-- smcl:     nonlinear     bartMachine    100   -0.047         98           0.47          0.346 (0.006)  97.8 -->
<!-- smcl:                                        (0.010) -->
<!-- smcl:                   – same model   10    -0.043         90           0.47          0.329 (0.020)  97.6 -->
<!-- smcl:                                        (0.035) -->
<!-- smcl:                   bartCause      10    -0.032         90           0.44          0.342 (0.017)  96.1 -->
<!-- smcl:                                        (0.036) -->
<!-- smcl:                   grf            10    -0.011         90           0.45          0.420 (0.015)  70.8 -->
<!-- smcl:                                        (0.041) -->
<!-- smcl:     targeted      bartMachine    100   0.006 (0.014)  95           0.57          0.352 (0.008)  98.5 -->
<!-- smcl:     selection -->
<!-- smcl:                   – same model   10    0.065 (0.045)  90           0.55          0.395 (0.031)  96.9 -->
<!-- smcl:                   bartCause      10    -0.023         100          0.55          0.395 (0.028)  94.8 -->
<!-- smcl:                                        (0.044) -->
<!-- smcl:                   grf            10    0.418 (0.049)  10           0.51          0.555 (0.034)  60.9 -->
<!-- smcl:     binary y      bartMachine    100   -0.017         96           0.17          0.091 (0.002)  96.2 -->
<!-- smcl:                                        (0.004) -->
<!-- smcl:                   – same model   10    -0.054         80           0.18          0.101 (0.004)  96.2 -->
<!-- smcl:                                        (0.011) -->
<!-- smcl:                   bartCause      10    -0.048         100          0.17          0.099 (0.004)  92.9 -->
<!-- smcl:                                        (0.010) -->
<!-- smcl:                   grf            10    -0.040         90           0.16          0.106 (0.004)  76.2 -->
<!-- smcl:                                        (0.009) -->
<!-- smcl:     Bayesian causal forest and one forest with the treatment as a predictor -->
<!-- smcl:     same effect,  causal forest  100   0.003 (0.015)  93           0.56          0.279 (0.009)  99.2 -->
<!-- smcl:     n = 500 -->
<!-- smcl:                   one forest     100   0.022 (0.014)  99           0.57          0.412 (0.009)  99.3 -->
<!-- smcl:     same effect,  causal forest  100   0.005 (0.006)  97           0.26          0.110 (0.004)  99.5 -->
<!-- smcl:     n = 2,000 -->
<!-- smcl:                   one forest     100   0.010 (0.006)  98           0.27          0.199 (0.005)  99.2 -->
<!-- smcl:     varying       causal forest  100   0.031 (0.015)  96           0.60          0.616 (0.011)  95.2 -->
<!-- smcl:     effect, n = -->
<!-- smcl:     500 -->
<!-- smcl:                   one forest     100   0.056 (0.015)  94           0.60          0.652 (0.010)  96.8 -->
<!-- smcl:     varying       causal forest  100   0.002 (0.006)  98           0.26          0.308 (0.004)  96.1 -->
<!-- smcl:     effect, n = -->
<!-- smcl:     2,000 -->
<!-- smcl:                   one forest     100   0.009 (0.006)  97           0.27          0.347 (0.004)  97.4 -->

**Table 9.** Effects of a binary treatment: bias, coverage and mean width of the 95% interval of the average effect, and RMSE and coverage for the
effects of the units, over the number of data sets in the column "Sets". The simulations of the two parts differ; those of the second have targeted
selection. "Same model": bartMachine with the model of bartCause.

**Heteroskedastic BART.** The variance forest repairs the coverage where the noise is largest and improves the estimate of f (Table 10). There is a
price where the noise is constant: with many predictors and few records the RMSE of f was clearly higher than with one σ². On the real `forestfires`
data the intervals were much narrower but covered too little: a variance forest does not make a skewed response normal.

**Censored responses.** Ignoring the censoring gives a large error and intervals of f that miss it half of the time when most responses are censored.
`abart` has a large error in that case too (Table 8). It was biased upward under heavy censoring in every use of it that we tried, while the two
packages agree under light censoring.

**Hurdle model.** It beat a plain model of y in the simulation and on `forest_fires`. But there a plain model of log(1 + y) did as well, with a lower
absolute error and narrower intervals.

**Random intercepts.** They improve a little on giving the group to the trees as a factor. The intercepts are well estimated, but their variance is
not: it is overestimated, and its interval misses the truth much too often, also with more records. Do not read τ² as an estimate of the between-group
variance when there are few groups.

<!-- smcl:     Data                 Model              RMSE           Coverage f  Coverage y  Coverage y,  Width y -->
<!-- smcl:                                                                                    noisiest -->
<!-- smcl:     --------------------------------------------------------------------------------------------------- -->
<!-- smcl:     Unequal variance -->
<!-- smcl:     simulation, n = 500  one σ²             0.569 (0.005)  98.2        92.6        80.6         4.5 -->
<!-- smcl:                          variance forest    0.436 (0.004)  98.5        95.5        94.5         4.3 -->
<!-- smcl:     simulation, n =      one σ²             0.418 (0.004)  98.0        92.9        80.5         4.3 -->
<!-- smcl:     2,000 -->
<!-- smcl:                          variance forest    0.232 (0.001)  98.4        96.0        95.4         3.9 -->
<!-- smcl:     forestfires          one σ²             65.7 (12.0)                95.0                     139.6 -->
<!-- smcl:                          variance forest    47.3 (14.6)                91.3                     76.3 -->
<!-- smcl:     Equal variance, 300 predictors -->
<!-- smcl:     simulation, n = 500  one σ²             0.815 (0.010)  99.1        96.5        96.5         5.7 -->
<!-- smcl:                          variance forest    0.993 (0.011)  98.5        96.9        96.9         6.4 -->
<!-- smcl:     simulation, n =      one σ²             0.393 (0.002)  98.9        95.6        95.6         4.3 -->
<!-- smcl:     2,000 -->
<!-- smcl:                          variance forest    0.399 (0.002)  98.8        96.0        96.0         4.5 -->
<!-- smcl:     Censored responses, n = 500 -->
<!-- smcl:     61% censored         ignored            0.929 (0.006)  51.7        97.9                     4.3 -->
<!-- smcl:                          modelled           0.269 (0.004)  99.3        94.9                     2.2 -->
<!-- smcl:     14% censored         ignored            0.267 (0.004)  97.9        98.3                     2.7 -->
<!-- smcl:                          modelled           0.194 (0.003)  99.4        94.9                     2.1 -->
<!-- smcl:     Many zeros -->
<!-- smcl:     simulation, n = 500  plain model        1.466 (0.029)  98.3        94.6                     17.4 -->
<!-- smcl:                          hurdle model       0.895 (0.014)  99.6        97.3                     13.4 -->
<!-- smcl:     forest_fires         plain model        60.3 (13.2)                93.8                     128.3 -->
<!-- smcl:                          plain model of     45.8 (15.1)                94.6                     51.1 -->
<!-- smcl:                          log(1 + y) -->
<!-- smcl:                          hurdle model       46.5 (14.6)                96.5                     96.3 -->
<!-- smcl:     20 groups -->
<!-- smcl:     n = 500              group as a factor  0.598 (0.004)  98.0        94.5                     4.5 -->
<!-- smcl:                          random intercepts  0.565 (0.004)  98.3        94.4                     4.4 -->
<!-- smcl:     n = 2,000            group as a factor  0.349 (0.002)  98.5        95.2                     4.2 -->
<!-- smcl:                          random intercepts  0.345 (0.002)  98.5        95.0                     4.2 -->
<!-- smcl:     Variance of the 20 intercepts, true value 1: posterior mean in place of the RMSE, and coverage -->
<!-- smcl:     τ², n = 500          random intercepts  1.59 (0.04)    82.0 -->
<!-- smcl:     τ², n = 2,000        random intercepts  1.60 (0.04)    77.0 -->

**Table 10.** The additions of *Extensions of the model* and the hurdle model against bartMachine without them, all at the defaults with 200 trees.
RMSE is that of f or the mean of y in the simulations and of y on the real data. Coverage is that of the 95% credible intervals of f and prediction
intervals of y, also in the third of the data with the most noise, and the width is that of the prediction intervals (for censored responses on the
logarithmic scale). 100 data sets each; 10 folds on the real data. The mean absolute errors on `forest_fires` are 24.9, 13.0 and 19.1, in the order of
the rows, and the correlation of the estimated with the true intercepts is 0.973 for n = 500 and 0.994 for n = 2,000.

**Ordinal responses.** The link matters for the intervals (Table 11). With the link that generated the data they are conservative. With the other link
they cover too little, worst in the outer levels, and more data make it worse. The log loss hardly tells the two links apart.

<!-- smcl:     Link of the data    Link used  RMSE           Coverage All levels  Coverage Worst  Log loss       Seconds -->
<!-- smcl:                                                                        outer -->
<!-- smcl:     --------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     probit, n = 500     probit     0.068 (0.001)  98.4                 98.3            1.172 (0.002)  0.4 -->
<!-- smcl:                         cloglog    0.077 (0.001)  90.0                 75.0            1.184 (0.002)  0.6 -->
<!-- smcl:     probit, n = 2,000   probit     0.043 (0.000)  99.2                 99.1            1.147 (0.002)  1.0 -->
<!-- smcl:                         cloglog    0.055 (0.000)  85.6                 68.6            1.164 (0.002)  1.8 -->
<!-- smcl:     cloglog, n = 500    cloglog    0.067 (0.001)  97.9                 98.1            1.167 (0.002)  0.6 -->
<!-- smcl:                         probit     0.075 (0.001)  91.2                 79.7            1.180 (0.002)  0.4 -->
<!-- smcl:     cloglog, n = 2,000  cloglog    0.041 (0.000)  99.2                 99.1            1.144 (0.002)  1.7 -->
<!-- smcl:                         probit     0.054 (0.000)  86.1                 73.6            1.159 (0.002)  1.0 -->

**Table 11.** Ordinal responses with four levels: RMSE of the class probabilities, coverage of their 95% credible intervals over all levels and in the
worse covered of the two outer levels, log loss and seconds per fit, over 100 data sets.

### Does the sampler draw from the right posterior?

It does wherever we could check it. Good coverage alone would not show this, so Table 12 compares the draws with known answers, and the engines and
versions with each other:

- **Exact posteriors.** With six records all possible trees can be enumerated and the posterior computed exactly, by code that shares nothing with the
  engine. The configurations checked cover missing data, interaction constraints, the sparse prior, a sampled k, grids of cuts, every tree proposal,
  the linear part, random intercepts, censoring, the leaf updates of the second forests and both ordinal links. One of three runs with three trees
  exceeded our limit and a longer one did not, which we take for chance. The checks do find errors: a first version of `change_any_node` failed. Not
  checked in this way are the models with two forests as a whole.

- **Simulation-based calibration.** Data are simulated from the prior, and the rank of the true value among the posterior draws must be uniform. It is
  when the prior is fixed in advance. In practice bartMachine sets its priors from the data, and its default is now the sparse prior, so the prior it
  uses is not the one the data of the approximate check were simulated from; the posterior is then slightly overconfident. Longer chains, more chains
  and other starting trees did not remove a similar excess in an earlier study with the Java engine; fixing the prior did.

- **Versions.** The C++ engine reproduced the Java engine's trees when given its random numbers, and with its own the results of the calibration study
  changed no more than by chance. The exact simulation-based calibration, run with the Java engine, therefore speaks for the model with the former
  defaults in the present one too. The main change since is that of the defaults in version 2.3.0 (Table 4).

<!-- smcl:     Check                   Compared               Size                   Result                  Engine -->
<!-- smcl:     ---------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     Exact posterior, one    frequencies of the     36 configurations, 16  all agree               2.3.0 -->
<!-- smcl:     tree                    trees                  or more chains of -->
<!-- smcl:                                                    200,000 draws or more -->
<!-- smcl:     Exact posterior, two    trees and σ²           twice 16 chains of     agree; mean of σ²       2.2.0 -->
<!-- smcl:     trees                                          200,000 draws          0.06076 exactly, -->
<!-- smcl:                                                                           0.06085 and 0.06072 in -->
<!-- smcl:                                                                           the chains -->
<!-- smcl:     Exact posterior, three  trees and σ²           three runs, the last   two of three within     2.2.0 -->
<!-- smcl:     trees                                          of 32 chains of        the limit; mean of σ² -->
<!-- smcl:                                                    400,000 draws          in the last 0.05853, -->
<!-- smcl:                                                                           0.05851 exactly -->
<!-- smcl:     Exact posterior,        trees, class           chains of 100,000      largest |z| 2.78        2.3.0 -->
<!-- smcl:     multinomial probit      probabilities,         draws                  (independent -->
<!-- smcl:                             covariances                                   utilities) and 2.24 -->
<!-- smcl:                                                                           (correlated) -->
<!-- smcl:     Simulation-based        f(x)                   1,500 data sets        coverage 94.8%; 19.9%   1.4.5 -->
<!-- smcl:     calibration, fixed                                                    of the ranks in the -->
<!-- smcl:     prior                                                                 outer fifth (20% -->
<!-- smcl:                                                                           expected; standard -->
<!-- smcl:                                                                           error 0.2) -->
<!-- smcl:                             σ²                     1,500 data sets        coverage 94.5%          1.4.5 -->
<!-- smcl:                                                                           (standard error 0.6) -->
<!-- smcl:     The same, approximate   f(x)                   100 data sets          23.1% of the ranks in   2.3.0 -->
<!-- smcl:                                                                           the outer fifth -->
<!-- smcl:                                                                           (standard error 0.8) -->
<!-- smcl:     Same random numbers     trees and all numbers  32 models              same trees; largest     1.4.5, 2.0.0 -->
<!-- smcl:                                                                           relative difference 7 -->
<!-- smcl:                                                                           × 10⁻¹⁵ -->
<!-- smcl:     Same data               error, coverage,       3,309 comparisons      3.8% with p < 0.05,     1.4.5, 2.0.0 -->
<!-- smcl:                             width, convergence                            0.7% with p < 0.01 -->

**Table 12.** Checks of the sampler, and of the engines against each other. "Engine" is the version checked, or the two compared; 1.4.5 has the Java
engine and 2.0.0 the first C++ engine. The "outer fifth" is the lowest and the highest tenth of the ranks.

### Tests and tools for interpretation

**Covariate tests.** `cov_importance_test` keeps its level, and is much weaker for classification than for regression (Table 13): it always found the
predictors tested in regression, but with a binary response made from the same function it often missed the weak one and sometimes the strong one.
With three classes, unordered or ordered, it found the strong one every time.

**Linearity test.** `linearity_test` keeps its level, also when the noise has unequal variances. The test of earlier versions, which permuted the
residuals, did not: one row of the table shows it on the same data, and is the reason for the present null distribution (*Is a linear model enough?*).
A nonlinear part half as large as the noise is always found with n = 500, but with n = 100 often missed unless it is quadratic, and one a quarter as
large is often missed with n = 500 too.

<!-- smcl:                          Sets  Regression n = 250  Regression n = 500  Two classes n = 250  Two classes n = 500 -->
<!-- smcl:     ----------------------------------------------------------------------------------------------------------- -->
<!-- smcl:     covᵢmportanceₜest, no effect: should be at most about 5% -->
<!-- smcl:     all predictors,      200   3.5                 3.0                 6.0                  3.0 -->
<!-- smcl:     response without -->
<!-- smcl:     signal -->
<!-- smcl:     one useless          200   3.5                 4.5                 4.0                  4.0 -->
<!-- smcl:     predictor (x₆) -->
<!-- smcl:     covᵢmportanceₜest, an effect: should be high -->
<!-- smcl:     all predictors       50    100.0               100.0               98.0                 100.0 -->
<!-- smcl:     a weak predictor     50    100.0               100.0               30.0                 66.0 -->
<!-- smcl:     (x₅) -->
<!-- smcl:     a strong predictor   50    100.0               100.0               78.0                 92.0 -->
<!-- smcl:     (x₁) -->
<!-- smcl:     covᵢmportanceₜest, n = 250: multiclass, ordinal -->
<!-- smcl:     all predictors,      100   3.0                 3.0 -->
<!-- smcl:     response without -->
<!-- smcl:     signal -->
<!-- smcl:     one useless          100   3.0                 4.0 -->
<!-- smcl:     predictor (x₆) -->
<!-- smcl:     all predictors       25    100.0               100.0 -->
<!-- smcl:     a weak predictor     25    68.0                76.0 -->
<!-- smcl:     (x₅) -->
<!-- smcl:     a strong predictor   25    100.0               100.0 -->
<!-- smcl:     (x₁) -->
<!-- smcl:     linearityₜest (first column: n = 100), linear f: at most about 5% -->
<!-- smcl:     equal variance       200   3.5                 6.5 -->
<!-- smcl:     equal variance,      200   5.0                 2.0 -->
<!-- smcl:     correlated -->
<!-- smcl:     predictors -->
<!-- smcl:     unequal variance     200   4.0                 6.0 -->
<!-- smcl:     unequal variance,    200   1.0                 10.5 -->
<!-- smcl:     former test -->
<!-- smcl:     linearityₜest (first column: n = 100), nonlinear part 1/4 of the noise -->
<!-- smcl:     quadratic            100   25.0                65.0 -->
<!-- smcl:     quadratic,           100   26.0                71.0 -->
<!-- smcl:     correlated -->
<!-- smcl:     predictors -->
<!-- smcl:     interaction          100   9.0                 62.0 -->
<!-- smcl:     step                 100   15.0                54.0 -->
<!-- smcl:     Friedman's function  100   16.0                62.0 -->
<!-- smcl:     linearityₜest (first column: n = 100), nonlinear part 1/2 of the noise -->
<!-- smcl:     quadratic            100   78.0                100.0 -->
<!-- smcl:     quadratic,           100   81.0                100.0 -->
<!-- smcl:     correlated -->
<!-- smcl:     predictors -->
<!-- smcl:     interaction          100   40.0                100.0 -->
<!-- smcl:     step                 100   55.0                100.0 -->
<!-- smcl:     Friedman's function  100   44.0                100.0 -->

**Table 13.** Percentage of data sets in which the tests rejected at the 5% level. `cov_importance_test`: Friedman's function with ten predictors, at
the defaults. `linearity_test`: five predictors, at the defaults; the size of the nonlinear part is the standard deviation of what a linear model
cannot capture, relative to that of the noise. With a nonlinear part as large as the noise the test rejected in at least 96% of the data sets in each
of the five simulations, also with n = 100. The former test is that of the runs of December 21 (commit `e29ded5`). The standard error is at most 1.8
points with 200 data sets (2.2 for the former test), 5.0 with 100, 6.7 with 50 and 9.3 with 25.

**Variable selection.** All three rules keep their promises (Table 14). The Local rule's is for each predictor, so with ten useless ones it often
selects at least one. *Variable selection by permutation* discusses why the Global Max rule finds less.

**Checks of the assumptions.** The error rates and power of the tests of constant variance and of independence are in *Constant variance* and
*Independence of the rows*.

**Other tools.** The bands and intervals of the tools cover the truth, and the rankings found the useful predictors and interactions in every data
set. The error of `k_fold_cv` is pessimistic; one reason is that each fold's model sees only four fifths of the records.

<!-- smcl:                                                              Sets  n = 250  n = 500 -->
<!-- smcl:     --------------------------------------------------------------------------------- -->
<!-- smcl:     varₛelection_byₚermute, no useful predictor: should be at most about 5% -->
<!-- smcl:     Local: share of the useless predictors selected          100   3.7      4.5 -->
<!-- smcl:     Global Max: data sets with any selection                 100   4.0      3.0 -->
<!-- smcl:     Global SE: data sets with any selection                  100   4.0      2.0 -->
<!-- smcl:     Local: data sets with any selection (not bounded by 5%)  100   34.0     40.0 -->
<!-- smcl:     The same, share of the five useful of 20 predictors found: should be high -->
<!-- smcl:     Local: Friedman's function, regression                   50    100.0    100.0 -->
<!-- smcl:     Global Max: Friedman's function, regression              50    95.2     88.8 -->
<!-- smcl:     Local: Friedman's function, two classes                  50    78.0     90.0 -->
<!-- smcl:     Global Max: Friedman's function, two classes             50    43.2     65.2 -->
<!-- smcl:     Local: small linear effects                              50    59.2     68.4 -->
<!-- smcl:     Global Max: small linear effects                         50    30.8     36.0 -->
<!-- smcl:     Coverage of 95% intervals -->
<!-- smcl:     pdₚlot, three predictors                                 50             97.6–98.9 -->
<!-- smcl:     bartₘachine_hazardᵣatio, at each time                    50             95.2 -->
<!-- smcl:     bartₘachineₐftₛurvival, survival curves                  50             98.9–99.1 -->
<!-- smcl:     Data sets in which the useful ones are ranked first -->
<!-- smcl:     interactionᵢnvestigator, two interactions                50             100 -->
<!-- smcl:     investigateᵥarᵢmportance, five of 20                     50             100 -->
<!-- smcl:     Error above that on new data -->
<!-- smcl:     k_fold_cv (second column: n = 1,000)                     50    11.9     9.0 -->

**Table 14.** Variable selection and the tools for interpretation, in percent, at bartMachine's defaults (200 trees for the intervals). The standard
error of the share of useful predictors found is at most 3.1 points.

### Tuning, convergence and speed

**Tuning.** The new defaults bring much of what tuning used to (Tables 4 and 5). The study tunes the former default model with `bartMachineCV`. That
helped in the regression simulations and on the real classification data, but not on the real regression data or in the classification simulations.
The new defaults, untuned, were better than the tuned former model in most simulations, and about level with it on the real classification data. The
tuned model remained better where f is linear. What tuning adds to the new defaults was not studied.

**Convergence.** No package mixes well at these chain lengths: R̂ is far above 1.01 (*Multiple chains*) for each of them (Table 2). With bartMachine's
defaults the effective draws of f(x) are few, fewer with more records. Every R̂ is below 1.1 in about two thirds of the fits of the classification
simulations and 42% of those of the PMLB tasks, but in few fits of the other data (Table 1). The coverage in that table was reached with chains like
these.

**Speed.** bartMachine was the fastest package, used the least memory and gave the most effective draws per CPU second, ahead of dbarts (Table 2).

### The same results everywhere

The same seed gives the same model, bit for bit, on every platform that we test. GitHub runs these checks regularly (the results are those of December
22, 2026):

- R's tests compare seeded fits with stored results by `identical`, with one and two threads. They passed on Linux, macOS and Windows, on Linux also
  with the development and previous versions of R and with an R built without long doubles.

- The packages of twelve other languages and the C interface reproduced the 60 predictions of a reference model in the last bit, on Linux, macOS and
  Windows (Swift and Erlang: not on Windows). Stata needs a license, so its plugin is tested there with a stand-in for Stata.

- The engine's own tests passed with two compilers, on an ARM processor, and under tools that detect memory errors, undefined behavior and data races.

These checks found real errors during the development of 2.3.0. On Windows the package crashed at the first model with several threads, and results
differed in the last digits because a function of the system's mathematical library rounds incorrectly. Both are corrected.

### Comparison of versions

The change of engine did not change the results (last rows of Table 12). The change of the defaults in version 2.3.0 did, mostly for the better
(Tables 4 and 5).

### Limitations

- The comparisons with other packages in the simulations rest on 10 replicates per setting, so differences of a few percent should not be
  over-interpreted. The other packages were not run on OpenML-CTR23 and PMLB.

- The packages in Python were compared without a GPU, on fewer real data sets than those in R, and on three data sets per size in the study of time.

- The 21 real regression data sets of Table 2 come from only 15 sources (the Boston housing data are in it five times). Counted by source, only the
  difference between bartMachine and BART is clearly more than chance.

- Five of the eight simulated functions of the main study are the Friedman function in some form, and nearly all predictors are uniform. The
  simulations of Table 8 have one or two designs per model.

- All fits of the main study have 200 trees and four chains; the default of bartMachine is 50 trees.

- The study stops with an error only when prediction intervals cover too little or a test rejects too often by more than chance allows for the number
  of settings. All runs used here passed, but so did the earlier run with the former linearity test, which rejected too often with unequal variances:
  passing is weaker evidence than the numbers themselves.

The full tables are in `calibration/REPORT.md`, `calibration/REPORT-extended.md` and `calibration/REPORT-python.md` in the repository. The study is
rerun every month.

# Interoperability

This section shows how models move between the languages, what the package offers to other software that works with its models, and how AI assistants
can use it.

## Other languages

The engine is written in C++ without any other language, and the same engine is in the package of every language of the table in the *Introduction*,
besides a C interface for any other. Each package fits and predicts with it and offers the models of this page: regression, classification with two or
more classes, a linear part and random intercepts, censored and ordinal responses, heteroskedastic BART, Bayesian causal forests, quantiles, errors of
any shape, counts, causal effects, survival times, competing risks, recurrent events and responses with many zeros.

All of them read and write the same model file (see *Model persistence across sessions and languages*). A model fitted in one language can therefore
be loaded in any other with nothing lost: the file holds every tree of every kept posterior sample and the draws of σ², and the loaded model predicts
bit for bit as the model that was saved. The engine draws its random numbers in the same way on every platform and for any number of threads, so the
same data, settings and seed give the same model, and the same bytes in the file, in every language. The tests of every package check both against
reference files that all must reproduce exactly.

For instance, the model of *Model persistence across sessions and languages*, which any language can have fitted, is given the first four rows of its
data from a file `x_new.csv`. R's `write.csv` writes 15 significant digits, and so does this code. Every language predicts the same four numbers from
that file. Here the rows are written and read back, and the saved model predicts them:

```stata
import delimited using "`data'/friedman_interactions_train.csv", clear
drop if _n > 4
format x1-x10 %21.15g
export delimited x1-x10 using "x_new.csv", datafmt replace
bart_machine_load using "`model'", name(shared)
import delimited using "x_new.csv", clear
predict yhat
list yhat
```
<!-- R: 5358 -->


The predictions agree bit for bit when the data agree bit for bit. The file `x_new.csv` has 15 significant digits, so the four numbers differ a little
from those of the saved model above: a value rounded across a split point gives a different prediction, in every language alike.

Nearly every function of R's package has a counterpart in the other languages, under the same name in the style of the language. The few things that
only R has are listed, with the reasons, in `bindings/LANGUAGES.md` of the repository; the one kind of model among them is the experimental soft
splits. The packages, their documentation and this vignette for each language are in the folders of the repository named after the languages, and on
the website, <https://kapelner.github.io/bartMachine/>.

## Other packages

A model keeps its whole posterior: every tree of every kept iteration, and the draws of σ². Besides the functions of the previous sections, the
package gives this posterior in several ways that let other software work with it:

- `predict, draws` returns the posterior draws of f(x) (probabilities for classification), `get_sigsqs` the draws of σ², and
  `get_var_counts_over_chain` and `get_var_props_over_chain` the number, or proportion, of splits on each predictor in each draw.
- `extract_raw_node_data` returns the trees of a posterior draw as their nodes (split predictor, split value, leaf value, number of observations, and
  so on), and `node_prediction_training_data` and `get_projection_weights` give the training observations in each leaf and the weights of the training
  responses in each prediction.
- `bart_machine_save` writes all of the trees to a file whose layout is documented in `R/inst/model_file_format.md` of the repository.

The draws can be passed to general tools for MCMC. Two visualization packages for R, bartMan (Inglis, Parnell and Hurley 2024) and bartXViz, read the
models of R's package directly and draw their trees, the importance of variables and their interactions, and Shapley values. They need R, so only R's
vignette shows them (<https://kapelner.github.io/bartMachine/articles/bartMachine.html>).

## AI assistants

AI assistants and agents can use bartMachine through the Model Context Protocol (MCP), an open standard by which an assistant calls the functions of a
program. The server `bartmachine-mcp` comes in Python and in JavaScript, and R's package has one too. It is a program that the assistant starts
itself, whatever language you use, for example in Claude Code:

<!-- smcl:     claude mcp add bartmachine -- uvx bartmachine-mcp -->
<!-- smcl:     claude mcp add bartmachine -- npx -y bartmachine-mcp -->

One of the two lines is enough: the first needs Python's tool uv, the second Node. The server offers the models of this page, predictions with
intervals, summaries, variable importance and selection, permutation tests, convergence diagnostics, partial dependence, cross-validation, and saving
and loading the model file. The folder `mcp` of the repository has the details. For assistants that write code, the repository has an Agent Skill
(folder `skills/bartmachine`) with tested recipes for the common tasks.

# Discussion

bartMachine implements Bayesian additive regression trees. Its goal is a fast, extensive and user-friendly implementation for a wide range of data
analysts, in the language that they use, and more visibility of BART for a broader audience. We hope to have provided organized, well-documented
open-source code, and we encourage the community to build on it.

The package brings the engine of bartMachine to Stata with the same models, the same numbers and the same files as in every other language. Since the
original publication bartMachine has become much faster and has gained several chains with numerical convergence diagnostics, interaction constraints,
reproducible seeding on any number of cores and platforms, an engine in C++ that needs no other software, and a model file that every language reads.
Version 2.2.0 added a sparse prior on the split variables, draws of k, starts from good trees, splits on sets of levels and searches for
hyperparameters. Version 2.3.0 made the sparse prior and, for two classes, the draws of k the defaults, and added models for more than two classes,
causal effects, survival and other responses.


## Future work

This section outlines what we plan to add. The versions and their order are a plan and may change; the file `ROADMAP.md` in the repository has the
details and the current state. New models will be optional: unless they are turned on, the engine will keep fitting the model described here.

**Done in version 2.3.0.** Causal effects, survival times, competing risks, recurrent events and responses with many zeros (see *Models built on the
fits*); a linear part with random intercepts, censored and ordinal responses, heteroskedastic BART (Pratola et al. 2020) and Bayesian causal forests
(Hahn, Murray and Carvalho 2020); classification with more than two classes (Kindo, Wang and Peña 2016); quantile BART, errors from a
Dirichlet-process mixture, and log-linear trees for counts and for many classes; and the packages of the other languages.

**Better defaults (2.3.0).** Two options of version 2.2.0 did as well as the old defaults or better on nearly all of 35 simulated and real data sets:
the sparse Dirichlet prior, and for classification the draws of k. The study of *Calibration and other packages* confirmed it: they lowered the error
in all of its regression simulations and on most of its real classification data sets, with prediction intervals as well calibrated. So they are the
defaults since version 2.3.0. BART chains mix slowly (see *Multiple chains*), so for version 2.2.0 we also tried proposals that move a split value a
little (Pratola 2016) or draw it in proportion to its likelihood. They mixed better per iteration but not per second. We have no plans for particle
Gibbs samplers (Lakshminarayanan, Roy and Teh 2015): after a start with trees grown from the root (He, Yalov and Hahn 2019; He and Hahn 2023), runs 80
times as long lowered the RMSE by no more than 5%.

**Other kinds of trees (2.4.0).** Soft splits (Linero and Yang 2018), which suit smooth functions better, stay an experimental option of R's package,
the only one of its models that this package does not have.

**GPUs of all major vendors (2.3.0 and later).** Prediction passes every record down every tree of every posterior draw, which suits a graphics
processing unit (GPU). Since version 2.3.0 posterior means, posterior draws and credible intervals can be computed on a GPU. On one that computes in
double precision so can prediction intervals, the class probabilities and partial dependence of multiclass probit models, causal effects and
projection weights. This is off by default: `set_bart_machine_gpu` with "auto" turns it on, and `bart_machine_gpu_status` says which device was used,
or why it was the CPU. It needs a library that is not part of the package and that the user has to build; the folder `gpu` of the repository has the
sources and instructions. Without the library or a suitable GPU, and for small data, the CPU does the work. The code is written once, in CUDA, the
language of NVIDIA devices, and the compiler AdaptiveCpp translates it for the device that it finds when the program runs (Alpay and Heuveline 2026).
We have run it on an NVIDIA and an Intel device. On an Apple device, which computes in single precision only, we have run only a first version of the
prediction code, and we have not yet run any of it on an AMD device. Tests on these two, and libraries that need not be built by the user, are
planned.

Building a model suits a GPU less. The Gibbs sampler updates one tree at a time, and each update needs the residuals left by the one before it, so the
updates of a chain cannot run at the same time. Each is also small: a few passes over the data, which for most data sets take less time than starting
a computation on a GPU. What runs in parallel is whole chains, for which a CPU with several cores is well suited. We measured what a tree update would
cost if only its passes over the data ran on a GPU, and it was not worthwhile, so models are always built on the CPU. For very large data sets a
sampler designed for a GPU reports large gains (Petrillo 2024), and we will examine whether that is worthwhile.

**The packages of the languages (2.4.0).** They offer the models of R's package but for soft splits, with its printed summaries, convergence
diagnostics, node functions and searches for hyperparameters. With version 2.4.0 they are to be published on the registries of the table in the
*Introduction*.

# Replication

bartMachine is released at <https://github.com/kapelner/bartMachine>, under the MIT license (versions of R's package before 1.4.3 were released under
the GPL-3). The results of the original article can be replicated with the scripts in the folder `bart_package_paper` of the repository. The numbers
and figures of this vignette were produced by the same engine as R's, with a seed for every model; the main study of *Calibration and other packages*
was run with a development version of 2.3.0 (commit `a5c75b0`), and the comparison on 35 data sets in *Future work* with the engine of 2.2.0.

# Acknowledgments

We thank Richard Berk, Andreas Buja, Zachary Cohen, Ed George, Alex Goldstein, Shane Jensen, Abba Krieger and Robert DeRubeis for helpful discussions.
We thank Simon Urbanek for his very generous help with the R package rJava, on which the versions of R's package before 2.0 were built. Adam Kapelner
acknowledges support from the National Science Foundation's Graduate Research Fellowship Program.

# References

Ahmadiankalati, M, H Boury, P Subbarao, W Lou, and Z Lu. 2024. "Bayesian Additive Regression Trees for Predicting Childhood Asthma in the CHILD Cohort
Study." *BMC Medical Research Methodology* 24 (1): 262. <https://doi.org/10.1186/s12874-024-02376-2>.

Alam, E, and A R Linero. 2025. "A Unified Bayesian Nonparametric Framework for Ordinal, Survival, and Density Regression Using the Complementary
Log-Log Link." <https://doi.org/10.48550/arXiv.2502.00606>.

Albert, J H, and S Chib. 1993. "<span class="nocase">Bayesian Analysis of Binary and Polychotomous Response Data</span>." *Journal of the American
Statistical Association* 88 (422): 669–79. <https://doi.org/10.1080/01621459.1993.10476321>.

Alpay, A, and V Heuveline. 2026. "AdaptiveCpp Portable CUDA: A SYCL-Compatible CUDA Compiler for CPUs and GPUs from Multiple Vendors." In *Proceedings
of the International Workshop on OpenCL and SYCL*, 1–12. Association for Computing Machinery. <https://doi.org/10.1145/3811257.3811262>.

Asimovic, N, R K Ditlmann, and C Samii. 2024. "Estimating the Effect of Intergroup Contact over Years: Evidence from a Youth Program in Israel."
*Political Science Research and Methods* 12 (3): 475–93. <https://doi.org/10.1017/psrm.2024.8>.

Austin, P C. 2009. "Balance Diagnostics for Comparing the Distribution of Baseline Covariates Between Treatment Groups in Propensity-Score Matched
Samples." *Statistics in Medicine* 28 (25): 3083–3107. <https://doi.org/10.1002/sim.3697>.

Bache, K, and M Lichman. 2013. "UCI Machine Learning Repository." University of California, Irvine, School of Information; Computer
Sciences. <https://archive.ics.uci.edu/ml>.

Bergstra, J, and Y Bengio. 2012. "Random Search for Hyper-Parameter Optimization." *Journal of Machine Learning Research* 13:
281–305. <https://jmlr.org/papers/v13/bergstra12a.html>.

Besag, J, and P Clifford. 1991. "Sequential Monte Carlo p-Values." *Biometrika* 78 (2): 301–4. <https://doi.org/10.1093/biomet/78.2.301>.

Blackman, D, and S Vigna. 2021. "Scrambled Linear Pseudorandom Number Generators." *ACM Transactions on Mathematical Software* 47 (4):
1–32. <https://doi.org/10.1145/3460772>.

Blanchard, S J, T J Noseworthy, E Pancer, and M Poole. 2023. "Extraction of Visual Information to Predict Crowdfunding Success." *Production and
Operations Management* 32 (12): 4172–89. <https://doi.org/10.1111/poms.14083>.

Blattenberger, G, and R Fowles. 2014. "Avalanche Forecasting: Using Bayesian Additive Regression Trees (BART)." In *Demand for Communications Services
– Insights and Perspectives*, 211–27. Springer-Verlag.

Bleich, J, A Kapelner, S T Jensen, and E I George. 2014. "Variable Selection for BART: An Application to Gene Regulation." *The Annals of Applied
Statistics* 8 (3): 1750–81. <https://doi.org/10.1214/14-aoas755>.

Breiman, L. 2001. "Statistical Modeling: The Two Cultures." *Statistical Science* 16 (3): 199–231. <https://doi.org/10.1214/ss/1009213726>.

Chen, H, N Sachdeva, Z Huang, B van der Holst, W Manchester, A Jivani, S Zou, Y Chen, X Huan, and G Toth. 2025. "Decent Estimate of CME Arrival Time
from a Data-Assimilated Ensemble in the Alfvén Wave Solar Atmosphere Model (DECADE-AWSoM)." *Space Weather* 23 (1):
e2024SW004165. <https://doi.org/10.1029/2024sw004165>.

Chen, T, J Lehr, O Lavrova, and M Martinez-Ramon. 2016. "Distribution-Level Peak Load Prediction Based on Bayesian Additive Regression Trees." In
*2016 IEEE Power and Energy Society General Meeting*, 1–5. <https://doi.org/10.1109/pesgm.2016.7741565>.

Chipman, H A, E I George, and R E McCulloch. 2010. "BART: Bayesian Additive Regressive Trees." *The Annals of Applied Statistics* 4 (1):
266–98. <https://doi.org/10.1214/09-aoas285>.

Chipman, H A, and R E McCulloch. 2016. *BayesTree: Bayesian Additive Regression Trees*. <https://CRAN.R-project.org/package=BayesTree>.

Cohen, Z D, T T Kim, H L Van, J J M Dekker, and E Driessen. 2020. "A Demonstration of a Multi-Method Variable Selection Approach for Treatment
Selection: Recommending Cognitive-Behavioral Versus Psychodynamic Therapy for Mild to Moderate Adult Depression." *Psychotherapy Research* 30 (2):
137–50. <https://doi.org/10.1080/10503307.2018.1563312>.

Cowles, M K. 1996. "Accelerating Monte Carlo Markov Chain Convergence for Cumulative-Link Generalized Linear Models." *Statistics and Computing* 6
(2): 101–11. <https://doi.org/10.1007/BF00162520>.

Dagum, L, and R Menon. 1998. "OpenMP: An Industry Standard API for Shared-Memory Programming." *IEEE Computational Science and Engineering* 5 (1):
46–55. <https://doi.org/10.1109/99.660313>.

Damien, P, P Dellaportas, NG Polson, and DA Stephens. 2013. *Bayesian Theory and Applications*. 1st ed. Oxford University Press.

Davidson, R, and E Flachaire. 2008. "The Wild Bootstrap, Tamed at Last." *Journal of Econometrics* 146 (1):
162–69. <https://doi.org/10.1016/j.jeconom.2008.08.003>.

Dehghani, N L, S Zamanian, and A Shafieezadeh. 2021. "Adaptive Network Reliability Analysis: Methodology and Applications to Power Grid." *Reliability
Engineering & System Safety* 216: 107973. <https://doi.org/10.1016/j.ress.2021.107973>.

Deshpande, S K. 2025. "<span class="nocase">flexBART</span>: Flexible Bayesian Regression Trees with Categorical Predictors." *Journal of
Computational and Graphical Statistics* 34 (3): 1117–26. <https://doi.org/10.1080/10618600.2024.2431072>.

Deshpande, S K, G Perrett, R Yee, C Balocchi, and J Hill. 2026. *<span class="nocase">flexBART</span>*. <https://CRAN.R-project.org/package=flexBART>.

Ding, Y, and J S Simonoff. 2010. "<span class="nocase">An Investigation of Missing Data Methods for Classification Trees Applied to Binary Response
Data</span>." *Journal of Machine Learning Research* 11: 131–70.

Dorie, V, H A Chipman, and R E McCulloch. 2026. *<span class="nocase">dbarts</span>: Discrete Bayesian Additive Regression Trees
Sampler*. <https://CRAN.R-project.org/package=dbarts>.

Dorie, V, G Perrett, J L Hill, and B Goodrich. 2022. "Stan and BART for Causal Inference: Estimating Heterogeneous Treatment Effects Using the Power
of Stan and the Flexibility of Machine Learning." *Entropy* 24 (12): 1782. <https://doi.org/10.3390/e24121782>.

Durbin, James, and Geoffrey S. Watson. 1950. "Testing for Serial Correlation in Least Squares Regression. I." *Biometrika* 37 (3/4):
409–28. <https://doi.org/10.2307/2332391>.

Eddelbuettel, D, and R François. 2011. "Rcpp: Seamless R and C++ Integration." *Journal of Statistical Software* 40 (8):
1–18. <https://doi.org/10.18637/jss.v040.i08>.

Eliashberg, J. 2010. "Green-Lighting Movie Scripts: Revenue Forecasting and Risk Management." PhD thesis, University of Pennsylvania.

Fischer, S F, L Harutyunyan, M Feurer, and B Bischl. 2023. "OpenML-CTR23 – a Curated Tabular Regression Benchmarking Suite." In *AutoML Conference
2023 (Workshop)*. <https://www.openml.org/s/353>.

Freedman, D, and D Lane. 1983. "A Nonstochastic Interpretation of Reported Significance Levels." *Journal of Business & Economic Statistics* 1 (4):
292–98. <https://doi.org/10.1080/07350015.1983.10509354>.

Friedman, J H. 1991. "Multivariate Adaptive Regression Splines." *The Annals of Statistics* 19: 1–67. <https://doi.org/10.1214/aos/1176347963>.

———. 2001. "Greedy Function Approximation: A Gradient Boosting Machine." *The Annals of Statistics* 29 (5):
1189–1232. <https://doi.org/10.1214/aos/1013203451>.

———. 2002. "Stochastic Gradient Boosting." *Computational Statistics & Data Analysis* 38 (4): 367–78. <https://doi.org/10.1016/s0167-9473(01)00065-2>.

Gelman, A, J B Carlin, H S Stern, and D B Rubin. 2004. *Bayesian Data Analysis*. 2nd ed. Chapman & Hall / CRC.

Gelman, A, X L Meng, and H Stern. 1996. "Posterior Predictive Assessment of Model Fitness via Realized Discrepancies." *Statistica Sinica* 6 (4):
733–60.

Geman, S, and D Geman. 1984. "Stochastic Relaxation, Gibbs Distributions, and the Bayesian Restoration of Images." *IEEE Transaction on Pattern
Analysis and Machine Intelligence* 6: 721–41. <https://doi.org/10.1109/tpami.1984.4767596>.

George, E, P Laud, B Logan, R McCulloch, and R Sparapani. 2019. "Fully Nonparametric Bayesian Additive Regression Trees." In *Topics in
Identification, Limited Dependent Variables, Partial Observability, Experimentation, and Flexible Modeling: Part b*, 40B:89–110. Advances in
Econometrics. Emerald. <https://doi.org/10.1108/S0731-90532019000040B006>.

Geweke, J. 1992. "Evaluating the Accuracy of Sampling-Based Approaches to the Calculation of Posterior Moments." In *Bayesian Statistics 4*, edited by
J M Bernardo, J O Berger, A P Dawid, and A F M Smith, 169–93. Oxford University Press.

Gneiting, T, F Balabdaoui, and A E Raftery. 2007. "Probabilistic Forecasts, Calibration and Sharpness." *Journal of the Royal Statistical Society B*
69 (2): 243–68. <https://doi.org/10.1111/j.1467-9868.2007.00587.x>.

Goodwin, D J, D A Kane, K Dhakal, K R Covey, C Bettigole, J Hanle, J A Ortega-S., H L Perotto-Baldivieso, W E Fox, and D R Tolleson. 2022. "Can
Low-Cost, Handheld Spectroscopy Tools Coupled with Remote Sensing Accurately Estimate Soil Organic Carbon in Semi-Arid Grazing Lands?" *Soil Systems*
6 (2): 38. <https://doi.org/10.3390/soilsystems6020038>.

Graf, E, C Schmoor, W Sauerbrei, and M Schumacher. 1999. "Assessment and Comparison of Prognostic Classification Schemes for Survival Data."
*Statistics in Medicine* 18 (17–18): 2529–45.

Hahn, P R, J S Murray, and C M Carvalho. 2020. "Bayesian Regression Tree Models for Causal Inference: Regularization, Confounding, and Heterogeneous
Effects (with Discussion)." *Bayesian Analysis* 15 (3): 965–1056. <https://doi.org/10.1214/19-BA1195>.

Harrell, F E, K L Lee, and D B Mark. 1996. "Multivariable Prognostic Models: Issues in Developing Models, Evaluating Assumptions and Adequacy, and
Measuring and Reducing Errors." *Statistics in Medicine* 15 (4): 361–87.

Hastie, T, and R Tibshirani. 2000. "Bayesian Backfitting." *Statistical Science* 15 (3): 196–213. <https://doi.org/10.1214/ss/1009212815>.

Hastings, W K. 1970. "<span class="nocase">Monte Carlo Sampling Methods Using Markov Chains and Their Applications</span>." *Biometrika* 57 (1):
97–109. <https://doi.org/10.2307/2334940>.

He, J, and P R Hahn. 2023. "Stochastic Tree Ensembles for Regularized Nonlinear Regression." *Journal of the American Statistical Association* 118
(541): 551–70. <https://doi.org/10.1080/01621459.2021.1942012>.

He, J, S Yalov, and P R Hahn. 2019. "XBART: Accelerated Bayesian Additive Regression Trees." In *Proceedings of the 22nd International Conference on
Artificial Intelligence and Statistics*, 89:1130–38. Proceedings of Machine Learning Research. <https://proceedings.mlr.press/v89/he19a.html>.

Hemerik, J, J J Goeman, and L Finos. 2020. "Robust Testing in Generalized Linear Models by Sign Flipping Score Contributions." *Journal of the Royal
Statistical Society: Series B* 82 (3): 841–64. <https://doi.org/10.1111/rssb.12369>.

Herren, D, R Hahn, J Murray, C Carvalho, and J He. 2026. *<span class="nocase">stochtree</span>: Stochastic Tree Ensembles (XBART and BART) for
Supervised Learning and Causal Inference*. <https://CRAN.R-project.org/package=stochtree>.

Hill, J L. 2011. "Bayesian Nonparametric Modeling for Causal Inference." *Journal of Computational and Graphical Statistics* 20 (1):
217–40. <https://doi.org/10.1198/jcgs.2010.08162>.

Hill, J, and Y S Su. 2013. "Assessing Lack of Common Support in Causal Inference Using Bayesian Nonparametrics: Implications for Evaluating the Effect
of Breastfeeding on Children's Cognitive Outcomes." *The Annals of Applied Statistics* 7 (3): 1386–1420. <https://doi.org/10.1214/13-AOAS630>.

Inglis, A, A Parnell, and C Hurley. 2024a. *<span class="nocase">bartMan</span>: Create Visualisations for BART
Models*. <https://CRAN.R-project.org/package=bartMan>.

———. 2024b. "Visualisations for Bayesian Additive Regression Trees." *Journal of Data Science, Statistics, and Visualisation* 4 (1).

Jamieson, K, and A Talwalkar. 2016. "Non-Stochastic Best Arm Identification and Hyperparameter Optimization." In *Proceedings of the 19th
International Conference on Artificial Intelligence and Statistics*, 51:240–48. PMLR. <https://proceedings.mlr.press/v51/jamieson16.html>.

Jones, D R, M Schonlau, and W J Welch. 1998. "Efficient Global Optimization of Expensive Black-Box Functions." *Journal of Global Optimization* 13
(4): 455–92. <https://doi.org/10.1023/A:1008306431147>.

Kapelner, A, and J Bleich. 2015. "Prediction with Missing Data via Bayesian Additive Regression Trees." *Canadian Journal of Statistics* 43 (2):
224–39. <https://doi.org/10.1002/cjs.11248>.

———. 2016. "<span class="nocase">bartMachine</span>: Machine Learning with Bayesian Additive Regression Trees." *Journal of Statistical Software* 70
(4): 1–40. <https://doi.org/10.18637/jss.v070.i04>.

Kibler, D F, D W Aha, and M K Albert. 1989. "Instance Based Prediction of Real Valued Attributes." *Computational Intelligence*
5: 51. <https://doi.org/10.1111/j.1467-8640.1989.tb00315.x>.

Kindo, B P, H Wang, T Hanson, and E A Peña. 2016. "Bayesian Quantile Additive Regression Trees." *arXiv Preprint arXiv:1607.02676*.

Kindo, B P, H Wang, and E A Peña. 2016. "Multinomial Probit Bayesian Additive Regression Trees." *Stat* 5 (1):
119–31. <https://doi.org/10.1002/sta4.110>.

Koenker, Roger. 1981. "A Note on Studentizing a Test for Heteroscedasticity." *Journal of Econometrics* 17 (1):
107–12. <https://doi.org/10.1016/0304-4076(81)90062-2>.

Kozumi, H, and G Kobayashi. 2011. "Gibbs Sampling Methods for Bayesian Quantile Regression." *Journal of Statistical Computation and Simulation* 81
(11): 1565–78. <https://doi.org/10.1080/00949655.2010.496117>.

Küfner, B, J W Sakshaug, and S Zins. 2022. "Analysing Establishment Survey Non-Response Using Administrative Data and Machine Learning." *Journal of
the Royal Statistical Society A* 185 (Supplement 2): S310–42. <https://doi.org/10.1111/rssa.12942>.

Lakshminarayanan, B, D M Roy, and Y W Teh. 2015. "Particle Gibbs for Bayesian Additive Regression Trees." In *Proceedings of the 18th International
Conference on Artificial Intelligence and Statistics*, 38:553–61. Proceedings of Machine Learning
Research. <https://proceedings.mlr.press/v38/lakshminarayanan15.html>.

Lee, D, and E Lee. 2026. *<span class="nocase">bartXViz</span>: Visualization of BART and BARP Using
SHAP*. <https://CRAN.R-project.org/package=bartXViz>.

Liaw, A, and M Wiener. 2002. "Classification and Regression by <span class="nocase">randomForest</span>." *R News* 2 (3):
18–22. <https://CRAN.R-project.org/doc/Rnews/>.

Linero, A R. 2018. "Bayesian Regression Trees for High-Dimensional Prediction and Variable Selection." *Journal of the American Statistical
Association* 113 (522): 626–36. <https://doi.org/10.1080/01621459.2016.1264957>.

Linero, A R, D Sinha, and S R Lipsitz. 2020. "Semiparametric Mixed-Scale Models Using Shared Bayesian Forests." *Biometrics* 76 (1):
131–44. <https://doi.org/10.1111/biom.13107>.

Linero, A R, and Y Yang. 2018. "Bayesian Regression Tree Ensembles That Adapt to Smoothness and Sparsity." *Journal of the Royal Statistical Society,
Series B* 80 (5): 1087–1110. <https://doi.org/10.1111/rssb.12293>.

Liu, R Y. 1988. "Bootstrap Procedures Under Some Non-I.I.D. Models." *The Annals of Statistics* 16 (4):
1696–1708. <https://doi.org/10.1214/aos/1176351062>.

Ljung, Greta M., and George E. P. Box. 1978. "On a Measure of Lack of Fit in Time Series Models." *Biometrika* 65 (2):
297–303. <https://doi.org/10.1093/biomet/65.2.297>.

Mammen, E. 1993. "Bootstrap and Wild Bootstrap for High Dimensional Linear Models." *The Annals of Statistics* 21 (1):
255–85. <https://doi.org/10.1214/aos/1176349025>.

McCulloch, R E, N G Polson, and P E Rossi. 2000. "A Bayesian Analysis of the Multinomial Probit Model with Fully Identified Parameters." *Journal of
Econometrics* 99 (1): 173–93. <https://doi.org/10.1016/S0304-4076(00)00034-8>.

Meyer, H, and E Pebesma. 2021. "Predicting into Unknown Space? Estimating the Area of Applicability of Spatial Prediction Models." *Methods in Ecology
and Evolution* 12 (9): 1620–33. <https://doi.org/10.1111/2041-210X.13650>.

Moran, Patrick A. P. 1950. "Notes on Continuous Stochastic Phenomena." *Biometrika* 37 (1/2): 17–23. <https://doi.org/10.2307/2332142>.

Murray, J S. 2021. "Log-Linear Bayesian Additive Regression Trees for Multinomial Logistic and Count Regression Models." *Journal of the American
Statistical Association* 116 (534): 756–69. <https://doi.org/10.1080/01621459.2020.1813587>.

Neyman, J. 1937. "‘Smooth Test' for Goodness of Fit." *Skandinavisk Aktuarietidskrift* 20 (3–4):
149–99. <https://doi.org/10.1080/03461238.1937.10404821>.

Olson, R S, W La Cava, P Orzechowski, R J Urbanowicz, and J H Moore. 2017. "PMLB: A Large Benchmark Suite for Machine Learning Evaluation and
Comparison." *BioData Mining* 10: 36. <https://doi.org/10.1186/s13040-017-0154-4>.

Petrillo, G. 2024. "Very Fast Bayesian Additive Regression Trees on GPU." <https://doi.org/10.48550/arXiv.2410.23244>.

Phipson, B, and G K Smyth. 2010. "Permutation P-Values Should Never Be Zero: Calculating Exact P-Values When Permutations Are Randomly Drawn."
*Statistical Applications in Genetics and Molecular Biology* 9 (1): Article 39. <https://doi.org/10.2202/1544-6115.1585>.

Pratola, M T. 2016. "Efficient Metropolis–Hastings Proposal Mechanisms for Bayesian Regression Tree Models." *Bayesian Analysis* 11 (3):
885–911. <https://doi.org/10.1214/16-BA999>.

Pratola, M T, H A Chipman, E I George, and R E McCulloch. 2020. "Heteroscedastic BART via Multiplicative Regression Trees." *Journal of Computational
and Graphical Statistics* 29 (2): 405–17. <https://doi.org/10.1080/10618600.2019.1677243>.

Pratola, M T, H A Chipman, D Higdon, R E McCulloch, and W Rust. 2013. "Parallel Bayesian Additive Regression Trees." University of Chicago.

Quiroga, M, P G Garay, J M Alonso, J M Loyola, and O A Martin. 2022. "Bayesian Additive Regression Trees for Probabilistic Programming." *arXiv
Preprint*. <https://doi.org/10.48550/arXiv.2206.03619>.

R Core Team. 2016. *R: A Language and Environment for Statistical Computing*. Vienna, Austria: R Foundation for Statistical
Computing. <https://www.R-project.org/>.

Schwartz, M H, A J Ries, A G Georgiadis, and H Kainz. 2024. "Demonstrating the Utility of Instrumented Gait Analysis in the Treatment of Children with
Cerebral Palsy." *PLOS ONE* 19 (4): e0301230. <https://doi.org/10.1371/journal.pone.0301230>.

Sparapani, R A, B R Logan, R E McCulloch, and P W Laud. 2016. "Nonparametric Survival Analysis Using Bayesian Additive Regression Trees (BART)."
*Statistics in Medicine* 35 (16): 2741–53. <https://doi.org/10.1002/sim.6893>.

———. 2020. "Nonparametric Competing Risks Analysis Using Bayesian Additive Regression Trees." *Statistical Methods in Medical Research* 29 (1):
57–77. <https://doi.org/10.1177/0962280218822140>.

Sparapani, R A, L E Rein, S S Tarima, T A Jackson, and J R Meurer. 2020. "Non-Parametric Recurrent Events Analysis with BART and an Application to the
Hospital Admissions of Patients with Diabetes." *Biostatistics* 21 (1): 69–85. <https://doi.org/10.1093/biostatistics/kxy032>.

Sparapani, R, C Spanbauer, and R E McCulloch. 2021. "Nonparametric Machine Learning and Efficient Computation with Bayesian Additive Regression Trees:
The BART R Package." *Journal of Statistical Software* 97 (1): 1–66. <https://doi.org/10.18637/jss.v097.i01>.

Spiegelhalter, D J. 1986. "Probabilistic Prediction in Patient Management and Clinical Trials." *Statistics in Medicine* 5 (5):
421–33. <https://doi.org/10.1002/sim.4780050506>.

Steiner, H E, J B Giles, H K Patterson, J Feng, N El Rouby, K Claudio, L R Marcatto, et al. 2021. "Machine Learning for Prediction of Stable Warfarin
Dose in US Latinos and Latin Americans." *Frontiers in Pharmacology* 12: 749786. <https://doi.org/10.3389/fphar.2021.749786>.

Sun, Q, A Burrell, K Barrett, E Kukavskaya, L Buryak, J Kaduk, and R Baxter. 2021. "Climate Variability May Delay Post-Fire Recovery of Boreal Forest
in Southern Siberia, Russia." *Remote Sensing* 13 (12): 2247. <https://doi.org/10.3390/rs13122247>.

Taddy, M A, R B Gramacy, and N G Polson. 2011. "<span class="nocase">Dynamic Trees for Learning and Design</span>." *Journal of the American
Statistical Association* 106 (493): 109–23. <https://doi.org/10.1198/jasa.2011.ap09769>.

Tan, Y S, O Ronen, T Saarinen, and B Yu. 2024. "On the Computational Efficiency of Bayesian Additive Regression Trees: An Asymptotic
Analysis." <https://doi.org/10.48550/arXiv.2406.19958>.

Touzani, S, J Granderson, D Jump, and D Rebello. 2019. "Evaluation of Methods to Assess the Uncertainty in Estimated Energy Savings." *Energy and
Buildings* 193: 216–25. <https://doi.org/10.1016/j.enbuild.2019.03.041>.

Twala, B, M Jones, and D J Hand. 2008. "<span class="nocase">Good Methods for Coping with Missing Data in Decision Trees</span>." *Pattern Recognition
Letters* 29 (7): 950–56. <https://doi.org/10.1016/j.patrec.2008.01.010>.

Urbanek, S. 2026. *<span class="nocase">rJava</span>: Low-Level R to Java Interface*. <https://doi.org/10.32614/CRAN.package.rJava>.

VanderWeele, T J, and O A Arah. 2011. "Bias Formulas for Sensitivity Analysis of Unmeasured Confounding for General Outcomes, Treatments, and
Confounders." *Epidemiology* 22 (1): 42–52. <https://doi.org/10.1097/EDE.0b013e3181f74493>.

Vehtari, A, A Gelman, and J Gabry. 2017. "Practical Bayesian Model Evaluation Using Leave-One-Out Cross-Validation and WAIC." *Statistics and
Computing* 27 (5): 1413–32. <https://doi.org/10.1007/s11222-016-9696-4>.

Vehtari, A, A Gelman, D Simpson, B Carpenter, and P-C Bürkner. 2021. "Rank-Normalization, Folding, and Localization: An Improved R̂ for Assessing
Convergence of MCMC." *Bayesian Analysis* 16 (2): 667–718. <https://doi.org/10.1214/20-BA1221>.

White, Halbert. 1980. "A Heteroskedasticity-Consistent Covariance Matrix Estimator and a Direct Test for Heteroskedasticity." *Econometrica* 48 (4):
817–38. <https://doi.org/10.2307/1912934>.

Wright, M N, and A Ziegler. 2017. "<span class="nocase">ranger</span>: A Fast Implementation of Random Forests for High Dimensional Data in C++ and
R." *Journal of Statistical Software* 77 (1): 1–17. <https://doi.org/10.18637/jss.v077.i01>.

Wu, C F J. 1986. "Jackknife, Bootstrap and Other Resampling Methods in Regression Analysis." *The Annals of Statistics* 14 (4):
1261–95. <https://doi.org/10.1214/aos/1176350142>.

Xu, Y, J Hogan, M Daniels, R Kantor, and A Mwangi. 2025. "Augmentation Samplers for Multinomial Probit Bayesian Additive Regression Trees." *Journal
of Computational and Graphical Statistics* 34 (2): 498–508. <https://doi.org/10.1080/10618600.2024.2388605>.

Yang, Y, H J Wang, and X He. 2016. "Posterior Inference in Bayesian Quantile Regression with Asymmetric Laplace Likelihood." *International
Statistical Review* 84 (3): 327–44. <https://doi.org/10.1111/insr.12114>.

Zhou, Q, and J Liu. 2008. "Extracting Sequence Features to Predict Protein-DNA Interactions: A Comparative Study." *Nucleic Acids Research* 36 (12):
4137–48. <https://doi.org/10.1093/nar/gkn361>.


# Also see

[bartmachine](help:bartmachine); the theory:
[bartmachine_vignette_theory.md](https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md)
