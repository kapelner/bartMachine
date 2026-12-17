# bartMachine <img src="bartMachine/man/figures/logo.png" align="right" height="139" alt="bartMachine hex logo" />

[![CRAN status](https://www.r-pkg.org/badges/version/bartMachine)](https://CRAN.R-project.org/package=bartMachine)
[![R-universe version](https://kapelner.r-universe.dev/bartMachine/badges/version)](https://kapelner.r-universe.dev/bartMachine)
[![R-universe checks](https://kapelner.r-universe.dev/bartMachine/badges/checks)](https://kapelner.r-universe.dev/bartMachine)
[![R-CMD-check](https://github.com/kapelner/bartMachine/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/R-CMD-check.yaml)
[![R codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=r&label=R%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/r)
[![C++ codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=cpp&label=C%2B%2B%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/cpp)
[![Calibration study](https://github.com/kapelner/bartMachine/actions/workflows/calibration-study.yml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/calibration-study.yml)
[![GitHub Actions pkgdown](https://github.com/kapelner/bartMachine/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/pkgdown.yaml)\
![Platforms](https://img.shields.io/badge/platform-linux%20%7C%20macOS%20%7C%20windows-lightgrey)
[![Last commit](https://img.shields.io/github/last-commit/kapelner/bartMachine)](https://github.com/kapelner/bartMachine/commits/master)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
[![DOI](https://img.shields.io/badge/DOI-10.18637%2Fjss.v070.i04-blue)](https://doi.org/10.18637/jss.v070.i04)
[![Try it in your browser](https://img.shields.io/badge/try%20it-in%20your%20browser-2f5d9b)](https://kapelner.github.io/bartMachine/try.html)
[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/kapelner/bartMachine)

A Bayesian Additive Regression Trees (BART) implementation for R, with a C++ engine
Software for Supervised Statistical Learning

Copyright (C) 2026
Adam Kapelner  
Department of Mathematics, Queens College, City University of New York 
& 
Justin Bleich
Department of Statistics, The Wharton School of the University of Pennsylvania

This is an implementation of the algorithm found in Chipman, George, & McCulloch 
[BART: Bayesian Additive Regressive Trees. The Annals of Applied Statistics. 
2010 4(1): 266-298](http://projecteuclid.org/DPubS/Repository/1.0/Disseminate?view=body&id=pdfview_1&handle=euclid.aoas/1273584455 "PDF download of the BART paper") as well as many other features.

Recent News
---------

December, 2026

v2.2.0 (in development) - fits take half to four fifths of the time of v2.1.0 with less memory, and `predict()` for regression a third or less. New options, all off by default: `sparse = TRUE` learns which of many predictors matter, `sample_k = TRUE` samples the leaf prior's `k` instead of cross-validating it, `num_warm_start` starts the chains from good trees, `factor_orders` splits factors into sets of levels, and `bartMachineCV()` can search at random, by successive halving or by Bayesian optimization. Prediction intervals are exact, and the Global SE rule of variable selection keeps its error rate. Details are in `bartMachine/NEWS.md`.

v2.1.0 - all computation is now in C++, so cross-validation, variable importance, variable selection and the permutation tests use all cores, predictions and intervals are faster, and Ctrl+C stops every long call. Arguments have shorter, consistent names (`num_samples`, `conf_level`, `num_permutations`, ...); the old ones work with a warning until 4.0.0. **Several errors are corrected: results of `linearity_test()`, the omnibus `cov_importance_test()` for regression and `interaction_investigator()` from earlier versions should be recomputed.** See [NEWS](bartMachine/NEWS.md).

v2.0.0 - the Java engine is replaced by a C++ engine, so **bartMachine no longer needs Java, rJava or `java.parameters`**. The model is the same: before its random number generator was changed, the new engine reproduced the trees of the Java engine one by one on 32 models. Every model can now be saved with `saveRDS()`, and `bart_machine_import()` reads models exported by 1.4.5. Interaction constraints now apply along the whole path of a tree. See [NEWS](bartMachine/NEWS.md) for the breaking changes and [Moving from 1.x](#moving-from-1x) below.

v1.4.5 - the last release with the Java engine before the C++ port in bartMachine >= 2.0. The MCMC sampler's grow, prune and change steps are corrected so it targets the BART posterior exactly. New features include several chains with `num_chains` (reproducible for any number of cores), `dispersed_starts`, `thin`, and convergence diagnostics with `bart_machine_convergence_diagnostics()` (R-hat, effective sample size, Geweke). The release also adds an optional split-point grid (`num_cuts`), better classification tuning in `bartMachineCV()` (Brier loss and a `k` grid of 0.5, 1, 2), and `bart_machine_export()` to carry models to bartMachine >= 2.0. Models saved by 1.3.4 and later load again. Prediction, cross-validation and wide-data fits are faster, and many bugs are fixed, notably in cross-validation, the permutation tests and the σ² draws. See [NEWS](bartMachine/NEWS.md) for details.

v1.4.4 released - bug fixes (`calc_prediction_intervals()` works on a model loaded into a fresh R session), performance improvements (regression fits are about 1.5-2x faster and allocate about 85-90% less RAM) and more tests (98% coverage of the R code and much of the Java backend).

September, 2026

v1.4.3 released - modernized package metadata, installation documentation, automated checks, and pkgdown deployment; reconciled third-party Java licensing notices.

May, 2026

v1.4.2 released - major speedups using GPU via TornadoVM (see relevant sections below). Additional speedups from multiple R -> Java migrations.
v1.3.5-1.4.1.1 released - major speedups using Java 21+ advancements and "Vector API code" (see benchmark section below), switched from legacy trove package to modern (and maintained) [fastutil](https://github.com/vigna/fastutil) package, verbose flag behavior cleaned up, ggplot2 implementation, argument checks, documentation cleanup tests, testing, multiple benchmarks. The package is faster than the `BART` package but slower than the `dbarts` package for both training and prediction. Note: v1.4.1 has a bug where classification doesn't work. Please upgrade to v1.4.1.1.


The Paper
---------

For a vignette describing the BART model and bartMachine's features, see our [JSS paper](https://www.jstatsoft.org/article/view/v070i04). An updated version, with every example rerun and new sections on multiple chains and convergence diagnostics, reproducibility, exporting models and using models with [bartMan](https://CRAN.R-project.org/package=bartMan) and [bartXViz](https://CRAN.R-project.org/package=bartXViz), ships with the package: `vignette("bartMachine")`.


The Manual
----------

See the [manual](https://github.com/kapelner/bartMachine/blob/master/bartMachine.pdf?raw=true "BART package manual") for detailed information about the 
package's functions and parameters.

 
Setup Instructions
------------------

bartMachine needs R 4.1.0 or later and nothing else: the binaries on CRAN and R-universe work as they are, and to install from source you need the compiler that other R packages need (Rtools on Windows, the Xcode command line tools on macOS).

### Install bartMachine via CRAN

```r
install.packages("bartMachine")
```

### Install the latest bartMachine via R-universe

```r
install.packages(
  "bartMachine",
  repos = c(
    kapelner = "https://kapelner.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)
```

### Install from source

```sh
git clone https://github.com/kapelner/bartMachine.git
cd bartMachine
R CMD INSTALL bartMachine
```

By default the same compiler flags are used everywhere, so that results agree between machines. For a build tuned to your processor, set `BARTMACHINE_PORTABLE=0`:

```sh
BARTMACHINE_PORTABLE=0 R CMD INSTALL bartMachine
```

`bart_machine_build_info()` shows how the installed package was compiled. The other build settings are described at the top of [`bartMachine/configure`](bartMachine/configure).

### Moving from 1.x

* Remove `options(java.parameters = ...)`; it has no effect. Memory is managed by R.
* Models saved by 1.x hold Java objects, which bartMachine >= 2.0 cannot read. In an R library with 1.4.5, write the ones you want to keep with `bart_machine_export(bart_machine, file)`, and read the files here with `bart_machine_import(file)`.
* The same `seed` gives other random draws than in 1.x, so results differ by Monte Carlo error.
* `calc_credible_intervals()` and `calc_prediction_intervals()` name their columns `ci_lower`, `ci_upper` and `pi_lower`, `pi_upper` (without `_bd`).
* `replace_missing_data_with_x_j_bar`, `impute_missingness_with_rf_impute` and `num_rand_samps_in_library` were removed. Use `use_missing_data = TRUE`.
* There is no GPU support in this version; it is planned to return as a CUDA backend.

#### Number of cores

`set_bart_machine_num_cores()` sets how many cores all functions use, including the permutation tests and cross-validation (which used all cores of the machine in 1.x). The default is 1. Set `num_chains` and a `seed` to get the same model whatever the number of cores.

#### Number of chains for large n

When the training set is large, prefer several MCMC chains with fewer draws each to one long chain. Tan, Ronen, Saarinen & Yu ([2024](https://doi.org/10.48550/arXiv.2406.19958)) show that the number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and in their simulations splitting a fixed budget of posterior draws among 2 to 10 chains (each with its own burn-in) lowered the RMSE and improved credible-interval coverage, more so as n grew. In bartMachine, set `num_chains` in `bartMachine()` and keep `num_samples`, which is the total number of draws over all chains, e.g. `bartMachine(X, y, num_chains = 8, seed = 1)`. Every chain repeats the `num_burn_in` burn-in iterations, so chains beyond the number of cores add build time. With a `seed` and `num_chains` the model is the same for any number of cores. By default there is one chain per core, as before.

#### Checking convergence across chains (R-hat)

`bart_machine_convergence_diagnostics()` compares the chains of a model by the rank-normalised split R-hat and the bulk and tail effective sample sizes (ESS) of Vehtari, Gelman, Simpson, Carpenter & Bürkner ([2021](https://doi.org/10.1214/20-BA1221)), for sigma^2 (regression), the number of leaves of the sum of trees, and f(x) at a sample of training rows, and it flags R-hat above 1.01. It is written in base R and agrees with the [posterior](https://cran.r-project.org/package=posterior) package. `summary()` shows the R-hat of sigma^2 (the number of leaves for classification) and `plot_convergence_diagnostics()` puts it in the sigma^2 plot. Among the BART packages on CRAN, none of BART, dbarts, BayesTree, stochtree and flexBART computes R-hat or ESS (BART has the within-chain Geweke test, `gewekediag()`). Build the model with several chains to check it:

```r
bart_machine = bartMachine(X, y, num_chains = 4, seed = 1)
bart_machine_convergence_diagnostics(bart_machine)
```

The chains all start from stumps (`dispersed_starts = FALSE`). Chains with a common start could in principle agree and share a bias, but the package's study on the calibration datasets (summarised in [FINISHED.md](FINISHED.md)) found no such bias: chains forgot their start within about 25 iterations. `dispersed_starts = TRUE` did not make non-convergence easier to see (it raised R-hat in about half the fits and lowered it in the rest), did not improve accuracy, and was 3 to 9% worse with 1000 predictors.

BART chains mix slowly, so R-hat is often above 1.01 at the default chain lengths; more burn-in (`num_burn_in`) and more draws per chain bring it down. The same function also reports, for each quantity, the largest Geweke (1992) |z| over the chains (column `geweke_z_max`, flagged above 1.96 in `geweke_flag`), a within-chain test comparing the first 10% of each chain's draws with the last 50% that works even with one chain and agrees with `coda::geweke.diag()`.

For AI agents and assistants
------------------

* **Docs for language models**: [llms.txt](https://kapelner.github.io/bartMachine/llms.txt) and every help page as plain text in [llms-full.txt](https://kapelner.github.io/bartMachine/llms-full.txt).
* **Agent Skill**: [`skills/bartmachine/SKILL.md`](skills/bartmachine/SKILL.md), with [tested recipes](skills/bartmachine/references/recipes.md) for the common tasks.
* **MCP server**: [`mcp/`](mcp/) lets agents that don't write R fit models and predict with intervals.
* **Claude Code plugin** (the skill and the MCP server): `/plugin marketplace add kapelner/bartMachine`, then `/plugin install bartmachine@bartmachine`.
* **Working on this repository**: read [`AGENTS.md`](AGENTS.md) and [`CONTRIBUTING.md`](CONTRIBUTING.md).

Acknowledgements
------------------

We thank Ed George, Abba Krieger, Shene Jensen and Richard Berk for helpful discussions. We thank Matt Olson for pointing out an important memory issue. We thank claude, codex and gemini for helping code v1.4+.
