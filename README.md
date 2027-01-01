# bartMachine <img src="R/man/figures/logo.png" align="right" height="139" alt="bartMachine hex logo" />

[![CRAN downloads per month](https://cranlogs.r-pkg.org/badges/bartMachine)](https://cran.r-project.org/package=bartMachine)
[![CRAN downloads, total](https://cranlogs.r-pkg.org/badges/grand-total/bartMachine)](https://cran.r-project.org/package=bartMachine)
[![languages](https://github.com/kapelner/bartMachine/actions/workflows/languages.yml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/languages.yml)
[![cpp-checks](https://github.com/kapelner/bartMachine/actions/workflows/cpp-checks.yaml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/cpp-checks.yaml)
[![R-CMD-check](https://github.com/kapelner/bartMachine/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/R-CMD-check.yaml)
[![C++ codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=cpp&label=C%2B%2B%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/cpp)
[![R codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=r&label=R%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/r)
[![Python codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=python&label=Python%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/python)
[![JavaScript codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=javascript&label=JavaScript%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/javascript)
[![Java codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=java&label=Java%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/java)
[![C# codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=csharp&label=C%23%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/csharp)
[![Julia codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=julia&label=Julia%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/julia)
[![Rust codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=rust&label=Rust%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/rust)
[![Go codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=go&label=Go%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/go)
[![Ruby codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=ruby&label=Ruby%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/ruby)
[![PHP codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=php&label=PHP%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/php)
[![Swift codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=swift&label=Swift%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/swift)
[![Erlang codecov](https://img.shields.io/codecov/c/github/kapelner/bartMachine/master?flag=erlang&label=Erlang%20codecov)](https://app.codecov.io/gh/kapelner/bartMachine/flags/erlang)
[![Calibration study](https://github.com/kapelner/bartMachine/actions/workflows/calibration-study.yml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/calibration-study.yml)
[![Calibration study, extended](https://github.com/kapelner/bartMachine/actions/workflows/calibration-extended.yml/badge.svg)](https://github.com/kapelner/bartMachine/actions/workflows/calibration-extended.yml)\
![Platforms](https://img.shields.io/badge/platform-linux%20%7C%20macOS%20%7C%20windows-lightgrey)
[![Last commit](https://img.shields.io/github/last-commit/kapelner/bartMachine)](https://github.com/kapelner/bartMachine/commits/master)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
[![DOI](https://img.shields.io/badge/DOI-10.18637%2Fjss.v070.i04-blue)](https://doi.org/10.18637/jss.v070.i04)
[![Try it in your browser](https://img.shields.io/badge/try%20it-in%20your%20browser-2f5d9b)](https://kapelner.github.io/bartMachine/try.html)
[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/kapelner/bartMachine)

Bayesian Additive Regression Trees (BART): one C++ engine, with packages for 15 languages

Copyright (C) 2026
Adam Kapelner
Department of Mathematics, Queens College, City University of New York

bartMachine implements the algorithm of Chipman, George & McCulloch, [BART: Bayesian Additive Regression Trees. The Annals of Applied
Statistics, 2010, 4(1): 266-298](http://projecteuclid.org/DPubS/Repository/1.0/Disseminate?view=body&id=pdfview_1&handle=euclid.aoas/1273584455 "PDF download of the BART paper"), and much more: classification with two or more classes, ordinal and censored responses, missing data,
causal effects (including Bayesian causal forests), survival, competing risks and recurrent events, hurdle models, counts, cross-validation,
variable importance and selection, interaction detection, partial dependence, and convergence diagnostics over several chains.

All of it is computed in one engine written in C++17 ([`R/src`](R/src)). Each language package is a thin layer that checks
arguments, converts data and calls that engine. So every language gives the same model and the same numbers:

* **The same seed gives the same bits** in every language, on every platform, for any number of threads.
* **One model file for all**: a model saved in one language loads in every other (`model.bart`, specified in
  [`R/inst/model_file_format.md`](R/inst/model_file_format.md)). A model fitted in R can be served from Go, Java or JavaScript.
* **The same tests**: every package must reproduce the reference models of [`bindings/reference`](bindings/reference) bit for bit: the
  predictions, the intervals, every posterior draw and the bytes of the saved file.


Languages
---------

| Language | Package | Getting started |
|---|---|---|
| C / C++ | the engine and its interface, [`bindings/`](bindings/) | [`bindings/README.md`](bindings/README.md) |
| R | `bartMachine` on GitHub and [R-universe](https://kapelner.r-universe.dev/bartMachine) (CRAN has [1.4.4](https://CRAN.R-project.org/package=bartMachine)) | [below](#r), `vignette("bartMachine")` |
| Python | `bartmachine` ([`python/`](python/)), with scikit-learn estimators | [`python/README.md`](python/README.md) |
| JavaScript | `bartmachine` for Node and the browser (WebAssembly) ([`javascript/`](javascript/)) | [`javascript/README.md`](javascript/README.md) |
| Java | `io.github.kapelner:bartmachine` ([`java/`](java/)) | [`java/README.md`](java/README.md) |
| C# | `BartMachine` ([`csharp/`](csharp/)) | [`csharp/README.md`](csharp/README.md) |
| Julia | `BartMachine.jl` ([`julia/`](julia/)), with model types for MLJ | [`julia/README.md`](julia/README.md) |
| MATLAB / Octave | `bartmachine` ([`matlab/`](matlab/)) | [`matlab/README.md`](matlab/README.md) |
| Rust | `bartmachine` ([`rust/`](rust/)) | [`rust/README.md`](rust/README.md) |
| Go | `github.com/kapelner/bartMachine/go/v2` ([`go/`](go/)) | [`go/README.md`](go/README.md) |
| Ruby | `bartmachine` ([`ruby/`](ruby/)) | [`ruby/README.md`](ruby/README.md) |
| PHP | `kapelner/bartmachine` ([`php/`](php/)) | [`php/README.md`](php/README.md) |
| Swift | `BartMachine` ([`swift/`](swift/)) | [`swift/README.md`](swift/README.md) |
| Erlang | `bartmachine` ([`erlang/`](erlang/)) | [`erlang/README.md`](erlang/README.md) |
| Stata | `bartmachine` ([`stata/`](stata/)), a native plugin | [`stata/README.md`](stata/README.md) |

Every package has the version of the engine it holds: the packages of 2.4.x hold an engine of 2.4, give the same results for a seed and
read the model files of every earlier 2.4.x. A later 2.4.x may add features (a fix to one language alone raises only that package's last number). Version 2.3.0 is released for R only, on GitHub and
R-universe; the others are to come to their registries (PyPI, npm, Maven Central, nuget.org, ...) with version 2.4.0: until then each README says how to
build and install it from this repository, and
[`scripts/install_all_language_packages.sh`](scripts/install_all_language_packages.sh) installs all of them for the current user.

The same model in four languages:

```python
import bartmachine                                            # Python
model = bartmachine.bart_machine(X, y, seed=1, num_chains=4)
model.calc_prediction_intervals(X_new, conf_level=0.9)
model.bart_machine_save("model.bart")
```

```r
library(bartMachine)                                          # R
model = bart_machine_load("model.bart")                       # the model saved by Python
calc_prediction_intervals(model, X_new, conf_level = 0.9)
```

```julia
using BartMachine                                             # Julia
model = bart_machine(X, y; seed = 1, num_chains = 4)          # the same seed: the same model, bit for bit
calc_prediction_intervals(model, X_new; conf_level = 0.9)
```

```go
loaded, err := bartmachine.BartMachineLoad("model.bart")      // Go
model := loaded.(*bartmachine.Model)
intervals, err := model.CalcPredictionIntervals(ctx, newData, 0.9, 0)
```


Recent News
-----------

December, 2026

v2.3.0 (on GitHub and R-universe, not on CRAN) - bartMachine is an engine with packages for 15 languages, which share one model file: a model saved in any
language loads in every other, and the same seed gives the same model everywhere. Saved models are about a third of
their former size. New models: causal effects and Bayesian causal forests, discrete-time survival, competing risks, recurrent
events, hurdle models, multiclass classification (three methods), ordinal, heteroskedastic and censored responses, and a linear part
with random intercepts. Details are in [CHANGELOG.md](CHANGELOG.md), [`R/NEWS.md`](R/NEWS.md) and each language's
`CHANGELOG.md`.

v2.2.0 - fits take half to four fifths of the time of v2.1.0 with less memory, and `predict()` for regression a third or less. New
options, all off by default: `sparse = TRUE` learns which of many predictors matter, `sample_k = TRUE` samples the leaf prior's `k`
instead of cross-validating it, `num_warm_start` starts the chains from good trees, `factor_orders` splits factors into sets of levels,
and `bartMachineCV()` can search at random, by successive halving or by Bayesian optimization. Prediction intervals are exact, and the
Global SE rule of variable selection keeps its error rate.

v2.1.0 - all computation is now in C++, so cross-validation, variable importance, variable selection and the permutation tests use all
cores, predictions and intervals are faster, and Ctrl+C stops every long call. Arguments have shorter, consistent names (`num_samples`,
`conf_level`, `num_permutations`, ...); the old ones work with a warning until 4.0.0. **Several errors are corrected: results of
`linearity_test()`, the omnibus `cov_importance_test()` for regression and `interaction_investigator()` from earlier versions should be
recomputed.**

v2.0.0 - the Java engine is replaced by a C++ engine, so **bartMachine no longer needs Java, rJava or `java.parameters`**. The model is
the same: before its random number generator was changed, the new engine reproduced the trees of the Java engine one by one on 32
models. Interaction constraints now apply along the whole path of a tree. See [Moving from 1.x](#moving-from-1x) below.

v1.4.5 - the last release with the Java engine. The MCMC sampler's grow, prune and change steps are corrected so it targets the BART
posterior exactly. It adds several chains (`num_chains`, reproducible for any number of cores), `dispersed_starts`, `thin`, convergence
diagnostics (R-hat, effective sample size, Geweke), a split-point grid (`num_cuts`), better classification tuning in `bartMachineCV()`,
and `bart_machine_export()` to carry models to bartMachine >= 2.0.

Releases before 1.4.5 are described in [`R/NEWS.md`](R/NEWS.md).


The Paper
---------

For a description of the BART model and bartMachine's features, see our [JSS paper](https://www.jstatsoft.org/article/view/v070i04). An
updated version, with every example rerun and new sections on multiple chains and convergence diagnostics, reproducibility, exporting
models and using models with [bartMan](https://CRAN.R-project.org/package=bartMan) and [bartXViz](https://CRAN.R-project.org/package=bartXViz),
ships with the R package (`vignette("bartMachine")`), and [`bindings/vignette`](bindings/vignette) has its counterpart in every other
language, with the same numbers.


Using the sampler well
----------------------

These hold in every language; the arguments are named as in R (Python `num_chains`, Java `numChains`, MATLAB `'NumChains'`, ...).

#### Several chains for large n

When the training set is large, prefer several MCMC chains with fewer draws each to one long chain. Tan, Ronen, Saarinen & Yu
([2024](https://doi.org/10.48550/arXiv.2406.19958)) show that the number of iterations the BART sampler needs to reach the region of high
posterior probability grows with n, and in their simulations splitting a fixed budget of posterior draws among 2 to 10 chains (each with
its own burn-in) lowered the RMSE and improved credible-interval coverage, more so as n grew. Set `num_chains` and keep `num_samples`,
which is the total number of draws over all chains. Every chain repeats the `num_burn_in` burn-in iterations, so chains beyond the number
of cores add build time. With a `seed` and `num_chains` the model is the same for any number of cores or threads.

#### Checking convergence across chains (R-hat)

The convergence diagnostics compare the chains of a model by the rank-normalised split R-hat and the bulk and tail effective sample
sizes (ESS) of Vehtari, Gelman, Simpson, Carpenter & Bürkner ([2021](https://doi.org/10.1214/20-BA1221)), for sigma^2 (regression), the
number of leaves of the sum of trees, and f(x) at a sample of training rows, and flag R-hat above 1.01. They agree with the
[posterior](https://cran.r-project.org/package=posterior) package. They also report, for each quantity, the largest Geweke (1992) |z| over
the chains, a within-chain test that works even with one chain and agrees with `coda::geweke.diag()`. Among the BART packages on CRAN,
none of BART, dbarts, BayesTree, stochtree and flexBART computes R-hat or ESS.

BART chains mix slowly, so R-hat is often above 1.01 at the default chain lengths. More burn-in and more draws per chain bring it down, but can
predict better or worse: compare settings by their error on held-out data (`k_fold_cv()`, or `summary()` with `new_data` and `new_y`), not by R-hat.
The chains all start from stumps. The package's study on the calibration datasets (summarised in [FINISHED.md](FINISHED.md)) found that
chains forgot their start within about 25 iterations, and that dispersed starts did not make non-convergence easier to see.


R
-

The R package needs R 4.1.0 or later and nothing else, so no Java. Version 2.3.0 is on GitHub and R-universe; CRAN still has 1.4.4, an older version with the Java
engine. The binaries on R-universe work as they are, and to install from source, as from GitHub, you need the compiler that other R packages need (Rtools on
Windows, the Xcode command line tools on macOS).

```r
install.packages("bartMachine",                               # the latest version, from R-universe
  repos = c(kapelner = "https://kapelner.r-universe.dev", CRAN = "https://cloud.r-project.org"))
remotes::install_github("kapelner/bartMachine", ref = "v2.3.0", subdir = "bartMachine")   # this version, from GitHub
```

In versions after 2.3.0 the R package is in the folder `R/`, so the development version needs another `subdir`:
`remotes::install_github("kapelner/bartMachine", subdir = "R")`.

From a clone of this repository:

```sh
R CMD INSTALL R   # R/ is the folder of the R package, bartMachine
```

By default the same compiler flags are used everywhere, so that results
agree between machines; `BARTMACHINE_PORTABLE=0 R CMD INSTALL R` tunes the build to your processor (the other settings are at
the top of [`R/configure`](R/configure), and `bart_machine_build_info()` shows how the installed package was built).
The [manual](https://github.com/kapelner/bartMachine/blob/master/bartMachine.pdf?raw=true "BART package manual") describes every function.

R models can be kept two ways: `bart_machine_save()` writes the model file that every language reads, and `saveRDS()` keeps the whole R
object (training data and in-sample results included), for R only.

#### Moving from 1.x

* Remove `options(java.parameters = ...)`; it has no effect.
* Models saved by 1.x hold Java objects, which bartMachine >= 2.0 cannot read. Write the ones you want to keep to a file with 1.4.5, which is on GitHub only, and
  read the files here with `bart_machine_import(file)`. 1.4.5 needs Java 21 or later; put it in an R library of its own:

  ```r
  dir.create("bart145"); .libPaths(c("bart145", .libPaths()))
  remotes::install_github("kapelner/bartMachine", ref = "v1.4.5", subdir = "bartMachine")
  options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector"))   # before the package is loaded
  library(bartMachine)
  bart_machine_export(readRDS("old_model.rds"), "portable.rds")
  ```
* The same `seed` gives other random draws than in 1.x, so results differ by Monte Carlo error.
* `calc_credible_intervals()` and `calc_prediction_intervals()` name their columns `ci_lower`, `ci_upper` and `pi_lower`, `pi_upper`
  (without `_bd`).
* `replace_missing_data_with_x_j_bar`, `impute_missingness_with_rf_impute` and `num_rand_samps_in_library` were removed. Use
  `use_missing_data = TRUE`.
* `set_bart_machine_num_cores()` sets how many cores all functions use (the default is 1); set `num_chains` and a `seed` to get the same
  model whatever the number of cores.
* Prediction on a GPU (NVIDIA, AMD, Intel, Apple) is off by default and needs a library that is built separately: see
  [`gpu/README.md`](gpu/README.md).


For AI agents and assistants
----------------------------

* **Docs for language models**: [llms.txt](https://kapelner.github.io/bartMachine/llms.txt) and every help page as plain text in
  [llms-full.txt](https://kapelner.github.io/bartMachine/llms-full.txt).
* **Agent Skill**: [`skills/bartmachine/SKILL.md`](skills/bartmachine/SKILL.md), with [tested recipes](skills/bartmachine/references/recipes.md)
  for the common tasks, in R and in the 13 other languages.
* **MCP server**: comes with the package; `Rscript -e "bartMachine::mcp_serve()"` lets agents fit models and predict with intervals
  without writing code ([`mcp/`](mcp/) has the client setup).
* **Claude Code plugin** (the skill and the MCP server): `/plugin marketplace add kapelner/bartMachine`, then
  `/plugin install bartmachine@bartmachine`.
* **Working on this repository**: read [`AGENTS.md`](AGENTS.md) and [`CONTRIBUTING.md`](CONTRIBUTING.md).


Acknowledgements
----------------

We thank Ed George, Abba Krieger, Shene Jensen and Richard Berk for helpful discussions. We thank Matt Olson for pointing out an
important memory issue. We thank claude, codex and gemini for helping code v1.4+.
