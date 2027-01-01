<!-- only stata -->
<!-- smcl: {smcl} -->
<!-- smcl version -->
<!-- smcl: {* Made by stata/tests/vignette_run.py from stata/tests/vignette.src.md (through vignette_help.smcl) and the outputs of bartmachine_vignette.do: do not edit.}{...} -->
<!-- smcl: {vieweralsosee "bartmachine" "help bartmachine"}{...} -->
<!-- smcl: {viewerjumpto "Fitting and checking a regression model" "bartmachine_vignette##regression"}{...} -->
<!-- smcl: {viewerjumpto "Features for classification" "bartmachine_vignette##classification"}{...} -->
<span class="err">BETA: this package and this vignette run in StataNow 19.5 MP on Linux and Windows, where the vignette's numbers equal R's;</span> <span
class="err">not yet tried in {{lang}} 14 to 18 or on macOS.</span> The outputs below are those of the commands of
`bartmachine_vignette.do` through the plugin that the ado files call, run with a stand-in for {{lang}} by `stata/tests/vignette_run.py`. The outputs
of {{lang}}'s own commands (import, generate, summarize, list, count, matrix list) were computed by that script in Python and are shown in a
plain form, not in {{lang}}'s layout. Please report what fails, and what works, at <https://github.com/kapelner/bartMachine/issues>.
<!-- end only -->
<!-- only matlab -->
# The vignette: bartMachine in {{lang}} and Octave
<!-- end only -->
<!-- only python -->
<!-- The source of docs/vignette.ipynb: python docs/make_vignette.py builds the notebook from it. Edit this file, not the notebook. -->
<!-- end only -->
<!-- only python matlab stata -->

<!-- end only -->
<!-- only stata -->
# Title
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->
# The vignette: bartMachine in {{lang}}
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python stata -->

<!-- end only -->
<!-- only stata -->
<!-- smcl: {p2colset 5 29 31 2}{...} -->
<!-- smcl: {p2col:{cmd:bartmachine_vignette} {hline 2}}The vignette of bartMachine in Stata: BART for data analysis, with the examples of R's article{p_end} -->
<!-- smcl: {p2colreset}{...} -->

<!-- end only -->
This is the counterpart in {{lang}} of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression
Trees* (Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought
up to date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the {{go rust java csharp php
erlang ruby javascript swift python matlab: code,}} {{stata: commands and}} outputs {{go rust java csharp php erlang ruby javascript swift python
matlab: and figures}} of the {{go: package `github.com/kapelner/bartMachine/go/v2`.}} {{rust: crate `bartmachine`.}} {{java: package
`io.github.kapelner:bartmachine`.}} {{csharp swift: package `BartMachine`.}} {{php: package `kapelner/bartmachine`.}} {{erlang: application
`bartmachine`.}} {{ruby: gem `bartmachine`.}} {{javascript python: package `bartmachine`.}} {{matlab: toolbox `bartmachine`, for {{lang}} and GNU
Octave.}} {{stata: {{lang}} package `bartmachine`.}}

<!-- only matlab -->
This page is a script in {{lang}}'s publishing markup, `doc/Vignette.m`, which `doc/make_vignette.py` writes from the Markdown of
`doc/vignette.src.md`. With the folder that holds `+bartmachine` on the path, `publish('Vignette.m')` in {{lang}}, run from the folder `doc`, runs
every block of code in order and makes a page with what they printed and their figures; Octave runs it with `run('Vignette.m')`.
`doc/check_vignette.py` runs the script in Octave and compares every number that it checks with the same number printed by R's vignette
(`bindings/vignette/r_outputs.txt` in the repository): the engine is the same, so the numbers are the same. The small functions that the script uses
besides the toolbox (to read the CSV files, to summarize a model as R's `print` does, and the like) are in `doc/private`.
<!-- end only -->
<!-- only javascript -->
It is made from `docs/vignette.src.md` by `node scripts/build_vignette.mjs`, which runs every {{lang}} block in order, in one module. The figures are
the package's own, rendered by the engine into PNG files.
<!-- end only -->
<!-- only go -->
Every block of code below is run by the test `vignette_test.go`, which has the blocks word for word (blocks that declare types and functions at the
level of the file, the others in the order of this page in one test function).
<!-- end only -->
<!-- only rust -->
Every block of code below is run by the test `bartmachine/tests/vignette.rs`, which has the blocks word for word.
<!-- end only -->
<!-- only java -->
Every block of code below is run by `docs/run_vignette.py`, with the versions in [TESTED.md](../TESTED.md).
<!-- end only -->
<!-- only csharp -->
Every block of code below is run by the script `docs/run_vignette.py`, which has the blocks word for word (as one program with top-level statements,
in the order of this page), with the versions in [TESTED.md](../TESTED.md).
<!-- end only -->
<!-- only php -->
Every block of code below is run by `docs/run_vignette.py`, which runs the blocks word for word, in the order of this page, as one script, with the
versions in [TESTED.md](../TESTED.md).
<!-- end only -->
<!-- only erlang -->
The blocks of code below are expressions as in the shell, each block using the variables of those before it. The test
`test/bartmachine_vignette_tests.erl` reads them from this page and evaluates them in order.
<!-- end only -->
<!-- only ruby -->
Every block of code below is run, in order and in one program, when this page is built. It is made from `guide/vignette.src.md` by
`ruby -Ilib guide/build_vignette.rb`.
<!-- end only -->
<!-- only swift -->
Every block of code below is run by `Scripts/run_vignette.py`, as one program, with the versions in
[TESTED.md](https://github.com/kapelner/bartMachine/blob/master/swift/TESTED.md).
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->
{{go rust java csharp php erlang ruby javascript swift: The output under a}} {{python: Every}} block {{python: of code below}} is {{go rust java
csharp php erlang ruby javascript swift: what it printed,}} {{python: run by `docs/check_vignette.py`, which runs this notebook}} and {{go rust
erlang: the test}} {{java csharp php swift: the script}} {{ruby: `guide/check_vignette.py`, which builds the page,}} {{javascript: `scripts/check_vignette.py`}} compares every number {{java php swift: of the blocks marked for it}} {{python: that it shows}} with the same number
printed by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the engine is the same, so the numbers are
the same.
<!-- end only -->
<!-- only stata -->
Every block of commands below is in the do-file `bartmachine_vignette.do` (`net get bartmachine` copies it), in the order of this page. The output
under a block is what it printed when `stata/tests/vignette_run.py` ran it, and that script compares every number in it with the same number printed
by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the digits that R prints: the engine is the same, so the numbers are the
same.
<!-- end only -->
<!-- only go -->
The test builds a few hundred models, so it has a build tag of its own:
<!-- end only -->
<!-- only rust -->
The test builds a few hundred models, so it is not run by `cargo test` unless asked for:
<!-- end only -->
<!-- only erlang -->
The test builds a few hundred models, so it runs only when asked for, from `erlang/` in a checkout of the repository:
<!-- end only -->

<!-- only matlab stata -->
Where the {{matlab: toolbox}} {{stata: package}} has no counterpart of an R function, this page says so; where a few {{matlab: lines of}} {{lang}}
{{stata: commands}} make one, they are shown. Left out, as they concern R alone: the changes since the original publication, backwards compatibility
with the Java versions of bartMachine, and the interoperability with other R packages and with AI assistants. The calibration study of R's
vignette, which compares bartMachine with other R packages, is in the repository's `calibration-report.md` (see *Calibration and other packages*).
<!-- end only -->
<!-- only erlang -->
```sh
BARTMACHINE_VIGNETTE=1 rebar3 eunit --module=bartmachine_vignette_tests
```
<!-- end only -->
<!-- only rust -->
```sh
cargo test --release --test vignette -- --ignored
```
<!-- end only -->
<!-- only go -->
```sh
go test -tags vignette -run Vignette -timeout 0 .
```
<!-- end only -->
<!-- only go rust erlang matlab stata -->

<!-- end only -->
<!-- only matlab -->
Copyright (c) 2014 Adam Kapelner, MIT license.
<!-- end only -->
<!-- only ruby javascript -->
The overview of BART (the model, its priors, the posterior and classification) and the appendix on the Metropolis-Hastings steps do not depend on the
language: they are in [vignette_theory.md](vignette_theory.md), copied from R's vignette with its {{ruby: mathematics, which YARD does not show and
GitHub does. The build copies that file from}} {{javascript: mathematics. Read its first part, "Overview of BART", before}} the {{ruby: repository
(`bindings/vignette/theory.md`); it}} {{javascript: features below; its second part, "Sampling to Modify Tree Structure",}} is {{ruby: not written by
hand.}} {{javascript: the appendix.}}
<!-- end only -->
<!-- only ruby javascript matlab stata -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->
Where the {{go java csharp php javascript swift python: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} has no counterpart of an R
function, this page says so; where a few lines of {{lang}} make one, they are shown. Left out, as they concern R alone: the changes since the original
publication, backwards compatibility with the Java versions of bartMachine, and the interoperability with other R packages and with AI assistants.
The calibration study of R's vignette, which compares bartMachine with other R packages, is in the repository's `calibration-report.md` (see
*Calibration and other packages*).

<!-- end only -->
<!-- only swift -->
## Introduction
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Introduction
<!-- end only -->

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this {{go
java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} calls the same
engine from {{go: {{lang}} through cgo.}} {{rust javascript: {{lang}}.}} {{java: {{lang}} through the Foreign Function and Memory API.}} {{csharp: {{lang}} through P/Invoke.}} {{php: {{lang}} through the FFI extension.}} {{erlang: {{lang}}, as a NIF on the dirty CPU schedulers.}} {{ruby: {{lang}}
through a C++ extension.}} {{swift: {{lang}} through its C interface.}} {{python: {{lang}} through a compiled extension module.}} {{matlab: {{lang}}
and Octave through a MEX file.}} {{stata: {{lang}}, as a plugin.}} Models are built, and everything computed from them, by the same code as in R: a
model with a seed and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and
prediction intervals, plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich
et al. 2014), informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

<!-- only stata -->
[bartmachine](help:bartmachine) describes the commands of the {{lang}} package; it needs {{lang}} 14.1 or later. Run the do-file from the folder
`stata` of a checkout of the repository, which has the data of R's vignette in `../bindings/vignette/data`.
<!-- end only -->
<!-- only matlab -->
The toolbox puts that engine behind {{lang}} functions, and runs in GNU Octave too. Data are numeric matrices, tables ({{lang}}) or structs with a
field per column; columns of texts (cellstr, string, categorical) are factors. No other toolbox is needed.
<!-- end only -->
<!-- only python -->
`bartmachine` puts that engine behind NumPy. Data are NumPy arrays, pandas data frames or dicts of columns; columns of text and pandas categoricals
are factors. pandas, scikit-learn and matplotlib are used if they are there; this vignette uses pandas, matplotlib, and SciPy for two classical tests
that R's summary of a model prints.
<!-- end only -->
<!-- only javascript -->
`bartmachine` puts that engine into Node as a compiled addon, and into browsers as WebAssembly, with one API. Data are objects of columns, arrays of
records or rows of numbers; a column of strings is a factor, and `null`, `undefined` and `NaN` are missing values. Every call that computes returns a
promise and runs on a thread of Node's pool, so {{lang}} goes on meanwhile.
<!-- end only -->
<!-- only ruby -->
The gem puts that engine behind plain {{lang}} objects. Data are a Hash with a column per name (Arrays); a column of Strings is a factor, and `nil` is
a missing value. Results are Arrays and Hashes. {{lang}} has no graphics of its own, so the engine draws the plots of the R package as PNG files.
<!-- end only -->
<!-- only erlang -->
```sh
# rebar.config
{deps, [bartmachine]}.
```
<!-- end only -->
<!-- only php -->
The package needs {{lang}} 8.1 or later with the extension `ffi`:
<!-- end only -->
<!-- only csharp -->
**Installing.** .NET 8 or later:
<!-- end only -->
<!-- only java -->
Building models is parallel (the Gibbs chains run on several threads), and so are prediction, cross-validation, the permutation tests and variable
selection.
<!-- end only -->
<!-- only rust -->
```toml
[dependencies]
bartmachine = "2.4"
```
<!-- end only -->
<!-- only go -->
```sh
go get github.com/kapelner/bartMachine/go/v2
```
<!-- end only -->

<!-- only matlab -->
Put the folder that holds `+bartmachine` on the path, and compile the MEX file once with `make`, which needs a C++17 compiler, and nothing else. In a
checkout of the repository the engine's sources are copied first: `python3 bindings/vendor.py matlab/engine`.
<!-- end only -->
<!-- only python -->
```
pip install bartmachine                 # once the package is on PyPI
pip install pandas matplotlib scipy     # what this vignette uses besides
```
<!-- end only -->
<!-- only swift -->
**Installing.** Add the package to the dependencies of yours, and `BartMachine` to those of your target; the README says how the engine comes with
it. <doc:Guide> is a shorter introduction; this vignette is the long one. The code below is one program, which starts with `import BartMachine` and
`import Foundation`.
<!-- end only -->
<!-- only javascript -->
```
npm install bartmachine        # once the package is on npm
```
<!-- end only -->
<!-- only ruby -->
    gem install bartmachine        # once the gem is on RubyGems.org
<!-- end only -->
<!-- only php -->
```sh
composer require kapelner/bartmachine
```
<!-- end only -->
<!-- only csharp -->
```sh
dotnet add package BartMachine
```
<!-- end only -->
<!-- only java -->
**Installing.** {{lang}} 22 or later. With Maven:
<!-- end only -->
<!-- only go rust erlang -->
The {{go: first}} build compiles the {{go rust: engine,}} {{erlang: engine with `make`,}} which needs a C++17 compiler and {{go: `CGO_ENABLED=1`,
and}} nothing else.
<!-- end only -->

<!-- only stata -->
# Overview of BART
<!-- end only -->
<!-- only matlab -->
```
addpath('/path/to/bartMachine/matlab')
make
```
<!-- end only -->
<!-- only python -->
From a checkout of the repository, with a C++17 compiler and CMake: `python3 bindings/vendor.py python/engine`, then `pip install ./python`.
<!-- end only -->
<!-- only swift -->
**Math.** DocC shows no formulas, so the overview of BART and the appendix, which are mostly formulas, are in
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md), and the formulas of this article are written as plain text.
<!-- end only -->
<!-- only ruby -->
From a checkout of the repository: `cd ruby; bundle install; bundle exec rake compile` (see the README).
<!-- end only -->
<!-- only erlang -->
<!-- theory.md: overview (copied by guides/vignette_tool.py from bindings/vignette/theory.md: do not edit by hand) -->
<!-- end only -->
<!-- only php -->
The [README](../README.md) says where the native library comes from, and the [guide](guide.md) is a shorter introduction; this vignette is the long
one. The code below is one script that uses
`Kapelner\BartMachine\{Bart, DataTable, Interactions, Matrix, Model, Options, Plots, Response, VariableImportance}`, run with `php -d ffi.enable=1`.
<!-- end only -->
<!-- only java -->
```xml
<dependency>
  <groupId>io.github.kapelner</groupId>
  <artifactId>bartmachine</artifactId>
  <version>2.4.0</version>
</dependency>
```
<!-- end only -->
<!-- only java php ruby swift python matlab stata -->

<!-- end only -->
<!-- only stata -->
BART models a response as a sum of many small regression trees plus normal noise, $y = T_1(\mathbf{x}) + \dots + T_m(\mathbf{x}) + \varepsilon$.
Priors keep every tree small (a node at depth $d$ splits with probability $\alpha(1 + d)^{-\beta}$), shrink the leaf values toward the center of the
response ($k$ sets how much), and put an inverse gamma prior on the variance $\sigma^2$ of the noise ($\nu$ and $q$). A Gibbs sampler draws each tree
in turn, given the others, by Metropolis-Hastings steps that grow, prune or change it, and then $\sigma^2$. The draws after a burn-in are the
posterior: their average is the prediction, and their spread gives credible intervals. For two classes the trees model the probit of the probability
of one of them.
<!-- end only -->
<!-- only python matlab -->
<!-- theory overview -->
<!-- end only -->
<!-- only swift -->
## Overview of BART
<!-- end only -->
<!-- only java -->
The jar holds the engine for Linux, macOS and Windows. Start {{lang}} with `--enable-native-access=ALL-UNNAMED`. The [guide](guide.md) is a shorter
introduction; this vignette is the long one.
<!-- end only -->
<!-- only csharp -->
The package holds the engine for Linux, macOS and Windows. The [guide](guide.md) is a shorter introduction; this vignette is the long one. The code
below is a program with top-level statements (it uses `System.Globalization` and `BartMachine`).
<!-- end only -->
<!-- only java csharp ruby javascript swift stata -->

<!-- end only -->
<!-- only stata -->
SMCL shows no typeset formulas. The overview of BART of R's vignette, with its formulas, is in the Markdown file
[bartmachine_vignette_theory.md](https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md), beside this file in the
repository (copied there from R's vignette by a script), together with the appendix on the Metropolis-Hastings steps.
<!-- end only -->
<!-- only swift -->
The overview of BART (the model, its priors, the posterior and classification) is in
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md), its first part, with its formulas.
<!-- end only -->
<!-- only ruby -->
# Overview of BART
<!-- end only -->
<!-- only java csharp php -->
<!-- theory part 1 -->
<!-- end only -->
<!-- only rust -->
<!-- theory.md: overview (copied by docs/fill_theory.py from bindings/vignette/theory.md: do not edit by hand) -->
<!-- end only -->
<!-- only go -->
<!-- theory.md: overview (copied by docs/vignette_tool.py from bindings/vignette/theory.md: do not edit by hand) -->
<!-- end only -->
<!-- only go rust java csharp php erlang python matlab -->
<!-- generated -->
<!-- end only -->
<!-- only python matlab -->
<!-- end theory overview -->
<!-- end only -->
<!-- only java csharp php -->
<!-- end theory part 1 -->
<!-- end only -->
<!-- only go rust erlang -->
<!-- end of theory.md -->
<!-- end only -->
<!-- only go rust java csharp php erlang ruby swift python matlab stata -->

<!-- end only -->
<!-- only stata -->

<!-- end only -->
<!-- only ruby -->
See [vignette_theory.md](vignette_theory.md), sections "Overview of BART", "Priors and Likelihood", "Posterior Distribution and Prediction" and "BART
for Classification". In short: y = T_1(x) + ... + T_m(x) + e, a sum of m regression trees plus normal noise with variance sigma^2; priors keep every
tree small, and a Metropolis-within-Gibbs sampler draws the trees and sigma^2 from their posterior, one tree at a time on the residuals of the others.
For a response with two classes the sum of trees is the probit of the probability of one of them.

<!-- end only -->
<!-- only swift -->
## How bartMachine works

### Speed improvements and parallelization
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# How bartMachine works

## Speed improvements and parallelization
<!-- end only -->

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
{{go rust java erlang ruby javascript python matlab: options}} {{csharp php swift: settings}} {{stata: options of every command that computes}} decide
this:

- {{go: `NumChains`,}} {{rust erlang python: `num_chains`,}} {{java php javascript: `numChains`,}} {{csharp: `NumChains` of `BartOptions`,}} {{ruby:   `num_chains:`,}} {{swift: `numChains` of `BartOptions`,}} {{matlab: `'NumChains'`, an option of the model,}} {{stata: `num_chains()`,}} the number of
  {{go rust csharp php erlang ruby javascript swift python matlab stata: chains.}} {{java: chains, a setting of the model in `BartOptions`.}} Each
  runs its own burn-in of {{num_burn_in}} iterations and then draws {{go csharp matlab: `NumSamples / NumChains`}} {{rust erlang ruby python:   `num_samples / num_chains`}} {{java php javascript swift: `numSamples / numChains`}} {{stata: `num_samples()`/`num_chains()`}} (rounded up) posterior
  samples, which are pooled. {{go java csharp php erlang ruby javascript swift python matlab stata: With 0, the default,}} {{rust: Without it,}} there
  is a chain per thread, as in R, where there is a chain per core unless `num_chains` is set.
<!-- only go -->
- `NumThreads`, the number of threads of the engine (at first `GOMAXPROCS`). It does not change any result: with a `Seed` and `NumChains`, a model is
  the same for every number of threads and on every machine.
<!-- end only -->
<!-- only rust erlang stata -->
- {{num_threads}}, the number of threads of the engine (by default the {{rust erlang: number of logical}} {{stata: environment variable
  `BARTMACHINE_THREADS`, or else all}} processors). It does not change any result: with {{rust erlang: a `seed`}} {{stata: `seed()`}} and
  {{num_chains_2}}, a model is the same for every number of threads and on every machine.
<!-- end only -->
<!-- only java matlab -->
- {{run_options_threads}}, the number of threads of the engine, {{java: given to each}} {{matlab: an option of every}} call {{matlab: that computes}}
  (by default the number of processors). It does not change any result: with a {{seed}} and {{num_chains_2}}, a model is the same for every number of
  threads and on every machine.
<!-- end only -->
<!-- only csharp -->
- `numThreads`, the number of threads of the engine, an argument of every call (with 0, the default, the number of processors). It does not change any
  result: with a `Seed` and `NumChains`, a model is the same for every number of threads and on every machine.
<!-- end only -->
<!-- only php python -->
- {{num_threads}}, the number of threads of the engine, an argument of every call {{php: (1 by default).}} {{python: that computes (by default as many
  as there are processors).}} It does not change any result: with a `seed` and {{num_chains_2}}, a model is the same for every number of threads and
  on every machine.
<!-- end only -->
<!-- only ruby -->
- `num_threads:`, the number of threads of the engine (by default as many as there are processors), an argument of every call that computes. It does
  not change any result: with a `seed:` and `num_chains:`, a model is the same for every number of threads and on every machine.
<!-- end only -->
<!-- only javascript -->
- `numThreads`, the number of threads of the engine (by default the number of processors in Node, one thread in a browser), an option of every call
  that computes. It does not change any result: with a `seed` and `numChains`, a model is the same for every number of threads and on every machine.
<!-- end only -->
<!-- only swift -->
- The threads, given to each call as `RunOptions(threads:)`; the default is the number of processors. (An engine compiled by the package itself, from
  `Sources/CBartEngine`, has no OpenMP and uses one.) They do not change any result: with a `seed` and `numChains`, a model is the same for every
  number of threads and on every machine.
<!-- end only -->

<!-- only go rust java csharp php erlang ruby javascript swift matlab -->
R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it. A machine that runs several programs with bartMachine at once
should give each of them a thread or two.
<!-- end only -->
<!-- only java csharp php swift -->
The in-sample statistics that R's `bartMachine()` computes while it builds the model are computed here by predicting the training data, which gives
the same numbers.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->

<!-- end only -->
<!-- only swift -->
### Missing data in bartMachine
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Missing data in bartMachine
<!-- end only -->

R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand 2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and indicators of missingness can be added as predictors. *Incorporating missing data* below shows it.

<!-- only swift -->
### Variable selection by permutation
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Variable selection by permutation
<!-- end only -->

R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the predictors with their null distribution from models of permuted responses. *Selecting variables* below shows it, with its three rules.

<!-- only stata -->
<!-- smcl: {marker regression}{...} -->
<!-- end only -->
<!-- only swift -->
## Fitting and checking a regression model
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Fitting and checking a regression model
<!-- end only -->

We illustrate the {{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} with real and simulated data, first for regression.

<!-- only swift -->
### Computing parameters
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Computing parameters
<!-- end only -->

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
{{num_chains}} where R leaves it to the number of cores, and the seeds that R {{go rust java csharp php erlang ruby javascript swift python: gives.}}
{{matlab: gives; the models that R's functions build with one chain (the models of the folds of cross-validation for regression, and the models of
permuted responses for variable selection) get `'NumChains', 1`.}} {{stata: gives; the models that R's functions build with one chain (the models of
the folds of cross-validation for a regression, the models of permuted responses of variable selection) get `num_chains(1)`.}} The models whose summary is
printed, and those whose predictions are checked with models of folds, instead have a chain per thread on four threads {{go: (`onFourThreads`),}} {{rust: (`num_threads(4)`),}} {{java: (`run`),}} {{csharp: (`threads` below),}} {{php: (`$threads`),}} {{erlang: (`num_threads => 4`),}} {{ruby: (`num_threads: 4`),}} {{javascript: (`numThreads: 4`),}} {{swift: (`perThread`),}} {{python: (`num_threads=4`),}} {{matlab: (`'NumThreads', 4`),}} {{stata: (`threads(4)`),}} which is the same model, as R's summary mentions the chains only when they were set, and the models of the folds have one chain only when they were not. {{go: `options` makes the options of a model from the defaults, the number of threads that the machine allows, and the changes it is given:}} {{rust: The number of threads is otherwise whatever the machine allows:}} {{php: The first block sets the number of threads and defines two small helpers used below: `Frame`, a data frame read from the CSV files of `bindings/vignette/data`, and `Report`, which prints numbers the way R's `print()` does.}} {{erlang: `Options` makes the options of a model from the defaults, the number of threads that the machine allows, and the changes it is given:}}

<!-- only stata -->
The Break key stops a fit. A machine that runs several programs with bartMachine at once should give each of them a thread or two.
<!-- end only -->
<!-- only matlab -->
Ctrl+C stops every long call, and a `'Progress'` function can report on it, or stop it by returning false. A model is a handle object; its trees are
kept by the engine and freed by `delete(model)` or when the model is cleared.
<!-- end only -->
<!-- only swift -->
Every long call checks about ten times a second whether it should stop: a `StopFlag`, a progress function that returns `false` or the cancellation of
the task of `Bart.bartMachineAsync` ends it with `BartError.interrupted`. The models live in native memory, which is freed when the last reference to a model goes.
<!-- end only -->
<!-- only swift matlab stata -->

<!-- end only -->
<!-- only ruby -->
Every long call can be stopped with Ctrl+C, `Timeout` or `Thread#kill`, and a `progress:` function can report on it or stop it. Models are freed by
the garbage collector.
<!-- end only -->
<!-- only python -->
Every long call can be stopped with Ctrl+C (`KeyboardInterrupt`), and a `progress` function can report on it or stop it. Models are freed by the
garbage collector. A machine that runs several programs with bartMachine at once should give each of them a thread or two. The memory cache of R's
`mem_cache_for_speed` is not an option of the engine, which no longer needs it.
<!-- end only -->
<!-- only javascript -->
An `AbortSignal` (`signal`) stops any long call, and `onProgress` can report on it or stop it. Models are freed by the garbage collector, or at once
by `free()`.
<!-- end only -->
<!-- only erlang -->
```erlang
NumThreads = case os:getenv("OMP_NUM_THREADS") of false -> erlang:system_info(logical_processors); Threads -> list_to_integer(Threads) end,
Options = fun(Seed, NumChains, More) -> maps:merge(#{seed => Seed, num_chains => NumChains, num_threads => NumThreads}, More) end.
```
<!-- end only -->
<!-- only php -->
```php
$threads = (int) (getenv('BARTMACHINE_THREADS') ?: 4);
$data = '../../bindings/vignette/data';   // in the repository
$figures = 'vignette-figures';
is_dir($figures) || mkdir($figures);
```

<!-- helper -->
```php
/** Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value. */
final class Frame
{
    /** @param array<string, list<?string>> $columns */
    public function __construct(public readonly array $columns)
    {
    }

    public static function read(string $file): self
    {
        $handle = fopen($file, 'r');
        $names = fgetcsv($handle, escape: '');
        $columns = array_fill_keys($names, []);
        while (($fields = fgetcsv($handle, escape: '')) !== false) {
            foreach ($names as $j => $name) {
                $columns[$name][] = $fields[$j] === '' ? null : $fields[$j];
            }
        }
        fclose($handle);
        return new self($columns);
    }

    public function rows(): int
    {
        return count($this->columns[array_key_first($this->columns)]);
    }

    private static function isNumeric(array $values): bool
    {
        return array_reduce($values, static fn (bool $all, ?string $v): bool => $all && ($v === null || is_numeric($v)), true);
    }

    /** @return list<float> */
    public function numbers(string $name): array
    {
        return array_map(static fn (?string $v): float => $v === null ? NAN : (float) $v, $this->columns[$name]);
    }

    /** @return list<?string> */
    public function texts(string $name): array
    {
        return $this->columns[$name];
    }

    public function without(string ...$names): self
    {
        return new self(array_diff_key($this->columns, array_flip($names)));
    }

    /** The rows given, counted from 0 */
    public function selectRows(array $rows): self
    {
        return new self(array_map(static fn (array $v): array => array_map(static fn (int $i): ?string => $v[$i], $rows), $this->columns));
    }

    /** R's na.omit() */
    public function completeRows(): self
    {
        $complete = array_filter(range(0, $this->rows() - 1), fn (int $i): bool => !in_array(null, array_column($this->columns, $i), true));
        return $this->selectRows(array_values($complete));
    }

    /** The same rows with these columns missing */
    public function withMissing(string ...$names): self
    {
        $columns = $this->columns;
        foreach ($names as $name) {
            $columns[$name] = array_fill(0, $this->rows(), null);
        }
        return new self($columns);
    }

    /** The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels() */
    public function table(): DataTable
    {
        $builder = DataTable::builder();
        foreach ($this->columns as $name => $values) {
            self::isNumeric($values) ? $builder->numbers($name, $this->numbers($name)) : $builder->factor($name, $values);
        }
        return $builder->build();
    }
}

/** R's numbers, printed as R prints them. */
final class Report
{
    public static function round(float $x, int $digits): string
    {
        $text = number_format($x, $digits, '.', '');
        return str_contains($text, '.') ? rtrim(rtrim($text, '0'), '.') : $text;
    }

    public static function signif(float $x, int $digits): string
    {
        return self::round($x, max(0, $digits - 1 - (int) floor(log10(abs($x)))));
    }

    /** @return list<float> */
    public static function residuals(Model $model, DataTable $x, array $y): array
    {
        return array_map(static fn (float $v, float $f): float => $v - $f, $y, $model->predict($x));
    }

    /** L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them */
    public static function errors(array $y, array $yHat): array
    {
        $e = Bart::regressionErrors($y, $yHat);
        return [$e->l1, $e->l2, $e->rmse, $e->pseudoRsq];
    }

    /**
     * R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as R's:
     * $levels[0] is the class whose probability is given, predicted where it is above $probRuleClass.
     */
    public static function confusion(array $actual, array $probability, float $probRuleClass, array $levels): void
    {
        $errors = Bart::classificationErrors(array_map(static fn ($a): float => $a === $levels[0] ? 1.0 : 0.0, $actual), $probability, $probRuleClass);
        $n = $errors->counts;
        printf("%-10s %12s %13s %12s\n", '', "predicted $levels[0]", "predicted $levels[1]", 'model errors');
        foreach ([0, 1] as $i) {
            printf("%-10s %12.3f %13.3f %12.3f\n", "actual $levels[$i]", $n[$i][0], $n[$i][1], $n[$i][1 - $i] / ($n[$i][0] + $n[$i][1]));
        }
        printf("%-10s %12.3f %13.3f %12.3f\n", 'use errors', $n[1][0] / ($n[0][0] + $n[1][0]), $n[0][1] / ($n[0][1] + $n[1][1]),
            $errors->misclassified);
    }

    /** R's quantile(), type 7, without repeated values */
    public static function quantiles(array $v, array $probabilities): array
    {
        $s = array_values(array_filter($v, static fn (float $d): bool => !is_nan($d)));
        sort($s);
        $at = array_map(static function (float $p) use ($s): float {
            $h = (count($s) - 1) * $p;
            $lo = (int) floor($h);
            return $lo + 1 < count($s) ? $s[$lo] + ($h - $lo) * ($s[$lo + 1] - $s[$lo]) : $s[$lo];
        }, $probabilities);
        return array_values(array_unique($at, SORT_REGULAR));
    }

    /** A matrix of rows, as the results of the package hold them */
    public static function matrix(array $rows): Matrix
    {
        $rows = array_map(array_values(...), array_values($rows)); // rows keyed by name are rows too
        $columns = [];
        foreach (array_keys($rows[0]) as $j) {
            array_push($columns, ...array_column($rows, $j));
        }
        return new Matrix(count($rows), count($rows[0]), pack('d*', ...$columns));
    }
}
```

```php
echo 'bartMachine engine ', Bart::engineVersion(), "\n";
```
<!-- end only -->
<!-- only csharp -->
Every long call checks about ten times a second whether it should stop: cancelling its `CancellationToken` ends it with an
`OperationCanceledException`, and an `IProgress<double>` reports how far it is. The trees of a model are kept by the engine in native memory and freed
by `Dispose()` (or `using`), or else by the finalizer.
<!-- end only -->
<!-- only java swift -->
The first block sets the number of threads and defines two small helpers used below: `Frame`, a data frame read from the CSV files of {{java: `bindings/vignette/data`,}} {{swift: `bindings/vignette/data` (the data sets of R's vignette, written by R),}} and `Report`, which prints a model the
way R's `print()` does.
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
use bartmachine::{bart_machine_load, plot, CountType, Folds, Grid, GridPoint, Interval, Model, Options, Response, Selection, Table};
use std::path::Path;
```

```rust
let num_threads: usize = std::env::var("OMP_NUM_THREADS").ok().and_then(|n| n.parse().ok()).unwrap_or(4);
let options = Options::new().num_threads(num_threads);
```
<!-- end only -->
<!-- only go -->
```go
ctx := context.Background()
numThreads := runtime.GOMAXPROCS(0)
if n, err := strconv.Atoi(os.Getenv("OMP_NUM_THREADS")); err == nil {
	numThreads = n
}
options := func(seed int32, numChains int, changes ...func(o *bartmachine.Options)) *bartmachine.Options {
	o := bartmachine.DefaultOptions()
	o.NumThreads, o.Seed, o.NumChains = numThreads, bartmachine.Seed(seed), numChains
	for _, change := range changes {
		change(o)
	}
	return o
}
// R's models have a chain per core on four cores: with NumChains 0 and four threads, a model is the same and its summary says so
onFourThreads := func(o *bartmachine.Options) { o.NumThreads = 4 }
```
<!-- end only -->
<!-- only go rust java csharp erlang ruby javascript swift python stata -->

<!-- end only -->
<!-- only python -->
<!-- cell -->
<!-- end only -->
<!-- only swift -->
```swift
let run = RunOptions(threads: Int(ProcessInfo.processInfo.environment["BARTMACHINE_THREADS"] ?? "4"))
let data = URL(fileURLWithPath: "../bindings/vignette/data")   // in the repository, from swift/
let figures = URL(fileURLWithPath: "Sources/BartMachine/BartMachine.docc/Resources")   // where DocC finds images
try FileManager.default.createDirectory(at: figures, withIntermediateDirectories: true)
```

<!-- helper -->
```swift
/// Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value.
struct Frame {
    var names: [String]
    var values: [[String?]]

    static func read(_ file: URL) throws -> Frame {
        let lines = try String(contentsOf: file, encoding: .utf8).split(separator: "\n").map(String.init)
        let names = lines[0].split(separator: ",").map { $0.replacingOccurrences(of: "\"", with: "") }
        var values = [[String?]](repeating: [], count: names.count)
        for line in lines.dropFirst() {
            for (j, field) in line.split(separator: ",", omittingEmptySubsequences: false).enumerated() {
                values[j].append(field.isEmpty ? nil : field.replacingOccurrences(of: "\"", with: ""))
            }
        }
        return Frame(names: names, values: values)
    }
    var rowCount: Int { values[0].count }
    func isNumeric(_ j: Int) -> Bool { values[j].allSatisfy { $0 == nil || Double($0!) != nil } }
    func numbers(_ name: String) -> [Double] { values[names.firstIndex(of: name)!].map { $0.flatMap(Double.init) ?? .nan } }
    func texts(_ name: String) -> [String?] { values[names.firstIndex(of: name)!] }
    func without(_ drop: String...) -> Frame {
        let keep = names.indices.filter { !drop.contains(names[$0]) }
        return Frame(names: keep.map { names[$0] }, values: keep.map { values[$0] })
    }
    /// The rows given, counted from 0
    func rows(_ rows: [Int]) -> Frame { Frame(names: names, values: values.map { v in rows.map { v[$0] } }) }
    /// R's na.omit()
    func completeRows() -> Frame { rows((0..<rowCount).filter { i in values.allSatisfy { $0[i] != nil } }) }
    /// The same rows with these columns missing
    func withMissing(_ columns: String...) -> Frame {
        Frame(names: names, values: zip(names, values).map { columns.contains($0) ? [String?](repeating: nil, count: rowCount) : $1 })
    }
    /// The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels()
    func table() throws -> DataTable {
        var table = DataTable()
        for (j, name) in names.enumerated() {
            if isNumeric(j) {
                try table.append(name, numbers: numbers(name))
            } else {
                try table.append(name, factor: values[j])
            }
        }
        return table
    }
}

/// R's numbers, printed as R prints them.
enum Report {
    static func round(_ x: Double, _ digits: Int) -> String {
        var text = String(format: "%.\(digits)f", x)
        if text.contains(".") {
            while text.hasSuffix("0") { text.removeLast() }
            if text.hasSuffix(".") { text.removeLast() }
        }
        return text
    }
    static func signif(_ x: Double, _ digits: Int) -> String { round(x, max(0, digits - 1 - Int(log10(abs(x)).rounded(.down)))) }
    static func residuals(_ model: BartModel, _ x: DataTable, _ y: [Double]) throws -> [Double] {
        zip(y, try model.predict(x)).map { $0 - $1 }
    }
    /// L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them
    static func errors(_ y: [Double], _ yHat: [Double]) -> [Double] {
        let e = try! Bart.regressionErrors(y, yHat)
        return [e.l1, e.l2, e.rmse, e.pseudoRsq]
    }
    /// R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as
    /// R's: levels[0] is the class whose probability is given, predicted where it is above probRuleClass.
    static func confusion(_ actual: [String?], _ probability: [Double], _ probRuleClass: Double, _ levels: [String]) throws {
        let errors = try Bart.classificationErrors(actual.map { $0 == levels[0] ? 1 : 0 }, probability, probRuleClass: probRuleClass)
        let n = errors.counts
        func row(_ label: String, _ a: Double, _ b: Double, _ c: Double) {
            print(label.padding(toLength: 10, withPad: " ", startingAt: 0) + String(format: " %12.3f %13.3f %12.3f", a, b, c))
        }
        func right(_ text: String, _ width: Int) -> String { String(repeating: " ", count: max(0, width - text.count)) + text }
        print(String(repeating: " ", count: 10) + " " + right("predicted \(levels[0])", 12) + " " + right("predicted \(levels[1])", 13) + " model errors")
        for i in 0..<2 {
            row("actual \(levels[i])", Double(n[i][0]), Double(n[i][1]), Double(n[i][1 - i]) / Double(n[i][0] + n[i][1]))
        }
        row("use errors", Double(n[1][0]) / Double(n[0][0] + n[1][0]), Double(n[0][1]) / Double(n[0][1] + n[1][1]),
            errors.misclassified)
    }
    /// R's quantile(), type 7, without repeated values
    static func quantiles(_ v: [Double], _ probabilities: [Double]) -> [Double] {
        let s = v.filter { !$0.isNaN }.sorted()
        var out: [Double] = []
        for p in probabilities {
            let h = Double(s.count - 1) * p
            let lo = Int(h.rounded(.down))
            let q = lo + 1 < s.count ? s[lo] + (h - Double(lo)) * (s[lo + 1] - s[lo]) : s[lo]
            if !out.contains(q) { out.append(q) }
        }
        return out
    }
    static func save(_ figure: Figure, _ name: String, _ width: Int, _ height: Int) throws {
        try figure.png(width: width, height: height).write(to: figures.appendingPathComponent(name))
    }
}
```

```swift
print("bartMachine engine \(Bart.engineVersion)")
```
<!-- end only -->
<!-- only java -->
```java
RunOptions run = RunOptions.threads(Integer.parseInt(System.getenv().getOrDefault("BARTMACHINE_THREADS", "4")));
Path data = Path.of("../../bindings/vignette/data");   // in the repository
Path figures = Files.createDirectories(Path.of("vignette-figures"));
```

<!-- helper -->
```java
/** Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value. */
record Frame(List<String> names, List<String[]> values) {
    static Frame read(Path file) throws IOException {
        List<String> lines = Files.readAllLines(file);
        List<String> names = Arrays.stream(lines.get(0).split(",")).map(s -> s.replace("\"", "")).toList();
        List<String[]> values = new ArrayList<>();
        for (int j = 0; j < names.size(); j++) {
            values.add(new String[lines.size() - 1]);
        }
        for (int i = 1; i < lines.size(); i++) {
            String[] fields = lines.get(i).split(",", -1);
            for (int j = 0; j < fields.length; j++) {
                values.get(j)[i - 1] = fields[j].isEmpty() ? null : fields[j].replace("\"", "");
            }
        }
        return new Frame(names, values);
    }
    int rows() { return values.get(0).length; }
    boolean isNumeric(int j) { return Arrays.stream(values.get(j)).allMatch(v -> v == null || v.matches("-?[0-9.]+(e-?[0-9]+)?")); }
    double[] numbers(String name) {
        return Arrays.stream(values.get(names.indexOf(name))).mapToDouble(v -> v == null ? Double.NaN : Double.parseDouble(v)).toArray();
    }
    String[] texts(String name) { return values.get(names.indexOf(name)); }
    Frame without(String... drop) {
        List<String> n = new ArrayList<>();
        List<String[]> v = new ArrayList<>();
        for (int j = 0; j < names.size(); j++) {
            if (!Arrays.asList(drop).contains(names.get(j))) {
                n.add(names.get(j));
                v.add(values.get(j));
            }
        }
        return new Frame(n, v);
    }
    /** The rows given, counted from 0 */
    Frame rows(int... rows) {
        return new Frame(names, values.stream().map(v -> Arrays.stream(rows).mapToObj(i -> v[i]).toArray(String[]::new)).toList());
    }
    Frame rows(int from, int to) { return rows(IntStream.range(from, to).toArray()); }
    /** R's na.omit() */
    Frame completeRows() {
        return rows(IntStream.range(0, rows()).filter(i -> values.stream().allMatch(v -> v[i] != null)).toArray());
    }
    /** The same rows with these columns missing */
    Frame withMissing(String... columns) {
        List<String[]> v = new ArrayList<>(values);
        for (String c : columns) {
            v.set(names.indexOf(c), new String[rows()]);
        }
        return new Frame(names, v);
    }
    /** The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels() */
    DataTable table() {
        DataTable.Builder b = DataTable.builder();
        for (int j = 0; j < names.size(); j++) {
            if (isNumeric(j)) {
                b.numbers(names.get(j), numbers(names.get(j)));
            } else {
                b.factor(names.get(j), values.get(j));
            }
        }
        return b.build();
    }
}

/** R's numbers, printed as R prints them. */
class Report {
    static String round(double x, int digits) {
        return new java.math.BigDecimal(x).setScale(digits, java.math.RoundingMode.HALF_EVEN).stripTrailingZeros().toPlainString();
    }
    static String signif(double x, int digits) {
        return new java.math.BigDecimal(x).round(new java.math.MathContext(digits)).stripTrailingZeros().toPlainString();
    }
    static double[] residuals(BartModel model, DataTable x, double[] y) {
        double[] yHat = model.predict(x);
        return IntStream.range(0, y.length).mapToDouble(i -> y[i] - yHat[i]).toArray();
    }
    /** L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them */
    static double[] errors(double[] y, double[] yHat) {
        RegressionErrors e = Bart.regressionErrors(y, yHat);
        return new double[] {e.l1(), e.l2(), e.rmse(), e.pseudoRsq()};
    }
    /**
     * R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as R's:
     * levels.get(0) is the class whose probability is given, predicted where it is above probRuleClass.
     */
    static void confusion(String[] actual, double[] probability, double probRuleClass, List<String> levels) {
        double[] isFirst = Arrays.stream(actual).mapToDouble(v -> v.equals(levels.get(0)) ? 1 : 0).toArray();
        ClassificationErrors errors = Bart.classificationErrors(isFirst, probability, probRuleClass);
        int[][] n = errors.counts();
        String a = levels.get(0), b = levels.get(1);
        System.out.printf("%-10s %12s %13s %12s%n", "", "predicted " + a, "predicted " + b, "model errors");
        for (int i = 0; i < 2; i++) {
            System.out.printf("%-10s %12.3f %13.3f %12.3f%n", "actual " + levels.get(i), (double) n[i][0], (double) n[i][1],
                    (double) n[i][1 - i] / (n[i][0] + n[i][1]));
        }
        System.out.printf("%-10s %12.3f %13.3f %12.3f%n", "use errors", (double) n[1][0] / (n[0][0] + n[1][0]),
                (double) n[0][1] / (n[0][1] + n[1][1]), errors.misclassified());
    }
}
```

```java
System.out.println("bartMachine engine " + Bart.engineVersion());
```
<!-- end only -->
<!-- only rust -->
A model is `Send` and `Sync`. A long call ends early when its progress function says so (`options.progress(...)`), or when another thread raises a
`Stop`. The trees of a model are kept by the engine and freed when the model is dropped.
<!-- end only -->
<!-- only go -->
Every long call takes a `context.Context`: cancelling it, or a `Progress` function that returns an error, ends the call within about 0.1 seconds. A
`Model` may be used by several goroutines at once; its trees are kept by the engine and freed by `Close` or the garbage collector.
<!-- end only -->
<!-- only erlang -->
A long call runs on a dirty scheduler and can be stopped by a flag (`bartmachine:new_stop/0`, `bartmachine:stop/1`) or by the death of the process
that made it. A model may be shared by the processes of its node; its trees are freed by the garbage collector.
<!-- end only -->
<!-- only go rust csharp erlang python -->

<!-- end only -->
<!-- only csharp -->
The first block sets the number of threads (`threads`, from `BARTMACHINE_THREADS`, else 4) and the folders of the data and of the figures:
<!-- end only -->
<!-- only java php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift -->

<!-- end only -->
<!-- only csharp -->
```csharp
int threads = int.Parse(Environment.GetEnvironmentVariable("BARTMACHINE_THREADS") ?? "4");
string data = Path.Combine("..", "..", "bindings", "vignette", "data");   // in the repository
string figures = Directory.CreateDirectory("vignette-figures").FullName;
Console.WriteLine($"bartMachine engine {Bart.EngineVersion}");
```
<!-- end only -->
<!-- only java -->
Every long call checks about ten times a second whether it should stop: `Thread.interrupt()` or `Future.cancel(true)` ends it with a
`BartInterruptedException`, and a progress function can stop it too. The models live in native memory; `close()` frees it at once (a model is also
freed when it is garbage collected), and `try`-with-resources does that for you.
<!-- end only -->
<!-- only php -->
Every long call checks about ten times a second whether it should stop: a time limit (`timeLimit`) or a progress function ends it with an
`InterruptedException` ([stopping.md](stopping.md)). The models live in native memory; `close()` frees it at once, and a model is also freed when
{{lang}} destroys it.
<!-- end only -->
<!-- only java php swift -->
The class labels of a model {{swift: (`ClassLabels`)}} and the order of the levels in {{report_confusion}} are explained in the section on
classification.

<!-- end only -->
<!-- only csharp -->
<!-- output -->
<!-- end only -->
<!-- only csharp -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript stata -->
The data of R's vignette are in the repository as CSV files
(`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that every language reads the same numbers); those that R
simulates were drawn there with R's random numbers, which no other language has. {{stata: `import delimited` reads them, and `set type double` keeps
their numbers as doubles, as in R:}}
<!-- end only -->
<!-- only python matlab -->
The data of R's vignette are in the repository as CSV files (`bindings/vignette/data`, written by `export_data.R` with 17 significant digits, so that every language reads the same
numbers); those that R simulates were drawn there with R's random numbers, which no other language has. {{read}} reads them {{matlab: into a struct}}
with {{python: pandas:}} {{matlab: a field per column:}} a column whose values are all numbers is numeric, with NaN for an empty field; the others are
{{python: factors, pandas categoricals whose levels are}} {{matlab: cellstr columns, factors for}} the {{python: values they have.}} {{matlab: toolbox, with '' for an empty field.}}
<!-- end only -->
<!-- only go -->
These functions read them. A column whose values are all numbers is numeric, with NaN for an empty field; the others are factors, with "" for an empty
field, which `Table.Factor` takes as missing. `Table` makes a table of the package, whose factors have as levels the values they have, sorted by their
bytes:
<!-- end only -->
<!-- only rust -->
These few lines read them. A column whose values are all numbers is numeric, with NaN for an empty field; the others are factors, with `None` for an
empty field. `table` makes a [`Table`] of the crate, whose factors have as levels the values they have, sorted by their bytes:
<!-- end only -->
<!-- only java -->
`Frame` reads them: a column whose values are all numbers is numeric, the others are factors, and an empty field is a missing value.
<!-- end only -->
<!-- only csharp -->
`Frame` reads them. A column whose values are all numbers is numeric, with NaN for an empty field; the others are factors, with null for an empty
field, which is missing. `Table` makes a `BartData` of the package, whose factors have as levels the values that occur.
<!-- end only -->
<!-- only php -->
`Frame`, above, reads them. A column whose values are all numbers is numeric, with NaN for an empty field; the others are factors, with `null` for an
empty field. `Frame::table` makes a table of the package, whose factors have as levels the values that occur in it.
<!-- end only -->
<!-- only erlang -->
These funs read them into a table of the application, a list of `{Name, Values}`. A column whose values are all numbers is numeric, with `nan` for an
empty field; the others are factors, binaries with `nan` for an empty field. The levels of a factor are the values it has, sorted by their bytes:
<!-- end only -->
<!-- only ruby -->
`read` reads them: a column is numeric if every value that is there reads as a number, and an empty field is missing (`nil`). Below, `THREADS` is the
number of threads this machine allows: a shared machine says so in `BARTMACHINE_THREADS`.
<!-- end only -->
<!-- only javascript -->
{{lang}} has no reader of CSV files of its own, so the first block has a short one, `readCsv`, with the other helpers of this document. A column whose
values are all numbers is numeric; the others are factors, columns of strings; an empty field is `null`, a missing value.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
version 14
clear all
set type double
local data "../bindings/vignette/data"
local threads 4
```
<!-- R: setup -->
<!-- end only -->
<!-- only erlang -->
<!-- helper -->
```erlang
Number = fun(T) ->
    try binary_to_float(T) catch error:badarg ->
        try float(binary_to_integer(T)) catch error:badarg -> binary_to_float(binary:replace(T, <<"e">>, <<".0e">>)) end
    end
end,
IsNumber = fun(<<>>) -> true; (T) -> try Number(T), true catch error:badarg -> false end end,
ReadCSV = fun(Path) ->
    {ok, Bin} = file:read_file(Path),
    [Header | Lines] = binary:split(Bin, <<"\n">>, [global, trim_all]),
    Fields = fun(Line) -> [string:trim(F, both, "\"") || F <- binary:split(Line, <<",">>, [global])] end,
    Rows = [Fields(L) || L <- Lines],
    Transposed = lists:foldr(fun(Row, Acc) -> [[F | A] || {F, A} <- lists:zip(Row, Acc)] end, [[] || _ <- Fields(Header)], Rows),
    [{Name, case lists:all(IsNumber, Values) of
                true -> [case V of <<>> -> nan; _ -> Number(V) end || V <- Values];
                false -> [case V of <<>> -> nan; _ -> V end || V <- Values]
            end} || {Name, Values} <- lists:zip(Fields(Header), Transposed)]
end,
Column = fun(Name, Table) -> proplists:get_value(Name, Table) end,
Without = fun(Names, Table) -> [C || {Name, _} = C <- Table, not lists:member(Name, Names)] end,
Rows = fun(Indices, Table) -> [{Name, [lists:nth(I, Values) || I <- Indices]} || {Name, Values} <- Table] end,
Data = "../bindings/vignette/data".
```
<!-- end only -->
<!-- only csharp -->
C# wants the types of a program after its statements, so `Frame` and `Report` (R's numbers printed as R prints them, and the errors, confusion matrix
and quantiles that R computes) follow here, and the program that runs this vignette puts them at its end:
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
#[derive(Clone)]
enum Column {
    Numbers(Vec<f64>),
    Factor(Vec<Option<String>>),
}
#[derive(Clone)]
struct Frame {
    names: Vec<String>,
    columns: Vec<Column>,
}
fn read_csv(path: &Path) -> Frame {
    let text = std::fs::read_to_string(path).unwrap();
    let mut lines = text.lines().map(|l| l.split(',').map(|f| f.trim_matches('"').to_string()).collect::<Vec<_>>());
    let names = lines.next().unwrap();
    let rows: Vec<Vec<String>> = lines.collect();
    let columns = (0..names.len())
        .map(|j| {
            let texts: Vec<&str> = rows.iter().map(|r| r[j].as_str()).collect();
            if texts.iter().all(|t| t.is_empty() || t.parse::<f64>().is_ok()) {
                Column::Numbers(texts.iter().map(|t| t.parse().unwrap_or(f64::NAN)).collect())
            } else {
                Column::Factor(texts.iter().map(|t| (!t.is_empty()).then(|| t.to_string())).collect())
            }
        })
        .collect();
    Frame { names, columns }
}
impl Frame {
    fn numbers(&self, name: &str) -> Vec<f64> {
        match &self.columns[self.names.iter().position(|n| n == name).unwrap()] {
            Column::Numbers(v) => v.clone(),
            Column::Factor(_) => panic!("{name} is a factor"),
        }
    }
    fn labels(&self, name: &str) -> Vec<String> {
        match &self.columns[self.names.iter().position(|n| n == name).unwrap()] {
            Column::Factor(v) => v.iter().map(|l| l.clone().unwrap()).collect(),
            Column::Numbers(_) => panic!("{name} is numeric"),
        }
    }
    fn num_rows(&self) -> usize {
        match &self.columns[0] {
            Column::Numbers(v) => v.len(),
            Column::Factor(v) => v.len(),
        }
    }
    fn is_missing(&self, i: usize) -> bool {
        self.columns.iter().any(|c| match c {
            Column::Numbers(v) => v[i].is_nan(),
            Column::Factor(v) => v[i].is_none(),
        })
    }
    fn rows(&self, rows: &[usize]) -> Frame {
        let columns = self
            .columns
            .iter()
            .map(|c| match c {
                Column::Numbers(v) => Column::Numbers(rows.iter().map(|&i| v[i]).collect()),
                Column::Factor(v) => Column::Factor(rows.iter().map(|&i| v[i].clone()).collect()),
            })
            .collect();
        Frame { names: self.names.clone(), columns }
    }
    fn without(&self, dropped: &[&str]) -> Frame {
        let keep: Vec<usize> = (0..self.names.len()).filter(|&j| !dropped.contains(&self.names[j].as_str())).collect();
        Frame { names: keep.iter().map(|&j| self.names[j].clone()).collect(), columns: keep.iter().map(|&j| self.columns[j].clone()).collect() }
    }
    fn table(&self) -> bartmachine::Result<Table<'static>> {
        let mut table = Table::new();
        for (name, column) in self.names.iter().zip(&self.columns) {
            table = match column {
                Column::Numbers(v) => table.numbers(name, v.clone())?,
                Column::Factor(v) => table.factor_with_missing(name, v)?,
            };
        }
        Ok(table)
    }
}
let data = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../bindings/vignette/data");
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
type Column struct {
	Name     string
	Numbers  []float64
	Labels   []string
	IsFactor bool
}

type Frame []Column

func ReadCSV(path string) Frame {
	file, err := os.Open(path)
	if err != nil {
		panic(err)
	}
	defer file.Close()
	records, err := csv.NewReader(file).ReadAll()
	if err != nil {
		panic(err)
	}
	frame := make(Frame, len(records[0]))
	for j, name := range records[0] {
		frame[j].Name = name
		for _, record := range records[1:] {
			if _, err := strconv.ParseFloat(record[j], 64); err != nil && record[j] != "" {
				frame[j].IsFactor = true
			}
		}
		for _, record := range records[1:] {
			if frame[j].IsFactor {
				frame[j].Labels = append(frame[j].Labels, record[j])
			} else if v, err := strconv.ParseFloat(record[j], 64); err == nil {
				frame[j].Numbers = append(frame[j].Numbers, v)
			} else {
				frame[j].Numbers = append(frame[j].Numbers, math.NaN())
			}
		}
	}
	return frame
}

func (f Frame) Column(name string) Column {
	for _, c := range f {
		if c.Name == name {
			return c
		}
	}
	panic("no column " + name)
}

func (f Frame) NumRows() int { return max(len(f[0].Numbers), len(f[0].Labels)) }

func (f Frame) IsMissing(i int) bool {
	for _, c := range f {
		if (c.IsFactor && c.Labels[i] == "") || (!c.IsFactor && math.IsNaN(c.Numbers[i])) {
			return true
		}
	}
	return false
}

func (f Frame) Rows(rows []int) Frame {
	out := make(Frame, len(f))
	for j, c := range f {
		out[j] = Column{Name: c.Name, IsFactor: c.IsFactor}
		for _, i := range rows {
			if c.IsFactor {
				out[j].Labels = append(out[j].Labels, c.Labels[i])
			} else {
				out[j].Numbers = append(out[j].Numbers, c.Numbers[i])
			}
		}
	}
	return out
}

func (f Frame) Without(names ...string) Frame {
	var out Frame
	for _, c := range f {
		if !slices.Contains(names, c.Name) {
			out = append(out, c)
		}
	}
	return out
}

func (f Frame) Table() *bartmachine.Table {
	table := bartmachine.NewTable()
	for _, c := range f {
		if c.IsFactor {
			table = table.Factor(c.Name, c.Labels, "")
		} else {
			table = table.Numbers(c.Name, c.Numbers)
		}
	}
	return table
}

func Seq(from, to int) []int {
	var out []int
	for i := from; i < to; i++ {
		out = append(out, i)
	}
	return out
}
```
<!-- end only -->
<!-- only go rust csharp erlang stata -->

<!-- end only -->
<!-- only csharp -->
<!-- helper -->
```csharp
// declarations
/// <summary>Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value.</summary>
record Frame(List<string> Names, List<string?[]> Values)
{
    public static Frame Read(string file)
    {
        string[] lines = File.ReadAllLines(file);
        var names = lines[0].Split(',').Select(s => s.Replace("\"", "")).ToList();
        var values = names.Select(_ => new string?[lines.Length - 1]).ToList();
        for (int i = 1; i < lines.Length; i++)
        {
            string[] fields = lines[i].Split(',');
            for (int j = 0; j < fields.Length; j++)
            {
                values[j][i - 1] = fields[j].Length == 0 ? null : fields[j].Replace("\"", "");
            }
        }
        return new Frame(names, values);
    }
    public int Rows => Values[0].Length;
    bool IsNumeric(int j) => Values[j].All(v => v == null || double.TryParse(v, NumberStyles.Float, CultureInfo.InvariantCulture, out _));
    public double[] Numbers(string name) =>
        Values[Names.IndexOf(name)].Select(v => v == null ? double.NaN : double.Parse(v, CultureInfo.InvariantCulture)).ToArray();
    public string?[] Texts(string name) => Values[Names.IndexOf(name)];
    public Frame Without(params string[] drop)
    {
        var keep = Enumerable.Range(0, Names.Count).Where(j => !drop.Contains(Names[j])).ToList();
        return new Frame(keep.Select(j => Names[j]).ToList(), keep.Select(j => Values[j]).ToList());
    }
    /// <summary>The rows given, counted from 0</summary>
    public Frame SelectRows(params int[] rows) => new(Names, Values.Select(v => rows.Select(i => v[i]).ToArray()).ToList());
    public Frame SelectRows(Range range) => SelectRows(Enumerable.Range(0, Rows).ToArray()[range]);
    /// <summary>R's na.omit()</summary>
    public Frame CompleteRows() => SelectRows(Enumerable.Range(0, Rows).Where(i => Values.All(v => v[i] != null)).ToArray());
    /// <summary>The same rows with these columns missing</summary>
    public Frame WithMissing(params string[] columns) =>
        new(Names, Values.Select((v, j) => columns.Contains(Names[j]) ? new string?[Rows] : v).ToList());
    /// <summary>The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels()</summary>
    public BartData Table()
    {
        var table = new BartData();
        for (int j = 0; j < Names.Count; j++)
        {
            if (IsNumeric(j))
            {
                table.Add(Names[j], Numbers(Names[j]));
            }
            else
            {
                table.Add(Names[j], Values[j]);
            }
        }
        return table;
    }
}

/// <summary>R's numbers, printed as R prints them.</summary>
static class Report
{
    public static string Round(double x, int digits) => x.ToString(digits == 0 ? "0" : "0." + new string('#', digits), CultureInfo.InvariantCulture);
    public static string Signif(double x, int digits) => x.ToString("G" + digits, CultureInfo.InvariantCulture);
    public static double[] Column(double[,] m, int j) => Enumerable.Range(0, m.GetLength(0)).Select(i => m[i, j]).ToArray();
    public static double[] Residuals(BartModel model, BartData x, double[] y)
    {
        double[] yHat = model.Predict(x);
        return y.Select((v, i) => v - yHat[i]).ToArray();
    }
    /// <summary>L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them</summary>
    public static double[] Errors(double[] y, double[] yHat)
    {
        RegressionErrors e = Bart.RegressionErrors(y, yHat);
        return [e.L1, e.L2, e.Rmse, e.PseudoRsq];
    }
    /// <summary>R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as
    /// R's: levels[0] is the class whose probability is given, predicted where it is above probRuleClass.</summary>
    public static void Confusion(string?[] actual, double[] probability, double probRuleClass, string[] levels)
    {
        ClassificationErrors errors = Bart.ClassificationErrors(actual.Select(v => v == levels[0] ? 1.0 : 0.0).ToArray(), probability, probRuleClass);
        int[,] n = errors.Counts;
        Console.WriteLine($"{"",-10} {"predicted " + levels[0],12} {"predicted " + levels[1],13} {"model errors",12}");
        for (int i = 0; i < 2; i++)
        {
            Console.WriteLine($"{"actual " + levels[i],-10} {n[i, 0],12:F3} {n[i, 1],13:F3} {(double)n[i, 1 - i] / (n[i, 0] + n[i, 1]),12:F3}");
        }
        Console.WriteLine($"{"use errors",-10} {(double)n[1, 0] / (n[0, 0] + n[1, 0]),12:F3} {(double)n[0, 1] / (n[0, 1] + n[1, 1]),13:F3} " +
            $"{errors.Misclassified,12:F3}");
    }
    /// <summary>R's quantile(), type 7, without repeated values</summary>
    public static double[] Quantiles(double[] v, double[] probabilities)
    {
        double[] s = v.Where(d => !double.IsNaN(d)).Order().ToArray();
        return probabilities.Select(p =>
        {
            double h = (s.Length - 1) * p;
            int lo = (int)Math.Floor(h);
            return lo + 1 < s.Length ? s[lo] + (h - lo) * (s[lo + 1] - s[lo]) : s[lo];
        }).Distinct().ToArray();
    }
}
```

The class `ClassLabels` and the order of the levels in `Report.Confusion` are explained in the section on classification.

<!-- end only -->
The following sections use a dataset of $n = 201$ automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and {{go rust java csharp php
erlang ruby javascript swift python matlab: separate}} {{stata: keep the names of}} the predictors {{go rust java csharp php erlang ruby swift matlab: from the response:}} {{javascript: from the response.}} {{python: from the response. After leaving out rows, a factor may lose levels: R drops them as
well, and so does `complete`, so that the model has 41 features, as in R.}} {{stata: in a local macro:}}

<!-- only stata -->
```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
ds log_price, not
local predictors `r(varlist)'
```
<!-- R: 586 -->
<!-- end only -->
<!-- only matlab -->
<!-- helper -->
```matlab
DATA = fullfile('..', '..', 'bindings', 'vignette', 'data');   % from matlab/doc
global VIGNETTE_NUMBERS
VIGNETTE_NUMBERS = struct();   % the numbers that check_vignette.py compares with R's: check(line of R's block, name, values)
```

```matlab
automobile = completeRows(readCsv(fullfile(DATA, 'automobile.csv')));
[X, y] = withoutField(automobile, 'log_price');
fprintf('toolbox %s, engine %s; %d cars, %d columns\n', bartmachine.version(), bartmachine.engineVersion(), numel(y), numel(fieldnames(X)));
```
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
from pathlib import Path
import hashlib, urllib.request
import numpy as np
import pandas as pd
import matplotlib
matplotlib.rcParams["figure.dpi"] = 80
import bartmachine as bm

DATA = Path("../../bindings/vignette/data")   # from python/docs

NUMBERS = {}   # the numbers that docs/check_vignette.py compares with R's, by the line of the block of R's vignette
def check(line, **values):
    for name, v in values.items():
        v = list(v) if isinstance(v, list) and v and isinstance(v[0], str) else np.asarray(v, dtype=float).ravel().tolist()
        NUMBERS.setdefault(str(line), {})[name] = v

def read(name):
    # a data frame whose columns of text are categoricals with the levels that its rows have
    d = pd.read_csv(DATA / name)
    for column in d.columns:
        if not pd.api.types.is_numeric_dtype(d[column]):
            d[column] = pd.Categorical(d[column])
    return d

def complete(d):
    # the rows without missing values, with the levels that they have (R's na.omit() with its factors refit)
    d = d.dropna().reset_index(drop=True)
    for column in d.columns:
        if isinstance(d[column].dtype, pd.CategoricalDtype):
            d[column] = d[column].cat.remove_unused_categories()
    return d
```

```python
automobile = complete(read("automobile.csv"))
y = automobile["log_price"].to_numpy()
X = automobile.drop(columns="log_price")
bm.__version__, bm.engine_version(), X.shape
```
<!-- end only -->
<!-- only swift -->
```swift
let automobile = try Frame.read(data.appendingPathComponent("automobile.csv")).completeRows()
let y = automobile.numbers("log_price")
let xFrame = automobile.without("log_price")
let x = try xFrame.table()
print("\(x.rowCount) rows, \(x.names.count) columns")
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
Automobile = ReadCSV(filename:join(Data, "automobile.csv")),
NumRows = length(Column(<<"log_price">>, Automobile)),
Complete = [I || I <- lists:seq(1, NumRows), not lists:any(fun({_, Values}) -> lists:nth(I, Values) =:= nan end, Automobile)],
X = Without([<<"log_price">>], Rows(Complete, Automobile)),
Y = Column(<<"log_price">>, Rows(Complete, Automobile)),
io:format("~b rows, ~b columns~n", [length(Y), length(X)]).
```
<!-- end only -->
<!-- only php -->
```php
$automobile = Frame::read("$data/automobile.csv")->completeRows();
$y = $automobile->numbers('log_price');
$xFrame = $automobile->without('log_price');
$x = $xFrame->table();
echo $x->rows, ' rows, ', count($x->names()), " columns\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame automobile = Frame.Read(Path.Combine(data, "automobile.csv")).CompleteRows();
double[] y = automobile.Numbers("log_price");
Frame xFrame = automobile.Without("log_price");
BartData x = xFrame.Table();
Console.WriteLine($"{x.Rows} rows, {x.Names.Count} columns");
```
<!-- end only -->
<!-- only java -->
```java
Frame automobile = Frame.read(data.resolve("automobile.csv")).completeRows();
double[] y = automobile.numbers("log_price");
Frame xFrame = automobile.without("log_price");
DataTable x = xFrame.table();
System.out.println(x.rows() + " rows, " + x.names().size() + " columns");
```
<!-- end only -->
<!-- only rust -->
```rust
let automobile = read_csv(&data.join("automobile.csv"));
let complete: Vec<usize> = (0..automobile.num_rows()).filter(|&i| !automobile.is_missing(i)).collect();
let x = automobile.rows(&complete).without(&["log_price"]).table()?;
let y = automobile.rows(&complete).numbers("log_price");
println!("{} rows, {} columns", x.num_rows(), x.num_columns());
```
<!-- end only -->
<!-- only go -->
```go
data := filepath.Join("..", "bindings", "vignette", "data")
automobile := ReadCSV(filepath.Join(data, "automobile.csv"))
var complete []int
for i := range automobile.NumRows() {
	if !automobile.IsMissing(i) {
		complete = append(complete, i)
	}
}
x := automobile.Rows(complete).Without("log_price").Table()
y := automobile.Rows(complete).Column("log_price").Numbers
fmt.Println(x.NumRows(), "rows,", x.NumColumns(), "columns")
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
import { readFileSync, writeFileSync, existsSync, mkdirSync, mkdtempSync, readdirSync, renameSync, statSync, unlinkSync } from "node:fs";
import { createHash } from "node:crypto";
import { tmpdir } from "node:os";
import { join } from "node:path";
import * as bm from "bartmachine";

const DATA = "../../bindings/vignette/data";   // from javascript/docs

// A CSV file as an object of columns. A column is numeric if every value that is not empty is a number; empty values are missing (null).
function readCsv(file) {
  const rows = readFileSync(file, "utf8").trim().split(/\r?\n/).map((line) =>
    (line + ",").match(/("(?:[^"]|"")*"|[^,]*),/g).map((field) => field.slice(0, -1)).map((f) => (f.startsWith('"') ? f.slice(1, -1).replaceAll('""', '"') : f)));
  const [names, ...records] = rows;
  const data = {};
  names.forEach((name, j) => {
    const values = records.map((r) => (r[j] === "" ? null : r[j]));
    const numeric = values.every((v) => v === null || Number.isFinite(Number(v)));
    data[name] = numeric ? values.map((v) => (v === null ? null : Number(v))) : values;
  });
  return data;
}
const numRows = (d) => Object.values(d)[0].length;
const rows = (d, which) => Object.fromEntries(Object.entries(d).map(([name, v]) => [name, which.map((i) => v[i])]));
const without = (d, ...names) => Object.fromEntries(Object.entries(d).filter(([name]) => !names.includes(name)));
const range = (a, b) => Array.from({ length: b - a }, (_, i) => a + i);
// the rows without missing values (R's na.omit())
const complete = (d) => rows(d, range(0, numRows(d)).filter((i) => Object.values(d).every((v) => v[i] !== null)));
const round = (v, digits) => (Array.isArray(v) || ArrayBuffer.isView(v) ? Array.from(v, (x) => round(x, digits)) : Math.round(v * 10 ** digits) / 10 ** digits);
const mean = (v) => v.reduce((a, b) => a + b, 0) / v.length;
// the engine's sums and means, R's bit for bit (internal to the package, as Python's bartmachine._core.reduce)
const engineReduce = bm.default[Symbol.for("bartmachine.internal")].reduce;
const rmse = (yHat, y) => bm.regressionErrors(y, yHat).rmse; // by the engine, as R's
// R's quantile(), type 7
function quantile(values, p) {
  const v = values.filter((x) => x !== null).sort((a, b) => a - b);
  const h = (v.length - 1) * p, lo = Math.floor(h);
  return v[lo] + (h - lo) * ((v[Math.min(lo + 1, v.length - 1)] ?? v[lo]) - v[lo]);
}

// The numbers that scripts/check_vignette.py compares with R's, by the line of the block of R's vignette
const NUMBERS = {};
const check = (line, values) => {
  for (const [name, v] of Object.entries(values)) {
    (NUMBERS[line] ??= {})[name] = typeof v === "number" || typeof v === "boolean" ? [Number(v)] : Array.from(v, (x) => (typeof x === "string" ? x : Number(x)));
  }
};
```

```js
const automobile = complete(readCsv(`${DATA}/automobile.csv`));
let y = automobile.log_price;
let X = without(automobile, "log_price");
console.log(bm.engineVersion(), Object.keys(X).length, "columns,", y.length, "rows");
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php javascript swift -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift stata -->
{{stata: String variables are factors.}} After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as
in R. {{javascript: (The package takes the levels of a column of strings from the values it has.)}}
<!-- end only -->
<!-- only matlab -->
After leaving out rows, a factor may lose levels: R drops them, and the toolbox takes the levels of a factor from its values, so that the model has 41
features, as in R.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->

<!-- end only -->
<!-- only swift -->
### Model building
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Model building
<!-- end only -->

The default hyperparameters follow Chipman, George and McCulloch (2010): $m = 50$ trees, $\alpha = 0.95$, $\beta = 2$, $k = 2$, $q = 0.9$, $\nu = 3$,
and GROW / PRUNE / CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally
important *a {{go rust java php erlang ruby javascript swift stata: priori*.}} {{csharp: priori*. These defaults are those of `new BartOptions()`.}}
{{python: priori*; `bm.default_options()` lists every option.}} {{matlab: priori*. `bartmachine.defaultOptions()` lists them all.}} A default {{go
rust java csharp php erlang ruby swift python matlab stata: model:}} {{javascript: model (`bm.defaultOptions()` lists the options with their
defaults):}}

<!-- only stata -->
```stata
bart_machine log_price `predictors', seed(1) threads(4) nolog
local features_complete `e(features)'
estimates store default
```
<!-- R: 618 -->
<!-- end only -->
<!-- only matlab -->
```matlab
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumThreads', 4);
```
<!-- end only -->
<!-- only python -->
```python
bart_machine = bm.bart_machine(X, y, seed=1, num_threads=4)
```
<!-- end only -->
<!-- only swift -->
```swift
var options = BartOptions()
options.numChains = 4
options.seed = 1
var perThread = options
perThread.numChains = 0
let bartMachine = try Bart.bartMachine(x, .numeric(y), options: perThread, run: run)
print(bartMachine)
```
<!-- end only -->
<!-- only javascript -->
```js
let bartMachine = await bm.bartMachine(X, y, { seed: 1, numThreads: 4 });
console.log(bartMachine.numTrees, "trees,", bartMachine.numSamples, "draws,", bartMachine.features.length, "features");
```
<!-- end only -->
<!-- only ruby -->
```ruby
bart_machine = BartMachine.bart_machine(x, y, seed: 1, num_threads: 4)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, BartMachine} = bartmachine:bart_machine(X, Y, Options(1, 0, #{num_threads => 4})).
```
<!-- end only -->
<!-- only php -->
```php
$bartMachine = Bart::bartMachine($x, $y, new Options(seed: 1), $threads);
echo $bartMachine, "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartModel bartMachine = Bart.BartMachine(x, y, new BartOptions { Seed = 1 }, threads);
Console.WriteLine(bartMachine);
```
<!-- end only -->
<!-- only java -->
```java
BartModel bartMachine = Bart.bartMachine(x, Response.numeric(y), BartOptions.builder().seed(1).build(), run);
System.out.println(bartMachine);
```
<!-- end only -->
<!-- only rust -->
```rust
let bart_machine = options.clone().seed(1).num_threads(4).bart_machine(&x, &y)?;
```
<!-- end only -->
<!-- only go -->
```go
bartMachine, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 0, onFourThreads))
if err != nil {
	panic(err)
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
The model is for regression because `classification` is not given. After its own header (the settings, and the $\hat{R}$ and effective sample sizes of
the draws of $\sigma^2$), the command prints R's summary of a model (what R prints for `bart_machine`), line for line, from the engine;
`bart_machine` without a varlist shows it again:
<!-- end only -->
<!-- only swift -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby javascript -->
{{ruby: `BartMachine.default_options` lists the hyperparameters.}} The model is for regression because {{go ruby javascript: the response}} {{rust: `y`}} {{erlang: `Y`}} is {{go: `Values`. `Summary`}} {{rust: numbers. [`Model::summary`]}} {{erlang: numbers. `bartmachine:summary/1`}} {{ruby: numeric. `model.summary` (or `puts model`)}} {{javascript: numbers. `model.summary()`}} gives R's summary of a model (what R prints for
`bart_machine`), line for {{go rust ruby javascript: line.}} {{erlang: line, and `bartmachine:print/1` prints it.}}
<!-- end only -->
<!-- only matlab -->
The model is for regression because the response is numeric. `disp(model)` (or typing its name) shows R's summary of a model (what R prints for
`bart_machine`), line for line, from the engine, and `summary(model)` returns it as text; `showSummary` prints it:
<!-- end only -->
<!-- only ruby -->
The block below defines `summary`, which prints it:
<!-- end only -->
<!-- only go -->
`Round` rounds as R's `round` does, and `R7` gives the 7 significant digits that R prints; the next blocks use them:
<!-- end only -->
<!-- only rust -->
`round` rounds as R's `round` does, and R prints at most 7 significant digits; the next blocks use them:
<!-- end only -->
<!-- only erlang -->
`Round` rounds as R's `round` does, `R7` gives the 7 significant digits that R prints, `Show` writes a number as R does (without a trailing `.0`) and
`Fixed` with so many decimals; the next blocks use them:
<!-- end only -->
<!-- only java csharp php -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore default
bart_machine
```
<!-- end only -->
<!-- only matlab -->
```matlab
showSummary(bart_machine, 638);
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
// R's print(model), by the engine
function summary(model, line, probRuleClass = 0.5) {
  const text = model.summary({ probRuleClass });
  check(line, { summary: text.replace(/\n+$/, "").split("\n") });
  console.log(text);
}
```

```js
summary(bartMachine, 638);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
Round = fun(V, Digits) -> binary_to_float(float_to_binary(float(V), [{decimals, Digits}])) end,
R7 = fun(V) -> list_to_float(float_to_list(float(V), [{scientific, 6}])) end,
Show = fun(V) when is_integer(V) -> integer_to_list(V);
          (V) -> S = float_to_list(V, [short]), case lists:suffix(".0", S) of true -> lists:sublist(S, length(S) - 2); false -> S end
       end,
Fixed = fun(V, Digits) -> float_to_list(float(V), [{decimals, Digits}]) end,
Sum = fun(L) -> lists:foldl(fun(A, B) -> A + B end, 0.0, L) end,
ok = bartmachine:print(BartMachine).
```
<!-- end only -->
<!-- only java csharp swift -->
The model is for regression because the response {{csharp: `y`}} is {{java: `Response.numeric`. Its defaults are the engine's, read by
`BartOptions.defaults()`. `summary()`}} {{csharp: a `double[]`. `Summary()`}} {{swift: `.numeric`. `summary()`}} gives R's summary of a model (what R
prints for `bart_machine`), line for {{java: line, made by the engine; `toString()`}} {{csharp: line; `ToString()`}} {{swift: line; its
`description`}} gives the one line above:
<!-- end only -->
<!-- only php -->
The model is for regression because
`$y` is numbers. `summary()` gives R's summary of a model (what R prints for `bart_machine`), line for line, made by the engine; `echo $bartMachine`
gives the one line above:
<!-- end only -->
<!-- only python -->
The model is for regression because the response is numeric. `summary()` gives R's summary of a model (what R prints for `bart_machine`), line for
line, from the engine; `print(model)` prints it. The helpers below record the numbers that `docs/check_vignette.py` compares:
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
fn round(x: f64, digits: usize) -> f64 {
    format!("{x:.digits$}").parse().unwrap()
}
fn r7(x: f64) -> f64 {
    format!("{x:.6e}").parse().unwrap()
}
```

```rust
println!("{}", bart_machine.summary()?);
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
func Round(x float64, digits int) float64 {
	v, _ := strconv.ParseFloat(strconv.FormatFloat(x, 'f', digits, 64), 64)
	return v
}

func R7(x float64) float64 {
	v, _ := strconv.ParseFloat(strconv.FormatFloat(x, 'e', 6, 64), 64)
	return v
}

func Must[T any](v T, err error) T {
	if err != nil {
		panic(err)
	}
	return v
}
```
<!-- end only -->
<!-- only go java csharp php ruby javascript swift python matlab -->

<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
from bartmachine._core import reduce   # the engine's sums and means (x, of_rows, mean, skip_nan): R's bit for bit

def summary(model, line, prob_rule_class=0.5):
    text = model.summary(prob_rule_class=prob_rule_class)   # R's print(model), by the engine
    check(line, summary=text.rstrip("\n").split("\n"))
    print(text)
```

```python
summary(bart_machine, 638)
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(Must(bartMachine.Summary()))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 638 -->
<!-- end only -->
<!-- only swift -->
```swift
print(try bartMachine.summary(), terminator: "")
```
<!-- end only -->
<!-- only php -->
```php
echo $bartMachine->summary();
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.Write(bartMachine.Summary());
```
<!-- end only -->
<!-- only java -->
```java
System.out.print(bartMachine.summary());
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
{{go rust java csharp php erlang ruby javascript swift python matlab: Line}} {{stata: In R's summary, line}} 3 gives the dimensions of the design
matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build the model, the threads ("cores") and the
settings. Line 6 is the mean squared error of a linear regression, on which the prior of $\sigma^2$ is based, line 7 the model's estimate of
$\sigma^2$, the average of its draws, and line 8 the largest split $\hat{R}$ of $f(x)$ at 50 training rows across the four chains: values above 1.01 suggest that the chains
have not converged to the same distribution (see *Multiple chains* below). Then come in-sample statistics and tests of the
normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for caution with what relies on
the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. {{go: `KFoldCv`}} {{rust: [`Options::k_fold_cv`]}} {{java swift: `Bart.kFoldCv`}} {{csharp: `Bart.KFoldCv`}} {{php: `Bart::kFoldCv`}} {{erlang: `bartmachine:k_fold_cv/3`}} {{ruby: `BartMachine.k_fold_cv`}} {{javascript: `bm.kFoldCv`}} {{python: `bm.k_fold_cv`}} {{matlab: `bartmachine.kFoldCv`}} {{stata: [`k_fold_cv`](help:k_fold_cv) without a grid}} gives the out-of-fold predictions of $k$-fold {{go rust java csharp php erlang ruby
javascript swift python: cross-validation;}} {{matlab: cross-validation, for every point of a grid of hyperparameters (here one point, the
defaults);}} {{stata: cross-validation (`generate()`);}} R's `k_fold_cv` adds the errors, which {{go: `ErrorsOfRegression`}} {{rust: [`regression_errors`]}} {{java swift: `Bart.regressionErrors`}} {{csharp: `Report.Errors`}} {{php: `Bart::regressionErrors`}} {{erlang: `bartmachine:regression_errors/2`}} {{ruby: `BartMachine.regression_errors`}} {{javascript: `bm.regressionErrors`}} {{python: `bm.regression_errors`}}
{{matlab: `errorsOf`}} {{stata: [`bart_predict_for_test_data`](help:bart_predict_for_test_data)}} computes as R does. The folds are drawn from the seed, as in R. For
regression, the models of the folds have one chain each, as in R:

<!-- only stata -->
```stata
k_fold_cv, k_folds(10) num_chains(1) generate(oof) nolog
list oof1 in 1/7
bart_predict_for_test_data log_price oof1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)
```
<!-- end only -->
<!-- only matlab -->
```matlab
cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 1);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('%.6f ', cv.Predictions(1:7, 1)); fprintf('...\n');
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(694, 'y_hat', cv.Predictions(:, 1)); check(694, 'L1_err', oos.L1_err); check(694, 'L2_err', oos.L2_err);
check(694, 'rmse', oos.rmse); check(694, 'PseudoRsq', oos.PseudoRsq);
```
<!-- end only -->
<!-- only python -->
```python
cv = bm.k_fold_cv(X, y, k_folds=10, seed=1, num_chains=1)
oos = bm.regression_errors(y, cv.predictions[:, 0])   # L1, L2, RMSE and pseudo-R^2, by the engine as R's
check(694, y_hat=cv.predictions[:, 0], **oos)
print(cv.predictions[:7, 0].round(6))
{name: round(float(value), 7) for name, value in oos.items()}
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
// L1, L2, RMSE and pseudo-R^2, by the engine as R's
const errors = (y, yHat) => bm.regressionErrors(y, yHat);
```

```js
let cv = await bm.kFoldCv(X, y, {}, { kFolds: 10, seed: 1, numChains: 1 });
let oos = errors(y, cv.predictions.column(0));
check(694, { y_hat: cv.predictions.column(0), ...oos });
console.log(round(cv.predictions.column(0).slice(0, 7), 6));
console.log(Object.fromEntries(Object.entries(oos).map(([name, v]) => [name, round(v, 7)])));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
%% the errors as R's k_fold_cv computes them
Errors = fun(Y0, YHat) ->
    {ok, #{l1 := L1, l2 := L2, rmse := Rmse, pseudo_rsq := PseudoRsq}} = bartmachine:regression_errors(Y0, YHat),
    {L1, L2, Rmse, PseudoRsq}
end,
KFoldCV = fun(X0, Y0, Opts) ->
    {ok, #{predictions := [YHat]}} = bartmachine:k_fold_cv(X0, Y0, Opts),
    {L1, L2, RMSE, PseudoRsq} = Errors(Y0, YHat),
    io_lib:format("L1_err ~s~nL2_err ~s~nrmse ~s~nPseudoRsq ~s~n", [Show(R7(V)) || V <- [L1, L2, RMSE, PseudoRsq]])
end,
io:format("~s", [KFoldCV(X, Y, Options(1, 1, #{k_folds => 10}))]).
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
fn k_fold_cv(options: &Options, x: &Table, y: &[f64], k_folds: usize) -> bartmachine::Result<String> {
    let y_hat = options.k_fold_cv(x, y, &Grid::new(), &Folds::KFolds(k_folds))?;
    let e = bartmachine::regression_errors(y, y_hat.column(0))?; // as R's k_fold_cv computes them
    Ok(format!("L1_err {}\nL2_err {}\nrmse {}\nPseudoRsq {}", r7(e.l1), r7(e.l2), r7(e.rmse), r7(e.pseudo_rsq)))
}
```

```rust
println!("{}", k_fold_cv(&options.clone().seed(1).num_chains(1), &x, &y, 10)?);
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
func KFoldCV(ctx context.Context, x *bartmachine.Table, y []float64, o *bartmachine.Options, kFolds int) string {
	yHat := Must(bartmachine.KFoldCv(ctx, x, bartmachine.Values(y), o, nil, bartmachine.Folds{KFolds: kFolds}))
	e := Must(bartmachine.ErrorsOfRegression(y, yHat.Col(0))) // as R's k_fold_cv computes them
	return fmt.Sprintf("L1_err %v\nL2_err %v\nrmse %v\nPseudoRsq %v", R7(e.L1), R7(e.L2), R7(e.RMSE), R7(e.PseudoRsq))
}
```
<!-- end only -->
<!-- only go ruby javascript matlab -->

<!-- end only -->
<!-- only go -->
```go
fmt.Println(KFoldCV(ctx, x, y, options(1, 1), 10))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 694 -->
<!-- end only -->
<!-- only swift -->
```swift
var oneChain = options
oneChain.numChains = 1
let tenFold = try Bart.kFoldCv(x, .numeric(y), options: oneChain, grid: Grid(k: [2]), kFolds: 10, run: run)
let oos = Report.errors(y, tenFold.predictions.column(0))
print("L1_err \(Report.signif(oos[0], 7))\nL2_err \(Report.signif(oos[1], 7))\nrmse \(Report.signif(oos[2], 7))\nPseudoRsq \(Report.signif(oos[3], 7))")
```
<!-- end only -->
<!-- only php -->
```php
$tenFold = Bart::kFoldCv($x, $y, new Options(numChains: 1, seed: 1), ['k' => [2]], 10, $threads);
$oos = Report::errors($y, $tenFold->predictions->column(0));
printf("L1_err %s\nL2_err %s\nrmse %s\nPseudoRsq %s\n", ...array_map(static fn (float $v): string => Report::signif($v, 7), $oos));
```
<!-- end only -->
<!-- only csharp -->
```csharp
CrossValidation tenFold = Bart.KFoldCv(x, y, new BartOptions { NumChains = 1, Seed = 1 }, new Grid { K = [2] }, 10, threads);
double[] oos = Report.Errors(y, Report.Column(tenFold.Predictions, 0));
Console.WriteLine($"L1_err {Report.Signif(oos[0], 7)}\nL2_err {Report.Signif(oos[1], 7)}\nrmse {Report.Signif(oos[2], 7)}\nPseudoRsq {Report.Signif(oos[3], 7)}");
```
<!-- end only -->
<!-- only java -->
```java
CrossValidation tenFold = Bart.kFoldCv(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(),
        Grid.builder().k(2).build(), 10, run);
double[] oos = Report.errors(y, tenFold.predictions().column(0));
System.out.printf("L1_err %s%nL2_err %s%nrmse %s%nPseudoRsq %s%n", Report.signif(oos[0], 7), Report.signif(oos[1], 7),
        Report.signif(oos[2], 7), Report.signif(oos[3], 7));
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
The pseudo-$R^2$ is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). {{python: Folds can also be given, as `folds` (the fold of every row).}} {{matlab: Folds can also be given, as `'FoldsVec'` (the fold of every row).}}
<!-- only java csharp php swift -->
The out-of-fold predictions are in {{ten_fold_predictions}}.
<!-- end only -->
<!-- only java csharp php ruby javascript swift -->
Folds can also be given, {{ruby: as `folds:`,}} {{javascript: as `folds`,}} a fold number per row, to keep related rows together or to compare models
on the same folds.
<!-- end only -->

<!-- only go rust java csharp php erlang ruby javascript swift stata -->
How does the number of trees $m$ change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to
5,000 and 200 random splits of the data, which takes about an hour on ten cores. The {{go java csharp php javascript swift stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} has the same {{go: function, `RmseByNumTrees`;}} {{rust: function, `rmse_by_num_trees`;}} {{java swift: function, `Bart.rmseByNumTrees`;}} {{csharp: function, `Bart.RmseByNumTrees`;}} {{php: function, `Bart::rmseByNumTrees`;}} {{erlang: function,
`bartmachine:rmse_by_num_trees/3`;}} {{ruby: function, `BartMachine.rmse_by_num_trees`;}} {{javascript: function, `bm.rmseByNumTrees`;}} {{stata: command, [`rmse_by_num_trees`](help:rmse_by_num_trees);}} this page {{go rust erlang: does not run it:}} {{java csharp php swift: runs it with the
defaults of R's `rmse_by_num_trees()` instead (up to 200 trees, 4 replicates, 30% held out), so its figure is not that of R's vignette:}} {{ruby
javascript: runs it with its defaults (up to 200 trees, 4 replicates) and R's settings for these models:}} {{stata: runs it with its defaults (up to
200 trees, 4 replicates):}}
<!-- end only -->
<!-- only python matlab -->
How does the number of trees $m$ change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to
5,000 and 200 random splits of the data, which takes about an hour on ten cores. {{python: The package has}} {{matlab: `bartmachine.rmseByNumTrees`
is}} the same {{python: function, `bm.rmse_by_num_trees`; below}} {{matlab: function; this page runs}} it {{python: runs}} with its defaults (up to
200 trees, 4 {{python: replicates) and}} {{matlab: replicates), with}} R's settings for these models:
<!-- end only -->

<!-- only stata -->
```stata
rmse_by_num_trees, nolog
bartmachine_graph rmse_by_num_trees
```
<!-- R: 733 -->
<!-- end only -->
<!-- only matlab -->
```matlab
rmses = bartmachine.rmseByNumTrees(X, y, [], 'Seed', 1, 'NumChains', 4);
bartmachine.plot(rmses);
```
<!-- end only -->
<!-- only python -->
```python
rmses = bm.rmse_by_num_trees(X, y, seed=1, num_chains=4)
rmses.plot();
```
<!-- end only -->
<!-- only swift -->
```swift
let numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200]
let rmses = try Bart.rmseByNumTrees(x, .numeric(y), options: options, numTrees: numTrees, numReplicates: 4, holdoutShare: 0.3, run: run)
try Report.save(try Plots.rmseByNumTrees(numTrees: numTrees, rmses: rmses), "rmse_by_num_trees.png", 700, 500)
```
<!-- end only -->
<!-- only javascript -->
```js
mkdirSync("images", { recursive: true });
const rmses = await bm.rmseByNumTrees(X, y, undefined, { seed: 1, numChains: 4 });
await rmses.figure().save("images/rmse_by_num_trees.png");
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang-not-run
{ok, RMSEs} = bartmachine:rmse_by_num_trees(X, Y, Options(1, 4, #{num_trees => [5, 10, 20, 30, 40, 50, 100, 200, 500, 1000, 2000, 5000],
                                                                  num_replicates => 200, holdout_share => 0.3})),
{ok, Figure} = bartmachine:plot_rmse_by_num_trees(RMSEs).
```
<!-- end only -->
<!-- only php -->
```php
$numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200];
$rmses = Bart::rmseByNumTrees($x, $y, new Options(numChains: 4, seed: 1), $numTrees, 4, false, 0.3, $threads);
Plots::rmseByNumTrees($numTrees, $rmses)->savePng("$figures/rmse_by_num_trees.png", 700, 500);
```
<!-- end only -->
<!-- only csharp -->
```csharp
int[] numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200];
double[,] rmses = Bart.RmseByNumTrees(x, y, new BartOptions { NumChains = 4, Seed = 1 }, numTrees, 4, false, 0.3, threads);
using (Figure figure = Plots.RmseByNumTrees(numTrees, rmses))
{
    figure.SavePng(Path.Combine(figures, "rmse_by_num_trees.png"), 700, 500);
}
```
<!-- end only -->
<!-- only java -->
```java
int[] numTrees = {5, 10, 20, 30, 40, 50, 100, 150, 200};
Matrix rmses = Bart.rmseByNumTrees(x, Response.numeric(y), BartOptions.builder().numChains(4).seed(1).build(), numTrees, 4, false, 0.3, run);
Plots.rmseByNumTrees(numTrees, rmses, false).savePng(figures.resolve("rmse_by_num_trees.png"), 700, 500);
```
<!-- end only -->
<!-- only rust -->
```rust,ignore
let rmses = options.clone().seed(1).num_chains(4)
    .rmse_by_num_trees(&x, &y, &[5, 10, 20, 30, 40, 50, 100, 200, 500, 1000, 2000, 5000], 200, Some(0.3))?;
plot::rmse_by_num_trees(&rmses)?.png(800, 600, 1.0)?;
```
<!-- end only -->
<!-- only go -->
```go,ignore
rmses, err := bartmachine.RmseByNumTrees(ctx, x, bartmachine.Values(y), options(1, 4),
	[]int{5, 10, 20, 30, 40, 50, 100, 200, 500, 1000, 2000, 5000}, 200, 0.3)
figure, err := rmses.Plot()
```
<!-- end only -->

<!-- only java csharp php -->
![Out-of-sample RMSE by the number of trees](vignette-figures/rmse_by_num_trees.png)
<!-- end only -->
<!-- only ruby -->
![RMSE by number of trees](images/vignette_rmse_by_num_trees.png)
<!-- end only -->
<!-- only javascript -->
![RMSE by number of trees](images/rmse_by_num_trees.png)
<!-- end only -->
<!-- only swift -->
![Out-of-sample RMSE by the number of trees](rmse_by_num_trees.png)
<!-- end only -->
<!-- only java csharp php ruby javascript swift -->

<!-- end only -->
{{go rust java csharp php erlang ruby javascript swift stata: In R's figure the}} {{python matlab: The}} error falls quickly up to about $m = 50$ and
only slowly after {{go rust java csharp php erlang ruby javascript swift stata: that:}} {{python: that; in R's figure,}} {{matlab: that: in R's
figure,}} with 5,000 trees the RMSE is about 3% lower than with 50, at roughly a hundred times the computing time. That is why 50 is the default.

<!-- only matlab stata -->
Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. {{cross_validate}} takes the points of the
{{matlab: grid, as a struct array, which}} {{stata: grid (`k_cvs()`, `nu_q_cvs()` for the}} pairs {{stata: of}} $\nu$ {{matlab: with $q$;}} {{stata: and $q$, `num_trees_cvs()`) and returns}} the {{matlab: rest is a few lines (`cvModel`, which fits}} {{stata: options of}} the winner {{stata: in
`r(best_options)`,}} with {{matlab: `bartmachine.bartMachine`).}} {{stata: which the model is fitted again.}} The grid has R's order, in which $m$ changes
fastest, as ties go to the first point; the models of the folds have one chain, the final model four. Points that differ only in $(\nu, q)$ share the
models of their folds, whose draws are reweighted by the ratio of the priors of $\sigma^2$, as in R:
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$.
<!-- end only -->
<!-- only python -->
Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default $m \in \{50, 200\}$, $k \in \{2, 3, 5\}$ and $(\nu, q) \in \{(3, 0.90), (3, 0.99), (10, 0.75)\}$. `bm.k_fold_cv` takes the points of the
grid (a list of dicts, which pairs $\nu$ with $q$); the rest is a few lines. The grid has R's order, in which $m$ changes fastest, as ties go to the
first point; the models of the folds have one chain, the final model four. Points that differ only in $(\nu, q)$ share the models of their folds,
whose draws are reweighted by the ratio of the priors of $\sigma^2$, as in R:
<!-- end only -->
<!-- only go rust erlang ruby javascript -->
{{cross_validate}} takes the {{rust: grid as a list of its}} points {{go erlang ruby javascript: of the grid;}} {{rust: ([`Grid::from_points`]);}} the
rest is a few lines. The grid has R's order, in which $m$ changes fastest, as ties go to the first {{go rust ruby javascript: point.}} {{erlang: point: `lists:min` of `{Error, Position}` pairs takes the first of equal errors.}}
<!-- end only -->
<!-- only java csharp swift -->
{{cross_validate}} takes the points of a `Grid`, which holds every combination of the values it is given, so the pairs of $(\nu, q)$ are three grids
made one by {{java swift: `Grid.concat`.}} {{csharp: `Grid.Concat`; the rest is a few lines.}}
<!-- end only -->
<!-- only php -->
`Bart::kFoldCv` takes the grid as a list of grids, each of which holds every combination of the values it is given, so that the pairs of
$(\nu, q)$ make three grids; the rest is a few lines.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
The models of the folds have one chain, the final model four. Points that differ only in $(\nu, q)$ share the models of their folds, whose draws are
reweighted by the ratio of the priors of $\sigma^2$, as in {{go rust csharp php erlang ruby javascript swift: R:}} {{java: R; which model they share
depends on the settings in the grid:}}
<!-- end only -->

<!-- only stata -->
```stata
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) num_chains(1) nolog
local best `r(best_options)'
display "the winner: `best'"
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
estimates store cv
```
<!-- end only -->
<!-- only matlab -->
```matlab
[bart_machine_cv, best, cvStats] = cvModel(X, y);
fprintf('the winner: k = %g, nu = %g, q = %g, m = %d\n', best.K, best.Nu, best.Q, best.NumTrees);
check(780, 'k', best.K); check(780, 'nu', best.Nu); check(780, 'q', best.Q); check(780, 'num_trees', best.NumTrees);
```
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
NU_Q = [(3, 0.9), (3, 0.99), (10, 0.75)]

def cv_model(X, y, k_cvs=(2, 3, 5), num_trees_cvs=(50, 200), alpha_cvs=(0.95,), seed=1, **options):
    points = [dict(num_trees=m, nu=nu, q=q, k=k, alpha=alpha)
              for alpha in alpha_cvs for k in k_cvs for nu, q in NU_Q for m in num_trees_cvs]
    cv = bm.k_fold_cv(X, y, points, k_folds=5, seed=seed, num_chains=1, **options)
    rmse = np.array([bm.regression_errors(y, column)["rmse"] for column in cv.predictions.T])
    best = int(np.argmin(rmse))
    cv_stats = pd.DataFrame(points).assign(oos_error=rmse).sort_values("oos_error", kind="stable")
    model = bm.bart_machine(X, y, seed=seed, num_threads=4, **points[best], **options)
    return model, points[best], cv_stats
```

```python
bart_machine_cv, best, cv_stats = cv_model(X, y)
check(780, k=best["k"], nu=best["nu"], q=best["q"], num_trees=best["num_trees"])
best
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
const NU_Q = [[3, 0.9], [3, 0.99], [10, 0.75]];

async function cvModel(X, y, { kCvs = [2, 3, 5], numTreesCvs = [50, 200], alphaCvs = [0.95], seed = 1, ...options } = {}) {
  const points = alphaCvs.flatMap((alpha) => kCvs.flatMap((k) => NU_Q.flatMap(([nu, q]) => numTreesCvs.map((numTrees) => ({ numTrees, nu, q, k, alpha })))));
  const cv = await bm.kFoldCv(X, y, points, { kFolds: 5, seed, numChains: 1, ...options });
  const oosErrors = points.map((_, j) => rmse(cv.predictions.column(j), y));
  const best = oosErrors.indexOf(Math.min(...oosErrors));
  const cvStats = points.map((point, j) => ({ ...point, oosError: oosErrors[j] })).sort((a, b) => a.oosError - b.oosError);
  const model = await bm.bartMachine(X, y, { seed, numThreads: 4, ...points[best], ...options });
  return { model, best: points[best], cvStats };
}
```

```js
let { model: bartMachineCv, best } = await cvModel(X, y);
check(780, { k: best.k, nu: best.nu, q: best.q, num_trees: best.numTrees });
console.log(best);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
ArgMin = fun(L) -> element(2, lists:min(lists:zip(L, lists:seq(1, length(L))))) end,
BartMachineCV = fun(X0, Y0, Seed, AlphaCVs) ->
    Grid = [#{num_trees => M, nu => Nu, q => Q, k => K, alpha => Alpha}
            || Alpha <- AlphaCVs, K <- [2, 3, 5], {Nu, Q} <- [{3, 0.9}, {3, 0.99}, {10, 0.75}], M <- [50, 200]],
    {ok, #{predictions := Predictions}} = bartmachine:k_fold_cv(X0, Y0, Options(Seed, 1, #{grid => Grid})),
    OOSError = [element(3, Errors(Y0, P)) || P <- Predictions],
    Best = lists:nth(ArgMin(OOSError), Grid),
    {ok, Model} = bartmachine:bart_machine(X0, Y0, Options(Seed, 0, Best#{num_threads => 4})),
    #{model => Model, best => Best, grid => Grid, oos_error => OOSError}
end,
#{model := CVModel, best := Best} = BartMachineCV(X, Y, 1, [0.95]),
io:format("bartMachine CV win: k: ~p nu, q: ~p, ~p m: ~p~n", [maps:get(K, Best) || K <- [k, nu, q, num_trees]]).
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
struct Cv {
    model: Model,
    best: GridPoint,
    grid: Vec<GridPoint>,
    oos_error: Vec<f64>,
}
fn fit_cv(options: &Options, x: &Table, y: &[f64], alpha_cvs: &[f64]) -> bartmachine::Result<Cv> {
    let mut grid = Vec::new();
    for &alpha in alpha_cvs {
        for k in [2.0, 3.0, 5.0] {
            for (nu, q) in [(3.0, 0.9), (3.0, 0.99), (10.0, 0.75)] {
                for num_trees in [50, 200] {
                    grid.push(GridPoint { k: Some(k), nu: Some(nu), q: Some(q), alpha: Some(alpha), num_trees: Some(num_trees) });
                }
            }
        }
    }
    let cv = options.clone().num_chains(1).k_fold_cv(x, y, &Grid::from_points(grid.clone()), &Folds::KFolds(5))?;
    let oos_error: Vec<f64> = (0..grid.len()).map(|g| bartmachine::regression_errors(y, cv.column(g)).map(|e| e.rmse)).collect::<bartmachine::Result<_>>()?;
    let best = grid[(0..grid.len()).fold(0, |b, g| if oos_error[g] < oos_error[b] { g } else { b })];
    let o = options.clone().num_threads(4).k(best.k.unwrap()).nu(best.nu.unwrap()).q(best.q.unwrap());
    let model = o.alpha(best.alpha.unwrap()).num_trees(best.num_trees.unwrap()).bart_machine(x, y)?;
    Ok(Cv { model, best, grid, oos_error })
}
```

```rust
let bart_machine_cv = fit_cv(&options.clone().seed(1), &x, &y, &[0.95])?;
let best = bart_machine_cv.best;
let (k, nu, q, m) = (best.k.unwrap(), best.nu.unwrap(), best.q.unwrap(), best.num_trees.unwrap());
println!("bartMachine CV win: k: {k} nu, q: {nu}, {q} m: {m}");
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
type CV struct {
	Model    *bartmachine.Model
	Best     bartmachine.GridPoint
	Grid     []bartmachine.GridPoint
	OOSError []float64
}

func BartMachineCV(ctx context.Context, x *bartmachine.Table, y []float64, o func(numChains int) *bartmachine.Options, alphaCVs []float64) CV {
	var grid []bartmachine.GridPoint
	for _, alpha := range alphaCVs {
		for _, k := range []float64{2, 3, 5} {
			for _, nuQ := range [][2]float64{{3, 0.9}, {3, 0.99}, {10, 0.75}} {
				for _, numTrees := range []int{50, 200} {
					grid = append(grid, bartmachine.GridPoint{K: k, Nu: nuQ[0], Q: nuQ[1], Alpha: alpha, NumTrees: numTrees})
				}
			}
		}
	}
	cv := Must(bartmachine.KFoldCv(ctx, x, bartmachine.Values(y), o(1), grid, bartmachine.Folds{KFolds: 5}))
	out := CV{Grid: grid}
	best := 0
	for g := range grid {
		out.OOSError = append(out.OOSError, Must(bartmachine.ErrorsOfRegression(y, cv.Col(g))).RMSE)
		if out.OOSError[g] < out.OOSError[best] {
			best = g
		}
	}
	out.Best = grid[best]
	final := o(0) // four chains on four threads, as R's default on four cores
	final.NumThreads = 4
	final.K, final.Nu, final.Q, final.Alpha, final.NumTrees = out.Best.K, out.Best.Nu, out.Best.Q, out.Best.Alpha, out.Best.NumTrees
	out.Model = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), final))
	return out
}
```
<!-- end only -->
<!-- only go ruby javascript matlab -->

<!-- end only -->
<!-- only go -->
```go
seeded := func(numChains int) *bartmachine.Options { return options(1, numChains) }
bartMachineCV := BartMachineCV(ctx, x, y, seeded, []float64{0.95})
best := bartMachineCV.Best
fmt.Printf("bartMachine CV win: k: %v nu, q: %v, %v m: %v\n", best.K, best.Nu, best.Q, best.NumTrees)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 780 -->
<!-- end only -->
<!-- only swift -->
```swift
let regressionGrid = Grid.concat([
    Grid(k: [2, 3, 5], q: [0.9], nu: [3], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.99], nu: [3], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.75], nu: [10], numTrees: [50, 200]),
])
let cv = try Bart.kFoldCv(x, .numeric(y), options: oneChain, grid: regressionGrid, kFolds: 5, run: run)
var cvOptions = cv.points[cv.best]
cvOptions.numChains = 4
var cvPerThread = cvOptions
cvPerThread.numChains = 0
let bartMachineCv = try Bart.bartMachine(x, .numeric(y), options: cvPerThread, run: run)
print("  bartMachine CV win: k: \(Report.round(cvOptions.k!, 2)) nu, q: \(Report.round(cvOptions.nu, 2)), \(Report.round(cvOptions.q, 2)) m: \(cvOptions.numTrees)")
```
<!-- end only -->
<!-- only php -->
```php
$regressionGrid = [
    ['k' => [2, 3, 5], 'q' => [0.9], 'nu' => [3], 'numTrees' => [50, 200]],
    ['k' => [2, 3, 5], 'q' => [0.99], 'nu' => [3], 'numTrees' => [50, 200]],
    ['k' => [2, 3, 5], 'q' => [0.75], 'nu' => [10], 'numTrees' => [50, 200]],
];
$cv = Bart::kFoldCv($x, $y, new Options(numChains: 1, seed: 1), $regressionGrid, 5, $threads);
$cvOptions = $cv->points[$cv->best]->with(numChains: 4);
$bartMachineCv = Bart::bartMachine($x, $y, $cvOptions->with(numChains: 0), $threads);
printf("  bartMachine CV win: k: %s nu, q: %s, %s m: %d\n", Report::round($cvOptions->k, 2), Report::round($cvOptions->nu, 2),
    Report::round($cvOptions->q, 2), $cvOptions->numTrees);
```
<!-- end only -->
<!-- only csharp -->
```csharp
Grid regressionGrid = Grid.Concat(
    new Grid { K = [2, 3, 5], Nu = [3], Q = [0.9], NumTrees = [50, 200] },
    new Grid { K = [2, 3, 5], Nu = [3], Q = [0.99], NumTrees = [50, 200] },
    new Grid { K = [2, 3, 5], Nu = [10], Q = [0.75], NumTrees = [50, 200] });
CrossValidation cv = Bart.KFoldCv(x, y, new BartOptions { NumChains = 1, Seed = 1 }, regressionGrid, 5, threads);
BartOptions cvOptions = regressionGrid.At(cv.Best, new BartOptions { NumChains = 4, Seed = 1 });
BartModel bartMachineCv = Bart.BartMachine(x, y, cvOptions with { NumChains = 0 }, threads);
Console.WriteLine($"  bartMachine CV win: k: {cvOptions.K} nu, q: {cvOptions.Nu}, {cvOptions.Q} m: {cvOptions.NumTrees}");
```
<!-- end only -->
<!-- only java -->
```java
Grid regressionGrid = Grid.concat(
        Grid.builder().k(2, 3, 5).nu(3).q(0.9).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(3).q(0.99).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(10).q(0.75).numTrees(50, 200).build());
CrossValidation cv = Bart.kFoldCv(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(), regressionGrid, 5, run);
BartOptions cvOptions = regressionGrid.at(cv.best(), BartOptions.builder().numChains(4).seed(1).build());
BartModel bartMachineCv = Bart.bartMachine(x, Response.numeric(y), cvOptions.toBuilder().numChains(0).build(), run);
System.out.printf("  bartMachine CV win: k: %s nu, q: %s, %s m: %d%n", Report.round(cvOptions.k().getAsDouble(), 2), Report.round(cvOptions.nu(), 2),
        Report.round(cvOptions.q(), 2), cvOptions.numTrees());
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

{{cv_errors}} holds the out-of-fold RMSE of every point of the grid.

<!-- end only -->
The winning model has more trees. Its in-sample statistics are better than those of the default {{go rust java csharp php erlang ruby javascript
python matlab stata: model,}} {{swift: model (L1 = 7.30, L2 = 0.56 and pseudo-R² = 0.982, against 7.99, 0.64 and 0.979),}} and so is its out-of-sample
error, assessed with the same folds (which favors it slightly, as its hyperparameters were chosen on the same {{go rust php erlang ruby javascript
python matlab stata: data):}} {{java csharp swift: data). In sample:}}

<!-- only stata -->
```stata
k_fold_cv, k_folds(10) num_chains(1) generate(oofcv) nolog
bart_predict_for_test_data log_price oofcv1
display "L1_err = " %9.5f r(L1_err) "   L2_err = " %9.6f r(L2_err) "   rmse = " %9.6f r(rmse) "   PseudoRsq = " %9.7f r(PseudoRsq)
```
<!-- end only -->
<!-- only matlab -->
```matlab
cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 1, 'K', 2, 'Nu', 3, 'Q', 0.99, 'NumTrees', 200);
oos = errorsOf(y, cv.Predictions(:, 1));
fprintf('L1_err %.7g, L2_err %.7g, rmse %.7g, PseudoRsq %.7g\n', oos.L1_err, oos.L2_err, oos.rmse, oos.PseudoRsq);
check(804, 'L1_err', oos.L1_err); check(804, 'L2_err', oos.L2_err); check(804, 'rmse', oos.rmse); check(804, 'PseudoRsq', oos.PseudoRsq);
```
<!-- end only -->
<!-- only python -->
```python
cv = bm.k_fold_cv(X, y, k_folds=10, seed=1, num_chains=1, k=2, nu=3, q=0.99, num_trees=200)
check(804, **bm.regression_errors(y, cv.predictions[:, 0]))
{name: round(float(value), 7) for name, value in bm.regression_errors(y, cv.predictions[:, 0]).items()}
```
<!-- end only -->
<!-- only swift -->
```swift
let inSample = Report.errors(y, try bartMachineCv.predict(x))
print("in sample: L1 \(Report.round(inSample[0], 2)), L2 \(Report.round(inSample[1], 2)), pseudo-R^2 \(Report.round(inSample[3], 3))")
```
<!-- end only -->
<!-- only javascript -->
```js
cv = await bm.kFoldCv(X, y, {}, { kFolds: 10, seed: 1, numChains: 1, k: 2, nu: 3, q: 0.99, numTrees: 200 });
check(804, errors(y, cv.predictions.column(0)));
console.log(Object.fromEntries(Object.entries(errors(y, cv.predictions.column(0))).map(([name, v]) => [name, round(v, 7)])));
```
<!-- end only -->
<!-- only ruby -->
```ruby
cv = BartMachine.k_fold_cv(x, y, k_folds: 10, seed: 1, num_chains: 1, k: 2, nu: 3, q: 0.99, num_trees: 200, num_threads: THREADS)
oos = errors(y, cv.predictions.map(&:first))
check(804, **oos)
p oos.transform_values { |v| v.round(7) }
```
<!-- end only -->
<!-- only erlang -->
```erlang
CVSettings = maps:without([alpha], Best),
io:format("~s", [KFoldCV(X, Y, Options(1, 1, CVSettings#{k_folds => 10}))]).
```
<!-- end only -->
<!-- only php -->
```php
$inSample = Report::errors($y, $bartMachineCv->predict($x));
printf("in sample: L1 %s, L2 %s, pseudo-R^2 %s\n", Report::round($inSample[0], 2), Report::round($inSample[1], 2), Report::round($inSample[3], 3));
```
<!-- end only -->
<!-- only csharp -->
```csharp
double[] inSample = Report.Errors(y, bartMachineCv.Predict(x));
Console.WriteLine($"in sample: L1 {Report.Round(inSample[0], 2)}, L2 {Report.Round(inSample[1], 2)}, pseudo-R^2 {Report.Round(inSample[3], 3)}");
```
<!-- end only -->
<!-- only java -->
```java
double[] inSample = Report.errors(y, bartMachineCv.predict(x));
System.out.printf("in sample: L1 %s, L2 %s, pseudo-R^2 %s%n", Report.round(inSample[0], 2), Report.round(inSample[1], 2),
        Report.round(inSample[3], 3));
```
<!-- end only -->
<!-- only ruby javascript matlab -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

Out of sample, by 10-fold cross-validation with its settings:

<!-- end only -->
<!-- only rust -->
```rust
let cv_options = options.clone().seed(1).k(k).nu(nu).q(q).num_trees(m);
println!("{}", k_fold_cv(&cv_options.clone().num_chains(1), &x, &y, 10)?);
```
<!-- end only -->
<!-- only go -->
```go
cvSettings := func(o *bartmachine.Options) { o.K, o.Nu, o.Q, o.NumTrees = best.K, best.Nu, best.Q, best.NumTrees }
fmt.Println(KFoldCV(ctx, x, y, options(1, 1, cvSettings), 10))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 804 -->
<!-- end only -->
<!-- only swift -->
```swift
var cvOneChain = cvOptions
cvOneChain.numChains = 1
let tenFoldCv = try Bart.kFoldCv(x, .numeric(y), options: cvOneChain, grid: Grid(k: [2]), kFolds: 10, run: run)
let outOfSample = Report.errors(y, tenFoldCv.predictions.column(0))
print("L1_err \(Report.signif(outOfSample[0], 7))\nL2_err \(Report.signif(outOfSample[1], 7))\nrmse \(Report.signif(outOfSample[2], 7))\n"
      + "PseudoRsq \(Report.signif(outOfSample[3], 7))")
```
<!-- end only -->
<!-- only php -->
```php
$tenFoldCv = Bart::kFoldCv($x, $y, $cvOptions->with(numChains: 1), ['k' => [2]], 10, $threads);
$outOfSample = Report::errors($y, $tenFoldCv->predictions->column(0));
printf("L1_err %s\nL2_err %s\nrmse %s\nPseudoRsq %s\n", ...array_map(static fn (float $v): string => Report::signif($v, 7), $outOfSample));
```
<!-- end only -->
<!-- only csharp -->
```csharp
CrossValidation tenFoldCv = Bart.KFoldCv(x, y, cvOptions with { NumChains = 1 }, new Grid { K = [2] }, 10, threads);
double[] outOfSample = Report.Errors(y, Report.Column(tenFoldCv.Predictions, 0));
Console.WriteLine($"L1_err {Report.Signif(outOfSample[0], 7)}\nL2_err {Report.Signif(outOfSample[1], 7)}\nrmse {Report.Signif(outOfSample[2], 7)}\n" +
    $"PseudoRsq {Report.Signif(outOfSample[3], 7)}");
```
<!-- end only -->
<!-- only java -->
```java
CrossValidation tenFoldCv = Bart.kFoldCv(x, Response.numeric(y), cvOptions.toBuilder().numChains(1).build(), Grid.builder().k(2).build(),
        10, run);
double[] outOfSample = Report.errors(y, tenFoldCv.predictions().column(0));
System.out.printf("L1_err %s%nL2_err %s%nrmse %s%nPseudoRsq %s%n", Report.signif(outOfSample[0], 7), Report.signif(outOfSample[1], 7),
        Report.signif(outOfSample[2], 7), Report.signif(outOfSample[3], 7));
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only matlab -->
The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5,
which favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of $\alpha$ (the columns of `cvStats` are $k$,
$\nu$, $q$, $m$, $\alpha$ and the RMSE) shows that the default wins:
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift matlab -->

<!-- end only -->
<!-- only matlab -->
```matlab
[~, ~, cvStatsAlpha] = cvModel(X, y, [0.5 0.95]);
minima = [min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.5, 6)), min(cvStatsAlpha(cvStatsAlpha(:, 5) == 0.95, 6))];
fprintf('alpha 0.5: %.7f   alpha 0.95: %.7f\n', minima);
check(819, 'min_oos_error', minima);
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->
The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5,
which favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of $\alpha$ shows that the default wins:
<!-- end only -->
<!-- only stata -->
The hyperparameter $\alpha$ of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too (`alpha_cvs()`). Adding
the value 0.5, which favors smaller trees, doubles the grid to 36 points, run here as two grids of 18, one per value of $\alpha$ (the models of the
folds are shared only by points that differ in $(\nu, q)$, so the errors are the same); the lowest out-of-sample RMSE at each value of $\alpha$ shows
that the default wins:
<!-- end only -->

<!-- only stata -->
```stata
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.5) num_chains(1) nolog
display "alpha 0.5:  " %9.7f r(best_loss)
k_fold_cv, k_cvs(2 3 5) nu_q_cvs(3 0.9 3 0.99 10 0.75) num_trees_cvs(50 200) alpha_cvs(0.95) num_chains(1) nolog
display "alpha 0.95: " %9.7f r(best_loss)
```
<!-- end only -->
<!-- only python -->
```python
_, _, cv_stats_alpha = cv_model(X, y, alpha_cvs=(0.5, 0.95))
check(819, min_oos_error=cv_stats_alpha.groupby("alpha")["oos_error"].min())
print(cv_stats_alpha.groupby("alpha")["oos_error"].min().to_string(float_format="%.7f"))
```
<!-- end only -->
<!-- only javascript -->
```js
const { cvStats: cvStatsAlpha } = await cvModel(X, y, { alphaCvs: [0.5, 0.95] });
const lowest = [0.5, 0.95].map((alpha) => Math.min(...cvStatsAlpha.filter((s) => s.alpha === alpha).map((s) => s.oosError)));
check(819, { min_oos_error: lowest });
console.log({ "0.5": round(lowest[0], 7), "0.95": round(lowest[1], 7) });
```
<!-- end only -->
<!-- only ruby -->
```ruby
_, _, cv_stats_alpha = cv_model(x, y, alpha_cvs: [0.5, 0.95])
lowest = cv_stats_alpha.group_by { |s| s[:alpha] }.sort.to_h.transform_values { |stats| stats.map { |s| s[:oos_error] }.min }
check(819, min_oos_error: lowest.values)
p lowest.transform_values { |v| v.round(7) }
```
<!-- end only -->
<!-- only erlang -->
```erlang
%% as R prints a vector: with the same decimals for all, as many as one of them needs for 7 significant digits
RVector = fun(Values) ->
    Decimals = fun(V) ->
        case max(0, 6 - floor(math:log10(abs(V)))) of
            0 -> 0;
            D -> [_, After] = string:split(Fixed(V, D), "."), length(string:trim(After, trailing, "0"))
        end
    end,
    Most = lists:max([Decimals(V) || V <- Values]),
    lists:join(" ", [Fixed(V, Most) || V <- Values])
end,
#{grid := AlphaGrid, oos_error := AlphaErrors} = BartMachineCV(X, Y, 1, [0.5, 0.95]),
Lowest = fun(Alpha) -> lists:min([E || {#{alpha := A}, E} <- lists:zip(AlphaGrid, AlphaErrors), A == Alpha]) end,
io:format("      0.5      0.95~n~s~n", [RVector([Lowest(0.5), Lowest(0.95)])]).
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
// as R prints a vector: with the same decimals for all, as many as one of them needs for 7 significant digits
fn r_vector(values: &[f64]) -> String {
    let decimals = |v: f64| {
        let d = (6 - v.abs().log10().floor() as i32).max(0) as usize;
        if d == 0 { 0 } else { format!("{v:.d$}").split('.').nth(1).unwrap().trim_end_matches('0').len() }
    };
    let d = values.iter().map(|&v| decimals(v)).max().unwrap_or(0);
    values.iter().map(|v| format!("{v:.d$}")).collect::<Vec<_>>().join(" ")
}
```

```rust
let with_alpha = fit_cv(&options.clone().seed(1), &x, &y, &[0.5, 0.95])?;
let lowest = |alpha: f64| {
    let errors = with_alpha.grid.iter().zip(&with_alpha.oos_error).filter(|(p, _)| p.alpha == Some(alpha)).map(|(_, e)| *e);
    errors.fold(f64::INFINITY, f64::min)
};
println!("      0.5      0.95\n{}", r_vector(&[lowest(0.5), lowest(0.95)]));
```
<!-- end only -->
<!-- only go -->
```go
withAlpha := BartMachineCV(ctx, x, y, seeded, []float64{0.5, 0.95})
lowest := map[float64]float64{0.5: math.Inf(1), 0.95: math.Inf(1)}
for g, point := range withAlpha.Grid {
	lowest[point.Alpha] = min(lowest[point.Alpha], withAlpha.OOSError[g])
}
fmt.Printf("      0.5      0.95\n%s\n", RVector([]float64{lowest[0.5], lowest[0.95]}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 819 -->
<!-- end only -->
<!-- only swift -->
```swift
let alphaGrid = Grid.concat([
    Grid(k: [2, 3, 5], q: [0.9], nu: [3], alpha: [0.5, 0.95], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.99], nu: [3], alpha: [0.5, 0.95], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.75], nu: [10], alpha: [0.5, 0.95], numTrees: [50, 200]),
])
let alphaCv = try Bart.kFoldCv(x, .numeric(y), options: oneChain, grid: alphaGrid, kFolds: 5, run: run)
var lowest: [Double: Double] = [:]
for (point, error) in zip(alphaCv.points, alphaCv.errors) {
    lowest[point.alpha] = min(lowest[point.alpha] ?? .infinity, error)
}
print(lowest.keys.sorted().map { "\($0)" }.joined(separator: "      "))
print(lowest.keys.sorted().map { Report.signif(lowest[$0]!, 7) }.joined(separator: " "))
```
<!-- end only -->
<!-- only php -->
```php
$alphaGrid = [
    ['k' => [2, 3, 5], 'q' => [0.9], 'nu' => [3], 'alpha' => [0.5, 0.95], 'numTrees' => [50, 200]],
    ['k' => [2, 3, 5], 'q' => [0.99], 'nu' => [3], 'alpha' => [0.5, 0.95], 'numTrees' => [50, 200]],
    ['k' => [2, 3, 5], 'q' => [0.75], 'nu' => [10], 'alpha' => [0.5, 0.95], 'numTrees' => [50, 200]],
];
$alphaCv = Bart::kFoldCv($x, $y, new Options(numChains: 1, seed: 1), $alphaGrid, 5, $threads);
$lowest = [];
foreach ($alphaCv->points as $g => $point) {
    $lowest[(string) $point->alpha] = min($lowest[(string) $point->alpha] ?? INF, $alphaCv->errors[$g]);
}
ksort($lowest);
echo implode('      ', array_keys($lowest)), "\n", implode(' ', array_map(static fn (float $e): string => Report::signif($e, 7), $lowest)), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Grid alphaGrid = Grid.Concat(
    new Grid { K = [2, 3, 5], Nu = [3], Q = [0.9], Alpha = [0.5, 0.95], NumTrees = [50, 200] },
    new Grid { K = [2, 3, 5], Nu = [3], Q = [0.99], Alpha = [0.5, 0.95], NumTrees = [50, 200] },
    new Grid { K = [2, 3, 5], Nu = [10], Q = [0.75], Alpha = [0.5, 0.95], NumTrees = [50, 200] });
CrossValidation alphaCv = Bart.KFoldCv(x, y, new BartOptions { NumChains = 1, Seed = 1 }, alphaGrid, 5, threads);
var lowest = Enumerable.Range(0, alphaGrid.Count).GroupBy(g => alphaGrid.At(g, new BartOptions()).Alpha, g => alphaCv.Errors[g])
    .OrderBy(group => group.Key).ToDictionary(group => group.Key, group => group.Min());
Console.WriteLine(string.Join("      ", lowest.Keys));
Console.WriteLine(string.Join(" ", lowest.Values.Select(e => Report.Signif(e, 7))));
```
<!-- end only -->
<!-- only java -->
```java
Grid alphaGrid = Grid.concat(
        Grid.builder().k(2, 3, 5).nu(3).q(0.9).alpha(0.5, 0.95).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(3).q(0.99).alpha(0.5, 0.95).numTrees(50, 200).build(),
        Grid.builder().k(2, 3, 5).nu(10).q(0.75).alpha(0.5, 0.95).numTrees(50, 200).build());
CrossValidation alphaCv = Bart.kFoldCv(x, Response.numeric(y), BartOptions.builder().numChains(1).seed(1).build(), alphaGrid, 5, run);
Map<Double, Double> lowest = new TreeMap<>();
for (int g = 0; g < alphaGrid.size(); g++) {
    lowest.merge(alphaGrid.at(g, BartOptions.defaults()).alpha(), alphaCv.errors()[g], Math::min);
}
System.out.println(lowest.keySet().stream().map(String::valueOf).collect(Collectors.joining("      ")));
System.out.println(lowest.values().stream().map(e -> Report.signif(e, 7)).collect(Collectors.joining(" ")));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws $k$ along with the trees, so that one model averages over it. The {{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} has the option {{go csharp: `SampleK`,}} {{rust erlang python: `sample_k`,}} {{java php javascript swift: `sampleK`,}} {{ruby: `sample_k:`,}} {{matlab: `'SampleK'` of `bartmachine.bartMachine` (by default on for
classification only),}} {{stata: `sample_k`,}} and {{go: `BartMachineCV`}} {{rust: [`Options::bart_machine_cv`]}} {{java swift: `Bart.bartMachineCV`}} {{csharp: `Bart.BartMachineCV`}} {{php: `Bart::bartMachineCV`}} {{erlang: `bartmachine:bart_machine_cv`}} {{ruby: `BartMachine.bart_machine_cv`}} {{javascript: `bm.bartMachineCV`}} {{python: `bm.bart_machine_cv`}} {{matlab: `bartmachine.bartMachineCV`}} {{stata: [`bart_machine_cv`](help:bart_machine_cv)}} has the searches.

<!-- only java php swift -->
The same function can compare the points with shorter chains (R's `cv_chain_share`). {{sample_k_3}} gives the variance of the leaf values an
inverse gamma prior. On real classification data this lowered the Brier score about as much as cross-validating $k$, in a few percent of the time; for
regression it made little difference.
<!-- end only -->
<!-- only go rust erlang -->
Predictions are made with {{predict}}. For the first seven automobiles {{go erlang: (`RVector`}} {{rust: (`r_vector`, above,}} writes them as R does):
<!-- end only -->
<!-- only java csharp php ruby javascript swift python matlab stata -->
Predictions are made with {{predict}}. For the first seven automobiles:
<!-- end only -->
<!-- only go rust java php erlang swift python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
predict yhat_cv in 1/7
list yhat_cv in 1/7
```
<!-- end only -->
<!-- only matlab -->
```matlab
yHat = predict(bart_machine_cv, rowsOf(X, 1:7));
fprintf('%.6f ', yHat); fprintf('\n');
check(890, 'y_hat', yHat);
```
<!-- end only -->
<!-- only python -->
```python
check(890, y_hat=bart_machine_cv.predict(X.iloc[:7]))
bart_machine_cv.predict(X.iloc[:7]).round(6)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, FirstSeven} = bartmachine:predict(CVModel, Rows(lists:seq(1, 7), X)),
io:format("~s~n", [RVector(FirstSeven)]).
```
<!-- end only -->
<!-- only rust -->
```rust
let first_seven = automobile.rows(&complete[..7]).without(&["log_price"]).table()?;
println!("{}", r_vector(&bart_machine_cv.model.predict(&first_seven)?));
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
// RVector writes numbers as R prints a vector: with the same decimals for all, as many as one of them needs for 7 significant digits.
func RVector(values []float64) string {
	d := 0
	for _, v := range values {
		if digits := max(0, 6-int(math.Floor(math.Log10(math.Abs(v))))); digits > 0 {
			d = max(d, len(strings.TrimRight(strings.Split(strconv.FormatFloat(v, 'f', digits, 64), ".")[1], "0")))
		}
	}
	var out []string
	for _, v := range values {
		out = append(out, strconv.FormatFloat(v, 'f', d, 64))
	}
	return strings.Join(out, " ")
}
```
<!-- end only -->
<!-- only go java csharp php ruby javascript swift matlab -->

<!-- end only -->
<!-- only javascript -->
```js
const first7 = await bartMachineCv.predict(rows(X, range(0, 7)));
check(890, { y_hat: first7 });
console.log(round(first7, 6));
```
<!-- end only -->
<!-- only ruby -->
```ruby
first7 = bart_machine_cv.predict(rows(x, 0...7), num_threads: THREADS)
check(890, y_hat: first7)
p first7.map { |v| v.round(6) }
```
<!-- end only -->
<!-- only go -->
```go
firstSeven := automobile.Rows(complete[:7]).Without("log_price").Table()
fmt.Println(RVector(Must(bartMachineCV.Model.Predict(ctx, firstSeven))))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 890 -->
<!-- end only -->
<!-- only swift -->
```swift
let firstSeven = try bartMachineCv.predict(try xFrame.rows(Array(0..<7)).table())
print(firstSeven.map { Report.round($0, 6) }.joined(separator: " "))
```
<!-- end only -->
<!-- only php -->
```php
$firstSeven = $bartMachineCv->predict($xFrame->selectRows(range(0, 6))->table());
echo implode(' ', array_map(static fn (float $v): string => Report::round($v, 6), $firstSeven)), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
double[] firstSeven = bartMachineCv.Predict(xFrame.SelectRows(0..7).Table());
Console.WriteLine(string.Join(" ", firstSeven.Select(v => Report.Round(v, 6))));
```
<!-- end only -->
<!-- only java -->
```java
double[] firstSeven = bartMachineCv.predict(xFrame.rows(0, 7).table());
System.out.println(Arrays.stream(firstSeven).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

New data are matched to the training columns by name, and their factors by the names of the levels.

<!-- end only -->
<!-- only swift -->
### Assumption checking
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Assumption checking
<!-- end only -->

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The {{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} has a check for each assumption about the noise, with R's names: {{check_error_normality}},
{{check_homoskedasticity}} and {{check_independence}}. {{stata: Their help is that of [`check_assumption`](help:check_assumption).}} For the sampler see *Convergence of the sampler* below. This section takes the three in turn
on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an assumption of BART:
see *Is a linear model enough?*, {{go rust java csharp php erlang ruby javascript swift python matlab: in *Tests*.)}} {{stata: below.)}}

<!-- only swift -->
#### Mean-zero and normal noise
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Mean-zero and normal noise
<!-- end only -->

{{check_error_normality}} tests the residuals in two ways: the Shapiro-Wilk test of normality, and the $t$-test of a mean of zero, which is the one in
the model's summary. {{go rust java csharp php ruby javascript swift: Its result has the tests and, as `figure`,}} {{erlang: Its result has the tests
and, under `figure`,}} {{python: Its result has the tests, and it draws}} {{matlab: Its result has the tests, and it draws}} {{stata: It shows the
tests, which are then in `r(tests)`, and draws}} the normal QQ-plot of the residuals, {{go rust java csharp php erlang ruby javascript swift: which the
engine draws. Here it is saved as a PNG file}} {{python: which the engine describes and matplotlib draws}} {{matlab: as R does}} {{stata: as R does}}
{{go: beside this page (in `docs/vignette`).}} {{rust: (the copy beside this page was compressed afterwards by `docs/vignette_tool.py figures`, as the
engine writes PNG files without compression; the pixels are the same).}} {{java csharp php: beside this page (in `docs/vignette-figures`).}} {{erlang:
beside this page (in `guides/vignette`).}} {{ruby: beside this page (in `guide/images`).}} {{javascript: beside this page (in `docs/images`).}}
{{swift: in the catalog's `Resources`.}} {{python: (the result has it as `figure` too).}} {{matlab: (`'Plot', false` leaves it out).}} {{stata:
(`noplot` leaves it out).}} {{go rust java csharp php erlang swift: The helper before the check prints the tests, with the digits that R prints; `NA`
is a test without degrees of freedom.}} {{ruby javascript python: The helper before the check only gathers the numbers for the comparison with R's
vignette.}}

<!-- only go -->
<!-- helper -->
```go
func SavePNG(name string, figure *bartmachine.Figure, err error, width, height int) {
	if err != nil {
		panic(err)
	}
	file := Must(os.Create(filepath.Join("docs", "vignette", name)))
	defer file.Close()
	// as a compressed PNG file: Figure.PNG writes one without compression
	if err := png.Encode(file, figure.Image(width, height, 1)); err != nil {
		panic(err)
	}
}

// columnOfTests writes numbers as R prints a column of a data frame: with the same decimals for all, as many as one of them needs for 7 significant
// digits, or all as powers of ten if that takes more than 10 decimals.
func columnOfTests(values []float64) []string {
	decimals := 0
	for _, v := range values {
		if v == 0 || math.IsNaN(v) {
			continue
		}
		if digits := 6 - int(math.Floor(math.Log10(math.Abs(v)))); digits > 0 {
			decimals = max(decimals, len(strings.TrimRight(strings.Split(strconv.FormatFloat(v, 'f', digits, 64), ".")[1], "0")))
		}
	}
	var out []string
	for _, v := range values {
		if math.IsNaN(v) {
			out = append(out, "NA")
		} else if decimals > 10 {
			out = append(out, strconv.FormatFloat(v, 'e', 6, 64))
		} else {
			out = append(out, strconv.FormatFloat(v, 'f', decimals, 64))
		}
	}
	return out
}

// PrintTests prints the tests of a check, their numbers as R prints them.
func PrintTests(checks *bartmachine.AssumptionChecks) {
	var statistic, df, pValue []float64
	for _, t := range checks.Tests {
		statistic, df, pValue = append(statistic, t.Statistic), append(df, t.DF), append(pValue, t.PValue)
	}
	s, d, p := columnOfTests(statistic), columnOfTests(df), columnOfTests(pValue)
	fmt.Printf("%16s %13s %3s %12s %4s\n", "test", "statistic", "df", "p_value", "n")
	for i, t := range checks.Tests {
		fmt.Printf("%16s %13s %3s %12s %4d\n", t.Test, s[i], d[i], p[i], t.N)
	}
}
```

```go
normality := Must(bartMachineCV.Model.CheckAssumptionErrorNormality(nil))
PrintTests(normality)
SavePNG("residuals_qq.png", normality.Figure, nil, 800, 600)
```
<!-- output -->
<!-- R: 921 -->
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
// numbers as R prints a column of a data frame: with the same decimals for all, as many as one of them needs for 7 significant digits, or all as
// powers of ten if that takes more than 10 decimals
fn test_column(values: &[f64]) -> Vec<String> {
    let decimals = |v: f64| {
        let d = if v == 0.0 || v.is_nan() { 0 } else { (6 - v.abs().log10().floor() as i32).max(0) as usize };
        if d == 0 { 0 } else { format!("{v:.d$}").split('.').nth(1).unwrap().trim_end_matches('0').len() }
    };
    let d = values.iter().map(|&v| decimals(v)).max().unwrap_or(0);
    let power = |v: f64| {
        let text = format!("{v:.6e}");
        let (mantissa, exponent) = text.split_once('e').unwrap();
        let exponent: i32 = exponent.parse().unwrap();
        format!("{mantissa}e{}{:02}", if exponent < 0 { '-' } else { '+' }, exponent.abs())
    };
    values.iter().map(|&v| if v.is_nan() { "NA".to_string() } else if d > 10 { power(v) } else { format!("{v:.d$}") }).collect()
}
// the tests of a check, their numbers as R prints them
fn tests_table(checks: &bartmachine::AssumptionChecks) -> String {
    let column = |value: fn(&bartmachine::AssumptionTest) -> f64| test_column(&checks.tests.iter().map(value).collect::<Vec<_>>());
    let (statistic, df, p_value) = (column(|t| t.statistic), column(|t| t.df.unwrap_or(f64::NAN)), column(|t| t.p_value));
    let mut lines = vec![format!("{:>16} {:>13} {:>3} {:>12} {:>4}", "test", "statistic", "df", "p_value", "n")];
    for (i, t) in checks.tests.iter().enumerate() {
        lines.push(format!("{:>16} {:>13} {:>3} {:>12} {:>4}", t.test, statistic[i], df[i], p_value[i], t.n));
    }
    lines.join("\n")
}
```

```rust
let normality = bart_machine_cv.model.check_assumption_error_normality(&bartmachine::NormalityOptions::new())?;
println!("{}", tests_table(&normality));
std::fs::write("residuals_qq.png", normality.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
```
<!-- output -->
<!-- R: 921 -->
<!-- end only -->
<!-- only java -->
<!-- helper -->
```java
/** The tests of a check, their numbers printed as R prints them. */
class Tests {
    /** The same decimals for all, as many as one of them needs for 7 significant digits, or powers of ten if that takes more than 10 decimals */
    static List<String> column(DoubleStream column) {
        double[] values = column.toArray();
        int decimals = 0;
        for (double v : values) {
            if (v != 0 && !Double.isNaN(v)) {
                String text = String.format("%." + Math.max(0, 6 - (int) Math.floor(Math.log10(Math.abs(v)))) + "f", v);
                decimals = Math.max(decimals, text.contains(".") ? text.replaceAll("0+$", "").length() - text.indexOf('.') - 1 : 0);
            }
        }
        String format = decimals > 10 ? "%.6e" : "%." + decimals + "f";
        return Arrays.stream(values).mapToObj(v -> Double.isNaN(v) ? "NA" : String.format(format, v)).toList();
    }
    static void print(AssumptionChecks checks) {
        List<AssumptionTest> tests = checks.tests();
        List<String> statistic = column(tests.stream().mapToDouble(AssumptionTest::statistic));
        List<String> df = column(tests.stream().mapToDouble(AssumptionTest::df));
        List<String> pValue = column(tests.stream().mapToDouble(AssumptionTest::pValue));
        System.out.printf("%16s %13s %3s %12s %4s%n", "test", "statistic", "df", "p_value", "n");
        for (int i = 0; i < tests.size(); i++) {
            System.out.printf("%16s %13s %3s %12s %4d%n", tests.get(i).test(), statistic.get(i), df.get(i), pValue.get(i), tests.get(i).n());
        }
    }
}
```

<!-- R: 921 -->
```java
AssumptionChecks normality = bartMachineCv.checkAssumptionErrorNormality();
Tests.print(normality);
normality.figure().savePng(figures.resolve("residuals_qq.png"), 600, 450);
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- helper -->
```csharp
// declarations
/// <summary>The tests of a check, their numbers printed as R prints them.</summary>
static class Tests
{
    /// <summary>The same decimals for all, as many as one of them needs for 7 significant digits, or powers of ten if that takes more than 10
    /// decimals</summary>
    static string[] Column(IEnumerable<double> values)
    {
        int decimals = values.Where(v => v != 0 && !double.IsNaN(v)).Select(v =>
        {
            string text = v.ToString("F" + Math.Max(0, 6 - (int)Math.Floor(Math.Log10(Math.Abs(v)))), CultureInfo.InvariantCulture);
            return text.Contains('.') ? text.TrimEnd('0').Length - text.IndexOf('.') - 1 : 0;
        }).DefaultIfEmpty(0).Max();
        string format = decimals > 10 ? "0.000000e+00" : "F" + decimals;
        return values.Select(v => double.IsNaN(v) ? "NA" : v.ToString(format, CultureInfo.InvariantCulture)).ToArray();
    }
    public static void Print(AssumptionChecks checks)
    {
        string[] statistic = Column(checks.Tests.Select(t => t.Statistic)), df = Column(checks.Tests.Select(t => t.Df));
        string[] pValue = Column(checks.Tests.Select(t => t.PValue));
        Console.WriteLine($"{"test",16} {"statistic",13} {"df",3} {"p_value",12} {"n",4}");
        for (int i = 0; i < checks.Tests.Count; i++)
        {
            Console.WriteLine($"{checks.Tests[i].Test,16} {statistic[i],13} {df[i],3} {pValue[i],12} {checks.Tests[i].N,4}");
        }
    }
}
```

<!-- R: 921 -->
```csharp
AssumptionChecks normality = bartMachineCv.CheckAssumptionErrorNormality();
Tests.Print(normality);
normality.Figure!.SavePng(Path.Combine(figures, "residuals_qq.png"), 600, 450);
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- helper -->
```php
/** The tests of a check, their numbers printed as R prints them. */
final class Tests
{
    /** The same decimals for all, as many as one of them needs for 7 significant digits, or powers of ten if that takes more than 10 decimals */
    private static function column(array $values): array
    {
        $decimals = 0;
        foreach ($values as $v) {
            $digits = $v == 0 || is_nan($v) ? 0 : max(0, 6 - (int) floor(log10(abs($v))));
            $decimals = max($decimals, $digits === 0 ? 0 : strlen(rtrim(explode('.', sprintf("%.{$digits}f", $v))[1], '0')));
        }
        return array_map(static fn (float $v): string => is_nan($v) ? 'NA' : sprintf($decimals > 10 ? '%.6e' : "%.{$decimals}f", $v), $values);
    }

    public static function print(AssumptionChecks $checks): void
    {
        $statistic = self::column(array_column($checks->tests, 'statistic'));
        $df = self::column(array_column($checks->tests, 'df'));
        $pValue = self::column(array_column($checks->tests, 'pValue'));
        printf("%16s %13s %3s %12s %4s\n", 'test', 'statistic', 'df', 'p_value', 'n');
        foreach ($checks->tests as $i => $test) {
            printf("%16s %13s %3s %12s %4d\n", $test->test, $statistic[$i], $df[$i], $pValue[$i], $test->n);
        }
    }
}
```

<!-- R: 921 -->
```php
$normality = $bartMachineCv->checkAssumptionErrorNormality();
Tests::print($normality);
$normality->figure->savePng("$figures/residuals_qq.png", 600, 450);
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
<!-- helper -->
```erlang
Save = fun(Name, {ok, Figure}, Width, Height) ->
    {ok, Png} = bartmachine:figure_png(Figure, #{width => Width, height => Height}),
    ok = file:write_file(filename:join("guides/vignette", Name), Png)
end,
%% as R prints a column of a data frame: with the same decimals for all, as many as one of them needs for 7 significant digits, or all as powers
%% of ten if that takes more than 10 decimals
TestColumn = fun(Values) ->
    Decimals = fun(V) when V == undefined; V == 0 -> 0;
                  (V) -> case max(0, 6 - floor(math:log10(abs(V)))) of
                             0 -> 0;
                             D -> [_, After] = string:split(Fixed(V, D), "."), length(string:trim(After, trailing, "0"))
                         end
               end,
    Most = lists:max([Decimals(V) || V <- Values]),
    [if V =:= undefined -> "NA"; Most > 10 -> float_to_list(float(V), [{scientific, 6}]); true -> Fixed(V, Most) end || V <- Values]
end,
%% the tests of a check, their numbers as R prints them
PrintTests = fun({ok, #{tests := Tests}}) ->
    [Statistics, Dfs, PValues] = [TestColumn([maps:get(Key, Test, undefined) || Test <- Tests]) || Key <- [statistic, df, p_value]],
    io:format("~16s ~13s ~3s ~12s ~4s~n", ["test", "statistic", "df", "p_value", "n"]),
    [io:format("~16s ~13s ~3s ~12s ~4b~n", [atom_to_list(Test), S, D, P, N])
     || {#{test := Test, n := N}, {S, D, P}} <- lists:zip(Tests, lists:zip3(Statistics, Dfs, PValues))],
    ok
end.
```

```erlang
{ok, #{figure := QQPlot}} = Normality = bartmachine:check_assumption_error_normality(CVModel),
PrintTests(Normality),
Save("residuals_qq.png", {ok, QQPlot}, 800, 600).
```
<!-- output -->
<!-- R: 921 -->
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
// the numbers of the tests of a check, row by row, without the degrees of freedom of the tests that have none
const tableRows = (checked) => checked.table.flatMap((t) => [t.statistic, t.df ?? NaN, t.p_value, t.n].filter((v) => !Number.isNaN(v)));
const signif7 = (v) => Number(v.toPrecision(7));
const showTests = (checked) => console.table(checked.table.map((t) => ({ ...t, statistic: signif7(t.statistic), p_value: signif7(t.p_value) })));
```

```js
const normality = bartMachineCv.checkAssumptionErrorNormality();
check(921, { table: tableRows(normality) });
showTests(normality);
await normality.figure.save("images/residuals_qq.png", { width: 800, height: 600 });
```
<!-- end only -->
<!-- only swift -->
<!-- helper -->
```swift
/// The tests of a check, their numbers printed as R prints them.
func printTests(_ checks: AssumptionChecks) {
    /// The same decimals for all, as many as one of them needs for 7 significant digits, or powers of ten if that takes more than 10 decimals
    func column(_ values: [Double]) -> [String] {
        var decimals = 0
        for v in values where v != 0 && !v.isNaN {
            let digits = max(0, 6 - Int(log10(abs(v)).rounded(.down)))
            let zeros = String(format: "%.\(digits)f", v).reversed().prefix { $0 == "0" }.count
            decimals = max(decimals, digits - min(digits, zeros))
        }
        return values.map { $0.isNaN ? "NA" : String(format: decimals > 10 ? "%.6e" : "%.\(decimals)f", $0) }
    }
    let widths = [16, 13, 3, 12, 4]
    let columns: [[String]] = [
        ["test"] + checks.tests.map { $0.test }, ["statistic"] + column(checks.tests.map { $0.statistic }),
        ["df"] + column(checks.tests.map { $0.df ?? .nan }), ["p_value"] + column(checks.tests.map { $0.pValue }),
        ["n"] + checks.tests.map { String($0.n) },
    ]
    for i in 0...checks.tests.count {
        let cells = zip(columns, widths).map { column, width in String(repeating: " ", count: max(0, width - column[i].count)) + column[i] }
        print(cells.joined(separator: " "))
    }
}
```

<!-- R: 921 -->
```swift
let normality = try bartMachineCv.checkAssumptionErrorNormality()
printTests(normality)
try Report.save(normality.figure!, "residuals_qq.png", 600, 450)
```
<!-- output -->
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
def table_rows(checked):
    # the numbers of the tests of a check, row by row, without the degrees of freedom of the tests that have none
    columns = [checked.table[name] for name in ("statistic", "df", "p_value", "n") if name in checked.table]
    return [v for row in zip(*columns) for v in row if v == v]
```

```python
normality = bart_machine_cv.check_assumption_error_normality()
check(921, table=table_rows(normality))
print(normality)
```
<!-- R: 921 -->
<!-- end only -->
<!-- only matlab -->
```matlab
normality = checkAssumptionErrorNormality(bart_machine_cv);
t = normality.Table;
disp(t);
tableRows = @(byColumn) byColumn(~isnan(byColumn))';   % row by row, without the degrees of freedom of the tests that have none
check(921, 'table', tableRows([t.statistic, t.p_value, t.n]'));
```
<!-- R: 921 -->
<!-- end only -->
<!-- only stata -->
```stata
check_assumption error_normality, name(normality)
```
<!-- R: 921 -->
<!-- end only -->

<!-- only go rust erlang -->
![Normal QQ-plot of the residuals](vignette/residuals_qq.png)
<!-- end only -->
<!-- only java csharp php -->
![Normal QQ-plot of the residuals](vignette-figures/residuals_qq.png)
<!-- end only -->
<!-- only swift -->
![Normal QQ-plot of the residuals](residuals_qq.png)
<!-- end only -->
<!-- only javascript -->
![Normal QQ-plot of the residuals](images/residuals_qq.png)
<!-- end only -->
<!-- only ruby -->
![Normal QQ-plot of the residuals](images/vignette_residuals_qq.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->

<!-- end only -->
The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

<!-- only swift -->
#### Constant variance
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Constant variance
<!-- end only -->

{{check_homoskedasticity}} {{go rust java csharp php erlang ruby javascript swift python matlab: takes the training data, which a model does not keep, and
tests}} {{stata: tests}} in three ways whether the noise has the same variance everywhere. {{go rust java csharp php erlang ruby javascript swift: Its figure shows}} {{python matlab stata: It draws}} the residuals against the
fitted values:

<!-- only go -->
```go
constant := bartmachine.DefaultHomoskedasticityOptions()
constant.Seed = bartmachine.Seed(1)
variance := Must(bartMachineCV.Model.CheckAssumptionHomoskedasticity(ctx, x, constant))
PrintTests(variance)
SavePNG("residuals.png", variance.Figure, nil, 800, 600)
```
<!-- output -->
<!-- R: 981 -->
<!-- end only -->
<!-- only rust -->
```rust
let variance = bart_machine_cv.model.check_assumption_homoskedasticity(&x, &bartmachine::HomoskedasticityOptions::new().seed(1))?;
println!("{}", tests_table(&variance));
std::fs::write("residuals.png", variance.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
```
<!-- output -->
<!-- R: 981 -->
<!-- end only -->
<!-- only java -->
<!-- R: 981 -->
```java
AssumptionChecks variance = bartMachineCv.checkAssumptionHomoskedasticity(x, HomoskedasticityOptions.defaults().withSeed(1), run);
Tests.print(variance);
variance.figure().savePng(figures.resolve("residuals_vs_fitted.png"), 600, 450);
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- R: 981 -->
```csharp
AssumptionChecks variance = bartMachineCv.CheckAssumptionHomoskedasticity(x, new HomoskedasticityOptions { Seed = 1 }, threads);
Tests.Print(variance);
variance.Figure!.SavePng(Path.Combine(figures, "residuals_vs_fitted.png"), 600, 450);
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- R: 981 -->
```php
$variance = $bartMachineCv->checkAssumptionHomoskedasticity($x, seed: 1, numThreads: $threads);
Tests::print($variance);
$variance->figure->savePng("$figures/residuals_vs_fitted.png", 600, 450);
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{figure := ResidualPlot}} = Variance = bartmachine:check_assumption_homoskedasticity(CVModel, X, #{seed => 1}),
PrintTests(Variance),
Save("residuals.png", {ok, ResidualPlot}, 800, 600).
```
<!-- output -->
<!-- R: 981 -->
<!-- end only -->
<!-- only ruby -->
```ruby
variance = bart_machine_cv.check_assumption_homoskedasticity(x, seed: 1, num_threads: THREADS)
check(981, table: table_rows(variance))
puts variance
picture(variance.figure, "residuals_vs_fitted", width: 800, height: 600)
```
<!-- end only -->
<!-- only javascript -->
```js
const variance = await bartMachineCv.checkAssumptionHomoskedasticity(X, { seed: 1 });
check(981, { table: tableRows(variance) });
showTests(variance);
await variance.figure.save("images/residuals_vs_fitted.png", { width: 800, height: 600 });
```
<!-- end only -->
<!-- only swift -->
<!-- R: 981 -->
```swift
let variance = try bartMachineCv.checkAssumptionHomoskedasticity(training: x, seed: 1, run: run)
printTests(variance)
try Report.save(variance.figure!, "residuals_vs_fitted.png", 600, 450)
```
<!-- output -->
<!-- end only -->
<!-- only python -->
```python
variance = bart_machine_cv.check_assumption_homoskedasticity(X, seed=1)
check(981, table=table_rows(variance))
print(variance)
```
<!-- R: 981 -->
<!-- end only -->
<!-- only matlab -->
```matlab
variance = checkAssumptionHomoskedasticity(bart_machine_cv, X, 'Seed', 1);
t = variance.Table;
disp(t);
check(981, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 981 -->
<!-- end only -->
<!-- only stata -->
```stata
check_assumption homoskedasticity, seed(1) name(variance) threads(`threads') nolog
```
<!-- R: 981 -->
<!-- end only -->

<!-- only go rust erlang -->
![Residuals against the fitted values](vignette/residuals.png)
<!-- end only -->
<!-- only java csharp php -->
![Residuals against the fitted values](vignette-figures/residuals_vs_fitted.png)
<!-- end only -->
<!-- only swift -->
![Residuals against the fitted values](residuals_vs_fitted.png)
<!-- end only -->
<!-- only javascript -->
![Residuals against the fitted values](images/residuals_vs_fitted.png)
<!-- end only -->
<!-- only ruby -->
![Residuals against the fitted values](images/vignette_residuals_vs_fitted.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->

<!-- end only -->
`df` is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the residuals should not
change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant variance. The three tests
each look for a different kind:

- `breusch_pagan`, Koenker's (1981) studentized form of the Breusch-Pagan test: $nR^2$ of the least-squares regression of the squared residuals on the
  predictors, which has a $\chi^2$ distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance that changes
  linearly with the predictors, and is robust to non-normal noise.
- `white`, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
  that follows the mean, as a fan does.
- `bart`, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-$R^2$, with the same model fitted to
  permuted squared residuals, as the test of all covariates does (see *Does a variable matter?*). It sees variance that depends on the predictors in
  any way, also on a predictor that is not in the mean, at the cost of {{num_permutations}} short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, {{out_of_fold}}, seem the better choice, as those in the sample
are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite: under constant
variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of the folds predict worse
at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not. The same study, run in R
on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find variance that changes
linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

<!-- only go rust java csharp php erlang ruby javascript swift python -->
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

<!-- end only -->
<!-- only matlab stata -->
The shares of rejections at the 5% level, by Breusch-Pagan / White / BART:

- constant variance, which should give about 5%, with in-sample residuals: 5.5 / 5.0 / 4.0% with $n = 200$, and 3.0 / 4.0 / 2.5% with $n = 500$;
- the same with out-of-fold residuals: 9.5 / 8.0 / 12.5% with $n = 200$, and 5.0 / 6.0 / 5.5% with $n = 500$;
- a fan, $\sigma = 0.05 + 2.5x_1^2$: 100 / 99 / 90% with $n = 200$, and 100 / 100 / 100% with $n = 500$;
- linear in $x_1$, $\sigma = 0.5 + x_1$: 97 / 87 / 47% with $n = 200$, and 100 / 100 / 61% with $n = 500$;
- U-shaped in $x_1$, $\sigma = 0.2 + 2|x_1 - 0.5|$: 10 / 74 / 59% with $n = 200$, and 8 / 98 / 89% with $n = 500$;
- U-shaped in $x_3$, which is not in the mean, $\sigma = 0.2 + 2|x_3 - 0.5|$: 10 / 4 / 69% with $n = 200$, and 7 / 4 / 89% with $n = 500$.

<!-- end only -->
{{go rust java csharp php erlang ruby javascript swift python: These are the shares of rejections at the 5% level.}} The mean of these data is
$5x_1 + 3x_2$ with $x_1, x_2, x_3$ uniform, the models have the default settings and one chain, and the BART test has 39
permutations. There were 200 data sets for each $n$ under constant variance, and 100 for each design and $n$ otherwise; the other designs have in-sample residuals.

Choosing {{heteroskedastic}} because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when $n$ is small. Since the heteroskedastic model contains the model with one $\sigma^2$, fitting it whenever prediction intervals
matter is a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

<!-- only swift -->
#### Independence of the rows
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Independence of the rows
<!-- end only -->

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. {{check_independence}} takes three kinds, each {{go rust java csharp php erlang ruby javascript swift python matlab: with a value per training row:}} {{stata: a variable of the data:}}

- {{structure_order}}, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and
  the Durbin-Watson statistic (Durbin and Watson 1950);
- {{structure_groups}}, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The
  statistic is the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups{{go rust csharp swift: . The groups are given as text and sorted as text, so pad numbers with zeros ("01", "02", ..., "10"): R sorts numeric labels as numbers, and in another order the test with a BART model can give other numbers}};
- {{structure_coordinates}}, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to 100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The {{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} draws nothing here: {{check_independence}} gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

<!-- only go -->
```go
byBodyStyle := bartmachine.DefaultIndependenceOptions()
byBodyStyle.Groups, byBodyStyle.Seed = automobile.Rows(complete).Column("body_style").Labels, bartmachine.Seed(1)
PrintTests(Must(bartMachineCV.Model.CheckAssumptionIndependence(ctx, byBodyStyle)))
```
<!-- output -->
<!-- R: 1119 -->
<!-- end only -->
<!-- only rust -->
```rust
let by_body_style = bartmachine::IndependenceOptions::new().groups(automobile.rows(&complete).labels("body_style")).seed(1);
println!("{}", tests_table(&bart_machine_cv.model.check_assumption_independence(&by_body_style)?));
```
<!-- output -->
<!-- R: 1119 -->
<!-- end only -->
<!-- only java -->
<!-- R: 1119 -->
```java
IndependenceOptions byBodyStyle = IndependenceOptions.defaults().withGroups(Arrays.asList(automobile.texts("body_style"))).withSeed(1);
Tests.print(bartMachineCv.checkAssumptionIndependence(byBodyStyle, run));
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- R: 1119 -->
```csharp
var byBodyStyle = new IndependenceOptions { Groups = automobile.Texts("body_style")!, Seed = 1 };
Tests.Print(bartMachineCv.CheckAssumptionIndependence(byBodyStyle, threads));
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- R: 1119 -->
```php
Tests::print($bartMachineCv->checkAssumptionIndependence(groups: $automobile->texts('body_style'), seed: 1, numThreads: $threads));
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
```erlang
PrintTests(bartmachine:check_assumption_independence(CVModel, #{groups => Column(<<"body_style">>, X), seed => 1})).
```
<!-- output -->
<!-- R: 1119 -->
<!-- end only -->
<!-- only ruby -->
```ruby
by_body_style = bart_machine_cv.check_assumption_independence(groups: x["body_style"], seed: 1, num_threads: THREADS)
check(1119, table: table_rows(by_body_style))
puts by_body_style
```
<!-- end only -->
<!-- only javascript -->
```js
const byBodyStyle = await bartMachineCv.checkAssumptionIndependence({ groups: X.body_style, seed: 1 });
check(1119, { table: tableRows(byBodyStyle) });
showTests(byBodyStyle);
```
<!-- end only -->
<!-- only swift -->
<!-- R: 1119 -->
```swift
printTests(try bartMachineCv.checkAssumptionIndependence(groups: automobile.texts("body_style").map { $0! }, seed: 1, run: run))
```
<!-- output -->
<!-- end only -->
<!-- only python -->
```python
by_body_style = bart_machine_cv.check_assumption_independence(groups=X["body_style"], seed=1)
check(1119, table=table_rows(by_body_style))
print(by_body_style)
```
<!-- R: 1119 -->
<!-- end only -->
<!-- only matlab -->
```matlab
byBodyStyle = checkAssumptionIndependence(bart_machine_cv, 'Groups', X.body_style, 'Seed', 1);
t = byBodyStyle.Table;
disp(t);
check(1119, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1119 -->
<!-- end only -->
<!-- only stata -->
```stata
check_assumption independence, groups(body_style) seed(1) threads(`threads') nolog
```
<!-- R: 1119 -->
<!-- end only -->

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

<!-- only go -->
```go
schools := ReadCSV(filepath.Join(data, "independence_groups.csv"))
xStudents, scores := schools.Without("school", "score").Table(), schools.Column("score").Numbers
students := Must(bartmachine.BartMachine(ctx, xStudents, bartmachine.Values(scores), options(7, 1)))
bySchool := bartmachine.DefaultIndependenceOptions()
bySchool.Groups, bySchool.Seed = schools.Column("school").Labels, bartmachine.Seed(7)
PrintTests(Must(students.CheckAssumptionIndependence(ctx, bySchool)))
```
<!-- output -->
<!-- R: 1133 -->
<!-- end only -->
<!-- only rust -->
```rust
let schools = read_csv(&data.join("independence_groups.csv"));
let student_options = options.clone().num_chains(1).seed(7);
let students = student_options.bart_machine(&schools.without(&["school", "score"]).table()?, &schools.numbers("score"))?;
let by_school = bartmachine::IndependenceOptions::new().groups(schools.labels("school")).seed(7);
println!("{}", tests_table(&students.check_assumption_independence(&by_school)?));
```
<!-- output -->
<!-- R: 1133 -->
<!-- end only -->
<!-- only java -->
<!-- R: 1133 -->
```java
Frame schools = Frame.read(data.resolve("independence_groups.csv"));
BartOptions studentOptions = BartOptions.builder().numChains(1).seed(7).build();
BartModel students = Bart.bartMachine(schools.without("school", "score").table(), Response.numeric(schools.numbers("score")), studentOptions, run);
IndependenceOptions bySchool = IndependenceOptions.defaults().withGroups(Arrays.asList(schools.texts("school"))).withSeed(7);
Tests.print(students.checkAssumptionIndependence(bySchool, run));
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- R: 1133 -->
```csharp
Frame schools = Frame.Read(Path.Combine(data, "independence_groups.csv"));
var studentOptions = new BartOptions { NumChains = 1, Seed = 7 };
BartModel students = Bart.BartMachine(schools.Without("school", "score").Table(), schools.Numbers("score"), studentOptions, threads);
Tests.Print(students.CheckAssumptionIndependence(new IndependenceOptions { Groups = schools.Texts("school")!, Seed = 7 }, threads));
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- R: 1133 -->
```php
$schools = Frame::read("$data/independence_groups.csv");
$studentOptions = new Options(numChains: 1, seed: 7);
$students = Bart::bartMachine($schools->without('school', 'score')->table(), $schools->numbers('score'), $studentOptions, $threads);
Tests::print($students->checkAssumptionIndependence(groups: $schools->texts('school'), seed: 7, numThreads: $threads));
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
```erlang
Schools = ReadCSV(filename:join(Data, "independence_groups.csv")),
XStudents = Without([<<"school">>, <<"score">>], Schools),
{ok, Students} = bartmachine:bart_machine(XStudents, Column(<<"score">>, Schools), Options(7, 1, #{})),
PrintTests(bartmachine:check_assumption_independence(Students, #{groups => Column(<<"school">>, Schools), seed => 7})).
```
<!-- output -->
<!-- R: 1133 -->
<!-- end only -->
<!-- only ruby -->
```ruby
schools = read("independence_groups.csv")
student_options = { seed: 7, num_chains: 1, num_threads: THREADS }
students = BartMachine.bart_machine(without(schools, "school", "score"), schools["score"], **student_options)
by_school = students.check_assumption_independence(groups: schools["school"], seed: 7, num_threads: THREADS)
check(1133, table: table_rows(by_school))
puts by_school
```
<!-- end only -->
<!-- only javascript -->
```js
const schools = readCsv(`${DATA}/independence_groups.csv`);
const students = await bm.bartMachine(without(schools, "school", "score"), schools.score, { seed: 7, numChains: 1 });
const bySchool = await students.checkAssumptionIndependence({ groups: schools.school, seed: 7 });
check(1133, { table: tableRows(bySchool) });
showTests(bySchool);
```
<!-- end only -->
<!-- only swift -->
<!-- R: 1133 -->
```swift
let schools = try Frame.read(data.appendingPathComponent("independence_groups.csv"))
var studentOptions = options
(studentOptions.numChains, studentOptions.seed) = (1, 7)
let xStudents = try schools.without("school", "score").table()
let students = try Bart.bartMachine(xStudents, .numeric(schools.numbers("score")), options: studentOptions, run: run)
printTests(try students.checkAssumptionIndependence(groups: schools.texts("school").map { $0! }, seed: 7, run: run))
```
<!-- output -->
<!-- end only -->
<!-- only python -->
```python
schools = read("independence_groups.csv")
students = bm.bart_machine(schools[["hours", "prior"]], schools["score"], seed=7, num_chains=1)
by_school = students.check_assumption_independence(groups=schools["school"], seed=7)
check(1133, table=table_rows(by_school))
print(by_school)
```
<!-- R: 1133 -->
<!-- end only -->
<!-- only matlab -->
```matlab
schools = readCsv(fullfile(DATA, 'independence_groups.csv'));
X_students = rmfield(schools, {'school', 'score'});
students = bartmachine.bartMachine(X_students, schools.score, 'Seed', 7, 'NumChains', 1);
bySchool = checkAssumptionIndependence(students, 'Groups', schools.school, 'Seed', 7);
t = bySchool.Table;
disp(t);
check(1133, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1133 -->
<!-- end only -->
<!-- only stata -->
```stata
preserve
import delimited using "`data'/independence_groups.csv", clear
bart_machine score hours prior, seed(7) num_chains(1) threads(`threads') name(students) nolog
check_assumption independence, groups(school) seed(7) threads(`threads') nolog
```
<!-- R: 1133 -->
<!-- end only -->

Both tests reject, each with the smallest $p$ value its permutations allow. The remedy is a random intercept for each school ({{random_intercepts}}),
which needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

<!-- only go -->
```go
var heldIn, heldOut []int
for i := range schools.NumRows() {
	if i%5 == 4 {
		heldOut = append(heldOut, i)
	} else {
		heldIn = append(heldIn, i)
	}
}
training, newStudents := schools.Rows(heldIn), schools.Rows(heldOut)
trainingScores, newScores := bartmachine.Values(training.Column("score").Numbers), newStudents.Column("score").Numbers
plainS := Must(bartmachine.BartMachine(ctx, training.Without("school", "score").Table(), trainingScores, options(7, 1)))
perSchool := bartmachine.DefaultExtendedOptions()
perSchool.RandomIntercepts = "school"
interceptS := Must(bartmachine.BartMachineExtended(ctx, training.Without("score").Table(), trainingScores, options(7, 1), perSchool))
plainMean := Must(plainS.Predict(ctx, newStudents.Without("school", "score").Table()))
interceptMean := Must(interceptS.Predict(ctx, newStudents.Without("score").Table(), 0.95, false)).Values("mean")
fmt.Printf("out-of-sample RMSE: plain %.3f, random intercepts %.3f\n", Must(bartmachine.ErrorsOfRegression(newScores, plainMean)).RMSE,
	Must(bartmachine.ErrorsOfRegression(newScores, interceptMean)).RMSE)
```
<!-- output -->
<!-- R: 1155 -->
<!-- end only -->
<!-- only rust -->
```rust
let (held_out, held_in): (Vec<usize>, Vec<usize>) = (0..schools.num_rows()).partition(|i| i % 5 == 4);
let (training, new_students) = (schools.rows(&held_in), schools.rows(&held_out));
let (training_scores, new_scores) = (training.numbers("score"), new_students.numbers("score"));
let plain_s = student_options.bart_machine(&training.without(&["school", "score"]).table()?, &training_scores)?;
let per_school = bartmachine::ExtendedOptions::new().random_intercepts("school");
let intercept_s = student_options.bart_machine_extended(&training.without(&["score"]).table()?, &training_scores, &per_school)?;
let plain_mean = plain_s.predict(&new_students.without(&["school", "score"]).table()?)?;
let intercept_prediction = intercept_s.predict(&new_students.without(&["score"]).table()?, 0.95, false)?;
println!(
    "out-of-sample RMSE: plain {:.3}, random intercepts {:.3}",
    bartmachine::regression_errors(&new_scores, &plain_mean)?.rmse,
    bartmachine::regression_errors(&new_scores, &intercept_prediction["mean"].values)?.rmse
);
```
<!-- output -->
<!-- R: 1155 -->
<!-- end only -->
<!-- only java -->
<!-- R: 1155 -->
```java
Frame training = schools.rows(IntStream.range(0, schools.rows()).filter(i -> i % 5 != 4).toArray());
Frame newStudents = schools.rows(IntStream.range(0, schools.rows()).filter(i -> i % 5 == 4).toArray());
Response trainingScores = Response.numeric(training.numbers("score"));
double[] newScores = newStudents.numbers("score");
BartModel plainS = Bart.bartMachine(training.without("school", "score").table(), trainingScores, studentOptions, run);
ExtendedOptions perSchool = ExtendedOptions.builder().randomIntercepts("school").build();
ExtendedModel interceptS = Bart.bartMachineExtended(training.without("score").table(), trainingScores, studentOptions, perSchool, run);
double[] plainMean = plainS.predict(newStudents.without("school", "score").table());
double[] interceptMean = interceptS.predict(newStudents.without("score").table(), 0.95, false, run).get("mean");
System.out.printf("out-of-sample RMSE: plain %.3f, random intercepts %.3f%n", Bart.regressionErrors(newScores, plainMean).rmse(),
        Bart.regressionErrors(newScores, interceptMean).rmse());
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- R: 1155 -->
```csharp
Frame training = schools.SelectRows(Enumerable.Range(0, schools.Rows).Where(i => i % 5 != 4).ToArray());
Frame newStudents = schools.SelectRows(Enumerable.Range(0, schools.Rows).Where(i => i % 5 == 4).ToArray());
double[] trainingScores = training.Numbers("score"), newScores = newStudents.Numbers("score");
BartModel plainS = Bart.BartMachine(training.Without("school", "score").Table(), trainingScores, studentOptions, threads);
var perSchool = new ExtendedOptions { RandomIntercepts = "school" };
ExtendedModel interceptS = Bart.BartMachineExtended(training.Without("score").Table(), trainingScores, studentOptions, perSchool, threads);
double[] plainMean = plainS.Predict(newStudents.Without("school", "score").Table());
double[] interceptMean = interceptS.Predict(newStudents.Without("score").Table()).Vector("mean");
Console.WriteLine($"out-of-sample RMSE: plain {Bart.RegressionErrors(newScores, plainMean).Rmse:F3}, " +
    $"random intercepts {Bart.RegressionErrors(newScores, interceptMean).Rmse:F3}");
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- R: 1155 -->
```php
$training = $schools->selectRows(array_values(array_filter(range(0, 299), static fn (int $i): bool => $i % 5 !== 4)));
$newStudents = $schools->selectRows(range(4, 299, 5));
[$trainingScores, $newScores] = [$training->numbers('score'), $newStudents->numbers('score')];
$plainS = Bart::bartMachine($training->without('school', 'score')->table(), $trainingScores, $studentOptions, $threads);
$perSchool = new ExtendedOptions(randomIntercepts: 'school');
$interceptS = Bart::bartMachineExtended($training->without('score')->table(), $trainingScores, $studentOptions, $perSchool, $threads);
$plainMean = $plainS->predict($newStudents->without('school', 'score')->table());
$interceptMean = $interceptS->predict($newStudents->without('score')->table())['mean'];
printf("out-of-sample RMSE: plain %.3f, random intercepts %.3f\n", Bart::regressionErrors($newScores, $plainMean)->rmse,
    Bart::regressionErrors($newScores, $interceptMean)->rmse);
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
```erlang
{HeldOut, HeldIn} = lists:partition(fun(I) -> I rem 5 =:= 0 end, lists:seq(1, 300)),
{Training, NewStudents} = {Rows(HeldIn, Schools), Rows(HeldOut, Schools)},
{TrainingScores, NewScores} = {Column(<<"score">>, Training), Column(<<"score">>, NewStudents)},
{ok, PlainS} = bartmachine:bart_machine(Without([<<"school">>, <<"score">>], Training), TrainingScores, Options(7, 1, #{})),
{ok, InterceptS} = bartmachine:bart_machine_extended(Without([<<"score">>], Training), TrainingScores,
                                                     Options(7, 1, #{random_intercepts => <<"school">>})),
{ok, PlainMean} = bartmachine:predict(PlainS, Without([<<"school">>, <<"score">>], NewStudents)),
{ok, #{mean := InterceptMean}} = bartmachine:predict(InterceptS, Without([<<"score">>], NewStudents), #{}),
{ok, #{rmse := PlainError}} = bartmachine:regression_errors(NewScores, PlainMean),
{ok, #{rmse := InterceptError}} = bartmachine:regression_errors(NewScores, InterceptMean),
io:format("out-of-sample RMSE: plain ~s, random intercepts ~s~n", [Fixed(PlainError, 3), Fixed(InterceptError, 3)]).
```
<!-- output -->
<!-- R: 1155 -->
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only javascript -->
```js
const training = rows(schools, range(0, 300).filter((i) => i % 5 !== 4)), newStudents = rows(schools, range(0, 300).filter((i) => i % 5 === 4));
const plainS = await bm.bartMachine(without(training, "school", "score"), training.score, { seed: 7, numChains: 1 });
const interceptS = await bm.bartMachineExtended(without(training, "score"), training.score, { randomIntercepts: "school", seed: 7, numChains: 1 });
const heldOutRmse = [
  rmse(await plainS.predict(without(newStudents, "school", "score")), newStudents.score),
  rmse((await interceptS.predict(without(newStudents, "score"))).mean, newStudents.score),
];
check(1155, { rmse: heldOutRmse });
console.log(`out-of-sample RMSE: plain ${heldOutRmse[0].toFixed(3)}, random intercepts ${heldOutRmse[1].toFixed(3)}`);
```
<!-- end only -->
<!-- only swift -->
<!-- R: 1155 -->
```swift
let training = schools.rows((0..<schools.rowCount).filter { $0 % 5 != 4 }), newStudents = schools.rows((0..<schools.rowCount).filter { $0 % 5 == 4 })
let trainingScores = training.numbers("score"), newScores = newStudents.numbers("score")
let plainS = try Bart.bartMachine(try training.without("school", "score").table(), .numeric(trainingScores), options: studentOptions, run: run)
var perSchool = ExtendedOptions()
perSchool.randomIntercepts = "school"
let interceptS = try Bart.bartMachineExtended(try training.without("score").table(), .numeric(trainingScores), options: studentOptions,
                                              extendedOptions: perSchool, run: run)
let plainMean = try plainS.predict(try newStudents.without("school", "score").table())
let interceptMean = try interceptS.predict(try newStudents.without("score").table()).vector("mean")
print("out-of-sample RMSE: plain \(Report.round(try Bart.regressionErrors(newScores, plainMean).rmse, 3)), "
      + "random intercepts \(Report.round(try Bart.regressionErrors(newScores, interceptMean).rmse, 3))")
```
<!-- output -->
<!-- end only -->
<!-- only python -->
```python
held_in = np.arange(300) % 5 != 4
training, new_students = schools[held_in], schools[~held_in]
plain_s = bm.bart_machine(training[["hours", "prior"]], training["score"], seed=7, num_chains=1)
intercept_s = bm.bart_machine(training[["hours", "prior", "school"]], training["score"], random_intercepts="school", seed=7, num_chains=1)
means = [plain_s.predict(new_students[["hours", "prior"]]), intercept_s.predict(new_students[["hours", "prior", "school"]])["mean"]]
held_out_rmse = [bm.regression_errors(new_students["score"], m)["rmse"] for m in means]
check(1155, rmse=held_out_rmse)
print("out-of-sample RMSE: plain {:.3f}, random intercepts {:.3f}".format(*held_out_rmse))
```
<!-- R: 1155 -->
<!-- end only -->
<!-- only matlab -->
```matlab
heldIn = mod((1:300)', 5) ~= 0;
training = rowsOf(schools, heldIn);
newStudents = rowsOf(schools, ~heldIn);
plainS = bartmachine.bartMachine(rowsOf(X_students, heldIn), training.score, 'Seed', 7, 'NumChains', 1);
interceptS = bartmachine.bartMachineExtended(rmfield(training, 'score'), training.score, 'RandomIntercepts', 'school', 'Seed', 7, 'NumChains', 1);
plainErrors = errorsOf(newStudents.score, predict(plainS, rowsOf(X_students, ~heldIn)));
interceptPrediction = predict(interceptS, rmfield(newStudents, 'score'));
interceptErrors = errorsOf(newStudents.score, interceptPrediction.mean);
fprintf('out-of-sample RMSE: plain %.3f, random intercepts %.3f\n', plainErrors.rmse, interceptErrors.rmse);
check(1155, 'rmse', [plainErrors.rmse, interceptErrors.rmse]);
```
<!-- R: 1155 -->
<!-- end only -->
<!-- only stata -->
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
<!-- end only -->

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

<!-- only go -->
```go
readings := ReadCSV(filepath.Join(data, "independence_order.csv"))
ozone := bartmachine.Values(readings.Column("ozone").Numbers)
dayModel := Must(bartmachine.BartMachine(ctx, readings.Without("ozone").Table(), ozone, options(8, 1)))
byDay := bartmachine.DefaultIndependenceOptions()
byDay.Seed = bartmachine.Seed(8)
for day := range readings.NumRows() {
	byDay.Order = append(byDay.Order, float64(day+1))
}
PrintTests(Must(dayModel.CheckAssumptionIndependence(ctx, byDay)))
```
<!-- output -->
<!-- R: 1176 -->
<!-- end only -->
<!-- only rust -->
```rust
let readings = read_csv(&data.join("independence_order.csv"));
let seed_eight = options.clone().num_chains(1).seed(8);
let day_model = seed_eight.bart_machine(&readings.without(&["ozone"]).table()?, &readings.numbers("ozone"))?;
let day_numbers: Vec<f64> = (1..=readings.num_rows()).map(|day| day as f64).collect();
let by_day = bartmachine::IndependenceOptions::new().order(day_numbers).seed(8);
println!("{}", tests_table(&day_model.check_assumption_independence(&by_day)?));
```
<!-- output -->
<!-- R: 1176 -->
<!-- end only -->
<!-- only java -->
<!-- R: 1176 -->
```java
Frame readings = Frame.read(data.resolve("independence_order.csv"));
BartOptions seedEight = BartOptions.builder().numChains(1).seed(8).build();
BartModel dayModel = Bart.bartMachine(readings.without("ozone").table(), Response.numeric(readings.numbers("ozone")), seedEight, run);
double[] dayNumbers = IntStream.rangeClosed(1, readings.rows()).asDoubleStream().toArray();
Tests.print(dayModel.checkAssumptionIndependence(IndependenceOptions.defaults().withOrder(dayNumbers).withSeed(8), run));
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- R: 1176 -->
```csharp
Frame readings = Frame.Read(Path.Combine(data, "independence_order.csv"));
var seedEight = new BartOptions { NumChains = 1, Seed = 8 };
BartModel dayModel = Bart.BartMachine(readings.Without("ozone").Table(), readings.Numbers("ozone"), seedEight, threads);
double[] dayNumbers = Enumerable.Range(1, readings.Rows).Select(day => (double)day).ToArray();
Tests.Print(dayModel.CheckAssumptionIndependence(new IndependenceOptions { Order = dayNumbers, Seed = 8 }, threads));
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- R: 1176 -->
```php
$readings = Frame::read("$data/independence_order.csv");
$seedEight = new Options(numChains: 1, seed: 8);
$dayModel = Bart::bartMachine($readings->without('ozone')->table(), $readings->numbers('ozone'), $seedEight, $threads);
Tests::print($dayModel->checkAssumptionIndependence(order: range(1, $readings->rows()), seed: 8, numThreads: $threads));
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
```erlang
Readings = ReadCSV(filename:join(Data, "independence_order.csv")),
{ok, DayModel} = bartmachine:bart_machine(Without([<<"ozone">>], Readings), Column(<<"ozone">>, Readings), Options(8, 1, #{})),
PrintTests(bartmachine:check_assumption_independence(DayModel, #{order => lists:seq(1, 200), seed => 8})).
```
<!-- output -->
<!-- R: 1176 -->
<!-- end only -->
<!-- only ruby -->
```ruby
readings = read("independence_order.csv")
day_model = BartMachine.bart_machine(without(readings, "ozone"), readings["ozone"], seed: 8, num_chains: 1, num_threads: THREADS)
by_day = day_model.check_assumption_independence(order: (1..200).to_a, seed: 8, num_threads: THREADS)
check(1176, table: table_rows(by_day))
puts by_day
```
<!-- end only -->
<!-- only javascript -->
```js
const readings = readCsv(`${DATA}/independence_order.csv`);
const dayModel = await bm.bartMachine(without(readings, "ozone"), readings.ozone, { seed: 8, numChains: 1 });
const byDay = await dayModel.checkAssumptionIndependence({ order: range(1, 201), seed: 8 });
check(1176, { table: tableRows(byDay) });
showTests(byDay);
```
<!-- end only -->
<!-- only swift -->
<!-- R: 1176 -->
```swift
let readings = try Frame.read(data.appendingPathComponent("independence_order.csv"))
var seedEight = options
(seedEight.numChains, seedEight.seed) = (1, 8)
let dayModel = try Bart.bartMachine(try readings.without("ozone").table(), .numeric(readings.numbers("ozone")), options: seedEight, run: run)
printTests(try dayModel.checkAssumptionIndependence(order: (1...readings.rowCount).map { Double($0) }, seed: 8, run: run))
```
<!-- output -->
<!-- end only -->
<!-- only python -->
```python
readings = read("independence_order.csv")
day_model = bm.bart_machine(readings[["temperature", "wind"]], readings["ozone"], seed=8, num_chains=1)
by_day = day_model.check_assumption_independence(order=np.arange(1, 201), seed=8)
check(1176, table=table_rows(by_day))
print(by_day)
```
<!-- R: 1176 -->
<!-- end only -->
<!-- only matlab -->
```matlab
[X_days, ozone] = withoutField(readCsv(fullfile(DATA, 'independence_order.csv')), 'ozone');
dayModel = bartmachine.bartMachine(X_days, ozone, 'Seed', 8, 'NumChains', 1);
byDay = checkAssumptionIndependence(dayModel, 'Order', 1:200, 'Seed', 8);
t = byDay.Table;
disp(t);
check(1176, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1176 -->
<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/independence_order.csv", clear
generate day = _n
bart_machine ozone temperature wind, seed(8) num_chains(1) threads(`threads') name(days) nolog
check_assumption independence, order(day) seed(8) threads(`threads') nolog
```
<!-- R: 1176 -->
<!-- end only -->

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

<!-- only go -->
```go
landPlots := ReadCSV(filepath.Join(data, "independence_coordinates.csv"))
xLand, yields := landPlots.Without("east", "north", "yield").Table(), bartmachine.Values(landPlots.Column("yield").Numbers)
land := Must(bartmachine.BartMachine(ctx, xLand, yields, options(8, 1)))
byPlace := bartmachine.DefaultIndependenceOptions()
byPlace.Seed = bartmachine.Seed(8)
byPlace.Coordinates = &bartmachine.Matrix[float64]{Rows: landPlots.NumRows(), Cols: 2, // column by column
	Data: slices.Concat(landPlots.Column("east").Numbers, landPlots.Column("north").Numbers)}
PrintTests(Must(land.CheckAssumptionIndependence(ctx, byPlace)))
```
<!-- output -->
<!-- R: 1191 -->
<!-- end only -->
<!-- only rust -->
```rust
let land_plots = read_csv(&data.join("independence_coordinates.csv"));
let land = seed_eight.bart_machine(&land_plots.without(&["east", "north", "yield"]).table()?, &land_plots.numbers("yield"))?;
let place = bartmachine::Matrix::from_columns(land_plots.num_rows(), 2, [land_plots.numbers("east"), land_plots.numbers("north")].concat());
let by_place = bartmachine::IndependenceOptions::new().coordinates(place).seed(8);
println!("{}", tests_table(&land.check_assumption_independence(&by_place)?));
```
<!-- output -->
<!-- R: 1191 -->
<!-- end only -->
<!-- only java -->
<!-- R: 1191 -->
```java
Frame landPlots = Frame.read(data.resolve("independence_coordinates.csv"));
BartModel land = Bart.bartMachine(landPlots.without("east", "north", "yield").table(), Response.numeric(landPlots.numbers("yield")), seedEight, run);
double[] east = landPlots.numbers("east"), north = landPlots.numbers("north");
Matrix place = Matrix.of(IntStream.range(0, east.length).mapToObj(i -> new double[] {east[i], north[i]}).toArray(double[][]::new));
Tests.print(land.checkAssumptionIndependence(IndependenceOptions.defaults().withCoordinates(place).withSeed(8), run));
```
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- R: 1191 -->
```csharp
Frame landPlots = Frame.Read(Path.Combine(data, "independence_coordinates.csv"));
BartModel land = Bart.BartMachine(landPlots.Without("east", "north", "yield").Table(), landPlots.Numbers("yield"), seedEight, threads);
double[] east = landPlots.Numbers("east"), north = landPlots.Numbers("north");
var place = new double[landPlots.Rows, 2];
for (int i = 0; i < landPlots.Rows; i++)
{
    (place[i, 0], place[i, 1]) = (east[i], north[i]);
}
Tests.Print(land.CheckAssumptionIndependence(new IndependenceOptions { Coordinates = place, Seed = 8 }, threads));
```
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- R: 1191 -->
```php
$landPlots = Frame::read("$data/independence_coordinates.csv");
$land = Bart::bartMachine($landPlots->without('east', 'north', 'yield')->table(), $landPlots->numbers('yield'), $seedEight, $threads);
$place = array_map(null, $landPlots->numbers('east'), $landPlots->numbers('north'));   // [east, north] of each plot
Tests::print($land->checkAssumptionIndependence(coordinates: $place, seed: 8, numThreads: $threads));
```
<!-- output -->
<!-- end only -->
<!-- only erlang -->
```erlang
LandPlots = ReadCSV(filename:join(Data, "independence_coordinates.csv")),
{ok, Land} = bartmachine:bart_machine(Without([<<"east">>, <<"north">>, <<"yield">>], LandPlots), Column(<<"yield">>, LandPlots), Options(8, 1, #{})),
Place = [[East, North] || {East, North} <- lists:zip(Column(<<"east">>, LandPlots), Column(<<"north">>, LandPlots))],
PrintTests(bartmachine:check_assumption_independence(Land, #{coordinates => Place, seed => 8})).
```
<!-- output -->
<!-- R: 1191 -->
<!-- end only -->
<!-- only ruby -->
```ruby
land_plots = read("independence_coordinates.csv")
land = BartMachine.bart_machine(without(land_plots, "east", "north", "yield"), land_plots["yield"], seed: 8, num_chains: 1, num_threads: THREADS)
by_place = land.check_assumption_independence(coordinates: land_plots["east"].zip(land_plots["north"]), seed: 8, num_threads: THREADS)
check(1191, table: table_rows(by_place))
puts by_place
```
<!-- end only -->
<!-- only javascript -->
```js
const landPlots = readCsv(`${DATA}/independence_coordinates.csv`);
const land = await bm.bartMachine(without(landPlots, "east", "north", "yield"), landPlots.yield, { seed: 8, numChains: 1 });
const byPlace = await land.checkAssumptionIndependence({ coordinates: landPlots.east.map((east, i) => [east, landPlots.north[i]]), seed: 8 });
check(1191, { table: tableRows(byPlace) });
showTests(byPlace);
```
<!-- end only -->
<!-- only swift -->
<!-- R: 1191 -->
```swift
let landPlots = try Frame.read(data.appendingPathComponent("independence_coordinates.csv"))
let xLand = try landPlots.without("east", "north", "yield").table()
let land = try Bart.bartMachine(xLand, .numeric(landPlots.numbers("yield")), options: seedEight, run: run)
let place = Matrix(rows: zip(landPlots.numbers("east"), landPlots.numbers("north")).map { [$0, $1] })
printTests(try land.checkAssumptionIndependence(coordinates: place, seed: 8, run: run))
```
<!-- output -->
<!-- end only -->
<!-- only python -->
```python
land_plots = read("independence_coordinates.csv")
land = bm.bart_machine(land_plots[["rain", "slope"]], land_plots["yield"], seed=8, num_chains=1)
by_place = land.check_assumption_independence(coordinates=land_plots[["east", "north"]], seed=8)
check(1191, table=table_rows(by_place))
print(by_place)
```
<!-- R: 1191 -->
<!-- end only -->
<!-- only matlab -->
```matlab
landPlots = readCsv(fullfile(DATA, 'independence_coordinates.csv'));
land = bartmachine.bartMachine(rmfield(landPlots, {'east', 'north', 'yield'}), landPlots.yield, 'Seed', 8, 'NumChains', 1);
byPlace = checkAssumptionIndependence(land, 'Coordinates', [landPlots.east, landPlots.north], 'Seed', 8);
t = byPlace.Table;
disp(t);
check(1191, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1191 -->
<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/independence_coordinates.csv", clear
bart_machine yield rain slope, seed(8) num_chains(1) threads(`threads') name(land) nolog
check_assumption independence, coordinates(east north) seed(8) threads(`threads') nolog
restore
estimates restore cv
```
<!-- R: 1191 -->
<!-- end only -->

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and the
residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow a
drift or a surface; bartMachine has no model of autocorrelated noise.

<!-- only stata -->
### Is a linear model enough?

R's vignette has this test among its *Tests*, as it is not an assumption of BART; here it comes with the checks of the residuals.

<!-- end only -->
<!-- only stata -->
The package can also check an assumption of the *linear* model: that the response is a linear function of the predictors. R's `linearity_test`,
[`linearity_test`](help:linearity_test) here, fits a linear model, builds a model of its residuals and compares its fit with that of
models of null draws of the residuals, as the test of all covariates (see *Does a variable matter?*) does. The null draws are not permutations but
sign flips: each residual keeps its record and its size, divided by $\sqrt{1 - h_i}$ with $h_i$ its leverage, and gets a random sign, and the
regression on the design is taken once more. If the noise is independent and symmetric about 0, a random sign does not change its distribution,
whatever its variance, so the test keeps its level when the noise has unequal variances, which permuting the residuals does not (the wild bootstrap,
Wu 1986, Mammen 1993; a sign-flip test, Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again (Davidson and
Flachaire 2008), and the second regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983).
<!-- end only -->
<!-- only stata -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore default
linearity_test, threads(`threads') nolog
estimates restore cv
```
<!-- end only -->
<!-- only stata -->
<!-- R: 2239 -->
<!-- end only -->
<!-- only stata -->

None of the 100 models of null draws predicted them as well as the model of the actual residuals ($p = 1/101$, the smallest $p$ value possible with
100 draws): a linear model misses part of the relationship.

<!-- end only -->

<!-- only swift -->
### Convergence of the sampler
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Convergence of the sampler
<!-- end only -->

BART also needs its Gibbs sampler to converge. {{go rust java csharp php erlang ruby javascript swift matlab stata: R's}}
`plot_convergence_diagnostics` draws {{python: the}} four {{go java csharp php swift stata: plots; the package has each of them:}} {{rust: plots; the
crate has each of them:}} {{erlang: plots; the application has each of them:}} {{ruby: plots, and so does
`BartMachine::Plots.plot_convergence_diagnostics`:}} {{javascript: plots; `bm.plots.plotConvergenceDiagnostics` draws them in one figure:}} {{python: plots of
R's:}} {{matlab: plots, and so does `plotConvergenceDiagnostics`:}} the draws of $\sigma^2$ by iteration {{go rust java csharp php erlang ruby
javascript swift python stata: (the}} {{matlab: (top left: the}} burn-in of the first chain, then the kept draws of each chain, with their average and
a 95% band), the share of accepted Metropolis-Hastings proposals in each iteration {{go rust java csharp php erlang ruby javascript swift python
stata: (a color per chain),}} {{matlab: (top right),}} and the average number of nodes and the average depth of the trees in each kept {{go rust java
csharp php erlang ruby javascript swift python stata: draw:}} {{matlab: draw (bottom):}}

<!-- only stata -->
```stata
plot_convergence_diagnostics
```
<!-- end only -->
<!-- only matlab -->
```matlab
plotConvergenceDiagnostics(bart_machine_cv);
```
<!-- end only -->
<!-- only python -->
```python
bart_machine_cv.plot_convergence_diagnostics();
```
<!-- end only -->
<!-- only python stata -->
<!-- R: 1260 -->
<!-- end only -->
<!-- only swift -->
```swift
let sampler = try Plots.plotConvergenceDiagnostics(bartMachineCv)
try Report.save(sampler.sigsqs!, "convergence_sigsqs.png", 600, 420)
try Report.save(sampler.mhAcceptance!, "convergence_acceptance.png", 600, 420)
try Report.save(sampler.numNodes!, "convergence_num_nodes.png", 600, 420)
try Report.save(sampler.treeDepths!, "convergence_depths.png", 600, 420)
```
<!-- end only -->
<!-- only javascript -->
```js
await bm.plots.plotConvergenceDiagnostics(bartMachineCv).save("images/convergence_diagnostics.png", { width: 1200, height: 840 });
```
<!-- end only -->
<!-- only ruby -->
```ruby
picture(BartMachine::Plots.plot_convergence_diagnostics(bart_machine_cv), "convergence_diagnostics", width: 1200, height: 840)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{sigsqs := SigsqsPlot, mh_acceptance := AcceptancePlot, num_nodes := NodesPlot, tree_depths := DepthsPlot}} =
    bartmachine:plot_convergence_diagnostics(CVModel),
Save("sigsqs.png", {ok, SigsqsPlot}, 800, 600),
Save("acceptance.png", {ok, AcceptancePlot}, 800, 600),
Save("tree_num_nodes.png", {ok, NodesPlot}, 800, 600),
Save("tree_depths.png", {ok, DepthsPlot}, 800, 600).
```
<!-- end only -->
<!-- only php -->
```php
$sampler = Plots::plotConvergenceDiagnostics($bartMachineCv);
$sampler->sigsqs->savePng("$figures/convergence_sigsqs.png", 600, 420);
$sampler->mhAcceptance->savePng("$figures/convergence_acceptance.png", 600, 420);
$sampler->numNodes->savePng("$figures/convergence_num_nodes.png", 600, 420);
$sampler->treeDepths->savePng("$figures/convergence_depths.png", 600, 420);
```
<!-- end only -->
<!-- only csharp -->
```csharp
ConvergencePlots plots = Plots.PlotConvergenceDiagnostics(bartMachineCv);
plots.Sigsqs!.SavePng(Path.Combine(figures, "convergence_sigsqs.png"), 600, 420);
plots.MhAcceptance!.SavePng(Path.Combine(figures, "convergence_acceptance.png"), 600, 420);
plots.NumNodes!.SavePng(Path.Combine(figures, "convergence_num_nodes.png"), 600, 420);
plots.TreeDepths!.SavePng(Path.Combine(figures, "convergence_depths.png"), 600, 420);
```
<!-- end only -->
<!-- only java -->
```java
ConvergencePlots plots = Plots.plotConvergenceDiagnostics(bartMachineCv);
plots.sigsqs().savePng(figures.resolve("convergence_sigsqs.png"), 600, 420);
plots.mhAcceptance().savePng(figures.resolve("convergence_acceptance.png"), 600, 420);
plots.numNodes().savePng(figures.resolve("convergence_num_nodes.png"), 600, 420);
plots.treeDepths().savePng(figures.resolve("convergence_depths.png"), 600, 420);
```
<!-- end only -->
<!-- only rust -->
```rust
let model = &bart_machine_cv.model;
let plots = model.plot_convergence_diagnostics(&[])?;
std::fs::write("sigsqs.png", plots.sigsqs.unwrap().png(800, 600, 1.0)?)?;
std::fs::write("acceptance.png", plots.mh_acceptance.unwrap().png(800, 600, 1.0)?)?;
std::fs::write("tree_num_nodes.png", plots.num_nodes.unwrap().png(800, 600, 1.0)?)?;
std::fs::write("tree_depths.png", plots.tree_depths.unwrap().png(800, 600, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
model := bartMachineCV.Model
plots := Must(model.PlotConvergenceDiagnostics())
SavePNG("sigsqs.png", plots.Sigsqs, nil, 800, 600)
SavePNG("acceptance.png", plots.MhAcceptance, nil, 800, 600)
SavePNG("tree_num_nodes.png", plots.NumNodes, nil, 800, 600)
SavePNG("tree_depths.png", plots.TreeDepths, nil, 800, 600)
```
<!-- end only -->

<!-- only ruby -->
![Convergence diagnostics](images/vignette_convergence_diagnostics.png)
<!-- end only -->
<!-- only javascript -->
![Convergence diagnostics](images/convergence_diagnostics.png)
<!-- end only -->
<!-- only java csharp php -->
![sigma^2 by iteration](vignette-figures/convergence_sigsqs.png) ![Acceptance](vignette-figures/convergence_acceptance.png) ![Number of
nodes](vignette-figures/convergence_num_nodes.png) ![Tree depth](vignette-figures/convergence_depths.png)
<!-- end only -->
<!-- only swift -->
![sigma^2 by iteration](convergence_sigsqs.png) ![Acceptance](convergence_acceptance.png) ![Number of nodes](convergence_num_nodes.png) ![Tree
depth](convergence_depths.png)
<!-- end only -->
<!-- only go rust erlang -->
![sigma^2 by iteration](vignette/sigsqs.png) ![Acceptance by iteration](vignette/acceptance.png) ![Average number of
nodes](vignette/tree_num_nodes.png) ![Average depth](vignette/tree_depths.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->

<!-- end only -->
{{python: The plots are in that order: top left, top right, then the bottom row.}} Each plot seems to show a stationary process, so the model seems to
be burned in. Numerical diagnostics that compare several chains follow.

<!-- only swift -->
#### Multiple chains
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Multiple chains
<!-- end only -->

{{num_chains_2}} sets the number of chains. Each has its own burn-in of {{num_burn_in}} iterations and draws {{go csharp matlab: `NumSamples / NumChains`}} {{rust erlang ruby python: `num_samples / num_chains`}} {{java php javascript swift: `numSamples / numChains`}} {{stata: `num_samples()`/`num_chains()`}} (rounded up) samples, which are pooled. With {{dispersed_starts}}, each chain starts from trees drawn from the tree prior
instead of from stumps, so that the chains start in different places. When the training set is large, several chains with fewer draws each are better
than one long chain: Tan et al. (2024) show that the number of iterations the BART sampler needs to reach the region of high posterior probability
grows with $n$, and that splitting a fixed budget of draws among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation {{go rust erlang ruby javascript python matlab stata: (6)}} {{java csharp php swift: (8)}} below)
with $n = 500$ and $p = 10$ predictors, five of which are {{go: noise. `Convergence`}} {{rust: noise. [`Model::convergence`]}} {{java php javascript
swift: noise. `convergence()`}} {{csharp: noise. `Convergence()`}} {{erlang: noise. `bartmachine:convergence/1`}} {{ruby: noise. `convergence`}}
{{python: noise (drawn by R with `set.seed(12)`, read from the file that R wrote). `convergence()`}} {{matlab: noise (drawn by R with `set.seed(12)`).
`convergence`}} {{stata: noise. The header of `bart_machine`}} gives the rank-normalized split $\hat{R}$ and the bulk and tail effective sample sizes
(Vehtari et al. 2021) of the draws of {{go rust java csharp php erlang ruby javascript swift python matlab: $\sigma^2$:}} {{stata: $\sigma^2$
(`e(rhat)`, `e(ess_bulk)`, `e(ess_tail)`):}}

<!-- only stata -->
```stata
import delimited using "`data'/friedman_chains.csv", clear
bart_machine y x1-x10, num_chains(4) dispersed_starts seed(1) threads(`threads') name(fr) nolog
estimates store fr
plot_convergence_diagnostics
```
<!-- end only -->
<!-- only matlab -->
```matlab
[X_fr, y_fr] = withoutField(readCsv(fullfile(DATA, 'friedman_chains.csv')), 'y');
bart_machine_fr = bartmachine.bartMachine(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Seed', 1);
c = convergence(bart_machine_fr);
fprintf('4 chains of %d post burn-in draws each\nsigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f\n', bart_machine_fr.NumSamples / 4, ...
        c.Rhat, c.EssBulk, c.EssTail);
check(1321, 'sigsq_rhat', c.Rhat); check(1321, 'sigsq_ess_bulk', c.EssBulk); check(1321, 'sigsq_ess_tail', c.EssTail);
```

<!-- end only -->
<!-- only python -->
```python
friedman = pd.read_csv(DATA / "friedman_chains.csv")
y_fr = friedman["y"].to_numpy()
X_fr = friedman.drop(columns="y")
bart_machine_fr = bm.bart_machine(X_fr, y_fr, num_chains=4, dispersed_starts=True, seed=1)
c = bart_machine_fr.convergence()
check(1321, sigsq_rhat=c.rhat, sigsq_ess_bulk=c.ess_bulk, sigsq_ess_tail=c.ess_tail)
print(f"{bart_machine_fr.num_chains} chains of {bart_machine_fr.num_samples // bart_machine_fr.num_chains} post burn-in draws each")
print(f"sigsq  R-hat {c.rhat:.3f}  ESS bulk {c.ess_bulk:.0f}  ESS tail {c.ess_tail:.0f}")
```
<!-- end only -->
<!-- only javascript -->
```js
const friedman = readCsv(`${DATA}/friedman_chains.csv`);
const yFr = friedman.y, XFr = without(friedman, "y");
const bartMachineFr = await bm.bartMachine(XFr, yFr, { numChains: 4, dispersedStarts: true, seed: 1 });
let c = bartMachineFr.convergence();
check(1321, { sigsq_rhat: c.rhat, sigsq_ess_bulk: c.essBulk, sigsq_ess_tail: c.essTail });
console.log(`${bartMachineFr.samplerRecord().numChains} chains of ${bartMachineFr.numSamples / 4} post burn-in draws each`);
console.log(`sigsq  R-hat ${c.rhat.toFixed(3)}  ESS bulk ${c.essBulk.toFixed(0)}  ESS tail ${c.essTail.toFixed(0)}`);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
Friedman = ReadCSV(filename:join(Data, "friedman_chains.csv")),
XFr = Without([<<"y">>], Friedman),
YFr = Column(<<"y">>, Friedman),
{ok, BartMachineFr} = bartmachine:bart_machine(XFr, YFr, Options(1, 4, #{dispersed_starts => true})),
{ok, #{rhat := RHatFr, ess_bulk := BulkFr, ess_tail := TailFr}} = bartmachine:convergence(BartMachineFr),
io:format("sigsq  R-hat ~s  ESS bulk ~s  ESS tail ~s~n", [Fixed(RHatFr, 3), Fixed(BulkFr, 0), Fixed(TailFr, 0)]).
```
<!-- end only -->
<!-- only rust -->
```rust
let friedman = read_csv(&data.join("friedman_chains.csv"));
let (x_fr, y_fr) = (friedman.without(&["y"]).table()?, friedman.numbers("y"));
let bart_machine_fr = options.clone().num_chains(4).dispersed_starts(true).seed(1).bart_machine(&x_fr, &y_fr)?;
let c = bart_machine_fr.convergence()?;
println!("sigsq  R-hat {:.3}  ESS bulk {:.0}  ESS tail {:.0}", c.rhat, c.ess_bulk, c.ess_tail);
```
<!-- end only -->
<!-- only go -->
```go
friedman := ReadCSV(filepath.Join(data, "friedman_chains.csv"))
xFr, yFr := friedman.Without("y").Table(), friedman.Column("y").Numbers
dispersed := func(o *bartmachine.Options) { o.DispersedStarts = true }
bartMachineFr := Must(bartmachine.BartMachine(ctx, xFr, bartmachine.Values(yFr), options(1, 4, dispersed)))
c := Must(bartMachineFr.Convergence())
fmt.Printf("sigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f\n", c.RHat, c.ESSBulk, c.ESSTail)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 1321 -->
<!-- end only -->
<!-- only swift -->
```swift
let friedman = try Frame.read(data.appendingPathComponent("friedman_chains.csv"))
let xFr = try friedman.without("y").table()
let yFr = friedman.numbers("y")
var dispersed = options
dispersed.dispersedStarts = true
let bartMachineFr = try Bart.bartMachine(xFr, .numeric(yFr), options: dispersed, run: run)
let fr = try bartMachineFr.convergence()
print("\(bartMachineFr.numChains) chains of \(bartMachineFr.numDraws / bartMachineFr.numChains) post burn-in draws each, started from trees drawn from the prior")
print("  sigsq       R-hat \(String(format: "%.3f", fr.rhat))  ESS bulk \(Int(fr.essBulk.rounded()))  ESS tail \(Int(fr.essTail.rounded()))")
```
<!-- end only -->
<!-- only php -->
```php
$friedman = Frame::read("$data/friedman_chains.csv");
$xFr = $friedman->without('y')->table();
$yFr = $friedman->numbers('y');
$bartMachineFr = Bart::bartMachine($xFr, $yFr, new Options(numChains: 4, dispersedStarts: true, seed: 1), $threads);
$fr = $bartMachineFr->convergence();
printf("%d chains of %d post burn-in draws each, started from trees drawn from the prior\n", $bartMachineFr->numChains(),
    intdiv($bartMachineFr->numDraws, $bartMachineFr->numChains()));
printf("  sigsq       R-hat %.3f  ESS bulk %d  ESS tail %d\n", $fr->rhat, round($fr->essBulk), round($fr->essTail));
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame friedman = Frame.Read(Path.Combine(data, "friedman_chains.csv"));
BartData xFr = friedman.Without("y").Table();
double[] yFr = friedman.Numbers("y");
BartModel bartMachineFr = Bart.BartMachine(xFr, yFr, new BartOptions { NumChains = 4, DispersedStarts = true, Seed = 1 }, threads);
Convergence fr = bartMachineFr.Convergence();
Console.WriteLine($"{bartMachineFr.NumChains} chains of {bartMachineFr.NumDraws / bartMachineFr.NumChains} post burn-in draws each, " +
    "started from trees drawn from the prior");
Console.WriteLine($"  sigsq       R-hat {fr.Rhat:F3}  ESS bulk {Math.Round(fr.EssBulk)}  ESS tail {Math.Round(fr.EssTail)}");
```
<!-- end only -->
<!-- only java -->
```java
Frame friedman = Frame.read(data.resolve("friedman_chains.csv"));
DataTable xFr = friedman.without("y").table();
double[] yFr = friedman.numbers("y");
BartModel bartMachineFr = Bart.bartMachine(xFr, Response.numeric(yFr), BartOptions.builder().numChains(4).dispersedStarts(true).seed(1).build(), run);
Convergence fr = bartMachineFr.convergence();
System.out.printf("%d chains of %d post burn-in draws each, started from trees drawn from the prior%n", bartMachineFr.numChains(),
        bartMachineFr.numDraws() / bartMachineFr.numChains());
System.out.printf("  sigsq       R-hat %.3f  ESS bulk %d  ESS tail %d%n", fr.rhat(), Math.round(fr.essBulk()), Math.round(fr.essTail()));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
{{convergence_diagnostics}}, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of trees in each
iteration and for the posterior draws of $f(\mathbf{x})$ at 50 evenly spaced training rows (from the training data, which a model does not keep), and
for each quantity the largest Geweke $|z|$ over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with the
mean of its last 50%, and so works even with a single chain. Its text is R's `print()` of them:
<!-- end only -->
<!-- only stata -->
R's `bart_machine_convergence_diagnostics` computes the same for the number of leaves of the sum of trees in each iteration and for the posterior
draws of $f(\mathbf{x})$ at 50 evenly spaced training rows, and for each quantity the largest Geweke $|z|$ over the chains, a within-chain test that
compares the mean of the first 10% of a chain's draws with the mean of its last 50%. In {{lang}},
[`bart_machine_convergence`](help:bart_machine_convergence) after a fit prints the same text as R. In R's vignette the $\hat{R}$ of the number of leaves
is 1.288, and that of $f(\mathbf{x})$ up to 1.790.
<!-- end only -->

<!-- only matlab -->
```matlab
diagnosticsFr = bartMachineConvergenceDiagnostics(bart_machine_fr, X_fr);
disp(diagnosticsFr);
frResults = diagnosticsFr.Results;
frLeaves = frResults.quantity == 2;
check(1321, 'num_leaves', [frResults.rhat(frLeaves), frResults.ess_bulk(frLeaves), frResults.ess_tail(frLeaves)]);
check(1321, 'f_x_max_rhat', max(frResults.rhat(frResults.quantity == 3)));
```

<!-- end only -->
<!-- only python -->
```python
diagnostics_fr = bart_machine_fr.bart_machine_convergence_diagnostics(X_fr)
leaves, f_x = diagnostics_fr["quantity"] == 2, diagnostics_fr["quantity"] == 3
check(1321, num_leaves=[diagnostics_fr["rhat"][leaves], diagnostics_fr["ess_bulk"][leaves], diagnostics_fr["ess_tail"][leaves]],
      f_x_max_rhat=diagnostics_fr["rhat"][f_x].max())
print(diagnostics_fr)
```
<!-- end only -->
<!-- only python matlab -->
<!-- R: 1321 -->
<!-- end only -->
<!-- only javascript -->
```js
const diagnosticsFr = await bartMachineFr.bartMachineConvergenceDiagnostics(XFr);
const quantityFr = Array.from(diagnosticsFr.results.quantity);
const leavesFr = quantityFr.indexOf(2);
check(1321, {
  num_leaves: ["rhat", "ess_bulk", "ess_tail"].map((name) => diagnosticsFr.results[name][leavesFr]),
  f_x_max_rhat: Math.max(...quantityFr.flatMap((q, i) => (q === 3 ? [diagnosticsFr.results.rhat[i]] : []))),
});
console.log(String(diagnosticsFr));
```
<!-- end only -->
<!-- only ruby -->
```ruby
diagnostics_fr = bart_machine_fr.bart_machine_convergence_diagnostics(x_fr, num_threads: THREADS)
leaves = diagnostics_fr["quantity"].index(2)
f_x = diagnostics_fr["quantity"].each_index.select { |i| diagnostics_fr["quantity"][i] == 3 }
check(1321, num_leaves: %w[rhat ess_bulk ess_tail].map { |name| diagnostics_fr[name][leaves] },
            f_x_max_rhat: f_x.map { |i| diagnostics_fr["rhat"][i] }.max)
puts diagnostics_fr
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, DiagnosticsFr} = bartmachine:bart_machine_convergence_diagnostics(BartMachineFr, XFr),
bartmachine:print_convergence_diagnostics(DiagnosticsFr).
```
<!-- end only -->
<!-- only rust -->
```rust
let diagnostics_fr = bart_machine_fr.bart_machine_convergence_diagnostics(Some(&x_fr), &bartmachine::ConvergenceOptions::new())?;
print!("{diagnostics_fr}");
```
<!-- end only -->
<!-- only go -->
```go
diagnosticsFr := Must(bartMachineFr.BartMachineConvergenceDiagnostics(ctx, xFr, nil))
fmt.Print(diagnosticsFr.Text)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
<!-- R: 1321 -->
<!-- end only -->
<!-- only swift -->
```swift
print(try bartMachineFr.bartMachineConvergenceDiagnostics(training: xFr, threads: run.threads), terminator: "")
```
<!-- end only -->
<!-- only php -->
```php
echo $bartMachineFr->bartMachineConvergenceDiagnostics($xFr, numThreads: $threads);
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.Write(bartMachineFr.BartMachineConvergenceDiagnostics(xFr, numThreads: threads));
```
<!-- end only -->
<!-- only java -->
```java
System.out.print(bartMachineFr.bartMachineConvergenceDiagnostics(xFr, ConvergenceOptions.defaults(), run.numThreads()));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so $\hat{R}$ is often
above 1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on held-out data. The plot of the draws of $\sigma^2$ shows their slow
descent in the first {{go rust java csharp php erlang ruby javascript swift python matlab: chain:}} {{stata: chain.}}

<!-- only matlab -->
```matlab
plotConvergenceDiagnostics(bart_machine_fr);
```
<!-- end only -->
<!-- only python -->
```python
bart_machine_fr.plot_convergence_diagnostics();
```
<!-- end only -->
<!-- only swift -->
```swift
try Report.save(try Plots.plotConvergenceDiagnostics(bartMachineFr).sigsqs!, "convergence_chains_sigsqs.png", 800, 450)
```
<!-- end only -->
<!-- only javascript -->
```js
await bm.plots.plotConvergenceDiagnostics(bartMachineFr).save("images/convergence_diagnostics_chains.png", { width: 1200, height: 840 });
```
<!-- end only -->
<!-- only ruby -->
```ruby
picture(BartMachine::Plots.plot_convergence_diagnostics(bart_machine_fr), "convergence_diagnostics_chains", width: 1200, height: 840)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{sigsqs := SigsqsFrPlot}} = bartmachine:plot_convergence_diagnostics(BartMachineFr),
Save("sigsqs_friedman.png", {ok, SigsqsFrPlot}, 800, 600).
```
<!-- end only -->
<!-- only php -->
```php
Plots::plotConvergenceDiagnostics($bartMachineFr)->sigsqs->savePng("$figures/convergence_chains_sigsqs.png", 800, 450);
```
<!-- end only -->
<!-- only csharp -->
```csharp
Plots.PlotConvergenceDiagnostics(bartMachineFr, "sigsqs").Sigsqs!.SavePng(Path.Combine(figures, "convergence_chains_sigsqs.png"), 800, 450);
```
<!-- end only -->
<!-- only java -->
```java
Plots.plotConvergenceDiagnostics(bartMachineFr, "sigsqs").sigsqs().savePng(figures.resolve("convergence_chains_sigsqs.png"), 800, 450);
```
<!-- end only -->
<!-- only rust -->
```rust
std::fs::write("sigsqs_friedman.png", bart_machine_fr.plot_convergence_diagnostics(&["sigsqs"])?.sigsqs.unwrap().png(800, 600, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
SavePNG("sigsqs_friedman.png", Must(bartMachineFr.PlotConvergenceDiagnostics("sigsqs")).Sigsqs, nil, 800, 600)
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
<!-- only matlab stata -->
Successive draws of a chain are strongly autocorrelated. With {{thin_20}}, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:
<!-- end only -->
<!-- only ruby javascript -->
![Convergence diagnostics of four dispersed {{ruby: chains](images/vignette_convergence_diagnostics_chains.png)}} {{javascript: chains](images/convergence_diagnostics_chains.png)}}
<!-- end only -->
<!-- only java csharp php swift -->
![sigma^2 of the four {{java csharp php: chains](vignette-figures/convergence_chains_sigsqs.png)}} {{swift: chains](convergence_chains_sigsqs.png)}}
<!-- end only -->
<!-- only go rust erlang -->
![sigma^2 by iteration, four chains from dispersed starts](vignette/sigsqs_friedman.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
bart_machine y x1-x10, num_chains(4) dispersed_starts thin(20) seed(1) threads(`threads') name(thin) nolog
display "R-hat " %4.2f e(rhat) "   ESS bulk " %6.2f e(ess_bulk) "   ESS tail " %6.2f e(ess_tail)
```
<!-- end only -->
<!-- only matlab -->
```matlab
bart_machine_thin = bartmachine.bartMachine(X_fr, y_fr, 'NumChains', 4, 'DispersedStarts', true, 'Thin', 20, 'Seed', 1);
c = convergence(bart_machine_thin);
fprintf('sigsq: rhat %.2f, ess_bulk %.2f, ess_tail %.2f\n', c.Rhat, c.EssBulk, c.EssTail);
check(1436, 'sigsq', [c.Rhat, c.EssBulk, c.EssTail]);
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->
Successive draws of a chain are strongly autocorrelated. With {{thin}}, a chain runs 20 iterations after its burn-in for every draw it keeps, so that
the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the trees
and the prediction time do not change:
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
<!-- only python -->
```python
bart_machine_thin = bm.bart_machine(X_fr, y_fr, num_chains=4, dispersed_starts=True, thin=20, seed=1)
c = bart_machine_thin.convergence()
check(1436, sigsq=[c.rhat, c.ess_bulk, c.ess_tail])
pd.DataFrame({"rhat": [c.rhat], "ess_bulk": [c.ess_bulk], "ess_tail": [c.ess_tail]}, index=["sigsq"]).round(2)
```
<!-- end only -->
<!-- only javascript -->
```js
const bartMachineThin = await bm.bartMachine(XFr, yFr, { numChains: 4, dispersedStarts: true, thin: 20, seed: 1 });
c = bartMachineThin.convergence();
check(1436, { sigsq: [c.rhat, c.essBulk, c.essTail] });
console.log({ rhat: round(c.rhat, 2), essBulk: round(c.essBulk, 2), essTail: round(c.essTail, 2) });
```
<!-- end only -->
<!-- only ruby -->
```ruby
bart_machine_thin = BartMachine.bart_machine(x_fr, y_fr, num_chains: 4, dispersed_starts: true, thin: 20, seed: 1, num_threads: THREADS)
c = bart_machine_thin.convergence
check(1436, sigsq: [c.rhat, c.ess_bulk, c.ess_tail])
puts format("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f", c.rhat, c.ess_bulk, c.ess_tail)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, BartMachineThin} = bartmachine:bart_machine(XFr, YFr, Options(1, 4, #{dispersed_starts => true, thin => 20})),
{ok, #{rhat := RHatThin, ess_bulk := BulkThin, ess_tail := TailThin}} = bartmachine:convergence(BartMachineThin),
io:format("sigsq  rhat ~s  ess_bulk ~s  ess_tail ~s~n", [Fixed(V, 2) || V <- [RHatThin, BulkThin, TailThin]]).
```
<!-- end only -->
<!-- only rust -->
```rust
let bart_machine_thin = options.clone().num_chains(4).dispersed_starts(true).thin(20).seed(1).bart_machine(&x_fr, &y_fr)?;
let c = bart_machine_thin.convergence()?;
println!("sigsq  rhat {:.2}  ess_bulk {:.2}  ess_tail {:.2}", c.rhat, c.ess_bulk, c.ess_tail);
```
<!-- end only -->
<!-- only go -->
```go
thinned := func(o *bartmachine.Options) { o.DispersedStarts, o.Thin = true, 20 }
bartMachineThin := Must(bartmachine.BartMachine(ctx, xFr, bartmachine.Values(yFr), options(1, 4, thinned)))
c = Must(bartMachineThin.Convergence())
fmt.Printf("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f\n", c.RHat, c.ESSBulk, c.ESSTail)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 1436 -->
<!-- end only -->
<!-- only swift -->
```swift
var thinned = dispersed
thinned.thin = 20
let bartMachineThin = try Bart.bartMachine(xFr, .numeric(yFr), options: thinned, run: run)
let thin = try bartMachineThin.convergence()
print("sigsq: rhat \(Report.round(thin.rhat, 2)) ess_bulk \(Report.round(thin.essBulk, 2)) ess_tail \(Report.round(thin.essTail, 2))")
```
<!-- end only -->
<!-- only php -->
```php
$bartMachineThin = Bart::bartMachine($xFr, $yFr, new Options(numChains: 4, dispersedStarts: true, thin: 20, seed: 1), $threads);
$thin = $bartMachineThin->convergence();
printf("sigsq: rhat %s ess_bulk %s ess_tail %s\n", Report::round($thin->rhat, 2), Report::round($thin->essBulk, 2), Report::round($thin->essTail, 2));
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartModel bartMachineThin = Bart.BartMachine(xFr, yFr, new BartOptions { NumChains = 4, DispersedStarts = true, Thin = 20, Seed = 1 }, threads);
Convergence thin = bartMachineThin.Convergence();
Console.WriteLine($"sigsq: rhat {Report.Round(thin.Rhat, 2)} ess_bulk {Report.Round(thin.EssBulk, 2)} ess_tail {Report.Round(thin.EssTail, 2)}");
```
<!-- end only -->
<!-- only java -->
```java
BartModel bartMachineThin = Bart.bartMachine(xFr, Response.numeric(yFr),
        BartOptions.builder().numChains(4).dispersedStarts(true).thin(20).seed(1).build(), run);
Convergence thin = bartMachineThin.convergence();
System.out.printf("sigsq: rhat %s ess_bulk %s ess_tail %s%n", Report.round(thin.rhat(), 2), Report.round(thin.essBulk(), 2),
        Report.round(thin.essTail(), 2));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
The first two rows of its {{convergence_diagnostics}}, as R's vignette shows them:

<!-- end only -->
<!-- only matlab -->
```matlab
diagnosticsThin = bartMachineConvergenceDiagnostics(bart_machine_thin, X_fr);
thinResults = diagnosticsThin.Results;
fprintf('             rhat ess_bulk ess_tail\n');
fprintf('sigsq       %5.2f %8.2f %8.2f\n', thinResults.rhat(1), thinResults.ess_bulk(1), thinResults.ess_tail(1));
fprintf('num_leaves  %5.2f %8.2f %8.2f\n', thinResults.rhat(2), thinResults.ess_bulk(2), thinResults.ess_tail(2));
check(1436, 'num_leaves', [thinResults.rhat(2), thinResults.ess_bulk(2), thinResults.ess_tail(2)]);
```

<!-- end only -->
<!-- only python -->
```python
diagnostics_thin = bart_machine_thin.bart_machine_convergence_diagnostics(X_fr)
check(1436, num_leaves=[diagnostics_thin["rhat"][1], diagnostics_thin["ess_bulk"][1], diagnostics_thin["ess_tail"][1]])
pd.DataFrame({name: diagnostics_thin[name][:2] for name in ["rhat", "ess_bulk", "ess_tail"]}, index=["sigsq", "num_leaves"]).round(2)
```
<!-- end only -->
<!-- only python matlab -->
<!-- R: 1436 -->
<!-- end only -->
<!-- only javascript -->
```js
const diagnosticsThin = (await bartMachineThin.bartMachineConvergenceDiagnostics(XFr)).results;
check(1436, { num_leaves: ["rhat", "ess_bulk", "ess_tail"].map((name) => diagnosticsThin[name][1]) });
console.log(["sigsq", "num_leaves"].map((row, i) => ({ row, rhat: round(diagnosticsThin.rhat[i], 2), essBulk: round(diagnosticsThin.ess_bulk[i], 2),
  essTail: round(diagnosticsThin.ess_tail[i], 2) })));
```
<!-- end only -->
<!-- only ruby -->
```ruby
diagnostics_thin = bart_machine_thin.bart_machine_convergence_diagnostics(x_fr, num_threads: THREADS)
check(1436, num_leaves: %w[rhat ess_bulk ess_tail].map { |name| diagnostics_thin[name][1] })
puts "  rhat ess_bulk ess_tail"
2.times { |i| puts format("%d %.2f %.2f %.2f", i + 1, diagnostics_thin["rhat"][i], diagnostics_thin["ess_bulk"][i], diagnostics_thin["ess_tail"][i]) }
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{results := #{rhat := RHatsThin, ess_bulk := BulksThin, ess_tail := TailsThin}}} = bartmachine:bart_machine_convergence_diagnostics(BartMachineThin, XFr),
io:format("  rhat ess_bulk ess_tail~n"),
[io:format("~b ~s ~s ~s~n", [I, Fixed(lists:nth(I, RHatsThin), 2), Fixed(lists:nth(I, BulksThin), 2), Fixed(lists:nth(I, TailsThin), 2)])
 || I <- [1, 2]].
```
<!-- end only -->
<!-- only rust -->
```rust
let diagnostics_thin = bart_machine_thin.bart_machine_convergence_diagnostics(Some(&x_fr), &bartmachine::ConvergenceOptions::new())?;
let thin_values = |name: &str| diagnostics_thin.results().get(name).map(|a| a.values.clone()).ok_or("no such diagnostic");
let (rhat, ess_bulk, ess_tail) = (thin_values("rhat")?, thin_values("ess_bulk")?, thin_values("ess_tail")?);
println!("  rhat ess_bulk ess_tail");
for i in 0..2 {
    println!("{} {:.2} {:.2} {:.2}", i + 1, rhat[i], ess_bulk[i], ess_tail[i]);
}
```
<!-- end only -->
<!-- only go -->
```go
diagnosticsThin := Must(bartMachineThin.BartMachineConvergenceDiagnostics(ctx, xFr, nil)).Results
rhat, essBulk, essTail := diagnosticsThin.Values("rhat"), diagnosticsThin.Values("ess_bulk"), diagnosticsThin.Values("ess_tail")
fmt.Println("  rhat ess_bulk ess_tail")
for i := range 2 {
	fmt.Printf("%d %.2f %.2f %.2f\n", i+1, rhat[i], essBulk[i], essTail[i])
}
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
<!-- R: 1436 -->
<!-- end only -->
<!-- only swift -->
```swift
let diagnostics = try bartMachineThin.bartMachineConvergenceDiagnostics(training: xFr, threads: run.threads).values
let rhat = try diagnostics.vector("rhat"), essBulk = try diagnostics.vector("ess_bulk"), essTail = try diagnostics.vector("ess_tail")
print("  rhat ess_bulk ess_tail")
for i in 0..<2 {
    print("\(i + 1) \(Report.round(rhat[i], 2)) \(Report.round(essBulk[i], 2)) \(Report.round(essTail[i], 2))")
}
```
<!-- end only -->
<!-- only php -->
```php
$diagnostics = $bartMachineThin->bartMachineConvergenceDiagnostics($xFr, numThreads: $threads)->values;
[$rhat, $essBulk, $essTail] = [$diagnostics->values('rhat'), $diagnostics->values('ess_bulk'), $diagnostics->values('ess_tail')];
echo "  rhat ess_bulk ess_tail\n";
for ($i = 0; $i < 2; $i++) {
    printf("%d %s %s %s\n", $i + 1, Report::round($rhat[$i], 2), Report::round($essBulk[$i], 2), Report::round($essTail[$i], 2));
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
NamedArrays diagnostics = bartMachineThin.BartMachineConvergenceDiagnostics(xFr, numThreads: threads).Values;
double[] rhat = diagnostics.Vector("rhat"), essBulk = diagnostics.Vector("ess_bulk"), essTail = diagnostics.Vector("ess_tail");
Console.WriteLine("  rhat ess_bulk ess_tail");
for (int i = 0; i < 2; i++)
{
    Console.WriteLine($"{i + 1} {Report.Round(rhat[i], 2)} {Report.Round(essBulk[i], 2)} {Report.Round(essTail[i], 2)}");
}
```
<!-- end only -->
<!-- only java -->
```java
Results diagnostics = bartMachineThin.bartMachineConvergenceDiagnostics(xFr, ConvergenceOptions.defaults(), run.numThreads()).values();
double[] rhat = diagnostics.get("rhat"), essBulk = diagnostics.get("ess_bulk"), essTail = diagnostics.get("ess_tail");
System.out.println("  rhat ess_bulk ess_tail");
for (int i = 0; i < 2; i++) {
    System.out.printf("%d %s %s %s%n", i + 1, Report.round(rhat[i], 2), Report.round(essBulk[i], 2), Report.round(essTail[i], 2));
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
The rows are $\sigma^2$ and the number of leaves. The $\hat{R}$ of the number of leaves fell from 1.29 to 1.05 and that of $\sigma^2$ stayed at about
1.17 (1.18 without thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so
thinning does not replace a longer burn-in. With {{num_warm_start}}, the first 5 burn-in iterations instead draw every tree from the root down,
scoring the split values of all predictors (He and Hahn 2023), which can be a much faster way to a good start.
<!-- end only -->
<!-- only stata -->
$\hat{R}$ hardly changed (from 1.18 to 1.17), though the tail effective sample size rose from 42 to 69, with the same 1,000 draws (in R's vignette the
$\hat{R}$ of the number of leaves fell from 1.29 to 1.05): the chains still do not agree, and thinning does not replace a longer burn-in. With
`num_warm_start(5)`, the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values of all predictors (He and Hahn
2023), which can be a much faster way to a good start.
<!-- end only -->

<!-- only swift -->
### Building in the background
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Building in the background
<!-- end only -->

Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so {{lang}} need not wait for the model: you can see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the {{go rust java csharp php erlang ruby javascript swift python matlab: functions}} {{stata: commands}} for it, in the order in which you may need them:

- {{bart_machine_no_wait}} starts the chains and returns at once.
- {{bart_machine_progress}} tells how many draws there are, how long the rest will take and how well the chains agree so far.
- {{bart_machine_watch}} plots the draws and renews the plot until the build has ended.
- {{bart_machine_stop}} ends the chains early and keeps their draws.
- {{bart_machine_wait}} waits for the end and {{go rust java csharp php erlang ruby javascript swift python matlab: returns the model.}} {{stata: makes the model the active one.}}

We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With {{thin_100}} each chain runs for 100,250 iterations, which gives us some seconds to watch.

<!-- only swift -->
#### A natural end
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### A natural end
<!-- end only -->

The call returns after a moment, long before the draws are made:

<!-- only go -->
```go
start := func() *bartmachine.BartMachineBuild[*bartmachine.Model] {
	return Must(bartmachine.BartMachineNoWait(x, bartmachine.Values(y), options(1, 4, func(o *bartmachine.Options) { o.NumSamples, o.Thin = 4000, 100 })))
}
naturalBuild := start()
```

<!-- end only -->
<!-- only rust -->
```rust
let start = || options.clone().num_samples(4000).thin(100).num_chains(4).seed(1).bart_machine_no_wait(&x, &y);
let natural = start()?;
```

<!-- end only -->
<!-- only java -->
```java
BartOptions longChains = BartOptions.builder().numSamples(4000).thin(100).numChains(4).seed(1).build();
BartMachineBuild<BartModel> naturalBuild = Bart.bartMachineNoWait(x, Response.numeric(y), longChains, run);
```

<!-- end only -->
<!-- only csharp -->
```csharp
var longChains = new BartOptions { NumSamples = 4000, Thin = 100, NumChains = 4, Seed = 1 };
var naturalBuild = Bart.BartMachineNoWait(x, y, longChains, threads);
```

<!-- end only -->
<!-- only php -->
```php
$longChains = new Options(numSamples: 4000, thin: 100, numChains: 4, seed: 1);
$natural = Bart::bartMachine($x, $y, $longChains, $threads, wait: false);
```

<!-- end only -->
<!-- only erlang -->
```erlang
Start = fun() -> bartmachine:bart_machine(X, Y, Options(1, 4, #{num_samples => 4000, thin => 100, wait => false})) end,
{ok, NaturalBuild} = Start().
```

<!-- end only -->
<!-- only ruby -->
```ruby
start = -> { BartMachine.bart_machine(x, y, num_samples: 4000, thin: 100, num_chains: 4, seed: 1, num_threads: THREADS, wait: false) }
natural = start.call
```

<!-- end only -->
<!-- only javascript -->
```js
const sleep = (seconds) => new Promise((resolve) => setTimeout(resolve, 1000 * seconds));
const start = () => bm.bartMachine(X, y, { numSamples: 4000, thin: 100, numChains: 4, seed: 1, wait: false });
const naturalBuild = await start();
```

<!-- end only -->
<!-- only swift -->
```swift
var longChains = options   // four chains, seed 1
(longChains.numSamples, longChains.thin) = (4000, 100)
let naturalBuild = try Bart.bartMachineNoWait(x, .numeric(y), options: longChains, run: run)
```

<!-- end only -->
<!-- only python -->
```python
import time

def start():
    return bm.bart_machine(X, y, num_samples=4000, thin=100, num_chains=4, seed=1, wait=False)

natural = start()
```

<!-- end only -->
<!-- only matlab -->
```matlab
start = @() bartmachine.bartMachine(X, y, 'NumSamples', 4000, 'Thin', 100, 'NumChains', 4, 'Seed', 1, 'Wait', false);
naturalBuild = start();
```

<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
local long num_samples(4000) thin(100) num_chains(4) seed(1)
bart_machine log_price `predictors', `long' threads(`threads') name(natural) nolog nowait
```
<!-- R: background_start -->

<!-- end only -->
{{bart_machine_progress}} can be called at any time. Here we look every two seconds until the chains are done:

<!-- only go -->
```go
for {
	time.Sleep(2 * time.Second)                     // ... do something else ...
	now := Must(naturalBuild.BartMachineProgress()) // now.Progress, now.NumSamplesCompleted, now.Convergence, ...; naturalBuild.String() is R's message
	if now.Done {
		break
	}
}
```

<!-- end only -->
<!-- only rust -->
```rust
loop {
    std::thread::sleep(std::time::Duration::from_secs(2)); // ... do something else ...
    let now = natural.bart_machine_progress()?; // now.progress, now.num_samples_completed, now.convergence, ...; format!("{natural}") is R's message
    if now.done {
        break;
    }
}
```

<!-- end only -->
<!-- only java -->
```java
while (true) {
    Thread.sleep(2000);   // ... do something else ...
    BuildProgress now = naturalBuild.bartMachineProgress();   // now.progress(), now.numSamplesCompleted(), ...; println(naturalBuild) prints R's message
    if (now.done()) {
        break;
    }
}
```

<!-- end only -->
<!-- only csharp -->
```csharp
while (true)
{
    Thread.Sleep(2000);   // ... do something else ...
    BuildProgress now = naturalBuild.BartMachineProgress();   // now.Progress, now.NumSamplesCompleted, now.Convergence, ...; naturalBuild.ToString() is R's message
    if (now.Done)
    {
        break;
    }
}
```

<!-- end only -->
<!-- only php -->
```php
do {
    sleep(2);   // ... do something else ...
    $now = $natural->bartMachineProgress();   // $now->progress, $now->numSamplesCompleted, $now->convergence, ...; verbose: true prints R's message
} while (!$now->done);
```

<!-- end only -->
<!-- only erlang -->
```erlang
Look = fun Again() ->
    timer:sleep(2000),   % ... do something else ...
    {ok, #{done := Done}} = bartmachine:bart_machine_progress(NaturalBuild),   % also progress, convergence, ...; verbose => true prints R's message
    Done orelse Again()
end,
true = Look().
```

<!-- end only -->
<!-- only ruby -->
```ruby
loop do
  sleep 2 # ... do something else ...
  now = natural.bart_machine_progress # now.progress, now.num_samples_completed, now.convergence, ...; verbose: true prints R's message
  break if now.done
end
```

<!-- end only -->
<!-- only javascript -->
```js
for (;;) {
  await sleep(2); // ... do something else ...
  const now = naturalBuild.bartMachineProgress(); // now.progress, now.numSamplesCompleted, now.convergence, ...; { verbose: true } prints R's message
  if (now.done) break;
}
```

<!-- end only -->
<!-- only swift -->
```swift
while true {
    Thread.sleep(forTimeInterval: 2)   // ... do something else ...
    let now = try naturalBuild.bartMachineProgress()   // now.progress, now.numSamplesCompleted, now.convergence, ...; verbose: true prints R's message
    if now.done { break }
}
```

<!-- end only -->
<!-- only python -->
```python
while True:
    time.sleep(2)   # ... do something else ...
    now = natural.bart_machine_progress()   # now.progress, now.num_samples_completed, now.convergence, ...; verbose=True prints R's message
    if now.done:
        break
```

<!-- end only -->
<!-- only matlab -->
```matlab
done = false;
while ~done
    pause(2);   % ... do something else ...
    now_ = bartMachineProgress(naturalBuild);   % now_.Progress, now_.NumSamplesCompleted, now_.Convergence, ...; 'Verbose', true prints R's message
    done = now_.Done;
end
```

<!-- end only -->
<!-- only stata -->
```stata
local done 0
while !`done' {
    sleep 2000
    quietly bart_machine_progress, name(natural)
    local done = r(done)
}
```
<!-- R: background_progress -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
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

<!-- end only -->
<!-- only stata -->
`bart_machine_progress` prints a message for each look (here `quietly` hides it, as its times differ from run to run): the draws so far, the time that is left, the convergence and the sampling error.

<!-- end only -->
What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to predict with before {{bart_machine_wait}} has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it, only the waiting ends: the model is still being built.

<!-- only go -->
```go
natural := Must(naturalBuild.BartMachineWait(ctx))
```

<!-- end only -->
<!-- only rust -->
```rust
let natural = natural.bart_machine_wait()?;
```

<!-- end only -->
<!-- only java -->
```java
BartModel natural = naturalBuild.bartMachineWait();
```

<!-- end only -->
<!-- only csharp -->
```csharp
BartModel natural = naturalBuild.BartMachineWait();
```

<!-- end only -->
<!-- only php -->
```php
$natural = $natural->bartMachineWait();
```

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Natural} = bartmachine:bart_machine_wait(NaturalBuild).
```

<!-- end only -->
<!-- only ruby -->
```ruby
natural = natural.bart_machine_wait
```

<!-- end only -->
<!-- only javascript -->
```js
const natural = await naturalBuild.bartMachineWait();
```

<!-- end only -->
<!-- only swift -->
```swift
let natural = try naturalBuild.bartMachineWait()
```

<!-- end only -->
<!-- only python -->
```python
natural = natural.bart_machine_wait()
```

<!-- end only -->
<!-- only matlab -->
```matlab
natural = bartMachineWait(naturalBuild);
```

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine_wait, name(natural)
estimates store natural
```
<!-- R: background_wait -->

<!-- end only -->
<!-- only swift -->
#### Convergence in the meantime
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Convergence in the meantime
<!-- end only -->

The last two lines of each message are about the draws made after the burn-in so far. The first gives the split $\hat{R}$ and the effective sample size (ESS) of *Multiple chains*, with the same number of draws from every chain: for $f(\mathbf{x})$ at 50 training rows, of which it shows the largest $\hat{R}$ and the smallest ESS, and for $\sigma^2$. The second is the sampling error of the mean prediction. When the build is done, as in the last message above, the $\hat{R}$ of $f(\mathbf{x})$ and the sampling error are those of the summary of the model. (While a long build runs, $\hat{R}$ is of at most 20,000 of its draws.)

<!-- only rust -->
<!-- helper -->
```rust
// as R prints a number in powers of ten, with 7 significant digits
fn power(v: f64) -> String {
    let text = format!("{v:.6e}");
    let (mantissa, exponent) = text.split_once('e').unwrap();
    let exponent: i32 = exponent.parse().unwrap();
    format!("{mantissa}e{}{:02}", if exponent < 0 { '-' } else { '+' }, exponent.abs())
}
```

<!-- end only -->
<!-- only go -->
```go
naturalValues := Must(natural.SummaryValues()).Values
fmt.Printf("rhat %.6e sampling_error %.6e\n", naturalValues.Values("rhat")[0], naturalValues.Values("sampling_error")[0])
```
<!-- output -->
<!-- R: 1553 -->

<!-- end only -->
<!-- only rust -->
```rust
let natural_values = natural.summary_values(0.5)?.values;
let errors = [natural_values["rhat"].values[0], natural_values["sampling_error"].values[0]];
println!("rhat {} sampling_error {}", power(errors[0]), power(errors[1]));
```
<!-- output -->
<!-- R: 1553 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1553 -->
```java
Results naturalValues = natural.summaryValues().values();
System.out.printf("rhat %.6e, sampling_error %.6e%n", naturalValues.scalar("rhat"), naturalValues.scalar("sampling_error"));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1553 -->
```csharp
NamedArrays naturalValues = natural.SummaryValues().Values;
Console.WriteLine($"rhat {naturalValues.Scalar("rhat"):0.000000e+00}, sampling_error {naturalValues.Scalar("sampling_error"):0.000000e+00}");
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1553 -->
```php
$naturalValues = $natural->summaryValues()->values;
printf("rhat %.6e, sampling_error %.6e\n", $naturalValues->scalar('rhat'), $naturalValues->scalar('sampling_error'));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{rhat := NaturalRHat, sampling_error := NaturalError, rmse_train := NaturalRmse}} = bartmachine:summary_values(Natural),
io:format("rhat ~s sampling_error ~s~n", [float_to_list(V, [{scientific, 6}]) || V <- [NaturalRHat, NaturalError]]).
```
<!-- output -->
<!-- R: 1553 -->

<!-- end only -->
<!-- only ruby -->
```ruby
errors_natural = natural.summary_values.slice("rhat", "sampling_error")
check(1553, **errors_natural.transform_keys(&:to_sym))
p errors_natural.transform_values { |v| format("%.6e", v) }
```

<!-- end only -->
<!-- only javascript -->
```js
const { rhat: naturalRhat, sampling_error: naturalError } = natural.summaryValues();
check(1553, { rhat: naturalRhat, sampling_error: naturalError });
console.log({ rhat: signif7(naturalRhat), sampling_error: signif7(naturalError) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1553 -->
```swift
let naturalValues = try natural.summaryValues().values
print(String(format: "rhat %.6e, sampling_error %.6e", try naturalValues.scalar("rhat"), try naturalValues.scalar("sampling_error")))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
values = natural.summary_values()
check(1553, rhat=values["rhat"], sampling_error=values["sampling_error"])
{name: float(f"{values[name]:.7g}") for name in ("rhat", "sampling_error")}
```
<!-- R: 1553 -->

<!-- end only -->
<!-- only matlab -->
```matlab
naturalValues = summaryValues(natural);
fprintf('rhat %.6e, sampling_error %.6e\n', naturalValues.rhat, naturalValues.sampling_error);
check(1553, 'rhat', naturalValues.rhat); check(1553, 'sampling_error', naturalValues.sampling_error);
```
<!-- R: 1553 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine_progress, name(natural)
matrix C = r(convergence)
display "R-hat of f(x): " %10.6f C[1,1] "   sampling error: " %13.11f r(sampling_error)
```
<!-- R: 1553 -->

<!-- end only -->
{{bart_machine_progress}} also returns these numbers. {{bart_machine_watch}} plots the draws of $\sigma^2$ so far and renews the plot every five seconds until the build has ended{{go rust java csharp php erlang ruby javascript swift: ; your function gets each plot, here to save it:}}{{python matlab stata: :}}

<!-- only go -->
```go
build := Must(bartmachine.BartMachineNoWait(x, bartmachine.Values(y), options(1, 4, func(o *bartmachine.Options) { o.NumSamples = 4000 })))
Must(build.BartMachineWatch(ctx, 5*time.Second, func(now *bartmachine.BuildProgress) error {
	SavePNG("background_watch.png", now.Figure, nil, 1000, 570)
	return nil
}))
```

<!-- end only -->
<!-- only rust -->
```rust
let build = options.clone().num_samples(4000).num_chains(4).seed(1).bart_machine_no_wait(&x, &y)?;
build.bart_machine_watch(Some(5.0), |now| {
    if let Some(figure) = &now.figure {
        std::fs::write("background_watch.png", figure.png(1000, 570, 1.0).unwrap()).unwrap();
    }
    std::ops::ControlFlow::Continue(())
})?;
```

<!-- end only -->
<!-- only java -->
```java
BartOptions unthinned = BartOptions.builder().numSamples(4000).numChains(4).seed(1).build();
try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(x, Response.numeric(y), unthinned, run)) {
    build.bartMachineWatch(5.0, now -> {
        now.figure().ifPresent(figure -> figure.savePng(figures.resolve("background_watch.png"), 1000, 570));
        return true;
    });
}
```

<!-- end only -->
<!-- only csharp -->
```csharp
using (var build = Bart.BartMachineNoWait(x, y, new BartOptions { NumSamples = 4000, NumChains = 4, Seed = 1 }, threads))
{
    build.BartMachineWatch(5, now =>
    {
        now.Figure?.SavePng(Path.Combine(figures, "background_watch.png"), 1000, 570);
        return true;
    });
}
```

<!-- end only -->
<!-- only php -->
```php
$build = Bart::bartMachine($x, $y, new Options(numSamples: 4000, numChains: 4, seed: 1), $threads, wait: false);
$build->bartMachineWatch(5.0, function ($now) use ($figures): void { $now->figure->savePng("$figures/background_watch.png", 1000, 570); });
```

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, WatchedBuild} = bartmachine:bart_machine(X, Y, Options(1, 4, #{num_samples => 4000, wait => false})),
{ok, #{done := true}} = bartmachine:bart_machine_watch(WatchedBuild, #{time_delay_in_seconds => 5,
    on_plot => fun(#{figure := Plot}) -> Save("background_watch.png", {ok, Plot}, 1000, 570) end}).
```

<!-- end only -->
<!-- only ruby -->
```ruby
build = BartMachine.bart_machine(x, y, num_samples: 4000, num_chains: 4, seed: 1, num_threads: THREADS, wait: false)
build.bart_machine_watch { |now| picture(now.figure, "background_watch", width: 1000, height: 570) }
```

<!-- end only -->
<!-- only javascript -->
```js
const build = await bm.bartMachine(X, y, { numSamples: 4000, numChains: 4, seed: 1, wait: false });
await build.bartMachineWatch({ onPlot: (now) => now.figure.save("images/background_watch.png", { width: 1000, height: 570 }) });
```

<!-- end only -->
<!-- only swift -->
```swift
var unthinned = options
unthinned.numSamples = 4000
let build = try Bart.bartMachineNoWait(x, .numeric(y), options: unthinned, run: run)
_ = try build.bartMachineWatch(timeDelayInSeconds: 5) { now in
    if let figure = now.figure { try Report.save(figure, "background_watch.png", 1000, 570) }
    return true
}
```

<!-- end only -->
<!-- only python -->
```python
build = bm.bart_machine(X, y, num_samples=4000, num_chains=4, seed=1, wait=False)
build.bart_machine_watch();
```

<!-- end only -->
<!-- only matlab -->
```matlab
build = bartmachine.bartMachine(X, y, 'NumSamples', 4000, 'NumChains', 4, 'Seed', 1, 'Wait', false);
bartMachineWatch(build);
```

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine log_price `predictors', num_samples(4000) num_chains(4) seed(1) threads(`threads') name(watched) nolog nowait
quietly bart_machine_watch, name(watched)
```
<!-- R: background_watch -->

<!-- end only -->
<!-- only go rust erlang -->
![Draws of a build in the background](vignette/background_watch.png)

<!-- end only -->
<!-- only java csharp php -->
![Draws of a build in the background](vignette-figures/background_watch.png)

<!-- end only -->
<!-- only swift -->
![Draws of a build in the background](background_watch.png)

<!-- end only -->
<!-- only javascript -->
![Draws of a build in the background](images/background_watch.png)

<!-- end only -->
<!-- only ruby -->
![Draws of a build in the background](images/vignette_background_watch.png)

<!-- end only -->
The figure is its last plot: $\sigma^2$ by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the $\hat{R}$ and the effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so their 1,000 draws each agree less well ($\hat{R}$ of $f(\mathbf{x})$ 1.31) than those of the model above, which are 100 iterations apart. Interrupting the watching does not end the build.

These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small $\hat{R}$ does not prove convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer burn-in made the predictions worse for one function and better for another (the [vignette on the burn-in](https://kapelner.github.io/bartMachine/articles/burn-in.html), whose studies were run in R on the same engine, has the details). If you stop when $\hat{R}$ looks good, that is optional stopping: the $\hat{R}$ of the stopped model is then too optimistic.

<!-- only swift -->
#### A manual stop
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### A manual stop
<!-- end only -->

The same model again, but now we do not have the patience:

<!-- only go -->
```go
manualBuild := start()
time.Sleep(2 * time.Second)
if err := manualBuild.BartMachineStop(); err != nil {
	panic(err)
}
manual := Must(manualBuild.BartMachineWait(ctx))
if manual.NumSamples() < 1 || manual.NumSamples() >= 4000 {
	panic("the model is not shorter")
}
```

<!-- end only -->
<!-- only rust -->
```rust
let manual = start()?;
std::thread::sleep(std::time::Duration::from_secs(2));
manual.bart_machine_stop()?;
let manual = manual.bart_machine_wait()?;
assert!((1..4000).contains(&manual.num_samples()));
```

<!-- end only -->
<!-- only java -->
```java
BartMachineBuild<BartModel> manualBuild = Bart.bartMachineNoWait(x, Response.numeric(y), longChains, run);
Thread.sleep(2000);
BartModel manual = manualBuild.bartMachineStop().bartMachineWait();
if (manual.numDraws() < 1 || manual.numDraws() >= 4000) {
    throw new IllegalStateException("the model is not shorter");
}
```

<!-- end only -->
<!-- only csharp -->
```csharp
var manualBuild = Bart.BartMachineNoWait(x, y, longChains, threads);
Thread.Sleep(2000);
BartModel manual = manualBuild.BartMachineStop().BartMachineWait();
if (manual.NumDraws is < 1 or >= 4000)
{
    throw new InvalidOperationException("the model is not shorter");
}
```

<!-- end only -->
<!-- only php -->
```php
$manual = Bart::bartMachine($x, $y, $longChains, $threads, wait: false);
sleep(2);
$manual = $manual->bartMachineStop()->bartMachineWait();
if ($manual->numDraws < 1 || $manual->numDraws >= 4000) {
    throw new \RuntimeException('the model is not shorter');
}
```

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, ManualBuild} = Start(),
timer:sleep(2000),
ok = bartmachine:bart_machine_stop(ManualBuild),
{ok, Manual} = bartmachine:bart_machine_wait(ManualBuild),
{ok, #{num_samples := ManualSamples, num_chains := ManualChains}} = bartmachine:info(Manual),
true = ManualSamples > 0 andalso ManualSamples < 4000.
```

<!-- end only -->
<!-- only ruby -->
```ruby
manual = start.call
sleep 2
manual.bart_machine_stop
manual = manual.bart_machine_wait
raise "the model is not shorter" unless (1...4000).cover?(manual.num_samples)
```

<!-- end only -->
<!-- only javascript -->
```js
const manualBuild = await start();
await sleep(2);
const manual = await manualBuild.bartMachineStop().bartMachineWait();
if (!(manual.numSamples > 0 && manual.numSamples < 4000)) throw new Error("the model is not shorter");
```

<!-- end only -->
<!-- only swift -->
```swift
let manualBuild = try Bart.bartMachineNoWait(x, .numeric(y), options: longChains, run: run)
Thread.sleep(forTimeInterval: 2)
_ = try manualBuild.bartMachineStop()
let manual = try manualBuild.bartMachineWait()
precondition((1..<4000).contains(manual.numDraws))
```

<!-- end only -->
<!-- only python -->
```python
manual = start()
time.sleep(2)
manual.bart_machine_stop()
manual = manual.bart_machine_wait()
assert 0 < manual.num_samples < 4000
```

<!-- end only -->
<!-- only matlab -->
```matlab
manualBuild = start();
pause(2);
bartMachineStop(manualBuild);
manual = bartMachineWait(manualBuild);
assert(manual.NumSamples > 0 && manual.NumSamples < 4000);
```

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine log_price `predictors', `long' threads(`threads') name(manual) nolog nowait
sleep 2000
quietly bart_machine_stop, name(manual)
quietly bart_machine_wait, name(manual)
assert e(num_samples) > 0 & e(num_samples) < 4000
estimates store manual
```
<!-- R: background_stop -->

<!-- end only -->
The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so {{bart_machine_wait}} then gives an error.

<!-- only swift -->
#### The two models
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### The two models
<!-- end only -->

The model that ended by itself has all 4,000 draws. Here are their number, the $\hat{R}$ and the effective sample size of $\sigma^2$, and the error in the training data:

<!-- only go -->
```go
sigsq := Must(natural.Convergence())
fmt.Println("draws  rhat  ess_bulk  rmse_train")
fmt.Printf(" %d  %.2f   %.2f       %.3f\n", natural.NumSamples(), sigsq.RHat, sigsq.ESSBulk, naturalValues.Values("rmse_train")[0])
```
<!-- output -->
<!-- R: 1622 -->

<!-- end only -->
<!-- only rust -->
```rust
let sigsq = natural.convergence()?;
println!("draws  rhat  ess_bulk  rmse_train");
println!(" {}  {:.2}   {:.2}       {:.3}", natural.num_samples(), sigsq.rhat, sigsq.ess_bulk, natural_values["rmse_train"].values[0]);
```
<!-- output -->
<!-- R: 1622 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1622 -->
```java
Convergence sigsq = natural.convergence();
System.out.println("draws rhat ess_bulk rmse_train");
System.out.printf("%5d %.2f %8.2f %10.3f%n", natural.numDraws(), sigsq.rhat(), sigsq.essBulk(), naturalValues.scalar("rmse_train"));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1622 -->
```csharp
Convergence sigsq = natural.Convergence();
Console.WriteLine("draws rhat ess_bulk rmse_train");
Console.WriteLine($"{natural.NumDraws,5} {sigsq.Rhat:F2} {sigsq.EssBulk,8:F2} {naturalValues.Scalar("rmse_train"),10:F3}");
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1622 -->
```php
$sigsq = $natural->convergence();
echo "draws rhat ess_bulk rmse_train\n";
printf("%5d %.2f %8.2f %10.3f\n", $natural->numDraws, $sigsq->rhat, $sigsq->essBulk, $naturalValues->scalar('rmse_train'));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{num_samples := NaturalSamples}} = bartmachine:info(Natural),
{ok, #{rhat := SigsqRHat, ess_bulk := SigsqBulk}} = bartmachine:convergence(Natural),
io:format("draws  rhat ess_bulk rmse_train~n ~b  ~s  ~s      ~s~n", [NaturalSamples, Fixed(SigsqRHat, 2), Fixed(SigsqBulk, 2), Fixed(NaturalRmse, 3)]).
```
<!-- output -->
<!-- R: 1622 -->

<!-- end only -->
<!-- only ruby -->
```ruby
sigsq = natural.convergence
rmse_train = natural.summary_values["rmse_train"]
check(1622, natural: [natural.num_samples, sigsq.rhat, sigsq.ess_bulk, rmse_train])
p [natural.num_samples, sigsq.rhat.round(2), sigsq.ess_bulk.round(2), rmse_train.round(3)]
```

<!-- end only -->
<!-- only javascript -->
```js
const naturalSigsq = natural.convergence();
const naturalRmse = natural.summaryValues().rmse_train;
check(1622, { natural: [natural.numSamples, naturalSigsq.rhat, naturalSigsq.essBulk, naturalRmse] });
console.log({ draws: natural.numSamples, rhat: round(naturalSigsq.rhat, 2), essBulk: round(naturalSigsq.essBulk, 2), rmseTrain: round(naturalRmse, 3) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1622 -->
```swift
let sigsq = try natural.convergence()
print("draws rhat ess_bulk rmse_train")
print(String(format: " %d %.2f  %.2f      %.3f", natural.numDraws, sigsq.rhat, sigsq.essBulk, try naturalValues.scalar("rmse_train")))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
sigsq = natural.convergence()
rmse_train = natural.summary_values()["rmse_train"]
check(1622, natural=[natural.num_samples, sigsq.rhat, sigsq.ess_bulk, rmse_train])
natural.num_samples, round(sigsq.rhat, 2), round(sigsq.ess_bulk, 2), round(rmse_train, 3)
```
<!-- R: 1622 -->

<!-- end only -->
<!-- only matlab -->
```matlab
c = convergence(natural);
fprintf('draws %d, rhat %.2f, ess_bulk %.2f, rmse_train %.3f\n', natural.NumSamples, c.Rhat, c.EssBulk, naturalValues.rmse_train);
check(1622, 'natural', [natural.NumSamples, c.Rhat, c.EssBulk, naturalValues.rmse_train]);
```
<!-- R: 1622 -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore natural
predict yhat_natural
bart_predict_for_test_data log_price yhat_natural
display "draws " e(num_samples) "   R-hat " %4.2f e(rhat) "   ESS bulk " %7.2f e(ess_bulk) "   RMSE " %5.3f r(rmse)
```
<!-- R: 1622 -->

<!-- end only -->
When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an $\hat{R}$ of 1.02 and an effective sample size of 314, and the same error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the computer is and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a run with that many draws gives.

<!-- only go -->
```go
shorter := func(o *bartmachine.Options) { o.NumSamples, o.Thin = manual.NumSamples(), 100 }
again := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, manual.NumChains(), shorter)))
fmt.Println(slices.Equal(Must(again.Predict(ctx, x)), Must(manual.Predict(ctx, x))))
```
<!-- output -->
<!-- R: 1646 -->

<!-- end only -->
<!-- only rust -->
```rust
let again = options.clone().num_samples(manual.num_samples()).thin(100).num_chains(manual.num_chains()).seed(1).bart_machine(&x, &y)?;
println!("{}", again.predict(&x)? == manual.predict(&x)?);
```
<!-- output -->
<!-- R: 1646 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1646 -->
```java
BartModel again = Bart.bartMachine(x, Response.numeric(y), longChains.toBuilder().numSamples(manual.numDraws()).numChains(manual.numChains()).build(), run);
System.out.println(Arrays.equals(again.predict(x), manual.predict(x)));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1646 -->
```csharp
BartModel again = Bart.BartMachine(x, y, longChains with { NumSamples = manual.NumDraws, NumChains = manual.NumChains }, threads);
Console.WriteLine(again.Predict(x).SequenceEqual(manual.Predict(x)));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1646 -->
```php
$again = Bart::bartMachine($x, $y, $longChains->with(numSamples: $manual->numDraws, numChains: $manual->numChains()), $threads);
var_dump($again->predict($x) === $manual->predict($x));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, AgainModel} = bartmachine:bart_machine(X, Y, Options(1, ManualChains, #{num_samples => ManualSamples, thin => 100})),
{{ok, OfAgain}, {ok, OfManual}} = {bartmachine:predict(AgainModel, X), bartmachine:predict(Manual, X)},
io:format("~p~n", [OfAgain =:= OfManual]).
```
<!-- output -->
<!-- R: 1646 -->

<!-- end only -->
<!-- only ruby -->
```ruby
again = BartMachine.bart_machine(x, y, num_samples: manual.num_samples, thin: 100, num_chains: manual.num_chains, seed: 1, num_threads: THREADS)
same = again.predict(x) == manual.predict(x)
check(1646, same: same)
p same
```

<!-- end only -->
<!-- only javascript -->
```js
const again = await bm.bartMachine(X, y, { numSamples: manual.numSamples, thin: 100, numChains: manual.samplerRecord().numChains, seed: 1 });
const ofAgain = await again.predict(X), ofManual = await manual.predict(X);
const sameModel = ofAgain.every((v, i) => v === ofManual[i]);
check(1646, { same: sameModel });
console.log(sameModel);
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1646 -->
```swift
var shorter = longChains
(shorter.numSamples, shorter.numChains) = (manual.numDraws, manual.numChains)
let again = try Bart.bartMachine(x, .numeric(y), options: shorter, run: run)
print(try again.predict(x) == manual.predict(x))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
again = bm.bart_machine(X, y, num_samples=manual.num_samples, thin=100, num_chains=manual.num_chains, seed=1)
same = np.array_equal(again.predict(X), manual.predict(X))
check(1646, same=same)
same
```
<!-- R: 1646 -->

<!-- end only -->
<!-- only matlab -->
```matlab
again = bartmachine.bartMachine(X, y, 'NumSamples', manual.NumSamples, 'Thin', 100, 'NumChains', manual.NumChains, 'Seed', 1);
same = isequal(predict(again, X), predict(manual, X));
fprintf('the same predictions: %d\n', same);
check(1646, 'same', same);
```
<!-- R: 1646 -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore manual
predict yhat_manual
local shorter num_samples(`e(num_samples)') thin(100) num_chains(`e(num_chains)') seed(1)
quietly bart_machine log_price `predictors', `shorter' threads(`threads') name(again) nolog
predict yhat_again
count if yhat_again != yhat_manual
```
<!-- R: 1646 -->

<!-- end only -->
Four more things are good to know:

- A model can be saved when {{bart_machine_wait}} has returned it, not while it is built. The chains end with the program.
- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters and the models of *Models built on the fits*. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the final model, and the propensity scores before the effects.
- Only {{cross_validate_all}} cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.

<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Credible intervals and prediction intervals
<!-- end only -->

<!-- only swift -->
### Credible intervals and prediction intervals

<!-- end only -->
If we believe the priors and the model, the posterior draws give the approximate posterior distribution of $f(\mathbf{x})$, and their quantiles are
*credible intervals* for the conditional expectation of $y$. *Prediction intervals* for a new response add the noise: given a posterior sample, a new
response is normal around its prediction with that sample's $\sigma^2$, so the posterior predictive distribution is a mixture of as many normal
distributions as there are samples, and the interval has its quantiles as ends. For the 100th automobile:
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
estimates restore cv
predict ci_lo ci_hi in 100, credible
list ci_lo ci_hi in 100
```
<!-- end only -->
<!-- only matlab -->
```matlab
ci = calcCredibleIntervals(bart_machine_cv, rowsOf(X, 100), 'ConfLevel', 0.95);
pi_ = calcPredictionIntervals(bart_machine_cv, rowsOf(X, 100), 'ConfLevel', 0.95);
fprintf('credible interval   %.2f %.2f\nprediction interval %.2f %.2f\n', ci, pi_);
check(1690, 'ci', ci); check(1698, 'pi', pi_);
```
<!-- end only -->
<!-- only python -->
```python
check(1690, ci=bart_machine_cv.calc_credible_intervals(X.iloc[[99]], conf_level=0.95))
check(1698, pi=bart_machine_cv.calc_prediction_intervals(X.iloc[[99]], conf_level=0.95))
print(bart_machine_cv.calc_credible_intervals(X.iloc[[99]], conf_level=0.95).round(2))
print(bart_machine_cv.calc_prediction_intervals(X.iloc[[99]], conf_level=0.95).round(2))
```
<!-- end only -->
<!-- only javascript -->
```js
const row100 = rows(X, [99]);
const ci100 = await bartMachineCv.calcCredibleIntervals(row100, { confLevel: 0.95 });
const pi100 = await bartMachineCv.calcPredictionIntervals(row100, { confLevel: 0.95 });
check(1690, { ci: ci100.row(0) });
check(1698, { pi: pi100.row(0) });
console.log(round(ci100.row(0), 2), round(pi100.row(0), 2));
```
<!-- end only -->
<!-- only ruby -->
```ruby
ci = bart_machine_cv.calc_credible_intervals(rows(x, [99]), conf_level: 0.95, num_threads: THREADS)
pi = bart_machine_cv.calc_prediction_intervals(rows(x, [99]), conf_level: 0.95, num_threads: THREADS)
check(1690, ci: ci)
check(1698, pi: pi)
p ci.map { |row| row.map { |v| v.round(2) } }
p pi.map { |row| row.map { |v| v.round(2) } }
```
<!-- end only -->
<!-- only erlang -->
```erlang
%% as R's format() prints a column: rounded to Digits decimals or, with significant, to so many significant digits, and every value with the
%% decimals that the value needing most of them needs; a matrix of intervals is printed a column at a time
Decimals = fun(V) -> S = Show(V), case string:split(S, ".") of [_, F] -> length(F); [_] -> 0 end end,
RColumn = fun(Values, Digits, How) ->
    Rounded = [case How of
                   significant -> list_to_float(float_to_list(float(V), [{scientific, Digits - 1}]));
                   decimals -> Round(V, Digits)
               end || V <- Values],
    D = lists:max([Decimals(R) || R <- Rounded]),
    [Fixed(case How of significant -> V; decimals -> R end, D) || {V, R} <- lists:zip(Values, Rounded)]
end,
Ends = fun(Intervals, Digits) ->
    {Lower, Upper} = lists:unzip(Intervals),
    lists:join("\n", [[L, " ", U] || {L, U} <- lists:zip(RColumn(Lower, Digits, decimals), RColumn(Upper, Digits, decimals))])
end,
Row100 = Rows([100], X),
{ok, CI100} = bartmachine:calc_credible_intervals(CVModel, Row100, #{conf_level => 0.95}),
io:format("~s~n", [Ends(CI100, 2)]).
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
// as R's format() prints a column: rounded to `digits` decimals or, with `significant`, to so many significant digits, and every value with the
// decimals that the value needing most of them needs
fn column(values: &[f64], digits: usize, significant: bool) -> Vec<String> {
    let rounded: Vec<f64> = values
        .iter()
        .map(|&v| if significant { format!("{v:.*e}", digits - 1).parse().unwrap() } else { round(v, digits) })
        .collect();
    let decimals = rounded.iter().map(|v| format!("{v}").split('.').nth(1).map_or(0, str::len)).max().unwrap_or(0);
    values.iter().zip(&rounded).map(|(v, r)| if significant { format!("{v:.decimals$}") } else { format!("{r:.decimals$}") }).collect()
}
// a matrix of intervals as R prints it, a column at a time
fn ends(intervals: &[Interval], digits: usize) -> String {
    let lower = column(&intervals.iter().map(|i| i.lower).collect::<Vec<_>>(), digits, false);
    let upper = column(&intervals.iter().map(|i| i.upper).collect::<Vec<_>>(), digits, false);
    lower.iter().zip(&upper).map(|(l, u)| format!("{l} {u}")).collect::<Vec<_>>().join("\n")
}
```

```rust
let row_100 = automobile.rows(&complete[99..100]).without(&["log_price"]).table()?;
println!("{}", ends(&bart_machine_cv.model.calc_credible_intervals(&row_100, 0.95)?, 2));
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
// RColumn formats a column as R's format() does: rounded to digits decimals or, if significant, to so many significant digits, and every value
// with the decimals that the value needing most of them needs.
func RColumn(values []float64, digits int, significant bool) []string {
	rounded := make([]float64, len(values))
	decimals := 0
	for i, v := range values {
		if significant {
			rounded[i], _ = strconv.ParseFloat(strconv.FormatFloat(v, 'e', digits-1, 64), 64)
		} else {
			rounded[i] = Round(v, digits)
		}
		if _, fraction, found := strings.Cut(strconv.FormatFloat(rounded[i], 'f', -1, 64), "."); found {
			decimals = max(decimals, len(fraction))
		}
	}
	out := make([]string, len(values))
	for i, v := range values {
		if !significant {
			v = rounded[i]
		}
		out[i] = strconv.FormatFloat(v, 'f', decimals, 64)
	}
	return out
}

// Ends writes intervals as R prints their matrix, a column at a time.
func Ends(intervals []bartmachine.Interval, digits int) string {
	lower, upper := make([]float64, len(intervals)), make([]float64, len(intervals))
	for k, i := range intervals {
		lower[k], upper[k] = i.Lower, i.Upper
	}
	l, u := RColumn(lower, digits, false), RColumn(upper, digits, false)
	rows := make([]string, len(intervals))
	for k := range rows {
		rows[k] = l[k] + " " + u[k]
	}
	return strings.Join(rows, "\n")
}
```
<!-- end only -->
<!-- only go javascript swift matlab -->

<!-- end only -->
<!-- only matlab -->
<!-- R: 1690 1698 -->
<!-- end only -->
<!-- only go -->
```go
row100 := automobile.Rows(complete[99:100]).Without("log_price").Table()
fmt.Println(Ends(Must(bartMachineCV.Model.CalcCredibleIntervals(ctx, row100, 0.95)), 2))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
<!-- R: 1690 -->
<!-- end only -->
<!-- only swift -->
```swift
let row100 = try xFrame.rows([99]).table()
let credible = try bartMachineCv.calcCredibleIntervals(row100, confLevel: 0.95)
print("ci_lower ci_upper\n\(Report.round(credible.lower[0], 2)) \(Report.round(credible.upper[0], 2))")
```
<!-- end only -->
<!-- only php -->
```php
$row100 = $xFrame->selectRows([99])->table();
$credible = $bartMachineCv->calcCredibleIntervals($row100, 0.95);
echo "ci_lower ci_upper\n", Report::round($credible->lower[0], 2), ' ', Report::round($credible->upper[0], 2), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartData row100 = xFrame.SelectRows(99).Table();
Intervals credible = bartMachineCv.CalcCredibleIntervals(row100, 0.95);
Console.WriteLine($"ci_lower ci_upper\n{Report.Round(credible.Lower[0], 2)} {Report.Round(credible.Upper[0], 2)}");
```
<!-- end only -->
<!-- only java -->
```java
DataTable row100 = xFrame.rows(99).table();
Intervals credible = bartMachineCv.calcCredibleIntervals(row100, 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(credible.lower()[0], 2) + " " + Report.round(credible.upper()[0], 2));
```
<!-- end only -->
<!-- only go rust erlang ruby python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
predict pi_lo pi_hi in 100, prediction
list pi_lo pi_hi in 100
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, PI100} = bartmachine:calc_prediction_intervals(CVModel, Row100, #{conf_level => 0.95}),
io:format("~s~n", [Ends(PI100, 2)]).
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only rust -->
```rust
println!("{}", ends(&bart_machine_cv.model.calc_prediction_intervals(&row_100, 0.95, None)?, 2));
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(Ends(Must(bartMachineCV.Model.CalcPredictionIntervals(ctx, row100, 0.95, 0)), 2))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift stata -->
<!-- R: 1698 -->
<!-- end only -->
<!-- only swift -->
```swift
let prediction = try bartMachineCv.calcPredictionIntervals(row100, confLevel: 0.95)
print("pi_lower pi_upper\n\(Report.round(prediction.lower[0], 2)) \(Report.round(prediction.upper[0], 2))")
```
<!-- end only -->
<!-- only php -->
```php
$prediction = $bartMachineCv->calcPredictionIntervals($row100, 0.95);
echo "pi_lower pi_upper\n", Report::round($prediction->lower[0], 2), ' ', Report::round($prediction->upper[0], 2), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Intervals prediction = bartMachineCv.CalcPredictionIntervals(row100, 0.95);
Console.WriteLine($"pi_lower pi_upper\n{Report.Round(prediction.Lower[0], 2)} {Report.Round(prediction.Upper[0], 2)}");
```
<!-- end only -->
<!-- only java -->
```java
Intervals prediction = bartMachineCv.calcPredictionIntervals(row100, 0.95);
System.out.println("pi_lower pi_upper\n" + Report.round(prediction.lower()[0], 2) + " " + Report.round(prediction.upper()[0], 2));
```
<!-- end only -->
<!-- only go rust erlang stata -->

<!-- end only -->
<!-- only stata -->
The prediction interval is wider, as it has the noise too. The {{lang}} package does not give the posterior draws of $f(\mathbf{x})$ themselves;
[`bartmachine_draws`](help:bartmachine_draws) writes those of $\sigma^2$ and of the numbers of splits.
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift stata -->

<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
The prediction interval is wider, as it has the noise too. {{posterior}} returns the draws themselves, a {{go rust java csharp php swift: row}}
{{erlang: list}} per row of the {{go rust java csharp php swift: data and a column per draw,}} {{erlang: data,}} from which any posterior summary can
be computed.
<!-- end only -->
<!-- only ruby javascript python matlab -->
Both return {{ruby: an Array}} {{javascript: a `Matrix`}} {{python matlab: a matrix}} with a row per {{ruby javascript: observation}} {{python matlab: row of the data}} and its lower and upper ends. The prediction interval is wider, as it has the noise too. {{posterior}} returns the draws themselves, a
row per row of the data and a column per draw, from which any posterior summary can be computed.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
How often do the intervals contain their target? When $f$ is known this can be checked: a credible interval should be compared with the true
$f(\mathbf{x})$, a prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and
10,000 new observations (drawn by R with {{go rust java csharp php erlang ruby javascript swift matlab stata: `set.seed(13)`):}} {{python: `set.seed(13)`, read from its file):}}

<!-- only stata -->
```stata
import delimited using "`data'/friedman_intervals_test.csv", clear
estimates restore fr
predict ci_lo ci_hi, credible
generate covered = ci_lo <= f & f <= ci_hi
summarize covered
```
<!-- end only -->
<!-- only matlab -->
```matlab
testData = readCsv(fullfile(DATA, 'friedman_intervals_test.csv'));
[X_test, y_test] = withoutField(testData, 'y');
[X_test, f_test] = withoutField(X_test, 'f');
ci = calcCredibleIntervals(bart_machine_fr, X_test);
pred = calcPredictionIntervals(bart_machine_fr, X_test);
coverage = [mean(ci(:, 1) <= f_test & f_test <= ci(:, 2)), mean(pred(:, 1) <= y_test & y_test <= pred(:, 2))];
fprintf('credible intervals that contain f(x): %.4f\nprediction intervals that contain y: %.4f\n', coverage);
check(1736, 'coverage', coverage(1)); check(1743, 'coverage', coverage(2));
```
<!-- end only -->
<!-- only python -->
```python
test = pd.read_csv(DATA / "friedman_intervals_test.csv")
y_test, f_test = test["y"].to_numpy(), test["f"].to_numpy()
X_test = test.drop(columns=["y", "f"])
ci = bart_machine_fr.calc_credible_intervals(X_test)
print(np.mean((ci[:, 0] <= f_test) & (f_test <= ci[:, 1])))
pred = bart_machine_fr.calc_prediction_intervals(X_test)
print(np.mean((pred[:, 0] <= y_test) & (y_test <= pred[:, 1])))
check(1736, coverage=np.mean((ci[:, 0] <= f_test) & (f_test <= ci[:, 1])))
check(1743, coverage=np.mean((pred[:, 0] <= y_test) & (y_test <= pred[:, 1])))
```
<!-- end only -->
<!-- only javascript -->
```js
const test = readCsv(`${DATA}/friedman_intervals_test.csv`);
const yTest = test.y, fTest = test.f, XTest = without(test, "y", "f");
const covered = (ends, v) => mean(v.map((x, i) => Number(ends.get(i, 0) <= x && x <= ends.get(i, 1))));
const coverageCi = covered(await bartMachineFr.calcCredibleIntervals(XTest), fTest);
const coveragePi = covered(await bartMachineFr.calcPredictionIntervals(XTest), yTest);
check(1736, { coverage: coverageCi });
check(1743, { coverage: coveragePi });
console.log(coverageCi, coveragePi);
const first500 = rows(XTest, range(0, 500));
await (await bm.plots.plotYVsYhat(bartMachineFr, first500, fTest.slice(0, 500), { intervals: "credible", inSample: false })).save("images/y_vs_yhat_credible.png");
await (await bm.plots.plotYVsYhat(bartMachineFr, first500, yTest.slice(0, 500), { intervals: "prediction", inSample: false })).save("images/y_vs_yhat_prediction.png");
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
IntervalsTest = ReadCSV(filename:join(Data, "friedman_intervals_test.csv")),
XTest = Without([<<"y">>, <<"f">>], IntervalsTest),
FTest = Column(<<"f">>, IntervalsTest),
YTest = Column(<<"y">>, IntervalsTest),
Covered = fun(Intervals, V) -> length([ok || {{L, U}, A} <- lists:zip(Intervals, V), L =< A, A =< U]) / length(V) end,
{ok, CI} = bartmachine:calc_credible_intervals(BartMachineFr, XTest),
io:format("~s~n", [Show(Covered(CI, FTest))]).
```
<!-- end only -->
<!-- only rust -->
```rust
let test = read_csv(&data.join("friedman_intervals_test.csv"));
let (x_test, f_test, y_test) = (test.without(&["y", "f"]).table()?, test.numbers("f"), test.numbers("y"));
let ci = bart_machine_fr.calc_credible_intervals(&x_test, 0.95)?;
let covered = |intervals: &[Interval], v: &[f64]| intervals.iter().zip(v).filter(|(i, &v)| i.lower <= v && v <= i.upper).count() as f64 / 10000.0;
println!("{}", covered(&ci, &f_test));
```
<!-- end only -->
<!-- only go -->
```go
test := ReadCSV(filepath.Join(data, "friedman_intervals_test.csv"))
xTest, fTest, yTest := test.Without("y", "f").Table(), test.Column("f").Numbers, test.Column("y").Numbers
covered := func(intervals []bartmachine.Interval, v []float64) float64 {
	n := 0
	for i, interval := range intervals {
		if interval.Lower <= v[i] && v[i] <= interval.Upper {
			n++
		}
	}
	return float64(n) / float64(len(v))
}
ci := Must(bartMachineFr.CalcCredibleIntervals(ctx, xTest, 0.95))
fmt.Println(covered(ci, fTest))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
<!-- R: 1736 -->
<!-- end only -->
<!-- only swift -->
```swift
let test = try Frame.read(data.appendingPathComponent("friedman_intervals_test.csv"))
let xTest = try test.without("y", "f").table()
let fTest = test.numbers("f"), yTest = test.numbers("y")
let ci = try bartMachineFr.calcCredibleIntervals(xTest, confLevel: 0.95)
print(Double(fTest.indices.filter { ci.lower[$0] <= fTest[$0] && fTest[$0] <= ci.upper[$0] }.count) / Double(fTest.count))
```
<!-- end only -->
<!-- only php -->
```php
$test = Frame::read("$data/friedman_intervals_test.csv");
$xTest = $test->without('y', 'f')->table();
$fTest = $test->numbers('f');
$yTest = $test->numbers('y');
$ci = $bartMachineFr->calcCredibleIntervals($xTest, 0.95);
$covered = count(array_filter(array_keys($fTest), static fn (int $i): bool => $ci->lower[$i] <= $fTest[$i] && $fTest[$i] <= $ci->upper[$i]));
echo $covered / count($fTest), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame test = Frame.Read(Path.Combine(data, "friedman_intervals_test.csv"));
BartData xTest = test.Without("y", "f").Table();
double[] fTest = test.Numbers("f"), yTest = test.Numbers("y");
Intervals ci = bartMachineFr.CalcCredibleIntervals(xTest, 0.95);
Console.WriteLine((double)Enumerable.Range(0, fTest.Length).Count(i => ci.Lower[i] <= fTest[i] && fTest[i] <= ci.Upper[i]) / fTest.Length);
```
<!-- end only -->
<!-- only java -->
```java
Frame test = Frame.read(data.resolve("friedman_intervals_test.csv"));
DataTable xTest = test.without("y", "f").table();
double[] fTest = test.numbers("f"), yTest = test.numbers("y");
Intervals ci = bartMachineFr.calcCredibleIntervals(xTest, 0.95);
long fCovered = IntStream.range(0, fTest.length).filter(i -> ci.lower()[i] <= fTest[i] && fTest[i] <= ci.upper()[i]).count();
System.out.println((double) fCovered / fTest.length);
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
predict pi_lo pi_hi, prediction
generate covered_y = pi_lo <= y & y <= pi_hi
summarize covered_y
```
<!-- end only -->
<!-- only matlab -->
<!-- R: 1736 1743 -->
<!-- end only -->
<!-- only python -->
```python
import matplotlib.pyplot as plt
fig, axes = plt.subplots(1, 2, figsize=(12, 5.5))
bart_machine_fr.plot_y_vs_yhat(X_test.iloc[:500], f_test[:500], intervals="credible", in_sample=False, ax=axes[0])
bart_machine_fr.plot_y_vs_yhat(X_test.iloc[:500], y_test[:500], intervals="prediction", in_sample=False, ax=axes[1])
axes[0].set_xlabel("True f(x)"); axes[1].set_xlabel("Actual y");
```
<!-- end only -->
<!-- only javascript -->
![Credible intervals against the true f(x)](images/y_vs_yhat_credible.png) ![Prediction intervals against the
response](images/y_vs_yhat_prediction.png)
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Pred} = bartmachine:calc_prediction_intervals(BartMachineFr, XTest),
io:format("~s~n", [Show(Covered(Pred, YTest))]).
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php javascript swift python matlab -->

<!-- end only -->
<!-- only rust -->
```rust
let pred = bart_machine_fr.calc_prediction_intervals(&x_test, 0.95, None)?;
println!("{}", covered(&pred, &y_test));
```
<!-- end only -->
<!-- only go -->
```go
pred := Must(bartMachineFr.CalcPredictionIntervals(ctx, xTest, 0.95, 0))
fmt.Println(covered(pred, yTest))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift stata -->
<!-- R: 1743 -->
<!-- end only -->
<!-- only swift -->
```swift
let pred = try bartMachineFr.calcPredictionIntervals(xTest, confLevel: 0.95)
print(Double(yTest.indices.filter { pred.lower[$0] <= yTest[$0] && yTest[$0] <= pred.upper[$0] }.count) / Double(yTest.count))
```
<!-- end only -->
<!-- only php -->
```php
$pred = $bartMachineFr->calcPredictionIntervals($xTest, 0.95);
$covered = count(array_filter(array_keys($yTest), static fn (int $i): bool => $pred->lower[$i] <= $yTest[$i] && $yTest[$i] <= $pred->upper[$i]));
echo $covered / count($yTest), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Intervals pred = bartMachineFr.CalcPredictionIntervals(xTest, 0.95);
Console.WriteLine((double)Enumerable.Range(0, yTest.Length).Count(i => pred.Lower[i] <= yTest[i] && yTest[i] <= pred.Upper[i]) / yTest.Length);
```
<!-- end only -->
<!-- only java -->
```java
Intervals pred = bartMachineFr.calcPredictionIntervals(xTest, 0.95);
long yCovered = IntStream.range(0, yTest.length).filter(i -> pred.lower()[i] <= yTest[i] && yTest[i] <= pred.upper()[i]).count();
System.out.println((double) yCovered / yTest.length);
```
<!-- end only -->
<!-- only go rust erlang stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
The 95% credible intervals contain the true $f(\mathbf{x})$ for 97.33% of the new observations, and the 95% prediction intervals contain the new
response for 97.05%. The plots show the first 500 of them, against {{stata: $y$ and against}} the true {{go rust java csharp php erlang ruby swift
matlab: $f(\mathbf{x})$ and against $y$; a blue dot is a value inside its interval, a red cross one outside:}} {{javascript python: $f(\mathbf{x})$
and against $y$; a blue dot is a value inside its interval, a red cross one outside.}} {{stata: $f(\mathbf{x})$:}}

<!-- only stata -->
```stata
plot_y_vs_yhat in 1/500, intervals(prediction) outofsample
preserve
replace y = f
plot_y_vs_yhat in 1/500, intervals(credible) outofsample
restore
```
<!-- R: 1750 -->
<!-- end only -->
<!-- only matlab -->
```matlab
plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), f_test(1:500), 'Intervals', 'credible', 'InSample', false);
plotYVsYhat(bart_machine_fr, rowsOf(X_test, 1:500), y_test(1:500), 'Intervals', 'prediction', 'InSample', false);
```
<!-- end only -->
<!-- only swift -->
```swift
let xShown = try test.without("y", "f").rows(Array(0..<500)).table()
let yHatShown = try bartMachineFr.predict(xShown)
try Report.save(try Plots.plotYVsYhat(y: Array(fTest[..<500]), yHat: yHatShown, ends: try bartMachineFr.calcCredibleIntervals(xShown, confLevel: 0.95),
                                  intervals: .credible, confLevel: 0.95, inSample: false), "y_vs_yhat_credible.png", 600, 500)
try Report.save(try Plots.plotYVsYhat(y: Array(yTest[..<500]), yHat: yHatShown, ends: try bartMachineFr.calcPredictionIntervals(xShown, confLevel: 0.95),
                                  intervals: .prediction, confLevel: 0.95, inSample: false), "y_vs_yhat_prediction.png", 600, 500)
```
<!-- end only -->
<!-- only ruby -->
![Credible intervals for f(x), new observations](images/vignette_credible_intervals.png) ![Prediction intervals for y, new
observations](images/vignette_prediction_intervals.png)
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, YHatTest} = bartmachine:predict(BartMachineFr, XTest),
First500 = fun(L) -> lists:sublist(L, 500) end,
Save("y_vs_yhat_credible.png", bartmachine:plot_y_vs_yhat(First500(FTest), First500(YHatTest),
                                                          #{intervals => First500(CI), kind => credible, in_sample => false}), 800, 600),
Save("y_vs_yhat_prediction.png", bartmachine:plot_y_vs_yhat(First500(YTest), First500(YHatTest),
                                                            #{intervals => First500(Pred), kind => prediction, in_sample => false}), 800, 600).
```
<!-- end only -->
<!-- only php -->
```php
$xShown = $test->without('y', 'f')->selectRows(range(0, 499))->table();
$yHatShown = $bartMachineFr->predict($xShown);
Plots::plotYVsYhatOf(array_slice($fTest, 0, 500), $yHatShown, $bartMachineFr->calcCredibleIntervals($xShown, 0.95), Plots::CREDIBLE, 0.95, false)
    ->savePng("$figures/y_vs_yhat_credible.png", 600, 500);
Plots::plotYVsYhatOf(array_slice($yTest, 0, 500), $yHatShown, $bartMachineFr->calcPredictionIntervals($xShown, 0.95), Plots::PREDICTION, 0.95, false)
    ->savePng("$figures/y_vs_yhat_prediction.png", 600, 500);
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartData xShown = test.Without("y", "f").SelectRows(0..500).Table();
double[] fShown = fTest[..500], yShown = yTest[..500], yHatShown = bartMachineFr.Predict(xShown);
Plots.PlotYVsYhat(fShown, yHatShown, bartMachineFr.CalcCredibleIntervals(xShown, 0.95), IntervalKind.Credible, 0.95, inSample: false)
    .SavePng(Path.Combine(figures, "y_vs_yhat_credible.png"), 600, 500);
Plots.PlotYVsYhat(yShown, yHatShown, bartMachineFr.CalcPredictionIntervals(xShown, 0.95), IntervalKind.Prediction, 0.95, inSample: false)
    .SavePng(Path.Combine(figures, "y_vs_yhat_prediction.png"), 600, 500);
```
<!-- end only -->
<!-- only java -->
```java
DataTable xShown = test.without("y", "f").rows(0, 500).table();
double[] fShown = Arrays.copyOf(fTest, 500), yShown = Arrays.copyOf(yTest, 500), yHatShown = bartMachineFr.predict(xShown);
Plots.plotYVsYhat(fShown, yHatShown, bartMachineFr.calcCredibleIntervals(xShown, 0.95), Plots.IntervalKind.CREDIBLE, 0.95, false)
        .savePng(figures.resolve("y_vs_yhat_credible.png"), 600, 500);
Plots.plotYVsYhat(yShown, yHatShown, bartMachineFr.calcPredictionIntervals(xShown, 0.95), Plots.IntervalKind.PREDICTION, 0.95, false)
        .savePng(figures.resolve("y_vs_yhat_prediction.png"), 600, 500);
```
<!-- end only -->
<!-- only rust -->
```rust
let y_hat_test = bart_machine_fr.predict(&x_test)?;
let credible = plot::plot_y_vs_yhat(&f_test[..500], &y_hat_test[..500], Some((&ci[..500], plot::Intervals::Credible)), 0.95, false)?;
std::fs::write("y_vs_yhat_credible.png", credible.png(800, 600, 1.0)?)?;
let prediction = plot::plot_y_vs_yhat(&y_test[..500], &y_hat_test[..500], Some((&pred[..500], plot::Intervals::Prediction)), 0.95, false)?;
std::fs::write("y_vs_yhat_prediction.png", prediction.png(800, 600, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
yHatTest := Must(bartMachineFr.Predict(ctx, xTest))
figure, err := bartmachine.PlotYVsYhat(fTest[:500], yHatTest[:500], ci[:500], bartmachine.CredibleIntervals, 0.95, false)
SavePNG("y_vs_yhat_credible.png", figure, err, 800, 600)
figure, err = bartmachine.PlotYVsYhat(yTest[:500], yHatTest[:500], pred[:500], bartmachine.PredictionIntervals, 0.95, false)
SavePNG("y_vs_yhat_prediction.png", figure, err, 800, 600)
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby swift matlab stata -->

<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
![Credible intervals against the true {{go rust erlang: f(x)](vignette/y_vs_yhat_credible.png)}} {{java csharp php: f(x)](vignette-figures/y_vs_yhat_credible.png)}} {{swift: f(x)](y_vs_yhat_credible.png)}} ![Prediction intervals against {{go rust erlang: y](vignette/y_vs_yhat_prediction.png)}} {{java csharp php: y](vignette-figures/y_vs_yhat_prediction.png)}} {{swift: y](y_vs_yhat_prediction.png)}}

<!-- end only -->
**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true $f(\mathbf{x})$ only 89% of the time for $n = 250$ and 85% for
$n = 1{,}000$; with four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this
{{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} one per
thread. Set {{num_chains}} or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

<!-- only swift -->
### Checking the predictions
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Checking the predictions
<!-- end only -->

The checks of *Assumption checking* ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings (and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. {{go rust java csharp php erlang ruby javascript swift python matlab: A model does not keep its training data, so the checks take them again. A result has R's tables, R's text, which is what it prints, and R's plot.}} {{stata: The checks are of the model in memory; they show R's tables, which are then in `r()`, and draw R's plots (`noplot` leaves them out).}}

<!-- only swift -->
#### Calibration
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Calibration
<!-- end only -->

If the predictive distribution is right, a central interval of *every* level contains the share of the responses that it states, not only the one of 95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0 and 1 (Gneiting, Balabdaoui and Raftery 2007). {{check_calibration}} computes the PIT of every row and tests its uniformity. For the cross-validated model of the automobile data:

<!-- only go -->
```go
checking := bartmachine.DefaultCalibrationOptions()
checking.Seed = bartmachine.Seed(1)
fmt.Println(Must(bartMachineCV.Model.CheckCalibration(ctx, x, checking)))
```
<!-- output -->
<!-- R: 1839 -->

<!-- end only -->
<!-- only rust -->
```rust
let checking = bartmachine::CalibrationOptions::new().seed(1);
println!("{}", bart_machine_cv.model.check_calibration(&x, &checking)?);
```
<!-- output -->
<!-- R: 1839 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1839 -->
```java
CheckOptions checking = CheckOptions.builder().seed(1).build();
System.out.print(bartMachineCv.checkCalibration(x, checking, run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1839 -->
```csharp
var checking = new CheckOptions { Seed = 1 };
Console.Write(bartMachineCv.CheckCalibration(x, checking, threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1839 -->
```php
echo $bartMachineCv->checkCalibration($x, seed: 1, numThreads: $threads);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, CVCalibration} = bartmachine:check_calibration(CVModel, X, #{seed => 1}),
ok = bartmachine:print(CVCalibration).
```
<!-- output -->
<!-- R: 1839 -->

<!-- end only -->
<!-- only ruby -->
```ruby
calibration = bart_machine_cv.check_calibration(x, seed: 1, plot: false, num_threads: THREADS)
check(1839, table: table_rows(calibration))
puts calibration
```

<!-- end only -->
<!-- only javascript -->
```js
const calibrationCv = await bartMachineCv.checkCalibration(X, { seed: 1, plot: false });
check(1839, { table: tableRows(calibrationCv) });
console.log(calibrationCv.text().trimEnd());
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1839 -->
```swift
print(try bartMachineCv.checkCalibration(training: x, seed: 1, run: run), terminator: "")
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
calibration = bart_machine_cv.check_calibration(X, seed=1, plot=False)
check(1839, table=table_rows(calibration))
print(calibration)
```
<!-- R: 1839 -->

<!-- end only -->
<!-- only matlab -->
```matlab
calibration = checkCalibration(bart_machine_cv, X, 'Seed', 1, 'Plot', false);
disp(calibration)
t = calibration.Table;
check(1839, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 1839 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 53.1%, 81.2% and 91.9% of the prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. {{bart_machine_count}} fits Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with `set.seed(1)` (in `data/counts.csv`), vary more than a Poisson distribution allows:

<!-- only go -->
```go
countData := ReadCSV(filepath.Join(data, "counts.csv"))
xCount, yCount := countData.Without("y").Table(), countData.Column("y").Numbers
// NumChains 0 and four threads, as R's default on four cores: four chains, and one chain in the models of the checks' folds
poisson := Must(bartmachine.BartMachineCount(ctx, xCount, yCount, options(1, 0, onFourThreads), nil))
overdispersed := bartmachine.DefaultWrapperOptions()
overdispersed.Family = bartmachine.NegativeBinomial
negativeBinomial := Must(bartmachine.BartMachineCount(ctx, xCount, yCount, options(1, 0, onFourThreads), overdispersed))
calibration := Must(poisson.CheckCalibration(ctx, xCount, checking))
fmt.Println(calibration)
SavePNG("calibration_poisson.png", calibration.Figure, nil, 800, 600)
SavePNG("calibration_negative_binomial.png", Must(negativeBinomial.CheckCalibration(ctx, xCount, checking)).Figure, nil, 800, 600)
```
<!-- output -->
<!-- R: 1860 -->

<!-- end only -->
<!-- only rust -->
```rust
let count_data = read_csv(&data.join("counts.csv"));
let (x_count, y_count) = (count_data.without(&["y"]).table()?, count_data.numbers("y"));
let count_options = options.clone().seed(1).num_threads(4);
let poisson = count_options.bart_machine_count(&x_count, &y_count, &bartmachine::WrapperOptions::new())?;
let overdispersed = bartmachine::WrapperOptions::new().family(bartmachine::CountFamily::NegativeBinomial);
let negative_binomial = count_options.bart_machine_count(&x_count, &y_count, &overdispersed)?;
let calibration = poisson.check_calibration(&x_count, &checking)?;
println!("{calibration}");
std::fs::write("calibration_poisson.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
let calibration = negative_binomial.check_calibration(&x_count, &checking)?;
std::fs::write("calibration_negative_binomial.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
```
<!-- output -->
<!-- R: 1860 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1860 -->
```java
Frame countData = Frame.read(data.resolve("counts.csv"));
DataTable xCount = countData.without("y").table();
BartOptions countFits = BartOptions.builder().seed(1).build();
WrapperModel poisson = Bart.bartMachineCount(xCount, countData.numbers("y"), countFits, WrapperOptions.defaults(), run);
WrapperModel negativeBinomial = Bart.bartMachineCount(xCount, countData.numbers("y"), countFits,
        WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).build(), run);
ModelCheck calibration = poisson.checkCalibration(xCount, checking, run);
System.out.print(calibration);
calibration.figure().savePng(figures.resolve("calibration_poisson.png"), 600, 450);
negativeBinomial.checkCalibration(xCount, checking, run).figure().savePng(figures.resolve("calibration_negative_binomial.png"), 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1860 -->
```csharp
Frame countData = Frame.Read(Path.Combine(data, "counts.csv"));
BartData xCount = countData.Without("y").Table();
var countFits = new BartOptions { Seed = 1 };
WrapperModel poisson = Bart.BartMachineCount(xCount, countData.Numbers("y"), countFits, numThreads: threads);
WrapperModel negativeBinomial = Bart.BartMachineCount(xCount, countData.Numbers("y"), countFits,
    new WrapperOptions { Family = CountFamily.NegativeBinomial }, threads);
ModelCheck calibration = poisson.CheckCalibration(xCount, checking, threads);
Console.Write(calibration);
calibration.Figure!.SavePng(Path.Combine(figures, "calibration_poisson.png"), 600, 450);
negativeBinomial.CheckCalibration(xCount, checking, threads).Figure!.SavePng(Path.Combine(figures, "calibration_negative_binomial.png"), 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1860 -->
```php
$countData = Frame::read("$data/counts.csv");
$xCount = $countData->without('y')->table();
$countFits = new Options(seed: 1);
$poisson = Bart::bartMachineCount($xCount, $countData->numbers('y'), $countFits, numThreads: $threads);
$negativeBinomial = Bart::bartMachineCount($xCount, $countData->numbers('y'), $countFits, new WrapperOptions(family: 'negative_binomial'), $threads);
$calibration = $poisson->checkCalibration($xCount, seed: 1, numThreads: $threads);
echo $calibration;
$calibration->figure->savePng("$figures/calibration_poisson.png", 600, 450);
$calibration = $negativeBinomial->checkCalibration($xCount, seed: 1, numThreads: $threads);
$calibration->figure->savePng("$figures/calibration_negative_binomial.png", 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
CountData = ReadCSV(filename:join(Data, "counts.csv")),
{XCount, YCount} = {Without([<<"y">>], CountData), Column(<<"y">>, CountData)},
{ok, Poisson} = bartmachine:bart_machine_count(XCount, YCount, Options(1, 0, #{num_threads => 4})),
{ok, NegativeBinomial} = bartmachine:bart_machine_count(XCount, YCount, Options(1, 0, #{num_threads => 4, family => negative_binomial})),
{ok, #{figure := PoissonPlot} = PoissonCalibration} = bartmachine:check_calibration(Poisson, XCount, #{seed => 1}),
{ok, #{figure := NegativeBinomialPlot}} = bartmachine:check_calibration(NegativeBinomial, XCount, #{seed => 1}),
ok = bartmachine:print(PoissonCalibration),
Save("calibration_poisson.png", {ok, PoissonPlot}, 800, 600),
Save("calibration_negative_binomial.png", {ok, NegativeBinomialPlot}, 800, 600).
```
<!-- output -->
<!-- R: 1860 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const countData = readCsv(`${DATA}/counts.csv`);
const XCount = without(countData, "y"), yCount = countData.y;
const poisson = await bm.bartMachineCount(XCount, yCount, { seed: 1, numThreads: 4 });
const negativeBinomial = await bm.bartMachineCount(XCount, yCount, { family: "negative_binomial", seed: 1, numThreads: 4 });
const calibrationPoisson = await poisson.checkCalibration(XCount, { seed: 1 });
const calibrationNegativeBinomial = await negativeBinomial.checkCalibration(XCount, { seed: 1 });
check(1860, { table: tableRows(calibrationPoisson) });
console.log(calibrationPoisson.text().trimEnd());
await calibrationPoisson.figure.save("images/calibration_poisson.png", { width: 800, height: 600 });
await calibrationNegativeBinomial.figure.save("images/calibration_negative_binomial.png", { width: 800, height: 600 });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1860 -->
```swift
let countData = try Frame.read(data.appendingPathComponent("counts.csv"))
let xCount = try countData.without("y").table(), yCount = countData.numbers("y")
let poisson = try Bart.bartMachineCount(xCount, y: yCount, options: perThread, run: run)
var overdispersed = WrapperOptions()
overdispersed.family = .negativeBinomial
let negativeBinomial = try Bart.bartMachineCount(xCount, y: yCount, options: perThread, wrapperOptions: overdispersed, run: run)
let poissonCalibration = try poisson.checkCalibration(training: xCount, seed: 1, run: run)
print(poissonCalibration, terminator: "")
try Report.save(poissonCalibration.figure!, "calibration_poisson.png", 800, 600)
try Report.save(try negativeBinomial.checkCalibration(training: xCount, seed: 1, run: run).figure!, "calibration_negative_binomial.png", 800, 600)
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
count_data = pd.read_csv(DATA / "counts.csv")
X_count, y_count = count_data[["x1", "x2"]], count_data["y"]
poisson = bm.bart_machine_count(X_count, y_count, seed=1, num_threads=4)
negative_binomial = bm.bart_machine_count(X_count, y_count, family="negative_binomial", seed=1, num_threads=4)
calibration = poisson.check_calibration(X_count, seed=1)   # draws the first figure
check(1860, table=table_rows(calibration))
print(calibration)
negative_binomial.check_calibration(X_count, seed=1);      # the second
```
<!-- R: 1860 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[X_count, y_count] = withoutField(readCsv(fullfile(DATA, 'counts.csv')), 'y');
poisson = bartmachine.bartMachineCount(X_count, y_count, 'Seed', 1, 'NumThreads', 4);
negativeBinomial = bartmachine.bartMachineCount(X_count, y_count, 'Family', 'negative_binomial', 'Seed', 1, 'NumThreads', 4);
calibration = checkCalibration(poisson, X_count, 'Seed', 1);
disp(calibration)
t = calibration.Table;
check(1860, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
checkCalibration(negativeBinomial, X_count, 'Seed', 1);
```
<!-- R: 1860 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has $p = 0.90$, and the 95% intervals contain 94%.

<!-- only go rust erlang -->
![Calibration of the Poisson model](vignette/calibration_poisson.png) ![Calibration of the negative binomial model](vignette/calibration_negative_binomial.png)

<!-- end only -->
<!-- only java csharp php -->
![Calibration of the Poisson model](vignette-figures/calibration_poisson.png) ![Calibration of the negative binomial model](vignette-figures/calibration_negative_binomial.png)

<!-- end only -->
<!-- only swift -->
![Calibration of the Poisson model](calibration_poisson.png) ![Calibration of the negative binomial model](calibration_negative_binomial.png)

<!-- end only -->
<!-- only javascript -->
![Calibration of the Poisson model](images/calibration_poisson.png) ![Calibration of the negative binomial model](images/calibration_negative_binomial.png)

<!-- end only -->
<!-- only ruby -->
![Calibration of the Poisson model](images/vignette_calibration_poisson.png) ![Calibration of the negative binomial model](images/vignette_calibration_negative_binomial.png)

<!-- end only -->
In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should follow the dashed line. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a model with one $\sigma^2$ are when the noise changes with a predictor; the tests of *Constant variance* look for that. In a small simulation in R (60 data sets of 300 rows per model; `calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5% level and found overdispersed counts always.

<!-- only swift -->
#### Simulated against observed responses
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Simulated against observed responses
<!-- end only -->

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, {{check_posterior_predictive}} gives:

<!-- only go -->
```go
simulating := bartmachine.DefaultPosteriorPredictiveOptions()
simulating.Seed = bartmachine.Seed(1)
fmt.Println(Must(poisson.CheckPosteriorPredictive(ctx, xCount, simulating)))
```
<!-- output -->
<!-- R: 1918 -->

<!-- end only -->
<!-- only rust -->
```rust
println!("{}", poisson.check_posterior_predictive(&x_count, &bartmachine::PosteriorPredictiveOptions::new().seed(1))?);
```
<!-- output -->
<!-- R: 1918 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1918 -->
```java
System.out.print(poisson.checkPosteriorPredictive(xCount, checking, run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1918 -->
```csharp
Console.Write(poisson.CheckPosteriorPredictive(xCount, checking, threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1918 -->
```php
echo $poisson->checkPosteriorPredictive($xCount, seed: 1, numThreads: $threads);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, PoissonPredictive} = bartmachine:check_posterior_predictive(Poisson, XCount, #{seed => 1}),
ok = bartmachine:print(PoissonPredictive).
```
<!-- output -->
<!-- R: 1918 -->

<!-- end only -->
<!-- only ruby -->
```ruby
predictive = poisson.check_posterior_predictive(x_count, seed: 1, plot: false, num_threads: THREADS)
check(1918, table: predictive.table.values_at("observed", "mean", "lower", "upper", "p_value", "num_draws").transpose)
puts predictive
```

<!-- end only -->
<!-- only javascript -->
```js
const predictive = await poisson.checkPosteriorPredictive(XCount, { seed: 1, plot: false });
check(1918, { table: predictive.table.flatMap((t) => [t.observed, t.mean, t.lower, t.upper, t.p_value, t.num_draws]) });
console.log(predictive.text().trimEnd());
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1918 -->
```swift
print(try poisson.checkPosteriorPredictive(training: xCount, seed: 1, run: run), terminator: "")
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
predictive = poisson.check_posterior_predictive(X_count, seed=1, plot=False)
check(1918, table=pd.DataFrame(predictive.table)[["observed", "mean", "lower", "upper", "p_value", "num_draws"]].to_numpy())
print(predictive)
```
<!-- R: 1918 -->

<!-- end only -->
<!-- only matlab -->
```matlab
predictive = checkPosteriorPredictive(poisson, X_count, 'Seed', 1, 'Plot', false);
disp(predictive)
t = predictive.Table;
check(1918, 'table', [t.observed, t.mean, t.lower, t.upper, t.p_value, t.num_draws]');
```
<!-- R: 1918 -->

<!-- end only -->
<!-- only stata -->
```stata
check_posterior_predictive, seed(1) threads(`threads') noplot nolog
```
<!-- R: 1918 -->

<!-- end only -->
The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics (smallest $p$-value 0.79). {{statistics}} takes other {{go rust java csharp php erlang ruby javascript swift python matlab: choices, also a function of yours.}} {{stata: choices.}} By default the simulated responses are in sample, since out-of-fold ones, which need {{k_folds}} fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, {{log_predictive_density}} adds up the logarithms of the densities that the models of the other folds give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

<!-- only go -->
```go
comparing := bartmachine.DefaultLogPredictiveDensityOptions()
comparing.Seed = bartmachine.Seed(1)
poissonDensity := Must(poisson.LogPredictiveDensity(ctx, xCount, comparing)).Table
negativeBinomialDensity := Must(negativeBinomial.LogPredictiveDensity(ctx, xCount, comparing)).Table
logDensity := columnOfTests([]float64{poissonDensity.LogDensity[0], negativeBinomialDensity.LogDensity[0]})
densitySE := columnOfTests([]float64{poissonDensity.SE[0], negativeBinomialDensity.SE[0]})
meanDensity := columnOfTests([]float64{poissonDensity.Mean[0], negativeBinomialDensity.Mean[0]})
fmt.Printf("%17s %11s %8s %9s %3s\n", "", "log_density", "se", "mean", "n")
for i, name := range []string{"poisson", "negative_binomial"} {
	fmt.Printf("%17s %11s %8s %9s %3d\n", name, logDensity[i], densitySE[i], meanDensity[i], poissonDensity.N[0])
}
```
<!-- output -->
<!-- R: 1938 -->

<!-- end only -->
<!-- only rust -->
```rust
let comparing = bartmachine::LogPredictiveDensityOptions::new().seed(1);
let densities = [poisson.log_predictive_density(&x_count, &comparing)?.table, negative_binomial.log_predictive_density(&x_count, &comparing)?.table];
let log_density = test_column(&densities.each_ref().map(|d| d.log_density[0]));
let se = test_column(&densities.each_ref().map(|d| d.se[0]));
let mean = test_column(&densities.each_ref().map(|d| d.mean[0]));
println!("{:>17} {:>11} {:>8} {:>9} {:>3}", "", "log_density", "se", "mean", "n");
for (i, name) in ["poisson", "negative_binomial"].iter().enumerate() {
    println!("{name:>17} {:>11} {:>8} {:>9} {:>3}", log_density[i], se[i], mean[i], densities[i].n[0]);
}
```
<!-- output -->
<!-- R: 1938 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1938 -->
```java
List<CheckTable> densities = Stream.of(poisson, negativeBinomial).map(m -> m.logPredictiveDensity(xCount, checking, run).table()).toList();
List<String> logDensity = Tests.column(densities.stream().mapToDouble(t -> t.numbers("log_density")[0]));
List<String> densitySe = Tests.column(densities.stream().mapToDouble(t -> t.numbers("se")[0]));
List<String> meanDensity = Tests.column(densities.stream().mapToDouble(t -> t.numbers("mean")[0]));
System.out.printf("%17s %11s %8s %9s %3s%n", "", "log_density", "se", "mean", "n");
for (int i = 0; i < 2; i++) {
    System.out.printf("%17s %11s %8s %9s %3.0f%n", List.of("poisson", "negative_binomial").get(i), logDensity.get(i), densitySe.get(i), meanDensity.get(i),
            densities.get(i).numbers("n")[0]);
}
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1938 -->
```csharp
Console.WriteLine($"{"",17} {"log_density",11} {"se",8} {"mean",9} {"n",3}");
foreach ((string family, WrapperModel countModel) in new[] { ("poisson", poisson), ("negative_binomial", negativeBinomial) })
{
    CheckTable density = countModel.LogPredictiveDensity(xCount, checking, threads).Table!;
    Console.WriteLine($"{family,17} {density.Numbers("log_density")[0],11:F3} {density.Numbers("se")[0],8:F5} {density.Numbers("mean")[0],9:F6} "
        + $"{density.Numbers("n")[0],3}");
}
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1938 -->
```php
printf("%17s %11s %8s %9s %3s\n", '', 'log_density', 'se', 'mean', 'n');
foreach (['poisson' => $poisson, 'negative_binomial' => $negativeBinomial] as $family => $countModel) {
    $density = $countModel->logPredictiveDensity($xCount, seed: 1, numThreads: $threads)->table[0];
    printf("%17s %11.3f %8.5f %9.6f %3d\n", $family, $density['log_density'], $density['se'], $density['mean'], $density['n']);
}
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, PoissonDensity} = bartmachine:log_predictive_density(Poisson, XCount, #{seed => 1}),
{ok, NegativeBinomialDensity} = bartmachine:log_predictive_density(NegativeBinomial, XCount, #{seed => 1}),
[#{log_density := [PoissonLog], se := [PoissonSe], mean := [PoissonMean], n := [PoissonN]},
 #{log_density := [NegativeLog], se := [NegativeSe], mean := [NegativeMean], n := [NegativeN]}] = [T || #{table := T} <- [PoissonDensity, NegativeBinomialDensity]],
io:format("~17s ~11s ~8s ~9s ~3s~n", ["", "log_density", "se", "mean", "n"]),
[io:format("~17s ~11s ~8s ~9s ~3b~n", [Family, LogDensity, DensitySe, MeanDensity, DensityN])
 || {{Family, DensityN}, {LogDensity, DensitySe, MeanDensity}} <- lists:zip([{"poisson", PoissonN}, {"negative_binomial", NegativeN}],
        lists:zip3(TestColumn([PoissonLog, NegativeLog]), TestColumn([PoissonSe, NegativeSe]), TestColumn([PoissonMean, NegativeMean])))],
ok.
```
<!-- output -->
<!-- R: 1938 -->

<!-- end only -->
<!-- only ruby -->
```ruby
densities = [poisson, negative_binomial].map { |model| model.log_predictive_density(x_count, seed: 1, num_threads: THREADS) }
check(1938, table: densities.map { |density| density.table.values_at("log_density", "se", "mean", "n") })
puts densities
```

<!-- end only -->
<!-- only javascript -->
```js
const densities = [await poisson.logPredictiveDensity(XCount, { seed: 1 }), await negativeBinomial.logPredictiveDensity(XCount, { seed: 1 })];
check(1938, { table: densities.flatMap(({ table: [t] }) => [t.log_density, t.se, t.mean, t.n]) });
for (const density of densities) console.log(density.text().trimEnd());
```

<!-- end only -->
<!-- only swift -->
<!-- helper -->
```swift
/// Columns of a data frame as R prints them: texts, or numbers with the decimals that 7 significant digits of all of them need.
func printColumns(_ columns: [(name: String, cells: [String])]) {
    let padded = columns.map { column -> [String] in
        let cells = [column.name] + column.cells, width = cells.map { $0.count }.max()!
        return cells.map { String(repeating: " ", count: width - $0.count) + $0 }
    }
    for i in padded[0].indices { print(padded.map { $0[i] }.joined(separator: " ")) }
}
func sevenDigits(_ values: [Double]) -> [String] {
    let decimals = values.map { Report.signif($0, 7).split(separator: ".").dropFirst().first?.count ?? 0 }.max() ?? 0
    return values.map { String(format: "%.\(decimals)f", $0) }
}
```

<!-- R: 1938 -->
```swift
let densities = try [poisson, negativeBinomial].map { try $0.logPredictiveDensity(training: xCount, seed: 1, run: run).table! }
let densityColumns = try ["log_density", "se", "mean"].map { name in (name: name, cells: sevenDigits(try densities.map { try $0.numbers(name)[0] })) }
printColumns([(name: "", cells: ["poisson", "negative_binomial"])] + densityColumns
             + [(name: "n", cells: try densities.map { String(Int(try $0.numbers("n")[0])) })])
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
densities = [model.log_predictive_density(X_count, seed=1) for model in (poisson, negative_binomial)]
check(1938, table=[[density.table[name][0] for name in ("log_density", "se", "mean", "n")] for density in densities])
for density in densities:
    print(density)
```
<!-- R: 1938 -->

<!-- end only -->
<!-- only matlab -->
```matlab
densities = {logPredictiveDensity(poisson, X_count, 'Seed', 1), logPredictiveDensity(negativeBinomial, X_count, 'Seed', 1)};
for i = 1:2, disp(densities{i}), end
densityRow = @(t) [t.log_density, t.se, t.mean, t.n];
check(1938, 'table', [densityRow(densities{1}.Table), densityRow(densities{2}.Table)]);
```
<!-- R: 1938 -->

<!-- end only -->
<!-- only stata -->
```stata
log_predictive_density, seed(1) threads(`threads') nolog
estimates restore nb
log_predictive_density, seed(1) threads(`threads') nolog
```
<!-- R: 1938 -->

<!-- end only -->
The same seed gives both models the same folds, so the two can be compared row by row: {{go rust java csharp php erlang ruby javascript swift python matlab: {{pointwise}} of a result has the log density of every one.}} {{stata: {{pointwise}} stores the log density of every one.}} The negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling (Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

<!-- only swift -->
#### Where the model is wrong
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Where the model is wrong
<!-- end only -->

A model can be calibrated on the whole and still predict too low in one part of the data. {{check_systematic_error_regions}} fits a small tree to the held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the same tree is fitted to the errors with random signs. For the automobile data no region stands out (all $p \geq 0.865$). In the next example, the model is given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is $2 x_1$ plus 3 where $x_2 > 0.8$ and $x_3 > 0.7$, plus standard normal noise:

<!-- only go -->
```go
regionData := ReadCSV(filepath.Join(data, "error_regions.csv"))
xRegion, yRegion := regionData.Without("x2", "x3", "y").Table(), bartmachine.Values(regionData.Column("y").Numbers)
withoutX2X3 := Must(bartmachine.BartMachine(ctx, xRegion, yRegion, options(1, 0, onFourThreads)))
searching := bartmachine.DefaultSystematicErrorRegionsOptions()
searching.SearchIn, searching.Seed = regionData.Without("y").Table(), bartmachine.Seed(1)
regions := Must(withoutX2X3.CheckSystematicErrorRegions(ctx, xRegion, searching)).Table
meanErrors, pValues := columnOfTests(regions.MeanError), columnOfTests(regions.PValue)
fmt.Printf("%27s %3s %10s %7s\n", "region", "n", "mean_error", "p_value")
for i, region := range regions.Region {
	fmt.Printf("%27s %3d %10s %7s\n", region, regions.N[i], meanErrors[i], pValues[i])
}
```
<!-- output -->
<!-- R: 1960 -->

<!-- end only -->
<!-- only rust -->
```rust
let region_data = read_csv(&data.join("error_regions.csv"));
let x_region = region_data.without(&["x2", "x3", "y"]).table()?; // x1 alone
let without_x2_x3 = options.clone().seed(1).num_threads(4).bart_machine(&x_region, &region_data.numbers("y"))?;
let search_in = region_data.without(&["y"]).table()?;
let searching = bartmachine::SystematicErrorRegionsOptions::new().search_in(&search_in).seed(1);
let regions = without_x2_x3.check_systematic_error_regions(&x_region, &searching)?.table;
let (mean_error, p_value) = (test_column(&regions.mean_error), test_column(&regions.p_value));
println!("{:>27} {:>3} {:>10} {:>7}", "region", "n", "mean_error", "p_value");
for (i, region) in regions.region.iter().enumerate() {
    println!("{region:>27} {:>3} {:>10} {:>7}", regions.n[i], mean_error[i], p_value[i]);
}
```
<!-- output -->
<!-- R: 1960 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1960 -->
```java
Frame regionData = Frame.read(data.resolve("error_regions.csv"));
DataTable xRegion = regionData.without("x2", "x3", "y").table(); // x1 alone
BartModel withoutX2X3 = Bart.bartMachine(xRegion, Response.numeric(regionData.numbers("y")), BartOptions.builder().seed(1).build(), run);
CheckOptions searching = CheckOptions.builder().searchIn(regionData.without("y").table()).seed(1).build();
CheckTable regions = withoutX2X3.checkSystematicErrorRegions(xRegion, searching, run).table();
List<String> meanError = Tests.column(Arrays.stream(regions.numbers("mean_error"))), pValue = Tests.column(Arrays.stream(regions.numbers("p_value")));
System.out.printf("%27s %3s %10s %7s%n", "region", "n", "mean_error", "p_value");
for (int i = 0; i < regions.rows(); i++) {
    System.out.printf("%27s %3.0f %10s %7s%n", regions.texts("region").get(i), regions.numbers("n")[i], meanError.get(i), pValue.get(i));
}
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1960 -->
```csharp
Frame regionData = Frame.Read(Path.Combine(data, "error_regions.csv"));
BartData xRegion = regionData.Without("x2", "x3", "y").Table(); // x1 alone
BartModel withoutX2X3 = Bart.BartMachine(xRegion, regionData.Numbers("y"), new BartOptions { Seed = 1 }, threads);
var searching = new CheckOptions { SearchIn = regionData.Without("y").Table(), Seed = 1 };
CheckTable regions = withoutX2X3.CheckSystematicErrorRegions(xRegion, searching, threads).Table!;
Console.WriteLine($"{"region",27} {"n",3} {"mean_error",10} {"p_value",7}");
for (int i = 0; i < regions.Rows; i++)
{
    Console.WriteLine($"{regions.Texts("region")[i],27} {regions.Numbers("n")[i],3} {regions.Numbers("mean_error")[i],10:F7} "
        + $"{regions.Numbers("p_value")[i],7:F3}");
}
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1960 -->
```php
$regionData = Frame::read("$data/error_regions.csv");
$xRegion = $regionData->without('x2', 'x3', 'y')->table(); // x1 alone
$withoutX2X3 = Bart::bartMachine($xRegion, $regionData->numbers('y'), new Options(seed: 1), $threads);
$regions = $withoutX2X3->checkSystematicErrorRegions($xRegion, searchIn: $regionData->without('y')->table(), seed: 1, numThreads: $threads);
printf("%27s %3s %10s %7s\n", 'region', 'n', 'mean_error', 'p_value');
foreach ($regions->table as $region) {
    printf("%27s %3d %10.7f %7.3f\n", $region['region'], $region['n'], $region['mean_error'], $region['p_value']);
}
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
RegionData = ReadCSV(filename:join(Data, "error_regions.csv")),
XRegion = Without([<<"x2">>, <<"x3">>, <<"y">>], RegionData),
{ok, WithoutX2X3} = bartmachine:bart_machine(XRegion, Column(<<"y">>, RegionData), Options(1, 0, #{num_threads => 4})),
{ok, #{table := #{region := Regions, n := RegionSizes, mean_error := RegionErrors, p_value := RegionPValues}}} =
    bartmachine:check_systematic_error_regions(WithoutX2X3, XRegion, #{search_in => Without([<<"y">>], RegionData), seed => 1}),
io:format("~27s ~3s ~10s ~7s~n", ["region", "n", "mean_error", "p_value"]),
[io:format("~27s ~3b ~10s ~7s~n", [Region, Size, Error, P])
 || {{Region, Size}, {Error, P}} <- lists:zip(lists:zip(Regions, RegionSizes), lists:zip(TestColumn(RegionErrors), TestColumn(RegionPValues)))],
ok.
```
<!-- output -->
<!-- R: 1960 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
// columns of a table as R prints them: each number with the decimals that 7 significant digits of all the numbers of its column need
function showColumns(records, names) {
  const cells = names.map((name) => {
    const values = records.map((record) => record[name]);
    if (typeof values[0] === "string") return [name, ...values];
    const digits = values.map((v) => (v === 0 ? "0" : v.toFixed(Math.max(0, 6 - Math.floor(Math.log10(Math.abs(v)))))));
    const decimals = Math.max(...digits.map((text) => (text.split(".")[1] ?? "").replace(/0+$/, "").length));
    return [name, ...values.map((v) => v.toFixed(decimals))];
  });
  const widths = cells.map((column) => Math.max(...column.map((cell) => cell.length)));
  for (const i of range(0, records.length + 1)) console.log(cells.map((column, j) => column[i].padStart(widths[j])).join(" "));
}
```

```js
const regionData = readCsv(`${DATA}/error_regions.csv`);
const XRegion = { x1: regionData.x1 };
const withoutX2X3 = await bm.bartMachine(XRegion, regionData.y, { seed: 1, numThreads: 4 });
const regions = await withoutX2X3.checkSystematicErrorRegions(XRegion, { searchIn: without(regionData, "y"), seed: 1, plot: false });
check(1960, { table: regions.table.flatMap((t) => [t.n, t.mean_error, t.p_value]) });
showColumns(regions.table, ["region", "n", "mean_error", "p_value"]);
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1960 -->
```swift
let regionData = try Frame.read(data.appendingPathComponent("error_regions.csv"))
let xRegion = try regionData.without("x2", "x3", "y").table()
let withoutX2X3 = try Bart.bartMachine(xRegion, .numeric(regionData.numbers("y")), options: perThread, run: run)
let regions = try withoutX2X3.checkSystematicErrorRegions(training: xRegion, searchIn: try regionData.without("y").table(), seed: 1, run: run).table!
printColumns([("region", try regions.texts("region")), ("n", try regions.numbers("n").map { String(Int($0)) }),
              ("mean_error", sevenDigits(try regions.numbers("mean_error"))), ("p_value", sevenDigits(try regions.numbers("p_value")))])
```
<!-- output -->

<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
def r_table(table, names):
    # columns of a table as R prints them: each number with the decimals that 7 significant digits of all the numbers of its column need
    def r_column(values):
        if isinstance(values[0], str):
            return values
        digits = [f"{v:.{max(0, 6 - int(np.floor(np.log10(abs(v)))))}f}" for v in values if v != 0]
        decimals = max((len(text.partition(".")[2].rstrip("0")) for text in digits), default=0)
        return [f"{v:.{decimals}f}" for v in values]
    return pd.DataFrame({name: r_column(table[name]) for name in names}).to_string(index=False)
```

```python
region_data = pd.read_csv(DATA / "error_regions.csv")
without_x2_x3 = bm.bart_machine(region_data[["x1"]], region_data["y"], seed=1, num_threads=4)
regions = without_x2_x3.check_systematic_error_regions(region_data[["x1"]], search_in=region_data[["x1", "x2", "x3"]], seed=1, plot=False)
check(1960, table=pd.DataFrame(regions.table)[["n", "mean_error", "p_value"]].to_numpy())
print(r_table(regions.table, ["region", "n", "mean_error", "p_value"]))
```
<!-- R: 1960 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[X_region, y_region] = withoutField(readCsv(fullfile(DATA, 'error_regions.csv')), 'y');
x1Only = struct('x1', X_region.x1);
withoutX2X3 = bartmachine.bartMachine(x1Only, y_region, 'Seed', 1, 'NumThreads', 4);
regions = checkSystematicErrorRegions(withoutX2X3, x1Only, 'SearchIn', X_region, 'Seed', 1, 'Plot', false);
t = regions.Table;
fprintf('%29s %3s %10s %7s\n', 'region', 'n', 'mean_error', 'p_value');
for i = 1:numel(t.n), fprintf('%29s %3d %10.7f %7.3f\n', t.region{i}, t.n(i), t.mean_error(i), t.p_value(i)); end
check(1960, 'table', [t.n, t.mean_error, t.p_value]');
```
<!-- R: 1960 -->

<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/error_regions.csv", clear
quietly bart_machine y x1, seed(1) threads(4) name(without_x2_x3) nolog
check_systematic_error_regions, search_in(x1 x2 x3) seed(1) threads(`threads') noplot nolog
```
<!-- R: 1960 -->

<!-- end only -->
The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. {{check_calibration}} finds nothing wrong with this model (omnibus $p = 0.33$): its $\sigma^2$ takes in what the mean leaves out. {{search_in}} is what finds the region, as the errors do not depend on the model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric about 0. For others it is approximate: with a right model, the smallest $p$-value was below 0.05 in 13% of the simulated data sets for a binary response and in 10% for negative binomial counts, so for these take the regions as a hint.

<!-- only swift -->
#### New rows far from the training data
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### New rows far from the training data
<!-- end only -->

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction is an extrapolation. {{check_extrapolation}} computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

<!-- only go -->
```go
newCars := automobile.Rows(complete[:3]).Without("log_price")
copy(newCars.Column("horsepower").Numbers, []float64{100, 200, 600})
copy(newCars.Column("width").Numbers, []float64{66, 66, 90})
fmt.Println(Must(bartMachineCV.Model.CheckExtrapolation(ctx, x, newCars.Table(), nil)))
```
<!-- output -->
<!-- R: 1991 -->

<!-- end only -->
<!-- only rust -->
```rust
let mut new_cars = automobile.rows(&complete[..3]).without(&["log_price"]);
for (name, values) in [("horsepower", [100.0, 200.0, 600.0]), ("width", [66.0, 66.0, 90.0])] {
    let j = new_cars.names.iter().position(|n| n == name).unwrap();
    new_cars.columns[j] = Column::Numbers(values.to_vec());
}
println!("{}", bart_machine_cv.model.check_extrapolation(&x, &new_cars.table()?, &bartmachine::ExtrapolationOptions::new())?);
```
<!-- output -->
<!-- R: 1991 -->

<!-- end only -->
<!-- only java -->
<!-- R: 1991 -->
```java
Frame newCars = xFrame.rows(0, 3);
System.arraycopy(new String[] {"100", "200", "600"}, 0, newCars.texts("horsepower"), 0, 3);
System.arraycopy(new String[] {"66", "66", "90"}, 0, newCars.texts("width"), 0, 3);
System.out.print(bartMachineCv.checkExtrapolation(x, newCars.table(), true, run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 1991 -->
```csharp
Frame newCars = xFrame.SelectRows(0..3);
new[] { "100", "200", "600" }.CopyTo(newCars.Texts("horsepower"), 0);
new[] { "66", "66", "90" }.CopyTo(newCars.Texts("width"), 0);
Console.Write(bartMachineCv.CheckExtrapolation(x, newCars.Table(), numThreads: threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 1991 -->
```php
$newColumns = ['horsepower' => ['100', '200', '600'], 'width' => ['66', '66', '90']];
$newCars = new Frame(array_replace($xFrame->selectRows([0, 1, 2])->columns, $newColumns));
echo $bartMachineCv->checkExtrapolation($x, $newCars->table(), numThreads: $threads);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
WithHorsepower = lists:keyreplace(<<"horsepower">>, 1, Rows([1, 2, 3], X), {<<"horsepower">>, [100, 200, 600]}),
NewCars = lists:keyreplace(<<"width">>, 1, WithHorsepower, {<<"width">>, [66, 66, 90]}),
{ok, Extrapolation} = bartmachine:check_extrapolation(CVModel, X, NewCars),
ok = bartmachine:print(Extrapolation).
```
<!-- output -->
<!-- R: 1991 -->

<!-- end only -->
<!-- only ruby -->
```ruby
new_cars = rows(x, 0...3).merge("horsepower" => [100, 200, 600], "width" => [66, 66, 90])
extrapolation = bart_machine_cv.check_extrapolation(x, new_cars, plot: false, num_threads: THREADS)
nearest = extrapolation.table["nearest"].map { |row| row + 1 }   # R counts rows from 1
check(1991, table: extrapolation.table["dissimilarity"].zip(nearest))
puts extrapolation
```

<!-- end only -->
<!-- only javascript -->
```js
const newCars = { ...rows(X, range(0, 3)), horsepower: [100, 200, 600], width: [66, 66, 90] };
const extrapolation = await bartMachineCv.checkExtrapolation(X, newCars, { plot: false });
check(1991, { table: extrapolation.table.flatMap((t) => [t.dissimilarity, t.nearest + 1]) });   // R counts rows from 1
console.log(extrapolation.text().trimEnd());
```

<!-- end only -->
<!-- only swift -->
<!-- R: 1991 -->
```swift
var newCars = xFrame.rows([0, 1, 2])
newCars.values[newCars.names.firstIndex(of: "horsepower")!] = ["100", "200", "600"]
newCars.values[newCars.names.firstIndex(of: "width")!] = ["66", "66", "90"]
print(try bartMachineCv.checkExtrapolation(training: x, newData: try newCars.table(), run: run), terminator: "")
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
new_cars = X.iloc[:3].assign(horsepower=[100, 200, 600], width=[66, 66, 90])
extrapolation = bart_machine_cv.check_extrapolation(X, new_cars, plot=False)
check(1991, table=[[d, row + 1] for d, row in zip(extrapolation.table["dissimilarity"], extrapolation.table["nearest"])])   # R counts rows from 1
print(extrapolation)
```
<!-- R: 1991 -->

<!-- end only -->
<!-- only matlab -->
```matlab
newCars = rowsOf(X, 1:3);
newCars.horsepower = [100; 200; 600];
newCars.width = [66; 66; 90];
extrapolation = checkExtrapolation(bart_machine_cv, X, newCars, 'Plot', false);
disp(extrapolation)
t = extrapolation.Table;
check(1991, 'table', [t.dissimilarity, t.nearest]');
```
<!-- R: 1991 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however narrow its interval. {{go rust java csharp php ruby javascript swift python: The text counts the training rows from 1, as R does; the table of the result counts them from 0.}}

<!-- only swift -->
## Understanding a model
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Understanding a model
<!-- end only -->

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions depend on them.

<!-- only swift -->
### Variable importance
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Variable importance
<!-- end only -->

<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on {{go rust csharp php erlang ruby javascript swift python matlab: it.}} {{java: it; `getVarPropsOverChain()` gives
them for one model.}} It varies from model to model, so R's `investigate_var_importance` averages it over 20 {{go rust erlang ruby javascript python
matlab: models (here}} {{java: models: here the model itself and 19 new ones}} {{csharp php swift: models (here the model itself and 19 new ones}}
with {{go: 20 trees each and the other settings of the cross-validated model). `InvestigateVarImportance` builds those models, and its `Plot`}} {{rust: 20 trees each and the other settings of the cross-validated model). [`Options::investigate_var_importance`] builds those models, and `plot::investigate_var_importance`}}
{{java: its settings, which `Bart.investigateVarImportance` builds. `Plots.investigateVarImportance`}} {{csharp: its settings, those of the cross-validated
model). `Bart.InvestigateVarImportance` builds the new ones, and `Plots.InvestigateVarImportance`}} {{php: its settings). `Bart::investigateVarImportance` builds the
new ones, and `Plots::investigateVarImportance`}} {{erlang: 20 trees each and the other settings of the cross-validated model).
`bartmachine:investigate_var_importance/3` builds those models, and `bartmachine:plot_investigate_var_importance/2`}} {{ruby: 20 trees each and the other settings of the
cross-validated model). `BartMachine.investigate_var_importance` builds those models, and its `figure`}} {{javascript: 20 trees each and the other settings of the
cross-validated model). `bm.investigateVarImportance` builds those models, and its `figure()`}} {{swift: its settings). `Bart.investigateVarImportance` builds those
models, and `Plots.investigateVarImportance`}} {{python: 20 trees each and the other settings of the cross-validated model). `bm.investigate_var_importance` builds
those models, and its `plot`}} {{matlab: 20 trees each and the other settings of the cross-validated model). `bartmachine.investigateVarImportance` builds those
models, and `bartmachine.plot`}} draws the averages with 95% confidence intervals:
<!-- end only -->
<!-- only stata -->
Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here with 20
trees each and the other settings of the cross-validated model). [`investigate_var_importance`](help:investigate_var_importance) builds those models, and
`bartmachine_graph investigate_var_importance` draws the averages with 95% confidence intervals. The commands that fit models again need the estimation sample, so the
model is fitted again on these data (the same seed gives the same model):
<!-- end only -->

<!-- only stata -->
```stata
import delimited using "`data'/automobile.csv", clear
egen nmiss = rowmiss(_all)
drop if nmiss > 0
drop nmiss
bart_machine log_price `predictors', `best' seed(1) num_chains(4) threads(`threads') name(cv) nolog
investigate_var_importance, num_replicates(20) num_trees(20) nolog
bartmachine_graph investigate_var_importance
```
<!-- end only -->
<!-- only matlab -->
```matlab
modelOptions = {'K', 2, 'Nu', 3, 'Q', 0.99, 'NumChains', 4, 'Seed', 1};   % those of bart_machine_cv, besides its number of trees
importance = bartmachine.investigateVarImportance(X, y, 'NumReplicates', 20, modelOptions{:});
bartmachine.plot(importance);
```
<!-- end only -->
<!-- only python -->
```python
model_options = dict(k=2, nu=3, q=0.99, num_chains=4, seed=1)    # those of bart_machine_cv, besides its number of trees
importance = bm.investigate_var_importance(X, y, num_replicates=20, **model_options)
importance.plot(num_var_plot=len(importance.features)).set_size_inches(12, 5)
```
<!-- end only -->
<!-- only python stata -->
<!-- R: 2024 -->
<!-- end only -->
<!-- only swift -->
```swift
let replicates = try Bart.investigateVarImportance(x, .numeric(y), options: cvOptions, numReplicates: 19, numTrees: cvOptions.numTrees, run: run)
let shares = [try bartMachineCv.getVarPropsOverChain()] + (0..<19).map { replicates.inclusion.row($0) }
let importance = VariableImportance(featureNames: replicates.featureNames, inclusion: Matrix(rows: shares))
try Report.save(try Plots.investigateVarImportance(importance), "variable_importance.png", 1000, 500)
```
<!-- end only -->
<!-- only javascript -->
```js
const modelOptions = { k: 2, nu: 3, q: 0.99, numChains: 4, seed: 1 };   // those of bartMachineCv, besides its number of trees
const importance = await bm.investigateVarImportance(X, y, { numReplicates: 20, ...modelOptions });
await importance.figure().save("images/var_importance.png", { width: 1200, height: 600 });
```
<!-- end only -->
<!-- only ruby -->
```ruby
model_options = { k: 2, nu: 3, q: 0.99, num_chains: 4, seed: 1, num_threads: THREADS }   # those of bart_machine_cv, besides its number of trees
importance = BartMachine.investigate_var_importance(x, y, num_replicates: 20, **model_options)
picture(importance.figure, "var_importance", width: 1200, height: 600)
```
<!-- end only -->
<!-- only erlang -->
```erlang
TwentyTrees = CVSettings#{num_trees => 20},
{ok, Inclusion} = bartmachine:investigate_var_importance(X, Y, Options(1, 4, TwentyTrees#{num_replicates => 20})),
Save("var_importance.png", bartmachine:plot_investigate_var_importance(Inclusion, #{}), 1200, 600).
```
<!-- end only -->
<!-- only php -->
```php
$replicates = Bart::investigateVarImportance($x, $y, $cvOptions, 19, $cvOptions->numTrees, CountType::Splits, $threads);
$shares = [$bartMachineCv->getVarPropsOverChain()];
foreach (range(0, 18) as $r) {
    $shares[] = $replicates->inclusion->row($r);
}
$importance = new VariableImportance($replicates->featureNames, Report::matrix($shares));
Plots::investigateVarImportance($importance)->savePng("$figures/variable_importance.png", 1000, 500);
```
<!-- end only -->
<!-- only csharp -->
```csharp
VariableImportance replicates = Bart.InvestigateVarImportance(x, y, cvOptions, 19, cvOptions.NumTrees, CountType.Splits, threads);
double[] own = bartMachineCv.GetVarPropsOverChain();
var shares = new double[20, own.Length];
for (int j = 0; j < own.Length; j++)
{
    shares[0, j] = own[j];
    for (int r = 0; r < 19; r++)
    {
        shares[r + 1, j] = replicates.Inclusion[r, j];
    }
}
var importance = new VariableImportance(replicates.FeatureNames, shares);
Plots.InvestigateVarImportance(importance).SavePng(Path.Combine(figures, "variable_importance.png"), 1000, 500);
```
<!-- end only -->
<!-- only java -->
```java
VariableImportance replicates = Bart.investigateVarImportance(x, Response.numeric(y), cvOptions, 19, cvOptions.numTrees(), CountType.SPLITS, run);
double[][] shares = new double[20][];
shares[0] = bartMachineCv.getVarPropsOverChain();
for (int r = 0; r < 19; r++) {
    shares[r + 1] = replicates.inclusion().row(r);
}
VariableImportance importance = new VariableImportance(replicates.featureNames(), Matrix.of(shares));
Plots.investigateVarImportance(importance, 0).savePng(figures.resolve("variable_importance.png"), 1000, 500);
```
<!-- end only -->
<!-- only rust -->
```rust
let replicate_options = cv_options.clone().num_chains(4).num_trees(20);
let inclusion = replicate_options.investigate_var_importance(&x, &y, 20, 20, CountType::Splits)?;
std::fs::write("var_importance.png", plot::investigate_var_importance(&inclusion, inclusion.features.len())?.png(1200, 600, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
twentyTrees := func(o *bartmachine.Options) { cvSettings(o); o.NumTrees = 20 }
inclusion := Must(bartmachine.InvestigateVarImportance(ctx, x, bartmachine.Values(y), options(1, 4, twentyTrees), 20, 20, bartmachine.CountSplits))
figure, err = inclusion.Plot(len(inclusion.Features))
SavePNG("var_importance.png", figure, err, 1200, 600)
```
<!-- end only -->

<!-- only matlab stata -->
The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule {{matlab: (`'Type', 'trees'`, R's}} {{stata: (`type(trees)`; R:}} `type = "trees"`),
a predictor that a tree splits on many times (to fit a nonlinear effect, say) counts once:
<!-- end only -->
<!-- only go rust erlang -->
![Inclusion proportions](vignette/var_importance.png)
<!-- end only -->
<!-- only java csharp php -->
![Inclusion proportions](vignette-figures/variable_importance.png)
<!-- end only -->
<!-- only ruby -->
![Inclusion proportions](images/vignette_var_importance.png)
<!-- end only -->
<!-- only javascript -->
![Inclusion proportions](images/var_importance.png)
<!-- end only -->
<!-- only swift -->
![Inclusion proportions](variable_importance.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
investigate_var_importance, num_replicates(5) num_trees(20) type(trees) nolog
matrix list r(importance), format(%5.3f)
```
<!-- end only -->
<!-- only matlab -->
```matlab
vi = bartmachine.investigateVarImportance(X, y, 'Type', 'trees', 'NumReplicates', 5, modelOptions{:});
[shares, order] = sort(vi.Mean, 'descend');   % sort is stable: ties keep the order of the features
for i = 1:5
    fprintf('%-12s %.3f\n', vi.Features{order(i)}, shares(i));
end
check(2053, 'props', shares(1:5)); check(2053, 'names', vi.Features(order(1:5)));
```
<!-- end only -->
<!-- only go rust java php erlang ruby javascript python -->
The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting {{go rust java php erlang ruby javascript: rule,}} {{python: rule (`type="trees"`, R's
`type = "trees"`),}} a predictor that a tree splits on many times (to fit a nonlinear effect, say) counts {{go rust java php erlang python: once:}}
{{ruby: once (`type: "trees"`, R's `type = "trees"`):}} {{javascript: once (`type: "trees"`, R's `type = "trees"`):}}
<!-- end only -->
<!-- only csharp swift -->
The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule ({{csharp: `CountType.Trees`}}{{swift: `type: .trees`}}), a predictor that a tree splits on many times (to fit a nonlinear
effect, say) counts once. R's vignette averages five models, the first of them the model itself; this package counts trees only in new models (a
model's own counts are by splits), so the average below is over five new models and differs from R's (horsepower 0.089, curb_weight 0.089, width
0.074, city_mpg 0.067, length 0.061):
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
<!-- only python -->
```python
vi = bm.investigate_var_importance(X, y, type="trees", num_replicates=5, **model_options)
top = pd.Series(vi.mean).sort_values(ascending=False, kind="stable").head(5)
check(2053, props=top, names=list(top.index))
pd.Series(vi.mean).sort_values(ascending=False, kind="stable").head(5).round(3)
```
<!-- end only -->
<!-- only swift -->
```swift
let byTrees = try Bart.investigateVarImportance(x, .numeric(y), options: cvOptions, numReplicates: 5, numTrees: cvOptions.numTrees, type: .trees, run: run)
let meanByTrees = byTrees.mean
print(meanByTrees.indices.sorted { meanByTrees[$0] > meanByTrees[$1] }.prefix(5)
    .map { "\(byTrees.featureNames[$0]) \(Report.round(meanByTrees[$0], 3))" }.joined(separator: "  "))
```
<!-- end only -->
<!-- only javascript -->
```js
const vi = await bm.investigateVarImportance(X, y, { type: "trees", numReplicates: 5, ...modelOptions });
const top5 = Object.entries(vi.mean).sort((a, b) => b[1] - a[1]).slice(0, 5);
check(2053, { props: top5.map(([, v]) => v), names: top5.map(([name]) => name) });
console.log(Object.fromEntries(top5.map(([name, v]) => [name, round(v, 3)])));
```
<!-- end only -->
<!-- only ruby -->
```ruby
vi = BartMachine.investigate_var_importance(x, y, type: "trees", num_replicates: 5, **model_options)
top = vi.mean.sort_by.with_index { |(_, share), j| [-share, j] }.first(5).to_h
check(2053, props: top.values, names: top.keys)
p top.transform_values { |v| v.round(3) }
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{features := TreeFeatures, mean := TreeMean}} =
    bartmachine:investigate_var_importance(X, Y, Options(1, 4, TwentyTrees#{num_replicates => 5, type => trees})),
Top5 = lists:sublist(lists:sort(fun({A, _}, {B, _}) -> A >= B end, lists:zip(TreeMean, TreeFeatures)), 5),
io:format("~s~n~s~n", [lists:join(" ", [F || {_, F} <- Top5]), lists:join(" ", [Show(Round(M, 3)) || {M, _} <- Top5])]).
```
<!-- end only -->
<!-- only php -->
```php
$byTrees = Bart::investigateVarImportance($x, $y, $cvOptions, 5, $cvOptions->numTrees, CountType::Trees, $threads);
$meanByTrees = array_combine($byTrees->featureNames, $byTrees->mean());
arsort($meanByTrees);
foreach (array_slice($meanByTrees, 0, 5) as $feature => $share) {
    echo $feature, ' ', Report::round($share, 3), '  ';
}
echo "\n";
```
<!-- end only -->
<!-- only java -->
```java
VariableImportance byTrees = Bart.investigateVarImportance(x, Response.numeric(y), cvOptions, 5, cvOptions.numTrees(), CountType.TREES, run);
double[] meanByTrees = byTrees.mean();
IntStream.range(0, meanByTrees.length).boxed().sorted((a, b) -> Double.compare(meanByTrees[b], meanByTrees[a])).limit(5)
        .forEach(j -> System.out.print(byTrees.featureNames().get(j) + " " + Report.round(meanByTrees[j], 3) + "  "));
System.out.println();
```
<!-- end only -->
<!-- only rust -->
```rust
let by_trees = replicate_options.investigate_var_importance(&x, &y, 5, 20, CountType::Trees)?;
let mean = by_trees.mean();
let mut top: Vec<usize> = (0..mean.len()).collect();
top.sort_by(|&a, &b| mean[b].total_cmp(&mean[a]));
let names: Vec<&str> = top[..5].iter().map(|&j| by_trees.features[j].as_str()).collect();
let shares: Vec<String> = top[..5].iter().map(|&j| round(mean[j], 3).to_string()).collect();
println!("{}\n{}", names.join(" "), shares.join(" "));
```
<!-- end only -->
<!-- only go -->
```go
byTrees := Must(bartmachine.InvestigateVarImportance(ctx, x, bartmachine.Values(y), options(1, 4, twentyTrees), 5, 20, bartmachine.CountTrees))
mean, _ := byTrees.MeanSD()
top := Seq(0, len(mean))
slices.SortStableFunc(top, func(a, b int) int { return cmp.Compare(mean[b], mean[a]) })
var names, shares []string
for _, j := range top[:5] {
	names, shares = append(names, byTrees.Features[j]), append(shares, fmt.Sprint(Round(mean[j], 3)))
}
fmt.Println(strings.Join(names, " "))
fmt.Println(strings.Join(shares, " "))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang python matlab stata -->
<!-- R: 2053 -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only csharp -->
```csharp
VariableImportance byTrees = Bart.InvestigateVarImportance(x, y, cvOptions, 5, cvOptions.NumTrees, CountType.Trees, threads);
double[] meanByTrees = byTrees.Mean();
Console.WriteLine(string.Join("  ", Enumerable.Range(0, meanByTrees.Length).OrderByDescending(j => meanByTrees[j]).Take(5)
    .Select(j => $"{byTrees.FeatureNames[j]} {Report.Round(meanByTrees[j], 3)}")));
```
<!-- end only -->
<!-- only java php -->
<!-- output -->

<!-- end only -->
<!-- only csharp swift -->
<!-- output -->
<!-- end only -->
<!-- only java php -->
R's vignette averages five {{java: models,}} {{php: models for these counts,}} the first of them the model itself; this package counts trees ({{java: `CountType.TREES`}}{{php: `CountType::Trees`}}) only in new models (a model's own counts are by splits), so the average above is over five new models and differs from R's
(horsepower 0.089, curb_weight 0.089, width 0.074, city_mpg 0.067, length 0.061).
<!-- end only -->
<!-- only java csharp php swift -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
{{split_counts}} gives the number of splits on each feature in each posterior draw, and {{inclusion_proportions}} their shares.
<!-- end only -->
<!-- only stata -->
`bartmachine_draws, splits` writes the number of splits on each feature in each posterior draw.
<!-- end only -->

<!-- only swift -->
### Tests
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Tests
<!-- end only -->

R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters (`cov_importance_test`), and whether a linear model would have captured the relationship {{go rust java
csharp php erlang ruby javascript swift python matlab: (`linearity_test`).}} {{stata: (`linearity_test`, which this vignette runs above, with the
checks of the residuals).}} (The checks of BART's own assumptions are in *Assumption checking*.)

<!-- only swift -->
#### Does a variable matter?
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Does a variable matter?
<!-- end only -->

Does $x_j$ affect the response, controlling for the other variables? We record the pseudo-$R^2$ of the model, then permute the column of $x_j$, which
destroys any relationship between $x_j$ and $y$, build a model of the permuted data and record its "null" pseudo-$R^2$, and repeat. The $p$ value is
the share of the models, the null ones and the model itself, whose pseudo-$R^2$ is at least as large: if $b$ of $B$ null samples are,
$p = (b + 1) / (B + 1)$, which is never zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a
set of covariates, the rows of their columns are permuted together, which keeps the relations between them; to test all covariates, the response is
permuted instead. The models of the null samples have the settings of the model, including its number of chains. {{stata: `cov_importance_test` does
this, and `bartmachine_graph cov_importance_test` shows the null samples and the model:}}

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
top10 = {'width', 'curb_weight', 'city_mpg', 'length', 'horsepower', 'body_style', 'engine_size', 'highway_mpg', 'peak_rpm', 'wheel_base'};
cvOptions = [modelOptions, {'NumTrees', 200}];
tested = {{'width'}, {'body_style'}, top10, {}};
names = {'width', 'body_style', 'the 10 most split-on', 'all covariates'};
pvals = zeros(1, 4);
tests = cell(1, 4);
for i = 1:4
    if isempty(tested{i})
        tests{i} = bartmachine.covImportanceTest(X, y, cvOptions{:});
    else
        tests{i} = bartmachine.covImportanceTest(X, y, 'Covariates', tested{i}, cvOptions{:});
    end
    pvals(i) = tests{i}.PValue;
    fprintf('%-22s p = %.3f\n', names{i}, pvals(i));
end
check(2163, 'pvals', pvals);
```
<!-- end only -->
<!-- only python -->
```python
top_10 = ["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"]
cv_options = dict(model_options, num_trees=200)
tests = {"width": bm.cov_importance_test(X, y, "width", **cv_options),
         "body_style": bm.cov_importance_test(X, y, "body_style", **cv_options),
         "the 10 most split-on": bm.cov_importance_test(X, y, top_10, **cv_options),
         "all covariates": bm.cov_importance_test(X, y, **cv_options)}
check(2163, pvals=[test.p_value for test in tests.values()])
{name: round(float(test.p_value), 3) for name, test in tests.items()}
```
<!-- end only -->
<!-- only javascript -->
```js
const top10 = ["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"];
const cvOptions = { ...modelOptions, numTrees: 200 };
const tests = {
  width: await bm.covImportanceTest(X, y, { covariates: "width", ...cvOptions }),
  body_style: await bm.covImportanceTest(X, y, { covariates: "body_style", ...cvOptions }),
  "the 10 most split-on": await bm.covImportanceTest(X, y, { covariates: top10, ...cvOptions }),
  "all covariates": await bm.covImportanceTest(X, y, cvOptions),
};
check(2163, { pvals: Object.values(tests).map((t) => t.pValue) });
console.log(Object.fromEntries(Object.entries(tests).map(([name, t]) => [name, round(t.pValue, 3)])));
for (const [i, [name, t]] of Object.entries(tests).entries()) await t.figure({ title: name }).save(`images/permutation_test_${i + 1}.png`, { width: 600, height: 450 });
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
CovTest = fun(Columns) ->
    {ok, Test} = bartmachine:cov_importance_test(X, Y, Options(1, 4, CVSettings#{covariates => Columns, num_permutations => 100})),
    Test
end,
Width = CovTest([<<"width">>]),
BodyStyle = CovTest([<<"body_style">>]),
Top10 = CovTest([<<"width">>, <<"curb_weight">>, <<"city_mpg">>, <<"length">>, <<"horsepower">>, <<"body_style">>, <<"engine_size">>,
                 <<"highway_mpg">>, <<"peak_rpm">>, <<"wheel_base">>]),
Omnibus = CovTest([]),
[io:format("p_val =  ~s~n", [Show(R7(P))]) || #{p_value := P} <- [Width, BodyStyle, Top10, Omnibus]].
```
<!-- end only -->
<!-- only java -->
`Bart.covImportanceTest` takes the names of the columns to permute, none for the test of all covariates; a factor is permuted as one column, with all
its indicators, and the models of the null samples are built in parallel:
<!-- end only -->
<!-- only csharp php swift -->
{{permutation_test}} takes the names of the columns to permute, none for the test of all {{csharp php: covariates:}} {{swift: covariates, and builds
the models in parallel:}}
<!-- end only -->
<!-- only java csharp php ruby javascript swift matlab -->

<!-- end only -->
<!-- only javascript -->
![width](images/permutation_test_1.png) ![body_style](images/permutation_test_2.png) ![the 10 most split-on](images/permutation_test_3.png) ![all
covariates](images/permutation_test_4.png)
<!-- end only -->
<!-- only ruby -->
![width](images/vignette_permutation_test_1.png) ![body_style](images/vignette_permutation_test_2.png) ![The 10 most
split-on](images/vignette_permutation_test_3.png) ![All covariates](images/vignette_permutation_test_4.png)
<!-- end only -->
<!-- only rust -->
```rust
let test_options = cv_options.clone().num_chains(4);
let cov_test = |columns: &[&str]| test_options.cov_importance_test(&x, &y, columns, 100, None);
let width = cov_test(&["width"])?;
let body_style = cov_test(&["body_style"])?;
let top_10 =
    cov_test(&["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"])?;
let omnibus = cov_test(&[])?;
for test in [&width, &body_style, &top_10, &omnibus] {
    println!("p_val =  {}", r7(test.p_value));
}
```
<!-- end only -->
<!-- only go -->
```go
covTest := func(columns ...string) *bartmachine.PermutationTest {
	return Must(bartmachine.CovImportanceTest(ctx, x, bartmachine.Values(y), options(1, 4, cvSettings), columns, 100, 0))
}
width := covTest("width")
bodyStyle := covTest("body_style")
top10 := covTest("width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base")
omnibus := covTest()
for _, test := range []*bartmachine.PermutationTest{width, bodyStyle, top10, omnibus} {
	fmt.Println("p_val = ", R7(test.PValue))
}
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 2163 -->
<!-- end only -->
<!-- only swift -->
```swift
let covariateSets: [(String, [String])] = [("width", ["width"]), ("body_style", ["body_style"]), ("top_10", ["width", "curb_weight", "city_mpg", "length",
    "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"]), ("omnibus", [])]
for (title, covariates) in covariateSets {
    let covTest = try Bart.covImportanceTest(x, .numeric(y), options: cvOptions, covariates: covariates, numPermutations: 100, run: run)
    print("\(title): p = \(Report.signif(covTest.pValue, 7))")
    try Report.save(try Plots.covImportanceTest(covTest, classification: false, rowCount: x.rowCount, title: "bartMachine test for importance of \(title)"),
                    "cov_test_\(title).png", 600, 450)
}
```
<!-- end only -->
<!-- only php -->
```php
$covariateSets = ['width' => ['width'], 'body_style' => ['body_style'], 'top_10' => ['width', 'curb_weight', 'city_mpg', 'length', 'horsepower',
    'body_style', 'engine_size', 'highway_mpg', 'peak_rpm', 'wheel_base'], 'omnibus' => []];
foreach ($covariateSets as $title => $covariates) {
    $covTest = Bart::covImportanceTest($x, $y, $cvOptions, $covariates, 100, $threads);
    echo "$title: p = ", Report::signif($covTest->pValue, 7), "\n";
    Plots::covImportanceTest($covTest, false, $x->rows, "bartMachine test for importance of $title")->savePng("$figures/cov_test_$title.png", 600, 450);
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
string[][] covariateSets = [["width"], ["body_style"], ["width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size",
    "highway_mpg", "peak_rpm", "wheel_base"], []];
string[] titles = ["width", "body_style", "top_10", "omnibus"];
for (int t = 0; t < covariateSets.Length; t++)
{
    PermutationTestResult covTest = Bart.CovImportanceTest(x, y, cvOptions, covariateSets[t], 100, threads);
    Console.WriteLine($"{titles[t]}: p = {Report.Signif(covTest.PValue, 7)}");
    Plots.CovImportanceTest(covTest, false, x.Rows, $"bartMachine test for importance of {titles[t]}")
        .SavePng(Path.Combine(figures, $"cov_test_{titles[t]}.png"), 600, 450);
}
```
<!-- end only -->
<!-- only java -->
```java
List<List<String>> covariateSets = List.of(List.of("width"), List.of("body_style"), List.of("width", "curb_weight", "city_mpg", "length",
        "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"), List.of());
List<String> titles = List.of("width", "body_style", "top_10", "omnibus");
for (int t = 0; t < covariateSets.size(); t++) {
    PermutationTest covTest = Bart.covImportanceTest(x, Response.numeric(y), cvOptions, covariateSets.get(t), 100, run);
    System.out.println(titles.get(t) + ": p = " + Report.signif(covTest.pValue(), 7));
    Plots.covImportanceTest(covTest, false, x.rows(), "bartMachine test for importance of " + titles.get(t))
            .savePng(figures.resolve("cov_test_" + titles.get(t) + ".png"), 600, 450);
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only python -->
```python
fig, axes = plt.subplots(2, 2, figsize=(12, 9))
for ax, (name, test) in zip(axes.ravel(), tests.items()):
    test.plot(ax=ax, title=name)
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift python -->

<!-- end only -->
`body_style` is a factor: its indicators are permuted together. Neither `width` ($p = 0.98$) nor `body_style` ($p = 0.53$) has a significant effect at
the 5% level, and the ten most split-on variables together have an effect ($p = 0.03$), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample*
pseudo-$R^2$: a model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other
predictors, can even give the trees more ways to fit the training data. A large $p$ value is therefore no proof that a variable is useless. The test
of all covariates is extremely significant ($p < 0.01$), as it should be. {{go rust java csharp php erlang swift matlab: The plots show the null
samples and, as a blue line, the model:}} {{ruby javascript python: The plots show the null samples and, as a blue line, the model.}}

<!-- only matlab -->
```matlab
for i = 1:4
    bartmachine.plot(tests{i}, 'Title', names{i});
end
```
<!-- end only -->
<!-- only erlang -->
```erlang
[Save("cov_test_" ++ Name ++ ".png", bartmachine:plot_cov_importance_test(Test, #{num_rows => length(Y), title => Title}), 800, 600)
 || {Test, Name, Title} <- [{Width, "width", <<"bartMachine test for importance of covariate(s): width">>},
                            {BodyStyle, "body_style", <<"bartMachine test for importance of covariate(s): body_style">>},
                            {Top10, "top_10", <<"bartMachine test for importance of 10 covariates">>},
                            {Omnibus, "omnibus", <<"bartMachine omnibus test for covariate importance">>}]].
```
<!-- end only -->
<!-- only java csharp php -->
![width](vignette-figures/cov_test_width.png) ![body_style](vignette-figures/cov_test_body_style.png) ![The 10 most split-on
variables](vignette-figures/cov_test_top_10.png) ![All covariates](vignette-figures/cov_test_omnibus.png)
<!-- end only -->
<!-- only swift -->
![width](cov_test_width.png) ![body_style](cov_test_body_style.png) ![The 10 most split-on variables](cov_test_top_10.png) ![All
covariates](cov_test_omnibus.png)
<!-- end only -->
<!-- only rust -->
```rust
let n = x.num_rows();
let titled = [
    (&width, "width", "bartMachine test for importance of covariate(s): width"),
    (&body_style, "body_style", "bartMachine test for importance of covariate(s): body_style"),
    (&top_10, "top_10", "bartMachine test for importance of 10 covariates"),
    (&omnibus, "omnibus", "bartMachine omnibus test for covariate importance"),
];
for (test, name, title) in titled {
    std::fs::write(format!("cov_test_{name}.png"), plot::cov_importance_test(test, false, n, title)?.png(800, 600, 1.0)?)?;
}
```
<!-- end only -->
<!-- only go -->
```go
figure, err = width.Plot(false, len(y), "bartMachine test for importance of covariate(s): width")
SavePNG("cov_test_width.png", figure, err, 800, 600)
figure, err = bodyStyle.Plot(false, len(y), "bartMachine test for importance of covariate(s): body_style")
SavePNG("cov_test_body_style.png", figure, err, 800, 600)
figure, err = top10.Plot(false, len(y), "bartMachine test for importance of 10 covariates")
SavePNG("cov_test_top_10.png", figure, err, 800, 600)
figure, err = omnibus.Plot(false, len(y), "bartMachine omnibus test for covariate importance")
SavePNG("cov_test_omnibus.png", figure, err, 800, 600)
```
<!-- end only -->
<!-- only go rust java csharp erlang swift matlab -->

<!-- end only -->
<!-- only go rust erlang -->
![width](vignette/cov_test_width.png) ![body_style](vignette/cov_test_body_style.png) ![The 10 most split-on variables](vignette/cov_test_top_10.png)
![All covariates](vignette/cov_test_omnibus.png)
<!-- end only -->
<!-- only go rust java php erlang -->

<!-- end only -->
R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential $p$ value of Besag and Clifford
1991); without an effect this saves most of the time. So can {{go: `CovImportanceTest`.}} {{rust: [`Options::cov_importance_test`].}}
{{java: `Bart.covImportanceTest` with `stopAlpha`.}} {{csharp: `Bart.CovImportanceTest` with `stopAlpha`.}} {{php: `Bart::covImportanceTest` with
`stopAlpha`.}} {{erlang: `cov_importance_test/3` with `stop_alpha`.}} {{ruby: `BartMachine.cov_importance_test` with `stop_alpha:`.}} {{javascript: `bm.covImportanceTest` with `stopAlpha`.}} {{swift: `Bart.covImportanceTest` with `stopAlpha:`.}} {{python: `bm.cov_importance_test` with `stop_alpha`.}}
{{matlab: `bartmachine.covImportanceTest` with `'StopAlpha'`.}} {{stata: `cov_importance_test` with `stop_alpha()`.}} The tests above build all the null
models, as R's vignette does.

<!-- only swift -->
#### Is a linear model enough?
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab -->
### Is a linear model enough?
<!-- end only -->
<!-- only go rust java csharp php erlang swift -->

The {{go java csharp php swift: package}} {{rust: crate}} {{erlang: application}} can also check an assumption of the *linear* model: that the
response is a linear function of the predictors. {{linearity_test}}, R's `linearity_test`, fits a linear model, builds a model of its residuals and
runs the test of all covariates of *Does a variable matter?* on that model: if the residuals can be predicted from the predictors, the relationship is
not linear.

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{p_value := LinearityP}} = bartmachine:linearity_test(X, Y, Options(1, 4, #{num_permutations => 100})),
io:format("p_val =  ~s~n", [Show(R7(LinearityP))]).
```
<!-- end only -->
<!-- only rust -->
```rust
let linearity = options.clone().seed(1).num_chains(4).linearity_test(&x, &y, 100, None)?;
println!("p_val =  {}", r7(linearity.p_value));
```
<!-- end only -->
<!-- only go -->
```go
linearity := Must(bartmachine.LinearityTest(ctx, x, y, options(1, 4), 100, 0))
fmt.Println("p_val = ", R7(linearity.PValue))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
<!-- R: 2239 -->
<!-- end only -->
<!-- only swift -->
```swift
let linearity = try Bart.linearityTest(x, y, options: options, numPermutations: 100, run: run)
print("p_val = \(Report.signif(linearity.pValue, 7))")
```
<!-- end only -->
<!-- only php -->
```php
$linearity = Bart::linearityTest($x, $y, new Options(numChains: 4, seed: 1), 100, null, $threads);
echo 'p_val = ', Report::signif($linearity->pValue, 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
PermutationTestResult linearity = Bart.LinearityTest(x, y, new BartOptions { NumChains = 4, Seed = 1 }, 100, double.NaN, threads);
Console.WriteLine($"p_val = {Report.Signif(linearity.PValue, 7)}");
```
<!-- end only -->
<!-- only java -->
```java
PermutationTest linearity = Bart.linearityTest(x, y, BartOptions.builder().numChains(4).seed(1).build(), 100, Double.NaN, run);
System.out.println("p_val = " + Report.signif(linearity.pValue(), 7));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
None of the 100 models built on permuted residuals predicted them as well as the model built on the actual residuals, which gives the smallest $p$
value possible with 100 permutations, $1/101 < 0.01$. So a linear model misses part of the relationship between the automobile features and the log
price.
<!-- end only -->
<!-- only ruby javascript python matlab -->
The {{ruby: gem}} {{javascript python: package}} {{matlab: toolbox}} can also check an assumption of the *linear* model: that the response is a linear
function of the predictors. R's `linearity_test`, {{linearity_test}} here, fits a linear model, builds a model of its residuals and compares its fit
with that of models of null draws of the residuals, as the test of all covariates (see *Does a variable matter?*) does. The null draws are not
permutations but sign flips: each residual keeps its record and its size, divided by $\sqrt{1 - h_i}$ with $h_i$ its leverage, and gets a random sign,
and the regression on the design is taken once more. If the noise is independent and symmetric about 0, a random sign does not change its
distribution, whatever its variance, so the test keeps its level when the noise has unequal variances, which permuting the residuals does not (the
wild bootstrap, Wu 1986, Mammen 1993; a sign-flip test, Hemerik, Goeman and Finos 2020). The scaling gives each record the variance of its noise again
(Davidson and Flachaire 2008), and the second regression makes the draws orthogonal to the design, as the residuals are (Freedman and Lane 1983);
without it the null models fitted the linear trend that the draws had, and the test was conservative.
<!-- end only -->
<!-- only ruby javascript python matlab -->

<!-- end only -->
<!-- only matlab -->
```matlab
linearity = bartmachine.linearityTest(X, y, 'NumPermutations', 100, 'Seed', 1, 'NumChains', 4);
fprintf('p value: %.8f\n', linearity.PValue);
check(2239, 'pval', linearity.PValue);
```

<!-- end only -->
<!-- only python -->
```python
linearity = bm.linearity_test(X, y, num_permutations=100, seed=1, num_chains=4)
check(2239, pval=linearity.p_value)
linearity.p_value
```
<!-- end only -->
<!-- only python matlab -->
<!-- R: 2239 -->
<!-- end only -->
<!-- only javascript -->
```js
const linearity = await bm.linearityTest(X, y, { numPermutations: 100, seed: 1, numChains: 4 });
check(2239, { pval: linearity.pValue });
console.log(linearity.pValue);
```
<!-- end only -->
<!-- only ruby -->
```ruby
linearity = BartMachine.linearity_test(x, y, num_permutations: 100, seed: 1, num_chains: 4, num_threads: THREADS)
check(2239, pval: linearity.p_value)
p linearity.p_value
```
<!-- end only -->
<!-- only ruby javascript python matlab -->

None of the 100 models of null draws predicted them as well as the model of the actual residuals ($p = 1/101$, the smallest $p$ value possible with
100 draws): a linear model misses part of the relationship.
<!-- end only -->

<!-- only swift -->
### Partial dependence
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Partial dependence
<!-- end only -->

How does $x_j$ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

<!-- only swift -->
    f_j(x_j) = E over x_-j of f(x_j, x_-j) = ∫ f(x_j, x_-j) dP(x_-j)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
$$f_j(x_j) = \mathbb{E}_{\mathbf{x}_{-j}}\left[f(x_j, \mathbf{x}_{-j})\right]$$
<!-- end only -->

is estimated by {{go rust java csharp php erlang ruby javascript python matlab stata: $\hat{f}_j(x_j)}} {{swift: f̂_j(x_j)}} = {{go rust java csharp php erlang ruby javascript python matlab stata: \frac{1}{n} \sum_{i=1}^n \hat{f}(x_j, \mathbf{x}_{-j,i})$,}}
{{swift: (1/n) Σ_i f̂(x_j, x_-j,i),}} the average prediction over the training data with {{go rust java csharp php erlang ruby javascript python
matlab stata: $x_j$}} {{swift: x_j}} set to a value. As BART has a posterior distribution, each draw gives such an average, and their quantiles are
credible bands. R's `pd_plot` evaluates it at the 5th, 10th, 20th, ..., 90th and 95th percentiles of the {{go erlang: predictor, which `Quantile`
computes}} {{rust ruby: predictor, which `quantile` computes}} {{java: predictor, which `Quantiles.of` computes}} {{csharp: predictor, which
`Report.Quantiles` computes}} {{php: predictor, which `Report::quantiles` computes}} {{javascript: predictor (`bm.plots.PD_QUANTILES`), which
`quantile` computes}} {{swift: predictor, which `Report.quantiles` computes}} {{python: predictor (`bm.plots.PD_QUANTILES`), which NumPy's `quantile`
computes}} {{matlab: predictor, which `quantile7` computes}} {{stata: predictor,}} as {{go rust java csharp php erlang ruby javascript swift python
matlab: R's `quantile` does:}} {{stata: [`pd_plot`](help:pd_plot) does, which also draws it:}}

<!-- only stata -->
```stata
pd_plot horsepower
matrix PD = r(pd)
display "the price at the 5% quantile: " %6.0f exp(PD[1,2]) ", at the 95% quantile: " %6.0f exp(PD[rowsof(PD),2])
pd_plot stroke
```
<!-- end only -->
<!-- only matlab -->
```matlab
levels = [0.05 0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8 0.9 0.95];
pdPlot(bart_machine_cv, X, 'horsepower', unique(quantile7(X.horsepower, levels)));
pdPlot(bart_machine_cv, X, 'stroke', unique(quantile7(X.stroke, levels)));
% the means over the draws, as R's: by the engine, which adds in R's order
pd = pdPlot(bart_machine_cv, X, 'horsepower', quantile7(X.horsepower, [0.05 0.95]), 'Plot', false);
prices = exp(bartmachine.internal.reduce(pd.Averages, 2, true))';
fprintf('price at the 5%% and 95%% quantiles of horsepower: %.0f and %.0f\n', round(prices / 10) * 10);
check(2296, 'prices', prices);
```

<!-- end only -->
<!-- only python -->
```python
fig, axes = plt.subplots(1, 2, figsize=(12, 5))
for ax, feature in zip(axes, ["horsepower", "stroke"]):
    values = np.unique(np.quantile(X[feature], bm.plots.PD_QUANTILES))
    bart_machine_cv.pd_plot(X, feature, values, ax=ax)
horsepower = np.quantile(X["horsepower"], [0.05, 0.95])
prices = np.exp(reduce(bart_machine_cv.pd_plot(X, "horsepower", horsepower, plot=False).averages, True, True, False))   # the means over the draws, as R's
check(2296, prices=prices)
prices.round(-1)
```
<!-- end only -->
<!-- only python matlab stata -->
<!-- R: 2296 -->
<!-- end only -->
<!-- only swift -->
```swift
let levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95]
for feature in ["horsepower", "stroke"] {
    let at = Report.quantiles(xFrame.numbers(feature), levels)
    let pd = try bartMachineCv.pdPlot(x, j: feature, values: at)
    try Report.save(pd.figure!, "pd_\(feature).png", 600, 450)
    let average = pd.averages.rowMeans
    let dollars = NumberFormatter()
    dollars.numberStyle = .decimal
    dollars.maximumFractionDigits = 0
    print("\(feature) from \(Report.round(at[0], 2)) to \(Report.round(at.last!, 2)): price from $\(dollars.string(from: NSNumber(value: exp(average[0])))!) "
          + "to $\(dollars.string(from: NSNumber(value: exp(average.last!)))!)")
}
```
<!-- end only -->
<!-- only javascript -->
```js
for (const feature of ["horsepower", "stroke"]) {
  const values = [...new Set(bm.plots.PD_QUANTILES.map((p) => quantile(X[feature], p)))];
  await (await bartMachineCv.pdPlot(X, feature, values)).figure.save(`images/pd_${feature}.png`, { width: 600, height: 450 });
}
const horsepower = [0.05, 0.95].map((p) => quantile(X.horsepower, p));
const pd = (await bartMachineCv.pdPlot(X, "horsepower", horsepower, { plot: false })).averages;
const prices = Array.from(engineReduce(pd, { ofRows: true, mean: true }), Math.exp); // the means over the draws, as R's (by the engine)
check(2296, { prices });
console.log(round(prices, -1));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
Quantile = fun(Values, P) ->
    V = list_to_tuple(lists:sort([A || A <- Values, A =/= nan])),
    H = (tuple_size(V) - 1) * P,
    Below = floor(H),
    element(Below + 1, V) + (H - Below) * (element(min(Below + 2, tuple_size(V)), V) - element(Below + 1, V))
end,
PDPlot = fun(Model, X0, Feature) ->
    Values = [Quantile(Column(Feature, X0), P) || P <- [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95]],
    {ok, #{figure := Figure}} = bartmachine:pd_plot(Model, X0, Feature, Values),
    {ok, Figure}
end,
Save("pd_horsepower.png", PDPlot(CVModel, X, <<"horsepower">>), 800, 600),
Save("pd_stroke.png", PDPlot(CVModel, X, <<"stroke">>), 800, 600).
```
<!-- end only -->
<!-- only php -->
```php
$levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95];
foreach (['horsepower', 'stroke'] as $feature) {
    $at = Report::quantiles($xFrame->numbers($feature), $levels);
    $pd = $bartMachineCv->pdPlot($x, $feature, $at, numThreads: $threads);
    $pd->figure->savePng("$figures/pd_$feature.png", 600, 450);
    $average = $pd->averages->rowMeans();
    printf("%s from %s to %s: price from $%s to $%s\n", $feature, Report::round($at[0], 2), Report::round(end($at), 2),
        number_format(exp($average[0])), number_format(exp(end($average))));
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
double[] levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95];
foreach (string feature in new[] { "horsepower", "stroke" })
{
    double[] at = Report.Quantiles(xFrame.Numbers(feature), levels);
    PartialDependence pd = bartMachineCv.PdPlot(x, feature, at, numThreads: threads);
    pd.Figure!.SavePng(Path.Combine(figures, $"pd_{feature}.png"), 600, 450);
    double[] pdCurve = Bart.RowMeans(pd.Averages);
    double First(int v) => pdCurve[v];
    Console.WriteLine($"{feature} from {Report.Round(at[0], 2)} to {Report.Round(at[^1], 2)}: price from ${Math.Exp(First(0)):N0} to " +
        $"${Math.Exp(First(at.Length - 1)):N0}");
}
```
<!-- end only -->
<!-- only java -->
<!-- helper -->
```java
double[] levels = {0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95};
class Quantiles {
    /** R's quantile(), type 7, without repeated values */
    static double[] of(double[] v, double[] probabilities) {
        double[] s = Arrays.stream(v).filter(d -> !Double.isNaN(d)).sorted().toArray();
        return Arrays.stream(probabilities).map(p -> {
            double h = (s.length - 1) * p;
            int lo = (int) Math.floor(h);
            return lo + 1 < s.length ? s[lo] + (h - lo) * (s[lo + 1] - s[lo]) : s[lo];
        }).distinct().toArray();
    }
}
```

```java
for (String feature : List.of("horsepower", "stroke")) {
    double[] at = Quantiles.of(xFrame.numbers(feature), levels);
    PartialDependence pd = bartMachineCv.pdPlot(x, feature, at);
    pd.figure().savePng(figures.resolve("pd_" + feature + ".png"), 600, 450);
    double[] average = pd.averages().rowMeans();
    System.out.printf("%s from %s to %s: price from $%,.0f to $%,.0f%n", feature, Report.round(at[0], 2), Report.round(at[at.length - 1], 2),
            Math.exp(average[0]), Math.exp(average[average.length - 1]));
}
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
fn quantile(values: &[f64], p: f64) -> f64 {
    let mut v: Vec<f64> = values.iter().copied().filter(|v| !v.is_nan()).collect();
    v.sort_by(f64::total_cmp);
    let h = (v.len() - 1) as f64 * p;
    let below = h.floor() as usize;
    v[below] + (h - h.floor()) * (v[(below + 1).min(v.len() - 1)] - v[below])
}
fn pd_plot(model: &Model, x: &Table, values_of: &[f64], feature: &str) -> bartmachine::Result<Vec<u8>> {
    let levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95];
    let values: Vec<f64> = levels.iter().map(|&p| quantile(values_of, p)).collect();
    model.pd_plot(x, feature, &values, 0.95, true)?.figure.unwrap().png(800, 600, 1.0)
}
```

```rust
let complete_x = automobile.rows(&complete);
std::fs::write("pd_horsepower.png", pd_plot(&bart_machine_cv.model, &x, &complete_x.numbers("horsepower"), "horsepower")?)?;
std::fs::write("pd_stroke.png", pd_plot(&bart_machine_cv.model, &x, &complete_x.numbers("stroke"), "stroke")?)?;
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
func Quantile(values []float64, p float64) float64 {
	var v []float64
	for _, value := range values {
		if !math.IsNaN(value) {
			v = append(v, value)
		}
	}
	slices.Sort(v)
	h := float64(len(v)-1) * p
	below := int(math.Floor(h))
	return v[below] + (h-math.Floor(h))*(v[min(below+1, len(v)-1)]-v[below])
}

func PDPlot(ctx context.Context, model *bartmachine.Model, x *bartmachine.Table, valuesOf []float64, feature string) (*bartmachine.Figure, error) {
	var values []float64
	for _, p := range []float64{0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95} {
		values = append(values, Quantile(valuesOf, p))
	}
	dependence, err := model.PdPlot(ctx, x, feature, values, 0.95, true)
	if err != nil {
		return nil, err
	}
	return dependence.Figure, nil
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only javascript -->
![horsepower](images/pd_horsepower.png) ![stroke](images/pd_stroke.png)
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only go -->
```go
completeRows := automobile.Rows(complete)
figure, err = PDPlot(ctx, bartMachineCV.Model, x, completeRows.Column("horsepower").Numbers, "horsepower")
SavePNG("pd_horsepower.png", figure, err, 800, 600)
figure, err = PDPlot(ctx, bartMachineCV.Model, x, completeRows.Column("stroke").Numbers, "stroke")
SavePNG("pd_stroke.png", figure, err, 800, 600)
```
<!-- end only -->
<!-- only go java csharp php javascript swift -->

<!-- end only -->
<!-- only go rust erlang -->
![Partial dependence of horsepower](vignette/pd_horsepower.png) ![Partial dependence of stroke](vignette/pd_stroke.png)
<!-- end only -->
<!-- only java csharp php -->
![Partial dependence on horsepower](vignette-figures/pd_horsepower.png) ![Partial dependence on stroke](vignette-figures/pd_stroke.png)
<!-- end only -->
<!-- only ruby -->
![Partial dependence on horsepower](images/vignette_pd_horsepower.png) ![Partial dependence on stroke](images/vignette_pd_stroke.png)
<!-- end only -->
<!-- only swift -->
![Partial dependence on horsepower](pd_horsepower.png) ![Partial dependence on stroke](pd_stroke.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby swift -->

<!-- end only -->
Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear. {{python: `averages` of what `pd_plot` returns is the average for every posterior draw (values $\times$ draws), for custom plots; R's `prop_data`,
a random share of the rows, is a subset of the rows here.}} {{matlab: `pdPlot` also returns the average for every posterior draw (`Averages`, values
$\times$ draws), for custom plots; R's `prop_data`, a random share of the rows, is a subset of the rows here.}}

<!-- only java csharp php swift -->
The averages of every draw are {{java: the rows of `pd`}} {{csharp swift: in `pd`}} {{php: in
`$pd`}} (a row per value and a column per draw), for plots of your own.
<!-- end only -->
<!-- only ruby javascript -->
{{partial_dependence}} returns the average for every posterior draw (a row per value and a column per draw), for plots of your own; R's `prop_data`, a
random share of the rows, is a subset of the rows here.
<!-- end only -->
<!-- only java csharp php ruby javascript swift -->

<!-- end only -->
<!-- only swift -->
### Drawing the trees
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Drawing the trees
<!-- end only -->

The sections above summarize a model over all its trees. The trees themselves can be drawn: with {{print_tree_illustrations}}, a fit draws, after the model is built, the trees of every
posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`, `BART_sample_00002.png`, and so on, in the place of files of these names. A default model would
write 1,000 pictures of 50 trees, and a picture grows wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with
three trees and four posterior samples:

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
bartmachine.bartMachine(X, y, 'NumTrees', 3, 'NumSamples', 4, 'NumChains', 1, 'Seed', 10, 'PrintTreeIllustrations', true);
pictures = dir('BART_sample_*.png');
disp({pictures.name}');
[picture, colors] = imread('BART_sample_00001.png');
figure(); image(picture); colormap(colors); axis image off
delete('BART_sample_*.png');
```
<!-- end only -->
<!-- only python -->
```python
from IPython.display import Image

bm.bart_machine(X, y, num_trees=3, num_samples=4, num_chains=1, seed=10, print_tree_illustrations=True)
pictures = sorted(Path(".").glob("BART_sample_*.png"))
print([p.name for p in pictures])
picture = Image(pictures[0].read_bytes())
for p in pictures:
    p.unlink()
picture
```
<!-- end only -->
<!-- only swift -->
```swift
var drawnOptions = BartOptions()
(drawnOptions.numTrees, drawnOptions.numSamples, drawnOptions.numChains, drawnOptions.seed) = (3, 4, 1, 10)
var drawing = run
drawing.printTreeIllustrations = true
_ = try Bart.bartMachine(x, .numeric(y), options: drawnOptions, run: drawing)
let pictures = try FileManager.default.contentsOfDirectory(atPath: ".").filter { $0.hasPrefix("BART_sample_") }.sorted()
print(pictures.joined(separator: " "))
let picture = figures.appendingPathComponent("tree_illustrations.png")
try? FileManager.default.removeItem(at: picture)
try FileManager.default.moveItem(atPath: pictures[0], toPath: picture.path)
for name in pictures.dropFirst() { try FileManager.default.removeItem(atPath: name) }
```
<!-- end only -->
<!-- only javascript -->
```js
await bm.bartMachine(X, y, { numTrees: 3, numSamples: 4, numChains: 1, seed: 10, printTreeIllustrations: true });
const pictures = readdirSync(".").filter((name) => name.startsWith("BART_sample_")).sort();
console.log(pictures.join(" "));
renameSync(pictures[0], "images/tree_illustrations.png");
for (const name of pictures.slice(1)) unlinkSync(name);
```
<!-- end only -->
<!-- only ruby -->
```ruby
BartMachine.bart_machine(x, y, num_trees: 3, num_samples: 4, num_chains: 1, seed: 10, print_tree_illustrations: true)
pictures = Dir["BART_sample_*.png"].sort
puts pictures.join(" ")
File.rename(pictures.first, File.join(IMAGES, "vignette_tree_illustrations.png"))
File.delete(*pictures.drop(1))
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, _} = bartmachine:bart_machine(X, Y, Options(10, 1, #{num_trees => 3, num_samples => 4, print_tree_illustrations => true})),
Pictures = filelib:wildcard("BART_sample_*.png"),
io:format("~s~n", [lists:join(" ", Pictures)]),
ok = file:rename(hd(Pictures), "guides/vignette/tree_illustrations.png"),
[ok = file:delete(Name) || Name <- tl(Pictures)].
```
<!-- end only -->
<!-- only php -->
```php
Bart::bartMachine($x, $y, new Options(numTrees: 3, numSamples: 4, numChains: 1, seed: 10), $threads, printTreeIllustrations: true);
$pictures = glob('BART_sample_*.png');
echo implode(' ', $pictures), "\n";
rename($pictures[0], "$figures/tree_illustrations.png");
array_map(unlink(...), array_slice($pictures, 1));
```
<!-- end only -->
<!-- only csharp -->
```csharp
Bart.BartMachine(x, y, new BartOptions { NumTrees = 3, NumSamples = 4, NumChains = 1, Seed = 10 }, threads, printTreeIllustrations: true).Dispose();
string[] pictures = Directory.GetFiles(".", "BART_sample_*.png").Select(file => Path.GetFileName(file)).Order(StringComparer.Ordinal).ToArray();
Console.WriteLine(string.Join(" ", pictures));
File.Move(pictures[0], Path.Combine(figures, "tree_illustrations.png"), true);
Array.ForEach(pictures[1..], File.Delete);
```
<!-- end only -->
<!-- only java -->
```java
Bart.bartMachine(x, Response.numeric(y), BartOptions.builder().numTrees(3).numSamples(4).numChains(1).seed(10).build(), run.withPrintTreeIllustrations(true)).close();
List<Path> pictures;
try (var files = Files.newDirectoryStream(Path.of(""), "BART_sample_*.png")) {
    pictures = StreamSupport.stream(files.spliterator(), false).sorted().toList();
}
System.out.println(pictures);
Files.move(pictures.get(0), figures.resolve("tree_illustrations.png"), StandardCopyOption.REPLACE_EXISTING);
for (Path picture : pictures.subList(1, pictures.size())) {
    Files.delete(picture);
}
```
<!-- end only -->
<!-- only rust -->
```rust
let drawing = options.clone().num_trees(3).num_samples(4).num_chains(1).seed(10).print_tree_illustrations(true);
drawing.bart_machine(&x, &y)?;
let pictures: Vec<String> = (1..=4).map(|g| format!("BART_sample_{g:05}.png")).collect();
println!("{} {:?}", pictures.join(" "), pictures.iter().all(|name| Path::new(name).exists()));
std::fs::rename(&pictures[0], "tree_illustrations.png")?;
for name in &pictures[1..] {
    std::fs::remove_file(name)?;
}
```
<!-- end only -->
<!-- only go -->
```go
drawing := func(o *bartmachine.Options) {
	o.NumTrees, o.NumSamples, o.PrintTreeIllustrations = 3, 4, true
}
Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(10, 1, drawing)))
pictures := Must(filepath.Glob("BART_sample_*.png"))
fmt.Println(strings.Join(pictures, " "))
if err := os.Rename(pictures[0], filepath.Join("docs", "vignette", "tree_illustrations.png")); err != nil {
	panic(err)
}
for _, name := range pictures[1:] {
	os.Remove(name)
}
```
<!-- end only -->
<!-- only go rust java csharp php erlang swift -->
<!-- output -->
<!-- end only -->

<!-- only javascript -->
![The trees of the first posterior sample](images/tree_illustrations.png)
<!-- end only -->
<!-- only ruby -->
![The trees of the first posterior sample](images/vignette_tree_illustrations.png)
<!-- end only -->
<!-- only go rust erlang -->
![The trees of the first posterior sample](vignette/tree_illustrations.png)
<!-- end only -->
<!-- only java csharp php -->
![The trees of the first posterior sample](vignette-figures/tree_illustrations.png)
<!-- end only -->
<!-- only swift -->
![The trees of the first posterior sample](tree_illustrations.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->

<!-- end only -->
A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches a leaf (blue). A nominal predictor is split
through the indicators of its levels, so `wheel_drive_fwd <= 0` sends the cars without front-wheel drive to the left. For regression, the value of a leaf is on the scale of the response (here
the logarithm of the price), as if its tree were the whole model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice
($m - 1$ times) the middle of the range of $y$, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a model that handles missing
values, the picture does not show the side to which a split sends them; {{extract_raw_node_data}} returns it, with everything else about the nodes.

The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts, censoring, heteroskedastic noise), whose picture has the
trees of $f$ only, and for the model that the cross-validated fit finally builds. Models of more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles)
refuse it. {{javascript: So does the package in a browser, which has no files to write to.}}

<!-- only swift -->
## Missing data and variable selection
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Missing data and variable selection
<!-- end only -->

This section fits models to data with missing values and selects the predictors that matter (the methods are in *Missing data in bartMachine* and *Variable selection by permutation* above).

<!-- only swift -->
### Incorporating missing data
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Incorporating missing data
<!-- end only -->

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich {{go rust java csharp php
erlang ruby javascript swift stata: 2015):}} {{python: 2015), with `use_missing_data=True`:}} {{matlab: 2015): with `'UseMissingData', true`,}} a
splitting rule sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. {{stata: In {{lang}}
`use_missing_data` turns this on (without it, a missing predictor is an error).}} With {{missing_indicators}}, indicators of the missing values are added to
the predictors. A model of all 201 automobiles:

<!-- only stata -->
```stata
import delimited using "`data'/automobile.csv", clear
bart_machine log_price `predictors', use_missing_data missing_indicators seed(1) threads(4) name(missing) nolog
```
<!-- end only -->
<!-- only matlab -->
```matlab
automobileAll = readCsv(fullfile(DATA, 'automobile.csv'));
[X, y] = withoutField(automobileAll, 'log_price');
bart_machine = bartmachine.bartMachine(X, y, 'UseMissingData', true, 'MissingIndicators', true, 'Seed', 1, 'NumThreads', 4);
showSummary(bart_machine, 2419);
```
<!-- end only -->
<!-- only python -->
```python
automobile_all = read("automobile.csv")
y = automobile_all["log_price"].to_numpy()
X = automobile_all.drop(columns="log_price")
bart_machine = bm.bart_machine(X, y, use_missing_data=True, missing_indicators=True, seed=1, num_threads=4)
print(f"Missing data feature ON: n = {len(y)}, p = {len(bart_machine.features)}")
summary(bart_machine, 2419)
```
<!-- end only -->
<!-- only swift -->
```swift
let automobileAll = try Frame.read(data.appendingPathComponent("automobile.csv"))
let yAll = automobileAll.numbers("log_price")
let xAllFrame = automobileAll.without("log_price")
let xAll = try xAllFrame.table()
var missingOptions = options
missingOptions.useMissingData = true
missingOptions.missingIndicators = true
missingOptions.numChains = 0
let bartMachineMissing = try Bart.bartMachine(xAll, .numeric(yAll), options: missingOptions, run: run)
```
<!-- end only -->
<!-- only javascript -->
```js
const automobileAll = readCsv(`${DATA}/automobile.csv`);
y = automobileAll.log_price;
X = without(automobileAll, "log_price");
bartMachine = await bm.bartMachine(X, y, { useMissingData: true, missingIndicators: true, seed: 1, numThreads: 4 });
summary(bartMachine, 2419);
```
<!-- end only -->
<!-- only ruby -->
```ruby
automobile_all = read("automobile.csv")
y = automobile_all["log_price"]
x = without(automobile_all, "log_price")
bart_machine = BartMachine.bart_machine(x, y, use_missing_data: true, missing_indicators: true, seed: 1, num_threads: 4)
puts "Missing data feature ON: n = #{y.size}, p = #{bart_machine.features.size}"
summary(bart_machine, 2419)
```
<!-- end only -->
<!-- only erlang -->
```erlang
XAll = Without([<<"log_price">>], Automobile),
YAll = Column(<<"log_price">>, Automobile),
{ok, BartMachineMissing} = bartmachine:bart_machine(XAll, YAll, Options(1, 0, #{num_threads => 4, use_missing_data => true, missing_indicators => true})),
ok = bartmachine:print(BartMachineMissing).
```
<!-- end only -->
<!-- only php -->
```php
$automobileAll = Frame::read("$data/automobile.csv");
$yAll = $automobileAll->numbers('log_price');
$xAllFrame = $automobileAll->without('log_price');
$xAll = $xAllFrame->table();
$bartMachineMissing = Bart::bartMachine($xAll, $yAll, new Options(seed: 1, useMissingData: true, missingIndicators: true), $threads);
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame automobileAll = Frame.Read(Path.Combine(data, "automobile.csv"));
double[] yAll = automobileAll.Numbers("log_price");
Frame xAllFrame = automobileAll.Without("log_price");
BartData xAll = xAllFrame.Table();
BartModel bartMachineMissing = Bart.BartMachine(xAll, yAll, new BartOptions { Seed = 1, UseMissingData = true, MissingIndicators = true },
    threads);
```
<!-- end only -->
<!-- only java -->
```java
Frame automobileAll = Frame.read(data.resolve("automobile.csv"));
double[] yAll = automobileAll.numbers("log_price");
Frame xAllFrame = automobileAll.without("log_price");
DataTable xAll = xAllFrame.table();
BartModel bartMachineMissing = Bart.bartMachine(xAll, Response.numeric(yAll),
        BartOptions.builder().seed(1).useMissingData(true).missingIndicators(true).build(), run);
```
<!-- end only -->
<!-- only java csharp php ruby javascript swift matlab -->

<!-- end only -->
<!-- only rust -->
```rust
let x_all = automobile.without(&["log_price"]).table()?;
let y_all = automobile.numbers("log_price");
let bart_machine_missing = options.clone().use_missing_data(true).missing_indicators(true).seed(1).num_threads(4).bart_machine(&x_all, &y_all)?;
println!("{}", bart_machine_missing.summary()?);
```
<!-- end only -->
<!-- only go -->
```go
xAll, yAll := automobile.Without("log_price").Table(), automobile.Column("log_price").Numbers
withIndicators := func(o *bartmachine.Options) { o.UseMissingData, o.MissingIndicators = true, true }
bartMachineMissing := Must(bartmachine.BartMachine(ctx, xAll, bartmachine.Values(yAll), options(1, 0, onFourThreads, withIndicators)))
fmt.Println(Must(bartMachineMissing.Summary()))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 2419 -->
<!-- end only -->
<!-- only swift -->
```swift
print(try bartMachineMissing.summary(), terminator: "")
```
<!-- end only -->
<!-- only php -->
```php
echo $bartMachineMissing->summary();
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.Write(bartMachineMissing.Summary());
```
<!-- end only -->
<!-- only java -->
```java
System.out.print(bartMachineMissing.summary());
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
The model has the 41 rows with missing values, and $p$ rose from 41 to 50. (For the least-squares estimate of $\sigma^2$ in the summary, a missing
value is replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

<!-- only stata -->
```stata
local new_features `e(features)'
local new : list new_features - features_complete
display "`new'"
```
<!-- end only -->
<!-- only matlab -->
```matlab
[Xc, yc] = withoutField(completeRows(automobileAll), 'log_price');
completeModel = bartmachine.bartMachine(Xc, yc, 'NumSamples', 10, 'NumBurnIn', 10, 'Seed', 1);
completeFeatures = completeModel.Features;
newFeatures = bart_machine.Features(~ismember(bart_machine.Features, completeFeatures));
disp(newFeatures)
check(2453, 'names', newFeatures);
```

<!-- end only -->
<!-- only python -->
```python
complete_features = bm.bart_machine(complete(automobile_all).drop(columns="log_price"), complete(automobile_all)["log_price"].to_numpy(), num_samples=10, num_burn_in=10, seed=1).features
new_features = [f for f in bart_machine.features if f not in complete_features]
check(2453, names=new_features)
new_features
```
<!-- end only -->
<!-- only python matlab stata -->
<!-- R: 2453 -->
<!-- end only -->
<!-- only swift -->
```swift
print(bartMachineMissing.featureNames.filter { !bartMachine.featureNames.contains($0) })
```
<!-- end only -->
<!-- only javascript -->
```js
const completeFeatures = (await bm.bartMachine(without(complete(automobileAll), "log_price"), complete(automobileAll).log_price,
  { numSamples: 10, numBurnIn: 10, seed: 1 })).features;
const newFeatures = bartMachine.features.filter((f) => !completeFeatures.includes(f));
check(2453, { names: newFeatures });
console.log(newFeatures);
```
<!-- end only -->
<!-- only ruby -->
```ruby
complete_all = complete(automobile_all)
complete_features = BartMachine.bart_machine(without(complete_all, "log_price"), complete_all["log_price"], num_samples: 10, num_burn_in: 10, seed: 1).features
new_features = bart_machine.features - complete_features
check(2453, names: new_features)
p new_features
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{features := FeaturesBefore}} = bartmachine:info(BartMachine),
{ok, #{features := FeaturesMissing}} = bartmachine:info(BartMachineMissing),
io:format("~s~n", [lists:join(" ", FeaturesMissing -- FeaturesBefore)]).
```
<!-- end only -->
<!-- only php -->
```php
echo implode(', ', array_diff($bartMachineMissing->featureNames, $bartMachine->featureNames)), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine(string.Join(", ", bartMachineMissing.FeatureNames.Except(bartMachine.FeatureNames)));
```
<!-- end only -->
<!-- only java -->
```java
List<String> added = new ArrayList<>(bartMachineMissing.featureNames());
added.removeAll(bartMachine.featureNames());
System.out.println(added);
```
<!-- end only -->
<!-- only rust -->
```rust
let before = bart_machine.feature_names();
let new: Vec<String> = bart_machine_missing.feature_names().into_iter().filter(|f| !before.contains(f)).collect();
println!("{}", new.join(" "));
```
<!-- end only -->
<!-- only go -->
```go
var newFeatures []string
for _, feature := range bartMachineMissing.FeatureNames() {
	if !slices.Contains(bartMachine.FeatureNames(), feature) {
		newFeatures = append(newFeatures, feature)
	}
}
fmt.Println(strings.Join(newFeatures, " "))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only swift -->
<!-- output -->
<!-- end only -->
<!-- only csharp php -->
<!-- output -->
<!-- end only -->
<!-- only java -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift -->

<!-- end only -->
<!-- only java php swift -->
The first two are levels of `engine_location` and `engine_type` that occur only in the rows with missing values, the next two levels of `fuel_system`,
and the last five indicate missing values of the five predictors that have them.

<!-- end only -->
Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

<!-- only stata -->
```stata
bart_machine log_price `predictors', use_missing_data seed(1) num_chains(4) threads(`threads') name(missing2) nolog
predict lo hi in 20, credible
list lo hi in 20
```
<!-- end only -->
<!-- only matlab -->
```matlab
bart_machine = bartmachine.bartMachine(X, y, 'UseMissingData', true, 'Seed', 1, 'NumChains', 4);
x_star = rowsOf(X, 20);
before = calcCredibleIntervals(bart_machine, x_star);
x_star.curb_weight = NaN;
x_star.symboling = NaN;
after = calcCredibleIntervals(bart_machine, x_star);
fprintf('%.2f %.2f\n', before, after);
check(2486, 'ci', before); check(2494, 'ci', after);
```
<!-- end only -->
<!-- only python -->
```python
bart_machine = bm.bart_machine(X, y, use_missing_data=True, seed=1, num_chains=4)
x_star = X.iloc[[19]].copy()
print(bart_machine.calc_credible_intervals(x_star).round(2))
check(2486, ci=bart_machine.calc_credible_intervals(x_star))
x_star[["curb_weight", "symboling"]] = np.nan
print(bart_machine.calc_credible_intervals(x_star).round(2))
check(2494, ci=bart_machine.calc_credible_intervals(x_star))
```
<!-- end only -->
<!-- only javascript -->
```js
bartMachine = await bm.bartMachine(X, y, { useMissingData: true, seed: 1, numChains: 4 });
const xStar = rows(X, [19]);
let ciStar = await bartMachine.calcCredibleIntervals(xStar);
check(2486, { ci: ciStar.row(0) });
console.log(round(ciStar.row(0), 2));
xStar.curb_weight = [null];
xStar.symboling = [null];
ciStar = await bartMachine.calcCredibleIntervals(xStar);
check(2494, { ci: ciStar.row(0) });
console.log(round(ciStar.row(0), 2));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, BartMachineMissing2} = bartmachine:bart_machine(XAll, YAll, Options(1, 4, #{use_missing_data => true})),
XStar = Rows([20], XAll),
{ok, CIStar} = bartmachine:calc_credible_intervals(BartMachineMissing2, XStar),
io:format("~s~n", [Ends(CIStar, 2)]).
```
<!-- end only -->
<!-- only rust -->
```rust
let bart_machine = options.clone().use_missing_data(true).seed(1).num_chains(4).bart_machine(&x_all, &y_all)?;
let mut x_star = automobile.rows(&[19]).without(&["log_price"]);
println!("{}", ends(&bart_machine.calc_credible_intervals(&x_star.table()?, 0.95)?, 2));
```
<!-- end only -->
<!-- only go -->
```go
missingData := func(o *bartmachine.Options) { o.UseMissingData = true }
bartMachine = Must(bartmachine.BartMachine(ctx, xAll, bartmachine.Values(yAll), options(1, 4, missingData)))
xStar := automobile.Rows([]int{19}).Without("log_price")
fmt.Println(Ends(Must(bartMachine.CalcCredibleIntervals(ctx, xStar.Table(), 0.95)), 2))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
<!-- R: 2486 -->
<!-- end only -->
<!-- only swift -->
```swift
missingOptions.missingIndicators = false
let bartMachineMissing2 = try Bart.bartMachine(xAll, .numeric(yAll), options: missingOptions, run: run)
let xStar = xAllFrame.rows([19])
let before = try bartMachineMissing2.calcCredibleIntervals(try xStar.table(), confLevel: 0.95)
print("ci_lower ci_upper\n\(Report.round(before.lower[0], 2)) \(Report.round(before.upper[0], 2))")
```
<!-- end only -->
<!-- only php -->
```php
$bartMachineMissing2 = Bart::bartMachine($xAll, $yAll, new Options(numChains: 4, seed: 1, useMissingData: true), $threads);
$xStar = $xAllFrame->selectRows([19]);
$before = $bartMachineMissing2->calcCredibleIntervals($xStar->table(), 0.95);
echo "ci_lower ci_upper\n", Report::round($before->lower[0], 2), ' ', Report::round($before->upper[0], 2), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartModel bartMachineMissing2 = Bart.BartMachine(xAll, yAll, new BartOptions { NumChains = 4, Seed = 1, UseMissingData = true }, threads);
Frame xStar = xAllFrame.SelectRows(19);
Intervals before = bartMachineMissing2.CalcCredibleIntervals(xStar.Table(), 0.95);
Console.WriteLine($"ci_lower ci_upper\n{Report.Round(before.Lower[0], 2)} {Report.Round(before.Upper[0], 2)}");
```
<!-- end only -->
<!-- only java -->
```java
BartModel bartMachineMissing2 = Bart.bartMachine(xAll, Response.numeric(yAll), BartOptions.builder().numChains(4).seed(1).useMissingData(true).build(),
        run);
Frame xStar = xAllFrame.rows(19);
Intervals before = bartMachineMissing2.calcCredibleIntervals(xStar.table(), 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(before.lower()[0], 2) + " " + Report.round(before.upper()[0], 2));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
preserve
replace curb_weight = . in 20
replace symboling = . in 20
predict lo_m hi_m in 20, credible
list lo_m hi_m in 20
restore
```
<!-- end only -->
<!-- only matlab -->
<!-- R: 2486 2494 -->
<!-- end only -->
<!-- only erlang -->
```erlang
XStarMissing = [case Name of <<"curb_weight">> -> {Name, [nan]}; <<"symboling">> -> {Name, [nan]}; _ -> C end || {Name, _} = C <- XStar],
{ok, CIStarMissing} = bartmachine:calc_credible_intervals(BartMachineMissing2, XStarMissing),
io:format("~s~n", [Ends(CIStarMissing, 2)]).
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift matlab -->

<!-- end only -->
<!-- only rust -->
```rust
for (name, column) in x_star.names.iter().zip(x_star.columns.iter_mut()) {
    if name == "curb_weight" || name == "symboling" {
        *column = Column::Numbers(vec![f64::NAN]);
    }
}
println!("{}", ends(&bart_machine.calc_credible_intervals(&x_star.table()?, 0.95)?, 2));
```
<!-- end only -->
<!-- only go -->
```go
for j := range xStar {
	if xStar[j].Name == "curb_weight" || xStar[j].Name == "symboling" {
		xStar[j].Numbers = []float64{math.NaN()}
	}
}
fmt.Println(Ends(Must(bartMachine.CalcCredibleIntervals(ctx, xStar.Table(), 0.95)), 2))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift stata -->
<!-- R: 2494 -->
<!-- end only -->
<!-- only swift -->
```swift
let after = try bartMachineMissing2.calcCredibleIntervals(try xStar.withMissing("curb_weight", "symboling").table(), confLevel: 0.95)
print("ci_lower ci_upper\n\(Report.round(after.lower[0], 2)) \(Report.round(after.upper[0], 2))")
```
<!-- end only -->
<!-- only php -->
```php
$after = $bartMachineMissing2->calcCredibleIntervals($xStar->withMissing('curb_weight', 'symboling')->table(), 0.95);
echo "ci_lower ci_upper\n", Report::round($after->lower[0], 2), ' ', Report::round($after->upper[0], 2), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Intervals after = bartMachineMissing2.CalcCredibleIntervals(xStar.WithMissing("curb_weight", "symboling").Table(), 0.95);
Console.WriteLine($"ci_lower ci_upper\n{Report.Round(after.Lower[0], 2)} {Report.Round(after.Upper[0], 2)}");
```
<!-- end only -->
<!-- only java -->
```java
Intervals after = bartMachineMissing2.calcCredibleIntervals(xStar.withMissing("curb_weight", "symboling").table(), 0.95);
System.out.println("ci_lower ci_upper\n" + Report.round(after.lower()[0], 2) + " " + Report.round(after.upper()[0], 2));
```
<!-- end only -->
<!-- only go rust erlang stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
To impute missing values instead, do so before fitting.

<!-- only swift -->
### Selecting variables
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Selecting variables
<!-- end only -->

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the $1 - \alpha$ quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. {{stata: [`var_selection_by_permute`](help:var_selection_by_permute) applies them, and
`bartmachine_graph var_selection_by_permute` draws the proportions and the cutoffs of the three rules.}} The models on permuted responses have one chain, as in R:

<!-- only stata -->
```stata
var_selection_by_permute, num_chains(1) nolog
bartmachine_graph var_selection_by_permute
```
<!-- end only -->
<!-- only matlab -->
```matlab
vs = bartmachine.varSelectionByPermute(X, y, 'Model', {'UseMissingData', true, 'Seed', 1, 'NumChains', 1});
rules = {'Local', 'GlobalMax', 'GlobalSe'};
ruleLines = [2524 2534 2540];
for r = 1:3
    chosen = vs.(rules{r});
    [~, which] = ismember(chosen, vs.Features);
    [~, order] = sort(-vs.InclusionProportions(which));   % by their share, largest first
    chosen = chosen(order);
    fprintf('%-10s %s\n', rules{r}, strjoin(chosen, ' '));
    check(ruleLines(r), 'names', chosen);
end
```
<!-- end only -->
<!-- only python -->
```python
vs = bm.var_selection_by_permute(X, y, options=dict(use_missing_data=True, seed=1, num_chains=1))
by_share = lambda names: sorted(names, key=lambda name: -vs.inclusion_proportions[name])
check(2524, names=by_share(vs.local))
check(2534, names=by_share(vs.global_max))
check(2540, names=by_share(vs.global_se))
print(by_share(vs.local))
print(by_share(vs.global_max))
print(by_share(vs.global_se))
```
<!-- end only -->
<!-- only python stata -->
<!-- R: 2524 -->
<!-- end only -->
<!-- only swift -->
```swift
var selectionOptions = missingOptions
selectionOptions.numChains = 1
let vs = try Bart.varSelectionByPermute(xAll, .numeric(yAll), options: selectionOptions, numReplicates: 10, numPermutations: 100, numTrees: 20, run: run)
try Report.save(try Plots.varSelectionByPermute(vs), "variable_selection.png", 1000, 800)
func byInclusion(_ features: [String]) -> [String] {
    features.sorted { vs.inclusion[vs.featureNames.firstIndex(of: $0)!] > vs.inclusion[vs.featureNames.firstIndex(of: $1)!] }
}
print("local:      \(byInclusion(vs.local))")
print("global max: \(byInclusion(vs.globalMax))")
print("global SE:  \(byInclusion(vs.globalSe))")
```
<!-- end only -->
<!-- only javascript -->
```js
const vs = await bm.varSelectionByPermute(X, y, { model: { useMissingData: true, seed: 1, numChains: 1 } });
const byShare = (names) => [...names].sort((a, b) => vs.inclusionProportions[b] - vs.inclusionProportions[a]);
check(2524, { names: byShare(vs.local) });
check(2534, { names: byShare(vs.globalMax) });
check(2540, { names: byShare(vs.globalSe) });
console.log(byShare(vs.local));
console.log(byShare(vs.globalMax));
console.log(byShare(vs.globalSe));
await vs.figure({ numVarPlot: 30 }).save("images/variable_selection.png", { width: 1200, height: 900 });
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, VS} = bartmachine:var_selection_by_permute(XAll, YAll, Options(1, 1, #{use_missing_data => true, num_replicates => 10, num_permutations => 100,
                                                                    num_trees => 20, alpha => 0.05})),
#{features := VSFeatures, inclusion := VSInclusion} = VS,
ByInclusion = fun(Names) ->
    lists:join(" ", [F || {_, F} <- lists:sort(fun({A, _}, {B, _}) -> A >= B end,
                                                [{I, F} || {I, F} <- lists:zip(VSInclusion, VSFeatures), lists:member(F, Names)])])
end,
[io:format("~s: ~s~n", [Rule, ByInclusion(maps:get(Key, VS))]) || {Rule, Key} <- [{"local", local}, {"global max", global_max}, {"global SE", global_se}]],
Save("var_selection.png", bartmachine:plot_var_selection_by_permute(VS, #{}), 1200, 900).
```
<!-- end only -->
<!-- only php -->
```php
$vs = Bart::varSelectionByPermute($xAll, $yAll, new Options(numChains: 1, seed: 1, useMissingData: true), 10, 100, 20, 0.05, $threads);
Plots::varSelectionByPermute($vs)->savePng("$figures/variable_selection.png", 1000, 800);
$inclusion = array_combine($vs->featureNames, $vs->inclusion);
$byInclusion = static function (array $features) use ($inclusion): string {
    usort($features, static fn (string $a, string $b): int => $inclusion[$b] <=> $inclusion[$a]);
    return implode(', ', $features);
};
echo 'local:      ', $byInclusion($vs->local), "\nglobal max: ", $byInclusion($vs->globalMax), "\nglobal SE:  ", $byInclusion($vs->globalSe), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
VariableSelection vs = Bart.VarSelectionByPermute(xAll, yAll, new BartOptions { NumChains = 1, Seed = 1, UseMissingData = true }, 10, 100, 20, 0.05, threads);
Plots.VarSelectionByPermute(vs).SavePng(Path.Combine(figures, "variable_selection.png"), 1000, 800);
IEnumerable<string> ByInclusion(IEnumerable<string> features) => features.OrderByDescending(f => vs.Inclusion[vs.FeatureNames.ToList().IndexOf(f)]);
Console.WriteLine($"local:      {string.Join(", ", ByInclusion(vs.Local))}");
Console.WriteLine($"global max: {string.Join(", ", ByInclusion(vs.GlobalMax))}");
Console.WriteLine($"global SE:  {string.Join(", ", ByInclusion(vs.GlobalSe))}");
```
<!-- end only -->
<!-- only java -->
```java
VariableSelection vs = Bart.varSelectionByPermute(xAll, Response.numeric(yAll), BartOptions.builder().numChains(1).seed(1).useMissingData(true).build(),
        new SelectionOptions(10, 100, 20, 0.05), run);
Plots.varSelectionByPermute(vs, 0).savePng(figures.resolve("variable_selection.png"), 1000, 800);
Comparator<String> byInclusion = Comparator.comparingDouble(f -> -vs.inclusion()[vs.featureNames().indexOf(f)]);
System.out.println("local:      " + vs.local().stream().sorted(byInclusion).toList());
System.out.println("global max: " + vs.globalMax().stream().sorted(byInclusion).toList());
System.out.println("global SE:  " + vs.globalSe().stream().sorted(byInclusion).toList());
```
<!-- end only -->
<!-- only rust -->
```rust
let selection = Selection { num_replicates: 10, num_permutations: 100, num_trees: 20, alpha: 0.05 };
let vs = options.clone().use_missing_data(true).seed(1).num_chains(1).var_selection_by_permute(&x_all, &y_all, selection)?;
let by_inclusion = |rule: &[bool]| {
    let mut chosen: Vec<usize> = (0..rule.len()).filter(|&j| rule[j]).collect();
    chosen.sort_by(|&a, &b| vs.inclusion[b].total_cmp(&vs.inclusion[a]));
    chosen.iter().map(|&j| vs.features[j].clone()).collect::<Vec<_>>().join(" ")
};
println!("local: {}", by_inclusion(&vs.local));
println!("global max: {}", by_inclusion(&vs.global_max));
println!("global SE: {}", by_inclusion(&vs.global_se));
std::fs::write("var_selection.png", plot::var_selection_by_permute(&vs, vs.features.len())?.png(1200, 900, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
selection := bartmachine.Selection{NumReplicates: 10, NumPermutations: 100, NumTrees: 20, Alpha: 0.05}
vs := Must(bartmachine.VarSelectionByPermute(ctx, xAll, bartmachine.Values(yAll), options(1, 1, missingData), selection))
byInclusion := func(names []string) string {
	share := func(name string) float64 { return vs.Inclusion[slices.Index(vs.Features, name)] }
	sorted := slices.Clone(names)
	slices.SortStableFunc(sorted, func(a, b string) int { return cmp.Compare(share(b), share(a)) })
	return strings.Join(sorted, " ")
}
fmt.Println("local:", byInclusion(vs.Local))
fmt.Println("global max:", byInclusion(vs.GlobalMax))
fmt.Println("global SE:", byInclusion(vs.GlobalSE))
figure, err = vs.Plot(len(vs.Features))
SavePNG("var_selection.png", figure, err, 1200, 900)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only matlab -->
<!-- R: 2524 2534 2540 -->
<!-- end only -->
<!-- only python -->
```python
vs.plot(num_var_plot=30).set_size_inches(12, 9)
```
<!-- end only -->
<!-- only swift -->
<!-- output -->
<!-- end only -->
<!-- only csharp php -->
<!-- output -->
<!-- end only -->
<!-- only java -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift python matlab -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->
The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

<!-- end only -->
<!-- only matlab -->
```matlab
bartmachine.plot(vs, 'NumVarPlot', 30);
```
<!-- end only -->
<!-- only go rust erlang -->
![Variable selection](vignette/var_selection.png)
<!-- end only -->
<!-- only java csharp php -->
![Variable selection](vignette-figures/variable_selection.png)
<!-- end only -->
<!-- only ruby -->
![Variable selection](images/vignette_variable_selection.png)
<!-- end only -->
<!-- only javascript -->
![Variable selection](images/variable_selection.png)
<!-- end only -->
<!-- only swift -->
![Variable selection](variable_selection.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
{{python: The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules.}} In the
top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->
How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to $\alpha$ in every setting. This is a property of the rules, not of their
implementation (the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection,
which costs power for weak effects, so the local rule is the one to use when weak effects matter.

<!-- end only -->
Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation, and here it chooses the local rule. The {{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} has it as {{go: `VarSelectionByPermuteCv`,}} {{rust: [`Options::var_selection_by_permute_cv`],}} {{java swift: `Bart.varSelectionByPermuteCv`,}} {{csharp: `Bart.VarSelectionByPermuteCv`,}} {{php: `Bart::varSelectionByPermuteCv`,}} {{erlang: `bartmachine:var_selection_by_permute_cv`,}} {{ruby: `BartMachine.var_selection_by_permute_cv`,}} {{javascript: `bm.varSelectionByPermuteCv`,}} {{python: `bm.var_selection_by_permute_cv`,}} {{matlab: `bartmachine.varSelectionByPermuteCv`,}} {{stata: [`var_selection_by_permute_cv`](help:var_selection_by_permute_cv),}} with R's results; it repeats the selection in every fold, so this page does not run it.

<!-- only swift -->
## Priors and interactions
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Priors and interactions
<!-- end only -->

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

<!-- only swift -->
### Informed prior information on covariates
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Informed prior information on covariates
<!-- end only -->

Prior information about the predictors can be given as {{go rust java csharp php erlang ruby javascript swift: weights,}} {{python: weights
(`cov_prior_vec`),}} {{matlab: weights (`'CovPriorVec'`),}} {{stata: weights (`cov_prior_vec()`),}} which the engine normalizes into probabilities:
covariates believed to matter are then proposed more often for splitting {{go rust java csharp php erlang ruby javascript swift matlab stata: rules.}}
{{python: rules (Bleich et al. 2014).}} We demonstrate with the Friedman (1991) function,

<!-- only swift -->
    y = 10 sin(π x1 x2) + 20 (x3 - 0.5)² + 10 x4 + 5 x5 + ε,   ε ~ N(0, σ²)   (7)
<!-- end only -->
<!-- only java csharp php -->
$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->
$$y = 10 \sin(\pi x_1 x_2) + 20 (x_3 - 0.5)^2 + 10 x_4 + 5 x_5 + \varepsilon, \qquad \varepsilon \sim \mathcal{N}_n(\mathbf{0}, \sigma^2 \mathbf{I}), \tag{7}$$
<!-- end only -->

with 5 predictors that matter and 95 that do not, and $\sigma = 1$: 500 observations for training and 500 for testing (drawn by R with
`set.seed(11)`). We give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
p = 5; p0 = 95;
prior = [10 * ones(1, p), ones(1, p0)];
[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_train.csv')), 'y');
[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_informed_test.csv')), 'y');
rmseOf = @(model, X, y) getfield(bartmachine.regressionErrors(y, predict(model, X)), 'rmse');   % by the engine, as R's

bart_machine = bartmachine.bartMachine(X, y, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
bart_machine_informed = bartmachine.bartMachine(X, y, 'CovPriorVec', prior, 'Sparse', false, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_informed, Xtest, ytest));
check(2680, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(2689, 'rmse', rmseOf(bart_machine_informed, Xtest, ytest));
```
<!-- end only -->
<!-- only python -->
```python
p, p0 = 5, 95
prior = [10] * p + [1] * p0
train = pd.read_csv(DATA / "friedman_informed_train.csv")
test = pd.read_csv(DATA / "friedman_informed_test.csv")
y, X = train["y"].to_numpy(), train.drop(columns="y")
ytest, Xtest = test["y"].to_numpy(), test.drop(columns="y")
rmse = lambda model, X, y: bm.regression_errors(y, model.predict(X))["rmse"]

bart_machine = bm.bart_machine(X, y, sparse=False, seed=1, num_chains=4)
bart_machine_informed = bm.bart_machine(X, y, cov_prior_vec=prior, sparse=False, seed=1, num_chains=4)
print(rmse(bart_machine, Xtest, ytest))
print(rmse(bart_machine_informed, Xtest, ytest))
check(2680, rmse=rmse(bart_machine, Xtest, ytest))
check(2689, rmse=rmse(bart_machine_informed, Xtest, ytest))
```
<!-- end only -->
<!-- only javascript -->
```js
const p = 5, p0 = 95;
const prior = [...Array(p).fill(10), ...Array(p0).fill(1)];
let train = readCsv(`${DATA}/friedman_informed_train.csv`);
let testData = readCsv(`${DATA}/friedman_informed_test.csv`);
y = train.y; X = without(train, "y");
let yTest2 = testData.y, XTest2 = without(testData, "y");

bartMachine = await bm.bartMachine(X, y, { sparse: false, seed: 1, numChains: 4 });
const bartMachineInformed = await bm.bartMachine(X, y, { covPriorVec: prior, sparse: false, seed: 1, numChains: 4 });
const rmseDefault = rmse(await bartMachine.predict(XTest2), yTest2), rmseInformed = rmse(await bartMachineInformed.predict(XTest2), yTest2);
check(2680, { rmse: rmseDefault });
check(2689, { rmse: rmseInformed });
console.log(rmseDefault, rmseInformed);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
%% the RMSE of a prediction for a response, as R's bart_predict_for_test_data() computes it
RMSE = fun(Prediction, Y0) -> {ok, #{rmse := RmseOf}} = bartmachine:regression_errors(Y0, Prediction), RmseOf end,
Prior = [case J =< 5 of true -> 10.0; false -> 1.0 end || J <- lists:seq(1, 100)],
InformedTrain = ReadCSV(filename:join(Data, "friedman_informed_train.csv")),
InformedTest = ReadCSV(filename:join(Data, "friedman_informed_test.csv")),
{XInf, YInf} = {Without([<<"y">>], InformedTrain), Column(<<"y">>, InformedTrain)},
{XInfTest, YInfTest} = {Without([<<"y">>], InformedTest), Column(<<"y">>, InformedTest)},
{ok, Uninformed} = bartmachine:bart_machine(XInf, YInf, Options(1, 4, #{sparse => false})),
{ok, Informed} = bartmachine:bart_machine(XInf, YInf, Options(1, 4, #{cov_prior_vec => Prior, sparse => false})),
[begin {ok, P} = bartmachine:predict(M, XInfTest), io:format("~s~n", [Show(R7(RMSE(P, YInfTest)))]) end || M <- [Uninformed, Informed]].
```
<!-- end only -->
<!-- only java csharp php swift python stata -->
<!-- R: 2680 -->
<!-- end only -->
<!-- only swift -->
```swift
let informedTrain = try Frame.read(data.appendingPathComponent("friedman_informed_train.csv"))
let informedTest = try Frame.read(data.appendingPathComponent("friedman_informed_test.csv"))
let xInf = try informedTrain.without("y").table(), xInfTest = try informedTest.without("y").table()
let yInf = informedTrain.numbers("y"), yInfTest = informedTest.numbers("y")
var fixedWeights = options
fixedWeights.sparse = false
var informed = fixedWeights
informed.covPriorVec = (0..<100).map { $0 < 5 ? 10 : 1 }
let bartMachineDefault = try Bart.bartMachine(xInf, .numeric(yInf), options: fixedWeights, run: run)
let bartMachineInformed = try Bart.bartMachine(xInf, .numeric(yInf), options: informed, run: run)
print(Report.signif(Report.errors(yInfTest, try bartMachineDefault.predict(xInfTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
$informedTrain = Frame::read("$data/friedman_informed_train.csv");
$informedTest = Frame::read("$data/friedman_informed_test.csv");
$xInf = $informedTrain->without('y')->table();
$xInfTest = $informedTest->without('y')->table();
$yInf = $informedTrain->numbers('y');
$yInfTest = $informedTest->numbers('y');
$prior = array_map(static fn (int $j): float => $j < 5 ? 10.0 : 1.0, range(0, 99));
$bartMachineDefault = Bart::bartMachine($xInf, $yInf, new Options(numChains: 4, sparse: false, seed: 1), $threads);
$bartMachineInformed = Bart::bartMachine($xInf, $yInf, new Options(numChains: 4, covPriorVec: $prior, sparse: false, seed: 1), $threads);
echo Report::signif(Report::errors($yInfTest, $bartMachineDefault->predict($xInfTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame informedTrain = Frame.Read(Path.Combine(data, "friedman_informed_train.csv"));
Frame informedTest = Frame.Read(Path.Combine(data, "friedman_informed_test.csv"));
BartData xInf = informedTrain.Without("y").Table(), xInfTest = informedTest.Without("y").Table();
double[] yInf = informedTrain.Numbers("y"), yInfTest = informedTest.Numbers("y");
double[] prior = Enumerable.Range(0, 100).Select(j => j < 5 ? 10.0 : 1.0).ToArray();
BartModel bartMachineDefault = Bart.BartMachine(xInf, yInf, new BartOptions { NumChains = 4, Sparse = false, Seed = 1 }, threads);
BartModel bartMachineInformed = Bart.BartMachine(xInf, yInf, new BartOptions { NumChains = 4, CovPriorVec = prior, Sparse = false, Seed = 1 }, threads);
Console.WriteLine(Report.Signif(Report.Errors(yInfTest, bartMachineDefault.Predict(xInfTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
Frame informedTrain = Frame.read(data.resolve("friedman_informed_train.csv")), informedTest = Frame.read(data.resolve("friedman_informed_test.csv"));
DataTable xInf = informedTrain.without("y").table(), xInfTest = informedTest.without("y").table();
double[] yInf = informedTrain.numbers("y"), yInfTest = informedTest.numbers("y");
double[] prior = IntStream.range(0, 100).mapToDouble(j -> j < 5 ? 10 : 1).toArray();
BartModel bartMachineDefault = Bart.bartMachine(xInf, Response.numeric(yInf), BartOptions.builder().numChains(4).sparse(false).seed(1).build(), run);
BartModel bartMachineInformed = Bart.bartMachine(xInf, Response.numeric(yInf),
        BartOptions.builder().numChains(4).covPriorVec(prior).sparse(false).seed(1).build(), run);
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineDefault.predict(xInfTest))[2], 7));
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
// the RMSE of predictions for a response, as R's bart_predict_for_test_data() computes it
fn rmse(prediction: &[f64], y: &[f64]) -> f64 {
    bartmachine::regression_errors(y, prediction).map_or(f64::NAN, |e| e.rmse)
}
```

```rust
let prior: Vec<f64> = (0..100).map(|j| if j < 5 { 10.0 } else { 1.0 }).collect();
let train = read_csv(&data.join("friedman_informed_train.csv"));
let test = read_csv(&data.join("friedman_informed_test.csv"));
let (x, y) = (train.without(&["y"]).table()?, train.numbers("y"));
let (x_test, y_test) = (test.without(&["y"]).table()?, test.numbers("y"));
let bart_machine = options.clone().sparse(false).seed(1).num_chains(4).bart_machine(&x, &y)?;
let bart_machine_informed = options.clone().cov_prior_vec(prior).sparse(false).seed(1).num_chains(4).bart_machine(&x, &y)?;
println!("{}", r7(rmse(&bart_machine.predict(&x_test)?, &y_test)));
println!("{}", r7(rmse(&bart_machine_informed.predict(&x_test)?, &y_test)));
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
// RMSE is the RMSE of a prediction for a response, as R's bart_predict_for_test_data() computes it.
func RMSE(prediction, y []float64) float64 {
	return Must(bartmachine.ErrorsOfRegression(y, prediction)).RMSE
}
```
<!-- end only -->
<!-- only go ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore informed
predict yhat_i
bart_predict_for_test_data y yhat_i
display "RMSE, informed: " %9.7f r(rmse)
```
<!-- end only -->
<!-- only ruby javascript -->
Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with {{sparse_true}} the weights are parameters with
the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then
their prior means:
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only go -->
```go
prior := make([]float64, 100)
for j := range prior {
	prior[j] = 1
	if j < 5 {
		prior[j] = 10
	}
}
train := ReadCSV(filepath.Join(data, "friedman_informed_train.csv"))
test = ReadCSV(filepath.Join(data, "friedman_informed_test.csv"))
x, y = train.Without("y").Table(), train.Column("y").Numbers
xTest, yTest = test.Without("y").Table(), test.Column("y").Numbers
notSparse := func(o *bartmachine.Options) { o.Sparse = bartmachine.Bool(false) }
bartMachine = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, notSparse)))
informed := func(o *bartmachine.Options) { o.CovPriorVec = prior }
bartMachineInformed := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, informed, notSparse)))
fmt.Println(R7(RMSE(Must(bartMachine.Predict(ctx, xTest)), yTest)))
fmt.Println(R7(RMSE(Must(bartMachineInformed.Predict(ctx, xTest)), yTest)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang matlab -->
<!-- R: 2680 2689 -->
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->

<!-- end only -->
<!-- only matlab -->
Both models turn off the sparse prior (`'Sparse', false`), which is on by default since bartMachine 2.3.0, so that the weights are the only prior
information. A correctly informed prior improves the predictions substantially. Which predictors matter is often unknown; with `'Sparse', true` the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on;
weights given as above are then their prior means:
<!-- end only -->
<!-- only javascript -->
```js
const bartMachineSparse = await bm.bartMachine(X, y, { sparse: true, seed: 1, numChains: 4 });
const rmseSparse = rmse(await bartMachineSparse.predict(XTest2), yTest2);
check(2707, { rmse: rmseSparse });
console.log(rmseSparse);
```
<!-- end only -->
<!-- only ruby -->
```ruby
bart_machine_sparse = BartMachine.bart_machine(x, y, sparse: true, seed: 1, num_chains: 4, num_threads: THREADS)
check(2707, rmse: rmse(bart_machine_sparse, xtest, ytest))
p rmse(bart_machine_sparse, xtest, ytest)
```
<!-- end only -->
<!-- only java csharp php swift stata -->
<!-- R: 2689 -->
<!-- end only -->
<!-- only swift -->
```swift
print(Report.signif(Report.errors(yInfTest, try bartMachineInformed.predict(xInfTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
echo Report::signif(Report::errors($yInfTest, $bartMachineInformed->predict($xInfTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine(Report.Signif(Report.Errors(yInfTest, bartMachineInformed.Predict(xInfTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineInformed.predict(xInfTest))[2], 7));
```
<!-- end only -->
<!-- only ruby javascript matlab stata -->

<!-- end only -->
<!-- only matlab -->
```matlab
bart_machine_sparse = bartmachine.bartMachine(X, y, 'Sparse', true, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n', rmseOf(bart_machine_sparse, Xtest, ytest));
check(2707, 'rmse', rmseOf(bart_machine_sparse, Xtest, ytest));
```
<!-- end only -->
<!-- only ruby javascript -->
The inclusion proportions of the sparse model show which predictors it uses:
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php ruby javascript swift matlab -->

<!-- end only -->
<!-- only javascript -->
```js
console.log(Object.fromEntries(Object.entries(bartMachineSparse.getVarPropsOverChain()).sort((a, b) => b[1] - a[1]).slice(0, 7).map(([name, v]) => [name, round(v, 3)])));
```
<!-- end only -->
<!-- only ruby -->
```ruby
p bart_machine_sparse.get_var_props_over_chain.sort_by.with_index { |(_, share), j| [-share, j] }.first(7).to_h.transform_values { |v| v.round(3) }
```
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
Both models turn off the sparse {{go rust java csharp php erlang swift: prior,}} {{python: prior (`sparse=False`),}} {{stata: prior (`nosparse`),}}
which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly informed prior improves the
predictions substantially. Which predictors matter is often unknown; with {{sparse}} the weights are parameters with the sparse Dirichlet prior of
Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then their prior means:
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python stata -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore sparse
predict yhat_s
bart_predict_for_test_data y yhat_s
display "RMSE, sparse prior: " %9.7f r(rmse)
```
<!-- end only -->
<!-- only python -->
```python
bart_machine_sparse = bm.bart_machine(X, y, sparse=True, seed=1, num_chains=4)
print(rmse(bart_machine_sparse, Xtest, ytest))
check(2707, rmse=rmse(bart_machine_sparse, Xtest, ytest))
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Sparse} = bartmachine:bart_machine(XInf, YInf, Options(1, 4, #{sparse => true})),
{ok, PSparse} = bartmachine:predict(Sparse, XInfTest),
io:format("~s~n", [Show(R7(RMSE(PSparse, YInfTest)))]).
```
<!-- end only -->
<!-- only rust -->
```rust
let bart_machine_sparse = options.clone().sparse(true).seed(1).num_chains(4).bart_machine(&x, &y)?;
println!("{}", r7(rmse(&bart_machine_sparse.predict(&x_test)?, &y_test)));
```
<!-- end only -->
<!-- only go -->
```go
sparse := func(o *bartmachine.Options) { o.Sparse = bartmachine.Bool(true) }
bartMachineSparse := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, sparse)))
fmt.Println(R7(RMSE(Must(bartMachineSparse.Predict(ctx, xTest)), yTest)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 2707 -->
<!-- end only -->
<!-- only swift -->
```swift
var sparse = options
sparse.sparse = true
let bartMachineSparse = try Bart.bartMachine(xInf, .numeric(yInf), options: sparse, run: run)
print(Report.signif(Report.errors(yInfTest, try bartMachineSparse.predict(xInfTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
$bartMachineSparse = Bart::bartMachine($xInf, $yInf, new Options(numChains: 4, seed: 1, sparse: true), $threads);
echo Report::signif(Report::errors($yInfTest, $bartMachineSparse->predict($xInfTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartModel bartMachineSparse = Bart.BartMachine(xInf, yInf, new BartOptions { NumChains = 4, Seed = 1, Sparse = true }, threads);
Console.WriteLine(Report.Signif(Report.Errors(yInfTest, bartMachineSparse.Predict(xInfTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
BartModel bartMachineSparse = Bart.bartMachine(xInf, Response.numeric(yInf), BartOptions.builder().numChains(4).seed(1).sparse(true).build(), run);
System.out.println(Report.signif(Report.errors(yInfTest, bartMachineSparse.predict(xInfTest))[2], 7));
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only python matlab -->
In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for $x_1$, $x_2$, $x_4$, $x_3$ and $x_5$, and at most 0.007 for the others; the {{python: package}} {{matlab: toolbox}} does not return
them. {{python: The}} {{matlab: Their}} inclusion proportions {{python: of the model}} tell the same story:
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift python matlab -->

<!-- end only -->
<!-- only matlab -->
```matlab
shares = getVarPropsOverChain(bart_machine_sparse);
[shares, order] = sort(shares, 'descend');
for i = 1:7
    fprintf('%-4s %.3f\n', bart_machine_sparse.Features{order(i)}, shares(i));
end
```
<!-- end only -->
<!-- only python -->
```python
pd.Series(bart_machine_sparse.get_var_props_over_chain()).sort_values(ascending=False, kind="stable").head(7).round(3)
```
<!-- end only -->
<!-- only python matlab -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift stata -->
In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for $x_1$, $x_2$, $x_4$, $x_3$ and $x_5$, and at most 0.007 for the others; the {{go java csharp php javascript swift stata: package}}
{{rust: crate}} {{erlang: application}} {{ruby: gem}} does not return them. By default the weights of the indicators of a factor's levels are divided
by the number of levels, so that a factor has the weight of a numeric column. With {{factor_orders}}, every factor with more than two levels is
represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random sets of levels, as in
flexBART (Deshpande 2025).
<!-- end only -->
<!-- only python matlab -->
By default the weights of the indicators of a factor's levels are divided by the number of levels, so that a factor has the weight of a numeric
column. With {{factor_orders_30}}, every factor with more than two levels is represented by 30 numeric predictors instead, each with the levels in a
random order, so that a split separates two random sets of levels, as in flexBART (Deshpande 2025).
<!-- end only -->

<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Interaction effect detection
<!-- end only -->

<!-- only swift -->
### Interaction effect detection

<!-- end only -->
Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on $x_j$ we count the rules on
$x_k$ below it, adding the counts of $(j, k)$ and $(k, j)$. Summed over the trees and the posterior draws, and averaged over 25 {{go rust csharp php
erlang ruby javascript swift: models,}} {{java: models (here the model itself and 24 new ones, whose averages and standard deviations are combined
with the model's own counts),}} {{python: models of 20 trees (`bm.interaction_investigator`, R's `interaction_investigator`),}} {{matlab: models (of 20 trees, by
`bartmachine.interactionInvestigator`, R's `interaction_investigator`),}} {{stata: models (of 20 trees, with
[`interaction_investigator`](help:interaction_investigator)),}} they show which interactions the model {{go rust java csharp php erlang ruby swift
python matlab stata: uses.}} {{javascript: uses (`bm.interactionInvestigator`, R's `interaction_investigator`).}} On the Friedman function with 10 covariates
(500 observations, drawn by R with {{go rust java php erlang ruby javascript swift python matlab stata: `set.seed(12)`):}} {{csharp: `set.seed(12)`).}}

<!-- only stata -->
```stata
import delimited using "`data'/friedman_interactions_train.csv", clear
bart_machine y x1-x10, seed(1) num_chains(4) threads(`threads') name(fr10) nolog
estimates store fr10
interaction_investigator, num_replicates(25) num_trees(20) nolog
bartmachine_graph interaction_investigator, num_var_plot(10)
```
<!-- end only -->
<!-- only matlab -->
```matlab
[X, y] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);
pairs = bartmachine.interactionInvestigator(X, y, 'NumReplicates', 25, 'Seed', 1, 'NumChains', 4);
bartmachine.plot(pairs, 'NumVarPlot', 10);
```
<!-- end only -->
<!-- only python -->
```python
train = pd.read_csv(DATA / "friedman_interactions_train.csv")
y, X = train["y"].to_numpy(), train.drop(columns="y")
bart_machine = bm.bart_machine(X, y, seed=1, num_chains=4)
interactions = bm.interaction_investigator(X, y, num_replicates=25, seed=1, num_chains=4)
interactions.plot(num_var_plot=10).set_size_inches(12, 5)
```
<!-- end only -->
<!-- only python stata -->
<!-- R: 2766 -->
<!-- end only -->
<!-- only javascript -->
```js
train = readCsv(`${DATA}/friedman_interactions_train.csv`);
y = train.y; X = without(train, "y");
bartMachine = await bm.bartMachine(X, y, { seed: 1, numChains: 4 });
const interactions = await bm.interactionInvestigator(X, y, { numReplicates: 25, seed: 1, numChains: 4 });
await interactions.figure({ numVarPlot: 10 }).save("images/interactions.png", { width: 1200, height: 600 });
```
<!-- end only -->
<!-- only ruby -->
```ruby
train = read("friedman_interactions_train.csv")
y, x = train["y"], without(train, "y")
bart_machine = BartMachine.bart_machine(x, y, seed: 1, num_chains: 4, num_threads: THREADS)
interactions = BartMachine.interaction_investigator(x, y, num_replicates: 25, seed: 1, num_chains: 4, num_threads: THREADS)
picture(interactions.figure(num_var_plot: 10), "interactions", width: 1200, height: 600)
```
<!-- end only -->
<!-- only erlang -->
```erlang
InteractionsTrain = ReadCSV(filename:join(Data, "friedman_interactions_train.csv")),
{XInt, YInt} = {Without([<<"y">>], InteractionsTrain), Column(<<"y">>, InteractionsTrain)},
{ok, BartMachineInt} = bartmachine:bart_machine(XInt, YInt, Options(1, 4, #{})),
{ok, Interactions} = bartmachine:interaction_investigator(XInt, YInt, Options(1, 4, #{num_trees => 20, num_replicates => 25})),
Save("interactions.png", bartmachine:plot_interaction_investigator(Interactions, #{num_var_plot => 10}), 1200, 600).
```
<!-- end only -->
<!-- only php -->
```php
$interTrain = Frame::read("$data/friedman_interactions_train.csv");
$xIt = $interTrain->without('y')->table();
$yIt = $interTrain->numbers('y');
$itOptions = new Options(numChains: 4, seed: 1);
$bartMachineIt = Bart::bartMachine($xIt, $yIt, $itOptions, $threads);
$others = Bart::interactionInvestigator($xIt, $yIt, $itOptions, 24, $itOptions->numTrees, $threads);
$own = $bartMachineIt->interactionCounts();
$p = count($own);
$mean = $sd = [];
foreach (range(0, $p - 1) as $i) {
    foreach (range(0, $p - 1) as $j) {
        $m = $others->mean->get($i, $j);
        $s = $others->sd->get($i, $j);
        $sum = 24 * $m + $own[$i][$j];
        $squares = 23 * $s * $s + 24 * $m * $m + $own[$i][$j] ** 2;
        $mean[$i][$j] = $sum / 25;   // NAN below the diagonal, as $m
        $sd[$i][$j] = sqrt(($squares - $sum * $sum / 25) / 24);
    }
}
$interactions = new Interactions($others->featureNames, Report::matrix($mean), Report::matrix($sd), 25);
Plots::interactionInvestigator($interactions, 10)->savePng("$figures/interactions.png", 1000, 500);
```
<!-- end only -->
<!-- only csharp swift -->
As in R, the 25 models are the model itself and 24 new ones, whose averages and standard deviations are combined with the model's own counts:
<!-- end only -->
<!-- only java -->
```java
Frame interTrain = Frame.read(data.resolve("friedman_interactions_train.csv"));
DataTable xIt = interTrain.without("y").table();
double[] yIt = interTrain.numbers("y");
BartOptions itOptions = BartOptions.builder().numChains(4).seed(1).build();
BartModel bartMachineIt = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions, run);
Interactions others = Bart.interactionInvestigator(xIt, Response.numeric(yIt), itOptions, 24, itOptions.numTrees(), run);
int[][] own = bartMachineIt.interactionCounts();
int p = own.length;
double[][] mean = new double[p][p], sd = new double[p][p];
for (int i = 0; i < p; i++) {
    for (int j = 0; j < p; j++) {
        double m = others.mean().get(i, j), s = others.sd().get(i, j);
        if (Double.isNaN(m)) {
            mean[i][j] = sd[i][j] = Double.NaN;
            continue;
        }
        double sum = 24 * m + own[i][j], squares = 23 * s * s + 24 * m * m + (double) own[i][j] * own[i][j];
        mean[i][j] = sum / 25;
        sd[i][j] = Math.sqrt((squares - sum * sum / 25) / 24);
    }
}
Interactions interactions = new Interactions(others.featureNames(), Matrix.of(mean), Matrix.of(sd), 25);
Plots.interactionInvestigator(interactions, 10).savePng(figures.resolve("interactions.png"), 1000, 500);
```
<!-- end only -->
<!-- only rust -->
```rust
let train = read_csv(&data.join("friedman_interactions_train.csv"));
let (x, y) = (train.without(&["y"]).table()?, train.numbers("y"));
let bart_machine = options.clone().seed(1).num_chains(4).bart_machine(&x, &y)?;
let interactions = options.clone().seed(1).num_chains(4).num_trees(20).interaction_investigator(&x, &y, 25, 20)?;
std::fs::write("interactions.png", plot::interaction_investigator(&interactions, 10)?.png(1200, 600, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
train = ReadCSV(filepath.Join(data, "friedman_interactions_train.csv"))
x, y = train.Without("y").Table(), train.Column("y").Numbers
bartMachine = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4)))
twenty := func(o *bartmachine.Options) { o.NumTrees = 20 }
interactions := Must(bartmachine.InteractionInvestigator(ctx, x, bartmachine.Values(y), options(1, 4, twenty), 25, 20))
figure, err = interactions.Plot(10)
SavePNG("interactions.png", figure, err, 1200, 600)
```
<!-- end only -->

<!-- only swift -->
```swift
let interTrain = try Frame.read(data.appendingPathComponent("friedman_interactions_train.csv"))
let xIt = try interTrain.without("y").table()
let yIt = interTrain.numbers("y")
let bartMachineIt = try Bart.bartMachine(xIt, .numeric(yIt), options: options, run: run)
let others = try Bart.interactionInvestigator(xIt, .numeric(yIt), options: options, numReplicates: 24, numTrees: options.numTrees, run: run)
let own = try bartMachineIt.interactionCounts()
var mean: [[Double]] = [], sd: [[Double]] = []
for i in own.indices {
    mean.append([])
    sd.append([])
    for j in own.indices {
        let (m, s, o) = (others.mean[i, j], others.sd[i, j], Double(own[i][j]))
        let sum = 24 * m + o, squares = 23 * s * s + 24 * m * m + o * o
        mean[i].append(sum / 25)   // NaN below the diagonal, as m
        sd[i].append(((squares - sum * sum / 25) / 24).squareRoot())
    }
}
let interactions = Interactions(featureNames: others.featureNames, mean: Matrix(rows: mean), sd: Matrix(rows: sd), numReplicates: 25)
try Report.save(try Plots.interactionInvestigator(interactions, numVarPlot: 10), "interactions.png", 1000, 500)
```
<!-- end only -->
<!-- only javascript -->
![Interactions](images/interactions.png)
<!-- end only -->
<!-- only ruby -->
![Interactions](images/vignette_interactions.png)
<!-- end only -->
<!-- only csharp -->
```csharp
Frame interTrain = Frame.Read(Path.Combine(data, "friedman_interactions_train.csv"));
BartData xIt = interTrain.Without("y").Table();
double[] yIt = interTrain.Numbers("y");
var itOptions = new BartOptions { NumChains = 4, Seed = 1 };
BartModel bartMachineIt = Bart.BartMachine(xIt, yIt, itOptions, threads);
Interactions others = Bart.InteractionInvestigator(xIt, yIt, itOptions, 24, itOptions.NumTrees, threads);
int[,] ownCounts = bartMachineIt.InteractionCounts();
int p = ownCounts.GetLength(0);
double[,] mean = new double[p, p], sd = new double[p, p];
for (int i = 0; i < p; i++)
{
    for (int j = 0; j < p; j++)
    {
        double m = others.Mean[i, j], s = others.Sd[i, j];
        double sum = 24 * m + ownCounts[i, j], squares = 23 * s * s + 24 * m * m + (double)ownCounts[i, j] * ownCounts[i, j];
        mean[i, j] = sum / 25;   // NaN below the diagonal, as m
        sd[i, j] = Math.Sqrt((squares - sum * sum / 25) / 24);
    }
}
var interactions = new Interactions(others.FeatureNames, mean, sd, 25);
Plots.InteractionInvestigator(interactions, 10).SavePng(Path.Combine(figures, "interactions.png"), 1000, 500);
```
<!-- end only -->
<!-- only csharp ruby javascript swift -->

<!-- end only -->
<!-- only java csharp php swift -->
![The ten most important {{java csharp php: interactions](vignette-figures/interactions.png)}} {{swift: interactions](interactions.png)}}
<!-- end only -->
<!-- only go rust erlang -->
![The 10 largest interactions](vignette/interactions.png)
<!-- end only -->
<!-- only go rust java csharp php erlang swift -->

<!-- end only -->
The interaction between $x_1$ and $x_2$ is by far the most important one: the model finds the single true interaction, $\sin(\pi x_1 x_2)$. {{ruby: `BartMachine.interaction_investigator` is R's `interaction_investigator`; `interactions.mean` and `interactions.sd` have the numbers of the figure.}}
{{javascript: `interactions.mean` and `interactions.sd` have the numbers of the figure.}} {{matlab: The segments atop the bars are 95% confidence
intervals; `pairs.Mean` and `pairs.Sd` have the numbers.}} Which of these interactions are *significant* is not addressed here. {{python: The segments
atop the bars are 95% confidence intervals; `interactions.mean` and `interactions.sd` have the numbers.}}

<!-- only swift -->
### Interaction constraints
<!-- end only -->
<!-- only php -->
As in R, the 25 models are the model itself and 24 new ones (`Bart::interactionInvestigator`); the code combines the averages and standard deviations of the new
ones with the model's own counts.
<!-- end only -->
<!-- only php swift -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Interaction constraints

<!-- end only -->
{{interaction_constraints}} restricts which predictors may interact: {{go rust java csharp php erlang javascript swift python: a list of}} {{ruby: an
Array of}} {{matlab: a cell array of}} groups of {{go rust erlang: columns.}} {{java php swift: columns (by name; a factor stands for all its
indicators).}} {{csharp: columns, by name (a factor stands for all its indicators).}} {{ruby python: columns (names, or numbers from 0).}}
{{javascript: columns (names, or numbers from 0 in {{lang}}).}} {{matlab: columns (names, or numbers from 1).}} {{stata: predictors, separated by
commas.}} Below splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no
group are unconstrained. A group of one predictor makes its effect additive. In the Friedman function only $x_1$ and $x_2$ interact, so we allow that
interaction alone, and compare with the default model on 1,000 test observations:

<!-- only stata -->
```stata
bart_machine y x1-x10, interaction_constraints(x1 x2, x3, x4, x5) seed(1) num_chains(4) threads(`threads') name(constrained) nolog
estimates store constrained
import delimited using "`data'/friedman_interactions_test.csv", clear
estimates restore fr10
predict yhat_d
bart_predict_for_test_data y yhat_d
display "RMSE, default: " %9.7f r(rmse)
```
<!-- end only -->
<!-- only matlab -->
```matlab
[Xtest, ytest] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_constrained = bartmachine.bartMachine(X, y, 'InteractionConstraints', {{'X1', 'X2'}, {'X3'}, {'X4'}, {'X5'}}, 'Seed', 1, 'NumChains', 4);
fprintf('%.6f\n%.6f\n', rmseOf(bart_machine, Xtest, ytest), rmseOf(bart_machine_constrained, Xtest, ytest));
check(2829, 'rmse', rmseOf(bart_machine, Xtest, ytest)); check(2840, 'rmse', rmseOf(bart_machine_constrained, Xtest, ytest));
```

<!-- end only -->
<!-- only python -->
```python
test = pd.read_csv(DATA / "friedman_interactions_test.csv")
ytest, Xtest = test["y"].to_numpy(), test.drop(columns="y")
bart_machine_constrained = bm.bart_machine(X, y, interaction_constraints=[["X1", "X2"], ["X3"], ["X4"], ["X5"]], seed=1, num_chains=4)
print(rmse(bart_machine, Xtest, ytest))
print(rmse(bart_machine_constrained, Xtest, ytest))
check(2829, rmse=rmse(bart_machine, Xtest, ytest))
check(2840, rmse=rmse(bart_machine_constrained, Xtest, ytest))
```
<!-- end only -->
<!-- only javascript -->
```js
testData = readCsv(`${DATA}/friedman_interactions_test.csv`);
yTest2 = testData.y; XTest2 = without(testData, "y");
const bartMachineConstrained = await bm.bartMachine(X, y, { interactionConstraints: [["X1", "X2"], ["X3"], ["X4"], ["X5"]], seed: 1, numChains: 4 });
const rmseFree = rmse(await bartMachine.predict(XTest2), yTest2), rmseConstrained = rmse(await bartMachineConstrained.predict(XTest2), yTest2);
check(2829, { rmse: rmseFree });
check(2840, { rmse: rmseConstrained });
console.log(rmseFree, rmseConstrained);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
InteractionsTest = ReadCSV(filename:join(Data, "friedman_interactions_test.csv")),
{XIntTest, YIntTest} = {Without([<<"y">>], InteractionsTest), Column(<<"y">>, InteractionsTest)},
Groups = [[<<"X1">>, <<"X2">>], [<<"X3">>], [<<"X4">>], [<<"X5">>]],
{ok, Constrained} = bartmachine:bart_machine(XInt, YInt, Options(1, 4, #{interaction_constraints => Groups})),
[begin {ok, P} = bartmachine:predict(M, XIntTest), io:format("~s~n", [Show(R7(RMSE(P, YIntTest)))]) end || M <- [BartMachineInt, Constrained]].
```
<!-- end only -->
<!-- only java csharp php swift python stata -->
<!-- R: 2829 -->
<!-- end only -->
<!-- only swift -->
```swift
let interTest = try Frame.read(data.appendingPathComponent("friedman_interactions_test.csv"))
let xItTest = try interTest.without("y").table()
let yItTest = interTest.numbers("y")
var constrained = options
constrained.interactionConstraints = [["X1", "X2"], ["X3"], ["X4"], ["X5"]]
let bartMachineConstrained = try Bart.bartMachine(xIt, .numeric(yIt), options: constrained, run: run)
print(Report.signif(Report.errors(yItTest, try bartMachineIt.predict(xItTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
$interTest = Frame::read("$data/friedman_interactions_test.csv");
$xItTest = $interTest->without('y')->table();
$yItTest = $interTest->numbers('y');
$bartMachineConstrained = Bart::bartMachine($xIt, $yIt, $itOptions->with(interactionConstraints: [['X1', 'X2'], ['X3'], ['X4'], ['X5']]), $threads);
echo Report::signif(Report::errors($yItTest, $bartMachineIt->predict($xItTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame interTest = Frame.Read(Path.Combine(data, "friedman_interactions_test.csv"));
BartData xItTest = interTest.Without("y").Table();
double[] yItTest = interTest.Numbers("y");
BartModel bartMachineConstrained = Bart.BartMachine(xIt, yIt, itOptions with { InteractionConstraints = [["X1", "X2"], ["X3"], ["X4"], ["X5"]] }, threads);
Console.WriteLine(Report.Signif(Report.Errors(yItTest, bartMachineIt.Predict(xItTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
Frame interTest = Frame.read(data.resolve("friedman_interactions_test.csv"));
DataTable xItTest = interTest.without("y").table();
double[] yItTest = interTest.numbers("y");
BartModel bartMachineConstrained = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions.toBuilder()
        .interactionConstraints(List.of(List.of("X1", "X2"), List.of("X3"), List.of("X4"), List.of("X5"))).build(), run);
System.out.println(Report.signif(Report.errors(yItTest, bartMachineIt.predict(xItTest))[2], 7));
```
<!-- end only -->
<!-- only rust -->
```rust
let test = read_csv(&data.join("friedman_interactions_test.csv"));
let (x_test, y_test) = (test.without(&["y"]).table()?, test.numbers("y"));
let groups = [&["X1", "X2"][..], &["X3"], &["X4"], &["X5"]];
let bart_machine_constrained = options.clone().interaction_constraints(groups).seed(1).num_chains(4).bart_machine(&x, &y)?;
println!("{}", r7(rmse(&bart_machine.predict(&x_test)?, &y_test)));
println!("{}", r7(rmse(&bart_machine_constrained.predict(&x_test)?, &y_test)));
```
<!-- end only -->
<!-- only go -->
```go
test = ReadCSV(filepath.Join(data, "friedman_interactions_test.csv"))
xTest, yTest = test.Without("y").Table(), test.Column("y").Numbers
groups := [][]string{{"X1", "X2"}, {"X3"}, {"X4"}, {"X5"}}
constrained := func(o *bartmachine.Options) { o.InteractionConstraints = groups }
bartMachineConstrained := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, constrained)))
fmt.Println(R7(RMSE(Must(bartMachine.Predict(ctx, xTest)), yTest)))
fmt.Println(R7(RMSE(Must(bartMachineConstrained.Predict(ctx, xTest)), yTest)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang matlab -->
<!-- R: 2829 2840 -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore constrained
predict yhat_c
bart_predict_for_test_data y yhat_c
display "RMSE, constrained: " %9.7f r(rmse)
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only java csharp php swift stata -->
<!-- R: 2840 -->
<!-- end only -->
<!-- only swift -->
```swift
print(Report.signif(Report.errors(yItTest, try bartMachineConstrained.predict(xItTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
echo Report::signif(Report::errors($yItTest, $bartMachineConstrained->predict($xItTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine(Report.Signif(Report.Errors(yItTest, bartMachineConstrained.Predict(xItTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
System.out.println(Report.signif(Report.errors(yItTest, bartMachineConstrained.predict(xItTest))[2], 7));
```
<!-- end only -->
<!-- only stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
The noise predictors $x_6, \ldots, x_{10}$ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed
prior does.

<!-- only swift -->
### Split values from a grid
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Split values from a grid
<!-- end only -->

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With {{num_cuts}} it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
[Xh, yh] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_train.csv')), 'y');
[Xh_test, yh_test] = withoutField(readCsv(fullfile(DATA, 'heavy_tailed_test.csv')), 'y');
bart_machine_default = bartmachine.bartMachine(Xh, yh, 'Seed', 2, 'NumChains', 4);
bart_machine_grid = bartmachine.bartMachine(Xh, yh, 'NumCuts', 100, 'Seed', 2, 'NumChains', 4);
fprintf('%.5f\n%.5f\n', rmseOf(bart_machine_default, Xh_test, yh_test), rmseOf(bart_machine_grid, Xh_test, yh_test));
check(2866, 'rmse', rmseOf(bart_machine_default, Xh_test, yh_test)); check(2882, 'rmse', rmseOf(bart_machine_grid, Xh_test, yh_test));
```

<!-- end only -->
<!-- only python -->
```python
train = pd.read_csv(DATA / "heavy_tailed_train.csv")
test = pd.read_csv(DATA / "heavy_tailed_test.csv")
bart_machine_default = bm.bart_machine(train.drop(columns="y"), train["y"], seed=2, num_chains=4)
bart_machine_grid = bm.bart_machine(train.drop(columns="y"), train["y"], num_cuts=100, seed=2, num_chains=4)
print(rmse(bart_machine_default, test.drop(columns="y"), test["y"].to_numpy()))
print(rmse(bart_machine_grid, test.drop(columns="y"), test["y"].to_numpy()))
check(2866, rmse=rmse(bart_machine_default, test.drop(columns="y"), test["y"].to_numpy()))
check(2882, rmse=rmse(bart_machine_grid, test.drop(columns="y"), test["y"].to_numpy()))
```
<!-- end only -->
<!-- only javascript -->
```js
const heavy = readCsv(`${DATA}/heavy_tailed_train.csv`), heavyTest = readCsv(`${DATA}/heavy_tailed_test.csv`);
const bartMachineDefault = await bm.bartMachine(without(heavy, "y"), heavy.y, { seed: 2, numChains: 4 });
const bartMachineGrid = await bm.bartMachine(without(heavy, "y"), heavy.y, { numCuts: 100, seed: 2, numChains: 4 });
const rmseNoGrid = rmse(await bartMachineDefault.predict(without(heavyTest, "y")), heavyTest.y);
const rmseGrid = rmse(await bartMachineGrid.predict(without(heavyTest, "y")), heavyTest.y);
check(2866, { rmse: rmseNoGrid });
check(2882, { rmse: rmseGrid });
console.log(rmseNoGrid, rmseGrid);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
HeavyTrain = ReadCSV(filename:join(Data, "heavy_tailed_train.csv")),
HeavyTest = ReadCSV(filename:join(Data, "heavy_tailed_test.csv")),
{XHeavy, YHeavy} = {Without([<<"y">>], HeavyTrain), Column(<<"y">>, HeavyTrain)},
{XHeavyTest, YHeavyTest} = {Without([<<"y">>], HeavyTest), Column(<<"y">>, HeavyTest)},
{ok, HeavyDefault} = bartmachine:bart_machine(XHeavy, YHeavy, Options(2, 4, #{})),
{ok, HeavyGrid} = bartmachine:bart_machine(XHeavy, YHeavy, Options(2, 4, #{num_cuts => 100})),
[begin {ok, P} = bartmachine:predict(M, XHeavyTest), io:format("~s~n", [Show(R7(RMSE(P, YHeavyTest)))]) end || M <- [HeavyDefault, HeavyGrid]].
```
<!-- end only -->
<!-- only java csharp php swift python stata -->
<!-- R: 2866 -->
<!-- end only -->
<!-- only swift -->
```swift
let heavyTrain = try Frame.read(data.appendingPathComponent("heavy_tailed_train.csv"))
let heavyTest = try Frame.read(data.appendingPathComponent("heavy_tailed_test.csv"))
let xHeavy = try heavyTrain.without("y").table(), xHeavyTest = try heavyTest.without("y").table()
let yHeavy = heavyTrain.numbers("y"), yHeavyTest = heavyTest.numbers("y")
var seed2 = options
seed2.seed = 2
var cuts = seed2
cuts.numCuts = 100
let bartMachineHeavy = try Bart.bartMachine(xHeavy, .numeric(yHeavy), options: seed2, run: run)
let bartMachineGrid = try Bart.bartMachine(xHeavy, .numeric(yHeavy), options: cuts, run: run)
print(Report.signif(Report.errors(yHeavyTest, try bartMachineHeavy.predict(xHeavyTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
$heavyTrain = Frame::read("$data/heavy_tailed_train.csv");
$heavyTest = Frame::read("$data/heavy_tailed_test.csv");
$xHeavy = $heavyTrain->without('y')->table();
$xHeavyTest = $heavyTest->without('y')->table();
$yHeavy = $heavyTrain->numbers('y');
$yHeavyTest = $heavyTest->numbers('y');
$bartMachineHeavy = Bart::bartMachine($xHeavy, $yHeavy, new Options(numChains: 4, seed: 2), $threads);
$bartMachineGrid = Bart::bartMachine($xHeavy, $yHeavy, new Options(numChains: 4, seed: 2, numCuts: 100), $threads);
echo Report::signif(Report::errors($yHeavyTest, $bartMachineHeavy->predict($xHeavyTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame heavyTrain = Frame.Read(Path.Combine(data, "heavy_tailed_train.csv")), heavyTest = Frame.Read(Path.Combine(data, "heavy_tailed_test.csv"));
BartData xHeavy = heavyTrain.Without("y").Table(), xHeavyTest = heavyTest.Without("y").Table();
double[] yHeavy = heavyTrain.Numbers("y"), yHeavyTest = heavyTest.Numbers("y");
BartModel bartMachineHeavy = Bart.BartMachine(xHeavy, yHeavy, new BartOptions { NumChains = 4, Seed = 2 }, threads);
BartModel bartMachineGrid = Bart.BartMachine(xHeavy, yHeavy, new BartOptions { NumChains = 4, Seed = 2, NumCuts = 100 }, threads);
Console.WriteLine(Report.Signif(Report.Errors(yHeavyTest, bartMachineHeavy.Predict(xHeavyTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
Frame heavyTrain = Frame.read(data.resolve("heavy_tailed_train.csv")), heavyTest = Frame.read(data.resolve("heavy_tailed_test.csv"));
DataTable xHeavy = heavyTrain.without("y").table(), xHeavyTest = heavyTest.without("y").table();
double[] yHeavy = heavyTrain.numbers("y"), yHeavyTest = heavyTest.numbers("y");
BartModel bartMachineHeavy = Bart.bartMachine(xHeavy, Response.numeric(yHeavy), BartOptions.builder().numChains(4).seed(2).build(), run);
BartModel bartMachineGrid = Bart.bartMachine(xHeavy, Response.numeric(yHeavy), BartOptions.builder().numChains(4).seed(2).numCuts(100).build(), run);
System.out.println(Report.signif(Report.errors(yHeavyTest, bartMachineHeavy.predict(xHeavyTest))[2], 7));
```
<!-- end only -->
<!-- only rust -->
```rust
let heavy_train = read_csv(&data.join("heavy_tailed_train.csv"));
let heavy_test = read_csv(&data.join("heavy_tailed_test.csv"));
let (x_heavy, y_heavy) = (heavy_train.without(&["y"]).table()?, heavy_train.numbers("y"));
let (x_heavy_test, y_heavy_test) = (heavy_test.without(&["y"]).table()?, heavy_test.numbers("y"));
let bart_machine_default = options.clone().seed(2).num_chains(4).bart_machine(&x_heavy, &y_heavy)?;
let bart_machine_grid = options.clone().num_cuts(100).seed(2).num_chains(4).bart_machine(&x_heavy, &y_heavy)?;
println!("{}", r7(rmse(&bart_machine_default.predict(&x_heavy_test)?, &y_heavy_test)));
println!("{}", r7(rmse(&bart_machine_grid.predict(&x_heavy_test)?, &y_heavy_test)));
```
<!-- end only -->
<!-- only go -->
```go
heavy := ReadCSV(filepath.Join(data, "heavy_tailed_train.csv"))
heavyTest := ReadCSV(filepath.Join(data, "heavy_tailed_test.csv"))
xHeavy, yHeavy := heavy.Without("y").Table(), heavy.Column("y").Numbers
xHeavyTest, yHeavyTest := heavyTest.Without("y").Table(), heavyTest.Column("y").Numbers
bartMachineDefault := Must(bartmachine.BartMachine(ctx, xHeavy, bartmachine.Values(yHeavy), options(2, 4)))
grid100 := func(o *bartmachine.Options) { o.NumCuts = 100 }
bartMachineGrid := Must(bartmachine.BartMachine(ctx, xHeavy, bartmachine.Values(yHeavy), options(2, 4, grid100)))
fmt.Println(R7(RMSE(Must(bartMachineDefault.Predict(ctx, xHeavyTest)), yHeavyTest)))
fmt.Println(R7(RMSE(Must(bartMachineGrid.Predict(ctx, xHeavyTest)), yHeavyTest)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang matlab -->
<!-- R: 2866 2882 -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
estimates restore grid
predict yhat_g
bart_predict_for_test_data y yhat_g
display "RMSE, grid of 100 cuts: " %9.5f r(rmse)
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only java csharp php swift stata -->
<!-- R: 2882 -->
<!-- end only -->
<!-- only swift -->
```swift
print(Report.signif(Report.errors(yHeavyTest, try bartMachineGrid.predict(xHeavyTest))[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
echo Report::signif(Report::errors($yHeavyTest, $bartMachineGrid->predict($xHeavyTest))[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine(Report.Signif(Report.Errors(yHeavyTest, bartMachineGrid.Predict(xHeavyTest))[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
System.out.println(Report.signif(Report.errors(yHeavyTest, bartMachineGrid.predict(xHeavyTest))[2], 7));
```
<!-- end only -->
<!-- only stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

<!-- only swift -->
## Extensions of the model
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Extensions of the model
<!-- end only -->

This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

<!-- only swift -->
### A linear part and random intercepts
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## A linear part and random intercepts
<!-- end only -->

The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan: $Y = X_{\text{lin}}\beta + b_g + f(\mathbf{x}) + \varepsilon$, with $\beta \sim N(0, \mathbf{I})$ on standardized covariates, $b_g \sim N(0, \tau^2)$ and a half-Cauchy prior on $\tau$. This prior is new in version 2.4.0. The inverse gamma prior of $\tau^2$ that version 2.3.0 had kept $\tau^2$ too large: in simulations with 20 groups its 95% interval held the true value in about 78% of the data sets, now in 92 to 97%. With many small groups that differ little $\tau^2$ mixes slowly, so look at its effective sample size ({{convergence_diagnostics}} reports it) before you use its interval.

Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in {{linear_covariates}} and {{random_intercepts}} are then not predictors of the trees, which keeps $\beta$ identified. Predictions, credible and prediction intervals include both parts; a group that is not in the training data gets the intercept 0, and its prediction interval the extra variance $\tau^2$. Here `x1` is linear and `g` has eight groups (300 rows drawn by R with `set.seed(1)`; {{linear_part}} gives the draws of both parts):

<!-- only go -->
<!-- helper -->
```go
// Quantiles are R's quantile(), type 7.
func Quantiles(values []float64, at ...float64) []float64 {
	sorted := slices.Sorted(slices.Values(values))
	var out []float64
	for _, p := range at {
		h := float64(len(sorted)-1) * p
		low := int(h)
		high := min(low+1, len(sorted)-1)
		out = append(out, sorted[low]+(h-float64(low))*(sorted[high]-sorted[low]))
	}
	return out
}

func Mean(values []float64) float64 {
	sum := 0.0
	for _, v := range values {
		sum += v
	}
	return sum / float64(len(values))
}

func Correlation(a, b []float64) float64 {
	meanA, meanB := Mean(a), Mean(b)
	var ab, aa, bb float64
	for i := range a {
		ab += (a[i] - meanA) * (b[i] - meanB)
		aa += (a[i] - meanA) * (a[i] - meanA)
		bb += (b[i] - meanB) * (b[i] - meanB)
	}
	return ab / math.Sqrt(aa*bb)
}

// PrintRounded prints columns as R prints round(data.frame(...), digits). The names of the columns and, if given, of the rows come first.
func PrintRounded(digits int, names, rows []string, columns ...[]float64) {
	text := make([][]string, len(columns))
	for j, c := range columns {
		text[j] = RColumn(c, digits, false)
	}
	fmt.Print(strings.Repeat(" ", 16*min(1, len(rows))))
	for _, name := range names {
		fmt.Printf(" %10s", name)
	}
	fmt.Println()
	for i := range columns[0] {
		if len(rows) > 0 {
			fmt.Printf("%-16s", rows[i])
		}
		for j := range columns {
			fmt.Printf(" %10s", text[j][i])
		}
		fmt.Println()
	}
}

// Share is the share of the rows for which a condition holds.
func Share(n int, holds func(i int) bool) float64 {
	count := 0
	for i := range n {
		if holds(i) {
			count++
		}
	}
	return float64(count) / float64(n)
}
```

<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
// R's quantile(), type 7
fn quantiles(values: &[f64], at: &[f64]) -> Vec<f64> {
    let mut sorted = values.to_vec();
    sorted.sort_by(f64::total_cmp);
    let quantile = |p: f64| {
        let h = (sorted.len() - 1) as f64 * p;
        let (low, high) = (h as usize, (h as usize + 1).min(sorted.len() - 1));
        sorted[low] + (h - low as f64) * (sorted[high] - sorted[low])
    };
    at.iter().map(|&p| quantile(p)).collect()
}
fn correlation(a: &[f64], b: &[f64]) -> f64 {
    let (mean_a, mean_b) = (bartmachine::mean(a), bartmachine::mean(b));
    let sum = |u: &[f64], mu: f64, v: &[f64], mv: f64| u.iter().zip(v).map(|(x, y)| (x - mu) * (y - mv)).sum::<f64>();
    sum(a, mean_a, b, mean_b) / (sum(a, mean_a, a, mean_a) * sum(b, mean_b, b, mean_b)).sqrt()
}
// columns as R prints round(data.frame(...), digits), after the names of the rows, if there are any
fn rounded_table(digits: usize, row_names: &[&str], columns: &[(&str, &[f64])]) -> String {
    let texts: Vec<Vec<String>> = columns.iter().map(|(_, values)| column(values, digits, false)).collect();
    let indent = if row_names.is_empty() { 0 } else { 16 };
    let mut lines = vec![" ".repeat(indent) + &columns.iter().map(|(name, _)| format!("{name:>10}")).collect::<Vec<_>>().join(" ")];
    for i in 0..columns[0].1.len() {
        let name = row_names.get(i).copied().unwrap_or("");
        lines.push(format!("{name:<indent$}") + &texts.iter().map(|t| format!("{:>10}", t[i])).collect::<Vec<_>>().join(" "));
    }
    lines.join("\n")
}
// the share of the rows for which a condition holds
fn share(rows: impl ExactSizeIterator<Item = bool>) -> f64 {
    let n = rows.len() as f64;
    rows.filter(|&holds| holds).count() as f64 / n
}
```

<!-- end only -->
<!-- only java -->
<!-- helper -->
```java
/** Numbers printed as R prints round(data.frame(...), digits), after the names of the rows, if there are any */
class Rounded {
    static void print(int digits, List<String> names, List<String> rowNames, double[]... columns) {
        String indent = rowNames.isEmpty() ? "" : " ".repeat(16);
        System.out.println(indent + names.stream().map(n -> String.format("%11s", n)).collect(Collectors.joining()));
        for (int i = 0; i < columns[0].length; i++) {
            StringBuilder line = new StringBuilder(rowNames.isEmpty() ? "" : String.format("%-16s", rowNames.get(i)));
            for (double[] column : columns) {
                line.append(String.format("%11s", Report.round(column[i], digits)));
            }
            System.out.println(line);
        }
    }
    static String vector(int digits, double... values) {
        return Arrays.stream(values).mapToObj(v -> Report.round(v, digits)).collect(Collectors.joining(" "));
    }
    /** The share of the rows for which a condition holds */
    static double share(int[] rows, IntPredicate holds) {
        return (double) Arrays.stream(rows).filter(holds).count() / rows.length;
    }
    static double correlation(double[] a, double[] b) {
        double meanA = Arrays.stream(a).average().orElseThrow(), meanB = Arrays.stream(b).average().orElseThrow(), ab = 0, aa = 0, bb = 0;
        for (int i = 0; i < a.length; i++) {
            ab += (a[i] - meanA) * (b[i] - meanB);
            aa += (a[i] - meanA) * (a[i] - meanA);
            bb += (b[i] - meanB) * (b[i] - meanB);
        }
        return ab / Math.sqrt(aa * bb);
    }
}
IntFunction<BartOptions> oneChain = seed -> BartOptions.builder().numChains(1).seed(seed).build();
```

<!-- end only -->
<!-- only csharp -->
<!-- helper -->
```csharp
// declarations
/// <summary>Numbers printed as R prints round(data.frame(...), digits), after the names of the rows, if there are any</summary>
static class Rounded
{
    public static void Print(int digits, IReadOnlyList<string> names, params double[][] columns)
    {
        Console.WriteLine(string.Concat(names.Select(n => $"{n,11}")));
        for (int i = 0; i < columns[0].Length; i++)
        {
            Console.WriteLine(string.Concat(columns.Select(c => $"{Report.Round(c[i], digits),11}")));
        }
    }
    public static string Vector(int digits, IEnumerable<double> values) => string.Join(" ", values.Select(v => Report.Round(v, digits)));
    /// <summary>The share of the rows for which a condition holds</summary>
    public static double Share(IReadOnlyList<int> rows, Func<int, bool> holds) => (double)rows.Count(holds) / rows.Count;
    public static double Correlation(double[] a, double[] b)
    {
        double meanA = a.Average(), meanB = b.Average();
        double Sum(Func<double, double, double> f) => a.Zip(b, (u, v) => f(u - meanA, v - meanB)).Sum();
        return Sum((u, v) => u * v) / Math.Sqrt(Sum((u, _) => u * u) * Sum((_, v) => v * v));
    }
}
```

<!-- end only -->
<!-- only php -->
<!-- helper -->
```php
/** Numbers printed as R prints round(data.frame(...), digits) */
final class Rounded
{
    public static function print(int $digits, array $columns): void
    {
        echo implode(' ', array_map(static fn (string $name): string => sprintf('%10s', $name), array_keys($columns))), "\n";
        foreach (array_keys(reset($columns)) as $i) {
            echo implode(' ', array_map(static fn (array $c): string => sprintf('%10s', Report::round($c[$i], $digits)), $columns)), "\n";
        }
    }

    public static function vector(int $digits, array $values): string
    {
        return implode(' ', array_map(static fn (float $v): string => Report::round($v, $digits), $values));
    }

    /** The share of the rows for which a condition holds */
    public static function share(array $rows, callable $holds): float
    {
        return count(array_filter($rows, $holds)) / count($rows);
    }

    public static function correlation(array $a, array $b): float
    {
        [$meanA, $meanB] = [array_sum($a) / count($a), array_sum($b) / count($b)];
        $sum = static fn (callable $f): float => array_sum(array_map(static fn (float $u, float $v): float => $f($u - $meanA, $v - $meanB), $a, $b));
        return $sum(static fn ($u, $v) => $u * $v) / sqrt($sum(static fn ($u, $v) => $u * $u) * $sum(static fn ($u, $v) => $v * $v));
    }
}
```

<!-- end only -->
<!-- only erlang -->
<!-- helper -->
```erlang
Mean = fun(Values) -> Sum(Values) / length(Values) end,
Means = fun(Lists) -> [Mean(L) || L <- Lists] end,
Transposed = fun(Lists) -> [[lists:nth(J, L) || L <- Lists] || J <- lists:seq(1, length(hd(Lists)))] end,
Correlation = fun(As, Bs) ->
    {DA, DB} = {[A - Mean(As) || A <- As], [B - Mean(Bs) || B <- Bs]},
    Products = fun(U, V) -> Sum([P * Q || {P, Q} <- lists:zip(U, V)]) end,
    Products(DA, DB) / math:sqrt(Products(DA, DA) * Products(DB, DB))
end,
%% columns as R prints round(data.frame(...), Digits), after the names of the rows, if there are any
PrintRounded = fun(Digits, Names, RowNames, Columns) ->
    Cells = Transposed([RColumn(C, Digits, decimals) || C <- Columns]),
    Line = fun(First, Rest) -> io:format("~s~s~n", [case RowNames of [] -> ""; _ -> string:pad(First, 15) end, [[" ", string:pad(R, 10, leading)] || R <- Rest]]) end,
    Line("", Names),
    [Line(First, Rest) || {First, Rest} <- lists:zip(case RowNames of [] -> ["" || _ <- Cells]; _ -> RowNames end, Cells)],
    ok
end,
%% the share of the pairs for which a condition holds
Share = fun(Holds, As, Bs) -> length([ok || {A, B} <- lists:zip(As, Bs), Holds(A, B)]) / length(As) end,
ok.
```

<!-- end only -->
<!-- only swift -->
<!-- helper -->
```swift
/// Numbers printed as R prints round(data.frame(...), digits)
func printRounded(_ digits: Int, _ names: [String], _ columns: [[Double]]) {
    func right(_ text: String) -> String { String(repeating: " ", count: max(0, 10 - text.count)) + text }
    print(names.map(right).joined(separator: " "))
    for i in columns[0].indices {
        print(columns.map { right(Report.round($0[i], digits)) }.joined(separator: " "))
    }
}
func rounded(_ digits: Int, _ values: [Double]) -> String { values.map { Report.round($0, digits) }.joined(separator: " ") }
func mean(_ values: [Double]) -> Double { values.reduce(0, +) / Double(values.count) }
func correlation(_ a: [Double], _ b: [Double]) -> Double {
    let (da, db) = (a.map { $0 - mean(a) }, b.map { $0 - mean(b) })
    func sum(_ u: [Double], _ v: [Double]) -> Double { zip(u, v).map { $0 * $1 }.reduce(0, +) }
    return sum(da, db) / (sum(da, da) * sum(db, db)).squareRoot()
}
/// The share of the rows for which a condition holds
func share(_ rows: [Int], _ holds: (Int) -> Bool) -> Double { Double(rows.filter(holds).count) / Double(rows.count) }
```

<!-- end only -->
<!-- only go -->
```go
clinics := ReadCSV(filepath.Join(data, "random_intercepts.csv"))
parts := bartmachine.DefaultExtendedOptions()
parts.LinearCovariates, parts.RandomIntercepts = []string{"x1"}, "g"
mixed := Must(bartmachine.BartMachineExtended(ctx, clinics.Without("y").Table(), bartmachine.Values(clinics.Column("y").Numbers), options(1, 1), parts))
linearPart := Must(mixed.GetLinearPart())
fmt.Println(RVector(Quantiles(linearPart.Values("beta"), 0.025, 0.5, 0.975)))
```
<!-- output -->
<!-- R: 2919 -->

<!-- end only -->
<!-- only rust -->
```rust
let clinics = read_csv(&data.join("random_intercepts.csv"));
let parts = bartmachine::ExtendedOptions::new().linear_covariates(["x1"]).random_intercepts("g");
let one_chain = |seed: i32| options.clone().num_chains(1).seed(seed);
let mixed = one_chain(1).bart_machine_extended(&clinics.without(&["y"]).table()?, &clinics.numbers("y"), &parts)?;
let linear_part = mixed.get_linear_part()?;
println!("{}", r_vector(&quantiles(&linear_part["beta"].values, &[0.025, 0.5, 0.975])));
```
<!-- output -->
<!-- R: 2919 -->

<!-- end only -->
<!-- only java -->
<!-- R: 2919 -->
```java
Frame clinics = Frame.read(data.resolve("random_intercepts.csv"));
ExtendedOptions linearAndIntercepts = ExtendedOptions.builder().linearCovariates("x1").randomIntercepts("g").build();
ExtendedModel mixed = Bart.bartMachineExtended(clinics.without("y").table(), Response.numeric(clinics.numbers("y")), oneChain.apply(1), linearAndIntercepts, run);
Results linearPart = mixed.getLinearPart();
System.out.println(Rounded.vector(6, Quantiles.of(linearPart.get("beta"), new double[] {0.025, 0.5, 0.975})));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 2919 -->
```csharp
BartOptions OneChain(int seed) => new() { NumChains = 1, Seed = seed };
Frame clinics = Frame.Read(Path.Combine(data, "random_intercepts.csv"));
var linearAndIntercepts = new ExtendedOptions { LinearCovariates = ["x1"], RandomIntercepts = "g" };
ExtendedModel mixed = Bart.BartMachineExtended(clinics.Without("y").Table(), clinics.Numbers("y"), OneChain(1), linearAndIntercepts, threads);
NamedArrays linearPart = mixed.GetLinearPart();
Console.WriteLine(Rounded.Vector(6, Report.Quantiles(linearPart.Vector("beta"), [0.025, 0.5, 0.975])));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 2919 -->
```php
$oneChain = static fn (int $seed): Options => new Options(numChains: 1, seed: $seed);
$clinics = Frame::read("$data/random_intercepts.csv");
$linearAndIntercepts = new ExtendedOptions(linearCovariates: ['x1'], randomIntercepts: 'g');
$mixed = Bart::bartMachineExtended($clinics->without('y')->table(), $clinics->numbers('y'), $oneChain(1), $linearAndIntercepts, $threads);
$linearPart = $mixed->getLinearPart();
echo Rounded::vector(6, Report::quantiles($linearPart->values('beta'), [0.025, 0.5, 0.975])), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
Clinics = ReadCSV(filename:join(Data, "random_intercepts.csv")),
{ok, Mixed} = bartmachine:bart_machine_extended(Without([<<"y">>], Clinics), Column(<<"y">>, Clinics),
                                                Options(1, 1, #{linear_covariates => [<<"x1">>], random_intercepts => <<"g">>})),
{ok, #{beta := Beta, random_intercepts := InterceptDraws}} = bartmachine:get_linear_part(Mixed),
io:format("~s~n", [RVector([Quantile(lists:flatten(Beta), P) || P <- [0.025, 0.5, 0.975]])]).
```
<!-- output -->
<!-- R: 2919 -->

<!-- end only -->
<!-- only ruby -->
```ruby
clinics = read("random_intercepts.csv")
one_chain = { num_chains: 1, num_threads: THREADS }
mixed = BartMachine.bart_machine_extended(without(clinics, "y"), clinics["y"], linear_covariates: ["x1"], random_intercepts: "g", seed: 1, **one_chain)
linear_part = mixed.get_linear_part
beta = [0.025, 0.5, 0.975].map { |p| quantile(linear_part["beta"].flatten, p) }
check(2919, beta: beta)
p beta.map { |v| v.round(6) }
```

<!-- end only -->
<!-- only javascript -->
```js
const clinics = readCsv(`${DATA}/random_intercepts.csv`);
const mixed = await bm.bartMachineExtended(without(clinics, "y"), clinics.y, { linearCovariates: ["x1"], randomIntercepts: "g", seed: 1, numChains: 1 });
const linearPart = mixed.getLinearPart();
const slope = [0.025, 0.5, 0.975].map((p) => quantile([...linearPart.beta.data], p));
check(2919, { beta: slope });
console.log(round(slope, 6));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 2919 -->
```swift
func chainOf(_ seed: Int32) -> BartOptions {   // the options of a model of one chain
    var of = BartOptions()
    (of.numChains, of.seed) = (1, seed)
    return of
}
let clinics = try Frame.read(data.appendingPathComponent("random_intercepts.csv"))
var linearAndIntercepts = ExtendedOptions()
(linearAndIntercepts.linearCovariates, linearAndIntercepts.randomIntercepts) = (["x1"], "g")
let mixed = try Bart.bartMachineExtended(try clinics.without("y").table(), .numeric(clinics.numbers("y")), options: chainOf(1),
                                         extendedOptions: linearAndIntercepts, run: run)
let linearPart = try mixed.getLinearPart()
print(rounded(6, Report.quantiles(try linearPart.vector("beta"), [0.025, 0.5, 0.975])))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
clinics = read("random_intercepts.csv")
mixed = bm.bart_machine(clinics[["x1", "x2", "g"]], clinics["y"], linear_covariates="x1", random_intercepts="g", seed=1, num_chains=1)
linear_part = mixed.get_linear_part()
beta = np.quantile(linear_part["beta"], [0.025, 0.5, 0.975])
check(2919, beta=beta)
beta.round(6)
```
<!-- R: 2919 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[X_clinics, y_clinics] = withoutField(readCsv(fullfile(DATA, 'random_intercepts.csv')), 'y');
mixed = bartmachine.bartMachineExtended(X_clinics, y_clinics, 'LinearCovariates', {'x1'}, 'RandomIntercepts', 'g', 'Seed', 1, 'NumChains', 1);
linearPart = getLinearPart(mixed);
slope = quantile7(linearPart.beta, [0.025 0.5 0.975]);
fprintf('%.6f ', slope); fprintf('\n');
check(2919, 'beta', slope);
```
<!-- R: 2919 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
<!-- only go -->
```go
trueIntercepts := ReadCSV(filepath.Join(data, "random_intercepts_groups.csv")).Column("intercept").Numbers
intercepts := Must(bartmachine.Reduce(linearPart.Get("random_intercepts").Matrix(), false, true, false)) // the means of the columns
fmt.Println(Round(Correlation(trueIntercepts, intercepts), 3))
```
<!-- output -->
<!-- R: 2936 -->

<!-- end only -->
<!-- only rust -->
```rust
let true_intercepts = read_csv(&data.join("random_intercepts_groups.csv")).numbers("intercept");
let intercept_draws = linear_part["random_intercepts"].to_matrix(); // a column per group
let intercepts: Vec<f64> = (0..8).map(|g| bartmachine::mean(intercept_draws.column(g))).collect();
println!("{}", round(correlation(&true_intercepts, &intercepts), 3));
```
<!-- output -->
<!-- R: 2936 -->

<!-- end only -->
<!-- only java -->
<!-- R: 2936 -->
```java
double[] trueIntercepts = Frame.read(data.resolve("random_intercepts_groups.csv")).numbers("intercept");
System.out.println(Rounded.vector(3, Rounded.correlation(trueIntercepts, linearPart.matrix("random_intercepts").columnMeans())));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 2936 -->
```csharp
double[] trueIntercepts = Frame.Read(Path.Combine(data, "random_intercepts_groups.csv")).Numbers("intercept");
double[] intercepts = Enumerable.Range(0, 8).Select(g => Report.Column(linearPart.Matrix("random_intercepts"), g).Average()).ToArray();
Console.WriteLine(Report.Round(Rounded.Correlation(trueIntercepts, intercepts), 3));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 2936 -->
```php
$trueIntercepts = Frame::read("$data/random_intercepts_groups.csv")->numbers('intercept');
echo Report::round(Rounded::correlation($trueIntercepts, $linearPart->matrix('random_intercepts')->columnMeans()), 3), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
TrueIntercepts = Column(<<"intercept">>, ReadCSV(filename:join(Data, "random_intercepts_groups.csv"))),
io:format("~s~n", [Show(Round(Correlation(TrueIntercepts, Means(Transposed(InterceptDraws))), 3))]).
```
<!-- output -->
<!-- R: 2936 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
function correlation(a, b) {
  const ma = mean(a), mb = mean(b);
  const sum = (f) => a.reduce((total, _, i) => total + f(a[i] - ma, b[i] - mb), 0);
  return sum((u, v) => u * v) / Math.sqrt(sum((u) => u * u) * sum((_, v) => v * v));
}
const trueIntercepts = readCsv(`${DATA}/random_intercepts_groups.csv`).intercept;
const withTruth = correlation(trueIntercepts, trueIntercepts.map((_, g) => mean(linearPart.random_intercepts.column(g))));
check(2936, { correlation: withTruth });
console.log(round(withTruth, 3));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 2936 -->
```swift
let trueIntercepts = try Frame.read(data.appendingPathComponent("random_intercepts_groups.csv")).numbers("intercept")
print(Report.round(correlation(trueIntercepts, try linearPart.matrix("random_intercepts").columnMeans()), 3))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
true_intercepts = pd.read_csv(DATA / "random_intercepts_groups.csv")["intercept"]
correlation = np.corrcoef(true_intercepts, linear_part["random_intercepts"].mean(axis=0))[0, 1]
check(2936, correlation=correlation)
round(correlation, 3)
```
<!-- R: 2936 -->

<!-- end only -->
<!-- only matlab -->
```matlab
groups = readCsv(fullfile(DATA, 'random_intercepts_groups.csv'));
withTruth = corrcoef(groups.intercept, mean(linearPart.random_intercepts, 1)');
fprintf('%.3f\n', withTruth(1, 2));
check(2936, 'correlation', withTruth(1, 2));
```
<!-- R: 2936 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the linear part is on the probit scale and the latent variables of the probit model carry it.

<!-- only swift -->
### Censored responses
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Censored responses
<!-- end only -->

For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in {{censored}}; {{y_upper}} instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

<!-- only go -->
```go
timesData := ReadCSV(filepath.Join(data, "censored.csv"))
xTimes, logTimes := timesData.Without("y", "censored").Table(), bartmachine.Values(timesData.Column("y").Numbers)
lost := bartmachine.DefaultExtendedOptions()
for _, c := range timesData.Column("censored").Numbers {
	lost.Censored = append(lost.Censored, c == 1)
}
aft := Must(bartmachine.BartMachineExtended(ctx, xTimes, logTimes, options(2, 1), lost))
naive := Must(bartmachine.BartMachine(ctx, xTimes, logTimes, options(2, 1)))
threePoints := bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.5, 0.9}).Numbers("x2", []float64{0.5, 0.5, 0.5})
ofAft, ofNaive := Must(aft.Predict(ctx, threePoints, 0.95, false)).Values("mean"), Must(naive.Predict(ctx, threePoints))
atX1 := func(i int) []float64 { return []float64{ofAft[i], ofNaive[i]} }
PrintRounded(2, []string{"low", "middle", "high"}, []string{"aft", "naive"}, atX1(0), atX1(1), atX1(2))
```
<!-- output -->
<!-- R: 2959 -->

<!-- end only -->
<!-- only rust -->
```rust
let times_data = read_csv(&data.join("censored.csv"));
let (x_times, log_times) = (times_data.without(&["y", "censored"]).table()?, times_data.numbers("y"));
let censored: Vec<bool> = times_data.numbers("censored").iter().map(|&c| c == 1.0).collect();
let aft = one_chain(2).bart_machine_extended(&x_times, &log_times, &bartmachine::ExtendedOptions::new().censored(censored))?;
let naive = one_chain(2).bart_machine(&x_times, &log_times)?;
let three_rows = Table::new().numbers("x1", vec![0.1, 0.5, 0.9])?.numbers("x2", vec![0.5; 3])?;
let (of_aft, of_naive) = (aft.predict(&three_rows, 0.95, false)?, naive.predict(&three_rows)?);
let at_x1: Vec<[f64; 2]> = (0..3).map(|i| [of_aft["mean"].values[i], of_naive[i]]).collect();
println!("{}", rounded_table(2, &["aft", "naive"], &[("low", &at_x1[0]), ("middle", &at_x1[1]), ("high", &at_x1[2])]));
```
<!-- output -->
<!-- R: 2959 -->

<!-- end only -->
<!-- only java -->
<!-- R: 2959 -->
```java
Frame timesData = Frame.read(data.resolve("censored.csv"));
DataTable xTimes = timesData.without("y", "censored").table();
Response logTimes = Response.numeric(timesData.numbers("y"));
double[] isCensored = timesData.numbers("censored");
boolean[] censored = new boolean[isCensored.length];
for (int i = 0; i < censored.length; i++) {
    censored[i] = isCensored[i] == 1;
}
ExtendedModel aft = Bart.bartMachineExtended(xTimes, logTimes, oneChain.apply(2), ExtendedOptions.builder().censored(censored).build(), run);
BartModel naive = Bart.bartMachine(xTimes, logTimes, oneChain.apply(2), run);
DataTable threeRows = DataTable.builder().numbers("x1", new double[] {0.1, 0.5, 0.9}).numbers("x2", new double[] {0.5, 0.5, 0.5}).build();
System.out.println("aft   " + Rounded.vector(2, aft.predict(threeRows, 0.95, false, run).get("mean")));
System.out.println("naive " + Rounded.vector(2, naive.predict(threeRows)));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 2959 -->
```csharp
Frame timesData = Frame.Read(Path.Combine(data, "censored.csv"));
BartData xTimes = timesData.Without("y", "censored").Table();
double[] logTimes = timesData.Numbers("y");
var lost = new ExtendedOptions { Censored = timesData.Numbers("censored").Select(c => c == 1).ToArray() };
ExtendedModel aft = Bart.BartMachineExtended(xTimes, logTimes, OneChain(2), lost, threads);
BartModel naive = Bart.BartMachine(xTimes, logTimes, OneChain(2), threads);
BartData threeRows = new() { { "x1", [0.1, 0.5, 0.9] }, { "x2", [0.5, 0.5, 0.5] } };
Console.WriteLine("aft   " + Rounded.Vector(2, aft.Predict(threeRows).Vector("mean")));
Console.WriteLine("naive " + Rounded.Vector(2, naive.Predict(threeRows)));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 2959 -->
```php
$timesData = Frame::read("$data/censored.csv");
$xTimes = $timesData->without('y', 'censored')->table();
$lost = new ExtendedOptions(censored: array_map(static fn (float $c): bool => $c === 1.0, $timesData->numbers('censored')));
$aft = Bart::bartMachineExtended($xTimes, $timesData->numbers('y'), $oneChain(2), $lost, $threads);
$naive = Bart::bartMachine($xTimes, $timesData->numbers('y'), $oneChain(2), $threads);
$threeRows = DataTable::builder()->numbers('x1', [0.1, 0.5, 0.9])->numbers('x2', [0.5, 0.5, 0.5])->build();
echo 'aft   ', Rounded::vector(2, $aft->predict($threeRows)['mean']), "\nnaive ", Rounded::vector(2, $naive->predict($threeRows)), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
TimesData = ReadCSV(filename:join(Data, "censored.csv")),
{XTimes, LogTimes} = {Without([<<"y">>, <<"censored">>], TimesData), Column(<<"y">>, TimesData)},
Censored = [C == 1 || C <- Column(<<"censored">>, TimesData)],
{ok, Aft} = bartmachine:bart_machine_extended(XTimes, LogTimes, Options(2, 1, #{censored => Censored})),
{ok, Naive} = bartmachine:bart_machine(XTimes, LogTimes, Options(2, 1, #{})),
ThreeRows = [{x1, [0.1, 0.5, 0.9]}, {x2, [0.5, 0.5, 0.5]}],
{{ok, #{mean := OfAft}}, {ok, OfNaive}} = {bartmachine:predict(Aft, ThreeRows, #{}), bartmachine:predict(Naive, ThreeRows)},
PrintRounded(2, ["low", "middle", "high"], ["aft", "naive"], Transposed([OfAft, OfNaive])).
```
<!-- output -->
<!-- R: 2959 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const timesData = readCsv(`${DATA}/censored.csv`);
const XTimes = without(timesData, "y", "censored");
const aft = await bm.bartMachineExtended(XTimes, timesData.y, { censored: timesData.censored.map((v) => v === 1), seed: 2, numChains: 1 });
const naive = await bm.bartMachine(XTimes, timesData.y, { seed: 2, numChains: 1 });
const grid = { x1: [0.1, 0.5, 0.9], x2: [0.5, 0.5, 0.5] };
const ofAft = (await aft.predict(grid)).mean, ofNaive = await naive.predict(grid);
check(2959, { table: [...ofAft, ...ofNaive] });
console.log({ aft: round(ofAft, 2), naive: round(ofNaive, 2) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 2959 -->
```swift
let timesData = try Frame.read(data.appendingPathComponent("censored.csv"))
let xTimes = try timesData.without("y", "censored").table()
let logTimes = Response.numeric(timesData.numbers("y"))
var lost = ExtendedOptions()
lost.censored = timesData.numbers("censored").map { $0 == 1 }
let aft = try Bart.bartMachineExtended(xTimes, logTimes, options: chainOf(2), extendedOptions: lost, run: run)
let naive = try Bart.bartMachine(xTimes, logTimes, options: chainOf(2), run: run)
let threeRows = try DataTable(rows: [[0.1, 0.5], [0.5, 0.5], [0.9, 0.5]], names: ["x1", "x2"])
print("aft  ", rounded(2, try aft.predict(threeRows).vector("mean")))
print("naive", rounded(2, try naive.predict(threeRows)))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
times = pd.read_csv(DATA / "censored.csv")
covariates = times[["x1", "x2"]]
aft = bm.bart_machine(covariates, times["y"], censored=times["censored"] == 1, seed=2, num_chains=1)
naive = bm.bart_machine(covariates, times["y"], seed=2, num_chains=1)
grid = pd.DataFrame({"x1": [0.1, 0.5, 0.9], "x2": 0.5})
table = np.array([aft.predict(grid)["mean"], naive.predict(grid)])
check(2959, table=table)
pd.DataFrame(table.round(2), index=["aft", "naive"])
```
<!-- R: 2959 -->

<!-- end only -->
<!-- only matlab -->
```matlab
timesData = readCsv(fullfile(DATA, 'censored.csv'));
X_times = rmfield(timesData, {'y', 'censored'});
aft = bartmachine.bartMachineExtended(X_times, timesData.y, 'Censored', timesData.censored == 1, 'Seed', 2, 'NumChains', 1);
naive = bartmachine.bartMachine(X_times, timesData.y, 'Seed', 2, 'NumChains', 1);
threeRows = struct('x1', [0.1; 0.5; 0.9], 'x2', [0.5; 0.5; 0.5]);
ofAft = predict(aft, threeRows);
ofNaive = predict(naive, threeRows);
fprintf('aft   %.2f %.2f %.2f\n', ofAft.mean);
fprintf('naive %.2f %.2f %.2f\n', ofNaive);
check(2959, 'table', [ofAft.mean(:); ofNaive(:)]);
```
<!-- R: 2959 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
{{aft_survival}} gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is normal with the draw's mean $f(\mathbf{x})$ and standard deviation $\sigma$, so $S(t \mid \mathbf{x})$ is the mean over the draws of $1 - \Phi((\log t - f(\mathbf{x}))/\sigma)$, the median survival time of a draw is $\exp(f(\mathbf{x}))$, and the restricted mean survival time is the area under $S$ (computed by the trapezoid rule on the given times). The probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

<!-- only go -->
```go
aftCurves := Must(aft.BartMachineAftSurvival(ctx, threePoints, []float64{5, 10, 20, 40}, nil))
survivalAt := aftCurves.Get("survival_mean").Matrix() // a row per time
PrintRounded(3, []string{"S(5)", "S(10)", "S(20)", "S(40)"}, nil, survivalAt.Row(0), survivalAt.Row(1), survivalAt.Row(2), survivalAt.Row(3))
```
<!-- output -->
<!-- R: 2991 -->

<!-- end only -->
<!-- only rust -->
```rust
let aft_curves = aft.bart_machine_aft_survival(&three_rows, &[5.0, 10.0, 20.0, 40.0], true, None, 0.95, false)?;
let survival_at = |time: usize| (0..3).map(|i| aft_curves["survival_mean"].values[time + 4 * i]).collect::<Vec<f64>>(); // times x rows
println!("{}", rounded_table(3, &[], &[("S(5)", &survival_at(0)), ("S(10)", &survival_at(1)), ("S(20)", &survival_at(2)), ("S(40)", &survival_at(3))]));
```
<!-- output -->
<!-- R: 2991 -->

<!-- end only -->
<!-- only java -->
<!-- R: 2991 -->
```java
Results aftCurves = aft.bartMachineAftSurvival(threeRows, new double[] {5, 10, 20, 40}, true, Double.NaN, 0.95, false, run);
Matrix survivalAt = aftCurves.matrix("survival_mean");   // a row per time, a column per new row
for (int i = 0; i < 3; i++) {
    System.out.println(Rounded.vector(3, survivalAt.column(i)));
}
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 2991 -->
```csharp
NamedArrays aftCurves = aft.BartMachineAftSurvival(threeRows, [5, 10, 20, 40]);
double[,] survivalAt = aftCurves.Matrix("survival_mean");   // a row per time, a column per new row
for (int i = 0; i < 3; i++)
{
    Console.WriteLine(Rounded.Vector(3, Report.Column(survivalAt, i)));
}
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 2991 -->
```php
$aftCurves = $aft->bartMachineAftSurvival($threeRows, [5, 10, 20, 40]);
$survivalAt = $aftCurves->matrix('survival_mean');   // a row per time, a column per new row
foreach ([0, 1, 2] as $i) {
    echo Rounded::vector(3, $survivalAt->column($i)), "\n";
}
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{survival_mean := SurvivalAt} = AftCurves} = bartmachine:bart_machine_aft_survival(Aft, ThreeRows, [5, 10, 20, 40], #{}),   % a row per time
PrintRounded(3, ["S(5)", "S(10)", "S(20)", "S(40)"], [], SurvivalAt).
```
<!-- output -->
<!-- R: 2991 -->

<!-- end only -->
<!-- only ruby -->
```ruby
curves = aft.bart_machine_aft_survival(grid, [5, 10, 20, 40])
survival = curves["survival_mean"].transpose
check(2991, survival: survival)
survival.each { |row| p row.map { |v| v.round(3) } }
```

<!-- end only -->
<!-- only javascript -->
```js
const curves = await aft.bartMachineAftSurvival(grid, [5, 10, 20, 40]);
const survivalByRow = [0, 1, 2].map((i) => curves.survival_mean.column(i));
check(2991, { survival: survivalByRow.flatMap((row) => [...row]) });
console.log(survivalByRow.map((row) => round(row, 3)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 2991 -->
```swift
let aftCurves = try aft.bartMachineAftSurvival(threeRows, times: [5, 10, 20, 40])
let survivalAt = try aftCurves.matrix("survival_mean")   // a row per time, a column per new row
for i in 0..<3 {
    print(rounded(3, survivalAt.column(i)))
}
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
curves = aft.bart_machine_aft_survival(grid, times=[5, 10, 20, 40])
check(2991, survival=curves["survival_mean"].T)
curves["survival_mean"].T.round(3)
```
<!-- R: 2991 -->

<!-- end only -->
<!-- only matlab -->
```matlab
aftCurves = bartMachineAftSurvival(aft, threeRows, [5 10 20 40]);
fprintf('%.3f %.3f %.3f %.3f\n', aftCurves.survival_mean);   % times x rows: a line per row
check(2991, 'survival', aftCurves.survival_mean);
```
<!-- R: 2991 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine_aft_survival in 1/3, times(5 10 20 40) generate(c)
list c_s1 c_s2 c_s3 c_s4
```
<!-- R: 2991 -->

<!-- end only -->
and the median survival times with their intervals:

<!-- only go -->
```go
PrintRounded(6, []string{"estimate", "lower", "upper"}, nil, aftCurves.Values("median_estimate"), aftCurves.Values("median_lower"), aftCurves.Values("median_upper"))
```
<!-- output -->
<!-- R: 3001 -->

<!-- end only -->
<!-- only rust -->
```rust
let median = |end: &str| aft_curves[format!("median_{end}").as_str()].values.clone();
println!("{}", rounded_table(6, &[], &[("estimate", &median("estimate")), ("lower", &median("lower")), ("upper", &median("upper"))]));
```
<!-- output -->
<!-- R: 3001 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3001 -->
```java
Rounded.print(6, List.of("estimate", "lower", "upper"), List.of(), aftCurves.get("median_estimate"), aftCurves.get("median_lower"), aftCurves.get("median_upper"));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3001 -->
```csharp
Rounded.Print(6, ["estimate", "lower", "upper"], aftCurves.Vector("median_estimate"), aftCurves.Vector("median_lower"), aftCurves.Vector("median_upper"));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3001 -->
```php
Rounded::print(6, ['estimate' => $aftCurves['median_estimate'], 'lower' => $aftCurves['median_lower'], 'upper' => $aftCurves['median_upper']]);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
PrintRounded(6, ["estimate", "lower", "upper"], [], [maps:get(Key, AftCurves) || Key <- [median_estimate, median_lower, median_upper]]).
```
<!-- output -->
<!-- R: 3001 -->

<!-- end only -->
<!-- only ruby -->
```ruby
median = curves.values_at("median_estimate", "median_lower", "median_upper").transpose
check(3001, median: median)
median.each { |row| p row.map { |v| v.round(6) } }
```

<!-- end only -->
<!-- only javascript -->
```js
const medianTimes = [0, 1, 2].map((i) => [curves.median_estimate[i], curves.median_lower[i], curves.median_upper[i]]);
check(3001, { median: medianTimes.flat() });
console.log(medianTimes.map((row) => round(row, 6)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3001 -->
```swift
printRounded(6, ["estimate", "lower", "upper"], try ["median_estimate", "median_lower", "median_upper"].map { try aftCurves.vector($0) })
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
median = np.column_stack([curves[f"median_{name}"] for name in ("estimate", "lower", "upper")])
check(3001, median=median)
pd.DataFrame(median.round(6), columns=["estimate", "lower", "upper"])
```
<!-- R: 3001 -->

<!-- end only -->
<!-- only matlab -->
```matlab
medians = [aftCurves.median_estimate(:), aftCurves.median_lower(:), aftCurves.median_upper(:)]';
fprintf('%9.6f %9.6f %9.6f\n', medians);
check(3001, 'median', medians);
```
<!-- R: 3001 -->

<!-- end only -->
<!-- only stata -->
```stata
list c_median_estimate c_median_lower c_median_upper
```
<!-- R: 3001 -->

<!-- end only -->
The true median survival times are $\exp(1.2) = 3.3$, $\exp(2) = 7.4$ and $\exp(2.8) = 16.4$.

For survival times, *Survival times* below models the hazard in discrete time instead.

<!-- only swift -->
### Heteroskedastic BART
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Heteroskedastic BART
<!-- end only -->

With {{heteroskedastic}} the noise variance depends on $\mathbf{x}$: $s^2(\mathbf{x})$ is the prior estimate of $\sigma^2$ times the product of the leaf values of a second forest of {{num_variance_trees}} trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the variance forest of stochtree. The mean forest's leaf updates and Metropolis-Hastings ratios then weight each row by $1/s^2(\mathbf{x})$, and the variance forest is updated in the same iteration from the squared residuals, on the logarithmic scale. {{variance_prior_sd}} sets how much the noise may vary a priori. Prediction intervals use the $s^2(\mathbf{x})$ of each row, and {{sd_posterior}} gives the posterior of $s(\mathbf{x})$. The mean of its draws at three new rows:

<!-- only go -->
```go
noisy := ReadCSV(filepath.Join(data, "heteroskedastic.csv"))
growingNoise := bartmachine.DefaultExtendedOptions()
growingNoise.Heteroskedastic = true
noisyModel := Must(bartmachine.BartMachineExtended(ctx, noisy.Without("y").Table(), bartmachine.Values(noisy.Column("y").Numbers), options(4, 1), growingNoise))
noisyRows := bartmachine.NewTable().Numbers("x1", []float64{0.5, 0.5, 0.5}).Numbers("x2", []float64{0.1, 0.5, 0.9})
sdHat := Must(bartmachine.Reduce(Must(noisyModel.BartMachineGetSdPosterior(ctx, noisyRows)), true, true, false)) // the means of the rows
fmt.Println(strings.Join(RColumn(sdHat, 2, false), " "))
```
<!-- output -->
<!-- R: 3031 -->

<!-- end only -->
<!-- only rust -->
```rust
let noisy = read_csv(&data.join("heteroskedastic.csv"));
let growing_noise = bartmachine::ExtendedOptions::new().heteroskedastic(true);
let noisy_model = one_chain(4).bart_machine_extended(&noisy.without(&["y"]).table()?, &noisy.numbers("y"), &growing_noise)?;
let noisy_rows = Table::new().numbers("x1", vec![0.5; 3])?.numbers("x2", vec![0.1, 0.5, 0.9])?;
let sd_hat = bartmachine::reduce(&noisy_model.bart_machine_get_sd_posterior(&noisy_rows)?, bartmachine::Over::Rows, true, false)?;
println!("{}", column(&sd_hat, 2, false).join(" "));
```
<!-- output -->
<!-- R: 3031 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3031 -->
```java
Frame noisy = Frame.read(data.resolve("heteroskedastic.csv"));
ExtendedOptions growingNoise = ExtendedOptions.builder().heteroskedastic(true).build();
ExtendedModel noisyModel = Bart.bartMachineExtended(noisy.without("y").table(), Response.numeric(noisy.numbers("y")), oneChain.apply(4), growingNoise, run);
DataTable noisyRows = DataTable.builder().numbers("x1", new double[] {0.5, 0.5, 0.5}).numbers("x2", new double[] {0.1, 0.5, 0.9}).build();
System.out.println(Rounded.vector(2, noisyModel.bartMachineGetSdPosterior(noisyRows, run).rowMeans()));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3031 -->
```csharp
Frame noisy = Frame.Read(Path.Combine(data, "heteroskedastic.csv"));
var growingNoise = new ExtendedOptions { Heteroskedastic = true };
ExtendedModel noisyModel = Bart.BartMachineExtended(noisy.Without("y").Table(), noisy.Numbers("y"), OneChain(4), growingNoise, threads);
BartData noisyRows = new() { { "x1", [0.5, 0.5, 0.5] }, { "x2", [0.1, 0.5, 0.9] } };
double[,] sdDraws = noisyModel.BartMachineGetSdPosterior(noisyRows);   // a row per new row, a column per draw
Console.WriteLine(Rounded.Vector(2, Enumerable.Range(0, 3).Select(i => Enumerable.Range(0, sdDraws.GetLength(1)).Average(d => sdDraws[i, d]))));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3031 -->
```php
$noisy = Frame::read("$data/heteroskedastic.csv");
$growingNoise = new ExtendedOptions(heteroskedastic: true);
$noisyModel = Bart::bartMachineExtended($noisy->without('y')->table(), $noisy->numbers('y'), $oneChain(4), $growingNoise, $threads);
$noisyRows = DataTable::builder()->numbers('x1', [0.5, 0.5, 0.5])->numbers('x2', [0.1, 0.5, 0.9])->build();
echo Rounded::vector(2, $noisyModel->bartMachineGetSdPosterior($noisyRows)->rowMeans()), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
Noisy = ReadCSV(filename:join(Data, "heteroskedastic.csv")),
{ok, NoisyModel} = bartmachine:bart_machine_extended(Without([<<"y">>], Noisy), Column(<<"y">>, Noisy), Options(4, 1, #{heteroskedastic => true})),
NoisyRows = [{x1, [0.5, 0.5, 0.5]}, {x2, [0.1, 0.5, 0.9]}],
{ok, SdDraws} = bartmachine:bart_machine_get_sd_posterior(NoisyModel, NoisyRows),
io:format("~s~n", [lists:join(" ", RColumn(Means(SdDraws), 2, decimals))]).
```
<!-- output -->
<!-- R: 3031 -->

<!-- end only -->
<!-- only ruby -->
```ruby
noisy = read("heteroskedastic.csv")
het = BartMachine.bart_machine_extended(without(noisy, "y"), noisy["y"], heteroskedastic: true, seed: 4, **one_chain)
new_rows = { "x1" => [0.5] * 3, "x2" => [0.1, 0.5, 0.9] }
sd_hat = het.bart_machine_get_sd_posterior(new_rows).map { |draws| mean(draws) }
check(3031, sd: sd_hat)
p sd_hat.map { |v| v.round(2) }
```

<!-- end only -->
<!-- only javascript -->
```js
const noisy = readCsv(`${DATA}/heteroskedastic.csv`);
const noisyModel = await bm.bartMachineExtended(without(noisy, "y"), noisy.y, { heteroskedastic: true, seed: 4, numChains: 1 });
const noisyRows = { x1: [0.5, 0.5, 0.5], x2: [0.1, 0.5, 0.9] };
const sdDraws = await noisyModel.bartMachineGetSdPosterior(noisyRows);
const sdHat = [0, 1, 2].map((i) => mean(sdDraws.row(i)));
check(3031, { sd: sdHat });
console.log(round(sdHat, 2));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3031 -->
```swift
let noisy = try Frame.read(data.appendingPathComponent("heteroskedastic.csv"))
var growingNoise = ExtendedOptions()
growingNoise.heteroskedastic = true
let noisyModel = try Bart.bartMachineExtended(try noisy.without("y").table(), .numeric(noisy.numbers("y")), options: chainOf(4),
                                              extendedOptions: growingNoise, run: run)
let noisyRows = try DataTable(rows: [[0.5, 0.1], [0.5, 0.5], [0.5, 0.9]], names: ["x1", "x2"])
print(rounded(2, try noisyModel.bartMachineGetSdPosterior(noisyRows).rowMeans))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
noisy = pd.read_csv(DATA / "heteroskedastic.csv")
het = bm.bart_machine(noisy[["x1", "x2"]], noisy["y"], heteroskedastic=True, seed=4, num_chains=1)
new = pd.DataFrame({"x1": 0.5, "x2": [0.1, 0.5, 0.9]})
sd_hat = het.bart_machine_get_sd_posterior(new).mean(axis=1)
check(3031, sd=sd_hat)
sd_hat.round(2)
```
<!-- R: 3031 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[X_noisy, y_noisy] = withoutField(readCsv(fullfile(DATA, 'heteroskedastic.csv')), 'y');
noisyModel = bartmachine.bartMachineExtended(X_noisy, y_noisy, 'Heteroskedastic', true, 'Seed', 4, 'NumChains', 1);
noisyRows = struct('x1', [0.5; 0.5; 0.5], 'x2', [0.1; 0.5; 0.9]);
sdHat = mean(bartMachineGetSdPosterior(noisyModel, noisyRows), 2);
fprintf('%.2f ', sdHat); fprintf('\n');
check(3031, 'sd', sdHat);
```
<!-- R: 3031 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
and the prediction intervals there:

<!-- only go -->
```go
ofNoisy := Must(noisyModel.Predict(ctx, noisyRows, 0.95, false))
PrintRounded(2, []string{"pi_lower", "pi_upper"}, nil, ofNoisy.Values("prediction_lower"), ofNoisy.Values("prediction_upper"))
```
<!-- output -->
<!-- R: 3044 -->

<!-- end only -->
<!-- only rust -->
```rust
let of_noisy = noisy_model.predict(&noisy_rows, 0.95, false)?;
println!("{}", rounded_table(2, &[], &[("pi_lower", &of_noisy["prediction_lower"].values), ("pi_upper", &of_noisy["prediction_upper"].values)]));
```
<!-- output -->
<!-- R: 3044 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3044 -->
```java
Results ofNoisy = noisyModel.predict(noisyRows, 0.95, false, run);
Rounded.print(2, List.of("pi_lower", "pi_upper"), List.of(), ofNoisy.get("prediction_lower"), ofNoisy.get("prediction_upper"));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3044 -->
```csharp
NamedArrays ofNoisy = noisyModel.Predict(noisyRows);
Rounded.Print(2, ["pi_lower", "pi_upper"], ofNoisy.Vector("prediction_lower"), ofNoisy.Vector("prediction_upper"));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3044 -->
```php
$ofNoisy = $noisyModel->predict($noisyRows);
Rounded::print(2, ['pi_lower' => $ofNoisy['prediction_lower'], 'pi_upper' => $ofNoisy['prediction_upper']]);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{prediction_lower := NoisyLower, prediction_upper := NoisyUpper}} = bartmachine:predict(NoisyModel, NoisyRows, #{}),
PrintRounded(2, ["pi_lower", "pi_upper"], [], [NoisyLower, NoisyUpper]).
```
<!-- output -->
<!-- R: 3044 -->

<!-- end only -->
<!-- only ruby -->
```ruby
intervals = het.predict(new_rows).values_at("prediction_lower", "prediction_upper").transpose
check(3044, pi: intervals)
intervals.each { |row| p row.map { |v| v.round(2) } }
```

<!-- end only -->
<!-- only javascript -->
```js
const ofNoisy = await noisyModel.predict(noisyRows);
const noisyIntervals = [0, 1, 2].map((i) => [ofNoisy.prediction_lower[i], ofNoisy.prediction_upper[i]]);
check(3044, { pi: noisyIntervals.flat() });
console.log(noisyIntervals.map((row) => round(row, 2)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3044 -->
```swift
let ofNoisy = try noisyModel.predict(noisyRows)
printRounded(2, ["pi_lower", "pi_upper"], [try ofNoisy.vector("prediction_lower"), try ofNoisy.vector("prediction_upper")])
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
predicted = het.predict(new)
intervals = np.column_stack([predicted["prediction_lower"], predicted["prediction_upper"]])
check(3044, pi=intervals)
intervals.round(2)
```
<!-- R: 3044 -->

<!-- end only -->
<!-- only matlab -->
```matlab
ofNoisy = predict(noisyModel, noisyRows);
noisyIntervals = [ofNoisy.prediction_lower(:), ofNoisy.prediction_upper(:)]';
fprintf('%.2f %.2f\n', noisyIntervals);
check(3044, 'pi', noisyIntervals);
```
<!-- R: 3044 -->

<!-- end only -->
<!-- only stata -->
```stata
predict pi_lower pi_upper, prediction
list x2 pi_lower pi_upper
```
<!-- R: 3044 -->

<!-- end only -->
The true standard deviations are 0.2, 0.6 and 1.0.

When the noise grows with a predictor, a model with one $\sigma^2$ is wrong in two ways. Its prediction intervals have one width everywhere, too wide where the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the mean is linear, $5x_1 + 3x_2$, and the standard deviation is $0.05 + 2.5x_1^2$, growing with $x_1$; $x_3$ is noise:

<!-- only go -->
```go
growing, growingTest := ReadCSV(filepath.Join(data, "growing_noise_train.csv")), ReadCSV(filepath.Join(data, "growing_noise_test.csv"))
xGrowing, xGrowingTest := growing.Without("y", "y_flat", "y_mult").Table(), growingTest.Without("y").Table()
yGrowing := bartmachine.Values(growing.Column("y").Numbers)
plain := Must(bartmachine.BartMachine(ctx, xGrowing, yGrowing, options(6, 1)))
het := Must(bartmachine.BartMachineExtended(ctx, xGrowing, yGrowing, options(6, 1), growingNoise))
```

<!-- end only -->
<!-- only rust -->
```rust
let (growing, growing_test) = (read_csv(&data.join("growing_noise_train.csv")), read_csv(&data.join("growing_noise_test.csv")));
let (x_growing, x_growing_test) = (growing.without(&["y", "y_flat", "y_mult"]).table()?, growing_test.without(&["y"]).table()?);
let plain = one_chain(6).bart_machine(&x_growing, &growing.numbers("y"))?;
let het = one_chain(6).bart_machine_extended(&x_growing, &growing.numbers("y"), &growing_noise)?;
```

<!-- end only -->
<!-- only java -->
```java
Frame growing = Frame.read(data.resolve("growing_noise_train.csv")), growingTest = Frame.read(data.resolve("growing_noise_test.csv"));
DataTable xGrowing = growing.without("y", "y_flat", "y_mult").table(), xGrowingTest = growingTest.without("y").table();
BartModel plain = Bart.bartMachine(xGrowing, Response.numeric(growing.numbers("y")), oneChain.apply(6), run);
ExtendedModel het = Bart.bartMachineExtended(xGrowing, Response.numeric(growing.numbers("y")), oneChain.apply(6), growingNoise, run);
```

<!-- end only -->
<!-- only csharp -->
```csharp
Frame growing = Frame.Read(Path.Combine(data, "growing_noise_train.csv")), growingTest = Frame.Read(Path.Combine(data, "growing_noise_test.csv"));
BartData xGrowing = growing.Without("y", "y_flat", "y_mult").Table(), xGrowingTest = growingTest.Without("y").Table();
BartModel plain = Bart.BartMachine(xGrowing, growing.Numbers("y"), OneChain(6), threads);
ExtendedModel het = Bart.BartMachineExtended(xGrowing, growing.Numbers("y"), OneChain(6), growingNoise, threads);
```

<!-- end only -->
<!-- only php -->
```php
[$growing, $growingTest] = [Frame::read("$data/growing_noise_train.csv"), Frame::read("$data/growing_noise_test.csv")];
[$xGrowing, $xGrowingTest] = [$growing->without('y', 'y_flat', 'y_mult')->table(), $growingTest->without('y')->table()];
$plain = Bart::bartMachine($xGrowing, $growing->numbers('y'), $oneChain(6), $threads);
$het = Bart::bartMachineExtended($xGrowing, $growing->numbers('y'), $oneChain(6), $growingNoise, $threads);
```

<!-- end only -->
<!-- only erlang -->
```erlang
{Growing, GrowingTest} = {ReadCSV(filename:join(Data, "growing_noise_train.csv")), ReadCSV(filename:join(Data, "growing_noise_test.csv"))},
{XGrowing, XGrowingTest} = {Without([<<"y">>, <<"y_flat">>, <<"y_mult">>], Growing), Without([<<"y">>], GrowingTest)},
{ok, Plain} = bartmachine:bart_machine(XGrowing, Column(<<"y">>, Growing), Options(6, 1, #{})),
{ok, Het} = bartmachine:bart_machine_extended(XGrowing, Column(<<"y">>, Growing), Options(6, 1, #{heteroskedastic => true})).
```

<!-- end only -->
<!-- only ruby -->
```ruby
growing, growing_test = read("growing_noise_train.csv"), read("growing_noise_test.csv")
x_growing, x_growing_test = growing.slice("x1", "x2", "x3"), growing_test.slice("x1", "x2", "x3")
plain = BartMachine.bart_machine(x_growing, growing["y"], seed: 6, **one_chain)
het = BartMachine.bart_machine_extended(x_growing, growing["y"], heteroskedastic: true, seed: 6, **one_chain)
```

<!-- end only -->
<!-- only javascript -->
```js
const growing = readCsv(`${DATA}/growing_noise_train.csv`), growingTest = readCsv(`${DATA}/growing_noise_test.csv`);
const XGrowing = without(growing, "y", "y_flat", "y_mult"), XGrowingTest = without(growingTest, "y");
const plain = await bm.bartMachine(XGrowing, growing.y, { seed: 6, numChains: 1 });
const het = await bm.bartMachineExtended(XGrowing, growing.y, { heteroskedastic: true, seed: 6, numChains: 1 });
```

<!-- end only -->
<!-- only swift -->
```swift
let growing = try Frame.read(data.appendingPathComponent("growing_noise_train.csv"))
let growingTest = try Frame.read(data.appendingPathComponent("growing_noise_test.csv"))
let xGrowing = try growing.without("y", "y_flat", "y_mult").table(), xGrowingTest = try growingTest.without("y").table()
let plain = try Bart.bartMachine(xGrowing, .numeric(growing.numbers("y")), options: chainOf(6), run: run)
let het = try Bart.bartMachineExtended(xGrowing, .numeric(growing.numbers("y")), options: chainOf(6), extendedOptions: growingNoise, run: run)
```

<!-- end only -->
<!-- only python -->
```python
train, test = pd.read_csv(DATA / "growing_noise_train.csv"), pd.read_csv(DATA / "growing_noise_test.csv")
predictors = ["x1", "x2", "x3"]
plain = bm.bart_machine(train[predictors], train["y"], seed=6, num_chains=1)
het = bm.bart_machine(train[predictors], train["y"], heteroskedastic=True, seed=6, num_chains=1)
```

<!-- end only -->
<!-- only matlab -->
```matlab
growing = readCsv(fullfile(DATA, 'growing_noise_train.csv'));
growingTest = readCsv(fullfile(DATA, 'growing_noise_test.csv'));
X_growing = rmfield(growing, {'y', 'y_flat', 'y_mult'});
X_growingTest = rmfield(growingTest, 'y');
plain = bartmachine.bartMachine(X_growing, growing.y, 'Seed', 6, 'NumChains', 1);
het = bartmachine.bartMachineExtended(X_growing, growing.y, 'Heteroskedastic', true, 'Seed', 6, 'NumChains', 1);
```

<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/growing_noise_train.csv", clear
quietly bart_machine y x1 x2 x3, heteroskedastic seed(6) num_chains(1) threads(`threads') name(het) nolog
estimates store het
quietly bart_machine y x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain) nolog
estimates store plain
```
<!-- R: 3065 -->

<!-- end only -->
The residual plot of the model with one $\sigma^2$ shows the problem at once: the residuals fan out as the fitted values grow, which they would not if the noise had one variance.

<!-- only go -->
```go
whiteOnly := bartmachine.DefaultHomoskedasticityOptions()
whiteOnly.Tests = []string{"white"}
SavePNG("heteroskedastic_residuals.png", Must(plain.CheckAssumptionHomoskedasticity(ctx, xGrowing, whiteOnly)).Figure, nil, 800, 600)
```

<!-- end only -->
<!-- only rust -->
```rust
let fan = plain.check_assumption_homoskedasticity(&x_growing, &bartmachine::HomoskedasticityOptions::new().tests(["white"]))?;
std::fs::write("heteroskedastic_residuals.png", fan.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
```

<!-- end only -->
<!-- only java -->
```java
plain.checkAssumptionHomoskedasticity(xGrowing, HomoskedasticityOptions.defaults().withTests("white"), run).figure()
        .savePng(figures.resolve("heteroskedastic_residuals.png"), 600, 450);
```

<!-- end only -->
<!-- only csharp -->
```csharp
plain.CheckAssumptionHomoskedasticity(xGrowing, new HomoskedasticityOptions { Tests = ["white"] }, threads).Figure!
    .SavePng(Path.Combine(figures, "heteroskedastic_residuals.png"), 600, 450);
```

<!-- end only -->
<!-- only php -->
```php
$plain->checkAssumptionHomoskedasticity($xGrowing, tests: ['white'])->figure->savePng("$figures/heteroskedastic_residuals.png", 600, 450);
```

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{figure := FanPlot}} = bartmachine:check_assumption_homoskedasticity(Plain, XGrowing, #{tests => [white]}),
Save("heteroskedastic_residuals.png", {ok, FanPlot}, 800, 600).
```

<!-- end only -->
<!-- only ruby -->
```ruby
fan = plain.check_assumption_homoskedasticity(x_growing, tests: "white")
picture(fan.figure, "heteroskedastic_residuals", width: 800, height: 600)
```

<!-- end only -->
<!-- only javascript -->
```js
const fan = await plain.checkAssumptionHomoskedasticity(XGrowing, { tests: "white" });
await fan.figure.save("images/heteroskedastic_residuals.png", { width: 800, height: 600 });
```

<!-- end only -->
<!-- only swift -->
```swift
try Report.save(try plain.checkAssumptionHomoskedasticity(training: xGrowing, tests: ["white"], run: run).figure!, "heteroskedastic_residuals.png", 600, 450)
```

<!-- end only -->
<!-- only python -->
```python
plain.check_assumption_homoskedasticity(train[predictors], tests="white");
```

<!-- end only -->
<!-- only matlab -->
```matlab
checkAssumptionHomoskedasticity(plain, X_growing, 'Tests', {'white'});
```

<!-- end only -->
<!-- only stata -->
```stata
quietly check_assumption homoskedasticity, tests(white) name(heteroskedastic_residuals) threads(`threads') nolog
```
<!-- R: heteroskedastic_plot -->

<!-- end only -->
<!-- only go rust erlang -->
![Residuals against fitted values of the model with one variance](vignette/heteroskedastic_residuals.png)

<!-- end only -->
<!-- only java csharp php -->
![Residuals against fitted values of the model with one variance](vignette-figures/heteroskedastic_residuals.png)

<!-- end only -->
<!-- only swift -->
![Residuals against fitted values of the model with one variance](heteroskedastic_residuals.png)

<!-- end only -->
<!-- only javascript -->
![Residuals against fitted values of the model with one variance](images/heteroskedastic_residuals.png)

<!-- end only -->
<!-- only ruby -->
![Residuals against fitted values of the model with one variance](images/vignette_heteroskedastic_residuals.png)

<!-- end only -->
The spread of the residuals grows with the fitted values, the sign that {{heteroskedastic}} is needed. On new data, the heteroskedastic model estimates the mean better, since it weights each row by $1/s^2(\mathbf{x})$ (the error is that of the posterior mean against the true mean, which a simulation knows):

<!-- only go -->
```go
x1Test, x2Test := growingTest.Column("x1").Numbers, growingTest.Column("x2").Numbers
errorOfMean := func(yHat []float64) float64 {
	sum := 0.0
	for i, v := range yHat {
		sum += math.Pow(5*x1Test[i]+3*x2Test[i]-v, 2)
	}
	return math.Sqrt(sum / float64(len(yHat)))
}
hetTest := Must(het.Predict(ctx, xGrowingTest, 0.95, false))
fmt.Printf("plain %v, heteroskedastic %v\n", Round(errorOfMean(Must(plain.Predict(ctx, xGrowingTest))), 3), Round(errorOfMean(hetTest.Values("mean")), 3))
```
<!-- output -->
<!-- R: 3106 -->

<!-- end only -->
<!-- only rust -->
```rust
let true_mean: Vec<f64> = growing_test.numbers("x1").iter().zip(growing_test.numbers("x2")).map(|(x1, x2)| 5.0 * x1 + 3.0 * x2).collect();
let error_of_mean = |y_hat: &[f64]| (true_mean.iter().zip(y_hat).map(|(f, v)| (f - v).powi(2)).sum::<f64>() / 2000.0).sqrt();
let het_test = het.predict(&x_growing_test, 0.95, false)?;
let (plain_error, het_error) = (error_of_mean(&plain.predict(&x_growing_test)?), error_of_mean(&het_test["mean"].values));
println!("plain {}, heteroskedastic {}", round(plain_error, 3), round(het_error, 3));
```
<!-- output -->
<!-- R: 3106 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3106 -->
```java
double[] x1Test = growingTest.numbers("x1"), x2Test = growingTest.numbers("x2"), yGrowingTest = growingTest.numbers("y");
double[] trueMean = IntStream.range(0, x1Test.length).mapToDouble(i -> 5 * x1Test[i] + 3 * x2Test[i]).toArray();
Results hetTest = het.predict(xGrowingTest, 0.95, false, run);
System.out.println("plain " + Report.round(Bart.regressionErrors(trueMean, plain.predict(xGrowingTest)).rmse(), 3)
        + ", heteroskedastic " + Report.round(Bart.regressionErrors(trueMean, hetTest.get("mean")).rmse(), 3));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3106 -->
```csharp
double[] x1Test = growingTest.Numbers("x1"), yGrowingTest = growingTest.Numbers("y");
double[] trueMean = x1Test.Zip(growingTest.Numbers("x2"), (x1, x2) => 5 * x1 + 3 * x2).ToArray();
NamedArrays hetTest = het.Predict(xGrowingTest);
Console.WriteLine($"plain {Report.Round(Bart.RegressionErrors(trueMean, plain.Predict(xGrowingTest)).Rmse, 3)}, " +
    $"heteroskedastic {Report.Round(Bart.RegressionErrors(trueMean, hetTest.Vector("mean")).Rmse, 3)}");
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3106 -->
```php
$trueMean = array_map(static fn (float $x1, float $x2): float => 5 * $x1 + 3 * $x2, $growingTest->numbers('x1'), $growingTest->numbers('x2'));
$hetTest = $het->predict($xGrowingTest, numThreads: $threads);
printf("plain %s, heteroskedastic %s\n", Report::round(Bart::regressionErrors($trueMean, $plain->predict($xGrowingTest, $threads))->rmse, 3),
    Report::round(Bart::regressionErrors($trueMean, $hetTest['mean'])->rmse, 3));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
TrueMean = [5 * X1 + 3 * X2 || {X1, X2} <- lists:zip(Column(<<"x1">>, GrowingTest), Column(<<"x2">>, GrowingTest))],
ErrorOfMean = fun(YHat) -> {ok, #{rmse := Rmse}} = bartmachine:regression_errors(TrueMean, YHat), Show(Round(Rmse, 3)) end,
{ok, OfPlain} = bartmachine:predict(Plain, XGrowingTest),
{ok, #{mean := OfHet, prediction_lower := HetLower, prediction_upper := HetUpper}} = bartmachine:predict(Het, XGrowingTest, #{}),
io:format("plain ~s, heteroskedastic ~s~n", [ErrorOfMean(OfPlain), ErrorOfMean(OfHet)]).
```
<!-- output -->
<!-- R: 3106 -->

<!-- end only -->
<!-- only ruby -->
```ruby
f_test = x_growing_test["x1"].zip(x_growing_test["x2"]).map { |x1, x2| (5 * x1) + (3 * x2) }
het_test = het.predict(x_growing_test)
errors_of_mean = { "plain" => plain.predict(x_growing_test), "heteroskedastic" => het_test["mean"] }
                 .transform_values { |y_hat| Math.sqrt(mean(f_test.zip(y_hat).map { |f, v| (f - v)**2 })) }
check(3106, errors: errors_of_mean.values)
p errors_of_mean.transform_values { |v| v.round(3) }
```

<!-- end only -->
<!-- only javascript -->
```js
const trueMean = growingTest.x1.map((x1, i) => 5 * x1 + 3 * growingTest.x2[i]);
const errorOfMean = (yHat) => Math.sqrt(mean(trueMean.map((f, i) => (f - yHat[i]) ** 2)));
const hetTest = await het.predict(XGrowingTest);
const meanErrors = [errorOfMean(await plain.predict(XGrowingTest)), errorOfMean(hetTest.mean)];
check(3106, { errors: meanErrors });
console.log({ plain: round(meanErrors[0], 3), heteroskedastic: round(meanErrors[1], 3) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3106 -->
```swift
let trueMean = zip(growingTest.numbers("x1"), growingTest.numbers("x2")).map { 5 * $0 + 3 * $1 }
let hetTest = try het.predict(xGrowingTest)
let plainError = try Bart.regressionErrors(trueMean, try plain.predict(xGrowingTest)).rmse
let hetError = try Bart.regressionErrors(trueMean, try hetTest.vector("mean")).rmse
print("plain \(Report.round(plainError, 3)), heteroskedastic \(Report.round(hetError, 3))")
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
def rmse_of_mean(y_hat):
    return np.sqrt(np.mean((5 * test["x1"] + 3 * test["x2"] - y_hat) ** 2))

predicted = het.predict(test[predictors])
errors = [rmse_of_mean(plain.predict(test[predictors])), rmse_of_mean(predicted["mean"])]
check(3106, errors=errors)
dict(zip(["plain", "heteroskedastic"], np.round(errors, 3)))
```
<!-- R: 3106 -->

<!-- end only -->
<!-- only matlab -->
```matlab
errorOfMean = @(yHat) sqrt(mean((5 * growingTest.x1 + 3 * growingTest.x2 - yHat(:)) .^ 2));
hetTest = predict(het, X_growingTest);
meanErrors = [errorOfMean(predict(plain, X_growingTest)), errorOfMean(hetTest.mean)];
fprintf('plain %.3f, heteroskedastic %.3f\n', meanErrors);
check(3106, 'errors', meanErrors);
```
<!-- R: 3106 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one $\sigma^2$ hold all of them where the noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard deviations):

<!-- only go -->
```go
noise, yGrowingTest := make([]float64, len(x1Test)), growingTest.Column("y").Numbers
for i, v := range x1Test {
	noise[i] = 0.05 + 2.5*v*v
}
cuts := Quantiles(noise, 0, 1.0/3, 2.0/3, 1)
plainEnds := Must(plain.CalcPredictionIntervals(ctx, xGrowingTest, 0.95, 0))
hetLower, hetUpper := hetTest.Values("prediction_lower"), hetTest.Values("prediction_upper")
var coverages [3][]float64 // of the rows with low, middle and high noise, by the two models
for third := range 3 {
	var rows []int
	for i, s := range noise {
		if (s > cuts[third] || third == 0) && s <= cuts[third+1] {
			rows = append(rows, i)
		}
	}
	coverages[third] = []float64{
		Share(len(rows), func(r int) bool { i := rows[r]; return plainEnds[i].Lower <= yGrowingTest[i] && yGrowingTest[i] <= plainEnds[i].Upper }),
		Share(len(rows), func(r int) bool { i := rows[r]; return hetLower[i] <= yGrowingTest[i] && yGrowingTest[i] <= hetUpper[i] })}
}
PrintRounded(3, []string{"low", "middle", "high"}, []string{"plain", "heteroskedastic"}, coverages[:]...)
```
<!-- output -->
<!-- R: 3121 -->

<!-- end only -->
<!-- only rust -->
```rust
let (noise, y_growing_test): (Vec<f64>, _) = (growing_test.numbers("x1").iter().map(|x1| 0.05 + 2.5 * x1 * x1).collect(), growing_test.numbers("y"));
let cuts = quantiles(&noise, &[1.0 / 3.0, 2.0 / 3.0]);
let plain_ends: Vec<(f64, f64)> = plain.calc_prediction_intervals(&x_growing_test, 0.95, None)?.iter().map(|i| (i.lower, i.upper)).collect();
let (het_lower, het_upper) = (&het_test["prediction_lower"].values, &het_test["prediction_upper"].values);
let het_ends: Vec<(f64, f64)> = het_lower.iter().copied().zip(het_upper.iter().copied()).collect();
let coverage = |third: usize| {
    let rows: Vec<usize> = (0..2000).filter(|&i| cuts.iter().filter(|&&cut| noise[i] > cut).count() == third).collect();
    [&plain_ends, &het_ends].map(|ends| share(rows.iter().map(|&i| ends[i].0 <= y_growing_test[i] && y_growing_test[i] <= ends[i].1)))
};
println!("{}", rounded_table(3, &["plain", "heteroskedastic"], &[("low", &coverage(0)), ("middle", &coverage(1)), ("high", &coverage(2))]));
```
<!-- output -->
<!-- R: 3121 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3121 -->
```java
double[] noise = Arrays.stream(x1Test).map(v -> 0.05 + 2.5 * v * v).toArray();
double[] cuts = Quantiles.of(noise, new double[] {1 / 3.0, 2 / 3.0});
int[][] thirds = IntStream.range(0, 3).mapToObj(t -> IntStream.range(0, noise.length)   // the rows with low, middle and high noise
        .filter(i -> Arrays.stream(cuts).filter(cut -> noise[i] > cut).count() == t).toArray()).toArray(int[][]::new);
Intervals plainEnds = plain.calcPredictionIntervals(xGrowingTest, 0.95);
Intervals hetEnds = new Intervals(hetTest.get("prediction_lower"), hetTest.get("prediction_upper"));
for (Intervals ends : List.of(plainEnds, hetEnds)) {
    double[] coverage = Arrays.stream(thirds).mapToDouble(third ->
            Rounded.share(third, i -> ends.lower()[i] <= yGrowingTest[i] && yGrowingTest[i] <= ends.upper()[i])).toArray();
    System.out.println((ends == plainEnds ? "plain:           low, middle, high " : "heteroskedastic: low, middle, high ") + Rounded.vector(3, coverage));
}
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3121 -->
```csharp
double[] noise = x1Test.Select(v => 0.05 + 2.5 * v * v).ToArray();
double[] cuts = Report.Quantiles(noise, [1 / 3.0, 2 / 3.0]);
int[][] thirds = Enumerable.Range(0, 3)   // the rows with low, middle and high noise
    .Select(t => Enumerable.Range(0, noise.Length).Where(i => cuts.Count(cut => noise[i] > cut) == t).ToArray()).ToArray();
string Coverage(Intervals ends) =>
    Rounded.Vector(3, thirds.Select(third => Rounded.Share(third, i => ends.Lower[i] <= yGrowingTest[i] && yGrowingTest[i] <= ends.Upper[i])));
Console.WriteLine("                 low   middle high");
Console.WriteLine("plain            " + Coverage(plain.CalcPredictionIntervals(xGrowingTest, 0.95)));
Console.WriteLine("heteroskedastic  " + Coverage(new Intervals(hetTest.Vector("prediction_lower"), hetTest.Vector("prediction_upper"))));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3121 -->
```php
$noise = array_map(static fn (float $v): float => 0.05 + 2.5 * $v * $v, $growingTest->numbers('x1'));
$yGrowingTest = $growingTest->numbers('y');
$cuts = Report::quantiles($noise, [1 / 3, 2 / 3]);
$thirds = [[], [], []];   // the rows with low, middle and high noise
foreach ($noise as $i => $s) {
    $thirds[($s > $cuts[0]) + ($s > $cuts[1])][] = $i;
}
$coverage = static fn (array $lower, array $upper): string => Rounded::vector(3, array_map(static fn (array $third): float =>
    Rounded::share($third, static fn (int $i): bool => $lower[$i] <= $yGrowingTest[$i] && $yGrowingTest[$i] <= $upper[$i]), $thirds));
$plainEnds = $plain->calcPredictionIntervals($xGrowingTest, 0.95, numThreads: $threads);
echo "                 low   middle high\nplain            ", $coverage($plainEnds->lower, $plainEnds->upper), "\n";
echo 'heteroskedastic  ', $coverage($hetTest['prediction_lower'], $hetTest['prediction_upper']), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
Noise = [0.05 + 2.5 * X1 * X1 || X1 <- Column(<<"x1">>, GrowingTest)],
{Cut1, Cut2} = {Quantile(Noise, 1 / 3), Quantile(Noise, 2 / 3)},
Third = fun(S) when S =< Cut1 -> low; (S) when S =< Cut2 -> middle; (_) -> high end,
{ok, PlainEnds} = bartmachine:calc_prediction_intervals(Plain, XGrowingTest),
Coverage = fun(Ends0, Which) ->
    Inside = [L =< V andalso V =< U || {{L, U}, V, S} <- lists:zip3(Ends0, Column(<<"y">>, GrowingTest), Noise), Third(S) =:= Which],
    length([ok || true <- Inside]) / length(Inside)
end,
PrintRounded(3, ["low", "middle", "high"], ["plain", "heteroskedastic"],
             [[Coverage(PlainEnds, Which), Coverage(lists:zip(HetLower, HetUpper), Which)] || Which <- [low, middle, high]]).
```
<!-- output -->
<!-- R: 3121 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const noise = growingTest.x1.map((x1) => 0.05 + 2.5 * x1 ** 2);
const cuts = [1 / 3, 2 / 3].map((p) => quantile(noise, p));
const thirds = [0, 1, 2].map((t) => range(0, noise.length).filter((i) => cuts.filter((cut) => noise[i] > cut).length === t)); // low, middle, high
const coverageByThird = (lower, upper) => thirds.map((third) => mean(third.map((i) => Number(lower[i] <= growingTest.y[i] && growingTest.y[i] <= upper[i]))));
const plainEnds = await plain.calcPredictionIntervals(XGrowingTest);
const plainCoverage = coverageByThird(plainEnds.column(0), plainEnds.column(1));
const hetCoverage = coverageByThird(hetTest.prediction_lower, hetTest.prediction_upper);
check(3121, { coverage: [...plainCoverage, ...hetCoverage] });
console.log({ plain: round(plainCoverage, 3), heteroskedastic: round(hetCoverage, 3) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3121 -->
```swift
let noise = growingTest.numbers("x1").map { 0.05 + 2.5 * $0 * $0 }, yGrowingTest = growingTest.numbers("y")
let cuts = Report.quantiles(noise, [1.0 / 3, 2.0 / 3])
let thirds = (0..<3).map { third in noise.indices.filter { i in cuts.filter { noise[i] > $0 }.count == third } }   // low, middle and high noise
func coverage(_ ends: Intervals) -> String {
    rounded(3, thirds.map { third in share(third) { ends.lower[$0] <= yGrowingTest[$0] && yGrowingTest[$0] <= ends.upper[$0] } })
}
print("                low   middle high")
print("plain          ", coverage(try plain.calcPredictionIntervals(xGrowingTest)))
print("heteroskedastic", coverage(Intervals(lower: try hetTest.vector("prediction_lower"), upper: try hetTest.vector("prediction_upper"))))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
noise = 0.05 + 2.5 * test["x1"] ** 2
third = pd.qcut(noise, 3, labels=["low", "middle", "high"])

def coverage(lower, upper):
    return ((test["y"] >= lower) & (test["y"] <= upper)).groupby(third, observed=True).mean()

coverages = pd.DataFrame({"plain": coverage(*plain.calc_prediction_intervals(test[predictors]).T),
                          "heteroskedastic": coverage(predicted["prediction_lower"], predicted["prediction_upper"])}).T
check(3121, coverage=coverages)
coverages.round(3)
```
<!-- R: 3121 -->

<!-- end only -->
<!-- only matlab -->
```matlab
noise = 0.05 + 2.5 * growingTest.x1 .^ 2;
cuts = quantile7(noise, [1/3 2/3]);
third = 1 + (noise > cuts(1)) + (noise > cuts(2));   % 1 low, 2 middle, 3 high noise
plainEnds = calcPredictionIntervals(plain, X_growingTest);
insidePlain = plainEnds(:, 1) <= growingTest.y & growingTest.y <= plainEnds(:, 2);
insideHet = hetTest.prediction_lower(:) <= growingTest.y & growingTest.y <= hetTest.prediction_upper(:);
coverages = [accumarray(third, insidePlain, [3 1], @mean), accumarray(third, insideHet, [3 1], @mean)];
fprintf('                  low middle  high\nplain           %5.3f  %5.3f %5.3f\nheteroskedastic %5.3f  %5.3f %5.3f\n', coverages);
check(3121, 'coverage', coverages);
```
<!-- R: 3121 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
**The tests on these data.** The three tests of {{check_homoskedasticity}} are described, with their error rates, in *Constant variance*. On the data of the example, all three reject constant variance, the BART test with the smallest $p$-value that 50 permutations allow:

<!-- only go -->
```go
allThree := bartmachine.DefaultHomoskedasticityOptions()
allThree.Seed = bartmachine.Seed(6)
PrintTests(Must(plain.CheckAssumptionHomoskedasticity(ctx, xGrowing, allThree)))
```
<!-- output -->
<!-- R: 3144 -->

<!-- end only -->
<!-- only rust -->
```rust
let all_three = bartmachine::HomoskedasticityOptions::new().seed(6);
println!("{}", tests_table(&plain.check_assumption_homoskedasticity(&x_growing, &all_three)?));
```
<!-- output -->
<!-- R: 3144 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3144 -->
```java
Tests.print(plain.checkAssumptionHomoskedasticity(xGrowing, HomoskedasticityOptions.defaults().withSeed(6), run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3144 -->
```csharp
Tests.Print(plain.CheckAssumptionHomoskedasticity(xGrowing, new HomoskedasticityOptions { Seed = 6 }, threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3144 -->
```php
Tests::print($plain->checkAssumptionHomoskedasticity($xGrowing, seed: 6, numThreads: $threads));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
PrintTests(bartmachine:check_assumption_homoskedasticity(Plain, XGrowing, #{seed => 6})).
```
<!-- output -->
<!-- R: 3144 -->

<!-- end only -->
<!-- only ruby -->
```ruby
variance = plain.check_assumption_homoskedasticity(x_growing, seed: 6, num_threads: THREADS)
check(3144, table: table_rows(variance))
puts variance
```

<!-- end only -->
<!-- only javascript -->
```js
const fanTests = await plain.checkAssumptionHomoskedasticity(XGrowing, { seed: 6 });
check(3144, { table: tableRows(fanTests) });
showTests(fanTests);
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3144 -->
```swift
printTests(try plain.checkAssumptionHomoskedasticity(training: xGrowing, seed: 6, run: run))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
variance = plain.check_assumption_homoskedasticity(train[predictors], seed=6, plot=False)
check(3144, table=table_rows(variance))
print(variance)
```
<!-- R: 3144 -->

<!-- end only -->
<!-- only matlab -->
```matlab
fanTests = checkAssumptionHomoskedasticity(plain, X_growing, 'Seed', 6, 'Plot', false);
t = fanTests.Table;
disp(t);
check(3144, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 3144 -->

<!-- end only -->
<!-- only stata -->
```stata
restore
estimates restore plain
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog
```
<!-- R: 3144 -->

<!-- end only -->
and with the same predictors and constant noise none does:

<!-- only go -->
```go
plainFlat := Must(bartmachine.BartMachine(ctx, xGrowing, bartmachine.Values(growing.Column("y_flat").Numbers), options(6, 1)))
PrintTests(Must(plainFlat.CheckAssumptionHomoskedasticity(ctx, xGrowing, allThree)))
```
<!-- output -->
<!-- R: 3158 -->

<!-- end only -->
<!-- only rust -->
```rust
let plain_flat = one_chain(6).bart_machine(&x_growing, &growing.numbers("y_flat"))?;
println!("{}", tests_table(&plain_flat.check_assumption_homoskedasticity(&x_growing, &all_three)?));
```
<!-- output -->
<!-- R: 3158 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3158 -->
```java
BartModel plainFlat = Bart.bartMachine(xGrowing, Response.numeric(growing.numbers("y_flat")), oneChain.apply(6), run);
Tests.print(plainFlat.checkAssumptionHomoskedasticity(xGrowing, HomoskedasticityOptions.defaults().withSeed(6), run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3158 -->
```csharp
BartModel plainFlat = Bart.BartMachine(xGrowing, growing.Numbers("y_flat"), OneChain(6), threads);
Tests.Print(plainFlat.CheckAssumptionHomoskedasticity(xGrowing, new HomoskedasticityOptions { Seed = 6 }, threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3158 -->
```php
$plainFlat = Bart::bartMachine($xGrowing, $growing->numbers('y_flat'), $oneChain(6), $threads);
Tests::print($plainFlat->checkAssumptionHomoskedasticity($xGrowing, seed: 6, numThreads: $threads));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, PlainFlat} = bartmachine:bart_machine(XGrowing, Column(<<"y_flat">>, Growing), Options(6, 1, #{})),
PrintTests(bartmachine:check_assumption_homoskedasticity(PlainFlat, XGrowing, #{seed => 6})).
```
<!-- output -->
<!-- R: 3158 -->

<!-- end only -->
<!-- only ruby -->
```ruby
plain_flat = BartMachine.bart_machine(x_growing, growing["y_flat"], seed: 6, **one_chain)
variance_flat = plain_flat.check_assumption_homoskedasticity(x_growing, seed: 6, num_threads: THREADS)
check(3158, table: table_rows(variance_flat))
puts variance_flat
```

<!-- end only -->
<!-- only javascript -->
```js
const plainFlat = await bm.bartMachine(XGrowing, growing.y_flat, { seed: 6, numChains: 1 });
const flatTests = await plainFlat.checkAssumptionHomoskedasticity(XGrowing, { seed: 6 });
check(3158, { table: tableRows(flatTests) });
showTests(flatTests);
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3158 -->
```swift
let plainFlat = try Bart.bartMachine(xGrowing, .numeric(growing.numbers("y_flat")), options: chainOf(6), run: run)
printTests(try plainFlat.checkAssumptionHomoskedasticity(training: xGrowing, seed: 6, run: run))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
plain_flat = bm.bart_machine(train[predictors], train["y_flat"], seed=6, num_chains=1)
variance_flat = plain_flat.check_assumption_homoskedasticity(train[predictors], seed=6, plot=False)
check(3158, table=table_rows(variance_flat))
print(variance_flat)
```
<!-- R: 3158 -->

<!-- end only -->
<!-- only matlab -->
```matlab
plainFlat = bartmachine.bartMachine(X_growing, growing.y_flat, 'Seed', 6, 'NumChains', 1);
flatTests = checkAssumptionHomoskedasticity(plainFlat, X_growing, 'Seed', 6, 'Plot', false);
t = flatTests.Table;
disp(t);
check(3158, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 3158 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine y_flat x1 x2 x3, seed(6) num_chains(1) threads(`threads') name(plain_flat) nolog
check_assumption homoskedasticity, seed(6) threads(`threads') noplot nolog
```
<!-- R: 3158 -->

<!-- end only -->
<!-- only swift -->
### Transforming the response
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Transforming the response
<!-- end only -->

For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of $\log y$. If the effects and the noise are multiplicative, $y = \exp(f(\mathbf{x}) + \varepsilon)$ with $\varepsilon \sim N(0, \sigma^2)$, the logarithm makes the noise constant and often the mean simpler, which the variance forest cannot do. With {{response_transform}} the model is fitted to $\log y$ and predicts on the scale of $y$:

<!-- only go -->
```go
ofLog := func(o *bartmachine.Options) { o.ResponseTransform = bartmachine.LogTransform }
logFit := Must(bartmachine.BartMachineExtended(ctx, xGrowing, bartmachine.Values(growing.Column("y_mult").Numbers), options(8, 1, ofLog), nil))
ofLogFit := Must(logFit.Predict(ctx, xGrowingTest, 0.95, false))
fmt.Println(ofLogFit.Names())
```

<!-- end only -->
<!-- only rust -->
```rust
let of_log = one_chain(8).response_transform(bartmachine::ResponseTransform::Log);
let log_fit = of_log.bart_machine_extended(&x_growing, &growing.numbers("y_mult"), &bartmachine::ExtendedOptions::new())?;
let of_log_fit = log_fit.predict(&x_growing_test, 0.95, false)?;
println!("{}", of_log_fit.names().collect::<Vec<_>>().join(" "));
```

<!-- end only -->
<!-- only java -->
```java
BartOptions ofLog = oneChain.apply(8).toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
ExtendedModel logFit = Bart.bartMachineExtended(xGrowing, Response.numeric(growing.numbers("y_mult")), ofLog, ExtendedOptions.defaults(), run);
Results ofLogFit = logFit.predict(xGrowingTest, 0.95, false, run);   // mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only csharp -->
```csharp
BartOptions ofLog = OneChain(8) with { ResponseTransform = ResponseTransform.Log };
ExtendedModel logFit = Bart.BartMachineExtended(xGrowing, growing.Numbers("y_mult"), ofLog, new ExtendedOptions(), threads);
NamedArrays ofLogFit = logFit.Predict(xGrowingTest);   // mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only php -->
```php
$ofLog = $oneChain(8)->with(responseTransform: ResponseTransform::Log);
$logFit = Bart::bartMachineExtended($xGrowing, $growing->numbers('y_mult'), $ofLog, new ExtendedOptions(), $threads);
$ofLogFit = $logFit->predict($xGrowingTest, numThreads: $threads);   // mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, LogFit} = bartmachine:bart_machine_extended(XGrowing, Column(<<"y_mult">>, Growing), Options(8, 1, #{response_transform => log})),
{ok, #{mean := _, prediction_lower := _, prediction_upper := _}} = bartmachine:predict(LogFit, XGrowingTest, #{}),
ok.
```

<!-- end only -->
<!-- only ruby -->
```ruby
log_fit = BartMachine.bart_machine_extended(x_growing, growing["y_mult"], response_transform: "log", seed: 8, **one_chain)
predicted = log_fit.predict(x_growing_test) # "mean", and the ends "prediction_lower" and "prediction_upper"
```

<!-- end only -->
<!-- only javascript -->
```js
const logFit = await bm.bartMachineExtended(XGrowing, growing.y_mult, { responseTransform: "log", seed: 8, numChains: 1 });
const ofLogFit = await logFit.predict(XGrowingTest); // mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only swift -->
```swift
var ofLog = chainOf(8)
ofLog.responseTransform = .log
let logFit = try Bart.bartMachineExtended(xGrowing, .numeric(growing.numbers("y_mult")), options: ofLog, run: run)
let ofLogFit = try logFit.predict(xGrowingTest)   // mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only python -->
```python
log_fit = bm.bart_machine(train[predictors], train["y_mult"], response_transform="log", seed=8, num_chains=1)
predicted = log_fit.predict(test[predictors])   # mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only matlab -->
```matlab
logFit = bartmachine.bartMachineExtended(X_growing, growing.y_mult, 'ResponseTransform', 'log', 'Seed', 8, 'NumChains', 1);
ofLogFit = predict(logFit, X_growingTest);   % mean, and the ends prediction_lower and prediction_upper
```

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine y_mult x1 x2 x3, response_transform(log) seed(8) num_chains(1) threads(`threads') name(of_log) nolog
import delimited using "`data'/growing_noise_test.csv", clear
predict yhat
predict pi_lower pi_upper, prediction
```
<!-- R: log_response -->

<!-- end only -->
{{predict}} gives the conditional mean of $y$, which is $\exp(f(\mathbf{x}) + \sigma^2 / 2)$, averaged over the posterior draws; the exponential of a prediction of $\log y$ would only estimate the conditional median. {{cross_validate_all}} takes the same option, and its errors are on the scale of $y$ too.

<!-- only go rust java csharp php erlang ruby javascript swift python -->
The table compares the three models on two simulations in which the spread of $y$ grows with its mean. Where the effects are multiplicative, the model of $\log y$ had the smallest error in all 20 data sets. Where the mean is additive on the scale of $y$, it had a larger error than the heteroskedastic model in all 20.

| Data | Model | RMSE of the mean | Coverage of y | Width |
|---|---|---|---|---|
| multiplicative, `y = exp(0.7 * u(x) + e)` | one variance | 0.561 (0.020) | 89.2% | 2.81 |
| | heteroskedastic | 0.538 (0.010) | 89.4% | 2.59 |
| | model of log(y) | 0.308 (0.009) | 89.3% | 2.45 |
| additive, `y = g(x) + e` | one variance | 1.248 (0.023) | 89.6% | 12.89 |
| | heteroskedastic | 1.156 (0.016) | 89.3% | 12.54 |
| | model of log(y) | 1.582 (0.025) | 90.2% | 13.84 |

The RMSE is that of the estimated mean of $y$ against the true one (standard error in parentheses); the coverage and the mean width are those of the 90% prediction intervals, on the scale of $y$. The noise `e` has the standard deviation 0.5 in the first simulation and $0.25g(\mathbf{x})$ in the second; $g$ is the Friedman function of 10 uniform predictors and $u = (g - 14.4) / 4.9$. These are means over 20 data sets with 1,000 rows and 1,000 test rows, default settings and one chain, run in R on the same engine.

<!-- end only -->
<!-- only matlab stata -->
Two simulations compare the three models. Where the effects are multiplicative ($y = \exp(0.7u(\mathbf{x}) + \varepsilon)$), the model of $\log y$ had the smallest error in all 20 data sets: an RMSE of the mean of 0.308, against 0.538 of the heteroskedastic model and 0.561 of that with one $\sigma^2$. Where the mean is additive on the scale of $y$, it had a larger error than the heteroskedastic model in all 20: 1.582, against 1.156, and 1.248 with one $\sigma^2$. The 90% prediction intervals of all three covered 89 to 90% of new responses. These are means over 20 data sets with 1,000 rows and 1,000 test rows, default settings and one chain, run in R on the same engine.

<!-- end only -->
The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one $\sigma^2$ in all 40 data sets. Therefore try {{heteroskedastic}} first, since it keeps the scale of $y$; for a positive, right-skewed response fit the model of $\log y$ too, and keep the one that predicts better out of sample, with both errors on the scale of $y$. For a response with zeros, *Responses with many zeros* has a model of its own. With a model of $\log y$, variable importance, interactions and covariate tests are about $\log y$.

<!-- only swift -->
### Quantiles, errors of any shape and counts
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Quantiles, errors of any shape and counts
<!-- end only -->

The models so far describe the mean of a continuous response with normal noise. Three options, in {{lang}} since version 2.4.0, replace this part of the model and keep the trees.

<!-- only swift -->
#### Quantiles
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Quantiles
<!-- end only -->

With {{quantile}} the trees model the $p$ quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric Laplace distribution whose $p$ quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals (Kozumi and Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with `x1`: $y = 4x_1 + (0.5 + x_1)E$ with $E$ exponential (500 rows drawn by R with `set.seed(11)`). The 0.05 and the 0.95 quantile at three new rows, each beside the true one:

<!-- only go -->
```go
skewed, fresh := ReadCSV(filepath.Join(data, "skewed_train.csv")), ReadCSV(filepath.Join(data, "skewed_test.csv"))
xSkew, xFresh := skewed.Without("y_skew", "y_exp").Table(), fresh.Without("y_skew", "y_exp").Table()
quantileFit := func(p float64) *bartmachine.ExtendedModel {
	ofP := func(o *bartmachine.Options) { o.Quantile = p }
	return Must(bartmachine.BartMachineExtended(ctx, xSkew, bartmachine.Values(skewed.Column("y_skew").Numbers), options(11, 1, ofP), nil))
}
q05, q95 := quantileFit(0.05), quantileFit(0.95)
meanOf := func(model *bartmachine.ExtendedModel, rows *bartmachine.Table) []float64 { return Must(model.Predict(ctx, rows, 0.95, false)).Values("mean") }
truth := func(p float64) []float64 {
	var out []float64
	for _, x1 := range []float64{0.1, 0.5, 0.9} {
		out = append(out, 4*x1-(0.5+x1)*math.Log(1-p))
	}
	return out
}
PrintRounded(2, []string{"q05", "true_q05", "q95", "true_q95"}, nil, meanOf(q05, threePoints), truth(0.05), meanOf(q95, threePoints), truth(0.95))
```
<!-- output -->
<!-- R: 3236 -->

<!-- end only -->
<!-- only rust -->
```rust
let (skewed, fresh) = (read_csv(&data.join("skewed_train.csv")), read_csv(&data.join("skewed_test.csv")));
let (x_skew, x_fresh) = (skewed.without(&["y_skew", "y_exp"]).table()?, fresh.without(&["y_skew", "y_exp"]).table()?);
let nothing_added = bartmachine::ExtendedOptions::new();
let quantile_fit = |p: f64| one_chain(11).quantile(p).bart_machine_extended(&x_skew, &skewed.numbers("y_skew"), &nothing_added);
let (q05, q95) = (quantile_fit(0.05)?, quantile_fit(0.95)?);
let truth = |p: f64| [0.1, 0.5, 0.9].map(|x1: f64| 4.0 * x1 - (0.5 + x1) * (1.0 - p).ln());
let (at_q05, at_q95) = (q05.predict(&three_rows, 0.95, false)?, q95.predict(&three_rows, 0.95, false)?);
let quantile_columns = [("q05", at_q05["mean"].values.as_slice()), ("true_q05", &truth(0.05)), ("q95", &at_q95["mean"].values), ("true_q95", &truth(0.95))];
println!("{}", rounded_table(2, &[], &quantile_columns));
```
<!-- output -->
<!-- R: 3236 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3236 -->
```java
Frame skewed = Frame.read(data.resolve("skewed_train.csv")), fresh = Frame.read(data.resolve("skewed_test.csv"));
DataTable xSkew = skewed.without("y_skew", "y_exp").table(), xFresh = fresh.without("y_skew", "y_exp").table();
DoubleFunction<ExtendedModel> quantileFit = p -> Bart.bartMachineExtended(xSkew, Response.numeric(skewed.numbers("y_skew")),
        oneChain.apply(11).toBuilder().quantile(p).build(), ExtendedOptions.defaults(), run);
ExtendedModel q05 = quantileFit.apply(0.05), q95 = quantileFit.apply(0.95);
DoubleFunction<double[]> truth = p -> DoubleStream.of(0.1, 0.5, 0.9).map(v -> 4 * v - (0.5 + v) * Math.log(1 - p)).toArray();
Rounded.print(2, List.of("q05", "true_q05", "q95", "true_q95"), List.of(), q05.predict(threeRows, 0.95, false, run).get("mean"), truth.apply(0.05),
        q95.predict(threeRows, 0.95, false, run).get("mean"), truth.apply(0.95));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3236 -->
```csharp
Frame skewed = Frame.Read(Path.Combine(data, "skewed_train.csv")), fresh = Frame.Read(Path.Combine(data, "skewed_test.csv"));
BartData xSkew = skewed.Without("y_skew", "y_exp").Table(), xFresh = fresh.Without("y_skew", "y_exp").Table();
ExtendedModel QuantileFit(double p) => Bart.BartMachineExtended(xSkew, skewed.Numbers("y_skew"), OneChain(11) with { Quantile = p }, new ExtendedOptions(), threads);
ExtendedModel q05 = QuantileFit(0.05), q95 = QuantileFit(0.95);
double[] Truth(double p) => new[] { 0.1, 0.5, 0.9 }.Select(v => 4 * v - (0.5 + v) * Math.Log(1 - p)).ToArray();
Rounded.Print(2, ["q05", "true_q05", "q95", "true_q95"], q05.Predict(threeRows).Vector("mean"), Truth(0.05), q95.Predict(threeRows).Vector("mean"), Truth(0.95));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3236 -->
```php
[$skewed, $fresh] = [Frame::read("$data/skewed_train.csv"), Frame::read("$data/skewed_test.csv")];
[$xSkew, $xFresh] = [$skewed->without('y_skew', 'y_exp')->table(), $fresh->without('y_skew', 'y_exp')->table()];
$quantileFit = static fn (float $p): ExtendedModel => Bart::bartMachineExtended($xSkew, $skewed->numbers('y_skew'), $oneChain(11)->with(quantile: $p),
    new ExtendedOptions(), $threads);
[$q05, $q95] = [$quantileFit(0.05), $quantileFit(0.95)];
$truth = static fn (float $p): array => array_map(static fn (float $v): float => 4 * $v - (0.5 + $v) * log(1 - $p), [0.1, 0.5, 0.9]);
Rounded::print(2, ['q05' => $q05->predict($threeRows)['mean'], 'true_q05' => $truth(0.05), 'q95' => $q95->predict($threeRows)['mean'], 'true_q95' => $truth(0.95)]);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{Skewed, Fresh} = {ReadCSV(filename:join(Data, "skewed_train.csv")), ReadCSV(filename:join(Data, "skewed_test.csv"))},
{XSkew, XFresh} = {Without([<<"y_skew">>, <<"y_exp">>], Skewed), Without([<<"y_skew">>, <<"y_exp">>], Fresh)},
QuantileFit = fun(P) ->
    {ok, Model} = bartmachine:bart_machine_extended(XSkew, Column(<<"y_skew">>, Skewed), Options(11, 1, #{quantile => P})),
    fun(NewRows) -> {ok, #{mean := Predicted}} = bartmachine:predict(Model, NewRows, #{}), Predicted end
end,
{Q05, Q95} = {QuantileFit(0.05), QuantileFit(0.95)},
Truth = fun(P) -> [4 * X1 - (0.5 + X1) * math:log(1 - P) || X1 <- [0.1, 0.5, 0.9]] end,
PrintRounded(2, ["q05", "true_q05", "q95", "true_q95"], [], [Q05(ThreeRows), Truth(0.05), Q95(ThreeRows), Truth(0.95)]).
```
<!-- output -->
<!-- R: 3236 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const skewed = readCsv(`${DATA}/skewed_train.csv`), fresh = readCsv(`${DATA}/skewed_test.csv`);
const XSkew = without(skewed, "y_skew", "y_exp"), XFresh = without(fresh, "y_skew", "y_exp");
const quantileFit = (p) => bm.bartMachineExtended(XSkew, skewed.y_skew, { quantile: p, seed: 11, numChains: 1 });
const q05 = await quantileFit(0.05), q95 = await quantileFit(0.95);
const threeRows = { x1: [0.1, 0.5, 0.9], x2: [0.5, 0.5, 0.5] };
const truth = (p) => threeRows.x1.map((x1) => 4 * x1 + (0.5 + x1) * -Math.log(1 - p));
const quantileColumns = { q05: (await q05.predict(threeRows)).mean, true_q05: truth(0.05), q95: (await q95.predict(threeRows)).mean, true_q95: truth(0.95) };
const recordsOf = (columns, digits) => [0, 1, 2].map((i) => Object.fromEntries(Object.entries(columns).map(([name, v]) => [name, digits === undefined ? v[i] : round(v[i], digits)])));
check(3236, { table: recordsOf(quantileColumns).flatMap(Object.values) });
showColumns(recordsOf(quantileColumns, 2), Object.keys(quantileColumns));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3236 -->
```swift
let skewed = try Frame.read(data.appendingPathComponent("skewed_train.csv")), fresh = try Frame.read(data.appendingPathComponent("skewed_test.csv"))
let xSkew = try skewed.without("y_skew", "y_exp").table(), xFresh = try fresh.without("y_skew", "y_exp").table()
func quantileFit(_ p: Double) throws -> ExtendedModel {
    var ofP = chainOf(11)
    ofP.quantile = p
    return try Bart.bartMachineExtended(xSkew, .numeric(skewed.numbers("y_skew")), options: ofP, run: run)
}
let q05 = try quantileFit(0.05), q95 = try quantileFit(0.95)
func truth(_ p: Double) -> [Double] { [0.1, 0.5, 0.9].map { 4 * $0 - (0.5 + $0) * log(1 - p) } }
printRounded(2, ["q05", "true_q05", "q95", "true_q95"], [try q05.predict(threeRows).vector("mean"), truth(0.05), try q95.predict(threeRows).vector("mean"), truth(0.95)])
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
skewed, fresh = pd.read_csv(DATA / "skewed_train.csv"), pd.read_csv(DATA / "skewed_test.csv")
X_skew, X_fresh = skewed[["x1", "x2"]], fresh[["x1", "x2"]]
q05, q95 = (bm.bart_machine(X_skew, skewed["y_skew"], quantile=p, seed=11, num_chains=1) for p in (0.05, 0.95))
three_rows = pd.DataFrame({"x1": [0.1, 0.5, 0.9], "x2": 0.5})

def truth(p):
    return 4 * three_rows["x1"] + (0.5 + three_rows["x1"]) * -np.log(1 - p)

table = pd.DataFrame({"q05": q05.predict(three_rows)["mean"], "true_q05": truth(0.05), "q95": q95.predict(three_rows)["mean"], "true_q95": truth(0.95)})
check(3236, table=table)
table.round(2)
```
<!-- R: 3236 -->

<!-- end only -->
<!-- only matlab -->
```matlab
skewed = readCsv(fullfile(DATA, 'skewed_train.csv'));
fresh = readCsv(fullfile(DATA, 'skewed_test.csv'));
X_skew = rmfield(skewed, {'y_skew', 'y_exp'});
X_fresh = rmfield(fresh, {'y_skew', 'y_exp'});
meanOf = @(model, rows) getfield(predict(model, rows), 'mean');
q05 = bartmachine.bartMachineExtended(X_skew, skewed.y_skew, 'Quantile', 0.05, 'Seed', 11, 'NumChains', 1);
q95 = bartmachine.bartMachineExtended(X_skew, skewed.y_skew, 'Quantile', 0.95, 'Seed', 11, 'NumChains', 1);
truth = @(p) 4 * threeRows.x1 - (0.5 + threeRows.x1) * log(1 - p);
quantiles = [meanOf(q05, threeRows), truth(0.05), meanOf(q95, threeRows), truth(0.95)]';
fprintf('   q05 true_q05    q95 true_q95\n');
fprintf('%6.2f %8.2f %6.2f %8.2f\n', quantiles);
check(3236, 'table', quantiles);
```
<!-- R: 3236 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower and above the upper one:

<!-- only go -->
```go
ySkewFresh, lowEnd, highEnd := fresh.Column("y_skew").Numbers, meanOf(q05, xFresh), meanOf(q95, xFresh)
fmt.Println("below", Round(Share(5000, func(i int) bool { return ySkewFresh[i] < lowEnd[i] }), 3),
	"above", Round(Share(5000, func(i int) bool { return ySkewFresh[i] > highEnd[i] }), 3))
```
<!-- output -->
<!-- R: 3260 -->

<!-- end only -->
<!-- only rust -->
```rust
let (low_end, high_end) = (q05.predict(&x_fresh, 0.95, false)?, q95.predict(&x_fresh, 0.95, false)?);
let y_skew_fresh = fresh.numbers("y_skew");
let below = share((0..5000).map(|i| y_skew_fresh[i] < low_end["mean"].values[i]));
let above = share((0..5000).map(|i| y_skew_fresh[i] > high_end["mean"].values[i]));
println!("below {} above {}", round(below, 3), round(above, 3));
```
<!-- output -->
<!-- R: 3260 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3260 -->
```java
double[] ySkewFresh = fresh.numbers("y_skew");
double[] lowEnd = q05.predict(xFresh, 0.95, false, run).get("mean"), highEnd = q95.predict(xFresh, 0.95, false, run).get("mean");
int[] freshRows = IntStream.range(0, ySkewFresh.length).toArray();
System.out.println("below " + Report.round(Rounded.share(freshRows, i -> ySkewFresh[i] < lowEnd[i]), 3)
        + ", above " + Report.round(Rounded.share(freshRows, i -> ySkewFresh[i] > highEnd[i]), 3));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3260 -->
```csharp
double[] ySkewFresh = fresh.Numbers("y_skew"), lowEnd = q05.Predict(xFresh).Vector("mean"), highEnd = q95.Predict(xFresh).Vector("mean");
int[] freshRows = Enumerable.Range(0, fresh.Rows).ToArray();
Console.WriteLine($"below {Report.Round(Rounded.Share(freshRows, i => ySkewFresh[i] < lowEnd[i]), 3)}, " +
    $"above {Report.Round(Rounded.Share(freshRows, i => ySkewFresh[i] > highEnd[i]), 3)}");
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3260 -->
```php
$ySkewFresh = $fresh->numbers('y_skew');
[$lowEnd, $highEnd] = [$q05->predict($xFresh, numThreads: $threads)['mean'], $q95->predict($xFresh, numThreads: $threads)['mean']];
$freshRows = range(0, 4999);
printf("below %s, above %s\n", Report::round(Rounded::share($freshRows, static fn (int $i): bool => $ySkewFresh[$i] < $lowEnd[$i]), 3),
    Report::round(Rounded::share($freshRows, static fn (int $i): bool => $ySkewFresh[$i] > $highEnd[$i]), 3));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
YSkewFresh = Column(<<"y_skew">>, Fresh),
io:format("below ~s above ~s~n", [Show(Round(Share(fun(V, Q) -> V < Q end, YSkewFresh, Q05(XFresh)), 3)),
                                  Show(Round(Share(fun(V, Q) -> V > Q end, YSkewFresh, Q95(XFresh)), 3))]).
```
<!-- output -->
<!-- R: 3260 -->

<!-- end only -->
<!-- only ruby -->
```ruby
below = fresh["y_skew"].zip(q05.predict(x_fresh)["mean"]).count { |v, q| v < q } / 5000.0
above = fresh["y_skew"].zip(q95.predict(x_fresh)["mean"]).count { |v, q| v > q } / 5000.0
check(3260, beyond: [below, above])
p [below.round(3), above.round(3)]
```

<!-- end only -->
<!-- only javascript -->
```js
const lowEnd = (await q05.predict(XFresh)).mean, highEnd = (await q95.predict(XFresh)).mean;
const beyond = [mean(fresh.y_skew.map((v, i) => Number(v < lowEnd[i]))), mean(fresh.y_skew.map((v, i) => Number(v > highEnd[i])))];
check(3260, { beyond });
console.log({ below: round(beyond[0], 3), above: round(beyond[1], 3) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3260 -->
```swift
let ySkewFresh = fresh.numbers("y_skew"), freshRows = Array(0..<fresh.rowCount)
let lowEnd = try q05.predict(xFresh).vector("mean"), highEnd = try q95.predict(xFresh).vector("mean")
print("below", Report.round(share(freshRows) { ySkewFresh[$0] < lowEnd[$0] }, 3), "above", Report.round(share(freshRows) { ySkewFresh[$0] > highEnd[$0] }, 3))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
beyond = [np.mean(fresh["y_skew"] < q05.predict(X_fresh)["mean"]), np.mean(fresh["y_skew"] > q95.predict(X_fresh)["mean"])]
check(3260, beyond=beyond)
np.round(beyond, 3)
```
<!-- R: 3260 -->

<!-- end only -->
<!-- only matlab -->
```matlab
beyond = [mean(fresh.y_skew < meanOf(q05, X_fresh)), mean(fresh.y_skew > meanOf(q95, X_fresh))];
fprintf('below %.3f, above %.3f\n', beyond);
check(3260, 'beyond', beyond);
```
<!-- R: 3260 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
About 7.5% of the responses are beyond each end instead of 5%, so the interval contains 85% of them, not 90%. With 500 rows, two quantiles this far out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond it, here the upper one, is uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a device and not a model of the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the repository) the 95% intervals of the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so their predictions can cross. {{cross_validate_all}} reports the check loss, by which settings can be compared; the default of $k$ is 5 for these models.

<!-- only swift -->
#### Errors of any shape
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Errors of any shape
<!-- end only -->

If the shape of the noise is unknown but the same for all rows, {{nonparametric_errors}} estimates it along with the trees, as a Dirichlet-process mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. {{error_density}} gives the estimated density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its estimate and a 95% credible interval:

<!-- only go -->
```go
yExp, anyErrors := bartmachine.Values(skewed.Column("y_exp").Numbers), func(o *bartmachine.Options) { o.NonparametricErrors = true }
anyShape := Must(bartmachine.BartMachineExtended(ctx, xSkew, yExp, options(12, 1, anyErrors), nil))
errorsAt := []float64{-1.5, -0.75, 0, 1, 3}
density := Must(anyShape.GetErrorDensity(ctx, errorsAt, 0.95))
trueDensity := make([]float64, 5)
for i, e := range errorsAt {
	if e >= -1 {
		trueDensity[i] = math.Exp(-(e + 1))
	}
}
ends := density.Get("intervals").Matrix()
PrintRounded(3, []string{"error", "truth", "estimate", "ci_lower", "ci_upper"}, nil, errorsAt, trueDensity, density.Values("density"), ends.Col(0), ends.Col(1))
```
<!-- output -->
<!-- R: 3286 -->

<!-- end only -->
<!-- only rust -->
```rust
let any_shape = one_chain(12).nonparametric_errors(true).bart_machine_extended(&x_skew, &skewed.numbers("y_exp"), &nothing_added)?;
let errors_at = [-1.5, -0.75, 0.0, 1.0, 3.0];
let density = any_shape.get_error_density(Some(&errors_at), 0.95)?;
let true_density = errors_at.map(|e: f64| if e >= -1.0 { (-(e + 1.0)).exp() } else { 0.0 });
let band = density["intervals"].to_matrix();
println!("{}", rounded_table(3, &[], &[("error", &errors_at), ("truth", &true_density), ("estimate", &density["density"].values), ("ci_lower", band.column(0)),
    ("ci_upper", band.column(1))]));
```
<!-- output -->
<!-- R: 3286 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3286 -->
```java
Response yExp = Response.numeric(skewed.numbers("y_exp"));
ExtendedModel anyShape = Bart.bartMachineExtended(xSkew, yExp, oneChain.apply(12).toBuilder().nonparametricErrors(true).build(), ExtendedOptions.defaults(), run);
double[] errorsAt = {-1.5, -0.75, 0, 1, 3};
Results density = anyShape.getErrorDensity(errorsAt, 0.95, run);
double[] trueDensity = Arrays.stream(errorsAt).map(e -> e >= -1 ? Math.exp(-(e + 1)) : 0).toArray();
Rounded.print(3, List.of("error", "truth", "estimate", "ci_lower", "ci_upper"), List.of(), errorsAt, trueDensity, density.get("density"),
        density.matrix("intervals").column(0), density.matrix("intervals").column(1));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3286 -->
```csharp
double[] yExp = skewed.Numbers("y_exp");
ExtendedModel anyShape = Bart.BartMachineExtended(xSkew, yExp, OneChain(12) with { NonparametricErrors = true }, new ExtendedOptions(), threads);
double[] errorsAt = [-1.5, -0.75, 0, 1, 3];
NamedArrays density = anyShape.GetErrorDensity(errorsAt);
double[] trueDensity = errorsAt.Select(e => e >= -1 ? Math.Exp(-(e + 1)) : 0).ToArray();
Rounded.Print(3, ["error", "truth", "estimate", "ci_lower", "ci_upper"], errorsAt, trueDensity, density.Vector("density"),
    Report.Column(density.Matrix("intervals"), 0), Report.Column(density.Matrix("intervals"), 1));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3286 -->
```php
$anyShape = Bart::bartMachineExtended($xSkew, $skewed->numbers('y_exp'), $oneChain(12)->with(nonparametricErrors: true), new ExtendedOptions(), $threads);
$errorsAt = [-1.5, -0.75, 0.0, 1.0, 3.0];
$density = $anyShape->getErrorDensity($errorsAt);
$trueDensity = array_map(static fn (float $e): float => $e >= -1 ? exp(-($e + 1)) : 0.0, $errorsAt);
$band = $density->matrix('intervals');
Rounded::print(3, ['error' => $errorsAt, 'truth' => $trueDensity, 'estimate' => $density['density'], 'ci_lower' => $band->column(0), 'ci_upper' => $band->column(1)]);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
YExp = Column(<<"y_exp">>, Skewed),
{ok, AnyShape} = bartmachine:bart_machine_extended(XSkew, YExp, Options(12, 1, #{nonparametric_errors => true})),
ErrorsAt = [-1.5, -0.75, 0.0, 1.0, 3.0],
{ok, #{density := Density, intervals := Band}} = bartmachine:get_error_density(AnyShape, #{grid => ErrorsAt}),
TrueDensity = [case E >= -1 of true -> math:exp(-(E + 1)); false -> 0.0 end || E <- ErrorsAt],
PrintRounded(3, ["error", "truth", "estimate", "ci_lower", "ci_upper"], [], [ErrorsAt, TrueDensity, Density | Transposed(Band)]).
```
<!-- output -->
<!-- R: 3286 -->

<!-- end only -->
<!-- only ruby -->
```ruby
any_shape = BartMachine.bart_machine_extended(x_skew, skewed["y_exp"], nonparametric_errors: true, seed: 12, **one_chain)
errors_at = [-1.5, -0.75, 0.0, 1.0, 3.0]
density = any_shape.get_error_density(grid: errors_at)
shape = { "error" => errors_at, "truth" => errors_at.map { |e| e >= -1 ? Math.exp(-(e + 1)) : 0.0 }, "estimate" => density["density"],
          "ci_lower" => density["intervals"].map(&:first), "ci_upper" => density["intervals"].map(&:last) }
check(3286, table: shape.values.transpose)
show_columns(shape.transform_values { |column| column.map { |v| v.round(3) } })
```

<!-- end only -->
<!-- only javascript -->
```js
const anyShape = await bm.bartMachineExtended(XSkew, skewed.y_exp, { nonparametricErrors: true, seed: 12, numChains: 1 });
const errorsAt = [-1.5, -0.75, 0, 1, 3];
const errorDensity = await anyShape.getErrorDensity({ grid: errorsAt });
const densityRecords = errorsAt.map((e, i) => ({ error: e, truth: e >= -1 ? Math.exp(-(e + 1)) : 0, estimate: errorDensity.density[i],
  ci_lower: errorDensity.intervals.get(i, 0), ci_upper: errorDensity.intervals.get(i, 1) }));
check(3286, { table: densityRecords.flatMap(Object.values) });
showColumns(densityRecords.map((r) => Object.fromEntries(Object.entries(r).map(([name, v]) => [name, round(v, 3)]))), Object.keys(densityRecords[0]));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3286 -->
```swift
let yExp = Response.numeric(skewed.numbers("y_exp"))
var anyErrors = chainOf(12)
anyErrors.nonparametricErrors = true
let anyShape = try Bart.bartMachineExtended(xSkew, yExp, options: anyErrors, run: run)
let errorsAt = [-1.5, -0.75, 0, 1, 3]
let density = try anyShape.getErrorDensity(grid: errorsAt)
let trueDensity = errorsAt.map { $0 >= -1 ? exp(-($0 + 1)) : 0 }
let band = try density.matrix("intervals")
printRounded(3, ["error", "truth", "estimate", "ci_lower", "ci_upper"], [errorsAt, trueDensity, try density.vector("density"), band.column(0), band.column(1)])
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
any_shape = bm.bart_machine(X_skew, skewed["y_exp"], nonparametric_errors=True, seed=12, num_chains=1)
errors_at = np.array([-1.5, -0.75, 0, 1, 3])
density = any_shape.get_error_density(errors_at)
table = pd.DataFrame({"error": errors_at, "truth": np.where(errors_at >= -1, np.exp(-(errors_at + 1)), 0), "estimate": density["density"],
                      "ci_lower": density["intervals"][:, 0], "ci_upper": density["intervals"][:, 1]})
check(3286, table=table)
table.round(3)
```
<!-- R: 3286 -->

<!-- end only -->
<!-- only matlab -->
```matlab
anyShape = bartmachine.bartMachineExtended(X_skew, skewed.y_exp, 'NonparametricErrors', true, 'Seed', 12, 'NumChains', 1);
errorsAt = [-1.5; -0.75; 0; 1; 3];
density = getErrorDensity(anyShape, 'Grid', errorsAt);
shape = [errorsAt, (errorsAt >= -1) .* exp(-(errorsAt + 1)), density.density(:), density.intervals]';
fprintf(' error truth estimate ci_lower ci_upper\n');
fprintf('%6.2f %5.3f %8.3f %8.3f %8.3f\n', shape);
check(3286, 'table', shape);
```
<!-- R: 3286 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the intervals:

<!-- only go -->
```go
normalErrors := Must(bartmachine.BartMachine(ctx, xSkew, yExp, options(12, 1)))
shapeEnds, normalEnds := Must(anyShape.Predict(ctx, xFresh, 0.95, false)), Must(normalErrors.CalcPredictionIntervals(ctx, xFresh, 0.95, 0))
yExpFresh, shapeLower, shapeUpper := fresh.Column("y_exp").Numbers, shapeEnds.Values("prediction_lower"), shapeEnds.Values("prediction_upper")
below := []float64{Share(5000, func(i int) bool { return yExpFresh[i] < shapeLower[i] }), Share(5000, func(i int) bool { return yExpFresh[i] < normalEnds[i].Lower })}
above := []float64{Share(5000, func(i int) bool { return yExpFresh[i] > shapeUpper[i] }), Share(5000, func(i int) bool { return yExpFresh[i] > normalEnds[i].Upper })}
PrintRounded(3, []string{"below", "above"}, []string{"any shape", "normal"}, below, above)
```
<!-- output -->
<!-- R: 3304 -->

<!-- end only -->
<!-- only rust -->
```rust
let normal_errors = one_chain(12).bart_machine(&x_skew, &skewed.numbers("y_exp"))?;
let (shape_ends, normal_ends) = (any_shape.predict(&x_fresh, 0.95, false)?, normal_errors.calc_prediction_intervals(&x_fresh, 0.95, None)?);
let (shape_lower, shape_upper) = (&shape_ends["prediction_lower"].values, &shape_ends["prediction_upper"].values);
let y_exp_fresh = fresh.numbers("y_exp");
let below = [share((0..5000).map(|i| y_exp_fresh[i] < shape_lower[i])), share((0..5000).map(|i| y_exp_fresh[i] < normal_ends[i].lower))];
let above = [share((0..5000).map(|i| y_exp_fresh[i] > shape_upper[i])), share((0..5000).map(|i| y_exp_fresh[i] > normal_ends[i].upper))];
println!("{}", rounded_table(3, &["any shape", "normal"], &[("below", &below), ("above", &above)]));
```
<!-- output -->
<!-- R: 3304 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3304 -->
```java
BartModel normalErrors = Bart.bartMachine(xSkew, yExp, oneChain.apply(12), run);
Results ofShape = anyShape.predict(xFresh, 0.95, false, run);
Intervals shapeEnds = new Intervals(ofShape.get("prediction_lower"), ofShape.get("prediction_upper")), normalEnds = normalErrors.calcPredictionIntervals(xFresh, 0.95);
double[] yExpFresh = fresh.numbers("y_exp");
for (Intervals ends : List.of(shapeEnds, normalEnds)) {
    System.out.println((ends == shapeEnds ? "any shape: " : "normal:    ") + "below " + Report.round(Rounded.share(freshRows, i -> yExpFresh[i] < ends.lower()[i]), 3)
            + ", above " + Report.round(Rounded.share(freshRows, i -> yExpFresh[i] > ends.upper()[i]), 3));
}
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3304 -->
```csharp
BartModel normalErrors = Bart.BartMachine(xSkew, yExp, OneChain(12), threads);
NamedArrays ofShape = anyShape.Predict(xFresh);
double[] yExpFresh = fresh.Numbers("y_exp");
string Misses(Intervals ends) => $"below {Report.Round(Rounded.Share(freshRows, i => yExpFresh[i] < ends.Lower[i]), 3)}, " +
    $"above {Report.Round(Rounded.Share(freshRows, i => yExpFresh[i] > ends.Upper[i]), 3)}";
Console.WriteLine("any shape: " + Misses(new Intervals(ofShape.Vector("prediction_lower"), ofShape.Vector("prediction_upper"))));
Console.WriteLine("normal:    " + Misses(normalErrors.CalcPredictionIntervals(xFresh, 0.95)));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3304 -->
```php
$normalErrors = Bart::bartMachine($xSkew, $skewed->numbers('y_exp'), $oneChain(12), $threads);
$yExpFresh = $fresh->numbers('y_exp');
$misses = static fn (array $lower, array $upper): string => sprintf('below %s, above %s',
    Report::round(Rounded::share($freshRows, static fn (int $i): bool => $yExpFresh[$i] < $lower[$i]), 3),
    Report::round(Rounded::share($freshRows, static fn (int $i): bool => $yExpFresh[$i] > $upper[$i]), 3));
$ofShape = $anyShape->predict($xFresh, numThreads: $threads);
$normalEnds = $normalErrors->calcPredictionIntervals($xFresh, 0.95, numThreads: $threads);
echo 'any shape: ', $misses($ofShape['prediction_lower'], $ofShape['prediction_upper']), "\nnormal:    ", $misses($normalEnds->lower, $normalEnds->upper), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, NormalErrors} = bartmachine:bart_machine(XSkew, YExp, Options(12, 1, #{})),
{ok, #{prediction_lower := ShapeLower, prediction_upper := ShapeUpper}} = bartmachine:predict(AnyShape, XFresh, #{}),
{ok, NormalEnds} = bartmachine:calc_prediction_intervals(NormalErrors, XFresh),
{NormalLower, NormalUpper} = lists:unzip(NormalEnds),
YExpFresh = Column(<<"y_exp">>, Fresh),
PrintRounded(3, ["below", "above"], ["any shape", "normal"],
             [[Share(fun(V, L) -> V < L end, YExpFresh, Lower) || Lower <- [ShapeLower, NormalLower]],
              [Share(fun(V, U) -> V > U end, YExpFresh, Upper) || Upper <- [ShapeUpper, NormalUpper]]]).
```
<!-- output -->
<!-- R: 3304 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const normalErrors = await bm.bartMachine(XSkew, skewed.y_exp, { seed: 12, numChains: 1 });
const misses = (lower, upper) => [mean(fresh.y_exp.map((v, i) => Number(v < lower[i]))), mean(fresh.y_exp.map((v, i) => Number(v > upper[i])))];
const shapeEnds = await anyShape.predict(XFresh), normalEnds = await normalErrors.calcPredictionIntervals(XFresh);
const shapeMisses = misses(shapeEnds.prediction_lower, shapeEnds.prediction_upper), normalMisses = misses(normalEnds.column(0), normalEnds.column(1));
check(3304, { misses: [...shapeMisses, ...normalMisses] });
console.log({ anyShape: round(shapeMisses, 3), normal: round(normalMisses, 3) });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3304 -->
```swift
let normalErrors = try Bart.bartMachine(xSkew, yExp, options: chainOf(12), run: run)
let ofShape = try anyShape.predict(xFresh), yExpFresh = fresh.numbers("y_exp")
func misses(_ ends: Intervals) -> String {
    rounded(3, [share(freshRows) { yExpFresh[$0] < ends.lower[$0] }, share(freshRows) { yExpFresh[$0] > ends.upper[$0] }])
}
print("          below above")
print("any shape", misses(Intervals(lower: try ofShape.vector("prediction_lower"), upper: try ofShape.vector("prediction_upper"))))
print("normal   ", misses(try normalErrors.calcPredictionIntervals(xFresh)))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
normal = bm.bart_machine(X_skew, skewed["y_exp"], seed=12, num_chains=1)
predicted = any_shape.predict(X_fresh)

def misses(lower, upper):
    return [np.mean(fresh["y_exp"] < lower), np.mean(fresh["y_exp"] > upper)]

table = np.array([misses(predicted["prediction_lower"], predicted["prediction_upper"]), misses(*normal.calc_prediction_intervals(X_fresh).T)])
check(3304, misses=table)
pd.DataFrame(table.round(3), index=["any_shape", "normal"], columns=["below", "above"])
```
<!-- R: 3304 -->

<!-- end only -->
<!-- only matlab -->
```matlab
normalErrors = bartmachine.bartMachine(X_skew, skewed.y_exp, 'Seed', 12, 'NumChains', 1);
ofShape = predict(anyShape, X_fresh);
normalEnds = calcPredictionIntervals(normalErrors, X_fresh);
misses = [mean(fresh.y_exp < ofShape.prediction_lower(:)), mean(fresh.y_exp > ofShape.prediction_upper(:)), ...
          mean(fresh.y_exp < normalEnds(:, 1)), mean(fresh.y_exp > normalEnds(:, 2))];
fprintf('           below above\nany shape  %.3f %.3f\nnormal     %.3f %.3f\n', misses);
check(3304, 'misses', misses);
```
<!-- R: 3304 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at $-1$. The 95% prediction intervals of both models contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use {{quantile}} or {{heteroskedastic}} instead: the options cannot be combined.

<!-- only swift -->
#### Counts
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Counts
<!-- end only -->

{{bart_machine_count}} fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson, or with {{negative_binomial}} vary more, with variance $\mu + \mu^2 / \kappa$ for the mean $\mu$ and a $\kappa$ drawn with the trees. If the counts were made over different times or populations, give these as {{exposure}}. Here 500 counts of visits over 1 to 5 hours have the rate $\exp(1 + x_1)$ per hour and $\kappa = 2$; the predictions are for 1, 1 and 4 hours:

<!-- only go -->
```go
visits := ReadCSV(filepath.Join(data, "visits.csv"))
perHour := bartmachine.DefaultWrapperOptions()
perHour.Family, perHour.Exposure = bartmachine.NegativeBinomial, visits.Column("hours").Numbers
visitModel := Must(bartmachine.BartMachineCount(ctx, visits.Without("hours", "visits").Table(), visits.Column("visits").Numbers, options(13, 1), perHour))
expected := Must(visitModel.PredictCount(ctx, threePoints, []float64{1, 1, 4}, 0.95, false))
trueCounts := []float64{math.Exp(1.1), math.Exp(1.5), 4 * math.Exp(1.9)}
PrintRounded(2, []string{"truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"}, nil, trueCounts, expected.Values("mean"),
	expected.Values("lower"), expected.Values("upper"), expected.Values("pi_lower"), expected.Values("pi_upper"), expected.Values("prob_zero"))
```
<!-- output -->
<!-- R: 3333 -->

<!-- end only -->
<!-- only rust -->
```rust
let visits = read_csv(&data.join("visits.csv"));
let per_hour = bartmachine::WrapperOptions::new().family(bartmachine::CountFamily::NegativeBinomial).exposure(visits.numbers("hours"));
let visit_model = one_chain(13).bart_machine_count(&visits.without(&["hours", "visits"]).table()?, &visits.numbers("visits"), &per_hour)?;
let expected = visit_model.predict_count(&three_rows, Some(&[1.0, 1.0, 4.0]), 0.95, false)?;
let true_counts = [1.1_f64.exp(), 1.5_f64.exp(), 4.0 * 1.9_f64.exp()];
let mut count_columns: Vec<(&str, &[f64])> = vec![("truth", &true_counts)];
for (name, result) in [("y_hat", "mean"), ("ci_lower", "lower"), ("ci_upper", "upper"), ("pi_lower", "pi_lower"), ("pi_upper", "pi_upper"), ("prob_zero", "prob_zero")] {
    count_columns.push((name, &expected[result].values));
}
println!("{}", rounded_table(2, &[], &count_columns));
```
<!-- output -->
<!-- R: 3333 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3333 -->
```java
Frame visits = Frame.read(data.resolve("visits.csv"));
WrapperOptions perHour = WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).exposure(visits.numbers("hours")).build();
WrapperModel visitModel = Bart.bartMachineCount(visits.without("hours", "visits").table(), visits.numbers("visits"), oneChain.apply(13), perHour, run);
Results expected = visitModel.predictCount(threeRows, new double[] {1, 1, 4}, 0.95, false, run);
double[] trueCounts = {Math.exp(1.1), Math.exp(1.5), 4 * Math.exp(1.9)};
Rounded.print(2, List.of("truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"), List.of(), trueCounts, expected.get("mean"),
        expected.get("lower"), expected.get("upper"), expected.get("pi_lower"), expected.get("pi_upper"), expected.get("prob_zero"));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3333 -->
```csharp
Frame visits = Frame.Read(Path.Combine(data, "visits.csv"));
var perHour = new WrapperOptions { Family = CountFamily.NegativeBinomial, Exposure = visits.Numbers("hours") };
WrapperModel visitModel = Bart.BartMachineCount(visits.Without("hours", "visits").Table(), visits.Numbers("visits"), OneChain(13), perHour, threads);
NamedArrays expected = visitModel.PredictCount(threeRows, [1, 1, 4]);
double[] trueCounts = [Math.Exp(1.1), Math.Exp(1.5), 4 * Math.Exp(1.9)];
Rounded.Print(2, ["truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"],
    [trueCounts, .. new[] { "mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero" }.Select(expected.Vector)]);
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3333 -->
```php
$visits = Frame::read("$data/visits.csv");
$perHour = new WrapperOptions(family: 'negative_binomial', exposure: $visits->numbers('hours'));
$visitModel = Bart::bartMachineCount($visits->without('hours', 'visits')->table(), $visits->numbers('visits'), $oneChain(13), $perHour, $threads);
$expected = $visitModel->predictCount($threeRows, [1, 1, 4]);
$columns = ['truth' => [exp(1.1), exp(1.5), 4 * exp(1.9)], 'y_hat' => $expected['mean'], 'ci_lower' => $expected['lower'], 'ci_upper' => $expected['upper']];
foreach (['pi_lower', 'pi_upper', 'prob_zero'] as $name) {
    $columns[$name] = $expected[$name];
}
Rounded::print(2, $columns);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
Visits = ReadCSV(filename:join(Data, "visits.csv")),
{ok, VisitModel} = bartmachine:bart_machine_count(Without([<<"hours">>, <<"visits">>], Visits), Column(<<"visits">>, Visits),
                                                  Options(13, 1, #{family => negative_binomial, exposure => Column(<<"hours">>, Visits)})),
{ok, ExpectedVisits} = bartmachine:predict(VisitModel, ThreeRows, #{exposure => [1, 1, 4]}),
TrueVisits = [math:exp(1.1), math:exp(1.5), 4 * math:exp(1.9)],
PrintRounded(2, ["truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"], [],
             [TrueVisits | [maps:get(Key, ExpectedVisits) || Key <- [mean, lower, upper, pi_lower, pi_upper, prob_zero]]]).
```
<!-- output -->
<!-- R: 3333 -->

<!-- end only -->
<!-- only ruby -->
```ruby
visits = read("visits.csv")
visit_model = BartMachine.bart_machine_count(visits.slice("x1", "x2"), visits["visits"], family: "negative_binomial", exposure: visits["hours"], seed: 13, **one_chain)
expected = visit_model.predict(three_rows, exposure: [1, 1, 4])
counts = { "truth" => three_rows["x1"].zip([1, 1, 4]).map { |x1, hours| hours * Math.exp(1 + x1) }, "y_hat" => expected["mean"], "ci_lower" => expected["lower"],
           "ci_upper" => expected["upper"], **expected.slice("pi_lower", "pi_upper", "prob_zero") }
check(3333, table: counts.values.transpose)
show_columns(counts.transform_values { |column| column.map { |v| v.round(2) } })
```

<!-- end only -->
<!-- only javascript -->
```js
const visits = readCsv(`${DATA}/visits.csv`);
const visitModel = await bm.bartMachineCount(without(visits, "hours", "visits"), visits.visits, { family: "negative_binomial", exposure: visits.hours, seed: 13, numChains: 1 });
const ofVisits = await visitModel.predict(threeRows, { exposure: [1, 1, 4] });
const visitColumns = { truth: [1, 1, 4].map((hours, i) => hours * Math.exp(1 + threeRows.x1[i])), y_hat: ofVisits.mean, ci_lower: ofVisits.lower, ci_upper: ofVisits.upper,
  pi_lower: ofVisits.pi_lower, pi_upper: ofVisits.pi_upper, prob_zero: ofVisits.prob_zero };
check(3333, { table: recordsOf(visitColumns).flatMap(Object.values) });
showColumns(recordsOf(visitColumns, 2), Object.keys(visitColumns));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3333 -->
```swift
let visits = try Frame.read(data.appendingPathComponent("visits.csv"))
var perHour = WrapperOptions()
(perHour.family, perHour.exposure) = (.negativeBinomial, visits.numbers("hours"))
let visitModel = try Bart.bartMachineCount(try visits.without("hours", "visits").table(), y: visits.numbers("visits"), options: chainOf(13),
                                           wrapperOptions: perHour, run: run)
let expected = try visitModel.predictCount(threeRows, exposure: [1, 1, 4])
let expectedColumns = try ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero"].map { try expected.vector($0) }
printRounded(2, ["truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"], [[exp(1.1), exp(1.5), 4 * exp(1.9)]] + expectedColumns)
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
visits = pd.read_csv(DATA / "visits.csv")
visit_model = bm.bart_machine_count(visits[["x1", "x2"]], visits["visits"], family="negative_binomial", exposure=visits["hours"], seed=13, num_chains=1)
expected = visit_model.predict(three_rows, exposure=[1, 1, 4])
table = pd.DataFrame({"truth": np.array([1, 1, 4]) * np.exp(1 + three_rows["x1"]), "y_hat": expected["mean"], "ci_lower": expected["lower"],
                      "ci_upper": expected["upper"], **{name: expected[name] for name in ("pi_lower", "pi_upper", "prob_zero")}})
check(3333, table=table)
table.round(2)
```
<!-- R: 3333 -->

<!-- end only -->
<!-- only matlab -->
```matlab
visits = readCsv(fullfile(DATA, 'visits.csv'));
visitModel = bartmachine.bartMachineCount(rmfield(visits, {'hours', 'visits'}), visits.visits, 'Family', 'negative_binomial', 'Exposure', visits.hours, ...
                                          'Seed', 13, 'NumChains', 1);
expected = predict(visitModel, threeRows, 'Exposure', [1; 1; 4]);
counts = [[1; 1; 4] .* exp(1 + threeRows.x1), expected.mean(:), expected.lower(:), expected.upper(:), expected.pi_lower(:), expected.pi_upper(:), ...
          expected.prob_zero(:)]';
fprintf(' truth  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero\n');
fprintf('%6.2f %6.2f %8.2f %8.2f %8d %8d %9.2f\n', counts);
check(3333, 'table', counts);
```
<!-- R: 3333 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
<!-- only go -->
```go
kappa := Quantiles(Must(visitModel.SummaryValues()).Values("dispersion"), 0.025, 0.5, 0.975)
fmt.Println(strings.Join(RColumn(kappa, 2, false), " "))
```
<!-- output -->
<!-- R: 3349 -->

<!-- end only -->
<!-- only rust -->
```rust
println!("{}", column(&quantiles(&visit_model.summary_values()?["dispersion"].values, &[0.025, 0.5, 0.975]), 2, false).join(" "));
```
<!-- output -->
<!-- R: 3349 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3349 -->
```java
System.out.println(Rounded.vector(2, Quantiles.of(visitModel.summaryValues().get("dispersion"), new double[] {0.025, 0.5, 0.975})));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3349 -->
```csharp
Console.WriteLine(Rounded.Vector(2, Report.Quantiles(visitModel.SummaryValues().Vector("dispersion"), [0.025, 0.5, 0.975])));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3349 -->
```php
echo Rounded::vector(2, Report::quantiles($visitModel->summaryValues()->values('dispersion'), [0.025, 0.5, 0.975])), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{dispersion := Kappa}} = bartmachine:summary_values(VisitModel),
io:format("~s~n", [lists:join(" ", RColumn([Quantile(Kappa, P) || P <- [0.025, 0.5, 0.975]], 2, decimals))]).
```
<!-- output -->
<!-- R: 3349 -->

<!-- end only -->
<!-- only ruby -->
```ruby
kappa = [0.025, 0.5, 0.975].map { |p| quantile(visit_model.summary_values["dispersion"], p) }
check(3349, kappa: kappa)
p kappa.map { |v| v.round(2) }
```

<!-- end only -->
<!-- only javascript -->
```js
const kappa = [0.025, 0.5, 0.975].map((p) => quantile([...visitModel.summaryValues().dispersion], p));
check(3349, { kappa });
console.log(round(kappa, 2));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3349 -->
```swift
print(rounded(2, Report.quantiles(try visitModel.summaryValues().vector("dispersion"), [0.025, 0.5, 0.975])))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
kappa = np.quantile(visit_model.summary_values()["dispersion"], [0.025, 0.5, 0.975])
check(3349, kappa=kappa)
kappa.round(2)
```
<!-- R: 3349 -->

<!-- end only -->
<!-- only matlab -->
```matlab
kappa = quantile7(getfield(summaryValues(visitModel), 'dispersion'), [0.025 0.5 0.975]);
fprintf('%.2f ', kappa); fprintf('\n');
check(3349, 'kappa', kappa);
```
<!-- R: 3349 -->

<!-- end only -->
<!-- only stata -->
```stata
bartmachine_draws using kappa, dispersion replace
import delimited using kappa.csv, clear
sort dispersion
display "0.025 quantile: " %4.2f dispersion[25] + 0.975 * (dispersion[26] - dispersion[25])
display "median:         " %4.2f (dispersion[500] + dispersion[501]) / 2
display "0.975 quantile: " %4.2f dispersion[975] + 0.025 * (dispersion[976] - dispersion[975])
```
<!-- R: 3349 -->

<!-- end only -->
`y_hat` is the expected count at the given exposure, with its credible interval; `pi_lower` and `pi_upper` are the ends of the prediction interval of a new count, and `prob_zero` is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of $\kappa$. *Calibration* above shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too (`logit`, in *More than two classes*).

<!-- only swift -->
### Averaging several models
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Averaging several models
<!-- end only -->

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. {{go: `Replicates`}} {{rust: [`Options::replicates`]}} {{java swift: `Bart.replicates`}} {{csharp: `Bart.Replicates`}} {{php: `Bart::replicates()`}} {{erlang: `bartmachine:replicates/4`}} {{ruby: `BartMachine.bart_machine_arr`}} {{javascript: `bm.bartMachineArr`}} {{python: `bm.bart_machine_arr`}} {{matlab: `bartmachine.bartMachineArr`}} {{stata: `bart_machine_arr 10`}} builds {{go: R's 9 models with the options of the model, and `PredictBartMachineArr`}} {{rust: R's 9 models with the options of the model,
and [`predict_bart_machine_arr`]}} {{java swift: R's 9 models with the options of the model, and `Bart.predictBartMachineArr`}} {{csharp: R's 9 models with the
options of the model, and `Bart.PredictBartMachineArr`}} {{php: R's 9 models with the options of the model, and `Bart::predictBartMachineArr()`}} {{erlang: R's 9 models with the options of the model, and `bartmachine:predict_bart_machine_arr/2`}} {{ruby: all 10 from the data and the options, the first being the
model of `BartMachine.bart_machine`, and `BartMachine.predict_bart_machine_arr`}} {{javascript: the 10 models from the data and the options, the first being the
model of `bm.bartMachine`, and `bm.predictBartMachineArr`}} {{python: the 10 models from the data and the options, the first being the model of `bm.bart_machine`, and
`bm.predict_bart_machine_arr`}} {{matlab: all 10 from the data and the options, the first being the model of `bartmachine.bartMachine`, and
`bartmachine.predictBartMachineArr`}} {{stata: R's 9 more, bit for bit (the names of the 10 are in `r(arr)`), and `predict, average()`}} averages
the predictions as R {{go: does (`BartMachineArr` builds all 10 at once):}} {{rust: does ([`Options::bart_machine_arr`] builds all 10 at once):}} {{java csharp php
ruby swift: does:}} {{erlang: does (`bartmachine:bart_machine_arr/4` builds all 10 at once):}} {{javascript: does. On the Friedman data with 10 covariates
and the 1,000 test observations of "Interaction constraints":}} {{python matlab: does. On the Friedman data with 10 covariates and the 1,000 test
observations of *Interaction constraints*:}} {{stata: does, here at the 1,000 test observations of the interaction constraints:}}

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
[Xarr, yarr] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
[Xarr_test, yarr_test] = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_test.csv')), 'y');
bart_machine_arr = bartmachine.bartMachineArr(Xarr, yarr, 10, 'Seed', 1, 'NumChains', 4);   % R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = bartmachine.predictBartMachineArr(bart_machine_arr, Xarr_test);
rmseArr = sqrt(mean((y_hat_arr - yarr_test) .^ 2));
fprintf('%.6f\n', rmseArr);
check(3376, 'rmse', rmseArr);
```

<!-- end only -->
<!-- only python -->
```python
train = pd.read_csv(DATA / "friedman_interactions_train.csv")
y, X = train["y"].to_numpy(), train.drop(columns="y")
bart_machine_arr = bm.bart_machine_arr(X, y, 10, seed=1, num_chains=4)   # R's bartMachineArr(bart_machine, R = 10)
y_hat_arr = bm.predict_bart_machine_arr(bart_machine_arr, Xtest)
check(3376, rmse=np.sqrt(np.mean((y_hat_arr - ytest) ** 2)))
np.sqrt(np.mean((y_hat_arr - ytest) ** 2))
```
<!-- end only -->
<!-- only javascript -->
```js
const arrTrain = readCsv(`${DATA}/friedman_interactions_train.csv`), arrTest = readCsv(`${DATA}/friedman_interactions_test.csv`);
const bartMachineArr = await bm.bartMachineArr(without(arrTrain, "y"), arrTrain.y, 10, { seed: 1, numChains: 4 }); // R's bartMachineArr(bart_machine, R = 10)
const yHatArr = await bm.predictBartMachineArr(bartMachineArr, without(arrTest, "y"));
const rmseArr = Math.sqrt(mean(Array.from(yHatArr, (v, i) => (v - arrTest.y[i]) ** 2)));
check(3376, { rmse: rmseArr });
console.log(rmseArr);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Replicates} = bartmachine:replicates(XInt, YInt, 9, Options(1, 4, #{})),
{ok, YHatArr} = bartmachine:predict_bart_machine_arr([BartMachineInt | Replicates], XIntTest),
io:format("~s~n", [Show(R7(RMSE(YHatArr, YIntTest)))]).
```
<!-- end only -->
<!-- only rust -->
```rust
let replicates = options.clone().seed(1).num_chains(4).replicates(&x, &y, 9)?;
let arr: Vec<&Model> = std::iter::once(&bart_machine).chain(&replicates).collect();
let y_hat_arr = bartmachine::predict_bart_machine_arr(&arr, &x_test)?;
println!("{}", r7(rmse(&y_hat_arr, &y_test)));
```
<!-- end only -->
<!-- only go -->
```go
replicates := Must(bartmachine.Replicates(ctx, x, bartmachine.Values(y), options(1, 4), 9))
yHatArr := Must(bartmachine.PredictBartMachineArr(ctx, append([]*bartmachine.Model{bartMachine}, replicates...), xTest))
fmt.Println(R7(RMSE(yHatArr, yTest)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 3376 -->
<!-- end only -->
<!-- only swift -->
```swift
let bartMachineArr = [bartMachineIt] + (try Bart.replicates(xIt, .numeric(yIt), options: options, numModels: 9, run: run))
let yHatArr = try Bart.predictBartMachineArr(bartMachineArr, xItTest, threads: run.threads)
print(Report.signif(Report.errors(yItTest, yHatArr)[2], 7))
```
<!-- end only -->
<!-- only php -->
```php
$bartMachineArr = [$bartMachineIt, ...Bart::replicates($xIt, $yIt, $itOptions, 9, $threads)];
$yHatArr = Bart::predictBartMachineArr($bartMachineArr, $xItTest, $threads);
echo Report::signif(Report::errors($yItTest, $yHatArr)[2], 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
List<BartModel> bartMachineArr = [bartMachineIt, .. Bart.Replicates(xIt, yIt, itOptions, 9, threads)];
double[] yHatArr = Bart.PredictBartMachineArr(bartMachineArr, xItTest, threads);
Console.WriteLine(Report.Signif(Report.Errors(yItTest, yHatArr)[2], 7));
```
<!-- end only -->
<!-- only java -->
```java
List<BartModel> bartMachineArr = new ArrayList<>(List.of(bartMachineIt));
bartMachineArr.addAll(Bart.replicates(xIt, Response.numeric(yIt), itOptions, 9, run));
double[] yHatArr = Bart.predictBartMachineArr(bartMachineArr, xItTest, run.numThreads());
System.out.println(Report.signif(Report.errors(yItTest, yHatArr)[2], 7));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
The RMSE is lower than the 1.218 of the single model, at ten times the cost.

<!-- only swift -->
## Saving and reproducing
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Saving and reproducing
<!-- end only -->

This section saves a model and reads it back, also in another language, and gets the same results again.

<!-- only swift -->
### Model persistence across sessions and languages
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Model persistence across sessions and languages
<!-- end only -->

<!-- only go rust java csharp php erlang ruby javascript swift python -->
A model is written to a file {{go: (`BartMachineSave`), or turned into bytes (`MarshalBinary`),}} {{rust: ([`Model::bart_machine_save`]), or turned into bytes
([`Model::to_bytes`]),}} {{java: (`bartMachineSave`)}} {{csharp: (`BartMachineSave`)}} {{php: (`bartMachineSave()`), or turned into bytes (`toBytes()`),}} {{erlang: (`bartmachine:bart_machine_save/2`), or turned into a binary (`bartmachine:to_binary/1`),}} {{ruby python: (`bart_machine_save`), or turned into bytes (`to_bytes`),}}
{{javascript: (`bartMachineSave`), or turned into bytes (`toBytes()`, read by `fromBytes()`, e.g. in a browser),}} {{swift: (`bartMachineSave(to:)`)}} in the engine's own
format, which the packages for every language read alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, {{go
rust java csharp php erlang ruby javascript swift: Python}} {{python: Go}} or Julia. {{python: For the same data, options and seed every language
writes the same bytes.}} The training data are not in the file, nor the names of the two classes of a classification model (give them {{go: with
`SetClasses` after loading).}} {{rust: with [`Model::with_classes`] after loading).}} {{java: with `withClassLabels` after loading).}} {{csharp: with
`(BartModel)Bart.BartMachineLoad(file, labels)`).}} {{php: to
`Bart::bartMachineLoad($file, ['Yes', 'No'])`, the other class first).}} {{erlang: with `bartmachine:set_classes/3` after loading).}} {{ruby: to `bart_machine_load` as `classes:`).}} {{javascript: to `bartMachineLoad`).}} {{swift: to `BartModel(contentsOf:classLabels:)`).}} {{python: to `bm.bart_machine_load` with `classes`). Pickling works as well, and keeps the labels of the classes.}}
<!-- end only -->
<!-- only matlab -->
A model is written to a file (`bartMachineSave(model, path)`), or turned into bytes (`toBytes`, read back by `bartmachine.fromBytes`), in the engine's own
format, which the packages for every language read alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, Python
or Julia. For the same data, options and seed every language writes the same bytes. The training data are not in the file, nor the labels of the two
classes of a classification model (give them to `bartmachine.bartMachineLoad`). In {{lang}} a model can also be stored in a MAT-file with the built-in `save`,
which keeps the labels of the classes.
<!-- end only -->
<!-- only stata -->
A model is written to a file ([`bart_machine_save`](help:bart_machine_save)) in the engine's own format, which the packages for every language read
alike: R reads it with `bart_machine_load()`, and a model built here predicts the same in R, Python or Julia.
[`bart_machine_load`](help:bart_machine_load) loads a model and makes it the current one. The training data are not in the file; `bart_machine_save` writes
the classes and the roles of the variables in a JSON file beside it. R's example fits `bartMachine(X, y, seed = 1)` to the Friedman data above and
saves it; the file written here is R's, byte for byte, so it has R's size, and the model loaded from it predicts R's numbers:
<!-- end only -->

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
bart_machine = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);   % R's bartMachine(X, y, seed = 1), on the Friedman data above
modelFile = [tempname() '.bart'];
bartMachineSave(bart_machine, modelFile);                          % R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = bartmachine.bartMachineLoad(modelFile);                              % R's bart_machine_load, in this or any other language
yHat = predict(loaded, rowsOf(X, 1:4));
fileInfo = dir(modelFile);
sameBits = isequal(yHat, predict(bart_machine, rowsOf(X, 1:4)));
fprintf('%.6f ', yHat); fprintf('\n%.5f %d\n', fileInfo.bytes / 1e6, sameBits);
check(3414, 'y_hat', yHat'); check(3491, 'size', fileInfo.bytes / 1e6); check(3491, 'same', double(sameBits));
```
<!-- end only -->
<!-- only python -->
```python
bart_machine = bm.bart_machine(X, y, seed=1, num_chains=4)   # R's bartMachine(X, y, seed = 1), on the Friedman data above
import tempfile
path = Path(tempfile.mkdtemp()) / "bart_demo.bart"
bart_machine.bart_machine_save(path)                             # R's bart_machine_save(bart_machine, "bart_demo.bart")
loaded = bm.bart_machine_load(path)                              # R's bart_machine_load("bart_demo.bart"), in this or any other language
size, same = path.stat().st_size / 1e6, np.array_equal(loaded.predict(X.iloc[:4]), bart_machine.predict(X.iloc[:4]))
check(3414, y_hat=loaded.predict(X.iloc[:4]))
check(3491, size=size, same=same)
print(loaded.predict(X.iloc[:4]).round(6))
print(size, same)
```
<!-- end only -->
<!-- only javascript -->
```js
bartMachine = await bm.bartMachine(X, y, { seed: 1, numChains: 4 }); // R's bartMachine(X, y, seed = 1), on the Friedman data above
const path = join(mkdtempSync(join(tmpdir(), "bart-")), "bart_demo.bart");
await bartMachine.bartMachineSave(path); // R's bart_machine_save(bart_machine, "bart_demo.bart")
const loaded = await bm.bartMachineLoad(path); // R's bart_machine_load("bart_demo.bart"), in this or any other language
const first4 = await loaded.predict(rows(X, range(0, 4)));
const size = statSync(path).size / 1e6;
const original4 = await bartMachine.predict(rows(X, range(0, 4)));
const sameBits = first4.every((v, i) => v === original4[i]);
check(3414, { y_hat: first4 });
check(3491, { size, same: Number(sameBits) });
console.log(round(first4, 6), size, sameBits);
```
<!-- end only -->
<!-- only ruby -->
`Marshal` works as well, and keeps the labels of the classes.
<!-- end only -->
<!-- only erlang -->
```erlang
Demo = filename:join(case os:getenv("TMPDIR") of false -> "/tmp"; TempDir -> TempDir end, "bart_demo.bart"),
{ok, ToSave} = bartmachine:bart_machine(XInt, YInt, Options(1, 4, #{})),
ok = bartmachine:bart_machine_save(ToSave, Demo),
{ok, DemoLoaded} = bartmachine:bart_machine_load(Demo),
io:format("~s~n~p~n", [Show(R7(filelib:file_size(Demo) / 1.0e6)),
                       bartmachine:predict(DemoLoaded, Rows([1, 2, 3, 4], XInt)) =:= bartmachine:predict(ToSave, Rows([1, 2, 3, 4], XInt))]).
```
<!-- end only -->
<!-- only java csharp php swift -->
As in R's example, the model of the interaction data above (R's `bartMachine(X, y, seed = 1)`) is saved, loaded again and asked for the first four
rows:
<!-- end only -->
<!-- only rust -->
```rust
let bart_machine = options.clone().seed(1).num_chains(4).bart_machine(&x, &y)?;
let demo = std::env::temp_dir().join("bart_demo.bart");
bart_machine.bart_machine_save(&demo)?;
let first_four = train.rows(&[0, 1, 2, 3]).without(&["y"]).table()?;
println!("{}", r7(std::fs::metadata(&demo)?.len() as f64 / 1e6));
println!("{}", Model::try_from(bart_machine_load(&demo)?)?.predict(&first_four)? == bart_machine.predict(&first_four)?);
```
<!-- end only -->
<!-- only go -->
```go
bartMachine = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4)))
demo := filepath.Join(os.TempDir(), "bart_demo.bart")
if err := bartMachine.BartMachineSave(demo); err != nil {
	panic(err)
}
firstFour := train.Rows([]int{0, 1, 2, 3}).Without("y").Table()
fmt.Println(R7(float64(Must(os.Stat(demo)).Size()) / 1e6))
fmt.Println(slices.Equal(Must(Must(bartmachine.BartMachineLoad(demo)).(*bartmachine.Model).Predict(ctx, firstFour)), Must(bartMachine.Predict(ctx, firstFour))))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- R: 3491 -->
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->

<!-- end only -->
<!-- only matlab -->
<!-- R: 3414 3491 -->
<!-- end only -->
<!-- only javascript -->
The training data are the Friedman data above ($n = 500$, $p = 10$); the file is that of R, byte for byte, and its size is R's. The file has the
trees, the $\sigma^2$ draws and how new data are made into the model's features. A loaded model predicts and gives intervals, but functions that need
the training data, and the plots of the sampler's record, need the model to be fitted again.
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only go rust erlang -->
In a new program:
<!-- end only -->
<!-- only go rust erlang ruby javascript matlab -->

<!-- end only -->
<!-- only ruby -->
For the same data, options and seed every language writes the same bytes: the file is that of R, byte for byte, and its size is R's.
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Loaded} = bartmachine:bart_machine_load(Demo),
{ok, FirstFour} = bartmachine:predict(Loaded, Rows([1, 2, 3, 4], XInt)),
io:format("~s~n", [RVector(FirstFour)]).
```
<!-- end only -->
<!-- only rust -->
```rust
let bart_machine = Model::try_from(bart_machine_load(&demo)?)?;
let first_four = train.rows(&[0, 1, 2, 3]).without(&["y"]).table()?;
println!("{}", r_vector(&bart_machine.predict(&first_four)?));
```
<!-- end only -->
<!-- only go -->
```go
bartMachine = Must(bartmachine.BartMachineLoad(demo)).(*bartmachine.Model)
firstFour = train.Rows([]int{0, 1, 2, 3}).Without("y").Table()
fmt.Println(RVector(Must(bartMachine.Predict(ctx, firstFour))))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
<!-- R: 3414 -->
<!-- end only -->
<!-- only swift -->
```swift
let saved = FileManager.default.temporaryDirectory.appendingPathComponent("bart_demo.bart")
try bartMachineIt.bartMachineSave(to: saved)
let loaded = try BartModel(contentsOf: saved)
let firstFour = try loaded.predict(try interTrain.without("y").rows(Array(0..<4)).table())
print(firstFour.map { Report.round($0, 6) }.joined(separator: " "))
try FileManager.default.removeItem(at: saved)
```
<!-- end only -->
<!-- only php -->
```php
$saved = tempnam(sys_get_temp_dir(), 'bart_demo');
$bartMachineIt->bartMachineSave($saved);
$loaded = Bart::bartMachineLoad($saved);
$firstFour = $loaded->predict($interTrain->without('y')->selectRows(range(0, 3))->table());
echo implode(' ', array_map(static fn (float $v): string => Report::round($v, 6), $firstFour)), "\n";
unlink($saved);
```
<!-- end only -->
<!-- only csharp -->
```csharp
string saved = Path.GetTempFileName();
bartMachineIt.BartMachineSave(saved);
using (BartModel loaded = (BartModel)Bart.BartMachineLoad(saved))
{
    double[] firstFour = loaded.Predict(interTrain.Without("y").SelectRows(0..4).Table());
    Console.WriteLine(string.Join(" ", firstFour.Select(v => Report.Round(v, 6))));
}
File.Delete(saved);
```
<!-- end only -->
<!-- only java -->
```java
Path saved = Files.createTempFile("bart_demo", ".bart");
bartMachineIt.bartMachineSave(saved);
try (BartModel loaded = (BartModel) Bart.bartMachineLoad(saved)) {
    double[] firstFour = loaded.predict(interTrain.without("y").rows(0, 4).table());
    System.out.println(Arrays.stream(firstFour).mapToObj(v -> Report.round(v, 6)).collect(Collectors.joining(" ")));
}
Files.delete(saved);
```
<!-- end only -->
<!-- only go rust erlang ruby python stata -->

<!-- end only -->
<!-- only stata -->
```stata
checksum "`model'"
display "size of the file: " %8.5f r(filelen) / 1e6 " MB"
count if yhat_demo != yhat_fit in 1/4
```
<!-- end only -->
<!-- only python matlab -->
The training data are the Friedman data above ($n = 500$, $p = 10$); the file is that of R, byte for byte, and its size is R's. A loaded model
predicts and gives intervals, and has its draws of $\sigma^2$ and its trees; what it does not have is the record of its sampler (the burn-in and the
acceptance of the proposals), which {{plot_convergence_diagnostics}} needs. The functions that {{python: need}} {{matlab: build many models
(`bartmachine.kFoldCv`, `bartmachine.covImportanceTest` and}} the {{python: training data, such as `bm.k_fold_cv` and
`bm.cov_importance_test`,}} {{matlab: others)}} take the data and the {{python: options rather than}} {{matlab: options, not}} a model.
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift python matlab -->

<!-- end only -->
<!-- only python -->
<!-- cell -->
<!-- end only -->
<!-- only java csharp php swift -->
The file is the engine's model file, which R's `bart_machine_save` writes too, with the same bytes for the same model. Its size in megabytes, and
whether the loaded model predicts the same:
<!-- end only -->
<!-- only java csharp php swift python -->

<!-- end only -->
<!-- only java csharp php swift stata -->
<!-- R: 3491 -->
<!-- end only -->
<!-- only swift -->
```swift
let demo = FileManager.default.temporaryDirectory.appendingPathComponent("bart_demo_size.bart")
try bartMachineIt.bartMachineSave(to: demo)
let demoSize = try FileManager.default.attributesOfItem(atPath: demo.path)[.size] as! Int
print(Double(demoSize) / 1e6)
let firstFourRows = try interTrain.without("y").rows(Array(0..<4)).table()
print(try BartModel(contentsOf: demo).predict(firstFourRows) == (try bartMachineIt.predict(firstFourRows)))
try FileManager.default.removeItem(at: demo)
```
<!-- end only -->
<!-- only php -->
```php
$demo = tempnam(sys_get_temp_dir(), 'bart_demo');
$bartMachineIt->bartMachineSave($demo);
echo filesize($demo) / 1e6, "\n";
$firstFourRows = $interTrain->without('y')->selectRows(range(0, 3))->table();
var_export(Bart::bartMachineLoad($demo)->predict($firstFourRows) === $bartMachineIt->predict($firstFourRows));
echo "\n";
unlink($demo);
```
<!-- end only -->
<!-- only csharp -->
```csharp
string demo = Path.GetTempFileName();
bartMachineIt.BartMachineSave(demo);
Console.WriteLine(new FileInfo(demo).Length / 1e6);
using (BartModel loadedDemo = (BartModel)Bart.BartMachineLoad(demo))
{
    BartData firstFourRows = interTrain.Without("y").SelectRows(0..4).Table();
    Console.WriteLine(loadedDemo.Predict(firstFourRows).SequenceEqual(bartMachineIt.Predict(firstFourRows)));
}
File.Delete(demo);
```
<!-- end only -->
<!-- only java -->
```java
Path demo = Files.createTempFile("bart_demo", ".bart");
bartMachineIt.bartMachineSave(demo);
System.out.println(Files.size(demo) / 1e6);
try (BartModel loadedDemo = (BartModel) Bart.bartMachineLoad(demo)) {
    DataTable firstFourRows = interTrain.without("y").rows(0, 4).table();
    System.out.println(Arrays.equals(loadedDemo.predict(firstFourRows), bartMachineIt.predict(firstFourRows)));
}
Files.delete(demo);
```
<!-- end only -->
<!-- only stata -->

<!-- end only -->
<!-- only csharp -->
<!-- output -->
<!-- end only -->
<!-- only java php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby swift -->
The functions that need the training data, such as {{cross_validate_2}} and {{permutation_test}}, take it as an argument, so they work with a model
that was loaded, given the data. A loaded model predicts and gives intervals, and has its draws of $\sigma^2$ and its trees; what it does not have is
the record of its sampler (the burn-in and the acceptance of the {{go: proposals), which `PlotConvergenceDiagnostics` needs.}} {{rust: proposals),
which `plot_convergence_diagnostics` needs.}} {{java csharp swift: proposals).}} {{php: proposals), which `Plots::plotConvergenceDiagnostics` needs.}} {{erlang: proposals), which the figures `sigsqs` and `mh_acceptance` of `plot_convergence_diagnostics/1` need.}} {{ruby: proposals), which
`BartMachine::Plots.plot_convergence_diagnostics` needs.}}
<!-- end only -->
<!-- only stata -->
The commands that fit models again (`k_fold_cv`, `cov_importance_test`, ...) take the data in memory, so they work with a model that was loaded, given the
data. A loaded model predicts and gives intervals, and has its draws of $\sigma^2$ and its trees; what it does not have is the record of its sampler
(the burn-in and the acceptance of the proposals).
<!-- end only -->
<!-- only go rust java csharp php erlang ruby swift stata -->

<!-- end only -->
<!-- only swift -->
### Reproducibility
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Reproducibility
<!-- end only -->

{{go csharp: The `Seed`}} {{rust java php erlang javascript swift python: The `seed`}} {{ruby: The `seed:`}} {{matlab: The `'Seed'`}} {{stata: `seed()`}} makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with {{num_chains_2}} a seeded model is the same for any number of threads, and on every platform:

<!-- only stata -->
```stata
bart_machine y x1-x10, num_chains(4) seed(1) threads(4) name(four) nolog
predict p_four
bart_machine y x1-x10, num_chains(4) seed(1) threads(1) name(one) nolog
predict p_one
count if p_four != p_one
```
<!-- end only -->
<!-- only matlab -->
```matlab
bm4 = bartmachine.bartMachine(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 4);
bm1 = bartmachine.bartMachine(X, y, 'NumChains', 4, 'Seed', 1, 'NumThreads', 1);
same = isequal(predict(bm4, X), predict(bm1, X));
disp(same)
check(3575, 'same', same);
```

<!-- end only -->
<!-- only python -->
```python
bm4 = bm.bart_machine(X, y, num_chains=4, seed=1, num_threads=4)
bm1 = bm.bart_machine(X, y, num_chains=4, seed=1, num_threads=1)
check(3575, same=np.array_equal(bm4.predict(X), bm1.predict(X)))
np.array_equal(bm4.predict(X), bm1.predict(X))
```
<!-- end only -->
<!-- only python matlab stata -->
<!-- R: 3575 -->
<!-- end only -->
<!-- only swift -->
```swift
let bm4 = try Bart.bartMachine(xIt, .numeric(yIt), options: options, run: RunOptions(threads: 4))
let bm1 = try Bart.bartMachine(xIt, .numeric(yIt), options: options, run: RunOptions(threads: 1))
print(try bm4.predict(xIt) == bm1.predict(xIt))
```
<!-- end only -->
<!-- only javascript -->
```js
const bm4 = await bm.bartMachine(X, y, { numChains: 4, seed: 1, numThreads: 4 });
const bm1 = await bm.bartMachine(X, y, { numChains: 4, seed: 1, numThreads: 1 });
const p4 = await bm4.predict(X), p1 = await bm1.predict(X);
const same = p4.every((v, i) => v === p1[i]);
check(3575, { same });
console.log(same);
```
<!-- end only -->
<!-- only ruby -->
```ruby
bm4 = BartMachine.bart_machine(x, y, num_chains: 4, seed: 1, num_threads: 4)
bm1 = BartMachine.bart_machine(x, y, num_chains: 4, seed: 1, num_threads: 1)
check(3575, same: bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1))
p bm4.predict(x, num_threads: 1) == bm1.predict(x, num_threads: 1)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, BM4} = bartmachine:bart_machine(XInt, YInt, Options(1, 4, #{num_threads => 4})),
{ok, BM1} = bartmachine:bart_machine(XInt, YInt, Options(1, 4, #{num_threads => 1})),
io:format("~p~n", [bartmachine:predict(BM4, XInt) =:= bartmachine:predict(BM1, XInt)]).
```
<!-- end only -->
<!-- only php -->
```php
$bm4 = Bart::bartMachine($xIt, $yIt, $itOptions, 4);
$bm1 = Bart::bartMachine($xIt, $yIt, $itOptions, 1);
var_dump($bm4->predict($xIt) === $bm1->predict($xIt));
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartModel bm4 = Bart.BartMachine(xIt, yIt, itOptions, numThreads: 4);
BartModel bm1 = Bart.BartMachine(xIt, yIt, itOptions, numThreads: 1);
Console.WriteLine(bm4.Predict(xIt).SequenceEqual(bm1.Predict(xIt)));
```
<!-- end only -->
<!-- only java -->
```java
BartModel bm4 = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions, RunOptions.threads(4));
BartModel bm1 = Bart.bartMachine(xIt, Response.numeric(yIt), itOptions, RunOptions.threads(1));
System.out.println(Arrays.equals(bm4.predict(xIt), bm1.predict(xIt)));
```
<!-- end only -->
<!-- only rust -->
```rust
let bm4 = options.clone().num_chains(4).seed(1).num_threads(4).bart_machine(&x, &y)?;
let bm1 = options.clone().num_chains(4).seed(1).num_threads(1).bart_machine(&x, &y)?;
println!("{}", bm4.predict(&x)? == bm1.predict(&x)?);
```
<!-- end only -->
<!-- only go -->
```go
fourThreads := options(1, 4)
fourThreads.NumThreads = 4
oneThread := options(1, 4)
oneThread.NumThreads = 1
bm4 := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), fourThreads))
bm1 := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), oneThread))
fmt.Println(slices.Equal(Must(bm4.Predict(ctx, x)), Must(bm1.Predict(ctx, x))))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
The seed also decides every random step of the commands that use it: the folds of `k_fold_cv`, the permutations of `cov_importance_test` and
`var_selection_by_permute`, and the models of `investigate_var_importance` and `interaction_investigator`. Calling one of them twice gives the same result; to
see how much a result varies, use another seed. Without a seed, models differ from run to run.
<!-- end only -->
<!-- only php -->
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- output -->
<!-- end only -->
<!-- only java swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift stata -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
The seed also decides every random step of the functions that use it: the folds of {{cross_validate_3}}, the permutations of {{permutation_test_2}}
and {{select_variables}}, and the models of {{replicate_inclusion}} and {{replicate_interactions}}. Calling one of them twice gives the same result;
to see how much a result varies, use another seed. Without a seed, models differ from run to run.
<!-- end only -->

<!-- only stata -->
<!-- smcl: {marker classification}{...} -->
<!-- end only -->
<!-- only swift -->
## Features for classification
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Features for classification
<!-- end only -->

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: {{go rust java csharp php erlang ruby javascript swift python stata: they are downloaded}} {{matlab: `loadPima` downloads them}} from the
Rdatasets collection the first {{go rust java csharp php ruby javascript python stata: time, and checked to be}} {{erlang: time (with the program
`curl`), and checked to be}} {{swift: time (with curl, which macOS and Linux have: Foundation's `Data(contentsOf:)` cannot read a https URL on Linux),
and checked to be}} {{matlab: time, and checks by their SHA-256 that they are}} the data of R's {{go java csharp php erlang ruby javascript swift
python matlab: vignette:}} {{rust: vignette. {{lang}}'s standard library has neither HTTP nor SHA-256, so the programs `curl` and `sha256sum` do it:}}
{{stata: vignette (by their SHA-256).}}

<!-- only matlab -->
<!-- helper -->
```matlab
[X, y] = withoutField(loadPima(DATA), 'type');
fprintf('%d No, %d Yes\n', sum(strcmp(y, 'No')), sum(strcmp(y, 'Yes')));
```
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
PIMA_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
PIMA_SHA256 = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
pima_file = DATA / "downloaded" / "Pima.te.csv"
if not pima_file.exists():
    pima_file.parent.mkdir(exist_ok=True)
    urllib.request.urlretrieve(PIMA_URL, pima_file)
digest = hashlib.sha256(pima_file.read_bytes()).hexdigest()
if digest != PIMA_SHA256:
    raise RuntimeError(f"{PIMA_URL} has changed: SHA-256 {digest}, expected {PIMA_SHA256}")
pima = pd.read_csv(pima_file).drop(columns="rownames")
X = pima.drop(columns="type")
y = pima["type"].to_numpy()
pd.Series(y).value_counts()
```
<!-- end only -->
<!-- only swift -->
<!-- helper -->
```swift
let pimaFile = data.appendingPathComponent("downloaded/Pima.te.csv")
let url = URL(string: "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv")!
let expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
if !FileManager.default.fileExists(atPath: pimaFile.path) {
    try FileManager.default.createDirectory(at: pimaFile.deletingLastPathComponent(), withIntermediateDirectories: true)
    let download = Process()
    download.executableURL = URL(fileURLWithPath: "/usr/bin/env")
    download.arguments = ["curl", "--fail", "--silent", "--show-error", "--location", "--output", pimaFile.path, url.absoluteString]
    try download.run()
    download.waitUntilExit()
}
// SHA-256: CryptoKit is Apple's, so the hash comes from sha256sum (Linux) or shasum (macOS)
let hasher = Process()
hasher.executableURL = URL(fileURLWithPath: "/usr/bin/env")
hasher.arguments = FileManager.default.fileExists(atPath: "/usr/bin/sha256sum") ? ["sha256sum", pimaFile.path] : ["shasum", "-a", "256", pimaFile.path]
let hashed = Pipe()
hasher.standardOutput = hashed
try hasher.run()
hasher.waitUntilExit()
let sha256 = String(decoding: hashed.fileHandleForReading.readDataToEndOfFile(), as: UTF8.self).prefix(64)
guard sha256 == expected else {
    fatalError("\(url) has the SHA-256 \(sha256), not \(expected): the numbers below are R's only for those data")
}
let pima = try Frame.read(pimaFile).without("rownames")
```

```swift
let xPima = try pima.without("type").table()
let diabetes = pima.texts("type")
print("\(xPima.rowCount) rows, columns \(xPima.names), \(diabetes.filter { $0 == "Yes" }.count) with diabetes")
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
const PIMA_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
const PIMA_SHA256 = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
const pimaFile = `${DATA}/downloaded/Pima.te.csv`;
if (!existsSync(pimaFile)) {
  mkdirSync(`${DATA}/downloaded`, { recursive: true });
  const response = await fetch(PIMA_URL);
  if (!response.ok) throw new Error(`${PIMA_URL}: ${response.status}`);
  writeFileSync(pimaFile, Buffer.from(await response.arrayBuffer()));
}
const digest = createHash("sha256").update(readFileSync(pimaFile)).digest("hex");
if (digest !== PIMA_SHA256) throw new Error(`${PIMA_URL} has changed: SHA-256 ${digest}, expected ${PIMA_SHA256}`);
const pima = without(readCsv(pimaFile), "rownames");
X = without(pima, "type");
y = pima.type;
console.log({ No: y.filter((v) => v === "No").length, Yes: y.filter((v) => v === "Yes").length });
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
PimaFile = filename:join([Data, "downloaded", "Pima.te.csv"]),
PimaURL = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv",
filelib:is_file(PimaFile) orelse begin
    ok = filelib:ensure_dir(PimaFile),
    os:cmd("curl -sSfL -o '" ++ PimaFile ++ "' '" ++ PimaURL ++ "'"),
    filelib:is_file(PimaFile) orelse error({cannot_download, PimaURL})
end,
{ok, PimaBytes} = file:read_file(PimaFile),
PimaSHA = binary:encode_hex(crypto:hash(sha256, PimaBytes), lowercase),
PimaSHA =:= <<"b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032">>
    orelse error({not_the_data_of_r, PimaFile, PimaURL, PimaSHA}),
Pima = Without([<<"rownames">>], ReadCSV(PimaFile)),
XP = Without([<<"type">>], Pima),
Labels = Column(<<"type">>, Pima),
io:format("~b rows, ~b with diabetes~n", [length(Labels), length([L || <<"Yes">> = L <- Labels])]).
```
<!-- end only -->
<!-- only php -->
<!-- helper -->
```php
$pimaFile = "$data/downloaded/Pima.te.csv";
$url = 'https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv';
$expected = 'b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032';
if (!file_exists($pimaFile)) {
    is_dir(dirname($pimaFile)) || mkdir(dirname($pimaFile), recursive: true);
    $downloaded = file_get_contents($url);
    if ($downloaded === false) {
        throw new RuntimeException("$url could not be read");
    }
    file_put_contents($pimaFile, $downloaded);
}
$sha256 = hash_file('sha256', $pimaFile);
if ($sha256 !== $expected) {
    throw new RuntimeException("$url has the SHA-256 $sha256, not $expected: the numbers below are R's only for those data");
}
$pima = Frame::read($pimaFile)->without('rownames');
```

```php
$xPima = $pima->without('type')->table();
$diabetes = $pima->texts('type');
echo $xPima->rows, ' rows, columns ', implode(', ', $xPima->names()), ', ', count(array_keys($diabetes, 'Yes', true)), " with diabetes\n";
```
<!-- end only -->
<!-- only csharp -->
<!-- helper -->
```csharp
string pimaFile = Path.Combine(data, "downloaded", "Pima.te.csv");
const string url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
const string expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
if (!File.Exists(pimaFile))
{
    Directory.CreateDirectory(Path.GetDirectoryName(pimaFile)!);
    using var http = new HttpClient();
    File.WriteAllBytes(pimaFile, await http.GetByteArrayAsync(url));
}
string sha256 = Convert.ToHexString(System.Security.Cryptography.SHA256.HashData(File.ReadAllBytes(pimaFile))).ToLowerInvariant();
if (sha256 != expected)
{
    throw new InvalidDataException($"{url} has the SHA-256 {sha256}, not {expected}: the numbers below are R's only for those data");
}
Frame pima = Frame.Read(pimaFile).Without("rownames");
```

```csharp
BartData xPima = pima.Without("type").Table();
string?[] diabetes = pima.Texts("type");
Console.WriteLine($"{xPima}, {diabetes.Count(v => v == "Yes")} with diabetes");
```
<!-- end only -->
<!-- only java -->
<!-- helper -->
```java
Path pimaFile = data.resolve("downloaded/Pima.te.csv");
String url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
String expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
if (!Files.exists(pimaFile)) {
    Files.createDirectories(pimaFile.getParent());
    HttpResponse<byte[]> got = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()
            .send(HttpRequest.newBuilder(URI.create(url)).build(), HttpResponse.BodyHandlers.ofByteArray());
    if (got.statusCode() != 200) {
        throw new IOException(url + ": HTTP " + got.statusCode());
    }
    Files.write(pimaFile, got.body());
}
String sha256 = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(pimaFile)));
if (!sha256.equals(expected)) {
    throw new IllegalStateException(url + " has the SHA-256 " + sha256 + ", not " + expected + ": the numbers below are R's only for those data");
}
Frame pima = Frame.read(pimaFile).without("rownames");
```

```java
DataTable xPima = pima.without("type").table();
String[] diabetes = pima.texts("type");
System.out.println(xPima + ", " + Arrays.stream(diabetes).filter("Yes"::equals).count() + " with diabetes");
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
fn pima_te(data: &Path) -> Frame {
    let file = data.join("downloaded/Pima.te.csv");
    let url = "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv";
    if !file.exists() {
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        let fetched = std::process::Command::new("curl").args(["-sSfL", "-o"]).arg(&file).arg(url).status().unwrap();
        assert!(fetched.success(), "could not download {url}");
    }
    let expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032";
    let output = std::process::Command::new("sha256sum").arg(&file).output().unwrap();
    let found = String::from_utf8(output.stdout).unwrap().split_whitespace().next().unwrap_or("").to_string();
    assert!(found == expected, "{} (from {url}) has the SHA-256 {found}, not {expected}: these are not the data of R's vignette", file.display());
    read_csv(&file).without(&["rownames"])
}
```

```rust
let pima = pima_te(&data);
let x = pima.without(&["type"]).table()?;
let labels = pima.labels("type");
println!("{} rows, {} with diabetes", labels.len(), labels.iter().filter(|l| *l == "Yes").count());
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
func PimaTe(data string) Frame {
	file := filepath.Join(data, "downloaded", "Pima.te.csv")
	url := "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
	if _, err := os.Stat(file); err != nil {
		response := Must(http.Get(url))
		defer response.Body.Close()
		if response.StatusCode != http.StatusOK {
			panic(url + ": " + response.Status)
		}
		body := Must(io.ReadAll(response.Body))
		if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
			panic(err)
		}
		if err := os.WriteFile(file, body, 0o644); err != nil {
			panic(err)
		}
	}
	sum := sha256.Sum256(Must(os.ReadFile(file)))
	expected := "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
	if found := hex.EncodeToString(sum[:]); found != expected {
		panic(file + " (from " + url + ") has the SHA-256 " + found + ", not " + expected + ": these are not the data of R's vignette")
	}
	return ReadCSV(file).Without("rownames")
}
```
<!-- end only -->
<!-- only go ruby javascript python matlab -->

<!-- end only -->
<!-- only matlab stata -->
A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. {{matlab: A}} {{stata: With `classification`, a}}
response of two {{matlab: classes}} {{stata: values}} makes a classification model; it predicts the probability of the target class, which is "No"
here, as in R, where it is the first level of the {{matlab: factor. The toolbox's target is}} {{stata: factor: `encode` gives "No"}} the {{matlab: second label in sorted order unless `'PositiveClass'` says otherwise, so we give `'PositiveClass', 'No'`.}} {{stata: code 1, which `positive(1)`
names.}} For classification, R's `bartMachineCV` chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the
predicted probability and the 0/1 {{matlab: outcome),}} {{stata: outcome; `loss_function(brier)`),}} over $m \in \{50, 200\}$. Since bartMachine 2.3.0 a model
for classification draws $k$ ({{sample_k}}); its draws are more autocorrelated, so such a model keeps 1,500 posterior samples by default instead of
1,000, about as many effective draws as 1,000 with a fixed $k$. As $k$ is sampled, R tries only $k = 2$, the start of every chain; the models of the
folds have four chains {{matlab: here. `cvModelClassification` does this with `bartmachine.kFoldCv` and `bartmachine.bartMachine`:}} {{stata: here:}}
<!-- end only -->
<!-- only swift -->
<!-- output -->
<!-- end only -->
<!-- only php -->
<!-- output -->
<!-- end only -->
<!-- only csharp -->
<!-- output -->
<!-- end only -->
<!-- only java -->
<!-- output -->
<!-- end only -->
<!-- only go -->
```go
pima := PimaTe(data)
x = pima.Without("type").Table()
labels := pima.Column("type").Labels
fmt.Println(len(labels), "rows,", len(slices.DeleteFunc(slices.Clone(labels), func(l string) bool { return l != "Yes" })), "with diabetes")
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang ruby swift matlab stata -->

<!-- end only -->
<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
[bart_machine_cv, best, cvStats] = cvModelClassification(X, y, 'No');
fprintf('the winner: k = %g, m = %d\n', best.K, best.NumTrees);
check(3627, 'k', best.K); check(3627, 'num_trees', best.NumTrees);
```
<!-- end only -->
<!-- only java csharp php swift -->
The response is a {{response_classes}}: two labels, of which one is the class whose probability the model predicts. This package takes the second
label in sorted order unless it is told otherwise, so we tell it {{java: "No", which makes every probability below R's.}} {{csharp php swift: "No".}}
<!-- end only -->
<!-- only java csharp php swift matlab -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. A response of two classes makes a classification
model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor.
<!-- end only -->
<!-- only ruby javascript -->
(In {{lang}} the target is the second class in sorted order unless {{positive_class}} says otherwise, so we give {{ruby: `positive_class:}} {{javascript: `positiveClass:}} "No"`.)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
For classification, R's `bartMachineCV` chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted
probability and the 0/1 outcome), over $m \in \{50, 200\}$. Since bartMachine 2.3.0 a model for classification draws $k$ ({{sample_k_2}}); its draws
are more autocorrelated, so such a model keeps 1,500 posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a
fixed $k$. As $k$ is sampled, R tries only $k = 2$, the start of every chain; the models of the folds have four chains here:
<!-- end only -->
<!-- only python -->
A model for classification has the same settings except $q$ and $\nu$, as there is no $\sigma^2$. A response of two classes makes a classification
model; it predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. In {{lang}} the target
is the second class in sorted order unless `positive_class` says otherwise, so we give `positive_class="No"`. For classification, R's `bartMachineCV`
chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1 outcome), over
$m \in \{50, 200\}$. Since bartMachine 2.3.0 a model for classification draws $k$ (`sample_k`); its draws are more autocorrelated, so such a model
keeps 1,500 posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed $k$. As $k$ is sampled, R tries only
$k = 2$, the start of every chain; the models of the folds have four chains here:
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->

<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
def cv_model_classification(X, y, k_cvs=(2,), num_trees_cvs=(50, 200), seed=1, **options):
    points = [dict(num_trees=m, k=k) for k in k_cvs for m in num_trees_cvs]
    cv = bm.k_fold_cv(X, y, points, k_folds=5, seed=seed, num_chains=4, **options)
    target = (y == options["positive_class"]).astype(float)
    brier = np.array([bm.classification_errors(target, column)["brier_score"] for column in cv.predictions.T])
    best = int(np.argmin(brier))
    cv_stats = pd.DataFrame(points).assign(oos_error=brier).sort_values("oos_error", kind="stable")
    return bm.bart_machine(X, y, seed=seed, num_threads=4, **points[best], **options), points[best], cv_stats
```

```python
bart_machine_cv, best, cv_stats = cv_model_classification(X, y, positive_class="No")
check(3627, k=best["k"], num_trees=best["num_trees"])
best
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
async function cvModelClassification(X, y, { kCvs = [2], numTreesCvs = [50, 200], seed = 1, ...options } = {}) {
  const points = kCvs.flatMap((k) => numTreesCvs.map((numTrees) => ({ numTrees, k })));
  const cv = await bm.kFoldCv(X, y, points, { kFolds: 5, seed, numChains: 4, ...options });
  const target = y.map((v) => v === options.positiveClass);
  const brier = points.map((_, j) => bm.classificationErrors(target, cv.predictions.column(j)).brier_score);
  const best = brier.indexOf(Math.min(...brier));
  const cvStats = points.map((point, j) => ({ ...point, oosError: brier[j] })).sort((a, b) => a.oosError - b.oosError);
  return { model: await bm.bartMachine(X, y, { seed, numThreads: 4, ...points[best], ...options }), best: points[best], cvStats };
}
```

```js
const classification = await cvModelClassification(X, y, { positiveClass: "No" });
bartMachineCv = classification.model;
check(3627, { k: classification.best.k, num_trees: classification.best.numTrees });
console.log(classification.best);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
IsNo = [case L of <<"No">> -> 1.0; _ -> 0.0 end || L <- Labels],
%% 1 for the first class, "No", whose probability the model predicts; the Brier score as R computes it
Brier = fun(P) -> {ok, #{brier := BrierOf}} = bartmachine:classification_errors(IsNo, P, 0.5), BrierOf end,
PimaGrid = [#{num_trees => M, k => K} || K <- [2], M <- [50, 200]],
{ok, #{predictions := PimaCV}} = bartmachine:k_fold_cv(XP, Labels, Options(1, 4, #{target => <<"No">>, grid => PimaGrid})),
PimaErrors = [Brier(P) || P <- PimaCV],
PimaBest = lists:nth(ArgMin(PimaErrors), PimaGrid),
{ok, PimaModel} = bartmachine:bart_machine(XP, Labels, Options(1, 0, PimaBest#{num_threads => 4, target => <<"No">>})),
io:format("bartMachine CV win: k: ~p m: ~p~n", [maps:get(k, PimaBest), maps:get(num_trees, PimaBest)]).
```
<!-- end only -->
<!-- only rust -->
```rust
let y = Response::target_class(&labels, "No")?;
let is_no: Vec<f64> = labels.iter().map(|l| f64::from(l == "No")).collect();
// the Brier score as R computes it: 1 for the first class, "No", whose probability the model predicts
let brier = |p: &[f64]| bartmachine::classification_errors(&is_no, p, 0.5).map_or(f64::NAN, |e| e.brier);
let mut grid = Vec::new();
for k in [2.0] {
    for num_trees in [50, 200] {
        grid.push(GridPoint { k: Some(k), num_trees: Some(num_trees), ..GridPoint::default() });
    }
}
let cv = options.clone().seed(1).num_chains(4).k_fold_cv(&x, y.clone(), &Grid::from_points(grid.clone()), &Folds::KFolds(5))?;
let oos_error: Vec<f64> = (0..grid.len()).map(|g| brier(cv.column(g))).collect();
let best = grid[(0..grid.len()).fold(0, |b, g| if oos_error[g] < oos_error[b] { g } else { b })];
let (k, m) = (best.k.unwrap(), best.num_trees.unwrap());
let model = options.clone().k(k).num_trees(m).seed(1).num_threads(4).bart_machine(&x, y.clone())?;
println!("bartMachine CV win: k: {k} m: {m}");
```
<!-- end only -->
<!-- only go -->
```go
classes := bartmachine.ClassesOf(labels, "No")
// 1 for the first class, "No", whose probability the model predicts; the Brier score as R computes it
isNo := make([]float64, len(labels))
for i, label := range labels {
	if label == "No" {
		isNo[i] = 1
	}
}
brier := func(p []float64) float64 { return Must(bartmachine.ErrorsOfClassification(isNo, p, 0.5)).Brier }
var grid []bartmachine.GridPoint
for _, k := range []float64{2} {
	for _, numTrees := range []int{50, 200} {
		grid = append(grid, bartmachine.GridPoint{K: k, NumTrees: numTrees})
	}
}
cv := Must(bartmachine.KFoldCv(ctx, x, classes, options(1, 4), grid, bartmachine.Folds{KFolds: 5}))
oosError := make([]float64, len(grid))
bestPoint := 0
for g := range grid {
	oosError[g] = brier(cv.Col(g))
	if oosError[g] < oosError[bestPoint] {
		bestPoint = g
	}
}
k, m := grid[bestPoint].K, grid[bestPoint].NumTrees
chosen := func(o *bartmachine.Options) { o.K, o.NumTrees = k, m }
model = Must(bartmachine.BartMachine(ctx, x, classes, options(1, 0, onFourThreads, chosen)))
fmt.Printf("bartMachine CV win: k: %v m: %v\n", k, m)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 3627 -->
<!-- end only -->
<!-- only swift -->
```swift
let diabetesResponse = try Response.classes(diabetes.map { $0! }, positive: "No")
let pimaCv = try Bart.kFoldCv(xPima, diabetesResponse, options: options, grid: Grid(k: [2], numTrees: [50, 200]), kFolds: 5, run: run)
let isNo = diabetes.map { $0 == "No" ? 1.0 : 0.0 }
let brier = try pimaCv.points.indices.map { try Bart.classificationErrors(isNo, pimaCv.predictions.column($0)).brier }
let pimaOptions = pimaCv.points[brier.firstIndex(of: brier.min()!)!]
var pimaPerThread = pimaOptions
pimaPerThread.numChains = 0
let bartMachinePima = try Bart.bartMachine(xPima, diabetesResponse, options: pimaPerThread, run: run)
print("  bartMachine CV win: k: \(Report.round(pimaOptions.k!, 2)) m: \(pimaOptions.numTrees)")
```
<!-- end only -->
<!-- only php -->
```php
$diabetesResponse = Response::classes($diabetes, 'No');
$pimaCv = Bart::kFoldCv($xPima, $diabetesResponse, new Options(numChains: 4, seed: 1), ['k' => [2], 'numTrees' => [50, 200]], 5, $threads);
$isNo = array_map(static fn (string $v): float => $v === 'No' ? 1.0 : 0.0, $diabetes);
$brier = [];
foreach ($pimaCv->points as $g => $point) {
    $probabilities = $pimaCv->predictions->column($g);
    $brier[$g] = Bart::classificationErrors($isNo, $probabilities)->brier;
}
$pimaOptions = $pimaCv->points[array_search(min($brier), $brier, true)];
$bartMachinePima = Bart::bartMachine($xPima, $diabetesResponse, $pimaOptions->with(numChains: 0), $threads);
printf("  bartMachine CV win: k: %s m: %d\n", Report::round($pimaOptions->k, 2), $pimaOptions->numTrees);
```
<!-- end only -->
<!-- only csharp -->
```csharp
Response diabetesResponse = Response.Classes(diabetes.Select(v => v!), positive: "No");
var classificationGrid = new Grid { K = [2], NumTrees = [50, 200] };
CrossValidation pimaCv = Bart.KFoldCv(xPima, diabetesResponse, new BartOptions { NumChains = 4, Seed = 1 }, classificationGrid, 5, threads);
double[] isNo = diabetes.Select(v => v == "No" ? 1.0 : 0.0).ToArray();
double[] brier = Enumerable.Range(0, classificationGrid.Count)
    .Select(g => Bart.ClassificationErrors(isNo, Report.Column(pimaCv.Predictions, g)).Brier).ToArray();
int best = Array.IndexOf(brier, brier.Min());
BartOptions pimaOptions = classificationGrid.At(best, new BartOptions { Seed = 1 });
BartModel bartMachinePima = Bart.BartMachine(xPima, diabetesResponse, pimaOptions, threads);
Console.WriteLine($"  bartMachine CV win: k: {pimaOptions.K} m: {pimaOptions.NumTrees}");
```
<!-- end only -->
<!-- only java -->
```java
Response diabetesResponse = Response.classes(diabetes, "No");
Grid classificationGrid = Grid.builder().k(2).numTrees(50, 200).build();
CrossValidation pimaCv = Bart.kFoldCv(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(), classificationGrid, 5, run);
double[] isNo = Arrays.stream(diabetes).mapToDouble(v -> v.equals("No") ? 1 : 0).toArray();
double[] brier = new double[classificationGrid.size()];
for (int g = 0; g < brier.length; g++) {
    double[] probabilities = pimaCv.predictions().column(g);
    brier[g] = Bart.classificationErrors(isNo, probabilities, 0.5).brier();
}
int best = IntStream.range(0, brier.length).reduce((a, b) -> brier[b] < brier[a] ? b : a).orElseThrow();
BartOptions pimaOptions = classificationGrid.at(best, BartOptions.builder().seed(1).build());
BartModel bartMachinePima = Bart.bartMachine(xPima, diabetesResponse, pimaOptions, run);
System.out.printf("  bartMachine CV win: k: %s m: %d%n", Report.round(pimaOptions.k().getAsDouble(), 2), pimaOptions.numTrees());
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
With $k$ drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
def confusion_matrix(counts, classes=("No", "Yes")):
    # R's table, from the counts of the engine (actual x predicted, the class of the probabilities first)
    counts = np.asarray(counts, dtype=float)
    table = np.zeros((3, 3))
    table[:2, :2] = counts
    table[:2, 2] = [counts[0, 1] / counts[0].sum(), counts[1, 0] / counts[1].sum()]        # model errors: of each actual class
    table[2, :2] = [counts[1, 0] / counts[:, 0].sum(), counts[0, 1] / counts[:, 1].sum()]  # use errors: of each predicted class
    table[2, 2] = (counts[0, 1] + counts[1, 0]) / counts.sum()
    return pd.DataFrame(table, index=[f"actual {c}" for c in classes] + ["use errors"],
                        columns=[f"predicted {c}" for c in classes] + ["model errors"]).round(3)
```

```python
summary(bart_machine_cv, 3638)   # R's print(bart_machine_cv): its confusion matrix in the training data
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby javascript matlab -->
R's summary of a classification model gives the largest split $\hat{R}$ of $f(x)$ at 50 training rows and the confusion matrix of the
training data, with the error rates of the rows and of the {{go: columns. `ConfusionMatrix` makes the same table of other predictions (the out-of-fold
ones below):}} {{rust matlab: columns:}} {{erlang: columns. `Confusion` makes the same table of other predictions (the out-of-fold ones below):}}
{{ruby: columns. `confusion_matrix` and `show_table` make the same table of other predictions (the out-of-fold ones below):}} {{javascript: columns.
`confusionMatrix` makes the same table of other predictions (the out-of-fold ones below):}}
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->

<!-- end only -->
<!-- only matlab -->
```matlab
showSummary(bart_machine_cv, 3638);
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
// R's confusion matrix, from the counts of the engine (actual x predicted, "No" first): the counts, the error of each actual class (model errors)
// and of each predicted class (use errors), computed as R does
function confusionMatrix(n, classes = ["No", "Yes"]) {
  const rowTotal = (i) => n[i][0] + n[i][1], colTotal = (j) => n[0][j] + n[1][j];
  const table = [
    [n[0][0], n[0][1], n[0][1] / rowTotal(0)],
    [n[1][0], n[1][1], n[1][0] / rowTotal(1)],
    [n[1][0] / colTotal(0), n[0][1] / colTotal(1), (n[0][1] + n[1][0]) / (rowTotal(0) + rowTotal(1))],
  ];
  const head = `${"".padEnd(12)}${classes.map((c) => `predicted ${c}`.padStart(15)).join("")}${"model errors".padStart(14)}`;
  const names = [...classes.map((c) => `actual ${c}`), "use errors"];
  return { table, text: [head, ...table.map((r, i) => names[i].padEnd(12) + r.map((v, j) => v.toFixed(3).padStart(j < 2 ? 15 : 14)).join(""))].join("\n") };
}
```

```js
summary(bartMachineCv, 3638); // R's print(bart_machine_cv): its confusion matrix in the training data
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
Confusion = fun(P, Rule) ->
    %% the counts of the engine, as R's k_fold_cv
    {ok, #{counts := [[A0, B0], [C0, D0]]}} = bartmachine:classification_errors([case L of <<"No">> -> 1.0; _ -> 0.0 end || L <- Labels], P, Rule),
    [A, B, C, D] = [float(V) || V <- [A0, B0, C0, D0]],
    F = fun(V) -> string:pad(Fixed(V, 3), 13, leading) end,
    io_lib:format("           predicted No predicted Yes model errors~n"
                  "actual No  ~s  ~s  ~s~nactual Yes ~s  ~s  ~s~nuse errors ~s  ~s  ~s~n",
                  [F(A), F(B), F(B / (A + B)), F(C), F(D), F(C / (C + D)), F(C / (A + C)), F(B / (B + D)), F((B + C) / (A + B + C + D))])
end,
ok = bartmachine:print(PimaModel).
```
<!-- end only -->
<!-- only java csharp php swift -->
({{cross_validation_errors}} is the error that chooses the best point: for classification the Brier score by default, as in R, or what R's `loss_function` names. Here the Brier score and the log loss are computed from the out-of-fold probabilities.)
<!-- end only -->
<!-- only rust -->
```rust
println!("{}", model.summary()?);
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
// ConfusionMatrix writes the counts of the engine (as R's k_fold_cv), "No" being the first class, whose probability the model predicts.
func ConfusionMatrix(p []float64, labels []string, rule float64) string {
	isNo := make([]float64, len(labels))
	for i, label := range labels {
		if label == "No" {
			isNo[i] = 1
		}
	}
	counts := Must(bartmachine.ErrorsOfClassification(isNo, p, rule)).Counts
	var m [2][2]float64
	for i := range 2 {
		for j := range 2 {
			m[i][j] = float64(counts[i][j])
		}
	}
	return fmt.Sprintf("           predicted No predicted Yes model errors\n"+
		"actual No  %13.3f  %13.3f  %13.3f\nactual Yes %13.3f  %13.3f  %13.3f\nuse errors %13.3f  %13.3f  %13.3f",
		m[0][0], m[0][1], m[0][1]/(m[0][0]+m[0][1]),
		m[1][0], m[1][1], m[1][0]/(m[1][0]+m[1][1]),
		m[1][0]/(m[0][0]+m[1][0]), m[0][1]/(m[0][1]+m[1][1]), (m[0][1]+m[1][0])/(m[0][0]+m[0][1]+m[1][0]+m[1][1]))
}
```
<!-- end only -->
<!-- only go java csharp php ruby javascript swift matlab -->

<!-- end only -->
<!-- only java csharp php swift stata -->
R's summary of a classification model gives the largest split $\hat{R}$ of $f(x)$ at 50 training rows and the confusion matrix of the
training data, with the error rates of the rows and of the columns. {{java swift: `Report.confusion`}} {{csharp: `Report.Confusion`}} {{php: `Report::confusion`, above,}} {{stata: `bart_predict_for_test_data`}} makes the same {{java csharp php swift: table}} {{stata: counts}} of other predictions
(the out-of-fold ones below):

<!-- end only -->
<!-- only stata -->
```stata
estimates restore pima
bart_machine
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(Must(model.Summary()))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 3638 -->
<!-- end only -->
<!-- only swift -->
```swift
print(try bartMachinePima.summary(), terminator: "")
```
<!-- end only -->
<!-- only php -->
```php
echo $bartMachinePima->summary();
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.Write(bartMachinePima.Summary());
```
<!-- end only -->
<!-- only java -->
```java
System.out.print(bartMachinePima.summary());
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only python -->
R's summary of a classification model gives the largest split $\hat{R}$ of $f(x)$ at 50 training rows and the confusion matrix of the
training data, with the error rates of the rows and of the columns. `confusion_matrix` (above) makes the same table of other predictions (the
out-of-fold ones below). The out-of-fold Brier score of each grid point, from the lowest:
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift python -->

<!-- end only -->
<!-- only python -->
```python
check(3667, table=cv_stats[["k", "num_trees", "oos_error"]].to_numpy())
cv_stats[["k", "num_trees", "oos_error"]].round(4)
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab -->
The out-of-fold Brier score of each grid point, from the lowest:

<!-- end only -->
<!-- only matlab -->
```matlab
fprintf('k = %.1f, m = %3d: %.4f\n', cvStats');
check(3667, 'table', reshape(cvStats', 1, []));
```

<!-- end only -->
<!-- only javascript -->
```js
check(3667, { table: classification.cvStats.flatMap((s) => [s.k, s.numTrees, s.oosError]) });
console.log(classification.cvStats.map((s) => ({ k: s.k, numTrees: s.numTrees, oosError: round(s.oosError, 4) })));
```
<!-- end only -->
<!-- only ruby -->
```ruby
check(3667, table: cv_stats.map { |s| [s[:k], s[:num_trees], s[:oos_error]] })
cv_stats.each { |s| puts format("k %3.1f  num_trees %3d  oos_error %.4f", s[:k], s[:num_trees], s[:oos_error]) }
```
<!-- end only -->
<!-- only erlang -->
```erlang
[io:format("~s ~b ~s~n", [Show(K), M, Fixed(E, 4)]) || {E, #{k := K, num_trees := M}} <- lists:keysort(1, lists:zip(PimaErrors, PimaGrid))].
```
<!-- end only -->
<!-- only rust -->
```rust
let mut order: Vec<usize> = (0..grid.len()).collect();
order.sort_by(|&a, &b| oos_error[a].total_cmp(&oos_error[b]));
for g in order {
    println!("{} {} {:.4}", grid[g].k.unwrap(), grid[g].num_trees.unwrap(), oos_error[g]);
}
```
<!-- end only -->
<!-- only go -->
```go
order := Seq(0, len(grid))
slices.SortStableFunc(order, func(a, b int) int { return cmp.Compare(oosError[a], oosError[b]) })
for _, g := range order {
	fmt.Printf("%v %d %.4f\n", grid[g].K, grid[g].NumTrees, oosError[g])
}
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab -->
<!-- R: 3667 -->
<!-- end only -->
<!-- only swift -->
```swift
print("  k num_trees oos_error")
for g in brier.indices.sorted(by: { brier[$0] < brier[$1] }) {
    print("\(Report.round(pimaCv.points[g].k!, 1)) \(pimaCv.points[g].numTrees) \(Report.round(brier[g], 4))")
}
```
<!-- end only -->
<!-- only php -->
```php
echo "  k num_trees oos_error\n";
asort($brier);
foreach ($brier as $g => $score) {
    echo Report::round($pimaCv->points[$g]->k, 1), ' ', $pimaCv->points[$g]->numTrees, ' ', Report::round($score, 4), "\n";
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine("  k num_trees oos_error");
foreach (int g in Enumerable.Range(0, brier.Length).OrderBy(g => brier[g]))
{
    BartOptions point = classificationGrid.At(g, new BartOptions());
    Console.WriteLine($"{point.K:F1} {point.NumTrees} {Report.Round(brier[g], 4)}");
}
```
<!-- end only -->
<!-- only java -->
```java
System.out.println("  k num_trees oos_error");
IntStream.range(0, brier.length).boxed().sorted(Comparator.comparingDouble(g -> brier[g])).forEach(g -> System.out.printf("%s %d %s%n",
        Report.round(classificationGrid.at(g, BartOptions.defaults()).k().getAsDouble(), 1), classificationGrid.at(g, BartOptions.defaults()).numTrees(),
        Report.round(brier[g], 4)));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab -->

<!-- end only -->
<!-- only csharp -->
<!-- output -->
<!-- end only -->
<!-- only java php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
With $k$ drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.
<!-- end only -->
<!-- only python matlab -->
With $k$ drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little. A {{matlab: numeric}} response
{{python: of the numbers 0 and 1}} is a regression unless {{classification_true}} is given; {{python: texts, booleans}} {{matlab: cellstr, string,
categorical}} and {{python: categoricals with two values}} {{matlab: logical responses}} are classes.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
<!-- only matlab -->
The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes" (`'ProbRuleClass'` of `predictClass`, R's `prob_rule_class`). As R's vignette, we do so with a model of the default settings
(`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the threshold does not change the model, only its labels:
<!-- end only -->
<!-- only ruby javascript -->
A response of the numbers 0 and 1 is a regression unless `classification: true` is given; {{ruby: Strings, Symbols}} {{javascript: strings}} and
booleans {{ruby: with two values}} are classes.
<!-- end only -->
<!-- only ruby javascript matlab -->

<!-- end only -->
<!-- only matlab -->
```matlab
bart_machine_07 = bartmachine.bartMachine(X, y, 'PositiveClass', 'No', 'Seed', 1, 'NumThreads', 4);
showSummary(bart_machine_07, 3707, 0.7);
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python stata -->
The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more {{go rust java csharp php erlang ruby javascript swift stata: "Yes".}} {{python: "Yes" (R's `prob_rule_class`, the argument `prob_rule_class`
of `predict_class` and `summary`).}} As R's vignette, we do so with a model of the default settings
(`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the threshold does not change the model, only its {{go rust erlang python: labels:}} {{java
csharp php ruby javascript swift: labels.}} {{stata: labels (`prob_rule_class(0.7)`):}}
<!-- end only -->
<!-- only java csharp -->
The threshold (R's `prob_rule_class`) is the argument `probRuleClass` of {{classify}} (and of {{java: the summary),}} {{csharp: `Summary`),}} not a setting
of the model:
<!-- end only -->
<!-- only php ruby swift -->
The threshold (R's `prob_rule_class`) is the argument {{prob_rule}} of {{php: `predictClass` and of `summary()`:}} {{ruby: `predict_class`:}} {{swift: `predictClass` and of `summary`:}}
<!-- end only -->
<!-- only javascript -->
The threshold (R's `prob_rule_class`) is the option `probRuleClass` of `predictClass`:
<!-- end only -->
<!-- only go rust java csharp erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
bart_machine diabetes npreg glu bp skin bmi ped age, classification positive(1) seed(1) threads(4) name(pima07) nolog
estimates store pima07
bart_machine, prob_rule_class(0.7)
```
<!-- end only -->
<!-- only python -->
```python
bart_machine_07 = bm.bart_machine(X, y, positive_class="No", seed=1, num_threads=4)
summary(bart_machine_07, 3707, prob_rule_class=0.7)
```
<!-- end only -->
<!-- only javascript -->
```js
const bartMachine07 = await bm.bartMachine(X, y, { positiveClass: "No", seed: 1, numThreads: 4 });
summary(bartMachine07, 3707, 0.7);
```
<!-- end only -->
<!-- only ruby -->
```ruby
bart_machine_07 = BartMachine.bart_machine(x, y, positive_class: "No", seed: 1, num_threads: 4)
summary(bart_machine_07, 3707, prob_rule_class: 0.7)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, DefaultModel} = bartmachine:bart_machine(XP, Labels, Options(1, 0, #{num_threads => 4, target => <<"No">>})),
{ok, DefaultSummary} = bartmachine:summary(DefaultModel, #{prob_rule_class => 0.7}),
io:format("~ts", [DefaultSummary]).
```
<!-- end only -->
<!-- only rust -->
```rust
let default_model = options.clone().seed(1).num_threads(4).bart_machine(&x, y.clone())?;
println!("{}", default_model.summary_with(default_model.classes(), 0.7)?);
```
<!-- end only -->
<!-- only go -->
```go
defaultModel := Must(bartmachine.BartMachine(ctx, x, classes, options(1, 0, onFourThreads)))
other, target, _ := defaultModel.Classes()
fmt.Println(Must(defaultModel.SummaryWith([]string{other, target}, 0.7)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 3707 -->
<!-- end only -->
<!-- only swift -->
```swift
let bartMachinePimaDefault = try Bart.bartMachine(xPima, diabetesResponse, options: perThread, run: run)
print(try bartMachinePimaDefault.summary(probRuleClass: 0.7), terminator: "")
```
<!-- end only -->
<!-- only php -->
```php
$bartMachinePimaDefault = Bart::bartMachine($xPima, $diabetesResponse, new Options(seed: 1), $threads);
echo $bartMachinePimaDefault->summary(probRuleClass: 0.7);
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartModel bartMachinePimaDefault = Bart.BartMachine(xPima, diabetesResponse, new BartOptions { Seed = 1 }, threads);
Console.Write(bartMachinePimaDefault.Summary(probRuleClass: 0.7));
```
<!-- end only -->
<!-- only java -->
```java
BartModel bartMachinePimaDefault = Bart.bartMachine(xPima, diabetesResponse, BartOptions.builder().seed(1).build(), run);
System.out.print(bartMachinePimaDefault.summary(null, 0.7));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
This lowers the error for "Yes" to {{go rust java csharp erlang ruby javascript python matlab stata: 11%,}} {{php swift: 11.0%,}} at the expense of
more errors for "No". The threshold can itself be cross-validated, on a loss that suits the problem. Out-of-sample statistics, from 10-fold
cross-validation:

<!-- only stata -->
```stata
estimates restore pima07
k_fold_cv, k_folds(10) loss_function(brier) num_chains(4) generate(oofp) nolog
bart_predict_for_test_data diabetes oofp1, classification positive(1)
matrix list r(counts)
```
<!-- end only -->
<!-- only matlab -->
```matlab
cv = bartmachine.kFoldCv(X, y, struct(), 'KFolds', 10, 'Seed', 1, 'NumChains', 4, 'PositiveClass', 'No');
pNo = cv.Predictions(:, 1);
oos = bartmachine.classificationErrors(strcmp(y, 'No'), pNo);   % the counts, Brier score and log loss, by the engine as R's
confusion = confusionTable(oos.counts, {'No', 'Yes'});
brier = oos.brier_score;
logLoss = oos.log_loss;
fprintf('\nbrier_score %.7f, log_loss %.7f\n', brier, logLoss);
check(3739, 'table', reshape(confusion', 1, [])); check(3749, 'brier_score', brier); check(3749, 'log_loss', logLoss);
```

<!-- end only -->
<!-- only python -->
```python
cv = bm.k_fold_cv(X, y, k_folds=10, seed=1, num_chains=4, positive_class="No")
p_no = cv.predictions[:, 0]
oos = bm.classification_errors(y == "No", p_no)   # the counts, Brier score and log loss, by the engine as R's
print(confusion_matrix(oos["counts"]))
check(3739, table=confusion_matrix(oos["counts"]).to_numpy())
check(3749, brier_score=oos["brier_score"], log_loss=oos["log_loss"])
{"brier_score": round(oos["brier_score"], 7), "log_loss": round(oos["log_loss"], 7)}
```
<!-- end only -->
<!-- only javascript -->
```js
cv = await bm.kFoldCv(X, y, {}, { kFolds: 10, seed: 1, numChains: 4, positiveClass: "No" });
const pNo = Array.from(cv.predictions.column(0));
const oosErrors = bm.classificationErrors(y.map((v) => v === "No"), pNo); // the counts, Brier score and log loss, by the engine as R's
const oosTable = confusionMatrix(oosErrors.counts);
check(3739, { table: oosTable.table.flat() });
console.log(oosTable.text);
const { brier_score: brierScore, log_loss: logLoss } = oosErrors;
check(3749, { brier_score: brierScore, log_loss: logLoss });
console.log({ brierScore: round(brierScore, 7), logLoss: round(logLoss, 7) });
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{predictions := [OOS]}} = bartmachine:k_fold_cv(XP, Labels, Options(1, 4, #{target => <<"No">>, k_folds => 10})),
{ok, #{brier := OOSBrier, log_loss := LogLoss}} = bartmachine:classification_errors(IsNo, OOS, 0.5),   % as R's k_fold_cv computes them
io:format("~s~nbrier_score ~s~nlog_loss ~s~n", [Confusion(OOS, 0.5), Show(R7(OOSBrier)), Show(R7(LogLoss))]).
```
<!-- end only -->
<!-- only java csharp php swift python stata -->
<!-- R: 3739 -->
<!-- end only -->
<!-- only swift -->
```swift
let pimaTenFold = try Bart.kFoldCv(xPima, diabetesResponse, options: options, grid: Grid(k: [2]), kFolds: 10, run: run)
let oosProbabilities = pimaTenFold.predictions.column(0)
try Report.confusion(diabetes, oosProbabilities, 0.5, ["No", "Yes"])
```
<!-- end only -->
<!-- only php -->
```php
$pimaTenFold = Bart::kFoldCv($xPima, $diabetesResponse, new Options(numChains: 4, seed: 1), ['k' => [2]], 10, $threads);
$oosProbabilities = $pimaTenFold->predictions->column(0);
Report::confusion($diabetes, $oosProbabilities, 0.5, ['No', 'Yes']);
```
<!-- end only -->
<!-- only csharp -->
```csharp
CrossValidation pimaTenFold = Bart.KFoldCv(xPima, diabetesResponse, new BartOptions { NumChains = 4, Seed = 1 }, new Grid { K = [2] }, 10, threads);
double[] oosProbabilities = Report.Column(pimaTenFold.Predictions, 0);
Report.Confusion(diabetes, oosProbabilities, 0.5, ["No", "Yes"]);
```
<!-- end only -->
<!-- only java -->
```java
CrossValidation pimaTenFold = Bart.kFoldCv(xPima, diabetesResponse, BartOptions.builder().numChains(4).seed(1).build(),
        Grid.builder().k(2).build(), 10, run);
double[] oosProbabilities = pimaTenFold.predictions().column(0);
Report.confusion(diabetes, oosProbabilities, 0.5, List.of("No", "Yes"));
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
// the counts of the engine (as R's k_fold_cv), "No" being the first class, whose probability the model predicts
fn confusion_matrix(p: &[f64], labels: &[String], rule: f64) -> String {
    let is_no: Vec<f64> = labels.iter().map(|l| f64::from(l == "No")).collect();
    let c = bartmachine::classification_errors(&is_no, p, rule).unwrap().counts;
    let m = c.map(|row| row.map(f64::from));
    format!(
        "           predicted No predicted Yes model errors\n\
         actual No  {:13.3}  {:13.3}  {:13.3}\n\
         actual Yes {:13.3}  {:13.3}  {:13.3}\n\
         use errors {:13.3}  {:13.3}  {:13.3}",
        m[0][0], m[0][1], m[0][1] / (m[0][0] + m[0][1]),
        m[1][0], m[1][1], m[1][0] / (m[1][0] + m[1][1]),
        m[1][0] / (m[0][0] + m[1][0]), m[0][1] / (m[0][1] + m[1][1]), (m[0][1] + m[1][0]) / (m[0][0] + m[0][1] + m[1][0] + m[1][1]),
    )
}
```

```rust
let oos = options.clone().seed(1).num_chains(4).k_fold_cv(&x, y.clone(), &Grid::new(), &Folds::KFolds(10))?;
let oos = oos.column(0);
let errors = bartmachine::classification_errors(&is_no, oos, 0.5)?; // as R's k_fold_cv computes them
println!("{}\n", confusion_matrix(oos, &labels, 0.5));
println!("brier_score {}\nlog_loss {}", r7(errors.brier), r7(errors.log_loss));
```
<!-- end only -->
<!-- only go -->
```go
oos := Must(bartmachine.KFoldCv(ctx, x, classes, options(1, 4), nil, bartmachine.Folds{KFolds: 10})).Col(0)
oosErrors := Must(bartmachine.ErrorsOfClassification(isNo, oos, 0.5)) // as R's k_fold_cv computes them
fmt.Println(ConfusionMatrix(oos, labels, 0.5))
fmt.Printf("\nbrier_score %v\nlog_loss %v\n", R7(oosErrors.Brier), R7(oosErrors.LogLoss))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang matlab -->
<!-- R: 3739 3749 -->
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
display "brier_score = " %9.7f r(brier_score)
display "log_loss = " %9.7f r(log_loss)
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only java csharp php swift stata -->
<!-- R: 3749 -->
<!-- end only -->
<!-- only swift -->
```swift
let oosErrors = try Bart.classificationErrors(isNo, oosProbabilities)
print("brier_score \(Report.signif(oosErrors.brier, 7))\nlog_loss \(Report.signif(oosErrors.logLoss, 7))")
```
<!-- end only -->
<!-- only php -->
```php
$oosErrors = Bart::classificationErrors($isNo, $oosProbabilities);
echo 'brier_score ', Report::signif($oosErrors->brier, 7), "\nlog_loss ", Report::signif($oosErrors->logLoss, 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
ClassificationErrors oosErrors = Bart.ClassificationErrors(isNo, oosProbabilities);
Console.WriteLine($"brier_score {Report.Signif(oosErrors.Brier, 7)}\nlog_loss {Report.Signif(oosErrors.LogLoss, 7)}");
```
<!-- end only -->
<!-- only java -->
```java
ClassificationErrors oosErrors = Bart.classificationErrors(isNo, oosProbabilities, 0.5);
System.out.println("brier_score " + Report.signif(oosErrors.brier(), 7) + "\nlog_loss " + Report.signif(oosErrors.logLoss(), 7));
```
<!-- end only -->
<!-- only stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
Probabilities of "No" and class labels:

<!-- only stata -->
```stata
estimates restore pima
predict pr in 1/2
predict c in 1/2, class
label values c diabetes
list pr c in 1/2
```
<!-- end only -->
<!-- only matlab -->
```matlab
prob = predict(bart_machine_cv, rowsOf(X, 1:2));
labels = predictClass(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', prob);
fprintf('%s %s\n', labels{:});
check(3770, 'prob', prob); check(3776, 'labels', labels);
```
<!-- end only -->
<!-- only python -->
```python
print(bart_machine_cv.predict(X.iloc[:2]).round(3))
print(bart_machine_cv.predict_class(X.iloc[:2]))
check(3770, prob=bart_machine_cv.predict(X.iloc[:2]))
check(3776, labels=list(bart_machine_cv.predict_class(X.iloc[:2])))
```
<!-- end only -->
<!-- only javascript -->
```js
const first2 = rows(X, [0, 1]);
const prob = await bartMachineCv.predict(first2), labels = await bartMachineCv.predictClass(first2);
check(3770, { prob });
check(3776, { labels });
console.log(round(prob, 3), labels);
```
<!-- end only -->
<!-- only ruby -->
```ruby
first2 = rows(x, 0...2)
prob = bart_machine_cv.predict(first2, num_threads: THREADS)
labels = bart_machine_cv.predict_class(first2, num_threads: THREADS)
check(3770, prob: prob)
check(3776, labels: labels)
p prob.map { |v| v.round(3) }
p labels
```
<!-- end only -->
<!-- only erlang -->
```erlang
FirstTwo = Rows([1, 2], XP),
{ok, PFirstTwo} = bartmachine:predict(PimaModel, FirstTwo),
io:format("~s~n", [lists:join(" ", [Fixed(P, 3) || P <- PFirstTwo])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let first_two = pima.rows(&[0, 1]).without(&["type"]).table()?;
let p: Vec<String> = model.predict(&first_two)?.iter().map(|p| format!("{p:.3}")).collect();
println!("{}", p.join(" "));
```
<!-- end only -->
<!-- only go -->
```go
firstTwo := pima.Rows([]int{0, 1}).Without("type").Table()
var probabilitiesOfNo []string
for _, p := range Must(model.Predict(ctx, firstTwo)) {
	probabilitiesOfNo = append(probabilitiesOfNo, strconv.FormatFloat(p, 'f', 3, 64))
}
fmt.Println(strings.Join(probabilitiesOfNo, " "))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
<!-- R: 3770 -->
<!-- end only -->
<!-- only swift -->
```swift
let firstTwo = try pima.without("type").rows([0, 1]).table()
print(try bartMachinePima.predict(firstTwo).map { Report.round($0, 3) }.joined(separator: " "))
```
<!-- end only -->
<!-- only php -->
```php
$firstTwo = $pima->without('type')->selectRows([0, 1])->table();
echo implode(' ', array_map(static fn (float $v): string => Report::round($v, 3), $bartMachinePima->predict($firstTwo))), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartData firstTwo = pima.Without("type").SelectRows(0, 1).Table();
Console.WriteLine(string.Join(" ", bartMachinePima.Predict(firstTwo).Select(v => Report.Round(v, 3))));
```
<!-- end only -->
<!-- only java -->
```java
DataTable firstTwo = pima.without("type").rows(0, 2).table();
System.out.println(Arrays.stream(bartMachinePima.predict(firstTwo)).mapToObj(v -> Report.round(v, 3)).collect(Collectors.joining(" ")));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only matlab -->
<!-- R: 3770 3776 -->
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, ClassesFirstTwo} = bartmachine:predict_class(PimaModel, FirstTwo),
io:format("~p~n", [ClassesFirstTwo]).
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only rust -->
```rust
println!("{:?}", model.predict_class(&first_two, 0.5)?);
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(Must(model.PredictClass(ctx, firstTwo, 0.5)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift matlab -->

<!-- end only -->
<!-- only matlab stata -->
In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-$R^2$, and the $p$ value is the
share of samples, again counting the model itself, with a *lower or equal* error. For `age`:
<!-- end only -->
<!-- only swift -->
```swift
print(try bartMachinePima.predictClass(firstTwo, probRuleClass: 0.5).joined(separator: " "))
```
<!-- end only -->
<!-- only php -->
```php
echo implode(' ', $bartMachinePima->predictClass($firstTwo, 0.5)), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine(string.Join(" ", bartMachinePima.PredictClass(firstTwo, 0.5)));
```
<!-- end only -->
<!-- only java -->
```java
System.out.println(String.join(" ", bartMachinePima.predictClass(firstTwo, 0.5)));
```
<!-- end only -->
<!-- only matlab stata -->

<!-- end only -->
<!-- only stata -->
```stata
cov_importance_test age, nolog
bartmachine_graph cov_importance_test
```
<!-- end only -->
<!-- only matlab -->
```matlab
ageTest = bartmachine.covImportanceTest(X, y, 'Covariates', 'age', 'PositiveClass', 'No', 'K', best.K, 'NumTrees', best.NumTrees, 'Seed', 1, ...
    'NumChains', 4);
fprintf('p = %.3f\n', ageTest.PValue);
check(3799, 'pval', ageTest.PValue);
bartmachine.plot(ageTest);
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift matlab -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python -->
In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-$R^2$, and the $p$ value is the
share of samples, again counting the model itself, with a *lower or equal* error. For `age`:

<!-- end only -->
<!-- only python -->
```python
age_test = bm.cov_importance_test(X, y, "age", positive_class="No", **best, seed=1, num_chains=4)
print(round(age_test.p_value, 3))
check(3799, pval=age_test.p_value)
age_test.plot();
```
<!-- end only -->
<!-- only javascript -->
```js
const ageTest = await bm.covImportanceTest(X, y, { covariates: "age", positiveClass: "No", ...classification.best, seed: 1, numChains: 4 });
check(3799, { pval: ageTest.pValue });
console.log(round(ageTest.pValue, 3));
await ageTest.figure().save("images/permutation_test_age.png", { width: 600, height: 450 });
```
<!-- end only -->
<!-- only ruby -->
```ruby
age_test = BartMachine.cov_importance_test(x, y, "age", positive_class: "No", **best, seed: 1, num_chains: 4, num_threads: THREADS)
check(3799, pval: age_test.p_value)
p age_test.p_value.round(3)
picture(age_test.figure(title: "age"), "permutation_test_age", width: 700, height: 500)
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Age} = bartmachine:cov_importance_test(XP, Labels, Options(1, 4, PimaBest#{target => <<"No">>, covariates => [<<"age">>], num_permutations => 100})),
io:format("p_val =  ~s~n", [Show(R7(maps:get(p_value, Age)))]),
Save("cov_test_age.png", bartmachine:plot_cov_importance_test(Age, #{num_rows => length(Labels), classification => true,
                                                                  title => <<"bartMachine test for importance of covariate(s): age">>}), 800, 600).
```
<!-- end only -->
<!-- only rust -->
```rust
let age = options.clone().k(k).num_trees(m).seed(1).num_chains(4).cov_importance_test(&x, y.clone(), &["age"], 100, None)?;
println!("p_val =  {}", r7(age.p_value));
let figure = plot::cov_importance_test(&age, true, labels.len(), "bartMachine test for importance of covariate(s): age")?;
std::fs::write("cov_test_age.png", figure.png(800, 600, 1.0)?)?;
```
<!-- end only -->
<!-- only go -->
```go
age := Must(bartmachine.CovImportanceTest(ctx, x, classes, options(1, 4, chosen), []string{"age"}, 100, 0))
fmt.Println("p_val = ", R7(age.PValue))
figure, err = age.Plot(true, len(labels), "bartMachine test for importance of covariate(s): age")
SavePNG("cov_test_age.png", figure, err, 800, 600)
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 3799 -->
<!-- end only -->
<!-- only swift -->
```swift
let ageTest = try Bart.covImportanceTest(xPima, diabetesResponse, options: pimaOptions, covariates: ["age"], numPermutations: 100, run: run)
print("p = \(Report.signif(ageTest.pValue, 7))")
try Report.save(try Plots.covImportanceTest(ageTest, classification: true, rowCount: xPima.rowCount, title: "bartMachine test for importance of age"),
                "cov_test_age.png", 600, 450)
```
<!-- end only -->
<!-- only php -->
```php
$ageTest = Bart::covImportanceTest($xPima, $diabetesResponse, $pimaOptions, ['age'], 100, $threads);
echo 'p = ', Report::signif($ageTest->pValue, 7), "\n";
Plots::covImportanceTest($ageTest, true, $xPima->rows, 'bartMachine test for importance of age')->savePng("$figures/cov_test_age.png", 600, 450);
```
<!-- end only -->
<!-- only csharp -->
```csharp
PermutationTestResult ageTest = Bart.CovImportanceTest(xPima, diabetesResponse, pimaOptions, ["age"], 100, threads);
Console.WriteLine($"p = {Report.Signif(ageTest.PValue, 7)}");
Plots.CovImportanceTest(ageTest, true, xPima.Rows, "bartMachine test for importance of age").SavePng(Path.Combine(figures, "cov_test_age.png"), 600, 450);
```
<!-- end only -->
<!-- only java -->
```java
PermutationTest ageTest = Bart.covImportanceTest(xPima, diabetesResponse, pimaOptions, List.of("age"), 100, run);
System.out.println("p = " + Report.signif(ageTest.pValue(), 7));
Plots.covImportanceTest(ageTest, true, xPima.rows(), "bartMachine test for importance of age").savePng(figures.resolve("cov_test_age.png"), 600, 450);
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only javascript -->
![age](images/permutation_test_age.png)
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only go rust erlang ruby -->
![The test of {{go rust erlang: age](vignette/cov_test_age.png)}} {{ruby: age](images/vignette_permutation_test_age.png)}}
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->

<!-- end only -->
<!-- only ruby -->
R compares the errors after rounding them to three decimals, the gem without rounding; they agree here.
<!-- end only -->
<!-- only java csharp php swift -->
![Test of {{java csharp php: age](vignette-figures/cov_test_age.png)}} {{swift: age](cov_test_age.png)}}
<!-- end only -->
<!-- only java csharp php ruby swift -->

<!-- end only -->
Its effect, controlling for the other predictors, is not significant at the 5% level ($p = 8/101 \approx 0.079$): 7 of the 100 null samples, built
without the information in `age`, classify at least as well as the model. {{javascript python: (R compares the errors after rounding them to three
decimals, the {{lang}} package without rounding; they agree here.)}} {{matlab: (R compares the errors after rounding them to three decimals, the
toolbox without rounding; they agree here.)}} Partial dependence is on the probit scale of the probability of "No", which falls with glucose roughly
linearly:

<!-- only stata -->
```stata
pd_plot glu
```
<!-- end only -->
<!-- only matlab -->
```matlab
pdPlot(bart_machine_cv, X, 'glu', unique(quantile7(X.glu, levels)));
```
<!-- end only -->
<!-- only python -->
```python
values = np.unique(np.quantile(X["glu"], bm.plots.PD_QUANTILES))
bart_machine_cv.pd_plot(X, "glu", values);
```
<!-- end only -->
<!-- only python stata -->
<!-- R: 3821 -->
<!-- end only -->
<!-- only swift -->
```swift
let gluAt = Report.quantiles(pima.numbers("glu"), levels)
try Report.save(try bartMachinePima.pdPlot(xPima, j: "glu", values: gluAt).figure!, "pd_glu.png", 600, 450)
```
<!-- end only -->
<!-- only javascript -->
```js
const glucose = [...new Set(bm.plots.PD_QUANTILES.map((p) => quantile(X.glu, p)))];
await (await bartMachineCv.pdPlot(X, "glu", glucose)).figure.save("images/pd_glu.png", { width: 600, height: 450 });
```
<!-- end only -->
<!-- only ruby -->
```ruby
values = BartMachine::Plots::PD_QUANTILES.map { |p| quantile(x["glu"], p) }.uniq
picture(bart_machine_cv.pd_plot(x, "glu", values, num_threads: THREADS).figure, "pd_glu", width: 700, height: 500)
```
<!-- end only -->
<!-- only erlang -->
```erlang
Save("pd_glu.png", PDPlot(PimaModel, XP, <<"glu">>), 800, 600).
```
<!-- end only -->
<!-- only php -->
```php
$gluAt = Report::quantiles($pima->numbers('glu'), $levels);
$bartMachinePima->pdPlot($xPima, 'glu', $gluAt)->figure->savePng("$figures/pd_glu.png", 600, 450);
```
<!-- end only -->
<!-- only csharp -->
```csharp
double[] gluAt = Report.Quantiles(pima.Numbers("glu"), levels);
bartMachinePima.PdPlot(xPima, "glu", gluAt).Figure!.SavePng(Path.Combine(figures, "pd_glu.png"), 600, 450);
```
<!-- end only -->
<!-- only java -->
```java
double[] gluAt = Quantiles.of(pima.numbers("glu"), levels);
bartMachinePima.pdPlot(xPima, "glu", gluAt).figure().savePng(figures.resolve("pd_glu.png"), 600, 450);
```
<!-- end only -->
<!-- only rust -->
```rust
std::fs::write("pd_glu.png", pd_plot(&model, &x, &pima.numbers("glu"), "glu")?)?;
```
<!-- end only -->
<!-- only go -->
```go
figure, err = PDPlot(ctx, model, x, pima.Column("glu").Numbers, "glu")
SavePNG("pd_glu.png", figure, err, 800, 600)
```
<!-- end only -->

<!-- only javascript -->
![glu](images/pd_glu.png)
<!-- end only -->
<!-- only go rust erlang -->
![Partial dependence of glu](vignette/pd_glu.png)
<!-- end only -->
<!-- only java csharp php -->
![Partial dependence on glucose](vignette-figures/pd_glu.png)
<!-- end only -->
<!-- only ruby -->
![Partial dependence on glu](images/vignette_pd_glu.png)
<!-- end only -->
<!-- only swift -->
![Partial dependence on glucose](pd_glu.png)
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->

<!-- end only -->
Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

<!-- only stata -->
```stata
predict lo hi in 1/2, credible
list lo hi in 1/2
```
<!-- end only -->
<!-- only matlab -->
```matlab
ci = calcCredibleIntervals(bart_machine_cv, rowsOf(X, 1:2));
fprintf('%.3f %.3f\n', ci');
check(3847, 'ci', ci');
```

<!-- end only -->
<!-- only python -->
```python
check(3847, ci=bart_machine_cv.calc_credible_intervals(X.iloc[:2]))
bart_machine_cv.calc_credible_intervals(X.iloc[:2]).round(3)
```
<!-- end only -->
<!-- only javascript -->
```js
const ciPima = await bartMachineCv.calcCredibleIntervals(first2);
check(3847, { ci: [...ciPima.row(0), ...ciPima.row(1)] });
console.log(ciPima.toArrays().map((r) => round(r, 3)));
```
<!-- end only -->
<!-- only ruby -->
```ruby
ci = bart_machine_cv.calc_credible_intervals(first2, num_threads: THREADS)
check(3847, ci: ci)
p ci.map { |row| row.map { |v| v.round(3) } }
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, CIFirstTwo} = bartmachine:calc_credible_intervals(PimaModel, FirstTwo),
io:format("~s~n", [Ends(CIFirstTwo, 3)]).
```
<!-- end only -->
<!-- only rust -->
```rust
println!("{}", ends(&model.calc_credible_intervals(&first_two, 0.95)?, 3));
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(Ends(Must(model.CalcCredibleIntervals(ctx, firstTwo, 0.95)), 3))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 3847 -->
<!-- end only -->
<!-- only swift -->
```swift
let pimaIntervals = try bartMachinePima.calcCredibleIntervals(firstTwo, confLevel: 0.95)
print("ci_lower ci_upper")
for i in 0..<2 {
    print("\(Report.round(pimaIntervals.lower[i], 3)) \(Report.round(pimaIntervals.upper[i], 3))")
}
```
<!-- end only -->
<!-- only php -->
```php
$pimaIntervals = $bartMachinePima->calcCredibleIntervals($firstTwo, 0.95);
echo "ci_lower ci_upper\n";
foreach ([0, 1] as $i) {
    echo Report::round($pimaIntervals->lower[$i], 3), ' ', Report::round($pimaIntervals->upper[$i], 3), "\n";
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Intervals pimaIntervals = bartMachinePima.CalcCredibleIntervals(firstTwo, 0.95);
Console.WriteLine("ci_lower ci_upper");
for (int i = 0; i < 2; i++)
{
    Console.WriteLine($"{Report.Round(pimaIntervals.Lower[i], 3)} {Report.Round(pimaIntervals.Upper[i], 3)}");
}
```
<!-- end only -->
<!-- only java -->
```java
Intervals pimaIntervals = bartMachinePima.calcCredibleIntervals(firstTwo, 0.95);
System.out.println("ci_lower ci_upper");
for (int i = 0; i < 2; i++) {
    System.out.println(Report.round(pimaIntervals.lower()[i], 3) + " " + Report.round(pimaIntervals.upper()[i], 3));
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
{{posterior}} returns the draws of the probabilities.

<!-- end only -->
Whether the probabilities mean what they say is checked by {{check_calibration}} (see *Calibration* above). For classification it compares the predicted probability of the target level with its observed share:

<!-- only go -->
```go
calibration = Must(model.CheckCalibration(ctx, x, checking))
fmt.Println(calibration)
SavePNG("calibration_pima.png", calibration.Figure, nil, 800, 600)
```
<!-- output -->
<!-- R: 3866 -->

<!-- end only -->
<!-- only rust -->
```rust
let calibration = model.check_calibration(&x, &checking)?;
println!("{calibration}");
std::fs::write("calibration_pima.png", calibration.figure.as_ref().unwrap().png(800, 600, 1.0)?)?;
```
<!-- output -->
<!-- R: 3866 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3866 -->
```java
ModelCheck pimaCalibration = bartMachinePima.checkCalibration(xPima, checking, run);
System.out.print(pimaCalibration);
pimaCalibration.figure().savePng(figures.resolve("calibration_pima.png"), 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3866 -->
```csharp
ModelCheck pimaCalibration = bartMachinePima.CheckCalibration(xPima, checking, threads);
Console.Write(pimaCalibration);
pimaCalibration.Figure!.SavePng(Path.Combine(figures, "calibration_pima.png"), 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3866 -->
```php
$calibration = $bartMachinePima->checkCalibration($xPima, seed: 1, numThreads: $threads);
echo $calibration;
$calibration->figure->savePng("$figures/calibration_pima.png", 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{figure := PimaPlot} = PimaCalibration} = bartmachine:check_calibration(PimaModel, XP, #{seed => 1}),
ok = bartmachine:print(PimaCalibration),
Save("calibration_pima.png", {ok, PimaPlot}, 800, 600).
```
<!-- output -->
<!-- R: 3866 -->

<!-- end only -->
<!-- only ruby -->
```ruby
calibration = bart_machine_cv.check_calibration(x, seed: 1, num_threads: THREADS)
check(3866, table: table_rows(calibration))
puts calibration
picture(calibration.figure, "calibration_pima", width: 800, height: 600)
```

<!-- end only -->
<!-- only javascript -->
```js
const calibrationPima = await bartMachineCv.checkCalibration(X, { seed: 1 });
check(3866, { table: tableRows(calibrationPima) });
console.log(calibrationPima.text().trimEnd());
await calibrationPima.figure.save("images/calibration_pima.png", { width: 800, height: 600 });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3866 -->
```swift
let pimaCalibration = try bartMachinePima.checkCalibration(training: xPima, seed: 1, run: run)
print(pimaCalibration, terminator: "")
try Report.save(pimaCalibration.figure!, "calibration_pima.png", 800, 600)
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
calibration = bart_machine_cv.check_calibration(X, seed=1)
check(3866, table=table_rows(calibration))
print(calibration)
```
<!-- R: 3866 -->

<!-- end only -->
<!-- only matlab -->
```matlab
calibration = checkCalibration(bart_machine_cv, X, 'Seed', 1);
disp(calibration)
t = calibration.Table;
check(3866, 'table', tableRows([t.statistic, t.df, t.p_value, t.n]'));
```
<!-- R: 3866 -->

<!-- end only -->
<!-- only stata -->
```stata
check_calibration, seed(1) threads(`threads') name(calibration_pima) nolog
```
<!-- R: 3866 -->

<!-- end only -->
`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass and ordinal models there is a panel, and a pair of tests, for each level.

<!-- only go rust erlang -->
![Calibration of the classification model](vignette/calibration_pima.png)

<!-- end only -->
<!-- only java csharp php -->
![Calibration of the classification model](vignette-figures/calibration_pima.png)

<!-- end only -->
<!-- only swift -->
![Calibration of the classification model](calibration_pima.png)

<!-- end only -->
<!-- only javascript -->
![Calibration of the classification model](images/calibration_pima.png)

<!-- end only -->
<!-- only ruby -->
![Calibration of the classification model](images/vignette_calibration_pima.png)

<!-- end only -->
The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model follows the dashed line.

<!-- only swift -->
### More than two classes
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## More than two classes
<!-- end only -->

A response with $K > 2$ classes gives a multiclass model, chosen by {{multiclass_method}}. `sequential` fits $K-1$ probit models: in the order of {{class_order}} (by default that of the classes), model $k$ is fit to the records of classes $k, \ldots, K$ and gives $q_k(\mathbf{x}) = P(Y = k \mid Y \ge k, \mathbf{x})$, so that $P(Y = k \mid \mathbf{x}) = q_k(\mathbf{x}) \prod_{j<k} (1 - q_j(\mathbf{x}))$. The models have independent posteriors, so every combination of their draws is a posterior draw of the class probabilities. `probit_independent` (the default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities $W_k \sim N(G_k(\mathbf{x}), 1)$, one sum of trees per class and no reference class, and `probit` the multinomial probit with $K-1$ correlated utilities relative to {{reference_class}} and their covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of McCulloch, Polson and Rossi (2000), which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so the Gibbs sampler draws from the exact posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and credible intervals two ends per row and class.

The example is the `iris` data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and virginica at three test rows:

<!-- only go -->
```go
irisTrain, irisTest := ReadCSV(filepath.Join(data, "iris_train.csv")), ReadCSV(filepath.Join(data, "iris_test.csv"))
xIris, species := irisTrain.Without("Species").Table(), irisTrain.Column("Species").Labels
sequential := bartmachine.DefaultMulticlassOptions()
sequential.MulticlassMethod = bartmachine.Sequential
mcSequential := Must(bartmachine.BartMachineMulticlass(ctx, xIris, species, options(1, 1), sequential))
ofThree := Must(mcSequential.Predict(ctx, irisTest.Rows([]int{0, 19, 39}).Without("Species").Table()))
PrintRounded(3, mcSequential.ClassLabels(), nil, ofThree.Col(0), ofThree.Col(1), ofThree.Col(2))
```
<!-- output -->
<!-- R: 3915 -->

<!-- end only -->
<!-- only rust -->
```rust
let (iris_train, iris_test) = (read_csv(&data.join("iris_train.csv")), read_csv(&data.join("iris_test.csv")));
let (x_iris, species) = (iris_train.without(&["Species"]).table()?, iris_train.labels("Species"));
let sequential = bartmachine::MulticlassOptions::new().multiclass_method(bartmachine::MulticlassMethod::Sequential);
let mc_sequential = one_chain(1).bart_machine_multiclass(&x_iris, &species, &sequential)?;
let of_three = mc_sequential.predict(&iris_test.rows(&[0, 19, 39]).without(&["Species"]).table()?)?;
let class_labels = mc_sequential.class_labels();
let by_class: Vec<(&str, &[f64])> = (0..3).map(|k| (class_labels[k].as_str(), of_three.column(k))).collect();
println!("{}", rounded_table(3, &[], &by_class));
```
<!-- output -->
<!-- R: 3915 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3915 -->
```java
Frame irisTrain = Frame.read(data.resolve("iris_train.csv")), irisTest = Frame.read(data.resolve("iris_test.csv"));
DataTable xIris = irisTrain.without("Species").table(), xIrisTest = irisTest.without("Species").table();
Response species = Response.classes(irisTrain.texts("Species"));
MulticlassOptions sequential = MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.SEQUENTIAL).build();
MulticlassModel mcSequential = Bart.bartMachineMulticlass(xIris, species, oneChain.apply(1), sequential, run);
Matrix ofThree = mcSequential.predict(irisTest.rows(0, 19, 39).without("Species").table(), run);
Rounded.print(3, mcSequential.classLabels(), List.of(), ofThree.column(0), ofThree.column(1), ofThree.column(2));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3915 -->
```csharp
Frame irisTrain = Frame.Read(Path.Combine(data, "iris_train.csv")), irisTest = Frame.Read(Path.Combine(data, "iris_test.csv"));
BartData xIris = irisTrain.Without("Species").Table(), xIrisTest = irisTest.Without("Species").Table();
Response species = Response.Classes(irisTrain.Texts("Species")!);
var sequential = new MulticlassOptions { MulticlassMethod = MulticlassMethod.Sequential };
MulticlassModel mcSequential = Bart.BartMachineMulticlass(xIris, species, OneChain(1), sequential, threads);
double[,] ofThree = mcSequential.Predict(irisTest.SelectRows(0, 19, 39).Without("Species").Table());
Rounded.Print(3, mcSequential.ClassLabels, Report.Column(ofThree, 0), Report.Column(ofThree, 1), Report.Column(ofThree, 2));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3915 -->
```php
[$irisTrain, $irisTest] = [Frame::read("$data/iris_train.csv"), Frame::read("$data/iris_test.csv")];
[$xIris, $xIrisTest] = [$irisTrain->without('Species')->table(), $irisTest->without('Species')->table()];
$species = Response::classes($irisTrain->texts('Species'));
$sequential = new MulticlassOptions(multiclassMethod: 'sequential');
$mcSequential = Bart::bartMachineMulticlass($xIris, $species, $oneChain(1), $sequential, $threads);
$ofThree = $mcSequential->predict($irisTest->selectRows([0, 19, 39])->without('Species')->table());
Rounded::print(3, array_combine($mcSequential->classLabels, array_map($ofThree->column(...), [0, 1, 2])));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{IrisTrain, IrisTest} = {ReadCSV(filename:join(Data, "iris_train.csv")), ReadCSV(filename:join(Data, "iris_test.csv"))},
{XIris, XIrisTest} = {Without([<<"Species">>], IrisTrain), Without([<<"Species">>], IrisTest)},
{Species, SpeciesTest} = {Column(<<"Species">>, IrisTrain), Column(<<"Species">>, IrisTest)},
{ok, McSequential} = bartmachine:bart_machine_multiclass(XIris, Species, Options(1, 1, #{multiclass_method => sequential})),
{ok, #{classes := IrisClasses}} = bartmachine:multiclass_info(McSequential),
{ok, OfThree} = bartmachine:predict(McSequential, Rows([1, 20, 40], XIrisTest)),
PrintRounded(3, IrisClasses, [], Transposed(OfThree)).
```
<!-- output -->
<!-- R: 3915 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const irisTrain = readCsv(`${DATA}/iris_train.csv`), irisTest = readCsv(`${DATA}/iris_test.csv`);
const XIris = without(irisTrain, "Species"), XIrisTest = without(irisTest, "Species");
const mcSequential = await bm.bartMachine(XIris, irisTrain.Species, { multiclassMethod: "sequential", seed: 1, numChains: 1 });
const ofThree = (await mcSequential.predict(rows(XIrisTest, [0, 19, 39]))).toArrays();
check(3915, { probabilities: ofThree.flatMap((row) => [...row]) });
console.log(mcSequential.classes, ofThree.map((row) => round(row, 3)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3915 -->
```swift
let irisTrain = try Frame.read(data.appendingPathComponent("iris_train.csv")), irisTest = try Frame.read(data.appendingPathComponent("iris_test.csv"))
let xIris = try irisTrain.without("Species").table(), xIrisTest = try irisTest.without("Species").table()
let species = Response.classes(irisTrain.texts("Species").map { $0! })
var sequential = MulticlassOptions()
sequential.multiclassMethod = .sequential
let mcSequential = try Bart.bartMachineMulticlass(xIris, species, options: chainOf(1), multiclassOptions: sequential, run: run)
let ofThree = try mcSequential.predict(try irisTest.rows([0, 19, 39]).without("Species").table())
printRounded(3, mcSequential.classLabels, (0..<3).map { ofThree.column($0) })
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
iris_train, iris_test = pd.read_csv(DATA / "iris_train.csv"), pd.read_csv(DATA / "iris_test.csv")
measures = list(iris_train.columns[:4])
mc = bm.bart_machine(iris_train[measures], iris_train["Species"], multiclass_method="sequential", seed=1, num_chains=1)
probabilities = mc.predict(iris_test[measures].iloc[[0, 19, 39]])
check(3915, probabilities=probabilities)
pd.DataFrame(probabilities.round(3), columns=mc.classes)
```
<!-- R: 3915 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[X_iris, species] = withoutField(readCsv(fullfile(DATA, 'iris_train.csv')), 'Species');
[X_irisTest, speciesTest] = withoutField(readCsv(fullfile(DATA, 'iris_test.csv')), 'Species');
mcSequential = bartmachine.bartMachine(X_iris, species, 'MulticlassMethod', 'sequential', 'Seed', 1, 'NumChains', 1);
probabilities = predict(mcSequential, rowsOf(X_irisTest, [1 20 40]));
fprintf('%10s', mcSequential.Classes{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f\n', probabilities');
check(3915, 'probabilities', probabilities');
```
<!-- R: 3915 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
and the share of misclassified test rows, the multiclass Brier score and the log loss:

<!-- only go -->
```go
printTestErrors := func(model *bartmachine.MulticlassModel) {
	e := Must(model.BartPredictForTestData(ctx, irisTest.Without("Species").Table(), irisTest.Column("Species").Labels)).Errors
	PrintRounded(3, []string{"error", "brier", "log_loss"}, nil, e.Values("misclassified"), e.Values("brier"), e.Values("log_loss"))
}
printTestErrors(mcSequential)
```
<!-- output -->
<!-- R: 3929 -->

<!-- end only -->
<!-- only rust -->
```rust
let (x_iris_test, species_test) = (iris_test.without(&["Species"]).table()?, iris_test.labels("Species"));
let test_errors = |model: &bartmachine::MulticlassModel| -> bartmachine::Result<String> {
    let e = model.bart_predict_for_test_data(&x_iris_test, &species_test)?.errors;
    Ok(rounded_table(3, &[], &[("error", &e["misclassified"].values), ("brier", &e["brier"].values), ("log_loss", &e["log_loss"].values)]))
};
println!("{}", test_errors(&mc_sequential)?);
```
<!-- output -->
<!-- R: 3929 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3929 -->
```java
Consumer<MulticlassModel> printTestErrors = model -> {
    Results e = model.bartPredictForTestData(xIrisTest, irisTest.texts("Species"), run).errors();
    Rounded.print(3, List.of("error", "brier", "log_loss"), List.of(), e.get("misclassified"), e.get("brier"), e.get("log_loss"));
};
printTestErrors.accept(mcSequential);
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3929 -->
```csharp
void PrintTestErrors(MulticlassModel model)
{
    NamedArrays e = model.BartPredictForTestData(xIrisTest, irisTest.Texts("Species")!).Errors;
    Rounded.Print(3, ["error", "brier", "log_loss"], e.Vector("misclassified"), e.Vector("brier"), e.Vector("log_loss"));
}
PrintTestErrors(mcSequential);
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3929 -->
```php
$printTestErrors = static function (MulticlassModel $model) use ($xIrisTest, $irisTest): void {
    $e = $model->bartPredictForTestData($xIrisTest, $irisTest->texts('Species'))->errors;
    Rounded::print(3, ['error' => $e['misclassified'], 'brier' => $e['brier'], 'log_loss' => $e['log_loss']]);
};
$printTestErrors($mcSequential);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
PrintTestErrors = fun(Model) ->
    {ok, #{misclassified := Misclassified, brier := Brier, log_loss := LogLoss}} = bartmachine:bart_predict_for_test_data(Model, XIrisTest, SpeciesTest),
    PrintRounded(3, ["error", "brier", "log_loss"], [], [[E] || E <- lists:flatten([Misclassified, Brier, LogLoss])])
end,
PrintTestErrors(McSequential).
```
<!-- output -->
<!-- R: 3929 -->

<!-- end only -->
<!-- only ruby -->
```ruby
test_errors = lambda do |model|
  model.bart_predict_for_test_data(x_iris_test, iris_test["Species"]).slice("misclassified", "brier", "log_loss").transform_values { |v| Array(v).first }
end
errors_mc = test_errors.call(mc)
check(3929, errors: errors_mc.values)
p errors_mc.transform_values { |v| v.round(3) }
```

<!-- end only -->
<!-- only javascript -->
```js
async function testErrors(model) {
  const r = await model.bartPredictForTestData(XIrisTest, irisTest.Species);
  return [r.misclassified[0], r.brier[0], r.log_loss[0]];
}
const sequentialErrors = await testErrors(mcSequential);
check(3929, { errors: sequentialErrors });
console.log(round(sequentialErrors, 3));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3929 -->
```swift
func printTestErrors(_ model: MulticlassModel) throws {
    let e = try model.bartPredictForTestData(xIrisTest, irisTest.texts("Species").map { $0! }).errors
    printRounded(3, ["error", "brier", "log_loss"], [try e.vector("misclassified"), try e.vector("brier"), try e.vector("log_loss")])
}
try printTestErrors(mcSequential)
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
def test_errors(model):
    r = model.bart_predict_for_test_data(iris_test[measures], iris_test["Species"])
    return [float(np.ravel(r[name])[0]) for name in ("misclassified", "brier", "log_loss")]

errors = test_errors(mc)
check(3929, errors=errors)
np.round(errors, 3)
```
<!-- R: 3929 -->

<!-- end only -->
<!-- only matlab -->
```matlab
e = bartPredictForTestData(mcSequential, X_irisTest, speciesTest);
fprintf('misclassified %.3f, Brier score %.3f, log loss %.3f\n', e.misclassified, e.brier, e.log_loss);
check(3929, 'errors', [e.misclassified, e.brier, e.log_loss]);
```
<!-- R: 3929 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore
```
<!-- R: 3929 -->

<!-- end only -->
With `probit_independent` the same split gives misclassification 0.040, Brier score 0.068 and log loss 0.166, and with `probit` 0.040, 0.058 and 0.131. The calibration study compares the methods in five simulations and on seven real data sets with 3 to 26 classes. In the simulations they are practically equally accurate. On most of the real data one of the two probit methods is the best of the three; `sequential` is on `iris` and `wine_red`, by little. The fit of `sequential` also depends on the order of the classes: in the study, reversing the order changed the probabilities on average about as much as moving the reference class of `probit` did, by 0.05 at most. `sequential` is the fastest and `probit_independent` the slowest, as it has to integrate for the class probabilities; the difference matters most with many classes. The default is nevertheless `probit_independent`, which treats all classes alike; `sequential` suits classes with a natural order (such as ordered categories) and large problems where time matters, and `probit` a few classes whose alternatives may be correlated.

A fourth method, `logit`, is multinomial logistic regression with log-linear trees (Murray 2021): $P(Y = k \mid \mathbf{x}) = f_k(\mathbf{x}) / \sum_l f_l(\mathbf{x})$, with a sum of trees for the logarithm of each $f_k$. It treats all classes alike and needs no integration. On the same split:

<!-- only go -->
```go
logLinear := bartmachine.DefaultMulticlassOptions()
logLinear.MulticlassMethod = bartmachine.Logit
printTestErrors(Must(bartmachine.BartMachineMulticlass(ctx, xIris, species, options(1, 1), logLinear)))
```
<!-- output -->
<!-- R: 3964 -->

<!-- end only -->
<!-- only rust -->
```rust
let log_linear = bartmachine::MulticlassOptions::new().multiclass_method(bartmachine::MulticlassMethod::Logit);
println!("{}", test_errors(&one_chain(1).bart_machine_multiclass(&x_iris, &species, &log_linear)?)?);
```
<!-- output -->
<!-- R: 3964 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3964 -->
```java
MulticlassOptions logLinear = MulticlassOptions.builder().multiclassMethod(MulticlassOptions.Method.LOGIT).build();
printTestErrors.accept(Bart.bartMachineMulticlass(xIris, species, oneChain.apply(1), logLinear, run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3964 -->
```csharp
var logLinear = new MulticlassOptions { MulticlassMethod = MulticlassMethod.Logit };
PrintTestErrors(Bart.BartMachineMulticlass(xIris, species, OneChain(1), logLinear, threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3964 -->
```php
$logLinear = new MulticlassOptions(multiclassMethod: 'logit');
$printTestErrors(Bart::bartMachineMulticlass($xIris, $species, $oneChain(1), $logLinear, $threads));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, McLogit} = bartmachine:bart_machine_multiclass(XIris, Species, Options(1, 1, #{multiclass_method => logit})),
PrintTestErrors(McLogit).
```
<!-- output -->
<!-- R: 3964 -->

<!-- end only -->
<!-- only ruby -->
```ruby
logit = BartMachine.bart_machine(x_iris, iris_train["Species"], multiclass_method: "logit", seed: 1, **one_chain)
errors_logit = test_errors.call(logit)
check(3964, errors: errors_logit.values)
p errors_logit.transform_values { |v| v.round(3) }
```

<!-- end only -->
<!-- only javascript -->
```js
const mcLogit = await bm.bartMachine(XIris, irisTrain.Species, { multiclassMethod: "logit", seed: 1, numChains: 1 });
const logitErrors = await testErrors(mcLogit);
check(3964, { errors: logitErrors });
console.log(round(logitErrors, 3));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3964 -->
```swift
var logLinear = MulticlassOptions()
logLinear.multiclassMethod = .logit
try printTestErrors(try Bart.bartMachineMulticlass(xIris, species, options: chainOf(1), multiclassOptions: logLinear, run: run))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
logit = bm.bart_machine(iris_train[measures], iris_train["Species"], multiclass_method="logit", seed=1, num_chains=1)
errors = test_errors(logit)
check(3964, errors=errors)
np.round(errors, 3)
```
<!-- R: 3964 -->

<!-- end only -->
<!-- only matlab -->
```matlab
mcLogit = bartmachine.bartMachine(X_iris, species, 'MulticlassMethod', 'logit', 'Seed', 1, 'NumChains', 1);
e = bartPredictForTestData(mcLogit, X_irisTest, speciesTest);
fprintf('misclassified %.3f, Brier score %.3f, log loss %.3f\n', e.misclassified, e.brier, e.log_loss);
check(3964, 'errors', [e.misclassified, e.brier, e.log_loss]);
```
<!-- R: 3964 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine class `measures', classification multiclass_method(logit) seed(1) num_chains(1) threads(`threads') name(logit) nolog
preserve
use iris_test, clear
quietly bart_predict_for_test_data class
display "misclassified " %5.3f r(misclassification_error) "   Brier score " %5.3f r(brier_score) "   log loss " %5.3f r(log_loss)
restore
```
<!-- R: 3964 -->

<!-- end only -->
In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good class probabilities matter most, and compare it with the default on your own data.

The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters tries a grid of numbers of trees, $k$ and $\alpha$ by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate test compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report $\hat{R}$ and the effective sample size of the number of leaves of every forest and of every class probability at the rows they check.

The grid, with $k$, the number of trees, the Brier score and the log loss, the best setting first:

<!-- only go -->
```go
irisGrid := bartmachine.DefaultCVOptions()
irisGrid.NumTreesCVs, irisGrid.KCVs, irisGrid.Folds = []int{20, 50}, []float64{1, 2}, bartmachine.Folds{KFolds: 3}
irisCV := Must(bartmachine.BartMachineMulticlassCV(ctx, xIris, species, options(1, 1), nil, irisGrid))
PrintRounded(3, []string{"k", "num_trees", "brier", "log_loss"}, nil, irisCV.CVStats.Values("k"), irisCV.CVStats.Values("num_trees"),
	irisCV.CVStats.Values("brier_score"), irisCV.CVStats.Values("log_loss"))
```
<!-- output -->
<!-- R: 3995 -->

<!-- end only -->
<!-- only rust -->
```rust
let iris_grid = bartmachine::CvOptions::new().num_trees_cvs([20, 50]).k_cvs([1.0, 2.0]).folds(Folds::KFolds(3));
let by_default = bartmachine::MulticlassOptions::new();
let iris_stats = one_chain(1).bart_machine_multiclass_cv(&x_iris, &species, &by_default, &iris_grid)?.cv_stats;
let iris_columns = [("k", "k"), ("num_trees", "num_trees"), ("brier", "brier_score"), ("log_loss", "log_loss")].map(|(name, of)| (name, iris_stats[of].values.as_slice()));
println!("{}", rounded_table(3, &[], &iris_columns));
```
<!-- output -->
<!-- R: 3995 -->

<!-- end only -->
<!-- only java -->
<!-- R: 3995 -->
```java
CvOptions irisGrid = CvOptions.builder().numTreesCvs(20, 50).kCvs(1, 2).kFolds(3).build();
Results irisStats = Bart.bartMachineMulticlassCV(xIris, species, oneChain.apply(1), MulticlassOptions.defaults(), irisGrid, run).cvStats();
Rounded.print(3, List.of("k", "num_trees", "brier", "log_loss"), List.of(), irisStats.get("k"), irisStats.get("num_trees"), irisStats.get("brier_score"),
        irisStats.get("log_loss"));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 3995 -->
```csharp
var irisGrid = new CvOptions { NumTreesCvs = [20, 50], KCvs = [1, 2], KFolds = 3 };
NamedArrays irisStats = Bart.BartMachineMulticlassCV(xIris, species, OneChain(1), null, irisGrid, threads).CvStats;
Rounded.Print(3, ["k", "num_trees", "brier", "log_loss"], irisStats.Vector("k"), irisStats.Vector("num_trees"), irisStats.Vector("brier_score"),
    irisStats.Vector("log_loss"));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 3995 -->
```php
$irisGrid = new CvOptions(numTreesCvs: [20, 50], kCvs: [1, 2], kFolds: 3);
$irisStats = Bart::bartMachineMulticlassCV($xIris, $species, $oneChain(1), null, $irisGrid, $threads)->cvStats;
Rounded::print(3, ['k' => $irisStats['k'], 'num_trees' => $irisStats['num_trees'], 'brier' => $irisStats['brier_score'], 'log_loss' => $irisStats['log_loss']]);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{cv_stats := IrisStats}} = bartmachine:bart_machine_cv(XIris, Species, Options(1, 1, #{num_trees_cvs => [20, 50], k_cvs => [1, 2], k_folds => 3})),
PrintRounded(3, ["k", "num_trees", "brier", "log_loss"], [], [maps:get(Key, IrisStats) || Key <- [k, num_trees, brier_score, log_loss]]).
```
<!-- output -->
<!-- R: 3995 -->

<!-- end only -->
<!-- only ruby -->
```ruby
cv = BartMachine.bart_machine_cv(x_iris, iris_train["Species"], num_trees_cvs: [20, 50], k_cvs: [1, 2], k_folds: 3, seed: 1, **one_chain)
settings = cv.cv_stats.slice("k", "num_trees", "brier_score", "log_loss")
check(3995, cv_stats: settings.values.transpose)
show_columns(settings.transform_values { |column| column.map { |v| v.to_f.round(3) } })
```

<!-- end only -->
<!-- only javascript -->
```js
const { cvStats: irisStats } = await bm.bartMachineCV(XIris, irisTrain.Species, { numTreesCvs: [20, 50], kCvs: [1, 2], kFolds: 3, seed: 1, numChains: 1 });
const irisSettings = range(0, 4).map((i) => ["k", "num_trees", "brier_score", "log_loss"].map((name) => irisStats[name][i]));
check(3995, { cv_stats: irisSettings.flat() });
console.log(irisSettings.map((row) => round(row, 3)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 3995 -->
```swift
var irisGrid = CvOptions()
(irisGrid.numTreesCvs, irisGrid.kCvs, irisGrid.kFolds) = ([20, 50], [1, 2], 3)
let irisStats = try Bart.bartMachineMulticlassCV(xIris, species, options: chainOf(1), cvOptions: irisGrid, run: run).cvStats
printRounded(3, ["k", "num_trees", "brier", "log_loss"], try ["k", "num_trees", "brier_score", "log_loss"].map { try irisStats.vector($0) })
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
cv = bm.bart_machine_cv(iris_train[measures], iris_train["Species"], num_trees_cvs=[20, 50], k_cvs=[1, 2], k_folds=3, seed=1, num_chains=1)
cv_stats = pd.DataFrame(cv.cv_stats)[["k", "num_trees", "brier_score", "log_loss"]]
check(3995, cv_stats=cv_stats)
cv_stats.round(3)
```
<!-- R: 3995 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[~, irisCv] = bartmachine.bartMachineCV(X_iris, species, 'NumTreesCvs', [20 50], 'KCvs', [1 2], 'KFolds', 3, 'Seed', 1, 'NumChains', 1);
irisStats = irisCv.CvStats;
irisStats = [irisStats.k, irisStats.num_trees, irisStats.brier_score, irisStats.log_loss]';
fprintf('k num_trees brier_score log_loss\n');
fprintf('%d %9d %11.3f %8.3f\n', irisStats);
check(3995, 'cv_stats', irisStats);
```
<!-- R: 3995 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine_cv class `measures', classification num_trees_cvs(20 50) k_cvs(1 2) k_folds(3) seed(1) num_chains(1) threads(`threads') name(cv_iris) nolog
matrix S = e(cv_stats)
matrix list S, format(%6.3f)
```
<!-- R: 3995 -->

<!-- end only -->
The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

<!-- only go -->
```go
mcDefault := Must(bartmachine.BartMachineMulticlass(ctx, xIris, species, options(1, 1), nil))
petalLengths := Quantiles(irisTrain.Column("Petal.Length").Numbers, 0.1, 0.5, 0.9)
petalLength := Must(mcDefault.PdPlot(ctx, xIris, "Petal.Length", petalLengths, 0.95, false)).Averages // values x draws x classes
draws, averages := petalLength.Dims[1], make([][]float64, 3)
for class := range 3 {
	for value := range 3 {
		sum := 0.0
		for draw := range draws {
			sum += petalLength.Values[value+3*(draw+draws*class)]
		}
		averages[class] = append(averages[class], sum/float64(draws))
	}
}
PrintRounded(3, mcDefault.ClassLabels(), nil, averages...)
```
<!-- output -->
<!-- R: 4008 -->

<!-- end only -->
<!-- only rust -->
```rust
let mc_default = one_chain(1).bart_machine_multiclass(&x_iris, &species, &by_default)?;
let petal_lengths = quantiles(&iris_train.numbers("Petal.Length"), &[0.1, 0.5, 0.9]);
let petal_length = mc_default.pd_plot(&x_iris, "Petal.Length", &petal_lengths, 0.95, false)?.averages; // values x draws x classes
let draws = petal_length.dims[1];
let average = |value: usize, class: usize| (0..draws).map(|draw| petal_length.values[value + 3 * (draw + draws * class)]).sum::<f64>() / draws as f64;
let averages: Vec<Vec<f64>> = (0..3).map(|class| (0..3).map(|value| average(value, class)).collect()).collect();
let by_class: Vec<(&str, &[f64])> = (0..3).map(|k| (class_labels[k].as_str(), averages[k].as_slice())).collect();
println!("{}", rounded_table(3, &[], &by_class));
```
<!-- output -->
<!-- R: 4008 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4008 -->
```java
MulticlassModel mcDefault = Bart.bartMachineMulticlass(xIris, species, oneChain.apply(1), MulticlassOptions.defaults(), run);
double[] petalLengths = Quantiles.of(irisTrain.numbers("Petal.Length"), new double[] {0.1, 0.5, 0.9});
Map<String, Matrix> averageByClass = mcDefault.pdPlot(xIris, "Petal.Length", petalLengths, 0.95, false, run.numThreads()).averages();   // by class: values x draws
Rounded.print(3, mcDefault.classLabels(), List.of(), mcDefault.classLabels().stream().map(c -> averageByClass.get(c).rowMeans()).toArray(double[][]::new));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4008 -->
```csharp
MulticlassModel mcDefault = Bart.BartMachineMulticlass(xIris, species, OneChain(1), null, threads);
double[] petalLengths = Report.Quantiles(irisTrain.Numbers("Petal.Length"), [0.1, 0.5, 0.9]);
double[,,] petalLength = mcDefault.PdPlot(xIris, "Petal.Length", petalLengths, plot: false).Averages;   // values x draws x classes
double[] AverageOf(int k) => Enumerable.Range(0, 3).Select(v => Enumerable.Range(0, petalLength.GetLength(1)).Average(d => petalLength[v, d, k])).ToArray();
Rounded.Print(3, mcDefault.ClassLabels, AverageOf(0), AverageOf(1), AverageOf(2));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4008 -->
```php
$mcDefault = Bart::bartMachineMulticlass($xIris, $species, $oneChain(1), null, $threads);
$petalLengths = Report::quantiles($irisTrain->numbers('Petal.Length'), [0.1, 0.5, 0.9]);
$averages = $mcDefault->pdPlot($xIris, 'Petal.Length', $petalLengths, plot: false)->averages;   // by class: values x draws
Rounded::print(3, array_map(static fn (Matrix $ofClass): array => $ofClass->rowMeans(), $averages));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, McDefault} = bartmachine:bart_machine_multiclass(XIris, Species, Options(1, 1, #{})),
PetalLengths = [Quantile(Column(<<"Petal.Length">>, XIris), P) || P <- [0.1, 0.5, 0.9]],
{ok, #{averages := IrisAverages}} = bartmachine:pd_plot(McDefault, XIris, <<"Petal.Length">>, PetalLengths, #{plot => false}),
PrintRounded(3, IrisClasses, [], [Means(DrawsByValue) || {_, DrawsByValue} <- IrisAverages]).
```
<!-- output -->
<!-- R: 4008 -->

<!-- end only -->
<!-- only ruby -->
```ruby
mc = BartMachine.bart_machine(x_iris, iris_train["Species"], seed: 1, **one_chain)
lengths = [0.1, 0.5, 0.9].map { |p| quantile(x_iris["Petal.Length"], p) }
average = mc.pd_plot(x_iris, "Petal.Length", lengths).averages.map { |draws| draws.transpose.map { |v| mean(v) } }
check(4008, pd: average)
average.each { |row| p row.map { |v| v.round(3) } }
```

<!-- end only -->
<!-- only javascript -->
```js
const mcDefault = await bm.bartMachine(XIris, irisTrain.Species, { seed: 1, numChains: 1 });
const petalLengths = [0.1, 0.5, 0.9].map((p) => quantile(XIris["Petal.Length"], p));
const { averages: irisAverages } = await mcDefault.pdPlot(XIris, "Petal.Length", petalLengths, { plot: false });
const averageByClass = range(0, 3).map((v) => range(0, 3).map((k) => mean(range(0, mcDefault.numSamples).map((d) => irisAverages.get(v, d, k)))));
check(4008, { pd: averageByClass.flat() });
console.log(averageByClass.map((row) => round(row, 3)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4008 -->
```swift
let mcDefault = try Bart.bartMachineMulticlass(xIris, species, options: chainOf(1), run: run)
let petalLengths = Report.quantiles(irisTrain.numbers("Petal.Length"), [0.1, 0.5, 0.9])
let averages = try mcDefault.pdPlot(xIris, j: "Petal.Length", values: petalLengths, plot: false).averages   // by class: values x draws
printRounded(3, mcDefault.classLabels, mcDefault.classLabels.map { averages[$0]!.rowMeans })
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
mc = bm.bart_machine(iris_train[measures], iris_train["Species"], seed=1, num_chains=1)
at = iris_train["Petal.Length"].quantile([0.1, 0.5, 0.9]).to_numpy()
pd_length = mc.pd_plot(iris_train[measures], "Petal.Length", at).averages.mean(axis=1)
check(4008, pd=pd_length)
pd_length.round(3)
```
<!-- R: 4008 -->

<!-- end only -->
<!-- only matlab -->
```matlab
mcDefault = bartmachine.bartMachine(X_iris, species, 'Seed', 1, 'NumChains', 1);
measures = fieldnames(X_iris);   % Sepal.Length, Sepal.Width, Petal.Length, Petal.Width
pd = pdPlot(mcDefault, X_iris, measures{3}, quantile7(X_iris.(measures{3}), [0.1 0.5 0.9]), 'Plot', false);
average = squeeze(mean(pd.Averages, 2));   % values x classes
fprintf('%10s', mcDefault.Classes{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f\n', average');
check(4008, 'pd', average');
```
<!-- R: 4008 -->

<!-- end only -->
<!-- only stata -->
```stata
quietly bart_machine class `measures', classification seed(1) num_chains(1) threads(`threads') name(iris) nolog
pd_plot petallength, values(1.4 4.4 5.81) noplot
```
<!-- R: 4008 -->

<!-- end only -->
And the $p$-value of the test of the petal width:

<!-- only go -->
```go
width := Must(bartmachine.CovImportanceTestMulticlass(ctx, xIris, species, options(1, 1), nil, []string{"Petal.Width"}, 20))
fmt.Println(R7(width.PValue))
```
<!-- output -->
<!-- R: 4021 -->

<!-- end only -->
<!-- only rust -->
```rust
let width = one_chain(1).cov_importance_test_multiclass(&x_iris, &species, &by_default, &["Petal.Width"], 20)?;
println!("{}", r7(width.p_value));
```
<!-- output -->
<!-- R: 4021 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4021 -->
```java
PermutationTest width = MulticlassModel.covImportanceTest(xIris, species, oneChain.apply(1), MulticlassOptions.defaults(), List.of("Petal.Width"), 20, run);
System.out.println(Report.round(width.pValue(), 8));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4021 -->
```csharp
PermutationTestResult width = MulticlassModel.CovImportanceTest(xIris, species, OneChain(1), null, ["Petal.Width"], 20, threads);
Console.WriteLine(Report.Round(width.PValue, 8));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4021 -->
```php
$width = MulticlassModel::covImportanceTest($xIris, $species, $oneChain(1), null, ['Petal.Width'], 20, $threads);
echo Report::round($width->pValue, 8), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{p_value := WidthP}} = bartmachine:cov_importance_test(XIris, Species, Options(1, 1, #{covariates => [<<"Petal.Width">>], num_permutations => 20})),
io:format("~s~n", [Show(R7(WidthP))]).
```
<!-- output -->
<!-- R: 4021 -->

<!-- end only -->
<!-- only ruby -->
```ruby
width_test = BartMachine.cov_importance_test(x_iris, iris_train["Species"], "Petal.Width", num_permutations: 20, seed: 1, **one_chain)
check(4021, p_value: width_test.p_value)
p width_test.p_value.round(8)
```

<!-- end only -->
<!-- only javascript -->
```js
const widthTest = await bm.covImportanceTest(XIris, irisTrain.Species, { covariates: "Petal.Width", numPermutations: 20, seed: 1, numChains: 1 });
check(4021, { p_value: widthTest.pValue });
console.log(round(widthTest.pValue, 8));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4021 -->
```swift
let widthTest = try MulticlassModel.covImportanceTest(xIris, species, options: chainOf(1), covariates: ["Petal.Width"], numPermutations: 20, run: run)
print(Report.round(widthTest.pValue, 8))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
width_test = bm.cov_importance_test(iris_train[measures], iris_train["Species"], "Petal.Width", num_permutations=20, seed=1, num_chains=1)
check(4021, p_value=width_test.p_value)
width_test.p_value
```
<!-- R: 4021 -->

<!-- end only -->
<!-- only matlab -->
```matlab
widthTest = bartmachine.covImportanceTest(X_iris, species, 'Covariates', measures(4), 'NumPermutations', 20, 'Seed', 1, 'NumChains', 1);
fprintf('%.8f\n', widthTest.PValue);
check(4021, 'p_value', widthTest.PValue);
```
<!-- R: 4021 -->

<!-- end only -->
<!-- only stata -->
```stata
cov_importance_test petalwidth, num_permutations(20) nolog
display "p = " %10.8f r(p)
```
<!-- R: 4021 -->

<!-- end only -->
All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

<!-- only swift -->
### Ordinal responses
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Ordinal responses
<!-- end only -->

An ordered response with three or more levels gives a cumulative probit model: level $k$ is observed when $c_{k-1} < f(\mathbf{x}) + \varepsilon \le c_k$, $\varepsilon \sim N(0, 1)$, with $c_1 = 0$ (the trees carry the location). The latent variables are drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the logarithms of their gaps with the latent variables integrated out (Cowles 1996). The probit link is the default. {{cloglog}} gives instead the cumulative complementary log-log model, $P(y \le k) = 1 - \exp(-\exp(c_k - f(\mathbf{x})))$, as in Alam and Linero (2025): the sampler draws for each row a latent exponential time with rate $\lambda(\mathbf{x}) = e^{-f(\mathbf{x})}$ between $e^{c_{k-1}}$ and $e^{c_k}$, and the trees' leaves are the logarithms of gamma-distributed factors of $\lambda$, so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the 95% intervals of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the more data there are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the probabilities differs more, and increasingly with $n$.

{{bart_machine_ordinal}} fits these models. Here a grade from poor to excellent rises with `x1` (500 rows drawn by R with `set.seed(3)`). The probabilities of the four levels at a low and a high `x1`:

<!-- only go -->
```go
grades := ReadCSV(filepath.Join(data, "ordinal.csv"))
levels := []string{"poor", "fair", "good", "excellent"}
ordinal := Must(bartmachine.BartMachineOrdinal(ctx, grades.Without("y").Table(), grades.Column("y").Labels, levels, options(3, 1), nil))
lowAndHigh := bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.9}).Numbers("x2", []float64{0.5, 0.5})
levelProbs := Must(ordinal.Predict(ctx, lowAndHigh, 0.95, false)).Get("class_probs").Matrix()
PrintRounded(3, levels, nil, levelProbs.Col(0), levelProbs.Col(1), levelProbs.Col(2), levelProbs.Col(3))
```
<!-- output -->
<!-- R: 4060 -->

<!-- end only -->
<!-- only rust -->
```rust
let grades = read_csv(&data.join("ordinal.csv"));
let levels = ["poor", "fair", "good", "excellent"];
let ordinal = one_chain(3).bart_machine_ordinal(&grades.without(&["y"]).table()?, &grades.labels("y"), &levels, &bartmachine::ExtendedOptions::new())?;
let low_and_high = Table::new().numbers("x1", vec![0.1, 0.9])?.numbers("x2", vec![0.5; 2])?;
let level_probs = ordinal.predict(&low_and_high, 0.95, false)?["class_probs"].to_matrix();
let by_level: Vec<(&str, &[f64])> = (0..4).map(|k| (levels[k], level_probs.column(k))).collect();
println!("{}", rounded_table(3, &[], &by_level));
```
<!-- output -->
<!-- R: 4060 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4060 -->
```java
Frame grades = Frame.read(data.resolve("ordinal.csv"));
List<String> gradeLevels = List.of("poor", "fair", "good", "excellent");
ExtendedModel ordinal = Bart.bartMachineOrdinal(grades.without("y").table(), grades.texts("y"), gradeLevels, oneChain.apply(3), ExtendedOptions.defaults(), run);
DataTable lowAndHigh = DataTable.builder().numbers("x1", new double[] {0.1, 0.9}).numbers("x2", new double[] {0.5, 0.5}).build();
Matrix levelProbs = ordinal.predict(lowAndHigh, 0.95, false, run).matrix("class_probs");
Rounded.print(3, gradeLevels, List.of(), levelProbs.column(0), levelProbs.column(1), levelProbs.column(2), levelProbs.column(3));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4060 -->
```csharp
Frame grades = Frame.Read(Path.Combine(data, "ordinal.csv"));
string[] gradeLevels = ["poor", "fair", "good", "excellent"];
ExtendedModel ordinal = Bart.BartMachineOrdinal(grades.Without("y").Table(), grades.Texts("y")!, gradeLevels, OneChain(3), numThreads: threads);
BartData lowAndHigh = new() { { "x1", [0.1, 0.9] }, { "x2", [0.5, 0.5] } };
double[,] levelProbs = ordinal.Predict(lowAndHigh).Matrix("class_probs");
Rounded.Print(3, gradeLevels, Enumerable.Range(0, 4).Select(k => Report.Column(levelProbs, k)).ToArray());
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4060 -->
```php
$grades = Frame::read("$data/ordinal.csv");
$gradeLevels = ['poor', 'fair', 'good', 'excellent'];
$ordinal = Bart::bartMachineOrdinal($grades->without('y')->table(), $grades->texts('y'), $gradeLevels, $oneChain(3), numThreads: $threads);
$lowAndHigh = DataTable::builder()->numbers('x1', [0.1, 0.9])->numbers('x2', [0.5, 0.5])->build();
$levelProbs = $ordinal->predict($lowAndHigh)->matrix('class_probs');
Rounded::print(3, array_combine($gradeLevels, array_map($levelProbs->column(...), [0, 1, 2, 3])));
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
Grades = ReadCSV(filename:join(Data, "ordinal.csv")),
GradeLevels = [<<"poor">>, <<"fair">>, <<"good">>, <<"excellent">>],
{ok, Ordinal} = bartmachine:bart_machine_ordinal(Without([<<"y">>], Grades), Column(<<"y">>, Grades), GradeLevels, Options(3, 1, #{})),
{ok, #{class_probs := LevelProbs}} = bartmachine:predict(Ordinal, [{x1, [0.1, 0.9]}, {x2, [0.5, 0.5]}], #{}),
PrintRounded(3, GradeLevels, [], Transposed(LevelProbs)).
```
<!-- output -->
<!-- R: 4060 -->

<!-- end only -->
<!-- only ruby -->
```ruby
grades = read("ordinal.csv")
ordinal = BartMachine.bart_machine_ordinal(without(grades, "y"), grades["y"], %w[poor fair good excellent], seed: 3, **one_chain)
probabilities = ordinal.predict({ "x1" => [0.1, 0.9], "x2" => [0.5, 0.5] })["class_probs"]
check(4060, probabilities: probabilities)
probabilities.each { |row| p row.map { |v| v.round(3) } }
```

<!-- end only -->
<!-- only javascript -->
```js
const grades = readCsv(`${DATA}/ordinal.csv`);
const ordinal = await bm.bartMachineOrdinal(without(grades, "y"), grades.y, ["poor", "fair", "good", "excellent"], { seed: 3, numChains: 1 });
const levelProbs = (await ordinal.predict({ x1: [0.1, 0.9], x2: [0.5, 0.5] })).class_probs.toArrays();
check(4060, { probabilities: levelProbs.flatMap((row) => [...row]) });
console.log(ordinal.classes, levelProbs.map((row) => round(row, 3)));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4060 -->
```swift
let grades = try Frame.read(data.appendingPathComponent("ordinal.csv"))
let gradeLevels = ["poor", "fair", "good", "excellent"]
let ordinal = try Bart.bartMachineOrdinal(try grades.without("y").table(), grades.texts("y").map { $0! }, labels: gradeLevels, options: chainOf(3), run: run)
let levelProbs = try ordinal.predict(try DataTable(rows: [[0.1, 0.5], [0.9, 0.5]], names: ["x1", "x2"])).matrix("class_probs")
printRounded(3, gradeLevels, (0..<4).map { levelProbs.column($0) })
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
grades = pd.read_csv(DATA / "ordinal.csv")
levels = ["poor", "fair", "good", "excellent"]
ordinal = bm.bart_machine_ordinal(grades[["x1", "x2"]], grades["y"], levels=levels, seed=3, num_chains=1)
probabilities = ordinal.predict(pd.DataFrame({"x1": [0.1, 0.9], "x2": 0.5}))["class_probs"]
check(4060, probabilities=probabilities)
pd.DataFrame(probabilities.round(3), columns=levels)
```
<!-- R: 4060 -->

<!-- end only -->
<!-- only matlab -->
```matlab
[X_grades, grade] = withoutField(readCsv(fullfile(DATA, 'ordinal.csv')), 'y');
gradeLevels = {'poor', 'fair', 'good', 'excellent'};
ordinal = bartmachine.bartMachineOrdinal(X_grades, grade, 'Levels', gradeLevels, 'Seed', 3, 'NumChains', 1);
ofLevels = predict(ordinal, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
fprintf('%10s', gradeLevels{:}); fprintf('\n');
fprintf('%10.3f%10.3f%10.3f%10.3f\n', ofLevels.class_probs');
check(4060, 'probabilities', ofLevels.class_probs');
```
<!-- R: 4060 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The posterior means of the cutpoints, which {{cutpoints}} gives:

<!-- only go -->
```go
cutpoints := Must(bartmachine.Reduce(Must(ordinal.GetCutpoints()), false, true, false)) // the means of the columns
fmt.Println(strings.Join(RColumn(cutpoints, 2, false), " "))
```
<!-- output -->
<!-- R: 4075 -->

<!-- end only -->
<!-- only rust -->
```rust
let cutpoints = bartmachine::reduce(&ordinal.get_cutpoints()?, bartmachine::Over::Columns, true, false)?;
println!("{}", column(&cutpoints, 2, false).join(" "));
```
<!-- output -->
<!-- R: 4075 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4075 -->
```java
System.out.println(Rounded.vector(2, ordinal.getCutpoints().columnMeans()));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4075 -->
```csharp
double[,] cutpoints = ordinal.GetCutpoints();   // a row per draw
Console.WriteLine(Rounded.Vector(2, Enumerable.Range(0, 3).Select(j => Report.Column(cutpoints, j).Average())));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4075 -->
```php
echo Rounded::vector(2, $ordinal->getCutpoints()->columnMeans()), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Cutpoints} = bartmachine:get_cutpoints(Ordinal),
io:format("~s~n", [lists:join(" ", RColumn(Means(Transposed(Cutpoints)), 2, decimals))]).
```
<!-- output -->
<!-- R: 4075 -->

<!-- end only -->
<!-- only ruby -->
```ruby
cutpoints = ordinal.get_cutpoints.transpose.map { |draws| mean(draws) }
check(4075, cutpoints: cutpoints)
p cutpoints.map { |v| v.round(2) }
```

<!-- end only -->
<!-- only javascript -->
```js
const cutpointDraws = ordinal.getCutpoints();
const cutpoints = range(0, cutpointDraws.columns).map((j) => mean(cutpointDraws.column(j)));
check(4075, { cutpoints });
console.log(round(cutpoints, 2));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4075 -->
```swift
print(rounded(2, try ordinal.getCutpoints().columnMeans()))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
cutpoints = ordinal.get_cutpoints().mean(axis=0)
check(4075, cutpoints=cutpoints)
cutpoints.round(2)
```
<!-- R: 4075 -->

<!-- end only -->
<!-- only matlab -->
```matlab
cutpoints = mean(getCutpoints(ordinal), 1);
fprintf('%.2f ', cutpoints); fprintf('\n');
check(4075, 'cutpoints', cutpoints);
```
<!-- R: 4075 -->

<!-- end only -->
<!-- only stata -->
```stata
get_cutpoints using cutpoints, replace
import delimited using cutpoints.csv, clear
summarize cutpoint1 cutpoint2 cutpoint3
```
<!-- R: 4075 -->

<!-- end only -->

<!-- only stata -->
<!-- smcl: {marker wrappers}{...} -->
<!-- end only -->
<!-- only swift -->
## Models built on the fits
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Models built on the fits

<!-- end only -->
<!-- only matlab -->
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
all in the C++ engine, so the same models are in every language: in {{lang}} `bartmachine.bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`,
`bartMachineRecurrent` and `bartMachineHurdle`. Each takes the covariates, its responses, the options of `bartmachine.bartMachine` that set the prior and the chains
(`'NumTrees'`, `'NumSamples'`, `'Seed'`, ...), with the same defaults (but the sparse prior, which is off for causal effects), and options of its own, and gives a `bartmachine.WrapperModel`, whose results
are structs with a field per name of R. Their files are version 3 of the model file, which R reads too. As above, `'NumChains', 4` stands for R's 4
cores.
<!-- end only -->
<!-- only python -->
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros: `bm.bart_machine_causal`, `bm.bart_machine_survival`, `bm.bart_machine_competing_risks`, `bm.bart_machine_recurrent` and `bm.bart_machine_hurdle`. Each takes the
covariates, its responses, the options of `bm.bart_machine` for every forest it builds (`num_trees`, `num_samples`, `seed`, ..., with the same defaults but for the sparse prior, which is off for causal effects) and
options of its own; as above, `num_chains=4` stands for R's 4 cores. Their results are dicts of NumPy arrays by R's names. R draws the data of its
examples with its random numbers; the repository has them as CSV files.
<!-- end only -->
<!-- only stata -->
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each derives data from the user's, fits one or more ordinary BART models to them and summarizes their posterior draws,
all in the C++ engine. In {{lang}} they are [`bart_machine_causal`](help:bart_machine_causal), [`bart_machine_survival`](help:bart_machine_survival),
[`bart_machine_competing_risks`](help:bart_machine_competing_risks) and [`bart_machine_hurdle`](help:bart_machine_hurdle), with `predict` after them; they
take the options of [`bart_machine`](help:bart_machine) (`num_trees()`, `num_samples()`, `seed()`, ...) for every forest, and `num_chains(4)` stands for R's 4
cores. R draws the data of its examples with its random numbers; the repository has them as CSV files.
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros.
<!-- end only -->
<!-- only go rust java php swift -->
Each takes the covariates as a {{table}}, its responses, the {{options}} of every forest it builds and {{wrapper_options}} of its {{go: own (`nil` for
the defaults),}} {{rust swift: own,}} {{java: own (`WrapperOptions.defaults()` for the defaults),}} {{php: own (`null` for the defaults),}} and gives
a {{go java php: `WrapperModel`,}} {{rust: [`WrapperModel`],}} {{swift: ``WrapperModel``,}} whose results are {{go java php: `Results`:}} {{rust: [`Results`]:}} {{swift: ``Results``:}} arrays of numbers by R's names, with their dimensions.
<!-- end only -->
<!-- only csharp -->
Each takes the covariates as a `BartData`, its responses, the `BartOptions` of every forest it builds and a `WrapperOptions` of its own (left out for
the defaults), and gives a `WrapperModel` (`Bart.BartMachineCausal`, `BartMachineSurvival`, `BartMachineCompetingRisks`, `BartMachineRecurrent` and `BartMachineHurdle`), whose results are
`NamedArrays`: arrays named as in R.
<!-- end only -->
<!-- only erlang -->
Each takes the covariates as a table, its responses and one map of options: those of `bartmachine:default_options/0` for every forest it builds and
those of `bartmachine:default_wrapper_options/0` for what is its own. The results are maps from R's names to lists, a matrix being a list of rows.
<!-- end only -->
<!-- only ruby -->
In {{lang}} they are `BartMachine.bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent` and `bart_machine_hurdle`. Each takes the covariates as a
Hash of columns, its responses and the options of `BartMachine.bart_machine` that set the prior and the chains (`num_trees:`, `num_samples:`, `seed:`, ...),
with the same defaults (but the sparse prior, which is off for causal effects); their results are Hashes of Arrays under R's names (a matrix is an Array of rows).
<!-- end only -->
<!-- only javascript -->
In {{lang}} they are `bm.bartMachineCausal`, `bm.bartMachineSurvival`, `bm.bartMachineCompetingRisks`, `bm.bartMachineRecurrent` and `bm.bartMachineHurdle`. They take the options of `bm.bartMachine`
that set the prior and the chains (`numTrees`, `numSamples`, `seed`, ...), with the same defaults (but the sparse prior, which is off for causal effects); as above, `numChains: 4` stands for R's 4 cores.
Their results are objects under R's names, with a `Float64Array` for a vector and a `Matrix` for a matrix.
<!-- end only -->
<!-- only go rust java php erlang javascript -->
Their files are version 3 of the model file, which R reads too.
<!-- end only -->
<!-- only go rust erlang -->
R prints its tables with a common number of decimals per column, which {{column}} (from the section on intervals) gives; {{table_text}} writes a table
as R prints a data frame:
<!-- end only -->

<!-- only erlang -->
<!-- helper -->
```erlang
Pad = fun(S) -> string:pad(S, 9, leading) end,
RTable = fun(RowNames, Columns) ->
    Header = lists:join(" ", [Pad("") | [Pad(Name) || {Name, _} <- Columns]]),
    RowsText = [lists:join(" ", [Pad(Row) | [Pad(lists:nth(I, Values)) || {_, Values} <- Columns]])
                || {I, Row} <- lists:zip(lists:seq(1, length(RowNames)), RowNames)],
    lists:flatten(lists:join("\n", [Header | RowsText]))
end,
Integer = fun(V) -> integer_to_list(round(V)) end,
ok.
```
<!-- end only -->
<!-- only java -->
In {{lang}} they are built by `Bart.bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`, `bartMachineRecurrent` and `bartMachineHurdle`. Each derives data from the
user's, fits one or more ordinary BART models to them and summarizes their posterior draws, all in the C++ engine. As above, `numChains(4)` makes the
numbers R's, whose vignette runs on four cores.
<!-- end only -->
<!-- only swift -->
The models are built by `Bart.bartMachineCausal`, `Bart.bartMachineSurvival`, `Bart.bartMachineCompetingRisks`, `Bart.bartMachineRecurrent` and `Bart.bartMachineHurdle`. As above, `numChains = 4` makes the numbers
R's, whose vignette runs on four cores.
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
fn table_text(row_names: &[String], columns: &[(&str, Vec<String>)]) -> String {
    let mut text = format!("{:>9}", "");
    for (name, _) in columns {
        text += &format!(" {name:>9}");
    }
    for (i, row) in row_names.iter().enumerate() {
        text += &format!("\n{row:>9}");
        for (_, values) in columns {
            text += &format!(" {:>9}", values[i]);
        }
    }
    text
}
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
type NamedColumn struct {
	Name   string
	Values []string
}

func TableText(rowNames []string, columns ...NamedColumn) string {
	text := fmt.Sprintf("%9s", "")
	for _, c := range columns {
		text += fmt.Sprintf(" %9s", c.Name)
	}
	for i, row := range rowNames {
		text += fmt.Sprintf("\n%9s", row)
		for _, c := range columns {
			text += fmt.Sprintf(" %9s", c.Values[i])
		}
	}
	return text
}

func Format(values []float64) []string {
	out := make([]string, len(values))
	for i, v := range values {
		out[i] = strconv.FormatFloat(v, 'f', -1, 64)
	}
	return out
}
```
<!-- end only -->
<!-- only go rust java erlang swift -->

<!-- end only -->
<!-- only swift -->
### Causal effects
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Causal effects
<!-- end only -->

The effects are estimated as Hill (2011) proposed: the response surface $f(\mathbf{x}, z)$ is a BART model with the treatment as one more covariate,
every unit is predicted under treatment and under control, and the differences $f(\mathbf{x}_i, 1) - f(\mathbf{x}_i, 0)$ of the posterior draws are
draws of the individual effects. Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect
on the treated (ATT) and on the controls {{go rust java csharp php erlang ruby javascript swift python matlab: (ATC);}} {{stata: (ATC), in
`e(estimates)`;}} they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated propensity score as a
covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A binary response is fit
by classification {{go csharp: (`WrapperOptions.Binary`),}} {{rust: (`WrapperOptions::binary(true)`),}} {{java: (`WrapperOptions.Builder.binary(true)`),}} {{php: (`binary: true` of `WrapperOptions`),}} {{erlang: (`binary => true`),}} {{ruby javascript: (`binary: true`),}} {{swift: (``WrapperOptions/binary``),}} {{python: (`binary=True`),}} {{matlab: (`'Binary'`),}} {{stata: (`binary`),}} and the
effects are then differences of probabilities.

A binary treatment $z$ whose effect grows with $x_2$, and a confounder $x_1$ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). {{go rust java csharp php erlang ruby javascript swift matlab stata: The model}} {{python: `bm.bart_machine_causal`}}
builds a forest for the outcome, with the treatment and an estimated propensity score as covariates, and one for the propensity score; the effects are
differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose propensity score is far from those of the other group
are flagged (the rule "sd"):

<!-- only stata -->
```stata
import delimited using "`data'/causal.csv", clear
bart_machine_causal y z x1 x2, seed(1) num_chains(4) threads(`threads') name(causal) nolog
display "n = " e(N) " (" e(num_treated) " treated); overlap rule sd flags " e(num_flagged) " units"
```
<!-- end only -->
<!-- only matlab -->
```matlab
causalData = readCsv(fullfile(DATA, 'causal.csv'));
causal = bartmachine.bartMachineCausal(struct('x1', causalData.x1, 'x2', causalData.x2), causalData.z, causalData.y, 'Seed', 1, 'NumChains', 4);
s = summaryValues(causal);
fprintf('n = %d (%d treated), propensity score as covariate: estimated\n', s.num_units, s.num_treated);
fprintf('overlap rule "sd" flags %d units\n', s.num_flagged);
estimates = [s.estimates, s.num_averaged(:)];   % ATE, ATT, ATC: estimate, sd, lower, upper, n
names = {'ATE', 'ATT', 'ATC'};
for i = 1:3, fprintf('%s %8.3f %8.4f %8.3f %8.3f %4d\n', names{i}, estimates(i, :)); end
check(4120, 'estimates', reshape(estimates', 1, [])); check(4120, 'treated', s.num_treated); check(4120, 'flagged', s.num_flagged);
```

<!-- end only -->
<!-- only python -->
```python
causal_data = pd.read_csv(DATA / "causal.csv")
X = causal_data[["x1", "x2"]]
causal = bm.bart_machine_causal(X, causal_data["z"], causal_data["y"], seed=1, num_chains=4)
s = causal.summary_values()
print(f"n = {int(s['num_units'][0])} ({int(s['num_treated'][0])} treated), propensity score as covariate: estimated")
print(f"overlap rule \"sd\" flags {int(s['num_flagged'][0])} units")
estimates = pd.DataFrame(causal.estimates)
check(4120, estimates=estimates[["estimate", "sd", "lower", "upper", "n"]].to_numpy(), treated=s["num_treated"], flagged=s["num_flagged"])
estimates.round({"estimate": 3, "sd": 4, "lower": 3, "upper": 3})
```
<!-- end only -->
<!-- only javascript -->
```js
const causalData = readCsv(`${DATA}/causal.csv`);
let causal = await bm.bartMachineCausal({ x1: causalData.x1, x2: causalData.x2 }, causalData.z, causalData.y, { seed: 1, numChains: 4 });
const causalSummary = causal.summaryValues();
console.log(`n = ${causalSummary.num_units[0]} (${causalSummary.num_treated[0]} treated), propensity score as covariate: estimated`);
console.log(`overlap rule "sd" flags ${causalSummary.num_flagged[0]} units`);
const estimateRows = (e) => e.estimand.map((_, i) => [e.estimate[i], e.sd[i], e.lower[i], e.upper[i], e.n[i]]);
let causalEstimates = estimateRows(causal.estimates());
check(4120, { estimates: causalEstimates.flat(), treated: causalSummary.num_treated, flagged: causalSummary.num_flagged });
console.table(Object.fromEntries(["ATE", "ATT", "ATC"].map((name, i) => [name,
  { estimate: round(causalEstimates[i][0], 3), sd: round(causalEstimates[i][1], 4), lower: round(causalEstimates[i][2], 3),
    upper: round(causalEstimates[i][3], 3), n: causalEstimates[i][4] }])));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
CausalData = ReadCSV(filename:join(Data, "causal.csv")),
{ok, Causal} = bartmachine:bart_machine_causal(Without([<<"z">>, <<"y">>], CausalData), Column(<<"z">>, CausalData), Column(<<"y">>, CausalData),
                                      Options(1, 4, #{})),
{ok, #{estimates := Estimates, num_units := [NUnits], num_treated := [NTreated], num_flagged := [NFlagged]}} = bartmachine:summary_values(Causal),
EstimateColumn = fun(Rows, J, Digits) -> RColumn([lists:nth(J, Row) || Row <- Rows], Digits, significant) end,
Counts = [Integer(NUnits), Integer(NTreated), Integer(NUnits - NTreated)],
io:format("n = ~s (~s treated), propensity score as covariate: estimated~noverlap rule \"sd\" flags ~s units~n~s~n",
          [Integer(NUnits), Integer(NTreated), Integer(NFlagged),
           RTable(["ATE", "ATT", "ATC"], [{"estimate", EstimateColumn(Estimates, 1, 4)}, {"sd", EstimateColumn(Estimates, 2, 4)},
                                          {"lower_95", EstimateColumn(Estimates, 3, 4)}, {"upper_95", EstimateColumn(Estimates, 4, 4)},
                                          {"n", Counts}])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let causal_data = read_csv(&data.join("causal.csv"));
let x = causal_data.without(&["z", "y"]).table()?;
let wrapper = bartmachine::WrapperOptions::new();
let causal = options.clone().seed(1).num_chains(4).bart_machine_causal(&x, &causal_data.numbers("z"), &causal_data.numbers("y"), &wrapper)?;
let summary = causal.summary_values()?;
let estimates = summary["estimates"].to_matrix();
let n = summary["num_units"].values[0];
let treated = summary["num_treated"].values[0];
println!("n = {n} ({treated} treated), propensity score as covariate: estimated");
println!("overlap rule \"sd\" flags {} units", summary["num_flagged"].values[0]);
let names = ["ATE", "ATT", "ATC"].map(String::from);
let counts = vec![format!("{n}"), format!("{treated}"), format!("{}", n - treated)];
println!(
    "{}",
    table_text(&names, &[
        ("estimate", column(estimates.column(0), 4, true)),
        ("sd", column(estimates.column(1), 4, true)),
        ("lower_95", column(estimates.column(2), 4, true)),
        ("upper_95", column(estimates.column(3), 4, true)),
        ("n", counts.clone()),
    ])
);
```
<!-- end only -->
<!-- only go -->
```go
causalData := ReadCSV(filepath.Join(data, "causal.csv"))
causal := Must(bartmachine.BartMachineCausal(ctx, causalData.Without("z", "y").Table(), causalData.Column("z").Numbers, causalData.Column("y").Numbers,
	options(1, 4), nil))
summary := Must(causal.SummaryValues())
estimates := summary.Get("estimates").Matrix()
n, treated := summary.Values("num_units")[0], summary.Values("num_treated")[0]
fmt.Printf("n = %g (%g treated), propensity score as covariate: estimated\n", n, treated)
fmt.Printf("overlap rule \"sd\" flags %g units\n", summary.Values("num_flagged")[0])
estimands := []string{"ATE", "ATT", "ATC"}
counts := Format([]float64{n, treated, n - treated})
fmt.Println(TableText(estimands, NamedColumn{"estimate", RColumn(estimates.Col(0), 4, true)}, NamedColumn{"sd", RColumn(estimates.Col(1), 4, true)},
	NamedColumn{"lower_95", RColumn(estimates.Col(2), 4, true)}, NamedColumn{"upper_95", RColumn(estimates.Col(3), 4, true)}, NamedColumn{"n", counts}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4120 -->
<!-- end only -->
<!-- only swift -->
```swift
let causalData = try Frame.read(data.appendingPathComponent("causal.csv"))
var wrapperFits = BartOptions()
(wrapperFits.numChains, wrapperFits.seed) = (4, 1)
let causal = try Bart.bartMachineCausal(try causalData.without("z", "y").table(), treatment: causalData.numbers("z"), y: causalData.numbers("y"),
                                        options: wrapperFits, run: run)
let causalSummary = try causal.summaryValues()
let causalEstimates = try causalSummary.matrix("estimates") // ATE, ATT, ATC by mean, sd, lower, upper
let causalUnits = Int(try causalSummary.scalar("num_units")), causalTreated = Int(try causalSummary.scalar("num_treated"))
let unitCounts = [causalUnits, causalTreated, causalUnits - causalTreated]
let estimands = ["ATE", "ATT", "ATC"]
func pad(_ text: String, _ width: Int) -> String { String(repeating: " ", count: max(0, width - text.count)) + text }
print("causal effects of a binary treatment (continuous response)")
print("n = \(causalUnits) (\(causalTreated) treated), propensity score as covariate: estimated")
print("overlap rule \"sd\" flags \(Int(try causalSummary.scalar("num_flagged"))) units\n")
print(" estimand estimate      sd lower_95 upper_95   n")
for i in 0..<3 {
    print(pad(estimands[i], 9), pad(Report.round(causalEstimates[i, 0], 3), 8), pad(Report.round(causalEstimates[i, 1], 5), 7),
          pad(Report.round(causalEstimates[i, 2], 3), 8), pad(Report.round(causalEstimates[i, 3], 3), 8), pad(String(unitCounts[i]), 3))
}
```
<!-- end only -->
<!-- only php -->
```php
$causalData = Frame::read("$data/causal.csv");
$wrapperFits = new Options(numChains: 4, seed: 1);
$causal = Bart::bartMachineCausal($causalData->without('z', 'y')->table(), $causalData->numbers('z'), $causalData->numbers('y'), $wrapperFits,
    numThreads: $threads);
$causalSummary = $causal->summaryValues();
$estimates = $causalSummary['estimates']; // a Matrix: ATE, ATT, ATC by mean, sd, lower, upper
$units = (int) $causalSummary->scalar('num_units');
$treated = (int) $causalSummary->scalar('num_treated');
$unitCounts = [$units, $treated, $units - $treated];
$estimands = ['ATE', 'ATT', 'ATC'];
echo "causal effects of a binary treatment (continuous response)\n";
echo "n = $units ($treated treated), propensity score as covariate: estimated\n";
printf("overlap rule \"sd\" flags %d units\n\n", $causalSummary->scalar('num_flagged'));
echo " estimand estimate      sd lower_95 upper_95   n\n";
foreach ($estimands as $i => $estimand) {
    printf("%9s %8s %7s %8s %8s %3d\n", $estimand, Report::round($estimates->get($i, 0), 3), Report::round($estimates->get($i, 1), 5),
        Report::round($estimates->get($i, 2), 3), Report::round($estimates->get($i, 3), 3), $unitCounts[$i]);
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame causalData = Frame.Read(Path.Combine(data, "causal.csv"));
var wrapperFits = new BartOptions { NumChains = 4, Seed = 1 };
WrapperModel causal = Bart.BartMachineCausal(causalData.Without("z", "y").Table(), causalData.Numbers("z"), causalData.Numbers("y"), wrapperFits,
    numThreads: threads);
NamedArrays causalSummary = causal.SummaryValues();
double[,] estimates = causalSummary.Matrix("estimates"); // ATE, ATT, ATC by mean, sd, lower, upper
int units = (int)causalSummary.Scalar("num_units"), treated = (int)causalSummary.Scalar("num_treated");
int[] unitCounts = [units, treated, units - treated];
string[] estimands = ["ATE", "ATT", "ATC"];
Console.WriteLine("causal effects of a binary treatment (continuous response)");
Console.WriteLine($"n = {units} ({treated} treated), propensity score as covariate: estimated");
Console.WriteLine($"overlap rule \"sd\" flags {(int)causalSummary.Scalar("num_flagged")} units\n");
Console.WriteLine(" estimand estimate      sd lower_95 upper_95   n");
for (int i = 0; i < 3; i++)
{
    Console.WriteLine($"{estimands[i],9} {Report.Round(estimates[i, 0], 3),8} {Report.Round(estimates[i, 1], 5),7} {Report.Round(estimates[i, 2], 3),8} "
        + $"{Report.Round(estimates[i, 3], 3),8} {unitCounts[i],3}");
}
```
<!-- end only -->
<!-- only java -->
```java
Frame causalData = Frame.read(data.resolve("causal.csv"));
BartOptions wrapperFits = BartOptions.builder().numChains(4).seed(1).build();
WrapperModel causal = Bart.bartMachineCausal(causalData.without("z", "y").table(), causalData.numbers("z"), causalData.numbers("y"),
        wrapperFits, WrapperOptions.defaults(), run);
Results causalSummary = causal.summaryValues();
Matrix estimates = causalSummary.matrix("estimates"); // ATE, ATT, ATC by mean, sd, lower, upper
int units = (int) causalSummary.scalar("num_units"), treated = (int) causalSummary.scalar("num_treated");
int[] unitCounts = {units, treated, units - treated};
System.out.println("causal effects of a binary treatment (continuous response)");
System.out.printf("n = %d (%d treated), propensity score as covariate: estimated%n", units, treated);
System.out.printf("overlap rule \"sd\" flags %d units%n%n", (int) causalSummary.scalar("num_flagged"));
System.out.println(" estimand estimate      sd lower_95 upper_95   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%9s %8s %7s %8s %8s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.round(estimates.get(i, 0), 3),
            Report.round(estimates.get(i, 1), 5), Report.round(estimates.get(i, 2), 3), Report.round(estimates.get(i, 3), 3), unitCounts[i]);
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only matlab -->
The effect of the treatment is $1 + x_2$, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits;
`estimates(causal)` gives them as a table (a struct in Octave), here printed with broom's names:
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift matlab -->

<!-- end only -->
<!-- only matlab -->
```matlab
fprintf('%-4s %10s %10s %10s %10s %4s\n', 'term', 'estimate', 'std.error', 'conf.low', 'conf.high', 'n');
for i = 1:3, fprintf('%-4s %10.7g %10.7g %10.7g %10.7g %4d\n', names{i}, estimates(i, :)); end
check(4153, 'tidy', reshape(estimates', 1, []));
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python stata -->
The effect of the treatment is $1 + x_2$, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits;
{{javascript: in {{lang}} `causal.estimates()` is an object of columns,}} {{python: in {{lang}} it is `pd.DataFrame(causal.estimates)`,}} here {{go
rust java csharp php erlang ruby swift stata: the same table:}} {{javascript: as a table with broom's names:}} {{python: with broom's column names:}}
<!-- end only -->

<!-- only stata -->
```stata
matrix list e(estimates), format(%10.7f)
```
<!-- end only -->
<!-- only python -->
```python
tidy = estimates.rename(columns={"estimand": "term", "sd": "std.error", "lower": "conf.low", "upper": "conf.high"})
check(4153, tidy=tidy[["estimate", "std.error", "conf.low", "conf.high", "n"]].to_numpy())
tidy
```
<!-- end only -->
<!-- only javascript -->
```js
check(4153, { tidy: causalEstimates.flat() });
console.table(["ATE", "ATT", "ATC"].map((term, i) => ({ term, estimate: causalEstimates[i][0], "std.error": causalEstimates[i][1],
  "conf.low": causalEstimates[i][2], "conf.high": causalEstimates[i][3], n: causalEstimates[i][4] })));
```
<!-- end only -->
<!-- only ruby -->
```ruby
check(4153, tidy: estimates.flatten)
puts format("%-4s %10s %10s %10s %10s %4s", "term", "estimate", "std.error", "conf.low", "conf.high", "n")
e["estimand"].each_with_index { |name, i| puts format("%-4s %10.7g %10.7g %10.7g %10.7g %4d", name, *estimates[i]) }
```
<!-- end only -->
<!-- only erlang -->
```erlang
io:format("~s~n", [RTable(["ATE", "ATT", "ATC"], [{"estimate", EstimateColumn(Estimates, 1, 7)}, {"std.error", EstimateColumn(Estimates, 2, 7)},
                                                 {"conf.low", EstimateColumn(Estimates, 3, 7)}, {"conf.high", EstimateColumn(Estimates, 4, 7)},
                                                 {"n", Counts}])]).
```
<!-- end only -->
<!-- only rust -->
```rust
println!(
    "{}",
    table_text(&names, &[
        ("estimate", column(estimates.column(0), 7, true)),
        ("std.error", column(estimates.column(1), 7, true)),
        ("conf.low", column(estimates.column(2), 7, true)),
        ("conf.high", column(estimates.column(3), 7, true)),
        ("n", counts),
    ])
);
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(TableText(estimands, NamedColumn{"estimate", RColumn(estimates.Col(0), 7, true)}, NamedColumn{"std.error", RColumn(estimates.Col(1), 7, true)},
	NamedColumn{"conf.low", RColumn(estimates.Col(2), 7, true)}, NamedColumn{"conf.high", RColumn(estimates.Col(3), 7, true)}, NamedColumn{"n", counts}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4153 -->
<!-- end only -->
<!-- only swift -->
```swift
print("term  estimate  std.error  conf.low conf.high   n")
for i in 0..<3 {
    print(estimands[i] + " ", pad(Report.signif(causalEstimates[i, 0], 7), 9), pad(Report.round(causalEstimates[i, 1], 8), 10),
          pad(Report.signif(causalEstimates[i, 2], 7), 9), pad(Report.signif(causalEstimates[i, 3], 7), 9), pad(String(unitCounts[i]), 3))
}
```
<!-- end only -->
<!-- only php -->
```php
echo "term  estimate  std.error  conf.low conf.high   n\n";
foreach ($estimands as $i => $estimand) {
    printf("%-4s %9s %10s %9s %9s %3d\n", $estimand, Report::signif($estimates->get($i, 0), 7), Report::round($estimates->get($i, 1), 8),
        Report::signif($estimates->get($i, 2), 7), Report::signif($estimates->get($i, 3), 7), $unitCounts[$i]);
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine("term  estimate  std.error  conf.low conf.high   n");
for (int i = 0; i < 3; i++)
{
    Console.WriteLine($"{estimands[i],-4} {Report.Signif(estimates[i, 0], 7),9} {Report.Round(estimates[i, 1], 8),10} {Report.Signif(estimates[i, 2], 7),9} "
        + $"{Report.Signif(estimates[i, 3], 7),9} {unitCounts[i],3}");
}
```
<!-- end only -->
<!-- only java -->
```java
System.out.println("term  estimate  std.error  conf.low conf.high   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%-4s %9s %10s %9s %9s %3d%n", List.of("ATE", "ATT", "ATC").get(i), Report.signif(estimates.get(i, 0), 7),
            Report.round(estimates.get(i, 1), 8), Report.signif(estimates.get(i, 2), 7), Report.signif(estimates.get(i, 3), 7), unitCounts[i]);
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only stata -->
`predict` with `cate` gives the individual effects.
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift stata -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
{{causal_effects}} gives the individual effects at new rows, and {{fit_results}} those at the training rows (`cate_mean`, `cate_lower`, ...). {{java: `fitResults()` also holds `cate_sd` and the draws (`cate_draws`).}}
<!-- end only -->
<!-- only python matlab -->
{{causal_predict}} gives the individual effects at new rows, and {{causal_fit_results}} those at the training rows (`cate_mean`, `cate_lower`,
{{python: ...,}} {{matlab: ...)}} and their {{python: draws, `cate_draws`).}} {{matlab: draws (`cate_draws`).}}
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause {{go: (`WrapperOptions.OverlapRule`: `OverlapSD`}}
{{rust: (`overlap_rule`: `OverlapRule::Sd`}} {{java: (`WrapperOptions.Builder.overlapRule`: `SD`}} {{csharp: (`WrapperOptions.OverlapRule`: `Sd`}}
{{php: (`overlapRule`: `'sd'`}} {{erlang: (`overlap_rule`: `sd`}} {{ruby: (`overlap_rule: "sd"`}} {{javascript: (`overlapRule: "sd"`}} {{swift: (``WrapperOptions/overlapRule``: `.sd`}} {{python: (`overlap_rule="sd"`}} {{matlab: (`'OverlapRule'`: `'sd'`}} {{stata: (`overlap_rule(sd)`}} or
{{overlap_rule_chisq}}), and are left out of the averages with {{exclude_flagged}}.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here ({{sparse_off}}), in the model of the
response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the prior can
give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at their stated
rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is large, so set
{{sparse_on}} if you expect one of the two. When treatment was more likely for units with a higher expected response, the default overestimated
absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

<!-- only go rust java csharp php erlang ruby javascript swift python -->
| Average effect | Sparse prior | Bias | RMSE | Coverage | Found |
|---|---|---|---|---|---|
| 0 | off (default) | 0.025 (0.005) | 0.176 | 96.4% | 3.6% |
| | on | 0.016 (0.003) | 0.112 | 99.2% | 0.8% |
| 0.5 | off (default) | -0.010 (0.005) | 0.185 | 95.1% | 72.7% |
| | on | -0.060 (0.006) | 0.211 | 92.4% | 51.6% |
| 1.5 | off (default) | -0.019 (0.006) | 0.190 | 95.3% | 100.0% |
| | on | -0.014 (0.005) | 0.177 | 95.9% | 99.8% |

<!-- end only -->
<!-- only matlab -->
```
Average effect  Sparse prior            Bias   RMSE  Coverage   Found
---------------------------------------------------------------------
0               off (default)  0.025 (0.005)  0.176     96.4%    3.6%
                on             0.016 (0.003)  0.112     99.2%    0.8%
0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7%
                on            -0.060 (0.006)  0.211     92.4%   51.6%
1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0%
                on            -0.014 (0.005)  0.177     95.9%   99.8%
```

<!-- end only -->
<!-- only stata -->
<!-- smcl:     Average effect  Sparse prior            Bias   RMSE  Coverage   Found -->
<!-- smcl:     --------------------------------------------------------------------- -->
<!-- smcl:     0               off (default)  0.025 (0.005)  0.176     96.4%    3.6% -->
<!-- smcl:                     on             0.016 (0.003)  0.112     99.2%    0.8% -->
<!-- smcl:     0.5             off (default) -0.010 (0.005)  0.185     95.1%   72.7% -->
<!-- smcl:                     on            -0.060 (0.006)  0.211     92.4%   51.6% -->
<!-- smcl:     1.5             off (default) -0.019 (0.006)  0.190     95.3%  100.0% -->
<!-- smcl:                     on            -0.014 (0.005)  0.177     95.9%   99.8% -->

<!-- end only -->
Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared, covariates that the adjustment balances, and no unmeasured confounder. {{check_causal_assumptions}} looks at the first two, and says for the third, which no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average effect (ATE), and the observed covariates as benchmarks:

<!-- only go -->
```go
assuming := bartmachine.DefaultCausalAssumptionsOptions()
assuming.Seed = bartmachine.Seed(1)
assumptions := Must(causal.CheckCausalAssumptions(ctx, causalData.Without("z", "y").Table(), assuming))
difference, weighted := columnOfTests(assumptions.Balance.Difference), columnOfTests(assumptions.Balance.WeightedDifference)
fmt.Printf("%9s %12s %19s\n", "covariate", "difference", "weighted_difference")
for i, covariate := range assumptions.Balance.Covariate {
	fmt.Printf("%9s %12s %19s\n", covariate, difference[i], weighted[i])
}
ate := assumptions.Sensitivity // its first row
fmt.Println("\nestimate    lower strength_estimate strength_interval")
fmt.Printf("%v %v %17v %17v\n\n", R7(ate.Estimate[0]), R7(ate.Lower[0]), R7(ate.StrengthEstimate[0]), R7(ate.StrengthInterval[0]))
b := assumptions.Benchmarks
difference, effect, bias := columnOfTests(b.Difference), columnOfTests(b.Effect), columnOfTests(b.Bias)
fmt.Printf("%9s %11s %9s %11s\n", "covariate", "difference", "effect", "bias")
for i, covariate := range b.Covariate {
	fmt.Printf("%9s %11s %9s %11s\n", covariate, difference[i], effect[i], bias[i])
}
SavePNG("causal_sensitivity.png", assumptions.Figures.Sensitivity, nil, 800, 600)
```
<!-- output -->
<!-- R: 4199 4208 4216 -->

<!-- end only -->
<!-- only rust -->
```rust
let assumptions = causal.check_causal_assumptions(&x, &bartmachine::CausalAssumptionsOptions::new().seed(1))?;
let balance = &assumptions.balance;
let (difference, weighted) = (test_column(&balance.difference), test_column(&balance.weighted_difference));
println!("{:>9} {:>12} {:>19}", "covariate", "difference", "weighted_difference");
for (i, covariate) in balance.covariate.iter().enumerate() {
    println!("{covariate:>9} {:>12} {:>19}", difference[i], weighted[i]);
}
let ate = &assumptions.sensitivity; // its first row
println!("\nestimate    lower strength_estimate strength_interval");
println!("{} {} {:>17} {:>17}\n", r7(ate.estimate[0]), r7(ate.lower[0]), r7(ate.strength_estimate[0]), r7(ate.strength_interval[0]));
let benchmarks = &assumptions.benchmarks;
let (difference, effect, bias) = (test_column(&benchmarks.difference), test_column(&benchmarks.effect), test_column(&benchmarks.bias));
println!("{:>9} {:>11} {:>9} {:>11}", "covariate", "difference", "effect", "bias");
for (i, covariate) in benchmarks.covariate.iter().enumerate() {
    println!("{covariate:>9} {:>11} {:>9} {:>11}", difference[i], effect[i], bias[i]);
}
std::fs::write("causal_sensitivity.png", assumptions.figures.as_ref().unwrap().sensitivity.png(800, 600, 1.0)?)?;
```
<!-- output -->
<!-- R: 4199 4208 4216 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4199 -->
```java
ModelCheck assumptions = causal.checkCausalAssumptions(causalData.without("z", "y").table(), checking, run);
CheckTable balance = assumptions.balance();
List<String> difference = Tests.column(Arrays.stream(balance.numbers("difference")));
List<String> weightedDifference = Tests.column(Arrays.stream(balance.numbers("weighted_difference")));
System.out.printf("%9s %12s %19s%n", "covariate", "difference", "weighted_difference");
for (int i = 0; i < balance.rows(); i++) {
    System.out.printf("%9s %12s %19s%n", balance.texts("covariate").get(i), difference.get(i), weightedDifference.get(i));
}
```
<!-- output -->

<!-- R: 4208 -->
```java
CheckTable sensitivity = assumptions.sensitivity(); // its first row is the ATE
for (String column : List.of("estimate", "lower", "strength_estimate", "strength_interval")) {
    System.out.printf("%17s %s%n", column, Report.signif(sensitivity.numbers(column)[0], 7));
}
```
<!-- output -->

<!-- R: 4216 -->
```java
CheckTable benchmarks = assumptions.benchmarks();
List<List<String>> strengths = Stream.of("difference", "effect", "bias").map(c -> Tests.column(Arrays.stream(benchmarks.numbers(c)))).toList();
System.out.printf("%9s %11s %9s %11s%n", "covariate", "difference", "effect", "bias");
for (int i = 0; i < benchmarks.rows(); i++) {
    System.out.printf("%9s %11s %9s %11s%n", benchmarks.texts("covariate").get(i), strengths.get(0).get(i), strengths.get(1).get(i), strengths.get(2).get(i));
}
assumptions.figures().get("sensitivity").savePng(figures.resolve("causal_sensitivity.png"), 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4199 -->
```csharp
ModelCheck assumptions = causal.CheckCausalAssumptions(causalData.Without("z", "y").Table(), checking, threads);
CheckTable balance = assumptions.Balance!;
Console.WriteLine($"{"covariate",9} {"difference",12} {"weighted_difference",19}");
for (int i = 0; i < balance.Rows; i++)
{
    Console.WriteLine($"{balance.Texts("covariate")[i],9} {balance.Numbers("difference")[i],12:F9} {balance.Numbers("weighted_difference")[i],19:F9}");
}
```
<!-- output -->

<!-- R: 4208 -->
```csharp
CheckTable sensitivity = assumptions.Sensitivity!; // its first row is the ATE
foreach (string column in new[] { "estimate", "lower", "strength_estimate", "strength_interval" })
{
    Console.WriteLine($"{column,17} {Report.Signif(sensitivity.Numbers(column)[0], 7)}");
}
```
<!-- output -->

<!-- R: 4216 -->
```csharp
CheckTable benchmarks = assumptions.Benchmarks!;
Console.WriteLine($"{"covariate",9} {"difference",11} {"effect",9} {"bias",11}");
for (int i = 0; i < benchmarks.Rows; i++)
{
    Console.WriteLine($"{benchmarks.Texts("covariate")[i],9} {benchmarks.Numbers("difference")[i],11:F8} {benchmarks.Numbers("effect")[i],9:F7} "
        + $"{benchmarks.Numbers("bias")[i],11:F8}");
}
assumptions.Figures["sensitivity"].SavePng(Path.Combine(figures, "causal_sensitivity.png"), 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4199 -->
```php
$assumptions = $causal->checkCausalAssumptions($causalData->without('z', 'y')->table(), seed: 1, numThreads: $threads);
printf("%9s %12s %19s\n", 'covariate', 'difference', 'weighted_difference');
foreach ($assumptions->balance as $row) {
    printf("%9s %12.9f %19.9f\n", $row['covariate'], $row['difference'], $row['weighted_difference']);
}
```
<!-- output -->

<!-- R: 4208 -->
```php
$ate = $assumptions->sensitivity[0];
foreach (['estimate', 'lower', 'strength_estimate', 'strength_interval'] as $column) {
    printf("%17s %s\n", $column, Report::signif($ate[$column], 7));
}
```
<!-- output -->

<!-- R: 4216 -->
```php
printf("%9s %11s %9s %11s\n", 'covariate', 'difference', 'effect', 'bias');
foreach ($assumptions->benchmarks as $row) {
    printf("%9s %11.8f %9.7f %11.8f\n", $row['covariate'], $row['difference'], $row['effect'], $row['bias']);
}
$assumptions->figures['sensitivity']->savePng("$figures/causal_sensitivity.png", 600, 450);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{balance := Balance, sensitivity := Sensitivity, benchmarks := Benchmarks, figures := #{sensitivity := SensitivityPlot}}} =
    bartmachine:check_causal_assumptions(Causal, Without([<<"z">>, <<"y">>], CausalData), #{seed => 1}),
#{covariate := Balanced, difference := Differences, weighted_difference := WeightedDifferences} = Balance,
io:format("~9s ~12s ~19s~n", ["covariate", "difference", "weighted_difference"]),
[io:format("~9s ~12s ~19s~n", [Name, Difference, Weighted])
 || {Name, Difference, Weighted} <- lists:zip3(Balanced, TestColumn(Differences), TestColumn(WeightedDifferences))],
%% the first row is the average effect of all units (ATE)
Ate = [Show(R7(hd(maps:get(Key, Sensitivity)))) || Key <- [estimate, lower, strength_estimate, strength_interval]],
io:format("~n~8s ~8s ~17s ~17s~n", ["estimate", "lower", "strength_estimate", "strength_interval"]),
io:format("~8s ~8s ~17s ~17s~n~n", Ate),
#{covariate := Observed, difference := ObservedDifferences, effect := Effects, bias := Biases} = Benchmarks,
io:format("~9s ~11s ~9s ~11s~n", ["covariate", "difference", "effect", "bias"]),
[io:format("~9s ~11s ~9s ~11s~n", [Name, Difference, Effect, Bias])
 || {{Name, Difference}, {Effect, Bias}} <- lists:zip(lists:zip(Observed, TestColumn(ObservedDifferences)),
                                                      lists:zip(TestColumn(Effects), TestColumn(Biases)))],
Save("causal_sensitivity.png", {ok, SensitivityPlot}, 800, 600).
```
<!-- output -->
<!-- R: 4199 4208 4216 -->

<!-- end only -->
<!-- only ruby -->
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

<!-- end only -->
<!-- only javascript -->
```js
const assumptions = await causal.checkCausalAssumptions({ x1: causalData.x1, x2: causalData.x2 }, { seed: 1 });
const ate = assumptions.sensitivity[0];
check(4199, { balance: assumptions.balance.flatMap((t) => [t.difference, t.weighted_difference]) });
check(4208, { sensitivity: [ate.estimate, ate.lower, ate.strength_estimate, ate.strength_interval] });
check(4216, { benchmarks: assumptions.benchmarks.flatMap((t) => [t.difference, t.effect, t.bias]) });
showColumns(assumptions.balance, ["covariate", "difference", "weighted_difference"]);
console.log("");
showColumns([ate], ["estimate", "lower", "strength_estimate", "strength_interval"]);
console.log("");
showColumns(assumptions.benchmarks, ["covariate", "difference", "effect", "bias"]);
await assumptions.figures.sensitivity.save("images/causal_sensitivity.png", { width: 800, height: 600 });
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4199 -->
```swift
let assumptions = try causal.checkCausalAssumptions(training: try causalData.without("z", "y").table(), seed: 1, run: run)
let balance = assumptions.balance!
printColumns([("covariate", try balance.texts("covariate")), ("difference", sevenDigits(try balance.numbers("difference"))),
              ("weighted_difference", sevenDigits(try balance.numbers("weighted_difference")))])
```
<!-- output -->

<!-- R: 4208 -->
```swift
// the first row: the average effect of all units (ATE)
printColumns(try ["estimate", "lower", "strength_estimate", "strength_interval"].map { ($0, sevenDigits([try assumptions.sensitivity!.numbers($0)[0]])) })
```
<!-- output -->

<!-- R: 4216 -->
```swift
let benchmarks = assumptions.benchmarks!
printColumns([("covariate", try benchmarks.texts("covariate"))]
             + (try ["difference", "effect", "bias"].map { ($0, sevenDigits(try benchmarks.numbers($0))) }))
try Report.save(assumptions.figures["sensitivity"]!, "causal_sensitivity.png", 800, 600)
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
assumptions = causal.check_causal_assumptions(X, seed=1, plot=False)
check(4199, balance=pd.DataFrame(assumptions.balance)[["difference", "weighted_difference"]].to_numpy())
print(r_table(assumptions.balance, ["covariate", "difference", "weighted_difference"]))
```
<!-- R: 4199 -->

```python
ate = {name: values[:1] for name, values in assumptions.sensitivity.items()}   # the first row: the average effect
strength = ["estimate", "lower", "strength_estimate", "strength_interval"]
check(4208, sensitivity=[ate[name][0] for name in strength])
print(r_table(ate, strength))
```
<!-- R: 4208 -->

```python
check(4216, benchmarks=pd.DataFrame(assumptions.benchmarks)[["difference", "effect", "bias"]].to_numpy())
print(r_table(assumptions.benchmarks, ["covariate", "difference", "effect", "bias"]))
assumptions.figures["sensitivity"].draw();
```
<!-- R: 4216 -->

<!-- end only -->
<!-- only matlab -->
```matlab
assumptions = checkCausalAssumptions(causal, struct('x1', causalData.x1, 'x2', causalData.x2), 'Seed', 1, 'Plot', false);
b = assumptions.Balance;
fprintf('%9s %12s %19s\n', 'covariate', 'difference', 'weighted_difference');
for i = 1:2, fprintf('%9s %12.9f %19.9f\n', b.covariate{i}, b.difference(i), b.weighted_difference(i)); end
check(4199, 'balance', [b.difference, b.weighted_difference]');

s = assumptions.Sensitivity;
ate = [s.estimate(1), s.lower(1), s.strength_estimate(1), s.strength_interval(1)];   % the first row: ATE
fprintf('\n%8s %8s %17s %17s\n', 'estimate', 'lower', 'strength_estimate', 'strength_interval');
fprintf('%8.7g %8.7g %17.7g %17.7g\n', ate);
check(4208, 'sensitivity', ate);

b = assumptions.Benchmarks;
fprintf('\n%9s %11s %9s %11s\n', 'covariate', 'difference', 'effect', 'bias');
for i = 1:2, fprintf('%9s %11.8f %9.7f %11.8f\n', b.covariate{i}, b.difference(i), b.effect(i), b.bias(i)); end
check(4216, 'benchmarks', [b.difference, b.effect, b.bias]');
plot(assumptions, 'sensitivity');
```
<!-- R: 4199 4208 4216 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than it is. Before weighting, the means of $x_1$ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07, below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and* change the response by 0.75 standard deviations for each of its own. The observed $x_1$ has 0.61 and 0.53, so a confounder stronger than the strongest observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

<!-- only go rust erlang -->
![Sensitivity of the average effect to an unmeasured confounder](vignette/causal_sensitivity.png)

<!-- end only -->
<!-- only java csharp php -->
![Sensitivity of the average effect to an unmeasured confounder](vignette-figures/causal_sensitivity.png)

<!-- end only -->
<!-- only swift -->
![Sensitivity of the average effect to an unmeasured confounder](causal_sensitivity.png)

<!-- end only -->
<!-- only javascript -->
![Sensitivity of the average effect to an unmeasured confounder](images/causal_sensitivity.png)

<!-- end only -->
<!-- only ruby -->
![Sensitivity of the average effect to an unmeasured confounder](images/vignette_causal_sensitivity.png)

<!-- end only -->
In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The points are the observed covariates.

<!-- only swift -->
### Bayesian causal forests
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Bayesian causal forests
<!-- end only -->

{{bart_machine_bcf}} fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020), $Y = \mu(\mathbf{x}, \hat\pi) + b(\mathbf{x})Z + \varepsilon$ for a binary treatment $Z$, in one Gibbs sampler with two forests. The forest of the effect $b(\mathbf{x})$ has 50 shallow trees ($\alpha = 0.25$, $\beta = 3$), and its leaf updates weight each row by $Z^2$, so only treated rows inform it. The propensity score $\hat\pi$, estimated by a probit bartMachine unless it is given, is a predictor of $\mu$. In R the function for causal effects offers it too, as `method = "bcf"`; here it is this function that gives the same results.

On the data of *Causal effects*, $f(\mathbf{x}, 0) = \mu(\mathbf{x})$ and $f(\mathbf{x}, 1) = \mu(\mathbf{x}) + b(\mathbf{x})$, whose second forest shrinks the effect toward homogeneity. The averages and the overlap flags are as there:

<!-- only go -->
```go
ofForest := func(seed int32, numChains int) *bartmachine.Options {
	o := bartmachine.DefaultBCFModelOptions() // R's: more trees and a longer burn-in
	o.NumThreads, o.Seed, o.NumChains = numThreads, bartmachine.Seed(seed), numChains
	return o
}
bcf := Must(bartmachine.BartMachineBcf(ctx, causalData.Without("z", "y").Table(), causalData.Column("z").Numbers, causalData.Column("y").Numbers, ofForest(1, 4), nil))
fmt.Println(Must(bcf.Summary()))
```
<!-- output -->
<!-- R: 4252 -->

<!-- end only -->
<!-- only rust -->
```rust
let of_forest = |seed: i32, num_chains: usize| Options::for_bcf().num_threads(num_threads).seed(seed).num_chains(num_chains); // R's: more trees, a longer burn-in
let x_causal = causal_data.without(&["z", "y"]).table()?;
let bcf = of_forest(1, 4).bart_machine_bcf(&x_causal, &causal_data.numbers("z"), &causal_data.numbers("y"), &bartmachine::BcfOptions::new())?;
println!("{}", bcf.summary()?);
```
<!-- output -->
<!-- R: 4252 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4252 -->
```java
Frame causalAgain = Frame.read(data.resolve("causal.csv"));
BcfModel bcf = Bart.bartMachineBcf(causalAgain.without("z", "y").table(), causalAgain.numbers("z"), causalAgain.numbers("y"),
        BcfModel.defaultOptions().toBuilder().numChains(4).seed(1).build(), BcfOptions.defaults(), run);
System.out.println(bcf.summary());
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4252 -->
```csharp
Frame causalAgain = Frame.Read(Path.Combine(data, "causal.csv"));
BcfModel bcf = Bart.BartMachineBcf(causalAgain.Without("z", "y").Table(), causalAgain.Numbers("z"), causalAgain.Numbers("y"),
    BcfModel.DefaultOptions with { NumChains = 4, Seed = 1 }, numThreads: threads);
Console.WriteLine(bcf.Summary());
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4252 -->
```php
$causalAgain = Frame::read("$data/causal.csv");
$bcf = Bart::bartMachineBcf($causalAgain->without('z', 'y')->table(), $causalAgain->numbers('z'), $causalAgain->numbers('y'),
    BcfModel::defaultOptions()->with(numChains: 4, seed: 1), null, $threads);
echo $bcf->summary(), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, Bcf} = bartmachine:bart_machine_bcf(Without([<<"z">>, <<"y">>], CausalData), Column(<<"z">>, CausalData), Column(<<"y">>, CausalData), Options(1, 4, #{})),
ok = bartmachine:print(Bcf).
```
<!-- output -->
<!-- R: 4252 -->

<!-- end only -->
<!-- only ruby -->
```ruby
causal_data = read("causal.csv")
bcf = BartMachine.bart_machine_bcf(causal_data.slice("x1", "x2"), causal_data["z"], causal_data["y"], seed: 1, num_chains: 4, num_threads: THREADS)
check(4252, estimates: bcf.estimates.values_at("estimate", "sd", "lower", "upper", "n").transpose, treated: bcf.summary_values["num_treated"],
            flagged: bcf.summary_values["num_flagged"])
puts bcf
```

<!-- end only -->
<!-- only javascript -->
```js
const causalAgain = readCsv(`${DATA}/causal.csv`);
const bcf = await bm.bartMachineBcf(without(causalAgain, "z", "y"), causalAgain.z, causalAgain.y, { seed: 1, numChains: 4 });
const bcfEstimates = bcf.estimates(), { num_treated: bcfTreated, num_flagged: bcfFlagged } = bcf.summaryValues();
check(4252, { estimates: range(0, 3).flatMap((i) => ["estimate", "sd", "lower", "upper", "n"].map((name) => bcfEstimates[name][i])), treated: bcfTreated, flagged: bcfFlagged });
console.log(bcf.summary().trimEnd());
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4252 -->
```swift
let causalAgain = try Frame.read(data.appendingPathComponent("causal.csv"))
var forestOptions = BcfModel.defaultOptions   // R's: more trees and a longer burn-in
(forestOptions.numChains, forestOptions.seed) = (4, 1)
let bcf = try Bart.bartMachineBcf(try causalAgain.without("z", "y").table(), treatment: causalAgain.numbers("z"), y: causalAgain.numbers("y"),
                                  options: forestOptions, run: run)
print(try bcf.summary())
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
causal_data = pd.read_csv(DATA / "causal.csv")
bcf = bm.bart_machine_bcf(causal_data[["x1", "x2"]], causal_data["z"], causal_data["y"], seed=1, num_chains=4)
e, values = bcf.estimates, bcf.summary_values()
check(4252, estimates=np.column_stack([e[name] for name in ("estimate", "sd", "lower", "upper", "n")]), treated=values["num_treated"], flagged=values["num_flagged"])
print(bcf)
```
<!-- R: 4252 -->

<!-- end only -->
<!-- only matlab -->
```matlab
causalAgain = readCsv(fullfile(DATA, 'causal.csv'));
bcf = bartmachine.bartMachineBcf(rmfield(causalAgain, {'z', 'y'}), causalAgain.z, causalAgain.y, 'Seed', 1, 'NumChains', 4);
disp(bcf);
bcfValues = summaryValues(bcf);
check(4252, 'estimates', [bcfValues.estimates, bcfValues.num_averaged(:)]'); check(4252, 'treated', bcfValues.num_treated);
check(4252, 'flagged', bcfValues.num_flagged);
```
<!-- R: 4252 -->

<!-- end only -->
<!-- only stata -->
```stata
import delimited using "`data'/causal.csv", clear
bart_machine_bcf y z x1 x2, seed(1) num_chains(4) threads(`threads') name(bcf) nolog
```
<!-- R: 4252 -->

<!-- end only -->
The second example has the true propensity scores (500 rows drawn by R with `set.seed(5)`). The 0.025, 0.5 and 0.975 quantiles of the draws of the average effect:

<!-- only go -->
```go
bcfData := ReadCSV(filepath.Join(data, "bcf.csv"))
known := bartmachine.DefaultBCFOptions()
known.Propensity = bcfData.Column("propensity").Numbers
forest := Must(bartmachine.BartMachineBcf(ctx, bcfData.Without("propensity", "z", "y").Table(), bcfData.Column("z").Numbers, bcfData.Column("y").Numbers, ofForest(5, 1), known))
fmt.Println(strings.Join(RColumn(Quantiles(Must(forest.SummaryValues()).Values("ate_draws"), 0.025, 0.5, 0.975), 2, false), " "))
```
<!-- output -->
<!-- R: 4284 -->

<!-- end only -->
<!-- only rust -->
```rust
let bcf_data = read_csv(&data.join("bcf.csv"));
let known = bartmachine::BcfOptions::new().propensity(bcf_data.numbers("propensity"));
let x_bcf = bcf_data.without(&["propensity", "z", "y"]).table()?;
let forest = of_forest(5, 1).bart_machine_bcf(&x_bcf, &bcf_data.numbers("z"), &bcf_data.numbers("y"), &known)?;
println!("{}", column(&quantiles(&forest.summary_values()?["ate_draws"].values, &[0.025, 0.5, 0.975]), 2, false).join(" "));
```
<!-- output -->
<!-- R: 4284 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4284 -->
```java
Frame bcfData = Frame.read(data.resolve("bcf.csv"));
BcfModel forest = Bart.bartMachineBcf(bcfData.without("propensity", "z", "y").table(), bcfData.numbers("z"), bcfData.numbers("y"),
        BcfModel.defaultOptions().toBuilder().numChains(1).seed(5).build(), BcfOptions.builder().propensityScores(bcfData.numbers("propensity")).build(), run);
System.out.println(Rounded.vector(2, Quantiles.of(forest.summaryValues().get("ate_draws"), new double[] {0.025, 0.5, 0.975})));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4284 -->
```csharp
Frame bcfData = Frame.Read(Path.Combine(data, "bcf.csv"));
BcfModel forest = Bart.BartMachineBcf(bcfData.Without("propensity", "z", "y").Table(), bcfData.Numbers("z"), bcfData.Numbers("y"),
    BcfModel.DefaultOptions with { NumChains = 1, Seed = 5 }, new BcfOptions { PropensityScores = bcfData.Numbers("propensity") }, threads);
Console.WriteLine(Rounded.Vector(2, Report.Quantiles(forest.SummaryValues().Vector("ate_draws"), [0.025, 0.5, 0.975])));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4284 -->
```php
$bcfData = Frame::read("$data/bcf.csv");
$forest = Bart::bartMachineBcf($bcfData->without('propensity', 'z', 'y')->table(), $bcfData->numbers('z'), $bcfData->numbers('y'),
    BcfModel::defaultOptions()->with(numChains: 1, seed: 5), new BcfOptions(propensity: $bcfData->numbers('propensity')), $threads);
echo Rounded::vector(2, Report::quantiles($forest->summaryValues()->values('ate_draws'), [0.025, 0.5, 0.975])), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
BcfData = ReadCSV(filename:join(Data, "bcf.csv")),
{ok, Forest} = bartmachine:bart_machine_bcf(Without([<<"propensity">>, <<"z">>, <<"y">>], BcfData), Column(<<"z">>, BcfData), Column(<<"y">>, BcfData),
                                            Options(5, 1, #{propensity => Column(<<"propensity">>, BcfData)})),
{ok, #{ate_draws := AteDraws}} = bartmachine:summary_values(Forest),
io:format("~s~n", [lists:join(" ", RColumn([Quantile(AteDraws, P) || P <- [0.025, 0.5, 0.975]], 2, decimals))]).
```
<!-- output -->
<!-- R: 4284 -->

<!-- end only -->
<!-- only ruby -->
```ruby
effects_data = read("bcf.csv")
forest = BartMachine.bart_machine_bcf(effects_data.slice("x1", "x2"), effects_data["z"], effects_data["y"], propensity: effects_data["propensity"], seed: 5,
                                      num_chains: 1, num_threads: THREADS)
ate = [0.025, 0.5, 0.975].map { |p| quantile(forest.summary_values["ate_draws"], p) }
check(4284, ate: ate)
p ate.map { |v| v.round(2) }
```

<!-- end only -->
<!-- only javascript -->
```js
const bcfData = readCsv(`${DATA}/bcf.csv`);
const forest = await bm.bartMachineBcf(without(bcfData, "propensity", "z", "y"), bcfData.z, bcfData.y, { propensity: bcfData.propensity, seed: 5, numChains: 1 });
const ate = [0.025, 0.5, 0.975].map((p) => quantile([...forest.summaryValues().ate_draws], p));
check(4284, { ate });
console.log(round(ate, 2));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4284 -->
```swift
let bcfData = try Frame.read(data.appendingPathComponent("bcf.csv"))
var known = BcfOptions()
known.propensity = bcfData.numbers("propensity")
(forestOptions.numChains, forestOptions.seed) = (1, 5)
let forest = try Bart.bartMachineBcf(try bcfData.without("propensity", "z", "y").table(), treatment: bcfData.numbers("z"), y: bcfData.numbers("y"),
                                     options: forestOptions, bcfOptions: known, run: run)
print(rounded(2, Report.quantiles(try forest.summaryValues().vector("ate_draws"), [0.025, 0.5, 0.975])))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
effects_data = pd.read_csv(DATA / "bcf.csv")
forest = bm.bart_machine_bcf(effects_data[["x1", "x2"]], effects_data["z"], effects_data["y"], propensity=effects_data["propensity"], seed=5, num_chains=1)
ate = np.quantile(forest.summary_values()["ate_draws"], [0.025, 0.5, 0.975])
check(4284, ate=ate)
ate.round(2)
```
<!-- R: 4284 -->

<!-- end only -->
<!-- only matlab -->
```matlab
bcfData = readCsv(fullfile(DATA, 'bcf.csv'));
forest = bartmachine.bartMachineBcf(rmfield(bcfData, {'propensity', 'z', 'y'}), bcfData.z, bcfData.y, 'Propensity', bcfData.propensity, 'Seed', 5, 'NumChains', 1);
ate = quantile7(getfield(summaryValues(forest), 'ate_draws'), [0.025 0.5 0.975]);
fprintf('%.2f ', ate); fprintf('\n');
check(4284, 'ate', ate);
```
<!-- R: 4284 -->

<!-- end only -->
<!-- only stata -->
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

<!-- end only -->
{{bcf_effects}} gives the effects at new rows:

<!-- only go -->
```go
twoRows := bartmachine.NewTable().Numbers("x1", []float64{0.5, 0.5}).Numbers("x2", []float64{0.1, 0.9})
fmt.Println(strings.Join(RColumn(Must(forest.BcfEffects(ctx, twoRows, []float64{0.5, 0.5}, 0.95)).Values("cate_mean"), 2, false), " "))
```
<!-- output -->
<!-- R: 4299 -->

<!-- end only -->
<!-- only rust -->
```rust
let two_rows = Table::new().numbers("x1", vec![0.5; 2])?.numbers("x2", vec![0.1, 0.9])?;
println!("{}", column(&forest.bcf_effects(&two_rows, Some(&[0.5, 0.5]), 0.95)?["cate_mean"].values, 2, false).join(" "));
```
<!-- output -->
<!-- R: 4299 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4299 -->
```java
DataTable twoRows = DataTable.builder().numbers("x1", new double[] {0.5, 0.5}).numbers("x2", new double[] {0.1, 0.9}).build();
System.out.println(Rounded.vector(2, forest.bcfEffects(twoRows, new double[] {0.5, 0.5}, 0.95, run).get("cate_mean")));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4299 -->
```csharp
BartData twoRows = new() { { "x1", [0.5, 0.5] }, { "x2", [0.1, 0.9] } };
Console.WriteLine(Rounded.Vector(2, forest.BcfEffects(twoRows, [0.5, 0.5]).Vector("cate_mean")));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4299 -->
```php
$twoRows = DataTable::builder()->numbers('x1', [0.5, 0.5])->numbers('x2', [0.1, 0.9])->build();
echo Rounded::vector(2, $forest->bcfEffects($twoRows, [0.5, 0.5])['cate_mean']), "\n";
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{cate_mean := Effects}} = bartmachine:bcf_effects(Forest, [{x1, [0.5, 0.5]}, {x2, [0.1, 0.9]}], #{propensity => [0.5, 0.5]}),
io:format("~s~n", [lists:join(" ", RColumn(Effects, 2, decimals))]).
```
<!-- output -->
<!-- R: 4299 -->

<!-- end only -->
<!-- only ruby -->
```ruby
effects = forest.bcf_effects({ "x1" => [0.5, 0.5], "x2" => [0.1, 0.9] }, propensity: [0.5, 0.5])["cate_mean"]
check(4299, effects: effects)
p effects.map { |v| v.round(2) }
```

<!-- end only -->
<!-- only javascript -->
```js
const bcfAtNew = await forest.bcfEffects({ x1: [0.5, 0.5], x2: [0.1, 0.9] }, { propensity: [0.5, 0.5] });
check(4299, { effects: bcfAtNew.cate_mean });
console.log(round(bcfAtNew.cate_mean, 2));
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4299 -->
```swift
let twoRows = try DataTable(rows: [[0.5, 0.1], [0.5, 0.9]], names: ["x1", "x2"])
print(rounded(2, try forest.bcfEffects(twoRows, propensity: [0.5, 0.5]).vector("cate_mean")))
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
effects = forest.bcf_effects(pd.DataFrame({"x1": 0.5, "x2": [0.1, 0.9]}), propensity=[0.5, 0.5])["cate_mean"]
check(4299, effects=effects)
effects.round(2)
```
<!-- R: 4299 -->

<!-- end only -->
<!-- only matlab -->
```matlab
effects = bcfEffects(forest, struct('x1', [0.5; 0.5], 'x2', [0.1; 0.9]), 'Propensity', [0.5; 0.5]);
fprintf('%.2f ', effects.cate_mean); fprintf('\n');
check(4299, 'effects', effects.cate_mean);
```
<!-- R: 4299 -->

<!-- end only -->
<!-- only stata -->
```stata
drop if _n > 2
replace x1 = 0.5
replace x2 = cond(_n == 1, 0.1, 0.9)
replace propensity = 0.5
predict effect, cate propensity(propensity)
list x1 x2 effect
```
<!-- R: 4299 -->

<!-- end only -->
The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

<!-- only swift -->
### Survival times
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Survival times

<!-- end only -->
Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or {{go rust java csharp php erlang ruby javascript swift matlab
stata: a given number of}} {{python: `num_time_points`}} quantiles of {{go rust java csharp php erlang ruby javascript swift python stata: them,}}
{{matlab: them (`'NumTimePoints'`),}} form a grid $t_1 < \dots < t_K$. Every subject becomes a record for each grid time up to its own, with the
response 1 at its time if it had the event then and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the
discrete hazard $h(t_j \mid \mathbf{x}) = \Phi(f(t_j, \mathbf{x}))$ without assuming proportional hazards, and every posterior draw of $f$ gives one
of the survival function $S(t_j \mid \mathbf{x}) = \prod_{l \leq j} (1 - h(t_l \mid \mathbf{x}))$.

<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like {{go
rust java csharp php erlang ruby javascript swift python: `Pima.te`;}} {{matlab: `Pima.te` (by `loadLung`; its column `ph.ecog` is `ph_ecog` here);}}
as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model {{python: (`bm.bart_machine_survival`)}} is a discrete-time probit model on a grid of 20 times, with the time as a covariate:
<!-- end only -->
<!-- only stata -->
The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times (`num_time_points(20)`), with the time as a covariate. `predict` gives the survival probability at a time of the grid
(`survival(#)`), the median survival time and the restricted mean survival time (RMST) up to a horizon (`rmst_horizon()`) with its credible interval. The hazard ratio of two sets of rows is [`bart_machine_hazard_ratio`](help:bart_machine_hazard_ratio), and the standard deviation of the RMST and the interval of the median are given by [`bartmachine_curves`](help:bartmachine_curves).
<!-- end only -->

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
lung = loadLung(DATA);
keep = ~isnan(lung.time) & ~isnan(lung.status) & ~isnan(lung.age) & ~isnan(lung.sex) & ~isnan(lung.ph_ecog);
lungX = struct('age', lung.age(keep), 'sex', lung.sex(keep), 'ph_ecog', lung.ph_ecog(keep));
surv = bartmachine.bartMachineSurvival(lungX, lung.time(keep), double(lung.status(keep) == 2), 'NumTimePoints', 20, 'Seed', 1, 'NumThreads', 4);
curves = predict(surv, struct('age', [62; 62], 'sex', [1; 2], 'ph_ecog', [1; 1]), 'RmstHorizon', 365);
fprintf('%7g', curves.times(1:6)); fprintf('\n');
fprintf('%7.3f%7.3f%7.3f%7.3f%7.3f%7.3f\n', curves.survival_mean(1:6, :));
check(4325, 'times', curves.times(1:6)); check(4325, 'survival', reshape(curves.survival_mean(1:6, :), 1, []));
```
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
LUNG_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
LUNG_SHA256 = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
lung_file = DATA / "downloaded" / "lung.csv"
if not lung_file.exists():
    lung_file.parent.mkdir(exist_ok=True)
    urllib.request.urlretrieve(LUNG_URL, lung_file)
digest = hashlib.sha256(lung_file.read_bytes()).hexdigest()
if digest != LUNG_SHA256:
    raise RuntimeError(f"{LUNG_URL} has changed: SHA-256 {digest}, expected {LUNG_SHA256}")
lung = pd.read_csv(lung_file).drop(columns="rownames")
lung = lung[["time", "status", "age", "sex", "ph.ecog"]].dropna().reset_index(drop=True)
```

```python
X = lung[["age", "sex", "ph.ecog"]]
surv = bm.bart_machine_survival(X, lung["time"], (lung["status"] == 2).astype(int), num_time_points=20, seed=1, num_threads=4)
new = pd.DataFrame({"age": [62, 62], "sex": [1, 2], "ph.ecog": [1, 1]})
curves = surv.predict(new, rmst_horizon=365)
survival = pd.DataFrame(curves["survival_mean"][:6].T, columns=[f"{t:g}" for t in curves["times"][:6]])
check(4325, times=curves["times"][:6], survival=curves["survival_mean"][:6].T)
survival.round(3)
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
const LUNG_URL = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
const LUNG_SHA256 = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
const lungFile = `${DATA}/downloaded/lung.csv`;
if (!existsSync(lungFile)) {
  mkdirSync(`${DATA}/downloaded`, { recursive: true });
  const response = await fetch(LUNG_URL);
  if (!response.ok) throw new Error(`${LUNG_URL}: ${response.status}`);
  writeFileSync(lungFile, Buffer.from(await response.arrayBuffer()));
}
const lungDigest = createHash("sha256").update(readFileSync(lungFile)).digest("hex");
if (lungDigest !== LUNG_SHA256) throw new Error(`${LUNG_URL} has changed: SHA-256 ${lungDigest}, expected ${LUNG_SHA256}`);
const lungAll = readCsv(lungFile);
const lung = complete({ time: lungAll.time, status: lungAll.status, age: lungAll.age, sex: lungAll.sex, "ph.ecog": lungAll["ph.ecog"] });
```

```js
const lungX = { age: lung.age, sex: lung.sex, "ph.ecog": lung["ph.ecog"] };
const surv = await bm.bartMachineSurvival(lungX, lung.time, lung.status.map((v) => Number(v === 2)), { numTimePoints: 20, seed: 1, numThreads: 4 });
const curves = await surv.predict({ age: [62, 62], sex: [1, 2], "ph.ecog": [1, 1] }, { rmstHorizon: 365 });
const firstTimes = Array.from(curves.times.slice(0, 6));
const survivalRows = [0, 1].map((r) => range(0, 6).map((j) => curves.survival_mean.get(j, r)));
check(4325, { times: firstTimes, survival: survivalRows.flat() });
console.log(firstTimes.join(" "));
for (const row of survivalRows) console.log(round(row, 3).join(" "));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
LungFile = filename:join([Data, "downloaded", "lung.csv"]),
LungURL = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv",
filelib:is_file(LungFile) orelse begin
    ok = filelib:ensure_dir(LungFile),
    os:cmd("curl -sSfL -o '" ++ LungFile ++ "' '" ++ LungURL ++ "'"),
    filelib:is_file(LungFile) orelse error({cannot_download, LungURL})
end,
{ok, LungBytes} = file:read_file(LungFile),
LungSHA = binary:encode_hex(crypto:hash(sha256, LungBytes), lowercase),
LungSHA =:= <<"4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6">>
    orelse error({not_the_data_of_r, LungFile, LungURL, LungSHA}),
LungAll = Without([<<"rownames">>, <<"inst">>, <<"ph.karno">>, <<"pat.karno">>, <<"meal.cal">>, <<"wt.loss">>], ReadCSV(LungFile)),
LungComplete = [I || I <- lists:seq(1, length(Column(<<"time">>, LungAll))),
                     not lists:any(fun({_, Values}) -> lists:nth(I, Values) =:= nan end, LungAll)],
Lung = Rows(LungComplete, LungAll),
XLung = Without([<<"time">>, <<"status">>], Lung),
{ok, Surv} = bartmachine:bart_machine_survival(XLung, Column(<<"time">>, Lung), [case S of 2.0 -> 1; _ -> 0 end || S <- Column(<<"status">>, Lung)],
                                      Options(1, 0, #{num_threads => 4, num_time_points => 20})),
NewPatients = [{<<"age">>, [62, 62]}, {<<"sex">>, [1, 2]}, {<<"ph.ecog">>, [1, 1]}],
{ok, Curves} = bartmachine:predict(Surv, NewPatients, #{rmst_horizon => 365}),
#{times := Times, survival_mean := SurvivalRows} = Curves,
First6 = fun(L) -> lists:sublist(L, 6) end,
io:format("~s~n", [lists:join(" ", [Show(T) || T <- First6(Times)])]),
[io:format("[~b,] ~s~n", [I, lists:join(" ", RColumn(First6([lists:nth(I, Row) || Row <- SurvivalRows]), 3, decimals))]) || I <- [1, 2]],
ok.
```
<!-- end only -->
<!-- only rust -->
<!-- helper -->
```rust
fn lung(data: &Path) -> Frame {
    let file = data.join("downloaded/lung.csv");
    let url = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
    if !file.exists() {
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        let fetched = std::process::Command::new("curl").args(["-sSfL", "-o"]).arg(&file).arg(url).status().unwrap();
        assert!(fetched.success(), "could not download {url}");
    }
    let expected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
    let output = std::process::Command::new("sha256sum").arg(&file).output().unwrap();
    let found = String::from_utf8(output.stdout).unwrap().split_whitespace().next().unwrap_or("").to_string();
    assert!(found == expected, "{} (from {url}) has the SHA-256 {found}, not {expected}: these are not the data of R's vignette", file.display());
    let all = read_csv(&file).without(&["rownames"]);
    let used = all.without(&["inst", "ph.karno", "pat.karno", "meal.cal", "wt.loss"]);
    let complete: Vec<usize> = (0..used.num_rows()).filter(|&i| !used.is_missing(i)).collect();
    used.rows(&complete)
}
```

```rust
let lung_data = lung(&data);
let x = lung_data.without(&["time", "status"]).table()?;
let event: Vec<i32> = lung_data.numbers("status").iter().map(|&s| i32::from(s == 2.0)).collect();
let surv = options.clone().seed(1).num_threads(4).bart_machine_survival(&x, &lung_data.numbers("time"), &event, &wrapper.clone().num_time_points(20))?;
let new = Table::new().numbers("age", vec![62.0, 62.0])?.numbers("sex", vec![1.0, 2.0])?.numbers("ph.ecog", vec![1.0, 1.0])?;
let curves = surv.predict_survival(&new, Some(365.0), 0.95)?;
let times = &curves["times"].values;
let k = times.len();
let survival = &curves["survival_mean"].values; // a column per new row
println!("{}", times[..6].iter().map(|t| format!("{t}")).collect::<Vec<_>>().join(" "));
for i in 0..2 {
    println!("[{},] {}", i + 1, column(&survival[i * k..i * k + 6], 3, false).join(" "));
}
```
<!-- end only -->
<!-- only go -->
<!-- helper -->
```go
func Lung(data string) Frame {
	file := filepath.Join(data, "downloaded", "lung.csv")
	url := "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
	if _, err := os.Stat(file); err != nil {
		response := Must(http.Get(url))
		defer response.Body.Close()
		if response.StatusCode != http.StatusOK {
			panic(url + ": " + response.Status)
		}
		if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
			panic(err)
		}
		if err := os.WriteFile(file, Must(io.ReadAll(response.Body)), 0o644); err != nil {
			panic(err)
		}
	}
	sum := sha256.Sum256(Must(os.ReadFile(file)))
	expected := "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
	if found := hex.EncodeToString(sum[:]); found != expected {
		panic(file + " (from " + url + ") has the SHA-256 " + found + ", not " + expected + ": these are not the data of R's vignette")
	}
	used := ReadCSV(file).Without("rownames", "inst", "ph.karno", "pat.karno", "meal.cal", "wt.loss")
	var complete []int
	for i := range used.NumRows() {
		if !used.IsMissing(i) {
			complete = append(complete, i)
		}
	}
	return used.Rows(complete)
}
```
<!-- end only -->
<!-- only go ruby javascript matlab -->

<!-- end only -->
<!-- only go -->
```go
lung := Lung(data)
event := make([]int32, lung.NumRows())
for i, s := range lung.Column("status").Numbers {
	if s == 2 {
		event[i] = 1
	}
}
grid20 := bartmachine.DefaultWrapperOptions()
grid20.NumTimePoints = 20
surv := Must(bartmachine.BartMachineSurvival(ctx, lung.Without("time", "status").Table(), lung.Column("time").Numbers, event,
	options(1, 0, onFourThreads), grid20))
patients := bartmachine.NewTable().Numbers("age", []float64{62, 62}).Numbers("sex", []float64{1, 2}).Numbers("ph.ecog", []float64{1, 1})
curves := Must(surv.PredictSurvival(ctx, patients, 365, 0.95))
times := curves.Values("times")
survival := curves.Get("survival_mean").Matrix() // a column per patient
fmt.Println(strings.Join(Format(times[:6]), " "))
for i := range 2 {
	fmt.Printf("[%d,] %s\n", i+1, strings.Join(RColumn(survival.Col(i)[:6], 3, false), " "))
}
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only java -->
<!-- helper -->
```java
Path lungFile = data.resolve("downloaded/lung.csv");
String lungUrl = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
String lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
if (!Files.exists(lungFile)) {
    Files.createDirectories(lungFile.getParent());
    HttpResponse<byte[]> got = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()
            .send(HttpRequest.newBuilder(URI.create(lungUrl)).build(), HttpResponse.BodyHandlers.ofByteArray());
    if (got.statusCode() != 200) {
        throw new IOException(lungUrl + ": HTTP " + got.statusCode());
    }
    Files.write(lungFile, got.body());
}
String lungSha256 = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(lungFile)));
if (!lungSha256.equals(lungExpected)) {
    throw new IllegalStateException(lungUrl + " has the SHA-256 " + lungSha256 + ", not " + lungExpected + ": the numbers below are R's only for those data");
}
Frame lung = Frame.read(lungFile).without("rownames");
lung = new Frame(List.of("time", "status", "age", "sex", "ph.ecog"), Stream.of("time", "status", "age", "sex", "ph.ecog")
        .map(lung::texts).toList()).completeRows();                                     // R's na.omit() of these columns
```

<!-- end only -->
<!-- only csharp -->
<!-- helper -->
```csharp
string lungFile = Path.Combine(data, "downloaded", "lung.csv");
const string lungUrl = "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv";
const string lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6";
if (!File.Exists(lungFile))
{
    Directory.CreateDirectory(Path.GetDirectoryName(lungFile)!);
    using var http = new HttpClient();
    File.WriteAllBytes(lungFile, await http.GetByteArrayAsync(lungUrl));
}
string lungSha256 = Convert.ToHexString(System.Security.Cryptography.SHA256.HashData(File.ReadAllBytes(lungFile))).ToLowerInvariant();
if (lungSha256 != lungExpected)
{
    throw new InvalidDataException($"{lungUrl} has the SHA-256 {lungSha256}, not {lungExpected}: the numbers below are R's only for those data");
}
Frame lungAll = Frame.Read(lungFile);
string[] lungColumns = ["time", "status", "age", "sex", "ph.ecog"];
Frame lung = new Frame(lungColumns.ToList(), lungColumns.Select(lungAll.Texts).ToList()).CompleteRows(); // R's na.omit() of these columns
```

<!-- end only -->
<!-- only php -->
<!-- helper -->
```php
$lungFile = "$data/downloaded/lung.csv";
$lungUrl = 'https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv';
$lungExpected = '4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6';
if (!file_exists($lungFile)) {
    is_dir(dirname($lungFile)) || mkdir(dirname($lungFile), recursive: true);
    $downloaded = file_get_contents($lungUrl);
    if ($downloaded === false) {
        throw new RuntimeException("$lungUrl could not be read");
    }
    file_put_contents($lungFile, $downloaded);
}
$lungSha256 = hash_file('sha256', $lungFile);
if ($lungSha256 !== $lungExpected) {
    throw new RuntimeException("$lungUrl has the SHA-256 $lungSha256, not $lungExpected: the numbers below are R's only for those data");
}
$lungAll = Frame::read($lungFile);
$lung = (new Frame(array_intersect_key($lungAll->columns, array_flip(['time', 'status', 'age', 'sex', 'ph.ecog']))))->completeRows(); // na.omit()
```

<!-- end only -->
<!-- only swift -->
<!-- helper -->
```swift
let lungFile = data.appendingPathComponent("downloaded/lung.csv")
let lungUrl = URL(string: "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv")!
let lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
if !FileManager.default.fileExists(atPath: lungFile.path) {
    try FileManager.default.createDirectory(at: lungFile.deletingLastPathComponent(), withIntermediateDirectories: true)
    let lungDownload = Process()
    lungDownload.executableURL = URL(fileURLWithPath: "/usr/bin/env")
    lungDownload.arguments = ["curl", "--fail", "--silent", "--show-error", "--location", "--output", lungFile.path, lungUrl.absoluteString]
    try lungDownload.run()
    lungDownload.waitUntilExit()
}
let lungHasher = Process()
lungHasher.executableURL = URL(fileURLWithPath: "/usr/bin/env")
lungHasher.arguments = FileManager.default.fileExists(atPath: "/usr/bin/sha256sum") ? ["sha256sum", lungFile.path] : ["shasum", "-a", "256", lungFile.path]
let lungHashed = Pipe()
lungHasher.standardOutput = lungHashed
try lungHasher.run()
lungHasher.waitUntilExit()
let lungSha256 = String(decoding: lungHashed.fileHandleForReading.readDataToEndOfFile(), as: UTF8.self).prefix(64)
guard lungSha256 == lungExpected else {
    fatalError("\(lungUrl) has the SHA-256 \(lungSha256), not \(lungExpected): the numbers below are R's only for those data")
}
let lungAll = try Frame.read(lungFile)
let lungColumns = ["time", "status", "age", "sex", "ph.ecog"]
let lung = Frame(names: lungColumns, values: lungColumns.map { lungAll.texts($0) }).completeRows() // R's na.omit() of these columns
```

<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4325 -->
<!-- end only -->
<!-- only swift -->
```swift
let lungX = try lung.without("time", "status").table()
var survivalOptions = WrapperOptions()
survivalOptions.numTimePoints = 20
let surv = try Bart.bartMachineSurvival(lungX, time: lung.numbers("time"), event: lung.numbers("status").map { $0 == 2 ? 1 : 0 },
                                        options: perThread, wrapperOptions: survivalOptions, run: run)
var newPatients = DataTable()
try newPatients.append("age", numbers: [62, 62])
try newPatients.append("sex", numbers: [1, 2])
try newPatients.append("ph.ecog", numbers: [1, 1])
let curves = try surv.predictSurvival(newPatients, rmstHorizon: 365, confLevel: 0.95, threads: run.threads)
let survivalGrid = try curves.vector("times")
let survivalCurves = try curves.matrix("survival_mean") // times x rows
print("     " + (0..<6).map { pad(Report.round(survivalGrid[$0], 0), 6) }.joined())
for i in 0..<2 {
    print("[\(i + 1),] " + (0..<6).map { pad(Report.round(survivalCurves[$0, i], 3), 6) }.joined())
}
```
<!-- end only -->
<!-- only php -->
```php
$lungX = $lung->without('time', 'status')->table();
$died = array_map(static fn (float $s): int => $s === 2.0 ? 1 : 0, $lung->numbers('status'));
$surv = Bart::bartMachineSurvival($lungX, $lung->numbers('time'), $died, $wrapperFits->with(numChains: 0), new WrapperOptions(numTimePoints: 20), $threads);
$newPatients = DataTable::fromColumns(['age' => [62.0, 62.0], 'sex' => [1.0, 2.0], 'ph.ecog' => [1.0, 1.0]]);
$curves = $surv->predictSurvival($newPatients, 365.0, 0.95, $threads);
$grid = $curves['times'];
$survival = $curves['survival_mean']; // a Matrix: times x rows
echo '     ', implode('', array_map(static fn (float $t): string => sprintf('%6s', Report::round($t, 0)), array_slice($grid, 0, 6))), "\n";
for ($i = 0; $i < 2; $i++) {
    echo '[', $i + 1, ',] ', implode('', array_map(static fn (int $j): string => sprintf('%6s', Report::round($survival->get($j, $i), 3)), range(0, 5))), "\n";
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
BartData lungX = lung.Without("time", "status").Table();
int[] died = lung.Numbers("status").Select(s => s == 2 ? 1 : 0).ToArray();
WrapperModel surv = Bart.BartMachineSurvival(lungX, lung.Numbers("time"), died, wrapperFits with { NumChains = 0 }, new WrapperOptions { NumTimePoints = 20 }, threads);
var newPatients = new BartData { { "age", new double[] { 62, 62 } }, { "sex", new double[] { 1, 2 } }, { "ph.ecog", new double[] { 1, 1 } } };
NamedArrays curves = surv.PredictSurvival(newPatients, rmstHorizon: 365, numThreads: threads);
double[] grid = curves.Vector("times");
double[,] survival = curves.Matrix("survival_mean"); // times x rows
Console.WriteLine("     " + string.Concat(Enumerable.Range(0, 6).Select(j => $"{Report.Round(grid[j], 0),6}")));
for (int i = 0; i < 2; i++)
{
    Console.WriteLine($"[{i + 1},] " + string.Concat(Enumerable.Range(0, 6).Select(j => $"{Report.Round(survival[j, i], 3),6}")));
}
```
<!-- end only -->
<!-- only java -->
```java
DataTable lungX = lung.without("time", "status").table();
int[] died = Arrays.stream(lung.numbers("status")).mapToInt(s -> s == 2 ? 1 : 0).toArray();
WrapperModel surv = Bart.bartMachineSurvival(lungX, lung.numbers("time"), died, wrapperFits.toBuilder().numChains(0).build(),
        WrapperOptions.builder().numTimePoints(20).build(), run);
DataTable newPatients = DataTable.builder().numbers("age", new double[] {62, 62}).numbers("sex", new double[] {1, 2})
        .numbers("ph.ecog", new double[] {1, 1}).build();
Results curves = surv.predictSurvival(newPatients, 365, 0.95, run.numThreads());
double[] grid = curves.get("times");
Matrix survival = curves.matrix("survival_mean"); // times x rows
System.out.println("     " + IntStream.range(0, 6).mapToObj(j -> String.format("%6s", Report.round(grid[j], 0))).collect(Collectors.joining()));
for (int i = 0; i < 2; i++) {
    int row = i;
    System.out.println("[" + (i + 1) + ",] " + IntStream.range(0, 6).mapToObj(j -> String.format("%6s", Report.round(survival.get(j, row), 3)))
            .collect(Collectors.joining()));
}
```
<!-- end only -->
<!-- only go rust erlang python matlab stata -->

<!-- end only -->
<!-- only python -->
```python
median_survival = pd.DataFrame({"estimate": curves["median_estimate"], "lower": curves["median_lower"], "upper": curves["median_upper"]})
check(4340, median=median_survival.to_numpy())
median_survival
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->
The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival {{stata: time, a}} time {{go rust java csharp php
erlang ruby javascript swift matlab: and its interval, which are times}} of the grid:

<!-- end only -->
<!-- only stata -->
```stata
predict median, median
list median
```
<!-- end only -->
<!-- only matlab -->
```matlab
medianSurvival = [curves.median_estimate, curves.median_lower, curves.median_upper];
disp(medianSurvival)
check(4340, 'median', reshape(medianSurvival', 1, []));
```

<!-- end only -->
<!-- only javascript -->
```js
const medianRows = [0, 1].map((i) => [curves.median_estimate[i], curves.median_lower[i], curves.median_upper[i]]);
check(4340, { median: medianRows.flat() });
console.log(medianRows);
```
<!-- end only -->
<!-- only ruby -->
```ruby
median = [0, 1].map { |i| %w[median_estimate median_lower median_upper].map { |k| curves[k][i] } }
check(4340, median: median.flatten)
median.each { |row| p row }
```
<!-- end only -->
<!-- only erlang -->
```erlang
#{median_estimate := MedianEstimate, median_lower := MedianLower, median_upper := MedianUpper} = Curves,
io:format("~s~n", [RTable(["1", "2"], [{"estimate", [Show(V) || V <- MedianEstimate]}, {"lower", [Show(V) || V <- MedianLower]},
                                       {"upper", [Show(V) || V <- MedianUpper]}])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let median = |name: &str| curves[name].values.iter().map(|v| format!("{v}")).collect::<Vec<_>>();
println!(
    "{}",
    table_text(&["1".into(), "2".into()], &[
        ("estimate", median("median_estimate")),
        ("lower", median("median_lower")),
        ("upper", median("median_upper"))
    ])
);
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(TableText([]string{"1", "2"}, NamedColumn{"estimate", Format(curves.Values("median_estimate"))},
	NamedColumn{"lower", Format(curves.Values("median_lower"))}, NamedColumn{"upper", Format(curves.Values("median_upper"))}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4340 -->
<!-- end only -->
<!-- only swift -->
```swift
print("estimate lower upper")
for i in 0..<2 {
    print(pad(Report.round(try curves.vector("median_estimate")[i], 0), 8), pad(Report.round(try curves.vector("median_lower")[i], 0), 5),
          pad(Report.round(try curves.vector("median_upper")[i], 0), 5))
}
```
<!-- end only -->
<!-- only php -->
```php
echo "estimate lower upper\n";
for ($i = 0; $i < 2; $i++) {
    printf("%8s %5s %5s\n", Report::round($curves['median_estimate'][$i], 0), Report::round($curves['median_lower'][$i], 0),
        Report::round($curves['median_upper'][$i], 0));
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine("estimate lower upper");
for (int i = 0; i < 2; i++)
{
    Console.WriteLine($"{Report.Round(curves.Vector("median_estimate")[i], 0),8} {Report.Round(curves.Vector("median_lower")[i], 0),5} "
        + $"{Report.Round(curves.Vector("median_upper")[i], 0),5}");
}
```
<!-- end only -->
<!-- only java -->
```java
System.out.println("estimate lower upper");
for (int i = 0; i < 2; i++) {
    System.out.printf("%8s %5s %5s%n", Report.round(curves.get("median_estimate")[i], 0), Report.round(curves.get("median_lower")[i], 0),
            Report.round(curves.get("median_upper")[i], 0));
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only python -->
```python
rmst = pd.DataFrame({"estimate": curves["rmst_mean"], "sd": curves["rmst_sd"], "lower": curves["rmst_lower"], "upper": curves["rmst_upper"]})
check(4348, rmst=rmst.to_numpy())
rmst.round(1)
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift matlab stata -->
The restricted mean survival time up to 365 days, the expected days alive in the first {{go rust java csharp php erlang ruby javascript swift matlab: year:}} {{stata: year, with its credible interval:}}

<!-- end only -->
<!-- only stata -->
```stata
predict rmst, rmst rmst_horizon(365)
predict rmst_lo rmst_hi, credible rmst_horizon(365)
list rmst rmst_lo rmst_hi
```
<!-- end only -->
<!-- only matlab -->
```matlab
rmst = [curves.rmst_mean, curves.rmst_sd, curves.rmst_lower, curves.rmst_upper];
disp(round(10 * rmst) / 10)
check(4348, 'rmst', reshape(rmst', 1, []));
```

<!-- end only -->
<!-- only javascript -->
```js
const rmstRows = [0, 1].map((i) => [curves.rmst_mean[i], curves.rmst_sd[i], curves.rmst_lower[i], curves.rmst_upper[i]]);
check(4348, { rmst: rmstRows.flat() });
console.log(rmstRows.map((r) => round(r, 1)));
```
<!-- end only -->
<!-- only ruby -->
```ruby
rmst = [0, 1].map { |i| %w[rmst_mean rmst_sd rmst_lower rmst_upper].map { |k| curves[k][i] } }
check(4348, rmst: rmst.flatten)
rmst.each { |row| p row.map { |v| v.round(1) } }
```
<!-- end only -->
<!-- only erlang -->
```erlang
#{rmst_mean := RmstMean, rmst_sd := RmstSd, rmst_lower := RmstLower, rmst_upper := RmstUpper} = Curves,
io:format("~s~n", [RTable(["1", "2"], [{"estimate", RColumn(RmstMean, 1, decimals)}, {"sd", RColumn(RmstSd, 1, decimals)},
                                       {"lower", RColumn(RmstLower, 1, decimals)}, {"upper", RColumn(RmstUpper, 1, decimals)}])]).
```
<!-- end only -->
<!-- only rust -->
```rust
println!(
    "{}",
    table_text(&["1".into(), "2".into()], &[
        ("estimate", column(&curves["rmst_mean"].values, 1, false)),
        ("sd", column(&curves["rmst_sd"].values, 1, false)),
        ("lower", column(&curves["rmst_lower"].values, 1, false)),
        ("upper", column(&curves["rmst_upper"].values, 1, false))
    ])
);
```
<!-- end only -->
<!-- only go -->
```go
fmt.Println(TableText([]string{"1", "2"}, NamedColumn{"estimate", RColumn(curves.Values("rmst_mean"), 1, false)},
	NamedColumn{"sd", RColumn(curves.Values("rmst_sd"), 1, false)}, NamedColumn{"lower", RColumn(curves.Values("rmst_lower"), 1, false)},
	NamedColumn{"upper", RColumn(curves.Values("rmst_upper"), 1, false)}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4348 -->
<!-- end only -->
<!-- only swift -->
```swift
print("estimate   sd lower upper")
for i in 0..<2 {
    print(pad(Report.round(try curves.vector("rmst_mean")[i], 1), 8), pad(Report.round(try curves.vector("rmst_sd")[i], 1), 4),
          pad(Report.round(try curves.vector("rmst_lower")[i], 1), 5), pad(Report.round(try curves.vector("rmst_upper")[i], 1), 5))
}
```
<!-- end only -->
<!-- only php -->
```php
echo "estimate   sd lower upper\n";
for ($i = 0; $i < 2; $i++) {
    printf("%8s %4s %5s %5s\n", Report::round($curves['rmst_mean'][$i], 1), Report::round($curves['rmst_sd'][$i], 1),
        Report::round($curves['rmst_lower'][$i], 1), Report::round($curves['rmst_upper'][$i], 1));
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Console.WriteLine("estimate   sd lower upper");
for (int i = 0; i < 2; i++)
{
    Console.WriteLine($"{Report.Round(curves.Vector("rmst_mean")[i], 1),8} {Report.Round(curves.Vector("rmst_sd")[i], 1),4} "
        + $"{Report.Round(curves.Vector("rmst_lower")[i], 1),5} {Report.Round(curves.Vector("rmst_upper")[i], 1),5}");
}
```
<!-- end only -->
<!-- only java -->
```java
System.out.println("estimate   sd lower upper");
for (int i = 0; i < 2; i++) {
    System.out.printf("%8s %4s %5s %5s%n", Report.round(curves.get("rmst_mean")[i], 1), Report.round(curves.get("rmst_sd")[i], 1),
            Report.round(curves.get("rmst_lower")[i], 1), Report.round(curves.get("rmst_upper")[i], 1));
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only matlab -->
The hazard ratio of women to men (`bartMachineHazardRatio`) compares the average hazard over all patients as women with that over all patients as men, at every
time of the grid and over the whole grid (the last row, R's row "average", shown here):
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift matlab -->

<!-- end only -->
<!-- only matlab -->
```matlab
women = lungX; women.sex(:) = 2;
men = lungX; men.sex(:) = 1;
hr = bartMachineHazardRatio(surv, women, men);
average = [hr.mean(end), hr.median(end), hr.lower(end), hr.upper(end)];
disp(average)
check(4367, 'average', average);
```
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift -->
The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last {{go rust java csharp php erlang ruby: row):}} {{javascript: value, R's row `"average"`), by `surv.bartMachineHazardRatio`:}}
{{swift: element, printed here):}}
<!-- end only -->
<!-- only python -->
The first row is a man, the second a woman, both 62 years old with ECOG score 1: their survival curves, their median survival times and intervals,
which are times of the grid, and their restricted mean survival times up to 365 days, the expected days alive in the first year. The hazard ratio of
women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid and over the whole
grid; `surv.bart_machine_hazard_ratio` gives both, and below is the ratio over the whole grid (its last element, R's row `"average"`):
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->

<!-- end only -->
<!-- only python -->
```python
hr = surv.bart_machine_hazard_ratio(X.assign(sex=2), X.assign(sex=1))
average = {name: hr[name][-1] for name in ("mean", "median", "lower", "upper")}
check(4367, average=list(average.values()))
average
```
<!-- end only -->
<!-- only javascript -->
```js
const hr = await surv.bartMachineHazardRatio({ ...lungX, sex: lungX.sex.map(() => 2) }, { ...lungX, sex: lungX.sex.map(() => 1) });
const average = ["mean", "median", "lower", "upper"].map((name) => hr[name].at(-1));
check(4367, { average });
console.log(average);
```
<!-- end only -->
<!-- only ruby -->
```ruby
hr = surv.bart_machine_hazard_ratio(x.merge("sex" => [2] * x["sex"].size), x.merge("sex" => [1] * x["sex"].size), num_threads: THREADS)
average = %w[mean median lower upper].map { |k| hr[k].last }
check(4367, average: average)
p average
```
<!-- end only -->
<!-- only erlang -->
```erlang
AsSex = fun(Sex) -> lists:keyreplace(<<"sex">>, 1, XLung, {<<"sex">>, [Sex || _ <- Column(<<"sex">>, XLung)]}) end,
{ok, #{mean := HRMean, median := HRMedian, lower := HRLower, upper := HRUpper}} = bartmachine:bart_machine_hazard_ratio(Surv, AsSex(2.0), AsSex(1.0), #{}),
io:format("~b average ~s~n", [length(Times) + 1, lists:join(" ", [Show(R7(lists:last(L))) || L <- [HRMean, HRMedian, HRLower, HRUpper]])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let with_sex = |sex: f64| -> bartmachine::Result<Table<'static>> {
    let n = lung_data.num_rows();
    Table::new().numbers("age", lung_data.numbers("age"))?.numbers("sex", vec![sex; n])?.numbers("ph.ecog", lung_data.numbers("ph.ecog"))
};
let hr = surv.bart_machine_hazard_ratio(&with_sex(2.0)?, &with_sex(1.0)?, 1, 0.95)?;
let last = |name: &str| r7(*hr[name].values.last().unwrap());
println!("{} average {} {} {} {}", k + 1, last("mean"), last("median"), last("lower"), last("upper"));
```
<!-- end only -->
<!-- only go -->
```go
withSex := func(sex float64) *bartmachine.Table {
	sexes := make([]float64, lung.NumRows())
	for i := range sexes {
		sexes[i] = sex
	}
	return bartmachine.NewTable().Numbers("age", lung.Column("age").Numbers).Numbers("sex", sexes).Numbers("ph.ecog", lung.Column("ph.ecog").Numbers)
}
hr := Must(surv.BartMachineHazardRatio(ctx, withSex(2), withSex(1), 1, 0.95))
last := func(name string) float64 { v := hr.Values(name); return R7(v[len(v)-1]) }
fmt.Println(len(times)+1, "average", last("mean"), last("median"), last("lower"), last("upper"))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab -->
<!-- R: 4367 -->
<!-- end only -->
<!-- only swift -->
```swift
var women = lung, men = lung
women.values[women.names.firstIndex(of: "sex")!] = [String?](repeating: "2", count: lung.rowCount)
men.values[men.names.firstIndex(of: "sex")!] = [String?](repeating: "1", count: lung.rowCount)
let hr = try surv.bartMachineHazardRatio(try women.without("time", "status").table(), try men.without("time", "status").table(), event: 1, confLevel: 0.95,
                              threads: run.threads)
print("   time estimate   median     lower     upper")
print("average", Report.signif(try hr.vector("mean").last!, 7), Report.signif(try hr.vector("median").last!, 7),
      Report.signif(try hr.vector("lower").last!, 7), Report.signif(try hr.vector("upper").last!, 7))
```
<!-- end only -->
<!-- only php -->
```php
$women = new Frame(array_merge($lung->columns, ['sex' => array_fill(0, $lung->rows(), '2')]));
$men = new Frame(array_merge($lung->columns, ['sex' => array_fill(0, $lung->rows(), '1')]));
$hr = $surv->bartMachineHazardRatio($women->without('time', 'status')->table(), $men->without('time', 'status')->table(), 1, 0.95, $threads);
echo "   time estimate   median     lower     upper\n";
printf("average %s %s %s %s\n", Report::signif($hr['mean'][count($hr['mean']) - 1], 7), Report::signif($hr['median'][count($hr['median']) - 1], 7),
    Report::signif($hr['lower'][count($hr['lower']) - 1], 7), Report::signif($hr['upper'][count($hr['upper']) - 1], 7));
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame women = lung.WithMissing("sex"), men = lung.WithMissing("sex");
Array.Fill(women.Texts("sex"), "2");
Array.Fill(men.Texts("sex"), "1");
NamedArrays hr = surv.BartMachineHazardRatio(women.Without("time", "status").Table(), men.Without("time", "status").Table(), numThreads: threads);
Console.WriteLine("   time estimate   median     lower     upper");
Console.WriteLine($"average {Report.Signif(hr.Vector("mean")[^1], 7)} {Report.Signif(hr.Vector("median")[^1], 7)} "
    + $"{Report.Signif(hr.Vector("lower")[^1], 7)} {Report.Signif(hr.Vector("upper")[^1], 7)}");
```
<!-- end only -->
<!-- only java -->
```java
Frame women = lung.withMissing("sex"), men = lung.withMissing("sex");
Arrays.fill(women.texts("sex"), "2");
Arrays.fill(men.texts("sex"), "1");
Results hr = surv.bartMachineHazardRatio(women.without("time", "status").table(), men.without("time", "status").table(), 1, 0.95, run.numThreads());
int last = hr.get("mean").length - 1;
System.out.println("   time estimate   median     lower     upper");
System.out.printf("average %s %s %s %s%n", Report.signif(hr.get("mean")[last], 7), Report.signif(hr.get("median")[last], 7),
        Report.signif(hr.get("lower")[last], 7), Report.signif(hr.get("upper")[last], 7));
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
Women die at about two thirds of the rate of men.

<!-- end only -->
**Checking the predictions.** {{check_survival_predictions}} predicts every patient out of fold and compares with what happened:

<!-- only go -->
```go
following := bartmachine.DefaultSurvivalPredictionsOptions()
following.Seed = bartmachine.Seed(1)
fmt.Println(Must(surv.CheckSurvivalPredictions(ctx, lung.Without("time", "status").Table(), following)))
```
<!-- output -->
<!-- R: 4380 -->

<!-- end only -->
<!-- only rust -->
```rust
println!("{}", surv.check_survival_predictions(&x, &bartmachine::SurvivalPredictionsOptions::new().seed(1))?);
```
<!-- output -->
<!-- R: 4380 -->

<!-- end only -->
<!-- only java -->
<!-- R: 4380 -->
```java
System.out.print(surv.checkSurvivalPredictions(lungX, checking, run));
```
<!-- output -->

<!-- end only -->
<!-- only csharp -->
<!-- R: 4380 -->
```csharp
Console.Write(surv.CheckSurvivalPredictions(lungX, checking, threads));
```
<!-- output -->

<!-- end only -->
<!-- only php -->
<!-- R: 4380 -->
```php
echo $surv->checkSurvivalPredictions($lungX, seed: 1, numThreads: $threads);
```
<!-- output -->

<!-- end only -->
<!-- only erlang -->
```erlang
{ok, SurvivalCheck} = bartmachine:check_survival_predictions(Surv, XLung, #{seed => 1}),
ok = bartmachine:print(SurvivalCheck).
```
<!-- output -->
<!-- R: 4380 -->

<!-- end only -->
<!-- only ruby -->
```ruby
followed = surv.check_survival_predictions(x, seed: 1, plot: false, num_threads: THREADS)
measures = followed.summary
check(4380, concordance: measures.values_at("estimate", "lower", "upper").map(&:first), brier: measures["estimate"].drop(1),
            risk_groups: followed.risk_groups.values_at("n", "observed", "expected", "statistic", "p_value").transpose)
puts followed
```

<!-- end only -->
<!-- only javascript -->
```js
const followed = await surv.checkSurvivalPredictions(lungX, { seed: 1, plot: false });
const [concordance, ...brier] = followed.summary;
check(4380, {
  concordance: [concordance.estimate, concordance.lower, concordance.upper],
  brier: brier.map((t) => t.estimate),
  risk_groups: followed.riskGroups.flatMap((t) => [t.n, t.observed, t.expected, t.statistic, t.p_value]),
});
console.log(followed.text().trimEnd());
```

<!-- end only -->
<!-- only swift -->
<!-- R: 4380 -->
```swift
print(try surv.checkSurvivalPredictions(training: lungX, seed: 1, run: run), terminator: "")
```
<!-- output -->

<!-- end only -->
<!-- only python -->
```python
followed = surv.check_survival_predictions(X, seed=1, plot=False)
measures, risk_groups = pd.DataFrame(followed.summary), pd.DataFrame(followed.risk_groups)
check(4380, concordance=measures.loc[0, ["estimate", "lower", "upper"]], brier=measures["estimate"][1:],
      risk_groups=risk_groups[["n", "observed", "expected", "statistic", "p_value"]].to_numpy())
print(followed)
```
<!-- R: 4380 -->

<!-- end only -->
<!-- only matlab -->
```matlab
survivalCheck = checkSurvivalPredictions(surv, lungX, 'Seed', 1, 'Plot', false);
disp(survivalCheck)
s = survivalCheck.Summary;   % the concordance, the Brier score, that of the Kaplan-Meier curve, and the scaled one
check(4380, 'concordance', [s.estimate(1), s.lower(1), s.upper(1)]); check(4380, 'brier', s.estimate(2:4));
g = survivalCheck.RiskGroups;
check(4380, 'risk_groups', [g.n, g.observed, g.expected, g.statistic, g.p_value]');
```
<!-- R: 4380 -->

<!-- end only -->
<!-- only stata -->
```stata
restore, preserve
check_survival_predictions, seed(1) threads(`threads') noplot nolog
```
<!-- R: 4380 -->

<!-- end only -->
The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model may separate the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle, neither significant at 5%. A plot shows the predicted curves of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but not competing risks or recurrent events.

<!-- only swift -->
### Competing risks and recurrent events
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Competing risks and recurrent events
<!-- end only -->

Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen again.

<!-- only swift -->
#### Competing risks
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Competing risks
<!-- end only -->

The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired. {{java: `predictSurvival` adds the cumulative incidence of each type of event.}}

<!-- only go rust java csharp php erlang ruby javascript swift python stata -->
With causes 1, ..., C of the event (and 0 for censoring), a forest per cause $c$ gives the probability of an event of cause $c$ at each time for the
subjects at risk who had none of the events of causes $1, \ldots, c - 1$ there (as R's {{go rust java csharp php erlang ruby javascript swift stata: `bart_machine_competing_risks`);}} {{python: `bart_machine_competing_risks`, here `bm.bart_machine_competing_risks`);}} the cumulative incidence of each cause
{{go rust java csharp php erlang ruby javascript swift: follows.}} {{python: follows. `predict` gives it as `incidence_mean`: a matrix with a row per
grid time and a column per row of the new data and cause, cause after cause.}} {{stata: follows (`predict, incidence(#)`).}} 400 subjects with
two causes whose hazards grow with $x_1$ and $x_2$ (drawn by R with {{go rust java csharp php erlang ruby swift: `set.seed(2)`):}} {{javascript: `set.seed(2)`). `predict` gives the cumulative incidence of each cause, `incidence_mean`: a row per grid time, and a column per row of the new data
and cause, cause after cause; we show the 5th, 10th and 15th grid times:}} {{python: `set.seed(2)`); we show the 5th, 10th and 15th grid times:}}
{{stata: `set.seed(2)`), on R's grid of 15 times:}}
<!-- end only -->
<!-- only matlab -->
With causes 1, ..., C of the event (and 0 for censoring), a forest per cause $c$ gives the probability of an event of cause $c$ at each time for the
subjects at risk who had none of the events of causes $1, \ldots, c - 1$ there (as R's `bart_machine_competing_risks`); the cumulative incidence of
each cause follows (`incidence_mean` of `predict`: a row per grid time, and a column per row of the new data and cause, cause after cause). 400
subjects with two causes whose hazards grow with $x_1$ and $x_2$ (drawn by R with `set.seed(2)`), at the 5th, 10th and 15th grid times:
<!-- end only -->

<!-- only stata -->
```stata
restore
import delimited using "`data'/competing_risks.csv", clear
bart_machine_competing_risks time cause x1 x2, num_time_points(15) seed(1) num_chains(4) threads(`threads') name(risks) nolog
matrix list e(times)
```
<!-- end only -->
<!-- only matlab -->
```matlab
risksData = readCsv(fullfile(DATA, 'competing_risks.csv'));
risks = bartmachine.bartMachineCompetingRisks(struct('x1', risksData.x1, 'x2', risksData.x2), risksData.time, risksData.cause, 'NumTimePoints', 15, ...
    'Seed', 1, 'NumChains', 4);
pred = predict(risks, struct('x1', [0.9; 0.1], 'x2', [0.1; 0.9]));
at = [5 10 15];
event1 = pred.incidence_mean(at, 1:2)';   % rows of the new data x grid times
event2 = pred.incidence_mean(at, 3:4)';
fprintf('event_1\n'); disp(round(1000 * event1) / 1000)
fprintf('event_2\n'); disp(round(1000 * event2) / 1000)
check(4419, 'times', pred.times(at)); check(4419, 'event_1', reshape(event1', 1, [])); check(4419, 'event_2', reshape(event2', 1, []));
```

<!-- end only -->
<!-- only python -->
```python
risks_data = pd.read_csv(DATA / "competing_risks.csv")
risks = bm.bart_machine_competing_risks(risks_data[["x1", "x2"]], risks_data["time"], risks_data["cause"], num_time_points=15, seed=1, num_chains=4)
pred = risks.predict(pd.DataFrame({"x1": [0.9, 0.1], "x2": [0.1, 0.9]}))
at = [4, 9, 14]
incidence = {f"event_{c + 1}": pd.DataFrame(pred["incidence_mean"][at, 2 * c:2 * c + 2].T, columns=[f"{t:.7g}" for t in pred["times"][at]])
             for c in range(2)}
check(4419, times=pred["times"][at], event_1=incidence["event_1"].to_numpy(), event_2=incidence["event_2"].to_numpy())
for name, table in incidence.items():
    print(name); print(table.round(3)); print()
```
<!-- end only -->
<!-- only javascript -->
```js
const risksData = readCsv(`${DATA}/competing_risks.csv`);
const risks = await bm.bartMachineCompetingRisks({ x1: risksData.x1, x2: risksData.x2 }, risksData.time, risksData.cause, { numTimePoints: 15, seed: 1, numChains: 4 });
const risksPred = await risks.predict({ x1: [0.9, 0.1], x2: [0.1, 0.9] });
const at = [4, 9, 14];
const incidence = [0, 1].map((c) => [0, 1].map((r) => at.map((j) => risksPred.incidence_mean.get(j, 2 * c + r))));
check(4419, { times: at.map((j) => risksPred.times[j]), event_1: incidence[0].flat(), event_2: incidence[1].flat() });
incidence.forEach((table, c) => console.log(`event_${c + 1}`, at.map((j) => risksPred.times[j]), table.map((row) => round(row, 3))));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
RisksData = ReadCSV(filename:join(Data, "competing_risks.csv")),
{ok, Risks} = bartmachine:bart_machine_competing_risks(Without([<<"time">>, <<"cause">>], RisksData), Column(<<"time">>, RisksData),
                                              [round(C) || C <- Column(<<"cause">>, RisksData)], Options(1, 4, #{num_time_points => 15})),
{ok, #{times := RiskTimes, incidence_mean := IncidenceRows}} = bartmachine:predict(Risks, [{x1, [0.9, 0.1]}, {x2, [0.1, 0.9]}], #{}),
Shown = fun(L) -> [lists:nth(K, L) || K <- [5, 10, 15]] end,
[begin
     io:format(", , event_~b~n~n~s~n", [C, lists:join(" ", RColumn(Shown(RiskTimes), 7, significant))]),
     [io:format("[~b,] ~s~n", [I, lists:join(" ", RColumn(Shown([lists:nth((C - 1) * 2 + I, Row) || Row <- IncidenceRows]), 3, decimals))])
      || I <- [1, 2]],
     io:format("~n")
 end || C <- [1, 2]],
ok.
```
<!-- end only -->
<!-- only rust -->
```rust
let risks_data = read_csv(&data.join("competing_risks.csv"));
let x = risks_data.without(&["time", "cause"]).table()?;
let cause: Vec<i32> = risks_data.numbers("cause").iter().map(|&c| c as i32).collect();
let risks = options.clone().seed(1).num_chains(4).bart_machine_competing_risks(&x, &risks_data.numbers("time"), &cause, &wrapper.clone().num_time_points(15))?;
let new = Table::new().numbers("x1", vec![0.9, 0.1])?.numbers("x2", vec![0.1, 0.9])?;
let pred = risks.predict_survival(&new, None, 0.95)?;
let (times, k) = (&pred["times"].values, pred["times"].values.len());
let incidence = &pred["incidence_mean"].values; // a column per new row, cause after cause
for c in 0..2 {
    println!(", , event_{}\n", c + 1);
    println!("{}", column(&[times[4], times[9], times[14]], 7, true).join(" "));
    for i in 0..2 {
        let at = |t: usize| incidence[t + k * (c * 2 + i)];
        println!("[{},] {}", i + 1, column(&[at(4), at(9), at(14)], 3, false).join(" "));
    }
    println!("");
}
```
<!-- end only -->
<!-- only go -->
```go
risksData := ReadCSV(filepath.Join(data, "competing_risks.csv"))
cause := make([]int32, risksData.NumRows())
for i, c := range risksData.Column("cause").Numbers {
	cause[i] = int32(c)
}
grid15 := bartmachine.DefaultWrapperOptions()
grid15.NumTimePoints = 15
risks := Must(bartmachine.BartMachineCompetingRisks(ctx, risksData.Without("time", "cause").Table(), risksData.Column("time").Numbers, cause, options(1, 4),
	grid15))
riskPred := Must(risks.PredictSurvival(ctx, bartmachine.NewTable().Numbers("x1", []float64{0.9, 0.1}).Numbers("x2", []float64{0.1, 0.9}), math.NaN(), 0.95))
riskTimes := riskPred.Values("times")
incidence := riskPred.Get("incidence_mean").Matrix() // a column per new row, cause after cause
for c := range 2 {
	fmt.Printf(", , event_%d\n\n", c+1)
	fmt.Println(strings.Join(RColumn([]float64{riskTimes[4], riskTimes[9], riskTimes[14]}, 7, true), " "))
	for i := range 2 {
		at := incidence.Col(c*2 + i)
		fmt.Printf("[%d,] %s\n", i+1, strings.Join(RColumn([]float64{at[4], at[9], at[14]}, 3, false), " "))
	}
	fmt.Println()
}
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4419 -->
<!-- end only -->
<!-- only swift -->
```swift
let risksData = try Frame.read(data.appendingPathComponent("competing_risks.csv"))
var risksOptions = WrapperOptions()
risksOptions.numTimePoints = 15
let risks = try Bart.bartMachineCompetingRisks(try risksData.without("time", "cause").table(), time: risksData.numbers("time"),
                                               event: risksData.numbers("cause").map { Int($0) }, options: wrapperFits, wrapperOptions: risksOptions,
                                               run: run)
var riskRows = DataTable()
try riskRows.append("x1", numbers: [0.9, 0.1])
try riskRows.append("x2", numbers: [0.1, 0.9])
let riskCurves = try risks.predictSurvival(riskRows, confLevel: 0.95, threads: run.threads)
let riskTimes = try riskCurves.vector("times")
let incidence = try riskCurves.matrix("incidence_mean") // times x (rows, then events)
let riskAt = [4, 9, 14]
for c in 0..<2 {
    print(", , event_\(c + 1)\n")
    print("     " + riskAt.map { " " + pad(String(format: "%.7f", riskTimes[$0]), 10) }.joined())
    for i in 0..<2 {
        print("[\(i + 1),] " + riskAt.map { " " + pad(Report.round(incidence[$0, i + 2 * c], 3), 10) }.joined())
    }
    print()
}
```
<!-- end only -->
<!-- only php -->
```php
$risksData = Frame::read("$data/competing_risks.csv");
$risks = Bart::bartMachineCompetingRisks($risksData->without('time', 'cause')->table(), $risksData->numbers('time'),
    array_map(intval(...), $risksData->numbers('cause')), $wrapperFits, new WrapperOptions(numTimePoints: 15), $threads);
$pred = $risks->predictSurvival(DataTable::fromColumns(['x1' => [0.9, 0.1], 'x2' => [0.1, 0.9]]), null, 0.95, $threads);
$riskTimes = $pred['times'];
$incidence = $pred['incidence_mean']; // a Matrix: times x (rows, then events)
$at = [4, 9, 14];
for ($c = 0; $c < 2; $c++) {
    echo ', , event_', $c + 1, "\n\n";
    echo '     ', implode('', array_map(static fn (int $j): string => sprintf(' %10.7f', $riskTimes[$j]), $at)), "\n";
    for ($i = 0; $i < 2; $i++) {
        echo '[', $i + 1, ',] ', implode('', array_map(static fn (int $j): string => sprintf(' %10s', Report::round($incidence->get($j, $i + 2 * $c), 3)), $at)), "\n";
    }
    echo "\n";
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame risksData = Frame.Read(Path.Combine(data, "competing_risks.csv"));
WrapperModel risks = Bart.BartMachineCompetingRisks(risksData.Without("time", "cause").Table(), risksData.Numbers("time"),
    risksData.Numbers("cause").Select(c => (int)c).ToArray(), wrapperFits, new WrapperOptions { NumTimePoints = 15 }, threads);
var twoRows = new BartData { { "x1", new[] { 0.9, 0.1 } }, { "x2", new[] { 0.1, 0.9 } } };
NamedArrays riskCurves = risks.PredictSurvival(twoRows, numThreads: threads);
double[] riskTimes = riskCurves.Vector("times");
double[,] incidence = riskCurves.Matrix("incidence_mean"); // times x (rows, then events)
int[] riskAt = [4, 9, 14];
for (int c = 0; c < 2; c++)
{
    Console.WriteLine($", , event_{c + 1}\n");
    Console.WriteLine("     " + string.Concat(riskAt.Select(j => " " + riskTimes[j].ToString("0.0000000", CultureInfo.InvariantCulture).PadLeft(10))));
    for (int i = 0; i < 2; i++)
    {
        Console.WriteLine($"[{i + 1},] " + string.Concat(riskAt.Select(j => $" {Report.Round(incidence[j, i + 2 * c], 3),10}")));
    }
    Console.WriteLine();
}
```
<!-- end only -->
<!-- only java -->
```java
Frame risksData = Frame.read(data.resolve("competing_risks.csv"));
WrapperModel risks = Bart.bartMachineCompetingRisks(risksData.without("time", "cause").table(), risksData.numbers("time"),
        Arrays.stream(risksData.numbers("cause")).mapToInt(c -> (int) c).toArray(), wrapperFits, WrapperOptions.builder().numTimePoints(15).build(), run);
DataTable twoRows = DataTable.builder().numbers("x1", new double[] {0.9, 0.1}).numbers("x2", new double[] {0.1, 0.9}).build();
Results riskCurves = risks.predictSurvival(twoRows, Double.NaN, 0.95, run.numThreads());
double[] riskTimes = riskCurves.get("times");
Matrix incidence = riskCurves.matrix("incidence_mean"); // times x (rows, then events)
int[] at = {4, 9, 14};
for (int c = 0; c < 2; c++) {
    System.out.printf(", , event_%d%n%n", c + 1);
    System.out.println("     " + Arrays.stream(at).mapToObj(j -> String.format(" %10.7f", riskTimes[j])).collect(Collectors.joining()));
    for (int i = 0; i < 2; i++) {
        int column = i + 2 * c;
        System.out.println("[" + (i + 1) + ",] " + Arrays.stream(at).mapToObj(j -> String.format(" %10s", Report.round(incidence.get(j, column), 3)))
                .collect(Collectors.joining()));
    }
    System.out.println();
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only swift -->
#### Recurrent events
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
### Recurrent events
<!-- end only -->

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. {{go rust java csharp php erlang ruby javascript swift matlab: Its running sum over the records}} {{python: `predict` gives
the intensity at every record and its running sum over the records}} {{stata: The command is [`bart_machine_recurrent`](help:bart_machine_recurrent), whose data are a history}} of {{go rust java csharp php erlang ruby javascript swift matlab: a subject is the expected number
of events up to that time given the history.}} {{python: a subject, the expected number of events up to that time given the history.}} {{stata: event
times per subject.}}

<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
200 subjects followed for 20 to 60 days, with events whose daily probability grows with $x$ (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The model {{python: (`bm.bart_machine_recurrent`)}} is a probit model of the intensity on the person-days, with the time, the
number of earlier events and the time since the last as covariates; the expected numbers of events per subject follow:

<!-- end only -->
<!-- only matlab -->
```matlab
subjects = readCsv(fullfile(DATA, 'recurrent.csv'));
events = readCsv(fullfile(DATA, 'recurrent_events.csv'));
eventTimes = arrayfun(@(i) events.time(events.subject == i), (1:numel(subjects.x))', 'UniformOutput', false);
recurrent = bartmachine.bartMachineRecurrent(struct('x', subjects.x), eventTimes, subjects.end_time, 'Seed', 1, 'NumChains', 4);
expected = predict(recurrent, struct('x', subjects.x), eventTimes, subjects.end_time);
observed = cellfun(@numel, eventTimes);
recurrentTable = [subjects.x(1:3), subjects.end_time(1:3), observed(1:3), expected.expected_mean(1:3), expected.expected_sd(1:3), ...
    expected.expected_lower(1:3), expected.expected_upper(1:3)];
disp(round(1000 * recurrentTable) / 1000)
check(4456, 'table', reshape(recurrentTable', 1, []));
```

<!-- end only -->
<!-- only python -->
```python
subjects = pd.read_csv(DATA / "recurrent.csv")
events = pd.read_csv(DATA / "recurrent_events.csv")
event_times = [events["time"][events["subject"] == i + 1].to_numpy(dtype=float) for i in range(len(subjects))]
X = subjects[["x"]]
recurrent = bm.bart_machine_recurrent(X, event_times, subjects["end_time"], seed=1, num_chains=4)
expected = recurrent.predict(X, event_times, subjects["end_time"])
table = pd.DataFrame({"x": subjects["x"], "end_time": subjects["end_time"], "observed": [len(t) for t in event_times],
                      "estimate": expected["expected_mean"], "sd": expected["expected_sd"], "lower": expected["expected_lower"],
                      "upper": expected["expected_upper"]}).head(3)
check(4456, table=table.to_numpy())
table.round(3)
```
<!-- end only -->
<!-- only javascript -->
```js
const subjects = readCsv(`${DATA}/recurrent.csv`);
const recurrentEvents = readCsv(`${DATA}/recurrent_events.csv`);
const eventTimes = subjects.x.map(() => []);
recurrentEvents.subject.forEach((s, i) => eventTimes[s - 1].push(recurrentEvents.time[i]));
const recurrent = await bm.bartMachineRecurrent({ x: subjects.x }, eventTimes, subjects.end_time, { seed: 1, numChains: 4 });
const expected = await recurrent.predict({ x: subjects.x }, eventTimes, subjects.end_time);
const recurrentRows = [0, 1, 2].map((i) => [subjects.x[i], subjects.end_time[i], eventTimes[i].length, expected.expected_mean[i], expected.expected_sd[i],
  expected.expected_lower[i], expected.expected_upper[i]]);
check(4456, { table: recurrentRows.flat() });
console.log(recurrentRows.map((r) => round(r, 3)));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
Subjects = ReadCSV(filename:join(Data, "recurrent.csv")),
Events = ReadCSV(filename:join(Data, "recurrent_events.csv")),
EventPairs = lists:zip(Column(<<"subject">>, Events), Column(<<"time">>, Events)),
EventTimes = [[T || {S, T} <- EventPairs, round(S) =:= I] || I <- lists:seq(1, length(Column(<<"x">>, Subjects)))],
XSubjects = Without([<<"end_time">>], Subjects),
EndTime = Column(<<"end_time">>, Subjects),
{ok, Recurrent} = bartmachine:bart_machine_recurrent(XSubjects, EventTimes, EndTime, Options(1, 4, #{})),
{ok, Expected} = bartmachine:predict(Recurrent, XSubjects, EventTimes, EndTime, #{}),
First3 = fun(Name) -> RColumn(lists:sublist(maps:get(Name, Expected), 3), 3, decimals) end,
io:format("~s~n", [RTable(["1", "2", "3"], [{"x", RColumn(lists:sublist(Column(<<"x">>, Subjects), 3), 3, decimals)},
                                            {"end_time", [Integer(V) || V <- lists:sublist(EndTime, 3)]},
                                            {"observed", [integer_to_list(length(H)) || H <- lists:sublist(EventTimes, 3)]},
                                            {"estimate", First3(expected_mean)}, {"sd", First3(expected_sd)},
                                            {"lower", First3(expected_lower)}, {"upper", First3(expected_upper)}])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let subjects = read_csv(&data.join("recurrent.csv"));
let events = read_csv(&data.join("recurrent_events.csv"));
let n = subjects.num_rows();
let mut event_times = vec![Vec::new(); n];
for (s, t) in events.numbers("subject").iter().zip(events.numbers("time")) {
    event_times[*s as usize - 1].push(t);
}
let x = subjects.without(&["end_time"]).table()?;
let end_time = subjects.numbers("end_time");
let recurrent = options.clone().seed(1).num_chains(4).bart_machine_recurrent(&x, &event_times, &end_time, &wrapper)?;
let expected = recurrent.predict_recurrent(&x, &event_times, &end_time, 0.95)?;
let first = |name: &str| column(&expected[name].values[..3], 3, false);
let observed: Vec<String> = event_times[..3].iter().map(|h| h.len().to_string()).collect();
println!(
    "{}",
    table_text(&["1".into(), "2".into(), "3".into()], &[
        ("x", column(&subjects.numbers("x")[..3], 3, false)),
        ("end_time", end_time[..3].iter().map(|t| t.to_string()).collect()),
        ("observed", observed),
        ("estimate", first("expected_mean")),
        ("sd", first("expected_sd")),
        ("lower", first("expected_lower")),
        ("upper", first("expected_upper"))
    ])
);
```
<!-- end only -->
<!-- only go -->
```go
subjects := ReadCSV(filepath.Join(data, "recurrent.csv"))
events := ReadCSV(filepath.Join(data, "recurrent_events.csv"))
eventTimes := make([][]float64, subjects.NumRows())
for i, s := range events.Column("subject").Numbers {
	eventTimes[int(s)-1] = append(eventTimes[int(s)-1], events.Column("time").Numbers[i])
}
xSubjects, endTime := subjects.Without("end_time").Table(), subjects.Column("end_time").Numbers
recurrent := Must(bartmachine.BartMachineRecurrent(ctx, xSubjects, eventTimes, endTime, options(1, 4), nil))
expected := Must(recurrent.PredictRecurrent(ctx, xSubjects, eventTimes, endTime, 0.95))
firstThree := func(name string) []string { return RColumn(expected.Values(name)[:3], 3, false) }
observed := []float64{float64(len(eventTimes[0])), float64(len(eventTimes[1])), float64(len(eventTimes[2]))}
fmt.Println(TableText([]string{"1", "2", "3"}, NamedColumn{"x", RColumn(subjects.Column("x").Numbers[:3], 3, false)},
	NamedColumn{"end_time", Format(endTime[:3])}, NamedColumn{"observed", Format(observed)}, NamedColumn{"estimate", firstThree("expected_mean")},
	NamedColumn{"sd", firstThree("expected_sd")}, NamedColumn{"lower", firstThree("expected_lower")}, NamedColumn{"upper", firstThree("expected_upper")}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab -->
<!-- R: 4456 -->
<!-- end only -->
<!-- only swift -->
```swift
let subjects = try Frame.read(data.appendingPathComponent("recurrent.csv"))
let recurrentEvents = try Frame.read(data.appendingPathComponent("recurrent_events.csv"))
let endTime = subjects.numbers("end_time")
var eventHistory = [[Double]](repeating: [], count: subjects.rowCount)
for (subject, time) in zip(recurrentEvents.numbers("subject"), recurrentEvents.numbers("time")) {
    eventHistory[Int(subject) - 1].append(time)
}
let subjectX = try subjects.without("end_time").table()
let recurrent = try Bart.bartMachineRecurrent(subjectX, eventTimes: eventHistory, endTime: endTime, options: wrapperFits, run: run)
let expectedEvents = try recurrent.predictRecurrent(subjectX, eventTimes: eventHistory, endTime: endTime, confLevel: 0.95, threads: run.threads)
let subjectXs = subjects.numbers("x")
print("      x end_time observed estimate    sd lower upper")
for i in 0..<3 {
    print(String(i + 1), pad(Report.round(subjectXs[i], 3), 5), pad(String(Int(endTime[i])), 8), pad(String(eventHistory[i].count), 8),
          pad(Report.round(try expectedEvents.vector("expected_mean")[i], 3), 8), pad(Report.round(try expectedEvents.vector("expected_sd")[i], 3), 5),
          pad(Report.round(try expectedEvents.vector("expected_lower")[i], 3), 5), pad(Report.round(try expectedEvents.vector("expected_upper")[i], 3), 5))
}
```
<!-- end only -->
<!-- only php -->
```php
$subjects = Frame::read("$data/recurrent.csv");
$events = Frame::read("$data/recurrent_events.csv");
$endTime = $subjects->numbers('end_time');
$history = array_fill(0, $subjects->rows(), []);
foreach ($events->numbers('subject') as $k => $subject) {
    $history[(int) $subject - 1][] = $events->numbers('time')[$k];
}
$subjectX = $subjects->without('end_time')->table();
$recurrent = Bart::bartMachineRecurrent($subjectX, $history, $endTime, $wrapperFits, numThreads: $threads);
$expected = $recurrent->predictRecurrent($subjectX, $history, $endTime, 0.95, $threads);
$xs = $subjects->numbers('x');
echo "      x end_time observed estimate    sd lower upper\n";
for ($i = 0; $i < 3; $i++) {
    printf("%d %5s %8d %8d %8s %5s %5s %5s\n", $i + 1, Report::round($xs[$i], 3), $endTime[$i], count($history[$i]),
        Report::round($expected['expected_mean'][$i], 3), Report::round($expected['expected_sd'][$i], 3),
        Report::round($expected['expected_lower'][$i], 3), Report::round($expected['expected_upper'][$i], 3));
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame subjects = Frame.Read(Path.Combine(data, "recurrent.csv")), events = Frame.Read(Path.Combine(data, "recurrent_events.csv"));
double[] endTime = subjects.Numbers("end_time");
var history = Enumerable.Range(0, subjects.Rows).Select(_ => new List<double>()).ToArray();
double[] eventSubject = events.Numbers("subject"), eventTime = events.Numbers("time");
for (int k = 0; k < eventSubject.Length; k++)
{
    history[(int)eventSubject[k] - 1].Add(eventTime[k]);
}
BartData subjectX = subjects.Without("end_time").Table();
WrapperModel recurrent = Bart.BartMachineRecurrent(subjectX, history, endTime, wrapperFits, numThreads: threads);
NamedArrays expectedEvents = recurrent.PredictRecurrent(subjectX, history, endTime, numThreads: threads);
double[] xs = subjects.Numbers("x");
Console.WriteLine("      x end_time observed estimate    sd lower upper");
for (int i = 0; i < 3; i++)
{
    Console.WriteLine($"{i + 1} {Report.Round(xs[i], 3),5} {endTime[i],8} {history[i].Count,8} {Report.Round(expectedEvents.Vector("expected_mean")[i], 3),8} "
        + $"{Report.Round(expectedEvents.Vector("expected_sd")[i], 3),5} {Report.Round(expectedEvents.Vector("expected_lower")[i], 3),5} "
        + $"{Report.Round(expectedEvents.Vector("expected_upper")[i], 3),5}");
}
```
<!-- end only -->
<!-- only java -->
```java
Frame subjects = Frame.read(data.resolve("recurrent.csv")), events = Frame.read(data.resolve("recurrent_events.csv"));
double[] endTime = subjects.numbers("end_time");
List<List<Double>> history = new ArrayList<>();
for (int i = 0; i < subjects.rows(); i++) {
    history.add(new ArrayList<>());
}
double[] eventSubject = events.numbers("subject"), eventTime = events.numbers("time");
for (int k = 0; k < eventSubject.length; k++) {
    history.get((int) eventSubject[k] - 1).add(eventTime[k]);
}
double[][] eventTimes = history.stream().map(h -> h.stream().mapToDouble(Double::doubleValue).toArray()).toArray(double[][]::new);
DataTable subjectX = subjects.without("end_time").table();
WrapperModel recurrent = Bart.bartMachineRecurrent(subjectX, eventTimes, endTime, wrapperFits, WrapperOptions.defaults(), run);
Results expectedEvents = recurrent.predictRecurrent(subjectX, eventTimes, endTime, 0.95, run.numThreads());
double[] xs = subjects.numbers("x");
System.out.println("      x end_time observed estimate    sd lower upper");
for (int i = 0; i < 3; i++) {
    System.out.printf("%d %5s %8d %8d %8s %5s %5s %5s%n", i + 1, Report.round(xs[i], 3), (int) endTime[i], eventTimes[i].length,
            Report.round(expectedEvents.get("expected_mean")[i], 3), Report.round(expectedEvents.get("expected_sd")[i], 3),
            Report.round(expectedEvents.get("expected_lower")[i], 3), Report.round(expectedEvents.get("expected_upper")[i], 3));
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab -->

<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->

<!-- end only -->
<!-- only swift -->
### Responses with many zeros
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Responses with many zeros
<!-- end only -->

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model {{python: (`bm.bart_machine_hurdle`)}} {{matlab: (`bartmachine.bartMachineHurdle`)}} fits two forests, as in
the two-part models of Linero et al. (2020): probit BART of whether $y > 0$, with probability $p(\mathbf{x})$, and BART regression of $\log y$ (the
log scale is the default) on the rows with $y > 0$, with mean $\mu(\mathbf{x})$ and error variance $\sigma^2$. Each pair of posterior draws gives a
draw of the mean response $p(\mathbf{x}) \exp(\mu(\mathbf{x}) + \sigma^2 / 2)$ and one from the posterior predictive distribution, which is zero with
probability $1 - p(\mathbf{x})$ and log-normal otherwise.

<!-- only go rust java csharp php erlang ruby javascript swift python matlab -->
500 rows whose response is 0 with a probability that falls with $x_1$ (drawn by R with `set.seed(4)`):
<!-- end only -->
<!-- only stata -->
500 rows whose response is 0 with a probability that falls with $x_1$ (drawn by R with `set.seed(4)`), predicted at $x_1 = 0.1$ and $0.9$ with
$x_2 = 0.5$:
<!-- end only -->

<!-- only stata -->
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
<!-- end only -->
<!-- only matlab -->
```matlab
hurdleData = readCsv(fullfile(DATA, 'hurdle.csv'));
hurdle = bartmachine.bartMachineHurdle(struct('x1', hurdleData.x1, 'x2', hurdleData.x2), hurdleData.y, 'Seed', 1, 'NumChains', 4);
h = predict(hurdle, struct('x1', [0.1; 0.9], 'x2', [0.5; 0.5]));
hurdleTable = [h.mean, h.lower, h.upper, h.pi_lower, h.pi_upper, h.prob_zero, h.positive_mean];
fprintf('y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean\n');
disp(round(1000 * hurdleTable) / 1000)
check(4490, 'summary', reshape(hurdleTable', 1, []));
fprintf(['y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for ' ...
         'both rows, which have a zero with probability %.3f and %.3f.\n'], h.prob_zero);
```

<!-- end only -->
<!-- only python -->
```python
hurdle_data = pd.read_csv(DATA / "hurdle.csv")
hurdle = bm.bart_machine_hurdle(hurdle_data[["x1", "x2"]], hurdle_data["y"], seed=1, num_chains=4)
h = hurdle.predict(pd.DataFrame({"x1": [0.1, 0.9], "x2": [0.5, 0.5]}))
summary = pd.DataFrame({"y_hat": h["mean"], "ci_lower": h["lower"], "ci_upper": h["upper"], "pi_lower": h["pi_lower"], "pi_upper": h["pi_upper"],
                        "prob_zero": h["prob_zero"], "positive_mean": h["positive_mean"]})
check(4490, summary=summary.to_numpy())
summary.round(3)
```
<!-- end only -->
<!-- only javascript -->
```js
const hurdleData = readCsv(`${DATA}/hurdle.csv`);
const hurdle = await bm.bartMachineHurdle({ x1: hurdleData.x1, x2: hurdleData.x2 }, hurdleData.y, { seed: 1, numChains: 4 });
const h = await hurdle.predict({ x1: [0.1, 0.9], x2: [0.5, 0.5] });
const hurdleRows = [0, 1].map((i) => ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map((k) => h[k][i]));
check(4490, { summary: hurdleRows.flat() });
console.table(hurdleRows.map((r) => Object.fromEntries(["y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map((k, j) => [k, round(r[j], 3)]))));
console.log(`y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, which have a zero with probability ${h.prob_zero[0].toFixed(3)} and ${h.prob_zero[1].toFixed(3)}.`);
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
HurdleData = ReadCSV(filename:join(Data, "hurdle.csv")),
{ok, Hurdle} = bartmachine:bart_machine_hurdle(Without([<<"y">>], HurdleData), Column(<<"y">>, HurdleData), Options(1, 4, #{})),
{ok, HurdlePred} = bartmachine:predict(Hurdle, [{x1, [0.1, 0.9]}, {x2, [0.5, 0.5]}], #{}),
io:format("~s~n", [RTable(["1", "2"], [{Header, RColumn(maps:get(Key, HurdlePred), 3, decimals)}
                                       || {Header, Key} <- [{"y_hat", mean}, {"ci_lower", lower}, {"ci_upper", upper}, {"pi_lower", pi_lower},
                                                            {"pi_upper", pi_upper}, {"prob_zero", prob_zero}, {"positive_mean", positive_mean}]])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let hurdle_data = read_csv(&data.join("hurdle.csv"));
let x = hurdle_data.without(&["y"]).table()?;
let hurdle = options.clone().seed(1).num_chains(4).bart_machine_hurdle(&x, &hurdle_data.numbers("y"), &wrapper)?;
let p = hurdle.predict_hurdle(&Table::new().numbers("x1", vec![0.1, 0.9])?.numbers("x2", vec![0.5, 0.5])?, 0.95, None, false)?;
let names = ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
let headers = ["y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
let columns: Vec<(&str, Vec<String>)> = headers.iter().zip(names).map(|(h, n)| (*h, column(&p[n].values, 3, false))).collect();
println!("{}", table_text(&["1".into(), "2".into()], &columns));
```
<!-- end only -->
<!-- only go -->
```go
hurdleData := ReadCSV(filepath.Join(data, "hurdle.csv"))
hurdle := Must(bartmachine.BartMachineHurdle(ctx, hurdleData.Without("y").Table(), hurdleData.Column("y").Numbers, options(1, 4), nil))
p := Must(hurdle.PredictHurdle(ctx, bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.9}).Numbers("x2", []float64{0.5, 0.5}), 0.95, nil, false))
var hurdleColumns []NamedColumn
for k, name := range []string{"mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"} {
	header := []string{"y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"}[k]
	hurdleColumns = append(hurdleColumns, NamedColumn{header, RColumn(p.Values(name), 3, false)})
}
fmt.Println(TableText([]string{"1", "2"}, hurdleColumns...))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python matlab stata -->
<!-- R: 4490 -->
<!-- end only -->
<!-- only swift -->
```swift
let hurdleData = try Frame.read(data.appendingPathComponent("hurdle.csv"))
let hurdle = try Bart.bartMachineHurdle(try hurdleData.without("y").table(), y: hurdleData.numbers("y"), options: wrapperFits, run: run)
var hurdleRows = DataTable()
try hurdleRows.append("x1", numbers: [0.1, 0.9])
try hurdleRows.append("x2", numbers: [0.5, 0.5])
let hurdlePrediction = try hurdle.predictHurdle(hurdleRows, confLevel: 0.95, threads: run.threads)
print("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean")
for i in 0..<2 {
    print(String(i + 1) + " " + (try ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map {
        pad(Report.round(try hurdlePrediction.vector($0)[i], 3), 8)
    }).joined(separator: " "))
}
```
<!-- end only -->
<!-- only php -->
```php
$hurdleData = Frame::read("$data/hurdle.csv");
$hurdle = Bart::bartMachineHurdle($hurdleData->without('y')->table(), $hurdleData->numbers('y'), $wrapperFits, numThreads: $threads);
$h = $hurdle->predictHurdle(DataTable::fromColumns(['x1' => [0.1, 0.9], 'x2' => [0.5, 0.5]]), 0.95, null, false, $threads);
echo "  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean\n";
for ($i = 0; $i < 2; $i++) {
    echo $i + 1, ' ', implode(' ', array_map(static fn (string $c): string => sprintf('%8s', Report::round($h[$c][$i], 3)),
        ['mean', 'lower', 'upper', 'pi_lower', 'pi_upper', 'prob_zero', 'positive_mean'])), "\n";
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame hurdleData = Frame.Read(Path.Combine(data, "hurdle.csv"));
WrapperModel hurdle = Bart.BartMachineHurdle(hurdleData.Without("y").Table(), hurdleData.Numbers("y"), wrapperFits, numThreads: threads);
var hurdleNew = new BartData { { "x1", new[] { 0.1, 0.9 } }, { "x2", new[] { 0.5, 0.5 } } };
NamedArrays h = hurdle.PredictHurdle(hurdleNew, 0.95, numThreads: threads);
string[] hurdleColumns = ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"];
Console.WriteLine("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean");
for (int i = 0; i < 2; i++)
{
    Console.WriteLine($"{i + 1} " + string.Join(" ", hurdleColumns.Select(c => $"{Report.Round(h.Vector(c)[i], 3),8}")));
}
```
<!-- end only -->
<!-- only java -->
```java
Frame hurdleData = Frame.read(data.resolve("hurdle.csv"));
WrapperModel hurdle = Bart.bartMachineHurdle(hurdleData.without("y").table(), hurdleData.numbers("y"), wrapperFits, WrapperOptions.defaults(), run);
DataTable hurdleNew = DataTable.builder().numbers("x1", new double[] {0.1, 0.9}).numbers("x2", new double[] {0.5, 0.5}).build();
Results h = hurdle.predictHurdle(hurdleNew, 0.95, null, false, run.numThreads());
String[] hurdleColumns = {"mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"};
System.out.println("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean");
for (int i = 0; i < 2; i++) {
    int row = i;
    System.out.println((i + 1) + " " + Arrays.stream(hurdleColumns).map(c -> String.format("%8s", Report.round(h.get(c)[row], 3)))
            .collect(Collectors.joining(" ")));
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only python -->
```python
print(f"y_hat is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows, "
      f"which have a zero with probability {h['prob_zero'][0]:.3f} and {h['prob_zero'][1]:.3f}.")
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift python -->

<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript swift stata -->
{{go rust java csharp php erlang ruby javascript swift: `y_hat`}} {{stata: `yhat` (`predict` with `mean`)}} is the posterior mean of
$E(y \mid \mathbf{x})$ with its credible interval; the prediction interval of a new response starts at zero for both rows. The probability of a zero
{{stata: (`probzero`)}} falls from 0.745 to 0.192 between the two {{go rust java csharp php erlang ruby javascript swift: rows.}} {{stata: rows;
`positive` gives the mean of the positive part.}}

<!-- end only -->
<!-- only swift -->
### Prior weights, constraints and missing values
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Prior weights, constraints and missing values
<!-- end only -->

{{java: The settings `covPriorVec`, `interactionConstraints`, `useMissingData` and `missingIndicators` of `BartOptions` work in all five models.}} The
models add columns after the covariates: `treatment` and `propensity_score`, {{go rust java csharp php erlang ruby javascript swift python matlab: `time`,}} or {{go rust java csharp php erlang ruby javascript swift python matlab: `time`, `num_previous` and `time_since`.}} {{stata: `time`.}} A
prior vector with a weight per column of the covariates gives the added columns weight {{go csharp: 1; `WrapperOptions.AddedWeights` sets theirs
too.}} {{rust erlang python: 1; `added_weights` sets theirs too.}} {{java: 1; `WrapperOptions.Builder.addedWeights` sets theirs too.}} {{php: 1;
`addedWeights` of `WrapperOptions` sets theirs too.}} {{ruby: 1; `added_weights:` sets theirs too.}} {{javascript: 1; `addedWeights` sets theirs
too.}} {{swift: 1; ``WrapperOptions/addedWeights`` sets theirs too.}} {{matlab: 1; `'AddedWeights'` sets theirs too.}} {{stata: 1.}} An added column
that no group of {{interaction_constraints}} names joins every group, so it interacts with every covariate: by default the treatment effect can vary
with the covariates and the hazard with time. A group may also name an added {{go rust java csharp php erlang ruby javascript swift stata: column,}}
{{python matlab: column (by its name, or by its number after the covariates),}} which then belongs to the groups that name it only. Missing values in
the covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model and the person-time records too.

<!-- only go rust java csharp php erlang ruby javascript swift python stata -->
The options of the forests {{python: (`use_missing_data`, `missing_indicators`, `cov_prior_vec`, `interaction_constraints`)}} apply to every forest of
a model: {{go rust java csharp php erlang ruby javascript swift stata: missing values in}} the {{go rust java csharp php erlang ruby javascript swift: covariates, prior weights}} {{python: response}} {{stata: covariates (`use_missing_data`, `missing_indicators`), prior weights (`cov_prior_vec()`)}} and {{go
rust java csharp php erlang ruby javascript swift stata: interaction constraints, which may name}} the {{go rust java csharp php erlang ruby
javascript swift stata: columns that}} {{python: propensity model of causal effects,}} the model {{go rust java erlang ruby javascript swift: adds
(here `propensity_score` and `treatment`, numbered after the covariates).}} {{csharp: adds (here `propensity_score` and `treatment`, by name).}} {{php
stata: adds (here `propensity_score` and `treatment`).}} {{python: of every cause, both parts of the hurdle model.}} 500 rows with a constant effect
of 1.5, of which a quarter miss $x_2$ {{go rust java csharp php erlang ruby javascript swift stata: (drawn}} {{python: (empty fields of R's data,
drawn}} by R with `set.seed(5)`); with the treatment in a group of its own, the effect cannot depend on the {{go rust java csharp php erlang ruby
javascript swift stata: covariates:}} {{python: covariates, so every unit has the same effect:}}
<!-- end only -->
<!-- only matlab -->
The options of the forests apply to every forest of a model: missing values in the covariates (`'UseMissingData'`, `'MissingIndicators'`), prior
weights (`'CovPriorVec'`) and interaction constraints, which may name the columns that the model adds (here `propensity_score` and `treatment`). 500
rows with a constant effect of 1.5, of which a quarter miss $x_2$ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the
effect cannot depend on the covariates, and the individual effects are all the same (the last line, their smallest and largest posterior means):
<!-- end only -->

<!-- only stata -->
```stata
import delimited using "`data'/wrapper_options.csv", clear
bart_machine_causal y z x1 x2, use_missing_data interaction_constraints(x1 x2 propensity_score, treatment) seed(1) num_chains(4) threads(`threads') name(options) nolog
```
<!-- end only -->
<!-- only matlab -->
```matlab
optionsData = readCsv(fullfile(DATA, 'wrapper_options.csv'));
causal = bartmachine.bartMachineCausal(struct('x1', optionsData.x1, 'x2', optionsData.x2), optionsData.z, optionsData.y, 'Seed', 1, 'NumChains', 4, ...
    'UseMissingData', true, 'InteractionConstraints', {{'x1', 'x2', 'propensity_score'}, {'treatment'}});
s = summaryValues(causal);
estimates = [s.estimates, s.num_averaged(:)];
disp(estimates)
check(4533, 'estimates', reshape(estimates', 1, []));
f = fitResults(causal);
fprintf('%.7g %.7g\n', min(f.cate_mean), max(f.cate_mean));
check(4551, 'range', [min(f.cate_mean), max(f.cate_mean)]);
```
<!-- end only -->
<!-- only python -->
```python
options_data = pd.read_csv(DATA / "wrapper_options.csv")
causal = bm.bart_machine_causal(options_data[["x1", "x2"]], options_data["z"], options_data["y"], seed=1, num_chains=4, use_missing_data=True,
                       interaction_constraints=[["x1", "x2", "propensity_score"], ["treatment"]])
estimates = pd.DataFrame(causal.estimates)
check(4533, estimates=estimates[["estimate", "sd", "lower", "upper", "n"]].to_numpy())
estimates
```
<!-- end only -->
<!-- only javascript -->
```js
const optionsData = readCsv(`${DATA}/wrapper_options.csv`);
causal = await bm.bartMachineCausal({ x1: optionsData.x1, x2: optionsData.x2 }, optionsData.z, optionsData.y,
  { seed: 1, numChains: 4, useMissingData: true, interactionConstraints: [["x1", "x2", "propensity_score"], ["treatment"]] });
causalEstimates = estimateRows(causal.estimates());
check(4533, { estimates: causalEstimates.flat() });
console.log(causalEstimates);
const cateMean = Array.from(causal.fitResults().cate_mean);
check(4551, { range: [Math.min(...cateMean), Math.max(...cateMean)] });
console.log(Math.min(...cateMean), Math.max(...cateMean));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only erlang -->
```erlang
OptionsData = ReadCSV(filename:join(Data, "wrapper_options.csv")),
{ok, ConstrainedCausal} = bartmachine:bart_machine_causal(Without([<<"z">>, <<"y">>], OptionsData), Column(<<"z">>, OptionsData), Column(<<"y">>, OptionsData),
                                                 Options(1, 4, #{use_missing_data => true,
                                                                 interaction_constraints => [[x1, x2, propensity_score], [treatment]]})),
{ok, #{estimates := CEstimates, num_units := [CUnits], num_treated := [CTreated]}} = bartmachine:summary_values(ConstrainedCausal),
io:format("~s~n", [RTable(["1 ATE", "2 ATT", "3 ATC"], [{"estimate", EstimateColumn(CEstimates, 1, 7)}, {"sd", EstimateColumn(CEstimates, 2, 7)},
                                                        {"lower", EstimateColumn(CEstimates, 3, 7)}, {"upper", EstimateColumn(CEstimates, 4, 7)},
                                                        {"n", [Integer(CUnits), Integer(CTreated), Integer(CUnits - CTreated)]}])]).
```
<!-- end only -->
<!-- only rust -->
```rust
let options_data = read_csv(&data.join("wrapper_options.csv"));
let x = options_data.without(&["z", "y"]).table()?;
let constrained = options
    .clone()
    .use_missing_data(true)
    .interaction_constraints([&["x1", "x2", "propensity_score"][..], &["treatment"]])
    .seed(1)
    .num_chains(4)
    .bart_machine_causal(&x, &options_data.numbers("z"), &options_data.numbers("y"), &wrapper)?;
let summary = constrained.summary_values()?;
let estimates = summary["estimates"].to_matrix();
let (n, treated) = (summary["num_units"].values[0], summary["num_treated"].values[0]);
println!(
    "{}",
    table_text(&names_of_estimands(), &[
        ("estimate", column(estimates.column(0), 7, true)),
        ("sd", column(estimates.column(1), 7, true)),
        ("lower", column(estimates.column(2), 7, true)),
        ("upper", column(estimates.column(3), 7, true)),
        ("n", vec![format!("{n}"), format!("{treated}"), format!("{}", n - treated)])
    ])
);
fn names_of_estimands() -> Vec<String> {
    ["1 ATE", "2 ATT", "3 ATC"].map(String::from).to_vec()
}
```
<!-- end only -->
<!-- only go -->
```go
optionsData := ReadCSV(filepath.Join(data, "wrapper_options.csv"))
constraints := func(o *bartmachine.Options) {
	o.UseMissingData = true
	o.InteractionConstraints = [][]string{{"x1", "x2", "propensity_score"}, {"treatment"}}
}
constrainedCausal := Must(bartmachine.BartMachineCausal(ctx, optionsData.Without("z", "y").Table(), optionsData.Column("z").Numbers, optionsData.Column("y").Numbers,
	options(1, 4, constraints), nil))
summary = Must(constrainedCausal.SummaryValues())
estimates = summary.Get("estimates").Matrix()
n, treated = summary.Values("num_units")[0], summary.Values("num_treated")[0]
fmt.Println(TableText([]string{"1 ATE", "2 ATT", "3 ATC"}, NamedColumn{"estimate", RColumn(estimates.Col(0), 7, true)},
	NamedColumn{"sd", RColumn(estimates.Col(1), 7, true)}, NamedColumn{"lower", RColumn(estimates.Col(2), 7, true)},
	NamedColumn{"upper", RColumn(estimates.Col(3), 7, true)}, NamedColumn{"n", Format([]float64{n, treated, n - treated})}))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift python stata -->
<!-- R: 4533 -->
<!-- end only -->
<!-- only swift -->
```swift
let optionsData = try Frame.read(data.appendingPathComponent("wrapper_options.csv"))
var constrainedFits = wrapperFits
constrainedFits.useMissingData = true
constrainedFits.interactionConstraints = [["x1", "x2", "propensity_score"], ["treatment"]]
let constrainedCausal = try Bart.bartMachineCausal(try optionsData.without("z", "y").table(), treatment: optionsData.numbers("z"),
                                             y: optionsData.numbers("y"), options: constrainedFits, run: run)
let constrainedSummary = try constrainedCausal.summaryValues()
let constrainedEstimates = try constrainedSummary.matrix("estimates")
let allUnits = Int(try constrainedSummary.scalar("num_units")), treatedUnits = Int(try constrainedSummary.scalar("num_treated"))
let constrainedCounts = [allUnits, treatedUnits, allUnits - treatedUnits]
print("  estimand estimate        sd    lower    upper   n")
for i in 0..<3 {
    print(String(i + 1), pad(estimands[i], 8), pad(Report.signif(constrainedEstimates[i, 0], 7), 8), pad(Report.signif(constrainedEstimates[i, 1], 7), 9),
          pad(Report.signif(constrainedEstimates[i, 2], 7), 8), pad(Report.signif(constrainedEstimates[i, 3], 7), 8), pad(String(constrainedCounts[i]), 3))
}
```
<!-- end only -->
<!-- only php -->
```php
$optionsData = Frame::read("$data/wrapper_options.csv");
$constrained = Bart::bartMachineCausal($optionsData->without('z', 'y')->table(), $optionsData->numbers('z'), $optionsData->numbers('y'),
    $wrapperFits->with(useMissingData: true, interactionConstraints: [['x1', 'x2', 'propensity_score'], ['treatment']]), numThreads: $threads);
$constrainedSummary = $constrained->summaryValues();
$constrainedEstimates = $constrainedSummary['estimates'];
$all = (int) $constrainedSummary->scalar('num_units');
$treatedToo = (int) $constrainedSummary->scalar('num_treated');
$constrainedCounts = [$all, $treatedToo, $all - $treatedToo];
echo "  estimand estimate        sd    lower    upper   n\n";
foreach ($estimands as $i => $estimand) {
    printf("%d %8s %8s %9s %8s %8s %3d\n", $i + 1, $estimand, Report::signif($constrainedEstimates->get($i, 0), 7),
        Report::signif($constrainedEstimates->get($i, 1), 7), Report::signif($constrainedEstimates->get($i, 2), 7),
        Report::signif($constrainedEstimates->get($i, 3), 7), $constrainedCounts[$i]);
}
```
<!-- end only -->
<!-- only csharp -->
```csharp
Frame optionsData = Frame.Read(Path.Combine(data, "wrapper_options.csv"));
WrapperModel constrained = Bart.BartMachineCausal(optionsData.Without("z", "y").Table(), optionsData.Numbers("z"), optionsData.Numbers("y"),
    wrapperFits with { UseMissingData = true, InteractionConstraints = [["x1", "x2", "propensity_score"], ["treatment"]] }, numThreads: threads);
NamedArrays constrainedSummary = constrained.SummaryValues();
double[,] constrainedEstimates = constrainedSummary.Matrix("estimates");
int all = (int)constrainedSummary.Scalar("num_units"), treatedToo = (int)constrainedSummary.Scalar("num_treated");
int[] constrainedCounts = [all, treatedToo, all - treatedToo];
Console.WriteLine("  estimand estimate        sd    lower    upper   n");
for (int i = 0; i < 3; i++)
{
    Console.WriteLine($"{i + 1} {estimands[i],8} {Report.Signif(constrainedEstimates[i, 0], 7),8} {Report.Signif(constrainedEstimates[i, 1], 7),9} "
        + $"{Report.Signif(constrainedEstimates[i, 2], 7),8} {Report.Signif(constrainedEstimates[i, 3], 7),8} {constrainedCounts[i],3}");
}
```
<!-- end only -->
<!-- only java -->
```java
Frame optionsData = Frame.read(data.resolve("wrapper_options.csv"));
WrapperModel constrained = Bart.bartMachineCausal(optionsData.without("z", "y").table(), optionsData.numbers("z"), optionsData.numbers("y"),
        wrapperFits.toBuilder().useMissingData(true)
                .interactionConstraints(List.of(List.of("x1", "x2", "propensity_score"), List.of("treatment"))).build(),
        WrapperOptions.defaults(), run);
Results constrainedSummary = constrained.summaryValues();
Matrix constrainedEstimates = constrainedSummary.matrix("estimates");
int all = (int) constrainedSummary.scalar("num_units"), treatedToo = (int) constrainedSummary.scalar("num_treated");
int[] constrainedCounts = {all, treatedToo, all - treatedToo};
System.out.println("  estimand estimate        sd    lower    upper   n");
for (int i = 0; i < 3; i++) {
    System.out.printf("%d %8s %8s %9s %8s %8s %3d%n", i + 1, List.of("ATE", "ATT", "ATC").get(i), Report.signif(constrainedEstimates.get(i, 0), 7),
            Report.signif(constrainedEstimates.get(i, 1), 7), Report.signif(constrainedEstimates.get(i, 2), 7),
            Report.signif(constrainedEstimates.get(i, 3), 7), constrainedCounts[i]);
}
```
<!-- end only -->
<!-- only go rust erlang ruby javascript python matlab stata -->

<!-- end only -->
<!-- only matlab -->
<!-- R: 4533 4551 -->
<!-- end only -->
<!-- only python -->
```python
cate = causal.fit_results()["cate_mean"]
check(4551, range=[cate.min(), cate.max()])
cate.min(), cate.max()
```
<!-- R: 4551 -->
<!-- end only -->
<!-- only ruby -->
The individual effects are all the same (the last line, their smallest and largest).
<!-- end only -->
<!-- only javascript -->
The individual effects are all the same.
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only java csharp php swift -->

<!-- end only -->
<!-- only go rust java csharp php erlang swift stata -->
The individual effects are all the same:
<!-- end only -->

<!-- only stata -->
```stata
predict cate, cate
summarize cate
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, #{cate_mean := Cate}} = bartmachine:fit_results(ConstrainedCausal),
io:format("~s ~s~n", [Show(R7(lists:min(Cate))), Show(R7(lists:max(Cate)))]).
```
<!-- end only -->
<!-- only rust -->
```rust
let cate = &constrained.fit_results()?["cate_mean"].values;
println!("{} {}", r7(cate.iter().copied().fold(f64::INFINITY, f64::min)), r7(cate.iter().copied().fold(f64::NEG_INFINITY, f64::max)));
```
<!-- end only -->
<!-- only go -->
```go
cate := Must(constrainedCausal.FitResults()).Values("cate_mean")
fmt.Println(R7(slices.Min(cate)), R7(slices.Max(cate)))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift stata -->
<!-- R: 4551 -->
<!-- end only -->
<!-- only swift -->
```swift
let constrainedCate = try constrainedCausal.fitResults().vector("cate_mean")
print(Report.signif(constrainedCate.min()!, 7), Report.signif(constrainedCate.max()!, 7))
```
<!-- end only -->
<!-- only php -->
```php
$cate = $constrained->fitResults()['cate_mean'];
echo Report::signif(min($cate), 7), ' ', Report::signif(max($cate), 7), "\n";
```
<!-- end only -->
<!-- only csharp -->
```csharp
double[] cate = constrained.FitResults().Vector("cate_mean");
Console.WriteLine($"{Report.Signif(cate.Min(), 7)} {Report.Signif(cate.Max(), 7)}");
```
<!-- end only -->
<!-- only java -->
```java
double[] cate = constrained.fitResults().get("cate_mean");
System.out.println(Report.signif(Arrays.stream(cate).min().orElseThrow(), 7) + " " + Report.signif(Arrays.stream(cate).max().orElseThrow(), 7));
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->
<!-- only go rust java csharp php erlang swift stata -->

<!-- end only -->
<!-- only swift -->
## Calibration and other packages
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Calibration and other packages
<!-- end only -->

R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's `calibration-report.md`.

<!-- only swift -->
## Interoperability

### Other languages
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Interoperability

## Other languages
<!-- end only -->

<!-- only go rust erlang ruby javascript python matlab -->
R's vignette moves the model of *Model persistence across sessions and languages* between languages: R saves it and writes the first four rows of its
data to `x_new.csv` with `write.csv`, which writes 15 significant digits, and every language predicts from that file the same four numbers, which
differ a little from those of the saved model above because the rows were rounded. Here the rows are written as `write.csv` writes them, and {{go rust
erlang ruby matlab: read back:}} {{javascript: read back, and the file saved above predicts them:}} {{python: the file saved above predicts them:}}
<!-- end only -->
<!-- only java csharp php swift stata -->
R's vignette moves the model of *Model persistence across sessions and languages* between languages, through a file of four rows that R writes; that
example is not repeated here. Its other subsections, on other R packages and on AI assistants, concern R alone.
<!-- end only -->
<!-- only go rust erlang -->

<!-- end only -->
<!-- only erlang -->
```erlang
XNewRows = Rows([1, 2, 3, 4], XInt),
XNewCsv = [lists:join(",", [[$", XNewName, $"] || {XNewName, _} <- XNewRows]), $\n
           | [[lists:join(",", [float_to_list(float(lists:nth(XNewI, XNewValues)), [{scientific, 14}]) || {_, XNewValues} <- XNewRows]), $\n]
              || XNewI <- [1, 2, 3, 4]]],
XNew = filename:join(filename:dirname(Demo), "x_new.csv"),
ok = file:write_file(XNew, XNewCsv),
{ok, FromCsv} = bartmachine:predict(Loaded, ReadCSV(XNew)),
io:format("~s~n", [RVector(FromCsv)]).
```
<!-- end only -->
<!-- only rust -->
```rust
let rows = train.rows(&[0, 1, 2, 3]).without(&["y"]);
let mut csv = rows.names.iter().map(|n| format!("\"{n}\"")).collect::<Vec<_>>().join(",") + "\n";
for i in 0..4 {
    csv += &(rows.names.iter().map(|n| format!("{:.14e}", rows.numbers(n)[i])).collect::<Vec<_>>().join(",") + "\n");
}
let x_new = std::env::temp_dir().join("x_new.csv");
std::fs::write(&x_new, csv)?;
println!("{}", r_vector(&bart_machine.predict(&read_csv(&x_new).table()?)?));
```
<!-- end only -->
<!-- only go -->
```go
rows := train.Rows([]int{0, 1, 2, 3}).Without("y")
var lines []string
for i := -1; i < 4; i++ {
	var fields []string
	for _, c := range rows {
		if i < 0 {
			fields = append(fields, strconv.Quote(c.Name))
		} else {
			fields = append(fields, strconv.FormatFloat(c.Numbers[i], 'e', 14, 64))
		}
	}
	lines = append(lines, strings.Join(fields, ","))
}
xNew := filepath.Join(os.TempDir(), "x_new.csv")
if err := os.WriteFile(xNew, []byte(strings.Join(lines, "\n")+"\n"), 0o644); err != nil {
	panic(err)
}
fmt.Println(RVector(Must(bartMachine.Predict(ctx, ReadCSV(xNew).Table()))))
```
<!-- end only -->
<!-- only go rust erlang -->
<!-- output -->
<!-- R: 5307 -->
<!-- end only -->
<!-- only go rust erlang -->

<!-- end only -->
<!-- only matlab -->
```matlab
friedmanX = withoutField(readCsv(fullfile(DATA, 'friedman_interactions_train.csv')), 'y');
csvFile = [tempname() '.csv'];
names = fieldnames(friedmanX)';
out = fopen(csvFile, 'w');   % R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
fprintf(out, '%s\n', strjoin(names, ','));
for i = 1:4
    fprintf(out, '%s\n', strjoin(cellfun(@(n) sprintf('%.15g', friedmanX.(n)(i)), names, 'UniformOutput', false), ','));
end
fclose(out);
demo = bartmachine.bartMachineLoad(modelFile);   % the file of bart_machine_save, from R or any other language
yNew = predict(demo, readCsv(csvFile));
fprintf('%.6f ', yNew); fprintf('\n');
check(5307, 'y_hat', yNew');
delete(csvFile); delete(modelFile);
```
<!-- end only -->
<!-- only matlab stata -->

<!-- end only -->
<!-- only python -->
```python
friedman = pd.read_csv(DATA / "friedman_interactions_train.csv").drop(columns="y")
csv = Path(tempfile.mkdtemp()) / "x_new.csv"
friedman.iloc[:4].to_csv(csv, index=False, float_format="%.15g")   # R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE)
model = bm.bart_machine_load(path)                                              # the file of bart_machine_save, from R or any other language
check(5307, y_hat=model.predict(pd.read_csv(csv)))
model.predict(pd.read_csv(csv)).round(6)
```
<!-- end only -->
<!-- only python matlab -->
<!-- R: 5307 -->
<!-- end only -->
<!-- only javascript -->
```js
const friedmanX = without(readCsv(`${DATA}/friedman_interactions_train.csv`), "y");
const csvPath = join(mkdtempSync(join(tmpdir(), "bart-")), "x_new.csv");
// R's write.csv(bart_machine$X[1:4, ], "x_new.csv", row.names = FALSE): 15 significant digits
const columnNames = Object.keys(friedmanX);
writeFileSync(csvPath, [columnNames.join(","), ...range(0, 4).map((i) => columnNames.map((n) => Number(friedmanX[n][i].toPrecision(15))).join(","))].join("\n") + "\n");
const demo = await bm.bartMachineLoad(path); // the file of bart_machine_save, from R or any other language
const yNew = await demo.predict(readCsv(csvPath));
check(5307, { y_hat: yNew });
console.log(round(yNew, 6));
```
<!-- end only -->
<!-- only ruby -->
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
<!-- end only -->
<!-- only java csharp php ruby javascript swift python matlab -->

<!-- end only -->
<!-- only swift -->
## Discussion
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
# Discussion
<!-- end only -->

The {{go java csharp php javascript swift python stata: package}} {{rust: crate}} {{erlang: application}} {{ruby: gem}} {{matlab: toolbox}} brings the
engine of the R package to {{go rust java csharp php ruby javascript swift python stata: {{lang}},}} {{erlang: {{lang}} (and Elixir),}} {{matlab: {{lang}} and Octave,}} with the same models, the same numbers and the same {{go rust java csharp php erlang ruby swift python matlab stata: files.}}
{{javascript: files, in Node and in browsers.}} What R adds on top of the engine is mostly a few {{go rust java csharp php erlang ruby javascript
swift python matlab: lines of {{lang}},}} {{stata: {{lang}} commands,}} as this page shows. Every function of R's package has a counterpart in the {{go java csharp php javascript swift python stata: package,}} {{rust: crate,}} {{erlang: application,}} {{ruby: gem,}} {{matlab: toolbox,}} under R's name in the style of {{lang}}; `bindings/LANGUAGES.md` in the repository lists them, and the few things that only R has, such as drawing every tree to a file and the plots of `check_assumption_independence`.

<!-- only swift -->
It needs nothing but {{lang}} 5.9 or later.
<!-- end only -->
<!-- only swift -->

<!-- end only -->
<!-- only matlab -->
The numbers of this vignette are written for `check_vignette.py` when the environment variable `BARTMACHINE_VIGNETTE_NUMBERS` names a file:
<!-- end only -->
<!-- only matlab -->
<!-- helper -->
```matlab
target = getenv('BARTMACHINE_VIGNETTE_NUMBERS');
if ~isempty(target)
    fid = fopen(target, 'w'); fprintf(fid, '%s', jsonencode(VIGNETTE_NUMBERS)); fclose(fid);
end
```
<!-- end only -->
<!-- only matlab -->

<!-- end only -->
<!-- only javascript python -->
The numbers of this {{javascript: document,}} {{python: vignette,}} compared with those of R's by {{scripts_check_vignette_py}}:
<!-- end only -->
<!-- only python -->
<!-- helper -->
```python
import json, os
if "BARTMACHINE_VIGNETTE_NUMBERS" in os.environ:
    Path(os.environ["BARTMACHINE_VIGNETTE_NUMBERS"]).write_text(json.dumps(NUMBERS))
```
<!-- end only -->
<!-- only javascript -->
<!-- helper -->
```js
if (process.env.BARTMACHINE_VIGNETTE_NUMBERS) writeFileSync(process.env.BARTMACHINE_VIGNETTE_NUMBERS, JSON.stringify(NUMBERS));
```
<!-- end only -->
<!-- only javascript python -->

<!-- end only -->
<!-- only swift -->
### Future work
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Future work
<!-- end only -->

R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and `ROADMAP.md` in the repository
has the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here.
R's package
and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for many
classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately (`gpu/README.md` in the repository); it is off by default, and models are
always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version 2.5.0.

<!-- only ruby -->
# Sampling to Modify Tree Structure
<!-- end only -->
<!-- only erlang -->
<!-- theory.md: appendix (copied by guides/vignette_tool.py from bindings/vignette/theory.md: do not edit by hand) -->
<!-- end only -->
<!-- only java csharp php -->
<!-- theory part 2 -->
<!-- end only -->
<!-- only rust -->
<!-- theory.md: appendix (copied by docs/fill_theory.py from bindings/vignette/theory.md: do not edit by hand) -->
<!-- end only -->
<!-- only go -->
<!-- theory.md: appendix (copied by docs/vignette_tool.py from bindings/vignette/theory.md: do not edit by hand) -->
<!-- end only -->
<!-- only go rust java csharp php erlang -->
<!-- generated -->
<!-- end only -->
<!-- only java csharp php -->
<!-- end theory part 2 -->
<!-- end only -->
<!-- only go rust erlang -->
<!-- end of theory.md -->
<!-- end only -->

<!-- only stata -->
# Also see
<!-- end only -->
<!-- only swift -->
## Sampling to Modify Tree Structure
<!-- end only -->
<!-- only ruby -->
See [vignette_theory.md](vignette_theory.md), section "Sampling to Modify Tree Structure": the grow, prune and change proposals and their
Metropolis-Hastings ratios.
<!-- end only -->
<!-- only ruby javascript swift python matlab stata -->

<!-- end only -->
<!-- only stata -->
[bartmachine](help:bartmachine); the theory:
[bartmachine_vignette_theory.md](https://github.com/kapelner/bartMachine/blob/master/stata/bartmachine_vignette_theory.md)
<!-- end only -->
<!-- only python matlab -->
<!-- theory appendix -->
<!-- generated -->
<!-- end theory appendix -->
<!-- end only -->
<!-- only swift -->
The appendix on the Metropolis-Hastings steps that modify the trees (grow, prune and change) is the second part of
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md#sampling-to-modify-tree-structure).
<!-- end only -->
<!-- only javascript -->
# Appendix
<!-- end only -->
<!-- only ruby -->
<!-- helper -->
```ruby
File.write(ENV["BARTMACHINE_VIGNETTE_NUMBERS"], JSON.generate(NUMBERS)) if ENV["BARTMACHINE_VIGNETTE_NUMBERS"]
```
<!-- end only -->
<!-- only ruby javascript swift python matlab stata -->

<!-- end only -->
<!-- only javascript -->
The appendix of R's vignette, "Sampling to Modify Tree Structure" (the grow, prune and change proposals and their Metropolis-Hastings ratios), is the
second part of [vignette_theory.md](vignette_theory.md).

<!-- end only -->