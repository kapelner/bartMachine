# bartMachine in 14 languages: what each can do, and what it calls things

For people and coding agents choosing or translating between languages. Every package runs the same engine, so for the same data, options
and seed it gives the same numbers as R, bit for bit, and reads and writes the same model file (`CONTRACT.md`). What differs is what each
package exposes, and its names. Surveyed from the packages' sources on 2026-12-20 (bartMachine 2.3.0); when in doubt, the package's own
README and reference win. Gaps that are planned are in ROADMAP.md under "The other languages: what R does that they don't yet".

## Installing

| Language | Package | Install | Docs in the repository |
|---|---|---|---|
| R | `bartMachine` | `install.packages("bartMachine")` | `bartMachine/vignettes`, https://kapelner.github.io/bartMachine/ (also `llms.txt`) |
| Python | `bartmachine` | `pip install bartmachine` (once on PyPI; until then build `python/`) | `python/docs/` (Sphinx: guide and vignette notebooks) |
| Julia | `BartMachine` | `Pkg.add("BartMachine")` (once registered; until then `julia/dev/build.jl` in a checkout) | `julia/docs/` (Documenter) |
| JavaScript | `bartmachine` | `npm install bartmachine` (once on npm); Node addon and WebAssembly for browsers | `javascript/docs/`, `javascript/examples/browser` |
| MATLAB / Octave | `bartmachine` | `addpath('<repo>/matlab')`, then `make` (a C++17 MEX compiler) | `matlab/doc/` (GettingStarted, Vignette) |
| Java | `io.github.kapelner:bartmachine` | a Maven `<dependency>` (not on Maven Central yet: `mvn install` in `java/`); JDK 22 or later | `java/docs/` |
| C# | `BartMachine` | `dotnet add package BartMachine` | `csharp/docs/` (DocFX) |
| Ruby | `bartmachine` | `gem install bartmachine` | `ruby/guide/`, `ruby/doc/` (YARD) |
| Rust | `bartmachine` | `bartmachine = "2.3"` in `[dependencies]` | https://docs.rs/bartmachine (module `guide`), `rust/docs/vignette.md` |
| Go | `github.com/kapelner/bartMachine/go/v2` | `go get github.com/kapelner/bartMachine/go/v2` | https://pkg.go.dev/github.com/kapelner/bartMachine/go/v2, `go/docs/vignette.md` |
| PHP | `kapelner/bartmachine` | `composer require kapelner/bartmachine` (FFI; preloading on web servers: `php/docs/web-servers.md`) | `php/docs/` |
| Erlang / Elixir | `bartmachine` | from Hex: `{deps, [bartmachine]}.`, or `{:bartmachine, "~> 2.3"}` | `erlang/guides/` (ex_doc) |
| Swift | `BartMachine` | `.package(path: "<repo>/swift")` (the split repository `kapelner/bartMachine-swift` does not exist yet); tested on Linux only | `swift/Sources/BartMachine/BartMachine.docc` |
| Stata | `bartmachine` | `net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/")` (`stata/README.md`); a plugin with the engine, Stata 14.1 or later | `help bartmachine`, `stata/bartmachine_vignette.do` |

## What every package has

Regression; binary classification (any two labels); multiclass classification (more than two labels, chosen automatically); predictions;
credible and prediction intervals; posterior draws; partial dependence; inclusion proportions and split counts, also over replicate fits
(R's `investigate_var_importance`); interaction counts; R-hat and bulk / tail effective sample sizes; saving and loading the engine's model
file (`bart_machine_save` / `bart_machine_load` in R); the permutation test of covariate importance (`cov_importance_test`), for some
columns or all; variable selection by permutation (`var_selection_by_permute`); cross-validation over a grid of options (see below); R's
plots (see below); causal effects of a binary treatment (S-learner); discrete-time survival with the hazard ratio; hurdle models; R's
printed `summary()` of a plain model, as text; arrays of models (`bartMachineArr`), RMSE by number of trees, the error metrics of
regression and classification; and a way to stop a long call (Ctrl+C, a flag, a cancel token or a progress callback, as the language
allows). Stata has most of these through its commands: see its row below.

## What only R has (as of 2.3.0)

- Ordinal models and the additions to the sampler: a linear part, random intercepts, censored and interval-censored regression (and the
  survival curves of an accelerated failure time model), heteroskedastic noise.
- Bayesian causal forests (`bart_machine_bcf`, and `bart_machine_causal(method = "bcf")`).
- `linearity_test`, `check_assumption_homoskedasticity` and `check_assumption_independence` (2.3.0), and the early stop of permutation tests (`stop_alpha`).
- The full convergence diagnostics (`bart_machine_convergence_diagnostics`: Geweke z, the number of leaves, f(x) at chosen rows, the flags,
  and its printout). The other languages give R-hat and ESS only.
- The printed summaries of the causal, survival, competing-risks, recurrent and hurdle models, and of multiclass models: the other languages
  return the same numbers as named arrays, not R's text.
- R's messages and warnings during a fit ("Missing data feature ON", which class is the target, rows dropped, ...).
- `k_fold_cv`'s full set of error metrics and `bartMachineCV`'s refit at the best point; random, halving or Bayesian-optimization search;
  `var_selection_by_permute_cv`.
- `dummify_data` and the node functions (`extract_raw_node_data`, `node_prediction_training_data_indices`, `get_projection_weights`).
- `tidy()` / `augment()` of causal models (broom-style).

## Where the 13 differ

| | Python | Julia | JavaScript | MATLAB | Java | C# | Ruby | Rust | Go | PHP | Erlang | Swift | Stata |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| cross-validation picks the best grid point | – | – | – | – | yes | yes | – | – | – | yes | – | yes | yes |
| plots | matplotlib | images, Plots.jl recipe | images | native | images | images | images | images | images | images | images | images | native graphs |
| competing risks with cumulative incidence | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | no |
| recurrent events | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | no |
| multiclass intervals and draws | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | yes | no |

"–": returns the out-of-fold predictions of every grid point only; compute the errors with the package's error helpers. "images": the shared
renderer draws R's plot as a PNG or pixel image. Also: PHP's functions default to one thread, not all cores; Swift has not been run on an Apple platform; Stata's plugin stops at Break by polling Stata's stop flag, tested with a stand-in for Stata, not yet by pressing Break in Stata.

## Names

Every package keeps R's statistical names and follows its language's conventions for case. Two names change everywhere:
`prob_rule_class` is `prob_rule` (or `probRule`), and `multiclass_method` is `method` (of the multiclass options). The threads, which R
sets once with `set_bart_machine_num_cores()`, are an option or argument of each call (`num_threads` or the language's spelling).

| Language | options (R's `num_trees`, `num_burn_in`, `num_samples`, `use_missing_data`; `seed`, `alpha`, `beta`, `k`, `q`, `nu` keep their names) | `conf_level` | threads |
|---|---|---|---|
| Python, Ruby | keyword arguments, R's names | `conf_level` | `num_threads` |
| Julia | keyword arguments, R's names | `conf_level` | `num_threads` |
| Erlang | keys of the options map, R's names | `conf_level` | `num_threads` |
| Rust | builder methods, R's names | argument | `num_threads` |
| JavaScript | option fields `numTrees`, `numBurnIn`, `numSamples`, `useMissingData` | `confLevel` | `numThreads` |
| Java | `BartOptions.builder()` `numTrees`, ... | `confLevel` | `RunOptions.threads(n)` |
| C# | `BartOptions` properties `NumTrees`, ..., `Seed`, `Alpha`, `K`, ... | `confLevel` | `numThreads` |
| Go | `Options` fields `NumTrees`, ..., `Seed(1)` | `confLevel` | `NumThreads` |
| PHP | named arguments of `Options`: `numTrees`, ... | `confLevel` | `numThreads` |
| Swift | `BartOptions` fields `numTrees`, ... | `confLevel` | `threads:` |
| MATLAB | name-value pairs `'NumTrees'`, ... (case and underscores ignored) | `'ConfLevel'` | `'NumThreads'` |
| Stata | options `trees()`, `burnin()`, `samples()`, `usemissing`, `seed()`, ... | `level()`, in percent | `threads()` |

| R | Python / Ruby / Julia | JavaScript | Java / C# / Swift / PHP | Go | Rust / Erlang | MATLAB | Stata |
|---|---|---|---|---|---|---|---|
| `bartMachine()` | `fit` (Julia: `fit(BartModel, X, y)`) | `fit` | `Bart.fit` (C# `Bart.Fit`) | `Fit` | Rust `Options::new()...fit`, Erlang `fit` | `bartmachine.fit` | `bartmachine` |
| `predict` | `predict`, `predict_class` (Julia `predict_classes`) | `predict`, `predictClass` | `predict`, `classify` | `Predict` | `predict` | `predict`, `predictClass` | `predict` |
| `calc_credible_intervals` | `credible_intervals` | `credibleIntervals` | `credibleIntervals` | `CredibleIntervals` | `credible_intervals` | `credibleIntervals` | `predict ..., credible` |
| `calc_prediction_intervals` | `prediction_intervals` | `predictionIntervals` | `predictionIntervals` | `PredictionIntervals` | `prediction_intervals` | `predictionIntervals` | `predict ..., prediction` |
| `bart_machine_save` | `save` (Julia `write(path, model)`) | `save` | `save` (Swift `write(to:)`) | `Save` | `save` | `save` | `bartmachine_save` |
| `bart_machine_load` | `load` (Julia `load_model`) | `load` | `Bart.load` | `Load`, `LoadAny` | Rust `bartmachine::load`, Erlang `load_any` | `bartmachine.load` | `bartmachine_use` |
| `investigate_var_importance` | `var_importance` (Julia `replicate_inclusion`) | `varImportance` | `Bart.variableImportance` | `InclusionOfReplicates` | `replicate_inclusion` | `varImportance` | `bartmachine_importance` |
| `k_fold_cv` | `cross_validate` | `crossValidate` | `Bart.crossValidate` | `CrossValidate` | `cross_validate` | `crossValidate` | `bartmachine_cv` |
| `var_selection_by_permute` | `select_variables` | `selectVariables` | `Bart.selectVariables` | `SelectVariables` | `select_variables` | `selectVariables` | `bartmachine_select` |
| `cov_importance_test` | `permutation_test` | `permutationTest` | `Bart.permutationTest` | `PermuteColumns` | `permutation_test` | `permutationTest` | `bartmachine_permtest` |
| `pd_plot` | `partial_dependence` (+ plot) | `partialDependence` | `partialDependence` | `PartialDependence` | `partial_dependence` | `plotPartialDependence` | `bartmachine_pd` |
| `bart_machine_causal` | `fit_causal` | `fitCausal` | `WrapperModel.fitCausal` | `FitCausal` | `fit_causal` | `fitCausal` | `bartmachine_causal` |
| `bart_machine_survival` | `fit_survival` | `fitSurvival` | `WrapperModel.fitSurvival` | `FitSurvival` | `fit_survival` | `fitSurvival` | `bartmachine_survival` |
| `bart_machine_hurdle` | `fit_hurdle` | `fitHurdle` | `WrapperModel.fitHurdle` | `FitHurdle` | `fit_hurdle` | `fitHurdle` | `bartmachine_hurdle` |

C# capitalizes every method (`Predict`, `CredibleIntervals`, `WrapperModel.FitCausal`, ...).

## For agents without a language

The MCP servers (`mcp/README.md`) give assistants that don't write code fits, predictions with intervals, causal, survival and hurdle models, tests and
diagnostics as tools. There are three, with the same tools and model files: in R, with the R package (`Rscript -e "bartMachine::mcp_serve()"`), in Python
(`uvx bartmachine-mcp`) and in JavaScript (`npx -y bartmachine-mcp`), the last two once they are published. What only R has (above) only the R server has.
