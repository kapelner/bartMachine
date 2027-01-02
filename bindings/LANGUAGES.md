# bartMachine in 14 languages: what each can do, and what it calls things

For people and coding agents choosing or translating between languages. Every package runs the same engine, so for the same data, options
and seed it gives the same numbers as R, bit for bit, and reads and writes the same model file (`CONTRACT.md`). The functions have R's names in every
language, in its case style; what differs is where they live, and the little that a language leaves out. The tables marked as generated come from `parity.csv`, the manifest of R's exports and their counterparts, which `scripts/check_parity.py` holds against the
packages' sources; edit the manifest, not them. When in doubt, the package's own README and reference win. Gaps that are planned are in ROADMAP.md under "The other languages: what R does that they
don't yet".

## Installing

| Language | Package | Install | Docs in the repository |
|---|---|---|---|
| R | `bartMachine` | `install.packages("bartMachine")` | `R/vignettes`, https://kapelner.github.io/bartMachine/ (also `llms.txt`) |
| Python | `bartmachine` | `pip install bartmachine` (once on PyPI; until then build `python/`) | `python/docs/` (Sphinx: guide and vignette notebooks) |
| Julia | `BartMachine` | `Pkg.add("BartMachine")` (once registered; until then `julia/dev/build.jl` in a checkout) | `julia/docs/` (Documenter) |
| JavaScript | `bartmachine` | `npm install bartmachine` (once on npm); Node addon and WebAssembly for browsers | `javascript/docs/`, `javascript/examples/browser` |
| MATLAB / Octave | `bartmachine` | `addpath('<repo>/matlab')`, then `make` (a C++17 MEX compiler) | `matlab/doc/` (GettingStarted, Vignette) |
| Java | `io.github.kapelner:bartmachine` | a Maven `<dependency>` (not on Maven Central yet: `mvn install` in `java/`); JDK 22 or later | `java/docs/` |
| C# | `BartMachine` | `dotnet add package BartMachine` | `csharp/docs/` (DocFX) |
| Ruby | `bartmachine` | `gem install bartmachine` | `ruby/guide/`, `ruby/doc/` (YARD) |
| Rust | `bartmachine` | `bartmachine = "2.4"` in `[dependencies]` | https://docs.rs/bartmachine (module `guide`), `rust/docs/vignette.md` |
| Go | `github.com/kapelner/bartMachine/go/v2` | `go get github.com/kapelner/bartMachine/go/v2` | https://pkg.go.dev/github.com/kapelner/bartMachine/go/v2, `go/docs/vignette.md` |
| PHP | `kapelner/bartmachine` | `composer require kapelner/bartmachine` (FFI; preloading on web servers: `php/docs/web-servers.md`) | `php/docs/` |
| Erlang / Elixir | `bartmachine` | from Hex: `{deps, [bartmachine]}.`, or `{:bartmachine, "~> 2.4"}` | `erlang/guides/` (ex_doc) |
| Swift | `BartMachine` | `.package(path: "<repo>/swift")` (the split repository `kapelner/bartMachine-swift` does not exist yet); tested on Linux only | `swift/Sources/BartMachine/BartMachine.docc` |
| Stata | `bartmachine` | `net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/")` (`stata/README.md`); a plugin with the engine, Stata 14.1 or later | `help bartmachine`, `stata/bartmachine_vignette.do` |

## What every package has

All that R's bartMachine exports but what the next section lists:

- regression; binary classification (any two labels); multiclass classification (more than two labels); predictions, credible and prediction intervals, posterior draws, partial dependence;
- arrays of models (`bartMachineArr`), cross-validation with R's errors, `bartMachineCV` with its grid and its searches (random, halving, Bayesian optimization);
- variable importance, interactions, variable selection by permutation and by cross-validation, the permutation test of covariates, the linearity test;
- causal effects (S-learner and Bayesian causal forests), survival with the hazard ratio, competing risks, recurrent events, hurdle models;
- the additions to the sampler: a linear part, random intercepts, censored and interval-censored responses with the survival curves of the accelerated failure time model, ordinal responses,
  heteroskedastic noise;
- the convergence diagnostics, the checks of the assumptions about the noise, the nodes of the trees and the projection weights;
- R's plots, its printed summaries as text, the messages of a fit on request (`verbose`, off by default), saving and loading the engine's model file (`bart_machine_save` / `bart_machine_load` in R);
- a way to stop a long call (Ctrl+C, a flag, a cancel token or a progress callback, as the language allows).

## What only R has

<!-- generated from parity.csv by scripts/check_parity.py --write: only-r -->
- `bart_machine_num_cores`: The caller gives the number of threads with the call, the options or the model, so there is no setting of a session to ask for; the number that a fit used is num_cores of summary_values.
- `bart_machine_upgrade`: It returns the model as it is and exists only so that R scripts written for bartMachine 1.x still run.
- `predict.bartMachine (keep_in_memory)`: The other languages keep nothing of the data between predictions, so there is nothing to choose.
- `bart_machine_export (keep_leaf_y_avg)`: The averages of the leaves are only in R's own .rds format; the model file that all languages share does not hold them, whoever writes it.
- `bartMachine (soft_splits)`: An experimental prototype for regression in R only, off by default. Taking it further, and to the other languages, is not planned: on real data it showed no clear gain over ordinary trees (ROADMAP.md, "Not planned").
<!-- end of only-r -->

## Where the 13 differ

<!-- generated from parity.csv by scripts/check_parity.py --write: differ -->
| R | not in | why |
|---|---|---|
| `mcp_serve` | Julia, MATLAB, Java, C#, Ruby, Rust, Go, PHP, Erlang, Swift, Stata | The MCP server is a program that an assistant starts, whatever the language of its user: npx -y bartmachine-mcp and uvx bartmachine-mcp need neither R nor a clone (mcp/README.md) |
| `bart_machine_progress (draws)` | Stata | Stata: bart_machine_watch draws them and stores none |
<!-- end of differ -->

Also:

- **Plots**: Python draws them with matplotlib, MATLAB and Stata with their own graphics. The others return R's plot as a PNG or pixel image from the shared renderer; Julia also has a recipe for Plots.jl.
- **The trees drawn to files** (`print_tree_illustrations`, off by default): R's file names in the language's working directory, and R's nodes, rules and values, drawn by the shared renderer.
  JavaScript in a browser has no files and refuses it. R draws none for multiclass models and those built on the fits, and neither does any language.
- **Threads**: PHP's functions default to one thread, not all cores.
- **Platforms**: Swift has not been run on an Apple platform; Stata's plugin stops at Break by polling Stata's stop flag, tested with a stand-in for Stata, not yet by pressing Break in Stata.
  Each package's `TESTED.md` says what was run where.

## Names

R's functions have R's names in every language, in its case style: `calc_credible_intervals`, `calcCredibleIntervals` or `CalcCredibleIntervals`; `CONTRACT.md` ("Names") lists the few exceptions.
The arguments and options have R's names too. The threads, which R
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
| Stata | options with R's names: `num_trees()`, `num_burn_in()`, `num_samples()`, `use_missing_data`, `seed()`, ... | `level()`, in percent | `threads()` |

R's functions and methods (`predict.bartMachineCausal` is `predict()` of a causal model) and their names. A name with a class before it is a method or a static function of it; "(option)" is an option or
argument of the calls; –: not there, for the reason above. MATLAB's functions are in the package `bartmachine`.

<!-- generated from parity.csv by scripts/check_parity.py --write: names -->
| R | Python | Ruby | Julia | Rust | Erlang |
|---|---|---|---|---|---|
| `bartMachine` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` | `Options::bart_machine`, `Options::bart_machine_multiclass`, `Options::bart_machine_extended`, `Options::bart_machine_ordinal` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` |
| `build_bart_machine` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` | `Options::bart_machine`, `Options::bart_machine_multiclass`, `Options::bart_machine_extended`, `Options::bart_machine_ordinal` | `bart_machine`, `bart_machine_multiclass`, `bart_machine_extended`, `bart_machine_ordinal` |
| `bartMachineCV` | `bart_machine_cv` | `bart_machine_cv` | `bart_machine_cv` | `Options::bart_machine_cv`, `Options::bart_machine_multiclass_cv` | `bart_machine_cv` |
| `build_bart_machine_cv` | `bart_machine_cv` | `bart_machine_cv` | `bart_machine_cv` | `Options::bart_machine_cv`, `Options::bart_machine_multiclass_cv` | `bart_machine_cv` |
| `bartMachineArr` | `bart_machine_arr` | `bart_machine_arr` | `bart_machine_arr` | `Options::bart_machine_arr` | `bart_machine_arr` |
| `predict_bartMachineArr` | `predict_bart_machine_arr` | `predict_bart_machine_arr` | `predict_bart_machine_arr` | `predict_bart_machine_arr` | `predict_bart_machine_arr` |
| `k_fold_cv` | `k_fold_cv` | `k_fold_cv` | `k_fold_cv` | `Options::k_fold_cv` | `k_fold_cv` |
| `var_selection_by_permute` | `var_selection_by_permute` | `var_selection_by_permute` | `var_selection_by_permute` | `Options::var_selection_by_permute` | `var_selection_by_permute` |
| `var_selection_by_permute_cv` | `var_selection_by_permute_cv` | `var_selection_by_permute_cv` | `var_selection_by_permute_cv` | `Options::var_selection_by_permute_cv` | `var_selection_by_permute_cv` |
| `cov_importance_test` | `cov_importance_test` | `cov_importance_test` | `cov_importance_test` | `Options::cov_importance_test` | `cov_importance_test` |
| `linearity_test` | `linearity_test` | `linearity_test` | `linearity_test` | `Options::linearity_test` | `linearity_test` |
| `investigate_var_importance` | `investigate_var_importance` | `investigate_var_importance` | `investigate_var_importance` | `Options::investigate_var_importance` | `investigate_var_importance` |
| `interaction_investigator` | `interaction_investigator` | `interaction_investigator` | `interaction_investigator` | `Options::interaction_investigator` | `interaction_investigator` |
| `rmse_by_num_trees` | `rmse_by_num_trees` | `rmse_by_num_trees` | `rmse_by_num_trees` | `Options::rmse_by_num_trees` | `rmse_by_num_trees` |
| `dummify_data` | `dummify_data` | `dummify_data` | `dummify_data` | `dummify_data` | `dummify_data` |
| `bart_predict_for_test_data` | `BartMachine.bart_predict_for_test_data` | `Model#bart_predict_for_test_data` | `bart_predict_for_test_data` | `Model::bart_predict_for_test_data` | `bart_predict_for_test_data` |
| `predict.bartMachine` | `BartMachine.predict`, `BartMachine.predict_class` | `Model#predict`, `Model#predict_class` | `predict`, `predict_class` | `Model::predict`, `Model::predict_class` | `predict`, `predict_class` |
| `bart_machine_get_posterior` | `BartMachine.bart_machine_get_posterior` | `Model#bart_machine_get_posterior` | `bart_machine_get_posterior` | `Model::bart_machine_get_posterior` | `bart_machine_get_posterior` |
| `bart_machine_get_sd_posterior` | `ExtendedModel.bart_machine_get_sd_posterior` | `ExtendedModel#bart_machine_get_sd_posterior` | `bart_machine_get_sd_posterior(::BartExtendedModel)` | `ExtendedModel::bart_machine_get_sd_posterior` | `bart_machine_get_sd_posterior(extended)` |
| `calc_credible_intervals` | `BartMachine.calc_credible_intervals` | `Model#calc_credible_intervals` | `calc_credible_intervals` | `Model::calc_credible_intervals` | `calc_credible_intervals` |
| `calc_prediction_intervals` | `BartMachine.calc_prediction_intervals` | `Model#calc_prediction_intervals` | `calc_prediction_intervals` | `Model::calc_prediction_intervals` | `calc_prediction_intervals` |
| `pd_plot` | `BartMachine.pd_plot` | `Model#pd_plot` | `pd_plot` | `Model::pd_plot` | `pd_plot` |
| `get_sigsqs` | `BartMachine.get_sigsqs` | `Model#get_sigsqs` | `get_sigsqs` | `Model::get_sigsqs` | `get_sigsqs` |
| `get_var_counts_over_chain` | `BartMachine.get_var_counts_over_chain` | `Model#get_var_counts_over_chain` | `get_var_counts_over_chain` | `Model::get_var_counts_over_chain` | `get_var_counts_over_chain` |
| `get_var_props_over_chain` | `BartMachine.get_var_props_over_chain` | `Model#get_var_props_over_chain` | `get_var_props_over_chain` | `Model::get_var_props_over_chain` | `get_var_props_over_chain` |
| `get_linear_part` | `ExtendedModel.get_linear_part` | `ExtendedModel#get_linear_part` | `get_linear_part(::BartExtendedModel)` | `ExtendedModel::get_linear_part` | `get_linear_part(extended)` |
| `get_cutpoints` | `ExtendedModel.get_cutpoints` | `ExtendedModel#get_cutpoints` | `get_cutpoints(::BartExtendedModel)` | `ExtendedModel::get_cutpoints` | `get_cutpoints(extended)` |
| `get_error_density` | `ExtendedModel.get_error_density` | `ExtendedModel#get_error_density` | `get_error_density(::BartExtendedModel)` | `ExtendedModel::get_error_density` | `get_error_density(extended)` |
| `bart_machine_aft_survival` | `ExtendedModel.bart_machine_aft_survival` | `ExtendedModel#bart_machine_aft_survival` | `bart_machine_aft_survival(::BartExtendedModel)` | `ExtendedModel::bart_machine_aft_survival` | `bart_machine_aft_survival(extended)` |
| `extract_raw_node_data` | `BartMachine.extract_raw_node_data` | `Model#extract_raw_node_data` | `extract_raw_node_data` | `Model::extract_raw_node_data` | `extract_raw_node_data` |
| `node_prediction_training_data_indices` | `BartMachine.node_prediction_training_data_indices` | `Model#node_prediction_training_data_indices` | `node_prediction_training_data_indices` | `Model::node_prediction_training_data_indices` | `node_prediction_training_data_indices` |
| `get_projection_weights` | `BartMachine.get_projection_weights` | `Model#get_projection_weights` | `get_projection_weights` | `Model::get_projection_weights` | `get_projection_weights` |
| `bart_machine_convergence_diagnostics` | `BartMachine.bart_machine_convergence_diagnostics` | `Model#bart_machine_convergence_diagnostics` | `bart_machine_convergence_diagnostics` | `Model::bart_machine_convergence_diagnostics` | `bart_machine_convergence_diagnostics` |
| `plot_convergence_diagnostics` | `BartMachine.plot_convergence_diagnostics` | `Plots.plot_convergence_diagnostics` | `plot_convergence_diagnostics` | `Model::plot_convergence_diagnostics` | `plot_convergence_diagnostics` |
| `plot_y_vs_yhat` | `BartMachine.plot_y_vs_yhat` | `Plots.plot_y_vs_yhat` | `plot_y_vs_yhat` | `plot::plot_y_vs_yhat` | `plot_y_vs_yhat` |
| `check_assumption_error_normality` | `BartMachine.check_assumption_error_normality` | `Model#check_assumption_error_normality` | `check_assumption_error_normality` | `Model::check_assumption_error_normality` | `check_assumption_error_normality` |
| `check_assumption_homoskedasticity` | `BartMachine.check_assumption_homoskedasticity` | `Model#check_assumption_homoskedasticity` | `check_assumption_homoskedasticity` | `Model::check_assumption_homoskedasticity` | `check_assumption_homoskedasticity` |
| `check_assumption_independence` | `BartMachine.check_assumption_independence` | `Model#check_assumption_independence` | `check_assumption_independence` | `Model::check_assumption_independence` | `check_assumption_independence` |
| `check_calibration` | `BartMachine.check_calibration` | `Model#check_calibration` | `check_calibration` | `Model::check_calibration` | `check_calibration` |
| `check_posterior_predictive` | `BartMachine.check_posterior_predictive` | `Model#check_posterior_predictive` | `check_posterior_predictive` | `Model::check_posterior_predictive` | `check_posterior_predictive` |
| `check_survival_predictions` | `SurvivalModel.check_survival_predictions` | `SurvivalModel#check_survival_predictions` | `check_survival_predictions` | `WrapperModel::check_survival_predictions` | `check_survival_predictions` |
| `check_causal_assumptions` | `CausalModel.check_causal_assumptions` | `CausalModel#check_causal_assumptions` | `check_causal_assumptions` | `WrapperModel::check_causal_assumptions` | `check_causal_assumptions` |
| `check_systematic_error_regions` | `BartMachine.check_systematic_error_regions` | `Model#check_systematic_error_regions` | `check_systematic_error_regions` | `Model::check_systematic_error_regions` | `check_systematic_error_regions` |
| `check_extrapolation` | `BartMachine.check_extrapolation` | `Model#check_extrapolation` | `check_extrapolation` | `Model::check_extrapolation` | `check_extrapolation` |
| `log_predictive_density` | `BartMachine.log_predictive_density` | `Model#log_predictive_density` | `log_predictive_density` | `Model::log_predictive_density` | `log_predictive_density` |
| `summary.bartMachine` | `BartMachine.summary_values` | `Model#summary_values` | `summary_values` | `Model::summary_values` | `summary_values` |
| `tidy.bartMachine` | `BartMachine.tidy` | `Model#tidy` | `tidy` | `Model::tidy` | `tidy` |
| `glance.bartMachine` | `BartMachine.glance` | `Model#glance` | `glance` | `Model::glance` | `glance` |
| `tidy.bartMachineCausal` | `CausalModel.tidy` | `CausalModel#tidy` | `tidy(::BartWrapperModel)` | `WrapperModel::tidy` | `tidy(wrapper)` |
| `augment.bartMachineCausal` | `CausalModel.augment` | `CausalModel#augment` | `augment(::BartWrapperModel)` | `WrapperModel::augment` | `augment(wrapper)` |
| `bart_machine_build_info` | `bart_machine_build_info` | `bart_machine_build_info` | `bart_machine_build_info` | `bart_machine_build_info` | `bart_machine_build_info` |
| `bart_machine_causal` | `bart_machine_causal` | `bart_machine_causal` | `bart_machine_causal` | `Options::bart_machine_causal` | `bart_machine_causal` |
| `bart_machine_survival` | `bart_machine_survival` | `bart_machine_survival` | `bart_machine_survival` | `Options::bart_machine_survival` | `bart_machine_survival` |
| `bart_machine_competing_risks` | `bart_machine_competing_risks` | `bart_machine_competing_risks` | `bart_machine_competing_risks` | `Options::bart_machine_competing_risks` | `bart_machine_competing_risks` |
| `bart_machine_recurrent` | `bart_machine_recurrent` | `bart_machine_recurrent` | `bart_machine_recurrent` | `Options::bart_machine_recurrent` | `bart_machine_recurrent` |
| `bart_machine_hurdle` | `bart_machine_hurdle` | `bart_machine_hurdle` | `bart_machine_hurdle` | `Options::bart_machine_hurdle` | `bart_machine_hurdle` |
| `bart_machine_count` | `bart_machine_count` | `bart_machine_count` | `bart_machine_count` | `Options::bart_machine_count` | `bart_machine_count` |
| `bart_machine_progress` | `BartMachineBuild.bart_machine_progress` | `BartMachineBuild#bart_machine_progress` | `bart_machine_progress` | `BartMachineBuild::bart_machine_progress` | `bart_machine_progress` |
| `bart_machine_stop` | `BartMachineBuild.bart_machine_stop` | `BartMachineBuild#bart_machine_stop` | `bart_machine_stop` | `BartMachineBuild::bart_machine_stop` | `bart_machine_stop` |
| `bart_machine_wait` | `BartMachineBuild.bart_machine_wait` | `BartMachineBuild#bart_machine_wait` | `bart_machine_wait` | `BartMachineBuild::bart_machine_wait` | `bart_machine_wait` |
| `bart_machine_watch` | `BartMachineBuild.bart_machine_watch` | `BartMachineBuild#bart_machine_watch` | `bart_machine_watch` | `BartMachineBuild::bart_machine_watch` | `bart_machine_watch` |
| `bart_machine_hazard_ratio` | `SurvivalModel.bart_machine_hazard_ratio` | `SurvivalModel#bart_machine_hazard_ratio` | `bart_machine_hazard_ratio` | `WrapperModel::bart_machine_hazard_ratio` | `bart_machine_hazard_ratio` |
| `predict.bartMachineCausal` | `CausalModel.predict` | `CausalModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_causal` | `predict(wrapper)` |
| `predict.bartMachineSurvival` | `SurvivalModel.predict` | `SurvivalModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_survival` | `predict(wrapper)` |
| `predict.bartMachineRecurrent` | `RecurrentModel.predict` | `RecurrentModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_recurrent` | `predict(wrapper)` |
| `predict.bartMachineHurdle` | `HurdleModel.predict` | `HurdleModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_hurdle` | `predict(wrapper)` |
| `predict.bartMachineCount` | `CountModel.predict` | `CountModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_count` | `predict(wrapper)` |
| `bart_machine_bcf` | `bart_machine_bcf` | `bart_machine_bcf` | `bart_machine_bcf` | `Options::bart_machine_bcf` | `bart_machine_bcf` |
| `bcf_effects` | `BcfModel.bcf_effects` | `BcfModel#bcf_effects` | `bcf_effects` | `BcfModel::bcf_effects` | `bcf_effects` |
| `bart_machine_save` | `BartMachine.bart_machine_save`, `BartMachine.to_bytes` | `Model#bart_machine_save`, `Model#to_bytes` | `bart_machine_save`, `bytes` | `Model::bart_machine_save`, `Model::to_bytes` | `bart_machine_save`, `to_binary` |
| `bart_machine_load` | `bart_machine_load`, `from_bytes` | `bart_machine_load`, `from_bytes` | `bart_machine_load` | `bart_machine_load`, `from_bytes` | `bart_machine_load`, `from_binary` |
| `bart_machine_export` | `BartMachine.bart_machine_save`, `BartMachine.to_bytes` | `Model#bart_machine_save`, `Model#to_bytes` | `bart_machine_save`, `bytes` | `Model::bart_machine_save`, `Model::to_bytes` | `bart_machine_save`, `to_binary` |
| `bart_machine_import` | `bart_machine_load`, `from_bytes` | `bart_machine_load`, `from_bytes` | `bart_machine_load` | `bart_machine_load`, `from_bytes` | `bart_machine_load`, `from_binary` |
| `print.bartMachine` | `BartMachine.summary` | `Model#summary` | `summary(::BartModel)` | `Model::summary` | `summary`, `print` |
| `print.bartMachine_convergence` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics#text` | `show(::ConvergenceDiagnostics)` | `ConvergenceDiagnostics::text` | `print_convergence_diagnostics` |
| `print.bartMachine_check` | `ModelCheck.text` | `ModelCheck#text` | `summary(::BartCheck)` | `CalibrationCheck::text` | `check_text` |
| `print.bartMachineCausal` | `CausalModel.summary` | `CausalModel#summary` | `summary(::BartWrapperModel)` | `WrapperModel::summary` | `summary(wrapper)` |
| `summary.bartMachineCausal` | `CausalModel.summary_values` | `CausalModel#summary_values` | `summary_values(::BartWrapperModel)` | `WrapperModel::summary_values` | `summary_values(wrapper)` |
| `print.bartMachineSurvival` | `SurvivalModel.summary` | `SurvivalModel#summary` | `summary(::BartWrapperModel)` | `WrapperModel::summary` | `summary(wrapper)` |
| `print.bartMachineHurdle` | `HurdleModel.summary` | `HurdleModel#summary` | `summary(::BartWrapperModel)` | `WrapperModel::summary` | `summary(wrapper)` |
| `print.bartMachineCount` | `CountModel.summary` | `CountModel#summary` | `summary(::BartWrapperModel)` | `WrapperModel::summary` | `summary(wrapper)` |
| `print.bartMachineBuild` | `BartMachineBuild.__str__` | `BartMachineBuild#to_s` | `show(::BartMachineBuild)` | `BartMachineBuild` | `print` |
| `summary.bartMachineCount` | `CountModel.summary` | `CountModel#summary` | `summary(::BartWrapperModel)` | `WrapperModel::summary` | `summary(wrapper)` |
| `print.bartMachineBCF` | `BcfModel.summary` | `BcfModel#summary` | `summary(::BartBcfModel)` | `BcfModel::summary` | `summary(bcf)` |
| `options(bartMachine.verbose)` | `verbose` (option) | `verbose` (option) | `verbose` (option) | `verbose` (option) | `verbose` (option) |
| `set_bart_machine_num_cores` | `num_threads` (option) | `num_threads` (option) | `num_threads` (option) | `num_threads` (option) | `num_threads` (option) |
| `set_bart_machine_gpu` | `set_bart_machine_gpu` | `set_bart_machine_gpu` | `set_bart_machine_gpu` | `set_bart_machine_gpu` | `set_bart_machine_gpu` |
| `bart_machine_gpu_status` | `bart_machine_gpu_status` | `bart_machine_gpu_status` | `bart_machine_gpu_status` | `bart_machine_gpu_status` | `bart_machine_gpu_status` |
| `bart_machine_gpu_devices` | `bart_machine_gpu_devices` | `bart_machine_gpu_devices` | `bart_machine_gpu_devices` | `bart_machine_gpu_devices` | `bart_machine_gpu_devices` |
| `mcp_serve` | `bartmachine-mcp (mcp/python)` | – | – | – | – |
| `pd_plot (multiclass)` | `MulticlassModel.pd_plot` | `MulticlassModel#pd_plot` | `pd_plot(::BartMulticlassModel)` | `MulticlassModel::pd_plot` | `pd_plot(multiclass)` |
| `investigate_var_importance (multiclass)` | `MulticlassModel.investigate_var_importance` | `MulticlassModel#investigate_var_importance` | `investigate_var_importance(::BartMulticlassModel)` | `MulticlassModel::investigate_var_importance` | `investigate_var_importance(multiclass)` |
| `cov_importance_test (multiclass)` | `cov_importance_test` | `cov_importance_test` | `cov_importance_test` | `Options::cov_importance_test_multiclass` | `cov_importance_test` |
| `calc_credible_intervals (multiclass)` | `MulticlassModel.calc_credible_intervals` | `MulticlassModel#calc_credible_intervals` | `calc_credible_intervals(::BartMulticlassModel)` | `MulticlassModel::calc_credible_intervals` | `calc_credible_intervals(multiclass)` |
| `bart_machine_get_posterior (multiclass)` | `MulticlassModel.bart_machine_get_posterior` | `MulticlassModel#bart_machine_get_posterior` | `bart_machine_get_posterior(::BartMulticlassModel)` | `MulticlassModel::bart_machine_get_posterior` | `bart_machine_get_posterior(multiclass)` |
| `bart_predict_for_test_data (multiclass)` | `MulticlassModel.bart_predict_for_test_data` | `MulticlassModel#bart_predict_for_test_data` | `bart_predict_for_test_data(::BartMulticlassModel)` | `MulticlassModel::bart_predict_for_test_data` | `bart_predict_for_test_data(multiclass)` |
| `summary.bartMachine (new_data)` | `new_data` (option) | `new_data` (option) | `new_data` (option) | `Model::summary_held_out` | `new_data` (option) |
| `summary.bartMachine (sampling_error)` | `BartMachine.summary_values` | `Model#summary_values` | `summary_values` | `Model::summary_values` | `summary_values` |
| `predict.bartMachine (summarize_posterior_via)` | `summarize_posterior_via` (option) | `summarize_posterior_via` (option) | `summarize_posterior_via` (option) | `Model::predict_via`, `ExtendedModel::predict_via` | `summarize_posterior_via` (option) |
| `bart_predict_for_test_data (summarize_posterior_via)` | `summarize_posterior_via` (option) | `summarize_posterior_via` (option) | `summarize_posterior_via` (option) | `Model::bart_predict_for_test_data_via`, `ExtendedModel::bart_predict_for_test_data_via` | `summarize_posterior_via` (option) |
| `k_fold_cv (summarize_posterior_via)` | `summarize_posterior_via` (option) | `summarize_posterior_via` (option) | `summarize_posterior_via` (option) | `Options::k_fold_cv_via` | `summarize_posterior_via` (option) |
| `predict.bartMachineCausal (draws)` | `CausalModel.predict` | `CausalModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_causal` | `predict(wrapper)` |
| `predict.bartMachineHurdle (draws)` | `HurdleModel.predict` | `HurdleModel#predict` | `predict(::BartWrapperModel)` | `WrapperModel::predict_hurdle` | `predict(wrapper)` |
| `bcf_effects (draws of a bcf)` | `BcfModel.bcf_effects` | `BcfModel#bcf_effects` | `bcf_effects(::BartBcfModel)` | `BcfModel::bcf_effects` | `bcf_effects(bcf)` |
| `tidy.bartMachineCausal (bcf)` | `BcfModel.tidy` | `BcfModel#tidy` | `tidy(::BartBcfModel)` | `BcfModel::tidy` | `tidy(bcf)` |
| `augment.bartMachineCausal (bcf)` | `BcfModel.augment` | `BcfModel#augment` | `augment(::BartBcfModel)` | `BcfModel::augment` | `augment(bcf)` |
| `plot_y_vs_yhat (additions to the sampler)` | `ExtendedModel.plot_y_vs_yhat` | `Plots.plot_y_vs_yhat` | `plot_y_vs_yhat` | `plot::plot_y_vs_yhat` | `plot_y_vs_yhat` |
| `check_assumption_error_normality (additions to the sampler)` | `ExtendedModel.check_assumption_error_normality` | `ExtendedModel#check_assumption_error_normality` | `check_assumption_error_normality(::BartExtendedModel)` | `ExtendedModel::check_assumption_error_normality` | `check_assumption_error_normality(extended)` |
| `bart_machine_convergence_diagnostics (additions to the sampler)` | `ExtendedModel.bart_machine_convergence_diagnostics` | `ExtendedModel#bart_machine_convergence_diagnostics` | `bart_machine_convergence_diagnostics(::BartExtendedModel)` | `ExtendedModel::bart_machine_convergence_diagnostics` | `bart_machine_convergence_diagnostics(extended)` |
| `get_projection_weights (more than 800 rows)` | `BartMachine.get_projection_weights` | `Model#get_projection_weights` | `get_projection_weights` | `Model::get_projection_weights` | `get_projection_weights` |
| `extract_raw_node_data (more than 800 nodes)` | `BartMachine.extract_raw_node_data` | `Model#extract_raw_node_data` | `extract_raw_node_data` | `Model::extract_raw_node_data` | `extract_raw_node_data` |
| `calc_prediction_intervals (num_draws_per_row)` | `num_draws_per_row` (option) | `num_draws_per_row` (option) | `num_draws_per_row` (option) | `Model::calc_prediction_intervals` | `num_draws_per_row` (option) |
| `bartMachine (print_tree_illustrations)` | `print_tree_illustrations` (option) | `print_tree_illustrations` (option) | `print_tree_illustrations` (option) | `print_tree_illustrations` (option) | `print_tree_illustrations` (option) |
| `k_fold_cv (ordinal)` | `k_fold_cv` | `k_fold_cv` | `k_fold_cv` | `Options::k_fold_cv_ordinal` | `k_fold_cv` |
| `bartMachineCV (ordinal)` | `bart_machine_cv` | `bart_machine_cv` | `bart_machine_cv` | `Options::bart_machine_ordinal_cv` | `bart_machine_cv` |
| `cov_importance_test (ordinal)` | `cov_importance_test` | `cov_importance_test` | `cov_importance_test` | `Options::cov_importance_test_ordinal` | `cov_importance_test` |
| `pd_plot (ordinal)` | `ExtendedModel.pd_plot` | `ExtendedModel#pd_plot` | `pd_plot(::BartExtendedModel)` | `ExtendedModel::pd_plot` | `pd_plot(extended)` |
| `investigate_var_importance (ordinal)` | `investigate_var_importance` | `investigate_var_importance` | `investigate_var_importance` | `Options::investigate_var_importance_ordinal` | `investigate_var_importance` |
| `interaction_investigator (ordinal)` | `interaction_investigator` | `interaction_investigator` | `interaction_investigator` | `Options::interaction_investigator_ordinal` | `interaction_investigator` |
| `var_selection_by_permute (ordinal)` | `var_selection_by_permute` | `var_selection_by_permute` | `var_selection_by_permute` | `Options::var_selection_by_permute_ordinal` | `var_selection_by_permute` |
| `var_selection_by_permute_cv (ordinal)` | `var_selection_by_permute_cv` | `var_selection_by_permute_cv` | `var_selection_by_permute_cv` | `Options::var_selection_by_permute_cv_ordinal` | `var_selection_by_permute_cv` |
| `bartMachine (quantile)` | `bart_machine`, `bart_machine_extended` | `bart_machine`, `bart_machine_extended` | `quantile` (option) | `quantile` (option) | `quantile` (option) |
| `k_fold_cv (quantile)` | `k_fold_cv` | `k_fold_cv` | `quantile` (option) | `quantile` (option) | `quantile` (option) |
| `bartMachine (response_transform)` | `bart_machine`, `bart_machine_extended` | `bart_machine`, `bart_machine_extended` | `response_transform` (option) | `response_transform` (option) | `response_transform` (option) |
| `bartMachineCV (response_transform)` | `bart_machine_cv` | `bart_machine_cv` | `response_transform` (option) | `Options::bart_machine_extended_cv` | `response_transform` (option) |
| `k_fold_cv (response_transform)` | `k_fold_cv` | `k_fold_cv` | `response_transform` (option) | `response_transform` (option) | `response_transform` (option) |
| `bartMachineCV (heteroskedastic)` | `bart_machine_cv` | `bart_machine_cv` | `bart_machine_cv` | `Options::bart_machine_regression_cv` | `bart_machine_cv` |
| `k_fold_cv (heteroskedastic)` | `k_fold_cv` | `k_fold_cv` | `k_fold_cv` | `Options::k_fold_cv_extended` | `k_fold_cv` |
| `bart_machine_progress (convergence)` | `BartMachineBuild.bart_machine_progress` | `BartMachineBuild#bart_machine_progress` | `bart_machine_progress` | `BartMachineBuild::bart_machine_progress`, `BartMachineBuild::bart_machine_progress_with` | `bart_machine_progress` |
| `bart_machine_progress (draws)` | `BartMachineBuild.bart_machine_watch` | `BartMachineBuild#bart_machine_watch` | `bart_machine_watch` | `BartMachineBuild::bart_machine_watch` | `bart_machine_watch` |
| `bartMachine (wait)` | `bart_machine`, `bart_machine_extended`, `bart_machine_ordinal` | `bart_machine`, `bart_machine_extended`, `bart_machine_ordinal` | `bart_machine`, `bart_machine_extended`, `bart_machine_ordinal` | `Options::bart_machine_no_wait`, `Options::bart_machine_extended_no_wait`, `Options::bart_machine_ordinal_no_wait` | `wait` (option) |
| `bartMachine (wait multiclass)` | `bart_machine_multiclass` | `bart_machine_multiclass` | `bart_machine_multiclass` | `Options::bart_machine_multiclass_no_wait`, `Options::bart_machine_classes_no_wait` | `bart_machine_multiclass` |
| `bartMachineCV (wait)` | `bart_machine_cv` | `bart_machine_cv` | `bart_machine_cv` | `Options::bart_machine_cv_no_wait`, `Options::bart_machine_regression_cv_no_wait`, `Options::bart_machine_extended_cv_no_wait`, `Options::bart_machine_ordinal_cv_no_wait`, `Options::bart_machine_multiclass_cv_no_wait`, `Options::bart_machine_classes_cv_no_wait` | `bart_machine_cv` |
| `bart_machine_causal (sparse_covariates_only)` | `sparse_covariates_only` (option) | `sparse_covariates_only` (option) | `sparse_covariates_only` (option) | `sparse_covariates_only` (option) | `sparse_covariates_only` (option) |
| `bart_machine_causal (wait)` | `bart_machine_causal` | `bart_machine_causal` | `bart_machine_causal` | `Options::bart_machine_causal_no_wait` | `bart_machine_causal` |
| `bart_machine_bcf (wait)` | `bart_machine_bcf` | `bart_machine_bcf` | `bart_machine_bcf` | `Options::bart_machine_bcf_no_wait` | `bart_machine_bcf` |
| `bart_machine_survival (wait)` | `bart_machine_survival` | `bart_machine_survival` | `bart_machine_survival` | `Options::bart_machine_survival_no_wait` | `bart_machine_survival` |
| `bart_machine_competing_risks (wait)` | `bart_machine_competing_risks` | `bart_machine_competing_risks` | `bart_machine_competing_risks` | `Options::bart_machine_competing_risks_no_wait` | `bart_machine_competing_risks` |
| `bart_machine_recurrent (wait)` | `bart_machine_recurrent` | `bart_machine_recurrent` | `bart_machine_recurrent` | `Options::bart_machine_recurrent_no_wait` | `bart_machine_recurrent` |
| `bart_machine_hurdle (wait)` | `bart_machine_hurdle` | `bart_machine_hurdle` | `bart_machine_hurdle` | `Options::bart_machine_hurdle_no_wait` | `bart_machine_hurdle` |
| `bart_machine_count (wait)` | `bart_machine_count` | `bart_machine_count` | `bart_machine_count` | `Options::bart_machine_count_no_wait` | `bart_machine_count` |
| `bartMachine (nonparametric_errors)` | `bart_machine`, `bart_machine_extended` | `bart_machine`, `bart_machine_extended` | `nonparametric_errors` (option) | `nonparametric_errors` (option) | `nonparametric_errors` (option) |
| `bartMachine (multiclass_method logit)` | `bart_machine_multiclass` | `bart_machine_multiclass` | `bart_machine_multiclass` | `Options::bart_machine_multiclass` | `bart_machine_multiclass` |

| R | JavaScript | MATLAB | Java | PHP | Swift |
|---|---|---|---|---|---|
| `bartMachine` | `bartMachine`, `bartMachineMulticlass`, `bartMachineExtended`, `bartMachineOrdinal` | `bartmachine.bartMachine`, `bartmachine.bartMachineMulticlass`, `bartmachine.bartMachineExtended`, `bartmachine.bartMachineOrdinal` | `Bart.bartMachine`, `Bart.bartMachineMulticlass`, `Bart.bartMachineExtended`, `Bart.bartMachineOrdinal` | `Bart::bartMachine`, `Bart::bartMachineMulticlass`, `Bart::bartMachineExtended`, `Bart::bartMachineOrdinal` | `Bart.bartMachine`, `Bart.bartMachineMulticlass`, `Bart.bartMachineExtended`, `Bart.bartMachineOrdinal` |
| `build_bart_machine` | `bartMachine`, `bartMachineMulticlass`, `bartMachineExtended`, `bartMachineOrdinal` | `bartmachine.bartMachine`, `bartmachine.bartMachineMulticlass`, `bartmachine.bartMachineExtended`, `bartmachine.bartMachineOrdinal` | `Bart.bartMachine`, `Bart.bartMachineMulticlass`, `Bart.bartMachineExtended`, `Bart.bartMachineOrdinal` | `Bart::bartMachine`, `Bart::bartMachineMulticlass`, `Bart::bartMachineExtended`, `Bart::bartMachineOrdinal` | `Bart.bartMachine`, `Bart.bartMachineMulticlass`, `Bart.bartMachineExtended`, `Bart.bartMachineOrdinal` |
| `bartMachineCV` | `bartMachineCV` | `bartmachine.bartMachineCV` | `Bart.bartMachineCV`, `Bart.bartMachineMulticlassCV` | `Bart::bartMachineCV`, `Bart::bartMachineMulticlassCV` | `Bart.bartMachineCV`, `Bart.bartMachineMulticlassCV` |
| `build_bart_machine_cv` | `bartMachineCV` | `bartmachine.bartMachineCV` | `Bart.bartMachineCV`, `Bart.bartMachineMulticlassCV` | `Bart::bartMachineCV`, `Bart::bartMachineMulticlassCV` | `Bart.bartMachineCV`, `Bart.bartMachineMulticlassCV` |
| `bartMachineArr` | `bartMachineArr` | `bartmachine.bartMachineArr` | `Bart.bartMachineArr` | `Bart::bartMachineArr` | `Bart.bartMachineArr` |
| `predict_bartMachineArr` | `predictBartMachineArr` | `bartmachine.predictBartMachineArr` | `Bart.predictBartMachineArr` | `Bart::predictBartMachineArr` | `Bart.predictBartMachineArr` |
| `k_fold_cv` | `kFoldCv` | `bartmachine.kFoldCv` | `Bart.kFoldCv` | `Bart::kFoldCv` | `Bart.kFoldCv` |
| `var_selection_by_permute` | `varSelectionByPermute` | `bartmachine.varSelectionByPermute` | `Bart.varSelectionByPermute` | `Bart::varSelectionByPermute` | `Bart.varSelectionByPermute` |
| `var_selection_by_permute_cv` | `varSelectionByPermuteCv` | `bartmachine.varSelectionByPermuteCv` | `Bart.varSelectionByPermuteCv` | `Bart::varSelectionByPermuteCv` | `Bart.varSelectionByPermuteCv` |
| `cov_importance_test` | `covImportanceTest` | `bartmachine.covImportanceTest` | `Bart.covImportanceTest` | `Bart::covImportanceTest` | `Bart.covImportanceTest` |
| `linearity_test` | `linearityTest` | `bartmachine.linearityTest` | `Bart.linearityTest` | `Bart::linearityTest` | `Bart.linearityTest` |
| `investigate_var_importance` | `investigateVarImportance` | `bartmachine.investigateVarImportance` | `Bart.investigateVarImportance` | `Bart::investigateVarImportance` | `Bart.investigateVarImportance` |
| `interaction_investigator` | `interactionInvestigator` | `bartmachine.interactionInvestigator` | `Bart.interactionInvestigator` | `Bart::interactionInvestigator` | `Bart.interactionInvestigator` |
| `rmse_by_num_trees` | `rmseByNumTrees` | `bartmachine.rmseByNumTrees` | `Bart.rmseByNumTrees` | `Bart::rmseByNumTrees` | `Bart.rmseByNumTrees` |
| `dummify_data` | `dummifyData` | `bartmachine.dummifyData` | `Bart.dummifyData` | `Bart::dummifyData` | `Bart.dummifyData` |
| `bart_predict_for_test_data` | `BartMachine.bartPredictForTestData` | `BartModel.bartPredictForTestData` | `BartModel.bartPredictForTestData` | `Model::bartPredictForTestData` | `BartModel.bartPredictForTestData` |
| `predict.bartMachine` | `BartMachine.predict`, `BartMachine.predictClass` | `BartModel.predict`, `BartModel.predictClass` | `BartModel.predict`, `BartModel.predictClass` | `Model::predict`, `Model::predictClass` | `BartModel.predict`, `BartModel.predictClass` |
| `bart_machine_get_posterior` | `BartMachine.bartMachineGetPosterior` | `BartModel.bartMachineGetPosterior` | `BartModel.bartMachineGetPosterior` | `Model::bartMachineGetPosterior` | `BartModel.bartMachineGetPosterior` |
| `bart_machine_get_sd_posterior` | `ExtendedModel.bartMachineGetSdPosterior` | `ExtendedModel.bartMachineGetSdPosterior` | `ExtendedModel.bartMachineGetSdPosterior` | `ExtendedModel::bartMachineGetSdPosterior` | `ExtendedModel.bartMachineGetSdPosterior` |
| `calc_credible_intervals` | `BartMachine.calcCredibleIntervals` | `BartModel.calcCredibleIntervals` | `BartModel.calcCredibleIntervals` | `Model::calcCredibleIntervals` | `BartModel.calcCredibleIntervals` |
| `calc_prediction_intervals` | `BartMachine.calcPredictionIntervals` | `BartModel.calcPredictionIntervals` | `BartModel.calcPredictionIntervals` | `Model::calcPredictionIntervals` | `BartModel.calcPredictionIntervals` |
| `pd_plot` | `BartMachine.pdPlot` | `BartModel.pdPlot` | `BartModel.pdPlot` | `Model::pdPlot` | `BartModel.pdPlot` |
| `get_sigsqs` | `BartMachine.getSigsqs` | `BartModel.getSigsqs` | `BartModel.getSigsqs` | `Model::getSigsqs` | `BartModel.getSigsqs` |
| `get_var_counts_over_chain` | `BartMachine.getVarCountsOverChain` | `BartModel.getVarCountsOverChain` | `BartModel.getVarCountsOverChain` | `Model::getVarCountsOverChain` | `BartModel.getVarCountsOverChain` |
| `get_var_props_over_chain` | `BartMachine.getVarPropsOverChain` | `BartModel.getVarPropsOverChain` | `BartModel.getVarPropsOverChain` | `Model::getVarPropsOverChain` | `BartModel.getVarPropsOverChain` |
| `get_linear_part` | `ExtendedModel.getLinearPart` | `ExtendedModel.getLinearPart` | `ExtendedModel.getLinearPart` | `ExtendedModel::getLinearPart` | `ExtendedModel.getLinearPart` |
| `get_cutpoints` | `ExtendedModel.getCutpoints` | `ExtendedModel.getCutpoints` | `ExtendedModel.getCutpoints` | `ExtendedModel::getCutpoints` | `ExtendedModel.getCutpoints` |
| `get_error_density` | `ExtendedModel.getErrorDensity` | `ExtendedModel.getErrorDensity` | `ExtendedModel.getErrorDensity` | `ExtendedModel::getErrorDensity` | `ExtendedModel.getErrorDensity` |
| `bart_machine_aft_survival` | `ExtendedModel.bartMachineAftSurvival` | `ExtendedModel.bartMachineAftSurvival` | `ExtendedModel.bartMachineAftSurvival` | `ExtendedModel::bartMachineAftSurvival` | `ExtendedModel.bartMachineAftSurvival` |
| `extract_raw_node_data` | `BartMachine.extractRawNodeData` | `BartModel.extractRawNodeData` | `BartModel.extractRawNodeData` | `Model::extractRawNodeData` | `BartModel.extractRawNodeData` |
| `node_prediction_training_data_indices` | `BartMachine.nodePredictionTrainingDataIndices` | `BartModel.nodePredictionTrainingDataIndices` | `BartModel.nodePredictionTrainingDataIndices` | `Model::nodePredictionTrainingDataIndices` | `BartModel.nodePredictionTrainingDataIndices` |
| `get_projection_weights` | `BartMachine.getProjectionWeights` | `BartModel.getProjectionWeights` | `BartModel.getProjectionWeights` | `Model::getProjectionWeights` | `BartModel.getProjectionWeights` |
| `bart_machine_convergence_diagnostics` | `BartMachine.bartMachineConvergenceDiagnostics` | `BartModel.bartMachineConvergenceDiagnostics` | `BartModel.bartMachineConvergenceDiagnostics` | `Model::bartMachineConvergenceDiagnostics` | `BartModel.bartMachineConvergenceDiagnostics` |
| `plot_convergence_diagnostics` | `plots.plotConvergenceDiagnostics` | `BartModel.plotConvergenceDiagnostics` | `Plots.plotConvergenceDiagnostics` | `Plots::plotConvergenceDiagnostics` | `Plots.plotConvergenceDiagnostics` |
| `plot_y_vs_yhat` | `plots.plotYVsYhat` | `BartModel.plotYVsYhat` | `Plots.plotYVsYhat` | `Plots::plotYVsYhat` | `Plots.plotYVsYhat` |
| `check_assumption_error_normality` | `BartMachine.checkAssumptionErrorNormality` | `BartModel.checkAssumptionErrorNormality` | `BartModel.checkAssumptionErrorNormality` | `Model::checkAssumptionErrorNormality` | `BartModel.checkAssumptionErrorNormality` |
| `check_assumption_homoskedasticity` | `BartMachine.checkAssumptionHomoskedasticity` | `BartModel.checkAssumptionHomoskedasticity` | `BartModel.checkAssumptionHomoskedasticity` | `Model::checkAssumptionHomoskedasticity` | `BartModel.checkAssumptionHomoskedasticity` |
| `check_assumption_independence` | `BartMachine.checkAssumptionIndependence` | `BartModel.checkAssumptionIndependence` | `BartModel.checkAssumptionIndependence` | `Model::checkAssumptionIndependence` | `BartModel.checkAssumptionIndependence` |
| `check_calibration` | `BartMachine.checkCalibration` | `BartModel.checkCalibration` | `SavedModel.checkCalibration` | `ModelChecks::checkCalibration` | `FittedModel.checkCalibration` |
| `check_posterior_predictive` | `BartMachine.checkPosteriorPredictive` | `BartModel.checkPosteriorPredictive` | `SavedModel.checkPosteriorPredictive` | `ModelChecks::checkPosteriorPredictive` | `FittedModel.checkPosteriorPredictive` |
| `check_survival_predictions` | `WrapperModel.checkSurvivalPredictions` | `WrapperModel.checkSurvivalPredictions` | `SavedModel.checkSurvivalPredictions` | `ModelChecks::checkSurvivalPredictions` | `FittedModel.checkSurvivalPredictions` |
| `check_causal_assumptions` | `WrapperModel.checkCausalAssumptions` | `WrapperModel.checkCausalAssumptions` | `SavedModel.checkCausalAssumptions` | `ModelChecks::checkCausalAssumptions` | `FittedModel.checkCausalAssumptions` |
| `check_systematic_error_regions` | `BartMachine.checkSystematicErrorRegions` | `BartModel.checkSystematicErrorRegions` | `SavedModel.checkSystematicErrorRegions` | `ModelChecks::checkSystematicErrorRegions` | `FittedModel.checkSystematicErrorRegions` |
| `check_extrapolation` | `BartMachine.checkExtrapolation` | `BartModel.checkExtrapolation` | `SavedModel.checkExtrapolation` | `ModelChecks::checkExtrapolation` | `FittedModel.checkExtrapolation` |
| `log_predictive_density` | `BartMachine.logPredictiveDensity` | `BartModel.logPredictiveDensity` | `SavedModel.logPredictiveDensity` | `ModelChecks::logPredictiveDensity` | `FittedModel.logPredictiveDensity` |
| `summary.bartMachine` | `BartMachine.summaryValues` | `BartModel.summaryValues` | `BartModel.summaryValues` | `Model::summaryValues` | `BartModel.summaryValues` |
| `tidy.bartMachine` | `BartMachine.tidy` | `BartModel.tidy` | `BartModel.tidy` | `Model::tidy` | `BartModel.tidy` |
| `glance.bartMachine` | `BartMachine.glance` | `BartModel.glance` | `BartModel.glance` | `Model::glance` | `BartModel.glance` |
| `tidy.bartMachineCausal` | `CausalModel.tidy` | `WrapperModel.tidy` | `WrapperModel.tidy` | `WrapperModel::tidy` | `WrapperModel.tidy` |
| `augment.bartMachineCausal` | `CausalModel.augment` | `WrapperModel.augment` | `WrapperModel.augment` | `WrapperModel::augment` | `WrapperModel.augment` |
| `bart_machine_build_info` | `bartMachineBuildInfo` | `bartmachine.bartMachineBuildInfo` | `Bart.bartMachineBuildInfo` | `Bart::bartMachineBuildInfo` | `Bart.bartMachineBuildInfo` |
| `bart_machine_causal` | `bartMachineCausal` | `bartmachine.bartMachineCausal` | `Bart.bartMachineCausal` | `Bart::bartMachineCausal` | `Bart.bartMachineCausal` |
| `bart_machine_survival` | `bartMachineSurvival` | `bartmachine.bartMachineSurvival` | `Bart.bartMachineSurvival` | `Bart::bartMachineSurvival` | `Bart.bartMachineSurvival` |
| `bart_machine_competing_risks` | `bartMachineCompetingRisks` | `bartmachine.bartMachineCompetingRisks` | `Bart.bartMachineCompetingRisks` | `Bart::bartMachineCompetingRisks` | `Bart.bartMachineCompetingRisks` |
| `bart_machine_recurrent` | `bartMachineRecurrent` | `bartmachine.bartMachineRecurrent` | `Bart.bartMachineRecurrent` | `Bart::bartMachineRecurrent` | `Bart.bartMachineRecurrent` |
| `bart_machine_hurdle` | `bartMachineHurdle` | `bartmachine.bartMachineHurdle` | `Bart.bartMachineHurdle` | `Bart::bartMachineHurdle` | `Bart.bartMachineHurdle` |
| `bart_machine_count` | `bartMachineCount` | `bartmachine.bartMachineCount` | `Bart.bartMachineCount` | `Bart::bartMachineCount` | `Bart.bartMachineCount` |
| `bart_machine_progress` | `BartMachineBuild.bartMachineProgress` | `BartMachineBuild.bartMachineProgress` | `BartMachineBuild.bartMachineProgress` | `BartMachineBuild::bartMachineProgress` | `BartMachineBuild.bartMachineProgress` |
| `bart_machine_stop` | `BartMachineBuild.bartMachineStop` | `BartMachineBuild.bartMachineStop` | `BartMachineBuild.bartMachineStop` | `BartMachineBuild::bartMachineStop` | `BartMachineBuild.bartMachineStop` |
| `bart_machine_wait` | `BartMachineBuild.bartMachineWait` | `BartMachineBuild.bartMachineWait` | `BartMachineBuild.bartMachineWait` | `BartMachineBuild::bartMachineWait` | `BartMachineBuild.bartMachineWait` |
| `bart_machine_watch` | `BartMachineBuild.bartMachineWatch` | `BartMachineBuild.bartMachineWatch` | `BartMachineBuild.bartMachineWatch` | `BartMachineBuild::bartMachineWatch` | `BartMachineBuild.bartMachineWatch` |
| `bart_machine_hazard_ratio` | `SurvivalModel.bartMachineHazardRatio` | `WrapperModel.bartMachineHazardRatio` | `WrapperModel.bartMachineHazardRatio` | `WrapperModel::bartMachineHazardRatio` | `WrapperModel.bartMachineHazardRatio` |
| `predict.bartMachineCausal` | `CausalModel.predict` | `WrapperModel.predict` | `WrapperModel.predictCausal` | `WrapperModel::predictCausal` | `WrapperModel.predictCausal` |
| `predict.bartMachineSurvival` | `SurvivalModel.predict` | `WrapperModel.predict` | `WrapperModel.predictSurvival` | `WrapperModel::predictSurvival` | `WrapperModel.predictSurvival` |
| `predict.bartMachineRecurrent` | `RecurrentModel.predict` | `WrapperModel.predict` | `WrapperModel.predictRecurrent` | `WrapperModel::predictRecurrent` | `WrapperModel.predictRecurrent` |
| `predict.bartMachineHurdle` | `HurdleModel.predict` | `WrapperModel.predict` | `WrapperModel.predictHurdle` | `WrapperModel::predictHurdle` | `WrapperModel.predictHurdle` |
| `predict.bartMachineCount` | `CountModel.predict` | `WrapperModel.predict` | `WrapperModel.predictCount` | `WrapperModel::predictCount` | `WrapperModel.predictCount` |
| `bart_machine_bcf` | `bartMachineBcf` | `bartmachine.bartMachineBcf` | `Bart.bartMachineBcf` | `Bart::bartMachineBcf` | `Bart.bartMachineBcf` |
| `bcf_effects` | `BcfModel.bcfEffects` | `BcfModel.bcfEffects` | `BcfModel.bcfEffects` | `BcfModel::bcfEffects` | `BcfModel.bcfEffects` |
| `bart_machine_save` | `BartMachine.bartMachineSave`, `BartMachine.toBytes` | `BartModel.bartMachineSave`, `BartModel.toBytes` | `BartModel.bartMachineSave`, `BartModel.toBytes` | `Model::bartMachineSave`, `Model::toBytes` | `BartModel.bartMachineSave`, `BartModel.serialized` |
| `bart_machine_load` | `bartMachineLoad`, `fromBytes` | `bartmachine.bartMachineLoad`, `bartmachine.fromBytes` | `Bart.bartMachineLoad`, `Bart.fromBytes` | `Bart::bartMachineLoad`, `Bart::fromBytes` | `Bart.bartMachineLoad` |
| `bart_machine_export` | `BartMachine.bartMachineSave`, `BartMachine.toBytes` | `BartModel.bartMachineSave`, `BartModel.toBytes` | `BartModel.bartMachineSave`, `BartModel.toBytes` | `Model::bartMachineSave`, `Model::toBytes` | `BartModel.bartMachineSave`, `BartModel.serialized` |
| `bart_machine_import` | `bartMachineLoad`, `fromBytes` | `bartmachine.bartMachineLoad`, `bartmachine.fromBytes` | `Bart.bartMachineLoad`, `Bart.fromBytes` | `Bart::bartMachineLoad`, `Bart::fromBytes` | `Bart.bartMachineLoad` |
| `print.bartMachine` | `BartMachine.summary` | `BartModel.summary` | `BartModel.summary` | `Model::summary` | `BartModel.summary` |
| `print.bartMachine_convergence` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics::text` | `ConvergenceDiagnostics.text` |
| `print.bartMachine_check` | `ModelCheck.text` | `ModelCheck.text` | `ModelCheck.text` | `ModelCheck::text` | `ModelCheck.text` |
| `print.bartMachineCausal` | `CausalModel.summary` | `WrapperModel.summary` | `WrapperModel.summary` | `WrapperModel::summary` | `WrapperModel.summary` |
| `summary.bartMachineCausal` | `CausalModel.summaryValues` | `WrapperModel.summaryValues` | `WrapperModel.summaryValues` | `WrapperModel::summaryValues` | `WrapperModel.summaryValues` |
| `print.bartMachineSurvival` | `SurvivalModel.summary` | `WrapperModel.summary` | `WrapperModel.summary` | `WrapperModel::summary` | `WrapperModel.summary` |
| `print.bartMachineHurdle` | `HurdleModel.summary` | `WrapperModel.summary` | `WrapperModel.summary` | `WrapperModel::summary` | `WrapperModel.summary` |
| `print.bartMachineCount` | `CountModel.summary` | `WrapperModel.summary` | `WrapperModel.summary` | `WrapperModel::summary` | `WrapperModel.summary` |
| `print.bartMachineBuild` | `BartMachineBuild.toString` | `BartMachineBuild.disp` | `BartMachineBuild.toString` | `BartMachineBuild::__toString` | `BartMachineBuild` |
| `summary.bartMachineCount` | `CountModel.summary` | `WrapperModel.summary` | `WrapperModel.summary` | `WrapperModel::summary` | `WrapperModel.summary` |
| `print.bartMachineBCF` | `BcfModel.summary` | `BcfModel.summary` | `BcfModel.summary` | `BcfModel::summary` | `BcfModel.summary` |
| `options(bartMachine.verbose)` | `verbose` (option) | `Verbose` (option) | `verbose` (option) | `verbose` (option) | `verbose` (option) |
| `set_bart_machine_num_cores` | `numThreads` (option) | `NumThreads` (option) | `RunOptions.threads` | `numThreads` (option) | `threads` (option) |
| `set_bart_machine_gpu` | `setBartMachineGpu` | `bartmachine.setBartMachineGpu` | `Bart.setBartMachineGpu` | `Bart::setBartMachineGpu` | `Bart.setBartMachineGpu` |
| `bart_machine_gpu_status` | `bartMachineGpuStatus` | `bartmachine.bartMachineGpuStatus` | `Bart.bartMachineGpuStatus` | `Bart::bartMachineGpuStatus` | `Bart.bartMachineGpuStatus` |
| `bart_machine_gpu_devices` | `bartMachineGpuDevices` | `bartmachine.bartMachineGpuDevices` | `Bart.bartMachineGpuDevices` | `Bart::bartMachineGpuDevices` | `Bart.bartMachineGpuDevices` |
| `mcp_serve` | `bartmachine-mcp (mcp/javascript)` | – | – | – | – |
| `pd_plot (multiclass)` | `MulticlassModel.pdPlot` | `MulticlassModel.pdPlot` | `MulticlassModel.pdPlot` | `MulticlassModel::pdPlot` | `MulticlassModel.pdPlot` |
| `investigate_var_importance (multiclass)` | `MulticlassModel.investigateVarImportance` | `MulticlassModel.investigateVarImportance` | `MulticlassModel.investigateVarImportance` | `MulticlassModel::investigateVarImportance` | `MulticlassModel.investigateVarImportance` |
| `cov_importance_test (multiclass)` | `covImportanceTest` | `bartmachine.covImportanceTest` | `MulticlassModel.covImportanceTest` | `MulticlassModel::covImportanceTest` | `MulticlassModel.covImportanceTest` |
| `calc_credible_intervals (multiclass)` | `MulticlassModel.calcCredibleIntervals` | `MulticlassModel.calcCredibleIntervals` | `MulticlassModel.calcCredibleIntervals` | `MulticlassModel::calcCredibleIntervals` | `MulticlassModel.calcCredibleIntervals` |
| `bart_machine_get_posterior (multiclass)` | `MulticlassModel.bartMachineGetPosterior` | `MulticlassModel.bartMachineGetPosterior` | `MulticlassModel.bartMachineGetPosterior` | `MulticlassModel::bartMachineGetPosterior` | `MulticlassModel.bartMachineGetPosterior` |
| `bart_predict_for_test_data (multiclass)` | `MulticlassModel.bartPredictForTestData` | `MulticlassModel.bartPredictForTestData` | `MulticlassModel.bartPredictForTestData` | `MulticlassModel::bartPredictForTestData` | `MulticlassModel.bartPredictForTestData` |
| `summary.bartMachine (new_data)` | `newData` (option) | `NewData` (option) | `HeldOutData` | `newData` (option) | `HeldOutData` |
| `summary.bartMachine (sampling_error)` | `BartMachine.summaryValues` | `BartModel.summaryValues` | `BartModel.summaryValues` | `Model::summaryValues` | `BartModel.summaryValues` |
| `predict.bartMachine (summarize_posterior_via)` | `summarizePosteriorVia` (option) | `SummarizePosteriorVia` (option) | `summarizePosteriorVia` (option) | `summarizePosteriorVia` (option) | `summarizePosteriorVia` (option) |
| `bart_predict_for_test_data (summarize_posterior_via)` | `summarizePosteriorVia` (option) | `SummarizePosteriorVia` (option) | `summarizePosteriorVia` (option) | `summarizePosteriorVia` (option) | `summarizePosteriorVia` (option) |
| `k_fold_cv (summarize_posterior_via)` | `summarizePosteriorVia` (option) | `SummarizePosteriorVia` (option) | `summarizePosteriorVia` (option) | `summarizePosteriorVia` (option) | `summarizePosteriorVia` (option) |
| `predict.bartMachineCausal (draws)` | `CausalModel.predict` | `WrapperModel.predict` | `WrapperModel.predictCausal` | `WrapperModel::predictCausal` | `WrapperModel.predictCausal` |
| `predict.bartMachineHurdle (draws)` | `HurdleModel.predict` | `WrapperModel.predict` | `WrapperModel.predictHurdle` | `WrapperModel::predictHurdle` | `WrapperModel.predictHurdle` |
| `bcf_effects (draws of a bcf)` | `BcfModel.bcfEffects` | `BcfModel.bcfEffects` | `BcfModel.bcfEffects` | `BcfModel::bcfEffects` | `BcfModel.bcfEffects` |
| `tidy.bartMachineCausal (bcf)` | `BcfModel.tidy` | `BcfModel.tidy` | `BcfModel.tidy` | `BcfModel::tidy` | `BcfModel.tidy` |
| `augment.bartMachineCausal (bcf)` | `BcfModel.augment` | `BcfModel.augment` | `BcfModel.augment` | `BcfModel::augment` | `BcfModel.augment` |
| `plot_y_vs_yhat (additions to the sampler)` | `plots.plotYVsYhat` | `ExtendedModel.plotYVsYhat` | `Plots.plotYVsYhat` | `Plots::plotYVsYhat` | `Plots.plotYVsYhat` |
| `check_assumption_error_normality (additions to the sampler)` | `ExtendedModel.checkAssumptionErrorNormality` | `ExtendedModel.checkAssumptionErrorNormality` | `ExtendedModel.checkAssumptionErrorNormality` | `ExtendedModel::checkAssumptionErrorNormality` | `ExtendedModel.checkAssumptionErrorNormality` |
| `bart_machine_convergence_diagnostics (additions to the sampler)` | `ExtendedModel.bartMachineConvergenceDiagnostics` | `ExtendedModel.bartMachineConvergenceDiagnostics` | `ExtendedModel.bartMachineConvergenceDiagnostics` | `ExtendedModel::bartMachineConvergenceDiagnostics` | `ExtendedModel.bartMachineConvergenceDiagnostics` |
| `get_projection_weights (more than 800 rows)` | `BartMachine.getProjectionWeights` | `BartModel.getProjectionWeights` | `BartModel.getProjectionWeights` | `Model::getProjectionWeights` | `BartModel.getProjectionWeights` |
| `extract_raw_node_data (more than 800 nodes)` | `BartMachine.extractRawNodeData` | `BartModel.extractRawNodeData` | `BartModel.extractRawNodeData` | `Model::extractRawNodeData` | `BartModel.extractRawNodeData` |
| `calc_prediction_intervals (num_draws_per_row)` | `numDrawsPerRow` (option) | `NumDrawsPerRow` (option) | `numDrawsPerRow` (option) | `numDrawsPerRow` (option) | `numDrawsPerRow` (option) |
| `bartMachine (print_tree_illustrations)` | `printTreeIllustrations` (option) | `PrintTreeIllustrations` (option) | `RunOptions::withPrintTreeIllustrations` | `printTreeIllustrations` (option) | `printTreeIllustrations` (option) |
| `k_fold_cv (ordinal)` | `kFoldCv` | `bartmachine.kFoldCv` | `Bart.kFoldCv` | `Bart::kFoldCv` | `Bart.kFoldCv` |
| `bartMachineCV (ordinal)` | `bartMachineCV` | `bartmachine.bartMachineCV` | `Bart.bartMachineCV` | `Bart::bartMachineCV` | `Bart.bartMachineCV` |
| `cov_importance_test (ordinal)` | `covImportanceTest` | `bartmachine.covImportanceTest` | `Bart.covImportanceTest` | `Bart::covImportanceTest` | `Bart.covImportanceTest` |
| `pd_plot (ordinal)` | `ExtendedModel.pdPlot` | `ExtendedModel.pdPlot` | `ExtendedModel.pdPlot` | `ExtendedModel::pdPlot` | `ExtendedModel.pdPlot` |
| `investigate_var_importance (ordinal)` | `investigateVarImportance` | `bartmachine.investigateVarImportance` | `Bart.investigateVarImportance` | `Bart::investigateVarImportance` | `Bart.investigateVarImportance` |
| `interaction_investigator (ordinal)` | `interactionInvestigator` | `bartmachine.interactionInvestigator` | `Bart.interactionInvestigator` | `Bart::interactionInvestigator` | `Bart.interactionInvestigator` |
| `var_selection_by_permute (ordinal)` | `varSelectionByPermute` | `bartmachine.varSelectionByPermute` | `Bart.varSelectionByPermute` | `Bart::varSelectionByPermute` | `Bart.varSelectionByPermute` |
| `var_selection_by_permute_cv (ordinal)` | `varSelectionByPermuteCv` | `bartmachine.varSelectionByPermuteCv` | `Bart.varSelectionByPermuteCv` | `Bart::varSelectionByPermuteCv` | `Bart.varSelectionByPermuteCv` |
| `bartMachine (quantile)` | `quantile` (option) | `bartmachine.bartMachine`, `bartmachine.bartMachineExtended` | `quantile` (option) | `quantile` (option) | `quantile` (option) |
| `k_fold_cv (quantile)` | `quantile` (option) | `bartmachine.kFoldCv` | `quantile` (option) | `quantile` (option) | `quantile` (option) |
| `bartMachine (response_transform)` | `responseTransform` (option) | `bartmachine.bartMachine`, `bartmachine.bartMachineExtended` | `responseTransform` (option) | `responseTransform` (option) | `responseTransform` (option) |
| `bartMachineCV (response_transform)` | `responseTransform` (option) | `bartmachine.bartMachineCV` | `Bart.bartMachineExtendedCV` | `Bart::bartMachineExtendedCV` | `Bart.bartMachineExtendedCV` |
| `k_fold_cv (response_transform)` | `responseTransform` (option) | `bartmachine.kFoldCv` | `responseTransform` (option) | `responseTransform` (option) | `responseTransform` (option) |
| `bartMachineCV (heteroskedastic)` | `bartMachineCV` | `bartmachine.bartMachineCV` | `Bart.bartMachineCV` | `Bart::bartMachineCV` | `Bart.bartMachineClassesCV` |
| `k_fold_cv (heteroskedastic)` | `kFoldCv` | `bartmachine.kFoldCv` | `Bart.kFoldCv` | `Bart::kFoldCv` | `Bart.kFoldCv` |
| `bart_machine_progress (convergence)` | `BartMachineBuild.bartMachineProgress` | `BartMachineBuild.bartMachineProgress` | `BartMachineBuild.bartMachineProgress` | `BartMachineBuild::bartMachineProgress` | `BartMachineBuild.bartMachineProgress` |
| `bart_machine_progress (draws)` | `BartMachineBuild.bartMachineWatch` | `BartMachineBuild.bartMachineWatch` | `BartMachineBuild.bartMachineWatch` | `BartMachineBuild::bartMachineWatch` | `BartMachineBuild.bartMachineWatch` |
| `bartMachine (wait)` | `bartMachine`, `bartMachineExtended`, `bartMachineOrdinal` | `bartmachine.bartMachine`, `bartmachine.bartMachineExtended`, `bartmachine.bartMachineOrdinal` | `Bart.bartMachineNoWait`, `Bart.bartMachineExtendedNoWait`, `Bart.bartMachineOrdinalNoWait` | `wait` (option) | `Bart.bartMachineNoWait`, `Bart.bartMachineExtendedNoWait`, `Bart.bartMachineOrdinalNoWait` |
| `bartMachine (wait multiclass)` | `bartMachineMulticlass` | `bartmachine.bartMachineMulticlass` | `Bart.bartMachineMulticlassNoWait` | `wait` (option) | `Bart.bartMachineMulticlassNoWait`, `Bart.bartMachineClassesNoWait` |
| `bartMachineCV (wait)` | `bartMachineCV` | `bartmachine.bartMachineCV` | `Bart.bartMachineCVNoWait`, `Bart.bartMachineMulticlassCVNoWait`, `Bart.bartMachineExtendedCVNoWait` | `wait` (option) | `Bart.bartMachineCVNoWait`, `Bart.bartMachineMulticlassCVNoWait`, `Bart.bartMachineExtendedCVNoWait`, `Bart.bartMachineClassesCVNoWait` |
| `bart_machine_causal (sparse_covariates_only)` | `sparseCovariatesOnly` (option) | `SparseCovariatesOnly` (option) | `sparseCovariatesOnly` (option) | `sparseCovariatesOnly` (option) | `sparseCovariatesOnly` (option) |
| `bart_machine_causal (wait)` | `bartMachineCausal` | `bartmachine.bartMachineCausal` | `Bart.bartMachineCausalNoWait` | `wait` (option) | `Bart.bartMachineCausalNoWait` |
| `bart_machine_bcf (wait)` | `bartMachineBcf` | `bartmachine.bartMachineBcf` | `Bart.bartMachineBcfNoWait` | `wait` (option) | `Bart.bartMachineBcfNoWait` |
| `bart_machine_survival (wait)` | `bartMachineSurvival` | `bartmachine.bartMachineSurvival` | `Bart.bartMachineSurvivalNoWait` | `wait` (option) | `Bart.bartMachineSurvivalNoWait` |
| `bart_machine_competing_risks (wait)` | `bartMachineCompetingRisks` | `bartmachine.bartMachineCompetingRisks` | `Bart.bartMachineCompetingRisksNoWait` | `wait` (option) | `Bart.bartMachineCompetingRisksNoWait` |
| `bart_machine_recurrent (wait)` | `bartMachineRecurrent` | `bartmachine.bartMachineRecurrent` | `Bart.bartMachineRecurrentNoWait` | `wait` (option) | `Bart.bartMachineRecurrentNoWait` |
| `bart_machine_hurdle (wait)` | `bartMachineHurdle` | `bartmachine.bartMachineHurdle` | `Bart.bartMachineHurdleNoWait` | `wait` (option) | `Bart.bartMachineHurdleNoWait` |
| `bart_machine_count (wait)` | `bartMachineCount` | `bartmachine.bartMachineCount` | `Bart.bartMachineCountNoWait` | `wait` (option) | `Bart.bartMachineCountNoWait` |
| `bartMachine (nonparametric_errors)` | `nonparametricErrors` (option) | `bartmachine.bartMachine`, `bartmachine.bartMachineExtended` | `nonparametricErrors` (option) | `nonparametricErrors` (option) | `nonparametricErrors` (option) |
| `bartMachine (multiclass_method logit)` | `bartMachineMulticlass` | `bartmachine.bartMachineMulticlass` | `Bart.bartMachineMulticlass` | `Bart::bartMachineMulticlass` | `Bart.bartMachineMulticlass` |

| R | C# | Go | Stata |
|---|---|---|---|
| `bartMachine` | `Bart.BartMachine`, `Bart.BartMachineMulticlass`, `Bart.BartMachineExtended`, `Bart.BartMachineOrdinal` | `BartMachine`, `BartMachineMulticlass`, `BartMachineExtended`, `BartMachineOrdinal` | `bart_machine` |
| `build_bart_machine` | `Bart.BartMachine`, `Bart.BartMachineMulticlass`, `Bart.BartMachineExtended`, `Bart.BartMachineOrdinal` | `BartMachine`, `BartMachineMulticlass`, `BartMachineExtended`, `BartMachineOrdinal` | `bart_machine` |
| `bartMachineCV` | `Bart.BartMachineCV`, `Bart.BartMachineMulticlassCV` | `BartMachineCV`, `BartMachineMulticlassCV` | `bart_machine_cv` |
| `build_bart_machine_cv` | `Bart.BartMachineCV`, `Bart.BartMachineMulticlassCV` | `BartMachineCV`, `BartMachineMulticlassCV` | `bart_machine_cv` |
| `bartMachineArr` | `Bart.BartMachineArr` | `BartMachineArr` | `bart_machine_arr` |
| `predict_bartMachineArr` | `Bart.PredictBartMachineArr` | `PredictBartMachineArr` | `predict, average` |
| `k_fold_cv` | `Bart.KFoldCv` | `KFoldCv` | `k_fold_cv` |
| `var_selection_by_permute` | `Bart.VarSelectionByPermute` | `VarSelectionByPermute` | `var_selection_by_permute` |
| `var_selection_by_permute_cv` | `Bart.VarSelectionByPermuteCv` | `VarSelectionByPermuteCv` | `var_selection_by_permute_cv` |
| `cov_importance_test` | `Bart.CovImportanceTest` | `CovImportanceTest` | `cov_importance_test` |
| `linearity_test` | `Bart.LinearityTest` | `LinearityTest` | `linearity_test` |
| `investigate_var_importance` | `Bart.InvestigateVarImportance` | `InvestigateVarImportance` | `investigate_var_importance` |
| `interaction_investigator` | `Bart.InteractionInvestigator` | `InteractionInvestigator` | `interaction_investigator` |
| `rmse_by_num_trees` | `Bart.RmseByNumTrees` | `RmseByNumTrees` | `rmse_by_num_trees` |
| `dummify_data` | `Bart.DummifyData` | `DummifyData` | `dummify_data` |
| `bart_predict_for_test_data` | `BartModel.BartPredictForTestData` | `Model.BartPredictForTestData` | `bart_predict_for_test_data` |
| `predict.bartMachine` | `BartModel.Predict`, `BartModel.PredictClass` | `Model.Predict`, `Model.PredictClass` | `predict` |
| `bart_machine_get_posterior` | `BartModel.BartMachineGetPosterior` | `Model.BartMachineGetPosterior` | `predict, draws` |
| `bart_machine_get_sd_posterior` | `ExtendedModel.BartMachineGetSdPosterior` | `ExtendedModel.BartMachineGetSdPosterior` | `predict, sd` |
| `calc_credible_intervals` | `BartModel.CalcCredibleIntervals` | `Model.CalcCredibleIntervals` | `predict, credible` |
| `calc_prediction_intervals` | `BartModel.CalcPredictionIntervals` | `Model.CalcPredictionIntervals` | `predict, prediction` |
| `pd_plot` | `BartModel.PdPlot` | `Model.PdPlot` | `pd_plot` |
| `get_sigsqs` | `BartModel.GetSigsqs` | `Model.GetSigsqs` | `get_sigsqs` |
| `get_var_counts_over_chain` | `BartModel.GetVarCountsOverChain` | `Model.GetVarCountsOverChain` | `get_var_counts_over_chain` |
| `get_var_props_over_chain` | `BartModel.GetVarPropsOverChain` | `Model.GetVarPropsOverChain` | `get_var_props_over_chain` |
| `get_linear_part` | `ExtendedModel.GetLinearPart` | `ExtendedModel.GetLinearPart` | `get_linear_part` |
| `get_cutpoints` | `ExtendedModel.GetCutpoints` | `ExtendedModel.GetCutpoints` | `get_cutpoints` |
| `get_error_density` | `ExtendedModel.GetErrorDensity` | `ExtendedModel.GetErrorDensity` | `get_error_density` |
| `bart_machine_aft_survival` | `ExtendedModel.BartMachineAftSurvival` | `ExtendedModel.BartMachineAftSurvival` | `bart_machine_aft_survival` |
| `extract_raw_node_data` | `BartModel.ExtractRawNodeData` | `Model.ExtractRawNodeData` | `extract_raw_node_data` |
| `node_prediction_training_data_indices` | `BartModel.NodePredictionTrainingDataIndices` | `Model.NodePredictionTrainingDataIndices` | `node_prediction_training_data` |
| `get_projection_weights` | `BartModel.GetProjectionWeights` | `Model.GetProjectionWeights` | `get_projection_weights` |
| `bart_machine_convergence_diagnostics` | `BartModel.BartMachineConvergenceDiagnostics` | `Model.BartMachineConvergenceDiagnostics` | `bart_machine_convergence` |
| `plot_convergence_diagnostics` | `Plots.PlotConvergenceDiagnostics` | `Model.PlotConvergenceDiagnostics` | `plot_convergence_diagnostics` |
| `plot_y_vs_yhat` | `Plots.PlotYVsYhat` | `PlotYVsYhat` | `plot_y_vs_yhat` |
| `check_assumption_error_normality` | `BartModel.CheckAssumptionErrorNormality` | `Model.CheckAssumptionErrorNormality` | `check_assumption error_normality` |
| `check_assumption_homoskedasticity` | `BartModel.CheckAssumptionHomoskedasticity` | `Model.CheckAssumptionHomoskedasticity` | `check_assumption homoskedasticity` |
| `check_assumption_independence` | `BartModel.CheckAssumptionIndependence` | `Model.CheckAssumptionIndependence` | `check_assumption independence` |
| `check_calibration` | `ModelChecks.CheckCalibration` | `Model.CheckCalibration` | `check_calibration` |
| `check_posterior_predictive` | `ModelChecks.CheckPosteriorPredictive` | `Model.CheckPosteriorPredictive` | `check_posterior_predictive` |
| `check_survival_predictions` | `ModelChecks.CheckSurvivalPredictions` | `WrapperModel.CheckSurvivalPredictions` | `check_survival_predictions` |
| `check_causal_assumptions` | `ModelChecks.CheckCausalAssumptions` | `WrapperModel.CheckCausalAssumptions` | `check_causal_assumptions` |
| `check_systematic_error_regions` | `ModelChecks.CheckSystematicErrorRegions` | `Model.CheckSystematicErrorRegions` | `check_systematic_error_regions` |
| `check_extrapolation` | `ModelChecks.CheckExtrapolation` | `Model.CheckExtrapolation` | `check_extrapolation` |
| `log_predictive_density` | `ModelChecks.LogPredictiveDensity` | `Model.LogPredictiveDensity` | `log_predictive_density` |
| `summary.bartMachine` | `BartModel.SummaryValues` | `Model.SummaryValues` | `bartmachine_summary` |
| `tidy.bartMachine` | `BartModel.Tidy` | `Model.Tidy` | `bartmachine_summary` |
| `glance.bartMachine` | `BartModel.Glance` | `Model.Glance` | `bartmachine_summary` |
| `tidy.bartMachineCausal` | `WrapperModel.Tidy` | `WrapperModel.Tidy` | `bartmachine_summary` |
| `augment.bartMachineCausal` | `WrapperModel.Augment` | `WrapperModel.Augment` | `bart_machine_causal, generate` |
| `bart_machine_build_info` | `Bart.BartMachineBuildInfo` | `BartMachineBuildInfo` | `bart_machine_build_info` |
| `bart_machine_causal` | `Bart.BartMachineCausal` | `BartMachineCausal` | `bart_machine_causal` |
| `bart_machine_survival` | `Bart.BartMachineSurvival` | `BartMachineSurvival` | `bart_machine_survival` |
| `bart_machine_competing_risks` | `Bart.BartMachineCompetingRisks` | `BartMachineCompetingRisks` | `bart_machine_competing_risks` |
| `bart_machine_recurrent` | `Bart.BartMachineRecurrent` | `BartMachineRecurrent` | `bart_machine_recurrent` |
| `bart_machine_hurdle` | `Bart.BartMachineHurdle` | `BartMachineHurdle` | `bart_machine_hurdle` |
| `bart_machine_count` | `Bart.BartMachineCount` | `BartMachineCount` | `bart_machine_count` |
| `bart_machine_progress` | `BartMachineBuild.BartMachineProgress` | `BartMachineBuild.BartMachineProgress` | `bart_machine_progress` |
| `bart_machine_stop` | `BartMachineBuild.BartMachineStop` | `BartMachineBuild.BartMachineStop` | `bart_machine_stop` |
| `bart_machine_wait` | `BartMachineBuild.BartMachineWait` | `BartMachineBuild.BartMachineWait` | `bart_machine_wait` |
| `bart_machine_watch` | `BartMachineBuild.BartMachineWatch` | `BartMachineBuild.BartMachineWatch` | `bart_machine_watch` |
| `bart_machine_hazard_ratio` | `WrapperModel.BartMachineHazardRatio` | `WrapperModel.BartMachineHazardRatio` | `bart_machine_hazard_ratio` |
| `predict.bartMachineCausal` | `WrapperModel.PredictCausal` | `WrapperModel.PredictCausal` | `predict, cate` |
| `predict.bartMachineSurvival` | `WrapperModel.PredictSurvival` | `WrapperModel.PredictSurvival` | `bartmachine_curves` |
| `predict.bartMachineRecurrent` | `WrapperModel.PredictRecurrent` | `WrapperModel.PredictRecurrent` | `predict`, `bartmachine_records` |
| `predict.bartMachineHurdle` | `WrapperModel.PredictHurdle` | `WrapperModel.PredictHurdle` | `predict` |
| `predict.bartMachineCount` | `WrapperModel.PredictCount` | `WrapperModel.PredictCount` | `predict` |
| `bart_machine_bcf` | `Bart.BartMachineBcf` | `BartMachineBcf` | `bart_machine_bcf` |
| `bcf_effects` | `BcfModel.BcfEffects` | `BCFModel.BcfEffects` | `predict, cate` |
| `bart_machine_save` | `BartModel.BartMachineSave`, `BartModel.ToBytes` | `Model.BartMachineSave`, `Model.MarshalBinary` | `bart_machine_save` |
| `bart_machine_load` | `Bart.BartMachineLoad`, `Bart.FromBytes` | `BartMachineLoad`, `UnmarshalAny` | `bart_machine_load` |
| `bart_machine_export` | `BartModel.BartMachineSave`, `BartModel.ToBytes` | `Model.BartMachineSave`, `Model.MarshalBinary` | `bart_machine_save` |
| `bart_machine_import` | `Bart.BartMachineLoad`, `Bart.FromBytes` | `BartMachineLoad`, `UnmarshalAny` | `bart_machine_load` |
| `print.bartMachine` | `BartModel.Summary` | `Model.Summary` | `bart_machine` |
| `print.bartMachine_convergence` | `ConvergenceDiagnostics.Text` | `ConvergenceDiagnostics.Text` | `bart_machine_convergence` |
| `print.bartMachine_check` | `ModelCheck.Text` | `CalibrationCheck.Text` | `check_calibration` |
| `print.bartMachineCausal` | `WrapperModel.Summary` | `WrapperModel.Summary` | `bart_machine_causal` |
| `summary.bartMachineCausal` | `WrapperModel.SummaryValues` | `WrapperModel.SummaryValues` | `bart_machine_causal` |
| `print.bartMachineSurvival` | `WrapperModel.Summary` | `WrapperModel.Summary` | `bart_machine_survival` |
| `print.bartMachineHurdle` | `WrapperModel.Summary` | `WrapperModel.Summary` | `bart_machine_hurdle` |
| `print.bartMachineCount` | `WrapperModel.Summary` | `WrapperModel.Summary` | `bart_machine_count` |
| `print.bartMachineBuild` | `BartMachineBuild.ToString` | `BartMachineBuild.String` | `bart_machine_progress` |
| `summary.bartMachineCount` | `WrapperModel.Summary` | `WrapperModel.Summary` | `bart_machine_count` |
| `print.bartMachineBCF` | `BcfModel.Summary` | `BCFModel.Summary` | `bart_machine_bcf` |
| `options(bartMachine.verbose)` | `verbose` (option) | `Verbose` (option) | `bart_machine, verbose` |
| `set_bart_machine_num_cores` | `numThreads` (option) | `NumThreads` (option) | `bart_machine, threads` |
| `set_bart_machine_gpu` | `Bart.SetBartMachineGpu` | `SetBartMachineGpu` | `set_bart_machine_gpu` |
| `bart_machine_gpu_status` | `Bart.BartMachineGpuStatus` | `BartMachineGpuStatus` | `bart_machine_gpu_status` |
| `bart_machine_gpu_devices` | `Bart.BartMachineGpuDevices` | `BartMachineGpuDevices` | `bart_machine_gpu_devices` |
| `mcp_serve` | – | – | – |
| `pd_plot (multiclass)` | `MulticlassModel.PdPlot` | `MulticlassModel.PdPlot` | `pd_plot (multiclass)` |
| `investigate_var_importance (multiclass)` | `MulticlassModel.InvestigateVarImportance` | `MulticlassModel.InvestigateVarImportance` | `investigate_var_importance (multiclass)` |
| `cov_importance_test (multiclass)` | `MulticlassModel.CovImportanceTest` | `CovImportanceTestMulticlass` | `cov_importance_test (multiclass)` |
| `calc_credible_intervals (multiclass)` | `MulticlassModel.CalcCredibleIntervals` | `MulticlassModel.CalcCredibleIntervals` | `predict, credible (multiclass)` |
| `bart_machine_get_posterior (multiclass)` | `MulticlassModel.BartMachineGetPosterior` | `MulticlassModel.BartMachineGetPosterior` | `predict, draws (multiclass)` |
| `bart_predict_for_test_data (multiclass)` | `MulticlassModel.BartPredictForTestData` | `MulticlassModel.BartPredictForTestData` | `bart_predict_for_test_data (multiclass)` |
| `summary.bartMachine (new_data)` | `HeldOutData` | `HeldOutData` | `bartmachine_summary` |
| `summary.bartMachine (sampling_error)` | `BartModel.SummaryValues` | `Model.SummaryValues` | `bartmachine_summary` |
| `predict.bartMachine (summarize_posterior_via)` | `summarizePosteriorVia` (option) | `Model.PredictVia`, `ExtendedModel.PredictVia` | `predict, summarize_posterior_via` |
| `bart_predict_for_test_data (summarize_posterior_via)` | `summarizePosteriorVia` (option) | `Model.BartPredictForTestDataVia`, `ExtendedModel.BartPredictForTestDataVia` | `bart_predict_for_test_data, summarize_posterior_via` |
| `k_fold_cv (summarize_posterior_via)` | `summarizePosteriorVia` (option) | `KFoldCvVia` | `k_fold_cv, summarize_posterior_via` |
| `predict.bartMachineCausal (draws)` | `WrapperModel.PredictCausal` | `WrapperModel.PredictCausal` | `predict, draws` |
| `predict.bartMachineHurdle (draws)` | `WrapperModel.PredictHurdle` | `WrapperModel.PredictHurdle` | `predict, draws` |
| `bcf_effects (draws of a bcf)` | `BcfModel.BcfEffects` | `BCFModel.BcfEffects` | `predict, draws` |
| `tidy.bartMachineCausal (bcf)` | `BcfModel.Tidy` | `BCFModel.Tidy` | `bartmachine_summary (bcf)` |
| `augment.bartMachineCausal (bcf)` | `BcfModel.Augment` | `BCFModel.Augment` | `bart_machine_bcf, generate` |
| `plot_y_vs_yhat (additions to the sampler)` | `Plots.PlotYVsYhat` | `PlotYVsYhat` | `plot_y_vs_yhat (extended)` |
| `check_assumption_error_normality (additions to the sampler)` | `ExtendedModel.CheckAssumptionErrorNormality` | `ExtendedModel.CheckAssumptionErrorNormality` | `check_assumption error_normality (extended)` |
| `bart_machine_convergence_diagnostics (additions to the sampler)` | `ExtendedModel.BartMachineConvergenceDiagnostics` | `ExtendedModel.BartMachineConvergenceDiagnostics` | `bart_machine_convergence (extended)` |
| `get_projection_weights (more than 800 rows)` | `BartModel.GetProjectionWeights` | `Model.GetProjectionWeights` | `get_projection_weights using` |
| `extract_raw_node_data (more than 800 nodes)` | `BartModel.ExtractRawNodeData` | `Model.ExtractRawNodeData` | `extract_raw_node_data using` |
| `calc_prediction_intervals (num_draws_per_row)` | `numDrawsPerRow` (option) | `Model.CalcPredictionIntervals` | `predict, num_draws_per_row` |
| `bartMachine (print_tree_illustrations)` | `printTreeIllustrations` (option) | `Options.PrintTreeIllustrations` | `bart_machine, print_tree_illustrations` |
| `k_fold_cv (ordinal)` | `Bart.KFoldCv` | `KFoldCvOrdinal` | `k_fold_cv (ordinal)` |
| `bartMachineCV (ordinal)` | `Bart.BartMachineCV` | `BartMachineOrdinalCV` | `bart_machine_cv (ordinal)` |
| `cov_importance_test (ordinal)` | `Bart.CovImportanceTest` | `CovImportanceTestOrdinal` | `cov_importance_test (ordinal)` |
| `pd_plot (ordinal)` | `ExtendedModel.PdPlot` | `ExtendedModel.PdPlot` | `pd_plot (ordinal)` |
| `investigate_var_importance (ordinal)` | `Bart.InvestigateVarImportance` | `InvestigateVarImportanceOrdinal` | `investigate_var_importance (ordinal)` |
| `interaction_investigator (ordinal)` | `Bart.InteractionInvestigator` | `InteractionInvestigatorOrdinal` | `interaction_investigator (ordinal)` |
| `var_selection_by_permute (ordinal)` | `Bart.VarSelectionByPermute` | `VarSelectionByPermuteOrdinal` | `var_selection_by_permute (ordinal)` |
| `var_selection_by_permute_cv (ordinal)` | `Bart.VarSelectionByPermuteCv` | `VarSelectionByPermuteCvOrdinal` | `var_selection_by_permute_cv (ordinal)` |
| `bartMachine (quantile)` | `Quantile` (option) | `Quantile` (option) | `bart_machine, quantile` |
| `k_fold_cv (quantile)` | `Quantile` (option) | `Quantile` (option) | `k_fold_cv, quantile` |
| `bartMachine (response_transform)` | `ResponseTransform` (option) | `ResponseTransform` (option) | `bart_machine, response_transform` |
| `bartMachineCV (response_transform)` | `Bart.BartMachineExtendedCV` | `BartMachineExtendedCV` | `bart_machine_cv, response_transform` |
| `k_fold_cv (response_transform)` | `ResponseTransform` (option) | `ResponseTransform` (option) | `k_fold_cv, response_transform` |
| `bartMachineCV (heteroskedastic)` | `Bart.BartMachineCV` | `BartMachineCV` | `bart_machine_cv, heteroskedastic` |
| `k_fold_cv (heteroskedastic)` | `Bart.KFoldCv` | `KFoldCvExtended` | `k_fold_cv, heteroskedastic` |
| `bart_machine_progress (convergence)` | `BartMachineBuild.BartMachineProgress` | `BartMachineBuild.BartMachineProgress`, `BartMachineBuild.BartMachineProgressWith` | `bart_machine_progress` |
| `bart_machine_progress (draws)` | `BartMachineBuild.BartMachineWatch` | `BartMachineBuild.BartMachineWatch` | – |
| `bartMachine (wait)` | `Bart.BartMachineNoWait`, `Bart.BartMachineExtendedNoWait`, `Bart.BartMachineOrdinalNoWait` | `BartMachineNoWait`, `BartMachineExtendedNoWait`, `BartMachineOrdinalNoWait` | `bart_machine, nowait` |
| `bartMachine (wait multiclass)` | `Bart.BartMachineMulticlassNoWait` | `BartMachineMulticlassNoWait`, `BartMachineClassesNoWait` | `bart_machine, nowait` |
| `bartMachineCV (wait)` | `Bart.BartMachineCVNoWait`, `Bart.BartMachineMulticlassCVNoWait`, `Bart.BartMachineExtendedCVNoWait` | `BartMachineCVNoWait`, `BartMachineExtendedCVNoWait`, `BartMachineOrdinalCVNoWait`, `BartMachineMulticlassCVNoWait`, `BartMachineClassesCVNoWait` | `bart_machine_cv, nowait` |
| `bart_machine_causal (sparse_covariates_only)` | `SparseCovariatesOnly` (option) | `SparseCovariatesOnly` (option) | `bart_machine_causal, sparse_covariates_only` |
| `bart_machine_causal (wait)` | `Bart.BartMachineCausalNoWait` | `BartMachineCausalNoWait` | `bart_machine_causal, nowait` |
| `bart_machine_bcf (wait)` | `Bart.BartMachineBcfNoWait` | `BartMachineBcfNoWait` | `bart_machine_bcf, nowait` |
| `bart_machine_survival (wait)` | `Bart.BartMachineSurvivalNoWait` | `BartMachineSurvivalNoWait` | `bart_machine_survival, nowait` |
| `bart_machine_competing_risks (wait)` | `Bart.BartMachineCompetingRisksNoWait` | `BartMachineCompetingRisksNoWait` | `bart_machine_competing_risks, nowait` |
| `bart_machine_recurrent (wait)` | `Bart.BartMachineRecurrentNoWait` | `BartMachineRecurrentNoWait` | `bart_machine_recurrent, nowait` |
| `bart_machine_hurdle (wait)` | `Bart.BartMachineHurdleNoWait` | `BartMachineHurdleNoWait` | `bart_machine_hurdle, nowait` |
| `bart_machine_count (wait)` | `Bart.BartMachineCountNoWait` | `BartMachineCountNoWait` | `bart_machine_count, nowait` |
| `bartMachine (nonparametric_errors)` | `NonparametricErrors` (option) | `NonparametricErrors` (option) | `bart_machine, nonparametric_errors` |
| `bartMachine (multiclass_method logit)` | `Bart.BartMachineMulticlass` | `BartMachineMulticlass` | `bart_machine` |
<!-- end of names -->

## For agents without a language

The MCP servers (`mcp/README.md`) give assistants that don't write code fits, predictions with intervals, causal, survival, hurdle and count models,
checks, tests and diagnostics as tools. There are three, with the same tools and model files: in R, with the R package (`Rscript -e "bartMachine::mcp_serve()"`), in Python
(`uvx bartmachine-mcp`) and in JavaScript (`npx -y bartmachine-mcp`), the last two once they are published. What each server offers is in `mcp/README.md`.
