# bartMachine in 14 languages: what each can do, and what it calls things

For people and coding agents choosing or translating between languages. Every package runs the same engine, so for the same data, options
and seed it gives the same numbers as R, bit for bit, and reads and writes the same model file (`CONTRACT.md`). What differs is the names, and the little that a
language leaves out. The tables marked as generated come from `parity.csv`, the manifest of R's exports and their counterparts, which `scripts/check_parity.py` holds against the
packages' sources; edit the manifest, not them. When in doubt, the package's own README and reference win. Gaps that are planned are in ROADMAP.md under "The other languages: what R does that they
don't yet".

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
- `mcp_serve`: The MCP server is a program that an assistant starts, whatever the language of its user: npx -y bartmachine-mcp and uvx bartmachine-mcp need neither R nor a clone (mcp/README.md). Planned (ROADMAP.md).
- `bartMachine (print_tree_illustrations)`: not yet in the other languages. Planned (ROADMAP.md).
- `bart_machine_export (keep_leaf_y_avg)`: The averages of the leaves are only in R's own .rds format; the model file that all languages share does not hold them, whoever writes it.
<!-- end of only-r -->

## Where the 13 differ

<!-- generated from parity.csv by scripts/check_parity.py --write: differ -->
Every other function of R's is in all 13 languages.
<!-- end of differ -->

Also:

- **Plots**: Python draws them with matplotlib, MATLAB and Stata with their own graphics. The others return R's plot as a PNG or pixel image from the shared renderer; Julia also has a recipe for Plots.jl.
- **Threads**: PHP's functions default to one thread, not all cores.
- **Platforms**: Swift has not been run on an Apple platform; Stata's plugin stops at Break by polling Stata's stop flag, tested with a stand-in for Stata, not yet by pressing Break in Stata.
  Each package's `TESTED.md` says what was run where.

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

R's functions and methods (`predict.bartMachineCausal` is `predict()` of a causal model) and their names. A name with a class before it is a method or a static function of it; "(option)" is an option or
argument of the calls; –: not there, for the reason above. MATLAB's functions are in the package `bartmachine`.

<!-- generated from parity.csv by scripts/check_parity.py --write: names -->
| R | Python | Ruby | Julia | Rust | Erlang |
|---|---|---|---|---|---|
| `bartMachine` | `fit`, `fit_multiclass`, `fit_extended`, `fit_ordinal` | `fit`, `fit_multiclass`, `fit_extended`, `fit_ordinal` | `fit`, `fit_extended`, `fit_ordinal` | `Options::fit`, `Options::fit_multiclass`, `Options::fit_extended`, `Options::fit_ordinal` | `fit`, `fit_multiclass`, `fit_extended`, `fit_ordinal` |
| `build_bart_machine` | `fit`, `fit_multiclass`, `fit_extended`, `fit_ordinal` | `fit`, `fit_multiclass`, `fit_extended`, `fit_ordinal` | `fit`, `fit_extended`, `fit_ordinal` | `Options::fit`, `Options::fit_multiclass`, `Options::fit_extended`, `Options::fit_ordinal` | `fit`, `fit_multiclass`, `fit_extended`, `fit_ordinal` |
| `bartMachineCV` | `fit_cv` | `fit_cv` | `fit_cv` | `Options::fit_cv` | `fit_cv` |
| `build_bart_machine_cv` | `fit_cv` | `fit_cv` | `fit_cv` | `Options::fit_cv` | `fit_cv` |
| `bartMachineArr` | `fit_array` | `fit_array` | `fit_array` | `Options::fit_array` | `fit_array` |
| `predict_bartMachineArr` | `average_prediction` | `average_prediction` | `average_prediction` | `average_prediction` | `average_prediction` |
| `k_fold_cv` | `cross_validate` | `cross_validate` | `cross_validate` | `Options::cross_validate` | `cross_validate` |
| `var_selection_by_permute` | `select_variables` | `select_variables` | `select_variables` | `Options::select_variables` | `select_variables` |
| `var_selection_by_permute_cv` | `select_variables_cv` | `select_variables_cv` | `select_variables_cv` | `Options::select_variables_cv` | `select_variables_cv` |
| `cov_importance_test` | `permutation_test` | `permutation_test` | `permutation_test` | `Options::permutation_test` | `permutation_test` |
| `linearity_test` | `linearity_test` | `linearity_test` | `linearity_test` | `Options::linearity_test` | `linearity_test` |
| `investigate_var_importance` | `var_importance` | `var_importance` | `replicate_inclusion` | `Options::replicate_inclusion` | `replicate_inclusion` |
| `interaction_investigator` | `interactions` | `interactions` | `replicate_interactions` | `Options::replicate_interactions` | `replicate_interactions` |
| `rmse_by_num_trees` | `rmse_by_num_trees` | `rmse_by_num_trees` | `rmse_by_num_trees` | `Options::rmse_by_num_trees` | `rmse_by_num_trees` |
| `dummify_data` | `model_matrix` | `model_matrix` | `model_matrix` | `model_matrix` | `model_matrix` |
| `bart_predict_for_test_data` | `regression_errors`, `classification_errors` | `regression_errors`, `classification_errors` | `regression_errors`, `classification_errors` | `regression_errors`, `classification_errors` | `regression_errors`, `classification_errors` |
| `predict.bartMachine` | `BartMachine.predict`, `BartMachine.predict_class` | `Model#predict`, `Model#predict_class` | `predict`, `predict_classes` | `Model::predict`, `Model::predict_classes` | `predict`, `predict_classes` |
| `bart_machine_get_posterior` | `BartMachine.posterior` | `Model#posterior` | `posterior` | `Model::posterior` | `posterior` |
| `bart_machine_get_sd_posterior` | `ExtendedModel.predict` | `ExtendedModel#predict` | `extended_predictions` | `ExtendedModel::predict` | `extended_predictions` |
| `calc_credible_intervals` | `BartMachine.credible_intervals` | `Model#credible_intervals` | `credible_intervals` | `Model::credible_intervals` | `credible_intervals` |
| `calc_prediction_intervals` | `BartMachine.prediction_intervals` | `Model#prediction_intervals` | `prediction_intervals` | `Model::prediction_intervals` | `prediction_intervals` |
| `pd_plot` | `BartMachine.partial_dependence`, `BartMachine.plot_partial_dependence` | `Model#partial_dependence`, `Plots.partial_dependence` | `partial_dependence`, `plot_partial_dependence` | `Model::partial_dependence`, `plot::partial_dependence` | `partial_dependence`, `plot_partial_dependence` |
| `get_sigsqs` | `BartMachine.sigsqs` | `Model#sigsqs` | `sigsqs` | `Model::sigsqs` | `sigsqs` |
| `get_var_counts_over_chain` | `BartMachine.split_counts` | `Model#split_counts` | `split_counts` | `Model::split_counts` | `split_counts` |
| `get_var_props_over_chain` | `BartMachine.inclusion_proportions` | `Model#inclusion_proportions` | `inclusion_proportions` | `Model::inclusion_proportions` | `inclusion_proportions` |
| `get_linear_part` | `ExtendedModel.linear_part` | `ExtendedModel#linear_part` | `linear_part` | `ExtendedModel::linear_part` | `linear_part` |
| `get_cutpoints` | `ExtendedModel.cutpoints` | `ExtendedModel#cutpoints` | `cutpoints` | `ExtendedModel::cutpoints` | `cutpoints` |
| `bart_machine_aft_survival` | `ExtendedModel.aft_survival` | `ExtendedModel#aft_survival` | `aft_survival` | `ExtendedModel::aft_survival` | `aft_survival` |
| `extract_raw_node_data` | `BartMachine.node_table` | `Model#node_table` | `node_table` | `Model::node_table` | `node_table` |
| `node_prediction_training_data_indices` | `BartMachine.same_leaf` | `Model#same_leaf` | `same_leaf` | `Model::same_leaf` | `same_leaf` |
| `get_projection_weights` | `BartMachine.projection_weights` | `Model#projection_weights` | `projection_weights` | `Model::projection_weights` | `projection_weights` |
| `bart_machine_convergence_diagnostics` | `BartMachine.convergence_diagnostics` | `Model#convergence_diagnostics` | `convergence_diagnostics` | `Model::convergence_diagnostics` | `convergence_diagnostics` |
| `plot_convergence_diagnostics` | `BartMachine.plot_convergence_diagnostics` | `Plots.convergence_diagnostics` | `plot_sigsqs`, `plot_acceptance`, `plot_tree_num_nodes`, `plot_tree_depths` | `Model::plot_sigsqs`, `Model::plot_acceptance`, `Model::plot_tree_num_nodes`, `Model::plot_tree_depths` | `plot_sigsqs`, `plot_acceptance`, `plot_tree_num_nodes`, `plot_tree_depths` |
| `plot_y_vs_yhat` | `BartMachine.plot_y_vs_yhat` | `Plots.y_vs_yhat` | `plot_y_vs_yhat` | `plot::y_vs_yhat` | `plot_y_vs_yhat` |
| `check_assumption_error_normality` | `BartMachine.check_assumption_error_normality` | `Model#check_assumption_error_normality` | `check_assumption_error_normality` | `Model::check_assumption_error_normality` | `check_assumption_error_normality` |
| `check_assumption_homoskedasticity` | `BartMachine.check_assumption_homoskedasticity` | `Model#check_assumption_homoskedasticity` | `check_assumption_homoskedasticity` | `Model::check_assumption_homoskedasticity` | `check_assumption_homoskedasticity` |
| `check_assumption_independence` | `BartMachine.check_assumption_independence` | `Model#check_assumption_independence` | `check_assumption_independence` | `Model::check_assumption_independence` | `check_assumption_independence` |
| `summary.bartMachine` | `BartMachine.summary_values` | `Model#summary_values` | `summary_values` | `Model::summary_values` | `summary_values` |
| `tidy.bartMachine` | `BartMachine.tidy` | `Model#tidy` | `tidy` | `Model::tidy` | `tidy` |
| `glance.bartMachine` | `BartMachine.glance` | `Model#glance` | `glance` | `Model::glance` | `glance` |
| `tidy.bartMachineCausal` | `CausalModel.tidy` | `CausalModel#tidy` | `tidy(::BartWrapperModel)` | `WrapperModel::tidy` | `tidy(wrapper)` |
| `augment.bartMachineCausal` | `CausalModel.augment` | `CausalModel#augment` | `augment(::BartWrapperModel)` | `WrapperModel::augment` | `augment(wrapper)` |
| `bart_machine_build_info` | `build_info` | `build_info` | `build_info` | `build_info` | `build_info` |
| `bart_machine_causal` | `fit_causal` | `fit_causal` | `fit_causal` | `Options::fit_causal` | `fit_causal` |
| `bart_machine_survival` | `fit_survival` | `fit_survival` | `fit_survival` | `Options::fit_survival` | `fit_survival` |
| `bart_machine_competing_risks` | `fit_competing_risks` | `fit_competing_risks` | `fit_competing_risks` | `Options::fit_competing_risks` | `fit_competing_risks` |
| `bart_machine_recurrent` | `fit_recurrent` | `fit_recurrent` | `fit_recurrent` | `Options::fit_recurrent` | `fit_recurrent` |
| `bart_machine_hurdle` | `fit_hurdle` | `fit_hurdle` | `fit_hurdle` | `Options::fit_hurdle` | `fit_hurdle` |
| `bart_machine_hazard_ratio` | `SurvivalModel.hazard_ratio` | `SurvivalModel#hazard_ratio` | `hazard_ratio` | `WrapperModel::hazard_ratio` | `hazard_ratio` |
| `predict.bartMachineCausal` | `CausalModel.predict` | `CausalModel#predict` | `causal_effects(::BartWrapperModel)` | `WrapperModel::causal_effects` | `causal_effects(wrapper)` |
| `predict.bartMachineSurvival` | `SurvivalModel.predict` | `SurvivalModel#predict` | `event_curves(::BartWrapperModel)` | `WrapperModel::event_curves` | `event_curves(wrapper)` |
| `predict.bartMachineRecurrent` | `RecurrentModel.predict` | `RecurrentModel#predict` | `recurrent_events(::BartWrapperModel)` | `WrapperModel::recurrent` | `recurrent_events(wrapper)` |
| `predict.bartMachineHurdle` | `HurdleModel.predict` | `HurdleModel#predict` | `hurdle_predictions(::BartWrapperModel)` | `WrapperModel::hurdle` | `hurdle_predictions(wrapper)` |
| `bart_machine_bcf` | `fit_bcf` | `fit_bcf` | `fit_bcf` | `Options::fit_bcf` | `fit_bcf` |
| `bcf_effects` | `BcfModel.predict` | `BcfModel#predict` | `causal_effects` | `BcfModel::effects` | `bcf_effects` |
| `bart_machine_save` | `BartMachine.save`, `BartMachine.to_bytes` | `Model#save`, `Model#to_bytes` | `write(::BartModel)`, `bytes` | `Model::save`, `Model::to_bytes` | `save`, `to_binary` |
| `bart_machine_load` | `load`, `from_bytes` | `load`, `from_bytes` | `load_model` | `load`, `from_bytes` | `load_any`, `from_binary_any` |
| `bart_machine_export` | `BartMachine.save`, `BartMachine.to_bytes` | `Model#save`, `Model#to_bytes` | `write(::BartModel)`, `bytes` | `Model::save`, `Model::to_bytes` | `save`, `to_binary` |
| `bart_machine_import` | `load`, `from_bytes` | `load`, `from_bytes` | `load_model` | `load`, `from_bytes` | `load_any`, `from_binary_any` |
| `print.bartMachine` | `BartMachine.summary` | `Model#summary` | `summary_text` | `Model::summary` | `summary`, `print` |
| `print.bartMachine_convergence` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics#text` | `show(::ConvergenceDiagnostics)` | `ConvergenceDiagnostics::text` | `print_convergence_diagnostics` |
| `print.bartMachineCausal` | `CausalModel.summary_text` | `CausalModel#summary_text` | `summary_text(::BartWrapperModel)` | `WrapperModel::summary_text` | `summary(wrapper)` |
| `summary.bartMachineCausal` | `CausalModel.summary_text` | `CausalModel#summary_text` | `summary_text(::BartWrapperModel)` | `WrapperModel::summary_text` | `summary(wrapper)` |
| `print.bartMachineSurvival` | `SurvivalModel.summary_text` | `SurvivalModel#summary_text` | `summary_text(::BartWrapperModel)` | `WrapperModel::summary_text` | `summary(wrapper)` |
| `print.bartMachineHurdle` | `HurdleModel.summary_text` | `HurdleModel#summary_text` | `summary_text(::BartWrapperModel)` | `WrapperModel::summary_text` | `summary(wrapper)` |
| `print.bartMachineBCF` | `BcfModel.summary_text` | `BcfModel#summary_text` | `summary_text(::BartBcfModel)` | `BcfModel::summary_text` | `summary(bcf)` |
| `options(bartMachine.verbose)` | `verbose` (option) | `verbose` (option) | `verbose` (option) | `verbose` (option) | `verbose` (option) |
| `set_bart_machine_num_cores` | `num_threads` (option) | `num_threads` (option) | `num_threads` (option) | `num_threads` (option) | `num_threads` (option) |
| `pd_plot (multiclass)` | `MulticlassModel.partial_dependence` | `MulticlassModel#partial_dependence` | `partial_dependence(::BartMulticlassModel)` | `MulticlassModel::partial_dependence` | `partial_dependence(multiclass)` |
| `investigate_var_importance (multiclass)` | `MulticlassModel.var_importance` | `MulticlassModel#var_importance` | `var_importance(::BartMulticlassModel)` | `MulticlassModel::var_importance` | `var_importance(multiclass)` |
| `cov_importance_test (multiclass)` | `permutation_test` | `permutation_test` | `permutation_test` | `Options::multiclass_permutation_test` | `permutation_test` |
| `calc_credible_intervals (multiclass)` | `MulticlassModel.credible_intervals` | `MulticlassModel#credible_intervals` | `credible_intervals(::BartMulticlassModel)` | `MulticlassModel::credible_intervals` | `class_credible_intervals(multiclass)` |
| `bart_machine_get_posterior (multiclass)` | `MulticlassModel.posterior` | `MulticlassModel#posterior` | `class_probabilities(::BartMulticlassModel)` | `MulticlassModel::probability_draws` | `class_probabilities(multiclass)` |
| `bart_predict_for_test_data (multiclass)` | `MulticlassModel.errors` | `MulticlassModel#errors` | `classification_errors(::BartMulticlassModel)` | `MulticlassModel::errors` | `multiclass_errors(multiclass)` |
| `predict.bartMachineCausal (draws)` | `CausalModel.predict` | `CausalModel#predict` | `causal_effects(::BartWrapperModel)` | `WrapperModel::causal_effects` | `causal_effects(wrapper)` |
| `predict.bartMachineHurdle (draws)` | `HurdleModel.predict` | `HurdleModel#predict` | `hurdle_predictions(::BartWrapperModel)` | `WrapperModel::hurdle` | `hurdle_predictions(wrapper)` |
| `bcf_effects (draws of a bcf)` | `BcfModel.predict` | `BcfModel#predict` | `causal_effects(::BartBcfModel)` | `BcfModel::effects` | `bcf_effects(bcf)` |
| `tidy.bartMachineCausal (bcf)` | `BcfModel.tidy` | `BcfModel#tidy` | `tidy(::BartBcfModel)` | `BcfModel::tidy` | `tidy(bcf)` |
| `augment.bartMachineCausal (bcf)` | `BcfModel.augment` | `BcfModel#augment` | `augment(::BartBcfModel)` | `BcfModel::augment` | `augment(bcf)` |
| `plot_y_vs_yhat (additions to the sampler)` | `ExtendedModel.plot_y_vs_yhat` | `Plots.y_vs_yhat` | `plot_y_vs_yhat` | `plot::y_vs_yhat` | `plot_y_vs_yhat` |
| `check_assumption_error_normality (additions to the sampler)` | `ExtendedModel.check_assumption_error_normality` | `ExtendedModel#check_assumption_error_normality` | `check_assumption_error_normality(::BartExtendedModel)` | `ExtendedModel::check_assumption_error_normality` | `check_assumption_error_normality(extended)` |
| `get_projection_weights (more than 800 rows)` | `BartMachine.projection_weights` | `Model#projection_weights` | `projection_weights` | `Model::projection_weights` | `projection_weights` |
| `extract_raw_node_data (more than 800 nodes)` | `BartMachine.node_table` | `Model#node_table` | `node_table` | `Model::node_table` | `node_table` |
| `calc_prediction_intervals (num_draws_per_row)` | `num_draws_per_row` (option) | `num_draws_per_row` (option) | `num_draws_per_row` (option) | `Model::simulated_prediction_intervals` | `num_draws_per_row` (option) |

| R | JavaScript | MATLAB | Java | PHP | Swift |
|---|---|---|---|---|---|
| `bartMachine` | `fit`, `fitMulticlass`, `fitExtended`, `fitOrdinal` | `bartmachine.fit`, `bartmachine.fitMulticlass`, `bartmachine.fitExtended`, `bartmachine.fitOrdinal` | `Bart.fit`, `ExtendedModel.fit`, `ExtendedModel.fitOrdinal` | `Bart::fit`, `ExtendedModel::fit`, `ExtendedModel::fitOrdinal` | `Bart.fit`, `ExtendedModel.fit`, `ExtendedModel.fitOrdinal` |
| `build_bart_machine` | `fit`, `fitMulticlass`, `fitExtended`, `fitOrdinal` | `bartmachine.fit`, `bartmachine.fitMulticlass`, `bartmachine.fitExtended`, `bartmachine.fitOrdinal` | `Bart.fit`, `ExtendedModel.fit`, `ExtendedModel.fitOrdinal` | `Bart::fit`, `ExtendedModel::fit`, `ExtendedModel::fitOrdinal` | `Bart.fit`, `ExtendedModel.fit`, `ExtendedModel.fitOrdinal` |
| `bartMachineCV` | `fitCv` | `bartmachine.fitCv` | `Bart.fitCv` | `Bart::fitCv` | `Bart.fitCv` |
| `build_bart_machine_cv` | `fitCv` | `bartmachine.fitCv` | `Bart.fitCv` | `Bart::fitCv` | `Bart.fitCv` |
| `bartMachineArr` | `fitArray` | `bartmachine.fitArray` | `Bart.modelArray` | `Bart::modelArray` | `Bart.modelArray` |
| `predict_bartMachineArr` | `averagePrediction` | `bartmachine.averagePrediction` | `Bart.averagePrediction` | `Bart::averagePrediction` | `Bart.averagePrediction` |
| `k_fold_cv` | `crossValidate` | `bartmachine.crossValidate` | `Bart.crossValidate` | `Bart::crossValidate` | `Bart.crossValidate` |
| `var_selection_by_permute` | `selectVariables` | `bartmachine.selectVariables` | `Bart.selectVariables` | `Bart::selectVariables` | `Bart.selectVariables` |
| `var_selection_by_permute_cv` | `selectVariablesCv` | `bartmachine.selectVariablesCv` | `Bart.selectVariablesCv` | `Bart::selectVariablesCv` | `Bart.selectVariablesCv` |
| `cov_importance_test` | `permutationTest` | `bartmachine.permutationTest` | `Bart.permutationTest` | `Bart::permutationTest` | `Bart.permutationTest` |
| `linearity_test` | `linearityTest` | `bartmachine.linearityTest` | `Bart.linearityTest` | `Bart::linearityTest` | `Bart.linearityTest` |
| `investigate_var_importance` | `varImportance` | `bartmachine.varImportance` | `Bart.variableImportance` | `Bart::variableImportance` | `Bart.variableImportance` |
| `interaction_investigator` | `interactions` | `bartmachine.interactions` | `Bart.interactions` | `Bart::interactions` | `Bart.interactions` |
| `rmse_by_num_trees` | `rmseByNumTrees` | `bartmachine.rmseByNumTrees` | `Bart.rmseByNumTrees` | `Bart::rmseByNumTrees` | `Bart.rmseByNumTrees` |
| `dummify_data` | `modelMatrix` | `bartmachine.modelMatrix` | `Bart.modelMatrix` | `Bart::modelMatrix` | `Bart.modelMatrix` |
| `bart_predict_for_test_data` | `regressionErrors`, `classificationErrors` | `bartmachine.regressionErrors`, `bartmachine.classificationErrors` | `Bart.regressionErrors`, `Bart.classificationErrors` | `Bart::regressionErrors`, `Bart::classificationErrors` | `Bart.regressionErrors`, `Bart.classificationErrors` |
| `predict.bartMachine` | `BartMachine.predict`, `BartMachine.predictClass` | `BartMachine.predict`, `BartMachine.predictClass` | `BartModel.predict`, `BartModel.classify` | `Model::predict`, `Model::classify` | `BartModel.predict`, `BartModel.classify` |
| `bart_machine_get_posterior` | `BartMachine.posterior` | `BartMachine.posterior` | `BartModel.posterior` | `Model::posterior` | `BartModel.posterior` |
| `bart_machine_get_sd_posterior` | `ExtendedModel.predict` | `ExtendedModel.predict` | `ExtendedModel.predict` | `ExtendedModel::predict` | `ExtendedModel.predict` |
| `calc_credible_intervals` | `BartMachine.credibleIntervals` | `BartMachine.credibleIntervals` | `BartModel.credibleIntervals` | `Model::credibleIntervals` | `BartModel.credibleIntervals` |
| `calc_prediction_intervals` | `BartMachine.predictionIntervals` | `BartMachine.predictionIntervals` | `BartModel.predictionIntervals` | `Model::predictionIntervals` | `BartModel.predictionIntervals` |
| `pd_plot` | `BartMachine.partialDependence`, `plots.partialDependence` | `BartMachine.partialDependence`, `BartMachine.plotPartialDependence` | `BartModel.partialDependence`, `Plots.partialDependence` | `Model::partialDependence`, `Plots::partialDependence` | `BartModel.partialDependence`, `Plots.partialDependence` |
| `get_sigsqs` | `BartMachine.sigsqs` | `BartMachine.sigsqs` | `BartModel.sigsqs` | `Model::sigsqs` | `BartModel.sigsqs` |
| `get_var_counts_over_chain` | `BartMachine.splitCounts` | `BartMachine.splitCounts` | `BartModel.splitCounts` | `Model::splitCounts` | `BartModel.splitCounts` |
| `get_var_props_over_chain` | `BartMachine.inclusionProportions` | `BartMachine.inclusionProportions` | `BartModel.inclusionProportions` | `Model::inclusionProportions` | `BartModel.inclusionProportions` |
| `get_linear_part` | `ExtendedModel.linearPart` | `ExtendedModel.linearPart` | `ExtendedModel.linearPart` | `ExtendedModel::linearPart` | `ExtendedModel.linearPart` |
| `get_cutpoints` | `ExtendedModel.cutpoints` | `ExtendedModel.cutpoints` | `ExtendedModel.cutpoints` | `ExtendedModel::cutpoints` | `ExtendedModel.cutpoints` |
| `bart_machine_aft_survival` | `ExtendedModel.aftSurvival` | `ExtendedModel.aftSurvival` | `ExtendedModel.aftSurvival` | `ExtendedModel::aftSurvival` | `ExtendedModel.aftSurvival` |
| `extract_raw_node_data` | `BartMachine.nodeTable` | `BartMachine.nodeTable` | `BartModel.nodeTable` | `Model::nodeTable` | `BartModel.nodeTable` |
| `node_prediction_training_data_indices` | `BartMachine.sameLeaf` | `BartMachine.sameLeaf` | `BartModel.sameLeaf` | `Model::sameLeaf` | `BartModel.sameLeaf` |
| `get_projection_weights` | `BartMachine.projectionWeights` | `BartMachine.projectionWeights` | `BartModel.projectionWeights` | `Model::projectionWeights` | `BartModel.projectionWeights` |
| `bart_machine_convergence_diagnostics` | `BartMachine.convergenceDiagnostics` | `BartMachine.convergenceDiagnostics` | `BartModel.convergenceDiagnostics` | `Model::convergenceDiagnostics` | `BartModel.convergenceDiagnostics` |
| `plot_convergence_diagnostics` | `plots.convergenceDiagnostics` | `BartMachine.plotConvergenceDiagnostics` | `Plots.sigsqs`, `Plots.acceptance`, `Plots.treeNumNodes`, `Plots.treeDepths` | `Plots::sigsqs`, `Plots::acceptance`, `Plots::treeNumNodes`, `Plots::treeDepths` | `Plots.sigsqs`, `Plots.acceptance`, `Plots.treeNumNodes`, `Plots.treeDepths` |
| `plot_y_vs_yhat` | `plots.yVsYhat` | `BartMachine.plotYVsYhat` | `Plots.yVsYhat` | `Plots::yVsYhat` | `Plots.yVsYhat` |
| `check_assumption_error_normality` | `BartMachine.checkAssumptionErrorNormality` | `BartMachine.checkAssumptionErrorNormality` | `BartModel.checkAssumptionErrorNormality` | `Model::checkAssumptionErrorNormality` | `BartModel.checkAssumptionErrorNormality` |
| `check_assumption_homoskedasticity` | `BartMachine.checkAssumptionHomoskedasticity` | `BartMachine.checkAssumptionHomoskedasticity` | `BartModel.checkAssumptionHomoskedasticity` | `Model::checkAssumptionHomoskedasticity` | `BartModel.checkAssumptionHomoskedasticity` |
| `check_assumption_independence` | `BartMachine.checkAssumptionIndependence` | `BartMachine.checkAssumptionIndependence` | `BartModel.checkAssumptionIndependence` | `Model::checkAssumptionIndependence` | `BartModel.checkAssumptionIndependence` |
| `summary.bartMachine` | `BartMachine.summaryValues` | `BartMachine.summaryValues` | `BartModel.summaryValues` | `Model::summaryValues` | `BartModel.summaryValues` |
| `tidy.bartMachine` | `BartMachine.tidy` | `BartMachine.tidy` | `BartModel.tidy` | `Model::tidy` | `BartModel.tidy` |
| `glance.bartMachine` | `BartMachine.glance` | `BartMachine.glance` | `BartModel.glance` | `Model::glance` | `BartModel.glance` |
| `tidy.bartMachineCausal` | `CausalModel.tidy` | `WrapperModel.tidy` | `WrapperModel.tidy` | `WrapperModel::tidy` | `WrapperModel.tidy` |
| `augment.bartMachineCausal` | `CausalModel.augment` | `WrapperModel.augment` | `WrapperModel.augment` | `WrapperModel::augment` | `WrapperModel.augment` |
| `bart_machine_build_info` | `buildInfo` | `bartmachine.buildInfo` | `Bart.buildInfo` | `Bart::buildInfo` | `Bart.buildInfo` |
| `bart_machine_causal` | `fitCausal` | `bartmachine.fitCausal` | `WrapperModel.fitCausal` | `WrapperModel::fitCausal` | `WrapperModel.fitCausal` |
| `bart_machine_survival` | `fitSurvival` | `bartmachine.fitSurvival` | `WrapperModel.fitSurvival` | `WrapperModel::fitSurvival` | `WrapperModel.fitSurvival` |
| `bart_machine_competing_risks` | `fitCompetingRisks` | `bartmachine.fitCompetingRisks` | `WrapperModel.fitCompetingRisks` | `WrapperModel::fitCompetingRisks` | `WrapperModel.fitCompetingRisks` |
| `bart_machine_recurrent` | `fitRecurrent` | `bartmachine.fitRecurrent` | `WrapperModel.fitRecurrent` | `WrapperModel::fitRecurrent` | `WrapperModel.fitRecurrent` |
| `bart_machine_hurdle` | `fitHurdle` | `bartmachine.fitHurdle` | `WrapperModel.fitHurdle` | `WrapperModel::fitHurdle` | `WrapperModel.fitHurdle` |
| `bart_machine_hazard_ratio` | `SurvivalModel.hazardRatio` | `WrapperModel.hazardRatio` | `WrapperModel.hazardRatio` | `WrapperModel::hazardRatio` | `WrapperModel.hazardRatio` |
| `predict.bartMachineCausal` | `CausalModel.predict` | `WrapperModel.predict` | `WrapperModel.causalEffects` | `WrapperModel::causalEffects` | `WrapperModel.causalEffects` |
| `predict.bartMachineSurvival` | `SurvivalModel.predict` | `WrapperModel.predict` | `WrapperModel.eventCurves` | `WrapperModel::eventCurves` | `WrapperModel.eventCurves` |
| `predict.bartMachineRecurrent` | `RecurrentModel.predict` | `WrapperModel.predict` | `WrapperModel.recurrent` | `WrapperModel::recurrent` | `WrapperModel.recurrent` |
| `predict.bartMachineHurdle` | `HurdleModel.predict` | `WrapperModel.predict` | `WrapperModel.hurdle` | `WrapperModel::hurdle` | `WrapperModel.hurdle` |
| `bart_machine_bcf` | `fitBcf` | `bartmachine.fitBcf` | `BcfModel.fit` | `BcfModel::fit` | `BcfModel.fit` |
| `bcf_effects` | `BcfModel.predict` | `BcfModel.predict` | `BcfModel.causalEffects` | `BcfModel::causalEffects` | `BcfModel.causalEffects` |
| `bart_machine_save` | `BartMachine.save`, `BartMachine.toBytes` | `BartMachine.save`, `BartMachine.toBytes` | `BartModel.save`, `BartModel.toBytes` | `Model::save`, `Model::toBytes` | `BartModel.write`, `BartModel.serialized` |
| `bart_machine_load` | `load`, `fromBytes` | `bartmachine.load`, `bartmachine.fromBytes` | `Bart.load`, `Bart.fromBytes` | `Bart::load`, `Bart::fromBytes` | `Bart.load` |
| `bart_machine_export` | `BartMachine.save`, `BartMachine.toBytes` | `BartMachine.save`, `BartMachine.toBytes` | `BartModel.save`, `BartModel.toBytes` | `Model::save`, `Model::toBytes` | `BartModel.write`, `BartModel.serialized` |
| `bart_machine_import` | `load`, `fromBytes` | `bartmachine.load`, `bartmachine.fromBytes` | `Bart.load`, `Bart.fromBytes` | `Bart::load`, `Bart::fromBytes` | `Bart.load` |
| `print.bartMachine` | `BartMachine.summary` | `BartMachine.summary` | `BartModel.summary` | `Model::summary` | `BartModel.summary` |
| `print.bartMachine_convergence` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics.text` | `ConvergenceDiagnostics::text` | `ConvergenceDiagnostics.text` |
| `print.bartMachineCausal` | `CausalModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel::summaryText` | `WrapperModel.summaryText` |
| `summary.bartMachineCausal` | `CausalModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel::summaryText` | `WrapperModel.summaryText` |
| `print.bartMachineSurvival` | `SurvivalModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel::summaryText` | `WrapperModel.summaryText` |
| `print.bartMachineHurdle` | `HurdleModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel.summaryText` | `WrapperModel::summaryText` | `WrapperModel.summaryText` |
| `print.bartMachineBCF` | `BcfModel.summaryText` | `BcfModel.summaryText` | `BcfModel.summaryText` | `BcfModel::summaryText` | `BcfModel.summaryText` |
| `options(bartMachine.verbose)` | `verbose` (option) | `Verbose` (option) | `verbose` (option) | `verbose` (option) | `verbose` (option) |
| `set_bart_machine_num_cores` | `numThreads` (option) | `NumThreads` (option) | `RunOptions.threads` | `numThreads` (option) | `threads` (option) |
| `pd_plot (multiclass)` | `MulticlassModel.partialDependence` | `MulticlassModel.partialDependence` | `MulticlassModel.partialDependence` | `MulticlassModel::partialDependence` | `MulticlassModel.partialDependence` |
| `investigate_var_importance (multiclass)` | `MulticlassModel.varImportance` | `MulticlassModel.varImportance` | `MulticlassModel.variableImportance` | `MulticlassModel::variableImportance` | `MulticlassModel.variableImportance` |
| `cov_importance_test (multiclass)` | `permutationTest` | `bartmachine.permutationTest` | `MulticlassModel.permutationTest` | `MulticlassModel::permutationTest` | `MulticlassModel.permutationTest` |
| `calc_credible_intervals (multiclass)` | `MulticlassModel.credibleIntervals` | `MulticlassModel.credibleIntervals` | `MulticlassModel.credibleIntervals` | `MulticlassModel::credibleIntervals` | `MulticlassModel.credibleIntervals` |
| `bart_machine_get_posterior (multiclass)` | `MulticlassModel.posterior` | `MulticlassModel.posterior` | `MulticlassModel.probabilityDraws` | `MulticlassModel::probabilityDraws` | `MulticlassModel.probabilityDraws` |
| `bart_predict_for_test_data (multiclass)` | `MulticlassModel.errors` | `MulticlassModel.errors` | `MulticlassModel.errors` | `MulticlassModel::errors` | `MulticlassModel.errors` |
| `predict.bartMachineCausal (draws)` | `CausalModel.predict` | `WrapperModel.predict` | `WrapperModel.causalEffects` | `WrapperModel::causalEffects` | `WrapperModel.causalEffects` |
| `predict.bartMachineHurdle (draws)` | `HurdleModel.predict` | `WrapperModel.predict` | `WrapperModel.hurdle` | `WrapperModel::hurdle` | `WrapperModel.hurdle` |
| `bcf_effects (draws of a bcf)` | `BcfModel.predict` | `BcfModel.predict` | `BcfModel.causalEffects` | `BcfModel::causalEffects` | `BcfModel.causalEffects` |
| `tidy.bartMachineCausal (bcf)` | `BcfModel.tidy` | `BcfModel.tidy` | `BcfModel.tidy` | `BcfModel::tidy` | `BcfModel.tidy` |
| `augment.bartMachineCausal (bcf)` | `BcfModel.augment` | `BcfModel.augment` | `BcfModel.augment` | `BcfModel::augment` | `BcfModel.augment` |
| `plot_y_vs_yhat (additions to the sampler)` | `plots.yVsYhat` | `ExtendedModel.plotYVsYhat` | `Plots.yVsYhat` | `Plots::yVsYhat` | `Plots.yVsYhat` |
| `check_assumption_error_normality (additions to the sampler)` | `ExtendedModel.checkAssumptionErrorNormality` | `ExtendedModel.checkAssumptionErrorNormality` | `ExtendedModel.checkAssumptionErrorNormality` | `ExtendedModel::checkAssumptionErrorNormality` | `ExtendedModel.checkAssumptionErrorNormality` |
| `get_projection_weights (more than 800 rows)` | `BartMachine.projectionWeights` | `BartMachine.projectionWeights` | `BartModel.projectionWeights` | `Model::projectionWeights` | `BartModel.projectionWeights` |
| `extract_raw_node_data (more than 800 nodes)` | `BartMachine.nodeTable` | `BartMachine.nodeTable` | `BartModel.nodeTable` | `Model::nodeTable` | `BartModel.nodeTable` |
| `calc_prediction_intervals (num_draws_per_row)` | `numDrawsPerRow` (option) | `NumDrawsPerRow` (option) | `numDrawsPerRow` (option) | `numDrawsPerRow` (option) | `numDrawsPerRow` (option) |

| R | C# | Go | Stata |
|---|---|---|---|
| `bartMachine` | `Bart.Fit`, `ExtendedModel.Fit`, `ExtendedModel.FitOrdinal` | `Fit`, `FitMulticlass`, `FitExtended`, `FitOrdinal` | `bartmachine` |
| `build_bart_machine` | `Bart.Fit`, `ExtendedModel.Fit`, `ExtendedModel.FitOrdinal` | `Fit`, `FitMulticlass`, `FitExtended`, `FitOrdinal` | `bartmachine` |
| `bartMachineCV` | `Bart.FitCv` | `FitCV` | `bartmachine_fit_cv` |
| `build_bart_machine_cv` | `Bart.FitCv` | `FitCV` | `bartmachine_fit_cv` |
| `bartMachineArr` | `Bart.ModelArray` | `FitArray` | `bartmachine, array` |
| `predict_bartMachineArr` | `Bart.AveragePrediction` | `AveragePrediction` | `predict, average` |
| `k_fold_cv` | `Bart.CrossValidate` | `CrossValidate` | `bartmachine_cv` |
| `var_selection_by_permute` | `Bart.SelectVariables` | `SelectVariables` | `bartmachine_select` |
| `var_selection_by_permute_cv` | `Bart.SelectVariablesCv` | `SelectVariablesCV` | `bartmachine_select_cv` |
| `cov_importance_test` | `Bart.PermutationTest` | `PermuteColumns` | `bartmachine_permtest` |
| `linearity_test` | `Bart.LinearityTest` | `LinearityTest` | `bartmachine_linearity` |
| `investigate_var_importance` | `Bart.VariableImportance` | `InclusionOfReplicates` | `bartmachine_importance` |
| `interaction_investigator` | `Bart.Interactions` | `InteractionsOfReplicates` | `bartmachine_interactions` |
| `rmse_by_num_trees` | `Bart.RmseByNumTrees` | `RMSEOfNumTrees` | `bartmachine_rmse` |
| `dummify_data` | `Bart.ModelMatrix` | `ModelMatrix` | `bartmachine_dummify` |
| `bart_predict_for_test_data` | `Bart.RegressionErrors`, `Bart.ClassificationErrors` | `ErrorsOfRegression`, `ErrorsOfClassification` | `bartmachine_errors` |
| `predict.bartMachine` | `BartModel.Predict`, `BartModel.Classify` | `Model.Predict`, `Model.PredictClasses` | `predict` |
| `bart_machine_get_posterior` | `BartModel.Posterior` | `Model.Posterior` | `predict, draws` |
| `bart_machine_get_sd_posterior` | `ExtendedModel.Predict` | `ExtendedModel.Predict` | `predict, sd` |
| `calc_credible_intervals` | `BartModel.CredibleIntervals` | `Model.CredibleIntervals` | `predict, credible` |
| `calc_prediction_intervals` | `BartModel.PredictionIntervals` | `Model.PredictionIntervals` | `predict, prediction` |
| `pd_plot` | `BartModel.PartialDependence`, `Plots.PartialDependence` | `Model.PartialDependence`, `PlotPartialDependence` | `bartmachine_pd`, `bartmachine_graph pd` |
| `get_sigsqs` | `BartModel.Sigsqs` | `Model.SigSqs` | `bartmachine_draws, sigsq` |
| `get_var_counts_over_chain` | `BartModel.SplitCounts` | `Model.SplitCounts` | `bartmachine_draws, splits` |
| `get_var_props_over_chain` | `BartModel.InclusionProportions` | `Model.InclusionProportions` | `bartmachine_importance` |
| `get_linear_part` | `ExtendedModel.LinearPart` | `ExtendedModel.LinearPart` | `bartmachine_draws, linear` |
| `get_cutpoints` | `ExtendedModel.Cutpoints` | `ExtendedModel.Cutpoints` | `bartmachine_draws, cutpoints` |
| `bart_machine_aft_survival` | `ExtendedModel.AftSurvival` | `ExtendedModel.AFTSurvival` | `bartmachine_curves` |
| `extract_raw_node_data` | `BartModel.NodeTable` | `Model.NodeTable` | `bartmachine_nodes` |
| `node_prediction_training_data_indices` | `BartModel.SameLeaf` | `Model.SameLeaf` | `bartmachine_leaves` |
| `get_projection_weights` | `BartModel.ProjectionWeights` | `Model.ProjectionWeights` | `bartmachine_weights` |
| `bart_machine_convergence_diagnostics` | `BartModel.ConvergenceDiagnostics` | `Model.ConvergenceDiagnostics` | `bartmachine_convergence` |
| `plot_convergence_diagnostics` | `Plots.Sigsqs`, `Plots.Acceptance`, `Plots.TreeNumNodes`, `Plots.TreeDepths` | `Model.PlotSigSqs`, `Model.PlotAcceptance`, `Model.PlotTreeNumNodes`, `Model.PlotTreeDepths` | `bartmachine_graph convergence` |
| `plot_y_vs_yhat` | `Plots.YVsYhat` | `PlotYVsYHat` | `bartmachine_graph yvsyhat` |
| `check_assumption_error_normality` | `BartModel.CheckAssumptionErrorNormality` | `Model.CheckAssumptionErrorNormality` | `bartmachine_check normality` |
| `check_assumption_homoskedasticity` | `BartModel.CheckAssumptionHomoskedasticity` | `Model.CheckAssumptionHomoskedasticity` | `bartmachine_check homoskedasticity` |
| `check_assumption_independence` | `BartModel.CheckAssumptionIndependence` | `Model.CheckAssumptionIndependence` | `bartmachine_check independence` |
| `summary.bartMachine` | `BartModel.SummaryValues` | `Model.SummaryValues` | `bartmachine_summary` |
| `tidy.bartMachine` | `BartModel.Tidy` | `Model.Tidy` | `bartmachine_summary` |
| `glance.bartMachine` | `BartModel.Glance` | `Model.Glance` | `bartmachine_summary` |
| `tidy.bartMachineCausal` | `WrapperModel.Tidy` | `WrapperModel.Tidy` | `bartmachine_summary` |
| `augment.bartMachineCausal` | `WrapperModel.Augment` | `WrapperModel.Augment` | `bartmachine_causal, generate` |
| `bart_machine_build_info` | `Bart.BuildInfo` | `BuildInfo` | `bartmachine, setup` |
| `bart_machine_causal` | `WrapperModel.FitCausal` | `FitCausal` | `bartmachine_causal` |
| `bart_machine_survival` | `WrapperModel.FitSurvival` | `FitSurvival` | `bartmachine_survival` |
| `bart_machine_competing_risks` | `WrapperModel.FitCompetingRisks` | `FitCompetingRisks` | `bartmachine_competing_risks` |
| `bart_machine_recurrent` | `WrapperModel.FitRecurrent` | `FitRecurrent` | `bartmachine_recurrent` |
| `bart_machine_hurdle` | `WrapperModel.FitHurdle` | `FitHurdle` | `bartmachine_hurdle` |
| `bart_machine_hazard_ratio` | `WrapperModel.HazardRatio` | `WrapperModel.HazardRatio` | `bartmachine_hazard_ratio` |
| `predict.bartMachineCausal` | `WrapperModel.CausalEffects` | `WrapperModel.CausalEffects` | `predict, cate` |
| `predict.bartMachineSurvival` | `WrapperModel.EventCurves` | `WrapperModel.EventCurves` | `bartmachine_curves` |
| `predict.bartMachineRecurrent` | `WrapperModel.Recurrent` | `WrapperModel.Recurrent` | `predict`, `bartmachine_records` |
| `predict.bartMachineHurdle` | `WrapperModel.Hurdle` | `WrapperModel.Hurdle` | `predict` |
| `bart_machine_bcf` | `BcfModel.Fit` | `FitBCF` | `bartmachine_bcf` |
| `bcf_effects` | `BcfModel.CausalEffects` | `BCFModel.Effects` | `predict, cate` |
| `bart_machine_save` | `BartModel.Save`, `BartModel.ToBytes` | `Model.Save`, `Model.MarshalBinary` | `bartmachine_save` |
| `bart_machine_load` | `Bart.Load`, `Bart.FromBytes` | `LoadAny`, `UnmarshalAny` | `bartmachine_use` |
| `bart_machine_export` | `BartModel.Save`, `BartModel.ToBytes` | `Model.Save`, `Model.MarshalBinary` | `bartmachine_save` |
| `bart_machine_import` | `Bart.Load`, `Bart.FromBytes` | `LoadAny`, `UnmarshalAny` | `bartmachine_use` |
| `print.bartMachine` | `BartModel.Summary` | `Model.Summary` | `bartmachine` |
| `print.bartMachine_convergence` | `ConvergenceDiagnostics.Text` | `ConvergenceDiagnostics.Text` | `bartmachine_convergence` |
| `print.bartMachineCausal` | `WrapperModel.SummaryText` | `WrapperModel.SummaryText` | `bartmachine_causal` |
| `summary.bartMachineCausal` | `WrapperModel.SummaryText` | `WrapperModel.SummaryText` | `bartmachine_causal` |
| `print.bartMachineSurvival` | `WrapperModel.SummaryText` | `WrapperModel.SummaryText` | `bartmachine_survival` |
| `print.bartMachineHurdle` | `WrapperModel.SummaryText` | `WrapperModel.SummaryText` | `bartmachine_hurdle` |
| `print.bartMachineBCF` | `BcfModel.SummaryText` | `BCFModel.SummaryText` | `bartmachine_bcf` |
| `options(bartMachine.verbose)` | `verbose` (option) | `Verbose` (option) | `bartmachine, verbose` |
| `set_bart_machine_num_cores` | `numThreads` (option) | `NumThreads` (option) | `bartmachine, threads` |
| `pd_plot (multiclass)` | `MulticlassModel.PartialDependence` | `MulticlassModel.PartialDependence` | `bartmachine_pd (multiclass)` |
| `investigate_var_importance (multiclass)` | `MulticlassModel.VariableImportance` | `MulticlassModel.VarImportance` | `bartmachine_importance (multiclass)` |
| `cov_importance_test (multiclass)` | `MulticlassModel.PermutationTest` | `PermuteColumnsMulticlass` | `bartmachine_permtest (multiclass)` |
| `calc_credible_intervals (multiclass)` | `MulticlassModel.CredibleIntervals` | `MulticlassModel.CredibleIntervals` | `predict, credible (multiclass)` |
| `bart_machine_get_posterior (multiclass)` | `MulticlassModel.ProbabilityDraws` | `MulticlassModel.ProbabilityDraws` | `predict, draws (multiclass)` |
| `bart_predict_for_test_data (multiclass)` | `MulticlassModel.Errors` | `MulticlassModel.Errors` | `bartmachine_errors (multiclass)` |
| `predict.bartMachineCausal (draws)` | `WrapperModel.CausalEffects` | `WrapperModel.CausalEffects` | `predict, draws` |
| `predict.bartMachineHurdle (draws)` | `WrapperModel.Hurdle` | `WrapperModel.Hurdle` | `predict, draws` |
| `bcf_effects (draws of a bcf)` | `BcfModel.CausalEffects` | `BCFModel.Effects` | `predict, draws` |
| `tidy.bartMachineCausal (bcf)` | `BcfModel.Tidy` | `BCFModel.Tidy` | `bartmachine_summary (bcf)` |
| `augment.bartMachineCausal (bcf)` | `BcfModel.Augment` | `BCFModel.Augment` | `bartmachine_bcf, generate` |
| `plot_y_vs_yhat (additions to the sampler)` | `Plots.YVsYhat` | `PlotYVsYHat` | `bartmachine_graph yvsyhat (extended)` |
| `check_assumption_error_normality (additions to the sampler)` | `ExtendedModel.CheckAssumptionErrorNormality` | `ExtendedModel.CheckAssumptionErrorNormality` | `bartmachine_check normality (extended)` |
| `get_projection_weights (more than 800 rows)` | `BartModel.ProjectionWeights` | `Model.ProjectionWeights` | `bartmachine_weights using` |
| `extract_raw_node_data (more than 800 nodes)` | `BartModel.NodeTable` | `Model.NodeTable` | `bartmachine_nodes using` |
| `calc_prediction_intervals (num_draws_per_row)` | `numDrawsPerRow` (option) | `Model.SimulatedPredictionIntervals` | `predict, drawsperrow` |
<!-- end of names -->

## For agents without a language

The MCP servers (`mcp/README.md`) give assistants that don't write code fits, predictions with intervals, causal, survival and hurdle models, tests and
diagnostics as tools. There are three, with the same tools and model files: in R, with the R package (`Rscript -e "bartMachine::mcp_serve()"`), in Python
(`uvx bartmachine-mcp`) and in JavaScript (`npx -y bartmachine-mcp`), the last two once they are published. What each server offers is in `mcp/README.md`.
