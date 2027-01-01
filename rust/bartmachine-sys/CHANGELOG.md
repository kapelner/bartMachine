# Changes

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: a 2.4.x package
holds the engine of 2.4 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package, progress
functions and a flag to stop long calls.

Added since the first draft:

The engine under development for bartMachine 2.3.0 (with its model file, `bart_model_file.cpp`, and `cpp/bart_wrapper_models.cpp`), and the declarations of the new
functions of `bart.h`: `bart_save_version`, `bart_serialize_version`, `bart_fit_causal`, `bart_fit_events`, `bart_fit_recurrent`, `bart_fit_hurdle`,
`bart_wrapper_options` with its default, `bart_wrapper_*`, `bart_kind_of`, `bart_kind_of_file`, `bart_kind_name`, `bart_results_*`, and those of multiclass classification (`bart_multiclass_options`, `bart_fit_multiclass`, `bart_multiclass_*`).
`tests/layout.rs` checks them and the layout of `bart_wrapper_options` against the header.
- `bart_fit_count`, `bart_wrapper_count`, `BART_KIND_COUNT`, `BART_KIND_MULTICLASS_LOGIT`, `BART_MULTICLASS_LOGIT`, and the members of `bart_wrapper_options` for counts.
- Names as in `bart.h`, which follows R's 2.1.0 scheme: `bart_wrapper_options::conf_level` (was `coverage`), and the parameters
  `conf_level`, `num_draws_per_row`, `num_replicates`, `tree_counts`, `num_tree_counts` and `holdout_share`.
- The functions for models that are built in the background: `bart_fit_start` and the other 14 that end in `_start`, `bart_build_kind`, `bart_build_model` and its relatives for the other kinds of
  models, `bart_build_stats`, `bart_build_progress`, `bart_build_progress_convergence`, `bart_build_progress_draws` with the plot `bart_plot_build`, and the rest of `bart_build_*`.
