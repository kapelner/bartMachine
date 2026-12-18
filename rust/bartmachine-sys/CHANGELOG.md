# Changes

## Unreleased

The engine under development for bartMachine 2.3.0 (with its model file, `bart_model_file.cpp`, and `cpp/bart_wrapper_models.cpp`), and the declarations of the new
functions of `bart.h`: `bart_save_version`, `bart_serialize_version`, `bart_fit_causal`, `bart_fit_events`, `bart_fit_recurrent`, `bart_fit_hurdle`,
`bart_wrapper_options` with its default, `bart_wrapper_*`, `bart_kind_of`, `bart_kind_of_file`, `bart_kind_name`, `bart_results_*`, and those of multiclass classification (`bart_multiclass_options`, `bart_fit_multiclass`, `bart_multiclass_*`).
`tests/layout.rs` checks them and the layout of `bart_wrapper_options` against the header.

## 0.1.0

The first version: models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package, progress
functions and a flag to stop long calls. Made for the engine of bartMachine 2.2.0.
