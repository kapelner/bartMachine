# Changes

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: a 2.3.x package
holds the engine of 2.3 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, from any table of Tables.jl or a matrix; predictions,
posterior draws, credible and prediction intervals, partial dependence; what is in a model (sigma^2, split and interaction counts, tree shapes, the
record of the sampler, convergence); saving and loading in the engine's format; cross-validation, permutation tests, variable selection, replicate
models; the plots of the R package, as pictures and as recipes for Plots.jl; progress functions, Ctrl+C and a flag to stop long calls.

Also: `cross_validate` takes a grid as a vector of its points (named tuples), for settings that go together, such as R's pairs of `nu`
and `q`; and the page Vignette of the manual, the counterpart of R's vignette, whose numbers are compared with R's while it is built.

Added since the first draft:

- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent`
  and `fit_hurdle` (with `progress`, `stop` and Ctrl+C as for `fit`, every option of `bart_wrapper_options` as keywords, `default_wrapper_options()`);
  `BartWrapperModel` with `model_summary`, `fit_results`, `causal_effects`, `event_curves`, `hazard_ratio`, `recurrent_events` and
  `hurdle_predictions`, whose results are `NamedTuple`s of vectors and matrices by R's names; `bytes`, `write`, `read` (version 3 of the model file).
  Interaction groups may name the columns that these models add (`"time"`, `"treatment"`, ...).
- Multiclass classification: `fit(BartModel, X, y)` with more than two classes gives a `BartMulticlassModel`, as R's `bartMachine()`;
  `fit(BartMulticlassModel, X, y; method, class_order, reference_class, ...)` (`default_multiclass_options()`); `class_probabilities` (mean, or
  every draw), `credible_intervals`, `predict_classes`, `fit_results`, `classification_errors`, `covariances`, `class_order`, `reference_class`;
  the file holds the class labels.
- `load_model(path)` reads a model file of any kind; `kind_of(path or bytes)` and `kind(model)` name it.
- `bytes(model; version = 1)`: the layout of bartMachine 2.2. `bytes(model)` and `write` now give version 2 (the compact trees); files of version 1
  still load.
- The option `sample_k` is `nothing` by default: the engine's default, which now samples k for classification only. The other defaults are the
  engine's too (`sparse` is now on by default).
- `average_prediction(models, X)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the
  engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `replicates(X, y, num_models; ...)` and `fit_array(X, y, num_models = 10; ...)`: R's `bartMachineArr`, bit for bit (the engine's
  `bart_replicates`); the vignette's "averaging several models" now gives R's models.
- `summary_text(model; classes, prob_rule)`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`); the REPL shows
  it for a model (`show` with `MIME"text/plain"`), while `print` and `show(io, model)` stay one line; `num_rows(model)`. The vignette prints the
  summaries with it. Also for a `BartWrapperModel` (R's `print()` of causal, survival, competing risks, recurrent and hurdle models) and a
  `BartMulticlassModel`.
- Argument names follow R's 2.1.0 scheme: `conf_level` (was `coverage`, in every function and `default_wrapper_options()`),
  `num_draws_per_row`, `prob_rule` (`predict_classes`), `num_replicates` (`select_variables`, `replicate_inclusion`, `replicate_interactions` and
  its result), `holdout_share` (`rmse_by_num_trees`, whose result has `tree_counts`).
