# BartMachine.jl: model types for MLJ

## NEWS: Other
* The Julia package has model types for MLJ, `BartRegressor` and `BartClassifier` (two or more classes), with the package's options as
  hyperparameters and the same models as `bart_machine()`: predictive distributions, class probabilities, `feature_importances`, tuning,
  cross-validation and saving of machines.

## FINISHED: The other languages: what R does that they don't yet
- [x] **An MLJ interface for Julia** (`julia/src/mlj.jl`, model types in the package itself): `BartRegressor` and `BartClassifier`, for which
      the number of classes in the training rows decides between the models of two and of more classes, as in R. The hyperparameters come from
      `default_options()` and `default_multiclass_options()`; a test fails when an option is added there and is neither a hyperparameter nor left
      out by name, or when a document string states another default. A regression predicts the mixture of the normal distributions of all draws
      (Distributions.jl, in an extension, as MLJBase loads it), whose quantiles are `calc_prediction_intervals()`; `predict_mean` is
      `predict()`, with `==`. The new dependency is MLJModelInterface (1.10 or later). `using BartMachine` in a script takes about 0.7 s instead
      of 0.05 s, half of it Julia's REPL library, which MLJModelInterface loads and an interactive session has anyway.
      `julia/test/mlj.jl` (206 tests, with MLJTestInterface's) passes on Julia 1.13.5, and on 1.10.10 with MLJModelInterface 1.10.0; the
      manual has a page whose examples run. MLJModelRegistryTools finds both types and accepts their traits.
      Not covered: survival, causal, ordinal and the other kinds, and `response_transform`.

## ROADMAP
- Remove "An MLJ interface for Julia: its model types must live in the package itself, not in an extension."
- New item (after the package is in General): BartMachine in MLJ's model registry, by the steps in `foreign_language_releases/julia.md`.
