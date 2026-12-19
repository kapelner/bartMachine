# Changes

## Unreleased

- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `fit_causal/4`, `fit_survival/4`, `fit_competing_risks/4`,
  `fit_recurrent/4` and `fit_hurdle/3` (on dirty CPU schedulers, with `progress` and `stop`, and every option of `bart_wrapper_options` in the same
  map, `default_wrapper_options/0`); `wrapper_info/1`, `summary/1`, `fit_results/1`, `causal_effects/3`, `event_curves/3`, `hazard_ratio/4`,
  `recurrent_events/5` and `hurdle_predictions/3`, whose results are maps by R's names; saving and loading with `save/2`, `to_binary/1`
  (version 3 of the model file). Interaction groups may name the columns that these models add (`time`, `treatment`, ...).
- Multiclass classification: `fit/3` with more than two classes gives a multiclass model, as R's `bartMachine()`; `fit_multiclass/3` with the options
  of `default_multiclass_options/0`; `multiclass_info/1`, `class_probabilities/3` (mean and draws), `class_credible_intervals/3`,
  `predict_multiclass/2`, `multiclass_fit_results/1`, `multiclass_errors/3`, `multiclass_covariances/1`; the file holds the class labels.
- `load_any/1`, `from_binary_any/1`, `kind_of/1` and `kind/1`: model files of any kind.
- `to_binary/2` and `save/3`: version 1 (the layout of 2.2) or 2 of the model file. `save/2` now writes version 2 (the compact trees); files of version 1
  still load.
- The option `sample_k` is `undefined` by default: the engine's default, which now samples k for classification only. The other defaults are the
  engine's too (`sparse` is now on by default).
- `average_prediction/2,3`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the engine's
  `bart_average_prediction`, on a dirty CPU scheduler); the vignette's "averaging several models" uses it.
- `replicates/4` and `fit_array/3,4`: R's `bartMachineArr`, bit for bit (the engine's `bart_replicates`, on a dirty CPU scheduler); the vignette's
  "averaging several models" now gives R's models.

## 0.1.0

The first version: models for regression and classification with every option of the engine; predictions, posterior draws, credible and prediction
intervals, partial dependence; what is in a model; saving and loading in the engine's format; cross-validation, permutation tests, variable
selection, replicate models; the plots of the R package as pixels and PNG files; progress messages, and flags that stop long calls. Made for the
engine of bartMachine 2.2.0.

Also: `cross_validate/3` takes a grid as a list of its points (`[#{nu => 3, q => 0.9}, ...]`), for settings that go together, such as R's pairs of
`nu` and `q`; and the guide `guides/vignette.md`, the counterpart of R's vignette, whose code is the test `bartmachine_vignette_tests`.
