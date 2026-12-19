# Changes

## Unreleased

- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `FitCausal`, `FitSurvival`, `FitCompetingRisks`, `FitRecurrent`
  and `FitHurdle`, with contexts and progress functions as for `Fit` and every option of `bart_wrapper_options` in `WrapperOptions`
  (`DefaultWrapperOptions`); `WrapperModel` with `Summary`, `FitResults`, `CausalEffects`, `EventCurves`, `HazardRatio`, `Recurrent` and `Hurdle`,
  whose results are `Results` (named arrays by R's names), saving and loading (version 3 of the model file), and `Close`. Interaction groups may
  name the columns that these models add (`"time"`, `"treatment"`, ...).
- `LoadAny` and `UnmarshalAny` read a model file of any kind (a `*Model` or a `*WrapperModel`); `KindOf`, `KindOfFile`, `Kind`, and
  `Model.Kind`.
- `Model.SaveVersion` and `Model.MarshalBinaryVersion`: version 1 (the layout of 2.2) or 2 of the model file. `Save` now writes version 2 (the
  compact trees of the engine of 2.3.0); files of version 1 still load.
- Multiclass classification: `FitMulticlass` with `MulticlassOptions` (`DefaultMulticlassOptions`), `FitClasses` (two labels: a `*Model`, more: a
  `*MulticlassModel`, as R's `bartMachine()`), `MulticlassModel` with probabilities, their draws, credible intervals, class predictions, fit results,
  errors, covariances, class order and reference class, saving and loading with the class labels; `LoadAny` reads kinds 20-22.
- `Options.SampleK` is a `*bool`: nil is the engine's default, which now samples k for classification only (`Bool(true)` sets it); the other defaults
  are the engine's too (`sparse` is now on by default).
- The engine as `vendor_engine.py` copies it now includes its model file (`bart_model_file.cpp`) and `cpp/bart_wrapper_models.cpp`.
- `AveragePrediction(ctx, models, x)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the
  engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `Replicates` and `FitArray`: R's `bartMachineArr`, bit for bit (the engine's `bart_replicates`); the vignette's "averaging several models" now gives
  R's models.

## 0.1.0

The first version: models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package as
images, contexts and progress functions. Made for the engine of bartMachine 2.2.0.

Also: the vignette `docs/vignette.md`, the counterpart of R's, whose code is the test `vignette_test.go` (build tag `vignette`); the
engine is compiled a file per source (`vendor_engine.py`), as two of its sources now have functions of the same name.
