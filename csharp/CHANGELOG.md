# Changelog

The versions of this package are its own; `Bart.EngineVersion` gives that of the engine it runs.

## Unreleased

With the engine of bartMachine 2.3.0.

- The engine's new defaults (sparse prior on, `SampleK` drawn for classification only) come from the engine: `BartOptions.SampleK` is now a
  `bool?`, null for that default.
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`FitCausal`, `FitSurvival`, `FitCompetingRisks`,
  `FitRecurrent`, `FitHurdle`, `FitAsync`), with every option of `BartOptions` and the new `WrapperOptions`, progress and cancellation;
  summaries, the results of fitting, causal effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events
  of new subjects, hurdle predictions, all as `NamedArrays` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `ProbitIndependent`, the default, `Sequential` and `Probit`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.Errors`; save and load with the class labels. `Response.Classes` takes
  three or more classes (`AllClasses`), and `Bart.Fit` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.Load` and `Bart.FromBytes` read a model file of any kind and return an `ISavedModel` (`BartModel`, `WrapperModel` or `MulticlassModel`); `Bart.KindOf`,
  `Bart.KindName` and `ModelKind` tell the kind.
- `BartModel.Save` and `ToBytes` write version 2 of the model file (compact trees); `Save(path, version)` and `ToBytes(version)` also write
  version 1, the layout of 2.2. Files of version 1 still load.

## 0.1.0 (not released)

The first version, with the engine of bartMachine 2.2.0.

- `BartModel`: regression and classification with every option of the engine, `Fit` and `FitAsync` with `IProgress<double>` and
  `CancellationToken`, predictions, posterior draws, credible and prediction intervals, partial dependence, draws of sigma^2, split and
  interaction counts, inclusion proportions, convergence diagnostics, the shapes of the trees and the record of the sampler.
- `BartData`: numbers and factors with names and missing values.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG files, RGBA pixels (`BartImage`) and JSON.
- Models are saved in the engine's format, which the packages for all languages read.
- `Grid.Concat` (grids whose points are not all combinations, such as R's pairs of nu and q, in one cross-validation).
- The vignette (`docs/vignette.md`): the counterpart of R's, with R's numbers.
