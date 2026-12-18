# Changelog

The versions of this package are its own; `Bart.engineVersion` gives that of the engine it runs.

## Unreleased

With the engine of bartMachine 2.3.0.

- The engine's new defaults (sparse prior on, `sampleK` drawn for classification only) come from the engine: `BartOptions.sampleK` is now
  `Bool?`, `nil` for that default.
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`fitCausal`, `fitSurvival`, `fitCompetingRisks`,
  `fitRecurrent`, `fitHurdle`), with every option of `BartOptions` and the new `WrapperOptions`, progress and `StopFlag`; summaries, the
  results of fitting, causal effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events of new subjects,
  hurdle predictions, all as `Results` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `probitIndependent`, the default, `sequential` and `probit`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.errors`; save and load with the class labels. `Response.classes` takes
  three or more classes (`allClasses`), and `Bart.fit` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.load(contentsOf:)` and `Bart.load(serialized:)` read a model file of any kind and return a `SavedModel` (`.bart`, `.wrapper` or
  `.multiclass`); `Bart.kind(of:)` and `ModelKind` tell the kind.
- `BartModel.write(to:)` and `serialized()` write version 2 of the model file (compact trees); their new argument `version` also writes
  version 1, the layout of 2.2. Files of version 1 still load.

## 0.1.0 (not released)

The first version, with the engine of bartMachine 2.2.0.

- `BartModel`: regression and classification with every option of the engine, `fit` and `fitAsync` (which honours the cancellation of its
  task), predictions, posterior draws, credible and prediction intervals, partial dependence, draws of sigma^2, split and interaction counts,
  inclusion proportions, convergence diagnostics, the shapes of the trees and the record of the sampler.
- `DataTable`: numbers and factors with names and missing values.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG data, RGBA pixels (`BartImage`, with `cgImage` on Apple platforms) and JSON.
- Models are saved in the engine's format, which the packages for all languages read.
- `Grid.concat` (grids whose points are not all combinations, such as R's pairs of nu and q, in one cross-validation), `Matrix(rows:)`, and
  public initializers of `VariableImportance` and `Interactions`.
- The vignette (the DocC article `Vignette`, with `docs/theory.md`): the counterpart of R's, with R's numbers.
