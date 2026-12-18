# Changelog

The versions of this package are its own; `Bart.engineVersion()` gives that of the engine it runs.

## Unreleased

With the engine of bartMachine 2.3.0.

- The engine's new defaults (sparse prior on, `sampleK` drawn for classification only) come from the engine: `BartOptions.sampleK()` is
  now a `Boolean`, null for that default, and the builder's `sampleK(Boolean)` takes null for it.
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`fitCausal`, `fitSurvival`, `fitCompetingRisks`,
  `fitRecurrent`, `fitHurdle`), with every option of `BartOptions` and the new `WrapperOptions`; summaries, the results of fitting, causal
  effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events of new subjects, hurdle predictions, all as
  `Results` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `PROBIT_INDEPENDENT`, the default, `SEQUENTIAL` and `PROBIT`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.errors`; save and load with the class labels. `Response.classes` takes
  three or more classes, and `Bart.fit` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.load` and `Bart.fromBytes` read a model file of any kind and return a `SavedModel` (`BartModel`, `WrapperModel` or `MulticlassModel`); `Bart.kindOf`
  and `ModelKind` tell the kind.
- `BartModel.save` and `toBytes` write version 2 of the model file (compact trees); `save(file, version)` and `toBytes(version)` also write
  version 1, the layout of 2.2. Files of version 1 still load.

## 0.1.0 (not released)

The first version, with the engine of bartMachine 2.2.0.

- `BartModel`: regression and classification with every option of the engine, predictions, posterior draws, credible and prediction intervals,
  partial dependence, draws of sigma^2, split and interaction counts, inclusion proportions, convergence diagnostics, the shapes of the trees
  and the record of the sampler.
- `DataTable`: numbers and factors with names and missing values.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG files, `BufferedImage` and JSON.
- Models are saved in the engine's format, which the packages for all languages read.
- Calls stop when their thread is interrupted or their progress function asks for it.
- `Grid.concat` (grids whose points are not all combinations, such as R's pairs of nu and q, in one cross-validation) and `Matrix.of`.
- The vignette (`docs/vignette.md`): the counterpart of R's, with R's numbers.
