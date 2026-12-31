# ``BartMachine``

Bayesian Additive Regression Trees for regression and classification, by the C++ engine of bartMachine.

## Overview

BART models a response as a sum of many small regression trees and gives draws from the posterior distribution of that sum: predictions with
intervals, with little tuning. Put the predictors into a ``DataTable``, fit a ``BartModel``, and ask it for predictions. ``Bart`` has what
builds many models (cross-validation, tests, variable selection), and ``Plots`` draws the figures of the R package.

```swift
var x = DataTable()
try x.append("age", numbers: age)
try x.append("region", factor: region)
var options = BartOptions()
options.numChains = 4
options.seed = 1
let model = try Bart.bartMachine(x, .numeric(y), options: options)
let mean = try model.predict(newData)
```

With a seed and a number of chains, results are the same for any number of threads and on every platform, and the same as those of
bartMachine's packages for other languages.

Every index the package takes or returns counts from 0, as Swift does: draws, trees, nodes (0 is the root), features, leaves, the folds of
cross-validation, the rows and chains of convergence diagnostics, and `record_time` of the person-time records of a ``WrapperModel`` (the position in
the grid `times` of its summary). The depth of a node is a count, 0 at the root. R's printed text of the
convergence diagnostics numbers rows from 1, as R does.

## Topics

### Start here

- <doc:Guide>
- <doc:Vignette>

### Data and settings

- ``DataTable``
- ``Response``
- ``ClassLabels``
- ``BartOptions``
- ``RunOptions``
- ``StopFlag``

### Models

- ``BartModel``
- ``Matrix``
- ``Intervals``
- ``CountType``
- ``PartialDependence``
- ``TestPredictions``
- ``Convergence``
- ``ConvergenceDiagnostics``
- ``TrainingColumn``
- ``AssumptionChecks``
- ``AssumptionTest``
- ``FittedModel``
- ``ModelCheck``
- ``CheckTable``
- ``Statistic``
- ``CheckPropensity``
- ``SummaryValues``
- ``Glance``
- ``FeatureUse``
- ``AverageEffect``
- ``UnitEffect``
- ``BartError``
- ``BartMachineBuild``
- ``BuildProgress``
- ``WatchedProgress``
- ``BuildDraws``
- ``BuildConvergence``

### Models built on the fits, and three or more classes

- ``WrapperModel``
- ``WrapperOptions``
- ``MulticlassModel``
- ``MulticlassOptions``
- ``MulticlassImportance``
- ``MulticlassPartialDependence``
- ``MulticlassTestPredictions``
- ``ExtendedModel``
- ``ExtendedOptions``
- ``QuantileTestPredictions``
- ``QuantileErrors``
- ``BcfModel``
- ``BcfOptions``
- ``Results``
- ``NamedArray``
- ``SavedModel``
- ``ModelKind``

### Many models

- ``Bart``
- ``Grid``
- ``CrossValidation``
- ``ConfusionMatrix``
- ``CvOptions``
- ``CvFit``
- ``PermutationTest``
- ``VariableSelection``
- ``VariableSelectionCv``
- ``SelectionRule``
- ``VariableImportance``
- ``Interactions``

### Plots

- ``Plots``
- ``Figure``
- ``ConvergencePlots``
- ``BartImage``
