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
let model = try BartModel.fit(x, .numeric(y), options: options)
let mean = try model.predict(newData)
```

With a seed and a number of chains, results are the same for any number of threads and on every platform, and the same as those of
bartMachine's packages for other languages.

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
- ``Convergence``
- ``TrainingColumn``
- ``BartError``

### Models built on the fits, and three or more classes

- ``WrapperModel``
- ``WrapperOptions``
- ``MulticlassModel``
- ``MulticlassOptions``
- ``Results``
- ``NamedArray``
- ``SavedModel``
- ``ModelKind``

### Many models

- ``Bart``
- ``Grid``
- ``Folds``
- ``CrossValidation``
- ``PermutationTest``
- ``VariableSelection``
- ``VariableImportance``
- ``Interactions``

### Plots

- ``Plots``
- ``Figure``
- ``BartImage``
