# MLJ

[MLJ](https://juliaml.ai) is Julia's toolbox for machine learning: one interface for evaluating, tuning, comparing and combining the models of many packages.
BartMachine has two model types for it: [`BartRegressor`](@ref), and [`BartClassifier`](@ref) for two or more classes. Their hyperparameters are the options of
[`default_options`](@ref), with the same names and defaults, and for the same data, options and seed their models are those of [`bart_machine`](@ref), bit for bit.

Every example on this page ran when the page was built.

MLJ and BartMachine both export `predict` and other names, so load the package with `import`. (Once the package is in MLJ's model registry,
`BartRegressor = @load BartRegressor pkg=BartMachine` does the same.)

```@example mlj
using MLJ
import BartMachine
using BartMachine: BartRegressor, BartClassifier
using Distributions: quantile, logpdf

part(i, by) = mod(i * by, 1)    # data without a random number generator, as in the guide
rows = 1:200
X = (
    x1 = part.(rows, 0.6180339887),
    x2 = part.(rows, 0.7548776662),
    x3 = part.(rows, 0.5698402910),
    region = categorical([["north", "south", "east"][i % 3 + 1] for i in rows]),
)
y = 10 .* X.x1 .* X.x2 .+ 20 .* (X.x3 .- 0.5) .^ 2 .+ 2 .* (X.region .== "south") .+ part.(rows, 0.3247179572)
schema(X)
```

Columns are `Continuous`, `Count`, `Multiclass` or `OrderedFactor` (whose order is not used), and any may have missing values with `use_missing_data = true`. Coerce columns of
texts: `coerce(X, Textual => Multiclass)`.

## A regression

```@example mlj
model = BartRegressor(num_trees = 30, num_chains = 2, seed = 1, num_threads = 1)
mach = machine(model, X, y)
fit!(mach, rows = 1:150, verbosity = 0)
X_new = selectrows(X, 151:153)
predict_mean(mach, X_new)     # the posterior means, exactly those of BartMachine.predict
```

`predict` gives the whole posterior predictive distribution of every row, the mixture of the normal distributions of the posterior draws:

```@example mlj
d = predict(mach, X_new)
quantile.(d, 0.05), quantile.(d, 0.95)
```

The model of the package is among the fitted parameters, for everything that MLJ has no word for, such as intervals:

```@example mlj
bart = fitted_params(mach).model
BartMachine.calc_credible_intervals(bart, X_new)       # of the mean response
```

```@example mlj
BartMachine.calc_prediction_intervals(bart, X_new; conf_level = 0.9)     # of a new response: the quantiles above
```

```@example mlj
report(mach).sigma, feature_importances(mach)
```

`report(mach).summary` has the numbers of R's `summary()`, such as `rhat` and the in-sample errors. Those at rows that were not used for training come from the model:

```@example mlj
s = BartMachine.summary_values(bart; new_data = selectrows(X, 151:200), new_y = y[151:200])
report(mach).summary.rhat, s.held_out_rmse, s.held_out_coverage     # the share within the 95% prediction intervals
```

## Cross-validation

```@example mlj
log_score(d, y) = mean(logpdf.(d, y))     # of the predictive distributions: higher is better
evaluate(model, X, y; resampling = CV(nfolds = 5), measures = [rms, log_score], operations = [predict_mean, predict], verbosity = 0)
```

`rms` compares the means; the log score judges the distributions, so also whether the uncertainty is right. Always give a measure for a regression: MLJ's own
measures of distributions (`log_loss`, its default here, `brier_loss`, ...) take a fixed list of kinds, such as `Normal`, which mixtures are not on. For classes all of MLJ's
measures work.

## Tuning

The number of trees and `k`, which says how strongly the leaves are shrunk, by a grid and cross-validation:

```@example mlj
tuned = TunedModel(
    model = model,
    tuning = Grid(),
    resampling = CV(nfolds = 3),
    range = [range(model, :num_trees, values = [10, 30]), range(model, :k, values = [1.0, 2.0, 3.0])],
    measure = rms,
)
tuned_mach = machine(tuned, X, y)
fit!(tuned_mach, verbosity = 0)
best = fitted_params(tuned_mach).best_model
best.num_trees, best.k
```

[`bart_machine_cv`](@ref) is the package's own search, as in R.

The engine has its own threads (`num_threads`, by default all of the machine). When MLJ runs models in parallel (`acceleration = CPUThreads()`), give them one thread each. Set
`num_chains` too: without it there is a chain per thread, so the model depends on their number.

## Classification

With three or more classes in the training rows the model is that of [`bart_machine_multiclass`](@ref).

```@example mlj
iris, species = @load_iris
classifier = machine(BartClassifier(num_trees = 20, num_chains = 2, seed = 1, num_threads = 1), iris, species)
fit!(classifier, verbosity = 0)
flowers = selectrows(iris, [1, 71, 120])
predict(classifier, flowers)
```

```@example mlj
predict_mode(classifier, flowers)
```

For two classes the model is a [`BartModel`](@ref) of the probability of the last class in the order of the levels, which is MLJ's positive class.

## Saving

`MLJ.save` stores the model in the package's own file format, together with the levels of the classes. The training data are not saved.

```@example mlj
file = joinpath(mktempdir(), "classifier.jls")
MLJ.save(file, classifier)
predict_mode(machine(file), flowers)
```

## The model types

```@docs
BartRegressor
BartClassifier
```
