# Guide

Every example on this page ran when the page was built: the output is what the code gives. With a `seed` and `num_chains` it is the same on every
machine.

## The data

200 rows made without a random number generator: multiples of irrational numbers, of which only the part after the point is kept. The response
depends on `x1` and `x2` together, on `x3` in a curve and on the region; `x4` has no effect.

```@example guide
using BartMachine

part(i, by) = mod(i * by, 1)
rows = 1:200
X = (
    x1 = part.(rows, 0.6180339887),
    x2 = part.(rows, 0.7548776662),
    x3 = part.(rows, 0.5698402910),
    x4 = part.(rows, 0.4142135623),
    region = [["north", "south", "east"][i % 3 + 1] for i in rows],
)
noise = 0.6 .* (part.(rows, 0.3247179572) .+ part.(rows, 0.2207440846) .+ part.(rows, 0.8191725134) .- 1.5)
y = 10 .* X.x1 .* X.x2 .+ 20 .* (X.x3 .- 0.5) .* (X.x3 .- 0.5) .+ ifelse.(X.region .== "south", 2.0, 0.0) .+ noise
y[1:3]
```

`X` is a `NamedTuple` of vectors here. Any table of Tables.jl will do, such as a `DataFrame`, and so will a matrix, whose columns are then called `x1`,
`x2`, .... Columns of real numbers are numbers; all others (strings, symbols, categorical values) are factors, whose levels are sorted by their bytes.
`missing` and `NaN` are missing values.

## A regression

```@example guide
options = (num_chains = 4, seed = 1, num_threads = 1)
model = bart_machine(X, y; options...)
```

The model is for regression because `y` is numbers. How well does it fit the data that it has seen?

```@example guide
fitted = predict(model, X)
rmse(prediction, y) = regression_errors(y, prediction).rmse   # as R's summary computes it
rmse(fitted, y)
```

Predictions at two new rows, with intervals. New data are matched to the training data by the names of the columns.

```@example guide
X_new = (x1 = [0.5, 0.9], x2 = [0.5, 0.9], x3 = [0.5, 0.1], x4 = [0.5, 0.5], region = ["south", "east"])
predict(model, X_new)
```

```@example guide
calc_credible_intervals(model, X_new)       # where the mean response is, with 95% posterior probability
```

```@example guide
calc_prediction_intervals(model, X_new)     # where a new response will be: wider, as it has the noise too
```

Any other question is answered by the draws. Is the mean of row 1 above that of row 2?

```@example guide
draws = bart_machine_get_posterior(model, X_new)        # a row per row of the data, a column per draw
size(draws), count(draws[1, :] .> draws[2, :]) / size(draws, 2)
```

The standard deviation of the noise, which is 0.3 in these data:

```@example guide
sqrt(engine_mean(get_sigsqs(model)))   # the mean as R computes it
```

### Has the sampler converged?

The draws are only as good as the chains that made them. `convergence` compares the chains with each other:

```@example guide
convergence(model)
```

This is the R-hat of sigma^2, which moves slowly in BART: values well above 1.01 are common, and are no reason by themselves for a longer burn-in, which can predict better or worse. `summary(model)`
gives that of f(x), and with `new_data` and `new_y` the error on held-out data, which is what to compare settings by. A longer burn-in and thinning do bring R-hat down:

```@example guide
longer = bart_machine(X, y; options..., num_burn_in = 3000, thin = 5)
convergence(longer)
```

```@example guide
predict(longer, X_new)
```

These data have very little noise, which makes the chains of sigma^2 slow: R-hat stays above the usual limit of 1.05 with the default burn-in of
250 iterations and also with 3000 and thinning, where these few seeded chains happen to agree even less. The predictions moved little, as is common: predictions settle long before sigma^2 does. Look at R-hat
before trusting intervals; `plot_convergence_diagnostics(model).sigsqs` draws the chains.

[`bart_machine_convergence_diagnostics`](@ref) is R's `bart_machine_convergence_diagnostics()`: R-hat, the effective sample sizes and Geweke's z-scores of
sigma^2, of the number of leaves and of f(x) at rows of the training data, numbers equal to R's. A model does not keep its training data, so they are
given again; the REPL shows R's `print()` of the diagnostics:

```@example guide
diagnostics = bart_machine_convergence_diagnostics(model, X; num_rows = 20)
```

```@example guide
diagnostics.results.rhat[1:3]    # sigma^2, the number of leaves, the first row
```

### Are the predictions right?

The functions of R's bartMachine that check a fitted model have R's names, numbers and texts. They predict each fold of the training data by models of the others, so they take the
training data again; with `new_data` and `new_y`, rows that the model has not seen, they need no folds.

```@example guide
calibration = check_calibration(model, X; seed = 1)
```

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

Small p-values say that the responses are not spread as the predictive distributions say. The result is a [`BartCheck`](@ref): its tables are properties, and its plot is `calibration.figure`.

```@example guide
calibration.table.p_value
```

[`check_posterior_predictive`](@ref) compares statistics of the responses, also functions of your own, with those of simulated responses; [`check_systematic_error_regions`](@ref) looks for regions in which
the model errs in one direction; [`check_extrapolation`](@ref) says which new rows are unlike the training data; [`log_predictive_density`](@ref) compares models. Of survival models there is
[`check_survival_predictions`](@ref), of causal effects [`check_causal_assumptions`](@ref).

```@example guide
check_extrapolation(model, X, X_new).table.flagged
```

## Classification

A response that is not numbers has classes, of which there must be two. The model predicts the probability of one of them: by default of the second
when their texts are sorted, here of the one that is asked for.

```@example guide
labels = [v > 6 ? "high" : "low" for v in y]
classifier = bart_machine(X, labels; target = "high", options...)
class_names(classifier), predict(classifier, X_new)
```

```@example guide
predict_class(classifier, X_new), calc_credible_intervals(classifier, X_new)
```

```@example guide
# the confusion matrix as R's summary computes it: 1 for the class whose probability the model predicts
c = classification_errors(Float64.(labels .== "high"), predict(classifier, X)).counts
c[1, 1] + c[2, 2]     # of 200
```

[`bart_predict_for_test_data`](@ref) does both in one call for data that the model has not seen: it returns the predictions with their errors.

## Missing values

Missing values need no imputation. With `use_missing_data` the trees send them to the left or the right of a split, whichever fits; with
`missing_indicators` they can also split on whether a value is missing.

```@example guide
x3 = Vector{Union{Missing, Float64}}(X.x3)
x3[1:10:200] .= missing
X_holes = (x1 = X.x1, x2 = X.x2, x3 = x3, region = X.region)
try
    bart_machine(X_holes, y; options...)
catch e
    e
end
```

```@example guide
tolerant = bart_machine(X_holes, y; options..., use_missing_data = true, missing_indicators = true)
feature_names(tolerant)
```

```@example guide
predict(tolerant, (x1 = [0.5], x2 = [0.5], x3 = [missing], region = [missing]))
```

A level of a factor that the training data did not have is not a missing value: it is none of the known levels.

## Which variables matter

```@example guide
get_var_props_over_chain(model)           # the share of every feature among the splits of the trees
```

In how many trees is one feature split on below another? `x1` and `x2` interact, `x1` and `x4` hardly:

```@example guide
pairs = interaction_counts(model)
pairs[1, 2], pairs[1, 4]
```

A test: does the model fit worse when a column is permuted? With 19 permutations the smallest p-value is 1 / 20.

```@example guide
small = (; options..., num_trees = 20, num_samples = 200)
test_x3 = cov_importance_test(X, y; covariates = ["x3"], num_permutations = 19, small...)
test_x4 = cov_importance_test(X, y; covariates = ["x4"], num_permutations = 19, small...)
test_x3.fit, test_x3.p_value, test_x4.p_value
```

Variable selection: which features are used more often than in models of a permuted response?

```@example guide
selected = var_selection_by_permute(X, y; num_replicates = 5, num_permutations = 39, options..., num_samples = 200)
selected.local_names, selected.global_se, selected.global_max
```

The three rules differ in how strict they are: `local_names` compares each feature with its own permuted shares, `global_max` with the largest
permuted share of any feature, `global_se` lies between. Here all three take the three features that matter, `x1`, `x2` and `x3`. The models of
the selection always have uniform split probabilities, whatever `sparse` says: the sparse prior (on by default since bartMachine 2.3.0) piles the
splits of every model, those of permuted responses included, onto a few features, which raised the cutoffs until nothing was taken. `investigate_var_importance` and `interaction_investigator` repeat the counts over several models, to
see how stable they are.

A permutation test can stop early, as R's `stop_alpha` lets it: once so many permuted models fit at least as well as the model that its p-value must
be above `stop_alpha`, further permutations cannot change the verdict. `x4` does not matter, so the test stops after a few permutations:

```@example guide
test_x4 = cov_importance_test(X, y; covariates = ["x4"], num_permutations = 19, stop_alpha = 0.2, small...)
length(test_x4.permuted_fits), test_x4.p_value
```

[`linearity_test`](@ref) is R's `linearity_test()`: the test of all columns for a model of the residuals of a linear model ([`ols_residuals`](@ref)),
whose fit is better than that of its null draws if the response is not linear in the data, as here. The null draws are sign flips of the
residuals (each scaled by its leverage), not permutations, so heteroskedastic noise does not make a linear response look non-linear:

```@example guide
linearity_test(X, y; num_permutations = 19, small...).p_value
```

## The trees and their nodes

R's functions on the nodes of the trees take the training data again, as a model does not keep them. [`extract_raw_node_data`](@ref) is R's
`extract_raw_node_data()`, a row per node of every tree of a posterior sample:

```@example guide
nodes = extract_raw_node_data(model, X; g = 1)
keys(nodes)
```

```@example guide
leaves_of_sample = nodes.is_leaf .== 1
count(leaves_of_sample), sum(nodes.num_records[leaves_of_sample])   # each training row is in a leaf of every tree
```

[`get_projection_weights`](@ref) is R's `get_projection_weights()`: the weights that the training responses get in the prediction at a row, which add up
to 1; [`leaves`](@ref) gives the leaf of every row in every tree, and [`node_prediction_training_data_indices`](@ref) R's `node_prediction_training_data_indices()`:

```@example guide
weights = get_projection_weights(model, X, X_new)
size(weights), sum(weights[1, :])
```

[`dummify_data`](@ref) is R's `dummify_data()`, the features that the trees split on:

```@example guide
dummify_data(X).names
```

## Cross-validation

[`k_fold_cv`](@ref) predicts rows that the models have not seen, for every model of a grid, with the errors of R's `k_fold_cv()`:

```@example guide
cv = k_fold_cv(X, y; grid = (k = [2, 3], num_trees = [20, 50]), k_folds = 5, options..., num_samples = 200)
[(point..., rmse = cv.rmse[j]) for (j, point) in enumerate(cv.points)]
```

```@example guide
cv.points[cv.best]
```

Out of sample the error is about 0.5, against 0.19 on the training data: always judge a model by rows it has not seen.

[`bart_machine_cv`](@ref) is R's `bartMachineCV()`: it tries settings in the same way and builds the model of all rows with the best one, a model like any
other. With `verbose = true` it prints R's lines:

```@example guide
tuned = bart_machine_cv(X, y; num_trees_cvs = [20, 50], k_cvs = [2, 3], nu_q_cvs = [(3, 0.9)], k_folds = 5, verbose = true, options..., num_samples = 200)
nothing # hide
```

`cv_stats` is a table (a named tuple of columns) of the settings by their errors, the chosen one first:

```@example guide
tuned.cv_stats
```

A grid grows quickly; `search = :random`, `:halving` or `:bayesopt` searches between the smallest and the largest values instead, with the work of
`search_budget` settings, and `cv_trials` lists its trials:

```@example guide
searched = bart_machine_cv(X, y; num_trees_cvs = [20, 50], k_cvs = [1, 5], search = :bayesopt, search_budget = 6, options..., num_samples = 200)
(k = searched.cv_trials.k, num_trees = searched.cv_trials.num_trees, oos_error = searched.cv_trials.oos_error)
```

[`var_selection_by_permute_cv`](@ref) chooses in this way among the three rules of [`var_selection_by_permute`](@ref) (R's `var_selection_by_permute_cv()`).

## Partial dependence

How does the prediction change with one feature, averaged over the others?

```@example guide
values = [0.1, 0.3, 0.5, 0.7, 0.9]
dependence = pd_plot(model, X, "x3", values).averages      # a row per value, a column per draw
[(x3 = v, mean = engine_mean(dependence[i, :]), lower = sort(dependence[i, :])[25], upper = sort(dependence[i, :])[975]) for (i, v) in enumerate(values)]
```

`pd_plot(model, X, "x3", values).figure` draws it, as R's `pd_plot()`. The curve is the parabola `20 (x3 - 0.5)^2` that the data were made with, found without being told its shape.

## Saving, and sharing with other languages

```@example guide
path = joinpath(mktempdir(), "guide.bart")
bart_machine_save(model, path)
loaded = bart_machine_load(path)
predict(loaded, X) == fitted, training_columns(loaded)
```

`write(path, model)` and `read(path, BartModel)` do the same. The file is the engine's own format, which the packages for every language read (R: `bart_machine_load()`): a model built in Julia predicts the same
in Python or Rust. `bytes(model)` and `BartModel(bytes)` do the same in memory. The file has the names of the two classes
of a classification model, as texts. Two things are not in it:

- the training data;
- the record of the sampler, which the figures `sigsqs` and `mh_acceptance` of `plot_convergence_diagnostics` need.

`bytes(model)` and `write` give version 2 of the model file (compact trees), or for a classification version 3, which holds the names of the classes. For a program that reads only the files of bartMachine 2.2,
write version 1: `write(path, bytes(model; version = 1))`. It has no names of classes: after reading, give them with `set_classes!(model, other, target)`. All are read. `bart_machine_load(path)` reads a file of any kind, regression and
classification as well as the models of the next section, and `kind_of(path)` says which it holds.

## Causal effects, survival and hurdle models

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
`bart_machine_hurdle()` and `bart_machine_count()` are built from the same forests: [`bart_machine_causal`](@ref), [`bart_machine_survival`](@ref), [`bart_machine_competing_risks`](@ref),
[`bart_machine_recurrent`](@ref), [`bart_machine_hurdle`](@ref) and [`bart_machine_count`](@ref). Each takes the covariates as a table, its responses, the options of [`default_options`](@ref)
for every forest it builds and those of [`default_wrapper_options`](@ref) for what is its own. Results are `NamedTuple`s of vectors and
matrices, by R's names.

Causal effects of a treatment that adds 2 to the response; the summary holds R's estimates (ATE, ATT, ATC by mean, sd, lower, upper):

```@example guide
treatment = X.x4 .> 0.5
causal = bart_machine_causal(X, treatment, y .+ 2 .* treatment; seed = 1, num_chains = 2, num_threads = 1)
round.(summary_values(causal).estimates; digits = 2)
```

```@example guide
effects = predict(causal, (x1 = [0.2, 0.8], x2 = [0.5, 0.5], x3 = [0.5, 0.5], x4 = [0.5, 0.5], region = ["south", "south"]))
round.(effects.cate_mean; digits = 2), size(effects.cate_draws)
```

Survival, with a hazard that grows with `x1`, on a grid of 8 times; the curves have a column per new row:

```@example guide
time = -log.(1 .- part.(rows, 0.3247179572)) ./ exp.(2 .* X.x1) .+ 0.01
event = Int.(part.(rows, 0.2207440846) .< 0.8)
survival = bart_machine_survival(X, time, event; num_time_points = 8, seed = 1, num_chains = 2, num_threads = 1)
new = (x1 = [0.1, 0.9], x2 = [0.5, 0.5], x3 = [0.5, 0.5], x4 = [0.5, 0.5], region = ["south", "south"])
curves = predict(survival, new)
round.(curves.survival_mean; digits = 2)
```

```@example guide
round.(curves.rmst_mean; digits = 2), round.(curves.median_estimate; digits = 2)
```

A hurdle model of a response with many zeros, saved and read back:

```@example guide
spend = ifelse.(X.x1 .< 0.4, 0.0, exp.(X.x2 .+ 0.5))
hurdle = bart_machine_hurdle(X, spend; seed = 1, num_chains = 2, num_threads = 1)
path = joinpath(mktempdir(), "hurdle.bart")
bart_machine_save(hurdle, path)
loaded = bart_machine_load(path)
kind(loaded), round.(predict(loaded, new).prob_zero; digits = 2)
```

Counts with log-linear BART (Murray 2021), Poisson or, for counts that vary more, `family = :negative_binomial`: the model of the rate per unit of `exposure`, and
the prediction interval of a new count over an exposure of 10:

```@example guide
years = 1 .+ X.x3
claims = floor.(years .* exp.(2 .* X.x1))
counts = bart_machine_count(X, claims; exposure = years, seed = 1, num_chains = 2, num_threads = 1)
p = predict(counts, new; exposure = 10)
round.(p.mean; digits = 1), p.pi_lower, p.pi_upper
```

Competing risks take a cause 1, ..., C per event and 0 for censoring; recurrent events take the event times of every subject and the end of its
follow-up, `bart_machine_recurrent(X, event_times, end_time)`, and [`predict`](@ref) predicts for new subjects with their histories.
[`bart_machine_hazard_ratio`](@ref) compares two groups of rows. What only fitting gives (the effects at the training rows, the person-time records) is in
[`fit_results`](@ref) and not in the file. These models are saved as version 3 of the model file, which R's `bart_machine_save()` writes too and
`bart_machine_load()` reads.

## Three or more classes

A response of more than two classes gives a [`BartMulticlassModel`](@ref), as R's `bartMachine()` does; the method is the multinomial probit with
independent utilities unless `multiclass_method` says otherwise (see [`default_multiclass_options`](@ref)). The file holds the class labels.

```@example guide
level = [v < 3 ? "low" : v < 6 ? "middle" : "high" for v in y]
multi = bart_machine(X, level; seed = 1, num_chains = 2, num_threads = 1)
```

```@example guide
two = (x1 = [0.5, 0.9], x2 = [0.5, 0.9], x3 = [0.5, 0.1], x4 = [0.5, 0.5], region = ["south", "east"])
round.(predict(multi, two); digits = 2), predict_class(multi, two)
```

```@example guide
sequential = bart_machine_multiclass(X, level; multiclass_method = :sequential, class_order = ["low", "middle", "high"], seed = 1, num_chains = 2, num_threads = 1)
class_order(sequential), round(fit_results(sequential).misclassified[1]; digits = 3)
```

[`investigate_var_importance`](@ref) of such a model is the share of every feature in the splits of each forest, [`pd_plot`](@ref) gives the probability of
every class along a feature, and [`cov_importance_test`](@ref) takes a response of several classes too (its fits are Brier scores).

```@example guide
importance = investigate_var_importance(multi)
dependence = pd_plot(multi, X, "x1", [0.2, 0.5, 0.8])        # its averages: values × draws × classes
dependence.figure
```

## Speed, threads and stopping

- The chains run in parallel on the engine's own threads, `num_threads` of them: by default as many as the machine has, whatever `julia --threads`
  says. For the same model on every machine set `num_chains` too: without it there is a chain per thread.
- More chains than threads repeat the burn-in without being faster; fewer leave threads idle while the model is built.
- Several tasks may use a model at once.
- Ctrl+C ends a long call within about 0.1 seconds, with an `InterruptException`, when the call runs in the main task, as in the REPL. From another
  task, raise a flag:

```@example guide
flag = StopFlag()
request!(flag)
try
    bart_machine(X, y; options..., stop = flag)
catch e
    e
end
```

- A progress function gets the share of the work that is done, and ends the call by returning `false`:

```@example guide
shares = Float64[]
bart_machine(X, y; options..., progress = share -> (push!(shares, share); true))
length(shares), extrema(shares)
```

  Calls with a progress function run one at a time.
