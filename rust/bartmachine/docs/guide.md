A guide to the crate, from a first model to sharing models with other languages. Every block of code is a test of the crate, so the numbers in it
are what the code gives. They are the same on every machine, because the models have a seed and a number of chains.

# What BART is

Bayesian additive regression trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus noise. A prior
keeps each tree small, so that no single tree explains much, and a Markov chain Monte Carlo sampler draws sums of trees from their posterior
distribution. Each draw is a whole model. Their average is the prediction, and their spread says how uncertain it is: BART gives credible
intervals for the mean response and prediction intervals for new responses without further work, finds interactions and nonlinear effects by
itself, and needs little tuning. For two classes, the same sum of trees models the probability through a probit link.

This crate is a thin layer over the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine) (Kapelner and Bleich 2016):
everything is computed by the same code as in R, and a model with a seed is the same, bit for bit, in every language.

# Installing

```toml
[dependencies]
bartmachine = "2.4"
```

The build compiles the engine, which takes a minute or two and needs a C++17 compiler (GCC, Clang or MSVC) and nothing else. With OpenMP, which GCC has,
the engine uses several threads. To link a library that you built yourself instead, set `BARTMACHINE_LIBRARY` to its path.

# The data of this guide

[`data()`](crate::guide::data) makes 200 rows without a random number generator. The response depends on `x1` and `x2` together, on `x3` in a curve and on the region;
`x4` has no effect.

```
use bartmachine::{guide, Table};

let d = guide::data();
let table = Table::new()
    .numbers("x1", &d.x1)?
    .numbers("x2", &d.x2)?
    .numbers("x3", &d.x3)?
    .numbers("x4", &d.x4)?
    .factor("region", &d.region)?;
assert_eq!((table.num_rows(), table.num_columns()), (200, 5));
assert_eq!(format!("{:.4?}", &d.y[..3]), "[6.6817, 3.9375, 3.4946]");
# Ok::<(), bartmachine::Error>(())
```

A [`Table`](crate::Table) has columns of numbers, which are borrowed, and factors, whose levels are the different values in the order of their bytes.
`f64::NAN` and, for factors, `None` ([`Table::factor_with_missing`](crate::Table::factor_with_missing)) are missing values.

# A regression

```
use bartmachine::{guide, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;

let options = Options::new().num_chains(4).seed(1).num_threads(1);
let model = options.bart_machine(&table, &d.y)?;
assert_eq!(format!("{model:?}"), "Model { classification: false, num_trees: 50, num_samples: 1000, num_features: 7, .. }");
assert_eq!(model.feature_names(), ["x1", "x2", "x3", "x4", "region_east", "region_north", "region_south"]);

// how well it fits the data it has seen
let fitted = model.predict(&table)?;
let rmse = bartmachine::regression_errors(&d.y, &fitted)?.rmse; // as R's summary computes it
assert_eq!(format!("{rmse:.3}"), "0.161");

// two new rows
let new = Table::new()
    .numbers("x1", vec![0.5, 0.9])?
    .numbers("x2", vec![0.5, 0.9])?
    .numbers("x3", vec![0.5, 0.1])?
    .numbers("x4", vec![0.5, 0.5])?
    .factor("region", &["south", "east"])?;
assert_eq!(format!("{:.2?}", model.predict(&new)?), "[4.51, 11.25]");

// where the mean response is, with 95% posterior probability
let credible = model.calc_credible_intervals(&new, 0.95)?;
assert_eq!(format!("{:.2} to {:.2}", credible[0].lower, credible[0].upper), "3.96 to 5.10");
// where a new response will be, with 95% probability: wider, as it has the noise too
let future = model.calc_prediction_intervals(&new, 0.95, None)?;
assert_eq!(format!("{:.2} to {:.2}", future[0].lower, future[0].upper), "3.66 to 5.38");

// any other question is answered by the draws: is the mean of row 1 above that of row 2?
let draws = model.bart_machine_get_posterior(&new)?;
let above = (0..draws.num_columns()).filter(|&g| draws[(0, g)] > draws[(1, g)]).count();
assert_eq!((draws.num_rows(), draws.num_columns(), above), (2, 1000, 0));

// the standard deviation of the noise, which is 0.3 in these data
let sigsqs = model.get_sigsqs()?;
assert_eq!(format!("{:.2}", bartmachine::mean(&sigsqs).sqrt()), "0.32"); // the mean as R computes it
# Ok::<(), bartmachine::Error>(())
```

The model is for regression because the response is numbers. New data are matched to the training data by the names of the columns.

## Has the sampler converged?

The draws are only as good as the chains that made them. [`Model::convergence`](crate::Model::convergence) compares the chains with each other:

```
# use bartmachine::{guide, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
# let new = Table::new().numbers("x1", vec![0.5, 0.9])?.numbers("x2", vec![0.5, 0.9])?.numbers("x3", vec![0.5, 0.1])?.numbers("x4", vec![0.5, 0.5])?.factor("region", &["south", "east"])?;
let options = Options::new().num_chains(4).seed(1).num_threads(1);
let c = options.bart_machine(&table, &d.y)?.convergence()?;
assert_eq!(format!("R-hat {:.3}, effective sample sizes {:.0} and {:.0}", c.rhat, c.ess_bulk, c.ess_tail), "R-hat 1.080, effective sample sizes 33 and 424");

// This is the R-hat of sigma^2, which is often large in BART, and no reason by itself for a longer burn-in, which can predict better or worse:
// compare settings by their error on held-out data (`Model::summary_held_out`, `Options::k_fold_cv`). A longer burn-in with thinning:
let longer = options.clone().num_burn_in(3000).thin(5).bart_machine(&table, &d.y)?;
let c = longer.convergence()?;
assert_eq!(format!("R-hat {:.3}, effective sample sizes {:.0} and {:.0}", c.rhat, c.ess_bulk, c.ess_tail), "R-hat 1.199, effective sample sizes 15 and 81");
assert_eq!(format!("{:.2?}", longer.predict(&new)?), "[4.64, 11.26]");
# Ok::<(), bartmachine::Error>(())
```

These data have very little noise, which makes the chains of sigma^2 slow: R-hat stays above the usual limit of 1.05 with the default burn-in of
250 iterations and also with 3000 and thinning, where these few seeded chains happen to agree even less. The predictions moved little (4.51 to
4.64), as is common: predictions settle long before sigma^2 does.
Look at R-hat before trusting intervals. [`Model::plot_convergence_diagnostics`](crate::Model::plot_convergence_diagnostics) draws the chains.

[`Model::bart_machine_convergence_diagnostics`](crate::Model::bart_machine_convergence_diagnostics) is R's `bart_machine_convergence_diagnostics()`: R-hat, the effective
sample sizes and Geweke's z-scores of sigma^2, of the number of leaves and of f(x) at rows of the training data, numbers equal to R's. A model does
not keep its training data, so they are given again; `Display` is R's `print()` of the diagnostics:

```
use bartmachine::{guide, ConvergenceOptions, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let model = Options::new().num_chains(4).seed(1).num_threads(1).bart_machine(&table, &d.y)?;
let diagnostics = model.bart_machine_convergence_diagnostics(Some(&table), &ConvergenceOptions::new().num_rows(20))?;
let text = diagnostics.to_string();
assert!(text.starts_with("bartMachine convergence diagnostics"));
assert!(text.contains("f(x) at 20 training rows"));
// a row per quantity: sigma^2, the number of leaves, then the 20 rows
assert_eq!(diagnostics.results()["rhat"].values.len(), 22);
assert_eq!(diagnostics.converged(), Some(false));
# Ok::<(), bartmachine::Error>(())
```

# Classification

A response of two classes is made with [`Response`](crate::Response). The model predicts the probability of one class: by default of the
second in the order of their bytes, here of the one that is asked for.

```
use bartmachine::{guide, Options, Response, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
# let new = Table::new().numbers("x1", vec![0.5, 0.9])?.numbers("x2", vec![0.5, 0.9])?.numbers("x3", vec![0.5, 0.1])?.numbers("x4", vec![0.5, 0.5])?.factor("region", &["south", "east"])?;
let labels: Vec<&str> = d.y.iter().map(|&y| if y > 6.0 { "high" } else { "low" }).collect();

let options = Options::new().num_chains(4).seed(1).num_threads(1);
let model = options.bart_machine(&table, Response::target_class(&labels, "high")?)?;
assert_eq!(model.classes(), Some(["low", "high"]));
assert_eq!(format!("{:.3?}", model.predict(&new)?), "[0.034, 0.999]");
assert_eq!(model.predict_class(&new, 0.5)?, ["low", "high"]);

let credible = model.calc_credible_intervals(&new, 0.95)?;
assert_eq!(format!("{:.3} to {:.3}", credible[0].lower, credible[0].upper), "0.000 to 0.279");

// the confusion matrix as R's summary computes it: 1 for the class whose probability the model predicts
let is_high: Vec<f64> = labels.iter().map(|&l| f64::from(l == "high")).collect();
let errors = bartmachine::classification_errors(&is_high, &model.predict(&table)?, 0.5)?;
assert_eq!(errors.counts[0][0] + errors.counts[1][1], 199); // of 200 right
# Ok::<(), bartmachine::Error>(())
```

# Missing values

Missing values need no imputation. With `use_missing_data` the trees send them to the left or the right of a split, whichever fits; with
`missing_indicators` they can also split on whether a value is missing, which helps when that itself tells something.

```
use bartmachine::{guide, Error, Options, Table};
# let d = guide::data();
let mut x3 = d.x3.clone();
for i in (0..200).step_by(10) {
    x3[i] = f64::NAN;
}
let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &x3)?.factor("region", &d.region)?;

let options = Options::new().num_chains(4).seed(1).num_threads(1);
match options.bart_machine(&table, &d.y) {
    Err(Error::Invalid(message)) => assert_eq!(message, "the data have missing values: set use_missing_data"),
    _ => unreachable!(),
}

let model = options.use_missing_data(true).missing_indicators(true).bart_machine(&table, &d.y)?;
assert_eq!(model.feature_names(), ["x1", "x2", "x3", "region_east", "region_north", "region_south", "M_x3"]);

// new data may have missing values too, also in a factor
let region: [Option<&str>; 1] = [None];
let new = Table::new().numbers("x1", vec![0.5])?.numbers("x2", vec![0.5])?.numbers("x3", vec![f64::NAN])?.factor_with_missing("region", &region)?;
assert_eq!(format!("{:.2?}", model.predict(&new)?), "[5.01]");
# Ok::<(), Error>(())
```

A level of a factor that the training data did not have is not a missing value: it is none of the known levels, so all its indicators are 0.

# Which variables matter

```
use bartmachine::{guide, CountType, Options, Selection, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let options = Options::new().num_chains(4).seed(1).num_threads(1);
let model = options.bart_machine(&table, &d.y)?;

// the share of every feature among the splits of the trees
let shares: Vec<String> = model.get_var_props_over_chain(CountType::Splits)?.iter().map(|(name, share)| format!("{name} {share:.3}")).collect();
assert_eq!(shares, ["x1 0.315", "x2 0.297", "x3 0.331", "x4 0.005", "region_east 0.011", "region_north 0.007", "region_south 0.034"]);

// in how many trees one feature is split on below another: x1 and x2 interact, x1 and x4 hardly
let pairs = model.interaction_counts()?;
assert_eq!((pairs[(0, 1)], pairs[(0, 3)]), (10408, 97));

// a test: does the model fit worse when a column is permuted? With 19 permutations the smallest p-value is 1 / 20.
let small = options.clone().num_trees(20).num_samples(200);
let x3 = small.cov_importance_test(&table, &d.y, &["x3"], 19, None)?;
let x4 = small.cov_importance_test(&table, &d.y, &["x4"], 19, None)?;
assert_eq!(format!("{:.3} {:.2} {:.2}", x3.fit, x3.p_value, x4.p_value), "0.991 0.05 0.70");

// variable selection: which features are used more often than in models of a permuted response?
let selection = Selection { num_replicates: 5, num_permutations: 39, num_trees: 20, alpha: 0.05 };
let selected = options.clone().num_samples(200).var_selection_by_permute(&table, &d.y, selection)?;
assert_eq!(selected.names(&selected.local), ["x1", "x2", "x3"]);
assert_eq!(selected.names(&selected.global_max), ["x1", "x2", "x3"]);
# Ok::<(), bartmachine::Error>(())
```

The three rules differ in how strict they are: `local` compares each feature with its own permuted shares, `global_max` with the largest
permuted share of any feature, `global_se` lies between. Here all three take the three features that matter, `x1`, `x2` and `x3`. The models of the
selection always have uniform split probabilities, whatever `sparse` says: the sparse prior (on by default since bartMachine 2.3.0) piles the splits
of every model, those of permuted responses included, onto a few features, which raised the cutoffs until nothing was taken. [`Options::investigate_var_importance`](crate::Options::investigate_var_importance) and
[`Options::interaction_investigator`](crate::Options::interaction_investigator) repeat the counts over several models, to see how stable they are.

A permutation test can stop early, as R's `stop_alpha` lets it: once so many permuted models fit at least as well as the model that its p-value must
be above `stop_alpha`, further permutations cannot change the verdict
([`Options::cov_importance_test`](crate::Options::cov_importance_test)). [`Options::linearity_test`](crate::Options::linearity_test)
is R's `linearity_test()`: a model of the residuals of a linear model, whose fit is better than that of its null draws if the response is not
linear in the data. The null draws are sign flips of the residuals (each scaled by its leverage), not permutations, so heteroskedastic noise does
not make a linear response look non-linear:

```
use bartmachine::{guide, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let small = Options::new().num_trees(20).num_samples(200).num_chains(4).seed(1).num_threads(1);
// x4 does not matter: the test stops once its p-value must be above 0.2
let x4 = small.cov_importance_test(&table, &d.y, &["x4"], 19, Some(0.2))?;
assert!(x4.permuted_fits.len() < 19 && x4.p_value > 0.2);
// y is not linear in the features
let linearity = small.linearity_test(&table, &d.y, 19, None)?;
assert_eq!(linearity.p_value, 0.05);
# Ok::<(), bartmachine::Error>(())
```

# The trees and their nodes

The functions of R on the nodes of the trees take the training data again, as a model does not keep them. Their indexes count from 0, as every
index of the crate does: the samples, the trees, the nodes (0 is the root), the features and the leaves; the depth of a node is 0 at the root.
[`Model::extract_raw_node_data`](crate::Model::extract_raw_node_data) is R's `extract_raw_node_data()`: a row per node of every tree of a posterior sample;
[`Model::get_projection_weights`](crate::Model::get_projection_weights) is R's `get_projection_weights()`, the weights that the training responses get in a
prediction; [`Model::leaves`](crate::Model::leaves) gives the leaf of every row in every tree (and [`Model::node_prediction_training_data_indices`](crate::Model::node_prediction_training_data_indices) R's
`node_prediction_training_data_indices()`); [`dummify_data`](crate::dummify_data) is R's `dummify_data()`, the features the trees split on:

```
use bartmachine::{dummify_data, guide, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
# let new = Table::new().numbers("x1", vec![0.5, 0.9])?.numbers("x2", vec![0.5, 0.9])?.numbers("x3", vec![0.5, 0.1])?.numbers("x4", vec![0.5, 0.5])?.factor("region", &["south", "east"])?;
let model = Options::new().num_trees(20).num_samples(200).num_chains(1).seed(1).num_threads(1).bart_machine(&table, &d.y)?;

let nodes = model.extract_raw_node_data(Some(&table), 0)?;
let leaves = nodes["is_leaf"].values.iter().filter(|&&leaf| leaf == 1.0).count();
// every training row is in one leaf of each tree
let records: f64 = nodes["num_records"].values.iter().zip(&nodes["is_leaf"].values).filter(|(_, &leaf)| leaf == 1.0).map(|(n, _)| n).sum();
assert_eq!(records, 20.0 * 200.0);
assert!(leaves >= 20);

// each row of new data gives weights to the training rows that add up to 1
let weights = model.get_projection_weights(&table, None, Some(&new))?;
assert_eq!((weights.num_rows(), weights.num_columns()), (2, 200));
assert!((weights.row(0).sum::<f64>() - 1.0).abs() < 1e-12);

let (names, matrix) = dummify_data(&table, None)?;
assert_eq!(names, ["x1", "x2", "x3", "x4", "region_east", "region_north", "region_south"]);
assert_eq!(matrix.num_rows(), 200);
# Ok::<(), bartmachine::Error>(())
```

# Cross-validation

[`Options::k_fold_cv`](crate::Options::k_fold_cv) gives predictions for rows that the models have not seen, for every model of a grid, with
their errors as R's `k_fold_cv()` gives them and the best point.

```
use bartmachine::{guide, Folds, Grid, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let options = Options::new().num_chains(4).seed(1).num_threads(1).num_samples(200);
let grid = Grid::new().k([2.0, 3.0]).num_trees([20, 50]);
let out = options.k_fold_cv(&table, &d.y, &grid, &Folds::KFolds(5))?;

let rmse: Vec<String> = grid
    .points()
    .iter()
    .enumerate()
    .map(|(j, point)| {
        let rmse = out.regression_errors[j].rmse; // of out.column(j), the predictions of this point
        format!("k {} trees {}: {:.3}", point.k.unwrap(), point.num_trees.unwrap(), rmse)
    })
    .collect();
assert_eq!(rmse, ["k 2 trees 20: 0.504", "k 2 trees 50: 0.486", "k 3 trees 20: 0.526", "k 3 trees 50: 0.455"]);
assert_eq!(out.best, Some(3));
# Ok::<(), bartmachine::Error>(())
```

Out of sample the error is about 0.5, against 0.19 on the training data: always judge a model by rows it has not seen.

[`Options::bart_machine_cv`](crate::Options::bart_machine_cv) also builds the model of all rows with the best setting, as R's `bartMachineCV()`; besides trying a grid it
can [`Search`](crate::Search) between the values. For regression the RMSE decides, or with [`Loss::LogDensity`](crate::Loss::LogDensity) minus the mean log predictive
density of the held-out responses, which judges the whole predictive distribution, not only the mean;
[`Options::bart_machine_regression_cv`](crate::Options::bart_machine_regression_cv) also tries models whose noise depends on the predictors.

# Partial dependence

How does the prediction change with one feature, averaged over the others?

```
use bartmachine::{guide, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let model = Options::new().num_chains(4).seed(1).num_threads(1).bart_machine(&table, &d.y)?;
let values = [0.1, 0.3, 0.5, 0.7, 0.9];
let dependence = model.pd_plot(&table, "x3", &values, 0.95, true)?; // true: with R's plot, dependence.figure

let lines: Vec<String> = (0..values.len())
    .map(|i| {
        let mut draws: Vec<f64> = dependence.averages.row(i).copied().collect();
        let mean = bartmachine::mean(&draws); // as R's pd_plot() averages them, in the order of the draws
        draws.sort_by(f64::total_cmp);
        // the mean, and the 25th and the 975th of 1000 draws
        format!("{mean:.2} ({:.2} to {:.2})", draws[24], draws[974])
    })
    .collect();
assert_eq!(lines, ["6.32 (5.66 to 7.03)", "4.07 (3.60 to 4.43)", "3.20 (3.00 to 3.37)", "3.87 (3.50 to 4.22)", "6.56 (5.87 to 7.12)"]);
# Ok::<(), bartmachine::Error>(())
```

The curve is the parabola `20 (x3 - 0.5)^2` that the data were made with, found without being told its shape.

# Is the model any good? The checks

Errors at new data say how far off the predictions are. The checks of R's bartMachine 2.4 say what else is wrong, if anything: each is a method of the kinds of model that
it is for, takes the data that the model was fitted to and its options, and gives numbers, R's text when it is printed, and R's plot as a [`Figure`](crate::Figure).

| | |
|---|---|
| `check_calibration` | are the prediction intervals, or the probabilities, right? |
| `log_predictive_density` | which of several models of the same data predicts best? |
| `check_posterior_predictive` | do responses that the model simulates look like the real ones, by statistics of R's or of yours? |
| `check_systematic_error_regions` | where does the model err in one direction? |
| `check_extrapolation` | which new rows are unlike the training data? |
| `check_survival_predictions` | are the survival curves right? |
| `check_causal_assumptions` | overlap, balance, and how strong an unobserved confounder would have to be |

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

```
use bartmachine::{guide, CalibrationOptions, ExtrapolationOptions, Options, PosteriorPredictiveOptions, Statistic, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let model = Options::new().num_chains(1).num_trees(20).num_samples(200).seed(1).num_threads(1).bart_machine(&table, &d.y)?;

// each fold of the training data is predicted by a model of the others
let calibration = model.check_calibration(&table, &CalibrationOptions::new().k_folds(3).seed(1))?;
println!("{calibration}");                                              // the tests; small p-values speak against the calibration
assert_eq!(calibration.table.test, ["location", "spread", "skewness", "omnibus", "coverage"]);
let coverage = calibration.coverage.as_ref().unwrap();                  // of the prediction intervals of the levels 0.01 to 0.99
assert_eq!(coverage.level.len(), 99);
let png = calibration.figure.as_ref().unwrap().png(600, 700, 1.0)?;     // plot(false) in the options: no figure

// statistics by R's names, and functions of your own
let below = Statistic::function("share below 0", |y| y.iter().filter(|&&y| y < 0.0).count() as f64 / y.len() as f64);
let simulated = model.check_posterior_predictive(&table, &PosteriorPredictiveOptions::new().statistics(["mean".into(), below]).num_draws(100).seed(1))?;
assert_eq!(simulated.table.statistic, ["mean", "share below 0"]);

let new = Table::new().numbers("x1", vec![0.5, 9.0])?.numbers("x2", vec![0.5, 0.5])?.numbers("x3", vec![0.5, 0.5])?.numbers("x4", vec![0.5, 0.5])?.factor("region", &["south", "south"])?;
let far = model.check_extrapolation(&table, &new, &ExtrapolationOptions::new())?;
assert_eq!(far.table.outside, ["", "x1"]);
# Ok::<(), bartmachine::Error>(())
```

With `new_data` and `new_y` in the options the checks are of new data; the training data may then be `None`, which is what a loaded model needs. The labels of a
classification are given by [`Response::test_classes`](crate::Response::test_classes). `progress` in the options takes a progress function, and a
[`Stop`](crate::Stop) ends a check as every long call.

# Plots

The plots of the R package are drawn by the engine: [`plot`](crate::plot) has a function for each. A [`Figure`](crate::Figure) gives pixels, a PNG
file, or its description in JSON; with the feature `image` also an `image::RgbaImage`.

```
use bartmachine::{guide, plot, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let model = Options::new().num_chains(4).seed(1).num_threads(1).bart_machine(&table, &d.y)?;
let fitted = model.predict(&table)?;
let intervals = model.calc_credible_intervals(&table, 0.95)?;

let figure = plot::plot_y_vs_yhat(&d.y, &fitted, Some((&intervals, plot::Intervals::Credible)), 0.95, true)?;
let png = figure.png(800, 600, 1.0)?;          // std::fs::write("fit.png", &png)?
assert_eq!(&png[1..4], b"PNG");
assert_eq!(figure.render(800, 600, 1.0)?.len(), 800 * 600 * 4);

let residuals: Vec<f64> = d.y.iter().zip(&fitted).map(|(y, f)| y - f).collect();
let (w, p_value) = plot::shapiro_wilk(&residuals)?;   // are the residuals normal? Also in the title of plot::check_assumption_error_normality()
assert!(w > 0.9 && p_value > 0.0);
let plots = model.plot_convergence_diagnostics(&[])?;    // the chains of sigma^2, the acceptance, the nodes and the depths of the trees
assert!(plots.sigsqs.is_some());
# Ok::<(), bartmachine::Error>(())
```

# Saving, and sharing with other languages

```
use bartmachine::{bart_machine_load, guide, Model, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
let model = Options::new().num_chains(4).seed(1).num_threads(1).bart_machine(&table, &d.y)?;
let path = std::env::temp_dir().join("guide.bart");
model.bart_machine_save(&path)?;

let loaded = Model::try_from(bart_machine_load(&path)?)?;
assert_eq!(loaded.predict(&table)?, model.predict(&table)?);
assert_eq!(loaded.training_columns()[4].levels, ["east", "north", "south"]);
# std::fs::remove_file(&path).ok();
# Ok::<(), bartmachine::Error>(())
```

The file is the engine's own format, which the packages for every language read (R: `bart_machine_import()`): a model built in Rust predicts the same
in Python or Julia. The file has the names of the two classes of a classification model. Two things are not in it:

- the training data;
- the record of the sampler, which the plots of sigma^2 and of the acceptance by iteration need.

[`Model::to_bytes`](crate::Model::to_bytes) and [`Model::from_bytes`](crate::Model::from_bytes) do the same in memory.

`bart_machine_save` writes version 2 of the model file (compact trees), or for a classification version 3, which holds the names of the classes. For a program that reads only the files of bartMachine 2.2, write version 1 with
[`Model::save_version`](crate::Model::save_version)`(path, 1)`; it has no names of classes: after loading, give them to [`Model::with_classes`](crate::Model::with_classes).
[`bart_machine_load`](crate::bart_machine_load) reads all of them, and a file of any kind, regression and classification as well as the models of the next section, and says which it is.

# Models built on the fits: causal effects, survival, hurdles, counts

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
`bart_machine_hurdle()` and `bart_machine_count()` are built from the same forests. Each takes the covariates as a [`Table`](crate::Table), its responses, the
[`Options`](crate::Options) of every forest it builds, and [`WrapperOptions`](crate::WrapperOptions) for what is its own. Their results are
[`Results`](crate::Results): arrays of numbers by R's names, with their dimensions.

```
use bartmachine::{guide, AnyModel, Options, Table, WrapperOptions};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
# let new = Table::new().numbers("x1", vec![0.1, 0.9])?.numbers("x2", vec![0.5, 0.5])?.numbers("x3", vec![0.5, 0.5])?.numbers("x4", vec![0.5, 0.5])?.factor("region", &["south", "south"])?;
let options = Options::new().num_chains(2).seed(1).num_threads(1);

// causal effects: a treatment that adds 2 to y
let treatment: Vec<f64> = d.x4.iter().map(|&x| f64::from(x > 0.5)).collect();
let y: Vec<f64> = d.y.iter().zip(&treatment).map(|(y, t)| y + 2.0 * t).collect();
let causal = options.bart_machine_causal(&table, &treatment, &y, &WrapperOptions::new())?;
let estimates = causal.summary_values()?["estimates"].to_matrix(); // rows ATE, ATT, ATC; columns mean, sd, lower, upper
let ate: Vec<f64> = estimates.row(0).copied().collect();
assert!((ate[0] - 2.0).abs() < 0.5 && ate[2] < ate[0] && ate[0] < ate[3]);
let effects = causal.predict_causal(&new, None, 0.95)?;
assert_eq!(effects["cate_draws"].dims, [2, 1000]);

// survival: the hazard grows with x1; 8 times on the grid
let u = |i: usize, by: f64| ((i + 1) as f64 * by).fract();
let time: Vec<f64> = (0..200).map(|i| -(1.0 - u(i, 0.3247179572)).ln() / (2.0 * d.x1[i]).exp() + 0.01).collect();
let event: Vec<i32> = (0..200).map(|i| i32::from(u(i, 0.2207440846) < 0.8)).collect();
let survival = options.bart_machine_survival(&table, &time, &event, &WrapperOptions::new().num_time_points(8))?;
let curves = survival.predict_survival(&new, None, 0.95)?;
assert_eq!(curves["times"].values.len(), 8);
assert_eq!(curves["survival_mean"].dims, [8, 2]); // a column per row of new
let ratio = survival.bart_machine_hazard_ratio(&new.clone(), &new, 1, 0.95)?;
assert_eq!(ratio["mean"].values.len(), 9); // each time of the grid, and all together

// a hurdle model: zeros where x1 < 0.4
let spend: Vec<f64> = (0..200).map(|i| if d.x1[i] < 0.4 { 0.0 } else { (d.x2[i] + 0.5).exp() }).collect();
let hurdle = options.bart_machine_hurdle(&table, &spend, &WrapperOptions::new())?;
let p = hurdle.predict_hurdle(&new, 0.95, None, false)?;
assert!(p["prob_zero"].values[0] > p["prob_zero"].values[1]);

// counts, with the years that each was collected over; the prediction interval is of a new count over 10 years
let years: Vec<f64> = (0..200).map(|i| 1.0 + d.x3[i]).collect();
let claims: Vec<f64> = (0..200).map(|i| (years[i] * (2.0 * d.x1[i]).exp()).floor()).collect();
let counts = options.bart_machine_count(&table, &claims, &WrapperOptions::new().exposure(years))?;
let c = counts.predict_count(&new, Some(&[10.0]), 0.95, false)?;
assert!(c["pi_lower"].values[0] <= c["mean"].values[0] && c["mean"].values[0] <= c["pi_upper"].values[0]);

// saving: one function reads every kind
let path = std::env::temp_dir().join("guide_hurdle.bart");
hurdle.bart_machine_save(&path)?;
match bartmachine::bart_machine_load(&path)? {
    AnyModel::Wrapper(model) => assert_eq!(model.kind().name(), "hurdle"),
    _ => unreachable!(),
}
# std::fs::remove_file(&path).ok();
# Ok::<(), bartmachine::Error>(())
```

Recurrent events take the event times of every subject and the end of its follow-up:
[`Options::bart_machine_recurrent`](crate::Options::bart_machine_recurrent)`(&table, &event_times, &end_time, &w)`, and
[`WrapperModel::predict_recurrent`](crate::WrapperModel::predict_recurrent) predicts for new subjects with their histories. Competing risks are
[`Options::bart_machine_competing_risks`](crate::Options::bart_machine_competing_risks), with a cause 1, ..., C per event and 0 for censoring. What only fitting gives
(the effects at the training rows, the person-time records) is in [`WrapperModel::fit_results`](crate::WrapperModel::fit_results) and not in the file.
These models are saved as version 3 of the model file, which R's `bart_machine_save()` writes too and `bart_machine_load()` reads.

# Three or more classes

A response of more than two classes makes a multiclass model, as in R's `bartMachine()`: [`Options::bart_machine_classes`](crate::Options::bart_machine_classes)
chooses by the number of labels, and [`Options::bart_machine_multiclass`](crate::Options::bart_machine_multiclass) takes the
[`MulticlassOptions`](crate::MulticlassOptions): the method (the multinomial probit with independent utilities by default, as in R; the probit
with correlated utilities; multinomial logistic regression; or sequential binary models) and its settings. The file holds the class labels, so a loaded model has them.

```
use bartmachine::{guide, AnyModel, MulticlassMethod, MulticlassOptions, Options, Table};
# let d = guide::data();
# let table = Table::new().numbers("x1", &d.x1)?.numbers("x2", &d.x2)?.numbers("x3", &d.x3)?.numbers("x4", &d.x4)?.factor("region", &d.region)?;
# let new = Table::new().numbers("x1", vec![0.5, 0.9])?.numbers("x2", vec![0.5, 0.9])?.numbers("x3", vec![0.5, 0.1])?.numbers("x4", vec![0.5, 0.5])?.factor("region", &["south", "east"])?;
let level: Vec<&str> = d.y.iter().map(|&y| if y < 3.0 { "low" } else if y < 6.0 { "middle" } else { "high" }).collect();
let options = Options::new().num_chains(2).seed(1).num_threads(1);
let AnyModel::Multiclass(model) = options.bart_machine_classes(&table, &level)? else { unreachable!() };
assert_eq!(model.method(), MulticlassMethod::ProbitIndependent);
assert_eq!(model.class_labels(), ["high", "low", "middle"]);
let p = model.predict(&new)?; // a row per row, a column per class
assert!((p.row(0).sum::<f64>() - 1.0).abs() < 1e-9);
assert_eq!(model.predict_class(&new)?[1], "high");

let sequential = options.bart_machine_multiclass(&table, &level, &MulticlassOptions::new().multiclass_method(MulticlassMethod::Sequential).class_order(&["low", "middle", "high"]))?;
assert_eq!(sequential.class_order(), ["low", "middle", "high"]);
let errors = sequential.fit_results()?; // in-sample: counts, misclassified, brier, log_loss, ...
assert!(errors["misclassified"].values[0] < 0.3);
# Ok::<(), bartmachine::Error>(())
```

# Speed, threads and stopping

- The chains run in parallel, one per thread. `num_threads` is as many as the machine has by default. For the same model on every machine, set
  `num_chains` too: without it there is a chain per thread.
- More chains than threads repeat the burn-in without being faster; fewer leave threads idle while the model is built. Predictions use all threads.
- A [`Model`](crate::Model) is `Send` and `Sync`: threads may share it.
- Building takes time in proportion to rows × trees × iterations. `num_warm_start` and `sparse` help with many predictors.
- A long call is ended by its progress function ([`Options::progress`](crate::Options::progress)) or, from another thread or a signal handler, by a
  [`Stop`](crate::Stop). The call then returns [`Error::Interrupted`](crate::Error::Interrupted) within about 0.1 seconds.

# Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*, 70(4),
1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

The method: Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian additive regression trees. *The Annals of Applied Statistics*,
4(1), 266-298. Variable selection: Bleich, J., Kapelner, A., George, E. I. and Jensen, S. T. (2014). Variable selection for BART: an application to gene
regulation. *The Annals of Applied Statistics*, 8(3), 1750-1781. Missing data: Kapelner, A. and Bleich, J. (2015). Prediction with missing data via
Bayesian additive regression trees. *Canadian Journal of Statistics*, 43(2), 224-239.
