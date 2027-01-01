# bartmachine

Bayesian additive regression trees (BART) for Rust: regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A thin, safe
layer over the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in
every language that the engine has a package for.

```toml
[dependencies]
bartmachine = "2.4"
```

The build compiles the engine: it needs a C++17 compiler and nothing else.

```rust
use bartmachine::{Options, Table};

let table = Table::new().numbers("area", &area)?.factor("city", &city)?;
let model = Options::new().num_chains(4).seed(1).bart_machine(&table, &price)?;
println!("{}", model.summary()?);   // R's print() of the model

let mean = model.predict(&new_homes)?;
let intervals = model.calc_prediction_intervals(&new_homes, 0.95, None)?;
model.bart_machine_save("homes.bart")?;      // read by R, Python, Julia, ... too
```

## Tuning, and R's messages

```rust
use bartmachine::{CvOptions, Folds, Grid, Options, Search};

let options = Options::new().seed(1).verbose(true);          // prints what R prints, and its warnings to the standard error
let tuned = options.bart_machine_cv(&table, &price, &CvOptions::new().num_trees_cvs([50, 200]).k_cvs([2.0, 3.0, 5.0]))?;    // R's bartMachineCV()
let mean = tuned.model.predict(&new_homes)?;                 // a model of all rows, like any other
println!("{:?}", tuned.cv_stats);                            // the settings tried, best first
let searched = options.bart_machine_cv(&table, &price, &CvOptions::new().search(Search::Halving))?;    // or Random, Bayesopt; see searched.cv_trials

let cv = options.k_fold_cv(&table, &price, &Grid::new().k([2.0, 3.0, 5.0]), &Folds::KFolds(5))?;
println!("{:?} {:?}", cv.oos_error, cv.best);                // R's k_fold_cv() of every point: predictions, errors, the best
```

`CvOptions` also has `nu_q_cvs`, `alpha_cvs`, `num_cuts_cvs`, `sample_k_cvs`, `sparse_cvs` and `heteroskedastic_cvs`. For regression the RMSE decides or, with
`loss_function(Loss::LogDensity)`, minus the mean log predictive density of the held-out responses, which judges the noise too, not only the mean.
`heteroskedastic_cvs([false, true])` compares models with a constant variance of the noise with heteroskedastic ones, by that density unless another loss is given. As
the best model can then be of either kind, `bart_machine_regression_cv` takes it, whose model is an `AnyModel::Plain` or an `AnyModel::Extended`. `k_fold_cv_with` takes
the loss, `k_fold_cv_extended` heteroskedastic models.

`Options::print_tree_illustrations(true)` draws the trees of a new model to PNG files in the working directory, one per posterior sample.

## Causal effects, survival, competing risks, recurrent events, hurdles, counts

The models of bartMachine 2.3.0 that are built on the same forests, as R's `bart_machine_causal()`, `bart_machine_survival()`, ...:

```rust
use bartmachine::{AnyModel, Options, WrapperOptions};

let options = Options::new().num_chains(2).seed(1);
let causal = options.bart_machine_causal(&covariates, &treatment, &y, &WrapperOptions::new())?;
let ate = &causal.summary_values()?["estimates"];          // ATE, ATT, ATC by mean, sd, lower, upper
let survival = options.bart_machine_survival(&covariates, &time, &event, &WrapperOptions::new().num_time_points(8))?;
let curves = survival.predict_survival(&new_rows, None, 0.95)?; // curves["survival_mean"], curves["rmst"], ...
survival.bart_machine_save("survival.bart")?;                           // version 3 of the model file, which R reads too
if let AnyModel::Wrapper(model) = bartmachine::bart_machine_load("survival.bart")? { assert_eq!(model.kind().name(), "survival"); }
```

Also `bart_machine_competing_risks`, `bart_machine_recurrent`, `bart_machine_hurdle` and `bart_machine_count` (Poisson and negative binomial counts with exposures). Three or more classes: `options.bart_machine_classes(&table, &labels)` gives an
`AnyModel::Multiclass` as R's `bartMachine()` does, and `bart_machine_multiclass` takes `MulticlassOptions` (the probit with independent utilities by
default, the correlated probit, the multinomial logit, or sequential models). What the features do in it: `pd_plot` and `investigate_var_importance` of the model and
`options.cov_importance_test_multiclass`, R's `pd_plot()`, `investigate_var_importance()` and `cov_importance_test()`, with the plots
`MulticlassPartialDependence::figure`, `plot::investigate_var_importance_multiclass` and `plot::cov_importance_test_multiclass`. `Model::save_version(path, 1)` writes a plain model for readers of bartMachine 2.2.

## Linear parts, groups, censored and ordinal responses, unequal noise, causal forests

R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` / `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` or an ordered factor, and `bart_machine_bcf()`.
Only `bart_machine_extended` takes nonparametric errors (`Options::nonparametric_errors`): `bart_machine` and all other functions refuse them.
A quantile of the response instead of its mean (`Options::quantile`) is for `bart_machine_extended` and `k_fold_cv`, whose errors are then the check loss; it has credible but no prediction intervals.

```rust
use bartmachine::{BcfOptions, ConvergenceOptions, CvOptions, ExtendedOptions, Options};

let options = Options::new().num_chains(4).seed(1);
let mixed = options.bart_machine_extended(&table, &y, &ExtendedOptions::new().linear_covariates(["dose"]).random_intercepts("clinic"))?;
let predictions = mixed.predict(&new_rows, 0.95, false)?;    // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
let slopes = &mixed.get_linear_part()?["beta"];                  // their draws; mixed.trees()? is the model of the trees
println!("{}", mixed.bart_machine_convergence_diagnostics(Some(&table), &ConvergenceOptions::new())?);    // R's text; f(x) has the linear part and the intercepts
let skewed = options.clone().nonparametric_errors(true).bart_machine_extended(&table, &y, &ExtendedOptions::new())?;    // errors that are not normal: ErrorPrior
let density = &skewed.get_error_density(None, 0.95)?["density"];    // of the errors; the prediction intervals are of the same mixture
let aft = options.bart_machine_extended(&table, &log_time, &ExtendedOptions::new().censored(lost))?;
let curves = aft.bart_machine_aft_survival(&new_rows, &[1.0, 2.0, 5.0], true, None, 0.95, false)?;    // curves["survival_mean"]: times x rows
let ordinal = options.bart_machine_ordinal(&table, &grade, &["low", "middle", "high"], &ExtendedOptions::new())?;
let grades = ordinal.predict_class(&new_rows, 0.5)?;
let shown = ordinal.pd_plot(&table, "dose", &[0.0, 1.0, 2.0], 0.95, true)?;    // the partial dependence of every level's probability, and its figure
let (levels, none) = (["low", "middle", "high"], ExtendedOptions::new());
let tuned = options.bart_machine_ordinal_cv(&table, &grade, &levels, &none, &CvOptions::new())?;    // tuned.model
let test = options.cov_importance_test_ordinal(&table, &grade, &levels, &none, &["dose"], 100, None)?;

let forest = Options::for_bcf().seed(1).bart_machine_bcf(&covariates, &treatment, &y, &BcfOptions::new())?;    // propensity scores estimated by default
let averages = &forest.summary_values()?["estimates"];       // ATE, ATT, ATC by mean, sd, lower, upper
let effects = &forest.bcf_effects(&new_rows, None, 0.95)?["cate_mean"];
```

A causal forest imputes missing values of the covariates, also of new rows, from the other covariates (`BcfOptions::impute`, by default true). In it and in the other causal
models, those of survival and those of recurrent events, a covariate of numbers with the name of a column that the model adds, such as `time`, is called `x_time` in the trees, with a
warning on the standard error; new data keep the name.

What R does with many ordinal models has functions with `_ordinal` in their names, which take the labels, the levels and the additions as `bart_machine_ordinal` does:
`k_fold_cv_ordinal`, `bart_machine_ordinal_cv`, `cov_importance_test_ordinal`, `investigate_var_importance_ordinal`, `interaction_investigator_ordinal`,
`var_selection_by_permute_ordinal` and `var_selection_by_permute_cv_ordinal`. They compare models by the ranked probability score, which is aware of the order of the levels.

The [guide](https://docs.rs/bartmachine/latest/bartmachine/guide/index.html) goes through the rest; every example in it is a test. The
[vignette](docs/vignette.md) is the counterpart of R's, with the same numbers; its code is a test too.

Features: `openmp` (default; several threads if the compiler has OpenMP), `ndarray` (tables from arrays), `image` (plots as `image::RgbaImage`).

To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4). doi:10.18637/jss.v070.i04

MIT license.

## Building in the background

R's `wait = FALSE` is a function of its own, as it returns another type: a `BartMachineBuild`, at once, while threads of the engine build the model. Every function that builds one has it, its name
followed by `_no_wait`: `bart_machine_no_wait`, `bart_machine_multiclass_no_wait`, `bart_machine_causal_no_wait`, `bart_machine_survival_no_wait`, `bart_machine_cv_no_wait`, ...
`bart_machine_wait` gives what the function without `_no_wait` returns, a `CvFit` for a cross-validation.

```rust
let build = Options::new().num_samples(100_000).num_chains(4).seed(1).bart_machine_no_wait(&x, &y)?;
let now = build.bart_machine_progress()?;       // now.progress, now.num_samples_completed, now.time_remaining_estimate; println!("{build}")
                                                // now.convergence: R-hat and effective sizes so far; bart_machine_progress_with(false) in a loop, without them
let last = build.bart_machine_watch(Some(1.0), |now| {
    show(now.figure.as_ref());                  // a plot of the draws of every chain, again and again until they are done
    ControlFlow::Continue(())
})?;
build.bart_machine_stop()?;                     // enough: use the draws that there are
let model = build.bart_machine_wait()?;
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in, while
propensity scores are estimated or during a cross-validation there is none, and `bart_machine_wait` is an error that says so. Dropping the build gives it up.

`bart_machine_watch`, R's function of this name, is for the models of `bart_machine_no_wait`, `bart_machine_extended_no_wait` and `bart_machine_ordinal_no_wait`, as the convergence is. Your function gets
the plot of sigma^2, or the number of leaves, of every chain by iteration, a `Figure`, until the build has ended or the function returns `ControlFlow::Break(())`; with `None` instead of the seconds between two plots
there is one. `last.figure` and `last.draws` are the last ones.

## The assumptions about the noise, and a model as numbers

R's `check_assumption_homoskedasticity()`, `check_assumption_independence()` and `check_assumption_error_normality()` test, for a regression that was just fitted,
whether its noise is as the model assumes; a small p-value speaks against it.

```rust
let constant = model.check_assumption_homoskedasticity(&x, &HomoskedasticityOptions::new().seed(1))?;  // constant.test("white"); and breusch_pagan, bart
let independent = model.check_assumption_independence(&IndependenceOptions::new().groups(&clinic))?;   // or order, coordinates
let normal = model.check_assumption_error_normality(&NormalityOptions::new())?;
if let Some(qq) = &normal.figure { std::fs::write("qq.png", qq.png(600, 450, 1.0)?)?; }        // as R, the first and the last draw a plot; plot(false): none
let row = model.glance()?;                                                                     // rmse, r_squared, rhat, ...
let used = model.tidy(CountType::Splits)?;                                                        // how much the trees use every feature
```

`summary_values` is the list that R's `summary()` returns; a causal `WrapperModel` has R's `tidy` and `augment`.

## The checks of a fitted model

R's `check_calibration()`, `log_predictive_density()`, `check_posterior_predictive()`, `check_survival_predictions()`, `check_causal_assumptions()`,
`check_systematic_error_regions()` and `check_extrapolation()`, methods of the kinds of model that each is for. Printed, a result is what R prints; `figure` (or `figures`) is R's plot.

```rust
let calibration = model.check_calibration(&x, &CalibrationOptions::new().seed(1))?;    // by cross-validation; or new_data(&test).new_y(&y_test)
println!("{calibration}");                                                             // calibration.table.p_value, .pit, .coverage, ...
let density = model.log_predictive_density(&x, &LogPredictiveDensityOptions::new().seed(1))?;    // to compare models: larger is better
let range = Statistic::function("range", |y| y.iter().copied().fold(f64::MIN, f64::max) - y.iter().copied().fold(f64::MAX, f64::min));
let simulated = model.check_posterior_predictive(&x, &PosteriorPredictiveOptions::new().statistics(["mean".into(), range]))?;
let regions = model.check_systematic_error_regions(&x, &SystematicErrorRegionsOptions::new().seed(1))?;
let far = model.check_extrapolation(&x, &new_homes, &ExtrapolationOptions::new())?;    // far.table.flagged
let of_survival = survival.check_survival_predictions(&covariates, &SurvivalPredictionsOptions::new().k_folds(5))?;
let of_effects = causal.check_causal_assumptions(&covariates, &CausalAssumptionsOptions::new())?;
```

A loaded model does not have its training data: it can check its predictions of new data (`None` for the training data), and refuses the rest.

## Indexing

Every index the crate takes or returns counts from 0, as Rust does: posterior samples, trees, nodes (0 is the root) and their `left` daughters,
`split_feature` and other features, the leaves of `Model::leaves`, the fold labels of `Folds::FoldsVec` (0, 1, ..., k - 1), and the rows and chains
of the convergence diagnostics (`ConvergenceOptions::rows`, and `row`, `rows`, `chains_f` in its results), and `record_time` of the person-time
records of `WrapperModel::fit_results` and `WrapperModel::recurrent` (the position in the grid `times` of `WrapperModel::summary`). Where R or
the C interface counts from 1 the crate converts. The depth of a node is a count, 0 at the root, not an index. "None", as the `left` and `split_feature` of a leaf, is NaN. The
printed text of the convergence diagnostics is R's, so it numbers rows from 1. In the checks of a fitted model `nearest` of `check_extrapolation` is a row from 0, while the
numbers of folds and regions (`folds`, `region_of_record`) are R's, from 1.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.
