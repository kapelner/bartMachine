# bartMachine recipes in Rust (the crate `bartmachine`, 2.4.0)

The crate runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model files are
those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names, set one after the other on `Options`, and
`num_threads` there instead of `set_bart_machine_num_cores()`. Every index is from 0. Every block below is run, in order, by
`scripts/dev/run test-lang rust`, as one program: the first block stands before `fn main()`, which returns a `Result`, and the others
are in it.

## 0. Setup and example data

```rust
use bartmachine::*;
use std::f64::consts::PI;

/// Random numbers without a crate (splitmix64)
struct Random(u64);
impl Random {
    fn uniform(&mut self) -> f64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let z = (self.0 ^ (self.0 >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        let z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        ((z ^ (z >> 31)) >> 11) as f64 / (1u64 << 53) as f64
    }
    fn normal(&mut self) -> f64 {
        (-2.0 * (1.0 - self.uniform()).ln()).sqrt() * (2.0 * PI * self.uniform()).cos()
    }
}
```

```rust
let mut rng = Random(1);
let n = 200;
let mut column = |_| (0..n).map(|_| rng.uniform()).collect::<Vec<f64>>();
let [x1, x2, x3, u] = [0, 1, 2, 3].map(&mut column);
let g: Vec<&str> = u.iter().map(|u| ["a", "b", "c"][(3.0 * u) as usize]).collect();
let y: Vec<f64> = (0..n).map(|i| 10.0 * (PI * x1[i] * x2[i]).sin() + 20.0 * (x3[i] - 0.5).powi(2) + rng.normal()).collect();
let table = |rows: std::ops::Range<usize>| -> Result<Table> {
    Table::new().numbers("x1", &x1[rows.clone()])?.numbers("x2", &x2[rows.clone()])?.numbers("x3", &x3[rows.clone()])?.factor("g", &g[rows])
};
let (all, train, test) = (table(0..n)?, table(0..150)?, table(150..n)?);
let (y_train, y_test) = (&y[..150], &y[150..]);
```

## 1. Regression: fit, predict, intervals

```rust
let options = Options::new().seed(1).num_chains(2);                     // defaults: 50 trees, 250 burn-in, 1000 samples
let fit = options.bart_machine(&train, y_train)?;
println!("{}", fit.summary()?);                                         // R's print(), line for line
let y_hat = fit.predict(&test)?;
let ci = fit.calc_credible_intervals(&test, 0.95)?;                          // the interval of f(x) per row
let pi = fit.calc_prediction_intervals(&test, 0.95, None)?;                        // the interval of a new y
assert!(ci.iter().zip(&pi).all(|(c, p)| p.lower <= c.lower && c.upper <= p.upper));
let tested = fit.bart_predict_for_test_data(&test, y_test, 0.5)?;                    // the predictions with their errors
println!("test RMSE {}", tested.regression_errors.unwrap().rmse);
assert_eq!(tested.y_hat.unwrap(), y_hat);
```

## 2. Classification

```rust
let label: Vec<&str> = x1.iter().map(|v| if v + 0.2 * rng.normal() > 0.5 { "high" } else { "low" }).collect();
let classifier = options.bart_machine(&train, Response::target_class(&label[..150], "high")?)?;       // predicts the probability of "high"
let p_high = classifier.predict(&test)?;
assert!(p_high.iter().all(|p| (0.0..=1.0).contains(p)));
println!("{:?}", classifier.predict_class(&test, 0.5)?);
// more than two classes: a multiclass model, rows x classes of probabilities; its multiclass method logit is multinomial logistic regression
let level: Vec<&str> = x1.iter().map(|v| ["low", "mid", "high"][(3.0 * v) as usize]).collect();
let multi = options.clone().num_trees(20).bart_machine_multiclass(&train, &level[..150], &MulticlassOptions::new())?;
let p = multi.predict(&test)?;
assert!((0..p.num_rows()).all(|i| (p.row(i).sum::<f64>() - 1.0).abs() < 1e-9));
let used = multi.investigate_var_importance(CountType::Splits)?; // used.mean: the share of the splits by feature, used.by_forest: by forest (class) and feature
let dependence = multi.pd_plot(&train, "x1", &[0.2, 0.5, 0.8], 0.95, true)?; // averages: values x draws x classes; figure: a panel per class
assert!(dependence.figure.unwrap().png(700, 900, 1.0)?.len() > 1000);
let of_x1 = options.clone().num_trees(20).cov_importance_test_multiclass(&train, &level[..150], &MulticlassOptions::new(), &["x1"], 9)?; // Brier scores
assert!(used.mean.len() == used.features.len() && of_x1.p_value <= 1.0);
```

## 3. Tuning by cross-validation

```rust
let grid = Grid::new().num_trees([20, 50]).k([2.0, 3.0]);
let cv = options.k_fold_cv(&train, y_train, &grid, &Folds::KFolds(5))?;
let best = cv.points[cv.best.expect("an error that is a number")];      // the smallest RMSE of the out-of-fold predictions
println!("{:?}, best {best:?}", cv.oos_error);
let fit_best = options.clone().num_trees(best.num_trees.unwrap()).k(best.k.unwrap()).bart_machine(&train, y_train)?;
println!("{fit_best:?}");
```

R's `bartMachineCV()` does both steps, and can search between the values instead of trying them all:

```rust
let settings = CvOptions::new().num_trees_cvs([20, 50]).k_cvs([2.0, 3.0]).nu_q_cvs([(3.0, 0.9)]).folds(Folds::KFolds(3));
let tuned = options.bart_machine_cv(&train, y_train, &settings)?;
println!("{:?}", tuned.cv_stats);                                       // the settings tried, best first
assert_eq!(tuned.model.num_trees() as f64, tuned.cv_stats["num_trees"].values[0]);   // tuned.model is a model of all rows, like any other
let searched = options.bart_machine_cv(&train, y_train, &settings.search(Search::Random).search_budget(4))?;
println!("{:?}", searched.cv_trials);                                   // also Search::Halving and Search::Bayesopt
// choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
let density = CvOptions::new().num_trees_cvs([20]).k_cvs([2.0]).nu_q_cvs([(3.0, 0.9)]).sample_k_cvs([false, true]).heteroskedastic_cvs([false, true])
    .loss_function(Loss::LogDensity).folds(Folds::KFolds(3));
let by_density = options.bart_machine_regression_cv(&train, y_train, &density)?;    // not bart_machine_cv(), as the best model may be of either kind:
assert!(matches!(by_density.model, AnyModel::Plain(_) | AnyModel::Extended(_)));     // Extended if it is heteroskedastic
println!("{:?}", by_density.cv_stats);                                  // for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigate_var_importance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`var_selection_by_permute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `cov_importance_test`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```rust
let importance = options.investigate_var_importance(&train, y_train, 5, 20, CountType::Splits)?;     // R's investigate_var_importance
println!("{:?} {:?}", importance.features, importance.mean());
let selection = Selection { num_permutations: 20, num_replicates: 5, ..Selection::default() };
let chosen = options.var_selection_by_permute(&train, y_train, selection)?;
println!("selected (local rule): {:?}", chosen.names(&chosen.local));
let test_x3 = options.cov_importance_test(&train, y_train, &["x3"], 20, None)?;                              // R's cov_importance_test
println!("p-value for x3: {}", test_x3.p_value);
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```rust
let selection = SelectionCv { folds: Folds::KFolds(3), num_replicates: 2, num_permutations: 20, ..SelectionCv::default() };
let chosen_cv = options.var_selection_by_permute_cv(&train, y_train, &selection)?;
println!("{:?} {:?}", chosen_cv.best_method, chosen_cv.important_vars_cv);                          // R's var_selection_by_permute_cv
println!("{:?}\n{:?}", fit.get_var_props_over_chain(CountType::Trees)?, fit.split_probabilities()?);
```

## 5. Convergence

```rust
let fit_chains = options.clone().num_chains(4).bart_machine(&train, y_train)?;
println!("{}", fit_chains.summary_held_out(&test, y_test, 0.5)?.text);        // R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
// R's text; a model of three or more classes has it too
println!("{}", fit_chains.bart_machine_convergence_diagnostics(Some(&train), &ConvergenceOptions::new())?);
assert!(fit_chains.plot_convergence_diagnostics(&[])?.sigsqs.is_some());     // also mh_acceptance, num_nodes, tree_depths
println!("{:?}", fit_chains.glance()?);                                  // size, fit and convergence; summary_values has R's summary() list
let constant = HomoskedasticityOptions::new().num_permutations(19).seed(1);
println!("{:?}", fit_chains.check_assumption_homoskedasticity(&train, &constant)?.tests);              // small p-values: ExtendedOptions::heteroskedastic
let time: Vec<f64> = (0..train.num_rows()).map(|i| i as f64).collect();                     // rows in time; also groups and coordinates
let along = IndependenceOptions::new().order(time).tests(["ljung_box", "durbin_watson"]);
println!("{:?}", fit_chains.check_assumption_independence(&along)?.tests);
assert!(fit_chains.check_assumption_error_normality(&NormalityOptions::new())?.test("shapiro_wilk").unwrap().p_value <= 1.0);
```

## 6. Partial dependence

```rust
let values = [0.1, 0.3, 0.5, 0.7, 0.9];
let dependence = fit.pd_plot(&train, "x1", &values, 0.95, true)?;       // averages: values x num_samples; figure: R's plot
let means = reduce(&dependence.averages, Over::Rows, true, false)?;
assert_eq!(means.len(), values.len());
assert!(dependence.figure.unwrap().png(600, 450, 1.0)?.len() > 1000);
```

## 7. R's messages and warnings

```rust
let mut talking = options.clone().num_trees(20).verbose(true).bart_machine(&train, y_train)?;     // prints what R prints before the sampler starts
let extra = table(150..n)?.numbers("extra", vec![1.0; 50])?;
talking.predict(&extra)?;                                               // warns: "extra" was not in the training data and is ignored
talking.set_verbose(false);
assert!(talking.new_data_warning(&extra)?.is_some());                   // the warning as a text
```

## 8. Saving and loading (the file R and every other language reads)

```rust
let path = std::env::temp_dir().join(format!("recipes_{}.bart", std::process::id()));
fit.bart_machine_save(&path)?;                                                       // in R: bart_machine_load(path)
assert_eq!(Model::try_from(bart_machine_load(&path)?)?.predict(&test)?, y_hat);
std::fs::remove_file(&path)?;
```

## 9. Causal effects of a binary treatment

```rust
let z: Vec<f64> = x1.iter().map(|v| f64::from(rng.uniform() < 1.0 / (1.0 + (-3.0 * (v - 0.5)).exp()))).collect();
let y_obs: Vec<f64> = (0..n).map(|i| y[i] + z[i] * (1.0 + 2.0 * x2[i])).collect();                  // effect 1 + 2 x2, average 2
let causal = options.bart_machine_causal(&all, &z, &y_obs, &WrapperOptions::new())?;
println!("{:?}", causal.summary_values()?["estimates"].to_matrix());           // ATE, ATT, ATC by mean, sd, lower, upper
assert_eq!(causal.predict_causal(&test, None, 0.95)?["cate_mean"].values.len(), 50);                // effects at new rows
// many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
let sparser = options.bart_machine_causal(&all, &z, &y_obs, &WrapperOptions::new().sparse_covariates_only(true))?;
println!("{:?}", sparser.summary_values()?["estimates"].to_matrix());
```

## 10. Survival, competing risks and recurrent events

```rust
let time: Vec<f64> = x1.iter().map(|v| (-(1.0 - rng.uniform()).ln() / (v - 2.0).exp() * 10.0).ceil().max(1.0)).collect();
let censor: Vec<f64> = (0..n).map(|_| (5.0 + 55.0 * rng.uniform()).floor()).collect();
let obs_time: Vec<f64> = time.iter().zip(&censor).map(|(t, c)| t.min(*c)).collect();
let event: Vec<i32> = time.iter().zip(&censor).map(|(t, c)| i32::from(t <= c)).collect();
let times = WrapperOptions::new().num_time_points(15);
let survival = options.bart_machine_survival(&all, &obs_time, &event, &times)?;
let curves = survival.predict_survival(&test, None, 0.95)?;                 // survival_mean (times x rows), rmst_mean, median_estimate, ...
println!("{:?}", curves.names().collect::<Vec<_>>());
let ratio = survival.bart_machine_hazard_ratio(&table(150..175)?, &table(175..200)?, 1, 0.95)?;
println!("hazard ratio of two groups of rows: {:?}", ratio["mean"].values.last());
let cause: Vec<i32> = event.iter().zip(&x2).map(|(e, v)| if *e == 0 { 0 } else if *v > 0.5 { 1 } else { 2 }).collect();
let risks = options.bart_machine_competing_risks(&all, &obs_time, &cause, &times)?;
assert_eq!(risks.kind(), Kind::CompetingRisks);
let end_time: Vec<f64> = (0..n).map(|_| (10.0 + 20.0 * rng.uniform()).floor()).collect();
let event_times: Vec<Vec<f64>> =
    (0..n).map(|i| (1..=end_time[i] as usize).filter(|_| rng.uniform() < 0.05 + 0.2 * x1[i]).map(|t| t as f64).collect()).collect();
let recurrent = options.bart_machine_recurrent(&all, &event_times, &end_time, &WrapperOptions::new())?;
let expected = recurrent.predict_recurrent(&test, &event_times[150..], &end_time[150..], 0.95)?;            // new rows need their histories
assert_eq!(expected["expected_mean"].values.len(), 50);
```

## 11. Zeros and positive values: hurdle models

```rust
let mut value = |i: usize| if rng.uniform() < 1.0 / (1.0 + (2.0 - 4.0 * x1[i]).exp()) { (1.0 + x2[i] + 0.5 * rng.normal()).exp() } else { 0.0 };
let amount: Vec<f64> = (0..n).map(&mut value).collect();
let hurdle = options.bart_machine_hurdle(&train, &amount[..150], &WrapperOptions::new())?;
let prediction = hurdle.predict_hurdle(&test, 0.95, None, false)?;              // E(y | x) with intervals, prob_zero, the positive mean
assert!(prediction["prob_zero"].values.iter().all(|p| (0.0..=1.0).contains(p)));
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

`pd_plot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interaction_investigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedastic_cvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```rust
let mixed = options.bart_machine_extended(&train, y_train, &ExtendedOptions::new().linear_covariates(["x3"]).random_intercepts("g"))?;    // as R's arguments
let prediction = mixed.predict(&test, 0.95, false)?;                    // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
assert_eq!(prediction["mean"].values.len(), 50);
println!("the slope of x3: {}", mean(&mixed.get_linear_part()?["beta"].values));
let log_time: Vec<f64> = obs_time.iter().map(|t| t.ln()).collect();     // censored responses (y_upper() for intervals): an accelerated failure time model
let censored: Vec<bool> = event.iter().map(|&e| e == 0).collect();
let aft = options.bart_machine_extended(&all, &log_time, &ExtendedOptions::new().censored(censored))?;
println!("{:?}", aft.bart_machine_aft_survival(&test, &[1.0, 5.0, 10.0], true, None, 0.95, false)?["average_survival_mean"].values);
let ordinal = options.bart_machine_ordinal(&train, &level[..150], &["low", "mid", "high"], &ExtendedOptions::new())?;    // the levels from the lowest
println!("{:?}", ordinal.predict_class(&test, 0.5)?);
let unequal = options.bart_machine_extended(&train, y_train, &ExtendedOptions::new().heteroskedastic(true))?;    // noise that depends on the predictors; variance_prior_sd(0.75) (default 1.5): less
assert_eq!(unequal.bart_machine_get_sd_posterior(&test)?.num_rows(), 50);                           // the draws of its standard deviation
let q90 = options.clone().quantile(0.9).bart_machine_extended(&train, y_train, &ExtendedOptions::new())?;    // not the mean of y; k is 5 by default here
assert!(q90.bart_predict_for_test_data(&test, y_test)?.errors.check_loss > 0.0);                 // instead of the RMSE; no prediction intervals:
// models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
let free = options.clone().nonparametric_errors(true).bart_machine_extended(&train, y_train, &ExtendedOptions::new())?;    // errors of any distribution
assert_eq!(free.get_error_density(None, 0.95)?["density"].values.len(), 201);                       // at "grid"; the prediction intervals are of it too
```

## 13. A Bayesian causal forest

```rust
let forest = Options::for_bcf().num_trees(50).num_burn_in(250).seed(1).bart_machine_bcf(&all, &z, &y_obs, &BcfOptions::new())?;    // R's bart_machine_bcf
println!("{}\n{:?}", forest.summary()?, forest.summary_values()?["estimates"].to_matrix());    // ATE, ATT, ATC by mean, sd, lower, upper
assert_eq!(forest.bcf_effects(&test, None, 0.95)?["cate_mean"].values.len(), 50);
```

## 14. Counts: Poisson and negative binomial models

```rust
let years: Vec<f64> = (0..n).map(|_| 1.0 + 3.0 * rng.uniform()).collect();        // the exposure: the time, or the population, of a count
let claims: Vec<f64> = (0..n).map(|i| (years[i] * (x1[i] + x2[i]).exp() + rng.uniform()).floor()).collect();
let own = WrapperOptions::new().family(CountFamily::NegativeBinomial).exposure(years[..150].to_vec());
let counts = options.bart_machine_count(&train, &claims[..150], &own)?;
let prediction = counts.predict_count(&test, Some(&[10.0]), 0.95, false)?;       // of a new count over 10 years: mean, lower, upper, pi_lower, ...
assert!(prediction["mean"].values.iter().zip(&prediction["pi_upper"].values).all(|(mean, upper)| mean <= upper));
```

## 15. Checking a model before its numbers are reported

A passed `check_calibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic(true)`, recipe 12).

```rust
let calibration = fit.check_calibration(&train, &CalibrationOptions::new().new_data(&test).new_y(y_test))?;    // without new data: cross-validation
println!("{calibration}");                                                  // R's text; small p-values: the prediction intervals are wrong
let density = fit.log_predictive_density(&train, &LogPredictiveDensityOptions::new().new_data(&test).new_y(y_test))?;    // larger is better
let largest = Statistic::function("largest", |y| y.iter().copied().fold(f64::MIN, f64::max));                   // a statistic of your own
let simulated = fit.check_posterior_predictive(&train, &PosteriorPredictiveOptions::new().statistics(["mean".into(), largest]).num_draws(200))?;
let regions = fit.check_systematic_error_regions(&train, &SystematicErrorRegionsOptions::new().new_data(&test).new_y(y_test))?;
let mut lowest_first: Vec<usize> = (0..50).collect();
lowest_first.sort_by(|&i, &j| (y_test[i] - regions.errors[i]).total_cmp(&(y_test[j] - regions.errors[j])));   // by the prediction
for quarter in lowest_first.chunks(13) {                                   // the share of y inside its 90% interval, by quarter of the prediction, from the lowest
    print!("{:.2} ", quarter.iter().filter(|&&i| (calibration.pit[i] - 0.5).abs() <= 0.45).count() as f64 / quarter.len() as f64);
}
println!();
let far = fit.check_extrapolation(&train, &test, &ExtrapolationOptions::new())?;                 // far.table.flagged: rows unlike the training data
println!("{density}\n{simulated}\n{regions}\n{:?}", far.table.flagged);
let new = SurvivalPredictionsOptions::new().new_data(&all).new_time(obs_time.clone()).new_event(event.clone());    // better: data not used for the fit
println!("{}", survival.check_survival_predictions(&all, &new)?);                                // Brier score, risk groups, curves
let of_effects = causal.check_causal_assumptions(&all, &CausalAssumptionsOptions::new().propensity(CheckedPropensity::Model))?;
println!("{of_effects}");                                                   // overlap, balance, sensitivity to an unobserved confounder
assert!(calibration.figure.is_some() && of_effects.figures.is_some());      // R's plots, as Figure
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `bart_machine_no_wait` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bart_machine_stop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bart_machine_wait` fails.
The other functions that build a model have such a method too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```rust
let build = options.clone().num_samples(1_000_000).bart_machine_no_wait(&train, y_train)?;
while build.bart_machine_progress_with(false)?.num_samples_completed < 1000 {       // false: without the convergence, which takes longer
    std::thread::sleep(std::time::Duration::from_millis(10));                       // or other work
}
println!("{build}");                                                                // how far it is, as text
let so_far = build.bart_machine_progress()?;                                        // also time_remaining_estimate (minutes), convergence (R-hat so far), done
println!("{} {:?}", so_far.progress, so_far.sampling_error);
build.bart_machine_stop()?;                                                         // enough; leave it out for all draws
let early = build.bart_machine_wait()?;                                             // waits for the end, and gives the model
assert!(early.num_samples() > 0 && early.num_samples() < 1_000_000 && early.predict(&test)?.len() == y_test.len());
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `use_missing_data` a missing value is an error, but in
`bart_machine_bcf`, which has no such option and predicts missing covariates from the others by default.
`missing_indicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```rust
let holed: Vec<f64> = x1.iter().map(|&v| if rng.uniform() < 0.2 { f64::NAN } else { v }).collect();      // NaN is missing
let holed_rows = |rows: std::ops::Range<usize>| -> Result<Table> { Table::new().numbers("x1", &holed[rows.clone()])?.numbers("x2", &x2[rows.clone()])?.factor("g", &g[rows]) };
let of_missing = options.clone().use_missing_data(true).missing_indicators(true).bart_machine(&holed_rows(0..150)?, y_train)?;
println!("{:?}", of_missing.feature_names());                            // M_x1 is the indicator
assert!(of_missing.predict(&holed_rows(150..n)?)?.iter().all(|v| v.is_finite()));                    // new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `response_transform(ResponseTransform::Log)` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```rust
let price: Vec<f64> = (0..n).map(|i| (1.0 + 2.0 * x1[i] + x2[i] + 0.3 * rng.normal()).exp()).collect();
let of_log = options.clone().response_transform(ResponseTransform::Log);
let log_model = of_log.bart_machine_extended(&train, &price[..150], &ExtendedOptions::new())?;
let of_price = log_model.predict(&test, 0.95, false)?;   // mean (of price, not of its logarithm), ...
assert!(of_price["mean"].values.iter().chain(&of_price["prediction_lower"].values).all(|&v| v > 0.0));
for (name, o) in [("log", &of_log), ("none", &options)] {               // both errors are on the scale of price
    println!("{name}: {}", o.k_fold_cv(&all, &price, &Grid::new(), &Folds::KFolds(3))?.regression_errors[0].rmse);
}
let median = log_model.predict_via(&test, 0.95, false, SummarizePosteriorVia::Median)?;
assert!(median["y_hat"].values.iter().all(|&v| v > 0.0));
// with heteroskedastic(true) as well always take the median of the draws, also in k_fold_cv_via and bart_predict_for_test_data_via: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```rust
let pairs = options.interaction_investigator(&train, y_train, 3, 20)?;  // 3 models of 20 trees; mean: features x features, the upper triangle
let p = pairs.features.len();
let mut counts: Vec<(f64, &str, &str)> = (0..p).flat_map(|i| (i..p).map(move |j| (i, j)))
    .map(|(i, j)| (pairs.mean.column(j)[i], pairs.features[i].as_str(), pairs.features[j].as_str())).collect();
counts.sort_by(|a, b| b.0.total_cmp(&a.0));
println!("{:?}", &counts[..3]);                                         // the pairs that are split on together most often. Counts, no test
// x1 and x2 may interact, the others only add up; a group per column gives an additive model
let constrained = options.clone().interaction_constraints([vec!["x1", "x2"], vec!["x3"], vec!["g"]]);
// prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
// default the data change them (sparse(true)); sparse(false) keeps them as they are
let weighted = options.clone().cov_prior_vec([3.0, 3.0, 1.0, 1.0]).sparse(false);
for o in [constrained, weighted] {
    println!("test RMSE {}", o.bart_machine(&train, y_train)?.bart_predict_for_test_data(&test, y_test, 0.5)?.regression_errors.unwrap().rmse);
}
let linear = options.linearity_test(&train, y_train, 20, None)?;
println!("{}", linear.p_value);                                         // small: y depends on x in a way that a linear model misses. Large: a linear model may do
assert!(linear.p_value > 0.0 && linear.p_value <= 1.0);
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```rust
let draws = fit.bart_machine_get_posterior(&test)?;                     // rows x draws of f(x)
let mut difference: Vec<f64> = draws.row(0).zip(draws.row(1)).map(|(a, b)| a - b).collect();
difference.sort_by(f64::total_cmp);
let size = difference.len();
println!("{} {}", difference[size / 40], difference[size - 1 - size / 40]);                          // a 95% credible interval of f(row 0) - f(row 1)
println!("{}", difference.iter().filter(|&&v| v > 0.0).count() as f64 / size as f64);                // the posterior probability that f(row 0) is the larger
let several = options.bart_machine_arr(&train, y_train, 3)?;            // 3 models of the same data: predictions that depend less on the seed
let averaged = predict_bart_machine_arr(&several.iter().collect::<Vec<_>>(), &test)?;                // for intervals use num_chains(4) instead: more draws of one model
let weights = fit.get_projection_weights(&train, None, Some(&table(150..153)?))?;                    // new rows x training rows: how much each counts in a prediction
let mut order: Vec<(usize, f64)> = weights.row(0).copied().enumerate().collect();
order.sort_by(|a, b| b.1.total_cmp(&a.1));
println!("{:?}", &order[..5]);                                          // the training rows that the prediction of the first row leans on most
assert!(draws.num_rows() == 50 && averaged.len() == 50 && weights.num_rows() == 3 && weights.num_columns() == 150);
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```rust
set_bart_machine_gpu("auto")?;                                          // or "nvidia", "amd", "intel", "apple"; for all models of the process
println!("{:?}", bart_machine_gpu_devices()?);                          // the GPUs found: empty without the library
let y_hat_gpu = fit.predict(&test)?;
println!("{}", bart_machine_gpu_status()?);                             // the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
set_bart_machine_gpu("off")?;                                           // the default
assert!(y_hat_gpu.iter().zip(&fit.predict(&test)?).all(|(a, b)| (a - b).abs() < 1e-4));
```
