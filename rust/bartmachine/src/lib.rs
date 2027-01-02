//! Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose posterior distribution gives
//! predictions with intervals, the importance of variables and more.
//!
//! This crate is a thin, safe layer over the C++ engine of [bartMachine](https://github.com/kapelner/bartMachine), which the build script compiles.
//!
//! ```
//! use bartmachine::{Options, Table};
//!
//! let x: Vec<f64> = (0..100).map(|i| f64::from(i) / 100.0).collect();
//! let group: Vec<&str> = (0..100).map(|i| if i % 3 == 0 { "a" } else { "b" }).collect();
//! let y: Vec<f64> = x.iter().zip(&group).map(|(x, g)| 5.0 * x + if *g == "a" { 2.0 } else { 0.0 }).collect();
//!
//! let table = Table::new().numbers("x", &x)?.factor("group", &group)?;
//! let model = Options::new().num_chains(2).seed(1).bart_machine(&table, &y)?;
//!
//! let new = Table::new().numbers("x", vec![0.5])?.factor("group", &["a"])?;
//! let mean = model.predict(&new)?[0];
//! let interval = model.calc_prediction_intervals(&new, 0.95, None)?[0];
//! assert!((mean - 4.5).abs() < 0.3);
//! assert!(interval.lower < mean && mean < interval.upper);
//! # Ok::<(), bartmachine::Error>(())
//! ```
//!
//! The [`guide`] goes through all of it with an example.
//!
//! | | |
//! |---|---|
//! | data | [`Table`], [`Response`] |
//! | models | [`Options::bart_machine`], [`Model`] |
//! | models built on the fits | [`Options::bart_machine_causal`], [`Options::bart_machine_survival`], [`Options::bart_machine_competing_risks`], [`Options::bart_machine_recurrent`], [`Options::bart_machine_hurdle`], [`Options::bart_machine_count`], [`WrapperModel`], [`Results`] |
//! | three or more classes | [`Options::bart_machine_multiclass`], [`Options::bart_machine_classes`], [`MulticlassModel`] |
//! | linear parts, random intercepts, censored and ordinal responses, unequal noise | [`Options::bart_machine_extended`], [`Options::bart_machine_ordinal`], [`ExtendedOptions`], [`ExtendedModel`] |
//! | the logarithm of the response | [`Options::response_transform`], [`ResponseTransform`] |
//! | a quantile of the response | [`Options::quantile`], [`ExtendedModel::quantile`], [`ExtendedModel::bart_predict_for_test_data`], [`QuantileErrors`] |
//! | errors that are not normal | [`Options::nonparametric_errors`], [`ErrorPrior`], [`ExtendedModel::get_error_density`] |
//! | Bayesian causal forests | [`Options::bart_machine_bcf`], [`Options::for_bcf`], [`BcfOptions`], [`BcfModel`] |
//! | building in the background | [`Options::bart_machine_no_wait`], [`Options::bart_machine_cv_no_wait`] and the others that end in `_no_wait`, [`BartMachineBuild`], [`BuildProgress`] |
//! | any model file | [`bart_machine_load`], [`from_bytes`], [`Kind`] |
//! | tuning | [`Options::k_fold_cv`], [`Options::k_fold_cv_extended`], [`Options::bart_machine_cv`], [`Options::bart_machine_regression_cv`], [`Options::bart_machine_multiclass_cv`], [`Options::bart_machine_extended_cv`], [`CvOptions`], [`Search`] |
//! | tests and selection | [`Options::cov_importance_test`], [`Options::linearity_test`], [`Options::var_selection_by_permute`], [`Options::var_selection_by_permute_cv`] |
//! | R's messages and warnings | [`Options::verbose`], [`Options::fit_messages`], [`Model::new_data_warning`] |
//! | what the trees use | [`Model::get_var_props_over_chain`], [`Model::get_var_counts_over_chain`], [`CountType`], [`Model::split_probabilities`] |
//! | convergence | [`Model::bart_machine_convergence_diagnostics`], [`MulticlassModel::bart_machine_convergence_diagnostics`], [`ExtendedModel::bart_machine_convergence_diagnostics`], [`ConvergenceDiagnostics`], [`Model::convergence`] |
//! | a multiclass model's features | [`MulticlassModel::pd_plot`], [`MulticlassModel::investigate_var_importance`], [`Options::cov_importance_test_multiclass`] |
//! | the assumptions about the noise | [`Model::check_assumption_homoskedasticity`], [`Model::check_assumption_independence`], [`Model::check_assumption_error_normality`] |
//! | the checks of a fitted model | [`Model::check_calibration`], [`Model::log_predictive_density`], [`Model::check_posterior_predictive`], [`Model::check_systematic_error_regions`], [`Model::check_extrapolation`], [`WrapperModel::check_survival_predictions`], [`WrapperModel::check_causal_assumptions`] |
//! | a model as numbers | [`Model::summary_values`], [`Model::glance`], [`Model::tidy`], [`WrapperModel::tidy`], [`WrapperModel::augment`] |
//! | the trees' nodes | [`Model::extract_raw_node_data`], [`Model::leaves`], [`Model::node_prediction_training_data_indices`], [`Model::get_projection_weights`], [`dummify_data`], [`ols_residuals`] |
//! | errors at new data | [`Model::bart_predict_for_test_data`], [`MulticlassModel::bart_predict_for_test_data`] |
//! | plots | [`Model::plot_convergence_diagnostics`], [`Model::pd_plot`], [`plot`], [`Figure`] |
//! | long calls | [`Options::progress`], [`Stop`] |
//!
//! # Indexing
//!
//! Every index the crate takes or returns counts from 0, as Rust does: samples, trees, nodes (0 is the root), features, leaves, the folds of
//! [`Folds::FoldsVec`] and of the results of cross-validation, and the rows and chains of [`Model::bart_machine_convergence_diagnostics`]. The depth of a node is a count, 0 at the root. R's printed text
//! of the convergence diagnostics numbers rows from 1, as R does.
//!
//! # Features
//!
//! - `openmp` (default): several threads, if the C++ compiler has OpenMP. Without it every call uses one thread; the results are the same.
//! - `image`: [`Figure::to_image`] gives plots as an `RgbaImage` of the crate [image](https://docs.rs/image).
//! - `ndarray`: tables from, and matrices to, arrays of the crate [ndarray](https://docs.rs/ndarray).
#![warn(missing_debug_implementations)]

mod background;
mod checks;
mod diagnostics;
mod engine;
mod error;
mod errors;
mod extended;
mod held_out;
mod matrix;
mod model;
mod model_checks;
mod multiclass;
mod options;
mod ordinal;
pub mod plot;
mod run;
mod table;
mod tuning;
mod wrappers;

pub use background::{BartMachineBuild, BuildConvergence, BuildDiagnostics, BuildDraws, BuildProgress, WatchedProgress};
pub use checks::{
    bart_machine_build_info, bart_machine_gpu_devices, bart_machine_gpu_status, set_bart_machine_gpu, AssumptionChecks, AssumptionTest, AverageEffect, FeatureUse, Glance, GpuDevice, HomoskedasticityOptions, IndependenceOptions, NormalityOptions, Residuals, SummaryValues,
    UnitEffect,
};
pub use diagnostics::{dummify_data, ols_residuals, permutation_stop_after, ConvergenceDiagnostics, ConvergenceOptions};
pub use engine::{engine_version, Stop};
pub use error::{Error, Result};
pub use errors::{classification_errors, regression_errors, ClassificationErrors, QuantileErrors, RegressionErrors};
pub use extended::{BcfModel, BcfOptions, ExtendedModel, ExtendedOptions, OrdinalLink, QuantileTestPredictions};
pub use held_out::HeldOutSummary;
pub use matrix::{mean, reduce, Matrix, Over};
pub use model::{predict_bart_machine_arr, Convergence, CountType, Interval, Model, PartialDependence, TestPredictions, TrainingColumn};
pub use model_checks::{
    CalibrationBins, CalibrationCheck, CalibrationCoverage, CalibrationHistogram, CalibrationOptions, CalibrationTests, CausalAssumptionsCheck,
    CausalAssumptionsFigures, CausalAssumptionsOptions, CausalBalance, CausalBenchmarks, CausalOverlap, CausalSensitivity, CheckProgress, CheckedPropensity,
    CoverageByPrediction, ErrorRegionsTable, Estimand, ExtrapolationCheck, ExtrapolationOptions, ExtrapolationTable, LogDensityTable, LogPredictiveDensity,
    LogPredictiveDensityOptions, PosteriorPredictiveCheck, PosteriorPredictiveOptions, PosteriorPredictiveTable, Predictions, RiskGroups, Statistic,
    SurvivalBrier, SurvivalCurves, SurvivalPredictionsCheck, SurvivalPredictionsFigures, SurvivalPredictionsOptions, SurvivalSummary, SystematicErrorRegions,
    SystematicErrorRegionsOptions,
};
pub use multiclass::{MulticlassImportance, MulticlassMethod, MulticlassModel, MulticlassOptions, MulticlassPartialDependence, MulticlassTestPredictions};
pub use options::{ErrorPrior, Options, ResponseTransform, VarianceEstimate};
pub use ordinal::{OrdinalCrossValidation, OrdinalPartialDependence};
pub use plot::{ConvergencePlots, Figure};
pub use run::{Folds, Grid, GridPoint, PermutationTest, ReplicateInclusion, ReplicateInteractions, RmseByNumTrees, Run, SelectedVariables, Selection};
pub use table::{IntoNumbers, Response, Table};
pub use tuning::{
    permutations_warning, unreliable_means_warning, ConfusionMatrix, CrossValidation, CvClassificationErrors, CvFit, CvOptions, Loss, Search, SelectedVariablesCv, SelectionCv,
    SelectionRule, SummarizePosteriorVia,
};
pub use wrappers::{bart_machine_load, from_bytes, AnyModel, CountFamily, Kind, NamedArray, OverlapRule, Propensity, Results, Role, WrapperModel, WrapperOptions};

/// The counterpart of R's vignette, *bartMachine: Machine Learning with Bayesian Additive Regression Trees*: its sections, data, settings and seeds
/// with this crate, and the same numbers. It is `rust/docs/vignette.md` in the repository, which GitHub shows with its mathematics:
/// <https://github.com/kapelner/bartMachine/blob/master/rust/docs/vignette.md>. Its code is the test `tests/vignette.rs` of the repository, which
/// compares every number it prints with R's (`cargo test --release --test vignette -- --ignored`).
pub mod vignette {}

#[doc = include_str!("../docs/guide.md")]
pub mod guide {
    /// The data of the guide
    #[derive(Debug, Clone)]
    pub struct Data {
        pub x1: Vec<f64>,
        pub x2: Vec<f64>,
        pub x3: Vec<f64>,
        pub x4: Vec<f64>,
        pub region: Vec<&'static str>,
        pub y: Vec<f64>,
    }

    /// 200 rows made without a random number generator, so that they are the same everywhere: multiples of irrational numbers, of which only the
    /// part after the point is kept. `y = 10 x1 x2 + 20 (x3 - 0.5)^2 + 2 [region is south] + noise`; `x4` has no effect.
    pub fn data() -> Data {
        let part = |i: usize, by: f64| (i as f64 * by).fract();
        let rows = 1..=200;
        let x1: Vec<f64> = rows.clone().map(|i| part(i, 0.6180339887)).collect();
        let x2: Vec<f64> = rows.clone().map(|i| part(i, 0.7548776662)).collect();
        let x3: Vec<f64> = rows.clone().map(|i| part(i, 0.5698402910)).collect();
        let x4: Vec<f64> = rows.clone().map(|i| part(i, 0.4142135623)).collect();
        let region: Vec<&str> = rows.clone().map(|i| ["north", "south", "east"][i % 3]).collect();
        let noise = |i: usize| 0.6 * (part(i, 0.3247179572) + part(i, 0.2207440846) + part(i, 0.8191725134) - 1.5);
        let y = (0..200)
            .map(|i| 10.0 * x1[i] * x2[i] + 20.0 * (x3[i] - 0.5) * (x3[i] - 0.5) + if region[i] == "south" { 2.0 } else { 0.0 } + noise(i + 1))
            .collect();
        Data { x1, x2, x3, x4, region, y }
    }
}
