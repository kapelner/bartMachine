//! R's checks of fitted models (bartMachine 2.4.0): `check_calibration()` and its relatives. The engine makes every number, text and figure.

use crate::engine::{c_text, check, int, text, with_progress, ProgressFunction, RawTable};
use crate::error::{invalid, Result};
use crate::held_out::labels_of;
use crate::model::text_of;
use crate::plot::{self, Figure};
use crate::wrappers::RawResults;
use crate::{BcfModel, ExtendedModel, Matrix, Model, MulticlassModel, Response, Table, WrapperModel};
use bartmachine_sys as ffi;
use std::ffi::{c_void, CString};
use std::ops::ControlFlow;
use std::rc::Rc;

// ---- the options

/// The function that a check tells the share done, from 0 to 1, and that stops it with `Break`: the check then gives [`Error::Interrupted`](crate::Error)
#[derive(Clone)]
pub struct CheckProgress<'a>(Rc<dyn Fn(f64) -> ControlFlow<()> + 'a>);

impl std::fmt::Debug for CheckProgress<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("CheckProgress")
    }
}

/// Sets what the checks that can predict by cross-validation have in common
trait Shared<'a> {
    fn shared(&self, call: &mut Call<'a>) -> Result<()>;
}

macro_rules! options {
    ($(#[$doc:meta])* $name:ident { $($(#[$field_doc:meta])* $field:ident: $type:ty = $default:expr, ($value:ident: $given:ty) => $set:expr;)* }) => {
        $(#[$doc])*
        #[derive(Debug, Clone)]
        #[non_exhaustive]
        pub struct $name<'a> {
            $($(#[$field_doc])* pub $field: $type,)*
            /// The number of folds of the cross-validation, where there are no new data (5); `f64::INFINITY` for leave-one-out
            pub k_folds: f64,
            /// The fold of every training row in the place of random ones: any numbers, equal for the rows of a fold
            pub folds_vec: Option<Vec<i32>>,
            /// The seed of what is random; `None` for a fresh one
            pub seed: Option<i32>,
            /// The progress function; it takes the place of R's `verbose`
            pub progress: Option<CheckProgress<'a>>,
        }

        impl Default for $name<'_> {
            fn default() -> Self {
                $name { $($field: $default,)* k_folds: 5.0, folds_vec: None, seed: None, progress: None }
            }
        }

        impl<'a> $name<'a> {
            /// R's defaults
            pub fn new() -> Self {
                Self::default()
            }
            $(
                #[doc = concat!("Sets `", stringify!($field), "`.")]
                #[must_use]
                pub fn $field(mut self, $value: $given) -> Self {
                    self.$field = $set;
                    self
                }
            )*
            /// Sets `k_folds`.
            #[must_use]
            pub fn k_folds(mut self, k_folds: impl Into<f64>) -> Self {
                self.k_folds = k_folds.into();
                self
            }
            /// Sets `folds_vec`.
            #[must_use]
            pub fn folds_vec(mut self, folds_vec: impl Into<Vec<i32>>) -> Self {
                self.folds_vec = Some(folds_vec.into());
                self
            }
            /// Sets `seed`.
            #[must_use]
            pub fn seed(mut self, seed: i32) -> Self {
                self.seed = Some(seed);
                self
            }
            /// Sets `progress`. A [`Stop`](crate::Stop) ends a check too.
            #[must_use]
            pub fn progress(mut self, function: impl Fn(f64) -> ControlFlow<()> + 'a) -> Self {
                self.progress = Some(CheckProgress(Rc::new(function)));
                self
            }
        }

        impl<'a> Shared<'a> for $name<'a> {
            fn shared(&self, call: &mut Call<'a>) -> Result<()> {
                call.options.k_folds = self.k_folds;
                if let Some(folds) = &self.folds_vec {
                    (call.options.folds_vec, call.options.num_folds_vec) = call.integers(folds)?;
                }
                call.options.has_seed = self.seed.is_some().into();
                call.options.seed = self.seed.unwrap_or(0);
                call.progress = self.progress.as_ref().map(|p| {
                    let function = p.0.clone();
                    Box::new(move |share| function(share)) as ProgressFunction<'a>
                });
                Ok(())
            }
        }
    };
}

options! {
/// The settings of `check_calibration`, with R's defaults
CalibrationOptions {
    /// Data that the model was not fitted to, with `new_y`; without them each fold of the training data is predicted by a model of the others
    new_data: Option<&'a Table<'a>> = None, (table: &'a Table<'a>) => Some(table);
    /// The response of `new_data`: numbers, or the labels of a classification, ordinal or multiclass model by [`Response::test_classes`]
    new_y: Option<Response<'a>> = None, (y: impl Into<Response<'a>>) => Some(y.into());
    /// Of a count model: the exposure of every row of `new_data`, or one for all
    new_exposure: Option<Vec<f64>> = None, (exposure: impl Into<Vec<f64>>) => Some(exposure.into());
    /// Of a model with censored responses: the upper ends of the responses of `new_data`, infinite for a right-censored one; `None`: all are observed
    new_y_upper: Option<Vec<f64>> = None, (upper: impl Into<Vec<f64>>) => Some(upper.into());
    /// The number of bins of the histogram, or of the probabilities (10)
    num_bins: usize = 10, (bins: usize) => bins;
    /// The number of groups by the size of the prediction, for the coverage in each (4); not of classes
    num_groups: usize = 4, (groups: usize) => groups;
    /// The level of the prediction intervals whose coverage is given by group (0.9)
    coverage_level: f64 = 0.9, (level: f64) => level;
    /// The level of the intervals (0.95)
    conf_level: f64 = 0.95, (level: f64) => level;
    /// Whether to draw R's figure (true, as in R), a member of the result
    plot: bool = true, (plot: bool) => plot;
}}

options! {
/// The settings of `log_predictive_density`, with R's defaults
LogPredictiveDensityOptions {
    /// Data that the model was not fitted to, with `new_y`; without them each fold of the training data is predicted by a model of the others
    new_data: Option<&'a Table<'a>> = None, (table: &'a Table<'a>) => Some(table);
    /// The response of `new_data`: numbers, or the labels of a classification, ordinal or multiclass model by [`Response::test_classes`]
    new_y: Option<Response<'a>> = None, (y: impl Into<Response<'a>>) => Some(y.into());
    /// Of a count model: the exposure of every row of `new_data`, or one for all
    new_exposure: Option<Vec<f64>> = None, (exposure: impl Into<Vec<f64>>) => Some(exposure.into());
    /// Of a model with censored responses: the upper ends of the responses of `new_data`, infinite for a right-censored one; `None`: all are observed
    new_y_upper: Option<Vec<f64>> = None, (upper: impl Into<Vec<f64>>) => Some(upper.into());
}}

options! {
/// The settings of `check_posterior_predictive`, with R's defaults
PosteriorPredictiveOptions {
    /// What to compute of the responses and of every simulated set: R's names `mean`, `variance`, `skewness`, `min`, `max` and `share_zeros`, and functions of
    /// yours ([`Statistic::function`]); empty for R's choice
    statistics: Vec<Statistic<'a>> = Vec::new(), (statistics: impl IntoIterator<Item = impl Into<Statistic<'a>>>) => statistics.into_iter().map(Into::into).collect();
    /// Whether the sets are simulated by the model itself or by the models of a cross-validation
    predictions: Predictions = Predictions::InSample, (predictions: Predictions) => predictions;
    /// The number of simulated sets (1000)
    num_draws: usize = 1000, (draws: usize) => draws;
    /// The level of the intervals (0.95)
    conf_level: f64 = 0.95, (level: f64) => level;
    /// Whether to draw R's figure (true, as in R), a member of the result
    plot: bool = true, (plot: bool) => plot;
}}

options! {
/// The settings of `check_survival_predictions`, with R's defaults
SurvivalPredictionsOptions {
    /// Data that the model was not fitted to, with `new_time` and `new_event`; without them each fold of the training data is predicted by a model of the others
    new_data: Option<&'a Table<'a>> = None, (table: &'a Table<'a>) => Some(table);
    /// The time of the event or of the censoring of every row of `new_data`
    new_time: Option<Vec<f64>> = None, (time: impl Into<Vec<f64>>) => Some(time.into());
    /// 1 for an event at that time, 0 for a censored one
    new_event: Option<Vec<i32>> = None, (event: impl Into<Vec<i32>>) => Some(event.into());
    /// The times at which to compare, increasing; `None` to choose them from the data
    times: Option<Vec<f64>> = None, (times: impl Into<Vec<f64>>) => Some(times.into());
    /// The number of groups of the predicted risk (3)
    num_groups: usize = 3, (groups: usize) => groups;
    /// Of a regression with censored responses: whether it is of the logarithm of the time (true)
    log_scale: bool = true, (log_scale: bool) => log_scale;
    /// The level of the intervals (0.95)
    conf_level: f64 = 0.95, (level: f64) => level;
    /// Whether to draw R's figures (true, as in R), a member of the result
    plot: bool = true, (plot: bool) => plot;
}}

options! {
/// The settings of `check_causal_assumptions`, with R's defaults
CausalAssumptionsOptions {
    /// Whose average effect
    estimand: Estimand = Estimand::Ate, (estimand: Estimand) => estimand;
    /// The propensity scores to check
    propensity: CheckedPropensity = CheckedPropensity::OutOfFold, (propensity: CheckedPropensity) => propensity;
    /// The level of the intervals; `None` for that of the model
    conf_level: Option<f64> = None, (level: f64) => Some(level);
    /// Whether to draw R's figures (true, as in R), a member of the result
    plot: bool = true, (plot: bool) => plot;
}}

options! {
/// The settings of `check_systematic_error_regions`, with R's defaults
SystematicErrorRegionsOptions {
    /// Data that the model was not fitted to, with `new_y`; without them each fold of the training data is predicted by a model of the others
    new_data: Option<&'a Table<'a>> = None, (table: &'a Table<'a>) => Some(table);
    /// The response of `new_data`: numbers, or the labels of a classification, ordinal or multiclass model by [`Response::test_classes`]
    new_y: Option<Response<'a>> = None, (y: impl Into<Response<'a>>) => Some(y.into());
    /// Of a count model: the exposure of every row of `new_data`, or one for all
    new_exposure: Option<Vec<f64>> = None, (exposure: impl Into<Vec<f64>>) => Some(exposure.into());
    /// Other columns to search in than those of the model, a row per record
    search_in: Option<&'a Table<'a>> = None, (table: &'a Table<'a>) => Some(table);
    /// The depth of the tree of regions (2)
    max_depth: usize = 2, (depth: usize) => depth;
    /// The fewest records of a region; `None` for the larger of 10 and 5% of the records
    min_size: Option<usize> = None, (size: usize) => Some(size);
    /// The number of random sign flips of the errors for the p-values (199)
    num_sign_flips: usize = 199, (flips: usize) => flips;
    /// The level of the intervals (0.95)
    conf_level: f64 = 0.95, (level: f64) => level;
    /// Whether to draw R's figure (true, as in R), a member of the result
    plot: bool = true, (plot: bool) => plot;
}}

/// The settings of `check_extrapolation`, with R's default
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct ExtrapolationOptions {
    /// Whether to draw R's figure (true, as in R), a member of the result
    pub plot: bool,
}

impl Default for ExtrapolationOptions {
    fn default() -> Self {
        ExtrapolationOptions { plot: true }
    }
}

impl ExtrapolationOptions {
    /// R's defaults
    pub fn new() -> Self {
        Self::default()
    }
    /// Sets `plot`.
    #[must_use]
    pub fn plot(mut self, plot: bool) -> Self {
        self.plot = plot;
        self
    }
}

/// R's argument `predictions` of `check_posterior_predictive`
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Predictions {
    /// R's `"in_sample"`, the default
    #[default]
    InSample,
    /// R's `"out_of_fold"`
    OutOfFold,
}

/// Whose average effect `check_causal_assumptions` weights the units for
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Estimand {
    /// All units (R's `"ATE"`, the default)
    #[default]
    Ate,
    /// The treated units (`"ATT"`)
    Att,
    /// The control units (`"ATC"`)
    Atc,
}

/// The propensity scores that `check_causal_assumptions` checks
#[derive(Debug, Clone, PartialEq, Default)]
pub enum CheckedPropensity {
    /// R's default: predicted by cross-validation, or the scores that the model was given
    #[default]
    OutOfFold,
    /// One score per training row, above 0 and below 1
    Given(Vec<f64>),
    /// Those of the model's own propensity forest (R's `"model"`)
    Model,
}

/// A statistic of the responses for `check_posterior_predictive`: a name of R's (`"mean".into()`) or a function of yours
#[derive(Clone)]
pub struct Statistic<'a> {
    what: What<'a>,
    name: Option<String>,
}

#[derive(Clone)]
enum What<'a> {
    Named(String),
    Function(Rc<dyn Fn(&[f64]) -> f64 + 'a>),
}

impl<'a> Statistic<'a> {
    /// A function of the responses, or of a simulated set of them, which must not give NaN
    pub fn function(name: &str, function: impl Fn(&[f64]) -> f64 + 'a) -> Self {
        Statistic { what: What::Function(Rc::new(function)), name: Some(name.to_string()) }
    }
    /// A function without a name; R's name for it is then `statistic_1` or alike
    pub fn unnamed(function: impl Fn(&[f64]) -> f64 + 'a) -> Self {
        Statistic { what: What::Function(Rc::new(function)), name: None }
    }
    /// Gives the statistic a name in the results.
    #[must_use]
    pub fn called(mut self, name: &str) -> Self {
        self.name = Some(name.to_string());
        self
    }
}

impl From<&str> for Statistic<'_> {
    fn from(name: &str) -> Self {
        Statistic { what: What::Named(name.to_string()), name: None }
    }
}

impl From<String> for Statistic<'_> {
    fn from(name: String) -> Self {
        Statistic { what: What::Named(name), name: None }
    }
}

impl std::fmt::Debug for Statistic<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let what = match &self.what {
            What::Named(name) => name.as_str(),
            What::Function(_) => "a function",
        };
        f.debug_struct("Statistic").field("what", &what).field("name", &self.name).finish()
    }
}

// ---- the results

/// Finished or unfinished results of a check, which the texts and the figures are made of
struct Handle(RawResults);

// SAFETY: the engine only reads results after it has made them, and only Drop frees them
unsafe impl Send for Handle {}
unsafe impl Sync for Handle {}

impl std::fmt::Debug for Handle {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("results")
    }
}

impl Handle {
    fn names(&self) -> impl Iterator<Item = (i32, String)> + '_ {
        (0..unsafe { ffi::bart_results_count(self.0.as_ptr()) }).map(|i| (i, text(unsafe { ffi::bart_results_name(self.0.as_ptr(), i) })))
    }
    fn place(&self, name: &str) -> Option<i32> {
        self.names().find(|(_, n)| n == name).map(|(i, _)| i)
    }
    /// The numbers of this name; none if there is no such result
    fn numbers(&self, name: &str) -> &[f64] {
        let Some(i) = self.place(name) else { return &[] };
        unsafe {
            let (length, values) = (ffi::bart_results_length(self.0.as_ptr(), i).max(0) as usize, ffi::bart_results_values(self.0.as_ptr(), i));
            if length == 0 || values.is_null() {
                &[]
            } else {
                std::slice::from_raw_parts(values, length)
            }
        }
    }
    fn texts(&self, name: &str) -> Vec<String> {
        let Some(i) = self.place(name) else { return Vec::new() };
        unsafe { (0..ffi::bart_results_num_texts(self.0.as_ptr(), i)).map(|j| text(ffi::bart_results_text(self.0.as_ptr(), i, j))).collect() }
    }
    fn text(&self, digits: usize) -> Result<String> {
        let digits = int("digits", digits)?;
        text_of(|buffer, size| unsafe { ffi::bart_check_text(self.0.as_ptr(), digits, buffer, size) })
    }
    fn figure(&self, which: i32) -> Result<Figure> {
        Figure::new(|out| unsafe { ffi::bart_plot_check(self.0.as_ptr(), which, out) })
    }
}

/// What a result of the engine becomes
trait Read: Sized {
    fn read(from: &Handle, name: &str) -> Self;
}
impl Read for Vec<f64> {
    fn read(from: &Handle, name: &str) -> Self {
        from.numbers(name).to_vec()
    }
}
impl Read for f64 {
    fn read(from: &Handle, name: &str) -> Self {
        from.numbers(name).first().copied().unwrap_or(f64::NAN)
    }
}
impl Read for Vec<usize> {
    fn read(from: &Handle, name: &str) -> Self {
        from.numbers(name).iter().map(|&v| v as usize).collect()
    }
}
impl Read for Vec<Option<bool>> {
    fn read(from: &Handle, name: &str) -> Self {
        from.numbers(name).iter().map(|&v| (!v.is_nan()).then_some(v != 0.0)).collect()
    }
}
impl Read for Vec<String> {
    fn read(from: &Handle, name: &str) -> Self {
        from.texts(name)
    }
}
impl Read for String {
    fn read(from: &Handle, name: &str) -> Self {
        from.texts(name).pop().unwrap_or_default()
    }
}
impl Read for Matrix<f64> {
    fn read(from: &Handle, name: &str) -> Self {
        let values = from.numbers(name);
        let rows = from.place(name).map_or(0, |i| unsafe { ffi::bart_results_dim(from.0.as_ptr(), i, 0) }.max(0) as usize);
        Matrix::from_columns(rows, if rows == 0 { 0 } else { values.len() / rows }, values.to_vec())
    }
}

macro_rules! tables {
    ($($(#[$doc:meta])* $name:ident { $($(#[$column_doc:meta])* $column:ident: $type:ty,)* })*) => {$(
        $(#[$doc])*
        #[derive(Debug, Clone, PartialEq)]
        #[non_exhaustive]
        pub struct $name {
            $($(#[$column_doc])* pub $column: $type,)*
        }
        impl Read for $name {
            fn read(from: &Handle, name: &str) -> Self {
                $name { $($column: Read::read(from, &format!("{name}.{}", stringify!($column))),)* }
            }
        }
        /// `None`: the results have no such table
        impl Read for Option<$name> {
            fn read(from: &Handle, name: &str) -> Self {
                let prefix = format!("{name}.");
                let found = from.names().any(|(_, n)| n.starts_with(&prefix));
                found.then(|| Read::read(from, name))
            }
        }
    )*};
}

macro_rules! checks {
    ($($(#[$doc:meta])* $name:ident { $($(#[$member_doc:meta])* $member:ident: $type:ty,)* } $(=> $figures:ident: $drawn:ty;)?)*) => {$(
        $(#[$doc])*
        ///
        /// Printed (`{}`), it is what R prints.
        #[derive(Debug)]
        #[non_exhaustive]
        pub struct $name {
            $($(#[$member_doc])* pub $member: $type,)*
            $(
                /// R's plot, unless it was turned off
                pub $figures: Option<$drawn>,
            )?
            handle: Handle,
        }
        impl $name {
            fn new(handle: Handle) -> Self {
                $name { $($member: Read::read(&handle, stringify!($member)),)* $($figures: None,)? handle }
            }
            /// What R prints of it, with so many significant digits; 0 for R's default
            pub fn text(&self, digits: usize) -> Result<String> {
                self.handle.text(digits)
            }
        }
        impl std::fmt::Display for $name {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                f.write_str(self.text(0).map_err(|_| std::fmt::Error)?.trim_end_matches('\n'))
            }
        }
    )*};
}

tables! {
/// The tests of a calibration, a row per test and, of classes, level
CalibrationTests {
    /// The level (class) of the test; empty for a model without classes
    level: Vec<String>,
    /// `location`, `spread`, and, without classes, `skewness`, `omnibus` and `coverage` (by the size of the prediction)
    test: Vec<String>,
    statistic: Vec<f64>,
    /// The degrees of freedom; NaN where the test has none
    df: Vec<f64>,
    /// A small one speaks against the calibration
    p_value: Vec<f64>,
    n: Vec<usize>,
}
/// The predicted probabilities in bins, with the share observed and its interval
CalibrationBins {
    level: Vec<String>,
    predicted: Vec<f64>,
    observed: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
    n: Vec<usize>,
}
/// The histogram of [`CalibrationCheck::pit`], with the interval of a bar of a calibrated model
CalibrationHistogram {
    from: Vec<f64>,
    to: Vec<f64>,
    density: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
}
/// The share of the responses in the central prediction intervals of the levels 0.01 to 0.99
CalibrationCoverage {
    level: Vec<f64>,
    coverage: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
}
/// The share of the responses in the prediction intervals of one level, by the size of the held-out prediction: a row per group
CoverageByPrediction {
    /// The smallest prediction of the group
    from: Vec<f64>,
    /// The largest
    to: Vec<f64>,
    n: Vec<usize>,
    coverage: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
}
/// The log predictive density, one row
LogDensityTable {
    /// The sum over the records
    log_density: Vec<f64>,
    /// The standard error of the sum
    se: Vec<f64>,
    mean: Vec<f64>,
    n: Vec<usize>,
}
/// The statistics of the responses beside those of the simulated sets, a row per statistic
PosteriorPredictiveTable {
    statistic: Vec<String>,
    /// Of the responses
    observed: Vec<f64>,
    /// Of the simulated sets: the mean and the interval
    mean: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
    p_value: Vec<f64>,
    num_draws: Vec<usize>,
}
/// Measures of the predictions as a whole
SurvivalSummary {
    measure: Vec<String>,
    estimate: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
}
/// Observed and expected events by predicted risk, a row per group
RiskGroups {
    group: Vec<String>,
    n: Vec<usize>,
    observed: Vec<f64>,
    expected: Vec<f64>,
    statistic: Vec<f64>,
    p_value: Vec<f64>,
}
/// The Brier score by time, beside that of the Kaplan-Meier curve
SurvivalBrier {
    time: Vec<f64>,
    brier: Vec<f64>,
    brier_km: Vec<f64>,
    scaled_brier: Vec<f64>,
}
/// The predicted and the observed (Kaplan-Meier) survival of every risk group by time
SurvivalCurves {
    group: Vec<String>,
    time: Vec<f64>,
    predicted: Vec<f64>,
    observed: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
    at_risk: Vec<usize>,
}
/// The propensity scores of the arms
CausalOverlap {
    arm: Vec<String>,
    n: Vec<usize>,
    effective_n: Vec<f64>,
    min: Vec<f64>,
    median: Vec<f64>,
    max: Vec<f64>,
    outside: Vec<usize>,
    flagged: Vec<usize>,
}
/// The balance of the covariates between the arms, before and after weighting
CausalBalance {
    covariate: Vec<String>,
    mean_treated: Vec<f64>,
    mean_control: Vec<f64>,
    difference: Vec<f64>,
    weighted_difference: Vec<f64>,
    variance_ratio: Vec<f64>,
    weighted_variance_ratio: Vec<f64>,
}
/// How strong an unobserved confounder would have to be to change the conclusion
CausalSensitivity {
    estimand: Vec<String>,
    estimate: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
    bias_estimate: Vec<f64>,
    bias_interval: Vec<f64>,
    strength_estimate: Vec<f64>,
    strength_interval: Vec<f64>,
}
/// The bias that leaving out an observed covariate as strong as each would give
CausalBenchmarks {
    covariate: Vec<String>,
    difference: Vec<f64>,
    effect: Vec<f64>,
    bias: Vec<f64>,
}
/// The regions, and the errors in them
ErrorRegionsTable {
    region: Vec<String>,
    n: Vec<usize>,
    mean_error: Vec<f64>,
    lower: Vec<f64>,
    upper: Vec<f64>,
    statistic: Vec<f64>,
    p_value: Vec<f64>,
    share_of_mse: Vec<f64>,
}
}

checks! {
/// What `check_calibration` finds: whether the predicted distributions, or probabilities, are those of the responses
CalibrationCheck {
    table: CalibrationTests,
    /// Of classes only
    bins: Option<CalibrationBins>,
    /// Of classes: the mean distance of predicted and observed shares, per level in the table
    calibration_error: Vec<f64>,
    /// Of classes: the predicted probabilities, records x `levels`
    p_hat: Matrix<f64>,
    /// The levels of the columns of `p_hat`; empty without classes
    levels: Vec<String>,
    /// Without classes: the probability integral transform of every response, uniform for a calibrated model; empty for classes
    pit: Vec<f64>,
    /// Without classes only
    histogram: Option<CalibrationHistogram>,
    /// Without classes only
    coverage: Option<CalibrationCoverage>,
    /// Without classes only: the coverage of the intervals of one level (the option `coverage_level`) by the size of the prediction
    coverage_by_prediction: Option<CoverageByPrediction>,
    /// The fold of every training row, from 1 as in R; empty with new data
    folds: Vec<usize>,
} => figure: Figure;
/// What `log_predictive_density` gives, by which models of the same data can be compared: larger is better
LogPredictiveDensity {
    table: LogDensityTable,
    /// The log density of every record
    pointwise: Vec<f64>,
    /// The fold of every training row, from 1 as in R; empty with new data
    folds: Vec<usize>,
}
/// What `check_posterior_predictive` finds: whether responses that the model simulates look like those it was fitted to
PosteriorPredictiveCheck {
    table: PosteriorPredictiveTable,
    /// The statistics of the simulated sets, sets x statistics
    replicated: Matrix<f64>,
} => figure: Figure;
/// What `check_survival_predictions` finds
SurvivalPredictionsCheck {
    title: String,
    summary: SurvivalSummary,
    risk_groups: RiskGroups,
    brier: SurvivalBrier,
    curves: SurvivalCurves,
    /// The predicted survival, subjects x times of `brier`
    survival: Matrix<f64>,
    /// The fold of every training row, from 1 as in R; empty with new data
    folds: Vec<usize>,
} => figures: SurvivalPredictionsFigures;
/// What `check_causal_assumptions` finds: overlap of the arms, balance of the covariates, and the sensitivity to a confounder that was not observed
CausalAssumptionsCheck {
    title: String,
    overlap: CausalOverlap,
    balance: CausalBalance,
    sensitivity: CausalSensitivity,
    benchmarks: CausalBenchmarks,
    /// The propensity score of every unit
    propensity: Vec<f64>,
    /// The weight of every unit
    weights: Vec<f64>,
} => figures: CausalAssumptionsFigures;
/// What `check_systematic_error_regions` finds: regions of the data where the model errs in one direction
SystematicErrorRegions {
    table: ErrorRegionsTable,
    /// The error of every record
    errors: Vec<f64>,
    /// The row of `table`, from 1 as in R, that the record is in
    region_of_record: Vec<usize>,
    /// The fold of every training row, from 1 as in R; empty with new data
    folds: Vec<usize>,
} => figure: Figure;
/// What `check_extrapolation` finds: new rows that are unlike the training data
ExtrapolationCheck {
    table: ExtrapolationTable,
    /// The dissimilarity above which a row is flagged
    threshold: f64,
    /// The dissimilarity of every training row
    training: Vec<f64>,
    /// The names of the features of `weights`
    features: Vec<String>,
    /// How much every feature counts
    weights: Vec<f64>,
} => figure: Figure;
}

/// A row per new row
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct ExtrapolationTable {
    pub dissimilarity: Vec<f64>,
    /// Whether it is above the threshold; `None` if that is not known
    pub flagged: Vec<Option<bool>>,
    /// The most similar training row, from 0 (R counts from 1, and so does the text)
    pub nearest: Vec<usize>,
    /// The columns whose values are outside of those of the training data, with ", " between them
    pub outside: Vec<String>,
}

impl Read for ExtrapolationTable {
    fn read(from: &Handle, name: &str) -> Self {
        let mut nearest: Vec<usize> = Read::read(from, &format!("{name}.nearest"));
        nearest.iter_mut().for_each(|i| *i = i.saturating_sub(1));
        ExtrapolationTable {
            dissimilarity: Read::read(from, &format!("{name}.dissimilarity")),
            flagged: Read::read(from, &format!("{name}.flagged")),
            nearest,
            outside: Read::read(from, &format!("{name}.outside")),
        }
    }
}

/// R's figures of a [`SurvivalPredictionsCheck`]
#[derive(Debug)]
pub struct SurvivalPredictionsFigures {
    /// The Brier score by time
    pub brier: Figure,
    /// The predicted and the observed survival of the risk groups
    pub risk_groups: Figure,
}

/// R's figures of a [`CausalAssumptionsCheck`]
#[derive(Debug)]
pub struct CausalAssumptionsFigures {
    pub overlap: Figure,
    pub balance: Figure,
    pub sensitivity: Figure,
}

pub(crate) fn figure_of_calibration(check: &CalibrationCheck) -> Result<Figure> {
    check.handle.figure(0)
}
pub(crate) fn figure_of_posterior_predictive(check: &PosteriorPredictiveCheck) -> Result<Figure> {
    check.handle.figure(0)
}
pub(crate) fn figures_of_survival(check: &SurvivalPredictionsCheck) -> Result<SurvivalPredictionsFigures> {
    Ok(SurvivalPredictionsFigures { brier: check.handle.figure(0)?, risk_groups: check.handle.figure(1)? })
}
pub(crate) fn figures_of_causal(check: &CausalAssumptionsCheck) -> Result<CausalAssumptionsFigures> {
    Ok(CausalAssumptionsFigures { overlap: check.handle.figure(0)?, balance: check.handle.figure(1)?, sensitivity: check.handle.figure(2)? })
}
pub(crate) fn figure_of_regions(check: &SystematicErrorRegions) -> Result<Figure> {
    check.handle.figure(0)
}
pub(crate) fn figure_of_extrapolation(check: &ExtrapolationCheck) -> Result<Figure> {
    check.handle.figure(0)
}

// ---- the calls

type Function = unsafe extern "C" fn(
    i32,
    *const c_void,
    *const ffi::bart_table,
    *const ffi::bart_check_options,
    i32,
    ffi::bart_progress,
    *mut c_void,
    *mut *mut ffi::bart_results,
) -> ffi::bart_status;

/// The options of C with the memory that they point to
struct Call<'a> {
    options: ffi::bart_check_options,
    progress: Option<ProgressFunction<'a>>,
    tables: Vec<RawTable<'a>>,
    numbers: Vec<Vec<f64>>,
    integers: Vec<Vec<i32>>,
    texts: Vec<CString>,
    pointers: Vec<Vec<*const std::ffi::c_char>>,
}

impl<'a> Call<'a> {
    fn new() -> Self {
        // SAFETY: a struct of numbers and pointers, which the engine then fills
        let mut options = unsafe { std::mem::zeroed::<ffi::bart_check_options>() };
        unsafe { ffi::bart_check_options_default(&mut options, std::mem::size_of::<ffi::bart_check_options>()) };
        Call { options, progress: None, tables: Vec::new(), numbers: Vec::new(), integers: Vec::new(), texts: Vec::new(), pointers: Vec::new() }
    }
    fn table(&mut self, table: Option<&'a Table<'a>>) -> Result<*const ffi::bart_table> {
        let Some(table) = table else { return Ok(std::ptr::null()) };
        self.tables.push(RawTable::new(table)?);
        Ok(self.tables[self.tables.len() - 1].as_ptr())
    }
    fn numbers(&mut self, values: Option<Vec<f64>>) -> Result<(*const f64, i32)> {
        let Some(values) = values else { return Ok((std::ptr::null(), 0)) };
        let given = (values.as_ptr(), int("the number of values", values.len())?);
        self.numbers.push(values); // its elements stay where they are
        Ok(given)
    }
    fn integers(&mut self, values: &[i32]) -> Result<(*const i32, i32)> {
        let values = values.to_vec();
        let given = (values.as_ptr(), int("the number of values", values.len())?);
        self.integers.push(values);
        Ok(given)
    }
    /// An array of texts, NULL for `None`
    fn texts(&mut self, texts: &[Option<&str>]) -> Result<*const *const std::ffi::c_char> {
        let mut pointers = Vec::with_capacity(texts.len());
        for text in texts {
            pointers.push(match text {
                None => std::ptr::null(),
                Some(text) => {
                    self.texts.push(c_text(text)?);
                    self.texts[self.texts.len() - 1].as_ptr()
                }
            });
        }
        let given = pointers.as_ptr();
        self.pointers.push(pointers);
        Ok(given)
    }
    fn new_data(&mut self, model: &impl Checked, data: Option<&'a Table<'a>>, y: &Option<Response<'a>>, exposure: &Option<Vec<f64>>) -> Result<()> {
        self.options.new_data = self.table(data)?;
        let y = y.as_ref().map(|y| codes(y, model.classes())).transpose()?;
        (self.options.new_y, self.options.num_new_y) = self.numbers(y)?;
        (self.options.new_exposure, self.options.num_new_exposure) = self.numbers(exposure.clone())?;
        Ok(())
    }
    fn run(mut self, model: &impl Checked, training: Option<&Table<'_>>, function: Function) -> Result<Handle> {
        let (kind, pointer) = model.pointer();
        let threads = int("num_threads", model.threads())?;
        let training = training.map(RawTable::new).transpose()?;
        let training = training.as_ref().map_or(std::ptr::null(), RawTable::as_ptr);
        let mut out = RawResults::none();
        let options = &self.options;
        with_progress(&mut self.progress, |progress, user| unsafe { function(kind, pointer, training, options, threads, progress, user, out.place()) })?;
        Ok(Handle(out))
    }
}

/// The response as the engine takes it: the place of every label among the classes
fn codes(y: &Response<'_>, classes: Vec<String>) -> Result<Vec<f64>> {
    let Some(labels) = labels_of(y) else {
        // a classification without the names of its classes (a file of version 1 or 2) takes 1 and 0
        return if classes.is_empty() { Ok(y.y.to_vec()) } else { invalid("the model has classes, and new_y has none: see Response::test_classes") };
    };
    if classes.is_empty() {
        return invalid("the model has no names of classes, and new_y has");
    }
    let places: Vec<Option<usize>> = labels.iter().map(|label| classes.iter().position(|c| c == label)).collect();
    let mut unknown: Vec<&str> = Vec::new();
    for (label, place) in labels.iter().zip(&places) {
        if place.is_none() && !unknown.contains(&label.as_str()) {
            unknown.push(label);
        }
    }
    if !unknown.is_empty() {
        return invalid(format!("new_y has levels the model was not trained on: {}.", unknown.join(", ")));
    }
    Ok(places.into_iter().flatten().map(|k| k as f64).collect())
}

/// The models that can be checked
trait Checked {
    /// What it is for the engine, and where
    fn pointer(&self) -> (i32, *const c_void);
    fn threads(&self) -> usize;
    /// The names of the classes, in the order of their codes from 0; empty if there are none
    fn classes(&self) -> Vec<String>;
}

macro_rules! checked {
    ($($model:ident $code:ident |$m:ident| $classes:expr;)*) => {$(
        impl Checked for $model {
            fn pointer(&self) -> (i32, *const c_void) {
                (ffi::$code, self.raw().cast())
            }
            fn threads(&self) -> usize {
                self.num_threads()
            }
            fn classes(&self) -> Vec<String> {
                let $m = self;
                $classes
            }
        }
    )*};
}

checked! {
    Model BART_OF_MODEL |m| m.classes().map_or(Vec::new(), |c| c.map(String::from).to_vec());
    ExtendedModel BART_OF_EXTENDED |m| m.classes();
    MulticlassModel BART_OF_MULTICLASS |m| m.class_labels();
    WrapperModel BART_OF_WRAPPER |_m| Vec::new();
    BcfModel BART_OF_BCF |_m| Vec::new();
}

fn calibration(model: &impl Checked, training: Option<&Table<'_>>, o: &CalibrationOptions<'_>) -> Result<CalibrationCheck> {
    let mut call = Call::new();
    o.shared(&mut call)?;
    call.new_data(model, o.new_data, &o.new_y, &o.new_exposure)?;
    (call.options.new_y_upper, call.options.num_new_y_upper) = call.numbers(o.new_y_upper.clone())?;
    call.options.num_bins = int("num_bins", o.num_bins)?;
    call.options.num_groups = int("num_groups", o.num_groups)?;
    call.options.coverage_level = o.coverage_level;
    call.options.conf_level = o.conf_level;
    let mut found = CalibrationCheck::new(call.run(model, training, ffi::bart_check_calibration)?);
    if o.plot {
        found.figure = Some(plot::check_calibration(&found)?);
    }
    Ok(found)
}

fn density(model: &impl Checked, training: Option<&Table<'_>>, o: &LogPredictiveDensityOptions<'_>) -> Result<LogPredictiveDensity> {
    let mut call = Call::new();
    o.shared(&mut call)?;
    call.new_data(model, o.new_data, &o.new_y, &o.new_exposure)?;
    (call.options.new_y_upper, call.options.num_new_y_upper) = call.numbers(o.new_y_upper.clone())?;
    call.run(model, training, ffi::bart_log_predictive_density).map(LogPredictiveDensity::new)
}

fn posterior_predictive(model: &impl Checked, training: Option<&Table<'_>>, o: &PosteriorPredictiveOptions<'_>) -> Result<PosteriorPredictiveCheck> {
    let mut call = Call::new();
    o.shared(&mut call)?;
    let mut functions = Vec::new();
    if !o.statistics.is_empty() {
        let mut named = Vec::with_capacity(o.statistics.len());
        for statistic in &o.statistics {
            named.push(match &statistic.what {
                What::Named(name) => Some(name.as_str()),
                What::Function(function) => {
                    functions.push(function);
                    None
                }
            });
        }
        call.options.statistics = call.texts(&named)?;
        call.options.statistic_names = call.texts(&o.statistics.iter().map(|s| s.name.as_deref()).collect::<Vec<_>>())?;
        call.options.num_statistics = int("the number of statistics", named.len())?;
    }
    call.options.out_of_fold = (o.predictions == Predictions::OutOfFold).into();
    call.options.num_draws = int("num_draws", o.num_draws)?;
    call.options.conf_level = o.conf_level;
    let mut handle = call.run(model, training, ffi::bart_check_posterior_predictive)?;
    if !functions.is_empty() {
        // the engine simulated the sets, and takes the values of the functions
        let (y, sets) = (handle.numbers("y"), handle.numbers("replicates"));
        let observed: Vec<f64> = functions.iter().map(|f| f(y)).collect();
        let replicated: Vec<f64> = functions.iter().flat_map(|f| sets.chunks_exact(y.len().max(1)).map(|set| f(set))).collect();
        let mut out = RawResults::none();
        check(unsafe {
            ffi::bart_finish_posterior_predictive(handle.0.as_ptr(), observed.as_ptr(), replicated.as_ptr(), functions.len() as i32, out.place())
        })?;
        handle = Handle(out);
    }
    let mut found = PosteriorPredictiveCheck::new(handle);
    if o.plot {
        found.figure = Some(plot::check_posterior_predictive(&found)?);
    }
    Ok(found)
}

fn survival(model: &impl Checked, training: Option<&Table<'_>>, o: &SurvivalPredictionsOptions<'_>) -> Result<SurvivalPredictionsCheck> {
    let mut call = Call::new();
    o.shared(&mut call)?;
    call.options.new_data = call.table(o.new_data)?;
    (call.options.new_time, call.options.num_new_time) = call.numbers(o.new_time.clone())?;
    if let Some(event) = &o.new_event {
        (call.options.new_event, call.options.num_new_event) = call.integers(event)?;
    }
    (call.options.times, call.options.num_times) = call.numbers(o.times.clone())?;
    call.options.num_groups = int("num_groups", o.num_groups)?;
    call.options.log_scale = o.log_scale.into();
    call.options.conf_level = o.conf_level;
    let mut found = SurvivalPredictionsCheck::new(call.run(model, training, ffi::bart_check_survival_predictions)?);
    if o.plot {
        found.figures = Some(plot::check_survival_predictions(&found)?);
    }
    Ok(found)
}

fn causal(model: &impl Checked, training: Option<&Table<'_>>, o: &CausalAssumptionsOptions<'_>) -> Result<CausalAssumptionsCheck> {
    let mut call = Call::new();
    o.shared(&mut call)?;
    call.options.estimand = match o.estimand {
        Estimand::Ate => 0,
        Estimand::Att => 1,
        Estimand::Atc => 2,
    };
    match &o.propensity {
        CheckedPropensity::OutOfFold => {}
        CheckedPropensity::Given(scores) if scores.is_empty() => return invalid("there are no propensity scores"),
        CheckedPropensity::Given(scores) => (call.options.propensity, call.options.num_propensity) = call.numbers(Some(scores.clone()))?,
        CheckedPropensity::Model => call.options.model_propensity = 1,
    }
    if let Some(level) = o.conf_level {
        call.options.conf_level = level;
    }
    let mut found = CausalAssumptionsCheck::new(call.run(model, training, ffi::bart_check_causal_assumptions)?);
    if o.plot {
        found.figures = Some(plot::check_causal_assumptions(&found)?);
    }
    Ok(found)
}

fn regions(model: &impl Checked, training: Option<&Table<'_>>, o: &SystematicErrorRegionsOptions<'_>) -> Result<SystematicErrorRegions> {
    let mut call = Call::new();
    o.shared(&mut call)?;
    call.new_data(model, o.new_data, &o.new_y, &o.new_exposure)?;
    call.options.search_in = call.table(o.search_in)?;
    call.options.max_depth = int("max_depth", o.max_depth)?;
    call.options.min_size = match o.min_size {
        None => 0,
        Some(0) => return invalid("min_size must be at least 1"),
        Some(size) => int("min_size", size)?,
    };
    call.options.num_sign_flips = int("num_sign_flips", o.num_sign_flips)?;
    call.options.conf_level = o.conf_level;
    let mut found = SystematicErrorRegions::new(call.run(model, training, ffi::bart_check_systematic_error_regions)?);
    if o.plot {
        found.figure = Some(plot::check_systematic_error_regions(&found)?);
    }
    Ok(found)
}

fn extrapolation(model: &impl Checked, training: Option<&Table<'_>>, new_data: &Table<'_>, o: &ExtrapolationOptions) -> Result<ExtrapolationCheck> {
    let (kind, pointer) = model.pointer();
    let threads = int("num_threads", model.threads())?;
    let training = training.map(RawTable::new).transpose()?;
    let training = training.as_ref().map_or(std::ptr::null(), RawTable::as_ptr);
    let new_data = RawTable::new(new_data)?;
    let mut call = Call::new();
    call.options.new_data = new_data.as_ptr();
    let mut out = RawResults::none();
    check(unsafe { ffi::bart_check_extrapolation(kind, pointer, training, &call.options, threads, out.place()) })?;
    let mut found = ExtrapolationCheck::new(Handle(out));
    if o.plot {
        found.figure = Some(plot::check_extrapolation(&found)?);
    }
    Ok(found)
}

macro_rules! methods {
    ($model:ident:) => {};
    ($model:ident: calibration $($rest:ident)*) => {
        impl $model {
            /// R's `check_calibration()`: whether the predicted distributions (or the probabilities of classes) are those of the responses, by tests, a histogram or
            /// bins, and the coverage of prediction intervals. `training`: the data the model was fitted to, which are predicted by cross-validation; `None` is
            /// possible where the options have new data, which a loaded model needs. Not for quantile, survival and causal models.
            /// The tests but `coverage` are averages over the records: prediction intervals that are too wide for small
            /// predictions and too narrow for large ones can pass them. `coverage` and the table `coverage_by_prediction`
            /// look at groups of records by the size of the held-out prediction (4, `num_groups`): whether the 90% intervals
            /// (`coverage_level`) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
            /// intervals follow the noise.
            pub fn check_calibration<'t>(&self, training: impl Into<Option<&'t Table<'t>>>, options: &CalibrationOptions<'_>) -> Result<CalibrationCheck> {
                calibration(self, training.into(), options)
            }
            /// R's `log_predictive_density()`: the logarithm of the predicted density (or probability) of every response, and its sum. The arguments are as those of
            /// [`check_calibration`](Self::check_calibration).
            pub fn log_predictive_density<'t>(&self, training: impl Into<Option<&'t Table<'t>>>, options: &LogPredictiveDensityOptions<'_>) -> Result<LogPredictiveDensity> {
                density(self, training.into(), options)
            }
        }
        methods!($model: $($rest)*);
    };
    ($model:ident: posterior_predictive $($rest:ident)*) => {
        impl $model {
            /// R's `check_posterior_predictive()`: whether statistics of the responses are like those of responses that the model simulates. `training`: the data the
            /// model was fitted to, which a loaded model does not have. Not for classes and censored responses, nor for quantile, survival and causal models.
            pub fn check_posterior_predictive<'t>(
                &self,
                training: impl Into<Option<&'t Table<'t>>>,
                options: &PosteriorPredictiveOptions<'_>,
            ) -> Result<PosteriorPredictiveCheck> {
                posterior_predictive(self, training.into(), options)
            }
        }
        methods!($model: $($rest)*);
    };
    ($model:ident: regions $($rest:ident)*) => {
        impl $model {
            /// R's `check_systematic_error_regions()`: a tree finds the regions of the data where the model errs most in one direction, with p-values. `training`:
            /// the data the model was fitted to, which are predicted by cross-validation; `None` is possible where the options have new data. Not for ordinal,
            /// multiclass, quantile, survival and causal models.
            pub fn check_systematic_error_regions<'t>(
                &self,
                training: impl Into<Option<&'t Table<'t>>>,
                options: &SystematicErrorRegionsOptions<'_>,
            ) -> Result<SystematicErrorRegions> {
                regions(self, training.into(), options)
            }
        }
        methods!($model: $($rest)*);
    };
    ($model:ident: survival $($rest:ident)*) => {
        impl $model {
            /// R's `check_survival_predictions()`: the Brier score, observed and expected events, and the Kaplan-Meier curves of groups of the predicted risk. For
            /// models of [`Options::bart_machine_survival`](crate::Options::bart_machine_survival) and regressions of times with right-censored ones
            /// ([`ExtendedOptions::censored`](crate::ExtendedOptions::censored)). `training`: the data the model was fitted to; `None` is possible where the
            /// options have new data.
            pub fn check_survival_predictions<'t>(
                &self,
                training: impl Into<Option<&'t Table<'t>>>,
                options: &SurvivalPredictionsOptions<'_>,
            ) -> Result<SurvivalPredictionsCheck> {
                survival(self, training.into(), options)
            }
        }
        methods!($model: $($rest)*);
    };
    ($model:ident: causal $($rest:ident)*) => {
        impl $model {
            /// R's `check_causal_assumptions()`: the overlap of the arms, the balance of the covariates, and how strong an unobserved confounder would have to be.
            /// `training`: the covariates the model was fitted to. Only for causal models that were fitted in this program.
            pub fn check_causal_assumptions<'t>(&self, training: impl Into<Option<&'t Table<'t>>>, options: &CausalAssumptionsOptions<'_>) -> Result<CausalAssumptionsCheck> {
                causal(self, training.into(), options)
            }
        }
        methods!($model: $($rest)*);
    };
    ($model:ident: extrapolation $($rest:ident)*) => {
        impl $model {
            /// R's `check_extrapolation()`: which rows of `new_data` are unlike the data the model was fitted to (`training`), in the features that it uses. Only for a
            /// model that was fitted in this program.
            pub fn check_extrapolation<'t>(
                &self,
                training: impl Into<Option<&'t Table<'t>>>,
                new_data: &Table<'_>,
                options: &ExtrapolationOptions,
            ) -> Result<ExtrapolationCheck> {
                extrapolation(self, training.into(), new_data, options)
            }
        }
        methods!($model: $($rest)*);
    };
}

methods!(Model: calibration posterior_predictive regions extrapolation);
methods!(ExtendedModel: calibration posterior_predictive regions survival extrapolation);
methods!(MulticlassModel: calibration extrapolation);
methods!(WrapperModel: calibration posterior_predictive regions survival causal);
methods!(BcfModel: causal);
