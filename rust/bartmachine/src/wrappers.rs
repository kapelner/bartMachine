//! The models built on the existing fits (bartMachine 2.3.0): causal effects, survival, competing risks, recurrent events, hurdle models and counts, as
//! R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
//! `bart_machine_hurdle()` and `bart_machine_count()`

use crate::engine::{all_threads, check, int, text, warn, with_progress, RawTable};
use crate::error::{invalid, Error, Result};
use crate::model::{bytes_of, some_text, text_of};
use crate::options::RawOptions;
use crate::{Matrix, Model, Options, Run, Table, TrainingColumn};
use bartmachine_sys as ffi;
use std::ffi::CString;
use std::path::Path;
use std::ptr::NonNull;

/// The kind of model a model file holds
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum Kind {
    Regression,
    Classification,
    Causal,
    Survival,
    CompetingRisks,
    Recurrent,
    Hurdle,
    Count,
    MulticlassSequential,
    MulticlassProbitIndependent,
    MulticlassProbit,
    MulticlassLogit,
    LinearPart,
    RandomIntercepts,
    Ordinal,
    Heteroskedastic,
    Bcf,
    Censored,
    LogResponse,
    Quantile,
    NonparametricErrors,
}

impl Kind {
    pub(crate) fn from_code(code: i32) -> Result<Kind> {
        Ok(match code {
            ffi::BART_KIND_REGRESSION => Kind::Regression,
            ffi::BART_KIND_CLASSIFICATION => Kind::Classification,
            ffi::BART_KIND_CAUSAL => Kind::Causal,
            ffi::BART_KIND_SURVIVAL => Kind::Survival,
            ffi::BART_KIND_COMPETING_RISKS => Kind::CompetingRisks,
            ffi::BART_KIND_RECURRENT => Kind::Recurrent,
            ffi::BART_KIND_HURDLE => Kind::Hurdle,
            ffi::BART_KIND_COUNT => Kind::Count,
            ffi::BART_KIND_MULTICLASS_SEQUENTIAL => Kind::MulticlassSequential,
            ffi::BART_KIND_MULTICLASS_PROBIT_INDEPENDENT => Kind::MulticlassProbitIndependent,
            ffi::BART_KIND_MULTICLASS_PROBIT => Kind::MulticlassProbit,
            ffi::BART_KIND_MULTICLASS_LOGIT => Kind::MulticlassLogit,
            ffi::BART_KIND_LINEAR_PART => Kind::LinearPart,
            ffi::BART_KIND_RANDOM_INTERCEPTS => Kind::RandomIntercepts,
            ffi::BART_KIND_ORDINAL => Kind::Ordinal,
            ffi::BART_KIND_HETEROSKEDASTIC => Kind::Heteroskedastic,
            ffi::BART_KIND_BCF => Kind::Bcf,
            ffi::BART_KIND_CENSORED => Kind::Censored,
            ffi::BART_KIND_LOG_RESPONSE => Kind::LogResponse,
            ffi::BART_KIND_QUANTILE => Kind::Quantile,
            ffi::BART_KIND_NONPARAMETRIC_ERRORS => Kind::NonparametricErrors,
            _ => return Err(Error::Failed(format!("the engine named an unknown kind of model ({code})"))),
        })
    }
    fn code(self) -> i32 {
        match self {
            Kind::Regression => ffi::BART_KIND_REGRESSION,
            Kind::Classification => ffi::BART_KIND_CLASSIFICATION,
            Kind::Causal => ffi::BART_KIND_CAUSAL,
            Kind::Survival => ffi::BART_KIND_SURVIVAL,
            Kind::CompetingRisks => ffi::BART_KIND_COMPETING_RISKS,
            Kind::Recurrent => ffi::BART_KIND_RECURRENT,
            Kind::Hurdle => ffi::BART_KIND_HURDLE,
            Kind::Count => ffi::BART_KIND_COUNT,
            Kind::MulticlassSequential => ffi::BART_KIND_MULTICLASS_SEQUENTIAL,
            Kind::MulticlassProbitIndependent => ffi::BART_KIND_MULTICLASS_PROBIT_INDEPENDENT,
            Kind::MulticlassProbit => ffi::BART_KIND_MULTICLASS_PROBIT,
            Kind::MulticlassLogit => ffi::BART_KIND_MULTICLASS_LOGIT,
            Kind::LinearPart => ffi::BART_KIND_LINEAR_PART,
            Kind::RandomIntercepts => ffi::BART_KIND_RANDOM_INTERCEPTS,
            Kind::Ordinal => ffi::BART_KIND_ORDINAL,
            Kind::Heteroskedastic => ffi::BART_KIND_HETEROSKEDASTIC,
            Kind::Bcf => ffi::BART_KIND_BCF,
            Kind::Censored => ffi::BART_KIND_CENSORED,
            Kind::LogResponse => ffi::BART_KIND_LOG_RESPONSE,
            Kind::Quantile => ffi::BART_KIND_QUANTILE,
            Kind::NonparametricErrors => ffi::BART_KIND_NONPARAMETRIC_ERRORS,
        }
    }
    /// The engine's name: "regression", "classification", "causal", "survival", "competing_risks", "recurrent", "hurdle", "count",
    /// "multiclass_sequential", "multiclass_probit_independent", "multiclass_probit", "multiclass_logit", "linear_part",
    /// "random_intercepts", "ordinal", "heteroskedastic", "bcf", "censored", "log_response", "quantile",
    /// "nonparametric_errors"
    pub fn name(self) -> String {
        text(unsafe { ffi::bart_kind_name(self.code()) })
    }
    /// The kind of model in the bytes of a model file
    pub fn of_bytes(bytes: &[u8]) -> Result<Kind> {
        let mut kind = 0;
        check(unsafe { ffi::bart_kind_of(bytes.as_ptr(), bytes.len(), &mut kind) })?;
        Kind::from_code(kind)
    }
    /// The kind of model in a model file
    pub fn of_file(path: impl AsRef<Path>) -> Result<Kind> {
        Kind::of_bytes(&std::fs::read(path)?)
    }
}

impl std::fmt::Display for Kind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.name())
    }
}

/// How a causal model estimates the propensity score
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum Propensity {
    /// No propensity score
    None,
    /// A model of the treatment estimates it
    Estimated,
    /// One score per row, between 0 and 1
    Given(Vec<f64>),
}

/// The rule that flags rows with too little overlap between treated and untreated (R's `overlap_rule`)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum OverlapRule {
    Sd,
    Chisq,
}

/// The distribution of the counts of [`Options::bart_machine_count`] (R's `family`)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum CountFamily {
    Poisson,
    /// For counts that vary more: the variance is mean + mean^2 / kappa
    NegativeBinomial,
}

/// The settings of the models built on the fits, besides those of [`Options`]. The defaults are the engine's.
///
/// These models add columns to the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A covariate of numbers with the name of one
/// is called `x_<name>` in the trees, with a warning on the standard error ([`WrapperModel::fit_warning`]); new data keep the name.
///
/// ```
/// use bartmachine::WrapperOptions;
/// let w = WrapperOptions::new().num_time_points(8);
/// assert_eq!((w.conf_level, w.num_time_points, w.log_transform), (0.95, 8, true));
/// ```
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct WrapperOptions {
    /// The level of the intervals computed at fitting time (R's `conf_level`)
    pub conf_level: f64,
    /// A prior weight per column the model adds (needs [`Options::cov_prior_vec`]): causal "treatment" and, with a propensity score,
    /// "propensity_score"; survival and competing risks "time"; recurrent "time", "num_previous", "time_since"; hurdle none
    pub added_weights: Option<Vec<f64>>,
    /// Causal: the response is 0/1 and the effects are differences of probabilities
    pub binary: bool,
    /// Causal: the propensity score
    pub propensity: Propensity,
    /// Causal: the rule that flags rows without overlap
    pub overlap_rule: OverlapRule,
    /// Causal: the cut of the rule; `None`: 1 for `Sd`, 0.05 for `Chisq`
    pub overlap_cut: Option<f64>,
    /// Causal: leave the flagged rows out of the average effects
    pub exclude_flagged: bool,
    /// Causal: for display, the level of a binary response coded 1
    pub event_level: Option<String>,
    /// Survival, competing risks, recurrent events: the number of times of the grid; 0: every distinct time
    pub num_time_points: usize,
    /// Hurdle: model the positive part on the log scale
    pub log_transform: bool,
    /// Counts: their distribution
    pub family: CountFamily,
    /// Counts: a positive number per row, the time or the population that its count is of, which multiplies its mean; `None`: 1 each
    pub exposure: Option<Vec<f64>>,
    /// Counts: the prior standard deviation of the logarithm of the rate; `None`: from the counts and `k`
    pub prior_sd: Option<f64>,
    /// Negative binomial counts: kappa / (1 + kappa) ~ Beta(a, b)
    pub dispersion_prior: [f64; 2],
    /// Causal: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
    /// For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with `sparse(false)` or
    /// [`added_weights`](WrapperOptions#structfield.added_weights)
    pub sparse_covariates_only: bool,
}

impl Default for WrapperOptions {
    fn default() -> Self {
        let w = raw_default();
        WrapperOptions {
            conf_level: w.conf_level,
            added_weights: None,
            binary: w.binary != 0,
            propensity: match w.propensity {
                ffi::BART_PROPENSITY_NONE => Propensity::None,
                _ => Propensity::Estimated,
            },
            overlap_rule: if w.overlap_chisq != 0 { OverlapRule::Chisq } else { OverlapRule::Sd },
            overlap_cut: Some(w.overlap_cut).filter(|c| !c.is_nan()),
            exclude_flagged: w.exclude_flagged != 0,
            event_level: None,
            num_time_points: w.num_time_points.max(0) as usize,
            log_transform: w.log_transform != 0,
            family: if w.negative_binomial != 0 { CountFamily::NegativeBinomial } else { CountFamily::Poisson },
            exposure: None,
            prior_sd: Some(w.prior_sd).filter(|s| !s.is_nan()),
            dispersion_prior: w.dispersion_prior,
            sparse_covariates_only: w.sparse_covariates_only != 0,
        }
    }
}

fn raw_default() -> ffi::bart_wrapper_options {
    // SAFETY: numbers and pointers, for which zero is a value
    let mut w: ffi::bart_wrapper_options = unsafe { std::mem::zeroed() };
    unsafe { ffi::bart_wrapper_options_default(&mut w, std::mem::size_of::<ffi::bart_wrapper_options>()) };
    w
}

macro_rules! setters {
    ($($name:ident: $type:ty),* $(,)?) => {$(
        #[doc = concat!("Sets [`", stringify!($name), "`](WrapperOptions#structfield.", stringify!($name), ").")]
        #[must_use]
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = $name;
            self
        }
    )*};
}

impl WrapperOptions {
    /// The defaults of the engine
    pub fn new() -> Self {
        WrapperOptions::default()
    }
    setters!(conf_level: f64, binary: bool, propensity: Propensity, overlap_rule: OverlapRule, exclude_flagged: bool, num_time_points: usize,
        log_transform: bool, family: CountFamily, dispersion_prior: [f64; 2], sparse_covariates_only: bool);
    /// Sets [`added_weights`](WrapperOptions#structfield.added_weights).
    #[must_use]
    pub fn added_weights(mut self, weights: impl Into<Vec<f64>>) -> Self {
        self.added_weights = Some(weights.into());
        self
    }
    /// Sets [`exposure`](WrapperOptions#structfield.exposure).
    #[must_use]
    pub fn exposure(mut self, exposure: impl Into<Vec<f64>>) -> Self {
        self.exposure = Some(exposure.into());
        self
    }
    /// Sets [`prior_sd`](WrapperOptions#structfield.prior_sd).
    #[must_use]
    pub fn prior_sd(mut self, prior_sd: f64) -> Self {
        self.prior_sd = Some(prior_sd);
        self
    }
    /// Sets [`overlap_cut`](WrapperOptions#structfield.overlap_cut).
    #[must_use]
    pub fn overlap_cut(mut self, cut: f64) -> Self {
        self.overlap_cut = Some(cut);
        self
    }
    /// Sets [`event_level`](WrapperOptions#structfield.event_level).
    #[must_use]
    pub fn event_level(mut self, level: &str) -> Self {
        self.event_level = Some(level.to_string());
        self
    }
}

/// The options of C with what they point to
pub(crate) struct RawWrapperOptions<'w> {
    options: ffi::bart_wrapper_options,
    _event_level: Option<CString>,
    _borrowed: std::marker::PhantomData<&'w WrapperOptions>,
}

impl<'w> RawWrapperOptions<'w> {
    fn new(w: &'w WrapperOptions) -> Result<Self> {
        let mut c = raw_default();
        c.conf_level = w.conf_level;
        if let Some(weights) = &w.added_weights {
            c.added_weights = weights.as_ptr();
            c.num_added_weights = int("the number of added weights", weights.len())?;
        }
        c.binary = w.binary.into();
        match &w.propensity {
            Propensity::None => c.propensity = ffi::BART_PROPENSITY_NONE,
            Propensity::Estimated => c.propensity = ffi::BART_PROPENSITY_ESTIMATED,
            Propensity::Given(scores) => {
                c.propensity = ffi::BART_PROPENSITY_GIVEN;
                c.propensity_scores = scores.as_ptr();
            }
        }
        c.overlap_chisq = (w.overlap_rule == OverlapRule::Chisq).into();
        if let Some(cut) = w.overlap_cut {
            c.overlap_cut = cut;
        }
        c.exclude_flagged = w.exclude_flagged.into();
        let event_level = match &w.event_level {
            Some(level) => Some(CString::new(level.as_str()).map_err(|_| Error::Invalid("event_level has a zero byte".into()))?),
            None => None,
        };
        if let Some(level) = &event_level {
            c.event_level = level.as_ptr();
        }
        c.num_time_points = int("num_time_points", w.num_time_points)?;
        c.log_transform = w.log_transform.into();
        c.negative_binomial = (w.family == CountFamily::NegativeBinomial).into();
        if let Some(exposure) = &w.exposure {
            c.exposure = exposure.as_ptr();
        }
        if let Some(prior_sd) = w.prior_sd {
            c.prior_sd = prior_sd;
        }
        c.dispersion_prior = w.dispersion_prior;
        c.sparse_covariates_only = w.sparse_covariates_only.into();
        Ok(RawWrapperOptions { options: c, _event_level: event_level, _borrowed: std::marker::PhantomData })
    }
}

/// The arguments that all functions of the engine for the models built on the fits share
pub(crate) struct RawWrapperCall<'a> {
    pub table: RawTable<'a>,
    pub options: RawOptions<'a>,
    wrapper: RawWrapperOptions<'a>,
}

impl<'a> RawWrapperCall<'a> {
    pub fn new(options: &'a Options, covariates: &'a Table<'_>, kind: Kind, wrapper: &'a WrapperOptions) -> Result<Self> {
        options.refuse_illustrations("the models built on the fits")?;
        Ok(RawWrapperCall {
            table: RawTable::new(covariates)?,
            options: RawOptions::with_added_columns(options, covariates, false, added_columns(kind, wrapper))?,
            wrapper: RawWrapperOptions::new(wrapper)?,
        })
    }
    pub fn wrapper(&self) -> &ffi::bart_wrapper_options {
        &self.wrapper.options
    }
}

/// A named array of [`Results`]: numbers, column-major, with their dimensions (one for a vector, rows and columns for a matrix)
#[derive(Debug, Clone, PartialEq)]
pub struct NamedArray {
    pub name: String,
    pub dims: Vec<usize>,
    pub values: Vec<f64>,
}

impl NamedArray {
    /// The array as a matrix (a vector is one column)
    pub fn to_matrix(&self) -> Matrix<f64> {
        let rows = self.dims.first().copied().unwrap_or(self.values.len());
        let columns = if rows == 0 { 0 } else { self.values.len() / rows };
        Matrix::from_columns(rows, columns, self.values.clone())
    }
}

/// Results by name, as R names them: the numbers are copied out of the engine once
///
/// `results["cate_mean"]` is the [`NamedArray`] of that name (it panics if there is none; [`get`](Results::get) does not).
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Results {
    pub(crate) arrays: Vec<NamedArray>,
}

impl Results {
    /// Copies and frees results of the engine
    pub(crate) fn take_raw(pointer: *mut ffi::bart_results) -> Results {
        RawResults(pointer).copy()
    }
    /// Copies results of the engine, which stay
    ///
    /// # Safety
    /// `pointer` must be results of the engine that are not freed.
    pub(crate) unsafe fn copy_raw(pointer: *const ffi::bart_results) -> Results {
        let mut arrays = Vec::new();
        unsafe {
            for i in 0..ffi::bart_results_count(pointer) {
                let length = ffi::bart_results_length(pointer, i).max(0) as usize;
                let values = ffi::bart_results_values(pointer, i);
                let values = if length == 0 || values.is_null() { Vec::new() } else { std::slice::from_raw_parts(values, length).to_vec() };
                let dims = (0..ffi::bart_results_num_dims(pointer, i)).map(|d| ffi::bart_results_dim(pointer, i, d).max(0) as usize).collect();
                arrays.push(NamedArray { name: text(ffi::bart_results_name(pointer, i)), dims, values });
            }
        }
        Results { arrays }
    }
    pub fn get(&self, name: &str) -> Option<&NamedArray> {
        self.arrays.iter().find(|a| a.name == name)
    }
    pub(crate) fn get_mut(&mut self, name: &str) -> Option<&mut NamedArray> {
        self.arrays.iter_mut().find(|a| a.name == name)
    }
    /// The names, in the engine's order
    pub fn names(&self) -> impl Iterator<Item = &str> + '_ {
        self.arrays.iter().map(|a| a.name.as_str())
    }
    pub fn iter(&self) -> impl Iterator<Item = &NamedArray> + '_ {
        self.arrays.iter()
    }
    pub fn len(&self) -> usize {
        self.arrays.len()
    }
    pub fn is_empty(&self) -> bool {
        self.arrays.is_empty()
    }
}

/// Results of the engine, freed when it is dropped
pub(crate) struct RawResults(*mut ffi::bart_results);

impl RawResults {
    /// None yet: [`place`](RawResults::place) says where C puts them
    pub fn none() -> Self {
        RawResults(std::ptr::null_mut())
    }
    pub fn place(&mut self) -> *mut *mut ffi::bart_results {
        &mut self.0
    }
    pub fn as_ptr(&self) -> *const ffi::bart_results {
        self.0
    }
    /// The texts of a name; empty if there are none
    pub fn texts(&self, name: &str) -> Vec<String> {
        if self.0.is_null() {
            return Vec::new();
        }
        unsafe {
            (0..ffi::bart_results_count(self.0))
                .filter(|&i| text(ffi::bart_results_name(self.0, i)) == name)
                .flat_map(|i| (0..ffi::bart_results_num_texts(self.0, i)).map(move |j| text(ffi::bart_results_text(self.0, i, j))))
                .collect()
        }
    }
    pub fn copy(&self) -> Results {
        if self.0.is_null() {
            return Results::default();
        }
        unsafe { Results::copy_raw(self.0) }
    }
}

impl Drop for RawResults {
    fn drop(&mut self) {
        if !self.0.is_null() {
            unsafe { ffi::bart_results_free(self.0) }
        }
    }
}

impl std::ops::Index<&str> for Results {
    type Output = NamedArray;
    fn index(&self, name: &str) -> &NamedArray {
        self.get(name).unwrap_or_else(|| panic!("the results have no \"{name}\""))
    }
}

pub(crate) fn results(call: impl FnOnce(*mut *mut ffi::bart_results) -> ffi::bart_status) -> Result<Results> {
    let mut out = std::ptr::null_mut();
    check(call(&mut out))?;
    Ok(Results::take_raw(out))
}

/// The person-time records' `record_time`, the position in the grid of times: C counts it from 1, Rust from 0
fn record_time_from_0(mut results: Results) -> Results {
    if let Some(array) = results.get_mut("record_time") {
        array.values.iter_mut().for_each(|v| *v -= 1.0);
    }
    results
}

/// The event histories of recurrent events: subject i's event times, increasing and not after `end_time[i]`, in C's form
pub(crate) struct Histories {
    pub offsets: Vec<i32>,
    pub times: Vec<f64>,
}

impl Histories {
    pub fn new<H: AsRef<[f64]>>(histories: &[H], end_time: &[f64], num_rows: usize) -> Result<Self> {
        if histories.len() != num_rows || end_time.len() != num_rows {
            return invalid(format!(
                "there are {} histories and {} end times for {num_rows} rows",
                histories.len(),
                end_time.len()
            ));
        }
        let mut offsets = vec![0];
        let mut times = Vec::new();
        for h in histories {
            times.extend_from_slice(h.as_ref());
            offsets.push(int("the number of event times", times.len())?);
        }
        Ok(Histories { offsets, times })
    }
}

fn rows(name: &str, values: usize, data: &Table<'_>) -> Result<()> {
    if values != data.num_rows() {
        return invalid(format!("{name} has {values} rows and the data have {}", data.num_rows()));
    }
    Ok(())
}

// The checks of the data of each kind, which its fits and its builds in the background share

pub(crate) fn check_causal(covariates: &Table<'_>, treatment: &[f64], y: &[f64], wrapper: &WrapperOptions) -> Result<()> {
    rows("treatment", treatment.len(), covariates)?;
    rows("y", y.len(), covariates)?;
    if let Propensity::Given(scores) = &wrapper.propensity {
        rows("the propensity scores", scores.len(), covariates)?;
    }
    Ok(())
}

pub(crate) fn check_events(covariates: &Table<'_>, time: &[f64], event: &[i32], kind: Kind) -> Result<()> {
    if kind == Kind::Survival && event.iter().any(|&e| e != 0 && e != 1) {
        return invalid("the events of survival are 0 (censored) or 1; use bart_machine_competing_risks for several causes");
    }
    if kind == Kind::CompetingRisks && !event.iter().any(|&c| c > 1) {
        return invalid("competing risks need at least two causes (1 and 2); use bart_machine_survival for one");
    }
    rows("time", time.len(), covariates)?;
    rows("the events", event.len(), covariates)
}

pub(crate) fn check_hurdle(covariates: &Table<'_>, y: &[f64]) -> Result<()> {
    rows("y", y.len(), covariates)
}

pub(crate) fn check_count(covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<()> {
    rows("y", y.len(), covariates)?;
    match &wrapper.exposure {
        Some(exposure) => rows("the exposure", exposure.len(), covariates),
        None => Ok(()),
    }
}

/// The names of the columns a model adds to the covariates, which interaction groups may name
fn added_columns(kind: Kind, w: &WrapperOptions) -> &'static [&'static str] {
    match kind {
        Kind::Causal if w.propensity == Propensity::None => &["treatment"],
        Kind::Causal => &["treatment", "propensity_score"],
        Kind::Survival | Kind::CompetingRisks => &["time"],
        Kind::Recurrent => &["time", "num_previous", "time_since"],
        _ => &[],
    }
}

impl Options {
    /// Individual and average treatment effects (R's `bart_machine_causal()`): `treatment` is 0 or 1 per row, `y` the response (0 or 1 with
    /// [`WrapperOptions::binary`]). [`sparse`](Options#structfield.sparse) is off here unless it is given.
    pub fn bart_machine_causal(&self, covariates: &Table<'_>, treatment: &[f64], y: &[f64], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.run().bart_machine_causal(covariates, treatment, y, wrapper)
    }
    /// Survival (R's `bart_machine_survival()`): `time` positive, `event` 1 for an event and 0 for censoring
    pub fn bart_machine_survival(&self, covariates: &Table<'_>, time: &[f64], event: &[i32], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.run().bart_machine_survival(covariates, time, event, wrapper)
    }
    /// Competing risks (R's `bart_machine_competing_risks()`): `time` positive, `cause` 0 for censoring and 1, ..., C for the cause, each of
    /// which must occur (C at least 2)
    pub fn bart_machine_competing_risks(&self, covariates: &Table<'_>, time: &[f64], cause: &[i32], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.run().bart_machine_competing_risks(covariates, time, cause, wrapper)
    }
    /// Recurrent events (R's `bart_machine_recurrent()`): the event times of every subject, increasing and not after its `end_time`
    pub fn bart_machine_recurrent<H: AsRef<[f64]>>(
        &self,
        covariates: &Table<'_>,
        event_times: &[H],
        end_time: &[f64],
        wrapper: &WrapperOptions,
    ) -> Result<WrapperModel> {
        self.run().bart_machine_recurrent(covariates, event_times, end_time, wrapper)
    }
    /// A hurdle model (R's `bart_machine_hurdle()`) of `y`, which is not negative, with zeros and at least 5 positive values
    pub fn bart_machine_hurdle(&self, covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.run().bart_machine_hurdle(covariates, y, wrapper)
    }
    /// Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R's `bart_machine_count()`): the logarithm of the rate is a sum of trees, and
    /// the mean of a row is its exposure times its rate. `y`: whole numbers, not negative and not all 0. Of [`WrapperOptions`] it takes `family`, `exposure`, `prior_sd`,
    /// `dispersion_prior` and `conf_level`; of [`Options`] not `sample_k(true)`, `num_warm_start`, `dispersed_starts` and those of the error variance (`q`, `nu`, `s_sq_y`,
    /// `sig_sq_est`), which a count model does not have. [`WrapperModel::predict_count`] predicts.
    pub fn bart_machine_count(&self, covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.run().bart_machine_count(covariates, y, wrapper)
    }
}

impl Run<'_> {
    fn fit_wrapper(
        &mut self,
        covariates: &Table<'_>,
        kind: Kind,
        wrapper: &WrapperOptions,
        call: impl FnOnce(*const ffi::bart_table, &ffi::bart_options, &ffi::bart_wrapper_options, i32, ffi::bart_progress, *mut std::ffi::c_void, *mut *mut ffi::bart_wrapper) -> ffi::bart_status,
    ) -> Result<WrapperModel> {
        let raw = RawWrapperCall::new(self.options, covariates, kind, wrapper)?;
        let o = &raw.options;
        let mut model = std::ptr::null_mut();
        with_progress(&mut self.progress, |progress, user| call(raw.table.as_ptr(), &o.options, raw.wrapper(), o.num_threads, progress, user, &mut model))?;
        WrapperModel::fitted(model, self.options)
    }

    pub fn bart_machine_causal(&mut self, covariates: &Table<'_>, treatment: &[f64], y: &[f64], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        check_causal(covariates, treatment, y, wrapper)?;
        self.fit_wrapper(covariates, Kind::Causal, wrapper, |t, o, w, threads, progress, user, out| unsafe {
            ffi::bart_fit_causal(t, treatment.as_ptr(), y.as_ptr(), o, w, threads, progress, user, out)
        })
    }

    pub fn bart_machine_survival(&mut self, covariates: &Table<'_>, time: &[f64], event: &[i32], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.fit_events(covariates, time, event, Kind::Survival, wrapper)
    }

    pub fn bart_machine_competing_risks(&mut self, covariates: &Table<'_>, time: &[f64], cause: &[i32], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        self.fit_events(covariates, time, cause, Kind::CompetingRisks, wrapper)
    }

    fn fit_events(&mut self, covariates: &Table<'_>, time: &[f64], event: &[i32], kind: Kind, wrapper: &WrapperOptions) -> Result<WrapperModel> {
        check_events(covariates, time, event, kind)?;
        self.fit_wrapper(covariates, kind, wrapper, |t, o, w, threads, progress, user, out| unsafe {
            ffi::bart_fit_events(t, time.as_ptr(), event.as_ptr(), o, w, threads, progress, user, out)
        })
    }

    pub fn bart_machine_recurrent<H: AsRef<[f64]>>(
        &mut self,
        covariates: &Table<'_>,
        event_times: &[H],
        end_time: &[f64],
        wrapper: &WrapperOptions,
    ) -> Result<WrapperModel> {
        let h = Histories::new(event_times, end_time, covariates.num_rows())?;
        self.fit_wrapper(covariates, Kind::Recurrent, wrapper, |t, o, w, threads, progress, user, out| unsafe {
            ffi::bart_fit_recurrent(t, h.offsets.as_ptr(), h.times.as_ptr(), end_time.as_ptr(), o, w, threads, progress, user, out)
        })
    }

    pub fn bart_machine_hurdle(&mut self, covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        check_hurdle(covariates, y)?;
        self.fit_wrapper(covariates, Kind::Hurdle, wrapper, |t, o, w, threads, progress, user, out| unsafe {
            ffi::bart_fit_hurdle(t, y.as_ptr(), o, w, threads, progress, user, out)
        })
    }

    pub fn bart_machine_count(&mut self, covariates: &Table<'_>, y: &[f64], wrapper: &WrapperOptions) -> Result<WrapperModel> {
        check_count(covariates, y, wrapper)?;
        self.fit_wrapper(covariates, Kind::Count, wrapper, |t, o, w, threads, progress, user, out| unsafe {
            ffi::bart_fit_count(t, y.as_ptr(), o, w, threads, progress, user, out)
        })
    }
}

/// A model built on the fits: causal effects, survival, competing risks, recurrent events, a hurdle model or counts. Its functions for another kind
/// return [`Error::Invalid`].
///
/// Several threads can use it at once; it is freed when it is dropped.
pub struct WrapperModel {
    pointer: NonNull<ffi::bart_wrapper>,
    num_threads: usize,
    verbose: bool,
}

// SAFETY: as for Model: the engine's wrapper models are read-only after fitting, and only Drop frees one
unsafe impl Send for WrapperModel {}
unsafe impl Sync for WrapperModel {}

impl Drop for WrapperModel {
    fn drop(&mut self) {
        unsafe { ffi::bart_wrapper_free(self.pointer.as_ptr()) }
    }
}

impl std::fmt::Debug for WrapperModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("WrapperModel").field("kind", &self.kind()).field("num_samples", &self.num_samples()).finish_non_exhaustive()
    }
}

/// The forest of one role of a [`WrapperModel`]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Role {
    /// "outcome", "propensity"; "event_1", ...; "intensity"; "zero", "positive"
    pub name: String,
    pub num_trees: usize,
}

impl WrapperModel {
    fn from_raw(pointer: *mut ffi::bart_wrapper, num_threads: usize) -> Result<Self> {
        match NonNull::new(pointer) {
            Some(pointer) => Ok(WrapperModel { pointer, num_threads, verbose: false }),
            None => Err(Error::Failed("the engine gave no model".into())),
        }
    }
    /// One that was just built, with the settings that a model keeps
    pub(crate) fn fitted(pointer: *mut ffi::bart_wrapper, options: &Options) -> Result<Self> {
        let mut model = WrapperModel::from_raw(pointer, options.num_threads)?;
        model.verbose = options.verbose;
        warn(model.fit_warning()?);
        Ok(model)
    }
    /// What a fit warns of on the standard error, always: a covariate of numbers with the name of a column that the model adds is called `x_<name>` in the trees; new data
    /// keep the name. `None`: there is none
    pub fn fit_warning(&self) -> Result<Option<String>> {
        some_text(|buffer, size| unsafe { ffi::bart_wrapper_fit_warning(self.raw(), buffer, size) })
    }
    pub(crate) fn raw(&self) -> *const ffi::bart_wrapper {
        self.pointer.as_ptr()
    }
    fn threads(&self) -> Result<i32> {
        int("num_threads", self.num_threads)
    }

    // ---- saving: version 3 of the model file, which R's bart_machine_save() also writes and bart_machine_load() reads

    pub fn bart_machine_save(&self, path: impl AsRef<Path>) -> Result<()> {
        Ok(std::fs::write(path, self.to_bytes()?)?)
    }
    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        bytes_of(|buffer, size| unsafe { ffi::bart_wrapper_serialize(self.raw(), buffer, size) })
    }
    pub fn from_bytes(bytes: &[u8]) -> Result<Self> {
        let mut model = std::ptr::null_mut();
        check(unsafe { ffi::bart_wrapper_deserialize(bytes.as_ptr(), bytes.len(), &mut model) })?;
        WrapperModel::from_raw(model, all_threads())
    }

    // ---- what it is

    pub fn kind(&self) -> Kind {
        Kind::from_code(unsafe { ffi::bart_wrapper_kind(self.raw()) }).unwrap_or(Kind::Regression)
    }
    pub fn use_missing_data(&self) -> bool {
        unsafe { ffi::bart_wrapper_use_missing_data(self.raw()) != 0 }
    }
    /// The posterior draws of each forest
    pub fn num_samples(&self) -> usize {
        unsafe { ffi::bart_wrapper_num_samples(self.raw()).max(0) as usize }
    }
    /// The forests by role
    pub fn roles(&self) -> Vec<Role> {
        let m = self.raw();
        unsafe {
            (0..ffi::bart_wrapper_num_roles(m))
                .map(|r| Role { name: text(ffi::bart_wrapper_role(m, r)), num_trees: ffi::bart_wrapper_num_trees(m, r).max(0) as usize })
                .collect()
        }
    }
    /// The columns of the covariates, which new data must have
    pub fn training_columns(&self) -> Vec<TrainingColumn> {
        let m = self.raw();
        unsafe {
            (0..ffi::bart_wrapper_num_columns(m))
                .map(|j| TrainingColumn {
                    name: text(ffi::bart_wrapper_column_name(m, j)),
                    levels: (0..ffi::bart_wrapper_column_num_levels(m, j)).map(|l| text(ffi::bart_wrapper_column_level(m, j, l))).collect(),
                })
                .collect()
        }
    }
    /// The features of the covariates' model matrix
    pub fn feature_names(&self) -> Vec<String> {
        let m = self.raw();
        unsafe { (0..ffi::bart_wrapper_num_features(m)).map(|j| text(ffi::bart_wrapper_feature_name(m, j))).collect() }
    }
    /// For display: the level of a binary response of a causal model coded 1
    pub fn event_level(&self) -> Option<String> {
        let level = unsafe { ffi::bart_wrapper_event_level(self.raw()) };
        (!level.is_null()).then(|| text(level))
    }
    /// The threads that predictions use: first those of the options, or all for a loaded model. The results do not depend on it.
    pub fn num_threads(&self) -> usize {
        self.num_threads
    }
    pub fn set_num_threads(&mut self, num_threads: usize) {
        self.num_threads = num_threads;
    }
    /// Whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are ignored
    /// ([`new_data_warning`](WrapperModel::new_data_warning)): first as in the options, off for a loaded model
    pub fn verbose(&self) -> bool {
        self.verbose
    }
    pub fn set_verbose(&mut self, verbose: bool) {
        self.verbose = verbose;
    }
    /// R's warning about features of new data that the training data did not have (columns, or levels of a factor), which predictions ignore; `None`:
    /// there are none
    pub fn new_data_warning(&self, covariates: &Table<'_>) -> Result<Option<String>> {
        let table = RawTable::new(covariates)?;
        some_text(|buffer, size| unsafe { ffi::bart_wrapper_new_data_warning(self.raw(), table.as_ptr(), buffer, size) })
    }
    fn warn_of(&self, covariates: &Table<'_>) -> Result<()> {
        if self.verbose {
            warn(self.new_data_warning(covariates)?);
        }
        Ok(())
    }

    /// What R's `print()` and `$estimates` show, which the file holds besides the forests: for causal effects `estimates` (3 x 4: ATE, ATT,
    /// ATC by mean, sd, lower, upper), `ate_draws`, ...; for the others the grid `times` and counts. The names are in `bart.h`.
    pub fn summary_values(&self) -> Result<Results> {
        results(|out| unsafe { ffi::bart_wrapper_summary(self.raw(), out) })
    }
    /// R's `print()` of the model (and `summary()` of a causal one), line for line; [`WrapperModel::summary_values`] gives the numbers
    pub fn summary(&self) -> Result<String> {
        text_of(|buffer, size| unsafe { ffi::bart_wrapper_summary_text(self.raw(), buffer, size) })
    }
    /// What only fitting gives, at the training rows; empty after loading. Survival, competing risks and recurrent events: the person-time
    /// records `record_subject` (from 0), `record_time` (the position in the grid `times` of [`WrapperModel::summary_values`], from 0), `record_y`
    /// and, for recurrent events, `record_num_previous`, `record_time_since`.
    pub fn fit_results(&self) -> Result<Results> {
        results(|out| unsafe { ffi::bart_wrapper_fit_results(self.raw(), out) }).map(record_time_from_0)
    }

    // ---- predictions

    /// Causal: the effects at new rows (`cate_draws`, `cate_mean`, `cate_sd`, `cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`, `sd_1`).
    /// `new_propensity`: the rows' if the model was given scores, else `None`.
    pub fn predict_causal(&self, covariates: &Table<'_>, new_propensity: Option<&[f64]>, conf_level: f64) -> Result<Results> {
        if let Some(scores) = new_propensity {
            rows("the propensity scores", scores.len(), covariates)?;
        }
        self.warn_of(covariates)?;
        let t = RawTable::new(covariates)?;
        let scores = new_propensity.map_or(std::ptr::null(), <[f64]>::as_ptr);
        let threads = self.threads()?;
        results(|out| unsafe { ffi::bart_wrapper_causal_effects(self.raw(), t.as_ptr(), scores, conf_level, threads, out) })
    }

    /// Survival and competing risks: the curves at new rows on the grid of times, the restricted mean survival time up to `rmst_horizon` (`None`:
    /// the last time of the grid), median survival times (infinite where the curve never reaches 1/2) and their summaries as R's `predict()`
    pub fn predict_survival(&self, covariates: &Table<'_>, rmst_horizon: Option<f64>, conf_level: f64) -> Result<Results> {
        self.warn_of(covariates)?;
        let t = RawTable::new(covariates)?;
        let threads = self.threads()?;
        results(|out| unsafe { ffi::bart_wrapper_event_curves(self.raw(), t.as_ptr(), rmst_horizon.unwrap_or(f64::NAN), conf_level, threads, out) })
    }

    /// Survival and competing risks: the ratio of the average hazards of `event` (from 1) over `new_data_1` and over `new_data_0` at each time of the
    /// grid and of their sums (last): `mean`, `median`, `lower`, `upper`
    pub fn bart_machine_hazard_ratio(&self, new_data_1: &Table<'_>, new_data_0: &Table<'_>, event: usize, conf_level: f64) -> Result<Results> {
        self.warn_of(new_data_1)?;
        self.warn_of(new_data_0)?;
        let (t1, t0) = (RawTable::new(new_data_1)?, RawTable::new(new_data_0)?);
        let (event, threads) = (int("event", event)?, self.threads()?);
        results(|out| unsafe { ffi::bart_wrapper_hazard_ratio(self.raw(), t1.as_ptr(), t0.as_ptr(), event, conf_level, threads, out) })
    }

    /// Recurrent events at new subjects with their histories (as for fitting): the person-time records (`record_subject` and `record_time`, the
    /// position in the grid of times, from 0), the intensity and its cumulative sum per record, and the expected number of events per subject
    pub fn predict_recurrent<H: AsRef<[f64]>>(&self, covariates: &Table<'_>, event_times: &[H], end_time: &[f64], conf_level: f64) -> Result<Results> {
        let h = Histories::new(event_times, end_time, covariates.num_rows())?;
        self.warn_of(covariates)?;
        let t = RawTable::new(covariates)?;
        let threads = self.threads()?;
        results(|out| unsafe {
            ffi::bart_wrapper_recurrent(self.raw(), t.as_ptr(), h.offsets.as_ptr(), h.times.as_ptr(), end_time.as_ptr(), conf_level, threads, out)
        })
        .map(record_time_from_0)
    }

    /// Hurdle: `mean`, `sd`, `lower`, `upper` of E(y | x), the predictive interval `pi_lower`, `pi_upper`, `prob_zero`, `positive_mean` and,
    /// with `keep_draws`, `mean_draws` and `predictive_draws`. `seed` of the predictive draws: `None` for the model's (a fresh one if it has
    /// none).
    pub fn predict_hurdle(&self, covariates: &Table<'_>, conf_level: f64, seed: Option<i32>, keep_draws: bool) -> Result<Results> {
        self.warn_of(covariates)?;
        let t = RawTable::new(covariates)?;
        let threads = self.threads()?;
        let seed_pointer = seed.as_ref().map_or(std::ptr::null(), |s| s as *const i32);
        results(|out| unsafe { ffi::bart_wrapper_hurdle(self.raw(), t.as_ptr(), conf_level, seed_pointer, keep_draws.into(), threads, out) })
    }

    /// Counts: `mean`, `sd`, `lower`, `upper` of the expected count, `pi_lower`, `pi_upper`, the prediction interval of a new count (whole numbers, from its exact
    /// predictive distribution, so it covers at least `conf_level`), `prob_zero`, the probability that it is 0, and, with `keep_draws`, `mean_draws`. `exposure`: a
    /// positive number per row, or one for all; `None`: 1 each, so that the expected count is the rate. R's default of `conf_level` is that of the model
    /// (`summary_values()?["conf_level"]`).
    pub fn predict_count(&self, covariates: &Table<'_>, exposure: Option<&[f64]>, conf_level: f64, keep_draws: bool) -> Result<Results> {
        let each = match exposure {
            Some(&[one]) => Some(vec![one; covariates.num_rows()]),
            Some(given) => {
                rows("the exposure", given.len(), covariates)?;
                Some(given.to_vec())
            }
            None => None,
        };
        self.warn_of(covariates)?;
        let t = RawTable::new(covariates)?;
        let threads = self.threads()?;
        let exposure = each.as_ref().map_or(std::ptr::null(), |e| e.as_ptr());
        results(|out| unsafe { ffi::bart_wrapper_count(self.raw(), t.as_ptr(), exposure, conf_level, keep_draws.into(), threads, out) })
    }
}

/// A model of any kind, as [`bart_machine_load`] gives it. `try_into()` makes the type of its kind of it:
///
/// ```no_run
/// let model: bartmachine::Model = bartmachine::bart_machine_load("model.bart")?.try_into()?;
/// # Ok::<(), bartmachine::Error>(())
/// ```
#[derive(Debug)]
#[non_exhaustive]
pub enum AnyModel {
    /// regression or classification
    Plain(Model),
    /// causal effects, survival, competing risks, recurrent events, hurdle or counts
    Wrapper(WrapperModel),
    /// three or more classes
    Multiclass(crate::MulticlassModel),
    /// a linear part, random intercepts, a censored or ordinal response, or heteroskedastic noise
    Extended(crate::ExtendedModel),
    /// a Bayesian causal forest
    Bcf(crate::BcfModel),
}

macro_rules! only {
    ($($variant:ident: $model:ty),*) => {$(
        /// An [`Error::Invalid`] that names the kind for a model of another type
        impl TryFrom<AnyModel> for $model {
            type Error = Error;
            fn try_from(model: AnyModel) -> Result<Self> {
                match model {
                    AnyModel::$variant(model) => Ok(model),
                    other => invalid(format!("a model of the kind {} is no AnyModel::{}", other.kind(), stringify!($variant))),
                }
            }
        }
    )*};
}

only!(Plain: Model, Wrapper: WrapperModel, Multiclass: crate::MulticlassModel, Extended: crate::ExtendedModel, Bcf: crate::BcfModel);

impl AnyModel {
    pub fn kind(&self) -> Kind {
        match self {
            AnyModel::Plain(m) if m.is_classification() => Kind::Classification,
            AnyModel::Plain(_) => Kind::Regression,
            AnyModel::Wrapper(m) => m.kind(),
            AnyModel::Multiclass(m) => m.kind(),
            AnyModel::Extended(m) => m.kind(),
            AnyModel::Bcf(m) => m.kind(),
        }
    }
}

/// R's `bart_machine_load()`: reads a model file of any kind, as [`Kind::of_bytes`] tells it
///
/// ```no_run
/// match bartmachine::bart_machine_load("model.bart")? {
///     bartmachine::AnyModel::Plain(model) => println!("{} trees", model.num_trees()),
///     bartmachine::AnyModel::Wrapper(model) => println!("a model of the kind {}", model.kind()),
///     _ => {}
/// }
/// # Ok::<(), bartmachine::Error>(())
/// ```
pub fn bart_machine_load(path: impl AsRef<Path>) -> Result<AnyModel> {
    from_bytes(&std::fs::read(path)?)
}

/// [`bart_machine_load`] from the bytes of a file
pub fn from_bytes(bytes: &[u8]) -> Result<AnyModel> {
    Ok(match Kind::of_bytes(bytes)? {
        Kind::Regression | Kind::Classification => AnyModel::Plain(Model::from_bytes(bytes)?),
        Kind::MulticlassSequential | Kind::MulticlassProbitIndependent | Kind::MulticlassProbit | Kind::MulticlassLogit => {
            AnyModel::Multiclass(crate::MulticlassModel::from_bytes(bytes)?)
        }
        Kind::LinearPart | Kind::RandomIntercepts | Kind::Ordinal | Kind::Heteroskedastic | Kind::Censored | Kind::LogResponse
        | Kind::Quantile | Kind::NonparametricErrors => {
            AnyModel::Extended(crate::ExtendedModel::from_bytes(bytes)?)
        }
        Kind::Bcf => AnyModel::Bcf(crate::BcfModel::from_bytes(bytes)?),
        _ => AnyModel::Wrapper(WrapperModel::from_bytes(bytes)?),
    })
}
