//! The models whose sampler does more than the trees, and Bayesian causal forests (bartMachine 2.3.0): R's `bartMachine()` with `linear_covariates`,
//! `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `nonparametric_errors` or an ordered factor, and `bart_machine_bcf()`

use crate::engine::{all_threads, c_text, check, int, say, text, warn, with_progress, RawTable};
use crate::error::{invalid, Error, Result};
use crate::errors::quantile_errors;
use crate::model::{bytes_of, some_text, text_of};
use crate::options::RawOptions;
use crate::ordinal::RawOrdinal;
use crate::run::checked;
use crate::wrappers::results;
use crate::tuning::warn_of_unreliable_means;
use crate::{Kind, Matrix, Model, Options, OverlapRule, QuantileErrors, Response, Results, Run, SummarizePosteriorVia, Table, TrainingColumn};
use bartmachine_sys as ffi;
use std::ffi::{c_char, CString};
use std::path::Path;
use std::ptr::NonNull;

/// The link of an ordinal response
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[non_exhaustive]
pub enum OrdinalLink {
    /// The cumulative probit model (R's default)
    #[default]
    Probit,
    /// The cumulative complementary log-log model, which takes neither a linear part nor random intercepts
    Cloglog,
}

/// The parts of an [`ExtendedModel`] besides its trees, whose settings are the [`Options`]. They can be combined, but censoring and heteroskedastic noise
/// need a regression.
///
/// ```
/// use bartmachine::ExtendedOptions;
/// let parts = ExtendedOptions::new().linear_covariates(["dose"]).random_intercepts("clinic");
/// assert_eq!((parts.num_variance_trees, parts.prob_rule_class), (50, 0.5));
/// ```
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct ExtendedOptions {
    /// Names of columns of numbers that enter linearly; the trees do not split on them
    pub linear_covariates: Vec<String>,
    /// The name of a factor whose levels are groups with an intercept each; the trees do not split on it either
    pub random_intercepts: Option<String>,
    /// Regression: whether the response of the row is right censored, so that it is above the one given
    pub censored: Option<Vec<bool>>,
    /// Regression, instead of `censored`: the response of the row lies between the one given and this (equal: it was observed; infinite: right censored)
    pub y_upper: Option<Vec<f64>>,
    /// Regression: the standard deviation of the noise depends on the predictors, by a forest of its own
    pub heteroskedastic: bool,
    /// The trees of that forest
    pub num_variance_trees: usize,
    /// Heteroskedastic models only: how much the standard deviation s(x) of the noise may vary a priori, the prior standard deviation of log s^2(x), from 0.01 to 10
    /// (1.5). With a probability of about 95% s(x) is a priori within a factor of `exp(variance_prior_sd)` of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75
    pub variance_prior_sd: f64,
    /// The link of [`Options::bart_machine_ordinal`]
    pub ordinal_link: OrdinalLink,
    /// Classification: the probability above which a class is predicted, in the summary (R's `prob_rule_class`)
    pub prob_rule_class: f64,
}

fn raw_extended() -> ffi::bart_extended_options {
    // SAFETY: numbers and pointers, for which zero is a value
    let mut c: ffi::bart_extended_options = unsafe { std::mem::zeroed() };
    unsafe { ffi::bart_extended_options_default(&mut c, std::mem::size_of::<ffi::bart_extended_options>()) };
    c
}

impl Default for ExtendedOptions {
    fn default() -> Self {
        let c = raw_extended();
        ExtendedOptions {
            linear_covariates: Vec::new(),
            random_intercepts: None,
            censored: None,
            y_upper: None,
            heteroskedastic: c.heteroskedastic != 0,
            num_variance_trees: c.num_variance_trees.max(0) as usize,
            variance_prior_sd: c.variance_prior_sd,
            ordinal_link: OrdinalLink::default(),
            prob_rule_class: c.prob_rule,
        }
    }
}

macro_rules! setters {
    ($of:ident; $($name:ident: $type:ty),* $(,)?) => {$(
        #[doc = concat!("Sets [`", stringify!($name), "`](", stringify!($of), "#structfield.", stringify!($name), ").")]
        #[must_use]
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = $name;
            self
        }
    )*};
}

impl ExtendedOptions {
    /// The defaults of the engine: none of the parts
    pub fn new() -> Self {
        ExtendedOptions::default()
    }
    setters!(ExtendedOptions; heteroskedastic: bool, num_variance_trees: usize, variance_prior_sd: f64, ordinal_link: OrdinalLink, prob_rule_class: f64);
    /// Sets [`linear_covariates`](ExtendedOptions#structfield.linear_covariates).
    #[must_use]
    pub fn linear_covariates<S: AsRef<str>>(mut self, names: impl IntoIterator<Item = S>) -> Self {
        self.linear_covariates = names.into_iter().map(|s| s.as_ref().to_string()).collect();
        self
    }
    /// Sets [`random_intercepts`](ExtendedOptions#structfield.random_intercepts).
    #[must_use]
    pub fn random_intercepts(mut self, name: &str) -> Self {
        self.random_intercepts = Some(name.to_string());
        self
    }
    /// Sets [`censored`](ExtendedOptions#structfield.censored).
    #[must_use]
    pub fn censored(mut self, censored: impl Into<Vec<bool>>) -> Self {
        self.censored = Some(censored.into());
        self
    }
    /// Sets [`y_upper`](ExtendedOptions#structfield.y_upper).
    #[must_use]
    pub fn y_upper(mut self, y_upper: impl Into<Vec<f64>>) -> Self {
        self.y_upper = Some(y_upper.into());
        self
    }
}

/// Texts as C takes them
pub(crate) struct Names {
    _texts: Vec<CString>,
    pointers: Vec<*const c_char>,
}

impl Names {
    pub(crate) fn new<S: AsRef<str>>(names: &[S]) -> Result<Self> {
        let texts = names.iter().map(|n| c_text(n.as_ref())).collect::<Result<Vec<_>>>()?;
        let pointers = texts.iter().map(|t| t.as_ptr()).collect();
        Ok(Names { _texts: texts, pointers })
    }
    pub(crate) fn as_ptr(&self) -> *const *const c_char {
        if self.pointers.is_empty() {
            std::ptr::null()
        } else {
            self.pointers.as_ptr()
        }
    }
}

/// The options of C with what they point to
pub(crate) struct RawExtendedOptions {
    pub(crate) options: ffi::bart_extended_options,
    _linear: Names,
    _random: Option<CString>,
    _upper: Option<Vec<f64>>,
}

impl RawExtendedOptions {
    /// `y`: the response of a regression or classification
    pub(crate) fn new(e: &ExtendedOptions, y: Option<&[f64]>, rows: usize) -> Result<Self> {
        let mut c = raw_extended();
        let linear = Names::new(&e.linear_covariates)?;
        (c.linear_covariates, c.num_linear_covariates) = (linear.as_ptr(), int("the number of linear covariates", e.linear_covariates.len())?);
        let random = e.random_intercepts.as_deref().map(c_text).transpose()?;
        c.random_intercepts = random.as_ref().map_or(std::ptr::null(), |r| r.as_ptr());
        let upper = match (&e.censored, &e.y_upper, y) {
            (None, None, _) => None,
            (Some(_), Some(_), _) => return invalid("give censored or y_upper, not both"),
            (_, _, None) => return invalid("an ordinal response cannot be censored"),
            (Some(censored), _, Some(y)) if censored.len() == rows => Some(y.iter().zip(censored).map(|(&v, &c)| if c { f64::INFINITY } else { v }).collect()),
            (_, Some(upper), _) if upper.len() == rows => Some(upper.clone()),
            _ => return invalid("censored or y_upper must have a value per row of the data"),
        };
        c.y_upper = upper.as_ref().map_or(std::ptr::null(), |u: &Vec<f64>| u.as_ptr());
        c.heteroskedastic = e.heteroskedastic.into();
        c.num_variance_trees = int("num_variance_trees", e.num_variance_trees)?;
        c.ordinal_link = match e.ordinal_link {
            OrdinalLink::Probit => 0,
            OrdinalLink::Cloglog => 1,
        };
        c.prob_rule = e.prob_rule_class;
        c.variance_prior_sd = e.variance_prior_sd;
        // moving the vectors does not move what they point to
        Ok(RawExtendedOptions { options: c, _linear: linear, _random: random, _upper: upper })
    }
}

impl Options {
    /// A regression, or a classification of two classes, whose sampler does more than the trees: with at least one of the parts of [`ExtendedOptions`], or
    /// with [`response_transform`](Options#structfield.response_transform), which combines with all of them but censoring, or with
    /// [`quantile`](Options#structfield.quantile), which combines with linear covariates and random intercepts, or with
    /// [`nonparametric_errors`](Options#structfield.nonparametric_errors), which combines with linear covariates only. The
    /// weights and interaction constraints of the options are on all columns of the table, and the constraints must not name one that the trees do not
    /// split on. [`verbose`](Options#structfield.verbose) prints what R prints, as for [`bart_machine`](Options::bart_machine).
    ///
    /// ```
    /// use bartmachine::{ExtendedOptions, Options, Table};
    /// let x: Vec<f64> = (0..60).map(|i| f64::from(i % 10)).collect();
    /// let dose: Vec<f64> = (0..60).map(|i| f64::from(i) / 60.0).collect();
    /// let clinic: Vec<&str> = (0..60).map(|i| ["a", "b", "c"][i % 3]).collect();
    /// let y: Vec<f64> = (0..60).map(|i| (x[i] / 3.0).sin() + 2.0 * dose[i] + (i % 3) as f64).collect();
    /// let table = Table::new().numbers("x", &x)?.numbers("dose", &dose)?.factor("clinic", &clinic)?;
    /// let options = Options::new().num_trees(10).num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let model = options.bart_machine_extended(&table, &y, &ExtendedOptions::new().linear_covariates(["dose"]).random_intercepts("clinic"))?;
    /// let slope = bartmachine::mean(&model.get_linear_part()?["beta"].values);
    /// assert!((slope - 2.0).abs() < 0.5);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_machine_extended<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, extended: &ExtendedOptions) -> Result<ExtendedModel> {
        self.run().bart_machine_extended(data, response, extended)
    }

    /// A model of an ordinal response (R's `bartMachine()` with an ordered factor of three or more levels): a cumulative probit or cloglog model.
    /// `levels`: from the lowest to the highest; each must occur in `labels`.
    pub fn bart_machine_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
    ) -> Result<ExtendedModel> {
        self.run().bart_machine_ordinal(data, labels, levels, extended)
    }

    /// The options of [`bart_machine_bcf`](Options::bart_machine_bcf) with their defaults, which are R's of `bart_machine_bcf()`: more trees and a longer burn-in than
    /// [`Options::new`]
    pub fn for_bcf() -> Self {
        Options::from_raw(&raw_bcf().0)
    }

    /// A Bayesian causal forest (R's `bart_machine_bcf()`; Hahn, Murray and Carvalho 2020): y = mu(x, propensity) + b(x) treatment + noise, with a forest for
    /// mu, whose settings are these options (start from [`Options::for_bcf`]), and one of shallower trees for the effect b. `treatment` is 0 or 1 per
    /// row. Missing values of the covariates are imputed ([`BcfOptions::impute`](BcfOptions#structfield.impute)). A covariate of numbers called `propensity`, as the
    /// column that the model adds, is called `x_propensity` in the trees, with a warning on the standard error; new data keep the name.
    ///
    /// ```
    /// use bartmachine::{BcfOptions, Options, Table};
    /// let x: Vec<f64> = (0..80).map(|i| f64::from(i * 7 % 80) / 80.0).collect();
    /// let treatment: Vec<f64> = (0..80).map(|i| f64::from(i % 2)).collect();
    /// let y: Vec<f64> = (0..80).map(|i| x[i] + 3.0 * treatment[i]).collect();
    /// let options = Options::for_bcf().num_trees(20).num_burn_in(100).num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let model = options.bart_machine_bcf(&Table::new().numbers("x", &x)?, &treatment, &y, &BcfOptions::new())?;
    /// let ate = bartmachine::mean(&model.summary_values()?["ate_draws"].values);
    /// assert!((ate - 3.0).abs() < 0.5, "{ate}");
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_machine_bcf(&self, covariates: &Table<'_>, treatment: &[f64], y: &[f64], bcf: &BcfOptions) -> Result<BcfModel> {
        self.run().bart_machine_bcf(covariates, treatment, y, bcf)
    }
}

/// Prints what `bartMachine(verbose = TRUE)` prints of these models
pub(crate) fn say_extended(table: &RawTable<'_>, o: &RawOptions, e: &RawExtendedOptions, ordinal: bool, target: Option<&str>) -> Result<()> {
    let target = target.map(c_text).transpose()?;
    let target = target.as_ref().map_or(std::ptr::null(), |t| t.as_ptr());
    say(&text_of(|buffer, size| unsafe {
        ffi::bart_extended_fit_messages(table.as_ptr(), &o.options, &e.options, ordinal.into(), target, 0, buffer, size)
    })?);
    Ok(())
}

/// The arguments that the functions of the engine for a Bayesian causal forest share
pub(crate) struct RawBcf<'a> {
    pub table: RawTable<'a>,
    pub options: RawOptions<'a>,
    pub bcf: ffi::bart_bcf_options, // points to the scores of the BcfOptions
    _scores: std::marker::PhantomData<&'a [f64]>,
}

impl<'a> RawBcf<'a> {
    pub fn new(options: &'a Options, covariates: &'a Table<'_>, treatment: &[f64], y: &[f64], bcf: &'a BcfOptions) -> Result<Self> {
        let rows = |name: &str, n: usize| {
            if n == covariates.num_rows() {
                return Ok(());
            }
            invalid(format!("{name} has {n} rows and the data have {}", covariates.num_rows()))
        };
        options.refuse_illustrations("Bayesian causal forests")?;
        rows("treatment", treatment.len())?;
        rows("y", y.len())?;
        let table = RawTable::new(covariates)?;
        let o = RawOptions::new(options, covariates, false)?;
        let mut b = raw_bcf().1;
        b.num_effect_trees = int("num_effect_trees", bcf.num_effect_trees)?;
        (b.effect_alpha, b.effect_beta, b.effect_k) = (bcf.effect_alpha, bcf.effect_beta, bcf.effect_k);
        if let Some(scores) = &bcf.propensity {
            rows("the propensity scores", scores.len())?;
            b.propensity_scores = scores.as_ptr();
        }
        b.overlap_chisq = (bcf.overlap_rule == OverlapRule::Chisq).into();
        if let Some(cut) = bcf.overlap_cut {
            b.overlap_cut = cut;
        }
        b.exclude_flagged = bcf.exclude_flagged.into();
        b.conf_level = bcf.conf_level;
        b.impute = bcf.impute.into();
        Ok(RawBcf { table, options: o, bcf: b, _scores: std::marker::PhantomData })
    }
    /// Prints what R prints before the sampler starts: nothing if the scores are given
    pub fn say(&self) -> Result<()> {
        some_text(|buffer, size| unsafe { ffi::bart_bcf_fit_messages(&self.bcf, buffer, size) })?.iter().for_each(|text| say(text));
        Ok(())
    }
}

impl Run<'_> {
    pub fn bart_machine_extended<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, extended: &ExtendedOptions) -> Result<ExtendedModel> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let e = RawExtendedOptions::new(extended, Some(&response.y), data.num_rows())?;
        if self.options.verbose {
            say_extended(&table, &o, &e, false, response.classes.as_ref().map(|c| c[1].as_str()))?;
        }
        // C has the class coded 1 first
        let labels = response.classes.as_ref().map(|[other, target]| Names::new(&[target, other])).transpose()?;
        let labels = labels.as_ref().map_or(std::ptr::null(), |l| l.as_ptr());
        let mut model = std::ptr::null_mut();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit_extended(table.as_ptr(), response.y.as_ptr(), labels, &o.options, &e.options, o.num_threads, progress, user, &mut model)
        })?;
        let model = ExtendedModel::from_raw(model, self.options.num_threads, self.options.verbose)?;
        if self.options.print_tree_illustrations {
            self.illustrate(&model.trees()?)?;
        }
        Ok(model)
    }

    pub fn bart_machine_ordinal<S: AsRef<str>, L: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        levels: &[L],
        extended: &ExtendedOptions,
    ) -> Result<ExtendedModel> {
        let a = RawOrdinal::new(self.options, data, labels, levels, extended)?;
        if self.options.verbose {
            say_extended(&a.table, &a.options, &a.extended, true, None)?;
        }
        let (o, e) = (&a.options, &a.extended);
        let mut model = std::ptr::null_mut();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit_ordinal(a.table.as_ptr(), a.codes.as_ptr(), a.names.as_ptr(), a.count, &o.options, &e.options, o.num_threads, progress, user, &mut model)
        })?;
        let model = ExtendedModel::from_raw(model, self.options.num_threads, self.options.verbose)?;
        if self.options.print_tree_illustrations {
            self.illustrate(&model.trees()?)?;
        }
        Ok(model)
    }

    pub fn bart_machine_bcf(&mut self, covariates: &Table<'_>, treatment: &[f64], y: &[f64], bcf: &BcfOptions) -> Result<BcfModel> {
        let raw = RawBcf::new(self.options, covariates, treatment, y, bcf)?;
        if self.options.verbose {
            raw.say()?;
        }
        let mut model = std::ptr::null_mut();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit_bcf(raw.table.as_ptr(), treatment.as_ptr(), y.as_ptr(), &raw.options.options, &raw.bcf, raw.options.num_threads, progress, user, &mut model)
        })?;
        BcfModel::fitted(model, self.options)
    }
}

/// What the models of this file have in common: the memory, threads, warnings and files
macro_rules! model {
    ($name:ident, $raw:ident, $free:ident, $serialize:ident, $deserialize:ident, $warning:ident) => {
        // SAFETY: as for Model: the engine's models are read-only after fitting, and only Drop frees one
        unsafe impl Send for $name {}
        unsafe impl Sync for $name {}

        impl Drop for $name {
            fn drop(&mut self) {
                unsafe { ffi::$free(self.pointer.as_ptr()) }
            }
        }

        impl $name {
            pub(crate) fn from_raw(pointer: *mut ffi::$raw, num_threads: usize, verbose: bool) -> Result<Self> {
                match NonNull::new(pointer) {
                    Some(pointer) => Ok($name { pointer, num_threads, verbose }),
                    None => Err(Error::Failed("the engine gave no model".into())),
                }
            }
            pub(crate) fn raw(&self) -> *const ffi::$raw {
                self.pointer.as_ptr()
            }
            fn threads(&self) -> Result<i32> {
                int("num_threads", self.num_threads)
            }
            /// Writes the model (version 3 of the model file), which R's `bart_machine_load()` reads too
            pub fn bart_machine_save(&self, path: impl AsRef<Path>) -> Result<()> {
                Ok(std::fs::write(path, self.to_bytes()?)?)
            }
            pub fn to_bytes(&self) -> Result<Vec<u8>> {
                bytes_of(|buffer, size| unsafe { ffi::$serialize(self.raw(), buffer, size) })
            }
            pub fn from_bytes(bytes: &[u8]) -> Result<Self> {
                let mut model = std::ptr::null_mut();
                check(unsafe { ffi::$deserialize(bytes.as_ptr(), bytes.len(), &mut model) })?;
                $name::from_raw(model, all_threads(), false)
            }
            /// The threads that predictions use: first those of the options, or all for a loaded model. The results do not depend on it.
            pub fn num_threads(&self) -> usize {
                self.num_threads
            }
            pub fn set_num_threads(&mut self, num_threads: usize) {
                self.num_threads = num_threads;
            }
            /// Whether predictions warn on the standard error, as R does, of features of new data that the training data did not have, which are ignored:
            /// first as in the options, off for a loaded model
            pub fn verbose(&self) -> bool {
                self.verbose
            }
            pub fn set_verbose(&mut self, verbose: bool) {
                self.verbose = verbose;
            }
            /// R's warning about features of new data that the training data did not have, which predictions ignore; `None`: there are none
            pub fn new_data_warning(&self, data: &Table<'_>) -> Result<Option<String>> {
                let table = RawTable::new(data)?;
                some_text(|buffer, size| unsafe { ffi::$warning(self.raw(), table.as_ptr(), buffer, size) })
            }
            /// The table of new data, with the warning if the model is verbose
            fn new_table<'t>(&self, data: &'t Table<'_>) -> Result<RawTable<'t>> {
                if self.verbose {
                    warn(self.new_data_warning(data)?);
                }
                RawTable::new(data)
            }
        }
    };
}

/// A model whose sampler does more than the trees, made by [`Options::bart_machine_extended`] or [`Options::bart_machine_ordinal`]. The file holds the labels of the classes or
/// levels, so a loaded model has them.
///
/// Several threads can use it at once; it is freed when it is dropped.
pub struct ExtendedModel {
    pointer: NonNull<ffi::bart_extended>,
    num_threads: usize,
    verbose: bool,
}

model!(ExtendedModel, bart_extended, bart_extended_free, bart_extended_serialize, bart_extended_deserialize, bart_extended_new_data_warning);

impl std::fmt::Debug for ExtendedModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ExtendedModel").field("kind", &self.kind()).field("num_samples", &self.num_samples()).finish_non_exhaustive()
    }
}

impl ExtendedModel {
    /// The first that applies of quantile, log response, ordinal, heteroskedastic, random intercepts, linear part and censored
    pub fn kind(&self) -> Kind {
        Kind::from_code(unsafe { ffi::bart_extended_kind(self.raw()) }).unwrap_or(Kind::Regression)
    }
    /// Whether the response has two classes
    pub fn is_classification(&self) -> bool {
        unsafe { ffi::bart_extended_is_classification(self.raw()) != 0 }
    }
    pub fn is_ordinal(&self) -> bool {
        self.kind() == Kind::Ordinal
    }
    pub fn is_censored(&self) -> bool {
        unsafe { ffi::bart_extended_is_censored(self.raw()) != 0 }
    }
    pub fn is_heteroskedastic(&self) -> bool {
        unsafe { ffi::bart_extended_is_heteroskedastic(self.raw()) != 0 }
    }
    /// Whether it is a model of the logarithm of the response ([`Options::response_transform`]). The predictions, their draws and the intervals are on the scale of
    /// the response; the standard deviation of the noise, the linear part, [`trees`](ExtendedModel::trees), the fitted values of
    /// [`fit_results`](ExtendedModel::fit_results) and the summary are on that of its logarithm.
    pub fn is_log_response(&self) -> bool {
        unsafe { ffi::bart_extended_is_log_response(self.raw()) != 0 }
    }
    /// The probability of the quantile of the response that the model is of ([`Options::quantile`](Options#structfield.quantile)). The predictions, their draws and the credible
    /// intervals are then of that quantile, and the sigma^2 of [`trees`](ExtendedModel::trees) is the variance of the working (asymmetric Laplace) errors, not that of
    /// the noise.
    pub fn quantile(&self) -> Option<f64> {
        Some(unsafe { ffi::bart_extended_quantile(self.raw()) }).filter(|v| !v.is_nan())
    }
    /// Whether the errors are a Dirichlet-process mixture of normals ([`Options::nonparametric_errors`]). `mean` of the predictions is then E(y | x), in every draw f(x) plus
    /// the mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal errors.
    pub fn has_nonparametric_errors(&self) -> bool {
        unsafe { ffi::bart_extended_has_nonparametric_errors(self.raw()) != 0 }
    }
    /// The number of posterior draws
    pub fn num_samples(&self) -> usize {
        unsafe { ffi::bart_extended_num_samples(self.raw()).max(0) as usize }
    }
    fn names(&self, count: i32, name: unsafe extern "C" fn(*const ffi::bart_extended, i32) -> *const c_char) -> Vec<String> {
        (0..count).map(|i| text(unsafe { name(self.raw(), i) })).collect()
    }
    /// Of an ordinal model the levels, from the lowest; of a classification the two classes, of which the second is the one whose probability is predicted, as
    /// [`Model::classes`]; empty for a regression
    pub fn classes(&self) -> Vec<String> {
        let mut labels = self.names(unsafe { ffi::bart_extended_num_labels(self.raw()) }, ffi::bart_extended_label);
        if self.is_classification() {
            labels.reverse();
        }
        labels
    }
    /// The columns that enter linearly
    pub fn linear_covariates(&self) -> Vec<String> {
        self.names(unsafe { ffi::bart_extended_num_linear_covariates(self.raw()) }, ffi::bart_extended_linear_covariate)
    }
    /// The column whose levels have intercepts of their own
    pub fn random_intercepts(&self) -> Option<String> {
        let name = unsafe { ffi::bart_extended_random_intercepts(self.raw()) };
        (!name.is_null()).then(|| text(name))
    }
    /// The levels of [`random_intercepts`](ExtendedModel::random_intercepts)
    pub fn groups(&self) -> Vec<String> {
        self.names(unsafe { ffi::bart_extended_num_groups(self.raw()) }, ffi::bart_extended_group)
    }
    /// The trees as a model of their own, for what is asked about trees: columns and features, split counts and shares, the shapes of the trees, the draws of
    /// sigma^2, the record of the sampler. Its predictions leave the other parts out: [`predict`](ExtendedModel::predict) is that of the whole model.
    pub fn trees(&self) -> Result<Model> {
        let mut trees = std::ptr::null_mut();
        check(unsafe { ffi::bart_extended_trees(self.raw(), &mut trees) })?;
        let classes = if self.is_classification() { <[String; 2]>::try_from(self.classes()).ok() } else { None };
        Model::from_raw(trees, classes, self.num_threads)
    }

    /// The predictions at the rows of `data`, which needs every column of the training data. A group that the training data did not have has the intercept 0,
    /// and the variance of the intercepts as further noise. The results: `mean` (the response, the probability of the second class, or the latent mean of an
    /// ordinal model), `lower`, `upper` (its credible interval); regression: `y_hat` (the prediction, here the mean) and, of a model of the logarithm of the response, `unreliable_means`
    /// (one number: of how many rows a few extreme draws rule the mean, which can then be far too large, see [`predict_via`](ExtendedModel::predict_via)), `prediction_lower`, `prediction_upper` (the interval of a new response),
    /// `sd_mean` (the posterior mean of the standard deviation of the noise), but not of a [`quantile`](ExtendedModel::quantile): for an interval that contains a new response
    /// with probability 0.9, build two models, of the quantiles 0.05 and 0.95, and take the predictions of both; ordinal: `class_probs` (rows x levels), `class` (the number of the most
    /// probable level, from 0). With `keep_draws` also `draws` (rows x draws), `sd_draws` (regression) and `class_draws` (ordinal, rows x (draws *
    /// levels), level after level).
    pub fn predict(&self, data: &Table<'_>, conf_level: f64, keep_draws: bool) -> Result<Results> {
        self.predict_via(data, conf_level, keep_draws, SummarizePosteriorVia::Mean)
    }

    /// [`predict`](ExtendedModel::predict) where the prediction `y_hat` of a regression is the mean, the median or the mode of the posterior draws (R's `summarize_posterior_via`).
    /// For a model of the logarithm of the response whose noise depends on the predictors take the median: the posterior mean of such a model does not exist, and a few extreme draws can make
    /// the average far too large. `unreliable_means` says at how many rows they do (only with the mean), and with [`verbose`](ExtendedModel::set_verbose) R's warning is written to the
    /// standard error. Classification and ordinal models take only the mean.
    pub fn predict_via(&self, data: &Table<'_>, conf_level: f64, keep_draws: bool, summarize_posterior_via: SummarizePosteriorVia) -> Result<Results> {
        let table = self.new_table(data)?;
        let threads = self.threads()?;
        let via = summarize_posterior_via.code();
        let r = results(|out| unsafe { ffi::bart_extended_predict_via(self.raw(), table.as_ptr(), conf_level, keep_draws.into(), via, threads, out) })?;
        warn_of_unreliable_means(self.verbose, &r, data.num_rows())?;
        Ok(r)
    }

    /// R's `bart_predict_for_test_data()` of a model of a [`quantile`](ExtendedModel::quantile): the predicted quantiles at the rows of `new_data`, whose responses `new_y` are
    /// known, and their errors. Those of the other models: [`summary_held_out`](ExtendedModel::summary_held_out).
    ///
    /// ```
    /// use bartmachine::{ExtendedOptions, Options, Table};
    /// let x: Vec<f64> = (0..80).map(|i| f64::from(i * 7 % 80) / 80.0).collect();
    /// let y: Vec<f64> = x.iter().enumerate().map(|(i, x)| x + (i % 5) as f64).collect();
    /// let table = Table::new().numbers("x", &x)?;
    /// let options = Options::new().quantile(0.9).num_trees(10).num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let model = options.bart_machine_extended(&table, &y, &ExtendedOptions::new())?;
    /// let test = model.bart_predict_for_test_data(&table, &y)?;
    /// assert!(test.errors.check_loss < 0.5 && test.errors.share_below > 0.7);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_predict_for_test_data(&self, new_data: &Table<'_>, new_y: &[f64]) -> Result<QuantileTestPredictions> {
        self.bart_predict_for_test_data_via(new_data, new_y, SummarizePosteriorVia::Mean)
    }

    /// [`bart_predict_for_test_data`](ExtendedModel::bart_predict_for_test_data) with the mean, the median or the mode of the posterior draws of the quantile as the predictions. The errors
    /// are those of these predictions.
    pub fn bart_predict_for_test_data_via(
        &self,
        new_data: &Table<'_>,
        new_y: &[f64],
        summarize_posterior_via: SummarizePosteriorVia,
    ) -> Result<QuantileTestPredictions> {
        let Some(quantile) = self.quantile() else {
            return invalid("bart_predict_for_test_data is for quantile models here: summary_held_out has the errors of the others");
        };
        if new_y.len() != new_data.num_rows() {
            return invalid(format!("new_y has {} values and the data have {} rows", new_y.len(), new_data.num_rows()));
        }
        let y_hat = self.predict_via(new_data, 0.95, false, summarize_posterior_via)?["y_hat"].values.clone();
        let errors = quantile_errors(new_y, &y_hat, quantile)?;
        Ok(QuantileTestPredictions { e: new_y.iter().zip(&y_hat).map(|(y, p)| y - p).collect(), y_hat, errors })
    }

    /// R's `bart_machine_get_sd_posterior()`: the posterior draws of the standard deviation of the noise at the rows of `data`, which only a model with
    /// `heteroskedastic` noise has: a row per row of the data and a column per draw. R's `sd_hat` is the mean over the draws.
    /// This is the noise of such a model. The sigsq of its summary is not: it is a constant, the squared range of the
    /// responses, so it can be far above their variance.
    pub fn bart_machine_get_sd_posterior(&self, data: &Table<'_>) -> Result<Matrix<f64>> {
        if !self.is_heteroskedastic() {
            return invalid("This model was not built with heteroskedastic = true.");
        }
        Ok(self.predict(data, 0.95, true)?["sd_draws"].to_matrix())
    }

    /// The class of every row: of an ordinal model the most probable level, of a classification the second class where its probability is more than
    /// `prob_rule_class`
    pub fn predict_class(&self, data: &Table<'_>, prob_rule_class: f64) -> Result<Vec<String>> {
        let classes = self.classes();
        if classes.is_empty() {
            return invalid("a regression model has no classes");
        }
        let predictions = self.predict(data, 0.95, false)?;
        let codes: Vec<usize> = match predictions.get("class") {
            Some(class) => class.values.iter().map(|&k| k as usize).collect(),
            None => predictions["mean"].values.iter().map(|&p| usize::from(p > prob_rule_class)).collect(),
        };
        Ok(codes.into_iter().map(|k| classes[k].clone()).collect())
    }

    /// R's `get_linear_part()`: the draws of what the model has of `beta` (draws x linear covariates, per unit of each), `random_intercepts` (draws x
    /// groups) and `tau_sq` (their variance), on the scale of the response (the probit scale for classes)
    pub fn get_linear_part(&self) -> Result<Results> {
        results(|out| unsafe { ffi::bart_extended_linear_part(self.raw(), out) })
    }
    /// R's `get_cutpoints()` of an ordinal model: a row per draw and a column per cutpoint, one less than the levels
    pub fn get_cutpoints(&self) -> Result<Matrix<f64>> {
        Ok(results(|out| unsafe { ffi::bart_extended_cutpoints(self.raw(), out) })?["cutpoints"].to_matrix())
    }
    /// R's `get_error_density()` of a model with nonparametric errors: the density of the errors y - E(y | x), on the scale of the response, at the points of `grid`; `None`: at
    /// 201 equally spaced points between the 0.001 and the 0.999 quantile of an error. The results: `grid`; `density`, its posterior mean, which is the predictive density
    /// of an error; `intervals` (points x 2), its credible intervals of level `conf_level`; `density_posterior_samples` (points x draws); and by draw `num_clusters`, the
    /// number of clusters of the training rows, and `concentration`.
    pub fn get_error_density(&self, grid: Option<&[f64]>, conf_level: f64) -> Result<Results> {
        if grid.is_some_and(<[f64]>::is_empty) {
            return invalid("the grid must have a point");
        }
        let (at, count) = (grid.map_or(std::ptr::null(), <[f64]>::as_ptr), int("the number of points", grid.map_or(0, <[f64]>::len))?);
        let threads = self.threads()?;
        results(|out| unsafe { ffi::bart_extended_error_density(self.raw(), at, count, conf_level, threads, out) })
    }
    /// The results of the engine for [`pd_plot`](ExtendedModel::pd_plot)
    pub(crate) fn partial_dependence(&self, data: &Table<'_>, feature: i32, values: &[f64]) -> Result<Results> {
        let table = self.new_table(data)?;
        let (count, threads) = (int("the number of values", values.len())?, self.threads()?);
        results(|out| unsafe { ffi::bart_ordinal_partial_dependence(self.raw(), table.as_ptr(), feature, values.as_ptr(), count, threads, out) })
    }
    /// R's `bart_machine_aft_survival()`: the survival curves of a censored model of the logarithm of the time (`log_scale`; else of the time itself) at
    /// increasing `times`. `rmst_horizon`: the end of the restricted mean survival time, `None` for the last of the times. The results: `times`, `survival_mean`,
    /// `survival_lower`, `survival_upper` (times x rows), `median_estimate`, ..., `rmst_mean`, ..., `average_rmst_mean`, ..., `rmst_horizon`,
    /// `average_survival_mean`, ...; with `keep_draws` also `median` and `rmst` (rows x draws).
    pub fn bart_machine_aft_survival(
        &self,
        data: &Table<'_>,
        times: &[f64],
        log_scale: bool,
        rmst_horizon: Option<f64>,
        conf_level: f64,
        keep_draws: bool,
    ) -> Result<Results> {
        let table = self.new_table(data)?;
        let (count, threads, horizon) = (int("the number of times", times.len())?, self.threads()?, rmst_horizon.unwrap_or(f64::NAN));
        results(|out| unsafe {
            ffi::bart_extended_aft_survival(
                self.raw(),
                table.as_ptr(),
                times.as_ptr(),
                count,
                log_scale.into(),
                horizon,
                conf_level,
                keep_draws.into(),
                threads,
                out,
            )
        })
    }
    /// What only fitting gives, at the training rows; empty after loading: `in_sample_mean` and, for an ordinal model, `class_probs`, `class` (from 0) and
    /// `misclassification_error`; of a quantile `check_loss`, `PseudoR1` and `share_below`
    pub fn fit_results(&self) -> Result<Results> {
        results(|out| unsafe { ffi::bart_extended_fit_results(self.raw(), out) })
    }
    /// R's `summary()` (and `print()`) of the model, line for line
    pub fn summary(&self) -> Result<String> {
        text_of(|buffer, size| unsafe { ffi::bart_extended_summary(self.raw(), buffer, size) })
    }
}

/// What [`ExtendedModel::bart_predict_for_test_data`] gives: the predictions of a quantile for rows with a known response, and R's errors of them
#[derive(Debug, Clone, PartialEq)]
pub struct QuantileTestPredictions {
    /// The predicted quantiles
    pub y_hat: Vec<f64>,
    /// The responses minus them
    pub e: Vec<f64>,
    pub errors: QuantileErrors,
}

// ---- Bayesian causal forests

/// The settings of [`Options::bart_machine_bcf`] besides those of mu. The defaults are the engine's, which are R's.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct BcfOptions {
    /// The trees of the effect b(x), and their prior, which makes them shallower than those of mu
    pub num_effect_trees: usize,
    pub effect_alpha: f64,
    pub effect_beta: f64,
    pub effect_k: f64,
    /// One score per row, between 0 and 1; `None`: estimated by a probit model of the treatment
    pub propensity: Option<Vec<f64>>,
    /// The rule that flags units without overlap, and its cut (`None`: 1 for `Sd`, 0.05 for `Chisq`), as in [`WrapperOptions`](crate::WrapperOptions)
    pub overlap_rule: OverlapRule,
    pub overlap_cut: Option<f64>,
    /// Leave the flagged units out of the averages
    pub exclude_flagged: bool,
    /// The level of the intervals at the training rows
    pub conf_level: f64,
    /// Whether missing values of a covariate are imputed (the default): each covariate that has some is predicted from the other covariates by a model (of 250 samples) of the rows that
    /// have it, a number by its posterior mean and a factor by its most probable level among the 10 most frequent. Never from the treatment or the response, which would bias the effects. These
    /// models also impute new data. The uncertainty of the imputed values is not part of that of the effects. If false, missing values are an error. The models are in
    /// the [`BcfModel`], not in its file: a model read from it needs new data without missing values. ([`Options::bart_machine_causal`] can also let the trees use the
    /// missing values: [`use_missing_data`](Options#structfield.use_missing_data).)
    pub impute: bool,
}

fn raw_bcf() -> (ffi::bart_options, ffi::bart_bcf_options) {
    // SAFETY: numbers and pointers, for which zero is a value
    let (mut o, mut b): (ffi::bart_options, ffi::bart_bcf_options) = unsafe { (std::mem::zeroed(), std::mem::zeroed()) };
    unsafe {
        ffi::bart_bcf_options_default(&mut o, std::mem::size_of::<ffi::bart_options>(), &mut b, std::mem::size_of::<ffi::bart_bcf_options>());
    }
    (o, b)
}

impl Default for BcfOptions {
    fn default() -> Self {
        let b = raw_bcf().1;
        BcfOptions {
            num_effect_trees: b.num_effect_trees.max(0) as usize,
            effect_alpha: b.effect_alpha,
            effect_beta: b.effect_beta,
            effect_k: b.effect_k,
            propensity: None,
            overlap_rule: if b.overlap_chisq != 0 { OverlapRule::Chisq } else { OverlapRule::Sd },
            overlap_cut: Some(b.overlap_cut).filter(|c| !c.is_nan()),
            exclude_flagged: b.exclude_flagged != 0,
            conf_level: b.conf_level,
            impute: b.impute != 0,
        }
    }
}

impl BcfOptions {
    /// The defaults of the engine
    pub fn new() -> Self {
        BcfOptions::default()
    }
    setters!(BcfOptions; num_effect_trees: usize, effect_alpha: f64, effect_beta: f64, effect_k: f64, overlap_rule: OverlapRule, exclude_flagged: bool,
        conf_level: f64, impute: bool);
    /// Sets [`propensity`](BcfOptions#structfield.propensity).
    #[must_use]
    pub fn propensity(mut self, scores: impl Into<Vec<f64>>) -> Self {
        self.propensity = Some(scores.into());
        self
    }
    /// Sets [`overlap_cut`](BcfOptions#structfield.overlap_cut).
    #[must_use]
    pub fn overlap_cut(mut self, cut: f64) -> Self {
        self.overlap_cut = Some(cut);
        self
    }
}

/// A Bayesian causal forest, made by [`Options::bart_machine_bcf`]
///
/// Several threads can use it at once; it is freed when it is dropped.
pub struct BcfModel {
    pointer: NonNull<ffi::bart_bcf>,
    num_threads: usize,
    verbose: bool,
}

model!(BcfModel, bart_bcf, bart_bcf_free, bart_bcf_serialize, bart_bcf_deserialize, bart_bcf_new_data_warning);

impl std::fmt::Debug for BcfModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("BcfModel").field("num_trees", &self.num_trees()).field("num_effect_trees", &self.num_effect_trees()).finish_non_exhaustive()
    }
}

impl BcfModel {
    /// The model of a fit, with its warning
    pub(crate) fn fitted(pointer: *mut ffi::bart_bcf, options: &Options) -> Result<Self> {
        let model = BcfModel::from_raw(pointer, options.num_threads, options.verbose)?;
        warn(model.fit_warning()?);
        Ok(model)
    }
    /// What a fit warns of on the standard error, always: a covariate of numbers with the name of a column that the model adds is called `x_<name>` in the trees; new data
    /// keep the name. `None`: there is none
    pub fn fit_warning(&self) -> Result<Option<String>> {
        some_text(|buffer, size| unsafe { ffi::bart_bcf_fit_warning(self.raw(), buffer, size) })
    }
    pub fn kind(&self) -> Kind {
        Kind::Bcf
    }
    /// The number of posterior draws
    pub fn num_samples(&self) -> usize {
        unsafe { ffi::bart_bcf_num_samples(self.raw()).max(0) as usize }
    }
    /// The trees of mu
    pub fn num_trees(&self) -> usize {
        unsafe { ffi::bart_bcf_num_trees(self.raw()).max(0) as usize }
    }
    pub fn num_effect_trees(&self) -> usize {
        unsafe { ffi::bart_bcf_num_effect_trees(self.raw()).max(0) as usize }
    }
    /// Whether the model has a model of the propensity score; false: it was given the scores
    pub fn estimated_propensity(&self) -> bool {
        unsafe { ffi::bart_bcf_estimated_propensity(self.raw()) != 0 }
    }
    /// The columns of the covariates, which new data must have
    pub fn training_columns(&self) -> Vec<TrainingColumn> {
        let m = self.raw();
        unsafe {
            (0..ffi::bart_bcf_num_columns(m))
                .map(|j| TrainingColumn {
                    name: text(ffi::bart_bcf_column_name(m, j)),
                    levels: (0..ffi::bart_bcf_column_num_levels(m, j)).map(|l| text(ffi::bart_bcf_column_level(m, j, l))).collect(),
                })
                .collect()
        }
    }
    /// `num_units`, `num_treated` and `ate_draws`, the draws of the average effect over the training rows; of a model that was not loaded also
    /// `averaged_ate_draws` (over the units not left out), `att_draws`, `atc_draws`, `estimates` (3 x 4: ATE, ATT, ATC by mean, sd, lower, upper), `num_averaged` and `num_flagged`
    pub fn summary_values(&self) -> Result<Results> {
        results(|out| unsafe { ffi::bart_bcf_results(self.raw(), out) })
    }
    /// R's `print()` of the model, line for line; [`summary_values`](BcfModel::summary_values) gives the numbers
    pub fn summary(&self) -> Result<String> {
        text_of(|buffer, size| unsafe { ffi::bart_bcf_summary_text(self.raw(), buffer, size) })
    }
    /// What only fitting gives, at the training rows; empty after loading: `cate_draws`, `cate_mean`, `cate_sd`, `cate_lower`, `cate_upper`, `mu_0`, `mu_1`,
    /// `sd_0`, `sd_1`, `sd_factual`, `sd_counterfactual`, `flagged`, `propensity`
    pub fn fit_results(&self) -> Result<Results> {
        results(|out| unsafe { ffi::bart_bcf_fit_results(self.raw(), out) })
    }
    /// The effects at new rows (R's `bcf_effects()`), whose missing values are imputed if the fit imputed those of the same covariates: `ate_draws` (the draws of the mean effect over them), `cate_draws` (rows x draws), `cate_mean`, `cate_sd`,
    /// `cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`, `sd_1`. `propensity`: the rows' if the model was given scores, else `None`.
    pub fn bcf_effects(&self, covariates: &Table<'_>, propensity: Option<&[f64]>, conf_level: f64) -> Result<Results> {
        if propensity.is_some_and(|s| s.len() != covariates.num_rows()) {
            return invalid("there must be one propensity score per row");
        }
        let table = self.new_table(covariates)?;
        let scores = propensity.map_or(std::ptr::null(), <[f64]>::as_ptr);
        let threads = self.threads()?;
        results(|out| unsafe { ffi::bart_bcf_effects(self.raw(), table.as_ptr(), scores, conf_level, threads, out) })
    }
}
