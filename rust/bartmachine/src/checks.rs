//! R's checks of the assumptions about the noise, the list that its `summary()` returns, and `tidy()`, `glance()` and `augment()` (bartMachine 2.3.0)

use crate::engine::{c_text, check, int, text, RawTable};
use crate::error::{invalid, Error, Result};
use crate::model::text_of;
use crate::plot::{self, Against, Figure};
use crate::wrappers::results;
use crate::{engine_version, BcfModel, CountType, ExtendedModel, Kind, Matrix, Model, MulticlassMethod, MulticlassModel, Results, Table, WrapperModel};
use bartmachine_sys as ffi;
use std::collections::BTreeMap;

// ---- the assumptions about the noise

/// A test of an assumption about the noise, a row of what R's `check_assumption_*()` functions return
#[derive(Debug, Clone, PartialEq)]
pub struct AssumptionTest {
    /// R's name: `breusch_pagan`, `white`, `bart` (constant variance); `ljung_box`, `durbin_watson`, `bart_order`, `groups`, `bart_groups`, `morans_i`,
    /// `bart_coordinates` (independence); `shapiro_wilk`, `t_test_mean_zero` (normality)
    pub test: String,
    /// What a test of independence is along: `order`, `groups` or `coordinates`; empty for the others
    pub structure: String,
    pub statistic: f64,
    /// The degrees of freedom, if the test has any
    pub df: Option<f64>,
    /// A small one is evidence against the assumption
    pub p_value: f64,
    /// The number of rows used
    pub n: usize,
}

/// What [`Model::check_assumption_homoskedasticity`], [`Model::check_assumption_independence`] and [`Model::check_assumption_error_normality`] find
#[derive(Debug)]
pub struct AssumptionChecks {
    /// A test per row of R's data frame, in R's order
    pub tests: Vec<AssumptionTest>,
    /// The residuals tested, one per training row
    pub residuals: Vec<f64>,
    /// Of `check_assumption_homoskedasticity`: the fitted values of these residuals, as [`plot::check_assumption_homoskedasticity`] takes them
    pub fitted: Option<Vec<f64>>,
    /// R's plot, unless it was turned off: of `check_assumption_error_normality` the QQ plot of the residuals, of `check_assumption_homoskedasticity` the
    /// residuals against the fitted values. `None` for `check_assumption_independence`.
    pub figure: Option<Figure>,
}

impl AssumptionChecks {
    /// The test of R's name, such as `white`; `None` if it was not run
    pub fn test(&self, name: &str) -> Option<&AssumptionTest> {
        self.tests.iter().find(|t| t.test == name)
    }

    fn new(r: &Results) -> Self {
        let values = |name: &str| r[name].values.as_slice();
        let df = r.get("df");
        let tests = values("test").iter().enumerate().map(|(i, &code)| AssumptionTest {
            test: text(unsafe { ffi::bart_assumption_test_name(code as i32) }),
            structure: text(unsafe { ffi::bart_assumption_test_structure(code as i32) }),
            statistic: values("statistic")[i],
            df: df.map(|d| d.values[i]).filter(|d| !d.is_nan()),
            p_value: values("p_value")[i],
            n: values("n")[i] as usize,
        });
        AssumptionChecks { tests: tests.collect(), residuals: values("residuals").to_vec(), fitted: r.get("fitted").map(|f| f.values.clone()), figure: None }
    }
}

/// The engine's codes of tests by R's names
fn codes(tests: &[String]) -> Result<Vec<i32>> {
    let names: Vec<String> = (0..).map(|i| unsafe { ffi::bart_assumption_test_name(i) }).take_while(|name| !name.is_null()).map(text).collect();
    let code = |test: &String| match names.iter().position(|name| name == test) {
        Some(at) => Ok(at as i32),
        None => invalid(format!("there is no test {test:?}; the tests are {}", names.join(", "))),
    };
    tests.iter().map(code).collect()
}

fn pointer_or_null<T>(values: Option<&[T]>) -> *const T {
    values.map_or(std::ptr::null(), <[T]>::as_ptr)
}

macro_rules! setters {
    ($($name:ident: $type:ty),*) => {$(
        #[doc = concat!("Sets `", stringify!($name), "`.")]
        #[must_use]
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = $name;
            self
        }
    )*};
    (tests) => {
        /// Sets `tests`, by R's names.
        #[must_use]
        pub fn tests<S: AsRef<str>>(mut self, tests: impl IntoIterator<Item = S>) -> Self {
            self.tests = tests.into_iter().map(|t| t.as_ref().to_string()).collect();
            self
        }
        /// Sets `seed`.
        #[must_use]
        pub fn seed(mut self, seed: i32) -> Self {
            self.seed = Some(seed);
            self
        }
    };
}

/// The residuals that [`Model::check_assumption_homoskedasticity`] tests
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Residuals {
    /// Those of the model at its training data (R's `"in_sample"`, the default)
    #[default]
    InSample,
    /// Those of a cross-validation (R's `"out_of_fold"`), with which the tests reject too often
    OutOfFold,
}

/// The settings of [`Model::check_assumption_homoskedasticity`], with R's defaults
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct HomoskedasticityOptions {
    /// The tests to run, by R's names: `breusch_pagan`, `white`, `bart`; empty for all three
    pub tests: Vec<String>,
    /// The residuals to test
    pub residuals: Residuals,
    /// The folds of [`Residuals::OutOfFold`] (5)
    pub k_folds: usize,
    /// Of the test `bart`: the number of permuted fits (50) and the trees of its models (20)
    pub num_permutations: usize,
    pub num_trees: usize,
    /// The seed of the folds and of the test `bart`; `None` for a fresh one
    pub seed: Option<i32>,
    /// Whether to draw the residuals that are tested, in sample or out of fold (true, as in R), the [`figure`](AssumptionChecks#structfield.figure) of the result
    pub plot: bool,
    /// What the plot has on its x axis: the fitted values (R's default, `hetero_plot = "yhats"`) or the response (`"ys"`)
    pub hetero_plot: Against,
}

impl Default for HomoskedasticityOptions {
    fn default() -> Self {
        HomoskedasticityOptions { tests: Vec::new(), residuals: Residuals::InSample, k_folds: 5, num_permutations: 50, num_trees: 20, seed: None, plot: true, hetero_plot: Against::Fitted }
    }
}

impl HomoskedasticityOptions {
    /// R's defaults
    pub fn new() -> Self {
        Self::default()
    }
    setters!(residuals: Residuals, k_folds: usize, num_permutations: usize, num_trees: usize, plot: bool, hetero_plot: Against);
    setters!(tests);
}

/// The settings of [`Model::check_assumption_error_normality`], with R's default
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct NormalityOptions {
    /// Whether to draw the QQ plot of the residuals (true, as in R), the [`figure`](AssumptionChecks#structfield.figure) of the result
    pub plot: bool,
}

impl Default for NormalityOptions {
    fn default() -> Self {
        NormalityOptions { plot: true }
    }
}

impl NormalityOptions {
    /// R's defaults
    pub fn new() -> Self {
        Self::default()
    }
    setters!(plot: bool);
}

/// The settings of [`Model::check_assumption_independence`], with R's defaults: at least one structure along which the training rows could be dependent (`order`,
/// `groups`, `coordinates`), and those of the tests
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct IndependenceOptions {
    /// A number per training row, such as a time, for the tests `ljung_box`, `durbin_watson` and `bart_order`; ties keep the order of the rows
    pub order: Option<Vec<f64>>,
    /// The name of the group of every training row, for the tests `groups` and `bart_groups`; the groups are sorted by the bytes of their names
    pub groups: Option<Vec<String>>,
    /// A row per training row and a column per dimension, for the tests `morans_i` and `bart_coordinates`; scale them first if their units differ
    pub coordinates: Option<Matrix<f64>>,
    /// The tests to run, by R's names; empty for every one that the structures given allow
    pub tests: Vec<String>,
    /// The largest lag of `ljung_box`; 0 for the smaller of 10 and a fifth of the rows
    pub max_lag: usize,
    /// The number of nearest neighbours of a row in `morans_i` (8)
    pub k_neighbors: usize,
    /// The permutations of `durbin_watson`, `groups` and `morans_i`, which are cheap (199)
    pub num_permutations: usize,
    /// The permuted fits of each BART test (39) and the trees of its models (20)
    pub bart_permutations: usize,
    pub num_trees: usize,
    /// The seed of the permutations and of the BART tests; `None` for a fresh one
    pub seed: Option<i32>,
}

impl Default for IndependenceOptions {
    fn default() -> Self {
        IndependenceOptions {
            order: None,
            groups: None,
            coordinates: None,
            tests: Vec::new(),
            max_lag: 0,
            k_neighbors: 8,
            num_permutations: 199,
            bart_permutations: 39,
            num_trees: 20,
            seed: None,
        }
    }
}

impl IndependenceOptions {
    /// R's defaults, without a structure
    pub fn new() -> Self {
        Self::default()
    }
    /// Sets `order`.
    #[must_use]
    pub fn order(mut self, order: impl Into<Vec<f64>>) -> Self {
        self.order = Some(order.into());
        self
    }
    /// Sets `groups`.
    #[must_use]
    pub fn groups<S: AsRef<str>>(mut self, groups: impl IntoIterator<Item = S>) -> Self {
        self.groups = Some(groups.into_iter().map(|g| g.as_ref().to_string()).collect());
        self
    }
    /// Sets `coordinates`.
    #[must_use]
    pub fn coordinates(mut self, coordinates: Matrix<f64>) -> Self {
        self.coordinates = Some(coordinates);
        self
    }
    setters!(max_lag: usize, k_neighbors: usize, num_permutations: usize, bart_permutations: usize, num_trees: usize);
    setters!(tests);
}

impl Model {
    /// R's `check_assumption_homoskedasticity()`: tests of whether the noise has the same variance everywhere. `breusch_pagan` sees a variance that changes
    /// linearly with the predictors, `white` one that changes with the mean, and `bart`, a permutation test of a BART model of the squared residuals, one
    /// that depends on the predictors in any way. If a test rejects, [`ExtendedOptions::heteroskedastic`](crate::ExtendedOptions#structfield.heteroskedastic)
    /// may give better intervals. `training`: the data the model was fitted to. Only for a regression that was fitted in this program, not for a loaded one.
    ///
    /// ```
    /// use bartmachine::{HomoskedasticityOptions, Options, Table};
    /// let x: Vec<f64> = (0..100).map(|i| f64::from(i) / 100.0).collect();
    /// let y: Vec<f64> = (0..100).map(|i| x[i] * (1.0 + if i % 2 == 0 { 1.0 } else { -1.0 })).collect(); // noise that grows with x
    /// let table = Table::new().numbers("x", &x)?;
    /// let model = Options::new().num_trees(20).num_samples(200).num_chains(1).num_threads(1).seed(1).bart_machine(&table, &y)?;
    /// let checks = model.check_assumption_homoskedasticity(&table, &HomoskedasticityOptions::new().tests(["breusch_pagan"]))?;
    /// assert!(checks.tests[0].p_value < 0.01);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn check_assumption_homoskedasticity(&self, training: &Table<'_>, options: &HomoskedasticityOptions) -> Result<AssumptionChecks> {
        let (tests, table) = (codes(&options.tests)?, RawTable::new(training)?);
        let num_folds = match options.residuals {
            Residuals::InSample => 0,
            Residuals::OutOfFold if options.k_folds < 2 => return invalid("k_folds must be at least 2"),
            Residuals::OutOfFold => options.k_folds,
        };
        let (folds, permutations) = (int("k_folds", num_folds)?, int("num_permutations", options.num_permutations)?);
        let (trees, threads) = (int("num_trees", options.num_trees)?, int("num_threads", self.num_threads())?);
        let seed = options.seed.as_ref().map(std::slice::from_ref);
        let r = results(|out| unsafe {
            ffi::bart_check_homoskedasticity(
                self.raw(),
                table.as_ptr(),
                tests.as_ptr(),
                tests.len() as i32,
                folds,
                permutations,
                trees,
                pointer_or_null(seed),
                threads,
                None,
                std::ptr::null_mut(),
                out,
            )
        })?;
        let mut checks = AssumptionChecks::new(&r);
        if options.plot {
            // of the residuals that were tested, also when they are out-of-fold ones
            let mut x = checks.fitted.clone().unwrap_or_default();
            if options.hetero_plot == Against::Response {
                x.iter_mut().zip(&checks.residuals).for_each(|(f, e)| *f += e);
            }
            checks.figure = Some(plot::check_assumption_homoskedasticity(&x, &checks.residuals, options.hetero_plot)?);
        }
        Ok(checks)
    }

    /// R's `check_assumption_independence()`: tests of whether the noise of different rows is independent, along an order of the rows, groups of them or their
    /// places. If a test rejects: for groups, fit with [`ExtendedOptions::random_intercepts`](crate::ExtendedOptions#structfield.random_intercepts); for an
    /// order or places, add them to the predictors. Only for a regression that was fitted in this program, not for a loaded one.
    pub fn check_assumption_independence(&self, options: &IndependenceOptions) -> Result<AssumptionChecks> {
        let n = self.num_rows(); // 0 for a loaded model, which the engine refuses with its reason
        let lengths = [
            ("order", options.order.as_ref().map(Vec::len)),
            ("groups", options.groups.as_ref().map(Vec::len)),
            ("coordinates", options.coordinates.as_ref().map(Matrix::num_rows)),
        ];
        for (what, length) in lengths {
            if let Some(length) = length.filter(|&length| n > 0 && length != n) {
                return invalid(format!("{what} must have a value per training row, {n}, not {length}"));
            }
        }
        let groups = options.groups.as_ref().map(|groups| {
            let mut code: BTreeMap<&str, i32> = groups.iter().map(|g| (g.as_str(), 0)).collect();
            code.values_mut().zip(0..).for_each(|(c, i)| *c = i); // the names in the order of their bytes
            groups.iter().map(|g| code[g.as_str()]).collect::<Vec<i32>>()
        });
        let tests = codes(&options.tests)?;
        let dimensions = int("the number of coordinates", options.coordinates.as_ref().map_or(0, Matrix::num_columns))?;
        let (max_lag, neighbors) = (int("max_lag", options.max_lag)?, int("k_neighbors", options.k_neighbors)?);
        let (permutations, fits) = (int("num_permutations", options.num_permutations)?, int("bart_permutations", options.bart_permutations)?);
        let (trees, threads) = (int("num_trees", options.num_trees)?, int("num_threads", self.num_threads())?);
        let seed = options.seed.as_ref().map(std::slice::from_ref);
        let r = results(|out| unsafe {
            ffi::bart_check_independence(
                self.raw(),
                pointer_or_null(options.order.as_deref()),
                pointer_or_null(groups.as_deref()),
                pointer_or_null(options.coordinates.as_ref().map(Matrix::as_slice)),
                dimensions,
                tests.as_ptr(),
                tests.len() as i32,
                max_lag,
                neighbors,
                permutations,
                fits,
                trees,
                pointer_or_null(seed),
                threads,
                None,
                std::ptr::null_mut(),
                out,
            )
        })?;
        Ok(AssumptionChecks::new(&r))
    }

    /// R's `check_assumption_error_normality()`: the Shapiro-Wilk test of the residuals and the t-test of their mean being zero.
    /// The figure is the QQ plot of the residuals. Only for a regression that was fitted in this program, not for a loaded one.
    pub fn check_assumption_error_normality(&self, options: &NormalityOptions) -> Result<AssumptionChecks> {
        let mut checks = AssumptionChecks::new(&results(|out| unsafe { ffi::bart_check_error_normality(self.raw(), out) })?);
        if options.plot {
            checks.figure = Some(plot::check_assumption_error_normality(&checks.residuals)?);
        }
        Ok(checks)
    }
}

// ---- summary(), glance() and tidy()

/// The list that R's `summary()` returns, whose text `summary()` of the model gives
#[derive(Debug, Clone, PartialEq)]
pub struct SummaryValues {
    /// The version of the engine
    pub version: String,
    /// `regression`, `classification`, `ordinal` or `multiclass`
    pub pred_type: &'static str,
    /// What `rhat` is of: `f(x)`, the largest split R-hat at 50 training rows (NaN for a loaded model); `None` for ordinal and multiclass models, which have none
    pub rhat_of: Option<&'static str>,
    /// The classes of a multiclass model; else empty
    pub classes: Vec<String>,
    /// The method of a multiclass model by R's name
    pub multiclass_method: Option<&'static str>,
    /// The numbers by R's names: `n`, `p`, `num_trees`, `num_burn_in`, `num_samples`, `num_chains`, `thin`, `time_to_build` (seconds), `use_missing_data`,
    /// `rhat`, `sampling_error` (that of the mean prediction, as a share of the variance of the response; NaN with one chain, a censored response or a loaded model), `k` (if it was sampled: mean and 95% interval); regression: `sig_sq_est`, `sigsq_mean`
    /// (of a heteroskedastic model NaN, and then `noise_sd_min`, `noise_sd_median`, `noise_sd_max`: the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows),
    /// `L1_err`, `L2_err`, `rmse`, `PseudoRsq`,
    /// `normality_p_val`, `zero_mean_p_val` (of a quantile instead of these from `L1_err` on `quantile`, `prior_k`, `check_loss`, `PseudoR1`, `share_below`); classification: `confusion_matrix`, `misclassification_error`. NaN is R's `NA`. What the model does not know,
    /// as a loaded one its fit to the training data, is not there.
    pub values: Results,
}

impl SummaryValues {
    fn new(pred_type: &'static str, values: Results) -> Self {
        let rhat_of = match pred_type {
            "regression" | "classification" => Some("f(x)"),
            _ => None,
        };
        SummaryValues { version: engine_version(), pred_type, rhat_of, classes: Vec::new(), multiclass_method: None, values }
    }

    fn glance(&self) -> Glance {
        let number = |name: &str| self.values.get(name).and_then(|a| a.values.first().copied()).filter(|v| !v.is_nan());
        let count = |name: &str| number(name).map_or(0, |v| v as usize);
        Glance {
            pred_type: self.pred_type,
            nobs: number("n").map(|n| n as usize),
            num_predictors: count("p"),
            num_trees: count("num_trees"),
            num_samples: count("num_samples"),
            num_chains: count("num_chains"),
            rhat: number("rhat"),
            sigma: number("sigsq_mean").filter(|_| self.pred_type == "regression" && self.values.get("quantile").is_none()).map(f64::sqrt),
            rmse: number("rmse"),
            r_squared: number("PseudoRsq"),
            quantile: number("quantile"),
            check_loss: number("check_loss"),
            pseudo_r1: number("PseudoR1"),
            noise_sd_min: number("noise_sd_min"),
            noise_sd_median: number("noise_sd_median"),
            noise_sd_max: number("noise_sd_max"),
            misclassification_error: number("misclassification_error"),
        }
    }
}

/// The size, fit and convergence of a model in one row, R's `generics::glance()`. `None` stands for what does not apply or is not known, as the fit to the
/// training data of a loaded model.
#[derive(Debug, Clone, PartialEq)]
pub struct Glance {
    /// `regression`, `classification` or `ordinal`
    pub pred_type: &'static str,
    /// The number of training rows
    pub nobs: Option<usize>,
    pub num_predictors: usize,
    pub num_trees: usize,
    pub num_samples: usize,
    pub num_chains: usize,
    /// The largest split R-hat of f(x) at 50 training rows; `None` for a loaded model
    pub rhat: Option<f64>,
    /// Regression: the square root of the posterior mean of sigma^2; `None` for a heteroskedastic model
    pub sigma: Option<f64>,
    /// Regression: the in-sample root mean squared error
    pub rmse: Option<f64>,
    /// Regression: the in-sample pseudo-R^2 (R's `r.squared`)
    pub r_squared: Option<f64>,
    /// The quantile that the model is of ([`Options::quantile`](crate::Options#structfield.quantile)), for which the three above are `None`
    pub quantile: Option<f64>,
    /// Of such a model: the in-sample mean check loss
    pub check_loss: Option<f64>,
    /// Of such a model: the in-sample pseudo R^1 (R's `pseudo.r1`)
    pub pseudo_r1: Option<f64>,
    /// Of a heteroskedastic model: the smallest posterior mean of s(x), the standard deviation of the noise, over the training rows
    pub noise_sd_min: Option<f64>,
    /// The median of them
    pub noise_sd_median: Option<f64>,
    /// The largest of them
    pub noise_sd_max: Option<f64>,
    /// Classification and ordinal: the in-sample share of errors
    pub misclassification_error: Option<f64>,
}

/// How much the trees of a model use a feature, a row of [`Model::tidy`]
#[derive(Debug, Clone, PartialEq)]
pub struct FeatureUse {
    pub term: String,
    /// The feature's share of the splits, or of the trees that split on a feature
    pub inclusion_proportion: f64,
    /// The splits, or the trees, over all draws
    pub count: usize,
}

impl Model {
    /// The list that R's `summary()` returns, unrounded: the numbers behind [`summary`](Model::summary). `prob_rule_class`: of a classification, the probability
    /// above which the target class is predicted (0.5 in R).
    pub fn summary_values(&self, prob_rule_class: f64) -> Result<SummaryValues> {
        let values = results(|out| unsafe { ffi::bart_summary_values(self.raw(), prob_rule_class, out) })?;
        Ok(SummaryValues::new(if self.is_classification() { "classification" } else { "regression" }, values))
    }

    /// R's `generics::glance()`: the size, fit and convergence of the model in one row
    pub fn glance(&self) -> Result<Glance> {
        Ok(self.summary_values(0.5)?.glance())
    }

    /// R's `generics::tidy()`: how much the trees use every feature, the most used first, by the splits or, with
    /// [`CountType::Trees`], by the trees that split on it.
    pub fn tidy(&self, count_type: CountType) -> Result<Vec<FeatureUse>> {
        let (shares, counts) = (self.get_var_props_over_chain(count_type)?, self.get_var_counts_over_chain(count_type)?);
        let names = self.feature_names().into_iter().enumerate();
        let mut rows: Vec<FeatureUse> = names
            .map(|(j, term)| FeatureUse {
                term,
                inclusion_proportion: shares[j].1,
                count: counts.column(j).iter().map(|&c| c as usize).sum(),
            })
            .collect();
        // stable: ties stay in the order of the features
        rows.sort_by(|a, b| b.inclusion_proportion.total_cmp(&a.inclusion_proportion));
        Ok(rows)
    }
}

impl ExtendedModel {
    /// R's `check_assumption_error_normality()`, as [`Model::check_assumption_error_normality`]. Only for a regression that was fitted in this program.
    pub fn check_assumption_error_normality(&self, options: &NormalityOptions) -> Result<AssumptionChecks> {
        self.trees()?.check_assumption_error_normality(options)
    }

    /// The list that R's `summary()` returns, unrounded: the numbers behind [`summary`](ExtendedModel::summary). An ordinal model has
    /// `misclassification_error`, but no `rhat`.
    pub fn summary_values(&self) -> Result<SummaryValues> {
        let values = results(|out| unsafe { ffi::bart_extended_summary_values(self.raw(), out) })?;
        let pred_type = match self.is_ordinal() {
            true => "ordinal",
            false if self.is_classification() => "classification",
            false => "regression",
        };
        Ok(SummaryValues::new(pred_type, values))
    }

    /// R's `generics::glance()`: the size, fit and convergence of the model in one row. (`tidy` is that of the [`trees`](ExtendedModel::trees).)
    pub fn glance(&self) -> Result<Glance> {
        Ok(self.summary_values()?.glance())
    }
}

impl MulticlassModel {
    /// The list that R's `summary()` returns, the numbers behind [`summary`](MulticlassModel::summary): `n`, `num_trees`, `num_burn_in`, `num_samples`,
    /// `time_to_build` and, unless the model was loaded, `confusion_matrix` ((K + 1) x (K + 1))
    pub fn summary_values(&self) -> Result<SummaryValues> {
        let values = results(|out| unsafe { ffi::bart_multiclass_summary_values(self.raw(), out) })?;
        let method = match self.method() {
            MulticlassMethod::Sequential => "sequential",
            MulticlassMethod::Probit => "probit",
            MulticlassMethod::Logit => "logit",
            _ => "probit_independent",
        };
        Ok(SummaryValues { classes: self.class_labels(), multiclass_method: Some(method), ..SummaryValues::new("multiclass", values) })
    }
}

// ---- tidy() and augment() of a causal model

/// An average causal effect, a row of [`WrapperModel::tidy`] and [`BcfModel::tidy`]
#[derive(Debug, Clone, PartialEq)]
pub struct AverageEffect {
    /// `ATE`, `ATT` or `ATC`
    pub term: &'static str,
    /// The posterior mean and standard deviation
    pub estimate: f64,
    pub std_error: f64,
    /// The ends of the credible interval
    pub conf_low: f64,
    pub conf_high: f64,
    /// The number of units averaged
    pub n: usize,
}

/// What a causal model says of a training row, a row of [`WrapperModel::augment`] and [`BcfModel::augment`]: the columns that R's `augment()` adds
#[derive(Debug, Clone, PartialEq)]
pub struct UnitEffect {
    pub treatment: f64,
    /// The mean response under this treatment
    pub fitted: f64,
    /// The mean response without the treatment, and with it
    pub mu_0: f64,
    pub mu_1: f64,
    /// The posterior mean and standard deviation of the unit's effect, and its credible interval
    pub cate: f64,
    pub cate_sd: f64,
    pub cate_lower: f64,
    pub cate_upper: f64,
    /// Whether the overlap rule flags the unit
    pub flagged: bool,
}

impl WrapperModel {
    fn require_causal(&self) -> Result<()> {
        match self.kind() {
            Kind::Causal => Ok(()),
            kind => invalid(format!("only a causal model has average effects; this one is of kind {kind}")),
        }
    }

    /// R's `tidy()` of a causal model: the average effects ATE, ATT and ATC with credible intervals of the probability `conf_level`
    pub fn tidy(&self, conf_level: f64) -> Result<Vec<AverageEffect>> {
        self.require_causal()?;
        average_effects(&self.summary_values()?, conf_level)
    }

    /// R's `augment()` of a causal model: what it adds to the covariates, a row per training row. `treatment`: that which the model was fitted to, as it does
    /// not keep it. Only for a model that was fitted in this program, not for a loaded one.
    pub fn augment(&self, treatment: &[f64]) -> Result<Vec<UnitEffect>> {
        self.require_causal()?;
        unit_effects(&self.fit_results()?, treatment)
    }
}

impl BcfModel {
    /// R's `tidy()` of a causal model with `method = "bcf"`: the average effects ATE, ATT and ATC with credible intervals of the probability `conf_level`. Only for
    /// a model that was fitted in this program: a file holds the draws of the ATE only ([`summary_values`](BcfModel::summary_values)).
    pub fn tidy(&self, conf_level: f64) -> Result<Vec<AverageEffect>> {
        average_effects(&self.summary_values()?, conf_level)
    }

    /// R's `augment()` of a causal model with `method = "bcf"`, as [`WrapperModel::augment`]
    pub fn augment(&self, treatment: &[f64]) -> Result<Vec<UnitEffect>> {
        unit_effects(&self.fit_results()?, treatment)
    }
}

fn average_effects(s: &Results, conf_level: f64) -> Result<Vec<AverageEffect>> {
    if s.get("att_draws").is_none() {
        return invalid("tidy needs a model that was fitted in this program: a file does not hold the draws of its average effects");
    }
    // a causal forest's ate_draws are over all units; those of the average that leaves flagged units out, as the others do, have their own name
    let ate = if s.get("averaged_ate_draws").is_some() { "averaged_ate_draws" } else { "ate_draws" };
    let draws = [ate, "att_draws", "atc_draws"].map(|name| s[name].values.as_slice());
    let rows: Vec<f64> = (0..draws[0].len()).flat_map(|g| draws.map(|d| d[g])).collect();
    let mut v = [0.0; 12];
    check(unsafe { ffi::bart_summarize_draws(rows.as_ptr(), 3, int("the number of draws", draws[0].len())?, conf_level, v.as_mut_ptr()) })?;
    let n = &s["num_averaged"].values;
    let row = |(i, term)| AverageEffect { term, estimate: v[i], std_error: v[3 + i], conf_low: v[6 + i], conf_high: v[9 + i], n: n[i] as usize };
    Ok(["ATE", "ATT", "ATC"].into_iter().enumerate().map(row).collect())
}

fn unit_effects(fit: &Results, treatment: &[f64]) -> Result<Vec<UnitEffect>> {
    let Some(mu_0) = fit.get("mu_0").map(|a| &a.values) else {
        return Err(Error::Invalid(
            "augment needs a model that was fitted in this program: a loaded model does not know its training rows".into(),
        ));
    };
    if treatment.len() != mu_0.len() {
        return invalid(format!("the treatment has {} values and the training data have {} rows", treatment.len(), mu_0.len()));
    }
    let at = |name: &str, i: usize| fit[name].values[i];
    let row = |(i, &z): (usize, &f64)| UnitEffect {
        treatment: z,
        fitted: at(if z == 1.0 { "mu_1" } else { "mu_0" }, i),
        mu_0: mu_0[i],
        mu_1: at("mu_1", i),
        cate: at("cate_mean", i),
        cate_sd: at("cate_sd", i),
        cate_lower: at("cate_lower", i),
        cate_upper: at("cate_upper", i),
        flagged: at("flagged", i) != 0.0,
    };
    Ok(treatment.iter().enumerate().map(row).collect())
}

/// How the engine was built (what R's `bart_machine_build_info()` gives of it): `version`, `compiler`, `openmp` (true or false), `kernels` (the vectorized
/// version of the inner loops in use on this processor) and `fast_math` (always false)
pub fn bart_machine_build_info() -> Result<BTreeMap<String, String>> {
    let text = text_of(|buffer, size| unsafe { ffi::bart_build_info(buffer, size) })?;
    Ok(text.lines().filter_map(|line| line.split_once('=')).map(|(name, value)| (name.into(), value.into())).collect())
}

/// Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's `set_bart_machine_gpu()`): `"auto"` for the
/// best one there is, `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, or `"off"`, with which a process starts. It needs the GPU library, whose path is the environment variable
/// `BARTMACHINE_GPU_LIBRARY`. The CPU does the work whenever a GPU cannot: [`bart_machine_gpu_status`] says why.
pub fn set_bart_machine_gpu(gpu: &str) -> Result<()> {
    let choice = c_text(gpu)?;
    check(unsafe { ffi::bart_set_gpu(choice.as_ptr()) })
}

/// The GPU that predicted last, or `CPU` and why; before the first prediction, what would be used (R's `bart_machine_gpu_status()`)
pub fn bart_machine_gpu_status() -> Result<String> {
    text_of(|buffer, size| unsafe { ffi::bart_gpu_status(buffer, size) })
}

/// A GPU that predictions can use: [`bart_machine_gpu_devices`]
#[derive(Clone, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct GpuDevice {
    pub name: String,
    /// `nvidia`, `amd`, `intel`, `apple` or `other`
    pub vendor: String,
    /// The interface that it is used through, such as `cuda`
    pub backend: String,
    /// `double` or `single`
    pub precision: String,
    /// Part of the processor, which `"auto"` leaves out
    pub integrated: bool,
    /// In bytes
    pub memory: u64,
}

/// The GPUs of this computer, best first (R's `bart_machine_gpu_devices()`); none without the GPU library
pub fn bart_machine_gpu_devices() -> Result<Vec<GpuDevice>> {
    let text = text_of(|buffer, size| unsafe { ffi::bart_gpu_devices(buffer, size) })?;
    let device = |line: &str| {
        let mut values = line.split('\t').map(String::from);
        let mut next = || values.next().unwrap_or_default();
        GpuDevice { name: next(), vendor: next(), backend: next(), precision: next(), integrated: next() == "true", memory: next().parse().unwrap_or(0) }
    };
    Ok(text.lines().map(device).collect())
}
