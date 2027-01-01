//! Cross-validation as in R: `k_fold_cv()`, `bartMachineCV()` and `var_selection_by_permute_cv()` (bartMachine 2.3.0), and R's messages

use crate::engine::{c_text, int, say, warn, with_progress, RawTable};
use crate::error::{invalid, Error, Result};
use crate::extended::RawExtendedOptions;
use crate::model::{some_text, text_of};
use crate::multiclass::RawMulticlassCall;
use crate::options::RawOptions;
use crate::run::{checked, names_of_features};
use crate::wrappers::RawResults;
use crate::{
    AnyModel, ExtendedModel, ExtendedOptions, Folds, Grid, GridPoint, Matrix, Model, MulticlassModel, MulticlassOptions, Options, QuantileErrors, RegressionErrors, Response,
    ResponseTransform, Results, Run, Table,
};
use bartmachine_sys as ffi;
use std::collections::BTreeSet;

/// The error that a choice among settings minimizes (R's `loss_function`)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[non_exhaustive]
pub enum Loss {
    /// That of R: the Brier score of two or more classes, the ranked probability score of an ordinal response, the RMSE of a regression or, where
    /// [`heteroskedastic_cvs`](CvOptions#structfield.heteroskedastic_cvs) has both values, the log density
    #[default]
    Default,
    /// The Brier score (R's default)
    Brier,
    /// The log loss
    Log,
    /// The share of rows misclassified
    Misclassification,
    /// The ranked probability score, for ordinal responses only: the sum over the cutpoints of the Brier scores of P(y <= level)
    RankedProbability,
    /// The root mean squared error, for regression only
    Rmse,
    /// Minus the mean log predictive density of the held-out responses, on the scale of y, for regression only. It judges the whole predictive distribution, so also
    /// the noise, not only the mean, and can have any sign
    LogDensity,
}

impl Loss {
    /// Of an ordinal response, whose default is the ranked probability score
    pub(crate) fn ordinal_code(self) -> i32 {
        match self {
            Loss::Default => ffi::BART_LOSS_RPS,
            given => given.code(),
        }
    }
    fn code(self) -> i32 {
        match self {
            Loss::Default | Loss::Brier => ffi::BART_LOSS_BRIER,
            Loss::RankedProbability => ffi::BART_LOSS_RPS,
            Loss::Log => ffi::BART_LOSS_LOG,
            Loss::Misclassification => ffi::BART_LOSS_MISCLASSIFICATION,
            Loss::Rmse => ffi::BART_LOSS_RMSE,
            Loss::LogDensity => ffi::BART_LOSS_LOG_DENSITY,
        }
    }
}

/// How [`Options::bart_machine_cv`] looks for the best setting. All but the grid search between the smallest and the largest of the values given.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[non_exhaustive]
pub enum Search {
    /// Every combination of the values (R's default)
    #[default]
    Grid,
    /// Settings at random
    Random,
    /// Many settings with short chains, of which the better ones go on with longer ones (successive halving)
    Halving,
    /// Bayesian optimization
    Bayesopt,
}

impl Search {
    fn code(self) -> i32 {
        match self {
            Search::Grid => ffi::BART_SEARCH_GRID,
            Search::Random => ffi::BART_SEARCH_RANDOM,
            Search::Halving => ffi::BART_SEARCH_HALVING,
            Search::Bayesopt => ffi::BART_SEARCH_BAYESOPT,
        }
    }
}

/// How the posterior draws of a row become the one number that is predicted (R's `summarize_posterior_via`), for regression: the last argument of [`Model::predict_via`](crate::Model::predict_via)
/// and its relatives. Of a model of the logarithm of the response the draws are those of E(y | x), on the scale of y. For most models the three are close; for a model of the logarithm whose
/// noise depends on the predictors use the median, as a few extreme draws can make the mean far too large.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum SummarizePosteriorVia {
    /// Their mean (R's default)
    #[default]
    Mean,
    /// Their median: the middle draw, or the mean of the two in the middle
    Median,
    /// Their mode: the peak of a kernel density of the draws, which takes some milliseconds per row
    Mode,
}

impl SummarizePosteriorVia {
    pub(crate) fn code(self) -> i32 {
        match self {
            SummarizePosteriorVia::Mean => ffi::BART_SUMMARIZE_VIA_MEAN,
            SummarizePosteriorVia::Median => ffi::BART_SUMMARIZE_VIA_MEDIAN,
            SummarizePosteriorVia::Mode => ffi::BART_SUMMARIZE_VIA_MODE,
        }
    }
}

/// R's warning that a few extreme draws rule the posterior means of a model of the logarithm of the response at `num_unreliable` of `num_rows` rows, so that they can be far too large;
/// `None`: at none. The number is `unreliable_means` of the results of [`ExtendedModel::predict`](crate::ExtendedModel::predict). Written to the standard error with `verbose`.
pub fn unreliable_means_warning(num_unreliable: usize, num_rows: usize) -> Result<Option<String>> {
    let (unreliable, rows) = (int("num_unreliable", num_unreliable)?, int("num_rows", num_rows)?);
    some_text(|buffer, size| unsafe { ffi::bart_unreliable_means_warning(unreliable, rows, buffer, size) })
}

/// With `verbose`, the warning about results that have `unreliable_means`
pub(crate) fn warn_of_unreliable_means(verbose: bool, r: &Results, num_rows: usize) -> Result<()> {
    if let (true, Some(counts)) = (verbose, r.get("unreliable_means")) {
        warn(unreliable_means_warning(counts.values.iter().fold(0.0, |a: f64, b| a.max(*b)) as usize, num_rows)?);
    }
    Ok(())
}

/// The errors of a classification by the actual and the predicted class, as R's `k_fold_cv()` gives them
#[derive(Debug, Clone, PartialEq)]
pub struct ConfusionMatrix {
    /// The two classes, the one whose probability is predicted first
    pub classes: [String; 2],
    /// `values[actual][predicted]`; the last column has the share of errors of each actual class, the last row that of each predicted class, and
    /// their common element that of all rows, all rounded to 3 decimals as R does
    pub values: [[f64; 3]; 3],
}

/// The errors of the out-of-fold probabilities of a point of the grid
#[derive(Debug, Clone, PartialEq)]
pub struct CvClassificationErrors {
    pub confusion_matrix: ConfusionMatrix,
    /// The share of rows misclassified, rounded to 3 decimals as R does
    pub misclassification_error: f64,
    pub brier_score: f64,
    pub log_loss: f64,
}

/// What [`Options::k_fold_cv`] gives: R's `k_fold_cv()` at every point of a grid. It is also the matrix of its
/// [`predictions`](CrossValidation::predictions), so `cv.column(j)` are those of point j.
#[derive(Debug, Clone, PartialEq)]
pub struct CrossValidation {
    /// The points, as [`Grid::points`] lists them
    pub points: Vec<GridPoint>,
    /// The prediction for every row (of the probability, for classification) by a model that has not seen it: a column per point
    pub predictions: Matrix<f64>,
    /// The fold of every row, from 0
    pub folds: Vec<i32>,
    /// The errors of every point of a regression; else empty
    pub regression_errors: Vec<RegressionErrors>,
    /// The errors of every point of a regression of a [`quantile`](Options#structfield.quantile), which has no `regression_errors`; else empty
    pub quantile_errors: Vec<QuantileErrors>,
    /// The errors of every point of a classification; else empty
    pub classification_errors: Vec<CvClassificationErrors>,
    /// With [`Loss::LogDensity`]: the mean log predictive density of the responses at every point, on the scale of y (larger is better); else empty
    pub log_density: Vec<f64>,
    /// With [`Loss::LogDensity`]: the log predictive density of every response: a row per row of the data, a column per point; else `None`
    pub pointwise_log_density: Option<Matrix<f64>>,
    /// The error of every point that [`best`](CrossValidation::best) compares: the RMSE, the check loss of a quantile, or what the [`Loss`] says
    /// (minus `log_density`)
    pub oos_error: Vec<f64>,
    /// The point with the smallest error, the first of ties; `None` if no error is a number
    pub best: Option<usize>,
}

impl std::ops::Deref for CrossValidation {
    type Target = Matrix<f64>;
    fn deref(&self) -> &Matrix<f64> {
        &self.predictions
    }
}

/// The arguments of R's `bartMachineCV()` besides those of the model. An empty list of values has R's default. The other defaults are the engine's.
///
/// ```
/// use bartmachine::{CvOptions, Folds, Search};
/// let cv = CvOptions::new().num_trees_cvs([20, 50]).k_cvs([2.0, 3.0]).folds(Folds::KFolds(3)).search(Search::Random).search_budget(4);
/// assert_eq!((cv.prob_rule_class, cv.cv_chain_share, cv.share_models), (0.5, 1.0, true));
/// ```
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct CvOptions {
    /// The numbers of trees to try; empty: 50 and 200
    pub num_trees_cvs: Vec<usize>,
    /// The values of `k` to try; empty: 2, 3, 5 for regression and 0.5, 1, 2 for classification (1, 2, 3.5 for `Logit`), or only 2 if `k` is drawn
    pub k_cvs: Vec<f64>,
    /// Pairs of `nu` and `q` to try (regression only); empty: (3, 0.9), (3, 0.99), (10, 0.75)
    pub nu_q_cvs: Vec<(f64, f64)>,
    /// The values of `alpha` to try; empty: that of the [`Options`]
    pub alpha_cvs: Vec<f64>,
    /// The values of `num_cuts` to try, 0 being the values of the data; empty: that of the [`Options`]
    pub num_cuts_cvs: Vec<usize>,
    /// `[false, true]` compares a `k` that is drawn with the trees with the fixed values of `k`: one more setting for each combination of the others; empty: that
    /// of the [`Options`]. Not for multiclass models
    pub sample_k_cvs: Vec<bool>,
    /// `[true, false]` compares models with and without the sparse prior, twice the grid; empty: that of the [`Options`]. Not for multiclass models
    pub sparse_cvs: Vec<bool>,
    /// `[false, true]` compares regressions with a constant variance of the noise with heteroskedastic ones, by [`Loss::LogDensity`] unless
    /// [`loss_function`](CvOptions#structfield.loss_function) says otherwise; empty: none is heteroskedastic. `nu` and `q` have no effect on a heteroskedastic model, so
    /// only the first pair is tried with it. For [`Options::bart_machine_regression_cv`], as either kind of model can be the best
    pub heteroskedastic_cvs: Vec<bool>,
    /// Regression, instead of `heteroskedastic_cvs`: the noise of all models to try has a standard deviation that depends on the predictors, as with
    /// [`ExtendedOptions`]
    pub heteroskedastic: bool,
    /// The trees of the forest of the variance of the heteroskedastic models
    pub num_variance_trees: usize,
    /// The prior of that forest, as in [`ExtendedOptions`]; only if some of the models to try are heteroskedastic
    pub variance_prior_sd: f64,
    /// 5 random folds by default
    pub folds: Folds,
    /// The error that is minimized
    pub loss_function: Loss,
    /// The probability above which a class is predicted, for [`Loss::Misclassification`]
    pub prob_rule_class: f64,
    pub search: Search,
    /// The work of a search, in settings; `None`: the size of the grid
    pub search_budget: Option<usize>,
    /// The share of the burn-in and the samples that the models of the folds have
    pub cv_chain_share: f64,
    /// Let settings that differ in `nu` and `q` only share their models where that is accurate
    pub share_models: bool,
}

fn raw_default() -> ffi::bart_cv_options {
    // SAFETY: numbers and pointers, for which zero is a value
    let mut c: ffi::bart_cv_options = unsafe { std::mem::zeroed() };
    unsafe { ffi::bart_cv_options_default(&mut c, std::mem::size_of::<ffi::bart_cv_options>()) };
    c
}

impl Default for CvOptions {
    fn default() -> Self {
        let c = raw_default();
        CvOptions {
            num_trees_cvs: Vec::new(),
            k_cvs: Vec::new(),
            nu_q_cvs: Vec::new(),
            alpha_cvs: Vec::new(),
            num_cuts_cvs: Vec::new(),
            sample_k_cvs: Vec::new(),
            sparse_cvs: Vec::new(),
            heteroskedastic_cvs: Vec::new(),
            heteroskedastic: false,
            num_variance_trees: ExtendedOptions::default().num_variance_trees,
            variance_prior_sd: ExtendedOptions::default().variance_prior_sd,
            folds: Folds::KFolds(c.num_folds.max(0) as usize),
            loss_function: Loss::default(),
            prob_rule_class: c.prob_rule,
            search: Search::default(),
            search_budget: None,
            cv_chain_share: c.cv_chain_share,
            share_models: c.share_models != 0,
        }
    }
}

macro_rules! setters {
    ($of:ident; $($name:ident: $type:ty),* $(,)?) => {$(
        #[doc = concat!("Sets [`", stringify!($name), "`](", stringify!($of), "#structfield.", stringify!($name), ").")]
        #[must_use]
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = $name.into();
            self
        }
    )*};
}

impl CvOptions {
    /// The defaults of the engine, which are R's
    pub fn new() -> Self {
        CvOptions::default()
    }
    setters!(CvOptions; num_trees_cvs: impl Into<Vec<usize>>, k_cvs: impl Into<Vec<f64>>, nu_q_cvs: impl Into<Vec<(f64, f64)>>,
        alpha_cvs: impl Into<Vec<f64>>, num_cuts_cvs: impl Into<Vec<usize>>, sample_k_cvs: impl Into<Vec<bool>>,
        sparse_cvs: impl Into<Vec<bool>>, heteroskedastic_cvs: impl Into<Vec<bool>>, heteroskedastic: bool, num_variance_trees: usize, variance_prior_sd: f64, folds: Folds, loss_function: Loss, prob_rule_class: f64, search: Search,
        cv_chain_share: f64, share_models: bool);
    /// Sets [`search_budget`](CvOptions#structfield.search_budget).
    #[must_use]
    pub fn search_budget(mut self, settings: usize) -> Self {
        self.search_budget = Some(settings);
        self
    }
    /// Whether some of the models to try are heteroskedastic
    pub(crate) fn tries_heteroskedastic(&self) -> bool {
        self.heteroskedastic || self.heteroskedastic_cvs.contains(&true)
    }
    /// For the functions of the engine that do not know the prior of the variance forest: it is an error without such a forest
    pub(crate) fn no_variance_prior(&self) -> Result<()> {
        if self.variance_prior_sd != ExtendedOptions::default().variance_prior_sd {
            return invalid("variance_prior_sd is the prior of the variance forest: it needs heteroskedastic models");
        }
        Ok(())
    }
}

/// The folds of C, which count from 1 (empty: random ones), and their number
pub(crate) fn raw_folds(folds: &Folds, rows: usize) -> Result<(Vec<i32>, i32)> {
    match folds {
        Folds::KFolds(n) => Ok((Vec::new(), int("the number of folds", *n)?)),
        Folds::FoldsVec(fold) if fold.len() != rows || rows == 0 => invalid("there must be one fold per row"),
        Folds::FoldsVec(fold) if fold.iter().any(|&f| f < 0 || f == i32::MAX) => invalid("a fold must be from 0 to the number of folds - 1"),
        Folds::FoldsVec(fold) => Ok((fold.iter().map(|&f| f + 1).collect(), fold.iter().max().map_or(0, |f| f + 1))),
    }
}

pub(crate) fn pointer<T>(values: &[T]) -> *const T {
    if values.is_empty() {
        std::ptr::null()
    } else {
        values.as_ptr()
    }
}

/// The points of a grid as C takes them
pub(crate) struct RawGrid {
    pub(crate) grid: ffi::bart_grid,
    pub(crate) points: Vec<GridPoint>,
    _numbers: [Vec<f64>; 4],
    _num_trees: Vec<i32>,
}

impl RawGrid {
    pub(crate) fn new(grid: &Grid) -> Result<Self> {
        let points = grid.points();
        let sets = |p: &GridPoint| (p.k.is_some(), p.q.is_some(), p.nu.is_some(), p.alpha.is_some(), p.num_trees.is_some());
        if points.iter().any(|p| sets(p) != sets(&points[0])) {
            return invalid("every point of a grid must set the same settings");
        }
        let column = |value: fn(&GridPoint) -> Option<f64>| points.iter().filter_map(value).collect::<Vec<f64>>();
        let (k, q, nu, alpha) = (column(|p| p.k), column(|p| p.q), column(|p| p.nu), column(|p| p.alpha));
        let num_trees = points.iter().filter_map(|p| p.num_trees).map(|t| int("num_trees", t)).collect::<Result<Vec<i32>>>()?;
        let raw = ffi::bart_grid {
            num_points: int("the number of points of the grid", points.len())?,
            k: pointer(&k),
            q: pointer(&q),
            nu: pointer(&nu),
            alpha: pointer(&alpha),
            num_trees: pointer(&num_trees),
        };
        // moving the vectors does not move what they point to
        Ok(RawGrid { grid: raw, points, _numbers: [k, q, nu, alpha], _num_trees: num_trees })
    }
}

/// The options of C with the arrays they point to
pub(crate) struct RawCvOptions {
    pub(crate) options: ffi::bart_cv_options,
    _integers: [Vec<i32>; 6],
    _numbers: [Vec<f64>; 4],
}

impl RawCvOptions {
    pub(crate) fn new(cv: &CvOptions, rows: usize) -> Result<Self> {
        let integers = |name: &str, values: &[usize]| values.iter().map(|&v| int(name, v)).collect::<Result<Vec<i32>>>();
        let (folds, num_folds) = raw_folds(&cv.folds, rows)?;
        let (trees, cuts) = (integers("num_trees_cvs", &cv.num_trees_cvs)?, integers("num_cuts_cvs", &cv.num_cuts_cvs)?);
        let flags = |values: &[bool]| values.iter().map(|&v| i32::from(v)).collect::<Vec<i32>>();
        let (drawn, sparse) = (flags(&cv.sample_k_cvs), flags(&cv.sparse_cvs));
        if cv.heteroskedastic && !cv.heteroskedastic_cvs.is_empty() {
            return invalid("give heteroskedastic_cvs or heteroskedastic, not both");
        }
        let noise = if cv.heteroskedastic { vec![1] } else { flags(&cv.heteroskedastic_cvs) };
        let (nu, q): (Vec<f64>, Vec<f64>) = cv.nu_q_cvs.iter().copied().unzip();
        let (k, alpha) = (cv.k_cvs.clone(), cv.alpha_cvs.clone());
        let count = |n: usize| int("the number of values", n);
        let mut c = raw_default();
        (c.num_trees_cvs, c.num_num_trees_cvs) = (pointer(&trees), count(trees.len())?);
        (c.k_cvs, c.num_k_cvs) = (pointer(&k), count(k.len())?);
        (c.nu_cvs, c.q_cvs, c.num_nu_q_cvs) = (pointer(&nu), pointer(&q), count(nu.len())?);
        (c.alpha_cvs, c.num_alpha_cvs) = (pointer(&alpha), count(alpha.len())?);
        (c.num_cuts_cvs, c.num_num_cuts_cvs) = (pointer(&cuts), count(cuts.len())?);
        (c.sample_k_cvs, c.num_sample_k_cvs) = (pointer(&drawn), count(drawn.len())?);
        (c.sparse_cvs, c.num_sparse_cvs) = (pointer(&sparse), count(sparse.len())?);
        (c.heteroskedastic_cvs, c.num_heteroskedastic_cvs) = (pointer(&noise), count(noise.len())?);
        (c.folds, c.num_folds) = (pointer(&folds), num_folds);
        c.search = cv.search.code();
        c.search_budget = int("search_budget", cv.search_budget.unwrap_or(0))?;
        c.loss = cv.loss_function.code();
        c.prob_rule = cv.prob_rule_class;
        c.cv_chain_share = cv.cv_chain_share;
        c.share_models = cv.share_models.into();
        // moving the vectors does not move what they point to
        Ok(RawCvOptions { options: c, _integers: [folds, trees, cuts, drawn, sparse, noise], _numbers: [k, nu, q, alpha] })
    }
}

/// What [`Options::bart_machine_cv`] gives: R's `bartMachineCV()`
#[derive(Debug)]
#[non_exhaustive]
pub struct CvFit<M = Model> {
    /// The model of all rows with the best setting, a model like any other
    pub model: M,
    /// The settings tried, best first, the first being the model's (R's `cv_stats`): `k`, `nu`, `q`, `num_trees`, `oos_error`, `percent_diff` (the
    /// difference with the lowest error in percent; for [`Loss::LogDensity`] that of the exponentials), `alpha`, `num_cuts` (NaN: the values of the data) and `share` (of the length of the chains
    /// that the error is from), and with two values of `sample_k_cvs`, `sparse_cvs` or `heteroskedastic_cvs` also `sample_k`, `sparse` or
    /// `heteroskedastic` (1 or 0). For a multiclass model: `k`, `num_trees`, `alpha`, `brier_score`, `log_loss`, `misclassification_error`,
    /// `oos_error`, `percent_diff`.
    pub cv_stats: Results,
    /// The fold of every row, from 0
    pub folds: Vec<i32>,
    /// The trials of a search in their order (R's `cv_trials`): `k`, `nu`, `q`, `alpha`, `num_trees`, `share`, `oos_error`, `round` (from 1),
    /// `num_cuts`; `None` for a grid
    pub cv_trials: Option<Results>,
}

impl<M> CvFit<M> {
    pub(crate) fn new(model: M, stats: Results) -> Self {
        let mut fit = CvFit { model, cv_stats: Results::default(), folds: Vec::new(), cv_trials: None };
        for mut array in stats.arrays {
            if array.name == "folds" {
                fit.folds = from_0(&array.values);
            } else if let Some(name) = array.name.strip_prefix("trial_") {
                array.name = name.to_string();
                fit.cv_trials.get_or_insert_with(Results::default).arrays.push(array);
            } else {
                fit.cv_stats.arrays.push(array);
            }
        }
        fit
    }
    pub(crate) fn map<N>(self, f: impl FnOnce(M) -> N) -> CvFit<N> {
        CvFit { model: f(self.model), cv_stats: self.cv_stats, folds: self.folds, cv_trials: self.cv_trials }
    }
}

pub(crate) const MAY_BE_EXTENDED: &str = "the best model may be a heteroskedastic one, which is an ExtendedModel: use bart_machine_regression_cv";
pub(crate) const MAY_BE_PLAIN: &str = "the best model may be a plain one: use bart_machine_regression_cv";
pub(crate) fn another_kind() -> Error {
    Error::Failed("the engine gave a model of another kind".into())
}

/// The arguments of `bart_fit_cv()` and its like for other kinds of models, without the place of the model
struct CvCall {
    data: *const ffi::bart_table,
    y: *const f64,
    options: *const ffi::bart_options,
    cv_options: *const ffi::bart_cv_options,
    num_threads: i32,
    progress: ffi::bart_progress,
    user: *mut std::ffi::c_void,
    stats: *mut *mut ffi::bart_results,
}

/// The folds of the engine, from 1, as Rust counts
pub(crate) fn from_0(folds: &[f64]) -> Vec<i32> {
    folds.iter().map(|&f| f as i32 - 1).collect()
}

/// A rule of [`Options::var_selection_by_permute`]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SelectionRule {
    Local,
    GlobalMax,
    GlobalSe,
}

/// The settings of [`Options::var_selection_by_permute_cv`]
#[derive(Debug, Clone, PartialEq)]
pub struct SelectionCv {
    pub folds: Folds,
    /// Models of the data whose shares of splits are averaged
    pub num_replicates: usize,
    /// Models of data with a permuted response. Nothing can be chosen if 1 / (num_permutations + 1) > alpha.
    pub num_permutations: usize,
    /// The trees of the models that select
    pub num_trees: usize,
    /// The level of the test
    pub alpha: f64,
    /// The trees of the models that predict from the selected features
    pub num_trees_final: usize,
    /// For classification: the probability above which a class is predicted
    pub prob_rule_class: f64,
}

impl Default for SelectionCv {
    /// The defaults of R's `var_selection_by_permute_cv()`
    fn default() -> Self {
        SelectionCv { folds: Folds::KFolds(5), num_replicates: 5, num_permutations: 100, num_trees: 20, alpha: 0.05, num_trees_final: 50, prob_rule_class: 0.5 }
    }
}

/// What [`Options::var_selection_by_permute_cv`] gives. `inclusion`, `local`, `global_max` and `global_se` have an element per feature and are of all rows.
#[derive(Debug, Clone, PartialEq)]
pub struct SelectedVariablesCv {
    /// The rule whose features predict best out of fold
    pub best_method: SelectionRule,
    /// The names of the features that it selects from all rows; there may be none
    pub important_vars_cv: Vec<String>,
    /// A row per fold and a column per rule (local, global max, global SE): the squared errors, or the number of rows misclassified
    pub error_by_method: Matrix<f64>,
    /// The fold of every row, from 0
    pub folds: Vec<i32>,
    pub features: Vec<String>,
    /// The average share of the splits
    pub inclusion: Vec<f64>,
    pub local: Vec<bool>,
    pub global_max: Vec<bool>,
    pub global_se: Vec<bool>,
}

/// R's warning when no variable can be selected with so few permutations at this `alpha`; `None`: there are enough. The selection of variables writes
/// it to the standard error with [`Options::verbose`].
pub fn permutations_warning(num_permutations: usize, alpha: f64) -> Result<Option<String>> {
    let permutations = int("num_permutations", num_permutations)?;
    some_text(|buffer, size| unsafe { ffi::bart_permutations_warning(permutations, alpha, buffer, size) })
}

pub(crate) fn warn_of_permutations(options: &Options, num_permutations: usize, alpha: f64) -> Result<()> {
    if options.verbose {
        warn(permutations_warning(num_permutations, alpha)?);
    }
    Ok(())
}

fn messages_of_fit(table: &RawTable<'_>, options: &ffi::bart_options, response: &Response<'_>) -> Result<String> {
    let target = response.classes.as_ref().map(|[_, target]| c_text(target)).transpose()?;
    let level = target.as_ref().map_or(std::ptr::null(), |t| t.as_ptr());
    text_of(|buffer, size| unsafe { ffi::bart_fit_messages(table.as_ptr(), options, level, 0, buffer, size) })
}

impl Options {
    /// What R's `bartMachine(verbose = TRUE)` prints before the sampler starts, line for line. [`bart_machine`](Options::bart_machine) prints it with
    /// [`verbose`](Options#structfield.verbose).
    pub fn fit_messages<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>) -> Result<String> {
        let response = checked(data, response)?;
        let o = RawOptions::new(self, data, response.classes.is_some())?;
        messages_of_fit(&RawTable::new(data)?, &o.options, &response)
    }

    /// Cross-validates the models of a grid (R's `k_fold_cv()` at each of its points): the out-of-fold predictions, their errors and the best point,
    /// which for a classification is that with the smallest Brier score; see [`k_fold_cv_with`](Options::k_fold_cv_with).
    ///
    /// As in R, the models of the folds of a regression have one chain unless [`num_chains`](Options#structfield.num_chains) is set.
    ///
    /// ```
    /// use bartmachine::{Folds, Grid, Options, Table};
    /// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
    /// let options = Options::new().num_trees(5).num_samples(100).num_threads(1).seed(1);
    /// let cv = options.k_fold_cv(&Table::new().numbers("x", &x)?, &x, &Grid::new().k([2.0, 5.0]), &Folds::KFolds(5))?;
    /// assert_eq!((cv.points.len(), cv.predictions.num_rows()), (2, 50));
    /// assert_eq!(cv.oos_error[1], cv.regression_errors[1].rmse);
    /// println!("the best k is {:?}", cv.best.and_then(|j| cv.points[j].k));
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn k_fold_cv<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, grid: &Grid, folds: &Folds) -> Result<CrossValidation> {
        self.run().k_fold_cv(data, response, grid, folds)
    }

    /// [`k_fold_cv`](Options::k_fold_cv) with the error that the best point minimizes, and the probability above which a class is predicted (R's
    /// `prob_rule_class`, 0.5). With [`Loss::LogDensity`] the models of the folds have other seeds than with the others, as in R
    pub fn k_fold_cv_with<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
        prob_rule_class: f64,
    ) -> Result<CrossValidation> {
        self.run().k_fold_cv_with(data, response, grid, folds, loss_function, prob_rule_class)
    }

    /// [`k_fold_cv`](Options::k_fold_cv) of a regression whose noise has a standard deviation that depends on the predictors: `heteroskedastic` and
    /// `num_variance_trees` and `variance_prior_sd` of `extended`, whose other parts are not cross-validated. `nu` and `q` have no effect on such models. `loss_function` is
    /// [`Loss::Default`], [`Loss::Rmse`] or [`Loss::LogDensity`].
    ///
    /// ```
    /// use bartmachine::{ExtendedOptions, Folds, Grid, Loss, Options, Table};
    /// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
    /// let options = Options::new().num_trees(5).num_samples(100).num_threads(1).seed(1);
    /// let noise = ExtendedOptions::new().heteroskedastic(true).num_variance_trees(5);
    /// let cv = options.k_fold_cv_extended(&Table::new().numbers("x", &x)?, &x, &noise, &Grid::new(), &Folds::KFolds(5), Loss::LogDensity)?;
    /// assert_eq!(cv.oos_error[0], -cv.log_density[0]);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn k_fold_cv_extended<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        extended: &ExtendedOptions,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
    ) -> Result<CrossValidation> {
        self.run().k_fold_cv_extended(data, response, extended, grid, folds, loss_function)
    }

    /// [`k_fold_cv`](Options::k_fold_cv) with every argument of R's. `extended`: as for [`k_fold_cv_extended`](Options::k_fold_cv_extended), or `None`; `summarize_posterior_via`: whether the
    /// prediction of a row of a regression is the mean, the median or the mode of its posterior draws. The errors are those of these predictions. With
    /// [`verbose`](Options#structfield.verbose) R's warning is written to the standard error if a few extreme draws rule some means of models of the logarithm of the response.
    #[allow(clippy::too_many_arguments)]
    pub fn k_fold_cv_via<'y>(
        &self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        extended: Option<&ExtendedOptions>,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
        prob_rule_class: f64,
        summarize_posterior_via: SummarizePosteriorVia,
    ) -> Result<CrossValidation> {
        self.run().k_fold_cv_via(data, response, extended, grid, folds, loss_function, prob_rule_class, summarize_posterior_via)
    }

    /// R's `bartMachineCV()`: tries settings by cross-validation, on a grid or by a [`Search`], and builds the model of all rows with the best one.
    /// Heteroskedastic models are another kind: [`bart_machine_regression_cv`](Options::bart_machine_regression_cv) tries them too.
    ///
    /// ```
    /// use bartmachine::{CvOptions, Options, Table};
    /// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
    /// let table = Table::new().numbers("x", &x)?;
    /// let options = Options::new().num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let fit = options.bart_machine_cv(&table, &x, &CvOptions::new().num_trees_cvs([5, 10]).k_cvs([2.0]).nu_q_cvs([(3.0, 0.9)]))?;
    /// assert_eq!(fit.cv_stats["num_trees"].values[0], fit.model.num_trees() as f64);
    /// assert!(fit.cv_stats["oos_error"].values[0] <= fit.cv_stats["oos_error"].values[1]);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_machine_cv<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<CvFit> {
        self.run().bart_machine_cv(data, response, cv)
    }

    /// [`bart_machine_cv`](Options::bart_machine_cv) of a regression whose models to try may be heteroskedastic
    /// ([`heteroskedastic_cvs`](CvOptions#structfield.heteroskedastic_cvs) or [`heteroskedastic`](CvOptions#structfield.heteroskedastic)). The model is an
    /// [`AnyModel::Extended`] if the best one is heteroskedastic or one of the logarithm of the response, else an [`AnyModel::Plain`].
    ///
    /// ```
    /// use bartmachine::{AnyModel, CvOptions, Options, Table};
    /// let x: Vec<f64> = (0..50).map(|i| f64::from(i) / 50.0).collect();
    /// let table = Table::new().numbers("x", &x)?;
    /// let options = Options::new().num_samples(100).num_chains(1).num_threads(1).seed(1);
    /// let cv = CvOptions::new().num_trees_cvs([5]).k_cvs([2.0]).nu_q_cvs([(3.0, 0.9)]).heteroskedastic_cvs([false, true]).num_variance_trees(5);
    /// let fit = options.bart_machine_regression_cv(&table, &x, &cv)?;    // by the log density, as both kinds are compared
    /// let mean = match &fit.model {
    ///     AnyModel::Extended(model) => model.predict(&table, 0.95, false)?["mean"].values.clone(),
    ///     AnyModel::Plain(model) => model.predict(&table)?,
    ///     _ => unreachable!(),
    /// };
    /// assert_eq!(mean.len(), 50);
    /// # Ok::<(), bartmachine::Error>(())
    /// ```
    pub fn bart_machine_regression_cv<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<CvFit<AnyModel>> {
        self.run().bart_machine_regression_cv(data, response, cv)
    }

    /// [`bart_machine_cv`](Options::bart_machine_cv) of a model of the logarithm of the response, which needs
    /// [`response_transform`](Options#structfield.response_transform), or of models that are all [`heteroskedastic`](CvOptions#structfield.heteroskedastic). As in R
    /// the errors in `cv_stats` are on the logarithmic scale, but [`Loss::LogDensity`] is of the density of the response itself.
    pub fn bart_machine_extended_cv<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<CvFit<ExtendedModel>> {
        self.run().bart_machine_extended_cv(data, response, cv)
    }

    /// [`bart_machine_cv`](Options::bart_machine_cv) for a response of three or more classes: a grid of `num_trees_cvs`, `k_cvs` and `alpha_cvs` only
    pub fn bart_machine_multiclass_cv<S: AsRef<str>>(
        &self,
        data: &Table<'_>,
        labels: &[S],
        multiclass: &MulticlassOptions,
        cv: &CvOptions,
    ) -> Result<CvFit<MulticlassModel>> {
        self.run().bart_machine_multiclass_cv(data, labels, multiclass, cv)
    }

    /// [`bart_machine_cv`](Options::bart_machine_cv) for class labels, as [`bart_machine_classes`](Options::bart_machine_classes): of a classification for two classes, of a multiclass
    /// model with the default [`MulticlassOptions`] for more
    pub fn bart_machine_classes_cv<S: AsRef<str>>(&self, data: &Table<'_>, labels: &[S], cv: &CvOptions) -> Result<CvFit<AnyModel>> {
        if labels.iter().map(AsRef::as_ref).collect::<BTreeSet<&str>>().len() > 2 {
            return Ok(self.bart_machine_multiclass_cv(data, labels, &MulticlassOptions::new(), cv)?.map(AnyModel::Multiclass));
        }
        Ok(self.bart_machine_cv(data, Response::classes(labels)?, cv)?.map(AnyModel::Plain))
    }

    /// R's `var_selection_by_permute_cv()`: which of the three rules of [`var_selection_by_permute`](Options::var_selection_by_permute) selects the features that
    /// predict best out of fold, and what it selects from all rows. The models that select have R's settings: one chain for regression and one per thread
    /// for classification (whose result therefore depends on [`num_threads`](Options#structfield.num_threads), as in R), at most 250 iterations of
    /// burn-in, at least 100 samples and no sparse prior.
    pub fn var_selection_by_permute_cv<'y>(&self, data: &Table<'_>, response: impl Into<Response<'y>>, selection: &SelectionCv) -> Result<SelectedVariablesCv> {
        self.run().var_selection_by_permute_cv(data, response, selection)
    }
}

impl Run<'_> {
    pub fn k_fold_cv<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, grid: &Grid, folds: &Folds) -> Result<CrossValidation> {
        self.k_fold_cv_with(data, response, grid, folds, Loss::default(), raw_default().prob_rule)
    }

    pub fn k_fold_cv_with<'y>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
        prob_rule_class: f64,
    ) -> Result<CrossValidation> {
        self.k_fold_cv_via(data, response, None, grid, folds, loss_function, prob_rule_class, SummarizePosteriorVia::Mean)
    }

    pub fn k_fold_cv_extended<'y>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        extended: &ExtendedOptions,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
    ) -> Result<CrossValidation> {
        self.k_fold_cv_via(data, response, Some(extended), grid, folds, loss_function, raw_default().prob_rule, SummarizePosteriorVia::Mean)
    }

    #[allow(clippy::too_many_arguments)]
    pub fn k_fold_cv_via<'y>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        extended: Option<&ExtendedOptions>,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
        prob_rule_class: f64,
        summarize_posterior_via: SummarizePosteriorVia,
    ) -> Result<CrossValidation> {
        let response = checked(data, response)?;
        if extended.is_some() && response.classes.is_some() {
            return invalid("heteroskedastic needs a numeric response");
        }
        let extended = extended.map(|e| RawExtendedOptions::new(e, Some(&response.y), data.num_rows())).transpose()?;
        self.k_fold_of(data, response, extended.as_ref(), grid, folds, loss_function, prob_rule_class, summarize_posterior_via)
    }

    /// `extended`: `None` for plain models
    #[allow(clippy::too_many_arguments)]
    fn k_fold_of(
        &mut self,
        data: &Table<'_>,
        response: Response<'_>,
        extended: Option<&RawExtendedOptions>,
        grid: &Grid,
        folds: &Folds,
        loss_function: Loss,
        prob_rule_class: f64,
        summarize_posterior_via: SummarizePosteriorVia,
    ) -> Result<CrossValidation> {
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let raw = RawGrid::new(grid)?;
        let (fold, num_folds) = raw_folds(folds, data.num_rows())?;
        let mut out = RawResults::none();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_k_fold_cv_via(
                table.as_ptr(),
                response.y.as_ptr(),
                &o.options,
                extended.map_or(std::ptr::null(), |e| &e.options),
                &raw.grid,
                pointer(&fold),
                num_folds,
                loss_function.code(),
                prob_rule_class,
                summarize_posterior_via.code(),
                o.num_threads,
                progress,
                user,
                out.place(),
            )
        })?;
        let r = out.copy();
        warn_of_unreliable_means(self.options.verbose, &r, data.num_rows())?;
        let of = |name: &str| r[name].values.clone();
        let mut cv = CrossValidation {
            predictions: Matrix::from_columns(data.num_rows(), raw.points.len(), of("y_hat")),
            folds: from_0(&r["folds"].values),
            regression_errors: Vec::new(),
            quantile_errors: Vec::new(),
            classification_errors: Vec::new(),
            log_density: r.get("log_density").map_or_else(Vec::new, |a| a.values.clone()),
            pointwise_log_density: r.get("pointwise_log_density").map(|a| a.to_matrix()),
            oos_error: of("oos_error"),
            best: Some(r["best"].values[0]).filter(|b| !b.is_nan()).map(|b| b as usize),
            points: raw.points,
        };
        if let Some([other, target]) = response.classes {
            let (matrix, misclassified, brier, log_loss) = (of("confusion_matrix"), of("misclassification_error"), of("brier_score"), of("log_loss"));
            for (j, m) in matrix.chunks(9).enumerate() {
                let row = |i: usize| [m[i], m[i + 3], m[i + 6]];
                cv.classification_errors.push(CvClassificationErrors {
                    confusion_matrix: ConfusionMatrix { classes: [target.clone(), other.clone()], values: [row(0), row(1), row(2)] },
                    misclassification_error: misclassified[j],
                    brier_score: brier[j],
                    log_loss: log_loss[j],
                });
            }
        } else if self.options.quantile.is_some() {
            let (loss, r1, below) = (of("check_loss"), of("PseudoR1"), of("share_below"));
            cv.quantile_errors = (0..loss.len()).map(|j| QuantileErrors { check_loss: loss[j], pseudo_r1: r1[j], share_below: below[j] }).collect();
        } else {
            let (l1, l2, rmse, rsq) = (of("L1_err"), of("L2_err"), of("rmse"), of("PseudoRsq"));
            cv.regression_errors = (0..l1.len()).map(|j| RegressionErrors { l1: l1[j], l2: l2[j], rmse: rmse[j], pseudo_rsq: rsq[j] }).collect();
        }
        Ok(cv)
    }

    pub fn bart_machine_cv<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<CvFit> {
        let response = response.into();
        if cv.tries_heteroskedastic() && response.classes.is_none() {
            return invalid(MAY_BE_EXTENDED);
        }
        cv.no_variance_prior()?;
        let fit = self.cross_validated(
            data,
            response,
            cv,
            std::ptr::null_mut::<ffi::bart_model>(),
            |c, model| unsafe { ffi::bart_fit_cv(c.data, c.y, c.options, c.cv_options, c.num_threads, c.progress, c.user, model, c.stats) },
            |model, classes, options| {
                let mut model = Model::from_raw(model, classes, options.num_threads)?;
                model.set_verbose(options.verbose);
                Ok(model)
            },
        )?;
        self.illustrate(&fit.model)?;
        Ok(fit)
    }

    pub fn bart_machine_regression_cv<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<CvFit<AnyModel>> {
        let noise = ExtendedOptions::new().num_variance_trees(cv.num_variance_trees).variance_prior_sd(cv.variance_prior_sd);
        let noise = RawExtendedOptions::new(&noise, None, data.num_rows())?;
        let fit = self.cross_validated(
            data,
            response,
            cv,
            // the engine sets one of the two
            (std::ptr::null_mut::<ffi::bart_model>(), std::ptr::null_mut::<ffi::bart_extended>()),
            |c, (model, extended)| unsafe {
                ffi::bart_fit_regression_cv(c.data, c.y, c.options, &noise.options, c.cv_options, c.num_threads, c.progress, c.user, model, extended, c.stats)
            },
            |(model, extended), classes, options| {
                if !extended.is_null() {
                    return Ok(AnyModel::Extended(ExtendedModel::from_raw(extended, options.num_threads, options.verbose)?));
                }
                let mut model = Model::from_raw(model, classes, options.num_threads)?;
                model.set_verbose(options.verbose);
                Ok(AnyModel::Plain(model))
            },
        )?;
        match &fit.model {
            AnyModel::Plain(model) => self.illustrate(model)?,
            AnyModel::Extended(model) if self.options.print_tree_illustrations => self.illustrate(&model.trees()?)?,
            _ => {}
        }
        Ok(fit)
    }

    pub fn bart_machine_extended_cv<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, cv: &CvOptions) -> Result<CvFit<ExtendedModel>> {
        if cv.tries_heteroskedastic() {
            if self.options.response_transform != ResponseTransform::Log && cv.heteroskedastic_cvs.contains(&false) {
                return invalid(MAY_BE_PLAIN);
            }
            let CvFit { model, cv_stats, folds, cv_trials } = self.bart_machine_regression_cv(data, response, cv)?;
            return match model {
                AnyModel::Extended(model) => Ok(CvFit { model, cv_stats, folds, cv_trials }),
                _ => Err(another_kind()),
            };
        }
        cv.no_variance_prior()?;
        let fit = self.cross_validated(
            data,
            response,
            cv,
            std::ptr::null_mut::<ffi::bart_extended>(),
            |c, model| unsafe { ffi::bart_fit_extended_cv(c.data, c.y, c.options, c.cv_options, c.num_threads, c.progress, c.user, model, c.stats) },
            |model, _, options| ExtendedModel::from_raw(model, options.num_threads, options.verbose),
        )?;
        if self.options.print_tree_illustrations {
            self.illustrate(&fit.model.trees()?)?;
        }
        Ok(fit)
    }

    /// `place`: where C puts the model, NULL so far; `fit`: calls the function of C for this kind of model; `model_of`: the model from what is then in the place
    fn cross_validated<'y, P, M>(
        &mut self,
        data: &Table<'_>,
        response: impl Into<Response<'y>>,
        cv: &CvOptions,
        mut place: P,
        fit: impl FnOnce(CvCall, &mut P) -> ffi::bart_status,
        model_of: impl FnOnce(P, Option<[String; 2]>, &Options) -> Result<M>,
    ) -> Result<CvFit<M>> {
        let response = checked(data, response)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let c = RawCvOptions::new(cv, data.num_rows())?;
        let messages = |stats| text_of(|buffer, size| unsafe { ffi::bart_cv_messages(&o.options, &c.options, stats, buffer, size) });
        if self.options.verbose {
            say(&messages(std::ptr::null())?);
        }
        let mut stats = RawResults::none();
        with_progress(&mut self.progress, |progress, user| {
            let call = CvCall {
                data: table.as_ptr(),
                y: response.y.as_ptr(),
                options: &o.options,
                cv_options: &c.options,
                num_threads: o.num_threads,
                progress,
                user,
                stats: stats.place(),
            };
            fit(call, &mut place)
        })?;
        let fit = CvFit::new(model_of(place, response.classes.clone(), self.options)?, stats.copy());
        if self.options.verbose {
            say(&messages(stats.as_ptr())?);
            // the messages of the model that is built with the chosen setting
            let best = |name: &str| fit.cv_stats[name].values[0];
            let mut chosen = o.options;
            (chosen.k, chosen.nu, chosen.q, chosen.alpha) = (best("k"), best("nu"), best("q"), best("alpha"));
            chosen.num_trees = best("num_trees") as i32;
            chosen.num_cuts = best("num_cuts") as i32; // NaN, the values of the data, is 0
            say(&messages_of_fit(&table, &chosen, &response)?);
        }
        Ok(fit)
    }

    pub fn bart_machine_multiclass_cv<S: AsRef<str>>(
        &mut self,
        data: &Table<'_>,
        labels: &[S],
        multiclass: &MulticlassOptions,
        cv: &CvOptions,
    ) -> Result<CvFit<MulticlassModel>> {
        let raw = RawMulticlassCall::new(self.options, data, labels, multiclass)?;
        let RawMulticlassCall { table, classes, options: o, multiclass: m } = &raw;
        let c = RawCvOptions::new(cv, data.num_rows())?;
        let messages = |stats| text_of(|buffer, size| unsafe { ffi::bart_multiclass_cv_messages(&o.options, &m.options, &c.options, stats, buffer, size) });
        if self.options.verbose {
            say(&messages(std::ptr::null())?);
        }
        let (mut model, mut stats) = (std::ptr::null_mut(), RawResults::none());
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_fit_multiclass_cv(
                table.as_ptr(),
                classes.codes.as_ptr(),
                classes.names(),
                classes.count(),
                &o.options,
                &m.options,
                &c.options,
                o.num_threads,
                progress,
                user,
                &mut model,
                stats.place(),
            )
        })?;
        let model = MulticlassModel::fitted(model, self.options)?;
        if self.options.verbose {
            say(&messages(stats.as_ptr())?);
            say(&raw.messages()?);
        }
        Ok(CvFit::new(model, stats.copy()))
    }

    pub fn var_selection_by_permute_cv<'y>(&mut self, data: &Table<'_>, response: impl Into<Response<'y>>, selection: &SelectionCv) -> Result<SelectedVariablesCv> {
        let response = checked(data, response)?;
        let s = selection;
        warn_of_permutations(self.options, s.num_permutations, s.alpha)?;
        let table = RawTable::new(data)?;
        let o = RawOptions::new(self.options, data, response.classes.is_some())?;
        let features = names_of_features(&table, &o)?;
        let (fold, num_folds) = raw_folds(&s.folds, data.num_rows())?;
        let (replicates, permutations) = (int("num_replicates", s.num_replicates)?, int("num_permutations", s.num_permutations)?);
        let (trees, trees_final) = (int("num_trees", s.num_trees)?, int("num_trees_final", s.num_trees_final)?);
        let mut out = RawResults::none();
        with_progress(&mut self.progress, |progress, user| unsafe {
            ffi::bart_select_variables_cv(
                table.as_ptr(),
                response.y.as_ptr(),
                &o.options,
                pointer(&fold),
                num_folds,
                replicates,
                permutations,
                trees,
                s.alpha,
                trees_final,
                s.prob_rule_class,
                o.num_threads,
                progress,
                user,
                out.place(),
            )
        })?;
        let r = out.copy();
        Ok(selected_by_cv(&r, features))
    }
}

/// The results of the engine with the names of the features
pub(crate) fn selected_by_cv(r: &Results, features: Vec<String>) -> SelectedVariablesCv {
    let chosen = r["chosen"].to_matrix();
    let rule = |j: usize| chosen.column(j).iter().map(|&c| c != 0.0).collect();
    SelectedVariablesCv {
        best_method: match r["best_method"].values[0] as i32 {
            0 => SelectionRule::Local,
            1 => SelectionRule::GlobalMax,
            _ => SelectionRule::GlobalSe,
        },
        important_vars_cv: r["important_vars_cv"].values.iter().map(|&j| features[j as usize].clone()).collect(),
        error_by_method: r["error_by_method"].to_matrix(),
        folds: from_0(&r["folds"].values),
        inclusion: r["inclusion"].values.clone(),
        local: rule(0),
        global_max: rule(1),
        global_se: rule(2),
        features,
    }
}
