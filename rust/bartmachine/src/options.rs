use crate::engine::{all_threads, int};
use crate::error::{invalid, Result};
use crate::table::Table;
use bartmachine_sys as ffi;

/// The estimate of sigma^2 that the prior of the error variance is built around (regression)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum VarianceEstimate {
    /// The mean squared residual of a linear regression or, if that leaves fewer than a fifth of the rows as degrees of freedom, the variance of the response
    Ols,
    /// The squared residuals of a linear regression divided by its degrees of freedom
    OlsDf,
    /// The variance of the response
    Variance,
}

/// What a regression is fitted to (R's `response_transform`)
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[non_exhaustive]
pub enum ResponseTransform {
    /// The response as it is
    #[default]
    None,
    /// The logarithm of a response above 0. The predictions and their intervals are on the scale of the response all the same: a draw of its mean is
    /// exp(f(x) + sigma^2 / 2).
    Log,
}

/// The prior of nonparametric errors (R's `error_prior`), a Dirichlet-process mixture of normals. A part that is `None` is not given and has the value of George et al. (2019).
/// `nu` and `q` of the [`Options`] are not used with these errors.
///
/// ```
/// use bartmachine::ErrorPrior;
/// let prior = ErrorPrior::new().nu(3.0).q(0.9);
/// assert_eq!((prior.nu, prior.max_clusters), (Some(3.0), None));
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Default)]
#[non_exhaustive]
pub struct ErrorPrior {
    /// The degrees of freedom of the prior of the variance of a cluster (10); above 2
    pub nu: Option<f64>,
    /// The probability that this variance is below the estimate of sigma^2 from the data (0.95)
    pub q: Option<f64>,
    /// The scale of the means of the clusters is the largest residual of the linear regression divided by this (10)
    pub mean_scale: Option<f64>,
    /// The prior of the concentration reaches up to the value with which about so many clusters are the most likely number (a tenth of the number of rows, rounded
    /// down, at least 2)
    pub max_clusters: Option<usize>,
    /// The power of that prior (0.5)
    pub power: Option<f64>,
    /// A fixed concentration (not given: it is sampled)
    pub concentration: Option<f64>,
}

macro_rules! parts {
    ($($name:ident: $type:ty),* $(,)?) => {$(
        #[doc = concat!("Gives [`", stringify!($name), "`](ErrorPrior#structfield.", stringify!($name), ").")]
        #[must_use]
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = Some($name);
            self
        }
    )*};
}

impl ErrorPrior {
    /// None of the parts
    pub fn new() -> Self {
        ErrorPrior::default()
    }
    parts!(nu: f64, q: f64, mean_scale: f64, max_clusters: usize, power: f64, concentration: f64);
}

/// The settings of a model. The defaults are the engine's.
///
/// The names are those of the R package bartMachine, [whose help](https://kapelner.github.io/bartMachine/reference/bartMachine.html) says more
/// about each. Set them one after the other:
///
/// ```
/// use bartmachine::Options;
/// let options = Options::new().num_trees(100).num_chains(4).seed(1);
/// assert_eq!((options.num_trees, options.num_chains), (100, 4));
/// ```
///
/// **Reproducible models.** With a [`seed`](Options::seed) *and* [`num_chains`](Options::num_chains) the model is the same on any machine and for any
/// number of threads. Without `num_chains` there is a chain per thread, so the model depends on the number of threads.
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub struct Options {
    /// The number of trees whose sum is the model
    pub num_trees: usize,
    /// The first iterations of every chain, which are thrown away. Large data and data with many predictors may need more than the default.
    pub num_burn_in: usize,
    /// The posterior draws that are kept, over all chains. 0 (the default): 1500 for binary classification with a sampled k, else 1000.
    pub num_samples: usize,
    /// The prior of the trees: a node at depth d is split with probability alpha (1 + d)^-beta.
    pub alpha: f64,
    /// See `alpha`.
    pub beta: f64,
    /// How strongly the leaves are shrunk towards the middle: more for a larger `k`. `None`, the engine's default: 5 with a
    /// [`quantile`](Options#structfield.quantile), else 2
    pub k: Option<f64>,
    /// The quantile of the prior of the error variance at which its estimate lies (regression)
    pub q: f64,
    /// The degrees of freedom of the prior of the error variance (regression)
    pub nu: f64,
    /// The probabilities with which the sampler tries to grow, prune and change a tree
    pub mh_prob_steps: [f64; 3],
    /// Independent chains; 0: one per thread
    pub num_chains: usize,
    /// Keep every `thin`-th iteration only. It takes `thin` times as long.
    pub thin: usize,
    /// 0: splits are at the values of the data; otherwise at so many evenly spaced values
    pub num_cuts: usize,
    /// Start the chains at trees drawn from the prior instead of single leaves
    pub dispersed_starts: bool,
    /// Let the CHANGE step choose any split, not only those right above leaves
    pub change_any_node: bool,
    /// Give `k` a prior and sample it: `Some(true)`, `Some(false)` (keep `k` fixed), or `None`, the engine's default, which draws it for
    /// classification only
    pub sample_k: Option<bool>,
    /// Linero's sparse prior, for many predictors of which few matter: `Some(true)`, `Some(false)`, or `None`, the default of the model: on, but off for
    /// [`bart_machine_causal`](Options::bart_machine_causal), whose small average effects it shrinks
    pub sparse: Option<bool>,
    /// So many of the first iterations grow whole trees at once, which finds good trees sooner
    pub num_warm_start: usize,
    /// 0: an indicator per level of a factor; otherwise a factor becomes so many random orders of its levels, for factors with many levels
    pub factor_orders: usize,
    /// Let the trees send missing values to the left or the right. Without it, missing values are an error.
    pub use_missing_data: bool,
    /// Also let the trees split on whether a value is missing
    pub missing_indicators: bool,
    /// What sigma^2 is estimated with (regression)
    pub s_sq_y: VarianceEstimate,
    /// The estimate of sigma^2, instead of computing it (regression)
    pub sig_sq_est: Option<f64>,
    /// The seed of the random numbers; `None`: a different model every time
    pub seed: Option<i32>,
    /// How often each column of the table is tried for splits, relative to the others
    pub cov_prior_vec: Option<Vec<f64>>,
    /// Groups of names of columns that may interact with each other. Empty: all may. Of the models built on the fits also the columns that they add (`"treatment"`, `"time"`,
    /// ...), by name or by number: the first after the covariates has the number of the covariates. A name that a covariate has too is the covariate.
    pub interaction_constraints: Vec<Vec<String>>,
    /// The threads to use. By default, as many as the process may use at once.
    pub num_threads: usize,
    /// The kept trees also hold the average response of the training rows in every leaf (as R's `keep_leaf_y_avg`); it changes no draw, and the
    /// model file never holds them
    pub keep_leaf_y_avg: bool,
    /// [`ResponseTransform::Log`]: a regression of the logarithm of the response, for [`bart_machine_extended`](Options::bart_machine_extended), which then
    /// needs none of its parts, [`bart_machine_extended_cv`](Options::bart_machine_extended_cv) and [`k_fold_cv`](Options::k_fold_cv), whose errors are on the
    /// scale of the response. All other functions refuse it: give them the logarithm as the response.
    pub response_transform: ResponseTransform,
    /// A probability strictly between 0 and 1: a regression of that quantile of the response instead of its mean, such as 0.5 for the median (quantile BART); `None`:
    /// the mean. For [`bart_machine_extended`](Options::bart_machine_extended), which then needs none of its parts, and [`k_fold_cv`](Options::k_fold_cv), whose errors are
    /// then [`QuantileErrors`](crate::QuantileErrors). All other functions refuse it. Not to be confused with `q`.
    pub quantile: Option<f64>,
    /// R's `nonparametric_errors`: the errors of a regression are not assumed normal. Their distribution, the same at every x, is a Dirichlet-process mixture of normals,
    /// estimated with the trees. For [`bart_machine_extended`](Options::bart_machine_extended), with linear covariates or without; all other functions refuse it. See
    /// [`ExtendedModel::get_error_density`](crate::ExtendedModel::get_error_density).
    pub nonparametric_errors: bool,
    /// The prior of nonparametric errors, only with [`nonparametric_errors`](Options#structfield.nonparametric_errors)
    pub error_prior: ErrorPrior,
    /// Print what R prints with `verbose = TRUE`: the messages of fitting a [`Model`](crate::Model) or a [`MulticlassModel`](crate::MulticlassModel)
    /// ([`Options::fit_messages`]) and of [`Options::bart_machine_cv`] to the standard output, and R's warnings to the standard error: when variables cannot be
    /// selected with so few permutations, and, by predictions of the models made with it, of features of new data that the training data did not have,
    /// which are ignored. Off by default. A progress function reports what R prints of the iterations. The models built on the fits
    /// ([`Options::bart_machine_causal`], ...) print nothing when they are fitted, as R.
    pub verbose: bool,
    /// Also draw the trees of the model that [`Options::bart_machine`], [`Options::bart_machine_cv`], [`Options::bart_machine_extended`], [`Options::bart_machine_extended_cv`] or
    /// [`Options::bart_machine_ordinal`] (or `_ordinal_cv`) builds to PNG files in the working directory, a file per posterior sample with its trees side by side:
    /// `BART_sample_00001.png`, `BART_sample_00002.png`, ... (R's `print_tree_illustrations`). At a split is its rule, which sends a row to the left, at a leaf
    /// its value. This is slow, and there are as many files as samples: use it with few trees and samples. A progress function is then told the share of the
    /// files too. As in R, models of three or more classes and those built on the fits (causal effects, survival, ...) refuse it; what builds no model for
    /// the user draws nothing. Off by default.
    pub print_tree_illustrations: bool,
}

impl Default for Options {
    fn default() -> Self {
        // SAFETY: all its members are numbers and pointers, for which zero is a value
        let mut o: ffi::bart_options = unsafe { std::mem::zeroed() };
        unsafe { ffi::bart_options_default(&mut o, std::mem::size_of::<ffi::bart_options>()) };
        Options::from_raw(&o)
    }
}

impl Options {
    /// Defaults that the engine gave
    pub(crate) fn from_raw(o: &ffi::bart_options) -> Self {
        let size = |v: i32| v.max(0) as usize;
        Options {
            num_trees: size(o.num_trees),
            num_burn_in: size(o.num_burn_in),
            num_samples: size(o.num_samples),
            alpha: o.alpha,
            beta: o.beta,
            k: Some(o.k).filter(|v| !v.is_nan()),
            q: o.q,
            nu: o.nu,
            mh_prob_steps: o.mh_prob_steps,
            num_chains: size(o.num_chains),
            thin: size(o.thin),
            num_cuts: size(o.num_cuts),
            dispersed_starts: o.dispersed_starts != 0,
            change_any_node: o.change_any_node != 0,
            sample_k: (o.sample_k >= 0).then_some(o.sample_k != 0),
            sparse: (o.sparse >= 0).then_some(o.sparse != 0),
            num_warm_start: size(o.num_warm_start),
            factor_orders: size(o.factor_orders),
            use_missing_data: o.use_missing_data != 0,
            missing_indicators: o.missing_indicators != 0,
            s_sq_y: match o.s_sq_y {
                ffi::BART_VARIANCE => VarianceEstimate::Variance,
                ffi::BART_OLS_DF => VarianceEstimate::OlsDf,
                _ => VarianceEstimate::Ols,
            },
            sig_sq_est: Some(o.sig_sq_est).filter(|v| !v.is_nan()),
            seed: (o.has_seed != 0).then_some(o.seed),
            cov_prior_vec: None,
            interaction_constraints: Vec::new(),
            num_threads: all_threads(),
            keep_leaf_y_avg: o.keep_leaf_y_avg != 0,
            response_transform: if o.response_transform == ffi::BART_TRANSFORM_LOG { ResponseTransform::Log } else { ResponseTransform::None },
            quantile: Some(o.quantile).filter(|v| !v.is_nan()),
            nonparametric_errors: o.nonparametric_errors != 0,
            error_prior: ErrorPrior::default(),
            verbose: false,
            print_tree_illustrations: false,
        }
    }
}

impl Options {
    /// For the models that R does not draw
    pub(crate) fn refuse_illustrations(&self, models: &str) -> crate::Result<()> {
        if self.print_tree_illustrations {
            return crate::error::invalid(format!("print_tree_illustrations is not available for {models}"));
        }
        Ok(())
    }
}

macro_rules! setters {
    ($($name:ident: $type:ty),* $(,)?) => {$(
        #[doc = concat!("Sets [`", stringify!($name), "`](Options#structfield.", stringify!($name), ").")]
        #[must_use]
        pub fn $name(mut self, $name: $type) -> Self {
            self.$name = $name;
            self
        }
    )*};
}

impl Options {
    /// The defaults of the engine
    pub fn new() -> Self {
        Options::default()
    }

    setters!(
        num_trees: usize, num_burn_in: usize, num_samples: usize, alpha: f64, beta: f64, q: f64, nu: f64, mh_prob_steps: [f64; 3],
        num_chains: usize, thin: usize, num_cuts: usize, dispersed_starts: bool, change_any_node: bool,
        num_warm_start: usize, factor_orders: usize, use_missing_data: bool, missing_indicators: bool, s_sq_y: VarianceEstimate, num_threads: usize,
        keep_leaf_y_avg: bool, response_transform: ResponseTransform, nonparametric_errors: bool, error_prior: ErrorPrior, verbose: bool, print_tree_illustrations: bool,
    );

    /// Sets [`sig_sq_est`](Options#structfield.sig_sq_est).
    #[must_use]
    pub fn sig_sq_est(mut self, sig_sq_est: f64) -> Self {
        self.sig_sq_est = Some(sig_sq_est);
        self
    }
    /// Sets [`k`](Options#structfield.k).
    #[must_use]
    pub fn k(mut self, k: f64) -> Self {
        self.k = Some(k);
        self
    }
    /// Sets [`quantile`](Options#structfield.quantile).
    #[must_use]
    pub fn quantile(mut self, quantile: f64) -> Self {
        self.quantile = Some(quantile);
        self
    }
    /// Sets [`sample_k`](Options#structfield.sample_k) to `Some(sample_k)`.
    #[must_use]
    pub fn sample_k(mut self, sample_k: bool) -> Self {
        self.sample_k = Some(sample_k);
        self
    }
    /// Sets [`sparse`](Options#structfield.sparse) to `Some(sparse)`.
    #[must_use]
    pub fn sparse(mut self, sparse: bool) -> Self {
        self.sparse = Some(sparse);
        self
    }
    /// Sets [`seed`](Options#structfield.seed).
    #[must_use]
    pub fn seed(mut self, seed: i32) -> Self {
        self.seed = Some(seed);
        self
    }
    /// Sets [`cov_prior_vec`](Options#structfield.cov_prior_vec).
    #[must_use]
    pub fn cov_prior_vec(mut self, weights: impl Into<Vec<f64>>) -> Self {
        self.cov_prior_vec = Some(weights.into());
        self
    }
    /// Sets [`interaction_constraints`](Options#structfield.interaction_constraints), for example to `[&["x1"][..], &["x2", "x3"]]`.
    #[must_use]
    pub fn interaction_constraints<G, S>(mut self, groups: impl IntoIterator<Item = G>) -> Self
    where
        G: IntoIterator<Item = S>,
        S: AsRef<str>,
    {
        self.interaction_constraints = groups.into_iter().map(|g| g.into_iter().map(|s| s.as_ref().to_string()).collect()).collect();
        self
    }
}

/// The options of C with the arrays they point to
pub(crate) struct RawOptions<'o> {
    pub options: ffi::bart_options,
    pub num_threads: i32,
    _group_starts: Vec<i32>,
    _group_columns: Vec<i32>,
    _weights: std::marker::PhantomData<&'o [f64]>,
}

impl<'o> RawOptions<'o> {
    pub fn new(o: &'o Options, table: &Table<'_>, classification: bool) -> Result<Self> {
        RawOptions::with_added_columns(o, table, classification, &[])
    }

    /// `added`: the columns that a model built on the fits adds after those of the table, which interaction groups may name
    pub fn with_added_columns(o: &'o Options, table: &Table<'_>, classification: bool, added: &[&str]) -> Result<Self> {
        // SAFETY: as in Options::default()
        let mut c: ffi::bart_options = unsafe { std::mem::zeroed() };
        unsafe { ffi::bart_options_default(&mut c, std::mem::size_of::<ffi::bart_options>()) };
        c.classification = classification.into();
        c.num_trees = int("num_trees", o.num_trees)?;
        c.num_burn_in = int("num_burn_in", o.num_burn_in)?;
        c.num_samples = int("num_samples", o.num_samples)?;
        c.alpha = o.alpha;
        c.beta = o.beta;
        c.k = o.k.unwrap_or(f64::NAN);
        c.q = o.q;
        c.nu = o.nu;
        c.mh_prob_steps = o.mh_prob_steps;
        c.num_chains = int("num_chains", o.num_chains)?;
        c.thin = int("thin", o.thin)?;
        c.num_cuts = int("num_cuts", o.num_cuts)?;
        c.dispersed_starts = o.dispersed_starts.into();
        c.change_any_node = o.change_any_node.into();
        // None: what the engine's defaults have, which decide by the kind of model
        if let Some(sample_k) = o.sample_k {
            c.sample_k = sample_k.into();
        }
        if let Some(sparse) = o.sparse {
            c.sparse = sparse.into();
        }
        c.num_warm_start = int("num_warm_start", o.num_warm_start)?;
        c.factor_orders = int("factor_orders", o.factor_orders)?;
        c.use_missing_data = o.use_missing_data.into();
        c.missing_indicators = o.missing_indicators.into();
        c.s_sq_y = match o.s_sq_y {
            VarianceEstimate::Ols => ffi::BART_OLS,
            VarianceEstimate::OlsDf => ffi::BART_OLS_DF,
            VarianceEstimate::Variance => ffi::BART_VARIANCE,
        };
        if let Some(v) = o.sig_sq_est {
            if v.is_nan() {
                return invalid("sig_sq_est must be a number");
            }
            c.sig_sq_est = v;
        }
        c.keep_leaf_y_avg = o.keep_leaf_y_avg.into();
        c.response_transform = match o.response_transform {
            ResponseTransform::None => ffi::BART_TRANSFORM_NONE,
            ResponseTransform::Log => ffi::BART_TRANSFORM_LOG,
        };
        c.quantile = match o.quantile {
            Some(v) if v.is_nan() => return invalid("quantile must be strictly between 0 and 1."), // NaN is C's "none"
            v => v.unwrap_or(f64::NAN),
        };
        c.nonparametric_errors = o.nonparametric_errors.into();
        let prior = &o.error_prior;
        for (to, part) in [
            (&mut c.error_prior_nu, prior.nu),
            (&mut c.error_prior_q, prior.q),
            (&mut c.error_prior_mean_scale, prior.mean_scale),
            (&mut c.error_prior_max_clusters, prior.max_clusters.map(|v| v as f64)),
            (&mut c.error_prior_power, prior.power),
            (&mut c.error_prior_concentration, prior.concentration),
        ] {
            if let Some(v) = part {
                if !v.is_finite() {
                    return invalid("the parts of error_prior must be finite numbers");
                }
                *to = v;
            }
        }
        c.has_seed = o.seed.is_some().into();
        c.seed = o.seed.unwrap_or(0);
        if let Some(weights) = &o.cov_prior_vec {
            if weights.len() != table.num_columns() {
                return invalid(format!("cov_prior_vec has {} weights for {} columns", weights.len(), table.num_columns()));
            }
            c.cov_prior_vec = weights.as_ptr();
        }
        let (mut starts, mut columns) = (vec![0], Vec::new());
        for group in &o.interaction_constraints {
            for name in group {
                let position = match added.iter().position(|a| a == name) {
                    Some(j) if table.position(name).is_err() => int("the column", table.num_columns() + j)?,
                    _ => match name.parse::<usize>() {
                        // the number of an added column, whose name a covariate can have
                        Ok(j) if table.position(name).is_err() && (table.num_columns()..table.num_columns() + added.len()).contains(&j) => int("the column", j)?,
                        _ => table.position(name)?,
                    },
                };
                columns.push(position);
            }
            starts.push(int("the number of constrained columns", columns.len())?);
        }
        if !o.interaction_constraints.is_empty() {
            c.num_interaction_groups = int("the number of interaction groups", o.interaction_constraints.len())?;
            c.interaction_group_starts = starts.as_ptr();
            c.interaction_columns = columns.as_ptr();
        }
        // moving the vectors does not move what they point to
        Ok(RawOptions {
            options: c,
            num_threads: int("num_threads", o.num_threads)?,
            _group_starts: starts,
            _group_columns: columns,
            _weights: std::marker::PhantomData,
        })
    }
}
