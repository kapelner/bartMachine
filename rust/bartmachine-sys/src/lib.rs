//! Raw declarations of `bart.h`, the C interface of [bartMachine](https://github.com/kapelner/bartMachine)'s engine for Bayesian additive
//! regression trees. Use the crate [`bartmachine`](https://docs.rs/bartmachine), which is safe, unless you need what it does not have.
//!
//! The build script compiles the engine, C++17 with nothing to install but a C++ compiler. With the environment variable `BARTMACHINE_LIBRARY`
//! set to the path of a compiled library (`libbart.so`, `libbart.dylib`, `bart.lib`), it links that instead.
//!
//! The declarations are written by hand, so that nobody needs libclang; `tests/layout.rs` compares them with the header. What the functions do is
//! written in `engine/c/bart.h`. In short: every function that can fail returns a [`bart_status`], and [`bart_last_error`] says why, on the
//! same thread. Matrices are column-major. The numbers given to [`bart_table_add_numbers`] are not copied.
#![no_std]
#![allow(non_camel_case_types)]

use core::ffi::{c_char, c_double, c_int, c_uchar, c_void};
use core::marker::{PhantomData, PhantomPinned};

pub type bart_status = i32;
pub const BART_OK: bart_status = 0;
/// an argument is wrong
pub const BART_INVALID: bart_status = 1;
/// something else went wrong, such as a lack of memory
pub const BART_FAILED: bart_status = 2;
/// the progress function, the interrupt function or the stop flag asked to stop
pub const BART_INTERRUPTED: bart_status = 3;

/// for `s_sq_y`
pub const BART_OLS: i32 = 0;
/// for `s_sq_y`
pub const BART_VARIANCE: i32 = 1;
/// for `s_sq_y`
pub const BART_OLS_DF: i32 = 2;

/// for `response_transform`
pub const BART_TRANSFORM_NONE: i32 = 0;
/// for `response_transform`
pub const BART_TRANSFORM_LOG: i32 = 1;

macro_rules! opaque {
    ($($name:ident)*) => {$(
        #[repr(C)]
        pub struct $name {
            _data: [u8; 0],
            _marker: PhantomData<(*mut u8, PhantomPinned)>,
        }
    )*};
}
opaque!(bart_table bart_model bart_stop bart_figure bart_wrapper bart_results bart_multiclass bart_extended bart_bcf bart_build);

/// Always start from [`bart_options_default`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_options {
    pub size: usize,
    pub classification: i32,
    pub num_trees: i32,
    pub num_burn_in: i32,
    pub num_samples: i32,
    pub alpha: c_double,
    pub beta: c_double,
    pub k: c_double,
    pub q: c_double,
    pub nu: c_double,
    pub mh_prob_steps: [c_double; 3],
    pub num_chains: i32,
    pub thin: i32,
    pub num_cuts: i32,
    pub dispersed_starts: i32,
    pub change_any_node: i32,
    pub sample_k: i32,
    pub sparse: i32,
    pub num_warm_start: i32,
    pub factor_orders: i32,
    pub use_missing_data: i32,
    pub missing_indicators: i32,
    pub s_sq_y: i32,
    pub sig_sq_est: c_double,
    pub has_seed: i32,
    pub seed: i32,
    pub cov_prior_vec: *const c_double,
    pub num_interaction_groups: i32,
    pub interaction_group_starts: *const i32,
    pub interaction_columns: *const i32,
    /// added in 2.3.0
    pub keep_leaf_y_avg: i32,
    pub response_transform: i32,
    /// added in 2.4.0
    pub quantile: c_double,
    pub nonparametric_errors: i32,
    pub error_prior_nu: c_double,
    pub error_prior_q: c_double,
    pub error_prior_mean_scale: c_double,
    pub error_prior_max_clusters: c_double,
    pub error_prior_power: c_double,
    pub error_prior_concentration: c_double,
}

#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_grid {
    pub num_points: i32,
    pub k: *const c_double,
    pub q: *const c_double,
    pub nu: *const c_double,
    pub alpha: *const c_double,
    pub num_trees: *const i32,
}

/// Kinds of model (`bart_kind_of`)
pub const BART_KIND_REGRESSION: i32 = 1;
pub const BART_KIND_CLASSIFICATION: i32 = 2;
pub const BART_KIND_CAUSAL: i32 = 10;
pub const BART_KIND_SURVIVAL: i32 = 11;
pub const BART_KIND_COMPETING_RISKS: i32 = 12;
pub const BART_KIND_RECURRENT: i32 = 13;
pub const BART_KIND_HURDLE: i32 = 14;
pub const BART_KIND_COUNT: i32 = 15;

pub const BART_KIND_MULTICLASS_SEQUENTIAL: i32 = 20;
pub const BART_KIND_MULTICLASS_PROBIT_INDEPENDENT: i32 = 21;
pub const BART_KIND_MULTICLASS_PROBIT: i32 = 22;
pub const BART_KIND_MULTICLASS_LOGIT: i32 = 23;

pub const BART_KIND_LINEAR_PART: i32 = 30;
pub const BART_KIND_RANDOM_INTERCEPTS: i32 = 31;
pub const BART_KIND_ORDINAL: i32 = 32;
pub const BART_KIND_HETEROSKEDASTIC: i32 = 33;
pub const BART_KIND_BCF: i32 = 34;
pub const BART_KIND_CENSORED: i32 = 35;
pub const BART_KIND_LOG_RESPONSE: i32 = 36;
pub const BART_KIND_QUANTILE: i32 = 37;
pub const BART_KIND_NONPARAMETRIC_ERRORS: i32 = 38;

/// the tests of the assumptions about the noise
pub const BART_TEST_BREUSCH_PAGAN: i32 = 0;
pub const BART_TEST_WHITE: i32 = 1;
pub const BART_TEST_BART: i32 = 2;
pub const BART_TEST_LJUNG_BOX: i32 = 3;
pub const BART_TEST_DURBIN_WATSON: i32 = 4;
pub const BART_TEST_BART_ORDER: i32 = 5;
pub const BART_TEST_GROUPS: i32 = 6;
pub const BART_TEST_BART_GROUPS: i32 = 7;
pub const BART_TEST_MORANS_I: i32 = 8;
pub const BART_TEST_BART_COORDINATES: i32 = 9;
pub const BART_TEST_SHAPIRO_WILK: i32 = 10;
pub const BART_TEST_T_TEST_MEAN_ZERO: i32 = 11;

/// for `bart_multiclass_options::method`
pub const BART_MULTICLASS_SEQUENTIAL: i32 = 0;
pub const BART_MULTICLASS_PROBIT_INDEPENDENT: i32 = 1;
pub const BART_MULTICLASS_PROBIT: i32 = 2;
pub const BART_MULTICLASS_LOGIT: i32 = 3;

/// The options of multiclass classification. Always start from [`bart_multiclass_options_default`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_multiclass_options {
    pub size: usize,
    pub method: i32,
    pub class_order: *const i32,
    pub num_class_order: i32,
    pub reference_class: i32,
    pub gamma_variance: c_double,
    pub phi_df: c_double,
    pub phi_scale: c_double,
    pub num_mc: i32,
}

/// for `bart_wrapper_options::propensity`
pub const BART_PROPENSITY_NONE: i32 = 0;
pub const BART_PROPENSITY_ESTIMATED: i32 = 1;
pub const BART_PROPENSITY_GIVEN: i32 = 2;

/// The options of the models built on the existing fits. Always start from [`bart_wrapper_options_default`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_wrapper_options {
    pub size: usize,
    pub conf_level: c_double,
    pub added_weights: *const c_double,
    pub num_added_weights: i32,
    pub binary: i32,
    pub propensity: i32,
    pub propensity_scores: *const c_double,
    pub overlap_chisq: i32,
    pub overlap_cut: c_double,
    pub exclude_flagged: i32,
    pub event_level: *const c_char,
    pub num_time_points: i32,
    pub log_transform: i32,
    pub negative_binomial: i32,
    pub exposure: *const c_double,
    pub prior_sd: c_double,
    pub dispersion_prior: [c_double; 2],
    pub sparse_covariates_only: i32,
}

/// for the losses of cross-validation: `bart_k_fold_cv` and `bart_cv_options::loss`
pub const BART_LOSS_BRIER: i32 = 0;
pub const BART_LOSS_LOG: i32 = 1;
pub const BART_LOSS_MISCLASSIFICATION: i32 = 2;
/// ordinal responses only, whose default it is in R
pub const BART_LOSS_RPS: i32 = 3;
/// this and the next: regression only, where the first three mean that none is given
pub const BART_LOSS_RMSE: i32 = 4;
/// minus the mean log predictive density of the held-out responses
pub const BART_LOSS_LOG_DENSITY: i32 = 5;

/// for `summarize_posterior_via` of `bart_predict_via`, `bart_extended_predict_via` and `bart_k_fold_cv_via`
pub const BART_SUMMARIZE_VIA_MEAN: i32 = 0;
pub const BART_SUMMARIZE_VIA_MEDIAN: i32 = 1;
pub const BART_SUMMARIZE_VIA_MODE: i32 = 2;

/// for `bart_cv_options::search`
pub const BART_SEARCH_GRID: i32 = 0;
pub const BART_SEARCH_RANDOM: i32 = 1;
pub const BART_SEARCH_HALVING: i32 = 2;
pub const BART_SEARCH_BAYESOPT: i32 = 3;

/// The arguments of the checks of fitted models ([`bart_check_calibration`] and its relatives). Always start from [`bart_check_options_default`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_check_options {
    pub size: usize,
    pub new_data: *const bart_table,
    pub new_y: *const c_double,
    pub num_new_y: i32,
    pub new_exposure: *const c_double,
    pub num_new_exposure: i32,
    pub new_y_upper: *const c_double,
    pub num_new_y_upper: i32,
    pub new_time: *const c_double,
    pub num_new_time: i32,
    pub new_event: *const i32,
    pub num_new_event: i32,
    pub k_folds: c_double,
    pub folds_vec: *const i32,
    pub num_folds_vec: i32,
    pub conf_level: c_double,
    pub has_seed: i32,
    pub seed: i32,
    pub num_bins: i32,
    pub statistics: *const *const c_char,
    pub statistic_names: *const *const c_char,
    pub num_statistics: i32,
    pub out_of_fold: i32,
    pub num_draws: i32,
    pub times: *const c_double,
    pub num_times: i32,
    pub num_groups: i32,
    pub log_scale: i32,
    pub estimand: i32,
    pub model_propensity: i32,
    pub propensity: *const c_double,
    pub num_propensity: i32,
    pub search_in: *const bart_table,
    pub max_depth: i32,
    pub min_size: i32,
    pub num_sign_flips: i32,
    pub coverage_level: c_double,
}

/// What the model of a check is a pointer to: `bart_model`, `bart_extended`, `bart_multiclass`, `bart_wrapper` or `bart_bcf`
pub const BART_OF_MODEL: i32 = 0;
pub const BART_OF_EXTENDED: i32 = 1;
pub const BART_OF_MULTICLASS: i32 = 2;
pub const BART_OF_WRAPPER: i32 = 3;
pub const BART_OF_BCF: i32 = 4;

/// The arguments of R's `bartMachineCV()` besides those of the model. Always start from [`bart_cv_options_default`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_cv_options {
    pub size: usize,
    pub num_trees_cvs: *const i32,
    pub num_num_trees_cvs: i32,
    pub k_cvs: *const c_double,
    pub num_k_cvs: i32,
    pub nu_cvs: *const c_double,
    pub q_cvs: *const c_double,
    pub num_nu_q_cvs: i32,
    pub alpha_cvs: *const c_double,
    pub num_alpha_cvs: i32,
    pub num_cuts_cvs: *const i32,
    pub num_num_cuts_cvs: i32,
    pub folds: *const i32,
    pub num_folds: i32,
    pub search: i32,
    pub search_budget: i32,
    pub loss: i32,
    pub prob_rule: c_double,
    pub cv_chain_share: c_double,
    pub share_models: i32,
    pub sample_k_cvs: *const i32,
    pub num_sample_k_cvs: i32,
    pub sparse_cvs: *const i32,
    pub num_sparse_cvs: i32,
    pub heteroskedastic_cvs: *const i32,
    pub num_heteroskedastic_cvs: i32,
}

/// The parts of a model of `bart_fit_extended()` besides its trees. Always start from [`bart_extended_options_default`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_extended_options {
    pub size: usize,
    pub linear_covariates: *const *const c_char,
    pub num_linear_covariates: i32,
    pub random_intercepts: *const c_char,
    pub y_upper: *const c_double,
    pub heteroskedastic: i32,
    pub num_variance_trees: i32,
    pub ordinal_link: i32,
    pub prob_rule: c_double,
    pub variance_prior_sd: c_double,
}

/// The options of a Bayesian causal forest besides those of mu. Always start from [`bart_bcf_options_default`], which sets both.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct bart_bcf_options {
    pub size: usize,
    pub num_effect_trees: i32,
    pub effect_alpha: c_double,
    pub effect_beta: c_double,
    pub effect_k: c_double,
    pub propensity_scores: *const c_double,
    pub overlap_chisq: i32,
    pub overlap_cut: c_double,
    pub exclude_flagged: i32,
    pub conf_level: c_double,
    /// 1 (default): missing values of a covariate are predicted from the other covariates, also in new data; 0: they are refused
    pub impute: i32,
}

/// Return 0 to go on. It must not unwind.
pub type bart_progress = Option<unsafe extern "C" fn(share_done: c_double, user: *mut c_void) -> c_int>;
/// Return 0 to go on. It must not unwind.
pub type bart_interrupt = Option<unsafe extern "C" fn(user: *mut c_void) -> c_int>;

extern "C" {
    pub fn bart_last_error() -> *const c_char;
    pub fn bart_version() -> *const c_char;
    pub fn bart_regression_errors(y: *const c_double, prediction: *const c_double, n: i32, out: *mut c_double) -> bart_status;
    pub fn bart_quantile_errors(y: *const c_double, prediction: *const c_double, n: i32, quantile: c_double, out: *mut c_double) -> bart_status;
    pub fn bart_classification_errors(y: *const c_double, prob: *const c_double, n: i32, prob_rule: c_double, counts: *mut i32, out: *mut c_double)
        -> bart_status;
    pub fn bart_reduce(x: *const c_double, n: i32, m: i32, of_rows: i32, mean: i32, skip_nan: i32, out: *mut c_double) -> bart_status;

    pub fn bart_table_new(num_rows: i32) -> *mut bart_table;
    pub fn bart_table_free(table: *mut bart_table);
    pub fn bart_table_add_numbers(table: *mut bart_table, name: *const c_char, numbers: *const c_double) -> bart_status;
    pub fn bart_table_add_factor(
        table: *mut bart_table,
        name: *const c_char,
        codes: *const i32,
        levels: *const *const c_char,
        num_levels: i32,
    ) -> bart_status;

    pub fn bart_options_default(options: *mut bart_options, size: usize);

    pub fn bart_set_interrupt(stop: bart_interrupt, user: *mut c_void);
    pub fn bart_stop_new() -> *mut bart_stop;
    pub fn bart_stop_free(stop: *mut bart_stop);
    pub fn bart_stop_request(stop: *mut bart_stop);
    pub fn bart_stop_reset(stop: *mut bart_stop);
    pub fn bart_set_stop(stop: *const bart_stop);

    pub fn bart_fit(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_model,
    ) -> bart_status;
    pub fn bart_free(model: *mut bart_model);
    pub fn bart_replicates(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_models: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_model,
    ) -> bart_status;

    pub fn bart_save(model: *const bart_model, path: *const c_char) -> bart_status;
    pub fn bart_save_version(model: *const bart_model, path: *const c_char, version: i32) -> bart_status;
    pub fn bart_load(path: *const c_char, out: *mut *mut bart_model) -> bart_status;
    pub fn bart_serialize(model: *const bart_model, buffer: *mut c_uchar, size: *mut usize) -> bart_status;
    pub fn bart_serialize_version(model: *const bart_model, version: i32, buffer: *mut c_uchar, size: *mut usize) -> bart_status;
    pub fn bart_deserialize(buffer: *const c_uchar, size: usize, out: *mut *mut bart_model) -> bart_status;

    pub fn bart_num_labels(model: *const bart_model) -> i32;
    pub fn bart_label(model: *const bart_model, i: i32) -> *const c_char;
    pub fn bart_set_labels(model: *mut bart_model, labels: *const *const c_char) -> bart_status;

    pub fn bart_is_classification(model: *const bart_model) -> i32;
    pub fn bart_num_samples(model: *const bart_model) -> i32;
    pub fn bart_num_trees(model: *const bart_model) -> i32;
    pub fn bart_num_columns(model: *const bart_model) -> i32;
    pub fn bart_column_name(model: *const bart_model, column: i32) -> *const c_char;
    pub fn bart_column_num_levels(model: *const bart_model, column: i32) -> i32;
    pub fn bart_column_level(model: *const bart_model, column: i32, level: i32) -> *const c_char;
    pub fn bart_num_features(model: *const bart_model) -> i32;
    pub fn bart_feature_name(model: *const bart_model, feature: i32) -> *const c_char;

    pub fn bart_predict(model: *const bart_model, data: *const bart_table, num_threads: i32, out: *mut c_double) -> bart_status;
    pub fn bart_predict_via(
        model: *const bart_model,
        data: *const bart_table,
        summarize_posterior_via: i32,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_average_prediction(
        models: *const *const bart_model,
        num_models: i32,
        data: *const bart_table,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_posterior(model: *const bart_model, data: *const bart_table, num_threads: i32, out: *mut c_double) -> bart_status;
    pub fn bart_credible_intervals(
        model: *const bart_model,
        data: *const bart_table,
        conf_level: c_double,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_prediction_intervals(
        model: *const bart_model,
        data: *const bart_table,
        conf_level: c_double,
        num_draws_per_row: i32,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_partial_dependence(
        model: *const bart_model,
        data: *const bart_table,
        feature: i32,
        values: *const c_double,
        num_values: i32,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;

    pub fn bart_sigsqs(model: *const bart_model, out: *mut c_double) -> bart_status;
    pub fn bart_split_counts(model: *const bart_model, out: *mut i32) -> bart_status;
    pub fn bart_interaction_counts(model: *const bart_model, out: *mut i32) -> bart_status;
    pub fn bart_convergence(model: *const bart_model, out: *mut c_double) -> bart_status;

    pub fn bart_cross_validate(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        grid: *const bart_grid,
        fold: *const i32,
        num_folds: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_permutation_test(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        columns: *const i32,
        num_columns: i32,
        num_permutations: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        fit: *mut c_double,
        permuted_fits: *mut c_double,
        p_value: *mut c_double,
    ) -> bart_status;
    pub fn bart_count_features(data: *const bart_table, options: *const bart_options, out: *mut i32) -> bart_status;
    pub fn bart_select_variables(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_replicates: i32,
        num_permutations: i32,
        num_trees: i32,
        alpha: c_double,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        inclusion: *mut c_double,
        chosen: *mut i32,
    ) -> bart_status;

    pub fn bart_tree_shapes(model: *const bart_model, depths: *mut i32, num_nodes: *mut i32) -> bart_status;
    pub fn bart_num_iterations(model: *const bart_model) -> i32;
    pub fn bart_num_chains(model: *const bart_model) -> i32;
    pub fn bart_num_burn_in(model: *const bart_model) -> i32;
    pub fn bart_sigsq_record(model: *const bart_model, out: *mut c_double) -> bart_status;
    pub fn bart_acceptance_record(model: *const bart_model, out: *mut c_double) -> bart_status;

    pub fn bart_feature_names_of(data: *const bart_table, options: *const bart_options, names: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_replicate_inclusion(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_replicates: i32,
        count_trees: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_replicate_interactions(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_replicates: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        mean: *mut c_double,
        sd: *mut c_double,
    ) -> bart_status;
    pub fn bart_rmse_by_num_trees(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        tree_counts: *const i32,
        num_tree_counts: i32,
        num_replicates: i32,
        in_sample: i32,
        holdout_share: c_double,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_select_variables_with_cutoffs(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_replicates: i32,
        num_permutations: i32,
        num_trees: i32,
        alpha: c_double,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        inclusion: *mut c_double,
        chosen: *mut i32,
        local_cutoffs: *mut c_double,
        global_max_cutoff: *mut c_double,
        global_se_cutoffs: *mut c_double,
    ) -> bart_status;

    pub fn bart_figure_free(figure: *mut bart_figure);
    pub fn bart_figure_render(figure: *const bart_figure, width: i32, height: i32, scale: c_double, out: *mut u8) -> bart_status;
    pub fn bart_figure_png(figure: *const bart_figure, width: i32, height: i32, scale: c_double, buffer: *mut u8, size: *mut usize) -> bart_status;
    pub fn bart_summary(
        model: *const bart_model,
        label_1: *const c_char,
        label_0: *const c_char,
        prob_rule: c_double,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_num_rows(model: *const bart_model) -> i32;
    // the shared layer's functions of R's diagnostics and printed outputs (declared; the safe crate does not wrap them yet)
    pub fn bart_convergence_diagnostics(
        model: *const bart_model,
        training: *const bart_table,
        num_rows: i32,
        rows: *const i32,
        rhat_threshold: c_double,
        geweke_frac1: c_double,
        geweke_frac2: c_double,
        geweke_z_threshold: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_convergence_text(diagnostics: *const bart_results, max_rows_shown: i32, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_linearity_test(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        num_permutations: i32,
        stop_after: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        fit: *mut c_double,
        permuted_fits: *mut c_double,
        num_done: *mut i32,
        p_value: *mut c_double,
    ) -> bart_status;
    pub fn bart_leaves(model: *const bart_model, data: *const bart_table, out: *mut i32) -> bart_status;
    pub fn bart_model_matrix(data: *const bart_table, options: *const bart_options, out: *mut c_double) -> bart_status;
    pub fn bart_multiclass_summary(model: *const bart_multiclass, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_node_table(model: *const bart_model, training: *const bart_table, sample: i32, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_ols_residuals(data: *const bart_table, y: *const c_double, out: *mut c_double) -> bart_status;
    pub fn bart_permutation_stop_after(stop_alpha: c_double, num_permutations: i32, out: *mut i32) -> bart_status;
    pub fn bart_permutation_test_ex(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        columns: *const i32,
        num_columns: i32,
        num_permutations: i32,
        stop_after: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        fit: *mut c_double,
        permuted_fits: *mut c_double,
        num_done: *mut i32,
        p_value: *mut c_double,
    ) -> bart_status;
    pub fn bart_projection_weights(
        model: *const bart_model,
        training: *const bart_table,
        new_data: *const bart_table,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_same_leaf(model: *const bart_model, training: *const bart_table, new_data: *const bart_table, out: *mut u8) -> bart_status;
    pub fn bart_wrapper_summary_text(model: *const bart_wrapper, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_figure_json(figure: *const bart_figure, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_png_of(rgba: *const u8, width: i32, height: i32, buffer: *mut u8, size: *mut usize) -> bart_status;
    pub fn bart_plot_residuals_qq(residuals: *const c_double, n: i32, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_residuals_vs(x: *const c_double, residuals: *const c_double, n: i32, x_is_fitted: i32, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_sigsqs(model: *const bart_model, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_acceptance(model: *const bart_model, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_tree_num_nodes(model: *const bart_model, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_tree_depths(model: *const bart_model, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_y_vs_yhat(
        y: *const c_double,
        y_hat: *const c_double,
        lower: *const c_double,
        upper: *const c_double,
        n: i32,
        intervals: i32,
        conf_level: c_double,
        in_sample: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_sigsq_histogram(model: *const bart_model, conf_level: c_double, sigma: i32, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_plot_var_importance(
        features: *const *const c_char,
        mean: *const c_double,
        sd: *const c_double,
        num_features: i32,
        num_replicates: i32,
        num_plot: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_interactions(
        features: *const *const c_char,
        mean: *const c_double,
        sd: *const c_double,
        num_features: i32,
        num_replicates: i32,
        num_plot: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_partial_dependence(
        values: *const c_double,
        num_values: i32,
        averages: *const c_double,
        num_samples: i32,
        conf_level: c_double,
        feature: *const c_char,
        classification: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_rmse_by_num_trees(
        tree_counts: *const i32,
        num_tree_counts: i32,
        rmses: *const c_double,
        num_replicates: i32,
        in_sample: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_permutation_test(
        fit: c_double,
        permuted_fits: *const c_double,
        num_permutations: i32,
        p_value: c_double,
        classification: i32,
        num_rows: i32,
        title: *const c_char,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_variable_selection(
        features: *const *const c_char,
        num_features: i32,
        inclusion: *const c_double,
        chosen: *const i32,
        local_cutoffs: *const c_double,
        global_max_cutoff: c_double,
        global_se_cutoffs: *const c_double,
        num_plot: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_print_tree_illustrations(model: *const bart_model, directory: *const c_char, progress: bart_progress, user: *mut c_void) -> bart_status;
    pub fn bart_tree_illustration(model: *const bart_model, sample: i32, buffer: *mut u8, size: *mut usize) -> bart_status;
    pub fn bart_tree_layout_json(model: *const bart_model, sample: i32, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_tree_illustrations_message(model: *const bart_model, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_shapiro_wilk(x: *const c_double, n: i32, w: *mut c_double, p_value: *mut c_double) -> bart_status;

    pub fn bart_results_free(results: *mut bart_results);
    pub fn bart_results_count(results: *const bart_results) -> i32;
    pub fn bart_results_name(results: *const bart_results, i: i32) -> *const c_char;
    pub fn bart_results_index(results: *const bart_results, name: *const c_char) -> i32;
    pub fn bart_results_num_dims(results: *const bart_results, i: i32) -> i32;
    pub fn bart_results_dim(results: *const bart_results, i: i32, dim: i32) -> i64;
    pub fn bart_results_length(results: *const bart_results, i: i32) -> i64;
    pub fn bart_results_values(results: *const bart_results, i: i32) -> *const c_double;

    pub fn bart_wrapper_options_default(options: *mut bart_wrapper_options, size: usize);
    pub fn bart_fit_causal(
        covariates: *const bart_table,
        treatment: *const c_double,
        y: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_wrapper,
    ) -> bart_status;
    pub fn bart_fit_events(
        covariates: *const bart_table,
        time: *const c_double,
        event: *const i32,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_wrapper,
    ) -> bart_status;
    pub fn bart_fit_recurrent(
        covariates: *const bart_table,
        offsets: *const i32,
        event_times: *const c_double,
        end_time: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_wrapper,
    ) -> bart_status;
    pub fn bart_fit_hurdle(
        covariates: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_wrapper,
    ) -> bart_status;
    pub fn bart_fit_count(
        covariates: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_wrapper,
    ) -> bart_status;
    pub fn bart_wrapper_free(model: *mut bart_wrapper);
    pub fn bart_wrapper_save(model: *const bart_wrapper, path: *const c_char) -> bart_status;
    pub fn bart_wrapper_load(path: *const c_char, out: *mut *mut bart_wrapper) -> bart_status;
    pub fn bart_wrapper_serialize(model: *const bart_wrapper, buffer: *mut c_uchar, size: *mut usize) -> bart_status;
    pub fn bart_wrapper_deserialize(buffer: *const c_uchar, size: usize, out: *mut *mut bart_wrapper) -> bart_status;
    pub fn bart_kind_of(buffer: *const c_uchar, size: usize, kind: *mut i32) -> bart_status;
    pub fn bart_kind_of_file(path: *const c_char, kind: *mut i32) -> bart_status;
    pub fn bart_kind_name(kind: i32) -> *const c_char;
    pub fn bart_wrapper_kind(model: *const bart_wrapper) -> i32;
    pub fn bart_wrapper_use_missing_data(model: *const bart_wrapper) -> i32;
    pub fn bart_wrapper_num_samples(model: *const bart_wrapper) -> i32;
    pub fn bart_wrapper_num_roles(model: *const bart_wrapper) -> i32;
    pub fn bart_wrapper_role(model: *const bart_wrapper, role: i32) -> *const c_char;
    pub fn bart_wrapper_num_trees(model: *const bart_wrapper, role: i32) -> i32;
    pub fn bart_wrapper_num_columns(model: *const bart_wrapper) -> i32;
    pub fn bart_wrapper_column_name(model: *const bart_wrapper, column: i32) -> *const c_char;
    pub fn bart_wrapper_column_num_levels(model: *const bart_wrapper, column: i32) -> i32;
    pub fn bart_wrapper_column_level(model: *const bart_wrapper, column: i32, level: i32) -> *const c_char;
    pub fn bart_wrapper_num_features(model: *const bart_wrapper) -> i32;
    pub fn bart_wrapper_feature_name(model: *const bart_wrapper, feature: i32) -> *const c_char;
    pub fn bart_wrapper_event_level(model: *const bart_wrapper) -> *const c_char;
    pub fn bart_wrapper_summary(model: *const bart_wrapper, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_wrapper_fit_results(model: *const bart_wrapper, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_wrapper_causal_effects(
        model: *const bart_wrapper,
        covariates: *const bart_table,
        propensity_scores: *const c_double,
        conf_level: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_wrapper_event_curves(
        model: *const bart_wrapper,
        covariates: *const bart_table,
        horizon: c_double,
        conf_level: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_wrapper_hazard_ratio(
        model: *const bart_wrapper,
        rows_1: *const bart_table,
        rows_0: *const bart_table,
        event: i32,
        conf_level: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_wrapper_recurrent(
        model: *const bart_wrapper,
        covariates: *const bart_table,
        offsets: *const i32,
        event_times: *const c_double,
        end_time: *const c_double,
        conf_level: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_wrapper_hurdle(
        model: *const bart_wrapper,
        covariates: *const bart_table,
        conf_level: c_double,
        seed: *const i32,
        keep_draws: i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_wrapper_count(
        model: *const bart_wrapper,
        covariates: *const bart_table,
        exposure: *const c_double,
        conf_level: c_double,
        keep_draws: i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;

    pub fn bart_multiclass_options_default(options: *mut bart_multiclass_options, size: usize);
    pub fn bart_fit_multiclass(
        data: *const bart_table,
        y: *const i32,
        class_labels: *const *const c_char,
        num_classes: i32,
        options: *const bart_options,
        multiclass_options: *const bart_multiclass_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_multiclass,
    ) -> bart_status;
    pub fn bart_multiclass_free(model: *mut bart_multiclass);
    pub fn bart_multiclass_save(model: *const bart_multiclass, path: *const c_char) -> bart_status;
    pub fn bart_multiclass_load(path: *const c_char, out: *mut *mut bart_multiclass) -> bart_status;
    pub fn bart_multiclass_serialize(model: *const bart_multiclass, buffer: *mut c_uchar, size: *mut usize) -> bart_status;
    pub fn bart_multiclass_deserialize(buffer: *const c_uchar, size: usize, out: *mut *mut bart_multiclass) -> bart_status;
    pub fn bart_multiclass_kind(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_method(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_num_classes(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_class_label(model: *const bart_multiclass, k: i32) -> *const c_char;
    pub fn bart_multiclass_num_samples(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_num_trees(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_class_order(model: *const bart_multiclass, out: *mut i32) -> i32;
    pub fn bart_multiclass_reference_class(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_num_columns(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_column_name(model: *const bart_multiclass, column: i32) -> *const c_char;
    pub fn bart_multiclass_column_num_levels(model: *const bart_multiclass, column: i32) -> i32;
    pub fn bart_multiclass_column_level(model: *const bart_multiclass, column: i32, level: i32) -> *const c_char;
    pub fn bart_multiclass_num_features(model: *const bart_multiclass) -> i32;
    pub fn bart_multiclass_feature_name(model: *const bart_multiclass, feature: i32) -> *const c_char;
    pub fn bart_multiclass_probabilities(
        model: *const bart_multiclass,
        data: *const bart_table,
        num_threads: i32,
        mean: *mut c_double,
        draws: *mut c_double,
    ) -> bart_status;
    pub fn bart_multiclass_credible_intervals(
        model: *const bart_multiclass,
        data: *const bart_table,
        conf_level: c_double,
        num_threads: i32,
        intervals: *mut c_double,
    ) -> bart_status;
    pub fn bart_multiclass_fit_results(model: *const bart_multiclass, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_multiclass_errors(y: *const i32, prob: *const c_double, num_rows: i32, num_classes: i32, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_multiclass_covariances(model: *const bart_multiclass, out: *mut c_double) -> bart_status;

    pub fn bart_fit_messages(
        data: *const bart_table,
        options: *const bart_options,
        target_level: *const c_char,
        integer_response: i32,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_permutations_warning(num_permutations: i32, alpha: c_double, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_unreliable_means_warning(num_unreliable: i32, num_rows: i32, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_new_data_warning(model: *const bart_model, data: *const bart_table, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_wrapper_new_data_warning(
        model: *const bart_wrapper,
        covariates: *const bart_table,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_multiclass_new_data_warning(
        model: *const bart_multiclass,
        data: *const bart_table,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_multiclass_fit_messages(
        num_classes: i32,
        multiclass_options: *const bart_multiclass_options,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_k_fold_cv(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        grid: *const bart_grid,
        fold: *const i32,
        num_folds: i32,
        loss: i32,
        prob_rule: c_double,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_cv_options_default(options: *mut bart_cv_options, size: usize);
    pub fn bart_fit_cv(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_model,
        stats: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_cv_messages(
        options: *const bart_options,
        cv_options: *const bart_cv_options,
        stats: *const bart_results,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_fit_multiclass_cv(
        data: *const bart_table,
        y: *const i32,
        class_labels: *const *const c_char,
        num_classes: i32,
        options: *const bart_options,
        multiclass_options: *const bart_multiclass_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_multiclass,
        stats: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_multiclass_cv_messages(
        options: *const bart_options,
        multiclass_options: *const bart_multiclass_options,
        cv_options: *const bart_cv_options,
        stats: *const bart_results,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_select_variables_cv(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        fold: *const i32,
        num_folds: i32,
        num_replicates: i32,
        num_permutations: i32,
        num_trees: i32,
        alpha: c_double,
        num_trees_final: i32,
        prob_rule: c_double,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_inclusion_counts(model: *const bart_model, count_trees: i32, out: *mut i32) -> bart_status;
    pub fn bart_inclusion_shares(model: *const bart_model, count_trees: i32, out: *mut c_double) -> bart_status;
    pub fn bart_split_probabilities(model: *const bart_model, out: *mut c_double) -> bart_status;
    pub fn bart_split_concentrations(model: *const bart_model, out: *mut c_double) -> bart_status;
    pub fn bart_scaled_projection_weights(
        model: *const bart_model,
        training: *const bart_table,
        y: *const c_double,
        new_data: *const bart_table,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_multiclass_convergence_diagnostics(
        model: *const bart_multiclass,
        training: *const bart_table,
        num_rows: i32,
        rows: *const i32,
        rhat_threshold: c_double,
        geweke_frac1: c_double,
        geweke_frac2: c_double,
        geweke_z_threshold: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_multiclass_convergence_text(
        model: *const bart_multiclass,
        diagnostics: *const bart_results,
        max_rows_shown: i32,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;

    pub fn bart_extended_options_default(options: *mut bart_extended_options, size: usize);
    pub fn bart_fit_extended_cv(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_extended,
        stats: *mut *mut bart_results,
    ) -> bart_status;
    /// One of `*model` and `*extended` is set, the other NULL
    pub fn bart_fit_regression_cv(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        model: *mut *mut bart_model,
        extended: *mut *mut bart_extended,
        stats: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_regression_k_fold_cv(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        grid: *const bart_grid,
        fold: *const i32,
        num_folds: i32,
        loss: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_k_fold_cv_via(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        grid: *const bart_grid,
        fold: *const i32,
        num_folds: i32,
        loss: i32,
        prob_rule: c_double,
        summarize_posterior_via: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_fit_extended(
        data: *const bart_table,
        y: *const c_double,
        labels: *const *const c_char,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_extended,
    ) -> bart_status;
    pub fn bart_fit_ordinal(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_extended,
    ) -> bart_status;
    pub fn bart_extended_free(model: *mut bart_extended);
    pub fn bart_extended_save(model: *const bart_extended, path: *const c_char) -> bart_status;
    pub fn bart_extended_load(path: *const c_char, out: *mut *mut bart_extended) -> bart_status;
    pub fn bart_extended_serialize(model: *const bart_extended, buffer: *mut c_uchar, size: *mut usize) -> bart_status;
    pub fn bart_extended_deserialize(buffer: *const c_uchar, size: usize, out: *mut *mut bart_extended) -> bart_status;
    pub fn bart_extended_kind(model: *const bart_extended) -> i32;
    pub fn bart_extended_is_classification(model: *const bart_extended) -> i32;
    pub fn bart_extended_is_censored(model: *const bart_extended) -> i32;
    pub fn bart_extended_is_heteroskedastic(model: *const bart_extended) -> i32;
    pub fn bart_extended_is_log_response(model: *const bart_extended) -> i32;
    pub fn bart_extended_quantile(model: *const bart_extended) -> c_double;
    pub fn bart_extended_prior_k(model: *const bart_extended) -> c_double;
    pub fn bart_extended_has_nonparametric_errors(model: *const bart_extended) -> i32;
    pub fn bart_extended_num_samples(model: *const bart_extended) -> i32;
    pub fn bart_extended_num_labels(model: *const bart_extended) -> i32;
    pub fn bart_extended_label(model: *const bart_extended, i: i32) -> *const c_char;
    pub fn bart_extended_num_linear_covariates(model: *const bart_extended) -> i32;
    pub fn bart_extended_linear_covariate(model: *const bart_extended, i: i32) -> *const c_char;
    pub fn bart_extended_random_intercepts(model: *const bart_extended) -> *const c_char;
    pub fn bart_extended_num_groups(model: *const bart_extended) -> i32;
    pub fn bart_extended_group(model: *const bart_extended, i: i32) -> *const c_char;
    pub fn bart_extended_trees(model: *const bart_extended, out: *mut *mut bart_model) -> bart_status;
    pub fn bart_extended_predict(
        model: *const bart_extended,
        data: *const bart_table,
        conf_level: c_double,
        keep_draws: i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_extended_predict_via(
        model: *const bart_extended,
        data: *const bart_table,
        conf_level: c_double,
        keep_draws: i32,
        summarize_posterior_via: i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_extended_convergence_diagnostics(
        model: *const bart_extended,
        training: *const bart_table,
        num_rows: i32,
        rows: *const i32,
        rhat_threshold: c_double,
        geweke_frac1: c_double,
        geweke_frac2: c_double,
        geweke_z_threshold: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_extended_linear_part(model: *const bart_extended, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_extended_cutpoints(model: *const bart_extended, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_extended_error_density(
        model: *const bart_extended,
        grid: *const c_double,
        num_points: i32,
        conf_level: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_extended_aft_survival(
        model: *const bart_extended,
        data: *const bart_table,
        times: *const c_double,
        num_times: i32,
        log_scale: i32,
        horizon: c_double,
        conf_level: c_double,
        keep_draws: i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_extended_fit_results(model: *const bart_extended, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_extended_summary(model: *const bart_extended, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_extended_new_data_warning(model: *const bart_extended, data: *const bart_table, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_bcf_options_default(options: *mut bart_options, options_size: usize, bcf_options: *mut bart_bcf_options, bcf_options_size: usize);
    pub fn bart_fit_bcf(
        covariates: *const bart_table,
        treatment: *const c_double,
        y: *const c_double,
        options: *const bart_options,
        bcf_options: *const bart_bcf_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_bcf,
    ) -> bart_status;
    pub fn bart_bcf_free(model: *mut bart_bcf);
    pub fn bart_bcf_save(model: *const bart_bcf, path: *const c_char) -> bart_status;
    pub fn bart_bcf_load(path: *const c_char, out: *mut *mut bart_bcf) -> bart_status;
    pub fn bart_bcf_serialize(model: *const bart_bcf, buffer: *mut c_uchar, size: *mut usize) -> bart_status;
    pub fn bart_bcf_deserialize(buffer: *const c_uchar, size: usize, out: *mut *mut bart_bcf) -> bart_status;
    pub fn bart_bcf_num_samples(model: *const bart_bcf) -> i32;
    pub fn bart_bcf_num_trees(model: *const bart_bcf) -> i32;
    pub fn bart_bcf_num_effect_trees(model: *const bart_bcf) -> i32;
    pub fn bart_bcf_estimated_propensity(model: *const bart_bcf) -> i32;
    pub fn bart_bcf_num_columns(model: *const bart_bcf) -> i32;
    pub fn bart_bcf_column_name(model: *const bart_bcf, column: i32) -> *const c_char;
    pub fn bart_bcf_column_num_levels(model: *const bart_bcf, column: i32) -> i32;
    pub fn bart_bcf_column_level(model: *const bart_bcf, column: i32, level: i32) -> *const c_char;
    pub fn bart_bcf_results(model: *const bart_bcf, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_bcf_fit_results(model: *const bart_bcf, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_bcf_effects(
        model: *const bart_bcf,
        covariates: *const bart_table,
        propensity_scores: *const c_double,
        conf_level: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_bcf_summary_text(model: *const bart_bcf, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_bcf_fit_warning(model: *const bart_bcf, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_wrapper_fit_warning(model: *const bart_wrapper, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_bcf_new_data_warning(model: *const bart_bcf, covariates: *const bart_table, buffer: *mut c_char, size: *mut usize) -> bart_status;

    pub fn bart_summary_values(model: *const bart_model, prob_rule: c_double, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_extended_summary_values(model: *const bart_extended, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_multiclass_summary_values(model: *const bart_multiclass, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_held_out_errors(
        model: *const bart_model,
        data: *const bart_table,
        y: *const c_double,
        prob_rule: c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_extended_held_out_errors(
        model: *const bart_extended,
        data: *const bart_table,
        y: *const c_double,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_multiclass_held_out_errors(
        model: *const bart_multiclass,
        data: *const bart_table,
        y: *const i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_summary_with_held_out(summary: *const c_char, held_out: *const bart_results, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_summarize_draws(draws: *const c_double, n: i32, num_draws: i32, conf_level: c_double, out: *mut c_double) -> bart_status;
    pub fn bart_extended_fit_messages(
        data: *const bart_table,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        ordinal: i32,
        target_level: *const c_char,
        integer_response: i32,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_bcf_fit_messages(bcf_options: *const bart_bcf_options, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_build_info(buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_set_gpu(choice: *const c_char) -> bart_status;
    pub fn bart_gpu_status(buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_gpu_devices(buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_assumption_test_name(test: i32) -> *const c_char;
    pub fn bart_assumption_test_structure(test: i32) -> *const c_char;
    pub fn bart_check_homoskedasticity(
        model: *const bart_model,
        training: *const bart_table,
        tests: *const i32,
        num_tests: i32,
        num_folds: i32,
        num_permutations: i32,
        num_trees: i32,
        seed: *const i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_independence(
        model: *const bart_model,
        order: *const c_double,
        group: *const i32,
        coordinates: *const c_double,
        num_coordinates: i32,
        tests: *const i32,
        num_tests: i32,
        max_lag: i32,
        k_neighbors: i32,
        num_permutations: i32,
        bart_permutations: i32,
        num_trees: i32,
        seed: *const i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_error_normality(model: *const bart_model, out: *mut *mut bart_results) -> bart_status;

    pub fn bart_multiclass_partial_dependence(
        model: *const bart_multiclass,
        data: *const bart_table,
        feature: i32,
        values: *const c_double,
        num_values: i32,
        num_threads: i32,
        out: *mut c_double,
    ) -> bart_status;
    pub fn bart_multiclass_inclusion(model: *const bart_multiclass, count_trees: i32, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_multiclass_permutation_test(
        data: *const bart_table,
        y: *const i32,
        class_labels: *const *const c_char,
        num_classes: i32,
        options: *const bart_options,
        multiclass_options: *const bart_multiclass_options,
        columns: *const i32,
        num_columns: i32,
        num_permutations: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        fit: *mut c_double,
        permuted_fits: *mut c_double,
        p_value: *mut c_double,
    ) -> bart_status;
    pub fn bart_plot_multiclass_partial_dependence(
        values: *const c_double,
        num_values: i32,
        averages: *const c_double,
        num_samples: i32,
        class_labels: *const *const c_char,
        num_classes: i32,
        conf_level: c_double,
        feature: *const c_char,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_multiclass_var_importance(
        features: *const *const c_char,
        mean: *const c_double,
        num_features: i32,
        num_plot: i32,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_plot_multiclass_permutation_test(
        fit: c_double,
        permuted_fits: *const c_double,
        num_permutations: i32,
        p_value: c_double,
        title: *const c_char,
        out: *mut *mut bart_figure,
    ) -> bart_status;
    pub fn bart_ordinal_k_fold_cv(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        grid: *const bart_grid,
        fold: *const i32,
        num_folds: i32,
        loss: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_fit_ordinal_cv(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_extended,
        stats: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_ordinal_cv_messages(
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        cv_options: *const bart_cv_options,
        stats: *const bart_results,
        buffer: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_ordinal_permutation_test(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        columns: *const i32,
        num_columns: i32,
        num_permutations: i32,
        stop_after: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        fit: *mut c_double,
        permuted_fits: *mut c_double,
        num_done: *mut i32,
        p_value: *mut c_double,
    ) -> bart_status;
    pub fn bart_ordinal_feature_names_of(
        data: *const bart_table,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        names: *mut c_char,
        size: *mut usize,
    ) -> bart_status;
    pub fn bart_ordinal_replicate_inclusion(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_replicates: i32,
        count_trees: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_ordinal_replicate_interactions(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_replicates: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_ordinal_select_variables(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_replicates: i32,
        num_permutations: i32,
        num_trees: i32,
        alpha: c_double,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_ordinal_select_variables_cv(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        fold: *const i32,
        num_folds: i32,
        num_replicates: i32,
        num_permutations: i32,
        num_trees: i32,
        alpha: c_double,
        num_trees_final: i32,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_ordinal_partial_dependence(
        model: *const bart_extended,
        data: *const bart_table,
        feature: i32,
        values: *const c_double,
        num_values: i32,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_build_supported() -> i32;
    pub fn bart_fit_start(data: *const bart_table, y: *const c_double, options: *const bart_options, num_threads: i32, out: *mut *mut bart_build) -> bart_status;
    pub fn bart_fit_extended_start(
        data: *const bart_table,
        y: *const c_double,
        labels: *const *const c_char,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_ordinal_start(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_causal_start(
        covariates: *const bart_table,
        treatment: *const c_double,
        y: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_events_start(
        covariates: *const bart_table,
        time: *const c_double,
        event: *const i32,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_recurrent_start(
        covariates: *const bart_table,
        offsets: *const i32,
        event_times: *const c_double,
        end_time: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_hurdle_start(
        covariates: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_count_start(
        covariates: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        wrapper_options: *const bart_wrapper_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_bcf_start(
        covariates: *const bart_table,
        treatment: *const c_double,
        y: *const c_double,
        options: *const bart_options,
        bcf_options: *const bart_bcf_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_multiclass_start(
        data: *const bart_table,
        y: *const i32,
        class_labels: *const *const c_char,
        num_classes: i32,
        options: *const bart_options,
        multiclass_options: *const bart_multiclass_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_cv_start(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_extended_cv_start(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_regression_cv_start(
        data: *const bart_table,
        y: *const c_double,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_ordinal_cv_start(
        data: *const bart_table,
        level: *const i32,
        labels: *const *const c_char,
        num_labels: i32,
        options: *const bart_options,
        extended_options: *const bart_extended_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_fit_multiclass_cv_start(
        data: *const bart_table,
        y: *const i32,
        class_labels: *const *const c_char,
        num_classes: i32,
        options: *const bart_options,
        multiclass_options: *const bart_multiclass_options,
        cv_options: *const bart_cv_options,
        num_threads: i32,
        out: *mut *mut bart_build,
    ) -> bart_status;
    pub fn bart_build_free(build: *mut bart_build);
    pub fn bart_build_progress(build: *const bart_build, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_build_progress_convergence(build: *const bart_build, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_build_progress_draws(build: *const bart_build, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_plot_build(progress: *const bart_results, out: *mut *mut bart_figure) -> bart_status;
    pub fn bart_build_text(progress: *const bart_results, whole: i32, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_build_stop(build: *mut bart_build, was_running: *mut i32) -> bart_status;
    pub fn bart_build_stop_text(was_running: i32) -> *const c_char;
    pub fn bart_build_wait(build: *const bart_build, seconds: c_double, done: *mut i32) -> bart_status;
    pub fn bart_build_kind(build: *const bart_build) -> i32;
    pub fn bart_build_is_extended(build: *const bart_build) -> i32;
    pub fn bart_build_model(build: *const bart_build, out: *mut *mut bart_model) -> bart_status;
    pub fn bart_build_extended(build: *const bart_build, out: *mut *mut bart_extended) -> bart_status;
    pub fn bart_build_multiclass(build: *const bart_build, out: *mut *mut bart_multiclass) -> bart_status;
    pub fn bart_build_wrapper(build: *const bart_build, out: *mut *mut bart_wrapper) -> bart_status;
    pub fn bart_build_bcf(build: *const bart_build, out: *mut *mut bart_bcf) -> bart_status;
    pub fn bart_build_stats(build: *const bart_build, out: *mut *mut bart_results) -> bart_status;
    pub fn bart_plot_ordinal_permutation_test(
        fit: c_double,
        permuted_fits: *const c_double,
        num_permutations: i32,
        p_value: c_double,
        title: *const c_char,
        out: *mut *mut bart_figure,
    ) -> bart_status;

    pub fn bart_results_num_texts(results: *const bart_results, i: i32) -> i64;
    pub fn bart_results_text(results: *const bart_results, i: i32, j: i64) -> *const c_char;
    pub fn bart_check_options_default(options: *mut bart_check_options, size: usize);
    pub fn bart_check_calibration(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_log_predictive_density(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_posterior_predictive(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_finish_posterior_predictive(
        unfinished: *const bart_results,
        observed: *const c_double,
        replicated: *const c_double,
        num_functions: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_survival_predictions(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_causal_assumptions(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_systematic_error_regions(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        progress: bart_progress,
        user: *mut c_void,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_extrapolation(
        model_type: i32,
        model: *const c_void,
        training: *const bart_table,
        options: *const bart_check_options,
        num_threads: i32,
        out: *mut *mut bart_results,
    ) -> bart_status;
    pub fn bart_check_text(check: *const bart_results, digits: i32, buffer: *mut c_char, size: *mut usize) -> bart_status;
    pub fn bart_num_check_figures(check: *const bart_results) -> i32;
    pub fn bart_plot_check(check: *const bart_results, which: i32, out: *mut *mut bart_figure) -> bart_status;
}
