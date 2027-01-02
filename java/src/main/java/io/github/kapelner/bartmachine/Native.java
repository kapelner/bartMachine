package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.io.IOException;
import java.io.InputStream;
import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.Locale;

/** The functions of bindings/c/bart.h. Strings are UTF-8. */
final class Native {
    private Native() {}

    static final int OK = 0;
    static final int INVALID = 1;
    static final int INTERRUPTED = 3;

    /** bart_options; size_t is 64 bits on every platform that Java's linker supports. */
    static final MemoryLayout OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"),
            JAVA_INT.withName("classification"), JAVA_INT.withName("num_trees"), JAVA_INT.withName("num_burn_in"), JAVA_INT.withName("num_samples"),
            JAVA_DOUBLE.withName("alpha"), JAVA_DOUBLE.withName("beta"), JAVA_DOUBLE.withName("k"), JAVA_DOUBLE.withName("q"),
            JAVA_DOUBLE.withName("nu"),
            MemoryLayout.sequenceLayout(3, JAVA_DOUBLE).withName("mh_prob_steps"),
            JAVA_INT.withName("num_chains"), JAVA_INT.withName("thin"), JAVA_INT.withName("num_cuts"), JAVA_INT.withName("dispersed_starts"),
            JAVA_INT.withName("change_any_node"), JAVA_INT.withName("sample_k"), JAVA_INT.withName("sparse"), JAVA_INT.withName("num_warm_start"),
            JAVA_INT.withName("factor_orders"), JAVA_INT.withName("use_missing_data"), JAVA_INT.withName("missing_indicators"),
            JAVA_INT.withName("s_sq_y"),
            JAVA_DOUBLE.withName("sig_sq_est"),
            JAVA_INT.withName("has_seed"), JAVA_INT.withName("seed"),
            ADDRESS.withName("cov_prior_vec"),
            JAVA_INT.withName("num_interaction_groups"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("interaction_group_starts"), ADDRESS.withName("interaction_columns"),
            JAVA_INT.withName("keep_leaf_y_avg"), JAVA_INT.withName("response_transform"),
            // added in 2.4.0
            JAVA_DOUBLE.withName("quantile"), JAVA_INT.withName("nonparametric_errors"), MemoryLayout.paddingLayout(4),
            JAVA_DOUBLE.withName("error_prior_nu"), JAVA_DOUBLE.withName("error_prior_q"), JAVA_DOUBLE.withName("error_prior_mean_scale"),
            JAVA_DOUBLE.withName("error_prior_max_clusters"), JAVA_DOUBLE.withName("error_prior_power"),
            JAVA_DOUBLE.withName("error_prior_concentration"));

    /** bart_grid */
    static final MemoryLayout GRID = MemoryLayout.structLayout(
            JAVA_INT.withName("num_points"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("k"), ADDRESS.withName("q"), ADDRESS.withName("nu"), ADDRESS.withName("alpha"), ADDRESS.withName("num_trees"));

    /** bart_wrapper_options */
    static final MemoryLayout WRAPPER_OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"), JAVA_DOUBLE.withName("conf_level"), ADDRESS.withName("added_weights"),
            JAVA_INT.withName("num_added_weights"), JAVA_INT.withName("binary"), JAVA_INT.withName("propensity"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("propensity_scores"), JAVA_INT.withName("overlap_chisq"), MemoryLayout.paddingLayout(4),
            JAVA_DOUBLE.withName("overlap_cut"), JAVA_INT.withName("exclude_flagged"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("event_level"), JAVA_INT.withName("num_time_points"), JAVA_INT.withName("log_transform"),
            JAVA_INT.withName("negative_binomial"), MemoryLayout.paddingLayout(4), ADDRESS.withName("exposure"), JAVA_DOUBLE.withName("prior_sd"),
            MemoryLayout.sequenceLayout(2, JAVA_DOUBLE).withName("dispersion_prior"), JAVA_INT.withName("sparse_covariates_only"), MemoryLayout.paddingLayout(4));

    /** bart_multiclass_options */
    static final MemoryLayout MULTICLASS_OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"), JAVA_INT.withName("method"), MemoryLayout.paddingLayout(4), ADDRESS.withName("class_order"),
            JAVA_INT.withName("num_class_order"), JAVA_INT.withName("reference_class"), JAVA_DOUBLE.withName("gamma_variance"),
            JAVA_DOUBLE.withName("phi_df"), JAVA_DOUBLE.withName("phi_scale"), JAVA_INT.withName("num_mc"), MemoryLayout.paddingLayout(4));

    /** bart_cv_options */
    static final MemoryLayout CV_OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"),
            ADDRESS.withName("num_trees_cvs"), JAVA_INT.withName("num_num_trees_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("k_cvs"), JAVA_INT.withName("num_k_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("nu_cvs"), ADDRESS.withName("q_cvs"), JAVA_INT.withName("num_nu_q_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("alpha_cvs"), JAVA_INT.withName("num_alpha_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("num_cuts_cvs"), JAVA_INT.withName("num_num_cuts_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("folds"), JAVA_INT.withName("num_folds"), JAVA_INT.withName("search"), JAVA_INT.withName("search_budget"),
            JAVA_INT.withName("loss"), JAVA_DOUBLE.withName("prob_rule"), JAVA_DOUBLE.withName("cv_chain_share"),
            JAVA_INT.withName("share_models"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("sample_k_cvs"), JAVA_INT.withName("num_sample_k_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("sparse_cvs"), JAVA_INT.withName("num_sparse_cvs"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("heteroskedastic_cvs"), JAVA_INT.withName("num_heteroskedastic_cvs"), MemoryLayout.paddingLayout(4));

    /** bart_extended_options */
    static final MemoryLayout EXTENDED_OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"), ADDRESS.withName("linear_covariates"), JAVA_INT.withName("num_linear_covariates"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("random_intercepts"), ADDRESS.withName("y_upper"), JAVA_INT.withName("heteroskedastic"),
            JAVA_INT.withName("num_variance_trees"), JAVA_INT.withName("ordinal_link"), MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("prob_rule"),
            JAVA_DOUBLE.withName("variance_prior_sd"));

    /** bart_bcf_options */
    static final MemoryLayout BCF_OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"), JAVA_INT.withName("num_effect_trees"), MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("effect_alpha"),
            JAVA_DOUBLE.withName("effect_beta"), JAVA_DOUBLE.withName("effect_k"), ADDRESS.withName("propensity_scores"),
            JAVA_INT.withName("overlap_chisq"), MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("overlap_cut"),
            JAVA_INT.withName("exclude_flagged"), MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("conf_level"),
            JAVA_INT.withName("impute"), MemoryLayout.paddingLayout(4));

    /** bart_check_options */
    static final MemoryLayout CHECK_OPTIONS = MemoryLayout.structLayout(
            JAVA_LONG.withName("size"), ADDRESS.withName("new_data"), ADDRESS.withName("new_y"), JAVA_INT.withName("num_new_y"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("new_exposure"), JAVA_INT.withName("num_new_exposure"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("new_y_upper"), JAVA_INT.withName("num_new_y_upper"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("new_time"), JAVA_INT.withName("num_new_time"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("new_event"), JAVA_INT.withName("num_new_event"), MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("k_folds"),
            ADDRESS.withName("folds_vec"), JAVA_INT.withName("num_folds_vec"), MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("conf_level"),
            JAVA_INT.withName("has_seed"), JAVA_INT.withName("seed"), JAVA_INT.withName("num_bins"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("statistics"), ADDRESS.withName("statistic_names"), JAVA_INT.withName("num_statistics"), JAVA_INT.withName("out_of_fold"),
            JAVA_INT.withName("num_draws"), MemoryLayout.paddingLayout(4), ADDRESS.withName("times"), JAVA_INT.withName("num_times"),
            JAVA_INT.withName("num_groups"), JAVA_INT.withName("log_scale"), JAVA_INT.withName("estimand"), JAVA_INT.withName("model_propensity"),
            MemoryLayout.paddingLayout(4), ADDRESS.withName("propensity"), JAVA_INT.withName("num_propensity"), MemoryLayout.paddingLayout(4),
            ADDRESS.withName("search_in"), JAVA_INT.withName("max_depth"), JAVA_INT.withName("min_size"), JAVA_INT.withName("num_sign_flips"),
            MemoryLayout.paddingLayout(4), JAVA_DOUBLE.withName("coverage_level"));

    private static final Linker LINKER = Linker.nativeLinker();
    private static final SymbolLookup LIBRARY = findLibrary();

    static final MethodHandle LAST_ERROR = function("bart_last_error", FunctionDescriptor.of(ADDRESS));
    static final MethodHandle VERSION = function("bart_version", FunctionDescriptor.of(ADDRESS));
    static final MethodHandle REGRESSION_ERRORS = returnsInt("bart_regression_errors", ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle QUANTILE_ERRORS = returnsInt("bart_quantile_errors", ADDRESS, ADDRESS, JAVA_INT, JAVA_DOUBLE, ADDRESS);
    static final MethodHandle CLASSIFICATION_ERRORS =
            returnsInt("bart_classification_errors", ADDRESS, ADDRESS, JAVA_INT, JAVA_DOUBLE, ADDRESS, ADDRESS);
    static final MethodHandle REPLICATES = returnsInt("bart_replicates", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle AVERAGE_PREDICTION = returnsInt("bart_average_prediction", ADDRESS, JAVA_INT, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle REDUCE = returnsInt("bart_reduce", ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle TABLE_NEW = function("bart_table_new", FunctionDescriptor.of(ADDRESS, JAVA_INT));
    static final MethodHandle TABLE_FREE = function("bart_table_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle TABLE_ADD_NUMBERS = returnsInt("bart_table_add_numbers", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle TABLE_ADD_FACTOR = returnsInt("bart_table_add_factor", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT);
    static final MethodHandle OPTIONS_DEFAULT = function("bart_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG));
    static final MethodHandle SET_INTERRUPT = function("bart_set_interrupt", FunctionDescriptor.ofVoid(ADDRESS, ADDRESS));
    static final MethodHandle FIT = returnsInt("bart_fit", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle FREE = function("bart_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle SERIALIZE = returnsInt("bart_serialize", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SERIALIZE_VERSION = returnsInt("bart_serialize_version", ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle DESERIALIZE = returnsInt("bart_deserialize", ADDRESS, JAVA_LONG, ADDRESS);
    static final MethodHandle NUM_LABELS = returnsInt("bart_num_labels", ADDRESS);
    static final MethodHandle LABEL = function("bart_label", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle SET_LABELS = returnsInt("bart_set_labels", ADDRESS, ADDRESS);
    static final MethodHandle IS_CLASSIFICATION = returnsInt("bart_is_classification", ADDRESS);
    static final MethodHandle NUM_SAMPLES = returnsInt("bart_num_samples", ADDRESS);
    static final MethodHandle NUM_TREES = returnsInt("bart_num_trees", ADDRESS);
    static final MethodHandle NUM_FEATURES = returnsInt("bart_num_features", ADDRESS);
    static final MethodHandle FEATURE_NAME = function("bart_feature_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle NUM_COLUMNS = returnsInt("bart_num_columns", ADDRESS);
    static final MethodHandle COLUMN_NAME = function("bart_column_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle COLUMN_NUM_LEVELS = returnsInt("bart_column_num_levels", ADDRESS, JAVA_INT);
    static final MethodHandle COLUMN_LEVEL = function("bart_column_level", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT, JAVA_INT));
    static final MethodHandle PREDICT_VIA = returnsInt("bart_predict_via", ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PREDICT = returnsInt("bart_predict", ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle POSTERIOR = returnsInt("bart_posterior", ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle CREDIBLE_INTERVALS = returnsInt("bart_credible_intervals", ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle PREDICTION_INTERVALS =
            returnsInt("bart_prediction_intervals", ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PARTIAL_DEPENDENCE =
            returnsInt("bart_partial_dependence", ADDRESS, ADDRESS, JAVA_INT, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle SIGSQS = returnsInt("bart_sigsqs", ADDRESS, ADDRESS);
    static final MethodHandle SPLIT_COUNTS = returnsInt("bart_split_counts", ADDRESS, ADDRESS);
    static final MethodHandle INTERACTION_COUNTS = returnsInt("bart_interaction_counts", ADDRESS, ADDRESS);
    static final MethodHandle CONVERGENCE = returnsInt("bart_convergence", ADDRESS, ADDRESS);
    static final MethodHandle SUMMARY = returnsInt("bart_summary", ADDRESS, ADDRESS, ADDRESS, JAVA_DOUBLE, ADDRESS, ADDRESS);
    static final MethodHandle NUM_ROWS = returnsInt("bart_num_rows", ADDRESS);
    static final MethodHandle PERMUTATION_TEST = returnsInt("bart_permutation_test", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT,
            JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SELECT_VARIABLES = returnsInt("bart_select_variables", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT,
            JAVA_DOUBLE, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS);

    static final MethodHandle TREE_SHAPES = returnsInt("bart_tree_shapes", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle NUM_ITERATIONS = returnsInt("bart_num_iterations", ADDRESS);
    static final MethodHandle NUM_CHAINS = returnsInt("bart_num_chains", ADDRESS);
    static final MethodHandle NUM_BURN_IN = returnsInt("bart_num_burn_in", ADDRESS);
    static final MethodHandle SIGSQ_RECORD = returnsInt("bart_sigsq_record", ADDRESS, ADDRESS);
    static final MethodHandle ACCEPTANCE_RECORD = returnsInt("bart_acceptance_record", ADDRESS, ADDRESS);
    static final MethodHandle FEATURE_NAMES_OF = returnsInt("bart_feature_names_of", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle REPLICATE_INCLUSION =
            returnsInt("bart_replicate_inclusion", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle REPLICATE_INTERACTIONS =
            returnsInt("bart_replicate_interactions", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle RMSE_BY_NUM_TREES = returnsInt("bart_rmse_by_num_trees", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT,
            JAVA_INT, JAVA_DOUBLE, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SELECT_VARIABLES_WITH_CUTOFFS = returnsInt("bart_select_variables_with_cutoffs", ADDRESS, ADDRESS, ADDRESS, JAVA_INT,
            JAVA_INT, JAVA_INT, JAVA_DOUBLE, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle PRINT_TREE_ILLUSTRATIONS = returnsInt("bart_print_tree_illustrations", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle TREE_ILLUSTRATIONS_MESSAGE = returnsInt("bart_tree_illustrations_message", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SHAPIRO_WILK = returnsInt("bart_shapiro_wilk", ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle FIGURE_FREE = function("bart_figure_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle FIGURE_RENDER = returnsInt("bart_figure_render", ADDRESS, JAVA_INT, JAVA_INT, JAVA_DOUBLE, ADDRESS);
    static final MethodHandle FIGURE_PNG = returnsInt("bart_figure_png", ADDRESS, JAVA_INT, JAVA_INT, JAVA_DOUBLE, ADDRESS, ADDRESS);
    static final MethodHandle FIGURE_JSON = returnsInt("bart_figure_json", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle PLOT_RESIDUALS_QQ = returnsInt("bart_plot_residuals_qq", ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_RESIDUALS_VS = returnsInt("bart_plot_residuals_vs", ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_SIGSQS = returnsInt("bart_plot_sigsqs", ADDRESS, ADDRESS);
    static final MethodHandle PLOT_ACCEPTANCE = returnsInt("bart_plot_acceptance", ADDRESS, ADDRESS);
    static final MethodHandle PLOT_TREE_NUM_NODES = returnsInt("bart_plot_tree_num_nodes", ADDRESS, ADDRESS);
    static final MethodHandle PLOT_TREE_DEPTHS = returnsInt("bart_plot_tree_depths", ADDRESS, ADDRESS);
    static final MethodHandle PLOT_Y_VS_YHAT =
            returnsInt("bart_plot_y_vs_yhat", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_SIGSQ_HISTOGRAM = returnsInt("bart_plot_sigsq_histogram", ADDRESS, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_VAR_IMPORTANCE =
            returnsInt("bart_plot_var_importance", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_INTERACTIONS =
            returnsInt("bart_plot_interactions", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_PARTIAL_DEPENDENCE =
            returnsInt("bart_plot_partial_dependence", ADDRESS, JAVA_INT, ADDRESS, JAVA_INT, JAVA_DOUBLE, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_RMSE_BY_NUM_TREES =
            returnsInt("bart_plot_rmse_by_num_trees", ADDRESS, JAVA_INT, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_PERMUTATION_TEST =
            returnsInt("bart_plot_permutation_test", JAVA_DOUBLE, ADDRESS, JAVA_INT, JAVA_DOUBLE, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle PLOT_VARIABLE_SELECTION = returnsInt("bart_plot_variable_selection", ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS,
            JAVA_DOUBLE, ADDRESS, JAVA_INT, ADDRESS);

    static final MethodHandle RESULTS_FREE = function("bart_results_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle RESULTS_COUNT = returnsInt("bart_results_count", ADDRESS);
    static final MethodHandle RESULTS_NAME = function("bart_results_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle RESULTS_NUM_DIMS = returnsInt("bart_results_num_dims", ADDRESS, JAVA_INT);
    static final MethodHandle RESULTS_DIM = function("bart_results_dim", FunctionDescriptor.of(JAVA_LONG, ADDRESS, JAVA_INT, JAVA_INT));
    static final MethodHandle RESULTS_LENGTH = function("bart_results_length", FunctionDescriptor.of(JAVA_LONG, ADDRESS, JAVA_INT));
    static final MethodHandle RESULTS_VALUES = function("bart_results_values", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle WRAPPER_OPTIONS_DEFAULT = function("bart_wrapper_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG));
    static final MethodHandle FIT_CAUSAL = returnsInt("bart_fit_causal", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS,
            ADDRESS);
    static final MethodHandle FIT_EVENTS = returnsInt("bart_fit_events", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS,
            ADDRESS);
    static final MethodHandle FIT_RECURRENT = returnsInt("bart_fit_recurrent", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT,
            ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle FIT_HURDLE = returnsInt("bart_fit_hurdle", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle FIT_COUNT = returnsInt("bart_fit_count", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_FREE = function("bart_wrapper_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle WRAPPER_SERIALIZE = returnsInt("bart_wrapper_serialize", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_DESERIALIZE = returnsInt("bart_wrapper_deserialize", ADDRESS, JAVA_LONG, ADDRESS);
    static final MethodHandle KIND_OF = returnsInt("bart_kind_of", ADDRESS, JAVA_LONG, ADDRESS);
    static final MethodHandle KIND_NAME = function("bart_kind_name", FunctionDescriptor.of(ADDRESS, JAVA_INT));
    static final MethodHandle WRAPPER_KIND = returnsInt("bart_wrapper_kind", ADDRESS);
    static final MethodHandle WRAPPER_USE_MISSING_DATA = returnsInt("bart_wrapper_use_missing_data", ADDRESS);
    static final MethodHandle WRAPPER_NUM_SAMPLES = returnsInt("bart_wrapper_num_samples", ADDRESS);
    static final MethodHandle WRAPPER_NUM_ROLES = returnsInt("bart_wrapper_num_roles", ADDRESS);
    static final MethodHandle WRAPPER_ROLE = function("bart_wrapper_role", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle WRAPPER_NUM_TREES = returnsInt("bart_wrapper_num_trees", ADDRESS, JAVA_INT);
    static final MethodHandle WRAPPER_NUM_COLUMNS = returnsInt("bart_wrapper_num_columns", ADDRESS);
    static final MethodHandle WRAPPER_COLUMN_NAME = function("bart_wrapper_column_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle WRAPPER_COLUMN_NUM_LEVELS = returnsInt("bart_wrapper_column_num_levels", ADDRESS, JAVA_INT);
    static final MethodHandle WRAPPER_COLUMN_LEVEL =
            function("bart_wrapper_column_level", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT, JAVA_INT));
    static final MethodHandle WRAPPER_NUM_FEATURES = returnsInt("bart_wrapper_num_features", ADDRESS);
    static final MethodHandle WRAPPER_FEATURE_NAME = function("bart_wrapper_feature_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle WRAPPER_EVENT_LEVEL = function("bart_wrapper_event_level", FunctionDescriptor.of(ADDRESS, ADDRESS));
    static final MethodHandle WRAPPER_SUMMARY = returnsInt("bart_wrapper_summary", ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_SUMMARY_TEXT = returnsInt("bart_wrapper_summary_text", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_FIT_WARNING = returnsInt("bart_wrapper_fit_warning", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_FIT_RESULTS = returnsInt("bart_wrapper_fit_results", ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_CAUSAL_EFFECTS =
            returnsInt("bart_wrapper_causal_effects", ADDRESS, ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle WRAPPER_EVENT_CURVES = returnsInt("bart_wrapper_event_curves", ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_INT,
            ADDRESS);
    static final MethodHandle WRAPPER_HAZARD_RATIO = returnsInt("bart_wrapper_hazard_ratio", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_DOUBLE,
            JAVA_INT, ADDRESS);
    static final MethodHandle WRAPPER_RECURRENT = returnsInt("bart_wrapper_recurrent", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_DOUBLE,
            JAVA_INT, ADDRESS);
    static final MethodHandle WRAPPER_HURDLE = returnsInt("bart_wrapper_hurdle", ADDRESS, ADDRESS, JAVA_DOUBLE, ADDRESS, JAVA_INT, JAVA_INT,
            ADDRESS);
    static final MethodHandle WRAPPER_COUNT = returnsInt("bart_wrapper_count", ADDRESS, ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, JAVA_INT,
            ADDRESS);

    static final MethodHandle MULTICLASS_OPTIONS_DEFAULT =
            function("bart_multiclass_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG));
    static final MethodHandle FIT_MULTICLASS = returnsInt("bart_fit_multiclass", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, JAVA_INT,
            ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_FREE = function("bart_multiclass_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle MULTICLASS_SERIALIZE = returnsInt("bart_multiclass_serialize", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_DESERIALIZE = returnsInt("bart_multiclass_deserialize", ADDRESS, JAVA_LONG, ADDRESS);
    static final MethodHandle MULTICLASS_KIND = returnsInt("bart_multiclass_kind", ADDRESS);
    static final MethodHandle MULTICLASS_METHOD = returnsInt("bart_multiclass_method", ADDRESS);
    static final MethodHandle MULTICLASS_NUM_CLASSES = returnsInt("bart_multiclass_num_classes", ADDRESS);
    static final MethodHandle MULTICLASS_CLASS_LABEL = function("bart_multiclass_class_label", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle MULTICLASS_NUM_SAMPLES = returnsInt("bart_multiclass_num_samples", ADDRESS);
    static final MethodHandle MULTICLASS_NUM_TREES = returnsInt("bart_multiclass_num_trees", ADDRESS);
    static final MethodHandle MULTICLASS_CLASS_ORDER = returnsInt("bart_multiclass_class_order", ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_REFERENCE_CLASS = returnsInt("bart_multiclass_reference_class", ADDRESS);
    static final MethodHandle MULTICLASS_NUM_COLUMNS = returnsInt("bart_multiclass_num_columns", ADDRESS);
    static final MethodHandle MULTICLASS_COLUMN_NAME = function("bart_multiclass_column_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle MULTICLASS_COLUMN_NUM_LEVELS = returnsInt("bart_multiclass_column_num_levels", ADDRESS, JAVA_INT);
    static final MethodHandle MULTICLASS_COLUMN_LEVEL =
            function("bart_multiclass_column_level", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT, JAVA_INT));
    static final MethodHandle MULTICLASS_NUM_FEATURES = returnsInt("bart_multiclass_num_features", ADDRESS);
    static final MethodHandle MULTICLASS_FEATURE_NAME = function("bart_multiclass_feature_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle MULTICLASS_PROBABILITIES = returnsInt("bart_multiclass_probabilities", ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_CREDIBLE_INTERVALS =
            returnsInt("bart_multiclass_credible_intervals", ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_SUMMARY = returnsInt("bart_multiclass_summary", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle CONVERGENCE_DIAGNOSTICS = returnsInt("bart_convergence_diagnostics", ADDRESS, ADDRESS, JAVA_INT, ADDRESS, JAVA_DOUBLE,
            JAVA_DOUBLE, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle CONVERGENCE_TEXT = returnsInt("bart_convergence_text", ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle OLS_RESIDUALS = returnsInt("bart_ols_residuals", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle PERMUTATION_STOP_AFTER = returnsInt("bart_permutation_stop_after", JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle PERMUTATION_TEST_EX = returnsInt("bart_permutation_test_ex", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT,
            JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle LINEARITY_TEST = returnsInt("bart_linearity_test", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT,
            ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle MODEL_MATRIX = returnsInt("bart_model_matrix", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle LEAVES = returnsInt("bart_leaves", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SAME_LEAF = returnsInt("bart_same_leaf", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle PROJECTION_WEIGHTS = returnsInt("bart_projection_weights", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle NODE_TABLE = returnsInt("bart_node_table", ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_FIT_RESULTS = returnsInt("bart_multiclass_fit_results", ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_ERRORS = returnsInt("bart_multiclass_errors", ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_COVARIANCES = returnsInt("bart_multiclass_covariances", ADDRESS, ADDRESS);

    static final MethodHandle FIT_MESSAGES = returnsInt("bart_fit_messages", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle PERMUTATIONS_WARNING = returnsInt("bart_permutations_warning", JAVA_INT, JAVA_DOUBLE, ADDRESS, ADDRESS);
    static final MethodHandle UNRELIABLE_MEANS_WARNING = returnsInt("bart_unreliable_means_warning", JAVA_INT, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle NEW_DATA_WARNING = returnsInt("bart_new_data_warning", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle WRAPPER_NEW_DATA_WARNING = returnsInt("bart_wrapper_new_data_warning", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_NEW_DATA_WARNING = returnsInt("bart_multiclass_new_data_warning", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_FIT_MESSAGES = returnsInt("bart_multiclass_fit_messages", JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle K_FOLD_CV_VIA = returnsInt("bart_k_fold_cv_via", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_DOUBLE,
            JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle CV_OPTIONS_DEFAULT = function("bart_cv_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG));
    static final MethodHandle FIT_CV = returnsInt("bart_fit_cv", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle CV_MESSAGES = returnsInt("bart_cv_messages", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle FIT_MULTICLASS_CV = returnsInt("bart_fit_multiclass_cv", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS,
            JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_CV_MESSAGES = returnsInt("bart_multiclass_cv_messages", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SELECT_VARIABLES_CV = returnsInt("bart_select_variables_cv", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT,
            JAVA_INT, JAVA_INT, JAVA_DOUBLE, JAVA_INT, JAVA_DOUBLE, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle INCLUSION_COUNTS = returnsInt("bart_inclusion_counts", ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle INCLUSION_SHARES = returnsInt("bart_inclusion_shares", ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle SPLIT_PROBABILITIES = returnsInt("bart_split_probabilities", ADDRESS, ADDRESS);
    static final MethodHandle SPLIT_CONCENTRATIONS = returnsInt("bart_split_concentrations", ADDRESS, ADDRESS);
    static final MethodHandle SCALED_PROJECTION_WEIGHTS =
            returnsInt("bart_scaled_projection_weights", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_CONVERGENCE_DIAGNOSTICS = returnsInt("bart_multiclass_convergence_diagnostics", ADDRESS, ADDRESS, JAVA_INT,
            ADDRESS, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_CONVERGENCE_TEXT =
            returnsInt("bart_multiclass_convergence_text", ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS);

    static final MethodHandle EXTENDED_OPTIONS_DEFAULT = function("bart_extended_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG));
    static final MethodHandle FIT_EXTENDED = returnsInt("bart_fit_extended", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS,
            ADDRESS);
    static final MethodHandle FIT_ORDINAL = returnsInt("bart_fit_ordinal", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, JAVA_INT, ADDRESS,
            ADDRESS, ADDRESS);
    static final MethodHandle FIT_EXTENDED_CV = returnsInt("bart_fit_extended_cv", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle FIT_START = returnsInt("bart_fit_start", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_EXTENDED_START = returnsInt("bart_fit_extended_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_ORDINAL_START = returnsInt("bart_fit_ordinal_start", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle BUILD_FREE = function("bart_build_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle BUILD_PROGRESS = returnsInt("bart_build_progress", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_TEXT = returnsInt("bart_build_text", ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle BUILD_STOP = returnsInt("bart_build_stop", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_STOP_TEXT = function("bart_build_stop_text", FunctionDescriptor.of(ADDRESS, JAVA_INT));
    static final MethodHandle BUILD_WAIT = returnsInt("bart_build_wait", ADDRESS, JAVA_DOUBLE, ADDRESS);
    static final MethodHandle BUILD_MODEL = returnsInt("bart_build_model", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_EXTENDED = returnsInt("bart_build_extended", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_MULTICLASS = returnsInt("bart_build_multiclass", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_WRAPPER = returnsInt("bart_build_wrapper", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_BCF = returnsInt("bart_build_bcf", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_STATS = returnsInt("bart_build_stats", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_IS_EXTENDED = returnsInt("bart_build_is_extended", ADDRESS);
    static final MethodHandle BUILD_PROGRESS_CONVERGENCE = returnsInt("bart_build_progress_convergence", ADDRESS, ADDRESS);
    static final MethodHandle BUILD_PROGRESS_DRAWS = returnsInt("bart_build_progress_draws", ADDRESS, ADDRESS);
    static final MethodHandle PLOT_BUILD = returnsInt("bart_plot_build", ADDRESS, ADDRESS);
    static final MethodHandle FIT_CAUSAL_START = returnsInt("bart_fit_causal_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_EVENTS_START = returnsInt("bart_fit_events_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_RECURRENT_START =
            returnsInt("bart_fit_recurrent_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_HURDLE_START = returnsInt("bart_fit_hurdle_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_COUNT_START = returnsInt("bart_fit_count_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_BCF_START = returnsInt("bart_fit_bcf_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_MULTICLASS_START =
            returnsInt("bart_fit_multiclass_start", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_CV_START = returnsInt("bart_fit_cv_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_EXTENDED_CV_START = returnsInt("bart_fit_extended_cv_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_REGRESSION_CV_START =
            returnsInt("bart_fit_regression_cv_start", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_ORDINAL_CV_START =
            returnsInt("bart_fit_ordinal_cv_start", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_MULTICLASS_CV_START =
            returnsInt("bart_fit_multiclass_cv_start", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle FIT_REGRESSION_CV = returnsInt("bart_fit_regression_cv", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS,
            ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_FREE = function("bart_extended_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle EXTENDED_SERIALIZE = returnsInt("bart_extended_serialize", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_DESERIALIZE = returnsInt("bart_extended_deserialize", ADDRESS, JAVA_LONG, ADDRESS);
    static final MethodHandle EXTENDED_KIND = returnsInt("bart_extended_kind", ADDRESS);
    static final MethodHandle EXTENDED_IS_CLASSIFICATION = returnsInt("bart_extended_is_classification", ADDRESS);
    static final MethodHandle EXTENDED_IS_CENSORED = returnsInt("bart_extended_is_censored", ADDRESS);
    static final MethodHandle EXTENDED_IS_HETEROSKEDASTIC = returnsInt("bart_extended_is_heteroskedastic", ADDRESS);
    static final MethodHandle EXTENDED_IS_LOG_RESPONSE = returnsInt("bart_extended_is_log_response", ADDRESS);
    static final MethodHandle EXTENDED_QUANTILE = function("bart_extended_quantile", FunctionDescriptor.of(JAVA_DOUBLE, ADDRESS));
    static final MethodHandle EXTENDED_HAS_NONPARAMETRIC_ERRORS = returnsInt("bart_extended_has_nonparametric_errors", ADDRESS);
    static final MethodHandle EXTENDED_NUM_SAMPLES = returnsInt("bart_extended_num_samples", ADDRESS);
    static final MethodHandle EXTENDED_NUM_LABELS = returnsInt("bart_extended_num_labels", ADDRESS);
    static final MethodHandle EXTENDED_LABEL = function("bart_extended_label", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle EXTENDED_NUM_LINEAR_COVARIATES = returnsInt("bart_extended_num_linear_covariates", ADDRESS);
    static final MethodHandle EXTENDED_LINEAR_COVARIATE = function("bart_extended_linear_covariate", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle EXTENDED_RANDOM_INTERCEPTS = function("bart_extended_random_intercepts", FunctionDescriptor.of(ADDRESS, ADDRESS));
    static final MethodHandle EXTENDED_NUM_GROUPS = returnsInt("bart_extended_num_groups", ADDRESS);
    static final MethodHandle EXTENDED_GROUP = function("bart_extended_group", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle EXTENDED_TREES = returnsInt("bart_extended_trees", ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_PREDICT_VIA = returnsInt("bart_extended_predict_via", ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle EXTENDED_CONVERGENCE_DIAGNOSTICS = returnsInt("bart_extended_convergence_diagnostics", ADDRESS, ADDRESS, JAVA_INT, ADDRESS,
            JAVA_DOUBLE, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle EXTENDED_LINEAR_PART = returnsInt("bart_extended_linear_part", ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_CUTPOINTS = returnsInt("bart_extended_cutpoints", ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_ERROR_DENSITY = returnsInt("bart_extended_error_density", ADDRESS, ADDRESS, JAVA_INT, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle EXTENDED_AFT_SURVIVAL = returnsInt("bart_extended_aft_survival", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_DOUBLE,
            JAVA_DOUBLE, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle EXTENDED_FIT_RESULTS = returnsInt("bart_extended_fit_results", ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_SUMMARY = returnsInt("bart_extended_summary", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle EXTENDED_NEW_DATA_WARNING = returnsInt("bart_extended_new_data_warning", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle BCF_OPTIONS_DEFAULT = function("bart_bcf_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG, ADDRESS, JAVA_LONG));
    static final MethodHandle FIT_BCF = returnsInt("bart_fit_bcf", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle BCF_FREE = function("bart_bcf_free", FunctionDescriptor.ofVoid(ADDRESS));
    static final MethodHandle BCF_SERIALIZE = returnsInt("bart_bcf_serialize", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle BCF_DESERIALIZE = returnsInt("bart_bcf_deserialize", ADDRESS, JAVA_LONG, ADDRESS);
    static final MethodHandle BCF_NUM_SAMPLES = returnsInt("bart_bcf_num_samples", ADDRESS);
    static final MethodHandle BCF_NUM_TREES = returnsInt("bart_bcf_num_trees", ADDRESS);
    static final MethodHandle BCF_NUM_EFFECT_TREES = returnsInt("bart_bcf_num_effect_trees", ADDRESS);
    static final MethodHandle BCF_ESTIMATED_PROPENSITY = returnsInt("bart_bcf_estimated_propensity", ADDRESS);
    static final MethodHandle BCF_NUM_COLUMNS = returnsInt("bart_bcf_num_columns", ADDRESS);
    static final MethodHandle BCF_COLUMN_NAME = function("bart_bcf_column_name", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT));
    static final MethodHandle BCF_COLUMN_NUM_LEVELS = returnsInt("bart_bcf_column_num_levels", ADDRESS, JAVA_INT);
    static final MethodHandle BCF_COLUMN_LEVEL = function("bart_bcf_column_level", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT, JAVA_INT));
    static final MethodHandle BCF_RESULTS = returnsInt("bart_bcf_results", ADDRESS, ADDRESS);
    static final MethodHandle BCF_FIT_RESULTS = returnsInt("bart_bcf_fit_results", ADDRESS, ADDRESS);
    static final MethodHandle BCF_EFFECTS = returnsInt("bart_bcf_effects", ADDRESS, ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle BCF_SUMMARY_TEXT = returnsInt("bart_bcf_summary_text", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle BCF_FIT_WARNING = returnsInt("bart_bcf_fit_warning", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle BCF_NEW_DATA_WARNING = returnsInt("bart_bcf_new_data_warning", ADDRESS, ADDRESS, ADDRESS, ADDRESS);

    static final MethodHandle SUMMARY_VALUES = returnsInt("bart_summary_values", ADDRESS, JAVA_DOUBLE, ADDRESS);
    static final MethodHandle EXTENDED_SUMMARY_VALUES = returnsInt("bart_extended_summary_values", ADDRESS, ADDRESS);
    static final MethodHandle MULTICLASS_SUMMARY_VALUES = returnsInt("bart_multiclass_summary_values", ADDRESS, ADDRESS);
    static final MethodHandle HELD_OUT_ERRORS = returnsInt("bart_held_out_errors", ADDRESS, ADDRESS, ADDRESS, JAVA_DOUBLE, JAVA_INT, ADDRESS);
    static final MethodHandle EXTENDED_HELD_OUT_ERRORS = returnsInt("bart_extended_held_out_errors", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_HELD_OUT_ERRORS = returnsInt("bart_multiclass_held_out_errors", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle SUMMARY_WITH_HELD_OUT = returnsInt("bart_summary_with_held_out", ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle SUMMARIZE_DRAWS = returnsInt("bart_summarize_draws", ADDRESS, JAVA_INT, JAVA_INT, JAVA_DOUBLE, ADDRESS);
    static final MethodHandle EXTENDED_FIT_MESSAGES = returnsInt("bart_extended_fit_messages", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, JAVA_INT,
            ADDRESS, ADDRESS);
    static final MethodHandle BCF_FIT_MESSAGES = returnsInt("bart_bcf_fit_messages", ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle BUILD_INFO = returnsInt("bart_build_info", ADDRESS, ADDRESS);
    static final MethodHandle SET_GPU = returnsInt("bart_set_gpu", ADDRESS);
    static final MethodHandle GPU_STATUS = returnsInt("bart_gpu_status", ADDRESS, ADDRESS);
    static final MethodHandle GPU_DEVICES = returnsInt("bart_gpu_devices", ADDRESS, ADDRESS);
    static final MethodHandle ASSUMPTION_TEST_NAME = function("bart_assumption_test_name", FunctionDescriptor.of(ADDRESS, JAVA_INT));
    static final MethodHandle ASSUMPTION_TEST_STRUCTURE = function("bart_assumption_test_structure", FunctionDescriptor.of(ADDRESS, JAVA_INT));
    static final MethodHandle CHECK_HOMOSKEDASTICITY = returnsInt("bart_check_homoskedasticity", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT,
            JAVA_INT, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle CHECK_INDEPENDENCE = returnsInt("bart_check_independence", ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, JAVA_INT,
            JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle CHECK_ERROR_NORMALITY = returnsInt("bart_check_error_normality", ADDRESS, ADDRESS);
    static final MethodHandle RESULTS_NUM_TEXTS = function("bart_results_num_texts", FunctionDescriptor.of(JAVA_LONG, ADDRESS, JAVA_INT));
    static final MethodHandle RESULTS_TEXT = function("bart_results_text", FunctionDescriptor.of(ADDRESS, ADDRESS, JAVA_INT, JAVA_LONG));
    static final MethodHandle CHECK_OPTIONS_DEFAULT = function("bart_check_options_default", FunctionDescriptor.ofVoid(ADDRESS, JAVA_LONG));
    static final MethodHandle CHECK_CALIBRATION = modelCheck("bart_check_calibration");
    static final MethodHandle LOG_PREDICTIVE_DENSITY = modelCheck("bart_log_predictive_density");
    static final MethodHandle CHECK_POSTERIOR_PREDICTIVE = modelCheck("bart_check_posterior_predictive");
    static final MethodHandle FINISH_POSTERIOR_PREDICTIVE = returnsInt("bart_finish_posterior_predictive", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle CHECK_SURVIVAL_PREDICTIONS = modelCheck("bart_check_survival_predictions");
    static final MethodHandle CHECK_CAUSAL_ASSUMPTIONS = modelCheck("bart_check_causal_assumptions");
    static final MethodHandle CHECK_SYSTEMATIC_ERROR_REGIONS = modelCheck("bart_check_systematic_error_regions");
    static final MethodHandle CHECK_EXTRAPOLATION = returnsInt("bart_check_extrapolation", JAVA_INT, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle CHECK_TEXT = returnsInt("bart_check_text", ADDRESS, JAVA_INT, ADDRESS, ADDRESS);
    static final MethodHandle NUM_CHECK_FIGURES = returnsInt("bart_num_check_figures", ADDRESS);
    static final MethodHandle PLOT_CHECK = returnsInt("bart_plot_check", ADDRESS, JAVA_INT, ADDRESS);

    static final MethodHandle MULTICLASS_PARTIAL_DEPENDENCE = returnsInt("bart_multiclass_partial_dependence", ADDRESS, ADDRESS, JAVA_INT, ADDRESS,
            JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_INCLUSION = returnsInt("bart_multiclass_inclusion", ADDRESS, JAVA_INT, ADDRESS);
    static final MethodHandle MULTICLASS_PERMUTATION_TEST = returnsInt("bart_multiclass_permutation_test", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS,
            ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle PLOT_MULTICLASS_PARTIAL_DEPENDENCE = returnsInt("bart_plot_multiclass_partial_dependence", ADDRESS, JAVA_INT, ADDRESS, JAVA_INT,
            ADDRESS, JAVA_INT, JAVA_DOUBLE, ADDRESS, ADDRESS);
    static final MethodHandle PLOT_MULTICLASS_VAR_IMPORTANCE =
            returnsInt("bart_plot_multiclass_var_importance", ADDRESS, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_MULTICLASS_PERMUTATION_TEST =
            returnsInt("bart_plot_multiclass_permutation_test", JAVA_DOUBLE, ADDRESS, JAVA_INT, JAVA_DOUBLE, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_K_FOLD_CV = returnsInt("bart_ordinal_k_fold_cv", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS, JAVA_INT,
            JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle FIT_ORDINAL_CV = returnsInt("bart_fit_ordinal_cv", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS,
            ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_CV_MESSAGES = returnsInt("bart_ordinal_cv_messages", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_PERMUTATION_TEST = returnsInt("bart_ordinal_permutation_test", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS,
            JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_FEATURE_NAMES_OF = returnsInt("bart_ordinal_feature_names_of", ADDRESS, ADDRESS, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_REPLICATE_INCLUSION = returnsInt("bart_ordinal_replicate_inclusion", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, JAVA_INT,
            JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_REPLICATE_INTERACTIONS = returnsInt("bart_ordinal_replicate_interactions", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS,
            JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_SELECT_VARIABLES = returnsInt("bart_ordinal_select_variables", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, JAVA_INT,
            JAVA_INT, JAVA_INT, JAVA_DOUBLE, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_SELECT_VARIABLES_CV = returnsInt("bart_ordinal_select_variables_cv", ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS,
            JAVA_INT, JAVA_INT, JAVA_INT, JAVA_INT, JAVA_DOUBLE, JAVA_INT, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    static final MethodHandle ORDINAL_PARTIAL_DEPENDENCE = returnsInt("bart_ordinal_partial_dependence", ADDRESS, ADDRESS, JAVA_INT, ADDRESS, JAVA_INT, JAVA_INT, ADDRESS);
    static final MethodHandle PLOT_ORDINAL_PERMUTATION_TEST =
            returnsInt("bart_plot_ordinal_permutation_test", JAVA_DOUBLE, ADDRESS, JAVA_INT, JAVA_DOUBLE, ADDRESS, ADDRESS);

    private static final FunctionDescriptor PROGRESS = FunctionDescriptor.of(JAVA_INT, JAVA_DOUBLE, ADDRESS);
    /** Lives as long as the program, so it can stay set for every thread that ever called the engine. */
    private static final MemorySegment ASK_INTERRUPTED = interruptStub();

    /** A call of the engine, which returns a bart_status. */
    @FunctionalInterface
    interface Call {
        int run() throws Throwable;
    }

    /** A call of the engine, which returns something else and does not fail. */
    @FunctionalInterface
    interface Get<T> {
        T run() throws Throwable;
    }

    /**
     * The sums or means of the rows or columns of an n x m matrix, column by column, as R computes them (the engine's reduce_matrix): plain double
     * sums in index order from 0, a mean divided once by its count, and with skipNaN NaN left out of the sum and the count. The same bits on every
     * platform; every sum or mean that R also shows goes through it.
     */
    static double[] reduce(double[] x, int n, int m, boolean ofRows, boolean mean, boolean skipNaN) {
        if ((long) n * m != x.length) {
            throw new IllegalArgumentException("the matrix has " + x.length + " numbers, not " + n + " x " + m);
        }
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment in = arena.allocateFrom(JAVA_DOUBLE, x.length == 0 ? new double[1] : x);
            int length = ofRows ? n : m;
            MemorySegment out = arena.allocate(JAVA_DOUBLE, Math.max(1, length));
            call(() -> (int) REDUCE.invokeExact(in, n, m, ofRows ? 1 : 0, mean ? 1 : 0, skipNaN ? 1 : 0, out));
            return length == 0 ? new double[0] : out.asSlice(0, (long) length * Double.BYTES).toArray(JAVA_DOUBLE);
        }
    }

    /** A call that writes a text into a buffer or, without one, its size with the null at its end. */
    @FunctionalInterface
    interface TextCall {
        int run(MemorySegment buffer, MemorySegment size) throws Throwable;
    }

    /** The text that the call writes. */
    static String text(TextCall call) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment size = arena.allocate(JAVA_LONG);
            call(() -> call.run(MemorySegment.NULL, size));
            MemorySegment buffer = arena.allocate(BartModel.checkedSize(size.get(JAVA_LONG, 0), 1));
            call(() -> call.run(buffer, size));
            return new String(buffer.asSlice(0, size.get(JAVA_LONG, 0) - 1).toArray(JAVA_BYTE), StandardCharsets.UTF_8);
        }
    }

    /** Prints R's messages. The last line may lack its end, as R goes on with it. */
    static void message(TextCall call) {
        String text = text(call);
        System.out.print(text.isEmpty() || text.endsWith("\n") ? text : text + "\n");
    }

    /** Prints R's warning, if there is one. */
    static void warning(TextCall call) {
        String text = text(call);
        if (!text.isEmpty()) {
            System.err.println("Warning: " + text.stripTrailing());
        }
    }

    /** Makes the call, which ends early if this thread is interrupted, and turns a bad status into an exception. */
    static void call(Call call) {
        call(call, null);
    }

    static void call(Call call, ProgressCall progress) {
        int status;
        String message = null;
        try {
            SET_INTERRUPT.invokeExact(ASK_INTERRUPTED, MemorySegment.NULL);
            status = call.run();
            if (status != OK) {
                message = string((MemorySegment) LAST_ERROR.invokeExact());
            }
        } catch (Throwable e) {
            throw unexpected(e);
        }
        if (progress != null && progress.thrown != null) {
            throw unexpected(progress.thrown);
        }
        switch (status) {
            case OK -> { }
            case INVALID -> throw new IllegalArgumentException(message);
            case INTERRUPTED -> throw new BartInterruptedException(message);
            default -> throw new BartException(message);
        }
    }

    static <T> T get(Get<T> get) {
        try {
            return get.run();
        } catch (Throwable e) {
            throw unexpected(e);
        }
    }

    private static RuntimeException unexpected(Throwable e) {
        if (e instanceof Error error) {
            throw error;
        }
        return e instanceof RuntimeException r ? r : new IllegalStateException(e);
    }

    static String string(MemorySegment s) {
        return s.equals(MemorySegment.NULL) ? null : s.reinterpret(Long.MAX_VALUE).getString(0);
    }

    /** A progress function for C. No exception may leave it: the JVM would end. */
    static final class ProgressCall {
        private final Progress progress;
        private Throwable thrown;

        private ProgressCall(Progress progress) {
            this.progress = progress;
        }

        static ProgressCall of(RunOptions run) {
            return run.progress() == null ? null : new ProgressCall(run.progress());
        }

        static MemorySegment stub(ProgressCall call, Arena arena) {
            if (call == null) {
                return MemorySegment.NULL;
            }
            try {
                MethodHandle update = MethodHandles.lookup()
                        .findVirtual(ProgressCall.class, "update", MethodType.methodType(int.class, double.class, MemorySegment.class));
                return LINKER.upcallStub(update.bindTo(call), PROGRESS, arena);
            } catch (ReflectiveOperationException e) {
                throw new AssertionError(e);
            }
        }

        private int update(double share, MemorySegment user) {
            try {
                return progress.update(share) ? 0 : 1;
            } catch (Throwable e) {
                thrown = e;
                return 1;
            }
        }
    }

    private static int askInterrupted(MemorySegment user) {
        try {
            return Thread.currentThread().isInterrupted() ? 1 : 0;
        } catch (Throwable e) {
            return 1;
        }
    }

    private static MemorySegment interruptStub() {
        try {
            MethodHandle ask = MethodHandles.lookup()
                    .findStatic(Native.class, "askInterrupted", MethodType.methodType(int.class, MemorySegment.class));
            return LINKER.upcallStub(ask, FunctionDescriptor.of(JAVA_INT, ADDRESS), Arena.global());
        } catch (ReflectiveOperationException e) {
            throw new AssertionError(e);
        }
    }

    /** The checks of fitted models that build models take the same arguments. */
    private static MethodHandle modelCheck(String name) {
        return returnsInt(name, JAVA_INT, ADDRESS, ADDRESS, ADDRESS, JAVA_INT, ADDRESS, ADDRESS, ADDRESS);
    }

    private static MethodHandle returnsInt(String name, MemoryLayout... arguments) {
        return function(name, FunctionDescriptor.of(JAVA_INT, arguments));
    }

    private static MethodHandle function(String name, FunctionDescriptor descriptor) {
        MemorySegment address = LIBRARY.find(name)
                .orElseThrow(() -> new UnsatisfiedLinkError("the library of bartMachine has no function " + name + ": it is of another version"));
        return LINKER.downcallHandle(address, descriptor);
    }

    /** BARTMACHINE_LIBRARY, the copy in the jar, the system's library path. */
    private static SymbolLookup findLibrary() {
        String given = System.getenv("BARTMACHINE_LIBRARY");
        if (given != null && !given.isEmpty()) {
            Path path = Path.of(given).toAbsolutePath();
            try {
                return SymbolLookup.libraryLookup(path, Arena.global());
            } catch (IllegalArgumentException e) {
                throw linkError("cannot load the library " + path + " that BARTMACHINE_LIBRARY names", e);
            }
        }
        String file = System.mapLibraryName("bart");
        String platform = platform();
        try (InputStream in = Native.class.getResourceAsStream("native/" + platform + "/" + file)) {
            if (in != null) {
                return extract(in, file);
            }
        } catch (IOException | IllegalArgumentException e) {
            throw linkError("cannot load the native library for " + platform + " from the jar: " + e.getMessage(), e);
        }
        try {
            return SymbolLookup.libraryLookup(file, Arena.global());
        } catch (IllegalArgumentException e) {
            throw linkError("this jar has no native library for " + platform + ", and the system has no " + file
                    + ": build it (see the README) and set the environment variable BARTMACHINE_LIBRARY to its path", e);
        }
    }

    private static UnsatisfiedLinkError linkError(String message, Throwable cause) {
        UnsatisfiedLinkError error = new UnsatisfiedLinkError(message);
        error.initCause(cause);
        return error;
    }

    private static SymbolLookup extract(InputStream in, String file) throws IOException {
        Path directory = Files.createTempDirectory("bartmachine");
        Path library = directory.resolve(file);
        try {
            Files.copy(in, library, StandardCopyOption.REPLACE_EXISTING);
            return SymbolLookup.libraryLookup(library, Arena.global());
        } finally {
            try { // a loaded library can be deleted, except on Windows, where it stays in the directory for temporary files
                Files.deleteIfExists(library);
                Files.deleteIfExists(directory);
            } catch (IOException e) {
                library.toFile().deleteOnExit();
            }
        }
    }

    /** Such as linux-x86_64, macos-aarch64 or windows-x86_64. */
    static String platform() {
        String os = System.getProperty("os.name").toLowerCase(Locale.ROOT);
        String arch = System.getProperty("os.arch").toLowerCase(Locale.ROOT);
        return (os.startsWith("win") ? "windows" : os.startsWith("mac") ? "macos" : os.replace(' ', '_')) + "-"
                + switch (arch) {
                    case "amd64", "x86_64" -> "x86_64";
                    case "aarch64", "arm64" -> "aarch64";
                    default -> arch;
                };
    }
}
