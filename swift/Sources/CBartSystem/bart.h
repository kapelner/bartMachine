/* The C interface of bartMachine's engine, for use from any language that can call C. See README.md.
 *
 * Every function that can fail returns a bart_status; bart_last_error() then says why. Matrices are column-major: element (i, j) of
 * a matrix with n rows is at i + n * j. Arrays given as "out" are the caller's and must be large enough. A NaN is a missing value.
 * A model may be used by several threads at once as long as none frees it. A process that was forked after the library was loaded uses one
 * thread for each call, whatever num_threads says. */
#ifndef BART_H
#define BART_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#if defined(_WIN32) && defined(BART_BUILD)
#define BART_API __declspec(dllexport)
#elif defined(__GNUC__)
#define BART_API __attribute__((visibility("default")))
#else
#define BART_API
#endif

typedef int32_t bart_status;
enum {
  BART_OK = 0,
  BART_INVALID = 1,     /* an argument is wrong */
  BART_FAILED = 2,      /* something else went wrong, such as a lack of memory */
  BART_INTERRUPTED = 3  /* the progress function asked to stop */
};

/* Why the last function called from this thread failed. (A language that moves its tasks between threads, as Go does, must keep the task on its
 * thread between the two calls.) */
BART_API const char* bart_last_error(void);
/* The version of the engine, such as "2.1.0" */
BART_API const char* bart_version(void);
/* Sums (mean 0) or means (mean 1) of the rows (of_rows 1) or the columns (of_rows 0) of an n x m column-major matrix x, into out (n or m numbers):
 * each a plain double sum in index order starting from 0, a mean divided once by its count. With skip_nan, NaN entries are left out of the sum and
 * the count (none left: NaN). A vector is an n x 1 matrix with of_rows 0. These are R's averages (bartMachine's engine_mean, engine_col_means,
 * ...) bit for bit on every platform: use it for every sum or mean the package shows that R shows too (variable importance, partial
 * dependence, rmse_by_num_trees, the mean of the sigma^2 draws, the means of the tree shapes). */
BART_API bart_status bart_reduce(const double* x, int32_t n, int32_t m, int32_t of_rows, int32_t mean, int32_t skip_nan, double* out);
/* R's in-sample errors (summary()) bit for bit. Regression: out = {L1, L2, rmse, pseudo R^2} of prediction for y. Classification: y 1 for the
 * first class and 0 for the second, prob the probability of the first, predicted when above prob_rule; counts = [actual][predicted] row-major (4
 * numbers, 0 for the first class), out = {misclassified share, Brier score, log loss}. */
BART_API bart_status bart_regression_errors(const double* y, const double* prediction, int32_t n, double* out);
BART_API bart_status bart_classification_errors(const double* y, const double* prob, int32_t n, double prob_rule, int32_t* counts, double* out);

/* ---- Data -------------------------------------------------------------------------------------------------------------------- */

/* A table is put together column by column. The numbers of a column stay the caller's: they are not copied and must stay where they are until the
 * table is freed. Everything else is copied. */
typedef struct bart_table bart_table;
BART_API bart_table* bart_table_new(int32_t num_rows);
BART_API void bart_table_free(bart_table* table);
BART_API bart_status bart_table_add_numbers(bart_table* table, const char* name, const double* numbers);
/* codes: 0, ..., num_levels - 1 for every row, negative where the value is missing. New data for a model may list any levels in any order, or none
 * (num_levels 0, levels NULL) if all values are missing. A level that the training data did not have is none of theirs, not a missing value. */
BART_API bart_status bart_table_add_factor(bart_table* table, const char* name, const int32_t* codes, const char* const* levels,
                                           int32_t num_levels);

/* ---- Options ----------------------------------------------------------------------------------------------------------------- */

enum { BART_OLS = 0, BART_VARIANCE = 1 }; /* for s_sq_y */

/* The names are those of R's bartMachine(), whose help explains them. Always start from bart_options_default(&options, sizeof options): the
 * size lets programs work with later versions, which may only add members at the end. */
typedef struct {
  size_t size; /* of this struct, set by bart_options_default() */
  int32_t classification; /* 1: the response is 1 for the class whose probability is predicted and 0 for the other */
  int32_t num_trees, num_burn_in, num_samples;
  double alpha, beta, k, q, nu;
  double mh_prob_steps[3];
  int32_t num_chains; /* 0: one per thread */
  int32_t thin;
  int32_t num_cuts; /* 0: the split values are the data's */
  int32_t dispersed_starts, change_any_node;
  int32_t sample_k; /* 1: draw the variance of the leaf values in every iteration, 0: keep k fixed, -1 (default): draw it for classification only */
  int32_t sparse;   /* Linero's sparse Dirichlet prior of the split probabilities: 1 (default) or 0 */
  int32_t num_warm_start, factor_orders;
  int32_t use_missing_data;                   /* 0: missing values in the data are an error */
  int32_t missing_indicators;
  int32_t s_sq_y;    /* BART_OLS or BART_VARIANCE */
  double sig_sq_est; /* NaN: estimated */
  int32_t has_seed, seed;
  const double* cov_prior_vec; /* a weight per column of the table, or NULL */
  /* groups of columns of the table that may interact: group g holds the columns interaction_columns[i] for i from group_starts[g] up to
   * but not including group_starts[g + 1]. No groups: no constraints. */
  int32_t num_interaction_groups;
  const int32_t* interaction_group_starts;
  const int32_t* interaction_columns;
  /* added in 2.3.0 (a program compiled with an older bart.h keeps the default) */
  int32_t keep_leaf_y_avg; /* 1: the kept trees also hold the average response of the training rows in every leaf; changes no draw, and the
                              model file never holds them. 0 (default). */
} bart_options;

BART_API void bart_options_default(bart_options* options, size_t size);

/* Called now and then, on the thread that called the engine, with the share of the work that is done. Return 0 to go on and anything else to
 * stop. It must return: no exception or jump may leave it. */
typedef int (*bart_progress)(double share_done, void* user);

/* Sets, for the calling thread, a function that every call into the engine from this thread asks about every 0.1 seconds whether to stop (anything but
 * 0), so that Ctrl+C of an interactive language, or a flag, can end any call, also predictions. The call then returns BART_INTERRUPTED. NULL: none. */
typedef int (*bart_interrupt)(void* user);
BART_API void bart_set_interrupt(bart_interrupt stop, void* user);

/* The same without a function, for languages in which C cannot call back safely: a flag that any thread may raise while another one is in the engine.
 * bart_set_stop() sets it for the calling thread, in the place of a function of bart_set_interrupt(), which shares its slot; NULL: none. The flag
 * stays raised until bart_stop_reset(). Take it off every thread that uses it before freeing it. */
typedef struct bart_stop bart_stop;
BART_API bart_stop* bart_stop_new(void); /* NULL: out of memory */
BART_API void bart_stop_free(bart_stop* stop);
BART_API void bart_stop_request(bart_stop* stop);
BART_API void bart_stop_reset(bart_stop* stop);
BART_API void bart_set_stop(const bart_stop* stop);

/* ---- Models ------------------------------------------------------------------------------------------------------------------ */

typedef struct bart_model bart_model;

/* Builds a model of the response y (one number per row). progress may be NULL. Free the model with bart_free(). */
BART_API bart_status bart_fit(const bart_table* data, const double* y, const bart_options* options, int32_t num_threads,
                              bart_progress progress, void* user, bart_model** out);
BART_API void bart_free(bart_model* model);
/* num_models more models of the same data with the same options, with other trees, into out[0], ..., out[num_models - 1] (each freed with
 * bart_free()). With the model of bart_fit() for these data and options first, they are R's bartMachineArr(model, R = num_models + 1), bit for
 * bit: their seeds follow from options->seed. Average their predictions with bart_average_prediction(). */
BART_API bart_status bart_replicates(const bart_table* data, const double* y, const bart_options* options, int32_t num_models,
                                     int32_t num_threads, bart_progress progress, void* user, bart_model** out);

/* A model in a model file (bartMachine/inst/model_file_format.md), which every later version of the engine reads, as does R's
 * bart_machine_load(). The training data are not kept. bart_save() writes version 2 (compact trees); bart_save_version() writes version 2
 * or 1 (the layout of 2.2, for readers of 2.2). bart_load() reads both. */
BART_API bart_status bart_save(const bart_model* model, const char* path); /* path: as for fopen() */
BART_API bart_status bart_save_version(const bart_model* model, const char* path, int32_t version);
BART_API bart_status bart_load(const char* path, bart_model** out);
/* The same in memory. With buffer NULL only size is set; otherwise size says how large the buffer is. */
BART_API bart_status bart_serialize(const bart_model* model, unsigned char* buffer, size_t* size);
BART_API bart_status bart_serialize_version(const bart_model* model, int32_t version, unsigned char* buffer, size_t* size);
BART_API bart_status bart_deserialize(const unsigned char* buffer, size_t size, bart_model** out);

BART_API int32_t bart_is_classification(const bart_model* model);
BART_API int32_t bart_num_samples(const bart_model* model); /* posterior draws */
BART_API int32_t bart_num_trees(const bart_model* model);
/* The columns of the data that the model was built with, in their order. The number of levels is 0 for a column of numbers. The texts are the model's. */
BART_API int32_t bart_num_columns(const bart_model* model);
BART_API const char* bart_column_name(const bart_model* model, int32_t column);
BART_API int32_t bart_column_num_levels(const bart_model* model, int32_t column);
BART_API const char* bart_column_level(const bart_model* model, int32_t column, int32_t level);
/* The columns the trees split on: the numeric columns of the data, an indicator per level of each factor and, if asked for, those of missing
 * values */
BART_API int32_t bart_num_features(const bart_model* model);
BART_API const char* bart_feature_name(const bart_model* model, int32_t feature);

/* ---- Predictions (for classification, probabilities) at the rows of data, which must have the columns of the training data --- */

/* out: num_rows */
BART_API bart_status bart_predict(const bart_model* model, const bart_table* data, int32_t num_threads, double* out);
/* The average over num_models models of their predictions at the rows of data (num_rows numbers), as R's predict() of a bartMachineArr, bit for
 * bit. The models must be fitted to the same columns (fits of one data set with different seeds, as a bartMachineArr holds). */
BART_API bart_status bart_average_prediction(const bart_model* const* models, int32_t num_models, const bart_table* data, int32_t num_threads,
                                             double* out);
/* out: num_rows x num_samples */
BART_API bart_status bart_posterior(const bart_model* model, const bart_table* data, int32_t num_threads, double* out);
/* out: num_rows x 2, the ends of central intervals for f(x) */
BART_API bart_status bart_credible_intervals(const bart_model* model, const bart_table* data, double coverage, int32_t num_threads,
                                             double* out);
/* out: num_rows x 2, the ends of central intervals for a new response (regression only). draws_per_row: 0 for the exact quantiles of the posterior predictive distribution,
 * else they are those of so many simulated responses per row */
BART_API bart_status bart_prediction_intervals(const bart_model* model, const bart_table* data, double coverage,
                                               int32_t draws_per_row, int32_t num_threads, double* out);
/* out: num_values x num_samples, the average over the rows of data of the prediction (for classification on the probit scale) when a feature
 * has each of the values */
BART_API bart_status bart_partial_dependence(const bart_model* model, const bart_table* data, int32_t feature, const double* values,
                                             int32_t num_values, int32_t num_threads, double* out);

/* ---- What is in a model ------------------------------------------------------------------------------------------------------- */

/* out: num_samples draws of sigma^2 (regression only) */
BART_API bart_status bart_sigsqs(const bart_model* model, double* out);
/* out: num_samples x num_trees each, the depth of the deepest leaf and the number of nodes of every tree; either may be NULL */
BART_API bart_status bart_tree_shapes(const bart_model* model, int32_t* depths, int32_t* num_nodes);
/* The record of the sampler, which a model has only in the program that built it, not after bart_load(): bart_num_iterations() is 0 then, else
 * the iterations of each chain, the burn-in included. */
BART_API int32_t bart_num_iterations(const bart_model* model);
BART_API int32_t bart_num_chains(const bart_model* model);
BART_API int32_t bart_num_burn_in(const bart_model* model);
/* out: (num_iterations + 1) x num_chains, row t after iteration t (row 0: the start): sigma^2 (regression only), and the share of the trees whose
 * proposal was accepted (row 0 is 0). Kept sample j of a chain (from 0) is the state after iteration num_burn_in + (j + 1) * thin - 1: its trees,
 * and the sigma^2 of that row, which was drawn given them. As in every version since the Java engine, the start counts as one iteration of the
 * burn-in, and the last iteration of a chain is run but not kept. */
BART_API bart_status bart_sigsq_record(const bart_model* model, double* out);
BART_API bart_status bart_acceptance_record(const bart_model* model, double* out);
/* out: num_samples x num_features, the number of splits on each feature */
BART_API bart_status bart_split_counts(const bart_model* model, int32_t* out);
/* out: num_features x num_features, upper triangle: how many trees split on one feature below a split on the other */
BART_API bart_status bart_interaction_counts(const bart_model* model, int32_t* out);
/* out: split R-hat, bulk and tail effective sample size of sigma^2 (for classification of the number of leaves) */
BART_API bart_status bart_convergence(const bart_model* model, double out[3]);

/* ---- Many models --------------------------------------------------------------------------------------------------------------- */

/* Out-of-fold predictions at every point of a grid. fold: 1, ..., num_folds for every row, or NULL for random folds. Every array of the grid
 * has num_points elements or is NULL, which means the value in options. out: num_rows x num_points. */
typedef struct {
  int32_t num_points;
  const double *k, *q, *nu, *alpha;
  const int32_t* num_trees;
} bart_grid;
BART_API bart_status bart_cross_validate(const bart_table* data, const double* y, const bart_options* options, const bart_grid* grid,
                                         const int32_t* fold, int32_t num_folds, int32_t num_threads, bart_progress progress,
                                         void* user, double* out);

/* Permutation test of some columns of the table, whose rows are permuted together (none: of all, by permuting the response). fit: the fit to the
 * training data (the pseudo R^2, or the share of records misclassified at the probability 1/2) of the model; permuted_fits: that of
 * num_permutations models; p_value: (b + 1) / (num_permutations + 1), where b of them fit at least as well. */
BART_API bart_status bart_permutation_test(const bart_table* data, const double* y, const bart_options* options, const int32_t* columns,
                                           int32_t num_columns, int32_t num_permutations, int32_t num_threads, bart_progress progress,
                                           void* user, double* fit, double* permuted_fits, double* p_value);

/* The number of features that a model of this data would have, for the results of the next functions, and their names, each followed by a 0 byte:
 * with names NULL only size is set; otherwise size says how large names is */
BART_API bart_status bart_count_features(const bart_table* data, const bart_options* options, int32_t* out);
BART_API bart_status bart_feature_names_of(const bart_table* data, const bart_options* options, char* names, size_t* size);

/* out: num_models x num_features, the share of every feature among the splits (count_trees: among the trees that use it) of num_models models of the
 * data, as R's investigate_var_importance() */
BART_API bart_status bart_replicate_inclusion(const bart_table* data, const double* y, const bart_options* options, int32_t num_models,
                                              int32_t count_trees, int32_t num_threads, bart_progress progress, void* user, double* out);
/* mean, sd: num_features x num_features, upper triangle (the rest NaN), over num_models models: how often two features interact, as R's
 * interaction_investigator() */
BART_API bart_status bart_replicate_interactions(const bart_table* data, const double* y, const bart_options* options, int32_t num_models,
                                                 int32_t num_threads, bart_progress progress, void* user, double* mean, double* sd);
/* out: num_replicates x num_sizes, the RMSE of models with num_trees[j] trees on a share held_out of the rows held out at random, or in sample
 * (regression only), as R's rmse_by_num_trees() */
BART_API bart_status bart_rmse_by_num_trees(const bart_table* data, const double* y, const bart_options* options, const int32_t* num_trees,
                                            int32_t num_sizes, int32_t num_replicates, int32_t in_sample, double held_out, int32_t num_threads,
                                            bart_progress progress, void* user, double* out);

/* Variable selection by permutation of the response (Bleich et al. 2014). inclusion: num_features, the average share of the splits; chosen:
 * num_features x 3, 1 for the features chosen by the local, the global max and the global SE rule. The features are those of a model
 * of this data. Nothing can be chosen if 1 / (num_permutations + 1) > alpha: alpha = 0.05 needs at least 19 permutations. */
BART_API bart_status bart_select_variables(const bart_table* data, const double* y, const bart_options* options, int32_t num_for_average,
                                           int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads,
                                           bart_progress progress, void* user, double* inclusion, int32_t* chosen);

/* As bart_select_variables(), with what a feature's inclusion must exceed to be chosen (infinite if nothing can be): local_cutoffs and
 * global_se_cutoffs num_features each, global_max_cutoff one number. Any of the outputs may be NULL. */
BART_API bart_status bart_select_variables_with_cutoffs(const bart_table* data, const double* y, const bart_options* options, int32_t num_for_average,
                                                        int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads,
                                                        bart_progress progress, void* user, double* inclusion, int32_t* chosen,
                                                        double* local_cutoffs, double* global_max_cutoff, double* global_se_cutoffs);

/* ---- Plots: those of the R package, for languages without graphics of their own, as pixels or a PNG file, and as a description in JSON for
 * those with graphics (see bindings/plot/README.md). A builder makes a figure, which bart_figure_free() frees. ---------------------- */

typedef struct bart_figure bart_figure;
BART_API void bart_figure_free(bart_figure* figure);
/* out: width x height pixels of 4 bytes (red, green, blue, alpha), row by row from the top. scale: 1, or larger for screens of high density. */
BART_API bart_status bart_figure_render(const bart_figure* figure, int32_t width, int32_t height, double scale, uint8_t* out);
/* A PNG file in memory. With buffer NULL only size is set; otherwise size says how large the buffer is. */
BART_API bart_status bart_figure_png(const bart_figure* figure, int32_t width, int32_t height, double scale, uint8_t* buffer, size_t* size);
BART_API bart_status bart_figure_json(const bart_figure* figure, char* buffer, size_t* size); /* with the closing 0 byte */
BART_API bart_status bart_png_of(const uint8_t* rgba, int32_t width, int32_t height, uint8_t* buffer, size_t* size);

/* check_bart_error_assumptions(): the QQ plot of the residuals, and the residuals against the fitted values (x_is_fitted) or the response */
BART_API bart_status bart_plot_residuals_qq(const double* residuals, int32_t n, bart_figure** out);
BART_API bart_status bart_plot_residuals_vs(const double* x, const double* residuals, int32_t n, int32_t x_is_fitted, bart_figure** out);
/* plot_convergence_diagnostics(): need the record of the sampler */
BART_API bart_status bart_plot_sigsqs(const bart_model* model, bart_figure** out);
BART_API bart_status bart_plot_acceptance(const bart_model* model, bart_figure** out);
BART_API bart_status bart_plot_tree_num_nodes(const bart_model* model, bart_figure** out);
BART_API bart_status bart_plot_tree_depths(const bart_model* model, bart_figure** out);
/* plot_y_vs_yhat(): intervals 0 none (lower and upper may be NULL), 1 credible, 2 prediction */
BART_API bart_status bart_plot_y_vs_yhat(const double* y, const double* y_hat, const double* lower, const double* upper, int32_t n, int32_t intervals,
                                         double conf_level, int32_t in_sample, bart_figure** out);
/* get_sigsqs(plot_hist = TRUE) */
BART_API bart_status bart_plot_sigsq_histogram(const bart_model* model, double conf_level, int32_t sigma, bart_figure** out);
/* investigate_var_importance(): mean and sd of the inclusion of every feature over num_replicates models (sd NaN: no error bars). In this and the
 * next two, the num_plot largest are shown; 0 or less: all. */
BART_API bart_status bart_plot_var_importance(const char* const* features, const double* mean, const double* sd, int32_t num_features,
                                              int32_t num_replicates, int32_t num_plot, bart_figure** out);
/* interaction_investigator(): the matrices of bart_replicate_interactions() */
BART_API bart_status bart_plot_interactions(const char* const* features, const double* mean, const double* sd, int32_t num_features,
                                            int32_t num_replicates, int32_t num_plot, bart_figure** out);
/* pd_plot(): averages, num_values x num_samples, of bart_partial_dependence() */
BART_API bart_status bart_plot_partial_dependence(const double* values, int32_t num_values, const double* averages, int32_t num_samples,
                                                  double conf_level, const char* feature, int32_t classification, bart_figure** out);
/* rmse_by_num_trees(): rmses as bart_rmse_by_num_trees() gives them */
BART_API bart_status bart_plot_rmse_by_num_trees(const int32_t* num_trees, int32_t num_sizes, const double* rmses, int32_t num_replicates,
                                                 int32_t in_sample, bart_figure** out);
/* cov_importance_test(), linearity_test(): the results of bart_permutation_test(); title: e.g. "bartMachine omnibus test for covariate importance" */
BART_API bart_status bart_plot_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value,
                                                int32_t classification, int32_t num_rows, const char* title, bart_figure** out);
/* var_selection_by_permute(): the results of bart_select_variables_with_cutoffs() */
BART_API bart_status bart_plot_variable_selection(const char* const* features, int32_t num_features, const double* inclusion, const int32_t* chosen,
                                                  const double* local_cutoffs, double global_max_cutoff, const double* global_se_cutoffs,
                                                  int32_t num_plot, bart_figure** out);
/* The Shapiro-Wilk test of normality of 3 to 5000 numbers, as R's shapiro.test() */
BART_API bart_status bart_shapiro_wilk(const double* x, int32_t n, double* w, double* p_value);

/* ---- Models built on the existing fits (bartMachine 2.3.0): causal effects, survival, competing risks, recurrent events, hurdle ---------------
 * As R's bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent() and bart_machine_hurdle().
 * Each takes the covariates as a table, the options of bart_fit() for every model it builds (classification must be 0, factor_orders 0) and
 * the options below. Results are named arrays of numbers (bart_results). The models are saved as version 3 of the model file, which R's
 * bart_machine_save() also writes and bart_machine_load() reads. bart_kind_of() tells which kind a file holds. */

#define BART_KIND_REGRESSION 1
#define BART_KIND_CLASSIFICATION 2
#define BART_KIND_CAUSAL 10
#define BART_KIND_SURVIVAL 11
#define BART_KIND_COMPETING_RISKS 12
#define BART_KIND_RECURRENT 13
#define BART_KIND_HURDLE 14

#define BART_PROPENSITY_NONE 0
#define BART_PROPENSITY_ESTIMATED 1
#define BART_PROPENSITY_GIVEN 2

typedef struct bart_wrapper bart_wrapper;

/* Results: numbers, column-major, with their dimensions (1 for a vector, 2 for a matrix: rows, then columns), by name */
typedef struct bart_results bart_results;
BART_API void bart_results_free(bart_results* results);
BART_API int32_t bart_results_count(const bart_results* results);
BART_API const char* bart_results_name(const bart_results* results, int32_t i);
BART_API int32_t bart_results_index(const bart_results* results, const char* name); /* -1: none of that name */
BART_API int32_t bart_results_num_dims(const bart_results* results, int32_t i);
BART_API int64_t bart_results_dim(const bart_results* results, int32_t i, int32_t dim);
BART_API int64_t bart_results_length(const bart_results* results, int32_t i);
BART_API const double* bart_results_values(const bart_results* results, int32_t i); /* the results' memory */

/* Set every member with bart_wrapper_options_default(). */
typedef struct {
  size_t size;
  double coverage;              /* of the intervals at fitting time (conf_level): 0.95 */
  const double* added_weights;  /* NULL, or a prior weight per column the model adds (num_added_weights; needs cov_prior_vec): causal "treatment"
                                   and, with a propensity score, "propensity_score"; survival "time"; recurrent "time", "num_previous",
                                   "time_since"; hurdle none. In the interaction groups, the columns of the table and then these. */
  int32_t num_added_weights;
  /* causal effects */
  int32_t binary;                   /* y is 0/1 and the effects are differences of probabilities */
  int32_t propensity;               /* BART_PROPENSITY_ESTIMATED (default), _NONE, or _GIVEN with propensity_scores */
  const double* propensity_scores;  /* one per row */
  int32_t overlap_chisq;            /* 0: the rule "sd", 1: "chisq" */
  double overlap_cut;               /* NaN: 1 for "sd", 0.05 for "chisq" */
  int32_t exclude_flagged;
  const char* event_level;          /* NULL, or for display the level of a binary response coded 1 */
  /* survival, competing risks, recurrent events */
  int32_t num_time_points; /* 0: every distinct time */
  /* hurdle */
  int32_t log_transform; /* 1 (default): the positive part on the log scale */
} bart_wrapper_options;
BART_API void bart_wrapper_options_default(bart_wrapper_options* options, size_t size);

/* treatment: 0 or 1 per row; y: the response */
BART_API bart_status bart_fit_causal(const bart_table* covariates, const double* treatment, const double* y, const bart_options* options,
                                     const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_progress progress, void* user,
                                     bart_wrapper** out);
/* time: positive; event: 0 (censored) or 1, ..., C: survival if C = 1, competing risks if more */
BART_API bart_status bart_fit_events(const bart_table* covariates, const double* time, const int32_t* event, const bart_options* options,
                                     const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_progress progress, void* user,
                                     bart_wrapper** out);
/* Subject i's event times are event_times[offsets[i]], ..., event_times[offsets[i + 1] - 1], increasing and not after end_time[i]; offsets has
 * num_rows + 1 entries from 0 */
BART_API bart_status bart_fit_recurrent(const bart_table* covariates, const int32_t* offsets, const double* event_times, const double* end_time,
                                        const bart_options* options, const bart_wrapper_options* wrapper_options, int32_t num_threads,
                                        bart_progress progress, void* user, bart_wrapper** out);
/* y: not negative, with zeros and at least 5 positive values */
BART_API bart_status bart_fit_hurdle(const bart_table* covariates, const double* y, const bart_options* options,
                                     const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_progress progress, void* user,
                                     bart_wrapper** out);
BART_API void bart_wrapper_free(bart_wrapper* model);

BART_API bart_status bart_wrapper_save(const bart_wrapper* model, const char* path);
BART_API bart_status bart_wrapper_load(const char* path, bart_wrapper** out);
BART_API bart_status bart_wrapper_serialize(const bart_wrapper* model, unsigned char* buffer, size_t* size); /* as bart_serialize() */
BART_API bart_status bart_wrapper_deserialize(const unsigned char* buffer, size_t size, bart_wrapper** out);
/* The kind of model (BART_KIND_...) in a model file, to choose between bart_load() and bart_wrapper_load() */
BART_API bart_status bart_kind_of(const unsigned char* buffer, size_t size, int32_t* kind);
BART_API bart_status bart_kind_of_file(const char* path, int32_t* kind);
BART_API const char* bart_kind_name(int32_t kind); /* "regression", ..., "recurrent", "hurdle", "multiclass_sequential", ...; "unknown" */

BART_API int32_t bart_wrapper_kind(const bart_wrapper* model);
BART_API int32_t bart_wrapper_use_missing_data(const bart_wrapper* model);
BART_API int32_t bart_wrapper_num_samples(const bart_wrapper* model);
/* The forests by role ("outcome", "propensity"; "event_1", ...; "intensity"; "zero", "positive") */
BART_API int32_t bart_wrapper_num_roles(const bart_wrapper* model);
BART_API const char* bart_wrapper_role(const bart_wrapper* model, int32_t role);
BART_API int32_t bart_wrapper_num_trees(const bart_wrapper* model, int32_t role);
/* The columns of the covariates the model was built with and the features of their model matrix, as for bart_model */
BART_API int32_t bart_wrapper_num_columns(const bart_wrapper* model);
BART_API const char* bart_wrapper_column_name(const bart_wrapper* model, int32_t column);
BART_API int32_t bart_wrapper_column_num_levels(const bart_wrapper* model, int32_t column);
BART_API const char* bart_wrapper_column_level(const bart_wrapper* model, int32_t column, int32_t level);
BART_API int32_t bart_wrapper_num_features(const bart_wrapper* model);
BART_API const char* bart_wrapper_feature_name(const bart_wrapper* model, int32_t feature);
BART_API const char* bart_wrapper_event_level(const bart_wrapper* model); /* NULL: none */

/* What the file holds besides the forests, as in the table of kinds of bartMachine/inst/model_file_format.md: causal binary, propensity_mode,
 * overlap_rule, overlap_cut, exclude_flagged, conf_level, ate_draws, att_draws, atc_draws, estimates (3 x 4: ATE, ATT, ATC by mean, sd, lower,
 * upper), num_averaged, num_flagged, num_units, num_treated; survival and competing risks times, conf_level, num_subjects, num_records,
 * num_censored, event_counts; recurrent times, conf_level, num_subjects, num_records, num_events; hurdle log_transform, conf_level, num_rows,
 * num_zeros and seed (if any) */
BART_API bart_status bart_wrapper_summary(const bart_wrapper* model, bart_results** out);
/* What only fitting gives, at the training rows (none after loading): causal cate_draws (n x G), cate_mean, cate_sd, cate_lower, cate_upper,
 * mu_0, mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity (if any); survival record_subject (0-based), record_time (1-based
 * position in the grid), record_y; recurrent also record_num_previous, record_time_since */
BART_API bart_status bart_wrapper_fit_results(const bart_wrapper* model, bart_results** out);

/* Causal: the effects at new rows (propensity_scores: the rows' if the model was given scores, else NULL): cate_draws, cate_mean, cate_sd,
 * cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1 */
BART_API bart_status bart_wrapper_causal_effects(const bart_wrapper* model, const bart_table* covariates, const double* propensity_scores,
                                                 double coverage, int32_t num_threads, bart_results** out);
/* Survival and competing risks on the grid of K times; horizon of the RMST, NaN for the last time: times; survival_mean, survival_lower,
 * survival_upper (K x n); incidence_mean, incidence_lower, incidence_upper (K x nC, competing risks only); rmst, median (n x G); median_estimate,
 * median_lower, median_upper; average_survival (K x G), average_incidence and average_hazard (K x GC); summarized as R's predict(): rmst_mean,
 * rmst_sd, rmst_lower, rmst_upper (n), average_rmst_mean, _sd, _lower, _upper, rmst_horizon, average_survival_mean, _lower, _upper (K) and
 * average_incidence_mean, _lower, _upper (K x C, competing risks only) */
BART_API bart_status bart_wrapper_event_curves(const bart_wrapper* model, const bart_table* covariates, double horizon, double coverage,
                                               int32_t num_threads, bart_results** out);
/* The ratio of the average hazards of event (1-based) over rows_1 and rows_0 at each grid time and of their sums (last): mean, median, lower,
 * upper */
BART_API bart_status bart_wrapper_hazard_ratio(const bart_wrapper* model, const bart_table* rows_1, const bart_table* rows_0, int32_t event,
                                               double coverage, int32_t num_threads, bart_results** out);
/* Recurrent: the records of new subjects with their histories (as bart_fit_recurrent()), record_*; intensity_mean, intensity_sd,
 * intensity_lower, intensity_upper, cumulative_mean, cumulative_lower, cumulative_upper (per record); expected_draws (n x G), expected_mean,
 * expected_sd, expected_lower, expected_upper (per subject) */
BART_API bart_status bart_wrapper_recurrent(const bart_wrapper* model, const bart_table* covariates, const int32_t* offsets,
                                            const double* event_times, const double* end_time, double coverage, int32_t num_threads,
                                            bart_results** out);
/* Hurdle: mean, sd, lower, upper of E(y | x), pi_lower, pi_upper, prob_zero, positive_mean, and with keep_draws mean_draws and predictive_draws
 * (n x G). seed of the predictive draws: NULL for the model's, or a fresh one if it has none. */
BART_API bart_status bart_wrapper_hurdle(const bart_wrapper* model, const bart_table* covariates, double coverage, const int32_t* seed,
                                         int32_t keep_draws, int32_t num_threads, bart_results** out);

/* ---- Multiclass classification (bartMachine 2.3.0): a response of K >= 3 classes -----------------------------------------------------------
 * As R's bartMachine() with a factor of more than two levels. Three methods: K - 1 sequential binary probit models, the multinomial probit with
 * independent utilities (R's default), or with correlated utilities and their covariance. Saved as kinds 20-22 of version 3 of the model file,
 * with the class labels, which R's bart_machine_load() reads. */

#define BART_KIND_MULTICLASS_SEQUENTIAL 20
#define BART_KIND_MULTICLASS_PROBIT_INDEPENDENT 21
#define BART_KIND_MULTICLASS_PROBIT 22

#define BART_MULTICLASS_SEQUENTIAL 0
#define BART_MULTICLASS_PROBIT_INDEPENDENT 1
#define BART_MULTICLASS_PROBIT 2

typedef struct bart_multiclass bart_multiclass;

/* Set every member with bart_multiclass_options_default(). */
typedef struct {
  size_t size;
  int32_t method;              /* BART_MULTICLASS_PROBIT_INDEPENDENT (default), _SEQUENTIAL or _PROBIT */
  const int32_t* class_order;  /* sequential: the class codes in the order of the binary models (num_class_order: all K or all but the last); NULL:
                                  0, ..., K - 1 */
  int32_t num_class_order;
  int32_t reference_class;     /* probit: the code of the class whose utility is 0; -1 (default): the last */
  double gamma_variance;       /* the prior of the probit's covariance: 0.25; phi_df, phi_scale: NaN for the defaults */
  double phi_df, phi_scale;
  int32_t num_mc;              /* probit: the normal vectors of the simulated probabilities of predictions (500) */
} bart_multiclass_options;
BART_API void bart_multiclass_options_default(bart_multiclass_options* options, size_t size);

/* y: the class of every row, a code 0, ..., num_classes - 1 for the labels class_labels; options as for bart_fit() (classification 0);
 * multiclass_options may be NULL for the defaults */
BART_API bart_status bart_fit_multiclass(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes,
                                         const bart_options* options, const bart_multiclass_options* multiclass_options, int32_t num_threads,
                                         bart_progress progress, void* user, bart_multiclass** out);
BART_API void bart_multiclass_free(bart_multiclass* model);
BART_API bart_status bart_multiclass_save(const bart_multiclass* model, const char* path);
BART_API bart_status bart_multiclass_load(const char* path, bart_multiclass** out);
BART_API bart_status bart_multiclass_serialize(const bart_multiclass* model, unsigned char* buffer, size_t* size); /* as bart_serialize() */
BART_API bart_status bart_multiclass_deserialize(const unsigned char* buffer, size_t size, bart_multiclass** out);

BART_API int32_t bart_multiclass_kind(const bart_multiclass* model);   /* BART_KIND_MULTICLASS_... */
BART_API int32_t bart_multiclass_method(const bart_multiclass* model); /* BART_MULTICLASS_... */
BART_API int32_t bart_multiclass_num_classes(const bart_multiclass* model);
BART_API const char* bart_multiclass_class_label(const bart_multiclass* model, int32_t k);
BART_API int32_t bart_multiclass_num_samples(const bart_multiclass* model);
BART_API int32_t bart_multiclass_num_trees(const bart_multiclass* model); /* of every forest */
/* The class of every forest and then the last class (out: NULL, or room for num_classes); returns how many. Sequential: the order of the binary
 * models; probit: the classes of the utilities, then the reference class; probit_independent: the class of every forest. */
BART_API int32_t bart_multiclass_class_order(const bart_multiclass* model, int32_t* out);
BART_API int32_t bart_multiclass_reference_class(const bart_multiclass* model); /* probit; else -1 */
BART_API int32_t bart_multiclass_num_columns(const bart_multiclass* model);
BART_API const char* bart_multiclass_column_name(const bart_multiclass* model, int32_t column);
BART_API int32_t bart_multiclass_column_num_levels(const bart_multiclass* model, int32_t column);
BART_API const char* bart_multiclass_column_level(const bart_multiclass* model, int32_t column, int32_t level);
BART_API int32_t bart_multiclass_num_features(const bart_multiclass* model);
BART_API const char* bart_multiclass_feature_name(const bart_multiclass* model, int32_t feature);

/* The class probabilities at the rows of data: mean num_rows x K, and draws num_rows x num_samples x K (row fastest); either may be NULL */
BART_API bart_status bart_multiclass_probabilities(const bart_multiclass* model, const bart_table* data, int32_t num_threads, double* mean,
                                                   double* draws);
/* intervals: num_rows x 2 x K, the central intervals of every class probability */
BART_API bart_status bart_multiclass_credible_intervals(const bart_multiclass* model, const bart_table* data, double coverage, int32_t num_threads,
                                                        double* intervals);
/* What fitting gives (none after loading): p_hat_train (n x K), counts (K x K, [actual + K * predicted]), misclassified, brier, log_loss of the
 * in-sample probabilities, num_leaves_1, ... ((iterations + 1) x chains per forest) and, for the probit, sigma22 */
BART_API bart_status bart_multiclass_fit_results(const bart_multiclass* model, bart_results** out);
/* The errors of probabilities prob (num_rows x K) for the classes y: counts, misclassified, brier, log_loss */
BART_API bart_status bart_multiclass_errors(const int32_t* y, const double* prob, int32_t num_rows, int32_t num_classes, bart_results** out);
/* probit: the covariance of the utilities of every kept sample, D x D x num_samples (D = K - 1), in the order of bart_multiclass_class_order();
 * BART_INVALID for the other methods */
BART_API bart_status bart_multiclass_covariances(const bart_multiclass* model, double* out);

#ifdef __cplusplus
}
#endif

#endif
