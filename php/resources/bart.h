/* The C interface of bartMachine's engine, for use from any language that can call C. See README.md.
 *
 * Every function that can fail returns a bart_status; bart_last_error() then says why. Matrices are column-major: element (i, j) of
 * a matrix with n rows is at i + n * j. Arrays given as "out" are the caller's and must be large enough. A NaN is a missing value.
 * A model may be used by several threads at once as long as none frees it or sets its labels. A process that was forked after the library was loaded uses one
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

/* The errors of a quantile model (added in 2.4.0), as R's: out = {the mean check loss of prediction for y, Koenker and Machado's pseudo R^1 (1 minus the ratio of the
 * check loss to that of the sample quantile of y; NaN if y is constant), the share of the y at most their prediction, about quantile for a good model} */
BART_API bart_status bart_quantile_errors(const double* y, const double* prediction, int32_t n, double quantile, double out[3]);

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

/* for s_sq_y: the mean squared residual of a linear regression, or the variance of the response if that leaves fewer than a fifth of the rows as degrees of
 * freedom; the variance of the response; the squared residuals divided by the degrees of freedom */
enum { BART_OLS = 0, BART_VARIANCE = 1, BART_OLS_DF = 2 };
enum { BART_TRANSFORM_NONE = 0, BART_TRANSFORM_LOG = 1 }; /* for response_transform */

/* The names are those of R's bartMachine(), whose help explains them. Always start from bart_options_default(&options, sizeof options): the
 * size lets programs work with later versions, which may only add members at the end. */
typedef struct {
  size_t size; /* of this struct, set by bart_options_default() */
  int32_t classification; /* 1: the response is 1 for the class whose probability is predicted and 0 for the other */
  int32_t num_trees, num_burn_in;
  int32_t num_samples; /* in all chains together; 0 (default): 1500 for binary classification with a sampled k (sample_k), else 1000 */
  double alpha, beta;
  double k; /* NaN (default): 5 for a quantile model (quantile), else 2 */
  double q, nu;
  double mh_prob_steps[3];
  int32_t num_chains; /* 0: one per thread */
  int32_t thin;
  int32_t num_cuts; /* 0: the split values are the data's */
  int32_t dispersed_starts, change_any_node;
  int32_t sample_k; /* 1: draw the variance of the leaf values in every iteration, 0: keep k fixed, -1 (default): draw it for classification only */
  int32_t sparse;   /* Linero's sparse Dirichlet prior of the split probabilities: 1, 0, or -1 (default): the default of the model, which is 1 but for
                       bart_fit_causal() 0, as the prior shrinks small average effects towards 0 */
  int32_t num_warm_start, factor_orders;
  int32_t use_missing_data;                   /* 0: missing values in the data are an error */
  int32_t missing_indicators;
  int32_t s_sq_y;    /* BART_OLS, BART_VARIANCE or BART_OLS_DF */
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
  int32_t response_transform; /* BART_TRANSFORM_NONE (0, default) or, as R's response_transform = "log", BART_TRANSFORM_LOG: a regression of log(y), y > 0,
                                 that predicts on the scale of y. For bart_fit_extended(), bart_fit_extended_cv() and bart_k_fold_cv(); an error elsewhere */
  /* added in 2.4.0 */
  double quantile; /* NaN (default): none; or, as R's quantile, a probability strictly between 0 and 1: a regression whose predictions are of that quantile of y, not
                      of its mean (quantile BART). For bart_fit_extended() and bart_k_fold_cv(); an error elsewhere */
  int32_t nonparametric_errors; /* 1: the errors of a regression are a Dirichlet-process mixture of normals, estimated with the trees, instead of normal (0,
                                   default). For bart_fit_extended(), with linear covariates or without; an error elsewhere */
  /* with nonparametric_errors: the parts of R's error_prior. NaN (default): not given, which is as nu 10, q 0.95, mean_scale 10, max_clusters a tenth of the
   * number of rows (rounded down, at least 2), power 0.5, and a concentration that is sampled (else it is fixed at the value) */
  double error_prior_nu, error_prior_q, error_prior_mean_scale, error_prior_max_clusters, error_prior_power, error_prior_concentration;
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

/* A model in a model file (R/inst/model_file_format.md), which every later version of the engine reads, as does R's
 * bart_machine_load(). The training data are not kept. bart_save() writes the version that holds all of the model: 3 for a classification with
 * labels (bart_set_labels()), else 2 (compact trees). bart_save_version() writes the version given (0: as bart_save()): 1 (the layout of 2.2, for
 * readers of 2.2) and 2 leave the labels out, and 3 needs them. bart_load() reads all of them. */
BART_API bart_status bart_save(const bart_model* model, const char* path); /* path: as for fopen() */
BART_API bart_status bart_save_version(const bart_model* model, const char* path, int32_t version);
BART_API bart_status bart_load(const char* path, bart_model** out);
/* The same in memory. With buffer NULL only size is set; otherwise size says how large the buffer is. */
BART_API bart_status bart_serialize(const bart_model* model, unsigned char* buffer, size_t* size);
BART_API bart_status bart_serialize_version(const bart_model* model, int32_t version, unsigned char* buffer, size_t* size);
BART_API bart_status bart_deserialize(const unsigned char* buffer, size_t size, bart_model** out);

/* The labels of the two classes of a classification: bart_num_labels() is 2, or 0 if they are not known (after bart_fit(), whose response is of 0 and 1,
 * or from a file without them) and for a regression; bart_label() gives that of the class coded 1, whose probability is predicted, for i = 0 and the other
 * for i = 1 (NULL if there is none), as bart_extended_label() does. The text is the model's, in UTF-8. */
BART_API int32_t bart_num_labels(const bart_model* model);
BART_API const char* bart_label(const bart_model* model, int32_t i);
/* Gives a classification its labels, labels[0] that of the class coded 1 and labels[1] the other: two different texts in UTF-8. bart_save() then writes them
 * into the file. Call it before other threads use the model. A model that has labels keeps them: the same ones again are fine, others, or the
 * same two in the other order, are an error, so that a wrong order cannot swap the classes of a file unnoticed. */
BART_API bart_status bart_set_labels(bart_model* model, const char* const* labels);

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
/* Added in 2.4.0, R's summarize_posterior_via: how the posterior draws of a row become the one number that is predicted, for regression. BART_SUMMARIZE_VIA_MEAN: their mean, which is
 * bart_predict(). BART_SUMMARIZE_VIA_MEDIAN: the middle one, or the mean of the two in the middle. BART_SUMMARIZE_VIA_MODE: the peak of a Gaussian kernel density of them, the highest
 * of 512 points, evenly spaced from the 1st to the 99th percentile (or, where that is coarser than half a bandwidth, at evenly spaced ranks of the draws), with Silverman's bandwidth
 * 0.9 min(sd, IQR / 1.34) num_samples^(-1/5); some milliseconds per row. Classification takes only the mean. Of a model of log(y) the draws are those of E(y | x) on the scale of y;
 * there infinite draws make the median infinite only if they are half of them, and the mode leaves them out otherwise. out: num_rows numbers */
enum { BART_SUMMARIZE_VIA_MEAN = 0, BART_SUMMARIZE_VIA_MEDIAN = 1, BART_SUMMARIZE_VIA_MODE = 2 };
BART_API bart_status bart_predict_via(const bart_model* model, const bart_table* data, int32_t summarize_posterior_via, int32_t num_threads, double* out);
/* The average over num_models models of their predictions at the rows of data (num_rows numbers), as R's predict() of a bartMachineArr, bit for
 * bit. The models must be fitted to the same columns (fits of one data set with different seeds, as a bartMachineArr holds). */
BART_API bart_status bart_average_prediction(const bart_model* const* models, int32_t num_models, const bart_table* data, int32_t num_threads,
                                             double* out);
/* out: num_rows x num_samples */
BART_API bart_status bart_posterior(const bart_model* model, const bart_table* data, int32_t num_threads, double* out);
/* out: num_rows x 2, the ends of central intervals for f(x) */
BART_API bart_status bart_credible_intervals(const bart_model* model, const bart_table* data, double conf_level, int32_t num_threads,
                                             double* out);
/* out: num_rows x 2, the ends of central intervals for a new response (regression only). num_draws_per_row: 0 for the exact quantiles of the posterior predictive distribution,
 * else they are those of so many simulated responses per row */
BART_API bart_status bart_prediction_intervals(const bart_model* model, const bart_table* data, double conf_level,
                                               int32_t num_draws_per_row, int32_t num_threads, double* out);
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
/* R's summary() (and print()): the text summary.bartMachine prints, line for line. label_1, label_0: NULL, or the names of a classification
 * model's levels coded 1 and 0 (R's y_levels; NULL: those of bart_label() or, without them, "1" and "0"). prob_rule: R's prob_rule_class, for the confusion matrix (0.5 in R). A model of
 * bart_fit() keeps what R prints about its training data and build; a loaded one, as in R, does not. buffer, size: as bart_figure_json(). */
BART_API bart_status bart_summary(const bart_model* model, const char* label_1, const char* label_0, double prob_rule, char* buffer, size_t* size);
/* The number of rows of the training data of a model of bart_fit(); 0 for a loaded model */
BART_API int32_t bart_num_rows(const bart_model* model);

/* ---- Many models --------------------------------------------------------------------------------------------------------------- */

/* Out-of-fold predictions at every point of a grid. fold: 1, ..., num_folds for every row, or NULL for random folds. Every array of the grid
 * has num_points elements or is NULL, which means the value in options, as does a k that is NaN. out: num_rows x num_points. */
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

/* out: num_replicates x num_features, the share of every feature among the splits (count_trees: among the trees that use it) of num_replicates models of the
 * data, as R's investigate_var_importance() */
BART_API bart_status bart_replicate_inclusion(const bart_table* data, const double* y, const bart_options* options, int32_t num_replicates,
                                              int32_t count_trees, int32_t num_threads, bart_progress progress, void* user, double* out);
/* mean, sd: num_features x num_features, upper triangle (the rest NaN), over num_replicates models: how often two features interact, as R's
 * interaction_investigator() */
BART_API bart_status bart_replicate_interactions(const bart_table* data, const double* y, const bart_options* options, int32_t num_replicates,
                                                 int32_t num_threads, bart_progress progress, void* user, double* mean, double* sd);
/* out: num_replicates x num_tree_counts, the RMSE of models with tree_counts[j] trees on a share holdout_share of the rows held out at random, or in sample
 * (regression only), as R's rmse_by_num_trees() */
BART_API bart_status bart_rmse_by_num_trees(const bart_table* data, const double* y, const bart_options* options, const int32_t* tree_counts,
                                            int32_t num_tree_counts, int32_t num_replicates, int32_t in_sample, double holdout_share, int32_t num_threads,
                                            bart_progress progress, void* user, double* out);

/* Variable selection by permutation of the response (Bleich et al. 2014). inclusion: num_features, the average share of the splits; chosen:
 * num_features x 3, 1 for the features chosen by the local, the global max and the global SE rule. The features are those of a model
 * of this data. Nothing can be chosen if 1 / (num_permutations + 1) > alpha: alpha = 0.05 needs at least 19 permutations. The models have R's settings,
 * whatever options says: at most 250 iterations of burn-in, at least 100 samples, no sparse prior, and one chain for a regression but one per thread for a
 * classification, whose result therefore depends on num_threads even with a seed. */
BART_API bart_status bart_select_variables(const bart_table* data, const double* y, const bart_options* options, int32_t num_replicates,
                                           int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads,
                                           bart_progress progress, void* user, double* inclusion, int32_t* chosen);

/* As bart_select_variables(), with what a feature's inclusion must exceed to be chosen (infinite if nothing can be): local_cutoffs and
 * global_se_cutoffs num_features each, global_max_cutoff one number. Any of the outputs may be NULL. */
BART_API bart_status bart_select_variables_with_cutoffs(const bart_table* data, const double* y, const bart_options* options, int32_t num_replicates,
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

/* check_assumption_error_normality() and check_assumption_homoskedasticity(): the QQ plot of the residuals, and the residuals against the fitted values (x_is_fitted) or the response */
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
BART_API bart_status bart_plot_rmse_by_num_trees(const int32_t* tree_counts, int32_t num_tree_counts, const double* rmses, int32_t num_replicates,
                                                 int32_t in_sample, bart_figure** out);
/* cov_importance_test(), linearity_test(): the results of bart_permutation_test(); title: e.g. "bartMachine omnibus test for covariate importance" */
BART_API bart_status bart_plot_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value,
                                                int32_t classification, int32_t num_rows, const char* title, bart_figure** out);
/* var_selection_by_permute(): the results of bart_select_variables_with_cutoffs() */
BART_API bart_status bart_plot_variable_selection(const char* const* features, int32_t num_features, const double* inclusion, const int32_t* chosen,
                                                  const double* local_cutoffs, double global_max_cutoff, const double* global_se_cutoffs,
                                                  int32_t num_plot, bart_figure** out);

/* bartMachine(print_tree_illustrations = TRUE) (added in 2.3.0): the trees of a kept posterior sample, side by side in one picture. Not a bart_figure:
 * the size follows from the trees (90 pixels per leaf and one more per tree, at most 30000 wide; 90 per level and two more). At a split node is its rule,
 * "<feature> <= <value>", which sends a row to the left; at a leaf its value, on the scale of the response (probit for classification); numbers to 3
 * significant digits. Also for a model that was loaded, and for bart_extended_trees(); R has none for multiclass models and those built on the fits. */
/* Writes a PNG file for every kept sample into the directory (which exists; NULL: the working directory of the process), BART_sample_00001.png,
 * BART_sample_00002.png, ..., in the place of files of these names. progress (may be NULL) gets the share of the files written. The names are as for
 * fopen(). The pictures are compressed, but there are as many as samples: use it with few trees and samples. */
BART_API bart_status bart_print_tree_illustrations(const bart_model* model, const char* directory, bart_progress progress, void* user);
/* The PNG file of one sample (from 0) in memory; buffer, size: as bart_figure_png(). It is drawn at every call, also with buffer NULL. */
BART_API bart_status bart_tree_illustration(const bart_model* model, int32_t sample, uint8_t* buffer, size_t* size);
/* What is drawn, as JSON: {"width", "height", "trees": [{"x": [...], "depth": [...], "left": [...], "label": [...]}, ...]}, a number per node in the order of
 * bart_node_table(). x: the leaves of a tree are at 1, 2, ..., a split node midway between its daughters; left: the position of the left daughter in its
 * tree (the right one is the next), -1 for a leaf. buffer, size: as bart_figure_json(). */
BART_API bart_status bart_tree_layout_json(const bart_model* model, int32_t sample, char* buffer, size_t* size);
/* What R prints before it draws them, with verbose = TRUE; buffer, size: as bart_figure_json() */
BART_API bart_status bart_tree_illustrations_message(const bart_model* model, char* buffer, size_t* size);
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
#define BART_KIND_COUNT 15 /* since 2.4.0 */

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
  double conf_level;              /* of the intervals at fitting time (conf_level): 0.95 */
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
  /* counts (since 2.4.0) */
  int32_t negative_binomial;  /* 0 (default): Poisson; 1: the variance is mean + mean^2 / kappa */
  const double* exposure;     /* NULL: 1 each; or a positive number per row, which multiplies the row's mean */
  double prior_sd;            /* the prior standard deviation of the logarithm of the rate; NaN: from the counts and k */
  double dispersion_prior[2]; /* negative binomial: kappa / (1 + kappa) ~ Beta(a, b): 5, 3 */
  /* causal effects (since 2.4.0): 0 (default), or 1: the sparse prior for the covariates, in both models, but not for the treatment and the propensity
   * score, which have the fixed share 1 / (number of covariates + 2) of the splits each. BART_INVALID with sparse = 0 or with added_weights */
  int32_t sparse_covariates_only;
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
/* Counts (since 2.4.0; R's bart_machine_count()): log-linear BART (Murray 2021). y: whole numbers, not negative and not all 0. The options sample_k = 1,
 * num_warm_start and dispersed_starts are BART_INVALID, and so are q, nu, s_sq_y and sig_sq_est other than their defaults (there is no error variance). */
BART_API bart_status bart_fit_count(const bart_table* covariates, const double* y, const bart_options* options,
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
BART_API const char* bart_kind_name(int32_t kind); /* "regression", ..., "recurrent", "hurdle", "count", "multiclass_sequential", ...; "unknown" */

BART_API int32_t bart_wrapper_kind(const bart_wrapper* model);
BART_API int32_t bart_wrapper_use_missing_data(const bart_wrapper* model);
BART_API int32_t bart_wrapper_num_samples(const bart_wrapper* model);
/* The forests by role ("outcome", "propensity"; "event_1", ...; "intensity" (recurrent events and counts); "zero", "positive") */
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

/* What the file holds besides the forests, as in the table of kinds of R/inst/model_file_format.md: causal binary, propensity_mode,
 * overlap_rule, overlap_cut, exclude_flagged, conf_level, ate_draws, att_draws, atc_draws, estimates (3 x 4: ATE, ATT, ATC by mean, sd, lower,
 * upper), num_averaged, num_flagged, num_units, num_treated; survival and competing risks times, conf_level, num_subjects, num_records,
 * num_censored, event_counts; recurrent times, conf_level, num_subjects, num_records, num_events; hurdle log_transform, conf_level, num_rows,
 * num_zeros and seed (if any); counts ln_base_rate, dispersion (kappa of every sample; Poisson: empty), prior_sd, dispersion_prior, conf_level, num_rows, and what
 * else R's summary() has: base_rate, negative_binomial, num_trees, num_samples and, negative binomial, dispersion_mean, dispersion_lower, dispersion_upper */
BART_API bart_status bart_wrapper_summary(const bart_wrapper* model, bart_results** out);
/* What only fitting gives, at the training rows (none after loading): causal cate_draws (n x G), cate_mean, cate_sd, cate_lower, cate_upper,
 * mu_0, mu_1, sd_0, sd_1, sd_factual, sd_counterfactual, flagged, propensity (if any); survival record_subject (0-based), record_time (1-based
 * position in the grid), record_y; recurrent also record_num_previous, record_time_since; negative binomial counts dispersion_trace, kappa in every iteration ((iterations + 1) x chains) */
BART_API bart_status bart_wrapper_fit_results(const bart_wrapper* model, bart_results** out);

/* Causal: the effects at new rows (propensity_scores: the rows' if the model was given scores, else NULL): cate_draws, cate_mean, cate_sd,
 * cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1 */
BART_API bart_status bart_wrapper_causal_effects(const bart_wrapper* model, const bart_table* covariates, const double* propensity_scores,
                                                 double conf_level, int32_t num_threads, bart_results** out);
/* Survival and competing risks on the grid of K times; horizon of the RMST, NaN for the last time: times; survival_mean, survival_lower,
 * survival_upper (K x n); incidence_mean, incidence_lower, incidence_upper (K x nC, competing risks only); rmst, median (n x G); median_estimate,
 * median_lower, median_upper; average_survival (K x G), average_incidence and average_hazard (K x GC); summarized as R's predict(): rmst_mean,
 * rmst_sd, rmst_lower, rmst_upper (n), average_rmst_mean, _sd, _lower, _upper, rmst_horizon, average_survival_mean, _lower, _upper (K) and
 * average_incidence_mean, _lower, _upper (K x C, competing risks only) */
BART_API bart_status bart_wrapper_event_curves(const bart_wrapper* model, const bart_table* covariates, double horizon, double conf_level,
                                               int32_t num_threads, bart_results** out);
/* The ratio of the average hazards of event (1-based) over rows_1 and rows_0 at each grid time and of their sums (last): mean, median, lower,
 * upper */
BART_API bart_status bart_wrapper_hazard_ratio(const bart_wrapper* model, const bart_table* rows_1, const bart_table* rows_0, int32_t event,
                                               double conf_level, int32_t num_threads, bart_results** out);
/* Recurrent: the records of new subjects with their histories (as bart_fit_recurrent()), record_*; intensity_mean, intensity_sd,
 * intensity_lower, intensity_upper, cumulative_mean, cumulative_lower, cumulative_upper (per record); expected_draws (n x G), expected_mean,
 * expected_sd, expected_lower, expected_upper (per subject) */
BART_API bart_status bart_wrapper_recurrent(const bart_wrapper* model, const bart_table* covariates, const int32_t* offsets,
                                            const double* event_times, const double* end_time, double conf_level, int32_t num_threads,
                                            bart_results** out);
/* Hurdle: mean, sd, lower, upper of E(y | x), pi_lower, pi_upper, prob_zero, positive_mean, and with keep_draws mean_draws and predictive_draws
 * (n x G). seed of the predictive draws: NULL for the model's, or a fresh one if it has none. */
BART_API bart_status bart_wrapper_hurdle(const bart_wrapper* model, const bart_table* covariates, double conf_level, const int32_t* seed,
                                         int32_t keep_draws, int32_t num_threads, bart_results** out);
/* Counts: mean, sd, lower, upper of the expected count, pi_lower, pi_upper (the prediction interval of a new count, whole numbers, from its exact posterior
 * predictive distribution), prob_zero, and with keep_draws mean_draws (n x G). exposure: a positive number per row, or NULL for 1 each (the rates). */
BART_API bart_status bart_wrapper_count(const bart_wrapper* model, const bart_table* covariates, const double* exposure, double conf_level,
                                        int32_t keep_draws, int32_t num_threads, bart_results** out);
/* R's print() of the model (and summary() of a causal one), line for line: print.bartMachineCausal, print.bartMachineSurvival (survival,
 * competing risks, recurrent events), print.bartMachineHurdle or print.bartMachineCount. buffer, size: as bart_figure_json(). */
BART_API bart_status bart_wrapper_summary_text(const bart_wrapper* model, char* buffer, size_t* size);

/* ---- Multiclass classification (bartMachine 2.3.0): a response of K >= 3 classes -----------------------------------------------------------
 * As R's bartMachine() with a factor of more than two levels. Four methods: K - 1 sequential binary probit models, the multinomial probit with
 * independent utilities (R's default), or with correlated utilities and their covariance, and (since 2.4.0) multinomial logistic regression (Murray 2021), which
 * takes no sample_k = 1, num_warm_start or dispersed_starts. Saved as kinds 20-23 of version 3 of the model file,
 * with the class labels, which R's bart_machine_load() reads. */

#define BART_KIND_MULTICLASS_SEQUENTIAL 20
#define BART_KIND_MULTICLASS_PROBIT_INDEPENDENT 21
#define BART_KIND_MULTICLASS_PROBIT 22
#define BART_KIND_MULTICLASS_LOGIT 23

#define BART_MULTICLASS_SEQUENTIAL 0
#define BART_MULTICLASS_PROBIT_INDEPENDENT 1
#define BART_MULTICLASS_PROBIT 2
#define BART_MULTICLASS_LOGIT 3

typedef struct bart_multiclass bart_multiclass;

/* Set every member with bart_multiclass_options_default(). */
typedef struct {
  size_t size;
  int32_t method;              /* BART_MULTICLASS_PROBIT_INDEPENDENT (default), _SEQUENTIAL, _PROBIT or _LOGIT */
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
 * models; probit: the classes of the utilities, then the reference class; probit_independent and logit: the class of every forest. */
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
BART_API bart_status bart_multiclass_credible_intervals(const bart_multiclass* model, const bart_table* data, double conf_level, int32_t num_threads,
                                                        double* intervals);
/* What fitting gives (none after loading): p_hat_train (n x K), counts (K x K, [actual + K * predicted]), misclassified, brier, log_loss of the
 * in-sample probabilities, num_leaves_1, ... ((iterations + 1) x chains per forest) and, for the probit, sigma22 */
BART_API bart_status bart_multiclass_fit_results(const bart_multiclass* model, bart_results** out);
/* The errors of probabilities prob (num_rows x K) for the classes y: counts, misclassified, brier, log_loss */
BART_API bart_status bart_multiclass_errors(const int32_t* y, const double* prob, int32_t num_rows, int32_t num_classes, bart_results** out);
/* probit: the covariance of the utilities of every kept sample, D x D x num_samples (D = K - 1), in the order of bart_multiclass_class_order();
 * BART_INVALID for the other methods */
BART_API bart_status bart_multiclass_covariances(const bart_multiclass* model, double* out);
/* R's summary() (and print()) of the model, line for line (summary_multiclass): the version line, the class order or the reference class
 * and the mean covariance of the utilities, n, the build and the in-sample confusion matrix. A model of bart_fit_multiclass() keeps what R
 * prints about its training data and build; a loaded one, as in R, does not ("NA"). buffer, size: as bart_figure_json(). */
BART_API bart_status bart_multiclass_summary(const bart_multiclass* model, char* buffer, size_t* size);

/* ---- Convergence diagnostics (bartMachine 2.3.0): R's bart_machine_convergence_diagnostics() and its print() -----------------------------
 * R-hat (rank-normalised split), bulk and tail effective sample size and the Geweke z-score of each chain (Vehtari et al. 2021; Geweke 1992), as
 * R computes them, of sigma^2 (regression), k (if sampled), the number of leaves of the sum of trees and f(x) at rows of the training data
 * (for classification on the probit scale). A loaded model, as in R, has the kept draws only: no k, and its chains are cut as for f(x).
 * training: the training data, needed only to check f(x) (only the rows checked are used); NULL if no rows are checked. rows: NULL for
 * num_rows evenly spaced rows (R's unique(round(seq(1, n, length.out = min(num_rows, n)))); 0: f(x) is not checked), else num_rows row
 * numbers from 1. R's defaults: num_rows 50, rhat_threshold 1.01, geweke_frac1 0.1, geweke_frac2 0.5, geweke_z_threshold 1.96.
 * The results, one entry per quantity (Q in all, in the order sigma^2, k, number of leaves, then the rows): quantity (0 sigma^2, 1 k, 2 number
 * of leaves, 3 f(x), 5 tau^2), row (from 1; NaN but for f(x)), rhat, ess_bulk, ess_tail, flag (1: rhat > rhat_threshold), geweke_z_max (the largest
 * |z| over the chains), geweke_flag (1: geweke_z_max > geweke_z_threshold), geweke_z (Q x num_chains; NaN for a chain not used); and
 * max_rhat, converged (1, 0; NaN when no R-hat could be computed), num_chains, draws_per_chain, thin, draws_per_chain_f, chains_f (the
 * chains used for f(x), from 1), rows, rhat_threshold, geweke_frac (2 numbers), geweke_z_threshold, dispersed_starts, classification; and, only
 * for a model with a censored response, censored (1), and for a model that R's k_fold_cv() refuses (a linear part, random intercepts, a censored
 * response or nonparametric errors, but for an ordinal model), k_fold_cv (0); since 2.4.0 for a heteroskedastic model, whose sigma^2 is a constant, heteroskedastic (1).
 * A statistic is NaN (R's NA) when a chain has fewer than 4 draws or a quantity does not vary. */
BART_API bart_status bart_convergence_diagnostics(const bart_model* model, const bart_table* training, int32_t num_rows, const int32_t* rows,
                                                  double rhat_threshold, double geweke_frac1, double geweke_frac2, double geweke_z_threshold,
                                                  int32_t num_threads, bart_results** out);
/* R's print() of the diagnostics (print.bartMachine_convergence), line for line; max_rows_shown: the most flagged rows listed (10 in R).
 * buffer, size: as bart_figure_json(). */
BART_API bart_status bart_convergence_text(const bart_results* diagnostics, int32_t max_rows_shown, char* buffer, size_t* size);

/* ---- The linearity test, the early stop of permutation tests, the nodes and the model matrix (added in 2.3.0) ---------------------------- */

/* The residuals that R's linearity_test(X = data, y = y) models (see bart_linearity_test()): what the least-squares
 * regression of y on the model matrix of data (bart_model_matrix() with the default options) leaves. out: num_rows residuals, NaN for the rows
 * with missing values, which the regression leaves out. */
BART_API bart_status bart_ols_residuals(const bart_table* data, const double* y, double* out);
/* R's linearity_test(X = data, y = y), whole: a model with these options (regression) of bart_ols_residuals(data, y), whose fit is compared with
 * that of num_permutations models of null draws: the residuals on the same design of the residuals with random signs, each divided by
 * sqrt(1 - its leverage). Unlike permuting the residuals, which bart_permutation_test_ex() of them does, the signs keep each residual's size on
 * its record, so the test keeps its level with noise of unequal variances. stop_after, num_done, the outputs and p_value as for
 * bart_permutation_test_ex(). No value of data may be missing. */
BART_API bart_status bart_linearity_test(const bart_table* data, const double* y, const bart_options* options, int32_t num_permutations,
                                         int32_t stop_after, int32_t num_threads, bart_progress progress, void* user, double* fit,
                                         double* permuted_fits, int32_t* num_done, double* p_value);
/* out: stop_after for R's stop_alpha of cov_importance_test() and linearity_test(): max(1, floor(stop_alpha * (num_permutations + 1) + 1e-8)),
 * the number of permuted models at least as good as the model after which the p-value is above stop_alpha whatever the others do; 0 (never stop)
 * for stop_alpha NaN. stop_alpha must be between 0 and 1. */
BART_API bart_status bart_permutation_stop_after(double stop_alpha, int32_t num_permutations, int32_t* out);
/* bart_permutation_test() that ends with the permutation, in their order, that is the stop_after-th to fit at least as well as the model (0:
 * none; the sequential p-value of Besag and Clifford 1991, as R's stop_alpha). num_done: the number of permuted_fits written (num_permutations
 * without a stop); permuted_fits must have room for num_permutations. p_value: (b + 1) / (num_done + 1). The result does not depend on num_threads.
 * Any of the outputs may be NULL. */
BART_API bart_status bart_permutation_test_ex(const bart_table* data, const double* y, const bart_options* options, const int32_t* columns,
                                              int32_t num_columns, int32_t num_permutations, int32_t stop_after, int32_t num_threads,
                                              bart_progress progress, void* user, double* fit, double* permuted_fits, int32_t* num_done,
                                              double* p_value);
/* out: num_rows x bart_count_features(data, options), column-major, the model matrix that the trees of a model of data with these options
 * would split on, its columns named by bart_feature_names_of(): the numeric columns, an indicator per level of each factor and, with
 * use_missing_data and missing_indicators, those of missing values. NaN where a value is missing. options NULL: the defaults, which give R's
 * dummify_data(). */
BART_API bart_status bart_model_matrix(const bart_table* data, const bart_options* options, double* out);

/* The nodes of a model's trees. A model does not keep its training data: training is the table it was fitted to (with as many rows, for a model
 * of bart_fit()), whose rows these functions place in the leaves. new_data: other rows with the model's columns, or NULL for the training data. */
/* out: num_rows x num_samples x num_trees, element (i, g, m) at i + num_rows * (g + num_samples * m): the leaf that row i of data reaches in
 * tree m of sample g, by its position in the tree (the node column of bart_node_table()) */
BART_API bart_status bart_leaves(const bart_model* model, const bart_table* data, int32_t* out);
/* R's node_prediction_training_data_indices(): out n_star x num_samples x num_trees x n (n_star rows of new_data, n of training), element
 * (s, g, m, i) at s + n_star * (g + num_samples * (m + num_trees * i)): 1 if row s of new_data and training row i reach the same leaf of tree m
 * of sample g, else 0. (bart_leaves() gives the same in far less memory.) */
BART_API bart_status bart_same_leaf(const bart_model* model, const bart_table* training, const bart_table* new_data, uint8_t* out);
/* R's get_projection_weights() (without regression_kludge): out n_star x n, the average over the samples of the sum over the trees of
 * 1 / (num_trees * the training rows in the leaf) for the training rows in the leaf of each row of new_data */
BART_API bart_status bart_projection_weights(const bart_model* model, const bart_table* training, const bart_table* new_data, int32_t num_threads,
                                             double* out);
/* R's extract_raw_node_data(model, g = sample + 1) as a table: a row per node of every tree of posterior sample `sample` (0-based), the trees in
 * their order, the nodes of a tree root first and the two daughters of a node next to each other after it. Every result has one number per row
 * (NaN: none):
 *   tree            0, ..., num_trees - 1
 *   node            the position in the tree, 0 for the root (R's string_id "tree<tree + 1>_node<node>")
 *   depth           0 for the root
 *   is_leaf         1 or 0
 *   left            the position of the left daughter, the right one being the next; NaN for a leaf
 *   split_feature   the feature split on (0-based, as bart_feature_name()); NaN for a leaf (R's splitAttributeM)
 *   split_value     rows with a value at most this go left; NaN for a leaf (R's splitValue)
 *   missing_right   1 if rows missing the feature go right (R's sendMissingDataRight)
 *   leaf_value      the value of a leaf on the scale of the trees (the response scaled to -1/2, ..., 1/2, or the probit); NaN for a split (R's y_pred)
 *   num_records     the training rows in the node; NaN if training is NULL (R's n_eta)
 *   y_avg           of a leaf: the average of what its tree was fitted to, kept only with the option keep_leaf_y_avg; else NaN
 *   posterior_mean, posterior_variance   of a leaf value (R's posterior_mean, posterior_var): need training, the mean also y_avg; NaN for a
 *                   loaded model, which has neither its record of sigma^2 nor k
 * Free it with bart_results_free(). */
BART_API bart_status bart_node_table(const bart_model* model, const bart_table* training, int32_t sample, bart_results** out);

/* ---- R's messages and warnings (added in 2.3.0), for a "verbose" option of a language ----------------------------------------------------
 * Texts as R prints them, line for line. buffer, size: as bart_figure_json(). A warning that does not apply is the empty text (size 1). */

/* What bartMachine(verbose = TRUE) prints before the sampler starts (then R prints its iterations; see bart_progress). target_level: of classification,
 * the name of the level coded 1 (NULL: "1"); integer_response: 1 if the response was given in an integer type of the language (R then warns
 * that it runs a regression). */
BART_API bart_status bart_fit_messages(const bart_table* data, const bart_options* options, const char* target_level, int32_t integer_response,
                                       char* buffer, size_t* size);
/* The warning of var_selection_by_permute() when 1 / (num_permutations + 1) > alpha, so that no variable can be selected */
BART_API bart_status bart_permutations_warning(int32_t num_permutations, double alpha, char* buffer, size_t* size);
/* predict()'s warning about features of new data that the training data did not have, which are ignored: extra columns and new levels of a factor.
 * (R also warns when it leaves out rows with missing values, for a model without use_missing_data; here those predictions are an error.) */
BART_API bart_status bart_new_data_warning(const bart_model* model, const bart_table* data, char* buffer, size_t* size);
BART_API bart_status bart_wrapper_new_data_warning(const bart_wrapper* model, const bart_table* covariates, char* buffer, size_t* size);
BART_API bart_status bart_multiclass_new_data_warning(const bart_multiclass* model, const bart_table* data, char* buffer, size_t* size);
/* What bartMachine(verbose = TRUE) prints when it starts to build a multiclass model */
BART_API bart_status bart_multiclass_fit_messages(int32_t num_classes, const bart_multiclass_options* multiclass_options, char* buffer, size_t* size);

/* ---- Cross-validation as in R (added in 2.3.0): k_fold_cv(), bartMachineCV() and var_selection_by_permute_cv() --------------------------- */

/* The error that a choice among settings minimizes (R's loss_function). For classification one of the first three; BART_LOSS_RPS, the ranked probability score,
 * is for ordinal models only (bart_ordinal_k_fold_cv(), bart_fit_ordinal_cv()), whose default it is in R. Added in 2.4.0: BART_LOSS_RMSE and
 * BART_LOSS_LOG_DENSITY, minus the mean log predictive density of the held-out responses, are for regression. There the first three, among them the default of
 * bart_cv_options_default(), mean none given: the RMSE or, where heteroskedastic models are compared with others, the log density */
enum { BART_LOSS_BRIER = 0, BART_LOSS_LOG = 1, BART_LOSS_MISCLASSIFICATION = 2, BART_LOSS_RPS = 3, BART_LOSS_RMSE = 4, BART_LOSS_LOG_DENSITY = 5 };
enum { BART_SEARCH_GRID = 0, BART_SEARCH_RANDOM = 1, BART_SEARCH_HALVING = 2, BART_SEARCH_BAYESOPT = 3 };

/* R's k_fold_cv() at each of the P points of a grid (NULL: the one point of options). With response_transform the predictions and errors are on the scale of y. fold and num_folds as for bart_cross_validate(), from which it
 * differs in that, as in R, a fold's model of a regression has one chain unless options->num_chains is set. prob_rule: the probability above which the
 * class coded 1 is predicted (0.5 in R). The results: folds (num_rows; from 1), y_hat (num_rows x P; for classification, probabilities), k, nu, q,
 * alpha, num_trees (P each), and by point
 *   regression      L1_err, L2_err, rmse, PseudoRsq; of a quantile instead check_loss, PseudoR1, share_below (those of bart_quantile_errors()), and oos_error is
 *                   the check loss. With BART_LOSS_LOG_DENSITY also log_density, the mean log predictive density of the responses on the scale of y, and
 *                   pointwise_log_density (num_rows x P), that of each; as in R, the folds' models then have other seeds than with the other losses
 *   classification  confusion_matrix (3 x 3P: the points' matrices side by side; actual classes in rows, predicted in columns, the class coded 1 first,
 *                   the shares of errors in the margins), misclassification_error (both rounded to 3 decimals as in R), brier_score, log_loss
 * and oos_error (P): the RMSE or the error that loss names (minus log_density); best: the point (from 0) with the smallest, the first of ties (NaN: none is defined). */
BART_API bart_status bart_k_fold_cv(const bart_table* data, const double* y, const bart_options* options, const bart_grid* grid, const int32_t* fold,
                                    int32_t num_folds, int32_t loss, double prob_rule, int32_t num_threads, bart_progress progress, void* user,
                                    bart_results** out);

/* The arguments of R's bartMachineCV() besides those of the model. Set every member with bart_cv_options_default(). An array that is NULL has R's
 * default: num_trees 50 and 200; k 2, 3, 5 for regression and 0.5, 1, 2 for classification, or only 2 if k is drawn (sample_k); (nu, q) (3, 0.9),
 * (3, 0.99), (10, 0.75) for regression; alpha and num_cuts those of the options. */
typedef struct {
  size_t size;
  const int32_t* num_trees_cvs;
  int32_t num_num_trees_cvs;
  const double* k_cvs;
  int32_t num_k_cvs;
  const double *nu_cvs, *q_cvs; /* pairs (R's nu_q_cvs), for regression only */
  int32_t num_nu_q_cvs;
  const double* alpha_cvs;
  int32_t num_alpha_cvs;
  const int32_t* num_cuts_cvs;  /* 0: the values of the data (R's NULL) */
  int32_t num_num_cuts_cvs;
  const int32_t* folds;         /* 1, ..., num_folds for every row, or NULL for random folds, which follow from the seed */
  int32_t num_folds;            /* 5 */
  int32_t search;               /* BART_SEARCH_GRID (default), or a search between the smallest and the largest of the values above */
  int32_t search_budget;        /* the work of a search, in settings; 0: the size of the grid */
  int32_t loss;                 /* BART_LOSS_BRIER (default), ... */
  double prob_rule;             /* 0.5 */
  double cv_chain_share;        /* 1: the share of the burn-in and the samples that the folds' models have */
  int32_t share_models;         /* 1: settings that differ in (nu, q) only share their models where that is accurate */
  /* added in 2.4.0. 0 and 1 compare both values of the option; one value is the same as setting the option, NULL (the default) leaves it as it is. Not for
   * multiclass models. A drawn k (sample_k 1) is one more setting for each combination of the others, whatever k_cvs is */
  const int32_t* sample_k_cvs;
  int32_t num_sample_k_cvs;
  const int32_t* sparse_cvs;
  int32_t num_sparse_cvs;
  /* likewise, for bart_fit_regression_cv() (bart_fit_cv() takes no 1). nu and q have no effect on a heteroskedastic model, so only the first pair is tried */
  const int32_t* heteroskedastic_cvs;
  int32_t num_heteroskedastic_cvs;
} bart_cv_options;
BART_API void bart_cv_options_default(bart_cv_options* options, size_t size);

/* R's bartMachineCV(): tries the settings by cross-validation and builds the model of all rows with the best one. cv_options may be NULL for the
 * defaults. stats (may be NULL): the settings tried in the order of their errors, the chosen one first (R's cv_stats): k, nu, q, num_trees,
 * oos_error, percent_diff (R's "% diff with lowest"; with BART_LOSS_LOG_DENSITY, whose errors can have any sign, that of their exponentials), alpha, num_cuts (NaN: the values of the data), share (of the length of the chains that the error is
 * from; only settings with 1 are chosen); folds; and of a search its trials in their order (R's cv_trials): trial_k, trial_nu, trial_q, trial_alpha,
 * trial_num_trees, trial_share, trial_oos_error, trial_round, trial_num_cuts. With two values of sample_k_cvs or sparse_cvs also sample_k or sparse (1 or 0),
 * and of a search trial_sample_k or trial_sparse; bart_fit_regression_cv() likewise has heteroskedastic and trial_heteroskedastic. */
BART_API bart_status bart_fit_cv(const bart_table* data, const double* y, const bart_options* options, const bart_cv_options* cv_options,
                                 int32_t num_threads, bart_progress progress, void* user, bart_model** out, bart_results** stats);
/* What bartMachineCV(verbose = TRUE) prints of the settings: before it tries them (stats NULL), or of the one it chose */
BART_API bart_status bart_cv_messages(const bart_options* options, const bart_cv_options* cv_options, const bart_results* stats, char* buffer,
                                      size_t* size);
/* The same for a multiclass model: a grid of num_trees, k and alpha only. The folds' models have the options of the model that is then built, so k is
 * fixed unless options->sample_k is 1. Without k_cvs it is 0.5, 1 and 2, but 1, 2 and 3.5 for BART_MULTICLASS_LOGIT. stats: k, num_trees, alpha, brier_score, log_loss, misclassification_error, oos_error, percent_diff; folds. */
BART_API bart_status bart_fit_multiclass_cv(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes,
                                            const bart_options* options, const bart_multiclass_options* multiclass_options,
                                            const bart_cv_options* cv_options, int32_t num_threads, bart_progress progress, void* user,
                                            bart_multiclass** out, bart_results** stats);
BART_API bart_status bart_multiclass_cv_messages(const bart_options* options, const bart_multiclass_options* multiclass_options,
                                                 const bart_cv_options* cv_options, const bart_results* stats, char* buffer, size_t* size);

/* R's var_selection_by_permute_cv(): which of the three rules of bart_select_variables() selects the features that predict best out of fold, and what it
 * selects from all rows. fold, num_folds: as above. R's defaults: num_folds 5, num_replicates 5, num_permutations 100, num_trees 20, alpha 0.05,
 * num_trees_final 50 (of the models that predict), prob_rule 0.5. The selecting models have R's settings: one chain for regression, at most
 * 250 iterations of burn-in, at least 100 samples, no sparse prior. For classification they have, as in R, one chain per thread whatever
 * options->num_chains says, so the result depends on num_threads even with a seed. The results: folds, error_by_method (num_folds x 3: the squared errors, or the numbers
 * misclassified, of the local, the global max and the global SE rule), best_method (0, 1 or 2: the rule), important_vars_cv (the features it selects,
 * from 0, in the order of their names; may be empty), inclusion (num_features) and chosen (num_features x 3, 1 or 0) of all rows. */
BART_API bart_status bart_select_variables_cv(const bart_table* data, const double* y, const bart_options* options, const int32_t* fold,
                                              int32_t num_folds, int32_t num_replicates, int32_t num_permutations, int32_t num_trees, double alpha,
                                              int32_t num_trees_final, double prob_rule, int32_t num_threads, bart_progress progress, void* user,
                                              bart_results** out);

/* ---- More of what is in a model (added in 2.3.0) --------------------------------------------------------------------------------------- */

/* out: num_samples x num_features: the number of splits on each feature, or with count_trees the number of trees that split on it (R's
 * get_var_counts_over_chain(type = "trees")) */
BART_API bart_status bart_inclusion_counts(const bart_model* model, int32_t count_trees, int32_t* out);
/* out: num_features, the share of each feature in the sum of those counts (R's get_var_props_over_chain()) */
BART_API bart_status bart_inclusion_shares(const bart_model* model, int32_t count_trees, double* out);
/* out: num_features, the posterior means of the split probabilities of the sparse prior (R's fit$split_probs). BART_INVALID for a model without the
 * sparse prior, and for a loaded one, which does not keep them. */
BART_API bart_status bart_split_probabilities(const bart_model* model, double* out);
/* out: (num_iterations + 1) x num_chains, the draws of the concentration of their Dirichlet distribution (R's fit$split_concentrations) */
BART_API bart_status bart_split_concentrations(const bart_model* model, double* out);
/* As bart_projection_weights(), with R's regression_kludge = TRUE: times the slope of the least-squares line of the predictions at new_data on the
 * averages of y (the response of training) with these weights. Regression only. R's lm() gives the same slope to about 12 digits. */
BART_API bart_status bart_scaled_projection_weights(const bart_model* model, const bart_table* training, const double* y, const bart_table* new_data,
                                                    int32_t num_threads, double* out);
/* bart_convergence_diagnostics() of a multiclass model of bart_fit_multiclass(): the number of leaves of every forest (quantity 2) and the probability
 * of every class at the rows (quantity 4, all rows of the first class first), with one more result: class, the code of the class of each
 * quantity (for the leaves, of the forest's). A loaded model has no record of its chains: BART_INVALID. */
BART_API bart_status bart_multiclass_convergence_diagnostics(const bart_multiclass* model, const bart_table* training, int32_t num_rows,
                                                             const int32_t* rows, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                                                             double geweke_z_threshold, int32_t num_threads, bart_results** out);
BART_API bart_status bart_multiclass_convergence_text(const bart_multiclass* model, const bart_results* diagnostics, int32_t max_rows_shown,
                                                      char* buffer, size_t* size);

/* ---- Models whose sampler does more than the trees (added in 2.3.0): a linear part, random intercepts, censored and ordinal responses,
 * heteroskedastic noise, nonparametric errors: R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic,
 * nonparametric_errors, or an ordered factor of three or more levels as the response. Saved as version 3 of the model file, which R reads. The parts can be combined, but censoring and
 * heteroskedastic noise need a regression, and the cloglog link takes neither a linear part nor random intercepts. */

#define BART_KIND_LINEAR_PART 30
#define BART_KIND_RANDOM_INTERCEPTS 31
#define BART_KIND_ORDINAL 32
#define BART_KIND_HETEROSKEDASTIC 33
#define BART_KIND_BCF 34
#define BART_KIND_CENSORED 35
#define BART_KIND_LOG_RESPONSE 36
#define BART_KIND_QUANTILE 37 /* added in 2.4.0 */
#define BART_KIND_NONPARAMETRIC_ERRORS 38 /* added in 2.4.0 */

typedef struct bart_extended bart_extended;

/* Set every member with bart_extended_options_default(). */
typedef struct {
  size_t size;
  const char* const* linear_covariates; /* names of columns of numbers of the table: they enter linearly and the trees do not split on them */
  int32_t num_linear_covariates;
  const char* random_intercepts;        /* the name of a factor whose levels are the groups, or NULL; the trees do not split on it either */
  const double* y_upper;                /* regression: the response of row i lies between y[i] and y_upper[i] (equal: observed exactly; infinite: right
                                           censored, as R's censored); NULL: all observed */
  int32_t heteroskedastic;              /* regression: 1 if the standard deviation of the noise depends on the predictors */
  int32_t num_variance_trees;           /* 50: of its forest */
  int32_t ordinal_link;                 /* 0: probit, 1: cumulative cloglog */
  double prob_rule;                     /* 0.5: classification, for the confusion matrix of the summary */
  double variance_prior_sd;             /* 1.5; heteroskedastic models (added in 2.4.0): the prior standard deviation of log s^2(x), from 0.01 to 10, for any
                                           number of variance trees. s(x) is a priori within a factor of exp(variance_prior_sd) of the prior estimate of sigma
                                           with a probability of about 95%. Another value than 1.5 is an error if no model is heteroskedastic */
} bart_extended_options;
BART_API void bart_extended_options_default(bart_extended_options* options, size_t size);

/* Regression (options->classification 0) or classification (1; y is 1 or 0). labels: NULL, or of a classification the names of the levels coded 1 and 0.
 * The weights and interaction constraints of options are on all columns of the table; the constraints must not name one the trees do not split on. */
BART_API bart_status bart_fit_extended(const bart_table* data, const double* y, const char* const* labels, const bart_options* options,
                                       const bart_extended_options* extended_options, int32_t num_threads, bart_progress progress, void* user,
                                       bart_extended** out);
/* An ordinal response: level holds 0, ..., num_labels - 1 for the labels from the lowest to the highest, each of which occurs; at least 3 */
BART_API bart_status bart_fit_ordinal(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                      const bart_options* options, const bart_extended_options* extended_options, int32_t num_threads,
                                      bart_progress progress, void* user, bart_extended** out);
/* bart_fit_cv() for options with response_transform BART_TRANSFORM_LOG. The errors in stats are on the logarithmic scale, as in R, but for
 * BART_LOSS_LOG_DENSITY, which is of the density of y */
BART_API bart_status bart_fit_extended_cv(const bart_table* data, const double* y, const bart_options* options, const bart_cv_options* cv_options,
                                          int32_t num_threads, bart_progress progress, void* user, bart_extended** out, bart_results** stats);
/* Added in 2.4.0: R's bartMachineCV() of a regression whose models may be heteroskedastic: heteroskedastic_cvs of cv_options compares them with others, and
 * heteroskedastic = 1 in extended_options (with num_variance_trees and variance_prior_sd; may be NULL; no other part is cross-validated) or one value, 1, of heteroskedastic_cvs
 * tries only them. The chosen model is of one of two kinds, so one of *model and *extended is set and the other NULL: *extended for a heteroskedastic model or one
 * of log(y) (response_transform), else *model, the same as that of bart_fit_cv(). stats as there. bart_cv_messages() gives the messages: give it
 * the one value 1 in heteroskedastic_cvs where extended_options has heteroskedastic = 1 */
BART_API bart_status bart_fit_regression_cv(const bart_table* data, const double* y, const bart_options* options, const bart_extended_options* extended_options,
                                            const bart_cv_options* cv_options, int32_t num_threads, bart_progress progress, void* user, bart_model** model,
                                            bart_extended** extended, bart_results** stats);
/* Added in 2.4.0: bart_k_fold_cv() of a regression that extended_options may make heteroskedastic, on which nu and q have no effect */
BART_API bart_status bart_regression_k_fold_cv(const bart_table* data, const double* y, const bart_options* options, const bart_extended_options* extended_options,
                                               const bart_grid* grid, const int32_t* fold, int32_t num_folds, int32_t loss, int32_t num_threads,
                                               bart_progress progress, void* user, bart_results** out);
/* Added in 2.4.0: both of these, with what the predictions, and so the errors, are of the posterior draws (regression; see bart_predict_via()). extended_options NULL: bart_k_fold_cv();
 * else bart_regression_k_fold_cv(), and prob_rule is not used. With another summary than the mean no two points of the grid share models. Of models of log(y) with the mean
 * also unreliable_means (by point): see bart_unreliable_means_warning() */
BART_API bart_status bart_k_fold_cv_via(const bart_table* data, const double* y, const bart_options* options, const bart_extended_options* extended_options,
                                        const bart_grid* grid, const int32_t* fold, int32_t num_folds, int32_t loss, double prob_rule,
                                        int32_t summarize_posterior_via, int32_t num_threads, bart_progress progress, void* user, bart_results** out);
/* R's warning that a few extreme draws rule the posterior means of a model of log(y) at some rows, so that these predictions can be far too large: where the effective number of draws
 * of E(y | x), (sum of D)^2 / sum of D^2, is below 10% of them, or a draw is infinite. num_unreliable: the number of these rows, which is unreliable_means of the results of
 * bart_extended_predict(), bart_extended_predict_via(), bart_extended_held_out_errors(), bart_k_fold_cv_via() and the two functions it stands for (of several points give the largest); 0: the empty text.
 * buffer, size: as bart_figure_json() */
BART_API bart_status bart_unreliable_means_warning(int32_t num_unreliable, int32_t num_rows, char* buffer, size_t* size);
BART_API void bart_extended_free(bart_extended* model);
BART_API bart_status bart_extended_save(const bart_extended* model, const char* path);
BART_API bart_status bart_extended_load(const char* path, bart_extended** out);
BART_API bart_status bart_extended_serialize(const bart_extended* model, unsigned char* buffer, size_t* size); /* as bart_serialize() */
BART_API bart_status bart_extended_deserialize(const unsigned char* buffer, size_t size, bart_extended** out);

BART_API int32_t bart_extended_kind(const bart_extended* model); /* BART_KIND_...: the first that applies of 37, 36, 32, 38, 33, 31, 30, 35 */
BART_API int32_t bart_extended_is_classification(const bart_extended* model); /* 1 for two classes, 0 for regression and ordinal */
BART_API int32_t bart_extended_is_censored(const bart_extended* model);
BART_API int32_t bart_extended_is_heteroskedastic(const bart_extended* model);
/* 1 for a model of log(y) (response_transform): mean, lower, upper and draws of bart_extended_predict() are of E(y | x), prediction_lower and prediction_upper of a
 * new y, on the scale of y. All else is on the logarithmic scale: sd_mean and sd_draws, bart_extended_linear_part(), bart_extended_trees() with its sigma^2 and
 * residuals, in_sample_mean and the summary. It needs none of the other parts */
BART_API int32_t bart_extended_is_log_response(const bart_extended* model);
/* The quantile that the model is of (added in 2.4.0); NaN: none. mean, lower, upper and draws of bart_extended_predict() are of that quantile of y, and there are no
 * prediction_lower, prediction_upper, sd_mean and sd_draws: for an interval that contains a new y, fit a model for each end. sigma^2 is the variance of the working
 * (asymmetric Laplace) errors, not that of the noise. A quantile model may have linear covariates and random intercepts, and needs neither */
BART_API double bart_extended_quantile(const bart_extended* model);
BART_API double bart_extended_prior_k(const bart_extended* model); /* the k of a quantile model, also of a loaded one; else NaN */
/* 1 for a model with nonparametric_errors (added in 2.4.0): the mean of bart_extended_predict() is E(y | x), f(x) plus the mean of the errors in every draw, the
 * intervals of a new response are of the mixture itself, and the variance of the errors is where sigma^2 is for normal errors */
BART_API int32_t bart_extended_has_nonparametric_errors(const bart_extended* model);
BART_API int32_t bart_extended_num_samples(const bart_extended* model);
/* The labels of an ordinal model, from the lowest, or of a classification (that coded 1 first); 0 for regression */
BART_API int32_t bart_extended_num_labels(const bart_extended* model);
BART_API const char* bart_extended_label(const bart_extended* model, int32_t i);
BART_API int32_t bart_extended_num_linear_covariates(const bart_extended* model);
BART_API const char* bart_extended_linear_covariate(const bart_extended* model, int32_t i);
BART_API const char* bart_extended_random_intercepts(const bart_extended* model); /* the name of the column; NULL: none */
BART_API int32_t bart_extended_num_groups(const bart_extended* model);
BART_API const char* bart_extended_group(const bart_extended* model, int32_t i);
/* The trees of the model as a bart_model of its own (free it with bart_free()), for what is asked about trees: its columns and features, split counts and
 * shares, tree shapes, the draws of sigma^2, the record of the sampler. Its predictions leave the other parts of the model out. */
BART_API bart_status bart_extended_trees(const bart_extended* model, bart_model** out);

/* At the rows of data, which must have every column of the training data. A group that the training data did not have has the intercept 0 and the variance of the
 * intercepts as further noise. The results: mean (n; the response, the probability of the class coded 1, or the latent mean of an ordinal
 * model), lower and upper (its central credible interval); regression, but of a quantile: prediction_lower and prediction_upper (the interval of a new response), sd_mean (the
 * posterior mean of the standard deviation of the noise); ordinal: class_probs (n x K) and class (n: the most probable level, from 0). With keep_draws also draws
 * (n x num_samples), sd_draws (regression, n x num_samples) and class_draws (ordinal, n x (num_samples * K), level after level).
 * Added in 2.4.0, regression: y_hat (n), the prediction, which is the mean here; and of a model of log(y) unreliable_means (1), see bart_unreliable_means_warning(). */
BART_API bart_status bart_extended_predict(const bart_extended* model, const bart_table* data, double conf_level, int32_t keep_draws,
                                           int32_t num_threads, bart_results** out);
/* Added in 2.4.0: the same, with y_hat the summary of the draws of what mean is of (regression; see bart_predict_via()). unreliable_means only with the mean. */
BART_API bart_status bart_extended_predict_via(const bart_extended* model, const bart_table* data, double conf_level, int32_t keep_draws,
                                               int32_t summarize_posterior_via, int32_t num_threads, bart_results** out);
/* R's bart_machine_convergence_diagnostics() of the model: bart_convergence_diagnostics() with f(x) of the whole model, the linear part and the random
 * intercepts included, not of its trees alone (bart_extended_trees()): the latent mean of an ordinal model, on the logarithmic scale for a model of log(y),
 * on the probit scale for classification. With random intercepts also the variance between the groups, tau^2 (quantity 5, after the number of leaves; its kept
 * draws, in the chains used for f(x)). training needs every column of the training data. The arguments and results are those of
 * bart_convergence_diagnostics(), and log_response (1 or 0); bart_convergence_text() prints them. */
BART_API bart_status bart_extended_convergence_diagnostics(const bart_extended* model, const bart_table* training, int32_t num_rows, const int32_t* rows,
                                                           double rhat_threshold, double geweke_frac1, double geweke_frac2, double geweke_z_threshold,
                                                           int32_t num_threads, bart_results** out);
/* R's get_linear_part(), what the model has of: beta (num_samples x linear covariates, per unit of each), random_intercepts (num_samples x groups), tau_sq
 * (num_samples), on the scale of the response (classification and ordinal: the probit scale) */
BART_API bart_status bart_extended_linear_part(const bart_extended* model, bart_results** out);
/* R's get_cutpoints(): cutpoints (num_samples x (K - 1)) */
BART_API bart_status bart_extended_cutpoints(const bart_extended* model, bart_results** out);
/* R's get_error_density() of a model with nonparametric_errors (added in 2.4.0): the density of the errors y - E(y | x) at the num_points points of grid or, if it
 * is NULL, at 201 points between the 0.001 and the 0.999 quantile. The results: grid (G), density (G; its posterior mean, the predictive density of an error),
 * intervals (G x 2; central credible intervals of level conf_level), density_posterior_samples (G x num_samples), num_clusters and concentration (num_samples) */
BART_API bart_status bart_extended_error_density(const bart_extended* model, const double* grid, int32_t num_points, double conf_level, int32_t num_threads,
                                                 bart_results** out);
/* R's bart_machine_aft_survival() of a censored model of the time (log_scale 0) or of its logarithm (1), at num_times increasing times; horizon: NaN for the
 * last. The results have the names of bart_wrapper_event_curves(): times, survival_mean, _lower, _upper (num_times x n), median_estimate, _lower, _upper (n),
 * rmst_mean, _sd, _lower, _upper (n), average_rmst_mean, ..., rmst_horizon, average_survival_mean, _lower, _upper (num_times); with keep_draws median
 * and rmst (n x num_samples) */
BART_API bart_status bart_extended_aft_survival(const bart_extended* model, const bart_table* data, const double* times, int32_t num_times,
                                                int32_t log_scale, double horizon, double conf_level, int32_t keep_draws, int32_t num_threads,
                                                bart_results** out);
/* What only fitting gives (none after loading): in_sample_mean (n); ordinal also class_probs, class, misclassification_error; of a quantile model also check_loss,
 * PseudoR1 and share_below */
BART_API bart_status bart_extended_fit_results(const bart_extended* model, bart_results** out);
/* R's summary() (and print()), and the warning about features of new data; buffer, size: as bart_figure_json() */
BART_API bart_status bart_extended_summary(const bart_extended* model, char* buffer, size_t* size);
BART_API bart_status bart_extended_new_data_warning(const bart_extended* model, const bart_table* data, char* buffer, size_t* size);

/* ---- Many ordinal models (added in 2.3.0): what R's k_fold_cv(), bartMachineCV(), cov_importance_test(), pd_plot(), investigate_var_importance(),
 * interaction_investigator(), var_selection_by_permute() and var_selection_by_permute_cv() do for an ordered factor of three or more levels. data, level, labels,
 * options and extended_options (may be NULL) are those of bart_fit_ordinal(): the models may have linear covariates and random intercepts. The ranked probability
 * score (RPS) is the sum over the K - 1 cutpoints of the Brier scores of P(y <= level k). fold, num_folds, progress: as for bart_k_fold_cv(). */

/* bart_k_fold_cv() with BART_LOSS_RPS as R's default loss; the grid must not have nu and q. The results: folds, phat (num_rows x (K P): the out-of-fold class
 * probabilities, point after point), y_hat (num_rows x P: the most probable level, from 0), k, alpha, num_trees (P each), and by point confusion_matrix
 * ((K + 1) x ((K + 1) P), actual levels in rows, the shares of errors in the margins) and misclassification_error (both rounded to 3 decimals as in R),
 * ranked_probability_score, brier_score, log_loss, oos_error, and best */
BART_API bart_status bart_ordinal_k_fold_cv(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                            const bart_options* options, const bart_extended_options* extended_options, const bart_grid* grid,
                                            const int32_t* fold, int32_t num_folds, int32_t loss, int32_t num_threads, bart_progress progress, void* user,
                                            bart_results** out);
/* bart_fit_cv(), with the same stats (nu and q have no meaning). cv_options NULL: R's defaults. Otherwise set its loss to BART_LOSS_RPS for R's default, as
 * bart_cv_options_default() sets BART_LOSS_BRIER. By default k is 0.5, 1, 2; with the cloglog link, whose prior has no k, it can have one value only. */
BART_API bart_status bart_fit_ordinal_cv(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                         const bart_options* options, const bart_extended_options* extended_options, const bart_cv_options* cv_options,
                                         int32_t num_threads, bart_progress progress, void* user, bart_extended** out, bart_results** stats);
BART_API bart_status bart_ordinal_cv_messages(const bart_options* options, const bart_extended_options* extended_options, const bart_cv_options* cv_options,
                                              const bart_results* stats, char* buffer, size_t* size); /* as bart_cv_messages() */
/* bart_permutation_test_ex(), but fit and permuted_fits are in-sample ranked probability scores, and as good means at most as large. columns: of the table, also
 * linear covariates and that of the random intercepts */
BART_API bart_status bart_ordinal_permutation_test(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                                   const bart_options* options, const bart_extended_options* extended_options, const int32_t* columns,
                                                   int32_t num_columns, int32_t num_permutations, int32_t stop_after, int32_t num_threads,
                                                   bart_progress progress, void* user, double* fit, double* permuted_fits, int32_t* num_done, double* p_value);
/* The features of the next functions, as bart_feature_names_of(): what the trees split on. Linear covariates and the random intercepts are none. */
BART_API bart_status bart_ordinal_feature_names_of(const bart_table* data, const bart_options* options, const bart_extended_options* extended_options,
                                                   char* names, size_t* size);
/* As bart_replicate_inclusion() and bart_replicate_interactions(). The results: inclusion (num_replicates x num_features); mean, sd (num_features x num_features) */
BART_API bart_status bart_ordinal_replicate_inclusion(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                                      const bart_options* options, const bart_extended_options* extended_options, int32_t num_replicates,
                                                      int32_t count_trees, int32_t num_threads, bart_progress progress, void* user, bart_results** out);
BART_API bart_status bart_ordinal_replicate_interactions(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                                         const bart_options* options, const bart_extended_options* extended_options, int32_t num_replicates,
                                                         int32_t num_threads, bart_progress progress, void* user, bart_results** out);
/* As bart_select_variables_with_cutoffs(). The results: inclusion (num_features), chosen (num_features x 3, 1 or 0), local_cutoffs, global_max_cutoff,
 * global_se_cutoffs. The models have R's settings: one chain per thread whatever options->num_chains says (so the result depends on num_threads), at most 250
 * iterations of burn-in, at least 100 samples, no sparse prior. */
BART_API bart_status bart_ordinal_select_variables(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                                   const bart_options* options, const bart_extended_options* extended_options, int32_t num_replicates,
                                                   int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads, bart_progress progress,
                                                   void* user, bart_results** out);
/* As bart_select_variables_cv(), with its results; error_by_method: the ranked probability scores, summed over the rows of a fold. The linear covariates and random
 * intercepts are in every model. */
BART_API bart_status bart_ordinal_select_variables_cv(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                                      const bart_options* options, const bart_extended_options* extended_options, const int32_t* fold,
                                                      int32_t num_folds, int32_t num_replicates, int32_t num_permutations, int32_t num_trees, double alpha,
                                                      int32_t num_trees_final, int32_t num_threads, bart_progress progress, void* user, bart_results** out);
/* The class probabilities averaged over the rows of data (R: the training data) when a feature has each of the values: averages (num_values x (num_samples * K),
 * level after level), and the same of the latent mean: latent (num_values x num_samples). feature: of bart_extended_trees(), or their number + j for
 * linear covariate j. bart_plot_multiclass_partial_dependence() draws averages as R's pd_plot(). */
BART_API bart_status bart_ordinal_partial_dependence(const bart_extended* model, const bart_table* data, int32_t feature, const double* values,
                                                     int32_t num_values, int32_t num_threads, bart_results** out);
BART_API bart_status bart_plot_ordinal_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value, const char* title,
                                                        bart_figure** out);

/* ---- Bayesian causal forests (added in 2.3.0; Hahn, Murray and Carvalho 2020): R's bart_machine_bcf(), y = mu(x, propensity) + b(x) treatment + noise,
 * and what bart_machine_causal(method = "bcf") makes of it. Saved as kind 34 of version 3 of the model file, which R reads. */

typedef struct bart_bcf bart_bcf;

/* The options of mu are a bart_options: bart_bcf_options_default() sets both to R's defaults (200 trees, 500 iterations of burn-in, 1000 samples). */
typedef struct {
  size_t size;
  int32_t num_effect_trees;                       /* 50: of the effect b(x) */
  double effect_alpha, effect_beta, effect_k;     /* 0.25, 3, 2 */
  const double* propensity_scores;                /* one per row, or NULL: estimated by a probit model of the treatment */
  /* of the averages over the units, as in bart_wrapper_options */
  int32_t overlap_chisq;
  double overlap_cut;
  int32_t exclude_flagged;
  double conf_level;                              /* 0.95 */
  /* since 2.4.0: 1 (default): missing values of a covariate are predicted from the other covariates, never from the treatment or the response, by a model of its own, also
   * in new data; 0: they are BART_INVALID. A model file does not hold these models: a loaded model needs new data without missing values. */
  int32_t impute;
} bart_bcf_options;
BART_API void bart_bcf_options_default(bart_options* options, size_t options_size, bart_bcf_options* bcf_options, size_t bcf_options_size);

/* treatment: 0 or 1 per row, both present. Missing values of the covariates: see impute. */
BART_API bart_status bart_fit_bcf(const bart_table* covariates, const double* treatment, const double* y, const bart_options* options,
                                  const bart_bcf_options* bcf_options, int32_t num_threads, bart_progress progress, void* user, bart_bcf** out);
BART_API void bart_bcf_free(bart_bcf* model);
BART_API bart_status bart_bcf_save(const bart_bcf* model, const char* path);
BART_API bart_status bart_bcf_load(const char* path, bart_bcf** out);
BART_API bart_status bart_bcf_serialize(const bart_bcf* model, unsigned char* buffer, size_t* size); /* as bart_serialize() */
BART_API bart_status bart_bcf_deserialize(const unsigned char* buffer, size_t size, bart_bcf** out);
BART_API int32_t bart_bcf_num_samples(const bart_bcf* model);
BART_API int32_t bart_bcf_num_trees(const bart_bcf* model);
BART_API int32_t bart_bcf_num_effect_trees(const bart_bcf* model);
BART_API int32_t bart_bcf_estimated_propensity(const bart_bcf* model); /* 1: the model has a model of the propensity; 0: it was given the scores */
/* The columns of the covariates, as for bart_model */
BART_API int32_t bart_bcf_num_columns(const bart_bcf* model);
BART_API const char* bart_bcf_column_name(const bart_bcf* model, int32_t column);
BART_API int32_t bart_bcf_column_num_levels(const bart_bcf* model, int32_t column);
BART_API const char* bart_bcf_column_level(const bart_bcf* model, int32_t column, int32_t level);
/* num_units, num_treated, ate_draws (the draws of the mean of b(x) over the training rows); of a model of bart_fit_bcf() also averaged_ate_draws (the
 * same mean over the units that are averaged, without the flagged ones under exclude_flagged: the ATE of estimates and of R's tidy()), att_draws, atc_draws, estimates (3 x 4: ATE, ATT, ATC by mean, sd, lower, upper), num_averaged, num_flagged */
BART_API bart_status bart_bcf_results(const bart_bcf* model, bart_results** out);
/* What only fitting gives, at the training rows (none after loading): the names of bart_wrapper_fit_results() of a causal model */
BART_API bart_status bart_bcf_fit_results(const bart_bcf* model, bart_results** out);
/* R's bcf_effects() at new rows: ate_draws (the draws of the mean effect over them), and as bart_wrapper_causal_effects() cate_draws, cate_mean, cate_sd,
 * cate_lower, cate_upper, mu_0, mu_1, sd_0, sd_1. propensity_scores: the rows', needed if the model was given its scores; else NULL. */
BART_API bart_status bart_bcf_effects(const bart_bcf* model, const bart_table* covariates, const double* propensity_scores, double conf_level,
                                      int32_t num_threads, bart_results** out);
/* R's print(), and the warning about features of new data; buffer, size: as bart_figure_json() */
BART_API bart_status bart_bcf_summary_text(const bart_bcf* model, char* buffer, size_t* size);
/* since 2.4.0: what the user is to be told, as a warning, after fitting or loading: a covariate of numbers that has the name of a column that the model adds ("treatment", "time",
 * ..., "propensity") is called "x_<name>" in the forests; the data, also new data, keep the name. The empty text: nothing. buffer, size: as bart_figure_json() */
BART_API bart_status bart_bcf_fit_warning(const bart_bcf* model, char* buffer, size_t* size);
BART_API bart_status bart_wrapper_fit_warning(const bart_wrapper* model, char* buffer, size_t* size);
BART_API bart_status bart_bcf_new_data_warning(const bart_bcf* model, const bart_table* covariates, char* buffer, size_t* size);

/* ---- The list of R's summary(), and the assumptions about the noise (added in 2.3.0) ------------------------------------------------------ */

/* The numbers of the list that R's summary() returns, unrounded, under its names; what summary() leaves out is not there. Always: n, p (the features), num_trees,
 * num_burn_in, num_samples, num_chains, num_cores, thin, time_to_build (seconds), use_missing_data (1 or 0), rhat (that of the line of the summary, R's
 * rhat_of = "f(x)": the largest split R-hat of f(x) at the 50 training rows that bart_convergence_diagnostics() checks with num_rows 50, for which a fitted
 * model keeps these rows; of a bart_extended the whole f(x), as bart_extended_convergence_diagnostics() has it; NaN: too few draws or a loaded model) and
 * sampling_error (that of the mean prediction, from the same draws, as a share of the variance of the response: the variance between the chains' means over their number, on
 * average over the rows; also NaN with one chain, a censored response or one that does not vary); k (3 numbers:
 * posterior mean and 95% interval) if it was sampled; variance_prior_sd of a heteroskedastic model that has another than the default 1.5. Regression:
 * sig_sq_est, sigsq_mean, L1_err, L2_err, rmse, PseudoRsq, normality_p_val, zero_mean_p_val; of a quantile model quantile, prior_k (its k), check_loss, PseudoR1
 * and share_below in the place of all from L1_err on; with nonparametric errors num_clusters_mean after sigsq_mean, and no normality_p_val;
 * of a heteroskedastic model, whose sigma^2 is a constant, sigsq_mean is NaN and noise_sd_min, noise_sd_median and noise_sd_max follow it (since 2.4.0): the
 * smallest, median and largest posterior mean of s(x), the standard deviation of the noise (of log(y) for a model of that), over the training rows; NaN of a loaded model. Classification: confusion_matrix (3 x 3: actual classes in
 * rows, predicted in columns, the class coded 1 first, the shares of errors in the margins), misclassification_error (both rounded to 3 decimals as in R).
 * Of a loaded model n, num_burn_in, num_cores and time_to_build are NaN, and k, sig_sq_est and what is in sample are not there. prob_rule: 0.5 in R.
 * R's glance() is made of these: nobs = n, num_predictors = p, num_trees, num_samples, num_chains, rhat and, regression, sigma = sqrt(sigsq_mean), rmse,
 * r.squared = PseudoRsq (of a quantile model these three are missing, and quantile, check_loss and pseudo.r1 = PseudoR1 follow; of a heteroskedastic model sigma is missing, and the three noise_sd_... follow), or, classification and ordinal, misclassification_error (missing where they are not there). R's tidy() is made of
 * bart_inclusion_shares() and the sums over the samples of bart_inclusion_counts(): a row per feature (term, inclusion_proportion, count) by
 * decreasing share, ties in the order of the features. */
BART_API bart_status bart_summary_values(const bart_model* model, double prob_rule, bart_results** out);
/* The same of the models with additions to the sampler: an ordinal model has no rhat, no sampling_error nor what is of regression, but misclassification_error (not rounded) */
BART_API bart_status bart_extended_summary_values(const bart_extended* model, bart_results** out);
/* Multiclass: n, num_trees, num_burn_in, num_samples, time_to_build (NaN for a loaded model: n, num_burn_in, time_to_build) and, in sample,
 * confusion_matrix ((K + 1) x (K + 1)) */
BART_API bart_status bart_multiclass_summary_values(const bart_multiclass* model, bart_results** out);
/* The held-out errors of R's summary(new_data = , new_y = ): of the predictions at rows that the model was not fitted to (this is not checked). data: every column
 * of the training data; y: one response per row, none missing: a number, 1 or 0 of a classification, the level from 0 of an ordinal model, the class from 0 of
 * a multiclass one. The results, each one number: held_out_n (the rows) and, regression, held_out_rmse and held_out_coverage (the share of y within the 95%
 * prediction interval), both on the scale of y also for a model of log(y); otherwise held_out_misclassification_error and held_out_brier_score (ordinal and
 * multiclass: the multiclass Brier score), not rounded. A model with a censored response, or of a quantile (see bart_quantile_errors()), is BART_INVALID. R's list has them after those of bart_summary_values().
 * Added in 2.4.0, of a model of log(y) also unreliable_means: of how many rows a few extreme draws rule the mean, and with it held_out_rmse: see bart_unreliable_means_warning(). */
BART_API bart_status bart_held_out_errors(const bart_model* model, const bart_table* data, const double* y, double prob_rule, int32_t num_threads,
                                          bart_results** out);
BART_API bart_status bart_extended_held_out_errors(const bart_extended* model, const bart_table* data, const double* y, int32_t num_threads, bart_results** out);
BART_API bart_status bart_multiclass_held_out_errors(const bart_multiclass* model, const bart_table* data, const int32_t* y, int32_t num_threads,
                                                     bart_results** out);
/* The text of R's summary(new_data = , new_y = ): summary, the text of bart_summary(), bart_extended_summary() or bart_multiclass_summary(), with held_out, the
 * errors of the same model, in place of the line that says how to get them. buffer, size: as bart_figure_json() */
BART_API bart_status bart_summary_with_held_out(const char* summary, const bart_results* held_out, char* buffer, size_t* size);
/* out: n x 4, the posterior mean, standard deviation, lower and upper end of the central interval of each row of draws (n x num_draws): R's tidy() of a causal
 * model at another conf_level than the model's, with its ate_draws, att_draws and atc_draws as the rows */
BART_API bart_status bart_summarize_draws(const double* draws, int32_t n, int32_t num_draws, double conf_level, double* out);

/* What R prints with verbose = TRUE before the sampler of these models starts, as bart_fit_messages(). ordinal: 1 for bart_fit_ordinal() (target_level is
 * not used). bcf: "estimating the propensity scores..." unless they are given (else the empty text). buffer, size: as bart_figure_json(). */
BART_API bart_status bart_extended_fit_messages(const bart_table* data, const bart_options* options, const bart_extended_options* extended_options,
                                                int32_t ordinal, const char* target_level, int32_t integer_response, char* buffer, size_t* size);
BART_API bart_status bart_bcf_fit_messages(const bart_bcf_options* bcf_options, char* buffer, size_t* size);
/* How this library was built, for R's bart_machine_build_info(): lines "name=value" of version, compiler, openmp (true or false), kernels (the vectorized version
 * of the inner loops in use on this processor) and fast_math (false). The other members of R's list describe the build of the R package. */
BART_API bart_status bart_build_info(char* buffer, size_t* size);

/* Prediction on a GPU by NVIDIA, AMD, Intel or Apple, off by default (gpu/README.md in the repository says how to build the library that it needs). For the whole
 * process, and all of its models. Without the library or a GPU, or if it fails, the CPU does the work.
 * choice: "auto" (the best GPU there is), "off", "nvidia", "amd", "intel" or "apple"; it takes the place of the environment variable BARTMACHINE_GPU. */
BART_API bart_status bart_set_gpu(const char* choice);
/* One line of text: the GPU that predicted last, or CPU and why; before the first prediction, what would be used */
BART_API bart_status bart_gpu_status(char* buffer, size_t* size);
/* The GPUs that are found, best first, a line each: name, vendor, backend, precision ("double" or "single"), integrated ("true" for a GPU that is part of the
 * processor, which auto leaves out) and memory (bytes), with tabs between them. Empty without the GPU library. */
BART_API bart_status bart_gpu_devices(char* buffer, size_t* size);

/* The tests of the three checks: R's names from bart_assumption_test_name() ("breusch_pagan", ...; NULL: no such test), and the structure that a test of
 * independence needs from bart_assumption_test_structure() ("order", "groups", "coordinates"; "" for the others) */
enum {
  BART_TEST_BREUSCH_PAGAN = 0, BART_TEST_WHITE = 1, BART_TEST_BART = 2, /* constant variance */
  BART_TEST_LJUNG_BOX = 3, BART_TEST_DURBIN_WATSON = 4, BART_TEST_BART_ORDER = 5, BART_TEST_GROUPS = 6, BART_TEST_BART_GROUPS = 7,
  BART_TEST_MORANS_I = 8, BART_TEST_BART_COORDINATES = 9, /* independence */
  BART_TEST_SHAPIRO_WILK = 10, BART_TEST_T_TEST_MEAN_ZERO = 11 /* normality */
};
BART_API const char* bart_assumption_test_name(int32_t test);
BART_API const char* bart_assumption_test_structure(int32_t test);
/* The checks are of a regression of bart_fit(): a loaded model does not know its response and is BART_INVALID, as is a classification. Of a regression with
 * additions to the sampler (the trees that bart_extended_trees() gives) only the check of normality is possible, as in R, on the residuals of the whole model. All give results with a number per test run, in the order above: test (BART_TEST_...), statistic, df (NaN: none; not in the check of
 * normality), p_value and n (the rows used); and residuals (one per training row), those tested. seed: NULL for a fresh one. */
/* R's check_assumption_homoskedasticity(): training is the table the model was fitted to. tests: num_tests of BART_TEST_BREUSCH_PAGAN, _WHITE and _BART (0:
 * all). num_folds: 0 for the in-sample residuals (R's default), else the out-of-fold ones of so many folds (R's residuals = "out_of_fold", k_folds 5).
 * num_permutations (50 in R) and num_trees (20) are of the test BART_TEST_BART. The results also have fitted, the fitted values, for
 * bart_plot_residuals_vs(), which draws R's plot (hetero_plot = "ys": against the response). */
BART_API bart_status bart_check_homoskedasticity(const bart_model* model, const bart_table* training, const int32_t* tests, int32_t num_tests,
                                                 int32_t num_folds, int32_t num_permutations, int32_t num_trees, const int32_t* seed, int32_t num_threads,
                                                 bart_progress progress, void* user, bart_results** out);
/* R's check_assumption_independence(). At least one structure, the others NULL: order, a number per training row (ties keep their order); group, a code from
 * 0 per training row, which follow the sorted groups (as R's factor()); coordinates, num_rows x num_coordinates, column-major. None may have missing
 * values. tests: num_tests of BART_TEST_LJUNG_BOX to _BART_COORDINATES (0: every one that the structures given allow). max_lag: 0 for R's default, the
 * smaller of 10 and a fifth of the rows. R's defaults: k_neighbors 8, num_permutations 199 (of the Durbin-Watson, group and Moran's I tests),
 * bart_permutations 39 (fits, of each BART test), num_trees 20. */
BART_API bart_status bart_check_independence(const bart_model* model, const double* order, const int32_t* group, const double* coordinates,
                                             int32_t num_coordinates, const int32_t* tests, int32_t num_tests, int32_t max_lag, int32_t k_neighbors,
                                             int32_t num_permutations, int32_t bart_permutations, int32_t num_trees, const int32_t* seed, int32_t num_threads,
                                             bart_progress progress, void* user, bart_results** out);
/* R's check_assumption_error_normality(): the Shapiro-Wilk test (of 5000 evenly spaced residuals if there are more) and the t-test of a mean of zero.
 * bart_plot_residuals_qq() of the residuals draws R's plot. */
BART_API bart_status bart_check_error_normality(const bart_model* model, bart_results** out);

/* ---- Partial dependence, importance and the permutation test of multiclass models (added in 2.3.0): R's pd_plot(), investigate_var_importance() and
 * cov_importance_test() of a model of more than two classes ------------------------------------------------------------------------------- */

/* out: num_values x num_samples x K (value fastest, then sample): the class probabilities averaged over the rows of data (R: the training data) when a feature
 * has each of the values. R's pd_plot() summarizes them by value and class: the mean, and the (1 - conf_level) / 2 quantiles of either side. */
BART_API bart_status bart_multiclass_partial_dependence(const bart_multiclass* model, const bart_table* data, int32_t feature, const double* values,
                                                        int32_t num_values, int32_t num_threads, double* out);
/* by_forest (num_forests x num_features): the share of every feature among the splits of every forest (count_trees: among the uses by trees); mean
 * (num_features): their average over the forests, by which R sorts (decreasing, ties in the order of the features); forest_class (num_forests): the code of
 * the class of each forest, whose label is R's name of the row, for the sequential method followed by " vs later". R fits no other models here, so there is no
 * standard deviation; a loaded model works too. */
BART_API bart_status bart_multiclass_inclusion(const bart_multiclass* model, int32_t count_trees, bart_results** out);
/* bart_permutation_test() for a response of more than two classes: fit is the in-sample multiclass Brier score of the model of these data and options, permuted_fits
 * (num_permutations) those of the models of permuted data; p_value: (b + 1) / (num_permutations + 1), where b of them have a score at most as large. R has no
 * early stop here. y, class_labels, options: as for bart_fit_multiclass(). Any of the outputs may be NULL. */
BART_API bart_status bart_multiclass_permutation_test(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes,
                                                      const bart_options* options, const bart_multiclass_options* multiclass_options, const int32_t* columns,
                                                      int32_t num_columns, int32_t num_permutations, int32_t num_threads, bart_progress progress, void* user,
                                                      double* fit, double* permuted_fits, double* p_value);
/* Their plots. averages: of bart_multiclass_partial_dependence(); a panel per class, one above the other, with one scale. mean: of bart_multiclass_inclusion().
 * title: e.g. "bartMachine omnibus test for covariate importance (multiclass)". */
BART_API bart_status bart_plot_multiclass_partial_dependence(const double* values, int32_t num_values, const double* averages, int32_t num_samples,
                                                             const char* const* class_labels, int32_t num_classes, double conf_level, const char* feature,
                                                             bart_figure** out);
BART_API bart_status bart_plot_multiclass_var_importance(const char* const* features, const double* mean, int32_t num_features, int32_t num_plot,
                                                         bart_figure** out);
BART_API bart_status bart_plot_multiclass_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value,
                                                           const char* title, bart_figure** out);

/* ---- Models that are built in the background (added in 2.4.0) --------------------------------------------------------------------- */

/* R's bartMachine(wait = FALSE), bart_machine_progress(), bart_machine_stop() and bart_machine_wait(). The functions that start a build take the arguments of bart_fit(),
 * bart_fit_extended() and bart_fit_ordinal(), check them (a wrong one is an error there), copy all of them, and return while a thread of the library's own builds the model:
 * the caller's memory, the table included, may be gone then. That thread calls nothing of the caller's, neither a function of bart_set_interrupt() nor a flag of
 * bart_set_stop(). With a seed the model is that of the function without _start, bit for bit.
 *
 * A stopped build is not given up, as a fit is that a progress function or a flag ends: its model has the draws that were made after the burn-in, the same number from
 * every chain (the last ones that are less than half as far as the furthest one are left out), and is the model that a run with its bart_num_samples() and chains gives.
 * Of the kinds with several forests all have the same draws. Causal effects need the propensity scores, and the last model of a cross-validation its setting: after a
 * stop before these are complete there is no model (an error of the function that takes it), later only the outcome model, or the last model, has fewer draws.
 *
 * A build may be used by several threads at once, but not in a fork of the process that began it (BART_FAILED). */
typedef struct bart_build bart_build;

BART_API int32_t bart_build_supported(void); /* 0 where the library has no threads (some builds for WebAssembly), where starting a build is BART_FAILED; else 1 */
BART_API bart_status bart_fit_start(const bart_table* data, const double* y, const bart_options* options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_extended_start(const bart_table* data, const double* y, const char* const* labels, const bart_options* options,
                                             const bart_extended_options* extended_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_ordinal_start(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                            const bart_options* options, const bart_extended_options* extended_options, int32_t num_threads, bart_build** out);
/* Any other kind of model: the arguments of the function without _start */
BART_API bart_status bart_fit_causal_start(const bart_table* covariates, const double* treatment, const double* y, const bart_options* options,
                                           const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_events_start(const bart_table* covariates, const double* time, const int32_t* event, const bart_options* options,
                                           const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_recurrent_start(const bart_table* covariates, const int32_t* offsets, const double* event_times, const double* end_time,
                                              const bart_options* options, const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_hurdle_start(const bart_table* covariates, const double* y, const bart_options* options,
                                           const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_count_start(const bart_table* covariates, const double* y, const bart_options* options,
                                          const bart_wrapper_options* wrapper_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_bcf_start(const bart_table* covariates, const double* treatment, const double* y, const bart_options* options,
                                        const bart_bcf_options* bcf_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_multiclass_start(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes,
                                               const bart_options* options, const bart_multiclass_options* multiclass_options, int32_t num_threads, bart_build** out);
/* R's bartMachineCV(wait = FALSE): cross-validates, chooses and builds the model. bart_build_stats() has what these functions without _start put in stats */
BART_API bart_status bart_fit_cv_start(const bart_table* data, const double* y, const bart_options* options, const bart_cv_options* cv_options, int32_t num_threads,
                                       bart_build** out);
BART_API bart_status bart_fit_extended_cv_start(const bart_table* data, const double* y, const bart_options* options, const bart_cv_options* cv_options,
                                                int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_regression_cv_start(const bart_table* data, const double* y, const bart_options* options, const bart_extended_options* extended_options,
                                                  const bart_cv_options* cv_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_ordinal_cv_start(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* options,
                                               const bart_extended_options* extended_options, const bart_cv_options* cv_options, int32_t num_threads, bart_build** out);
BART_API bart_status bart_fit_multiclass_cv_start(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes,
                                                  const bart_options* options, const bart_multiclass_options* multiclass_options, const bart_cv_options* cv_options,
                                                  int32_t num_threads, bart_build** out);
/* Frees the build and gives it up if it still runs. It returns at once, so that a garbage collector may call it: the thread ends by itself, within about 0.1 seconds or an
 * iteration of the sampler, and the end of the program waits for it. Models taken from the build stay. */
BART_API void bart_build_free(bart_build* build);

/* How far it is, a named number each, as R's bart_machine_progress(): iterations (num_chains of them: what every chain has done, burn-in included), num_iterations (what each
 * will do), num_samples_completed (the draws after the burn-in so far, of all chains), num_samples (asked for), progress (the share of the iterations that is done), done (1
 * once nothing runs any more), stopped (1 if bart_build_stop() ended it), failed (1 if it ended by an error, which bart_build_model() gives), time_elapsed_in_min and
 * time_remaining_estimate (minutes; NaN before the first iteration, after a stop and when done). Later versions may add names: read them by name.
 * Several models that belong together (propensity scores and outcome; the types of event; the two parts of a hurdle model; the binary models of the sequential multiclass
 * method): iterations is num_chains x models, num_iterations has a number per model, models are their names (texts), num_samples_completed counts the draws that all of
 * them have (for causal effects those of the outcome) and progress is about the share of the work. A cross-validation: cross_validated, about the share of it that is
 * done; iterations and num_samples_completed are then those of the model after it. */
BART_API bart_status bart_build_progress(const bart_build* build, bart_results** out);
/* bart_build_progress() with the convergence of the draws after the burn-in so far, R's bart_machine_progress(convergence = TRUE), its default. It can take a second or two
 * when there are many draws: not for a loop that only looks whether the build is done. The builds of bart_fit_start(), bart_fit_extended_start() and bart_fit_ordinal_start()
 * have these names too, the others, as in R, not: convergence_quantity (texts: "f(x)" and, if the model has a single one, "sigma^2") and for each of them convergence_rhat,
 * convergence_ess_bulk and convergence_ess_tail (NaN: not known); convergence_num_rows (of the training data, for f(x)), convergence_num_chains and
 * convergence_num_draws_per_chain (what was compared), convergence_every (if more than 1, only 1 of every so many of these draws was used) and convergence_reason (a text: why
 * the numbers are not known, "" if they are). Not for ordinal models: sampling_error, that of the mean prediction as a share of the variance of y (NaN: not known) and
 * sampling_error_reason (a text, likewise). */
BART_API bart_status bart_build_progress_convergence(const bart_build* build, bart_results** out);
/* bart_build_progress_convergence() with the draws of every iteration of every chain so far, burn-in included, R's bart_machine_progress(draws = TRUE) (added in 2.4.0). For
 * the builds that have the convergence, also these names, arrays of one length with chain after chain: draws_chain (from 1), draws_iteration (from 0, the start of the chain),
 * draws_sigsq (only if the model has a single sigma^2) and draws_num_leaves (of all trees); and draws_num_burn_in, one number. Looking changes nothing of the model. */
BART_API bart_status bart_build_progress_draws(const bart_build* build, bart_results** out);
/* R's plot of bart_machine_watch(), of the results of bart_build_progress_draws() (added in 2.4.0): sigma^2 by iteration, or the number of leaves if there is no single
 * sigma^2, a line per chain. *out is NULL with BART_OK if no chain has begun yet: there is nothing to draw. BART_INVALID, with R's message, for a kind of model that does not
 * show its draws while it is built. To watch a build: these two calls, then bart_build_wait() with the delay, until a look had done = 1. */
BART_API bart_status bart_plot_build(const bart_results* progress, bart_figure** out);
/* What R prints of it: one or two lines, those of the convergence if progress has it and, with whole 1 (R's print()), one before them that says what this is. progress:
 * of bart_build_progress() or bart_build_progress_convergence(). buffer,
 * size: as bart_figure_json() */
BART_API bart_status bart_build_text(const bart_results* progress, int32_t whole, char* buffer, size_t* size);
/* Asks the chains to end early, and returns at once. was_running (may be NULL): 0 if there was nothing to stop, as the build had ended */
BART_API bart_status bart_build_stop(bart_build* build, int32_t* was_running);
BART_API const char* bart_build_stop_text(int32_t was_running); /* what R prints then */
/* Waits until the build is done, but not longer than this many seconds (negative: as long as it takes). done (may be NULL): whether it is. The function or flag of
 * bart_set_interrupt() or bart_set_stop() of the calling thread ends the waiting with BART_INTERRUPTED; the build goes on. */
BART_API bart_status bart_build_wait(const bart_build* build, double seconds, int32_t* done);
/* The model of a build that is done, to be freed as any other; every call gives the same one. BART_FAILED if the build is not done, if it failed, and if it was stopped
 * before there was a model (bart_last_error() is R's message). Each kind has its function, that of another kind is BART_INVALID. bart_build_kind(): which one it is,
 * BART_OF_MODEL, BART_OF_EXTENDED, BART_OF_MULTICLASS, BART_OF_WRAPPER or BART_OF_BCF; -1 for bart_fit_regression_cv_start() until it has chosen between the first two, and
 * for NULL. bart_build_is_extended(): whether it is BART_OF_EXTENDED. */
BART_API int32_t bart_build_kind(const bart_build* build);
BART_API int32_t bart_build_is_extended(const bart_build* build);
BART_API bart_status bart_build_model(const bart_build* build, bart_model** out);
BART_API bart_status bart_build_extended(const bart_build* build, bart_extended** out);
BART_API bart_status bart_build_multiclass(const bart_build* build, bart_multiclass** out);
BART_API bart_status bart_build_wrapper(const bart_build* build, bart_wrapper** out);
BART_API bart_status bart_build_bcf(const bart_build* build, bart_bcf** out);
/* The statistics of the cross-validation of a build that is done, complete also after a stop; none (no names) for a build without one. Errors as bart_build_model() */
BART_API bart_status bart_build_stats(const bart_build* build, bart_results** out);

/* ---- Checks of fitted models (added in 2.4.0): R's check_calibration(), log_predictive_density(), check_posterior_predictive(), check_survival_predictions(),
 * check_causal_assumptions(), check_systematic_error_regions() and check_extrapolation(). bindings/CONTRACT.md, "The checks of models", says what a language makes of them.
 *
 * The first two arguments are a model of any kind and what it is a pointer to. training: the table that the model was fitted to, as for the fit, which a model
 * does not keep; NULL is possible where only new data are predicted. A loaded model has neither its response nor its settings: what needs the training data is BART_INVALID then.
 *
 * Results: a name with a point, "<table>.<column>", is a column of a table (of a data frame in R), whose columns follow each other in R's order; all others are vectors
 * and matrices. A column of texts has bart_results_num_texts() > 0, its texts in bart_results_text(), and no numbers (its length is 0). NaN is R's NA or NaN. Rows, folds and regions count
 * from 1. All results have the text "check", the name of R's function, and all but two (log density, extrapolation) conf_level. bart_check_text(), bart_plot_check() read such results. */
enum { BART_OF_MODEL = 0, BART_OF_EXTENDED = 1, BART_OF_MULTICLASS = 2, BART_OF_WRAPPER = 3, BART_OF_BCF = 4 }; /* bart_model, bart_extended, bart_multiclass, bart_wrapper, bart_bcf */

/* 0: result i is of numbers. A text is UTF-8 in the results' memory; NULL if there is none */
BART_API int64_t bart_results_num_texts(const bart_results* results, int32_t i);
BART_API const char* bart_results_text(const bart_results* results, int32_t i, int64_t j);

/* The arguments of all the checks; each reads those that R's function has, and ignores the others. Set every member with bart_check_options_default(): R's defaults.
 * NULL, or a length of 0, is R's NULL. The lengths are checked, with R's messages. */
typedef struct {
  size_t size;
  /* Data that the model was not fitted to; NULL: each fold of the training data is predicted by a model of the others */
  const bart_table* new_data;
  const double* new_y; /* the response; of a classification 1 (the class whose probability is predicted) or 0; of an ordinal or multiclass model the levels from 0 */
  int32_t num_new_y;
  const double* new_exposure; /* count models; one number: that of every row */
  int32_t num_new_exposure;
  const double* new_y_upper; /* models with censoring: the upper ends, infinite for a right-censored response; NULL: all observed */
  int32_t num_new_y_upper;
  const double* new_time; /* survival */
  int32_t num_new_time;
  const int32_t* new_event;
  int32_t num_new_event;
  double k_folds;           /* 5; infinite: leave-one-out */
  const int32_t* folds_vec; /* any numbers, one per training row, in the place of random folds */
  int32_t num_folds_vec;
  double conf_level; /* NaN: R's default, 0.95 or (causal) that of the model */
  int32_t has_seed;  /* 0: a fresh seed */
  int32_t seed;
  int32_t num_bins; /* calibration: 10 */
  /* posterior predictive: names of "mean", "variance", "skewness", "min", "max" and "share_zeros", and NULL (or "") for a function of the user's, see below. NULL: R's choice */
  const char* const* statistics;
  const char* const* statistic_names; /* NULL, or a name that the user gave, or NULL, for each */
  int32_t num_statistics;
  int32_t out_of_fold; /* 0: predictions = "in_sample", 1: "out_of_fold" */
  int32_t num_draws;   /* 1000 */
  const double* times; /* survival: increasing; NULL: chosen from the data */
  int32_t num_times;
  int32_t num_groups;       /* -1: R's default, 3 of survival (by risk) and 4 of calibration (by the size of the prediction) */
  int32_t log_scale;        /* 1: a model with censored responses is of the logarithm of the time */
  int32_t estimand;         /* causal: 0 ATE, 1 ATT, 2 ATC */
  int32_t model_propensity; /* 1: propensity = "model" */
  const double* propensity; /* the scores, one per training row; NULL and model_propensity 0: estimated out of fold, or those given to the model */
  int32_t num_propensity;
  const bart_table* search_in; /* error regions: other columns to search in, a row per record */
  int32_t max_depth;           /* 2 */
  int32_t min_size;            /* 0: the larger of 10 and 5% of the records */
  int32_t num_sign_flips;      /* 199 */
  double coverage_level;       /* calibration: 0.9, the level of the prediction intervals whose coverage is given by the size of the prediction */
} bart_check_options;
BART_API void bart_check_options_default(bart_check_options* options, size_t size);

/* Models of bart_fit(), bart_fit_extended(), bart_fit_ordinal(), bart_fit_multiclass(), bart_fit_hurdle() and bart_fit_count(). table: level (classes only), test, statistic, df, p_value, n.
 * Classes: bins: level, predicted, observed, lower, upper, n; calibration_error (per level of shown_levels: one of a classification, else all); p_hat (records x levels);
 * levels. Others: pit; histogram: from, to, density, lower, upper; coverage: level, coverage, lower, upper;
 * coverage_by_prediction: from, to, n, coverage, lower, upper (groups of records by their held-out prediction); coverage_level. Without new data folds. */
BART_API bart_status bart_check_calibration(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                            bart_progress progress, void* user, bart_results** out);
/* The same models. table: log_density, se, mean, n (one row); pointwise, folds */
BART_API bart_status bart_log_predictive_density(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                                 bart_progress progress, void* user, bart_results** out);
/* Regressions, counts and hurdle models. table: statistic, observed, mean, lower, upper, p_value, num_draws; replicated (sets x statistics).
 * With a statistic that is NULL the results are not finished: they have y (the responses), replicates (records x sets, the simulated responses), is_function and statistics (the names
 * of all). Apply each of the user's functions, in their order, to y and to every column of replicates, and give the values to bart_finish_posterior_predictive():
 * observed (num_functions) and replicated (sets x num_functions). It makes the results as above, those of the built-in statistics included. */
BART_API bart_status bart_check_posterior_predictive(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                                     bart_progress progress, void* user, bart_results** out);
BART_API bart_status bart_finish_posterior_predictive(const bart_results* unfinished, const double* observed, const double* replicated, int32_t num_functions,
                                                      bart_results** out);
/* Survival models of bart_fit_events() (one type of event), and regressions of times with right-censored ones (y_upper). title (a text); summary: measure, estimate, lower, upper; risk_groups:
 * group, n, observed, expected, statistic, p_value; brier: time, brier, brier_km, scaled_brier; curves: group, time, predicted, observed, lower, upper, at_risk; survival (subjects x times); folds */
BART_API bart_status bart_check_survival_predictions(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                                     bart_progress progress, void* user, bart_results** out);
/* Models of bart_fit_causal() and bart_fit_bcf() (R's bart_machine_causal(method = "bcf")); training: the covariates. title; overlap: arm, n, effective_n, min, median, max, outside, flagged; balance: covariate,
 * mean_treated, mean_control, difference, weighted_difference, variance_ratio, weighted_variance_ratio; sensitivity: estimand, estimate, lower, upper, bias_estimate, bias_interval,
 * strength_estimate, strength_interval; benchmarks: covariate, difference, effect, bias; propensity, weights, treatment (per unit), sd_y, propensity_source and estimand (texts) */
BART_API bart_status bart_check_causal_assumptions(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                                   bart_progress progress, void* user, bart_results** out);
/* Regressions, classifications, counts and hurdle models. table: region, n, mean_error, lower, upper, statistic, p_value, share_of_mse; errors, region_of_record (per record); folds */
BART_API bart_status bart_check_systematic_error_regions(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                                         bart_progress progress, void* user, bart_results** out);
/* Models of bart_fit(), bart_fit_extended(), bart_fit_ordinal() and bart_fit_multiclass(), with new_data. table: dissimilarity, flagged (1, 0, NaN), nearest, outside (names, ", " between them); threshold,
 * training (the index of training rows), weights (per feature), features (their names) */
BART_API bart_status bart_check_extrapolation(int32_t model_type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                              bart_results** out);
/* What R prints of such results: print.bartMachine_check() for survival and causal ones, else print() of the data frame. digits: 0 for R's default (3, or 7) */
BART_API bart_status bart_check_text(const bart_results* check, int32_t digits, char* buffer, size_t* size);
/* The figures that R draws of them, which: from 0. One; two of survival (Brier score, risk groups); three of causal effects (overlap, balance, sensitivity); none of the
 * log predictive density. bart_num_check_figures(): -1 if these are not finished results of a check */
BART_API int32_t bart_num_check_figures(const bart_results* check);
BART_API bart_status bart_plot_check(const bart_results* check, int32_t which, bart_figure** out);

#ifdef __cplusplus
}
#endif

#endif
