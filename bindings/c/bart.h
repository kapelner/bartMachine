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

/* ---- Data -------------------------------------------------------------------------------------------------------------------- */

/* A table is put together column by column. The numbers of a column stay the caller's: they are not copied and must stay where they are until the
 * table is freed. Everything else is copied. */
typedef struct bart_table bart_table;
BART_API bart_table* bart_table_new(int32_t num_rows);
BART_API void bart_table_free(bart_table* table);
BART_API bart_status bart_table_add_numbers(bart_table* table, const char* name, const double* numbers);
/* codes: 0, ..., num_levels - 1 for every row, negative where the value is missing */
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
  int32_t dispersed_starts, change_any_node, sample_k, sparse;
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
} bart_options;

BART_API void bart_options_default(bart_options* options, size_t size);

/* Called now and then, on the thread that called the engine, with the share of the work that is done. Return 0 to go on and anything else to
 * stop. It must return: no exception or jump may leave it. */
typedef int (*bart_progress)(double share_done, void* user);

/* Sets, for the calling thread, a function that every call into the engine from this thread asks about every 0.1 seconds whether to stop (anything but
 * 0), so that Ctrl+C of an interactive language, or a flag, can end any call, also predictions. The call then returns BART_INTERRUPTED. NULL: none. */
typedef int (*bart_interrupt)(void* user);
BART_API void bart_set_interrupt(bart_interrupt stop, void* user);

/* ---- Models ------------------------------------------------------------------------------------------------------------------ */

typedef struct bart_model bart_model;

/* Builds a model of the response y (one number per row). progress may be NULL. Free the model with bart_free(). */
BART_API bart_status bart_fit(const bart_table* data, const double* y, const bart_options* options, int32_t num_threads,
                              bart_progress progress, void* user, bart_model** out);
BART_API void bart_free(bart_model* model);

/* A model in a file that any version of the engine from this one on can read. The training data are not kept. */
BART_API bart_status bart_save(const bart_model* model, const char* path); /* path: as for fopen() */
BART_API bart_status bart_load(const char* path, bart_model** out);
/* The same in memory. With buffer NULL only size is set; otherwise size says how large the buffer is. */
BART_API bart_status bart_serialize(const bart_model* model, unsigned char* buffer, size_t* size);
BART_API bart_status bart_deserialize(const unsigned char* buffer, size_t size, bart_model** out);

BART_API int32_t bart_is_classification(const bart_model* model);
BART_API int32_t bart_num_samples(const bart_model* model); /* posterior draws */
BART_API int32_t bart_num_trees(const bart_model* model);
/* The columns the trees split on: the numeric columns of the data, an indicator per level of each factor and, if asked for, those of missing
 * values */
BART_API int32_t bart_num_features(const bart_model* model);
BART_API const char* bart_feature_name(const bart_model* model, int32_t feature);

/* ---- Predictions (for classification, probabilities) at the rows of data, which must have the columns of the training data --- */

/* out: num_rows */
BART_API bart_status bart_predict(const bart_model* model, const bart_table* data, int32_t num_threads, double* out);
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

/* The number of features that a model of this data would have, for the results of the next function */
BART_API bart_status bart_count_features(const bart_table* data, const bart_options* options, int32_t* out);

/* Variable selection by permutation of the response (Bleich et al. 2014). inclusion: num_features, the average share of the splits; chosen:
 * num_features x 3, 1 for the features chosen by the local, the global max and the global SE rule. The features are those of a model
 * of this data. Nothing can be chosen if 1 / (num_permutations + 1) > alpha: alpha = 0.05 needs at least 19 permutations. */
BART_API bart_status bart_select_variables(const bart_table* data, const double* y, const bart_options* options, int32_t num_for_average,
                                           int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads,
                                           bart_progress progress, void* user, double* inclusion, int32_t* chosen);

#ifdef __cplusplus
}
#endif

#endif
