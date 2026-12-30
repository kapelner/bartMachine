/* Models that are built in the background, through the C interface (bart_fit_start() and its relatives) */
#include "bart.h"

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define N 200
#define LONG_RUN 2000000 /* far more samples than any test waits for */

#define CHECK(condition)                                                                              \
  do {                                                                                                \
    if (!(condition)) {                                                                               \
      printf("line %d: %s failed; last error: %s\n", __LINE__, #condition, bart_last_error());         \
      exit(1);                                                                                        \
    }                                                                                                 \
  } while (0)
#define OK(call) CHECK((call) == BART_OK)

static double x1[N], x2[N], y[N], zero_one[N], upper[N];
static int32_t level[N], group[N];
static const char* const groups[] = {"a", "b", "c"};
static const char* const levels[] = {"low", "mid", "high"};
enum { PLAIN, CLASSES, LINEAR, LOG_RESPONSE, HETEROSKEDASTIC, CENSORED, QUANTILE, NONPARAMETRIC, ORDINAL, NUM_KINDS };

static void make_data(void) {
  uint32_t state = 7;
  for (int i = 0; i < N; i++) {
    double u[3];
    for (int j = 0; j < 3; j++) {
      state = state * 1664525u + 1013904223u;
      u[j] = state / 4294967296.0;
    }
    x1[i] = u[0];
    x2[i] = u[1];
    y[i] = 1 + 4 * u[0] + u[2];
    zero_one[i] = y[i] > 3.5;
    level[i] = y[i] < 2.5 ? 0 : y[i] < 4.5 ? 1 : 2;
    group[i] = i % 3;
    upper[i] = i % 5 == 0 ? INFINITY : y[i];
  }
}

static bart_options settings(int32_t num_samples, int32_t num_chains) {
  bart_options o;
  bart_options_default(&o, sizeof o);
  o.num_trees = 10;
  o.num_burn_in = 20;
  o.num_samples = num_samples;
  o.num_chains = num_chains;
  o.has_seed = 1;
  o.seed = 3;
  return o;
}

typedef struct {
  bart_model* model;
  bart_extended* extended;
} any_model;

/* A fit (build NULL) or the start of a build. What it is given is gone or overwritten when it returns */
static any_model run(int kind, bart_options o, bart_build** build) {
  static const char* const linear[] = {"x2"};
  double* a = malloc(sizeof x1);
  double* response = malloc(sizeof y);
  double* most = malloc(sizeof upper);
  int32_t* codes = malloc(sizeof level);
  memcpy(a, x1, sizeof x1);
  memcpy(response, kind == CLASSES ? zero_one : y, sizeof y);
  memcpy(most, upper, sizeof upper);
  memcpy(codes, level, sizeof level);
  bart_table* t = bart_table_new(N);
  OK(bart_table_add_numbers(t, "x1", a));
  OK(bart_table_add_numbers(t, "x2", x2));
  OK(bart_table_add_factor(t, "g", group, groups, 3));
  bart_extended_options eo;
  bart_extended_options_default(&eo, sizeof eo);
  o.classification = kind == CLASSES;
  if (kind == LINEAR) {
    eo.linear_covariates = linear;
    eo.num_linear_covariates = 1;
    eo.random_intercepts = "g";
  }
  o.response_transform = kind == LOG_RESPONSE ? BART_TRANSFORM_LOG : BART_TRANSFORM_NONE;
  eo.heteroskedastic = kind == HETEROSKEDASTIC;
  eo.num_variance_trees = 5;
  eo.y_upper = kind == CENSORED ? most : NULL;
  o.quantile = kind == QUANTILE ? 0.8 : NAN;
  o.nonparametric_errors = kind == NONPARAMETRIC;
  any_model m = {NULL, NULL};
  if (kind == PLAIN || kind == CLASSES) {
    OK(build ? bart_fit_start(t, response, &o, 2, build) : bart_fit(t, response, &o, 2, NULL, NULL, &m.model));
  } else if (kind == ORDINAL) {
    OK(build ? bart_fit_ordinal_start(t, codes, levels, 3, &o, &eo, 2, build) : bart_fit_ordinal(t, codes, levels, 3, &o, &eo, 2, NULL, NULL, &m.extended));
  } else {
    OK(build ? bart_fit_extended_start(t, response, NULL, &o, &eo, 2, build) : bart_fit_extended(t, response, NULL, &o, &eo, 2, NULL, NULL, &m.extended));
  }
  bart_table_free(t);
  memset(a, 1, sizeof x1);
  memset(response, 1, sizeof y);
  memset(most, 1, sizeof upper);
  memset(codes, 1, sizeof level);
  free(a);
  free(response);
  free(most);
  free(codes);
  return m;
}

static any_model wait_for(const bart_build* build) {
  int32_t done = 0;
  OK(bart_build_wait(build, -1, &done));
  CHECK(done == 1);
  any_model m = {NULL, NULL};
  if (bart_build_is_extended(build)) {
    OK(bart_build_extended(build, &m.extended));
  } else {
    OK(bart_build_model(build, &m.model));
  }
  return m;
}

static unsigned char* bytes_of(any_model m, size_t* size) {
  OK(m.model ? bart_serialize(m.model, NULL, size) : bart_extended_serialize(m.extended, NULL, size));
  unsigned char* bytes = malloc(*size);
  OK(m.model ? bart_serialize(m.model, bytes, size) : bart_extended_serialize(m.extended, bytes, size));
  return bytes;
}

/* A check of a model that fits models again, to parts of the training data. NULL: refused, as for a quantile */
static bart_results* out_of_fold_check(any_model m) {
  bart_table* t = bart_table_new(N);
  OK(bart_table_add_numbers(t, "x1", x1));
  OK(bart_table_add_numbers(t, "x2", x2));
  OK(bart_table_add_factor(t, "g", group, groups, 3));
  bart_check_options o;
  bart_check_options_default(&o, sizeof o);
  o.k_folds = 2;
  o.has_seed = 1;
  o.seed = 5;
  bart_results* out = NULL;
  const bart_status status = bart_check_calibration(m.model ? BART_OF_MODEL : BART_OF_EXTENDED, m.model ? (const void*)m.model : (const void*)m.extended, t, &o, 2, NULL,
                                                    NULL, &out);
  bart_table_free(t);
  CHECK((status == BART_OK) == (out != NULL));
  return out;
}

static void same_results_and_free(bart_results* a, bart_results* b) {
  CHECK(bart_results_count(a) == bart_results_count(b) && bart_results_count(a) >= 1);
  for (int32_t i = 0; i < bart_results_count(a); i++) {
    const int64_t length = bart_results_length(a, i);
    CHECK(length == bart_results_length(b, i));
    CHECK(length == 0 || memcmp(bart_results_values(a, i), bart_results_values(b, i), (size_t)length * sizeof(double)) == 0);
  }
  bart_results_free(a);
  bart_results_free(b);
}

/* The models have the same file, sampler record and in-sample results, and a check that fits like models again gives the same. Frees them */
static void same_and_free(int kind, any_model a, any_model b) {
  bart_results *check_a = out_of_fold_check(a), *check_b = out_of_fold_check(b);
  CHECK((check_a == NULL) == (kind == QUANTILE) && (check_b == NULL) == (kind == QUANTILE));
  if (check_a) {
    same_results_and_free(check_a, check_b);
  }
  size_t size_a = 0, size_b = 0;
  unsigned char *in_a = bytes_of(a, &size_a), *in_b = bytes_of(b, &size_b);
  CHECK(size_a == size_b && memcmp(in_a, in_b, size_a) == 0);
  free(in_a);
  free(in_b);
  if (a.extended) {
    bart_results *ra, *rb;
    OK(bart_extended_fit_results(a.extended, &ra));
    OK(bart_extended_fit_results(b.extended, &rb));
    same_results_and_free(ra, rb);
    OK(bart_extended_trees(a.extended, &a.model));
    OK(bart_extended_trees(b.extended, &b.model));
  }
  CHECK(bart_num_chains(a.model) == bart_num_chains(b.model) && bart_num_iterations(a.model) == bart_num_iterations(b.model));
  const size_t numbers = (size_t)(bart_num_iterations(a.model) + 1) * (size_t)bart_num_chains(a.model);
  double *ra = malloc(numbers * sizeof *ra), *rb = malloc(numbers * sizeof *rb);
  OK(bart_acceptance_record(a.model, ra));
  OK(bart_acceptance_record(b.model, rb));
  CHECK(memcmp(ra, rb, numbers * sizeof *ra) == 0);
  free(ra);
  free(rb);
  bart_free(a.model);
  bart_free(b.model);
  bart_extended_free(a.extended);
  bart_extended_free(b.extended);
}

static double progress_of(const bart_build* build, const char* name) {
  bart_results* r;
  OK(bart_build_progress(build, &r));
  const int32_t i = bart_results_index(r, name);
  CHECK(i >= 0);
  const double value = bart_results_values(r, i)[0];
  bart_results_free(r);
  return value;
}

static void until_samples(const bart_build* build, int num) {
  while (progress_of(build, "num_samples_completed") < num) {
    int32_t done;
    OK(bart_build_wait(build, 0.01, &done));
    CHECK(done == 0);
  }
}

static void text_of(const bart_build* build, int32_t whole, char* text, size_t size) {
  bart_results* r;
  OK(bart_build_progress(build, &r));
  OK(bart_build_text(r, whole, text, &size));
  CHECK(size == strlen(text) + 1);
  bart_results_free(r);
}

int main(void) {
  char text[1000];
  int32_t was_running = -1;
  bart_build* build;
  bart_model* model = NULL;
  make_data();
  CHECK(bart_build_supported() == 1);

  /* the same model as that of a fit */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    run(kind, settings(41, 2), &build);
    const any_model built = wait_for(build);
    CHECK(progress_of(build, "progress") == 1 && progress_of(build, "num_samples_completed") == 41 && progress_of(build, "num_samples") == 41);
    CHECK(progress_of(build, "done") == 1 && progress_of(build, "stopped") == 0 && progress_of(build, "failed") == 0);
    CHECK(isnan(progress_of(build, "time_remaining_estimate")));
    same_and_free(kind, wait_for(build), run(kind, settings(41, 2), NULL));
    OK(bart_build_stop(build, &was_running));
    CHECK(was_running == 0 && strstr(bart_build_stop_text(0), "Nothing to stop"));
    text_of(build, 0, text, sizeof text);
    CHECK(strstr(text, "41 / 41 draws after the burn-in, 100% of the iterations in ") == text && strstr(text, "(done)"));
    if (built.model) {
      CHECK(bart_build_extended(build, &(bart_extended*){NULL}) == BART_INVALID);
    }
    bart_build_free(build);
    /* the model outlives the build */
    same_and_free(kind, built, run(kind, settings(41, 2), NULL));
  }

  /* a stopped model is that of a shorter run */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    bart_options o = settings(LONG_RUN, 1);
    o.thin = 1 + kind % 2;
    run(kind, o, &build);
    until_samples(build, 5);
    text_of(build, 1, text, sizeof text);
    CHECK(strstr(text, "A bartMachine model built in the background") == text && strstr(text, "Estimated time until completion"));
    CHECK(progress_of(build, "done") == 0 && progress_of(build, "progress") > 0 && progress_of(build, "progress") < 1);
    CHECK(progress_of(build, "num_iterations") > LONG_RUN && progress_of(build, "time_remaining_estimate") > 0);
    CHECK(bart_build_model(build, &model) != BART_OK && model == NULL);
    OK(bart_build_stop(build, &was_running));
    CHECK(was_running == 1 && progress_of(build, "stopped") == 1 && strstr(bart_build_stop_text(1), "Stopping"));
    any_model stopped = wait_for(build);
    o.num_samples = stopped.model ? bart_num_samples(stopped.model) : bart_extended_num_samples(stopped.extended);
    CHECK(o.num_samples >= 5 && o.num_samples < LONG_RUN);
    text_of(build, 0, text, sizeof text);
    CHECK(strstr(text, "(stopped)"));
    bart_build_free(build);
    same_and_free(kind, stopped, run(kind, o, NULL));
  }

  /* stopped in the burn-in: an error, and no model */
  bart_options o = settings(10, 1);
  o.num_burn_in = LONG_RUN;
  run(PLAIN, o, &build);
  OK(bart_build_stop(build, NULL));
  OK(bart_build_wait(build, -1, NULL));
  CHECK(bart_build_model(build, &model) == BART_FAILED && strstr(bart_last_error(), "burn-in") && model == NULL);
  bart_build_free(build);

  /* what is wrong is refused at the start; a flag ends the waiting, not the build */
  bart_table* t = bart_table_new(N);
  OK(bart_table_add_numbers(t, "x1", x1));
  o = settings(LONG_RUN, 2);
  o.num_trees = 0;
  CHECK(bart_fit_start(t, y, &o, 2, &build) == BART_INVALID && build == NULL);
  o = settings(LONG_RUN, 2);
  CHECK(bart_fit_start(t, NULL, &o, 2, &build) == BART_INVALID && bart_fit_start(NULL, y, &o, 2, &build) == BART_INVALID);
  o.quantile = 0.5;
  CHECK(bart_fit_start(t, y, &o, 2, &build) == BART_INVALID);
  bart_table_free(t);
  CHECK(bart_build_progress(NULL, NULL) == BART_INVALID && bart_build_wait(NULL, 0, NULL) == BART_INVALID);
  run(PLAIN, settings(LONG_RUN, 2), &build);
  bart_stop* stop = bart_stop_new();
  bart_stop_request(stop);
  bart_set_stop(stop);
  CHECK(bart_build_wait(build, -1, NULL) == BART_INTERRUPTED);
  bart_set_stop(NULL);
  bart_stop_free(stop);
  CHECK(progress_of(build, "done") == 0 && progress_of(build, "stopped") == 0);
  bart_build_free(build);

  /* builds that nobody waits for, freed while they run or left to the end of the program */
  for (int i = 0; i < 6; i++) {
    run(i % 2 ? HETEROSKEDASTIC : PLAIN, settings(LONG_RUN, 2), &build);
    bart_build_free(build);
  }
  bart_build_free(NULL);
  static bart_build* left;
  run(PLAIN, settings(LONG_RUN, 2), &left);
  printf("models in the background: ok\n");
  return 0;
}
