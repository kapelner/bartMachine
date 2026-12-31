/* Models of several forests and cross-validations that are built in the background, through the C interface (bart_fit_causal_start() and the others), and the
 * convergence in the progress. test_c_background.c has the plain, extended and ordinal models */
#include "bart.h"

#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define N 150
#define LONG_RUN 400000 /* far more samples than any test waits for */

#define CHECK(condition)                                                                      \
  do {                                                                                        \
    if (!(condition)) {                                                                       \
      printf("line %d: %s failed; last error: %s\n", __LINE__, #condition, bart_last_error()); \
      exit(1);                                                                                \
    }                                                                                         \
  } while (0)
#define OK(call) CHECK((call) == BART_OK)

static double x1[N], x2[N], y[N], noisy[N], zero_one[N], treatment[N], times[N], positive[N], counts[N], event_times[N];
static int32_t one_event[N], two_events[N], classes[N], offsets[N + 1];
static const char* const labels[] = {"a", "b", "c"};

enum {
  CAUSAL, CAUSAL_WITHOUT_SCORES, SURVIVAL, COMPETING, RECURRENT, HURDLE, COUNT, BCF, SEQUENTIAL, PROBIT_INDEPENDENT, PROBIT, LOGIT, /* the fits */
  CV, CV_CLASSES, CV_SEARCH, CV_LOG, CV_NOISE, CV_ORDINAL, CV_MULTICLASS, NUM_KINDS
};

static void make_data(void) {
  uint32_t state = 7;
  for (int i = 0; i < N; i++) {
    double u[5];
    for (int j = 0; j < 5; j++) {
      state = state * 1664525u + 1013904223u;
      u[j] = state / 4294967296.0;
    }
    x1[i] = u[0];
    x2[i] = u[1];
    y[i] = 1 + 4 * u[0] + u[2];
    noisy[i] = 1 + 4 * u[0] + (u[1] > 0.5 ? 4 : 0.1) * (u[2] - 0.5);
    zero_one[i] = y[i] > 3.5;
    treatment[i] = u[3] < 0.3 + 0.4 * u[1];
    times[i] = 1 + (int)(4 * u[4]);
    one_event[i] = u[2] < 0.7;
    two_events[i] = (int)(3 * u[2]);
    classes[i] = y[i] < 2.5 ? 0 : y[i] < 4 ? 1 : 2;
    positive[i] = u[3] < 0.3 ? 0 : y[i];
    counts[i] = floor(4 * u[0] + 2 * u[2]);
    offsets[i + 1] = offsets[i];
    if (times[i] > 2) {
      event_times[offsets[i + 1]++] = 1 + (i % 2);
    }
  }
}

static int cross_validates(int kind) { return kind >= CV; }

static bart_options settings(int32_t num_samples, int32_t num_chains) {
  bart_options o;
  bart_options_default(&o, sizeof o);
  o.num_trees = 8;
  o.num_burn_in = 20;
  o.num_samples = num_samples;
  o.num_chains = num_chains;
  o.has_seed = 1;
  o.seed = 3;
  return o;
}

typedef struct {
  int32_t kind; /* BART_OF_... */
  void* model;
  bart_results* stats;
} any_model;

/* A fit (build NULL) or the start of a build; short_cv: the chains of the folds are much shorter. scores: of BCF and CAUSAL, given instead of estimated */
static bart_status run(int kind, bart_options o, int short_cv, const double* scores, bart_build** build, any_model* m) {
  const double ks[] = {1, 2};
  const int32_t trees[] = {8};
  const int32_t both[] = {0, 1};
  bart_status status;
  bart_table* t = bart_table_new(N);
  OK(bart_table_add_numbers(t, "x1", x1));
  OK(bart_table_add_numbers(t, "x2", x2));
  bart_wrapper_options w;
  bart_wrapper_options_default(&w, sizeof w);
  bart_multiclass_options mo;
  bart_multiclass_options_default(&mo, sizeof mo);
  bart_extended_options eo;
  bart_extended_options_default(&eo, sizeof eo);
  bart_cv_options cv;
  bart_cv_options_default(&cv, sizeof cv);
  cv.k_cvs = ks;
  cv.num_k_cvs = 2;
  cv.num_trees_cvs = trees;
  cv.num_num_trees_cvs = 1;
  cv.num_folds = 2;
  if (short_cv) {
    cv.cv_chain_share = 0.0001;
  }
  if (m != NULL) {
    m->kind = kind >= SEQUENTIAL && kind <= LOGIT ? BART_OF_MULTICLASS : kind == BCF ? BART_OF_BCF : BART_OF_WRAPPER;
    m->model = NULL;
    m->stats = NULL;
  }
#define START_OR_FIT(START, FIT) status = build != NULL ? (START) : (FIT)
#define MODEL(type) ((type**)&m->model)
  switch (kind) {
    case CAUSAL:
    case CAUSAL_WITHOUT_SCORES:
      w.propensity = scores != NULL ? BART_PROPENSITY_GIVEN : kind == CAUSAL ? BART_PROPENSITY_ESTIMATED : BART_PROPENSITY_NONE;
      w.propensity_scores = scores;
      START_OR_FIT(bart_fit_causal_start(t, treatment, y, &o, &w, 2, build), bart_fit_causal(t, treatment, y, &o, &w, 2, NULL, NULL, MODEL(bart_wrapper)));
      break;
    case SURVIVAL:
    case COMPETING: {
      const int32_t* event = kind == SURVIVAL ? one_event : two_events;
      START_OR_FIT(bart_fit_events_start(t, times, event, &o, &w, 2, build), bart_fit_events(t, times, event, &o, &w, 2, NULL, NULL, MODEL(bart_wrapper)));
      break;
    }
    case RECURRENT:
      START_OR_FIT(bart_fit_recurrent_start(t, offsets, event_times, times, &o, &w, 2, build),
                   bart_fit_recurrent(t, offsets, event_times, times, &o, &w, 2, NULL, NULL, MODEL(bart_wrapper)));
      break;
    case HURDLE:
      START_OR_FIT(bart_fit_hurdle_start(t, positive, &o, &w, 2, build), bart_fit_hurdle(t, positive, &o, &w, 2, NULL, NULL, MODEL(bart_wrapper)));
      break;
    case COUNT:
      w.negative_binomial = 1;
      START_OR_FIT(bart_fit_count_start(t, counts, &o, &w, 2, build), bart_fit_count(t, counts, &o, &w, 2, NULL, NULL, MODEL(bart_wrapper)));
      break;
    case BCF: {
      bart_options defaults;
      bart_bcf_options b;
      bart_bcf_options_default(&defaults, sizeof defaults, &b, sizeof b);
      b.num_effect_trees = 5;
      b.propensity_scores = scores;
      START_OR_FIT(bart_fit_bcf_start(t, treatment, y, &o, &b, 2, build), bart_fit_bcf(t, treatment, y, &o, &b, 2, NULL, NULL, MODEL(bart_bcf)));
      break;
    }
    case CV:
    case CV_CLASSES:
    case CV_SEARCH: {
      const double* response = kind == CV_CLASSES ? zero_one : y;
      o.classification = kind == CV_CLASSES;
      if (kind == CV_SEARCH) {
        cv.search = BART_SEARCH_HALVING;
        cv.search_budget = 3;
      }
      if (m != NULL) m->kind = BART_OF_MODEL;
      START_OR_FIT(bart_fit_cv_start(t, response, &o, &cv, 2, build), bart_fit_cv(t, response, &o, &cv, 2, NULL, NULL, MODEL(bart_model), &m->stats));
      break;
    }
    case CV_LOG:
      o.response_transform = BART_TRANSFORM_LOG;
      if (m != NULL) m->kind = BART_OF_EXTENDED;
      START_OR_FIT(bart_fit_extended_cv_start(t, y, &o, &cv, 2, build), bart_fit_extended_cv(t, y, &o, &cv, 2, NULL, NULL, MODEL(bart_extended), &m->stats));
      break;
    case CV_NOISE: {
      bart_model* plain = NULL;
      bart_extended* extended = NULL;
      cv.heteroskedastic_cvs = both;
      cv.num_heteroskedastic_cvs = 2;
      eo.num_variance_trees = 5;
      START_OR_FIT(bart_fit_regression_cv_start(t, noisy, &o, &eo, &cv, 2, build),
                   bart_fit_regression_cv(t, noisy, &o, &eo, &cv, 2, NULL, NULL, &plain, &extended, &m->stats));
      if (m != NULL) {
        m->kind = plain != NULL ? BART_OF_MODEL : BART_OF_EXTENDED;
        m->model = plain != NULL ? (void*)plain : (void*)extended;
      }
      break;
    }
    case CV_ORDINAL:
      cv.loss = BART_LOSS_RPS;
      if (m != NULL) m->kind = BART_OF_EXTENDED;
      START_OR_FIT(bart_fit_ordinal_cv_start(t, classes, labels, 3, &o, &eo, &cv, 2, build),
                   bart_fit_ordinal_cv(t, classes, labels, 3, &o, &eo, &cv, 2, NULL, NULL, MODEL(bart_extended), &m->stats));
      break;
    case CV_MULTICLASS:
      cv.cv_chain_share = 1;
      if (m != NULL) m->kind = BART_OF_MULTICLASS;
      START_OR_FIT(bart_fit_multiclass_cv_start(t, classes, labels, 3, &o, &mo, &cv, 2, build),
                   bart_fit_multiclass_cv(t, classes, labels, 3, &o, &mo, &cv, 2, NULL, NULL, MODEL(bart_multiclass), &m->stats));
      break;
    default:
      mo.method = kind == SEQUENTIAL ? BART_MULTICLASS_SEQUENTIAL : kind == PROBIT ? BART_MULTICLASS_PROBIT : kind == LOGIT ? BART_MULTICLASS_LOGIT
                                                                                                                : BART_MULTICLASS_PROBIT_INDEPENDENT;
      START_OR_FIT(bart_fit_multiclass_start(t, classes, labels, 3, &o, &mo, 2, build), bart_fit_multiclass(t, classes, labels, 3, &o, &mo, 2, NULL, NULL, MODEL(bart_multiclass)));
  }
  bart_table_free(t);
  return status;
}

static bart_status take(const bart_build* build, any_model* m) {
  bart_status status = BART_FAILED;
  memset(m, 0, sizeof *m);
  m->kind = bart_build_kind(build);
  switch (m->kind) {
    case BART_OF_MODEL: status = bart_build_model(build, MODEL(bart_model)); break;
    case BART_OF_EXTENDED: status = bart_build_extended(build, MODEL(bart_extended)); break;
    case BART_OF_MULTICLASS: status = bart_build_multiclass(build, MODEL(bart_multiclass)); break;
    case BART_OF_WRAPPER: status = bart_build_wrapper(build, MODEL(bart_wrapper)); break;
    case BART_OF_BCF: status = bart_build_bcf(build, MODEL(bart_bcf)); break;
    default: status = bart_build_model(build, MODEL(bart_model)); /* undecided: why there is none */
  }
  if (status == BART_OK) {
    OK(bart_build_stats(build, &m->stats));
  }
  return status;
}

static void free_model(any_model m) {
  switch (m.kind) {
    case BART_OF_MODEL: bart_free(m.model); break;
    case BART_OF_EXTENDED: bart_extended_free(m.model); break;
    case BART_OF_MULTICLASS: bart_multiclass_free(m.model); break;
    case BART_OF_WRAPPER: bart_wrapper_free(m.model); break;
    default: bart_bcf_free(m.model);
  }
  bart_results_free(m.stats);
}

static bart_status serialize(any_model m, unsigned char* buffer, size_t* size) {
  switch (m.kind) {
    case BART_OF_MODEL: return bart_serialize(m.model, buffer, size);
    case BART_OF_EXTENDED: return bart_extended_serialize(m.model, buffer, size);
    case BART_OF_MULTICLASS: return bart_multiclass_serialize(m.model, buffer, size);
    case BART_OF_WRAPPER: return bart_wrapper_serialize(m.model, buffer, size);
    default: return bart_bcf_serialize(m.model, buffer, size);
  }
}

static void same_results(const bart_results* a, const bart_results* b) {
  CHECK(bart_results_count(a) == bart_results_count(b));
  for (int32_t i = 0; i < bart_results_count(a); i++) {
    const int64_t length = bart_results_length(a, i);
    CHECK(length == bart_results_length(b, i) && strcmp(bart_results_name(a, i), bart_results_name(b, i)) == 0);
    CHECK(length == 0 || memcmp(bart_results_values(a, i), bart_results_values(b, i), (size_t)length * sizeof(double)) == 0);
  }
}

/* The same files, statistics of the cross-validation and results of fitting. Frees both */
static void same_and_free(any_model a, any_model b) {
  size_t size_a = 0, size_b = 0;
  CHECK(a.kind == b.kind);
  OK(serialize(a, NULL, &size_a));
  OK(serialize(b, NULL, &size_b));
  CHECK(size_a == size_b);
  unsigned char *in_a = malloc(size_a), *in_b = malloc(size_b);
  OK(serialize(a, in_a, &size_a));
  OK(serialize(b, in_b, &size_b));
  CHECK(memcmp(in_a, in_b, size_a) == 0);
  free(in_a);
  free(in_b);
  if (b.stats != NULL) {
    same_results(a.stats, b.stats);
  } else {
    CHECK(bart_results_count(a.stats) == 0);
  }
  bart_results *ra = NULL, *rb = NULL;
  if (a.kind == BART_OF_WRAPPER) {
    OK(bart_wrapper_fit_results(a.model, &ra));
    OK(bart_wrapper_fit_results(b.model, &rb));
  } else if (a.kind == BART_OF_BCF) {
    OK(bart_bcf_fit_results(a.model, &ra));
    OK(bart_bcf_fit_results(b.model, &rb));
  } else if (a.kind == BART_OF_MULTICLASS) {
    OK(bart_multiclass_fit_results(a.model, &ra));
    OK(bart_multiclass_fit_results(b.model, &rb));
  }
  if (ra != NULL) {
    same_results(ra, rb);
  }
  bart_results_free(ra);
  bart_results_free(rb);
  free_model(a);
  free_model(b);
}

static double number_in(const bart_results* r, const char* name) {
  const int32_t i = bart_results_index(r, name);
  CHECK(i >= 0 && bart_results_length(r, i) >= 1);
  return bart_results_values(r, i)[0];
}

static double progress_of(const bart_build* build, const char* name) {
  bart_results* r;
  OK(bart_build_progress(build, &r));
  const double value = number_in(r, name);
  bart_results_free(r);
  return value;
}

static void text_of(const bart_build* build, char* text, size_t size) {
  bart_results* r;
  OK(bart_build_progress_convergence(build, &r));
  OK(bart_build_text(r, 0, text, &size));
  bart_results_free(r);
}

static int32_t num_samples_of(any_model m) {
  switch (m.kind) {
    case BART_OF_MODEL: return bart_num_samples(m.model);
    case BART_OF_EXTENDED: return bart_extended_num_samples(m.model);
    case BART_OF_MULTICLASS: return bart_multiclass_num_samples(m.model);
    case BART_OF_WRAPPER: return bart_wrapper_num_samples(m.model);
    default: return bart_bcf_num_samples(m.model);
  }
}

/* The scores that a model estimated, for the shorter run */
static void scores_of(any_model m, double* scores) {
  bart_results* r;
  if (m.kind == BART_OF_BCF) {
    OK(bart_bcf_fit_results(m.model, &r));
  } else {
    OK(bart_wrapper_fit_results(m.model, &r));
  }
  const int32_t i = bart_results_index(r, "propensity");
  CHECK(i >= 0 && bart_results_length(r, i) == N);
  memcpy(scores, bart_results_values(r, i), N * sizeof(double));
  bart_results_free(r);
}

static void check_several_models(int kind, const bart_results* r) {
  const int32_t names = bart_results_index(r, "models");
  const char* const first = kind == CAUSAL || kind == BCF ? "propensity" : kind == COMPETING ? "event_1" : kind == HURDLE ? "zero" : kind == SEQUENTIAL ? "a vs later" : NULL;
  const char* const second = kind == CAUSAL || kind == BCF ? "outcome" : kind == COMPETING ? "event_2" : kind == HURDLE ? "positive" : "b vs later";
  CHECK((first == NULL) == (names < 0));
  const int32_t its = bart_results_index(r, "iterations");
  if (first != NULL) {
    CHECK(bart_results_num_texts(r, names) == 2 && strcmp(bart_results_text(r, names, 0), first) == 0 && strcmp(bart_results_text(r, names, 1), second) == 0);
    CHECK(bart_results_length(r, its) == 4 && bart_results_length(r, bart_results_index(r, "num_iterations")) == 2);
  } else {
    CHECK(bart_results_length(r, its) == 2);
  }
}

static void convergence_of(void) {
  char text[1000];
  bart_build* build;
  bart_results* r;
  bart_table* t = bart_table_new(N);
  OK(bart_table_add_numbers(t, "x1", x1));
  bart_options o = settings(60, 2);
  OK(bart_fit_start(t, y, &o, 2, &build));
  OK(bart_build_wait(build, -1, NULL));
  OK(bart_build_progress_convergence(build, &r));
  CHECK(bart_results_num_texts(r, bart_results_index(r, "convergence_quantity")) == 2 && number_in(r, "convergence_rhat") > 0.9);
  CHECK(number_in(r, "convergence_num_rows") == 50 && number_in(r, "convergence_num_chains") == 2 && number_in(r, "convergence_num_draws_per_chain") == 30);
  CHECK(number_in(r, "convergence_every") == 1 && number_in(r, "sampling_error") > 0);
  CHECK(strcmp(bart_results_text(r, bart_results_index(r, "convergence_reason"), 0), "") == 0);
  bart_results* values;
  bart_model* model;
  OK(bart_build_model(build, &model));
  OK(bart_summary_values(model, 0.5, &values));
  CHECK(number_in(values, "rhat") == number_in(r, "convergence_rhat")); /* that of the finished model */
  bart_results_free(values);
  bart_free(model);
  bart_results_free(r);
  text_of(build, text, sizeof text);
  CHECK(strstr(text, "\nSplit R-hat (ESS): f(x) ") && strstr(text, ", sigma^2 ") && strstr(text, "; 2 chains of 30 draws.\n"));
  CHECK(strstr(text, "\nSampling error of the mean prediction: 0.") && strstr(text, " of the variance of y (2 chains).\n"));
  bart_build_free(build);

  o = settings(60, 1);
  OK(bart_fit_start(t, y, &o, 2, &build));
  OK(bart_build_wait(build, -1, NULL));
  text_of(build, text, sizeof text);
  CHECK(strstr(text, "; the halves of 1 chain of 60 draws.\n") && strstr(text, "prediction: NA (one chain cannot show it: see num_chains).\n"));
  bart_build_free(build);

  o = settings(10, 2);
  o.num_burn_in = LONG_RUN;
  OK(bart_fit_start(t, y, &o, 2, &build));
  text_of(build, text, sizeof text);
  CHECK(strstr(text, "Split R-hat: not known (too few draws after the burn-in).\n") && strstr(text, "prediction: NA (too few draws after the burn-in).\n"));
  bart_build_free(build);

  o = settings(60, 2);
  OK(bart_fit_ordinal_start(t, classes, labels, 3, &o, NULL, 2, &build)); /* no variance of y to compare with */
  OK(bart_build_wait(build, -1, NULL));
  OK(bart_build_progress_convergence(build, &r));
  CHECK(bart_results_num_texts(r, bart_results_index(r, "convergence_quantity")) == 1 && bart_results_index(r, "sampling_error") < 0);
  bart_results_free(r);
  bart_build_free(build);
  bart_table_free(t);
}

/* A model of this kind that was stopped after 5 draws or more. o->num_samples: asked for, then what there is. How many draws take longer than the stop needs to arrive depends
 * on the machine: a build that was done before has all of them, and is repeated with four times as many */
static any_model stopped_model(int kind, bart_options* o) {
  const int several = kind == CAUSAL || kind == BCF || kind == COMPETING || kind == HURDLE || kind == SEQUENTIAL || cross_validates(kind);
  for (int attempt = 0; attempt < 5; attempt++, o->num_samples *= 4) {
    char text[1000];
    size_t size = sizeof text;
    bart_build* build;
    bart_results* r;
    any_model m;
    double completed = 0;
    int seen = 0; /* the progress of a build that runs, with 5 draws */
    OK(run(kind, *o, 1, NULL, &build, NULL));
    while (completed < 5) {
      OK(bart_build_wait(build, 0.001, NULL));
      OK(bart_build_progress_convergence(build, &r));
      completed = number_in(r, "num_samples_completed");
      CHECK(number_in(r, "failed") == 0);
      if (completed >= 5) { /* one progress for all that is checked, as the build goes on */
        const double progress = number_in(r, "progress");
        OK(bart_build_text(r, 0, text, &size));
        seen = completed < o->num_samples;
        CHECK(progress > 0 && (seen ? progress < 1 : progress <= 1));
        CHECK(!seen || (strstr(text, " draws after the burn-in, ") && (strstr(text, "% of the work in ") != NULL) == several));
      }
      bart_results_free(r);
    }
    OK(bart_build_stop(build, NULL));
    OK(bart_build_wait(build, -1, NULL));
    OK(take(build, &m));
    const int num_samples = num_samples_of(m);
    CHECK(num_samples >= 5 && num_samples <= o->num_samples);
    CHECK(num_samples == o->num_samples || progress_of(build, "stopped") == 1);
    bart_build_free(build);
    if (seen && num_samples < o->num_samples) {
      o->num_samples = num_samples;
      return m;
    }
    free_model(m);
  }
  CHECK(!"the build was done before the stop arrived");
  exit(1);
}

int main(void) {
  bart_build* build;
  bart_results* r;
  any_model m, other;
  double scores[N];
  make_data();

  /* the same model as that of a fit, and what the progress says of it */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    for (int num_chains = 1; num_chains <= 2; num_chains++) {
      OK(run(kind, settings(31, num_chains), 0, NULL, &build, NULL));
      OK(bart_build_wait(build, -1, NULL));
      OK(bart_build_progress_convergence(build, &r));
      CHECK(number_in(r, "progress") == 1 && number_in(r, "num_samples_completed") == 31 && number_in(r, "done") == 1 && number_in(r, "failed") == 0);
      CHECK(bart_results_index(r, "convergence_rhat") < 0 && bart_results_index(r, "sampling_error") < 0); /* as in R */
      bart_results* seen;
      bart_figure* f;
      OK(bart_build_progress_draws(build, &seen));
      CHECK(bart_results_count(seen) == bart_results_count(r));
      CHECK(bart_plot_build(seen, &f) == BART_INVALID && f == NULL);
      CHECK(strcmp(bart_last_error(), "There is nothing to plot: this kind of model does not show its draws while it is built.") == 0);
      bart_results_free(seen);
      CHECK(cross_validates(kind) == (bart_results_index(r, "cross_validated") >= 0));
      if (num_chains == 2) {
        check_several_models(kind, r);
      }
      bart_results_free(r);
      OK(take(build, &m));
      if (m.kind != BART_OF_BCF) {
        bart_bcf* none;
        CHECK(bart_build_bcf(build, &none) == BART_INVALID && none == NULL);
      }
      bart_build_free(build);
      OK(run(kind, settings(31, num_chains), 0, NULL, NULL, &other));
      same_and_free(m, other);
    }
  }

  /* a stopped model is that of a shorter run, of causal effects of one that is given the scores */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    if (kind == CV_MULTICLASS || kind == CV_SEARCH) {
      continue; /* the folds have chains of full length */
    }
    const int with_scores = kind == CAUSAL || kind == BCF;
    bart_options o = settings(kind == CAUSAL ? 20000 : LONG_RUN, 1); /* the propensity model of CAUSAL is as long as its outcome model */
    o.thin = 1 + kind % 2;
    m = stopped_model(kind, &o);
    if (cross_validates(kind)) { /* its chains in the folds were a share of the long ones: only what was chosen can be looked at */
      CHECK(number_in(m.stats, "num_trees") == 8);
      free_model(m);
      continue;
    }
    if (with_scores) {
      bart_results *ra, *rb;
      scores_of(m, scores);
      OK(run(kind, o, 0, scores, NULL, &other));
      OK(kind == BCF ? bart_bcf_fit_results(m.model, &ra) : bart_wrapper_fit_results(m.model, &ra));
      OK(kind == BCF ? bart_bcf_fit_results(other.model, &rb) : bart_wrapper_fit_results(other.model, &rb));
      same_results(ra, rb);
      bart_results_free(ra);
      bart_results_free(rb);
      free_model(m);
      free_model(other);
    } else {
      OK(run(kind, o, 0, NULL, NULL, &other));
      same_and_free(m, other);
    }
  }

  /* stopped before there is anything to make a model of */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    bart_options o = settings(LONG_RUN, 1);
    o.num_burn_in = LONG_RUN;
    OK(run(kind, o, 0, NULL, &build, NULL));
    if (kind == BCF) { /* the propensity model has its own settings: the outcome model is in its burn-in, or the scores are not there yet */
      OK(bart_build_wait(build, 0, NULL));
    }
    OK(bart_build_stop(build, NULL));
    OK(bart_build_wait(build, -1, NULL));
    CHECK(take(build, &m) == BART_FAILED && m.model == NULL);
    CHECK(strstr(bart_last_error(), kind == CAUSAL || kind == BCF ? "propensity scores" : cross_validates(kind) ? "during the cross-validation" : "burn-in") ||
          (kind == BCF && strstr(bart_last_error(), "burn-in")));
    CHECK(progress_of(build, "failed") == 0);
    if (cross_validates(kind)) {
      CHECK(bart_build_stats(build, &r) == BART_FAILED && r == NULL);
    }
    bart_build_free(build);
  }

  /* what is wrong is refused at the start, also what the engine finds */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    bart_options o = settings(LONG_RUN, 1);
    o.num_trees = 0;
    if (cross_validates(kind)) {
      o = settings(LONG_RUN, 1);
      o.alpha = 2;
      if (kind == CV_SEARCH) {
        continue;
      }
    }
    CHECK(run(kind, o, 0, NULL, &build, NULL) == BART_INVALID && build == NULL);
  }
  treatment[3] = 2;
  CHECK(run(CAUSAL, settings(10, 1), 0, NULL, &build, NULL) == BART_INVALID && run(BCF, settings(10, 1), 0, NULL, &build, NULL) == BART_INVALID);
  treatment[3] = 1;

  convergence_of();

  /* builds that nobody waits for */
  for (int kind = 0; kind < NUM_KINDS; kind++) {
    OK(run(kind, settings(LONG_RUN, 2), 0, NULL, &build, NULL));
    bart_build_free(build);
  }
  static bart_build* left;
  OK(run(HURDLE, settings(LONG_RUN, 2), 0, NULL, &left, NULL));
  printf("models of several forests and cross-validations in the background: ok\n");
  return 0;
}
