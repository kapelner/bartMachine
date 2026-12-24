/* The models built on the existing fits through the C interface, against bindings/reference/wrappers (which R reproduces: check_wrappers_in_r.R):
 * every file loads as its kind and saves to its own bytes, and the predictions at the first 10 rows are those of <kind>_predictions.txt, bit for
 * bit. Also: the same fit with 1 and 3 threads, progress, refusals. The printed summaries of the fitted and loaded models of every kind, and of
 * the multiclass models of bindings/reference/multiclass, equal R's text (summary_*.txt, make_kind_summary_reference.R) byte for byte.
 * test_c_wrappers <reference dir>/wrappers */
#include "bart.h"

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int failures = 0;
#define CHECK(condition)                                                                        \
  do {                                                                                          \
    if (!(condition)) {                                                                         \
      fprintf(stderr, "%s:%d: failed: %s (%s)\n", __FILE__, __LINE__, #condition, bart_last_error()); \
      failures++;                                                                               \
    }                                                                                           \
  } while (0)

static const char* dir;

static unsigned char* read_file(const char* name, size_t* size) {
  char path[4096];
  snprintf(path, sizeof path, "%s/%s", dir, name);
  FILE* f = fopen(path, "rb");
  if (f == NULL) {
    fprintf(stderr, "cannot read %s\n", path);
    exit(1);
  }
  fseek(f, 0, SEEK_END);
  *size = (size_t)ftell(f);
  fseek(f, 0, SEEK_SET);
  unsigned char* bytes = malloc(*size + 1);
  if (bytes == NULL || fread(bytes, 1, *size, f) != *size) {
    exit(1);
  }
  bytes[*size] = 0;
  fclose(f);
  return bytes;
}

/* The first rows of data.csv: x1, x2 and the codes of g */
#define ROWS 80
static double x1[ROWS], x2[ROWS], treatment[ROWS], y_causal[ROWS], y_hurdle[ROWS], end_time[ROWS], time_[ROWS];
static int32_t event_[ROWS], cause[ROWS];
/* the event times of every subject, for fits */
static int32_t all_offsets[ROWS + 1];
static double all_event_times[ROWS * 100];
/* the event times of the first 10 subjects, as bart_wrapper_recurrent() takes them */
static int32_t offsets[11];
static double event_times[ROWS * 10];
static int32_t g[ROWS];
static const char* LEVELS[] = {"a", "b", "c"};

static void read_data(void) {
  size_t size;
  char* text = (char*)read_file("data.csv", &size);
  char* line = strchr(text, '\n') + 1;
  for (int i = 0; i < ROWS; i++) {
    char* end;
    x1[i] = strtod(line, &end);
    x2[i] = strtod(end + 1, &end);
    g[i] = (int32_t)(end[1] - 'a');
    end += 2;
    treatment[i] = strtod(end + 1, &end);
    y_causal[i] = strtod(end + 1, &end);
    time_[i] = strtod(end + 1, &end);
    event_[i] = (int32_t)strtol(end + 1, &end, 10);
    cause[i] = (int32_t)strtol(end + 1, &end, 10);
    end_time[i] = strtod(end + 1, &end);
    y_hurdle[i] = strtod(end + 1, &end);
    line = strchr(end, '\n') + 1;
  }
  free(text);
  text = (char*)read_file("event_times.csv", &size);
  line = strchr(text, '\n') + 1;
  int count = 0, all = 0;
  for (char* end; *line != 0; line = strchr(end, '\n') + 1) {
    const long subject = strtol(line, &end, 10);
    const double time = strtod(end + 1, &end);
    if (subject <= 10) {
      event_times[count++] = time;
      for (long s = subject; s <= 10; s++) {
        offsets[s] = count;
      }
    }
    all_event_times[all++] = time; /* the file is sorted by subject */
    for (long s = subject; s <= ROWS; s++) {
      all_offsets[s] = all;
    }
  }
  free(text);
}

static bart_table* table_of(int first, int n) {
  bart_table* t = bart_table_new(n);
  CHECK(bart_table_add_numbers(t, "x1", x1 + first) == BART_OK);
  CHECK(bart_table_add_numbers(t, "x2", x2 + first) == BART_OK);
  CHECK(bart_table_add_factor(t, "g", g + first, LEVELS, 3) == BART_OK);
  return t;
}

/* every result is the line "<label>.<name> ..." of the predictions file, number for number */
static void same_as_file(const char* predictions, const char* label, bart_results* r) {
  CHECK(r != NULL && bart_results_count(r) > 0);
  for (int32_t i = 0; i < bart_results_count(r); i++) {
    char key[256];
    snprintf(key, sizeof key, "\n%s.%s ", label, bart_results_name(r, i));
    const char* at = strstr(predictions, key);
    if (at == NULL && strncmp(predictions, key + 1, strlen(key + 1)) == 0) {
      at = predictions - 1;
    }
    CHECK(at != NULL);
    if (at == NULL) {
      continue;
    }
    char* p = (char*)at + strlen(key);
    const double* v = bart_results_values(r, i);
    int64_t equal = 0, n = bart_results_length(r, i);
    for (int64_t k = 0; k < n; k++) {
      const double expected = strtod(p, &p);
      equal += expected == v[k] || (isnan(expected) && isnan(v[k]));
    }
    if (equal != n) {
      fprintf(stderr, "%s: %lld of %lld numbers differ\n", key + 1, (long long)(n - equal), (long long)n);
    }
    CHECK(equal == n && (*p == '\n' || *p == 0));
  }
}

/* text equals the file, byte for byte; with skip_time, except the number in "built in <number> secs" */
static void same_text(const char* text, const char* file, int skip_time) {
  size_t size;
  char* expected = (char*)read_file(file, &size);
  int same;
  const char *a = strstr(text, "built in "), *b = strstr(expected, "built in ");
  if (skip_time && a != NULL && b != NULL) {
    const char *a_end = strstr(a, " secs"), *b_end = strstr(b, " secs");
    same = a_end != NULL && b_end != NULL && a - text == b - expected && strncmp(text, expected, (size_t)(a - text)) == 0 &&
           strcmp(a_end, b_end) == 0;
  } else {
    same = !skip_time && strcmp(text, expected) == 0;
  }
  if (!same) {
    fprintf(stderr, "%s differs; the C text:\n%s", file, text);
  }
  CHECK(same);
  free(expected);
}

static void same_wrapper_text(const bart_wrapper* model, const char* file) {
  size_t size = 0;
  CHECK(bart_wrapper_summary_text(model, NULL, &size) == BART_OK && size > 1);
  char* text = malloc(size);
  size_t small = size - 1;
  CHECK(bart_wrapper_summary_text(model, text, &small) == BART_INVALID);
  CHECK(bart_wrapper_summary_text(model, text, &size) == BART_OK && strlen(text) + 1 == size);
  same_text(text, file, 0);
  free(text);
}

static void kind_file(const char* name, int32_t kind) {
  char file[256], predictions_file[256];
  snprintf(file, sizeof file, "%s.bart", name);
  snprintf(predictions_file, sizeof predictions_file, "%s_predictions.txt", name);
  size_t size, saved_size = 0;
  unsigned char* bytes = read_file(file, &size);
  int32_t found = 0;
  CHECK(bart_kind_of(bytes, size, &found) == BART_OK && found == kind);
  bart_wrapper* model = NULL;
  CHECK(bart_wrapper_deserialize(bytes, size, &model) == BART_OK);
  CHECK(bart_wrapper_kind(model) == kind);
  CHECK(bart_wrapper_serialize(model, NULL, &saved_size) == BART_OK && saved_size == size);
  unsigned char* saved = malloc(saved_size);
  CHECK(bart_wrapper_serialize(model, saved, &saved_size) == BART_OK && memcmp(saved, bytes, size) == 0);
  free(saved);
  bart_model* plain = NULL;
  CHECK(bart_deserialize(bytes, size, &plain) == BART_INVALID && plain == NULL);
  CHECK(bart_deserialize(bytes, size - 1, &plain) == BART_INVALID);
  bart_wrapper* cut = NULL;
  CHECK(bart_wrapper_deserialize(bytes, size - 1, &cut) == BART_INVALID && cut == NULL);
  CHECK(bart_wrapper_num_columns(model) == 3 && strcmp(bart_wrapper_column_name(model, 2), "g") == 0);
  CHECK(bart_wrapper_column_num_levels(model, 2) == 3 && strcmp(bart_wrapper_column_level(model, 2, 1), "b") == 0);
  CHECK(bart_wrapper_num_features(model) == 5 && strcmp(bart_wrapper_feature_name(model, 4), "g_c") == 0);
  CHECK(bart_wrapper_num_samples(model) == 100 && bart_wrapper_num_trees(model, 0) == 10);
  bart_results* r = NULL;
  CHECK(bart_wrapper_summary(model, &r) == BART_OK && bart_results_index(r, "conf_level") >= 0 && bart_results_index(r, "nothing") == -1);
  bart_results_free(r);
  CHECK(bart_wrapper_fit_results(model, &r) == BART_OK && bart_results_count(r) == 0);
  bart_results_free(r);
  char summary_file[256];
  snprintf(summary_file, sizeof summary_file, "summary_%s_loaded.txt", name);
  same_wrapper_text(model, summary_file);

  size_t text_size;
  char* predictions = (char*)read_file(predictions_file, &text_size);
  bart_table* first = table_of(0, 10);
  bart_table* second = table_of(10, 10);
  r = NULL;
  if (kind == BART_KIND_CAUSAL) {
    CHECK(bart_wrapper_causal_effects(model, first, NULL, 0.95, 2, &r) == BART_OK);
    same_as_file(predictions, "effects", r);
    bart_results_free(r);
    CHECK(bart_wrapper_hurdle(model, first, 0.95, NULL, 0, 1, &r) == BART_INVALID && r == NULL);
  } else if (kind == BART_KIND_SURVIVAL || kind == BART_KIND_COMPETING_RISKS) {
    CHECK(bart_wrapper_event_curves(model, first, NAN, 0.95, 2, &r) == BART_OK);
    same_as_file(predictions, "curves", r);
    bart_results_free(r);
    CHECK(bart_wrapper_hazard_ratio(model, first, second, 1, 0.95, 2, &r) == BART_OK);
    same_as_file(predictions, "hazard_ratio", r);
    bart_results_free(r);
    CHECK(bart_wrapper_hazard_ratio(model, first, second, 3, 0.95, 2, &r) == BART_INVALID);
  } else if (kind == BART_KIND_RECURRENT) {
    CHECK(bart_wrapper_recurrent(model, first, offsets, event_times, end_time, 0.95, 2, &r) == BART_OK);
    same_as_file(predictions, "recurrent", r);
    bart_results_free(r);
  } else if (kind == BART_KIND_HURDLE) {
    CHECK(bart_wrapper_hurdle(model, first, 0.95, NULL, 0, 2, &r) == BART_OK);
    same_as_file(predictions, "hurdle", r);
    bart_results_free(r);
  }
  bart_table_free(first);
  bart_table_free(second);
  free(predictions);
  bart_wrapper_free(model);
  free(bytes);
}

/* the multiclass models of ../multiclass: summaries of the loaded files and of the C fits, against R's */
#define MC_ROWS 90
static void multiclass_summaries(const bart_options* o) {
  static double mx1[MC_ROWS], mx2[MC_ROWS];
  static int32_t mg[MC_ROWS], my[MC_ROWS];
  static const char* LABELS[] = {"hi", "lo", "mid"};
  size_t size;
  char* text = (char*)read_file("../multiclass/data.csv", &size);
  char* line = strchr(text, '\n') + 1;
  for (int i = 0; i < MC_ROWS; i++) {
    char* end;
    mx1[i] = strtod(line, &end);
    mx2[i] = strtod(end + 1, &end);
    mg[i] = (int32_t)(end[1] - 'a');
    end += 3;
    my[i] = strncmp(end, "hi", 2) == 0 ? 0 : strncmp(end, "lo", 2) == 0 ? 1 : 2;
    line = strchr(end, '\n') + 1;
  }
  free(text);
  bart_table* t = bart_table_new(MC_ROWS);
  CHECK(bart_table_add_numbers(t, "x1", mx1) == BART_OK);
  CHECK(bart_table_add_numbers(t, "x2", mx2) == BART_OK);
  CHECK(bart_table_add_factor(t, "g", mg, LEVELS, 3) == BART_OK);
  const char* methods[] = {"sequential", "probit_independent", "probit"};
  const int32_t codes[] = {BART_MULTICLASS_SEQUENTIAL, BART_MULTICLASS_PROBIT_INDEPENDENT, BART_MULTICLASS_PROBIT};
  for (int k = 0; k < 3; k++) {
    char file[256];
    bart_multiclass* model = NULL;
    for (int fitted = 0; fitted <= 1; fitted++) {
      if (fitted) {
        bart_multiclass_options m;
        bart_multiclass_options_default(&m, sizeof m);
        const int32_t order[] = {1, 2, 0}; /* lo, mid, hi */
        m.method = codes[k];
        if (codes[k] == BART_MULTICLASS_SEQUENTIAL) {
          m.class_order = order;
          m.num_class_order = 3;
        } else if (codes[k] == BART_MULTICLASS_PROBIT) {
          m.reference_class = 1;
        }
        CHECK(bart_fit_multiclass(t, my, LABELS, 3, o, &m, 2, NULL, NULL, &model) == BART_OK);
      } else {
        snprintf(file, sizeof file, "%s/../multiclass/%s.bart", dir, methods[k]);
        CHECK(bart_multiclass_load(file, &model) == BART_OK);
      }
      size_t length = 0;
      CHECK(bart_multiclass_summary(model, NULL, &length) == BART_OK && length > 1);
      char* summary = malloc(length);
      CHECK(bart_multiclass_summary(model, summary, &length) == BART_OK && strlen(summary) + 1 == length);
      snprintf(file, sizeof file, "../multiclass/summary_%s_%s.txt", methods[k], fitted ? "fit" : "loaded");
      same_text(summary, file, fitted);
      free(summary);
      bart_multiclass_free(model);
      model = NULL;
    }
  }
  CHECK(bart_multiclass_summary(NULL, NULL, &size) == BART_INVALID);
  bart_table_free(t);
}

static int calls = 0;
static int count_calls(double share_done, void* user) {
  (void)user;
  CHECK(share_done >= 0 && share_done <= 1);
  calls++;
  return 0;
}
static int stop_now(double share_done, void* user) {
  (void)share_done;
  (void)user;
  return 1;
}

/* ---- The unset sparse prior (sparse = -1): on in every fit and refit that does not say otherwise, off for causal effects only */

enum { PLAIN, EXTENDED, ORDINAL, MULTICLASS, BCF, CAUSAL, CAUSAL_GIVEN, SURVIVAL, RECURRENT, HURDLE, K_FOLD, FIT_CV, NUM_FITS };

/* a hash of what the fit gives: the bytes of the model's file, or the numbers of a cross-validation; 0 after a failure */
static uint64_t hash_of(const void* data, size_t size) {
  const unsigned char* bytes = data;
  uint64_t h = 1469598103934665603u;
  for (size_t i = 0; i < size; i++) {
    h = (h ^ bytes[i]) * 1099511628211u;
  }
  return h;
}
#define HASH_MODEL(kind, model)                                  \
  do {                                                           \
    size_t size = 0;                                             \
    CHECK(bart_##kind##serialize(model, NULL, &size) == BART_OK); \
    unsigned char* bytes = malloc(size);                         \
    CHECK(bart_##kind##serialize(model, bytes, &size) == BART_OK); \
    hash = hash_of(bytes, size);                                 \
    free(bytes);                                                 \
    bart_##kind##free(model);                                    \
  } while (0)

static uint64_t fit_hash(int what, const bart_table* t, bart_options o, int32_t sparse) {
  static const char* const LABELS[] = {"0", "1", "2"};
  int32_t level[ROWS], fold[ROWS];
  double scores[ROWS];
  for (int i = 0; i < ROWS; i++) {
    level[i] = i % 3;
    fold[i] = 1 + i % 2;
    scores[i] = 0.5;
  }
  uint64_t hash = 0;
  bart_wrapper* w = NULL;
  o.sparse = sparse;
  if (what == PLAIN) {
    bart_model* m = NULL;
    CHECK(bart_fit(t, y_causal, &o, 1, NULL, NULL, &m) == BART_OK);
    HASH_MODEL(, m);
  } else if (what == EXTENDED || what == ORDINAL) {
    bart_extended_options e;
    bart_extended_options_default(&e, sizeof e);
    bart_extended* m = NULL;
    if (what == EXTENDED) {
      e.heteroskedastic = 1;
      CHECK(bart_fit_extended(t, y_causal, NULL, &o, &e, 1, NULL, NULL, &m) == BART_OK);
    } else {
      CHECK(bart_fit_ordinal(t, level, LABELS, 3, &o, &e, 1, NULL, NULL, &m) == BART_OK);
    }
    HASH_MODEL(extended_, m);
  } else if (what == MULTICLASS) {
    bart_multiclass* m = NULL;
    CHECK(bart_fit_multiclass(t, level, LABELS, 3, &o, NULL, 1, NULL, NULL, &m) == BART_OK);
    HASH_MODEL(multiclass_, m);
  } else if (what == BCF) {
    bart_bcf* m = NULL;
    bart_bcf_options b;
    bart_bcf_options_default(NULL, 0, &b, sizeof b);
    b.propensity_scores = scores;
    CHECK(bart_fit_bcf(t, treatment, y_causal, &o, &b, 1, NULL, NULL, &m) == BART_OK);
    HASH_MODEL(bcf_, m);
  } else if (what == CAUSAL || what == CAUSAL_GIVEN) {
    bart_wrapper_options wo;
    bart_wrapper_options_default(&wo, sizeof wo);
    if (what == CAUSAL_GIVEN) {
      wo.propensity = BART_PROPENSITY_GIVEN;
      wo.propensity_scores = scores;
    }
    CHECK(bart_fit_causal(t, treatment, y_causal, &o, &wo, 1, NULL, NULL, &w) == BART_OK);
    HASH_MODEL(wrapper_, w);
  } else if (what == SURVIVAL) {
    CHECK(bart_fit_events(t, time_, event_, &o, NULL, 1, NULL, NULL, &w) == BART_OK);
    HASH_MODEL(wrapper_, w);
  } else if (what == RECURRENT) {
    CHECK(bart_fit_recurrent(t, all_offsets, all_event_times, end_time, &o, NULL, 1, NULL, NULL, &w) == BART_OK);
    HASH_MODEL(wrapper_, w);
  } else if (what == HURDLE) {
    CHECK(bart_fit_hurdle(t, y_hurdle, &o, NULL, 1, NULL, NULL, &w) == BART_OK);
    HASH_MODEL(wrapper_, w);
  } else if (what == K_FOLD) {
    const bart_grid grid = {1, NULL, NULL, NULL, NULL, NULL};
    bart_results* r = NULL;
    CHECK(bart_k_fold_cv(t, y_causal, &o, &grid, fold, 2, 0, 0.5, 1, NULL, NULL, &r) == BART_OK);
    for (int32_t i = 0; r != NULL && i < bart_results_count(r); i++) {
      hash = hash * 31 + hash_of(bart_results_values(r, i), (size_t)bart_results_length(r, i) * sizeof(double));
    }
    bart_results_free(r);
  } else {
    const int32_t trees[] = {5, 10};
    bart_cv_options cv;
    bart_cv_options_default(&cv, sizeof cv);
    cv.num_trees_cvs = trees;
    cv.num_num_trees_cvs = 2;
    cv.folds = fold;
    cv.num_folds = 2;
    bart_results* stats = NULL;
    bart_model* m = NULL;
    CHECK(bart_fit_cv(t, y_causal, &o, &cv, 1, NULL, NULL, &m, &stats) == BART_OK);
    const int32_t at = bart_results_index(stats, "oos_error");
    const uint64_t errors = hash_of(bart_results_values(stats, at), (size_t)bart_results_length(stats, at) * sizeof(double));
    bart_results_free(stats);
    HASH_MODEL(, m);
    hash = hash * 31 + errors;
  }
  return hash;
}

static void unset_sparse(const bart_table* t, bart_options o) {
  CHECK(o.sparse == -1);
  for (int what = 0; what < NUM_FITS; what++) {
    const int causal = what == CAUSAL || what == CAUSAL_GIVEN;
    const uint64_t unset = fit_hash(what, t, o, -1), on = fit_hash(what, t, o, 1), off = fit_hash(what, t, o, 0);
    if (on == off || unset != (causal ? off : on)) {
      fprintf(stderr, "sparse = -1 is wrong in fit %d\n", what);
      failures++;
    }
  }
  bart_model* model = NULL;
  o.sparse = 2;
  CHECK(bart_fit(t, y_causal, &o, 1, NULL, NULL, &model) == BART_INVALID && model == NULL && strstr(bart_last_error(), "sparse") != NULL);
  o.sparse = -2;
  CHECK(bart_fit(t, y_causal, &o, 1, NULL, NULL, &model) == BART_INVALID && model == NULL);
}

int main(int argc, char** argv) {
  if (argc != 2) {
    fprintf(stderr, "usage: test_c_wrappers <bindings/reference/wrappers>\n");
    return 2;
  }
  dir = argv[1];
  read_data();
  kind_file("causal", BART_KIND_CAUSAL);
  kind_file("survival", BART_KIND_SURVIVAL);
  kind_file("competing_risks", BART_KIND_COMPETING_RISKS);
  kind_file("recurrent", BART_KIND_RECURRENT);
  kind_file("hurdle", BART_KIND_HURDLE);

  /* fits: the reference settings give the reference bytes, with any number of threads */
  bart_options o;
  bart_options_default(&o, sizeof o);
  o.num_trees = 10;
  o.num_burn_in = 50;
  o.num_samples = 100;
  o.num_chains = 2;
  o.has_seed = 1;
  o.seed = 7;
  bart_wrapper_options w;
  bart_wrapper_options_default(&w, sizeof w);
  CHECK(w.conf_level == 0.95 && w.propensity == BART_PROPENSITY_ESTIMATED && isnan(w.overlap_cut) && w.log_transform == 1);
  bart_table* all = table_of(0, ROWS);
  const char* names[] = {"causal.bart", "hurdle.bart"};
  unset_sparse(all, o);
  o.sparse = 1; /* options.txt; off is the default of causal effects */
  for (int k = 0; k < 2; k++) {
    size_t size, own = 0;
    unsigned char* bytes = read_file(names[k], &size);
    for (int threads = 1; threads <= 3; threads += 2) {
      bart_wrapper* model = NULL;
      calls = 0;
      if (k == 0) {
        CHECK(bart_fit_causal(all, treatment, y_causal, &o, &w, threads, count_calls, NULL, &model) == BART_OK);
      } else {
        CHECK(bart_fit_hurdle(all, y_hurdle, &o, NULL, threads, count_calls, NULL, &model) == BART_OK);
      }
      CHECK(calls > 0);
      unsigned char* mine = malloc(size + 1);
      own = size + 1;
      CHECK(bart_wrapper_serialize(model, mine, &own) == BART_OK && own == size && memcmp(mine, bytes, size) == 0);
      free(mine);
      same_wrapper_text(model, k == 0 ? "summary_causal_fit.txt" : "summary_hurdle_fit.txt");
      bart_results* r = NULL;
      CHECK(bart_wrapper_fit_results(model, &r) == BART_OK);
      CHECK(k == 1 || (bart_results_index(r, "cate_draws") >= 0 && bart_results_dim(r, bart_results_index(r, "cate_draws"), 0) == ROWS &&
                       bart_results_dim(r, bart_results_index(r, "cate_draws"), 1) == 100));
      bart_results_free(r);
      bart_wrapper_free(model);
    }
    free(bytes);
  }
  /* the fitted models of the other kinds print as R's */
  {
    bart_wrapper* model = NULL;
    w.num_time_points = 8;
    CHECK(bart_fit_events(all, time_, event_, &o, &w, 2, NULL, NULL, &model) == BART_OK);
    same_wrapper_text(model, "summary_survival_fit.txt");
    bart_wrapper_free(model);
    CHECK(bart_fit_events(all, time_, cause, &o, &w, 2, NULL, NULL, &model) == BART_OK);
    same_wrapper_text(model, "summary_competing_risks_fit.txt");
    bart_wrapper_free(model);
    w.num_time_points = 0;
    CHECK(bart_fit_recurrent(all, all_offsets, all_event_times, end_time, &o, &w, 2, NULL, NULL, &model) == BART_OK);
    same_wrapper_text(model, "summary_recurrent_fit.txt");
    bart_wrapper_free(model);
    size_t size = 0;
    CHECK(bart_wrapper_summary_text(NULL, NULL, &size) == BART_INVALID);
  }
  multiclass_summaries(&o);

  /* refusals */
  bart_wrapper* model = NULL;
  CHECK(bart_fit_hurdle(all, y_hurdle, &o, NULL, 1, stop_now, NULL, &model) == BART_INTERRUPTED && model == NULL);
  o.classification = 1;
  CHECK(bart_fit_hurdle(all, y_hurdle, &o, NULL, 1, NULL, NULL, &model) == BART_INVALID && model == NULL);
  o.classification = 0;
  w.propensity = 7;
  CHECK(bart_fit_causal(all, treatment, y_causal, &o, &w, 1, NULL, NULL, &model) == BART_INVALID);
  size_t size;
  unsigned char* v2 = read_file("../regression/model.bart", &size);
  int32_t kind = 0;
  CHECK(bart_kind_of(v2, size, &kind) == BART_OK && kind == BART_KIND_REGRESSION);
  CHECK(bart_wrapper_deserialize(v2, size, &model) == BART_INVALID && model == NULL);
  free(v2);
  CHECK(strcmp(bart_kind_name(BART_KIND_COMPETING_RISKS), "competing_risks") == 0 && strcmp(bart_kind_name(99), "unknown") == 0);
  bart_table_free(all);
  if (failures == 0) {
    printf("all checks passed\n");
  }
  return failures == 0 ? 0 : 1;
}
