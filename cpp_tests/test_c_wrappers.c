/* The models built on the existing fits through the C interface, against bindings/reference/wrappers (which R reproduces: check_wrappers_in_r.R):
 * every file loads as its kind and saves to its own bytes, and the predictions at the first 10 rows are those of <kind>_predictions.txt, bit for
 * bit. Also: the same fit with 1 and 3 threads, progress, refusals. test_c_wrappers <reference dir>/wrappers */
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
static double x1[ROWS], x2[ROWS], treatment[ROWS], y_causal[ROWS], y_hurdle[ROWS], end_time[ROWS];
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
    for (int skip = 0; skip < 3; skip++) { /* time, event, cause */
      strtod(end + 1, &end);
    }
    end_time[i] = strtod(end + 1, &end);
    y_hurdle[i] = strtod(end + 1, &end);
    line = strchr(end, '\n') + 1;
  }
  free(text);
  text = (char*)read_file("event_times.csv", &size);
  line = strchr(text, '\n') + 1;
  int count = 0;
  for (char* end; *line != 0; line = strchr(end, '\n') + 1) {
    const long subject = strtol(line, &end, 10);
    const double time = strtod(end + 1, &end);
    if (subject <= 10) {
      event_times[count++] = time;
      for (long s = subject; s <= 10; s++) {
        offsets[s] = count;
      }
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
  CHECK(w.coverage == 0.95 && w.propensity == BART_PROPENSITY_ESTIMATED && isnan(w.overlap_cut) && w.log_transform == 1);
  bart_table* all = table_of(0, ROWS);
  const char* names[] = {"causal.bart", "hurdle.bart"};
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
      bart_results* r = NULL;
      CHECK(bart_wrapper_fit_results(model, &r) == BART_OK);
      CHECK(k == 1 || (bart_results_index(r, "cate_draws") >= 0 && bart_results_dim(r, bart_results_index(r, "cate_draws"), 0) == ROWS &&
                       bart_results_dim(r, bart_results_index(r, "cate_draws"), 1) == 100));
      bart_results_free(r);
      bart_wrapper_free(model);
    }
    free(bytes);
  }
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
