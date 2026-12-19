/* The functions of the C interface added in 2.3.0 for the linearity test, the early stop of permutation tests, the nodes and the model matrix,
 * against bindings/reference/nodes (what R gives, make_nodes_reference.R), bit for bit: the reference models of regression/ and classification/
 * fitted with keep_leaf_y_avg. Also: the same with other numbers of threads, bart_leaves() against bart_same_leaf(), a loaded model, refusals.
 * test_c_nodes <reference dir> */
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

static char* read_file(const char* name, size_t* size) {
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
  char* bytes = malloc(*size + 1);
  if (bytes == NULL || fread(bytes, 1, *size, f) != *size) {
    exit(1);
  }
  bytes[*size] = 0;
  fclose(f);
  return bytes;
}

/* data.csv of regression/ or classification/: x1, x2, group (blue, green, red; empty: missing), y */
#define N 60
#define K 9 /* the rows of new data */
static double x1[N], x2[N], y[N];
static int32_t group[N];
static const char* const LEVELS[] = {"blue", "green", "red"};

static void read_data(const char* kind) {
  char name[256];
  size_t size;
  snprintf(name, sizeof name, "%s/data.csv", kind);
  char* text = read_file(name, &size);
  char* p = strchr(text, '\n') + 1;
  for (int i = 0; i < N; i++) {
    char* end;
    x1[i] = *p == ',' ? NAN : strtod(p, &end);
    p = strchr(p, ',') + 1;
    x2[i] = *p == ',' ? NAN : strtod(p, &end);
    p = strchr(p, ',') + 1;
    group[i] = -1;
    for (int32_t l = 0; l < 3; l++) {
      if (strncmp(p, LEVELS[l], strlen(LEVELS[l])) == 0 && p[strlen(LEVELS[l])] == ',') {
        group[i] = l;
      }
    }
    p = strchr(p, ',') + 1;
    y[i] = strtod(p, &end);
    p = strchr(end, '\n') + 1;
  }
  free(text);
}

/* the first n rows */
static bart_table* table_of(int n) {
  bart_table* t = bart_table_new(n);
  CHECK(bart_table_add_numbers(t, "x1", x1) == BART_OK);
  CHECK(bart_table_add_numbers(t, "x2", x2) == BART_OK);
  CHECK(bart_table_add_factor(t, "group", group, LEVELS, 3) == BART_OK);
  return t;
}

/* the numbers of line "<name> ..." of the reference */
static int same_as_reference(const char* reference, const char* name, const double* values, long n) {
  char key[256];
  snprintf(key, sizeof key, "\n%s ", name);
  const char* at = strstr(reference, key);
  if (at == NULL && strncmp(reference, key + 1, strlen(key + 1)) == 0) {
    at = reference - 1;
  }
  if (at == NULL) {
    fprintf(stderr, "%s: not in the reference\n", name);
    failures++;
    return 0;
  }
  char* p = (char*)at + strlen(key);
  long equal = 0;
  for (long k = 0; k < n; k++) {
    const double expected = strtod(p, &p);
    equal += expected == values[k] || (isnan(expected) && isnan(values[k]));
  }
  if (equal != n || (*p != '\n' && *p != 0)) {
    fprintf(stderr, "%s: %ld of %ld numbers differ%s\n", name, n - equal, n, *p != '\n' && *p != 0 ? ", and the reference has more" : "");
    failures++;
    return 0;
  }
  return 1;
}

static void options_of(bart_options* o, int classification) {
  bart_options_default(o, sizeof *o);
  o->num_trees = 10;
  o->num_burn_in = 50;
  o->num_samples = 100;
  o->num_chains = 2;
  o->has_seed = 1;
  o->seed = classification ? 12 : 11;
  o->classification = classification;
  o->use_missing_data = classification;
  o->missing_indicators = classification;
  o->keep_leaf_y_avg = 1;
}

static void node_tables(const char* reference, const bart_model* model, const bart_table* training) {
  const int32_t samples[] = {0, 39};
  for (int s = 0; s < 2; s++) {
    bart_results* r = NULL;
    CHECK(bart_node_table(model, training, samples[s], &r) == BART_OK);
    CHECK(bart_results_count(r) == 13);
    for (int32_t i = 0; i < bart_results_count(r); i++) {
      char name[256];
      snprintf(name, sizeof name, "nodes_%d.%s", samples[s] + 1, bart_results_name(r, i));
      CHECK(bart_results_num_dims(r, i) == 1 && bart_results_length(r, i) == bart_results_length(r, 0));
      CHECK(same_as_reference(reference, name, bart_results_values(r, i), (long)bart_results_length(r, i)));
    }
    /* without the training data: no numbers of records, no posterior moments */
    bart_results* without = NULL;
    CHECK(bart_node_table(model, NULL, samples[s], &without) == BART_OK);
    const double* records = bart_results_values(without, bart_results_index(without, "num_records"));
    const double* variance = bart_results_values(without, bart_results_index(without, "posterior_variance"));
    const double* values = bart_results_values(without, bart_results_index(without, "leaf_value"));
    const double* with_values = bart_results_values(r, bart_results_index(r, "leaf_value"));
    for (int64_t k = 0; k < bart_results_length(without, 0); k++) {
      CHECK(isnan(records[k]) && isnan(variance[k]));
      CHECK(values[k] == with_values[k] || (isnan(values[k]) && isnan(with_values[k])));
    }
    bart_results_free(without);
    bart_results_free(r);
  }
}

static void check_kind(const char* kind, int classification) {
  read_data(kind);
  char name[256];
  size_t size;
  snprintf(name, sizeof name, "nodes/%s.txt", kind);
  char* reference = read_file(name, &size);
  bart_table* training = table_of(N);
  bart_options o;
  options_of(&o, classification);

  /* the linearity test's residuals, the model matrix */
  double residuals[N];
  CHECK(bart_ols_residuals(training, y, residuals) == BART_OK);
  CHECK(same_as_reference(reference, "ols_residuals", residuals, N));
  bart_options defaults;
  bart_options_default(&defaults, sizeof defaults);
  int32_t p = 0;
  CHECK(bart_count_features(training, &defaults, &p) == BART_OK && p == 5);
  double* matrix = malloc(sizeof(double) * N * (size_t)p);
  CHECK(bart_model_matrix(training, NULL, matrix) == BART_OK);
  CHECK(same_as_reference(reference, "model_matrix", matrix, N * (long)p));
  free(matrix);
  int32_t p_model = 0;
  CHECK(bart_count_features(training, &o, &p_model) == BART_OK);
  matrix = malloc(sizeof(double) * N * (size_t)p_model);
  CHECK(bart_model_matrix(training, &o, matrix) == BART_OK);
  CHECK(matrix[0] == x1[0] || (isnan(matrix[0]) && isnan(x1[0])));
  free(matrix);

  bart_model* model = NULL;
  CHECK(bart_fit(training, y, &o, 1, NULL, NULL, &model) == BART_OK);
  const int G = bart_num_samples(model), M = bart_num_trees(model);

  /* projection weights at the first K rows (which have every level of group: R codes a missing level of new data as missing in the indicators
   of the levels the new data have only); the training rows' (NULL) with 3 threads have them as their first rows */
  bart_table* first_k = table_of(K);
  double weights[K * N];
  CHECK(bart_projection_weights(model, training, first_k, 1, weights) == BART_OK);
  CHECK(same_as_reference(reference, "projection_weights", weights, K * N));
  double* all_weights = malloc(sizeof(double) * N * N);
  CHECK(bart_projection_weights(model, training, NULL, 3, all_weights) == BART_OK);
  int same_rows = 1;
  for (int i = 0; i < N; i++) {
    for (int s = 0; s < K; s++) {
      same_rows &= all_weights[s + N * i] == weights[s + K * i];
    }
  }
  CHECK(same_rows);
  free(all_weights);

  /* node_prediction_training_data_indices() at the first K rows, and bart_leaves() */
  const size_t cells = (size_t)K * G * M * N;
  uint8_t* same = malloc(cells);
  CHECK(bart_same_leaf(model, training, first_k, same) == BART_OK);
  double* counts = calloc((size_t)K * G * M, sizeof(double));
  double* first_two = malloc(sizeof(double) * K * 2 * M * N);
  for (int i = 0; i < N; i++) {
    for (int m = 0; m < M; m++) {
      for (int g = 0; g < G; g++) {
        for (int s = 0; s < K; s++) {
          const uint8_t v = same[s + K * (g + (size_t)G * (m + (size_t)M * i))];
          counts[s + K * (g + G * m)] += v;
          if (g < 2) {
            first_two[s + K * (g + 2 * (m + M * i))] = v;
          }
        }
      }
    }
  }
  CHECK(same_as_reference(reference, "same_leaf_counts", counts, (long)K * G * M));
  CHECK(same_as_reference(reference, "same_leaf_samples_1_2", first_two, (long)K * 2 * M * N));
  int32_t* leaf = malloc(sizeof(int32_t) * (size_t)N * G * M);
  int32_t* leaf_star = malloc(sizeof(int32_t) * (size_t)K * G * M);
  CHECK(bart_leaves(model, training, leaf) == BART_OK);
  CHECK(bart_leaves(model, first_k, leaf_star) == BART_OK);
  long agree = 0;
  for (int i = 0; i < N; i++) {
    for (int m = 0; m < M; m++) {
      for (int g = 0; g < G; g++) {
        for (int s = 0; s < K; s++) {
          agree += (leaf_star[s + K * (g + G * m)] == leaf[i + N * (g + G * m)]) == same[s + K * (g + (size_t)G * (m + (size_t)M * i))];
        }
      }
    }
  }
  CHECK(agree == (long)cells);
  /* the training rows themselves: row s of the training data shares its leaf with itself everywhere */
  uint8_t* same_training = malloc((size_t)N * G * M * N);
  CHECK(bart_same_leaf(model, training, NULL, same_training) == BART_OK);
  int diagonal = 1;
  for (int i = 0; i < N; i++) {
    diagonal &= same_training[i + N * (0 + (size_t)G * (0 + (size_t)M * i))] == 1;
  }
  CHECK(diagonal);
  free(same_training);
  free(leaf);
  free(leaf_star);
  free(counts);
  free(first_two);
  free(same);

  node_tables(reference, model, training);

  /* refusals: training data of another size, a sample beyond the last, nowhere to put the result */
  bart_results* r = NULL;
  CHECK(bart_node_table(model, first_k, 0, &r) == BART_INVALID && r == NULL);
  CHECK(bart_node_table(model, training, G, &r) == BART_INVALID && r == NULL);
  CHECK(bart_projection_weights(model, first_k, NULL, 1, weights) == BART_INVALID);
  CHECK(bart_leaves(model, training, NULL) == BART_INVALID);

  /* the model file: the same trees, without y_avg, the record of sigma^2 and k */
  size_t bytes_size = 0;
  CHECK(bart_serialize(model, NULL, &bytes_size) == BART_OK);
  unsigned char* bytes = malloc(bytes_size);
  CHECK(bart_serialize(model, bytes, &bytes_size) == BART_OK);
  bart_model* loaded = NULL;
  CHECK(bart_deserialize(bytes, bytes_size, &loaded) == BART_OK);
  free(bytes);
  bart_results* from_file = NULL;
  CHECK(bart_node_table(loaded, training, 39, &from_file) == BART_OK);
  CHECK(same_as_reference(reference, "nodes_40.num_records", bart_results_values(from_file, bart_results_index(from_file, "num_records")),
                          (long)bart_results_length(from_file, 0)));
  CHECK(same_as_reference(reference, "nodes_40.leaf_value", bart_results_values(from_file, bart_results_index(from_file, "leaf_value")),
                          (long)bart_results_length(from_file, 0)));
  const double* y_avg = bart_results_values(from_file, bart_results_index(from_file, "y_avg"));
  const double* variance = bart_results_values(from_file, bart_results_index(from_file, "posterior_variance"));
  for (int64_t k = 0; k < bart_results_length(from_file, 0); k++) {
    CHECK(isnan(y_avg[k]) && isnan(variance[k]));
  }
  bart_results_free(from_file);
  double loaded_weights[K * N];
  CHECK(bart_projection_weights(loaded, training, first_k, 2, loaded_weights) == BART_OK);
  CHECK(same_as_reference(reference, "projection_weights", loaded_weights, K * N));
  bart_free(loaded);

  /* cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2), with 1 and 3 threads, and without a stop */
  if (strstr(reference, "\npermutation.fit ") != NULL) {
    int32_t stop_after = -1;
    CHECK(bart_permutation_stop_after(0.2, 19, &stop_after) == BART_OK);
    const double stop_after_number = stop_after;
    CHECK(same_as_reference(reference, "permutation.stop_after", &stop_after_number, 1));
    const int32_t x2_column = 1;
    for (int32_t threads = 1; threads <= 3; threads += 2) {
      double fit = NAN, fits[19], p_value = NAN;
      int32_t num_done = -1;
      CHECK(bart_permutation_test_ex(training, y, &o, &x2_column, 1, 19, stop_after, threads, NULL, NULL, &fit, fits, &num_done, &p_value) == BART_OK);
      CHECK(same_as_reference(reference, "permutation.fit", &fit, 1));
      CHECK(num_done >= 1 && num_done <= 19);
      CHECK(same_as_reference(reference, "permutation.permuted_fits", fits, num_done));
      CHECK(same_as_reference(reference, "permutation.p_value", &p_value, 1));
      if (threads == 1) {
        double all[19], all_p = NAN;
        int32_t all_done = -1;
        CHECK(bart_permutation_test_ex(training, y, &o, &x2_column, 1, 19, 0, 2, NULL, NULL, NULL, all, &all_done, &all_p) == BART_OK);
        CHECK(all_done == 19);
        int prefix = 1;
        for (int32_t b = 0; b < num_done; b++) {
          prefix &= all[b] == fits[b];
        }
        CHECK(prefix);
        double old_fits[19], old_p = NAN;
        CHECK(bart_permutation_test(training, y, &o, &x2_column, 1, 19, 2, NULL, NULL, NULL, old_fits, &old_p) == BART_OK);
        CHECK(memcmp(old_fits, all, sizeof all) == 0 && old_p == all_p);
      }
    }
    CHECK(bart_permutation_stop_after(NAN, 19, &stop_after) == BART_OK && stop_after == 0);
    CHECK(bart_permutation_stop_after(0.0, 19, &stop_after) == BART_OK && stop_after == 1);
    CHECK(bart_permutation_stop_after(0.05, 99, &stop_after) == BART_OK && stop_after == 5);
    CHECK(bart_permutation_stop_after(1.5, 19, &stop_after) == BART_INVALID);
    CHECK(bart_permutation_test_ex(training, y, &o, &x2_column, 1, 19, -1, 1, NULL, NULL, NULL, NULL, NULL, NULL) == BART_INVALID);
  }

  bart_free(model);
  bart_table_free(first_k);
  bart_table_free(training);
  free(reference);
}

/* linearity_test(X = x1, x2, g of wrappers/data.csv, y = end_time, stop_alpha = 0.2): the residuals, then a permutation test of all columns
 * (none given) of a model of them, which stops early */
static void check_linearity(void) {
  enum { ROWS = 80 };
  static double wx1[ROWS], wx2[ROWS], end_time[ROWS];
  static int32_t g[ROWS];
  static const char* const G_LEVELS[] = {"a", "b", "c"};
  size_t size;
  char* text = read_file("wrappers/data.csv", &size);
  char* p = strchr(text, '\n') + 1;
  for (int i = 0; i < ROWS; i++) {
    char* end;
    wx1[i] = strtod(p, &end);
    wx2[i] = strtod(end + 1, &end);
    g[i] = (int32_t)(end[1] - 'a');
    end += 2;
    for (int skip = 0; skip < 5; skip++) { /* treatment, y, time, event, cause */
      strtod(end + 1, &end);
    }
    end_time[i] = strtod(end + 1, &end);
    p = strchr(end, '\n') + 1;
  }
  free(text);
  char* reference = read_file("nodes/linearity.txt", &size);
  bart_table* t = bart_table_new(ROWS);
  CHECK(bart_table_add_numbers(t, "x1", wx1) == BART_OK);
  CHECK(bart_table_add_numbers(t, "x2", wx2) == BART_OK);
  CHECK(bart_table_add_factor(t, "g", g, G_LEVELS, 3) == BART_OK);
  double residuals[ROWS];
  CHECK(bart_ols_residuals(t, end_time, residuals) == BART_OK);
  CHECK(same_as_reference(reference, "ols_residuals", residuals, ROWS));
  bart_options o;
  bart_options_default(&o, sizeof o);
  o.num_trees = 10;
  o.num_burn_in = 50;
  o.num_samples = 100;
  o.num_chains = 2;
  o.has_seed = 1;
  o.seed = 11;
  int32_t stop_after = 0;
  CHECK(bart_permutation_stop_after(0.2, 19, &stop_after) == BART_OK);
  for (int32_t threads = 1; threads <= 4; threads += 3) {
    double fit = NAN, fits[19], p_value = NAN;
    int32_t num_done = -1;
    CHECK(bart_permutation_test_ex(t, residuals, &o, NULL, 0, 19, stop_after, threads, NULL, NULL, &fit, fits, &num_done, &p_value) == BART_OK);
    CHECK(num_done < 19);
    CHECK(same_as_reference(reference, "permutation.fit", &fit, 1));
    CHECK(same_as_reference(reference, "permutation.permuted_fits", fits, num_done));
    CHECK(same_as_reference(reference, "permutation.p_value", &p_value, 1));
  }
  bart_table_free(t);
  free(reference);
}

int main(int argc, char** argv) {
  if (argc != 2) {
    fprintf(stderr, "usage: test_c_nodes <bindings/reference>\n");
    return 2;
  }
  dir = argv[1];
  check_kind("regression", 0);
  check_kind("classification", 1);
  check_linearity();
  if (failures > 0) {
    fprintf(stderr, "%d checks failed\n", failures);
    return 1;
  }
  printf("all checks passed\n");
  return 0;
}
