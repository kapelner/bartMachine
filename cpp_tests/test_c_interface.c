/* The C interface from C: that it gives what it promises, and refuses what is wrong */
#include "bart.h"

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int num_failed = 0;
#define CHECK(condition)                                                                        \
  do {                                                                                          \
    if (!(condition)) {                                                                         \
      num_failed++;                                                                             \
      printf("line %d: %s failed (last error: %s)\n", __LINE__, #condition, bart_last_error()); \
    }                                                                                           \
  } while (0)

enum { N = 200 };
static double x1[N], x2[N], y[N], y_class[N];
static int32_t group[N];
static const char* const LEVELS[] = {"a", "b", "c"};

static double uniform(void) { return rand() / (RAND_MAX + 1.0); }

static int count_calls(double share_done, void* user) {
  CHECK(share_done >= 0 && share_done <= 1);
  ++*(int*)user;
  return 0;
}
static int stop(double share_done, void* user) {
  (void)share_done;
  (void)user;
  return 1;
}

static bart_table* make_table(void) {
  bart_table* table = bart_table_new(N);
  CHECK(bart_table_add_factor(table, "group", group, LEVELS, 3) == BART_OK);
  CHECK(bart_table_add_numbers(table, "x1", x1) == BART_OK);
  CHECK(bart_table_add_numbers(table, "x2", x2) == BART_OK);
  return table;
}

static int stop_at_once(void* user) {
  ++*(int*)user;
  return 1;
}

int main(void) {
  bart_table* table;
  bart_options options;
  bart_model *model = NULL, *copy = NULL;
  static double mean[N], mean_again[N], draws[N * 100], interval[2 * N], sigsqs[100], out[N * 2];
  int calls = 0, i, g;

  srand(1);
  for (i = 0; i < N; i++) {
    x1[i] = uniform();
    x2[i] = uniform();
    group[i] = rand() % 3;
    y[i] = 5 * x1[i] + (group[i] == 1 ? 3 : 0) + 0.2 * (uniform() - 0.5);
    y_class[i] = y[i] > 4;
  }
  table = make_table();
  bart_options_default(&options, sizeof options);
  CHECK(options.num_trees == 50 && options.k != options.k /* NaN: 2, or 5 for a quantile model */ && options.alpha == 0.95);
  options.num_trees = 20;
  options.num_samples = 100;
  options.num_chains = 2;
  options.has_seed = 1;
  options.seed = 3;

  CHECK(bart_fit(table, y, &options, 2, count_calls, &calls, &model) == BART_OK);
  CHECK(calls > 0);
  CHECK(bart_num_samples(model) == 100 && bart_num_trees(model) == 20 && bart_num_features(model) == 5);
  CHECK(strcmp(bart_feature_name(model, 3), "group_b") == 0);
  CHECK(bart_feature_name(model, 5) == NULL);

  /* predictions, on one and several threads, and from a copy that went through memory and a file */
  CHECK(bart_predict(model, table, 1, mean) == BART_OK);
  {
    double sse = 0;
    for (i = 0; i < N; i++) {
      sse += (mean[i] - y[i]) * (mean[i] - y[i]);
    }
    CHECK(sqrt(sse / N) < 0.3);
  }
  CHECK(bart_predict(model, table, 3, mean_again) == BART_OK && memcmp(mean, mean_again, sizeof mean) == 0);
  {
    size_t size = 0;
    unsigned char* buffer;
    CHECK(bart_serialize(model, NULL, &size) == BART_OK && size > 1000);
    buffer = (unsigned char*)malloc(size);
    CHECK(bart_serialize(model, buffer, &size) == BART_OK);
    CHECK(bart_deserialize(buffer, size, &copy) == BART_OK);
    CHECK(bart_predict(copy, table, 1, mean_again) == BART_OK && memcmp(mean, mean_again, sizeof mean) == 0);
    bart_free(copy);
    CHECK(bart_deserialize(buffer, size - 1, &copy) == BART_INVALID && copy == NULL);
    CHECK(bart_deserialize(buffer + 1, size - 1, &copy) == BART_INVALID);
    free(buffer);
  }
  CHECK(bart_save(model, "test_c_interface.bart") == BART_OK);
  CHECK(bart_load("test_c_interface.bart", &copy) == BART_OK);
  CHECK(bart_predict(copy, table, 1, mean_again) == BART_OK && memcmp(mean, mean_again, sizeof mean) == 0);
  bart_free(copy);
  remove("test_c_interface.bart");
  CHECK(bart_load("no such file", &copy) == BART_FAILED);

  CHECK(bart_posterior(model, table, 2, draws) == BART_OK);
  CHECK(bart_credible_intervals(model, table, 0.95, 2, interval) == BART_OK);
  for (i = 0; i < N; i++) {
    double sum = 0;
    for (g = 0; g < 100; g++) {
      sum += draws[i + N * g];
    }
    CHECK(fabs(sum / 100 - mean[i]) < 1e-9);
    CHECK(interval[i] <= mean[i] && mean[i] <= interval[i + N]);
  }
  CHECK(bart_prediction_intervals(model, table, 0.95, 500, 2, interval) == BART_OK);
  CHECK(bart_sigsqs(model, sigsqs) == BART_OK && sigsqs[0] > 0);
  {
    int32_t counts[500], pairs[25], total = 0;
    double convergence[3], values[2] = {0.1, 0.9}, pd[200], low = 0, high = 0;
    CHECK(bart_split_counts(model, counts) == BART_OK);
    for (i = 0; i < 500; i++) {
      total += counts[i];
    }
    CHECK(total > 1000);
    CHECK(bart_interaction_counts(model, pairs) == BART_OK && pairs[1] == 0);
    CHECK(bart_convergence(model, convergence) == BART_OK && convergence[0] > 0.9);
    CHECK(bart_partial_dependence(model, table, 0, values, 2, 2, pd) == BART_OK);
    for (g = 0; g < 100; g++) {
      low += pd[2 * g] / 100;
      high += pd[2 * g + 1] / 100;
    }
    CHECK(high - low > 3 && high - low < 5);
  }
  /* data in another order, with a column more and a level less */
  {
    const char* const two[] = {"c", "b"};
    int32_t other[N];
    bart_table* reordered = bart_table_new(N);
    for (i = 0; i < N; i++) {
      other[i] = group[i] == 1 ? 1 : 0;
    }
    bart_table_add_numbers(reordered, "x2", x2);
    bart_table_add_numbers(reordered, "x1", x1);
    bart_table_add_numbers(reordered, "x3", x1);
    CHECK(bart_predict(model, reordered, 1, mean_again) == BART_INVALID && strstr(bart_last_error(), "no column \"group\"") != NULL);
    bart_table_add_factor(reordered, "group", other, two, 2);
    CHECK(bart_predict(model, reordered, 1, mean_again) == BART_OK);
    for (i = 0; i < N; i++) {
      CHECK(group[i] == 0 || mean_again[i] == mean[i]);
    }
    bart_table_free(reordered);
  }

  /* many models */
  {
    const double k[2] = {2, 5};
    const int32_t trees[2] = {5, 20}, column = 1, noise = 2;
    const bart_grid grid = {2, k, NULL, NULL, NULL, trees};
    double p = -1, fit, inclusion[5], null[19];
    int32_t chosen[15];
    CHECK(bart_cross_validate(table, y, &options, &grid, NULL, 4, 2, NULL, NULL, out) == BART_OK);
    CHECK(fabs(out[0] - y[0]) < 2 && fabs(out[N] - y[0]) < 2 && out[0] != out[N]);
    CHECK(bart_permutation_test(table, y, &options, &column, 1, 19, 2, NULL, NULL, &fit, null, &p) == BART_OK && fabs(p - 1.0 / 20) < 1e-12 && fit > 0.9);
    CHECK(bart_permutation_test(table, y, &options, &noise, 1, 19, 2, NULL, NULL, &fit, null, &p) == BART_OK);
    for (i = 0; i < 19; i++) {
      CHECK(null[i] > 0.9); /* permuting a useless column changes little */
    }
    CHECK(bart_count_features(table, &options, &i) == BART_OK && i == 5);
    {
      /* the selection procedure, not the prior: with the sparse prior (the default since 2.3.0) the inclusion proportions follow the
         learned split probabilities instead of the uniform ones this check was written for */
      bart_options plain = options;
      plain.sparse = 0;
      CHECK(bart_select_variables(table, y, &plain, 2, 19, 10, 0.05, 2, NULL, NULL, inclusion, chosen) == BART_OK);
      CHECK(inclusion[0] > inclusion[1] && chosen[0] == 1);
    }
  }
  /* constraints are on columns of the table */
  {
    const int32_t starts[] = {0, 1, 3}, members[] = {1, 0, 2};
    int32_t pairs[25];
    options.num_interaction_groups = 2;
    options.interaction_group_starts = starts;
    options.interaction_columns = members;
    CHECK(bart_fit(table, y, &options, 2, NULL, NULL, &copy) == BART_OK);
    CHECK(bart_interaction_counts(copy, pairs) == BART_OK);
    CHECK(pairs[5] == 0 && pairs[10] == 0 && pairs[15] == 0 && pairs[20] == 0); /* x1 with each other feature */
    bart_free(copy);
    options.num_interaction_groups = 0;
  }

  /* any call can be interrupted, and works again afterwards */
  calls = 0;
  bart_set_interrupt(stop_at_once, &calls);
  CHECK(bart_predict(model, table, 2, mean) == BART_INTERRUPTED && calls == 1);
  CHECK(bart_credible_intervals(model, table, 0.9, 1, interval) == BART_INTERRUPTED);
  CHECK(bart_fit(table, y, &options, 2, NULL, NULL, &copy) == BART_INTERRUPTED && copy == NULL);
  bart_set_interrupt(NULL, NULL);
  CHECK(bart_predict(model, table, 2, mean) == BART_OK);

  /* the same with a flag */
  {
    bart_stop* stop = bart_stop_new();
    CHECK(stop != NULL);
    bart_set_stop(stop);
    CHECK(bart_predict(model, table, 2, mean) == BART_OK);
    bart_stop_request(stop);
    CHECK(bart_predict(model, table, 2, mean) == BART_INTERRUPTED);
    CHECK(bart_fit(table, y, &options, 2, NULL, NULL, &copy) == BART_INTERRUPTED && copy == NULL);
    bart_stop_reset(stop);
    CHECK(bart_predict(model, table, 2, mean) == BART_OK);
    bart_set_stop(NULL);
    bart_stop_free(stop);
  }

  /* classification, with missing values */
  options.classification = 1;
  x1[0] = x2[1] = NAN;
  group[2] = -1;
  bart_table_free(table);
  table = make_table();
  CHECK(bart_fit(table, y_class, &options, 2, NULL, NULL, &copy) == BART_INVALID && strstr(bart_last_error(), "use_missing_data") != NULL);
  options.use_missing_data = 1;
  options.missing_indicators = 1;
  CHECK(bart_fit(table, y_class, &options, 2, NULL, NULL, &copy) == BART_OK);
  CHECK(bart_is_classification(copy) && bart_num_features(copy) == 10);
  CHECK(bart_predict(copy, table, 2, mean) == BART_OK);
  for (i = 0; i < N; i++) {
    CHECK(mean[i] > 0 && mean[i] < 1);
  }
  CHECK(bart_sigsqs(copy, sigsqs) == BART_INVALID);

  /* the labels of the classes: none after a fit of 0/1 codes, whose file has none; then those given, which the file keeps */
  {
    const char *const labels[] = {"yes", "no"}, *const swapped[] = {"no", "yes"}, *const same[] = {"a", "a"}, *const one[] = {"a", NULL};
    const char* const damaged[] = {"\xff", "a"};
    size_t plain = 0, plain_v2 = 0, labelled = 0, version_2 = 0, version_1 = 0, version_1_plain = 0;
    unsigned char *plain_bytes, *bytes;
    bart_model* loaded = NULL;
    int32_t kind = 0;
    CHECK(bart_num_labels(copy) == 0 && bart_label(copy, 0) == NULL && bart_num_labels(NULL) == 0 && bart_label(NULL, 0) == NULL);
    CHECK(bart_serialize(copy, NULL, &plain) == BART_OK && bart_serialize_version(copy, 2, NULL, &plain_v2) == BART_OK && plain == plain_v2);
    CHECK(bart_serialize_version(copy, 1, NULL, &version_1_plain) == BART_OK && bart_serialize_version(copy, 3, NULL, &plain_v2) == BART_INVALID);
    plain_bytes = (unsigned char*)malloc(plain);
    CHECK(bart_serialize(copy, plain_bytes, &plain) == BART_OK && plain_bytes[8] == 2);
    CHECK(bart_set_labels(copy, NULL) == BART_INVALID && bart_set_labels(NULL, labels) == BART_INVALID && bart_set_labels(copy, one) == BART_INVALID);
    CHECK(bart_set_labels(copy, same) == BART_INVALID && strstr(bart_last_error(), "same label") != NULL);
    CHECK(bart_set_labels(copy, damaged) == BART_INVALID && strstr(bart_last_error(), "UTF-8") != NULL && bart_num_labels(copy) == 0);
    CHECK(bart_set_labels(model, labels) == BART_INVALID && strstr(bart_last_error(), "regression") != NULL && bart_num_labels(model) == 0);
    CHECK(bart_set_labels(copy, labels) == BART_OK && bart_set_labels(copy, labels) == BART_OK);
    CHECK(bart_set_labels(copy, swapped) == BART_INVALID && strstr(bart_last_error(), "in the other order") != NULL);
    CHECK(bart_num_labels(copy) == 2 && strcmp(bart_label(copy, 0), "yes") == 0 && strcmp(bart_label(copy, 1), "no") == 0 && bart_label(copy, 2) == NULL);
    CHECK(bart_serialize(copy, NULL, &labelled) == BART_OK && labelled > plain);
    bytes = (unsigned char*)malloc(labelled);
    CHECK(bart_serialize(copy, bytes, &labelled) == BART_OK && bytes[8] == 3);
    CHECK(bart_kind_of(bytes, labelled, &kind) == BART_OK && kind == BART_KIND_CLASSIFICATION);
    CHECK(bart_deserialize(bytes, labelled, &loaded) == BART_OK && bart_num_labels(loaded) == 2 && strcmp(bart_label(loaded, 0), "yes") == 0);
    CHECK(bart_set_labels(loaded, swapped) == BART_INVALID && bart_set_labels(loaded, labels) == BART_OK);
    CHECK(bart_predict(copy, table, 1, mean) == BART_OK && bart_predict(loaded, table, 1, mean_again) == BART_OK && memcmp(mean, mean_again, sizeof mean) == 0);
    bart_free(loaded);
    CHECK(bart_deserialize(bytes, labelled - 1, &loaded) == BART_INVALID && loaded == NULL);
    /* versions 2 and 1 leave the labels out: the bytes of the model without them */
    CHECK(bart_serialize_version(copy, 2, NULL, &version_2) == BART_OK && version_2 == plain);
    CHECK(bart_serialize_version(copy, 2, bytes, &version_2) == BART_OK && memcmp(bytes, plain_bytes, plain) == 0);
    CHECK(bart_serialize_version(copy, 1, NULL, &version_1) == BART_OK && version_1 == version_1_plain);
    CHECK(bart_deserialize(plain_bytes, plain, &loaded) == BART_OK && bart_num_labels(loaded) == 0 && bart_set_labels(loaded, swapped) == BART_OK);
    bart_free(loaded);
    CHECK(bart_save(copy, "test_c_interface.bart") == BART_OK && bart_load("test_c_interface.bart", &loaded) == BART_OK && bart_num_labels(loaded) == 2);
    bart_free(loaded);
    remove("test_c_interface.bart");
    /* the summary names them */
    {
      size_t size = 0;
      char* text;
      CHECK(bart_summary(copy, NULL, NULL, 0.5, NULL, &size) == BART_OK);
      text = (char*)malloc(size);
      CHECK(bart_summary(copy, NULL, NULL, 0.5, text, &size) == BART_OK && strstr(text, "actual yes") != NULL && strstr(text, "predicted no") != NULL);
      free(text);
    }
    free(bytes);
    free(plain_bytes);
  }

  /* the prediction of a row with a missing level does not depend on the levels that the new data list */
  {
    const int32_t missing = -1;
    const char* only[] = {LEVELS[1]};
    const double value[] = {0.4};
    double expected = 0, got = 0;
    int32_t j, levels, factor = -1;
    int variant;
    CHECK(bart_num_columns(copy) > 1 && bart_column_name(copy, -1) == NULL && bart_column_level(copy, 0, 99) == NULL);
    for (j = 0; j < bart_num_columns(copy); j++) {
      if (strcmp(bart_column_name(copy, j), "group") == 0) {
        factor = j;
      } else {
        CHECK(bart_column_num_levels(copy, j) == 0);
      }
    }
    CHECK(bart_column_num_levels(copy, factor) == 3 && strcmp(bart_column_level(copy, factor, 1), LEVELS[1]) == 0);
    for (variant = 0; variant < 3; variant++) {
      bart_table* row = bart_table_new(1);
      for (j = 0; j < bart_num_columns(copy); j++) {
        if (j != factor) {
          CHECK(bart_table_add_numbers(row, bart_column_name(copy, j), value) == BART_OK);
        }
      }
      levels = variant == 0 ? 3 : variant == 1 ? 1 : 0;
      CHECK(bart_table_add_factor(row, "group", &missing, variant == 0 ? LEVELS : variant == 1 ? only : NULL, levels) == BART_OK);
      CHECK(bart_predict(copy, row, 1, variant == 0 ? &expected : &got) == BART_OK);
      CHECK(variant == 0 || got == expected);
      bart_table_free(row);
    }
  }
  bart_free(copy);

  /* what is wrong is an error, not a crash */
  CHECK(bart_fit(table, y, &options, 1, NULL, NULL, &copy) == BART_INVALID); /* not 0 or 1 */
  options.classification = 0;
  CHECK(bart_fit(table, y, &options, 1, stop, NULL, &copy) == BART_INTERRUPTED && copy == NULL);
  options.num_trees = 0;
  CHECK(bart_fit(table, y, &options, 1, NULL, NULL, &copy) == BART_INVALID && strstr(bart_last_error(), "num_trees") != NULL);
  options.num_trees = 10;
  /* a program compiled with a later version, whose options are longer, works with this library, and the other way round */
  {
    struct {
      bart_options known;
      double new_member;
    } longer;
    bart_options_default(&longer.known, sizeof longer);
    CHECK(longer.known.size == sizeof(bart_options) && longer.known.num_trees == 50 && longer.new_member == 0);
    longer.known.size = sizeof longer;
    longer.known.num_trees = 2;
    longer.known.use_missing_data = 1;
    CHECK(bart_fit(table, y, &longer.known, 1, NULL, NULL, &copy) == BART_OK && bart_num_trees(copy) == 2);
    bart_free(copy);
  }
  options.size = 3;
  CHECK(bart_fit(table, y, &options, 1, NULL, NULL, &copy) == BART_INVALID);
  CHECK(bart_fit(NULL, y, &options, 1, NULL, NULL, &copy) == BART_INVALID);
  CHECK(bart_predict(NULL, table, 1, mean) == BART_INVALID);
  bart_free(NULL);
  bart_table_free(NULL);
  bart_table_free(table);
  bart_free(model);
  printf(num_failed == 0 ? "all checks passed\n" : "%d checks failed\n", num_failed);
  return num_failed != 0;
}
