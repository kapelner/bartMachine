/* The convergence diagnostics through the C interface, against bindings/reference/{regression,classification} (make_convergence_reference.R):
 * the reference models fitted as R fits them and model.bart loaded give R's numbers (convergence_*_values.txt) and R's printed text
 * (convergence_*.txt), line for line. Also refusals. test_c_convergence <reference dir> */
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

static const char* root;

static char* read_file(const char* kind, const char* name, size_t* size) {
  char path[4096];
  snprintf(path, sizeof path, "%s/%s/%s", root, kind, name);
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

/* data.csv: x1, x2, group (blue, green, red), y; an empty field is missing */
#define ROWS 60
static double x1[ROWS], x2[ROWS], y[ROWS];
static int32_t group[ROWS];
static const char* LEVELS[] = {"blue", "green", "red"};

static double field(char** at) {
  char* p = *at;
  double v = NAN;
  if (*p != ',' && *p != '\n') {
    v = strtod(p, &p);
  }
  *at = p + 1;
  return v;
}

static bart_table* read_data(const char* kind) {
  size_t size;
  char* text = read_file(kind, "data.csv", &size);
  char* p = strchr(text, '\n') + 1;
  for (int i = 0; i < ROWS; i++) {
    x1[i] = field(&p);
    x2[i] = field(&p);
    group[i] = -1;
    for (int32_t l = 0; l < 3; l++) {
      if (strncmp(p, LEVELS[l], strlen(LEVELS[l])) == 0) {
        group[i] = l;
        p += strlen(LEVELS[l]);
      }
    }
    p++;
    y[i] = field(&p);
  }
  free(text);
  bart_table* t = bart_table_new(ROWS);
  CHECK(bart_table_add_numbers(t, "x1", x1) == BART_OK);
  CHECK(bart_table_add_numbers(t, "x2", x2) == BART_OK);
  CHECK(bart_table_add_factor(t, "group", group, LEVELS, 3) == BART_OK);
  return t;
}

/* every line of the values file is the result of that name, number for number, bit for bit */
static void same_values(const char* kind, const char* file, const bart_results* r) {
  size_t size;
  char* text = read_file(kind, file, &size);
  int lines = 0;
  for (char* p = text; *p != 0; lines++) {
    char* line_end = strchr(p, '\n');
    if (line_end == NULL) {
      break;
    }
    char* name_end = strchr(p, ' ');
    if (name_end == NULL || name_end > line_end) {
      name_end = line_end; /* no numbers */
    }
    *name_end = 0;
    const char* name = p;
    const int32_t i = bart_results_index(r, name);
    CHECK(i >= 0);
    p = name_end == line_end ? line_end : name_end + 1;
    int64_t count = 0, equal = 0;
    const double* v = i >= 0 ? bart_results_values(r, i) : NULL;
    const int64_t n = i >= 0 ? bart_results_length(r, i) : 0;
    while (p < line_end) {
      const double expected = strncmp(p, "nan", 3) == 0 ? NAN : strtod(p, NULL);
      p = strchr(p, ' ');
      p = p == NULL || p > line_end ? line_end : p + 1;
      if (count < n) {
        const double got = v[count];
        const int same = (isnan(expected) && isnan(got)) || expected == got;
        if (!same) {
          fprintf(stderr, "  %s[%lld]: R %.17g, C %.17g\n", name, (long long)count, expected, got);
        }
        equal += same;
      }
      count++;
    }
    if (count != n || equal != n) {
      fprintf(stderr, "%s/%s: %s: %lld numbers, %lld expected, %lld equal\n", kind, file, name,
              (long long)n, (long long)count, (long long)equal);
    }
    CHECK(count == n && equal == n);
    p = line_end + 1;
  }
  CHECK(lines == bart_results_count(r));
  free(text);
}

static void same_text(const char* kind, const char* file, const bart_results* r, int32_t max_rows_shown) {
  size_t size, expected_size;
  CHECK(bart_convergence_text(r, max_rows_shown, NULL, &size) == BART_OK);
  char* text = malloc(size);
  size_t small = size - 1;
  CHECK(bart_convergence_text(r, max_rows_shown, text, &small) == BART_INVALID);
  CHECK(bart_convergence_text(r, max_rows_shown, text, &size) == BART_OK);
  char* expected = read_file(kind, file, &expected_size);
  if (strcmp(text, expected) != 0) {
    fprintf(stderr, "%s/%s differs:\n--- C\n%s--- R\n%s", kind, file, text, expected);
  }
  CHECK(strcmp(text, expected) == 0 && size == expected_size + 1);
  free(expected);
  free(text);
}

static void reference(const char* kind, int32_t classification, int32_t seed) {
  bart_table* data = read_data(kind);
  bart_options o;
  bart_options_default(&o, sizeof o);
  o.num_trees = 10;
  o.num_burn_in = 50;
  o.num_samples = 100;
  o.num_chains = 2;
  o.has_seed = 1;
  o.seed = seed;
  o.classification = classification;
  o.use_missing_data = classification;
  o.missing_indicators = classification;
  bart_model* model = NULL;
  CHECK(bart_fit(data, y, &o, 3, NULL, NULL, &model) == BART_OK);
  bart_results* r = NULL;
  CHECK(bart_convergence_diagnostics(model, data, 50, NULL, 1.01, 0.1, 0.5, 1.96, 2, &r) == BART_OK);
  same_values(kind, "convergence_fit_values.txt", r);
  same_text(kind, "convergence_fit.txt", r, 10);
  bart_results_free(r);
  if (!classification) {
    const int32_t rows[] = {5, 1, 60, 22, 37};
    CHECK(bart_convergence_diagnostics(model, data, 5, rows, 1.05, 0.2, 0.4, 1, 1, &r) == BART_OK);
    same_values(kind, "convergence_rows_values.txt", r);
    same_text(kind, "convergence_rows.txt", r, 1);
    bart_results_free(r);
    /* 3 chains of 100 draws, thinned, from dispersed starts */
    bart_model* uneven = NULL;
    o.num_chains = 3;
    o.thin = 2;
    o.dispersed_starts = 1;
    CHECK(bart_fit(data, y, &o, 2, NULL, NULL, &uneven) == BART_OK);
    CHECK(bart_convergence_diagnostics(uneven, data, 7, NULL, 1.01, 0.1, 0.5, 1.96, 1, &r) == BART_OK);
    same_values(kind, "convergence_uneven_values.txt", r);
    same_text(kind, "convergence_uneven.txt", r, 10);
    bart_results_free(r);
    bart_free(uneven);
  }
  /* refusals */
  const int32_t bad_row[] = {61};
  CHECK(bart_convergence_diagnostics(model, data, 1, bad_row, 1.01, 0.1, 0.5, 1.96, 1, &r) == BART_INVALID && r == NULL);
  CHECK(bart_convergence_diagnostics(model, NULL, 50, NULL, 1.01, 0.1, 0.5, 1.96, 1, &r) == BART_INVALID);
  CHECK(bart_convergence_diagnostics(model, NULL, 0, NULL, 1.01, 0.6, 0.5, 1.96, 1, &r) == BART_INVALID);
  CHECK(bart_convergence_diagnostics(model, NULL, 0, NULL, 0.99, 0.1, 0.5, 1.96, 1, &r) == BART_INVALID);
  CHECK(bart_convergence_diagnostics(NULL, NULL, 0, NULL, 1.01, 0.1, 0.5, 1.96, 1, &r) == BART_INVALID);
  CHECK(bart_convergence_diagnostics(model, NULL, 0, NULL, 1.01, 0.1, 0.5, 1.96, 1, NULL) == BART_INVALID);
  size_t size = 0;
  CHECK(bart_convergence_text(NULL, 10, NULL, &size) == BART_INVALID);
  bart_free(model);

  /* model.bart loaded: the kept draws only */
  char path[4096];
  snprintf(path, sizeof path, "%s/%s/model.bart", root, kind);
  CHECK(bart_load(path, &model) == BART_OK);
  CHECK(bart_convergence_diagnostics(model, NULL, 0, NULL, 1.01, 0.1, 0.5, 1.96, 1, &r) == BART_OK);
  same_values(kind, "convergence_loaded_values.txt", r);
  same_text(kind, "convergence_loaded.txt", r, 10);
  bart_results_free(r);
  bart_free(model);
  bart_table_free(data);
}

int main(int argc, char** argv) {
  if (argc != 2) {
    fprintf(stderr, "usage: test_c_convergence <bindings/reference>\n");
    return 2;
  }
  root = argv[1];
  reference("regression", 0, 11);
  reference("classification", 1, 12);
  if (failures > 0) {
    fprintf(stderr, "%d failures\n", failures);
    return 1;
  }
  printf("all passed\n");
  return 0;
}
