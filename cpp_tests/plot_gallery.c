/* Draws every figure of the C interface to PNG and JSON files in a directory, for looking at and for tests: plot_gallery <directory>.
 * Also prints the Shapiro-Wilk test of fixed numbers, to compare with R's shapiro.test(). */
#include "bart.h"

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define N 200
#define CHECK(call)                                                                       \
  do {                                                                                    \
    if ((call) != BART_OK) {                                                              \
      fprintf(stderr, "%s:%d: %s: %s\n", __FILE__, __LINE__, #call, bart_last_error());  \
      exit(1);                                                                            \
    }                                                                                     \
  } while (0)

static const char* dir;

static void save(bart_figure* f, const char* name, int width, int height) {
  char path[1024];
  size_t size = 0;
  unsigned char* png;
  char* json;
  FILE* file;
  CHECK(bart_figure_png(f, width, height, 1, NULL, &size));
  png = malloc(size);
  CHECK(bart_figure_png(f, width, height, 1, png, &size));
  snprintf(path, sizeof path, "%s/%s.png", dir, name);
  file = fopen(path, "wb");
  fwrite(png, 1, size, file);
  fclose(file);
  free(png);
  CHECK(bart_figure_json(f, NULL, &size));
  json = malloc(size);
  CHECK(bart_figure_json(f, json, &size));
  snprintf(path, sizeof path, "%s/%s.json", dir, name);
  file = fopen(path, "wb");
  fputs(json, file);
  fclose(file);
  free(json);
  bart_figure_free(f);
}

static double unif(unsigned* s) {
  *s = *s * 1103515245u + 12345u;
  return ((*s >> 8) & 0xFFFFFF) / 16777216.0;
}

/* The figures of a check of a model, under the names given; frees the results */
static void save_checks(bart_results* check, const char* const* names, int width, int height) {
  int32_t k;
  bart_figure* f;
  for (k = 0; k < bart_num_check_figures(check); k++) {
    CHECK(bart_plot_check(check, k, &f));
    save(f, names[k], width, height);
  }
  bart_results_free(check);
}

/* check_calibration(), check_posterior_predictive(), check_survival_predictions(), check_causal_assumptions(), check_systematic_error_regions() and check_extrapolation() */
static void checks_of_models(const bart_table* table, const bart_model* model, const bart_model* classifier, const double* x1, const double* x3, const double* y,
                             const bart_options* settings) {
  static double counts[N], time[N], treatment[N], shifted[N];
  static int32_t level[N], event[N];
  const char* const labels[] = {"low", "middle", "high"};
  const char* const calibration[] = {"check_calibration"};
  const char* const calibration_of_classes[] = {"check_calibration_classes"};
  const char* const calibration_of_levels[] = {"check_calibration_levels"};
  const char* const predictive[] = {"check_posterior_predictive"};
  const char* const survival[] = {"check_survival_brier", "check_survival_risk_groups"};
  const char* const causal[] = {"check_causal_overlap", "check_causal_balance", "check_causal_sensitivity"};
  const char* const regions[] = {"check_systematic_error_regions"};
  const char* const extrapolation[] = {"check_extrapolation"};
  unsigned s = 11;
  int i;
  bart_check_options c;
  bart_options fits;
  bart_wrapper* w;
  bart_extended* ordinal;
  bart_table* fresh;
  bart_results* r;
  for (i = 0; i < N; i++) {
    level[i] = y[i] < 5 ? 0 : y[i] < 8 ? 1 : 2;
    counts[i] = unif(&s) < 0.3 ? 0 : floor(4 * unif(&s) * (1 + x1[i]));
    time[i] = ceil(-20 * log(1 - unif(&s)) * (0.3 + x1[i]) + 1) / 10;
    event[i] = unif(&s) < 0.7;
    treatment[i] = unif(&s) < 0.25 + 0.5 * x3[i];
    shifted[i] = 1.6 * x1[i] - 0.3;
  }
  bart_check_options_default(&c, sizeof c);
  c.has_seed = 1;
  c.seed = 1;
  c.k_folds = 3;
  fits = *settings; /* those of the pictures of trees: one sample */
  fits.num_trees = 20;
  fits.num_burn_in = 100;
  fits.num_samples = 400;
  fits.alpha = 0.95;
  fits.beta = 2;
  CHECK(bart_check_calibration(BART_OF_MODEL, model, table, &c, 1, NULL, NULL, &r));
  save_checks(r, calibration, 700, 700);
  CHECK(bart_check_calibration(BART_OF_MODEL, classifier, table, &c, 1, NULL, NULL, &r));
  save_checks(r, calibration_of_classes, 700, 500);
  CHECK(bart_fit_ordinal(table, level, labels, 3, &fits, NULL, 1, NULL, NULL, &ordinal));
  CHECK(bart_check_calibration(BART_OF_EXTENDED, ordinal, table, &c, 1, NULL, NULL, &r));
  save_checks(r, calibration_of_levels, 700, 900);
  bart_extended_free(ordinal);
  CHECK(bart_check_systematic_error_regions(BART_OF_MODEL, model, table, &c, 1, NULL, NULL, &r));
  save_checks(r, regions, 700, 500);
  CHECK(bart_fit_count(table, counts, &fits, NULL, 1, NULL, NULL, &w));
  CHECK(bart_check_posterior_predictive(BART_OF_WRAPPER, w, table, &c, 1, NULL, NULL, &r));
  save_checks(r, predictive, 700, 1000);
  bart_wrapper_free(w);
  CHECK(bart_fit_events(table, time, event, &fits, NULL, 1, NULL, NULL, &w));
  CHECK(bart_check_survival_predictions(BART_OF_WRAPPER, w, table, &c, 1, NULL, NULL, &r));
  save_checks(r, survival, 700, 900);
  bart_wrapper_free(w);
  CHECK(bart_fit_causal(table, treatment, y, &fits, NULL, 1, NULL, NULL, &w));
  CHECK(bart_check_causal_assumptions(BART_OF_WRAPPER, w, table, &c, 1, NULL, NULL, &r));
  save_checks(r, causal, 700, 500);
  bart_wrapper_free(w);
  fresh = bart_table_new(N);
  CHECK(bart_table_add_numbers(fresh, "x1", shifted));
  CHECK(bart_table_add_numbers(fresh, "x2", x1));
  CHECK(bart_table_add_numbers(fresh, "x3", x3));
  for (i = 0; i < N; i++) {
    event[i] = i % 3;
  }
  {
    const char* const groups[] = {"a", "b", "c"};
    CHECK(bart_table_add_factor(fresh, "group", event, groups, 3));
  }
  c.new_data = fresh;
  CHECK(bart_check_extrapolation(BART_OF_MODEL, model, table, &c, 1, &r));
  save_checks(r, extrapolation, 700, 500);
  bart_table_free(fresh);
}

int main(int argc, char** argv) {
  static double x1[N], x2[N], x3[N], y[N], yc[N], mean[N], ends[2 * N], residual[N];
  int32_t group[N];
  const char* levels[] = {"a", "b", "c"};
  unsigned s = 7;
  int i, j, p;
  bart_table* table;
  bart_options o;
  bart_model *model, *classifier;
  bart_figure* f;
  bart_build* build;
  bart_results* progress;
  if (argc != 2) {
    fprintf(stderr, "usage: plot_gallery <directory>\n");
    return 2;
  }
  dir = argv[1];

  /* the Shapiro-Wilk test */
  {
    double v[50], w, pv;
    for (i = 0; i < 50; i++) {
      v[i] = pow(i + 1, 1.5) / 10;
    }
    CHECK(bart_shapiro_wilk(v, 50, &w, &pv));
    printf("shapiro_wilk((1:50)^1.5 / 10): W = %.10f, p = %.10g\n", w, pv);
    CHECK(bart_shapiro_wilk(v, 8, &w, &pv));
    printf("shapiro_wilk(((1:8)^1.5 / 10): W = %.10f, p = %.10g\n", w, pv);
    CHECK(bart_shapiro_wilk(v, 3, &w, &pv));
    printf("shapiro_wilk(((1:3)^1.5 / 10): W = %.10f, p = %.10g\n", w, pv);
  }

  for (i = 0; i < N; i++) {
    x1[i] = unif(&s);
    x2[i] = unif(&s);
    x3[i] = unif(&s);
    group[i] = (int32_t)(unif(&s) * 3);
    y[i] = 10 * sin(3.14159 * x1[i] * x2[i]) + 5 * x3[i] + 2 * (group[i] == 1) + (unif(&s) - 0.5) * 2;
    yc[i] = y[i] > 7;
  }
  table = bart_table_new(N);
  CHECK(bart_table_add_numbers(table, "x1", x1));
  CHECK(bart_table_add_numbers(table, "x2", x2));
  CHECK(bart_table_add_numbers(table, "x3", x3));
  CHECK(bart_table_add_factor(table, "group", group, levels, 3));
  bart_options_default(&o, sizeof o);
  o.num_trees = 20;
  o.num_burn_in = 100;
  o.num_samples = 400;
  o.num_chains = 2;
  o.has_seed = 1;
  o.seed = 1;
  CHECK(bart_fit(table, y, &o, 1, NULL, NULL, &model));
  CHECK(bart_predict(model, table, 1, mean));
  for (i = 0; i < N; i++) {
    residual[i] = y[i] - mean[i];
  }
  p = bart_num_features(model);

  CHECK(bart_plot_residuals_qq(residual, N, &f));
  save(f, "residuals_qq", 700, 500);
  CHECK(bart_plot_residuals_vs(mean, residual, N, 1, &f));
  save(f, "residuals_vs_fitted", 700, 500);
  CHECK(bart_plot_sigsqs(model, &f));
  save(f, "sigsqs", 800, 550);
  CHECK(bart_plot_acceptance(model, &f));
  save(f, "acceptance", 800, 550);
  CHECK(bart_fit_start(table, y, &o, 1, &build));
  CHECK(bart_build_wait(build, -1, NULL));
  CHECK(bart_build_progress_draws(build, &progress));
  CHECK(bart_plot_build(progress, &f));
  bart_results_free(progress);
  bart_build_free(build);
  save(f, "watch", 800, 550);
  CHECK(bart_plot_tree_num_nodes(model, &f));
  save(f, "tree_num_nodes", 800, 550);
  CHECK(bart_plot_tree_depths(model, &f));
  save(f, "tree_depths", 800, 550);
  CHECK(bart_plot_y_vs_yhat(y, mean, NULL, NULL, N, 0, 0.95, 1, &f));
  save(f, "y_vs_yhat", 600, 600);
  CHECK(bart_credible_intervals(model, table, 0.95, 1, ends));
  CHECK(bart_plot_y_vs_yhat(y, mean, ends, ends + N, N, 1, 0.95, 1, &f));
  save(f, "y_vs_yhat_credible", 700, 600);
  CHECK(bart_prediction_intervals(model, table, 0.95, 0, 1, ends));
  CHECK(bart_plot_y_vs_yhat(y, mean, ends, ends + N, N, 2, 0.95, 1, &f));
  save(f, "y_vs_yhat_prediction", 700, 600);
  CHECK(bart_plot_sigsq_histogram(model, 0.95, 0, &f));
  save(f, "sigsq_histogram", 700, 500);
  {
    double inclusion[5 * 16], m[16], sd[16], im[16 * 16], isd[16 * 16];
    const char* names[16];
    int r;
    for (j = 0; j < p; j++) {
      names[j] = bart_feature_name(model, j);
    }
    CHECK(bart_replicate_inclusion(table, y, &o, 5, 0, 1, NULL, NULL, inclusion));
    for (j = 0; j < p; j++) {
      double sum = 0, ss = 0;
      for (r = 0; r < 5; r++) {
        sum += inclusion[r + 5 * j];
      }
      m[j] = sum / 5;
      for (r = 0; r < 5; r++) {
        ss += (inclusion[r + 5 * j] - m[j]) * (inclusion[r + 5 * j] - m[j]);
      }
      sd[j] = sqrt(ss / 4);
    }
    CHECK(bart_plot_var_importance(names, m, sd, p, 5, 50, &f));
    save(f, "var_importance", 700, 500);
    CHECK(bart_replicate_interactions(table, y, &o, 5, 1, NULL, NULL, im, isd));
    CHECK(bart_plot_interactions(names, im, isd, p, 5, 50, &f));
    save(f, "interactions", 800, 550);
  }
  {
    double values[9], *averages = malloc(sizeof(double) * 9 * bart_num_samples(model));
    for (j = 0; j < 9; j++) {
      values[j] = 0.1 * (j + 1);
    }
    CHECK(bart_partial_dependence(model, table, 0, values, 9, 1, averages));
    CHECK(bart_plot_partial_dependence(values, 9, averages, bart_num_samples(model), 0.95, "x1", 0, &f));
    save(f, "partial_dependence", 700, 500);
    free(averages);
  }
  {
    const int32_t trees[] = {1, 5, 10, 20, 40};
    double rmses[3 * 5];
    o.num_samples = 200;
    CHECK(bart_rmse_by_num_trees(table, y, &o, trees, 5, 3, 0, 0.3, 1, NULL, NULL, rmses));
    CHECK(bart_plot_rmse_by_num_trees(trees, 5, rmses, 3, 0, &f));
    save(f, "rmse_by_num_trees", 700, 500);
  }
  {
    double fit, null[30], pv;
    const int32_t columns[] = {2};
    CHECK(bart_permutation_test(table, y, &o, columns, 1, 30, 1, NULL, NULL, &fit, null, &pv));
    CHECK(bart_plot_permutation_test(fit, null, 30, pv, 0, N, "bartMachine test for importance of covariate(s): x3", &f));
    save(f, "permutation_test", 700, 500);
  }
  {
    double inclusion[16], local[16], global_max, global_se[16];
    int32_t chosen[48];
    const char* names[16];
    size_t size = 0;
    char* all;
    int32_t count;
    CHECK(bart_count_features(table, &o, &count));
    CHECK(bart_feature_names_of(table, &o, NULL, &size));
    all = malloc(size);
    CHECK(bart_feature_names_of(table, &o, all, &size));
    for (j = 0, i = 0; j < count; j++) {
      names[j] = all + i;
      i += (int)strlen(all + i) + 1;
    }
    CHECK(bart_select_variables_with_cutoffs(table, y, &o, 3, 19, 20, 0.05, 1, NULL, NULL, inclusion, chosen, local, &global_max, global_se));
    CHECK(bart_plot_variable_selection(names, count, inclusion, chosen, local, global_max, global_se, 50, &f));
    save(f, "variable_selection", 700, 800);
    free(all);
  }
  o.classification = 1;
  o.num_samples = 400;
  CHECK(bart_fit(table, yc, &o, 1, NULL, NULL, &classifier));
  CHECK(bart_plot_acceptance(classifier, &f));
  save(f, "acceptance_classification", 800, 550);
  CHECK(bart_plot_sigsqs(classifier, &f) == BART_INVALID ? BART_OK : BART_FAILED);
  { /* the trees of samples: stumps and small ones, deep ones, and more than fit side by side */
    const struct {
      const char* name;
      int trees, samples;
      double alpha, beta;
    } kinds[] = {{"trees_few", 3, 4, 0.95, 2}, {"trees_deep", 2, 1, 0.99, 0.1}, {"trees_many", 150, 1, 0.95, 2}};
    o.classification = 0;
    o.num_burn_in = 100;
    o.num_chains = 1;
    for (i = 0; i < 3; i++) {
      bart_model* m;
      size_t size;
      char* json;
      char path[1024];
      unsigned char* png;
      FILE* file;
      o.num_trees = kinds[i].trees;
      o.num_samples = kinds[i].samples;
      o.alpha = kinds[i].alpha;
      o.beta = kinds[i].beta;
      CHECK(bart_fit(table, y, &o, 1, NULL, NULL, &m));
      if (i == 0) {
        CHECK(bart_print_tree_illustrations(m, dir, NULL, NULL));
        CHECK(bart_print_tree_illustrations(m, "no/such/directory", NULL, NULL) == BART_FAILED ? BART_OK : BART_FAILED);
      }
      CHECK(bart_tree_layout_json(m, 0, NULL, &size));
      json = malloc(size);
      CHECK(bart_tree_layout_json(m, 0, json, &size));
      free(json);
      CHECK(bart_tree_illustration(m, 0, NULL, &size));
      png = malloc(size);
      CHECK(bart_tree_illustration(m, 0, png, &size));
      snprintf(path, sizeof path, "%s/%s.png", dir, kinds[i].name);
      file = fopen(path, "wb");
      fwrite(png, 1, size, file);
      fclose(file);
      free(png);
      CHECK(bart_tree_illustration(m, kinds[i].samples, NULL, &size) == BART_INVALID ? BART_OK : BART_FAILED);
      bart_free(m);
    }
  }
  checks_of_models(table, model, classifier, x1, x3, y, &o);
  printf("figures written to %s\n", dir);
  bart_free(classifier);
  bart_free(model);
  bart_table_free(table);
  return 0;
}
