#include "bart_core.h"

#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <cstdio>

#include <Rcpp.h>

// The thin layer between R and the engine: it converts types and nothing else. No function here calls R inside a parallel
// region: run_jobs (bart_jobs.cpp) looks for an interrupt and prints between its slices of work.

namespace {

std::vector<double> to_vector(const Rcpp::NumericVector& x) { return std::vector<double>(x.begin(), x.end()); }

std::shared_ptr<const bart::Predictors> predictors(const Rcpp::NumericMatrix& x) {
  return std::make_shared<const bart::Predictors>(std::vector<double>(x.begin(), x.end()), x.nrow(), x.ncol());
}

// A setting that may be absent or NULL
Rcpp::RObject optional_setting(const Rcpp::List& s, const char* name) {
  return s.containsElementNamed(name) ? Rcpp::RObject(s[name]) : Rcpp::RObject(R_NilValue);
}

bart::ModelSpec model_spec(const Rcpp::List& s) {
  bart::ModelSpec spec;
  bart::Settings& b = spec.settings;
  b.classification = Rcpp::as<bool>(s["classification"]);
  b.num_trees = Rcpp::as<int>(s["num_trees"]);
  b.num_burn_in = Rcpp::as<int>(s["num_burn_in"]);
  b.thin = Rcpp::as<int>(s["thin"]);
  b.num_cuts = Rcpp::as<int>(s["num_cuts"]);
  b.alpha = Rcpp::as<double>(s["alpha"]);
  b.beta = Rcpp::as<double>(s["beta"]);
  b.k = Rcpp::as<double>(s["k"]);
  b.nu = Rcpp::as<double>(s["nu"]);
  b.chisq_quantile = Rcpp::as<double>(s["chisq_quantile"]);
  b.sample_var_y = Rcpp::as<double>(s["sample_var_y"]);
  b.prob_grow = Rcpp::as<double>(s["prob_grow"]);
  b.prob_prune = Rcpp::as<double>(s["prob_prune"]);
  const Rcpp::RObject change_any_node = optional_setting(s, "change_any_node");
  b.change_any_node = !change_any_node.isNULL() && Rcpp::as<bool>(change_any_node);
  b.dispersed_starts = Rcpp::as<bool>(s["dispersed_starts"]);
  b.cache_splits = Rcpp::as<bool>(s["mem_cache_for_speed"]);
  const Rcpp::RObject prior = optional_setting(s, "cov_split_prior");
  if (!prior.isNULL()) {
    b.cov_split_prior = Rcpp::as<std::vector<double>>(prior);
  }
  const Rcpp::RObject groups = optional_setting(s, "interaction_groups");
  if (!groups.isNULL()) {
    b.interaction_groups = Rcpp::as<std::vector<std::vector<int>>>(groups);
  }
  spec.num_chains = Rcpp::as<int>(s["num_chains"]);
  spec.num_samples = Rcpp::as<int>(s["num_samples"]);
  const Rcpp::RObject seed = optional_setting(s, "seed");
  if (!seed.isNULL()) {
    spec.has_seed = true;
    spec.seed = Rcpp::as<int>(seed);
  }
  return spec;
}

// The forest of a model, read where R holds it
struct RForest {
  explicit RForest(const Rcpp::List& f)
      : tree_start(f["tree_start"]), split_attribute(f["split_attribute"]), left_child(f["left_child"]), value(f["value"]),
        missing_right(f["missing_right"]), num_trees(Rcpp::as<int>(f["num_trees"])), p(Rcpp::as<int>(f["p"])) {
    const R_xlen_t num_nodes = split_attribute.size();
    if (tree_start.size() < 1 || left_child.size() != num_nodes || value.size() != num_nodes ||
        missing_right.size() != num_nodes || num_trees < 1) {
      Rcpp::stop("the trees of this model are damaged");
    }
    view().validate(num_nodes, tree_start.size());
  }
  bart::ForestView view() const {
    return {static_cast<int>((tree_start.size() - 1) / num_trees), num_trees, p, tree_start.begin(),
            split_attribute.begin(), value.begin(), left_child.begin(), missing_right.begin()};
  }
  Rcpp::IntegerVector tree_start, split_attribute, left_child;
  Rcpp::NumericVector value;
  Rcpp::RawVector missing_right;
  int num_trees, p;
};

bart::ResponseScale response_scale(const Rcpp::List& f) {
  bart::ResponseScale scale;
  scale.classification = Rcpp::as<bool>(f["classification"]);
  scale.y_min = Rcpp::as<double>(f["y_min"]);
  scale.y_max = Rcpp::as<double>(f["y_max"]);
  return scale;
}

void check_columns(const RForest& forest, const Rcpp::NumericMatrix& x) {
  if (x.ncol() != forest.p) {
    Rcpp::stop("the data have %d columns but the model was built on %d", x.ncol(), forest.p);
  }
}

bart::PermutationData permutation_data(const Rcpp::NumericMatrix& x, const Rcpp::NumericVector& y, bool ols_for_permuted,
                                       bool impute_for_ols) {
  bart::PermutationData data;
  data.x = predictors(x);
  data.y = to_vector(y);
  data.ols_for_permuted = ols_for_permuted;
  data.impute_for_ols = impute_for_ols;
  return data;
}

void check_interrupt() { Rcpp::checkUserInterrupt(); }

}  // namespace

// [[Rcpp::export]]
Rcpp::List bart_build_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, int num_cores,
                          bool in_sample, bool verbose) {
  const bart::ModelSpec spec = model_spec(settings);
  std::vector<int> reported(spec.num_chains, 0);
  const auto between_slices = [&](const std::vector<int>& progress) {
    Rcpp::checkUserInterrupt();
    if (!verbose) {
      return;
    }
    for (int c = 0; c < spec.num_chains; c++) {
      while (progress[c] >= reported[c] + 100) {
        reported[c] += 100;
        Rcpp::Rcout << "Iteration " << reported[c] << "/" << spec.num_iterations();
        if (spec.num_chains > 1) {
          Rcpp::Rcout << "  chain: " << c + 1;
        }
        Rcpp::Rcout << "\n";
      }
    }
  };
  const bart::ModelResult r = bart::build_model(spec, predictors(x), to_vector(y), in_sample, num_cores, between_slices);

  Rcpp::RawVector missing_right(r.forest.missing_right.begin(), r.forest.missing_right.end());
  Rcpp::NumericMatrix sigsqs(spec.num_iterations() + 1, spec.num_chains, r.sigsqs.begin());
  Rcpp::IntegerMatrix num_leaves(spec.num_iterations() + 1, spec.num_chains, r.num_leaves.begin());
  Rcpp::RawVector mh_record(r.mh_record.begin(), r.mh_record.end());
  mh_record.attr("dim") = Rcpp::IntegerVector::create(spec.num_iterations() + 1, spec.settings.num_trees, spec.num_chains);
  return Rcpp::List::create(
      Rcpp::Named("forest") = Rcpp::List::create(
          Rcpp::Named("num_trees") = spec.settings.num_trees, Rcpp::Named("p") = x.ncol(),
          Rcpp::Named("classification") = spec.settings.classification, Rcpp::Named("y_min") = r.scale.y_min,
          Rcpp::Named("y_max") = r.scale.y_max, Rcpp::Named("tree_start") = r.forest.tree_start,
          Rcpp::Named("split_attribute") = r.forest.split_attribute, Rcpp::Named("value") = r.forest.value,
          Rcpp::Named("left_child") = r.forest.left_child, Rcpp::Named("missing_right") = missing_right,
          Rcpp::Named("leaf_y_avg") = r.forest.leaf_y_avg),
      Rcpp::Named("sigsqs") = sigsqs, Rcpp::Named("kept_sigsqs") = r.kept_sigsqs, Rcpp::Named("num_leaves") = num_leaves,
      Rcpp::Named("mh_record") = mh_record,
      Rcpp::Named("in_sample_mean") = r.in_sample_mean);
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_posterior_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  Rcpp::NumericMatrix draws(Rcpp::no_init(x.nrow(), f.view().num_samples));
  bart::predict(f.view(), response_scale(forest), x.begin(), x.nrow(), num_cores, draws.begin(), nullptr);
  return draws;
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_posterior_mean_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  Rcpp::NumericVector mean(x.nrow());
  bart::predict(f.view(), response_scale(forest), x.begin(), x.nrow(), num_cores, nullptr, mean.begin());
  return mean;
}

// The mean of every row, adding its draws in order (as bart_posterior_mean_cpp does, so that the two agree exactly)
// [[Rcpp::export]]
Rcpp::NumericVector bart_draws_mean_cpp(Rcpp::NumericMatrix draws) {
  Rcpp::NumericVector mean(draws.nrow());
  for (int g = 0; g < draws.ncol(); g++) {
    const double* col = &draws(0, g);
    for (int i = 0; i < draws.nrow(); i++) {
      mean[i] += col[i];
    }
  }
  for (double& v : mean) {
    v /= draws.ncol();
  }
  return mean;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_credible_intervals_cpp(Rcpp::NumericMatrix draws, double coverage, int num_cores) {
  const int n = draws.nrow(), num_draws = draws.ncol();
  Rcpp::NumericMatrix intervals(n, 2);
  const double* d = draws.begin();
  double* out = intervals.begin();
  const double lower = (1 - coverage) / 2;
  const int rows_per_block = 64;
  bart::parallel_blocks((n + rows_per_block - 1) / rows_per_block, num_cores, [&]() {
    std::vector<double> row(num_draws);
    return [=](int b) mutable {
      for (int i = b * rows_per_block; i < std::min(n, (b + 1) * rows_per_block); i++) {
        for (int g = 0; g < num_draws; g++) {
          row[g] = d[static_cast<std::size_t>(g) * n + i];
        }
        out[i] = bart::quantile_type7(row, lower);
        out[static_cast<std::size_t>(n) + i] = bart::quantile_type7(row, 1 - lower);
      }
    };
  });
  return intervals;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_prediction_intervals_cpp(Rcpp::NumericMatrix draws, Rcpp::NumericVector sigsqs, double coverage,
                                                  int num_samples, Rcpp::RObject seed, int num_cores) {
  const int n = draws.nrow(), num_draws = draws.ncol();
  if (sigsqs.size() != num_draws) {
    Rcpp::stop("there must be one sigma^2 draw per posterior draw");
  }
  Rcpp::NumericMatrix intervals(n, 2);
  const double* d = draws.begin();
  const double* sigsq = sigsqs.begin();
  double* out = intervals.begin();
  const double lower = (1 - coverage) / 2;
  // every block of rows has its own stream, so the intervals do not depend on the number of threads; the streams lie
  // past those of the model's chains, which start from the same seed
  const int rows_per_block = 64, num_blocks = (n + rows_per_block - 1) / rows_per_block;
  bart::Rng next(seed.isNULL() ? bart::fresh_seed() : Rcpp::as<int>(seed));
  next.long_jump();
  std::vector<bart::Rng> streams;
  for (int b = 0; b < num_blocks; b++) {
    streams.push_back(next);
    next.jump();
  }
  bart::parallel_blocks(num_blocks, num_cores, [&]() {
    std::vector<double> y(num_samples);
    return [=, &streams](int b) mutable {
      bart::Rng& rng = streams[b];
      for (int i = b * rows_per_block; i < std::min(n, (b + 1) * rows_per_block); i++) {
        for (double& v : y) {
          const int g = static_cast<int>(rng.uniform() * num_draws);
          v = rng.normal(d[static_cast<std::size_t>(g) * n + i], sigsq[g]);
        }
        out[i] = bart::quantile_type7(y, lower);
        out[static_cast<std::size_t>(n) + i] = bart::quantile_type7(y, 1 - lower);
      }
    };
  });
  return intervals;
}

// [[Rcpp::export]]
Rcpp::IntegerMatrix bart_count_splits_cpp(Rcpp::List forest, bool count_trees) {
  const RForest f(forest);
  Rcpp::IntegerMatrix counts(f.view().num_samples, f.p);
  bart::count_splits(f.view(), count_trees, counts.begin());
  return counts;
}

// [[Rcpp::export]]
Rcpp::IntegerMatrix bart_count_interactions_cpp(Rcpp::List forest) {
  const RForest f(forest);
  Rcpp::IntegerMatrix counts(f.p, f.p);
  bart::count_interactions(f.view(), counts.begin());
  return counts;
}

// [[Rcpp::export]]
Rcpp::List bart_tree_shapes_cpp(Rcpp::List forest) {
  const RForest f(forest);
  Rcpp::IntegerMatrix depths(f.view().num_samples, f.num_trees), num_nodes(f.view().num_samples, f.num_trees);
  bart::tree_shapes(f.view(), depths.begin(), num_nodes.begin());
  return Rcpp::List::create(Rcpp::Named("depths") = depths, Rcpp::Named("num_nodes") = num_nodes);
}

// The leaf (0-based position counted from the root) that every row of x reaches in the trees of kept sample g (0-based)
// [[Rcpp::export]]
Rcpp::IntegerMatrix bart_find_leaves_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int g) {
  const RForest f(forest);
  check_columns(f, x);
  if (g < 0 || g >= f.view().num_samples) {
    Rcpp::stop("there is no such sample");
  }
  Rcpp::IntegerMatrix leaves(x.nrow(), f.num_trees);
  for (int m = 0; m < f.num_trees; m++) {
    bart::find_leaves(f.view(), g * f.num_trees + m, x.begin(), x.nrow(), &leaves(0, m));
  }
  return leaves;
}

// For each row of x_star, kept sample, tree and training record: are the two in the same leaf?
// [[Rcpp::export]]
Rcpp::LogicalVector bart_same_leaf_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, Rcpp::NumericMatrix x_star) {
  const RForest f(forest);
  check_columns(f, x);
  check_columns(f, x_star);
  const bart::ForestView view = f.view();
  const R_xlen_t n = x.nrow(), n_star = x_star.nrow(), G = view.num_samples, M = view.num_trees;
  Rcpp::LogicalVector same(Rcpp::no_init(n_star * G * M * n));
  std::vector<int> leaf(n), leaf_star(n_star);
  for (R_xlen_t g = 0; g < G; g++) {
    Rcpp::checkUserInterrupt();
    for (R_xlen_t m = 0; m < M; m++) {
      const int k = static_cast<int>(g * M + m);
      bart::find_leaves(view, k, x.begin(), static_cast<int>(n), leaf.data());
      bart::find_leaves(view, k, x_star.begin(), static_cast<int>(n_star), leaf_star.data());
      for (R_xlen_t i = 0; i < n; i++) {
        for (R_xlen_t s = 0; s < n_star; s++) {
          same[s + n_star * (g + G * (m + M * i))] = leaf[i] == leaf_star[s];
        }
      }
    }
  }
  same.attr("dim") = Rcpp::IntegerVector::create(n_star, G, M, n);
  return same;
}

// n_star x n: the average over the samples of the sum over the trees of 1 / (num_trees * the training records in the leaf)
// for the training records in the leaf of the row of x_star
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_projection_weights_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, Rcpp::NumericMatrix x_star) {
  const RForest f(forest);
  check_columns(f, x);
  check_columns(f, x_star);
  const bart::ForestView view = f.view();
  const int n = x.nrow(), n_star = x_star.nrow();
  Rcpp::NumericMatrix weights(n_star, n);
  std::vector<int> leaf(n), leaf_star(n_star), size;
  std::vector<std::vector<int>> rows_star;
  for (int k = 0; k < view.num_total_trees(); k++) {
    if (k % 1000 == 0) {
      Rcpp::checkUserInterrupt();
    }
    const int num_nodes = view.tree_start[k + 1] - view.tree_start[k];
    bart::find_leaves(view, k, x.begin(), n, leaf.data());
    bart::find_leaves(view, k, x_star.begin(), n_star, leaf_star.data());
    size.assign(num_nodes, 0);
    for (int l : leaf) {
      size[l]++;
    }
    rows_star.resize(std::max<std::size_t>(rows_star.size(), num_nodes));
    for (std::vector<int>& rows : rows_star) {
      rows.clear();
    }
    for (int s = 0; s < n_star; s++) {
      rows_star[leaf_star[s]].push_back(s);
    }
    for (int i = 0; i < n; i++) {
      const double w = 1 / (static_cast<double>(size[leaf[i]]) * view.num_trees);
      double* col = &weights(0, i);
      for (int s : rows_star[leaf[i]]) {
        col[s] += w;
      }
    }
  }
  for (double& w : weights) {
    w *= 1 / static_cast<double>(view.num_samples);
  }
  return weights;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_permuted_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings,
                                                int num_for_average, int num_permuted, bool count_trees,
                                                bool ols_for_permuted, bool impute_for_ols, int num_cores) {
  const std::vector<double> props = bart::permuted_inclusion_proportions(
      model_spec(settings), permutation_data(x, y, ols_for_permuted, impute_for_ols), num_for_average, num_permuted,
      count_trees, num_cores, check_interrupt);
  return Rcpp::NumericMatrix(num_permuted + 1, x.ncol(), props.begin());
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_permuted_rsq_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings,
                                          std::vector<int> predictors_to_permute, int num_permuted, bool ols_for_permuted,
                                          bool impute_for_ols, int num_cores) {
  for (int j : predictors_to_permute) {
    if (j < 0 || j >= x.ncol()) {
      Rcpp::stop("there is no such predictor to permute");
    }
  }
  return Rcpp::wrap(bart::permuted_pseudo_rsq(model_spec(settings),
                                              permutation_data(x, y, ols_for_permuted, impute_for_ols),
                                              predictors_to_permute, num_permuted, num_cores, check_interrupt));
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_cross_validate_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings,
                                            std::vector<int> fold, int num_folds, std::vector<double> fold_sample_var_y,
                                            int num_cores) {
  return Rcpp::wrap(bart::cross_validate(model_spec(settings), permutation_data(x, y, false, false), fold, num_folds,
                                         fold_sample_var_y, num_cores, check_interrupt));
}

// [[Rcpp::export]]
double bart_ols_residual_variance_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, bool impute) {
  return bart::ols_residual_variance(*predictors(x), to_vector(y), impute);
}

// An identifier for a fit, different in every call on every machine
// [[Rcpp::export]]
std::string bart_fresh_id_cpp() {
  char id[17];
  std::snprintf(id, sizeof id, "%08x%08x", static_cast<unsigned>(bart::fresh_seed()), static_cast<unsigned>(bart::fresh_seed()));
  return id;
}

// The versions of the engine's inner loops that this processor can run, the one in use first; use: switch to that one
// [[Rcpp::export]]
std::vector<std::string> bart_kernels_cpp(std::string use) {
  if (!use.empty() && !bart::use_kernels(use)) {
    Rcpp::stop("this processor cannot run the kernels \"" + use + "\"");
  }
  std::vector<std::string> names = bart::kernel_names();
  std::stable_partition(names.begin(), names.end(), [](const std::string& name) { return name == bart::kernels().name; });
  return names;
}
