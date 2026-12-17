#include "bart_core.h"

#include "bart_diagnostics.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_options.h"
#include "bart_parallel.h"
#include "bart_preprocess.h"
#include "bart_refits.h"
#include "bart_rng.h"
#include "bart_summaries.h"

#include <algorithm>
#include <cstdio>
#include <numeric>

#include <Rcpp.h>

// The thin layer between R and the engine: it converts types and nothing else. No function here calls R inside a parallel
// region: run_jobs (bart_jobs.cpp) looks for an interrupt and prints between its slices of work.

namespace {

std::vector<double> to_vector(const Rcpp::NumericVector& x) { return std::vector<double>(x.begin(), x.end()); }

std::shared_ptr<const bart::Predictors> predictors(const Rcpp::NumericMatrix& x, int num_cores) {
  return std::make_shared<const bart::Predictors>(std::vector<double>(x.begin(), x.end()), x.nrow(), x.ncol(), num_cores);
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
  const Rcpp::RObject num_warm_start = optional_setting(s, "num_warm_start");
  b.num_warm_start = num_warm_start.isNULL() ? 0 : Rcpp::as<int>(num_warm_start);
  const Rcpp::RObject sparse = optional_setting(s, "sparse");
  b.sparse = !sparse.isNULL() && Rcpp::as<bool>(sparse);
  const Rcpp::RObject sample_k = optional_setting(s, "sample_k");
  b.sample_k = !sample_k.isNULL() && Rcpp::as<bool>(sample_k);
  if (b.sample_k) {
    const Rcpp::RObject shape = optional_setting(s, "leaf_var_shape"), rate = optional_setting(s, "leaf_var_rate");  // for experiments, not set by R
    b.leaf_var_shape = shape.isNULL() ? b.leaf_var_shape : Rcpp::as<double>(shape);
    b.leaf_var_rate = rate.isNULL() ? b.leaf_var_rate : Rcpp::as<double>(rate);
  }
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

// prior: s_sq_y ("mse" or "var"), impute and sig_sq_est (NULL unless the user gave it), as build_bart_machine takes them
bart::PriorVariance prior_variance(const Rcpp::List& prior) {
  bart::PriorVariance out;
  const Rcpp::RObject given = optional_setting(prior, "sig_sq_est");
  if (!given.isNULL()) {
    out.from = bart::PriorVariance::From::given;
    out.given = Rcpp::as<double>(given);
  } else if (Rcpp::as<std::string>(prior["s_sq_y"]) == "var") {
    out.from = bart::PriorVariance::From::variance;
  }
  out.impute = Rcpp::as<bool>(prior["impute"]);
  return out;
}

bart::TrainingData training_data(const Rcpp::NumericMatrix& x, const Rcpp::NumericVector& y, const Rcpp::List& prior, int num_cores) {
  bart::TrainingData data;
  data.x = predictors(x, num_cores);
  data.y = to_vector(y);
  data.prior_variance = prior_variance(prior);
  return data;
}

// Looks for an interrupt and, if verbose, prints a dot for every model that is done, 50 to a line
bart::Progress dots(bool verbose) {
  return [verbose, printed = 0](int num_done) mutable {
    Rcpp::checkUserInterrupt();
    for (; verbose && printed < num_done; printed++) {
      Rcpp::Rcout << (printed > 0 && printed % 50 == 0 ? "\n." : ".");
    }
  };
}

std::int32_t seed_or_fresh(const Rcpp::RObject& seed) { return seed.isNULL() ? bart::fresh_seed() : Rcpp::as<int>(seed); }

Rcpp::NumericMatrix matrix(const std::vector<double>& x, int rows, int cols) { return Rcpp::NumericMatrix(rows, cols, x.begin()); }

// Text between R and C++ is UTF-8 whatever the session's encoding
std::string utf8(SEXP s) { return Rf_translateCharUTF8(s); }
std::vector<std::string> utf8(const Rcpp::CharacterVector& x) {
  std::vector<std::string> out;
  for (R_xlen_t i = 0; i < x.size(); i++) {
    out.push_back(utf8(STRING_ELT(x, i)));
  }
  return out;
}
Rcpp::CharacterVector to_r(const std::vector<std::string>& x) {
  Rcpp::CharacterVector out(x.size());
  for (std::size_t i = 0; i < x.size(); i++) {
    SET_STRING_ELT(out, i, Rf_mkCharCE(x[i].c_str(), CE_UTF8));
  }
  return out;
}

// A model as the list "fit" of a bartMachine object
Rcpp::List to_r(const bart::ModelSpec& spec, int p, const bart::ModelResult& r) {
  Rcpp::RawVector missing_right(r.forest.missing_right.begin(), r.forest.missing_right.end());
  Rcpp::NumericMatrix sigsqs(spec.num_iterations() + 1, spec.num_chains, r.sigsqs.begin());
  Rcpp::IntegerMatrix num_leaves(spec.num_iterations() + 1, spec.num_chains, r.num_leaves.begin());
  Rcpp::RawVector mh_record(r.mh_record.begin(), r.mh_record.end());
  mh_record.attr("dim") = Rcpp::IntegerVector::create(spec.num_iterations() + 1, spec.settings.num_trees, spec.num_chains);
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("forest") = Rcpp::List::create(
          Rcpp::Named("num_trees") = spec.settings.num_trees, Rcpp::Named("p") = p,
          Rcpp::Named("classification") = spec.settings.classification, Rcpp::Named("y_min") = r.scale.y_min,
          Rcpp::Named("y_max") = r.scale.y_max, Rcpp::Named("tree_start") = r.forest.tree_start,
          Rcpp::Named("split_attribute") = r.forest.split_attribute, Rcpp::Named("value") = r.forest.value,
          Rcpp::Named("left_child") = r.forest.left_child, Rcpp::Named("missing_right") = missing_right,
          Rcpp::Named("leaf_y_avg") = r.forest.leaf_y_avg),
      Rcpp::Named("sigsqs") = sigsqs, Rcpp::Named("kept_sigsqs") = r.kept_sigsqs, Rcpp::Named("num_leaves") = num_leaves,
      Rcpp::Named("mh_record") = mh_record,
      Rcpp::Named("in_sample_mean") = r.in_sample_mean);
  if (!r.ks.empty()) {
    out["ks"] = Rcpp::NumericMatrix(spec.num_iterations() + 1, spec.num_chains, r.ks.begin());
  }
  if (!r.split_probs.empty()) {
    out["split_probs"] = r.split_probs;
    out["split_concentrations"] = Rcpp::NumericMatrix(spec.num_iterations() + 1, spec.num_chains, r.concentrations.begin());
  }
  return out;
}

}  // namespace

// Ctrl+C stops everything that the engine does: it calls this about every 0.1 seconds, on R's thread and outside of parallel regions
// [[Rcpp::init]]
void set_interrupt_check(DllInfo* /* dll */) {
  bart::interrupt_check = [] { Rcpp::checkUserInterrupt(); };
}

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
  const bart::ModelResult r = bart::build_model(spec, std::make_shared<const bart::Predictors>(bart::Predictors::without_values(x.begin(), x.nrow(), x.ncol(), num_cores)), to_vector(y), in_sample, num_cores, between_slices);

  return to_r(spec, x.ncol(), r);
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

// [[Rcpp::export]]
Rcpp::NumericVector bart_average_prediction_cpp(Rcpp::List forests, Rcpp::NumericMatrix x, int num_cores) {
  std::vector<RForest> held;
  std::vector<bart::ForestView> views;
  std::vector<bart::ResponseScale> scales;
  held.reserve(forests.size());
  for (R_xlen_t m = 0; m < forests.size(); m++) {
    const Rcpp::List forest = forests[m];
    held.emplace_back(forest);
    check_columns(held.back(), x);
    views.push_back(held.back().view());
    scales.push_back(response_scale(forest));
  }
  return Rcpp::wrap(bart::average_prediction(views, scales, x.begin(), x.nrow(), num_cores));
}

// The mean of every row, adding its draws in order (as bart_posterior_mean_cpp does, so that the two agree exactly)
// [[Rcpp::export]]
Rcpp::NumericVector bart_draws_mean_cpp(Rcpp::NumericMatrix draws) {
  Rcpp::NumericVector mean(draws.nrow());
  for (int g = 0; g < draws.ncol(); g++) {
    if (g % 64 == 0) {
      bart::check_for_interrupt();
    }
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

// The intervals from a matrix of posterior draws or, if draws is NULL, from the trees at the rows of x without holding the draws
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_credible_intervals_cpp(Rcpp::RObject draws, Rcpp::List forest, Rcpp::NumericMatrix x, double coverage,
                                                int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  const int n = x.nrow(), num_draws = f.view().num_samples;
  Rcpp::NumericMatrix intervals(n, 2), d(0, 0);
  if (!draws.isNULL()) {
    d = Rcpp::as<Rcpp::NumericMatrix>(draws);
  }
  bart::credible_intervals(draws.isNULL() ? bart::draws_of_forest(f.view(), response_scale(forest), x.begin(), n)
                                          : bart::draws_in_matrix(d.begin(), n, num_draws),
                           n, num_draws, coverage, num_cores, intervals.begin());
  return intervals;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_prediction_intervals_cpp(Rcpp::RObject draws, Rcpp::List forest, Rcpp::NumericMatrix x,
                                                  Rcpp::NumericVector sigsqs, double coverage, int num_samples,
                                                  Rcpp::RObject seed, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  const int n = x.nrow(), num_draws = f.view().num_samples;
  if (sigsqs.size() != num_draws) {
    Rcpp::stop("there must be one sigma^2 draw per posterior draw");
  }
  Rcpp::NumericMatrix intervals(n, 2), d(0, 0);
  if (!draws.isNULL()) {
    d = Rcpp::as<Rcpp::NumericMatrix>(draws);
  }
  bart::prediction_intervals(draws.isNULL() ? bart::draws_of_forest(f.view(), response_scale(forest), x.begin(), n)
                                            : bart::draws_in_matrix(d.begin(), n, num_draws),
                             n, num_draws, sigsqs.begin(), coverage, num_samples, seed_or_fresh(seed), num_cores,
                             intervals.begin());
  return intervals;
}

// The average over a random share of the rows, drawn anew for every value. column and zeroed are 0-based.
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_partial_dependence_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, int column, std::vector<int> zeroed,
                                                std::vector<double> values, double share_of_rows, Rcpp::RObject seed,
                                                int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  const int n = x.nrow(), m = static_cast<int>(std::nearbyint(n * share_of_rows));
  if (column < 0 || column >= f.p || m < 1) {
    Rcpp::stop("there is no such column, or no rows to average over");
  }
  std::vector<double> order(n);
  std::iota(order.begin(), order.end(), 0.0);
  bart::Rng rng(bart::derive_seed(seed_or_fresh(seed), 1LL << 41));
  std::vector<std::vector<int>> rows;
  for (std::size_t v = 0; v < values.size(); v++) {
    if (m < n) {
      rng.shuffle(order);
    }
    rows.emplace_back(order.begin(), order.begin() + m);
  }
  return matrix(bart::partial_dependence(f.view(), response_scale(forest), x.begin(), n, column, zeroed, values, rows, num_cores),
                static_cast<int>(values.size()), f.view().num_samples);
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
    bart::check_for_interrupt();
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
    for (R_xlen_t m = 0; m < M; m++) {
      bart::check_for_interrupt();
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

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_projection_weights_cpp(Rcpp::List forest, Rcpp::NumericMatrix x, Rcpp::NumericMatrix x_star, int num_cores) {
  const RForest f(forest);
  check_columns(f, x);
  check_columns(f, x_star);
  return matrix(bart::projection_weights(f.view(), x.begin(), x.nrow(), x_star.begin(), x_star.nrow(), num_cores),
                x_star.nrow(), x.nrow());
}

// The share of every predictor among the splits, or the uses by trees, of all samples
// [[Rcpp::export]]
Rcpp::NumericVector bart_inclusion_shares_cpp(Rcpp::List forest, bool count_trees) {
  const RForest f(forest);
  const int G = f.view().num_samples;
  std::vector<int> counts(static_cast<std::size_t>(G) * f.p);
  bart::count_splits(f.view(), count_trees, counts.data());
  Rcpp::NumericVector share(f.p);
  for (int j = 0; j < f.p; j++) {
    for (int g = 0; g < G; g++) {
      share[j] += counts[static_cast<std::size_t>(j) * G + g];
    }
  }
  const double total = Rcpp::sum(share);
  for (double& v : share) {
    v /= total;
  }
  return share;
}

// Which proposals were accepted: in the burn-in of the first chain and, for every chain, in the iterations after it
// but the last, as matrices of 0 and 1 with a row per iteration and a column per tree
// [[Rcpp::export]]
Rcpp::List bart_acceptances_cpp(Rcpp::RawVector mh_record, int num_burn_in) {
  const Rcpp::IntegerVector dim = mh_record.attr("dim");
  const int num_rows = dim[0], num_trees = dim[1], num_chains = dim[2];
  const auto accepted = [&](int chain, int first, int count) {
    Rcpp::NumericMatrix out(count, num_trees);
    for (int m = 0; m < num_trees; m++) {
      bart::check_for_interrupt();
      const Rbyte* col = mh_record.begin() + static_cast<R_xlen_t>(num_rows) * (m + static_cast<R_xlen_t>(num_trees) * chain);
      for (int i = 0; i < count; i++) {
        out(i, m) = col[first + i] % 2;
      }
    }
    return out;
  };
  Rcpp::List after(num_chains);
  for (int c = 0; c < num_chains; c++) {
    after[c] = accepted(c, num_burn_in, num_rows - 1 - num_burn_in);
  }
  return Rcpp::List::create(Rcpp::Named("a_r_before_burn_in") = accepted(0, 1, num_burn_in), Rcpp::Named("a_r_after_burn_in") = after);
}

// [[Rcpp::export]]
Rcpp::List bart_interaction_summary_cpp(Rcpp::IntegerVector counts) {
  const Rcpp::IntegerVector dim = counts.attr("dim");
  const bart::InteractionSummary s = bart::summarize_interactions(counts.begin(), dim[0], dim[2]);
  return Rcpp::List::create(Rcpp::Named("mean") = matrix(s.mean, dim[0], dim[0]), Rcpp::Named("sd") = matrix(s.sd, dim[0], dim[0]));
}

// A data frame as a numeric matrix. columns: a list per column with name, values (double, integer or logical; a factor's codes)
// and levels (NULL unless it is a factor). features: NULL, or the names of the columns to make.
// [[Rcpp::export]]
Rcpp::List bart_model_matrix_cpp(Rcpp::List columns, int n, bool missing_indicators, Rcpp::Nullable<Rcpp::CharacterVector> features,
                                 int factor_orders) {
  std::vector<bart::DataColumn> data;
  for (R_xlen_t j = 0; j < columns.size(); j++) {
    const Rcpp::List column = columns[j];
    const SEXP values = column["values"];
    if (Rf_xlength(values) != n) {
      Rcpp::stop("a column of the data has the wrong length");
    }
    bart::DataColumn c;
    c.name = utf8(STRING_ELT(column["name"], 0));
    if (TYPEOF(values) == REALSXP) {
      c.numbers = REAL(values);
    } else if (TYPEOF(values) == INTSXP || TYPEOF(values) == LGLSXP) {
      c.integers = TYPEOF(values) == INTSXP ? INTEGER(values) : LOGICAL(values);
    } else {
      Rcpp::stop("the column \"" + c.name + "\" is neither numeric nor a factor");
    }
    const Rcpp::RObject levels = column["levels"];
    if (!levels.isNULL()) {
      const Rcpp::CharacterVector names(levels);
      c.is_factor = true;
      c.levels = utf8(names);
      for (R_xlen_t l = 0; l < names.size(); l++) {
        if (STRING_ELT(names, l) == NA_STRING) {
          c.missing_level = static_cast<int>(l) + 1;
        }
      }
    }
    data.push_back(c);
  }
  std::vector<std::string> wanted;
  if (features.isNotNull()) {
    wanted = utf8(Rcpp::CharacterVector(features));
  }
  const bart::ModelMatrix m = bart::model_matrix(data, n, missing_indicators, features.isNotNull() ? &wanted : nullptr, factor_orders);
  Rcpp::NumericMatrix x = matrix(m.x, n, static_cast<int>(m.names.size()));
  for (double& v : x) {
    if (std::isnan(v)) {
      v = NA_REAL;
    }
  }
  return Rcpp::List::create(Rcpp::Named("data") = x, Rcpp::Named("names") = to_r(m.names),
                            Rcpp::Named("factor_lengths") = m.factor_lengths, Rcpp::Named("ignored") = to_r(m.ignored),
                            Rcpp::Named("data_column") = m.data_column, Rcpp::Named("num_levels") = m.num_levels);
}

// The nodes of the trees of kept sample g (0-based) as nested lists, one per tree. leaves: the result of bart_find_leaves_cpp for
// the training data, or NULL. sigsq: that of the iteration before, on the scale of the trees (NA if unknown).
// [[Rcpp::export]]
Rcpp::List bart_nodes_cpp(Rcpp::List forest, int g, Rcpp::RObject leaves, double sigsq, double sigsq_mu) {
  const RForest f(forest);
  const Rcpp::NumericVector leaf_y_avg = forest["leaf_y_avg"];
  Rcpp::IntegerMatrix leaf_of_record(0, 0);
  if (!leaves.isNULL()) {
    leaf_of_record = Rcpp::as<Rcpp::IntegerMatrix>(leaves);
  }
  const int first_tree = g * f.num_trees;
  if (g < 0 || g >= f.view().num_samples) {
    Rcpp::stop("there is no such sample");
  }
  R_xlen_t leaf = 0;  // the number of leaves before the tree, for leaf_y_avg
  for (int at = 0; at < f.tree_start[first_tree]; at++) {
    leaf += f.split_attribute[at] < 0;
  }
  const Rcpp::LogicalVector na(1, NA_LOGICAL);
  const auto number = [&](double v) { return std::isnan(v) ? Rcpp::RObject(na) : Rcpp::RObject(Rcpp::wrap(v)); };
  Rcpp::List trees(f.num_trees);
  for (int m = 0; m < f.num_trees; m++) {
    std::vector<int> leaf_of(leaf_of_record.nrow());
    for (std::size_t i = 0; i < leaf_of.size(); i++) {
      leaf_of[i] = leaf_of_record(i, m);
    }
    const std::vector<bart::NodeDescription> nodes = bart::describe_tree(
        f.view(), first_tree + m, leaf_of, leaf_y_avg.size() > 0 ? leaf_y_avg.begin() + leaf : nullptr, sigsq, sigsq_mu);
    std::vector<Rcpp::List> lists(nodes.size());
    for (int i = static_cast<int>(nodes.size()) - 1; i >= 0; i--) {
      const bart::NodeDescription& node = nodes[i];
      leaf += node.is_leaf;
      lists[i] = Rcpp::List::create(
          Rcpp::Named("depth") = node.depth, Rcpp::Named("isLeaf") = node.is_leaf, Rcpp::Named("sendMissingDataRight") = node.missing_right,
          Rcpp::Named("n_eta") = node.num_records < 0 ? NA_INTEGER : node.num_records,
          Rcpp::Named("string_id") = "tree" + std::to_string(m + 1) + "_node" + std::to_string(i),
          Rcpp::Named("is_stump") = node.is_leaf && i == 0, Rcpp::Named("string_location") = node.location,
          Rcpp::Named("splitAttributeM") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(Rcpp::wrap(node.split_attribute)),
          Rcpp::Named("splitValue") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(Rcpp::wrap(node.value)),
          Rcpp::Named("y_pred") = node.is_leaf ? Rcpp::RObject(Rcpp::wrap(node.value)) : Rcpp::RObject(na),
          Rcpp::Named("y_avg") = number(node.y_avg), Rcpp::Named("posterior_var") = number(node.posterior_variance),
          Rcpp::Named("posterior_mean") = number(node.posterior_mean),
          Rcpp::Named("left") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(lists[node.left]),
          Rcpp::Named("right") = node.is_leaf ? Rcpp::RObject(na) : Rcpp::RObject(lists[node.left + 1]));
    }
    trees[m] = lists[0];
  }
  return trees;
}

// ---------------------------------------------------------------------------------------------------------------------
// Models built many times (bart_refits.h). prior: see training_data

// [[Rcpp::export]]
Rcpp::IntegerVector bart_random_folds_cpp(int n, int num_folds, Rcpp::RObject seed) {
  return Rcpp::wrap(bart::random_folds(n, num_folds, seed_or_fresh(seed)));
}

// [[Rcpp::export]]
Rcpp::List bart_replicates_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior, int num_models,
                               int num_cores, bool verbose) {
  const bart::ModelSpec spec = model_spec(settings);
  const std::vector<bart::ModelResult> models =
      bart::replicates(spec, training_data(x, y, prior, num_cores), num_models, num_cores, dots(verbose));
  Rcpp::List out(num_models);
  for (int b = 0; b < num_models; b++) {
    out[b] = to_r(spec, x.ncol(), models[b]);
  }
  return out;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_replicate_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                                 int num_models, bool count_trees, int num_cores, bool verbose) {
  return matrix(bart::replicate_inclusion(model_spec(settings), training_data(x, y, prior, num_cores), num_models, count_trees, num_cores,
                                          dots(verbose)), num_models, x.ncol());
}

// [[Rcpp::export]]
Rcpp::IntegerVector bart_replicate_interactions_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings,
                                                    Rcpp::List prior, int num_models, int num_cores, bool verbose) {
  Rcpp::IntegerVector counts = Rcpp::wrap(
      bart::replicate_interactions(model_spec(settings), training_data(x, y, prior, num_cores), num_models, num_cores, dots(verbose)));
  counts.attr("dim") = Rcpp::IntegerVector::create(x.ncol(), x.ncol(), num_models);
  return counts;
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_rmse_by_num_trees_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                               std::vector<int> num_trees, int num_replicates, bool in_sample, double held_out,
                                               int num_cores, bool verbose) {
  return matrix(bart::rmse_by_num_trees(model_spec(settings), training_data(x, y, prior, num_cores), num_trees, num_replicates, in_sample,
                                        held_out, num_cores, dots(verbose)), num_replicates, static_cast<int>(num_trees.size()));
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_permuted_inclusion_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                                int num_for_average, int num_permuted, int num_cores, bool verbose) {
  return matrix(bart::permuted_inclusion_proportions(model_spec(settings), training_data(x, y, prior, num_cores), num_for_average, num_permuted,
                                                     num_cores, dots(verbose)), num_permuted + 1, x.ncol());
}

// columns (0-based): their rows are permuted together; without any the response is permuted
// [[Rcpp::export]]
Rcpp::NumericVector bart_permuted_fit_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                          std::vector<int> columns, int num_permuted, double prob_rule, int num_cores,
                                          bool verbose, int stop_after, double limit) {
  for (int j : columns) {
    if (j < 0 || j >= x.ncol()) {
      Rcpp::stop("there is no such predictor to permute");
    }
  }
  return Rcpp::wrap(bart::permuted_fit(model_spec(settings), training_data(x, y, prior, num_cores), columns, num_permuted, prob_rule, num_cores,
                                       dots(verbose), stop_after, limit));
}

// grid: a matrix with the columns k, nu, the quantile of the prior of sigma^2, alpha and the number of trees
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_cross_validate_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                            std::vector<int> fold, int num_folds, Rcpp::NumericMatrix grid, bool share_models,
                                            int num_cores, bool verbose) {
  std::vector<bart::GridPoint> points;
  for (int g = 0; g < grid.nrow(); g++) {
    points.push_back({grid(g, 0), grid(g, 1), grid(g, 2), grid(g, 3), static_cast<int>(grid(g, 4))});
  }
  return matrix(bart::cross_validate(model_spec(settings), training_data(x, y, prior, num_cores), fold, num_folds, points, num_cores,
                                     dots(verbose), share_models ? bart::LEAST_SHARE : 2), x.nrow(), grid.nrow());
}

// ranges: a matrix with the columns k, nu, q, alpha and the number of trees and two rows, the smallest and the largest value. Returns a matrix with
// a row per trial: those five, the share of the chain length, the error and the round
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_search_hyperparameters_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings, Rcpp::List prior,
                                                    std::vector<int> fold, int num_folds, Rcpp::NumericMatrix ranges, std::string method,
                                                    int budget, std::string loss, double prob_rule, int seed, bool share_models, int num_cores,
                                                    bool verbose) {
  using Scale = bart::SearchRange::Scale;
  const auto range = [&](int j, Scale scale, bool whole) { return bart::SearchRange{ranges(0, j), ranges(1, j), scale, whole}; };
  const std::vector<bart::Trial> trials = bart::search_hyperparameters(
      model_spec(settings), training_data(x, y, prior, num_cores), fold, num_folds,
      {range(0, Scale::log, false), range(1, Scale::log, false), range(2, Scale::log_complement, false), range(3, Scale::linear, false),
       range(4, Scale::log, true)},
      method == "random" ? bart::SearchMethod::random : method == "halving" ? bart::SearchMethod::halving : bart::SearchMethod::bayesian, budget,
      loss == "rmse" ? bart::Loss::rmse : loss == "Brier" ? bart::Loss::brier : loss == "Log" ? bart::Loss::log : bart::Loss::misclassified,
      prob_rule, seed, num_cores, dots(verbose), share_models ? bart::LEAST_SHARE : 2);
  Rcpp::NumericMatrix out(trials.size(), 8);
  for (std::size_t i = 0; i < trials.size(); i++) {
    for (int j = 0; j < 5; j++) {
      out(i, j) = trials[i].point[j];
    }
    out(i, 5) = trials[i].share;
    out(i, 6) = trials[i].error;
    out(i, 7) = trials[i].round;
  }
  return out;
}

// [[Rcpp::export]]
Rcpp::List bart_select_variables_cpp(Rcpp::NumericMatrix proportions, double alpha) {
  const bart::Selection s = bart::select_variables(to_vector(proportions), proportions.ncol(), alpha);
  return Rcpp::List::create(
      Rcpp::Named("local_cutoff") = s.local_cutoff, Rcpp::Named("global_max_cutoff") = s.global_max_cutoff,
      Rcpp::Named("permuted_mean") = s.permuted_mean, Rcpp::Named("permuted_se") = s.permuted_se,
      Rcpp::Named("global_se_constant") = s.global_se_constant, Rcpp::Named("se_floor") = s.se_floor, Rcpp::Named("local") = s.chosen[0],
      Rcpp::Named("global_max") = s.chosen[1], Rcpp::Named("global_se") = s.chosen[2]);
}

// [[Rcpp::export]]
Rcpp::NumericMatrix bart_cross_validate_selection_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List settings_permuted,
                                                      Rcpp::List settings_final, Rcpp::List prior, std::vector<int> fold,
                                                      int num_folds, int num_for_average, int num_permuted, double alpha,
                                                      double prob_rule, int num_cores, bool verbose) {
  bart::SelectionCvSettings s;
  s.permuted = model_spec(settings_permuted);
  s.final = model_spec(settings_final);
  s.num_for_average = num_for_average;
  s.num_permuted = num_permuted;
  s.alpha = alpha;
  s.prob_rule = prob_rule;
  return matrix(bart::cross_validate_selection(s, training_data(x, y, prior, num_cores), fold, num_folds, num_cores, dots(verbose)), num_folds, 3);
}

// The estimate of sigma^2 behind its prior, on the scale of the transformed response
// [[Rcpp::export]]
double bart_prior_variance_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y, Rcpp::List prior, int num_cores) {
  return prior_variance(prior).estimate({x.begin(), x.nrow(), x.ncol()}, to_vector(y), num_cores);
}

// What the regression of y on the predictors leaves unexplained
// [[Rcpp::export]]
Rcpp::NumericVector bart_ols_residuals_cpp(Rcpp::NumericMatrix x, Rcpp::NumericVector y) {
  return Rcpp::wrap(bart::ols_residuals({x.begin(), x.nrow(), x.ncol()}, to_vector(y), false));
}

// The settings of the engine from the options as a user gives them. matrix: the result of bart_model_matrix_cpp. interaction_constraints:
// groups of columns of the data (0-based).
// [[Rcpp::export]]
Rcpp::List bart_settings_cpp(Rcpp::List options, Rcpp::List matrix, bool classification, double sample_var_y, int num_cores) {
  bart::Options o;
  o.num_trees = Rcpp::as<int>(options["num_trees"]);
  o.num_burn_in = Rcpp::as<int>(options["num_burn_in"]);
  o.num_samples = Rcpp::as<int>(options["num_iterations_after_burn_in"]);
  o.alpha = Rcpp::as<double>(options["alpha"]);
  o.beta = Rcpp::as<double>(options["beta"]);
  o.k = Rcpp::as<double>(options["k"]);
  o.q = Rcpp::as<double>(options["q"]);
  o.nu = Rcpp::as<double>(options["nu"]);
  o.step_weights = Rcpp::as<std::vector<double>>(options["mh_prob_steps"]);
  const auto given = [&](const char* name) { return !optional_setting(options, name).isNULL(); };
  if (given("cov_prior_vec")) {
    o.predictor_weights = Rcpp::as<std::vector<double>>(options["cov_prior_vec"]);
  }
  if (given("interaction_constraints")) {
    o.interaction_constraints = Rcpp::as<std::vector<std::vector<int>>>(options["interaction_constraints"]);
  }
  if (given("num_chains")) {
    o.num_chains = Rcpp::as<int>(options["num_chains"]);
  }
  o.thin = Rcpp::as<int>(options["thin"]);
  if (given("num_cuts")) {
    o.num_cuts = Rcpp::as<int>(options["num_cuts"]);
  }
  o.dispersed_starts = Rcpp::as<bool>(options["dispersed_starts"]);
  o.change_any_node = Rcpp::as<bool>(options["change_any_node"]);
  o.num_warm_start = given("num_warm_start") ? Rcpp::as<int>(options["num_warm_start"]) : 0;
  o.sparse = given("sparse") && Rcpp::as<bool>(options["sparse"]);
  o.sample_k = given("sample_k") && Rcpp::as<bool>(options["sample_k"]);
  o.cache_splits = Rcpp::as<bool>(options["mem_cache_for_speed"]);
  if (given("seed")) {
    o.has_seed = true;
    o.seed = Rcpp::as<int>(options["seed"]);
  }
  bart::ModelMatrix m;
  m.names = utf8(Rcpp::CharacterVector(Rcpp::as<Rcpp::RObject>(matrix["names"])));
  m.factor_lengths = Rcpp::as<std::vector<int>>(matrix["factor_lengths"]);
  m.data_column = Rcpp::as<std::vector<int>>(matrix["data_column"]);
  m.num_levels = Rcpp::as<std::vector<int>>(matrix["num_levels"]);
  const bart::ModelSpec spec = bart::model_spec(o, m, classification, num_cores);
  const bart::Settings& s = spec.settings;
  const auto or_null = [](const auto& x) { return x.empty() ? Rcpp::RObject(R_NilValue) : Rcpp::RObject(Rcpp::wrap(x)); };
  Rcpp::List out = Rcpp::List::create(
      Rcpp::Named("classification") = s.classification, Rcpp::Named("num_trees") = s.num_trees, Rcpp::Named("num_burn_in") = s.num_burn_in,
      Rcpp::Named("num_samples") = spec.num_samples, Rcpp::Named("num_chains") = spec.num_chains, Rcpp::Named("thin") = s.thin,
      Rcpp::Named("num_cuts") = s.num_cuts, Rcpp::Named("alpha") = s.alpha, Rcpp::Named("beta") = s.beta, Rcpp::Named("k") = s.k,
      Rcpp::Named("nu") = s.nu, Rcpp::Named("chisq_quantile") = s.chisq_quantile,
      Rcpp::Named("sample_var_y") = classification ? NA_REAL : sample_var_y, Rcpp::Named("prob_grow") = s.prob_grow,
      Rcpp::Named("prob_prune") = s.prob_prune, Rcpp::Named("change_any_node") = s.change_any_node,
      Rcpp::Named("dispersed_starts") = s.dispersed_starts, Rcpp::Named("mem_cache_for_speed") = s.cache_splits,
      Rcpp::Named("cov_split_prior") = or_null(s.cov_split_prior), Rcpp::Named("interaction_groups") = or_null(s.interaction_groups));
  out.push_back(s.sample_k, "sample_k");
  out.push_back(s.sparse, "sparse");
  out.push_back(s.num_warm_start, "num_warm_start");
  out.push_back(spec.has_seed ? Rcpp::RObject(Rcpp::wrap(spec.seed)) : Rcpp::RObject(R_NilValue), "seed");
  return out;
}

// [[Rcpp::export]]
Rcpp::NumericVector bart_sigsq_prior_quantiles_cpp(std::vector<double> nu, std::vector<double> q) {
  Rcpp::NumericVector out(nu.size());
  for (std::size_t i = 0; i < nu.size(); i++) {
    out[i] = bart::sigsq_prior_quantile(nu[i], q[i]);
  }
  return out;
}

// The convergence of the draws of several quantities, each a matrix of draws x chains: R-hat, the bulk and tail effective sample sizes and
// Geweke's z-score of every chain, in the rows of a matrix with a column per quantity
// [[Rcpp::export]]
Rcpp::NumericMatrix bart_convergence_cpp(Rcpp::List draws, double geweke_first, double geweke_last) {
  Rcpp::NumericMatrix out;
  for (R_xlen_t q = 0; q < draws.size(); q++) {
    const Rcpp::NumericMatrix d = draws[q];
    if (q == 0) {
      out = Rcpp::NumericMatrix(3 + d.ncol(), draws.size());
    }
    if (d.ncol() + 3 != out.nrow()) {
      Rcpp::stop("the quantities must have the same chains");
    }
    const bart::Convergence c = bart::convergence(d.begin(), d.nrow(), d.ncol());
    out(0, q) = c.rhat;
    out(1, q) = c.ess_bulk;
    out(2, q) = c.ess_tail;
    for (int chain = 0; chain < d.ncol(); chain++) {
      out(3 + chain, q) = bart::geweke_z(d.begin() + static_cast<R_xlen_t>(chain) * d.nrow(), d.nrow(), geweke_first, geweke_last);
    }
  }
  for (double& v : out) {
    v = std::isnan(v) ? NA_REAL : v;
  }
  return out;
}

// The errors of predictions (for classification probabilities) of y
// [[Rcpp::export]]
Rcpp::List bart_errors_cpp(Rcpp::NumericVector y, Rcpp::NumericVector prediction, bool classification, double prob_rule) {
  if (y.size() != prediction.size()) {
    Rcpp::stop("there must be one prediction per response");
  }
  const int n = static_cast<int>(y.size());
  if (classification) {
    const bart::ClassificationErrors e = bart::classification_errors(y.begin(), prediction.begin(), n, prob_rule);
    return Rcpp::List::create(Rcpp::Named("counts") = Rcpp::IntegerVector::create(e.counts[0][0], e.counts[1][0], e.counts[0][1], e.counts[1][1]),
                              Rcpp::Named("brier_score") = e.brier, Rcpp::Named("log_loss") = e.log_loss);
  }
  const bart::RegressionErrors e = bart::regression_errors(y.begin(), prediction.begin(), n);
  return Rcpp::List::create(Rcpp::Named("L1_err") = e.l1, Rcpp::Named("L2_err") = e.l2, Rcpp::Named("rmse") = e.rmse,
                            Rcpp::Named("PseudoRsq") = e.pseudo_rsq);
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
