#include "bart_core.h"
#include "bart_options.h"

#include "bart_math.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace {

void require(bool ok, const char* message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

}  // namespace

void check(const Options& o) {
  require(o.num_trees >= 1, "num_trees must be at least 1");
  require(o.num_burn_in >= 0, "num_burn_in must not be negative");
  require(o.num_samples >= 0, "num_samples must be at least 1, or 0 for the default");
  require(o.alpha >= 0 && o.alpha <= 1, "alpha must be between 0 and 1");
  require(o.beta >= 0 && std::isfinite(o.beta), "beta must not be negative");
  require(o.k > 0 && std::isfinite(o.k), "k must be positive");
  require(o.q > 0 && o.q < 1, "q must be between 0 and 1");
  require(o.nu > 0 && std::isfinite(o.nu), "nu must be positive");
  require(o.step_weights.size() == 3 && std::all_of(o.step_weights.begin(), o.step_weights.end(),
                                                    [](double w) { return w > 0 && std::isfinite(w); }),
          "mh_prob_steps must be three positive numbers");
  require(std::all_of(o.predictor_weights.begin(), o.predictor_weights.end(), [](double w) { return w > 0 && std::isfinite(w); }),
          "covariate prior vector has to have all its elements be positive");
  require(o.prior_variance.from != PriorVariance::From::given || o.prior_variance.given > 0, "sig_sq_est must be positive");
  require(o.num_chains >= 0, "num_chains must be at least 1");
  require(o.thin >= 1, "thin must be at least 1");
  require(o.num_warm_start >= 0 && o.num_warm_start <= o.num_burn_in, "num_warm_start must be between 0 and num_burn_in");
  require(o.constant_variance_share >= 0 && o.constant_variance_share < 1, "constant_variance_share must be at least 0 and below 1");
  require(o.num_cuts >= 0 && o.num_cuts <= 1000000, "num_cuts must be between 1 and 1000000");
  require(o.sample_k >= -1 && o.sample_k <= 1, "sample_k must be 1 (TRUE), 0 (FALSE) or -1 (for binary classification only)");
  require(o.sparse >= -1 && o.sparse <= 1, "sparse must be 1 (TRUE), 0 (FALSE) or -1 (the default of the model)");
}

std::vector<double> default_weights(const ModelMatrix& matrix) {
  if (matrix.factor_lengths.empty()) {
    return {};
  }
  std::vector<double> weights(matrix.names.size(), 1.0);
  for (std::size_t j = 0; j < weights.size(); j++) {
    if (matrix.num_levels[j] > 0) {
      weights[j] = 1.0 / matrix.num_levels[j];
    }
  }
  return weights;
}

std::vector<int> columns_of(const ModelMatrix& matrix, int data_column) {
  std::vector<int> out;
  for (std::size_t j = 0; j < matrix.data_column.size(); j++) {
    if (matrix.data_column[j] == data_column) {
      out.push_back(static_cast<int>(j));
    }
  }
  return out;
}

double sigsq_prior_quantile(double nu, double q) {
  const double quantile = chisq_quantile(1 - q, nu);
  if (!(quantile >= std::numeric_limits<double>::min())) {
    char message[300];
    std::snprintf(message, sizeof message,
                  "cannot compute the sigsq prior from nu = %g and q = %g: the %g quantile of the chi-squared distribution with nu "
                  "degrees of freedom is numerically zero. Use a larger nu or a smaller q.", nu, q, 1 - q);
    throw std::invalid_argument(message);
  }
  return quantile;
}

ModelSpec model_spec(const Options& o, const ModelMatrix& matrix, bool classification, int num_threads) {
  check(o);
  ModelSpec spec;
  Settings& s = spec.settings;
  s.classification = classification;
  s.num_trees = o.num_trees;
  s.num_burn_in = o.num_burn_in;
  s.thin = o.thin;
  s.num_cuts = o.num_cuts;
  s.alpha = o.alpha;
  s.beta = o.beta;
  s.k = o.k;
  s.nu = o.nu;
  if (!classification) {
    s.chisq_quantile = sigsq_prior_quantile(o.nu, o.q);
  }
  const double total = std::accumulate(o.step_weights.begin(), o.step_weights.end(), 0.0);
  s.prob_grow = o.step_weights[0] / total;
  s.prob_prune = o.step_weights[1] / total;
  s.change_any_node = o.change_any_node;
  s.sample_k = o.sample_k < 0 ? classification : o.sample_k != 0;
  s.sparse = o.sparse != 0;  // -1, not chosen: on
  s.keep_leaf_y_avg = o.keep_leaf_y_avg;
  s.num_warm_start = o.num_warm_start;
  s.constant_variance_share = o.constant_variance_share;
  s.dispersed_starts = o.dispersed_starts;
  s.cache_splits = o.cache_splits;
  s.cov_split_prior = o.predictor_weights.empty() ? default_weights(matrix) : o.predictor_weights;
  require(s.cov_split_prior.empty() || s.cov_split_prior.size() == matrix.names.size(),
          "there must be one prior weight per column of the model matrix");
  for (const std::vector<int>& group : o.interaction_constraints) {
    std::vector<int> columns;
    for (int predictor : group) {
      const std::vector<int> of_predictor = columns_of(matrix, predictor);
      require(!of_predictor.empty(), "interaction_constraints names a predictor that is not in the data");
      columns.insert(columns.end(), of_predictor.begin(), of_predictor.end());
    }
    s.interaction_groups.push_back(columns);
  }
  spec.num_chains = o.num_chains > 0 ? o.num_chains : std::max(1, num_threads);
  spec.num_samples = num_samples_of(o, classification && s.sample_k);
  spec.has_seed = o.has_seed;
  spec.seed = o.seed;
  return spec;
}

}  // namespace bart
