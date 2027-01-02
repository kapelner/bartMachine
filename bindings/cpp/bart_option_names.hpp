#ifndef BART_OPTION_NAMES_HPP
#define BART_OPTION_NAMES_HPP

#include "bart.hpp"

#include <cmath>

// The options that are one value, with their names in every language: f(name, member) for each, for the bindings that use C++. The others (mh_prob_steps, s_sq_y, sig_sq_est, seed,
// cov_prior_vec, interaction_constraints) and the kind of the model are left to the binding.
template <class F>
void for_each_simple_option(bart::FitOptions& o, F&& f) {
  f("num_trees", o.num_trees);
  f("num_burn_in", o.num_burn_in);
  f("num_samples", o.num_samples);
  f("alpha", o.alpha);
  f("beta", o.beta);
  f("k", o.k);
  f("q", o.q);
  f("nu", o.nu);
  f("num_chains", o.num_chains);
  f("thin", o.thin);
  f("num_cuts", o.num_cuts);
  f("dispersed_starts", o.dispersed_starts);
  f("change_any_node", o.change_any_node);
  f("sample_k", o.sample_k);
  f("sparse", o.sparse);
  f("num_warm_start", o.num_warm_start);
  f("factor_orders", o.factor_orders);
  f("use_missing_data", o.use_missing_data);
  f("missing_indicators", o.missing_indicators);
  if (o.factor_orders < 0) {  // as the C interface checks it
    throw std::invalid_argument("factor_orders must not be negative");
  }
}

// response_transform as R names its values
inline void set_response_transform(bart::FitOptions& o, const std::string& value) {
  if (value != "none" && value != "log") {
    throw std::invalid_argument("response_transform must be \"none\" or \"log\"");
  }
  o.log_response = value == "log";
}

// quantile, with R's default of k for it. k_given: whether the user set k, which then stays; call it after the other options
inline void set_quantile(bart::FitOptions& o, double value, bool k_given) {
  if (!(value > 0 && value < 1)) {
    throw std::invalid_argument("quantile must be strictly between 0 and 1.");
  }
  o.quantile = value;
  if (!k_given) {
    o.k = bart::default_k(value);
  }
}

// A part of error_prior by R's name
inline void set_error_prior(bart::FitOptions& o, const std::string& name, double value) {
  bart::ErrorPriorParts& e = o.error_prior;
  double* const part = name == "nu" ? &e.nu : name == "q" ? &e.q : name == "mean_scale" ? &e.mean_scale : name == "max_clusters" ? &e.max_clusters
                       : name == "power" ? &e.power : name == "concentration" ? &e.concentration : nullptr;
  if (part == nullptr) {
    throw std::invalid_argument("error_prior has some of the parts nu, q, mean_scale, max_clusters, power, concentration; it has " + name);
  }
  if (!std::isfinite(value)) {  // NaN stands for a part that is not given
    throw std::invalid_argument("error_prior: " + name + " must be a finite number");
  }
  *part = value;
}

// s_sq_y as R names its values
inline void set_s_sq_y(bart::FitOptions& o, const std::string& value) {
  using From = bart::PriorVariance::From;
  if (value != "mse" && value != "mse_df" && value != "var") {
    throw std::invalid_argument("s_sq_y must be \"mse\", \"mse_df\" or \"var\"");
  }
  o.prior_variance.s_sq_y = value == "var" ? From::variance : value == "mse_df" ? From::ols_df : From::ols;
  if (o.prior_variance.from != From::given) {  // in whatever order the options come
    o.prior_variance.from = o.prior_variance.s_sq_y;
  }
}

inline void set_sig_sq_est(bart::FitOptions& o, double value) {
  o.prior_variance.from = bart::PriorVariance::From::given;
  o.prior_variance.given = value;
}

#endif
