#ifndef BARTMACHINE_TYPES_H
#define BARTMACHINE_TYPES_H

#include <cstdint>
#include <limits>
#include <string>
#include <vector>

// The types that the engine shares with the interfaces for other languages (bindings/cpp/bart.hpp), with nothing but the standard library, so
// that a binding does not compile Eigen and Boost
namespace bart {

constexpr double NaN = std::numeric_limits<double>::quiet_NaN();
constexpr double INF = std::numeric_limits<double>::infinity();

struct Columns;

// How the prior of sigma^2 is set from the data of a model (s_sq_y, sig_sq_est)
struct PriorVariance {
  enum class From { ols, variance, given };
  From from = From::ols;
  bool impute = true;  // ols: give missing predictors the column's mean, else leave the records out
  double given = NaN;  // an estimate on the scale of y
  // on the scale of the transformed response, as Settings::sample_var_y
  double estimate(const Columns& x, const std::vector<double>& y, int num_threads = 1) const;
};

// Everything a user can choose about a model, with the defaults. The same in every language.
struct Options {
  int num_trees = 50;
  int num_burn_in = 250;
  // in all chains together. 0 (the default since 2.3.0): 1500 for binary classification with a sampled k, whose draws are more
  // autocorrelated, else 1000, also in the models of several forests (bart_wrappers.h), whose draws are combined
  int num_samples = 0;
  double alpha = 0.95, beta = 2;
  double k = 2;
  double q = 0.9, nu = 3;
  std::vector<double> step_weights = {2.5, 2.5, 4};  // of grow, prune and change (mh_prob_steps)
  std::vector<double> predictor_weights;             // cov_prior_vec, one per column of the model matrix; empty: see default_weights
  // interaction_constraints: groups of predictors that may interact, as numbers (0-based) of columns of the data
  std::vector<std::vector<int>> interaction_constraints;
  PriorVariance prior_variance;  // s_sq_y, sig_sq_est and impute_for_lm
  int num_chains = 0;            // 0: as many as threads (or, where one_chain says so, one)
  int thin = 1;
  int num_cuts = 0;
  bool dispersed_starts = false;
  bool change_any_node = false;
  // sample_k: 1 draws the variance of the leaf values (and so k) in every iteration, 0 keeps k fixed, -1 (the default since 2.3.0) draws
  // it for binary classification only (see multiclass_options for multiclass models, which keep k fixed unless it is 1)
  int sample_k = -1;
  // sparse: Linero's (2018) sparse Dirichlet prior of the split probabilities. 1: on, 0: off, -1 (the default): not chosen, which model_spec takes as
  // on (the default since 2.3.0); who fits a model with another default (the bindings' causal effects) replaces it before
  int sparse = -1;
  int factor_orders = 0;  // see model_matrix in bart_preprocess.h
  int num_warm_start = 0;
  bool cache_splits = true;  // mem_cache_for_speed
  // keep_leaf_y_avg: the kept trees also hold the average response of the training records in every leaf (ForestArrays::leaf_y_avg), as
  // up to 2.2.0. Off by default since 2.3.0, to make models smaller; the draws are the same either way.
  bool keep_leaf_y_avg = false;
  bool has_seed = false;
  std::int32_t seed = 0;
  // Heteroskedastic models only: the share of the burn-in, at least 0 and below 1, in which the mean forest is fitted at a constant variance, before the variance
  // forest gives its weights. It changes where the chains start from, not what they converge to
  double constant_variance_share = 0;
};

// Throws std::invalid_argument, with the name of the option, if one is out of its range
void check(const Options& options);

// Of the draws of one quantity, see bart_diagnostics.h
struct Convergence {
  double rhat = NaN, ess_bulk = NaN, ess_tail = NaN;
};

}  // namespace bart

#endif
