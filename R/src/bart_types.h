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
  // ols: the variance of the residuals of a regression on the predictors, or that of the response if the regression leaves few degrees of freedom; ols_df:
  // the squares of the residuals over the degrees of freedom; variance: the variance of the response; given: an estimate of the user's
  enum class From { ols, ols_df, variance, given };
  From from = From::ols;
  bool impute = true;  // ols: give missing predictors the column's mean, else leave the records out
  double given = NaN;  // an estimate on the scale of y
  From s_sq_y = From::ols;  // from, but without the estimate that is given: for what else is taken from the regression (largest_residual())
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
};

// Throws std::invalid_argument, with the name of the option, if one is out of its range
void check(const Options& options);

// Of the draws of one quantity, see bart_diagnostics.h
struct Convergence {
  double rhat = NaN, ess_bulk = NaN, ess_tail = NaN;
};

}  // namespace bart

#endif
