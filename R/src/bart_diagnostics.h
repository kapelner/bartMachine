#ifndef BARTMACHINE_DIAGNOSTICS_H
#define BARTMACHINE_DIAGNOSTICS_H

#include "bart_core.h"

namespace bart {

// Convergence of the draws of one quantity, num_draws (column-major, a column per chain) from each of num_chains chains. All are NaN
// where the draws do not vary, are not finite or are too few.

// The rank-normalized split R-hat and the effective sample sizes of Vehtari, Gelman, Simpson, Carpenter and Buerkner (2021), as the
// posterior package computes them
Convergence convergence(const double* draws, int num_draws, int num_chains);

// The sampling error of the mean prediction, as a share of the variance of the response: for every row the variance between the chains' means of the draws of its
// prediction, divided by the number of chains, then the average over the rows, divided by var_y. This estimates the mean squared distance of the posterior means from
// those of infinitely many chains with the same burn-in, so it does not see what is left of the burn-in. chains: num_rows x num_draws values each (column-major). NaN for
// one chain, which cannot show it, and unless var_y > 0.
double sampling_error_of_mean(const std::vector<const double*>& chains, int num_draws, int num_rows, double var_y);

// Geweke's (1992) z-score of one chain: the mean of the first share first of its draws less that of the last share last, over the
// standard error from the spectral densities at frequency 0 (of autoregressive models chosen by AIC), as the coda package
double geweke_z(const double* draws, int num_draws, double first, double last);

// A probability on the probit scale, as the convergence diagnostics take the draws of f(x) of a classification model: the standard normal
// quantile of p clamped to [1e-15, 1 - 1e-15] (R's qnorm(pmin(pmax(p, 1e-15), 1 - 1e-15)) to the last bits, the same on every platform)
double probit_scale(double p);

// The errors of predictions
struct RegressionErrors {
  double l1 = 0, l2 = 0, rmse = NaN, pseudo_rsq = NaN;
};
RegressionErrors regression_errors(const double* y, const double* prediction, int n);

// y: 1 for the first class, 0 for the second. prob: the probability of the first, predicted if above prob_rule
struct ClassificationErrors {
  int counts[2][2] = {{0, 0}, {0, 0}};  // [actual][predicted], 0 for the first class
  double misclassified = NaN, brier = NaN, log_loss = NaN;
};
ClassificationErrors classification_errors(const double* y, const double* prob, int n, double prob_rule);

}  // namespace bart

#endif
