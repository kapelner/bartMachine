#ifndef BARTMACHINE_QUANTILE_H
#define BARTMACHINE_QUANTILE_H

#include "bart_core.h"

#include "bart_rng.h"

namespace bart {

// Quantile BART (Kindo et al. 2016; the mixture is that of Kozumi & Kobayashi 2011): f(x) is the q quantile of the response, through errors with the asymmetric
// Laplace density q (1 - q) / s exp(-rho(e) / s), rho(e) = e (q - 1{e < 0}) the check loss, whose q quantile is 0. As a scale mixture of normals,
//
//   e = theta v + sqrt(psi^2 s v) z,   v ~ Exp(mean s),   z ~ N(0, 1),   theta = (1 - 2 q) / (q (1 - q)),   psi^2 = 2 / (q (1 - q)),
//
// so that given v record i has a normal error with the offset theta v_i and the variance psi^2 s v_i. Every iteration draws, given the residuals e_i,
//   1. s given e, with the v_i integrated out: s ~ InvGamma(a, b) a priori gives InvGamma(a + n, b + sum rho(e_i));
//   2. v_i given e_i and s: generalized inverse Gaussian with index 1/2.
// Together they are one draw of (s, v) given e, so the order matters: nothing may be drawn given the old v_i in between. (s given the v_i is another
// conditional, InvGamma(a + 3 n / 2, ...), which moves less, and neither is the sampler's sigma^2 step.)
class QuantileErrors {
 public:
  explicit QuantileErrors(double q);  // throws std::invalid_argument unless 0 < q < 1
  double theta() const { return theta_; }
  double psi_sq() const { return psi_sq_; }
  double check_loss(double e) const { return e < 0 ? (q_ - 1) * e : q_ * e; }
  // The variance of the errors at the scale s: s^2 (1 - 2 q + 2 q^2) / (q (1 - q))^2, what a quantile model reports as its sigma^2
  double variance(double s) const { return s * s * variance_factor_; }
  // Step 2: v given the residual e, at least LEAST_LATENT * s, so that the weight 1 / v is always finite. e may be 0
  double sample_latent(Rng& rng, double e, double s) const;
  // The prior's estimate of s from one of the variance of the response: the expected check loss of N(0, variance) about its q quantile, sd * phi(Phi^-1(q)), which
  // is the s that fits normal errors of this variance best (it minimizes the Kullback-Leibler divergence)
  double scale_of_variance(double variance) const;

  // The conditional distribution of v has P(v < LEAST_LATENT s) < 1e-6 / sqrt(q (1 - q)) at e = 0, where it is largest, and about LEAST_LATENT on average over the errors
  static constexpr double LEAST_LATENT = 1e-12;

 private:
  double q_, theta_, psi_sq_, variance_factor_;
};

// How well y_hat predicts the q quantile of y
struct QuantileFitErrors {
  double check_loss = NaN;   // the mean check loss of y - y_hat
  double pseudo_r1 = NaN;    // 1 - its ratio to that of the best constant, the q quantile of y (Koenker & Machado 1999); NaN if y is constant
  double share_below = NaN;  // the share of the y at most y_hat, about q for a good model
};
QuantileFitErrors quantile_fit_errors(const double* y, const double* y_hat, int n, double q);

}  // namespace bart

#endif
