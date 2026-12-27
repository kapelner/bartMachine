#include "bart_core.h"
#include "bart_quantile.h"

#include "bart_elementary.h"
#include "bart_math.h"

#include <algorithm>
#include <stdexcept>

namespace bart {

QuantileErrors::QuantileErrors(double q) : q_(q) {
  if (!(q > 0 && q < 1)) {
    throw std::invalid_argument("the quantile must be between 0 and 1");
  }
  const double pq = q * (1 - q);
  theta_ = (1 - 2 * q) / pq;
  psi_sq_ = 2 / pq;
  variance_factor_ = (1 - 2 * pq) / (pq * pq);
}

double QuantileErrors::sample_latent(Rng& rng, double e, double s) const {
  // The density of v is proportional to v^(-1/2) exp(-(a v + b / v) / 2) with a = 1 / (2 q (1 - q) s) and b = e^2 q (1 - q) / (2 s): 1 / v is inverse Gaussian
  // with the mean 1 / m, m = sqrt(b / a) = q (1 - q) |e|, and the shape a. The method of Michael, Schucany and Haas (1976), written for v: with g = z^2 / a the
  // two candidates are h = m + g / 2 + sqrt(m g + g^2 / 4) and m^2 / h, taken with the probabilities h / (h + m) and m / (h + m). Nothing is subtracted or
  // divided by e, and at e = 0 it is v = g, the gamma distribution that is the limit.
  const double pq = q_ * (1 - q_);
  const double m = pq * std::fabs(e), z = rng.gaussian(), g = z * z * (2 * pq * s);
  const double h = m + 0.5 * g + std::sqrt(m * g + 0.25 * g * g);
  const bool larger = rng.uniform() * (h + m) <= h;
  const double v = larger ? h : m * (m / h);
  return std::max(v, LEAST_LATENT * s);
}

double QuantileErrors::scale_of_variance(double variance) const {
  const double z = normal_quantile_exact(q_);
  return std::sqrt(variance) * portable_exp(-0.5 * z * z) * 0.3989422804014327;  // 1 / sqrt(2 pi)
}

QuantileFitErrors quantile_fit_errors(const double* y, const double* y_hat, int n, double q) {
  const QuantileErrors errors(q);
  QuantileFitErrors out;
  if (n < 1) {
    return out;
  }
  double loss = 0;
  int below = 0;
  for (int i = 0; i < n; i++) {
    loss += errors.check_loss(y[i] - y_hat[i]);
    below += y[i] <= y_hat[i] ? 1 : 0;
  }
  out.check_loss = loss / n;
  out.share_below = static_cast<double>(below) / n;
  // the smallest y with at least the share q at or below it minimizes the sum of the check loss over the constants
  std::vector<double> sorted(y, y + n);
  const int at = std::min(n, std::max(1, static_cast<int>(std::ceil(q * n)))) - 1;
  std::nth_element(sorted.begin(), sorted.begin() + at, sorted.end());
  const double constant = sorted[at];
  double loss_of_constant = 0;
  for (int i = 0; i < n; i++) {
    loss_of_constant += errors.check_loss(y[i] - constant);
  }
  if (loss_of_constant > 0) {
    out.pseudo_r1 = 1 - loss / loss_of_constant;
  }
  return out;
}

}  // namespace bart
