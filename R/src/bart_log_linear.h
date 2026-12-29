#ifndef BARTMACHINE_LOG_LINEAR_H
#define BARTMACHINE_LOG_LINEAR_H

#include "bart_core.h"

#include "bart_forest.h"
#include "bart_model.h"
#include "bart_multinomial.h"

#include <atomic>
#include <functional>

namespace bart {

// Log-linear BART (Murray 2021): the logarithm of a positive function is a sum of trees, log f(x) = sum_h g_h(x). Three models:
// - multinomial logistic: P(y = k | x) = f_k(x) / sum_l f_l(x), one forest per class, no reference class. Only the ratios of the f_k are identified by the
//   data; the proper prior of every forest identifies the rest. With phi_i | y, f ~ Gamma(1, sum_k f_k(x_i)) the likelihood is
//   prod_k f_k(x_i)^[y_i = k] exp(-phi_i f_k(x_i)), so that given phi the forests are independent.
// - Poisson: y_i ~ Poisson(e_i mu_0 f(x_i)), e_i the exposure, mu_0 = sum y / sum e, which centers the prior. No latent variable.
// - negative binomial: the same mean, and variance mean (1 + mean / kappa). With xi_i | y, f, kappa ~ Gamma(kappa + y_i, kappa + e_i mu_0 f(x_i)) the
//   likelihood of f is f(x_i)^y_i exp(-xi_i e_i mu_0 f(x_i)). kappa / (1 + kappa) ~ Beta(a, b); kappa is drawn with xi integrated out, then xi.
//
// All are products of f(x_i)^u_i exp(-v_i f(x_i)), the likelihood of the rate leaves of a Chain (Settings::log_rate_leaves, Chain::set_counts), which are
// conjugate: exp(leaf value) ~ Gamma(shape, rate). Murray's own leaf prior is the even mixture of this gamma distribution and that of its reciprocal,
// which is symmetric on the log scale; its marginal likelihood needs Bessel functions. The gamma alone, with the same shape and rate (which Murray gives
// as the alternative, section 4.1), has the same mean 0 and variance of the leaf value, and the skewness of the sum of m trees falls as 1 / m:
// it is -0.05 for the default classification prior with 50 trees. See calibration/log_linear/README.md.

// The gamma prior of exp(leaf value) with which the sum of num_trees leaf values has the mean 0 and the standard deviation sd:
// trigamma(shape) = sd^2 / num_trees, rate = exp(digamma(shape)) (Murray's proposition 4.1)
struct RateLeafPrior {
  double shape, rate;
};
RateLeafPrior rate_leaf_prior(double sd, int num_trees);

// The prior standard deviation of log f_k(x) of the multinomial logistic model: 3.5 / sqrt(2) at k = 2 (Murray's default: each log odds then has the
// standard deviation 3.5) and in proportion to 1 / k, as k works in the other models
double logit_prior_sd(double k);

// The multinomial logistic model. model: the settings of classification; y: the class of every record, 0, ..., num_classes - 1. The result has
// a forest per class and no covariances. stop and built: as for build_multinomial()
MultinomialResult build_logit(const ModelSpec& model, int num_classes, std::shared_ptr<const Predictors> x, const std::vector<int>& y, int num_threads,
                              const std::function<void(const std::vector<int>&)>& between_slices,
                              const std::atomic<bool>* stop = nullptr, ModelSpec* built = nullptr);
// exp(g[k]) / sum_l exp(g[l])
void softmax(const double* g, int num_classes, double* p);

struct CountSpec {
  ModelSpec model;  // the settings of classification (whose sigma^2 is 1)
  bool negative_binomial = false;
  std::vector<double> exposure;  // positive, one per record; empty: 1 each
  // the prior standard deviation of log f(x); NaN: R / k with R = the largest distance of a record's rate from mu_0 on the log scale (count_log_range)
  double prior_sd = NaN;
  double dispersion_a = 5, dispersion_b = 3;  // kappa / (1 + kappa) ~ Beta(a, b), Murray's choice: mode 1, 95% between 0.4 and 9
};

struct CountResult {
  ModelResult model;             // forest, scale (the sum of the trees is log f), num_leaves, mh_record and, if sparse, the split probabilities
  double ln_base_rate = 0;       // log mu_0
  double prior_sd = NaN;         // as used
  std::vector<double> dispersion;        // negative binomial: kappa of every kept sample
  std::vector<double> dispersion_trace;  // and of every iteration, (num_iterations + 1) x num_chains
};
// y: whole numbers >= 0, not all 0. stop and built: as for build_model()
CountResult build_count(const CountSpec& spec, std::shared_ptr<const Predictors> x, const std::vector<double>& y, int num_threads,
                        const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop = nullptr,
                        ModelSpec* built = nullptr);
// The largest |log(y_i / (mu_0 e_i))|, but with at least the mean count in the denominator where y_i is above its expectation (a short exposure does not make a
// single event a high rate), and with zeros as 1/2 (they do not count where less than 1/2 is expected). At least 0.2.
double count_log_range(const std::vector<double>& y, const std::vector<double>& exposure);

// The posterior predictive distribution of a count with the means mean[0], ..., mean[num - 1] in the posterior draws (dispersion: kappa of every draw;
// null: Poisson): the smallest numbers with a distribution function of at least (1 - coverage) / 2 and (1 + coverage) / 2, and P(y = 0)
struct CountPredictive {
  double lower, upper, prob_zero;
};
CountPredictive count_predictive(const double* mean, const double* dispersion, int num, double coverage);
// P(Y <= q) of a Poisson (dispersion INF) or negative binomial distribution
double count_cdf(double q, double mean, double dispersion);

}  // namespace bart

#endif
