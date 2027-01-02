#ifndef BARTMACHINE_AUGMENT_H
#define BARTMACHINE_AUGMENT_H

#include "bart_core.h"

#include "bart_chain.h"
#include "bart_dpm.h"
#include "bart_forest.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_quantile.h"

#include <functional>

namespace bart {

// Augmentation::variance_prior_sd
constexpr double DEFAULT_VARIANCE_PRIOR_SD = 1.5, SMALLEST_VARIANCE_PRIOR_SD = 0.01, LARGEST_VARIANCE_PRIOR_SD = 10;
inline bool variance_prior_sd_in_range(double d) { return d >= SMALLEST_VARIANCE_PRIOR_SD && d <= LARGEST_VARIANCE_PRIOR_SD; }  // false for NaN

// The additions to the sampler of version 2.3.0: Gibbs steps besides the trees, and a second forest. Each is off while its data are empty, and a
// model without any of them runs exactly as before (it has no extension). On the scale of the transformed response (or of the latent variable of
// probit models) the model is
//
//   y*_i = X_i beta + b_g(i) + f(x_i) + t_i h(x_i) + e_i,   e_i ~ N(0, sigma^2 s^2(x_i)),
//
// f the trees of the chain; beta a linear part with a normal prior; b_g random intercepts, N(0, tau^2), tau^2 inverse gamma; h a second forest whose
// leaf updates weight record i by t_i^2 (Bayesian causal forests, t the treatment); s^2(x) = sigma_0^2 exp(sum of a variance forest), sigma^2 then fixed at
// 1 (heteroskedastic BART, Pratola et al. 2020); else s^2 = 1. Quantile BART has asymmetric Laplace errors e_i instead (bart_quantile.h). y* is the response, or for censored records a draw between their bounds, or for
// classification and ordinal responses a latent variable.
struct Augmentation {
  // the linear part: num_linear columns of n values (column-major); the coefficients have the prior N(0, linear_prior_var)
  int num_linear = 0;
  std::vector<double> linear_x;
  double linear_prior_var = 1;
  // random intercepts: the group of every record, 0, ..., num_groups - 1; b_g ~ N(0, tau^2), with the standard deviation
  // tau ~ half-Cauchy(0, A), A^2 = group_scale_sq (NaN: the prior estimate of sigma^2, Response::sample_var_y, for regression, 1 for classification, whose latent noise has the variance 1)
  int num_groups = 0;
  std::vector<int> group;
  double group_scale_sq = NaN;
  bool group_rescaling = true;  // for checks of the sampler: false leaves out the step that multiplies tau and the intercepts by one factor (the posterior is the same)
  // censored regression: the response of record i lies between y_i and upper_i, on the scale of y (upper_i == y_i: observed exactly; INF: right
  // censored). Empty: all are observed.
  std::vector<double> upper;
  // ordinal responses (with Settings::classification, whose 0 / 1 response is then ignored): the level of every record, 0, ..., num_levels - 1 (at
  // least 3). Level k is c_k < y* <= c_(k+1), with c_0 = -inf, c_1 = 0, c_num_levels = inf, and log(c_k - c_(k-1)) ~ N(0, cut_prior_var).
  int num_levels = 0;
  std::vector<int> level;
  double cut_prior_var = 1;
  // the link of the ordinal model: 0, probit (above); 1, cumulative cloglog: P(y <= level k) = 1 - exp(-exp(c_(k+1)) lambda(x)), lambda(x) = exp(eta(x))
  // the exponential of the sum of trees with gamma leaves (Settings::log_rate_leaves, shape m / d^2 + 1/2 and rate m / d^2, d = cloglog_prior_sd),
  // sampled with latent times T ~ Exp(lambda) between exp(c_k) and exp(c_(k+1)) (as in Alam & Linero 2025). It goes with no linear part, groups
  // or second forest. Larger eta means lower levels; what the model reports as its latent mean is -eta.
  int ordinal_link = 0;
  double cloglog_prior_sd = 1.5;
  // heteroskedastic BART: the number of trees of the variance forest (0: none). Each exp(leaf value) ~ InvGamma(m / d^2 + 1/2, m / d^2), d =
  // variance_prior_sd, so that log s^2(x) has the prior mean about log sigma_0^2 and the standard deviation about d (as stochtree's variance forest) for any
  // number of trees m (within 2% if m >= 2 d^2, else less than d: for m = 1 and d = 1.5 it is 1.34). s(x) is then a priori with a probability of about 95% between
  // sigma_0 / exp(d) and sigma_0 exp(d): as log s(x) has the standard deviation d / 2, two of them are d. d must be in the range below: with smaller values the
  // likelihoods of the leaves lose their digits (and the variance is constant in effect), larger ones are no prior.
  // sigma_0^2: variance_base, NaN: the prior estimate of sigma^2 (Response::sample_var_y)
  int variance_trees = 0;
  double variance_prior_sd = DEFAULT_VARIANCE_PRIOR_SD;
  double variance_base = NaN;
  // Bayesian causal forests (regression): the treatment of every record (empty: none), and the settings of the forest h
  std::vector<double> treatment;
  int effect_trees = 50;
  double effect_alpha = 0.25, effect_beta = 3, effect_k = 2;
  // quantile BART (regression, with a linear part and random intercepts if wanted): the probability of the quantile that the model is of (NaN: none). The scale of
  // the errors has the prior s ~ InvGamma(nu / 2, c s_0 / 2), c the 1 - q quantile of chi^2_nu (Settings::nu and chisq_quantile) and s_0 what the prior estimate
  // of sigma^2 gives (QuantileErrors::scale_of_variance), so that P(s < s_0) = q as for sigma^2 and its estimate otherwise. sigma^2 is the variance of the errors.
  double quantile = NaN;
  // nonparametric errors (bart_dpm.h): regression, with a linear part or without; the trees then see y* less the mean of the record's cluster, with the
  // weight 1 / its variance, sigma^2 being fixed at 1
  ErrorPrior errors;
  // for checks of the sampler: fixed weights of the records (record i has the variance sigma^2 / w_i, and tells nothing if w_i = 0), and a fixed sigma^2 (NaN:
  // sampled). sigma^2 is the variance at weight 1. What is estimated from the response ignores the weights: its range, and unless they are given
  // Settings::sample_var_y, Settings::leaf_var_rate and group_scale_sq. The latent responses of classification ignore them too: weights are for regression.
  std::vector<double> weights;
  double fixed_sigsq = NaN;

  bool any() const;
  bool has_quantile() const { return !std::isnan(quantile); }
  // Throws std::invalid_argument if the parts do not fit the data or each other
  void check(int n, const Settings& s) const;
  // what every kept sample records: beta, then b and tau^2 if there are groups, then c_1, ..., c_(num_levels - 1)
  int draws_per_sample() const { return num_linear + (num_groups > 0 ? num_groups + 1 : 0) + (num_levels > 0 ? num_levels - 1 : 0); }
  bool has_second_forest() const { return variance_trees > 0 || !treatment.empty(); }
};

// What a chain calls in every iteration (see Chain::set_extension)
class ChainExtension {
 public:
  virtual ~ChainExtension() = default;
  virtual void start(Chain& chain) = 0;         // after the set-up of iteration 0
  virtual void before_trees(Chain& chain) = 0;  // at the start of every later iteration
  virtual void after_trees(Chain& chain) = 0;   // after the trees, before sigma^2
  // the draws of the kept samples, draws_per_sample() each, in their order
  const std::vector<double>& kept_draws() const { return kept_; }
  // the kept trees of the second forest, if there is one
  virtual ForestArrays* second_forest() { return nullptr; }
  virtual Chain* second_chain() { return nullptr; }  // for tests
  // the error distributions of the kept samples, if the errors are nonparametric
  virtual const ErrorDraws* error_draws() const { return nullptr; }

 protected:
  std::vector<double> kept_;
};

// The extension of chain c of a model. second_rng: the random numbers of the second forest
std::unique_ptr<ChainExtension> make_extension(std::shared_ptr<const Augmentation> a, const Settings& s, std::shared_ptr<const Predictors> x,
                                               std::shared_ptr<const Response> y, int num_iterations, int num_kept, const Rng& second_rng);

// ---------------------------------------------------------------------------------------------------------------------
// Building and using models with additions: everything after the Gibbs sampling is here too, so that every language's binding only converts

// What predictions of a model with additions need beside its trees; the model file holds the same (inst/export_format.md)
struct AugmentedFit {
  ResponseScale scale;   // of the response; for classification and ordinal models the sums are on the probit scale
  int num_samples = 0;
  int num_linear = 0;
  std::vector<double> linear_center, linear_scale;  // the linear covariates are standardized with these before they meet beta
  int num_groups = 0;
  int num_levels = 0;                // ordinal: the number of levels, else 0
  int ordinal_link = 0;              // ordinal: 0 probit, 1 cloglog (Augmentation::ordinal_link)
  bool heteroskedastic = false;
  double variance_base = NaN;        // sigma_0^2 of the variance forest, on the transformed scale
  bool has_effect_forest = false;    // Bayesian causal forests
  double quantile = NaN;             // quantile BART: the predictions are of this quantile, sigma^2 is the variance of the asymmetric Laplace errors
  bool log_response = false;         // the model is one of log(y): scale, sigma^2 and all that is here are on the logarithmic scale
  std::vector<double> draws;         // Augmentation::draws_per_sample() x num_samples, by sample
  std::vector<double> kept_sigsqs;   // sigma^2 of the kept samples, on the scale of the response; with nonparametric errors: their variance
  ErrorDraws errors;                 // nonparametric errors
  int draws_per_sample() const { return num_linear + (num_groups > 0 ? num_groups + 1 : 0) + (num_levels > 0 ? num_levels - 1 : 0); }
};

// The smallest, the median and the largest of the posterior means of s(x), the standard deviation of the noise of a heteroskedastic model, at some rows
// (augmented_posterior's noise_sd_mean there): what its summary says of the noise, as its sigma^2 is a constant. num_rows 0: not known, and NaN
struct NoiseRange {
  int num_rows = 0;
  double min = NaN, median = NaN, max = NaN;
};
NoiseRange noise_range(std::vector<double> sd_mean);

struct AugmentedModel {
  ModelResult result;      // result.second_forest: the variance or treatment-effect forest
  AugmentedFit fit;
  NoiseRange noise_sd;     // of a heteroskedastic model at the training rows, with in_sample_rows (see build_augmented_model())
};

// The settings, the response and the scales of the linear covariates that the engine needs for a model with additions, before the sampling: what
// build_augmented_model() does with its arguments, for builds that share the threads with others (run_builds())
struct AugmentedPlan {
  ModelSpec spec;         // with the augmentation, whose linear covariates are standardized
  std::vector<double> y;
  AugmentedFit fit;       // without what sampling gives
  AugmentedFit fit_of(const ModelResult& result) const;
};
AugmentedPlan plan_augmented_model(const ModelSpec& spec, Augmentation a, int n, std::vector<double> y);

// Builds a model with additions: standardizes the linear covariates, sets sigma_0^2 of a variance forest to the prior estimate of sigma^2 if it is not
// given, makes the 0 / 1 response of an ordinal model from its levels, and samples. With in_sample_rows (the training rows, n x p column-major, as the
// Predictors may not keep their values), result.in_sample_mean is the posterior mean of augmented_posterior there (groups as given), from which a
// heteroskedastic model also gets noise_sd.
// stop and built: as for build_model(); a model without samples has an empty result and no fit.
AugmentedModel build_augmented_model(const ModelSpec& spec, Augmentation a, std::shared_ptr<const Predictors> x, std::vector<double> y,
                                     const double* in_sample_rows, int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                                     const std::atomic<bool>* stop = nullptr, ModelSpec* built = nullptr);

// The posterior at n rows of a model with additions
struct AugmentedPosterior {
  int n = 0, num_samples = 0;
  std::vector<double> draws;           // n x num_samples (column-major): the response (regression), P(y = 1) (classification), the latent mean (ordinal)
  std::vector<double> mean;            // n: their means
  std::vector<double> noise_variance;  // regression, n x num_samples: the variance of a new response on its scale: sigma^2 or s^2(x), plus tau^2 for a new group
  std::vector<double> noise_sd_mean;   // regression, n: the posterior means of the square roots of noise_variance (of s(x) for a heteroskedastic model)
  std::vector<double> class_probs;     // ordinal, n x num_levels: the posterior means of the class probabilities
  std::vector<double> class_draws;     // ordinal, if asked for: n x num_samples x num_levels
};
// x: the n rows of the model matrix (column-major, as the trees were fit to); linear: n x num_linear raw linear covariates; group: n codes, -1 for a
// group not in the training data (its intercept is 0, and its noise variance has tau^2 added). second: the variance forest, if there is one.
AugmentedPosterior augmented_posterior(const ForestView& forest, const ForestView* second, const AugmentedFit& fit, const double* x, int n,
                                       const double* linear, const int* group, bool class_draws, int num_cores);

// Central intervals of level conf of the equal mixtures of N(means[i, s], variances[i, s]) over s, for every row i: n x 2 (column-major),
// by bisection of the mixture's distribution function (no random numbers)
std::vector<double> mixture_intervals(const std::vector<double>& means, const std::vector<double>& variances, int n, int num_samples, double conf,
                                      int num_cores);

// Models of the logarithm of a response y > 0 (R's response_transform = "log"). The response they are fitted to; throws std::invalid_argument unless all
// n values are positive (NaN is let through, for the check of missing values):
std::vector<double> log_of_response(const double* y, int n);
// draws of f(x) (n x num_samples, column-major) to draws of E(y | x) = exp(f(x) + variance / 2); variances: one per draw of f(x), or num_samples
void to_response_means(double* draws, int n, int num_samples, const double* variances, bool one_per_sample);
// exp() of every value, the engine's, which gives the same bits everywhere: the ends of an interval of log(y) to those of y
void exp_in_place(double* values, std::size_t size);

// The same for the response of a model at n rows, whatever its errors: from the draws and noise_variance of its augmented_posterior (regression)
std::vector<double> response_intervals(const AugmentedFit& fit, const AugmentedPosterior& posterior, double conf, int num_cores);

// The draws of the linear part on the scale of the response (classification and ordinal: the probit scale): beta per unit of each covariate
// (num_samples x num_linear), the random intercepts (num_samples x num_groups) and their variance tau^2 (num_samples), all column-major
struct LinearPartDraws {
  std::vector<double> beta, intercepts, tau_sq;
};
LinearPartDraws linear_part_draws(const AugmentedFit& fit);
// The cutpoints c_1 = 0, ..., c_(K-1) of an ordinal model: num_samples x (K - 1)
std::vector<double> cutpoint_draws(const AugmentedFit& fit);

// The treatment effects b(x) of a Bayesian causal forest at n rows, on the scale of the response
struct EffectPosterior {
  std::vector<double> draws;      // n x num_samples
  std::vector<double> mean;       // n
  std::vector<double> ate;        // num_samples: the mean effect over the rows
  std::vector<double> intervals;  // n x 2: central credible intervals of level conf (type-7 quantiles)
};
EffectPosterior treatment_effects(const ForestView& effect_forest, const ResponseScale& scale, const double* x, int n, double conf, int num_cores);

// The model file (bart_model_file.h, kinds 30-34): an AugmentedFit as the numbers of a StoredModel ("num_samples", "num_linear",
// "linear_center", "linear_scale", "num_groups", "num_levels", "heteroskedastic", "variance_base", "has_effect_forest", "draws",
// "kept_sigsqs", and those of store_error_draws), and back. The scale comes from the forest of the given role ("model", or "mu" for a Bayesian causal forest).
void store_augmented_fit(const AugmentedFit& fit, StoredModel& model);
AugmentedFit augmented_fit_of(const StoredModel& model, const std::string& role);
// The kind of a model with additions: quantile, log_response, bcf, ordinal, nonparametric_errors, heteroskedastic, random_intercepts, linear_part or (none of these: a censored fit)
// censored, the first that applies
ModelKind augmented_kind(const AugmentedFit& fit);

// N(0, 1) given a <= X <= b (a < b, either may be infinite)
double truncated_standard_normal(Rng& rng, double a, double b);
// exp(-x) - 1 for x >= 0, accurate for small x
double expm1_negative(double x);
// log P(exp(c_lower) < T <= exp(c_upper)) for T ~ Exp(exp(eta)); c_lower may be -INF and c_upper INF
double ln_cloglog_mass(double c_lower, double c_upper, double eta);
// log(Phi(b) - Phi(a)) for a < b, accurate in both tails
double ln_normal_mass(double a, double b);

}  // namespace bart

#endif
