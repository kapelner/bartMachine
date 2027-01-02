#ifndef BARTMACHINE_DPM_H
#define BARTMACHINE_DPM_H

#include "bart_core.h"

#include "bart_checks.h"
#include "bart_rng.h"

#include <map>

namespace bart {

// Nonparametric errors (DPMBART: George, Laud, Logan, McCulloch and Sparapani 2019): the errors of a regression are a Dirichlet-process mixture of
// normals. On the scale of the transformed response
//
//   y*_i = f(x_i) + e_i,  e_i | mu_i, sigma_i^2 ~ N(mu_i, sigma_i^2),  (mu_i, sigma_i^2) | G ~ G,  G ~ DP(alpha, G_0),
//   G_0:  sigma^2 ~ nu lambda / chi^2_nu,  mu | sigma^2 ~ N(0, sigma^2 / kappa).
//
// Records that share their mean and variance form a cluster. Only f plus the mean of the errors is identified. What a model reports as its regression
// function is E(y | x) in every draw, f(x) plus the mean of the errors in that draw, and its errors have the mean 0.

// The prior. NaN: chosen from the data by resolve(), as in the paper
struct ErrorPrior {
  bool on = false;
  double nu = 10, q = 0.95;       // lambda: P(sigma^2 < the prior estimate of sigma^2) = q
  double mean_scale = 10;         // kappa: largest_residual = mean_scale sqrt(lambda / kappa), the scale of the t distribution that mu has under G_0
  double largest_residual = NaN;  // the largest absolute residual of the linear regression, on the scale of y*; NaN: of the mean of y*
  double lambda = NaN, kappa = NaN;
  double concentration = NaN;     // alpha; NaN: sampled, with a prior proportional to (1 - (alpha - alpha_min) / (alpha_max - alpha_min))^power
  double most_clusters = NaN;     // alpha_min and alpha_max make 1 and this many clusters about the most likely number (NaN: a tenth of the records)
  double power = 0.5;
  bool keep_labels = false;       // for checks of the sampler: the kept samples have the cluster of every record too

  void check() const;  // throws std::invalid_argument
  // Fills in lambda, kappa and most_clusters
  void resolve(const std::vector<double>& y_trans, double sample_var_y);
};

// What the kept samples record of the errors, on the scale of the transformed response: all that the distribution of a new error needs. Given the
// clusters of N records, of sizes c_j, and alpha, a new error is from N(mu_j, sigma_j^2) with probability c_j / (N + alpha), and with probability
// alpha / (N + alpha) from a new cluster: from G_0 mixed over mu and sigma^2, a t distribution with nu degrees of freedom around 0 with the squared
// scale lambda (kappa + 1) / kappa. Nothing is truncated.
struct ErrorDraws {
  double nu = NaN, lambda = NaN, kappa = NaN;
  int num_records = 0;                // N; 0: the errors are normal, and all else is empty
  std::vector<double> concentration;  // alpha of every sample
  std::vector<int> num_clusters;      // of every sample
  std::vector<double> clusters;       // size, mean and variance of every cluster, sample after sample
  std::vector<int> labels;            // with ErrorPrior::keep_labels: N per sample, 0-based in the order of the clusters

  bool any() const { return num_records > 0; }
  void append(const ErrorDraws& more);
  void check(int num_samples) const;  // throws std::invalid_argument unless everything fits together
  double new_cluster_variance() const { return lambda * nu / (nu - 2) * (1 + 1 / kappa); }
  double new_cluster_scale() const { return std::sqrt(lambda * (1 + 1 / kappa)); }
  std::vector<double> means() const;  // of the errors, one per sample
  // the same of one sample, whose clusters begin at number `first` of clusters, which moves on to those of the next sample
  double mean_of(std::size_t sample, std::size_t& first) const;
};
// The numbers of the model file ("error_base": nu, lambda, kappa, N; "error_concentration"; "error_num_clusters"; "error_clusters") and back. The way
// back checks everything, so that a damaged file cannot make anything read outside of its memory; without any of the names the errors are normal
void store_error_draws(const ErrorDraws& errors, std::map<std::string, std::vector<double>>& numbers);
ErrorDraws error_draws_of(const std::map<std::string, std::vector<double>>& numbers, int num_samples);

// The steps of the errors given the trees: a Metropolis-Hastings step that splits a cluster or merges two (the sequentially allocated proposal of Dahl 2005),
// the cluster of every record in turn (Neal 2000, algorithm 3), both with the means and variances integrated out, then the means and variances, then alpha (on a
// grid of 100 values). Without the first, moving one record at a time hardly ever splits a cluster of many records: with two well-separated modes and 1000 records the
// chains stayed at one cluster (calibration/dpm_errors). An update costs the number of records times the number of clusters
class ErrorMixture {
 public:
  ErrorMixture(const ErrorPrior& resolved_prior, int n);
  void start(Rng& rng);  // one cluster around 0
  void update(Rng& rng, const std::vector<double>& errors);
  int num_clusters() const { return static_cast<int>(size_.size()); }
  double mean_of(int record) const { return mean_[at_[label_[record]]]; }
  double variance_of(int record) const { return variance_[at_[label_[record]]]; }
  double variance() const;  // of a new error
  void record(ErrorDraws& draws) const;

 private:
  struct Group {  // records of a proposal
    int size = 0;
    double sum = 0, squares = 0;
    void add(double e) { size++, sum += e, squares += e * e; }
  };
  double predictive_constant(int size);
  double ln_weight(const Group& g, double e);    // log of the size times the predictive density of e, but for a constant
  double ln_marginal(const Group& g) const;      // of the group's errors, but for factors (2 pi)^(-size / 2)
  void split_or_merge(Rng& rng, const std::vector<double>& errors);
  int free_slot();
  void refresh(int c);
  void add_cluster(int slot);
  void remove_cluster(int c);
  void sample_concentration(Rng& rng);

  const ErrorPrior prior_;
  const int n_;
  // of cluster c = 0, ..., num_clusters() - 1, one after the other
  std::vector<int> size_, slot_;
  std::vector<double> sum_, squares_;                               // of the errors
  std::vector<double> posterior_mean_, posterior_rate_;             // of mu; nu lambda plus the squares
  std::vector<double> ln_factor_, exponent_, inverse_scale_;        // of the predictive density of another record, with the cluster's size
  std::vector<double> mean_, variance_;
  // a record knows the slot of its cluster, whose number changes when another cluster is removed
  std::vector<int> label_, at_, free_slots_;
  std::vector<double> predictive_constants_;                        // by size; NaN: not needed yet
  std::vector<double> work_;
  std::vector<int> members_;                                        // of split_or_merge
  std::vector<char> second_;
  double concentration_ = 1;
  std::vector<double> grid_, ln_grid_, ln_grid_prior_;              // of alpha: with the factors that do not depend on the number of clusters
};

// P(T <= t) for Student's t distribution
double student_t_cdf(double t, double nu);
// Its p quantile, 0 < p < 1, by bisection to the precision of a double
double student_t_quantile(double p, double nu);

// Central intervals of level conf for the response at n rows: the quantiles of the equal mixture over the samples s of means[i, s] (n x num_samples, column-
// major, on the scale of the response: E(y | x)) plus an error of sample s, whose mean is 0. n x 2 (column-major). range: that of the response
std::vector<double> error_mixture_intervals(const ErrorDraws& errors, const std::vector<double>& means, int n, double range, double conf, int num_cores);

// The distribution function and the log density of the same mixture at the response y of every row (bart_checks.h)
PredictiveScores error_mixture_scores(const ErrorDraws& errors, const std::vector<double>& means, const std::vector<double>& y, double range, int num_cores, bool joint = false);

// n x min(R, num_samples) new responses, from evenly spaced samples (spaced_draws): means plus an error of the sample's distribution, drawn one after the other
std::vector<double> error_mixture_replicates(const ErrorDraws& errors, const std::vector<double>& means, int n, double range, int R, std::int32_t seed);

// The density of the errors, on the scale of the response, at the points of a grid (empty: 201 points between the 0.001 and the 0.999 quantile)
struct ErrorDensity {
  std::vector<double> grid;
  std::vector<double> draws;      // grid x num_samples
  std::vector<double> mean;       // over the samples: the predictive density of an error
  std::vector<double> intervals;  // grid x 2: central credible intervals of level conf (type-7 quantiles)
};
ErrorDensity error_density(const ErrorDraws& errors, std::vector<double> grid, double range, double conf, int num_cores);

}  // namespace bart

#endif
