#include "bart_core.h"
#include "bart_dpm.h"

#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"

#include <algorithm>
#include <stdexcept>

namespace bart {

namespace {

const double DPM_EULER_GAMMA = 0.57721566490153286;
const double DPM_LN_PI = 1.1447298858494002;
const int DPM_GRID = 100;

void require_errors(bool ok, const char* message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}
bool positive_finite(double v) { return v > 0 && !std::isinf(v); }

// Numbers in proportion to their logarithms, the largest 1; returns their sum
double exps_of_logs(std::vector<double>& ln, int num) {
  double most = -INF;
  for (int k = 0; k < num; k++) {
    most = std::max(most, ln[k]);
  }
  for (int k = 0; k < num; k++) {
    ln[k] -= most;
  }
  kernels().exps(ln.data(), ln.data(), num);
  double total = 0;
  for (int k = 0; k < num; k++) {
    total += ln[k];
  }
  return total;
}

int draw_in_proportion(Rng& rng, const std::vector<double>& weight, int num, double total) {
  double u = rng.uniform() * total;
  for (int k = 0; k < num - 1; k++) {
    u -= weight[k];
    if (u < 0) {
      return k;
    }
  }
  return num - 1;
}

}  // namespace

// ---------------------------------------------------------------------------------------------------------------------
// The prior and the draws

void ErrorPrior::check() const {
  require_errors(nu > 2 && !std::isinf(nu), "the errors' prior needs nu > 2 (the errors have no variance otherwise)");
  require_errors(q > 0 && q < 1, "the errors' prior needs 0 < q < 1");
  require_errors(positive_finite(mean_scale), "the errors' prior needs a positive mean_scale");
  require_errors(std::isnan(largest_residual) || (largest_residual >= 0 && !std::isinf(largest_residual)), "the largest residual must not be negative");
  require_errors((std::isnan(lambda) || positive_finite(lambda)) && (std::isnan(kappa) || positive_finite(kappa)), "lambda and kappa of the errors must be positive");
  require_errors(std::isnan(concentration) || positive_finite(concentration), "the concentration of the Dirichlet process must be positive");
  require_errors(std::isnan(most_clusters) || (most_clusters >= 2 && !std::isinf(most_clusters)), "the prior of the number of clusters needs a maximum of at least 2");
  require_errors(power >= 0 && !std::isinf(power), "the power of the prior of the concentration must not be negative");
}

void ErrorPrior::resolve(const std::vector<double>& y_trans, double sample_var_y) {
  check();
  if (std::isnan(lambda)) {
    lambda = chisq_quantile(1 - q, nu) / nu * sample_var_y;
    require_errors(lambda >= std::numeric_limits<double>::min(), "the errors' prior is degenerate with this nu and q: use a larger nu or a smaller q");
  }
  if (std::isnan(kappa)) {
    double largest = largest_residual;
    if (std::isnan(largest)) {
      double mean = 0;
      for (double v : y_trans) {
        mean += v;
      }
      mean /= static_cast<double>(y_trans.size());
      largest = 0;
      for (double v : y_trans) {
        largest = std::max(largest, std::fabs(v - mean));
      }
    }
    largest = std::max(largest, std::sqrt(sample_var_y));  // a linear model that fits exactly leaves none
    kappa = mean_scale * mean_scale * lambda / (largest * largest);
  }
  if (std::isnan(most_clusters)) {
    most_clusters = std::max(2.0, std::floor(0.1 * static_cast<double>(y_trans.size())));
  }
}

void ErrorDraws::append(const ErrorDraws& more) {
  if (!more.any()) {
    return;
  }
  nu = more.nu, lambda = more.lambda, kappa = more.kappa, num_records = more.num_records;
  concentration.insert(concentration.end(), more.concentration.begin(), more.concentration.end());
  num_clusters.insert(num_clusters.end(), more.num_clusters.begin(), more.num_clusters.end());
  clusters.insert(clusters.end(), more.clusters.begin(), more.clusters.end());
  labels.insert(labels.end(), more.labels.begin(), more.labels.end());
}

void ErrorDraws::check(int num_samples) const {
  const char* const wrong = "the draws of the error distribution do not fit the model";
  if (!any()) {
    require_errors(num_records == 0 && concentration.empty() && num_clusters.empty() && clusters.empty(), wrong);
    return;
  }
  require_errors(nu > 2 && !std::isinf(nu) && positive_finite(lambda) && positive_finite(kappa), wrong);
  require_errors(num_samples >= 1 && concentration.size() == static_cast<std::size_t>(num_samples) && num_clusters.size() == concentration.size(), wrong);
  const std::size_t all = clusters.size() / 3;
  require_errors(clusters.size() % 3 == 0, wrong);
  std::size_t at = 0;
  for (int s = 0; s < num_samples; s++) {
    require_errors(positive_finite(concentration[s]) && num_clusters[s] >= 1 && num_clusters[s] <= num_records &&
                       static_cast<std::size_t>(num_clusters[s]) <= all - at, wrong);
    double records = 0;
    for (int j = 0; j < num_clusters[s]; j++, at++) {
      const double* c = clusters.data() + 3 * at;
      require_errors(c[0] >= 1 && c[0] <= num_records && c[0] == std::floor(c[0]) && std::isfinite(c[1]) && positive_finite(c[2]), wrong);
      records += c[0];
    }
    require_errors(records == num_records, wrong);
  }
  require_errors(at == all, wrong);
}

std::vector<double> ErrorDraws::means() const {
  std::vector<double> out;
  out.reserve(num_clusters.size());
  std::size_t first = 0;
  for (std::size_t s = 0; s < num_clusters.size(); s++) {
    out.push_back(mean_of(s, first));
  }
  return out;
}

double ErrorDraws::mean_of(std::size_t sample, std::size_t& first) const {
  double sum = 0;
  for (int j = 0; j < num_clusters[sample]; j++, first += 3) {
    sum += clusters[first] * clusters[first + 1];
  }
  return sum / (num_records + concentration[sample]);
}

void store_error_draws(const ErrorDraws& errors, std::map<std::string, std::vector<double>>& numbers) {
  if (!errors.any()) {
    return;
  }
  numbers["error_base"] = {errors.nu, errors.lambda, errors.kappa, static_cast<double>(errors.num_records)};
  numbers["error_concentration"] = errors.concentration;
  numbers["error_num_clusters"] = std::vector<double>(errors.num_clusters.begin(), errors.num_clusters.end());
  numbers["error_clusters"] = errors.clusters;
}

ErrorDraws error_draws_of(const std::map<std::string, std::vector<double>>& numbers, int num_samples) {
  ErrorDraws out;
  const char* const names[] = {"error_base", "error_concentration", "error_num_clusters", "error_clusters"};
  int found = 0;
  for (const char* name : names) {
    found += static_cast<int>(numbers.count(name));
  }
  if (found == 0) {
    return out;
  }
  require_errors(found == 4, "the model has only some of the numbers of its error distribution");
  const std::vector<double>& base = numbers.at(names[0]);
  const auto count = [](double v) {
    require_errors(v >= 1 && v <= std::numeric_limits<int>::max() && v == std::floor(v), "a count of the error distribution is not a positive integer");
    return static_cast<int>(v);
  };
  require_errors(base.size() == 4, "\"error_base\" must have 4 numbers");
  out.nu = base[0], out.lambda = base[1], out.kappa = base[2], out.num_records = count(base[3]);
  out.concentration = numbers.at(names[1]);
  for (double v : numbers.at(names[2])) {
    out.num_clusters.push_back(count(v));
  }
  out.clusters = numbers.at(names[3]);
  out.check(num_samples);
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// The sampler. With c records in a cluster, whose errors have the sum s and the sum of squares q: kappa_c = kappa + c, nu_c = nu + c, the posterior mean of mu is
// m = s / kappa_c, and sigma^2 ~ InvGamma(nu_c / 2, R / 2) with R = nu lambda + q - s^2 / kappa_c. The predictive density of another error e is
// Gamma((nu_c + 1) / 2) / Gamma(nu_c / 2) (pi R (kappa_c + 1) / kappa_c)^(-1/2) (1 + kappa_c (e - m)^2 / ((kappa_c + 1) R))^(-(nu_c + 1) / 2).

ErrorMixture::ErrorMixture(const ErrorPrior& resolved_prior, int n)
    : prior_(resolved_prior), n_(n), label_(static_cast<std::size_t>(n), 0), predictive_constants_(static_cast<std::size_t>(n) + 1, NaN) {
  prior_.check();
  require_errors(n >= 1 && !std::isnan(prior_.lambda) && !std::isnan(prior_.kappa), "the errors' prior is incomplete");
  if (!std::isnan(prior_.concentration)) {
    concentration_ = prior_.concentration;
    return;
  }
  // The prior of alpha of the paper, which is that of Rossi's bayesm: the closed forms exp(digamma(I) - log(gamma + log n)) for the alpha with which I is about
  // the most likely number of clusters. digamma(I) = 1 + 1/2 + ... + 1 / (I - 1) - gamma for an integer
  require_errors(!std::isnan(prior_.most_clusters), "the errors' prior is incomplete");
  const double divisor = DPM_EULER_GAMMA + portable_log(static_cast<double>(n));
  const double least = portable_exp(-DPM_EULER_GAMMA) / divisor;
  double digamma = -DPM_EULER_GAMMA;
  for (int i = 1; i < std::min(prior_.most_clusters, static_cast<double>(std::max(2, n))); i++) {
    digamma += 1.0 / i;
  }
  const double most = portable_exp(digamma) / divisor;
  for (int g = 0; g < DPM_GRID; g++) {  // the end of the grid has the prior probability 0
    const double share = static_cast<double>(g) / DPM_GRID;
    const double alpha = least + share * (most - least);
    grid_.push_back(alpha);
    ln_grid_.push_back(portable_log(alpha));
    ln_grid_prior_.push_back(prior_.power * portable_log(1 - share) + log_gamma(alpha) - log_gamma(alpha + n));
  }
}

void ErrorMixture::sample_concentration(Rng& rng) {
  if (grid_.empty()) {
    return;
  }
  work_.resize(std::max(work_.size(), grid_.size()));
  for (int g = 0; g < DPM_GRID; g++) {
    work_[g] = ln_grid_prior_[g] + num_clusters() * ln_grid_[g];
  }
  const double total = exps_of_logs(work_, DPM_GRID);
  concentration_ = grid_[draw_in_proportion(rng, work_, DPM_GRID, total)];
}

// log(Gamma((nu_c + 1) / 2) / Gamma(nu_c / 2)) for a cluster of so many records
double ErrorMixture::predictive_constant(int size) {
  double& known = predictive_constants_[size];
  if (std::isnan(known)) {
    known = log_gamma((prior_.nu + size + 1) / 2) - log_gamma((prior_.nu + size) / 2);
  }
  return known;
}

// What follows from the size and the sums of cluster c
void ErrorMixture::refresh(int c) {
  const double kappa = prior_.kappa + size_[c], nu = prior_.nu + size_[c], prior_rate = prior_.nu * prior_.lambda;
  posterior_mean_[c] = sum_[c] / kappa;
  posterior_rate_[c] = prior_rate + std::max(0.0, squares_[c] - sum_[c] * posterior_mean_[c]);  // the difference is not negative but for rounding
  const double spread = posterior_rate_[c] * (kappa + 1) / kappa;
  ln_factor_[c] = predictive_constant(size_[c]) + portable_log(size_[c] / std::sqrt(spread));
  exponent_[c] = (nu + 1) / 2;
  inverse_scale_[c] = 1 / spread;
}

void ErrorMixture::add_cluster(int slot) {
  at_[slot] = num_clusters();
  slot_.push_back(slot);
  size_.push_back(0);
  for (std::vector<double>* v : {&sum_, &squares_, &posterior_mean_, &posterior_rate_, &ln_factor_, &exponent_, &inverse_scale_, &mean_, &variance_}) {
    v->push_back(0);
  }
}

// The last cluster takes the place of cluster c
void ErrorMixture::remove_cluster(int c) {
  free_slots_.push_back(slot_[c]);
  at_[slot_.back()] = c;
  slot_[c] = slot_.back();
  slot_.pop_back();
  size_[c] = size_.back();
  size_.pop_back();
  for (std::vector<double>* v : {&sum_, &squares_, &posterior_mean_, &posterior_rate_, &ln_factor_, &exponent_, &inverse_scale_, &mean_, &variance_}) {
    (*v)[c] = v->back();
    v->pop_back();
  }
}

int ErrorMixture::free_slot() {
  if (free_slots_.empty()) {
    at_.push_back(0);
    return static_cast<int>(at_.size()) - 1;
  }
  const int slot = free_slots_.back();
  free_slots_.pop_back();
  return slot;
}

double ErrorMixture::ln_weight(const Group& g, double e) {
  const double kappa = prior_.kappa + g.size, m = g.sum / kappa;
  const double spread = (prior_.nu * prior_.lambda + std::max(0.0, g.squares - g.sum * m)) * (kappa + 1) / kappa;
  return predictive_constant(g.size) + portable_log(g.size / std::sqrt(spread)) - (prior_.nu + g.size + 1) / 2 * portable_log(1 + (e - m) * (e - m) / spread);
}

double ErrorMixture::ln_marginal(const Group& g) const {
  const double kappa = prior_.kappa + g.size, a = prior_.nu / 2, b = prior_.nu * prior_.lambda / 2;
  const double rate = b + std::max(0.0, g.squares - g.sum * g.sum / kappa) / 2;
  return a * portable_log(b) - log_gamma(a) + log_gamma(a + 0.5 * g.size) - (a + 0.5 * g.size) * portable_log(rate) + 0.5 * portable_log(prior_.kappa / kappa);
}

// Two records are drawn. If they share a cluster, it is proposed to split it: each starts a part, to which the other records of the cluster are added one by one
// in a random order, in proportion to the parts' sizes times their predictive densities. If they do not, it is proposed to merge their clusters; the reverse
// proposal's probability is that of such a sequence that ends in the clusters as they are.
void ErrorMixture::split_or_merge(Rng& rng, const std::vector<double>& errors) {
  if (n_ < 2) {
    return;
  }
  const int i = static_cast<int>(rng.uniform() * n_);
  int j = static_cast<int>(rng.uniform() * (n_ - 1));
  j += j >= i ? 1 : 0;
  const int slot_i = label_[i], slot_j = label_[j];
  const bool split = slot_i == slot_j;
  members_.clear();
  for (int r = 0; r < n_; r++) {
    if (r != i && r != j && (label_[r] == slot_i || label_[r] == slot_j)) {
      members_.push_back(r);
    }
  }
  for (int k = static_cast<int>(members_.size()) - 1; k > 0; k--) {
    std::swap(members_[k], members_[static_cast<int>(rng.uniform() * (k + 1))]);
  }
  second_.resize(members_.size());
  Group first, second, all;
  first.add(errors[i]), second.add(errors[j]), all.add(errors[i]), all.add(errors[j]);
  double ln_proposal = 0;
  for (std::size_t k = 0; k < members_.size(); k++) {
    const double e = errors[members_[k]];
    const double d = ln_weight(second, e) - ln_weight(first, e);  // the log odds of the second part
    const bool to_second = split ? portable_log(1 / rng.uniform() - 1) < d : label_[members_[k]] == slot_j;
    const double against = to_second ? -d : d;
    ln_proposal -= against > 30 ? against + portable_exp(-against) : portable_log1p(portable_exp(against));
    second_[k] = to_second ? 1 : 0;
    (to_second ? second : first).add(e);
    all.add(e);
  }
  // of the state with two clusters over that with one, and over the probability of proposing it
  const double ln_ratio = portable_log(concentration_) + log_gamma(first.size) + log_gamma(second.size) - log_gamma(all.size) + ln_marginal(first) +
                          ln_marginal(second) - ln_marginal(all) - ln_proposal;
  if (!(portable_log(rng.uniform()) < (split ? ln_ratio : -ln_ratio))) {
    return;
  }
  const auto becomes = [&](int c, const Group& g) {
    size_[c] = g.size, sum_[c] = g.sum, squares_[c] = g.squares;
    refresh(c);
  };
  if (split) {
    const int slot = free_slot();
    add_cluster(slot);
    label_[j] = slot;
    for (std::size_t k = 0; k < members_.size(); k++) {
      if (second_[k] != 0) {
        label_[members_[k]] = slot;
      }
    }
    becomes(at_[slot_i], first);
    becomes(at_[slot], second);
  } else {
    label_[j] = slot_i;
    for (int r : members_) {
      label_[r] = slot_i;
    }
    remove_cluster(at_[slot_j]);
    becomes(at_[slot_i], all);
  }
}

void ErrorMixture::start(Rng& rng) {
  at_.assign(1, 0);
  add_cluster(0);
  size_[0] = n_;
  variance_[0] = rng.inverse_gamma(prior_.nu / 2, 2 / (prior_.nu * prior_.lambda));
  sample_concentration(rng);
}

void ErrorMixture::update(Rng& rng, const std::vector<double>& errors) {
  if (errors.size() != label_.size() || size_.empty()) {
    throw std::invalid_argument("the errors have the wrong length");
  }
  const auto sums_afresh = [&]() {  // so that rounding errors do not add up from one iteration to the next
    std::fill(sum_.begin(), sum_.end(), 0.0);
    std::fill(squares_.begin(), squares_.end(), 0.0);
    for (int i = 0; i < n_; i++) {
      const int c = at_[label_[i]];
      sum_[c] += errors[i];
      squares_[c] += errors[i] * errors[i];
    }
    for (int c = 0; c < num_clusters(); c++) {
      refresh(c);
    }
  };
  sums_afresh();
  split_or_merge(rng, errors);
  const Kernels& kernel = kernels();
  const double new_spread = prior_.nu * prior_.lambda * (prior_.kappa + 1) / prior_.kappa;
  const double new_ln_factor = predictive_constant(0) + portable_log(concentration_ / std::sqrt(new_spread));
  const double new_exponent = (prior_.nu + 1) / 2, new_inverse_scale = 1 / new_spread;
  for (int i = 0; i < n_; i++) {
    const double e = errors[i];
    const int from = at_[label_[i]];
    if (--size_[from] == 0) {
      remove_cluster(from);
    } else {
      sum_[from] -= e;
      squares_[from] -= e * e;
      refresh(from);
    }
    const int num = num_clusters();
    if (work_.size() <= static_cast<std::size_t>(num)) {
      work_.resize(2 * static_cast<std::size_t>(num) + 2);
    }
    for (int c = 0; c < num; c++) {
      const double d = e - posterior_mean_[c];
      work_[c] = 1 + inverse_scale_[c] * (d * d);
    }
    work_[num] = 1 + new_inverse_scale * (e * e);
    kernel.logs(work_.data(), work_.data(), num + 1);
    for (int c = 0; c < num; c++) {
      work_[c] = ln_factor_[c] - exponent_[c] * work_[c];
    }
    work_[num] = new_ln_factor - new_exponent * work_[num];
    const double total = exps_of_logs(work_, num + 1);
    const int to = draw_in_proportion(rng, work_, num + 1, total);
    if (to == num) {
      add_cluster(free_slot());
    }
    label_[i] = slot_[to];
    size_[to]++;
    sum_[to] += e;
    squares_[to] += e * e;
    refresh(to);
  }
  sums_afresh();
  for (int c = 0; c < num_clusters(); c++) {
    variance_[c] = rng.inverse_gamma((prior_.nu + size_[c]) / 2, 2 / posterior_rate_[c]);
    mean_[c] = rng.normal(posterior_mean_[c], variance_[c] / (prior_.kappa + size_[c]));
  }
  sample_concentration(rng);
}

double ErrorMixture::variance() const {
  const double records = n_ + concentration_;
  double mean = 0, second = concentration_ * (prior_.lambda * prior_.nu / (prior_.nu - 2) * (1 + 1 / prior_.kappa));
  for (int c = 0; c < num_clusters(); c++) {
    mean += size_[c] * mean_[c];
    second += size_[c] * (variance_[c] + mean_[c] * mean_[c]);
  }
  mean /= records;
  return second / records - mean * mean;
}

void ErrorMixture::record(ErrorDraws& draws) const {
  draws.nu = prior_.nu, draws.lambda = prior_.lambda, draws.kappa = prior_.kappa, draws.num_records = n_;
  draws.concentration.push_back(concentration_);
  draws.num_clusters.push_back(num_clusters());
  for (int c = 0; c < num_clusters(); c++) {
    draws.clusters.insert(draws.clusters.end(), {static_cast<double>(size_[c]), mean_[c], variance_[c]});
  }
  if (prior_.keep_labels) {
    for (int slot : label_) {
      draws.labels.push_back(at_[slot]);
    }
  }
}

// ---------------------------------------------------------------------------------------------------------------------
// The distribution of a new error

namespace {

// The regularized incomplete beta function I_x(a, b) by its continued fraction (Lentz's method), for x < (a + 1) / (a + b + 2). ln_factor: -log B(a, b)
double beta_fraction(double a, double b, double x, double ln_factor) {
  const double tiny = 1e-300;
  double c = 1, d = 1 - (a + b) * x / (a + 1);
  d = 1 / (std::fabs(d) < tiny ? tiny : d);
  double h = d;
  for (int m = 1; m <= 1000; m++) {
    const double even = m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m));
    d = 1 + even * d, c = 1 + even / c;
    d = 1 / (std::fabs(d) < tiny ? tiny : d), c = std::fabs(c) < tiny ? tiny : c;
    h *= d * c;
    const double odd = -(a + m) * (a + b + m) * x / ((a + 2 * m) * (a + 2 * m + 1));
    d = 1 + odd * d, c = 1 + odd / c;
    d = 1 / (std::fabs(d) < tiny ? tiny : d), c = std::fabs(c) < tiny ? tiny : c;
    const double change = d * c;
    h *= change;
    if (std::fabs(change - 1) < 1e-15) {
      break;
    }
  }
  return portable_exp(a * portable_log(x) + b * portable_log1p(-x) + ln_factor) * h / a;
}

// -log B(nu / 2, 1 / 2)
double ln_t_factor(double nu) { return log_gamma(nu / 2 + 0.5) - log_gamma(nu / 2) - 0.5 * DPM_LN_PI; }

double t_cdf(double t, double nu, double ln_factor) {
  if (std::isinf(t)) {
    return t > 0 ? 1 : 0;
  }
  const double square = t * t, share = nu / (nu + square);
  if (nu <= 100 && nu == 2 * std::floor(nu / 2)) {  // a finite sum for an even nu
    double term = 1, sum = 1;
    for (int k = 1; k < nu / 2; k++) {
      term *= share * (2 * k - 1) / (2 * k);
      sum += term;
    }
    return 0.5 + 0.5 * sum * (t / std::sqrt(nu + square));
  }
  // twice the upper tail beyond |t| is I_share(nu / 2, 1 / 2)
  const double other = square / (nu + square);
  const double tails = other == 0 ? 1 : share < (nu / 2 + 1) / (nu / 2 + 2.5) ? beta_fraction(nu / 2, 0.5, share, ln_factor)
                                            : 1 - beta_fraction(0.5, nu / 2, other, ln_factor);
  return t > 0 ? 1 - tails / 2 : tails / 2;
}

}  // namespace

double student_t_cdf(double t, double nu) { return t_cdf(t, nu, ln_t_factor(nu)); }

double student_t_quantile(double p, double nu) {
  if (!(p > 0 && p < 1 && nu > 0)) {
    return NaN;
  }
  if (p < 0.5) {
    return -student_t_quantile(1 - p, nu);
  }
  double low = 0, high = 1;
  while (student_t_cdf(high, nu) < p && high < 1e300) {
    high *= 2;
  }
  for (int i = 0; i < 200; i++) {
    const double middle = low + (high - low) / 2;
    if (!(middle > low && middle < high)) {
      break;
    }
    if (student_t_cdf(middle, nu) < p) {
      low = middle;
    } else {
      high = middle;
    }
  }
  return high;
}

namespace {

// The distributions of a new error of every sample on the scale of the response, each with the mean 0, as one list of normals and one of t distributions. The
// weights are those in the equal mixture over the samples
struct ErrorComponents {
  std::vector<int> sample;                       // of a normal
  std::vector<double> weight, mean, precision;   // of a normal; precision: 1 / its standard deviation
  std::vector<double> new_weight, new_mean;      // of the t distribution of each sample
  double new_scale, nu, variance = 0;            // variance: of the mixture

  ErrorComponents(const ErrorDraws& errors, double range) : new_scale(errors.new_cluster_scale() * range), nu(errors.nu) {
    const std::vector<double> means = errors.means();
    const int samples = static_cast<int>(means.size());
    const double* c = errors.clusters.data();
    const double new_variance = errors.new_cluster_variance() * range * range;
    for (int s = 0; s < samples; s++) {
      const double each = 1 / ((errors.num_records + errors.concentration[s]) * samples);
      for (int j = 0; j < errors.num_clusters[s]; j++, c += 3) {
        sample.push_back(s);
        weight.push_back(c[0] * each);
        mean.push_back((c[1] - means[s]) * range);
        precision.push_back(1 / (std::sqrt(c[2]) * range));
        variance += weight.back() * (c[2] * range * range + mean.back() * mean.back());
      }
      new_weight.push_back(errors.concentration[s] * each);
      new_mean.push_back(-means[s] * range);
      variance += new_weight.back() * (new_variance + new_mean.back() * new_mean.back());
    }
  }
};

}  // namespace

std::vector<double> error_mixture_intervals(const ErrorDraws& errors, const std::vector<double>& means, int n, double range, double conf, int num_cores) {
  const int samples = static_cast<int>(errors.num_clusters.size());
  errors.check(samples);
  if (!errors.any() || means.size() != static_cast<std::size_t>(n) * samples || !(conf > 0 && conf < 1) || !positive_finite(range)) {
    throw std::invalid_argument("error mixture intervals: wrong sizes or level");
  }
  if (range < 1e-100 || range > 1e100) {  // squares would underflow or overflow: on a scale of about 1, by a power of 2 and so without rounding
    int power;
    const double scaled_range = std::frexp(range, &power);
    std::vector<double> scaled(means);
    for (double& m : scaled) {
      m = std::ldexp(m, -power);
    }
    std::vector<double> ends = error_mixture_intervals(errors, scaled, n, scaled_range, conf, num_cores);
    for (double& end : ends) {
      end = std::ldexp(end, power);
    }
    return ends;
  }
  const ErrorComponents all(errors, range);
  const int num = static_cast<int>(all.weight.size());
  const double ln_factor = ln_t_factor(errors.nu);
  std::vector<double> out(static_cast<std::size_t>(n) * 2);
  parallel_blocks(n, num_cores, [&]() {
    return [&, center = std::vector<double>(num), z = std::vector<double>(num)](int i) mutable {
      double shift = 0;
      const auto of_sample = [&](int s) { return means[static_cast<std::size_t>(s) * n + i] - shift; };
      double mean = 0, square = 0;
      for (int s = 0; s < samples; s++) {
        mean += of_sample(s);
      }
      mean /= samples;
      for (int s = 0; s < samples; s++) {
        square += (of_sample(s) - mean) * (of_sample(s) - mean);
      }
      const double sd = std::sqrt(all.variance + square / samples);
      if (std::fabs(mean) > 1e7 * sd) {  // the tolerance below is relative to the numbers, which are then far larger than the width
        shift = mean;
        mean = 0;
      }
      for (int k = 0; k < num; k++) {
        center[k] = of_sample(all.sample[k]) + all.mean[k];
      }
      const auto cdf = [&](double y) {
        for (int k = 0; k < num; k++) {
          z[k] = (y - center[k]) * all.precision[k];
        }
        kernels().normal_cdfs_unclamped(z.data(), z.data(), num);
        double sum = kernels().dot(all.weight.data(), z.data(), num);
        for (int s = 0; s < samples; s++) {
          sum += all.new_weight[s] * t_cdf((y - of_sample(s) - all.new_mean[s]) / all.new_scale, all.nu, ln_factor);
        }
        return sum;
      };
      for (int e = 0; e < 2; e++) {
        const double p = e == 0 ? (1 - conf) / 2 : (1 + conf) / 2;
        // a bracket around the quantile, then the Illinois method (the false position, with the value at an end that stays halved)
        double a = mean + sd * normal_quantile(p), f_a = cdf(a) - p, b = a, f_b = f_a;
        for (double step = 0.25 * sd; f_b != 0 && (f_a < 0) == (f_b < 0) && step > 0 && step < 1e300; step *= 2) {
          a = b, f_a = f_b;
          b = a + (f_a < 0 ? step : -step);
          f_b = cdf(b) - p;
        }
        for (int iter = 0; iter < 200 && f_b != 0 && std::fabs(b - a) > 1e-11 * (sd + std::fabs(b)); iter++) {
          double y = iter < 60 ? b - f_b * (b - a) / (f_b - f_a) : 0.5 * (a + b);
          if (!(y > std::min(a, b) && y < std::max(a, b))) {
            y = 0.5 * (a + b);
          }
          const double f = cdf(y) - p;
          if (f == 0) {
            b = y, f_b = f;
            break;
          }
          if ((f < 0) == (f_b < 0)) {
            f_a *= 0.5;
          } else {
            a = b, f_a = f_b;
          }
          b = y, f_b = f;
        }
        out[static_cast<std::size_t>(e) * n + i] = b + shift;
      }
    };
  });
  return out;
}

PredictiveScores error_mixture_scores(const ErrorDraws& errors, const std::vector<double>& means, const std::vector<double>& y, double range, int num_cores, bool joint) {
  const int samples = static_cast<int>(errors.num_clusters.size()), n = static_cast<int>(y.size());
  errors.check(samples);
  if (!errors.any() || means.size() != y.size() * samples || !positive_finite(range)) {
    throw std::invalid_argument("error mixture scores: wrong sizes");
  }
  const ErrorComponents all(errors, range);
  const int num = static_cast<int>(all.weight.size());
  const double ln_factor = ln_t_factor(all.nu);
  const double normal_constant = portable_exp(-0.5 * (DPM_LN_PI + portable_log(2.0)));
  const double ln_t = log_gamma((all.nu + 1) / 2) - log_gamma(all.nu / 2) - 0.5 * (DPM_LN_PI + portable_log(all.nu)) - portable_log(all.new_scale);
  PredictiveScores out(n);
  parallel_blocks(n, num_cores, [&]() {
    return [&](int i) {
      double cdf = 0, density = 0;
      for (int k = 0; k < num; k++) {
        const double z = (y[i] - means[static_cast<std::size_t>(all.sample[k]) * n + i] - all.mean[k]) * all.precision[k];
        cdf += all.weight[k] * normal_cdf_unclamped(z);
        density += all.weight[k] * all.precision[k] * normal_constant * portable_exp(-0.5 * z * z);
      }
      for (int s = 0; s < samples; s++) {
        const double t = (y[i] - means[static_cast<std::size_t>(s) * n + i] - all.new_mean[s]) / all.new_scale;
        cdf += all.new_weight[s] * t_cdf(t, all.nu, ln_factor);
        density += all.new_weight[s] * portable_exp(ln_t - (all.nu + 1) / 2 * portable_log(1 + t * t / all.nu));
      }
      out.below[i] = out.at_most[i] = std::min(1.0, cdf);
      out.ln_density[i] = portable_log(density);  // the t distributions keep it far from 0
    };
  });
  if (joint) {
    const std::vector<int> used = spaced_draws(samples, JOINT_DRAWS);
    const int R = static_cast<int>(used.size());
    std::vector<int> first(samples + 1, 0);
    for (int s = 0; s < samples; s++) {
      first[s + 1] = first[s] + errors.num_clusters[s];
    }
    out.covariance = joint_covariance(n, R, num_cores, [&]() -> CutFunction {
      return [&, R](int i, std::vector<double>& cdf) {
        double mean = 0, squares = 0;
        for (const int s : used) {
          mean += means[static_cast<std::size_t>(s) * n + i] / R;
        }
        for (const int s : used) {
          const double d = means[static_cast<std::size_t>(s) * n + i] - mean;
          squares += d * d / R;
        }
        const double sd = std::sqrt(all.variance + squares);
        cdf.clear();
        for (const double q : cut_quantiles()) {
          for (const int s : used) {
            const double e = mean + sd * q - means[static_cast<std::size_t>(s) * n + i];
            double sum = all.new_weight[s] * t_cdf((e - all.new_mean[s]) / all.new_scale, all.nu, ln_factor);
            for (int k = first[s]; k < first[s + 1]; k++) {
              sum += all.weight[k] * normal_cdf_unclamped((e - all.mean[k]) * all.precision[k]);
            }
            cdf.push_back(sum * samples);  // the weights of a sample add up to 1 / samples
          }
        }
        return static_cast<int>(cdf.size() / static_cast<std::size_t>(R));
      };
    });
  }
  return out;
}

std::vector<double> error_mixture_replicates(const ErrorDraws& errors, const std::vector<double>& means, int n, double range, int R, std::int32_t seed) {
  const int samples = static_cast<int>(errors.num_clusters.size());
  errors.check(samples);
  if (!errors.any() || means.size() != static_cast<std::size_t>(n) * samples || !positive_finite(range)) {
    throw std::invalid_argument("error mixture replicates: wrong sizes");
  }
  const ErrorComponents all(errors, range);
  std::vector<int> first(samples + 1, 0);
  for (int s = 0; s < samples; s++) {
    first[s + 1] = first[s] + errors.num_clusters[s];
  }
  Rng rng(seed);
  std::vector<double> out;
  for (const int s : spaced_draws(samples, R)) {
    check_for_interrupt();
    for (int i = 0; i < n; i++) {
      double u = rng.uniform() / samples;  // the weights of a sample add up to 1 / samples
      int k = first[s];
      while (k < first[s + 1] && u >= all.weight[k]) {
        u -= all.weight[k];
        k++;
      }
      const double e = rng.gaussian();
      const double error = k < first[s + 1] ? all.mean[k] + e / all.precision[k]
                                            : all.new_mean[s] + all.new_scale * e / std::sqrt(2 * rng.std_gamma(all.nu / 2) / all.nu);
      out.push_back(means[static_cast<std::size_t>(s) * n + i] + error);
    }
  }
  return out;
}

ErrorDensity error_density(const ErrorDraws& errors, std::vector<double> grid, double range, double conf, int num_cores) {
  const int samples = static_cast<int>(errors.num_clusters.size());
  errors.check(samples);
  if (!errors.any()) {
    throw std::invalid_argument("the model does not have nonparametric errors");
  }
  if (!(conf > 0 && conf < 1) || !positive_finite(range)) {
    throw std::invalid_argument("the level of the intervals must be between 0 and 1");
  }
  for (double v : grid) {
    require_errors(std::isfinite(v), "the grid of the density has missing or infinite values");
  }
  ErrorDensity out;
  if (grid.empty()) {
    const std::vector<double> ends = error_mixture_intervals(errors, std::vector<double>(samples, 0.0), 1, range, 0.998, num_cores);
    for (int g = 0; g <= 200; g++) {
      grid.push_back(ends[0] + (ends[1] - ends[0]) * g / 200);
    }
  }
  const int points = static_cast<int>(grid.size());
  const ErrorComponents all(errors, range);
  const int num = static_cast<int>(all.weight.size());
  // log of the constants of the densities: 1 / sqrt(2 pi) and that of the t distribution
  const double ln_normal = -0.5 * (DPM_LN_PI + portable_log(2.0));
  const double ln_t = log_gamma((all.nu + 1) / 2) - log_gamma(all.nu / 2) - 0.5 * (DPM_LN_PI + portable_log(all.nu)) - portable_log(all.new_scale);
  const double normal_constant = portable_exp(ln_normal);
  out.draws.assign(static_cast<std::size_t>(points) * samples, 0.0);
  out.mean.assign(points, 0.0);
  out.intervals.resize(static_cast<std::size_t>(points) * 2);
  parallel_blocks(points, num_cores, [&]() {
    return [&, z = std::vector<double>(num), row = std::vector<double>(samples), buffer = std::vector<double>()](int g) mutable {
      for (int k = 0; k < num; k++) {
        const double d = (grid[g] - all.mean[k]) * all.precision[k];
        z[k] = -0.5 * d * d;
      }
      kernels().exps(z.data(), z.data(), num);
      for (int s = 0; s < samples; s++) {
        const double d = (grid[g] - all.new_mean[s]) / all.new_scale;
        row[s] = all.new_weight[s] * portable_exp(ln_t - (all.nu + 1) / 2 * portable_log(1 + d * d / all.nu));
      }
      for (int k = 0; k < num; k++) {
        row[all.sample[k]] += all.weight[k] * all.precision[k] * normal_constant * z[k];
      }
      double sum = 0;
      for (int s = 0; s < samples; s++) {
        sum += row[s];  // the weights are those of the mixture over the samples
        row[s] *= samples;
        out.draws[static_cast<std::size_t>(s) * points + g] = row[s];
      }
      out.mean[g] = sum;
      const std::pair<double, double> ends = central_quantiles(row, (1 - conf) / 2, buffer);
      out.intervals[g] = ends.first;
      out.intervals[static_cast<std::size_t>(points) + g] = ends.second;
    };
  });
  out.grid = std::move(grid);
  return out;
}

}  // namespace bart
