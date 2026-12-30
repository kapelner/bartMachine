#include "bart_core.h"
#include "bart_diagnostics.h"

#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace {

// Draws with a column per chain
struct Draws {
  int n, chains;
  std::vector<double> x;
  const double* chain(int c) const { return x.data() + static_cast<std::size_t>(c) * n; }
};

bool undefined(const std::vector<double>& x) {
  for (double v : x) {
    if (!std::isfinite(v)) {
      return true;
    }
  }
  const auto range = std::minmax_element(x.begin(), x.end());
  return std::fabs(*range.second - *range.first) < std::numeric_limits<double>::epsilon();
}

double mean_of(const double* x, int n) {
  const double mean = std::accumulate(x, x + n, 0.0) / n;
  double rest = 0;
  for (int i = 0; i < n; i++) {
    rest += x[i] - mean;
  }
  return mean + rest / n;
}

double variance_of(const std::vector<double>& x) { return sample_variance(x.data(), static_cast<int>(x.size())); }

// Every chain's two halves as chains, without the middle draw of an odd number
Draws split(const Draws& d) {
  if (d.n == 1) {
    return d;
  }
  const int half = d.n / 2;
  Draws out{half, 2 * d.chains, {}};
  for (int part = 0; part < 2; part++) {
    for (int c = 0; c < d.chains; c++) {
      const double* from = d.chain(c) + (part == 0 ? 0 : d.n - half);
      out.x.insert(out.x.end(), from, from + half);
    }
  }
  return out;
}

// The normal score of a rank among so many numbers. Every quantity of a model has the same number of draws, so the scores are kept for the next one
class NormalScores {
 public:
  double of(double rank, std::size_t total) {
    if (total != total_) {
      total_ = total;
      scores_.assign(2 * total + 1, NaN);
    }
    double& score = scores_[static_cast<std::size_t>(2 * rank)];  // ranks of ties can be halves
    if (std::isnan(score)) {
      score = normal_quantile_exact((rank - 0.375) / (static_cast<double>(total) + 0.25));
    }
    return score;
  }

 private:
  std::size_t total_ = 0;
  std::vector<double> scores_;
};

// Normal scores of the ranks (ties get their average) of all draws together
Draws rank_normalize(const Draws& d) {
  thread_local NormalScores scores;
  const std::size_t total = d.x.size();
  std::vector<std::size_t> order(total);
  std::iota(order.begin(), order.end(), std::size_t{0});
  std::sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) { return d.x[a] < d.x[b]; });
  Draws out = d;
  for (std::size_t first = 0; first < total;) {
    std::size_t end = first + 1;
    while (end < total && d.x[order[end]] == d.x[order[first]]) {
      end++;
    }
    const double rank = (static_cast<double>(first) + 1 + static_cast<double>(end)) / 2;
    const double score = scores.of(rank, total);
    for (std::size_t i = first; i < end; i++) {
      out.x[order[i]] = score;
    }
    first = end;
  }
  return out;
}

double rhat(const Draws& d) {
  if (undefined(d.x)) {
    return NaN;
  }
  std::vector<double> means(d.chains);
  double within = 0;
  for (int c = 0; c < d.chains; c++) {
    means[c] = mean_of(d.chain(c), d.n);
    within += sample_variance(d.chain(c), d.n) / d.chains;
  }
  const double between = d.n * variance_of(means);
  return std::sqrt((between / within + d.n - 1) / d.n);
}

// With Geyer's initial positive and initial monotone sequences of the chains' average autocorrelations
double effective_size(const Draws& d) {
  const int n = d.n;
  if (n < 3 || undefined(d.x)) {
    return NaN;
  }
  std::vector<double> centered = d.x, means(d.chains);
  for (int c = 0; c < d.chains; c++) {
    means[c] = mean_of(d.chain(c), n);
    for (int i = 0; i < n; i++) {
      centered[static_cast<std::size_t>(c) * n + i] -= means[c];
    }
  }
  // the averages over the chains of the autocovariances at lags 0, 1, ...; only as many as needed are computed, 4 at a time
  std::vector<double> autocovariances;
  const auto autocovariance = [&](int lag) {
    while (static_cast<int>(autocovariances.size()) <= lag) {
      check_for_interrupt();
      const int first = static_cast<int>(autocovariances.size()), together = std::max(0, n - first - 3);
      double sums[4] = {0, 0, 0, 0};
      for (int c = 0; c < d.chains; c++) {
        const double* x = centered.data() + static_cast<std::size_t>(c) * n;
        double of_chain[4];
        kernels().dot_4(x + first, 1, x, together, of_chain);
        for (int l = 0; l < 4; l++) {
          for (int i = together; i + first + l < n; i++) {
            of_chain[l] += x[i] * x[i + first + l];
          }
          sums[l] += of_chain[l] / n;
        }
      }
      for (const double sum : sums) {
        autocovariances.push_back(sum / d.chains);
      }
    }
    return autocovariances[lag];
  };
  const double mean_var = autocovariance(0) * n / (n - 1);
  double var_plus = mean_var * (n - 1) / n;
  if (d.chains > 1) {
    var_plus += variance_of(means);
  }
  std::vector<double> rho(n, 0.0);
  const auto correlation = [&](int lag) { return 1 - (mean_var - autocovariance(lag)) / var_plus; };
  double even = 1, odd = correlation(1);
  rho[0] = even;
  rho[1] = odd;
  int t = 0;
  while (t < n - 5 && even + odd > 0) {  // false for NaN
    t += 2;
    even = correlation(t);
    odd = correlation(t + 1);
    if (even + odd >= 0) {
      rho[t] = even;
      rho[t + 1] = odd;
    }
  }
  const int max_t = t;
  if (even > 0) {
    rho[max_t] = even;
  }
  for (t = 2; t <= max_t - 2; t += 2) {
    if (rho[t] + rho[t + 1] > rho[t - 2] + rho[t - 1]) {
      rho[t] = rho[t + 1] = (rho[t - 2] + rho[t - 1]) / 2;
    }
  }
  const double size = static_cast<double>(d.chains) * n;
  const double sum = std::accumulate(rho.begin(), rho.begin() + std::max(max_t, 1), 0.0);
  const double tau = std::max(-1 + 2 * sum + rho[max_t], 1 / portable_log10(size));
  return size / tau;
}

// The spectral density at frequency 0 of an autoregressive model by Yule-Walker's equations, its order chosen by AIC (as R's ar())
double spectrum_at_zero(const std::vector<double>& x) {
  const int n = static_cast<int>(x.size());
  if (n < 2) {
    return NaN;
  }
  // zero for a straight line
  const double mean = mean_of(x.data(), n), mean_time = (n - 1) / 2.0;
  double sxy = 0, sxx = 0;
  for (int i = 0; i < n; i++) {
    sxy += (i - mean_time) * (x[i] - mean);
    sxx += (i - mean_time) * (i - mean_time);
  }
  std::vector<double> residuals(n);
  for (int i = 0; i < n; i++) {
    residuals[i] = x[i] - mean - sxy / sxx * (i - mean_time);
  }
  if (std::sqrt(variance_of(residuals)) <= 1.5e-8) {
    return 0;
  }
  const int max_order = std::min(n - 1, static_cast<int>(std::floor(10 * portable_log10(n))));
  std::vector<double> r(max_order + 1, 0.0), centered(n);
  for (int i = 0; i < n; i++) {
    centered[i] = x[i] - mean;
  }
  for (int lag = 0; lag <= max_order; lag++) {
    r[lag] = kernels().dot(centered.data(), centered.data() + lag, n - lag) / n;
  }
  if (!(r[0] > 0)) {
    return NaN;
  }
  // Durbin and Levinson's recursion, keeping the best model so far
  std::vector<double> ar, best_ar;
  double variance = r[0], best_variance = r[0], best_aic = n * portable_log(r[0]) + 2;
  for (int order = 1; order <= max_order; order++) {
    double next = r[order];
    for (int j = 0; j < order - 1; j++) {
      next -= ar[j] * r[order - 1 - j];
    }
    next /= variance;
    std::vector<double> updated(order);
    for (int j = 0; j < order - 1; j++) {
      updated[j] = ar[j] - next * ar[order - 2 - j];
    }
    updated[order - 1] = next;
    ar = updated;
    variance *= 1 - next * next;
    const double aic = n * portable_log(variance) + 2 * order + 2;
    if (aic < best_aic) {
      best_aic = aic;
      best_ar = ar;
      best_variance = variance;
    }
  }
  const double gain = 1 - std::accumulate(best_ar.begin(), best_ar.end(), 0.0);
  return best_variance * n / (n - static_cast<double>(best_ar.size()) - 1) / (gain * gain);
}

}  // namespace

Convergence convergence(const double* draws, int num_draws, int num_chains) {
  const Draws d{num_draws, num_chains, std::vector<double>(draws, draws + static_cast<std::size_t>(num_draws) * num_chains)};
  Convergence out;
  if (num_draws < 4 || undefined(d.x)) {
    return out;
  }
  const Draws normalized = rank_normalize(split(d));
  std::vector<double> sorted = d.x;
  std::sort(sorted.begin(), sorted.end());
  // the average of the two middle draws, so that they are equally far from it (a rounding error would untie them)
  const double median = (sorted[(sorted.size() - 1) / 2] + sorted[sorted.size() / 2]) / 2;
  Draws folded = d;
  for (double& v : folded.x) {
    v = std::fabs(v - median);
  }
  const double bulk = rhat(normalized), tail = rhat(rank_normalize(split(folded)));
  out.rhat = std::isnan(bulk) || std::isnan(tail) ? NaN : std::max(bulk, tail);
  out.ess_bulk = effective_size(normalized);
  // the sizes of the indicators of the 5% and 95% quantiles; a draw equal to the upper one counts as above it
  double smallest = INF;
  for (const double p : {0.05, 0.95}) {
    const double q = quantile_type7(sorted, p);
    Draws beyond = d;
    for (double& v : beyond.x) {
      v = (p > 0.5 ? v >= q : v <= q) ? 1 : 0;
    }
    const double size = effective_size(split(beyond));
    smallest = std::isnan(size) || std::isnan(smallest) ? NaN : std::min(smallest, size);
  }
  out.ess_tail = smallest;
  return out;
}

double sampling_error_of_mean(const std::vector<const double*>& chains, int num_draws, int num_rows, double var_y) {
  const int num_chains = static_cast<int>(chains.size());
  if (num_chains < 2 || num_draws < 1 || num_rows < 1 || !(var_y > 0)) {
    return NaN;
  }
  std::vector<double> means(static_cast<std::size_t>(num_rows) * num_chains, 0.0);
  for (int c = 0; c < num_chains; c++) {
    double* __restrict sums = means.data() + static_cast<std::size_t>(c) * num_rows;
    for (int s = 0; s < num_draws; s++) {
      const double* draw = chains[c] + static_cast<std::size_t>(s) * num_rows;
      for (int i = 0; i < num_rows; i++) {
        sums[i] += draw[i];
      }
    }
    for (int i = 0; i < num_rows; i++) {
      sums[i] /= num_draws;
    }
  }
  double total = 0;
  for (int i = 0; i < num_rows; i++) {
    double mean = 0, squares = 0;
    for (int c = 0; c < num_chains; c++) {
      mean += means[static_cast<std::size_t>(c) * num_rows + i];
    }
    mean /= num_chains;
    for (int c = 0; c < num_chains; c++) {
      const double d = means[static_cast<std::size_t>(c) * num_rows + i] - mean;
      squares += d * d;
    }
    total += squares / (num_chains - 1) / num_chains;
  }
  return total / num_rows / var_y;
}

double geweke_z(const double* draws, int num_draws, double first, double last) {
  const std::vector<double> x(draws, draws + num_draws);
  if (num_draws < 4 || undefined(x)) {
    return NaN;
  }
  const std::vector<double> start(x.begin(), x.begin() + static_cast<int>(std::ceil(1 + first * (num_draws - 1))));
  const std::vector<double> end(x.begin() + static_cast<int>(std::floor(num_draws - last * (num_draws - 1))) - 1, x.end());
  const int n1 = static_cast<int>(start.size()), n2 = static_cast<int>(end.size());
  const double variance = spectrum_at_zero(start) / n1 + spectrum_at_zero(end) / n2;
  if (!(variance > 0)) {
    return NaN;
  }
  return (mean_of(start.data(), n1) - mean_of(end.data(), n2)) / std::sqrt(variance);
}

RegressionErrors regression_errors(const double* y, const double* prediction, int n) {
  RegressionErrors e;
  const double mean = mean_of(y, n);
  double total = 0;
  for (int i = 0; i < n; i++) {
    const double error = y[i] - prediction[i];
    e.l1 += std::fabs(error);
    e.l2 += error * error;
    total += (y[i] - mean) * (y[i] - mean);
  }
  e.rmse = std::sqrt(e.l2 / n);
  e.pseudo_rsq = 1 - e.l2 / total;
  return e;
}

ClassificationErrors classification_errors(const double* y, const double* prob, int n, double prob_rule) {
  ClassificationErrors e;
  double squares = 0, logs = 0;
  for (int i = 0; i < n; i++) {
    e.counts[y[i] == 1 ? 0 : 1][prob[i] > prob_rule ? 0 : 1]++;
    squares += (prob[i] - y[i]) * (prob[i] - y[i]);
    const double p = std::min(std::max(prob[i], 1e-15), 1 - 1e-15);
    logs += y[i] * portable_log(p) + (1 - y[i]) * portable_log(1 - p);
  }
  e.misclassified = (e.counts[0][1] + e.counts[1][0]) / static_cast<double>(n);
  e.brier = squares / n;
  e.log_loss = -logs / n;
  return e;
}

double probit_scale(double p) { return normal_quantile_exact(std::min(std::max(p, 1e-15), 1 - 1e-15)); }

}  // namespace bart
