#include "bart_core.h"
#include "bart_checks.h"

#include "bart_augment.h"
#include "bart_dpm.h"
#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_least_squares.h"
#include "bart_log_linear.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace {

constexpr double CHECKS_LN_2PI = 1.83787706640934548356;

void check_that(bool fine, const char* problem) {
  if (!fine) {
    throw std::invalid_argument(problem);
  }
}

CheckTest z_test(double z) {
  CheckTest t;
  t.statistic = z;
  t.p_value = std::isnan(z) ? NaN : 2 * normal_cdf_unclamped(-std::fabs(z));
  return t;
}

// log(sum of exp(x) / n); x is not empty
double ln_mean_exp(const std::vector<double>& x) {
  const double largest = *std::max_element(x.begin(), x.end());
  if (!std::isfinite(largest)) {
    return largest;
  }
  double sum = 0;
  for (const double v : x) {
    sum += portable_exp(v - largest);
  }
  return largest + portable_log(sum / static_cast<double>(x.size()));
}

double ln_normal_density(double z, double sd) { return -0.5 * (CHECKS_LN_2PI + z * z) - portable_log(sd); }

}  // namespace

std::pair<double, double> wilson_interval(double successes, double n, double conf) {
  if (!(n > 0)) {
    return {NaN, NaN};
  }
  const double z = normal_quantile_exact((1 + conf) / 2), share = successes / n, z2 = z * z;
  const double center = (share + z2 / (2 * n)) / (1 + z2 / n);
  const double half = z / (1 + z2 / n) * std::sqrt(share * (1 - share) / n + z2 / (4 * n * n));
  return {successes == 0 ? 0 : std::max(0.0, center - half), successes == n ? 1 : std::min(1.0, center + half)};
}

// What the covariances between the records add to the variance of sum_i w_i y_i, for outcomes with the probabilities draws[i, g] given draw g
static double joint_variance(const std::vector<double>& w, const double* draws, int G) {
  const int n = static_cast<int>(w.size());
  std::vector<double> sums(G, 0);
  double within = 0;
  for (int i = 0; i < n; i++) {
    double mean = 0, squares = 0;
    for (int g = 0; g < G; g++) {
      mean += draws[static_cast<std::size_t>(g) * n + i];
    }
    mean /= G;
    for (int g = 0; g < G; g++) {
      const double d = w[i] * (draws[static_cast<std::size_t>(g) * n + i] - mean);
      sums[g] += d;
      squares += d * d;
    }
    within += squares;
  }
  double total = 0;
  for (const double v : sums) {
    total += v * v;
  }
  return (total - within) / G;
}

ProbabilityCalibration probability_calibration(const double* prob, const double* outcome, int n, int num_bins, double conf, const double* draws, int G) {
  check_that(n >= 1 && num_bins >= 1, "calibration: there must be records and at least one group");
  check_that(conf > 0 && conf < 1, "calibration: the level of the intervals must be in (0, 1)");
  for (int i = 0; i < n; i++) {
    check_that(prob[i] >= 0 && prob[i] <= 1 && (outcome[i] == 0 || outcome[i] == 1), "calibration: probabilities must be in [0, 1] and outcomes 0 or 1");
  }
  std::vector<int> order(n);
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [prob](int a, int b) { return prob[a] < prob[b]; });
  ProbabilityCalibration out;
  double error = 0;
  for (int b = 0, from = 0; b < num_bins && from < n; b++) {
    int to = static_cast<int>(static_cast<std::int64_t>(n) * (b + 1) / num_bins);
    if (to <= from) {
      continue;
    }
    while (to < n && prob[order[to]] == prob[order[to - 1]]) {
      to++;
    }
    double sum_p = 0, sum_y = 0;
    for (int k = from; k < to; k++) {
      sum_p += prob[order[k]];
      sum_y += outcome[order[k]];
    }
    const double size = to - from;
    const std::pair<double, double> ends = wilson_interval(sum_y, size, conf);
    out.predicted.push_back(sum_p / size);
    out.observed.push_back(sum_y / size);
    out.lower.push_back(ends.first);
    out.upper.push_back(ends.second);
    out.count.push_back(to - from);
    error += std::fabs(sum_y - sum_p);
    from = to;
  }
  out.error = error / n;
  double difference = 0, variance = 0, score = 0, score_variance = 0;
  std::vector<double> weight(n);
  for (int i = 0; i < n; i++) {
    const double p = prob[i], v = p * (1 - p), d = 1 - 2 * p;
    weight[i] = d;
    difference += outcome[i] - p;
    variance += v;
    score += (outcome[i] - p) * d;
    score_variance += d * d * v;
  }
  if (draws != nullptr) {
    variance += joint_variance(std::vector<double>(n, 1), draws, G);
    score_variance += joint_variance(weight, draws, G);
  }
  out.location = z_test(variance > 0 ? difference / std::sqrt(variance) : NaN);
  out.spread = z_test(score_variance > 0 ? score / std::sqrt(score_variance) : NaN);
  return out;
}

const std::vector<double>& cut_quantiles() {
  static const std::vector<double> z = [] {
    std::vector<double> out;
    for (int c = 1; c < 32; c++) {
      out.push_back(normal_quantile_exact(c / 32.0));
    }
    return out;
  }();
  return z;
}

std::vector<double> joint_covariance(int n, int R, int num_threads, const std::function<CutFunction()>& cuts) {
  check_that(n >= 1 && R >= 1, "joint covariance: there must be records and draws");
  constexpr int SIZE = 64;  // records per block: the blocks, and so the order of the sums, do not depend on the number of threads
  struct Part {
    std::vector<double> sums;  // over the records, 3 x R
    double within[9] = {};
  };
  std::vector<Part> parts((n + SIZE - 1) / SIZE);
  parallel_blocks(static_cast<int>(parts.size()), num_threads, [&]() {
    return [&, cut = cuts(), cdf = std::vector<double>(), mean = std::vector<double>(static_cast<std::size_t>(3) * R)](int b) mutable {
      Part& part = parts[b];
      part.sums.assign(static_cast<std::size_t>(3) * R, 0);
      for (int i = b * SIZE; i < std::min(n, (b + 1) * SIZE); i++) {
        const int num = cut(i, cdf);
        if (num == 0) {
          continue;
        }
        // The average over each cell of the three Legendre polynomials of uniformity_tests(), from their integrals
        std::fill(mean.begin(), mean.end(), 0.0);
        double from = 0, before[3] = {}, integral[3] = {0, 0, 0};
        for (int c = 0; c <= num; c++) {
          double to = 0;
          if (c < num) {
            const double* f = cdf.data() + static_cast<std::size_t>(c) * R;
            for (int g = 0; g < R; g++) {
              to += f[g];
            }
            to = std::min(1.0, std::max(from, to / R));
          } else {
            to = 1;
          }
          const double x = 2 * to - 1, x2 = x * x;
          const double at[3] = {std::sqrt(3.0) * (x2 - 1) / 4, std::sqrt(5.0) * x * (x2 - 1) / 4, std::sqrt(7.0) * (x2 - 1) * (5 * x2 - 1) / 16};
          for (int k = 0; k < 3; k++) {
            const double average = to > from ? (at[k] - integral[k]) / (to - from) : before[k];
            // sum over the cells of average * (F(c) - F(c - 1)), by parts
            if (c > 0) {
              const double* f = cdf.data() + static_cast<std::size_t>(c - 1) * R;
              double* m = mean.data() + static_cast<std::size_t>(k) * R;
              for (int g = 0; g < R; g++) {
                m[g] += f[g] * (before[k] - average);
              }
            }
            if (c == num) {
              double* m = mean.data() + static_cast<std::size_t>(k) * R;
              for (int g = 0; g < R; g++) {
                m[g] += average;
              }
            }
            before[k] = average;
            integral[k] = at[k];
          }
          from = to;
        }
        for (int k = 0; k < 3; k++) {
          const double* a = mean.data() + static_cast<std::size_t>(k) * R;
          for (int l = 0; l <= k; l++) {
            const double* d = mean.data() + static_cast<std::size_t>(l) * R;
            double sum = 0;
            for (int g = 0; g < R; g++) {
              sum += a[g] * d[g];
            }
            part.within[3 * k + l] += sum;
          }
        }
        for (std::size_t j = 0; j < mean.size(); j++) {
          part.sums[j] += mean[j];
        }
      }
    };
  });
  std::vector<double> sums(static_cast<std::size_t>(3) * R, 0), out(9);
  double within[9] = {};
  for (const Part& part : parts) {
    for (std::size_t j = 0; j < sums.size(); j++) {
      sums[j] += part.sums[j];
    }
    for (int k = 0; k < 9; k++) {
      within[k] += part.within[k];
    }
  }
  for (int k = 0; k < 3; k++) {
    for (int l = 0; l <= k; l++) {
      double sum = 0;
      for (int g = 0; g < R; g++) {
        sum += sums[static_cast<std::size_t>(k) * R + g] * sums[static_cast<std::size_t>(l) * R + g];
      }
      out[3 * k + l] = out[3 * l + k] = (k == l ? 1 : 0) + (sum - within[3 * k + l]) / (static_cast<double>(R) * n);
    }
  }
  return out;
}

// The points of a continuous response: as if its mixture over the draws were normal
static std::vector<double> mean_and_sd_of_row(const double* means, int n, int i, const std::vector<int>& draws, double variance) {
  double mean = 0, squares = 0;
  for (const int g : draws) {
    mean += means[static_cast<std::size_t>(g) * n + i];
  }
  mean /= static_cast<double>(draws.size());
  for (const int g : draws) {
    const double d = means[static_cast<std::size_t>(g) * n + i] - mean;
    squares += d * d;
  }
  return {mean, std::sqrt(variance + squares / static_cast<double>(draws.size()))};
}

PredictiveScores normal_scores(const std::vector<double>& means, const std::vector<double>& variances, const std::vector<double>& y,
                               const std::vector<double>& upper, int G, int num_threads, bool joint) {
  const int n = static_cast<int>(y.size());
  const std::size_t size = static_cast<std::size_t>(n) * G;
  check_that(G >= 1 && means.size() == size && (variances.size() == size || variances.size() == static_cast<std::size_t>(G)) &&
                 (upper.empty() || upper.size() == y.size()), "predictive scores: the sizes of the draws and the responses do not agree");
  const bool by_draw = variances.size() != size;
  PredictiveScores out(n);
  parallel_blocks(n, num_threads, [&]() {
    return [&, z = std::vector<double>(G), p = std::vector<double>(G), ln = std::vector<double>(G)](int i) mutable {
      const bool censored = !upper.empty() && upper[i] > y[i];
      const auto cdf = [&](double value) {
        for (int g = 0; g < G; g++) {
          const std::size_t k = static_cast<std::size_t>(g) * n + i;
          z[g] = (value - means[k]) / std::sqrt(by_draw ? variances[g] : variances[k]);
        }
        kernels().normal_cdfs_unclamped(z.data(), p.data(), G);
        double sum = 0;
        for (int g = 0; g < G; g++) {
          sum += p[g];
        }
        return sum / G;
      };
      out.below[i] = cdf(y[i]);
      for (int g = 0; g < G; g++) {
        const std::size_t k = static_cast<std::size_t>(g) * n + i;
        const double sd = std::sqrt(by_draw ? variances[g] : variances[k]);
        ln[g] = censored ? ln_normal_mass(z[g], (upper[i] - means[k]) / sd) : ln_normal_density(z[g], sd);
      }
      out.at_most[i] = !censored ? out.below[i] : std::isinf(upper[i]) ? 1 : cdf(upper[i]);
      out.ln_density[i] = ln_mean_exp(ln);
    };
  });
  if (joint) {
    const std::vector<int> used = spaced_draws(G, JOINT_DRAWS);
    const int R = static_cast<int>(used.size());
    out.covariance = joint_covariance(n, R, num_threads, [&]() -> CutFunction {
      return [&, R, z = std::vector<double>(R), sd = std::vector<double>(R)](int i, std::vector<double>& cdf) mutable {
        if (!upper.empty() && upper[i] > y[i]) {
          return 0;
        }
        double variance = 0;
        for (int r = 0; r < R; r++) {
          const double v = by_draw ? variances[used[r]] : variances[static_cast<std::size_t>(used[r]) * n + i];
          variance += v;
          sd[r] = std::sqrt(v);
        }
        const std::vector<double> at = mean_and_sd_of_row(means.data(), n, i, used, variance / R);
        const std::vector<double>& q = cut_quantiles();
        cdf.resize(q.size() * R);
        for (std::size_t c = 0; c < q.size(); c++) {
          for (int r = 0; r < R; r++) {
            z[r] = (at[0] + at[1] * q[c] - means[static_cast<std::size_t>(used[r]) * n + i]) / sd[r];
          }
          kernels().normal_cdfs_unclamped(z.data(), cdf.data() + c * R, R);
        }
        return static_cast<int>(q.size());
      };
    });
  }
  return out;
}

std::vector<double> normal_ln_density(const std::vector<double>& means, const std::vector<double>& variances, const std::vector<double>& y,
                                      const std::vector<double>& weights, int num_threads) {
  const int n = static_cast<int>(y.size()), G = static_cast<int>(variances.size());
  check_that(G >= 1 && means.size() == static_cast<std::size_t>(n) * G && (weights.empty() || weights.size() == variances.size()),
             "predictive scores: the sizes of the draws and the responses do not agree");
  std::vector<double> sd(G), ln_sd(G), out(n);
  for (int g = 0; g < G; g++) {
    sd[g] = std::sqrt(variances[g]);
    ln_sd[g] = portable_log(sd[g]);
  }
  parallel_blocks(n, num_threads, [&]() {
    return [&, ln = std::vector<double>(G)](int i) mutable {
      for (int g = 0; g < G; g++) {
        const double z = (y[i] - means[static_cast<std::size_t>(g) * n + i]) / sd[g];
        ln[g] = -0.5 * (CHECKS_LN_2PI + z * z) - ln_sd[g];
      }
      if (weights.empty()) {
        out[i] = ln_mean_exp(ln);
        return;
      }
      const double largest = *std::max_element(ln.begin(), ln.end());
      double sum = 0;
      for (int g = 0; g < G; g++) {
        sum += weights[g] * portable_exp(ln[g] - largest);
      }
      out[i] = std::isfinite(largest) ? largest + portable_log(sum) : largest;
    };
  });
  return out;
}

PredictiveScores count_scores(const std::vector<double>& means, const std::vector<double>& dispersion, const std::vector<double>& y, int G, int num_threads, bool joint) {
  const int n = static_cast<int>(y.size());
  check_that(G >= 1 && means.size() == static_cast<std::size_t>(n) * G && (dispersion.empty() || dispersion.size() == static_cast<std::size_t>(G)),
             "predictive scores: the sizes of the draws and the counts do not agree");
  PredictiveScores out(n);
  parallel_blocks(n, num_threads, [&]() {
    return [&, ln = std::vector<double>(G)](int i) mutable {
      const double q = y[i], ln_factorial = log_gamma(q + 1);
      double below = 0, at_most = 0;
      for (int g = 0; g < G; g++) {
        const double m = means[static_cast<std::size_t>(g) * n + i], kappa = dispersion.empty() ? INF : dispersion[g];
        at_most += count_cdf(q, m, kappa);
        below += q > 0 ? count_cdf(q - 1, m, kappa) : 0;
        const double of_mean = q > 0 ? q * portable_log(m) : 0;
        ln[g] = dispersion.empty() ? of_mean - m - ln_factorial
                                   : log_gamma(q + kappa) - log_gamma(kappa) - ln_factorial + of_mean - (q > 0 ? q * portable_log(kappa) : 0) -
                                         (kappa + q) * portable_log1p(m / kappa);
      }
      out.below[i] = below / G;
      out.at_most[i] = at_most / G;
      out.ln_density[i] = ln_mean_exp(ln);
    };
  });
  if (joint) {
    const std::vector<int> used = spaced_draws(G, JOINT_DRAWS);
    const int R = static_cast<int>(used.size());
    out.covariance = joint_covariance(n, R, num_threads, [&]() -> CutFunction {
      return [&, R](int i, std::vector<double>& cdf) {
        double variance = 0;
        for (const int g : used) {
          const double m = means[static_cast<std::size_t>(g) * n + i];
          variance += m + (dispersion.empty() ? 0 : m * m / dispersion[g]);
        }
        const std::vector<double> at = mean_and_sd_of_row(means.data(), n, i, used, variance / R);
        // whole numbers, as if the mixture were lognormal: every one of them where there are few
        const double s2 = portable_log1p(at[1] * at[1] / (at[0] * at[0])), center = portable_log(at[0]) - s2 / 2;
        cdf.clear();
        double last = -1;
        for (const double q : cut_quantiles()) {
          const double count = std::floor(portable_exp(center + std::sqrt(s2) * q));
          if (count == last) {
            continue;
          }
          last = count;
          for (const int g : used) {
            cdf.push_back(count_cdf(count, means[static_cast<std::size_t>(g) * n + i], dispersion.empty() ? INF : dispersion[g]));
          }
        }
        return static_cast<int>(cdf.size() / static_cast<std::size_t>(R));
      };
    });
  }
  return out;
}

PredictiveScores hurdle_scores(const std::vector<double>& positive, const std::vector<double>& location, const std::vector<double>& sigsqs, bool log_scale,
                               const std::vector<double>& y, int num_threads, bool joint) {
  const int n = static_cast<int>(y.size()), G = static_cast<int>(sigsqs.size());
  check_that(G >= 1 && positive.size() == static_cast<std::size_t>(n) * G && location.size() == positive.size(),
             "predictive scores: the sizes of the draws and the responses do not agree");
  PredictiveScores out(n);
  parallel_blocks(n, num_threads, [&]() {
    return [&, ln = std::vector<double>(G)](int i) mutable {
      const bool zero = y[i] == 0;
      const double value = !log_scale ? y[i] : zero ? -INF : portable_log(y[i]);
      double below = 0, at_most = 0;
      for (int g = 0; g < G; g++) {
        const std::size_t k = static_cast<std::size_t>(g) * n + i;
        const double p = positive[k], sd = std::sqrt(sigsqs[g]), z = (value - location[k]) / sd;
        const double part = p * normal_cdf_unclamped(z);  // of the positive part (below 0 too, if it is normal on the scale of y)
        below += part + (zero ? 0 : 1 - p);
        at_most += part + (1 - p);
        ln[g] = zero ? portable_log(std::max(1 - p, 1e-300))
                     : portable_log(std::max(p, 1e-300)) + ln_normal_density(z, sd) - (log_scale ? value : 0);
      }
      out.below[i] = below / G;
      out.at_most[i] = at_most / G;
      out.ln_density[i] = ln_mean_exp(ln);
    };
  });
  if (joint) {
    const std::vector<int> used = spaced_draws(G, JOINT_DRAWS);
    const int R = static_cast<int>(used.size());
    double variance = 0;
    for (const int g : used) {
      variance += sigsqs[g] / R;
    }
    out.covariance = joint_covariance(n, R, num_threads, [&, variance]() -> CutFunction {
      return [&, variance, R](int i, std::vector<double>& cdf) {
        const std::vector<double> at = mean_and_sd_of_row(location.data(), n, i, used, variance);
        cdf.clear();
        // the positive part's distribution function at a value, with or without the zeros
        const auto add = [&](double value, bool with_zeros) {
          for (const int g : used) {
            const std::size_t k = static_cast<std::size_t>(g) * n + i;
            cdf.push_back(positive[k] * normal_cdf_unclamped((value - location[k]) / std::sqrt(sigsqs[g])) + (with_zeros ? 1 - positive[k] : 0));
          }
        };
        bool zeros = false;
        const auto pass_zero = [&]() {
          if (!log_scale) {
            add(0, false);
          }
          add(log_scale ? -INF : 0, true);
          zeros = true;
        };
        for (const double q : cut_quantiles()) {
          const double value = at[0] + at[1] * q;
          if (!zeros && (log_scale || value > 0)) {
            pass_zero();
          }
          add(value, zeros);
        }
        if (!zeros) {
          pass_zero();
        }
        return static_cast<int>(cdf.size() / static_cast<std::size_t>(R));
      };
    });
  }
  return out;
}

std::vector<double> integral_transforms(const std::vector<double>& below, const std::vector<double>& at_most, std::int32_t seed) {
  check_that(below.size() == at_most.size(), "there must be two values of the distribution function per record");
  Rng rng(derive_seed(seed, 1LL << 41));
  std::vector<double> u(below.size());
  for (std::size_t i = 0; i < u.size(); i++) {
    const double share = rng.uniform();
    u[i] = std::min(1.0, std::max(0.0, below[i] + share * (at_most[i] - below[i])));
  }
  return u;
}

UniformityTests uniformity_tests(const std::vector<double>& u, const std::vector<double>& covariance) {
  check_that(covariance.empty() || covariance.size() == 9, "the covariance of the three statistics must be 3 x 3");
  UniformityTests out;
  const double n = static_cast<double>(u.size());
  if (u.empty()) {
    return out;
  }
  double first = 0, second = 0, third = 0;
  for (const double v : u) {
    const double x = 2 * v - 1;  // the orthonormal Legendre polynomials on (-1, 1) with the density 1/2
    first += std::sqrt(3.0) * x;
    second += std::sqrt(5.0) * 0.5 * (3 * x * x - 1);
    third += std::sqrt(7.0) * 0.5 * (5 * x * x * x - 3 * x);
  }
  const double root = std::sqrt(n);
  out.location = z_test(first / root);
  out.spread = z_test(second / root);
  out.skewness = z_test(third / root);
  out.omnibus.statistic = (first * first + second * second + third * third) / n;
  if (!covariance.empty()) {
    const double t[3] = {first / root, second / root, third / root};
    CheckTest* const tests[3] = {&out.location, &out.spread, &out.skewness};
    // the sum of the squares of L^-1 t, with the Cholesky factor L of the covariance: chi^2 with 3 degrees of freedom
    double L[3][3] = {}, z[3] = {};
    out.omnibus.statistic = 0;
    for (int k = 0; k < 3; k++) {
      *tests[k] = z_test(t[k] / std::sqrt(covariance[4 * k]));
      z[k] = t[k];
      for (int l = 0; l <= k; l++) {
        double v = covariance[3 * k + l];
        for (int j = 0; j < l; j++) {
          v -= L[k][j] * L[l][j];
        }
        L[k][l] = l < k ? v / L[l][l] : std::sqrt(v);
        z[k] -= l < k ? L[k][l] * z[l] : 0;
      }
      z[k] /= L[k][k];
      out.omnibus.statistic += z[k] * z[k];
    }
  }
  out.omnibus.df = 3;
  out.omnibus.p_value = chisq_upper_tail(out.omnibus.statistic, 3);
  return out;
}

Histogram uniform_histogram(const std::vector<double>& u, int num_bins, double conf) {
  check_that(!u.empty() && num_bins >= 2 && conf > 0 && conf < 1, "histogram: there must be values, two bins and a level in (0, 1)");
  Histogram out;
  out.density.assign(num_bins, 0);
  for (const double v : u) {
    out.density[std::min(num_bins - 1, static_cast<int>(v * num_bins))]++;
  }
  const double n = static_cast<double>(u.size()), scale = num_bins / n, share = 1.0 / num_bins;
  for (double& d : out.density) {
    d *= scale;
  }
  // the smallest count whose binomial distribution function is at least p
  const auto quantile = [&](double p) {
    double low = -1, high = n;
    while (high - low > 1) {
      const double middle = std::floor((low + high) / 2);
      if (beta_cdf(1 - share, n - middle, middle + 1) >= p) {
        high = middle;
      } else {
        low = middle;
      }
    }
    return high;
  };
  out.lower = quantile((1 - conf) / 2) * scale;
  out.upper = quantile((1 + conf) / 2) * scale;
  return out;
}

CoverageCurve coverage_curve(const std::vector<double>& u, const std::vector<double>& levels, double conf) {
  CoverageCurve out;
  std::vector<double> size(u.size());  // the level of the smallest central interval that has the record
  for (std::size_t i = 0; i < u.size(); i++) {
    size[i] = std::fabs(2 * u[i] - 1);
  }
  std::sort(size.begin(), size.end());
  const double n = static_cast<double>(u.size());
  for (const double level : levels) {
    const double inside = static_cast<double>(std::upper_bound(size.begin(), size.end(), level) - size.begin());
    const std::pair<double, double> ends = wilson_interval(inside, n, conf);
    out.coverage.push_back(inside / n);
    out.lower.push_back(ends.first);
    out.upper.push_back(ends.second);
  }
  return out;
}

CoverageByPrediction coverage_by_prediction(const std::vector<double>& u, const std::vector<double>& predicted, bool log_scale, int num_groups, double level, double conf) {
  check_that(!u.empty() && predicted.size() == u.size(), "coverage by prediction: there must be a prediction per record");
  check_that(level > 0 && level < 1 && conf > 0 && conf < 1, "coverage by prediction: the levels must be in (0, 1)");
  const std::vector<int> group = score_groups(predicted, num_groups);
  const std::size_t groups = static_cast<std::size_t>(*std::max_element(group.begin(), group.end())) + 1;
  CoverageByPrediction out;
  out.from.assign(groups, INF);
  out.to.assign(groups, -INF);
  out.count.assign(groups, 0);
  std::vector<double> inside(groups, 0);
  for (std::size_t i = 0; i < u.size(); i++) {
    const std::size_t g = static_cast<std::size_t>(group[i]);
    out.from[g] = std::min(out.from[g], predicted[i]);
    out.to[g] = std::max(out.to[g], predicted[i]);
    out.count[g]++;
    inside[g] += std::fabs(2 * u[i] - 1) <= level ? 1 : 0;
  }
  double sum = 0;
  const double share = std::accumulate(inside.begin(), inside.end(), 0.0) / static_cast<double>(u.size());
  for (std::size_t g = 0; g < groups; g++) {
    const double n = out.count[g], difference = inside[g] - n * share;
    const std::pair<double, double> ends = wilson_interval(inside[g], n, conf);
    out.coverage.push_back(inside[g] / n);
    out.lower.push_back(ends.first);
    out.upper.push_back(ends.second);
    sum += share > 0 && share < 1 ? difference * difference / (n * share * (1 - share)) : 0;
    if (log_scale) {
      out.from[g] = portable_exp(out.from[g]);
      out.to[g] = portable_exp(out.to[g]);
    }
  }
  if (groups > 1) {
    out.test.statistic = sum;
    out.test.df = static_cast<double>(groups - 1);
    out.test.p_value = chisq_upper_tail(sum, out.test.df);
  }
  return out;
}

std::vector<int> spaced_draws(int G, int R) {
  check_that(G >= 1 && R >= 1, "there must be draws, and at least one wanted");
  const int used = std::min(G, R);
  std::vector<int> out(used);
  for (int r = 0; r < used; r++) {
    out[r] = static_cast<int>(static_cast<std::int64_t>(r) * G / used);
  }
  return out;
}

std::vector<double> some_draws(const std::vector<double>& draws, int n, int G, int R) {
  std::vector<double> out;
  for (const int g : spaced_draws(G, R)) {
    const auto first = draws.begin() + static_cast<std::ptrdiff_t>(g) * n;
    out.insert(out.end(), first, first + n);
  }
  return out;
}

std::vector<double> normal_replicates(const std::vector<double>& means, const std::vector<double>& variances, int n, int G, bool log_response, int R, std::int32_t seed) {
  const std::size_t size = static_cast<std::size_t>(n) * G;
  check_that(means.size() == size && (variances.size() == size || variances.size() == static_cast<std::size_t>(G)),
             "replicates: the sizes of the draws do not agree");
  const bool by_draw = variances.size() != size;
  Rng rng(seed);
  std::vector<double> out;
  for (const int g : spaced_draws(G, R)) {
    check_for_interrupt();
    for (int i = 0; i < n; i++) {
      const std::size_t k = static_cast<std::size_t>(g) * n + i;
      const double y = rng.normal(means[k], by_draw ? variances[g] : variances[k]);
      out.push_back(log_response ? portable_exp(y) : y);
    }
  }
  return out;
}

std::vector<double> count_replicates(const std::vector<double>& means, const std::vector<double>& dispersion, int n, int G, int R, std::int32_t seed) {
  check_that(means.size() == static_cast<std::size_t>(n) * G && (dispersion.empty() || dispersion.size() == static_cast<std::size_t>(G)),
             "replicates: the sizes of the draws do not agree");
  Rng rng(seed);
  std::vector<double> out;
  for (const int g : spaced_draws(G, R)) {
    check_for_interrupt();
    for (int i = 0; i < n; i++) {
      const std::size_t k = static_cast<std::size_t>(g) * n + i;
      out.push_back(rng.poisson(dispersion.empty() ? means[k] : means[k] * rng.std_gamma(dispersion[g]) / dispersion[g]));
    }
  }
  return out;
}

std::vector<double> statistic_of_columns(const double* x, int n, int G, SampleStatistic statistic) {
  check_that(n >= 1, "a statistic needs at least one record");
  std::vector<double> out(G);
  for (int g = 0; g < G; g++) {
    check_for_interrupt();
    const double* y = x + static_cast<std::size_t>(g) * n;
    if (statistic == SampleStatistic::min) {
      out[g] = *std::min_element(y, y + n);
      continue;
    }
    if (statistic == SampleStatistic::max) {
      out[g] = *std::max_element(y, y + n);
      continue;
    }
    double sum = 0;
    for (int i = 0; i < n; i++) {
      sum += statistic == SampleStatistic::share_zeros ? (y[i] == 0 ? 1 : 0) : y[i];
    }
    out[g] = sum / n;
    if (statistic == SampleStatistic::mean || statistic == SampleStatistic::share_zeros) {
      continue;
    }
    double squares = 0, cubes = 0;
    for (int i = 0; i < n; i++) {
      const double d = y[i] - out[g];
      squares += d * d;
      cubes += d * d * d;
    }
    if (statistic == SampleStatistic::variance) {
      out[g] = n > 1 ? squares / (n - 1) : NaN;
    } else {
      const double second = squares / n;
      out[g] = second > 0 ? cubes / n / (second * std::sqrt(second)) : NaN;
    }
  }
  return out;
}

PredictiveCheck predictive_check(double observed, const std::vector<double>& replicated, double conf) {
  check_that(!replicated.empty() && conf > 0 && conf < 1, "a predictive check needs replicates and a level in (0, 1)");
  PredictiveCheck out;
  double sum = 0, above = 0, below = 0;
  for (const double v : replicated) {
    sum += v;
    above += v >= observed ? 1 : 0;
    below += v <= observed ? 1 : 0;
  }
  const double size = static_cast<double>(replicated.size());
  out.mean = sum / size;
  std::vector<double> values = replicated, buffer;
  const std::pair<double, double> ends = central_quantiles(values, (1 - conf) / 2, buffer);
  out.lower = ends.first;
  out.upper = ends.second;
  out.p_value = std::min(1.0, 2 * std::min(above, below) / size);
  return out;
}

LogScore log_score(const std::vector<double>& ln_density) {
  LogScore out;
  if (ln_density.empty()) {
    return out;
  }
  const int n = static_cast<int>(ln_density.size());
  out.sum = 0;
  for (const double v : ln_density) {
    out.sum += v;
  }
  out.mean = out.sum / n;
  if (n > 1) {
    out.se = std::sqrt(n * sample_variance(ln_density.data(), n));
  }
  return out;
}

namespace {

// How many of the numbers added so far have a rank below, or up to, a given one (Fenwick's binary indexed tree)
class RankCounts {
 public:
  explicit RankCounts(int num_ranks) : sums_(num_ranks + 1) {}
  void add(int rank) {
    for (int at = rank + 1; at < static_cast<int>(sums_.size()); at += at & -at) {
      sums_[at]++;
    }
    total_++;
  }
  int below(int rank) const {
    int sum = 0;
    for (int at = rank; at > 0; at -= at & -at) {
      sum += sums_[at];
    }
    return sum;
  }
  int total() const { return total_; }

 private:
  std::vector<int> sums_;
  int total_ = 0;
};

// Records by ascending time, events before censorings
std::vector<int> survival_order(const std::vector<double>& time, const std::vector<int>& event) {
  check_that(time.size() == event.size() && !time.empty(), "survival checks: there must be a time and an event indicator per record");
  std::vector<int> order(time.size());
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return time[a] != time[b] ? time[a] < time[b] : event[a] > event[b]; });
  return order;
}

}  // namespace

Concordance concordance_index(const std::vector<double>& score, const std::vector<double>& time, const std::vector<int>& event, double conf) {
  const std::vector<int> order = survival_order(time, event);
  const int n = static_cast<int>(order.size());
  check_that(score.size() == time.size(), "concordance: there must be a score per record");
  std::vector<double> distinct = score;
  std::sort(distinct.begin(), distinct.end());
  distinct.erase(std::unique(distinct.begin(), distinct.end()), distinct.end());
  std::vector<int> rank(n);
  for (int i = 0; i < n; i++) {
    rank[i] = static_cast<int>(std::lower_bound(distinct.begin(), distinct.end(), score[i]) - distinct.begin());
  }
  const int num_ranks = static_cast<int>(distinct.size());
  // of every record: its pairs, and the concordant ones (equal scores: one half)
  std::vector<double> pairs(n), agreeing(n);
  double all_pairs = 0, all_agreeing = 0;
  // from the last time to the first, an event meets those that outlived it: they are in the tree by then
  RankCounts later(num_ranks);
  for (int k = n - 1; k >= 0;) {
    int first = k;
    while (first > 0 && time[order[first - 1]] == time[order[k]]) {
      first--;
    }
    int last_event = first - 1;
    while (last_event < k && event[order[last_event + 1]] == 1) {
      last_event++;
    }
    for (int m = last_event + 1; m <= k; m++) {
      later.add(rank[order[m]]);
    }
    for (int m = first; m <= last_event; m++) {
      const int i = order[m], less = later.below(rank[i]), up_to = later.below(rank[i] + 1);
      pairs[i] += later.total();
      agreeing[i] += (later.total() - up_to) + 0.5 * (up_to - less);
      all_pairs += later.total();
    }
    for (int m = first; m <= last_event; m++) {
      all_agreeing += agreeing[order[m]];
      later.add(rank[order[m]]);
    }
    k = first - 1;
  }
  // and from the first to the last, every record meets the events that it outlived
  RankCounts earlier(num_ranks);
  for (int k = 0; k < n;) {
    int end = k, first_censored = k;
    while (end < n && time[order[end]] == time[order[k]]) {
      first_censored += event[order[end]] == 1;
      end++;
    }
    const auto meet = [&](int i) {
      const int less = earlier.below(rank[i]), up_to = earlier.below(rank[i] + 1);
      pairs[i] += earlier.total();
      agreeing[i] += less + 0.5 * (up_to - less);
    };
    for (int m = k; m < first_censored; m++) {
      meet(order[m]);
    }
    for (int m = k; m < first_censored; m++) {
      earlier.add(rank[order[m]]);
    }
    for (int m = first_censored; m < end; m++) {
      meet(order[m]);
    }
    k = end;
  }
  Concordance out;
  out.pairs = all_pairs;
  if (!(all_pairs > 0)) {
    return out;
  }
  out.estimate = all_agreeing / all_pairs;
  double sum = 0, squares = 0;
  std::vector<double> without(n);
  for (int i = 0; i < n; i++) {
    const double left = all_pairs - pairs[i];
    if (!(left > 0)) {
      return out;  // all pairs have this record: no standard error
    }
    without[i] = (all_agreeing - agreeing[i]) / left;
    sum += without[i];
  }
  for (const double v : without) {
    squares += (v - sum / n) * (v - sum / n);
  }
  out.se = std::sqrt((n - 1.0) / n * squares);
  const double half = normal_quantile_exact((1 + conf) / 2) * out.se;
  out.lower = std::max(0.0, out.estimate - half);
  out.upper = std::min(1.0, out.estimate + half);
  return out;
}

KaplanMeier kaplan_meier(const std::vector<double>& time, const std::vector<int>& event, const std::vector<double>& at, double conf) {
  const std::vector<int> order = survival_order(time, event);
  const int n = static_cast<int>(order.size());
  const double z = normal_quantile_exact((1 + conf) / 2);
  KaplanMeier out;
  double survival = 1, greenwood = 0;
  int k = 0;
  for (const double t : at) {
    while (k < n && time[order[k]] <= t) {
      int deaths = 0, end = k;
      while (end < n && time[order[end]] == time[order[k]]) {
        deaths += event[order[end]] == 1;
        end++;
      }
      const double risk = n - k;
      survival *= 1 - deaths / risk;
      greenwood += deaths < risk ? deaths / (risk * (risk - deaths)) : 0;
      k = end;
    }
    const int before = static_cast<int>(std::partition_point(order.begin(), order.end(), [&](int i) { return time[i] < t; }) - order.begin());
    out.survival.push_back(survival);
    out.at_risk.push_back(n - before);
    if (survival > 0 && survival < 1) {
      const double ln = portable_log(survival), half = z * std::sqrt(greenwood) / std::fabs(ln);
      out.lower.push_back(portable_exp(ln * portable_exp(half)));
      out.upper.push_back(portable_exp(ln * portable_exp(-half)));
    } else {
      out.lower.push_back(NaN);
      out.upper.push_back(NaN);
    }
  }
  return out;
}

BrierCurve survival_brier(const std::vector<double>& survival, const std::vector<double>& time, const std::vector<int>& event, const std::vector<double>& at) {
  const std::vector<int> order = survival_order(time, event);
  const int n = static_cast<int>(order.size()), K = static_cast<int>(at.size());
  check_that(survival.size() == static_cast<std::size_t>(n) * K && K >= 1 && at[0] > 0 && std::is_sorted(at.begin(), at.end()),
             "Brier score: there must be a predicted survival per record at every one of the ascending times");
  // G(T_i-), the probability of being uncensored up to just before T_i: in this order, the censorings at a time come after its events
  std::vector<double> uncensored(n);
  std::vector<double> censoring_times, censoring_survival;
  double g = 1;
  for (int k = 0; k < n;) {
    int end = k, events = 0;
    while (end < n && time[order[end]] == time[order[k]]) {
      events += event[order[end]] == 1;
      uncensored[order[end]] = g;
      end++;
    }
    const int censored = end - k - events;
    if (censored > 0) {
      g *= 1 - static_cast<double>(censored) / (n - k - events);
      censoring_times.push_back(time[order[k]]);
      censoring_survival.push_back(g);
    }
    k = end;
  }
  const std::vector<double> marginal = kaplan_meier(time, event, at, 0.95).survival;
  BrierCurve out;
  double area = 0, area_reference = 0, previous = 0;
  for (int j = 0; j < K; j++) {
    check_for_interrupt();
    const double t = at[j];
    const std::ptrdiff_t before = std::lower_bound(censoring_times.begin(), censoring_times.end(), t) - censoring_times.begin();
    const double g_t = before > 0 ? censoring_survival[before - 1] : 1;  // G(t-)
    double weights = 0, sum = 0, sum_reference = 0;
    for (int i = 0; i < n; i++) {
      const bool had_event = event[i] == 1 && time[i] <= t;
      if (!had_event && time[i] < t) {
        continue;  // censored before t
      }
      const double w = 1 / (had_event ? uncensored[i] : g_t), y = had_event ? 0 : 1;
      const double d = y - survival[static_cast<std::size_t>(j) * n + i], d_reference = y - marginal[j];
      weights += w;
      sum += w * d * d;
      sum_reference += w * d_reference * d_reference;
    }
    out.score.push_back(weights > 0 ? sum / weights : NaN);
    out.reference.push_back(weights > 0 ? sum_reference / weights : NaN);
    out.scaled.push_back(out.reference[j] > 0 ? 1 - out.score[j] / out.reference[j] : NaN);
    area += (t - previous) * 0.5 * (out.score[j] + (j > 0 ? out.score[j - 1] : 0));
    area_reference += (t - previous) * 0.5 * (out.reference[j] + (j > 0 ? out.reference[j - 1] : 0));
    previous = t;
  }
  out.integrated = area / at[K - 1];
  out.integrated_reference = area_reference / at[K - 1];
  out.integrated_scaled = area_reference > 0 ? 1 - area / area_reference : NaN;
  return out;
}

std::vector<double> survival_areas(const std::vector<double>& survival, int n, const std::vector<double>& at) {
  check_that(survival.size() == static_cast<std::size_t>(n) * at.size() && !at.empty(), "there must be a predicted survival per record at every time");
  std::vector<double> area(n);
  for (std::size_t j = 0; j < at.size(); j++) {
    check_for_interrupt();
    const double width = at[j] - (j > 0 ? at[j - 1] : 0);
    for (int i = 0; i < n; i++) {
      area[i] += width * 0.5 * (survival[j * n + i] + (j > 0 ? survival[(j - 1) * n + i] : 1));
    }
  }
  return area;
}

std::vector<int> score_groups(const std::vector<double>& score, int num_groups) {
  check_that(!score.empty() && num_groups >= 1, "there must be scores and at least one group");
  const int n = static_cast<int>(score.size());
  std::vector<int> order(n), group(n);
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return score[a] < score[b]; });
  int current = 0;
  for (int b = 0, from = 0; b < num_groups && from < n; b++) {
    int to = static_cast<int>(static_cast<std::int64_t>(n) * (b + 1) / num_groups);
    if (to <= from) {
      continue;
    }
    while (to < n && score[order[to]] == score[order[to - 1]]) {
      to++;
    }
    for (int k = from; k < to; k++) {
      group[order[k]] = current;
    }
    current++;
    from = to;
  }
  return group;
}

CumulativeHazards cumulative_hazards(const std::vector<double>& survival, const std::vector<int>& position) {
  const std::size_t n = position.size();
  check_that(n >= 1 && survival.size() % n == 0, "cumulative hazards: there must be a position per record");
  const int K = static_cast<int>(survival.size() / n);
  CumulativeHazards out;
  out.hazard.assign(n, 0);
  out.variance.assign(n, 0);
  for (std::size_t i = 0; i < n; i++) {
    check_that(position[i] >= 0 && position[i] <= K, "cumulative hazards: a position is not in the grid");
    double before = 1;
    for (int j = 0; j < position[i]; j++) {
      const double s = survival[j * n + i], h = before > 0 ? std::min(1.0, std::max(0.0, 1 - s / before)) : 0;
      out.hazard[i] += h;
      out.variance[i] += h * (1 - h);
      before = s;
    }
  }
  return out;
}

ObservedExpected observed_expected(const std::vector<int>& group, int num_groups, const std::vector<int>& event, const std::vector<double>& cumulative_hazard,
                                   const std::vector<double>& variance) {
  check_that(group.size() == event.size() && cumulative_hazard.size() == event.size() && variance.size() == event.size(),
             "observed and expected events: there must be a group, an event indicator and a hazard per record");
  ObservedExpected out;
  out.size.assign(num_groups, 0);
  out.observed.assign(num_groups, 0);
  out.expected.assign(num_groups, 0);
  std::vector<double> sum(num_groups);
  for (std::size_t i = 0; i < event.size(); i++) {
    check_that(group[i] >= 0 && group[i] < num_groups, "observed and expected events: there is no such group");
    out.size[group[i]]++;
    out.observed[group[i]] += event[i] == 1;
    out.expected[group[i]] += cumulative_hazard[i];
    sum[group[i]] += variance[i];
  }
  for (int g = 0; g < num_groups; g++) {
    out.test.push_back(z_test(sum[g] > 0 ? (out.observed[g] - out.expected[g]) / std::sqrt(sum[g]) : NaN));
  }
  return out;
}

SurvivalChecks survival_checks(const std::vector<double>& survival, const std::vector<double>& at, const std::vector<double>& time, const std::vector<int>& event,
                               const std::vector<double>& cumulative_hazard, const std::vector<double>& variance, int num_groups, double conf) {
  const int n = static_cast<int>(time.size()), K = static_cast<int>(at.size());
  const std::vector<double> area = survival_areas(survival, n, at);
  SurvivalChecks out;
  out.concordance = concordance_index(area, time, event, conf);
  out.brier = survival_brier(survival, time, event, at);
  out.group = score_groups(area, num_groups);
  const int groups = *std::max_element(out.group.begin(), out.group.end()) + 1;
  out.by_group = observed_expected(out.group, groups, event, cumulative_hazard, variance);
  out.all = observed_expected(std::vector<int>(n, 0), 1, event, cumulative_hazard, variance);
  for (int g = 0; g < groups; g++) {
    std::vector<double> group_time;
    std::vector<int> group_event, rows;
    for (int i = 0; i < n; i++) {
      if (out.group[i] == g) {
        rows.push_back(i);
        group_time.push_back(time[i]);
        group_event.push_back(event[i]);
      }
    }
    for (int j = 0; j < K; j++) {
      double sum = 0;
      for (const int i : rows) {
        sum += survival[static_cast<std::size_t>(j) * n + i];
      }
      out.predicted.push_back(sum / static_cast<double>(rows.size()));
    }
    const KaplanMeier km = kaplan_meier(group_time, group_event, at, conf);
    out.kaplan_meier.survival.insert(out.kaplan_meier.survival.end(), km.survival.begin(), km.survival.end());
    out.kaplan_meier.lower.insert(out.kaplan_meier.lower.end(), km.lower.begin(), km.lower.end());
    out.kaplan_meier.upper.insert(out.kaplan_meier.upper.end(), km.upper.begin(), km.upper.end());
    out.kaplan_meier.at_risk.insert(out.kaplan_meier.at_risk.end(), km.at_risk.begin(), km.at_risk.end());
  }
  return out;
}

std::vector<double> balancing_weights(const std::vector<double>& propensity, const std::vector<double>& treatment, Estimand estimand) {
  check_that(propensity.size() == treatment.size(), "there must be a propensity score per unit");
  std::vector<double> w(propensity.size());
  for (std::size_t i = 0; i < w.size(); i++) {
    const double p = propensity[i];
    check_that(p > 0 && p < 1, "the propensity scores must be above 0 and below 1");
    const bool treated = treatment[i] == 1;
    const double own = treated ? p : 1 - p;
    w[i] = (estimand == Estimand::ate ? 1 : estimand == Estimand::att ? p : 1 - p) / own;
  }
  return w;
}

CovariateBalance covariate_balance(const Columns& x, const std::vector<double>& treatment, const std::vector<double>& weights) {
  const int n = x.n;
  check_that(static_cast<int>(treatment.size()) == n && static_cast<int>(weights.size()) == n, "balance: there must be a treatment and a weight per unit");
  struct Moments {
    double mean = NaN, variance = NaN;
  };
  // the mean and variance of a column in an arm; the variance is the unbiased one for weights that say how much each record counts
  const auto moments = [&](const double* col, double arm, bool weighted) {
    double sum_w = 0, sum_w2 = 0, sum = 0, squares = 0;
    for (int i = 0; i < n; i++) {
      if (treatment[i] == arm && !is_missing(col[i])) {
        const double w = weighted ? weights[i] : 1;
        sum_w += w;
        sum_w2 += w * w;
        sum += w * col[i];
      }
    }
    Moments m;
    if (!(sum_w > 0)) {
      return m;
    }
    m.mean = sum / sum_w;
    for (int i = 0; i < n; i++) {
      if (treatment[i] == arm && !is_missing(col[i])) {
        squares += (weighted ? weights[i] : 1) * (col[i] - m.mean) * (col[i] - m.mean);
      }
    }
    const double scale = sum_w * sum_w - sum_w2;
    m.variance = scale > 0 ? squares * sum_w / scale : NaN;
    return m;
  };
  CovariateBalance out;
  for (int j = 0; j < x.p; j++) {
    check_for_interrupt();
    const double* col = x.column(j);
    const Moments t = moments(col, 1, false), c = moments(col, 0, false), t_w = moments(col, 1, true), c_w = moments(col, 0, true);
    const double sd = std::sqrt((t.variance + c.variance) / 2);
    out.mean_treated.push_back(t.mean);
    out.mean_control.push_back(c.mean);
    out.difference.push_back(sd > 0 ? (t.mean - c.mean) / sd : NaN);
    out.weighted_difference.push_back(sd > 0 ? (t_w.mean - c_w.mean) / sd : NaN);
    double first = NaN, second = NaN;
    bool more_values = false;
    for (int i = 0; i < n && !more_values; i++) {
      const double v = col[i];
      if (!is_missing(v) && v != first && v != second) {
        more_values = !is_missing(second);
        (is_missing(first) ? first : second) = v;
      }
    }
    out.variance_ratio.push_back(more_values && c.variance > 0 && t.variance > 0 ? t.variance / c.variance : NaN);
    out.weighted_variance_ratio.push_back(more_values && c_w.variance > 0 && t_w.variance > 0 ? t_w.variance / c_w.variance : NaN);
  }
  double sum[2] = {0, 0}, squares[2] = {0, 0};
  for (int i = 0; i < n; i++) {
    const int arm = treatment[i] == 1;
    sum[arm] += weights[i];
    squares[arm] += weights[i] * weights[i];
  }
  out.effective_control = sum[0] * sum[0] / squares[0];
  out.effective_treated = sum[1] * sum[1] / squares[1];
  return out;
}

ConfounderBenchmarks confounder_benchmarks(const Columns& x, const std::vector<int>& data_column, const std::vector<double>& treatment,
                                           const std::vector<double>& y, int num_threads) {
  const int n = x.n, p = x.p;
  check_that(static_cast<int>(data_column.size()) == p && static_cast<int>(treatment.size()) == n && static_cast<int>(y.size()) == n,
             "benchmarks: there must be a treatment and a response per unit");
  // the covariates with their means where missing, then the treatment
  std::vector<double> values(static_cast<std::size_t>(n) * (p + 1));
  std::vector<double> sd(p);
  for (int j = 0; j < p; j++) {
    const double* col = x.column(j);
    double sum = 0, count = 0;
    for (int i = 0; i < n; i++) {
      if (!is_missing(col[i])) {
        sum += col[i];
        count++;
      }
    }
    const double mean = count > 0 ? sum / count : 0;
    double* out = values.data() + static_cast<std::size_t>(j) * n;
    for (int i = 0; i < n; i++) {
      out[i] = is_missing(col[i]) ? mean : col[i];
    }
    sd[j] = std::sqrt(sample_variance(out, n));
  }
  std::copy(treatment.begin(), treatment.end(), values.begin() + static_cast<std::ptrdiff_t>(static_cast<std::size_t>(p) * n));
  const Columns design(values.data(), n, p + 1);
  const double sd_y = std::sqrt(sample_variance(y.data(), n));
  // the slope of b on a, both residuals of the same design (Frisch and Waugh 1933); NaN if a is a combination of its columns
  const auto slope = [n](const std::vector<double>& a, const std::vector<double>& b, double size) {
    double products = 0, squares = 0;
    for (int i = 0; i < n; i++) {
      products += a[i] * b[i];
      squares += a[i] * a[i];
    }
    return squares > 1e-12 * n * size * size ? products / squares : NaN;
  };
  ConfounderBenchmarks out;
  out.sd_y = sd_y;
  out.bias.assign(p, NaN);
  out.difference.assign(p, NaN);
  out.effect.assign(p, NaN);
  std::vector<char> done(p);
  const double sd_treatment = std::sqrt(sample_variance(treatment.data(), n));
  for (int first = 0; first < p; first++) {
    if (done[first]) {
      continue;
    }
    check_for_interrupt();
    std::vector<int> same;  // the columns of this covariate
    for (int j = first; j < p; j++) {
      if (data_column[j] == data_column[first]) {
        same.push_back(j);
        done[j] = 1;
      }
    }
    std::vector<int> without = same;
    const LeastSquares given_treatment(design, false, without, num_threads);
    without.push_back(p);
    const LeastSquares others(design, false, without, num_threads);
    const std::vector<double> z_left = others.residuals(treatment), y_left = given_treatment.residuals(y);
    for (const int j : same) {
      if (!(sd[j] > 0) || !(sd_y > 0)) {
        continue;
      }
      const std::vector<double> col(values.begin() + static_cast<std::ptrdiff_t>(static_cast<std::size_t>(j) * n),
                                    values.begin() + static_cast<std::ptrdiff_t>(static_cast<std::size_t>(j + 1) * n));
      out.difference[j] = slope(z_left, others.residuals(col), sd_treatment) / sd[j];
      out.effect[j] = slope(given_treatment.residuals(col), y_left, sd[j]) * sd[j] / sd_y;
      out.bias[j] = out.difference[j] * out.effect[j] * sd_y;
    }
  }
  return out;
}

Overlap propensity_overlap(const std::vector<double>& propensity, const std::vector<double>& treatment) {
  check_that(propensity.size() == treatment.size(), "there must be a propensity score per unit");
  std::vector<double> of_arm[2];
  for (std::size_t i = 0; i < propensity.size(); i++) {
    of_arm[treatment[i] == 1 ? 1 : 0].push_back(propensity[i]);
  }
  check_that(!of_arm[0].empty() && !of_arm[1].empty(), "there must be treated and control units");
  ArmOverlap arms[2];
  for (int a = 0; a < 2; a++) {
    arms[a].size = static_cast<int>(of_arm[a].size());
    arms[a].min = *std::min_element(of_arm[a].begin(), of_arm[a].end());
    arms[a].max = *std::max_element(of_arm[a].begin(), of_arm[a].end());
    std::vector<double> values = of_arm[a];
    arms[a].median = quantile_type7(values, 0.5);
  }
  for (int a = 0; a < 2; a++) {
    for (const double p : of_arm[a]) {
      arms[a].outside += p < arms[1 - a].min || p > arms[1 - a].max ? 1 : 0;
    }
  }
  return {arms[1], arms[0]};
}

Sensitivity confounding_sensitivity(const std::vector<double>& effect_draws, double sd_y, double conf) {
  const PredictiveCheck s = predictive_check(0, effect_draws, conf);  // the mean and the interval of the draws
  Sensitivity out;
  out.estimate = s.mean;
  out.lower = s.lower;
  out.upper = s.upper;
  out.bias_estimate = s.mean;
  out.bias_interval = s.lower > 0 ? s.lower : s.upper < 0 ? s.upper : 0;
  out.strength_estimate = std::sqrt(std::fabs(out.bias_estimate) / sd_y);
  out.strength_interval = std::sqrt(std::fabs(out.bias_interval) / sd_y);
  return out;
}

namespace {

// Grows the trees of error_regions(): the records of every column are sorted once, for the data and all sign flips
class ErrorTrees {
 public:
  ErrorTrees(const Columns& x, int max_depth, int min_size) : x_(x), max_depth_(max_depth), min_size_(std::max(1, min_size)), sorted_(x.p) {
    for (int j = 0; j < x.p; j++) {
      check_for_interrupt();
      const double* col = x.column(j);
      for (int i = 0; i < x.n; i++) {
        if (!is_missing(col[i])) {
          sorted_[j].push_back(i);
        }
      }
      std::stable_sort(sorted_[j].begin(), sorted_[j].end(), [col](int a, int b) { return col[a] < col[b]; });
    }
  }

  ErrorTree grow(const std::vector<double>& e) const {
    const int n = x_.n;
    ErrorTree tree;
    tree.nodes.emplace_back();
    std::vector<int> node_of(n, 0), depth(1, 0);
    for (int from = 0; from < static_cast<int>(tree.nodes.size());) {  // level by level
      const int to = static_cast<int>(tree.nodes.size());
      std::vector<Side> all(to - from);
      std::vector<Best> best(to - from);
      for (int i = 0; i < n; i++) {
        if (node_of[i] >= from) {
          all[node_of[i] - from].add(e[i]);
        }
      }
      for (int j = 0; j < x_.p && depth[from] < max_depth_; j++) {
        const double* col = x_.column(j);
        std::vector<Side> seen(to - from), present(to - from);
        std::vector<double> last(to - from, NaN);
        for (const int i : sorted_[j]) {
          if (node_of[i] >= from) {
            present[node_of[i] - from].add(e[i]);
          }
        }
        for (const int i : sorted_[j]) {
          if (node_of[i] < from) {
            continue;
          }
          const int k = node_of[i] - from;
          if (seen[k].size > 0 && col[i] > last[k]) {  // a split between two values
            const Side absent = all[k].minus(present[k]);
            for (int side = 0; side < (absent.size > 0 ? 2 : 1); side++) {
              const Side left = side == 1 ? seen[k].plus(absent) : seen[k], right = all[k].minus(left);
              if (left.size >= min_size_ && right.size >= min_size_) {
                const double gain = left.square() + right.square() - all[k].square();
                if (gain > best[k].gain) {
                  best[k] = {gain, j, last[k] + (col[i] - last[k]) / 2, side == 1};
                  if (!(best[k].value < col[i])) {
                    best[k].value = last[k];  // no number between them
                  }
                }
              }
            }
          }
          seen[k].add(e[i]);
          last[k] = col[i];
        }
      }
      std::vector<int> left_child(to - from, -1);
      for (int k = 0; k < to - from; k++) {
        // a gain that is only rounding is none
        if (best[k].column < 0 || !(best[k].gain > 1e-12 * all[k].squares)) {
          tree.nodes[from + k].leaf = tree.num_leaves++;
          continue;
        }
        tree.nodes[from + k].column = best[k].column;
        tree.nodes[from + k].value = best[k].value;
        tree.nodes[from + k].missing_left = best[k].missing_left;
        left_child[k] = static_cast<int>(tree.nodes.size());
        for (int side = 0; side < 2; side++) {
          ErrorTree::Node daughter;
          daughter.parent = from + k;
          daughter.is_left = side == 0;
          tree.nodes.push_back(daughter);
          depth.push_back(depth[from] + 1);
        }
      }
      for (int i = 0; i < n; i++) {
        const int k = node_of[i] - from;
        if (k >= 0 && left_child[k] >= 0) {
          const double v = x_.column(best[k].column)[i];
          node_of[i] = left_child[k] + ((is_missing(v) ? best[k].missing_left : v <= best[k].value) ? 0 : 1);
        }
      }
      from = to;
    }
    tree.leaf_of_record.resize(n);
    for (int i = 0; i < n; i++) {
      tree.leaf_of_record[i] = tree.nodes[node_of[i]].leaf;
    }
    return tree;
  }

 private:
  struct Side {
    int size = 0;
    double sum = 0, squares = 0;
    void add(double v) { size++, sum += v, squares += v * v; }
    Side plus(const Side& o) const { return {size + o.size, sum + o.sum, squares + o.squares}; }
    Side minus(const Side& o) const { return {size - o.size, sum - o.sum, squares - o.squares}; }
    double square() const { return size > 0 ? sum * sum / size : 0; }
  };
  struct Best {
    double gain = 0;
    int column = -1;
    double value = NaN;
    bool missing_left = false;
  };
  const Columns& x_;
  const int max_depth_, min_size_;
  std::vector<std::vector<int>> sorted_;
};

struct LeafMeans {
  std::vector<int> size;
  std::vector<double> mean, se, z;
  double largest = 0;  // |z|
};
LeafMeans leaf_means(const ErrorTree& tree, const std::vector<double>& e) {
  LeafMeans out;
  const int L = tree.num_leaves;
  out.size.assign(L, 0);
  out.mean.assign(L, 0);
  std::vector<double> squares(L);
  for (std::size_t i = 0; i < e.size(); i++) {
    out.size[tree.leaf_of_record[i]]++;
    out.mean[tree.leaf_of_record[i]] += e[i];
  }
  for (int l = 0; l < L; l++) {
    out.mean[l] /= out.size[l];
  }
  for (std::size_t i = 0; i < e.size(); i++) {
    const double d = e[i] - out.mean[tree.leaf_of_record[i]];
    squares[tree.leaf_of_record[i]] += d * d;
  }
  for (int l = 0; l < L; l++) {
    out.se.push_back(out.size[l] > 1 ? std::sqrt(squares[l] / (out.size[l] - 1.0) / out.size[l]) : NaN);
    out.z.push_back(out.se[l] > 0 ? out.mean[l] / out.se[l] : NaN);
    if (std::fabs(out.z[l]) > out.largest) {
      out.largest = std::fabs(out.z[l]);
    }
  }
  return out;
}

}  // namespace

ErrorRegions error_regions(const Columns& x, const std::vector<double>& errors, int max_depth, int min_size, int num_sign_flips, double conf,
                           std::int32_t seed, int num_threads) {
  check_that(static_cast<int>(errors.size()) == x.n && x.n >= 2 && x.p >= 1, "error regions: there must be an error per record, and a predictor");
  check_that(max_depth >= 1 && min_size >= 2 && num_sign_flips >= 0, "error regions: wrong settings");
  const ErrorTrees trees(x, max_depth, min_size);
  ErrorRegions out;
  out.tree = trees.grow(errors);
  const LeafMeans of_data = leaf_means(out.tree, errors);
  std::vector<double> largest(num_sign_flips);
  parallel_blocks(num_sign_flips, num_threads, [&]() {
    return [&](int b) {
      std::vector<double> e = errors;
      Rng rng(derive_seed(seed, (1LL << 43) + b));
      for (double& v : e) {
        v = rng.uniform() < 0.5 ? v : -v;
      }
      largest[b] = leaf_means(trees.grow(e), e).largest;
    };
  });
  // the leaves by |z|, a leaf without a z at the end
  const int L = out.tree.num_leaves;
  std::vector<int> order(L), rank(L);
  std::iota(order.begin(), order.end(), 0);
  const auto evidence = [&](int l) { return std::isnan(of_data.z[l]) ? -1.0 : std::fabs(of_data.z[l]); };
  std::stable_sort(order.begin(), order.end(), [&](int u, int v) { return evidence(u) > evidence(v); });
  double all_squares = 0;
  for (const double e : errors) {
    all_squares += e * e;
  }
  for (int k = 0; k < L; k++) {
    const int l = order[k];
    rank[l] = k;
    const double mean = of_data.mean[l], half = of_data.size[l] > 1 ? student_t_quantile((1 + conf) / 2, of_data.size[l] - 1) * of_data.se[l] : NaN;
    out.size.push_back(of_data.size[l]);
    out.mean.push_back(mean);
    out.se.push_back(of_data.se[l]);
    out.lower.push_back(mean - half);
    out.upper.push_back(mean + half);
    out.share.push_back(all_squares > 0 ? of_data.size[l] * mean * mean / all_squares : NaN);
    CheckTest t;
    t.statistic = of_data.z[l];
    if (!std::isnan(t.statistic) && num_sign_flips > 0) {
      const double size = std::fabs(t.statistic) * (1 - 1e-12);
      const auto as_large = std::count_if(largest.begin(), largest.end(), [size](double v) { return v >= size; });
      t.p_value = (static_cast<double>(as_large) + 1) / (num_sign_flips + 1.0);
    }
    out.test.push_back(t);
  }
  for (ErrorTree::Node& node : out.tree.nodes) {
    node.leaf = node.leaf >= 0 ? rank[node.leaf] : -1;
  }
  for (int& leaf : out.tree.leaf_of_record) {
    leaf = rank[leaf];
  }
  return out;
}

std::string four_digits(double x) {
  if (x == 0) {
    return "0";
  }
  if (!std::isfinite(x)) {
    return std::isnan(x) ? "NaN" : x > 0 ? "Inf" : "-Inf";
  }
  const double size = std::fabs(x);
  int exponent = static_cast<int>(std::floor(portable_log10(size)));
  // size is about digits * 10^(exponent - 3), digits a whole number of 4 digits
  const auto digits_at = [size](int e) { return std::round(e >= 3 ? size / portable_pow(10, e - 3) : size * portable_pow(10, 3 - e)); };
  double digits = digits_at(exponent);
  if (digits >= 10000) {
    exponent++;
    digits = digits_at(exponent);
  }
  const std::string sign = x < 0 ? "-" : "", text = std::to_string(static_cast<long long>(digits));
  const auto without_zeros = [](std::string v) {
    v.erase(v.find_last_not_of('0') + 1);
    if (v.back() == '.') {
      v.pop_back();
    }
    return v;
  };
  if (exponent < -4 || exponent >= 6) {
    const int e = std::abs(exponent);
    return sign + without_zeros(text.substr(0, 1) + "." + text.substr(1)) + "e" + (exponent < 0 ? "-" : "+") + (e < 10 ? "0" : "") + std::to_string(e);
  }
  if (exponent >= 3) {
    return sign + text + std::string(static_cast<std::size_t>(exponent - 3), '0');
  }
  if (exponent >= 0) {
    return sign + without_zeros(text.substr(0, static_cast<std::size_t>(exponent + 1)) + "." + text.substr(static_cast<std::size_t>(exponent + 1)));
  }
  return sign + without_zeros("0." + std::string(static_cast<std::size_t>(-exponent - 1), '0') + text);
}

std::vector<std::string> region_names(const ErrorTree& tree, const Columns& x, const std::vector<std::string>& column_names) {
  check_that(static_cast<int>(column_names.size()) == x.p, "there must be a name per column");
  struct Condition {
    int column;
    bool left, missing;
    double value;
  };
  std::vector<std::string> out(tree.num_leaves);
  for (std::size_t k = 0; k < tree.nodes.size(); k++) {
    if (tree.nodes[k].leaf < 0) {
      continue;
    }
    std::vector<Condition> conditions;  // from the leaf to the root: of those on one side of a column, the one nearest to the leaf is the tightest
    for (int at = static_cast<int>(k); tree.nodes[at].parent >= 0; at = tree.nodes[at].parent) {
      const ErrorTree::Node& parent = tree.nodes[tree.nodes[at].parent];
      const bool left = tree.nodes[at].is_left, missing = parent.missing_left == left;
      const auto known = std::find_if(conditions.begin(), conditions.end(), [&](const Condition& c) { return c.column == parent.column && c.left == left; });
      if (known == conditions.end()) {
        conditions.push_back({parent.column, left, missing, parent.value});
      } else {
        known->missing = known->missing && missing;
      }
    }
    std::string text;
    for (auto c = conditions.rbegin(); c != conditions.rend(); ++c) {
      const double* col = x.column(c->column);
      bool two_values = true, any_missing = false;
      for (int i = 0; i < x.n; i++) {
        two_values = two_values && (is_missing(col[i]) || col[i] == 0 || col[i] == 1);
        any_missing = any_missing || is_missing(col[i]);
      }
      std::string one = column_names[c->column];
      if (two_values) {
        one += c->left ? " = 0" : " = 1";
      } else {
        one += (c->left ? " <= " : " > ") + four_digits(c->value);
      }
      if (c->missing && any_missing) {
        one = "(" + one + " or missing)";
      }
      text += (text.empty() ? "" : " & ") + one;
    }
    out[tree.nodes[k].leaf] = text.empty() ? "all records" : text;
  }
  return out;
}

Dissimilarity dissimilarity(const Columns& training, const Columns& fresh, const std::vector<double>& weights, int num_threads) {
  const int n = training.n, p = training.p, num_new = fresh.n;
  check_that(fresh.p == p && static_cast<int>(weights.size()) == p && n >= 3, "dissimilarity: the data must have the same columns, with a weight each");
  // the scaled columns, by record
  std::vector<int> used;
  std::vector<double> factor;
  double all_weights = 0;
  for (int j = 0; j < p; j++) {
    std::vector<double> seen;
    for (int i = 0; i < n; i++) {
      if (!is_missing(training.column(j)[i])) {
        seen.push_back(training.column(j)[i]);
      }
    }
    const double sd = seen.size() > 1 ? std::sqrt(sample_variance(seen.data(), static_cast<int>(seen.size()))) : 0;
    if (sd > 0 && weights[j] > 0) {
      used.push_back(j);
      factor.push_back(weights[j] / sd);
      all_weights += weights[j] * weights[j];
    }
  }
  const int d = static_cast<int>(used.size());
  check_that(d >= 1, "dissimilarity: no predictor varies and has a weight");
  const auto scaled = [&](const Columns& x) {
    std::vector<double> out(static_cast<std::size_t>(x.n) * d);
    for (int i = 0; i < x.n; i++) {
      for (int k = 0; k < d; k++) {
        out[static_cast<std::size_t>(i) * d + k] = x.column(used[k])[i] * factor[k];
      }
    }
    return out;
  };
  const std::vector<double> a = scaled(training), b = scaled(fresh);
  const auto distance = [&](const double* u, const double* v) {
    double sum = 0, share = 0;
    bool complete = true;
    for (int k = 0; k < d; k++) {
      const double difference = u[k] - v[k];
      if (is_missing(difference)) {
        complete = false;
        continue;
      }
      sum += difference * difference;
      share += weights[used[k]] * weights[used[k]];
    }
    return complete ? std::sqrt(sum) : share > 0 ? std::sqrt(sum * all_weights / share) : NaN;
  };
  // of a record: its nearest training record but `self`, and the sum of the distances to them
  struct Near {
    double distance = NaN, sum = 0, count = 0;
    int record = -1;
  };
  const auto nearest_of = [&](const double* u, int self) {
    Near near;
    for (int i = 0; i < n; i++) {
      if (i == self) {
        continue;
      }
      const double v = distance(u, a.data() + static_cast<std::size_t>(i) * d);
      if (is_missing(v)) {
        continue;
      }
      near.sum += v;
      near.count++;
      if (near.record < 0 || v < near.distance) {
        near.distance = v;
        near.record = i;
      }
    }
    return near;
  };
  const int compared = std::min(n, Dissimilarity::MOST_COMPARED);
  std::vector<Near> of_training(compared), of_new(num_new);
  parallel_blocks(compared, num_threads, [&]() {
    return [&](int k) {
      const int i = static_cast<int>(static_cast<std::int64_t>(k) * n / compared);
      of_training[k] = nearest_of(a.data() + static_cast<std::size_t>(i) * d, i);
    };
  });
  parallel_blocks(num_new, num_threads, [&]() {
    return [&](int k) { of_new[k] = nearest_of(b.data() + static_cast<std::size_t>(k) * d, -1); };
  });
  double sum = 0, count = 0;
  for (const Near& near : of_training) {
    sum += near.sum;
    count += near.count;
  }
  check_that(sum > 0, "dissimilarity: all training records are equal");
  const double mean = sum / count;
  Dissimilarity out;
  std::vector<double> known;
  for (const Near& near : of_training) {
    out.training.push_back(near.distance / mean);
    if (!is_missing(near.distance)) {
      known.push_back(near.distance / mean);
    }
  }
  for (const Near& near : of_new) {
    out.index.push_back(near.distance / mean);
    out.nearest.push_back(near.record);
  }
  std::vector<double> buffer = known;
  const double lower = quantile_type7(buffer, 0.25), upper = quantile_type7(buffer, 0.75), fence = upper + 1.5 * (upper - lower);
  for (const double v : known) {
    if (v <= fence && !(v <= out.threshold)) {
      out.threshold = v;
    }
  }
  for (const double v : out.index) {
    out.flagged.push_back(is_missing(v) ? -1 : v > out.threshold ? 1 : 0);
  }
  return out;
}

std::vector<int> outside_range(const Columns& training, const Columns& fresh) {
  check_that(training.p == fresh.p, "the data must have the same columns");
  std::vector<int> out;
  for (int j = 0; j < fresh.p; j++) {
    double low = INF, high = -INF;
    for (int i = 0; i < training.n; i++) {
      const double v = training.column(j)[i];
      if (!is_missing(v)) {
        low = std::min(low, v);
        high = std::max(high, v);
      }
    }
    for (int i = 0; i < fresh.n; i++) {
      const double v = fresh.column(j)[i];
      out.push_back(!is_missing(v) && (v < low || v > high) ? 1 : 0);
    }
  }
  return out;
}

}  // namespace bart
