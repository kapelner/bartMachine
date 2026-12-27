#include "bart_core.h"
#include "bart_independence.h"

#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <stdexcept>
#include <utility>

namespace bart {

IndependenceTest ljung_box(const std::vector<double>& residuals_in_order, int max_lag) {
  const int n = static_cast<int>(residuals_in_order.size());
  IndependenceTest out;
  out.n = n;
  out.df = max_lag;
  if (max_lag < 1 || max_lag >= n) {
    throw std::invalid_argument("max_lag must be at least 1 and less than the number of residuals");
  }
  double mean = 0;
  for (double e : residuals_in_order) {
    mean += e;
  }
  mean /= n;
  std::vector<double> z(n);
  double c0 = 0;
  for (int t = 0; t < n; t++) {
    z[t] = residuals_in_order[t] - mean;
    c0 += z[t] * z[t];
  }
  if (!(c0 > 0)) {
    return out;  // constant residuals: NaN
  }
  double q = 0;
  for (int k = 1; k <= max_lag; k++) {
    double ck = 0;
    for (int t = k; t < n; t++) {
      ck += z[t] * z[t - k];
    }
    const double r = ck / c0;
    q += r * r / (n - k);
  }
  out.statistic = static_cast<double>(n) * (n + 2) * q;
  out.p_value = chisq_upper_tail(out.statistic, max_lag);
  return out;
}

namespace {

double durbin_watson_statistic(const std::vector<double>& e) {
  double num = 0, den = 0;
  for (std::size_t t = 0; t < e.size(); t++) {
    den += e[t] * e[t];
    if (t > 0) {
      const double d = e[t] - e[t - 1];
      num += d * d;
    }
  }
  return num / den;
}

}  // namespace

IndependenceTest durbin_watson(const std::vector<double>& residuals_in_order, int num_permutations, std::int64_t seed) {
  IndependenceTest out;
  out.n = static_cast<int>(residuals_in_order.size());
  if (out.n < 3 || num_permutations < 1) {
    throw std::invalid_argument("the Durbin-Watson test needs at least 3 residuals and 1 permutation");
  }
  out.statistic = durbin_watson_statistic(residuals_in_order);
  if (std::isnan(out.statistic)) {
    return out;
  }
  const double observed = std::fabs(out.statistic - 2), slack = 1e-12 * std::max(1.0, observed);
  Rng rng(seed);
  std::vector<double> shuffled = residuals_in_order;
  int at_least = 0;
  for (int b = 0; b < num_permutations; b++) {
    check_for_interrupt();
    rng.shuffle(shuffled);
    if (std::fabs(durbin_watson_statistic(shuffled) - 2) >= observed - slack) {
      at_least++;
    }
  }
  out.p_value = static_cast<double>(at_least + 1) / (num_permutations + 1);
  return out;
}

namespace {

// the between-group sum of squares about the mean of all residuals
double between_group_squares(const std::vector<double>& e, const std::vector<int>& group, const std::vector<int>& size, double mean,
                             std::vector<double>& sums) {
  std::fill(sums.begin(), sums.end(), 0.0);
  for (std::size_t i = 0; i < e.size(); i++) {
    sums[group[i]] += e[i];
  }
  double ssb = 0;
  for (std::size_t g = 0; g < sums.size(); g++) {
    if (size[g] > 0) {
      const double d = sums[g] / size[g] - mean;
      ssb += size[g] * d * d;
    }
  }
  return ssb;
}

}  // namespace

IndependenceTest group_test(const std::vector<double>& residuals, const std::vector<int>& group, int num_permutations, std::int64_t seed) {
  const int n = static_cast<int>(residuals.size());
  if (static_cast<int>(group.size()) != n || num_permutations < 1) {
    throw std::invalid_argument("the group test needs one group per residual and at least 1 permutation");
  }
  int num_groups = 0;
  for (int g : group) {
    if (g < 0) {
      throw std::invalid_argument("groups must be numbered from 0");
    }
    num_groups = std::max(num_groups, g + 1);
  }
  std::vector<int> size(num_groups, 0);
  for (int g : group) {
    size[g]++;
  }
  const int occupied = static_cast<int>(std::count_if(size.begin(), size.end(), [](int s) { return s > 0; }));
  IndependenceTest out;
  out.n = n;
  if (occupied < 2 || n - occupied < 1) {
    return out;  // nothing to compare: NaN
  }
  double mean = 0;
  for (double e : residuals) {
    mean += e;
  }
  mean /= n;
  double sst = 0;
  for (double e : residuals) {
    sst += (e - mean) * (e - mean);
  }
  std::vector<double> sums(num_groups);
  const double ssb = between_group_squares(residuals, group, size, mean, sums);
  double sum_sq_sizes = 0;
  for (int s : size) {
    sum_sq_sizes += static_cast<double>(s) * s;
  }
  const double msb = ssb / (occupied - 1), msw = (sst - ssb) / (n - occupied), n0 = (n - sum_sq_sizes / n) / (occupied - 1);
  out.statistic = (msb - msw) / (msb + (n0 - 1) * msw);
  const double slack = 1e-12 * std::max(1.0, sst);
  Rng rng(seed);
  std::vector<double> shuffled = residuals;
  int at_least = 0;
  for (int b = 0; b < num_permutations; b++) {
    check_for_interrupt();
    rng.shuffle(shuffled);
    if (between_group_squares(shuffled, group, size, mean, sums) >= ssb - slack) {
      at_least++;
    }
  }
  out.p_value = static_cast<double>(at_least + 1) / (num_permutations + 1);
  return out;
}

namespace {

// sum over the edges i < j of z_i z_j
double edge_cross_products(const std::vector<double>& z, const std::vector<std::pair<int, int>>& edges) {
  double s = 0;
  for (const auto& [i, j] : edges) {
    s += z[i] * z[j];
  }
  return s;
}

}  // namespace

IndependenceTest morans_i(const std::vector<double>& residuals, const double* coordinates, int d, int k, int num_permutations,
                          std::int64_t seed) {
  const int n = static_cast<int>(residuals.size());
  if (d < 1 || k < 1 || k >= n || num_permutations < 1) {
    throw std::invalid_argument("Moran's I needs coordinates, 1 <= k < the number of residuals and at least 1 permutation");
  }
  // the k nearest neighbours of every row, ties broken by row number
  std::vector<std::pair<int, int>> edges;
  std::vector<std::pair<double, int>> distances(n - 1);
  for (int i = 0; i < n; i++) {
    check_for_interrupt();
    int m = 0;
    for (int j = 0; j < n; j++) {
      if (j == i) {
        continue;
      }
      double s = 0;
      for (int c = 0; c < d; c++) {
        const double diff = coordinates[static_cast<std::size_t>(c) * n + i] - coordinates[static_cast<std::size_t>(c) * n + j];
        s += diff * diff;
      }
      distances[m++] = {s, j};
    }
    std::partial_sort(distances.begin(), distances.begin() + k, distances.end());
    for (int r = 0; r < k; r++) {
      const int j = distances[r].second;
      edges.emplace_back(std::min(i, j), std::max(i, j));
    }
  }
  std::sort(edges.begin(), edges.end());
  edges.erase(std::unique(edges.begin(), edges.end()), edges.end());  // symmetric: an edge if either is a neighbour of the other
  IndependenceTest out;
  out.n = n;
  double mean = 0;
  for (double e : residuals) {
    mean += e;
  }
  mean /= n;
  std::vector<double> z(n);
  double ss = 0;
  for (int i = 0; i < n; i++) {
    z[i] = residuals[i] - mean;
    ss += z[i] * z[i];
  }
  if (!(ss > 0) || edges.empty()) {
    return out;
  }
  const double scale = static_cast<double>(n) / (2.0 * edges.size()) * 2.0 / ss;  // (n / W) / sum z^2, with W = 2 * edges and 2 per edge
  const double observed = edge_cross_products(z, edges);
  out.statistic = scale * observed;
  const double slack = 1e-12 * std::max(1.0, ss);
  Rng rng(seed);
  int at_least = 0;
  for (int b = 0; b < num_permutations; b++) {
    check_for_interrupt();
    rng.shuffle(z);
    if (edge_cross_products(z, edges) >= observed - slack) {
      at_least++;
    }
  }
  out.p_value = static_cast<double>(at_least + 1) / (num_permutations + 1);
  return out;
}

}  // namespace bart
