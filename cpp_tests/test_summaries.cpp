#include "bart_core.h"

#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_rng.h"
#include "bart_summaries.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <numeric>
#include <string>

namespace {
struct Fitted {
  int n = 150, p = 3;
  std::vector<double> x, y;
  bart::ModelSpec spec;
  bart::ModelResult model;
  bart::ForestView view() const { return model.view(spec, p); }
  explicit Fitted(bool classes) : x(450), y(150) {
    bart::Rng rng(2);
    for (double& v : x) {
      v = rng.uniform();
    }
    for (int i = 0; i < n; i++) {
      y[i] = classes ? x[i] > 0.5 : 4 * x[i] + 0.1 * rng.gaussian();
    }
    spec.settings.classification = classes;
    spec.settings.num_trees = 8;
    spec.num_samples = 90;
    spec.has_seed = true;
    model = bart::build_model(spec, std::make_shared<const bart::Predictors>(x, n, p), y, false, 1, nullptr);
  }
};
}  // namespace

TEST_CASE("intervals are the same from a matrix of draws and from the trees, on any number of threads") {
  for (const bool classes : {false, true}) {
    const Fitted f(classes);
    std::vector<double> draws(150 * 90);
    bart::predict(f.view(), f.model.scale, f.x.data(), 150, 1, draws.data(), nullptr);
    const bart::DrawsOfRows from_matrix = bart::draws_in_matrix(draws.data(), 150, 90), from_trees = bart::draws_of_forest(f.view(), f.model.scale, f.x.data(), 150);
    std::vector<double> a(300), b(300);
    bart::credible_intervals(from_matrix, 150, 90, 0.9, 1, a.data());
    bart::credible_intervals(from_trees, 150, 90, 0.9, 4, b.data());
    CHECK(a == b);
    std::vector<double> row(90);
    for (int g = 0; g < 90; g++) {
      row[g] = draws[g * 150 + 100];
    }
    CHECK(a[100] == bart::quantile_type7(row, (1 - 0.9) / 2));
    bart::prediction_intervals(from_matrix, 150, 90, f.model.kept_sigsqs.data(), 0.9, 500, 3, 1, a.data());
    bart::prediction_intervals(from_trees, 150, 90, f.model.kept_sigsqs.data(), 0.9, 500, 3, 4, b.data());
    CHECK(a == b);
  }
}

TEST_CASE("quantiles of a mixture of normal distributions") {
  std::vector<double> z(4), cdfs(4);
  const std::vector<double> one = {2, 2, 2, 2}, same = {1 / 3.0, 1 / 3.0, 1 / 3.0, 1 / 3.0}, means = {0, 1, 100, 101}, precisions = {1, 2, 0.5, 1000};
  CHECK(bart::mixture_quantile(one.data(), same.data(), 4, 0.975, z.data(), cdfs.data()) == Catch::Approx(2 + 3 * 1.959963984540054).epsilon(1e-10));
  for (const double p : {1e-6, 0.025, 0.3, 0.5, 0.6, 0.9, 0.975, 1 - 1e-6}) {  // also in the gap between the two halves, where the density is 0
    const double y = bart::mixture_quantile(means.data(), precisions.data(), 4, p, z.data(), cdfs.data());
    double cdf = 0;
    for (int g = 0; g < 4; g++) {
      cdf += bart::normal_cdf((y - means[g]) * precisions[g]) / 4;
    }
    CHECK(cdf == Catch::Approx(p).margin(1e-7));
  }
  CHECK(bart::mixture_quantile(means.data(), precisions.data(), 4, 0, z.data(), cdfs.data()) == -bart::INF);
  // the simulated intervals come close to these, which do not depend on the number of threads
  const Fitted f(false);
  const bart::DrawsOfRows draws = bart::draws_of_forest(f.view(), f.model.scale, f.x.data(), 150);
  std::vector<double> exact(300), again(300), simulated(300);
  bart::prediction_intervals(draws, 150, 90, f.model.kept_sigsqs.data(), 0.9, 0, 3, 1, exact.data());
  bart::prediction_intervals(draws, 150, 90, f.model.kept_sigsqs.data(), 0.9, 0, 4, 4, again.data());
  CHECK(exact == again);
  bart::prediction_intervals(draws, 150, 90, f.model.kept_sigsqs.data(), 0.9, 200000, 3, 4, simulated.data());
  for (int i = 0; i < 300; i++) {
    CHECK(exact[i] == Catch::Approx(simulated[i]).margin(0.02 * (exact[150 + i % 150] - exact[i % 150])));
  }
}

TEST_CASE("partial dependence is the average prediction with a predictor set to a value") {
  for (const bool classes : {false, true}) {
    const Fitted f(classes);
    std::vector<int> all(150), some = {5, 5, 80, 149};
    for (int i = 0; i < 150; i++) {
      all[i] = i;
    }
    const std::vector<double> pd = bart::partial_dependence(f.view(), f.model.scale, f.x.data(), 150, 0, {2}, {0.2, 0.9}, {all, some}, 1);
    CHECK(pd == bart::partial_dependence(f.view(), f.model.scale, f.x.data(), 150, 0, {2}, {0.2, 0.9}, {all, some}, 4));
    std::vector<double> changed = f.x, draws(150 * 90);
    std::fill_n(changed.begin(), 150, 0.9);
    std::fill_n(changed.begin() + 300, 150, 0.0);
    bart::predict(f.view(), f.model.scale, changed.data(), 150, 1, draws.data(), nullptr);
    for (const int g : {0, 45, 89}) {
      double mean = 0;
      for (int i : some) {
        const double v = draws[g * 150 + i];
        mean += (classes ? bart::normal_quantile_exact(v) : v) / 4;
      }
      CHECK(pd[g * 2 + 1] == Catch::Approx(mean).margin(1e-8));
    }
    CHECK(pd[45 * 2 + 1] > pd[45 * 2]);
    // many values over the same rows, in any order, one of them missing, and missing values in the data: as one prediction each
    changed = f.x;
    for (int i = 0; i < 150; i += 7) {
      changed[150 + i] = bart::NaN;
    }
    const std::vector<double> values = {0.7, 0.1, bart::NaN, 0.7, 2, -1, 0.35};
    const std::vector<double> many = bart::partial_dependence(f.view(), f.model.scale, changed.data(), 150, 0, {}, values, std::vector<std::vector<int>>(7, all), 3);
    for (int v = 0; v < 7; v++) {
      std::fill_n(changed.begin(), 150, values[v]);
      bart::predict(f.view(), f.model.scale, changed.data(), 150, 1, draws.data(), nullptr);
      for (const int g : {0, 89}) {
        double mean = 0;
        for (int i = 0; i < 150; i++) {
          mean += (classes ? bart::normal_quantile_exact(draws[g * 150 + i]) : draws[g * 150 + i]) / 150;
        }
        CHECK(many[g * 7 + v] == Catch::Approx(mean).margin(1e-8));
      }
    }
  }
}

TEST_CASE("interactions are counted in both directions") {
  // two models of two predictors; counts[i + 2 j]
  const std::vector<int> counts = {3, 4, 10, 7, 5, 0, 20, 9};
  const bart::InteractionSummary s = bart::summarize_interactions(counts.data(), 2, 2);
  CHECK(s.mean[2] == 17);  // 14 and 20
  CHECK(s.sd[2] == Catch::Approx(std::sqrt(18.0)));
  CHECK(s.mean[0] == 4);
  CHECK(std::isnan(s.mean[1]));
  CHECK(std::isnan(bart::summarize_interactions(counts.data(), 2, 1).sd[0]));
}

TEST_CASE("descriptions of nodes and projection weights") {
  const Fitted f(false);
  const bart::ForestView view = f.view();
  std::vector<int> leaf(150);
  bart::find_leaves(view, 17, f.x.data(), 150, leaf.data());
  const std::vector<bart::NodeDescription> nodes = bart::describe_tree(view, 17, leaf, nullptr, 0.1, 0.1);
  CHECK(nodes[0].location == "P");
  CHECK(nodes[0].num_records == 150);
  for (std::size_t i = 0; i < nodes.size(); i++) {
    CHECK((nodes[i].is_leaf || nodes[i].num_records == nodes[nodes[i].left].num_records + nodes[nodes[i].left + 1].num_records));
    CHECK((i == 0 || static_cast<int>(nodes[i].location.size()) == nodes[i].depth));
  }
  const std::vector<double> w = bart::projection_weights(view, f.x.data(), 150, f.x.data(), 150, 1);
  CHECK(w == bart::projection_weights(view, f.x.data(), 150, f.x.data(), 150, 4));
  std::vector<double> one_by_one(150 * 150, 0.0);
  for (int k = 0; k < view.num_total_trees(); k++) {
    bart::find_leaves(view, k, f.x.data(), 150, leaf.data());
    for (int i = 0; i < 150; i++) {
      for (int s = 0; s < 150; s++) {
        one_by_one[i * 150 + s] += leaf[i] == leaf[s] ? 1.0 / std::count(leaf.begin(), leaf.end(), leaf[i]) / view.num_total_trees() : 0.0;
      }
    }
  }
  for (int i = 0; i < 150 * 150; i++) {
    REQUIRE(w[i] == Catch::Approx(one_by_one[i]).margin(1e-13));
  }
  double row = 0;
  for (int i = 0; i < 150; i++) {
    row += w[i * 150 + 3];
  }
  CHECK(row == Catch::Approx(1));
}

TEST_CASE("the trees of a sample, the leaves shared with training rows, and what the posterior of a leaf value needs") {
  const Fitted f(false);
  const bart::ForestView view = f.view();
  const std::vector<std::vector<bart::NodeDescription>> trees = bart::describe_sample(view, 2, f.x.data(), 150, nullptr, 0.1, 0.2);
  REQUIRE(static_cast<int>(trees.size()) == view.num_trees);
  std::vector<int> leaf(150);
  for (int m = 0; m < view.num_trees; m++) {
    bart::find_leaves(view, 2 * view.num_trees + m, f.x.data(), 150, leaf.data());
    const std::vector<bart::NodeDescription> one = bart::describe_tree(view, 2 * view.num_trees + m, leaf, nullptr, 0.1, 0.2);
    REQUIRE(one.size() == trees[m].size());
    for (std::size_t i = 0; i < one.size(); i++) {
      CHECK(one[i].num_records == trees[m][i].num_records);
      CHECK((one[i].is_leaf ? one[i].posterior_variance == trees[m][i].posterior_variance : std::isnan(trees[m][i].posterior_variance)));
    }
  }
  CHECK(bart::describe_sample(view, 2, nullptr, 0, nullptr, 0.1, 0.2)[0][0].num_records == -1);
  CHECK_THROWS(bart::describe_sample(view, view.num_samples, nullptr, 0, nullptr, 0.1, 0.2));
  // same_leaf_indicators: row s of the first 7 and training row i, as the leaves say
  std::vector<unsigned char> same(static_cast<std::size_t>(7) * view.num_samples * view.num_trees * 150);
  std::vector<double> x_star;  // the first 7 rows
  for (int j = 0; j < f.p; j++) {
    x_star.insert(x_star.end(), f.x.begin() + 150 * j, f.x.begin() + 150 * j + 7);
  }
  bart::same_leaf_indicators(view, f.x.data(), 150, x_star.data(), 7, same.data());
  long agree = 0;
  for (int g = 0; g < view.num_samples; g++) {
    for (int m = 0; m < view.num_trees; m++) {
      bart::find_leaves(view, g * view.num_trees + m, f.x.data(), 150, leaf.data());
      for (int i = 0; i < 150; i++) {
        for (int s = 0; s < 7; s++) {
          agree += same[s + 7 * (g + static_cast<std::size_t>(view.num_samples) * (m + static_cast<std::size_t>(view.num_trees) * i))] == (leaf[s] == leaf[i]);
        }
      }
    }
  }
  CHECK(agree == static_cast<long>(same.size()));
  // R's ((3 or 1/2) / (k sqrt(m)))^2, and the sigma^2 of the iteration before a kept sample: 2 chains of burn-in 3 and 4 kept samples thinned by 2,
  // a record of 3 + 2 * 4 + 1 = 12 rows per chain
  CHECK(bart::leaf_prior_variance(false, 2, 50) == (0.5 / (2 * std::sqrt(50.0))) * (0.5 / (2 * std::sqrt(50.0))));
  CHECK(bart::leaf_prior_variance(true, 2, 50) == (3 / (2 * std::sqrt(50.0))) * (3 / (2 * std::sqrt(50.0))));
  std::vector<double> record(24);
  std::iota(record.begin(), record.end(), 0.0);
  CHECK(bart::sigsq_before_kept_sample(true, record.data(), 8, 2, 3, 2, 0, 2) == 1);
  CHECK(std::isnan(bart::sigsq_before_kept_sample(false, nullptr, 8, 2, 3, 2, 0, 2)));
  CHECK(bart::sigsq_before_kept_sample(false, record.data(), 8, 2, 3, 2, 0, 2) == 3 / 4.0);         // iteration 4, row 3 of chain 0
  CHECK(bart::sigsq_before_kept_sample(false, record.data(), 8, 2, 3, 2, 5, 2) == (12 + 5) / 4.0);  // iteration 6, row 5 of chain 1
  CHECK(std::isnan(bart::sigsq_before_kept_sample(false, record.data(), 1, 1, 0, 1, 0, 2)));       // the starting trees
}

TEST_CASE("reduce_matrix: plain double sums and means of rows or columns in index order, NaN left out on request") {
  // 3 x 2, column-major
  const std::vector<double> x = {1, 2, 3, 10, std::numeric_limits<double>::quiet_NaN(), 30};
  CHECK(bart::reduce_matrix(x.data(), 3, 2, false, false, true) == std::vector<double>{6, 40});
  CHECK(bart::reduce_matrix(x.data(), 3, 2, false, true, true) == std::vector<double>{2, 20});
  const std::vector<double> rows = bart::reduce_matrix(x.data(), 3, 2, true, true, true);
  CHECK(rows == std::vector<double>{5.5, 2, 16.5});
  CHECK(std::isnan(bart::reduce_matrix(x.data(), 3, 2, false, true, false)[1]));
  const std::vector<double> nan_only = {std::numeric_limits<double>::quiet_NaN()};
  CHECK(std::isnan(bart::reduce_matrix(nan_only.data(), 1, 1, false, true, true)[0]));
  // the order is fixed: ((1 + 1e-16) + 1e-16) - 1 in doubles is 0, not the 2e-16 of a wider sum
  const std::vector<double> v = {1, 1e-16, 1e-16, -1};
  CHECK(bart::reduce_matrix(v.data(), 4, 1, false, false, false)[0] == ((1.0 + 1e-16) + 1e-16) - 1.0);
}

// ---- summarize_posterior_via

namespace {
double median_of(std::vector<double> draws) {
  std::vector<double> kept;
  return bart::median_of_draws(draws, kept);
}
double mode_of(std::vector<double> draws) { return bart::mode_of_draws(draws); }

// 1000 draws of exp(a Gaussian): skewed, so that mean, median and mode differ
std::vector<double> skewed(int n, std::uint64_t seed) {
  bart::Rng rng(seed);
  std::vector<double> x(n);
  for (double& v : x) {
    v = std::exp(0.5 * rng.gaussian());
  }
  return x;
}

// The definition of the mode: the highest of 512 points from the 1st to the 99th percentile
double mode_by_definition(std::vector<double> x) {
  const int n = static_cast<int>(x.size());
  const double mean = std::accumulate(x.begin(), x.end(), 0.0) / n;
  double squares = 0;
  for (const double v : x) {
    squares += (v - mean) * (v - mean);
  }
  const double iqr = (bart::quantile_type7(x, 0.75) - bart::quantile_type7(x, 0.25)) / 1.34;
  const double bandwidth = 0.9 * std::min(std::sqrt(squares / (n - 1)), iqr) * std::pow(n, -0.2);
  const double from = bart::quantile_type7(x, 0.01), to = bart::quantile_type7(x, 0.99);
  double best = 0, highest = -1;
  for (int k = 0; k < 512; k++) {
    const double at = from + k * (to - from) / 511;
    double density = 0;
    for (const double v : x) {
      density += std::exp(-0.5 * (v - at) / bandwidth * (v - at) / bandwidth);
    }
    if (density > highest) {
      highest = density;
      best = at;
    }
  }
  return best;
}
}  // namespace

TEST_CASE("the median of draws is their quantile at 1/2") {
  for (const int n : {1, 2, 3, 4, 90, 101, 1000}) {
    std::vector<double> x = skewed(n, 5), y = x;
    CHECK(median_of(x) == bart::quantile_type7(y, 0.5));
  }
  CHECK(median_of({3, 1, 2}) == 2);
  CHECK(median_of({4, 1, 3, 2}) == 2.5);
  CHECK(std::isnan(median_of({})));
  CHECK(std::isnan(median_of({1, bart::NaN, 3})));
  CHECK(median_of({1, 2, bart::INF}) == 2);
  CHECK(median_of({1, 2, bart::INF, bart::INF}) == bart::INF);
  CHECK(median_of({1, bart::INF, bart::INF, bart::INF}) == bart::INF);
  CHECK(median_of({1, 2, 3, 1e308}) == 2.5);
  CHECK(median_of({1.6e308, 1.7e308}) < bart::INF);
  CHECK(median_of({-1.7e308, 1.7e308}) == 0);
}

TEST_CASE("the median by a sample, one pass and a selection is that of a full sort, with every kernel") {
  const std::string in_use = bart::kernels().name;
  bart::Rng rng(11);
  const auto uniform = [&](int below) { return std::min(below - 1, static_cast<int>(below * rng.uniform())); };
  const auto bits = [](double v) {
    std::uint64_t b;
    std::memcpy(&b, &v, sizeof b);
    return b;
  };
  std::vector<int> sizes{4000, 4001, 5003, 10000};
  for (int n = 1; n <= 300; n++) {
    sizes.push_back(n);
  }
  for (int i = 0; i < 300; i++) {
    sizes.push_back(300 + uniform(1500));
  }
  for (const int n : sizes) {
    for (int kind = 0; kind < 9; kind++) {
      std::vector<double> x(n);
      double last = 0;
      for (int i = 0; i < n; i++) {
        const double z = rng.gaussian();
        if (i == 0 || uniform(4) == 0) {
          last = z;
        }
        x[i] = kind == 0   ? z
               : kind == 1 ? std::exp(5 * z)                       // a heavy tail
               : kind == 2 ? last                                  // a chain that often stays
               : kind == 3 ? std::round(z)                         // mostly ties, half of them around 0
               : kind == 4 ? 2.5                                   // constant
               : kind == 5 ? (uniform(3) == 0 ? bart::INF : z)     // infinite draws
               : kind == 6 ? (uniform(2) == 0 ? bart::INF : -bart::INF)
               : kind == 7 ? (i % std::max(1, n / 64) == n / 128 ? 100 + z : z)  // a sample at even strides that misleads
                           : i + 0.5 * z;                          // a trend
      }
      std::vector<double> sorted = x;
      std::sort(sorted.begin(), sorted.end());
      const double a = sorted[(n - 1) / 2], b = sorted[n / 2], expected = a == b ? a : b - a < bart::INF ? a + 0.5 * (b - a) : a / 2 + b / 2;
      std::vector<double> with_nan = x;
      with_nan[uniform(n)] = bart::NaN;
      for (const std::string& name : bart::kernel_names()) {
        REQUIRE(bart::use_kernels(name));
        CAPTURE(name, n, kind);
        const double median = median_of(x);
        if (std::isnan(expected)) {  // half of the draws -Inf, half Inf
          CHECK(std::isnan(median));
        } else if (expected == 0) {
          CHECK(median == 0);
        } else {
          CHECK(bits(median) == bits(expected));
        }
        CHECK(std::isnan(median_of(with_nan)));
      }
    }
  }
  // zeros of both signs: the one that a selection in all of them gives
  for (const int n : {256, 257, 1000, 1001}) {
    std::vector<double> x(n);
    for (double& v : x) {
      v = uniform(2) == 0 ? 0.0 : -0.0;
    }
    std::vector<double> y = x;
    std::nth_element(y.begin(), y.begin() + n / 2, y.end());
    const double expected = n % 2 == 1 ? y[n / 2] : *std::max_element(y.begin(), y.begin() + n / 2);
    for (const std::string& name : bart::kernel_names()) {
      REQUIRE(bart::use_kernels(name));
      CHECK(bits(median_of(x)) == bits(expected));
    }
    CHECK(bits(median_of(std::vector<double>(n, -0.0))) == bits(-0.0));
  }
  bart::use_kernels(in_use);
}

TEST_CASE("the mode of draws is the peak of their kernel density") {
  for (const int n : {20, 101, 1000, 3000}) {
    const std::vector<double> x = skewed(n, 7);
    std::vector<double> sorted = x;
    std::sort(sorted.begin(), sorted.end());
    const double mode = mode_of(x);
    CHECK(std::fabs(mode - mode_by_definition(x)) < 1e-9);
    CHECK(mode == mode_of(sorted));  // whatever the order of the draws
    CHECK(mode >= sorted.front());
    CHECK(mode <= sorted.back());
  }
  const std::vector<double> x = skewed(1000, 7);
  CHECK(mode_of(x) < median_of(x));  // the true ones are exp(-1/4) and 1
  CHECK(std::fabs(mode_of(x) - std::exp(-0.25)) < 0.15);
}

TEST_CASE("the mode with ties, constant, few, huge and infinite draws") {
  CHECK(mode_of({2, 2, 2, 2}) == 2);
  CHECK(mode_of({5}) == 5);
  CHECK(std::isnan(mode_of({})));
  CHECK(std::isnan(mode_of({1, bart::NaN})));
  const double of_two = mode_of({1, 3});
  CHECK((of_two >= 1 && of_two <= 3));
  std::vector<double> ties(1000, 3.0);  // the IQR is 0, the standard deviation is not
  ties[0] = 1;
  ties[1] = 9;
  CHECK(mode_of(ties) == 3);
  // draws that are large without bound leave the mode where the others have theirs
  const std::vector<double> x = skewed(1000, 7);
  const double mode = mode_of(x);
  for (const double far : {1e6, 1e97, 1e300, bart::INF}) {
    std::vector<double> with_far = x;
    for (int i = 0; i < 50; i++) {
      with_far[i * 20] = far;
    }
    CHECK(std::fabs(mode_of(with_far) - mode) < 0.15);
  }
  std::vector<double> many = x;  // infinite: fewer than half are left out, and with half of them the median is infinite, and so is this
  std::fill(many.begin(), many.begin() + 499, bart::INF);
  CHECK(std::isfinite(mode_of(many)));
  many[499] = bart::INF;
  CHECK(mode_of(many) == bart::INF);
  // the scale does not matter, up to the largest doubles
  std::vector<double> large = x;
  for (double& v : large) {
    v *= std::ldexp(1, 1000);
  }
  CHECK(mode_of(large) == mode * std::ldexp(1, 1000));
  const double of_opposite = mode_of({-1.7e308, -1.7e308, 1.7e308, 1.7e308});
  CHECK(std::isfinite(of_opposite));
}

TEST_CASE("medians and modes of rows are the same from a matrix and from the trees, on any number of threads") {
  const Fitted f(false);
  std::vector<double> draws(150 * 90), one(150), other(150);
  bart::predict(f.view(), f.model.scale, f.x.data(), 150, 1, draws.data(), nullptr);
  const bart::DrawsOfRows from_matrix = bart::draws_in_matrix(draws.data(), 150, 90), from_trees = bart::draws_of_forest(f.view(), f.model.scale, f.x.data(), 150);
  for (const bart::PosteriorSummary summary : {bart::PosteriorSummary::median, bart::PosteriorSummary::mode}) {
    bart::summarize_draws(from_matrix, 150, 90, summary, 1, one.data());
    for (const int threads : {1, 2, 7}) {
      std::fill(other.begin(), other.end(), 0.0);
      bart::summarize_draws(from_trees, 150, 90, summary, threads, other.data());
      CHECK(one == other);
    }
    std::vector<double> row(90);
    for (int g = 0; g < 90; g++) {
      row[g] = draws[g * 150 + 149];
    }
    CHECK(one[149] == (summary == bart::PosteriorSummary::median ? median_of(row) : mode_of(row)));
  }
  CHECK_THROWS_AS(bart::summarize_draws(from_matrix, 150, 90, bart::PosteriorSummary::mean, 1, one.data()), std::invalid_argument);
  CHECK(bart::posterior_summary_of("mode") == bart::PosteriorSummary::mode);
  CHECK_THROWS_AS(bart::posterior_summary_of("average"), std::invalid_argument);
}

TEST_CASE("means that a few draws rule are counted") {
  // 70 rows: in two blocks; of each row 1000 draws that are well behaved
  const int n = 70, num_draws = 1000;
  const std::vector<double> x = skewed(n * num_draws, 3);
  CHECK(bart::count_unreliable_means(x.data(), n, num_draws, 2) == 0);
  std::vector<double> draws = x;
  draws[5 * n + 3] = 1e97;                   // one draw has all the weight
  draws[9 * n + 69] = bart::INF;             // the mean is infinite
  draws[7 * n + 10] = 2;                     // nothing unusual
  for (int g = 0; g < 50; g++) {
    draws[g * 20 * n + 20] = 1e300;          // 5% of the draws have it all; their squares overflow
  }
  for (int g = 0; g < 200; g++) {
    draws[g * 5 * n + 30] = 1e300;           // 20%: not few
  }
  for (const int threads : {1, 3}) {
    CHECK(bart::count_unreliable_means(draws.data(), n, num_draws, threads) == 3);
  }
  const std::vector<double> zeros(n * num_draws, 0.0);  // exp() of a very low f
  CHECK(bart::count_unreliable_means(zeros.data(), n, num_draws, 1) == 0);
  CHECK(bart::unreliable_means_warning(0, 70).empty());
  CHECK(bart::unreliable_means_warning(3, 70).find("3 of the 70 rows") != std::string::npos);
}
