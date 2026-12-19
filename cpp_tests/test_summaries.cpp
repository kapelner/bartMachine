#include "bart_core.h"

#include "bart_math.h"
#include "bart_model.h"
#include "bart_rng.h"
#include "bart_summaries.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <numeric>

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
