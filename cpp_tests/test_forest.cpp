#include "bart_core.h"

#include "bart_forest.h"
#include "bart_math.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <functional>
#include <limits>

namespace {

struct Forest {
  bart::ForestArrays a;
  int num_trees, num_samples, p;
  bart::ForestView view() const {
    return {num_samples, num_trees, p, a.tree_start.data(), a.split_attribute.data(), a.value.data(), a.left_child.data(), a.missing_right.data()};
  }
};

// random trees, in breadth-first order as the engine writes them
Forest random_forest(bart::Rng& rng, int num_samples, int num_trees, int p, double split_prob, int max_nodes) {
  Forest f;
  f.num_trees = num_trees;
  f.num_samples = num_samples;
  f.p = p;
  for (int k = 0; k < num_trees * num_samples; k++) {
    int size = 1;
    for (int i = 0; i < size; i++) {
      const bool split = size + 2 <= max_nodes && rng.uniform() < split_prob;
      f.a.split_attribute.push_back(split ? static_cast<int>(rng.uniform() * p) : -1);
      f.a.value.push_back(rng.gaussian());
      f.a.left_child.push_back(split ? size : -1);
      f.a.missing_right.push_back(split && rng.uniform() < 0.5);
      size += split ? 2 : 0;
    }
    f.a.tree_start.push_back(static_cast<int>(f.a.value.size()));
  }
  return f;
}

// the definition in inst/export_format.md
double tree_value(const Forest& f, int k, const std::vector<double>& x, int n, int i) {
  const int start = f.a.tree_start[k];
  int node = 0;
  while (f.a.split_attribute[start + node] >= 0) {
    const double v = x[static_cast<std::size_t>(f.a.split_attribute[start + node]) * n + i];
    const bool right = std::isnan(v) ? f.a.missing_right[start + node] : v > f.a.value[start + node];
    node = f.a.left_child[start + node] + right;
  }
  return f.a.value[start + node];
}

}  // namespace

TEST_CASE("predictions are the sums of the trees, whatever the number of rows, threads and nodes") {
  bart::Rng rng(1);
  for (int max_nodes : {1, 3, 15, 61, 63, 65, 301}) {
    const Forest f = random_forest(rng, 5, 7, 3, 0.75, max_nodes);
    CHECK_NOTHROW(f.view().validate(f.a.value.size(), f.a.tree_start.size()));
    for (int n : {1, 4, 5, 63, 64, 65, 200, 1499, 1500, 1601}) {  // few and many records are evaluated in other ways
      std::vector<double> x(static_cast<std::size_t>(n) * 3);
      for (double& v : x) {
        v = rng.uniform() < 0.15 ? bart::NaN : rng.uniform() < 0.1 ? f.a.value[0] : rng.gaussian();
      }
      for (bool classification : {false, true}) {
        bart::ResponseScale scale;
        scale.classification = classification;
        scale.y_min = -3;
        scale.y_max = 4;
        std::vector<double> draws(static_cast<std::size_t>(n) * 5), mean(n), draws3(draws), mean3(mean);
        bart::predict(f.view(), scale, x.data(), n, 1, draws.data(), mean.data());
        bart::predict(f.view(), scale, x.data(), n, 3, draws3.data(), nullptr);
        bart::predict(f.view(), scale, x.data(), n, 3, nullptr, mean3.data());
        CHECK(draws == draws3);
        CHECK(mean == mean3);
        bool ok = true;
        for (int i = 0; i < n; i++) {
          double total = 0;
          for (int g = 0; g < 5; g++) {
            double sum = 0;
            for (int m = 0; m < 7; m++) {
              sum += tree_value(f, g * 7 + m, x, n, i);
            }
            ok = ok && draws[static_cast<std::size_t>(g) * n + i] == scale.to_response(sum);
            total += scale.to_response(sum);
          }
          ok = ok && (classification ? mean[i] == total / 5 : std::fabs(mean[i] - total / 5) < 1e-12 * (1 + std::fabs(total)));
        }
        CHECK(ok);
        // a row gets the same bits alone
        std::vector<double> row(3);
        for (int j = 0; j < 3; j++) {
          row[j] = x[static_cast<std::size_t>(j) * n + n / 2];
        }
        double alone;
        bart::predict(f.view(), scale, row.data(), 1, 1, nullptr, &alone);
        CHECK(alone == mean[n / 2]);
      }
      std::vector<int> leaf(n);
      bart::find_leaves(f.view(), 11, x.data(), n, leaf.data());
      for (int i = 0; i < n; i++) {
        REQUIRE(f.a.split_attribute[f.a.tree_start[11] + leaf[i]] < 0);
        REQUIRE(f.a.value[f.a.tree_start[11] + leaf[i]] == tree_value(f, 11, x, n, i));
      }
    }
  }
}

TEST_CASE("counts of splits, interactions and nodes") {
  // one sample of two trees: a split on 0 above one on 2 (left) and one on 0 (right); a stump
  Forest f;
  f.num_trees = 2;
  f.num_samples = 1;
  f.p = 3;
  f.a.tree_start = {0, 7, 8};
  f.a.split_attribute = {0, 2, 0, -1, -1, -1, -1, -1};
  f.a.value = std::vector<double>(8, 0.5);
  f.a.left_child = {1, 3, 5, -1, -1, -1, -1, -1};
  f.a.missing_right = std::vector<unsigned char>(8, 0);
  std::vector<int> splits(3), trees(3), pairs(9), depths(2), nodes(2);
  bart::count_splits(f.view(), false, splits.data());
  bart::count_splits(f.view(), true, trees.data());
  bart::count_interactions(f.view(), pairs.data());
  bart::tree_shapes(f.view(), depths.data(), nodes.data());
  CHECK(splits == std::vector<int>{2, 0, 1});
  CHECK(trees == std::vector<int>{1, 0, 1});
  CHECK(pairs == std::vector<int>{1, 0, 0, 0, 0, 0, 1, 0, 0});  // (0, 0) and (0, 2), column-major
  CHECK(depths == std::vector<int>{2, 0});
  CHECK(nodes == std::vector<int>{7, 1});
}

TEST_CASE("damaged forests are refused") {
  bart::Rng rng(4);
  const Forest good = random_forest(rng, 2, 3, 4, 0.8, 15);
  const auto refused = [](const Forest& f) {
    try {
      f.view().validate(f.a.value.size(), f.a.tree_start.size());
    } catch (const std::invalid_argument&) {
      return true;
    }
    return false;
  };
  REQUIRE_FALSE(refused(good));
  int split = 0;
  while (good.a.split_attribute[split] < 0) {
    split++;
  }
  Forest f = good;
  f.a.split_attribute[split] = 4;
  CHECK(refused(f));
  for (int left : {-5, 0, 14, 1 << 30}) {
    f = good;
    f.a.left_child[split] = left;
    CHECK(refused(f));
  }
  f = good;
  f.a.tree_start[2] = f.a.tree_start[1];
  CHECK(refused(f));
  // the smallest int: the difference of two starts must not be taken before they are checked (found by the fuzzer, with a file)
  for (const int start : {std::numeric_limits<int>::min(), -1, std::numeric_limits<int>::max()}) {
    f = good;
    f.a.tree_start[2] = start;
    CHECK(refused(f));
  }
  f = good;
  f.a.tree_start.back()++;
  CHECK(refused(f));
  f = good;
  f.num_samples = 3;
  CHECK(refused(f));
}

TEST_CASE("nodes that do not form a tree are refused") {
  const auto valid = [](std::vector<int> attribute, std::vector<int> left) {
    const int size = static_cast<int>(attribute.size());
    const std::vector<int> tree_start = {0, size};
    const std::vector<double> value(size, 0.0);
    const std::vector<unsigned char> missing_right(size, 0);
    const bart::ForestView view = {1, 1, 2, tree_start.data(), attribute.data(), value.data(), left.data(), missing_right.data()};
    try {
      view.validate(size, 2);
    } catch (const std::invalid_argument&) {
      return false;
    }
    return true;
  };
  CHECK(valid({-1}, {-1}));
  CHECK(valid({0, -1, 1, -1, -1}, {1, -1, 3, -1, -1}));
  CHECK_FALSE(valid({-1, -1}, {-1, -1}));                          // a node without a parent
  CHECK_FALSE(valid({0, 0, 0, -1, -1}, {1, 3, 3, -1, -1}));        // two splits with the same daughters
  CHECK_FALSE(valid({0, -1}, {1, -1}));                            // a daughter is missing
  CHECK_FALSE(valid({0, -1, -1, 0, -1, -1}, {1, -1, -1, 3, -1, -1}));  // a split that is its own daughter
}

TEST_CASE("the forest of the mean has every tree once that keeps its splits") {
  // two trees in four samples: the first with a split that changes its value in the third sample, the second without splits
  bart::ForestArrays a;
  const double cuts[] = {0.5, 0.5, 0.7, 0.7};
  for (int g = 0; g < 4; g++) {
    a.split_attribute.insert(a.split_attribute.end(), {0, -1, -1, -1});
    a.value.insert(a.value.end(), {cuts[g], 1.0 * g, 10.0 * g, 100.0 * g});
    a.left_child.insert(a.left_child.end(), {1, -1, -1, -1});
    a.missing_right.insert(a.missing_right.end(), {1, 0, 0, 0});
    a.tree_start.push_back(4 * g + 3);
    a.tree_start.push_back(4 * g + 4);
  }
  const bart::ForestView view{4, 2, 1, a.tree_start.data(), a.split_attribute.data(), a.value.data(), a.left_child.data(), a.missing_right.data()};
  const bart::ForestArrays mean = bart::forest_of_mean(view);
  CHECK(mean.tree_start == std::vector<int>{0, 3, 6, 7});
  CHECK(mean.value == std::vector<double>{0.5, 0.25, 2.5, 0.7, 1.25, 12.5, 150});
  bart::view_of_mean(mean, 1).validate(7, 4);
  const double x[] = {0.2, 0.6, bart::NaN};
  double out[3];
  bart::ResponseScale scale;
  scale.y_min = -0.5;
  scale.y_max = 0.5;
  bart::predict(view, scale, x, 3, 1, nullptr, out);
  CHECK(out[0] == Catch::Approx(0.25 + 1.25 + 150));
  CHECK(out[1] == Catch::Approx(2.5 + 1.25 + 150));
  CHECK(out[2] == Catch::Approx(2.5 + 12.5 + 150));
}
