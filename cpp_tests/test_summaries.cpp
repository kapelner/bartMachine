#include "bart_core.h"

#include "bart_math.h"
#include "bart_model.h"
#include "bart_rng.h"
#include "bart_summaries.h"

#include "catch_amalgamated.hpp"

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
  const std::vector<double> w = bart::projection_weights(view, f.x.data(), 150, f.x.data(), 150);
  double row = 0;
  for (int i = 0; i < 150; i++) {
    row += w[i * 150 + 3];
  }
  CHECK(row == Catch::Approx(1));
}
