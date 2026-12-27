#include "bart_core.h"

#include "bart_math.h"
#include "bart_multiclass.h"
#include "bart_multinomial.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <numeric>

namespace {

// Independent utilities: P(class k) by the midpoint rule on a much finer grid, as a reference for independent_probabilities
std::vector<double> fine_independent(const std::vector<double>& g) {
  const int k_all = static_cast<int>(g.size());
  const double h = 0.001, top = *std::max_element(g.begin(), g.end());
  std::vector<double> p(k_all, 0.0);
  for (double u = top - 12 + h / 2; u < top + 12; u += h) {
    for (int k = 0; k < k_all; k++) {
      double v = std::exp(-0.5 * (u - g[k]) * (u - g[k])) / std::sqrt(2 * 3.14159265358979323846) * h;
      for (int j = 0; j < k_all; j++) {
        if (j != k) {
          v *= bart::normal_cdf(u - g[j]);
        }
      }
      p[k] += v;
    }
  }
  return p;
}

struct Data {
  std::shared_ptr<const bart::Predictors> x;
  std::vector<int> y;
  std::vector<double> raw;  // column-major
};

// Three classes whose utilities depend on the first two predictors
Data data(int n, int p) {
  bart::Rng rng(4);
  std::vector<double> x(static_cast<std::size_t>(n) * p);
  for (double& v : x) {
    v = rng.uniform();
  }
  std::vector<int> y(n);
  for (int i = 0; i < n; i++) {
    const double w[3] = {2 * x[i] + rng.gaussian(), 2 * x[i + n] + rng.gaussian(), rng.gaussian()};
    y[i] = static_cast<int>(std::max_element(w, w + 3) - w);
  }
  return {std::make_shared<const bart::Predictors>(x, n, p), y, x};
}

bart::MultinomialSpec spec(bool full, int num_chains = 1) {
  bart::MultinomialSpec s;
  s.model.settings.classification = true;
  s.model.settings.num_trees = 10;
  s.model.settings.num_burn_in = 30;
  s.model.num_samples = 40;
  s.model.num_chains = num_chains;
  s.model.has_seed = true;
  s.model.seed = 17;
  s.num_classes = 3;
  s.full_covariance = full;
  return s;
}

std::vector<bart::ForestView> views(const bart::MultinomialResult& r, int p, int num_samples, int num_trees) {
  std::vector<bart::ForestView> out;
  for (const bart::ForestArrays& f : r.forests) {
    out.push_back({num_samples, num_trees, p, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(),
                   f.missing_right.data()});
  }
  return out;
}

}  // namespace

TEST_CASE("independent class probabilities agree with a fine quadrature and sum to one") {
  const std::vector<std::vector<double>> cases = {{0, 0, 0}, {1.5, -0.3, 0.2}, {6, -6, 0}, {-3, 2.5, 2.4, 0.1, -8}, {0.3}};
  std::vector<double> scratch;
  for (const std::vector<double>& g : cases) {
    std::vector<double> p(g.size());
    bart::independent_probabilities(g.data(), static_cast<int>(g.size()), p.data(), scratch);
    const std::vector<double> ref = fine_independent(g);
    const double total = std::accumulate(ref.begin(), ref.end(), 0.0);
    for (std::size_t k = 0; k < g.size(); k++) {
      CHECK(p[k] == Catch::Approx(ref[k] / total).margin(1e-9));
    }
    CHECK(std::accumulate(p.begin(), p.end(), 0.0) == Catch::Approx(1).margin(1e-14));
  }
  std::vector<double> p(3);
  const double equal[3] = {0.7, 0.7, 0.7};
  bart::independent_probabilities(equal, 3, p.data(), scratch);
  CHECK(p[0] == Catch::Approx(1.0 / 3).margin(1e-12));
}

TEST_CASE("correlated class probabilities: the share of the simulated utilities, with the reference class at 0") {
  const double sigma[4] = {1, 0.5, 0.5, 2};
  const std::vector<double> l = bart::cholesky(sigma, 2);
  CHECK(l[0] == 1);
  CHECK(l[1] == Catch::Approx(0.5));
  CHECK(l[3] == Catch::Approx(std::sqrt(1.75)));
  const int num_mc = 20000;
  const std::vector<double> z = bart::fixed_normals(2, num_mc);
  CHECK(z[2] == -z[0]);  // antithetic pairs
  std::vector<double> lz(z.size());
  for (int m = 0; m < num_mc; m++) {
    lz[2 * m] = z[2 * m];
    lz[2 * m + 1] = l[1] * z[2 * m] + l[3] * z[2 * m + 1];
  }
  const double g[2] = {0, 0};
  double p[3];
  bart::correlated_probabilities(g, 2, lz.data(), num_mc, p);
  CHECK(p[0] + p[1] + p[2] == Catch::Approx(1).margin(1e-14));
  // P(both utilities below 0) for correlation 0.5 / sqrt(2): 1/4 + asin(rho) / (2 pi)
  const double rho = 0.5 / std::sqrt(2.0);
  CHECK(p[2] == Catch::Approx(0.25 + std::asin(rho) / (2 * 3.14159265358979323846)).margin(0.01));
}

TEST_CASE("multinomial probit fits: forests, covariances and the same bits for any thread count") {
  const Data d = data(200, 3);
  for (bool full : {false, true}) {
    const bart::MultinomialSpec s = spec(full, 2);
    const bart::MultinomialResult one = bart::build_multinomial(s, d.x, d.y, 1, [](const std::vector<int>&) {});
    const bart::MultinomialResult two = bart::build_multinomial(s, d.x, d.y, 2, [](const std::vector<int>&) {});
    const int dims = full ? 2 : 3;
    REQUIRE(static_cast<int>(one.forests.size()) == dims);
    for (int k = 0; k < dims; k++) {
      CHECK(one.forests[k].value == two.forests[k].value);
      CHECK(static_cast<int>(one.forests[k].tree_start.size()) == s.model.num_samples * s.model.settings.num_trees + 1);
    }
    CHECK(one.covariances == two.covariances);
    if (full) {
      REQUIRE(static_cast<int>(one.covariances.size()) == 4 * s.model.num_samples);
      for (int j = 0; j < s.model.num_samples; j++) {
        const double* sigma = one.covariances.data() + 4 * j;
        CHECK(sigma[0] == 1);
        CHECK(sigma[1] == sigma[2]);
        CHECK(sigma[3] > sigma[1] * sigma[1]);
      }
    } else {
      CHECK(one.covariances.empty());
    }
    // the probabilities: rows sum to one, the means are the means of the draws, and the classes are learnt
    const auto v = views(one, 3, s.model.num_samples, s.model.settings.num_trees);
    const int n = 200, num_classes = 3;
    std::vector<double> draws(static_cast<std::size_t>(n) * s.model.num_samples * num_classes), mean(static_cast<std::size_t>(n) * num_classes);
    bart::multinomial_probabilities(v, full ? one.covariances.data() : nullptr, num_classes, d.raw.data(), n, 200, 2,
                                    draws.data(), mean.data());
    int correct = 0;
    for (int i = 0; i < n; i++) {
      double total = 0;
      int best = 0;
      for (int k = 0; k < num_classes; k++) {
        total += mean[i + n * k];
        if (mean[i + n * k] > mean[i + n * best]) {
          best = k;
        }
      }
      CHECK(total == Catch::Approx(1).margin(1e-12));
      correct += best == d.y[i];
    }
    CHECK(correct > 0.55 * n);
  }
}

TEST_CASE("build_multiclass: the three methods, their class maps, probabilities, errors and intervals") {
  const Data d = data(150, 3);
  const int n = 150, k_all = 3;
  for (int method = 0; method < 3; method++) {
    bart::MulticlassSpec s;
    s.model = spec(false, 2).model;
    s.num_classes = k_all;
    s.method = static_cast<bart::MulticlassMethod>(method);
    if (s.method == bart::MulticlassMethod::sequential) {
      s.class_order = {2, 0, 1};
    } else if (s.method == bart::MulticlassMethod::probit) {
      s.reference_class = 0;
    }
    const bart::MulticlassModel one = bart::build_multiclass(s, d.raw.data(), n, 3, d.y, 1, [](const std::vector<int>&) {});
    const bart::MulticlassModel two = bart::build_multiclass(s, d.raw.data(), n, 3, d.y, 2, [](const std::vector<int>&) {});
    for (std::size_t f = 0; f < one.forests.size(); f++) {
      CHECK(one.forests[f].value == two.forests[f].value);
    }
    switch (s.method) {
      case bart::MulticlassMethod::sequential:
        CHECK(one.forest_class == std::vector<int>{2, 0});
        CHECK(one.last_class == 1);
        break;
      case bart::MulticlassMethod::probit_independent:
        CHECK(one.forest_class == std::vector<int>{0, 1, 2});
        CHECK(one.last_class == -1);
        break;
      default:
        CHECK(one.forest_class == std::vector<int>{1, 2});
        CHECK(one.last_class == 0);
        CHECK(one.covariances.size() == 4u * s.model.num_samples);
    }
    const int num_samples = s.model.num_samples;
    std::vector<double> draws(static_cast<std::size_t>(n) * num_samples * k_all), mean(static_cast<std::size_t>(n) * k_all);
    bart::multiclass_probabilities(bart::view_of(one), d.raw.data(), n, 200, 2, draws.data(), mean.data());
    for (int i = 0; i < n; i++) {
      for (int t = 0; t < num_samples; t++) {
        double total = 0;
        for (int k = 0; k < k_all; k++) {
          total += draws[i + static_cast<std::size_t>(n) * (t + static_cast<std::size_t>(num_samples) * k)];
        }
        REQUIRE(total == Catch::Approx(1).margin(1e-12));
      }
    }
    const bart::MulticlassErrors e = bart::multiclass_errors(d.y.data(), mean.data(), n, k_all);
    CHECK(std::accumulate(e.counts.begin(), e.counts.end(), 0) == n);
    CHECK(e.misclassified < 0.45);
    CHECK(e.brier < 0.6);
    std::vector<double> intervals(static_cast<std::size_t>(n) * 2 * k_all);
    bart::multiclass_intervals(draws.data(), n, num_samples, k_all, 0.95, 2, intervals.data());
    for (int k = 0; k < k_all; k++) {
      for (int i = 0; i < n; i++) {
        const double lo = intervals[i + static_cast<std::size_t>(n) * 2 * k], hi = intervals[i + n + static_cast<std::size_t>(n) * 2 * k];
        CHECK(lo <= mean[i + static_cast<std::size_t>(n) * k] + 1e-12);
        CHECK(mean[i + static_cast<std::size_t>(n) * k] <= hi + 1e-12);
      }
    }
  }
}

TEST_CASE("multiclass_errors on a hand-made example") {
  const int y[3] = {0, 1, 2};
  const double p[9] = {0.7, 0.2, 0.3, 0.2, 0.5, 0.3, 0.1, 0.3, 0.4};  // n x K, column-major
  const bart::MulticlassErrors e = bart::multiclass_errors(y, p, 3, 3);
  CHECK(e.misclassified == Catch::Approx(0.0));
  const double brier = ((0.3 * 0.3 + 0.2 * 0.2 + 0.1 * 0.1) + (0.2 * 0.2 + 0.5 * 0.5 + 0.3 * 0.3) + (0.3 * 0.3 + 0.3 * 0.3 + 0.6 * 0.6)) / 3;
  CHECK(e.brier == Catch::Approx(brier));
  CHECK(e.log_loss == Catch::Approx(-(std::log(0.7) + std::log(0.5) + std::log(0.4)) / 3));
  CHECK(e.counts[0] == 1);
  CHECK(e.counts[4] == 1);
  CHECK(e.counts[8] == 1);
}

TEST_CASE("multiclass models in the model file (kinds 20-22): round trip with identical probabilities and bytes") {
  const Data d = data(120, 3);
  const int n = 120, k_all = 3;
  for (int method = 0; method < 3; method++) {
    bart::MulticlassSpec s;
    s.model = spec(false, 1).model;
    s.num_classes = k_all;
    s.method = static_cast<bart::MulticlassMethod>(method);
    const bart::MulticlassModel model = bart::build_multiclass(s, d.raw.data(), n, 3, d.y, 1, [](const std::vector<int>&) {});
    bart::MulticlassFileInfo info;
    info.class_labels = {"setosa", "versicolor", "virginica"};
    info.features = {"x1", "x2", "x3"};
    for (const std::string& name : info.features) {
      info.columns.push_back({name, false, {}});
    }
    info.has_seed = true;
    info.seed = 17;
    const std::vector<std::uint8_t> bytes = bart::serialize_model(bart::stored_multiclass(model, info));
    CHECK(bart::model_file_version(bytes.data(), bytes.size()) == 3);
    const bart::StoredModel stored = bart::deserialize_model(bytes.data(), bytes.size());
    CHECK(static_cast<int>(stored.kind) == 20 + method);
    bart::MulticlassFileInfo read_info;
    const bart::MulticlassModel back = bart::multiclass_of_stored(stored, &read_info);
    CHECK(read_info.class_labels == info.class_labels);
    CHECK(back.forest_class == model.forest_class);
    CHECK(back.last_class == model.last_class);
    CHECK(back.covariances == model.covariances);
    CHECK(bart::serialize_model(bart::stored_multiclass(back, read_info)) == bytes);
    const std::size_t size = static_cast<std::size_t>(n) * s.model.num_samples * k_all;
    std::vector<double> before(size), after(size);
    bart::multiclass_probabilities(bart::view_of(model), d.raw.data(), n, 100, 1, before.data(), nullptr);
    bart::multiclass_probabilities(bart::view_of(back), d.raw.data(), n, 100, 1, after.data(), nullptr);
    CHECK(before == after);
    // a damaged multiclass file is refused: a class of a forest that does not exist
    bart::StoredModel bad = stored;
    bad.numbers["forest_class"][0] = 7;
    CHECK_THROWS_WITH(bart::serialize_model(bad), Catch::Matchers::ContainsSubstring("does not exist"));
  }
}

TEST_CASE("multiclass cross-validation, permutation test and partial dependence: in the engine, the same for any thread count") {
  const Data d = data(120, 3);
  const int n = 120, k_all = 3;
  bart::MulticlassSpec s;
  s.model = spec(false, 1).model;
  s.num_classes = k_all;
  s.method = bart::MulticlassMethod::sequential;
  // an empty progress function is allowed, as for build_model (it was called without a check)
  CHECK_NOTHROW(bart::build_multiclass(s, d.raw.data(), n, 3, d.y, 1, nullptr));
  std::vector<int> folds(n);
  for (int i = 0; i < n; i++) {
    folds[i] = 1 + i % 3;
  }
  std::vector<bart::ModelSpec> settings(2, s.model);
  settings[1].settings.k = 1;
  for (int method = 0; method < 3; method++) {
    s.method = static_cast<bart::MulticlassMethod>(method);
    const auto one = bart::multiclass_cross_validate(s, settings, d.raw.data(), n, 3, d.y, folds, 100, 1, nullptr);
    const auto two = bart::multiclass_cross_validate(s, settings, d.raw.data(), n, 3, d.y, folds, 100, 2, nullptr);
    REQUIRE(one.size() == 2);
    for (int g = 0; g < 2; g++) {
      CHECK(one[g].brier == two[g].brier);
      CHECK(one[g].brier > 0);
      CHECK(one[g].brier < 2.0 / 3);  // better than predicting 1/3 for every class
      CHECK(bart::loss_of(one[g], bart::MulticlassLoss::log_loss) == one[g].log_loss);
      CHECK(std::accumulate(one[g].counts.begin(), one[g].counts.end(), 0) == n);
    }
    CHECK(one[0].brier != one[1].brier);  // another k, another fit
  }
  s.method = bart::MulticlassMethod::probit_independent;
  const bart::MulticlassModel model = bart::build_multiclass(s, d.raw.data(), n, 3, d.y, 1, nullptr);
  std::vector<double> mean(static_cast<std::size_t>(n) * k_all);
  bart::multiclass_probabilities(bart::view_of(model), d.raw.data(), n, 100, 1, nullptr, mean.data());
  const double observed = bart::multiclass_errors(d.y.data(), mean.data(), n, k_all).brier;
  const auto permuted = bart::multiclass_permuted_losses(s, d.raw.data(), n, 3, d.y, {0}, 3, bart::MulticlassLoss::brier, 100, 1, nullptr);
  const auto permuted2 = bart::multiclass_permuted_losses(s, d.raw.data(), n, 3, d.y, {0}, 3, bart::MulticlassLoss::brier, 100, 2, nullptr);
  REQUIRE(permuted.size() == 3);
  CHECK(permuted == permuted2);
  for (double loss : permuted) {
    CHECK(loss > observed);  // the first predictor matters
  }
  const auto y_permuted = bart::multiclass_permuted_losses(s, d.raw.data(), n, 3, d.y, {}, 2, bart::MulticlassLoss::misclassification, 100, 1, nullptr);
  CHECK(y_permuted.size() == 2);
  const std::vector<double> values = {0.1, 0.5, 0.9};
  const std::vector<double> pd = bart::multiclass_partial_dependence(bart::view_of(model), d.raw.data(), n, 0, values, 100, 2);
  const std::size_t S = static_cast<std::size_t>(model.num_samples);
  REQUIRE(pd.size() == values.size() * S * k_all);
  for (std::size_t v = 0; v < values.size(); v++) {
    for (std::size_t t = 0; t < S; t++) {
      double total = 0;
      for (int k = 0; k < k_all; k++) {
        total += pd[v + values.size() * (t + S * k)];
      }
      REQUIRE(total == Catch::Approx(1).margin(1e-12));
    }
  }
  // P(class 0) rises with the first predictor, whose utility is 2 x1
  double low = 0, high = 0;
  for (std::size_t t = 0; t < S; t++) {
    low += pd[0 + values.size() * t];
    high += pd[2 + values.size() * t];
  }
  CHECK(high > low);
  CHECK(pd == bart::multiclass_partial_dependence(bart::view_of(model), d.raw.data(), n, 0, values, 100, 1));
}
