#include "bart_core.h"

#include "bart_ordinal.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>
#include <numeric>

// What is done with many ordinal models: nothing may depend on the number of threads, and the loops must do what they say

namespace {

constexpr int N = 90, P = 3, K = 3;

// the level grows with the first predictor, the linear covariate and the group
bart::OrdinalData data(bool parts, int link = 0) {
  bart::Rng rng(3);
  std::vector<double> x(static_cast<std::size_t>(N) * P);
  for (double& v : x) {
    v = rng.uniform();
  }
  bart::OrdinalData d;
  d.x = std::make_shared<const bart::Predictors>(x, N, P);
  d.parts.num_levels = K;
  d.parts.ordinal_link = link;
  if (parts) {
    d.parts.num_linear = 1;
    d.parts.num_groups = 4;
  }
  for (int i = 0; i < N; i++) {
    double z = 4 * x[i] - 2 + rng.gaussian();
    if (parts) {
      const double l = rng.gaussian();
      d.parts.linear_x.push_back(l);
      d.parts.group.push_back(i % 4);
      z += l + (i % 4 == 0 ? 2 : 0);
    }
    d.parts.level.push_back(z < -0.5 ? 0 : z < 0.8 ? 1 : 2);
  }
  return d;
}

bart::ModelSpec spec() {
  bart::ModelSpec s;
  s.settings.classification = true;
  s.settings.num_trees = 5;
  s.settings.num_burn_in = 20;
  s.settings.sample_k = false;
  s.num_chains = 2;
  s.num_samples = 40;
  s.has_seed = true;
  s.seed = 4;
  return s;
}

std::vector<int> folds() {
  std::vector<int> f(N);
  for (int i = 0; i < N; i++) {
    f[i] = i % 4 == 3 ? 1 : i % 3 + 1;  // the records of group 3 are all in fold 1
  }
  return f;
}

const bart::Progress SILENT;

}  // namespace

TEST_CASE("the seeds of refits are spread out, not negative and defined for every base") {
  CHECK(bart::refit_seed(5, 1) == 1000008);
  CHECK(bart::refit_seed(2147483647, 1) == 1000003);
  for (const std::int32_t base : {-2147483647, -5, 0, 2147483647}) {
    for (const long long i : {1LL, 100LL, 1000000LL}) {
      CHECK(bart::refit_seed(base, i) >= 0);
      CHECK(bart::refit_seed(base, i) < 2147483647);
    }
  }
}

TEST_CASE("the ranked probability score is the sum of the Brier scores of the cutpoints") {
  const std::vector<int> level = {0, 2, 1};
  const std::vector<double> prob = {0.7, 0.1, 0.2, 0.2, 0.3, 0.5, 0.1, 0.6, 0.3};
  const bart::OrdinalErrors e = bart::ordinal_errors(level.data(), prob.data(), 3, K);
  const double first = (0.3 * 0.3 + 0.1 * 0.1 + 0.2 * 0.2) / 3, second = (0.1 * 0.1 + 0.4 * 0.4 + 0.3 * 0.3) / 3;
  CHECK(e.ranked_probability_score == Catch::Approx(first + second).epsilon(1e-12));
  CHECK(e.misclassified == 0);
  CHECK(bart::loss_of(e, bart::OrdinalLoss::brier) == e.brier);
  CHECK(bart::loss_of(e, bart::OrdinalLoss::ranked_probability_score) == e.ranked_probability_score);
}

TEST_CASE("the refits of ordinal models do not depend on the number of threads") {
  for (const int kind : {0, 1, 2}) {
    CAPTURE(kind);
    const bart::OrdinalData d = data(kind == 1, kind == 2 ? 1 : 0);
    const std::vector<bart::OrdinalGridPoint> grid = {{1, 0.95, 3}, {2, 0.5, 5}};
    int most = 0;
    const std::vector<double> prob = bart::ordinal_cross_validate(spec(), d, folds(), 3, grid, 1, [&](int done) { most = std::max(most, done); });
    CHECK(most == 6);
    REQUIRE(prob.size() == static_cast<std::size_t>(N) * K * 2);
    for (int i = 0; i < N; i++) {
      CHECK(prob[i] + prob[i + N] + prob[i + 2 * N] == Catch::Approx(1));
    }
    CHECK(prob == bart::ordinal_cross_validate(spec(), d, folds(), 3, grid, 3, SILENT));
    const std::vector<double> alone = bart::ordinal_cross_validate(spec(), d, folds(), 3, {grid[1]}, 2, SILENT);
    CHECK(std::equal(alone.begin(), alone.end(), prob.begin() + N * K));

    CHECK(bart::ordinal_replicate_inclusion(spec(), d, 3, true, 1, SILENT) == bart::ordinal_replicate_inclusion(spec(), d, 3, true, 4, SILENT));
    CHECK(bart::ordinal_replicate_interactions(spec(), d, 3, 1, SILENT) == bart::ordinal_replicate_interactions(spec(), d, 3, 4, SILENT));
    CHECK(bart::ordinal_permuted_inclusion(spec(), d, 2, 4, 1, SILENT) == bart::ordinal_permuted_inclusion(spec(), d, 2, 4, 3, SILENT));

    bart::SelectionCvSettings s;
    s.permuted = s.final = spec();
    s.num_for_average = 1;
    s.num_permuted = 19;
    const std::vector<double> loss = bart::ordinal_cross_validate_selection(s, d, folds(), 3, 1, SILENT);
    CHECK(loss.size() == 9);
    CHECK(std::all_of(loss.begin(), loss.end(), [](double v) { return v > 0; }));
    CHECK(loss == bart::ordinal_cross_validate_selection(s, d, folds(), 3, 4, SILENT));
  }
}

TEST_CASE("the covariate test of ordinal models permutes what it is told to, and stops early with the same permutations") {
  const bart::OrdinalData d = data(true);
  const auto losses = [&](const bart::OrdinalColumns& columns, int threads, int stop_after = 0, double limit = bart::NaN) {
    return bart::ordinal_permuted_losses(spec(), d, columns, 12, threads, SILENT, stop_after, limit);
  };
  const std::vector<double> predictor = losses({{0}, {}, false}, 1);
  CHECK(predictor == losses({{0}, {}, false}, 4));
  CHECK(predictor != losses({{1}, {}, false}, 2));
  CHECK(predictor != losses({{}, {0}, false}, 2));
  CHECK(losses({{}, {0}, false}, 2) != losses({{}, {}, true}, 2));
  CHECK(losses({{}, {}, true}, 1) == losses({{}, {}, true}, 3));
  const auto mean = [](const std::vector<double>& v) { return std::accumulate(v.begin(), v.end(), 0.0) / static_cast<double>(v.size()); };
  CHECK(mean(losses({}, 3)) > mean(losses({{2}, {}, false}, 3)));  // permuting the response leaves nothing to fit
  std::vector<double> sorted = predictor;
  std::sort(sorted.begin(), sorted.end());
  for (const int threads : {1, 3}) {
    const std::vector<double> stopped = losses({{0}, {}, false}, threads, 2, sorted[4]);
    REQUIRE(stopped.size() < predictor.size());
    CHECK(std::equal(stopped.begin(), stopped.end(), predictor.begin()));
    CHECK(std::count_if(stopped.begin(), stopped.end(), [&](double v) { return v <= sorted[4]; }) == 2);
    CHECK(stopped.back() <= sorted[4]);
  }
  CHECK_THROWS(losses({{P}, {}, false}, 1));
  CHECK_THROWS(losses({{}, {1}, false}, 1));
}

TEST_CASE("the search for the hyperparameters of an ordinal model finds what cross-validation gives") {
  const bart::OrdinalData d = data(false);
  using Scale = bart::SearchRange::Scale;
  const bart::HyperparameterRanges ranges = {{0.5, 3, Scale::log, false}, {3, 3, Scale::log, false}, {0.9, 0.9, Scale::log_complement, false},
                                             {0.95, 0.95, Scale::linear, false}, {2, 6, Scale::log, true}};
  const auto search = [&](int threads) {
    return bart::ordinal_search_hyperparameters(spec(), d, folds(), 3, ranges, bart::SearchMethod::random, 3, bart::OrdinalLoss::ranked_probability_score, 9, threads,
                                                SILENT);
  };
  const std::vector<bart::Trial> one = search(1), four = search(4);
  REQUIRE(one.size() == four.size());
  for (std::size_t t = 0; t < one.size(); t++) {
    CHECK(one[t].point == four[t].point);
    CHECK(one[t].error == four[t].error);
    const std::vector<double> prob =
        bart::ordinal_cross_validate(spec(), d, folds(), 3, {{one[t].point[0], one[t].point[3], static_cast<int>(one[t].point[4])}}, 2, SILENT);
    CHECK(one[t].error == bart::ordinal_errors(d.parts.level.data(), prob.data(), N, K).ranked_probability_score);
  }
}

TEST_CASE("the partial dependence of an ordinal model is the average of its posterior with the predictor set") {
  const bart::OrdinalData d = data(true);
  std::vector<double> x;
  for (int j = 0; j < P; j++) {
    x.insert(x.end(), d.x->column(j), d.x->column(j) + N);
  }
  const bart::AugmentedModel m = bart::build_augmented_model(spec(), d.parts, d.x, std::vector<double>(N), nullptr, 2, nullptr);
  const bart::ForestView view = m.result.view(spec(), P);
  for (const bool linear : {false, true}) {
    const auto dependence = [&](double prop_data, int threads) {
      return bart::ordinal_partial_dependence(view, m.fit, x.data(), N, d.parts.linear_x.data(), d.parts.group.data(), linear ? -1 : 0, linear ? 0 : -1, {2}, {0.2, 0.9},
                                              prop_data, 5, threads);
    };
    const bart::OrdinalPartialDependence pd = dependence(1, 1);
    CHECK(pd.probabilities == dependence(1, 3).probabilities);
    CHECK(dependence(0.3, 1).latent == dependence(0.3, 3).latent);
    CHECK(dependence(0.3, 1).latent != pd.latent);
    std::vector<double> x_set = x, l_set = d.parts.linear_x;
    std::fill(linear ? l_set.begin() : x_set.begin(), linear ? l_set.end() : x_set.begin() + N, 0.9);
    std::fill(x_set.begin() + 2 * N, x_set.end(), 0.0);
    const bart::AugmentedPosterior post = bart::augmented_posterior(view, nullptr, m.fit, x_set.data(), N, l_set.data(), d.parts.group.data(), false, 1);
    for (int k = 0; k < K; k++) {
      double average = 0;
      for (int s = 0; s < 40; s++) {
        average += pd.probabilities[1 + 2 * (s + 40 * k)] / 40;
      }
      CHECK(average == Catch::Approx(std::accumulate(post.class_probs.begin() + k * N, post.class_probs.begin() + (k + 1) * N, 0.0) / N).epsilon(1e-10));
    }
  }
}

TEST_CASE("the refits of ordinal models refuse what does not fit") {
  bart::OrdinalData d = data(false);
  CHECK_THROWS(bart::ordinal_cross_validate(spec(), d, std::vector<int>(N, 1), 2, {{2, 0.95, 5}}, 1, SILENT));  // an empty fold
  CHECK_THROWS(bart::ordinal_cross_validate(spec(), d, std::vector<int>(N, 1), 1, {{2, 0.95, 5}}, 1, SILENT));
  d.parts.level[0] = K;
  CHECK_THROWS(bart::ordinal_replicate_inclusion(spec(), d, 1, false, 1, SILENT));
  d.parts.level.clear();
  CHECK_THROWS(bart::ordinal_replicate_inclusion(spec(), d, 1, false, 1, SILENT));
}
