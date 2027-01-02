#include "bart_core.h"

#include "bart_checks.h"
#include "bart_held_out.h"
#include "bart_math.h"
#include "bart_refits.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>
#include <numeric>
#include <tuple>

// The functions that build many models: their results may not depend on the number of threads, and must do what they say

namespace {

bart::TrainingData data(int n, int p, bool classes, double signal = 5) {
  bart::Rng rng(9);
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = signal * x[i] + 0.2 * rng.gaussian();
    if (classes) {
      y[i] = signal * x[i] + rng.gaussian() > signal / 2;
    }
  }
  bart::TrainingData d;
  d.x = std::make_shared<const bart::Predictors>(x, n, p);
  d.y = y;
  return d;
}

bart::ModelSpec spec(const bart::TrainingData& d, bool classes, int num_chains, int num_samples = 100) {
  bart::ModelSpec s;
  s.settings.classification = classes;
  s.settings.num_trees = 10;
  s.settings.num_burn_in = 50;
  s.settings.sample_var_y = classes ? bart::NaN : d.prior_variance.estimate(*d.x, d.y);
  s.num_chains = num_chains;
  s.num_samples = num_samples;
  s.has_seed = true;
  s.seed = 4;
  return s;
}

const bart::Progress SILENT;

}  // namespace

TEST_CASE("random folds have equal sizes and depend on the seed only") {
  for (const int k : {2, 5, 7, 23}) {
    const std::vector<int> fold = bart::random_folds(23, k, 1);
    std::vector<int> size(k, 0);
    for (int f : fold) {
      REQUIRE((f >= 1 && f <= k));
      size[f - 1]++;
    }
    CHECK(*std::max_element(size.begin(), size.end()) - *std::min_element(size.begin(), size.end()) <= 1);
    CHECK(fold == bart::random_folds(23, k, 1));
    CHECK((k == 23 || fold != bart::random_folds(23, k, 2)));
  }
}

TEST_CASE("replicates") {
  for (const bool classes : {false, true}) {
    const bart::TrainingData d = data(80, 3, classes);
    const bart::ModelSpec s = spec(d, classes, 2);
    const std::vector<double> one = bart::replicate_inclusion(s, d, 3, false, 1, SILENT), four = bart::replicate_inclusion(s, d, 3, false, 4, SILENT);
    CHECK(one == four);
    CHECK(bart::replicate_interactions(s, d, 3, 1, SILENT) == bart::replicate_interactions(s, d, 3, 4, SILENT));
    const std::vector<bart::ModelResult> models = bart::replicates(s, d, 3, 4, SILENT);
    CHECK(models[0].forest.value != models[1].forest.value);
    for (int m = 0; m < 3; m++) {
      CHECK(one[m] + one[3 + m] + one[6 + m] == Catch::Approx(1));
      std::vector<int> counts(100 * 3);
      bart::count_splits(models[m].view(s, 3), false, counts.data());
      const double all = std::accumulate(counts.begin(), counts.end(), 0.0), first = std::accumulate(counts.begin(), counts.begin() + 100, 0.0);
      CHECK(one[m] == Catch::Approx(first / all));  // the same models
    }
  }
}

TEST_CASE("the RMSE by the number of trees") {
  const bart::TrainingData d = data(150, 3, false);
  const bart::ModelSpec s = spec(d, false, 1, 200);
  for (const bool in_sample : {false, true}) {
    const std::vector<double> rmse = bart::rmse_by_num_trees(s, d, {1, 20}, 3, in_sample, 0.3, 1, SILENT);
    CHECK(rmse == bart::rmse_by_num_trees(s, d, {1, 20}, 3, in_sample, 0.3, 5, SILENT));
    for (int r = 0; r < 3; r++) {
      CHECK((rmse[r] > 0.15 && rmse[r] < 1.5));
      CHECK(rmse[3 + r] < 0.4);
    }
  }
}

TEST_CASE("permuted responses and selection") {
  for (const bool classes : {false, true}) {
    const bart::TrainingData d = data(120, 4, classes);
    const bart::ModelSpec s = spec(d, classes, 1);
    const std::vector<double> props = bart::permuted_inclusion_proportions(s, d, 2, 19, 1, SILENT);
    CHECK(props == bart::permuted_inclusion_proportions(s, d, 2, 19, 3, SILENT));
    const bart::Selection chosen = bart::select_variables(props, 4, 0.05);
    REQUIRE_FALSE(chosen.chosen[0].empty());
    for (const std::vector<int>& rule : chosen.chosen) {
      CHECK((rule.empty() || rule[0] == 0));  // the signal
    }
    bart::SelectionCvSettings cv;
    cv.permuted = s;
    cv.final = s;
    cv.num_for_average = 1;
    cv.num_permuted = 5;
    cv.alpha = 0.2;  // the smallest alpha at which 5 permutations can select is 1/6
    const std::vector<int> fold = bart::random_folds(120, 3, 1);
    const std::vector<double> loss = bart::cross_validate_selection(cv, d, fold, 3, 1, SILENT);
    CHECK(loss == bart::cross_validate_selection(cv, d, fold, 3, 4, SILENT));
    for (double l : loss) {
      CHECK(l < (classes ? 20 : 40 * 0.5));
    }
  }
}

TEST_CASE("selection by permutation builds its models with uniform split probabilities, whatever the prior asked for") {
  // the sparse prior raised the cutoffs until hardly anything was selected; every language reaches selection through these two functions
  for (const bool classes : {false, true}) {
    const bart::TrainingData d = data(120, 4, classes);
    const bart::ModelSpec uniform = spec(d, classes, 1);
    bart::ModelSpec sparse = uniform;
    sparse.settings.sparse = true;
    CHECK(bart::permuted_inclusion_proportions(sparse, d, 2, 19, 1, SILENT) == bart::permuted_inclusion_proportions(uniform, d, 2, 19, 1, SILENT));
    bart::SelectionCvSettings with_sparse, with_uniform;
    with_sparse.permuted = sparse;
    with_uniform.permuted = uniform;
    with_sparse.final = with_uniform.final = uniform;
    with_sparse.num_for_average = with_uniform.num_for_average = 1;
    with_sparse.num_permuted = with_uniform.num_permuted = 5;
    with_sparse.alpha = with_uniform.alpha = 0.2;
    const std::vector<int> fold = bart::random_folds(120, 3, 1);
    CHECK(bart::cross_validate_selection(with_sparse, d, fold, 3, 1, SILENT) == bart::cross_validate_selection(with_uniform, d, fold, 3, 1, SILENT));
  }
}

TEST_CASE("the rules of variable selection on a small example") {
  // 1 + 4 rows (the data and four permutations), 3 predictors; the last one is never split on
  const std::vector<double> props = {0.7, 0.4, 0.5, 0.6, 0.5, 0.3, 0.6, 0.5, 0.4, 0.5, 0, 0, 0, 0, 0};
  const bart::Selection s = bart::select_variables(props, 3, 0.2);
  // alpha (4 + 1) = 1: nothing but the observed value itself may be as large, so the cutoffs are the largest of the permutations
  CHECK(s.local_cutoff == std::vector<double>{0.6, 0.6, 0});
  CHECK(s.global_max_cutoff == 0.6);
  CHECK(s.permuted_mean[1] == Catch::Approx(0.5));
  CHECK(s.permuted_se[2] == 0);
  CHECK(s.chosen[0] == std::vector<int>{0});
  CHECK(s.chosen[1] == std::vector<int>{0});
  CHECK(s.chosen[2] == std::vector<int>{0});
  // the first permutation, 0.4 and 0.6, has the largest standardized value: 0.6 against the other four rows of its column. Their standard deviation
  // is below the floor, that of all five, which is the same for both columns
  const double all_rows[] = {0.3, 0.6, 0.5, 0.4, 0.5}, others[] = {0.3, 0.5, 0.4, 0.5};
  CHECK(s.se_floor == Catch::Approx(std::sqrt(bart::sample_variance(all_rows, 5))));
  CHECK(bart::sample_variance(others, 4) < s.se_floor * s.se_floor);
  CHECK(s.global_se_constant == Catch::Approx((0.6 - 0.425) / s.se_floor));
  // a smaller alpha would need more permutations
  const bart::Selection none = bart::select_variables(props, 3, 0.05);
  CHECK((none.chosen[0].empty() && none.chosen[1].empty() && none.chosen[2].empty()));
  CHECK((std::isinf(none.local_cutoff[0]) && std::isinf(none.global_max_cutoff) && std::isinf(none.global_se_constant)));
}

TEST_CASE("a value equal to the cutoff of variable selection is not selected, with whole numbers alpha (B + 1) whatever their rounding") {
  for (const auto& [num_permuted, alpha, max_as_large] :
       {std::tuple{100, 0.05, 4}, std::tuple{99, 0.05, 4}, std::tuple{19, 0.05, 0}, std::tuple{99, 0.07, 6}, std::tuple{99, 0.29, 28}}) {
    std::vector<double> props(1 + num_permuted);
    for (int b = 1; b <= num_permuted; b++) {
      props[b] = b / 200.0;
    }
    for (const bool above : {false, true}) {
      // the cutoff is the (max_as_large + 1)-th largest null value
      props[0] = (num_permuted - max_as_large + (above ? 0.5 : 0)) / 200;
      const bart::Selection s = bart::select_variables(props, 1, alpha);
      CHECK(s.local_cutoff[0] == (num_permuted - max_as_large) / 200.0);
      CHECK(s.global_max_cutoff == s.local_cutoff[0]);
      for (const std::vector<int>& rule : s.chosen) {
        CHECK(rule.size() == (above ? 1 : 0));
      }
    }
  }
}

TEST_CASE("the null distribution of the omnibus test is that of fits to a permuted response") {
  // Without any signal, the fit to the data must look like one of the null fits. (Versions 1.4.2 to 2.0.0 measured the null models
  // against the original response, so every data set looked significant.)
  int num_larger = 0, num = 0;
  for (int seed = 0; seed < 12; seed++) {
    bart::TrainingData d = data(60, 3, false);
    bart::Rng rng(100 + seed);
    for (double& v : d.y) {
      v = rng.gaussian();
    }
    const bart::ModelSpec s = spec(d, false, 1);
    const std::vector<double> null = bart::permuted_fit(s, d, {}, 10, 0.5, 4, SILENT);
    const bart::ModelResult m = bart::build_model(s, d.x, d.y, true, 1, nullptr);
    const double mean = std::accumulate(d.y.begin(), d.y.end(), 0.0) / 60;
    double sse = 0, sst = 0;
    for (int i = 0; i < 60; i++) {
      sse += (d.y[i] - m.in_sample_mean[i]) * (d.y[i] - m.in_sample_mean[i]);
      sst += (d.y[i] - mean) * (d.y[i] - mean);
    }
    for (double v : null) {
      num_larger += v > 1 - sse / sst;
      num++;
    }
  }
  CHECK((num_larger > 0.2 * num && num_larger < 0.8 * num));
}

TEST_CASE("the sign-flip null of linearity_test holds for heteroskedastic noise, and does not depend on the number of threads") {
  // linear data whose noise sd rises tenfold along the first predictor: BART of the residuals of the least-squares fit must look like one of the
  // null fits (permuting the residuals moves large ones to records of small noise, and the test rejected such data too often)
  int num_larger = 0, num = 0;
  for (int seed = 0; seed < 12; seed++) {
    bart::TrainingData d = data(80, 3, false);
    bart::Rng rng(200 + seed);
    for (int i = 0; i < 80; i++) {
      d.y[i] = 2 * d.x->column(0)[i] - d.x->column(1)[i] + (0.1 + 2 * d.x->column(0)[i]) * rng.gaussian();
    }
    const bart::Columns design(*d.x);
    d.y = bart::ols_residuals(design, d.y, false);
    const bart::ModelSpec s = spec(d, false, 1);
    const std::vector<double> null = bart::permuted_fit(s, d, {}, 10, 0.5, 4, SILENT, 0, bart::NaN, &design);
    if (seed == 0) {
      CHECK(null == bart::permuted_fit(s, d, {}, 10, 0.5, 1, SILENT, 0, bart::NaN, &design));
      CHECK(null != bart::permuted_fit(s, d, {}, 10, 0.5, 4, SILENT));
      bart::ModelSpec classes = s;
      classes.settings.classification = true;
      CHECK_THROWS(bart::permuted_fit(classes, d, {}, 2, 0.5, 1, SILENT, 0, bart::NaN, &design));
      CHECK_THROWS(bart::permuted_fit(s, d, {0}, 2, 0.5, 1, SILENT, 0, bart::NaN, &design));
      const bart::Columns fewer(d.x->column(0), 40, 1);
      CHECK_THROWS(bart::permuted_fit(s, d, {}, 2, 0.5, 1, SILENT, 0, bart::NaN, &fewer));
    }
    const bart::ModelResult m = bart::build_model(s, d.x, d.y, true, 1, nullptr);
    const double mean = std::accumulate(d.y.begin(), d.y.end(), 0.0) / 80;
    double sse = 0, sst = 0;
    for (int i = 0; i < 80; i++) {
      sse += (d.y[i] - m.in_sample_mean[i]) * (d.y[i] - m.in_sample_mean[i]);
      sst += (d.y[i] - mean) * (d.y[i] - mean);
    }
    for (double v : null) {
      CHECK((v < 1 && std::isfinite(v)));
      num_larger += v > 1 - sse / sst;
      num++;
    }
  }
  CHECK((num_larger > 0.2 * num && num_larger < 0.8 * num));
}

TEST_CASE("permuted predictors") {
  for (const bool classes : {false, true}) {
    const bart::TrainingData d = data(120, 4, classes);
    const bart::ModelSpec s = spec(d, classes, 2);
    const std::vector<double> useful = bart::permuted_fit(s, d, {0}, 4, 0.5, 1, SILENT), useless = bart::permuted_fit(s, d, {1, 2, 3}, 4, 0.5, 4, SILENT);
    CHECK(useful == bart::permuted_fit(s, d, {0}, 4, 0.5, 4, SILENT));
    // stopping early keeps the permutations up to the one that decides, on any number of threads
    const std::vector<double> all = bart::permuted_fit(s, d, {1, 2, 3}, 30, 0.5, 4, SILENT);
    std::vector<double> sorted = all;
    std::sort(sorted.begin(), sorted.end());
    const double limit = sorted[15];
    for (const int stop_after : {1, 3, 8}) {
      int count = 0, last = 0;
      while (count < stop_after) {
        count += (classes ? all[last] <= limit : all[last] >= limit) ? 1 : 0;
        last++;
      }
      for (const int threads : {1, 2, 5}) {
        CHECK(bart::permuted_fit(s, d, {1, 2, 3}, 30, 0.5, threads, SILENT, stop_after, limit) == std::vector<double>(all.begin(), all.begin() + last));
      }
    }
    CHECK(bart::permuted_fit(s, d, {1, 2, 3}, 30, 0.5, 3, SILENT, 31, limit) == all);
    // the rows of all columns are permuted together, so the order in which the columns are given does not matter
    CHECK(useless == bart::permuted_fit(s, d, {3, 1, 2}, 4, 0.5, 4, SILENT));
    if (classes) {
      CHECK(*std::min_element(useful.begin(), useful.end()) > *std::max_element(useless.begin(), useless.end()));
    } else {
      CHECK(*std::max_element(useful.begin(), useful.end()) < 0.7);
      CHECK(*std::min_element(useless.begin(), useless.end()) > 0.9);
    }
  }
}

TEST_CASE("cross-validation over a grid gives what each point gives by itself") {
  for (const bool classes : {false, true}) {
    const bart::TrainingData d = data(100, 3, classes);
    const bart::ModelSpec s = spec(d, classes, 2);
    const std::vector<int> fold = bart::random_folds(100, 4, 7);
    const bart::GridPoint a{2, 3, 0.58, 0.95, 5}, b{3, 10, 6.7, 0.5, 12};
    const std::vector<double> both = bart::cross_validate(s, d, fold, 4, {a, b}, 4, SILENT), first = bart::cross_validate(s, d, fold, 4, {a}, 1, SILENT),
                              second = bart::cross_validate(s, d, fold, 4, {b}, 3, SILENT);
    CHECK(std::equal(first.begin(), first.end(), both.begin()));
    CHECK(std::equal(second.begin(), second.end(), both.begin() + 100));
    CHECK_THROWS(bart::cross_validate(s, d, {1, 2}, 2, {a}, 1, SILENT));
    if (!classes) {
      double sse = 0;
      for (int i = 0; i < 100; i++) {
        sse += (both[100 + i] - d.y[i]) * (both[100 + i] - d.y[i]);
      }
      CHECK(std::sqrt(sse / 100) < 0.6);
    }
  }
}

TEST_CASE("cross-validation with the median or the mode of the draws") {
  const bart::TrainingData d = data(100, 3, false);
  const std::vector<int> fold = bart::random_folds(100, 4, 7);
  const bart::GridPoint a{2, 3, 0.58, 0.95, 5}, same_trees{2, 10, 6.7, 0.95, 5};
  const auto validate = [&](const bart::ModelSpec& s, const std::vector<bart::GridPoint>& grid, int threads, bart::PosteriorSummary summary, const bart::CvNoise& noise = bart::CvNoise()) {
    return bart::cross_validate(s, d, fold, 4, grid, threads, SILENT, bart::LEAST_SHARE, noise, nullptr, summary);
  };
  const bart::ModelSpec s = spec(d, false, 2);
  for (const int variance_trees : {0, 5}) {
    bart::CvNoise noise;
    noise.variance_trees = variance_trees;
    const std::vector<double> mean = validate(s, {a}, 1, bart::PosteriorSummary::mean, noise);
    CHECK(mean == bart::cross_validate(s, d, fold, 4, {a}, 2, SILENT, bart::LEAST_SHARE, noise));
    for (const bart::PosteriorSummary summary : {bart::PosteriorSummary::median, bart::PosteriorSummary::mode}) {
      const std::vector<double> one = validate(s, {a}, 1, summary, noise);
      CHECK(one != mean);
      CHECK(one == validate(s, {a}, 4, summary, noise));
      double distance = 0;
      for (int i = 0; i < 100; i++) {
        distance = std::max(distance, std::fabs(one[i] - mean[i]));
      }
      CHECK(distance < 1);
      // points that would share their models with the mean have their own, those that they have alone
      const std::vector<double> both = validate(s, {a, same_trees}, 3, summary, noise), other = validate(s, {same_trees}, 1, summary, noise);
      CHECK(std::equal(one.begin(), one.end(), both.begin()));
      CHECK(std::equal(other.begin(), other.end(), both.begin() + 100));
    }
  }
  // of one draw, all three are this draw
  bart::ModelSpec single = spec(d, false, 1);
  single.num_samples = 1;
  const std::vector<double> draw = validate(single, {a}, 1, bart::PosteriorSummary::mean);
  CHECK(draw == validate(single, {a}, 1, bart::PosteriorSummary::median));
  CHECK(draw == validate(single, {a}, 1, bart::PosteriorSummary::mode));
  const bart::TrainingData classes = data(100, 3, true);
  CHECK_THROWS(bart::cross_validate(spec(classes, true, 1), classes, fold, 4, {a}, 1, SILENT, 2, bart::CvNoise(), nullptr, bart::PosteriorSummary::median));
}

TEST_CASE("draws of sigma^2 reweighted to another prior are draws under that prior") {
  // sigma^2 given 30 residuals with sum of squares 12, under nu lambda / chi^2_nu: the posterior is inverse gamma, whose mean is known
  const bart::SigsqPrior from{3, 0.6}, to{10, 5};
  bart::Rng rng(4);
  std::vector<double> draws(200000), weights;
  for (double& v : draws) {
    v = rng.inverse_gamma((from.nu + 30) / 2, 2 / (12 + from.nu_lambda));
  }
  const double share = bart::reweight_sigsq_prior(draws, from, to, weights);
  CHECK((share > 0.3 && share < 0.99));
  double mean = 0, sum = 0;
  for (std::size_t g = 0; g < draws.size(); g++) {
    mean += weights[g] * draws[g];
    sum += weights[g];
  }
  CHECK(sum == Catch::Approx(1));
  CHECK(mean == Catch::Approx((12 + to.nu_lambda) / (30 + to.nu - 2)).epsilon(0.01));
  CHECK(bart::reweight_sigsq_prior(draws, from, from, weights) == Catch::Approx(1));
  CHECK(bart::reweight_sigsq_prior(draws, from, {3, 1e4}, weights) < 0.01);
}

TEST_CASE("cross-validation shares models between priors of sigma^2 where the draws allow it") {
  const bart::TrainingData d = data(200, 3, false);
  bart::ModelSpec s = spec(d, false, 1, 400);
  const std::vector<int> fold = bart::random_folds(200, 4, 7);
  const std::vector<bart::GridPoint> grid = {{2, 3, bart::chisq_quantile(0.1, 3), 0.95, 10}, {2, 3, bart::chisq_quantile(0.01, 3), 0.95, 10},
                                             {2, 10, bart::chisq_quantile(0.25, 10), 0.95, 10}, {3, 3, bart::chisq_quantile(0.1, 3), 0.95, 5}};
  int num_models = 0;
  const auto count = [&](int done) { num_models = done; };
  const std::vector<double> own = bart::cross_validate(s, d, fold, 4, grid, 4, count, 2);
  CHECK(num_models == 16);
  const std::vector<double> shared = bart::cross_validate(s, d, fold, 4, grid, 4, count, 0);
  CHECK(num_models == 8);
  CHECK(shared == bart::cross_validate(s, d, fold, 4, grid, 1, SILENT, 0));
  const auto rmse = [&](const std::vector<double>& y_hat, int g) { return bart::loss_of(bart::Loss::rmse, d.y.data(), &y_hat[g * 200], 200, 0.5); };
  // the point with the middle prior and the one without others have their own model, the same as before
  CHECK(std::equal(own.begin(), own.begin() + 200, shared.begin()));
  CHECK(std::equal(own.begin() + 600, own.end(), shared.begin() + 600));
  for (int g = 1; g < 3; g++) {
    CHECK(rmse(shared, g) != rmse(own, g));
    CHECK(rmse(shared, g) == Catch::Approx(rmse(own, g)).epsilon(0.05));
  }
  // an impossible demand on the draws makes every point get its own model after all
  CHECK(bart::cross_validate(s, d, fold, 4, grid, 4, count, 1) == own);
  CHECK(num_models == 16);
}

TEST_CASE("the log densities of cross-validation are those of held_out") {
  const int n = 120;
  const bart::TrainingData d = data(n, 3, false);
  bart::ModelSpec s = spec(d, false, 1, 200);
  s.has_seed = true;
  s.seed = 11;
  const std::vector<int> fold = bart::random_folds(n, 4, 7);
  const std::vector<bart::GridPoint> grid = {{2, 3, bart::chisq_quantile(0.1, 3), 0.95, 10}, {2, 10, bart::chisq_quantile(0.25, 10), 0.95, 10},
                                             {3, 3, bart::chisq_quantile(0.1, 3), 0.95, 5}};
  for (const int variance_trees : {0, 5}) {
    for (const bool log_response : {false, true}) {
      const bart::CvNoise noise{variance_trees, log_response, log_response ? 0.5 : 1.5};
      std::vector<double> own, again, shared;
      const std::vector<double> y_hat = bart::cross_validate(s, d, fold, 4, grid, 1, SILENT, 2, noise, &own);
      CHECK(y_hat == bart::cross_validate(s, d, fold, 4, grid, 3, SILENT, 2, noise, &again));
      CHECK(own == again);
      for (std::size_t g = 0; g < grid.size(); g++) {
        bart::HeldOutData h;
        h.x = d.x;
        h.y = d.y;
        h.prior_variance = d.prior_variance;
        h.parts.variance_trees = variance_trees;
        h.parts.variance_prior_sd = noise.variance_prior_sd;
        h.log_response = log_response;
        bart::HeldOutOptions o;
        o.fold = fold;
        o.num_folds = 4;
        o.seed = 11;
        bart::ModelSpec at = s;
        at.settings.k = grid[g].k;
        at.settings.nu = grid[g].nu;
        at.settings.chisq_quantile = grid[g].chisq_quantile;
        at.settings.num_trees = grid[g].num_trees;
        const bart::HeldOut held_out = bart::held_out(at, h, o, 2, nullptr);
        CHECK(std::equal(held_out.scores.ln_density.begin(), held_out.scores.ln_density.end(), own.begin() + g * n));
        CHECK(std::equal(held_out.mean.begin(), held_out.mean.end(), y_hat.begin() + g * n));
      }
      // pairs of nu and the quantile that share models: near the densities of their own, or with a variance forest, where none are shared, the same
      bart::cross_validate(s, d, fold, 4, grid, 2, SILENT, 0, noise, &shared);
      if (variance_trees > 0) {
        CHECK(shared == own);
        continue;
      }
      CHECK(shared != own);
      for (std::size_t g = 0; g < grid.size(); g++) {
        const auto mean = [&](const std::vector<double>& ln) { return bart::log_score(std::vector<double>(ln.begin() + g * n, ln.begin() + (g + 1) * n)).mean; };
        CHECK(std::fabs(mean(shared) - mean(own)) < 0.05);
      }
    }
  }
  std::vector<double> none;
  CHECK_THROWS(bart::cross_validate(spec(data(n, 3, true), true, 1), data(n, 3, true), fold, 4, {grid[0]}, 1, SILENT, 0, {}, &none));
  CHECK_THROWS(bart::cross_validate(spec(data(n, 3, true), true, 1), data(n, 3, true), fold, 4, {grid[0]}, 1, SILENT, 0, {5, false}));
}

TEST_CASE("log densities of normal mixtures, with weights and without") {
  const std::vector<double> means = {0, 1, 2, 3, -1, 5}, variances = {1, 0.5, 4}, y = {0.3, 1.2};
  CHECK(bart::normal_ln_density(means, variances, y, {}, 2) == bart::normal_scores(means, variances, y, {}, 3, 1).ln_density);
  const std::vector<double> weights = {0.2, 0.7, 0.1}, weighted = bart::normal_ln_density(means, variances, y, weights, 1);
  for (int i = 0; i < 2; i++) {
    double density = 0;
    for (int g = 0; g < 3; g++) {
      const double z = y[i] - means[g * 2 + i];
      density += weights[g] * std::exp(-0.5 * z * z / variances[g]) / std::sqrt(2 * 3.14159265358979323846 * variances[g]);
    }
    CHECK(weighted[i] == Catch::Approx(std::log(density)));
  }
  CHECK_THROWS(bart::normal_ln_density(means, variances, y, {1}, 1));
}

TEST_CASE("a search by log densities takes errors of any sign") {
  const bart::TrainingData d = data(100, 3, false);
  bart::ModelSpec s = spec(d, false, 1);
  s.has_seed = true;
  s.seed = 4;
  const std::vector<int> fold = bart::random_folds(100, 4, 7);
  bart::TrainingData small = d;
  for (double& v : small.y) {
    v *= 0.001;
  }
  using Scale = bart::SearchRange::Scale;
  const bart::HyperparameterRanges ranges = {{1, 5, Scale::log}, {3, 3, Scale::log}, {0.9, 0.9, Scale::log_complement}, {0.95, 0.95}, {5, 20, Scale::log, true}};
  for (const auto method : {bart::SearchMethod::random, bart::SearchMethod::halving, bart::SearchMethod::bayesian}) {
    for (const int variance_trees : {0, 5}) {
      const auto trials = bart::search_hyperparameters(s, small, fold, 4, ranges, method, 9, bart::Loss::log_density, 0.5, 3, 2, SILENT, 0, {variance_trees, false});
      const int best = bart::best_trial(trials);
      REQUIRE(best >= 0);
      CHECK(trials[best].error < 0);
      CHECK(trials.back().round > (method == bart::SearchMethod::random ? 0 : 2));
      std::vector<double> ln_density;
      const std::vector<double>& p = trials[best].point;
      bart::cross_validate(s, small, fold, 4, {{p[0], p[1], bart::chisq_quantile(1 - p[2], p[1]), p[3], static_cast<int>(p[4])}}, 1, SILENT, 0, {variance_trees, false}, &ln_density);
      CHECK(trials[best].error == Catch::Approx(-bart::log_score(ln_density).mean));
    }
  }
}
