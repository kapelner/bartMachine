#include "bart_core.h"

#include "bart_math.h"
#include "bart_model.h"
#include "bart_parallel.h"

#include "catch_amalgamated.hpp"

namespace {

#ifdef BART_TESTS_SANITIZED
const int SAMPLES = 60;
#else
const int SAMPLES = 400;
#endif

struct Data {
  std::shared_ptr<const bart::Predictors> x;
  std::vector<double> y;
};

Data data(int n, int p, double noise = 0.2) {
  bart::Rng rng(9);
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 5 * x[i] + noise * rng.gaussian();
  }
  return {std::make_shared<const bart::Predictors>(x, n, p), y};
}

bart::ModelSpec spec(int num_chains) {
  bart::ModelSpec s;
  s.settings.num_trees = 10;
  s.settings.num_burn_in = 50;
  s.num_chains = num_chains;
  s.num_samples = SAMPLES + 1;
  s.has_seed = true;
  s.seed = 4;
  return s;
}

}  // namespace

TEST_CASE("a model does not depend on the number of threads, and its parts fit together") {
  const Data d = data(150, 3);
  const bart::ModelSpec s = spec(3);
  const bart::ModelResult a = bart::build_model(s, d.x, d.y, true, 1, nullptr), b = bart::build_model(s, d.x, d.y, true, 4, nullptr);
  CHECK(a.forest.value == b.forest.value);
  CHECK(a.forest.split_attribute == b.forest.split_attribute);
  CHECK(a.sigsqs == b.sigsqs);
  CHECK(a.mh_record == b.mh_record);
  CHECK(a.in_sample_mean == b.in_sample_mean);
  CHECK(static_cast<int>(a.forest.tree_start.size()) == s.num_samples * 10 + 1);
  CHECK(static_cast<int>(a.kept_sigsqs.size()) == s.num_samples);
  CHECK_NOTHROW(a.view(s, 3).validate(a.forest.value.size(), a.forest.tree_start.size()));
  double mean_sigsq = 0, rss = 0;
  for (double v : a.kept_sigsqs) {
    mean_sigsq += v / s.num_samples;
  }
  for (int i = 0; i < 150; i++) {
    rss += (a.in_sample_mean[i] - d.y[i]) * (a.in_sample_mean[i] - d.y[i]);
  }
  CHECK(mean_sigsq < 0.15);  // the noise has variance 0.04, the response about 2
  CHECK(rss / 150 < 0.1);
  bart::ModelSpec other = s;
  other.seed = 5;
  CHECK(bart::build_model(other, d.x, d.y, false, 1, nullptr).forest.value != a.forest.value);
}

TEST_CASE("the share of every chain") {
  bart::ModelSpec s = spec(3);
  s.num_samples = 10;
  s.settings.thin = 2;
  CHECK(s.samples_per_chain() == 4);
  CHECK(s.num_iterations() == 58);
  CHECK((s.num_kept(0) == 4 && s.num_kept(1) == 4 && s.num_kept(2) == 2));
  s.num_chains = 8;
  CHECK((s.num_kept(4) == 2 && s.num_kept(5) == 0 && s.num_kept(7) == 0));
  const Data d = data(30, 2);
  CHECK(bart::build_model(s, d.x, d.y, true, 2, nullptr).kept_sigsqs.size() == 10);
}

TEST_CASE("builds on changed data do not depend on the number of threads and do what they say") {
  const Data d = data(120, 3);
  bart::PermutationData p;
  p.x = d.x;
  p.y = d.y;
  p.ols_for_permuted = true;
  bart::ModelSpec s = spec(1);
  s.num_samples = SAMPLES / 2;
  s.settings.sample_var_y = bart::ols_residual_variance(*d.x, d.y, false);
  const std::vector<double> props = bart::permuted_inclusion_proportions(s, p, 2, 4, false, 1, nullptr);
  CHECK(props == bart::permuted_inclusion_proportions(s, p, 2, 4, false, 3, nullptr));
  for (int row = 0; row < 5; row++) {
    CHECK(props[row] + props[5 + row] + props[10 + row] == Catch::Approx(1));
  }
  CHECK(props[0] > props[1]);  // the first predictor is the signal
  const std::vector<double> useful = bart::permuted_pseudo_rsq(s, p, {0}, 3, 2, nullptr), useless = bart::permuted_pseudo_rsq(s, p, {1}, 3, 1, nullptr);
  CHECK(useful[0] < 0.6);
  CHECK(useless[0] > 0.9);
  std::vector<int> fold(120);
  for (int i = 0; i < 120; i++) {
    fold[i] = 1 + i % 4;
  }
  const std::vector<double> prior(4, s.settings.sample_var_y);
  const std::vector<double> cv = bart::cross_validate(s, p, fold, 4, prior, 1, nullptr);
  CHECK(cv == bart::cross_validate(s, p, fold, 4, prior, 4, nullptr));
  double sse = 0;
  for (int i = 0; i < 120; i++) {
    sse += (cv[i] - d.y[i]) * (cv[i] - d.y[i]);
  }
  CHECK(std::sqrt(sse / 120) < 0.5);
  CHECK_THROWS(bart::cross_validate(s, p, fold, 4, {1, 2}, 1, nullptr));
}

TEST_CASE("the residual variance of a regression") {
  // y = x1 exactly, with an aliased and a constant column; then noise orthogonal to the design
  const std::vector<double> x = {1, 2, 3, 4, 2, 4, 6, 8, 5, 5, 5, 5};
  CHECK(bart::ols_residual_variance(bart::Predictors(std::vector<double>(x.begin(), x.begin() + 8), 4, 2), {1, 2, 3, 4}, false) < 1e-25);
  const bart::Predictors one(std::vector<double>{1, 2, 3, 4}, 4, 1);
  // residuals of (0, 1, 1, 0) / 1 - 0.5 on a constant and x are +-0.5
  CHECK(bart::ols_residual_variance(one, {0, 1, 1, 0}, false) == Catch::Approx(1.0 / 3));
  const bart::Predictors holes(std::vector<double>{bart::NaN, 2, 3, bart::NaN}, 4, 1);
  CHECK(std::isfinite(bart::ols_residual_variance(holes, {0, 1, 2, 5}, true)));
  CHECK(std::isnan(bart::ols_residual_variance(bart::Predictors(std::vector<double>(4, bart::NaN), 4, 1), {0, 1, 2, 5}, false)));
}

TEST_CASE("errors and interrupts stop all jobs and name the one that failed") {
  struct Fails : bart::Job {
    explicit Fails(int i) : index(i) {}
    int index, steps = 0;
    bool advance() override {
      if (index == 2 && ++steps == 3) {
        throw std::runtime_error("no luck");
      }
      return index == 2 || ++steps < 1000;
    }
  };
  for (int threads : {1, 4}) {
    CHECK_THROWS_WITH(bart::run_jobs(5, threads, "test", [](int i) -> std::unique_ptr<bart::Job> { return std::make_unique<Fails>(i); }, nullptr),
                      "test 3 of 5 failed: no luck");
    struct Endless : bart::Job {
      bool advance() override { return true; }
    };
    int calls = 0;
    CHECK_THROWS_WITH(bart::run_jobs(2, threads, "test", [](int) -> std::unique_ptr<bart::Job> { return std::make_unique<Endless>(); },
                                     [&](const std::vector<int>&) {
                                       if (++calls == 2) {
                                         throw std::runtime_error("interrupted");
                                       }
                                     }),
                      "interrupted");
    std::vector<int> done(100, 0);
    bart::parallel_blocks(100, threads, [&] { return [&](int b) { done[b]++; }; });
    CHECK(done == std::vector<int>(100, 1));
    CHECK_THROWS_WITH(bart::parallel_blocks(100, threads, [&] { return [&](int b) { if (b == 50) throw std::runtime_error("block 50"); }; }), "block 50");
  }
}
