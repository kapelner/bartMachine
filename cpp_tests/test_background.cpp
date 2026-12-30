#include "bart_core.h"

#include "bart_augment.h"
#include "bart_background.h"
#include "bart_model.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <chrono>
#include <thread>

namespace {

struct Data {
  std::shared_ptr<const bart::Predictors> x;
  std::vector<double> y;
};

Data data(int n, int p) {
  bart::Rng rng(9);
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 5 * x[i] + 0.2 * rng.gaussian();
  }
  return {std::make_shared<const bart::Predictors>(x, n, p), y};
}

bart::ModelSpec spec(int num_chains, int num_samples, int thin = 1) {
  bart::ModelSpec s;
  s.settings.num_trees = 10;
  s.settings.num_burn_in = 20;
  s.settings.thin = thin;
  s.settings.sparse = true;
  s.num_chains = num_chains;
  s.num_samples = num_samples;
  s.has_seed = true;
  s.seed = 4;
  return s;
}

void check_same(const bart::ModelResult& a, const bart::ModelResult& b) {
  CHECK(a.forest.tree_start == b.forest.tree_start);
  CHECK(a.forest.split_attribute == b.forest.split_attribute);
  CHECK(a.forest.value == b.forest.value);
  CHECK(a.sigsqs == b.sigsqs);
  CHECK(a.kept_sigsqs == b.kept_sigsqs);
  CHECK(a.num_leaves == b.num_leaves);
  CHECK(a.mh_record == b.mh_record);
  CHECK(a.split_probs == b.split_probs);
  CHECK(a.concentrations == b.concentrations);
  CHECK(a.in_sample_mean == b.in_sample_mean);
  CHECK(a.second_forest.tree_start == b.second_forest.tree_start);
  CHECK(a.second_forest.value == b.second_forest.value);
}

// Raises the flag in a report once a chain has done this many iterations
struct StopAfter {
  std::atomic<bool> stop{false};
  int iterations;
  explicit StopAfter(int after) : iterations(after) {}
  void operator()(const std::vector<int>& progress) {
    if (*std::max_element(progress.begin(), progress.end()) >= iterations) {
      stop.store(true);
    }
  }
};

}  // namespace

TEST_CASE("a stopped model is the one that a shorter run gives") {
  const Data d = data(300, 3);
  const int thin = GENERATE(1, 3);
  const int num_chains = GENERATE(1, 3);
  const int threads = GENERATE(1, 3);
  const bart::ModelSpec long_run = spec(num_chains, 60000, thin);
  StopAfter when(25);
  bart::ModelSpec built;
  const bart::ModelResult stopped = bart::build_model(long_run, d.x, d.y, true, threads, std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < long_run.num_samples);
  CHECK(built.num_chains <= num_chains);
  check_same(stopped, bart::build_model(built, d.x, d.y, true, 2, nullptr));
}

TEST_CASE("a stopped model with a second forest is the one that a shorter run gives") {
  const Data d = data(300, 3);
  bart::Augmentation a;
  a.variance_trees = 5;
  const int thin = GENERATE(1, 2);
  bart::ModelSpec long_run = spec(2, 40000, thin);
  long_run.settings.constant_variance_share = GENERATE(0.0, 0.5);
  StopAfter when(25);
  bart::ModelSpec built;
  const std::vector<double> rows(900, 0.5);
  const bart::AugmentedModel stopped =
      bart::build_augmented_model(long_run, a, d.x, d.y, rows.data(), 2, std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < 40000);
  REQUIRE(built.num_chains >= 1);
  if (built.num_chains < 2) {
    return;  // the streams of the second forests come after those of all chains, so without the second chain a shorter run has others
  }
  const bart::AugmentedModel shorter = bart::build_augmented_model(built, a, d.x, d.y, rows.data(), 2, nullptr);
  check_same(stopped.result, shorter.result);
  CHECK(stopped.fit.num_samples == built.num_samples);
}

TEST_CASE("a model stopped during the burn-in has no samples, one stopped at its end has all") {
  const Data d = data(300, 3);
  bart::ModelSpec s = spec(2, 1000), built;
  s.settings.num_burn_in = 1000000;
  std::atomic<bool> stop{true};
  CHECK(bart::build_model(s, d.x, d.y, true, 2, nullptr, &stop, &built).forest.tree_start.size() <= 1);
  CHECK(built.num_samples == 0);
  s = spec(2, 31);
  StopAfter when(s.num_iterations());
  const bart::ModelResult r = bart::build_model(s, d.x, d.y, true, 2, std::ref(when), &when.stop, &built);
  CHECK(built.num_samples == 31);
  check_same(r, bart::build_model(s, d.x, d.y, true, 1, nullptr));
}

TEST_CASE("work in the background reports, stops, fails and is given up") {
  const auto pause = [] { std::this_thread::sleep_for(std::chrono::milliseconds(1)); };
  const auto until_stopped = [&](const std::atomic<bool>& stop, const bart::Background::Report& report) {
    for (int i = 1; !stop.load(); i++) {
      report({i});
      pause();
    }
  };
  {
    bart::Background b(until_stopped);
    while (b.status().progress.empty()) {
      pause();
    }
    CHECK(b.status().running);
    b.stop();
    while (b.status().running) {
      pause();
    }
    CHECK(b.status().error.empty());
    CHECK(b.status().seconds == b.status().seconds);
  }
  {
    bart::Background b([](const std::atomic<bool>&, const bart::Background::Report&) { throw std::runtime_error("no luck"); });
    while (b.status().running) {
      pause();
    }
    CHECK(b.status().error == "no luck");
  }
  // it ends although nobody stopped it, and it never looks at stop
  const bart::Background b([&](const std::atomic<bool>&, const bart::Background::Report& report) {
    for (;;) {
      report({});
      pause();
    }
  });
}
