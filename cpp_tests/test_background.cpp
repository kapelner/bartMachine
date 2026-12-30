#include "bart_core.h"

#include "bart_augment.h"
#include "bart_background.h"
#include "bart_diagnostics.h"
#include "bart_model.h"
#include "bart_rng.h"
#include "bart_watch.h"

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
  // the chains left out are the last ones here, as they start in their order
  check_same(stopped, bart::build_model(built, d.x, d.y, true, 2, nullptr));
}

TEST_CASE("a stopped model with a second forest is the one that a shorter run gives") {
  const Data d = data(300, 3);
  bart::Augmentation a;
  a.variance_trees = 5;
  const int thin = GENERATE(1, 2);
  StopAfter when(25);
  bart::ModelSpec built;
  const std::vector<double> rows(900, 0.5);
  const bart::AugmentedModel stopped =
      bart::build_augmented_model(spec(2, 40000, thin), a, d.x, d.y, rows.data(), 2, std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < 40000);
  REQUIRE(built.num_chains == 2);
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

namespace {

const std::vector<int> ROWS{0, 7, 150, 299};

// What Watch::convergence() must say of f(x) once a model is complete: draws are of f(x) at all n rows, by sample
bart::Convergence of_draws(const std::vector<double>& draws, int n, int num_samples, int num_chains) {
  bart::Convergence out;
  for (int row : ROWS) {
    std::vector<double> f;
    for (int s = 0; s < num_samples; s++) {
      f.push_back(draws[static_cast<std::size_t>(s) * n + row]);
    }
    const bart::Convergence c = bart::convergence(f.data(), num_samples / num_chains, num_chains);
    out.rhat = std::fmax(out.rhat, c.rhat);
    out.ess_bulk = std::fmin(out.ess_bulk, c.ess_bulk);
    out.ess_tail = std::fmin(out.ess_tail, c.ess_tail);
  }
  return out;
}

void check_same(const bart::Convergence& a, const bart::Convergence& b) {
  CHECK(a.rhat == b.rhat);
  CHECK(a.ess_bulk == b.ess_bulk);
  CHECK(a.ess_tail == b.ess_tail);
}

// The values of the predictors, which data() does not keep
std::vector<double> values(int n, int p) {
  bart::Rng rng(9);
  std::vector<double> x(static_cast<std::size_t>(n) * p);
  for (double& v : x) {
    v = rng.uniform();
  }
  return x;
}

}  // namespace

TEST_CASE("a watched model is the same, and its convergence that of the finished model") {
  const int n = 300, num_chains = GENERATE(1, 3), thin = GENERATE(1, 2), threads = GENERATE(1, 3);
  const bool classification = GENERATE(false, true);
  Data d = data(n, 3);
  bart::ModelSpec s = spec(num_chains, 90, thin);
  s.settings.classification = classification;
  if (classification) {
    for (double& y : d.y) {
      y = y > 2.5 ? 1 : 0;
    }
  }
  const bart::ModelResult plain = bart::build_model(s, d.x, d.y, true, threads, nullptr);
  s.watch = std::make_shared<bart::Watch>(ROWS);
  const bart::ModelResult watched = bart::build_model(s, d.x, d.y, true, threads, nullptr);
  check_same(plain, watched);

  const bart::Watch::Seen seen = s.watch->convergence();
  CHECK(seen.state == bart::Watch::State::known);
  CHECK(seen.num_chains == num_chains);
  CHECK(seen.num_draws == 90 / num_chains);
  std::vector<double> draws(static_cast<std::size_t>(n) * 90);
  bart::predict(plain.view(s, 3), plain.scale, values(n, 3).data(), n, 1, draws.data(), nullptr);
  if (classification) {
    std::transform(draws.begin(), draws.end(), draws.begin(), bart::probit_scale);
  }
  check_same(seen.f, of_draws(draws, n, 90, num_chains));
  CHECK(seen.has_sigsq == !classification);
  if (!classification) {
    check_same(seen.sigsq, bart::convergence(plain.kept_sigsqs.data(), 90 / num_chains, num_chains));
  }
  const bart::Watch::Draws all = s.watch->draws();
  CHECK(all.num_leaves == plain.num_leaves);
  CHECK(all.sigsq == (classification ? std::vector<double>() : plain.sigsqs));
  CHECK(all.iteration.back() == s.num_iterations());
  CHECK(all.chain.back() == num_chains - 1);
}

TEST_CASE("the convergence of a watched model has its linear part, its groups and the mean of its errors") {
  const int n = 300;
  const Data d = data(n, 3);
  const std::vector<double> x = values(n, 3);
  const bool mixture = GENERATE(false, true);
  bart::Augmentation a;
  a.num_linear = 1;
  a.linear_x.assign(x.begin() + n, x.begin() + 2 * n);
  if (mixture) {
    a.errors.on = true;
    a.errors.largest_residual = 0.5;
  } else {
    a.num_groups = 4;
    for (int i = 0; i < n; i++) {
      a.group.push_back(i % 4);
    }
  }
  bart::ModelSpec s = spec(2, 60);
  s.watch = std::make_shared<bart::Watch>(ROWS);
  const bart::AugmentedModel m = bart::build_augmented_model(s, a, d.x, d.y, nullptr, 2, nullptr);
  const bart::AugmentedPosterior posterior = bart::augmented_posterior(m.result.view(s, 3), nullptr, m.fit, x.data(), n, a.linear_x.data(),
                                                                       mixture ? nullptr : a.group.data(), false, 1);
  const bart::Convergence expected = of_draws(posterior.draws, n, 60, 2), seen = s.watch->convergence().f;
  // the linear covariates are standardized here, so the last bits differ
  CHECK_THAT(seen.rhat, Catch::Matchers::WithinRel(expected.rhat, 1e-3));
  CHECK_THAT(seen.ess_bulk, Catch::Matchers::WithinRel(expected.ess_bulk, 1e-3));
}

TEST_CASE("a last chain that keeps few samples is left out, as in the finished model") {
  const Data d = data(300, 3);
  bart::ModelSpec s = spec(4, 25);  // 7, 7, 7 and 4 samples: all are cut to 4
  s.watch = std::make_shared<bart::Watch>(ROWS);
  bart::build_model(s, d.x, d.y, false, 2, nullptr);
  CHECK(s.watch->convergence().num_chains == 4);
  CHECK(s.watch->convergence().num_draws == 4);
  s = spec(4, 17);  // 5, 5, 5 and 2: the last is left out
  s.watch = std::make_shared<bart::Watch>(ROWS);
  bart::build_model(s, d.x, d.y, false, 2, nullptr);
  CHECK(s.watch->convergence().num_chains == 3);
  CHECK(s.watch->convergence().num_draws == 5);
  CHECK(s.watch->convergence().state == bart::Watch::State::known);
}

TEST_CASE("a model can be watched by another thread while it is built, and after a stop") {
  const Data d = data(300, 3);
  const int threads = GENERATE(1, 3);  // with one the later chains wait
  bart::ModelSpec s = spec(3, 3000000), built;
  s.watch = std::make_shared<bart::Watch>(ROWS);
  bart::ModelResult result;
  {
    bart::Background b([&](const std::atomic<bool>& stop, const bart::Background::Report& report) {
      result = bart::build_model(s, d.x, d.y, false, threads, report, &stop, &built);
    });
    bart::Watch::Seen seen;
    do {
      std::this_thread::sleep_for(std::chrono::milliseconds(5));
      seen = s.watch->convergence();
      const bart::Watch::Draws draws = s.watch->draws();
      CHECK(draws.sigsq.size() == draws.iteration.size());
      if (seen.state != bart::Watch::State::known) {
        CHECK(std::isnan(seen.f.rhat));
      }
    } while (seen.state == bart::Watch::State::too_few);
    if (threads == 1) {
      CHECK(seen.state == bart::Watch::State::chain_behind);
      CHECK(seen.behind == 1);
    }
    b.stop();
    while (b.status().running) {
      std::this_thread::sleep_for(std::chrono::milliseconds(5));
      s.watch->draws();
    }
  }
  const bart::Watch::Seen seen = s.watch->convergence();
  CHECK(seen.state == bart::Watch::State::known);
  CHECK(seen.num_chains == built.num_chains);
  CHECK(seen.num_draws == built.samples_per_chain());
  CHECK(seen.every == 1);
  CHECK(s.watch->draws().sigsq == result.sigsqs);
}

TEST_CASE("a model stopped in its burn-in shows its draws but no convergence") {
  const Data d = data(300, 3);
  bart::ModelSpec s = spec(2, 1000);
  s.settings.num_burn_in = 1000000;
  s.watch = std::make_shared<bart::Watch>(ROWS);
  CHECK(s.watch->convergence().state == bart::Watch::State::too_few);  // before the start
  CHECK(s.watch->draws().chain.empty());
  std::atomic<bool> stop{true};
  bart::build_model(s, d.x, d.y, false, 2, nullptr, &stop);
  CHECK(s.watch->convergence().state == bart::Watch::State::too_few);
  CHECK(s.watch->draws().sigsq.size() > 0);
}

TEST_CASE("a look at a long run compares some of its draws until it is complete") {
  const Data d = data(60, 3);
  bart::ModelSpec s = spec(2, 60000);
  s.watch = std::make_shared<bart::Watch>(std::vector<int>{3, 40});
  std::vector<bart::Watch::Seen> seen;
  const bart::ModelResult r = bart::build_model(s, d.x, d.y, false, 2, [&](const std::vector<int>&) { seen.push_back(s.watch->convergence()); });
  for (const bart::Watch::Seen& one : seen) {
    if (one.state != bart::Watch::State::known) {
      continue;
    }
    CHECK(one.every == (2 * one.num_draws - 1) / 20000 + 1);
    // sigma^2 of the same draws of the finished model: the last of every so many
    std::vector<double> sigsqs;
    for (int c = 0; c < 2; c++) {
      for (int k = one.every - 1; k < one.num_draws; k += one.every) {
        sigsqs.push_back(r.kept_sigsqs[static_cast<std::size_t>(c) * 30000 + k]);
      }
    }
    check_same(one.sigsq, bart::convergence(sigsqs.data(), one.num_draws / one.every, 2));
  }
  REQUIRE(!seen.empty());
  CHECK(seen.back().every == 3);
  const bart::Watch::Seen last = s.watch->convergence();
  CHECK(last.every == 1);
  check_same(last.sigsq, bart::convergence(r.kept_sigsqs.data(), 30000, 2));
}
