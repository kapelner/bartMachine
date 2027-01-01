#include "bart_core.h"

#include "chain_inspector.h"

#include "catch_amalgamated.hpp"

namespace {

struct Problem {
  int n, p;
  std::vector<double> x, y;
  std::shared_ptr<const bart::Predictors> predictors() const { return std::make_shared<const bart::Predictors>(x, n, p); }
};

Problem problem(int n, int p, bool ties, bool missing, bool classes, std::uint32_t seed) {
  bart::Rng rng(seed);
  Problem d{n, p, std::vector<double>(static_cast<std::size_t>(n) * p), std::vector<double>(n)};
  for (double& v : d.x) {
    v = ties ? std::floor(rng.uniform() * 4) : rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    d.y[i] = 3 * d.x[i] + (p > 1 ? 2 * d.x[n + i] * d.x[i] : 0) + 0.3 * rng.gaussian();
    if (classes) {
      d.y[i] = rng.uniform() < 0.3 + 0.1 * d.x[i];
    }
  }
  if (missing) {
    for (double& v : d.x) {
      v = rng.uniform() < 0.2 ? bart::NaN : v;
    }
  }
  return d;
}

}  // namespace

TEST_CASE("the state of a chain is right after every iteration, with every option") {
  int combination = 0;
  for (bool ties : {false, true}) {
    for (bool missing : {false, true}) {
      for (bool classes : {false, true}) {
        for (bool any_node : {false, true}) {
          for (int option = 0; option < 6; option++) {
            const Problem d = problem(60, 4, ties, missing, classes, ++combination);
            bart::Settings s;
            s.classification = classes;
            s.num_trees = 5;
            s.num_burn_in = 10;
            s.change_any_node = any_node;
            s.sample_k = any_node;
            s.sparse = any_node;
            s.num_warm_start = any_node ? 3 : 0;
            s.alpha = 0.99;
            s.beta = 0.5;  // deep trees
            s.cache_splits = option != 1;
            s.num_cuts = option == 2 ? 6 : 0;
            s.dispersed_starts = option == 3;
            if (option == 4) {
              s.interaction_groups = {{0, 1}, {0, 2}};
            }
            if (option == 5) {
              s.cov_split_prior = {1, 5, 0.1, 2};
            }
            if (option == 3) {
              s.fixed_split_probs = {0, 0.3, 0, 0};  // exempt from the sparse prior; not used without it
            }
            INFO("ties " << ties << " missing " << missing << " classes " << classes << " any node " << any_node << " option " << option);
            auto response = std::make_shared<const bart::Response>(d.y, s);
            bart::Chain chain(d.predictors(), response, s, 150, 140, bart::Rng(combination));
            chain.accumulate_in_sample();
            bool more = true;
            while (more) {
              more = chain.iterate();
              const std::string wrong = bart::ChainInspector::check(chain);
              INFO("iteration " << chain.iteration());
              REQUIRE(wrong.empty());
              REQUIRE(wrong == "");
            }
            CHECK(chain.kept().tree_start.size() == 140 * 5 + 1);
            // the fits accumulated while sampling are those of the kept trees
            const bart::ForestArrays& f = chain.kept();
            const bart::ForestView view = {140, 5, 4, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
            view.validate(f.value.size(), f.tree_start.size());
            std::vector<double> mean(60);
            bart::predict(view, response->scale, d.x.data(), 60, 1, nullptr, mean.data());
            for (int i = 0; i < 60; i++) {
              REQUIRE(std::fabs(mean[i] - (chain.in_sample_sum_hi()[i] + chain.in_sample_sum_lo()[i]) / 140) < 1e-12 * (1 + std::fabs(mean[i])));
            }
          }
        }
      }
    }
  }
}

TEST_CASE("extreme data") {
  bart::Settings s;
  s.num_trees = 3;
  s.num_burn_in = 5;
  const auto run = [&](std::vector<double> x, std::vector<double> y, int n, int p) {
    bart::Chain chain(std::make_shared<const bart::Predictors>(std::move(x), n, p), std::make_shared<const bart::Response>(std::move(y), s), s, 60, 55, bart::Rng(1));
    while (chain.iterate()) {
      REQUIRE(bart::ChainInspector::check(chain) == "");
    }
  };
  for (int cuts : {0, 5}) {
    for (bool any : {false, true}) {
      s.num_cuts = cuts;
      s.change_any_node = any;
      run({1, 2}, {0, 1}, 2, 1);
      run({1, 1, 1, 1}, {0, 1, 2, 3}, 4, 1);                                                       // nothing to split on
      run({bart::NaN, bart::NaN, bart::NaN, 1, 2, 3}, {0, 1, 2}, 3, 2);                            // an all-missing predictor
      run({bart::INF, -bart::INF, 0, 1, bart::INF}, {0, 1, 2, 3, 9}, 5, 1);                        // infinite values
      run({1e308, -1e308, 1e-308, 0, 5e-324}, {0, 1e149, -1e149, 3, 9}, 5, 1);                     // an overflowing range of x, and the largest of y
      run({1, 2, 3, 4, 5, 6}, {2, 2, 2, 2, 2, 7}, 6, 1);
    }
  }
}

TEST_CASE("bad input is an error") {
  const auto x = std::make_shared<const bart::Predictors>(std::vector<double>{1, 2, 3, 4}, 4, 1);
  bart::Settings s;
  const auto chain = [&](std::vector<double> y) { bart::Chain(x, std::make_shared<const bart::Response>(std::move(y), s), s, 10, 5, bart::Rng(1)); };
  CHECK_NOTHROW(chain({1, 2, 3, 4}));
  CHECK_THROWS(chain({1, 2, 3}));
  CHECK_THROWS(chain({1, 2, 3, bart::NaN}));
  CHECK_THROWS(chain({1, 2, 3, bart::INF}));
  CHECK_THROWS(chain({2, 2, 2, 2}));
  CHECK_THROWS(chain({1, 2, 3, 1e151}));  // the variance would not be a number
  CHECK_THROWS(chain({0, 0, 0, 1e-151}));
  s.cov_split_prior = {1, 1};
  CHECK_THROWS(chain({1, 2, 3, 4}));
  s.cov_split_prior.clear();
  s.interaction_groups = {{1}};
  CHECK_THROWS(chain({1, 2, 3, 4}));
  s.interaction_groups.clear();
  s.chisq_quantile = 0;
  CHECK_THROWS(chain({1, 2, 3, 4}));
  s.classification = true;
  CHECK_THROWS(chain({1, 0, 1, 2}));
  CHECK_NOTHROW(chain({1, 0, 1, 1}));
}

TEST_CASE("predictors exempt from the sparse prior keep their split probabilities") {
  const Problem d = problem(80, 4, false, false, false, 3);
  const auto fit = [&](std::vector<double> fixed) {
    bart::Settings s;
    s.num_trees = 10;
    s.num_burn_in = 20;
    s.sparse = true;
    s.fixed_split_probs = std::move(fixed);
    auto chain = std::make_unique<bart::Chain>(d.predictors(), std::make_shared<const bart::Response>(d.y, s), s, 120, 100, bart::Rng(5));
    while (chain->iterate()) {
    }
    return chain;
  };
  const auto none = fit({}), zeros = fit({0, 0, 0, 0}), one = fit({0, 0, 0.25, 0});
  CHECK(none->kept().value == zeros->kept().value);
  CHECK(none->kept().value != one->kept().value);
  const std::vector<double>& sums = one->split_prob_sums();
  CHECK(sums[2] == Catch::Approx(25));
  CHECK(sums[0] + sums[1] + sums[3] == Catch::Approx(75));
  CHECK_THROWS_AS(fit({0.5, 0.5, 0, 0}), std::invalid_argument);
  CHECK_THROWS_AS(fit({-0.1, 0, 0, 0}), std::invalid_argument);
  CHECK_THROWS_AS(fit({0.1, 0}), std::invalid_argument);
}
