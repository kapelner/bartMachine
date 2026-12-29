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
      run({1e308, -1e308, 1e-308, 0, 5e-324}, {0, 1e300, -1e300, 3, 9}, 5, 1);                     // an overflowing range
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

namespace {

// The last kept sample of a chain, to start another from
bart::ChainStart last_sample(bart::Chain& chain, const bart::Response& response, int num_trees) {
  const bart::ForestArrays& f = chain.kept();
  bart::ChainStart s;
  s.scale = response.scale;
  s.sigsq = response.sigsq_to_response(chain.sigsqs().back());
  const std::size_t first_tree = f.tree_start.size() - 1 - num_trees;
  const int first = f.tree_start[first_tree];
  s.trees.tree_start.clear();
  for (int m = 0; m <= num_trees; m++) {
    s.trees.tree_start.push_back(f.tree_start[first_tree + m] - first);
  }
  s.trees.split_attribute.assign(f.split_attribute.begin() + first, f.split_attribute.end());
  s.trees.value.assign(f.value.begin() + first, f.value.end());
  s.trees.left_child.assign(f.left_child.begin() + first, f.left_child.end());
  s.trees.missing_right.assign(f.missing_right.begin() + first, f.missing_right.end());
  return s;
}

// The first rows of a problem
Problem first_rows(const Problem& d, int n) {
  Problem out{n, d.p, {}, std::vector<double>(d.y.begin(), d.y.begin() + n)};
  for (int j = 0; j < d.p; j++) {
    out.x.insert(out.x.end(), d.x.begin() + static_cast<std::ptrdiff_t>(j) * d.n, d.x.begin() + static_cast<std::ptrdiff_t>(j) * d.n + n);
  }
  return out;
}

}  // namespace

TEST_CASE("a chain can start from the last sample of a chain on some of the records") {
  int combination = 0;
  for (bool ties : {false, true}) {
    for (bool missing : {false, true}) {
      for (bool classes : {false, true}) {
        for (bool sampled : {false, true}) {
          for (int option = 0; option < 4; option++) {
            Problem all = problem(90, 4, ties, missing, classes, 1000 + ++combination);
            for (int j = 0; j < 4; j++) {  // the new records widen the ranges of the predictors and of the response
              all.x[static_cast<std::size_t>(j) * 90 + 60 + j] = -1.5;
              all.x[static_cast<std::size_t>(j) * 90 + 80 + j] = 7;
            }
            if (!classes) {
              all.y[70] = -9;
              all.y[71] = 30;
            }
            const Problem old = first_rows(all, 60);
            bart::Settings s;
            s.classification = classes;
            s.num_trees = 5;
            s.num_burn_in = 10;
            s.alpha = 0.99;
            s.beta = 0.5;
            s.sample_k = s.sparse = sampled;
            s.num_cuts = option == 1 ? 6 : 0;
            s.cache_splits = option != 2;
            if (option == 3) {
              s.interaction_groups = {{0, 1}, {0, 2}};
            }
            INFO("ties " << ties << " missing " << missing << " classes " << classes << " sampled " << sampled << " option " << option);
            const bart::Response old_response(old.y, s);
            bart::Chain before(old.predictors(), std::make_shared<const bart::Response>(old_response), s, 60, 50, bart::Rng(combination));
            while (before.iterate()) {
            }
            bart::ChainStart start = last_sample(before, old_response, 5);
            start.k = sampled ? before.ks().back() : bart::NaN;
            const auto response = std::make_shared<const bart::Response>(all.y, s);
            s.num_burn_in = 5;
            bart::Chain chain(all.predictors(), response, s, 65, 60, bart::Rng(combination));
            chain.start_from(start);
            for (bool more = true; more;) {
              more = chain.iterate();
              INFO("iteration " << chain.iteration());
              REQUIRE(bart::ChainInspector::check(chain) == "");
              if (chain.iteration() > 0) {
                continue;
              }
              if (!classes) {
                CHECK(response->sigsq_to_response(chain.sigsq()) == Catch::Approx(start.sigsq));
              }
              if (sampled) {
                CHECK(chain.ks()[0] == start.k);
              }
              if (option == 1) {
                continue;  // the cuts of the grid moved
              }
              // before the first draw it predicts what the old sample does, on the scale of y, for old and new records
              std::vector<double> fits(90), now;
              const bart::ForestArrays& f = start.trees;
              const bart::ForestView view = {1, 5, 4, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
              bart::predict(view, start.scale, all.x.data(), 90, 1, nullptr, fits.data());
              chain.tree_fits(now);
              for (int i = 0; i < 90; i++) {
                REQUIRE(response->scale.to_response(now[i]) == Catch::Approx(fits[i]).margin(1e-9));
              }
            }
          }
        }
      }
    }
  }
}

TEST_CASE("trees to start from that do not fit the records are cut back, and damaged ones refused") {
  const Problem d = problem(40, 3, false, false, false, 5);
  bart::Settings s;
  s.num_trees = 2;
  s.num_burn_in = 2;
  const auto response = std::make_shared<const bart::Response>(d.y, s);
  bart::ChainStart good;
  good.scale = response->scale;
  good.sigsq = 0.5;
  // x0 <= 0.5, and below it on the right x0 <= 0.2, which no record there can satisfy; then a leaf
  good.trees.tree_start = {0, 5, 6};
  good.trees.split_attribute = {0, -1, 0, -1, -1, -1};
  good.trees.value = {0.5, 0.1, 0.2, 0.2, 0.4, 0};
  good.trees.left_child = {1, -1, 3, -1, -1, -1};
  good.trees.missing_right = {0, 0, 0, 0, 0, 0};
  const auto make = [&] { return std::make_unique<bart::Chain>(d.predictors(), response, s, 30, 28, bart::Rng(1)); };
  const auto chain = make();
  chain->start_from(good);
  chain->iterate();
  REQUIRE(bart::ChainInspector::check(*chain) == "");
  CHECK(chain->num_leaves()[0] == 3);
  std::vector<double> fits;
  chain->tree_fits(fits);
  for (int i = 0; i < 40; i++) {
    CHECK(fits[i] == Catch::Approx(d.x[i] <= 0.5 ? 0.1 : 0.3));
  }
  while (chain->iterate()) {
    REQUIRE(bart::ChainInspector::check(*chain) == "");
  }
  const auto refused = [&](const std::function<void(bart::ChainStart&)>& damage) {
    bart::ChainStart bad = good;
    damage(bad);
    CHECK_THROWS_AS(make()->start_from(bad), std::invalid_argument);
  };
  refused([](bart::ChainStart& b) { b.trees.split_attribute[0] = 3; });
  refused([](bart::ChainStart& b) { b.trees.left_child[0] = 4; });
  refused([](bart::ChainStart& b) { b.trees.tree_start = {0, 6}; });
  refused([](bart::ChainStart& b) { b.trees.value.pop_back(); });
  refused([](bart::ChainStart& b) { b.trees.value[1] = bart::INF; });
  refused([](bart::ChainStart& b) { b.trees.value[0] = bart::NaN; });
  refused([](bart::ChainStart& b) { b.sigsq = bart::NaN; });
  refused([](bart::ChainStart& b) { b.sigsq = 0; });
  refused([](bart::ChainStart& b) { b.sigsq = 5e-324; });
  refused([](bart::ChainStart& b) { b.trees.value[1] = 1e300; });
  refused([](bart::ChainStart& b) { b.scale.y_max = b.scale.y_min; });
  refused([](bart::ChainStart& b) { b.scale.classification = true; });
  CHECK_THROWS(chain->start_from(good));  // it has started
  s.sample_k = true;
  for (double k : {0.0, 5e-324, 1e308, bart::INF}) {
    refused([k](bart::ChainStart& b) { b.k = k; });
  }
  s.sample_k = false;
  s.sparse = true;
  const auto sparse = make();
  sparse->start_from(good);
  while (sparse->iterate()) {
    REQUIRE(bart::ChainInspector::check(*sparse) == "");
  }
  s.sparse = false;
  s.dispersed_starts = true;
  CHECK_THROWS(make()->start_from(good));
}

TEST_CASE("from given trees the sparse prior's split probabilities stay at their means for the first iterations, but no sample is kept with them") {
  const Problem d = problem(60, 4, false, false, false, 9);
  for (const std::vector<double>& weights : {std::vector<double>(), std::vector<double>{1, 2, 3, 4}}) {
    const std::vector<double> mean = weights.empty() ? std::vector<double>(4, 0.25) : std::vector<double>{0.1, 0.2, 0.3, 0.4};
    // burn-in, and the number of iterations with the means
    for (const auto& [burn_in, held] : std::vector<std::pair<int, int>>{{50, 10}, {21, 10}, {20, 9}, {5, 2}, {3, 1}, {2, 0}}) {
      bart::Settings s;
      s.num_trees = 3;
      s.num_burn_in = burn_in;
      s.sparse = true;
      s.cov_split_prior = weights;
      const auto response = std::make_shared<const bart::Response>(d.y, s);
      bart::ChainStart start;
      start.scale = response->scale;
      start.sigsq = 0.5;
      start.trees.tree_start = {0, 3, 4, 5};  // one split, on x0: the old trees do not decide the probabilities
      start.trees.split_attribute = {0, -1, -1, -1, -1};
      start.trees.value = {0.5, 0.1, 0.2, 0, 0};
      start.trees.left_child = {1, -1, -1, -1, -1};
      start.trees.missing_right = {0, 0, 0, 0, 0};
      bart::Chain chain(d.predictors(), response, s, burn_in + 5, 5, bart::Rng(3));
      chain.start_from(start);
      INFO("burn-in " << burn_in << " weights " << weights.size());
      for (bool more = true; more;) {
        more = chain.iterate();
        const std::vector<double>& now = bart::ChainInspector::split_probabilities(chain);
        bool at_mean = true;
        for (int j = 0; j < 4; j++) {
          at_mean = at_mean && std::fabs(now[j] - mean[j]) < 1e-12;
        }
        INFO("iteration " << chain.iteration());
        REQUIRE(at_mean == (chain.iteration() <= held));
        // the trees of the next iteration are drawn with these
        REQUIRE((!at_mean || chain.iteration() + 1 < burn_in));
      }
    }
  }
}
