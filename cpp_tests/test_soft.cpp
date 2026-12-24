#include "bart_core.h"

#include "bart_soft.h"

#include "catch_amalgamated.hpp"

#include <Eigen/Dense>

#include <algorithm>
#include <cmath>
#include <numeric>

// Soft trees: the marginal likelihood and the draw of the leaves against a dense calculation, what the chain keeps up to date against what it should be, and
// the limit of a small bandwidth. calibration/soft_splits/exact_check.R checks the posterior itself

namespace {

using bart::soft::SoftForest;
using bart::soft::SoftSettings;

constexpr int N = 120, P = 3;

struct Data {
  std::vector<double> x, y;
};

Data data(int n = N, int p = P, std::int64_t seed = 5) {
  bart::Rng rng(seed);
  Data d;
  for (int i = 0; i < n * p; i++) {
    d.x.push_back(rng.uniform());
  }
  for (int i = 0; i < n; i++) {
    const double f = std::sin(6 * d.x[i]) + 2 * d.x[n + i];
    d.y.push_back(f + 0.2 * rng.gaussian());
  }
  return d;
}

bart::ModelSpec spec(int num_trees = 10, int burn_in = 30, int samples = 40, int chains = 2) {
  bart::ModelSpec s;
  s.settings.num_trees = num_trees;
  s.settings.num_burn_in = burn_in;
  s.num_chains = chains;
  s.num_samples = samples;
  s.has_seed = true;
  s.seed = 11;
  return s;
}

bart::soft::SoftModelResult build(const Data& d, const bart::ModelSpec& s, const SoftSettings& soft, int threads = 1) {
  const int n = static_cast<int>(d.y.size());
  return bart::soft::build_soft_model(s, soft, d.x.data(), n, static_cast<int>(d.x.size()) / n, d.y, true, threads, nullptr);
}

double logistic(double z) { return 1 / (1 + std::exp(-z)); }

// the weight of the leaf at position `at` and those below it, one record at a time, by recursion
void leaf_weights(const SoftForest& f, int start, int at, double bandwidth, const std::vector<double>& u, double weight, std::vector<double>& out) {
  const int j = f.split_attribute[start + at];
  if (j < 0) {
    out.push_back(weight * f.value[start + at]);
    return;
  }
  const double left = logistic((f.value[start + at] - u[j]) / bandwidth);
  leaf_weights(f, start, f.left_child[start + at], bandwidth, u, weight * left, out);
  leaf_weights(f, start, f.left_child[start + at] + 1, bandwidth, u, weight * (1 - left), out);
}

}  // namespace

TEST_CASE("the marginal likelihood and the draws of the leaves are those of the dense normal distributions") {
  bart::Rng rng(3);
  const int n = 25, leaves = 4;
  Eigen::MatrixXd w(n, leaves);
  Eigen::VectorXd r(n);
  for (int i = 0; i < n; i++) {
    double total = 0;
    for (int l = 0; l < leaves; l++) {
      w(i, l) = rng.uniform();
      total += w(i, l);
    }
    w.row(i) /= total;
    r(i) = rng.gaussian();
  }
  const double sigsq = 0.7, sigsq_mu = 0.3;
  const auto dense = [&](const Eigen::MatrixXd& weights) {  // log N(r; 0, sigsq I + sigsq_mu W W')
    const Eigen::MatrixXd v = sigsq * Eigen::MatrixXd::Identity(n, n) + sigsq_mu * weights * weights.transpose();
    return -0.5 * (std::log(v.fullPivLu().determinant()) + r.dot(v.fullPivLu().solve(r)));
  };
  const auto ours = [&](const Eigen::MatrixXd& weights) {
    const Eigen::MatrixXd gram = weights.transpose() * weights;
    const Eigen::VectorXd cross = weights.transpose() * r;
    bart::soft::LeafPosterior p;
    p.factor(gram.data(), static_cast<int>(gram.rows()), cross.data(), static_cast<int>(gram.rows()), sigsq, sigsq_mu);
    return p.ln_marginal();
  };
  Eigen::MatrixXd merged = w.leftCols(leaves - 1);
  merged.col(1) += w.col(leaves - 1);
  const Eigen::MatrixXd one = Eigen::MatrixXd::Ones(n, 1);
  const double constant = dense(one) - ours(one);  // what does not depend on the tree
  CHECK(dense(w) - ours(w) == Catch::Approx(constant).epsilon(1e-10));
  CHECK(dense(merged) - ours(merged) == Catch::Approx(constant).epsilon(1e-10));

  const Eigen::MatrixXd covariance = (w.transpose() * w / sigsq + Eigen::MatrixXd::Identity(leaves, leaves) / sigsq_mu).inverse();
  const Eigen::VectorXd mean = covariance * (w.transpose() * r) / sigsq;
  const Eigen::MatrixXd gram = w.transpose() * w;
  const Eigen::VectorXd cross = w.transpose() * r;
  bart::soft::LeafPosterior p;
  p.factor(gram.data(), leaves, cross.data(), leaves, sigsq, sigsq_mu);
  const int draws = 200000;
  Eigen::VectorXd sum = Eigen::VectorXd::Zero(leaves), mu(leaves);
  Eigen::MatrixXd squares = Eigen::MatrixXd::Zero(leaves, leaves);
  for (int d = 0; d < draws; d++) {
    p.draw(rng, mu.data());
    sum += mu;
    squares += (mu - mean) * (mu - mean).transpose();
  }
  squares /= draws;
  for (int a = 0; a < leaves; a++) {
    CHECK(std::fabs(sum(a) / draws - mean(a)) < 5 * std::sqrt(covariance(a, a) / draws));
    for (int b = 0; b < leaves; b++) {
      const double se = std::sqrt((covariance(a, a) * covariance(b, b) + covariance(a, b) * covariance(a, b)) / draws);
      CHECK(std::fabs(squares(a, b) - covariance(a, b)) < 5 * se);
    }
  }
}

TEST_CASE("what the chain keeps up to date is what a new calculation gives") {
  const Data d = data();
  bart::ModelSpec s = spec(5, 0, 1, 1);
  s.settings.sample_k = true;
  s.settings.sparse = true;
  const SoftSettings soft;
  const bart::soft::UnitScale unit(d.x.data(), N, P, true);
  auto u = std::make_shared<std::vector<double>>();
  for (int j = 0; j < P; j++) {
    for (int i = 0; i < N; i++) {
      u->push_back(unit.at(j, d.x[j * N + i]));
    }
  }
  const auto y = std::make_shared<const bart::Response>(d.y, s.settings);
  const int iterations = 3000;
  bart::soft::SoftChain chain(u, {0, 1, 2}, y, N, P, s.settings, soft, iterations, 0, false, bart::Rng(9));
  double worst_weights = 0, worst_gram = 0, worst_residual = 0;
  int most_leaves = 0;
  bool more = true;
  while (more) {
    more = chain.advance();
    std::vector<double> residuals = y->y_trans;
    for (const bart::soft::SoftTree& tree : chain.trees()) {
      const int leaves = tree.num_leaves();
      most_leaves = std::max(most_leaves, leaves);
      REQUIRE(tree.weights.size() == static_cast<std::size_t>(leaves) * N);
      REQUIRE(tree.gram.size() == static_cast<std::size_t>(leaves) * leaves);
      std::vector<double> weights(tree.weights.size());
      for (int l = 0; l < leaves; l++) {
        const int leaf = tree.leaf_at[l];
        REQUIRE(tree.nodes[leaf].is_leaf());
        REQUIRE(tree.nodes[leaf].slot == l);
        for (int i = 0; i < N; i++) {
          double w = 1;
          int depth = 0;
          for (int at = leaf; tree.nodes[at].parent >= 0; at = tree.nodes[at].parent, depth++) {
            const bart::soft::SoftNode& above = tree.nodes[tree.nodes[at].parent];
            const double left = logistic((above.cut - (*u)[above.split_attribute * N + i]) / tree.bandwidth);
            w *= above.left == at ? left : 1 - left;
          }
          REQUIRE(tree.nodes[leaf].depth == depth);
          weights[l * N + i] = w;
          worst_weights = std::max(worst_weights, std::fabs(w - tree.weights[l * N + i]));
          residuals[i] -= w * tree.mu[l];
        }
      }
      for (int a = 0; a < leaves; a++) {
        for (int b = 0; b < leaves; b++) {
          double g = 0;
          for (int i = 0; i < N; i++) {
            g += weights[a * N + i] * weights[b * N + i];
          }
          worst_gram = std::max(worst_gram, std::fabs(g - tree.gram[a + b * leaves]));
        }
      }
    }
    for (int i = 0; i < N; i++) {
      worst_residual = std::max(worst_residual, std::fabs(residuals[i] - chain.residuals()[i]));
    }
  }
  CHECK(chain.iteration() == iterations);
  CHECK(most_leaves >= 5);
  CHECK(worst_weights < 1e-10);
  CHECK(worst_gram < 1e-9);
  CHECK(worst_residual < 1e-9);
}

TEST_CASE("predictions are the sums over all leaves, at any number of threads, and agree with the fit in the sample") {
  const Data d = data(600);
  const bart::soft::SoftModelResult r = build(d, spec(), SoftSettings());
  const int n = 600, samples = 40;
  std::vector<double> draws(n * samples), again(n * samples), mean(n);
  bart::soft::predict_soft(r.forest, r.scale, d.x.data(), n, 1, draws.data(), mean.data());
  bart::soft::predict_soft(r.forest, r.scale, d.x.data(), n, 4, again.data(), nullptr);
  CHECK(draws == again);
  for (int i = 0; i < n; i += 7) {
    std::vector<double> u;
    for (int j = 0; j < P; j++) {
      u.push_back(r.forest.unit.at(j, d.x[j * n + i]));
    }
    for (int g = 0; g < samples; g += 13) {
      double f = 0;
      for (int m = 0; m < 10; m++) {
        const int k = g * 10 + m;
        std::vector<double> parts;
        leaf_weights(r.forest, r.forest.tree_start[k], 0, r.forest.bandwidth[k], u, 1, parts);
        f += std::accumulate(parts.begin(), parts.end(), 0.0);
      }
      CHECK(draws[g * n + i] == Catch::Approx(r.scale.to_response(f)).epsilon(1e-10));
    }
  }
  for (int i = 0; i < n; i++) {
    CHECK(mean[i] == Catch::Approx(r.in_sample_mean[i]).epsilon(1e-10));
  }
}

TEST_CASE("the same seed gives the same soft model at any number of threads") {
  const Data d = data();
  bart::ModelSpec s = spec(10, 30, 40, 4);
  s.settings.sparse = true;
  const auto a = build(d, s, SoftSettings(), 1), b = build(d, s, SoftSettings(), 4);
  CHECK(a.forest.value == b.forest.value);
  CHECK(a.forest.bandwidth == b.forest.bandwidth);
  CHECK(a.sigsqs == b.sigsqs);
  CHECK(a.in_sample_mean == b.in_sample_mean);
  CHECK(a.split_probs == b.split_probs);
}

TEST_CASE("with a tiny bandwidth a soft tree is an ordinary one") {
  const Data d = data();
  SoftSettings soft;
  soft.bandwidth_mean = 1e-9;
  soft.sample_bandwidth = false;
  const auto r = build(d, spec(), soft);
  // the forest as ordinary trees on the unit scale, evaluated by the ordinary code
  std::vector<unsigned char> missing(r.forest.value.size(), 0);
  const bart::ForestView view{r.forest.num_samples(), 10, P, r.forest.tree_start.data(), r.forest.split_attribute.data(), r.forest.value.data(),
                              r.forest.left_child.data(), missing.data()};
  view.validate(r.forest.value.size(), r.forest.tree_start.size());
  std::vector<double> u;
  for (int j = 0; j < P; j++) {
    for (int i = 0; i < N; i++) {
      u.push_back(r.forest.unit.at(j, d.x[j * N + i]));
    }
  }
  std::vector<double> soft_draws(N * 40), hard_draws(N * 40);
  bart::soft::predict_soft(r.forest, r.scale, d.x.data(), N, 1, soft_draws.data(), nullptr);
  bart::predict(view, r.scale, u.data(), N, 1, hard_draws.data(), nullptr);
  double worst = 0;
  for (std::size_t i = 0; i < soft_draws.size(); i++) {
    worst = std::max(worst, std::fabs(soft_draws[i] - hard_draws[i]));
  }
  CHECK(worst < 1e-10);
}

TEST_CASE("the unit scale increases from 0 to 1 and handles ties and constants") {
  std::vector<double> x;
  for (int i = 0; i < 100; i++) x.push_back(i < 60 ? 0 : i);       // a heavy tie at the lower end
  for (int i = 0; i < 100; i++) x.push_back(i % 2);                // binary
  for (int i = 0; i < 100; i++) x.push_back(3);                    // constant
  for (int i = 0; i < 100; i++) x.push_back(std::exp(0.1 * i));    // skewed
  for (const bool quantiles : {true, false}) {
    const bart::soft::UnitScale unit(x.data(), 100, 4, quantiles);
    CHECK(unit.knots[2].empty());
    for (const int j : {0, 1, 3}) {
      REQUIRE(std::is_sorted(unit.levels[j].begin(), unit.levels[j].end()));
      CHECK(unit.at(j, unit.knots[j].front()) == 0);
      CHECK(unit.at(j, unit.knots[j].back()) == 1);
      CHECK(unit.at(j, -1e9) == 0);
      CHECK(unit.at(j, 1e9) == 1);
      double last = 0;
      for (int i = 0; i < 100; i++) {
        const double v = unit.at(j, unit.knots[j].front() + i / 100.0 * (unit.knots[j].back() - unit.knots[j].front()));
        CHECK(v >= last);
        last = v;
      }
    }
    CHECK(unit.at(1, 0.5) == Catch::Approx(0.5));
  }
}

TEST_CASE("what soft trees do not support stops with an error") {
  const Data d = data();
  const auto fails = [&](auto change) {
    bart::ModelSpec s = spec();
    change(s.settings);
    CHECK_THROWS_AS(build(d, s, SoftSettings()), std::invalid_argument);
  };
  fails([](bart::Settings& s) { s.classification = true; });
  fails([](bart::Settings& s) { s.interaction_groups = {{0, 1}}; });
  fails([](bart::Settings& s) { s.change_any_node = true; });
  fails([](bart::Settings& s) { s.dispersed_starts = true; });
  fails([](bart::Settings& s) { s.num_warm_start = 1; });
  fails([](bart::Settings& s) { s.num_cuts = 10; });
  fails([](bart::Settings& s) { s.keep_leaf_y_avg = true; });
  Data missing = d;
  missing.x[4] = bart::NaN;
  CHECK_THROWS_AS(build(missing, spec(), SoftSettings()), std::invalid_argument);
  auto r = build(d, spec(), SoftSettings());
  std::vector<double> mean(N);
  CHECK_THROWS_AS(bart::soft::predict_soft(r.forest, r.scale, missing.x.data(), N, 1, nullptr, mean.data()), std::invalid_argument);
  r.forest.left_child[0] = 1000000;
  r.forest.split_attribute[0] = 0;
  CHECK_THROWS_AS(r.forest.validate(), std::invalid_argument);
}
