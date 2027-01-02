#include "bart_core.h"

#include "bart_augment.h"
#include "bart_model_file.h"
#include "bart_math.h"
#include "bart_model.h"
#include "chain_inspector.h"

#include "catch_amalgamated.hpp"

#include <algorithm>

// The additions to the sampler of 2.3.0 (bart_augment.h)

namespace {

struct Data {
  int n, p;
  std::vector<double> x, y, linear;
  std::vector<int> group, level;
  std::vector<double> upper, treatment;
};

// y = 2 x_0 + sin(3 x_1) + group effect + treatment effect + noise whose sd grows with x_2
Data data(int n, std::uint32_t seed) {
  bart::Rng rng(seed);
  Data d{n, 3, std::vector<double>(static_cast<std::size_t>(n) * 3), std::vector<double>(n), std::vector<double>(n), std::vector<int>(n),
         std::vector<int>(n), std::vector<double>(n), std::vector<double>(n)};
  for (double& v : d.x) {
    v = rng.uniform();
  }
  const double effects[] = {-1, 0.5, 1.5, 0};
  for (int i = 0; i < n; i++) {
    d.group[i] = static_cast<int>(rng.uniform() * 4);
    d.treatment[i] = rng.uniform() < 0.5 ? 1 : 0;
    d.linear[i] = d.x[i] - 0.5;
    d.y[i] = 2 * d.x[i] + std::sin(3 * d.x[n + i]) + effects[d.group[i]] + d.treatment[i] * (1 + d.x[n + i]) +
             (0.2 + d.x[2 * n + i]) * rng.gaussian();
    d.upper[i] = rng.uniform() < 0.3 ? bart::INF : d.y[i];
    d.level[i] = d.y[i] < 0.5 ? 0 : d.y[i] < 1.5 ? 1 : d.y[i] < 2.5 ? 2 : 3;
  }
  return d;
}

}  // namespace

TEST_CASE("the probabilities of the cloglog link") {
  CHECK(std::fabs(bart::expm1_negative(1e-8) - std::expm1(-1e-8)) < 1e-22);
  CHECK(std::fabs(bart::expm1_negative(2) - std::expm1(-2)) < 1e-15);
  // P(exp(c_l) < T <= exp(c_u)) for T ~ Exp(exp(eta)) against the closed form
  const double c_l = -0.3, c_u = 0.8, eta = 0.4;
  const double expected = std::exp(-std::exp(c_l + eta)) - std::exp(-std::exp(c_u + eta));
  CHECK(std::fabs(bart::ln_cloglog_mass(c_l, c_u, eta) - std::log(expected)) < 1e-13);
  CHECK(bart::ln_cloglog_mass(-bart::INF, bart::INF, 1.0) == 0);
  CHECK(std::fabs(bart::ln_cloglog_mass(0, bart::INF, 0.5) + std::exp(0.5)) < 1e-14);
  CHECK(std::isfinite(bart::ln_cloglog_mass(0, 1e-9, -3)));
}

TEST_CASE("truncated normal draws stay within their bounds and have the right mean") {
  bart::Rng rng(3);
  const double bounds[][2] = {{-bart::INF, 0}, {1, bart::INF}, {-1, 1}, {2, 2.5}, {-3, -2.9}, {8, 9}, {-bart::INF, -12}, {0.4, 0.6}, {30, 31}};
  for (const auto& b : bounds) {
    double sum = 0;
    const int m = 20000;
    for (int k = 0; k < m; k++) {
      const double x = bart::truncated_standard_normal(rng, b[0], b[1]);
      REQUIRE(x >= b[0]);
      REQUIRE(x <= b[1]);
      sum += x;
    }
    // the mean of the truncated normal: (phi(a) - phi(b)) / (Phi(b) - Phi(a))
    const auto phi = [](double v) { return std::isinf(v) ? 0.0 : std::exp(-v * v / 2) / std::sqrt(2 * 3.14159265358979323846); };
    const double mass = std::exp(bart::ln_normal_mass(b[0], b[1]));
    const double mean = mass > 1e-300 ? (phi(b[0]) - phi(b[1])) / mass : NAN;
    INFO("bounds " << b[0] << " " << b[1]);
    if (std::isfinite(mean)) {
      CHECK(std::fabs(sum / m - mean) < 0.02 * (1 + std::fabs(mean)));
    }
  }
  CHECK(std::fabs(bart::ln_normal_mass(10, 11) - std::log(7.6198530241605e-24 - 1.9106595744986e-28)) < 1e-6);
  CHECK(bart::ln_normal_mass(-bart::INF, bart::INF) == 0);
}

TEST_CASE("the state of a chain with additions is right after every iteration") {
  for (int mode = 0; mode < 10; mode++) {
    const Data d = data(80, 10 + mode);
    bart::Settings s;
    s.num_trees = 6;
    s.num_burn_in = 20;
    s.alpha = 0.99;
    s.beta = 0.5;
    s.sample_k = mode == 1;
    s.sparse = mode == 2;
    s.change_any_node = mode % 2 == 0;
    auto a = std::make_shared<bart::Augmentation>();
    std::vector<double> y = d.y;
    if (mode == 0 || mode == 1 || mode == 7) {  // linear part, random intercepts
      a->num_linear = 1;
      a->linear_x = d.linear;
      a->num_groups = 4;
      a->group = d.group;
    }
    if (mode == 7 || mode == 8 || mode == 9) {  // classification with a linear part; ordinal (probit, cloglog)
      s.classification = true;
      for (int i = 0; i < d.n; i++) {
        y[i] = d.y[i] > 1 ? 1 : 0;
      }
    }
    if (mode == 8 || mode == 9) {
      a->num_levels = 4;
      a->level = d.level;
    }
    if (mode == 9) {  // the cloglog link: gamma rate leaves
      a->ordinal_link = 1;
      s.log_rate_leaves = true;
      s.variance_leaf_shape = 2;
      s.variance_leaf_rate = 1.5;
    }
    if (mode == 2) {
      a->upper = d.upper;
    }
    if (mode == 3 || mode == 4) {  // heteroskedastic, with censoring
      a->variance_trees = 5;
      if (mode == 4) {
        a->upper = d.upper;
      }
    }
    if (mode == 5) {
      a->treatment = d.treatment;
      a->num_linear = 1;
      a->linear_x = d.linear;
    }
    if (mode == 6) {
      a->weights.resize(d.n);
      for (int i = 0; i < d.n; i++) {
        a->weights[i] = i % 7 == 0 ? 0 : 0.5 + d.x[i];
      }
      a->fixed_sigsq = 0.01;
    }
    INFO("mode " << mode);
    auto response = std::make_shared<const bart::Response>(y, s);
    auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
    bart::Chain chain(x, response, s, 120, 100, bart::Rng(mode));
    chain.set_extension(bart::make_extension(a, s, x, response, 120, 100, bart::Rng(mode, 5)));
    while (chain.iterate()) {
      INFO("iteration " << chain.iteration());
      REQUIRE(bart::ChainInspector::check(chain) == "");
      if (bart::Chain* second = chain.extension()->second_chain()) {
        REQUIRE(bart::ChainInspector::check(*second) == "");
        REQUIRE(second->iteration() == chain.iteration());
      }
    }
    CHECK(chain.extension()->kept_draws().size() == static_cast<std::size_t>(100 * a->draws_per_sample()));
    if (a->has_second_forest()) {
      CHECK(chain.extension()->second_forest()->tree_start.size() == static_cast<std::size_t>(100 * chain.extension()->second_chain()->settings().num_trees + 1));
    }
    for (double v : chain.extension()->kept_draws()) {
      REQUIRE(std::isfinite(v));
    }
  }
}

// Fixed weights of the records together with a sigma^2 that is drawn (Chain::sample_sigsq)
namespace {

struct WeightedDraws {
  std::vector<double> sigsqs, additions;
};

// parts: 1, a linear part; 2, random intercepts; 4, censoring
WeightedDraws weighted_draws(const Data& d, const std::vector<double>& y, const std::vector<double>& weights, double prior_variance, int parts) {
  bart::Settings s;
  s.num_trees = 5;
  s.num_burn_in = 50;
  s.sample_var_y = prior_variance;
  auto a = std::make_shared<bart::Augmentation>();
  a->weights = weights;
  if (parts & 1) {
    a->num_linear = 1;
    a->linear_x = d.linear;
  }
  if (parts & 2) {
    a->num_groups = 4;
    a->group = d.group;
    a->group_scale_sq = 0.05;  // the default follows the prior variance
  }
  if (parts & 4) {
    a->upper = d.upper;
    for (int i = 0; i < d.n; i++) {
      a->upper[i] = std::max(a->upper[i], y[i]);
    }
  }
  const auto response = std::make_shared<const bart::Response>(y, s);
  const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
  bart::Chain chain(x, response, s, 250, 200, bart::Rng(3));
  if (a->any()) {
    chain.set_extension(bart::make_extension(a, s, x, response, 250, 200, bart::Rng(3, 5)));
  }
  while (chain.iterate()) {
    REQUIRE(bart::ChainInspector::check(chain) == "");
  }
  WeightedDraws out;
  out.sigsqs = chain.sigsqs();
  if (chain.extension() != nullptr) {
    out.additions = chain.extension()->kept_draws();
  }
  return out;
}

}  // namespace

TEST_CASE("sigma^2 with fixed weights: the unit of the weights, weights of 1 and of 0") {
  const Data d = data(60, 21);
  std::vector<double> w(d.n), four_times(d.n);
  for (int i = 0; i < d.n; i++) {
    w[i] = i % 7 == 0 ? 0 : 0.5 + d.x[i];
    four_times[i] = 4 * w[i];
  }
  const int highest = static_cast<int>(std::max_element(d.y.begin(), d.y.end()) - d.y.begin());
  const int lowest = static_cast<int>(std::min_element(d.y.begin(), d.y.end()) - d.y.begin());
  std::vector<double> changed = d.y;  // other responses of the records of weight 0, in the same range
  for (int i = 0; i < d.n; i += 7) {
    if (i != highest && i != lowest) {
      changed[i] = 0.5 * (d.y[highest] + d.y[lowest]);
    }
  }
  REQUIRE(changed != d.y);
  for (int parts = 0; parts < 8; parts++) {
    INFO("parts " << parts);
    const WeightedDraws draws = weighted_draws(d, d.y, w, 0.02, parts);
    for (double v : draws.sigsqs) {
      REQUIRE((v > 0 && std::isfinite(v)));
    }
    // only sigma^2 / w_i matters: with 4 times the weights, and that in the prior, sigma^2 is 4 times as large, to the bit as 4 is a power of 2
    const WeightedDraws other_unit = weighted_draws(d, d.y, four_times, 0.08, parts);
    std::vector<double> expected = draws.sigsqs;
    for (double& v : expected) {
      v *= 4;
    }
    CHECK(other_unit.sigsqs == expected);
    CHECK(other_unit.additions == draws.additions);
    // the response of a record of weight 0 matters to nothing
    if (!(parts & 4)) {
      const WeightedDraws other_response = weighted_draws(d, changed, w, 0.02, parts);
      CHECK(other_response.sigsqs == draws.sigsqs);
      CHECK(other_response.additions == draws.additions);
    }
  }
  // Weights of 1: the draws without weights, but for rounding, as the sums of the leaves add their records in another order
  const WeightedDraws none = weighted_draws(d, d.y, {}, 0.02, 0), ones = weighted_draws(d, d.y, std::vector<double>(d.n, 1.0), 0.02, 0);
  REQUIRE(none.sigsqs.size() == ones.sigsqs.size());
  double worst = 0;
  for (std::size_t i = 0; i < none.sigsqs.size(); i++) {
    worst = std::max(worst, std::fabs(ones.sigsqs[i] / none.sigsqs[i] - 1));
  }
  CHECK(worst < 1e-9);
}

TEST_CASE("the draws of sigma^2 with fixed weights follow their exact posterior") {
  // One tree that cannot split (constant predictor), so that given sigma^2 the response is normal with the covariance diag(sigma^2 / w) + v 1 1' + V x x' over the
  // records of positive weight, V the prior variance of the slope of a linear part. The posterior of log(sigma^2) is computed on a grid.
  const std::vector<double> y = {-1.0, 0.4, 0.2, 1.5, -0.6, -0.3, 0.9}, w = {1, 6, 0.2, 0, 4, 1, 0.5}, linear = {0.3, -0.1, 0.5, -0.4, 0.2, -0.5, 0.1};
  const int n = static_cast<int>(y.size());
  for (const bool with_linear : {false, true}) {
    INFO("linear part " << with_linear);
    bart::Settings s;
    s.num_trees = 1;
    s.num_burn_in = 100;
    s.sample_var_y = 0.05;
    auto a = std::make_shared<bart::Augmentation>();
    a->weights = w;
    if (with_linear) {
      a->num_linear = 1;
      a->linear_x = linear;
      a->linear_prior_var = 0.5;
    }
    const auto response = std::make_shared<const bart::Response>(y, s);
    const double leaf_sd = 0.5 / s.k, rate = 0.5 * s.chisq_quantile * s.sample_var_y;
    std::vector<double> ln_sigsq, cumulative;
    double largest = -bart::INF;
    for (double l = -10; l < 6; l += 0.002) {
      const double sigsq = std::exp(l);
      // Two updates of rank one of the diagonal matrix (Sherman and Morrison): the determinant and the quadratic form
      std::vector<std::vector<double>> columns = {std::vector<double>(n, leaf_sd)};
      if (with_linear) {
        columns.push_back(linear);
        for (double& v : columns.back()) {
          v *= std::sqrt(a->linear_prior_var);
        }
      }
      double g[2][2] = {{1, 0}, {0, 1}}, h[2] = {0, 0}, ln_density = -0.5 * s.nu * l - rate / sigsq;  // the prior of log(sigma^2)
      for (int i = 0; i < n; i++) {
        if (w[i] > 0) {
          const double p = w[i] / sigsq, r = response->y_trans[i];
          ln_density += 0.5 * std::log(p) - 0.5 * p * r * r;
          for (std::size_t j = 0; j < columns.size(); j++) {
            h[j] += p * columns[j][i] * r;
            for (std::size_t k = 0; k < columns.size(); k++) {
              g[j][k] += p * columns[j][i] * columns[k][i];
            }
          }
        }
      }
      const double determinant = g[0][0] * g[1][1] - g[0][1] * g[1][0];
      ln_density += -0.5 * std::log(determinant) + 0.5 * (g[1][1] * h[0] * h[0] - 2 * g[0][1] * h[0] * h[1] + g[0][0] * h[1] * h[1]) / determinant;
      ln_sigsq.push_back(l);
      cumulative.push_back(ln_density);
      largest = std::max(largest, ln_density);
    }
    double total = 0;
    for (double& c : cumulative) {
      total += std::exp(c - largest);
      c = total;
    }
#ifdef BART_TESTS_SANITIZED
    const int draws = 20000;
#else
    const int draws = 200000;
#endif
    const auto x = std::make_shared<const bart::Predictors>(std::vector<double>(n, 1.0), n, 1);
    bart::Chain chain(x, response, s, draws + 100, draws, bart::Rng(8));
    chain.set_extension(bart::make_extension(a, s, x, response, draws + 100, draws, bart::Rng(8, 5)));
    while (chain.iterate()) {
    }
    // the shares of the draws below the 10%, 30%, ..., 90% quantiles; the draws are nearly independent
    for (const double q : {0.1, 0.3, 0.5, 0.7, 0.9}) {
      const std::size_t at = std::lower_bound(cumulative.begin(), cumulative.end(), q * total) - cumulative.begin();
      const double quantile = std::exp(ln_sigsq[at]);
      const auto from = chain.sigsqs().end() - draws;
      const double share = static_cast<double>(std::count_if(from, chain.sigsqs().end(), [&](double v) { return v < quantile; })) / draws;
      INFO("quantile " << q << ", share " << share);
      CHECK(std::fabs(share - q) < 8 * std::sqrt(q * (1 - q) / draws) + 0.001);
    }
  }
}

TEST_CASE("the linear part finds the slope") {
  // the trees split on another predictor, so that they cannot take over the linear trend
  bart::Rng rng(4);
  const int n = 300;
  std::vector<double> x(2 * n), y(n), linear(n);
  for (int i = 0; i < n; i++) {
    linear[i] = rng.uniform() - 0.5;
    x[i] = rng.uniform();
    x[n + i] = rng.uniform();
    y[i] = 5 * linear[i] + std::sin(6 * x[i]) + 0.3 * rng.gaussian();
  }
  bart::ModelSpec spec;
  spec.settings.num_trees = 20;
  spec.settings.num_burn_in = 200;
  spec.num_samples = 400;
  spec.has_seed = true;
  spec.seed = 9;
  auto a = std::make_shared<bart::Augmentation>();
  a->num_linear = 1;
  a->linear_x = linear;
  a->linear_prior_var = 100;
  spec.augmentation = a;
  const bart::ModelResult r = bart::build_model(spec, std::make_shared<const bart::Predictors>(x, n, 2), y, false, 1, nullptr);
  REQUIRE(r.augmentation_draws.size() == 400);
  double mean = 0;
  for (double b : r.augmentation_draws) {
    mean += b / 400;
  }
  // on the transformed scale the slope is 5 / range(y)
  const double range = r.scale.y_max - r.scale.y_min;
  CHECK(std::fabs(mean * range - 5) < 0.3);
}

TEST_CASE("models with additions have the same bits for any number of threads") {
  const Data d = data(100, 2);
  for (int mode = 0; mode < 3; mode++) {
    bart::ModelSpec spec;
    spec.settings.num_trees = 10;
    spec.settings.num_burn_in = 20;
    spec.num_chains = 3;
    spec.num_samples = 60;
    spec.has_seed = true;
    spec.seed = 17;
    auto a = std::make_shared<bart::Augmentation>();
    a->num_linear = 1;
    a->linear_x = d.linear;
    if (mode == 1) {
      a->variance_trees = 4;
    }
    if (mode == 2) {
      a->treatment = d.treatment;
    }
    spec.augmentation = a;
    const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
    const bart::ModelResult one = bart::build_model(spec, x, d.y, false, 1, nullptr), three = bart::build_model(spec, x, d.y, false, 3, nullptr);
    CHECK(one.forest.value == three.forest.value);
    CHECK(one.augmentation_draws == three.augmentation_draws);
    CHECK(one.second_forest.value == three.second_forest.value);
    CHECK(one.sigsqs == three.sigsqs);
  }
}

// With weights of 0 the data say nothing, so the draws of tau are from its prior, whose quantiles are known
TEST_CASE("the prior of the standard deviation of the random intercepts") {
  const Data d = data(24, 41);
  const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
  const double pi = 3.14159265358979323846;
  for (const bool rescaling : {true, false}) {  // with and without the step that rescales tau and the intercepts
    for (const double scale_sq : {0.04, 9.0}) {
      bart::ModelSpec spec;
      spec.settings.num_trees = 1;
      spec.settings.num_burn_in = 200;
      spec.num_samples = 200000;
      spec.has_seed = true;
      spec.seed = 17;
      bart::Augmentation a;
      a.num_groups = 2;
      a.group.resize(d.n);
      for (int i = 0; i < d.n; i++) {
        a.group[i] = i % 2;
      }
      a.weights.assign(d.n, 0.0);
      a.fixed_sigsq = 1;
      a.group_scale_sq = scale_sq;
      a.group_rescaling = rescaling;
      const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, d.x.data(), 1, nullptr);
      const std::vector<double> tau_sq = bart::linear_part_draws(m.fit).tau_sq;
      const double range = m.fit.scale.y_max - m.fit.scale.y_min;
      REQUIRE(tau_sq.size() == 200000);
      for (const double p : {0.1, 0.25, 0.5, 0.75, 0.9}) {
        const double tan_half = std::tan(pi * p / 2), at = scale_sq * tan_half * tan_half;  // P(tau <= A tan(pi p / 2)) = p
        int below = 0;
        for (double t : tau_sq) {
          below += t / (range * range) <= at;
        }
        INFO("rescaling " << rescaling << " A^2 " << scale_sq << " p " << p << " share " << below / 200000.0);
        CHECK(std::fabs(below / 200000.0 - p) < 0.015);
      }
    }
  }
}

// The step that rescales tau and the intercepts must leave the posterior as it is, with everything else that a model with random intercepts can have
TEST_CASE("rescaling the random intercepts does not change the posterior of their standard deviation") {
  const char* const names[] = {"weights, linear part", "censored", "variance forest", "treatment forest", "two classes, linear part", "ordinal", "quantile"};
  for (int mode = 0; mode < 7; mode++) {
    const Data d = data(48, 60 + mode);
    const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
    std::vector<double> y = d.y;
    bart::ModelSpec spec;
    spec.settings.num_trees = 3;
    spec.settings.num_burn_in = 1000;
    spec.num_samples = 60000;
    spec.has_seed = true;
    spec.seed = 5;
    bart::Augmentation a;
    a.num_groups = 4;
    a.group = d.group;
    if (mode == 0 || mode == 4) {
      a.num_linear = 1;
      a.linear_x = d.linear;
    }
    if (mode == 0) {
      a.weights.resize(d.n);
      for (int i = 0; i < d.n; i++) {
        a.weights[i] = i % 7 == 0 ? 0 : 0.5 + d.x[i];
      }
      a.fixed_sigsq = 0.02;  // the draw of sigma^2 does not know the weights
    } else if (mode == 1) {
      a.upper = d.upper;
    } else if (mode == 2) {
      a.variance_trees = 3;
    } else if (mode == 3) {
      a.treatment = d.treatment;
    } else if (mode == 4 || mode == 5) {
      spec.settings.classification = true;
      for (int i = 0; i < d.n; i++) {
        y[i] = mode == 4 ? d.y[i] > 1 : d.level[i] > 0;
      }
      if (mode == 5) {
        a.num_levels = 4;
        a.level = d.level;
      }
    } else if (mode == 6) {
      a.quantile = 0.25;
    }
    std::vector<double> tau_sq[2];
    for (const int rescaling : {0, 1}) {
      a.group_rescaling = rescaling == 1;
      tau_sq[rescaling] = bart::linear_part_draws(bart::build_augmented_model(spec, a, x, y, d.x.data(), 1, nullptr).fit).tau_sq;
    }
    CHECK(tau_sq[0] != tau_sq[1]);
    std::vector<double> sorted = tau_sq[0];
    std::sort(sorted.begin(), sorted.end());
    for (const double p : {0.1, 0.5, 0.9}) {
      const double at = sorted[static_cast<std::size_t>(p * sorted.size())];
      // the shares of the draws below, with their standard errors from 30 batches of successive draws
      double share[2], variance = 0;
      const int batches = 30, size = 60000 / batches;
      for (const int rescaling : {0, 1}) {
        double sum = 0, squares = 0;
        for (int b = 0; b < batches; b++) {
          const auto from = tau_sq[rescaling].begin() + b * size;
          const double v = std::count_if(from, from + size, [&](double t) { return t <= at; }) / static_cast<double>(size);
          sum += v;
          squares += v * v;
        }
        share[rescaling] = sum / batches;
        variance += (squares / batches - share[rescaling] * share[rescaling]) / (batches - 1);
      }
      INFO(names[mode] << ", p " << p << " shares " << share[0] << " " << share[1] << " standard error " << std::sqrt(variance));
      CHECK(std::sqrt(variance) < 0.03);
      CHECK(std::fabs(share[1] - share[0]) < 4 * std::sqrt(variance));
    }
  }
}

TEST_CASE("additions that do not fit the data are errors") {
  bart::Settings s;
  const auto fails = [&](const std::function<void(bart::Augmentation&)>& set) {
    bart::Augmentation a;
    set(a);
    return [a, &s] { a.check(4, s); };
  };
  CHECK_THROWS(fails([](bart::Augmentation& a) { a.num_linear = 1; a.linear_x = {1, 2, 3}; })());
  CHECK_THROWS(fails([](bart::Augmentation& a) { a.num_linear = 1; a.linear_x = {1, 2, 3, bart::NaN}; })());
  CHECK_THROWS(fails([](bart::Augmentation& a) { a.num_groups = 2; a.group = {0, 1, 2, 0}; })());
  CHECK_THROWS(fails([](bart::Augmentation& a) { a.num_levels = 3; a.level = {0, 1, 2, 0}; })());  // needs classification
  CHECK_THROWS(fails([](bart::Augmentation& a) { a.variance_trees = 3; a.treatment = {0, 1, 0, 1}; })());
  CHECK_THROWS(fails([](bart::Augmentation& a) { a.upper = {1, 2}; })());
  CHECK_NOTHROW(fails([](bart::Augmentation& a) { a.num_groups = 2; a.group = {0, 1, 1, 0}; })());
  CHECK_FALSE(bart::Augmentation().any());
}

TEST_CASE("the entry points after the fit: posterior, intervals, linear part, cutpoints, treatment effects") {
  const Data d = data(150, 31);
  bart::ModelSpec spec;
  spec.settings.num_trees = 10;
  spec.settings.num_burn_in = 50;
  spec.num_samples = 100;
  spec.has_seed = true;
  spec.seed = 3;
  const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
  std::vector<double> raw_linear(d.n);
  for (int i = 0; i < d.n; i++) {
    raw_linear[i] = 10 * d.x[i] + 4;  // in other units than the standardized ones the engine samples with
  }
  SECTION("regression with a linear part and groups") {
    bart::Augmentation a;
    a.num_linear = 1;
    a.linear_x = raw_linear;
    a.num_groups = 4;
    a.group = d.group;
    // the trees get the other predictors, as build_bart_machine gives them
    const std::vector<double> others(d.x.begin() + d.n, d.x.end());
    const bart::AugmentedModel m = bart::build_augmented_model(spec, a, std::make_shared<const bart::Predictors>(others, d.n, 2), d.y, others.data(), 1, nullptr);
    REQUIRE(m.fit.linear_scale.size() == 1);
    CHECK(std::fabs(m.fit.linear_center[0] - 9) < 0.6);
    std::vector<int> groups = d.group;
    groups[0] = -1;  // a new group
    const bart::ForestView view = m.result.view(spec, 2);
    const bart::AugmentedPosterior p = bart::augmented_posterior(view, nullptr, m.fit, others.data(), d.n, raw_linear.data(), groups.data(), false, 2);
    REQUIRE(p.draws.size() == static_cast<std::size_t>(d.n) * 100);
    // the in-sample means are the posterior means at the training rows
    for (int i = 1; i < d.n; i++) {
      REQUIRE(std::fabs(p.mean[i] - m.result.in_sample_mean[i]) < 1e-9);
    }
    // the slope per unit of the raw covariate: 2 per unit of x, so 0.2
    const bart::LinearPartDraws l = bart::linear_part_draws(m.fit);
    double beta = 0;
    for (double b : l.beta) {
      beta += b / 100;
    }
    CHECK(std::fabs(beta - 0.2) < 0.08);
    CHECK(l.intercepts.size() == 400);
    CHECK(l.tau_sq.size() == 100);
    // a new group has the extra variance tau^2
    CHECK(p.noise_variance[0] > p.noise_variance[1] - 1e-12);
    const std::vector<double> pi = bart::mixture_intervals(p.draws, p.noise_variance, d.n, 100, 0.9, 2);
    for (int i = 0; i < d.n; i++) {
      REQUIRE(pi[i] < p.mean[i]);
      REQUIRE(p.mean[i] < pi[d.n + i]);
    }
    CHECK_THROWS(bart::cutpoint_draws(m.fit));
  }
  SECTION("mixture intervals of one normal are its quantiles") {
    const std::vector<double> means(3, 1.0), variances(3, 4.0);
    const std::vector<double> pi = bart::mixture_intervals(means, variances, 1, 3, 0.95, 1);
    CHECK(std::fabs(pi[0] - (1 - 1.959963985 * 2)) < 1e-7);
    CHECK(std::fabs(pi[1] - (1 + 1.959963985 * 2)) < 1e-7);
  }
  SECTION("mixture intervals of very different normals are where the distribution function says") {
    std::vector<double> means, variances;
    for (int g = 0; g < 200; g++) {
      means.push_back(g % 10 == 0 ? 50.0 + g : 0.01 * g);
      variances.push_back(g % 3 == 0 ? 1e-4 : g % 3 == 1 ? 1.0 : 400.0);
    }
    for (double conf : {0.5, 0.95, 0.999}) {
      const std::vector<double> pi = bart::mixture_intervals(means, variances, 1, 200, conf, 1);
      for (int e = 0; e < 2; e++) {
        double cdf = 0;
        for (int g = 0; g < 200; g++) {
          cdf += bart::normal_cdf_unclamped((pi[e] - means[g]) / std::sqrt(variances[g])) / 200;
        }
        CHECK(std::fabs(cdf - (e == 0 ? 1 - conf : 1 + conf) / 2) < 1e-9);
      }
    }
  }
  SECTION("mixture intervals have the bits of the plain bisection that defines them") {
    bart::Rng rng(8);
    const int G = 203;  // not a multiple of the vectors' length
    for (const double spread : {0.1, 1.0, 20.0}) {
      std::vector<double> means, variances;
      double lo = bart::INF, hi = -bart::INF;
      for (int g = 0; g < G; g++) {
        means.push_back(3 + spread * rng.gaussian());
        const double sd = 0.05 + std::fabs(rng.gaussian());
        variances.push_back(sd * sd);
        lo = std::min(lo, means[g] - 10 * std::sqrt(variances[g]));
        hi = std::max(hi, means[g] + 10 * std::sqrt(variances[g]));
      }
      const std::vector<double> pi = bart::mixture_intervals(means, variances, 1, G, 0.95, 1);
      for (int e = 0; e < 2; e++) {
        const double p = e == 0 ? (1 - 0.95) / 2 : (1 + 0.95) / 2;
        double a = lo, b = hi;
        for (int iter = 0; iter < 80 && b - a > 1e-12 * (1 + std::fabs(a)); iter++) {
          const double mid = 0.5 * (a + b);
          double sum = 0;
          for (int g = 0; g < G; g++) {
            sum += bart::normal_cdf_unclamped((mid - means[g]) / std::sqrt(variances[g]));
          }
          (sum / G < p ? a : b) = mid;
        }
        CHECK(pi[e] == 0.5 * (a + b));
      }
    }
  }
  SECTION("ordinal with the cloglog link") {
    bart::Augmentation a;
    a.num_levels = 4;
    a.level = d.level;
    a.ordinal_link = 1;
    const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
    CHECK(m.fit.ordinal_link == 1);
    const std::vector<double> cuts = bart::cutpoint_draws(m.fit);
    for (int s = 0; s < 100; s++) {
      REQUIRE(cuts[s] == 0);
      REQUIRE(cuts[200 + s] > cuts[100 + s]);
    }
    const bart::AugmentedPosterior p = bart::augmented_posterior(m.result.view(spec, d.p), nullptr, m.fit, d.x.data(), d.n, nullptr, nullptr, true, 1);
    double agree = 0;
    for (int i = 0; i < d.n; i++) {
      double total = 0, best = -1;
      int most = 0;
      for (int l = 0; l < 4; l++) {
        const double q = p.class_probs[static_cast<std::size_t>(l) * d.n + i];
        total += q;
        if (q > best) {
          best = q;
          most = l;
        }
      }
      REQUIRE(std::fabs(total - 1) < 1e-12);
      agree += most == d.level[i] ? 1.0 / d.n : 0;
    }
    CHECK(agree > 0.4);  // better than the 0.25 of chance on these data
    // the latent mean grows with the level (it is -eta for the cloglog link)
    double low = 0, high = 0;
    int num_low = 0, num_high = 0;
    for (int i = 0; i < d.n; i++) {
      if (d.level[i] == 0) {
        low += p.mean[i];
        num_low++;
      } else if (d.level[i] == 3) {
        high += p.mean[i];
        num_high++;
      }
    }
    CHECK(high / num_high > low / num_low);
    // the model file keeps the link
    bart::StoredModel stored;
    bart::store_augmented_fit(m.fit, stored);
    CHECK(stored.numbers.at("ordinal_link") == std::vector<double>{1});
  }
  SECTION("ordinal") {
    bart::Augmentation a;
    a.num_levels = 4;
    a.level = d.level;
    const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
    CHECK(m.fit.scale.classification);
    const std::vector<double> cuts = bart::cutpoint_draws(m.fit);
    REQUIRE(cuts.size() == 300);
    for (int s = 0; s < 100; s++) {
      REQUIRE(cuts[s] == 0);
      REQUIRE(cuts[100 + s] > 0);
      REQUIRE(cuts[200 + s] > cuts[100 + s]);
    }
    const bart::AugmentedPosterior p = bart::augmented_posterior(m.result.view(spec, d.p), nullptr, m.fit, d.x.data(), d.n, nullptr, nullptr, true, 1);
    for (int i = 0; i < d.n; i++) {
      double total = 0;
      for (int l = 0; l < 4; l++) {
        total += p.class_probs[static_cast<std::size_t>(l) * d.n + i];
      }
      REQUIRE(std::fabs(total - 1) < 1e-12);
    }
    REQUIRE(p.class_draws.size() == static_cast<std::size_t>(d.n) * 100 * 4);
  }
  SECTION("heteroskedastic: the noise follows x_2") {
    bart::Augmentation a;
    a.variance_trees = 10;
    spec.num_samples = 200;
    spec.settings.num_burn_in = 200;
    const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, d.x.data(), 1, nullptr);
    const bart::ForestArrays& f = m.result.second_forest;
    const bart::ForestView second = {200, 10, d.p, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
    std::vector<double> rows = {0.5, 0.5, 0.5, 0.5, 0.05, 0.95};  // two rows, x_2 low and high
    const bart::AugmentedPosterior p = bart::augmented_posterior(m.result.view(spec, d.p), &second, m.fit, rows.data(), 2, nullptr, nullptr, false, 1);
    CHECK(p.noise_sd_mean[1] > p.noise_sd_mean[0]);
    // what the summary says of the noise: its range over the training rows, as the posterior there has it
    std::vector<double> sd = bart::augmented_posterior(m.result.view(spec, d.p), &second, m.fit, d.x.data(), d.n, nullptr, nullptr, false, 2).noise_sd_mean;
    std::sort(sd.begin(), sd.end());
    CHECK(m.noise_sd.num_rows == 150);
    CHECK(m.noise_sd.min == sd.front());
    CHECK(m.noise_sd.median == (sd[74] + sd[75]) / 2);
    CHECK(m.noise_sd.max == sd.back());
    CHECK(bart::noise_range({3, 1, 2}).median == 2);
    CHECK(std::isnan(bart::noise_range({}).min));
    // the prior of the variance forest: a small standard deviation leaves the noise nearly constant
    a.variance_prior_sd = 0.05;
    const bart::AugmentedModel tight = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
    CHECK(tight.noise_sd.num_rows == 0);  // not asked for
    const bart::ForestArrays& g = tight.result.second_forest;
    const bart::ForestView second_of_tight = {200, 10, d.p, g.tree_start.data(), g.split_attribute.data(), g.value.data(), g.left_child.data(), g.missing_right.data()};
    const bart::AugmentedPosterior q = bart::augmented_posterior(tight.result.view(spec, d.p), &second_of_tight, tight.fit, rows.data(), 2, nullptr, nullptr, false, 1);
    CHECK(std::fabs(std::log(q.noise_sd_mean[1] / q.noise_sd_mean[0])) < 0.5 * std::log(p.noise_sd_mean[1] / p.noise_sd_mean[0]));
    for (const double wrong : {0.0, -1.0, 0.009, 10.1, bart::NaN, bart::INF}) {
      a.variance_prior_sd = wrong;
      CHECK_THROWS_WITH(bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr), Catch::Matchers::ContainsSubstring("between 0.01 and 10"));
    }
  }
  SECTION("treatment effects") {
    bart::Augmentation a;
    a.treatment = d.treatment;
    a.effect_trees = 10;
    const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
    const bart::ForestArrays& f = m.result.second_forest;
    const bart::ForestView effect = {100, 10, d.p, f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
    const bart::EffectPosterior e = bart::treatment_effects(effect, m.fit.scale, d.x.data(), d.n, 0.95, 1);
    double ate = 0;
    for (double v : e.ate) {
      ate += v / 100;
    }
    CHECK(std::fabs(ate - 1.5) < 0.5);  // the true effect is 1 + x_1, mean 1.5
    for (int i = 0; i < d.n; i++) {
      REQUIRE(e.intervals[i] <= e.mean[i]);
      REQUIRE(e.mean[i] <= e.intervals[d.n + i]);
    }
  }
}
