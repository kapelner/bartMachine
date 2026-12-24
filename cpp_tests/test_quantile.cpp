#include "bart_core.h"

#include "bart_augment.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_quantile.h"
#include "chain_inspector.h"

#include "catch_amalgamated.hpp"

// Quantile BART (bart_quantile.h and the quantile step of bart_augment.cpp). The posterior of the trees is checked by calibration/stationarity/exact_check.R

namespace {

#ifdef BART_TESTS_SANITIZED
const int DRAWS = 20000;
#else
const int DRAWS = 200000;
#endif

double phi_upper(double x) { return 0.5 * std::erfc(x / std::sqrt(2.0)); }

// P(v <= t) of the generalized inverse Gaussian distribution with index 1/2 and the density proportional to v^(-1/2) exp(-(a v + b / v) / 2): 1 / v is inverse
// Gaussian with the mean sqrt(a / b) and the shape a, whose distribution function is known in closed form
double gig_half_cdf(double t, double a, double b) {
  const double r = std::sqrt(b / t), l = std::sqrt(a * t);
  return phi_upper(r - l) - std::exp(2 * std::sqrt(a * b)) * phi_upper(r + l);
}

// The p-value of the Kolmogorov-Smirnov test of draws against a distribution function
template <class Cdf>
double ks_p_value(std::vector<double> x, const Cdf& cdf) {
  std::sort(x.begin(), x.end());
  const double n = static_cast<double>(x.size());
  double d = 0;
  for (std::size_t i = 0; i < x.size(); i++) {
    const double f = cdf(x[i]);
    d = std::max({d, f - i / n, (i + 1) / n - f});
  }
  double p = 0;
  for (int k = 1; k <= 100; k++) {
    p += (k % 2 == 1 ? 2 : -2) * std::exp(-2.0 * k * k * n * d * d);
  }
  return std::min(1.0, std::max(0.0, p));
}

struct Data {
  int n;
  std::vector<double> x, y, linear;
  std::vector<int> group;
};

// Skewed noise: y = 2 x_0 + (1 + x_1) E, E ~ Exp(1), whose quantiles are known
Data skewed(int n, std::uint32_t seed) {
  bart::Rng rng(seed);
  Data d{n, std::vector<double>(static_cast<std::size_t>(n) * 3), std::vector<double>(n), std::vector<double>(n), std::vector<int>(n)};
  for (double& v : d.x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    d.group[i] = i % 4;
    d.linear[i] = rng.uniform() - 0.5;
    d.y[i] = 2 * d.x[i] + (1 + d.x[n + i]) * rng.exponential();
  }
  return d;
}

bart::ModelSpec small_spec() {
  bart::ModelSpec spec;
  spec.settings.num_trees = 10;
  spec.settings.num_burn_in = 50;
  spec.num_samples = 100;
  spec.has_seed = true;
  spec.seed = 5;
  return spec;
}

}  // namespace

TEST_CASE("the latent variables of quantile BART have their generalized inverse Gaussian distribution") {
  double smallest = 1;
  std::uint32_t seed = 100;
  for (double q : {0.05, 0.5, 0.9}) {
    const bart::QuantileErrors errors(q);
    const double pq = q * (1 - q);
    for (double s : {0.001, 0.2, 30.0}) {
      for (double e_over_s : {0.0, 1e-9, -1e-4, 0.03, -1.0, 8.0, -300.0}) {
        const double e = e_over_s * s, a = 1 / (2 * pq * s), b = e * e * pq / (2 * s), m = pq * std::fabs(e);
        bart::Rng rng(seed++);
        std::vector<double> v(DRAWS);
        double sum = 0, squares = 0, inverses = 0;
        const double mean = m + 1 / a, variance = m / a + 2 / (a * a);
        for (double& x : v) {
          x = errors.sample_latent(rng, e, s);
          REQUIRE(x >= bart::QuantileErrors::LEAST_LATENT * s);
          REQUIRE(std::isfinite(1 / x));
          sum += x;
          squares += (x - mean) * (x - mean);
          inverses += 1 / x;
        }
        const double z = (sum / DRAWS - mean) / std::sqrt(variance / DRAWS);
        const double p = ks_p_value(v, [&](double t) { return b > 0 ? gig_half_cdf(t, a, b) : 1 - 2 * phi_upper(std::sqrt(a * t)); });
        smallest = std::min(smallest, p);
        INFO("q " << q << " s " << s << " e / s " << e_over_s << ": z of the mean " << z << ", ratio of the variances " << squares / DRAWS / variance
                  << ", KS p-value " << p);
        CHECK(std::fabs(z) < 4.5);
        CHECK(std::fabs(squares / DRAWS / variance - 1) < 40 / std::sqrt(DRAWS));
        CHECK(p > 1e-4);
        if (std::fabs(e_over_s) >= 1) {  // E(1 / v) = 1 / m, whose variance is large for a small residual
          CHECK(std::fabs(inverses / DRAWS * m - 1) < 30 / std::sqrt(DRAWS));
        }
      }
    }
  }
  INFO("the smallest of 63 KS p-values: " << smallest);
  CHECK(smallest > 1e-4);
}

TEST_CASE("the scale mixture gives asymmetric Laplace errors, and its Gibbs step leaves the latent variables' prior unchanged") {
  for (double q : {0.02, 0.3, 0.5, 0.95}) {
    const bart::QuantileErrors errors(q);
    const double s = 0.7;
    bart::Rng rng(static_cast<std::int64_t>(1000 * q));
    std::vector<double> e(DRAWS), v(DRAWS);
    double loss = 0, squares = 0, mean = 0;
    for (int i = 0; i < DRAWS; i++) {
      const double prior = s * rng.exponential();
      e[i] = errors.theta() * prior + std::sqrt(errors.psi_sq() * s * prior) * rng.gaussian();
      v[i] = errors.sample_latent(rng, e[i], s);
      loss += errors.check_loss(e[i]);
      mean += e[i];
      squares += e[i] * e[i];
    }
    INFO("q " << q);
    CHECK(ks_p_value(e, [&](double t) { return t < 0 ? q * std::exp((1 - q) * t / s) : 1 - (1 - q) * std::exp(-q * t / s); }) > 1e-3);
    CHECK(ks_p_value(v, [&](double t) { return 1 - std::exp(-t / s); }) > 1e-3);
    mean /= DRAWS;
    CHECK(std::fabs(loss / DRAWS / s - 1) < 5 / std::sqrt(DRAWS));  // the check loss is Exp(mean s)
    CHECK(std::fabs((squares / DRAWS - mean * mean) / errors.variance(s) - 1) < 20 / std::sqrt(DRAWS));
  }
  // the expected check loss of N(0, 4) about its quantile, by the trapezoid rule
  const bart::QuantileErrors tail(0.1);
  const double at = 2 * bart::normal_quantile_exact(0.1);
  double expected = 0;
  for (int k = -8000; k <= 8000; k++) {
    const double y = 0.002 * k;
    expected += 0.002 * tail.check_loss(y - at) * std::exp(-y * y / 8) / (2 * std::sqrt(2 * 3.14159265358979323846));
  }
  CHECK(std::fabs(tail.scale_of_variance(4) - expected) < 1e-6);
  CHECK_THROWS(bart::QuantileErrors(0));
  CHECK_THROWS(bart::QuantileErrors(1));
  CHECK_THROWS(bart::QuantileErrors(bart::NaN));
}

TEST_CASE("the errors of a predicted quantile") {
  const std::vector<double> y = {1, 2, 3, 4, 10}, y_hat = {2, 2, 2, 2, 2};
  const bart::QuantileFitErrors e = bart::quantile_fit_errors(y.data(), y_hat.data(), 5, 0.25);
  CHECK(std::fabs(e.check_loss - (0.75 * 1 + 0.25 * (0 + 1 + 2 + 8)) / 5) < 1e-15);
  CHECK(e.pseudo_r1 == 0);  // 2 is the 0.25 quantile
  CHECK(e.share_below == 0.4);
  CHECK(bart::quantile_fit_errors(y.data(), y.data(), 5, 0.25).pseudo_r1 == 1);
  CHECK(std::isnan(bart::quantile_fit_errors(y_hat.data(), y_hat.data(), 5, 0.25).pseudo_r1));
}

TEST_CASE("the state of a quantile chain is right after every iteration") {
  for (int mode = 0; mode < 6; mode++) {
    Data d = skewed(80, 20 + mode);
    bart::Settings s;
    s.num_trees = 6;
    s.num_burn_in = 20;
    s.alpha = 0.99;
    s.beta = 0.5;
    s.sample_k = mode == 1;
    s.sparse = mode == 2;
    s.dispersed_starts = mode == 3;
    s.change_any_node = mode % 2 == 0;
    auto a = std::make_shared<bart::Augmentation>();
    a->quantile = mode == 5 ? 0.5 : mode % 2 == 0 ? 0.05 : 0.99;
    s.centered_quantile = a->quantile;
    if (mode == 4) {
      a->num_linear = 1;
      a->linear_x = d.linear;
      a->num_groups = 4;
      a->group = d.group;
    }
    if (mode == 5) {  // half of the responses are tied at 0, and so are their residuals at the start
      for (int i = 0; i < d.n; i += 2) {
        d.y[i] = 0;
      }
    }
    INFO("mode " << mode);
    auto response = std::make_shared<const bart::Response>(d.y, s);
    auto x = std::make_shared<const bart::Predictors>(d.x, d.n, 3);
    bart::Chain chain(x, response, s, 220, 200, bart::Rng(mode));
    chain.set_extension(bart::make_extension(a, s, x, response, 220, 200, bart::Rng(mode, 5)));
    while (chain.iterate()) {
      INFO("iteration " << chain.iteration());
      REQUIRE(bart::ChainInspector::check(chain) == "");
      REQUIRE(chain.sigsqs()[chain.iteration()] == chain.sigsq());
    }
    CHECK(chain.extension()->kept_draws().size() == static_cast<std::size_t>(200 * a->draws_per_sample()));
  }
}

TEST_CASE("the response of a quantile model is centered at its sample quantile") {
  bart::Settings s;
  s.centered_quantile = 0.25;
  const bart::Response r({0, 1, 2, 3, 10}, s);
  const double expected[] = {-0.1, 0, 0.1, 0.2, 0.9};
  for (int i = 0; i < 5; i++) {
    CHECK(std::fabs(r.y_trans[i] - expected[i]) < 1e-15);
    CHECK(std::fabs(r.scale.to_response(r.y_trans[i]) - r.y[i]) < 1e-14);
  }
}

TEST_CASE("quantile models find the quantiles of skewed data, the same for any number of threads") {
#ifdef BART_TESTS_SANITIZED
  const int n = 300, samples = 100;
#else
  const int n = 2000, samples = 1000;
#endif
  const Data d = skewed(n, 3);
  const auto x = std::make_shared<const bart::Predictors>(d.x, n, 3);
  for (double q : {0.1, 0.5, 0.9}) {
    bart::ModelSpec spec = small_spec();
    spec.settings.num_trees = 30;
    spec.settings.num_burn_in = samples / 4;
    spec.num_samples = samples;
    spec.num_chains = 3;
    bart::Augmentation a;
    a.quantile = q;
    const bart::AugmentedModel one = bart::build_augmented_model(spec, a, x, d.y, d.x.data(), 1, nullptr);
    const bart::AugmentedModel three = bart::build_augmented_model(spec, a, x, d.y, d.x.data(), 3, nullptr);
    CHECK(one.result.forest.value == three.result.forest.value);
    CHECK(one.fit.kept_sigsqs == three.fit.kept_sigsqs);
    CHECK(one.result.in_sample_mean == three.result.in_sample_mean);
    CHECK(one.fit.quantile == q);
    double squares = 0, spread = 0;
    for (int i = 0; i < n; i++) {
      const double truth = 2 * d.x[i] - (1 + d.x[n + i]) * std::log(1 - q), e = one.result.in_sample_mean[i] - truth;
      squares += e * e / n;
      spread += truth / n;
    }
    double variance = 0;
    for (int i = 0; i < n; i++) {
      const double truth = 2 * d.x[i] - (1 + d.x[n + i]) * std::log(1 - q);
      variance += (truth - spread) * (truth - spread) / n;
    }
    const double below = bart::quantile_fit_errors(d.y.data(), one.result.in_sample_mean.data(), n, q).share_below;
    INFO("q " << q << ": RMSE " << std::sqrt(squares) << " of a quantile with the sd " << std::sqrt(variance) << ", share below " << below);
#ifndef BART_TESTS_SANITIZED
    CHECK(squares < (q == 0.9 ? 0.6 : 0.25) * variance);  // few responses are near the upper quantile of a skewed distribution
#endif
    CHECK(std::fabs(below - q) < 0.05);
  }
}

TEST_CASE("a quantile that does not fit the model is an error") {
  bart::Settings s;
  const auto fails = [&](const std::function<void(bart::Augmentation&)>& set, const bart::Settings& settings) {
    bart::Augmentation a;
    a.quantile = 0.1;
    set(a);
    CHECK_THROWS(a.check(2, settings));
  };
  fails([](bart::Augmentation& a) { a.quantile = 0; }, s);
  fails([](bart::Augmentation& a) { a.quantile = 1.5; }, s);
  fails([](bart::Augmentation& a) { a.upper = {1, 2}; }, s);
  fails([](bart::Augmentation& a) { a.variance_trees = 3; }, s);
  fails([](bart::Augmentation& a) { a.treatment = {0, 1}; }, s);
  fails([](bart::Augmentation& a) { a.weights = {0, 1}; }, s);
  fails([](bart::Augmentation& a) { a.fixed_sigsq = 1; }, s);
  bart::Settings other = s;
  other.classification = true;
  fails([](bart::Augmentation&) {}, other);
  other = s;
  other.num_warm_start = 2;
  fails([](bart::Augmentation&) {}, other);
  bart::Augmentation a;
  CHECK_FALSE(a.any());
  a.quantile = 0.1;
  CHECK(a.any());
  CHECK_NOTHROW(a.check(2, s));
}

TEST_CASE("the model file of a quantile model") {
  const Data d = skewed(60, 8);
  const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, 3);
  const bart::ModelSpec spec = small_spec();
  bart::Augmentation a;
  a.quantile = 0.9;
  const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
  bart::StoredModel s;
  s.kind = bart::augmented_kind(m.fit);
  CHECK(s.kind == bart::ModelKind::quantile);
  CHECK(static_cast<int>(s.kind) == 37);
  bart::StoredForest f;
  f.num_trees = 10;
  f.num_samples = 100;
  f.y_min = m.fit.scale.y_min;
  f.y_max = m.fit.scale.y_max;
  f.features = {"a", "b", "c"};
  f.forest = m.result.forest;
  f.kept_sigsqs = m.result.kept_sigsqs;
  s.columns = {{"a", false, {}}, {"b", false, {}}, {"c", false, {}}};
  s.forests = {{"model", f}};
  bart::store_augmented_fit(m.fit, s);
  const std::vector<std::uint8_t> bytes = bart::serialize_model(s);
  const bart::StoredModel back = bart::deserialize_model(bytes.data(), bytes.size());
  const bart::AugmentedFit fit = bart::augmented_fit_of(back, "model");
  CHECK(fit.quantile == 0.9);
  const auto predicted = [&](const bart::ForestView& view, const bart::AugmentedFit& of) {
    return bart::augmented_posterior(view, nullptr, of, d.x.data(), d.n, nullptr, nullptr, false, 1).draws;
  };
  CHECK(predicted(back.forest("model").view(), fit) == predicted(m.result.view(spec, 3), m.fit));

  const auto refused = [&](const std::function<void(bart::StoredModel&)>& damage) {
    bart::StoredModel other = s;
    damage(other);
    CHECK_THROWS_AS(bart::serialize_model(other), std::invalid_argument);
  };
  refused([](bart::StoredModel& o) { o.numbers.erase("quantile"); });
  refused([](bart::StoredModel& o) { o.numbers["quantile"] = {}; });
  refused([](bart::StoredModel& o) { o.numbers["quantile"] = {1.0}; });
  refused([](bart::StoredModel& o) { o.numbers["quantile"] = {bart::NaN}; });
  refused([](bart::StoredModel& o) { o.numbers["quantile"] = {0.1, 0.9}; });
  refused([](bart::StoredModel& o) { o.numbers["censored"] = {1.0}; });
  refused([](bart::StoredModel& o) { o.numbers["k"] = {0.0}; });
  refused([](bart::StoredModel& o) { o.numbers["k"] = {bart::NaN}; });
  refused([](bart::StoredModel& o) { o.numbers["kept_sigsqs"].pop_back(); });
  refused([](bart::StoredModel& o) { o.kind = bart::ModelKind::linear_part; });  // another kind must not carry a quantile, which it would ignore
}
