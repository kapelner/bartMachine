#include "bart_core.h"

#include "bart_math.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>

namespace {
// The Kolmogorov-Smirnov statistic times sqrt(n): above 1.95 with probability 0.001 if the draws have the given cdf
template <class Cdf>
double ks(std::vector<double> x, Cdf cdf) {
  std::sort(x.begin(), x.end());
  const double n = static_cast<double>(x.size());
  double d = 0;
  for (std::size_t i = 0; i < x.size(); i++) {
    d = std::max({d, std::fabs(cdf(x[i]) - i / n), std::fabs(cdf(x[i]) - (i + 1) / n)});
  }
  return d * std::sqrt(n);
}
template <class Draw>
std::vector<double> draws(Draw draw, int n = 200000) {
  std::vector<double> x(n);
  for (double& v : x) {
    v = draw();
  }
  return x;
}
}  // namespace

TEST_CASE("the generator is xoshiro256++ seeded by splitmix64, the same on every platform") {
  bart::Rng rng(42);
  // fixed for ever: a change here changes the models of every user's seed
  CHECK(rng.uniform() == Catch::Approx(0.81430514512290986).epsilon(1e-15));
  bart::Rng again(42);
  bart::Rng other(43);
  const double first = again.uniform();
  CHECK(first != other.uniform());
}

TEST_CASE("the draws have their distributions") {
  bart::Rng rng(1);
  CHECK(ks(draws([&] { return rng.uniform(); }), [](double x) { return x; }) < 1.95);
  CHECK(ks(draws([&] { return rng.gaussian(); }), bart::normal_cdf) < 1.95);
  // Gamma(1) is exponential, Gamma(1/2) a squared normal / 2, Gamma(2) has cdf 1 - (1 + x) exp(-x)
  CHECK(ks(draws([&] { return rng.std_gamma(1); }), [](double x) { return 1 - std::exp(-x); }) < 1.95);
  CHECK(ks(draws([&] { return rng.std_gamma(0.5); }), [](double x) { return std::erf(std::sqrt(x)); }) < 1.95);
  CHECK(ks(draws([&] { return rng.std_gamma(2); }), [](double x) { return 1 - (1 + x) * std::exp(-x); }) < 1.95);
  for (double a : {-2.0, -0.3, 0.0, 0.3, 0.499, 0.5, 1.0, 3.0}) {
    const double below = 0.5 * std::erfc(-a / std::sqrt(2.0)), above = 0.5 * std::erfc(a / std::sqrt(2.0));
    (void)below;
    const auto cdf = [&](double x) { return 1 - 0.5 * std::erfc(x / std::sqrt(2.0)) / above; };
    const std::vector<double> x = draws([&] { return rng.lower_truncated_gaussian(a); }, 100000);
    CHECK(*std::min_element(x.begin(), x.end()) >= a);
    CHECK(ks(x, cdf) < 1.95);
  }
  CHECK(std::isfinite(rng.lower_truncated_gaussian(40)));
}

TEST_CASE("uniform draws are never 0 or 1 and shuffles are permutations") {
  bart::Rng rng(3);
  for (int i = 0; i < 100000; i++) {
    const double u = rng.uniform();
    REQUIRE((u > 0 && u < 1));
  }
  std::vector<double> x = {1, 2, 3, 4, 5}, sorted = x;
  std::vector<int> first(6, 0);
  for (int i = 0; i < 50000; i++) {
    rng.shuffle(x);
    first[static_cast<int>(x[0])]++;
  }
  for (int v = 1; v <= 5; v++) {
    CHECK(std::abs(first[v] - 10000) < 450);  // 5 standard errors
  }
  std::sort(x.begin(), x.end());
  CHECK(x == sorted);
}

TEST_CASE("streams of a seed differ, and derived seeds do") {
  bart::Rng a(5, 0), b(5, 1), c(5, 0);
  c.jump();
  const double ua = a.uniform(), ub = b.uniform();
  CHECK(ua != ub);
  CHECK(ub == c.uniform());
  CHECK(bart::derive_seed(1, 0) != bart::derive_seed(1, 1));
  CHECK(bart::derive_seed(1, 0) != bart::derive_seed(2, 0));
  CHECK(bart::fresh_seed() != bart::fresh_seed());
}
