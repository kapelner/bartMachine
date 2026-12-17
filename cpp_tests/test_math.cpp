#include "bart_core.h"

#include "bart_math.h"

#include "catch_amalgamated.hpp"

using Catch::Matchers::WithinAbs;
using Catch::Matchers::WithinRel;

TEST_CASE("normal_cdf agrees with erfc and is kept away from 0 and 1") {
  for (double x = -7.4; x <= 7.4; x += 0.0137) {
    CHECK_THAT(bart::normal_cdf(x), WithinRel(0.5 * std::erfc(-x / std::sqrt(2.0)), 1e-13));
  }
  for (double x : {-1e308, -60.0, -8.0, -bart::INF}) {
    CHECK(bart::normal_cdf(x) == 1e-14);
    CHECK(bart::normal_cdf(-x) == 1 - 1e-14);
  }
  CHECK(bart::normal_cdf(0) == 0.5);
  CHECK(std::isnan(bart::normal_cdf(bart::NaN)));
}

TEST_CASE("normal_quantile inverts normal_cdf") {
  for (double p : {1e-10, 1e-4, 0.02, 0.0243, 0.1, 0.5, 0.77, 0.9757, 0.98, 1 - 1e-6}) {
    CHECK_THAT(bart::normal_cdf(bart::normal_quantile(p)), WithinRel(p, 1e-7));
  }
  CHECK(std::isfinite(bart::normal_quantile(0)));
  CHECK(std::isfinite(bart::normal_quantile(1)));
  CHECK(std::isnan(bart::normal_quantile(-0.1)));
  CHECK(std::isnan(bart::normal_quantile(bart::NaN)));
}

TEST_CASE("quantile_type7 gives R's default quantiles") {
  const std::vector<double> x = {3, 1, 4, 1, 5, 9, 2, 6};  // quantile(c(3, 1, 4, 1, 5, 9, 2, 6), p)
  const std::vector<std::pair<double, double>> expected = {{0, 1}, {0.025, 1}, {0.25, 1.75}, {0.5, 3.5}, {0.9, 6.9}, {0.975, 8.475}, {1, 9}};
  for (const auto& e : expected) {
    std::vector<double> copy = x;
    CHECK_THAT(bart::quantile_type7(copy, e.first), WithinAbs(e.second, 1e-14));
  }
  std::vector<double> one = {7}, none;
  CHECK(bart::quantile_type7(one, 0.3) == 7);
  CHECK(std::isnan(bart::quantile_type7(none, 0.3)));
}

TEST_CASE("double-double sums lose nothing") {
  double hi = 0, lo = 0;
  for (double v : {1e16, 1.0, -1e16, 1.0}) {
    const double s = hi + v;
    lo += bart::two_sum_error(hi, v, s);
    hi = s;
  }
  CHECK(bart::double_double_divide(hi, lo, 4) == 0.5);
}

TEST_CASE("sample_variance") {
  const std::vector<double> x = {2, 4, 4, 4, 5, 5, 7, 9};
  CHECK_THAT(bart::sample_variance(x.data(), 8), WithinRel(32.0 / 7, 1e-15));
}
