#include "bart_core.h"

#include "bart_independence.h"

#include "catch_amalgamated.hpp"

using Catch::Matchers::WithinRel;

namespace {
const std::vector<double> residuals = {0.5, -0.2, 0.9, 1.1, -0.7, -1.3, 0.2, 0.4, -0.1, 0.8, -0.6, 0.3};
}

// reference values: R's Box.test(type = "Ljung-Box"), sum(diff(e)^2) / sum(e^2), anova(lm(e ~ g)) and Moran's I by hand (R 4.6)
TEST_CASE("Ljung-Box gives R's Box.test") {
  const bart::IndependenceTest t = bart::ljung_box(residuals, 3);
  CHECK(t.df == 3);
  CHECK(t.n == 12);
  CHECK_THAT(t.statistic, WithinRel(2.38969098499427801, 1e-12));
  CHECK_THAT(t.p_value, WithinRel(0.49555652760070357, 1e-10));
  CHECK_THROWS(bart::ljung_box(residuals, 12));
}

TEST_CASE("Durbin-Watson: the statistic, and a permutation p-value that a seed fixes") {
  const bart::IndependenceTest t = bart::durbin_watson(residuals, 99, 7);
  CHECK_THAT(t.statistic, WithinRel(1.9792746113989637, 1e-12));
  CHECK(t.p_value > 0);
  CHECK(t.p_value <= 1);
  CHECK(bart::durbin_watson(residuals, 99, 7).p_value == t.p_value);
  // perfectly alternating residuals are far from independent
  const std::vector<double> alternating = {1, -1, 1, -1, 1, -1, 1, -1, 1, -1, 1, -1};
  CHECK(bart::durbin_watson(alternating, 99, 7).p_value == 0.01);
}

TEST_CASE("the group test: the intraclass correlation of anova(lm()), and groups whose means differ") {
  const std::vector<int> group = {0, 0, 0, 1, 1, 1, 2, 2, 2, 3, 3, 3};
  const bart::IndependenceTest t = bart::group_test(residuals, group, 99, 3);
  CHECK_THAT(t.statistic, WithinRel(-0.23735189016362626, 1e-12));
  CHECK(t.p_value > 0.5);  // a negative intraclass correlation: groups less alike than chance
  const std::vector<double> shifted = {1.1, 1.0, 1.2, -1.0, -1.1, -0.9, 2.0, 2.1, 1.9, -2.0, -2.1, -1.9};
  CHECK(bart::group_test(shifted, group, 99, 3).p_value == 0.01);
  CHECK(std::isnan(bart::group_test(residuals, std::vector<int>(12, 0), 99, 3).p_value));
}

TEST_CASE("Moran's I on k-nearest-neighbour weights, ties broken by row order") {
  const std::vector<double> coordinates = {0, 1, 2, 3, 0, 1, 2, 3, 0, 1, 2, 3,   // x, column-major
                                           0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2};  // y
  const bart::IndependenceTest t = bart::morans_i(residuals, coordinates.data(), 2, 2, 99, 5);
  CHECK_THAT(t.statistic, WithinRel(0.043881190180748521, 1e-12));
  CHECK(bart::morans_i(residuals, coordinates.data(), 2, 2, 99, 5).p_value == t.p_value);
  CHECK_THROWS(bart::morans_i(residuals, coordinates.data(), 2, 12, 99, 5));
}
