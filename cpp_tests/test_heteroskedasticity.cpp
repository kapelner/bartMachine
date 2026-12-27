#include "bart_core.h"

#include "bart_heteroskedasticity.h"

#include "catch_amalgamated.hpp"

using Catch::Matchers::WithinRel;

// reference values: R's lm(e^2 ~ z1 + z2) and pchisq (R 4.6)
TEST_CASE("the studentized Breusch-Pagan test is n R^2 of the squared residuals on the predictors, as R's lm gives it") {
  const std::vector<double> z = {1, 2, 3, 4, 5, 6, 7, 8,   // z1, column-major
                                 2, 1, 4, 3, 6, 5, 8, 7};  // z2
  const std::vector<double> e = {0.1, -0.3, 0.2, -0.6, 0.9, -0.4, 1.5, -1.2};
  const bart::ScoreTest t = bart::heteroskedasticity_score_test(bart::Columns(z.data(), 8, 2), e);
  CHECK(t.n == 8);
  CHECK(t.df == 2);
  CHECK_THAT(t.r_squared, WithinRel(0.724852019874703157, 1e-12));
  CHECK_THAT(t.statistic, WithinRel(5.798816158997625259, 1e-12));
  CHECK_THAT(t.p_value, WithinRel(0.055055799069541625, 1e-10));
}

TEST_CASE("White's special test regresses the squared residuals on the fitted values and their squares") {
  const std::vector<double> fitted = {1, 2, 3, 4, 5, 6, 7, 8};
  const std::vector<double> e = {0.1, -0.3, 0.2, -0.6, 0.9, -0.4, 1.5, -1.2};
  const bart::ScoreTest t = bart::white_special_test(fitted, e);
  CHECK(t.df == 2);
  CHECK_THAT(t.statistic, WithinRel(5.183738131242991543, 1e-12));
  CHECK_THAT(t.p_value, WithinRel(0.074879953663619228, 1e-10));
}

TEST_CASE("the score test leaves out missing residuals and drops collinear columns from the degrees of freedom") {
  const std::vector<double> z = {1, 2, 3, 4, 5, 6, 7, 8,
                                 2, 4, 6, 8, 10, 12, 14, 16};  // twice the first column
  std::vector<double> e = {0.1, -0.3, 0.2, -0.6, 0.9, -0.4, 1.5, -1.2};
  const bart::ScoreTest full = bart::heteroskedasticity_score_test(bart::Columns(z.data(), 8, 2), e);
  CHECK(full.df == 1);
  e[3] = bart::NaN;
  const bart::ScoreTest fewer = bart::heteroskedasticity_score_test(bart::Columns(z.data(), 8, 2), e);
  CHECK(fewer.n == 7);
  CHECK(fewer.df == 1);
  CHECK(fewer.p_value >= 0);
  CHECK(fewer.p_value <= 1);
}

TEST_CASE("a score test without anything to test gives NaN, and wrong lengths are an error") {
  const std::vector<double> z = {1, 2, 3, 4};
  const std::vector<double> constant = {0.5, -0.5, 0.5, -0.5};  // equal squares
  CHECK(std::isnan(bart::heteroskedasticity_score_test(bart::Columns(z.data(), 4, 1), constant).p_value));
  const std::vector<double> short_e = {0.1, 0.2};
  CHECK_THROWS(bart::heteroskedasticity_score_test(bart::Columns(z.data(), 4, 1), short_e));
}
