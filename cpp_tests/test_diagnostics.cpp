#include "bart_core.h"

#include "bart_diagnostics.h"
#include "bart_math.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

TEST_CASE("quantiles of the chi-squared and the normal distribution") {
  // from R's qchisq and qnorm
  CHECK(bart::chisq_quantile(0.1, 3) == Catch::Approx(0.584374374155184).epsilon(1e-13));
  CHECK(bart::chisq_quantile(0.25, 10) == Catch::Approx(6.73720077195463).epsilon(1e-13));
  CHECK(bart::chisq_quantile(0.5, 2) == Catch::Approx(2 * std::log(2.0)).epsilon(1e-14));
  CHECK(bart::chisq_quantile(1 - std::exp(-20.0), 2) == Catch::Approx(40).epsilon(1e-7));
  CHECK(bart::chisq_quantile(0, 2) == 0);
  CHECK(std::isnan(bart::chisq_quantile(0.5, 0)));
  CHECK(bart::normal_quantile_exact(0.975) == Catch::Approx(1.959963984540054).epsilon(1e-15));
  CHECK(bart::normal_quantile_exact(0.25) == -bart::normal_quantile_exact(0.75));
  CHECK(bart::normal_quantile_exact(1e-200) == Catch::Approx(-30.20559417957964).epsilon(1e-13));
  CHECK(bart::normal_quantile_exact(0.5) == Catch::Approx(0).margin(1e-16));
}

TEST_CASE("convergence diagnostics") {
  bart::Rng rng(1);
  std::vector<double> x(4000);
  for (double& v : x) {
    v = rng.gaussian();
  }
  const bart::Convergence independent = bart::convergence(x.data(), 1000, 4);
  CHECK(independent.rhat < 1.01);
  CHECK((independent.ess_bulk > 3000 && independent.ess_bulk < 5200));
  CHECK((independent.ess_tail > 2500 && independent.ess_tail < 5200));
  CHECK(std::fabs(bart::geweke_z(x.data(), 1000, 0.1, 0.5)) < 4);
  // one chain elsewhere
  std::vector<double> shifted = x;
  for (int i = 0; i < 1000; i++) {
    shifted[i] += 3;
  }
  CHECK(bart::convergence(shifted.data(), 1000, 4).rhat > 1.2);
  // an autoregressive series with correlation 0.9 has about 1 / 19 of the information
  for (int i = 1; i < 4000; i++) {
    x[i] = 0.9 * x[i - 1] + x[i];
  }
  const double size = bart::convergence(x.data(), 1000, 4).ess_bulk;
  CHECK((size > 120 && size < 360));
  std::vector<double> trend(200);
  for (int i = 0; i < 200; i++) {
    trend[i] = i + rng.gaussian();
  }
  CHECK(bart::geweke_z(trend.data(), 200, 0.1, 0.5) < -5);
}

TEST_CASE("diagnostics that do not exist are NaN") {
  const std::vector<double> constant(20, 3.0), three = {1, 2, 3}, infinite = {1, 2, bart::INF, 4, 5, 6};
  CHECK(std::isnan(bart::convergence(constant.data(), 10, 2).rhat));
  CHECK(std::isnan(bart::convergence(three.data(), 3, 1).ess_bulk));
  CHECK(std::isnan(bart::convergence(infinite.data(), 6, 1).rhat));
  CHECK(std::isnan(bart::geweke_z(constant.data(), 20, 0.1, 0.5)));
}

TEST_CASE("errors of predictions") {
  const std::vector<double> y = {1, 2, 3, 6}, yhat = {1, 3, 3, 4};
  const bart::RegressionErrors r = bart::regression_errors(y.data(), yhat.data(), 4);
  CHECK(r.l1 == 3);
  CHECK(r.l2 == 5);
  CHECK(r.rmse == Catch::Approx(std::sqrt(1.25)));
  CHECK(r.pseudo_rsq == Catch::Approx(1 - 5.0 / 14));
  const std::vector<double> classes = {1, 1, 0, 0}, prob = {0.9, 0.4, 0.2, 0.7};
  const bart::ClassificationErrors c = bart::classification_errors(classes.data(), prob.data(), 4, 0.5);
  CHECK((c.counts[0][0] == 1 && c.counts[0][1] == 1 && c.counts[1][0] == 1 && c.counts[1][1] == 1));
  CHECK(c.misclassified == 0.5);
  CHECK(c.brier == Catch::Approx((0.01 + 0.36 + 0.04 + 0.49) / 4));
  CHECK(c.log_loss == Catch::Approx(-(std::log(0.9) + std::log(0.4) + std::log(0.8) + std::log(0.3)) / 4));
}

TEST_CASE("the sampling error of the mean prediction is the variance between the chains' means over their number") {
  // 2 rows x 2 draws of 3 chains, whose means are 1, 2, 6 and 0, 0, 3
  const std::vector<double> a = {0, 1, 2, -1}, b = {2, 0, 2, 0}, c = {5, 3, 7, 3};
  const std::vector<const double*> chains = {a.data(), b.data(), c.data()};
  CHECK(bart::sampling_error_of_mean(chains, 2, 2, 4) == Catch::Approx((7.0 / 3 + 3.0 / 3) / 2 / 4));
  CHECK(std::isnan(bart::sampling_error_of_mean({a.data()}, 2, 2, 4)));
  CHECK(std::isnan(bart::sampling_error_of_mean(chains, 2, 2, 0)));
  // right on average: independent draws with variance 1 have the sampling error 1 / (all draws)
  bart::Rng rng(5);
  const int rows = 400, draws = 25;
  std::vector<double> x(static_cast<std::size_t>(rows) * draws * 4);
  for (double& v : x) {
    v = rng.gaussian();
  }
  std::vector<const double*> four;
  for (int k = 0; k < 4; k++) {
    four.push_back(x.data() + static_cast<std::size_t>(k) * rows * draws);
  }
  CHECK(bart::sampling_error_of_mean(four, draws, rows, 1) == Catch::Approx(0.01).epsilon(0.2));
}
