// The checks of what a model predicts (bart_checks.h). The reference values are R's (4.6), in the comments
#include "bart_core.h"

#include "bart_checks.h"
#include "bart_dpm.h"
#include "bart_held_out.h"
#include "bart_math.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

using bart::INF;
using bart::NaN;
using Catch::Matchers::WithinAbs;
using Catch::Matchers::WithinRel;

TEST_CASE("Wilson's interval") {  // prop.test(7, 20, correct = FALSE)$conf.int
  const auto ends = bart::wilson_interval(7, 20, 0.95);
  CHECK_THAT(ends.first, WithinRel(0.1811918, 1e-6));
  CHECK_THAT(ends.second, WithinRel(0.5671457, 1e-6));
  CHECK(bart::wilson_interval(0, 5, 0.95).first == 0);
  CHECK(bart::wilson_interval(5, 5, 0.95).second == 1);
  CHECK(std::isnan(bart::wilson_interval(0, 0, 0.95).first));
}

TEST_CASE("the calibration of probabilities: groups, error and tests by hand") {
  const std::vector<double> p = {0.8, 0.2, 0.2, 0.6, 0.4, 0.2}, y = {1, 0, 1, 1, 0, 0};
  const bart::ProbabilityCalibration c = bart::probability_calibration(p.data(), y.data(), 6, 3, 0.95);
  // the three equal probabilities stay together, so the groups are {0.2, 0.2, 0.2}, {0.4}, {0.6, 0.8}
  CHECK(c.count == std::vector<int>{3, 1, 2});
  CHECK_THAT(c.predicted[0], WithinRel(0.2, 1e-14));
  CHECK_THAT(c.observed[0], WithinRel(1.0 / 3, 1e-14));
  CHECK_THAT(c.predicted[2], WithinRel(0.7, 1e-14));
  CHECK(c.observed[2] == 1);
  CHECK_THAT(c.error, WithinRel((0.4 + 0.4 + 0.6) / 6, 1e-12));
  // sum(y - p) / sqrt(sum(p (1 - p))) = 0.6 / sqrt(1.12); sum((y - p)(1 - 2 p)) / sqrt(sum((1 - 2 p)^2 p (1 - p))) = -0.04 / sqrt(0.2496)
  CHECK_THAT(c.location.statistic, WithinRel(0.6 / std::sqrt(1.12), 1e-12));
  CHECK_THAT(c.spread.statistic, WithinRel(-0.04 / std::sqrt(0.2496), 1e-10));
  CHECK_THAT(c.location.p_value, WithinRel(2 * bart::normal_cdf_unclamped(-0.6 / std::sqrt(1.12)), 1e-12));
  const std::vector<double> certain = {0, 1}, seen = {0, 1};
  CHECK(std::isnan(bart::probability_calibration(certain.data(), seen.data(), 2, 10, 0.95).location.statistic));
  const std::vector<double> wrong = {0.5, 1.5};
  CHECK_THROWS(bart::probability_calibration(wrong.data(), seen.data(), 2, 10, 0.95));
}

TEST_CASE("the predictive distribution of a mixture of normals, also of censored responses") {
  // two records, two draws: means (0, 1) and (1, 3), a variance per draw of 1 and 4
  const std::vector<double> means = {0, 1, 1, 3}, by_draw = {1, 4}, each = {1, 1, 4, 4}, y = {0.5, 2};
  const bart::PredictiveScores s = bart::normal_scores(means, by_draw, y, {}, 2, 1);
  // mean(pnorm(0.5, c(0, 1), c(1, 2))), log(mean(dnorm(0.5, c(0, 1), c(1, 2)))); mean(pnorm(2, c(1, 3), c(1, 2))), log(mean(dnorm(2, c(1, 3), c(1, 2))))
  CHECK_THAT(s.at_most[0], WithinRel(0.546378067796, 1e-8));
  CHECK_THAT(s.ln_density[0], WithinRel(std::log(0.5 * (0.3520653268 + 0.1933340584)), 1e-8));
  CHECK_THAT(s.at_most[1], WithinRel(0.5 * (0.8413447461 + 0.3085375387), 1e-8));
  CHECK(s.below == s.at_most);
  CHECK(bart::normal_scores(means, each, y, {}, 2, 3).ln_density == s.ln_density);  // a variance per record and draw; other threads
  const bart::PredictiveScores c = bart::normal_scores(means, by_draw, y, {INF, 2.5}, 2, 1);
  CHECK(c.below == s.below);
  CHECK(c.at_most[0] == 1);
  CHECK_THAT(c.ln_density[0], WithinRel(std::log(1 - s.at_most[0]), 1e-12));
  CHECK_THAT(c.ln_density[1], WithinRel(std::log(c.at_most[1] - c.below[1]), 1e-12));
}

TEST_CASE("the predictive distribution of counts") {
  const std::vector<double> means = {2, 3}, y = {4};
  const bart::PredictiveScores p = bart::count_scores(means, {}, y, 2, 1);
  CHECK_THAT(p.below[0], WithinRel(0.7521776746, 1e-9));                     // mean(ppois(3, 2:3))
  CHECK_THAT(p.at_most[0] - p.below[0], WithinRel(std::exp(p.ln_density[0]), 1e-10));
  CHECK_THAT(std::exp(p.ln_density[0]), WithinRel(0.5 * (0.09022352216 + 0.16803135574), 1e-9));  // mean(dpois(4, 2:3))
  const bart::PredictiveScores b = bart::count_scores(means, {1.5, 4}, y, 2, 1);
  CHECK_THAT(b.at_most[0] - b.below[0], WithinRel(std::exp(b.ln_density[0]), 1e-10));
  const bart::PredictiveScores zero = bart::count_scores(means, {1.5, 4}, {0}, 2, 1);
  CHECK(zero.below[0] == 0);
  CHECK_THAT(zero.at_most[0], WithinRel(std::exp(zero.ln_density[0]), 1e-10));
}

TEST_CASE("the predictive distribution of the two-part model") {
  const std::vector<double> positive = {0.7, 0.5}, location = {0, 1}, sigsqs = {1, 4};
  const bart::PredictiveScores zero = bart::hurdle_scores(positive, location, sigsqs, true, {0}, 1);
  CHECK(zero.below[0] == 0);
  CHECK_THAT(zero.at_most[0], WithinRel(0.4, 1e-12));
  CHECK_THAT(zero.ln_density[0], WithinRel(std::log(0.4), 1e-12));
  const bart::PredictiveScores two = bart::hurdle_scores(positive, location, sigsqs, true, {2}, 1);
  // mean((1 - p) + p * plnorm(2, mu, sd)) and log(mean(p * dlnorm(2, mu, sd)))
  const double l = std::log(2.0);
  const double cdf = 0.4 + 0.5 * (0.7 * bart::normal_cdf_unclamped(l) + 0.5 * bart::normal_cdf_unclamped((l - 1) / 2));
  const auto density = [](double z) { return std::exp(-0.5 * z * z) / std::sqrt(2 * 3.14159265358979323846); };
  CHECK_THAT(two.at_most[0], WithinRel(cdf, 1e-12));
  CHECK_THAT(two.below[0], WithinRel(cdf, 1e-12));
  CHECK_THAT(two.ln_density[0], WithinRel(std::log(0.5 * (0.7 * density(l) + 0.5 * density((l - 1) / 2) / 2) / 2), 1e-12));
}

TEST_CASE("the coverage by the size of the prediction") {
  // by hand: |2 u - 1| = 0.2, 0.98, 0.5, 0.94, 0, 0.88, and the predictions in another order than the records
  const std::vector<double> u = {0.6, 0.99, 0.25, 0.03, 0.5, 0.94}, predicted = {5, 1, 2, 6, 3, 4};
  const bart::CoverageByPrediction c = bart::coverage_by_prediction(u, predicted, false, 2, 0.9, 0.95);
  CHECK(c.from == std::vector<double>{1, 4});
  CHECK(c.to == std::vector<double>{3, 6});
  CHECK(c.count == std::vector<int>{3, 3});
  CHECK_THAT(c.coverage[0], WithinRel(2.0 / 3, 1e-12));
  CHECK_THAT(c.coverage[1], WithinRel(2.0 / 3, 1e-12));
  CHECK(c.lower[0] == bart::wilson_interval(2, 3, 0.95).first);
  CHECK(c.upper[1] == bart::wilson_interval(2, 3, 0.95).second);
  CHECK(c.test.statistic < 1e-20);  // the same share in both groups, whatever the level
  CHECK(c.test.df == 1);
  CHECK(c.test.p_value > 0.999);
  // R: chisq.test(matrix(c(2, 0, 0, 2, 2, 0), 2)): 2 of 2, 0 of 2 and 2 of 2 inside
  const bart::CoverageByPrediction three = bart::coverage_by_prediction({0.5, 0.5, 0.99, 0.99, 0.5, 0.5}, {1, 2, 3, 4, 5, 6}, false, 3, 0.9, 0.95);
  CHECK_THAT(three.test.statistic, WithinRel(6.0, 1e-12));
  CHECK(three.test.df == 2);
  CHECK_THAT(three.test.p_value, WithinRel(std::exp(-3.0), 1e-10));  // chi^2 with 2 degrees of freedom
  CHECK(bart::coverage_by_prediction({0.5, 0.5}, {1, 2}, false, 2, 0.9, 0.95).test.p_value == 1);  // all inside
  // predictions of log(y): the same groups, in the unit of y
  const bart::CoverageByPrediction logs = bart::coverage_by_prediction(u, predicted, true, 2, 0.9, 0.95);
  CHECK_THAT(logs.from[1], WithinRel(std::exp(4.0), 1e-14));
  CHECK(logs.coverage == c.coverage);
  CHECK(logs.test.statistic == c.test.statistic);
  // equal predictions stay together: one group is left, and there is nothing to compare
  const bart::CoverageByPrediction one = bart::coverage_by_prediction(u, std::vector<double>(6, 1), false, 4, 0.9, 0.95);
  CHECK(one.count == std::vector<int>{6});
  CHECK(std::isnan(one.test.statistic));
  CHECK(std::isnan(one.test.p_value));
  CHECK(bart::coverage_by_prediction({0.5}, {1}, false, 4, 0.9, 0.95).coverage == std::vector<double>{1});
  CHECK_THROWS(bart::coverage_by_prediction(u, {1, 2}, false, 2, 0.9, 0.95));
  CHECK_THROWS(bart::coverage_by_prediction(u, predicted, false, 0, 0.9, 0.95));
  CHECK_THROWS(bart::coverage_by_prediction(u, predicted, false, 2, 1, 0.95));

  // its level, and a noise that grows with the prediction under intervals that are right on the average
  bart::Rng rng(2);
  int rejected = 0, found = 0;
  for (int rep = 0; rep < 2000; rep++) {
    std::vector<double> right(200), wrong(200), of(200);
    for (int i = 0; i < 200; i++) {
      right[i] = rng.uniform();
      of[i] = rng.uniform();
      const double x = of[i] < 0.5 ? 0.6 * right[i] + 0.2 : right[i];
      wrong[i] = of[i] < 0.5 ? x : right[i] < 0.2 ? right[i] / 10 : right[i];
    }
    rejected += bart::coverage_by_prediction(right, of, false, 4, 0.9, 0.95).test.p_value < 0.05;
    found += bart::coverage_by_prediction(wrong, of, false, 4, 0.9, 0.95).test.p_value < 0.05;
  }
  CHECK(rejected > 70);
  CHECK(rejected < 130);
  CHECK(found > 1900);
}

TEST_CASE("the tests of uniformity and the coverage curve") {
  // by hand: x = 2 u - 1 = -0.5, 0.5, 0.8: sqrt(3) * 0.8 / sqrt(3) = 0.8
  const std::vector<double> u = {0.25, 0.75, 0.9};
  const bart::UniformityTests t = bart::uniformity_tests(u);
  CHECK_THAT(t.location.statistic, WithinRel(0.8, 1e-12));
  CHECK_THAT(t.spread.statistic, WithinRel(std::sqrt(5.0 / 3) * 0.5 * (3 * (0.25 + 0.25 + 0.64) - 3), 1e-12));
  CHECK_THAT(t.omnibus.statistic, WithinRel(t.location.statistic * t.location.statistic + t.spread.statistic * t.spread.statistic +
                                                t.skewness.statistic * t.skewness.statistic, 1e-12));
  const bart::CoverageCurve c = bart::coverage_curve(u, {0.4, 0.5, 0.9}, 0.95);
  CHECK(c.coverage[0] == 0);
  CHECK_THAT(c.coverage[1], WithinRel(2.0 / 3, 1e-12));
  CHECK(c.coverage[2] == 1);

  // their level, and what too narrow and too wide distributions look like
  bart::Rng rng(1);
  int rejected = 0;
  for (int rep = 0; rep < 2000; rep++) {
    std::vector<double> v(100);
    for (double& x : v) {
      x = rng.uniform();
    }
    rejected += bart::uniformity_tests(v).omnibus.p_value < 0.05;
  }
  CHECK(std::abs(rejected / 2000.0 - 0.05) < 0.02);
  std::vector<double> narrow(500), wide(500);
  for (int i = 0; i < 500; i++) {
    const double e = rng.gaussian();
    narrow[i] = bart::normal_cdf_unclamped(1.5 * e);
    wide[i] = bart::normal_cdf_unclamped(e / 1.5);
  }
  CHECK(bart::uniformity_tests(narrow).spread.statistic > 4);
  CHECK(bart::uniformity_tests(wide).spread.statistic < -4);
}

TEST_CASE("randomized integral transforms are uniform for the right discrete distribution and depend on the seed only") {
  bart::Rng rng(3);
  const int n = 4000;
  std::vector<double> y(n), means(n, 1.3);
  for (double& v : y) {  // Poisson(1.3) by inversion
    const double u = rng.uniform();
    v = 0;
    while (bart::count_scores({1.3}, {}, {v}, 1, 1).at_most[0] < u) {
      v++;
    }
  }
  const bart::PredictiveScores s = bart::count_scores(means, {}, y, 1, 2);
  const std::vector<double> u = bart::integral_transforms(s.below, s.at_most, 7);
  CHECK(u == bart::integral_transforms(s.below, s.at_most, 7));
  CHECK(u != bart::integral_transforms(s.below, s.at_most, 8));
  CHECK(bart::uniformity_tests(u).omnibus.p_value > 0.001);
  for (int i = 0; i < n; i++) {
    REQUIRE((u[i] >= s.below[i] && u[i] <= s.at_most[i]));
  }
}

TEST_CASE("replicates have the moments of their distributions") {
  const int n = 4, G = 20000;
  std::vector<double> means(static_cast<std::size_t>(n) * G), variances(G, 2.25);
  const double centers[n] = {0.4, 6, 11, 150};
  for (std::size_t k = 0; k < means.size(); k++) {
    means[k] = centers[k % n];
  }
  const auto moments = [&](const std::vector<double>& x, int i) {
    double sum = 0, squares = 0;
    for (int g = 0; g < G; g++) {
      sum += x[static_cast<std::size_t>(g) * n + i];
    }
    const double mean = sum / G;
    for (int g = 0; g < G; g++) {
      const double d = x[static_cast<std::size_t>(g) * n + i] - mean;
      squares += d * d;
    }
    return std::pair<double, double>(mean, squares / (G - 1));
  };
  const std::vector<double> normal = bart::normal_replicates(means, variances, n, G, false, G, 1);
  const std::vector<double> poisson = bart::count_replicates(means, {}, n, G, G, 2);
  const std::vector<double> negative_binomial = bart::count_replicates(means, std::vector<double>(G, 3.0), n, G, G + 1, 3);
  for (int i = 0; i < n; i++) {
    const double m = centers[i];
    const auto a = moments(normal, i), b = moments(poisson, i), c = moments(negative_binomial, i);
    CHECK_THAT(a.first, WithinAbs(m, 5 * 1.5 / std::sqrt(G)));
    CHECK_THAT(a.second, WithinRel(2.25, 0.06));
    CHECK_THAT(b.first, WithinAbs(m, 5 * std::sqrt(m / G)));
    CHECK_THAT(b.second, WithinRel(m, 0.08));
    CHECK_THAT(c.first, WithinAbs(m, 5 * std::sqrt((m + m * m / 3) / G)));
    CHECK_THAT(c.second, WithinRel(m + m * m / 3, 0.12));
  }
}

TEST_CASE("Poisson numbers have the Poisson distribution, on both sides of the change of method") {
  for (const double mean : {0.3, 9.9, 10.0, 40.0}) {
    bart::Rng rng(11);
    const int draws = 40000;
    std::vector<double> y(draws), means(draws, mean);
    for (double& v : y) {
      v = rng.poisson(mean);
    }
    const bart::PredictiveScores s = bart::count_scores(means, {}, y, 1, 4);
    CHECK(bart::uniformity_tests(bart::integral_transforms(s.below, s.at_most, 5)).omnibus.p_value > 0.001);
  }
}

TEST_CASE("the statistics of the columns") {
  const std::vector<double> x = {0, 1, 5, 0, 2, 2, 2, 2};  // R: var(c(0,1,5,0)) = 5.666667; its m3 / m2^1.5 = 1.004353
  using bart::SampleStatistic;
  CHECK(bart::statistic_of_columns(x.data(), 4, 2, SampleStatistic::mean) == std::vector<double>{1.5, 2});
  CHECK(bart::statistic_of_columns(x.data(), 4, 2, SampleStatistic::min) == std::vector<double>{0, 2});
  CHECK(bart::statistic_of_columns(x.data(), 4, 2, SampleStatistic::max) == std::vector<double>{5, 2});
  CHECK(bart::statistic_of_columns(x.data(), 4, 2, SampleStatistic::share_zeros) == std::vector<double>{0.5, 0});
  CHECK_THAT(bart::statistic_of_columns(x.data(), 4, 2, SampleStatistic::variance)[0], WithinRel(17.0 / 3, 1e-12));
  CHECK_THAT(bart::statistic_of_columns(x.data(), 4, 1, SampleStatistic::skewness)[0], WithinRel(9.0 / std::pow(4.25, 1.5), 1e-12));
  CHECK(std::isnan(bart::statistic_of_columns(x.data(), 4, 2, SampleStatistic::skewness)[1]));
}

namespace {
const std::vector<double> SURVIVAL_TIME = {2, 3, 3, 5, 5, 6, 7, 8, 8, 9, 11, 12}, SURVIVAL_SCORE = {1, 3, 2, 2, 5, 4, 4, 6, 3, 7, 8, 7};
const std::vector<int> SURVIVAL_EVENT = {1, 1, 0, 1, 1, 0, 1, 0, 1, 1, 0, 1};
}  // namespace

TEST_CASE("the concordance index is that of R's survival package (3.8.12), with ties in the times and the scores") {
  // concordance(Surv(time, event) ~ score): 38 concordant, 6 discordant, 2 tied; se: the jackknife over the same function
  const bart::Concordance c = bart::concordance_index(SURVIVAL_SCORE, SURVIVAL_TIME, SURVIVAL_EVENT);
  CHECK(c.pairs == 46);
  CHECK_THAT(c.estimate, WithinRel(0.847826086956522, 1e-13));
  CHECK_THAT(c.se, WithinRel(0.0871201795197049, 1e-12));
  CHECK(std::isnan(bart::concordance_index({1, 2}, {1, 2}, {0, 0}).estimate));
}

TEST_CASE("the concordance index counts every pair, as a double loop does") {
  bart::Rng rng(4);
  const int n = 150;
  std::vector<double> time(n), score(n);
  std::vector<int> event(n);
  for (int i = 0; i < n; i++) {
    time[i] = std::ceil(20 * rng.uniform());
    score[i] = std::ceil(12 * rng.uniform());
    event[i] = rng.uniform() < 0.6;
  }
  double pairs = 0, agreeing = 0;
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < n; j++) {
      if (event[i] == 1 && (time[j] > time[i] || (time[j] == time[i] && event[j] == 0))) {
        pairs++;
        agreeing += score[j] > score[i] ? 1 : score[j] == score[i] ? 0.5 : 0;
      }
    }
  }
  const bart::Concordance c = bart::concordance_index(score, time, event);
  CHECK(c.pairs == pairs);
  CHECK_THAT(c.estimate, WithinRel(agreeing / pairs, 1e-13));
}

TEST_CASE("Kaplan-Meier with log(-log) intervals is survfit's") {
  const bart::KaplanMeier k = bart::kaplan_meier(SURVIVAL_TIME, SURVIVAL_EVENT, {1, 3, 5, 8, 10}, 0.95);
  const double survival[] = {1, 0.833333333333333, 0.648148148148148, 0.432098765432099, 0.288065843621399};
  const double lower[] = {1, 0.4817149421953789, 0.3096622270171608, 0.1410104920796936, 0.0527639433690296};
  const double upper[] = {1, 0.955509365728065, 0.851797512335439, 0.698075655490163, 0.590664610280341};
  for (int j = 0; j < 5; j++) {
    CHECK_THAT(k.survival[j], WithinRel(survival[j], 1e-13));
    if (j > 0) {
      CHECK_THAT(k.lower[j], WithinRel(lower[j], 1e-9));
      CHECK_THAT(k.upper[j], WithinRel(upper[j], 1e-9));
    }
  }
  CHECK(k.at_risk == std::vector<int>{12, 11, 9, 5, 2});
  CHECK(std::isnan(k.lower[0]));
}

TEST_CASE("the Brier score with censoring weights is that of survival::brier") {
  const std::vector<double> at = {3, 5, 8, 10};
  const int n = 12;
  std::vector<double> predicted;
  for (const double t : at) {
    for (int i = 0; i < n; i++) {
      predicted.push_back(std::exp(-t / (5 + SURVIVAL_SCORE[i])));
    }
  }
  const bart::BrierCurve b = bart::survival_brier(predicted, SURVIVAL_TIME, SURVIVAL_EVENT, at);
  const double score[] = {0.133850933691112, 0.192807687247670, 0.180872476097033, 0.162961901259770};
  const double reference[] = {0.138888888888889, 0.228052126200274, 0.245389422344155, 0.205083913360091};
  for (int j = 0; j < 4; j++) {
    CHECK_THAT(b.score[j], WithinRel(score[j], 1e-12));
    CHECK_THAT(b.reference[j], WithinRel(reference[j], 1e-12));
  }
  CHECK_THAT(b.integrated, WithinRel(0.143178964384931, 1e-12));
  CHECK_THAT(b.integrated_reference, WithinRel(0.173591000694339, 1e-12));
  CHECK_THROWS(bart::survival_brier(predicted, SURVIVAL_TIME, SURVIVAL_EVENT, {5, 3, 8, 10}));
}

TEST_CASE("areas, groups, hazards and expected events by hand") {
  const std::vector<double> survival = {0.8, 0.5, 0.4, 0.5};  // two records at the times 1 and 3
  const std::vector<double> area = bart::survival_areas(survival, 2, {1, 3});
  CHECK_THAT(area[0], WithinRel(0.9 + 1.2, 1e-13));
  CHECK_THAT(area[1], WithinRel(0.75 + 1.0, 1e-13));
  CHECK(bart::score_groups({5, 1, 1, 1, 9, 7}, 3) == std::vector<int>{1, 0, 0, 0, 2, 2});
  CHECK(bart::score_groups({2, 2, 2}, 3) == std::vector<int>{0, 0, 0});
  const bart::CumulativeHazards h = bart::cumulative_hazards(survival, {2, 1});
  CHECK_THAT(h.hazard[0], WithinRel(0.2 + 0.5, 1e-13));
  CHECK_THAT(h.variance[0], WithinRel(0.16 + 0.25, 1e-13));
  CHECK_THAT(h.hazard[1], WithinRel(0.5, 1e-13));
  const bart::ObservedExpected e = bart::observed_expected({0, 0, 1}, 2, {1, 1, 0}, {0.5, 0.7, 0.2}, {0.3, 0.6, 0.2});
  CHECK(e.observed == std::vector<int>{2, 0});
  CHECK(e.size == std::vector<int>{2, 1});
  CHECK_THAT(e.test[0].statistic, WithinRel(0.8 / std::sqrt(0.9), 1e-13));
}

TEST_CASE("the balancing weights and the balance of the covariates") {
  const std::vector<double> z = {1, 1, 1, 0, 0, 0}, p = {0.5, 0.8, 0.6, 0.5, 0.2, 0.4};
  const std::vector<double> ate = bart::balancing_weights(p, z, bart::Estimand::ate), att = bart::balancing_weights(p, z, bart::Estimand::att),
                            atc = bart::balancing_weights(p, z, bart::Estimand::atc);
  CHECK_THAT(ate[1], WithinRel(1.25, 1e-14));
  CHECK_THAT(ate[4], WithinRel(1.25, 1e-14));
  CHECK_THAT(att[1], WithinRel(1.0, 1e-14));
  CHECK_THAT(att[4], WithinRel(0.25, 1e-14));
  CHECK_THAT(atc[1], WithinRel(0.25, 1e-14));
  CHECK_THAT(atc[4], WithinRel(1.0, 1e-14));
  CHECK_THROWS(bart::balancing_weights({0, 0.5}, {1, 0}, bart::Estimand::ate));
  const std::vector<double> x = {1, 2, 6, 0, 1, 2, 1, NaN, 3, 4, 4, 4};
  const std::vector<double> w = {1, 2, 1, 1, 1, 2};
  const bart::CovariateBalance b = bart::covariate_balance(bart::Columns(x.data(), 6, 2), z, w);
  CHECK_THAT(b.difference[0], WithinRel(2 / std::sqrt((7.0 + 1.0) / 2), 1e-13));  // means 3 and 1, variances 7 and 1
  CHECK_THAT(b.variance_ratio[0], WithinRel(7.0, 1e-13));
  CHECK_THAT(b.weighted_difference[0], WithinRel((2.75 - 1.25) / 2, 1e-13));
  // cov.wt(cbind(c(1, 2, 6)), c(1, 2, 1) / 4)$cov / cov.wt(cbind(0:2), c(1, 1, 2) / 4)$cov = 5.9 / 1.1
  CHECK_THAT(b.weighted_variance_ratio[0], WithinRel(5.9 / 1.1, 1e-12));
  CHECK_THAT(b.mean_treated[1], WithinRel(2.0, 1e-13));  // without the missing value
  CHECK(std::isnan(b.variance_ratio[1]));
  CHECK_THAT(b.effective_treated, WithinRel(16.0 / 6, 1e-13));
}

TEST_CASE("the tree of the errors finds the regions, sends missing values to their side and keeps the smallest size") {
  const int n = 200;
  bart::Rng rng(5);
  std::vector<double> x(2 * n), e(n);
  for (int i = 0; i < n; i++) {
    x[i] = rng.uniform();
    x[n + i] = i % 10 == 0 ? NaN : rng.uniform();
    e[i] = 0.3 * rng.gaussian() + (std::isnan(x[n + i]) || x[n + i] > 0.5 ? 2 : 0);
  }
  const bart::Columns columns(x.data(), n, 2);
  const bart::ErrorRegions r = bart::error_regions(columns, e, 1, 20, 99, 0.95, 1, 1);
  REQUIRE(r.tree.num_leaves == 2);
  const bart::ErrorTree::Node& root = r.tree.nodes[0];
  const std::vector<std::string> names = bart::region_names(r.tree, columns, {"a", "b"});  // the first leaf has the largest |z|: the one with the errors around 2
  CHECK(names[0] == "(b > " + bart::four_digits(root.value) + " or missing)");
  CHECK(names[1] == "b <= " + bart::four_digits(root.value));
  CHECK_THAT(r.upper[0] - r.mean[0], WithinRel(bart::student_t_quantile(0.975, r.size[0] - 1) * r.se[0], 1e-12));
  CHECK(root.column == 1);
  CHECK_THAT(root.value, WithinAbs(0.5, 0.05));
  CHECK_FALSE(root.missing_left);
  for (int i = 0; i < n; i++) {
    CHECK(r.tree.leaf_of_record[i] == (std::isnan(x[n + i]) || x[n + i] > root.value ? 0 : 1));
  }
  CHECK_THAT(r.test[0].p_value, WithinRel(0.01, 1e-12));
  const bart::ErrorRegions same = bart::error_regions(columns, e, 1, 20, 99, 0.95, 1, 4);  // the threads do not matter
  CHECK(same.test[0].p_value == r.test[0].p_value);
  const bart::ErrorRegions small = bart::error_regions(columns, e, 4, 45, 9, 0.95, 1, 2);
  for (const int size : small.size) {
    CHECK(size >= 45);
  }
  const bart::ErrorRegions one = bart::error_regions(columns, std::vector<double>(n, 1.0), 3, 10, 9, 0.95, 1, 1);
  CHECK(one.tree.num_leaves == 1);  // nothing to split
  CHECK(bart::region_names(one.tree, columns, {"a", "b"})[0] == "all records");
  CHECK(std::isnan(one.test[0].p_value));
}

TEST_CASE("the p-values of the regions allow for the search: their level is right") {
  bart::Rng rng(6);
  const int n = 60, reps = 400;
  int rejected = 0;
  std::vector<double> x(3 * n), e(n);
  for (int rep = 0; rep < reps; rep++) {
    for (double& v : x) {
      v = rng.uniform();
    }
    for (int i = 0; i < n; i++) {
      e[i] = rng.gaussian() * (0.2 + 2 * x[i]);  // variances that depend on the first column
    }
    const bart::ErrorRegions r = bart::error_regions(bart::Columns(x.data(), n, 3), e, 2, 8, 39, 0.95, rep, 1);
    double smallest = 1;
    for (const bart::CheckTest& t : r.test) {
      smallest = std::min(smallest, t.p_value);
    }
    rejected += smallest <= 0.05;
  }
  CHECK(std::abs(rejected / static_cast<double>(reps) - 0.05) < 0.04);
}

TEST_CASE("the dissimilarity to the training data by hand") {
  // one predictor, 0, 1, 2, 5, 6 with the standard deviation 2.588436; the distances between pairs have the mean 3.2; to the nearest: 1, 1, 1, 1, 1
  const std::vector<double> training = {0, 1, 2, 5, 6, 7, 7, 7, 7, 7}, fresh = {3, 9, NaN, 8};  // the second column is constant
  const bart::Dissimilarity d = bart::dissimilarity(bart::Columns(training.data(), 5, 2), bart::Columns(fresh.data(), 2, 2), {0.5, 0.5}, 2);
  CHECK_THAT(d.index[0], WithinRel(1 / 3.2, 1e-12));
  CHECK_THAT(d.index[1], WithinRel(3 / 3.2, 1e-12));
  CHECK(d.nearest == std::vector<int>{2, 4});
  CHECK_THAT(d.threshold, WithinRel(1 / 3.2, 1e-12));
  const std::vector<double> missing = {NaN, 7};
  const bart::Dissimilarity none = bart::dissimilarity(bart::Columns(training.data(), 5, 2), bart::Columns(missing.data(), 1, 2), {1, 1}, 1);
  CHECK(std::isnan(none.index[0]));
  CHECK(none.nearest[0] == -1);
  CHECK(none.flagged[0] == -1);
  CHECK(d.flagged == std::vector<int>{0, 1});
  CHECK(bart::outside_range(bart::Columns(training.data(), 5, 2), bart::Columns(fresh.data(), 2, 2)) == std::vector<int>{0, 1, 0, 1});
}

TEST_CASE("numbers of 4 digits in the names of the regions") {
  CHECK(bart::four_digits(0) == "0");
  CHECK(bart::four_digits(0.5) == "0.5");
  CHECK(bart::four_digits(0.31249) == "0.3125");
  CHECK(bart::four_digits(-12.3456) == "-12.35");
  CHECK(bart::four_digits(999.96) == "1000");
  CHECK(bart::four_digits(1000) == "1000");
  CHECK(bart::four_digits(123456) == "123500");
  CHECK(bart::four_digits(0.001) == "0.001");
  CHECK(bart::four_digits(0.00012346) == "0.0001235");
  CHECK(bart::four_digits(1.5e-7) == "1.5e-07");
  CHECK(bart::four_digits(2e10) == "2e+10");
}

TEST_CASE("the quantiles of the t distribution are R's qt") {
  CHECK_THAT(bart::student_t_quantile(0.975, 7), WithinRel(2.36462425159278, 1e-12));
  CHECK_THAT(bart::student_t_quantile(0.025, 30.5), WithinRel(-2.04086944519, 1e-10));
  CHECK(bart::student_t_quantile(0.5, 3) < 1e-12);
}

TEST_CASE("the predictive check, the log score, the histogram and the sensitivity by hand") {
  const bart::PredictiveCheck c = bart::predictive_check(3, {1, 2, 3, 4, 5}, 0.5);
  CHECK(c.mean == 3);
  CHECK(c.lower == 2);
  CHECK(c.upper == 4);
  CHECK(c.p_value == 1);
  CHECK_THAT(bart::predictive_check(4.5, {1, 2, 3, 4, 5}, 0.5).p_value, WithinRel(0.4, 1e-14));
  const bart::LogScore s = bart::log_score({-1, -2, -6});
  CHECK(s.sum == -9);
  CHECK_THAT(s.se, WithinRel(std::sqrt(3 * 7.0), 1e-14));  // sqrt(n var)
  CHECK(std::isnan(bart::log_score({1}).se));
  // qbinom(c(0.025, 0.975), 100, 0.1) = 5, 16
  std::vector<double> u(100, 0.05);
  u[0] = 1;
  const bart::Histogram h = bart::uniform_histogram(u, 10, 0.95);
  CHECK_THAT(h.density[0], WithinRel(9.9, 1e-12));
  CHECK_THAT(h.density[9], WithinRel(0.1, 1e-12));
  CHECK_THAT(h.lower, WithinRel(0.5, 1e-12));
  CHECK_THAT(h.upper, WithinRel(1.6, 1e-12));
  const bart::Sensitivity e = bart::confounding_sensitivity({-4, -3, -2, -1}, 2, 0.5);
  CHECK(e.bias_estimate == -2.5);
  CHECK_THAT(e.bias_interval, WithinRel(-1.75, 1e-12));
  CHECK_THAT(e.strength_interval, WithinRel(std::sqrt(0.875), 1e-12));
  CHECK(bart::confounding_sensitivity({-1, 0, 1}, 2, 0.5).bias_interval == 0);
  const bart::Overlap o = bart::propensity_overlap({0.2, 0.9, 0.5, 0.1, 0.4}, {1, 1, 1, 0, 0});
  CHECK(o.treated.outside == 2);
  CHECK(o.control.outside == 1);
  CHECK(o.treated.median == 0.5);
}

TEST_CASE("held-out predictions do not depend on the threads, and are those of a model of the other folds") {
  const int n = 60, p = 2;
  bart::Rng rng(8);
  std::vector<double> x(n * p), y(n);
  std::vector<int> fold(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 3 * x[i] + 0.3 * rng.gaussian();
    fold[i] = i % 3 + 1;
  }
  bart::HeldOutData data;
  data.x = std::make_shared<const bart::Predictors>(x, n, p);
  data.y = y;
  bart::ModelSpec spec;
  spec.settings.num_trees = 10;
  spec.settings.num_burn_in = 30;
  spec.settings.chisq_quantile = bart::chisq_quantile(0.1, 3);
  spec.num_samples = 40;
  bart::HeldOutOptions o;
  o.fold = fold;
  o.num_folds = 3;
  o.seed = 5;
  o.num_replicates = 10;
  const bart::HeldOut a = bart::held_out(spec, data, o, 1, nullptr), b = bart::held_out(spec, data, o, 4, nullptr);
  CHECK(a.mean == b.mean);
  CHECK(a.scores.ln_density == b.scores.ln_density);
  CHECK(a.replicates == b.replicates);
  CHECK(a.replicates.size() == static_cast<std::size_t>(n * 10));
  double error = 0, total = 0;
  for (int i = 0; i < n; i++) {
    error += (y[i] - a.mean[i]) * (y[i] - a.mean[i]);
    total += (y[i] - 1.5) * (y[i] - 1.5);
  }
  CHECK(error < total / 2);
  // the responses of a fold do not touch its own predictions
  for (int i = 0; i < n; i++) {
    data.y[i] += fold[i] == 2 ? 100 * i : 0;
  }
  const bart::HeldOut c = bart::held_out(spec, data, o, 2, nullptr);
  for (int i = 0; i < n; i++) {
    CHECK((c.mean[i] == a.mean[i]) == (fold[i] == 2));
  }
  // random intercepts: a group that is only in the held-out fold is a new one
  data.y = y;
  data.parts.num_groups = 3;
  for (int i = 0; i < n; i++) {
    data.parts.group.push_back(fold[i] - 1);
  }
  const bart::HeldOut g = bart::held_out(spec, data, o, 2, nullptr);
  CHECK(std::isfinite(g.scores.ln_density[0]));
  o.fold[0] = 4;
  CHECK_THROWS(bart::held_out(spec, data, o, 2, nullptr));
}

TEST_CASE("the times at which survival is compared, and the steps of discrete-time curves") {
  const std::vector<double> time = {1, 2, 3, 4, 5, 6, 7, 8, 9, 10};
  const std::vector<int> event = {1, 0, 1, 1, 1, 1, 1, 1, 1, 1};
  CHECK(bart::times_to_check({}, time, event) == std::vector<double>{1, 3, 4, 5, 6, 7, 8, 9});
  CHECK(bart::times_to_check({}, time, event, 2) == std::vector<double>{5, 9});
  CHECK(bart::times_to_check({2, 5, 20}, time, event) == std::vector<double>{2, 5});
  CHECK(bart::times_to_check({20}, time, event) == std::vector<double>{20});
  const bart::HeldOut d = bart::discrete_survival({0.8, 0.4}, {1, 3}, {2}, {0.5, 1, 2.9, 7});  // one record; its time moves up to 3
  CHECK(d.survival == std::vector<double>{1, 0.8, 0.8, 0.4});
  CHECK_THAT(d.cumulative_hazard[0], WithinRel(0.7, 1e-14));
}

namespace {

// The covariance of the three statistics over new data simulated from the posterior itself: a draw g, then a response of every record given g. Against joint_covariance()
template <class Simulate, class Score>
void check_joint_covariance(int n, int G, Simulate simulate, Score score) {
  bart::Rng rng(11);
  const int reps = 6000;
  double sums[9] = {}, means[3] = {};
  int rejected = 0, rejected_if_independent = 0;
  const std::vector<double> covariance = score(simulate(0, rng), true).covariance;
  REQUIRE(covariance.size() == 9);
  for (int r = 0; r < reps; r++) {
    const bart::PredictiveScores s = score(simulate(static_cast<int>(rng.uniform() * G), rng), false);
    CHECK(s.covariance.empty());
    const std::vector<double> u = bart::integral_transforms(s.below, s.at_most, r);
    const bart::UniformityTests t = bart::uniformity_tests(u);
    const double z[3] = {t.location.statistic, t.spread.statistic, t.skewness.statistic};
    for (int k = 0; k < 3; k++) {
      means[k] += z[k] / reps;
      for (int l = 0; l < 3; l++) {
        sums[3 * k + l] += z[k] * z[l] / reps;
      }
    }
    const bart::UniformityTests joint = bart::uniformity_tests(u, covariance);
    CHECK_THAT(joint.spread.statistic, WithinRel(t.spread.statistic / std::sqrt(covariance[4]), 1e-10));
    rejected += joint.omnibus.p_value < 0.05;
    rejected_if_independent += t.omnibus.p_value < 0.05;
  }
  for (int k = 0; k < 3; k++) {
    CHECK_THAT(means[k], WithinAbs(0, 0.1));
    for (int l = 0; l < 3; l++) {
      CHECK_THAT(sums[3 * k + l], WithinAbs(covariance[3 * k + l], 0.07 * std::sqrt(covariance[4 * k] * covariance[4 * l])));
    }
  }
  CHECK(covariance[0] > 1.3);  // the shared errors of these posteriors matter
  CHECK(rejected < 0.075 * reps);
  CHECK(rejected_if_independent > 0.08 * reps);
}

}  // namespace

TEST_CASE("the joint covariance of the statistics is that of new data from the posterior") {
  const int n = 30, G = 200;
  const std::size_t size = static_cast<std::size_t>(n) * G;
  bart::Rng rng(5);
  // every draw has a shift and a noise that all records share, and a part of each record
  std::vector<double> means(size), variances(G), counts(size), dispersion(G), positive(size);
  for (int g = 0; g < G; g++) {
    const double shift = 0.15 * rng.gaussian();
    variances[g] = std::exp(0.3 * rng.gaussian());
    dispersion[g] = 3 * std::exp(0.3 * rng.gaussian());
    for (int i = 0; i < n; i++) {
      const std::size_t k = static_cast<std::size_t>(g) * n + i;
      const double f = i / 10.0 + shift + 0.2 * rng.gaussian();
      means[k] = f;
      counts[k] = std::exp(f / 2 + shift);
      positive[k] = bart::normal_cdf_unclamped(f - 1 + 2 * shift);
    }
  }
  const auto at = [n](int g, int i) { return static_cast<std::size_t>(g) * n + i; };
  SECTION("normal") {
    check_joint_covariance(n, G, [&](int g, bart::Rng& r) {
      std::vector<double> y(n);
      for (int i = 0; i < n; i++) {
        y[i] = r.normal(means[at(g, i)], variances[g]);
      }
      return y;
    }, [&](const std::vector<double>& y, bool joint) { return bart::normal_scores(means, variances, y, {}, G, 1, joint); });
    const std::vector<double> y(n, 1);
    CHECK(bart::normal_scores(means, variances, y, {}, G, 1, true).covariance == bart::normal_scores(means, variances, y, {}, G, 3, true).covariance);
    // all censored: nothing depends on the draw
    const std::vector<double> censored = bart::normal_scores(means, variances, y, std::vector<double>(n, INF), G, 1, true).covariance;
    CHECK(censored == std::vector<double>{1, 0, 0, 0, 1, 0, 0, 0, 1});
  }
  SECTION("counts") {
    for (const bool negative_binomial : {false, true}) {
      const std::vector<double> kappa = negative_binomial ? dispersion : std::vector<double>();
      check_joint_covariance(n, G, [&](int g, bart::Rng& r) {
        std::vector<double> y(n);
        for (int i = 0; i < n; i++) {
          y[i] = r.poisson(negative_binomial ? counts[at(g, i)] * r.std_gamma(dispersion[g]) / dispersion[g] : counts[at(g, i)]);
        }
        return y;
      }, [&](const std::vector<double>& y, bool joint) { return bart::count_scores(counts, kappa, y, G, 1, joint); });
    }
  }
  SECTION("hurdle") {
    for (const bool log_scale : {true, false}) {
      check_joint_covariance(n, G, [&](int g, bart::Rng& r) {
        std::vector<double> y(n);
        for (int i = 0; i < n; i++) {
          const double v = r.normal(means[at(g, i)], variances[g]);
          y[i] = r.uniform() < positive[at(g, i)] ? (log_scale ? std::exp(v) : v) : 0;
        }
        return y;
      }, [&](const std::vector<double>& y, bool joint) { return bart::hurdle_scores(positive, means, variances, log_scale, y, 1, joint); });
    }
  }
  SECTION("outcomes of 0 and 1") {
    bart::Rng r(12);
    std::vector<double> p(n, 0);
    for (int g = 0; g < G; g++) {
      for (int i = 0; i < n; i++) {
        p[i] += positive[at(g, i)] / G;
      }
    }
    double location = 0, spread = 0, independent = 0;
    const int reps = 6000;
    for (int rep = 0; rep < reps; rep++) {
      const int g = static_cast<int>(r.uniform() * G);
      std::vector<double> y(n);
      for (int i = 0; i < n; i++) {
        y[i] = r.uniform() < positive[at(g, i)] ? 1 : 0;
      }
      const bart::ProbabilityCalibration c = bart::probability_calibration(p.data(), y.data(), n, 5, 0.95, positive.data(), G);
      location += c.location.statistic * c.location.statistic / reps;
      spread += c.spread.statistic * c.spread.statistic / reps;
      const double z = bart::probability_calibration(p.data(), y.data(), n, 5, 0.95).location.statistic;
      independent += z * z / reps;
    }
    CHECK_THAT(location, WithinAbs(1, 0.07));
    CHECK_THAT(spread, WithinAbs(1, 0.07));
    CHECK(independent > 1.3);
  }
}
