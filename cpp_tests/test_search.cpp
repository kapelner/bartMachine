#include "bart_core.h"

#include "bart_rng.h"
#include "bart_search.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>
#include <set>

// The searches for hyperparameters, on functions whose minimum is known

namespace {

using bart::SearchMethod;
using bart::SearchRange;
using Scale = bart::SearchRange::Scale;

const std::vector<SearchRange> RANGES = {{1, 5, Scale::log}, {3, 10, Scale::log}, {0.75, 0.99, Scale::log_complement}, {0.3, 0.95}, {50, 200, Scale::log, true}};

// Smallest (0.9) near k = 2.5, alpha = 0.7; the other three matter little or not at all. Short chains add a bias and noise.
double smooth(const std::vector<double>& x) {
  const double a = std::log(x[0] / 2.5), b = x[3] - 0.7, c = std::log(x[4] / 120.0);
  return 0.9 + 0.3 * a * a + 0.5 * b * b + 0.01 * c * c;
}

}  // namespace

TEST_CASE("ranges give their ends, stay inside and are inverted by share_of") {
  for (const SearchRange& r : RANGES) {
    CHECK(r.at(0) == r.low);
    CHECK(r.at(1) == r.high);
    double before = r.low;
    for (int i = 0; i <= 100; i++) {
      const double x = r.at(i / 100.0);
      CHECK((x >= before && x <= r.high));
      CHECK(std::fabs(r.share_of(x) - i / 100.0) < 0.02);
      before = x;
    }
  }
  CHECK(SearchRange{2, 2}.at(0.4) == 2);
  CHECK(SearchRange{2, 2}.share_of(2) == 0);
  CHECK(SearchRange{1, 5, Scale::log}.at(0.5) == 2.24);
  CHECK(RANGES[4].at(0.5) == 100);
}

TEST_CASE("every search respects the budget, the ranges and the seed, and tries no point twice at one length") {
  for (const SearchMethod method : {SearchMethod::random, SearchMethod::halving, SearchMethod::bayesian}) {
    for (const int budget : {1, 2, 7, 18}) {
      double work = 0;
      const auto objective = [&](const std::vector<std::vector<double>>& points, double share) {
        work += points.size() * share;
        std::vector<double> out;
        for (const auto& p : points) {
          out.push_back(smooth(p));
        }
        return out;
      };
      const auto trials = bart::search(method, RANGES, budget, 3, objective), again = bart::search(method, RANGES, budget, 3, objective),
                 other = bart::search(method, RANGES, budget, 4, objective);
      CHECK(work / 3 <= std::max(3, budget + 1) + 1e-9);
      std::set<std::pair<double, std::vector<double>>> seen;
      REQUIRE(trials.size() == again.size());
      for (std::size_t i = 0; i < trials.size(); i++) {
        CHECK(trials[i].point == again[i].point);
        CHECK(seen.insert({trials[i].share, trials[i].point}).second);
        for (std::size_t j = 0; j < RANGES.size(); j++) {
          CHECK((trials[i].point[j] >= RANGES[j].low && trials[i].point[j] <= RANGES[j].high));
        }
      }
      CHECK(trials[0].point != other[0].point);
      const int best = bart::best_trial(trials);
      REQUIRE(best >= 0);
      CHECK(trials[best].share == 1);
    }
  }
}

TEST_CASE("halving keeps the best third of every round") {
  const auto trials = bart::search(SearchMethod::halving, RANGES, 18, 5, [](const std::vector<std::vector<double>>& points, double) {
    std::vector<double> out;
    for (const auto& p : points) {
      out.push_back(smooth(p));
    }
    return out;
  });
  std::vector<int> sizes(4);
  std::vector<double> largest_kept(4, -1), errors[4];
  for (const bart::Trial& t : trials) {
    sizes[t.round]++;
    errors[t.round].push_back(t.error);
  }
  CHECK(sizes == std::vector<int>{0, 54, 18, 6});
  for (int r = 1; r < 3; r++) {
    std::sort(errors[r].begin(), errors[r].end());
    CHECK(*std::max_element(errors[r + 1].begin(), errors[r + 1].end()) == errors[r][sizes[r + 1] - 1]);
  }
}

TEST_CASE("the Gaussian process interpolates, knows where it was and finds the noise") {
  bart::Rng rng(2);
  std::vector<double> x, y, noisy;
  const auto f = [](double a, double b) { return std::sin(4 * a) + b; };
  for (int i = 0; i < 40; i++) {
    const double a = rng.uniform(), b = rng.uniform();
    x.insert(x.end(), {a, b});
    y.push_back(5 + f(a, b));
    noisy.push_back(5 + f(a, b) + 0.3 * rng.gaussian());
  }
  const bart::GaussianProcess exact(x, 2, y), rough(x, 2, noisy);
  double worst = 0;
  for (int i = 0; i < 50; i++) {
    const double at[] = {0.1 + 0.8 * rng.uniform(), 0.1 + 0.8 * rng.uniform()};
    worst = std::max(worst, std::fabs(exact.predict(at).mean - 5 - f(at[0], at[1])));
  }
  CHECK(worst < 0.1);
  CHECK(exact.noise_sd() < 0.08);
  CHECK((rough.noise_sd() > 0.15 && rough.noise_sd() < 0.45));
  const double far[] = {3, 3};
  CHECK(exact.predict(far).sd > 5 * exact.predict(&x[0]).sd);
  bart::GaussianProcess more = exact;
  const double near[] = {1.4, 1.4};
  more.believe(near);
  CHECK(more.predict(near).sd < 0.5 * exact.predict(near).sd);
  CHECK(std::fabs(more.predict(near).mean - exact.predict(near).mean) < 1e-6);
  // a constant function, a single point
  CHECK(std::fabs(bart::GaussianProcess(x, 2, std::vector<double>(40, 7.0)).predict(far).mean - 7) < 1e-6);
  CHECK(std::isfinite(bart::GaussianProcess({0.5}, 1, {2.0}).predict(far).mean));
}

TEST_CASE("the Bayesian search does better than the random one on a smooth function with noise") {
  double excess[2] = {0, 0};
  const int runs = 40;
  for (int run = 0; run < runs; run++) {
    for (int m = 0; m < 2; m++) {
      bart::Rng rng(100 + run);
      const auto trials = bart::search(m == 0 ? SearchMethod::random : SearchMethod::bayesian, RANGES, 24, run,
                                       [&](const std::vector<std::vector<double>>& points, double) {
                                         std::vector<double> out;
                                         for (const auto& p : points) {
                                           out.push_back(smooth(p) * (1 + 0.005 * rng.gaussian()));
                                         }
                                         return out;
                                       });
      excess[m] += (smooth(trials[bart::best_trial(trials)].point) - 0.9) / runs;
    }
  }
  INFO("random " << excess[0] << ", Bayesian " << excess[1]);
  CHECK(excess[1] < 0.6 * excess[0]);
}

TEST_CASE("undefined errors, fixed ranges and few possible values") {
  const std::vector<SearchRange> few = {{2, 2}, {5, 9, Scale::linear, true}};
  for (const SearchMethod method : {SearchMethod::random, SearchMethod::halving, SearchMethod::bayesian}) {
    const auto all = bart::search(method, few, 30, 1, [](const std::vector<std::vector<double>>& points, double) {
      std::vector<double> out;
      for (const auto& p : points) {
        out.push_back(p[1] == 6 ? bart::NaN : p[1]);
      }
      return out;
    });
    CHECK(all[bart::best_trial(all)].point[1] == 5);
    const auto none = bart::search(method, RANGES, 6, 1, [](const std::vector<std::vector<double>>& points, double) {
      return std::vector<double>(points.size(), bart::NaN);
    });
    CHECK(bart::best_trial(none) == -1);
    const auto one = bart::search(method, {{2, 2}}, 6, 1, [](const std::vector<std::vector<double>>&, double) { return std::vector<double>{1.0}; });
    CHECK(one.size() == 1);
    CHECK_THROWS(bart::search(method, {{3, 2}}, 6, 1, nullptr));
    CHECK_THROWS(bart::search(method, {{0, 2, Scale::log}}, 6, 1, nullptr));
    CHECK_THROWS(bart::search(method, RANGES, 0, 1, nullptr));
  }
}
