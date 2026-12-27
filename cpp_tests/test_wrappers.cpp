#include "bart_core.h"

#include "bart_data.h"
#include "bart_elementary.h"
#include "bart_options.h"
#include "bart_wrappers.h"

#include "catch_amalgamated.hpp"

#include <cmath>
#include <vector>

TEST_CASE("survival records: one per grid time at risk, the event code at the last") {
  const std::vector<int> last = {3, 1, 2}, status = {1, 0, 2};
  const bart::PersonTime p = bart::expand_survival(last.data(), status.data(), 3);
  CHECK(p.subject == std::vector<int>{0, 0, 0, 1, 2, 2});
  CHECK(p.time == std::vector<int>{1, 2, 3, 1, 1, 2});
  CHECK(p.y == std::vector<int>{0, 0, 1, 0, 0, 2});
  const std::vector<int> bad = {0};
  CHECK_THROWS(bart::expand_survival(bad.data(), status.data(), 1));
}

TEST_CASE("recurrent records: the number of earlier events and the time since the last") {
  const std::vector<double> grid = {1, 2, 4, 5};
  const std::vector<int> end = {4, 2}, offsets = {0, 2, 2}, events = {1, 3};
  const bart::PersonTime p = bart::expand_recurrent(end.data(), offsets.data(), events.data(), 2, grid.data());
  CHECK(p.subject == std::vector<int>{0, 0, 0, 0, 1, 1});
  CHECK(p.y == std::vector<int>{1, 0, 1, 0, 0, 0});
  CHECK(p.num_previous == std::vector<int>{0, 1, 1, 2, 0, 0});
  CHECK(p.time_since == std::vector<double>{1, 1, 3, 1, 1, 2});
  const std::vector<int> late = {5};  // an event after the end of follow-up
  const std::vector<int> one = {0, 1};
  CHECK_THROWS(bart::expand_recurrent(end.data(), one.data(), late.data(), 1, grid.data()));
}

TEST_CASE("event curves: survival, incidence, median and restricted mean from the conditional probabilities") {
  // one subject, K = 3 grid times, G = 2 draws; two competing events
  const std::vector<double> grid = {1, 2, 4};
  const std::vector<double> q1 = {0.1, 0.2, 0.5, /* draw 2 */ 0.3, 0.3, 0.3};
  const std::vector<double> q2 = {0.5, 0.0, 0.0, /* draw 2 */ 0.0, 0.0, 0.0};
  const bart::EventCurves one = bart::event_curves({q1.data()}, 1, 3, 2, grid.data(), 4, 0.95);
  // draw 1: S = 0.9, 0.72, 0.36; draw 2: 0.7, 0.49, 0.343
  CHECK(one.survival_mean[0] == Catch::Approx((0.9 + 0.7) / 2));
  CHECK(one.survival_mean[2] == Catch::Approx((0.36 + 0.343) / 2));
  CHECK(one.median[0] == 4);  // first S <= 1/2: t_3
  CHECK(one.median[1] == 2);
  CHECK(one.rmst[0] == Catch::Approx(1 * 1 + 0.9 * 1 + 0.72 * 2));
  CHECK(one.rmst[1] == Catch::Approx(1 + 0.7 + 0.49 * 2));
  CHECK(one.average_hazard[0] == Catch::Approx(0.1));
  const bart::EventCurves never = bart::event_curves({q2.data()}, 1, 3, 2, grid.data(), 3, 0.95);
  CHECK(std::isinf(never.median[1]));
  CHECK(never.rmst[1] == Catch::Approx(3));  // the horizon: S = 1 throughout
  const bart::EventCurves both = bart::event_curves({q1.data(), q2.data()}, 1, 3, 2, grid.data(), 4, 0.95);
  // draw 1: at t_1, h_1 = 0.1, h_2 = 0.9 * 0.5 = 0.45, S = 0.45; F_1(t_3) = 0.1 + 0.45 * 0.2 + 0.36 * 0.5
  const double s1 = 0.45, s2 = s1 * 0.8, f1 = 0.1 + s1 * 0.2 + s2 * 0.5, s3 = s2 * 0.5;
  CHECK(both.average_survival[2] == Catch::Approx(s3));
  CHECK(both.average_incidence[2] == Catch::Approx(f1));  // event 1, draw 1, t_3
  CHECK(both.average_incidence[2 * 3 + 0] == Catch::Approx(0.45));  // event 2 (column G = 2), draw 1, t_1
  // the probabilities add up: S + F_1 + F_2 = 1
  CHECK(both.average_survival[2] + both.average_incidence[2] + both.average_incidence[2 * 3 + 2] == Catch::Approx(1));
}

TEST_CASE("running sums within subjects") {
  // 3 records (2 of subject 0, 1 of subject 1), 2 draws
  const std::vector<double> draws = {0.1, 0.2, 0.3, 0.5, 0.0, 0.1};
  const std::vector<int> offsets = {0, 2, 3};
  const bart::RunningSums s = bart::running_sums(draws.data(), 3, 2, offsets.data(), 2, 0.9);
  CHECK(s.mean[0] == Catch::Approx(0.3));
  CHECK(s.mean[1] == Catch::Approx((0.3 + 0.5) / 2));
  CHECK(s.total == std::vector<double>{0.1 + 0.2, 0.3, 0.5 + 0.0, 0.1});
}

TEST_CASE("hurdle draws: the mean is exact, the predictive draws are seeded and have the right zeros and logs") {
  const int n = 2, G = 20000;
  std::vector<double> p(n * G), mu(n * G), sigsqs(G, 0.25);
  for (int g = 0; g < G; g++) {
    p[g * n] = 0.3;
    p[g * n + 1] = 1.0;
    mu[g * n] = 1.0;
    mu[g * n + 1] = -1.0;
  }
  const bart::HurdleDraws a = bart::hurdle_draws(p.data(), mu.data(), sigsqs.data(), n, G, true, 7);
  const bart::HurdleDraws b = bart::hurdle_draws(p.data(), mu.data(), sigsqs.data(), n, G, true, 7);
  CHECK(a.predictive == b.predictive);
  CHECK(a.mean[0] == Catch::Approx(0.3 * std::exp(1.125)));
  int zeros = 0;
  double mean_log = 0;
  for (int g = 0; g < G; g++) {
    zeros += a.predictive[g * n] == 0;
    CHECK(a.predictive[g * n + 1] > 0);
    mean_log += bart::portable_log(a.predictive[g * n + 1]) / G;
  }
  CHECK(zeros / static_cast<double>(G) == Catch::Approx(0.7).margin(0.02));
  CHECK(mean_log == Catch::Approx(-1).margin(0.02));
}

// ---------------------------------------------------------------------------------------------------------------------
// The entry points, on small data

#include "bart_rng.h"

namespace {

struct Data {
  int n;
  std::vector<double> x1, x2;
  std::vector<bart::DataColumn> columns() const {
    bart::DataColumn a, b;
    a.name = "x1";
    a.numbers = x1.data();
    b.name = "x2";
    b.numbers = x2.data();
    return {a, b};
  }
  explicit Data(int n, std::int32_t seed = 3) : n(n), x1(n), x2(n) {
    bart::Rng rng(seed);
    for (int i = 0; i < n; i++) {
      x1[i] = rng.uniform();
      x2[i] = rng.uniform();
    }
  }
};

template <class O>
O small_options() {
  O o;
  o.num_trees = 10;
  o.num_burn_in = 50;
  o.num_samples = 100;
  o.num_chains = 2;
  o.has_seed = true;
  o.seed = 7;
  return o;
}

std::vector<double> predicted(const bart::FittedModel& m, const std::vector<double>& x, int n) {
  std::vector<double> draws(static_cast<std::size_t>(n) * m.spec.num_samples);
  bart::predict(m.view(), m.result.scale, x.data(), n, 1, draws.data(), nullptr);
  return draws;
}

}  // namespace

TEST_CASE("time grid: all distinct times, or type-1 quantiles, and the positions moved up") {
  const std::vector<double> t = {3, 1, 2, 2, 5, 4, 4, 6};
  const bart::TimeGrid all = bart::time_grid(t, 0);
  CHECK(all.times == std::vector<double>{1, 2, 3, 4, 5, 6});
  CHECK(all.position == std::vector<int>{3, 1, 2, 2, 5, 4, 4, 6});
  const bart::TimeGrid q = bart::time_grid(t, 4);  // R: quantile(t, 1:4 / 4, type = 1) = 2, 3, 4, 6
  CHECK(q.times == std::vector<double>{2, 3, 4, 6});
  CHECK(q.position == std::vector<int>{2, 1, 1, 1, 4, 3, 3, 4});
  CHECK_THROWS(bart::time_grid({0, 1}, 0));
}

TEST_CASE("causal: the effects are differences of the outcome model's draws, the averages their means") {
  const Data d(120);
  std::vector<double> z(d.n), y(d.n);
  for (int i = 0; i < d.n; i++) {
    z[i] = d.x1[i] > 0.4;
    y[i] = d.x1[i] + 2 * z[i] + 0.1 * d.x2[i];
  }
  bart::CausalOptions o = small_options<bart::CausalOptions>();
  const bart::CausalFit f = bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 2, nullptr);
  CHECK(f.has_propensity_model);
  CHECK(f.outcome.p == 4);  // x1, x2, treatment, propensity_score
  const int G = 100;
  std::vector<double> x0(static_cast<std::size_t>(d.n) * 4), x1;
  for (int i = 0; i < d.n; i++) {
    x0[i] = d.x1[i];
    x0[d.n + i] = d.x2[i];
    x0[2 * d.n + i] = 0;
    x0[3 * d.n + i] = f.propensity[i];
  }
  x1 = x0;
  std::fill(x1.begin() + 2 * d.n, x1.begin() + 3 * d.n, 1.0);
  const std::vector<double> f0 = predicted(f.outcome, x0, d.n), f1 = predicted(f.outcome, x1, d.n);
  for (std::size_t k = 0; k < f0.size(); k++) {
    REQUIRE(f.effects.cate_draws[k] == f1[k] - f0[k]);
  }
  double ate = 0;
  for (int i = 0; i < d.n; i++) {
    ate += f.effects.cate_draws[i];  // draw 0
  }
  CHECK(f.ate_draws[0] == Catch::Approx(ate / d.n));
  CHECK(f.estimates[0] == Catch::Approx(2).margin(0.5));
  CHECK(f.num_averaged == std::vector<int>{d.n, static_cast<int>(std::count(z.begin(), z.end(), 1.0)), static_cast<int>(std::count(z.begin(), z.end(), 0.0))});
  // seeded, and the same at the units through causal_effects
  const bart::CausalFit again = bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 1, nullptr);
  CHECK(again.ate_draws == f.ate_draws);
  const bart::ModelView outcome = bart::view_of(f.outcome), propensity = bart::view_of(f.propensity_model);
  const bart::CausalEffects at_units = bart::causal_effects(outcome, &propensity, nullptr, f.features, d.columns(), d.n, 0.95, 2);
  CHECK(at_units.cate_draws == f.effects.cate_draws);
  CHECK(G == f.outcome.spec.num_samples);
  // a strict overlap rule flags units, which leave the averages
  o.overlap_cut = 0;
  o.exclude_flagged = true;
  const bart::CausalFit strict = bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 2, nullptr);
  CHECK(strict.num_flagged > 0);
  CHECK(strict.num_averaged[0] == d.n - strict.num_flagged);
  // errors
  std::vector<double> all_treated(d.n, 1.0);
  CHECK_THROWS(bart::fit_causal(d.columns(), d.n, all_treated.data(), y.data(), o, 1, nullptr));
}

TEST_CASE("survival and competing risks: records, one model per event, curves that agree with event_curves") {
  const Data d(80);
  std::vector<double> time(d.n);
  std::vector<int> event(d.n), cause(d.n);
  bart::Rng rng(5);
  for (int i = 0; i < d.n; i++) {
    time[i] = 1 + static_cast<int>(10 * rng.uniform() * (1.5 - d.x1[i]));
    event[i] = rng.uniform() < 0.7;
    cause[i] = event[i] == 0 ? 0 : (d.x2[i] > 0.5 ? 1 : 2);
  }
  bart::EventOptions o = small_options<bart::EventOptions>();
  o.num_time_points = 6;
  const bart::EventFit f = bart::fit_events(d.columns(), d.n, time.data(), event.data(), o, 2, nullptr);
  CHECK(f.models.size() == 1);
  CHECK(f.times.size() <= 6);
  CHECK(f.models[0].p == 3);
  std::size_t records = 0;
  const std::vector<int> position = bart::grid_positions(f.times, time.data(), d.n);
  for (const int p : position) {
    records += p;
  }
  CHECK(f.records.y.size() == records);
  const int K = static_cast<int>(f.times.size()), G = 100;
  const std::vector<bart::ModelView> views = {bart::view_of(f.models[0])};
  const bart::EventCurves at = bart::event_curves_at(views, f.features, f.times, d.columns(), 3, bart::NaN, 0.9, 2);
  // by hand: the draws at every grid time of the first 3 subjects, then event_curves
  std::vector<double> x(static_cast<std::size_t>(3) * K * 3);
  for (int i = 0; i < 3; i++) {
    for (int j = 0; j < K; j++) {
      const int r = i * K + j;
      x[r] = d.x1[i];
      x[3 * K + r] = d.x2[i];
      x[6 * K + r] = f.times[j];
    }
  }
  const std::vector<double> q = predicted(f.models[0], x, 3 * K);
  const bart::EventCurves by_hand = bart::event_curves({q.data()}, 3, K, G, f.times.data(), f.times.back(), 0.9);
  CHECK(at.survival_mean == by_hand.survival_mean);
  CHECK(at.rmst == by_hand.rmst);
  // the average RMST: the plain double sum over the subjects in order, divided by their number
  REQUIRE(at.average_rmst.size() == static_cast<std::size_t>(G));
  for (int g = 0; g < G; g++) {
    double sum = 0;
    for (int i = 0; i < 3; i++) {
      sum += at.rmst[static_cast<std::size_t>(g) * 3 + i];
    }
    CHECK(at.average_rmst[g] == sum / 3);
  }
  CHECK(at.average_rmst == by_hand.average_rmst);
  CHECK(at.median_estimate == by_hand.median_estimate);
  // the same rows on both sides: a ratio of 1
  const bart::HazardRatio one = bart::hazard_ratio(views, f.features, f.times, d.columns(), d.n, d.columns(), d.n, 1, 0.9, 2);
  for (const double r : one.mean) {
    CHECK(r == Catch::Approx(1));
  }
  // competing risks: model 2 sees the records without an event of type 1
  const bart::EventFit risks = bart::fit_events(d.columns(), d.n, time.data(), cause.data(), o, 2, nullptr);
  REQUIRE(risks.models.size() == 2);
  const long long without_1 = static_cast<long long>(risks.records.y.size()) - std::count(risks.records.y.begin(), risks.records.y.end(), 1);
  CHECK(risks.models[1].result.forest.tree_start.size() > 1);
  CHECK(without_1 < static_cast<long long>(risks.records.y.size()));
  const bart::EventCurves c = bart::event_curves_at({bart::view_of(risks.models[0]), bart::view_of(risks.models[1])}, risks.features, risks.times,
                                                    d.columns(), 4, bart::NaN, 0.9, 1);
  const std::size_t R = static_cast<std::size_t>(4) * risks.times.size();
  for (std::size_t r = 0; r < R; r++) {
    CHECK(c.survival_mean[r] + c.incidence_mean[r] + c.incidence_mean[R + r] == Catch::Approx(1));
  }
}

TEST_CASE("recurrent events: the records carry the history, and the expected events are the sums of the intensities") {
  const Data d(60);
  std::vector<double> end(d.n), times;
  std::vector<int> offsets = {0};
  bart::Rng rng(9);
  for (int i = 0; i < d.n; i++) {
    end[i] = 10 + static_cast<int>(10 * rng.uniform());
    for (int t = 1; t <= end[i]; t++) {
      if (rng.uniform() < 0.1 + 0.2 * d.x1[i]) {
        times.push_back(t);
      }
    }
    offsets.push_back(static_cast<int>(times.size()));
  }
  const bart::Histories h{offsets.data(), times.data(), end.data()};
  const bart::RecurrentFit f = bart::fit_recurrent(d.columns(), d.n, h, small_options<bart::EventOptions>(), 2, nullptr);
  CHECK(f.model.p == 5);
  CHECK(std::count(f.records.y.begin(), f.records.y.end(), 1) == static_cast<long long>(times.size()));
  const bart::RecurrentPrediction p = bart::recurrent_at(bart::view_of(f.model), f.features, f.times, d.columns(), d.n, h, 0.9, 2);
  CHECK(p.records.y == f.records.y);
  double sum = 0;
  for (std::size_t r = 0; r < p.records.subject.size() && p.records.subject[r] == 0; r++) {
    sum += p.intensity.mean[r];
  }
  CHECK(p.expected_events.mean[0] == Catch::Approx(sum));
}

TEST_CASE("hurdle: the two parts, and the predictions pair their draws") {
  const Data d(150);
  std::vector<double> y(d.n);
  bart::Rng rng(11);
  for (int i = 0; i < d.n; i++) {
    y[i] = rng.uniform() < d.x1[i] ? bart::portable_exp(1 + d.x2[i] + 0.3 * rng.gaussian()) : 0;
  }
  const bart::HurdleFit f = bart::fit_hurdle(d.columns(), d.n, y.data(), small_options<bart::HurdleOptions>(), 2, nullptr);
  CHECK(f.zero_model.spec.settings.classification);
  CHECK_FALSE(f.positive_model.spec.settings.classification);
  const bart::HurdlePrediction p = bart::hurdle_at(bart::view_of(f.zero_model), bart::view_of(f.positive_model), true, f.features, d.columns(), 5, 0.9, 1, true, 2);
  std::vector<double> x(10);
  for (int i = 0; i < 5; i++) {
    x[i] = d.x1[i];
    x[5 + i] = d.x2[i];
  }
  const std::vector<double> q = predicted(f.zero_model, x, 5), mu = predicted(f.positive_model, x, 5);
  const bart::HurdleDraws expected = bart::hurdle_draws(q.data(), mu.data(), f.positive_model.result.kept_sigsqs.data(), 5, 100, true, 1);
  CHECK(p.draws.mean == expected.mean);
  CHECK(p.draws.predictive == expected.predictive);
  std::vector<double> zeros(d.n, 0.0);
  CHECK_THROWS(bart::fit_hurdle(d.columns(), d.n, zeros.data(), small_options<bart::HurdleOptions>(), 1, nullptr));
}

// ---------------------------------------------------------------------------------------------------------------------
// Prior weights, interaction constraints and missing covariate values in the wrappers (WrapperOptions)

namespace {

// A classification model fitted directly to the columns given, with the options' weights and constraints (by column of the data, as
// bartMachine takes them): what a wrapper's model must equal
bart::FittedModel direct_fit(const std::vector<bart::DataColumn>& columns, int n, const std::vector<double>& y, const bart::Options& o,
                             bool classification, int num_threads, bool missing_indicators = false) {
  const bart::ModelMatrix m = bart::model_matrix(columns, n, missing_indicators, nullptr, 0);
  bart::FittedModel out;
  out.spec = bart::model_spec(o, m, classification, num_threads);
  out.p = static_cast<int>(m.names.size());
  if (!classification) {
    out.spec.settings.sample_var_y = o.prior_variance.estimate(bart::Columns(m.x.data(), n, out.p), y, num_threads);
  }
  out.result = bart::build_model(out.spec, std::make_shared<const bart::Predictors>(bart::Predictors::without_values(m.x.data(), n, out.p, num_threads)),
                                 y, false, num_threads, nullptr);
  return out;
}

void check_same_forest(const bart::FittedModel& a, const bart::FittedModel& b) {
  REQUIRE(a.p == b.p);
  CHECK(a.result.forest.tree_start == b.result.forest.tree_start);
  CHECK(a.result.forest.split_attribute == b.result.forest.split_attribute);
  CHECK(a.result.forest.value == b.result.forest.value);
  CHECK(a.result.forest.missing_right == b.result.forest.missing_right);
  CHECK(a.result.kept_sigsqs == b.result.kept_sigsqs);
}

bart::DataColumn numbers(const char* name, const std::vector<double>& v) {
  bart::DataColumn c;
  c.name = name;
  c.numbers = v.data();
  return c;
}

}  // namespace

TEST_CASE("wrapper options: the weights and groups extend to the added columns, and the propensity model takes the covariates'") {
  const Data d(100);
  std::vector<double> z(d.n), y(d.n);
  for (int i = 0; i < d.n; i++) {
    z[i] = d.x1[i] > 0.5;
    y[i] = d.x1[i] + z[i] * d.x2[i];
  }
  bart::CausalOptions o = small_options<bart::CausalOptions>();
  o.interaction_constraints = {{0}, {1}};
  o.predictor_weights = {2, 3};
  bart::CausalFit f = bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 2, nullptr);
  // treatment (2) and propensity_score (3), named by no group, join both groups of the outcome model
  CHECK(f.outcome.spec.settings.interaction_groups == std::vector<std::vector<int>>{{0, 2, 3}, {1, 2, 3}});
  CHECK(f.outcome.spec.settings.cov_split_prior == std::vector<double>{2, 3, 1, 1});
  CHECK(f.propensity_model.spec.settings.interaction_groups == std::vector<std::vector<int>>{{0}, {1}});
  CHECK(f.propensity_model.spec.settings.cov_split_prior == std::vector<double>{2, 3});
  // a group that names the treatment (column C = 2 of the data): the treatment only there; the propensity model drops the group
  o.interaction_constraints = {{0, 1, 3}, {2}};
  o.predictor_weights = {2, 3, 4, 5};
  f = bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 2, nullptr);
  CHECK(f.outcome.spec.settings.interaction_groups == std::vector<std::vector<int>>{{0, 1, 3}, {2}});
  CHECK(f.outcome.spec.settings.cov_split_prior == std::vector<double>{2, 3, 4, 5});
  CHECK(f.propensity_model.spec.settings.interaction_groups == std::vector<std::vector<int>>{{0, 1}});
  CHECK(f.propensity_model.spec.settings.cov_split_prior == std::vector<double>{2, 3});
  // the response is then additive in the treatment: the same effect for every unit in every draw
  const int G = f.outcome.spec.num_samples;
  for (int g = 0; g < G; g++) {
    for (int i = 1; i < d.n; i++) {
      REQUIRE(f.effects.cate_draws[static_cast<std::size_t>(g) * d.n + i] == Catch::Approx(f.effects.cate_draws[static_cast<std::size_t>(g) * d.n]).margin(1e-12));
    }
  }
  // errors: a weight vector of another length, a column beyond the added ones, an empty group
  o.predictor_weights = {1, 2, 3};
  CHECK_THROWS_WITH(bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 1, nullptr), Catch::Matchers::ContainsSubstring("cov_prior_vec"));
  o.predictor_weights.clear();
  o.interaction_constraints = {{0, 4}};
  CHECK_THROWS(bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 1, nullptr));
  o.interaction_constraints = {{}};
  CHECK_THROWS(bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 1, nullptr));
  // without the propensity score, A = 1: column 3 does not exist
  o.estimate_propensity = false;
  o.interaction_constraints = {{0, 3}};
  CHECK_THROWS(bart::fit_causal(d.columns(), d.n, z.data(), y.data(), o, 1, nullptr));
}

TEST_CASE("wrapper options: a survival fit with weights and constraints is the classification fit of its person-time records") {
  const Data d(70);
  std::vector<double> time(d.n);
  std::vector<int> event(d.n);
  bart::Rng rng(15);
  for (int i = 0; i < d.n; i++) {
    time[i] = 1 + static_cast<int>(8 * rng.uniform() * (1.5 - d.x1[i]));
    event[i] = rng.uniform() < 0.7;
  }
  bart::EventOptions o = small_options<bart::EventOptions>();
  o.num_time_points = 5;
  o.interaction_constraints = {{0}, {1}};
  o.predictor_weights = {1, 0.5};
  const bart::EventFit f = bart::fit_events(d.columns(), d.n, time.data(), event.data(), o, 2, nullptr);
  CHECK(f.models[0].spec.settings.interaction_groups == std::vector<std::vector<int>>{{0, 2}, {1, 2}});
  // the records as data, and the same options with "time" in both groups, by column of these data
  const std::size_t R = f.records.y.size();
  std::vector<double> x1(R), x2(R), t(R), y(R);
  for (std::size_t r = 0; r < R; r++) {
    x1[r] = d.x1[f.records.subject[r]];
    x2[r] = d.x2[f.records.subject[r]];
    t[r] = f.times[f.records.time[r] - 1];
    y[r] = f.records.y[r];
  }
  bart::Options direct = o;
  direct.interaction_constraints = {{0, 2}, {1, 2}};
  direct.predictor_weights = {1, 0.5, 1};
  check_same_forest(f.models[0], direct_fit({numbers("x1", x1), numbers("x2", x2), numbers("time", t)}, static_cast<int>(R), y, direct, true, 2));
}

TEST_CASE("wrapper options: missing covariate values in the fits, the propensity model, the records and the predictions") {
  const Data d(120);
  std::vector<double> x1 = d.x1;
  for (int i = 0; i < d.n; i += 7) {
    x1[i] = bart::NaN;
  }
  const std::vector<bart::DataColumn> columns = {numbers("x1", x1), numbers("x2", d.x2)};
  std::vector<double> y(d.n), z(d.n);
  bart::Rng rng(21);
  for (int i = 0; i < d.n; i++) {
    y[i] = rng.uniform() < d.x2[i] ? bart::portable_exp(d.x2[i] + 0.3 * rng.gaussian()) : 0;
    z[i] = d.x2[i] > 0.5;
  }
  bart::HurdleOptions h = small_options<bart::HurdleOptions>();
  CHECK_THROWS_WITH(bart::fit_hurdle(columns, d.n, y.data(), h, 1, nullptr), Catch::Matchers::ContainsSubstring("missing"));
  h.use_missing_data = true;
  h.missing_indicators = true;
  const bart::HurdleFit f = bart::fit_hurdle(columns, d.n, y.data(), h, 2, nullptr);
  CHECK(f.features == std::vector<std::string>{"x1", "x2", "M_x1"});
  // the zero part is the classification fit of y > 0 on the same columns, with the indicator
  std::vector<double> positive(d.n);
  for (int i = 0; i < d.n; i++) {
    positive[i] = y[i] > 0;
  }
  check_same_forest(f.zero_model, direct_fit(columns, d.n, positive, h, true, 2, true));
  // predictions at rows with missing values: the indicator is computed from the new rows
  const bart::HurdlePrediction p = bart::hurdle_at(bart::view_of(f.zero_model), bart::view_of(f.positive_model), true, f.features, columns, 14, 0.9, 1, true, 1);
  std::vector<double> x(14 * 3);
  for (int i = 0; i < 14; i++) {
    x[i] = x1[i];
    x[14 + i] = d.x2[i];
    x[28 + i] = std::isnan(x1[i]) ? 1 : 0;
  }
  const std::vector<double> q = predicted(f.zero_model, x, 14);
  double mean0 = 0;
  for (int g = 0; g < f.zero_model.spec.num_samples; g++) {
    mean0 += q[static_cast<std::size_t>(g) * 14];
  }
  CHECK(1 - p.prob_zero[0] == Catch::Approx(mean0 / f.zero_model.spec.num_samples));  // row 0 has x1 missing
  // causal effects: the propensity model and the outcome model take the rows with missing values
  bart::CausalOptions c = small_options<bart::CausalOptions>();
  c.use_missing_data = true;
  const bart::CausalFit cf = bart::fit_causal(columns, d.n, z.data(), y.data(), c, 2, nullptr);
  for (const double e : cf.propensity) {
    REQUIRE(std::isfinite(e));
  }
  check_same_forest(cf.propensity_model, direct_fit(columns, d.n, z, [&] {
    bart::CausalOptions s = c;
    s.seed = bart::derive_seed(c.seed, 1);
    return static_cast<bart::Options>(s);
  }(), true, 2));
  // survival: the records carry the missing values
  std::vector<double> time(d.n);
  std::vector<int> event(d.n);
  for (int i = 0; i < d.n; i++) {
    time[i] = 1 + i % 6;
    event[i] = i % 3 != 0;
  }
  bart::EventOptions e = small_options<bart::EventOptions>();
  e.use_missing_data = true;
  const bart::EventFit ef = bart::fit_events(columns, d.n, time.data(), event.data(), e, 2, nullptr);
  const std::size_t R = ef.records.y.size();
  std::vector<double> rx1(R), rx2(R), rt(R), ry(R);
  for (std::size_t r = 0; r < R; r++) {
    rx1[r] = x1[ef.records.subject[r]];
    rx2[r] = d.x2[ef.records.subject[r]];
    rt[r] = ef.times[ef.records.time[r] - 1];
    ry[r] = ef.records.y[r];
  }
  check_same_forest(ef.models[0], direct_fit({numbers("x1", rx1), numbers("x2", rx2), numbers("time", rt)}, static_cast<int>(R), ry, e, true, 2));
  const bart::EventCurves curves = bart::event_curves_at({bart::view_of(ef.models[0])}, ef.features, ef.times, columns, 8, bart::NaN, 0.9, 1);
  for (const double v : curves.survival_mean) {
    REQUIRE(std::isfinite(v));
  }
}

TEST_CASE("the summaries of draws have the same bits for any number of threads") {
  bart::Rng rng(11);
  const int n = 53, G = 300, K = 7;
  const auto normals = [&](std::size_t size) {
    std::vector<double> v(size);
    for (double& x : v) {
      x = rng.gaussian();
    }
    return v;
  };
  const std::vector<double> a = normals(static_cast<std::size_t>(n) * G), b = normals(static_cast<std::size_t>(n) * G);
  std::vector<double> variances = b, q_1(static_cast<std::size_t>(n) * K * G), q_2(q_1.size());
  for (double& v : variances) {
    v = 0.1 + v * v;
  }
  for (std::size_t i = 0; i < q_1.size(); i++) {
    q_1[i] = 0.4 * rng.uniform();
    q_2[i] = 0.4 * rng.uniform();
  }
  const std::vector<double> times{1, 2, 3, 4, 5, 6, 7};
  std::vector<int> offsets{0};
  for (int i = 0; i < 10; i++) {
    offsets.push_back(i == 9 ? n : 5 * (i + 1));
  }
  const auto all = [&](int threads) {
    std::vector<std::vector<double>> out;
    const bart::DrawSummary s = bart::summarize_rows(a, n, G, 0.9, threads);
    out.insert(out.end(), {s.mean, s.sd, s.lower, s.upper});
    const bart::CausalEffects e = bart::effects_from_draws(a, b, n, G, 0.9, threads);
    out.insert(out.end(), {e.cate.mean, e.cate.sd, e.cate.lower, e.cate.upper, e.mu_0, e.sd_1});
    for (const bart::EventCurves& c : {bart::event_curves({q_1.data(), q_2.data()}, n, K, G, times.data(), 6.5, 0.9, threads),
                                       bart::event_curves({q_1.data()}, n, K, G, times.data(), 6.5, 0.9, threads), bart::aft_curves(a, variances, n, G, times, true, 6.5, 0.9, threads)}) {
      out.insert(out.end(), {c.survival_mean, c.survival_lower, c.survival_upper, c.rmst, c.median, c.median_estimate, c.average_survival, c.average_rmst});
      out.insert(out.end(), {c.average_incidence, c.average_hazard});
    }
    const bart::RunningSums r = bart::running_sums(a.data(), n, G, offsets.data(), 10, 0.9, threads);
    out.insert(out.end(), {r.mean, r.lower, r.upper, r.total});
    return out;
  };
  const auto one = all(1);
  CHECK(all(3) == one);
  CHECK(all(8) == one);
}
