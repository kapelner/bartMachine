#include "bart_core.h"

#include "bart_augment.h"
#include "bart_background.h"
#include "bart_log_linear.h"
#include "bart_model.h"
#include "bart_multiclass.h"
#include "bart_refits.h"
#include "bart_rng.h"
#include "bart_soft.h"
#include "bart_wrappers.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <chrono>
#include <cmath>
#include <thread>

namespace {

struct Data {
  std::shared_ptr<const bart::Predictors> x;
  std::vector<double> y;
};

Data data(int n, int p) {
  bart::Rng rng(9);
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 5 * x[i] + 0.2 * rng.gaussian();
  }
  return {std::make_shared<const bart::Predictors>(x, n, p), y};
}

bart::ModelSpec spec(int num_chains, int num_samples, int thin = 1) {
  bart::ModelSpec s;
  s.settings.num_trees = 10;
  s.settings.num_burn_in = 20;
  s.settings.thin = thin;
  s.settings.sparse = true;
  s.num_chains = num_chains;
  s.num_samples = num_samples;
  s.has_seed = true;
  s.seed = 4;
  return s;
}

void check_same(const bart::ModelResult& a, const bart::ModelResult& b) {
  CHECK(a.forest.tree_start == b.forest.tree_start);
  CHECK(a.forest.split_attribute == b.forest.split_attribute);
  CHECK(a.forest.value == b.forest.value);
  CHECK(a.sigsqs == b.sigsqs);
  CHECK(a.kept_sigsqs == b.kept_sigsqs);
  CHECK(a.num_leaves == b.num_leaves);
  CHECK(a.mh_record == b.mh_record);
  CHECK(a.split_probs == b.split_probs);
  CHECK(a.concentrations == b.concentrations);
  CHECK(a.in_sample_mean == b.in_sample_mean);
  CHECK(a.second_forest.tree_start == b.second_forest.tree_start);
  CHECK(a.second_forest.value == b.second_forest.value);
}

// Raises the flag in a report once a chain has done this many iterations
struct StopAfter {
  std::atomic<bool> stop{false};
  int iterations;
  explicit StopAfter(int after) : iterations(after) {}
  void operator()(const std::vector<int>& progress) {
    if (*std::max_element(progress.begin(), progress.end()) >= iterations) {
      stop.store(true);
    }
  }
};

}  // namespace

TEST_CASE("a stopped model is the one that a shorter run gives") {
  const Data d = data(300, 3);
  const int thin = GENERATE(1, 3);
  const int num_chains = GENERATE(1, 3);
  const int threads = GENERATE(1, 3);
  const bart::ModelSpec long_run = spec(num_chains, 60000, thin);
  StopAfter when(25);
  bart::ModelSpec built;
  const bart::ModelResult stopped = bart::build_model(long_run, d.x, d.y, true, threads, std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < long_run.num_samples);
  CHECK(built.num_chains <= num_chains);
  check_same(stopped, bart::build_model(built, d.x, d.y, true, 2, nullptr));
}

TEST_CASE("a stopped model with a second forest is the one that a shorter run gives") {
  const Data d = data(300, 3);
  bart::Augmentation a;
  a.variance_trees = 5;
  const int thin = GENERATE(1, 2);
  StopAfter when(25);
  bart::ModelSpec built;
  const std::vector<double> rows(900, 0.5);
  const bart::AugmentedModel stopped =
      bart::build_augmented_model(spec(2, 40000, thin), a, d.x, d.y, rows.data(), 2, std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < 40000);
  REQUIRE(built.num_chains >= 1);
  if (built.num_chains < 2) {
    return;  // the streams of the second forests come after those of all chains, so without the second chain a shorter run has others
  }
  const bart::AugmentedModel shorter = bart::build_augmented_model(built, a, d.x, d.y, rows.data(), 2, nullptr);
  check_same(stopped.result, shorter.result);
  CHECK(stopped.fit.num_samples == built.num_samples);
}

TEST_CASE("a model stopped during the burn-in has no samples, one stopped at its end has all") {
  const Data d = data(300, 3);
  bart::ModelSpec s = spec(2, 1000), built;
  s.settings.num_burn_in = 1000000;
  std::atomic<bool> stop{true};
  CHECK(bart::build_model(s, d.x, d.y, true, 2, nullptr, &stop, &built).forest.tree_start.size() <= 1);
  CHECK(built.num_samples == 0);
  s = spec(2, 31);
  StopAfter when(s.num_iterations());
  const bart::ModelResult r = bart::build_model(s, d.x, d.y, true, 2, std::ref(when), &when.stop, &built);
  CHECK(built.num_samples == 31);
  check_same(r, bart::build_model(s, d.x, d.y, true, 1, nullptr));
}

namespace {

// The raw predictors of data() again, and three classes that depend on the first of them
struct RawData {
  std::vector<double> x, y;
  std::vector<int> classes;
};

RawData raw_data(int n, int p) {
  bart::Rng rng(9);
  RawData d;
  d.x.resize(static_cast<std::size_t>(n) * p);
  for (double& v : d.x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    d.y.push_back(5 * d.x[i] + 0.2 * rng.gaussian());
    d.classes.push_back(rng.uniform() < 0.2 ? i % 3 : static_cast<int>(3 * d.x[i]));
  }
  return d;
}

void check_same(const bart::ForestArrays& a, const bart::ForestArrays& b) {
  CHECK(a.tree_start == b.tree_start);
  CHECK(a.split_attribute == b.split_attribute);
  CHECK(a.value == b.value);
}

// The covariates of raw_data() as the wrappers take them, and options with short burn-ins
std::vector<bart::DataColumn> data_columns(const RawData& d, int n, int p) {
  std::vector<bart::DataColumn> columns(p);
  for (int j = 0; j < p; j++) {
    columns[j].name = "x" + std::to_string(j);
    columns[j].numbers = d.x.data() + static_cast<std::size_t>(j) * n;
  }
  return columns;
}

template <class O>
O options(int num_chains, int num_samples) {
  O o;
  o.num_trees = 10;
  o.num_burn_in = 20;
  o.num_chains = num_chains;
  o.num_samples = num_samples;
  o.has_seed = true;
  o.seed = 4;
  return o;
}

}  // namespace

TEST_CASE("jobs in step never get far from each other, and all are done") {
  struct Counter : bart::Job {
    Counter(int until, std::atomic<int>& done) : until_(until), done_(done) {}
    bool advance() override {
      at_++;
      if (at_ == until_) {
        done_.fetch_add(1);
        return false;
      }
      return true;
    }
    int progress() const override { return at_; }
    int at_ = 0;
    const int until_;
    std::atomic<int>& done_;
  };
  const int threads = GENERATE(1, 3, 8);
  std::atomic<int> done{0};
  std::vector<int> last;
  bart::run_jobs_in_step(
      5, threads, "Job", [&](int j) { return std::make_unique<Counter>(1000 + j, done); },
      [&](const std::vector<int>& progress) {
        CHECK(progress.size() == 5);
        last = progress;
      });
  CHECK(done.load() == 5);
  CHECK(last == std::vector<int>{1000, 1001, 1002, 1003, 1004});
  CHECK_THROWS_WITH(bart::run_jobs_in_step(
                        2, threads, "Job",
                        [&](int j) -> std::unique_ptr<bart::Job> {
                          if (j == 1) {
                            throw std::runtime_error("no luck");
                          }
                          return std::make_unique<Counter>(10, done);
                        },
                        nullptr),
                    "Job 2 of 2 failed: no luck");
}

TEST_CASE("a stopped multiclass model is the one that a shorter run gives, for every method") {
  const int n = 200, p = 3;
  const RawData d = raw_data(n, p);
  bart::MulticlassSpec m;
  m.method = static_cast<bart::MulticlassMethod>(GENERATE(0, 1, 2, 3));
  const int num_chains = GENERATE(1, 2);
  m.model = spec(num_chains, 100000, GENERATE(1, 3));
  m.model.settings.classification = true;
  StopAfter when(25);
  bart::ModelSpec built;
  const int threads = GENERATE(1, 3);
  const bart::MulticlassModel stopped = bart::build_multiclass(m, d.x.data(), n, p, d.classes, threads, std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < m.model.num_samples);
  if (m.method == bart::MulticlassMethod::sequential) {
    CHECK(built.num_chains == num_chains);  // together, although there may be more of them than threads
  }
  m.model = built;
  const bart::MulticlassModel shorter = bart::build_multiclass(m, d.x.data(), n, p, d.classes, 2, nullptr);
  REQUIRE(stopped.forests.size() == shorter.forests.size());
  for (std::size_t k = 0; k < shorter.forests.size(); k++) {
    check_same(stopped.forests[k], shorter.forests[k]);
  }
  CHECK(stopped.num_samples == shorter.num_samples);
  CHECK(stopped.num_leaves == shorter.num_leaves);
  CHECK(stopped.covariances == shorter.covariances);
  CHECK(stopped.sigma22 == shorter.sigma22);

  // never stopped: as without stop; stopped in the burn-in: nothing
  std::atomic<bool> stop{false};
  m.model.num_samples = 15;
  check_same(bart::build_multiclass(m, d.x.data(), n, p, d.classes, threads, nullptr, &stop, &built).forests[1],
             bart::build_multiclass(m, d.x.data(), n, p, d.classes, 2, nullptr).forests[1]);
  CHECK(built.num_samples == 15);
  m.model.settings.num_burn_in = 1000000;
  stop.store(true);
  bart::build_multiclass(m, d.x.data(), n, p, d.classes, threads, nullptr, &stop, &built);
  CHECK(built.num_samples == 0);
}

TEST_CASE("a stopped model of soft trees is the one that a shorter run gives") {
  const int n = 150, p = 3;
  const RawData d = raw_data(n, p);
  const bart::ModelSpec long_run = spec(GENERATE(1, 3), 60000, GENERATE(1, 3));
  StopAfter when(25);
  bart::ModelSpec built;
  const bart::soft::SoftModelResult stopped =
      bart::soft::build_soft_model(long_run, {}, d.x.data(), n, p, d.y, true, GENERATE(1, 3), std::ref(when), &when.stop, &built);
  REQUIRE(built.num_samples > 0);
  REQUIRE(built.num_samples < long_run.num_samples);
  const bart::soft::SoftModelResult shorter = bart::soft::build_soft_model(built, {}, d.x.data(), n, p, d.y, true, 2, nullptr);
  CHECK(stopped.forest.tree_start == shorter.forest.tree_start);
  CHECK(stopped.forest.value == shorter.forest.value);
  CHECK(stopped.forest.bandwidth == shorter.forest.bandwidth);
  CHECK(stopped.sigsqs == shorter.sigsqs);
  CHECK(stopped.kept_sigsqs == shorter.kept_sigsqs);
  CHECK(stopped.num_leaves == shorter.num_leaves);
  CHECK(stopped.mh_record == shorter.mh_record);
  CHECK(stopped.split_probs == shorter.split_probs);
  CHECK(stopped.concentrations == shorter.concentrations);
  CHECK(stopped.in_sample_mean == shorter.in_sample_mean);
  // bandwidth_acceptance is not compared: it is of all iterations, and those of a stopped chain are the same
  CHECK(stopped.bandwidth_acceptance == shorter.bandwidth_acceptance);
}

TEST_CASE("stopped models of the wrappers are those that shorter runs give, all their forests with the same samples") {
  const int n = 150, p = 3;
  const RawData d = raw_data(n, p);
  const std::vector<bart::DataColumn> columns = data_columns(d, n, p);
  const int threads = GENERATE(1, 3);
  const int num_chains = 2;
  const int LONG = 100000;
  StopAfter when(25);
  const auto check = [&](const bart::FittedModel& a, const bart::FittedModel& b) {
    CHECK(a.spec.num_samples == b.spec.num_samples);
    check_same(a.result, b.result);
  };
  SECTION("competing risks") {
    std::vector<double> time;
    std::vector<int> event;
    for (int i = 0; i < n; i++) {
      time.push_back(1 + i % 4);
      event.push_back(d.classes[i]);
    }
    bart::EventOptions o = options<bart::EventOptions>(num_chains, LONG);
    const bart::EventFit stopped = bart::fit_events(columns, n, time.data(), event.data(), o, threads, std::ref(when), &when.stop);
    REQUIRE(stopped.models.size() == 2);
    CHECK(stopped.models[0].spec.num_chains == num_chains);
    o.num_samples = stopped.models[0].spec.num_samples;
    REQUIRE(o.num_samples < LONG);
    const bart::EventFit shorter = bart::fit_events(columns, n, time.data(), event.data(), o, 2, nullptr);
    check(stopped.models[0], shorter.models[0]);
    check(stopped.models[1], shorter.models[1]);
    o.num_burn_in = 1000000;
    CHECK_THROWS_AS(bart::fit_events(columns, n, time.data(), event.data(), o, threads, nullptr, &when.stop), bart::NothingBuilt);
  }
  SECTION("hurdle") {
    std::vector<double> y;
    for (int i = 0; i < n; i++) {
      y.push_back(d.classes[i] == 0 ? 0 : std::fabs(d.y[i]) + 0.1);
    }
    bart::HurdleOptions o = options<bart::HurdleOptions>(num_chains, LONG);
    const bart::HurdleFit stopped = bart::fit_hurdle(columns, n, y.data(), o, threads, std::ref(when), &when.stop);
    o.num_samples = stopped.zero_model.spec.num_samples;
    REQUIRE(o.num_samples < LONG);
    const bart::HurdleFit shorter = bart::fit_hurdle(columns, n, y.data(), o, 2, nullptr);
    check(stopped.zero_model, shorter.zero_model);
    check(stopped.positive_model, shorter.positive_model);
  }
  SECTION("counts") {
    std::vector<double> y(d.classes.begin(), d.classes.end());
    bart::CountOptions o = options<bart::CountOptions>(num_chains, LONG);
    o.sample_k = 0;
    o.negative_binomial = true;
    const bart::CountFit stopped = bart::fit_count(columns, n, y.data(), o, threads, std::ref(when), &when.stop);
    o.num_samples = stopped.model.spec.num_samples;
    o.num_chains = stopped.model.spec.num_chains;
    REQUIRE(o.num_samples < LONG);
    const bart::CountFit shorter = bart::fit_count(columns, n, y.data(), o, 2, nullptr);
    check(stopped.model, shorter.model);
    CHECK(stopped.dispersion == shorter.dispersion);
    CHECK(stopped.dispersion_trace == shorter.dispersion_trace);
  }
  SECTION("causal effects") {
    std::vector<double> z;
    for (int i = 0; i < n; i++) {
      z.push_back(i % 2);
    }
    bart::CausalOptions o = options<bart::CausalOptions>(1, 3000);
    // stopped once the outcome model, whose chain comes second, has some draws
    std::atomic<bool> stop{false};
    const auto in_outcome = [&](const std::vector<int>& progress) {
      if (progress.size() == 2 && progress[1] >= 25) {
        stop.store(true);
      }
    };
    const bart::CausalFit stopped = bart::fit_causal(columns, n, z.data(), d.y.data(), o, threads, in_outcome, &stop);
    CHECK(stopped.propensity_model.spec.num_samples == 3000);
    bart::CausalOptions given = o;
    given.num_samples = stopped.outcome.spec.num_samples;
    given.propensity = stopped.propensity;
    const bart::CausalFit shorter = bart::fit_causal(columns, n, z.data(), d.y.data(), given, 2, nullptr);
    check(stopped.outcome, shorter.outcome);
    CHECK(stopped.ate_draws == shorter.ate_draws);
    CHECK(stopped.estimates == shorter.estimates);
    CHECK_THROWS_AS(bart::fit_causal(columns, n, z.data(), d.y.data(), o, threads, std::ref(when), &stop), bart::NothingBuilt);
  }
}

TEST_CASE("the best setting of several cross-validations is chosen, and their progress adds up") {
  const auto candidate = [](double k, double error, double share = 1, int round = 0) {
    return bart::Candidate{{k, 3, 0.5, 0.95, 50}, error, share, round};
  };
  std::vector<double> reports;
  const auto choose = [&](const std::vector<std::vector<bart::Candidate>>& candidates) {
    std::vector<bart::CrossValidation> all;
    for (const std::vector<bart::Candidate>& c : candidates) {
      all.push_back({[c](const bart::Progress& progress) {
                       progress(1);
                       progress(5);  // more than were expected
                       return c;
                     },
                     [](int num_done) { return num_done / 2.0; }, 1.0 + static_cast<double>(all.size())});
    }
    return bart::cross_validate_and_choose(all, [&](double share) { reports.push_back(share); });
  };
  bart::Choice c = choose({{candidate(1, 0.5), candidate(2, bart::NaN), candidate(3, 0.3)}, {candidate(4, 0.3), candidate(5, 0.1, 1.0 / 3)}});
  CHECK(c.cross_validation == 0);
  CHECK(c.best.point.k == 3);  // the first of equal ones, and none with shorter chains
  CHECK(reports == std::vector<double>{0.5 / 3, 1.0 / 3, 2.0 / 3, 1, 1});
  c = choose({{candidate(1, 0.3, 1, 2)}, {candidate(2, 0.3, 1, 1)}});
  CHECK(c.best.point.k == 2);  // of the earlier round
  CHECK(choose({{candidate(1, bart::NaN)}}).cross_validation == -1);

  for (const bart::SearchMethod method : {bart::SearchMethod::random, bart::SearchMethod::halving, bart::SearchMethod::bayesian}) {
    double last = 0;
    for (int trials = 0; trials <= 60; trials++) {
      const double share = bart::share_of_search(method, 6, trials);
      CHECK(share >= last);
      last = share;
    }
    CHECK(last == Catch::Approx(1));
  }
  CHECK(bart::share_of_search(bart::SearchMethod::halving, 6, 18) == Catch::Approx(1.0 / 3));
}

TEST_CASE("work in the background reports, stops, fails and is given up") {
  const auto pause = [] { std::this_thread::sleep_for(std::chrono::milliseconds(1)); };
  const auto until_stopped = [&](const std::atomic<bool>& stop, const bart::Background::Report& report) {
    for (int i = 1; !stop.load(); i++) {
      report({i});
      pause();
    }
  };
  {
    bart::Background b(until_stopped);
    while (b.status().progress.empty()) {
      pause();
    }
    CHECK(b.status().running);
    b.stop();
    while (b.status().running) {
      pause();
    }
    CHECK(b.status().error.empty());
    CHECK(b.status().seconds == b.status().seconds);
  }
  {
    bart::Background b([](const std::atomic<bool>&, const bart::Background::Report&) { throw std::runtime_error("no luck"); });
    while (b.status().running) {
      pause();
    }
    CHECK(b.status().error == "no luck");
  }
  // it ends although nobody stopped it, and it never looks at stop
  const bart::Background b([&](const std::atomic<bool>&, const bart::Background::Report& report) {
    for (;;) {
      report({});
      pause();
    }
  });
}
