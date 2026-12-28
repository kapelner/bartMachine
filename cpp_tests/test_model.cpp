#include <numeric>
#include <algorithm>
#include "bart_core.h"

#include "bart_elementary.h"
#include "bart_least_squares.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_options.h"
#include "bart_preprocess.h"
#include "bart_rng.h"
#include "bart_parallel.h"

#include "catch_amalgamated.hpp"

#ifndef _WIN32
#include <sys/wait.h>
#include <unistd.h>
#endif

namespace {

#ifdef BART_TESTS_SANITIZED
const int SAMPLES = 60;
#else
const int SAMPLES = 400;
#endif

struct Data {
  std::shared_ptr<const bart::Predictors> x;
  std::vector<double> y;
};

Data data(int n, int p, double noise = 0.2) {
  bart::Rng rng(9);
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 5 * x[i] + noise * rng.gaussian();
  }
  return {std::make_shared<const bart::Predictors>(x, n, p), y};
}

bart::ModelSpec spec(int num_chains) {
  bart::ModelSpec s;
  s.settings.num_trees = 10;
  s.settings.num_burn_in = 50;
  s.num_chains = num_chains;
  s.num_samples = SAMPLES + 1;
  s.has_seed = true;
  s.seed = 4;
  return s;
}

double ols_variance(const bart::Predictors& x, const std::vector<double>& y, bool impute) {
  bart::PriorVariance prior;
  prior.impute = impute;
  return prior.estimate(x, y);
}

}  // namespace

TEST_CASE("a model does not depend on the number of threads, and its parts fit together") {
  const Data d = data(150, 3);
  const bart::ModelSpec s = spec(3);
  const bart::ModelResult a = bart::build_model(s, d.x, d.y, true, 1, nullptr), b = bart::build_model(s, d.x, d.y, true, 4, nullptr);
  CHECK(a.forest.value == b.forest.value);
  CHECK(a.forest.split_attribute == b.forest.split_attribute);
  CHECK(a.sigsqs == b.sigsqs);
  CHECK(a.mh_record == b.mh_record);
  CHECK(a.in_sample_mean == b.in_sample_mean);
  CHECK(static_cast<int>(a.forest.tree_start.size()) == s.num_samples * 10 + 1);
  CHECK(static_cast<int>(a.kept_sigsqs.size()) == s.num_samples);
  CHECK_NOTHROW(a.view(s, 3).validate(a.forest.value.size(), a.forest.tree_start.size()));
  double mean_sigsq = 0, rss = 0;
  for (double v : a.kept_sigsqs) {
    mean_sigsq += v / s.num_samples;
  }
  for (int i = 0; i < 150; i++) {
    rss += (a.in_sample_mean[i] - d.y[i]) * (a.in_sample_mean[i] - d.y[i]);
  }
  CHECK(mean_sigsq < 0.15);  // the noise has variance 0.04, the response about 2
  CHECK(rss / 150 < 0.1);
  bart::ModelSpec other = s;
  other.seed = 5;
  CHECK(bart::build_model(other, d.x, d.y, false, 1, nullptr).forest.value != a.forest.value);
  // predictors whose values are not kept
  std::vector<double> values;
  for (int j = 0; j < d.x->p(); j++) {
    values.insert(values.end(), d.x->column(j), d.x->column(j) + d.x->n());
  }
  const auto coded = std::make_shared<const bart::Predictors>(bart::Predictors::without_values(values.data(), d.x->n(), d.x->p(), 3));
  CHECK(bart::build_model(s, coded, d.y, true, 1, nullptr).forest.value == a.forest.value);
}

#ifndef _WIN32
TEST_CASE("a forked process builds the same model and does not wait for threads that it does not have") {
  const Data d = data(60, 2);
  const bart::ModelSpec s = spec(4);
  const std::vector<double> here = bart::build_model(s, d.x, d.y, false, 4, nullptr).forest.value;
  const pid_t child = fork();
  if (child == 0) {
    alarm(60);  // ends it if it hangs
    _exit(bart::build_model(s, d.x, d.y, false, 4, nullptr).forest.value == here ? 0 : 1);
  }
  int status = -1;
  REQUIRE(waitpid(child, &status, 0) == child);
  CHECK((WIFEXITED(status) && WEXITSTATUS(status) == 0));
}
#endif

TEST_CASE("the share of every chain") {
  bart::ModelSpec s = spec(3);
  s.num_samples = 10;
  s.settings.thin = 2;
  CHECK(s.samples_per_chain() == 4);
  CHECK(s.num_iterations() == 58);
  CHECK((s.num_kept(0) == 4 && s.num_kept(1) == 4 && s.num_kept(2) == 2));
  s.num_chains = 8;
  CHECK((s.num_kept(4) == 2 && s.num_kept(5) == 0 && s.num_kept(7) == 0));
  const Data d = data(30, 2);
  CHECK(bart::build_model(s, d.x, d.y, true, 2, nullptr).kept_sigsqs.size() == 10);
}

TEST_CASE("the residual variance of a regression") {
  // y = x1 exactly, with an aliased and a constant column; then noise orthogonal to the design
  const std::vector<double> x = {1, 2, 3, 4, 2, 4, 6, 8, 5, 5, 5, 5};
  CHECK(ols_variance(bart::Predictors(std::vector<double>(x.begin(), x.begin() + 8), 4, 2), {1, 2, 3, 4}, false) < 1e-25);
  const bart::Predictors one(std::vector<double>{1, 2, 3, 4}, 4, 1);
  // residuals of (0, 1, 1, 0) / 1 - 0.5 on a constant and x are +-0.5
  CHECK(ols_variance(one, {0, 1, 1, 0}, false) == Catch::Approx(1.0 / 3));
  const bart::Predictors holes(std::vector<double>{bart::NaN, 2, 3, bart::NaN}, 4, 1);
  CHECK(std::isfinite(ols_variance(holes, {0, 1, 2, 5}, true)));
  CHECK_THROWS(ols_variance(bart::Predictors(std::vector<double>(4, bart::NaN), 4, 1), {0, 1, 2, 5}, false));
  const std::vector<double> residuals = bart::ols_residuals(one, {0, 1, 1, 0}, false);
  for (int i = 0; i < 4; i++) {
    CHECK(residuals[i] == Catch::Approx(i == 1 || i == 2 ? 0.5 : -0.5));
  }
  bart::PriorVariance rule;
  rule.impute = false;
  CHECK_THROWS(rule.estimate(bart::Predictors(std::vector<double>(4, bart::NaN), 4, 1), {0, 1, 2, 5}));
  rule.from = bart::PriorVariance::From::given;
  rule.given = 4;
  CHECK(rule.estimate(one, {0, 1, 2, 5}) == 4.0 / 25);
  rule.from = bart::PriorVariance::From::variance;
  CHECK(rule.estimate(one, {0, 1, 1, 0}) == Catch::Approx(1.0 / 3));
}

TEST_CASE("errors and interrupts stop all jobs and name the one that failed") {
  struct Fails : bart::Job {
    explicit Fails(int i) : index(i) {}
    int index, steps = 0;
    bool advance() override {
      if (index == 2 && ++steps == 3) {
        throw std::runtime_error("no luck");
      }
      return index == 2 || ++steps < 1000;
    }
  };
  for (int threads : {1, 4}) {
    CHECK_THROWS_WITH(bart::run_jobs(5, threads, "test", [](int i) -> std::unique_ptr<bart::Job> { return std::make_unique<Fails>(i); }, nullptr),
                      "test 3 of 5 failed: no luck");
    CHECK_THROWS_WITH(bart::run_jobs(6, threads, "test", [](int i) -> std::unique_ptr<bart::Job> { return std::make_unique<Fails>(i); }, nullptr, 2),
                      "test 2 of 3 failed: no luck");
    struct Endless : bart::Job {
      bool advance() override { return true; }
    };
    int calls = 0;
    CHECK_THROWS_WITH(bart::run_jobs(2, threads, "test", [](int) -> std::unique_ptr<bart::Job> { return std::make_unique<Endless>(); },
                                     [&](const std::vector<int>&) {
                                       if (++calls == 2) {
                                         throw std::runtime_error("interrupted");
                                       }
                                     }),
                      "interrupted");
    std::vector<int> done(100, 0);
    bart::parallel_blocks(100, threads, [&] { return [&](int b) { done[b]++; }; });
    CHECK(done == std::vector<int>(100, 1));
    CHECK_THROWS_WITH(bart::parallel_blocks(100, threads, [&] { return [&](int b) { if (b == 50) throw std::runtime_error("block 50"); }; }), "block 50");
  }
}

TEST_CASE("whole fits have the same bits on every platform") {
  // All draws of small fits, in one number. It was computed on x86-64 Linux; the workflow cpp-checks compares it on arm64 macOS too. A change of the sampler or
  // of its arithmetic changes it: put the new number here, and the change of seeded results into NEWS.md.
  std::uint64_t hash = 14695981039346656037ULL;
  const auto add = [&](double x) { hash = (hash ^ static_cast<std::uint64_t>(bart::bits_of_double(x))) * 1099511628211ULL; };
  for (const bool classes : {false, true}) {
    bart::Rng rng(21);
    const int n = 150, p = 4;
    std::vector<double> x(n * p), y(n);
    for (int i = 0; i < n * p; i++) {
      x[i] = i % 4 == 3 ? std::floor(4 * rng.uniform()) : i % 50 == 7 ? bart::NaN : rng.uniform();
    }
    for (int i = 0; i < n; i++) {
      const double f = 3 * (std::isnan(x[i]) ? 1 : x[i]) + rng.gaussian();
      y[i] = classes ? (f > 1.5 ? 1 : 0) : f;
    }
    bart::ModelSpec spec;
    spec.settings.classification = classes;
    spec.settings.num_trees = 20;
    spec.settings.num_burn_in = 50;
    spec.settings.chisq_quantile = bart::chisq_quantile(0.1, 3);
    spec.num_chains = 2;
    spec.num_samples = 200;
    spec.has_seed = true;
    spec.seed = 5;
    const auto data = std::make_shared<const bart::Predictors>(x, n, p);
    if (!classes) {
      spec.settings.sample_var_y = ols_variance(*data, y, true);
    }
    const bart::ModelResult r = bart::build_model(spec, data, y, true, 2, nullptr);
    for (const auto* v : {&r.forest.value, &r.sigsqs, &r.in_sample_mean}) {
      for (double d : *v) {
        add(d);
      }
    }
  }
  CHECK(hash == 16379034379010474920ULL);
}

TEST_CASE("the design of a regression is factored once for all responses, and can be extended") {
  bart::Rng rng(12);
  const int n = 60, p = 6;
  std::vector<double> x(n * p), y(n);
  for (double& v : x) {
    v = rng.gaussian();
  }
  for (int i = 0; i < n; i++) {
    x[4 * n + i] = x[i] - 2 * x[n + i];  // aliased
  }
  x[2 * n + 3] = x[5 * n + 8] = bart::NaN;
  const bart::Predictors all(x, n, p);
  for (const bool impute : {true, false}) {
    const bart::LeastSquares design(all, impute);
    CHECK(design.rows().size() == (impute ? 60 : 58));
    for (int rep = 0; rep < 3; rep++) {
      for (int i = 0; i < n; i++) {
        y[i] = 2 * x[i] + rng.gaussian();
      }
      const std::vector<double> e = design.residuals(y);
      // orthogonal to the intercept and to every column, and a fit of y
      double sum = 0, squares = 0;
      std::vector<double> products(p);
      for (std::size_t i = 0; i < e.size(); i++) {
        sum += e[i];
        squares += e[i] * e[i];
        for (int j : {0, 1, 3, 4}) {
          products[j] += e[i] * x[j * n + design.rows()[i]];
        }
      }
      CHECK(std::fabs(sum) < 1e-11);
      for (int j : {0, 1, 3, 4}) {
        CHECK(std::fabs(products[j]) < 1e-11);
      }
      CHECK(design.residual_squares(y) == Catch::Approx(squares).epsilon(1e-12));
      // with some columns added afterwards, also one that is then a combination of others, and with their rows permuted
      const std::vector<int> added = {0, 3};
      const bart::LeastSquares part(all, impute, added);
      CHECK(part.residual_squares_with(all, added, y) == Catch::Approx(squares).epsilon(1e-11));
      std::vector<double> other = x;
      for (int j : added) {
        std::rotate(other.begin() + j * n, other.begin() + j * n + 7, other.begin() + (j + 1) * n);
      }
      const bart::Predictors permuted(other, n, p);
      CHECK(part.residual_squares_with(permuted, added, y) == Catch::Approx(bart::LeastSquares(permuted, impute).residual_squares(y)).epsilon(1e-11));
    }
  }
  // enough columns for several blocks of reflections, some of them aliased, at the ends of blocks too; the number of threads does not matter
  const int rows = 700, columns = 90;
  std::vector<double> big(rows * columns), z(rows);
  for (double& v : big) {
    v = rng.gaussian();
  }
  for (const int j : {30, 31, 32, 50, 89}) {
    for (int i = 0; i < rows; i++) {
      big[j * rows + i] = big[i] - big[(j / 2) * rows + i];
    }
  }
  for (int i = 0; i < rows; i++) {
    z[i] = big[i] + rng.gaussian();
  }
  const bart::Columns at(big.data(), rows, columns);
  const bart::LeastSquares one(at, false), four(at, false, {}, 4);
  const std::vector<double> e = one.residuals(z);
  CHECK(e == four.residuals(z));
  double squares = 0;
  for (double v : e) {
    squares += v * v;
  }
  for (int j = 0; j < columns; j++) {
    double product = 0;
    for (int i = 0; i < rows; i++) {
      product += e[i] * at.column(j)[i];
    }
    CHECK(std::fabs(product) < 1e-9);
  }
  CHECK(one.residual_squares(z) == Catch::Approx(squares).epsilon(1e-12));
  std::vector<int> added(40);
  std::iota(added.begin(), added.end(), 25);
  CHECK(bart::LeastSquares(at, false, added).residual_squares_with(at, added, z) == Catch::Approx(squares).epsilon(1e-11));
  // more columns than records
  const bart::LeastSquares wide(bart::Predictors(std::vector<double>(x.begin(), x.begin() + 12), 3, 4), true);
  CHECK(wide.residual_squares({1, 5, 2}) < 1e-20);
}

TEST_CASE("the leverages are the diagonal of the hat matrix, with columns that repeat others and more of them than one block takes") {
  bart::Rng rng(33);
  for (const int columns : {3, 45}) {
    const int rows = 120;
    std::vector<double> x(static_cast<std::size_t>(rows) * (columns + 1));
    for (double& v : x) {
      v = rng.uniform() < 0.1 ? 3 + rng.gaussian() : rng.gaussian();
    }
    // the last column is a combination of the first two, which the regression leaves out
    for (int i = 0; i < rows; i++) {
      x[static_cast<std::size_t>(columns) * rows + i] = x[i] - 2 * x[rows + i];
    }
    const bart::LeastSquares design(bart::Columns(x.data(), rows, columns + 1), false);
    const std::vector<double> h = design.leverages();
    REQUIRE(static_cast<int>(h.size()) == rows);
    // the hat matrix has the rank of the design as its trace, and H_ii = 1 - (the residual of the unit vector e_i)_i
    CHECK(std::accumulate(h.begin(), h.end(), 0.0) == Catch::Approx(design.design_rank()).epsilon(1e-12));
    CHECK(design.design_rank() == columns + 1);
    for (int i = 0; i < rows; i += 7) {
      std::vector<double> unit(rows, 0.0);
      unit[i] = 1;
      CHECK(h[i] == Catch::Approx(1 - design.residuals(unit)[i]).margin(1e-12));
      CHECK((h[i] > 0 && h[i] < 1));
    }
  }
}

TEST_CASE("keep_leaf_y_avg keeps the leaves' average responses and changes no draw") {
  bart::Rng rng(21);
  const int n = 120, p = 2;
  std::vector<double> x(static_cast<std::size_t>(n) * p), y(n);
  for (double& v : x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    y[i] = 3 * x[i] + 0.3 * rng.gaussian();
  }
  for (const bool classes : {false, true}) {
    std::vector<double> response = y;
    if (classes) {
      for (double& v : response) {
        v = v > 1.5;
      }
    }
    bart::Options o;
    o.num_trees = 8;
    o.num_burn_in = 30;
    o.num_samples = 50;
    o.num_chains = 2;
    o.has_seed = true;
    o.seed = 9;
    bart::ModelMatrix m;
    m.names = {"a", "b"};
    m.data_column = {0, 1};
    m.num_levels = {0, 0};
    const auto predictors = std::make_shared<const bart::Predictors>(x, n, p);
    bart::ModelSpec off = bart::model_spec(o, m, classes, 1);
    off.settings.sample_var_y = classes ? bart::NaN : 0.01;
    o.keep_leaf_y_avg = true;
    bart::ModelSpec on = bart::model_spec(o, m, classes, 1);
    on.settings.sample_var_y = off.settings.sample_var_y;
    CHECK(on.settings.keep_leaf_y_avg);
    CHECK_FALSE(off.settings.keep_leaf_y_avg);
    const bart::ModelResult a = bart::build_model(off, predictors, response, false, 2, nullptr);
    const bart::ModelResult b = bart::build_model(on, predictors, response, false, 2, nullptr);
    CHECK(a.forest.leaf_y_avg.empty());
    CHECK(a.forest.value == b.forest.value);
    CHECK(a.forest.split_attribute == b.forest.split_attribute);
    CHECK(a.sigsqs == b.sigsqs);
    std::size_t leaves = 0;
    for (const int s : b.forest.split_attribute) {
      leaves += s < 0;
    }
    REQUIRE(b.forest.leaf_y_avg.size() == leaves);
    CHECK(std::count_if(b.forest.leaf_y_avg.begin(), b.forest.leaf_y_avg.end(), [](double v) { return std::isfinite(v); }) > 0);
  }
}

TEST_CASE("chains that start from another model's: the last kept sample of each, any number of threads, columns moved") {
  const Data all = data(150, 3);
  const auto old_x = std::make_shared<const bart::Predictors>(*all.x, [] { std::vector<int> r(100); std::iota(r.begin(), r.end(), 0); return r; }(), std::vector<int>{0, 1, 2});
  bart::ModelSpec s = spec(3);
  s.num_samples = 50;  // 17, 17 and 16
  const bart::ModelResult old = bart::build_model(s, old_x, std::vector<double>(all.y.begin(), all.y.begin() + 100), false, 1, nullptr);
  const bart::ForestView view = old.view(s, 3);
  const std::vector<bart::ChainStart> starts = bart::chain_starts(view, old.scale, old.kept_sigsqs.data(), 3, {2, 0, 1}, {}, {});
  REQUIRE(starts.size() == 3);
  const int last[] = {16, 33, 49};
  for (int c = 0; c < 3; c++) {
    CHECK(starts[c].sigsq == old.kept_sigsqs[last[c]]);
    const int first = old.forest.tree_start[last[c] * 10];
    REQUIRE(starts[c].trees.tree_start.size() == 11);
    for (std::size_t i = 0; i < starts[c].trees.value.size(); i++) {
      CHECK(starts[c].trees.value[i] == old.forest.value[first + i]);
      const int j = old.forest.split_attribute[first + i];
      CHECK(starts[c].trees.split_attribute[i] == (j < 0 ? -1 : (j + 2) % 3));
    }
  }
  CHECK_THROWS(bart::chain_starts(view, old.scale, old.kept_sigsqs.data(), 3, {-1, -1, -1}, {}, {}));
  CHECK_THROWS(bart::chain_starts(view, old.scale, old.kept_sigsqs.data(), 3, {0, 1}, {}, {}));
  CHECK_THROWS(bart::chain_starts(view, old.scale, old.kept_sigsqs.data(), 3, {0, 1, 2}, {2.0}, {}));
  CHECK_THROWS(bart::chain_starts(view, old.scale, nullptr, 3, {0, 1, 2}, {}, {}));
  bart::ModelSpec update = s;
  update.settings.num_burn_in = 5;
  update.starts = std::make_shared<const std::vector<bart::ChainStart>>(bart::chain_starts(view, old.scale, old.kept_sigsqs.data(), 3, {0, 1, 2}, {}, {}));
  const bart::ModelResult one = bart::build_model(update, all.x, all.y, true, 1, nullptr), three = bart::build_model(update, all.x, all.y, true, 3, nullptr);
  CHECK(one.forest.value == three.forest.value);
  CHECK(one.sigsqs == three.sigsqs);
  CHECK(one.in_sample_mean == three.in_sample_mean);
  CHECK(one.sigsqs[0] == Catch::Approx(starts[0].sigsq));
  double squares = 0;
  for (int i = 0; i < 150; i++) {
    squares += (one.in_sample_mean[i] - all.y[i]) * (one.in_sample_mean[i] - all.y[i]);
  }
  CHECK(squares / 150 < 0.2);
}
