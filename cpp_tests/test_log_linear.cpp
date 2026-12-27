#include "bart_core.h"

#include "bart_augment.h"
#include "bart_log_linear.h"
#include "bart_math.h"
#include "bart_multiclass.h"
#include "bart_rng.h"
#include "bart_wrappers.h"

#include "chain_inspector.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <numeric>

namespace {

struct Data {
  int n, p;
  std::vector<double> x, exposure, y;
  std::vector<int> classes;
  std::shared_ptr<const bart::Predictors> predictors() const { return std::make_shared<const bart::Predictors>(x, n, p); }
};

Data data(int n, int p) {
  bart::Rng rng(4);
  Data d{n, p, std::vector<double>(static_cast<std::size_t>(n) * p), std::vector<double>(n), std::vector<double>(n), std::vector<int>(n)};
  for (double& v : d.x) {
    v = std::floor(20 * rng.uniform()) / 20;  // with ties
  }
  for (int i = 0; i < n; i++) {
    d.exposure[i] = 0.5 + rng.uniform();
    d.y[i] = std::floor(rng.exponential() * d.exposure[i] * 4 * std::exp(d.x[i] - 0.5));  // with zeros
    const double w[3] = {2 * d.x[i] + rng.gaussian(), 2 * d.x[i + n] + rng.gaussian(), rng.gaussian()};
    d.classes[i] = static_cast<int>(std::max_element(w, w + 3) - w);
  }
  return d;
}

bart::ModelSpec spec(int num_chains = 1) {
  bart::ModelSpec s;
  s.settings.classification = true;
  s.settings.num_trees = 10;
  s.settings.num_burn_in = 30;
  s.num_samples = 60;
  s.num_chains = num_chains;
  s.has_seed = true;
  s.seed = 17;
  return s;
}

bart::DataColumn column(const std::string& name, const double* values) {
  bart::DataColumn c;
  c.name = name;
  c.numbers = values;
  return c;
}

class Nothing : public bart::ChainExtension {
 public:
  void start(bart::Chain&) override {}
  void before_trees(bart::Chain&) override {}
  void after_trees(bart::Chain&) override {}
};

}  // namespace

TEST_CASE("digamma, trigamma and the incomplete beta function agree with R") {
  const double digammas[][2] = {{0.01, -100.56088545786868}, {1, -0.57721566490153286}, {2.5, 0.70315664064524319}, {100, 4.6001618527380874}};
  for (const auto& v : digammas) {
    CHECK(std::fabs(bart::digamma(v[0]) - v[1]) < 1e-13 * (1 + std::fabs(v[1])));
  }
  const double pi = 3.14159265358979323846;
  CHECK(std::fabs(bart::trigamma(1) - pi * pi / 6) < 1e-14);
  CHECK(std::fabs(bart::trigamma(0.5) - pi * pi / 2) < 1e-14);
  for (double x : {0.3, 4.0, 30.0}) {  // the derivative
    CHECK(std::fabs((bart::digamma(x + 1e-5) - bart::digamma(x - 1e-5)) / 2e-5 - bart::trigamma(x)) < 1e-6);
    CHECK(std::fabs((bart::log_gamma(x + 1e-5) - bart::log_gamma(x - 1e-5)) / 2e-5 - bart::digamma(x)) < 1e-6);
  }
  // I_x(a, 1) = x^a, I_x(1, b) = 1 - (1 - x)^b, and the binomial tail
  for (double x : {0.001, 0.3, 0.5, 0.9, 0.9999}) {
    CHECK(std::fabs(bart::beta_cdf(x, 2.5, 1) - std::pow(x, 2.5)) < 1e-14);
    CHECK(std::fabs(bart::beta_cdf(x, 1, 7) - (1 - std::pow(1 - x, 7))) < 1e-14);
    CHECK(std::fabs(bart::beta_cdf(x, 3, 2) - (4 * x * x * x * (1 - x) + x * x * x * x)) < 1e-14);
  }
}

TEST_CASE("the leaf prior gives the sum of the trees the mean 0 and the standard deviation asked for") {
  for (int m : {1, 5, 50, 200}) {
    for (double sd : {0.1, 1.0, 2.5}) {
      const bart::RateLeafPrior prior = bart::rate_leaf_prior(sd, m);
      CHECK(std::fabs(m * bart::trigamma(prior.shape) - sd * sd) < 1e-10 * sd * sd);
      CHECK(std::fabs(bart::digamma(prior.shape) - std::log(prior.rate)) < 1e-12);
    }
  }
  const bart::RateLeafPrior prior = bart::rate_leaf_prior(bart::logit_prior_sd(2), 100);  // Murray's approximation c = m / a^2 + 1/2, d = m / a^2
  CHECK(std::fabs(prior.shape / (100 / 6.125 + 0.5) - 1) < 0.01);
  CHECK(std::fabs(prior.rate / (100 / 6.125) - 1) < 0.01);
  CHECK_THROWS(bart::rate_leaf_prior(0, 10));
}

TEST_CASE("the state of a chain with counts is right after every iteration") {
  const Data d = data(80, 3);
  for (int mode = 0; mode < 4; mode++) {
    bart::Settings s = spec().settings;
    s.num_trees = 6;
    s.alpha = 0.99;
    s.beta = 0.5;
    s.log_rate_leaves = true;
    s.variance_leaf_shape = 2;
    s.variance_leaf_rate = 1.5;
    s.change_any_node = mode % 2 == 1;
    s.sparse = mode >= 2;
    s.keep_leaf_y_avg = true;
    bart::Chain chain(d.predictors(), std::make_shared<const bart::Response>(std::vector<double>(d.n, 0.0), s), s, 150, 100, bart::Rng(mode));
    chain.set_extension(std::make_unique<Nothing>());
    std::vector<double> y = d.y;
    if (mode == 3) {  // sums of counts beyond the table of log Gammas
      for (double& v : y) {
        v *= 1e6;
      }
    }
    chain.set_counts(y);
    while (chain.iterate()) {
      INFO("mode " << mode << ", iteration " << chain.iteration());
      REQUIRE(bart::ChainInspector::check(chain) == "");
    }
    CHECK_THROWS(chain.set_counts(d.y));  // too late
  }
  bart::Settings s = spec().settings;
  const auto response = std::make_shared<const bart::Response>(std::vector<double>(d.n, 0.0), s);
  bart::Chain plain(d.predictors(), response, s, 10, 5, bart::Rng(1));
  CHECK_THROWS(plain.set_counts(d.y));
}

TEST_CASE("the class probabilities are the softmax of the forests") {
  const double g[] = {800, 801, 799.5};
  double p[3];
  bart::softmax(g, 3, p);
  const double total = std::exp(-1.0) + 1 + std::exp(-1.5);
  CHECK(std::fabs(p[0] - std::exp(-1.0) / total) < 1e-15);
  CHECK(std::fabs(p[1] - 1 / total) < 1e-15);
  CHECK(std::fabs(p[2] - std::exp(-1.5) / total) < 1e-15);
}

TEST_CASE("log-linear models have the same bits for any number of threads") {
  const Data d = data(150, 3);
  const bart::MultinomialResult a = bart::build_logit(spec(3), 3, d.predictors(), d.classes, 1, nullptr),
                                b = bart::build_logit(spec(3), 3, d.predictors(), d.classes, 3, nullptr);
  REQUIRE(a.forests.size() == 3);
  for (int k = 0; k < 3; k++) {
    CHECK(a.forests[k].tree_start.size() == 601);
    CHECK(a.forests[k].value == b.forests[k].value);
  }
  for (bool negative_binomial : {false, true}) {
    bart::CountSpec c;
    c.model = spec(3);
    c.negative_binomial = negative_binomial;
    c.exposure = d.exposure;
    const bart::CountResult one = bart::build_count(c, d.predictors(), d.y, 1, nullptr), three = bart::build_count(c, d.predictors(), d.y, 3, nullptr);
    CHECK(one.model.forest.value == three.model.forest.value);
    CHECK(one.dispersion == three.dispersion);
    CHECK(one.dispersion.size() == (negative_binomial ? 60u : 0u));
    CHECK(one.dispersion_trace.size() == (negative_binomial ? 3u * 51 : 0u));
  }
}

TEST_CASE("the predictive distribution of a count") {
  const double mean[] = {0.7, 3, 12, 40}, kappa[] = {0.5, 2, 9, 1000};
  // the distribution functions by adding up the probabilities
  for (int s = 0; s < 4; s++) {
    double poisson = std::exp(-mean[s]), nb = std::pow(kappa[s] / (kappa[s] + mean[s]), kappa[s]), sum_poisson = 0, sum_nb = 0;
    for (int q = 0; q < 100; q++) {
      sum_poisson += poisson;
      sum_nb += nb;
      REQUIRE(std::fabs(bart::count_cdf(q, mean[s], bart::INF) - sum_poisson) < 1e-12);
      REQUIRE(std::fabs(bart::count_cdf(q, mean[s], kappa[s]) - sum_nb) < 1e-11);
      poisson *= mean[s] / (q + 1);
      nb *= (kappa[s] + q) / (q + 1) * mean[s] / (kappa[s] + mean[s]);
    }
  }
  for (const double* dispersion : {static_cast<const double*>(nullptr), kappa}) {
    for (double scale : {0.001, 1.0, 300.0, 1e7}) {
      std::vector<double> means(mean, mean + 4);
      for (double& m : means) {
        m *= scale;
      }
      const auto cdf = [&](double q) {
        double sum = 0;
        for (int s = 0; s < 4; s++) {
          sum += bart::count_cdf(q, means[s], dispersion == nullptr ? bart::INF : kappa[s]) / 4;
        }
        return sum;
      };
      const bart::CountPredictive p = bart::count_predictive(means.data(), dispersion, 4, 0.9);
      INFO("scale " << scale << ": " << p.lower << " " << p.upper);
      CHECK(cdf(p.lower) >= 0.05);
      CHECK((p.lower == 0 || cdf(p.lower - 1) < 0.05));
      CHECK(cdf(p.upper) >= 0.95);
      CHECK((p.upper == 0 || cdf(p.upper - 1) < 0.95));
      CHECK(std::fabs(p.prob_zero - cdf(0)) < 1e-12);
    }
  }
}

TEST_CASE("the range of the rates sets the default prior of a count model") {
  CHECK(std::fabs(bart::count_log_range({1, 1, 1, 5}, {}) - std::log(2.5)) < 1e-14);
  CHECK(std::fabs(bart::count_log_range({0, 2, 2, 4}, {}) - std::log(4.0)) < 1e-14);  // the zero as 1/2
  CHECK(bart::count_log_range({3, 3, 3}, {}) == 0.2);
  // one event in a short time does not make a high rate
  CHECK(bart::count_log_range({10, 10, 10, 1}, {1, 1, 1, 1e-6}) == 0.2);
}

TEST_CASE("a count model finds the rates, and models with wrong data are errors") {
  bart::Rng rng(8);
  const int n = 600;
  std::vector<double> x(2 * n), exposure(n), y(n);
  for (int i = 0; i < n; i++) {
    x[i] = rng.uniform();
    x[n + i] = rng.uniform();
    exposure[i] = 1 + 3 * rng.uniform();
    const double mean = exposure[i] * (x[i] > 0.5 ? 6 : 1.5);
    double time = rng.exponential();  // a Poisson number: the events of a process in a time of length mean
    while (time < mean) {
      y[i]++;
      time += rng.exponential();
    }
  }
  const std::vector<bart::DataColumn> columns = {column("a", x.data()), column("b", x.data() + n)};
  bart::CountOptions o;
  o.num_burn_in = 200;
  o.num_samples = 300;
  o.num_chains = 1;
  o.has_seed = true;
  o.seed = 5;
  o.exposure = exposure;
  const bart::CountFit fit = bart::fit_count(columns, n, y.data(), o, 1, nullptr);
  const double a[] = {0.25, 0.75}, b[] = {0.5, 0.5}, twice[] = {2, 2};
  const std::vector<bart::DataColumn> rows = {column("a", a), column("b", b)};
  const bart::CountPrediction p = bart::count_at(bart::view_of(fit.model), fit.ln_base_rate, nullptr, fit.features, rows, 2, twice, 0.95, true, 1);
  // within about 2 posterior standard deviations of the rate at one point, which are about 12% each
  CHECK(std::fabs(p.mean.mean[0] / 3 - 1) < 0.25);
  CHECK(std::fabs(p.mean.mean[1] / 12 - 1) < 0.25);
  // the expected counts of the training data add up to the counts much more closely
  const bart::CountPrediction all = bart::count_at(bart::view_of(fit.model), fit.ln_base_rate, nullptr, fit.features, columns, n, exposure.data(), 0.95, false, 1);
  CHECK(std::fabs(std::accumulate(all.mean.mean.begin(), all.mean.mean.end(), 0.0) / std::accumulate(y.begin(), y.end(), 0.0) - 1) < 0.01);
  CHECK(p.mean_draws.size() == 600);

  const auto fails = [&](const std::function<void(bart::CountOptions&, std::vector<double>&)>& change) {
    bart::CountOptions bad = o;
    std::vector<double> z = y;
    change(bad, z);
    CHECK_THROWS_AS(bart::fit_count(columns, n, z.data(), bad, 1, nullptr), std::invalid_argument);
  };
  fails([](bart::CountOptions&, std::vector<double>& z) { z[3] = -1; });
  fails([](bart::CountOptions&, std::vector<double>& z) { z[3] = 0.5; });
  fails([](bart::CountOptions&, std::vector<double>& z) { std::fill(z.begin(), z.end(), 0.0); });
  fails([](bart::CountOptions&, std::vector<double>& z) { z[3] = 1e12; });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.exposure[2] = 0; });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.exposure.pop_back(); });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.sample_k = 1; });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.num_warm_start = 5; });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.dispersed_starts = true; });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.prior_sd = -1; });
  fails([](bart::CountOptions& b, std::vector<double>&) { b.dispersion_a = 0; });
}

TEST_CASE("log-linear models in the model file") {
  const Data d = data(90, 2);
  bart::MulticlassSpec s;
  s.model = spec();
  s.method = bart::MulticlassMethod::logit;
  const bart::MulticlassModel m = bart::build_multiclass(s, d.x.data(), d.n, d.p, d.classes, 1, nullptr);
  bart::MulticlassFileInfo info;
  info.class_labels = {"a", "b", "c"};
  info.features = {"x1", "x2"};
  info.columns = {{"x1", false, {}}, {"x2", false, {}}};
  const std::vector<std::uint8_t> bytes = bart::serialize_model(bart::stored_multiclass(m, info));
  const bart::StoredModel stored = bart::deserialize_model(bytes.data(), bytes.size());
  CHECK(stored.kind == bart::ModelKind::multiclass_logit);
  const bart::MulticlassModel back = bart::multiclass_of_stored(stored, nullptr);
  CHECK(back.method == bart::MulticlassMethod::logit);
  std::vector<double> before(d.n * 3), after(d.n * 3);
  bart::multiclass_probabilities(bart::view_of(m), d.x.data(), d.n, 500, 1, nullptr, before.data());
  bart::multiclass_probabilities(bart::view_of(back), d.x.data(), d.n, 500, 1, nullptr, after.data());
  CHECK(before == after);
  for (int i = 0; i < d.n; i++) {
    CHECK(std::fabs(before[i] + before[i + d.n] + before[i + 2 * d.n] - 1) < 1e-12);
  }

  bart::CountOptions o;
  o.num_trees = 5;
  o.num_burn_in = 10;
  o.num_samples = 20;
  o.num_chains = 1;
  o.negative_binomial = true;
  const std::vector<bart::DataColumn> columns = {column("x1", d.x.data())};
  const bart::CountFit fit = bart::fit_count(columns, d.n, d.y.data(), o, 1, nullptr);
  bart::StoredModel count;
  count.kind = bart::ModelKind::count;
  count.columns = {{"x1", false, {}}};
  count.forests.emplace_back("intensity", bart::stored_forest(fit.model, fit.features));
  count.numbers["ln_base_rate"] = {fit.ln_base_rate};
  count.numbers["dispersion"] = fit.dispersion;
  const std::vector<std::uint8_t> file = bart::serialize_model(count);
  CHECK(bart::serialize_model(bart::deserialize_model(file.data(), file.size())) == file);
  count.numbers["dispersion"].pop_back();
  CHECK_THROWS(bart::serialize_model(count));
}
