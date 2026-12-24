#include "bart_core.h"

#include "bart_augment.h"
#include "bart_dpm.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "chain_inspector.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cstdlib>
#include <functional>
#include <map>

// Nonparametric errors (bart_dpm.h)

namespace {

// Every partition of n records as the clusters of the records, numbered in the order of their first records
void partitions(int n, std::vector<int>& at, std::vector<std::vector<int>>& out) {
  if (static_cast<int>(at.size()) == n) {
    out.push_back(at);
    return;
  }
  const int num = at.empty() ? 0 : *std::max_element(at.begin(), at.end()) + 1;
  for (int c = 0; c <= num; c++) {
    at.push_back(c);
    partitions(n, at, out);
    at.pop_back();
  }
}

std::vector<int> in_order_of_first(const int* labels, int n) {
  std::map<int, int> number;
  std::vector<int> out;
  for (int i = 0; i < n; i++) {
    out.push_back(number.emplace(labels[i], static_cast<int>(number.size())).first->second);
  }
  return out;
}

const double NEW_ERROR = 0.3;

struct Exact {
  std::map<std::vector<int>, double> probability;
  std::vector<double> mean, variance;  // the posterior means of mu_i and sigma_i^2
  double concentration = 0;            // of alpha
  double density = 0;                  // of a new error at NEW_ERROR
};

// The posterior of the partition of the errors, from the closed forms with the standard library's functions. alphas and their prior probabilities
Exact enumerate(const std::vector<double>& e, double nu, double lambda, double kappa, const std::vector<double>& alphas, const std::vector<double>& prior) {
  const int n = static_cast<int>(e.size());
  std::vector<std::vector<int>> all;
  std::vector<int> at;
  partitions(n, at, all);
  Exact out;
  out.mean.assign(n, 0);
  out.variance.assign(n, 0);
  double total = 0;
  for (const std::vector<int>& p : all) {
    const int num = *std::max_element(p.begin(), p.end()) + 1;
    double ln = 0;
    std::vector<double> mean(num), variance(num), sizes, rates;
    for (int c = 0; c < num; c++) {
      double size = 0, sum = 0, squares = 0;
      for (int i = 0; i < n; i++) {
        if (p[i] == c) {
          size++, sum += e[i], squares += e[i] * e[i];
        }
      }
      const double a = nu / 2, b = nu * lambda / 2, rate = b + (squares - sum * sum / (kappa + size)) / 2;
      ln += std::lgamma(size) + a * std::log(b) - std::lgamma(a) + std::lgamma(a + size / 2) - (a + size / 2) * std::log(rate) +
            0.5 * std::log(kappa / (kappa + size));
      mean[c] = sum / (kappa + size);
      sizes.push_back(size), rates.push_back(rate);
      variance[c] = rate / (a + size / 2 - 1);
    }
    // the density of a t distribution with 2 a degrees of freedom: that of a new error in a cluster of so many records, with this posterior mean and rate
    const auto t_density = [&](double size, double m, double rate) {
      const double a = (nu + size) / 2, b = rate * (kappa + size + 1) / (kappa + size), d = NEW_ERROR - m;
      return std::exp(std::lgamma(a + 0.5) - std::lgamma(a) - 0.5 * std::log(2 * 3.14159265358979323846 * b) - (a + 0.5) * std::log(1 + d * d / (2 * b)));
    };
    double weight = 0, weight_alpha = 0, density = 0;
    for (std::size_t g = 0; g < alphas.size(); g++) {
      const double w = prior[g] * std::exp(num * std::log(alphas[g]) + std::lgamma(alphas[g]) - std::lgamma(alphas[g] + n));
      weight += w;
      weight_alpha += w * alphas[g];
      density += w * alphas[g] / (n + alphas[g]) * t_density(0, 0, nu * lambda / 2);
      for (int c = 0; c < num; c++) {
        density += w * sizes[c] / (n + alphas[g]) * t_density(sizes[c], mean[c], rates[c]);
      }
    }
    const double w = std::exp(ln) * weight;
    out.probability[p] = w;
    total += w;
    out.concentration += std::exp(ln) * weight_alpha;
    out.density += std::exp(ln) * density;
    for (int i = 0; i < n; i++) {
      out.mean[i] += w * mean[p[i]];
      out.variance[i] += w * variance[p[i]];
    }
  }
  for (auto& p : out.probability) {
    p.second /= total;
  }
  for (int i = 0; i < n; i++) {
    out.mean[i] /= total;
    out.variance[i] /= total;
  }
  out.concentration /= total;
  out.density /= total;
  return out;
}

struct Runs {  // one number per run
  std::vector<double> x;
  double z(double expected) const {
    double mean = 0, squares = 0;
    for (double v : x) {
      mean += v;
    }
    mean /= static_cast<double>(x.size());
    for (double v : x) {
      squares += (v - mean) * (v - mean);
    }
    const double m = static_cast<double>(x.size());
    return (mean - expected) / std::sqrt(squares / (m - 1) / m);
  }
};

bart::ModelSpec spec_of(int trees, int burn_in, int samples, int chains, int seed) {
  bart::ModelSpec spec;
  spec.settings.num_trees = trees;
  spec.settings.num_burn_in = burn_in;
  spec.num_samples = samples;
  spec.num_chains = chains;
  spec.has_seed = true;
  spec.seed = seed;
  return spec;
}

struct Data {
  std::vector<double> x, y;
  int n;
};
// y = 4 x_0 + an error: 0 normal, 1 skewed (exponential - 1), 2 two values with noise, 3 heavy tails (t with 3 degrees of freedom, times 0.5)
Data data(int n, int errors, int seed) {
  bart::Rng rng(seed);
  Data d{std::vector<double>(static_cast<std::size_t>(n) * 2), std::vector<double>(n), n};
  for (double& v : d.x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    const double e = errors == 0   ? 0.5 * rng.gaussian()
                     : errors == 1 ? rng.exponential() - 1
                     : errors == 2 ? (rng.uniform() < 0.3 ? 1.4 : -0.6) + 0.15 * rng.gaussian()
                                   : 0.5 * rng.gaussian() / std::sqrt(rng.std_gamma(1.5) / 1.5);
    d.y[i] = 4 * d.x[i] + e;
  }
  return d;
}

bart::AugmentedModel fit(const Data& d, const bart::ModelSpec& spec, int threads = 1, bool in_sample = false) {
  bart::Augmentation a;
  a.errors.on = true;
  return bart::build_augmented_model(spec, a, std::make_shared<const bart::Predictors>(d.x, d.n, 2), d.y, in_sample ? d.x.data() : nullptr, threads,
                                     [](const std::vector<int>&) {});
}

}  // namespace

TEST_CASE("the partitions of the Dirichlet process have their exact posterior probabilities") {
  const std::vector<double> errors = {-0.42, -0.35, 0.05, 0.1, 0.48, 0.02};
  for (int mode = 0; mode < 3; mode++) {
    bart::ErrorPrior prior;
    prior.on = true;
    prior.nu = mode == 1 ? 3 : 10;
    prior.lambda = 0.01;
    prior.kappa = mode == 1 ? 1.5 : 0.2;
    prior.keep_labels = true;
    std::vector<double> alphas = {1.3}, probabilities = {1};
    if (mode < 2) {
      prior.concentration = 1.3;
    } else {  // sampled on the grid between the alphas for about 1 and 4 clusters
      prior.most_clusters = 4;
      const double divisor = 0.57721566490153286 + std::log(6.0);
      const double least = std::exp(-0.57721566490153286) / divisor, most = std::exp(1 + 0.5 + 1 / 3.0 - 0.57721566490153286) / divisor;
      alphas.clear(), probabilities.clear();
      for (int g = 0; g < 100; g++) {
        alphas.push_back(least + (most - least) * g / 100);
        probabilities.push_back(std::sqrt(1 - g / 100.0));
      }
    }
    const Exact exact = enumerate(errors, prior.nu, prior.lambda, prior.kappa, alphas, probabilities);
    REQUIRE(exact.probability.size() == 203);
#ifdef BART_TESTS_SANITIZED
    const int runs = 20, draws = 2000;
#else
    // to repeat a doubtful result with other seeds and more draws: DPM_SEED=1000 DPM_DRAWS=1000000 ./test_dpm "the partitions*"
    const char* const given = std::getenv("DPM_DRAWS");
    const int runs = 20, draws = given != nullptr ? std::atoi(given) : 100000;
#endif
    std::map<std::vector<int>, Runs> frequency;
    std::vector<Runs> mean(6), variance(6);
    Runs concentration, density;
    for (const auto& p : exact.probability) {
      frequency[p.first].x.assign(runs, 0);
    }
    const char* const first_seed = std::getenv("DPM_SEED");
    for (int run = 0; run < runs; run++) {
      bart::Rng rng((first_seed != nullptr ? std::atoi(first_seed) : 100) + run);
      bart::ErrorMixture mixture(prior, 6);
      mixture.start(rng);
      std::vector<double> means(6, 0.0), variances(6, 0.0);
      double alpha = 0, at_new = 0;
      for (int t = 0; t < 100; t++) {
        mixture.update(rng, errors);
      }
      for (int t = 0; t < draws; t++) {
        mixture.update(rng, errors);
        bart::ErrorDraws draw;
        mixture.record(draw);
        frequency.at(in_order_of_first(draw.labels.data(), 6)).x[run] += 1.0 / draws;
        alpha += draw.concentration[0];
        if (t % 20 == 0) {  // error_density gives it around the mean of the errors
          at_new += 20 * bart::error_density(draw, {NEW_ERROR - draw.means()[0]}, 1, 0.95, 1).mean[0];
        }
        for (int i = 0; i < 6; i++) {
          means[i] += mixture.mean_of(i);
          variances[i] += mixture.variance_of(i);
        }
      }
      concentration.x.push_back(alpha / draws);
      density.x.push_back(at_new / draws);
      for (int i = 0; i < 6; i++) {
        mean[i].x.push_back(means[i] / draws);
        variance[i].x.push_back(variances[i] / draws);
      }
    }
    double distance = 0, squares = 0, largest = 0;
    int cells = 0;
    for (const auto& p : exact.probability) {
      double average = 0;
      for (double v : frequency.at(p.first).x) {
        average += v / runs;
      }
      distance += std::fabs(average - p.second) / 2;
      if (p.second >= 0.002) {
        const double z = frequency.at(p.first).z(p.second);
        squares += z * z;
        largest = std::max(largest, std::fabs(z));
        cells++;
      }
    }
    // z is t distributed with runs - 1 degrees of freedom
    const double ratio = squares / cells / ((runs - 1.0) / (runs - 3.0));
    std::string moments;
    for (int i = 0; i < 6; i++) {
      moments += " " + std::to_string(mean[i].z(exact.mean[i])) + "/" + std::to_string(variance[i].z(exact.variance[i]));
      CHECK(std::fabs(mean[i].z(exact.mean[i])) < 5);
      CHECK(std::fabs(variance[i].z(exact.variance[i])) < 5);
    }
    CHECK(std::fabs(density.z(exact.density)) < 5);
    moments += " density of a new error " + std::to_string(density.z(exact.density));
    if (mode == 2) {
      CHECK(std::fabs(concentration.z(exact.concentration)) < 5);
      moments += " alpha " + std::to_string(concentration.z(exact.concentration));
    }
    WARN("mode " << mode << ": total variation " << distance << ", " << cells << " cells of at least 0.002: mean z^2 " << ratio << ", largest |z| "
                 << largest << "; z of the means/variances:" << moments);
    CHECK(distance < (draws < 100000 ? 0.05 : 0.01));
    CHECK(ratio < 2);
    CHECK(largest < 5.5);
  }
}

TEST_CASE("two modes are found from one cluster") {
  for (int seed = 1; seed <= 5; seed++) {
    bart::Rng rng(seed);
    std::vector<double> errors(1000);
    for (double& e : errors) {
      e = (rng.uniform() < 0.5 ? -0.1 : 0.1) + 0.033 * rng.gaussian();
    }
    bart::ErrorPrior prior;
    prior.on = true;
    prior.resolve(errors, 0.011);
    bart::ErrorMixture mixture(prior, 1000);
    mixture.start(rng);
    int found = 0;
    for (int t = 0; t < 300; t++) {
      mixture.update(rng, errors);
      found += t >= 100 && mixture.num_clusters() >= 2 ? 1 : 0;
    }
    CHECK(found == 200);
  }
}

TEST_CASE("Student's t distribution function") {
  // t distributions with closed forms for 1 and 3 degrees of freedom, and R's pt() for others
  for (double t : {-30.0, -2.0, -0.3, 0.0, 1e-9, 0.7, 5.0}) {
    CHECK(std::fabs(bart::student_t_cdf(t, 1) - (0.5 + std::atan(t) / 3.14159265358979323846)) < 1e-14);
    const double u = t / std::sqrt(3.0);
    CHECK(std::fabs(bart::student_t_cdf(t, 3) - (0.5 + (u / (1 + u * u) + std::atan(u)) / 3.14159265358979323846)) < 1e-14);
    CHECK(std::fabs(bart::student_t_cdf(t, 10) + bart::student_t_cdf(-t, 10) - 1) < 1e-14);
    CHECK(std::fabs(bart::student_t_cdf(t, 10) - bart::student_t_cdf(t, 10.0000000001)) < 1e-9);
  }
  CHECK(std::fabs(bart::student_t_cdf(2.228138851964939, 10) - 0.975) < 1e-10);
  CHECK(bart::student_t_cdf(-bart::INF, 5) == 0);
  CHECK(bart::student_t_cdf(bart::INF, 5) == 1);
}

TEST_CASE("the intervals are the quantiles of the mixture") {
  bart::ErrorDraws e;
  e.nu = 10, e.lambda = 0.02, e.kappa = 0.8, e.num_records = 10;
  e.concentration = {1.5, 0.3};
  e.num_clusters = {2, 1};
  e.clusters = {7, -0.1, 0.01, 3, 0.4, 0.002, 10, 0.05, 0.03};
  e.check(2);
  const double range = 5;
  const std::vector<double> centers = {1, 2, 1.5, 2.25};  // 2 rows x 2 samples
  const std::vector<double> means = e.means();
  const auto cdf = [&](int row, double y) {
    double out = 0;
    int at = 0;
    for (int s = 0; s < 2; s++) {
      const double u = (y - centers[2 * s + row]) / range + means[s], all = 10 + e.concentration[s];
      for (int j = 0; j < e.num_clusters[s]; j++, at++) {
        const double* c = e.clusters.data() + 3 * at;
        out += c[0] / all * 0.5 * std::erfc(-(u - c[1]) / std::sqrt(2 * c[2])) / 2;
      }
      out += e.concentration[s] / all * bart::student_t_cdf(u / std::sqrt(e.lambda * (1 + 1 / e.kappa)), e.nu) / 2;
    }
    return out;
  };
  for (double conf : {0.5, 0.95, 0.999, 0.9999999}) {
    const std::vector<double> ends = bart::error_mixture_intervals(e, centers, 2, range, conf, 1);
    for (int i = 0; i < 2; i++) {
      CHECK(std::fabs(cdf(i, ends[i]) - (1 - conf) / 2) < 1e-10);
      CHECK(std::fabs(cdf(i, ends[2 + i]) - (1 + conf) / 2) < 1e-10);
    }
  }
  // the density: its integral and mean, by the trapezoidal rule, are 1 and 0 in every sample
  std::vector<double> grid;
  for (int g = 0; g <= 40000; g++) {
    grid.push_back(-100 + 0.005 * g);
  }
  const bart::ErrorDensity d = bart::error_density(e, grid, range, 0.95, 2);
  for (int s = 0; s < 2; s++) {
    double mass = 0, mean = 0;
    for (std::size_t g = 0; g < grid.size(); g++) {
      mass += 0.005 * d.draws[s * grid.size() + g];
      mean += 0.005 * d.draws[s * grid.size() + g] * grid[g];
    }
    CHECK(std::fabs(mass - 1) < 1e-6);
    CHECK(std::fabs(mean) < 1e-5);
  }
  for (double conf : {0.0, 1.0}) {
    CHECK_THROWS_AS(bart::error_mixture_intervals(e, centers, 2, range, conf, 1), std::invalid_argument);
  }
}

TEST_CASE("models with nonparametric errors: bits, clusters, density and coverage") {
  for (int errors = 0; errors < 4; errors++) {
    const Data d = data(400, errors, 5 + errors), more = data(2000, errors, 50 + errors);
    const bart::ModelSpec spec = spec_of(20, 200, 300, 2, 3);
    const bart::AugmentedModel one = fit(d, spec, 1, true), two = fit(d, spec, 2, true);
    REQUIRE(one.fit.errors.clusters == two.fit.errors.clusters);
    REQUIRE(one.fit.errors.concentration == two.fit.errors.concentration);
    REQUIRE(one.result.forest.value == two.result.forest.value);
    REQUIRE(one.result.sigsqs == two.result.sigsqs);
    REQUIRE(one.result.in_sample_mean == two.result.in_sample_mean);
    one.fit.errors.check(300);
    const bart::ForestView view = one.result.view(spec, 2);
    const bart::AugmentedPosterior p = bart::augmented_posterior(view, nullptr, one.fit, more.x.data(), more.n, nullptr, nullptr, false, 2);
    const std::vector<double> ends = bart::response_intervals(one.fit, p, 0.9, 1);
    CHECK(ends == bart::response_intervals(one.fit, p, 0.9, 3));
    double covered = 0, squares = 0, width = 0, clusters = 0;
    for (int i = 0; i < more.n; i++) {
      covered += more.y[i] >= ends[i] && more.y[i] <= ends[more.n + i] ? 1.0 / more.n : 0;
      squares += (p.mean[i] - 4 * more.x[i]) * (p.mean[i] - 4 * more.x[i]) / more.n;
      width += (ends[more.n + i] - ends[i]) / more.n;
    }
    for (int k : one.fit.errors.num_clusters) {
      clusters += k / 300.0;
    }
    WARN("errors " << errors << ": coverage of 90% intervals " << covered << ", width " << width << ", RMSE of f " << std::sqrt(squares) << ", clusters "
                   << clusters);
    CHECK(covered > 0.85);
    // two narrow clusters: the base measure, whose scale is that of all errors together, widens them, so the intervals cover more
    CHECK(covered < (errors == 2 ? 1 : 0.95));
    CHECK(width < 3.6);
    CHECK(std::sqrt(squares) < 0.3);
    if (errors == 2) {  // two values: the density between them is low
      const bart::ErrorDensity density = bart::error_density(one.fit.errors, {-0.6, 0.4, 1.4}, one.fit.scale.y_max - one.fit.scale.y_min, 0.95, 1);
      CHECK(density.mean[1] < 0.25 * density.mean[0]);
      CHECK(density.mean[1] < 0.5 * density.mean[2]);
    }
  }
}

TEST_CASE("the state of a chain with nonparametric errors is right after every iteration") {
  for (int mode = 0; mode < 3; mode++) {
    const Data d = data(80, 1 + mode, 20 + mode);
    bart::Settings s;
    s.num_trees = 6;
    s.alpha = 0.99;
    s.beta = 0.5;
    s.sample_k = mode == 1;
    s.sparse = s.dispersed_starts = mode == 2;
    auto a = std::make_shared<bart::Augmentation>();
    a->errors.on = true;
    a->errors.keep_labels = true;
    if (mode == 1) {
      a->num_linear = 1;
      a->linear_x.assign(d.x.begin(), d.x.begin() + 80);
    }
    const auto response = std::make_shared<const bart::Response>(d.y, s);
    const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, 2);
    bart::Chain chain(x, response, s, 120, 100, bart::Rng(mode));
    chain.set_extension(bart::make_extension(a, s, x, response, 120, 100, bart::Rng(mode, 5)));
    while (chain.iterate()) {
      REQUIRE(bart::ChainInspector::check(chain) == "");
      REQUIRE(chain.sigsqs()[chain.iteration()] > 0);
    }
    const bart::ErrorDraws* e = chain.extension()->error_draws();
    REQUIRE(e != nullptr);
    e->check(static_cast<int>(e->concentration.size()));
    REQUIRE(e->labels.size() == 80 * e->concentration.size());
    // the sizes of the clusters are those of the labels
    std::size_t at = 0;
    for (std::size_t t = 0; t < e->num_clusters.size(); t++) {
      std::vector<int> size(e->num_clusters[t], 0);
      for (int i = 0; i < 80; i++) {
        size.at(e->labels[80 * t + i])++;
      }
      for (int c = 0; c < e->num_clusters[t]; c++, at++) {
        REQUIRE(e->clusters[3 * at] == size[c]);
      }
    }
  }
}

TEST_CASE("the model file holds nonparametric errors and refuses damaged ones") {
  const Data d = data(60, 1, 2);
  const bart::ModelSpec spec = spec_of(5, 20, 12, 1, 3);
  const bart::AugmentedModel m = fit(d, spec);
  bart::StoredModel s;
  s.kind = bart::augmented_kind(m.fit);
  REQUIRE(s.kind == bart::ModelKind::nonparametric_errors);
  s.columns = {{"a", false, {}}, {"b", false, {}}};
  bart::StoredForest f;
  f.num_trees = 5, f.num_samples = 12;
  f.y_min = m.fit.scale.y_min, f.y_max = m.fit.scale.y_max;
  f.features = {"a", "b"};
  f.forest = m.result.forest;
  f.kept_sigsqs = m.fit.kept_sigsqs;
  s.forests.emplace_back("model", f);
  bart::store_augmented_fit(m.fit, s);
  const std::vector<std::uint8_t> bytes = bart::serialize_model(s);
  const bart::StoredModel back = bart::deserialize_model(bytes.data(), bytes.size());
  const bart::AugmentedFit again = bart::augmented_fit_of(back, "model");
  CHECK(again.errors.clusters == m.fit.errors.clusters);
  CHECK(again.errors.num_clusters == m.fit.errors.num_clusters);
  CHECK(again.errors.concentration == m.fit.errors.concentration);
  CHECK(again.errors.num_records == 60);
  // every way in which the variable-length numbers may not fit
  const auto refused = [&](const char* name, const std::function<void(std::vector<double>&)>& change) {
    bart::StoredModel damaged = s;
    change(damaged.numbers[name]);
    INFO(name);
    CHECK_THROWS_AS(bart::serialize_model(damaged), std::invalid_argument);
    CHECK_THROWS_AS(bart::augmented_fit_of(damaged, "model"), std::invalid_argument);
  };
  refused("error_num_clusters", [](std::vector<double>& v) { v[0] += 1; });
  refused("error_num_clusters", [](std::vector<double>& v) { v[0] = -1; });
  refused("error_num_clusters", [](std::vector<double>& v) { v[0] = 1e300; });
  refused("error_num_clusters", [](std::vector<double>& v) { v[0] = bart::NaN; });
  refused("error_num_clusters", [](std::vector<double>& v) { v[0] = 1.5; });
  refused("error_num_clusters", [](std::vector<double>& v) { v.pop_back(); });
  refused("error_num_clusters", [](std::vector<double>& v) { v.back() = 2147483647; });
  refused("error_clusters", [](std::vector<double>& v) { v.pop_back(); });
  refused("error_clusters", [](std::vector<double>& v) { v.resize(v.size() - 3); });
  refused("error_clusters", [](std::vector<double>& v) { v.clear(); });
  refused("error_clusters", [](std::vector<double>& v) { v[0] += 1; });
  refused("error_clusters", [](std::vector<double>& v) { v[2] = 0; });
  refused("error_clusters", [](std::vector<double>& v) { v[1] = bart::INF; });
  refused("error_concentration", [](std::vector<double>& v) { v[3] = -1; });
  refused("error_concentration", [](std::vector<double>& v) { v.push_back(1); });
  refused("error_base", [](std::vector<double>& v) { v[0] = 2; });
  refused("error_base", [](std::vector<double>& v) { v[3] = 61; });
  refused("error_base", [](std::vector<double>& v) { v.pop_back(); });
  bart::StoredModel other = s;
  other.kind = bart::ModelKind::linear_part;  // which has normal errors
  CHECK_THROWS_AS(bart::serialize_model(other), std::invalid_argument);
  other = s;
  other.numbers.erase("error_base");
  CHECK_THROWS_AS(bart::serialize_model(other), std::invalid_argument);
  for (const char* name : {"error_base", "error_concentration", "error_num_clusters", "error_clusters"}) {
    other.numbers.erase(name);
  }
  CHECK_THROWS_AS(bart::serialize_model(other), std::invalid_argument);
  // files cut short or with a changed byte are refused or read as something consistent, never a crash
  for (std::size_t cut = 0; cut < bytes.size(); cut += 97) {
    CHECK_THROWS_AS(bart::deserialize_model(bytes.data(), cut), std::invalid_argument);
  }
  bart::Rng rng(9);
  for (int k = 0; k < 3000; k++) {
    std::vector<std::uint8_t> changed = bytes;
    changed[static_cast<std::size_t>(rng.uniform() * bytes.size())] = static_cast<std::uint8_t>(rng.uniform() * 256);
    try {
      const bart::StoredModel read = bart::deserialize_model(changed.data(), changed.size());
      if (read.kind == bart::ModelKind::nonparametric_errors) {
        const bart::AugmentedFit g = bart::augmented_fit_of(read, "model");
        const bart::StoredForest& trees = read.forest("model");
        if (g.num_linear == 0 && trees.features.size() == 2) {
          bart::augmented_posterior(trees.view(), nullptr, g, d.x.data(), d.n, nullptr, nullptr, false, 1);
        }
      }
    } catch (const std::invalid_argument&) {
    }
  }
}

TEST_CASE("nonparametric errors refuse what they cannot be combined with") {
  const Data d = data(30, 0, 1);
  bart::Settings s;
  bart::Augmentation a;
  a.errors.on = true;
  a.check(30, s);
  CHECK(a.any());
  const auto refused = [&](const std::function<void(bart::Augmentation&, bart::Settings&)>& change) {
    bart::Augmentation b = a;
    bart::Settings t = s;
    change(b, t);
    CHECK_THROWS_AS(b.check(30, t), std::invalid_argument);
  };
  refused([](bart::Augmentation&, bart::Settings& t) { t.classification = true; });
  refused([](bart::Augmentation&, bart::Settings& t) { t.num_warm_start = 3; });
  refused([](bart::Augmentation& b, bart::Settings&) { b.num_groups = 1, b.group.assign(30, 0); });
  refused([&](bart::Augmentation& b, bart::Settings&) { b.upper = d.y; });
  refused([](bart::Augmentation& b, bart::Settings&) { b.variance_trees = 5; });
  refused([](bart::Augmentation& b, bart::Settings&) { b.treatment.assign(30, 1.0); });
  refused([](bart::Augmentation& b, bart::Settings&) { b.weights.assign(30, 1.0); });
  refused([](bart::Augmentation& b, bart::Settings&) { b.fixed_sigsq = 1; });
  refused([](bart::Augmentation& b, bart::Settings&) { b.errors.nu = 2; });
  refused([](bart::Augmentation& b, bart::Settings&) { b.errors.concentration = 0; });
  refused([](bart::Augmentation& b, bart::Settings&) { b.errors.most_clusters = 1; });
}
