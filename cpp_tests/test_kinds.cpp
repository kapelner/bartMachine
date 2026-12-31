// The model kinds of the additions to the sampler in the model file (kinds 30-35), the causal summaries of a Bayesian causal forest, and the
// survival curves of accelerated failure time fits
#include "bart_core.h"

#include "bart_augment.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_wrappers.h"

#include "catch_amalgamated.hpp"

#include <cmath>

namespace {

struct Data {
  int n = 0, p = 3;
  std::vector<double> x, y, treatment;
  std::vector<int> group, level;
};

Data data(int n, std::uint32_t seed) {
  bart::Rng rng(seed);
  Data d;
  d.n = n;
  d.x.resize(static_cast<std::size_t>(n) * 3);
  d.y.resize(n);
  d.treatment.resize(n);
  d.group.resize(n);
  d.level.resize(n);
  for (double& v : d.x) {
    v = rng.uniform();
  }
  for (int i = 0; i < n; i++) {
    d.group[i] = static_cast<int>(rng.uniform() * 4);
    d.treatment[i] = rng.uniform() < 0.5 ? 1 : 0;
    d.y[i] = 2 * d.x[i] + std::sin(3 * d.x[n + i]) + 0.5 * d.group[i] + d.treatment[i] * (1 + d.x[n + i]) + (0.2 + d.x[2 * n + i]) * rng.gaussian();
    d.level[i] = d.y[i] < 0.5 ? 0 : d.y[i] < 1.5 ? 1 : d.y[i] < 2.5 ? 2 : 3;
  }
  return d;
}

bart::ModelSpec small_spec() {
  bart::ModelSpec spec;
  spec.settings.num_trees = 8;
  spec.settings.num_burn_in = 40;
  spec.num_samples = 60;
  spec.num_chains = 2;
  spec.has_seed = true;
  spec.seed = 5;
  return spec;
}

bart::StoredForest stored(const bart::ModelSpec& spec, const bart::ModelResult& r, const bart::ForestArrays& arrays, int p, bool second) {
  bart::StoredForest f;
  f.classification = second ? false : spec.settings.classification;
  f.num_trees = arrays.tree_start.size() > 1 ? static_cast<int>((arrays.tree_start.size() - 1) / spec.num_samples) : 0;
  f.num_samples = spec.num_samples;
  f.num_chains = spec.num_chains;
  f.has_seed = spec.has_seed;
  f.seed = spec.seed;
  f.y_min = second ? -0.5 : r.scale.y_min;
  f.y_max = second ? 0.5 : r.scale.y_max;
  for (int j = 0; j < p; j++) {
    f.features.push_back("x" + std::to_string(j + 1));
  }
  f.forest = arrays;
  f.forest.leaf_y_avg.clear();
  if (!second && !f.classification) {
    f.kept_sigsqs = r.kept_sigsqs;
  }
  return f;
}

const std::vector<bart::StoredColumn> COLUMNS = {{"x1", false, {}}, {"x2", false, {}}, {"x3", false, {}}};

bart::StoredModel reread(const bart::StoredModel& m) {
  const std::vector<std::uint8_t> bytes = bart::serialize_model(m);
  REQUIRE(bart::model_file_version(bytes.data(), bytes.size()) == 3);
  const bart::StoredModel back = bart::deserialize_model(bytes.data(), bytes.size());
  REQUIRE(bart::serialize_model(back) == bytes);
  return back;
}

}  // namespace

TEST_CASE("models with additions read back from the model file to the same bytes and the same posterior") {
  const Data d = data(150, 7);
  const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
  std::vector<double> raw_linear(d.n);
  for (int i = 0; i < d.n; i++) {
    raw_linear[i] = 10 * d.x[i] + 4;
  }
  struct Case {
    const char* name;
    bart::ModelKind kind;
    bart::Augmentation a;
    bool classification;
  };
  std::vector<Case> cases(4);
  cases[0] = {"linear part", bart::ModelKind::linear_part, {}, false};
  cases[0].a.num_linear = 1;
  cases[0].a.linear_x = raw_linear;
  cases[1] = {"random intercepts", bart::ModelKind::random_intercepts, {}, false};
  cases[1].a.num_groups = 4;
  cases[1].a.group = d.group;
  cases[2] = {"ordinal", bart::ModelKind::ordinal, {}, true};
  cases[2].a.num_levels = 4;
  cases[2].a.level = d.level;
  cases[3] = {"heteroskedastic", bart::ModelKind::heteroskedastic, {}, false};
  cases[3].a.variance_trees = 5;
  for (const Case& c : cases) {
    INFO(c.name);
    bart::ModelSpec spec = small_spec();
    spec.settings.classification = c.classification;
    const bart::AugmentedModel m = bart::build_augmented_model(spec, c.a, x, d.y, nullptr, 1, nullptr);
    CHECK(bart::augmented_kind(m.fit) == c.kind);
    bart::StoredModel s;
    s.kind = bart::augmented_kind(m.fit);
    s.columns = COLUMNS;
    s.forests.emplace_back("model", stored(spec, m.result, m.result.forest, d.p, false));
    if (m.fit.heteroskedastic) {
      s.forests.emplace_back("variance", stored(spec, m.result, m.result.second_forest, d.p, true));
    }
    bart::store_augmented_fit(m.fit, s);
    if (m.fit.num_levels > 0) {
      s.texts["y_levels"] = {"a", "b", "c", "d"};
    }
    const bart::StoredModel back = reread(s);
    const bart::AugmentedFit fit = bart::augmented_fit_of(back, "model");
    const bart::ForestView second = back.has_forest("variance") ? back.forest("variance").view() : bart::ForestView{};
    const bart::ForestView second_before = m.fit.heteroskedastic ? s.forest("variance").view() : bart::ForestView{};
    const bart::AugmentedPosterior after = bart::augmented_posterior(back.forest("model").view(), back.has_forest("variance") ? &second : nullptr, fit,
                                                                     d.x.data(), d.n, raw_linear.data(), d.group.data(), true, 1);
    const bart::AugmentedPosterior before = bart::augmented_posterior(m.result.view(spec, d.p), m.fit.heteroskedastic ? &second_before : nullptr, m.fit,
                                                                      d.x.data(), d.n, raw_linear.data(), d.group.data(), true, 1);
    CHECK(after.draws == before.draws);
    CHECK(after.noise_variance == before.noise_variance);
    CHECK(after.class_probs == before.class_probs);
  }
  // an ordinal model needs its levels, a heteroskedastic one its variance forest
  bart::ModelSpec spec = small_spec();
  bart::Augmentation a;
  a.variance_trees = 5;
  const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
  bart::StoredModel s;
  s.kind = bart::ModelKind::heteroskedastic;
  s.columns = COLUMNS;
  s.forests.emplace_back("model", stored(spec, m.result, m.result.forest, d.p, false));
  bart::store_augmented_fit(m.fit, s);
  CHECK_THROWS(bart::serialize_model(s));
  // its prior is stored where it is not the default, and only of such a model
  s.forests.emplace_back("variance", stored(spec, m.result, m.result.second_forest, d.p, true));
  s.numbers["variance_prior_sd"] = {0.5};
  CHECK(reread(s).numbers.at("variance_prior_sd") == std::vector<double>{0.5});
  s.numbers["variance_prior_sd"] = {0};
  CHECK_THROWS(bart::serialize_model(s));
  bart::StoredModel plain;
  plain.kind = cases[0].kind;
  const bart::AugmentedModel linear = bart::build_augmented_model(spec, cases[0].a, x, d.y, nullptr, 1, nullptr);
  plain.columns = COLUMNS;
  plain.forests.emplace_back("model", stored(spec, linear.result, linear.result.forest, d.p, false));
  bart::store_augmented_fit(linear.fit, plain);
  CHECK_NOTHROW(bart::serialize_model(plain));
  plain.numbers["variance_prior_sd"] = {0.5};
  CHECK_THROWS(bart::serialize_model(plain));
}

TEST_CASE("Bayesian causal forests: the file keeps both forests, and the causal summaries are those of mu and mu + b") {
  const Data d = data(150, 9);
  const auto x = std::make_shared<const bart::Predictors>(d.x, d.n, d.p);
  bart::ModelSpec spec = small_spec();
  bart::Augmentation a;
  a.treatment = d.treatment;
  a.effect_trees = 6;
  const bart::AugmentedModel m = bart::build_augmented_model(spec, a, x, d.y, nullptr, 1, nullptr);
  CHECK(bart::augmented_kind(m.fit) == bart::ModelKind::bcf);
  bart::StoredModel s;
  s.kind = bart::ModelKind::bcf;
  s.columns = COLUMNS;
  s.forests.emplace_back("mu", stored(spec, m.result, m.result.forest, d.p, false));
  s.forests.emplace_back("effect", stored(spec, m.result, m.result.second_forest, d.p, true));
  bart::store_augmented_fit(m.fit, s);
  const bart::StoredModel back = reread(s);
  const bart::ModelView mu = bart::view_of(back.forest("mu"));
  const bart::ForestView effect = back.forest("effect").view();
  bart::CausalOptions o;
  const bart::CausalFit f = bart::causal_from_bcf(mu, effect, d.x.data(), d.n, d.treatment.data(), o, 1);
  // by hand: f(x, 0) = mu(x), f(x, 1) = mu(x) + b(x)
  const int G = spec.num_samples;
  std::vector<double> f_0(static_cast<std::size_t>(d.n) * G);
  bart::predict(mu.forest, mu.scale, d.x.data(), d.n, 1, f_0.data(), nullptr);
  const bart::EffectPosterior b = bart::treatment_effects(effect, mu.scale, d.x.data(), d.n, 0.95, 1);
  std::vector<double> f_1(f_0.size());
  for (std::size_t k = 0; k < f_0.size(); k++) {
    f_1[k] = f_0[k] + b.draws[k];
  }
  const bart::CausalFit g = bart::causal_from_draws(f_0, f_1, d.n, G, d.treatment.data(), o);
  CHECK(f.effects.cate_draws == g.effects.cate_draws);
  for (std::size_t k = 0; k < b.draws.size(); k++) {
    REQUIRE(f.effects.cate_draws[k] == Catch::Approx(b.draws[k]).margin(1e-12));  // (mu + b) - mu
  }
  CHECK(f.ate_draws == g.ate_draws);
  CHECK(f.flagged == g.flagged);
  double ate = 0;
  for (const double v : f.ate_draws) {
    ate += v / G;
  }
  CHECK(std::fabs(ate - 1.5) < 0.6);  // the true effect is 1 + x_2, mean 1.5
  CHECK(bart::bcf_causal_effects(mu, effect, d.x.data(), 5, 0.95, 1).mu_1.size() == 5);
}

TEST_CASE("survival curves of accelerated failure time fits: normal tails over the draws") {
  const int n = 2, G = 3;
  const std::vector<double> means = {1.0, 2.0, 1.5, 2.5, 0.5, 1.0}, variances = {0.25, 1.0, 0.25, 1.0, 0.25, 1.0};
  const std::vector<double> times = {1, 2, 4};
  const bart::EventCurves e = bart::aft_curves(means, variances, n, G, times, true, 3.0, 0.9);
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < 3; j++) {
      double s = 0;
      for (int g = 0; g < G; g++) {
        s += (1 - bart::normal_cdf_unclamped((std::log(times[j]) - means[g * n + i]) / std::sqrt(variances[g * n + i]))) / G;
      }
      CHECK(e.survival_mean[static_cast<std::size_t>(i) * 3 + j] == Catch::Approx(s).epsilon(1e-12));
    }
    for (int g = 0; g < G; g++) {
      const double m = means[g * n + i], sd = std::sqrt(variances[g * n + i]);
      const auto S = [&](double t) { return t == 0 ? 1.0 : 1 - bart::normal_cdf_unclamped((std::log(t) - m) / sd); };
      // the trapezoid rule at 0, 1, 2 and the horizon 3
      const double rmst = 0.5 * (S(0) + S(1)) + 0.5 * (S(1) + S(2)) + 0.5 * (S(2) + S(3));
      CHECK(e.rmst[static_cast<std::size_t>(g) * n + i] == Catch::Approx(rmst).epsilon(1e-12));
      CHECK(e.median[static_cast<std::size_t>(g) * n + i] == Catch::Approx(std::exp(m)).epsilon(1e-12));
    }
  }
  // on the scale of the time itself
  const bart::EventCurves linear = bart::aft_curves(means, variances, n, G, times, false, bart::NaN, 0.9);
  CHECK(linear.median[0] == 1.0);
  CHECK_THROWS(bart::aft_curves(means, variances, n, G, {2, 1}, true, bart::NaN, 0.9));
}
