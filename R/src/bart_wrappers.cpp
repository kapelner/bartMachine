#include "bart_core.h"
#include "bart_wrappers.h"

#include "bart_log_linear.h"

#include "bart_augment.h"

#include "bart_data.h"
#include "bart_elementary.h"
#include "bart_gpu.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_options.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <memory>
#include <stdexcept>

namespace bart {

namespace {

std::size_t at(std::size_t row, std::size_t col, std::size_t rows) { return col * rows + row; }

void check_argument(bool ok, const char* message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

void check_coverage(double coverage) { check_argument(coverage > 0 && coverage < 1, "the coverage must be in (0, 1)"); }

// the posterior mean and the central interval of the numbers in values (reordered)
void summarize(std::vector<double>& values, double coverage, std::vector<double>& buffer, double& mean, double& lower, double& upper) {
  double sum = 0;
  for (const double v : values) {
    sum += v;
  }
  mean = sum / static_cast<double>(values.size());
  const std::pair<double, double> q = central_quantiles(values, (1 - coverage) / 2, buffer);
  lower = q.first;
  upper = q.second;
}

double sample_sd(const std::vector<double>& values, double mean) {
  if (values.size() < 2) {
    return NaN;
  }
  double sum = 0;
  for (const double v : values) {
    sum += (v - mean) * (v - mean);
  }
  return std::sqrt(sum / static_cast<double>(values.size() - 1));
}

// The model matrix of the covariates. Fits: missing values only if allowed, and then the indicators "M_<column>" if asked for. With
// features, the columns of a fit, at new rows: missing values allowed, the indicators wherever the features have them.
ModelMatrix covariate_matrix(const std::vector<DataColumn>& columns, int n, const std::vector<std::string>* features,
                             bool missing_indicators = true, bool allow_missing = true) {
  check_argument(n >= 1, "there must be at least one row of covariates");
  ModelMatrix m = features != nullptr ? model_matrix(beside_added_columns_as_in(columns, *features), n, true, features, 0)
                                      : model_matrix(columns, n, allow_missing && missing_indicators, nullptr, 0);
  check_argument(!m.names.empty(), "there must be at least one covariate");
  if (!allow_missing) {
    for (const double v : m.x) {
      check_argument(!std::isnan(v), "the covariates must not have missing values (unless use_missing_data)");
    }
  }
  return m;
}

// added: the columns that the model adds to those of the covariates
ModelMatrix covariate_matrix(const std::vector<DataColumn>& columns, int n, const WrapperOptions& o, const std::vector<std::string>& added = {}) {
  return covariate_matrix(beside_added_columns(columns, added), n, nullptr, o.missing_indicators, o.use_missing_data);
}

// The prior weights and interaction groups of the user, for a wrapper that adds A columns after the p of the covariates' model matrix
// (from C columns of data): checked once per fit (see WrapperOptions)
void check_column_options(const Options& o, int p, int C, int A) {
  const std::size_t w = o.predictor_weights.size();
  if (w != 0 && w != static_cast<std::size_t>(p) && w != static_cast<std::size_t>(p + A)) {
    throw std::invalid_argument("the prior weights (cov_prior_vec) must be one per column of the covariates' model matrix (" + std::to_string(p) +
                                ")" + (A > 0 ? ", or that and one per column the model adds (" + std::to_string(p + A) + ")" : std::string()) +
                                ", not " + std::to_string(w));
  }
  for (const std::vector<int>& group : o.interaction_constraints) {
    check_argument(!group.empty(), "an interaction constraint must not be an empty group");
    for (const int j : group) {
      check_argument(j >= 0 && j < C + A, "interaction_constraints names a column that is neither a covariate nor a column the model adds");
    }
  }
}

// The options of one model whose matrix m has the p columns of the covariates (from C columns of data) and then some of the columns
// the wrapper adds, in their order: the weights for its columns (if the user gave any), and the groups as columns of m (set apart,
// since the added columns are no columns of the data)
struct ModelColumns {
  Options options;
  std::vector<std::vector<int>> groups;
};

ModelColumns model_columns(const Options& o, const ModelMatrix& m, int p, int C) {
  ModelColumns out;
  out.options = o;
  out.options.interaction_constraints.clear();
  const int added = static_cast<int>(m.names.size()) - p;
  if (!o.predictor_weights.empty()) {
    std::vector<double>& w = out.options.predictor_weights;
    w.assign(o.predictor_weights.begin(), o.predictor_weights.begin() + p);
    for (int k = 0; k < added; k++) {
      w.push_back(static_cast<int>(o.predictor_weights.size()) > p + k ? o.predictor_weights[p + k] : 1.0);
    }
  }
  if (o.interaction_constraints.empty()) {
    return out;
  }
  std::vector<char> named(added, 0);
  for (const std::vector<int>& group : o.interaction_constraints) {
    for (const int j : group) {
      if (j >= C && j - C < added) {
        named[j - C] = 1;
      }
    }
  }
  for (const std::vector<int>& group : o.interaction_constraints) {
    std::vector<int> columns;
    for (const int j : group) {
      if (j < C) {
        const std::vector<int> of_column = columns_of(m, j);
        check_argument(!of_column.empty(), "interaction_constraints names a predictor that is not in the data");
        columns.insert(columns.end(), of_column.begin(), of_column.end());
      } else if (j - C < added) {
        columns.push_back(p + j - C);
      }
    }
    for (int k = 0; k < added; k++) {
      if (!named[k]) {
        columns.push_back(p + k);
      }
    }
    if (!columns.empty()) {
      out.groups.push_back(std::move(columns));
    }
  }
  return out;
}

void append_column(ModelMatrix& m, const std::string& name, const std::vector<double>& values) {
  for (const std::string& existing : m.names) {
    if (existing == name) {
      throw std::invalid_argument("the covariates must not have a column named \"" + name + "\": the model adds it");
    }
  }
  m.names.push_back(name);
  m.x.insert(m.x.end(), values.begin(), values.end());
  m.data_column.push_back(-1);
  m.num_levels.push_back(0);
}

// The rows of m in this order (repeated rows too)
ModelMatrix select_rows(const ModelMatrix& m, const std::vector<int>& rows) {
  ModelMatrix out = m;
  out.n = static_cast<int>(rows.size());
  const std::size_t p = m.names.size();
  out.x.resize(p * rows.size());
  for (std::size_t j = 0; j < p; j++) {
    const double* from = m.x.data() + j * static_cast<std::size_t>(m.n);
    double* to = out.x.data() + j * rows.size();
    for (std::size_t r = 0; r < rows.size(); r++) {
      to[r] = from[rows[r]];
    }
  }
  return out;
}

// One model of a wrapper on the matrix m, whose first p columns are the covariates' (from C columns of data), to be built
struct PlannedModel {
  Build build;
  int p = 0;
};
PlannedModel plan_one(const Options& user, int p, int C, const ModelMatrix& m, std::vector<double> y, bool classification, int k, int num_threads) {
  const ModelColumns columns = model_columns(user, m, p, C);
  const Options& options = columns.options;
  PlannedModel out;
  ModelSpec& spec = out.build.spec;
  spec = model_spec(options, m, classification, num_threads);
  spec.num_samples = num_samples_of(options, false);  // the same for every model, as their draws are combined
  spec.settings.interaction_groups = columns.groups;
  if (spec.has_seed && k > 0) {
    spec.seed = derive_seed(options.seed, k);
  }
  out.p = static_cast<int>(m.names.size());
  if (!classification) {
    PriorVariance prior = options.prior_variance;
    if (prior.from != PriorVariance::From::given && out.p >= m.n) {
      prior.from = PriorVariance::From::variance;  // as bartMachine does when the linear model cannot be fitted
    }
    spec.settings.sample_var_y = prior.estimate(Columns(m.x.data(), m.n, out.p), y, num_threads);
  }
  out.build.x = std::make_shared<const Predictors>(Predictors::without_values(m.x.data(), m.n, out.p, num_threads));
  out.build.y = std::move(y);
  return out;
}

[[noreturn]] void nothing_built() { throw NothingBuilt("The build was stopped before the burn-in was over, so there are no draws to make a model of."); }

// A fit that can be stopped calls between_slices, without any progress, when its arguments are checked and only the sampling is left
void tell_ready(const BetweenSlices& between_slices, bool can_be_stopped) {
  if (can_be_stopped && between_slices) {
    between_slices({});
  }
}

// can_be_stopped: of the fit that this model is a part of, also where a stop is not for this model
FittedModel fit_one(const Options& user, int p, int C, const ModelMatrix& m, std::vector<double> y, bool classification, int k, int num_threads,
                    const BetweenSlices& between_slices, const std::atomic<bool>* stop = nullptr, bool can_be_stopped = false,
                    std::vector<double> fixed_split_probs = {}) {
  PlannedModel plan = plan_one(user, p, C, m, std::move(y), classification, k, num_threads);
  plan.build.spec.settings.fixed_split_probs = std::move(fixed_split_probs);
  tell_ready(between_slices, can_be_stopped || stop != nullptr);
  FittedModel out;
  out.p = plan.p;
  out.result = build_model(plan.build.spec, plan.build.x, std::move(plan.build.y), false, num_threads, between_slices, stop, &out.spec);
  if (out.spec.num_samples == 0) {
    nothing_built();
  }
  return out;
}

// Models whose draws are combined, so that they end together
std::vector<FittedModel> fit_together(std::vector<PlannedModel> plans, int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop) {
  std::vector<FittedModel> out(plans.size());
  std::vector<Build> builds;
  for (std::size_t c = 0; c < plans.size(); c++) {
    out[c].spec = plans[c].build.spec;
    out[c].p = plans[c].p;
    builds.push_back(std::move(plans[c].build));
  }
  plans.clear();
  tell_ready(between_slices, stop != nullptr);
  ModelSpec built;
  std::vector<ModelResult> results = build_together(std::move(builds), num_threads, "Model", between_slices, stop, &built);
  if (built.num_samples == 0) {
    nothing_built();
  }
  for (std::size_t c = 0; c < out.size(); c++) {
    out[c].spec.num_chains = built.num_chains;
    out[c].spec.num_samples = built.num_samples;
    out[c].result = std::move(results[c]);
  }
  return out;
}

std::vector<double> draws_of(const ModelView& model, const ModelMatrix& m, int num_threads) {
  check_argument(static_cast<int>(m.names.size()) == model.forest.p, "the data do not have the columns of the model");
  std::vector<double> draws(static_cast<std::size_t>(m.n) * model.forest.num_samples);
  predict(model.forest, model.scale, m.x.data(), m.n, num_threads, draws.data(), nullptr);
  return draws;
}

}  // namespace

ModelView view_of(const FittedModel& model) {
  return {model.view(), model.result.scale, model.result.kept_sigsqs.empty() ? nullptr : model.result.kept_sigsqs.data()};
}

StoredForest stored_forest(const FittedModel& model, const std::vector<std::string>& features) {
  check_argument(static_cast<int>(features.size()) == model.p, "there must be a name per column of the model");
  StoredForest f;
  f.classification = model.spec.settings.classification;
  f.num_trees = model.spec.settings.num_trees;
  f.num_samples = model.spec.num_samples;
  f.num_chains = model.spec.num_chains;
  f.has_seed = model.spec.has_seed;
  f.seed = model.spec.seed;
  f.y_min = model.result.scale.y_min;
  f.y_max = model.result.scale.y_max;
  f.features = features;
  f.forest = model.result.forest;
  f.forest.leaf_y_avg.clear();
  if (!f.classification) {
    f.kept_sigsqs = model.result.kept_sigsqs;
  }
  return f;
}

ModelView view_of(const StoredForest& model) {
  return {model.view(), model.scale(), model.kept_sigsqs.empty() ? nullptr : model.kept_sigsqs.data()};
}

DrawSummary summarize_rows(const std::vector<double>& draws, int n, int G, double coverage, int num_threads) {
  DrawSummary out;
  out.mean.resize(n);
  out.sd.resize(n);
  out.lower.resize(n);
  out.upper.resize(n);
  constexpr int ROWS = 16;  // copied together, as the draws of one row are far apart in memory
  parallel_blocks((n + ROWS - 1) / ROWS, num_threads, [&]() {
    return [&, rows = std::vector<double>(static_cast<std::size_t>(ROWS) * G), values = std::vector<double>(G), buffer = std::vector<double>()](int b) mutable {
      const int first = b * ROWS, count = std::min(ROWS, n - first);
      for (int g = 0; g < G; g++) {
        const double* column = draws.data() + at(first, g, n);
        for (int r = 0; r < count; r++) {
          rows[static_cast<std::size_t>(r) * G + g] = column[r];
        }
      }
      for (int r = 0; r < count; r++) {
        const int i = first + r;
        std::copy(rows.begin() + static_cast<std::ptrdiff_t>(r) * G, rows.begin() + static_cast<std::ptrdiff_t>(r + 1) * G, values.begin());
        double sum = 0;
        for (const double v : values) {
          sum += v;
        }
        out.mean[i] = sum / G;
        out.sd[i] = sample_sd(values, out.mean[i]);
        summarize(values, coverage, buffer, out.mean[i], out.lower[i], out.upper[i]);
      }
    };
  });
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// Causal effects

namespace {

CausalEffects effects_on(const ModelView& outcome, const ModelMatrix& covariates, const std::vector<double>& propensity, double coverage,
                         int num_threads) {
  const int n = covariates.n, G = outcome.forest.num_samples;
  ModelMatrix x_0 = covariates, x_1 = covariates;
  append_column(x_0, "treatment", std::vector<double>(n, 0.0));
  append_column(x_1, "treatment", std::vector<double>(n, 1.0));
  if (!propensity.empty()) {
    append_column(x_0, "propensity_score", propensity);
    append_column(x_1, "propensity_score", propensity);
  }
  if (gpu_may_help(n) && static_cast<int>(x_0.names.size()) == outcome.forest.p) {
    CausalEffects out;
    out.cate_draws.resize(static_cast<std::size_t>(n) * G);
    for (std::vector<double>* v : {&out.cate.mean, &out.cate.sd, &out.cate.lower, &out.cate.upper, &out.mu_0, &out.sd_0, &out.mu_1, &out.sd_1}) {
      v->resize(n);
    }
    if (gpu_effects(outcome.forest, outcome.scale, x_0.x.data(), x_1.x.data(), n, coverage, num_threads,
                    {out.cate_draws.data(), out.cate.mean.data(), out.cate.sd.data(), out.cate.lower.data(), out.cate.upper.data(), out.mu_0.data(), out.sd_0.data(),
                     out.mu_1.data(), out.sd_1.data()})) {
      return out;
    }
  }
  return effects_from_draws(draws_of(outcome, x_0, num_threads), draws_of(outcome, x_1, num_threads), n, G, coverage, num_threads);
}

}  // namespace

CausalEffects effects_from_draws(const std::vector<double>& f_0, const std::vector<double>& f_1, int n, int G, double coverage,
                                 int num_threads) {
  check_argument(f_0.size() == static_cast<std::size_t>(n) * G && f_1.size() == f_0.size(), "the draws must be n x G");
  CausalEffects out;
  out.cate_draws.resize(f_0.size());
  for (std::size_t k = 0; k < f_0.size(); k++) {
    out.cate_draws[k] = f_1[k] - f_0[k];
  }
  out.cate = summarize_rows(out.cate_draws, n, G, coverage, num_threads);
  const DrawSummary s_0 = summarize_rows(f_0, n, G, coverage, num_threads), s_1 = summarize_rows(f_1, n, G, coverage, num_threads);
  out.mu_0 = s_0.mean;
  out.sd_0 = s_0.sd;
  out.mu_1 = s_1.mean;
  out.sd_1 = s_1.sd;
  return out;
}

namespace {

// The overlap flags and the averages of the effects in out.effects (as fit_causal and causal_from_draws compute them)
void causal_summaries(CausalFit& out, const std::vector<double>& z, int n, int G, const CausalOptions& o, double cut) {
  // overlap
  out.sd_factual.resize(n);
  out.sd_counterfactual.resize(n);
  double max_sd[2] = {0, 0};
  for (int i = 0; i < n; i++) {
    const bool t = z[i] == 1;
    out.sd_factual[i] = t ? out.effects.sd_1[i] : out.effects.sd_0[i];
    out.sd_counterfactual[i] = t ? out.effects.sd_0[i] : out.effects.sd_1[i];
    max_sd[t] = std::max(max_sd[t], out.sd_factual[i]);
  }
  double mean_sd = 0;
  for (const double s : out.sd_factual) {
    mean_sd += s;
  }
  mean_sd /= n;
  const double spread = n > 1 ? sample_sd(out.sd_factual, mean_sd) : 0.0;
  const double chisq_limit = o.overlap_rule == OverlapRule::chisq ? chisq_quantile(1 - cut, 1) : NaN;
  out.flagged.assign(n, 0);
  out.num_flagged = 0;
  for (int i = 0; i < n; i++) {
    const double ratio = out.sd_counterfactual[i] / out.sd_factual[i];
    out.flagged[i] = o.overlap_rule == OverlapRule::sd ? out.sd_counterfactual[i] > max_sd[z[i] == 1] + cut * spread : ratio * ratio > chisq_limit;
    out.num_flagged += out.flagged[i];
  }

  // the averages
  std::vector<double>* draws[3] = {&out.ate_draws, &out.att_draws, &out.atc_draws};
  out.estimates.assign(12, NaN);
  out.num_averaged.assign(3, 0);
  std::vector<double> buffer;
  for (int e = 0; e < 3; e++) {
    std::vector<int> units;
    for (int i = 0; i < n; i++) {
      if (!(o.exclude_flagged && out.flagged[i]) && (e == 0 || (e == 1) == (z[i] == 1))) {
        units.push_back(i);
      }
    }
    out.num_averaged[e] = static_cast<int>(units.size());
    draws[e]->assign(G, NaN);
    if (units.empty()) {
      continue;
    }
    for (int g = 0; g < G; g++) {
      double sum = 0;
      for (const int i : units) {
        sum += out.effects.cate_draws[at(i, g, n)];
      }
      (*draws[e])[g] = sum / static_cast<double>(units.size());
    }
    std::vector<double> values = *draws[e];
    double mean, lower, upper;
    summarize(values, o.coverage, buffer, mean, lower, upper);
    out.estimates[e] = mean;
    out.estimates[3 + e] = sample_sd(*draws[e], mean);
    out.estimates[6 + e] = lower;
    out.estimates[9 + e] = upper;
  }
}

// checks the treatment and the overlap settings; returns the cut of the rule
double causal_checks(int n, const double* treatment, const CausalOptions& o) {
  check_coverage(o.coverage);
  int treated = 0;
  for (int i = 0; i < n; i++) {
    check_argument(treatment[i] == 0 || treatment[i] == 1, "the treatment must be 0 or 1");
    treated += treatment[i] == 1;
  }
  check_argument(treated > 0 && treated < n, "there must be treated and control units");
  const double cut = std::isnan(o.overlap_cut) ? (o.overlap_rule == OverlapRule::sd ? 1.0 : 0.05) : o.overlap_cut;
  check_argument(o.overlap_rule == OverlapRule::sd ? cut >= 0 : cut > 0 && cut < 1,
                 "overlap_cut must be at least 0 for the sd rule and in (0, 1) for the chisq rule");
  return cut;
}

}  // namespace

CausalFit causal_from_draws(const std::vector<double>& f_0, const std::vector<double>& f_1, int n, int G, const double* treatment, const CausalOptions& o,
                            int num_threads) {
  const double cut = causal_checks(n, treatment, o);
  CausalFit out;
  out.effects = effects_from_draws(f_0, f_1, n, G, o.coverage, num_threads);
  causal_summaries(out, std::vector<double>(treatment, treatment + n), n, G, o, cut);
  return out;
}

CausalFit causal_from_bcf(const ModelView& mu, const ForestView& effect, const double* x, int n, const double* treatment, const CausalOptions& o,
                          int num_threads) {
  check_argument(mu.forest.num_samples == effect.num_samples && mu.forest.p == effect.p, "the two forests of the model do not match");
  const int G = mu.forest.num_samples;
  std::vector<double> f_0(static_cast<std::size_t>(n) * G);
  predict(mu.forest, mu.scale, x, n, num_threads, f_0.data(), nullptr);
  const EffectPosterior b = treatment_effects(effect, mu.scale, x, n, o.coverage, num_threads);
  std::vector<double> f_1(f_0.size());
  for (std::size_t k = 0; k < f_0.size(); k++) {
    f_1[k] = f_0[k] + b.draws[k];
  }
  return causal_from_draws(f_0, f_1, n, G, treatment, o, num_threads);
}

CausalEffects bcf_causal_effects(const ModelView& mu, const ForestView& effect, const double* x, int n, double coverage, int num_threads) {
  check_coverage(coverage);
  check_argument(mu.forest.num_samples == effect.num_samples && mu.forest.p == effect.p, "the two forests of the model do not match");
  const int G = mu.forest.num_samples;
  std::vector<double> f_0(static_cast<std::size_t>(n) * G);
  predict(mu.forest, mu.scale, x, n, num_threads, f_0.data(), nullptr);
  const EffectPosterior b = treatment_effects(effect, mu.scale, x, n, coverage, num_threads);
  std::vector<double> f_1(f_0.size());
  for (std::size_t k = 0; k < f_0.size(); k++) {
    f_1[k] = f_0[k] + b.draws[k];
  }
  return effects_from_draws(f_0, f_1, n, G, coverage, num_threads);
}

namespace {

[[noreturn]] void throw_no_scores() {
  throw NothingBuilt("The build was stopped while the propensity scores were estimated, so there is nothing yet to estimate the effects from.");
}

// between_slices with the progress of a model after that of the one before it
BetweenSlices after_progress(const std::vector<int>& before, const BetweenSlices& between_slices) {
  if (!between_slices) {
    return between_slices;
  }
  return [before, &between_slices](const std::vector<int>& progress) {
    std::vector<int> all = before;
    all.insert(all.end(), progress.begin(), progress.end());
    between_slices(all);
  };
}

}  // namespace

CausalFit fit_causal(const std::vector<DataColumn>& covariates, int n, const double* treatment, const double* y, const CausalOptions& options,
                     int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop) {
  CausalOptions o = options;
  if (o.sparse_covariates_only) {
    check_argument(o.sparse != 0, "sparse_covariates_only is the sparse prior for the covariates only, so it cannot be combined with sparse = FALSE");
    o.sparse = 1;
  }
  check_coverage(o.coverage);
  int treated = 0;
  for (int i = 0; i < n; i++) {
    check_argument(treatment[i] == 0 || treatment[i] == 1, "the treatment must be 0 or 1");
    check_argument(std::isfinite(y[i]) && (!o.binary || y[i] == 0 || y[i] == 1), "the response must be finite, and 0 or 1 if binary");
    treated += treatment[i] == 1;
  }
  check_argument(treated > 0 && treated < n, "there must be treated and control units");
  const double cut = std::isnan(o.overlap_cut) ? (o.overlap_rule == OverlapRule::sd ? 1.0 : 0.05) : o.overlap_cut;
  check_argument(o.overlap_rule == OverlapRule::sd ? cut >= 0 : cut > 0 && cut < 1,
                 "overlap_cut must be at least 0 for the sd rule and in (0, 1) for the chisq rule");

  const ModelMatrix m = covariate_matrix(covariates, n, o, o.propensity.empty() && !o.estimate_propensity ? std::vector<std::string>{"treatment"} : std::vector<std::string>{"treatment", "propensity_score"});
  const int p = static_cast<int>(m.names.size()), D = static_cast<int>(covariates.size());
  check_column_options(o, p, D, o.propensity.empty() && !o.estimate_propensity ? 1 : 2);
  check_argument(!o.sparse_covariates_only || static_cast<int>(o.predictor_weights.size()) <= p,
                 "with sparse_covariates_only the treatment and the propensity score have a fixed share of the splits, so the prior weights (cov_prior_vec) must be those "
                 "of the covariates only");
  CausalFit out;
  out.features = m.names;
  const std::vector<double> z(treatment, treatment + n);
  std::vector<int> scores_progress;  // of the propensity model
  if (!o.propensity.empty()) {
    check_argument(static_cast<int>(o.propensity.size()) == n, "there must be a propensity score per unit");
    for (const double e : o.propensity) {
      check_argument(e >= 0 && e <= 1, "the propensity scores must be in [0, 1]");
    }
    out.propensity = o.propensity;
  } else if (o.estimate_propensity) {
    out.propensity_model = fit_one(o, p, D, m, z, true, 1, num_threads, [&](const std::vector<int>& progress) {
      if (stop != nullptr && stop->load()) {
        throw_no_scores();
      }
      scores_progress = progress;
      if (between_slices) {
        between_slices(progress);
      }
    }, nullptr, stop != nullptr);
    out.has_propensity_model = true;
    // the posterior mean as predictions at new rows compute it, so that a unit predicted again gets exactly its score (the trees split at
    // the scores' values, so a difference in the last bit could send it to another leaf)
    out.propensity.resize(n);
    const CpuOnly same_bits;
    predict(out.propensity_model.view(), out.propensity_model.result.scale, m.x.data(), n, num_threads, nullptr, out.propensity.data());
  }
  ModelMatrix design = m;
  append_column(design, "treatment", z);
  if (!out.propensity.empty()) {
    append_column(design, "propensity_score", out.propensity);
  }
  std::vector<double> fixed_split_probs;
  if (o.sparse_covariates_only) {
    fixed_split_probs.assign(design.names.size(), 0.0);
    std::fill(fixed_split_probs.begin() + p, fixed_split_probs.end(), 1.0 / (D + 2));
  }
  out.outcome = fit_one(o, p, D, design, std::vector<double>(y, y + n), o.binary, 0, num_threads,
                        stop == nullptr ? between_slices : after_progress(scores_progress, between_slices), stop, false, std::move(fixed_split_probs));
  out.effects = effects_on(view_of(out.outcome), m, out.propensity, o.coverage, num_threads);
  causal_summaries(out, z, n, out.outcome.view().num_samples, o, cut);
  return out;
}

BcfFit fit_bcf(BcfPlan plan, int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop, ModelSpec* built) {
  const std::vector<double>& treatment = plan.additions.treatment;
  const int n = static_cast<int>(plan.y.size());
  check_argument(n >= 1 && treatment.size() == plan.y.size() && plan.x.size() % plan.y.size() == 0 && plan.scores_x.size() % plan.y.size() == 0,
                 "the predictors, the treatment and the response have different numbers of records");
  const int p = static_cast<int>(plan.x.size() / plan.y.size());
  check_argument(plan.scores_column >= 0 && plan.scores_column < p, "there is no such column for the propensity scores");
  BcfFit out;
  std::vector<int> scores_progress;
  out.scores_model = build_model(
      plan.scores_spec, std::make_shared<const Predictors>(Predictors::without_values(plan.scores_x.data(), n, static_cast<int>(plan.scores_x.size() / n), num_threads)),
      treatment, true, num_threads, [&](const std::vector<int>& progress) {
        if (stop != nullptr && stop->load()) {
          throw_no_scores();
        }
        scores_progress = progress;
        if (between_slices) {
          between_slices(progress);
        }
      });
  // as the scores of new rows are computed: those summed up during the sampling differ in the last bits, and a split at the score of a record would send it the other way in new data
  predict(out.scores_model.view(plan.scores_spec, static_cast<int>(plan.scores_x.size() / n)), out.scores_model.scale, plan.scores_x.data(), n, num_threads, nullptr,
          plan.x.data() + static_cast<std::ptrdiff_t>(plan.scores_column) * n);
  // the prior of sigma^2 comes from the regression on the treatment too
  std::vector<double> design = plan.x;
  design.insert(design.end(), treatment.begin(), treatment.end());
  PriorVariance prior;
  prior.from = p + 1 < n ? PriorVariance::From::ols : PriorVariance::From::variance;
  prior.impute = true;
  out.sample_var_y = plan.spec.settings.sample_var_y = prior.estimate(Columns(design.data(), n, p + 1), plan.y, num_threads);
  out.model = build_augmented_model(plan.spec, plan.additions, std::make_shared<const Predictors>(Predictors::without_values(plan.x.data(), n, p, num_threads)),
                                    plan.y, nullptr, num_threads, after_progress(scores_progress, between_slices), stop, built);
  return out;
}

CausalEffects causal_effects(const ModelView& outcome, const ModelView* propensity_model, const double* propensity,
                             const std::vector<std::string>& features, const std::vector<DataColumn>& covariates, int n, double coverage,
                             int num_threads) {
  check_coverage(coverage);
  const ModelMatrix m = covariate_matrix(covariates, n, &features);
  std::vector<double> scores;
  if (propensity_model != nullptr) {
    scores.resize(n);
    check_argument(static_cast<int>(m.names.size()) == propensity_model->forest.p, "the data do not have the columns of the model");
    const CpuOnly same_bits;  // as when the model was fitted: see fit_causal
    predict(propensity_model->forest, propensity_model->scale, m.x.data(), n, num_threads, nullptr, scores.data());
  } else if (propensity != nullptr) {
    scores.assign(propensity, propensity + n);
  }
  return effects_on(outcome, m, scores, coverage, num_threads);
}

// ---------------------------------------------------------------------------------------------------------------------
// Person-time records

TimeGrid time_grid(const std::vector<double>& times, int num_time_points) {
  check_argument(!times.empty(), "there must be at least one time");
  std::vector<double> sorted = times;
  std::sort(sorted.begin(), sorted.end());
  check_argument(sorted.front() > 0 && std::isfinite(sorted.back()), "the times must be positive and finite");
  TimeGrid out;
  std::vector<double> distinct = sorted;
  distinct.erase(std::unique(distinct.begin(), distinct.end()), distinct.end());
  if (num_time_points > 0 && num_time_points < static_cast<int>(distinct.size())) {
    // the type-1 quantiles at 1 / K, ..., 1: the ceil(N j / K)-th smallest time
    const long long N = static_cast<long long>(sorted.size());
    for (int j = 1; j <= num_time_points; j++) {
      const long long index = (N * j + num_time_points - 1) / num_time_points;
      const double t = sorted[static_cast<std::size_t>(index - 1)];
      if (out.times.empty() || t > out.times.back()) {
        out.times.push_back(t);
      }
    }
  } else {
    out.times = distinct;
  }
  out.position = grid_positions(out.times, times.data(), static_cast<int>(times.size()));
  return out;
}

std::vector<int> grid_positions(const std::vector<double>& grid, const double* times, int n) {
  std::vector<int> out(n);
  for (int i = 0; i < n; i++) {
    const auto it = std::lower_bound(grid.begin(), grid.end(), times[i]);
    check_argument(it != grid.end(), "a time is after the last time of the grid");
    out[i] = static_cast<int>(it - grid.begin()) + 1;
  }
  return out;
}

PersonTime expand_survival(const int* last, const int* status, int n) {
  PersonTime out;
  std::size_t total = 0;
  for (int i = 0; i < n; i++) {
    check_argument(last[i] >= 1 && status[i] >= 0, "every subject needs a time point of the grid and an event code >= 0");
    total += static_cast<std::size_t>(last[i]);
  }
  out.subject.reserve(total);
  out.time.reserve(total);
  out.y.reserve(total);
  for (int i = 0; i < n; i++) {
    check_for_interrupt();
    for (int j = 1; j <= last[i]; j++) {
      out.subject.push_back(i);
      out.time.push_back(j);
      out.y.push_back(j == last[i] ? status[i] : 0);
    }
  }
  return out;
}

PersonTime expand_recurrent(const int* end, const int* offsets, const int* events, int n, const double* grid) {
  PersonTime out;
  std::size_t total = 0;
  for (int i = 0; i < n; i++) {
    check_argument(end[i] >= 1 && offsets[i + 1] >= offsets[i], "every subject needs an end of follow-up on the grid");
    for (int e = offsets[i]; e < offsets[i + 1]; e++) {
      check_argument(events[e] >= 1 && events[e] <= end[i] && (e == offsets[i] || events[e] > events[e - 1]),
                     "the events of a subject must be at increasing points of the grid (at most one per interval of the grid), none after its end of follow-up");
    }
    total += static_cast<std::size_t>(end[i]);
  }
  out.subject.reserve(total);
  out.time.reserve(total);
  out.y.reserve(total);
  out.num_previous.reserve(total);
  out.time_since.reserve(total);
  for (int i = 0; i < n; i++) {
    check_for_interrupt();
    int next = offsets[i], previous = 0;
    double last_event_time = 0;
    for (int j = 1; j <= end[i]; j++) {
      const bool event = next < offsets[i + 1] && events[next] == j;
      out.subject.push_back(i);
      out.time.push_back(j);
      out.y.push_back(event ? 1 : 0);
      out.num_previous.push_back(previous);
      out.time_since.push_back(grid[j - 1] - last_event_time);
      if (event) {
        previous++;
        last_event_time = grid[j - 1];
        next++;
      }
    }
  }
  return out;
}

namespace {

// The records' design: the covariates of their subjects, then the grid time (and for recurrent events the history)
ModelMatrix records_matrix(const ModelMatrix& subjects, const PersonTime& records, const std::vector<double>& times) {
  ModelMatrix out = select_rows(subjects, records.subject);
  std::vector<double> t(records.time.size());
  for (std::size_t r = 0; r < t.size(); r++) {
    t[r] = times[records.time[r] - 1];
  }
  append_column(out, "time", t);
  if (!records.time_since.empty()) {
    append_column(out, "num_previous", std::vector<double>(records.num_previous.begin(), records.num_previous.end()));
    append_column(out, "time_since", records.time_since);
  }
  return out;
}

// Every subject at every time of the grid
PersonTime full_grid(int n, int K) {
  PersonTime out;
  for (int i = 0; i < n; i++) {
    for (int j = 1; j <= K; j++) {
      out.subject.push_back(i);
      out.time.push_back(j);
      out.y.push_back(0);
    }
  }
  return out;
}

void allocate(EventCurves& out, int n, int K, int G, int C) {
  const std::size_t R = static_cast<std::size_t>(n) * K;
  out.survival_mean.assign(R, NaN);
  out.survival_lower.assign(R, NaN);
  out.survival_upper.assign(R, NaN);
  if (C > 1) {
    out.incidence_mean.assign(R * C, NaN);
    out.incidence_lower.assign(R * C, NaN);
    out.incidence_upper.assign(R * C, NaN);
  }
  out.rmst.assign(static_cast<std::size_t>(n) * G, 0.0);
  out.median.assign(static_cast<std::size_t>(n) * G, INF);
  out.average_survival.assign(static_cast<std::size_t>(K) * G, 0.0);
  out.average_incidence.assign(static_cast<std::size_t>(K) * G * C, 0.0);
  out.average_hazard.assign(static_cast<std::size_t>(K) * G * C, 0.0);
  out.average_rmst.assign(static_cast<std::size_t>(G), 0.0);
}

// the type-1 quantile p of sorted values (R's quantile(type = 1)): the ceil(G p)-th smallest
double quantile_type1(const std::vector<double>& sorted, double p) {
  const int G = static_cast<int>(sorted.size());
  const int k = std::min(G, std::max(1, static_cast<int>(std::ceil(G * p - 1e-9))));
  return sorted[k - 1];
}

// the posterior median and central interval of every subject's median survival time
void median_summaries(EventCurves& out, int n, double coverage, int num_threads) {
  const int G = static_cast<int>(out.median.size() / n);
  out.median_estimate.resize(n);
  out.median_lower.resize(n);
  out.median_upper.resize(n);
  parallel_blocks(n, num_threads, [&]() {
    return [&, values = std::vector<double>(G)](int i) mutable {
      for (int g = 0; g < G; g++) {
        values[g] = out.median[at(i, g, n)];
      }
      std::sort(values.begin(), values.end());
      out.median_estimate[i] = quantile_type1(values, 0.5);
      out.median_lower[i] = quantile_type1(values, (1 - coverage) / 2);
      out.median_upper[i] = quantile_type1(values, (1 + coverage) / 2);
    };
  });
}

void averages_of_sums(EventCurves& out, int n) {
  const std::size_t G = out.average_rmst.size();
  for (int i = 0; i < n; i++) {  // the subjects in order, so the sums have the same bits everywhere
    for (std::size_t g = 0; g < G; g++) {
      out.average_rmst[g] += out.rmst[at(i, static_cast<int>(g), n)];
    }
  }
  for (std::vector<double>* v : {&out.average_survival, &out.average_incidence, &out.average_hazard, &out.average_rmst}) {
    for (double& x : *v) {
      x /= n;
    }
  }
}

// How many subjects are worked on together: what is kept of each until it is added to the averages takes numbers_each doubles
int subjects_at_once(int num_threads, double numbers_each) {
  return num_threads <= 1 ? 1 : std::max(1, std::min(2 * num_threads, static_cast<int>(std::min(1e6, 2e7 / numbers_each))));
}

// Row j of a K x G column-major matrix
void row_of(const double* x, int K, int G, int j, std::vector<double>& row) {
  for (int g = 0; g < G; g++) {
    row[g] = x[static_cast<std::size_t>(g) * K + j];
  }
}

// Adds the size numbers at numbers_of(0), ..., numbers_of(num - 1), in this order, to sums
template <class NumbersOf>
void add_to_averages(int num, std::size_t size, int num_threads, NumbersOf numbers_of, std::vector<double>& sums) {
  constexpr std::size_t PART = 4096;
  parallel_blocks(static_cast<int>((size + PART - 1) / PART), num_threads, [&]() {
    return [&](int b) {
      const std::size_t from = static_cast<std::size_t>(b) * PART, to = std::min(size, from + PART);
      double* sum = sums.data();
      for (int u = 0; u < num; u++) {
        const double* x = numbers_of(u);
        for (std::size_t k = from; k < to; k++) {
          sum[k] += x[k];
        }
      }
    };
  });
}

// The curves of the subjects first, ..., first + count - 1 of n_total, whose draws are the records of conditional (count K rows); the
// averages are summed
void curves_of_block(const std::vector<const double*>& conditional, int first, int count, int n_total, int K, int G, const double* grid,
                     double horizon, double coverage, int num_threads, EventCurves& out) {
  const int C = static_cast<int>(conditional.size());
  const std::size_t R = static_cast<std::size_t>(count) * K, R_total = static_cast<std::size_t>(n_total) * K;
  const std::size_t KG = static_cast<std::size_t>(K) * G;
  struct Subject {
    std::vector<double> survival, incidence, hazard;  // K x G, and that for every event, as the averages, so that they are added in one pass
  };
  std::vector<Subject> subjects(std::min(count, subjects_at_once(num_threads, static_cast<double>(KG) * (1 + 2 * C))));
  for (Subject& s : subjects) {
    s.survival.resize(KG);
    s.incidence.resize(KG * C);
    s.hazard.resize(KG * C);
  }
  for (int start = 0; start < count; start += static_cast<int>(subjects.size())) {
    const int num = std::min(count - start, static_cast<int>(subjects.size()));
    parallel_blocks(num, num_threads, [&]() {
      return [&, values = std::vector<double>(G), cumulative = std::vector<double>(C), buffer = std::vector<double>()](int u) mutable {
        const int b = start + u, i = first + b;
        std::vector<double>&survival = subjects[u].survival, &incidence = subjects[u].incidence, &hazards = subjects[u].hazard;
        for (int g = 0; g < G; g++) {
          double s = 1, rmst = 0, before = 0;
          std::fill(cumulative.begin(), cumulative.end(), 0.0);
          bool median_found = false;
          for (int j = 0; j < K; j++) {
            const std::size_t record = static_cast<std::size_t>(b) * K + j;
            double free = 1;  // the probability of none of the events 1, ..., c - 1 at t_j given at risk
            for (int c = 0; c < C; c++) {
              const double q = conditional[c][at(record, g, R)];
              const double hazard = q * free;
              cumulative[c] += s * hazard;
              hazards[static_cast<std::size_t>(c) * KG + static_cast<std::size_t>(g) * K + j] = hazard;
              free *= 1 - q;
            }
            const double t = grid[j];
            rmst += s * (std::min(t, horizon) - std::min(before, horizon));  // S is s on [t_{j-1}, t_j)
            before = t;
            s *= free;
            survival[static_cast<std::size_t>(g) * K + j] = s;
            for (int c = 0; c < C; c++) {
              incidence[static_cast<std::size_t>(c) * KG + static_cast<std::size_t>(g) * K + j] = cumulative[c];
            }
            if (!median_found && s <= 0.5) {
              median_found = true;
              out.median[at(i, g, n_total)] = t;
            }
          }
          out.rmst[at(i, g, n_total)] = rmst;
        }
        for (int j = 0; j < K; j++) {
          const std::size_t record = static_cast<std::size_t>(i) * K + j;
          row_of(survival.data(), K, G, j, values);
          summarize(values, coverage, buffer, out.survival_mean[record], out.survival_lower[record], out.survival_upper[record]);
          for (int c = 0; C > 1 && c < C; c++) {
            row_of(incidence.data() + static_cast<std::size_t>(c) * KG, K, G, j, values);
            const std::size_t r = static_cast<std::size_t>(c) * R_total + record;
            summarize(values, coverage, buffer, out.incidence_mean[r], out.incidence_lower[r], out.incidence_upper[r]);
          }
        }
      };
    });
    // every average by one thread and over the subjects in order, so that it has the same bits for any number of threads
    add_to_averages(num, KG, num_threads, [&](int u) { return subjects[u].survival.data(); }, out.average_survival);
    add_to_averages(num, KG * C, num_threads, [&](int u) { return subjects[u].incidence.data(); }, out.average_incidence);
    add_to_averages(num, KG * C, num_threads, [&](int u) { return subjects[u].hazard.data(); }, out.average_hazard);
  }
}

}  // namespace

EventFit fit_events(const std::vector<DataColumn>& covariates, int n, const double* time, const int* event, const EventOptions& o,
                    int num_threads, const BetweenSlices& between_slices, const std::atomic<bool>* stop) {
  check_coverage(o.coverage);
  check_argument(o.num_time_points >= 0 && o.num_time_points != 1, "num_time_points must be 0 (all times) or at least 2");
  int C = 0;
  for (int i = 0; i < n; i++) {
    check_argument(event[i] >= 0, "the event codes must be 0 (censored), 1, 2, ...");
    C = std::max(C, event[i]);
  }
  check_argument(C >= 1, "there must be at least one event");
  std::vector<int> counts(C + 1, 0);
  for (int i = 0; i < n; i++) {
    counts[event[i]]++;
  }
  for (int c = 1; c <= C; c++) {
    check_argument(counts[c] > 0, "every event code from 1 to the largest must occur");
  }
  const ModelMatrix subjects = covariate_matrix(covariates, n, o, {"time"});
  const int p = static_cast<int>(subjects.names.size()), D = static_cast<int>(covariates.size());
  check_column_options(o, p, D, 1);
  EventFit out;
  out.features = subjects.names;
  const TimeGrid grid = time_grid(std::vector<double>(time, time + n), o.num_time_points);
  out.times = grid.times;
  out.records = expand_survival(grid.position.data(), event, n);
  const ModelMatrix records = records_matrix(subjects, out.records, out.times);
  std::vector<PlannedModel> plans;
  for (int c = 1; c <= C; c++) {
    std::vector<int> rows;
    std::vector<double> y;
    for (std::size_t r = 0; r < out.records.y.size(); r++) {
      const int code = out.records.y[r];
      if (code == 0 || code >= c) {
        rows.push_back(static_cast<int>(r));
        y.push_back(code == c ? 1.0 : 0.0);
      }
    }
    const ModelMatrix at_risk = c == 1 ? records : select_rows(records, rows);
    if (stop != nullptr && C > 1) {
      plans.push_back(plan_one(o, p, D, at_risk, y, true, c - 1, num_threads));
    } else {
      out.models.push_back(fit_one(o, p, D, at_risk, y, true, c - 1, num_threads, between_slices, stop));
    }
  }
  if (!plans.empty()) {
    out.models = fit_together(std::move(plans), num_threads, between_slices, stop);
  }
  return out;
}

EventCurves event_curves(const std::vector<const double*>& conditional, int n, int K, int G, const double* grid, double horizon,
                         double coverage, int num_threads) {
  check_argument(!conditional.empty(), "there must be at least one event");
  EventCurves out;
  allocate(out, n, K, G, static_cast<int>(conditional.size()));
  curves_of_block(conditional, 0, n, n, K, G, grid, horizon, coverage, num_threads, out);
  averages_of_sums(out, n);
  median_summaries(out, n, coverage, num_threads);
  return out;
}

EventCurves event_curves_at(const std::vector<ModelView>& models, const std::vector<std::string>& features, const std::vector<double>& times,
                            const std::vector<DataColumn>& covariates, int n, double horizon, double coverage, int num_threads) {
  check_coverage(coverage);
  check_argument(!models.empty() && !times.empty(), "there must be a model and a grid");
  const int K = static_cast<int>(times.size()), G = models[0].forest.num_samples, C = static_cast<int>(models.size());
  horizon = std::isnan(horizon) ? times.back() : std::min(horizon, times.back());
  check_argument(horizon >= 0, "the horizon must not be negative");
  const ModelMatrix subjects = covariate_matrix(covariates, n, &features);
  EventCurves out;
  allocate(out, n, K, G, C);
  const int block = std::max(1, static_cast<int>(1e7 / (static_cast<double>(K) * G)));
  for (int first = 0; first < n; first += block) {
    const int count = std::min(block, n - first);
    std::vector<int> rows(count);
    for (int b = 0; b < count; b++) {
      rows[b] = first + b;
    }
    const ModelMatrix records = records_matrix(select_rows(subjects, rows), full_grid(count, K), times);
    std::vector<std::vector<double>> draws;
    std::vector<const double*> conditional;
    for (const ModelView& model : models) {
      check_argument(model.forest.num_samples == G, "the models must have the same number of posterior samples");
      draws.push_back(draws_of(model, records, num_threads));
      conditional.push_back(draws.back().data());
    }
    curves_of_block(conditional, first, count, n, K, G, times.data(), horizon, coverage, num_threads, out);
  }
  averages_of_sums(out, n);
  median_summaries(out, n, coverage, num_threads);
  return out;
}

EventCurves aft_curves(const std::vector<double>& means, const std::vector<double>& variances, int n, int G, const std::vector<double>& times,
                       bool log_scale, double horizon, double coverage, int num_threads) {
  check_coverage(coverage);
  const std::size_t cells = static_cast<std::size_t>(n) * G;
  check_argument(n >= 1 && G >= 1 && means.size() == cells && variances.size() == cells, "the means and variances must be n x G");
  check_argument(!times.empty(), "there must be at least one time");
  for (std::size_t j = 0; j < times.size(); j++) {
    check_argument(std::isfinite(times[j]) && (log_scale ? times[j] > 0 : times[j] >= 0) && (j == 0 || times[j] > times[j - 1]),
                   "the times must be increasing (and positive on the log scale)");
  }
  const int K = static_cast<int>(times.size());
  horizon = std::isnan(horizon) ? times.back() : horizon;
  check_argument(horizon > 0, "the horizon must be positive");
  EventCurves out;
  allocate(out, n, K, G, 1);
  out.average_incidence.clear();
  out.average_hazard.clear();
  // the points of the trapezoid rule
  std::vector<double> points = {0.0};
  for (const double t : times) {
    if (t > 0 && t < horizon) {
      points.push_back(t);
    }
  }
  points.push_back(horizon);
  const auto h = [&](double t) { return log_scale ? portable_log(t) : t; };
  std::vector<double> h_times(K), h_points(points.size());
  for (int j = 0; j < K; j++) {
    h_times[j] = h(times[j]);
  }
  for (std::size_t k = 0; k < points.size(); k++) {
    h_points[k] = log_scale && points[k] == 0 ? -INF : h(points[k]);
  }
  const std::size_t KG = static_cast<std::size_t>(K) * G;
  // the points after 0 are the times from first_time on, and then the horizon, so their survival probabilities are those of the times
  const int first_time = times[0] > 0 ? 0 : 1, last_point = static_cast<int>(points.size()) - 1;
  h_times.push_back(h_points.back());
  std::vector<std::vector<double>> survivals(std::min(n, subjects_at_once(num_threads, static_cast<double>(KG))), std::vector<double>(KG));
  for (int start = 0; start < n; start += static_cast<int>(survivals.size())) {
    const int num = std::min(n - start, static_cast<int>(survivals.size()));
    parallel_blocks(num, num_threads, [&]() {
      return [&, values = std::vector<double>(G), z = std::vector<double>(K + 1), buffer = std::vector<double>()](int u) mutable {
        const int i = start + u;
        std::vector<double>& survival = survivals[u];
        for (int g = 0; g < G; g++) {
          const double m = means[at(i, g, n)], sd = std::sqrt(variances[at(i, g, n)]);
          for (int j = 0; j <= K; j++) {
            z[j] = (h_times[j] - m) / sd;
          }
          kernels().normal_cdfs_unclamped(z.data(), z.data(), K + 1);
          for (int j = 0; j < K; j++) {
            survival[static_cast<std::size_t>(g) * K + j] = 1 - z[j];
          }
          double area = 0, before = 0;
          for (int k = 0; k <= last_point; k++) {
            const double s = k > 0 ? 1 - z[k == last_point ? K : first_time + k - 1] : log_scale ? 1.0 : 1 - normal_cdf_unclamped((h_points[0] - m) / sd);
            if (k > 0) {
              area += (points[k] - points[k - 1]) * (before + s) / 2;
            }
            before = s;
          }
          out.rmst[at(i, g, n)] = area;
          out.median[at(i, g, n)] = log_scale ? portable_exp(m) : m;
        }
        for (int j = 0; j < K; j++) {
          const std::size_t record = static_cast<std::size_t>(i) * K + j;
          row_of(survival.data(), K, G, j, values);
          summarize(values, coverage, buffer, out.survival_mean[record], out.survival_lower[record], out.survival_upper[record]);
        }
        for (double& v : survival) {
          v /= n;
        }
      };
    });
    add_to_averages(num, KG, num_threads, [&](int u) { return survivals[u].data(); }, out.average_survival);  // as in curves_of_block
  }
  for (int i = 0; i < n; i++) {  // the subjects in order, so the average has the same bits everywhere
    for (int g = 0; g < G; g++) {
      out.average_rmst[g] += out.rmst[at(i, g, n)];
    }
  }
  for (double& x : out.average_rmst) {
    x /= n;
  }
  median_summaries(out, n, coverage, num_threads);
  return out;
}

HazardRatio hazard_ratio(const std::vector<ModelView>& models, const std::vector<std::string>& features, const std::vector<double>& times,
                         const std::vector<DataColumn>& covariates_1, int n_1, const std::vector<DataColumn>& covariates_0, int n_0, int event,
                         double coverage, int num_threads) {
  check_argument(event >= 1 && event <= static_cast<int>(models.size()), "event must be the code of a type of event of the model");
  const int K = static_cast<int>(times.size()), G = models[0].forest.num_samples;
  const EventCurves a = event_curves_at(models, features, times, covariates_1, n_1, NaN, coverage, num_threads);
  const EventCurves b = event_curves_at(models, features, times, covariates_0, n_0, NaN, coverage, num_threads);
  const std::size_t offset = static_cast<std::size_t>(event - 1) * G * K;
  std::vector<double> ratio(static_cast<std::size_t>(K + 1) * G);
  for (int g = 0; g < G; g++) {
    double sum_1 = 0, sum_0 = 0;
    for (int j = 0; j < K; j++) {
      const double h_1 = a.average_hazard[offset + static_cast<std::size_t>(g) * K + j], h_0 = b.average_hazard[offset + static_cast<std::size_t>(g) * K + j];
      ratio[at(j, g, K + 1)] = h_1 / h_0;
      sum_1 += h_1;
      sum_0 += h_0;
    }
    ratio[at(K, g, K + 1)] = sum_1 / sum_0;
  }
  const DrawSummary s = summarize_rows(ratio, K + 1, G, coverage, num_threads);
  HazardRatio out{s.mean, std::vector<double>(K + 1), s.lower, s.upper};
  std::vector<double> values(G);
  for (int j = 0; j <= K; j++) {
    for (int g = 0; g < G; g++) {
      values[g] = ratio[at(j, g, K + 1)];
    }
    out.median[j] = quantile_type7(values, 0.5);
  }
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// Recurrent events

namespace {

struct HistoryOnGrid {
  std::vector<int> end, offsets, events;
};

HistoryOnGrid on_grid(const std::vector<double>& grid, const Histories& h, int n) {
  check_argument(h.offsets != nullptr && h.end_time != nullptr && h.offsets[0] == 0, "the histories need offsets from 0 and ends of follow-up");
  HistoryOnGrid out;
  out.end = grid_positions(grid, h.end_time, n);
  out.offsets.assign(h.offsets, h.offsets + n + 1);
  for (int i = 0; i < n; i++) {
    for (int e = h.offsets[i]; e < h.offsets[i + 1]; e++) {
      check_argument(h.times[e] > 0 && h.times[e] <= h.end_time[i] && (e == h.offsets[i] || h.times[e] > h.times[e - 1]),
                     "the event times of a subject must be positive and increasing, none after its end of follow-up");
    }
  }
  out.events = grid_positions(grid, h.times, h.offsets[n]);
  return out;
}

}  // namespace

RecurrentFit fit_recurrent(const std::vector<DataColumn>& covariates, int n, const Histories& h, const EventOptions& o, int num_threads,
                           const BetweenSlices& between_slices, const std::atomic<bool>* stop) {
  check_coverage(o.coverage);
  check_argument(o.num_time_points >= 0 && o.num_time_points != 1, "num_time_points must be 0 (all times) or at least 2");
  const ModelMatrix subjects = covariate_matrix(covariates, n, o, {"time", "num_previous", "time_since"});
  const int p = static_cast<int>(subjects.names.size()), D = static_cast<int>(covariates.size());
  check_column_options(o, p, D, 3);
  RecurrentFit out;
  out.features = subjects.names;
  std::vector<double> all(h.times, h.times + h.offsets[n]);
  all.insert(all.end(), h.end_time, h.end_time + n);
  out.times = time_grid(all, o.num_time_points).times;
  const HistoryOnGrid g = on_grid(out.times, h, n);
  out.records = expand_recurrent(g.end.data(), g.offsets.data(), g.events.data(), n, out.times.data());
  std::vector<double> y(out.records.y.begin(), out.records.y.end());
  out.model = fit_one(o, p, D, records_matrix(subjects, out.records, out.times), y, true, 0, num_threads, between_slices, stop);
  return out;
}

RunningSums running_sums(const double* draws, int R, int G, const int* offsets, int n, double coverage, int num_threads) {
  RunningSums out;
  out.mean.resize(R);
  out.lower.resize(R);
  out.upper.resize(R);
  out.total.assign(static_cast<std::size_t>(n) * G, 0.0);
  parallel_blocks(n, num_threads, [&]() {
    return [&, sums = std::vector<double>(G), values = std::vector<double>(G), buffer = std::vector<double>()](int i) mutable {
      std::fill(sums.begin(), sums.end(), 0.0);
      for (int r = offsets[i]; r < offsets[i + 1]; r++) {
        for (int g = 0; g < G; g++) {
          sums[g] += draws[at(r, g, R)];
          values[g] = sums[g];
        }
        summarize(values, coverage, buffer, out.mean[r], out.lower[r], out.upper[r]);
      }
      for (int g = 0; g < G; g++) {
        out.total[at(i, g, n)] = sums[g];
      }
    };
  });
  return out;
}

RecurrentPrediction recurrent_at(const ModelView& model, const std::vector<std::string>& features, const std::vector<double>& times,
                                 const std::vector<DataColumn>& covariates, int n, const Histories& h, double coverage, int num_threads) {
  check_coverage(coverage);
  const ModelMatrix subjects = covariate_matrix(covariates, n, &features);
  const HistoryOnGrid g = on_grid(times, h, n);
  RecurrentPrediction out;
  out.records = expand_recurrent(g.end.data(), g.offsets.data(), g.events.data(), n, times.data());
  const int R = static_cast<int>(out.records.y.size()), G = model.forest.num_samples;
  const std::vector<double> draws = draws_of(model, records_matrix(subjects, out.records, times), num_threads);
  out.intensity = summarize_rows(draws, R, G, coverage, num_threads);
  std::vector<int> offsets(n + 1, 0);
  for (int i = 0; i < n; i++) {
    offsets[i + 1] = offsets[i] + g.end[i];
  }
  out.cumulative = running_sums(draws.data(), R, G, offsets.data(), n, coverage, num_threads);
  out.expected_events = summarize_rows(out.cumulative.total, n, G, coverage, num_threads);
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// Two-part (hurdle) model

HurdleFit fit_hurdle(const std::vector<DataColumn>& covariates, int n, const double* y, const HurdleOptions& o, int num_threads,
                     const BetweenSlices& between_slices, const std::atomic<bool>* stop) {
  check_coverage(o.coverage);
  std::vector<double> positive(n);
  std::vector<int> rows;
  std::vector<double> y_positive;
  for (int i = 0; i < n; i++) {
    check_argument(std::isfinite(y[i]) && y[i] >= 0, "the response must be finite and not negative");
    positive[i] = y[i] > 0;
    if (y[i] > 0) {
      rows.push_back(i);
      y_positive.push_back(o.log_transform ? portable_log(y[i]) : y[i]);
    }
  }
  check_argument(rows.size() >= 5 && static_cast<int>(rows.size()) < n, "the response must have zeros and at least 5 positive values");
  const ModelMatrix m = covariate_matrix(covariates, n, o);
  const int p = static_cast<int>(m.names.size()), D = static_cast<int>(covariates.size());
  check_column_options(o, p, D, 0);
  HurdleFit out;
  out.features = m.names;
  if (stop != nullptr) {
    std::vector<PlannedModel> plans;
    plans.push_back(plan_one(o, p, D, m, positive, true, 0, num_threads));
    plans.push_back(plan_one(o, p, D, select_rows(m, rows), y_positive, false, 1, num_threads));
    std::vector<FittedModel> models = fit_together(std::move(plans), num_threads, between_slices, stop);
    out.zero_model = std::move(models[0]);
    out.positive_model = std::move(models[1]);
    return out;
  }
  out.zero_model = fit_one(o, p, D, m, positive, true, 0, num_threads, between_slices);
  out.positive_model = fit_one(o, p, D, select_rows(m, rows), y_positive, false, 1, num_threads, between_slices);
  return out;
}

HurdleDraws hurdle_draws(const double* positive, const double* location, const double* sigsqs, int n, int G, bool log_scale,
                         std::int32_t seed) {
  HurdleDraws out;
  const std::size_t size = static_cast<std::size_t>(n) * G;
  out.mean.resize(size);
  out.predictive.resize(size);
  Rng rng(seed);
  for (int g = 0; g < G; g++) {
    check_for_interrupt();
    const double sigsq = sigsqs[g], sd = std::sqrt(sigsq);
    for (int i = 0; i < n; i++) {
      const std::size_t k = at(i, g, n);
      const double p = positive[k], mu = location[k];
      out.mean[k] = p * (log_scale ? portable_exp(mu + sigsq / 2) : mu);
      // both numbers are drawn for every record, so that the stream does not depend on the outcome
      const double u = rng.uniform(), e = mu + sd * rng.gaussian();
      out.predictive[k] = u < p ? (log_scale ? portable_exp(e) : e) : 0.0;
    }
  }
  return out;
}

HurdlePrediction hurdle_at(const ModelView& zero_model, const ModelView& positive_model, bool log_transform, const std::vector<std::string>& features,
                           const std::vector<DataColumn>& covariates, int n, double coverage, std::int32_t seed, bool keep_draws, int num_threads) {
  check_coverage(coverage);
  const int G = zero_model.forest.num_samples;
  check_argument(positive_model.forest.num_samples == G && positive_model.kept_sigsqs != nullptr,
                 "the two parts must have the same number of posterior samples, and the positive part its sigma^2 draws");
  const ModelMatrix m = covariate_matrix(covariates, n, &features);
  const std::vector<double> p = draws_of(zero_model, m, num_threads), mu = draws_of(positive_model, m, num_threads);
  HurdlePrediction out;
  out.draws = hurdle_draws(p.data(), mu.data(), positive_model.kept_sigsqs, n, G, log_transform, seed);
  out.mean = summarize_rows(out.draws.mean, n, G, coverage, num_threads);
  out.pi_lower.resize(n);
  out.pi_upper.resize(n);
  out.prob_zero.resize(n);
  out.positive_mean.resize(n);
  parallel_blocks(n, num_threads, [&]() {
    return [&, values = std::vector<double>(G), buffer = std::vector<double>()](int i) mutable {
      double sum_p = 0, sum_positive = 0;
      for (int g = 0; g < G; g++) {
        const std::size_t k = at(i, g, n);
        values[g] = out.draws.predictive[k];
        sum_p += p[k];
        const double s = positive_model.kept_sigsqs[g];
        sum_positive += log_transform ? portable_exp(mu[k] + s / 2) : mu[k];
      }
      const std::pair<double, double> q = central_quantiles(values, (1 - coverage) / 2, buffer);
      out.pi_lower[i] = q.first;
      out.pi_upper[i] = q.second;
      out.prob_zero[i] = 1 - sum_p / G;
      out.positive_mean[i] = sum_positive / G;
    };
  });
  if (!keep_draws) {
    out.draws = HurdleDraws();
  }
  return out;
}

PredictiveScores hurdle_scores_at(const ModelView& zero_model, const ModelView& positive_model, bool log_transform, const std::vector<std::string>& features,
                                  const std::vector<DataColumn>& covariates, int n, const std::vector<double>& y, int num_threads, bool joint) {
  const int G = zero_model.forest.num_samples;
  check_argument(positive_model.forest.num_samples == G && positive_model.kept_sigsqs != nullptr && static_cast<int>(y.size()) == n,
                 "the two parts must have the same number of posterior samples, and there must be a response per row");
  const ModelMatrix m = covariate_matrix(covariates, n, &features);
  return hurdle_scores(draws_of(zero_model, m, num_threads), draws_of(positive_model, m, num_threads),
                       std::vector<double>(positive_model.kept_sigsqs, positive_model.kept_sigsqs + G), log_transform, y, num_threads, joint);
}

// ---------------------------------------------------------------------------------------------------------------------
// Count regression

CountFit fit_count(const std::vector<DataColumn>& covariates, int n, const double* y, const CountOptions& o, int num_threads,
                   const BetweenSlices& between_slices, const std::atomic<bool>* stop) {
  const ModelMatrix m = covariate_matrix(covariates, n, o);
  const int p = static_cast<int>(m.names.size()), D = static_cast<int>(covariates.size());
  check_column_options(o, p, D, 0);
  const ModelColumns columns = model_columns(o, m, p, D);
  CountSpec spec;
  spec.model = model_spec(multiclass_options(columns.options), m, true, num_threads);
  spec.model.settings.interaction_groups = columns.groups;
  spec.negative_binomial = o.negative_binomial;
  spec.exposure = o.exposure;
  spec.prior_sd = o.prior_sd;
  spec.dispersion_a = o.dispersion_a;
  spec.dispersion_b = o.dispersion_b;
  tell_ready(between_slices, stop != nullptr);
  ModelSpec built;
  CountResult r = build_count(spec, std::make_shared<const Predictors>(Predictors::without_values(m.x.data(), m.n, p, num_threads)),
                              std::vector<double>(y, y + n), num_threads, between_slices, stop, &built);
  if (built.num_samples == 0) {
    nothing_built();
  }
  spec.model = built;
  CountFit out;
  out.features = m.names;
  out.model.spec = spec.model;
  out.model.spec.settings.classification = false;  // the forest gives log f(x) itself, not a probability
  out.model.p = p;
  out.model.result = std::move(r.model);
  // the model file holds a variance per sample of a forest that is not probit, and the draws of sigma^2 of R's lists: 1 stands for them
  out.model.result.kept_sigsqs.assign(static_cast<std::size_t>(spec.model.num_samples), 1.0);
  out.model.result.sigsqs.assign((static_cast<std::size_t>(spec.model.num_iterations()) + 1) * spec.model.num_chains, 1.0);
  out.ln_base_rate = r.ln_base_rate;
  out.prior_sd = r.prior_sd;
  out.dispersion = std::move(r.dispersion);
  out.dispersion_trace = std::move(r.dispersion_trace);
  return out;
}

CountPrediction count_at(const ModelView& model, double ln_base_rate, const double* dispersion, const std::vector<std::string>& features,
                         const std::vector<DataColumn>& covariates, int n, const double* exposure, double coverage, bool keep_draws, int num_threads) {
  check_coverage(coverage);
  const int G = model.forest.num_samples;
  std::vector<double> ln_expected(n, ln_base_rate);
  for (int i = 0; exposure != nullptr && i < n; i++) {
    check_argument(exposure[i] > 0 && std::isfinite(exposure[i]), "the exposures must be positive and finite");
    ln_expected[i] += portable_log(exposure[i]);
  }
  const ModelMatrix m = covariate_matrix(covariates, n, &features);
  std::vector<double> draws = draws_of(model, m, num_threads);
  CountPrediction out;
  out.pi_lower.resize(n);
  out.pi_upper.resize(n);
  out.prob_zero.resize(n);
  parallel_blocks(n, num_threads, [&]() {
    return [&, means = std::vector<double>(G)](int i) mutable {
      for (int g = 0; g < G; g++) {
        means[g] = portable_exp(ln_expected[i] + draws[at(i, g, n)]);
        draws[at(i, g, n)] = means[g];
      }
      const CountPredictive p = count_predictive(means.data(), dispersion, G, coverage);
      out.pi_lower[i] = p.lower;
      out.pi_upper[i] = p.upper;
      out.prob_zero[i] = p.prob_zero;
    };
  });
  out.mean = summarize_rows(draws, n, G, coverage, num_threads);
  if (keep_draws) {
    out.mean_draws = std::move(draws);
  }
  return out;
}

}  // namespace bart
