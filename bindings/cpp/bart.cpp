#include "bart_core.h"

#include "bart.hpp"
#include "bart_build.hpp"
#include "bart_extended_models.hpp"
#include "bart_internal.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"

#include "bart_augment.h"
#include "bart_checks.h"
#include "bart_diagnostics.h"
#include "bart_gpu.h"
#include "bart_heteroskedasticity.h"
#include "bart_independence.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_multiclass.h"
#include "bart_ordinal.h"
#include "bart_options.h"
#include "bart_parallel.h"
#include "bart_preprocess.h"
#include "bart_quantile.h"
#include "bart_refits.h"
#include "bart_rng.h"
#include "bart_summaries.h"
#include "bart_wrappers.h"

// ModelBuild needs threads, which WebAssembly may not have
#if defined(BART_NO_BACKGROUND) || (defined(__EMSCRIPTEN__) && !defined(__EMSCRIPTEN_PTHREADS__))
#define BART_HAS_BACKGROUND 0
#else
#define BART_HAS_BACKGROUND 1
#include "bart_background.h"
#include "bart_watch.h"

#include <condition_variable>
#endif

#include <algorithm>
#include <chrono>
#include <climits>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <numeric>
#include <optional>
#include <utility>

namespace bart {

namespace {

void require(bool ok, const std::string& message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

// The columns of a table as the preprocessing takes them: with codes of factors 1, 2, ... and its own missing value
struct EngineTable {
  int n;
  std::vector<DataColumn> columns;
  std::vector<std::vector<int>> codes;

  explicit EngineTable(const Table& t) : n(t.num_rows), codes(t.columns.size()) {
    require(n > 0 && !t.columns.empty(), "the data are empty");
    for (std::size_t j = 0; j < t.columns.size(); j++) {
      const Column& from = t.columns[j];
      require((from.numbers == nullptr) != (from.codes == nullptr), "column \"" + from.name + "\" must have either numbers or codes");
      DataColumn c;
      c.name = from.name;
      c.numbers = from.numbers;
      if (from.codes != nullptr) {
        c.is_factor = true;
        c.levels = from.levels;
        codes[j].resize(n);
        for (int i = 0; i < n; i++) {
          require(from.codes[i] < static_cast<int>(from.levels.size()), "the factor \"" + from.name + "\" has a code beyond its levels");
          codes[j][i] = from.codes[i] < 0 ? DataColumn::MISSING_INTEGER : from.codes[i] + 1;
        }
        c.integers = codes[j].data();
      }
      columns.push_back(std::move(c));
    }
  }
  // use(table) with the table as it was given
  template <class Use>
  void as_given(Use use) const {
    Table t;
    t.num_rows = n;
    std::vector<std::vector<std::int32_t>> from_0(columns.size());
    for (std::size_t j = 0; j < columns.size(); j++) {
      Column c;
      c.name = columns[j].name;
      c.numbers = columns[j].numbers;
      if (columns[j].is_factor) {
        for (int code : codes[j]) {
          from_0[j].push_back(code == DataColumn::MISSING_INTEGER ? -1 : code - 1);
        }
        c.codes = from_0[j].data();
        c.levels = columns[j].levels;
      }
      t.columns.push_back(std::move(c));
    }
    use(t);
  }
  EngineTable(const EngineTable&) = delete;
  EngineTable& operator=(const EngineTable&) = delete;
};

bool any_missing(const std::vector<double>& x) {
  return std::any_of(x.begin(), x.end(), [](double v) { return std::isnan(v); });
}

// R's check_quantile(): whether the other options allow a quantile, if there is one
void check_quantile(const FitOptions& o, bool of_classes, bool censored, bool heteroskedastic) {
  if (std::isnan(o.quantile)) {
    return;
  }
  require(o.quantile > 0 && o.quantile < 1, "quantile must be strictly between 0 and 1.");
  require(!of_classes, "quantile is for regression: y must be numeric.");
  require(!censored, "quantile does not support censored or y_upper.");
  require(!heteroskedastic, "quantile does not support heteroskedastic = TRUE: a quantile model needs no model of the variance, as each quantile has trees of its own.");
  require(!o.log_response, "quantile does not support response_transform = \"log\": give log(y) as the response and take exp() of the predictions and the ends of the "
                           "credible intervals, as the quantiles of y are exp() of those of log(y).");
  require(o.num_warm_start == 0, "quantile does not support num_warm_start.");
}

void refuse_quantile_in_cv(const FitOptions& o) {
  require(std::isnan(o.quantile), "bartMachineCV does not support quantile models: compare settings with k_fold_cv(quantile = ...), which returns the check loss.");
}

// The data and settings of a model to build
struct Problem {
  EngineTable table;
  ModelMatrix matrix;
  TrainingData data;
  ModelSpec spec;

  Problem(const Table& t, const double* y, const FitOptions& o, int num_threads) : table(t) {
    for (const DataColumn& c : table.columns) {
      require(!c.is_factor || !c.levels.empty(), "the factor \"" + c.name + "\" has no levels");
    }
    require(y != nullptr, "there is no response");
    require(!o.log_response, "response_transform = \"log\" is for a regression by bart_machine_extended, k_fold_cv, and bart_machine_extended_cv or, where there is none, bart_machine_cv: here, give log(y) as the response");
    internal::refuse_quantile(o);
    internal::refuse_nonparametric_errors(o);
    data.y.assign(y, y + table.n);
    for (double v : data.y) {
      require(std::isfinite(v), "the response has missing or infinite values");
      require(!o.classification || v == 0 || v == 1, "the response of a classification model must be 0 or 1");
    }
    matrix = model_matrix(table.columns, table.n, o.use_missing_data && o.missing_indicators, nullptr, o.factor_orders);
    require(o.use_missing_data || !any_missing(matrix.x), "the data have missing values: set use_missing_data");
    data.x = std::make_shared<const Predictors>(matrix.x, table.n, static_cast<int>(matrix.names.size()), num_threads);
    data.prior_variance = o.prior_variance;
    Options options = o;
    if (!o.column_weights.empty()) {
      require(o.column_weights.size() == table.columns.size(), "there must be one prior weight per column of the data");
      options.predictor_weights.clear();
      for (std::size_t j = 0; j < matrix.names.size(); j++) {
        options.predictor_weights.push_back(o.column_weights[matrix.data_column[j]] / std::max(1, matrix.num_levels[j]));
      }
    }
    spec = model_spec(options, matrix, o.classification, num_threads);
    if (!o.classification) {
      spec.settings.sample_var_y = data.prior_variance.estimate(*data.x, data.y, num_threads);
    }
  }
};

void report(const ShareDone& progress, double share) {
  if (progress && !progress(std::min(share, 1.0))) {
    throw Interrupted();
  }
}

// What the sampler reports, the iterations of every chain, as the share of the work
std::function<void(const std::vector<int>&)> iterations_done(const ShareDone& progress, const ModelSpec& spec) {
  const double total = static_cast<double>(spec.num_iterations()) * spec.num_chains;
  return [&progress, total](const std::vector<int>& iterations) {
    double done = 0;
    for (int i : iterations) {
      done += std::max(i, 0);
    }
    report(progress, done / total);
  };
}

Progress builds_done(const ShareDone& progress, int num_builds) {
  return [progress, num_builds](int num_done) { report(progress, static_cast<double>(num_done) / num_builds); };
}

}  // namespace

namespace {
thread_local std::function<bool()> ask_whether_to_go_on;
}

void set_interrupt_check(std::function<bool()> go_on) {
  ask_whether_to_go_on = std::move(go_on);
  interrupt_check = !ask_whether_to_go_on ? nullptr : InterruptCheck([] {
    if (!ask_whether_to_go_on()) {
      throw Interrupted();
    }
  });
}

// The noise of a heteroskedastic model: s(x) at its training rows (bart_augment.h; not known of a loaded model), of y or of log(y)
struct VaryingNoise {
  bool of_log = false;
  NoiseRange sd;
};

struct BartModel::Data {
  std::vector<TrainingColumn> columns_;
  bool use_missing_data_ = false, missing_indicators_ = false;
  std::vector<std::string> features_;
  ModelSpec spec_;
  ForestArrays forest_;
  ResponseScale scale_;
  std::vector<double> kept_sigsqs_;
  // the record of the sampler, only in the program that built the model
  int num_iterations_ = 0;
  std::vector<double> sigsq_record_;
  std::vector<unsigned char> mh_record_;
  std::vector<int> num_leaves_record_;  // (num_iterations + 1) x num_chains: the number of leaves of the sum of trees
  // what R's summary() prints about the training data and the build, only in the program that built the model
  int num_rows_ = 0;
  int num_threads_ = 0;
  bool chains_follow_threads_ = true;
  bool whole_ = true;                 // false: the trees of an ExtendedModel, whose other parts are not here
  bool censored_ = false;             // the response is, so there is no held-out error, to which the texts then do not point
  bool k_fold_cv_ = true;             // R's k_fold_cv() supports such a model, so that the text of the diagnostics names it
  double quantile_ = NaN;             // of a quantile model, whose sigma^2 is that of its working errors
  double prior_k_ = NaN;              // and its k
  double mean_num_clusters_ = NaN;    // of nonparametric errors: their number of clusters, on average over the draws; NaN: normal errors
  std::optional<VaryingNoise> varying_noise_;  // of a heteroskedastic model, whose kept_sigsqs_ are a constant
  // the rows of the training data (every column, also those of a linear part and of random intercepts) whose f(x) gives the R-hat of the summary, and
  // their numbers; null: a loaded model
  std::shared_ptr<const internal::RowsOfTable> rows_of_f_;
  std::vector<int> row_numbers_of_f_;
  double var_y_ = NaN;                // the variance of the response as it was modelled (of a classification 1 or 0), for the sampling error of the summary
  double build_seconds_ = NaN;
  PriorVariance prior_variance_;      // how the prior of sigma^2 is set from the data, for models of other data
  double sig_sq_est_ = NaN;           // the estimate of sigma^2 the prior is set from, on the scale of y
  std::vector<double> ks_record_;     // (num_iterations + 1) x num_chains, if k is sampled
  std::vector<double> split_probs_, concentrations_;  // with the sparse prior: see BartModel::split_probabilities()
  std::vector<double> y_, in_sample_; // the response, and the posterior mean of its fit (empty: not computed)

  ForestView view() const {
    return {spec_.num_samples, spec_.settings.num_trees, static_cast<int>(features_.size()), forest_.tree_start.data(),
            forest_.split_attribute.data(), forest_.value.data(), forest_.left_child.data(), forest_.missing_right.data()};
  }
  // the model matrix of new data
  std::vector<double> encode(const Table& data) const;
  std::string summary_of_build(const std::string& version, const std::string& response) const;
  std::vector<double> kept_ks() const;  // the draws of k of the kept iterations, chain after chain (empty: k is fixed, or the model was loaded)
  Results summary_values_of_build() const;
  std::vector<double> residuals() const;  // in sample; for the checks of the assumptions
  void require_fit() const {              // what those checks need, as in R; the first two also a model without additions to the sampler
    require(!y_.empty(), "the check needs a model that was fitted in this program: a loaded model does not know its training data");
  }
  // R's stop_if_quantile()
  void not_of_a_quantile(const std::string& what, const std::string& advice = "") const {
    require(std::isnan(quantile_), what + " does not support quantile models (this one was built with quantile = " + internal::r_number(quantile_) + ")" +
                                       (advice.empty() ? "." : ": " + advice));
  }
  void require_plain_fit(const char* what) const {
    not_of_a_quantile(what);
    require(whole_, "the tests of constant variance and of independence do not support models with a linear part, random intercepts, censoring, ordinal responses, "
                                 "heteroskedastic noise or nonparametric_errors");
    require_fit();
  }
  // that of the training data, which a model does not keep
  std::vector<double> encode_training(const Table& training) const {
    require(num_rows_ == 0 || training.num_rows == num_rows_, "the training data must have the rows the model was fitted to");
    return encode(training);
  }
};

// A model from what the engine built of a problem (a friend of BartModel, which keeps its data private). training: the whole table, if the problem has
// only the columns of the trees
struct ModelAssembly {
  static BartModel make(const Problem& problem, const FitOptions& options, ModelResult&& result, int num_threads, double build_seconds = NaN,
                        bool whole = true, const Table* training = nullptr, bool censored = false, bool k_fold_cv = true, double quantile = NaN,
                        double mean_num_clusters = NaN, const std::optional<VaryingNoise>& varying_noise = {}) {
    const auto shared = std::make_shared<BartModel::Data>();
    BartModel::Data& m = *shared;
    m.quantile_ = quantile;
    m.prior_k_ = std::isnan(quantile) ? NaN : problem.spec.settings.k;
    for (const DataColumn& c : problem.table.columns) {
      m.columns_.push_back({c.name, c.is_factor, c.levels});
    }
    m.use_missing_data_ = options.use_missing_data;
    m.missing_indicators_ = options.use_missing_data && options.missing_indicators;
    m.features_ = problem.matrix.names;
    m.spec_ = problem.spec;
    m.forest_ = std::move(result.forest);
    m.scale_ = result.scale;
    if (!options.classification) {
      m.kept_sigsqs_ = std::move(result.kept_sigsqs);
      m.sigsq_record_ = std::move(result.sigsqs);
    }
    m.num_iterations_ = problem.spec.num_iterations();
    m.mh_record_ = std::move(result.mh_record);
    m.num_leaves_record_ = std::move(result.num_leaves);
    m.num_rows_ = problem.table.n;
    m.var_y_ = sample_variance(problem.data.y.data(), static_cast<int>(problem.data.y.size()));
    m.num_threads_ = std::max(1, num_threads);
    m.chains_follow_threads_ = options.num_chains <= 0;
    m.build_seconds_ = build_seconds;
    m.whole_ = whole;
    m.censored_ = censored;
    m.k_fold_cv_ = k_fold_cv;
    m.mean_num_clusters_ = mean_num_clusters;
    m.varying_noise_ = varying_noise;
    const auto keep_rows_of_f = [&m](const Table& data) {
      m.row_numbers_of_f_ = internal::convergence_rows(ConvergenceOptions(), &data, 0);
      m.rows_of_f_ = std::make_shared<const internal::RowsOfTable>(data, m.row_numbers_of_f_);
    };
    if (training != nullptr) {
      keep_rows_of_f(*training);
    } else {
      problem.table.as_given(keep_rows_of_f);
    }
    m.prior_variance_ = options.prior_variance;
    if (!options.classification) {
      const double range = m.scale_.y_max - m.scale_.y_min;
      m.sig_sq_est_ = options.prior_variance.from == PriorVariance::From::given ? options.prior_variance.given
                                                                               : problem.spec.settings.sample_var_y * (range * range);  // R's order
    }
    if (problem.spec.settings.sample_k) {
      m.ks_record_ = std::move(result.ks);
    }
    m.split_probs_ = std::move(result.split_probs);
    m.concentrations_ = std::move(result.concentrations);
    if (!result.in_sample_mean.empty()) {
      m.y_ = problem.data.y;
      m.in_sample_ = std::move(result.in_sample_mean);
    }
    return BartModel(shared);
  }

  // f(x) of a model that is its trees alone
  static BartModel::DrawsAt draws_of_trees(const BartModel& model, int num_threads) {
    return [&model, num_threads](const Table& at) {
      std::vector<double> draws(static_cast<std::size_t>(at.num_rows) * static_cast<std::size_t>(model.num_samples()));
      model.posterior(at, num_threads, draws.data());
      return draws;
    };
  }

  // The model of one forest of a model file of version 3
  static BartModel of_stored(const StoredForest& f, const std::vector<StoredColumn>& columns, bool use_missing_data, bool missing_indicators,
                             bool censored = false, bool k_fold_cv = true, double quantile = NaN, double prior_k = NaN,
                             double mean_num_clusters = NaN, const std::optional<VaryingNoise>& varying_noise = {}) {
    const auto shared = std::make_shared<BartModel::Data>();
    BartModel::Data& m = *shared;
    m.quantile_ = quantile;
    m.prior_k_ = prior_k;
    m.censored_ = censored;
    m.k_fold_cv_ = k_fold_cv;
    m.mean_num_clusters_ = mean_num_clusters;
    m.varying_noise_ = varying_noise;
    m.spec_.settings.classification = f.classification;
    m.spec_.settings.num_trees = f.num_trees;
    m.spec_.num_samples = f.num_samples;
    m.spec_.num_chains = f.num_chains;
    m.spec_.has_seed = f.has_seed;
    m.spec_.seed = f.seed;
    m.use_missing_data_ = use_missing_data;
    m.missing_indicators_ = missing_indicators;
    m.features_ = f.features;
    m.forest_ = f.forest;
    m.scale_ = f.scale();
    m.kept_sigsqs_ = f.kept_sigsqs;
    for (const StoredColumn& c : columns) {
      m.columns_.push_back({c.name, c.is_factor, c.levels});
    }
    return BartModel(shared);
  }
  static Results convergence_with_f(const BartModel& model, const Table* training, const ConvergenceOptions& o, bool probabilities, const BartModel::DrawsAt& f_draws,
                                    const std::vector<double>& tau_sq) {
    return model.convergence_with_f(training, o, probabilities, f_draws, tau_sq);
  }
  static StoredForest stored(const BartModel& model) {
    const BartModel::Data& m = *model.data_;
    StoredForest f;
    f.classification = m.scale_.classification;
    f.num_trees = m.spec_.settings.num_trees;
    f.num_samples = m.spec_.num_samples;
    f.num_chains = m.spec_.num_chains;
    f.has_seed = m.spec_.has_seed;
    f.seed = m.spec_.seed;
    f.y_min = m.scale_.y_min;
    f.y_max = m.scale_.y_max;
    f.features = m.features_;
    f.forest = m.forest_;
    f.forest.leaf_y_avg.clear();
    f.kept_sigsqs = m.kept_sigsqs_;
    return f;
  }
  // What R's summary() reports of the chains (convergence_summary_stats()), from the draws of f(x) at the rows of the training data that R's
  // bart_machine_convergence_diagnostics() checks by default: the largest split R-hat, and the sampling error of the mean prediction as a share of the variance
  // of the response; each NaN with a reason if there is none
  struct ChainsOfF {
    double rhat = NaN, sampling_error = NaN;
    int num_rows = 0, num_chains = 0;
    std::string reason, sampling_error_reason;
  };
  static ChainsOfF chains_of_f(const BartModel& model, const BartModel::DrawsAt& f_draws) {
    const BartModel::Data& m = *model.data_;
    ChainsOfF out;
    if (m.num_iterations_ == 0 || m.rows_of_f_ == nullptr) {
      out.reason = out.sampling_error_reason = "a loaded model has no training data";
      return out;
    }
    try {
      const internal::KeptLayout layout = internal::kept_layout(m.spec_.num_samples, m.spec_.num_chains);
      const std::vector<double> draws = f_draws(m.rows_of_f_->table());
      for (const internal::Quantity& q : internal::f_at_rows(draws, m.scale_.classification, m.row_numbers_of_f_, layout)) {
        const double rhat = bart::convergence(q.draws.data(), q.length, static_cast<int>(q.chains.size())).rhat;
        if (!std::isnan(rhat) && !(out.rhat >= rhat)) {
          out.rhat = rhat;
        }
      }
      out.num_rows = static_cast<int>(m.row_numbers_of_f_.size());
      out.num_chains = static_cast<int>(layout.chains.size());
      if (std::isnan(out.rhat)) {
        out.reason = out.sampling_error_reason = "too few draws per chain";
        return out;
      }
      if (!m.censored_) {
        std::vector<const double*> of_chains;
        for (int c : layout.chains) {
          of_chains.push_back(draws.data() + static_cast<std::size_t>(c) * layout.share * out.num_rows);
        }
        out.sampling_error = sampling_error_of_mean(of_chains, layout.length, out.num_rows, m.var_y_);
      }
      if (std::isnan(out.sampling_error)) {
        out.sampling_error_reason = m.censored_          ? "the variance of a censored response is not known"
                                    : out.num_chains < 2 ? "one chain cannot show it: see num_chains"
                                                         : "y does not vary";
      }
    } catch (const Interrupted&) {
      throw;
    } catch (const std::exception& e) {
      out.rhat = out.sampling_error = NaN;
      out.reason = out.sampling_error_reason = e.what();
    }
    return out;
  }
  // summary() and summary_values() of the trees of a model whose f(x) has other parts too
  static std::string summary_with_f(const BartModel& model, const std::string& version, const std::vector<std::string>& labels, double prob_rule,
                                    const BartModel::DrawsAt& f_draws) {
    return model.summary_with_f(version, labels, prob_rule, f_draws);
  }
  static Results summary_values_with_f(const BartModel& model, double prob_rule, const BartModel::DrawsAt& f_draws) {
    return model.summary_values_with_f(prob_rule, f_draws);
  }
  // of the threads the model was fitted with
  static int num_threads(const BartModel& model) { return std::max(1, model.data_->num_threads_); }
  static std::string summary_of_build(const BartModel& model, const std::string& version, const std::string& response) {
    return model.data_->summary_of_build(version, response);
  }
  static Results summary_values_of_build(const BartModel& model) { return model.data_->summary_values_of_build(); }
  static const std::vector<double>& in_sample(const BartModel& model) { return model.data_->in_sample_; }
  static ForestView view(const BartModel& model) { return model.data_->view(); }
  static const BartModel::Data& data(const BartModel& model) { return *model.data_; }
  static std::vector<double> encode(const BartModel& model, const Table& data) { return model.data_->encode(data); }
};

namespace {

// How a build goes on: since when, whom it tells the iterations of its chains, and what ends it early (null: nothing), as for build_model()
struct Course {
  std::chrono::steady_clock::time_point start;
  std::function<void(const std::vector<int>&)> report;
  const std::atomic<bool>* stop = nullptr;
  double seconds() const { return std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count(); }
};

// The model of a problem, whose specification becomes that of the model as it was built; none if it was stopped in the burn-in
std::optional<BartModel> build_plain(Problem& problem, const FitOptions& options, int num_threads, const Course& course) {
  ModelSpec built;
  // in_sample: the fit to the training data, for summary(), as R's run_in_sample = TRUE (it changes no draw)
  ModelResult result = build_model(problem.spec, problem.data.x, problem.data.y, true, num_threads, course.report, course.stop, &built);
  if (built.num_samples == 0) {
    return std::nullopt;
  }
  problem.spec = built;
  problem.spec.watch = nullptr;  // it was for this build only, not for those that the model's checks make
  return ModelAssembly::make(problem, options, std::move(result), num_threads, course.seconds());
}

}  // namespace

BartModel BartModel::fit(const Table& data, const double* y, const FitOptions& options, int num_threads, const ShareDone& progress) {
  const auto start = std::chrono::steady_clock::now();
  Problem problem(data, y, options, num_threads);
  return *build_plain(problem, options, num_threads, {start, iterations_done(progress, problem.spec)});
}

std::vector<BartModel> BartModel::replicates(const Table& data, const double* y, const FitOptions& options, int num_models, int num_threads,
                                             const ShareDone& progress) {
  require(num_models >= 1, "there must be at least one model");
  const Problem problem(data, y, options, num_threads);
  std::vector<ModelResult> results = bart::replicates(problem.spec, problem.data, num_models, num_threads, builds_done(progress, num_models));
  std::vector<BartModel> out;
  out.reserve(results.size());
  for (ModelResult& r : results) {
    out.push_back(ModelAssembly::make(problem, options, std::move(r), num_threads));
  }
  return out;
}


std::vector<unsigned char> BartModel::serialize(int version) const {
  const Data& m = *data_;
  SavedModel s;
  s.classification = m.spec_.settings.classification;
  s.num_trees = m.spec_.settings.num_trees;
  s.num_samples = m.spec_.num_samples;
  s.num_chains = m.spec_.num_chains;
  s.has_seed = m.spec_.has_seed;
  s.seed = m.spec_.seed;
  s.use_missing_data = m.use_missing_data_;
  s.missing_indicators = m.missing_indicators_;
  s.y_min = m.scale_.y_min;
  s.y_max = m.scale_.y_max;
  for (const TrainingColumn& c : m.columns_) {
    s.columns.push_back({c.name, c.is_factor, c.levels});
  }
  s.features = m.features_;
  s.forest = m.forest_;
  s.forest.leaf_y_avg.clear();
  s.sigsqs = m.kept_sigsqs_;
  s.labels = labels_;
  return write_model_file(s, version);
}

BartModel BartModel::deserialize(const unsigned char* data, std::size_t size) {
  require(data != nullptr, "this is not a file of a bartMachine model");
  const std::int64_t kind = model_file_kind_code(data, size);
  require(kind == 0 || kind == static_cast<std::int64_t>(ModelKind::classification), "the file holds another kind of model (causal effects, survival, ...): load it as a WrapperModel");
  SavedModel s = read_model_file(data, size);
  const auto shared = std::make_shared<Data>();
  Data& m = *shared;
  m.spec_.settings.classification = s.classification;
  m.spec_.settings.num_trees = s.num_trees;
  m.spec_.num_samples = s.num_samples;
  m.spec_.num_chains = s.num_chains;
  m.spec_.has_seed = s.has_seed;
  m.spec_.seed = s.seed;
  m.use_missing_data_ = s.use_missing_data;
  m.missing_indicators_ = s.missing_indicators;
  m.scale_.classification = s.classification;
  m.scale_.y_min = s.y_min;
  m.scale_.y_max = s.y_max;
  for (SavedColumn& c : s.columns) {
    m.columns_.push_back({std::move(c.name), c.is_factor, std::move(c.levels)});
  }
  m.features_ = std::move(s.features);
  m.forest_ = std::move(s.forest);
  m.kept_sigsqs_ = std::move(s.sigsqs);
  BartModel model(shared);
  model.labels_ = std::move(s.labels);
  return model;
}

void BartModel::set_labels(const std::vector<std::string>& labels) {
  require(classification(), "a regression has no classes to label");
  check_class_labels(labels);
  const auto quoted = [](const std::string& s) { return "\"" + s + "\""; };
  if (!labels_.empty()) {
    require(labels == labels_, "the classes of the model are " + quoted(labels_[0]) + ", whose probability it predicts, and " + quoted(labels_[1]) + ", and the labels given are " +
                                   quoted(labels[0]) + " and " + quoted(labels[1]) + (labels[0] == labels_[1] && labels[1] == labels_[0] ? ", in the other order" : ""));
    return;
  }
  labels_ = labels;
}

std::vector<double> BartModel::Data::encode(const Table& data) const {
  EngineTable table(data);
  // the columns in the order of the training data, then the others: model_matrix() tells columns of the same name apart by their order
  std::vector<DataColumn> ordered;
  std::vector<char> taken(table.columns.size(), 0);
  for (const TrainingColumn& c : columns_) {
    std::size_t j = 0;
    while (j < table.columns.size() && (taken[j] || table.columns[j].name != c.name)) {
      j++;
    }
    require(j < table.columns.size(), "the data have no column \"" + c.name + "\"");
    taken[j] = 1;
    DataColumn* found = &table.columns[j];
    require(found->is_factor == c.is_factor, "column \"" + c.name + "\" must " + (c.is_factor ? "" : "not ") + "be a factor, as in the training data");
    // a missing value is missing in the indicators of all levels of the training data, also of those that the new data do not list
    for (const std::string& level : c.levels) {
      if (std::find(found->levels.begin(), found->levels.end(), level) == found->levels.end()) {
        found->levels.push_back(level);
      }
    }
    ordered.push_back(*found);
  }
  for (std::size_t j = 0; j < table.columns.size(); j++) {
    if (!taken[j]) {
      ordered.push_back(table.columns[j]);
    }
  }
  ModelMatrix matrix = model_matrix(ordered, table.n, missing_indicators_, &features_);
  require(use_missing_data_ || !any_missing(matrix.x), "the data have missing values, and the model was built without use_missing_data");
  return std::move(matrix.x);
}

bool BartModel::classification() const { return data_->scale_.classification; }
int BartModel::num_samples() const { return data_->spec_.num_samples; }
int BartModel::num_trees() const { return data_->spec_.settings.num_trees; }
const std::vector<TrainingColumn>& BartModel::columns() const { return data_->columns_; }
const std::vector<std::string>& BartModel::features() const { return data_->features_; }
const std::vector<double>& BartModel::sigsqs() const { return data_->kept_sigsqs_; }

void BartModel::predict(const Table& data, int num_threads, double* mean) const {
  const std::vector<double> x = data_->encode(data);
  bart::predict(data_->view(), data_->scale_, x.data(), data.num_rows, num_threads, nullptr, mean);
}

// the same numbers in both
static PosteriorSummary summary_of(SummarizePosteriorVia via) {
  require(via == SummarizePosteriorVia::mean || via == SummarizePosteriorVia::median || via == SummarizePosteriorVia::mode,
          "summarize_posterior_via must be \"mean\", \"median\" or \"mode\"");
  return static_cast<PosteriorSummary>(via);
}

static const char* const ONLY_MEANS = "summarize_posterior_via is for regression: the predictions of this model are the posterior means of class probabilities";

SummarizePosteriorVia summarize_posterior_via_of(const std::string& name) { return static_cast<SummarizePosteriorVia>(posterior_summary_of(name)); }

void BartModel::predict(const Table& data, int num_threads, double* y_hat, SummarizePosteriorVia via) const {
  const PosteriorSummary summary = summary_of(via);
  if (summary == PosteriorSummary::mean) {
    predict(data, num_threads, y_hat);
    return;
  }
  require(!data_->scale_.classification, ONLY_MEANS);
  const std::vector<double> x = data_->encode(data);
  const ForestView forest = data_->view();
  summarize_draws(draws_of_forest(forest, data_->scale_, x.data(), data.num_rows), data.num_rows, forest.num_samples, summary, num_threads, y_hat);
}

// the values of this name, or null
static const std::vector<double>* values_if_any(const Results& results, const char* name) {
  const auto found = std::find_if(results.begin(), results.end(), [&](const NamedArray& a) { return a.name == name; });
  return found == results.end() ? nullptr : &found->values;
}

void BartModel::average_prediction(const std::vector<const BartModel*>& models, const Table& data, int num_threads, double* mean) {
  require(!models.empty() && mean != nullptr, "there are no models, or nowhere to put the result");
  std::vector<ForestView> views;
  std::vector<ResponseScale> scales;
  for (const BartModel* m : models) {
    require(m != nullptr, "a model is missing");
    require(m->data_->features_ == models[0]->data_->features_ && m->data_->scale_.classification == models[0]->data_->scale_.classification,
            "the models must be fitted to the same columns, all regressions or all classifications");
    views.push_back(m->data_->view());
    scales.push_back(m->data_->scale_);
  }
  const std::vector<double> x = models[0]->data_->encode(data);
  const std::vector<double> r = bart::average_prediction(views, scales, x.data(), data.num_rows, num_threads);
  std::copy(r.begin(), r.end(), mean);
}

void BartModel::posterior(const Table& data, int num_threads, double* draws) const {
  const std::vector<double> x = data_->encode(data);
  bart::predict(data_->view(), data_->scale_, x.data(), data.num_rows, num_threads, draws, nullptr);
}

void BartModel::credible_intervals(const Table& data, double conf_level, int num_threads, double* ends) const {
  require(conf_level >= 0 && conf_level <= 1, "conf_level must be between 0 and 1");
  const std::vector<double> x = data_->encode(data);
  bart::forest_credible_intervals(data_->view(), data_->scale_, x.data(), data.num_rows, conf_level, num_threads, ends);
}

void BartModel::prediction_intervals(const Table& data, double conf_level, int num_draws_per_row, int num_threads, double* ends) const {
  require(!data_->scale_.classification, "prediction intervals are not possible for classification");
  data_->not_of_a_quantile("calc_prediction_intervals()", "for an interval that contains a new y with probability 0.9, fit two models, with quantile = 0.05 and "
                                                          "quantile = 0.95, and take their predictions.");
  require(conf_level >= 0 && conf_level <= 1 && num_draws_per_row >= 0, "conf_level must be between 0 and 1 and num_draws_per_row not negative");
  const std::vector<double> x = data_->encode(data);
  bart::forest_prediction_intervals(data_->view(), data_->scale_, x.data(), data.num_rows, data_->kept_sigsqs_.data(),
                             conf_level, num_draws_per_row, data_->spec_.has_seed ? data_->spec_.seed : fresh_seed(), num_threads, ends);
}

void BartModel::partial_dependence(const Table& data, int feature, const std::vector<double>& values, int num_threads, double* averages) const {
  require(feature >= 0 && feature < static_cast<int>(data_->features_.size()) && !values.empty(), "there is no such feature, or no value");
  const std::vector<double> x = data_->encode(data);
  std::vector<int> zeroed, all(data.num_rows);
  std::iota(all.begin(), all.end(), 0);
  for (std::size_t j = 0; j < data_->features_.size(); j++) {
    if (data_->missing_indicators_ && data_->features_[j] == "M_" + data_->features_[feature]) {
      zeroed.push_back(static_cast<int>(j));
    }
  }
  const std::vector<double> result = bart::partial_dependence(data_->view(), data_->scale_, x.data(), data.num_rows, feature, zeroed, values,
                                                              std::vector<std::vector<int>>(values.size(), all), num_threads);
  std::copy(result.begin(), result.end(), averages);
}

void BartModel::tree_shapes(int* depths, int* num_nodes) const { bart::tree_shapes(data_->view(), depths, num_nodes); }

void BartModel::leaves(const Table& data, int* leaf) const {
  require(leaf != nullptr, "there is nowhere to put the result");
  const std::vector<double> x = data_->encode(data);
  const ForestView f = data_->view();
  const std::size_t n = static_cast<std::size_t>(data.num_rows);
  for (int m = 0; m < f.num_trees; m++) {
    for (int g = 0; g < f.num_samples; g++) {
      check_for_interrupt();
      find_leaves(f, g * f.num_trees + m, x.data(), data.num_rows, leaf + n * (g + static_cast<std::size_t>(f.num_samples) * m));
    }
  }
}

void BartModel::same_leaf(const Table& training, const Table* new_data, unsigned char* same) const {
  require(same != nullptr, "there is nowhere to put the result");
  const std::vector<double> x = data_->encode_training(training);
  const std::vector<double> x_star = new_data == nullptr ? x : data_->encode(*new_data);
  same_leaf_indicators(data_->view(), x.data(), training.num_rows, x_star.data(), new_data == nullptr ? training.num_rows : new_data->num_rows, same);
}

void BartModel::projection_weights(const Table& training, const Table* new_data, int num_threads, double* weights) const {
  require(weights != nullptr, "there is nowhere to put the result");
  data_->not_of_a_quantile("get_projection_weights()", "a quantile is not a weighted average of the responses.");
  const std::vector<double> x = data_->encode_training(training);
  const std::vector<double> x_star = new_data == nullptr ? x : data_->encode(*new_data);
  const std::vector<double> w = bart::projection_weights(data_->view(), x.data(), training.num_rows, x_star.data(),
                                                         new_data == nullptr ? training.num_rows : new_data->num_rows, num_threads);
  std::copy(w.begin(), w.end(), weights);
}

void BartModel::scaled_projection_weights(const Table& training, const double* y, const Table* new_data, int num_threads, double* weights) const {
  require(!data_->scale_.classification, "the scaled projection weights (regression_kludge) are for regression");
  require(y != nullptr, "there is no response");
  projection_weights(training, new_data, num_threads, weights);
  const Table& at = new_data == nullptr ? training : *new_data;
  const std::size_t n_star = static_cast<std::size_t>(at.num_rows), n = static_cast<std::size_t>(training.num_rows);
  std::vector<double> y_hat(n_star), projected(n_star, 0.0);
  predict(at, num_threads, y_hat.data());
  for (std::size_t i = 0; i < n; i++) {
    for (std::size_t s = 0; s < n_star; s++) {
      projected[s] += weights[s + n_star * i] * y[i];
    }
  }
  // the slope of the least-squares line of y_hat on projected
  const double mean_x = std::accumulate(projected.begin(), projected.end(), 0.0) / static_cast<double>(n_star);
  const double mean_y = std::accumulate(y_hat.begin(), y_hat.end(), 0.0) / static_cast<double>(n_star);
  double sxy = 0, sxx = 0;
  for (std::size_t s = 0; s < n_star; s++) {
    sxy += (projected[s] - mean_x) * (y_hat[s] - mean_y);
    sxx += (projected[s] - mean_x) * (projected[s] - mean_x);
  }
  const double slope = sxx > 0 ? sxy / sxx : NaN;
  for (std::size_t k = 0; k < n_star * n; k++) {
    weights[k] *= slope;
  }
}

NodeTable BartModel::node_table(const Table* training, int sample) const {
  const Data& m = *data_;
  require(sample >= 0 && sample < m.spec_.num_samples, "there is no such sample");
  const std::vector<double> x = training == nullptr ? std::vector<double>() : m.encode_training(*training);
  const bool classification = m.scale_.classification, built_here = m.num_iterations_ > 0;
  // as R's extract_raw_node_data(): sigma^2 of the iteration before the sample's and the prior variance of a leaf value, which a loaded model
  // does not know; nor is there one for a quantile model, whose records have latent weights that are not kept
  const Settings& s = m.spec_.settings;
  const double sigsq = sigsq_before_kept_sample(classification, built_here && !classification && std::isnan(m.quantile_) ? m.sigsq_record_.data() : nullptr, m.spec_.num_samples,
                                                m.spec_.num_chains, s.num_burn_in, s.thin, sample, m.scale_.y_max - m.scale_.y_min);
  const double sigsq_mu = built_here ? leaf_prior_variance(classification, s.k, s.num_trees) : NaN;
  const std::vector<std::vector<NodeDescription>> trees =
      describe_sample(m.view(), sample, training == nullptr ? nullptr : x.data(), training == nullptr ? 0 : training->num_rows,
                      m.forest_.leaf_y_avg.empty() ? nullptr : m.forest_.leaf_y_avg.data(), sigsq, sigsq_mu);
  NodeTable out;
  for (std::size_t t = 0; t < trees.size(); t++) {
    for (std::size_t i = 0; i < trees[t].size(); i++) {
      const NodeDescription& d = trees[t][i];
      out.tree.push_back(static_cast<double>(t));
      out.node.push_back(static_cast<double>(i));
      out.depth.push_back(d.depth);
      out.is_leaf.push_back(d.is_leaf ? 1 : 0);
      out.left.push_back(d.is_leaf ? NaN : d.left);
      out.split_feature.push_back(d.is_leaf ? NaN : d.split_attribute);
      out.split_value.push_back(d.is_leaf ? NaN : d.value);
      out.missing_right.push_back(d.missing_right ? 1 : 0);
      out.leaf_value.push_back(d.is_leaf ? d.value : NaN);
      out.num_records.push_back(d.num_records < 0 ? NaN : d.num_records);
      out.y_avg.push_back(d.y_avg);
      out.posterior_mean.push_back(d.posterior_mean);
      out.posterior_variance.push_back(d.posterior_variance);
    }
  }
  return out;
}

double BartModel::y_min() const { return data_->scale_.y_min; }
double BartModel::y_max() const { return data_->scale_.y_max; }
int BartModel::num_iterations() const { return data_->num_iterations_; }
int BartModel::num_chains() const { return data_->spec_.num_chains; }
int BartModel::num_burn_in() const { return data_->num_iterations_ == 0 ? 0 : data_->spec_.settings.num_burn_in; }
int BartModel::thin() const { return data_->spec_.settings.thin; }

void BartModel::sigsq_record(double* sigsqs) const {
  require(data_->num_iterations_ > 0, "a loaded model has no record of the sampler");
  require(!data_->scale_.classification, "a classification model has no sigma^2");
  std::copy(data_->sigsq_record_.begin(), data_->sigsq_record_.end(), sigsqs);
}

void BartModel::acceptance_record(double* shares) const {
  const Data& m = *data_;
  require(m.num_iterations_ > 0, "a loaded model has no record of the sampler");
  const std::size_t rows = static_cast<std::size_t>(m.num_iterations_) + 1;
  const int trees = m.spec_.settings.num_trees;
  for (int c = 0; c < m.spec_.num_chains; c++) {
    for (std::size_t t = 0; t < rows; t++) {
      int accepted = 0;
      for (int k = 0; k < trees; k++) {
        accepted += m.mh_record_[t + rows * (k + static_cast<std::size_t>(trees) * c)] % 2;
      }
      shares[t + rows * c] = static_cast<double>(accepted) / trees;
    }
  }
}

void BartModel::split_counts(int* counts) const { count_splits(data_->view(), false, counts); }

void BartModel::inclusion_counts(bool count_trees, int* counts) const {
  require(counts != nullptr, "there is nowhere to put the result");
  count_splits(data_->view(), count_trees, counts);
}

std::vector<double> BartModel::inclusion_shares(bool count_trees) const {
  const std::size_t G = static_cast<std::size_t>(num_samples()), p = features().size();
  std::vector<int> counts(G * p);
  count_splits(data_->view(), count_trees, counts.data());
  std::vector<double> share(p, 0.0);
  double total = 0;
  for (std::size_t j = 0; j < p; j++) {
    for (std::size_t g = 0; g < G; g++) {
      share[j] += counts[j * G + g];
    }
    total += share[j];
  }
  for (double& v : share) {
    v /= total;
  }
  return share;
}

const std::vector<double>& BartModel::split_probabilities() const { return data_->split_probs_; }
const std::vector<double>& BartModel::split_concentrations() const { return data_->concentrations_; }

std::string BartModel::new_data_warning(const Table& data) const {
  return internal::ignored_features_warning(data, data_->columns_, data_->features_, data_->missing_indicators_);
}

void BartModel::interaction_counts(int* counts) const {
  std::fill_n(counts, data_->features_.size() * data_->features_.size(), 0);
  count_interactions(data_->view(), counts);
}

Convergence BartModel::convergence() const {
  std::vector<double> draws = data_->kept_sigsqs_;
  if (data_->scale_.classification) {
    const ForestView f = data_->view();
    draws.assign(data_->spec_.num_samples, 0.0);
    for (int k = 0; k < f.num_total_trees(); k++) {
      draws[k / f.num_trees] += (f.tree_start[k + 1] - f.tree_start[k] + 1) / 2;
    }
  }
  // the chains that have their full share of the draws
  const int per_chain = std::min(data_->spec_.samples_per_chain(), data_->spec_.num_samples);
  return bart::convergence(draws.data(), per_chain, std::max(1, data_->spec_.num_samples / per_chain));
}

namespace {

// R's round(x, digits) (to the nearest, as R computes it for the numbers summary() prints)
double r_round(double x, int digits) {
  if (!std::isfinite(x)) {
    return x;
  }
  const double scale = std::pow(10.0, digits);
  return std::nearbyint(x * scale) / scale;
}

// a number as R's as.character() (paste()) writes it: 15 significant digits, no trailing zeros
std::string r_text(double x) {
  if (std::isnan(x)) {
    return "NaN";
  }
  if (std::isinf(x)) {
    return x > 0 ? "Inf" : "-Inf";
  }
  char buffer[64];
  std::snprintf(buffer, sizeof buffer, "%.15g", x == 0 ? 0.0 : x);
  return buffer;
}

// a number as R's cat() writes it: 7 significant digits
std::string r_cat(double x) {
  if (std::isnan(x)) {
    return "NaN";
  }
  char buffer[64];
  std::snprintf(buffer, sizeof buffer, "%.7g", x == 0 ? 0.0 : x);
  return buffer;
}

std::string fixed(double x, int digits) {
  char buffer[64];
  std::snprintf(buffer, sizeof buffer, "%.*f", digits, x);
  return buffer;
}

// R's format(signif(x, digits), scientific = FALSE): these significant digits without zeros at the end, never with an exponent
std::string signif_fixed(double x, int digits) {
  char buffer[400];
  std::snprintf(buffer, sizeof buffer, "%.*e", digits - 1, std::strtod(internal::r_signif(x, digits).c_str(), nullptr));
  const int exponent = std::atoi(std::strchr(buffer, 'e') + 1);
  std::snprintf(buffer, sizeof buffer, "%.*f", std::max(0, digits - 1 - exponent), std::strtod(buffer, nullptr));
  std::string out = buffer;
  if (out.find('.') != std::string::npos) {
    out.erase(out.find_last_not_of('0') + 1);
    if (out.back() == '.') {
      out.pop_back();
    }
  }
  return out;
}

// The regularized incomplete beta function I_x(a, b), by the continued fraction of Lentz's method. This is an altered version of incbeta() of Lewis Van
// Winkle (https://github.com/codeplea/incbeta): the order of the arguments, the tolerances, the number of steps and the values at the ends differ. The
// notice of the original:
//
// zlib License
//
// Regularized Incomplete Beta Function
//
// Copyright (c) 2016, 2017 Lewis Van Winkle
// http://CodePlea.com
//
// This software is provided 'as-is', without any express or implied
// warranty. In no event will the authors be held liable for any damages
// arising from the use of this software.
//
// Permission is granted to anyone to use this software for any purpose,
// including commercial applications, and to alter it and redistribute it
// freely, subject to the following restrictions:
//
// 1. The origin of this software must not be misrepresented; you must not
//    claim that you wrote the original software. If you use this software
//    in a product, an acknowledgement in the product documentation would be
//    appreciated but is not required.
// 2. Altered source versions must be plainly marked as such, and must not be
//    misrepresented as being the original software.
// 3. This notice may not be removed or altered from any source distribution.
double incomplete_beta(double x, double a, double b) {
  if (x <= 0) {
    return 0;
  }
  if (x >= 1) {
    return 1;
  }
  if (x > (a + 1) / (a + b + 2)) {
    return 1 - incomplete_beta(1 - x, b, a);
  }
  const double front = std::exp(std::lgamma(a + b) - std::lgamma(a) - std::lgamma(b) + a * std::log(x) + b * std::log1p(-x)) / a;
  const double tiny = 1e-300;
  double f = 1, c = 1, d = 0;
  for (int i = 0; i <= 400; i++) {
    const int m = i / 2;
    double numerator;
    if (i == 0) {
      numerator = 1;
    } else if (i % 2 == 0) {
      numerator = m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m));
    } else {
      numerator = -((a + m) * (a + b + m) * x) / ((a + 2 * m) * (a + 2 * m + 1));
    }
    d = 1 + numerator * d;
    d = std::fabs(d) < tiny ? tiny : d;
    d = 1 / d;
    c = 1 + numerator / c;
    c = std::fabs(c) < tiny ? tiny : c;
    const double cd = c * d;
    f *= cd;
    if (std::fabs(1 - cd) < 1e-15) {
      break;
    }
  }
  return front * (f - 1);
}

// R's t.test(x) of the mean being 0, two-sided
struct TTest {
  double t = NaN, p_value = NaN;
};
TTest t_test(const std::vector<double>& x) {
  const int n = static_cast<int>(x.size());
  if (n < 2) {
    return {};
  }
  const double mean = reduce_matrix(x.data(), n, 1, false, true, false)[0];
  double ss = 0;
  for (double v : x) {
    ss += (v - mean) * (v - mean);
  }
  const double se = std::sqrt(ss / (n - 1) / n);
  if (!(se > 0)) {
    return {};
  }
  const double t = mean / se, df = n - 1;
  return {t, incomplete_beta(df / (df + t * t), df / 2, 0.5)};
}

// The residuals that the Shapiro-Wilk test takes (R's normality_sample()): all, or 5000 evenly spaced in their order
std::vector<double> normality_sample(const std::vector<double>& residuals) {
  if (residuals.size() <= 5000) {
    return residuals;
  }
  std::vector<double> every;
  for (int i = 0; i < 5000; i++) {
    every.push_back(residuals[static_cast<std::size_t>(static_cast<double>(i) * residuals.size() / 5000)]);
  }
  return every;
}

// NaN if there are too few residuals, or they are all the same
plot::ShapiroWilk shapiro_wilk_of(const std::vector<double>& residuals) {
  try {
    return plot::shapiro_wilk(normality_sample(residuals));
  } catch (const std::exception&) {
    return {};
  }
}

// R's quantile(x, prob), type 7
double quantile7(std::vector<double> x, double prob) {
  std::sort(x.begin(), x.end());
  const double h = (x.size() - 1) * prob;
  const std::size_t lo = static_cast<std::size_t>(std::floor(h));
  const std::size_t hi = std::min(lo + 1, x.size() - 1);
  return x[lo] + (h - lo) * (x[hi] - x[lo]);
}

// print() of R's confusion matrix: row names on the left, every column right-aligned with the decimals its numbers need (at most 3)
std::string confusion_text(const std::vector<std::string>& rows, const std::vector<std::string>& columns, const double (&m)[3][3]) {
  std::size_t row_width = 0;
  for (const std::string& r : rows) {
    row_width = std::max(row_width, r.size());
  }
  std::vector<std::vector<std::string>> cells(3, std::vector<std::string>(3));
  std::vector<std::size_t> widths(3);
  for (int j = 0; j < 3; j++) {
    int decimals = 0;
    for (int i = 0; i < 3; i++) {
      for (int d = decimals; d <= 3 && std::isfinite(m[i][j]) && r_round(m[i][j], d) != m[i][j]; d++) {
        decimals = std::min(d + 1, 3);
      }
    }
    widths[j] = columns[j].size();
    for (int i = 0; i < 3; i++) {
      cells[i][j] = std::isfinite(m[i][j]) ? fixed(m[i][j], decimals) : r_text(m[i][j]);
      widths[j] = std::max(widths[j], cells[i][j].size());
    }
  }
  std::string out(row_width, ' ');
  for (int j = 0; j < 3; j++) {
    out += " " + std::string(widths[j] - columns[j].size(), ' ') + columns[j];
  }
  out += "\n";
  for (int i = 0; i < 3; i++) {
    out += rows[i] + std::string(row_width - rows[i].size(), ' ');
    for (int j = 0; j < 3; j++) {
      out += " " + std::string(widths[j] - cells[i][j].size(), ' ') + cells[i][j];
    }
    out += "\n";
  }
  return out;
}

}  // namespace

int BartModel::num_rows() const { return data_->num_rows_; }

// As R's after_burn_in_by_chain(): rows num_burn_in + thin - 1, num_burn_in + 2 thin - 1, ... of the record (row 0: the start)
std::vector<double> BartModel::Data::kept_ks() const {
  if (ks_record_.empty()) {
    return {};
  }
  return internal::kept_of_record(ks_record_, num_iterations_, spec_.num_chains, spec_.settings.num_burn_in, spec_.settings.thin, spec_.samples_per_chain());
}

std::vector<double> BartModel::Data::residuals() const {
  std::vector<double> out(y_.size());
  for (std::size_t i = 0; i < y_.size(); i++) {
    out[i] = y_[i] - in_sample_[i];
  }
  return out;
}

// What R's summary() prints of every kind of response: the version, the settings, the size of the data and the build
std::string BartModel::Data::summary_of_build(const std::string& version, const std::string& response) const {
  const Data& m = *this;
  const Settings& s = m.spec_.settings;
  const bool built_here = m.num_iterations_ > 0;
  std::string out = "bartMachine v" + version + " for " + response + "\n\n";
  if (m.use_missing_data_) {
    out += "Missing data feature ON\n";
  }
  if (s.dispersed_starts) {
    out += "Dispersed starting trees ON\n";
  }
  if (s.thin > 1) {
    out += "Thinning ON: 1 of every " + std::to_string(s.thin) + " sweeps after burn-in kept\n";
  }
  const std::vector<double> k = m.kept_ks();
  if (!k.empty()) {
    double sum = 0;
    for (double v : k) {
      sum += v;
    }
    out += "k sampled: posterior mean " + fixed(sum / k.size(), 2) + ", 95% interval " + fixed(quantile7(k, 0.025), 2) + " to " +
           fixed(quantile7(k, 0.975), 2) + "\n";
  }
  if (s.num_cuts > 0) {
    out += "Split point grid ON: " + std::to_string(s.num_cuts) + " evenly spaced cuts per predictor\n";
  }
  const std::string n_text = built_here ? std::to_string(m.num_rows_) : "unknown (loaded from a model file)";
  const std::string p_text = std::to_string(m.features_.size());
  if (!s.interaction_groups.empty()) {
    out += "number of specified covariate interactivity constraints = " + std::to_string(s.interaction_groups.size()) +
           ".\ntraining data size: n = " + n_text + " and p = " + p_text + "\n";
  } else {
    out += "training data size: n = " + n_text + " and p = " + p_text + " \n";
  }
  // the build (a loaded model knows neither its build time, nor its threads, nor its burn-in)
  std::vector<std::string> parts;
  if (built_here) {
    const int threads = threads_in_use(m.num_threads_);
    std::string cores = std::to_string(threads) + (threads == 1 ? " core," : " cores,");
    if (!m.chains_follow_threads_ || threads != m.num_threads_) {
      cores += " " + std::to_string(m.spec_.num_chains) + (m.spec_.num_chains == 1 ? " chain," : " chains,");
    }
    parts.push_back(cores);
  } else {
    // R's model of a model file has chains_follow_cores = FALSE
    parts.push_back(std::to_string(m.spec_.num_chains) + (m.spec_.num_chains == 1 ? " chain," : " chains,"));
  }
  parts.push_back(std::to_string(s.num_trees) + " trees,");
  if (built_here) {
    parts.push_back(std::to_string(s.num_burn_in) + " burn-in and");
  }
  parts.push_back(std::to_string(m.spec_.num_samples) + " post. samples");
  std::string sample_text;
  for (const std::string& part : parts) {
    sample_text += (sample_text.empty() ? "" : " ") + part;
  }
  if (!std::isfinite(m.build_seconds_)) {
    out += "built on " + sample_text + " \n";
  } else if (m.build_seconds_ > 60) {
    out += "built in " + r_text(r_round(m.build_seconds_ / 60, 2)) + " mins on " + sample_text + " \n";
  } else {
    out += "built in " + r_text(r_round(m.build_seconds_, 1)) + " secs on " + sample_text + " \n";
  }
  return out;
}

// The line about the noise of a heteroskedastic model, as R's noise_summary_line()
static std::string noise_line(const VaryingNoise& noise) {
  const NoiseRange& sd = noise.sd;
  const std::string of = noise.of_log ? "noise sd s(x) of log(y)" : "noise sd s(x)";
  return sd.num_rows == 0 ? of + ": NA (a loaded model has no training data; bart_machine_get_sd_posterior() gives it at any rows)"
                          : of + " over " + std::to_string(sd.num_rows) + " training rows: from " + internal::r_signif(sd.min, 3) + " to " +
                                internal::r_signif(sd.max, 3) + ", median " + internal::r_signif(sd.median, 3);
}

std::string BartModel::summary(const std::string& version, const std::vector<std::string>& labels, double prob_rule) const {
  return summary_with_f(version, labels, prob_rule, ModelAssembly::draws_of_trees(*this, ModelAssembly::num_threads(*this)));
}

std::string BartModel::summary_with_f(const std::string& version, const std::vector<std::string>& given_labels, double prob_rule, const DrawsAt& f_draws) const {
  const Data& m = *data_;
  const std::vector<std::string>& labels = given_labels.empty() ? labels_ : given_labels;
  const bool classification = m.scale_.classification;
  require(labels.empty() || labels.size() == 2, "a classification model has two labels, of the levels coded 1 and 0");
  require(std::isfinite(prob_rule) && prob_rule > 0 && prob_rule < 1, "prob_rule must be between 0 and 1");
  const bool built_here = m.num_iterations_ > 0;
  std::string out = m.summary_of_build(version, classification ? "classification" : "regression");
  // the convergence line, as R's convergence_summary_line()
  const ModelAssembly::ChainsOfF f = ModelAssembly::chains_of_f(*this, f_draws);
  const std::string convergence_line =
      std::isnan(f.rhat) ? "split R-hat for f(x): NA (" + f.reason + ")"
                         : "split R-hat for f(x), largest of " + std::to_string(f.num_rows) + " training rows: " + fixed(f.rhat, 3) + " (" +
                               std::to_string(f.num_chains) + (f.num_chains == 1 ? " chain, halves only" : " chains") + ")" +
                               (f.rhat <= 1.01 ? ""
                                : m.censored_  ? "  > 1.01, common for BART: see bart_machine_convergence_diagnostics()"
                                               : "  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error");
  // and the one below it, as R's sampling_error_line()
  const std::string sampling_error_line =
      "sampling error of the mean prediction: " +
      (std::isnan(f.sampling_error) ? "NA (" + f.sampling_error_reason + ")"
                                    : signif_fixed(f.sampling_error, 2) + " of the variance of y (" + std::to_string(f.num_chains) + " chains)");
  const std::string no_in_sample = built_here ? "\nno in-sample information available (use option run_in_sample = TRUE next time)\n"
                                              : "\nno in-sample information available (a model file does not keep it)\n";
  const int n = static_cast<int>(m.y_.size());
  if (!classification) {
    if (std::isfinite(m.sig_sq_est_)) {
      out += "\nsigsq est for y beforehand: " + r_text(r_round(m.sig_sq_est_, 3)) + " \n";
    }
    const double sigsq = reduce_matrix(m.kept_sigsqs_.data(), static_cast<int>(m.kept_sigsqs_.size()), 1, false, true, false)[0];
    if (m.varying_noise_) {
      out += noise_line(*m.varying_noise_) + " \n";
    } else if (std::isnan(m.mean_num_clusters_)) {
      out += "avg sigsq estimate after burn-in: " + r_text(r_round(sigsq, 5)) + " \n";
    } else {
      out += "nonparametric errors: avg variance after burn-in: " + r_text(r_round(sigsq, 5)) + " with avg number of clusters: " +
             r_text(r_round(m.mean_num_clusters_, 1)) + " \n";
    }
    out += convergence_line + " \n" + sampling_error_line + " \n";
    if (n > 0 && !std::isnan(m.quantile_)) {
      const QuantileFitErrors e = quantile_fit_errors(m.y_.data(), m.in_sample_.data(), n, m.quantile_);
      out += "\nin-sample statistics:\n check loss = " + internal::r_signif(e.check_loss, 4) + " \n Pseudo-R1 = " + r_cat(r_round(e.pseudo_r1, 4)) +
             " \n share of y at most their fitted value = " + r_cat(r_round(e.share_below, 4)) + " \n";
    } else if (n > 0) {
      const RegressionErrors e = regression_errors(m.y_.data(), m.in_sample_.data(), n);
      out += "\nin-sample statistics:\n L1 = " + r_text(r_round(e.l1, 2)) + " \n L2 = " + r_text(r_round(e.l2, 2)) + " \n rmse = " +
             r_text(r_round(e.rmse, 2)) + " \n Pseudo-Rsq = " + r_cat(r_round(e.pseudo_rsq, 4));
      // R tests 5000 of more residuals, evenly spaced, as plot_check_assumptions()
      const std::vector<double> residuals = m.residuals();
      out += !std::isnan(m.mean_num_clusters_) ? "\n"
                                               : "\np-val for shapiro-wilk test of normality of residuals: " + r_cat(r_round(shapiro_wilk_of(residuals).p_value, 5)) + " \n";
      out += "p-val for zero-mean noise: " + r_cat(r_round(t_test(residuals).p_value, 5)) + " \n";
    } else {
      out += no_in_sample;
    }
  } else {
    out += "\n" + convergence_line + "\n" + sampling_error_line + "\n";
    if (n > 0) {
      const ClassificationErrors e = classification_errors(m.y_.data(), m.in_sample_.data(), n, prob_rule);
      const std::string first = labels.empty() ? "1" : labels[0], second = labels.empty() ? "0" : labels[1];
      double t[3][3] = {};
      for (int i = 0; i < 2; i++) {
        for (int j = 0; j < 2; j++) {
          t[i][j] = e.counts[i][j];
        }
      }
      const double col0 = t[0][0] + t[1][0], col1 = t[0][1] + t[1][1], row0 = t[0][0] + t[0][1], row1 = t[1][0] + t[1][1];
      t[2][0] = r_round(t[1][0] / col0, 3);
      t[2][1] = r_round(t[0][1] / col1, 3);
      t[0][2] = r_round(t[0][1] / row0, 3);
      t[1][2] = r_round(t[1][0] / row1, 3);
      t[2][2] = r_round((t[0][1] + t[1][0]) / n, 3);
      out += "\nconfusion matrix:\n\n" +
             confusion_text({"actual " + first, "actual " + second, "use errors"}, {"predicted " + first, "predicted " + second, "model errors"}, t);
    } else {
      out += no_in_sample;
    }
  }
  out += internal::held_out_hint(true) + "\n";
  return out;
}

namespace internal {

KeptLayout kept_layout(int num_samples, int num_chains) {
  KeptLayout out;
  out.share = (num_samples + num_chains - 1) / num_chains;
  int m = out.share;
  std::vector<int> lengths(num_chains);
  for (int c = 0; c < num_chains; c++) {
    lengths[c] = std::max(0, std::min(m, num_samples - c * m));
    if (lengths[c] > 0) {
      out.chains.push_back(c);
    }
  }
  const int last = out.chains.back();
  if (lengths[last] < m && out.chains.size() > 1) {
    if (2 * lengths[last] >= m) {
      m = lengths[last];  // every chain cut to the last chain's length
    } else {
      out.chains.pop_back();  // the short last chain left out
    }
  }
  std::vector<int> kept;
  for (int c : out.chains) {
    if (lengths[c] >= m) {
      kept.push_back(c);
    }
  }
  out.chains = kept;
  out.length = m;
  return out;
}

// the pooled draws of the kept samples as a length x chains matrix following the layout (R's kept_draws_to_chains())
std::vector<double> to_chains(const std::vector<double>& pooled, const KeptLayout& layout) {
  std::vector<double> out;
  for (int c : layout.chains) {
    for (int j = 0; j < layout.length; j++) {
      out.push_back(pooled[static_cast<std::size_t>(c) * layout.share + j]);
    }
  }
  return out;
}

}  // namespace internal

namespace {

const NamedArray& named(const Results& results, const std::string& name) {
  for (const NamedArray& a : results) {
    if (a.name == name) {
      return a;
    }
  }
  throw std::invalid_argument("the diagnostics have no \"" + name + "\"");
}

// R's fmt_num(): "NA" or the number with so many decimals
std::string fmt_num(double v, int digits) { return std::isnan(v) ? "NA" : std::isinf(v) ? (v > 0 ? "Inf" : "-Inf") : fixed(v, digits); }

// R's median(), min() and max() of the numbers that are not NA (none: NaN)
std::vector<double> not_na(const std::vector<double>& x) {
  std::vector<double> out;
  for (double v : x) {
    if (!std::isnan(v)) {
      out.push_back(v);
    }
  }
  return out;
}
double median_of(std::vector<double> x) {
  x = not_na(x);
  if (x.empty()) {
    return NaN;
  }
  std::sort(x.begin(), x.end());
  const std::size_t h = x.size() / 2;
  return x.size() % 2 == 1 ? x[h] : (x[h - 1] + x[h]) / 2;
}
double max_of(const std::vector<double>& x) {
  const std::vector<double> y = not_na(x);
  return y.empty() ? -INF : *std::max_element(y.begin(), y.end());
}
double min_of(const std::vector<double>& x) {
  const std::vector<double> y = not_na(x);
  return y.empty() ? INF : *std::min_element(y.begin(), y.end());
}

}  // namespace

namespace internal {

void check_convergence_options(const ConvergenceOptions& o) {
  require(o.num_rows >= 0, "num_rows must not be negative");
  require(std::isfinite(o.rhat_threshold) && o.rhat_threshold >= 1, "rhat_threshold must be at least 1");
  require(o.geweke_frac1 > 0 && o.geweke_frac1 <= 1 && o.geweke_frac2 > 0 && o.geweke_frac2 <= 1, "geweke_frac1 and geweke_frac2 must be positive");
  require(o.geweke_frac1 + o.geweke_frac2 <= 1, "geweke_frac1 + geweke_frac2 must not exceed 1 (the first and last segments would overlap)");
  require(std::isfinite(o.geweke_z_threshold) && o.geweke_z_threshold >= 0, "geweke_z_threshold must not be negative");
}

std::vector<int> convergence_rows(const ConvergenceOptions& o, const Table* training, int rows_of_model) {
  std::vector<int> rows = o.rows;
  const int n = training == nullptr ? 0 : training->num_rows;
  if (rows.empty() && o.num_rows > 0) {
    require(training != nullptr, "the check of f(x) at training rows needs the training data (use num_rows = 0 to leave it out)");
    const int k = std::min(o.num_rows, n);
    for (int i = 0; i < k; i++) {
      // R's seq(1, n, length.out = k): from, from + i (to - from) / (k - 1), ..., to
      const double at = i == 0 ? 1.0 : i == k - 1 ? static_cast<double>(n) : 1.0 + i * (static_cast<double>(n - 1) / (k - 1));
      const int r = static_cast<int>(std::nearbyint(at));
      if (std::find(rows.begin(), rows.end(), r) == rows.end()) {
        rows.push_back(r);
      }
    }
  } else if (!rows.empty()) {
    require(training != nullptr, "the check of f(x) at training rows needs the training data");
    for (int r : rows) {
      require(r >= 1 && r <= n, "the rows must be between 1 and the number of rows of the training data");
    }
  }
  require(rows.empty() || rows_of_model == 0 || n == rows_of_model, "the training data must have the rows of the data the model was fitted to");
  return rows;
}

RowsOfTable::RowsOfTable(const Table& from, const std::vector<int>& rows) : numbers_(from.columns.size()), codes_(from.columns.size()) {
  table_.num_rows = static_cast<int>(rows.size());
  for (std::size_t j = 0; j < from.columns.size(); j++) {
    const Column& column = from.columns[j];
    Column c;
    c.name = column.name;
    c.levels = column.levels;
    for (int r : rows) {
      if (column.numbers != nullptr) {
        numbers_[j].push_back(column.numbers[r - 1]);
      }
      if (column.codes != nullptr) {
        codes_[j].push_back(column.codes[r - 1]);
      }
    }
    c.numbers = column.numbers == nullptr ? nullptr : numbers_[j].data();
    c.codes = column.codes == nullptr ? nullptr : codes_[j].data();
    table_.columns.push_back(std::move(c));
  }
}

Results diagnose(const std::vector<Quantity>& quantities, const KeptLayout& layout, const std::vector<int>& rows, const ConvergenceSetup& setup,
                 const ConvergenceOptions& o) {
  const int num_chains = setup.num_chains;
  // the diagnostics of each
  const std::size_t q = quantities.size();
  std::vector<double> code(q), row(q), rhat(q), ess_bulk(q), ess_tail(q), flag(q), z_max(q), z_flag(q);
  std::vector<double> z(q * num_chains, NaN);
  for (std::size_t i = 0; i < q; i++) {
    const Quantity& a = quantities[i];
    const int used = static_cast<int>(a.chains.size());
    const Convergence c = bart::convergence(a.draws.data(), a.length, used);
    code[i] = a.code;
    row[i] = a.row;
    rhat[i] = c.rhat;
    ess_bulk[i] = c.ess_bulk;
    ess_tail[i] = c.ess_tail;
    flag[i] = !std::isnan(c.rhat) && c.rhat > o.rhat_threshold;
    double largest = NaN;
    for (int k = 0; k < used; k++) {
      const double zk = geweke_z(a.draws.data() + static_cast<std::size_t>(k) * a.length, a.length, o.geweke_frac1, o.geweke_frac2);
      z[i + q * a.chains[k]] = zk;
      if (!std::isnan(zk) && (std::isnan(largest) || std::fabs(zk) > largest)) {
        largest = std::fabs(zk);
      }
    }
    z_max[i] = largest;
    z_flag[i] = !std::isnan(largest) && largest > o.geweke_z_threshold;
  }
  const double max_rhat = not_na(rhat).empty() ? NaN : max_of(rhat);
  const double converged = std::isnan(max_rhat) ? NaN : std::none_of(flag.begin(), flag.end(), [](double f) { return f != 0; }) ? 1.0 : 0.0;
  std::vector<double> chains_f, rows_used(rows.begin(), rows.end());
  for (int c : layout.chains) {
    chains_f.push_back(c + 1);
  }
  const int Q = static_cast<int>(q);
  const auto vec = [](const std::string& name, std::vector<double> v) { return NamedArray{name, v, {static_cast<int>(v.size())}}; };
  const auto one = [](const std::string& name, double v) { return NamedArray{name, {v}, {1}}; };
  return {vec("quantity", code),
          vec("row", row),
          vec("rhat", rhat),
          vec("ess_bulk", ess_bulk),
          vec("ess_tail", ess_tail),
          vec("flag", flag),
          vec("geweke_z_max", z_max),
          vec("geweke_flag", z_flag),
          NamedArray{"geweke_z", z, {Q, num_chains}},
          one("max_rhat", max_rhat),
          one("converged", converged),
          one("num_chains", num_chains),
          one("draws_per_chain", setup.draws_per_chain),
          one("thin", setup.thin),
          one("draws_per_chain_f", layout.length),
          vec("chains_f", chains_f),
          vec("rows", rows_used),
          one("rhat_threshold", o.rhat_threshold),
          vec("geweke_frac", {o.geweke_frac1, o.geweke_frac2}),
          one("geweke_z_threshold", o.geweke_z_threshold),
          one("dispersed_starts", setup.dispersed_starts ? 1 : 0),
          one("classification", setup.classification ? 1 : 0)};
}

std::string diagnostics_text(const Results& r, int max_rows_shown, const std::function<std::string(std::size_t)>& leaves_name, bool multiclass) {
  require(max_rows_shown >= 0, "max_rows_shown must not be negative");
  const auto get = [&](const std::string& name) { return named(r, name).values; };
  const auto get1 = [&](const std::string& name) {
    const std::vector<double>& v = named(r, name).values;
    require(v.size() == 1, "the diagnostics' \"" + name + "\" must be one number");
    return v[0];
  };
  const std::vector<double> code = get("quantity"), row = get("row"), rhat = get("rhat"), ess_bulk = get("ess_bulk"), ess_tail = get("ess_tail"),
                            flag = get("flag"), z_max = get("geweke_z_max"), z_flag = get("geweke_flag"), frac = get("geweke_frac"),
                            chains_f = get("chains_f");
  const std::size_t q = code.size();
  require(row.size() == q && rhat.size() == q && ess_bulk.size() == q && ess_tail.size() == q && flag.size() == q && z_max.size() == q &&
              z_flag.size() == q && frac.size() == 2,
          "the diagnostics' arrays have different lengths");
  const int num_chains = static_cast<int>(get1("num_chains")), thin = static_cast<int>(get1("thin"));
  const bool dispersed = get1("dispersed_starts") != 0, classification = get1("classification") != 0;
  // only the diagnostics of an ExtendedModel say so
  const auto says = [&r](const char* name) {
    return std::any_of(r.begin(), r.end(), [&](const NamedArray& a) { return a.name == name && a.values.size() == 1 && a.values[0] != 0; });
  };
  const bool log_response = says("log_response"), heteroskedastic = says("heteroskedastic");
  const double max_rhat = get1("max_rhat"), converged = get1("converged");
  const std::string thr = r_text(get1("rhat_threshold")), gthr = r_text(get1("geweke_z_threshold"));
  std::string out = "bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)\n";
  out += std::to_string(num_chains) + (num_chains == 1 ? " chain" : " chains") + " of " + r_cat(get1("draws_per_chain")) + " post burn-in draws each, " +
         (thin > 1 ? "thinned (1 of every " + std::to_string(thin) + " sweeps kept), " : "") +
         (dispersed ? "started from trees drawn from the prior\n" : "all started from stumps\n");
  if (num_chains == 1) {
    out += "Only one chain: R-hat compares the two halves of the chain only.\n";
  }
  for (const int c : {0, 1, 2, 5}) {
    for (std::size_t i = 0; i < q; i++) {
      if (static_cast<int>(code[i]) == c) {
        char line[512];
        std::snprintf(line, sizeof line, "  %-12s R-hat %7s  ESS bulk %7s  ESS tail %7s  Geweke max|z| %5s", (c == 0 ? "sigsq" : c == 1 ? "k" : c == 5 ? "tau_sq" : leaves_name(i)).c_str(), fmt_num(rhat[i], 3).c_str(),
                      fmt_num(ess_bulk[i], 0).c_str(), fmt_num(ess_tail[i], 0).c_str(), fmt_num(z_max[i], 2).c_str());
        out += line;
        out += flag[i] != 0 ? "  <-- R-hat > " + thr : "";
        out += z_flag[i] != 0 ? "  <-- Geweke |z| > " + gthr : "";
        out += heteroskedastic && c == 0 ? "  (a constant here: the noise of this model is s(x))" : "";
        out += "\n";
      }
    }
  }
  std::vector<std::size_t> f;
  for (std::size_t i = 0; i < q; i++) {
    if (!std::isnan(row[i])) {
      f.push_back(i);
    }
  }
  const auto of_f = [&](const std::vector<double>& x) {
    std::vector<double> out;
    for (std::size_t i : f) {
      out.push_back(x[i]);
    }
    return out;
  };
  if (!f.empty()) {
    const int nf = static_cast<int>(f.size()), used = static_cast<int>(chains_f.size());
    out += (multiclass ? "  probabilities at " + std::to_string(nf) + " (row, class) pairs (class probabilities; "
                       : "  f(x) at " + std::to_string(nf) + " training rows (" + (classification ? "latent (probit)" : log_response ? "log response" : "response") + " scale; ") +
           std::to_string(used) + " chain" + (used == 1 ? "" : "s") + " of " + r_cat(get1("draws_per_chain_f")) + " draws):\n";
    const std::vector<double> f_rhat = of_f(rhat), f_z = of_f(z_max);
    if (not_na(f_rhat).empty()) {
      out += "    not available (too few draws per chain)\n";
    } else {
      out += "    R-hat: median " + fmt_num(median_of(f_rhat), 3) + ", max " + fmt_num(max_of(f_rhat), 3) + ";  ESS bulk: min " +
             fmt_num(min_of(of_f(ess_bulk)), 0) + ";  ESS tail: min " + fmt_num(min_of(of_f(ess_tail)), 0) + "\n";
      std::vector<std::size_t> flagged;
      for (std::size_t i : f) {
        if (flag[i] != 0) {
          flagged.push_back(i);
        }
      }
      out += "    " + std::to_string(flagged.size()) + " of " + std::to_string(nf) + " rows with R-hat > " + thr;
      if (!flagged.empty()) {
        std::stable_sort(flagged.begin(), flagged.end(), [&](std::size_t a, std::size_t b) { return rhat[a] > rhat[b]; });
        out += ": ";
        for (std::size_t k = 0; k < flagged.size() && k < static_cast<std::size_t>(max_rows_shown); k++) {
          out += (k == 0 ? "" : ", ") + r_text(row[flagged[k]]) + " (" + fmt_num(rhat[flagged[k]], 3) + ")";
        }
        if (flagged.size() > static_cast<std::size_t>(max_rows_shown)) {
          out += ", ...";
        }
      }
      out += "\n";
      if (!not_na(f_z).empty()) {
        int num_z = 0;
        for (std::size_t i : f) {
          num_z += z_flag[i] != 0;
        }
        out += "    Geweke max|z|: median " + fmt_num(median_of(f_z), 2) + ", max " + fmt_num(max_of(f_z), 2) + ";  " + std::to_string(num_z) + " of " +
               std::to_string(nf) + " rows with |z| > " + gthr + "\n";
      }
    }
  }
  int num_z = 0;
  for (std::size_t i = 0; i < q; i++) {
    num_z += z_flag[i] != 0;
  }
  out += "Geweke z (within each chain, mean of the first " + r_text(100 * frac[0]) + "% vs the last " + r_text(100 * frac[1]) +
         "% of the draws): " + std::to_string(num_z) + " of " + std::to_string(q) + " quantities with max|z| > " + gthr +
         " (with many chains and quantities some flags occur by chance).\n";
  if (std::isnan(max_rhat)) {
    out += "R-hat not available: each chain needs at least 4 draws after burn-in.\n";
  } else if (converged != 0) {
    out += "No R-hat above " + thr + ".";
    if (!dispersed && num_chains > 1) {
      out += " The chains all started from the same state; use dispersed_starts = TRUE for a stronger check.";
    }
    out += "\n";
  } else {
    out += "WARNING: R-hat > " + thr + ": the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse";
    // neither summary() nor k_fold_cv() gives the held-out error of a model with a censored response
    const auto has = [&r](const char* name, double value) {
      return std::any_of(r.begin(), r.end(), [&](const NamedArray& a) { return a.name == name && a.values == std::vector<double>{value}; });
    };
    out += has("censored", 1) ? ".\n"
                              : std::string(":\n  compare settings by their held-out error (") + (has("k_fold_cv", 0) ? "" : "k_fold_cv() or ") +
                                    "test data), not by R-hat.\n";
  }
  return out;
}

}  // namespace internal

std::vector<internal::Quantity> internal::f_at_rows(const std::vector<double>& draws, bool probabilities, const std::vector<int>& rows,
                                                    const KeptLayout& layout) {
  const std::size_t nr = rows.size(), S = draws.size() / nr;
  std::vector<Quantity> out;
  for (std::size_t i = 0; i < nr; i++) {
    std::vector<double> pooled(S);
    for (std::size_t g = 0; g < S; g++) {
      pooled[g] = probabilities ? probit_scale(draws[i + nr * g]) : draws[i + nr * g];
    }
    out.push_back({3, static_cast<double>(rows[i]), to_chains(pooled, layout), layout.length, layout.chains});
  }
  return out;
}

Results BartModel::convergence_diagnostics(const Table* training, const ConvergenceOptions& o, int num_threads) const {
  return convergence_with_f(training, o, data_->scale_.classification, ModelAssembly::draws_of_trees(*this, num_threads));
}

Results BartModel::convergence_with_f(const Table* training, const ConvergenceOptions& o, bool probabilities, const DrawsAt& f_draws,
                                      const std::vector<double>& tau_sq) const {
  const Data& m = *data_;
  const Settings& s = m.spec_.settings;
  internal::check_convergence_options(o);
  const bool built_here = m.num_iterations_ > 0;
  const int num_chains = m.spec_.num_chains;
  const internal::KeptLayout layout = internal::kept_layout(m.spec_.num_samples, num_chains);

  const std::vector<int> rows = internal::convergence_rows(o, training, built_here ? m.num_rows_ : 0);  // of f(x), from 1

  // the quantities as draws x chains matrices, with the chains they are of
  std::vector<internal::Quantity> quantities;
  std::vector<int> all_chains(num_chains);
  std::iota(all_chains.begin(), all_chains.end(), 0);
  const int per_chain = m.spec_.samples_per_chain();
  const auto kept_of_record = [&](const auto& record) {
    return internal::kept_of_record(record, m.num_iterations_, num_chains, s.num_burn_in, s.thin, per_chain);
  };
  // an imported model's chains are cut as those of f(x)
  const bool by_record = built_here && !m.num_leaves_record_.empty();
  if (!m.scale_.classification) {
    if (by_record) {
      quantities.push_back({0, NaN, kept_of_record(m.sigsq_record_), per_chain, all_chains});
    } else {
      quantities.push_back({0, NaN, internal::to_chains(m.kept_sigsqs_, layout), layout.length, layout.chains});
    }
  }
  if (by_record && !m.ks_record_.empty()) {
    quantities.push_back({1, NaN, kept_of_record(m.ks_record_), per_chain, all_chains});
  }
  if (by_record) {
    quantities.push_back({2, NaN, kept_of_record(m.num_leaves_record_), per_chain, all_chains});
  } else {
    const ForestView f = m.view();
    std::vector<double> leaves(m.spec_.num_samples, 0.0);
    std::vector<double> nodes(m.spec_.num_samples, 0.0);
    for (int k = 0; k < f.num_total_trees(); k++) {
      nodes[k / f.num_trees] += f.tree_start[k + 1] - f.tree_start[k];
    }
    for (int g = 0; g < m.spec_.num_samples; g++) {
      leaves[g] = (nodes[g] + f.num_trees) / 2;  // a binary tree with k nodes has (k + 1) / 2 leaves
    }
    quantities.push_back({2, NaN, internal::to_chains(leaves, layout), layout.length, layout.chains});
  }
  const int draws_per_chain = static_cast<int>(quantities.back().length);
  if (!tau_sq.empty()) {
    quantities.push_back({5, NaN, internal::to_chains(tau_sq, layout), layout.length, layout.chains});
  }

  // f(x) at the rows: the posterior draws, on the probit scale for classification
  if (!rows.empty()) {
    const internal::RowsOfTable subset(*training, rows);
    for (internal::Quantity& f : internal::f_at_rows(f_draws(subset.table()), probabilities, rows, layout)) {
      quantities.push_back(std::move(f));
    }
  }

  internal::ConvergenceSetup setup;
  setup.num_chains = num_chains;
  setup.draws_per_chain = draws_per_chain;
  setup.thin = s.thin;
  setup.dispersed_starts = s.dispersed_starts;
  setup.classification = probabilities;
  Results out = internal::diagnose(quantities, layout, rows, setup, o);
  if (m.censored_) {
    out.push_back({"censored", {1}, {1}});
  }
  if (!m.k_fold_cv_) {
    out.push_back({"k_fold_cv", {0}, {1}});
  }
  if (m.varying_noise_) {
    out.push_back({"heteroskedastic", {1}, {1}});
  }
  return out;
}

std::string BartModel::convergence_text(const Results& r, int max_rows_shown) {
  return internal::diagnostics_text(r, max_rows_shown, [](std::size_t) { return std::string("num_leaves"); }, false);
}

std::vector<double> cross_validate(const Table& data, const double* y, const FitOptions& options, const Grid& grid, const std::vector<int>& fold,
                                   int num_folds, int num_threads, const ShareDone& progress, int num_variance_trees, std::vector<double>* ln_density,
                                   double variance_prior_sd, SummarizePosteriorVia via) {
  const Problem problem(data, y, options, num_threads);
  const int n = data.num_rows;
  require(num_folds >= 2 && num_folds <= n, "num_folds must be at least 2 and at most the number of rows");
  require(fold.empty() || static_cast<int>(fold.size()) == n, "there must be one fold per row");
  for (int f : fold) {
    require(f >= 1 && f <= num_folds, "fold must be 1, ..., num_folds");
  }
  require(grid.num_points >= 1, "the grid has no points");
  std::vector<GridPoint> points;
  for (int g = 0; g < grid.num_points; g++) {
    const auto of = [&](const auto& values, auto otherwise) {
      require(values.empty() || static_cast<int>(values.size()) == grid.num_points, "the parts of the grid have different lengths");
      return values.empty() ? otherwise : values[g];
    };
    Options o;
    o.k = of(grid.k, options.k);
    o.q = of(grid.q, options.q);
    o.nu = of(grid.nu, options.nu);
    o.alpha = of(grid.alpha, options.alpha);
    o.num_trees = of(grid.num_trees, options.num_trees);
    check(o);
    points.push_back({o.k, o.nu, options.classification ? 1 : sigsq_prior_quantile(o.nu, o.q), o.alpha, o.num_trees});
  }
  return bart::cross_validate(problem.spec, problem.data,
                              fold.empty() ? random_folds(n, num_folds, options.has_seed ? options.seed : fresh_seed()) : fold, num_folds, points,
                              num_threads, builds_done(progress, num_folds * grid.num_points), LEAST_SHARE,
                              {num_variance_trees, false, variance_prior_sd}, ln_density, summary_of(via));
}

PermutationTest permutation_test(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& columns,
                                 int num_permutations, int num_threads, const ShareDone& progress, int stop_after) {
  require(num_permutations >= 1, "there must be at least one permutation");
  require(stop_after >= 0, "stop_after must not be negative");
  const Problem problem(data, y, options, num_threads);
  std::vector<int> permuted;
  for (int c : columns) {
    require(c >= 0 && c < static_cast<int>(data.columns.size()), "there is no such column to permute");
    for (int j : columns_of(problem.matrix, c)) {
      permuted.push_back(j);
    }
  }
  const ModelResult model = build_model(problem.spec, problem.data.x, problem.data.y, true, num_threads, nullptr);
  PermutationTest out;
  out.fit = options.classification ? classification_errors(y, model.in_sample_mean.data(), data.num_rows, 0.5).misclassified
                                   : regression_errors(y, model.in_sample_mean.data(), data.num_rows).pseudo_rsq;
  out.permuted_fits = permuted_fit(problem.spec, problem.data, permuted, num_permutations, 0.5, num_threads, builds_done(progress, num_permutations),
                                   stop_after, out.fit);
  // ties count: misclassification errors take few values
  const auto at_least_as_good = std::count_if(out.permuted_fits.begin(), out.permuted_fits.end(),
                                              [&](double v) { return options.classification ? v <= out.fit : v >= out.fit; });
  // the model counts as one of the samples, so the p-value is never 0 (Phipson and Smyth 2010)
  out.p_value = static_cast<double>(at_least_as_good + 1) / (static_cast<double>(out.permuted_fits.size()) + 1);
  return out;
}

std::vector<double> ols_residuals_of(const Table& data, const double* y) {
  const EngineTable table(data);
  require(y != nullptr, "there is no response");
  const ModelMatrix matrix = model_matrix(table.columns, table.n, false, nullptr, 0);
  return ols_residuals(Columns(matrix.x.data(), table.n, static_cast<int>(matrix.names.size())), std::vector<double>(y, y + table.n), false);
}

PermutationTest linearity_test(const Table& data, const double* y, const FitOptions& options, int num_permutations, int num_threads,
                               const ShareDone& progress, int stop_after) {
  require(num_permutations >= 1, "there must be at least one permutation");
  require(stop_after >= 0, "stop_after must not be negative");
  require(!options.classification, "the linearity test is a regression");
  require(y != nullptr, "there is no response");
  const EngineTable table(data);
  const ModelMatrix matrix = model_matrix(table.columns, table.n, false, nullptr, 0);
  const Columns design(matrix.x.data(), table.n, static_cast<int>(matrix.names.size()));
  const std::vector<double> residuals = ols_residuals(design, std::vector<double>(y, y + table.n), false);
  require(std::none_of(residuals.begin(), residuals.end(), [](double v) { return std::isnan(v); }), "the linearity test needs data without missing values");
  const Problem problem(data, residuals.data(), options, num_threads);
  const ModelResult model = build_model(problem.spec, problem.data.x, problem.data.y, true, num_threads, nullptr);
  PermutationTest out;
  out.fit = regression_errors(residuals.data(), model.in_sample_mean.data(), data.num_rows).pseudo_rsq;
  out.permuted_fits = permuted_fit(problem.spec, problem.data, {}, num_permutations, 0.5, num_threads, builds_done(progress, num_permutations),
                                   stop_after, out.fit, &design);
  const auto at_least_as_good = std::count_if(out.permuted_fits.begin(), out.permuted_fits.end(), [&](double v) { return v >= out.fit; });
  out.p_value = static_cast<double>(at_least_as_good + 1) / (static_cast<double>(out.permuted_fits.size()) + 1);
  return out;
}

std::vector<double> model_matrix_of(const Table& data, const FitOptions& options) {
  const EngineTable table(data);
  return model_matrix(table.columns, table.n, options.use_missing_data && options.missing_indicators, nullptr, options.factor_orders).x;
}

std::vector<double> replicate_inclusion(const Table& data, const double* y, const FitOptions& options, int num_replicates, bool count_trees,
                                        int num_threads, const ShareDone& progress) {
  require(num_replicates >= 1, "there must be at least one model");
  const Problem problem(data, y, options, num_threads);
  return bart::replicate_inclusion(problem.spec, problem.data, num_replicates, count_trees, num_threads, builds_done(progress, num_replicates));
}

Interactions replicate_interactions(const Table& data, const double* y, const FitOptions& options, int num_replicates, int num_threads,
                                    const ShareDone& progress) {
  require(num_replicates >= 1, "there must be at least one model");
  const Problem problem(data, y, options, num_threads);
  const std::vector<int> counts = bart::replicate_interactions(problem.spec, problem.data, num_replicates, num_threads, builds_done(progress, num_replicates));
  InteractionSummary s = summarize_interactions(counts.data(), static_cast<int>(problem.matrix.names.size()), num_replicates);
  return {std::move(s.mean), std::move(s.sd)};
}

std::vector<double> rmse_by_num_trees(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& tree_counts,
                                      int num_replicates, bool in_sample, double holdout_share, int num_threads, const ShareDone& progress) {
  require(!options.classification, "the RMSE is for regression");
  require(!tree_counts.empty() && num_replicates >= 1 && (in_sample || (holdout_share > 0 && holdout_share < 1)),
          "there must be numbers of trees, a replicate, and a share held out between 0 and 1");
  for (int m : tree_counts) {
    require(m >= 1, "a model needs a tree");
  }
  const Problem problem(data, y, options, num_threads);
  return bart::rmse_by_num_trees(problem.spec, problem.data, tree_counts, num_replicates, in_sample, holdout_share, num_threads,
                                 builds_done(progress, num_replicates * static_cast<int>(tree_counts.size())));
}

std::vector<std::string> features_of(const Table& data, const FitOptions& options) {
  const EngineTable table(data);
  return model_matrix(table.columns, table.n, options.use_missing_data && options.missing_indicators, nullptr, options.factor_orders).names;
}

namespace {

// The choices of the three rules from the matrix of permuted_inclusion_proportions
SelectedVariables selected_from(std::vector<std::string> names, const std::vector<double>& shares, double alpha) {
  SelectedVariables out;
  out.features = std::move(names);
  const int p = static_cast<int>(out.features.size());
  const std::size_t rows = shares.size() / static_cast<std::size_t>(p);
  for (int j = 0; j < p; j++) {
    out.inclusion.push_back(shares[static_cast<std::size_t>(j) * rows]);
  }
  Selection selection = bart::select_variables(shares, p, alpha);
  std::move(std::begin(selection.chosen), std::end(selection.chosen), out.chosen);
  out.local_cutoff = selection.local_cutoff;
  out.global_max_cutoff = selection.global_max_cutoff;
  for (int j = 0; j < p; j++) {
    out.global_se_cutoff.push_back(selection.permuted_mean[j] + selection.global_se_constant * std::max(selection.permuted_se[j], selection.se_floor));
  }
  return out;
}

// The settings of the models that select variables (R's permutation_settings()), whatever the options say of them
ModelSpec selecting_spec(ModelSpec spec, int num_trees, int num_chains) {
  spec.settings.num_trees = num_trees;
  spec.num_chains = num_chains;
  spec.settings.num_burn_in = std::min(spec.settings.num_burn_in, 250);
  spec.settings.num_warm_start = std::min(spec.settings.num_warm_start, spec.settings.num_burn_in);
  spec.num_samples = std::max(spec.num_samples, 100);
  spec.settings.sparse = false;
  return spec;
}

// Their chains: as in R one for a regression and one per thread for a classification
int selecting_chains(const FitOptions& options, int num_threads) { return options.classification ? std::max(1, num_threads) : 1; }

}  // namespace

SelectedVariables select_variables(const Table& data, const double* y, const FitOptions& options, int num_replicates, int num_permutations,
                                   int num_trees, double alpha, int num_threads, const ShareDone& progress) {
  require(num_replicates >= 1 && num_permutations >= 2 && num_trees >= 1 && alpha > 0 && alpha < 1,
          "there must be a model to average, two permutations, a tree, and alpha between 0 and 1");
  Problem problem(data, y, options, num_threads);
  std::vector<std::string> names = problem.matrix.names;
  const ModelSpec spec = selecting_spec(problem.spec, num_trees, selecting_chains(options, num_threads));
  const std::vector<double> shares = permuted_inclusion_proportions(spec, problem.data, num_replicates, num_permutations, num_threads,
                                                                    builds_done(progress, num_replicates + num_permutations));
  return selected_from(std::move(names), shares, alpha);
}

std::vector<double> regression_error_values(const double* y, const double* prediction, int n) {
  require(n > 0 && y != nullptr && prediction != nullptr, "there are no rows");
  const RegressionErrors e = regression_errors(y, prediction, n);
  return {e.l1, e.l2, e.rmse, e.pseudo_rsq};
}

std::vector<double> classification_error_values(const double* y, const double* prob, int n, double prob_rule, int* counts) {
  require(n > 0 && y != nullptr && prob != nullptr && counts != nullptr, "there are no rows, or nowhere to put the counts");
  const ClassificationErrors e = classification_errors(y, prob, n, prob_rule);
  for (int a = 0; a < 2; a++) {
    for (int b = 0; b < 2; b++) {
      counts[2 * a + b] = e.counts[a][b];
    }
  }
  return {e.misclassified, e.brier, e.log_loss};
}

// ---------------------------------------------------------------------------------------------------------------------
// R's messages and warnings, cross-validation as in R, the search for hyperparameters

namespace internal {

std::string r_number(double x) { return r_text(x); }

std::string ignored_features_warning(const Table& data, const std::vector<TrainingColumn>& columns, const std::vector<std::string>& features,
                                     bool missing_indicators) {
  EngineTable table(data);
  // as in R, a missing value of a factor is missing in the indicators of every level of the training data
  for (const TrainingColumn& c : columns) {
    for (DataColumn& d : table.columns) {
      if (d.name == c.name && d.is_factor) {
        for (const std::string& level : c.levels) {
          if (std::find(d.levels.begin(), d.levels.end(), level) == d.levels.end()) {
            d.levels.push_back(level);
          }
        }
      }
    }
  }
  // a new level of a column of the training data that is listed but that no row has is not in the data
  for (std::size_t j = 0; j < table.columns.size(); j++) {
    DataColumn& d = table.columns[j];
    if (!d.is_factor) {
      continue;
    }
    const auto trained = std::find_if(columns.begin(), columns.end(), [&](const TrainingColumn& c) { return c.name == d.name; });
    std::vector<char> used(d.levels.size() + 1, 0);
    for (int code : table.codes[j]) {
      if (code != DataColumn::MISSING_INTEGER) {
        used[code] = 1;
      }
    }
    std::vector<int> new_code(d.levels.size() + 1, 0);
    std::vector<std::string> kept;
    for (std::size_t l = 0; l < d.levels.size(); l++) {
      const bool known = trained == columns.end() || std::find(trained->levels.begin(), trained->levels.end(), d.levels[l]) != trained->levels.end();
      if (used[l + 1] || known) {
        kept.push_back(d.levels[l]);
        new_code[l + 1] = static_cast<int>(kept.size());
      }
    }
    for (int& code : table.codes[j]) {
      code = code == DataColumn::MISSING_INTEGER ? code : new_code[code];
    }
    d.levels = kept;
  }
  table.columns = beside_added_columns_as_in(std::move(table.columns), features);
  const std::vector<std::string> ignored = model_matrix(table.columns, table.n, missing_indicators, &features).ignored;
  if (ignored.empty()) {
    return "";
  }
  std::string names;
  for (const std::string& name : ignored) {
    names += (names.empty() ? "" : ", ") + name;
  }
  return "The following features were found in records for prediction which were not found in the original training data:\n    " + names +
         "\n  These features will be ignored during prediction.";
}

double round_share(double x) {
  if (!std::isfinite(x)) {
    return x;
  }
  const double x10 = 1000 * x, below = std::floor(x10), low = below / 1000, high = std::ceil(x10) / 1000;
  const double to_low = x - low, to_high = high - x;
  return to_low < to_high || (to_low == to_high && std::fmod(below, 2) == 0) ? low : high;
}

CvGrid cv_grid(const CvOptions& cv, const Options& options, bool classification, bool k_is_drawn, bool multiclass) {
  const auto or_else = [](const auto& given, auto otherwise) { return given.empty() ? otherwise : given; };
  require(cv.nu_cvs.size() == cv.q_cvs.size(), "nu_cvs and q_cvs are pairs: they must have the same length");
  require(!classification || cv.nu_cvs.empty(), "nu_cvs and q_cvs are for regression only");
  require(!multiclass || cv.num_cuts_cvs.empty(), "num_cuts_cvs is not available for multiclass models: give num_cuts instead");
  require(!multiclass || (cv.sample_k_cvs.size() < 2 && cv.sparse_cvs.size() < 2),
          "sample_k_cvs and sparse_cvs are not available for multiclass models: give sample_k or sparse instead");
  require(!multiclass || cv.loss != CvLoss::ranked_probability_score, "the ranked probability score is for ordinal responses");
  require((!classification && !multiclass) || (cv.loss != CvLoss::rmse && cv.loss != CvLoss::log_density),
          "the RMSE and the log density are losses for regression: the log loss is the counterpart of the log density for classes");
  for (const auto& [name, values] : {std::pair<const char*, const std::vector<int>&>{"sample_k_cvs", cv.sample_k_cvs}, {"sparse_cvs", cv.sparse_cvs},
                                     {"heteroskedastic_cvs", cv.heteroskedastic_cvs}}) {
    require(values.size() <= 2 && std::all_of(values.begin(), values.end(), [](int v) { return v == 0 || v == 1; }) &&
                (values.size() < 2 || values[0] != values[1]),
            std::string(name) + " must be 0, 1 or both, none of them twice");
  }
  require((!classification && !multiclass) || std::find(cv.heteroskedastic_cvs.begin(), cv.heteroskedastic_cvs.end(), 1) == cv.heteroskedastic_cvs.end(),
          "heteroskedastic_cvs is for regression: classes have no noise whose variance could depend on the predictors");
  const std::vector<int> draws = or_else(cv.sample_k_cvs, std::vector<int>{options.sample_k});
  const std::vector<int> sparse = or_else(cv.sparse_cvs, std::vector<int>{options.sparse});
  const std::vector<int> kinds = or_else(cv.heteroskedastic_cvs, std::vector<int>{0});
  if (!cv.sample_k_cvs.empty()) {
    k_is_drawn = draws.size() == 1 && draws[0] == 1;
  }
  const std::vector<int> trees = or_else(cv.num_trees_cvs, std::vector<int>{50, 200});
  const std::vector<double> ks = or_else(cv.k_cvs, k_is_drawn ? std::vector<double>{2} : classification ? std::vector<double>{0.5, 1, 2} : std::vector<double>{2, 3, 5});
  // for classification they are not used, and only have to be valid numbers
  const std::vector<double> nus = or_else(cv.nu_cvs, classification ? std::vector<double>{3} : std::vector<double>{3, 3, 10});
  const std::vector<double> qs = or_else(cv.q_cvs, classification ? std::vector<double>{0.9} : std::vector<double>{0.9, 0.99, 0.75});
  const std::vector<double> alphas = or_else(cv.alpha_cvs, std::vector<double>{options.alpha});
  const std::vector<int> cuts = or_else(cv.num_cuts_cvs, std::vector<int>{options.num_cuts});
  for (double a : cv.alpha_cvs) {
    require(a > 0 && a < 1, "alpha_cvs must be numbers strictly between 0 and 1");
  }
  for (std::size_t i = 0; i < cuts.size(); i++) {
    require(std::find(cuts.begin(), cuts.begin() + static_cast<std::ptrdiff_t>(i), cuts[i]) == cuts.begin() + static_cast<std::ptrdiff_t>(i),
            "num_cuts_cvs must not contain a value twice");
  }
  CvGrid out;
  out.show_alpha = alphas.size() > 1;
  out.show_cuts = cuts.size() > 1 || cuts[0] != 0;
  out.show_sample_k = draws.size() > 1;
  out.show_sparse = sparse.size() > 1;
  out.show_heteroskedastic = kinds.size() > 1;
  const auto add_variant = [&](int num_cuts, int is_sparse, int sample_k, int heteroskedastic) {
    out.starts.push_back(out.size());
    // compared with fixed values, a drawn k is one setting: k is only where it starts
    for (double a : alphas) {
      for (double k : out.show_sample_k && sample_k == 1 ? std::vector<double>{2} : ks) {
        // a variance forest takes the place of sigma^2 and its prior
        for (std::size_t j = 0; j < (heteroskedastic == 1 ? 1 : nus.size()); j++) {
          for (int m : trees) {
            Options o = options;
            o.num_trees = m;
            o.k = k;
            o.nu = nus[j];
            o.q = qs[j];
            o.alpha = a;
            o.num_cuts = num_cuts;
            o.sample_k = sample_k;
            o.sparse = is_sparse;
            check(o);
            out.num_trees.push_back(m);
            out.k.push_back(k);
            out.nu.push_back(nus[j]);
            out.q.push_back(qs[j]);
            out.alpha.push_back(a);
            out.num_cuts.push_back(num_cuts);
            out.sample_k.push_back(sample_k);
            out.sparse.push_back(is_sparse);
            out.heteroskedastic.push_back(heteroskedastic);
          }
        }
      }
    }
  };
  for (int c : cuts) {
    for (int s : sparse) {
      for (int d : draws) {
        for (int h : kinds) {
          add_variant(c, s, d, h);
        }
      }
    }
  }
  return out;
}

std::vector<int> cv_folds(const CvOptions& cv, int n, const Options& options) {
  require(cv.num_folds >= 2 && cv.num_folds <= n, "num_folds must be at least 2 and at most the number of rows");
  require(cv.folds.empty() || static_cast<int>(cv.folds.size()) == n, "there must be one fold per row");
  std::vector<char> seen(static_cast<std::size_t>(cv.num_folds) + 1, 0);
  for (int f : cv.folds) {
    require(f >= 1 && f <= cv.num_folds, "folds must be 1, ..., num_folds");
    seen[f] = 1;
  }
  require(cv.folds.empty() || std::count(seen.begin(), seen.end(), 1) == cv.num_folds, "every fold from 1 to num_folds must have a row");
  return cv.folds.empty() ? random_folds(n, cv.num_folds, options.has_seed ? options.seed : fresh_seed()) : cv.folds;
}

std::string cv_setting_text(const CvGrid& grid, std::size_t g, const std::string& what, bool with_nu_q) {
  return "  bartMachine CV " + what + ": k: " + r_text(grid.k[g]) + (with_nu_q ? " nu, q: " + r_text(grid.nu[g]) + ", " + r_text(grid.q[g]) : "") +
         " m: " + std::to_string(grid.num_trees[g]) + (grid.show_alpha ? " alpha: " + r_text(grid.alpha[g]) : "") +
         (grid.show_cuts ? " num_cuts: " + (grid.num_cuts[g] == 0 ? "none" : std::to_string(grid.num_cuts[g])) : "") +
         (grid.show_sample_k ? std::string(" sample_k: ") + (grid.sample_k[g] == 1 ? "TRUE" : "FALSE") : "") +
         (grid.show_sparse ? std::string(" sparse: ") + (grid.sparse[g] == 1 ? "TRUE" : "FALSE") : "") +
         (grid.show_heteroskedastic ? std::string(" heteroskedastic: ") + (grid.heteroskedastic[g] == 1 ? "TRUE" : "FALSE") : "") + " \n";
}

std::vector<std::size_t> increasing(const std::vector<double>& errors) {
  std::vector<std::size_t> order(errors.size());
  std::iota(order.begin(), order.end(), std::size_t{0});
  std::stable_sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) {
    return std::isnan(errors[b]) ? !std::isnan(errors[a]) : errors[a] < errors[b];
  });
  return order;
}

}  // namespace internal

namespace {

NamedArray cv_vector(const std::string& name, std::vector<double> v) {
  const int size = static_cast<int>(v.size());
  return {name, std::move(v), {size}};
}
template <class T>
std::vector<double> cv_doubles(const std::vector<T>& v) {
  return std::vector<double>(v.begin(), v.end());
}

bool draws_k(const FitOptions& o) { return o.sample_k < 0 ? o.classification : o.sample_k != 0; }

// The options of the models of the folds, as R's refit_settings(one_chain = regression)
FitOptions options_of_folds(const FitOptions& options) {
  FitOptions out = options;
  if (!options.classification && options.num_chains <= 0) {
    out.num_chains = 1;
  }
  return out;
}

// Shorter chains, but never fewer than 20 draws of each (or than the user asked for)
void shorten(ModelSpec& spec, double share) {
  if (share < 1) {
    spec.settings.num_burn_in = static_cast<int>(std::nearbyint(spec.settings.num_burn_in * share));
    spec.num_samples = std::max(static_cast<int>(std::nearbyint(spec.num_samples * share)), std::min(spec.num_samples, 20 * spec.num_chains));
  }
}

// The error of out-of-fold predictions that a choice among settings compares: as R's, the share misclassified is rounded
double cv_error(bool classification, CvLoss loss, const double* y, const double* prediction, int n, double prob_rule) {
  if (!classification) {
    return regression_errors(y, prediction, n).rmse;
  }
  const ClassificationErrors e = classification_errors(y, prediction, n, prob_rule);
  return loss == CvLoss::brier ? e.brier : loss == CvLoss::log ? e.log_loss : internal::round_share(e.misclassified);
}

// Counts the builds of several runs one after another, each of which counts its own from 1
Progress builds_of_runs(const ShareDone& progress, double total) {
  struct State {
    double before = 0;
    int last = 0;
  };
  return [progress, total, state = std::make_shared<State>()](int num_done) {
    if (num_done < state->last) {
      state->before += state->last;
    }
    state->last = num_done;
    report(progress, (state->before + num_done) / total);
  };
}

// The loss of a regression: the one given, or by default the RMSE, but the log density where models with and without a variance forest are compared, which have
// about the same mean
CvLoss regression_loss(CvLoss given, bool compares_noise) {
  return given == CvLoss::rmse || given == CvLoss::log_density ? given : compares_noise ? CvLoss::log_density : CvLoss::rmse;
}

// The means of the log densities (n per point) of each point
std::vector<double> mean_log_densities(const std::vector<double>& ln_density, int n) {
  std::vector<double> out;
  for (auto at = ln_density.begin(); at != ln_density.end(); at += n) {
    out.push_back(log_score(std::vector<double>(at, at + n)).mean);
  }
  return out;
}

void require_plain_loss(CvLoss loss) {
  require(loss != CvLoss::ranked_probability_score, "the ranked probability score is for ordinal responses");
}

void require_prob_rule(double prob_rule) { require(prob_rule > 0 && prob_rule < 1, "prob_rule must be between 0 and 1"); }

}  // namespace

namespace {

// response: what is modeled, with the target level of a classification
std::string messages_of_fit(const Table& data, const FitOptions& options, const std::string& response, bool integer_response, bool regression) {
  const EngineTable table(data);
  const ModelMatrix matrix = model_matrix(table.columns, table.n, options.use_missing_data && options.missing_indicators, nullptr, options.factor_orders);
  check(options);
  std::string out = "bartMachine initializing with " + std::to_string(options.num_trees) + " trees...\nbartMachine vars checked...\n";
  if (regression && integer_response) {
    out += "Warning: The response y is integer, bartMachine will run regression.\n";
  }
  out += "bartMachine factors created...\nbartMachine before preprocess...\nbartMachine after preprocess... " + std::to_string(matrix.names.size()) +
         " total features...\n";
  if (static_cast<int>(matrix.names.size()) >= table.n) {
    out += "warning: cannot use MSE of linear model for s_sq_y if p > n. bartMachine will use sample var(y) instead.\n";
  }
  if (regression) {
    out += options.prior_variance.from == PriorVariance::From::given ? "bartMachine using previous sigsq estimated...\n" : "bartMachine sigsq estimated...\n";
  }
  out += "Now building bartMachine for " + response + "...";
  if (!options.column_weights.empty() || !default_weights(matrix).empty()) {
    out += "Covariate importance prior ON. ";
  }
  if (options.use_missing_data) {
    out += "Missing data feature ON. ";
  }
  if (options.dispersed_starts) {
    out += "Dispersed starting trees ON. ";
  }
  if (options.thin != 1) {
    out += "Thinning ON (thin = " + std::to_string(options.thin) + "). ";
  }
  if (options.num_cuts > 0) {
    out += "Split point grid ON (num_cuts = " + std::to_string(options.num_cuts) + "). ";
  }
  if (options.missing_indicators) {
    out += "Missingness used as covariates. ";
  }
  return out + "\n";
}

std::string response_text(bool classification, const std::string& target_level) {
  return classification ? "classification where \"" + target_level + "\" is considered the target level" : "regression";
}

}  // namespace

std::string fit_messages(const Table& data, const FitOptions& options, const std::string& target_level, bool integer_response) {
  return messages_of_fit(data, options, response_text(options.classification, target_level), integer_response, !options.classification);
}

std::string build_info() {
#ifdef _OPENMP
  const char* const openmp = "true";
#else
  const char* const openmp = "false";
#endif
#ifdef __FAST_MATH__
  const char* const fast_math = "true";
#else
  const char* const fast_math = "false";
#endif
#if defined(__VERSION__)
  const std::string compiler = __VERSION__;
#elif defined(_MSC_FULL_VER)
  const std::string compiler = "MSVC " + std::to_string(_MSC_FULL_VER);
#else
  const std::string compiler = "unknown";
#endif
  return "compiler=" + compiler + "\nopenmp=" + openmp + "\nkernels=" + kernels().name + "\nfast_math=" + fast_math + "\n";
}

void set_gpu(const std::string& choice) { require(!choice.empty() && use_gpu(choice), "gpu must be auto, off, nvidia, amd, intel or apple"); }

std::string gpu_devices_text() {
  std::string out;
  for (const GpuDevice& d : gpu_devices()) {
    std::string name = d.name;
    std::replace_if(name.begin(), name.end(), [](char c) { return c == '\t' || c == '\n'; }, ' ');
    out += name + "\t" + d.vendor + "\t" + d.backend + "\t" + (d.has_double ? "double" : "single") + "\t" + (d.integrated ? "true" : "false") + "\t" +
           std::to_string(static_cast<long long>(d.memory)) + "\n";
  }
  return out;
}

std::string permutations_warning(int num_permutations, double alpha) {
  require(num_permutations >= 1 && alpha >= 0 && alpha <= 1, "there must be a permutation, and alpha between 0 and 1");
  if (alpha * (num_permutations + 1.0) + 1e-8 >= 1) {
    return "";
  }
  return "no variable can be selected with num_permutations = " + std::to_string(num_permutations) + " and alpha = " + r_text(alpha) + ": " +
         (alpha > 0 ? "use at least " + fixed(std::ceil(1 / alpha - 1e-6) - 1, 0) + " permutations" : std::string("use a larger alpha")) + ".";
}

// A table whose factors have only the levels that occur in it, as R's bartMachine() makes them; it points into the one it is made from
struct LevelsInUse {
  Table table;
  std::vector<std::vector<std::int32_t>> codes;

  explicit LevelsInUse(const Table& from) : table(from), codes(from.columns.size()) {
    for (std::size_t j = 0; j < from.columns.size(); j++) {
      Column& c = table.columns[j];
      if (c.codes == nullptr) {
        continue;
      }
      std::vector<std::int32_t> new_code(c.levels.size(), -1);
      for (int i = 0; i < from.num_rows; i++) {
        require(c.codes[i] < static_cast<std::int32_t>(c.levels.size()), "the factor \"" + c.name + "\" has a code beyond its levels");
        if (c.codes[i] >= 0) {
          new_code[static_cast<std::size_t>(c.codes[i])] = 0;
        }
      }
      std::vector<std::string> levels;
      for (std::size_t l = 0; l < new_code.size(); l++) {
        if (new_code[l] == 0) {
          new_code[l] = static_cast<std::int32_t>(levels.size());
          levels.push_back(c.levels[l]);
        }
      }
      for (int i = 0; i < from.num_rows; i++) {
        codes[j].push_back(c.codes[i] < 0 ? -1 : new_code[static_cast<std::size_t>(c.codes[i])]);
      }
      c.levels = levels;
      c.codes = codes[j].data();
    }
  }
  LevelsInUse(const LevelsInUse&) = delete;
  LevelsInUse& operator=(const LevelsInUse&) = delete;
};

// used: whether any of the models has a variance forest. As R's check_variance_prior_sd()
static void check_variance_forest(const ExtendedFitOptions& o, bool used) {
  require(!used || o.num_variance_trees >= 1, "num_variance_trees must be at least 1");
  require(variance_prior_sd_in_range(o.variance_prior_sd), "variance_prior_sd must be between 0.01 and 10");
  require(used || o.variance_prior_sd == DEFAULT_VARIANCE_PRIOR_SD, "variance_prior_sd is the prior of the variance forest: it needs heteroskedastic = TRUE.");
}

// Of the parts of an extended regression, cross-validation supports the variance forest, as in R
static void require_only_noise(const ExtendedFitOptions& o, bool compares_noise) {
  require(o.linear_covariates.empty() && o.random_intercepts.empty() && o.y_upper.empty() && !o.nonparametric_errors,
          "Cross-validation does not support models with linear_covariates, random_intercepts, censoring or nonparametric_errors = TRUE, unless the response is ordinal.");
  check_variance_forest(o, o.heteroskedastic || compares_noise);
}

static Results k_fold_cv_of(const Table& data, const double* y, const ExtendedFitOptions& options, const Grid& grid, const std::vector<int>& fold, int num_folds,
                            CvLoss loss, double prob_rule, int num_threads, const ShareDone& progress, SummarizePosteriorVia via);

// The out-of-fold predictions of models of log(y), on the scale of y, which need the sigma^2 of every draw, and of quantile models: a model per fold and point, as
// R's k_fold_cv()
// ln_density: null, or for the log predictive densities of y. unreliable: for every point the number of rows whose mean a few draws rule
static std::vector<double> cross_validate_extended(const Table& data, const double* y, const ExtendedFitOptions& options, const Grid& grid,
                                                   const std::vector<int>& folds, int num_threads, const ShareDone& progress, std::vector<double>* ln_density,
                                                   SummarizePosteriorVia via, std::vector<double>& unreliable) {
  const int n = data.num_rows, P = grid.num_points;
  unreliable.assign(static_cast<std::size_t>(P), 0);
  std::vector<int> of_fold = folds;
  std::sort(of_fold.begin(), of_fold.end());
  of_fold.erase(std::unique(of_fold.begin(), of_fold.end()), of_fold.end());
  std::vector<double> y_hat(static_cast<std::size_t>(n) * P);
  if (ln_density != nullptr) {
    ln_density->resize(y_hat.size());
  }
  const double total = static_cast<double>(of_fold.size()) * P;
  double done = 0;
  for (int g = 0; g < P; g++) {
    ExtendedFitOptions o = options;
    const std::size_t at = static_cast<std::size_t>(g);
    o.k = grid.k.empty() ? o.k : grid.k[at];
    o.q = grid.q.empty() ? o.q : grid.q[at];
    o.nu = grid.nu.empty() ? o.nu : grid.nu[at];
    o.alpha = grid.alpha.empty() ? o.alpha : grid.alpha[at];
    o.num_trees = grid.num_trees.empty() ? o.num_trees : grid.num_trees[at];
    for (int fold : of_fold) {
      std::vector<int> in, out;
      for (int i = 0; i < n; i++) {
        (folds[static_cast<std::size_t>(i)] == fold ? out : in).push_back(i + 1);
      }
      require(!in.empty(), "a fold must leave rows to fit a model to");
      const internal::RowsOfTable train(data, in), test(data, out);
      const LevelsInUse used(train.table());
      std::vector<double> y_train;
      for (int i : in) {
        y_train.push_back(y[i - 1]);
      }
      const ShareDone part = !progress ? ShareDone() : ShareDone([&](double share) { return progress((done + share) / total); });
      const ExtendedModel model = ExtendedModel::fit(used.table, y_train.data(), o, num_threads, part);
      const Results predicted = model.predict(test.table(), 0.95, false, num_threads, via);
      const std::vector<double>& y_hat_of_fold = find(predicted, "y_hat").values;
      if (const std::vector<double>* const few_draws = values_if_any(predicted, "unreliable_means")) {
        unreliable[at] += few_draws->at(0);
      }
      std::vector<double> ln, y_test;
      for (int i : out) {
        y_test.push_back(y[i - 1]);
      }
      if (ln_density != nullptr) {
        ln = model.log_density(test.table(), y_test.data(), num_threads);
      }
      for (std::size_t j = 0; j < out.size(); j++) {
        y_hat[at * n + static_cast<std::size_t>(out[j] - 1)] = y_hat_of_fold[j];
        if (ln_density != nullptr) {
          (*ln_density)[at * n + static_cast<std::size_t>(out[j] - 1)] = ln[j];
        }
      }
      done++;
    }
  }
  return y_hat;
}

Results k_fold_cv(const Table& data, const double* y, const FitOptions& options, const Grid& grid, const std::vector<int>& fold, int num_folds,
                  CvLoss loss, double prob_rule, int num_threads, const ShareDone& progress, SummarizePosteriorVia via) {
  ExtendedFitOptions o;
  static_cast<FitOptions&>(o) = options;
  return k_fold_cv_of(data, y, o, grid, fold, num_folds, loss, prob_rule, num_threads, progress, via);
}

Results regression_k_fold_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const Grid& grid, const std::vector<int>& fold, int num_folds,
                             CvLoss loss, int num_threads, const ShareDone& progress, SummarizePosteriorVia via) {
  require(!options.classification, "heteroskedastic needs a numeric response");
  require_only_noise(options, false);
  return k_fold_cv_of(data, y, options, grid, fold, num_folds, loss, 0.5, num_threads, progress, via);
}

static Results k_fold_cv_of(const Table& data, const double* y, const ExtendedFitOptions& options, const Grid& grid, const std::vector<int>& fold, int num_folds,
                            CvLoss loss, double prob_rule, int num_threads, const ShareDone& progress, SummarizePosteriorVia via) {
  require(summary_of(via) == PosteriorSummary::mean || !options.classification, ONLY_MEANS);
  require_prob_rule(prob_rule);
  require_plain_loss(loss);
  CvOptions cv;
  cv.folds = fold;
  cv.num_folds = num_folds;
  require(data.num_rows > 0, "the data are empty");
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  const bool of_quantile = !std::isnan(options.quantile);
  check_quantile(options, options.classification, false, options.heteroskedastic);
  const bool of_density = loss == CvLoss::log_density;
  require(!options.classification || (!of_density && loss != CvLoss::rmse), "the RMSE and the log density are losses for regression");
  require(!of_density || !of_quantile, "the log density is not a loss for a quantile model, which is one of a quantile, not of the distribution of the response");
  require(!of_quantile || y != nullptr, "there is no response");
  require(!options.log_response || (!options.classification && y != nullptr), "response_transform = \"log\" is for regression: y must be numeric");
  if (options.log_response) {
    log_of_response(y, data.num_rows);  // an error before the first model if a value is not positive
  }
  ExtendedFitOptions of_folds = options;
  static_cast<FitOptions&>(of_folds) = options_of_folds(options);
  std::vector<double> ln_density;
  std::vector<double>* const densities = of_density ? &ln_density : nullptr;
  std::vector<double> unreliable;
  std::vector<double> y_hat = options.log_response || of_quantile
                                  ? cross_validate_extended(data, y, of_folds, grid, folds, num_threads, progress, densities, via, unreliable)
                                  : cross_validate(data, y, of_folds, grid, folds, num_folds, num_threads, progress,
                                                   options.heteroskedastic ? options.num_variance_trees : 0, densities, options.variance_prior_sd, via);
  const std::vector<double> log_density = of_density ? mean_log_densities(ln_density, data.num_rows) : std::vector<double>();
  const int n = data.num_rows, P = grid.num_points;
  Results out;
  out.push_back(cv_vector("folds", cv_doubles(folds)));
  const auto values = [&](const auto& given, double otherwise) {
    return given.empty() ? std::vector<double>(static_cast<std::size_t>(P), otherwise) : cv_doubles(given);
  };
  std::vector<double> l1, l2, rmse, rsq, confusion, misclassified, brier, log_loss, error, check_loss, pseudo_r1, share_below;
  for (int g = 0; g < P; g++) {
    const double* at = y_hat.data() + static_cast<std::size_t>(g) * n;
    if (of_quantile) {
      const QuantileFitErrors e = quantile_fit_errors(y, at, n, options.quantile);
      check_loss.push_back(e.check_loss);
      pseudo_r1.push_back(e.pseudo_r1);
      share_below.push_back(e.share_below);
      error.push_back(e.check_loss);
      continue;
    }
    error.push_back(of_density ? -log_density[static_cast<std::size_t>(g)] : cv_error(options.classification, loss, y, at, n, prob_rule));
    if (!options.classification) {
      const RegressionErrors e = regression_errors(y, at, n);
      l1.push_back(e.l1);
      l2.push_back(e.l2);
      rmse.push_back(e.rmse);
      rsq.push_back(e.pseudo_rsq);
      continue;
    }
    const ClassificationErrors e = classification_errors(y, at, n, prob_rule);
    const double a = e.counts[0][0], b = e.counts[0][1], c = e.counts[1][0], d = e.counts[1][1];
    misclassified.push_back(internal::round_share((b + c) / n));
    brier.push_back(e.brier);
    log_loss.push_back(e.log_loss);
    for (double v : {a, c, internal::round_share(c / (a + c)), b, d, internal::round_share(b / (b + d)), internal::round_share(b / (a + b)),
                     internal::round_share(c / (c + d)), misclassified.back()}) {
      confusion.push_back(v);
    }
  }
  out.push_back({"y_hat", std::move(y_hat), {n, P}});
  out.push_back(cv_vector("k", values(grid.k, options.k)));
  out.push_back(cv_vector("nu", values(grid.nu, options.nu)));
  out.push_back(cv_vector("q", values(grid.q, options.q)));
  out.push_back(cv_vector("alpha", values(grid.alpha, options.alpha)));
  out.push_back(cv_vector("num_trees", values(grid.num_trees, options.num_trees)));
  if (options.classification) {
    out.push_back({"confusion_matrix", confusion, {3, 3 * P}});
    out.push_back(cv_vector("misclassification_error", misclassified));
    out.push_back(cv_vector("brier_score", brier));
    out.push_back(cv_vector("log_loss", log_loss));
  } else if (of_quantile) {
    out.push_back(cv_vector("check_loss", check_loss));
    out.push_back(cv_vector("PseudoR1", pseudo_r1));
    out.push_back(cv_vector("share_below", share_below));
  } else {
    out.push_back(cv_vector("L1_err", l1));
    out.push_back(cv_vector("L2_err", l2));
    out.push_back(cv_vector("rmse", rmse));
    out.push_back(cv_vector("PseudoRsq", rsq));
  }
  if (of_density) {
    out.push_back(cv_vector("log_density", log_density));
    out.push_back({"pointwise_log_density", std::move(ln_density), {n, P}});
  }
  const std::size_t best = internal::increasing(error)[0];
  out.push_back(cv_vector("best", {std::isnan(error[best]) ? NaN : static_cast<double>(best)}));
  out.push_back(cv_vector("oos_error", error));
  if (options.log_response && via == SummarizePosteriorVia::mean) {
    out.push_back(cv_vector("unreliable_means", unreliable));
  }
  return out;
}

namespace {

// What bartMachineCV() chooses, for every kind of model it tunes
struct Tuned {
  double k, nu, q, alpha;
  int num_trees, num_cuts, sample_k, sparse, heteroskedastic;
  Results stats;
  double share_of_cv;  // of the work, the rest being the final model
  template <class O>
  void set(O& options) const {
    options.k = k;
    options.nu = nu;
    options.q = q;
    options.alpha = alpha;
    options.num_trees = num_trees;
    options.num_cuts = num_cuts;
    options.sample_k = sample_k;
    options.sparse = sparse != 0;  // resolved: -1, the default of the model, is on for all models that are tuned
  }
};

// The grid or the search is run once for each variant of the grid (see CvGrid), which is count points of it from start on.
// errors_of: the out-of-fold errors at these points; trials_of: the trials of a search between them with a budget
using ErrorsOf = std::function<std::vector<double>(std::size_t start, std::size_t count, const Progress&)>;
using TrialsOf = std::function<std::vector<Trial>(std::size_t start, std::size_t count, int budget, const Progress&)>;

int budget_of(const CvOptions& cv, const internal::CvGrid& grid, std::size_t variant) {
  return cv.search_budget > 0 ? cv.search_budget : static_cast<int>(grid.size_of(variant));
}

Tuned tune(const CvOptions& cv, const internal::CvGrid& grid, const std::vector<int>& folds, const ShareDone& progress, const ErrorsOf& errors_of,
           const TrialsOf& trials_of) {
  require(cv.cv_chain_share > 0 && cv.cv_chain_share <= 1, "cv_chain_share must be above 0 and at most 1");
  require(cv.search_budget >= 0 && (cv.search != CvSearch::grid || cv.search_budget == 0),
          "search_budget is for a search, not for a grid, which tries every one of its points, and must not be negative");
  double settings = 0;
  for (std::size_t v = 0; v < grid.starts.size(); v++) {
    settings += cv.search == CvSearch::grid ? static_cast<double>(grid.size_of(v)) : budget_of(cv, grid, v);
  }
  // the final model is counted as one more. A search by halving makes about 3 + 1 + 1/3 models per setting of its budget
  const double builds_per_setting = cv.search == CvSearch::halving ? 4.4 : 1;
  const double total = builds_per_setting * settings * cv.num_folds + 1;
  const Progress done = builds_of_runs(progress ? ShareDone([&](double share) { return progress(std::min(share, (total - 1) / total)); }) : nullptr, total);

  struct Tried {
    double k, nu, q, alpha, num_trees, num_cuts, share, error, round;
    std::size_t start;  // of its variant
  };
  std::vector<Tried> trials, tried;
  for (std::size_t v = 0; v < grid.starts.size(); v++) {
    const std::size_t start = grid.starts[v], count = grid.size_of(v);
    if (cv.search == CvSearch::grid) {
      const std::vector<double> errors = errors_of(start, count, done);
      for (std::size_t g = start; g < start + count; g++) {
        tried.push_back({grid.k[g], grid.nu[g], grid.q[g], grid.alpha[g], static_cast<double>(grid.num_trees[g]), static_cast<double>(grid.num_cuts[g]), 1,
                         errors[g - start], 0, start});
      }
      continue;
    }
    for (const Trial& t : trials_of(start, count, budget_of(cv, grid, v), done)) {
      trials.push_back({t.point[0], t.point[1], t.point[2], t.point[3], t.point[4], static_cast<double>(grid.num_cuts[start]), t.share, t.error,
                        static_cast<double>(t.round), start});
    }
  }
  if (cv.search != CvSearch::grid) {
    // every setting once, with the error from its longest chains
    std::vector<Tried> sorted = trials;
    std::stable_sort(sorted.begin(), sorted.end(), [](const Tried& a, const Tried& b) { return a.share != b.share ? a.share > b.share : a.round < b.round; });
    for (const Tried& t : sorted) {
      const bool known = std::any_of(tried.begin(), tried.end(), [&](const Tried& u) {
        return u.k == t.k && u.nu == t.nu && u.q == t.q && u.num_trees == t.num_trees && u.alpha == t.alpha && u.start == t.start;
      });
      if (!known) {
        tried.push_back(t);
      }
    }
  }
  // only settings whose chains had their full length can win
  std::stable_sort(tried.begin(), tried.end(), [](const Tried& a, const Tried& b) {
    const bool full_a = a.share == 1, full_b = b.share == 1;
    return full_a != full_b ? full_a : std::isnan(b.error) ? !std::isnan(a.error) : a.error < b.error;
  });
  require(!tried.empty() && tried[0].share == 1 && !std::isnan(tried[0].error), "The out-of-fold error is not defined for any of the hyperparameters tried.");

  Results stats;
  const auto column = [](const std::vector<Tried>& of, const std::string& name, const std::function<double(const Tried&)>& value) {
    std::vector<double> v;
    for (const Tried& t : of) {
      v.push_back(value(t));
    }
    return cv_vector(name, std::move(v));
  };
  const auto cuts = [](const Tried& t) { return t.num_cuts == 0 ? NaN : t.num_cuts; };
  const auto draws_k_at = [&](const Tried& t) { return static_cast<double>(grid.sample_k[t.start]); };
  const auto sparse_at = [&](const Tried& t) { return static_cast<double>(grid.sparse[t.start]); };
  const auto heteroskedastic_at = [&](const Tried& t) { return static_cast<double>(grid.heteroskedastic[t.start]); };
  const bool log_errors = cv.loss == CvLoss::log_density;
  const double lowest = tried[0].error;
  stats.push_back(column(tried, "k", [](const Tried& t) { return t.k; }));
  stats.push_back(column(tried, "nu", [](const Tried& t) { return t.nu; }));
  stats.push_back(column(tried, "q", [](const Tried& t) { return t.q; }));
  stats.push_back(column(tried, "num_trees", [](const Tried& t) { return t.num_trees; }));
  stats.push_back(column(tried, "oos_error", [](const Tried& t) { return t.error; }));
  stats.push_back(column(tried, "percent_diff", [&](const Tried& t) {
    double difference = t.error - lowest;
    if (log_errors) {  // of the exponentials, which are on the scale of y
      exp_in_place(&difference, 1);
      return (difference - 1) * 100;
    }
    return difference / lowest * 100;
  }));
  stats.push_back(column(tried, "alpha", [](const Tried& t) { return t.alpha; }));
  stats.push_back(column(tried, "num_cuts", cuts));
  if (grid.show_sample_k) {
    stats.push_back(column(tried, "sample_k", draws_k_at));
  }
  if (grid.show_sparse) {
    stats.push_back(column(tried, "sparse", sparse_at));
  }
  if (grid.show_heteroskedastic) {
    stats.push_back(column(tried, "heteroskedastic", heteroskedastic_at));
  }
  stats.push_back(column(tried, "share", [](const Tried& t) { return t.share; }));
  stats.push_back(cv_vector("folds", cv_doubles(folds)));
  if (cv.search != CvSearch::grid) {
    stats.push_back(column(trials, "trial_k", [](const Tried& t) { return t.k; }));
    stats.push_back(column(trials, "trial_nu", [](const Tried& t) { return t.nu; }));
    stats.push_back(column(trials, "trial_q", [](const Tried& t) { return t.q; }));
    stats.push_back(column(trials, "trial_alpha", [](const Tried& t) { return t.alpha; }));
    stats.push_back(column(trials, "trial_num_trees", [](const Tried& t) { return t.num_trees; }));
    stats.push_back(column(trials, "trial_share", [](const Tried& t) { return t.share; }));
    stats.push_back(column(trials, "trial_oos_error", [](const Tried& t) { return t.error; }));
    stats.push_back(column(trials, "trial_round", [](const Tried& t) { return t.round; }));
    stats.push_back(column(trials, "trial_num_cuts", cuts));
    if (grid.show_sample_k) {
      stats.push_back(column(trials, "trial_sample_k", draws_k_at));
    }
    if (grid.show_sparse) {
      stats.push_back(column(trials, "trial_sparse", sparse_at));
    }
    if (grid.show_heteroskedastic) {
      stats.push_back(column(trials, "trial_heteroskedastic", heteroskedastic_at));
    }
  }
  return {tried[0].k, tried[0].nu, tried[0].q, tried[0].alpha, static_cast<int>(tried[0].num_trees), static_cast<int>(tried[0].num_cuts),
          grid.sample_k[tried[0].start], grid.sparse[tried[0].start], grid.heteroskedastic[tried[0].start], std::move(stats),
          (total - 1) / total};
}

// The ranges of a search: the ends of the values in the count points of the grid from start on
HyperparameterRanges ranges_of(const internal::CvGrid& grid, std::size_t start, std::size_t count) {
  using Scale = SearchRange::Scale;
  const auto range = [&](const auto& values, Scale scale, bool whole) {
    const auto first = values.begin() + static_cast<std::ptrdiff_t>(start);
    const auto ends = std::minmax_element(first, first + static_cast<std::ptrdiff_t>(count));
    return SearchRange{static_cast<double>(*ends.first), static_cast<double>(*ends.second), scale, whole};
  };
  return {range(grid.k, Scale::log, false), range(grid.nu, Scale::log, false), range(grid.q, Scale::log_complement, false),
          range(grid.alpha, Scale::linear, false), range(grid.num_trees, Scale::log, true)};
}

SearchMethod method_of(CvSearch search) {
  return search == CvSearch::random ? SearchMethod::random : search == CvSearch::halving ? SearchMethod::halving : SearchMethod::bayesian;
}

// The options at a point of the grid
template <class O>
O options_at(O options, const internal::CvGrid& grid, std::size_t g) {
  options.num_cuts = grid.num_cuts[g];
  options.sample_k = grid.sample_k[g];
  options.sparse = grid.sparse[g];
  options.num_trees = grid.num_trees[g];
  options.k = grid.k[g];
  options.nu = grid.nu[g];
  options.q = grid.q[g];
  options.alpha = grid.alpha[g];
  return options;
}

// The progress of the final model, after the cross-validation
ShareDone rest_of(const ShareDone& progress, double share_of_cv) {
  return progress ? ShareDone([progress, share_of_cv](double share) { return progress(share_of_cv + share * (1 - share_of_cv)); }) : nullptr;
}

}  // namespace

// ready, if not null, is called once the arguments are checked, perhaps several times
using Ready = std::function<void()>;

// What fit_cv() chooses. num_variance_trees, variance_prior_sd: of the models with a variance forest. log_response: y is the logarithm of the response
static Tuned tune_plain(const Table& data, const double* y, const FitOptions& options, const CvOptions& given, int num_variance_trees, double variance_prior_sd,
                        bool log_response, int num_threads, const ShareDone& progress, const Ready& ready = nullptr) {
  refuse_quantile_in_cv(options);
  require_prob_rule(given.prob_rule);
  require_plain_loss(given.loss);
  CvOptions cv = given;
  if (!options.classification) {
    cv.loss = regression_loss(given.loss, given.heteroskedastic_cvs.size() > 1);
  }
  const bool of_density = cv.loss == CvLoss::log_density;
  const internal::CvGrid grid = internal::cv_grid(cv, options, options.classification, draws_k(options), false);
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  const int n = data.num_rows;
  const double least_share = cv.share_models ? LEAST_SHARE : 2;
  const auto problem_at = [&](std::size_t start) {
    auto problem = std::make_unique<Problem>(data, y, options_at(options_of_folds(options), grid, start), num_threads);
    shorten(problem->spec, cv.cv_chain_share);
    if (ready) {
      ready();
    }
    return problem;
  };
  const auto noise_at = [&](std::size_t start) { return CvNoise{grid.heteroskedastic[start] == 1 ? num_variance_trees : 0, log_response, variance_prior_sd}; };
  return tune(cv, grid, folds, progress, [&](std::size_t start, std::size_t count, const Progress& done) {
    const auto problem = problem_at(start);
    std::vector<GridPoint> points;
    for (std::size_t g = start; g < start + count; g++) {
      points.push_back({grid.k[g], grid.nu[g], options.classification ? 1 : sigsq_prior_quantile(grid.nu[g], grid.q[g]), grid.alpha[g], grid.num_trees[g]});
    }
    std::vector<double> ln_density;
    const std::vector<double> y_hat = bart::cross_validate(problem->spec, problem->data, folds, cv.num_folds, points, num_threads, done, least_share,
                                                           noise_at(start), of_density ? &ln_density : nullptr);
    std::vector<double> errors;
    if (of_density) {
      for (const double mean : mean_log_densities(ln_density, n)) {
        errors.push_back(-mean);
      }
      return errors;
    }
    for (std::size_t g = 0; g < count; g++) {
      errors.push_back(cv_error(options.classification, cv.loss, y, y_hat.data() + g * n, n, cv.prob_rule));
    }
    return errors;
  }, [&](std::size_t start, std::size_t count, int budget, const Progress& done) {
    const auto problem = problem_at(start);
    return search_hyperparameters(
        problem->spec, problem->data, folds, cv.num_folds, ranges_of(grid, start, count), method_of(cv.search), budget,
        of_density ? Loss::log_density : !options.classification ? Loss::rmse : cv.loss == CvLoss::brier ? Loss::brier : cv.loss == CvLoss::log ? Loss::log : Loss::misclassified, cv.prob_rule,
        options.has_seed ? options.seed : fresh_seed(), num_threads, done, least_share, noise_at(start));
  });
}

static void refuse_heteroskedastic_cvs(const FitOptions& options, const CvOptions& cv) {
  require(options.classification || std::find(cv.heteroskedastic_cvs.begin(), cv.heteroskedastic_cvs.end(), 1) == cv.heteroskedastic_cvs.end(),
          "heteroskedastic_cvs needs the function for a regression whose chosen model may have a variance forest (bart_fit_regression_cv)");
}

CvModel fit_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads, const ShareDone& progress) {
  refuse_heteroskedastic_cvs(options, cv);
  Tuned best = tune_plain(data, y, options, cv, 0, DEFAULT_VARIANCE_PRIOR_SD, false, num_threads, progress);
  FitOptions chosen = options;
  best.set(chosen);
  BartModel model = BartModel::fit(data, y, chosen, num_threads, rest_of(progress, best.share_of_cv));
  return {std::move(model), std::move(chosen), std::move(best.stats)};
}

std::string cv_try_messages(const FitOptions& options, const CvOptions& cv) {
  const internal::CvGrid grid = internal::cv_grid(cv, options, options.classification, draws_k(options), false);
  std::string out;
  if (cv.search == CvSearch::grid) {
    for (std::size_t g = 0; g < grid.size(); g++) {
      out += internal::cv_setting_text(grid, g, "try", !options.classification);
    }
    return out;
  }
  std::vector<int> budgets;
  for (std::size_t v = 0; v < grid.starts.size(); v++) {
    const int budget = budget_of(cv, grid, v);
    if (std::find(budgets.begin(), budgets.end(), budget) == budgets.end()) {
      budgets.push_back(budget);
    }
  }
  std::string work, compared;
  for (int budget : budgets) {
    work += (work.empty() ? "" : " or ") + std::to_string(budget);
  }
  int num_compared = 0;
  for (const auto& [name, shown] : {std::pair<const char*, bool>{"num_cuts", cv.num_cuts_cvs.size() > 1}, {"sample_k", grid.show_sample_k}, {"sparse", grid.show_sparse},
                                    {"heteroskedastic", grid.show_heteroskedastic}}) {
    if (shown) {
      compared += (num_compared++ > 0 ? ", " : "") + std::string(name);
    }
  }
  static const char* const names[] = {"grid", "random", "halving", "bayesopt"};
  return std::string("  bartMachine CV searches (") + names[static_cast<int>(cv.search)] + ") with the work of " + work + " settings" +
         (num_compared > 0 ? " for each of the " + std::to_string(grid.starts.size()) + (num_compared == 1 ? " values of " : " combinations of ") + compared : "") + "\n";
}

std::string cv_win_message(const FitOptions& options, const CvOptions& cv, const Results& stats) {
  const internal::CvGrid tried = internal::cv_grid(cv, options, options.classification, draws_k(options), false);
  const auto first = [&](const char* name) {
    const std::vector<double>& v = find(stats, name).values;
    require(!v.empty(), "the statistics of the cross-validation are empty");
    return v[0];
  };
  internal::CvGrid best;
  best.k = {first("k")};
  best.nu = {first("nu")};
  best.q = {first("q")};
  best.alpha = {first("alpha")};
  best.num_trees = {static_cast<int>(first("num_trees"))};
  best.num_cuts = {std::isnan(first("num_cuts")) ? 0 : static_cast<int>(first("num_cuts"))};
  best.show_alpha = tried.show_alpha;
  best.show_cuts = tried.show_cuts;
  best.show_sample_k = tried.show_sample_k;
  best.show_sparse = tried.show_sparse;
  best.sample_k = {tried.show_sample_k ? static_cast<int>(first("sample_k")) : 0};
  best.sparse = {tried.show_sparse ? static_cast<int>(first("sparse")) : 0};
  best.show_heteroskedastic = tried.show_heteroskedastic;
  best.heteroskedastic = {tried.show_heteroskedastic ? static_cast<int>(first("heteroskedastic")) : 0};
  return internal::cv_setting_text(best, 0, "win", !options.classification);
}

namespace {

SelectionCvSettings selection_settings(const ModelSpec& spec, const SelectionCvOptions& o, int num_chains) {
  SelectionCvSettings s;
  s.final = spec;
  s.final.settings.num_trees = o.num_trees_final;
  s.permuted = selecting_spec(spec, o.num_trees, num_chains);
  s.num_for_average = o.num_replicates;
  s.num_permuted = o.num_permutations;
  s.alpha = o.alpha;
  s.prob_rule = o.prob_rule;
  return s;
}

// The results of select_variables_cv(): the rule with the smallest error by fold (num_folds x 3) and what it selects from the proportions of all rows
Results chosen_by_cv(const SelectionCvOptions& o, const std::vector<int>& folds, const std::vector<double>& errors, const std::vector<double>& shares,
                     const std::vector<std::string>& names) {
  const int p = static_cast<int>(names.size());
  std::vector<double> by_rule = reduce_matrix(errors.data(), o.num_folds, 3, false, false, false);
  const std::size_t best = internal::increasing(by_rule)[0];
  const Selection selection = bart::select_variables(shares, p, o.alpha);
  std::vector<double> inclusion, chosen(static_cast<std::size_t>(p) * 3, 0.0);
  for (int j = 0; j < p; j++) {
    inclusion.push_back(shares[static_cast<std::size_t>(j) * (o.num_permutations + 1)]);
  }
  for (int rule = 0; rule < 3; rule++) {
    for (int j : selection.chosen[rule]) {
      chosen[static_cast<std::size_t>(rule) * p + j] = 1;
    }
  }
  std::vector<int> important = selection.chosen[best];
  std::sort(important.begin(), important.end(), [&](int a, int b) { return names[a] < names[b]; });
  return {cv_vector("folds", cv_doubles(folds)),
          {"error_by_method", errors, {o.num_folds, 3}},
          cv_vector("best_method", {static_cast<double>(best)}),
          cv_vector("important_vars_cv", cv_doubles(important)),
          cv_vector("inclusion", inclusion),
          {"chosen", chosen, {p, 3}}};
}

}  // namespace

Results select_variables_cv(const Table& data, const double* y, const FitOptions& options, const SelectionCvOptions& o, int num_threads,
                            const ShareDone& progress) {
  require(o.num_replicates >= 1 && o.num_permutations >= 1 && o.num_trees >= 1 && o.num_trees_final >= 1 && o.alpha >= 0 && o.alpha <= 1,
          "there must be a model to average, a permutation, a tree, and alpha between 0 and 1");
  require_prob_rule(o.prob_rule);
  const Problem problem(data, y, options, num_threads);
  CvOptions cv;
  cv.folds = o.folds;
  cv.num_folds = o.num_folds;
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  const SelectionCvSettings s = selection_settings(problem.spec, o, selecting_chains(options, num_threads));
  const Progress done = builds_of_runs(progress, (static_cast<double>(o.num_replicates) + o.num_permutations) * (o.num_folds + 1) + 3.0 * o.num_folds);
  const std::vector<double> errors = cross_validate_selection(s, problem.data, folds, o.num_folds, num_threads, done);
  return chosen_by_cv(o, folds, errors, permuted_inclusion_proportions(s.permuted, problem.data, o.num_replicates, o.num_permutations, num_threads, done),
                      problem.matrix.names);
}

// ---------------------------------------------------------------------------------------------------------------------
// The models whose sampler does more than the trees (bart_extended_models.hpp)

struct ExtendedModel::Data {
  StoredModel stored;  // the forest "model" is left empty: it is in trees
  BartModel trees;
  AugmentedFit fit;
  std::vector<std::string> labels, linear_names, groups;
  std::string group_name;
  bool censored = false, ordinal = false;
  double prob_rule = 0.5;
  Results fit_results;
  // for models of parts of the training data (check_subject()), only in the program that built the model: what it was fitted with, but the data
  struct Fitted {
    ExtendedFitOptions options;
    std::vector<double> y;
    std::vector<std::int32_t> level;
  };
  std::shared_ptr<const Fitted> fitted;

  explicit Data(BartModel t) : trees(std::move(t)) {}
};

namespace {

// The column of a table of that name
const Column& column_named(const Table& data, const std::string& name) {
  for (const Column& c : data.columns) {
    if (c.name == name) {
      return c;
    }
  }
  throw std::invalid_argument("the data have no column \"" + name + "\"");
}

std::vector<double> linear_columns(const Table& data, const std::vector<std::string>& names) {
  std::vector<double> out;
  for (const std::string& name : names) {
    const Column& c = column_named(data, name);
    require(c.numbers != nullptr, "the linear covariate \"" + name + "\" must be a column of numbers");
    for (int i = 0; i < data.num_rows; i++) {
      require(std::isfinite(c.numbers[i]), "the linear covariate \"" + name + "\" must not have missing or infinite values");
      out.push_back(c.numbers[i]);
    }
  }
  return out;
}

// The groups of the rows, -1 for one that is missing or that the training data did not have
std::vector<int> group_codes(const Table& data, const std::string& name, const std::vector<std::string>& groups) {
  const Column& c = column_named(data, name);
  require(c.codes != nullptr, "the column \"" + name + "\" of the random intercepts must be a factor");
  std::vector<int> of_level;
  for (const std::string& level : c.levels) {
    const auto found = std::find(groups.begin(), groups.end(), level);
    of_level.push_back(found == groups.end() ? -1 : static_cast<int>(found - groups.begin()));
  }
  std::vector<int> out;
  for (int i = 0; i < data.num_rows; i++) {
    require(c.codes[i] < static_cast<int>(c.levels.size()), "the factor \"" + name + "\" has a code beyond its levels");
    out.push_back(c.codes[i] < 0 ? -1 : of_level[static_cast<std::size_t>(c.codes[i])]);
  }
  return out;
}

// The columns that the trees split on: all but those named, and the options for them (weights and constraints are given for all columns)
Table without_columns(const Table& data, const std::vector<std::string>& names, FitOptions* options) {
  Table out;
  out.num_rows = data.num_rows;
  std::vector<int> new_number;
  std::vector<double> weights;
  require(options == nullptr || options->column_weights.empty() || options->column_weights.size() == data.columns.size(),
          "there must be one prior weight per column of the data");
  for (std::size_t j = 0; j < data.columns.size(); j++) {
    const bool left_out = std::find(names.begin(), names.end(), data.columns[j].name) != names.end();
    new_number.push_back(left_out ? -1 : static_cast<int>(out.columns.size()));
    if (!left_out) {
      out.columns.push_back(data.columns[j]);
      if (options != nullptr && !options->column_weights.empty()) {
        weights.push_back(options->column_weights[j]);
      }
    }
  }
  require(!out.columns.empty(), "there must be at least one predictor for the trees");
  if (options != nullptr) {
    options->column_weights = weights;
    for (std::vector<int>& group : options->interaction_constraints) {
      for (int& j : group) {
        require(j >= 0 && j < static_cast<int>(new_number.size()) && new_number[j] >= 0, "interaction_constraints names a column that the trees do not split on");
        j = new_number[j];
      }
    }
  }
  return out;
}

StoredForest second_forest(const StoredForest& first, ForestArrays arrays, int num_trees) {
  StoredForest f;
  f.num_trees = num_trees;
  f.num_samples = first.num_samples;
  f.num_chains = first.num_chains;
  f.has_seed = first.has_seed;
  f.seed = first.seed;
  f.y_min = -0.5;
  f.y_max = 0.5;
  f.features = first.features;
  f.forest = std::move(arrays);
  f.forest.leaf_y_avg.clear();
  return f;
}

NamedArray cv_matrix(const std::string& name, std::vector<double> v, int rows) {
  const int columns = rows > 0 ? static_cast<int>(v.size() / static_cast<std::size_t>(rows)) : 0;
  return {name, std::move(v), {rows, columns}};
}

void push_summary(Results& r, const std::string& name, const DrawSummary& s) {
  r.push_back(cv_vector(name + "_mean", s.mean));
  r.push_back(cv_vector(name + "_sd", s.sd));
  r.push_back(cv_vector(name + "_lower", s.lower));
  r.push_back(cv_vector(name + "_upper", s.upper));
}

std::vector<StoredColumn> columns_to_store(const std::vector<TrainingColumn>& columns) {
  std::vector<StoredColumn> out;
  for (const TrainingColumn& c : columns) {
    out.push_back({c.name, c.is_factor, c.levels});
  }
  return out;
}

double number_of(const StoredModel& m, const char* name, double otherwise) {
  const auto found = m.numbers.find(name);
  return found == m.numbers.end() || found->second.size() != 1 ? otherwise : found->second[0];
}
std::vector<std::string> texts_of(const StoredModel& m, const char* name) {
  const auto found = m.texts.find(name);
  return found == m.texts.end() ? std::vector<std::string>() : found->second;
}

std::vector<double> most_probable(const std::vector<double>& probs, int n, int K) {
  std::vector<double> out;
  for (int i = 0; i < n; i++) {
    int best = 0;
    for (int k = 1; k < K; k++) {
      best = probs[i + static_cast<std::size_t>(n) * k] > probs[i + static_cast<std::size_t>(n) * best] ? k : best;
    }
    out.push_back(best);
  }
  return out;
}

}  // namespace

static AugmentedPosterior extended_posterior(const ExtendedModel::Data& d, const Table& data, bool class_draws, int num_threads);
static std::vector<std::string> not_of_the_trees(const ExtendedModel::Data& d);

// A model of log(y) from a plain one that was fitted to log(y)
static ExtendedModel::Data model_of_log(BartModel fitted, const FitOptions& o, double prob_rule, int num_variance_trees) {
  ExtendedModel::Data d(std::move(fitted));
  const StoredForest forest = ModelAssembly::stored(d.trees);
  d.fit.log_response = true;
  d.fit.scale = forest.scale();
  d.fit.num_samples = forest.num_samples;
  d.fit.kept_sigsqs = forest.kept_sigsqs;
  d.prob_rule = prob_rule;
  StoredModel& s = d.stored;
  s.kind = augmented_kind(d.fit);
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators && o.use_missing_data;
  s.columns = columns_to_store(d.trees.columns());
  s.forests.emplace_back("model", StoredForest());
  store_augmented_fit(d.fit, s);
  s.numbers["num_variance_trees"] = {static_cast<double>(num_variance_trees)};
  s.numbers["prob_rule_class"] = {prob_rule};
  s.numbers["censored"] = {0.0};
  s.texts["pred_type"] = {"regression"};
  d.fit_results.push_back(cv_vector("in_sample_mean", ModelAssembly::in_sample(d.trees)));
  return d;
}

namespace {

// The data and settings of a model whose sampler does more than the trees, checked: the trees' in problem, the other parts in parts
struct ExtendedProblem {
  ExtendedFitOptions options;       // for the trees: the weights and constraints of their columns
  Augmentation parts;
  std::vector<std::string> groups;  // the names of the groups of the random intercepts
  std::unique_ptr<Problem> trees;

  ExtendedProblem(const Table& data, const double* y, const std::int32_t* level, const ExtendedFitOptions& given, int num_threads);
  OrdinalData ordinal() const { return {trees->data.x, parts}; }
  // The predictors and other parts that the columns of the data are, for the covariate test
  OrdinalColumns columns_of_data(const Table& data, const std::vector<int>& columns) const;
};

// What R's check_error_prior() refuses
void check_nonparametric_errors(const ExtendedFitOptions& given, bool ordinal) {
  if (!given.nonparametric_errors) {
    internal::refuse_nonparametric_errors(given);  // an error_prior without them
    return;
  }
  require(!given.classification && !ordinal, "nonparametric_errors needs a numeric response.");
  std::string refused;
  const auto refuse = [&](bool used, const char* what) {
    if (used) {
      refused += (refused.empty() ? "" : ", nor with ") + std::string(what);
    }
  };
  refuse(given.heteroskedastic, "heteroskedastic = TRUE (the mixture and s(x) would both give the scale of the errors)");
  refuse(!given.random_intercepts.empty(), "random_intercepts");
  refuse(!given.y_upper.empty(), "censored or y_upper");
  refuse(!std::isnan(given.quantile), "quantile (its errors are asymmetric Laplace)");
  refuse(given.log_response, "response_transform = \"log\" (the errors have t-like tails, so E(y | x) would be infinite)");
  refuse(given.num_warm_start > 0, "num_warm_start");
  require(refused.empty(), "nonparametric_errors = TRUE does not go with " + refused + ".");
  given.error_prior.check();
}

// Checks what does not need the columns. Whether the model has a part besides its trees; without one it must be a model of log(y)
bool has_extended_parts(const Table& data, const std::int32_t* level, const ExtendedFitOptions& given) {
  const bool ordinal = level != nullptr;
  require(data.num_rows > 0, "the data are empty");
  const bool has_parts = given.linear_covariates.size() + (given.random_intercepts.empty() ? 0 : 1) + given.y_upper.size() > 0 || given.heteroskedastic || ordinal ||
                         !std::isnan(given.quantile) || given.nonparametric_errors;
  check_quantile(given, given.classification || ordinal, !given.y_upper.empty(), given.heteroskedastic);
  check_nonparametric_errors(given, ordinal);
  require(has_parts || given.log_response,
          "none of the parts of an extended model is used: fit a plain model");
  require(given.num_variance_trees >= 1, "num_variance_trees must be at least 1");
  check_variance_forest(given, given.heteroskedastic);
  require(ordinal || given.ordinal_link == 0, "ordinal_link is for ordinal responses");
  require(given.ordinal_link == 0 || given.ordinal_link == 1, "ordinal_link must be 0 (probit) or 1 (cloglog)");
  require_prob_rule(given.prob_rule);
  if (given.log_response) {
    require(!given.classification && !ordinal, "response_transform = \"log\" is for regression: y must be numeric");
    require(given.y_upper.empty(), "response_transform = \"log\" does not support censored or y_upper: give log(y) (and log(y_upper)) as the response instead");
  }
  return has_parts;
}

ExtendedProblem::ExtendedProblem(const Table& data, const double* y, const std::int32_t* level, const ExtendedFitOptions& given, int num_threads)
    : options(given) {
  ExtendedFitOptions& o = options;
  Augmentation& a = parts;
  const bool ordinal = level != nullptr;
  const int n = data.num_rows;
  has_extended_parts(data, level, given);
  o.classification = o.classification || ordinal;
  o.log_response = false;  // the response below is log(y) then
  a.quantile = given.quantile;
  o.quantile = NaN;
  o.nonparametric_errors = false;  // they are in parts
  o.error_prior = ErrorPriorParts();
  std::vector<std::string> not_of_trees = given.linear_covariates;
  a.linear_x = linear_columns(data, given.linear_covariates);
  a.num_linear = static_cast<int>(given.linear_covariates.size());
  for (std::size_t j = 0; j < not_of_trees.size(); j++) {
    require(std::count(not_of_trees.begin(), not_of_trees.end(), not_of_trees[j]) == 1, "linear_covariates names a column twice");
  }
  if (!given.random_intercepts.empty()) {
    require(std::find(not_of_trees.begin(), not_of_trees.end(), given.random_intercepts) == not_of_trees.end(),
            "The column of the random intercepts cannot be a linear covariate too.");
    const Column& c = column_named(data, given.random_intercepts);
    require(c.codes != nullptr, "the column \"" + given.random_intercepts + "\" of the random intercepts must be a factor");
    std::vector<char> used(c.levels.size(), 0);
    for (int i = 0; i < n; i++) {
      require(c.codes[i] >= 0, "The groups of the random intercepts have missing values.");
      require(c.codes[i] < static_cast<int>(c.levels.size()), "the factor \"" + c.name + "\" has a code beyond its levels");
      used[static_cast<std::size_t>(c.codes[i])] = 1;
    }
    for (std::size_t l = 0; l < c.levels.size(); l++) {  // a level that no row has is no group
      if (used[l]) {
        groups.push_back(c.levels[l]);
      }
    }
    a.group = group_codes(data, given.random_intercepts, groups);
    a.num_groups = static_cast<int>(groups.size());
    not_of_trees.push_back(given.random_intercepts);
  }
  std::vector<double> response;
  if (ordinal) {
    const int K = static_cast<int>(given.labels.size());
    require(K >= 3, "an ordinal response needs the labels of at least 3 levels");
    require(given.y_upper.empty() && !given.heteroskedastic, "an ordinal model has neither censoring nor heteroskedastic noise");
    std::vector<char> seen(static_cast<std::size_t>(K), 0);
    for (int i = 0; i < n; i++) {
      require(level[i] >= 0 && level[i] < K, "the levels of the response must be 0, ..., the number of labels - 1");
      seen[static_cast<std::size_t>(level[i])] = 1;
      response.push_back(level[i] > 0 ? 1 : 0);
    }
    require(std::count(seen.begin(), seen.end(), 1) == K, "every level of an ordinal response must have a row");
    a.num_levels = K;
    a.level.assign(level, level + n);
    a.ordinal_link = given.ordinal_link;
    if (o.sample_k < 0) {  // as R: drawing k was studied for binary classification only
      o.sample_k = 0;
    }
  } else {
    require(y != nullptr, "there is no response");
    response = given.log_response ? log_of_response(y, n) : std::vector<double>(y, y + n);
    require(!o.classification || (given.y_upper.empty() && !given.heteroskedastic), "censoring and heteroskedastic noise are for regression");
    require(given.labels.empty() || (o.classification && given.labels.size() == 2), "labels are for an ordinal response, or the two classes of a classification");
  }
  if (!given.y_upper.empty()) {
    require(static_cast<int>(given.y_upper.size()) == n, "y_upper needs one value for every row");
    for (int i = 0; i < n; i++) {
      require(given.y_upper[i] >= response[i], "y_upper must not be below y");
    }
    a.upper = given.y_upper;
  }
  a.variance_trees = given.heteroskedastic ? given.num_variance_trees : 0;
  a.variance_prior_sd = given.variance_prior_sd;

  const Table of_trees = without_columns(data, not_of_trees, &o);
  trees = std::make_unique<Problem>(of_trees, response.data(), o, num_threads);
  if (given.nonparametric_errors) {
    const ErrorPriorParts& e = given.error_prior;
    const auto set = [](double& part, double value) { part = std::isnan(value) ? part : value; };
    a.errors.on = true;
    set(a.errors.nu, e.nu);
    set(a.errors.q, e.q);
    set(a.errors.mean_scale, e.mean_scale);
    set(a.errors.most_clusters, e.max_clusters);
    set(a.errors.power, e.power);
    set(a.errors.concentration, e.concentration);
    // the scale of the clusters' means, from the residuals of the regression behind sig_sq_est, as in R
    const ModelMatrix& m = trees->matrix;
    a.errors.largest_residual = largest_residual(Columns(m.x.data(), n, static_cast<int>(m.names.size())), trees->data.y, o.prior_variance.impute, o.prior_variance.s_sq_y);
  }
}

OrdinalColumns ExtendedProblem::columns_of_data(const Table& data, const std::vector<int>& columns) const {
  OrdinalColumns out;
  for (int c : columns) {
    require(c >= 0 && c < static_cast<int>(data.columns.size()), "there is no such column to permute");
    const std::string& name = data.columns[c].name;
    const auto linear = std::find(options.linear_covariates.begin(), options.linear_covariates.end(), name);
    if (linear != options.linear_covariates.end()) {
      out.linear.push_back(static_cast<int>(linear - options.linear_covariates.begin()));
    } else if (name == options.random_intercepts) {
      out.groups = true;
    } else {
      int among_trees = 0;
      for (int j = 0; j < c; j++) {
        const std::string& before = data.columns[j].name;
        among_trees += before != options.random_intercepts &&
                       std::find(options.linear_covariates.begin(), options.linear_covariates.end(), before) == options.linear_covariates.end();
      }
      for (int j : columns_of(trees->matrix, among_trees)) {
        out.predictors.push_back(j);
      }
    }
  }
  return out;
}

}  // namespace

// NaN for normal errors
static double mean_num_clusters(const ErrorDraws& errors) {
  const std::vector<double> k(errors.num_clusters.begin(), errors.num_clusters.end());
  return errors.any() ? reduce_matrix(k.data(), static_cast<int>(k.size()), 1, false, true, false)[0] : NaN;
}

// The options of the plain model of log(y) that a model of log(y) without other parts is
static FitOptions plain_of_log(const double* y, const ExtendedFitOptions& given) {
  require(y != nullptr, "there is no response");
  require(given.labels.empty(), "labels are for an ordinal response, or the two classes of a classification");
  FitOptions plain = given;
  plain.log_response = false;  // of log(y)
  return plain;
}

// The model of a problem made of the other arguments; none if it was stopped in the burn-in
static std::optional<ExtendedModel::Data> build_extended(ExtendedProblem& extended, const Table& data, const double* y, const std::int32_t* level,
                                                         const ExtendedFitOptions& given, int num_threads, const Course& course) {
  Problem& problem = *extended.trees;
  const ExtendedFitOptions& o = extended.options;
  const Augmentation& a = extended.parts;
  const bool ordinal = level != nullptr;
  const int n = data.num_rows;
  ModelSpec built;
  AugmentedModel m = build_augmented_model(problem.spec, a, problem.data.x, problem.data.y, problem.matrix.x.data(), num_threads, course.report, course.stop, &built);
  if (built.num_samples == 0) {
    return std::nullopt;
  }
  problem.spec = built;
  problem.spec.watch = nullptr;  // it was for this build only, not for those that the model's checks make
  const std::vector<double> in_sample = m.result.in_sample_mean;
  if (ordinal) {
    m.result.in_sample_mean.clear();  // a latent mean, which is not a prediction of the 0 / 1 response
  }
  ForestArrays variance = std::move(m.result.second_forest);
  ExtendedModel::Data d(ModelAssembly::make(problem, o, std::move(m.result), num_threads, course.seconds(), false, &data, !a.upper.empty(),
                                             ordinal || (given.linear_covariates.empty() && given.random_intercepts.empty() && a.upper.empty() && !given.nonparametric_errors),
                                             given.quantile, mean_num_clusters(m.fit.errors),
                                             given.heteroskedastic ? std::optional<VaryingNoise>({given.log_response, m.noise_sd}) : std::nullopt));
  d.fit = std::move(m.fit);
  d.fit.log_response = given.log_response;
  d.censored = !a.upper.empty();
  d.ordinal = ordinal;
  d.labels = o.classification && given.labels.empty() ? std::vector<std::string>{"1", "0"} : given.labels;
  d.linear_names = given.linear_covariates;
  d.group_name = given.random_intercepts;
  d.groups = extended.groups;
  d.prob_rule = given.prob_rule;
  StoredModel& s = d.stored;
  s.kind = augmented_kind(d.fit);
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators && o.use_missing_data;
  s.columns = columns_to_store(d.trees.columns());
  const StoredForest mean = ModelAssembly::stored(d.trees);
  s.forests.emplace_back("model", StoredForest());
  if (given.heteroskedastic) {
    s.forests.emplace_back("variance", second_forest(mean, std::move(variance), given.num_variance_trees));
  }
  store_augmented_fit(d.fit, s);
  s.numbers["num_variance_trees"] = {static_cast<double>(given.num_variance_trees)};
  if (given.heteroskedastic && given.variance_prior_sd != DEFAULT_VARIANCE_PRIOR_SD) {  // the default is not named, so that such files keep their bytes
    s.numbers["variance_prior_sd"] = {given.variance_prior_sd};
  }
  s.numbers["prob_rule_class"] = {given.prob_rule};
  s.numbers["censored"] = {d.censored ? 1.0 : 0.0};
  if (!std::isnan(given.quantile)) {
    s.numbers["k"] = {problem.spec.settings.k};
  }
  s.texts["pred_type"] = {ordinal ? "ordinal" : o.classification ? "classification" : "regression"};
  if (o.classification) {
    s.texts["y_levels"] = d.labels;
  }
  if (!d.linear_names.empty()) {
    s.texts["linear_names"] = d.linear_names;
  }
  if (!d.group_name.empty()) {
    s.texts["group_name"] = {d.group_name};
    s.texts["group_levels"] = d.groups;
  }
  d.fit_results.push_back(cv_vector("in_sample_mean", in_sample));
  if (!std::isnan(given.quantile)) {
    const QuantileFitErrors e = quantile_fit_errors(y, in_sample.data(), n, given.quantile);
    d.fit_results.push_back(cv_vector("check_loss", {e.check_loss}));
    d.fit_results.push_back(cv_vector("PseudoR1", {e.pseudo_r1}));
    d.fit_results.push_back(cv_vector("share_below", {e.share_below}));
  }
  if (ordinal) {
    const int K = a.num_levels;
    const std::vector<double> probs = extended_posterior(d, data, false, num_threads).class_probs;
    const std::vector<double> best = most_probable(probs, n, K);
    double wrong = 0;
    for (int i = 0; i < n; i++) {
      wrong += best[i] != level[i];
    }
    d.fit_results.push_back(cv_matrix("class_probs", probs, n));
    d.fit_results.push_back(cv_vector("class", best));
    d.fit_results.push_back(cv_vector("misclassification_error", {wrong / n}));
  }
  return d;
}

static ExtendedModel::Data fit_extended(const Table& data, const double* y, const std::int32_t* level, const ExtendedFitOptions& given, int num_threads,
                                        const ShareDone& progress) {
  const auto start = std::chrono::steady_clock::now();
  if (!has_extended_parts(data, level, given)) {
    const FitOptions plain = plain_of_log(y, given);
    return model_of_log(BartModel::fit(data, log_of_response(y, data.num_rows).data(), plain, num_threads, progress), plain, given.prob_rule, given.num_variance_trees);
  }
  ExtendedProblem extended(data, y, level, given, num_threads);
  return *build_extended(extended, data, y, level, given, num_threads, {start, iterations_done(progress, extended.trees->spec)});
}

ExtendedModel ExtendedModel::fit(const Table& data, const double* y, const ExtendedFitOptions& options, int num_threads, const ShareDone& progress) {
  Data d = fit_extended(data, y, nullptr, options, num_threads, progress);
  d.fitted = std::make_shared<const Data::Fitted>(Data::Fitted{options, std::vector<double>(y, y + data.num_rows), {}});
  return ExtendedModel(std::make_shared<const Data>(std::move(d)));
}

ExtendedModel ExtendedModel::fit_ordinal(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_threads,
                                         const ShareDone& progress) {
  require(level != nullptr, "there is no response");
  Data d = fit_extended(data, nullptr, level, options, num_threads, progress);
  d.fitted = std::make_shared<const Data::Fitted>(Data::Fitted{options, {}, std::vector<std::int32_t>(level, level + data.num_rows)});
  return ExtendedModel(std::make_shared<const Data>(std::move(d)));
}

// ---- Many ordinal models (bart_ordinal.h)

namespace {

ExtendedProblem ordinal_problem(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_threads) {
  require(level != nullptr, "there is no response");
  return ExtendedProblem(data, nullptr, level, options, num_threads);
}

OrdinalLoss ordinal_loss(CvLoss loss) {
  return loss == CvLoss::ranked_probability_score ? OrdinalLoss::ranked_probability_score : loss == CvLoss::brier ? OrdinalLoss::brier
         : loss == CvLoss::log ? OrdinalLoss::log : OrdinalLoss::misclassified;
}

// The grid of bartMachineCV() for an ordinal model: that of a classification, without a k for the cloglog link
internal::CvGrid ordinal_grid(const CvOptions& cv, const ExtendedFitOptions& options) {
  require(options.ordinal_link != 1 || cv.k_cvs.size() <= 1, "k has no effect with the cloglog link: leave k_cvs out");
  require(options.ordinal_link != 1 || cv.sample_k_cvs.empty(), "k has no effect with the cloglog link: leave sample_k_cvs out");
  FitOptions o = options;
  o.classification = true;
  return internal::cv_grid(cv, o, true, options.ordinal_link == 1 || options.sample_k == 1, false);
}

}  // namespace

Results ordinal_k_fold_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const Grid& grid, const std::vector<int>& fold,
                          int num_folds, CvLoss loss, int num_threads, const ShareDone& progress) {
  require(data.num_rows > 0, "the data are empty");
  require(grid.num_points >= 1, "the grid has no points");
  require(grid.nu.empty() && grid.q.empty(), "an ordinal model has no nu and q");
  require(loss != CvLoss::rmse && loss != CvLoss::log_density, "the RMSE and the log density are losses for regression");
  CvOptions cv;
  cv.folds = fold;
  cv.num_folds = num_folds;
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  const ExtendedProblem problem = ordinal_problem(data, level, options, num_threads);
  const int n = data.num_rows, P = grid.num_points, K = problem.parts.num_levels;
  std::vector<OrdinalGridPoint> points;
  for (int g = 0; g < P; g++) {
    const auto of = [&](const auto& values, auto otherwise) {
      require(values.empty() || static_cast<int>(values.size()) == P, "the parts of the grid have different lengths");
      return values.empty() ? otherwise : values[g];
    };
    Options o;
    o.k = of(grid.k, options.k);
    o.alpha = of(grid.alpha, options.alpha);
    o.num_trees = of(grid.num_trees, options.num_trees);
    check(o);
    points.push_back({o.k, o.alpha, o.num_trees});
  }
  std::vector<double> prob = ordinal_cross_validate(problem.trees->spec, problem.ordinal(), folds, num_folds, points, num_threads,
                                                    builds_done(progress, num_folds * P));
  std::vector<double> y_hat, k, alpha, num_trees, confusion, misclassified, score, brier, log_loss, error;
  for (int g = 0; g < P; g++) {
    const std::vector<double> at(prob.begin() + static_cast<std::ptrdiff_t>(g) * n * K, prob.begin() + static_cast<std::ptrdiff_t>(g + 1) * n * K);
    const std::vector<double> best = most_probable(at, n, K);
    y_hat.insert(y_hat.end(), best.begin(), best.end());
    k.push_back(points[g].k);
    alpha.push_back(points[g].alpha);
    num_trees.push_back(points[g].num_trees);
    const OrdinalErrors e = ordinal_errors(level, at.data(), n, K);
    score.push_back(e.ranked_probability_score);
    brier.push_back(e.brier);
    log_loss.push_back(e.log_loss);
    error.push_back(loss_of(e, ordinal_loss(loss)));
    misclassified.push_back(internal::round_share(e.misclassified));
    // as R's multiclass_errors(): the counts, and the shares of errors of every row and column
    const std::vector<int> counts = multiclass_errors(level, at.data(), n, K).counts;
    const auto count = [&](int actual, int predicted) { return static_cast<double>(counts[actual + static_cast<std::size_t>(K) * predicted]); };
    for (int predicted = 0; predicted <= K; predicted++) {
      for (int actual = 0; actual <= K; actual++) {
        if (predicted == K && actual == K) {
          confusion.push_back(misclassified.back());
          continue;
        }
        if (predicted < K && actual < K) {
          confusion.push_back(count(actual, predicted));
          continue;
        }
        double total = 0;
        for (int j = 0; j < K; j++) {
          total += predicted == K ? count(actual, j) : count(j, predicted);
        }
        const int right = std::min(actual, predicted);
        confusion.push_back(internal::round_share(1 - count(right, right) / std::max(total, 1.0)));
      }
    }
  }
  const std::size_t best = internal::increasing(error)[0];
  return {cv_vector("folds", cv_doubles(folds)),
          {"phat", std::move(prob), {n, K * P}},
          {"y_hat", std::move(y_hat), {n, P}},
          cv_vector("k", k),
          cv_vector("alpha", alpha),
          cv_vector("num_trees", num_trees),
          {"confusion_matrix", confusion, {K + 1, (K + 1) * P}},
          cv_vector("misclassification_error", misclassified),
          cv_vector("ranked_probability_score", score),
          cv_vector("brier_score", brier),
          cv_vector("log_loss", log_loss),
          cv_vector("best", {std::isnan(error[best]) ? NaN : static_cast<double>(best)}),
          cv_vector("oos_error", error)};
}

static Tuned tune_ordinal(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads,
                          const ShareDone& progress, const Ready& ready = nullptr) {
  const internal::CvGrid grid = ordinal_grid(cv, options);
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  const int n = data.num_rows;
  const auto problem_at = [&](std::size_t start) {
    ExtendedProblem problem = ordinal_problem(data, level, options_at(options, grid, start), num_threads);
    ModelSpec spec = problem.trees->spec;
    shorten(spec, cv.cv_chain_share);
    if (ready) {
      ready();
    }
    return std::make_pair(std::move(problem), std::move(spec));
  };
  return tune(cv, grid, folds, progress, [&](std::size_t start, std::size_t count, const Progress& done) {
    const auto [problem, spec] = problem_at(start);
    std::vector<OrdinalGridPoint> points;
    for (std::size_t g = start; g < start + count; g++) {
      points.push_back({grid.k[g], grid.alpha[g], grid.num_trees[g]});
    }
    const std::vector<double> prob = ordinal_cross_validate(spec, problem.ordinal(), folds, cv.num_folds, points, num_threads, done);
    const int K = problem.parts.num_levels;
    std::vector<double> errors;
    for (std::size_t g = 0; g < count; g++) {
      errors.push_back(loss_of(ordinal_errors(level, prob.data() + g * static_cast<std::size_t>(n) * K, n, K), ordinal_loss(cv.loss)));
    }
    return errors;
  }, [&](std::size_t start, std::size_t count, int budget, const Progress& done) {
    const auto [problem, spec] = problem_at(start);
    return ordinal_search_hyperparameters(spec, problem.ordinal(), folds, cv.num_folds, ranges_of(grid, start, count), method_of(cv.search), budget, ordinal_loss(cv.loss),
                                          options.has_seed ? options.seed : fresh_seed(), num_threads, done);
  });
}

OrdinalCvModel fit_ordinal_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads,
                              const ShareDone& progress) {
  Tuned best = tune_ordinal(data, level, options, cv, num_threads, progress);
  ExtendedFitOptions chosen = options;
  best.set(chosen);
  ExtendedModel model = ExtendedModel::fit_ordinal(data, level, chosen, num_threads, rest_of(progress, best.share_of_cv));
  return {std::move(model), std::move(chosen), std::move(best.stats)};
}

std::string ordinal_cv_message(const ExtendedFitOptions& options, const CvOptions& cv, const Results* stats) {
  const internal::CvGrid grid = ordinal_grid(cv, options);
  FitOptions o = options;
  o.classification = true;
  o.sample_k = options.ordinal_link == 1 || options.sample_k == 1 ? 1 : 0;  // whether k has one value by default
  return stats == nullptr ? cv_try_messages(o, cv) : cv_win_message(o, cv, *stats);
}

PermutationTest ordinal_permutation_test(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const std::vector<int>& columns,
                                         int num_permutations, int num_threads, const ShareDone& progress, int stop_after) {
  require(num_permutations >= 1, "there must be at least one permutation");
  require(stop_after >= 0, "stop_after must not be negative");
  const ExtendedProblem problem = ordinal_problem(data, level, options, num_threads);
  const OrdinalColumns permuted = problem.columns_of_data(data, columns);
  const Problem& trees = *problem.trees;
  const Augmentation& a = problem.parts;
  const AugmentedModel model = build_augmented_model(trees.spec, a, trees.data.x, trees.data.y, nullptr, num_threads, nullptr);
  const int n = data.num_rows;
  const AugmentedPosterior post = augmented_posterior(model.result.view(trees.spec, trees.data.x->p()), nullptr, model.fit, trees.matrix.x.data(), n,
                                                      a.linear_x.data(), a.group.empty() ? nullptr : a.group.data(), false, num_threads);
  PermutationTest out;
  out.fit = ordinal_errors(level, post.class_probs.data(), n, a.num_levels).ranked_probability_score;
  out.permuted_fits = ordinal_permuted_losses(trees.spec, problem.ordinal(), permuted, num_permutations, num_threads, builds_done(progress, num_permutations),
                                              stop_after, out.fit);
  const auto at_least_as_good = std::count_if(out.permuted_fits.begin(), out.permuted_fits.end(), [&](double v) { return v <= out.fit; });
  out.p_value = static_cast<double>(at_least_as_good + 1) / (static_cast<double>(out.permuted_fits.size()) + 1);
  return out;
}

std::vector<std::string> ordinal_features_of(const Table& data, const ExtendedFitOptions& options) {
  std::vector<std::string> others = options.linear_covariates;
  if (!options.random_intercepts.empty()) {
    others.push_back(options.random_intercepts);
  }
  return features_of(without_columns(data, others, nullptr), options);
}

std::vector<double> ordinal_replicate_inclusion(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_replicates,
                                                bool count_trees, int num_threads, const ShareDone& progress) {
  require(num_replicates >= 1, "there must be at least one model");
  const ExtendedProblem problem = ordinal_problem(data, level, options, num_threads);
  return bart::ordinal_replicate_inclusion(problem.trees->spec, problem.ordinal(), num_replicates, count_trees, num_threads,
                                           builds_done(progress, num_replicates));
}

Interactions ordinal_replicate_interactions(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_replicates, int num_threads,
                                            const ShareDone& progress) {
  require(num_replicates >= 1, "there must be at least one model");
  const ExtendedProblem problem = ordinal_problem(data, level, options, num_threads);
  const std::vector<int> counts = bart::ordinal_replicate_interactions(problem.trees->spec, problem.ordinal(), num_replicates, num_threads,
                                                                       builds_done(progress, num_replicates));
  InteractionSummary s = summarize_interactions(counts.data(), problem.trees->data.x->p(), num_replicates);
  return {std::move(s.mean), std::move(s.sd)};
}

SelectedVariables ordinal_select_variables(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_replicates,
                                           int num_permutations, int num_trees, double alpha, int num_threads, const ShareDone& progress) {
  require(num_replicates >= 1 && num_permutations >= 2 && num_trees >= 1 && alpha > 0 && alpha < 1,
          "there must be a model to average, two permutations, a tree, and alpha between 0 and 1");
  const ExtendedProblem problem = ordinal_problem(data, level, options, num_threads);
  return selected_from(problem.trees->matrix.names,
                       ordinal_permuted_inclusion(selecting_spec(problem.trees->spec, num_trees, std::max(1, num_threads)), problem.ordinal(), num_replicates,
                                                  num_permutations, num_threads, builds_done(progress, num_replicates + num_permutations)),
                       alpha);
}

Results ordinal_select_variables_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const SelectionCvOptions& o,
                                    int num_threads, const ShareDone& progress) {
  require(o.num_replicates >= 1 && o.num_permutations >= 1 && o.num_trees >= 1 && o.num_trees_final >= 1 && o.alpha >= 0 && o.alpha <= 1,
          "there must be a model to average, a permutation, a tree, and alpha between 0 and 1");
  const ExtendedProblem problem = ordinal_problem(data, level, options, num_threads);
  CvOptions cv;
  cv.folds = o.folds;
  cv.num_folds = o.num_folds;
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  const SelectionCvSettings s = selection_settings(problem.trees->spec, o, std::max(1, num_threads));
  const Progress done = builds_of_runs(progress, (static_cast<double>(o.num_replicates) + o.num_permutations) * (o.num_folds + 1) + 3.0 * o.num_folds);
  const std::vector<double> errors = ordinal_cross_validate_selection(s, problem.ordinal(), folds, o.num_folds, num_threads, done);
  return chosen_by_cv(o, folds, errors, ordinal_permuted_inclusion(s.permuted, problem.ordinal(), o.num_replicates, o.num_permutations, num_threads, done),
                      problem.trees->matrix.names);
}

Results ExtendedModel::partial_dependence(const Table& data, int feature, const std::vector<double>& values, int num_threads) const {
  const Data& d = *data_;
  require(d.ordinal, "this partial dependence is of an ordinal model");
  const std::vector<std::string>& names = d.trees.features();
  const int p = static_cast<int>(names.size());
  require(feature >= 0 && feature < p + d.fit.num_linear && !values.empty(), "there is no such feature, or no value");
  require(data.num_rows > 0, "the data are empty");
  const std::vector<double> linear = linear_columns(data, d.linear_names);
  const std::vector<int> group = d.group_name.empty() ? std::vector<int>() : group_codes(data, d.group_name, d.groups);
  const std::vector<double> x = ModelAssembly::encode(d.trees, without_columns(data, not_of_the_trees(d), nullptr));
  std::vector<int> zeroed;
  for (int j = 0; feature < p && j < p; j++) {
    if (names[j] == "M_" + names[feature]) {
      zeroed.push_back(j);
    }
  }
  OrdinalPartialDependence r = ordinal_partial_dependence(ModelAssembly::view(d.trees), d.fit, x.data(), data.num_rows, linear.data(),
                                                          group.empty() ? nullptr : group.data(), feature < p ? feature : -1, feature < p ? -1 : feature - p,
                                                          zeroed, values, 1, 0, num_threads);
  const int num_values = static_cast<int>(values.size());
  return {cv_matrix("averages", std::move(r.probabilities), num_values), cv_matrix("latent", std::move(r.latent), num_values)};
}

std::vector<unsigned char> ExtendedModel::serialize() const {
  StoredModel s = data_->stored;
  s.forests.at(0).second = ModelAssembly::stored(data_->trees);
  return serialize_model(s);
}

ExtendedModel ExtendedModel::deserialize(const unsigned char* bytes, std::size_t size) {
  require(bytes != nullptr, "this is not a file of a bartMachine model");
  StoredModel s = deserialize_model(bytes, size);
  const int kind = static_cast<int>(s.kind);
  require(kind == KIND_CENSORED || kind == KIND_LOG_RESPONSE || kind == KIND_QUANTILE || kind == KIND_NONPARAMETRIC_ERRORS || (kind >= KIND_LINEAR_PART && kind <= KIND_HETEROSKEDASTIC), "the file holds another kind of model, not an extended one");
  const bool censored = number_of(s, "censored", 0) == 1;
  AugmentedFit fit = augmented_fit_of(s, "model");
  Data d(ModelAssembly::of_stored(s.forest("model"), s.columns, s.use_missing_data, s.missing_indicators, censored,
                                  fit.num_levels > 0 || (fit.num_linear == 0 && fit.num_groups == 0 && !censored && !fit.errors.any()), fit.quantile,
                                  number_of(s, "k", NaN), mean_num_clusters(fit.errors),
                                  fit.heteroskedastic ? std::optional<VaryingNoise>({fit.log_response, {}}) : std::nullopt));
  d.fit = std::move(fit);
  d.ordinal = d.fit.num_levels > 0;
  d.censored = censored;
  d.prob_rule = number_of(s, "prob_rule_class", 0.5);
  d.labels = texts_of(s, "y_levels");
  d.linear_names = texts_of(s, "linear_names");
  d.groups = texts_of(s, "group_levels");
  const std::vector<std::string> name = texts_of(s, "group_name");
  d.group_name = name.empty() ? "" : name[0];
  // what the predictions index with must fit the names
  require(static_cast<int>(d.linear_names.size()) == d.fit.num_linear && static_cast<int>(d.groups.size()) == d.fit.num_groups &&
              (d.fit.num_groups == 0) == d.group_name.empty() && (!d.ordinal || static_cast<int>(d.labels.size()) == d.fit.num_levels) &&
              (!d.fit.heteroskedastic || s.has_forest("variance")),
          "the parts of the model in the file do not fit each other");
  s.forests.at(0).second = StoredForest();
  require(s.forests.at(0).first == "model", "the first forest of the file is not that of the model");
  d.stored = std::move(s);
  return ExtendedModel(std::make_shared<const Data>(std::move(d)));
}

int ExtendedModel::kind() const { return static_cast<int>(data_->stored.kind); }
bool ExtendedModel::classification() const { return data_->fit.scale.classification && !data_->ordinal; }
bool ExtendedModel::ordinal() const { return data_->ordinal; }
bool ExtendedModel::censored() const { return data_->censored; }
bool ExtendedModel::heteroskedastic() const { return data_->fit.heteroskedastic; }
bool ExtendedModel::log_response() const { return data_->fit.log_response; }
double ExtendedModel::quantile() const { return data_->fit.quantile; }
double ExtendedModel::prior_k() const { return number_of(data_->stored, "k", NaN); }
bool ExtendedModel::nonparametric_errors() const { return data_->fit.errors.any(); }
int ExtendedModel::num_samples() const { return data_->fit.num_samples; }
const std::vector<std::string>& ExtendedModel::labels() const { return data_->labels; }
const std::vector<std::string>& ExtendedModel::linear_covariates() const { return data_->linear_names; }
const std::string& ExtendedModel::random_intercepts() const { return data_->group_name; }
const std::vector<std::string>& ExtendedModel::groups() const { return data_->groups; }
const BartModel& ExtendedModel::trees() const { return data_->trees; }
const Results& ExtendedModel::fit_results() const { return data_->fit_results; }

static std::vector<std::string> not_of_the_trees(const ExtendedModel::Data& d) {
  std::vector<std::string> out = d.linear_names;
  if (!d.group_name.empty()) {
    out.push_back(d.group_name);
  }
  return out;
}

static AugmentedPosterior extended_posterior(const ExtendedModel::Data& d, const Table& data, bool class_draws, int num_threads) {
  require(data.num_rows > 0, "the data are empty");
  const std::vector<double> linear = linear_columns(data, d.linear_names);
  const std::vector<int> group = d.group_name.empty() ? std::vector<int>() : group_codes(data, d.group_name, d.groups);
  const std::vector<double> x = ModelAssembly::encode(d.trees, without_columns(data, not_of_the_trees(d), nullptr));
  const bool with_variance = d.fit.heteroskedastic;
  const ForestView variance = with_variance ? d.stored.forest("variance").view() : ForestView{};
  return augmented_posterior(ModelAssembly::view(d.trees), with_variance ? &variance : nullptr, d.fit, x.data(), data.num_rows, linear.data(),
                             group.empty() ? nullptr : group.data(), class_draws, num_threads);
}

std::vector<double> ExtendedModel::log_density(const Table& data, const double* y, int num_threads) const {
  const Data& d = *data_;
  require(!classification() && !d.ordinal && !d.censored && std::isnan(d.fit.quantile) && !d.fit.errors.any(), "the log density is for a regression with normal errors");
  require(y != nullptr, "there is no response");
  const AugmentedPosterior p = extended_posterior(d, data, false, num_threads);
  const std::vector<double> modelled = d.fit.log_response ? log_of_response(y, p.n) : std::vector<double>(y, y + p.n);
  std::vector<double> out = normal_scores(p.draws, p.noise_variance, modelled, {}, p.num_samples, num_threads).ln_density;
  for (int i = 0; d.fit.log_response && i < p.n; i++) {
    out[static_cast<std::size_t>(i)] -= modelled[static_cast<std::size_t>(i)];
  }
  return out;
}

Results ExtendedModel::predict(const Table& data, double conf_level, bool keep_draws, int num_threads, SummarizePosteriorVia via) const {
  const Data& d = *data_;
  const PosteriorSummary summary = summary_of(via);
  const bool regression = !classification() && !d.ordinal;
  require(regression || summary == PosteriorSummary::mean, ONLY_MEANS);
  require(conf_level >= 0 && conf_level <= 1, "conf_level must be between 0 and 1");
  AugmentedPosterior p = extended_posterior(d, data, keep_draws && d.ordinal, num_threads);
  if (!std::isnan(d.fit.quantile)) {
    p.noise_variance.clear();  // that of the working errors, not of y
  }
  const int n = p.n, S = p.num_samples;
  std::vector<double> of_response;
  if (!p.noise_variance.empty()) {
    if (d.fit.log_response && !d.fit.heteroskedastic && d.fit.num_groups == 0 && d.fit.num_linear == 0) {  // as the model of log(y) that it is
      of_response.resize(static_cast<std::size_t>(n) * 2);
      d.trees.prediction_intervals(data, conf_level, 0, num_threads, of_response.data());
    } else {
      of_response = response_intervals(d.fit, p, conf_level, num_threads);
    }
  }
  if (d.fit.log_response) {
    exp_in_place(of_response.data(), of_response.size());
    to_response_means(p.draws.data(), n, S, p.noise_variance.data(), false);
    p.mean = reduce_matrix(p.draws.data(), n, S, true, true, false);
  }
  std::vector<double> ends(static_cast<std::size_t>(n) * 2);
  bart::credible_intervals(draws_in_matrix(p.draws.data(), n, S), n, S, conf_level, num_threads, ends.data());
  Results r = {cv_vector("mean", p.mean), cv_vector("lower", std::vector<double>(ends.begin(), ends.begin() + n)),
               cv_vector("upper", std::vector<double>(ends.begin() + n, ends.end()))};
  if (!p.noise_variance.empty()) {
    r.push_back(cv_vector("prediction_lower", std::vector<double>(of_response.begin(), of_response.begin() + n)));
    r.push_back(cv_vector("prediction_upper", std::vector<double>(of_response.begin() + n, of_response.end())));
    r.push_back(cv_vector("sd_mean", p.noise_sd_mean));
  }
  if (regression) {
    std::vector<double> y_hat = p.mean;
    if (summary != PosteriorSummary::mean) {
      summarize_draws(draws_in_matrix(p.draws.data(), n, S), n, S, summary, num_threads, y_hat.data());
    }
    r.push_back(cv_vector("y_hat", std::move(y_hat)));
    if (d.fit.log_response && summary == PosteriorSummary::mean) {
      r.push_back(cv_vector("unreliable_means", {static_cast<double>(count_unreliable_means(p.draws.data(), n, S, num_threads))}));
    }
  }
  if (d.ordinal) {
    r.push_back(cv_matrix("class_probs", p.class_probs, n));
    r.push_back(cv_vector("class", most_probable(p.class_probs, n, d.fit.num_levels)));
  }
  if (keep_draws) {
    r.push_back(cv_matrix("draws", std::move(p.draws), n));
    if (!p.noise_variance.empty()) {
      for (double& v : p.noise_variance) {
        v = std::sqrt(v);
      }
      r.push_back(cv_matrix("sd_draws", std::move(p.noise_variance), n));
    }
    if (d.ordinal) {
      r.push_back(cv_matrix("class_draws", std::move(p.class_draws), n));
    }
  }
  return r;
}

// f(x) of the whole model on the scale on which it was fitted: of log(y) for a model of log(y), the latent mean for an ordinal one
static std::function<std::vector<double>(const Table&)> draws_of_f(const ExtendedModel::Data& d, int num_threads) {
  return [&d, num_threads](const Table& at) { return extended_posterior(d, at, false, num_threads).draws; };
}

Results ExtendedModel::convergence_diagnostics(const Table* training, const ConvergenceOptions& o, int num_threads) const {
  const Data& d = *data_;
  Results r = ModelAssembly::convergence_with_f(d.trees, training, o, classification(), draws_of_f(d, num_threads),
                                                d.fit.num_groups > 0 ? linear_part_draws(d.fit).tau_sq : std::vector<double>());
  r.push_back(cv_vector("log_response", {d.fit.log_response ? 1.0 : 0.0}));
  return r;
}

Results ExtendedModel::linear_part() const {
  const Data& d = *data_;
  require(d.fit.num_linear > 0 || d.fit.num_groups > 0, "This model has neither a linear part nor random intercepts.");
  LinearPartDraws draws = linear_part_draws(d.fit);
  Results r;
  if (d.fit.num_linear > 0) {
    r.push_back(cv_matrix("beta", std::move(draws.beta), d.fit.num_samples));
  }
  if (d.fit.num_groups > 0) {
    r.push_back(cv_matrix("random_intercepts", std::move(draws.intercepts), d.fit.num_samples));
    r.push_back(cv_vector("tau_sq", std::move(draws.tau_sq)));
  }
  return r;
}

Results ExtendedModel::cutpoints() const {
  require(data_->ordinal, "This model is not an ordinal model.");
  return {cv_matrix("cutpoints", cutpoint_draws(data_->fit), data_->fit.num_samples)};
}

Results ExtendedModel::error_density(const std::vector<double>& grid, double conf_level, int num_threads) const {
  const AugmentedFit& fit = data_->fit;
  require(fit.errors.any(), "This model was not built with nonparametric_errors = TRUE.");
  require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  require(std::all_of(grid.begin(), grid.end(), [](double v) { return std::isfinite(v); }), "the points of the grid must be finite numbers");
  ErrorDensity e = bart::error_density(fit.errors, grid, fit.scale.y_max - fit.scale.y_min, conf_level, num_threads);
  const int points = static_cast<int>(e.grid.size());
  return {cv_vector("grid", std::move(e.grid)), cv_vector("density", std::move(e.mean)), cv_matrix("intervals", std::move(e.intervals), points),
          cv_matrix("density_posterior_samples", std::move(e.draws), points),
          cv_vector("num_clusters", std::vector<double>(fit.errors.num_clusters.begin(), fit.errors.num_clusters.end())),
          cv_vector("concentration", fit.errors.concentration)};
}

Results ExtendedModel::aft_survival(const Table& data, const std::vector<double>& times, bool log_scale, double horizon, double conf_level, bool keep_draws,
                                    int num_threads) const {
  const Data& d = *data_;
  require(d.censored, "survival curves of this kind need a regression model fitted with censoring (y_upper)");
  require(conf_level >= 0 && conf_level <= 1, "conf_level must be between 0 and 1");
  require(!times.empty() && std::isfinite(times[0]) && (!log_scale || times[0] > 0), "there must be times, positive with log_scale");
  for (std::size_t k = 1; k < times.size(); k++) {
    require(std::isfinite(times[k]) && times[k] > times[k - 1], "the times must increase");
  }
  require(std::isnan(horizon) || horizon > 0, "the horizon must be positive");
  const AugmentedPosterior p = extended_posterior(d, data, false, num_threads);
  const int K = static_cast<int>(times.size()), G = p.num_samples;
  EventCurves c = aft_curves(p.draws, p.noise_variance, p.n, G, times, log_scale, horizon, conf_level, num_threads);
  Results r = {cv_vector("times", times), cv_matrix("survival_mean", c.survival_mean, K), cv_matrix("survival_lower", c.survival_lower, K),
               cv_matrix("survival_upper", c.survival_upper, K), cv_vector("median_estimate", c.median_estimate), cv_vector("median_lower", c.median_lower),
               cv_vector("median_upper", c.median_upper)};
  push_summary(r, "rmst", summarize_rows(c.rmst, p.n, G, conf_level, num_threads));
  push_summary(r, "average_rmst", summarize_rows(c.average_rmst, 1, G, conf_level));
  r.push_back(cv_vector("rmst_horizon", {std::isnan(horizon) ? times.back() : horizon}));
  const DrawSummary average = summarize_rows(c.average_survival, K, G, conf_level);
  r.push_back(cv_vector("average_survival_mean", average.mean));
  r.push_back(cv_vector("average_survival_lower", average.lower));
  r.push_back(cv_vector("average_survival_upper", average.upper));
  if (keep_draws) {
    r.push_back(cv_matrix("median", std::move(c.median), p.n));
    r.push_back(cv_matrix("rmst", std::move(c.rmst), p.n));
  }
  return r;
}

// The variance_prior_sd of a heteroskedastic model that has another than the default; else NaN
static double own_variance_prior_sd(const ExtendedModel::Data& d) {
  const auto sd = d.stored.numbers.find("variance_prior_sd");
  return sd == d.stored.numbers.end() ? NaN : sd->second[0];
}

std::string ExtendedModel::summary(const std::string& version) const {
  const Data& d = *data_;
  const std::string hint = d.censored ? "" : !std::isnan(d.fit.quantile) ? "\nheld-out check loss: bart_predict_for_test_data(), or k_fold_cv()\n"
                                             : internal::held_out_hint(d.ordinal || (d.linear_names.empty() && d.group_name.empty() && !d.fit.errors.any()));
  if (!d.ordinal) {
    std::string text = ModelAssembly::summary_with_f(d.trees, version, classification() ? d.labels : std::vector<std::string>(), d.prob_rule,
                                                     draws_of_f(d, ModelAssembly::num_threads(d.trees)));
    const std::string of_trees = internal::held_out_hint(true);
    text.replace(text.rfind(of_trees), of_trees.size(), hint);
    if (const double sd = own_variance_prior_sd(d); !std::isnan(sd)) {
      text.insert(text.find("\n\n") + 2, "Prior of the noise: standard deviation of log s^2(x) = " + r_cat(sd) + " \n");
    }
    if (d.fit.log_response) {  // after the title and the empty line below it
      text.insert(text.find("\n\n") + 2, "Model of log(y): predictions are on the scale of y, the statistics below on that of log(y)\n");
    }
    if (!std::isnan(d.fit.quantile)) {
      const double k = prior_k();
      text.insert(text.find("\n\n") + 2, "Model of the " + r_cat(d.fit.quantile) + " quantile of y " + (std::isnan(k) ? "" : "with k = " + r_text(k) + " ") +
                                             "\nsigsq is the variance of its asymmetric Laplace errors\n");
    }
    return text;
  }
  std::string out = ModelAssembly::summary_of_build(d.trees, version, "ordinal");
  if (!d.fit_results.empty()) {
    out += "\nin-sample misclassification error (most probable level): " + r_cat(r_round(find(d.fit_results, "misclassification_error").values[0], 4)) + " \n";
  }
  return out + hint + "\n";
}

ExtendedCvModel fit_extended_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads, const ShareDone& progress) {
  refuse_quantile_in_cv(options);
  require(options.log_response, "none of the parts that are cross-validated is used: this is for response_transform = \"log\"");
  require(!options.classification, "response_transform = \"log\" is for regression: y must be numeric");
  require(y != nullptr && data.num_rows > 0, "there is no response");
  ExtendedFitOptions o;
  static_cast<FitOptions&>(o) = options;
  RegressionCvModel m = fit_regression_cv(data, y, o, cv, num_threads, progress);
  return {std::move(*m.extended), m.options, std::move(m.stats)};
}

// y, or its logarithm where the model is of that
static std::vector<double> response_to_tune(const Table& data, const double* y, const FitOptions& options) {
  require(y != nullptr && data.num_rows > 0, "there is no response");
  return options.log_response ? log_of_response(y, data.num_rows) : std::vector<double>(y, y + data.num_rows);
}

// What fit_regression_cv() chooses: the options become those of the model. response: response_to_tune()
static Tuned tune_regression(const Table& data, const std::vector<double>& response, ExtendedFitOptions& options, const CvOptions& given, int num_threads,
                             const ShareDone& progress, const Ready& ready = nullptr) {
  require_only_noise(options, std::find(given.heteroskedastic_cvs.begin(), given.heteroskedastic_cvs.end(), 1) != given.heteroskedastic_cvs.end());
  CvOptions cv = given;
  if (options.heteroskedastic) {
    require(cv.heteroskedastic_cvs.empty(), "give heteroskedastic_cvs or heteroskedastic, not both");
    cv.heteroskedastic_cvs = {1};
  }
  FitOptions modelled = options;
  modelled.log_response = false;
  Tuned best = tune_plain(data, response.data(), modelled, cv, options.num_variance_trees, options.variance_prior_sd, options.log_response, num_threads, progress, ready);
  best.set(options);
  options.heteroskedastic = best.heteroskedastic == 1;
  if (!options.heteroskedastic) {
    options.variance_prior_sd = DEFAULT_VARIANCE_PRIOR_SD;
  }
  return best;
}

RegressionCvModel fit_regression_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const CvOptions& given, int num_threads,
                                    const ShareDone& progress) {
  refuse_quantile_in_cv(options);
  require(!options.classification, "this cross-validation is for regression: y must be numeric");
  const std::vector<double> response = response_to_tune(data, y, options);
  RegressionCvModel out;
  out.options = options;
  Tuned best = tune_regression(data, response, out.options, given, num_threads, progress);
  FitOptions modelled = options;
  modelled.log_response = false;
  if (out.options.heteroskedastic) {
    out.extended = std::make_unique<ExtendedModel>(ExtendedModel::fit(data, y, out.options, num_threads, rest_of(progress, best.share_of_cv)));
  } else {
    best.set(modelled);
    BartModel model = BartModel::fit(data, response.data(), modelled, num_threads, rest_of(progress, best.share_of_cv));
    if (options.log_response) {
      ExtendedModel::Data d = model_of_log(std::move(model), modelled, options.prob_rule, options.num_variance_trees);
      // for the checks of models, as ExtendedModel::fit() keeps it
      d.fitted = std::make_shared<const ExtendedModel::Data::Fitted>(ExtendedModel::Data::Fitted{out.options, std::vector<double>(y, y + data.num_rows), {}});
      out.extended.reset(new ExtendedModel(std::make_shared<const ExtendedModel::Data>(std::move(d))));
    } else {
      out.model = std::make_unique<BartModel>(std::move(model));
    }
  }
  out.stats = std::move(best.stats);
  return out;
}

std::string ExtendedModel::new_data_warning(const Table& data) const {
  return data_->trees.new_data_warning(without_columns(data, not_of_the_trees(*data_), nullptr));
}

namespace {

// The covariates of a causal forest without their missing values: each is predicted from the other covariates, missing values among them included, by a model of the rows that have
// it (R's bart_machine_bcf(impute = TRUE)): a number by the posterior mean, a factor by its most probable level
class Imputer {
 public:
  Imputer(const Table& data, const FitOptions& causal, int num_threads) : num_threads_(num_threads) {
    for (std::size_t j = 0; j < data.columns.size(); j++) {
      const Column& c = data.columns[j];
      std::vector<int> given;
      for (int i = 0; i < data.num_rows; i++) {
        if (!missing(c, i)) {
          given.push_back(i);
        }
      }
      if (given.size() == static_cast<std::size_t>(data.num_rows)) {
        continue;
      }
      require(!given.empty(), "the covariate \"" + c.name + "\" has only missing values: leave it out");
      const int num_missing = data.num_rows - static_cast<int>(given.size());
      models_.push_back(model_of(data, j, std::move(given), causal));
      models_.back().num_missing = num_missing;
    }
  }

  bool any() const { return !models_.empty(); }

  std::shared_ptr<const internal::FilledTable> fill(const Table& data) const {
    auto out = std::make_shared<internal::FilledTable>();
    out->table = data;
    for (Column& c : out->table.columns) {
      std::vector<int> rows;
      for (int i = 0; i < data.num_rows; i++) {
        if (missing(c, i)) {
          rows.push_back(i);
        }
      }
      const auto model = std::find_if(models_.begin(), models_.end(), [&](const OfColumn& m) { return m.name == c.name; });
      if (rows.empty()) {
        continue;
      }
      require(model != models_.end(), "the covariate \"" + c.name + "\" has missing values here and had none in the training data, so that there is no model to impute them");
      const std::vector<double> values = model->predict(data, num_threads_);
      if (c.numbers != nullptr) {
        out->numbers.emplace_back(c.numbers, c.numbers + data.num_rows);
        for (int i : rows) {
          out->numbers.back()[i] = values[i];
        }
        c.numbers = out->numbers.back().data();
        continue;
      }
      out->codes.emplace_back(c.codes, c.codes + data.num_rows);
      for (int i : rows) {
        const std::string& level = model->levels[static_cast<int>(values[i])];
        auto at = std::find(c.levels.begin(), c.levels.end(), level);
        if (at == c.levels.end()) {
          at = c.levels.insert(c.levels.end(), level);
        }
        out->codes.back()[i] = static_cast<std::int32_t>(at - c.levels.begin());
      }
      c.codes = out->codes.back().data();
    }
    return out;
  }

  std::string text() const {  // for print()
    std::string out;
    for (const OfColumn& m : models_) {
      out += (out.empty() ? "" : ", ") + std::to_string(m.num_missing) + " of " + m.name;
    }
    return "missing values imputed: " + out + "\n";
  }

 private:
  struct OfColumn {
    std::string name;
    int num_missing = 0;
    std::vector<std::string> levels;  // of a factor: those that some row has
    double constant = NaN;            // without a model: the only value (of a factor the number of the level), or without other covariates the mean or the most frequent level
    std::shared_ptr<const BartModel> model;  // of a number, or of the first of two levels
    std::shared_ptr<const Multiclass> several;

    std::vector<double> predict(const Table& data, int num_threads) const {
      std::vector<double> out(data.num_rows, constant);
      if (model != nullptr) {
        model->predict(data, num_threads, out.data());
        for (double& v : out) {
          v = levels.empty() ? v : v > 0.5 ? 0 : 1;
        }
      } else if (several != nullptr) {
        const int K = static_cast<int>(levels.size());
        std::vector<double> p(static_cast<std::size_t>(data.num_rows) * K);
        several->probabilities(data, num_threads, p.data());
        for (int i = 0; i < data.num_rows; i++) {
          int best = 0;
          for (int k = 1; k < K; k++) {
            best = p[i + static_cast<std::size_t>(k) * data.num_rows] > p[i + static_cast<std::size_t>(best) * data.num_rows] ? k : best;
          }
          out[i] = best;
        }
      }
      return out;
    }
  };

  static bool missing(const Column& c, int i) { return c.numbers != nullptr ? std::isnan(c.numbers[i]) : c.codes[i] < 0; }

  static constexpr std::size_t MOST_LEVELS = 10;
  static constexpr int SAMPLES = 250;  // enough for a posterior mean

  OfColumn model_of(const Table& data, std::size_t j, std::vector<int> given, const FitOptions& causal) const {
    const Column& c = data.columns[j];
    OfColumn out;
    out.name = c.name;
    std::vector<double> y;
    std::vector<std::int32_t> classes;
    if (c.numbers != nullptr) {
      for (int i : given) {
        y.push_back(c.numbers[i]);
      }
    } else {
      std::vector<int> count(c.levels.size(), 0), number(c.levels.size(), -1), of_level;
      for (int i : given) {
        count[c.codes[i]]++;
      }
      // a model has a forest per level: of many levels, only the most frequent ones are imputed
      std::vector<int> by_count(count.size());
      std::iota(by_count.begin(), by_count.end(), 0);
      std::stable_sort(by_count.begin(), by_count.end(), [&](int a, int b) { return count[a] > count[b]; });
      for (std::size_t l = MOST_LEVELS; l < by_count.size(); l++) {
        count[by_count[l]] = 0;
      }
      given.erase(std::remove_if(given.begin(), given.end(), [&](int i) { return count[c.codes[i]] == 0; }), given.end());
      for (std::size_t l = 0; l < count.size(); l++) {
        if (count[l] > 0) {
          number[l] = static_cast<int>(out.levels.size());
          out.levels.push_back(c.levels[l]);
          of_level.push_back(count[l]);
        }
      }
      for (int i : given) {
        classes.push_back(number[c.codes[i]]);
        y.push_back(number[c.codes[i]] == 0 ? 1 : 0);
      }
      if (out.levels.size() == 1 || data.columns.size() == 1) {
        out.constant = static_cast<double>(std::max_element(of_level.begin(), of_level.end()) - of_level.begin());
        return out;
      }
    }
    if (out.levels.empty() && (data.columns.size() == 1 || std::all_of(y.begin(), y.end(), [&](double v) { return v == y[0]; }))) {
      out.constant = reduce_matrix(y.data(), static_cast<int>(y.size()), 1, false, true, false)[0];
      return out;
    }
    internal::FilledTable others;  // the other covariates in the rows that have this one
    others.table.num_rows = static_cast<int>(given.size());
    for (std::size_t k = 0; k < data.columns.size(); k++) {
      if (k == j) {
        continue;
      }
      Column other = data.columns[k];
      if (other.numbers != nullptr) {
        others.numbers.emplace_back();
        for (int i : given) {
          others.numbers.back().push_back(other.numbers[i]);
        }
        other.numbers = others.numbers.back().data();
      } else {
        others.codes.emplace_back();
        for (int i : given) {
          others.codes.back().push_back(other.codes[i]);
        }
        other.codes = others.codes.back().data();
      }
      others.table.columns.push_back(std::move(other));
    }
    const LevelsInUse in_use(others.table);  // as R's bartMachine() makes them: some levels may be only in the rows that are left out
    Table predictors = in_use.table;         // and a factor that is missing in all of these rows has none, and so no column in the matrix
    predictors.columns.erase(std::remove_if(predictors.columns.begin(), predictors.columns.end(), [](const Column& other) { return other.codes != nullptr && other.levels.empty(); }),
                             predictors.columns.end());
    const auto with_defaults = [&](FitOptions& o) {
      o.num_samples = SAMPLES;
      o.use_missing_data = true;
      o.has_seed = causal.has_seed;
      o.seed = causal.seed;
      o.num_chains = causal.num_chains;
    };
    try {
      if (out.levels.size() > 2) {
        MulticlassFitOptions o;
        with_defaults(o);
        out.several = std::make_shared<const Multiclass>(Multiclass::fit(predictors, classes.data(), out.levels, o, num_threads_));
      } else {
        FitOptions o;
        with_defaults(o);
        o.classification = !out.levels.empty();
        out.model = std::make_shared<const BartModel>(BartModel::fit(predictors, y.data(), o, num_threads_));
      }
    } catch (const std::invalid_argument& e) {
      throw std::invalid_argument("the missing values of the covariate \"" + c.name + "\" cannot be imputed: " + e.what());
    }
    return out;
  }

  int num_threads_;
  std::vector<OfColumn> models_;
};

bool any_missing_value(const Table& data) {
  return std::any_of(data.columns.begin(), data.columns.end(), [&](const Column& c) {
    return c.numbers != nullptr ? std::any_of(c.numbers, c.numbers + data.num_rows, [](double v) { return std::isnan(v); })
                                : std::any_of(c.codes, c.codes + data.num_rows, [](std::int32_t code) { return code < 0; });
  });
}

// The covariates with the names that they have in the forests, beside the column "propensity"
const char* const PROPENSITY = "propensity";

std::vector<std::string> features_of_covariates(std::vector<std::string> features) {
  features.erase(std::remove(features.begin(), features.end(), PROPENSITY), features.end());  // not last: the indicators of factors follow the numbers
  return features;
}

template <class Rename>
Table renamed_beside(const Table& covariates, Rename rename) {
  Table out = covariates;
  const std::vector<DataColumn> renamed = rename(EngineTable(covariates).columns);
  for (std::size_t j = 0; j < renamed.size(); j++) {
    out.columns[j].name = renamed[j].name;
  }
  return out;
}

}  // namespace

struct BcfModel::Data {
  std::shared_ptr<const Imputer> imputer;  // of a model of this program whose covariates have missing values; else null
  StoredModel stored;
  std::vector<TrainingColumn> columns;  // of the covariates
  BartModel mu;                         // the last of its columns is the propensity
  std::unique_ptr<BartModel> propensity;
  Results summary, fit_results;
  internal::CausalSubject fitted;  // for check_causal_assumptions(), but for the propensity scores and the draws

  explicit Data(BartModel m) : mu(std::move(m)) {}
  ForestView effect_view() const { return stored.forest("effect").view(); }
};

namespace {

// The covariates and the column "propensity" after them
Table with_propensity(const Table& covariates, const std::vector<double>& scores) {
  Table out = covariates;
  Column c;
  c.name = PROPENSITY;
  c.numbers = scores.data();
  out.columns.push_back(c);
  return out;
}

void push_effects(Results& r, CausalEffects e, int n) {
  r.push_back(cv_matrix("cate_draws", std::move(e.cate_draws), n));
  push_summary(r, "cate", e.cate);
  r.push_back(cv_vector("mu_0", e.mu_0));
  r.push_back(cv_vector("mu_1", e.mu_1));
  r.push_back(cv_vector("sd_0", e.sd_0));
  r.push_back(cv_vector("sd_1", e.sd_1));
}

void check_scores(const double* scores, int n) {
  for (int i = 0; i < n; i++) {
    require(scores[i] >= 0 && scores[i] <= 1, "the propensity scores must be between 0 and 1");
  }
}

}  // namespace

BcfModel BcfModel::fit(const Table& covariates, const double* treatment, const double* y, const BcfFitOptions& options, int num_threads,
                       const ShareDone& progress) {
  return build(covariates, treatment, y, options, num_threads, progress, nullptr);
}

BcfModel BcfModel::build(const Table& data, const double* treatment, const double* y, const BcfFitOptions& options, int num_threads,
                         const ShareDone& progress, const internal::Followed* followed) {
  const int n = data.num_rows;
  require(n > 0 && !data.columns.empty(), "the data are empty");
  require(treatment != nullptr && y != nullptr, "there is no treatment or no response");
  require(!options.classification, "a Bayesian causal forest is a regression: classification must be false");
  internal::refuse_quantile(options);
  require(!options.use_missing_data, "bart_machine_bcf does not take missing values in X.");
  require(options.conf_level > 0 && options.conf_level < 1, "conf_level must be between 0 and 1");
  double num_treated = 0;
  for (int i = 0; i < n; i++) {
    require(treatment[i] == 0 || treatment[i] == 1, "treatment must be 0 or 1, with both values present.");
    num_treated += treatment[i];
  }
  require(num_treated > 0 && num_treated < n, "treatment must be 0 or 1, with both values present.");
  require(options.impute || !any_missing_value(data), "the covariates have missing values: with impute = TRUE they are predicted from the other covariates");
  const Imputer imputer = options.impute ? Imputer(data, options, num_threads) : Imputer(Table(), options, num_threads);
  const std::shared_ptr<const internal::FilledTable> filled = imputer.any() ? imputer.fill(data) : nullptr;
  const Table covariates = renamed_beside(filled != nullptr ? filled->table : data, [](std::vector<DataColumn> c) { return beside_added_columns(std::move(c), {PROPENSITY}); });

  const bool estimate = options.propensity_scores.empty();
  std::unique_ptr<BartModel> propensity_model;
  std::vector<double> scores = options.propensity_scores;
  const double share_before = estimate ? 0.2 : 0;
  FitOptions o = options;
  if (!o.column_weights.empty() && o.column_weights.size() == covariates.columns.size()) {
    o.column_weights.push_back(1);  // of the propensity
  }
  std::vector<int> scores_iterations;  // of the propensity model, for followed
  if (followed != nullptr) {
    if (!estimate) {
      require(static_cast<int>(scores.size()) == n, "there must be one propensity score per row");
      check_scores(scores.data(), n);
    }
    // the options are checked now, with any scores, and not after the propensity model
    const std::vector<double> any_scores = estimate ? std::vector<double>(treatment, treatment + n) : scores;
    const Table any = with_propensity(covariates, any_scores);  // points to the scores
    const ModelSpec asked = Problem(any, y, o, num_threads).spec;
    internal::BuildPlan plan(o, asked.num_samples, num_threads);
    if (estimate) {
      plan.models = {"propensity", "outcome"};
      // the effect forest has the treated only
      plan.work = {static_cast<double>(FitOptions().num_trees), options.num_trees + options.num_effect_trees * num_treated / n};
      plan.first_counted = 1;
      FitOptions p;
      p.num_chains = options.num_chains;
      p.classification = true;
      plan.num_iterations.insert(plan.num_iterations.begin(), Problem(covariates, treatment, p, num_threads).spec.num_iterations());
    }
    followed->begin(plan);
    followed->ready();
  }
  if (estimate) {  // a probit model with the defaults
    FitOptions p;
    p.classification = true;
    p.has_seed = options.has_seed;
    p.seed = options.seed;
    p.num_chains = options.num_chains;
    p.keep_leaf_y_avg = options.keep_leaf_y_avg;
    if (followed != nullptr) {
      Problem of_scores(covariates, treatment, p, num_threads);
      const auto report_scores = [&](const std::vector<int>& iterations) {
        if (followed->stop->load()) {
          throw NothingBuilt("The build was stopped while the propensity scores were estimated, so there is nothing yet to estimate the effects from.");
        }
        scores_iterations = iterations;
        followed->report(iterations);
      };
      propensity_model = std::make_unique<BartModel>(*build_plain(of_scores, p, num_threads, {std::chrono::steady_clock::now(), report_scores}));
    } else {
      propensity_model = std::make_unique<BartModel>(
          BartModel::fit(covariates, treatment, p, num_threads, progress ? ShareDone([&](double share) { return progress(share * share_before); }) : nullptr));
    }
    // as effects() computes those of new rows: the in-sample ones differ in the last bits, and a split at the score of a row would send it the other way in new data
    scores.resize(static_cast<std::size_t>(n));
    propensity_model->predict(covariates, num_threads, scores.data());
  }
  require(static_cast<int>(scores.size()) == n, "there must be one propensity score per row");
  check_scores(scores.data(), n);

  const Table table = with_propensity(covariates, scores);
  Problem problem(table, y, o, num_threads);
  // the prior of sigma^2 also takes the treatment into account
  const int p = static_cast<int>(problem.matrix.names.size());
  std::vector<double> design = problem.matrix.x;
  design.insert(design.end(), treatment, treatment + n);
  problem.spec.settings.sample_var_y = problem.data.prior_variance.estimate(Columns(design.data(), n, p + 1), problem.data.y, num_threads);
  Augmentation a;
  a.treatment.assign(treatment, treatment + n);
  a.effect_trees = options.num_effect_trees;
  a.effect_alpha = options.effect_alpha;
  a.effect_beta = options.effect_beta;
  a.effect_k = options.effect_k;
  const double total = static_cast<double>(problem.spec.num_iterations()) * problem.spec.num_chains;
  ModelSpec built;
  AugmentedModel m = build_augmented_model(problem.spec, a, problem.data.x, problem.data.y, nullptr, num_threads, [&](const std::vector<int>& iterations) {
    if (followed != nullptr) {
      std::vector<int> all = scores_iterations;
      all.insert(all.end(), iterations.begin(), iterations.end());
      followed->report(all);
      return;
    }
    double done = 0;
    for (int i : iterations) {
      done += std::max(i, 0);
    }
    report(progress, share_before + (1 - share_before) * std::min(1.0, done / total));
  }, followed != nullptr ? followed->stop : nullptr, &built);
  if (built.num_samples == 0) {
    throw NothingBuilt("The build was stopped before the burn-in was over, so there are no draws to make a model of.");
  }
  problem.spec.num_samples = built.num_samples;  // less than asked for if it was stopped
  problem.spec.num_chains = built.num_chains;
  ForestArrays effect = std::move(m.result.second_forest);
  Data d(ModelAssembly::make(problem, o, std::move(m.result), num_threads));
  d.columns = d.mu.columns();
  d.columns.pop_back();
  for (std::size_t j = 0; j < d.columns.size(); j++) {
    d.columns[j].name = data.columns[j].name;  // as the user has them, also in new data
  }
  d.imputer = imputer.any() ? std::make_shared<const Imputer>(imputer) : nullptr;
  StoredModel& s = d.stored;
  s.kind = ModelKind::bcf;
  s.columns = columns_to_store(d.columns);
  s.forests.emplace_back("mu", ModelAssembly::stored(d.mu));
  s.forests.emplace_back("effect", second_forest(s.forests[0].second, std::move(effect), options.num_effect_trees));
  if (propensity_model) {
    s.forests.emplace_back("propensity", ModelAssembly::stored(*propensity_model));
  }
  d.propensity = std::move(propensity_model);
  store_augmented_fit(m.fit, s);
  s.texts["features"] = d.mu.features();

  CausalOptions c;
  c.overlap_rule = options.overlap_chisq ? OverlapRule::chisq : OverlapRule::sd;
  c.overlap_cut = options.overlap_cut;
  c.exclude_flagged = options.exclude_flagged;
  c.coverage = options.conf_level;
  CausalFit f = causal_from_bcf(view_of(s.forests[0].second), d.effect_view(), problem.matrix.x.data(), n, treatment, c, num_threads);
  // the draws of the average effect are those of all units, as bart_machine_bcf() gives them
  const std::vector<double> ate = treatment_effects(d.effect_view(), s.forests[0].second.scale(), problem.matrix.x.data(), n, 0.95, num_threads).ate;
  s.numbers["num_units"] = {static_cast<double>(n)};
  s.numbers["num_treated"] = {num_treated};
  s.numbers["ate_draws"] = ate;
  s.numbers["num_effect_trees"] = {static_cast<double>(options.num_effect_trees)};
  d.summary = {cv_vector("num_units", {static_cast<double>(n)}), cv_vector("num_treated", {num_treated}), cv_vector("ate_draws", ate),
               cv_vector("averaged_ate_draws", f.ate_draws), cv_vector("att_draws", f.att_draws), cv_vector("atc_draws", f.atc_draws), {"estimates", f.estimates, {3, 4}},
               cv_vector("num_averaged", cv_doubles(f.num_averaged)), cv_vector("num_flagged", {static_cast<double>(f.num_flagged)})};
  push_effects(d.fit_results, std::move(f.effects), n);
  d.fit_results.push_back(cv_vector("sd_factual", f.sd_factual));
  d.fit_results.push_back(cv_vector("sd_counterfactual", f.sd_counterfactual));
  d.fit_results.push_back(cv_vector("flagged", cv_doubles(f.flagged)));
  d.fit_results.push_back(cv_vector("propensity", scores));
  internal::CausalSubject& fitted = d.fitted;
  fitted.has_fit = true;
  fitted.treatment.assign(treatment, treatment + n);
  fitted.y.assign(y, y + n);
  fitted.propensity_given = !estimate;
  fitted.conf_level = options.conf_level;
  // R passes on to the models of the treatment what its user gave of these; here only a value other than the default can be told apart
  const BcfFitOptions defaults;
  const auto given = [](auto value, auto otherwise, auto& to) { to = value != otherwise ? value : to; };
  given(options.num_trees, defaults.num_trees, fitted.propensity_options.num_trees);
  given(options.num_burn_in, defaults.num_burn_in, fitted.propensity_options.num_burn_in);
  given(options.num_samples, defaults.num_samples, fitted.propensity_options.num_samples);
  fitted.propensity_options.alpha = options.alpha;
  fitted.propensity_options.beta = options.beta;
  fitted.propensity_options.k = options.k;
  return BcfModel(std::make_shared<const Data>(std::move(d)));
}

std::vector<unsigned char> BcfModel::serialize() const { return serialize_model(data_->stored); }

BcfModel BcfModel::deserialize(const unsigned char* bytes, std::size_t size) {
  require(bytes != nullptr, "this is not a file of a bartMachine model");
  StoredModel s = deserialize_model(bytes, size);
  require(static_cast<int>(s.kind) == KIND_BCF, "the file holds another kind of model, not a Bayesian causal forest");
  const auto features = s.texts.find("features");
  std::vector<StoredColumn> columns = s.columns;
  {
    std::vector<DataColumn> names;
    for (const StoredColumn& c : columns) {
      names.emplace_back();
      names.back().name = c.name;
      names.back().is_factor = c.is_factor;
    }
    names = beside_added_columns_as_in(names, features_of_covariates(features != s.texts.end() ? features->second : s.forest("mu").features));
    for (std::size_t j = 0; j < names.size(); j++) {
      columns[j].name = names[j].name;
    }
  }
  const std::vector<StoredColumn> of_covariates = columns;
  columns.push_back({PROPENSITY, false, {}});
  Data d(ModelAssembly::of_stored(s.forest("mu"), columns, false, false));
  const StoredForest &mu = s.forest("mu"), &effect = s.forest("effect");
  require(effect.num_samples == mu.num_samples && effect.features.size() == mu.features.size(), "the forests of the model in the file do not fit each other");
  for (const StoredColumn& c : s.columns) {
    d.columns.push_back({c.name, c.is_factor, c.levels});
  }
  if (s.has_forest("propensity")) {
    d.propensity = std::make_unique<BartModel>(ModelAssembly::of_stored(s.forest("propensity"), of_covariates, false, false));
  }
  for (const char* name : {"num_units", "num_treated", "ate_draws"}) {
    const auto found = s.numbers.find(name);
    require(found != s.numbers.end() && !found->second.empty(), std::string("the model has no \"") + name + "\"");
    d.summary.push_back(cv_vector(name, found->second));
  }
  d.stored = std::move(s);
  return BcfModel(std::make_shared<const Data>(std::move(d)));
}

int BcfModel::num_samples() const { return data_->mu.num_samples(); }
int BcfModel::num_trees() const { return data_->mu.num_trees(); }
int BcfModel::num_effect_trees() const { return data_->stored.forest("effect").num_trees; }
bool BcfModel::estimated_propensity() const { return data_->propensity != nullptr; }
const std::vector<TrainingColumn>& BcfModel::columns() const { return data_->columns; }
const Results& BcfModel::summary() const { return data_->summary; }
const Results& BcfModel::fit_results() const { return data_->fit_results; }

Results BcfModel::effects(const Table& given, const double* propensity_scores, double conf_level, int num_threads) const {
  const Data& d = *data_;
  const int n = given.num_rows;
  require(n > 0, "the data are empty");
  Table of_model;  // the columns of the model alone: others could take a name that one of these has in the forests
  of_model.num_rows = n;
  for (const TrainingColumn& c : d.columns) {
    of_model.columns.push_back(column_named(given, c.name));
  }
  require(d.imputer != nullptr || !any_missing_value(of_model), "the covariates have missing values, and this model has no models to impute them: it was read from a file, was "
                                                               "fitted with impute = FALSE, or its training data had none");
  const std::shared_ptr<const internal::FilledTable> filled = d.imputer != nullptr ? d.imputer->fill(of_model) : nullptr;
  const Table covariates = renamed_beside(filled != nullptr ? filled->table : of_model, [&](std::vector<DataColumn> c) {
    return beside_added_columns_as_in(std::move(c), features_of_covariates(d.mu.features()));
  });
  require(conf_level >= 0 && conf_level <= 1, "conf_level must be between 0 and 1");
  std::vector<double> scores(static_cast<std::size_t>(n));
  if (propensity_scores != nullptr) {
    scores.assign(propensity_scores, propensity_scores + n);
  } else {
    require(d.propensity != nullptr, "This model was given its propensity scores: give those of new_data too.");
    d.propensity->predict(covariates, num_threads, scores.data());
  }
  check_scores(scores.data(), n);
  const Table table = with_propensity(covariates, scores);
  const std::vector<double> x = ModelAssembly::encode(d.mu, table);
  const StoredForest& mu = d.stored.forest("mu");
  Results r;
  // the effects from the effect forest alone, as R's bcf_effects(); as f(x, 1) - f(x, 0), what bart_machine_causal() gives, their last bits differ
  CausalEffects e = bcf_causal_effects(view_of(mu), d.effect_view(), x.data(), n, conf_level, num_threads);
  EffectPosterior b = treatment_effects(d.effect_view(), mu.scale(), x.data(), n, conf_level, num_threads);
  e.cate.sd = summarize_rows(b.draws, n, mu.num_samples, conf_level, num_threads).sd;
  e.cate.mean = std::move(b.mean);
  e.cate.lower.assign(b.intervals.begin(), b.intervals.begin() + n);
  e.cate.upper.assign(b.intervals.begin() + n, b.intervals.end());
  e.cate_draws = std::move(b.draws);
  push_effects(r, std::move(e), n);
  r.push_back(cv_vector("ate_draws", std::move(b.ate)));
  return r;
}

std::string BcfModel::summary_text() const {
  const Data& d = *data_;
  const std::vector<double>& ate = find(d.summary, "ate_draws").values;
  const double mean = reduce_matrix(ate.data(), static_cast<int>(ate.size()), 1, false, true, false)[0];
  char line[256];
  std::snprintf(line, sizeof line, "ATE (mean of b(x) over the training rows): %.4g, 95%% interval [%.4g, %.4g]\n", mean, quantile7(ate, 0.025), quantile7(ate, 0.975));
  return "Bayesian causal forest (bartMachine) with " + std::to_string(num_trees()) + " trees for mu(x) and " + std::to_string(num_effect_trees()) +
         " for the effect b(x)\ntraining rows: " + r_cat(find(d.summary, "num_units").values[0]) + "  treated: " + r_cat(find(d.summary, "num_treated").values[0]) +
         " \n" + (d.imputer != nullptr ? d.imputer->text() : "") + line;
}

std::string BcfModel::fit_warning() const {
  std::vector<DataColumn> columns;
  for (const TrainingColumn& c : data_->columns) {
    columns.emplace_back();
    columns.back().name = c.name;
    columns.back().is_factor = c.is_factor;
  }
  return renamed_columns_warning(columns, beside_added_columns(columns, {PROPENSITY}));
}

std::string BcfModel::new_data_warning(const Table& covariates) const {
  return internal::ignored_features_warning(covariates, data_->columns, features_of_covariates(data_->mu.features()), false);
}

// ---- The list of R's summary(), and the assumptions about the noise ----------------------------------------------------------------------

Results BartModel::Data::summary_values_of_build() const {
  const bool built_here = num_iterations_ > 0;
  Results out;
  const auto put = [&](const char* name, double v) { out.push_back(cv_vector(name, {v})); };
  put("n", built_here ? num_rows_ : NaN);
  put("p", static_cast<double>(features_.size()));
  put("num_trees", spec_.settings.num_trees);
  put("num_burn_in", built_here ? spec_.settings.num_burn_in : NaN);
  put("num_samples", spec_.num_samples);
  put("num_chains", spec_.num_chains);
  put("num_cores", built_here ? threads_in_use(num_threads_) : NaN);
  put("thin", spec_.settings.thin);
  put("time_to_build", build_seconds_);
  put("use_missing_data", use_missing_data_ ? 1 : 0);
  const std::vector<double> k = kept_ks();
  if (!k.empty()) {
    const DrawSummary s = summarize_rows(k, 1, static_cast<int>(k.size()), 0.95);
    out.push_back(cv_vector("k", {s.mean[0], s.lower[0], s.upper[0]}));
  }
  return out;
}

Results BartModel::summary_values(double prob_rule) const {
  return summary_values_with_f(prob_rule, ModelAssembly::draws_of_trees(*this, ModelAssembly::num_threads(*this)));
}

Results BartModel::summary_values_with_f(double prob_rule, const DrawsAt& f_draws) const {
  const Data& m = *data_;
  require(std::isfinite(prob_rule) && prob_rule > 0 && prob_rule < 1, "prob_rule must be between 0 and 1");
  Results out = m.summary_values_of_build();
  const auto put = [&](const char* name, double v) { out.push_back(cv_vector(name, {v})); };
  const ModelAssembly::ChainsOfF f = ModelAssembly::chains_of_f(*this, f_draws);
  put("rhat", f.rhat);
  put("sampling_error", f.sampling_error);
  const int n = static_cast<int>(m.y_.size());
  if (!m.scale_.classification) {
    if (std::isfinite(m.sig_sq_est_)) {
      put("sig_sq_est", m.sig_sq_est_);
    }
    put("sigsq_mean", m.varying_noise_ ? NaN : reduce_matrix(m.kept_sigsqs_.data(), static_cast<int>(m.kept_sigsqs_.size()), 1, false, true, false)[0]);
    if (m.varying_noise_) {
      put("noise_sd_min", m.varying_noise_->sd.min);
      put("noise_sd_median", m.varying_noise_->sd.median);
      put("noise_sd_max", m.varying_noise_->sd.max);
    }
    if (!std::isnan(m.mean_num_clusters_)) {
      put("num_clusters_mean", m.mean_num_clusters_);
    }
    if (!std::isnan(m.quantile_)) {
      put("quantile", m.quantile_);
      if (!std::isnan(m.prior_k_)) {
        put("prior_k", m.prior_k_);
      }
      if (n > 0) {
        const QuantileFitErrors e = quantile_fit_errors(m.y_.data(), m.in_sample_.data(), n, m.quantile_);
        put("check_loss", e.check_loss);
        put("PseudoR1", e.pseudo_r1);
        put("share_below", e.share_below);
      }
    } else if (n > 0) {
      const RegressionErrors e = regression_errors(m.y_.data(), m.in_sample_.data(), n);
      put("L1_err", e.l1);
      put("L2_err", e.l2);
      put("rmse", e.rmse);
      put("PseudoRsq", e.pseudo_rsq);
      const std::vector<double> residuals = m.residuals();
      if (std::isnan(m.mean_num_clusters_)) {
        put("normality_p_val", shapiro_wilk_of(residuals).p_value);
      }
      put("zero_mean_p_val", t_test(residuals).p_value);
    }
  } else if (n > 0) {
    const ClassificationErrors e = classification_errors(m.y_.data(), m.in_sample_.data(), n, prob_rule);
    const double a = e.counts[0][0], b = e.counts[0][1], c = e.counts[1][0], d = e.counts[1][1];
    const double misclassified = internal::round_share((b + c) / n);
    out.push_back({"confusion_matrix",
                   {a, c, internal::round_share(c / (a + c)), b, d, internal::round_share(b / (b + d)), internal::round_share(b / (a + b)),
                    internal::round_share(c / (c + d)), misclassified},
                   {3, 3}});
    put("misclassification_error", misclassified);
  }
  return out;
}

Results ExtendedModel::summary_values() const {
  const Data& d = *data_;
  if (!d.ordinal) {
    Results out = ModelAssembly::summary_values_with_f(d.trees, d.prob_rule, draws_of_f(d, ModelAssembly::num_threads(d.trees)));
    if (const double sd = own_variance_prior_sd(d); !std::isnan(sd)) {
      const auto at = std::find_if(out.begin(), out.end(), [](const NamedArray& r) { return r.name == "sampling_error"; });
      out.insert(at == out.end() ? at : at + 1, cv_vector("variance_prior_sd", {sd}));
    }
    return out;
  }
  Results out = ModelAssembly::summary_values_of_build(d.trees);
  if (!d.fit_results.empty()) {
    out.push_back(find(d.fit_results, "misclassification_error"));
  }
  return out;
}

namespace {

// {held_out_n, held_out_rmse, held_out_coverage} of the predictions and the ends of the 95% prediction intervals
Results held_out_regression(const double* y, const double* prediction, const double* lower, const double* upper, int n) {
  int covered = 0;
  for (int i = 0; i < n; i++) {
    covered += y[i] >= lower[i] && y[i] <= upper[i];
  }
  return {cv_vector("held_out_n", {static_cast<double>(n)}), cv_vector("held_out_rmse", {regression_errors(y, prediction, n).rmse}),
          cv_vector("held_out_coverage", {static_cast<double>(covered) / n})};
}

Results held_out_classification(int n, double misclassified, double brier) {
  return {cv_vector("held_out_n", {static_cast<double>(n)}), cv_vector("held_out_misclassification_error", {misclassified}),
          cv_vector("held_out_brier_score", {brier})};
}

Results held_out_two_classes(const double* y, const double* prob, int n, double prob_rule) {
  const ClassificationErrors e = classification_errors(y, prob, n, prob_rule);
  return held_out_classification(n, static_cast<double>(e.counts[0][1] + e.counts[1][0]) / n, e.brier);
}

void check_held_out(const Table& data, const double* y, bool classification) {
  require(y != nullptr && data.num_rows >= 1, "the held-out error needs data and one response for every row");
  for (int i = 0; i < data.num_rows; i++) {
    require(!std::isnan(y[i]), "new_y has missing values: drop those rows of new_data and new_y");
    require(!classification || y[i] == 0 || y[i] == 1, "new_y of a classification must be 0 or 1");
  }
}

const char* const HELD_OUT_HINT = "\nheld-out error: ";
const char* const LOG_RESPONSE_LINE = "Model of log(y): ";

}  // namespace

double default_k(double quantile) { return std::isnan(quantile) ? 2 : 5; }

void internal::refuse_quantile(const FitOptions& options) {
  require(std::isnan(options.quantile), "this function does not support quantile models: quantile is for a regression by bart_machine or bart_machine_extended, and for "
                                        "k_fold_cv");
}

std::vector<double> quantile_error_values(const double* y, const double* prediction, int n, double quantile) {
  require(y != nullptr && prediction != nullptr && n >= 1, "there are no responses or no predictions");
  require(quantile > 0 && quantile < 1, "quantile must be strictly between 0 and 1.");
  const QuantileFitErrors e = quantile_fit_errors(y, prediction, n, quantile);
  return {e.check_loss, e.pseudo_r1, e.share_below};
}

bool ErrorPriorParts::any() const {
  return !std::isnan(nu) || !std::isnan(q) || !std::isnan(mean_scale) || !std::isnan(max_clusters) || !std::isnan(power) || !std::isnan(concentration);
}

void ErrorPriorParts::check() const {
  const auto part = [](double v, bool ok, const char* message) { require(std::isnan(v) || (std::isfinite(v) && ok), std::string("error_prior: ") + message); };
  part(nu, nu > 2, "nu must be above 2, as the errors have no variance otherwise.");
  part(q, q > 0 && q < 1, "q must be between 0 and 1");
  part(mean_scale, mean_scale > 0, "mean_scale must be positive");
  part(max_clusters, max_clusters >= 2 && max_clusters == std::floor(max_clusters) && max_clusters <= INT_MAX, "max_clusters must be a whole number, at least 2");
  part(power, power >= 0, "power must not be negative");
  part(concentration, concentration > 0, "concentration must be positive");
}

void internal::refuse_nonparametric_errors(const FitOptions& options) {
  require(!options.nonparametric_errors, "nonparametric_errors = TRUE is for one regression by bart_machine or, where the kind of the model must be known, "
                                         "bart_machine_extended: other kinds of model and the functions that fit many models do not support it");
  require(!options.error_prior.any(), "error_prior is only used with nonparametric_errors = TRUE.");
}

std::string internal::held_out_hint(bool with_cv) {
  return std::string(HELD_OUT_HINT) + "summary(model, new_data = , new_y = )" + (with_cv ? ", or k_fold_cv()" : "") + "\n";
}

Results BartModel::held_out_errors(const Table& data, const double* y, double prob_rule, int num_threads) const {
  const bool two_classes = data_->scale_.classification;
  check_held_out(data, y, two_classes);
  require(std::isfinite(prob_rule) && prob_rule > 0 && prob_rule < 1, "prob_rule must be between 0 and 1");
  const std::size_t n = static_cast<std::size_t>(data.num_rows);
  std::vector<double> mean(n), ends(two_classes ? 0 : 2 * n);
  predict(data, num_threads, mean.data());
  if (two_classes) {
    return held_out_two_classes(y, mean.data(), data.num_rows, prob_rule);
  }
  prediction_intervals(data, 0.95, 0, num_threads, ends.data());
  return held_out_regression(y, mean.data(), ends.data(), ends.data() + n, data.num_rows);
}

Results ExtendedModel::held_out_errors(const Table& data, const double* y, int num_threads) const {
  const Data& d = *data_;
  require(!d.censored, "The held-out error is not available for a model with a censored response: the error at a censored value is not that of the prediction.");
  require(std::isnan(d.fit.quantile), "The held-out error of summary() does not support quantile models (this one was built with quantile = " + r_text(d.fit.quantile) +
                                          "): bart_predict_for_test_data() gives the check loss at test data.");
  check_held_out(data, y, classification());
  const int n = data.num_rows, K = d.fit.num_levels;
  std::vector<int> level;
  if (d.ordinal) {
    for (int i = 0; i < n; i++) {
      require(y[i] >= 0 && y[i] < K && y[i] == std::floor(y[i]), "new_y of an ordinal model must hold the levels from 0 to their number - 1");
      level.push_back(static_cast<int>(y[i]));
    }
  }
  const Results p = predict(data, 0.95, false, num_threads);
  if (d.ordinal) {
    const MulticlassErrors e = multiclass_errors(level.data(), find(p, "class_probs").values.data(), n, K);
    return held_out_classification(n, e.misclassified, e.brier);
  }
  const double* const mean = find(p, "mean").values.data();
  if (classification()) {
    return held_out_two_classes(y, mean, n, d.prob_rule);
  }
  Results out = held_out_regression(y, mean, find(p, "prediction_lower").values.data(), find(p, "prediction_upper").values.data(), n);
  if (d.fit.log_response) {  // the RMSE is that of these means
    out.push_back(find(p, "unreliable_means"));
  }
  return out;
}

std::string summary_with_held_out(const std::string& summary, const Results& held_out) {
  const std::size_t from = summary.rfind(HELD_OUT_HINT);
  require(from != std::string::npos, "the text is not a summary that says how to get the held-out error");
  const auto value = [&](const char* name) { return r_text(r_round(find(held_out, name).values.at(0), 4)); };
  const bool regression = std::any_of(held_out.begin(), held_out.end(), [](const NamedArray& a) { return a.name == "held_out_rmse"; });
  std::string text = "\nheld-out statistics (n = " + std::to_string(static_cast<int>(find(held_out, "held_out_n").values.at(0))) +
                     (summary.find("\n\n" + std::string(LOG_RESPONSE_LINE)) != std::string::npos ? ", on the scale of y" : "") + "):\n";
  text += regression ? " rmse = " + value("held_out_rmse") + "\n coverage of 95% prediction intervals = " + value("held_out_coverage") + "\n"
                     : " misclassification error = " + value("held_out_misclassification_error") + "\n Brier score = " + value("held_out_brier_score") + "\n";
  return summary.substr(0, from) + text + summary.substr(summary.find('\n', from + 1) + 1);
}

std::string ExtendedModel::fit_messages(const Table& data, const ExtendedFitOptions& options, bool ordinal, const std::string& target_level,
                                        bool integer_response) {
  std::vector<std::string> not_of_trees = options.linear_covariates;
  if (!options.random_intercepts.empty()) {
    not_of_trees.push_back(options.random_intercepts);
  }
  FitOptions o = options;
  const Table of_trees = without_columns(data, not_of_trees, &o);
  return messages_of_fit(of_trees, o, ordinal ? "ordinal" : response_text(o.classification, target_level), integer_response, !ordinal && !o.classification);
}

std::string BcfModel::fit_messages(const BcfFitOptions& options) {
  return options.propensity_scores.empty() ? "estimating the propensity scores...\n" : "";
}

std::vector<double> summarize_draws(const double* draws, int n, int num_draws, double conf_level) {
  require(draws != nullptr && n >= 1 && num_draws >= 1, "there are no draws");
  require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  const DrawSummary s = summarize_rows(std::vector<double>(draws, draws + static_cast<std::size_t>(n) * num_draws), n, num_draws, conf_level);
  std::vector<double> out;
  for (const std::vector<double>* column : {&s.mean, &s.sd, &s.lower, &s.upper}) {
    out.insert(out.end(), column->begin(), column->end());
  }
  return out;
}

namespace {

struct AssumptionTestInfo {
  const char *name, *structure;
};
constexpr AssumptionTestInfo ASSUMPTION_TESTS[] = {{"breusch_pagan", ""}, {"white", ""}, {"bart", ""}, {"ljung_box", "order"}, {"durbin_watson", "order"},
                                                   {"bart_order", "order"}, {"groups", "groups"}, {"bart_groups", "groups"}, {"morans_i", "coordinates"},
                                                   {"bart_coordinates", "coordinates"}, {"shapiro_wilk", ""}, {"t_test_mean_zero", ""}};
const AssumptionTestInfo& info_of(AssumptionTest test) {
  const int code = static_cast<int>(test);
  require(code >= 0 && code < static_cast<int>(sizeof ASSUMPTION_TESTS / sizeof ASSUMPTION_TESTS[0]), "there is no such test");
  return ASSUMPTION_TESTS[code];
}

// The results of the tests, a number per test in each column
struct TestTable {
  std::vector<double> test, statistic, df, p_value, n;
  void add(AssumptionTest which, double statistic_, double df_, double p, int n_) {
    test.push_back(static_cast<double>(which));
    statistic.push_back(statistic_);
    df.push_back(df_);
    p_value.push_back(p);
    n.push_back(n_);
  }
  Results results() const {
    return {cv_vector("test", test), cv_vector("statistic", statistic), cv_vector("df", df), cv_vector("p_value", p_value), cv_vector("n", n)};
  }
};

// The tests to run, in the order of the results; none asked for: those of all that `possible` allows
std::vector<AssumptionTest> tests_to_run(const std::vector<AssumptionTest>& asked, AssumptionTest first, AssumptionTest last,
                                         const std::function<bool(AssumptionTest)>& possible) {
  for (AssumptionTest t : asked) {
    info_of(t);
    require(t >= first && t <= last, std::string("the test ") + info_of(t).name + " is not one of this function's");
    require(possible(t), std::string("the test ") + info_of(t).name + " needs " + info_of(t).structure);
  }
  std::vector<AssumptionTest> out;
  for (int code = static_cast<int>(first); code <= static_cast<int>(last); code++) {
    const AssumptionTest t = static_cast<AssumptionTest>(code);
    if (asked.empty() ? possible(t) : std::find(asked.begin(), asked.end(), t) != asked.end()) {
      out.push_back(t);
    }
  }
  return out;
}

// The BART test of both functions: a model of the residuals, or their squares, against those of permuted ones. Short chains, and one: the permuted fits
// have the same settings, so the test's level does not depend on them or on the threads.
PermutationTest bart_test(const Table& data, const std::vector<double>& y, bool use_missing_data, bool missing_indicators, int num_trees,
                          int num_permutations, std::int32_t seed, int num_threads, const ShareDone& progress) {
  FitOptions o;
  o.num_trees = num_trees;
  o.num_burn_in = 100;
  o.num_samples = 200;
  o.num_chains = 1;
  o.has_seed = true;
  o.seed = seed;
  o.use_missing_data = use_missing_data;
  o.missing_indicators = missing_indicators;
  return permutation_test(data, y.data(), o, {}, num_permutations, num_threads, progress);
}

// The columns of the data that a model was built with, in their order and with their levels, as the data frame that R's model keeps
struct TrainingTable {
  std::vector<std::vector<std::int32_t>> codes;
  Table table;
  TrainingTable(const Table& given, const std::vector<TrainingColumn>& columns) {
    table.num_rows = given.num_rows;
    codes.reserve(columns.size());
    for (const TrainingColumn& c : columns) {
      const auto found = std::find_if(given.columns.begin(), given.columns.end(), [&](const Column& d) { return d.name == c.name; });
      require(found != given.columns.end(), "the data have no column \"" + c.name + "\"");
      Column column = *found;
      if (c.is_factor) {
        std::vector<int> place;  // of every level of the data given among the model's
        for (const std::string& level : found->levels) {
          const auto at = std::find(c.levels.begin(), c.levels.end(), level);
          place.push_back(at == c.levels.end() ? -1 : static_cast<int>(at - c.levels.begin()));
        }
        codes.emplace_back(static_cast<std::size_t>(given.num_rows));
        for (int i = 0; i < given.num_rows; i++) {
          const std::int32_t code = found->codes[i];
          require(code < 0 || place[code] >= 0, "column \"" + c.name + "\" has a level that the training data did not have");
          codes.back()[i] = code < 0 ? -1 : place[code];
        }
        column.levels = c.levels;
        column.codes = codes.back().data();
      }
      table.columns.push_back(std::move(column));
    }
  }
  TrainingTable(const TrainingTable&) = delete;
  TrainingTable& operator=(const TrainingTable&) = delete;
};

// The progress of a part of the work: from the share `from`, `size` of it
ShareDone part_of(const ShareDone& progress, double from, double size) {
  return !progress ? progress : ShareDone([=](double share) { return progress(from + size * share); });
}

}  // namespace

const char* assumption_test_name(AssumptionTest test) { return info_of(test).name; }
const char* assumption_test_structure(AssumptionTest test) { return info_of(test).structure; }

Results BartModel::check_homoskedasticity(const Table& training, const HomoskedasticityOptions& o, int num_threads, const ShareDone& progress) const {
  const Data& m = *data_;
  require(!m.scale_.classification, "the check of constant variance is for regression models");
  m.require_plain_fit("check_assumption_homoskedasticity()");
  require(o.num_folds == 0 || (o.num_folds >= 2 && o.num_folds <= m.num_rows_), "num_folds must be 0 (in-sample residuals), or at least 2 and at most the number of rows");
  require(o.num_permutations >= 1 && o.num_trees >= 1, "there must be at least one permutation and one tree");
  const std::vector<AssumptionTest> tests =
      tests_to_run(o.tests, AssumptionTest::breusch_pagan, AssumptionTest::bart, [](AssumptionTest) { return true; });
  const std::int32_t seed = o.has_seed ? o.seed : fresh_seed();
  const std::vector<double> x = m.encode_training(training);
  const int n = m.num_rows_;
  const bool with_bart = tests.back() == AssumptionTest::bart;
  const double share_of_folds = o.num_folds == 0 ? 0 : !with_bart ? 1 : static_cast<double>(o.num_folds) / (o.num_folds + o.num_permutations);

  std::vector<double> fitted = m.in_sample_;
  if (o.num_folds > 0) {
    // as R: models with the settings of this one, but one chain unless the user set their number
    ModelSpec spec = m.spec_;
    if (m.chains_follow_threads_) {
      spec.num_chains = 1;
    }
    TrainingData data;
    data.x = std::make_shared<const Predictors>(x, n, static_cast<int>(m.features_.size()), num_threads);
    data.y = m.y_;
    data.prior_variance = m.prior_variance_;
    const Settings& s = m.spec_.settings;
    fitted = bart::cross_validate(spec, data, random_folds(n, o.num_folds, seed), o.num_folds, {{s.k, s.nu, s.chisq_quantile, s.alpha, s.num_trees}},
                                  num_threads, builds_done(part_of(progress, 0, share_of_folds), o.num_folds));
  }
  std::vector<double> residuals(n);
  for (int i = 0; i < n; i++) {
    residuals[i] = m.y_[i] - fitted[i];
  }

  TestTable table;
  for (AssumptionTest test : tests) {
    if (test == AssumptionTest::bart) {
      std::vector<double> squares(n);
      for (int i = 0; i < n; i++) {
        squares[i] = residuals[i] * residuals[i];
      }
      const TrainingTable data(training, m.columns_);
      const PermutationTest t = bart_test(data.table, squares, m.use_missing_data_, m.missing_indicators_, o.num_trees, o.num_permutations, seed, num_threads,
                                          part_of(progress, share_of_folds, 1 - share_of_folds));
      table.add(test, t.fit, NaN, t.p_value, n);
    } else {
      const ScoreTest t = test == AssumptionTest::white
                              ? white_special_test(fitted, residuals)
                              : heteroskedasticity_score_test(Columns(x.data(), n, static_cast<int>(m.features_.size())), residuals, num_threads);
      table.add(test, t.statistic, t.df, t.p_value, t.n);
    }
  }
  Results out = table.results();
  out.push_back(cv_vector("residuals", std::move(residuals)));
  out.push_back(cv_vector("fitted", std::move(fitted)));
  return out;
}

Results BartModel::check_independence(const IndependenceOptions& o, int num_threads, const ShareDone& progress) const {
  const Data& m = *data_;
  require(!m.scale_.classification, "the check of independence is for regression models");
  m.require_plain_fit("check_assumption_independence()");
  const int n = m.num_rows_;
  const std::size_t rows = static_cast<std::size_t>(n);
  const auto finite = [](const std::vector<double>& v) { return std::none_of(v.begin(), v.end(), [](double x) { return std::isnan(x); }); };
  const bool order = !o.order.empty(), groups = !o.group.empty(), coordinates = !o.coordinates.empty();
  require(order || groups || coordinates, "give the structure along which rows could be dependent: an order, groups or coordinates");
  require(!order || o.order.size() == rows, "the order must have a value for each of the " + std::to_string(n) + " training rows");
  require(!groups || o.group.size() == rows, "the groups must have a value for each of the " + std::to_string(n) + " training rows");
  require(!coordinates || (o.num_coordinates >= 1 && o.coordinates.size() == rows * o.num_coordinates),
          "the coordinates must have a row for each of the " + std::to_string(n) + " training rows");
  require(finite(o.order) && finite(o.coordinates), "the order and the coordinates must not have missing values");
  require(o.max_lag >= 0 && o.k_neighbors >= 1 && o.num_permutations >= 1 && o.bart_permutations >= 1 && o.num_trees >= 1,
          "max_lag must not be negative, and k_neighbors, num_permutations, bart_permutations and num_trees must be at least 1");
  require(!coordinates || o.k_neighbors < n, "k_neighbors must be less than the number of rows, " + std::to_string(n));
  // the groups that occur, numbered from 0 (R's factor() has no others)
  std::vector<std::int32_t> group = o.group;
  int num_groups = 0;
  if (groups) {
    std::vector<std::int32_t> present = o.group;
    std::sort(present.begin(), present.end());
    present.erase(std::unique(present.begin(), present.end()), present.end());
    require(present.front() >= 0, "the groups must not have missing values");
    num_groups = static_cast<int>(present.size());
    require(num_groups >= 2, "there must be at least two groups");
    for (std::int32_t& g : group) {
      g = static_cast<std::int32_t>(std::lower_bound(present.begin(), present.end(), g) - present.begin());
    }
  }
  const std::vector<AssumptionTest> tests = tests_to_run(o.tests, AssumptionTest::ljung_box, AssumptionTest::bart_coordinates, [&](AssumptionTest t) {
    const std::string needs = info_of(t).structure;
    return needs == "order" ? order : needs == "groups" ? groups : coordinates;
  });
  const std::int32_t seed = o.has_seed ? o.seed : fresh_seed();
  std::vector<double> residuals = m.residuals();
  std::vector<double> in_order;
  if (order) {
    std::vector<std::size_t> place(rows);
    std::iota(place.begin(), place.end(), std::size_t{0});
    std::stable_sort(place.begin(), place.end(), [&](std::size_t a, std::size_t b) { return o.order[a] < o.order[b]; });
    for (std::size_t i : place) {
      in_order.push_back(residuals[i]);
    }
  }
  const auto fits_models = [](AssumptionTest t) {
    return t == AssumptionTest::bart_order || t == AssumptionTest::bart_groups || t == AssumptionTest::bart_coordinates;
  };
  const double share = 1.0 / std::max<std::ptrdiff_t>(1, std::count_if(tests.begin(), tests.end(), fits_models));
  double done = 0;
  TestTable table;
  const auto add = [&](AssumptionTest which, const IndependenceTest& t) {
    table.add(which, t.statistic, which == AssumptionTest::ljung_box ? t.df : NaN, t.p_value, t.n);
  };
  // each permutation test has a stream of its own, as in R (bart_independence_cpp)
  for (AssumptionTest test : tests) {
    if (test == AssumptionTest::ljung_box) {
      add(test, ljung_box(in_order, o.max_lag > 0 ? o.max_lag : std::max(1, std::min(10, n / 5))));
    } else if (test == AssumptionTest::durbin_watson) {
      add(test, durbin_watson(in_order, o.num_permutations, derive_seed(seed, 1)));
    } else if (test == AssumptionTest::groups) {
      add(test, group_test(residuals, std::vector<int>(group.begin(), group.end()), o.num_permutations, derive_seed(seed, 2)));
    } else if (test == AssumptionTest::morans_i) {
      add(test, morans_i(residuals, o.coordinates.data(), o.num_coordinates, o.k_neighbors, o.num_permutations, derive_seed(seed, 3)));
    } else {
      Table data;
      data.num_rows = n;
      if (test == AssumptionTest::bart_groups) {
        Column c;
        c.name = "group";
        c.codes = group.data();
        for (int g = 0; g < num_groups; g++) {
          c.levels.push_back(std::to_string(g));
        }
        data.columns.push_back(std::move(c));
      } else {
        const bool by_order = test == AssumptionTest::bart_order;
        for (int j = 0; j < (by_order ? 1 : o.num_coordinates); j++) {
          Column c;
          c.name = by_order ? "order" : "coordinate_" + std::to_string(j + 1);
          c.numbers = by_order ? o.order.data() : o.coordinates.data() + rows * j;
          data.columns.push_back(std::move(c));
        }
      }
      const PermutationTest t = bart_test(data, residuals, false, false, o.num_trees, o.bart_permutations, seed, num_threads, part_of(progress, done, share));
      done += share;
      table.add(test, t.fit, NaN, t.p_value, n);
    }
  }
  Results out = table.results();
  out.push_back(cv_vector("residuals", std::move(residuals)));
  return out;
}

Results BartModel::check_error_normality() const {
  const Data& m = *data_;
  require(!m.scale_.classification, "the check of normality is for regression models: a classification model has no residuals to check");
  m.not_of_a_quantile("check_assumption_error_normality()", "it does not assume normal errors.");
  m.require_fit();
  require(std::isnan(m.mean_num_clusters_), "check_assumption_error_normality(): a model with nonparametric_errors = TRUE does not assume normal errors. "
                                            "get_error_density() shows their distribution.");
  std::vector<double> residuals = m.residuals();
  const plot::ShapiroWilk shapiro = shapiro_wilk_of(residuals);
  const TTest centered = t_test(residuals);
  const int n = m.num_rows_;
  TestTable table;
  table.add(AssumptionTest::shapiro_wilk, shapiro.w, NaN, shapiro.p_value, std::min(n, 5000));
  table.add(AssumptionTest::t_test_mean_zero, centered.t, NaN, centered.p_value, n);
  Results out = table.results();
  out.erase(out.begin() + 2);  // df: R's data frame has none here
  out.push_back(cv_vector("residuals", std::move(residuals)));
  return out;
}

// ---- Models that are built in the background

namespace {

// R's duration_text(): a time for a message, in seconds up to two minutes
std::string duration_text(double minutes) {
  return minutes < 2 ? internal::r_number(std::nearbyint(60 * minutes)) + " seconds" : internal::r_number(std::nearbyint(10 * minutes) / 10) + " minutes";
}

const NamedArray* find_if_any(const Results& results, const char* name) {
  const auto at = std::find_if(results.begin(), results.end(), [&](const NamedArray& a) { return a.name == name; });
  return at == results.end() ? nullptr : &*at;
}

// R's background_convergence_line() and sampling_error_line(), "" without the arrays of ModelBuild::progress(true)
std::string convergence_lines(const Results& progress) {
  std::string out = internal::convergence_line(progress);
  if (out.empty()) {
    return out;
  }
  out += ".\n";
  if (const NamedArray* error = find_if_any(progress, "sampling_error"); error != nullptr) {
    const double value = error->values.at(0);
    out += "Sampling error of the mean prediction: " +
           (std::isnan(value) ? "NA (" + find(progress, "sampling_error_reason").texts.at(0) + ")"
                              : signif_fixed(value, 2) + " of the variance of y (" +
                                    std::to_string(static_cast<long long>(find(progress, "convergence_num_chains").values.at(0))) + " chains)") + ".\n";
  }
  return out;
}

}  // namespace

std::string internal::convergence_line(const Results& progress) {
  if (find_if_any(progress, "convergence_quantity") == nullptr) {
    return "";
  }
  if (const std::string reason = find(progress, "convergence_reason").texts.at(0); !reason.empty()) {
    return "Split R-hat: not known (" + reason + ")";
  }
  const auto number = [&](const char* name) { return static_cast<long long>(find(progress, name).values.at(0)); };
  const long long num_chains = number("convergence_num_chains"), every = number("convergence_every");
  const auto text = [](double x, int digits) { return std::isnan(x) ? std::string("NA") : fixed(x, digits); };
  const std::vector<std::string>& quantities = find(progress, "convergence_quantity").texts;
  const std::vector<double>&rhat = find(progress, "convergence_rhat").values, &ess = find(progress, "convergence_ess_bulk").values;
  std::string out;
  for (std::size_t i = 0; i < quantities.size(); i++) {
    out += (i == 0 ? "Split R-hat (ESS): " : ", ") + quantities[i] + " " + text(rhat.at(i), 3) + " (" + text(ess.at(i), 0) + ")";
  }
  return out + "; " + (num_chains == 1 ? std::string("the halves of 1 chain") : std::to_string(num_chains) + " chains") + " of " +
         std::to_string(number("convergence_num_draws_per_chain")) + " draws" + (every > 1 ? ", 1 of every " + std::to_string(every) + " used" : "");
}

std::string ModelBuild::text(const Results& progress, bool whole) {
  const auto number = [&](const char* name) { return find(progress, name).values.at(0); };
  const auto whole_number = [&](const char* name) { return std::to_string(static_cast<long long>(number(name))); };
  const std::string out = whole ? "A bartMachine model built in the background; bart_machine_wait() returns the model.\n" : "";
  if (number("failed") != 0) {
    return out + "The build failed: bart_machine_wait() gives the error.\n";
  }
  const bool done = number("done") != 0, stopped = number("stopped") != 0;
  const double remaining = number("time_remaining_estimate");
  // several models, or a cross-validation before the model
  const bool several = find(progress, "num_iterations").values.size() > 1 || find_if_any(progress, "cross_validated") != nullptr;
  return out + whole_number("num_samples_completed") + " / " + whole_number("num_samples") + " draws after the burn-in, " +
         internal::r_number(std::nearbyint(1000 * number("progress")) / 10) + (several ? "% of the work in " : "% of the iterations in ") + duration_text(number("time_elapsed_in_min")) +
         (stopped ? done ? " (stopped)" : " (stopping)" : done ? " (done)" : "") + ".\n" +
         (std::isnan(remaining) ? "" : "Estimated time until completion: " + duration_text(remaining) + ".\n") + convergence_lines(progress);
}

bool ModelBuild::supported() { return BART_HAS_BACKGROUND != 0; }

const char* ModelBuild::stop_text(bool was_running) {
  return was_running ? "Stopping: bart_machine_wait() returns the model with the draws that there are.\n" : "Nothing to stop: the build has ended.\n";
}

#if BART_HAS_BACKGROUND

// Its members have types of this file only, which g++ warns of where the file is included by another, as Go does; that is the only one
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wsubobject-linkage"
#endif
struct ModelBuild::State {
  using Clock = std::chrono::steady_clock;
  // What the thread says once to the one that started it. Not std::promise: with MinGW that uses std::call_once(), which needs variables of the DLL of libstdc++ that
  // other DLLs of its name lack (MSYS2's, and so Git's for Windows); a program that finds such a one first on the PATH does not start
  class Answer {
   public:
    // error: null if all is well. Only the first call counts
    void give(std::exception_ptr error) {
      const std::lock_guard<std::mutex> lock(mutex_);  // while it notifies too, so that nobody who has seen the answer destroys this meanwhile
      if (!given_) {
        given_ = true;
        error_ = std::move(error);
        changed_.notify_all();
      }
    }
    // Throws the error, if it is one
    void wait() {
      std::unique_lock<std::mutex> lock(mutex_);
      changed_.wait(lock, [this] { return given_; });
      if (error_) {
        std::rethrow_exception(std::exchange(error_, nullptr));
      }
    }

   private:
    std::mutex mutex_;
    std::condition_variable changed_;
    bool given_ = false;
    std::exception_ptr error_;
  };
  // What the thread does for the kinds of model that have no Problem; it has its own copy of what it was given, but for the table
  using Work = std::function<void(State&, const internal::Followed&)>;

  // what was given
  std::unique_ptr<const internal::RowsOfTable> data;
  std::vector<double> y;
  std::vector<std::int32_t> level;
  ExtendedFitOptions options;
  bool of_log = false;  // a plain model of log(y)
  int num_threads = 1;
  Clock::time_point start = Clock::now();  // of the model, after its cross-validation
  // what is made of it; one of the two, which the thread uses up
  std::unique_ptr<Problem> plain;
  std::unique_ptr<ExtendedProblem> extended;
  std::shared_ptr<ExtendedModel::Data::Fitted> fitted;  // for the checks of an extended model, as ExtendedModel::fit() keeps it
  ModelSpec asked;
  Work work;  // null for plain and extended
  std::atomic<BuildKind> kind{BuildKind::undecided};
  std::shared_ptr<Watch> watch;  // null: the draws of this kind of model are not shown, as in R
  // written by the thread, and read once it has ended. All empty: there is no model, and nothing says why (else: stopped in the burn-in)
  std::optional<BartModel> model;
  std::shared_ptr<const ExtendedModel::Data> extended_model;
  std::optional<WrapperModel> wrapper;
  std::optional<BcfModel> bcf;
  std::optional<Multiclass> multiclass;
  Results stats;  // of a cross-validation
  std::string nothing;

  std::atomic<bool> stopped{false}, given_up{false};
  std::atomic<double> cross_validated{NaN};      // the share of a cross-validation that is done; NaN: there is none
  std::atomic<double> cross_validation_work{0};  // relative to that of the model after it; known before the first report
  // The start waits for this: the arguments are checked, or wrong (the thread's exception)
  Answer checked;
#ifndef _WIN32
  const pid_t process = getpid();
  bool elsewhere() const { return getpid() != process; }  // in a fork, which does not have the thread
#else
  bool elsewhere() const { return false; }
#endif
  mutable std::mutex mutex;                // of the next four
  internal::BuildPlan plan;
  mutable std::optional<Results> convergence;  // of the complete model
  Background::Status last;                 // once its thread has been waited for
  std::unique_ptr<Background> background;  // null then. The last member: its thread uses the others

  State(const Table& table, const double* response, const std::int32_t* levels, const ExtendedFitOptions& given, int threads) : options(given), num_threads(threads) {
    require(table.num_rows > 0 && !table.columns.empty(), "the data are empty");
    require(response != nullptr || levels != nullptr, "there is no response");
    std::vector<int> all(static_cast<std::size_t>(table.num_rows));
    std::iota(all.begin(), all.end(), 1);
    data = std::make_unique<const internal::RowsOfTable>(table, all);
    if (response != nullptr) {
      y.assign(response, response + table.num_rows);
    } else {
      level.assign(levels, levels + table.num_rows);
    }
  }

  State(const Table& table, BuildKind k, int threads, Work w) : num_threads(threads), work(std::move(w)), kind(k) {
    require(table.num_rows > 0 && !table.columns.empty(), "the data are empty");
    std::vector<int> all(static_cast<std::size_t>(table.num_rows));
    std::iota(all.begin(), all.end(), 1);
    data = std::make_unique<const internal::RowsOfTable>(table, all);
  }

  void set_plan(internal::BuildPlan p) {
    const std::lock_guard<std::mutex> lock(mutex);
    plan = std::move(p);
  }
  void tell_checked() { checked.give(nullptr); }
  void unless_given_up() const {
    if (given_up.load()) {
      throw std::runtime_error("given up");
    }
  }

  void prepare(bool with_parts) {
    prepare_problem(with_parts);
    internal::BuildPlan p;
    p.num_chains = asked.num_chains;
    p.num_burn_in = asked.settings.num_burn_in;
    p.num_samples = asked.num_samples;
    p.thin = asked.settings.thin;
    p.num_iterations = {asked.num_iterations()};
    set_plan(std::move(p));
    kind.store(with_parts ? BuildKind::extended : BuildKind::model);
  }
  // Shows the draws, those of f(x) at the rows that summary() takes too. After prepare(), before the thread starts
  void show_draws() {
    std::vector<int> rows = internal::convergence_rows(ConvergenceOptions(), &data->table(), 0);
    for (int& i : rows) {
      i--;
    }
    watch = std::make_shared<Watch>(std::move(rows));
    (plain ? *plain : *extended->trees).spec.watch = watch;
  }
  // The arrays that progress(true) adds: R's background_convergence()
  Results convergence_so_far(bool running) const {
    if (!running) {
      const std::lock_guard<std::mutex> lock(mutex);
      if (convergence) {
        return *convergence;
      }
    }
    const Watch::Seen seen = watch->convergence(running ? 1 : num_threads);
    const std::string behind = seen.state == Watch::State::too_few        ? "too few draws after the burn-in"
                               : seen.state == Watch::State::chain_behind ? "chain " + std::to_string(seen.behind + 1) + " has far fewer draws than another"
                                                                          : "";
    std::vector<std::string> quantities = {"f(x)"};
    std::vector<double> rhat = {seen.f.rhat}, ess_bulk = {seen.f.ess_bulk}, ess_tail = {seen.f.ess_tail};
    if (seen.has_sigsq) {
      quantities.push_back("sigma^2");
      rhat.push_back(seen.sigsq.rhat);
      ess_bulk.push_back(seen.sigsq.ess_bulk);
      ess_tail.push_back(seen.sigsq.ess_tail);
    }
    const int num_quantities = static_cast<int>(quantities.size());
    const auto text = [](const char* name, std::string value) { return NamedArray{name, {}, {1}, {std::move(value)}}; };
    Results out = {{"convergence_quantity", {}, {num_quantities}, std::move(quantities)},
                   cv_vector("convergence_rhat", std::move(rhat)),
                   cv_vector("convergence_ess_bulk", std::move(ess_bulk)),
                   cv_vector("convergence_ess_tail", std::move(ess_tail)),
                   cv_vector("convergence_num_rows", {static_cast<double>(watch->rows().size())}),
                   cv_vector("convergence_num_chains", {static_cast<double>(seen.num_chains)}),
                   cv_vector("convergence_num_draws_per_chain", {static_cast<double>(seen.num_draws)}),
                   cv_vector("convergence_every", {static_cast<double>(seen.every)}),
                   text("convergence_reason", behind.empty() && std::isnan(seen.f.rhat) ? "the draws do not vary" : behind)};
    if (!seen.ordinal) {
      const double error = behind.empty() ? seen.sampling_error : NaN;
      out.push_back(cv_vector("sampling_error", {error}));
      out.push_back(text("sampling_error_reason", !std::isnan(error)    ? ""
                                                  : !behind.empty()     ? behind
                                                  : seen.censored       ? "the variance of a censored response is not known"
                                                  : seen.num_chains < 2 ? "one chain cannot show it: see num_chains"
                                                                        : "y does not vary"));
    }
    if (!running) {
      const std::lock_guard<std::mutex> lock(mutex);
      convergence = out;
    }
    return out;
  }
  void prepare_problem(bool with_parts) {
    const Table& table = data->table();
    const std::int32_t* levels = level.empty() ? nullptr : level.data();
    if (with_parts) {
      fitted = std::make_shared<ExtendedModel::Data::Fitted>(ExtendedModel::Data::Fitted{options, y, level});
    }
    if (with_parts && has_extended_parts(table, levels, options)) {
      extended = std::make_unique<ExtendedProblem>(table, y.data(), levels, options, num_threads);
      asked = extended->trees->spec;
      return;
    }
    if (with_parts) {
      static_cast<FitOptions&>(options) = plain_of_log(y.data(), options);
      y = log_of_response(y.data(), table.num_rows);
      of_log = true;
    }
    plain = std::make_unique<Problem>(table, y.data(), options, num_threads);
    asked = plain->spec;
  }

  // The cross-validation before a model. choose, with the arguments progress and ready of tune_plain(), does it and says how much of all the work that was
  void cross_validate(const internal::Followed& followed, const std::function<double(const ShareDone&, const Ready&)>& choose) {
    double reported = 0;  // a share of all the work
    const double share_of_cv = choose([&](double share) {
      unless_given_up();
      if (followed.stop->load()) {
        throw NothingBuilt("The build was stopped during the cross-validation, so no setting has been chosen yet and there is no model.");
      }
      reported = std::max(reported, std::min(share, 0.999));  // 1 is for the end
      cross_validated.store(reported);
      return true;
    }, followed.ready);
    cross_validation_work.store(share_of_cv / (1 - share_of_cv));
    cross_validated.store(1);
    start = Clock::now();
  }

  void run(const std::atomic<bool>& stop, const Background::Report& report) {
    internal::Followed followed;
    followed.begin = [&](const internal::BuildPlan& p) { set_plan(p); };
    followed.ready = [&] { tell_checked(); };
    followed.report = [&](const std::vector<int>& iterations) {
      unless_given_up();
      report(iterations);
      tell_checked();
    };
    followed.stop = &stop;
    if (work) {
      try {
        work(*this, followed);
      } catch (const NothingBuilt& e) {
        nothing = e.what();
      }
    } else {
      tell_checked();
    }
    if (plain || extended) {  // perhaps made by work
      build(followed);
    }
  }

  void build(const internal::Followed& followed) {
    const Course course = {start, followed.report, followed.stop};
    const auto keep = [&](ExtendedModel::Data d, const ModelSpec& built) {
      if (built.num_samples != asked.num_samples || built.num_chains != asked.num_chains) {  // stopped: the models that the checks build are like the one there is
        internal::as_built(fitted->options, built.num_samples, built.num_chains);
      }
      d.fitted = std::move(fitted);
      extended_model = std::make_shared<const ExtendedModel::Data>(std::move(d));
    };
    if (plain) {
      model = build_plain(*plain, options, num_threads, course);
      if (of_log && model) {
        keep(model_of_log(std::move(*model), options, options.prob_rule, options.num_variance_trees), plain->spec);
        model.reset();
      }
    } else {
      std::optional<ExtendedModel::Data> built =
          build_extended(*extended, data->table(), y.empty() ? nullptr : y.data(), level.empty() ? nullptr : level.data(), options, num_threads, course);
      if (built) {
        keep(std::move(*built), extended->trees->spec);
      }
    }
  }

  void begin() {
    const std::lock_guard<std::mutex> lock(mutex);
    background = std::make_unique<Background>([this](const std::atomic<bool>& stop, const Background::Report& report) {
      struct FreeInputs {  // however it ends
        State* s;
        ~FreeInputs() {
          s->plain.reset();
          s->extended.reset();
          s->work = nullptr;
          s->data.reset();
        }
      } const at_end{this};
      try {
        run(stop, report);
        tell_checked();
      } catch (...) {
        checked.give(std::current_exception());
        throw;
      }
    });
  }
  Background::Status status() const {
    const std::lock_guard<std::mutex> lock(mutex);
    return background ? background->status() : last;
  }
  // Whether it has ended; if so, its thread has too
  bool ended() {
    const std::lock_guard<std::mutex> lock(mutex);
    if (background) {
      Background::Status now = background->status();
      if (now.running) {
        return false;
      }
      last = std::move(now);
      background.reset();
    }
    return true;
  }
  void end_early() const {
    const std::lock_guard<std::mutex> lock(mutex);
    if (background) {
      background->stop();
    }
  }
};
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic pop
#endif

namespace {

// Every build whose thread has not been waited for. The object is never freed, as threads of the language may still ask when the program ends
class Builds {
 public:
  static Builds& all() {
    static Builds* const builds = new Builds;
    static const AtEnd at_end;
    static_cast<void>(at_end);
    return *builds;
  }

  void add(ModelBuild::State* s) {
    const std::lock_guard<std::mutex> lock(mutex_);
    wait_for_ended();
    used_.push_back(s);
  }

  // Nothing refers to s any more. This does not wait for its thread: a language may call it from its garbage collector
  void let_go(ModelBuild::State* s) {
    if (s->elsewhere()) {
      return;  // it is the parent's, and the memory of a fork is a copy
    }
    const std::lock_guard<std::mutex> lock(mutex_);
    s->given_up.store(true);
    used_.erase(std::remove(used_.begin(), used_.end(), s), used_.end());
    given_up_.push_back(s);
    wait_for_ended();
  }

  void end_all() {
    const std::lock_guard<std::mutex> lock(mutex_);
    for (ModelBuild::State* s : used_) {
      s->given_up.store(true);
    }
    for (ModelBuild::State* s : used_) {
      while (!s->elsewhere() && !s->ended()) {
        std::this_thread::sleep_for(std::chrono::milliseconds(1));
      }
    }
    for (ModelBuild::State* s : given_up_) {
      if (!s->elsewhere()) {
        delete s;
      }
    }
    given_up_.clear();
  }

 private:
  struct AtEnd {
    ~AtEnd() {
#ifndef _WIN32  // where the threads are gone by then, perhaps with a lock
      all().end_all();
#endif
    }
  };

  void wait_for_ended() {
    given_up_.erase(std::remove_if(given_up_.begin(), given_up_.end(),
                                   [](ModelBuild::State* s) {
                                     if (s->elsewhere() || !s->ended()) {
                                       return false;
                                     }
                                     delete s;
                                     return true;
                                   }),
                    given_up_.end());
  }

  std::mutex mutex_;
  std::vector<ModelBuild::State*> used_, given_up_;
};

std::shared_ptr<ModelBuild::State> start_build(std::unique_ptr<ModelBuild::State> made) {
  ModelBuild::State* const s = made.get();
  s->begin();
  s->checked.wait();  // throws what is wrong with the arguments
  Builds::all().add(s);
  return std::shared_ptr<ModelBuild::State>(made.release(), [](ModelBuild::State* state) { Builds::all().let_go(state); });
}

std::shared_ptr<ModelBuild::State> start_build(std::unique_ptr<ModelBuild::State> made, bool with_parts) {
  made->prepare(with_parts);
  made->show_draws();
  return start_build(std::move(made));
}

std::vector<double> copy_of(const double* values, const Table& data, const char* missing) {
  require(values != nullptr, missing);
  return std::vector<double>(values, values + data.num_rows);
}

}  // namespace

ModelBuild ModelBuild::fit(const Table& data, const double* y, const FitOptions& options, int num_threads) {
  require(y != nullptr, "there is no response");
  ExtendedFitOptions o;
  static_cast<FitOptions&>(o) = options;
  return ModelBuild(start_build(std::make_unique<State>(data, y, nullptr, o, num_threads), false));
}

ModelBuild ModelBuild::fit_extended(const Table& data, const double* y, const ExtendedFitOptions& options, int num_threads) {
  require(y != nullptr, "there is no response");
  return ModelBuild(start_build(std::make_unique<State>(data, y, nullptr, options, num_threads), true));
}

ModelBuild ModelBuild::fit_ordinal(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, int num_threads) {
  require(level != nullptr, "there is no response");
  return ModelBuild(start_build(std::make_unique<State>(data, nullptr, level, options, num_threads), true));
}

ModelBuild ModelBuild::fit_causal(const Table& covariates, const double* treatment, const double* y, const CausalFitOptions& options, int num_threads) {
  return ModelBuild(start_build(std::make_unique<State>(
      covariates, BuildKind::wrapper, num_threads,
      [=, z = copy_of(treatment, covariates, "there is no treatment"), response = copy_of(y, covariates, "there is no response")](State& s, const internal::Followed& followed) {
        s.wrapper = WrapperModel::causal(s.data->table(), z.data(), response.data(), options, num_threads, nullptr, &followed);
      })));
}

ModelBuild ModelBuild::fit_events(const Table& covariates, const double* time, const std::int32_t* event, const EventFitOptions& options, int num_threads) {
  require(event != nullptr, "there are no events");
  return ModelBuild(start_build(std::make_unique<State>(
      covariates, BuildKind::wrapper, num_threads,
      [=, times = copy_of(time, covariates, "there are no times"), events = std::vector<std::int32_t>(event, event + covariates.num_rows)](
          State& s, const internal::Followed& followed) {
        s.wrapper = WrapperModel::events(s.data->table(), times.data(), events.data(), options, num_threads, nullptr, &followed);
      })));
}

ModelBuild ModelBuild::fit_recurrent(const Table& covariates, const EventHistories& histories, const EventFitOptions& options, int num_threads) {
  require(histories.offsets != nullptr, "there are no histories");
  const std::vector<std::int32_t> offsets(histories.offsets, histories.offsets + covariates.num_rows + 1);
  require(offsets.front() == 0 && std::is_sorted(offsets.begin(), offsets.end()), "the offsets of the histories must start at 0 and not decrease");
  require(offsets.back() == 0 || histories.event_times != nullptr, "there are no event times");
  return ModelBuild(start_build(std::make_unique<State>(
      covariates, BuildKind::wrapper, num_threads,
      [=, times = std::vector<double>(histories.event_times, histories.event_times + offsets.back()),
       ends = copy_of(histories.end_time, covariates, "there are no ends of the histories")](State& s, const internal::Followed& followed) {
        s.wrapper = WrapperModel::recurrent_events(s.data->table(), {offsets.data(), times.data(), ends.data()}, options, num_threads, nullptr, &followed);
      })));
}

ModelBuild ModelBuild::fit_hurdle(const Table& covariates, const double* y, const HurdleFitOptions& options, int num_threads) {
  return ModelBuild(start_build(std::make_unique<State>(
      covariates, BuildKind::wrapper, num_threads, [=, response = copy_of(y, covariates, "there is no response")](State& s, const internal::Followed& followed) {
        s.wrapper = WrapperModel::two_parts(s.data->table(), response.data(), options, num_threads, nullptr, &followed);
      })));
}

ModelBuild ModelBuild::fit_count(const Table& covariates, const double* y, const CountFitOptions& options, int num_threads) {
  return ModelBuild(start_build(std::make_unique<State>(
      covariates, BuildKind::wrapper, num_threads, [=, response = copy_of(y, covariates, "there is no response")](State& s, const internal::Followed& followed) {
        s.wrapper = WrapperModel::counts(s.data->table(), response.data(), options, num_threads, nullptr, &followed);
      })));
}

ModelBuild ModelBuild::fit_bcf(const Table& covariates, const double* treatment, const double* y, const BcfFitOptions& options, int num_threads) {
  return ModelBuild(start_build(std::make_unique<State>(
      covariates, BuildKind::bcf, num_threads,
      [=, z = copy_of(treatment, covariates, "there is no treatment"), response = copy_of(y, covariates, "there is no response")](State& s, const internal::Followed& followed) {
        s.bcf = BcfModel::build(s.data->table(), z.data(), response.data(), options, num_threads, nullptr, &followed);
      })));
}

ModelBuild ModelBuild::fit_multiclass(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                                      int num_threads) {
  require(y != nullptr, "there is no response");
  return ModelBuild(start_build(std::make_unique<State>(
      data, BuildKind::multiclass, num_threads, [=, classes = std::vector<std::int32_t>(y, y + data.num_rows)](State& s, const internal::Followed& followed) {
        s.multiclass = Multiclass::build(s.data->table(), classes.data(), class_labels, options, num_threads, nullptr, &followed);
      })));
}

// draws_k: for the number of draws that the progress tells before the cross-validation is done, which can choose another one
static std::shared_ptr<ModelBuild::State> start_cv(std::unique_ptr<ModelBuild::State> made, const Options& options, bool draws_k, int num_threads) {
  made->set_plan(internal::BuildPlan(options, num_samples_of(options, draws_k), num_threads));
  made->cross_validated.store(0);
  return start_build(std::move(made));
}

ModelBuild ModelBuild::fit_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads) {
  refuse_heteroskedastic_cvs(options, cv);
  auto made = std::make_unique<State>(data, BuildKind::model, num_threads, [=](State& s, const internal::Followed& followed) {
    s.cross_validate(followed, [&](const ShareDone& progress, const Ready& ready) {
      Tuned best = tune_plain(s.data->table(), s.y.data(), options, cv, 0, DEFAULT_VARIANCE_PRIOR_SD, false, num_threads, progress, ready);
      static_cast<FitOptions&>(s.options) = options;
      best.set(s.options);
      s.stats = std::move(best.stats);
      return best.share_of_cv;
    });
    s.prepare(false);
  });
  made->y = copy_of(y, data, "there is no response");
  return ModelBuild(start_cv(std::move(made), options, options.classification && draws_k(options), num_threads));
}

ModelBuild ModelBuild::fit_regression_cv(const Table& data, const double* y, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads) {
  refuse_quantile_in_cv(options);
  require(!options.classification, "this cross-validation is for regression: y must be numeric");
  const BuildKind kind = options.log_response || options.heteroskedastic ? BuildKind::extended : BuildKind::undecided;
  auto made = std::make_unique<State>(data, kind, num_threads, [=](State& s, const internal::Followed& followed) {
    s.cross_validate(followed, [&](const ShareDone& progress, const Ready& ready) {
      s.options = options;
      Tuned best = tune_regression(s.data->table(), response_to_tune(s.data->table(), s.y.data(), options), s.options, cv, num_threads, progress, ready);
      s.stats = std::move(best.stats);
      return best.share_of_cv;
    });
    s.prepare(s.options.heteroskedastic || s.options.log_response);
  });
  made->y = copy_of(y, data, "there is no response");
  return ModelBuild(start_cv(std::move(made), options, false, num_threads));
}

ModelBuild ModelBuild::fit_ordinal_cv(const Table& data, const std::int32_t* level, const ExtendedFitOptions& options, const CvOptions& cv, int num_threads) {
  require(level != nullptr, "there is no response");
  auto made = std::make_unique<State>(data, BuildKind::extended, num_threads, [=](State& s, const internal::Followed& followed) {
    s.cross_validate(followed, [&](const ShareDone& progress, const Ready& ready) {
      Tuned best = tune_ordinal(s.data->table(), s.level.data(), options, cv, num_threads, progress, ready);
      s.options = options;
      best.set(s.options);
      s.stats = std::move(best.stats);
      return best.share_of_cv;
    });
    s.prepare(true);
  });
  made->level.assign(level, level + data.num_rows);
  return ModelBuild(start_cv(std::move(made), options, options.sample_k == 1, num_threads));
}

ModelBuild ModelBuild::fit_multiclass_cv(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                                         const CvOptions& cv, int num_threads) {
  require(y != nullptr, "there is no response");
  auto made = std::make_unique<State>(
      data, BuildKind::multiclass, num_threads, [=, classes = std::vector<std::int32_t>(y, y + data.num_rows)](State& s, const internal::Followed& followed) {
        MulticlassFitOptions chosen;
        s.cross_validate(followed, [&](const ShareDone& progress, const Ready& ready) {
          internal::MulticlassChoice best = internal::choose_multiclass(s.data->table(), classes.data(), class_labels, options, cv, num_threads, progress, ready);
          chosen = std::move(best.options);
          s.stats = std::move(best.stats);
          return best.share_of_cv;
        });
        s.multiclass = Multiclass::build(s.data->table(), classes.data(), class_labels, chosen, num_threads, nullptr, &followed);
      });
  return ModelBuild(start_cv(std::move(made), options, options.sample_k == 1, num_threads));
}

Results ModelBuild::progress(bool convergence, bool draws) const {
  const Background::Status status = state_->status();
  const double cross_validated = state_->cross_validated.load(), cross_validation_work = state_->cross_validation_work.load();
  internal::BuildPlan plan;  // read last, so that it is not older than the iterations
  {
    const std::lock_guard<std::mutex> lock(state_->mutex);
    plan = state_->plan;
  }
  const std::size_t C = static_cast<std::size_t>(plan.num_chains), M = plan.num_iterations.size();
  std::vector<double> iterations(C * M), num_iterations(plan.num_iterations.begin(), plan.num_iterations.end());
  double work_done = 0, work = 0, completed = plan.num_samples;
  for (std::size_t m = 0; m < M; m++) {
    double done = 0, num_samples = 0;
    for (std::size_t c = 0; c < C; c++) {
      const int i = m * C + c < status.progress.size() ? std::max(0, status.progress[m * C + c]) : 0;
      iterations[m * C + c] = i;
      done += i;
      num_samples += std::max(0, i + 1 - plan.num_burn_in) / plan.thin;  // every thin-th iteration after the burn-in
    }
    const double of_iteration = plan.work.empty() ? 1 : plan.work[m];
    work_done += of_iteration * done;
    work += of_iteration * num_iterations[m] * plan.num_chains;
    if (m >= plan.first_counted) {
      completed = std::min(completed, num_samples);
    }
  }
  double share = work_done / work;
  const bool cross_validates = !std::isnan(cross_validated);
  if (cross_validates) {  // until it is done, this is a share of all the work already
    share = cross_validated < 1 ? cross_validated : (cross_validation_work + share) / (cross_validation_work + 1);
  }
  const double minutes = status.seconds / 60;
  const bool stopped = state_->stopped.load();
  Results out = {cv_vector("iterations", std::move(iterations)),
                 cv_vector("num_iterations", std::move(num_iterations)),
                 cv_vector("num_samples", {static_cast<double>(plan.num_samples)}),
                 cv_vector("num_samples_completed", {completed}),
                 cv_vector("progress", {share}),
                 cv_vector("done", {status.running ? 0.0 : 1.0}),
                 cv_vector("stopped", {stopped ? 1.0 : 0.0}),
                 cv_vector("failed", {status.error.empty() ? 0.0 : 1.0}),
                 cv_vector("time_elapsed_in_min", {minutes}),
                 cv_vector("time_remaining_estimate", {share > 0 && status.running && !stopped ? minutes * (1 - share) / share : NaN})};
  if (!plan.models.empty()) {
    out[0].dim = {plan.num_chains, static_cast<int>(M)};
    out.push_back({"models", {}, {static_cast<int>(M)}, std::move(plan.models)});
  }
  if (cross_validates) {
    out.push_back(cv_vector("cross_validated", {cross_validated}));
  }
  if (draws && state_->watch != nullptr) {  // first, as the convergence takes its time
    const Watch::Draws seen = state_->watch->draws();
    std::vector<double> chain(seen.chain.begin(), seen.chain.end());
    for (double& c : chain) {
      c += 1;
    }
    out.push_back(cv_vector("draws_chain", std::move(chain)));
    out.push_back(cv_vector("draws_iteration", {seen.iteration.begin(), seen.iteration.end()}));
    if (!seen.sigsq.empty()) {
      out.push_back(cv_vector("draws_sigsq", seen.sigsq));
    }
    out.push_back(cv_vector("draws_num_leaves", {seen.num_leaves.begin(), seen.num_leaves.end()}));
    out.push_back(cv_vector("draws_num_burn_in", {static_cast<double>(plan.num_burn_in)}));
  }
  if (convergence && state_->watch != nullptr && status.error.empty()) {
    for (NamedArray& a : state_->convergence_so_far(status.running)) {
      out.push_back(std::move(a));
    }
  }
  return out;
}

bool ModelBuild::stop() const {
  if (state_->ended()) {
    return false;
  }
  state_->stopped.store(true);
  state_->end_early();
  return true;
}

bool ModelBuild::wait(double seconds) const {
  const auto start = State::Clock::now();
  while (!state_->ended()) {
    if (seconds >= 0 && std::chrono::duration<double>(State::Clock::now() - start).count() >= seconds) {
      return false;
    }
    check_for_interrupt();
    std::this_thread::sleep_for(std::chrono::milliseconds(2));
  }
  return true;
}

BuildKind ModelBuild::kind() const { return state_->kind.load(); }
bool ModelBuild::is_extended() const { return kind() == BuildKind::extended; }

// Throws unless there is a model
static void require_model(const Background::Status& status, bool there_is_one) {
  if (status.running) {
    throw std::runtime_error("the model is still being built");
  }
  if (!status.error.empty()) {
    throw std::runtime_error(status.error);
  }
  if (!there_is_one) {
    throw std::runtime_error("The build was stopped before the burn-in was over, so there are no draws to make a model of.");
  }
}

// What a build has made, if it is of this kind. made, nothing: written by the thread, and read only if it has ended
template <class M>
static const M& model_of(const Background::Status& status, BuildKind kind, BuildKind wanted, const M& made, const std::string& nothing) {
  static const char* const names[] = {"a plain model", "an extended model", "a multiclass model", "a model of one of the wrappers", "a Bayesian causal forest"};
  require(kind == wanted || kind == BuildKind::undecided, std::string("this build is of ") + names[std::max(0, static_cast<int>(kind))]);
  if (!status.running && status.error.empty() && !nothing.empty()) {
    throw std::runtime_error(nothing);
  }
  require_model(status, !status.running && static_cast<bool>(made));
  return made;
}

BartModel ModelBuild::model() const { return *model_of(state_->status(), kind(), BuildKind::model, state_->model, state_->nothing); }
ExtendedModel ModelBuild::extended_model() const {
  return ExtendedModel(model_of(state_->status(), kind(), BuildKind::extended, state_->extended_model, state_->nothing));
}
Multiclass ModelBuild::multiclass_model() const { return *model_of(state_->status(), kind(), BuildKind::multiclass, state_->multiclass, state_->nothing); }
WrapperModel ModelBuild::wrapper_model() const { return *model_of(state_->status(), kind(), BuildKind::wrapper, state_->wrapper, state_->nothing); }
BcfModel ModelBuild::bcf_model() const { return *model_of(state_->status(), kind(), BuildKind::bcf, state_->bcf, state_->nothing); }

Results ModelBuild::stats() const {
  require_model(state_->status(), true);
  if (state_->stats.empty() && !state_->nothing.empty()) {  // stopped before the choice
    throw std::runtime_error(state_->nothing);
  }
  return state_->stats;
}

void ModelBuild::end_all() { Builds::all().end_all(); }

#else  // no threads

struct ModelBuild::State {};

[[noreturn]] static void no_background() {
  throw std::runtime_error("building a model in the background (wait = FALSE) is not supported here: this build of bartMachine's engine has no threads");
}
ModelBuild ModelBuild::fit(const Table&, const double*, const FitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_extended(const Table&, const double*, const ExtendedFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_ordinal(const Table&, const std::int32_t*, const ExtendedFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_causal(const Table&, const double*, const double*, const CausalFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_events(const Table&, const double*, const std::int32_t*, const EventFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_recurrent(const Table&, const EventHistories&, const EventFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_hurdle(const Table&, const double*, const HurdleFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_count(const Table&, const double*, const CountFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_bcf(const Table&, const double*, const double*, const BcfFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_multiclass(const Table&, const std::int32_t*, const std::vector<std::string>&, const MulticlassFitOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_cv(const Table&, const double*, const FitOptions&, const CvOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_regression_cv(const Table&, const double*, const ExtendedFitOptions&, const CvOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_ordinal_cv(const Table&, const std::int32_t*, const ExtendedFitOptions&, const CvOptions&, int) { no_background(); }
ModelBuild ModelBuild::fit_multiclass_cv(const Table&, const std::int32_t*, const std::vector<std::string>&, const MulticlassFitOptions&, const CvOptions&, int) {
  no_background();
}
Results ModelBuild::progress(bool, bool) const { no_background(); }
bool ModelBuild::stop() const { no_background(); }
bool ModelBuild::wait(double) const { no_background(); }
BuildKind ModelBuild::kind() const { no_background(); }
bool ModelBuild::is_extended() const { no_background(); }
BartModel ModelBuild::model() const { no_background(); }
ExtendedModel ModelBuild::extended_model() const { no_background(); }
Multiclass ModelBuild::multiclass_model() const { no_background(); }
WrapperModel ModelBuild::wrapper_model() const { no_background(); }
BcfModel ModelBuild::bcf_model() const { no_background(); }
Results ModelBuild::stats() const { no_background(); }
void ModelBuild::end_all() {}

#endif

// ---------------------------------------------------------------------------------------------------------------------
// What the checks of bart_model_checks.cpp ask of a model (its functions hold the model)

internal::PlainMatrix internal::plain_matrix(const Table& data, const std::vector<TrainingColumn>& columns) {
  Table chosen;
  chosen.num_rows = data.num_rows;
  for (const TrainingColumn& c : columns) {
    chosen.columns.push_back(column_named(data, c.name));
  }
  const EngineTable table(columns.empty() ? data : chosen);
  ModelMatrix m = model_matrix(table.columns, table.n, false, nullptr, 0);
  return {std::move(m.x), std::move(m.names), std::move(m.data_column)};
}

// Of a regression or classification that is its trees alone. log_response: they are of log(y)
static internal::CheckSubject subject_of_trees(const BartModel& model, bool log_response) {
  using internal::CheckSubject;
  const auto& m = ModelAssembly::data(model);
  CheckSubject s;
  const bool classification = m.scale_.classification;
  s.kind = classification ? CheckSubject::Kind::classes : CheckSubject::Kind::regression;
  if (classification) {
    s.pred_type = "classification";
    s.levels = model.labels().empty() ? std::vector<std::string>{"1", "0"} : model.labels();
  }
  s.quantile = m.quantile_;
  s.log_response = log_response;
  s.use_missing_data = m.use_missing_data_;
  s.has_fit = !m.y_.empty();
  s.num_rows = m.num_rows_;
  s.y = m.y_;
  for (double& v : s.y) {
    v = classification ? 1 - v : v;
  }
  s.num_features = static_cast<int>(m.features_.size());
  s.feature_shares = model.inclusion_shares(false);
  for (const TrainingColumn& c : m.columns_) {
    if (!c.is_factor) {
      s.numeric_columns.push_back(c.name);
    }
  }
  s.design = [model](const Table& data) {
    const auto& d = ModelAssembly::data(model);
    return CheckSubject::Design{d.encode(data), d.features_};
  };
  s.at_new = [model, classification, log_response](const Table& data, const std::vector<double>& y, const std::vector<double>& upper, const double*, int num_threads, bool joint) {
    const std::size_t n = static_cast<std::size_t>(data.num_rows);
    CheckSubject::AtNew out;
    out.mean.resize(n);
    model.predict(data, num_threads, out.mean.data());
    if (classification) {
      out.probabilities = out.mean;
      for (const double p : out.mean) {
        out.probabilities.push_back(1 - p);
      }
      if (joint) {
        out.draws.resize(n * static_cast<std::size_t>(model.num_samples()));
        model.posterior(data, num_threads, out.draws.data());
      }
      return out;
    }
    std::vector<double> draws(n * static_cast<std::size_t>(model.num_samples()));
    model.posterior(data, num_threads, draws.data());
    out.scores = normal_scores(draws, model.sigsqs(), y, upper, model.num_samples(), num_threads, joint);
    for (std::size_t i = 0; log_response && i < n; i++) {
      out.scores.ln_density[i] -= y[i];  // log(y), whose density times 1 / y is that of y
    }
    return out;
  };
  s.replicates = [model, log_response](const Table& training, int num_draws, std::int32_t seed, int num_threads) {
    std::vector<double> draws(static_cast<std::size_t>(training.num_rows) * static_cast<std::size_t>(model.num_samples()));
    model.posterior(training, num_threads, draws.data());
    return normal_replicates(draws, model.sigsqs(), training.num_rows, model.num_samples(), log_response, num_draws, seed);
  };
  s.held_out = [model, log_response](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
    const auto& d = ModelAssembly::data(model);
    ModelSpec spec = d.spec_;
    if (d.chains_follow_threads_) {
      spec.num_chains = 1;  // so that the result does not depend on the number of threads
    }
    HeldOutData data;
    data.x = std::make_shared<const Predictors>(d.encode_training(training), d.num_rows_, static_cast<int>(d.features_.size()), num_threads);
    data.y = d.y_;
    data.prior_variance = d.prior_variance_;
    data.log_response = log_response;
    return held_out(spec, data, o, num_threads, builds_done(progress, o.num_folds));
  };
  s.held_out_probabilities = [held = s.held_out](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
    std::vector<double> p = held(training, o, num_threads, progress).mean;
    const std::size_t n = p.size();
    for (std::size_t i = 0; i < n; i++) {
      p.push_back(1 - p[i]);
    }
    return p;
  };
  return s;
}

internal::CheckSubject BartModel::check_subject() const {
  require(data_->whole_, "these are the trees of a model that has other parts too: give the check the whole model");
  return subject_of_trees(*this, false);
}

internal::CheckSubject ExtendedModel::check_subject() const {
  using internal::CheckSubject;
  const std::shared_ptr<const Data> shared = data_;
  const Data& d = *shared;
  const bool trees_alone = d.fit.num_linear == 0 && d.fit.num_groups == 0 && !d.fit.heteroskedastic && !d.fit.errors.any() && !d.censored && !d.ordinal &&
                           std::isnan(d.fit.quantile);  // a model of log(y)
  CheckSubject s = subject_of_trees(d.trees, d.fit.log_response);
  const bool classification = this->classification();
  s.quantile = d.fit.quantile;
  s.censored = d.censored;
  if (d.ordinal || classification) {
    s.kind = CheckSubject::Kind::classes;
    s.pred_type = d.ordinal ? "ordinal" : "classification";
    s.levels = d.labels;
  }
  s.numeric_columns.insert(s.numeric_columns.end(), d.linear_names.begin(), d.linear_names.end());
  s.has_fit = d.fitted != nullptr;
  if (trees_alone) {
    return s;
  }
  if (s.has_fit) {
    const Data::Fitted& f = *d.fitted;
    s.y = d.ordinal ? std::vector<double>(f.level.begin(), f.level.end()) : f.options.log_response ? log_of_response(f.y.data(), static_cast<int>(f.y.size())) : f.y;
    for (double& v : s.y) {
      v = classification ? 1 - v : v;
    }
    s.upper = f.options.y_upper;
  }
  s.design = [shared](const Table& data) {
    CheckSubject::Design out;
    out.x = ModelAssembly::encode(shared->trees, without_columns(data, not_of_the_trees(*shared), nullptr));
    out.names = shared->trees.features();
    const std::vector<double> linear = linear_columns(data, shared->linear_names);
    out.x.insert(out.x.end(), linear.begin(), linear.end());
    out.names.insert(out.names.end(), shared->linear_names.begin(), shared->linear_names.end());
    return out;
  };
  const auto range = [shared] { return shared->fit.scale.y_max - shared->fit.scale.y_min; };
  s.at_new = [shared, range, classification](const Table& data, const std::vector<double>& y, const std::vector<double>& upper, const double*, int num_threads, bool joint) {
    const Data& m = *shared;
    AugmentedPosterior p = extended_posterior(m, data, joint && m.ordinal, num_threads);
    CheckSubject::AtNew out;
    if (m.ordinal) {
      out.probabilities = std::move(p.class_probs);
      out.draws = std::move(p.class_draws);
      return out;
    }
    out.mean = reduce_matrix(p.draws.data(), p.n, p.num_samples, true, true, false);
    if (classification) {
      out.probabilities = out.mean;
      for (const double first : out.mean) {
        out.probabilities.push_back(1 - first);
      }
      if (joint) {
        out.draws = std::move(p.draws);
      }
      return out;
    }
    out.scores = m.fit.errors.any() ? error_mixture_scores(m.fit.errors, p.draws, y, range(), num_threads, joint)
                                    : normal_scores(p.draws, p.noise_variance, y, upper, p.num_samples, num_threads, joint);
    for (std::size_t i = 0; m.fit.log_response && i < y.size(); i++) {
      out.scores.ln_density[i] -= y[i];
    }
    return out;
  };
  s.replicates = [shared, range](const Table& training, int num_draws, std::int32_t seed, int num_threads) {
    const Data& m = *shared;
    const AugmentedPosterior p = extended_posterior(m, training, false, num_threads);
    return m.fit.errors.any() ? error_mixture_replicates(m.fit.errors, p.draws, p.n, range(), num_draws, seed)
                              : normal_replicates(p.draws, p.noise_variance, p.n, p.num_samples, m.fit.log_response, num_draws, seed);
  };
  // the settings and parts of the model again, from the training data
  const auto problem_of = [shared](const Table& training, int num_threads) {
    const Data::Fitted& f = *shared->fitted;
    require(training.num_rows == static_cast<int>(f.y.size() + f.level.size()), "the training data must have the rows the model was fitted to");
    return ExtendedProblem(training, f.level.empty() ? f.y.data() : nullptr, f.level.empty() ? nullptr : f.level.data(), f.options, num_threads);
  };
  const auto spec_of = [shared](const ExtendedProblem& problem) {
    ModelSpec spec = problem.trees->spec;
    if (shared->fitted->options.num_chains <= 0) {
      spec.num_chains = 1;
    }
    return spec;
  };
  s.held_out = [shared, problem_of, spec_of](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
    const ExtendedProblem problem = problem_of(training, num_threads);
    HeldOutData data;
    data.x = problem.trees->data.x;
    data.y = problem.trees->data.y;
    data.prior_variance = problem.trees->data.prior_variance;
    data.parts = problem.parts;
    data.log_response = shared->fitted->options.log_response;
    return held_out(spec_of(problem), data, o, num_threads, builds_done(progress, o.num_folds));
  };
  if (d.ordinal) {
    s.held_out_probabilities = [problem_of, spec_of](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
      const ExtendedProblem problem = problem_of(training, num_threads);
      const ModelSpec spec = seeded(spec_of(problem), o.seed);
      return ordinal_cross_validate(spec, problem.ordinal(), o.fold, o.num_folds, {{spec.settings.k, spec.settings.alpha, spec.settings.num_trees}}, num_threads,
                                    builds_done(progress, o.num_folds));
    };
  } else {
    s.held_out_probabilities = [held = s.held_out](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
      std::vector<double> p = held(training, o, num_threads, progress).mean;
      const std::size_t n = p.size();
      for (std::size_t i = 0; i < n; i++) {
        p.push_back(1 - p[i]);
      }
      return p;
    };
  }
  s.survival_at = [shared](const Table& data, const std::vector<double>& time, const std::vector<double>& times, bool log_scale, int num_threads) {
    const AugmentedPosterior p = extended_posterior(*shared, data, false, num_threads);
    const int G = p.num_samples, K = static_cast<int>(times.size());
    const std::vector<double> y = log_scale ? log_of_response(time.data(), p.n) : time;
    HeldOut out;
    out.cumulative_hazard = normal_scores(p.draws, p.noise_variance, y, std::vector<double>(time.size(), INF), G, num_threads).ln_density;
    for (double& h : out.cumulative_hazard) {
      h = -h;
    }
    out.hazard_variance = out.cumulative_hazard;
    const EventCurves curves = aft_curves(p.draws, p.noise_variance, p.n, G, times, log_scale, NaN, 0.95, num_threads);
    for (int j = 0; j < K; j++) {
      for (int i = 0; i < p.n; i++) {
        out.survival.push_back(curves.survival_mean[static_cast<std::size_t>(i) * K + j]);
      }
    }
    return out;
  };
  return s;
}

internal::CausalSubject BcfModel::causal_subject() const {
  internal::CausalSubject s = data_->fitted;
  s.columns = data_->columns;
  if (data_->imputer != nullptr) {
    s.impute = [imputer = data_->imputer](const Table& data) { return imputer->fill(data); };
  }
  if (s.has_fit) {
    s.propensity = find(data_->fit_results, "propensity").values;
    s.flagged = find(data_->fit_results, "flagged").values;
    for (const char* name : {"averaged_ate_draws", "att_draws", "atc_draws"}) {
      s.effect_draws.push_back(find(data_->summary, name).values);
    }
  }
  return s;
}

}  // namespace bart
