#include "bart_core.h"

#include "bart.hpp"
#include "bart_plot.hpp"

#include "bart_diagnostics.h"
#include "bart_model.h"
#include "bart_model_file.h"
#include "bart_options.h"
#include "bart_parallel.h"
#include "bart_preprocess.h"
#include "bart_refits.h"
#include "bart_rng.h"
#include "bart_summaries.h"

#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <numeric>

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
  EngineTable(const EngineTable&) = delete;
  EngineTable& operator=(const EngineTable&) = delete;
};

bool any_missing(const std::vector<double>& x) {
  return std::any_of(x.begin(), x.end(), [](double v) { return std::isnan(v); });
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
  double build_seconds_ = NaN;
  double sig_sq_est_ = NaN;           // the estimate of sigma^2 the prior is set from, on the scale of y
  std::vector<double> ks_record_;     // (num_iterations + 1) x num_chains, if k is sampled
  std::vector<double> y_, in_sample_; // the response, and the posterior mean of its fit (empty: not computed)

  ForestView view() const {
    return {spec_.num_samples, spec_.settings.num_trees, static_cast<int>(features_.size()), forest_.tree_start.data(),
            forest_.split_attribute.data(), forest_.value.data(), forest_.left_child.data(), forest_.missing_right.data()};
  }
  // the model matrix of new data
  std::vector<double> encode(const Table& data) const;
  // that of the training data, which a model does not keep
  std::vector<double> encode_training(const Table& training) const {
    require(num_rows_ == 0 || training.num_rows == num_rows_, "the training data must have the rows the model was fitted to");
    return encode(training);
  }
};

// A model from what the engine built of a problem (a friend of BartModel, which keeps its data private)
struct ModelAssembly {
  static BartModel make(const Problem& problem, const FitOptions& options, ModelResult&& result, int num_threads, double build_seconds = NaN) {
    const auto shared = std::make_shared<BartModel::Data>();
    BartModel::Data& m = *shared;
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
    m.num_threads_ = std::max(1, num_threads);
    m.chains_follow_threads_ = options.num_chains <= 0;
    m.build_seconds_ = build_seconds;
    if (!options.classification) {
      m.sig_sq_est_ = problem.spec.settings.sample_var_y * (m.scale_.y_max - m.scale_.y_min) * (m.scale_.y_max - m.scale_.y_min);
    }
    if (problem.spec.settings.sample_k) {
      m.ks_record_ = std::move(result.ks);
    }
    if (!result.in_sample_mean.empty()) {
      m.y_ = problem.data.y;
      m.in_sample_ = std::move(result.in_sample_mean);
    }
    return BartModel(shared);
  }
};

BartModel BartModel::fit(const Table& data, const double* y, const FitOptions& options, int num_threads, const ShareDone& progress) {
  const auto start = std::chrono::steady_clock::now();
  const Problem problem(data, y, options, num_threads);
  const double total = static_cast<double>(problem.spec.num_iterations()) * problem.spec.num_chains;
  // in_sample: the fit to the training data, for summary(), as R's run_in_sample = TRUE (it changes no draw)
  ModelResult result = build_model(problem.spec, problem.data.x, problem.data.y, true, num_threads, [&](const std::vector<int>& iterations) {
    double done = 0;
    for (int i : iterations) {
      done += std::max(i, 0);
    }
    report(progress, done / total);
  });
  const double seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
  return ModelAssembly::make(problem, options, std::move(result), num_threads, seconds);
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
  require(version == 1 || version == 2, "the model file has versions 1 and 2 for this kind of model");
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
  return write_model_file(s, version);
}

BartModel BartModel::deserialize(const unsigned char* data, std::size_t size) {
  require(data != nullptr, "this is not a file of a bartMachine model");
  require(model_file_version(data, size) != 3, "the file holds another kind of model (causal effects, survival, ...): load it as a WrapperModel");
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
  return BartModel(shared);
}

std::vector<double> BartModel::Data::encode(const Table& data) const {
  EngineTable table(data);
  for (const TrainingColumn& c : columns_) {
    const auto found = std::find_if(table.columns.begin(), table.columns.end(), [&](const DataColumn& d) { return d.name == c.name; });
    require(found != table.columns.end(), "the data have no column \"" + c.name + "\"");
    require(found->is_factor == c.is_factor, "column \"" + c.name + "\" must " + (c.is_factor ? "" : "not ") + "be a factor, as in the training data");
    // a missing value is missing in the indicators of all levels of the training data, also of those that the new data do not list
    for (const std::string& level : c.levels) {
      if (std::find(found->levels.begin(), found->levels.end(), level) == found->levels.end()) {
        found->levels.push_back(level);
      }
    }
  }
  ModelMatrix matrix = model_matrix(table.columns, table.n, missing_indicators_, &features_);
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
  bart::credible_intervals(draws_of_forest(data_->view(), data_->scale_, x.data(), data.num_rows), data.num_rows, data_->spec_.num_samples, conf_level, num_threads, ends);
}

void BartModel::prediction_intervals(const Table& data, double conf_level, int num_draws_per_row, int num_threads, double* ends) const {
  require(!data_->scale_.classification, "prediction intervals are not possible for classification");
  require(conf_level >= 0 && conf_level <= 1 && num_draws_per_row >= 0, "conf_level must be between 0 and 1 and num_draws_per_row not negative");
  const std::vector<double> x = data_->encode(data);
  bart::prediction_intervals(draws_of_forest(data_->view(), data_->scale_, x.data(), data.num_rows), data.num_rows, data_->spec_.num_samples, data_->kept_sigsqs_.data(),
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
  const std::vector<double> x = data_->encode_training(training);
  const std::vector<double> x_star = new_data == nullptr ? x : data_->encode(*new_data);
  const std::vector<double> w = bart::projection_weights(data_->view(), x.data(), training.num_rows, x_star.data(),
                                                         new_data == nullptr ? training.num_rows : new_data->num_rows, num_threads);
  std::copy(w.begin(), w.end(), weights);
}

NodeTable BartModel::node_table(const Table* training, int sample) const {
  const Data& m = *data_;
  require(sample >= 0 && sample < m.spec_.num_samples, "there is no such sample");
  const std::vector<double> x = training == nullptr ? std::vector<double>() : m.encode_training(*training);
  const bool classification = m.scale_.classification, built_here = m.num_iterations_ > 0;
  // as R's extract_raw_node_data(): sigma^2 of the iteration before the sample's and the prior variance of a leaf value, which a loaded model
  // does not know
  const Settings& s = m.spec_.settings;
  const double sigsq = sigsq_before_kept_sample(classification, built_here && !classification ? m.sigsq_record_.data() : nullptr, m.spec_.num_samples,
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

// The regularized incomplete beta function I_x(a, b), by the continued fraction of Lentz's method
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

// The p-value of R's t.test(x): of the mean being 0, two-sided
double t_test_p_value(const std::vector<double>& x) {
  const int n = static_cast<int>(x.size());
  if (n < 2) {
    return NaN;
  }
  const double mean = reduce_matrix(x.data(), n, 1, false, true, false)[0];
  double ss = 0;
  for (double v : x) {
    ss += (v - mean) * (v - mean);
  }
  const double se = std::sqrt(ss / (n - 1) / n);
  if (!(se > 0)) {
    return NaN;
  }
  const double t = mean / se, df = n - 1;
  return incomplete_beta(df / (df + t * t), df / 2, 0.5);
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

std::string BartModel::summary(const std::string& version, const std::vector<std::string>& labels, double prob_rule) const {
  const Data& m = *data_;
  const Settings& s = m.spec_.settings;
  const bool classification = m.scale_.classification;
  require(labels.empty() || labels.size() == 2, "a classification model has two labels, of the levels coded 1 and 0");
  require(std::isfinite(prob_rule) && prob_rule > 0 && prob_rule < 1, "prob_rule must be between 0 and 1");
  const bool built_here = m.num_iterations_ > 0;
  std::string out = "bartMachine v" + version + " for " + (classification ? "classification" : "regression") + "\n\n";
  if (m.use_missing_data_) {
    out += "Missing data feature ON\n";
  }
  if (s.dispersed_starts) {
    out += "Dispersed starting trees ON\n";
  }
  if (s.thin > 1) {
    out += "Thinning ON: 1 of every " + std::to_string(s.thin) + " sweeps after burn-in kept\n";
  }
  if (!m.ks_record_.empty()) {
    // the draws of the kept iterations of every chain, as R's after_burn_in_by_chain(): rows num_burn_in + thin - 1, num_burn_in + 2 thin - 1,
    // ... of the record (row 0: the start)
    const std::size_t rows = static_cast<std::size_t>(m.num_iterations_) + 1;
    const int per_chain = m.spec_.samples_per_chain();
    std::vector<double> k;
    for (int c = 0; c < m.spec_.num_chains; c++) {
      for (int j = 1; j <= per_chain; j++) {
        k.push_back(m.ks_record_[rows * c + s.num_burn_in + static_cast<std::size_t>(j) * s.thin - 1]);
      }
    }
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
    std::string cores = std::to_string(m.num_threads_) + (m.num_threads_ == 1 ? " core," : " cores,");
    if (!m.chains_follow_threads_) {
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
  // the convergence line, as R's convergence_summary_line(): none if it cannot be computed
  std::string convergence_line;
  try {
    const Convergence c = convergence();
    const int per_chain = std::min(m.spec_.samples_per_chain(), m.spec_.num_samples);
    const int num_chains = std::max(1, m.spec_.num_samples / per_chain);
    const std::string name = classification ? "num leaves" : "sigsq";
    if (std::isnan(c.rhat)) {
      convergence_line = "split R-hat for " + name + ": NA (too few draws per chain)";
    } else {
      convergence_line = "split R-hat for " + name + ": " + fixed(c.rhat, 3) + " (" + std::to_string(num_chains) +
                         (num_chains == 1 ? " chain, halves only" : " chains") + ")" +
                         (c.rhat > 1.01 ? "  > 1.01: the chains disagree, see bart_machine_convergence_diagnostics()" : "");
    }
  } catch (const std::exception&) {
    convergence_line.clear();
  }
  const std::string no_in_sample = built_here ? "\nno in-sample information available (use option run_in_sample = TRUE next time)\n"
                                              : "\nno in-sample information available (a model file does not keep it)\n";
  const int n = static_cast<int>(m.y_.size());
  if (!classification) {
    if (std::isfinite(m.sig_sq_est_)) {
      out += "\nsigsq est for y beforehand: " + r_text(r_round(m.sig_sq_est_, 3)) + " \n";
    }
    const double sigsq = reduce_matrix(m.kept_sigsqs_.data(), static_cast<int>(m.kept_sigsqs_.size()), 1, false, true, false)[0];
    out += "avg sigsq estimate after burn-in: " + r_text(r_round(sigsq, 5)) + " \n";
    if (!convergence_line.empty()) {
      out += convergence_line + " \n";
    }
    if (n > 0) {
      const RegressionErrors e = regression_errors(m.y_.data(), m.in_sample_.data(), n);
      out += "\nin-sample statistics:\n L1 = " + r_text(r_round(e.l1, 2)) + " \n L2 = " + r_text(r_round(e.l2, 2)) + " \n rmse = " +
             r_text(r_round(e.rmse, 2)) + " \n Pseudo-Rsq = " + r_cat(r_round(e.pseudo_rsq, 4));
      std::vector<double> residuals(n);
      for (int i = 0; i < n; i++) {
        residuals[i] = m.y_[i] - m.in_sample_[i];
      }
      // R tests 5000 of more residuals drawn at random; this, 5000 evenly spaced, as plot_check_assumptions()
      std::vector<double> tested = residuals;
      if (tested.size() > 5000) {
        std::vector<double> every;
        for (int i = 0; i < 5000; i++) {
          every.push_back(tested[static_cast<std::size_t>(static_cast<double>(i) * tested.size() / 5000)]);
        }
        tested = every;
      }
      double shapiro = NaN;
      try {
        shapiro = plot::shapiro_wilk(tested).p_value;
      } catch (const std::exception&) {
        shapiro = NaN;
      }
      out += "\np-val for shapiro-wilk test of normality of residuals: " + r_cat(r_round(shapiro, 5)) + " \n";
      out += "p-val for zero-mean noise: " + r_cat(r_round(t_test_p_value(residuals), 5)) + " \n";
    } else {
      out += no_in_sample;
    }
  } else {
    if (!convergence_line.empty()) {
      out += "\n" + convergence_line + "\n";
    }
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
  out += "\n";
  return out;
}

namespace {

// R's kept_draws_chain_layout(): the chains whose kept draws are compared (from 0) and the draws of each used, for quantities of the kept
// samples (pooled in chain order, share per chain, the last chain cut short when num_samples is not a multiple of num_chains)
struct KeptLayout {
  std::vector<int> chains;
  int length = 0, share = 0;
};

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

Results BartModel::convergence_diagnostics(const Table* training, const ConvergenceOptions& o, int num_threads) const {
  const Data& m = *data_;
  const Settings& s = m.spec_.settings;
  require(o.num_rows >= 0, "num_rows must not be negative");
  require(std::isfinite(o.rhat_threshold) && o.rhat_threshold >= 1, "rhat_threshold must be at least 1");
  require(o.geweke_frac1 > 0 && o.geweke_frac1 <= 1 && o.geweke_frac2 > 0 && o.geweke_frac2 <= 1, "geweke_frac1 and geweke_frac2 must be positive");
  require(o.geweke_frac1 + o.geweke_frac2 <= 1, "geweke_frac1 + geweke_frac2 must not exceed 1 (the first and last segments would overlap)");
  require(std::isfinite(o.geweke_z_threshold) && o.geweke_z_threshold >= 0, "geweke_z_threshold must not be negative");
  const bool built_here = m.num_iterations_ > 0;
  const int num_chains = m.spec_.num_chains;
  const KeptLayout layout = kept_layout(m.spec_.num_samples, num_chains);

  // the rows of f(x), 1-based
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
  require(rows.empty() || !built_here || n == m.num_rows_, "the training data must have the rows of the data the model was fitted to");

  // the quantities as draws x chains matrices, with the chains they are of
  struct Quantity {
    int code;
    double row;
    std::vector<double> draws;
    int length;
    std::vector<int> chains;
  };
  std::vector<Quantity> quantities;
  std::vector<int> all_chains(num_chains);
  std::iota(all_chains.begin(), all_chains.end(), 0);
  const std::size_t record_rows = static_cast<std::size_t>(m.num_iterations_) + 1;
  const int per_chain = m.spec_.samples_per_chain();
  // the kept iterations of every chain of a record, as R's after_burn_in_by_chain()
  const auto kept_of_record = [&](const auto& record) {
    std::vector<double> out;
    for (int c = 0; c < num_chains; c++) {
      for (int j = 1; j <= per_chain; j++) {
        out.push_back(static_cast<double>(record[record_rows * c + s.num_burn_in + static_cast<std::size_t>(j) * s.thin - 1]));
      }
    }
    return out;
  };
  // an imported model's chains are cut as those of f(x)
  const bool by_record = built_here && !m.num_leaves_record_.empty();
  if (!m.scale_.classification) {
    if (by_record) {
      quantities.push_back({0, NaN, kept_of_record(m.sigsq_record_), per_chain, all_chains});
    } else {
      quantities.push_back({0, NaN, to_chains(m.kept_sigsqs_, layout), layout.length, layout.chains});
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
    quantities.push_back({2, NaN, to_chains(leaves, layout), layout.length, layout.chains});
  }
  const int draws_per_chain = static_cast<int>(quantities.back().length);

  // f(x) at the rows: the posterior draws, on the probit scale for classification
  if (!rows.empty()) {
    std::vector<std::vector<double>> numbers(training->columns.size());
    std::vector<std::vector<std::int32_t>> codes(training->columns.size());
    Table subset;
    subset.num_rows = static_cast<int>(rows.size());
    for (std::size_t j = 0; j < training->columns.size(); j++) {
      const Column& from = training->columns[j];
      Column c;
      c.name = from.name;
      c.levels = from.levels;
      for (int r : rows) {
        if (from.numbers != nullptr) {
          numbers[j].push_back(from.numbers[r - 1]);
        }
        if (from.codes != nullptr) {
          codes[j].push_back(from.codes[r - 1]);
        }
      }
      c.numbers = from.numbers == nullptr ? nullptr : numbers[j].data();
      c.codes = from.codes == nullptr ? nullptr : codes[j].data();
      subset.columns.push_back(std::move(c));
    }
    const std::size_t nr = rows.size();
    std::vector<double> draws(nr * static_cast<std::size_t>(m.spec_.num_samples));
    posterior(subset, num_threads, draws.data());
    for (std::size_t i = 0; i < nr; i++) {
      std::vector<double> pooled(m.spec_.num_samples);
      for (int g = 0; g < m.spec_.num_samples; g++) {
        double v = draws[i + nr * g];
        if (m.scale_.classification) {
          v = probit_scale(v);
        }
        pooled[g] = v;
      }
      quantities.push_back({3, static_cast<double>(rows[i]), to_chains(pooled, layout), layout.length, layout.chains});
    }
  }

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
          one("draws_per_chain", draws_per_chain),
          one("thin", s.thin),
          one("draws_per_chain_f", layout.length),
          vec("chains_f", chains_f),
          vec("rows", rows_used),
          one("rhat_threshold", o.rhat_threshold),
          vec("geweke_frac", {o.geweke_frac1, o.geweke_frac2}),
          one("geweke_z_threshold", o.geweke_z_threshold),
          one("dispersed_starts", s.dispersed_starts ? 1 : 0),
          one("classification", m.scale_.classification ? 1 : 0)};
}

std::string BartModel::convergence_text(const Results& r, int max_rows_shown) {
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
  const double max_rhat = get1("max_rhat"), converged = get1("converged");
  const std::string thr = r_text(get1("rhat_threshold")), gthr = r_text(get1("geweke_z_threshold"));
  std::string out = "bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)\n";
  out += std::to_string(num_chains) + (num_chains == 1 ? " chain" : " chains") + " of " + r_cat(get1("draws_per_chain")) + " post burn-in draws each, " +
         (thin > 1 ? "thinned (1 of every " + std::to_string(thin) + " sweeps kept), " : "") +
         (dispersed ? "started from trees drawn from the prior\n" : "all started from stumps\n");
  if (num_chains == 1) {
    out += "Only one chain: R-hat compares the two halves of the chain only.\n";
  }
  static const char* const NAMES[] = {"sigsq", "k", "num_leaves"};
  for (int c = 0; c < 3; c++) {
    for (std::size_t i = 0; i < q; i++) {
      if (static_cast<int>(code[i]) == c) {
        char line[512];
        std::snprintf(line, sizeof line, "  %-12s R-hat %7s  ESS bulk %7s  ESS tail %7s  Geweke max|z| %5s", NAMES[c], fmt_num(rhat[i], 3).c_str(),
                      fmt_num(ess_bulk[i], 0).c_str(), fmt_num(ess_tail[i], 0).c_str(), fmt_num(z_max[i], 2).c_str());
        out += line;
        out += flag[i] != 0 ? "  <-- R-hat > " + thr : "";
        out += z_flag[i] != 0 ? "  <-- Geweke |z| > " + gthr : "";
        out += "\n";
        break;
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
    out += "  f(x) at " + std::to_string(nf) + " training rows (" + (classification ? "latent (probit)" : "response") + " scale; " +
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
    out += "WARNING: R-hat > " + thr + ": the chains do not agree; consider a longer burn-in (num_burn_in) or more iterations.\n";
  }
  return out;
}

std::vector<double> cross_validate(const Table& data, const double* y, const FitOptions& options, const Grid& grid, const std::vector<int>& fold,
                                   int num_folds, int num_threads, const ShareDone& progress) {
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
                              num_threads, builds_done(progress, num_folds * grid.num_points));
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

SelectedVariables select_variables(const Table& data, const double* y, const FitOptions& options, int num_replicates, int num_permutations,
                                   int num_trees, double alpha, int num_threads, const ShareDone& progress) {
  require(num_replicates >= 1 && num_permutations >= 2 && num_trees >= 1 && alpha > 0 && alpha < 1,
          "there must be a model to average, two permutations, a tree, and alpha between 0 and 1");
  Problem problem(data, y, options, num_threads);
  problem.spec.settings.num_trees = num_trees;
  SelectedVariables out;
  out.features = problem.matrix.names;
  const int p = static_cast<int>(out.features.size());
  const std::vector<double> shares = permuted_inclusion_proportions(problem.spec, problem.data, num_replicates, num_permutations, num_threads,
                                                                    builds_done(progress, num_replicates + num_permutations));
  for (int j = 0; j < p; j++) {
    out.inclusion.push_back(shares[static_cast<std::size_t>(j) * (num_permutations + 1)]);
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

}  // namespace bart
