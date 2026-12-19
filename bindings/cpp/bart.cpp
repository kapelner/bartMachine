#include "bart_core.h"

#include "bart.hpp"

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

  ForestView view() const {
    return {spec_.num_samples, spec_.settings.num_trees, static_cast<int>(features_.size()), forest_.tree_start.data(),
            forest_.split_attribute.data(), forest_.value.data(), forest_.left_child.data(), forest_.missing_right.data()};
  }
  // the model matrix of new data
  std::vector<double> encode(const Table& data) const;
};

// A model from what the engine built of a problem (a friend of BartModel, which keeps its data private)
struct ModelAssembly {
  static BartModel make(const Problem& problem, const FitOptions& options, ModelResult&& result) {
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
    return BartModel(shared);
  }
};

BartModel BartModel::fit(const Table& data, const double* y, const FitOptions& options, int num_threads, const ShareDone& progress) {
  const Problem problem(data, y, options, num_threads);
  const double total = static_cast<double>(problem.spec.num_iterations()) * problem.spec.num_chains;
  ModelResult result = build_model(problem.spec, problem.data.x, problem.data.y, false, num_threads, [&](const std::vector<int>& iterations) {
    double done = 0;
    for (int i : iterations) {
      done += std::max(i, 0);
    }
    report(progress, done / total);
  });
  return ModelAssembly::make(problem, options, std::move(result));
}

std::vector<BartModel> BartModel::replicates(const Table& data, const double* y, const FitOptions& options, int num_models, int num_threads,
                                             const ShareDone& progress) {
  require(num_models >= 1, "there must be at least one model");
  const Problem problem(data, y, options, num_threads);
  std::vector<ModelResult> results = bart::replicates(problem.spec, problem.data, num_models, num_threads, builds_done(progress, num_models));
  std::vector<BartModel> out;
  out.reserve(results.size());
  for (ModelResult& r : results) {
    out.push_back(ModelAssembly::make(problem, options, std::move(r)));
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

void BartModel::credible_intervals(const Table& data, double coverage, int num_threads, double* ends) const {
  require(coverage >= 0 && coverage <= 1, "coverage must be between 0 and 1");
  const std::vector<double> x = data_->encode(data);
  bart::credible_intervals(draws_of_forest(data_->view(), data_->scale_, x.data(), data.num_rows), data.num_rows, data_->spec_.num_samples, coverage, num_threads, ends);
}

void BartModel::prediction_intervals(const Table& data, double coverage, int draws_per_row, int num_threads, double* ends) const {
  require(!data_->scale_.classification, "prediction intervals are not possible for classification");
  require(coverage >= 0 && coverage <= 1 && draws_per_row >= 0, "coverage must be between 0 and 1 and draws_per_row not negative");
  const std::vector<double> x = data_->encode(data);
  bart::prediction_intervals(draws_of_forest(data_->view(), data_->scale_, x.data(), data.num_rows), data.num_rows, data_->spec_.num_samples, data_->kept_sigsqs_.data(),
                             coverage, draws_per_row, data_->spec_.has_seed ? data_->spec_.seed : fresh_seed(), num_threads, ends);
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
                                 int num_permutations, int num_threads, const ShareDone& progress) {
  require(num_permutations >= 1, "there must be at least one permutation");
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
  out.permuted_fits = permuted_fit(problem.spec, problem.data, permuted, num_permutations, 0.5, num_threads, builds_done(progress, num_permutations));
  // ties count: misclassification errors take few values
  const auto at_least_as_good = std::count_if(out.permuted_fits.begin(), out.permuted_fits.end(),
                                              [&](double v) { return options.classification ? v <= out.fit : v >= out.fit; });
  // the model counts as one of the samples, so the p-value is never 0 (Phipson and Smyth 2010)
  out.p_value = static_cast<double>(at_least_as_good + 1) / (num_permutations + 1);
  return out;
}

std::vector<double> replicate_inclusion(const Table& data, const double* y, const FitOptions& options, int num_models, bool count_trees,
                                        int num_threads, const ShareDone& progress) {
  require(num_models >= 1, "there must be at least one model");
  const Problem problem(data, y, options, num_threads);
  return bart::replicate_inclusion(problem.spec, problem.data, num_models, count_trees, num_threads, builds_done(progress, num_models));
}

Interactions replicate_interactions(const Table& data, const double* y, const FitOptions& options, int num_models, int num_threads,
                                    const ShareDone& progress) {
  require(num_models >= 1, "there must be at least one model");
  const Problem problem(data, y, options, num_threads);
  const std::vector<int> counts = bart::replicate_interactions(problem.spec, problem.data, num_models, num_threads, builds_done(progress, num_models));
  InteractionSummary s = summarize_interactions(counts.data(), static_cast<int>(problem.matrix.names.size()), num_models);
  return {std::move(s.mean), std::move(s.sd)};
}

std::vector<double> rmse_by_num_trees(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& num_trees,
                                      int num_replicates, bool in_sample, double held_out, int num_threads, const ShareDone& progress) {
  require(!options.classification, "the RMSE is for regression");
  require(!num_trees.empty() && num_replicates >= 1 && (in_sample || (held_out > 0 && held_out < 1)),
          "there must be numbers of trees, a replicate, and a share held out between 0 and 1");
  for (int m : num_trees) {
    require(m >= 1, "a model needs a tree");
  }
  const Problem problem(data, y, options, num_threads);
  return bart::rmse_by_num_trees(problem.spec, problem.data, num_trees, num_replicates, in_sample, held_out, num_threads,
                                 builds_done(progress, num_replicates * static_cast<int>(num_trees.size())));
}

std::vector<std::string> features_of(const Table& data, const FitOptions& options) {
  const EngineTable table(data);
  return model_matrix(table.columns, table.n, options.use_missing_data && options.missing_indicators, nullptr, options.factor_orders).names;
}

SelectedVariables select_variables(const Table& data, const double* y, const FitOptions& options, int num_for_average, int num_permutations,
                                   int num_trees, double alpha, int num_threads, const ShareDone& progress) {
  require(num_for_average >= 1 && num_permutations >= 2 && num_trees >= 1 && alpha > 0 && alpha < 1,
          "there must be a model to average, two permutations, a tree, and alpha between 0 and 1");
  Problem problem(data, y, options, num_threads);
  problem.spec.settings.num_trees = num_trees;
  SelectedVariables out;
  out.features = problem.matrix.names;
  const int p = static_cast<int>(out.features.size());
  const std::vector<double> shares = permuted_inclusion_proportions(problem.spec, problem.data, num_for_average, num_permutations, num_threads,
                                                                    builds_done(progress, num_for_average + num_permutations));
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
