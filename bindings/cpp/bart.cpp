#include "bart_core.h"

#include "bart.hpp"

#include "bart_diagnostics.h"
#include "bart_model.h"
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
        require(!from.levels.empty(), "the factor \"" + from.name + "\" has no levels");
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

// ---------------------------------------------------------------------------------------------------------------------
// The file: a header, then numbers, texts and arrays in a fixed order, little-endian whatever the machine

constexpr char MAGIC[8] = {'B', 'A', 'R', 'T', 'M', 'O', 'D', '\n'};
constexpr std::uint32_t FILE_VERSION = 1;

class Writer {
 public:
  void integer(std::int64_t v) {
    for (int b = 0; b < 8; b++) {
      bytes.push_back(static_cast<unsigned char>((static_cast<std::uint64_t>(v) >> (8 * b)) & 255));
    }
  }
  void number(double v) {
    std::int64_t bits;
    std::memcpy(&bits, &v, sizeof bits);
    integer(bits);
  }
  void text(const std::string& v) {
    integer(static_cast<std::int64_t>(v.size()));
    bytes.insert(bytes.end(), v.begin(), v.end());
  }
  template <class T>
  void integers(const std::vector<T>& x, int width) {
    integer(static_cast<std::int64_t>(x.size()));
    for (const T& v : x) {
      for (int b = 0; b < width; b++) {
        bytes.push_back(static_cast<unsigned char>((static_cast<std::uint32_t>(v) >> (8 * b)) & 255));
      }
    }
  }
  void numbers(const std::vector<double>& x) {
    integer(static_cast<std::int64_t>(x.size()));
    for (double v : x) {
      number(v);
    }
  }
  std::vector<unsigned char> bytes;
};

class Reader {
 public:
  Reader(const unsigned char* data, std::size_t size) : at_(data), left_(size) {}
  std::int64_t integer() {
    const unsigned char* p = take(8);
    std::uint64_t v = 0;
    for (int b = 0; b < 8; b++) {
      v |= static_cast<std::uint64_t>(p[b]) << (8 * b);
    }
    return static_cast<std::int64_t>(v);
  }
  int small_integer(int lowest, int highest) {
    const std::int64_t v = integer();
    require(v >= lowest && v <= highest, "the model file is damaged");
    return static_cast<int>(v);
  }
  double number() {
    const std::int64_t bits = integer();
    double v;
    std::memcpy(&v, &bits, sizeof v);
    return v;
  }
  std::string text() {
    const std::size_t size = length(1);
    const unsigned char* p = take(size);
    return std::string(p, p + size);
  }
  template <class T>
  std::vector<T> integers(int width) {
    std::vector<T> x(length(width));
    for (T& v : x) {
      const unsigned char* p = take(width);
      std::uint32_t bits = 0;
      for (int b = 0; b < width; b++) {
        bits |= static_cast<std::uint32_t>(p[b]) << (8 * b);
      }
      v = static_cast<T>(static_cast<std::int32_t>(bits));
    }
    return x;
  }
  std::vector<double> numbers() {
    std::vector<double> x(length(8));
    for (double& v : x) {
      v = number();
    }
    return x;
  }
  bool at_end() const { return left_ == 0; }

 private:
  const unsigned char* take(std::size_t size) {
    require(size <= left_, "the model file is damaged or cut short");
    const unsigned char* p = at_;
    at_ += size;
    left_ -= size;
    return p;
  }
  // of an array, which the rest of the file must be able to hold
  std::size_t length(int width) {
    const std::int64_t n = integer();
    require(n >= 0 && static_cast<std::uint64_t>(n) <= left_ / static_cast<std::size_t>(width), "the model file is damaged or cut short");
    return static_cast<std::size_t>(n);
  }
  const unsigned char* at_;
  std::size_t left_;
};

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
  struct TrainingColumn {
    std::string name;
    bool is_factor = false;
    std::vector<std::string> levels;
  };
  std::vector<TrainingColumn> columns_;
  bool use_missing_data_ = false, missing_indicators_ = false;
  std::vector<std::string> features_;
  ModelSpec spec_;
  ForestArrays forest_;
  ResponseScale scale_;
  std::vector<double> kept_sigsqs_;

  ForestView view() const {
    return {spec_.num_samples, spec_.settings.num_trees, static_cast<int>(features_.size()), forest_.tree_start.data(),
            forest_.split_attribute.data(), forest_.value.data(), forest_.left_child.data(), forest_.missing_right.data()};
  }
  // the model matrix of new data
  std::vector<double> encode(const Table& data) const;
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
  const auto shared = std::make_shared<Data>();
  Data& m = *shared;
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
  }
  return BartModel(shared);
}

std::vector<unsigned char> BartModel::serialize() const {
  const Data& m = *data_;
  Writer w;
  w.bytes.assign(MAGIC, MAGIC + sizeof MAGIC);
  w.integer(FILE_VERSION);
  w.integer(m.spec_.settings.classification);
  w.integer(m.spec_.settings.num_trees);
  w.integer(m.spec_.num_samples);
  w.integer(m.spec_.num_chains);
  w.integer(m.spec_.has_seed);
  w.integer(m.spec_.seed);
  w.integer(m.use_missing_data_);
  w.integer(m.missing_indicators_);
  w.number(m.scale_.y_min);
  w.number(m.scale_.y_max);
  w.integer(static_cast<std::int64_t>(m.columns_.size()));
  for (const Data::TrainingColumn& c : m.columns_) {
    w.text(c.name);
    w.integer(c.is_factor);
    w.integer(static_cast<std::int64_t>(c.levels.size()));
    for (const std::string& level : c.levels) {
      w.text(level);
    }
  }
  w.integer(static_cast<std::int64_t>(m.features_.size()));
  for (const std::string& name : m.features_) {
    w.text(name);
  }
  w.integers(m.forest_.tree_start, 4);
  w.integers(m.forest_.split_attribute, 4);
  w.integers(m.forest_.left_child, 4);
  w.integers(m.forest_.missing_right, 1);
  w.numbers(m.forest_.value);
  w.numbers(m.kept_sigsqs_);
  return std::move(w.bytes);
}

BartModel BartModel::deserialize(const unsigned char* data, std::size_t size) {
  require(data != nullptr && size >= sizeof MAGIC && std::memcmp(data, MAGIC, sizeof MAGIC) == 0, "this is not a file of a bartMachine model");
  Reader r(data + sizeof MAGIC, size - sizeof MAGIC);
  require(r.integer() == FILE_VERSION, "the model file was written by a later version of bartMachine");
  const auto shared = std::make_shared<Data>();
  Data& m = *shared;
  const int most = std::numeric_limits<int>::max();
  m.spec_.settings.classification = r.small_integer(0, 1) == 1;
  m.spec_.settings.num_trees = r.small_integer(1, most);
  m.spec_.num_samples = r.small_integer(1, most);
  m.spec_.num_chains = r.small_integer(1, most);
  m.spec_.has_seed = r.small_integer(0, 1) == 1;
  m.spec_.seed = r.small_integer(std::numeric_limits<int>::min(), most);
  m.use_missing_data_ = r.small_integer(0, 1) == 1;
  m.missing_indicators_ = r.small_integer(0, 1) == 1;
  m.scale_.classification = m.spec_.settings.classification;
  m.scale_.y_min = r.number();
  m.scale_.y_max = r.number();
  require(m.scale_.classification || (std::isfinite(m.scale_.y_min) && std::isfinite(m.scale_.y_max)), "the model file is damaged");
  const int num_columns = r.small_integer(1, most);
  for (int j = 0; j < num_columns; j++) {
    Data::TrainingColumn c;
    c.name = r.text();
    c.is_factor = r.small_integer(0, 1) == 1;
    const int num_levels = r.small_integer(0, most);
    for (int l = 0; l < num_levels; l++) {
      c.levels.push_back(r.text());
    }
    m.columns_.push_back(std::move(c));
  }
  const int num_features = r.small_integer(1, most);
  for (int j = 0; j < num_features; j++) {
    m.features_.push_back(r.text());
  }
  ForestArrays& f = m.forest_;
  f.tree_start = r.integers<int>(4);
  f.split_attribute = r.integers<std::int32_t>(4);
  f.left_child = r.integers<std::int32_t>(4);
  f.missing_right = r.integers<unsigned char>(1);
  f.value = r.numbers();
  m.kept_sigsqs_ = r.numbers();
  require(r.at_end() && f.split_attribute.size() == f.value.size() && f.left_child.size() == f.value.size() &&
              f.missing_right.size() == f.value.size() && !f.tree_start.empty() &&
              (m.scale_.classification || m.kept_sigsqs_.size() == static_cast<std::size_t>(m.spec_.num_samples)),
          "the model file is damaged");
  m.view().validate(f.value.size(), f.tree_start.size());
  return BartModel(shared);
}

std::vector<double> BartModel::Data::encode(const Table& data) const {
  const EngineTable table(data);
  for (const TrainingColumn& c : columns_) {
    const auto found = std::find_if(table.columns.begin(), table.columns.end(), [&](const DataColumn& d) { return d.name == c.name; });
    require(found != table.columns.end(), "the data have no column \"" + c.name + "\"");
    require(found->is_factor == c.is_factor, "column \"" + c.name + "\" must " + (c.is_factor ? "" : "not ") + "be a factor, as in the training data");
  }
  ModelMatrix matrix = model_matrix(table.columns, table.n, missing_indicators_, &features_);
  require(use_missing_data_ || !any_missing(matrix.x), "the data have missing values, and the model was built without use_missing_data");
  return std::move(matrix.x);
}

bool BartModel::classification() const { return data_->scale_.classification; }
int BartModel::num_samples() const { return data_->spec_.num_samples; }
int BartModel::num_trees() const { return data_->spec_.settings.num_trees; }
const std::vector<std::string>& BartModel::features() const { return data_->features_; }
const std::vector<double>& BartModel::sigsqs() const { return data_->kept_sigsqs_; }

void BartModel::predict(const Table& data, int num_threads, double* mean) const {
  const std::vector<double> x = data_->encode(data);
  bart::predict(data_->view(), data_->scale_, x.data(), data.num_rows, num_threads, nullptr, mean);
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
  return out;
}

}  // namespace bart
