#include "bart_core.h"

#include "bart_internal.hpp"
#include "bart_model_checks.hpp"

#include "bart_augment.h"
#include "bart_checks.h"
#include "bart_held_out.h"
#include "bart_refits.h"
#include "bart_rng.h"
#include "bart_summaries.h"
#include "bart_wrappers.h"

#include <algorithm>
#include <climits>
#include <cmath>
#include <numeric>
#include <set>

namespace bart {

namespace {

using internal::CheckSubject;
using CheckKind = CheckSubject::Kind;

void demand(bool ok, const std::string& message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

// ---- Results ----

template <class T>
void put(Results& r, const std::string& name, const std::vector<T>& v) {
  r.push_back({name, std::vector<double>(v.begin(), v.end()), {static_cast<int>(v.size())}});
}
void put(Results& r, const std::string& name, double v) { r.push_back({name, {v}, {1}}); }
void put_matrix(Results& r, const std::string& name, std::vector<double> v, int rows) {
  const int columns = rows > 0 ? static_cast<int>(v.size() / static_cast<std::size_t>(rows)) : 0;
  r.push_back({name, std::move(v), {rows, columns}});
}
void put_texts(Results& r, const std::string& name, std::vector<std::string> texts) {
  NamedArray a;
  a.name = name;
  a.dim = {static_cast<int>(texts.size())};
  a.texts = std::move(texts);
  r.push_back(std::move(a));
}
const NamedArray* find_or_null(const Results& r, const std::string& name) {
  for (const NamedArray& a : r) {
    if (a.name == name) {
      return &a;
    }
  }
  return nullptr;
}
const std::vector<std::string>& texts_named(const Results& r, const char* name) { return find(r, name).texts; }

std::string joined(const std::vector<std::string>& parts, const char* between) {
  std::string out;
  for (std::size_t i = 0; i < parts.size(); i++) {
    out += (i == 0 ? "" : between) + parts[i];
  }
  return out;
}

// ---- What the checks share ----

CheckSubject subject_of(const AnyModel& m) {
  if (m.trees != nullptr) {
    return m.trees->check_subject();
  }
  if (m.extended != nullptr) {
    return m.extended->check_subject();
  }
  if (m.multiclass != nullptr) {
    return m.multiclass->check_subject();
  }
  if (m.wrapper != nullptr) {
    return m.wrapper->check_subject();
  }
  demand(m.bcf != nullptr, "there is no model");
  CheckSubject s;
  s.r_class = "bartMachineBCF";
  return s;
}

// R's kind_for_checks()
void check_kind(const CheckSubject& s, const std::string& what) {
  demand(s.kind != CheckKind::survival, what + " does not support survival models: see check_survival_predictions().");
  demand(s.kind != CheckKind::other, what + " is for models of bartMachine(), bart_machine_count() and bart_machine_hurdle(); this object has the class \"" + s.r_class + "\".");
  demand(std::isnan(s.quantile), what + " does not support quantile models (this one was built with quantile = " + internal::r_number(s.quantile) +
                                     "): it models one quantile, not the distribution of the response. The share of held-out responses below it is k_fold_cv(..., quantile = )$share_below.");
}

bool of_wrapper(const CheckSubject& s) { return s.r_class != "bartMachine"; }

// R's need_training_rows(); here the caller also gives the table again
const Table& need_training(const CheckSubject& s, const Table* training, const std::string& what) {
  demand(s.has_fit, what + (of_wrapper(s) ? " needs the training data, which a model loaded from a file does not have: rebuild the model."
                                          : " needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model."));
  demand(training != nullptr, what + " needs the training data: give the table the model was fitted to, which it does not keep.");
  demand(training->num_rows == s.num_rows, "the training data must have the rows the model was fitted to");
  return *training;
}

double level_of(const CheckOptions& o, double otherwise = 0.95) {
  const double conf = std::isnan(o.conf_level) ? otherwise : o.conf_level;
  demand(conf > 0 && conf < 1, "conf_level must be between 0 and 1");
  return conf;
}
std::int32_t seed_of(const CheckOptions& o) { return o.has_seed ? o.seed : fresh_seed(); }

// R's check_folds(): 1, ..., K
struct CheckFolds {
  std::vector<int> fold;
  int num_folds = 0;
};
CheckFolds folds_of(const CheckOptions& o, int n, std::int32_t seed) {
  CheckFolds out;
  if (o.folds_vec.empty()) {
    demand(o.k_folds >= 2 && (std::isinf(o.k_folds) || o.k_folds <= n), "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).");
    out.num_folds = std::isinf(o.k_folds) ? n : static_cast<int>(o.k_folds);
    demand(out.num_folds >= 2, "folds_vec must have at least two folds.");
    out.fold = random_folds(n, out.num_folds, seed);
    return out;
  }
  demand(static_cast<int>(o.folds_vec.size()) == n, "folds_vec must have the fold of each of the " + std::to_string(n) + " training rows");
  std::vector<int> folds = o.folds_vec;
  std::sort(folds.begin(), folds.end());
  folds.erase(std::unique(folds.begin(), folds.end()), folds.end());
  demand(folds.size() >= 2, "folds_vec must have at least two folds.");
  out.num_folds = static_cast<int>(folds.size());
  for (const int f : o.folds_vec) {
    out.fold.push_back(static_cast<int>(std::lower_bound(folds.begin(), folds.end(), f) - folds.begin()) + 1);
  }
  return out;
}
HeldOutOptions held_out_options_of(const CheckFolds& folds, std::int32_t seed) {
  HeldOutOptions h;
  h.fold = folds.fold;
  h.num_folds = folds.num_folds;
  h.seed = seed;
  return h;
}

bool has_missing(const Table& t) {
  for (const Column& c : t.columns) {
    for (int i = 0; i < t.num_rows; i++) {
      if (c.codes != nullptr ? c.codes[i] < 0 : c.numbers != nullptr && std::isnan(c.numbers[i])) {
        return true;
      }
    }
  }
  return false;
}
void refuse_incomplete(const CheckSubject& s, const Table& new_data) {
  demand(of_wrapper(s) || s.use_missing_data || !has_missing(new_data), "new_data has rows with missing values, which this model cannot predict: leave them out.");
}

std::vector<double> ln_of(const std::vector<double>& x) { return log_of_response(x.data(), static_cast<int>(x.size())); }
std::vector<double> exp_of(std::vector<double> x) {
  exp_in_place(x.data(), x.size());
  return x;
}

// R's check_new_responses(). The responses as CheckSubject::y has them
std::vector<double> new_responses(const CheckSubject& s, const CheckOptions& o, std::vector<double>& upper) {
  const int n = o.new_data->num_rows;
  demand(n >= 1, "new_data has no rows");
  std::vector<double> y = o.new_y;
  demand(static_cast<int>(y.size()) == n && std::none_of(y.begin(), y.end(), [](double v) { return std::isnan(v); }), "new_y must have a value, not missing, for each row of new_data.");
  if (s.kind == CheckKind::classes) {
    const bool binary = s.pred_type == "classification";
    for (double& v : y) {
      demand(v == std::floor(v) && v >= 0 && v < static_cast<double>(s.levels.size()), "new_y has levels the model was not trained on: " + internal::r_number(v) + ".");
      v = binary ? 1 - v : v;
    }
  } else {
    for (const double v : y) {
      demand(std::isfinite(v), "new_y must have finite numbers");
      demand(s.kind == CheckKind::regression || v >= 0, "new_y must not be negative");
      demand(s.kind != CheckKind::count || v == std::floor(v), "new_y must have whole numbers: the model is of counts.");
      demand(!s.log_response || v > 0, "new_y must be positive: the model is one of log(y).");
    }
  }
  if (!o.new_y_upper.empty()) {
    upper = o.new_y_upper;
    demand(static_cast<int>(upper.size()) == n, "new_y_upper must have a value for each row of new_data");
    bool fine = s.kind == CheckKind::regression && s.censored;
    for (int i = 0; fine && i < n; i++) {
      fine = upper[i] >= y[i];
    }
    demand(fine, "new_y_upper is for models built with censored or y_upper, and must not be below new_y.");
  }
  demand(o.new_exposure.empty() || s.kind == CheckKind::count, "new_exposure is for count models.");
  return s.log_response ? ln_of(y) : y;
}

// R's predictions_to_check()
struct Predictions {
  PredictiveScores scores;
  std::vector<double> mean, probabilities, draws, y;  // draws: joint, as CheckSubject::AtNew has them
  CheckFolds folds;  // without folds: new data
};
Predictions predictions_of(const CheckSubject& s, const Table* training, const CheckOptions& o, std::int32_t seed, int num_threads, const ShareDone& progress,
                           const std::string& what, bool joint = false) {
  demand((o.new_data == nullptr) == o.new_y.empty(), "Give new_data and new_y together.");
  Predictions out;
  if (o.new_data != nullptr) {
    std::vector<double> upper;
    out.y = new_responses(s, o, upper);
    refuse_incomplete(s, *o.new_data);
    std::vector<double> exposure = o.new_exposure;
    if (exposure.size() == 1) {
      exposure.assign(out.y.size(), exposure[0]);
    }
    demand(exposure.empty() || exposure.size() == out.y.size(), "new_exposure must have one number, or one for each row of new_data");
    CheckSubject::AtNew at = s.at_new(*o.new_data, out.y, upper, exposure.empty() ? nullptr : exposure.data(), num_threads, joint);
    out.scores = std::move(at.scores);
    out.mean = std::move(at.mean);
    out.probabilities = std::move(at.probabilities);
    out.draws = std::move(at.draws);
    return out;
  }
  const Table& table = need_training(s, training, what);
  out.folds = folds_of(o, s.num_rows, seed);
  out.y = s.y;
  const HeldOutOptions h = held_out_options_of(out.folds, seed);
  if (s.kind == CheckKind::classes) {
    out.probabilities = s.held_out_probabilities(table, h, num_threads, progress);
  } else {
    HeldOut held = s.held_out(table, h, num_threads, progress);
    out.scores = std::move(held.scores);
    out.mean = std::move(held.mean);
  }
  return out;
}

void put_folds(Results& r, const CheckFolds& folds) {
  if (folds.num_folds > 0) {
    put(r, "folds", folds.fold);
  }
}

// The columns of tests: a row each
struct TestRows {
  std::vector<std::string> level, test;
  std::vector<double> statistic, df, p_value, n;
  void add(const std::string& name, const CheckTest& t, std::size_t num_records) {
    test.push_back(name);
    statistic.push_back(t.statistic);
    df.push_back(t.df);
    p_value.push_back(t.p_value);
    n.push_back(static_cast<double>(num_records));
  }
  void put_into(Results& r) const {
    if (!level.empty()) {
      put_texts(r, "table.level", level);
    }
    put_texts(r, "table.test", test);
    put(r, "table.statistic", statistic);
    put(r, "table.df", df);
    put(r, "table.p_value", p_value);
    put(r, "table.n", n);
  }
};

}  // namespace

Results check_calibration(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads, const ShareDone& progress) {
  const std::string what = "check_calibration()";
  const CheckSubject s = subject_of(model);
  check_kind(s, what);
  demand(o.num_bins >= 2, "num_bins must be at least 2");
  demand(o.num_groups >= 1 || o.num_groups == -1, "num_groups must be at least 1");
  demand(o.coverage_level > 0 && o.coverage_level < 1, "coverage_level must be between 0 and 1");
  const double conf = level_of(o);
  const std::int32_t seed = seed_of(o);
  const Predictions checked = predictions_of(s, training, o, seed, num_threads, progress, what, true);
  const std::size_t n = checked.y.size();
  Results out;
  TestRows tests;
  if (s.kind == CheckKind::classes) {
    const std::size_t num_shown = s.pred_type == "classification" ? 1 : s.levels.size();  // the other level of a binary model says the same
    const std::size_t G = checked.draws.size() / (n * num_shown);               // posterior draws of every level
    std::vector<std::string> bin_level;
    std::vector<double> predicted, observed, lower, upper, count, error;
    for (std::size_t l = 0; l < num_shown; l++) {
      std::vector<double> prob, outcome;
      for (std::size_t i = 0; i < n; i++) {
        prob.push_back(std::min(std::max(checked.probabilities[l * n + i], 0.0), 1.0));  // rounding may have put it just outside
        outcome.push_back(checked.y[i] == static_cast<double>(l) ? 1 : 0);
      }
      const ProbabilityCalibration c = probability_calibration(prob.data(), outcome.data(), static_cast<int>(n), o.num_bins, conf,
                                                               checked.draws.empty() ? nullptr : checked.draws.data() + l * n * G, static_cast<int>(G));
      tests.level.insert(tests.level.end(), 2, s.levels[l]);
      tests.add("location", c.location, n);
      tests.add("spread", c.spread, n);
      bin_level.insert(bin_level.end(), c.count.size(), s.levels[l]);
      predicted.insert(predicted.end(), c.predicted.begin(), c.predicted.end());
      observed.insert(observed.end(), c.observed.begin(), c.observed.end());
      lower.insert(lower.end(), c.lower.begin(), c.lower.end());
      upper.insert(upper.end(), c.upper.begin(), c.upper.end());
      count.insert(count.end(), c.count.begin(), c.count.end());
      error.push_back(c.error);
    }
    tests.put_into(out);
    put_texts(out, "bins.level", bin_level);
    put(out, "bins.predicted", predicted);
    put(out, "bins.observed", observed);
    put(out, "bins.lower", lower);
    put(out, "bins.upper", upper);
    put(out, "bins.n", count);
    put(out, "calibration_error", error);
    put_texts(out, "shown_levels", std::vector<std::string>(s.levels.begin(), s.levels.begin() + static_cast<std::ptrdiff_t>(num_shown)));
    put_matrix(out, "p_hat", checked.probabilities, static_cast<int>(n));
    put_texts(out, "levels", s.levels);
  } else {
    const std::vector<double> u = integral_transforms(checked.scores.below, checked.scores.at_most, seed);
    const UniformityTests t = uniformity_tests(u, checked.scores.covariance);  // new data: what the model has wrong is shared by all records
    tests.add("location", t.location, n);
    tests.add("spread", t.spread, n);
    tests.add("skewness", t.skewness, n);
    tests.add("omnibus", t.omnibus, n);
    const CoverageByPrediction by_prediction = coverage_by_prediction(u, checked.mean, s.log_response, o.num_groups == -1 ? 4 : o.num_groups, o.coverage_level, conf);
    tests.add("coverage", by_prediction.test, n);
    tests.put_into(out);
    put(out, "pit", u);
    const Histogram h = uniform_histogram(u, o.num_bins, conf);
    std::vector<double> from, to, levels;
    for (int b = 0; b < o.num_bins; b++) {
      from.push_back(static_cast<double>(b) / o.num_bins);
      to.push_back(static_cast<double>(b + 1) / o.num_bins);
    }
    put(out, "histogram.from", from);
    put(out, "histogram.to", to);
    put(out, "histogram.density", h.density);
    put(out, "histogram.lower", std::vector<double>(from.size(), h.lower));
    put(out, "histogram.upper", std::vector<double>(from.size(), h.upper));
    for (int l = 1; l <= 99; l++) {
      levels.push_back(l / 100.0);
    }
    const CoverageCurve c = coverage_curve(u, levels, conf);
    put(out, "coverage.level", levels);
    put(out, "coverage.coverage", c.coverage);
    put(out, "coverage.lower", c.lower);
    put(out, "coverage.upper", c.upper);
    put(out, "coverage_by_prediction.from", by_prediction.from);
    put(out, "coverage_by_prediction.to", by_prediction.to);
    put(out, "coverage_by_prediction.n", by_prediction.count);
    put(out, "coverage_by_prediction.coverage", by_prediction.coverage);
    put(out, "coverage_by_prediction.lower", by_prediction.lower);
    put(out, "coverage_by_prediction.upper", by_prediction.upper);
    put(out, "coverage_level", o.coverage_level);
  }
  put_folds(out, checked.folds);
  put(out, "conf_level", conf);
  put_texts(out, "check", {"check_calibration"});
  return out;
}

Results log_predictive_density(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads, const ShareDone& progress) {
  const std::string what = "log_predictive_density()";
  const CheckSubject s = subject_of(model);
  check_kind(s, what);
  const Predictions checked = predictions_of(s, training, o, seed_of(o), num_threads, progress, what);
  std::vector<double> pointwise = checked.scores.ln_density;
  if (s.kind == CheckKind::classes) {
    const std::size_t n = checked.y.size();
    pointwise.clear();
    for (std::size_t i = 0; i < n; i++) {
      pointwise.push_back(std::max(checked.probabilities[static_cast<std::size_t>(checked.y[i]) * n + i], 1e-15));
    }
    pointwise = ln_of(pointwise);
  }
  const LogScore score = log_score(pointwise);
  Results out;
  put(out, "table.log_density", score.sum);
  put(out, "table.se", score.se);
  put(out, "table.mean", score.mean);
  put(out, "table.n", static_cast<double>(pointwise.size()));
  put(out, "pointwise", pointwise);
  put_folds(out, checked.folds);
  put_texts(out, "check", {"log_predictive_density"});
  return out;
}

// ---- Posterior predictive checks ----

namespace {

const char* const STATISTICS[] = {"mean", "variance", "skewness", "min", "max", "share_zeros"};  // in the order of SampleStatistic
constexpr int NUM_STATISTICS = 6;

int statistic_number(const std::string& name) {
  const auto found = std::find(std::begin(STATISTICS), std::end(STATISTICS), name);
  demand(found != std::end(STATISTICS), "statistics must have names of statistics (" + joined(std::vector<std::string>(STATISTICS, STATISTICS + NUM_STATISTICS), ", ") +
                                            ") or functions of a vector of responses.");
  return static_cast<int>(found - std::begin(STATISTICS));
}

// R's statistics_to_check(): the built-in statistics (-1: a function) and the names of all
struct StatisticsToCheck {
  std::vector<int> number;
  std::vector<std::string> name;
};
StatisticsToCheck statistics_of(const CheckOptions& o, CheckKind kind, const std::vector<double>& y) {
  std::vector<std::string> given = o.statistics;
  demand(o.statistic_names.empty() || o.statistic_names.size() == given.size(), "there must be a name, or none, for each of the statistics");
  if (given.empty()) {
    if (kind == CheckKind::regression) {
      given = {"variance", "skewness", "min", "max"};
      if (std::find(y.begin(), y.end(), 0.0) != y.end()) {
        given.push_back("share_zeros");
      }
    } else {
      given = {"share_zeros", "variance", "skewness", "max"};
    }
  }
  StatisticsToCheck out;
  std::set<std::string> taken;
  for (std::size_t i = 0; i < given.size(); i++) {
    out.number.push_back(given[i].empty() ? -1 : statistic_number(given[i]));
    out.name.push_back(!o.statistic_names.empty() && !o.statistic_names[i].empty() ? o.statistic_names[i] : given[i].empty() ? "statistic_" + std::to_string(i + 1) : given[i]);
    taken.insert(out.name.back());
  }
  // R's make.unique()
  std::set<std::string> seen;
  for (std::string& name : out.name) {
    if (!seen.insert(name).second) {
      int k = 1;
      while (taken.count(name + "." + std::to_string(k)) > 0) {
        k++;
      }
      name += "." + std::to_string(k);
      taken.insert(name);
      seen.insert(name);
    }
  }
  return out;
}

// The table from the values of all statistics; replicated: sets x statistics
Results predictive_table(const std::vector<std::string>& names, const std::vector<double>& observed, std::vector<double> replicated, double conf) {
  const std::size_t S = names.size(), R = replicated.size() / S;
  std::vector<std::string> undefined;
  std::vector<double> mean, lower, upper, p_value;
  for (std::size_t s = 0; s < S; s++) {
    const std::vector<double> values(replicated.begin() + static_cast<std::ptrdiff_t>(s * R), replicated.begin() + static_cast<std::ptrdiff_t>((s + 1) * R));
    if (std::isnan(observed[s]) || std::any_of(values.begin(), values.end(), [](double v) { return std::isnan(v); })) {
      undefined.push_back(names[s]);
      continue;
    }
    const PredictiveCheck c = predictive_check(observed[s], values, conf);
    mean.push_back(c.mean);
    lower.push_back(c.lower);
    upper.push_back(c.upper);
    p_value.push_back(c.p_value);
  }
  demand(undefined.empty(), "These statistics are not defined for the data or for a simulated set: " + joined(undefined, ", ") + ".");
  Results out;
  put_texts(out, "table.statistic", names);
  put(out, "table.observed", observed);
  put(out, "table.mean", mean);
  put(out, "table.lower", lower);
  put(out, "table.upper", upper);
  put(out, "table.p_value", p_value);
  put(out, "table.num_draws", std::vector<double>(S, static_cast<double>(R)));
  put_matrix(out, "replicated", std::move(replicated), static_cast<int>(R));
  put(out, "conf_level", conf);
  put_texts(out, "check", {"check_posterior_predictive"});
  return out;
}

}  // namespace

Results check_posterior_predictive(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads, const ShareDone& progress) {
  const std::string what = "check_posterior_predictive()";
  const CheckSubject s = subject_of(model);
  check_kind(s, what);
  demand(s.kind != CheckKind::classes, what + " is for regression, count and hurdle models: for the probabilities of a classification model see check_calibration().");
  demand(!s.censored || !s.has_fit, what + " does not support censored responses, whose observed values are not comparable with simulated ones: see check_calibration().");
  const Table& table = need_training(s, training, what);
  demand(o.num_draws >= 2, "num_draws must be at least 2");
  const double conf = level_of(o);
  const std::vector<double> y = s.log_response ? exp_of(s.y) : s.y;
  const StatisticsToCheck statistics = statistics_of(o, s.kind, y);
  const std::int32_t seed = seed_of(o);
  const int n = s.num_rows;
  std::vector<double> replicates;
  if (o.out_of_fold) {
    HeldOutOptions h = held_out_options_of(folds_of(o, n, seed), seed);
    h.num_replicates = o.num_draws;
    replicates = s.held_out(table, h, num_threads, progress).replicates;
  } else {
    replicates = s.replicates(table, o.num_draws, seed, num_threads);
  }
  const int R = static_cast<int>(replicates.size() / static_cast<std::size_t>(n));
  std::vector<double> observed, values;
  bool finished = true;
  for (const int number : statistics.number) {
    if (number < 0) {
      finished = false;
      observed.push_back(NaN);
      values.insert(values.end(), static_cast<std::size_t>(R), NaN);
      continue;
    }
    const SampleStatistic statistic = static_cast<SampleStatistic>(number);
    observed.push_back(statistic_of_columns(y.data(), n, 1, statistic)[0]);
    const std::vector<double> v = statistic_of_columns(replicates.data(), n, R, statistic);
    values.insert(values.end(), v.begin(), v.end());
  }
  if (finished) {
    return predictive_table(statistics.name, observed, std::move(values), conf);
  }
  Results out;
  put_texts(out, "statistics", statistics.name);
  std::vector<double> is_function;
  for (const int number : statistics.number) {
    is_function.push_back(number < 0 ? 1 : 0);
  }
  put(out, "is_function", is_function);
  put(out, "observed", observed);
  put_matrix(out, "replicated", std::move(values), R);
  put(out, "y", y);
  put_matrix(out, "replicates", std::move(replicates), n);
  put(out, "conf_level", conf);
  put_texts(out, "check", {"check_posterior_predictive (unfinished)"});
  return out;
}

Results finish_posterior_predictive(const Results& unfinished, const std::vector<double>& observed, const std::vector<double>& replicated) {
  const NamedArray* is_function = find_or_null(unfinished, "is_function");
  demand(is_function != nullptr, "these are not the unfinished results of check_posterior_predictive()");
  std::vector<double> all_observed = find(unfinished, "observed").values, all = find(unfinished, "replicated").values;
  const std::size_t R = static_cast<std::size_t>(find(unfinished, "replicated").dim[0]);
  const std::size_t F = static_cast<std::size_t>(std::count(is_function->values.begin(), is_function->values.end(), 1.0));
  demand(observed.size() == F && replicated.size() == F * R, "there must be a value of each of the user's functions for the data and for every simulated set");
  std::size_t f = 0;
  for (std::size_t s = 0; s < all_observed.size(); s++) {
    if (is_function->values[s] == 1) {
      all_observed[s] = observed[f];
      std::copy_n(replicated.begin() + static_cast<std::ptrdiff_t>(f * R), R, all.begin() + static_cast<std::ptrdiff_t>(s * R));
      f++;
    }
  }
  return predictive_table(texts_named(unfinished, "statistics"), all_observed, std::move(all), find(unfinished, "conf_level").values[0]);
}

// ---- Survival ----

Results check_survival_predictions(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads, const ShareDone& progress) {
  const std::string what = "check_survival_predictions()";
  const CheckSubject s = subject_of(model);
  const bool discrete = s.kind == CheckKind::survival;
  demand(!discrete || s.one_event, what + " is for one type of event: it does not support competing risks or recurrent events.");
  demand(discrete || s.censored, what + " needs a model of bart_machine_survival(), or one of bartMachine() built with censored.");
  for (std::size_t k = 0; k < o.times.size(); k++) {
    demand(std::isfinite(o.times[k]) && o.times[k] > (k == 0 ? 0 : o.times[k - 1]), "times must be positive and increase");
  }
  demand(o.num_groups >= 1 || o.num_groups == -1, "num_groups must be at least 1");
  const double conf = level_of(o);
  const int num_given = (o.new_data != nullptr) + !o.new_time.empty() + !o.new_event.empty();
  demand(num_given == 0 || num_given == 3, "Give new_data, new_time and new_event together.");
  const std::int32_t seed = seed_of(o);
  CheckFolds folds;
  std::vector<double> time;
  std::vector<int> event;
  if (num_given == 0) {
    need_training(s, training, what);
    if (discrete) {
      time = s.y;
      event = s.event;
    } else {
      for (std::size_t i = 0; i < s.y.size(); i++) {
        demand(!std::isfinite(s.upper[i]) || s.upper[i] <= s.y[i], what + " needs times that are observed or right-censored: this model has interval-censored ones.");
        event.push_back(std::isfinite(s.upper[i]) ? 1 : 0);
      }
      time = o.log_scale ? exp_of(s.y) : s.y;
    }
    folds = folds_of(o, s.num_rows, seed);
  } else {
    const int n = o.new_data->num_rows;
    demand(n >= 1, "new_data has no rows");
    demand(static_cast<int>(o.new_time.size()) == n, "new_time must have a finite number that is not negative for each row of new_data");
    demand(static_cast<int>(o.new_event.size()) == n, "new_event must be 1 (or TRUE) for an event and 0 for a censored time, for each row of new_data.");
    for (int i = 0; i < n; i++) {
      demand(std::isfinite(o.new_time[i]) && o.new_time[i] >= 0, "new_time must have a finite number that is not negative for each row of new_data");
      demand(o.new_event[i] == 0 || o.new_event[i] == 1, "new_event must be 1 (or TRUE) for an event and 0 for a censored time, for each row of new_data.");
    }
    time = o.new_time;
    event = o.new_event;
  }
  demand(std::find(event.begin(), event.end(), 1) != event.end(), "There are no events, so there is nothing to compare the predictions with.");
  const std::vector<double> times = o.times.empty() ? times_to_check(s.grid, time, event) : o.times;
  HeldOut h;
  if (num_given == 0) {
    HeldOutOptions options = held_out_options_of(folds, seed);
    options.times = times;
    options.log_time = o.log_scale;
    h = s.held_out(*training, options, num_threads, progress);
  } else {
    refuse_incomplete(s, *o.new_data);
    h = s.survival_at(*o.new_data, time, times, o.log_scale, num_threads);
  }
  const SurvivalChecks e = survival_checks(h.survival, times, time, event, h.cumulative_hazard, h.hazard_variance, o.num_groups == -1 ? 3 : o.num_groups, conf);

  Results out;
  put_texts(out, "title", {"Survival predictions of " + std::to_string(time.size()) + " subjects (" + std::to_string(e.all.observed.at(0)) + " events), " +
                           (num_given == 3 ? "new to the model" : "out of fold (" + std::to_string(folds.num_folds) + " folds)")});
  put_texts(out, "summary.measure", {"concordance", "integrated_brier", "integrated_brier_km", "scaled_brier"});
  put(out, "summary.estimate", std::vector<double>{e.concordance.estimate, e.brier.integrated, e.brier.integrated_reference, e.brier.integrated_scaled});
  put(out, "summary.lower", std::vector<double>{e.concordance.lower, NaN, NaN, NaN});
  put(out, "summary.upper", std::vector<double>{e.concordance.upper, NaN, NaN, NaN});

  const std::size_t G = e.by_group.size.size(), K = times.size();
  std::vector<std::string> labels;
  for (std::size_t g = 0; g < G; g++) {
    labels.push_back(G == 1 ? "all subjects" : std::to_string(g + 1) + (g == 0 ? " (highest risk)" : g + 1 == G ? " (lowest risk)" : ""));
  }
  std::vector<std::string> group = G > 1 ? labels : std::vector<std::string>();
  group.push_back("all");
  std::vector<double> size, observed, expected, statistic, p_value;
  for (const ObservedExpected* part : {&e.by_group, &e.all}) {
    if (part == &e.by_group && G == 1) {
      continue;
    }
    size.insert(size.end(), part->size.begin(), part->size.end());
    observed.insert(observed.end(), part->observed.begin(), part->observed.end());
    expected.insert(expected.end(), part->expected.begin(), part->expected.end());
    for (const CheckTest& t : part->test) {
      statistic.push_back(t.statistic);
      p_value.push_back(t.p_value);
    }
  }
  put_texts(out, "risk_groups.group", group);
  put(out, "risk_groups.n", size);
  put(out, "risk_groups.observed", observed);
  put(out, "risk_groups.expected", expected);
  put(out, "risk_groups.statistic", statistic);
  put(out, "risk_groups.p_value", p_value);
  put(out, "brier.time", times);
  put(out, "brier.brier", e.brier.score);
  put(out, "brier.brier_km", e.brier.reference);
  put(out, "brier.scaled_brier", e.brier.scaled);
  std::vector<std::string> curve_group;
  std::vector<double> curve_time;
  for (const std::string& label : labels) {
    curve_group.insert(curve_group.end(), K, label);
    curve_time.insert(curve_time.end(), times.begin(), times.end());
  }
  put_texts(out, "curves.group", curve_group);
  put(out, "curves.time", curve_time);
  put(out, "curves.predicted", e.predicted);
  put(out, "curves.observed", e.kaplan_meier.survival);
  put(out, "curves.lower", e.kaplan_meier.lower);
  put(out, "curves.upper", e.kaplan_meier.upper);
  put(out, "curves.at_risk", e.kaplan_meier.at_risk);
  put_matrix(out, "survival", h.survival, static_cast<int>(time.size()));
  put_folds(out, folds);
  put(out, "conf_level", conf);
  put_texts(out, "check", {"check_survival_predictions"});
  return out;
}

// ---- Causal effects ----

Results check_causal_assumptions(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads, const ShareDone& progress) {
  const std::string what = "check_causal_assumptions()";
  demand(model.wrapper != nullptr || model.bcf != nullptr, what + " is for models of bart_machine_causal(); this object has the class \"bartMachine\".");
  const internal::CausalSubject s = model.wrapper != nullptr ? model.wrapper->causal_subject() : model.bcf->causal_subject();
  demand(s.has_fit, what + " needs the training data, which a model loaded from a file does not have: rebuild the model.");
  demand(training != nullptr, what + " needs the training data: give the covariates the model was fitted to, which it does not keep.");
  const std::size_t n = s.treatment.size();
  demand(training->num_rows == static_cast<int>(n), "the training data must have the rows the model was fitted to");
  const std::shared_ptr<const internal::FilledTable> filled = s.impute ? s.impute(*training) : nullptr;
  training = filled != nullptr ? &filled->table : training;
  demand(o.estimand >= 0 && o.estimand <= 2, "estimand must be ATE (0), ATT (1) or ATC (2)");
  const double conf = level_of(o, s.conf_level);
  std::vector<double> propensity;
  std::string source;
  if (!o.propensity.empty()) {
    demand(!o.model_propensity, "propensity must be NULL, \"model\" or a propensity score per unit.");
    propensity = o.propensity;
    demand(propensity.size() == n && std::none_of(propensity.begin(), propensity.end(), [](double v) { return std::isnan(v); }),
           "propensity must have a score, not missing, for each of the " + std::to_string(n) + " training rows");
    source = "as given";
  } else if (o.model_propensity || s.propensity_given) {
    demand(!s.propensity.empty(), "The model was built with propensity = FALSE, so it has no propensity scores: leave propensity out to estimate them.");
    propensity = s.propensity;
    source = s.propensity_given ? "as given to the model" : "in sample, from the model";
  } else {
    const std::int32_t seed = seed_of(o);
    const CheckFolds folds = folds_of(o, static_cast<int>(n), seed);
    FitOptions p = s.propensity_options;
    p.classification = true;
    p.num_chains = 1;  // so that the scores do not depend on the number of threads
    p.has_seed = true;
    p.seed = seed;
    Table covariates;
    covariates.num_rows = training->num_rows;
    for (const TrainingColumn& c : s.columns) {
      const auto found = std::find_if(training->columns.begin(), training->columns.end(), [&](const Column& d) { return d.name == c.name; });
      demand(found != training->columns.end(), "the data have no column \"" + c.name + "\"");
      covariates.columns.push_back(*found);
    }
    propensity = cross_validate(covariates, s.treatment.data(), p, Grid(), folds.fold, folds.num_folds, num_threads, progress);
    source = "out of fold (" + std::to_string(folds.num_folds) + " folds)";
  }
  demand(std::all_of(propensity.begin(), propensity.end(), [](double v) { return v > 0 && v < 1; }),
         "Propensity scores of 0 or 1 have no weights: the scores must be above 0 and below 1.");
  const internal::PlainMatrix matrix = internal::plain_matrix(*training, s.columns);
  const Columns x(matrix.x.data(), static_cast<int>(n), static_cast<int>(matrix.names.size()));
  const std::vector<double> weights = balancing_weights(propensity, s.treatment, static_cast<Estimand>(o.estimand));
  const CovariateBalance b = covariate_balance(x, s.treatment, weights);
  const Overlap overlap = propensity_overlap(propensity, s.treatment);
  const ConfounderBenchmarks c = confounder_benchmarks(x, matrix.data_column, s.treatment, s.y, num_threads);

  Results out;
  const std::vector<std::string> estimands = {"ATE", "ATT", "ATC"};
  const std::string estimand = estimands[static_cast<std::size_t>(o.estimand)];
  put_texts(out, "title", {"Causal checks of " + std::to_string(n) + " units; propensity scores " + source + "; weights for the " + estimand});
  double flagged[2] = {0, 0};
  for (std::size_t i = 0; i < n; i++) {
    flagged[s.treatment[i] == 1 ? 0 : 1] += s.flagged[i];
  }
  const ArmOverlap &t = overlap.treated, &u = overlap.control;
  put_texts(out, "overlap.arm", {"treated", "control"});
  put(out, "overlap.n", std::vector<int>{t.size, u.size});
  put(out, "overlap.effective_n", std::vector<double>{b.effective_treated, b.effective_control});
  put(out, "overlap.min", std::vector<double>{t.min, u.min});
  put(out, "overlap.median", std::vector<double>{t.median, u.median});
  put(out, "overlap.max", std::vector<double>{t.max, u.max});
  put(out, "overlap.outside", std::vector<int>{t.outside, u.outside});
  put(out, "overlap.flagged", std::vector<double>{flagged[0], flagged[1]});
  put_texts(out, "balance.covariate", matrix.names);
  put(out, "balance.mean_treated", b.mean_treated);
  put(out, "balance.mean_control", b.mean_control);
  put(out, "balance.difference", b.difference);
  put(out, "balance.weighted_difference", b.weighted_difference);
  put(out, "balance.variance_ratio", b.variance_ratio);
  put(out, "balance.weighted_variance_ratio", b.weighted_variance_ratio);
  std::vector<std::vector<double>> parts(7);
  for (const std::vector<double>& draws : s.effect_draws) {
    const Sensitivity e = confounding_sensitivity(draws, c.sd_y, conf);
    const double row[] = {e.estimate, e.lower, e.upper, e.bias_estimate, e.bias_interval, e.strength_estimate, e.strength_interval};
    for (std::size_t k = 0; k < parts.size(); k++) {
      parts[k].push_back(row[k]);
    }
  }
  put_texts(out, "sensitivity.estimand", estimands);
  const char* const names[] = {"estimate", "lower", "upper", "bias_estimate", "bias_interval", "strength_estimate", "strength_interval"};
  for (std::size_t k = 0; k < parts.size(); k++) {
    put(out, std::string("sensitivity.") + names[k], parts[k]);
  }
  put_texts(out, "benchmarks.covariate", matrix.names);
  put(out, "benchmarks.difference", c.difference);
  put(out, "benchmarks.effect", c.effect);
  put(out, "benchmarks.bias", c.bias);
  put(out, "propensity", propensity);
  put(out, "weights", weights);
  put(out, "treatment", s.treatment);
  put(out, "sd_y", c.sd_y);
  put_texts(out, "propensity_source", {source});
  put_texts(out, "estimand", {estimand});
  put(out, "conf_level", conf);
  put_texts(out, "check", {"check_causal_assumptions"});
  return out;
}

// ---- Error regions and extrapolation ----

Results check_systematic_error_regions(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads, const ShareDone& progress) {
  const std::string what = "check_systematic_error_regions()";
  const CheckSubject s = subject_of(model);
  check_kind(s, what);
  demand(s.kind != CheckKind::classes || s.pred_type == "classification",
         what + " is for regression, count, hurdle and binary classification models, not for " + s.pred_type + " ones, which have an error per level.");
  demand(s.upper.empty() || o.new_data != nullptr, what + " does not support censored responses, whose errors are not known: give new_data with observed responses.");
  demand(o.max_depth >= 1 && o.max_depth <= 10, "max_depth must be from 1 to 10");
  demand(o.min_size == 0 || o.min_size >= 2, "min_size must be at least 2");
  demand(o.num_sign_flips >= 1, "num_sign_flips must be at least 1");
  demand(o.search_in == nullptr || (o.search_in->num_rows >= 1 && !o.search_in->columns.empty()), "search_in is empty");
  const double conf = level_of(o);
  const std::int32_t seed = seed_of(o);
  CheckOptions given = o;
  given.new_y_upper.clear();
  const Predictions checked = predictions_of(s, training, given, seed, num_threads, progress, what);
  std::vector<double> errors;
  for (std::size_t i = 0; i < checked.y.size(); i++) {
    errors.push_back(s.kind == CheckKind::classes ? (checked.y[i] == 0 ? 1 : 0) - checked.probabilities[i] : checked.y[i] - checked.mean[i]);
  }
  const int n = static_cast<int>(errors.size());
  demand(o.search_in == nullptr || o.search_in->num_rows == n, "search_in must have a row for each of the " + std::to_string(n) + " records; it has " +
                                                                   std::to_string(o.search_in == nullptr ? 0 : o.search_in->num_rows) + ".");
  CheckSubject::Design design;
  if (o.search_in != nullptr) {
    internal::PlainMatrix m = internal::plain_matrix(*o.search_in, {});
    design = {std::move(m.x), std::move(m.names)};
  } else {
    design = s.design(o.new_data != nullptr ? *o.new_data : *training);
  }
  const Columns x(design.x.data(), n, static_cast<int>(design.names.size()));
  const int min_size = o.min_size > 0 ? o.min_size : std::max(10, static_cast<int>(std::ceil(0.05 * n)));
  const ErrorRegions r = error_regions(x, errors, o.max_depth, min_size, o.num_sign_flips, conf, seed, num_threads);
  std::vector<double> statistic, p_value;
  for (const CheckTest& t : r.test) {
    statistic.push_back(t.statistic);
    p_value.push_back(t.p_value);
  }
  std::vector<int> region = r.tree.leaf_of_record;
  for (int& leaf : region) {
    leaf++;
  }
  Results out;
  put_texts(out, "table.region", region_names(r.tree, x, design.names));
  put(out, "table.n", r.size);
  put(out, "table.mean_error", r.mean);
  put(out, "table.lower", r.lower);
  put(out, "table.upper", r.upper);
  put(out, "table.statistic", statistic);
  put(out, "table.p_value", p_value);
  put(out, "table.share_of_mse", r.share);
  put(out, "errors", errors);
  put(out, "region_of_record", region);
  put_folds(out, checked.folds);
  put(out, "conf_level", conf);
  put_texts(out, "check", {"check_systematic_error_regions"});
  return out;
}

Results check_extrapolation(const AnyModel& model, const Table* training, const CheckOptions& o, int num_threads) {
  const std::string what = "check_extrapolation()";
  const CheckSubject s = subject_of(model);
  demand(!of_wrapper(s), what + " is for models of bartMachine(); this object has the class \"" + s.r_class + "\".");
  demand(o.new_data != nullptr && o.new_data->num_rows >= 1, what + " needs new_data with at least one row");
  const Table& table = need_training(s, training, what);
  demand(s.num_rows >= 3, what + " needs at least 3 training rows.");
  refuse_incomplete(s, *o.new_data);
  const CheckSubject::Design old_rows = s.design(table), new_rows = s.design(*o.new_data);
  std::vector<double> weights = s.feature_shares;
  if (std::all_of(weights.begin(), weights.end(), [](double w) { return w == 0; })) {  // a model without any split
    std::fill(weights.begin(), weights.end(), 1.0);
  }
  const int n = o.new_data->num_rows;
  const Dissimilarity d = dissimilarity(Columns(old_rows.x.data(), table.num_rows, s.num_features), Columns(new_rows.x.data(), n, s.num_features), weights, num_threads);
  // the ranges of the numeric predictors, not of the dummies of factors
  std::vector<std::string> outside(static_cast<std::size_t>(n));
  if (!s.numeric_columns.empty()) {
    const auto numbers = [&](const Table& t) {
      std::vector<double> x;
      for (const std::string& name : s.numeric_columns) {
        const auto found = std::find_if(t.columns.begin(), t.columns.end(), [&](const Column& c) { return c.name == name; });
        demand(found != t.columns.end() && found->numbers != nullptr, "the data have no column \"" + name + "\" of numbers");
        x.insert(x.end(), found->numbers, found->numbers + t.num_rows);
      }
      return x;
    };
    const std::vector<double> of_training = numbers(table), of_new = numbers(*o.new_data);
    const int p = static_cast<int>(s.numeric_columns.size());
    const std::vector<int> beyond = outside_range(Columns(of_training.data(), table.num_rows, p), Columns(of_new.data(), n, p));
    for (int i = 0; i < n; i++) {
      for (int j = 0; j < p; j++) {
        if (beyond[static_cast<std::size_t>(j) * n + i] == 1) {
          outside[i] += (outside[i].empty() ? "" : ", ") + s.numeric_columns[j];
        }
      }
    }
  }
  std::vector<double> flagged, nearest;
  for (int i = 0; i < n; i++) {
    flagged.push_back(d.flagged[i] < 0 ? NaN : d.flagged[i]);
    nearest.push_back(d.nearest[i] < 0 ? NaN : d.nearest[i] + 1);
  }
  Results out;
  put(out, "table.dissimilarity", d.index);
  put(out, "table.flagged", flagged);
  put(out, "table.nearest", nearest);
  put_texts(out, "table.outside", outside);
  put(out, "threshold", d.threshold);
  put(out, "training", d.training);
  put(out, "weights", weights);
  put_texts(out, "features", std::vector<std::string>(old_rows.names.begin(), old_rows.names.begin() + s.num_features));
  put_texts(out, "check", {"check_extrapolation"});
  return out;
}

// ---- The text of print() ----

namespace {

std::size_t num_letters(const std::string& s) {
  return static_cast<std::size_t>(std::count_if(s.begin(), s.end(), [](char c) { return (static_cast<unsigned char>(c) & 0xC0) != 0x80; }));
}

// The columns that R has as whole numbers (or TRUE and FALSE), and those where a missing number is NA and not NaN
const std::set<std::string> WHOLE_COLUMNS = {"n", "num_draws", "nearest"};

std::vector<std::string> cells_of(const NamedArray& a, const std::string& table, const std::string& column, int digits) {
  if (!a.texts.empty()) {
    return a.texts;
  }
  const bool logical = column == "flagged" && table == "table";
  const bool whole = WHOLE_COLUMNS.count(column) > 0 ? table != "overlap" : (column == "observed" && table == "risk_groups") || (column == "flagged" && table == "overlap");
  const bool na = logical || column == "nearest" || column == "dissimilarity" || column == "df" || table == "summary";
  std::vector<std::string> out;
  if (logical || whole) {
    for (const double v : a.values) {
      out.push_back(std::isnan(v) ? "NA" : logical ? (v != 0 ? "TRUE" : "FALSE") : std::to_string(static_cast<long long>(v)));
    }
    return out;
  }
  out = internal::r_format(a.values, digits);
  for (std::size_t i = 0; i < out.size(); i++) {
    out[i].erase(0, out[i].find_first_not_of(' '));
    if (na && std::isnan(a.values[i])) {
      out[i] = "NA";
    }
  }
  return out;
}

// R's print() of a data frame, 80 letters wide
std::string text_of_table(const Results& r, const std::string& table, int digits, bool row_names) {
  std::vector<std::vector<std::string>> columns;  // the name first
  std::vector<std::size_t> width;
  for (const NamedArray& a : r) {
    if (a.name.compare(0, table.size() + 1, table + ".") == 0) {
      const std::string name = a.name.substr(table.size() + 1);
      std::vector<std::string> column = cells_of(a, table, name, digits);
      column.insert(column.begin(), name);
      std::size_t widest = 0;
      for (const std::string& cell : column) {
        widest = std::max(widest, num_letters(cell));
      }
      columns.push_back(std::move(column));
      width.push_back(widest + 1);
    }
  }
  const std::size_t rows = columns.at(0).size(), names = row_names ? std::to_string(rows - 1).size() : 0;
  std::string out;
  for (std::size_t first = 0; first < columns.size();) {
    std::size_t last = first, total = names;
    do {
      total += width[last++];
    } while (last < columns.size() && total + width[last] < 80);
    for (std::size_t i = 0; i < rows; i++) {
      const std::string name = row_names && i > 0 ? std::to_string(i) : "";
      out += name + std::string(names - name.size(), ' ');
      for (std::size_t j = first; j < last; j++) {
        out += std::string(width[j] - num_letters(columns[j][i]), ' ') + columns[j][i];
      }
      out += "\n";
    }
    first = last;
  }
  return out;
}

const std::string& check_named(const Results& check) {
  const NamedArray* a = find_or_null(check, "check");
  demand(a != nullptr && !a->texts.empty() && a->texts[0].find(' ') == std::string::npos, "these are not the results of one of the checks of models, or are not finished");
  return a->texts[0];
}

}  // namespace

std::string check_text(const Results& check, int digits) {
  const std::string& name = check_named(check);
  demand(digits >= 0 && digits <= 22, "digits must be from 1 to 22, or 0 for R's default");
  if (name != "check_survival_predictions" && name != "check_causal_assumptions") {
    std::string out = text_of_table(check, "table", digits == 0 ? 7 : digits, true);
    if (find_or_null(check, "coverage_by_prediction.from") != nullptr) {
      std::string level = internal::r_format({100 * find(check, "coverage_level").values[0]}, 7)[0];
      level.erase(0, level.find_first_not_of(' '));
      out += "\nshare of the responses in the " + level + "% prediction interval, by the size of the prediction:\n" +
             text_of_table(check, "coverage_by_prediction", digits == 0 ? 3 : digits, false);
    }
    return out;
  }
  std::string out = texts_named(check, "title").at(0) + "\n";
  const std::vector<std::string> tables =
      name == "check_survival_predictions" ? std::vector<std::string>{"summary", "risk_groups"} : std::vector<std::string>{"overlap", "balance", "sensitivity", "benchmarks"};
  for (const std::string& table : tables) {
    std::string heading = table;
    std::replace(heading.begin(), heading.end(), '_', ' ');
    out += "\n" + heading + ":\n" + text_of_table(check, table, digits == 0 ? 3 : digits, false);
  }
  return out;
}

int num_check_figures(const Results& check) {
  const std::string& name = check_named(check);
  return name == "check_causal_assumptions" ? 3 : name == "check_survival_predictions" ? 2 : name == "log_predictive_density" ? 0 : 1;
}

plot::Figure check_figure(const Results& check, int which) {
  const std::string& name = check_named(check);
  demand(which >= 0 && which < num_check_figures(check), "there is no such figure of this check");
  const auto numbers = [&](const char* of) -> const std::vector<double>& { return find(check, of).values; };
  const auto conf = [&] { return numbers("conf_level")[0]; };
  if (name == "check_calibration") {
    if (find_or_null(check, "bins.level") != nullptr) {
      return plot::probability_calibration(texts_named(check, "bins.level"), numbers("bins.predicted"), numbers("bins.observed"), numbers("bins.lower"), numbers("bins.upper"),
                                           texts_named(check, "shown_levels"), conf());
    }
    return plot::predictive_calibration(numbers("histogram.density"), numbers("histogram.lower")[0], numbers("histogram.upper")[0], numbers("coverage.level"),
                                        numbers("coverage.coverage"), numbers("coverage.lower"), numbers("coverage.upper"), numbers("coverage_by_prediction.from"),
                                        numbers("coverage_by_prediction.to"), numbers("coverage_by_prediction.coverage"), numbers("coverage_by_prediction.lower"),
                                        numbers("coverage_by_prediction.upper"), numbers("coverage_level")[0], conf());
  }
  if (name == "check_posterior_predictive") {
    return plot::posterior_predictive(texts_named(check, "table.statistic"), numbers("table.observed"), numbers("table.p_value"), numbers("replicated"));
  }
  if (name == "check_survival_predictions") {
    return which == 0 ? plot::brier_scores(numbers("brier.time"), numbers("brier.brier"), numbers("brier.brier_km"))
                      : plot::risk_groups(texts_named(check, "curves.group"), numbers("curves.time"), numbers("curves.predicted"), numbers("curves.observed"),
                                          numbers("curves.lower"), numbers("curves.upper"), conf());
  }
  if (name == "check_causal_assumptions") {
    const std::string& estimand = texts_named(check, "estimand").at(0);
    if (which == 0) {
      return plot::propensity_overlap(numbers("propensity"), numbers("treatment"), texts_named(check, "propensity_source").at(0));
    }
    if (which == 1) {
      return plot::covariate_balance(texts_named(check, "balance.covariate"), numbers("balance.difference"), numbers("balance.weighted_difference"), estimand);
    }
    const std::vector<std::string>& estimands = texts_named(check, "sensitivity.estimand");
    const std::size_t row = static_cast<std::size_t>(std::find(estimands.begin(), estimands.end(), estimand) - estimands.begin());
    return plot::confounding_sensitivity(estimand, numbers("sensitivity.bias_estimate").at(row), numbers("sensitivity.bias_interval").at(row),
                                         numbers("sensitivity.strength_estimate").at(row), numbers("sd_y")[0], texts_named(check, "benchmarks.covariate"),
                                         numbers("benchmarks.difference"), numbers("benchmarks.effect"), numbers("benchmarks.bias"));
  }
  if (name == "check_systematic_error_regions") {
    return plot::error_regions(texts_named(check, "table.region"), numbers("table.n"), numbers("table.mean_error"), numbers("table.lower"), numbers("table.upper"),
                               numbers("table.p_value"), conf());
  }
  return plot::extrapolation(numbers("table.dissimilarity"), numbers("table.flagged"), numbers("training"), numbers("threshold")[0]);
}

}  // namespace bart
