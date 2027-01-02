#include "bart_core.h"

#include "bart_extended_models.hpp"
#include "bart_internal.hpp"
#include "bart_wrapper_models.hpp"

#include "bart_augment.h"
#include "bart_model_file.h"
#include "bart_multiclass.h"
#include "bart_options.h"
#include "bart_preprocess.h"
#include "bart_rng.h"
#include "bart_summaries.h"
#include "bart_wrappers.h"

#include <algorithm>
#include <chrono>
#include <climits>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <limits>

namespace bart {

namespace {

void wrapper_require(bool ok, const std::string& message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

// The columns of a table as the engine takes them (codes of factors 1, 2, ..., its own missing value). With training columns: those
// columns, in their order, each factor listing every level of the training data (a level the new data do not list is then a level with
// no rows, as for BartModel)
struct WrapperTable {
  int n = 0;
  std::vector<DataColumn> columns;
  std::vector<std::vector<int>> codes;

  explicit WrapperTable(const Table& t, const std::vector<TrainingColumn>* training = nullptr) : n(t.num_rows) {
    wrapper_require(n > 0 && !t.columns.empty(), "the data are empty");
    std::vector<int> order;
    if (training == nullptr) {
      for (std::size_t j = 0; j < t.columns.size(); j++) {
        order.push_back(static_cast<int>(j));
      }
    } else {
      std::vector<char> taken(t.columns.size(), 0);  // columns that share a name are told apart by their order
      for (const TrainingColumn& c : *training) {
        const auto found = std::find_if(t.columns.begin(), t.columns.end(), [&](const Column& d) { return d.name == c.name && !taken[&d - t.columns.data()]; });
        wrapper_require(found != t.columns.end(), "the data have no column \"" + c.name + "\"");
        wrapper_require((found->codes != nullptr) == c.is_factor,
                        "column \"" + c.name + "\" must " + (c.is_factor ? "" : "not ") + "be a factor, as in the training data");
        taken[found - t.columns.begin()] = 1;
        order.push_back(static_cast<int>(found - t.columns.begin()));
      }
    }
    codes.resize(order.size());
    for (std::size_t k = 0; k < order.size(); k++) {
      const Column& from = t.columns[order[k]];
      wrapper_require((from.numbers == nullptr) != (from.codes == nullptr), "column \"" + from.name + "\" must have either numbers or codes");
      DataColumn c;
      c.name = from.name;
      c.numbers = from.numbers;
      if (from.codes != nullptr) {
        c.is_factor = true;
        c.levels = from.levels;
        if (training != nullptr) {
          for (const std::string& level : (*training)[k].levels) {
            if (std::find(c.levels.begin(), c.levels.end(), level) == c.levels.end()) {
              c.levels.push_back(level);
            }
          }
        } else {
          wrapper_require(!c.levels.empty(), "the factor \"" + c.name + "\" has no levels");
        }
        codes[k].resize(n);
        for (int i = 0; i < n; i++) {
          wrapper_require(from.codes[i] < static_cast<int>(from.levels.size()), "the factor \"" + from.name + "\" has a code beyond its levels");
          codes[k][i] = from.codes[i] < 0 ? DataColumn::MISSING_INTEGER : from.codes[i] + 1;
        }
        c.integers = codes[k].data();
      }
      columns.push_back(std::move(c));
    }
  }
  bool any_missing() const {
    for (const DataColumn& c : columns) {
      for (int i = 0; i < n; i++) {
        if (c.is_factor ? c.integers[i] == DataColumn::MISSING_INTEGER : std::isnan(c.numbers[i])) {
          return true;
        }
      }
    }
    return false;
  }
  WrapperTable(const WrapperTable&) = delete;
  WrapperTable& operator=(const WrapperTable&) = delete;
};

std::vector<TrainingColumn> training_columns(const WrapperTable& t) {
  std::vector<TrainingColumn> out;
  for (const DataColumn& c : t.columns) {
    out.push_back({c.name, c.is_factor, c.levels});
  }
  return out;
}

// The options of the engine's wrappers from those of a binding, for a wrapper that adds A columns
void wrapper_options(const WrapperFitOptions& o, const WrapperTable& t, int A, WrapperOptions& out) {
  wrapper_require(!o.classification, "the wrappers choose the kind of each of their models: classification must be false");
  wrapper_require(!o.log_response, "response_transform = \"log\" is not possible for this kind of model; a hurdle model has log_transform");
  wrapper_require(std::isnan(o.quantile), "quantile is not possible for this kind of model");
  internal::refuse_nonparametric_errors(o);
  wrapper_require(o.factor_orders == 0, "the wrappers do not take factor_orders");
  wrapper_require(o.conf_level > 0 && o.conf_level < 1, "conf_level must be between 0 and 1");
  static_cast<Options&>(out) = o;
  out.use_missing_data = o.use_missing_data;
  out.missing_indicators = o.use_missing_data && o.missing_indicators;
  out.predictor_weights.clear();
  if (!o.column_weights.empty()) {
    wrapper_require(o.column_weights.size() == t.columns.size(), "there must be one prior weight per column of the data");
    const ModelMatrix m = model_matrix(t.columns, t.n, out.missing_indicators, nullptr, 0);
    for (std::size_t j = 0; j < m.names.size(); j++) {
      out.predictor_weights.push_back(o.column_weights[m.data_column[j]] / std::max(1, m.num_levels[j]));
    }
  }
  if (!o.added_weights.empty()) {
    wrapper_require(!o.column_weights.empty(), "added_weights need column_weights");
    wrapper_require(o.added_weights.size() == static_cast<std::size_t>(A),
                    "added_weights must have one weight per column the model adds (" + std::to_string(A) + ")");
    out.predictor_weights.insert(out.predictor_weights.end(), o.added_weights.begin(), o.added_weights.end());
  }
}

// R's stop_log_linear_settings(): the settings that the log-linear models (counts, multiclass_method = "logit") do not have
void refuse_log_linear_settings(const Options& o, const std::string& what) {
  std::string used;
  const auto add = [&](bool is_used, const char* name) { used += is_used ? (used.empty() ? "" : ", ") + std::string(name) : ""; };
  add(o.sample_k == 1, "sample_k");
  add(o.num_warm_start > 0, "num_warm_start");
  add(o.dispersed_starts, "dispersed_starts");
  wrapper_require(used.empty(), what + " does not support " + used + ".");
}

const char* const MULTICLASS_METHOD_NAMES[] = {"sequential", "probit_independent", "probit", "logit"};

// The progress of a wrapper that fits num_models models one after another, from the iterations of the chains of the current one. small_models: they may be done in
// one slice each, so a report that is not above the last one is of the next model.
BetweenSlices progress_of(const ShareDone& progress, int num_models, const Options& o, bool small_models = false) {
  if (!progress) {
    return nullptr;
  }
  struct State {
    int model = 0;
    long long last = 0;
    double reported = 0;
  };
  auto state = std::make_shared<State>();
  return [progress, num_models, o, state, small_models](const std::vector<int>& iterations) {
    long long done = 0;
    for (int i : iterations) {
      done += std::max(i, 0);
    }
    if ((done < state->last || (small_models && done == state->last && done > 0)) && state->model + 1 < num_models) {
      state->model++;
    }
    state->last = done;
    const int chains = std::max<int>(1, static_cast<int>(iterations.size()));
    const double per_chain = o.num_burn_in + std::ceil(static_cast<double>(num_samples_of(o, false)) / chains) * std::max(1, o.thin);
    const double within = std::min(1.0, static_cast<double>(done) / (per_chain * chains));
    state->reported = std::max(state->reported, std::min(1.0, (state->model + within) / num_models));
    if (!progress(state->reported)) {
      throw Interrupted();
    }
  };
}

// Tells a build in the background what is fitted, before the engine starts (nobody, if followed is null)
void begin_with(const internal::Followed* followed, const Options& o, int num_threads, std::vector<std::string> models = {}, std::vector<double> work = {},
                std::size_t first_counted = 0) {
  if (followed != nullptr) {
    followed->begin(internal::BuildPlan(o, num_samples_of(o, false), num_threads, std::move(models), std::move(work), first_counted));
  }
}
const std::atomic<bool>* stop_of(const internal::Followed* followed) { return followed != nullptr ? followed->stop : nullptr; }

// exposures of a count model: positive numbers, one per row (null: 1 each)
void check_exposure(const double* exposure, int n) {
  for (int i = 0; exposure != nullptr && i < n; i++) {
    wrapper_require(std::isfinite(exposure[i]) && exposure[i] > 0, "exposure must be positive.");
  }
}

NamedArray vec(const std::string& name, std::vector<double> v) {
  const int size = static_cast<int>(v.size());
  return {name, std::move(v), {size}};
}
template <class T>
NamedArray vec_of(const std::string& name, const std::vector<T>& v) {
  return vec(name, std::vector<double>(v.begin(), v.end()));
}
NamedArray mat(const std::string& name, std::vector<double> v, int rows) {
  const int cols = rows > 0 ? static_cast<int>(v.size()) / rows : 0;
  return {name, std::move(v), {rows, cols}};
}
NamedArray number(const std::string& name, double v) { return {name, {v}, {1}}; }

void add_summary(Results& r, const std::string& prefix, const DrawSummary& s) {
  r.push_back(vec(prefix + "_mean", s.mean));
  r.push_back(vec(prefix + "_sd", s.sd));
  r.push_back(vec(prefix + "_lower", s.lower));
  r.push_back(vec(prefix + "_upper", s.upper));
}

void add_records(Results& r, const PersonTime& p, bool recurrent) {
  r.push_back(vec_of("record_subject", p.subject));
  r.push_back(vec_of("record_time", p.time));
  r.push_back(vec_of("record_y", p.y));
  if (recurrent) {
    r.push_back(vec_of("record_num_previous", p.num_previous));
    r.push_back(vec("record_time_since", p.time_since));
  }
}

void add_effects(Results& r, const CausalEffects& e, int n) {
  r.push_back(mat("cate_draws", e.cate_draws, n));
  add_summary(r, "cate", e.cate);
  r.push_back(vec("mu_0", e.mu_0));
  r.push_back(vec("mu_1", e.mu_1));
  r.push_back(vec("sd_0", e.sd_0));
  r.push_back(vec("sd_1", e.sd_1));
}

double count_of(const std::map<std::string, std::vector<double>>& numbers, const char* name) {
  const auto found = numbers.find(name);
  return found == numbers.end() || found->second.empty() ? NaN : found->second[0];
}

std::vector<StoredColumn> stored_columns(const std::vector<TrainingColumn>& columns) {
  std::vector<StoredColumn> out;
  for (const TrainingColumn& c : columns) {
    out.push_back({c.name, c.is_factor, c.levels});
  }
  return out;
}

std::vector<std::string> with(std::vector<std::string> features, std::initializer_list<const char*> added) {
  for (const char* a : added) {
    features.emplace_back(a);
  }
  return features;
}


// ---- numbers as R prints them, for the printed summaries (from the description in ?format, ?print.default and ?options, with scipen 0) ----

// printf's text of a number in the given conversion ("%.*f" or "%.*e"), with a point as the decimal mark in every locale. printf rounds the
// exact decimal expansion of the double, so the text depends neither on the C library's long double nor on the x87 precision that a host
// program may have lowered.
std::string text_printf(const char* conversion, int decimals, double x) {
  std::string out(static_cast<std::size_t>(std::snprintf(nullptr, 0, conversion, decimals, x)) + 1, ' ');
  std::snprintf(&out[0], out.size(), conversion, decimals, x);
  out.pop_back();
  if (decimals > 0) {  // the mark of a locale can be several bytes long: all that stands between the digits before it and those after it
    const char* const digits = "0123456789";
    const std::size_t mark = out.find_first_not_of(digits, std::signbit(x) ? 1 : 0);
    out.replace(mark, out.find_first_of(digits, mark) - mark, ".");
  }
  return out;
}

// What x needs to show its first `digits` significant digits, zeros at the end left out: decimals in scientific notation (of the mantissa) and in
// fixed notation, and the digits before the point in fixed notation with these decimals
struct PlacesNeeded {
  int scientific = 0, fixed = 0, whole = 1;

  PlacesNeeded(double x, int digits) {
    if (x == 0) {
      return;
    }
    const std::string text = text_printf("%.*e", digits - 1, std::abs(x));
    const std::size_t e = text.find('e');
    const std::size_t last = text.find_last_not_of("0.", e - 1);  // of the mantissa, which starts with a digit that is not 0
    scientific = last == 0 ? 0 : static_cast<int>(last) - 1;
    fixed = std::max(0, scientific - std::atoi(text.c_str() + e + 1));
    const std::string alone = text_printf("%.*f", fixed, std::abs(x));
    whole = static_cast<int>(std::min(alone.find('.'), alone.size()));
  }
};

// R's format(x, digits = digits) of a vector: a common width and number of decimals, fixed notation unless it is wider than the scientific one,
// as print() and format() write numbers (cat() formats each number alone, with digits 7; as.character() and paste() with 15)
std::vector<std::string> text_format(const std::vector<double>& x, int digits) {
  int decimals_scientific = 0, decimals_fixed = 0;
  std::size_t width_fixed = 0, width_scientific = 0;  // of the numbers
  for (double v : x) {
    if (std::isfinite(v)) {
      const PlacesNeeded needed(v, std::max(digits, 1));
      decimals_scientific = std::max(decimals_scientific, needed.scientific);
      decimals_fixed = std::max(decimals_fixed, needed.fixed);
      // R reserves the whole digits that each number has alone: 9.9996 is "10" with 4 digits, also where others need decimals that show it as 9.99960
      width_fixed = std::max(width_fixed, static_cast<std::size_t>(needed.whole + (v < 0 ? 1 : 0)));
    }
  }
  width_fixed += decimals_fixed > 0 ? 1 + decimals_fixed : 0;
  // in scientific notation every number leaves a column for a sign if one of them is negative
  const bool any_negative = std::any_of(x.begin(), x.end(), [](double v) { return std::isfinite(v) && v < 0; });
  for (double v : x) {
    if (std::isfinite(v)) {
      width_scientific = std::max(width_scientific, text_printf("%.*e", decimals_scientific, std::abs(v)).size() + (any_negative ? 1 : 0));
    }
  }
  const bool use_fixed = width_fixed <= width_scientific;
  std::size_t width = use_fixed ? width_fixed : width_scientific;
  std::vector<std::string> out;
  for (double v : x) {
    if (std::isfinite(v)) {  // -0 keeps its sign in scientific notation only, where the common width does not count it
      out.push_back(use_fixed ? text_printf("%.*f", decimals_fixed, v == 0 ? 0 : v) : text_printf("%.*e", decimals_scientific, v));
    } else {
      out.push_back(std::isnan(v) ? "NaN" : v > 0 ? "Inf" : "-Inf");
      width = std::max(width, out.back().size());
    }
  }
  for (std::string& text : out) {
    text.insert(0, width > text.size() ? width - text.size() : 0, ' ');
  }
  return out;
}

// one number as R's cat() (digits 7) or as.character() / paste() (digits 15) writes it
std::string text_number(double x, int digits = 7) { return text_format({x}, digits)[0]; }

// R's round(x, digits), as summary() takes it
double text_round(double x, int digits) {
  if (!std::isfinite(x)) {
    return x;
  }
  const double scale = std::pow(10.0, digits);
  return std::nearbyint(x * scale) / scale;
}

// x rounded to digits significant decimal digits, as R's signif(): scaled to a whole number of that many digits, where a tie goes to the even
// digit (100.35 and 100.45 both give 100.4 with 4 digits). The scaling is a double's: 100.35, stored slightly below it, counts as the tie it
// was written as. The whole number and its power of ten are then read as a decimal text, so the result is the double nearest to it.
double text_signif(double x, int digits) {
  if (x == 0 || !std::isfinite(x)) {
    return x;
  }
  char text[64];
  std::snprintf(text, sizeof text, "%.16e", x);
  const int places = std::max(digits, 1) - 1 - std::atoi(std::strchr(text, 'e') + 1);  // decimal places to keep; negative: left of the point
  if (std::abs(places) > 300) {  // the power of ten may overflow
    std::snprintf(text, sizeof text, "%.*e", std::min(std::max(digits, 1), 17) - 1, x);
  } else {
    const double scaled = places >= 0 ? x * std::pow(10.0, places) : x / std::pow(10.0, -places);
    std::snprintf(text, sizeof text, "%.0fe%d", std::nearbyint(scaled), -places);
  }
  return std::strtod(text, nullptr);
}

std::string text_pad_left(const std::string& s, std::size_t width) { return std::string(width > s.size() ? width - s.size() : 0, ' ') + s; }
std::string text_pad_right(const std::string& s, std::size_t width) { return s + std::string(width > s.size() ? width - s.size() : 0, ' '); }

// print() of a table (R's print.data.frame or print.default of a matrix): columns of cells, right-aligned under their names; the row
// names left-aligned in front (none: R's row.names = FALSE, which leaves an empty column of names)
std::string text_table(const std::vector<std::string>& row_names, const std::vector<std::string>& names,
                       const std::vector<std::vector<std::string>>& columns) {
  std::size_t row_width = 0;
  for (const std::string& r : row_names) {
    row_width = std::max(row_width, r.size());
  }
  std::vector<std::size_t> widths;
  for (std::size_t j = 0; j < columns.size(); j++) {
    std::size_t w = names[j].size();
    for (const std::string& c : columns[j]) {
      w = std::max(w, c.size());
    }
    widths.push_back(w);
  }
  const std::size_t rows = columns.empty() ? 0 : columns[0].size();
  std::string out(row_width, ' ');
  for (std::size_t j = 0; j < columns.size(); j++) {
    out += " " + text_pad_left(names[j], widths[j]);
  }
  out += "\n";
  for (std::size_t i = 0; i < rows; i++) {
    out += text_pad_right(row_names.empty() ? std::string() : row_names[i], row_width);
    for (std::size_t j = 0; j < columns.size(); j++) {
      out += " " + text_pad_left(columns[j][i], widths[j]);
    }
    out += "\n";
  }
  return out;
}
}  // namespace

std::vector<std::string> internal::r_format(const std::vector<double>& x, int digits) { return text_format(x, digits); }
std::string internal::r_signif(double x, int digits) { return text_number(text_signif(x, digits), 15); }

internal::BuildPlan::BuildPlan(const Options& o, int num_samples_, int num_threads, std::vector<std::string> models_, std::vector<double> work_,
                               std::size_t first_counted_)
    : num_chains(o.num_chains > 0 ? o.num_chains : std::max(1, num_threads)),
      num_burn_in(o.num_burn_in),
      num_samples(num_samples_),
      thin(o.thin),
      models(std::move(models_)),
      work(std::move(work_)),
      first_counted(first_counted_) {
  num_iterations.assign(std::max<std::size_t>(1, models.size()), num_burn_in + thin * ((num_samples - 1) / num_chains + 1));
}

struct WrapperModel::Data {
  StoredModel stored;
  std::vector<TrainingColumn> columns;
  std::vector<std::string> features;  // of the covariates
  std::string event_level;
  Results fit_results;
  // for models of parts of the training data (check_subject()), only in the program that built the model: its options and responses
  struct Fitted {
    CountOptions count;
    HurdleOptions hurdle;
    EventOptions events;
    std::vector<double> y;  // or the times
    std::vector<int> event;
    internal::CausalSubject causal;  // but for the propensity scores and the draws
  };
  std::shared_ptr<const Fitted> fitted;

  int kind() const { return static_cast<int>(stored.kind); }
  void check_kind(std::initializer_list<int> kinds, const char* what) const {
    wrapper_require(std::find(kinds.begin(), kinds.end(), kind()) != kinds.end(), std::string(what) + " needs a model of another kind");
  }
  // The table of new rows of the covariates
  std::unique_ptr<WrapperTable> table(const Table& t) const {
    auto out = std::make_unique<WrapperTable>(t, &columns);
    wrapper_require(stored.use_missing_data || !out->any_missing(), "the data have missing values, and the model was built without use_missing_data");
    return out;
  }
  std::vector<ModelView> event_models() const {
    std::vector<ModelView> out;
    for (const auto& f : stored.forests) {
      out.push_back(view_of(f.second));
    }
    return out;
  }
  const std::vector<double>& numbers(const char* name) const {
    const auto found = stored.numbers.find(name);
    wrapper_require(found != stored.numbers.end(), std::string("the model has no \"") + name + "\"");
    return found->second;
  }
  // counts: the overall rate, and the posterior of the dispersion as R summarizes it
  double base_rate() const {
    double out = numbers("ln_base_rate").at(0);
    exp_in_place(&out, 1);
    return out;
  }
  DrawSummary dispersion_summary() const {
    const std::vector<double>& draws = numbers("dispersion");
    return summarize_rows(draws, 1, static_cast<int>(draws.size()), numbers("conf_level").at(0));
  }
  // after the forests and numbers are set
  void finish(const WrapperTable& t) {
    columns = training_columns(t);
    stored.columns = stored_columns(columns);
    stored.texts["features"] = features;
  }
};

WrapperModel WrapperModel::fit_causal(const Table& covariates, const double* treatment, const double* y, const CausalFitOptions& options,
                                      int num_threads, const ShareDone& progress) {
  return causal(covariates, treatment, y, options, num_threads, progress, nullptr);
}

WrapperModel WrapperModel::causal(const Table& covariates, const double* treatment, const double* y, const CausalFitOptions& options,
                                      int num_threads, const ShareDone& progress, const internal::Followed* followed) {
  const WrapperTable t(covariates);
  wrapper_require(treatment != nullptr && y != nullptr, "there is no treatment or no response");
  CausalOptions o;
  const int mode = static_cast<int>(options.propensity);
  wrapper_require(mode >= 0 && mode <= 2, "the propensity score must be none, estimated or given");
  wrapper_options(options, t, mode == 0 ? 1 : 2, o);
  o.sparse_covariates_only = options.sparse_covariates_only;
  if (o.sparse < 0 && !o.sparse_covariates_only) {
    o.sparse = 0;  // not chosen: off for causal effects, in both models, as in R (the prior shrinks small average effects); on for all others
  }
  o.binary = options.binary;
  o.estimate_propensity = options.propensity == Propensity::estimated;
  if (options.propensity == Propensity::given) {
    wrapper_require(options.propensity_scores.size() == static_cast<std::size_t>(t.n), "there must be one propensity score per row");
    o.propensity = options.propensity_scores;
  } else {
    wrapper_require(options.propensity_scores.empty(), "propensity scores are given only with Propensity::given");
  }
  o.overlap_rule = options.overlap_chisq ? OverlapRule::chisq : OverlapRule::sd;
  o.overlap_cut = options.overlap_cut;
  o.exclude_flagged = options.exclude_flagged;
  o.coverage = options.conf_level;  // the engine calls it coverage
  begin_with(followed, o, num_threads, mode == 1 ? std::vector<std::string>{"propensity", "outcome"} : std::vector<std::string>(), {}, mode == 1 ? 1 : 0);
  CausalFit f = bart::fit_causal(t.columns, t.n, treatment, y, o, num_threads, followed != nullptr ? followed->report : progress_of(progress, mode == 1 ? 2 : 1, o),
                                 stop_of(followed));

  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.features = f.features;
  d.event_level = options.event_level;
  StoredModel& s = d.stored;
  s.kind = ModelKind::causal;
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators;
  s.forests.emplace_back("outcome", stored_forest(f.outcome, mode > 0 ? with(f.features, {"treatment", "propensity_score"}) : with(f.features, {"treatment"})));
  if (mode == 1) {
    s.forests.emplace_back("propensity", stored_forest(f.propensity_model, f.features));
  }
  double treated = 0;
  for (int i = 0; i < t.n; i++) {
    treated += treatment[i] == 1;
  }
  const double cut = !std::isnan(o.overlap_cut) ? o.overlap_cut : (options.overlap_chisq ? 0.05 : 1.0);
  s.numbers = {{"binary", {o.binary ? 1.0 : 0.0}}, {"propensity_mode", {static_cast<double>(mode)}},
               {"overlap_rule", {options.overlap_chisq ? 1.0 : 0.0}}, {"overlap_cut", {cut}},
               {"exclude_flagged", {o.exclude_flagged ? 1.0 : 0.0}}, {"conf_level", {o.coverage}}, {"ate_draws", f.ate_draws},
               {"att_draws", f.att_draws}, {"atc_draws", f.atc_draws}, {"estimates", f.estimates},
               {"num_averaged", std::vector<double>(f.num_averaged.begin(), f.num_averaged.end())},
               {"num_flagged", {static_cast<double>(f.num_flagged)}}, {"num_units", {static_cast<double>(t.n)}},
               {"num_treated", {treated}}};
  s.texts["event_level"] = options.event_level.empty() ? std::vector<std::string>() : std::vector<std::string>{options.event_level};
  d.finish(t);
  Results& r = d.fit_results;
  add_effects(r, f.effects, t.n);
  r.push_back(vec("sd_factual", f.sd_factual));
  r.push_back(vec("sd_counterfactual", f.sd_counterfactual));
  r.push_back(vec_of("flagged", f.flagged));
  if (!f.propensity.empty()) {
    r.push_back(vec("propensity", f.propensity));
  }
  Data::Fitted fitted;
  internal::CausalSubject& c = fitted.causal;
  c.has_fit = true;
  c.treatment.assign(treatment, treatment + t.n);
  c.y.assign(y, y + t.n);
  c.propensity_given = options.propensity == Propensity::given;
  c.conf_level = options.conf_level;
  FitOptions& p = c.propensity_options;  // as check_causal_assumptions() in R, which takes these from the model and leaves the others at the defaults
  p.num_trees = options.num_trees;
  p.num_burn_in = options.num_burn_in;
  p.num_samples = f.outcome.spec.num_samples;
  p.alpha = options.alpha;
  p.beta = options.beta;
  p.k = options.k;
  p.use_missing_data = options.use_missing_data;
  p.missing_indicators = options.missing_indicators;
  d.fitted = std::make_shared<const Data::Fitted>(std::move(fitted));
  return WrapperModel(shared);
}

WrapperModel WrapperModel::fit_events(const Table& covariates, const double* time, const std::int32_t* event, const EventFitOptions& options,
                                      int num_threads, const ShareDone& progress) {
  return events(covariates, time, event, options, num_threads, progress, nullptr);
}

WrapperModel WrapperModel::events(const Table& covariates, const double* time, const std::int32_t* event, const EventFitOptions& options,
                                      int num_threads, const ShareDone& progress, const internal::Followed* followed) {
  const WrapperTable t(covariates);
  wrapper_require(time != nullptr && event != nullptr, "there are no times or no events");
  EventOptions o;
  wrapper_options(options, t, 1, o);
  o.num_time_points = options.num_time_points;
  o.coverage = options.conf_level;  // the engine calls it coverage
  const std::vector<int> events(event, event + t.n);
  int C = 0;
  for (int e : events) {
    C = std::max(C, e);
  }
  std::vector<std::string> names;
  for (int c = 1; C > 1 && c <= C; c++) {
    names.push_back("event_" + std::to_string(c));
  }
  begin_with(followed, o, num_threads, std::move(names));
  EventFit f = bart::fit_events(t.columns, t.n, time, events.data(), o, num_threads, followed != nullptr ? followed->report : progress_of(progress, std::max(C, 1), o),
                                stop_of(followed));

  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.features = f.features;
  StoredModel& s = d.stored;
  const int num_types = static_cast<int>(f.models.size());
  s.kind = num_types > 1 ? ModelKind::competing_risks : ModelKind::survival;
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators;
  for (int c = 0; c < num_types; c++) {
    s.forests.emplace_back("event_" + std::to_string(c + 1), stored_forest(f.models[c], with(f.features, {"time"})));
  }
  std::vector<double> counts(num_types, 0.0);
  double censored = 0;
  for (int e : events) {
    if (e == 0) {
      censored++;
    } else if (e <= num_types) {
      counts[e - 1]++;
    }
  }
  s.numbers = {{"times", f.times}, {"conf_level", {o.coverage}}, {"num_subjects", {static_cast<double>(t.n)}},
               {"num_records", {static_cast<double>(f.records.y.size())}}, {"num_censored", {censored}}, {"event_counts", counts}};
  d.finish(t);
  add_records(d.fit_results, f.records, false);
  Data::Fitted fitted;
  fitted.events = o;
  if (followed != nullptr) {
    internal::as_built(fitted.events, f.models[0].spec.num_samples, f.models[0].spec.num_chains);
  }
  fitted.y.assign(time, time + t.n);
  fitted.event = events;
  d.fitted = std::make_shared<const Data::Fitted>(std::move(fitted));
  return WrapperModel(shared);
}

WrapperModel WrapperModel::fit_recurrent(const Table& covariates, const EventHistories& histories, const EventFitOptions& options, int num_threads,
                                         const ShareDone& progress) {
  return recurrent_events(covariates, histories, options, num_threads, progress, nullptr);
}

WrapperModel WrapperModel::recurrent_events(const Table& covariates, const EventHistories& histories, const EventFitOptions& options, int num_threads,
                                         const ShareDone& progress, const internal::Followed* followed) {
  const WrapperTable t(covariates);
  wrapper_require(histories.offsets != nullptr && histories.end_time != nullptr, "there are no histories");
  wrapper_require(histories.offsets[0] == 0, "the offsets of the histories must start at 0");
  for (int i = 0; i < t.n; i++) {
    wrapper_require(histories.offsets[i + 1] >= histories.offsets[i], "the offsets of the histories must not decrease");
  }
  wrapper_require(histories.offsets[t.n] == 0 || histories.event_times != nullptr, "there are no event times");
  EventOptions o;
  wrapper_options(options, t, 3, o);
  o.num_time_points = options.num_time_points;
  o.coverage = options.conf_level;  // the engine calls it coverage
  const std::vector<int> offsets(histories.offsets, histories.offsets + t.n + 1);
  Histories h;
  h.offsets = offsets.data();
  h.times = histories.event_times;
  h.end_time = histories.end_time;
  begin_with(followed, o, num_threads);
  RecurrentFit f = bart::fit_recurrent(t.columns, t.n, h, o, num_threads, followed != nullptr ? followed->report : progress_of(progress, 1, o), stop_of(followed));

  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.features = f.features;
  StoredModel& s = d.stored;
  s.kind = ModelKind::recurrent;
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators;
  s.forests.emplace_back("intensity", stored_forest(f.model, with(f.features, {"time", "num_previous", "time_since"})));
  double num_events = 0;
  for (int v : f.records.y) {
    num_events += v;
  }
  s.numbers = {{"times", f.times}, {"conf_level", {o.coverage}}, {"num_subjects", {static_cast<double>(t.n)}},
               {"num_records", {static_cast<double>(f.records.y.size())}}, {"num_events", {num_events}}};
  d.finish(t);
  add_records(d.fit_results, f.records, true);
  return WrapperModel(shared);
}

WrapperModel WrapperModel::fit_hurdle(const Table& covariates, const double* y, const HurdleFitOptions& options, int num_threads,
                                      const ShareDone& progress) {
  return two_parts(covariates, y, options, num_threads, progress, nullptr);
}

WrapperModel WrapperModel::two_parts(const Table& covariates, const double* y, const HurdleFitOptions& options, int num_threads,
                                      const ShareDone& progress, const internal::Followed* followed) {
  const WrapperTable t(covariates);
  wrapper_require(y != nullptr, "there is no response");
  HurdleOptions o;
  wrapper_options(options, t, 0, o);
  o.log_transform = options.log_transform;
  o.coverage = options.conf_level;  // the engine calls it coverage
  const auto num_positive = static_cast<double>(std::count_if(y, y + t.n, [](double v) { return v > 0; }));
  begin_with(followed, o, num_threads, {"zero", "positive"}, {static_cast<double>(t.n), num_positive});
  HurdleFit f = bart::fit_hurdle(t.columns, t.n, y, o, num_threads, followed != nullptr ? followed->report : progress_of(progress, 2, o), stop_of(followed));

  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.features = f.features;
  StoredModel& s = d.stored;
  s.kind = ModelKind::hurdle;
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators;
  s.forests.emplace_back("zero", stored_forest(f.zero_model, f.features));
  s.forests.emplace_back("positive", stored_forest(f.positive_model, f.features));
  double zeros = 0;
  for (int i = 0; i < t.n; i++) {
    zeros += y[i] == 0;
  }
  s.numbers = {{"log_transform", {o.log_transform ? 1.0 : 0.0}}, {"conf_level", {o.coverage}}, {"num_rows", {static_cast<double>(t.n)}},
               {"num_zeros", {zeros}}};
  if (o.has_seed) {
    s.numbers["seed"] = {static_cast<double>(o.seed)};
  }
  d.finish(t);
  Data::Fitted fitted;
  fitted.hurdle = o;
  if (followed != nullptr) {
    internal::as_built(fitted.hurdle, f.zero_model.spec.num_samples, f.zero_model.spec.num_chains);
  }
  fitted.y.assign(y, y + t.n);
  d.fitted = std::make_shared<const Data::Fitted>(std::move(fitted));
  return WrapperModel(shared);
}

WrapperModel WrapperModel::fit_count(const Table& covariates, const double* y, const CountFitOptions& options, int num_threads,
                                     const ShareDone& progress) {
  return counts(covariates, y, options, num_threads, progress, nullptr);
}

WrapperModel WrapperModel::counts(const Table& covariates, const double* y, const CountFitOptions& options, int num_threads,
                                     const ShareDone& progress, const internal::Followed* followed) {
  const WrapperTable t(covariates);
  wrapper_require(y != nullptr, "there is no response");
  // R refuses these arguments whenever they are given; here only another value than the default can be told apart
  const Options defaults;
  std::string no_effect;
  int num_no_effect = 0;
  const auto refuse = [&](bool given, const char* name) {
    no_effect += given ? (no_effect.empty() ? "" : ", ") + std::string(name) : "";
    num_no_effect += given;
  };
  refuse(options.q != defaults.q, "q");
  refuse(options.nu != defaults.nu, "nu");
  refuse(options.prior_variance.s_sq_y != PriorVariance::From::ols, "s_sq_y");
  refuse(options.prior_variance.from == PriorVariance::From::given, "sig_sq_est");
  wrapper_require(no_effect.empty(), no_effect + (num_no_effect > 1 ? " are" : " is") + " for the error variance of a regression, which a count model does not have.");
  refuse_log_linear_settings(options, "A count model");
  for (int i = 0; i < t.n; i++) {
    wrapper_require(std::isfinite(y[i]) && y[i] >= 0, "y must have finite numbers that are not negative: it is a response of counts.");
    wrapper_require(y[i] == std::floor(y[i]), "y must have whole numbers: it is a response of counts.");
  }
  wrapper_require(std::any_of(y, y + t.n, [](double v) { return v != 0; }), "All counts are 0, so there is nothing to model.");
  wrapper_require(options.exposure.empty() || options.exposure.size() == static_cast<std::size_t>(t.n), "exposure must have one number per row");
  wrapper_require(std::isnan(options.prior_sd) || (options.prior_sd > 0 && std::isfinite(options.prior_sd)), "prior_sd must be a positive number");
  wrapper_require(options.dispersion_prior_a > 0 && std::isfinite(options.dispersion_prior_a) && options.dispersion_prior_b > 0 &&
                      std::isfinite(options.dispersion_prior_b), "dispersion_prior must be two positive numbers");
  check_exposure(options.exposure.empty() ? nullptr : options.exposure.data(), t.n);
  CountOptions o;
  wrapper_options(options, t, 0, o);
  o.negative_binomial = options.negative_binomial;
  o.exposure = options.exposure;
  o.prior_sd = options.prior_sd;
  o.dispersion_a = options.dispersion_prior_a;
  o.dispersion_b = options.dispersion_prior_b;
  begin_with(followed, o, num_threads);
  CountFit f = bart::fit_count(t.columns, t.n, y, o, num_threads, followed != nullptr ? followed->report : progress_of(progress, 1, o), stop_of(followed));

  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.features = f.features;
  StoredModel& s = d.stored;
  s.kind = ModelKind::count;
  s.use_missing_data = o.use_missing_data;
  s.missing_indicators = o.missing_indicators;
  s.forests.emplace_back("intensity", stored_forest(f.model, f.features));
  s.numbers = {{"ln_base_rate", {f.ln_base_rate}}, {"dispersion", f.dispersion}, {"prior_sd", {f.prior_sd}},
               {"dispersion_prior", {o.dispersion_a, o.dispersion_b}}, {"conf_level", {options.conf_level}}, {"num_rows", {static_cast<double>(t.n)}}};
  d.finish(t);
  if (o.negative_binomial) {
    d.fit_results.push_back(mat("dispersion_trace", f.dispersion_trace, f.model.spec.num_iterations() + 1));
  }
  Data::Fitted fitted;
  fitted.count = o;
  if (followed != nullptr) {
    internal::as_built(fitted.count, f.model.spec.num_samples, f.model.spec.num_chains);
  }
  fitted.count.prior_sd = f.prior_sd;  // as R's checks: the folds have that of the whole data
  fitted.y.assign(y, y + t.n);
  d.fitted = std::make_shared<const Data::Fitted>(std::move(fitted));
  return WrapperModel(shared);
}

std::vector<unsigned char> WrapperModel::serialize() const { return serialize_model(data_->stored); }

WrapperModel WrapperModel::deserialize(const unsigned char* bytes, std::size_t size) {
  wrapper_require(bytes != nullptr, "this is not a file of a bartMachine model");
  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.stored = deserialize_model(bytes, size);
  wrapper_require(d.kind() != KIND_REGRESSION && d.kind() != KIND_CLASSIFICATION,
                  "the file holds a " + kind_name(d.kind()) + " model: load it as a BartModel");
  wrapper_require(d.kind() < KIND_LINEAR_PART, "the file holds a " + kind_name(d.kind()) + " model: load it as an " +
                                                   (d.kind() == KIND_BCF ? "BcfModel" : "ExtendedModel"));
  wrapper_require(!is_multiclass_kind(d.stored.kind), "the file holds a " + kind_name(d.kind()) + " model: load it as a Multiclass model");
  for (const StoredColumn& c : d.stored.columns) {
    d.columns.push_back({c.name, c.is_factor, c.levels});
  }
  const auto features = d.stored.texts.find("features");
  if (features != d.stored.texts.end()) {
    d.features = features->second;
  } else {
    // the features of the covariates: those of the first forest without the columns the wrapper adds
    const std::size_t added = d.kind() == KIND_CAUSAL ? (count_of(d.stored.numbers, "propensity_mode") > 0 ? 2 : 1)
                              : d.kind() == KIND_RECURRENT ? 3
                              : d.kind() == KIND_HURDLE || d.kind() == KIND_COUNT ? 0
                                                           : 1;
    const std::vector<std::string>& all = d.stored.forests.front().second.features;
    d.features.assign(all.begin(), all.end() - static_cast<std::ptrdiff_t>(std::min(added, all.size())));
  }
  const auto level = d.stored.texts.find("event_level");
  if (level != d.stored.texts.end() && !level->second.empty()) {
    d.event_level = level->second[0];
  }
  return WrapperModel(shared);
}

int WrapperModel::kind() const { return data_->kind(); }
const std::vector<TrainingColumn>& WrapperModel::columns() const { return data_->columns; }
const std::vector<std::string>& WrapperModel::features() const { return data_->features; }
bool WrapperModel::use_missing_data() const { return data_->stored.use_missing_data; }
const std::string& WrapperModel::event_level() const { return data_->event_level; }
const Results& WrapperModel::fit_results() const { return data_->fit_results; }

std::vector<std::string> WrapperModel::roles() const {
  std::vector<std::string> out;
  for (const auto& f : data_->stored.forests) {
    out.push_back(f.first);
  }
  return out;
}

int WrapperModel::num_samples() const { return data_->stored.forests.front().second.num_samples; }
int WrapperModel::num_trees(const std::string& role) const { return data_->stored.forest(role).num_trees; }

Results WrapperModel::summary() const {
  Results out;
  for (const auto& entry : data_->stored.numbers) {
    if (entry.first == "estimates") {
      out.push_back(mat(entry.first, entry.second, 3));
    } else {
      out.push_back(vec(entry.first, entry.second));
    }
  }
  if (data_->kind() == KIND_COUNT) {
    const StoredForest& f = data_->stored.forests.front().second;
    const std::vector<double>& dispersion = data_->numbers("dispersion");
    out.push_back(number("base_rate", data_->base_rate()));
    out.push_back(number("negative_binomial", dispersion.empty() ? 0 : 1));
    out.push_back(number("num_trees", f.num_trees));
    out.push_back(number("num_samples", f.num_samples));
    if (!dispersion.empty()) {
      const DrawSummary s = data_->dispersion_summary();
      out.push_back(number("dispersion_mean", s.mean[0]));
      out.push_back(number("dispersion_lower", s.lower[0]));
      out.push_back(number("dispersion_upper", s.upper[0]));
    }
  }
  return out;
}

std::string WrapperModel::summary_text() const {
  const Data& d = *data_;
  const auto number = [&](const char* name) { return d.numbers(name).at(0); };
  const auto integer = [](double v) { return std::to_string(static_cast<long long>(v)); };
  const StoredForest& first = d.stored.forests.front().second;
  std::string out;
  if (d.kind() == KIND_CAUSAL) {
    const bool binary = number("binary") == 1;
    const int mode = static_cast<int>(number("propensity_mode"));
    out += std::string("bartMachine causal effects of a binary treatment (") + (binary ? "binary" : "continuous") + " response" +
           (binary ? ", effects on P(y = " + d.event_level + ")" : "") + ")\n";
    out += "n = " + integer(number("num_units")) + " (" + integer(number("num_treated")) + " treated), propensity score as covariate: " +
           (mode == 0 ? "no" : mode == 2 ? "given" : "estimated") + "\n";
    out += std::string("overlap rule \"") + (number("overlap_rule") == 1 ? "chisq" : "sd") + "\" flags " + integer(number("num_flagged")) +
           " units" + (number("exclude_flagged") == 1 ? " (left out of the averages)" : "") + "\n\n";
    // print(estimates, digits = 4, row.names = FALSE)
    const std::vector<double>& e = d.numbers("estimates");  // 3 x 4: mean, sd, lower, upper
    const std::vector<double>& averaged = d.numbers("num_averaged");
    const std::string level = text_number(text_round(100 * number("conf_level"), 1), 15);
    std::vector<std::vector<std::string>> columns = {{"ATE", "ATT", "ATC"}};
    for (int j = 0; j < 4; j++) {
      columns.push_back(text_format({e.at(3 * j), e.at(3 * j + 1), e.at(3 * j + 2)}, 4));
    }
    columns.push_back({integer(averaged.at(0)), integer(averaged.at(1)), integer(averaged.at(2))});
    out += text_table({"", "", ""}, {"estimand", "estimate", "sd", "lower_" + level, "upper_" + level, "n"}, columns);
  } else if (d.kind() == KIND_SURVIVAL || d.kind() == KIND_COMPETING_RISKS || d.kind() == KIND_RECURRENT) {
    // a fitted model's counts are R's integers, a loaded one's numbers of the file (doubles, which R may write as 1e+05)
    const bool loaded = d.fit_results.empty();
    const auto count = [&](double v, int digits) { return loaded ? text_number(v, digits) : integer(v); };
    const std::vector<double>& times = d.numbers("times");
    const std::string what = d.kind() == KIND_SURVIVAL ? "discrete-time survival" : d.kind() == KIND_COMPETING_RISKS ? "competing risks" : "recurrent events";
    out += "bartMachine " + what + " model: n = " + count(number("num_subjects"), 7) + " subjects, " + count(number("num_records"), 7) +
           " person-time records, " + std::to_string(times.size()) + " grid times from " +
           text_number(*std::min_element(times.begin(), times.end())) + " to " + text_number(*std::max_element(times.begin(), times.end())) + "\n";
    if (d.kind() == KIND_RECURRENT) {
      out += count(number("num_events"), 7) + " events\n";
    } else {
      std::string events;
      for (double v : d.numbers("event_counts")) {
        events += (events.empty() ? "" : ", ") + count(v, 15);
      }
      out += count(number("num_censored"), 15) + " censored; events: " + events + " \n";
    }
    out += "models: " + std::to_string(d.stored.forests.size()) + " probit BART fits with " + std::to_string(first.num_trees) + " trees and " +
           std::to_string(first.num_samples) + " posterior samples\n";
  } else if (d.kind() == KIND_HURDLE) {
    const double rows = number("num_rows"), zeros = number("num_zeros");
    out += "bartMachine two-part (hurdle) model: n = " + integer(rows) + ", " + integer(zeros) + " zeros (" + text_number(text_round(100 * zeros / rows, 1)) +
           "%), positive part " + (number("log_transform") == 1 ? "on the log scale" : "on the original scale") + "\n";
    // R's mean() adds in long double; printed to 4 digits, the plain sum gives the same text
    const std::vector<double>& sigsqs = d.stored.forest("positive").kept_sigsqs;
    const double mean = reduce_matrix(sigsqs.data(), static_cast<int>(sigsqs.size()), 1, false, true, false)[0];
    out += "zero part: probit BART on all rows; positive part: BART regression on " + integer(rows - zeros) + " rows, posterior mean of sigma^2 " +
           text_number(text_signif(mean, 4)) + "\n";
    out += "each with " + std::to_string(first.num_trees) + " trees and " + std::to_string(first.num_samples) + " posterior samples\n";
  } else if (d.kind() == KIND_COUNT) {
    const bool poisson = d.numbers("dispersion").empty();
    out += std::string("bartMachine count model (") + (poisson ? "Poisson" : "negative binomial") + "): n = " + integer(number("num_rows")) + ", overall rate " +
           text_number(text_signif(d.base_rate(), 4)) + "\n";
    out += "log(rate): " + std::to_string(first.num_trees) + " trees, prior sd " + text_number(text_signif(number("prior_sd"), 3)) + ", " +
           std::to_string(first.num_samples) + " posterior samples\n";
    if (!poisson) {
      const DrawSummary s = d.dispersion_summary();
      out += "dispersion kappa (variance = mean + mean^2 / kappa): posterior mean " + text_number(text_signif(s.mean[0], 3)) + ", " +
             text_number(text_round(100 * number("conf_level"), 0)) + "% interval " + text_number(text_signif(s.lower[0], 3)) + " to " +
             text_number(text_signif(s.upper[0], 3)) + "\n";
    }
  } else {
    wrapper_require(false, "the model has a kind without a summary");
  }
  return out;
}

Results WrapperModel::causal_effects(const Table& covariates, const double* propensity_scores, double conf_level, int num_threads) const {
  const Data& d = *data_;
  d.check_kind({KIND_CAUSAL}, "causal_effects");
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  const auto t = d.table(covariates);
  const int mode = static_cast<int>(count_of(d.stored.numbers, "propensity_mode"));
  wrapper_require((mode == 2) == (propensity_scores != nullptr),
                  mode == 2 ? "the model was given its propensity scores: give those of the new rows"
                            : "the model was not given propensity scores: give none");
  const ModelView outcome = view_of(d.stored.forest("outcome"));
  ModelView scores_model;
  if (mode == 1) {
    scores_model = view_of(d.stored.forest("propensity"));
  }
  if (propensity_scores != nullptr) {
    for (int i = 0; i < t->n; i++) {
      wrapper_require(propensity_scores[i] >= 0 && propensity_scores[i] <= 1, "the propensity scores must be between 0 and 1");
    }
  }
  const CausalEffects e = bart::causal_effects(outcome, mode == 1 ? &scores_model : nullptr, propensity_scores, d.features, t->columns, t->n,
                                               conf_level, num_threads);
  Results r;
  add_effects(r, e, t->n);
  return r;
}

Results WrapperModel::event_curves(const Table& covariates, double horizon, double conf_level, int num_threads) const {
  const Data& d = *data_;
  d.check_kind({KIND_SURVIVAL, KIND_COMPETING_RISKS}, "event_curves");
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  const auto t = d.table(covariates);
  const std::vector<double>& times = d.numbers("times");
  const EventCurves c = event_curves_at(d.event_models(), d.features, times, t->columns, t->n, horizon, conf_level, num_threads);
  const int K = static_cast<int>(times.size());
  Results r;
  r.push_back(vec("times", times));
  r.push_back(mat("survival_mean", c.survival_mean, K));
  r.push_back(mat("survival_lower", c.survival_lower, K));
  r.push_back(mat("survival_upper", c.survival_upper, K));
  if (!c.incidence_mean.empty()) {
    r.push_back(mat("incidence_mean", c.incidence_mean, K));
    r.push_back(mat("incidence_lower", c.incidence_lower, K));
    r.push_back(mat("incidence_upper", c.incidence_upper, K));
  }
  r.push_back(mat("rmst", c.rmst, t->n));
  r.push_back(mat("median", c.median, t->n));
  r.push_back(vec("median_estimate", c.median_estimate));
  r.push_back(vec("median_lower", c.median_lower));
  r.push_back(vec("median_upper", c.median_upper));
  r.push_back(mat("average_survival", c.average_survival, K));
  r.push_back(mat("average_incidence", c.average_incidence, K));
  r.push_back(mat("average_hazard", c.average_hazard, K));
  // the summaries R's predict() gives
  const int G = t->n > 0 ? static_cast<int>(c.rmst.size()) / t->n : 0;
  add_summary(r, "rmst", summarize_rows(c.rmst, t->n, G, conf_level, num_threads));
  add_summary(r, "average_rmst", summarize_rows(c.average_rmst, 1, G, conf_level));  // the engine averages in subject order
  r.push_back(number("rmst_horizon", std::isnan(horizon) ? times.back() : std::min(horizon, times.back())));
  const DrawSummary average = summarize_rows(c.average_survival, K, G, conf_level);
  r.push_back(vec("average_survival_mean", average.mean));
  r.push_back(vec("average_survival_lower", average.lower));
  r.push_back(vec("average_survival_upper", average.upper));
  if (!c.incidence_mean.empty()) {
    const int C = static_cast<int>(d.stored.forests.size());
    std::vector<double> mean, lower, upper;
    for (int cause = 0; cause < C; cause++) {
      const std::vector<double> part(c.average_incidence.begin() + static_cast<std::ptrdiff_t>(cause) * K * G,
                                     c.average_incidence.begin() + static_cast<std::ptrdiff_t>(cause + 1) * K * G);
      const DrawSummary a = summarize_rows(part, K, G, conf_level);
      mean.insert(mean.end(), a.mean.begin(), a.mean.end());
      lower.insert(lower.end(), a.lower.begin(), a.lower.end());
      upper.insert(upper.end(), a.upper.begin(), a.upper.end());
    }
    r.push_back(mat("average_incidence_mean", mean, K));
    r.push_back(mat("average_incidence_lower", lower, K));
    r.push_back(mat("average_incidence_upper", upper, K));
  }
  return r;
}

Results WrapperModel::hazard_ratio(const Table& rows_1, const Table& rows_0, int event, double conf_level, int num_threads) const {
  const Data& d = *data_;
  d.check_kind({KIND_SURVIVAL, KIND_COMPETING_RISKS}, "hazard_ratio");
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  wrapper_require(event >= 1 && event <= static_cast<int>(d.stored.forests.size()), "event must be the code of a type of event of the model");
  const auto t1 = d.table(rows_1);
  const auto t0 = d.table(rows_0);
  const HazardRatio h = bart::hazard_ratio(d.event_models(), d.features, d.numbers("times"), t1->columns, t1->n, t0->columns, t0->n, event,
                                           conf_level, num_threads);
  return {vec("mean", h.mean), vec("median", h.median), vec("lower", h.lower), vec("upper", h.upper)};
}

Results WrapperModel::recurrent(const Table& covariates, const EventHistories& histories, double conf_level, int num_threads) const {
  const Data& d = *data_;
  d.check_kind({KIND_RECURRENT}, "recurrent");
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  const auto t = d.table(covariates);
  wrapper_require(histories.offsets != nullptr && histories.end_time != nullptr, "there are no histories");
  wrapper_require(histories.offsets[0] == 0, "the offsets of the histories must start at 0");
  for (int i = 0; i < t->n; i++) {
    wrapper_require(histories.offsets[i + 1] >= histories.offsets[i], "the offsets of the histories must not decrease");
  }
  wrapper_require(histories.offsets[t->n] == 0 || histories.event_times != nullptr, "there are no event times");
  const std::vector<int> offsets(histories.offsets, histories.offsets + t->n + 1);
  Histories h;
  h.offsets = offsets.data();
  h.times = histories.event_times;
  h.end_time = histories.end_time;
  const RecurrentPrediction p =
      recurrent_at(view_of(d.stored.forest("intensity")), d.features, d.numbers("times"), t->columns, t->n, h, conf_level, num_threads);
  Results r;
  add_records(r, p.records, true);
  add_summary(r, "intensity", p.intensity);
  r.push_back(vec("cumulative_mean", p.cumulative.mean));
  r.push_back(vec("cumulative_lower", p.cumulative.lower));
  r.push_back(vec("cumulative_upper", p.cumulative.upper));
  r.push_back(mat("expected_draws", p.cumulative.total, t->n));
  add_summary(r, "expected", p.expected_events);
  return r;
}

Results WrapperModel::hurdle(const Table& covariates, double conf_level, const std::int32_t* seed, bool keep_draws, int num_threads) const {
  const Data& d = *data_;
  d.check_kind({KIND_HURDLE}, "hurdle");
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  const auto t = d.table(covariates);
  std::int32_t s;
  if (seed != nullptr) {
    s = *seed;
  } else {
    const double stored = count_of(d.stored.numbers, "seed");
    s = std::isnan(stored) ? fresh_seed() : static_cast<std::int32_t>(stored);
  }
  const HurdlePrediction p = hurdle_at(view_of(d.stored.forest("zero")), view_of(d.stored.forest("positive")),
                                       count_of(d.stored.numbers, "log_transform") == 1, d.features, t->columns, t->n, conf_level, s, keep_draws,
                                       num_threads);
  Results r;
  r.push_back(vec("mean", p.mean.mean));
  r.push_back(vec("sd", p.mean.sd));
  r.push_back(vec("lower", p.mean.lower));
  r.push_back(vec("upper", p.mean.upper));
  r.push_back(vec("pi_lower", p.pi_lower));
  r.push_back(vec("pi_upper", p.pi_upper));
  r.push_back(vec("prob_zero", p.prob_zero));
  r.push_back(vec("positive_mean", p.positive_mean));
  if (keep_draws) {
    r.push_back(mat("mean_draws", p.draws.mean, t->n));
    r.push_back(mat("predictive_draws", p.draws.predictive, t->n));
  }
  return r;
}

Results WrapperModel::count(const Table& covariates, const double* exposure, double conf_level, bool keep_draws, int num_threads) const {
  const Data& d = *data_;
  d.check_kind({KIND_COUNT}, "count");
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  const auto t = d.table(covariates);
  check_exposure(exposure, t->n);
  const std::vector<double>& dispersion = d.numbers("dispersion");
  const CountPrediction p = count_at(view_of(d.stored.forest("intensity")), d.numbers("ln_base_rate").at(0), dispersion.empty() ? nullptr : dispersion.data(),
                                     d.features, t->columns, t->n, exposure, conf_level, keep_draws, num_threads);
  Results r;
  r.push_back(vec("mean", p.mean.mean));
  r.push_back(vec("sd", p.mean.sd));
  r.push_back(vec("lower", p.mean.lower));
  r.push_back(vec("upper", p.mean.upper));
  r.push_back(vec("pi_lower", p.pi_lower));
  r.push_back(vec("pi_upper", p.pi_upper));
  r.push_back(vec("prob_zero", p.prob_zero));
  if (keep_draws) {
    r.push_back(mat("mean_draws", p.mean_draws, t->n));
  }
  return r;
}

int model_kind_of(const unsigned char* bytes, std::size_t size) {
  wrapper_require(bytes != nullptr, "this is not a file of a bartMachine model");
  const int version = model_file_version(bytes, size);
  if (version == 3) {
    return static_cast<int>(deserialize_model(bytes, size).kind);
  }
  return read_model_file(bytes, size).classification ? KIND_CLASSIFICATION : KIND_REGRESSION;
}

std::string kind_name(int kind) {
  switch (kind) {
    case KIND_REGRESSION: return "regression";
    case KIND_CLASSIFICATION: return "classification";
    case KIND_CAUSAL: return "causal";
    case KIND_SURVIVAL: return "survival";
    case KIND_COMPETING_RISKS: return "competing_risks";
    case KIND_RECURRENT: return "recurrent";
    case KIND_HURDLE: return "hurdle";
    case KIND_MULTICLASS_SEQUENTIAL: return "multiclass_sequential";
    case KIND_MULTICLASS_PROBIT_INDEPENDENT: return "multiclass_probit_independent";
    case KIND_MULTICLASS_PROBIT: return "multiclass_probit";
    case KIND_MULTICLASS_LOGIT: return "multiclass_logit";
    case KIND_COUNT: return "count";
    case KIND_LINEAR_PART: return "linear_part";
    case KIND_RANDOM_INTERCEPTS: return "random_intercepts";
    case KIND_ORDINAL: return "ordinal";
    case KIND_HETEROSKEDASTIC: return "heteroskedastic";
    case KIND_BCF: return "bcf";
    case KIND_CENSORED: return "censored";
    case KIND_LOG_RESPONSE: return "log_response";
    case KIND_QUANTILE: return "quantile";
    case KIND_NONPARAMETRIC_ERRORS: return "nonparametric_errors";
    default: return "unknown";
  }
}

const NamedArray& find(const Results& results, const std::string& name) {
  for (const NamedArray& a : results) {
    if (a.name == name) {
      return a;
    }
  }
  throw std::invalid_argument("there is no result \"" + name + "\"");
}

// ---------------------------------------------------------------------------------------------------------------------
// Multiclass

struct Multiclass::Data {
  MulticlassModel model;
  MulticlassFileInfo info;
  std::vector<TrainingColumn> columns;
  Results fit_results;
  // what R's summary() prints about the training data and the build, only in the program that built the model
  int num_rows = 0, num_burn_in = -1;
  // and the diagnostics of its chains
  int num_iterations = 0, thin = 1;
  bool dispersed_starts = false;
  double build_seconds = NaN;
  // for models of parts of the training data (check_subject())
  MulticlassFitOptions options;
  std::vector<std::int32_t> classes;

  std::vector<double> encode(const Table& data) const {
    const WrapperTable t(data, &columns);
    wrapper_require(info.use_missing_data || !t.any_missing(), "the data have missing values, and the model was built without use_missing_data");
    return model_matrix(t.columns, t.n, info.missing_indicators, &info.features).x;
  }
};

namespace {

// What the engine takes to build a multiclass model
struct MulticlassProblem {
  WrapperTable table;
  int K = 0;
  std::vector<int> classes;
  bool indicators = false;
  ModelMatrix matrix;
  Options o;
  MulticlassSpec spec;

  MulticlassProblem(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                    int num_threads);
};

MulticlassProblem::MulticlassProblem(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels,
                                     const MulticlassFitOptions& options, int num_threads)
    : table(data) {
  wrapper_require(!options.classification, "a multiclass model sets classification itself: it must be false");
  wrapper_require(!options.log_response, "response_transform = \"log\" is for regression: y must be numeric");
  wrapper_require(std::isnan(options.quantile), "quantile is for regression: y must be numeric.");
  internal::refuse_nonparametric_errors(options);
  if (options.method == MulticlassType::logit) {
    refuse_log_linear_settings(options, "multiclass_method = \"logit\"");
  }
  K = static_cast<int>(class_labels.size());
  wrapper_require(K >= 3, "a multiclass model needs at least 3 classes (use classification for 2)");
  wrapper_require(y != nullptr, "there is no response");
  classes.assign(y, y + table.n);
  std::vector<int> counts(K, 0);
  for (int v : classes) {
    wrapper_require(v >= 0 && v < K, "the response must be a class code from 0 to the number of classes - 1");
    counts[v]++;
  }
  for (int k = 0; k < K; k++) {
    wrapper_require(counts[k] > 0, "the class \"" + class_labels[k] + "\" has no rows");
  }
  indicators = options.use_missing_data && options.missing_indicators;
  matrix = model_matrix(table.columns, table.n, indicators, nullptr, options.factor_orders);
  wrapper_require(options.use_missing_data || std::none_of(matrix.x.begin(), matrix.x.end(), [](double v) { return std::isnan(v); }),
                  "the data have missing values: set use_missing_data");
  o = options;
  if (!options.column_weights.empty()) {
    wrapper_require(options.column_weights.size() == table.columns.size(), "there must be one prior weight per column of the data");
    o.predictor_weights.clear();
    for (std::size_t j = 0; j < matrix.names.size(); j++) {
      o.predictor_weights.push_back(options.column_weights[matrix.data_column[j]] / std::max(1, matrix.num_levels[j]));
    }
  }
  spec.model = model_spec(multiclass_options(o), matrix, true, num_threads);  // keeps k fixed unless sample_k is 1
  spec.num_classes = K;
  spec.method = static_cast<MulticlassMethod>(static_cast<int>(options.method));
  wrapper_require(options.method == MulticlassType::sequential || options.class_order.empty(), "class_order is only for the sequential method");
  wrapper_require(options.method == MulticlassType::probit || options.reference_class == -1, "reference_class is only for the probit method");
  if (!options.class_order.empty()) {
    // all K classes, or all but the last, each once
    std::vector<int> order = options.class_order;
    std::vector<char> seen(K, 0);
    for (int c : order) {
      wrapper_require(c >= 0 && c < K && !seen[c], "class_order must name every class once (or all but the last one)");
      seen[c] = 1;
    }
    wrapper_require(static_cast<int>(order.size()) >= K - 1, "class_order must name every class once (or all but the last one)");
    for (int c = 0; c < K; c++) {
      if (!seen[c]) {
        order.push_back(c);
      }
    }
    spec.class_order = order;
  }
  wrapper_require(options.reference_class >= -1 && options.reference_class < K, "reference_class must be a class code, or -1");
  spec.reference_class = options.reference_class;
  spec.gamma_variance = options.gamma_variance;
  spec.phi_df = options.phi_df;
  spec.phi_scale = options.phi_scale;
  wrapper_require(options.num_mc >= 1, "num_mc must be at least 1");
}

}  // namespace

Multiclass Multiclass::fit(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                           int num_threads, const ShareDone& progress) {
  return build(data, y, class_labels, options, num_threads, progress, nullptr);
}

Multiclass Multiclass::build(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels, const MulticlassFitOptions& options,
                           int num_threads, const ShareDone& progress, const internal::Followed* followed) {
  const auto start = std::chrono::steady_clock::now();
  const MulticlassProblem problem(data, y, class_labels, options, num_threads);
  const WrapperTable& t = problem.table;
  const int K = problem.K;
  const std::vector<int>& classes = problem.classes;
  const bool indicators = problem.indicators;
  const ModelMatrix& matrix = problem.matrix;
  const Options& o = problem.o;
  MulticlassSpec spec = problem.spec;
  const int num_models = options.method == MulticlassType::sequential ? K - 1 : 1;
  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  BetweenSlices between_slices = followed != nullptr ? followed->report : progress_of(progress, num_models, o);
  if (!between_slices) {
    between_slices = [](const std::vector<int>&) {};  // build_multiclass calls it without checking
  }
  if (followed != nullptr) {
    std::vector<std::string> names;
    std::vector<double> work;
    if (options.method == MulticlassType::sequential) {  // every binary model has the records of the classes that are left
      double left = t.n;
      for (int f = 0; f < K - 1; f++) {
        const int c = spec.class_order.empty() ? f : spec.class_order[f];
        names.push_back(class_labels[c] + " vs later");
        work.push_back(left);
        left -= static_cast<double>(std::count(classes.begin(), classes.end(), c));
      }
    }
    followed->begin(internal::BuildPlan(o, spec.model.num_samples, num_threads, std::move(names), std::move(work)));
    followed->ready();
  }
  ModelSpec built;
  d.model = build_multiclass(spec, matrix.x.data(), t.n, static_cast<int>(matrix.names.size()), classes, num_threads, between_slices, stop_of(followed), &built);
  if (built.num_samples == 0) {
    throw NothingBuilt("The build was stopped before the burn-in was over, so there are no draws to make a model of.");
  }
  spec.model.num_samples = built.num_samples;  // less than asked for if it was stopped
  spec.model.num_chains = built.num_chains;
  d.columns = training_columns(t);
  d.info.class_labels = class_labels;
  d.info.features = matrix.names;
  d.info.columns = stored_columns(d.columns);
  d.info.use_missing_data = options.use_missing_data;
  d.info.missing_indicators = indicators;
  d.info.num_chains = spec.model.num_chains;
  d.info.has_seed = spec.model.has_seed;
  d.info.seed = spec.model.seed;
  d.info.num_mc = options.num_mc;
  // the in-sample probabilities and errors, as R's bartMachine() with run_in_sample
  std::vector<double> p_hat(static_cast<std::size_t>(t.n) * K);
  multiclass_probabilities(view_of(d.model), matrix.x.data(), t.n, d.info.num_mc, num_threads, nullptr, p_hat.data());
  Results& r = d.fit_results;
  r.push_back(mat("p_hat_train", p_hat, t.n));
  for (NamedArray& a : errors(y, p_hat.data(), t.n, K)) {
    r.push_back(std::move(a));
  }
  for (std::size_t f = 0; f < d.model.num_leaves.size(); f++) {
    r.push_back(mat("num_leaves_" + std::to_string(f + 1), std::vector<double>(d.model.num_leaves[f].begin(), d.model.num_leaves[f].end()),
                    spec.model.num_iterations() + 1));
  }
  if (!d.model.sigma22.empty()) {
    r.push_back(mat("sigma22", d.model.sigma22, spec.model.num_iterations() + 1));
  }
  d.num_rows = t.n;
  d.options = options;
  if (followed != nullptr) {
    internal::as_built(d.options, built.num_samples, built.num_chains);
  }
  d.classes.assign(y, y + t.n);
  d.num_burn_in = spec.model.settings.num_burn_in;
  d.num_iterations = spec.model.num_iterations();
  d.thin = spec.model.settings.thin;
  d.dispersed_starts = spec.model.settings.dispersed_starts;
  d.build_seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
  return Multiclass(shared);
}

void Multiclass::partial_dependence(const Table& data, int feature, const std::vector<double>& values, int num_threads, double* averages) const {
  wrapper_require(feature >= 0 && feature < static_cast<int>(features().size()) && !values.empty() && averages != nullptr,
                  "there is no such feature, no value, or nowhere to put the result");
  const std::vector<double> x = data_->encode(data);
  const std::vector<double> r = multiclass_partial_dependence(view_of(data_->model), x.data(), data.num_rows, feature, values, data_->info.num_mc, num_threads);
  std::copy(r.begin(), r.end(), averages);
}

Results Multiclass::inclusion(bool count_trees) const {
  const MulticlassView view = view_of(data_->model);
  const std::size_t F = view.forests.size(), p = features().size();
  std::vector<double> by_forest(F * p, 0.0), forest_class;
  for (std::size_t f = 0; f < F; f++) {
    const std::size_t G = static_cast<std::size_t>(view.forests[f].num_samples);
    std::vector<int> counts(G * p);
    count_splits(view.forests[f], count_trees, counts.data());
    double total = 0;
    for (std::size_t j = 0; j < p; j++) {
      double sum = 0;
      for (std::size_t g = 0; g < G; g++) {
        sum += counts[j * G + g];
      }
      by_forest[f + F * j] = sum;
      total += sum;
    }
    for (std::size_t j = 0; j < p; j++) {
      by_forest[f + F * j] /= total;
    }
    forest_class.push_back(view.forest_class[f]);
  }
  return {mat("by_forest", by_forest, static_cast<int>(F)), vec("mean", reduce_matrix(by_forest.data(), static_cast<int>(F), static_cast<int>(p), false, true, false)),
          vec("forest_class", forest_class)};
}

PermutationTest multiclass_permutation_test(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels,
                                            const MulticlassFitOptions& options, const std::vector<int>& columns, int num_permutations, int num_threads,
                                            const ShareDone& progress) {
  wrapper_require(num_permutations >= 1, "there must be at least one permutation");
  const MulticlassProblem problem(data, y, class_labels, options, num_threads);
  std::vector<int> permuted;
  for (int c : columns) {
    wrapper_require(c >= 0 && c < static_cast<int>(data.columns.size()), "there is no such column to permute");
    for (int j : columns_of(problem.matrix, c)) {
      permuted.push_back(j);
    }
  }
  const int n = problem.table.n, p = static_cast<int>(problem.matrix.names.size());
  const double* x = problem.matrix.x.data();
  BetweenSlices between_slices = progress_of(progress, (options.method == MulticlassType::sequential ? problem.K - 1 : 1) * (num_permutations + 1), problem.o, true);
  if (!between_slices) {
    between_slices = [](const std::vector<int>&) {};
  }
  const MulticlassModel model = build_multiclass(problem.spec, x, n, p, problem.classes, num_threads, between_slices);
  std::vector<double> prob(static_cast<std::size_t>(n) * problem.K);
  multiclass_probabilities(view_of(model), x, n, options.num_mc, num_threads, nullptr, prob.data());
  PermutationTest out;
  out.fit = multiclass_errors(problem.classes.data(), prob.data(), n, problem.K).brier;
  out.permuted_fits = multiclass_permuted_losses(problem.spec, x, n, p, problem.classes, permuted, num_permutations, MulticlassLoss::brier, options.num_mc,
                                                 num_threads, between_slices);
  if (progress && !progress(1)) {  // the sequential method's binary models do not say how far they are: only this and that they can be stopped
    throw Interrupted();
  }
  const auto at_least_as_good = std::count_if(out.permuted_fits.begin(), out.permuted_fits.end(), [&](double v) { return v <= out.fit; });
  out.p_value = static_cast<double>(at_least_as_good + 1) / (static_cast<double>(num_permutations) + 1);
  return out;
}

std::vector<unsigned char> Multiclass::serialize() const { return serialize_model(stored_multiclass(data_->model, data_->info)); }

Multiclass Multiclass::deserialize(const unsigned char* bytes, std::size_t size) {
  wrapper_require(bytes != nullptr, "this is not a file of a bartMachine model");
  const StoredModel stored = deserialize_model(bytes, size);
  wrapper_require(is_multiclass_kind(stored.kind), "the file holds a " + kind_name(static_cast<int>(stored.kind)) + " model, not a multiclass one");
  const auto shared = std::make_shared<Data>();
  Data& d = *shared;
  d.model = multiclass_of_stored(stored, &d.info);
  for (const StoredColumn& c : d.info.columns) {
    d.columns.push_back({c.name, c.is_factor, c.levels});
  }
  return Multiclass(shared);
}

int Multiclass::kind() const { return KIND_MULTICLASS_SEQUENTIAL + static_cast<int>(data_->model.method); }
MulticlassType Multiclass::method() const { return static_cast<MulticlassType>(static_cast<int>(data_->model.method)); }
const std::vector<std::string>& Multiclass::class_labels() const { return data_->info.class_labels; }
int Multiclass::num_classes() const { return data_->model.num_classes; }
int Multiclass::num_samples() const { return data_->model.num_samples; }
int Multiclass::num_trees() const { return data_->model.num_trees; }
const std::vector<TrainingColumn>& Multiclass::columns() const { return data_->columns; }
const std::vector<std::string>& Multiclass::features() const { return data_->info.features; }
const Results& Multiclass::fit_results() const { return data_->fit_results; }
std::vector<double> Multiclass::covariances() const { return data_->model.covariances; }

std::vector<int> Multiclass::class_order() const {
  std::vector<int> out = data_->model.forest_class;
  if (data_->model.last_class >= 0) {
    out.push_back(data_->model.last_class);
  }
  return out;
}

int Multiclass::reference_class() const { return data_->model.method == MulticlassMethod::probit ? data_->model.last_class : -1; }

void Multiclass::probabilities(const Table& data, int num_threads, double* mean, double* draws) const {
  wrapper_require(mean != nullptr || draws != nullptr, "there is nowhere to put the probabilities");
  const std::vector<double> x = data_->encode(data);
  multiclass_probabilities(view_of(data_->model), x.data(), data.num_rows, data_->info.num_mc, num_threads, draws, mean);
}

void Multiclass::credible_intervals(const Table& data, double conf_level, int num_threads, double* intervals) const {
  wrapper_require(conf_level > 0 && conf_level < 1, "conf_level must be between 0 and 1");
  wrapper_require(intervals != nullptr, "there is nowhere to put the intervals");
  const int n = data.num_rows, S = num_samples(), K = num_classes();
  std::vector<double> draws(static_cast<std::size_t>(n) * S * K);
  probabilities(data, num_threads, nullptr, draws.data());
  multiclass_intervals(draws.data(), n, S, K, conf_level, num_threads, intervals);
}

Results Multiclass::errors(const std::int32_t* y, const double* prob, int n, int num_classes) {
  wrapper_require(y != nullptr && prob != nullptr && n >= 1 && num_classes >= 2, "errors need classes and probabilities");
  const std::vector<int> classes(y, y + n);
  for (int v : classes) {
    wrapper_require(v >= 0 && v < num_classes, "the classes must be codes from 0 to the number of classes - 1");
  }
  const MulticlassErrors e = multiclass_errors(classes.data(), prob, n, num_classes);
  return {mat("counts", std::vector<double>(e.counts.begin(), e.counts.end()), num_classes), number("misclassified", e.misclassified),
          number("brier", e.brier), number("log_loss", e.log_loss)};
}

namespace {

// The confusion matrix of R's multiclass_errors(): actual classes in rows, predicted in columns, the error rates in the margins, by column
std::vector<std::vector<double>> confusion_with_margins(const Results& fit_results, int K) {
  const std::vector<double>& counts = find(fit_results, "counts").values;  // [actual + K * predicted]
  std::vector<std::vector<double>> m(static_cast<std::size_t>(K + 1), std::vector<double>(static_cast<std::size_t>(K + 1), 0.0));  // by column
  for (int a = 0; a < K; a++) {
    for (int p = 0; p < K; p++) {
      m[p][a] = counts[static_cast<std::size_t>(a + K * p)];
    }
  }
  for (int k = 0; k < K; k++) {
    double column = 0, row = 0;
    for (int i = 0; i < K; i++) {
      column += m[k][i];
      row += m[i][k];
    }
    m[k][K] = text_round(1 - m[k][k] / std::max(column, 1.0), 3);
    m[K][k] = text_round(1 - m[k][k] / std::max(row, 1.0), 3);
  }
  m[K][K] = text_round(find(fit_results, "misclassified").values.at(0), 3);
  return m;
}

}  // namespace

Results Multiclass::summary_values() const {
  const Data& d = *data_;
  const bool built_here = d.num_burn_in >= 0;
  Results out;
  const auto put = [&](const char* name, double v) { out.push_back({name, {v}, {1}}); };
  put("n", built_here ? d.num_rows : NaN);
  put("num_trees", num_trees());
  put("num_burn_in", built_here ? d.num_burn_in : NaN);
  put("num_samples", num_samples());
  put("time_to_build", d.build_seconds);
  if (!d.fit_results.empty()) {
    NamedArray confusion{"confusion_matrix", {}, {num_classes() + 1, num_classes() + 1}};
    for (const std::vector<double>& column : confusion_with_margins(d.fit_results, num_classes())) {
      confusion.values.insert(confusion.values.end(), column.begin(), column.end());
    }
    out.push_back(std::move(confusion));
  }
  return out;
}

std::string Multiclass::summary(const std::string& version) const {
  const Data& d = *data_;
  const std::vector<std::string>& labels = d.info.class_labels;
  const int K = num_classes();
  std::string out = "bartMachine v" + version + " for multiclass classification (" + std::to_string(K) + " classes, method \"" +
                    MULTICLASS_METHOD_NAMES[static_cast<int>(d.model.method)] + "\")\n\n";
  if (d.model.method == MulticlassMethod::sequential) {
    std::string order;
    for (int c : class_order()) {
      order += (order.empty() ? "" : ", ") + labels[static_cast<std::size_t>(c)];
    }
    out += "class order: " + order + " \n";
  }
  if (d.model.method == MulticlassMethod::probit) {
    out += "reference class: " + labels[static_cast<std::size_t>(d.model.last_class)] + " \n";
    out += "posterior mean of the covariance of the utilities:\n";
    // print(round(apply(covariances, 1 : 2, mean), 3)): R's mean() adds in long double; rounded to 3 decimals, the plain sum gives the same
    const int D = static_cast<int>(d.model.forest_class.size());
    const std::vector<double>& c = d.model.covariances;
    const int S = static_cast<int>(c.size()) / std::max(1, D * D);
    const std::vector<double> means = reduce_matrix(c.data(), D * D, S, true, true, false);
    std::vector<std::string> names;
    for (int f : d.model.forest_class) {
      names.push_back(labels[static_cast<std::size_t>(f)]);
    }
    std::vector<std::vector<std::string>> columns;
    for (int j = 0; j < D; j++) {
      std::vector<double> column;
      for (int i = 0; i < D; i++) {
        column.push_back(text_round(means[static_cast<std::size_t>(i + D * j)], 3));
      }
      columns.push_back(text_format(column, 7));
    }
    out += text_table(names, names, columns);
  }
  const bool built_here = d.num_burn_in >= 0;
  out += "training data size: n = " + (built_here ? std::to_string(d.num_rows) : std::string("NA")) + " \n";
  out += "built in " + (std::isfinite(d.build_seconds) ? text_number(text_round(d.build_seconds, 2)) : std::string("NA")) + " secs with " +
         std::to_string(num_trees()) + " trees per forest, " + (built_here ? std::to_string(d.num_burn_in) : std::string("NA")) + " burn-in and " +
         std::to_string(num_samples()) + " post. samples\n\n";
  if (!d.fit_results.empty()) {
    const std::vector<std::vector<double>> m = confusion_with_margins(d.fit_results, K);
    std::vector<std::string> rows, names;
    for (int k = 0; k < K; k++) {
      rows.push_back("actual " + labels[static_cast<std::size_t>(k)]);
      names.push_back("predicted " + labels[static_cast<std::size_t>(k)]);
    }
    rows.emplace_back("use errors");
    names.emplace_back("model errors");
    std::vector<std::vector<std::string>> columns;
    for (const std::vector<double>& column : m) {
      columns.push_back(text_format(column, 7));
    }
    out += "confusion matrix:\n\n" + text_table(rows, names, columns);
  }
  return out + internal::held_out_hint(true);
}

Results Multiclass::held_out_errors(const Table& data, const std::int32_t* y, int num_threads) const {
  wrapper_require(y != nullptr && data.num_rows >= 1, "the held-out error needs data and one response for every row");
  const std::size_t n = static_cast<std::size_t>(data.num_rows);
  std::vector<double> prob(n * num_classes());
  probabilities(data, num_threads, prob.data());
  const Results e = errors(y, prob.data(), data.num_rows, num_classes());
  return {number("held_out_n", data.num_rows), number("held_out_misclassification_error", find(e, "misclassified").values.at(0)),
          number("held_out_brier_score", find(e, "brier").values.at(0))};
}

std::string WrapperModel::fit_warning() const {
  std::vector<DataColumn> columns;
  for (const TrainingColumn& c : data_->columns) {
    columns.emplace_back();
    columns.back().name = c.name;
    columns.back().is_factor = c.is_factor;
  }
  return renamed_columns_warning(columns, beside_added_columns_as_in(columns, data_->features));
}

std::string WrapperModel::new_data_warning(const Table& covariates) const {
  return internal::ignored_features_warning(covariates, data_->columns, data_->features, data_->stored.missing_indicators);
}

std::string Multiclass::new_data_warning(const Table& data) const {
  return internal::ignored_features_warning(data, data_->columns, data_->info.features, data_->info.missing_indicators);
}

Results Multiclass::convergence_diagnostics(const Table* training, const ConvergenceOptions& o, int num_threads) const {
  const Data& d = *data_;
  internal::check_convergence_options(o);
  wrapper_require(d.num_burn_in >= 0 && !d.model.num_leaves.empty(),
                  "This multiclass model has no record of its chains (it was loaded from a file): refit it to check convergence.");
  const std::vector<int> rows = internal::convergence_rows(o, training, d.num_rows);
  const int S = num_samples(), K = num_classes(), num_chains = d.info.num_chains;
  const internal::KeptLayout layout = internal::kept_layout(S, num_chains);
  const int per_chain = (S - 1) / num_chains + 1;
  std::vector<int> all_chains(static_cast<std::size_t>(num_chains));
  for (int c = 0; c < num_chains; c++) {
    all_chains[c] = c;
  }
  std::vector<internal::Quantity> quantities;
  std::vector<double> of_class;
  for (std::size_t f = 0; f < d.model.num_leaves.size(); f++) {
    quantities.push_back({2, NaN, internal::kept_of_record(d.model.num_leaves[f], d.num_iterations, num_chains, d.num_burn_in, d.thin, per_chain), per_chain,
                          all_chains});
    of_class.push_back(d.model.forest_class[f]);
  }
  if (!rows.empty()) {
    const internal::RowsOfTable subset(*training, rows);
    const std::size_t nr = rows.size();
    std::vector<double> draws(nr * static_cast<std::size_t>(S) * static_cast<std::size_t>(K));
    probabilities(subset.table(), num_threads, nullptr, draws.data());
    for (int k = 0; k < K; k++) {
      for (std::size_t i = 0; i < nr; i++) {
        std::vector<double> pooled(static_cast<std::size_t>(S));
        for (int g = 0; g < S; g++) {
          pooled[g] = draws[i + nr * (static_cast<std::size_t>(g) + static_cast<std::size_t>(S) * static_cast<std::size_t>(k))];
        }
        quantities.push_back({4, static_cast<double>(rows[i]), internal::to_chains(pooled, layout), layout.length, layout.chains});
        of_class.push_back(k);
      }
    }
  }
  internal::ConvergenceSetup setup;
  setup.num_chains = num_chains;
  setup.draws_per_chain = per_chain;
  setup.thin = d.thin;
  setup.dispersed_starts = d.dispersed_starts;
  setup.classification = true;
  Results out = internal::diagnose(quantities, layout, rows, setup, o);
  out.push_back(vec("class", of_class));
  return out;
}

std::string Multiclass::convergence_text(const Results& diagnostics, int max_rows_shown) const {
  const std::vector<double>& of_class = find(diagnostics, "class").values;
  const std::vector<std::string>& labels = class_labels();
  return internal::diagnostics_text(diagnostics, max_rows_shown, [&](std::size_t i) {
    wrapper_require(i < of_class.size() && of_class[i] >= 0 && of_class[i] < static_cast<double>(labels.size()), "the diagnostics are not of this model");
    return "num_leaves[" + labels[static_cast<std::size_t>(of_class[i])] + (method() == MulticlassType::sequential ? " vs later" : "") + "]";
  }, true);
}

std::string multiclass_fit_messages(int num_classes, const MulticlassFitOptions& options) {
  return "bartMachine building a multiclass model of " + std::to_string(num_classes) + " classes with method \"" + MULTICLASS_METHOD_NAMES[static_cast<int>(options.method)] + "\"...\n";
}

namespace {

// The settings that bartMachineCV() tries for a multiclass model
internal::CvGrid multiclass_cv_grid(const MulticlassFitOptions& options, CvOptions cv) {
  if (options.method == MulticlassType::logit) {
    refuse_log_linear_settings(options, "multiclass_method = \"logit\"");
    if (cv.k_cvs.empty()) {
      cv.k_cvs = {1, 2, 3.5};  // about the prior standard deviations that Murray (2021) cross-validates over
    }
  }
  return internal::cv_grid(cv, options, true, options.sample_k == 1, true);
}

}  // namespace

internal::MulticlassChoice internal::choose_multiclass(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels,
                                                       const MulticlassFitOptions& options, const CvOptions& cv, int num_threads, const ShareDone& progress,
                                                       const std::function<void()>& ready) {
  wrapper_require(cv.search == CvSearch::grid && cv.search_budget == 0, "Multiclass models are cross-validated on a grid only (search = \"grid\").");
  wrapper_require(cv.cv_chain_share == 1, "cv_chain_share is not available for multiclass models");
  const internal::CvGrid grid = multiclass_cv_grid(options, cv);
  const std::vector<int> folds = internal::cv_folds(cv, data.num_rows, options);
  std::vector<ModelSpec> settings;
  for (std::size_t g = 0; g < grid.size(); g++) {
    MulticlassFitOptions at = options;
    at.num_trees = grid.num_trees[g];
    at.k = grid.k[g];
    at.alpha = grid.alpha[g];
    settings.push_back(MulticlassProblem(data, y, class_labels, at, num_threads).spec.model);
  }
  const MulticlassProblem problem(data, y, class_labels, options, num_threads);
  if (ready) {
    ready();
  }
  const int num_fits = static_cast<int>(grid.size()) * cv.num_folds;
  const double share_of_cv = static_cast<double>(num_fits) / (num_fits + 1);
  // the iterations of all chains of the folds' models
  double per_model = 0;
  for (const ModelSpec& s : settings) {
    per_model = std::max(per_model, static_cast<double>(s.num_iterations()));
  }
  double reported = 0;
  const std::vector<MulticlassErrors> errors = multiclass_cross_validate(
      problem.spec, settings, problem.matrix.x.data(), problem.table.n, static_cast<int>(problem.matrix.names.size()), problem.classes, folds, options.num_mc,
      num_threads, [&](const std::vector<int>& iterations) {
        double done = 0;
        for (int i : iterations) {
          done += std::max(i, 0);
        }
        reported = std::max(reported, std::min(1.0, done / (per_model * std::max<std::size_t>(1, iterations.size()))) * share_of_cv);
        if (progress && !progress(reported)) {
          throw Interrupted();
        }
      });
  std::vector<double> error;
  for (const MulticlassErrors& e : errors) {
    error.push_back(cv.loss == CvLoss::brier ? e.brier : cv.loss == CvLoss::log ? e.log_loss : e.misclassified);
  }
  const std::vector<std::size_t> order = internal::increasing(error);
  wrapper_require(!std::isnan(error[order[0]]), "The out-of-fold error is not defined for any of the hyperparameters tried.");
  MulticlassFitOptions chosen = options;
  chosen.sparse = chosen.sparse != 0;  // resolved: -1 is on here
  chosen.num_trees = grid.num_trees[order[0]];
  chosen.k = grid.k[order[0]];
  chosen.alpha = grid.alpha[order[0]];
  std::vector<double> k, num_trees, alpha, brier, log_loss, misclassified, oos, diff;
  for (std::size_t g : order) {
    k.push_back(grid.k[g]);
    num_trees.push_back(grid.num_trees[g]);
    alpha.push_back(grid.alpha[g]);
    brier.push_back(errors[g].brier);
    log_loss.push_back(errors[g].log_loss);
    misclassified.push_back(errors[g].misclassified);
    oos.push_back(error[g]);
    diff.push_back((error[g] - error[order[0]]) / error[order[0]] * 100);
  }
  return {std::move(chosen),
          {vec("k", k), vec("num_trees", num_trees), vec("alpha", alpha), vec("brier_score", brier), vec("log_loss", log_loss),
           vec("misclassification_error", misclassified), vec("oos_error", oos), vec("percent_diff", diff), vec_of("folds", folds)}, share_of_cv};
}

MulticlassCvModel fit_multiclass_cv(const Table& data, const std::int32_t* y, const std::vector<std::string>& class_labels,
                                    const MulticlassFitOptions& options, const CvOptions& cv, int num_threads, const ShareDone& progress) {
  internal::MulticlassChoice best = internal::choose_multiclass(data, y, class_labels, options, cv, num_threads, progress, nullptr);
  const double share_of_cv = best.share_of_cv;
  Multiclass model = Multiclass::fit(data, y, class_labels, best.options, num_threads,
                                     progress ? ShareDone([&](double share) { return progress(share_of_cv + share * (1 - share_of_cv)); }) : nullptr);
  return {std::move(model), std::move(best.options), std::move(best.stats)};
}

std::string multiclass_cv_message(const MulticlassFitOptions& options, const CvOptions& cv, const Results* stats) {
  const internal::CvGrid grid = multiclass_cv_grid(options, cv);
  if (stats == nullptr) {
    return "  bartMachine CV (multiclass, " + std::string(MULTICLASS_METHOD_NAMES[static_cast<int>(options.method)]) + "): " + std::to_string(grid.size()) + " settings x " +
           std::to_string(cv.num_folds) + " folds\n";
  }
  const auto first = [&](const char* name) { return internal::r_number(find(*stats, name).values.at(0)); };
  return "  bartMachine CV win: k: " + first("k") + " m: " + first("num_trees") + (grid.show_alpha ? " alpha: " + first("alpha") : "") + "\n";
}

// ---------------------------------------------------------------------------------------------------------------------
// What the checks of bart_model_checks.cpp ask of a model (its functions hold the model)

static Progress folds_done(const ShareDone& progress, int num_folds) {
  return [progress, num_folds](int done) {
    if (progress && !progress(std::min(1.0, static_cast<double>(done) / num_folds))) {
      throw Interrupted();
    }
  };
}

internal::CheckSubject WrapperModel::check_subject() const {
  using internal::CheckSubject;
  const std::shared_ptr<const Data> shared = data_;
  const Data& d = *shared;
  CheckSubject s;
  s.use_missing_data = d.stored.use_missing_data;
  s.has_fit = d.fitted != nullptr;
  if (s.has_fit) {
    s.y = d.fitted->y;
    s.event = d.fitted->event;
    s.num_rows = static_cast<int>(s.y.size());
  }
  const int kind = this->kind();
  s.r_class = kind == KIND_CAUSAL ? "bartMachineCausal" : kind == KIND_COUNT ? "bartMachineCount" : kind == KIND_HURDLE ? "bartMachineHurdle" : "bartMachineSurvival";
  if (kind == KIND_CAUSAL) {
    return s;
  }
  s.kind = kind == KIND_COUNT ? CheckSubject::Kind::count : kind == KIND_HURDLE ? CheckSubject::Kind::hurdle : CheckSubject::Kind::survival;
  s.design = [shared](const Table& data) {
    internal::PlainMatrix m = internal::plain_matrix(data, shared->columns);
    return CheckSubject::Design{std::move(m.x), std::move(m.names)};
  };
  const auto training_table = [shared](const Table& training) {
    auto t = shared->table(training);
    wrapper_require(t->n == static_cast<int>(shared->fitted->y.size()), "the training data must have the rows the model was fitted to");
    return t;
  };
  if (kind == KIND_COUNT) {
    s.negative_binomial = !d.numbers("dispersion").empty();
    const auto means = [model = *this](const Table& data, const double* exposure, int num_threads) { return model.count(data, exposure, 0.95, true, num_threads); };
    s.at_new = [shared, means](const Table& data, const std::vector<double>& y, const std::vector<double>&, const double* exposure, int num_threads, bool joint) {
      const Results r = means(data, exposure, num_threads);
      const NamedArray* draws = &find(r, "mean_draws");
      CheckSubject::AtNew out;
      out.mean = find(r, "mean").values;
      out.scores = count_scores(draws->values, shared->numbers("dispersion"), y, draws->dim[1], num_threads, joint);
      return out;
    };
    s.replicates = [shared, means](const Table& training, int num_draws, std::int32_t seed, int num_threads) {
      const std::vector<double>& exposure = shared->fitted->count.exposure;
      const Results r = means(training, exposure.empty() ? nullptr : exposure.data(), num_threads);
      const NamedArray* draws = &find(r, "mean_draws");
      return count_replicates(draws->values, shared->numbers("dispersion"), draws->dim[0], draws->dim[1], num_draws, seed);
    };
    s.held_out = [shared, training_table](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
      const auto t = training_table(training);
      return held_out_counts(t->columns, t->n, shared->fitted->y.data(), shared->fitted->count, o, num_threads, folds_done(progress, o.num_folds));
    };
  } else if (kind == KIND_HURDLE) {
    s.at_new = [shared, model = *this](const Table& data, const std::vector<double>& y, const std::vector<double>&, const double*, int num_threads, bool joint) {
      const auto t = shared->table(data);
      const std::int32_t seed = 0;  // of the predictive draws, which are not used
      CheckSubject::AtNew out;
      out.mean = find(model.hurdle(data, 0.95, &seed, false, num_threads), "mean").values;
      out.scores = hurdle_scores_at(view_of(shared->stored.forest("zero")), view_of(shared->stored.forest("positive")),
                                    count_of(shared->stored.numbers, "log_transform") == 1, shared->features, t->columns, t->n, y, num_threads, joint);
      return out;
    };
    s.replicates = [model = *this](const Table& training, int num_draws, std::int32_t seed, int num_threads) {
      const Results r = model.hurdle(training, 0.95, &seed, true, num_threads);
      const NamedArray* draws = &find(r, "predictive_draws");
      return some_draws(draws->values, draws->dim[0], draws->dim[1], num_draws);
    };
    s.held_out = [shared, training_table](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
      const auto t = training_table(training);
      return held_out_hurdle(t->columns, t->n, shared->fitted->y.data(), shared->fitted->hurdle, o, num_threads, folds_done(progress, o.num_folds));
    };
  } else {
    s.one_event = kind == KIND_SURVIVAL;
    if (s.one_event) {
      s.grid = d.numbers("times");
      s.held_out = [shared, training_table, grid = s.grid](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
        const auto t = training_table(training);
        return held_out_survival(t->columns, t->n, shared->fitted->y.data(), shared->fitted->event.data(), shared->fitted->events, grid, o, num_threads,
                                 folds_done(progress, o.num_folds));
      };
      s.survival_at = [model = *this, grid = s.grid](const Table& data, const std::vector<double>& time, const std::vector<double>& times, bool, int num_threads) {
        const std::vector<double> curves = find(model.event_curves(data, NaN, 0.95, num_threads), "survival_mean").values;
        const std::size_t K = grid.size(), n = static_cast<std::size_t>(data.num_rows);
        std::vector<double> by_row(curves.size());  // n x K
        for (std::size_t i = 0; i < n; i++) {
          for (std::size_t j = 0; j < K; j++) {
            by_row[j * n + i] = curves[i * K + j];
          }
        }
        return discrete_survival(by_row, grid, time, times);
      };
    }
  }
  return s;
}

internal::CausalSubject WrapperModel::causal_subject() const {
  const Data& d = *data_;
  wrapper_require(kind() == KIND_CAUSAL, "check_causal_assumptions() is for models of bart_machine_causal(); this object has the class \"" + check_subject().r_class + "\".");
  internal::CausalSubject s;
  if (d.fitted != nullptr) {
    s = d.fitted->causal;
    for (const NamedArray& a : d.fit_results) {
      if (a.name == "propensity") {
        s.propensity = a.values;
      } else if (a.name == "flagged") {
        s.flagged = a.values;
      }
    }
  }
  s.columns = d.columns;
  s.effect_draws = {d.numbers("ate_draws"), d.numbers("att_draws"), d.numbers("atc_draws")};
  return s;
}

internal::CheckSubject Multiclass::check_subject() const {
  using internal::CheckSubject;
  const std::shared_ptr<const Data> shared = data_;
  const Data& d = *shared;
  CheckSubject s;
  s.kind = CheckSubject::Kind::classes;
  s.pred_type = "multiclass";
  s.levels = d.info.class_labels;
  s.use_missing_data = d.info.use_missing_data;
  s.has_fit = !d.classes.empty();
  s.num_rows = d.num_rows;
  s.y.assign(d.classes.begin(), d.classes.end());
  s.num_features = static_cast<int>(d.info.features.size());
  s.feature_shares = find(inclusion(false), "mean").values;
  for (const TrainingColumn& c : d.columns) {
    if (!c.is_factor) {
      s.numeric_columns.push_back(c.name);
    }
  }
  s.design = [shared](const Table& data) { return CheckSubject::Design{shared->encode(data), shared->info.features}; };
  s.at_new = [model = *this](const Table& data, const std::vector<double>&, const std::vector<double>&, const double*, int num_threads, bool joint) {
    CheckSubject::AtNew out;
    out.probabilities.resize(static_cast<std::size_t>(data.num_rows) * model.num_classes());
    if (joint) {
      out.draws.resize(out.probabilities.size() * static_cast<std::size_t>(model.num_samples()));
    }
    model.probabilities(data, num_threads, out.probabilities.data(), joint ? out.draws.data() : nullptr);
    return out;
  };
  s.held_out_probabilities = [shared](const Table& training, const HeldOutOptions& o, int num_threads, const ShareDone& progress) {
    const Data& m = *shared;
    wrapper_require(training.num_rows == m.num_rows, "the training data must have the rows the model was fitted to");
    MulticlassFitOptions options = m.options;
    options.num_chains = std::max(1, options.num_chains);  // so that the result does not depend on the number of threads
    options.has_seed = true;
    options.seed = o.seed;
    const MulticlassProblem problem(training, m.classes.data(), m.info.class_labels, options, num_threads);
    double reported = 0;
    const double per_chain = problem.spec.model.num_iterations();
    return multiclass_held_out(problem.spec, problem.matrix.x.data(), problem.table.n, static_cast<int>(problem.matrix.names.size()), problem.classes, o.fold,
                               m.info.num_mc, num_threads, [&](const std::vector<int>& iterations) {
                                 double done = 0;
                                 for (const int i : iterations) {
                                   done += std::max(i, 0);
                                 }
                                 reported = std::max(reported, std::min(1.0, done / (per_chain * static_cast<double>(std::max<std::size_t>(1, iterations.size())))));
                                 if (progress && !progress(reported)) {
                                   throw Interrupted();
                                 }
                               });
  };
  return s;
}

}  // namespace bart
