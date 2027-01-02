// The engine for browsers, compiled by Emscripten (scripts/build_wasm.sh): the functions of addon.cpp with the same arguments, for lib/api.js. They work on the
// calling thread and return { value } or { error, code }, as C++ exceptions mean nothing to JavaScript. lib/wasm.js turns that into promises.
#include "bart_extended_models.hpp"
#include "bart_option_names.hpp"
#include "bart_ordinal_call.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"
#include "check_call.hpp"

#include <emscripten/bind.h>
#include <emscripten/val.h>

#include <memory>
#include <optional>
#include <type_traits>

using emscripten::val;

namespace {

template <class T>
std::vector<T> numbers_of(const val& v) {
  return emscripten::convertJSArrayToNumberVector<T>(v);
}
// the responses of the rows of new data
template <class T>
std::vector<T> responses_of(const val& v, int rows) {
  std::vector<T> y = numbers_of<T>(v);
  if (static_cast<int>(y.size()) != rows) {
    throw std::invalid_argument("newY needs one value for every row of newData");
  }
  return y;
}

// A copy in JavaScript's memory: the engine's moves when it grows
template <class T>
val copy_of(const std::vector<T>& x, const char* type) {
  return val::global(type).new_(val(emscripten::typed_memory_view(x.size(), x.data())));
}
val array_of(const std::vector<double>& x) { return copy_of(x, "Float64Array"); }
val array_of(const std::vector<int>& x) { return copy_of(x, "Int32Array"); }
val array_of(const std::vector<std::string>& x) {
  val out = val::array();
  for (const std::string& s : x) {
    out.call<void>("push", s);
  }
  return out;
}

struct Data {
  bart::Table table;
  std::vector<std::vector<double>> numbers;
  std::vector<std::vector<std::int32_t>> codes;

  Data(const val& columns, int num_rows) {
    table.num_rows = num_rows;
    const int p = columns["length"].as<int>();
    for (int j = 0; j < p; j++) {
      const val column = columns[j];
      bart::Column to;
      to.name = column[0].as<std::string>();
      if (column["length"].as<int>() == 2) {
        numbers.push_back(numbers_of<double>(column[1]));
        to.numbers = numbers.back().data();
      } else {
        codes.push_back(numbers_of<std::int32_t>(column[1]));
        to.codes = codes.back().data();
        to.levels = emscripten::vecFromJSArray<std::string>(column[2]);
      }
      table.columns.push_back(std::move(to));
    }
  }
};

void set(const char* name, int& to, const val& v) {
  const double value = v.as<double>();
  if (!(value >= -2147483648.0 && value <= 2147483647.0) || value != static_cast<int>(value)) {
    throw std::invalid_argument(std::string(name) + " must be an integer of 32 bits");
  }
  to = static_cast<int>(value);
}
void set(const char*, double& to, const val& v) { to = v.as<double>(); }
void set(const char*, bool& to, const val& v) { to = v.as<bool>(); }

// Sets what is given; the rest keeps its default, which causal forests have others of
void set_options(bart::FitOptions& o, const val& given) {
  const auto has = [&](const char* name) { return given.hasOwnProperty(name); };
  for_each_simple_option(o, [&](const char* name, auto& to) {
    if (has(name)) {
      set(name, to, given[name]);
    }
  });
  if (o.factor_orders < 0) {
    throw std::invalid_argument("factor_orders must not be negative");
  }
  if (has("mh_prob_steps")) {
    o.step_weights = numbers_of<double>(given["mh_prob_steps"]);
  }
  if (has("keep_leaf_y_avg")) {  // not in bart_option_names.hpp
    set("keep_leaf_y_avg", o.keep_leaf_y_avg, given["keep_leaf_y_avg"]);
  }
  if (has("cov_prior_vec")) {
    o.column_weights = numbers_of<double>(given["cov_prior_vec"]);
  }
  if (has("s_sq_y")) {
    set_s_sq_y(o, given["s_sq_y"].as<std::string>());
  }
  if (has("response_transform")) {
    set_response_transform(o, given["response_transform"].as<std::string>());
  }
  if (has("quantile")) {
    set_quantile(o, given["quantile"].as<double>(), has("k"));
  }
  if (has("nonparametric_errors")) {
    set("nonparametric_errors", o.nonparametric_errors, given["nonparametric_errors"]);
  }
  if (has("error_prior")) {  // pairs of a name and a number
    const val parts = given["error_prior"];
    for (int i = 0; i < parts["length"].as<int>(); i++) {
      set_error_prior(o, parts[i][0].as<std::string>(), parts[i][1].as<double>());
    }
  }
  if (has("sig_sq_est")) {
    set_sig_sq_est(o, given["sig_sq_est"].as<double>());
  }
  if (has("seed")) {
    set("seed", o.seed, given["seed"]);
    o.has_seed = true;
  }
  if (has("interaction_constraints")) {
    const val groups = given["interaction_constraints"];
    const int n = groups["length"].as<int>();
    for (int g = 0; g < n; g++) {
      o.interaction_constraints.push_back(numbers_of<int>(groups[g]));
    }
  }
}

bart::FitOptions options_of(const val& given, bool classification) {
  bart::FitOptions o;
  o.classification = classification;
  set_options(o, given);
  return o;
}

val default_options() {
  bart::FitOptions o;
  val out = val::object();
  for_each_simple_option(o, [&](const char* name, const auto& value) { out.set(name, value); });
  out.set("mh_prob_steps", array_of(o.step_weights));
  out.set("keep_leaf_y_avg", o.keep_leaf_y_avg);  // not in bart_option_names.hpp
  out.set("s_sq_y", std::string("mse"));
  out.set("response_transform", std::string("none"));
  out.set("nonparametric_errors", o.nonparametric_errors);
  out.set("error_prior", val::null());
  for (const char* name : {"sig_sq_est", "seed", "cov_prior_vec", "interaction_constraints", "quantile"}) {
    out.set(name, val::null());
  }
  return out;
}

template <class F>
val guarded(F f) {
  val out = val::object();
  const auto fail = [&](const char* message, const char* code) {
    out.set("error", std::string(message));
    out.set("code", std::string(code));
  };
  try {
    out.set("value", f());
  } catch (const bart::Interrupted&) {
    fail("stopped", "INTERRUPTED");
  } catch (const std::invalid_argument& e) {
    fail(e.what(), "INVALID");
  } catch (const std::exception& e) {
    fail(e.what(), "FAILED");
  }
  return out;
}

bart::ShareDone report_to(const val& on_progress) {
  if (on_progress.isNull() || on_progress.isUndefined()) {
    return nullptr;
  }
  return [on_progress](double share) { return !on_progress(share).isFalse(); };  // lib/api.js catches what the user's function throws
}

val results_of(const bart::Results& r);
bart::Results results_from(const val& given);

bart::ConvergenceOptions convergence_options_of(int num_rows, const val& chosen, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                                                double geweke_z_threshold) {
  bart::ConvergenceOptions o;
  o.num_rows = num_rows;
  o.rows = numbers_of<int>(chosen);
  o.rhat_threshold = rhat_threshold;
  o.geweke_frac1 = geweke_frac1;
  o.geweke_frac2 = geweke_frac2;
  o.geweke_z_threshold = geweke_z_threshold;
  return o;
}

// A table or null (columns, rows): what the engine takes as a pointer
std::unique_ptr<Data> optional_data(const val& columns, int rows) {
  return columns.isNull() || columns.isUndefined() ? nullptr : std::make_unique<Data>(columns, rows);
}

val node_table_of(const bart::NodeTable& t) {
  val out = val::object();
  const auto put = [&](const char* name, const std::vector<double>& v) { out.set(name, array_of(v)); };
  put("tree", t.tree);
  put("node", t.node);
  put("depth", t.depth);
  put("is_leaf", t.is_leaf);
  put("left", t.left);
  put("split_feature", t.split_feature);
  put("split_value", t.split_value);
  put("missing_right", t.missing_right);
  put("leaf_value", t.leaf_value);
  put("num_records", t.num_records);
  put("y_avg", t.y_avg);
  put("posterior_mean", t.posterior_mean);
  put("posterior_variance", t.posterior_variance);
  return out;
}

// { tests, seed (null: none), num_permutations, num_trees }, which the checks of the assumptions about the noise share
template <class Options>
void set_check_options(Options& o, const val& given) {
  for (const std::int32_t code : numbers_of<std::int32_t>(given["tests"])) {
    o.tests.push_back(static_cast<bart::AssumptionTest>(code));
  }
  if (!given["seed"].isNull()) {
    o.has_seed = true;
    set("seed", o.seed, given["seed"]);
  }
  set("num_permutations", o.num_permutations, given["num_permutations"]);
  set("num_trees", o.num_trees, given["num_trees"]);
}

// (name, training table or null, rows, threads, onProgress, { new_data, new_rows, search_in, search_rows, and what check_call.hpp takes }): one of R's checks of fitted models
template <class M>
val check_of(const M& model, const std::string& name, const val& training, int rows, int threads, const val& on_progress, const val& given) {
  return guarded([&] {
    const auto table = [&](const char* data, const char* n) { return given.hasOwnProperty(data) ? optional_data(given[data], given[n].as<int>()) : nullptr; };
    const auto old_data = optional_data(training, rows), new_data = table("new_data", "new_rows"), search_in = table("search_in", "search_rows");
    bart::CheckOptions o;
    take_check_options(o, [&](const char* option, auto& to) {
      if (!given.hasOwnProperty(option)) {
        return;
      }
      using T = std::decay_t<decltype(to)>;
      if constexpr (std::is_same_v<T, std::vector<std::string>>) {
        to = emscripten::vecFromJSArray<std::string>(given[option]);
      } else if constexpr (std::is_same_v<T, std::vector<double>>) {
        to = numbers_of<double>(given[option]);
      } else if constexpr (std::is_same_v<T, std::vector<int>>) {
        to = numbers_of<int>(given[option]);
      } else {
        set(option, to, given[option]);
      }
    });
    o.new_data = new_data ? &new_data->table : nullptr;
    o.search_in = search_in ? &search_in->table : nullptr;
    return results_of(check_by_name(name, model, old_data ? &old_data->table : nullptr, o, threads, report_to(on_progress)));
  });
}

class Model {
 public:
  explicit Model(bart::BartModel model) : m_(std::move(model)) {}

  val check(const std::string& name, const val& training, int rows, int threads, const val& on_progress, const val& given) const {
    return check_of(m_, name, training, rows, threads, on_progress, given);
  }
  val info() const {
    val out = val::object();
    out.set("classification", m_.classification());
    out.set("num_trees", m_.num_trees());
    out.set("num_samples", m_.num_samples());
    out.set("labels", array_of(m_.labels()));
    out.set("features", array_of(m_.features()));
    val columns = val::array();
    for (const bart::TrainingColumn& c : m_.columns()) {
      val column = val::array();
      column.call<void>("push", c.name);
      column.call<void>("push", c.is_factor ? array_of(c.levels) : val::null());
      columns.call<void>("push", column);
    }
    out.set("columns", columns);
    return out;
  }
  // [label of the class whose probability is predicted, the other]; { value } or { error }
  val set_labels(const val& labels) {
    return guarded([&] {
      m_.set_labels(emscripten::vecFromJSArray<std::string>(labels));
      return val::undefined();
    });
  }
  // version: 0, that which holds all of the model, 2 or 1 (the layout of 2.2) without labels, or 3 with them; { value } or { error }
  val serialize(int version) const {
    return guarded([&] { return copy_of(m_.serialize(version), "Uint8Array"); });
  }
  val sigsqs() const { return array_of(m_.sigsqs()); }
  // the splits on each feature by sample or, with count_trees, the trees that split on it; and their shares over all samples
  val inclusion_counts(bool count_trees) const {
    std::vector<int> out(m_.features().size() * m_.num_samples());
    m_.inclusion_counts(count_trees, out.data());
    return array_of(out);
  }
  val inclusion_shares(bool count_trees) const { return array_of(m_.inclusion_shares(count_trees)); }
  // the sparse prior's; empty if the model has none
  val split_probabilities() const { return array_of(m_.split_probabilities()); }
  val split_concentrations() const { return array_of(m_.split_concentrations()); }
  // R's warning about features that the training data did not have; "": none
  val new_data_warning(const val& table, int rows) const {
    return guarded([&] { return val(m_.new_data_warning(Data(table, rows).table)); });
  }
  val interaction_counts() const {
    std::vector<int> out(m_.features().size() * m_.features().size());
    m_.interaction_counts(out.data());
    return array_of(out);
  }
  // R's summary() text for this engine's version; labels: [] or the names of the levels coded 1 and 0; { value } or { error }
  val summary(const val& labels, double prob_rule) const {
    return guarded([&] { return val(m_.summary(BART_VERSION, emscripten::vecFromJSArray<std::string>(labels), prob_rule)); });
  }
  int num_rows() const { return m_.num_rows(); }
  val convergence() const {
    const bart::Convergence c = m_.convergence();
    return array_of(std::vector<double>{c.rhat, c.ess_bulk, c.ess_tail});
  }
  val predict(const val& table, int rows, int threads, const std::string& summarize_posterior_via) const {
    return fill(table, rows, rows, [&](const bart::Table& t, double* to) { m_.predict(t, threads, to, bart::summarize_posterior_via_of(summarize_posterior_via)); });
  }
  val posterior(const val& table, int rows, int threads) const {
    return fill(table, rows, static_cast<std::size_t>(rows) * m_.num_samples(), [&](const bart::Table& t, double* to) { m_.posterior(t, threads, to); });
  }
  val credible_intervals(const val& table, int rows, int threads, double conf_level) const {
    return fill(table, rows, 2 * static_cast<std::size_t>(rows), [&](const bart::Table& t, double* to) { m_.credible_intervals(t, conf_level, threads, to); });
  }
  val prediction_intervals(const val& table, int rows, int threads, double conf_level, int draws) const {
    return fill(table, rows, 2 * static_cast<std::size_t>(rows),
                [&](const bart::Table& t, double* to) { m_.prediction_intervals(t, conf_level, draws, threads, to); });
  }
  val tree_illustration(int sample) const {
    return guarded([&] { return copy_of(bart::plot::tree_illustration(m_, sample), "Uint8Array"); });
  }
  val tree_illustrations_message() const { return val(bart::plot::tree_illustrations_message(m_)); }
  val tree_shapes() const {
    std::vector<int> depths(static_cast<std::size_t>(m_.num_samples()) * m_.num_trees()), num_nodes(depths.size());
    m_.tree_shapes(depths.data(), num_nodes.data());
    val out = val::array();
    out.call<void>("push", array_of(depths));
    out.call<void>("push", array_of(num_nodes));
    return out;
  }
  val record() const {
    const std::size_t size = m_.num_iterations() == 0 ? 0 : static_cast<std::size_t>(m_.num_iterations() + 1) * m_.num_chains();
    std::vector<double> sigsqs(m_.classification() ? 0 : size), acceptance(size);
    if (!sigsqs.empty()) {
      m_.sigsq_record(sigsqs.data());
    }
    if (!acceptance.empty()) {
      m_.acceptance_record(acceptance.data());
    }
    val out = val::object();
    out.set("num_iterations", m_.num_iterations());
    out.set("num_chains", m_.num_chains());
    out.set("num_burn_in", m_.num_burn_in());
    out.set("thin", m_.thin());
    out.set("sigsqs", array_of(sigsqs));
    out.set("acceptance", array_of(acceptance));
    return out;
  }
  const bart::BartModel& model() const { return m_; }
  val summary_values(double prob_rule) const {
    return guarded([&] { return results_of(m_.summary_values(prob_rule)); });
  }
  // the held-out errors of R's summary() with new_data and new_y; { value } or { error }
  val held_out_errors(const val& table, int rows, const val& y, int threads, double prob_rule) const {
    return guarded([&] { return results_of(m_.held_out_errors(Data(table, rows).table, responses_of<double>(y, rows).data(), prob_rule, threads)); });
  }
  // the checks of the assumptions about the noise, with the arguments of the addon's
  val check_homoskedasticity(const val& table, int rows, int threads, const val& on_progress, const val& given) const {
    return guarded([&] {
      bart::HomoskedasticityOptions o;
      set_check_options(o, given);
      set("num_folds", o.num_folds, given["num_folds"]);
      return results_of(m_.check_homoskedasticity(Data(table, rows).table, o, threads, report_to(on_progress)));
    });
  }
  val check_independence(int threads, const val& on_progress, const val& given) const {
    return guarded([&] {
      bart::IndependenceOptions o;
      set_check_options(o, given);
      o.order = numbers_of<double>(given["order"]);
      o.group = numbers_of<std::int32_t>(given["group"]);
      o.coordinates = numbers_of<double>(given["coordinates"]);
      set("num_coordinates", o.num_coordinates, given["num_coordinates"]);
      set("max_lag", o.max_lag, given["max_lag"]);
      set("k_neighbors", o.k_neighbors, given["k_neighbors"]);
      set("bart_permutations", o.bart_permutations, given["bart_permutations"]);
      return results_of(m_.check_independence(o, threads, report_to(on_progress)));
    });
  }
  val check_error_normality() const {
    return guarded([&] { return results_of(m_.check_error_normality()); });
  }
  val partial_dependence(const val& table, int rows, int threads, int feature, const val& at) const {
    const std::vector<double> values = numbers_of<double>(at);
    return fill(table, rows, values.size() * m_.num_samples(),
                [&](const bart::Table& t, double* to) { m_.partial_dependence(t, feature, values, threads, to); });
  }
  // R's bart_machine_convergence_diagnostics(): the training table or null, its rows, num_rows, the rows to check (from 1) and the thresholds
  val convergence_diagnostics(const val& table, int rows, int num_rows, const val& chosen, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                              double geweke_z_threshold, int threads) const {
    return guarded([&] {
      const auto data = optional_data(table, rows);
      const auto o = convergence_options_of(num_rows, chosen, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
      return results_of(m_.convergence_diagnostics(data ? &data->table : nullptr, o, threads));
    });
  }
  // the leaf of every row in every tree: rows x num_samples x num_trees
  val leaves(const val& table, int rows) const {
    return guarded([&] {
      const Data data(table, rows);
      std::vector<int> out(static_cast<std::size_t>(rows) * m_.num_samples() * m_.num_trees());
      m_.leaves(data.table, out.data());
      return array_of(out);
    });
  }
  // R's node_prediction_training_data_indices(): new rows x num_samples x num_trees x training rows (new table null: the training data)
  val same_leaf(const val& training, int training_rows, const val& table, int rows) const {
    return guarded([&] {
      const Data train(training, training_rows);
      const auto other = optional_data(table, rows);
      std::vector<unsigned char> out(static_cast<std::size_t>(other ? rows : training_rows) * m_.num_samples() * m_.num_trees() * training_rows);
      m_.same_leaf(train.table, other ? &other->table : nullptr, out.data());
      return copy_of(out, "Uint8Array");
    });
  }
  // R's get_projection_weights(): new rows x training rows; with the training response (else null), those of regression_kludge = TRUE
  val projection_weights(const val& training, int training_rows, const val& table, int rows, int threads, const val& response) const {
    return guarded([&] {
      const Data train(training, training_rows);
      const auto other = optional_data(table, rows);
      std::vector<double> out(static_cast<std::size_t>(other ? rows : training_rows) * training_rows);
      const bart::Table* at = other ? &other->table : nullptr;
      if (response.isNull() || response.isUndefined()) {
        m_.projection_weights(train.table, at, threads, out.data());
        return array_of(out);
      }
      const std::vector<double> y = numbers_of<double>(response);
      if (y.size() != static_cast<std::size_t>(training_rows)) {
        throw std::invalid_argument("the response must have an element per row of the training data");
      }
      m_.scaled_projection_weights(train.table, y.data(), at, threads, out.data());
      return array_of(out);
    });
  }
  // R's extract_raw_node_data() of a sample (from 0): the columns of bart::NodeTable by name; the training table may be null
  val node_table(const val& training, int training_rows, int sample) const {
    return guarded([&] {
      const auto train = optional_data(training, training_rows);
      return node_table_of(m_.node_table(train ? &train->table : nullptr, sample));
    });
  }

 private:
  template <class F>
  static val fill(const val& table, int rows, std::size_t size, F f) {
    return guarded([&] {
      const Data data(table, rows);
      std::vector<double> out(size);
      f(data.table, out.data());
      return array_of(out);
    });
  }
  bart::BartModel m_;
};

struct Problem {
  std::vector<double> y;
  Data data;
  bart::FitOptions options;
  Problem(const val& table, const val& response, bool classification, const val& given)
      : y(numbers_of<double>(response)), data(table, static_cast<int>(y.size())), options(options_of(given, classification)) {}
};

val fit(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    return val(std::make_shared<Model>(bart::BartModel::fit(p.data.table, p.y.data(), p.options, threads, report_to(on_progress))));
  });
}

// num_models more models with the same options (R's bartMachineArr: the fit and these), bit for bit: { value: an array of Model } or { error }
val replicates(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, int num_models) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    std::vector<bart::BartModel> models = bart::BartModel::replicates(p.data.table, p.y.data(), p.options, num_models, threads, report_to(on_progress));
    val out = val::array();
    for (bart::BartModel& m : models) {
      out.call<void>("push", val(std::make_shared<Model>(std::move(m))));
    }
    return out;
  });
}

val deserialize(const val& given) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = numbers_of<unsigned char>(given);
    return val(std::make_shared<Model>(bart::BartModel::deserialize(bytes.data(), bytes.size())));
  });
}

// ---- The models built on the existing fits (bart_wrapper_models.hpp). Results as an array of [name, Int32Array of dimensions, Float64Array].

val results_of(const bart::Results& r) {
  val out = val::array();
  for (const bart::NamedArray& a : r) {
    val entry = val::array();
    entry.call<void>("push", a.name);
    entry.call<void>("push", array_of(std::vector<int>(a.dim.begin(), a.dim.end())));
    entry.call<void>("push", a.texts.empty() ? array_of(a.values) : val::array(a.texts));
    out.call<void>("push", entry);
  }
  return out;
}

template <class O>
O wrapper_options_of(const val& given, const val& wrapper) {
  O o;
  static_cast<bart::FitOptions&>(o) = options_of(given, false);
  const auto take = [&](const char* name, auto& to) {
    if (!wrapper.hasOwnProperty(name)) {
      return;
    }
    using T = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<T, std::vector<double>>) {
      to = numbers_of<double>(wrapper[name]);
    } else if constexpr (std::is_same_v<T, std::string>) {
      to = wrapper[name].as<std::string>();
    } else {
      set(name, to, wrapper[name]);
    }
  };
  take("added_weights", o.added_weights);
  take("conf_level", o.conf_level);
  if constexpr (std::is_same_v<O, bart::CausalFitOptions>) {
    take("binary", o.binary);
    int propensity = static_cast<int>(o.propensity);
    take("propensity", propensity);
    o.propensity = static_cast<bart::Propensity>(propensity);
    take("propensity_scores", o.propensity_scores);
    take("overlap_chisq", o.overlap_chisq);
    take("overlap_cut", o.overlap_cut);
    take("exclude_flagged", o.exclude_flagged);
    take("event_level", o.event_level);
    take("sparse_covariates_only", o.sparse_covariates_only);
  }
  if constexpr (std::is_same_v<O, bart::EventFitOptions>) {
    take("num_time_points", o.num_time_points);
  }
  if constexpr (std::is_same_v<O, bart::HurdleFitOptions>) {
    take("log_transform", o.log_transform);
  }
  if constexpr (std::is_same_v<O, bart::CountFitOptions>) {
    take("negative_binomial", o.negative_binomial);
    take("exposure", o.exposure);
    take("prior_sd", o.prior_sd);
    take("dispersion_prior_a", o.dispersion_prior_a);
    take("dispersion_prior_b", o.dispersion_prior_b);
  }
  return o;
}

val default_wrapper_options() {
  const bart::CausalFitOptions c;
  const bart::EventFitOptions e;
  const bart::HurdleFitOptions h;
  val out = val::object();
  out.set("conf_level", c.conf_level);
  out.set("added_weights", val::null());
  out.set("binary", c.binary);
  out.set("propensity", static_cast<int>(c.propensity));
  out.set("propensity_scores", val::null());
  out.set("overlap_chisq", c.overlap_chisq);
  out.set("overlap_cut", c.overlap_cut);
  out.set("exclude_flagged", c.exclude_flagged);
  out.set("event_level", c.event_level);
  out.set("sparse_covariates_only", c.sparse_covariates_only);
  out.set("num_time_points", e.num_time_points);
  out.set("log_transform", h.log_transform);
  const bart::CountFitOptions n;
  out.set("negative_binomial", n.negative_binomial);
  out.set("exposure", val::null());
  out.set("prior_sd", n.prior_sd);
  out.set("dispersion_prior_a", n.dispersion_prior_a);
  out.set("dispersion_prior_b", n.dispersion_prior_b);
  return out;
}

struct Histories {
  std::vector<std::int32_t> offsets;
  std::vector<double> times, end_time;
  bart::EventHistories view;
  Histories(const val& o, const val& t, const val& e, int num_rows)
      : offsets(numbers_of<std::int32_t>(o)), times(numbers_of<double>(t)), end_time(numbers_of<double>(e)) {
    if (offsets.size() != static_cast<std::size_t>(num_rows) + 1 || end_time.size() != static_cast<std::size_t>(num_rows) ||
        offsets.back() != static_cast<std::int32_t>(times.size())) {
      throw std::invalid_argument("the histories must have one subject per row of the data");
    }
    view.offsets = offsets.data();
    view.event_times = times.data();
    view.end_time = end_time.data();
  }
};

class Wrapper {
 public:
  explicit Wrapper(bart::WrapperModel model) : m_(std::move(model)) {}

  val check(const std::string& name, const val& training, int rows, int threads, const val& on_progress, const val& given) const {
    return check_of(m_, name, training, rows, threads, on_progress, given);
  }
  val info() const {
    val out = val::object();
    out.set("kind", m_.kind());
    out.set("kind_name", bart::kind_name(m_.kind()));
    out.set("features", array_of(m_.features()));
    out.set("use_missing_data", m_.use_missing_data());
    out.set("event_level", m_.event_level());
    const std::vector<std::string> roles = m_.roles();
    out.set("roles", array_of(roles));
    std::vector<int> trees;
    for (const std::string& role : roles) {
      trees.push_back(m_.num_trees(role));
    }
    out.set("num_trees", array_of(trees));
    out.set("num_samples", m_.num_samples());
    val columns = val::array();
    for (const bart::TrainingColumn& c : m_.columns()) {
      val column = val::array();
      column.call<void>("push", c.name);
      column.call<void>("push", c.is_factor ? array_of(c.levels) : val::null());
      columns.call<void>("push", column);
    }
    out.set("columns", columns);
    return out;
  }
  val serialize() const { return copy_of(m_.serialize(), "Uint8Array"); }
  val summary() const { return results_of(m_.summary()); }
  // R's print() of the model: { value } or { error }
  val summary_text() const {
    return guarded([&] { return val(m_.summary_text()); });
  }
  val fit_warning() const {
    return guarded([&] { return val(m_.fit_warning()); });
  }
  val fit_results() const { return results_of(m_.fit_results()); }
  val new_data_warning(const val& table, int rows) const {
    return guarded([&] { return val(m_.new_data_warning(Data(table, rows).table)); });
  }
  val causal_effects(const val& table, int rows, int threads, const val& scores, double conf_level) const {
    return guarded([&] {
      const Data data(table, rows);
      std::vector<double> given;
      const bool has = !scores.isNull() && !scores.isUndefined();
      if (has) {
        given = numbers_of<double>(scores);
        if (given.size() != static_cast<std::size_t>(rows)) {
          throw std::invalid_argument("there must be one propensity score per row");
        }
      }
      return results_of(m_.causal_effects(data.table, has ? given.data() : nullptr, conf_level, threads));
    });
  }
  val event_curves(const val& table, int rows, int threads, double horizon, double conf_level) const {
    return guarded([&] {
      const Data data(table, rows);
      return results_of(m_.event_curves(data.table, horizon, conf_level, threads));
    });
  }
  val hazard_ratio(const val& table_1, int rows_1, const val& table_0, int rows_0, int threads, int event, double conf_level) const {
    return guarded([&] {
      const Data one(table_1, rows_1), zero(table_0, rows_0);
      return results_of(m_.hazard_ratio(one.table, zero.table, event, conf_level, threads));
    });
  }
  val recurrent(const val& table, int rows, int threads, const val& offsets, const val& times, const val& end_time, double conf_level) const {
    return guarded([&] {
      const Data data(table, rows);
      const Histories h(offsets, times, end_time, rows);
      return results_of(m_.recurrent(data.table, h.view, conf_level, threads));
    });
  }
  val hurdle(const val& table, int rows, int threads, double conf_level, const val& seed, bool keep_draws) const {
    return guarded([&] {
      const Data data(table, rows);
      std::int32_t s = 0;
      const bool has = !seed.isNull() && !seed.isUndefined();
      if (has) {
        set("seed", s, seed);
      }
      return results_of(m_.hurdle(data.table, conf_level, has ? &s : nullptr, keep_draws, threads));
    });
  }
  val count(const val& table, int rows, int threads, const val& exposure, double conf_level, bool keep_draws) const {
    return guarded([&] {
      const Data data(table, rows);
      std::vector<double> given;
      const bool has = !exposure.isNull() && !exposure.isUndefined();
      if (has) {
        given = numbers_of<double>(exposure);
        if (given.size() != static_cast<std::size_t>(rows)) {
          throw std::invalid_argument("there must be one exposure per row");
        }
      }
      return results_of(m_.count(data.table, has ? given.data() : nullptr, conf_level, keep_draws, threads));
    });
  }

 private:
  bart::WrapperModel m_;
};

val fit_causal(const val& table, int rows, const val& treatment, const val& y, const val& given, const val& wrapper, int threads, const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<double> z = numbers_of<double>(treatment), response = numbers_of<double>(y);
    if (z.size() != static_cast<std::size_t>(rows) || response.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("treatment and y must have an element per row of the data");
    }
    const auto o = wrapper_options_of<bart::CausalFitOptions>(given, wrapper);
    return val(std::make_shared<Wrapper>(bart::WrapperModel::fit_causal(data.table, z.data(), response.data(), o, threads, report_to(on_progress))));
  });
}

val fit_events(const val& table, int rows, const val& time, const val& event, const val& given, const val& wrapper, int threads, const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<double> t = numbers_of<double>(time);
    const std::vector<std::int32_t> e = numbers_of<std::int32_t>(event);
    if (t.size() != static_cast<std::size_t>(rows) || e.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("time and event must have an element per row of the data");
    }
    const auto o = wrapper_options_of<bart::EventFitOptions>(given, wrapper);
    return val(std::make_shared<Wrapper>(bart::WrapperModel::fit_events(data.table, t.data(), e.data(), o, threads, report_to(on_progress))));
  });
}

val fit_recurrent(const val& table, int rows, const val& offsets, const val& times, const val& end_time, const val& given, const val& wrapper, int threads,
                  const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const Histories h(offsets, times, end_time, rows);
    const auto o = wrapper_options_of<bart::EventFitOptions>(given, wrapper);
    return val(std::make_shared<Wrapper>(bart::WrapperModel::fit_recurrent(data.table, h.view, o, threads, report_to(on_progress))));
  });
}

val fit_hurdle(const val& table, int rows, const val& y, const val& given, const val& wrapper, int threads, const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<double> response = numbers_of<double>(y);
    if (response.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
    const auto o = wrapper_options_of<bart::HurdleFitOptions>(given, wrapper);
    return val(std::make_shared<Wrapper>(bart::WrapperModel::fit_hurdle(data.table, response.data(), o, threads, report_to(on_progress))));
  });
}

val fit_count(const val& table, int rows, const val& y, const val& given, const val& wrapper, int threads, const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<double> response = numbers_of<double>(y);
    if (response.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
    const auto o = wrapper_options_of<bart::CountFitOptions>(given, wrapper);
    return val(std::make_shared<Wrapper>(bart::WrapperModel::fit_count(data.table, response.data(), o, threads, report_to(on_progress))));
  });
}

val deserialize_wrapper(const val& given) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = numbers_of<unsigned char>(given);
    return val(std::make_shared<Wrapper>(bart::WrapperModel::deserialize(bytes.data(), bytes.size())));
  });
}

val kind_of(const val& given) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = numbers_of<unsigned char>(given);
    return val(bart::model_kind_of(bytes.data(), bytes.size()));
  });
}

// ---- Multiclass classification (bart::Multiclass)

bart::MulticlassFitOptions multiclass_options_of(const val& given, const val& m) {
  bart::MulticlassFitOptions o;
  static_cast<bart::FitOptions&>(o) = options_of(given, false);
  const auto has = [&](const char* name) { return m.hasOwnProperty(name); };
  if (has("method")) {
    int method = 0;
    set("method", method, m["method"]);
    o.method = static_cast<bart::MulticlassType>(method);
  }
  if (has("class_order")) o.class_order = numbers_of<int>(m["class_order"]);
  if (has("reference_class")) set("reference_class", o.reference_class, m["reference_class"]);
  if (has("gamma_variance")) set("gamma_variance", o.gamma_variance, m["gamma_variance"]);
  if (has("phi_df")) set("phi_df", o.phi_df, m["phi_df"]);
  if (has("phi_scale")) set("phi_scale", o.phi_scale, m["phi_scale"]);
  if (has("num_mc")) set("num_mc", o.num_mc, m["num_mc"]);
  return o;
}

class MulticlassModel {
 public:
  explicit MulticlassModel(bart::Multiclass model) : m_(std::move(model)) {}
  val check(const std::string& name, const val& training, int rows, int threads, const val& on_progress, const val& given) const {
    return check_of(m_, name, training, rows, threads, on_progress, given);
  }
  val info() const {
    val out = val::object();
    out.set("kind", m_.kind());
    out.set("kind_name", bart::kind_name(m_.kind()));
    out.set("method", static_cast<int>(m_.method()));
    out.set("class_labels", array_of(m_.class_labels()));
    out.set("num_classes", m_.num_classes());
    out.set("num_samples", m_.num_samples());
    out.set("num_trees", m_.num_trees());
    out.set("features", array_of(m_.features()));
    out.set("class_order", array_of(m_.class_order()));
    out.set("reference_class", m_.reference_class());
    val columns = val::array();
    for (const bart::TrainingColumn& c : m_.columns()) {
      val column = val::array();
      column.call<void>("push", c.name);
      column.call<void>("push", c.is_factor ? array_of(c.levels) : val::null());
      columns.call<void>("push", column);
    }
    out.set("columns", columns);
    return out;
  }
  val serialize() const { return copy_of(m_.serialize(), "Uint8Array"); }
  val fit_results() const { return results_of(m_.fit_results()); }
  val covariances() const { return array_of(m_.covariances()); }
  // R's summary() text for this engine's version: { value } or { error }
  val summary() const {
    return guarded([&] { return val(m_.summary(BART_VERSION)); });
  }
  val summary_values() const { return results_of(m_.summary_values()); }
  val held_out_errors(const val& table, int rows, const val& y, int threads) const {
    return guarded([&] { return results_of(m_.held_out_errors(Data(table, rows).table, responses_of<std::int32_t>(y, rows).data(), threads)); });
  }
  val new_data_warning(const val& table, int rows) const {
    return guarded([&] { return val(m_.new_data_warning(Data(table, rows).table)); });
  }
  // As the Model's, with the class of every quantity; and R's print() of them
  val convergence_diagnostics(const val& table, int rows, int num_rows, const val& chosen, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                              double geweke_z_threshold, int threads) const {
    return guarded([&] {
      const auto data = optional_data(table, rows);
      const auto o = convergence_options_of(num_rows, chosen, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
      return results_of(m_.convergence_diagnostics(data ? &data->table : nullptr, o, threads));
    });
  }
  val convergence_text(const val& results, int max_rows_shown) const {
    return guarded([&] { return val(m_.convergence_text(results_from(results), max_rows_shown)); });
  }
  val probabilities(const val& table, int rows, int threads, bool with_draws) const {
    return guarded([&] {
      const Data data(table, rows);
      std::vector<double> mean(static_cast<std::size_t>(rows) * m_.num_classes()), draws(with_draws ? mean.size() * m_.num_samples() : 0);
      m_.probabilities(data.table, threads, mean.data(), with_draws ? draws.data() : nullptr);
      val out = val::array();
      out.call<void>("push", array_of(mean));
      out.call<void>("push", with_draws ? array_of(draws) : val::null());
      return out;
    });
  }
  val credible_intervals(const val& table, int rows, int threads, double conf_level) const {
    return guarded([&] {
      const Data data(table, rows);
      std::vector<double> out(static_cast<std::size_t>(rows) * 2 * m_.num_classes());
      m_.credible_intervals(data.table, conf_level, threads, out.data());
      return array_of(out);
    });
  }
  // values x S x K
  val partial_dependence(const val& table, int rows, int threads, int feature, const val& at) const {
    return guarded([&] {
      const Data data(table, rows);
      const std::vector<double> values = numbers_of<double>(at);
      std::vector<double> out(values.size() * m_.num_samples() * m_.num_classes());
      m_.partial_dependence(data.table, feature, values, threads, out.data());
      return array_of(out);
    });
  }
  val inclusion(bool count_trees) const {
    return guarded([&] { return results_of(m_.inclusion(count_trees)); });
  }

 private:
  bart::Multiclass m_;
};

val fit_multiclass(const val& table, int rows, const val& y, const val& labels, const val& given, const val& multiclass, int threads,
                   const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<std::int32_t> codes = numbers_of<std::int32_t>(y);
    if (codes.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
    const auto o = multiclass_options_of(given, multiclass);
    return val(std::make_shared<MulticlassModel>(
        bart::Multiclass::fit(data.table, codes.data(), emscripten::vecFromJSArray<std::string>(labels), o, threads, report_to(on_progress))));
  });
}

// permutation_test() for several classes
val multiclass_permutation_test(const val& table, int rows, const val& y, const val& labels, const val& given, const val& multiclass, int threads,
                                const val& on_progress, const val& columns, int num_permutations) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<std::int32_t> codes = numbers_of<std::int32_t>(y);
    if (codes.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
    const bart::PermutationTest t =
        bart::multiclass_permutation_test(data.table, codes.data(), emscripten::vecFromJSArray<std::string>(labels), multiclass_options_of(given, multiclass),
                                          numbers_of<int>(columns), num_permutations, threads, report_to(on_progress));
    val out = val::object();
    out.set("fit", t.fit);
    out.set("permuted_fits", array_of(t.permuted_fits));
    out.set("p_value", t.p_value);
    return out;
  });
}

val deserialize_multiclass(const val& given) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = numbers_of<unsigned char>(given);
    return val(std::make_shared<MulticlassModel>(bart::Multiclass::deserialize(bytes.data(), bytes.size())));
  });
}

val multiclass_errors(const val& y, const val& prob, int num_classes) {
  return guarded([&] {
    const std::vector<std::int32_t> codes = numbers_of<std::int32_t>(y);
    const std::vector<double> p = numbers_of<double>(prob);
    if (p.size() != codes.size() * static_cast<std::size_t>(num_classes)) {
      throw std::invalid_argument("the probabilities must have a row per element of y and a column per class");
    }
    return results_of(bart::Multiclass::errors(codes.data(), p.data(), static_cast<int>(codes.size()), num_classes));
  });
}

// ---- Models whose sampler does more than the trees, and Bayesian causal forests (bart_extended_models.hpp)

bart::ExtendedFitOptions extended_options_of(const val& given, const val& extended, bool classification) {
  bart::ExtendedFitOptions o;
  o.classification = classification;
  set_options(o, given);
  const auto has = [&](const char* name) { return extended.hasOwnProperty(name); };
  if (has("linear_covariates")) o.linear_covariates = emscripten::vecFromJSArray<std::string>(extended["linear_covariates"]);
  if (has("random_intercepts")) o.random_intercepts = extended["random_intercepts"].as<std::string>();
  if (has("y_upper")) o.y_upper = numbers_of<double>(extended["y_upper"]);
  if (has("heteroskedastic")) set("heteroskedastic", o.heteroskedastic, extended["heteroskedastic"]);
  if (has("num_variance_trees")) set("num_variance_trees", o.num_variance_trees, extended["num_variance_trees"]);
  if (has("variance_prior_sd")) set("variance_prior_sd", o.variance_prior_sd, extended["variance_prior_sd"]);
  if (has("ordinal_link")) set("ordinal_link", o.ordinal_link, extended["ordinal_link"]);
  if (has("labels")) o.labels = emscripten::vecFromJSArray<std::string>(extended["labels"]);
  if (has("prob_rule")) set("prob_rule", o.prob_rule, extended["prob_rule"]);
  return o;
}

bart::BcfFitOptions bcf_options_of(const val& given, const val& bcf) {
  bart::BcfFitOptions o;
  set_options(o, given);
  const auto has = [&](const char* name) { return bcf.hasOwnProperty(name); };
  if (has("num_effect_trees")) set("num_effect_trees", o.num_effect_trees, bcf["num_effect_trees"]);
  if (has("effect_alpha")) set("effect_alpha", o.effect_alpha, bcf["effect_alpha"]);
  if (has("effect_beta")) set("effect_beta", o.effect_beta, bcf["effect_beta"]);
  if (has("effect_k")) set("effect_k", o.effect_k, bcf["effect_k"]);
  if (has("propensity_scores")) o.propensity_scores = numbers_of<double>(bcf["propensity_scores"]);
  if (has("overlap_chisq")) set("overlap_chisq", o.overlap_chisq, bcf["overlap_chisq"]);
  if (has("overlap_cut")) set("overlap_cut", o.overlap_cut, bcf["overlap_cut"]);
  if (has("exclude_flagged")) set("exclude_flagged", o.exclude_flagged, bcf["exclude_flagged"]);
  if (has("conf_level")) set("conf_level", o.conf_level, bcf["conf_level"]);
  if (has("impute")) set("impute", o.impute, bcf["impute"]);
  return o;
}

class Extended {
 public:
  explicit Extended(bart::ExtendedModel model) : m_(std::move(model)) {}
  val check(const std::string& name, const val& training, int rows, int threads, const val& on_progress, const val& given) const {
    return check_of(m_, name, training, rows, threads, on_progress, given);
  }
  val info() const {
    val out = val::object();
    out.set("kind_name", bart::kind_name(m_.kind()));
    out.set("classification", m_.classification());
    out.set("ordinal", m_.ordinal());
    out.set("censored", m_.censored());
    out.set("heteroskedastic", m_.heteroskedastic());
    out.set("log_response", m_.log_response());
    out.set("quantile", m_.quantile());
    out.set("nonparametric_errors", m_.nonparametric_errors());
    out.set("num_samples", m_.num_samples());
    out.set("labels", array_of(m_.labels()));
    out.set("linear_covariates", array_of(m_.linear_covariates()));
    out.set("random_intercepts", m_.random_intercepts());
    out.set("groups", array_of(m_.groups()));
    return out;
  }
  val serialize() const { return copy_of(m_.serialize(), "Uint8Array"); }
  std::shared_ptr<Model> trees() const { return std::make_shared<Model>(m_.trees()); }
  val predict(const val& table, int rows, int threads, double conf_level, bool keep_draws, const std::string& summarize_posterior_via) const {
    return guarded([&] {
      return results_of(m_.predict(Data(table, rows).table, conf_level, keep_draws, threads, bart::summarize_posterior_via_of(summarize_posterior_via)));
    });
  }
  val aft_survival(const val& table, int rows, int threads, const val& times, bool log_scale, double horizon, double conf_level, bool keep_draws) const {
    return guarded([&] {
      return results_of(m_.aft_survival(Data(table, rows).table, numbers_of<double>(times), log_scale, horizon, conf_level, keep_draws, threads));
    });
  }
  // As the Model's, with f(x) of the whole model; convergence_text prints them
  val convergence_diagnostics(const val& table, int rows, int num_rows, const val& chosen, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                              double geweke_z_threshold, int threads) const {
    return guarded([&] {
      const auto data = optional_data(table, rows);
      const auto o = convergence_options_of(num_rows, chosen, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
      return results_of(m_.convergence_diagnostics(data ? &data->table : nullptr, o, threads));
    });
  }
  val partial_dependence(const val& table, int rows, int threads, int feature, const val& values) const {
    return guarded([&] { return results_of(m_.partial_dependence(Data(table, rows).table, feature, numbers_of<double>(values), threads)); });
  }
  val linear_part() const {
    return guarded([&] { return results_of(m_.linear_part()); });
  }
  val error_density(int threads, const val& grid, double conf_level) const {
    return guarded([&] { return results_of(m_.error_density(numbers_of<double>(grid), conf_level, threads)); });
  }
  val cutpoints() const {
    return guarded([&] { return results_of(m_.cutpoints()); });
  }
  val fit_results() const { return results_of(m_.fit_results()); }
  val summary() const {
    return guarded([&] { return val(m_.summary(BART_VERSION)); });
  }
  val summary_values() const { return results_of(m_.summary_values()); }
  val held_out_errors(const val& table, int rows, const val& y, int threads) const {
    return guarded([&] { return results_of(m_.held_out_errors(Data(table, rows).table, responses_of<double>(y, rows).data(), threads)); });
  }
  val new_data_warning(const val& table, int rows) const {
    return guarded([&] { return val(m_.new_data_warning(Data(table, rows).table)); });
  }

 private:
  bart::ExtendedModel m_;
};

class Bcf {
 public:
  explicit Bcf(bart::BcfModel model) : m_(std::move(model)) {}
  val check(const std::string& name, const val& training, int rows, int threads, const val& on_progress, const val& given) const {
    return check_of(m_, name, training, rows, threads, on_progress, given);
  }
  val info() const {
    val out = val::object();
    out.set("num_samples", m_.num_samples());
    out.set("num_trees", m_.num_trees());
    out.set("num_effect_trees", m_.num_effect_trees());
    out.set("estimated_propensity", m_.estimated_propensity());
    val columns = val::array();
    for (const bart::TrainingColumn& c : m_.columns()) {
      val column = val::array();
      column.call<void>("push", c.name);
      column.call<void>("push", c.is_factor ? array_of(c.levels) : val::null());
      columns.call<void>("push", column);
    }
    out.set("columns", columns);
    return out;
  }
  val serialize() const { return copy_of(m_.serialize(), "Uint8Array"); }
  val summary() const { return results_of(m_.summary()); }
  val fit_results() const { return results_of(m_.fit_results()); }
  val effects(const val& table, int rows, int threads, const val& scores, double conf_level) const {
    return guarded([&] {
      const bool has = !scores.isNull() && !scores.isUndefined();
      const std::vector<double> given = has ? numbers_of<double>(scores) : std::vector<double>();
      if (has && given.size() != static_cast<std::size_t>(rows)) {
        throw std::invalid_argument("there must be one propensity score per row");
      }
      return results_of(m_.effects(Data(table, rows).table, has ? given.data() : nullptr, conf_level, threads));
    });
  }
  val summary_text() const {
    return guarded([&] { return val(m_.summary_text()); });
  }
  val fit_warning() const {
    return guarded([&] { return val(m_.fit_warning()); });
  }
  val new_data_warning(const val& table, int rows) const {
    return guarded([&] { return val(m_.new_data_warning(Data(table, rows).table)); });
  }

 private:
  bart::BcfModel m_;
};

val fit_extended(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& extended) {
  return guarded([&] {
    const std::vector<double> response = numbers_of<double>(y);
    const Data data(table, static_cast<int>(response.size()));
    const auto o = extended_options_of(given, extended, classification);
    return val(std::make_shared<Extended>(bart::ExtendedModel::fit(data.table, response.data(), o, threads, report_to(on_progress))));
  });
}

val fit_ordinal(const val& table, int rows, const val& y, const val& given, const val& extended, int threads, const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<std::int32_t> level = numbers_of<std::int32_t>(y);
    if (level.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
    const auto o = extended_options_of(given, extended, false);
    return val(std::make_shared<Extended>(bart::ExtendedModel::fit_ordinal(data.table, level.data(), o, threads, report_to(on_progress))));
  });
}

val deserialize_extended(const val& given) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = numbers_of<unsigned char>(given);
    return val(std::make_shared<Extended>(bart::ExtendedModel::deserialize(bytes.data(), bytes.size())));
  });
}

val fit_bcf(const val& table, int rows, const val& treatment, const val& y, const val& given, const val& bcf, int threads, const val& on_progress) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<double> z = numbers_of<double>(treatment), response = numbers_of<double>(y);
    if (z.size() != static_cast<std::size_t>(rows) || response.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("treatment and y must have an element per row of the data");
    }
    const auto o = bcf_options_of(given, bcf);
    return val(std::make_shared<Bcf>(bart::BcfModel::fit(data.table, z.data(), response.data(), o, threads, report_to(on_progress))));
  });
}

val deserialize_bcf(const val& given) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = numbers_of<unsigned char>(given);
    return val(std::make_shared<Bcf>(bart::BcfModel::deserialize(bytes.data(), bytes.size())));
  });
}

// The columns of a grid by the names of the engine, those that it has
bart::Grid grid_of(const val& points, int num_points) {
  bart::Grid grid;
  grid.num_points = num_points;
  const auto has = [&](const char* name) { return points.hasOwnProperty(name); };
  if (has("k")) grid.k = numbers_of<double>(points["k"]);
  if (has("q")) grid.q = numbers_of<double>(points["q"]);
  if (has("nu")) grid.nu = numbers_of<double>(points["nu"]);
  if (has("alpha")) grid.alpha = numbers_of<double>(points["alpha"]);
  if (has("num_trees")) grid.num_trees = numbers_of<int>(points["num_trees"]);
  return grid;
}

// R's k_fold_cv() at every point, as results
val k_fold_cv(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& points, int num_points,
              const val& fold, int num_folds, int loss, double prob_rule, const std::string& summarize_posterior_via) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    return results_of(bart::k_fold_cv(p.data.table, p.y.data(), p.options, grid_of(points, num_points), numbers_of<int>(fold), num_folds,
                                      static_cast<bart::CvLoss>(loss), prob_rule, threads, report_to(on_progress),
                                      bart::summarize_posterior_via_of(summarize_posterior_via)));
  });
}

// The same for a regression that may be heteroskedastic
val regression_k_fold_cv(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& extended,
                         const val& points, int num_points, const val& fold, int num_folds, int loss, const std::string& summarize_posterior_via) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    return results_of(bart::regression_k_fold_cv(p.data.table, p.y.data(), extended_options_of(given, extended, false), grid_of(points, num_points),
                                                 numbers_of<int>(fold), num_folds, static_cast<bart::CvLoss>(loss), threads, report_to(on_progress),
                                                 bart::summarize_posterior_via_of(summarize_posterior_via)));
  });
}

// The arguments of R's bartMachineCV() besides those of the model; those that are not there keep their defaults. lib/api.js has checked the names.
bart::CvOptions cv_options_of(const val& given) {
  bart::CvOptions o;
  const auto has = [&](const char* name) { return given.hasOwnProperty(name); };
  if (has("num_trees_cvs")) o.num_trees_cvs = numbers_of<int>(given["num_trees_cvs"]);
  if (has("k_cvs")) o.k_cvs = numbers_of<double>(given["k_cvs"]);
  if (has("nu_cvs")) o.nu_cvs = numbers_of<double>(given["nu_cvs"]);
  if (has("q_cvs")) o.q_cvs = numbers_of<double>(given["q_cvs"]);
  if (has("alpha_cvs")) o.alpha_cvs = numbers_of<double>(given["alpha_cvs"]);
  if (has("num_cuts_cvs")) o.num_cuts_cvs = numbers_of<int>(given["num_cuts_cvs"]);
  if (has("sample_k_cvs")) o.sample_k_cvs = numbers_of<int>(given["sample_k_cvs"]);
  if (has("sparse_cvs")) o.sparse_cvs = numbers_of<int>(given["sparse_cvs"]);
  if (has("heteroskedastic_cvs")) o.heteroskedastic_cvs = numbers_of<int>(given["heteroskedastic_cvs"]);
  if (has("folds")) o.folds = numbers_of<int>(given["folds"]);
  if (has("search")) o.search = static_cast<bart::CvSearch>(given["search"].as<int>());
  if (has("loss")) o.loss = static_cast<bart::CvLoss>(given["loss"].as<int>());
  if (has("num_folds")) set("num_folds", o.num_folds, given["num_folds"]);
  if (has("search_budget")) set("search_budget", o.search_budget, given["search_budget"]);
  if (has("prob_rule")) set("prob_rule", o.prob_rule, given["prob_rule"]);
  if (has("cv_chain_share")) set("cv_chain_share", o.cv_chain_share, given["cv_chain_share"]);
  if (has("share_models")) set("share_models", o.share_models, given["share_models"]);
  return o;
}

// What the fits by cross-validation give: [model, results, what R prints of the choice and of the final fit]
val chosen_model(const val& model, const bart::Results& stats, const std::string& said) {
  val out = val::array();
  out.call<void>("push", model);
  out.call<void>("push", results_of(stats));
  out.call<void>("push", said);
  return out;
}

// R's bartMachineCV(); target: the name of the class whose probability is predicted; whole: whether the response is of integers
val fit_cv(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& cv_given,
           const std::string& target, bool whole) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const bart::CvOptions cv = cv_options_of(cv_given);
    bart::CvModel r = bart::fit_cv(p.data.table, p.y.data(), p.options, cv, threads, report_to(on_progress));
    const std::string said = bart::cv_win_message(p.options, cv, r.stats) + bart::fit_messages(p.data.table, r.options, target, whole);
    return chosen_model(val(std::make_shared<Model>(std::move(r.model))), r.stats, said);
  });
}

// The same for a model of log(y)
val fit_extended_cv(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& cv_given) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const bart::CvOptions cv = cv_options_of(cv_given);
    bart::ExtendedCvModel r = bart::fit_extended_cv(p.data.table, p.y.data(), p.options, cv, threads, report_to(on_progress));
    const std::string said = bart::cv_win_message(p.options, cv, r.stats) + bart::fit_messages(p.data.table, r.options, "1", false);
    return chosen_model(val(std::make_shared<Extended>(std::move(r.model))), r.stats, said);
  });
}

// The same for a regression whose models may be heteroskedastic; a fourth element says whether the model is an extended one
val fit_regression_cv(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& extended,
                      const val& cv_given, bool whole) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const auto o = extended_options_of(given, extended, false);
    const bart::CvOptions cv = cv_options_of(cv_given);
    bart::RegressionCvModel r = bart::fit_regression_cv(p.data.table, p.y.data(), o, cv, threads, report_to(on_progress));
    const std::string said = bart::cv_win_message(o, cv, r.stats) + bart::fit_messages(p.data.table, r.options, "1", whole);
    const bool is_extended = r.extended != nullptr;
    val out = chosen_model(is_extended ? val(std::make_shared<Extended>(std::move(*r.extended))) : val(std::make_shared<Model>(std::move(*r.model))), r.stats, said);
    out.call<void>("push", is_extended);
    return out;
  });
}

val fit_multiclass_cv(const val& table, int rows, const val& y, const val& labels, const val& given, const val& multiclass, int threads,
                      const val& on_progress, const val& cv_given) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<std::int32_t> codes = numbers_of<std::int32_t>(y);
    if (codes.size() != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
    const std::vector<std::string> names = emscripten::vecFromJSArray<std::string>(labels);
    const auto o = multiclass_options_of(given, multiclass);
    const bart::CvOptions cv = cv_options_of(cv_given);
    bart::MulticlassCvModel r = bart::fit_multiclass_cv(data.table, codes.data(), names, o, cv, threads, report_to(on_progress));
    const std::string said = bart::multiclass_cv_message(o, cv, &r.stats) + bart::multiclass_fit_messages(static_cast<int>(names.size()), r.options);
    return chosen_model(val(std::make_shared<MulticlassModel>(std::move(r.model))), r.stats, said);
  });
}

struct ReadObject {
  const val& given;
  bool has(const char* name) const { return given.hasOwnProperty(name); }
  double number(const char* name) const { return given[name].as<double>(); }
  std::vector<int> ints(const char* name) const { return numbers_of<int>(given[name]); }
  std::vector<double> doubles(const char* name) const { return numbers_of<double>(given[name]); }
};

std::vector<std::int32_t> levels_of(const val& y, int rows) {
  std::vector<std::int32_t> level = numbers_of<std::int32_t>(y);
  if (level.size() != static_cast<std::size_t>(rows)) {
    throw std::invalid_argument("y must have an element per row of the data");
  }
  return level;
}

// One of the functions with many ordinal models: { features, results }, see bart_ordinal_call.hpp
val ordinal_function(const val& table, int rows, const val& y, const val& given, const val& extended, int threads, const val& on_progress, const std::string& what,
                     const val& arguments) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<std::int32_t> level = levels_of(y, rows);
    const auto o = extended_options_of(given, extended, false);
    const bart::Results r = OrdinalCall(what, ReadObject{arguments}).run(data.table, level.data(), o, threads, report_to(on_progress));
    val out = val::object();
    out.set("features", array_of(bart::ordinal_features_of(data.table, o)));
    out.set("results", results_of(r));
    return out;
  });
}

val fit_ordinal_cv(const val& table, int rows, const val& y, const val& given, const val& extended, int threads, const val& on_progress, const val& cv_given) {
  return guarded([&] {
    const Data data(table, rows);
    const std::vector<std::int32_t> level = levels_of(y, rows);
    const auto o = extended_options_of(given, extended, false);
    const bart::CvOptions cv = cv_options_of(cv_given);
    bart::OrdinalCvModel r = bart::fit_ordinal_cv(data.table, level.data(), o, cv, threads, report_to(on_progress));
    const std::string said = bart::ordinal_cv_message(o, cv, &r.stats) + bart::ExtendedModel::fit_messages(data.table, r.options, true);
    return chosen_model(val(std::make_shared<Extended>(std::move(r.model))), r.stats, said);
  });
}

val ordinal_cv_try_messages(const val& given, const val& extended, const val& cv) {
  return guarded([&] { return val(bart::ordinal_cv_message(extended_options_of(given, extended, false), cv_options_of(cv), nullptr)); });
}

// What R prints before the settings are tried, and before the sampler starts; and its warning when nothing can be selected ("": none)
val cv_try_messages(bool classification, const val& given, const val& cv) {
  return guarded([&] { return val(bart::cv_try_messages(options_of(given, classification), cv_options_of(cv))); });
}
val fit_messages(const val& table, int rows, bool classification, const val& given, const std::string& target, bool whole) {
  return guarded([&] { return val(bart::fit_messages(Data(table, rows).table, options_of(given, classification), target, whole)); });
}
val multiclass_cv_try_messages(const val& given, const val& multiclass, const val& cv) {
  return guarded([&] { return val(bart::multiclass_cv_message(multiclass_options_of(given, multiclass), cv_options_of(cv), nullptr)); });
}
val multiclass_fit_messages(int num_classes, const val& given, const val& multiclass) {
  return guarded([&] { return val(bart::multiclass_fit_messages(num_classes, multiclass_options_of(given, multiclass))); });
}
val unreliable_means_warning(int num_unreliable, int num_rows) {
  return guarded([&] { return val(bart::unreliable_means_warning(num_unreliable, num_rows)); });
}
val permutations_warning(int num_permutations, double alpha) {
  return guarded([&] { return val(bart::permutations_warning(num_permutations, alpha)); });
}

// R's var_selection_by_permute_cv() as { features, results }; selection: { folds, num_folds, num_replicates, num_permutations, num_trees, alpha,
// num_trees_final, prob_rule }
val select_variables_cv(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& selection) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    bart::SelectionCvOptions o;
    o.folds = numbers_of<int>(selection["folds"]);
    set("num_folds", o.num_folds, selection["num_folds"]);
    set("num_replicates", o.num_replicates, selection["num_replicates"]);
    set("num_permutations", o.num_permutations, selection["num_permutations"]);
    set("num_trees", o.num_trees, selection["num_trees"]);
    set("alpha", o.alpha, selection["alpha"]);
    set("num_trees_final", o.num_trees_final, selection["num_trees_final"]);
    set("prob_rule", o.prob_rule, selection["prob_rule"]);
    const bart::Results r = bart::select_variables_cv(p.data.table, p.y.data(), p.options, o, threads, report_to(on_progress));
    val out = val::object();
    out.set("features", array_of(bart::features_of(p.data.table, p.options)));
    out.set("results", results_of(r));
    return out;
  });
}

val permutation_test(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& columns,
                     int num_permutations, int stop_after) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const bart::PermutationTest t = bart::permutation_test(p.data.table, p.y.data(), p.options, numbers_of<int>(columns), num_permutations, threads,
                                                           report_to(on_progress), stop_after);
    val out = val::object();
    out.set("fit", t.fit);
    out.set("permuted_fits", array_of(t.permuted_fits));
    out.set("p_value", t.p_value);
    return out;
  });
}

// R's linearity_test(): a regression (classification false) without missing values
val linearity_test(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, int num_permutations,
                   int stop_after) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const bart::PermutationTest t =
        bart::linearity_test(p.data.table, p.y.data(), p.options, num_permutations, threads, report_to(on_progress), stop_after);
    val out = val::object();
    out.set("fit", t.fit);
    out.set("permuted_fits", array_of(t.permuted_fits));
    out.set("p_value", t.p_value);
    return out;
  });
}

val select_variables(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, int average,
                     int permutations, int trees, double alpha) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const bart::SelectedVariables s =
        bart::select_variables(p.data.table, p.y.data(), p.options, average, permutations, trees, alpha, threads, report_to(on_progress));
    val out = val::object(), chosen = val::array();
    out.set("features", array_of(s.features));
    out.set("inclusion", array_of(s.inclusion));
    for (const std::vector<int>& rule : s.chosen) {
      chosen.call<void>("push", array_of(rule));
    }
    out.set("chosen", chosen);
    out.set("local_cutoff", array_of(s.local_cutoff));
    out.set("global_max_cutoff", s.global_max_cutoff);
    out.set("global_se_cutoff", array_of(s.global_se_cutoff));
    return out;
  });
}

val replicate_inclusion(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, int models,
                        bool count_trees) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    val out = val::object();
    out.set("shares", array_of(bart::replicate_inclusion(p.data.table, p.y.data(), p.options, models, count_trees, threads, report_to(on_progress))));
    out.set("features", array_of(bart::features_of(p.data.table, p.options)));
    return out;
  });
}

val replicate_interactions(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, int models) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    const bart::Interactions counts = bart::replicate_interactions(p.data.table, p.y.data(), p.options, models, threads, report_to(on_progress));
    val out = val::object();
    out.set("features", array_of(bart::features_of(p.data.table, p.options)));
    out.set("mean", array_of(counts.mean));
    out.set("sd", array_of(counts.sd));
    return out;
  });
}

val rmse_by_num_trees(const val& table, const val& y, bool classification, const val& given, int threads, const val& on_progress, const val& tree_counts,
                      int replicates, bool in_sample, double holdout_share) {
  return guarded([&] {
    const Problem p(table, y, classification, given);
    return array_of(
        bart::rmse_by_num_trees(p.data.table, p.y.data(), p.options, numbers_of<int>(tree_counts), replicates, in_sample, holdout_share, threads, report_to(on_progress)));
  });
}

// A plot of the R package
class Figure {
 public:
  explicit Figure(bart::plot::Figure figure) : f_(std::move(figure)) {}
  std::string json() const { return f_.to_json(); }
  val render(int width, int height, double scale) const {
    return guarded([&] { return copy_of(f_.render(width, height, scale), "Uint8ClampedArray"); });
  }
  val png(int width, int height, double scale) const {
    return guarded([&] { return copy_of(f_.png(width, height, scale), "Uint8Array"); });
  }

 private:
  bart::plot::Figure f_;
};

// figure(kind, a): a figure from what the object a holds
val figure(const std::string& kind, const val& a) {
  return guarded([&] {
    const auto numbers = [&](const char* name) { return numbers_of<double>(a[name]); };
    const auto integers = [&](const char* name) { return numbers_of<int>(a[name]); };
    const auto whole = [&](const char* name) { return a[name].as<int>(); };
    const auto real = [&](const char* name) { return a[name].as<double>(); };
    const auto flag = [&](const char* name) { return a[name].as<bool>(); };
    const auto text = [&](const char* name) { return a[name].as<std::string>(); };
    const auto texts = [&](const char* name) { return emscripten::vecFromJSArray<std::string>(a[name]); };
    const auto model = [&]() -> const bart::BartModel& { return a["model"].as<std::shared_ptr<Model>>()->model(); };
    namespace plot = bart::plot;
    plot::Figure f;
    if (kind == "residuals_qq") {
      f = plot::residuals_qq(numbers("residuals"));
    } else if (kind == "residuals_vs") {
      f = plot::residuals_vs(numbers("x"), numbers("residuals"), flag("x_is_fitted"));
    } else if (kind == "sigsq_trace") {
      f = plot::sigsq_trace(model());
    } else if (kind == "acceptance") {
      f = plot::acceptance(model());
    } else if (kind == "tree_num_nodes") {
      f = plot::tree_num_nodes(model());
    } else if (kind == "tree_depths") {
      f = plot::tree_depths(model());
    } else if (kind == "y_vs_yhat") {
      f = plot::y_vs_yhat(numbers("y"), numbers("y_hat"), numbers("lower"), numbers("upper"), whole("intervals"), real("conf_level"), flag("in_sample"));
    } else if (kind == "sigsq_histogram") {
      f = plot::sigsq_histogram(model(), real("conf_level"), flag("sigma"));
    } else if (kind == "var_importance") {
      f = plot::var_importance(texts("features"), numbers("mean"), numbers("sd"), whole("num_replicates"), whole("num_plot"));
    } else if (kind == "interactions") {
      f = plot::interactions(texts("features"), bart::Interactions{numbers("mean"), numbers("sd")}, whole("num_replicates"), whole("num_plot"));
    } else if (kind == "partial_dependence") {
      f = plot::partial_dependence(numbers("values"), numbers("averages"), whole("num_samples"), real("conf_level"), text("feature"), flag("classification"));
    } else if (kind == "multiclass_partial_dependence") {
      f = plot::multiclass_partial_dependence(numbers("values"), numbers("averages"), whole("num_samples"), texts("class_labels"), real("conf_level"), text("feature"));
    } else if (kind == "multiclass_var_importance") {
      f = plot::multiclass_var_importance(texts("features"), numbers("mean"), whole("num_plot"));
    } else if (kind == "multiclass_permutation_test") {
      f = plot::multiclass_permutation_test({real("fit"), numbers("permuted_fits"), real("p_value")}, text("title"));
    } else if (kind == "ordinal_permutation_test") {
      f = plot::ordinal_permutation_test({real("fit"), numbers("permuted_fits"), real("p_value")}, text("title"));
    } else if (kind == "rmse_by_num_trees") {
      f = plot::rmse_by_num_trees(integers("tree_counts"), numbers("rmses"), whole("num_replicates"), flag("in_sample"));
    } else if (kind == "permutation_test") {
      bart::PermutationTest test;
      test.fit = real("fit");
      test.permuted_fits = numbers("permuted_fits");
      test.p_value = real("p_value");
      f = plot::permutation_test(test, flag("classification"), whole("num_rows"), text("title"));
    } else if (kind == "variable_selection") {
      bart::SelectedVariables s;
      s.features = texts("features");
      s.inclusion = numbers("inclusion");
      s.chosen[0] = integers("local");
      s.chosen[1] = integers("global_max");
      s.chosen[2] = integers("global_se");
      s.local_cutoff = numbers("local_cutoff");
      s.global_max_cutoff = real("global_max_cutoff");
      s.global_se_cutoff = numbers("global_se_cutoff");
      f = plot::variable_selection(s, whole("num_plot"));
    } else {
      throw std::invalid_argument("there is no figure " + kind);
    }
    return val(std::make_shared<Figure>(std::move(f)));
  });
}

// reduce(x, n, m, ofRows, mean, skipNan): sums or means of the rows or columns of the n x m column-major Float64Array x, by the engine (R's bit for bit)
val reduce(const val& given, int n, int m, bool of_rows, bool mean, bool skip_nan) {
  return guarded([&] {
    const std::vector<double> x = numbers_of<double>(given);
    if (n < 0 || m < 0 || x.size() != static_cast<std::size_t>(n) * static_cast<std::size_t>(m)) {
      throw std::invalid_argument("the matrix must have n * m numbers");
    }
    return array_of(bart::reduce_matrix(x.data(), n, m, of_rows, mean, skip_nan));
  });
}

// average_prediction(models, table, rows, threads): the average of the models' predictions at the rows (R's predict() of a bartMachineArr);
// { value } or { error }
val average_prediction(const val& models, const val& table, int rows, int threads) {
  return guarded([&] {
    std::vector<const bart::BartModel*> given;
    const int n = models["length"].as<int>();
    for (int i = 0; i < n; i++) {
      given.push_back(&models[i].as<Model*>(emscripten::allow_raw_pointers())->model());
    }
    const Data data(table, rows);
    std::vector<double> out(rows);
    bart::BartModel::average_prediction(given, data.table, threads, out.data());
    return array_of(out);
  });
}

// regression_errors(y, prediction) and classification_errors(y, prob, probRule): as in the addon, R's errors (bart_errors_cpp)
val regression_errors(const val& y_given, const val& prediction_given) {
  return guarded([&] {
    const std::vector<double> y = numbers_of<double>(y_given), prediction = numbers_of<double>(prediction_given);
    if (y.size() != prediction.size()) throw std::invalid_argument("there must be one prediction per value of y");
    return array_of(bart::regression_error_values(y.data(), prediction.data(), static_cast<int>(y.size())));
  });
}

val quantile_errors(const val& y_given, const val& prediction_given, double quantile) {
  return guarded([&] {
    const std::vector<double> y = numbers_of<double>(y_given), prediction = numbers_of<double>(prediction_given);
    if (y.size() != prediction.size()) throw std::invalid_argument("there must be one prediction per value of y");
    return array_of(bart::quantile_error_values(y.data(), prediction.data(), static_cast<int>(y.size()), quantile));
  });
}

val classification_errors(const val& y_given, const val& prob_given, double prob_rule) {
  return guarded([&] {
    const std::vector<double> y = numbers_of<double>(y_given), prob = numbers_of<double>(prob_given);
    if (y.size() != prob.size()) throw std::invalid_argument("there must be one probability per value of y");
    std::vector<int> counts(4);
    const std::vector<double> values = bart::classification_error_values(y.data(), prob.data(), static_cast<int>(y.size()), prob_rule, counts.data());
    val out = val::object();
    out.set("counts", array_of(counts));
    out.set("values", array_of(values));
    return out;
  });
}

// Results as results_of() gives them
bart::Results results_from(const val& given) {
  bart::Results r;
  const int n = given["length"].as<int>();
  for (int i = 0; i < n; i++) {
    const val entry = given[i];
    bart::NamedArray a;
    a.name = entry[0].as<std::string>();
    const std::vector<int> dim = numbers_of<int>(entry[1]);
    a.dim.assign(dim.begin(), dim.end());
    if (entry[2].isArray()) {
      a.texts = emscripten::vecFromJSArray<std::string>(entry[2]);
    } else {
      a.values = numbers_of<double>(entry[2]);
    }
    r.push_back(std::move(a));
  }
  return r;
}

// check_text(results, digits (0: R's default)): R's print() of a check of a model
val check_text(const val& given, int digits) {
  return guarded([&] { return val(bart::check_text(results_from(given), digits)); });
}
// check_figures(results): the plots that R draws of a check
val check_figures(const val& given) {
  return guarded([&] {
    const bart::Results check = results_from(given);
    val out = val::array();
    for (int which = 0; which < bart::num_check_figures(check); which++) {
      out.call<void>("push", Figure(bart::check_figure(check, which)));
    }
    return out;
  });
}
// finish_posterior_predictive(results, observed, replicated): the results, with the values of the user's functions
val finish_posterior_predictive(const val& given, const val& observed, const val& replicated) {
  return guarded([&] { return results_of(bart::finish_posterior_predictive(results_from(given), numbers_of<double>(observed), numbers_of<double>(replicated))); });
}

// convergence_text(results, max_rows_shown): R's print() of convergence diagnostics
val convergence_text(const val& given, int max_rows_shown) {
  return guarded([&] { return val(bart::BartModel::convergence_text(results_from(given), max_rows_shown)); });
}

// summary_with_held_out(text, results): the text of a summary with the results of held_out_errors()
val summary_with_held_out(const std::string& summary, const val& held_out) {
  return guarded([&] { return val(bart::summary_with_held_out(summary, results_from(held_out))); });
}

// the residuals of the least-squares regression of y on the model matrix (R's linearity_test()), NaN where a value is missing
val ols_residuals(const val& table, const val& response) {
  return guarded([&] {
    const std::vector<double> y = numbers_of<double>(response);
    const Data data(table, static_cast<int>(y.size()));
    return array_of(bart::ols_residuals_of(data.table, y.data()));
  });
}

// [rows x features, names of the features] (R's dummify_data())
val model_matrix(const val& table, int rows, bool classification, const val& given) {
  return guarded([&] {
    const Data data(table, rows);
    const bart::FitOptions o = options_of(given, classification);
    val out = val::array();
    const std::vector<std::string> features = bart::features_of(data.table, o);
    out.call<void>("push", array_of(bart::model_matrix_of(data.table, o)));
    out.call<void>("push", array_of(features));
    return out;
  });
}

val permutation_stop_after(double stop_alpha, int num_permutations) {
  return guarded([&] { return val(bart::permutation_stop_after(stop_alpha, num_permutations)); });
}

// What R prints before the sampler of these models starts, and what else the addon has under these names
val extended_fit_messages(const val& table, int rows, bool classification, const val& given, const val& extended, bool ordinal, const std::string& target, bool whole) {
  return guarded([&] {
    const Data data(table, rows);
    return val(bart::ExtendedModel::fit_messages(data.table, extended_options_of(given, extended, classification), ordinal, target, whole));
  });
}
val bcf_fit_messages(const val& given, const val& bcf) {
  return guarded([&] { return val(bart::BcfModel::fit_messages(bcf_options_of(given, bcf))); });
}
val assumption_tests() {
  std::vector<std::string> out;
  for (int code = 0; code <= static_cast<int>(bart::AssumptionTest::t_test_mean_zero); code++) {
    const auto test = static_cast<bart::AssumptionTest>(code);
    out.emplace_back(bart::assumption_test_name(test));
    out.emplace_back(bart::assumption_test_structure(test));
  }
  return array_of(out);
}
val summarize_draws(const val& given, int rows, int num_draws, double conf_level) {
  return guarded([&] {
    const std::vector<double> draws = numbers_of<double>(given);
    if (draws.size() != static_cast<std::size_t>(rows) * static_cast<std::size_t>(num_draws)) {
      throw std::invalid_argument("the draws do not have so many rows and columns");
    }
    return array_of(bart::summarize_draws(draws.data(), rows, num_draws, conf_level));
  });
}
std::string build_info() { return bart::build_info(); }
val set_gpu(const std::string& choice) {
  return guarded([&] {
    bart::set_gpu(choice);
    return val::undefined();
  });
}
std::string gpu_status() { return bart::gpu_status(); }
std::string gpu_devices() { return bart::gpu_devices_text(); }

val png_of(const val& given, int width, int height) {
  return guarded([&] {
    const std::vector<unsigned char> pixels = numbers_of<unsigned char>(given);
    if (width < 1 || height < 1 || pixels.size() != static_cast<std::size_t>(width) * height * 4) {
      throw std::invalid_argument("the pixels must be 4 bytes for each of width x height");
    }
    return copy_of(bart::plot::png_of(pixels.data(), width, height), "Uint8Array");
  });
}

}  // namespace

EMSCRIPTEN_BINDINGS(bartmachine) {
  emscripten::class_<Model>("Model")
      .function("check", &Model::check)
      .smart_ptr<std::shared_ptr<Model>>("ModelPointer")
      .function("info", &Model::info)
      .function("serialize", &Model::serialize)
      .function("set_labels", &Model::set_labels)
      .function("sigsqs", &Model::sigsqs)
      .function("inclusion_counts", &Model::inclusion_counts)
      .function("inclusion_shares", &Model::inclusion_shares)
      .function("split_probabilities", &Model::split_probabilities)
      .function("split_concentrations", &Model::split_concentrations)
      .function("new_data_warning", &Model::new_data_warning)
      .function("interaction_counts", &Model::interaction_counts)
      .function("convergence", &Model::convergence)
      .function("predict", &Model::predict)
      .function("posterior", &Model::posterior)
      .function("credible_intervals", &Model::credible_intervals)
      .function("prediction_intervals", &Model::prediction_intervals)
      .function("partial_dependence", &Model::partial_dependence)
      .function("tree_illustration", &Model::tree_illustration)
      .function("tree_illustrations_message", &Model::tree_illustrations_message)
      .function("tree_shapes", &Model::tree_shapes)
      .function("record", &Model::record)
      .function("summary", &Model::summary)
      .function("summary_values", &Model::summary_values)
      .function("held_out_errors", &Model::held_out_errors)
      .function("check_homoskedasticity", &Model::check_homoskedasticity)
      .function("check_independence", &Model::check_independence)
      .function("check_error_normality", &Model::check_error_normality)
      .function("num_rows", &Model::num_rows)
      .function("convergence_diagnostics", &Model::convergence_diagnostics)
      .function("leaves", &Model::leaves)
      .function("same_leaf", &Model::same_leaf)
      .function("projection_weights", &Model::projection_weights)
      .function("node_table", &Model::node_table);
  emscripten::class_<Figure>("Figure")
      .smart_ptr<std::shared_ptr<Figure>>("FigurePointer")
      .function("json", &Figure::json)
      .function("render", &Figure::render)
      .function("png", &Figure::png);
  emscripten::function("replicate_inclusion", &replicate_inclusion);
  emscripten::function("replicate_interactions", &replicate_interactions);
  emscripten::function("rmse_by_num_trees", &rmse_by_num_trees);
  emscripten::function("figure", &figure);
  emscripten::function("png_of", &png_of);
  emscripten::function("reduce", &reduce);
  emscripten::function("average_prediction", &average_prediction);
  emscripten::function("regression_errors", &regression_errors);
  emscripten::function("quantile_errors", &quantile_errors);
  emscripten::function("classification_errors", &classification_errors);
  emscripten::constant("engine_version", std::string(BART_VERSION));
  emscripten::function("default_options", &default_options);
  emscripten::function("fit", &fit);
  emscripten::function("deserialize", &deserialize);
  emscripten::function("replicates", &replicates);
  emscripten::function("k_fold_cv", &k_fold_cv);
  emscripten::function("regression_k_fold_cv", &regression_k_fold_cv);
  emscripten::function("fit_cv", &fit_cv);
  emscripten::function("fit_extended_cv", &fit_extended_cv);
  emscripten::function("fit_regression_cv", &fit_regression_cv);
  emscripten::function("cv_try_messages", &cv_try_messages);
  emscripten::function("fit_messages", &fit_messages);
  emscripten::function("unreliable_means_warning", &unreliable_means_warning);
  emscripten::function("permutations_warning", &permutations_warning);
  emscripten::function("select_variables_cv", &select_variables_cv);
  emscripten::function("fit_multiclass_cv", &fit_multiclass_cv);
  emscripten::function("multiclass_cv_try_messages", &multiclass_cv_try_messages);
  emscripten::function("multiclass_fit_messages", &multiclass_fit_messages);
  emscripten::function("permutation_test", &permutation_test);
  emscripten::function("linearity_test", &linearity_test);
  emscripten::function("select_variables", &select_variables);
  emscripten::class_<Wrapper>("Wrapper")
      .function("check", &Wrapper::check)
      .smart_ptr<std::shared_ptr<Wrapper>>("WrapperPointer")
      .function("info", &Wrapper::info)
      .function("serialize", &Wrapper::serialize)
      .function("summary", &Wrapper::summary)
      .function("summary_text", &Wrapper::summary_text)
      .function("fit_results", &Wrapper::fit_results)
      .function("new_data_warning", &Wrapper::new_data_warning)
      .function("fit_warning", &Wrapper::fit_warning)
      .function("causal_effects", &Wrapper::causal_effects)
      .function("event_curves", &Wrapper::event_curves)
      .function("hazard_ratio", &Wrapper::hazard_ratio)
      .function("recurrent", &Wrapper::recurrent)
      .function("hurdle", &Wrapper::hurdle)
      .function("count", &Wrapper::count);
  emscripten::function("default_wrapper_options", &default_wrapper_options);
  emscripten::function("fit_causal", &fit_causal);
  emscripten::function("fit_events", &fit_events);
  emscripten::function("fit_recurrent", &fit_recurrent);
  emscripten::function("fit_hurdle", &fit_hurdle);
  emscripten::function("fit_count", &fit_count);
  emscripten::function("deserialize_wrapper", &deserialize_wrapper);
  emscripten::function("kind_of", &kind_of);
  emscripten::class_<MulticlassModel>("Multiclass")
      .function("check", &MulticlassModel::check)
      .smart_ptr<std::shared_ptr<MulticlassModel>>("MulticlassPointer")
      .function("info", &MulticlassModel::info)
      .function("serialize", &MulticlassModel::serialize)
      .function("summary", &MulticlassModel::summary)
      .function("summary_values", &MulticlassModel::summary_values)
      .function("held_out_errors", &MulticlassModel::held_out_errors)
      .function("fit_results", &MulticlassModel::fit_results)
      .function("covariances", &MulticlassModel::covariances)
      .function("new_data_warning", &MulticlassModel::new_data_warning)
      .function("convergence_diagnostics", &MulticlassModel::convergence_diagnostics)
      .function("convergence_text", &MulticlassModel::convergence_text)
      .function("probabilities", &MulticlassModel::probabilities)
      .function("partial_dependence", &MulticlassModel::partial_dependence)
      .function("inclusion", &MulticlassModel::inclusion)
      .function("credible_intervals", &MulticlassModel::credible_intervals);
  emscripten::function("fit_multiclass", &fit_multiclass);
  emscripten::function("deserialize_multiclass", &deserialize_multiclass);
  emscripten::class_<Extended>("Extended")
      .function("check", &Extended::check)
      .smart_ptr<std::shared_ptr<Extended>>("ExtendedPointer")
      .function("info", &Extended::info)
      .function("serialize", &Extended::serialize)
      .function("trees", &Extended::trees)
      .function("predict", &Extended::predict)
      .function("aft_survival", &Extended::aft_survival)
      .function("convergence_diagnostics", &Extended::convergence_diagnostics)
      .function("partial_dependence", &Extended::partial_dependence)
      .function("linear_part", &Extended::linear_part)
      .function("cutpoints", &Extended::cutpoints)
      .function("error_density", &Extended::error_density)
      .function("fit_results", &Extended::fit_results)
      .function("summary", &Extended::summary)
      .function("summary_values", &Extended::summary_values)
      .function("held_out_errors", &Extended::held_out_errors)
      .function("new_data_warning", &Extended::new_data_warning);
  emscripten::class_<Bcf>("Bcf")
      .function("check", &Bcf::check)
      .smart_ptr<std::shared_ptr<Bcf>>("BcfPointer")
      .function("info", &Bcf::info)
      .function("serialize", &Bcf::serialize)
      .function("summary", &Bcf::summary)
      .function("fit_results", &Bcf::fit_results)
      .function("effects", &Bcf::effects)
      .function("summary_text", &Bcf::summary_text)
      .function("new_data_warning", &Bcf::new_data_warning)
      .function("fit_warning", &Bcf::fit_warning);
  emscripten::function("fit_extended", &fit_extended);
  emscripten::function("fit_ordinal", &fit_ordinal);
  emscripten::function("ordinal_function", &ordinal_function);
  emscripten::function("fit_ordinal_cv", &fit_ordinal_cv);
  emscripten::function("ordinal_cv_try_messages", &ordinal_cv_try_messages);
  emscripten::function("deserialize_extended", &deserialize_extended);
  emscripten::function("fit_bcf", &fit_bcf);
  emscripten::function("deserialize_bcf", &deserialize_bcf);
  emscripten::function("multiclass_permutation_test", &multiclass_permutation_test);
  emscripten::function("multiclass_errors", &multiclass_errors);
  emscripten::function("check_text", &check_text);
  emscripten::function("check_figures", &check_figures);
  emscripten::function("finish_posterior_predictive", &finish_posterior_predictive);
  emscripten::function("convergence_text", &convergence_text);
  emscripten::function("summary_with_held_out", &summary_with_held_out);
  emscripten::function("ols_residuals", &ols_residuals);
  emscripten::function("extended_fit_messages", &extended_fit_messages);
  emscripten::function("bcf_fit_messages", &bcf_fit_messages);
  emscripten::function("assumption_tests", &assumption_tests);
  emscripten::function("summarize_draws", &summarize_draws);
  emscripten::function("build_info", &build_info);
  emscripten::function("set_gpu", &set_gpu);
  emscripten::function("gpu_status", &gpu_status);
  emscripten::function("gpu_devices", &gpu_devices);
  emscripten::function("model_matrix", &model_matrix);
  emscripten::function("permutation_stop_after", &permutation_stop_after);
}
