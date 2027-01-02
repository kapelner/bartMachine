// The addon for Node: the engine's C++ interface (bart.hpp) for lib/api.js, which has checked and converted the arguments. Every call that can take long runs on
// a thread of Node's pool and returns { promise, stop }. A table is an array with [name, Float64Array] or [name, Int32Array of codes, levels] per column; what
// comes from JavaScript is copied, as the caller could change or detach it meanwhile.
#include "bart_build.hpp"
#include "bart_extended_models.hpp"
#include "bart_option_names.hpp"
#include "bart_ordinal_call.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"
#include "check_call.hpp"

#include <napi.h>

#include <atomic>
#include <cstring>
#include <memory>
#include <optional>
#include <type_traits>

namespace {

template <class T>
struct ArrayOf;
template <>
struct ArrayOf<double> {
  using Type = Napi::Float64Array;
};
template <>
struct ArrayOf<std::int32_t> {
  using Type = Napi::Int32Array;
};
template <>
struct ArrayOf<std::uint8_t> {
  using Type = Napi::Uint8Array;
};

template <class T>
std::vector<T> numbers_of(const Napi::Value& v) {
  const auto a = v.As<typename ArrayOf<T>::Type>();
  return std::vector<T>(a.Data(), a.Data() + a.ElementLength());
}
// the responses of the rows of new data
template <class T>
std::vector<T> responses_of(const Napi::Value& v, int rows) {
  std::vector<T> y = numbers_of<T>(v);
  if (static_cast<int>(y.size()) != rows) {
    throw std::invalid_argument("newY needs one value for every row of newData");
  }
  return y;
}

template <class T>
Napi::Value array_of(Napi::Env env, const std::vector<T>& x) {
  auto a = ArrayOf<T>::Type::New(env, x.size());
  std::copy(x.begin(), x.end(), a.Data());
  return a;
}

std::vector<std::string> texts_of(const Napi::Value& v) {
  const auto a = v.As<Napi::Array>();
  std::vector<std::string> out;
  for (std::uint32_t i = 0; i < a.Length(); i++) {
    out.push_back(a.Get(i).As<Napi::String>().Utf8Value());
  }
  return out;
}

Napi::Value array_of(Napi::Env env, const std::vector<std::string>& x) {
  const auto a = Napi::Array::New(env, x.size());
  for (std::size_t i = 0; i < x.size(); i++) {
    a.Set(static_cast<std::uint32_t>(i), x[i]);
  }
  return a;
}

struct Data {
  bart::Table table;
  std::vector<std::vector<double>> numbers;
  std::vector<std::vector<std::int32_t>> codes;

  explicit Data(const Napi::Value& given, int num_rows) {
    const auto columns = given.As<Napi::Array>();
    table.num_rows = num_rows;
    for (std::uint32_t j = 0; j < columns.Length(); j++) {
      const auto column = columns.Get(j).As<Napi::Array>();
      bart::Column to;
      to.name = column.Get(0u).As<Napi::String>().Utf8Value();
      if (column.Length() == 2) {
        numbers.push_back(numbers_of<double>(column.Get(1u)));
        to.numbers = numbers.back().data();
      } else {
        codes.push_back(numbers_of<std::int32_t>(column.Get(1u)));
        to.codes = codes.back().data();
        to.levels = texts_of(column.Get(2u));
      }
      table.columns.push_back(std::move(to));
    }
  }
};

// lib/api.js has checked that numbers are numbers
void set(const char* name, int& to, const Napi::Value& v) {
  const double value = v.As<Napi::Number>().DoubleValue();
  if (!(value >= -2147483648.0 && value <= 2147483647.0) || value != static_cast<int>(value)) {
    throw std::invalid_argument(std::string(name) + " must be an integer of 32 bits");
  }
  to = static_cast<int>(value);
}
void set(const char*, double& to, const Napi::Value& v) { to = v.As<Napi::Number>().DoubleValue(); }
void set(const char*, bool& to, const Napi::Value& v) { to = v.ToBoolean(); }

// The options by their names in C; those that are not there keep their defaults, which causal forests have others of
void set_options(bart::FitOptions& o, const Napi::Value& v) {
  const auto given = v.As<Napi::Object>();
  for_each_simple_option(o, [&](const char* name, auto& to) {
    if (given.Has(name)) {
      set(name, to, given.Get(name));
    }
  });
  if (o.factor_orders < 0) {
    throw std::invalid_argument("factor_orders must not be negative");
  }
  if (given.Has("mh_prob_steps")) {
    o.step_weights = numbers_of<double>(given.Get("mh_prob_steps"));
  }
  if (given.Has("keep_leaf_y_avg")) {  // not in bart_option_names.hpp
    set("keep_leaf_y_avg", o.keep_leaf_y_avg, given.Get("keep_leaf_y_avg"));
  }
  if (given.Has("cov_prior_vec")) {
    o.column_weights = numbers_of<double>(given.Get("cov_prior_vec"));
  }
  if (given.Has("s_sq_y")) {
    set_s_sq_y(o, given.Get("s_sq_y").ToString().Utf8Value());
  }
  if (given.Has("response_transform")) {
    set_response_transform(o, given.Get("response_transform").ToString().Utf8Value());
  }
  if (given.Has("quantile")) {
    set_quantile(o, given.Get("quantile").As<Napi::Number>().DoubleValue(), given.Has("k"));
  }
  if (given.Has("nonparametric_errors")) {
    set("nonparametric_errors", o.nonparametric_errors, given.Get("nonparametric_errors"));
  }
  if (given.Has("error_prior")) {  // pairs of a name and a number
    const auto parts = given.Get("error_prior").As<Napi::Array>();
    for (std::uint32_t i = 0; i < parts.Length(); i++) {
      const auto part = parts.Get(i).As<Napi::Array>();
      set_error_prior(o, part.Get(0u).ToString().Utf8Value(), part.Get(1u).As<Napi::Number>().DoubleValue());
    }
  }
  if (given.Has("sig_sq_est")) {
    set_sig_sq_est(o, given.Get("sig_sq_est").As<Napi::Number>().DoubleValue());
  }
  if (given.Has("seed")) {
    set("seed", o.seed, given.Get("seed"));
    o.has_seed = true;
  }
  if (given.Has("interaction_constraints")) {
    const auto groups = given.Get("interaction_constraints").As<Napi::Array>();
    for (std::uint32_t g = 0; g < groups.Length(); g++) {
      o.interaction_constraints.push_back(numbers_of<std::int32_t>(groups.Get(g)));
    }
  }
}

bart::FitOptions options_of(const Napi::Value& v, bool classification) {
  bart::FitOptions o;
  o.classification = classification;
  set_options(o, v);
  return o;
}

Napi::Value default_options(const Napi::CallbackInfo& info) {
  bart::FitOptions o;
  const auto out = Napi::Object::New(info.Env());
  for_each_simple_option(o, [&](const char* name, const auto& value) { out.Set(name, value); });
  out.Set("mh_prob_steps", array_of(info.Env(), o.step_weights));
  out.Set("keep_leaf_y_avg", o.keep_leaf_y_avg);  // not in bart_option_names.hpp
  out.Set("s_sq_y", "mse");
  out.Set("response_transform", "none");
  out.Set("nonparametric_errors", o.nonparametric_errors);
  out.Set("error_prior", info.Env().Null());
  for (const char* name : {"sig_sq_est", "seed", "cov_prior_vec", "interaction_constraints", "quantile"}) {
    out.Set(name, info.Env().Null());
  }
  return out;
}

Napi::Error error_of(Napi::Env env, const std::string& message, const char* code) {
  Napi::Error e = Napi::Error::New(env, message);
  e.Set("code", code);
  return e;
}

// Work for a thread of the pool. Its result is made on JavaScript's thread afterwards.
class Job : public Napi::AsyncWorker {
 public:
  using Work = std::function<void(const bart::ShareDone&)>;
  using Result = std::function<Napi::Value(Napi::Env)>;

  // on_progress: a function or null. Returns { promise, stop }.
  static Napi::Value start(Napi::Env env, const Napi::Value& on_progress, Work work, Result result) {
    auto* job = new Job(env, std::move(work), std::move(result));
    if (on_progress.IsFunction()) {
      // a call is queued for JavaScript's thread, and the work does not wait for its answer
      job->progress_ = Napi::ThreadSafeFunction::New(env, on_progress.As<Napi::Function>(), "bartmachine progress", 1, 1);
      job->reports_ = true;
    }
    const auto out = Napi::Object::New(env);
    out.Set("promise", job->deferred_.Promise());
    out.Set("stop", Napi::Function::New(env, [stop = job->stop_](const Napi::CallbackInfo&) { *stop = true; }));
    job->Queue();
    return out;
  }

 protected:
  void Execute() override {
    bart::set_interrupt_check([this] { return !*stop_; });
    try {
      work_(reports_ ? bart::ShareDone([this](double share) { return report(share); }) : bart::ShareDone());
    } catch (const bart::Interrupted&) {
      fail("stopped", "INTERRUPTED");
    } catch (const std::invalid_argument& e) {
      fail(e.what(), "INVALID");
    } catch (const std::exception& e) {
      fail(e.what(), "FAILED");
    }
    bart::set_interrupt_check(nullptr);
    if (reports_) {
      progress_.Release();
    }
  }
  void OnOK() override {
    const Napi::HandleScope scope(Env());
    try {
      deferred_.Resolve(result_(Env()));
    } catch (const Napi::Error& e) {
      deferred_.Reject(e.Value());
    } catch (const std::exception& e) {
      deferred_.Reject(error_of(Env(), e.what(), "FAILED").Value());
    }
  }
  void OnError(const Napi::Error& e) override {
    const Napi::HandleScope scope(Env());
    e.Set("code", code_);
    deferred_.Reject(e.Value());
  }

 private:
  Job(Napi::Env env, Work work, Result result)
      : Napi::AsyncWorker(env, "bartmachine"), work_(std::move(work)), result_(std::move(result)), deferred_(Napi::Promise::Deferred::New(env)) {}

  void fail(const std::string& message, const char* code) {
    code_ = code;
    SetError(message);
  }
  bool report(double share) {
    // into a queue of one call, so shares are left out while JavaScript is busy
    progress_.NonBlockingCall([share, stop = stop_](Napi::Env env, Napi::Function f) {
      try {
        const Napi::Value answer = f.Call({Napi::Number::New(env, share)});
        if (answer.IsBoolean() && !answer.ToBoolean()) {
          *stop = true;
        }
      } catch (const Napi::Error&) {  // lib/api.js catches what the user's function throws
        *stop = true;
      }
    });
    return !*stop_;
  }

  Work work_;
  Result result_;
  Napi::Promise::Deferred deferred_;
  std::shared_ptr<std::atomic<bool>> stop_ = std::make_shared<std::atomic<bool>>(false);
  Napi::ThreadSafeFunction progress_;
  bool reports_ = false;
  std::string code_ = "FAILED";
};

int integer(const Napi::Value& v) { return v.As<Napi::Number>().Int32Value(); }
double number(const Napi::Value& v) { return v.As<Napi::Number>().DoubleValue(); }

// The constructors of this environment
struct Classes {
  Napi::FunctionReference model, figure, wrapper, multiclass, extended, bcf, build;
};

// A plot of the R package
class Figure : public Napi::ObjectWrap<Figure> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Figure", {InstanceMethod("json", &Figure::json), InstanceMethod("render", &Figure::render), InstanceMethod("png", &Figure::png)});
  }
  static Napi::Value make(Napi::Env env, bart::plot::Figure figure) {
    const Napi::Object o = env.GetInstanceData<Classes>()->figure.New({});
    Unwrap(o)->figure_ = std::move(figure);
    return o;
  }
  explicit Figure(const Napi::CallbackInfo& info) : Napi::ObjectWrap<Figure>(info) {}

 private:
  bart::plot::Figure figure_;

  Napi::Value json(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), figure_.to_json()); }
  // (width, height, scale): red, green, blue and alpha of every pixel, as a canvas takes them
  Napi::Value render(const Napi::CallbackInfo& info) {
    try {
      const std::vector<std::uint8_t> pixels = figure_.render(integer(info[0]), integer(info[1]), number(info[2]));
      auto out = Napi::TypedArrayOf<std::uint8_t>::New(info.Env(), pixels.size(), napi_uint8_clamped_array);
      std::copy(pixels.begin(), pixels.end(), out.Data());
      return out;
    } catch (const std::invalid_argument& e) {
      throw error_of(info.Env(), e.what(), "INVALID");
    }
  }
  Napi::Value png(const Napi::CallbackInfo& info) {
    try {
      const std::vector<std::uint8_t> file = figure_.png(integer(info[0]), integer(info[1]), number(info[2]));
      auto out = Napi::Uint8Array::New(info.Env(), file.size());
      std::copy(file.begin(), file.end(), out.Data());
      return out;
    } catch (const std::invalid_argument& e) {
      throw error_of(info.Env(), e.what(), "INVALID");
    }
  }
};

// Errors in the arguments are thrown at once
template <class F>
Napi::Value guarded(const Napi::CallbackInfo& info, F f) {
  try {
    return f();
  } catch (const std::invalid_argument& e) {
    throw error_of(info.Env(), e.what(), "INVALID");
  }
}

Napi::Value results_of(Napi::Env env, const bart::Results& r);
bart::Results results_from(const Napi::Value& v);

// { tests, seed (null: none), num_permutations, num_trees }, which the checks of the assumptions about the noise share
template <class Options>
void set_check_options(Options& o, const Napi::Object& given) {
  for (const std::int32_t code : numbers_of<std::int32_t>(given.Get("tests"))) {
    o.tests.push_back(static_cast<bart::AssumptionTest>(code));
  }
  if (!given.Get("seed").IsNull()) {
    o.has_seed = true;
    set("seed", o.seed, given.Get("seed"));
  }
  set("num_permutations", o.num_permutations, given.Get("num_permutations"));
  set("num_trees", o.num_trees, given.Get("num_trees"));
}

// (..., num_rows, rows to check (from 1), rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold), from argument 2 on
bart::ConvergenceOptions convergence_options_of(const Napi::CallbackInfo& info) {
  bart::ConvergenceOptions o;
  o.num_rows = integer(info[2]);
  o.rows = numbers_of<std::int32_t>(info[3]);
  o.rhat_threshold = number(info[4]);
  o.geweke_frac1 = number(info[5]);
  o.geweke_frac2 = number(info[6]);
  o.geweke_z_threshold = number(info[7]);
  return o;
}

// A table or null (argument v, its rows n): what the engine takes as a pointer
std::shared_ptr<Data> optional_data(const Napi::Value& v, const Napi::Value& n) {
  return v.IsNull() || v.IsUndefined() ? nullptr : std::make_shared<Data>(v, integer(n));
}

// (name, training table or null, rows, threads, onProgress, { new_data, new_rows, search_in, search_rows, and what check_call.hpp takes }): one of R's checks of fitted models
template <class M>
Napi::Value check_of(const Napi::CallbackInfo& info, M model) {
  return guarded(info, [&] {
    const std::string name = info[0].As<Napi::String>().Utf8Value();
    const auto training = optional_data(info[1], info[2]);
    const int threads = integer(info[3]);
    const auto given = info[5].As<Napi::Object>();
    const auto new_data = optional_data(given.Get("new_data"), given.Get("new_rows")), search_in = optional_data(given.Get("search_in"), given.Get("search_rows"));
    bart::CheckOptions o;
    take_check_options(o, [&](const char* option, auto& to) {
      const Napi::Value v = given.Get(option);
      if (v.IsUndefined()) {
        return;
      }
      using T = std::decay_t<decltype(to)>;
      if constexpr (std::is_same_v<T, std::vector<std::string>>) {
        to = texts_of(v);
      } else if constexpr (std::is_same_v<T, std::vector<double>>) {
        to = numbers_of<double>(v);
      } else if constexpr (std::is_same_v<T, std::vector<int>>) {
        to = numbers_of<std::int32_t>(v);
      } else {
        set(option, to, v);
      }
    });
    o.new_data = new_data ? &new_data->table : nullptr;
    o.search_in = search_in ? &search_in->table : nullptr;
    const auto out = std::make_shared<bart::Results>();
    // the lambda keeps the tables that the options point to
    return Job::start(
        info.Env(), info[4],
        [=, m = std::move(model)](const bart::ShareDone& report) {
          static_cast<void>(new_data), static_cast<void>(search_in);
          *out = check_by_name(name, m, training ? &training->table : nullptr, o, threads, report);
        },
        [=](Napi::Env env) { return results_of(env, *out); });
  });
}

class Model : public Napi::ObjectWrap<Model> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Model",
                       {InstanceMethod("free", &Model::free), InstanceMethod("check", &Model::check), InstanceMethod("info", &Model::info), InstanceMethod("serialize", &Model::serialize),
                        InstanceMethod("set_labels", &Model::set_labels),
                        InstanceMethod("sigsqs", &Model::sigsqs), InstanceMethod("inclusion_counts", &Model::inclusion_counts),
                        InstanceMethod("inclusion_shares", &Model::inclusion_shares), InstanceMethod("split_probabilities", &Model::split_probabilities),
                        InstanceMethod("split_concentrations", &Model::split_concentrations), InstanceMethod("new_data_warning", &Model::new_data_warning),
                        InstanceMethod("interaction_counts", &Model::interaction_counts), InstanceMethod("convergence", &Model::convergence),
                        InstanceMethod("predict", &Model::predict), InstanceMethod("posterior", &Model::posterior),
                        InstanceMethod("credible_intervals", &Model::credible_intervals), InstanceMethod("prediction_intervals", &Model::prediction_intervals),
                        InstanceMethod("partial_dependence", &Model::partial_dependence), InstanceMethod("tree_shapes", &Model::tree_shapes),
                        InstanceMethod("record", &Model::record), InstanceMethod("summary", &Model::summary),
                        InstanceMethod("summary_values", &Model::summary_values), InstanceMethod("held_out_errors", &Model::held_out_errors), InstanceMethod("check_homoskedasticity", &Model::check_homoskedasticity),
                        InstanceMethod("check_independence", &Model::check_independence), InstanceMethod("check_error_normality", &Model::check_error_normality),
                        InstanceMethod("num_rows", &Model::num_rows), InstanceMethod("convergence_diagnostics", &Model::convergence_diagnostics),
                        InstanceMethod("leaves", &Model::leaves), InstanceMethod("same_leaf", &Model::same_leaf),
                        InstanceMethod("projection_weights", &Model::projection_weights), InstanceMethod("node_table", &Model::node_table),
                        InstanceMethod("tree_illustration", &Model::tree_illustration),
                        InstanceMethod("tree_illustrations_message", &Model::tree_illustrations_message)});
  }
  static Napi::Value make(Napi::Env env, bart::BartModel model) {
    const Napi::Object o = env.GetInstanceData<Classes>()->model.New({});
    Unwrap(o)->model_ = std::move(model);
    return o;
  }
  // The model of an object that DefineClass made; a copy, which shares the trees
  static bart::BartModel of(const Napi::Value& v) { return Unwrap(v.As<Napi::Object>())->model(); }
  explicit Model(const Napi::CallbackInfo& info) : Napi::ObjectWrap<Model>(info) {}

 private:
  std::optional<bart::BartModel> model_;

  // A copy, which shares the trees, so that a running job keeps them when the model is freed
  bart::BartModel model() const {
    if (!model_) {
      throw error_of(Env(), "the model was freed", "INVALID");
    }
    return *model_;
  }

  Napi::Value check(const Napi::CallbackInfo& info) { return check_of(info, model()); }
  Napi::Value free(const Napi::CallbackInfo& info) {
    model_.reset();
    return info.Env().Undefined();
  }
  Napi::Value info(const Napi::CallbackInfo& info) {
    const bart::BartModel m = model();
    const auto out = Napi::Object::New(info.Env());
    out.Set("classification", m.classification());
    out.Set("num_trees", m.num_trees());
    out.Set("num_samples", m.num_samples());
    out.Set("labels", array_of(info.Env(), m.labels()));
    out.Set("features", array_of(info.Env(), m.features()));
    const auto columns = Napi::Array::New(info.Env());
    for (const bart::TrainingColumn& c : m.columns()) {
      const auto column = Napi::Array::New(info.Env(), 2);
      column.Set(0u, c.name);
      column.Set(1u, c.is_factor ? array_of(info.Env(), c.levels) : info.Env().Null());
      columns.Set(columns.Length(), column);
    }
    out.Set("columns", columns);
    return out;
  }
  // ([label of the class whose probability is predicted, the other]), before other threads use the model
  void set_labels(const Napi::CallbackInfo& info) {
    model();
    try {
      model_->set_labels(texts_of(info[0]));
    } catch (const std::invalid_argument& e) {
      throw error_of(info.Env(), e.what(), "INVALID");
    }
  }
  // (version): 0, that which holds all of the model, 2 or 1 (the layout of 2.2) without labels, or 3 with them
  Napi::Value serialize(const Napi::CallbackInfo& info) {
    std::vector<unsigned char> bytes;
    try {
      bytes = model().serialize(info.Length() > 0 && info[0].IsNumber() ? integer(info[0]) : 0);
    } catch (const std::invalid_argument& e) {
      throw error_of(info.Env(), e.what(), "INVALID");
    }
    auto out = Napi::Uint8Array::New(info.Env(), bytes.size());
    std::copy(bytes.begin(), bytes.end(), out.Data());
    return out;
  }
  Napi::Value sigsqs(const Napi::CallbackInfo& info) { return array_of(info.Env(), model().sigsqs()); }
  // (whether trees are counted): the splits on each feature by sample, or the trees that split on it; and their shares over all samples
  Napi::Value inclusion_counts(const Napi::CallbackInfo& info) {
    const bart::BartModel m = model();
    std::vector<std::int32_t> out(m.features().size() * m.num_samples());
    m.inclusion_counts(info[0].ToBoolean(), out.data());
    return array_of(info.Env(), out);
  }
  Napi::Value inclusion_shares(const Napi::CallbackInfo& info) { return array_of(info.Env(), model().inclusion_shares(info[0].ToBoolean())); }
  // The sparse prior's; empty if the model has none
  Napi::Value split_probabilities(const Napi::CallbackInfo& info) { return array_of(info.Env(), model().split_probabilities()); }
  Napi::Value split_concentrations(const Napi::CallbackInfo& info) { return array_of(info.Env(), model().split_concentrations()); }
  // (table, rows): R's warning about features that the training data did not have; "": none
  Napi::Value new_data_warning(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return Napi::String::New(info.Env(), model().new_data_warning(Data(info[0], integer(info[1])).table)); });
  }
  Napi::Value interaction_counts(const Napi::CallbackInfo& info) {
    const bart::BartModel m = model();
    std::vector<std::int32_t> out(m.features().size() * m.features().size());
    m.interaction_counts(out.data());
    return array_of(info.Env(), out);
  }
  // (labels, probRule): R's summary() text for this engine's version; labels: [] or the names of the levels coded 1 and 0
  Napi::Value summary(const Napi::CallbackInfo& info) {
    try {
      return Napi::String::New(info.Env(), model().summary(BART_VERSION, texts_of(info[0]), info[1].As<Napi::Number>().DoubleValue()));
    } catch (const std::invalid_argument& e) {
      throw error_of(info.Env(), e.what(), "INVALID");
    }
  }
  Napi::Value num_rows(const Napi::CallbackInfo& info) { return Napi::Number::New(info.Env(), model().num_rows()); }
  // (probRule): the numbers of the list that R's summary() returns
  Napi::Value summary_values(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return results_of(info.Env(), model().summary_values(number(info[0]))); });
  }
  // (table, rows, y, threads, probRule): the held-out errors of R's summary() with new_data and new_y
  Napi::Value held_out_errors(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const std::vector<double> y = responses_of<double>(info[2], integer(info[1]));
      return results_of(info.Env(), model().held_out_errors(Data(info[0], integer(info[1])).table, y.data(), number(info[4]), integer(info[3])));
    });
  }
  // (training table, rows, threads, onProgress, { tests, num_folds, num_permutations, num_trees, seed }): R's check_assumption_homoskedasticity()
  Napi::Value check_homoskedasticity(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const auto data = std::make_shared<Data>(info[0], integer(info[1]));
      const int threads = integer(info[2]);
      const auto given = info[4].As<Napi::Object>();
      bart::HomoskedasticityOptions o;
      set_check_options(o, given);
      set("num_folds", o.num_folds, given.Get("num_folds"));
      const auto out = std::make_shared<bart::Results>();
      return Job::start(
          info.Env(), info[3], [=, m = model()](const bart::ShareDone& report) { *out = m.check_homoskedasticity(data->table, o, threads, report); },
          [=](Napi::Env env) { return results_of(env, *out); });
    });
  }
  // (threads, onProgress, { order, group, coordinates, num_coordinates, tests, max_lag, k_neighbors, num_permutations, bart_permutations, num_trees, seed }), with empty
  // arrays for the structures that are not given: R's check_assumption_independence()
  Napi::Value check_independence(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const int threads = integer(info[0]);
      const auto given = info[2].As<Napi::Object>();
      bart::IndependenceOptions o;
      set_check_options(o, given);
      o.order = numbers_of<double>(given.Get("order"));
      o.group = numbers_of<std::int32_t>(given.Get("group"));
      o.coordinates = numbers_of<double>(given.Get("coordinates"));
      set("num_coordinates", o.num_coordinates, given.Get("num_coordinates"));
      set("max_lag", o.max_lag, given.Get("max_lag"));
      set("k_neighbors", o.k_neighbors, given.Get("k_neighbors"));
      set("bart_permutations", o.bart_permutations, given.Get("bart_permutations"));
      const auto out = std::make_shared<bart::Results>();
      return Job::start(
          info.Env(), info[1], [=, m = model()](const bart::ShareDone& report) { *out = m.check_independence(o, threads, report); },
          [=](Napi::Env env) { return results_of(env, *out); });
    });
  }
  Napi::Value check_error_normality(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return results_of(info.Env(), model().check_error_normality()); });
  }
  Napi::Value convergence(const Napi::CallbackInfo& info) {
    const bart::Convergence c = model().convergence();
    return array_of(info.Env(), std::vector<double>{c.rhat, c.ess_bulk, c.ess_tail});
  }

  // (sample, from 0): the picture of its trees as a PNG file; and the line that R prints before it draws all of them
  Napi::Value tree_illustration(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const std::vector<std::uint8_t> file = bart::plot::tree_illustration(model(), integer(info[0]));
      auto out = Napi::Uint8Array::New(info.Env(), file.size());
      std::copy(file.begin(), file.end(), out.Data());
      return out;
    });
  }
  Napi::Value tree_illustrations_message(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), bart::plot::tree_illustrations_message(model())); }
  // [depths, numbers of nodes], each num_samples x num_trees
  Napi::Value tree_shapes(const Napi::CallbackInfo& info) {
    const bart::BartModel m = model();
    std::vector<std::int32_t> depths(static_cast<std::size_t>(m.num_samples()) * m.num_trees()), num_nodes(depths.size());
    m.tree_shapes(depths.data(), num_nodes.data());
    const auto out = Napi::Array::New(info.Env(), 2);
    out.Set(0u, array_of(info.Env(), depths));
    out.Set(1u, array_of(info.Env(), num_nodes));
    return out;
  }
  // The record of the sampler; its arrays are empty if the model has none
  Napi::Value record(const Napi::CallbackInfo& info) {
    const bart::BartModel m = model();
    const std::size_t size = m.num_iterations() == 0 ? 0 : static_cast<std::size_t>(m.num_iterations() + 1) * m.num_chains();
    std::vector<double> sigsqs(m.classification() ? 0 : size), acceptance(size);
    if (!sigsqs.empty()) {
      m.sigsq_record(sigsqs.data());
    }
    if (!acceptance.empty()) {
      m.acceptance_record(acceptance.data());
    }
    const auto out = Napi::Object::New(info.Env());
    out.Set("num_iterations", m.num_iterations());
    out.Set("num_chains", m.num_chains());
    out.Set("num_burn_in", m.num_burn_in());
    out.Set("thin", m.thin());
    out.Set("sigsqs", array_of(info.Env(), sigsqs));
    out.Set("acceptance", array_of(info.Env(), acceptance));
    return out;
  }

  // A job that gets size_per_row numbers per row of the table (argument 0, its rows argument 1) from f(model, table, where)
  template <class F>
  Napi::Value fill(const Napi::CallbackInfo& info, std::size_t size_per_row, F f) {
    const int num_rows = integer(info[1]);
    const auto data = std::make_shared<Data>(info[0], num_rows);
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          out->resize(size_per_row * num_rows);
          f(m, data->table, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }

  // (table, rows, threads, summarize_posterior_via)
  Napi::Value predict(const Napi::CallbackInfo& info) {
    return fill(info, 1, [threads = integer(info[2]), via = info[3].ToString().Utf8Value()](const bart::BartModel& m, const bart::Table& t, double* to) {
      m.predict(t, threads, to, bart::summarize_posterior_via_of(via));
    });
  }
  Napi::Value posterior(const Napi::CallbackInfo& info) {
    return fill(info, model().num_samples(),
                [threads = integer(info[2])](const bart::BartModel& m, const bart::Table& t, double* to) { m.posterior(t, threads, to); });
  }
  // (table, rows, threads, conf_level)
  Napi::Value credible_intervals(const Napi::CallbackInfo& info) {
    return fill(info, 2, [threads = integer(info[2]), conf_level = number(info[3])](const bart::BartModel& m, const bart::Table& t, double* to) {
      m.credible_intervals(t, conf_level, threads, to);
    });
  }
  // (table, rows, threads, conf_level, number of draws per row)
  Napi::Value prediction_intervals(const Napi::CallbackInfo& info) {
    return fill(info, 2,
                [threads = integer(info[2]), conf_level = number(info[3]), draws = integer(info[4])](const bart::BartModel& m, const bart::Table& t, double* to) {
                  m.prediction_intervals(t, conf_level, draws, threads, to);
                });
  }
  // (table, rows, threads, feature, values)
  Napi::Value partial_dependence(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model(), threads = integer(info[2]), feature = integer(info[3]), values = numbers_of<double>(info[4])](const bart::ShareDone&) {
          out->resize(values.size() * m.num_samples());
          m.partial_dependence(data->table, feature, values, threads, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }

  // (training table or null, rows, num_rows, rows to check (from 1), rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold, threads): R's
  // bart_machine_convergence_diagnostics() as results
  Napi::Value convergence_diagnostics(const Napi::CallbackInfo& info) {
    const auto data = optional_data(info[0], info[1]);
    const bart::ConvergenceOptions o = convergence_options_of(info);
    const int threads = integer(info[8]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) { *out = m.convergence_diagnostics(data ? &data->table : nullptr, o, threads); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  // (table, rows): the leaf of every row in every tree, rows x num_samples x num_trees
  Napi::Value leaves(const Napi::CallbackInfo& info) {
    const int rows = integer(info[1]);
    const auto data = std::make_shared<Data>(info[0], rows);
    const auto out = std::make_shared<std::vector<std::int32_t>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          out->resize(static_cast<std::size_t>(rows) * m.num_samples() * m.num_trees());
          m.leaves(data->table, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }
  // (training table, rows, new table or null, rows): R's node_prediction_training_data_indices(), new rows x num_samples x num_trees x training rows
  Napi::Value same_leaf(const Napi::CallbackInfo& info) {
    const int training_rows = integer(info[1]);
    const auto training = std::make_shared<Data>(info[0], training_rows);
    const auto other = optional_data(info[2], info[3]);
    const auto out = std::make_shared<std::vector<std::uint8_t>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          const std::size_t n = other ? other->table.num_rows : training_rows;
          out->resize(n * m.num_samples() * m.num_trees() * training_rows);
          m.same_leaf(training->table, other ? &other->table : nullptr, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }
  // (training table, rows, new table or null, rows, threads, training response or null): R's get_projection_weights(), new rows x training rows; with
  // the response, those of regression_kludge = TRUE
  Napi::Value projection_weights(const Napi::CallbackInfo& info) {
    const int training_rows = integer(info[1]);
    const auto training = std::make_shared<Data>(info[0], training_rows);
    const auto other = optional_data(info[2], info[3]);
    const int threads = integer(info[4]);
    const bool scaled = !info[5].IsNull() && !info[5].IsUndefined();
    const std::vector<double> y = scaled ? numbers_of<double>(info[5]) : std::vector<double>();
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          if (scaled && y.size() != static_cast<std::size_t>(training_rows)) {
            throw std::invalid_argument("the response must have an element per row of the training data");
          }
          out->resize(static_cast<std::size_t>(other ? other->table.num_rows : training_rows) * training_rows);
          const bart::Table* at = other ? &other->table : nullptr;
          if (scaled) {
            m.scaled_projection_weights(training->table, y.data(), at, threads, out->data());
          } else {
            m.projection_weights(training->table, at, threads, out->data());
          }
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }
  // (training table or null, rows, sample from 0): R's extract_raw_node_data(), the columns of bart::NodeTable by name
  Napi::Value node_table(const Napi::CallbackInfo& info) {
    const auto training = optional_data(info[0], info[1]);
    const int sample = integer(info[2]);
    const auto out = std::make_shared<bart::NodeTable>();
    return Job::start(
        info.Env(), info.Env().Null(), [=, m = model()](const bart::ShareDone&) { *out = m.node_table(training ? &training->table : nullptr, sample); },
        [=](Napi::Env env) {
          const auto t = Napi::Object::New(env);
          const auto put = [&](const char* name, const std::vector<double>& v) { t.Set(name, array_of(env, v)); };
          put("tree", out->tree);
          put("node", out->node);
          put("depth", out->depth);
          put("is_leaf", out->is_leaf);
          put("left", out->left);
          put("split_feature", out->split_feature);
          put("split_value", out->split_value);
          put("missing_right", out->missing_right);
          put("leaf_value", out->leaf_value);
          put("num_records", out->num_records);
          put("y_avg", out->y_avg);
          put("posterior_mean", out->posterior_mean);
          put("posterior_variance", out->posterior_variance);
          return Napi::Value(t);
        });
  }
};

// What the functions that build models are given first: (table, y, classification, options, threads, onProgress, ...)
// ---- The models built on the existing fits (bart_wrapper_models.hpp). Results go to JavaScript as [name, Int32Array of dimensions, Float64Array],
// and a column of texts of the checks of models with an array of strings in the place of the numbers.

Napi::Value results_of(Napi::Env env, const bart::Results& r) {
  const auto out = Napi::Array::New(env, r.size());
  for (std::size_t i = 0; i < r.size(); i++) {
    const auto entry = Napi::Array::New(env, 3);
    entry.Set(0u, r[i].name);
    entry.Set(1u, array_of(env, std::vector<std::int32_t>(r[i].dim.begin(), r[i].dim.end())));
    entry.Set(2u, r[i].texts.empty() ? array_of(env, r[i].values) : array_of(env, r[i].texts));
    out.Set(static_cast<std::uint32_t>(i), entry);
  }
  return out;
}

// The options of bart_wrapper_options by their names in C; those that are not there keep their defaults
template <class O>
O wrapper_options_of(const Napi::Value& v, const Napi::Value& w) {
  O o;
  static_cast<bart::FitOptions&>(o) = options_of(v, false);
  const auto given = w.As<Napi::Object>();
  const auto take = [&](const char* name, auto& to) {
    if (!given.Has(name)) {
      return;
    }
    using T = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<T, std::vector<double>>) {
      to = numbers_of<double>(given.Get(name));
    } else if constexpr (std::is_same_v<T, std::string>) {
      to = given.Get(name).ToString().Utf8Value();
    } else {
      set(name, to, given.Get(name));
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

Napi::Value default_wrapper_options(const Napi::CallbackInfo& info) {
  const bart::CausalFitOptions c;
  const bart::EventFitOptions e;
  const bart::HurdleFitOptions h;
  const auto out = Napi::Object::New(info.Env());
  out.Set("conf_level", c.conf_level);
  out.Set("added_weights", info.Env().Null());
  out.Set("binary", c.binary);
  out.Set("propensity", static_cast<int>(c.propensity));
  out.Set("propensity_scores", info.Env().Null());
  out.Set("overlap_chisq", c.overlap_chisq);
  out.Set("overlap_cut", c.overlap_cut);
  out.Set("exclude_flagged", c.exclude_flagged);
  out.Set("event_level", c.event_level);
  out.Set("sparse_covariates_only", c.sparse_covariates_only);
  out.Set("num_time_points", e.num_time_points);
  out.Set("log_transform", h.log_transform);
  const bart::CountFitOptions n;
  out.Set("negative_binomial", n.negative_binomial);
  out.Set("exposure", info.Env().Null());
  out.Set("prior_sd", n.prior_sd);
  out.Set("dispersion_prior_a", n.dispersion_prior_a);
  out.Set("dispersion_prior_b", n.dispersion_prior_b);
  return out;
}

// Event histories, copied
struct Histories {
  std::vector<std::int32_t> offsets;
  std::vector<double> times, end_time;
  bart::EventHistories view;
  Histories(const Napi::Value& o, const Napi::Value& t, const Napi::Value& e, int num_rows)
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

class Wrapper : public Napi::ObjectWrap<Wrapper> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Wrapper",
                       {InstanceMethod("free", &Wrapper::free), InstanceMethod("check", &Wrapper::check), InstanceMethod("info", &Wrapper::info), InstanceMethod("serialize", &Wrapper::serialize),
                        InstanceMethod("summary", &Wrapper::summary), InstanceMethod("summary_text", &Wrapper::summary_text),
                        InstanceMethod("fit_results", &Wrapper::fit_results), InstanceMethod("new_data_warning", &Wrapper::new_data_warning),
                        InstanceMethod("fit_warning", &Wrapper::fit_warning),
                        InstanceMethod("causal_effects", &Wrapper::causal_effects), InstanceMethod("event_curves", &Wrapper::event_curves),
                        InstanceMethod("hazard_ratio", &Wrapper::hazard_ratio), InstanceMethod("recurrent", &Wrapper::recurrent),
                        InstanceMethod("hurdle", &Wrapper::hurdle), InstanceMethod("count", &Wrapper::count)});
  }
  static Napi::Value make(Napi::Env env, bart::WrapperModel model) {
    const Napi::Object o = env.GetInstanceData<Classes>()->wrapper.New({});
    Unwrap(o)->model_ = std::move(model);
    return o;
  }
  explicit Wrapper(const Napi::CallbackInfo& info) : Napi::ObjectWrap<Wrapper>(info) {}

 private:
  std::optional<bart::WrapperModel> model_;

  bart::WrapperModel model() const {
    if (!model_) {
      throw error_of(Env(), "the model was freed", "INVALID");
    }
    return *model_;
  }
  Napi::Value check(const Napi::CallbackInfo& info) { return check_of(info, model()); }
  Napi::Value free(const Napi::CallbackInfo& info) {
    model_.reset();
    return info.Env().Undefined();
  }
  Napi::Value info(const Napi::CallbackInfo& info) {
    const bart::WrapperModel m = model();
    const Napi::Env env = info.Env();
    const auto out = Napi::Object::New(env);
    out.Set("kind", m.kind());
    out.Set("kind_name", bart::kind_name(m.kind()));
    out.Set("features", array_of(env, m.features()));
    out.Set("use_missing_data", m.use_missing_data());
    out.Set("event_level", m.event_level());
    const std::vector<std::string> roles = m.roles();
    out.Set("roles", array_of(env, roles));
    std::vector<std::int32_t> trees;
    for (const std::string& role : roles) {
      trees.push_back(m.num_trees(role));
    }
    out.Set("num_trees", array_of(env, trees));
    out.Set("num_samples", m.num_samples());
    const auto columns = Napi::Array::New(env);
    for (const bart::TrainingColumn& c : m.columns()) {
      const auto column = Napi::Array::New(env, 2);
      column.Set(0u, c.name);
      column.Set(1u, c.is_factor ? array_of(env, c.levels) : env.Null());
      columns.Set(columns.Length(), column);
    }
    out.Set("columns", columns);
    return out;
  }
  Napi::Value serialize(const Napi::CallbackInfo& info) {
    const std::vector<unsigned char> bytes = model().serialize();
    auto out = Napi::Uint8Array::New(info.Env(), bytes.size());
    std::copy(bytes.begin(), bytes.end(), out.Data());
    return out;
  }
  Napi::Value summary(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().summary()); }
  // R's print() of the model
  Napi::Value summary_text(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), model().summary_text()); }
  Napi::Value fit_warning(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), model().fit_warning()); }
  Napi::Value fit_results(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().fit_results()); }

  // (table, rows): as the Model's
  Napi::Value new_data_warning(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return Napi::String::New(info.Env(), model().new_data_warning(Data(info[0], integer(info[1])).table)); });
  }

  // A job whose work f(model) gives the results
  template <class F>
  Napi::Value job(const Napi::CallbackInfo& info, F f) {
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(), [=, m = model()](const bart::ShareDone&) { *out = f(m); }, [=](Napi::Env env) { return results_of(env, *out); });
  }

  // (table, rows, threads, scores or null, conf_level)
  Napi::Value causal_effects(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]);
    const auto scores = std::make_shared<std::optional<std::vector<double>>>();
    if (!info[3].IsNull() && !info[3].IsUndefined()) {
      *scores = numbers_of<double>(info[3]);
    }
    const double conf_level = number(info[4]);
    return job(info, [=](const bart::WrapperModel& m) {
      if (*scores && (*scores)->size() != static_cast<std::size_t>(data->table.num_rows)) {
        throw std::invalid_argument("there must be one propensity score per row");
      }
      return m.causal_effects(data->table, *scores ? (*scores)->data() : nullptr, conf_level, threads);
    });
  }
  // (table, rows, threads, horizon, conf_level)
  Napi::Value event_curves(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]);
    const double horizon = number(info[3]), conf_level = number(info[4]);
    return job(info, [=](const bart::WrapperModel& m) { return m.event_curves(data->table, horizon, conf_level, threads); });
  }
  // (table 1, rows 1, table 0, rows 0, threads, event, conf_level)
  Napi::Value hazard_ratio(const Napi::CallbackInfo& info) {
    const auto one = std::make_shared<Data>(info[0], integer(info[1]));
    const auto zero = std::make_shared<Data>(info[2], integer(info[3]));
    const int threads = integer(info[4]), event = integer(info[5]);
    const double conf_level = number(info[6]);
    return job(info, [=](const bart::WrapperModel& m) { return m.hazard_ratio(one->table, zero->table, event, conf_level, threads); });
  }
  // (table, rows, threads, offsets, times, end times, conf_level)
  Napi::Value recurrent(const Napi::CallbackInfo& info) {
    const int rows = integer(info[1]);
    const auto data = std::make_shared<Data>(info[0], rows);
    const int threads = integer(info[2]);
    try {
      const auto h = std::make_shared<Histories>(info[3], info[4], info[5], rows);
      const double conf_level = number(info[6]);
      return job(info, [=](const bart::WrapperModel& m) { return m.recurrent(data->table, h->view, conf_level, threads); });
    } catch (const std::invalid_argument& e) {
      throw error_of(info.Env(), e.what(), "INVALID");
    }
  }
  // (table, rows, threads, conf_level, seed or null, keep draws)
  Napi::Value hurdle(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]);
    const double conf_level = number(info[3]);
    std::optional<std::int32_t> seed;
    if (!info[4].IsNull() && !info[4].IsUndefined()) {
      seed = integer(info[4]);
    }
    const bool keep = info[5].ToBoolean();
    return job(info, [=](const bart::WrapperModel& m) { return m.hurdle(data->table, conf_level, seed ? &*seed : nullptr, keep, threads); });
  }
  // (table, rows, threads, exposure or null, conf_level, keep draws)
  Napi::Value count(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]);
    const auto exposure = std::make_shared<std::optional<std::vector<double>>>();
    if (!info[3].IsNull() && !info[3].IsUndefined()) {
      *exposure = numbers_of<double>(info[3]);
    }
    const double conf_level = number(info[4]);
    const bool keep = info[5].ToBoolean();
    return job(info, [=](const bart::WrapperModel& m) {
      if (*exposure && (*exposure)->size() != static_cast<std::size_t>(data->table.num_rows)) {
        throw std::invalid_argument("there must be one exposure per row");
      }
      return m.count(data->table, *exposure ? (*exposure)->data() : nullptr, conf_level, keep, threads);
    });
  }
};

// ---- Multiclass classification (bart::Multiclass)

bart::MulticlassFitOptions multiclass_options_of(const Napi::Value& v, const Napi::Value& m) {
  bart::MulticlassFitOptions o;
  static_cast<bart::FitOptions&>(o) = options_of(v, false);
  const auto given = m.As<Napi::Object>();
  if (given.Has("method")) {
    int method = 0;
    set("method", method, given.Get("method"));
    o.method = static_cast<bart::MulticlassType>(method);
  }
  if (given.Has("class_order")) o.class_order = numbers_of<std::int32_t>(given.Get("class_order"));
  if (given.Has("reference_class")) set("reference_class", o.reference_class, given.Get("reference_class"));
  if (given.Has("gamma_variance")) set("gamma_variance", o.gamma_variance, given.Get("gamma_variance"));
  if (given.Has("phi_df")) set("phi_df", o.phi_df, given.Get("phi_df"));
  if (given.Has("phi_scale")) set("phi_scale", o.phi_scale, given.Get("phi_scale"));
  if (given.Has("num_mc")) set("num_mc", o.num_mc, given.Get("num_mc"));
  return o;
}

class MulticlassModel : public Napi::ObjectWrap<MulticlassModel> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Multiclass",
                       {InstanceMethod("free", &MulticlassModel::free), InstanceMethod("check", &MulticlassModel::check), InstanceMethod("info", &MulticlassModel::info),
                        InstanceMethod("serialize", &MulticlassModel::serialize), InstanceMethod("summary", &MulticlassModel::summary),
                        InstanceMethod("summary_values", &MulticlassModel::summary_values), InstanceMethod("held_out_errors", &MulticlassModel::held_out_errors),
                        InstanceMethod("fit_results", &MulticlassModel::fit_results),
                        InstanceMethod("covariances", &MulticlassModel::covariances), InstanceMethod("probabilities", &MulticlassModel::probabilities),
                        InstanceMethod("credible_intervals", &MulticlassModel::credible_intervals),
                        InstanceMethod("partial_dependence", &MulticlassModel::partial_dependence), InstanceMethod("inclusion", &MulticlassModel::inclusion),
                        InstanceMethod("new_data_warning", &MulticlassModel::new_data_warning),
                        InstanceMethod("convergence_diagnostics", &MulticlassModel::convergence_diagnostics),
                        InstanceMethod("convergence_text", &MulticlassModel::convergence_text)});
  }
  static Napi::Value make(Napi::Env env, bart::Multiclass model) {
    const Napi::Object o = env.GetInstanceData<Classes>()->multiclass.New({});
    Unwrap(o)->model_ = std::move(model);
    return o;
  }
  explicit MulticlassModel(const Napi::CallbackInfo& info) : Napi::ObjectWrap<MulticlassModel>(info) {}

 private:
  std::optional<bart::Multiclass> model_;

  bart::Multiclass model() const {
    if (!model_) {
      throw error_of(Env(), "the model was freed", "INVALID");
    }
    return *model_;
  }
  Napi::Value check(const Napi::CallbackInfo& info) { return check_of(info, model()); }
  Napi::Value free(const Napi::CallbackInfo& info) {
    model_.reset();
    return info.Env().Undefined();
  }
  Napi::Value info(const Napi::CallbackInfo& info) {
    const bart::Multiclass m = model();
    const Napi::Env env = info.Env();
    const auto out = Napi::Object::New(env);
    out.Set("kind", m.kind());
    out.Set("kind_name", bart::kind_name(m.kind()));
    out.Set("method", static_cast<int>(m.method()));
    out.Set("class_labels", array_of(env, m.class_labels()));
    out.Set("num_classes", m.num_classes());
    out.Set("num_samples", m.num_samples());
    out.Set("num_trees", m.num_trees());
    out.Set("features", array_of(env, m.features()));
    const std::vector<int> order = m.class_order();
    out.Set("class_order", array_of(env, std::vector<std::int32_t>(order.begin(), order.end())));
    out.Set("reference_class", m.reference_class());
    const auto columns = Napi::Array::New(env);
    for (const bart::TrainingColumn& c : m.columns()) {
      const auto column = Napi::Array::New(env, 2);
      column.Set(0u, c.name);
      column.Set(1u, c.is_factor ? array_of(env, c.levels) : env.Null());
      columns.Set(columns.Length(), column);
    }
    out.Set("columns", columns);
    return out;
  }
  Napi::Value serialize(const Napi::CallbackInfo& info) {
    const std::vector<unsigned char> bytes = model().serialize();
    auto out = Napi::Uint8Array::New(info.Env(), bytes.size());
    std::copy(bytes.begin(), bytes.end(), out.Data());
    return out;
  }
  // R's summary() text for this engine's version
  Napi::Value summary(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), model().summary(BART_VERSION)); }
  Napi::Value summary_values(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().summary_values()); }
  // (table, rows, y, threads): as the Model's
  Napi::Value held_out_errors(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const std::vector<std::int32_t> y = responses_of<std::int32_t>(info[2], integer(info[1]));
      return results_of(info.Env(), model().held_out_errors(Data(info[0], integer(info[1])).table, y.data(), integer(info[3])));
    });
  }
  Napi::Value fit_results(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().fit_results()); }
  Napi::Value covariances(const Napi::CallbackInfo& info) { return array_of(info.Env(), model().covariances()); }
  // (table, rows): as the Model's
  Napi::Value new_data_warning(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return Napi::String::New(info.Env(), model().new_data_warning(Data(info[0], integer(info[1])).table)); });
  }
  // As the Model's, with the class of every quantity
  Napi::Value convergence_diagnostics(const Napi::CallbackInfo& info) {
    const auto data = optional_data(info[0], info[1]);
    const bart::ConvergenceOptions o = convergence_options_of(info);
    const int threads = integer(info[8]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) { *out = m.convergence_diagnostics(data ? &data->table : nullptr, o, threads); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  // (results, max_rows_shown): R's print() of them
  Napi::Value convergence_text(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return Napi::String::New(info.Env(), model().convergence_text(results_from(info[0]), integer(info[1]))); });
  }
  // (table, rows, threads, with draws): [mean n x K, draws n x S x K or null]
  Napi::Value probabilities(const Napi::CallbackInfo& info) {
    const int rows = integer(info[1]);
    const auto data = std::make_shared<Data>(info[0], rows);
    const int threads = integer(info[2]);
    const bool with_draws = info[3].ToBoolean();
    const auto mean = std::make_shared<std::vector<double>>(), draws = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          mean->resize(static_cast<std::size_t>(rows) * m.num_classes());
          if (with_draws) draws->resize(mean->size() * m.num_samples());
          m.probabilities(data->table, threads, mean->data(), with_draws ? draws->data() : nullptr);
        },
        [=](Napi::Env env) {
          const auto out = Napi::Array::New(env, 2);
          out.Set(0u, array_of(env, *mean));
          out.Set(1u, with_draws ? array_of(env, *draws) : env.Null());
          return out;
        });
  }
  // (table, rows, threads, conf_level): n x 2 x K
  Napi::Value credible_intervals(const Napi::CallbackInfo& info) {
    const int rows = integer(info[1]);
    const auto data = std::make_shared<Data>(info[0], rows);
    const int threads = integer(info[2]);
    const double conf_level = number(info[3]);
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          out->resize(static_cast<std::size_t>(rows) * 2 * m.num_classes());
          m.credible_intervals(data->table, conf_level, threads, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }
  // (table, rows, threads, feature, values): values x S x K
  Napi::Value partial_dependence(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model(), threads = integer(info[2]), feature = integer(info[3]), values = numbers_of<double>(info[4])](const bart::ShareDone&) {
          out->resize(values.size() * m.num_samples() * m.num_classes());
          m.partial_dependence(data->table, feature, values, threads, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  }
  // (count trees)
  Napi::Value inclusion(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return results_of(info.Env(), model().inclusion(info[0].ToBoolean().Value())); });
  }
};

// ---- Models whose sampler does more than the trees, and Bayesian causal forests (bart_extended_models.hpp)

Napi::Value columns_of(Napi::Env env, const std::vector<bart::TrainingColumn>& given) {
  const auto columns = Napi::Array::New(env);
  for (const bart::TrainingColumn& c : given) {
    const auto column = Napi::Array::New(env, 2);
    column.Set(0u, c.name);
    column.Set(1u, c.is_factor ? array_of(env, c.levels) : env.Null());
    columns.Set(columns.Length(), column);
  }
  return columns;
}

Napi::Value bytes_of(Napi::Env env, const std::vector<unsigned char>& bytes) {
  auto out = Napi::Uint8Array::New(env, bytes.size());
  std::copy(bytes.begin(), bytes.end(), out.Data());
  return out;
}

bart::ExtendedFitOptions extended_options_of(const Napi::Value& v, const Napi::Value& e, bool classification) {
  bart::ExtendedFitOptions o;
  o.classification = classification;
  set_options(o, v);
  const auto given = e.As<Napi::Object>();
  if (given.Has("linear_covariates")) o.linear_covariates = texts_of(given.Get("linear_covariates"));
  if (given.Has("random_intercepts")) o.random_intercepts = given.Get("random_intercepts").ToString().Utf8Value();
  if (given.Has("y_upper")) o.y_upper = numbers_of<double>(given.Get("y_upper"));
  if (given.Has("heteroskedastic")) set("heteroskedastic", o.heteroskedastic, given.Get("heteroskedastic"));
  if (given.Has("num_variance_trees")) set("num_variance_trees", o.num_variance_trees, given.Get("num_variance_trees"));
  if (given.Has("variance_prior_sd")) set("variance_prior_sd", o.variance_prior_sd, given.Get("variance_prior_sd"));
  if (given.Has("ordinal_link")) set("ordinal_link", o.ordinal_link, given.Get("ordinal_link"));
  if (given.Has("labels")) o.labels = texts_of(given.Get("labels"));
  if (given.Has("prob_rule")) set("prob_rule", o.prob_rule, given.Get("prob_rule"));
  return o;
}

bart::BcfFitOptions bcf_options_of(const Napi::Value& v, const Napi::Value& b) {
  bart::BcfFitOptions o;
  set_options(o, v);
  const auto given = b.As<Napi::Object>();
  if (given.Has("num_effect_trees")) set("num_effect_trees", o.num_effect_trees, given.Get("num_effect_trees"));
  if (given.Has("effect_alpha")) set("effect_alpha", o.effect_alpha, given.Get("effect_alpha"));
  if (given.Has("effect_beta")) set("effect_beta", o.effect_beta, given.Get("effect_beta"));
  if (given.Has("effect_k")) set("effect_k", o.effect_k, given.Get("effect_k"));
  if (given.Has("propensity_scores")) o.propensity_scores = numbers_of<double>(given.Get("propensity_scores"));
  if (given.Has("overlap_chisq")) set("overlap_chisq", o.overlap_chisq, given.Get("overlap_chisq"));
  if (given.Has("overlap_cut")) set("overlap_cut", o.overlap_cut, given.Get("overlap_cut"));
  if (given.Has("exclude_flagged")) set("exclude_flagged", o.exclude_flagged, given.Get("exclude_flagged"));
  if (given.Has("conf_level")) set("conf_level", o.conf_level, given.Get("conf_level"));
  if (given.Has("impute")) set("impute", o.impute, given.Get("impute"));
  return o;
}

class Extended : public Napi::ObjectWrap<Extended> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Extended",
                       {InstanceMethod("free", &Extended::free), InstanceMethod("check", &Extended::check), InstanceMethod("info", &Extended::info), InstanceMethod("serialize", &Extended::serialize),
                        InstanceMethod("trees", &Extended::trees), InstanceMethod("predict", &Extended::predict),
                        InstanceMethod("aft_survival", &Extended::aft_survival), InstanceMethod("linear_part", &Extended::linear_part),
                        InstanceMethod("convergence_diagnostics", &Extended::convergence_diagnostics),
                        InstanceMethod("cutpoints", &Extended::cutpoints), InstanceMethod("fit_results", &Extended::fit_results),
                        InstanceMethod("error_density", &Extended::error_density),
                        InstanceMethod("summary", &Extended::summary), InstanceMethod("summary_values", &Extended::summary_values), InstanceMethod("held_out_errors", &Extended::held_out_errors),
                        InstanceMethod("new_data_warning", &Extended::new_data_warning),
                        InstanceMethod("partial_dependence", &Extended::partial_dependence)});
  }
  static Napi::Value make(Napi::Env env, bart::ExtendedModel model) {
    const Napi::Object o = env.GetInstanceData<Classes>()->extended.New({});
    Unwrap(o)->model_ = std::move(model);
    return o;
  }
  explicit Extended(const Napi::CallbackInfo& info) : Napi::ObjectWrap<Extended>(info) {}

 private:
  std::optional<bart::ExtendedModel> model_;

  bart::ExtendedModel model() const {
    if (!model_) {
      throw error_of(Env(), "the model was freed", "INVALID");
    }
    return *model_;
  }
  Napi::Value check(const Napi::CallbackInfo& info) { return check_of(info, model()); }
  Napi::Value free(const Napi::CallbackInfo& info) {
    model_.reset();
    return info.Env().Undefined();
  }
  Napi::Value info(const Napi::CallbackInfo& info) {
    const bart::ExtendedModel m = model();
    const Napi::Env env = info.Env();
    const auto out = Napi::Object::New(env);
    out.Set("kind_name", bart::kind_name(m.kind()));
    out.Set("classification", m.classification());
    out.Set("ordinal", m.ordinal());
    out.Set("censored", m.censored());
    out.Set("heteroskedastic", m.heteroskedastic());
    out.Set("log_response", m.log_response());
    out.Set("quantile", m.quantile());
    out.Set("nonparametric_errors", m.nonparametric_errors());
    out.Set("num_samples", m.num_samples());
    out.Set("labels", array_of(env, m.labels()));
    out.Set("linear_covariates", array_of(env, m.linear_covariates()));
    out.Set("random_intercepts", m.random_intercepts());
    out.Set("groups", array_of(env, m.groups()));
    return out;
  }
  Napi::Value serialize(const Napi::CallbackInfo& info) { return bytes_of(info.Env(), model().serialize()); }
  Napi::Value trees(const Napi::CallbackInfo& info) { return Model::make(info.Env(), model().trees()); }
  // (table, rows, threads, conf_level, whether the draws are kept, summarize_posterior_via)
  Napi::Value predict(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]);
    const double conf_level = number(info[3]);
    const bool keep = info[4].ToBoolean();
    const std::string via = info[5].ToString().Utf8Value();
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) { *out = m.predict(data->table, conf_level, keep, threads, bart::summarize_posterior_via_of(via)); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  // (table, rows, threads, feature, values): of an ordinal model
  Napi::Value partial_dependence(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]), feature = integer(info[3]);
    const std::vector<double> values = numbers_of<double>(info[4]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(), [=, m = model()](const bart::ShareDone&) { *out = m.partial_dependence(data->table, feature, values, threads); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  // (table, rows, threads, times, whether the response is the logarithm of the time, horizon, conf_level, whether the draws are kept)
  Napi::Value aft_survival(const Napi::CallbackInfo& info) {
    const auto data = std::make_shared<Data>(info[0], integer(info[1]));
    const int threads = integer(info[2]);
    const std::vector<double> times = numbers_of<double>(info[3]);
    const bool log_scale = info[4].ToBoolean(), keep = info[7].ToBoolean();
    const double horizon = number(info[5]), conf_level = number(info[6]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) { *out = m.aft_survival(data->table, times, log_scale, horizon, conf_level, keep, threads); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  // As the Model's, with f(x) of the whole model; convergence_text prints them
  Napi::Value convergence_diagnostics(const Napi::CallbackInfo& info) {
    const auto data = optional_data(info[0], info[1]);
    const bart::ConvergenceOptions o = convergence_options_of(info);
    const int threads = integer(info[8]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) { *out = m.convergence_diagnostics(data ? &data->table : nullptr, o, threads); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  Napi::Value linear_part(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return results_of(info.Env(), model().linear_part()); });
  }
  // (threads, grid, conf_level)
  Napi::Value error_density(const Napi::CallbackInfo& info) {
    const int threads = integer(info[0]);
    const std::vector<double> grid = numbers_of<double>(info[1]);
    const double conf_level = number(info[2]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(), [=, m = model()](const bart::ShareDone&) { *out = m.error_density(grid, conf_level, threads); },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  Napi::Value cutpoints(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return results_of(info.Env(), model().cutpoints()); });
  }
  Napi::Value fit_results(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().fit_results()); }
  Napi::Value summary(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), model().summary(BART_VERSION)); }
  Napi::Value summary_values(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().summary_values()); }
  // (table, rows, y, threads): as the Model's
  Napi::Value held_out_errors(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const std::vector<double> y = responses_of<double>(info[2], integer(info[1]));
      return results_of(info.Env(), model().held_out_errors(Data(info[0], integer(info[1])).table, y.data(), integer(info[3])));
    });
  }
  Napi::Value new_data_warning(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return Napi::String::New(info.Env(), model().new_data_warning(Data(info[0], integer(info[1])).table)); });
  }
};

class Bcf : public Napi::ObjectWrap<Bcf> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Bcf",
                       {InstanceMethod("free", &Bcf::free), InstanceMethod("check", &Bcf::check), InstanceMethod("info", &Bcf::info), InstanceMethod("serialize", &Bcf::serialize),
                        InstanceMethod("summary", &Bcf::summary), InstanceMethod("fit_results", &Bcf::fit_results), InstanceMethod("effects", &Bcf::effects),
                        InstanceMethod("summary_text", &Bcf::summary_text), InstanceMethod("new_data_warning", &Bcf::new_data_warning),
                        InstanceMethod("fit_warning", &Bcf::fit_warning)});
  }
  static Napi::Value make(Napi::Env env, bart::BcfModel model) {
    const Napi::Object o = env.GetInstanceData<Classes>()->bcf.New({});
    Unwrap(o)->model_ = std::move(model);
    return o;
  }
  explicit Bcf(const Napi::CallbackInfo& info) : Napi::ObjectWrap<Bcf>(info) {}

 private:
  std::optional<bart::BcfModel> model_;

  bart::BcfModel model() const {
    if (!model_) {
      throw error_of(Env(), "the model was freed", "INVALID");
    }
    return *model_;
  }
  Napi::Value check(const Napi::CallbackInfo& info) { return check_of(info, model()); }
  Napi::Value free(const Napi::CallbackInfo& info) {
    model_.reset();
    return info.Env().Undefined();
  }
  Napi::Value info(const Napi::CallbackInfo& info) {
    const bart::BcfModel m = model();
    const auto out = Napi::Object::New(info.Env());
    out.Set("num_samples", m.num_samples());
    out.Set("num_trees", m.num_trees());
    out.Set("num_effect_trees", m.num_effect_trees());
    out.Set("estimated_propensity", m.estimated_propensity());
    out.Set("columns", columns_of(info.Env(), m.columns()));
    return out;
  }
  Napi::Value serialize(const Napi::CallbackInfo& info) { return bytes_of(info.Env(), model().serialize()); }
  Napi::Value summary(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().summary()); }
  Napi::Value fit_results(const Napi::CallbackInfo& info) { return results_of(info.Env(), model().fit_results()); }
  // (table, rows, threads, scores or null, conf_level)
  Napi::Value effects(const Napi::CallbackInfo& info) {
    const int rows = integer(info[1]), threads = integer(info[2]);
    const auto data = std::make_shared<Data>(info[0], rows);
    const bool given = !info[3].IsNull() && !info[3].IsUndefined();
    const std::vector<double> scores = given ? numbers_of<double>(info[3]) : std::vector<double>();
    const double conf_level = number(info[4]);
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=, m = model()](const bart::ShareDone&) {
          if (given && scores.size() != static_cast<std::size_t>(rows)) {
            throw std::invalid_argument("there must be one propensity score per row");
          }
          *out = m.effects(data->table, given ? scores.data() : nullptr, conf_level, threads);
        },
        [=](Napi::Env env) { return results_of(env, *out); });
  }
  Napi::Value summary_text(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), model().summary_text()); }
  Napi::Value fit_warning(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), model().fit_warning()); }
  Napi::Value new_data_warning(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return Napi::String::New(info.Env(), model().new_data_warning(Data(info[0], integer(info[1])).table)); });
  }
};

struct Problem {
  std::vector<double> y;
  Data data;
  bart::FitOptions options;
  int num_threads;
  explicit Problem(const Napi::CallbackInfo& info)
      : y(numbers_of<double>(info[1])), data(info[0], static_cast<int>(y.size())), options(options_of(info[3], info[2].ToBoolean())),
        num_threads(integer(info[4])) {}
};

Napi::Value fit(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto model = std::make_shared<std::optional<bart::BartModel>>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) { *model = bart::BartModel::fit(p->data.table, p->y.data(), p->options, p->num_threads, report); },
        [=](Napi::Env env) { return Model::make(env, std::move(**model)); });
  });
}

// (..., onProgress, number of models): num_models more models with the same options (R's bartMachineArr: the fit and these), bit for bit
Napi::Value replicates(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const int num_models = integer(info[6]);
    const auto models = std::make_shared<std::vector<bart::BartModel>>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) {
          *models = bart::BartModel::replicates(p->data.table, p->y.data(), p->options, num_models, p->num_threads, report);
        },
        [=](Napi::Env env) {
          auto out = Napi::Array::New(env, models->size());
          for (std::uint32_t i = 0; i < models->size(); i++) {
            out.Set(i, Model::make(env, std::move((*models)[i])));
          }
          return Napi::Value(out);
        });
  });
}

Napi::Value deserialize(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto bytes = info[0].As<Napi::Uint8Array>();
    return Model::make(info.Env(), bart::BartModel::deserialize(bytes.Data(), bytes.ElementLength()));
  });
}

// The columns of a grid by the names of the engine, those that it has
bart::Grid grid_of(const Napi::Value& v, int num_points) {
  const auto given = v.As<Napi::Object>();
  bart::Grid grid;
  grid.num_points = num_points;
  if (given.Has("k")) grid.k = numbers_of<double>(given.Get("k"));
  if (given.Has("q")) grid.q = numbers_of<double>(given.Get("q"));
  if (given.Has("nu")) grid.nu = numbers_of<double>(given.Get("nu"));
  if (given.Has("alpha")) grid.alpha = numbers_of<double>(given.Get("alpha"));
  if (given.Has("num_trees")) grid.num_trees = numbers_of<std::int32_t>(given.Get("num_trees"));
  return grid;
}

// (..., grid, points, folds, number of folds, loss, prob_rule, summarize_posterior_via): R's k_fold_cv() at every point, as results
Napi::Value k_fold_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::Grid grid = grid_of(info[6], integer(info[7]));
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info[5],
        [=, fold = numbers_of<std::int32_t>(info[8]), num_folds = integer(info[9]), loss = static_cast<bart::CvLoss>(integer(info[10])),
         prob_rule = number(info[11]), via = bart::summarize_posterior_via_of(info[12].ToString().Utf8Value())](const bart::ShareDone& report) {
          *out = bart::k_fold_cv(p->data.table, p->y.data(), p->options, grid, fold, num_folds, loss, prob_rule, p->num_threads, report, via);
        },
        [=](Napi::Env env) { return results_of(env, *out); });
  });
}

// (..., extended options, grid, points, folds, number of folds, loss, summarize_posterior_via): the same for a regression that may be heteroskedastic
Napi::Value regression_k_fold_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::ExtendedFitOptions o = extended_options_of(info[3], info[6], false);
    const bart::Grid grid = grid_of(info[7], integer(info[8]));
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info[5],
        [=, fold = numbers_of<std::int32_t>(info[9]), num_folds = integer(info[10]),
         loss = static_cast<bart::CvLoss>(integer(info[11])),
         via = bart::summarize_posterior_via_of(info[12].ToString().Utf8Value())](const bart::ShareDone& report) {
          *out = bart::regression_k_fold_cv(p->data.table, p->y.data(), o, grid, fold, num_folds, loss, p->num_threads, report, via);
        },
        [=](Napi::Env env) { return results_of(env, *out); });
  });
}

// The arguments of R's bartMachineCV() besides those of the model; those that are not there keep their defaults. lib/api.js has checked the names.
bart::CvOptions cv_options_of(const Napi::Value& v) {
  const auto given = v.As<Napi::Object>();
  bart::CvOptions o;
  if (given.Has("num_trees_cvs")) o.num_trees_cvs = numbers_of<std::int32_t>(given.Get("num_trees_cvs"));
  if (given.Has("k_cvs")) o.k_cvs = numbers_of<double>(given.Get("k_cvs"));
  if (given.Has("nu_cvs")) o.nu_cvs = numbers_of<double>(given.Get("nu_cvs"));
  if (given.Has("q_cvs")) o.q_cvs = numbers_of<double>(given.Get("q_cvs"));
  if (given.Has("alpha_cvs")) o.alpha_cvs = numbers_of<double>(given.Get("alpha_cvs"));
  if (given.Has("num_cuts_cvs")) o.num_cuts_cvs = numbers_of<std::int32_t>(given.Get("num_cuts_cvs"));
  if (given.Has("sample_k_cvs")) o.sample_k_cvs = numbers_of<std::int32_t>(given.Get("sample_k_cvs"));
  if (given.Has("sparse_cvs")) o.sparse_cvs = numbers_of<std::int32_t>(given.Get("sparse_cvs"));
  if (given.Has("heteroskedastic_cvs")) o.heteroskedastic_cvs = numbers_of<std::int32_t>(given.Get("heteroskedastic_cvs"));
  if (given.Has("folds")) o.folds = numbers_of<std::int32_t>(given.Get("folds"));
  if (given.Has("search")) o.search = static_cast<bart::CvSearch>(integer(given.Get("search")));
  if (given.Has("loss")) o.loss = static_cast<bart::CvLoss>(integer(given.Get("loss")));
  if (given.Has("num_folds")) set("num_folds", o.num_folds, given.Get("num_folds"));
  if (given.Has("search_budget")) set("search_budget", o.search_budget, given.Get("search_budget"));
  if (given.Has("prob_rule")) set("prob_rule", o.prob_rule, given.Get("prob_rule"));
  if (given.Has("cv_chain_share")) set("cv_chain_share", o.cv_chain_share, given.Get("cv_chain_share"));
  if (given.Has("share_models")) set("share_models", o.share_models, given.Get("share_models"));
  return o;
}

// What the fits by cross-validation resolve to: [model, results, what R prints of the choice and of the final fit]
Napi::Value chosen_model(Napi::Env env, const Napi::Value& model, const bart::Results& stats, const std::string& said) {
  const auto out = Napi::Array::New(env, 3);
  out.Set(0u, model);
  out.Set(1u, results_of(env, stats));
  out.Set(2u, said);
  return out;
}

// (..., cross-validation options, target level, whether the response is of integers): R's bartMachineCV()
Napi::Value fit_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::CvOptions cv = cv_options_of(info[6]);
    const std::string target = info[7].As<Napi::String>().Utf8Value();
    const bool whole = info[8].ToBoolean();
    const auto out = std::make_shared<std::optional<bart::CvModel>>();
    const auto said = std::make_shared<std::string>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) {
          *out = bart::fit_cv(p->data.table, p->y.data(), p->options, cv, p->num_threads, report);
          *said = bart::cv_win_message(p->options, cv, (*out)->stats) + bart::fit_messages(p->data.table, (*out)->options, target, whole);
        },
        [=](Napi::Env env) { return chosen_model(env, Model::make(env, std::move((*out)->model)), (*out)->stats, *said); });
  });
}

// (as fit_cv, without the last two): the same for a model of log(y)
Napi::Value fit_extended_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::CvOptions cv = cv_options_of(info[6]);
    const auto out = std::make_shared<std::optional<bart::ExtendedCvModel>>();
    const auto said = std::make_shared<std::string>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) {
          *out = bart::fit_extended_cv(p->data.table, p->y.data(), p->options, cv, p->num_threads, report);
          *said = bart::cv_win_message(p->options, cv, (*out)->stats) + bart::fit_messages(p->data.table, (*out)->options, "1", false);
        },
        [=](Napi::Env env) { return chosen_model(env, Extended::make(env, std::move((*out)->model)), (*out)->stats, *said); });
  });
}

// (..., extended options, cross-validation options, whether the response is of integers): the same for a regression whose models may be heteroskedastic.
// A fourth element says whether the model is an extended one
Napi::Value fit_regression_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::ExtendedFitOptions o = extended_options_of(info[3], info[6], false);
    const bart::CvOptions cv = cv_options_of(info[7]);
    const bool whole = info[8].ToBoolean();
    const auto out = std::make_shared<std::optional<bart::RegressionCvModel>>();
    const auto said = std::make_shared<std::string>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) {
          *out = bart::fit_regression_cv(p->data.table, p->y.data(), o, cv, p->num_threads, report);
          *said = bart::cv_win_message(o, cv, (*out)->stats) + bart::fit_messages(p->data.table, (*out)->options, "1", whole);
        },
        [=](Napi::Env env) {
          bart::RegressionCvModel& m = **out;
          const bool extended = m.extended != nullptr;
          const Napi::Value model = extended ? Napi::Value(Extended::make(env, std::move(*m.extended))) : Napi::Value(Model::make(env, std::move(*m.model)));
          const Napi::Value result = chosen_model(env, model, m.stats, *said);
          result.As<Napi::Array>().Set(3u, extended);
          return result;
        });
  });
}

// (classification, options, cross-validation options): what R prints before the settings are tried
Napi::Value cv_try_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::String::New(info.Env(), bart::cv_try_messages(options_of(info[1], info[0].ToBoolean()), cv_options_of(info[2]))); });
}

// (table, rows, classification, options, target level, whether the response is of integers): what R prints before the sampler starts
Napi::Value fit_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const Data data(info[0], integer(info[1]));
    return Napi::String::New(info.Env(), bart::fit_messages(data.table, options_of(info[3], info[2].ToBoolean()), info[4].As<Napi::String>().Utf8Value(),
                                                            info[5].ToBoolean()));
  });
}

// (number of permutations, alpha): R's warning when nothing can be selected; "": none
Napi::Value unreliable_means_warning(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::String::New(info.Env(), bart::unreliable_means_warning(integer(info[0]), integer(info[1]))); });
}
Napi::Value permutations_warning(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::String::New(info.Env(), bart::permutations_warning(integer(info[0]), number(info[1]))); });
}

// (..., { folds, num_folds, num_replicates, num_permutations, num_trees, alpha, num_trees_final, prob_rule }): R's var_selection_by_permute_cv() as
// { features, results }
Napi::Value select_variables_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto given = info[6].As<Napi::Object>();
    bart::SelectionCvOptions o;
    o.folds = numbers_of<std::int32_t>(given.Get("folds"));
    set("num_folds", o.num_folds, given.Get("num_folds"));
    set("num_replicates", o.num_replicates, given.Get("num_replicates"));
    set("num_permutations", o.num_permutations, given.Get("num_permutations"));
    set("num_trees", o.num_trees, given.Get("num_trees"));
    set("alpha", o.alpha, given.Get("alpha"));
    set("num_trees_final", o.num_trees_final, given.Get("num_trees_final"));
    set("prob_rule", o.prob_rule, given.Get("prob_rule"));
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) { *out = bart::select_variables_cv(p->data.table, p->y.data(), p->options, o, p->num_threads, report); },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("features", array_of(env, bart::features_of(p->data.table, p->options)));
          result.Set("results", results_of(env, *out));
          return result;
        });
  });
}

// (..., columns, number of permutations, stop_after: 0 for none)
Napi::Value permutation_test(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto out = std::make_shared<bart::PermutationTest>();
    return Job::start(
        info.Env(), info[5],
        [=, columns = numbers_of<std::int32_t>(info[6]), num_permutations = integer(info[7]), stop_after = integer(info[8])](const bart::ShareDone& report) {
          *out = bart::permutation_test(p->data.table, p->y.data(), p->options, columns, num_permutations, p->num_threads, report, stop_after);
        },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("fit", out->fit);
          result.Set("permuted_fits", array_of(env, out->permuted_fits));
          result.Set("p_value", out->p_value);
          return result;
        });
  });
}

// R's linearity_test(): (..., number of permutations, stop_after: 0 for none), a regression (classification false) without missing values
Napi::Value linearity_test(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto out = std::make_shared<bart::PermutationTest>();
    return Job::start(
        info.Env(), info[5],
        [=, num_permutations = integer(info[6]), stop_after = integer(info[7])](const bart::ShareDone& report) {
          *out = bart::linearity_test(p->data.table, p->y.data(), p->options, num_permutations, p->num_threads, report, stop_after);
        },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("fit", out->fit);
          result.Set("permuted_fits", array_of(env, out->permuted_fits));
          result.Set("p_value", out->p_value);
          return result;
        });
  });
}

// (..., models to average, number of permutations, trees, alpha)
Napi::Value select_variables(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto out = std::make_shared<bart::SelectedVariables>();
    return Job::start(
        info.Env(), info[5],
        [=, average = integer(info[6]), permutations = integer(info[7]), trees = integer(info[8]), alpha = number(info[9])](const bart::ShareDone& report) {
          *out = bart::select_variables(p->data.table, p->y.data(), p->options, average, permutations, trees, alpha, p->num_threads, report);
        },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("features", array_of(env, out->features));
          result.Set("inclusion", array_of(env, out->inclusion));
          const auto chosen = Napi::Array::New(env, 3);
          for (std::uint32_t rule = 0; rule < 3; rule++) {
            chosen.Set(rule, array_of(env, out->chosen[rule]));
          }
          result.Set("chosen", chosen);
          result.Set("local_cutoff", array_of(env, out->local_cutoff));
          result.Set("global_max_cutoff", out->global_max_cutoff);
          result.Set("global_se_cutoff", array_of(env, out->global_se_cutoff));
          return result;
        });
  });
}

// (..., models, whether trees are counted)
Napi::Value replicate_inclusion(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info[5],
        [=, models = integer(info[6]), count_trees = info[7].ToBoolean().Value()](const bart::ShareDone& report) {
          *out = bart::replicate_inclusion(p->data.table, p->y.data(), p->options, models, count_trees, p->num_threads, report);
        },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("features", array_of(env, bart::features_of(p->data.table, p->options)));
          result.Set("shares", array_of(env, *out));
          return result;
        });
  });
}

// (..., models)
Napi::Value replicate_interactions(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto out = std::make_shared<bart::Interactions>();
    return Job::start(
        info.Env(), info[5],
        [=, models = integer(info[6])](const bart::ShareDone& report) {
          *out = bart::replicate_interactions(p->data.table, p->y.data(), p->options, models, p->num_threads, report);
        },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("features", array_of(env, bart::features_of(p->data.table, p->options)));
          result.Set("mean", array_of(env, out->mean));
          result.Set("sd", array_of(env, out->sd));
          return result;
        });
  });
}

// (..., tree counts, replicates, in sample, holdout share)
Napi::Value rmse_by_num_trees(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info[5],
        [=, tree_counts = numbers_of<std::int32_t>(info[6]), replicates = integer(info[7]), in_sample = info[8].ToBoolean().Value(),
         holdout_share = number(info[9])](const bart::ShareDone& report) {
          *out = bart::rmse_by_num_trees(p->data.table, p->y.data(), p->options, tree_counts, replicates, in_sample, holdout_share, p->num_threads, report);
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  });
}

// figure(kind, a): a figure from what the object a holds
Napi::Value figure(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::string kind = info[0].As<Napi::String>().Utf8Value();
    const auto a = info[1].As<Napi::Object>();
    const auto numbers = [&](const char* name) { return numbers_of<double>(a.Get(name)); };
    const auto integers = [&](const char* name) { return numbers_of<std::int32_t>(a.Get(name)); };
    const auto whole = [&](const char* name) { return integer(a.Get(name)); };
    const auto real = [&](const char* name) { return number(a.Get(name)); };
    const auto flag = [&](const char* name) { return a.Get(name).ToBoolean().Value(); };
    const auto text = [&](const char* name) { return a.Get(name).As<Napi::String>().Utf8Value(); };
    const auto model = [&] { return Model::of(a.Get("model")); };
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
      f = plot::var_importance(texts_of(a.Get("features")), numbers("mean"), numbers("sd"), whole("num_replicates"), whole("num_plot"));
    } else if (kind == "interactions") {
      f = plot::interactions(texts_of(a.Get("features")), bart::Interactions{numbers("mean"), numbers("sd")}, whole("num_replicates"), whole("num_plot"));
    } else if (kind == "partial_dependence") {
      f = plot::partial_dependence(numbers("values"), numbers("averages"), whole("num_samples"), real("conf_level"), text("feature"), flag("classification"));
    } else if (kind == "multiclass_partial_dependence") {
      f = plot::multiclass_partial_dependence(numbers("values"), numbers("averages"), whole("num_samples"), texts_of(a.Get("class_labels")), real("conf_level"), text("feature"));
    } else if (kind == "multiclass_var_importance") {
      f = plot::multiclass_var_importance(texts_of(a.Get("features")), numbers("mean"), whole("num_plot"));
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
      s.features = texts_of(a.Get("features"));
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
    return Figure::make(info.Env(), std::move(f));
  });
}

// (pixels, width, height): a PNG file
// average_prediction(models, table, rows, threads): a job with the average of the models' predictions at the rows (R's predict() of a bartMachineArr)
Napi::Value average_prediction(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto given = info[0].As<Napi::Array>();
    auto models = std::make_shared<std::vector<bart::BartModel>>();
    for (std::uint32_t i = 0; i < given.Length(); i++) {
      models->push_back(Model::of(given.Get(i)));  // copies, which share the trees, so that the job keeps them
    }
    const int num_rows = integer(info[2]), threads = integer(info[3]);
    const auto data = std::make_shared<Data>(info[1], num_rows);
    const auto out = std::make_shared<std::vector<double>>();
    return Job::start(
        info.Env(), info.Env().Null(),
        [=](const bart::ShareDone&) {
          std::vector<const bart::BartModel*> pointers;
          for (const bart::BartModel& m : *models) {
            pointers.push_back(&m);
          }
          out->resize(num_rows);
          bart::BartModel::average_prediction(pointers, data->table, threads, out->data());
        },
        [=](Napi::Env env) { return array_of(env, *out); });
  });
}

// reduce(x, n, m, ofRows, mean, skipNan): sums or means of the rows or columns of the n x m column-major Float64Array x, by the engine (R's bit for bit)
Napi::Value reduce(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<double> x = numbers_of<double>(info[0]);
    const int n = integer(info[1]), m = integer(info[2]);
    if (n < 0 || m < 0 || x.size() != static_cast<std::size_t>(n) * static_cast<std::size_t>(m)) {
      throw std::invalid_argument("the matrix must have n * m numbers");
    }
    return array_of(info.Env(), bart::reduce_matrix(x.data(), n, m, info[3].ToBoolean(), info[4].ToBoolean(), info[5].ToBoolean()));
  });
}

// regression_errors(y, prediction): Float64Array {L1, L2, rmse, pseudo R^2}; classification_errors(y, prob, probRule): { counts: Int32Array (actual x
// predicted, row-major, the class of the probabilities first), values: Float64Array {misclassified, Brier, log loss} }; as R's (bart_errors_cpp)
Napi::Value regression_errors(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<double> y = numbers_of<double>(info[0]), prediction = numbers_of<double>(info[1]);
    if (y.size() != prediction.size()) throw std::invalid_argument("there must be one prediction per value of y");
    return array_of(info.Env(), bart::regression_error_values(y.data(), prediction.data(), static_cast<int>(y.size())));
  });
}

// quantile_errors(y, prediction, quantile): Float64Array {mean check loss, pseudo R^1, share of y at most the prediction}
Napi::Value quantile_errors(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<double> y = numbers_of<double>(info[0]), prediction = numbers_of<double>(info[1]);
    if (y.size() != prediction.size()) throw std::invalid_argument("there must be one prediction per value of y");
    return array_of(info.Env(), bart::quantile_error_values(y.data(), prediction.data(), static_cast<int>(y.size()), info[2].As<Napi::Number>().DoubleValue()));
  });
}

Napi::Value classification_errors(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<double> y = numbers_of<double>(info[0]), prob = numbers_of<double>(info[1]);
    if (y.size() != prob.size()) throw std::invalid_argument("there must be one probability per value of y");
    std::vector<std::int32_t> counts(4);
    const std::vector<double> values =
        bart::classification_error_values(y.data(), prob.data(), static_cast<int>(y.size()), info[2].As<Napi::Number>().DoubleValue(), counts.data());
    auto out = Napi::Object::New(info.Env());
    out.Set("counts", array_of(info.Env(), counts));
    out.Set("values", array_of(info.Env(), values));
    return Napi::Value(out);
  });
}

// The results of the core ([name, Int32Array of dimensions, Float64Array] each) as bart::Results
bart::Results results_from(const Napi::Value& v) {
  const auto given = v.As<Napi::Array>();
  bart::Results r;
  for (std::uint32_t i = 0; i < given.Length(); i++) {
    const auto entry = given.Get(i).As<Napi::Array>();
    bart::NamedArray a;
    a.name = entry.Get(0u).As<Napi::String>().Utf8Value();
    const std::vector<std::int32_t> dim = numbers_of<std::int32_t>(entry.Get(1u));
    a.dim.assign(dim.begin(), dim.end());
    if (entry.Get(2u).IsArray()) {
      a.texts = texts_of(entry.Get(2u));
    } else {
      a.values = numbers_of<double>(entry.Get(2u));
    }
    r.push_back(std::move(a));
  }
  return r;
}

// convergence_text(results, max_rows_shown): R's print() of convergence diagnostics
Napi::Value convergence_text(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return Napi::Value(Napi::String::New(info.Env(), bart::BartModel::convergence_text(results_from(info[0]), integer(info[1]))));
  });
}

// check_text(results, digits (0: R's default)): R's print() of a check of a model
Napi::Value check_text(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::Value(Napi::String::New(info.Env(), bart::check_text(results_from(info[0]), integer(info[1])))); });
}
// check_figures(results): the plots that R draws of a check
Napi::Value check_figures(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const bart::Results check = results_from(info[0]);
    const auto out = Napi::Array::New(info.Env());
    for (int which = 0; which < bart::num_check_figures(check); which++) {
      out.Set(static_cast<std::uint32_t>(which), Figure::make(info.Env(), bart::check_figure(check, which)));
    }
    return Napi::Value(out);
  });
}
// finish_posterior_predictive(results, observed, replicated): the results, with the values of the user's functions
Napi::Value finish_posterior_predictive(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return results_of(info.Env(), bart::finish_posterior_predictive(results_from(info[0]), numbers_of<double>(info[1]), numbers_of<double>(info[2])));
  });
}

// summary_with_held_out(text, results): the text of a summary with the results of held_out_errors()
Napi::Value summary_with_held_out(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::Value(Napi::String::New(info.Env(), bart::summary_with_held_out(info[0].ToString().Utf8Value(), results_from(info[1])))); });
}

// ols_residuals(table, y): the residuals of the least-squares regression of y on the model matrix (R's linearity_test()), NaN where a value is missing
Napi::Value ols_residuals(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<double> y = numbers_of<double>(info[1]);
    const Data data(info[0], static_cast<int>(y.size()));
    return array_of(info.Env(), bart::ols_residuals_of(data.table, y.data()));
  });
}

// model_matrix(table, rows, classification, options): [rows x features Float64Array, names of the features] (R's dummify_data())
Napi::Value model_matrix(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const Data data(info[0], integer(info[1]));
    const bart::FitOptions o = options_of(info[3], info[2].ToBoolean());
    const auto out = Napi::Array::New(info.Env(), 2);
    out.Set(1u, array_of(info.Env(), bart::features_of(data.table, o)));
    out.Set(0u, array_of(info.Env(), bart::model_matrix_of(data.table, o)));
    return Napi::Value(out);
  });
}

// permutation_stop_after(stop_alpha, num_permutations): R's stop_alpha as the engine's stop_after
Napi::Value permutation_stop_after(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::Value(Napi::Number::New(info.Env(), bart::permutation_stop_after(number(info[0]), integer(info[1])))); });
}

Napi::Value png_of(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto pixels = info[0].As<Napi::Uint8Array>();
    const int width = integer(info[1]), height = integer(info[2]);
    if (width < 1 || height < 1 || pixels.ElementLength() != static_cast<std::size_t>(width) * height * 4) {
      throw std::invalid_argument("the pixels must be 4 bytes for each of width x height");
    }
    const std::vector<std::uint8_t> file = bart::plot::png_of(pixels.Data(), width, height);
    auto out = Napi::Uint8Array::New(info.Env(), file.size());
    std::copy(file.begin(), file.end(), out.Data());
    return Napi::Value(out);
  });
}

// The fits of the models built on the existing fits: (table, rows, ..., options, wrapper options, threads, onProgress)
template <class F>
Napi::Value fit_wrapper(const Napi::CallbackInfo& info, std::size_t progress_at, F work) {
  return guarded(info, [&] {
    const auto model = std::make_shared<std::optional<bart::WrapperModel>>();
    return Job::start(
        info.Env(), info[progress_at], [=](const bart::ShareDone& report) { *model = work(report); },
        [=](Napi::Env env) { return Wrapper::make(env, std::move(**model)); });
  });
}

// What the fits of these models take, copied: (table, rows, ...), without onProgress, which is after them. The functions that start a build take the same
void check_rows(std::initializer_list<std::size_t> lengths, int rows, const char* message) {
  for (const std::size_t n : lengths) {
    if (n != static_cast<std::size_t>(rows)) {
      throw std::invalid_argument(message);
    }
  }
}
struct CausalProblem {  // (table, rows, treatment, y, options, wrapper, threads)
  Data data;
  std::vector<double> treatment, y;
  bart::CausalFitOptions options;
  int num_threads;
  explicit CausalProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), treatment(numbers_of<double>(info[2])), y(numbers_of<double>(info[3])),
        options(wrapper_options_of<bart::CausalFitOptions>(info[4], info[5])), num_threads(integer(info[6])) {
    check_rows({treatment.size(), y.size()}, integer(info[1]), "treatment and y must have an element per row of the data");
  }
};
struct EventsProblem {  // (table, rows, time, event, options, wrapper, threads)
  Data data;
  std::vector<double> time;
  std::vector<std::int32_t> event;
  bart::EventFitOptions options;
  int num_threads;
  explicit EventsProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), time(numbers_of<double>(info[2])), event(numbers_of<std::int32_t>(info[3])),
        options(wrapper_options_of<bart::EventFitOptions>(info[4], info[5])), num_threads(integer(info[6])) {
    check_rows({time.size(), event.size()}, integer(info[1]), "time and event must have an element per row of the data");
  }
};
struct RecurrentProblem {  // (table, rows, offsets, times, end times, options, wrapper, threads)
  Data data;
  Histories histories;
  bart::EventFitOptions options;
  int num_threads;
  explicit RecurrentProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), histories(info[2], info[3], info[4], integer(info[1])),
        options(wrapper_options_of<bart::EventFitOptions>(info[5], info[6])), num_threads(integer(info[7])) {}
};
template <class O>
struct ResponseProblem {  // (table, rows, y, options, wrapper, threads)
  Data data;
  std::vector<double> y;
  O options;
  int num_threads;
  explicit ResponseProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), y(numbers_of<double>(info[2])), options(wrapper_options_of<O>(info[3], info[4])), num_threads(integer(info[5])) {
    check_rows({y.size()}, integer(info[1]), "y must have an element per row of the data");
  }
};
using HurdleProblem = ResponseProblem<bart::HurdleFitOptions>;
using CountProblem = ResponseProblem<bart::CountFitOptions>;

Napi::Value fit_causal(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const CausalProblem>(info);
    return fit_wrapper(info, 7, [=](const bart::ShareDone& report) {
      return bart::WrapperModel::fit_causal(p->data.table, p->treatment.data(), p->y.data(), p->options, p->num_threads, report);
    });
  });
}
Napi::Value fit_events(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const EventsProblem>(info);
    return fit_wrapper(info, 7, [=](const bart::ShareDone& report) {
      return bart::WrapperModel::fit_events(p->data.table, p->time.data(), p->event.data(), p->options, p->num_threads, report);
    });
  });
}
Napi::Value fit_recurrent(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const RecurrentProblem>(info);
    return fit_wrapper(info, 8, [=](const bart::ShareDone& report) {
      return bart::WrapperModel::fit_recurrent(p->data.table, p->histories.view, p->options, p->num_threads, report);
    });
  });
}
Napi::Value fit_hurdle(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const HurdleProblem>(info);
    return fit_wrapper(info, 6, [=](const bart::ShareDone& report) { return bart::WrapperModel::fit_hurdle(p->data.table, p->y.data(), p->options, p->num_threads, report); });
  });
}
Napi::Value fit_count(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const CountProblem>(info);
    return fit_wrapper(info, 6, [=](const bart::ShareDone& report) { return bart::WrapperModel::fit_count(p->data.table, p->y.data(), p->options, p->num_threads, report); });
  });
}

Napi::Value deserialize_wrapper(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto bytes = info[0].As<Napi::Uint8Array>();
    return Wrapper::make(info.Env(), bart::WrapperModel::deserialize(bytes.Data(), bytes.ElementLength()));
  });
}

Napi::Value kind_of(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto bytes = info[0].As<Napi::Uint8Array>();
    return Napi::Number::New(info.Env(), bart::model_kind_of(bytes.Data(), bytes.ElementLength()));
  });
}

struct MulticlassProblem {  // (table, rows, y codes, labels, options, multiclass options, threads)
  Data data;
  std::vector<std::int32_t> y;
  std::vector<std::string> labels;
  bart::MulticlassFitOptions options;
  int num_threads;
  explicit MulticlassProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), y(numbers_of<std::int32_t>(info[2])), labels(texts_of(info[3])), options(multiclass_options_of(info[4], info[5])),
        num_threads(integer(info[6])) {
    check_rows({y.size()}, integer(info[1]), "y must have an element per row of the data");
  }
};

// (..., columns, number of permutations), after the arguments of fit_multiclass(): permutation_test() for several classes
Napi::Value multiclass_permutation_test(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const MulticlassProblem>(info);
    const auto out = std::make_shared<bart::PermutationTest>();
    return Job::start(
        info.Env(), info[7],
        [=, columns = numbers_of<std::int32_t>(info[8]), num_permutations = integer(info[9])](const bart::ShareDone& report) {
          *out = bart::multiclass_permutation_test(p->data.table, p->y.data(), p->labels, p->options, columns, num_permutations, p->num_threads, report);
        },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("fit", out->fit);
          result.Set("permuted_fits", array_of(env, out->permuted_fits));
          result.Set("p_value", out->p_value);
          return result;
        });
  });
}

// (table, rows, y codes, labels, options, multiclass options, threads, onProgress)
Napi::Value fit_multiclass(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const MulticlassProblem>(info);
    const auto model = std::make_shared<std::optional<bart::Multiclass>>();
    return Job::start(
        info.Env(), info[7], [=](const bart::ShareDone& report) { *model = bart::Multiclass::fit(p->data.table, p->y.data(), p->labels, p->options, p->num_threads, report); },
        [=](Napi::Env env) { return MulticlassModel::make(env, std::move(**model)); });
  });
}

// (..., cross-validation options): R's bartMachineCV() with several classes
Napi::Value fit_multiclass_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const MulticlassProblem>(info);
    const bart::CvOptions cv = cv_options_of(info[8]);
    const auto out = std::make_shared<std::optional<bart::MulticlassCvModel>>();
    const auto said = std::make_shared<std::string>();
    return Job::start(
        info.Env(), info[7],
        [=](const bart::ShareDone& report) {
          *out = bart::fit_multiclass_cv(p->data.table, p->y.data(), p->labels, p->options, cv, p->num_threads, report);
          *said = bart::multiclass_cv_message(p->options, cv, &(*out)->stats) + bart::multiclass_fit_messages(static_cast<int>(p->labels.size()), (*out)->options);
        },
        [=](Napi::Env env) { return chosen_model(env, MulticlassModel::make(env, std::move((*out)->model)), (*out)->stats, *said); });
  });
}

// (options, multiclass options, cross-validation options) and (number of classes, options, multiclass options): what R prints before the settings are
// tried, and when it starts to build a model
Napi::Value multiclass_cv_try_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return Napi::String::New(info.Env(), bart::multiclass_cv_message(multiclass_options_of(info[0], info[1]), cv_options_of(info[2]), nullptr));
  });
}
Napi::Value multiclass_fit_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return Napi::String::New(info.Env(), bart::multiclass_fit_messages(integer(info[0]), multiclass_options_of(info[1], info[2])));
  });
}

Napi::Value deserialize_multiclass(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto bytes = info[0].As<Napi::Uint8Array>();
    return MulticlassModel::make(info.Env(), bart::Multiclass::deserialize(bytes.Data(), bytes.ElementLength()));
  });
}

// (y codes, probabilities n x K, K)
Napi::Value multiclass_errors(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<std::int32_t> y = numbers_of<std::int32_t>(info[0]);
    const std::vector<double> prob = numbers_of<double>(info[1]);
    const int K = integer(info[2]);
    if (prob.size() != y.size() * static_cast<std::size_t>(K)) {
      throw std::invalid_argument("the probabilities must have a row per element of y and a column per class");
    }
    return results_of(info.Env(), bart::Multiclass::errors(y.data(), prob.data(), static_cast<int>(y.size()), K));
  });
}

// (table, y, classification, options, threads, onProgress, extended options)
Napi::Value fit_extended(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::ExtendedFitOptions o = extended_options_of(info[3], info[6], info[2].ToBoolean());
    const auto model = std::make_shared<std::optional<bart::ExtendedModel>>();
    return Job::start(
        info.Env(), info[5],
        [=](const bart::ShareDone& report) { *model = bart::ExtendedModel::fit(p->data.table, p->y.data(), o, p->num_threads, report); },
        [=](Napi::Env env) { return Extended::make(env, std::move(**model)); });
  });
}

// What the functions of ordinal models take first: (table, rows, levels from 0, options, extended options, threads, onProgress)
struct OrdinalProblem {
  Data data;
  std::vector<std::int32_t> level;
  bart::ExtendedFitOptions options;
  int num_threads;
  explicit OrdinalProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), level(numbers_of<std::int32_t>(info[2])), options(extended_options_of(info[3], info[4], false)), num_threads(integer(info[5])) {
    if (level.size() != static_cast<std::size_t>(integer(info[1]))) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
  }
};

Napi::Value fit_ordinal(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const OrdinalProblem>(info);
    const auto model = std::make_shared<std::optional<bart::ExtendedModel>>();
    return Job::start(
        info.Env(), info[6], [=](const bart::ShareDone& report) { *model = bart::ExtendedModel::fit_ordinal(p->data.table, p->level.data(), p->options, p->num_threads, report); },
        [=](Napi::Env env) { return Extended::make(env, std::move(**model)); });
  });
}

// A model that is built in the background, on a thread that never uses JavaScript and is not waited for when this is freed
class Build : public Napi::ObjectWrap<Build> {
 public:
  static Napi::Function define(Napi::Env env) {
    return DefineClass(env, "Build", {InstanceMethod("progress", &Build::progress), InstanceMethod("look", &Build::look), InstanceMethod("stop", &Build::stop), InstanceMethod("model", &Build::model),
                                      InstanceMethod("stats", &Build::stats), InstanceMethod("is_extended", &Build::is_extended), InstanceMethod("free", &Build::free)});
  }
  // { promise, stop } of the start, which prepares the data
  static Napi::Value start(Napi::Env env, std::function<bart::ModelBuild()> start) {
    const auto build = std::make_shared<std::optional<bart::ModelBuild>>();
    return Job::start(env, env.Null(), [=](const bart::ShareDone&) { *build = start(); }, [=](Napi::Env e) {
      const Napi::Object o = e.GetInstanceData<Classes>()->build.New({});
      Unwrap(o)->build_ = std::move(*build);
      return o;
    });
  }
  explicit Build(const Napi::CallbackInfo& info) : Napi::ObjectWrap<Build>(info) {}

 private:
  std::optional<bart::ModelBuild> build_;

  const bart::ModelBuild& build() const {
    if (!build_) {
      throw error_of(Env(), "the build was freed", "INVALID");
    }
    return *build_;
  }
  // (whether also the convergence so far, which can take a second or two when there are many draws)
  Napi::Value progress(const Napi::CallbackInfo& info) {
    return guarded(info, [&] { return results_of(info.Env(), build().progress(info[0].ToBoolean())); });
  }
  // { promise, stop } of what progress() gives with the convergence and the draws so far, and the figure of them (null: no iteration yet), on a thread of Node's pool
  Napi::Value look(const Napi::CallbackInfo& info) {
    return guarded(info, [&] {
      const auto seen = std::make_shared<std::pair<bart::Results, bart::plot::Figure>>();
      return Job::start(
          info.Env(), info.Env().Null(),
          [seen, b = build()](const bart::ShareDone&) {
            seen->first = b.progress(true, true);
            seen->second = bart::plot::build_draws(seen->first);
          },
          [seen](Napi::Env env) -> Napi::Value {
            const auto out = Napi::Array::New(env, 2);
            out.Set(0u, results_of(env, seen->first));
            out.Set(1u, seen->second.panels.empty() ? env.Null() : Figure::make(env, std::move(seen->second)));
            return out;
          });
    });
  }
  Napi::Value stop(const Napi::CallbackInfo& info) { return Napi::Boolean::New(info.Env(), build().stop()); }
  Napi::Value model(const Napi::CallbackInfo& info) {
    return given(info, [&](const bart::ModelBuild& b) {
      switch (b.kind()) {
        case bart::BuildKind::extended: return Extended::make(info.Env(), b.extended_model());
        case bart::BuildKind::multiclass: return MulticlassModel::make(info.Env(), b.multiclass_model());
        case bart::BuildKind::wrapper: return Wrapper::make(info.Env(), b.wrapper_model());
        case bart::BuildKind::bcf: return Bcf::make(info.Env(), b.bcf_model());
        default: return Model::make(info.Env(), b.model());  // or the error of a cross-validation that has not chosen
      }
    });
  }
  // Of a cross-validation, as the second of what the fits by cross-validation resolve to
  Napi::Value stats(const Napi::CallbackInfo& info) {
    return given(info, [&](const bart::ModelBuild& b) { return results_of(info.Env(), b.stats()); });
  }
  Napi::Value is_extended(const Napi::CallbackInfo& info) {
    return given(info, [&](const bart::ModelBuild& b) { return Napi::Boolean::New(info.Env(), b.is_extended()); });
  }
  // What f takes from the build, whose errors are those of the building
  template <class F>
  Napi::Value given(const Napi::CallbackInfo& info, F f) {
    const bart::ModelBuild& b = build();
    try {
      return f(b);
    } catch (const Napi::Error&) {
      throw;
    } catch (const std::exception& e) {
      throw error_of(info.Env(), e.what(), "FAILED");
    }
  }
  Napi::Value free(const Napi::CallbackInfo& info) {
    build_.reset();
    return info.Env().Undefined();
  }
};

// As fit(), without onProgress: (table, y, classification, options, threads)
Napi::Value start_fit(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    return Build::start(info.Env(), [=] { return bart::ModelBuild::fit(p->data.table, p->y.data(), p->options, p->num_threads); });
  });
}

// (table, y, classification, options, threads, extended options)
Napi::Value start_extended(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<Problem>(info);
    const bart::ExtendedFitOptions o = extended_options_of(info[3], info[5], info[2].ToBoolean());
    return Build::start(info.Env(), [=] { return bart::ModelBuild::fit_extended(p->data.table, p->y.data(), o, p->num_threads); });
  });
}

// (table, rows, levels from 0, options, extended options, threads)
Napi::Value start_ordinal(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const OrdinalProblem>(info);
    return Build::start(info.Env(), [=] { return bart::ModelBuild::fit_ordinal(p->data.table, p->level.data(), p->options, p->num_threads); });
  });
}

struct BcfProblem {  // (table, rows, treatment, y, options, options of the causal forest, threads)
  Data data;
  std::vector<double> treatment, y;
  bart::BcfFitOptions options;
  int num_threads;
  explicit BcfProblem(const Napi::CallbackInfo& info)
      : data(info[0], integer(info[1])), treatment(numbers_of<double>(info[2])), y(numbers_of<double>(info[3])), options(bcf_options_of(info[4], info[5])),
        num_threads(integer(info[6])) {
    check_rows({treatment.size(), y.size()}, integer(info[1]), "treatment and y must have an element per row of the data");
  }
};

// As the fits of these names, without onProgress
template <class P, class F>
Napi::Value start_build(const Napi::CallbackInfo& info, F start) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const P>(info);
    return Build::start(info.Env(), [=] { return start(*p); });
  });
}
Napi::Value start_causal(const Napi::CallbackInfo& info) {
  return start_build<CausalProblem>(
      info, [](const CausalProblem& p) { return bart::ModelBuild::fit_causal(p.data.table, p.treatment.data(), p.y.data(), p.options, p.num_threads); });
}
Napi::Value start_events(const Napi::CallbackInfo& info) {
  return start_build<EventsProblem>(
      info, [](const EventsProblem& p) { return bart::ModelBuild::fit_events(p.data.table, p.time.data(), p.event.data(), p.options, p.num_threads); });
}
Napi::Value start_recurrent(const Napi::CallbackInfo& info) {
  return start_build<RecurrentProblem>(
      info, [](const RecurrentProblem& p) { return bart::ModelBuild::fit_recurrent(p.data.table, p.histories.view, p.options, p.num_threads); });
}
Napi::Value start_hurdle(const Napi::CallbackInfo& info) {
  return start_build<HurdleProblem>(info, [](const HurdleProblem& p) { return bart::ModelBuild::fit_hurdle(p.data.table, p.y.data(), p.options, p.num_threads); });
}
Napi::Value start_count(const Napi::CallbackInfo& info) {
  return start_build<CountProblem>(info, [](const CountProblem& p) { return bart::ModelBuild::fit_count(p.data.table, p.y.data(), p.options, p.num_threads); });
}
Napi::Value start_bcf(const Napi::CallbackInfo& info) {
  return start_build<BcfProblem>(
      info, [](const BcfProblem& p) { return bart::ModelBuild::fit_bcf(p.data.table, p.treatment.data(), p.y.data(), p.options, p.num_threads); });
}
Napi::Value start_multiclass(const Napi::CallbackInfo& info) {
  return start_build<MulticlassProblem>(
      info, [](const MulticlassProblem& p) { return bart::ModelBuild::fit_multiclass(p.data.table, p.y.data(), p.labels, p.options, p.num_threads); });
}
// The same for the cross-validations, whose options are the last argument
Napi::Value start_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return start_build<Problem>(
        info, [cv = cv_options_of(info[5])](const Problem& p) { return bart::ModelBuild::fit_cv(p.data.table, p.y.data(), p.options, cv, p.num_threads); });
  });
}
// (table, y, classification, options, threads, extended options, cross-validation options); also what fit_extended_cv() does
Napi::Value start_regression_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const bart::ExtendedFitOptions o = extended_options_of(info[3], info[5], false);
    return start_build<Problem>(
        info, [=, cv = cv_options_of(info[6])](const Problem& p) { return bart::ModelBuild::fit_regression_cv(p.data.table, p.y.data(), o, cv, p.num_threads); });
  });
}
Napi::Value start_ordinal_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return start_build<OrdinalProblem>(info, [cv = cv_options_of(info[6])](const OrdinalProblem& p) {
      return bart::ModelBuild::fit_ordinal_cv(p.data.table, p.level.data(), p.options, cv, p.num_threads);
    });
  });
}
Napi::Value start_multiclass_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return start_build<MulticlassProblem>(info, [cv = cv_options_of(info[7])](const MulticlassProblem& p) {
      return bart::ModelBuild::fit_multiclass_cv(p.data.table, p.y.data(), p.labels, p.options, cv, p.num_threads);
    });
  });
}

// (progress of a build, whether with the line that says what it is)
Napi::Value build_text(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::String::New(info.Env(), bart::ModelBuild::text(results_from(info[0]), info[1].ToBoolean())); });
}
Napi::Value build_stop_text(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), bart::ModelBuild::stop_text(info[0].ToBoolean())); }

struct ReadObject {
  Napi::Object given;
  bool has(const char* name) const { return given.Has(name); }
  double number(const char* name) const { return ::number(given.Get(name)); }
  std::vector<int> ints(const char* name) const { return numbers_of<std::int32_t>(given.Get(name)); }
  std::vector<double> doubles(const char* name) const { return numbers_of<double>(given.Get(name)); }
};

// (..., name of the function, its arguments): { features, results }, see bart_ordinal_call.hpp
Napi::Value ordinal_function(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<OrdinalProblem>(info);
    const OrdinalCall call(info[7].As<Napi::String>().Utf8Value(), ReadObject{info[8].As<Napi::Object>()});
    const auto out = std::make_shared<bart::Results>();
    return Job::start(
        info.Env(), info[6], [=](const bart::ShareDone& report) { *out = call.run(p->data.table, p->level.data(), p->options, p->num_threads, report); },
        [=](Napi::Env env) {
          const auto result = Napi::Object::New(env);
          result.Set("features", array_of(env, bart::ordinal_features_of(p->data.table, p->options)));
          result.Set("results", results_of(env, *out));
          return result;
        });
  });
}

// (..., cross-validation options): R's bartMachineCV()
Napi::Value fit_ordinal_cv(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<OrdinalProblem>(info);
    const bart::CvOptions cv = cv_options_of(info[7]);
    const auto out = std::make_shared<std::optional<bart::OrdinalCvModel>>();
    const auto said = std::make_shared<std::string>();
    return Job::start(
        info.Env(), info[6],
        [=](const bart::ShareDone& report) {
          *out = bart::fit_ordinal_cv(p->data.table, p->level.data(), p->options, cv, p->num_threads, report);
          *said = bart::ordinal_cv_message(p->options, cv, &(*out)->stats) + bart::ExtendedModel::fit_messages(p->data.table, (*out)->options, true);
        },
        [=](Napi::Env env) { return chosen_model(env, Extended::make(env, std::move((*out)->model)), (*out)->stats, *said); });
  });
}

// (options, extended options, cross-validation options): what R prints before the settings are tried
Napi::Value ordinal_cv_try_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    return Napi::String::New(info.Env(), bart::ordinal_cv_message(extended_options_of(info[0], info[1], false), cv_options_of(info[2]), nullptr));
  });
}

Napi::Value deserialize_extended(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto bytes = info[0].As<Napi::Uint8Array>();
    return Extended::make(info.Env(), bart::ExtendedModel::deserialize(bytes.Data(), bytes.ElementLength()));
  });
}

Napi::Value fit_bcf(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto p = std::make_shared<const BcfProblem>(info);
    const auto model = std::make_shared<std::optional<bart::BcfModel>>();
    return Job::start(
        info.Env(), info[7],
        [=](const bart::ShareDone& report) {
          *model = bart::BcfModel::fit(p->data.table, p->treatment.data(), p->y.data(), p->options, p->num_threads, report);
        },
        [=](Napi::Env env) { return Bcf::make(env, std::move(**model)); });
  });
}

Napi::Value deserialize_bcf(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const auto bytes = info[0].As<Napi::Uint8Array>();
    return Bcf::make(info.Env(), bart::BcfModel::deserialize(bytes.Data(), bytes.ElementLength()));
  });
}

// (table, rows, classification, options, extended options, ordinal, target level, whether the response is of integers): what R prints before the sampler starts
Napi::Value extended_fit_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const Data data(info[0], integer(info[1]));
    const bart::ExtendedFitOptions o = extended_options_of(info[3], info[4], info[2].ToBoolean());
    return Napi::String::New(info.Env(), bart::ExtendedModel::fit_messages(data.table, o, info[5].ToBoolean(), info[6].As<Napi::String>().Utf8Value(), info[7].ToBoolean()));
  });
}

// (options, options of the causal forest)
Napi::Value bcf_fit_messages(const Napi::CallbackInfo& info) {
  return guarded(info, [&] { return Napi::String::New(info.Env(), bart::BcfModel::fit_messages(bcf_options_of(info[0], info[1]))); });
}

// [name, structure, ...] of the tests of the assumptions, by their numbers in the results
Napi::Value assumption_tests(const Napi::CallbackInfo& info) {
  std::vector<std::string> out;
  for (int code = 0; code <= static_cast<int>(bart::AssumptionTest::t_test_mean_zero); code++) {
    const auto test = static_cast<bart::AssumptionTest>(code);
    out.emplace_back(bart::assumption_test_name(test));
    out.emplace_back(bart::assumption_test_structure(test));
  }
  return array_of(info.Env(), out);
}

// (draws, rows, draws per row, conf_level): rows x 4: mean, sd, lower, upper
Napi::Value summarize_draws(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    const std::vector<double> draws = numbers_of<double>(info[0]);
    const int rows = integer(info[1]), num_draws = integer(info[2]);
    if (draws.size() != static_cast<std::size_t>(rows) * static_cast<std::size_t>(num_draws)) {
      throw std::invalid_argument("the draws do not have so many rows and columns");
    }
    return array_of(info.Env(), bart::summarize_draws(draws.data(), rows, num_draws, number(info[3])));
  });
}

Napi::Value build_info(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), bart::build_info()); }
Napi::Value set_gpu(const Napi::CallbackInfo& info) {
  return guarded(info, [&] {
    bart::set_gpu(info[0].ToString().Utf8Value());
    return info.Env().Undefined();
  });
}
Napi::Value gpu_status(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), bart::gpu_status()); }
Napi::Value gpu_devices(const Napi::CallbackInfo& info) { return Napi::String::New(info.Env(), bart::gpu_devices_text()); }

Napi::Object init(Napi::Env env, Napi::Object exports) {
  auto* classes = new Classes;
  classes->model = Napi::Persistent(Model::define(env));
  classes->figure = Napi::Persistent(Figure::define(env));
  classes->wrapper = Napi::Persistent(Wrapper::define(env));
  classes->multiclass = Napi::Persistent(MulticlassModel::define(env));
  classes->extended = Napi::Persistent(Extended::define(env));
  classes->bcf = Napi::Persistent(Bcf::define(env));
  classes->build = Napi::Persistent(Build::define(env));
  env.SetInstanceData(classes);
  exports.Set("replicate_inclusion", Napi::Function::New(env, replicate_inclusion));
  exports.Set("replicate_interactions", Napi::Function::New(env, replicate_interactions));
  exports.Set("rmse_by_num_trees", Napi::Function::New(env, rmse_by_num_trees));
  exports.Set("figure", Napi::Function::New(env, figure));
  exports.Set("png_of", Napi::Function::New(env, png_of));
  exports.Set("reduce", Napi::Function::New(env, reduce));
  exports.Set("average_prediction", Napi::Function::New(env, average_prediction));
  exports.Set("regression_errors", Napi::Function::New(env, regression_errors));
  exports.Set("quantile_errors", Napi::Function::New(env, quantile_errors));
  exports.Set("classification_errors", Napi::Function::New(env, classification_errors));
  exports.Set("engine_version", BART_VERSION);
  exports.Set("default_options", Napi::Function::New(env, default_options));
  exports.Set("fit", Napi::Function::New(env, fit));
  exports.Set("deserialize", Napi::Function::New(env, deserialize));
  exports.Set("replicates", Napi::Function::New(env, replicates));
  exports.Set("k_fold_cv", Napi::Function::New(env, k_fold_cv));
  exports.Set("regression_k_fold_cv", Napi::Function::New(env, regression_k_fold_cv));
  exports.Set("fit_cv", Napi::Function::New(env, fit_cv));
  exports.Set("fit_extended_cv", Napi::Function::New(env, fit_extended_cv));
  exports.Set("fit_regression_cv", Napi::Function::New(env, fit_regression_cv));
  exports.Set("cv_try_messages", Napi::Function::New(env, cv_try_messages));
  exports.Set("fit_messages", Napi::Function::New(env, fit_messages));
  exports.Set("unreliable_means_warning", Napi::Function::New(env, unreliable_means_warning));
  exports.Set("permutations_warning", Napi::Function::New(env, permutations_warning));
  exports.Set("select_variables_cv", Napi::Function::New(env, select_variables_cv));
  exports.Set("fit_multiclass_cv", Napi::Function::New(env, fit_multiclass_cv));
  exports.Set("multiclass_cv_try_messages", Napi::Function::New(env, multiclass_cv_try_messages));
  exports.Set("multiclass_fit_messages", Napi::Function::New(env, multiclass_fit_messages));
  exports.Set("permutation_test", Napi::Function::New(env, permutation_test));
  exports.Set("linearity_test", Napi::Function::New(env, linearity_test));
  exports.Set("select_variables", Napi::Function::New(env, select_variables));
  exports.Set("default_wrapper_options", Napi::Function::New(env, default_wrapper_options));
  exports.Set("fit_causal", Napi::Function::New(env, fit_causal));
  exports.Set("fit_events", Napi::Function::New(env, fit_events));
  exports.Set("fit_recurrent", Napi::Function::New(env, fit_recurrent));
  exports.Set("fit_hurdle", Napi::Function::New(env, fit_hurdle));
  exports.Set("fit_count", Napi::Function::New(env, fit_count));
  exports.Set("deserialize_wrapper", Napi::Function::New(env, deserialize_wrapper));
  exports.Set("kind_of", Napi::Function::New(env, kind_of));
  exports.Set("fit_multiclass", Napi::Function::New(env, fit_multiclass));
  exports.Set("deserialize_multiclass", Napi::Function::New(env, deserialize_multiclass));
  exports.Set("fit_extended", Napi::Function::New(env, fit_extended));
  exports.Set("fit_ordinal", Napi::Function::New(env, fit_ordinal));
  exports.Set("start_fit", Napi::Function::New(env, start_fit));
  exports.Set("start_extended", Napi::Function::New(env, start_extended));
  exports.Set("start_ordinal", Napi::Function::New(env, start_ordinal));
  exports.Set("start_causal", Napi::Function::New(env, start_causal));
  exports.Set("start_events", Napi::Function::New(env, start_events));
  exports.Set("start_recurrent", Napi::Function::New(env, start_recurrent));
  exports.Set("start_hurdle", Napi::Function::New(env, start_hurdle));
  exports.Set("start_count", Napi::Function::New(env, start_count));
  exports.Set("start_bcf", Napi::Function::New(env, start_bcf));
  exports.Set("start_multiclass", Napi::Function::New(env, start_multiclass));
  exports.Set("start_cv", Napi::Function::New(env, start_cv));
  exports.Set("start_regression_cv", Napi::Function::New(env, start_regression_cv));
  exports.Set("start_ordinal_cv", Napi::Function::New(env, start_ordinal_cv));
  exports.Set("start_multiclass_cv", Napi::Function::New(env, start_multiclass_cv));
  exports.Set("build_text", Napi::Function::New(env, build_text));
  exports.Set("build_stop_text", Napi::Function::New(env, build_stop_text));
  exports.Set("ordinal_function", Napi::Function::New(env, ordinal_function));
  exports.Set("fit_ordinal_cv", Napi::Function::New(env, fit_ordinal_cv));
  exports.Set("ordinal_cv_try_messages", Napi::Function::New(env, ordinal_cv_try_messages));
  exports.Set("deserialize_extended", Napi::Function::New(env, deserialize_extended));
  exports.Set("fit_bcf", Napi::Function::New(env, fit_bcf));
  exports.Set("deserialize_bcf", Napi::Function::New(env, deserialize_bcf));
  exports.Set("multiclass_permutation_test", Napi::Function::New(env, multiclass_permutation_test));
  exports.Set("multiclass_errors", Napi::Function::New(env, multiclass_errors));
  exports.Set("convergence_text", Napi::Function::New(env, convergence_text));
  exports.Set("check_text", Napi::Function::New(env, check_text));
  exports.Set("check_figures", Napi::Function::New(env, check_figures));
  exports.Set("finish_posterior_predictive", Napi::Function::New(env, finish_posterior_predictive));
  exports.Set("summary_with_held_out", Napi::Function::New(env, summary_with_held_out));
  exports.Set("extended_fit_messages", Napi::Function::New(env, extended_fit_messages));
  exports.Set("bcf_fit_messages", Napi::Function::New(env, bcf_fit_messages));
  exports.Set("assumption_tests", Napi::Function::New(env, assumption_tests));
  exports.Set("summarize_draws", Napi::Function::New(env, summarize_draws));
  exports.Set("build_info", Napi::Function::New(env, build_info));
  exports.Set("set_gpu", Napi::Function::New(env, set_gpu));
  exports.Set("gpu_status", Napi::Function::New(env, gpu_status));
  exports.Set("gpu_devices", Napi::Function::New(env, gpu_devices));
  exports.Set("ols_residuals", Napi::Function::New(env, ols_residuals));
  exports.Set("model_matrix", Napi::Function::New(env, model_matrix));
  exports.Set("permutation_stop_after", Napi::Function::New(env, permutation_stop_after));
  return exports;
}

}  // namespace

NODE_API_MODULE(bartmachine, init)
