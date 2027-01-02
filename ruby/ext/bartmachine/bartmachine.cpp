// The compiled part of the gem: the engine's C++ interface (bart.hpp) for the Ruby code in lib/, which has checked and converted the arguments.
// Numbers travel as binary strings (Array#pack). A table is an Array with [name, levels or nil, numbers ("d*") or codes ("l*")] per column.
#include "bart_build.hpp"
#include "bart_extended_models.hpp"
#include "bart_model_checks.hpp"
#include "bart_ordinal_call.hpp"
#include "bart_option_names.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"

#include <rice/rice.hpp>
#include <rice/stl.hpp>

#include <ruby/thread.h>

#include <atomic>
#include <cstring>
#include <exception>
#include <functional>
#include <limits>
#include <memory>
#include <optional>
#include <type_traits>

namespace {

using Rice::detail::protect;

std::string bytes_of(VALUE s) {
  if (!RB_TYPE_P(s, T_STRING)) {
    throw Rice::Exception(rb_eTypeError, "a String was expected");
  }
  return std::string(RSTRING_PTR(s), RSTRING_LEN(s));
}

VALUE binary(const void* from, std::size_t size) { return protect(rb_str_new, static_cast<const char*>(from), static_cast<long>(size)); }

VALUE text(const std::string& s) { return protect(rb_utf8_str_new, s.data(), static_cast<long>(s.size())); }

template <class T>
VALUE packed(const std::vector<T>& x) {
  return binary(x.data(), x.size() * sizeof(T));
}

template <class T>
std::vector<T> unpacked(VALUE s) {
  const std::string bytes = bytes_of(s);
  std::vector<T> x(bytes.size() / sizeof(T));
  if (!x.empty()) {
    std::memcpy(x.data(), bytes.data(), x.size() * sizeof(T));
  }
  return x;
}

long length(VALUE a) {
  if (!RB_TYPE_P(a, T_ARRAY)) {
    throw Rice::Exception(rb_eTypeError, "an Array was expected");
  }
  return RARRAY_LEN(a);
}

std::vector<std::string> texts(VALUE a) {
  std::vector<std::string> out;
  for (long i = 0; i < length(a); i++) {
    out.push_back(bytes_of(rb_ary_entry(a, i)));
  }
  return out;
}

VALUE texts(const std::vector<std::string>& x) {
  VALUE out = protect(rb_ary_new);
  for (const std::string& s : x) {
    protect(rb_ary_push, out, text(s));
  }
  RB_GC_GUARD(out);
  return out;
}

int integer(VALUE v) {
  const long n = protect(rb_num2long, v);
  if (n < std::numeric_limits<int>::min() || n > std::numeric_limits<int>::max()) {
    throw Rice::Exception(rb_eRangeError, "%ld is beyond the range of an integer of 32 bits", n);
  }
  return static_cast<int>(n);
}
double number(VALUE v) { return protect(rb_num2dbl, v); }

// A table with the memory its columns point to
struct Data {
  bart::Table table;
  std::vector<std::vector<double>> numbers;
  std::vector<std::vector<std::int32_t>> codes;

  Data(VALUE columns, int num_rows) {
    table.num_rows = num_rows;
    for (long j = 0; j < length(columns); j++) {
      VALUE column = rb_ary_entry(columns, j);
      if (length(column) != 3) {
        throw std::invalid_argument("a column must be [name, levels, values]");
      }
      bart::Column to;
      to.name = bytes_of(rb_ary_entry(column, 0));
      VALUE levels = rb_ary_entry(column, 1), values = rb_ary_entry(column, 2);
      std::size_t size = 0;
      if (NIL_P(levels)) {
        numbers.push_back(unpacked<double>(values));
        size = numbers.back().size();
        to.numbers = numbers.back().data();
      } else {
        to.levels = texts(levels);
        codes.push_back(unpacked<std::int32_t>(values));
        size = codes.back().size();
        to.codes = codes.back().data();
      }
      if (size != static_cast<std::size_t>(num_rows)) {
        throw std::invalid_argument("the columns of the data have different lengths");
      }
      table.columns.push_back(std::move(to));
    }
  }
};

VALUE look_up(VALUE hash, const char* name) { return protect(rb_hash_lookup, hash, text(name)); }  // nil: not given

void set(int& to, VALUE v) { to = integer(v); }
void set(double& to, VALUE v) { to = number(v); }
void set(bool& to, VALUE v) { to = RTEST(v); }

// Sets those of the options o that were given
void set_options(VALUE given, bart::FitOptions& o) {
  for_each_simple_option(o, [&](const char* name, auto& to) {
    VALUE v = look_up(given, name);
    if (!NIL_P(v)) {
      set(to, v);
    }
  });
  if (o.factor_orders < 0) {
    throw std::invalid_argument("factor_orders must not be negative");
  }
  VALUE v = look_up(given, "mh_prob_steps");
  if (!NIL_P(v)) {
    o.step_weights = unpacked<double>(v);
  }
  v = look_up(given, "cov_prior_vec");
  if (!NIL_P(v)) {
    o.column_weights = unpacked<double>(v);
  }
  v = look_up(given, "s_sq_y");
  if (!NIL_P(v)) {
    set_s_sq_y(o, bytes_of(v));
  }
  v = look_up(given, "response_transform");
  if (!NIL_P(v)) {
    set_response_transform(o, bytes_of(v));
  }
  v = look_up(given, "quantile");
  if (!NIL_P(v)) {
    set_quantile(o, number(v), !NIL_P(look_up(given, "k")));
  }
  v = look_up(given, "nonparametric_errors");
  if (!NIL_P(v)) {
    set(o.nonparametric_errors, v);
  }
  v = look_up(given, "error_prior");  // pairs of a name and a number
  if (!NIL_P(v)) {
    for (long i = 0; i < length(v); i++) {
      VALUE part = rb_ary_entry(v, i);
      set_error_prior(o, bytes_of(rb_ary_entry(part, 0)), number(rb_ary_entry(part, 1)));
    }
  }
  v = look_up(given, "sig_sq_est");
  if (!NIL_P(v)) {
    set_sig_sq_est(o, number(v));
  }
  v = look_up(given, "seed");
  if (!NIL_P(v)) {
    o.seed = integer(v);
    o.has_seed = true;
  }
  v = look_up(given, "keep_leaf_y_avg");  // not in bart_option_names.hpp
  if (!NIL_P(v)) {
    set(o.keep_leaf_y_avg, v);
  }
  v = look_up(given, "interaction_constraints");
  if (!NIL_P(v)) {
    for (long g = 0; g < length(v); g++) {
      o.interaction_constraints.push_back(unpacked<int>(rb_ary_entry(v, g)));
    }
  }
}

bart::FitOptions options(VALUE given, bool classification) {
  bart::FitOptions o;
  o.classification = classification;
  set_options(given, o);
  return o;
}

VALUE options_as_hash(bart::FitOptions o) {
  VALUE out = protect(rb_hash_new);
  const auto add = [&](const char* name, VALUE v) { protect(rb_hash_aset, out, text(name), v); };
  for_each_simple_option(o, [&](const char* name, const auto& value) {
    using T = std::decay_t<decltype(value)>;
    if constexpr (std::is_same_v<T, bool>) {
      add(name, value ? Qtrue : Qfalse);
    } else if constexpr (std::is_same_v<T, int>) {
      add(name, INT2NUM(value));
    } else {
      add(name, protect(rb_float_new, value));
    }
  });
  VALUE steps = protect(rb_ary_new);
  for (const double w : o.step_weights) {
    protect(rb_ary_push, steps, protect(rb_float_new, w));
  }
  add("mh_prob_steps", steps);
  add("keep_leaf_y_avg", o.keep_leaf_y_avg ? Qtrue : Qfalse);  // not in bart_option_names.hpp
  add("s_sq_y", text("mse"));
  add("response_transform", text("none"));
  add("nonparametric_errors", o.nonparametric_errors ? Qtrue : Qfalse);
  add("error_prior", Qnil);
  for (const char* name : {"sig_sq_est", "seed", "cov_prior_vec", "interaction_constraints", "quantile"}) {
    add(name, Qnil);
  }
  RB_GC_GUARD(steps);
  RB_GC_GUARD(out);
  return out;
}

VALUE default_options() { return options_as_hash(bart::FitOptions()); }

// ---- Calls without Ruby's global lock ----------------------------------------------------------------------------------------------
//
// Ruby interrupts a thread (Ctrl+C, Thread#raise, Timeout) by calling ask_to_stop. The engine then, at its next look, takes the lock and lets Ruby do
// what it has to: if that raises, or jumps in another way, the jump is caught, the engine winds down, and it goes on when the C++ frames are gone.

struct Call {
  std::atomic<bool> interrupted{false};
  int state = 0;                // of the jump that was caught
  VALUE progress = Qnil;
  double share = 0;
  bool go_on = true;
  std::function<void()> work;
  std::exception_ptr error;

  static VALUE check_interrupts(VALUE) {
    rb_thread_check_ints();
    return Qnil;
  }
  static VALUE report(VALUE self) {
    Call& c = *reinterpret_cast<Call*>(self);
    c.go_on = rb_funcall(c.progress, rb_intern("call"), 1, rb_float_new(c.share)) != Qfalse;
    return Qnil;
  }
  static void* locked_check(void* self) {
    rb_protect(check_interrupts, Qnil, &static_cast<Call*>(self)->state);
    return nullptr;
  }
  static void* locked_report(void* self) {
    rb_protect(report, reinterpret_cast<VALUE>(self), &static_cast<Call*>(self)->state);
    return nullptr;
  }
  static void ask_to_stop(void* self) { static_cast<Call*>(self)->interrupted = true; }
  static void* unlocked(void* self) {
    Call& c = *static_cast<Call*>(self);
    bart::set_interrupt_check([&c] {
      if (c.interrupted.exchange(false)) {
        rb_thread_call_with_gvl(locked_check, &c);
      }
      return c.state == 0;
    });
    try {
      c.work();
    } catch (...) {
      c.error = std::current_exception();
    }
    bart::set_interrupt_check(nullptr);
    return nullptr;
  }

  void run() {
    // With RB_NOGVL_INTR_FAIL pending interrupts are not handled by Ruby here, which would jump over C++ frames: nothing is run then
    bool done = false;
    while (!done) {
      done = true;
      rb_nogvl(unlocked, this, ask_to_stop, this, RB_NOGVL_INTR_FAIL);
      if (!started()) {
        protect(check_interrupts, Qnil);
        done = false;
      }
    }
    if (state != 0) {
      VALUE raised = rb_errinfo();
      if (state == Rice::JumpException::RUBY_TAG_RAISE && RTEST(raised)) {
        rb_set_errinfo(Qnil);
        throw Rice::Exception(raised);
      }
      // a throw, break or the end of the thread: what it carries stays where Ruby keeps it for the jump
      throw Rice::JumpException(static_cast<Rice::JumpException::ruby_tag_type>(state));
    }
    if (error) {
      try {
        std::rethrow_exception(error);
      } catch (const bart::Interrupted&) {
        throw Rice::Exception(protect(rb_path2class, "BartMachine::Interrupted"), "stopped by the progress function");
      }
    }
  }

 private:
  bool ran_ = false;
  bool started() const { return ran_; }

 public:
  explicit Call(std::function<void()> f) {
    work = [this, f = std::move(f)] {
      ran_ = true;
      f();
    };
  }
};

template <class F>
void run(F f) {
  Call(std::move(f)).run();
}

// f gets the function that tells the engine of the user's progress function
template <class F>
void run_with_progress(VALUE progress, F f) {
  Call* self = nullptr;
  bart::ShareDone report;
  if (!NIL_P(progress)) {
    report = [&self](double share) {
      self->share = share;
      rb_thread_call_with_gvl(Call::locked_report, self);
      return self->state == 0 && self->go_on;
    };
  }
  Call call([&] { f(report); });
  call.progress = progress;
  self = &call;
  call.run();
  RB_GC_GUARD(progress);
}

// ---- The model -----------------------------------------------------------------------------------------------------------------------

VALUE results(const bart::Results& r);

using Model = bart::BartModel;

Model fit(VALUE columns, VALUE y, bool classification, VALUE given, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  std::optional<Model> model;
  run_with_progress(progress, [&](const bart::ShareDone& report) { model = Model::fit(data.table, response.data(), o, num_threads, report); });
  return *model;
}

// num_models more models with the same options (R's bartMachineArr: the fit and these), bit for bit: an Array of Model
VALUE replicates(VALUE columns, VALUE y, bool classification, VALUE given, int num_models, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  std::vector<Model> models;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    models = Model::replicates(data.table, response.data(), o, num_models, num_threads, report);
  });
  Rice::Array out;
  for (Model& m : models) {
    out.push(std::move(m));
  }
  return out.value();
}

Model deserialize(VALUE given) {
  const std::string bytes = bytes_of(given);
  return Model::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
}

VALUE serialize(const Model& model, int version) { return packed(model.serialize(version)); }
VALUE features(const Model& model) { return texts(model.features()); }
// of the two classes, that whose probability is predicted first; empty if there are none
VALUE labels(const Model& model) { return texts(model.labels()); }
void set_labels(Model& model, VALUE given) { model.set_labels(texts(given)); }
VALUE sigsqs(const Model& model) { return packed(model.sigsqs()); }

VALUE columns_of(const Model& model) {
  VALUE out = protect(rb_ary_new);
  for (const bart::TrainingColumn& c : model.columns()) {
    VALUE column = protect(rb_ary_new);
    protect(rb_ary_push, out, column);
    protect(rb_ary_push, column, text(c.name));
    protect(rb_ary_push, column, c.is_factor ? texts(c.levels) : Qnil);
  }
  RB_GC_GUARD(out);
  return out;
}

// summarize_posterior_via: 0 mean, 1 median, 2 mode
VALUE predict(const Model& model, VALUE columns, int num_rows, int num_threads, int summarize_posterior_via) {
  const Data data(columns, num_rows);
  std::vector<double> out(num_rows);
  run([&] { model.predict(data.table, num_threads, out.data(), static_cast<bart::SummarizePosteriorVia>(summarize_posterior_via)); });
  return packed(out);
}

// The average of the predictions of an Array of models at the rows (R's predict() of a bartMachineArr, the engine's average_prediction)
VALUE average_prediction(VALUE models, VALUE columns, int num_rows, int num_threads) {
  std::vector<const Model*> given;
  for (long i = 0; i < length(models); i++) {
    given.push_back(Rice::Data_Object<Model>(rb_ary_entry(models, i)).get());
  }
  const Data data(columns, num_rows);
  std::vector<double> out(num_rows);
  run([&] { Model::average_prediction(given, data.table, num_threads, out.data()); });
  return packed(out);
}

VALUE posterior(const Model& model, VALUE columns, int num_rows, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> out(static_cast<std::size_t>(num_rows) * model.num_samples());
  run([&] { model.posterior(data.table, num_threads, out.data()); });
  return packed(out);
}

VALUE credible_intervals(const Model& model, VALUE columns, int num_rows, double conf_level, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> out(2 * static_cast<std::size_t>(num_rows));
  run([&] { model.credible_intervals(data.table, conf_level, num_threads, out.data()); });
  return packed(out);
}

VALUE prediction_intervals(const Model& model, VALUE columns, int num_rows, double conf_level, int num_draws_per_row, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> out(2 * static_cast<std::size_t>(num_rows));
  run([&] { model.prediction_intervals(data.table, conf_level, num_draws_per_row, num_threads, out.data()); });
  return packed(out);
}

VALUE partial_dependence(const Model& model, VALUE columns, int num_rows, int feature, VALUE at, int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<double> values = unpacked<double>(at);
  std::vector<double> out(values.size() * model.num_samples());
  run([&] { model.partial_dependence(data.table, feature, values, num_threads, out.data()); });
  return packed(out);
}

VALUE inclusion_counts(const Model& model, bool count_trees) {
  std::vector<int> out(model.features().size() * model.num_samples());
  model.inclusion_counts(count_trees, out.data());
  return packed(out);
}

VALUE inclusion_shares(const Model& model, bool count_trees) { return packed(model.inclusion_shares(count_trees)); }

// Of the sparse prior; an error, as in the C interface, if the model has none
VALUE of_sparse_prior(const std::vector<double>& x) {
  if (x.empty()) {
    throw std::invalid_argument("the model has no split probabilities: it was built with sparse: false, or loaded from a file, which does not keep them");
  }
  return packed(x);
}
VALUE split_probabilities(const Model& model) { return of_sparse_prior(model.split_probabilities()); }
VALUE split_concentrations(const Model& model) { return of_sparse_prior(model.split_concentrations()); }

VALUE interaction_counts(const Model& model) {
  std::vector<int> out(model.features().size() * model.features().size());
  model.interaction_counts(out.data());
  return packed(out);
}

// R's summary() text (summary.bartMachine), for this engine's version; labels: none or the names of the levels coded 1 and 0
VALUE summary(const Model& model, VALUE labels, double prob_rule) { return text(model.summary(BART_VERSION, texts(labels), prob_rule)); }

VALUE convergence(const Model& model) {
  const bart::Convergence c = model.convergence();
  return packed(std::vector<double>{c.rhat, c.ess_bulk, c.ess_tail});
}

// The engine's named results of the entries [name, dims, values] that results() made of them
bart::Results results_of(VALUE entries) {
  bart::Results r;
  for (long i = 0; i < length(entries); i++) {
    VALUE entry = rb_ary_entry(entries, i);
    if (length(entry) != 3) {
      throw std::invalid_argument("an entry of the results must be [name, dimensions, values]");
    }
    bart::NamedArray a;
    a.name = bytes_of(rb_ary_entry(entry, 0));
    a.dim = unpacked<int>(rb_ary_entry(entry, 1));
    VALUE values = rb_ary_entry(entry, 2);
    if (RB_TYPE_P(values, T_ARRAY)) {
      a.texts = texts(values);
    } else {
      a.values = unpacked<double>(values);
    }
    r.push_back(std::move(a));
  }
  return r;
}

// ---- R's messages and warnings, as texts; empty: there is nothing to say

VALUE fit_messages(VALUE columns, int num_rows, bool classification, VALUE given, VALUE target_level, bool integer_response) {
  const Data data(columns, num_rows);
  return text(bart::fit_messages(data.table, options(given, classification), bytes_of(target_level), integer_response));
}

VALUE unreliable_means_warning(int num_unreliable, int num_rows) { return text(bart::unreliable_means_warning(num_unreliable, num_rows)); }
VALUE permutations_warning(int num_permutations, double alpha) { return text(bart::permutations_warning(num_permutations, alpha)); }

// of a Model, Wrapper or Multiclass
template <class M>
VALUE new_data_warning(const M& model, VALUE columns, int num_rows) {
  const Data data(columns, num_rows);
  return text(model.new_data_warning(data.table));
}

// of a Wrapper or Bcf that was just fitted
template <class M>
VALUE fit_warning(const M& model) {
  return text(model.fit_warning());
}

// ---- Cross-validation as in R

bart::CvLoss loss_of(int loss) { return static_cast<bart::CvLoss>(loss); }

bart::Grid grid_of(VALUE points, int num_points) {
  bart::Grid grid;
  grid.num_points = num_points;
  const auto take = [&](const char* name, auto& to) {
    VALUE v = look_up(points, name);
    if (!NIL_P(v)) {
      to = unpacked<typename std::decay_t<decltype(to)>::value_type>(v);
    }
  };
  take("k", grid.k);
  take("q", grid.q);
  take("nu", grid.nu);
  take("alpha", grid.alpha);
  take("num_trees", grid.num_trees);
  return grid;
}

// R's k_fold_cv() at the points of a grid; fold: from 1, or empty
VALUE k_fold_cv(VALUE columns, VALUE y, bool classification, VALUE given, VALUE points, int num_points, VALUE fold, int num_folds, int loss,
                double prob_rule, int num_threads, VALUE progress, int summarize_posterior_via) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  const bart::Grid grid = grid_of(points, num_points);
  const std::vector<int> folds = unpacked<int>(fold);
  bart::Results r;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    r = bart::k_fold_cv(data.table, response.data(), o, grid, folds, num_folds, loss_of(loss), prob_rule, num_threads, report,
                        static_cast<bart::SummarizePosteriorVia>(summarize_posterior_via));
  });
  return results(r);
}

// The arguments of R's bartMachineCV() from a Hash with those that were given
bart::CvOptions cv_options(VALUE given) {
  bart::CvOptions cv;
  const auto take = [&](const char* name, auto& to) {
    VALUE v = look_up(given, name);
    if (NIL_P(v)) {
      return;
    }
    using T = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<T, std::vector<double>>) {
      to = unpacked<double>(v);
    } else if constexpr (std::is_same_v<T, std::vector<int>>) {
      to = unpacked<int>(v);
    } else {
      set(to, v);
    }
  };
  take("num_trees_cvs", cv.num_trees_cvs);
  take("k_cvs", cv.k_cvs);
  take("nu_cvs", cv.nu_cvs);
  take("q_cvs", cv.q_cvs);
  take("alpha_cvs", cv.alpha_cvs);
  take("num_cuts_cvs", cv.num_cuts_cvs);
  take("sample_k_cvs", cv.sample_k_cvs);
  take("sparse_cvs", cv.sparse_cvs);
  take("heteroskedastic_cvs", cv.heteroskedastic_cvs);
  take("folds", cv.folds);
  take("num_folds", cv.num_folds);
  take("search_budget", cv.search_budget);
  take("prob_rule", cv.prob_rule);
  take("cv_chain_share", cv.cv_chain_share);
  take("share_models", cv.share_models);
  int search = static_cast<int>(cv.search), loss = static_cast<int>(cv.loss);
  take("search", search);
  take("loss", loss);
  cv.search = static_cast<bart::CvSearch>(search);
  cv.loss = loss_of(loss);
  return cv;
}

// R's bartMachineCV(): [the model, its statistics]
VALUE fit_cv(VALUE columns, VALUE y, bool classification, VALUE given, VALUE cv_given, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  const bart::CvOptions cv = cv_options(cv_given);
  std::optional<bart::CvModel> m;
  run_with_progress(progress, [&](const bart::ShareDone& report) { m = bart::fit_cv(data.table, response.data(), o, cv, num_threads, report); });
  Rice::Array out;
  out.push(std::move(m->model));
  protect(rb_ary_push, out.value(), results(m->stats));
  return out.value();
}

// The same for models of log(y)
VALUE fit_extended_cv(VALUE columns, VALUE y, bool classification, VALUE given, VALUE cv_given, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  const bart::CvOptions cv = cv_options(cv_given);
  std::optional<bart::ExtendedCvModel> m;
  run_with_progress(progress, [&](const bart::ShareDone& report) { m = bart::fit_extended_cv(data.table, response.data(), o, cv, num_threads, report); });
  Rice::Array out;
  out.push(std::move(m->model));
  protect(rb_ary_push, out.value(), results(m->stats));
  return out.value();
}

// What bartMachineCV(verbose = TRUE) prints before the settings are tried (stats nil), or of the one it chose
VALUE cv_messages(bool classification, VALUE given, VALUE cv_given, VALUE stats) {
  const bart::FitOptions o = options(given, classification);
  const bart::CvOptions cv = cv_options(cv_given);
  return text(NIL_P(stats) ? bart::cv_try_messages(o, cv) : bart::cv_win_message(o, cv, results_of(stats)));
}

// R's var_selection_by_permute_cv(); fold: from 1, or empty
VALUE select_variables_cv(VALUE columns, VALUE y, bool classification, VALUE given, VALUE fold, int num_folds, int num_replicates, int num_permutations,
                          int num_trees, double alpha, int num_trees_final, double prob_rule, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  bart::SelectionCvOptions s;
  s.folds = unpacked<int>(fold);
  s.num_folds = num_folds;
  s.num_replicates = num_replicates;
  s.num_permutations = num_permutations;
  s.num_trees = num_trees;
  s.num_trees_final = num_trees_final;
  s.alpha = alpha;
  s.prob_rule = prob_rule;
  bart::Results r;
  run_with_progress(progress, [&](const bart::ShareDone& report) { r = bart::select_variables_cv(data.table, response.data(), o, s, num_threads, report); });
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, texts(bart::features_of(data.table, o)));
  protect(rb_ary_push, out, results(r));
  RB_GC_GUARD(out);
  return out;
}

VALUE permutation_test(VALUE columns, VALUE y, bool classification, VALUE given, VALUE permuted, int num_permutations, int num_threads,
                       VALUE progress, int stop_after) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  const std::vector<int> numbers = unpacked<int>(permuted);
  bart::PermutationTest t;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    t = bart::permutation_test(data.table, response.data(), o, numbers, num_permutations, num_threads, report, stop_after);
  });
  // the fit, the p-value and the permuted fits
  t.permuted_fits.insert(t.permuted_fits.begin(), {t.fit, t.p_value});
  return packed(t.permuted_fits);
}

// R's linearity_test(): a regression without missing values; the fit, the p-value and the fits of the null draws (sign flips)
VALUE linearity_test(VALUE columns, VALUE y, VALUE given, int num_permutations, int num_threads, VALUE progress, int stop_after) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, false);
  bart::PermutationTest t;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    t = bart::linearity_test(data.table, response.data(), o, num_permutations, num_threads, report, stop_after);
  });
  t.permuted_fits.insert(t.permuted_fits.begin(), {t.fit, t.p_value});
  return packed(t.permuted_fits);
}

VALUE select_variables(VALUE columns, VALUE y, bool classification, VALUE given, int num_replicates, int num_permutations, int num_trees,
                       double alpha, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  bart::SelectedVariables s;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    s = bart::select_variables(data.table, response.data(), o, num_replicates, num_permutations, num_trees, alpha, num_threads, report);
  });
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, texts(s.features));
  protect(rb_ary_push, out, packed(s.inclusion));
  for (const std::vector<int>& rule : s.chosen) {
    protect(rb_ary_push, out, packed(rule));
  }
  protect(rb_ary_push, out, packed(s.local_cutoff));
  protect(rb_ary_push, out, packed(std::vector<double>{s.global_max_cutoff}));
  protect(rb_ary_push, out, packed(s.global_se_cutoff));
  RB_GC_GUARD(out);
  return out;
}

// R's bart_machine_convergence_diagnostics(): training data (nil when no rows are checked), num_rows or rows (1-based, packed "l*")
template <class M>  // Model, Multiclass or Extended
VALUE convergence_diagnostics(const M& model, VALUE columns, int table_rows, int num_rows, VALUE rows, double rhat_threshold, double geweke_frac1,
                              double geweke_frac2, double geweke_z_threshold, int num_threads) {
  std::optional<Data> data;
  if (!NIL_P(columns)) {
    data.emplace(columns, table_rows);
  }
  bart::ConvergenceOptions o;
  o.num_rows = num_rows;
  o.rows = unpacked<int>(rows);
  o.rhat_threshold = rhat_threshold;
  o.geweke_frac1 = geweke_frac1;
  o.geweke_frac2 = geweke_frac2;
  o.geweke_z_threshold = geweke_z_threshold;
  const bart::Table* training = data ? &data->table : nullptr;
  bart::Results r;
  run([&] { r = model.convergence_diagnostics(training, o, num_threads); });
  return results(r);
}

// R's print() of convergence diagnostics, of the entries [name, dims, values] that convergence_diagnostics gave
VALUE convergence_text(VALUE entries, int max_rows_shown) { return text(Model::convergence_text(results_of(entries), max_rows_shown)); }

// the leaf of every row in every tree: num_rows x num_samples x num_trees, packed "l*"
VALUE leaves(const Model& model, VALUE columns, int num_rows) {
  const Data data(columns, num_rows);
  std::vector<int> out(static_cast<std::size_t>(num_rows) * model.num_samples() * model.num_trees());
  run([&] { model.leaves(data.table, out.data()); });
  return packed(out);
}

// R's node_prediction_training_data_indices(): new rows x num_samples x num_trees x training rows, a byte each (new_columns nil: the training data)
VALUE same_leaf(const Model& model, VALUE training, int training_rows, VALUE new_columns, int new_rows) {
  const Data train(training, training_rows);
  std::optional<Data> other;
  if (!NIL_P(new_columns)) {
    other.emplace(new_columns, new_rows);
  }
  const std::size_t n = other ? new_rows : training_rows;
  std::vector<unsigned char> out(n * model.num_samples() * model.num_trees() * training_rows);
  const bart::Table* given = other ? &other->table : nullptr;
  run([&] { model.same_leaf(train.table, given, out.data()); });
  return packed(out);
}

// R's get_projection_weights(): new rows x training rows
VALUE projection_weights(const Model& model, VALUE training, int training_rows, VALUE new_columns, int new_rows, int num_threads) {
  const Data train(training, training_rows);
  std::optional<Data> other;
  if (!NIL_P(new_columns)) {
    other.emplace(new_columns, new_rows);
  }
  std::vector<double> out(static_cast<std::size_t>(other ? new_rows : training_rows) * training_rows);
  const bart::Table* given = other ? &other->table : nullptr;
  run([&] { model.projection_weights(train.table, given, num_threads, out.data()); });
  return packed(out);
}

// The same with regression_kludge = TRUE; y: the response of the training data
VALUE scaled_projection_weights(const Model& model, VALUE training, VALUE y, VALUE new_columns, int new_rows, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const int training_rows = static_cast<int>(response.size());
  const Data train(training, training_rows);
  std::optional<Data> other;
  if (!NIL_P(new_columns)) {
    other.emplace(new_columns, new_rows);
  }
  std::vector<double> out(static_cast<std::size_t>(other ? new_rows : training_rows) * training_rows);
  const bart::Table* given = other ? &other->table : nullptr;
  run([&] { model.scaled_projection_weights(train.table, response.data(), given, num_threads, out.data()); });
  return packed(out);
}

// R's extract_raw_node_data() of a sample (0-based): [name, numbers] per column of bart::NodeTable
VALUE node_table(const Model& model, VALUE training, int training_rows, int sample) {
  std::optional<Data> train;
  if (!NIL_P(training)) {
    train.emplace(training, training_rows);
  }
  bart::NodeTable t;
  run([&] { t = model.node_table(train ? &train->table : nullptr, sample); });
  VALUE out = protect(rb_ary_new);
  const auto put = [&](const char* name, const std::vector<double>& v) {
    VALUE entry = protect(rb_ary_new);
    protect(rb_ary_push, out, entry);
    protect(rb_ary_push, entry, text(name));
    protect(rb_ary_push, entry, packed(v));
  };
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
  RB_GC_GUARD(out);
  return out;
}

// the residuals of the least-squares regression of y on the model matrix of the data (R's linearity_test), NaN where a value is missing
VALUE ols_residuals(VALUE columns, VALUE y) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  std::vector<double> r;
  run([&] { r = bart::ols_residuals_of(data.table, response.data()); });
  return packed(r);
}

// R's dummify_data(): [the names of the features, the model matrix (num_rows x features, column-major)]
VALUE model_matrix(VALUE columns, int num_rows, bool classification, VALUE given) {
  const Data data(columns, num_rows);
  const bart::FitOptions o = options(given, classification);
  std::vector<double> values;
  run([&] { values = bart::model_matrix_of(data.table, o); });
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, texts(bart::features_of(data.table, o)));
  protect(rb_ary_push, out, packed(values));
  RB_GC_GUARD(out);
  return out;
}

// ---- What R's functions with plots compute from models of the data: [features, numbers, ...]

VALUE with_features(const Data& data, const bart::FitOptions& o, std::initializer_list<const std::vector<double>*> results) {
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, texts(bart::features_of(data.table, o)));
  for (const std::vector<double>* r : results) {
    protect(rb_ary_push, out, packed(*r));
  }
  RB_GC_GUARD(out);
  return out;
}

VALUE replicate_inclusion(VALUE columns, VALUE y, bool classification, VALUE given, int num_replicates, bool count_trees, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  std::vector<double> shares;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    shares = bart::replicate_inclusion(data.table, response.data(), o, num_replicates, count_trees, num_threads, report);
  });
  return with_features(data, o, {&shares});
}

VALUE replicate_interactions(VALUE columns, VALUE y, bool classification, VALUE given, int num_replicates, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  bart::Interactions counts;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    counts = bart::replicate_interactions(data.table, response.data(), o, num_replicates, num_threads, report);
  });
  return with_features(data, o, {&counts.mean, &counts.sd});
}

VALUE rmse_by_num_trees(VALUE columns, VALUE y, VALUE given, VALUE tree_counts_given, int num_replicates, bool in_sample, double holdout_share, int num_threads,
                        VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, false);
  const std::vector<int> tree_counts = unpacked<int>(tree_counts_given);
  std::vector<double> rmses;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    rmses = bart::rmse_by_num_trees(data.table, response.data(), o, tree_counts, num_replicates, in_sample, holdout_share, num_threads, report);
  });
  return packed(rmses);
}

// ---- Figures: the plots of the R package, rendered by the engine

using bart::plot::Figure;

VALUE figure_json(const Figure& figure) { return text(figure.to_json()); }
VALUE figure_render(const Figure& figure, int width, int height, double scale) { return packed(figure.render(width, height, scale)); }
VALUE figure_png(const Figure& figure, int width, int height, double scale) { return packed(figure.png(width, height, scale)); }

// Sums or means of the rows (of_rows) or columns of an n x m column-major matrix of packed doubles, by the engine: R's averages bit for bit
VALUE reduce(VALUE x, int n, int m, bool of_rows, bool mean, bool skip_nan) {
  const std::vector<double> values = unpacked<double>(x);
  if (n < 0 || m < 0 || values.size() != static_cast<std::size_t>(n) * static_cast<std::size_t>(m)) {
    throw Rice::Exception(rb_eArgError, "the matrix must have n * m numbers");
  }
  return packed(bart::reduce_matrix(values.data(), n, m, of_rows, mean, skip_nan));
}

// The errors of predictions as R computes them (bart_errors_cpp), from packed doubles: {L1, L2, rmse, pseudo R^2} packed; and for a classification
// (y 1 for the class whose probability prob is, predicted when prob > prob_rule) [counts packed as int32, actual x predicted row-major with that class
// first, {misclassified, Brier, log loss} packed]
VALUE regression_errors(VALUE y, VALUE prediction) {
  const std::vector<double> a = unpacked<double>(y), b = unpacked<double>(prediction);
  if (a.size() != b.size()) {
    throw Rice::Exception(rb_eArgError, "there must be one prediction per value of y");
  }
  return packed(bart::regression_error_values(a.data(), b.data(), static_cast<int>(a.size())));
}

// Of a quantile model: {mean check loss, pseudo R^1, share of y at most the prediction} packed
VALUE quantile_errors(VALUE y, VALUE prediction, double quantile) {
  const std::vector<double> a = unpacked<double>(y), b = unpacked<double>(prediction);
  if (a.size() != b.size()) {
    throw Rice::Exception(rb_eArgError, "there must be one prediction per value of y");
  }
  return packed(bart::quantile_error_values(a.data(), b.data(), static_cast<int>(a.size()), quantile));
}

VALUE classification_errors(VALUE y, VALUE prob, double prob_rule) {
  const std::vector<double> a = unpacked<double>(y), b = unpacked<double>(prob);
  if (a.size() != b.size()) {
    throw Rice::Exception(rb_eArgError, "there must be one probability per value of y");
  }
  std::vector<std::int32_t> counts(4);
  const std::vector<double> values = bart::classification_error_values(a.data(), b.data(), static_cast<int>(a.size()), prob_rule, counts.data());
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, packed(counts));
  protect(rb_ary_push, out, packed(values));
  return out;
}

VALUE png_of(VALUE pixels, int width, int height) {
  const std::string rgba = bytes_of(pixels);
  if (width < 1 || height < 1 || rgba.size() != static_cast<std::size_t>(width) * height * 4) {
    throw std::invalid_argument("the pixels must be 4 bytes for each of width x height");
  }
  return packed(bart::plot::png_of(reinterpret_cast<const std::uint8_t*>(rgba.data()), width, height));
}

Figure figure_residuals_qq(VALUE residuals) { return bart::plot::residuals_qq(unpacked<double>(residuals)); }
Figure figure_residuals_vs(VALUE x, VALUE residuals, bool x_is_fitted) {
  return bart::plot::residuals_vs(unpacked<double>(x), unpacked<double>(residuals), x_is_fitted);
}
Figure figure_y_vs_yhat(VALUE y, VALUE y_hat, VALUE lower, VALUE upper, int intervals, double conf_level, bool in_sample) {
  return bart::plot::y_vs_yhat(unpacked<double>(y), unpacked<double>(y_hat), unpacked<double>(lower), unpacked<double>(upper), intervals, conf_level, in_sample);
}
Figure figure_var_importance(VALUE features, VALUE mean, VALUE sd, int num_replicates, int num_plot) {
  return bart::plot::var_importance(texts(features), unpacked<double>(mean), unpacked<double>(sd), num_replicates, num_plot);
}
Figure figure_interactions(VALUE features, VALUE mean, VALUE sd, int num_replicates, int num_plot) {
  return bart::plot::interactions(texts(features), bart::Interactions{unpacked<double>(mean), unpacked<double>(sd)}, num_replicates, num_plot);
}
Figure figure_partial_dependence(VALUE values, VALUE averages, int num_samples, double conf_level, VALUE feature, bool classification) {
  return bart::plot::partial_dependence(unpacked<double>(values), unpacked<double>(averages), num_samples, conf_level, bytes_of(feature), classification);
}
Figure figure_multiclass_partial_dependence(VALUE values, VALUE averages, int num_samples, VALUE labels, double conf_level, VALUE feature) {
  return bart::plot::multiclass_partial_dependence(unpacked<double>(values), unpacked<double>(averages), num_samples, texts(labels), conf_level, bytes_of(feature));
}
Figure figure_multiclass_var_importance(VALUE features, VALUE mean, int num_plot) {
  return bart::plot::multiclass_var_importance(texts(features), unpacked<double>(mean), num_plot);
}
Figure figure_ordinal_permutation_test(double fit, VALUE permuted_fits, double p_value, VALUE title) {
  return bart::plot::ordinal_permutation_test({fit, unpacked<double>(permuted_fits), p_value}, bytes_of(title));
}
Figure figure_multiclass_permutation_test(double fit, VALUE permuted_fits, double p_value, VALUE title) {
  return bart::plot::multiclass_permutation_test({fit, unpacked<double>(permuted_fits), p_value}, bytes_of(title));
}
Figure figure_rmse_by_num_trees(VALUE tree_counts, VALUE rmses, int num_replicates, bool in_sample) {
  return bart::plot::rmse_by_num_trees(unpacked<int>(tree_counts), unpacked<double>(rmses), num_replicates, in_sample);
}
Figure figure_permutation_test(double fit, VALUE permuted_fits, double p_value, bool classification, int num_rows, VALUE title) {
  bart::PermutationTest test;
  test.fit = fit;
  test.permuted_fits = unpacked<double>(permuted_fits);
  test.p_value = p_value;
  return bart::plot::permutation_test(test, classification, num_rows, bytes_of(title));
}
Figure figure_variable_selection(VALUE features, VALUE inclusion, VALUE local, VALUE global_max, VALUE global_se, VALUE local_cutoff,
                                 double global_max_cutoff, VALUE global_se_cutoff, int num_plot) {
  bart::SelectedVariables s;
  s.features = texts(features);
  s.inclusion = unpacked<double>(inclusion);
  s.chosen[0] = unpacked<int>(local);
  s.chosen[1] = unpacked<int>(global_max);
  s.chosen[2] = unpacked<int>(global_se);
  s.local_cutoff = unpacked<double>(local_cutoff);
  s.global_max_cutoff = global_max_cutoff;
  s.global_se_cutoff = unpacked<double>(global_se_cutoff);
  return bart::plot::variable_selection(s, num_plot);
}

// The trees of every kept sample to PNG files in the working directory (R's print_tree_illustrations = TRUE), and the line that R prints before
void print_tree_illustrations(const Model& model) {
  run([&] { bart::plot::print_tree_illustrations(model, "."); });
}
VALUE tree_illustrations_message(const Model& model) { return text(bart::plot::tree_illustrations_message(model)); }

VALUE tree_shapes(const Model& model) {
  std::vector<int> depths(static_cast<std::size_t>(model.num_samples()) * model.num_trees()), num_nodes(depths.size());
  model.tree_shapes(depths.data(), num_nodes.data());
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, packed(depths));
  protect(rb_ary_push, out, packed(num_nodes));
  RB_GC_GUARD(out);
  return out;
}

// The records of the sampler; empty if the model has none
VALUE sigsq_record(const Model& model) {
  std::vector<double> record(model.classification() || model.num_iterations() == 0 ? 0 : static_cast<std::size_t>(model.num_iterations() + 1) * model.num_chains());
  if (!record.empty()) {
    model.sigsq_record(record.data());
  }
  return packed(record);
}
VALUE acceptance_record(const Model& model) {
  std::vector<double> record(model.num_iterations() == 0 ? 0 : static_cast<std::size_t>(model.num_iterations() + 1) * model.num_chains());
  if (!record.empty()) {
    model.acceptance_record(record.data());
  }
  return packed(record);
}

// ---- The models built on the existing fits (bart_wrapper_models.hpp) ------------------------------------------------------------------
//
// Their options are those of a fit and a Hash of those of bart_wrapper_options; results go to Ruby as [name, dimensions ("l*"), numbers ("d*")].

using Wrapper = bart::WrapperModel;

template <class O>
O wrapper_options(VALUE given, VALUE wrapper) {
  O o;
  static_cast<bart::FitOptions&>(o) = options(given, false);
  const auto take = [&](const char* name, auto& to) {
    VALUE v = look_up(wrapper, name);
    if (NIL_P(v)) {
      return;
    }
    using T = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<T, std::vector<double>>) {
      to = unpacked<double>(v);
    } else if constexpr (std::is_same_v<T, std::string>) {
      to = bytes_of(v);
    } else {
      set(to, v);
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

VALUE default_wrapper_options() {
  const bart::CausalFitOptions c;
  const bart::EventFitOptions e;
  const bart::HurdleFitOptions h;
  VALUE out = protect(rb_hash_new);
  const auto add = [&](const char* name, VALUE v) { protect(rb_hash_aset, out, text(name), v); };
  add("conf_level", protect(rb_float_new, c.conf_level));
  add("added_weights", Qnil);
  add("binary", c.binary ? Qtrue : Qfalse);
  add("propensity", INT2NUM(static_cast<int>(c.propensity)));
  add("propensity_scores", Qnil);
  add("overlap_chisq", c.overlap_chisq ? Qtrue : Qfalse);
  add("overlap_cut", protect(rb_float_new, c.overlap_cut));
  add("exclude_flagged", c.exclude_flagged ? Qtrue : Qfalse);
  add("event_level", text(c.event_level));
  add("sparse_covariates_only", c.sparse_covariates_only ? Qtrue : Qfalse);
  add("num_time_points", INT2NUM(e.num_time_points));
  add("log_transform", h.log_transform ? Qtrue : Qfalse);
  const bart::CountFitOptions n;
  add("negative_binomial", n.negative_binomial ? Qtrue : Qfalse);
  add("exposure", Qnil);
  add("prior_sd", protect(rb_float_new, n.prior_sd));
  add("dispersion_prior_a", protect(rb_float_new, n.dispersion_prior_a));
  add("dispersion_prior_b", protect(rb_float_new, n.dispersion_prior_b));
  RB_GC_GUARD(out);
  return out;
}

VALUE results(const bart::Results& r) {
  VALUE out = protect(rb_ary_new);
  for (const bart::NamedArray& a : r) {
    VALUE entry = protect(rb_ary_new);
    protect(rb_ary_push, out, entry);
    protect(rb_ary_push, entry, text(a.name));
    protect(rb_ary_push, entry, packed(a.dim));
    protect(rb_ary_push, entry, a.texts.empty() ? packed(a.values) : texts(a.texts));  // texts: of the checks of models only
  }
  RB_GC_GUARD(out);
  return out;
}

struct Histories {
  std::vector<std::int32_t> offsets;
  std::vector<double> times, end_time;
  bart::EventHistories view;

  Histories(VALUE offsets_, VALUE times_, VALUE end_time_, int num_rows)
      : offsets(unpacked<std::int32_t>(offsets_)), times(unpacked<double>(times_)), end_time(unpacked<double>(end_time_)) {
    if (offsets.size() != static_cast<std::size_t>(num_rows) + 1 || end_time.size() != static_cast<std::size_t>(num_rows) ||
        offsets.back() != static_cast<std::int32_t>(times.size())) {
      throw std::invalid_argument("the histories must have one subject per row of the data");
    }
    view.offsets = offsets.data();
    view.event_times = times.data();
    view.end_time = end_time.data();
  }
};

template <class F>
Wrapper fit_wrapper(VALUE progress, F f) {
  std::optional<Wrapper> model;
  run_with_progress(progress, [&](const bart::ShareDone& report) { model = f(report); });
  return *model;
}

Wrapper fit_causal(VALUE columns, VALUE treatment, VALUE y, VALUE given, VALUE wrapper, int num_threads, VALUE progress) {
  const std::vector<double> z = unpacked<double>(treatment), response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  if (z.size() != response.size()) {
    throw std::invalid_argument("treatment must have an element per row of the data");
  }
  const auto o = wrapper_options<bart::CausalFitOptions>(given, wrapper);
  return fit_wrapper(progress, [&](const bart::ShareDone& report) { return Wrapper::fit_causal(data.table, z.data(), response.data(), o, num_threads, report); });
}

Wrapper fit_events(VALUE columns, VALUE time, VALUE event, VALUE given, VALUE wrapper, int num_threads, VALUE progress) {
  const std::vector<double> t = unpacked<double>(time);
  const std::vector<std::int32_t> e = unpacked<std::int32_t>(event);
  const Data data(columns, static_cast<int>(t.size()));
  if (e.size() != t.size()) {
    throw std::invalid_argument("event must have an element per row of the data");
  }
  const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
  return fit_wrapper(progress, [&](const bart::ShareDone& report) { return Wrapper::fit_events(data.table, t.data(), e.data(), o, num_threads, report); });
}

Wrapper fit_recurrent(VALUE columns, int num_rows, VALUE offsets, VALUE times, VALUE end_time, VALUE given, VALUE wrapper, int num_threads, VALUE progress) {
  const Data data(columns, num_rows);
  const Histories h(offsets, times, end_time, num_rows);
  const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
  return fit_wrapper(progress, [&](const bart::ShareDone& report) { return Wrapper::fit_recurrent(data.table, h.view, o, num_threads, report); });
}

Wrapper fit_hurdle(VALUE columns, VALUE y, VALUE given, VALUE wrapper, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = wrapper_options<bart::HurdleFitOptions>(given, wrapper);
  return fit_wrapper(progress, [&](const bart::ShareDone& report) { return Wrapper::fit_hurdle(data.table, response.data(), o, num_threads, report); });
}

Wrapper fit_count(VALUE columns, VALUE y, VALUE given, VALUE wrapper, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = wrapper_options<bart::CountFitOptions>(given, wrapper);
  return fit_wrapper(progress, [&](const bart::ShareDone& report) { return Wrapper::fit_count(data.table, response.data(), o, num_threads, report); });
}

Wrapper wrapper_deserialize(VALUE given) {
  const std::string bytes = bytes_of(given);
  return Wrapper::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
}

int kind_of(VALUE given) {
  const std::string bytes = bytes_of(given);
  return bart::model_kind_of(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
}

VALUE kind_name(int kind) { return text(bart::kind_name(kind)); }
VALUE wrapper_serialize(const Wrapper& model) { return packed(model.serialize()); }
VALUE wrapper_features(const Wrapper& model) { return texts(model.features()); }
VALUE wrapper_roles(const Wrapper& model) { return texts(model.roles()); }
VALUE wrapper_event_level(const Wrapper& model) { return text(model.event_level()); }
int wrapper_num_trees(const Wrapper& model, VALUE role) { return model.num_trees(bytes_of(role)); }
VALUE wrapper_summary(const Wrapper& model) { return results(model.summary()); }
VALUE wrapper_summary_text(const Wrapper& model) { return text(model.summary_text()); }
VALUE wrapper_fit_results(const Wrapper& model) { return results(model.fit_results()); }

VALUE wrapper_columns(const Wrapper& model) {
  VALUE out = protect(rb_ary_new);
  for (const bart::TrainingColumn& c : model.columns()) {
    VALUE column = protect(rb_ary_new);
    protect(rb_ary_push, out, column);
    protect(rb_ary_push, column, text(c.name));
    protect(rb_ary_push, column, c.is_factor ? texts(c.levels) : Qnil);
  }
  RB_GC_GUARD(out);
  return out;
}

template <class F>
VALUE computed(F f) {
  bart::Results r;
  run([&] { r = f(); });
  return results(r);
}

VALUE causal_effects(const Wrapper& model, VALUE columns, int num_rows, VALUE scores, double conf_level, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> given;
  if (!NIL_P(scores)) {
    given = unpacked<double>(scores);
    if (given.size() != static_cast<std::size_t>(num_rows)) {
      throw std::invalid_argument("there must be one propensity score per row");
    }
  }
  return computed([&] { return model.causal_effects(data.table, NIL_P(scores) ? nullptr : given.data(), conf_level, num_threads); });
}

VALUE event_curves(const Wrapper& model, VALUE columns, int num_rows, double horizon, double conf_level, int num_threads) {
  const Data data(columns, num_rows);
  return computed([&] { return model.event_curves(data.table, horizon, conf_level, num_threads); });
}

VALUE hazard_ratio(const Wrapper& model, VALUE columns_1, int rows_1, VALUE columns_0, int rows_0, int event, double conf_level, int num_threads) {
  const Data one(columns_1, rows_1), zero(columns_0, rows_0);
  return computed([&] { return model.hazard_ratio(one.table, zero.table, event, conf_level, num_threads); });
}

VALUE recurrent(const Wrapper& model, VALUE columns, int num_rows, VALUE offsets, VALUE times, VALUE end_time, double conf_level, int num_threads) {
  const Data data(columns, num_rows);
  const Histories h(offsets, times, end_time, num_rows);
  return computed([&] { return model.recurrent(data.table, h.view, conf_level, num_threads); });
}

VALUE hurdle(const Wrapper& model, VALUE columns, int num_rows, double conf_level, VALUE seed, bool keep_draws, int num_threads) {
  const Data data(columns, num_rows);
  std::int32_t s = 0;
  if (!NIL_P(seed)) {
    s = integer(seed);
  }
  return computed([&] { return model.hurdle(data.table, conf_level, NIL_P(seed) ? nullptr : &s, keep_draws, num_threads); });
}

VALUE count(const Wrapper& model, VALUE columns, int num_rows, VALUE exposure, double conf_level, bool keep_draws, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> given;
  if (!NIL_P(exposure)) {
    given = unpacked<double>(exposure);
    if (given.size() != static_cast<std::size_t>(num_rows)) {
      throw std::invalid_argument("there must be one exposure per row");
    }
  }
  return computed([&] { return model.count(data.table, NIL_P(exposure) ? nullptr : given.data(), conf_level, keep_draws, num_threads); });
}

// ---- Multiclass classification (bart::Multiclass)

bart::MulticlassFitOptions multiclass_options(VALUE given, VALUE multiclass) {
  bart::MulticlassFitOptions o;
  static_cast<bart::FitOptions&>(o) = options(given, false);
  VALUE v = look_up(multiclass, "method");
  if (!NIL_P(v)) o.method = static_cast<bart::MulticlassType>(integer(v));
  v = look_up(multiclass, "class_order");
  if (!NIL_P(v)) o.class_order = unpacked<int>(v);
  v = look_up(multiclass, "reference_class");
  if (!NIL_P(v)) o.reference_class = integer(v);
  v = look_up(multiclass, "gamma_variance");
  if (!NIL_P(v)) o.gamma_variance = number(v);
  v = look_up(multiclass, "phi_df");
  if (!NIL_P(v)) o.phi_df = number(v);
  v = look_up(multiclass, "phi_scale");
  if (!NIL_P(v)) o.phi_scale = number(v);
  v = look_up(multiclass, "num_mc");
  if (!NIL_P(v)) o.num_mc = integer(v);
  return o;
}

using Multi = bart::Multiclass;

Multi fit_multiclass(VALUE columns, VALUE y, VALUE labels, VALUE given, VALUE multiclass, int num_threads, VALUE progress) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(y);
  const Data data(columns, static_cast<int>(codes.size()));
  const std::vector<std::string> names = texts(labels);
  const auto o = multiclass_options(given, multiclass);
  std::optional<Multi> model;
  run_with_progress(progress, [&](const bart::ShareDone& report) { model = Multi::fit(data.table, codes.data(), names, o, num_threads, report); });
  return *model;
}

// R's bartMachineCV() for several classes: [the model, its statistics]
VALUE fit_multiclass_cv(VALUE columns, VALUE y, VALUE labels, VALUE given, VALUE multiclass, VALUE cv_given, int num_threads, VALUE progress) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(y);
  const Data data(columns, static_cast<int>(codes.size()));
  const std::vector<std::string> names = texts(labels);
  const auto o = multiclass_options(given, multiclass);
  const bart::CvOptions cv = cv_options(cv_given);
  std::optional<bart::MulticlassCvModel> m;
  run_with_progress(progress, [&](const bart::ShareDone& report) { m = bart::fit_multiclass_cv(data.table, codes.data(), names, o, cv, num_threads, report); });
  Rice::Array out;
  out.push(std::move(m->model));
  protect(rb_ary_push, out.value(), results(m->stats));
  return out.value();
}

VALUE multiclass_cv_messages(VALUE given, VALUE multiclass, VALUE cv_given, VALUE stats) {
  const auto o = multiclass_options(given, multiclass);
  const bart::CvOptions cv = cv_options(cv_given);
  if (NIL_P(stats)) {
    return text(bart::multiclass_cv_message(o, cv, nullptr));
  }
  const bart::Results r = results_of(stats);
  return text(bart::multiclass_cv_message(o, cv, &r));
}

VALUE multiclass_fit_messages(int num_classes, VALUE given, VALUE multiclass) {
  return text(bart::multiclass_fit_messages(num_classes, multiclass_options(given, multiclass)));
}

VALUE multiclass_convergence_text(const Multi& m, VALUE entries, int max_rows_shown) { return text(m.convergence_text(results_of(entries), max_rows_shown)); }

Multi multiclass_deserialize(VALUE given) {
  const std::string bytes = bytes_of(given);
  return Multi::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
}

VALUE multiclass_serialize(const Multi& m) { return packed(m.serialize()); }
int multiclass_method(const Multi& m) { return static_cast<int>(m.method()); }
VALUE multiclass_labels(const Multi& m) { return texts(m.class_labels()); }
VALUE multiclass_features(const Multi& m) { return texts(m.features()); }
VALUE multiclass_class_order(const Multi& m) { return packed(m.class_order()); }
VALUE multiclass_summary(const Multi& m) { return text(m.summary(BART_VERSION)); }
VALUE multiclass_fit_results(const Multi& m) { return results(m.fit_results()); }
VALUE multiclass_covariances(const Multi& m) { return packed(m.covariances()); }

VALUE multiclass_columns(const Multi& model) {
  VALUE out = protect(rb_ary_new);
  for (const bart::TrainingColumn& c : model.columns()) {
    VALUE column = protect(rb_ary_new);
    protect(rb_ary_push, out, column);
    protect(rb_ary_push, column, text(c.name));
    protect(rb_ary_push, column, c.is_factor ? texts(c.levels) : Qnil);
  }
  RB_GC_GUARD(out);
  return out;
}

// [mean n x K, draws n x S x K or nil]
VALUE multiclass_probabilities(const Multi& m, VALUE columns, int num_rows, int num_threads, bool with_draws) {
  const Data data(columns, num_rows);
  std::vector<double> mean(static_cast<std::size_t>(num_rows) * m.num_classes()), draws(with_draws ? mean.size() * m.num_samples() : 0);
  run([&] { m.probabilities(data.table, num_threads, mean.data(), with_draws ? draws.data() : nullptr); });
  VALUE out = protect(rb_ary_new);
  protect(rb_ary_push, out, packed(mean));
  protect(rb_ary_push, out, with_draws ? packed(draws) : Qnil);
  RB_GC_GUARD(out);
  return out;
}

VALUE multiclass_intervals(const Multi& m, VALUE columns, int num_rows, double conf_level, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> out(static_cast<std::size_t>(num_rows) * 2 * m.num_classes());
  run([&] { m.credible_intervals(data.table, conf_level, num_threads, out.data()); });
  return packed(out);
}

// values x draws x classes
VALUE multiclass_partial_dependence(const Multi& m, VALUE columns, int num_rows, int feature, VALUE at, int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<double> values = unpacked<double>(at);
  std::vector<double> out(values.size() * m.num_samples() * m.num_classes());
  run([&] { m.partial_dependence(data.table, feature, values, num_threads, out.data()); });
  return packed(out);
}

VALUE multiclass_inclusion(const Multi& m, bool count_trees) {
  bart::Results r;
  run([&] { r = m.inclusion(count_trees); });
  return results(r);
}

// the fit, the p-value and the permuted fits
VALUE multiclass_permutation_test(VALUE columns, VALUE y, VALUE labels, VALUE given, VALUE multiclass, VALUE permuted, int num_permutations, int num_threads,
                                  VALUE progress) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(y);
  const Data data(columns, static_cast<int>(codes.size()));
  const std::vector<std::string> names = texts(labels);
  const auto o = multiclass_options(given, multiclass);
  const std::vector<int> numbers = unpacked<int>(permuted);
  bart::PermutationTest t;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    t = bart::multiclass_permutation_test(data.table, codes.data(), names, o, numbers, num_permutations, num_threads, report);
  });
  t.permuted_fits.insert(t.permuted_fits.begin(), {t.fit, t.p_value});
  return packed(t.permuted_fits);
}

VALUE multiclass_errors(VALUE y, VALUE prob, int num_classes) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(y);
  const std::vector<double> p = unpacked<double>(prob);
  if (p.size() != codes.size() * static_cast<std::size_t>(num_classes)) {
    throw std::invalid_argument("the probabilities must have a row per element of y and a column per class");
  }
  return results(Multi::errors(codes.data(), p.data(), static_cast<int>(codes.size()), num_classes));
}

// ---- The models whose sampler does more than the trees, and Bayesian causal forests (bart_extended_models.hpp)
//
// What was given of their options is a Hash; results go to Ruby as those of the models above.

using Extended = bart::ExtendedModel;
using Bcf = bart::BcfModel;

bart::ExtendedFitOptions extended_options(VALUE given, VALUE extended, bool classification) {
  bart::ExtendedFitOptions o;
  o.classification = classification;
  set_options(given, o);
  VALUE v = look_up(extended, "linear_covariates");
  if (!NIL_P(v)) o.linear_covariates = texts(v);
  v = look_up(extended, "random_intercepts");
  if (!NIL_P(v)) o.random_intercepts = bytes_of(v);
  v = look_up(extended, "y_upper");
  if (!NIL_P(v)) o.y_upper = unpacked<double>(v);
  v = look_up(extended, "heteroskedastic");
  if (!NIL_P(v)) set(o.heteroskedastic, v);
  v = look_up(extended, "num_variance_trees");
  if (!NIL_P(v)) set(o.num_variance_trees, v);
  v = look_up(extended, "variance_prior_sd");
  if (!NIL_P(v)) set(o.variance_prior_sd, v);
  v = look_up(extended, "ordinal_link");
  if (!NIL_P(v)) set(o.ordinal_link, v);
  v = look_up(extended, "labels");
  if (!NIL_P(v)) o.labels = texts(v);
  v = look_up(extended, "prob_rule");
  if (!NIL_P(v)) set(o.prob_rule, v);
  return o;
}

Extended fit_extended(VALUE columns, VALUE y, bool classification, VALUE given, VALUE extended, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = extended_options(given, extended, classification);
  std::optional<Extended> model;
  run_with_progress(progress, [&](const bart::ShareDone& report) { model = Extended::fit(data.table, response.data(), o, num_threads, report); });
  return *model;
}

// R's bartMachineCV() of a regression whose models may be heteroskedastic: [the model, a Model or an Extended, its statistics]
VALUE fit_regression_cv(VALUE columns, VALUE y, VALUE given, VALUE extended, VALUE cv_given, int num_threads, VALUE progress) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = extended_options(given, extended, false);
  const bart::CvOptions cv = cv_options(cv_given);
  std::optional<bart::RegressionCvModel> m;
  run_with_progress(progress, [&](const bart::ShareDone& report) { m = bart::fit_regression_cv(data.table, response.data(), o, cv, num_threads, report); });
  Rice::Array out;
  if (m->extended) {
    out.push(std::move(*m->extended));
  } else {
    out.push(std::move(*m->model));
  }
  protect(rb_ary_push, out.value(), results(m->stats));
  return out.value();
}

// k_fold_cv() of a regression that may be heteroskedastic
VALUE regression_k_fold_cv(VALUE columns, VALUE y, VALUE given, VALUE extended, VALUE points, int num_points, VALUE fold, int num_folds, int loss,
                           int num_threads, VALUE progress, int summarize_posterior_via) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = extended_options(given, extended, false);
  const bart::Grid grid = grid_of(points, num_points);
  const std::vector<int> folds = unpacked<int>(fold);
  bart::Results r;
  run_with_progress(progress, [&](const bart::ShareDone& report) {
    r = bart::regression_k_fold_cv(data.table, response.data(), o, grid, folds, num_folds, loss_of(loss), num_threads, report,
                                   static_cast<bart::SummarizePosteriorVia>(summarize_posterior_via));
  });
  return results(r);
}

Extended fit_ordinal(VALUE columns, VALUE level, VALUE given, VALUE extended, int num_threads, VALUE progress) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(level);
  const Data data(columns, static_cast<int>(codes.size()));
  const auto o = extended_options(given, extended, false);
  std::optional<Extended> model;
  run_with_progress(progress, [&](const bart::ShareDone& report) { model = Extended::fit_ordinal(data.table, codes.data(), o, num_threads, report); });
  return *model;
}

// ---- Models that are built in the background. Their thread never uses Ruby, has copies of the data, and is not waited for when a build is freed

using Build = bart::ModelBuild;

template <class F>
Build started(F start) {
  std::optional<Build> build;
  run([&] { build = start(); });
  return *build;
}

Build start_fit(VALUE columns, VALUE y, bool classification, VALUE given, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  return started([&] { return Build::fit(data.table, response.data(), o, num_threads); });
}

Build start_extended(VALUE columns, VALUE y, bool classification, VALUE given, VALUE extended, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = extended_options(given, extended, classification);
  return started([&] { return Build::fit_extended(data.table, response.data(), o, num_threads); });
}

Build start_ordinal(VALUE columns, VALUE level, VALUE given, VALUE extended, int num_threads) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(level);
  const Data data(columns, static_cast<int>(codes.size()));
  const auto o = extended_options(given, extended, false);
  return started([&] { return Build::fit_ordinal(data.table, codes.data(), o, num_threads); });
}

Build start_causal(VALUE columns, VALUE treatment, VALUE y, VALUE given, VALUE wrapper, int num_threads) {
  const std::vector<double> z = unpacked<double>(treatment), response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  if (z.size() != response.size()) {
    throw std::invalid_argument("treatment must have an element per row of the data");
  }
  const auto o = wrapper_options<bart::CausalFitOptions>(given, wrapper);
  return started([&] { return Build::fit_causal(data.table, z.data(), response.data(), o, num_threads); });
}

Build start_events(VALUE columns, VALUE time, VALUE event, VALUE given, VALUE wrapper, int num_threads) {
  const std::vector<double> t = unpacked<double>(time);
  const std::vector<std::int32_t> e = unpacked<std::int32_t>(event);
  const Data data(columns, static_cast<int>(t.size()));
  if (e.size() != t.size()) {
    throw std::invalid_argument("event must have an element per row of the data");
  }
  const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
  return started([&] { return Build::fit_events(data.table, t.data(), e.data(), o, num_threads); });
}

Build start_recurrent(VALUE columns, int num_rows, VALUE offsets, VALUE times, VALUE end_time, VALUE given, VALUE wrapper, int num_threads) {
  const Data data(columns, num_rows);
  const Histories h(offsets, times, end_time, num_rows);
  const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
  return started([&] { return Build::fit_recurrent(data.table, h.view, o, num_threads); });
}

Build start_hurdle(VALUE columns, VALUE y, VALUE given, VALUE wrapper, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = wrapper_options<bart::HurdleFitOptions>(given, wrapper);
  return started([&] { return Build::fit_hurdle(data.table, response.data(), o, num_threads); });
}

Build start_count(VALUE columns, VALUE y, VALUE given, VALUE wrapper, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = wrapper_options<bart::CountFitOptions>(given, wrapper);
  return started([&] { return Build::fit_count(data.table, response.data(), o, num_threads); });
}

Build start_multiclass(VALUE columns, VALUE y, VALUE labels, VALUE given, VALUE multiclass, int num_threads) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(y);
  const Data data(columns, static_cast<int>(codes.size()));
  const std::vector<std::string> names = texts(labels);
  const auto o = multiclass_options(given, multiclass);
  return started([&] { return Build::fit_multiclass(data.table, codes.data(), names, o, num_threads); });
}

Build start_cv(VALUE columns, VALUE y, bool classification, VALUE given, VALUE cv_given, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const bart::FitOptions o = options(given, classification);
  const bart::CvOptions cv = cv_options(cv_given);
  return started([&] { return Build::fit_cv(data.table, response.data(), o, cv, num_threads); });
}

// Also what fit_extended_cv() does
Build start_regression_cv(VALUE columns, VALUE y, VALUE given, VALUE extended, VALUE cv_given, int num_threads) {
  const std::vector<double> response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  const auto o = extended_options(given, extended, false);
  const bart::CvOptions cv = cv_options(cv_given);
  return started([&] { return Build::fit_regression_cv(data.table, response.data(), o, cv, num_threads); });
}

Build start_ordinal_cv(VALUE columns, VALUE level, VALUE given, VALUE extended, VALUE cv_given, int num_threads) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(level);
  const Data data(columns, static_cast<int>(codes.size()));
  const auto o = extended_options(given, extended, false);
  const bart::CvOptions cv = cv_options(cv_given);
  return started([&] { return Build::fit_ordinal_cv(data.table, codes.data(), o, cv, num_threads); });
}

Build start_multiclass_cv(VALUE columns, VALUE y, VALUE labels, VALUE given, VALUE multiclass, VALUE cv_given, int num_threads) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(y);
  const Data data(columns, static_cast<int>(codes.size()));
  const std::vector<std::string> names = texts(labels);
  const auto o = multiclass_options(given, multiclass);
  const bart::CvOptions cv = cv_options(cv_given);
  return started([&] { return Build::fit_multiclass_cv(data.table, codes.data(), names, o, cv, num_threads); });
}

// convergence: also that of the draws so far, which can take a second or two when there are many; other threads of Ruby run meanwhile
VALUE build_progress(const Build& build, bool convergence, bool draws) {
  bart::Results now;
  run([&] { now = build.progress(convergence, draws); });
  return results(now);
}
// of a progress with draws; without panels before the first iteration
Figure figure_build_draws(VALUE progress) { return bart::plot::build_draws(results_of(progress)); }
VALUE build_stats(const Build& build) { return results(build.stats()); }
int build_kind(const Build& build) { return static_cast<int>(build.kind()); }
VALUE build_text(VALUE progress, bool whole) { return text(Build::text(results_of(progress), whole)); }
VALUE build_stop_text(bool was_running) { return text(Build::stop_text(was_running)); }
bool build_wait(const Build& build, double seconds) {
  bool done = false;
  run([&] { done = build.wait(seconds); });
  return done;
}

// ---- Many ordinal models: (columns, packed levels from 0, options, extended options, ...)

// The arguments of one of the functions, from a Hash with the names of bart_ordinal_call.hpp
struct ReadHash {
  VALUE given;
  bool has(const char* name) const { return !NIL_P(look_up(given, name)); }
  double number(const char* name) const {
    double out = 0;
    set(out, look_up(given, name));
    return out;
  }
  std::vector<int> ints(const char* name) const { return unpacked<int>(look_up(given, name)); }
  std::vector<double> doubles(const char* name) const { return unpacked<double>(look_up(given, name)); }
};

// The names of the features and the results
VALUE ordinal_function(VALUE columns, VALUE level, VALUE given, VALUE extended, VALUE what, VALUE arguments, int num_threads, VALUE progress) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(level);
  const Data data(columns, static_cast<int>(codes.size()));
  const auto o = extended_options(given, extended, false);
  const OrdinalCall call(bytes_of(what), ReadHash{arguments});
  bart::Results r;
  run_with_progress(progress, [&](const bart::ShareDone& report) { r = call.run(data.table, codes.data(), o, num_threads, report); });
  Rice::Array out;
  protect(rb_ary_push, out.value(), texts(bart::ordinal_features_of(data.table, o)));
  protect(rb_ary_push, out.value(), results(r));
  return out.value();
}

VALUE fit_ordinal_cv(VALUE columns, VALUE level, VALUE given, VALUE extended, VALUE cv_given, int num_threads, VALUE progress) {
  const std::vector<std::int32_t> codes = unpacked<std::int32_t>(level);
  const Data data(columns, static_cast<int>(codes.size()));
  const auto o = extended_options(given, extended, false);
  const bart::CvOptions cv = cv_options(cv_given);
  std::optional<bart::OrdinalCvModel> m;
  run_with_progress(progress, [&](const bart::ShareDone& report) { m = bart::fit_ordinal_cv(data.table, codes.data(), o, cv, num_threads, report); });
  Rice::Array out;
  out.push(std::move(m->model));
  protect(rb_ary_push, out.value(), results(m->stats));
  return out.value();
}

VALUE ordinal_cv_messages(VALUE given, VALUE extended, VALUE cv_given, VALUE stats) {
  const auto o = extended_options(given, extended, false);
  const bart::CvOptions cv = cv_options(cv_given);
  if (NIL_P(stats)) {
    return text(bart::ordinal_cv_message(o, cv, nullptr));
  }
  const bart::Results r = results_of(stats);
  return text(bart::ordinal_cv_message(o, cv, &r));
}

VALUE extended_partial_dependence(const Extended& model, VALUE columns, int num_rows, int feature, VALUE values, int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<double> at = unpacked<double>(values);
  bart::Results r;
  run_with_progress(Qnil, [&](const bart::ShareDone&) { r = model.partial_dependence(data.table, feature, at, num_threads); });
  return results(r);
}

template <class M>
M deserialized(VALUE given) {
  const std::string bytes = bytes_of(given);
  return M::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
}

VALUE extended_serialize(const Extended& m) { return packed(m.serialize()); }
VALUE extended_labels(const Extended& m) { return texts(m.labels()); }
VALUE extended_linear_covariates(const Extended& m) { return texts(m.linear_covariates()); }
VALUE extended_random_intercepts(const Extended& m) { return text(m.random_intercepts()); }
VALUE extended_groups(const Extended& m) { return texts(m.groups()); }
Model extended_trees(const Extended& m) { return m.trees(); }
VALUE extended_linear_part(const Extended& m) { return results(m.linear_part()); }
VALUE extended_cutpoints(const Extended& m) { return results(m.cutpoints()); }
VALUE extended_error_density(const Extended& m, VALUE grid, double conf_level, int num_threads) {
  const std::vector<double> at = unpacked<double>(grid);
  return computed([&] { return m.error_density(at, conf_level, num_threads); });
}
VALUE extended_fit_results(const Extended& m) { return results(m.fit_results()); }
VALUE extended_summary(const Extended& m) { return text(m.summary(BART_VERSION)); }

VALUE extended_predict(const Extended& m, VALUE columns, int num_rows, double conf_level, bool keep_draws, int num_threads, int summarize_posterior_via) {
  const Data data(columns, num_rows);
  return computed([&] { return m.predict(data.table, conf_level, keep_draws, num_threads, static_cast<bart::SummarizePosteriorVia>(summarize_posterior_via)); });
}

VALUE aft_survival(const Extended& m, VALUE columns, int num_rows, VALUE times, bool log_scale, double horizon, double conf_level, bool keep_draws,
                   int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<double> at = unpacked<double>(times);
  return computed([&] { return m.aft_survival(data.table, at, log_scale, horizon, conf_level, keep_draws, num_threads); });
}

// What R prints before the sampler of these models starts
VALUE extended_fit_messages(VALUE columns, int num_rows, bool classification, VALUE given, VALUE extended, bool ordinal, VALUE target_level, bool integer_response) {
  const Data data(columns, num_rows);
  return text(Extended::fit_messages(data.table, extended_options(given, extended, classification), ordinal, bytes_of(target_level), integer_response));
}

VALUE extended_summary_values(const Extended& m) { return results(m.summary_values()); }
VALUE multiclass_summary_values(const Multi& m) { return results(m.summary_values()); }

// The held-out errors of R's summary() with new_data and new_y (y: packed "d*", of a multiclass model "l*"), and the text of a summary with them
template <class T>
std::vector<T> responses(VALUE y, int num_rows) {
  std::vector<T> out = unpacked<T>(y);
  if (static_cast<int>(out.size()) != num_rows) {
    throw std::invalid_argument("new_y needs one value for every row of new_data");
  }
  return out;
}
VALUE held_out_errors(const Model& m, VALUE columns, int num_rows, VALUE y, double prob_rule, int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<double> given = responses<double>(y, num_rows);
  return computed([&] { return m.held_out_errors(data.table, given.data(), prob_rule, num_threads); });
}
VALUE extended_held_out_errors(const Extended& m, VALUE columns, int num_rows, VALUE y, int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<double> given = responses<double>(y, num_rows);
  return computed([&] { return m.held_out_errors(data.table, given.data(), num_threads); });
}
VALUE multiclass_held_out_errors(const Multi& m, VALUE columns, int num_rows, VALUE y, int num_threads) {
  const Data data(columns, num_rows);
  const std::vector<std::int32_t> given = responses<std::int32_t>(y, num_rows);
  return computed([&] { return m.held_out_errors(data.table, given.data(), num_threads); });
}
VALUE summary_with_held_out(const std::string& summary, VALUE entries) { return text(bart::summary_with_held_out(summary, results_of(entries))); }

// ---- The assumptions about the noise, and the numbers of R's summary()

VALUE summary_values(const Model& model, double prob_rule) {
  bart::Results r;
  run([&] { r = model.summary_values(prob_rule); });
  return results(r);
}

std::vector<bart::AssumptionTest> tests_of(VALUE codes) {
  std::vector<bart::AssumptionTest> out;
  for (const std::int32_t code : unpacked<std::int32_t>(codes)) {
    out.push_back(static_cast<bart::AssumptionTest>(code));
  }
  return out;
}

template <class Options>
void set_seed(Options& o, VALUE seed) {
  o.has_seed = !NIL_P(seed);
  if (o.has_seed) {
    o.seed = integer(seed);
  }
}

VALUE check_homoskedasticity(const Model& model, VALUE columns, int num_rows, VALUE tests, int num_folds, int num_permutations, int num_trees, VALUE seed,
                             int num_threads, VALUE progress) {
  const Data data(columns, num_rows);
  bart::HomoskedasticityOptions o;
  o.tests = tests_of(tests);
  o.num_folds = num_folds;
  o.num_permutations = num_permutations;
  o.num_trees = num_trees;
  set_seed(o, seed);
  bart::Results r;
  run_with_progress(progress, [&](const bart::ShareDone& report) { r = model.check_homoskedasticity(data.table, o, num_threads, report); });
  return results(r);
}

VALUE check_independence(const Model& model, VALUE order, VALUE group, VALUE coordinates, int num_coordinates, VALUE tests, int max_lag, int k_neighbors,
                         int num_permutations, int bart_permutations, int num_trees, VALUE seed, int num_threads, VALUE progress) {
  bart::IndependenceOptions o;
  o.order = unpacked<double>(order);
  o.group = unpacked<std::int32_t>(group);
  o.coordinates = unpacked<double>(coordinates);
  o.num_coordinates = num_coordinates;
  o.tests = tests_of(tests);
  o.max_lag = max_lag;
  o.k_neighbors = k_neighbors;
  o.num_permutations = num_permutations;
  o.bart_permutations = bart_permutations;
  o.num_trees = num_trees;
  set_seed(o, seed);
  bart::Results r;
  run_with_progress(progress, [&](const bart::ShareDone& report) { r = model.check_independence(o, num_threads, report); });
  return results(r);
}

VALUE check_error_normality(const Model& model) {
  bart::Results r;
  run([&] { r = model.check_error_normality(); });
  return results(r);
}

// R's names of the tests by their numbers in the results, each followed by the structure of the rows that it needs
VALUE assumption_tests() {
  std::vector<std::string> out;
  for (int code = 0; code <= static_cast<int>(bart::AssumptionTest::t_test_mean_zero); code++) {
    const auto test = static_cast<bart::AssumptionTest>(code);
    out.emplace_back(bart::assumption_test_name(test));
    out.emplace_back(bart::assumption_test_structure(test));
  }
  return texts(out);
}

// ---- The checks of fitted models (bart_model_checks.hpp)

// The table of [columns, number of rows], or null for nil
std::unique_ptr<Data> optional_data(VALUE v) {
  return NIL_P(v) ? nullptr : std::make_unique<Data>(rb_ary_entry(v, 0), integer(rb_ary_entry(v, 1)));
}

// The options by their names in bart_check_options; those that are not given keep R's defaults
bart::CheckOptions check_options(VALUE given) {
  bart::CheckOptions o;
  const auto take = [&](const char* name, auto& to) {
    VALUE v = look_up(given, name);
    if (NIL_P(v)) {
      return;
    }
    using T = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<T, std::vector<std::string>>) {
      to = texts(v);
    } else if constexpr (std::is_same_v<T, std::vector<double>>) {
      to = unpacked<double>(v);
    } else if constexpr (std::is_same_v<T, std::vector<int>>) {
      to = unpacked<int>(v);
    } else {
      set(to, v);
    }
  };
  take("new_y", o.new_y);
  take("new_exposure", o.new_exposure);
  take("new_y_upper", o.new_y_upper);
  take("new_time", o.new_time);
  take("new_event", o.new_event);
  take("k_folds", o.k_folds);
  take("folds_vec", o.folds_vec);
  take("conf_level", o.conf_level);
  take("num_bins", o.num_bins);
  take("statistics", o.statistics);
  take("statistic_names", o.statistic_names);
  take("out_of_fold", o.out_of_fold);
  take("num_draws", o.num_draws);
  take("times", o.times);
  take("num_groups", o.num_groups);
  take("log_scale", o.log_scale);
  take("estimand", o.estimand);
  take("model_propensity", o.model_propensity);
  take("propensity", o.propensity);
  take("max_depth", o.max_depth);
  take("min_size", o.min_size);
  take("num_sign_flips", o.num_sign_flips);
  take("coverage_level", o.coverage_level);
  set_seed(o, look_up(given, "seed"));
  return o;
}

// name: R's, such as "check_calibration"; training: [columns, number of rows] or nil
template <class M>
VALUE check_model(const M& model, const std::string& name, VALUE training, VALUE given, int num_threads, VALUE progress) {
  const auto old_data = optional_data(training), new_data = optional_data(look_up(given, "new_data")), search_in = optional_data(look_up(given, "search_in"));
  bart::CheckOptions o = check_options(given);
  o.new_data = new_data ? &new_data->table : nullptr;
  o.search_in = search_in ? &search_in->table : nullptr;
  const bart::Table* table = old_data ? &old_data->table : nullptr;
  bart::Results r;
  if (name == "check_extrapolation") {
    run([&] { r = bart::check_extrapolation(model, table, o, num_threads); });
    return results(r);
  }
  const auto f = name == "check_calibration"              ? bart::check_calibration
                 : name == "log_predictive_density"         ? bart::log_predictive_density
                 : name == "check_posterior_predictive"     ? bart::check_posterior_predictive
                 : name == "check_survival_predictions"     ? bart::check_survival_predictions
                 : name == "check_causal_assumptions"       ? bart::check_causal_assumptions
                 : name == "check_systematic_error_regions" ? bart::check_systematic_error_regions
                                                            : nullptr;
  if (f == nullptr) {
    throw std::invalid_argument("there is no check " + name);
  }
  run_with_progress(progress, [&](const bart::ShareDone& report) { r = f(model, table, o, num_threads, report); });
  return results(r);
}

// digits: 0 for R's default
VALUE check_text(VALUE entries, int digits) { return text(bart::check_text(results_of(entries), digits)); }

VALUE check_figures(VALUE entries) {
  const bart::Results check = results_of(entries);
  Rice::Array out;
  for (int which = 0; which < bart::num_check_figures(check); which++) {
    out.push(bart::check_figure(check, which));
  }
  return out.value();
}

VALUE finish_posterior_predictive(VALUE entries, VALUE observed, VALUE replicated) {
  return results(bart::finish_posterior_predictive(results_of(entries), unpacked<double>(observed), unpacked<double>(replicated)));
}

// draws: rows x num_draws, column-major; rows x 4: mean, sd, lower, upper
VALUE summarize_draws(VALUE draws, int rows, int num_draws, double conf_level) {
  const std::vector<double> x = unpacked<double>(draws);
  if (x.size() != static_cast<std::size_t>(rows) * static_cast<std::size_t>(num_draws)) {
    throw std::invalid_argument("the draws do not have so many rows and columns");
  }
  return packed(bart::summarize_draws(x.data(), rows, num_draws, conf_level));
}

VALUE build_info() { return text(bart::build_info()); }
void set_gpu(const std::string& choice) { bart::set_gpu(choice); }
VALUE gpu_status() { return text(bart::gpu_status()); }
VALUE gpu_devices() { return text(bart::gpu_devices_text()); }

VALUE default_bcf_options() {
  const bart::BcfFitOptions o;
  VALUE out = options_as_hash(o);
  const auto add = [&](const char* name, VALUE v) { protect(rb_hash_aset, out, text(name), v); };
  add("num_effect_trees", INT2NUM(o.num_effect_trees));
  add("effect_alpha", protect(rb_float_new, o.effect_alpha));
  add("effect_beta", protect(rb_float_new, o.effect_beta));
  add("effect_k", protect(rb_float_new, o.effect_k));
  add("conf_level", protect(rb_float_new, o.conf_level));
  add("impute", o.impute ? Qtrue : Qfalse);
  RB_GC_GUARD(out);
  return out;
}

bart::BcfFitOptions bcf_options(VALUE given, VALUE bcf) {
  bart::BcfFitOptions o;
  set_options(given, o);
  const auto take = [&](const char* name, auto& to) {
    VALUE v = look_up(bcf, name);
    if (!NIL_P(v)) {
      set(to, v);
    }
  };
  take("num_effect_trees", o.num_effect_trees);
  take("effect_alpha", o.effect_alpha);
  take("effect_beta", o.effect_beta);
  take("effect_k", o.effect_k);
  take("overlap_chisq", o.overlap_chisq);
  take("overlap_cut", o.overlap_cut);
  take("exclude_flagged", o.exclude_flagged);
  take("conf_level", o.conf_level);
  take("impute", o.impute);
  VALUE scores = look_up(bcf, "propensity_scores");
  if (!NIL_P(scores)) {
    o.propensity_scores = unpacked<double>(scores);
  }
  return o;
}

VALUE bcf_fit_messages(VALUE given, VALUE bcf) { return text(Bcf::fit_messages(bcf_options(given, bcf))); }

Bcf fit_bcf(VALUE columns, VALUE treatment, VALUE y, VALUE given, VALUE bcf, int num_threads, VALUE progress) {
  const std::vector<double> z = unpacked<double>(treatment), response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  if (z.size() != response.size()) {
    throw std::invalid_argument("treatment must have an element per row of the data");
  }
  const auto o = bcf_options(given, bcf);
  std::optional<Bcf> model;
  run_with_progress(progress, [&](const bart::ShareDone& report) { model = Bcf::fit(data.table, z.data(), response.data(), o, num_threads, report); });
  return *model;
}

Build start_bcf(VALUE columns, VALUE treatment, VALUE y, VALUE given, VALUE bcf, int num_threads) {
  const std::vector<double> z = unpacked<double>(treatment), response = unpacked<double>(y);
  const Data data(columns, static_cast<int>(response.size()));
  if (z.size() != response.size()) {
    throw std::invalid_argument("treatment must have an element per row of the data");
  }
  const auto o = bcf_options(given, bcf);
  return started([&] { return Build::fit_bcf(data.table, z.data(), response.data(), o, num_threads); });
}

VALUE bcf_serialize(const Bcf& m) { return packed(m.serialize()); }
VALUE bcf_summary(const Bcf& m) { return results(m.summary()); }
VALUE bcf_fit_results(const Bcf& m) { return results(m.fit_results()); }
VALUE bcf_summary_text(const Bcf& m) { return text(m.summary_text()); }

VALUE bcf_columns(const Bcf& model) {
  VALUE out = protect(rb_ary_new);
  for (const bart::TrainingColumn& c : model.columns()) {
    VALUE column = protect(rb_ary_new);
    protect(rb_ary_push, out, column);
    protect(rb_ary_push, column, text(c.name));
    protect(rb_ary_push, column, c.is_factor ? texts(c.levels) : Qnil);
  }
  RB_GC_GUARD(out);
  return out;
}

VALUE bcf_effects(const Bcf& m, VALUE columns, int num_rows, VALUE scores, double conf_level, int num_threads) {
  const Data data(columns, num_rows);
  std::vector<double> given;
  if (!NIL_P(scores)) {
    given = unpacked<double>(scores);
    if (given.size() != static_cast<std::size_t>(num_rows)) {
      throw std::invalid_argument("there must be one propensity score per row");
    }
  }
  return computed([&] { return m.effects(data.table, NIL_P(scores) ? nullptr : given.data(), conf_level, num_threads); });
}

}  // namespace

extern "C" {
RUBY_FUNC_EXPORTED void Init_bartmachine();
}

void Init_bartmachine() {
  Rice::detail::cpp_protect([] {
    Rice::Module top = Rice::define_module("BartMachine");
    Rice::Module core = Rice::define_module_under(top, "Core");
    core.const_set("ENGINE_VERSION", Rice::String(BART_VERSION));
    const auto value = Rice::Return().setValue();
    const auto given = [](const char* name) { return Rice::Arg(name).setValue(); };
    core.define_singleton_function("default_options", &default_options, value);
    core.define_singleton_function("k_fold_cv", &k_fold_cv, value, given("columns"), given("y"), Rice::Arg("classification"), given("options"),
                                   given("points"), Rice::Arg("num_points"), given("fold"), Rice::Arg("num_folds"), Rice::Arg("loss"), Rice::Arg("prob_rule"),
                                   Rice::Arg("num_threads"), given("progress"), Rice::Arg("summarize_posterior_via"));
    core.define_singleton_function("fit_cv", &fit_cv, value, given("columns"), given("y"), Rice::Arg("classification"), given("options"), given("cv"),
                                   Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("fit_extended_cv", &fit_extended_cv, value, given("columns"), given("y"), Rice::Arg("classification"), given("options"),
                                   given("cv"), Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("fit_regression_cv", &fit_regression_cv, value, given("columns"), given("y"), given("options"), given("extended"),
                                   given("cv"), Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("regression_k_fold_cv", &regression_k_fold_cv, value, given("columns"), given("y"), given("options"), given("extended"),
                                   given("points"), Rice::Arg("num_points"), given("fold"), Rice::Arg("num_folds"), Rice::Arg("loss"), Rice::Arg("num_threads"),
                                   given("progress"), Rice::Arg("summarize_posterior_via"));
    core.define_singleton_function("cv_messages", &cv_messages, value, Rice::Arg("classification"), given("options"), given("cv"), given("stats"));
    core.define_singleton_function("select_variables_cv", &select_variables_cv, value, given("columns"), given("y"), Rice::Arg("classification"),
                                   given("options"), given("fold"), Rice::Arg("num_folds"), Rice::Arg("num_replicates"), Rice::Arg("num_permutations"),
                                   Rice::Arg("num_trees"), Rice::Arg("alpha"), Rice::Arg("num_trees_final"), Rice::Arg("prob_rule"), Rice::Arg("num_threads"),
                                   given("progress"));
    core.define_singleton_function("fit_messages", &fit_messages, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("classification"),
                                   given("options"), given("target_level"), Rice::Arg("integer_response"));
    core.define_singleton_function("unreliable_means_warning", &unreliable_means_warning, value, Rice::Arg("num_unreliable"), Rice::Arg("num_rows"));
    core.define_singleton_function("permutations_warning", &permutations_warning, value, Rice::Arg("num_permutations"), Rice::Arg("alpha"));
    core.define_singleton_function("fit_multiclass_cv", &fit_multiclass_cv, value, given("columns"), given("y"), given("labels"), given("options"),
                                   given("multiclass"), given("cv"), Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("multiclass_cv_messages", &multiclass_cv_messages, value, given("options"), given("multiclass"), given("cv"), given("stats"));
    core.define_singleton_function("multiclass_fit_messages", &multiclass_fit_messages, value, Rice::Arg("num_classes"), given("options"), given("multiclass"));
    core.define_singleton_function("permutation_test", &permutation_test, value, given("columns"), given("y"), Rice::Arg("classification"), given("options"),
                                   given("permuted"), Rice::Arg("num_permutations"), Rice::Arg("num_threads"), given("progress"), Rice::Arg("stop_after"));
    core.define_singleton_function("multiclass_permutation_test", &multiclass_permutation_test, value, given("columns"), given("y"), given("labels"),
                                   given("options"), given("multiclass"), given("permuted"), Rice::Arg("num_permutations"), Rice::Arg("num_threads"),
                                   given("progress"));
    core.define_singleton_function("linearity_test", &linearity_test, value, given("columns"), given("y"), given("options"),
                                   Rice::Arg("num_permutations"), Rice::Arg("num_threads"), given("progress"), Rice::Arg("stop_after"));
    core.define_singleton_function("permutation_stop_after", &bart::permutation_stop_after, Rice::Arg("stop_alpha"), Rice::Arg("num_permutations"));
    core.define_singleton_function("convergence_text", &convergence_text, value, given("entries"), Rice::Arg("max_rows_shown"));
    core.define_singleton_function("check_text", &check_text, value, given("entries"), Rice::Arg("digits"));
    core.define_singleton_function("check_figures", &check_figures, value, given("entries"));
    core.define_singleton_function("finish_posterior_predictive", &finish_posterior_predictive, value, given("entries"), given("observed"), given("replicated"));
    core.define_singleton_function("summary_with_held_out", &summary_with_held_out, value, Rice::Arg("summary"), given("entries"));
    core.define_singleton_function("ols_residuals", &ols_residuals, value, given("columns"), given("y"));
    core.define_singleton_function("model_matrix", &model_matrix, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("classification"),
                                   given("options"));
    core.define_singleton_function("select_variables", &select_variables, value, given("columns"), given("y"), Rice::Arg("classification"), given("options"),
                                   Rice::Arg("num_replicates"), Rice::Arg("num_permutations"), Rice::Arg("num_trees"), Rice::Arg("alpha"),
                                   Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("replicate_inclusion", &replicate_inclusion, value, given("columns"), given("y"), Rice::Arg("classification"),
                                   given("options"), Rice::Arg("num_replicates"), Rice::Arg("count_trees"), Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("replicate_interactions", &replicate_interactions, value, given("columns"), given("y"), Rice::Arg("classification"),
                                   given("options"), Rice::Arg("num_replicates"), Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("rmse_by_num_trees", &rmse_by_num_trees, value, given("columns"), given("y"), given("options"), given("tree_counts"),
                                   Rice::Arg("num_replicates"), Rice::Arg("in_sample"), Rice::Arg("holdout_share"), Rice::Arg("num_threads"), given("progress"));
    Rice::define_class_under<Figure>(core, "Figure")
        .define_method("to_json", &figure_json, value)
        .define_method("render", &figure_render, value, Rice::Arg("width"), Rice::Arg("height"), Rice::Arg("scale"))
        .define_method("png", &figure_png, value, Rice::Arg("width"), Rice::Arg("height"), Rice::Arg("scale"));
    core.define_singleton_function("reduce", &reduce, value, given("x"), Rice::Arg("n"), Rice::Arg("m"), Rice::Arg("of_rows"), Rice::Arg("mean"),
                                   Rice::Arg("skip_nan"));
    core.define_singleton_function("average_prediction", &average_prediction, value, given("models"), given("columns"), Rice::Arg("num_rows"),
                                   Rice::Arg("num_threads"));
    core.define_singleton_function("regression_errors", &regression_errors, value, given("y"), given("prediction"));
    core.define_singleton_function("quantile_errors", &quantile_errors, value, given("y"), given("prediction"), given("quantile"));
    core.define_singleton_function("classification_errors", &classification_errors, value, given("y"), given("prob"), Rice::Arg("prob_rule"));
    core.define_singleton_function("png_of", &png_of, value, given("pixels"), Rice::Arg("width"), Rice::Arg("height"));
    core.define_singleton_function("figure_residuals_qq", &figure_residuals_qq, given("residuals"));
    core.define_singleton_function("figure_residuals_vs", &figure_residuals_vs, given("x"), given("residuals"), Rice::Arg("x_is_fitted"));
    core.define_singleton_function("figure_sigsq_trace", &bart::plot::sigsq_trace);
    core.define_singleton_function("figure_acceptance", &bart::plot::acceptance);
    core.define_singleton_function("figure_tree_num_nodes", &bart::plot::tree_num_nodes);
    core.define_singleton_function("figure_tree_depths", &bart::plot::tree_depths);
    core.define_singleton_function("figure_sigsq_histogram", &bart::plot::sigsq_histogram);
    core.define_singleton_function("figure_y_vs_yhat", &figure_y_vs_yhat, given("y"), given("y_hat"), given("lower"), given("upper"), Rice::Arg("intervals"),
                                   Rice::Arg("conf_level"), Rice::Arg("in_sample"));
    core.define_singleton_function("figure_var_importance", &figure_var_importance, given("features"), given("mean"), given("sd"),
                                   Rice::Arg("num_replicates"), Rice::Arg("num_plot"));
    core.define_singleton_function("figure_interactions", &figure_interactions, given("features"), given("mean"), given("sd"), Rice::Arg("num_replicates"),
                                   Rice::Arg("num_plot"));
    core.define_singleton_function("figure_partial_dependence", &figure_partial_dependence, given("values"), given("averages"), Rice::Arg("num_samples"),
                                   Rice::Arg("conf_level"), given("feature"), Rice::Arg("classification"));
    core.define_singleton_function("figure_multiclass_partial_dependence", &figure_multiclass_partial_dependence, given("values"), given("averages"),
                                   Rice::Arg("num_samples"), given("labels"), Rice::Arg("conf_level"), given("feature"));
    core.define_singleton_function("figure_multiclass_var_importance", &figure_multiclass_var_importance, given("features"), given("mean"), Rice::Arg("num_plot"));
    core.define_singleton_function("figure_ordinal_permutation_test", &figure_ordinal_permutation_test, Rice::Arg("fit"), given("permuted_fits"),
                                   Rice::Arg("p_value"), given("title"));
    core.define_singleton_function("ordinal_function", &ordinal_function, value, given("columns"), given("level"), given("options"), given("extended"), given("what"),
                                   given("arguments"), Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("fit_ordinal_cv", &fit_ordinal_cv, value, given("columns"), given("level"), given("options"), given("extended"), given("cv"),
                                   Rice::Arg("num_threads"), given("progress"));
    core.define_singleton_function("ordinal_cv_messages", &ordinal_cv_messages, value, given("options"), given("extended"), given("cv"), given("stats"));
    core.define_singleton_function("figure_multiclass_permutation_test", &figure_multiclass_permutation_test, Rice::Arg("fit"), given("permuted_fits"),
                                   Rice::Arg("p_value"), given("title"));
    core.define_singleton_function("figure_rmse_by_num_trees", &figure_rmse_by_num_trees, given("tree_counts"), given("rmses"), Rice::Arg("num_replicates"),
                                   Rice::Arg("in_sample"));
    core.define_singleton_function("figure_permutation_test", &figure_permutation_test, Rice::Arg("fit"), given("permuted_fits"), Rice::Arg("p_value"),
                                   Rice::Arg("classification"), Rice::Arg("num_rows"), given("title"));
    core.define_singleton_function("figure_variable_selection", &figure_variable_selection, given("features"), given("inclusion"), given("local"),
                                   given("global_max"), given("global_se"), given("local_cutoff"), Rice::Arg("global_max_cutoff"), given("global_se_cutoff"),
                                   Rice::Arg("num_plot"));
    core.define_singleton_function("default_wrapper_options", &default_wrapper_options, value);
    core.define_singleton_function("kind_of", &kind_of, given("bytes"));
    core.define_singleton_function("kind_name", &kind_name, value, Rice::Arg("kind"));
    Rice::define_class_under<Wrapper>(core, "Wrapper")
        .define_method("check", &check_model<Wrapper>, value, Rice::Arg("name"), given("training"), given("options"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit_causal", &fit_causal, given("columns"), given("treatment"), given("y"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit_events", &fit_events, given("columns"), given("time"), given("event"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit_recurrent", &fit_recurrent, given("columns"), Rice::Arg("num_rows"), given("offsets"), given("times"),
                                   given("end_time"), given("options"), given("wrapper"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit_hurdle", &fit_hurdle, given("columns"), given("y"), given("options"), given("wrapper"), Rice::Arg("num_threads"),
                                   given("progress"))
        .define_singleton_function("fit_count", &fit_count, given("columns"), given("y"), given("options"), given("wrapper"), Rice::Arg("num_threads"),
                                   given("progress"))
        .define_singleton_function("deserialize", &wrapper_deserialize, given("bytes"))
        .define_method("serialize", &wrapper_serialize, value)
        .define_method("kind", &Wrapper::kind)
        .define_method("columns", &wrapper_columns, value)
        .define_method("features", &wrapper_features, value)
        .define_method("use_missing_data?", &Wrapper::use_missing_data)
        .define_method("event_level", &wrapper_event_level, value)
        .define_method("roles", &wrapper_roles, value)
        .define_method("num_samples", &Wrapper::num_samples)
        .define_method("num_trees", &wrapper_num_trees, given("role"))
        .define_method("summary", &wrapper_summary, value)
        .define_method("summary_text", &wrapper_summary_text, value)
        .define_method("fit_results", &wrapper_fit_results, value)
        .define_method("new_data_warning", &new_data_warning<Wrapper>, value, given("columns"), Rice::Arg("num_rows"))
        .define_method("fit_warning", &fit_warning<Wrapper>, value)
        .define_method("causal_effects", &causal_effects, value, given("columns"), Rice::Arg("num_rows"), given("scores"), Rice::Arg("conf_level"),
                       Rice::Arg("num_threads"))
        .define_method("event_curves", &event_curves, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("horizon"), Rice::Arg("conf_level"),
                       Rice::Arg("num_threads"))
        .define_method("hazard_ratio", &hazard_ratio, value, given("columns_1"), Rice::Arg("rows_1"), given("columns_0"), Rice::Arg("rows_0"),
                       Rice::Arg("event"), Rice::Arg("conf_level"), Rice::Arg("num_threads"))
        .define_method("recurrent", &recurrent, value, given("columns"), Rice::Arg("num_rows"), given("offsets"), given("times"), given("end_time"),
                       Rice::Arg("conf_level"), Rice::Arg("num_threads"))
        .define_method("hurdle", &hurdle, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("conf_level"), given("seed"), Rice::Arg("keep_draws"),
                       Rice::Arg("num_threads"), Rice::Arg("summarize_posterior_via"))
        .define_method("count", &count, value, given("columns"), Rice::Arg("num_rows"), given("exposure"), Rice::Arg("conf_level"), Rice::Arg("keep_draws"),
                       Rice::Arg("num_threads"));
    core.define_singleton_function("default_bcf_options", &default_bcf_options, value);
    core.define_singleton_function("extended_fit_messages", &extended_fit_messages, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("classification"),
                                   given("options"), given("extended"), Rice::Arg("ordinal"), given("target_level"), Rice::Arg("integer_response"));
    core.define_singleton_function("bcf_fit_messages", &bcf_fit_messages, value, given("options"), given("bcf"));
    core.define_singleton_function("assumption_tests", &assumption_tests, value);
    core.define_singleton_function("summarize_draws", &summarize_draws, value, given("draws"), Rice::Arg("rows"), Rice::Arg("num_draws"), Rice::Arg("conf_level"));
    core.define_singleton_function("build_info", &build_info, value);
    core.define_singleton_function("set_gpu", &set_gpu, Rice::Arg("choice"));
    core.define_singleton_function("gpu_status", &gpu_status, value);
    core.define_singleton_function("gpu_devices", &gpu_devices, value);
    Rice::define_class_under<Build>(core, "Build")
        .define_singleton_function("fit", &start_fit, given("columns"), given("y"), Rice::Arg("classification"), given("options"), Rice::Arg("num_threads"))
        .define_singleton_function("fit_extended", &start_extended, given("columns"), given("y"), Rice::Arg("classification"), given("options"), given("extended"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_ordinal", &start_ordinal, given("columns"), given("level"), given("options"), given("extended"), Rice::Arg("num_threads"))
        .define_singleton_function("fit_causal", &start_causal, given("columns"), given("treatment"), given("y"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_events", &start_events, given("columns"), given("time"), given("event"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_recurrent", &start_recurrent, given("columns"), Rice::Arg("num_rows"), given("offsets"), given("times"), given("end_time"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_hurdle", &start_hurdle, given("columns"), given("y"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_count", &start_count, given("columns"), given("y"), given("options"), given("wrapper"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_bcf", &start_bcf, given("columns"), given("treatment"), given("y"), given("options"), given("bcf"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_multiclass", &start_multiclass, given("columns"), given("y"), given("labels"), given("options"), given("multiclass"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_cv", &start_cv, given("columns"), given("y"), Rice::Arg("classification"), given("options"), given("cv"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_regression_cv", &start_regression_cv, given("columns"), given("y"), given("options"), given("extended"), given("cv"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_ordinal_cv", &start_ordinal_cv, given("columns"), given("level"), given("options"), given("extended"), given("cv"),
                                   Rice::Arg("num_threads"))
        .define_singleton_function("fit_multiclass_cv", &start_multiclass_cv, given("columns"), given("y"), given("labels"), given("options"), given("multiclass"), given("cv"),
                                   Rice::Arg("num_threads"))
        .define_method("progress", &build_progress, value, Rice::Arg("convergence"), Rice::Arg("draws"))
        .define_method("stats", &build_stats, value)
        .define_method("kind", &build_kind)
        .define_method("stop", &Build::stop)
        .define_method("wait", &build_wait, Rice::Arg("seconds"))
        .define_method("plain_model", &Build::model)
        .define_method("extended_model", &Build::extended_model)
        .define_method("multiclass_model", &Build::multiclass_model)
        .define_method("wrapper_model", &Build::wrapper_model)
        .define_method("bcf_model", &Build::bcf_model);
    core.define_singleton_function("build_text", &build_text, value, given("progress"), Rice::Arg("whole"));
    core.define_singleton_function("figure_build_draws", &figure_build_draws, given("progress"));
    core.define_singleton_function("build_stop_text", &build_stop_text, value, Rice::Arg("was_running"));
    Rice::define_class_under<Extended>(core, "Extended")
        .define_method("check", &check_model<Extended>, value, Rice::Arg("name"), given("training"), given("options"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit", &fit_extended, given("columns"), given("y"), Rice::Arg("classification"), given("options"), given("extended"),
                                   Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit_ordinal", &fit_ordinal, given("columns"), given("level"), given("options"), given("extended"),
                                   Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("deserialize", &deserialized<Extended>, given("bytes"))
        .define_method("serialize", &extended_serialize, value)
        .define_method("kind", &Extended::kind)
        .define_method("classification?", &Extended::classification)
        .define_method("ordinal?", &Extended::ordinal)
        .define_method("censored?", &Extended::censored)
        .define_method("log_response?", &Extended::log_response)
        .define_method("quantile", &Extended::quantile)
        .define_method("nonparametric_errors?", &Extended::nonparametric_errors)
        .define_method("heteroskedastic?", &Extended::heteroskedastic)
        .define_method("num_samples", &Extended::num_samples)
        .define_method("labels", &extended_labels, value)
        .define_method("linear_covariates", &extended_linear_covariates, value)
        .define_method("random_intercepts", &extended_random_intercepts, value)
        .define_method("groups", &extended_groups, value)
        .define_method("trees", &extended_trees)
        .define_method("convergence_diagnostics", &convergence_diagnostics<Extended>, value, given("columns"), Rice::Arg("table_rows"), Rice::Arg("num_rows"),
                       given("rows"), Rice::Arg("rhat_threshold"), Rice::Arg("geweke_frac1"), Rice::Arg("geweke_frac2"), Rice::Arg("geweke_z_threshold"),
                       Rice::Arg("num_threads"))
        .define_method("linear_part", &extended_linear_part, value)
        .define_method("cutpoints", &extended_cutpoints, value)
        .define_method("error_density", &extended_error_density, value, given("grid"), Rice::Arg("conf_level"), Rice::Arg("num_threads"))
        .define_method("partial_dependence", &extended_partial_dependence, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("feature"), given("values"),
                       Rice::Arg("num_threads"))
        .define_method("fit_results", &extended_fit_results, value)
        .define_method("summary", &extended_summary, value)
        .define_method("summary_values", &extended_summary_values, value)
        .define_method("held_out_errors", &extended_held_out_errors, value, given("columns"), Rice::Arg("num_rows"), given("y"), Rice::Arg("num_threads"))
        .define_method("new_data_warning", &new_data_warning<Extended>, value, given("columns"), Rice::Arg("num_rows"))
        .define_method("predict", &extended_predict, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("conf_level"), Rice::Arg("keep_draws"),
                       Rice::Arg("num_threads"))
        .define_method("aft_survival", &aft_survival, value, given("columns"), Rice::Arg("num_rows"), given("times"), Rice::Arg("log_scale"),
                       Rice::Arg("horizon"), Rice::Arg("conf_level"), Rice::Arg("keep_draws"), Rice::Arg("num_threads"));
    Rice::define_class_under<Bcf>(core, "Bcf")
        .define_method("check", &check_model<Bcf>, value, Rice::Arg("name"), given("training"), given("options"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit", &fit_bcf, given("columns"), given("treatment"), given("y"), given("options"), given("bcf"), Rice::Arg("num_threads"),
                                   given("progress"))
        .define_singleton_function("deserialize", &deserialized<Bcf>, given("bytes"))
        .define_method("serialize", &bcf_serialize, value)
        .define_method("num_samples", &Bcf::num_samples)
        .define_method("num_trees", &Bcf::num_trees)
        .define_method("num_effect_trees", &Bcf::num_effect_trees)
        .define_method("estimated_propensity?", &Bcf::estimated_propensity)
        .define_method("columns", &bcf_columns, value)
        .define_method("summary", &bcf_summary, value)
        .define_method("fit_results", &bcf_fit_results, value)
        .define_method("summary_text", &bcf_summary_text, value)
        .define_method("new_data_warning", &new_data_warning<Bcf>, value, given("columns"), Rice::Arg("num_rows"))
        .define_method("fit_warning", &fit_warning<Bcf>, value)
        .define_method("effects", &bcf_effects, value, given("columns"), Rice::Arg("num_rows"), given("scores"), Rice::Arg("conf_level"),
                       Rice::Arg("num_threads"));
    core.define_singleton_function("multiclass_errors", &multiclass_errors, value, given("y"), given("prob"), Rice::Arg("num_classes"));
    Rice::define_class_under<Multi>(core, "Multiclass")
        .define_method("check", &check_model<Multi>, value, Rice::Arg("name"), given("training"), given("options"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit", &fit_multiclass, given("columns"), given("y"), given("labels"), given("options"), given("multiclass"),
                                   Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("deserialize", &multiclass_deserialize, given("bytes"))
        .define_method("serialize", &multiclass_serialize, value)
        .define_method("kind", &Multi::kind)
        .define_method("method", &multiclass_method)
        .define_method("class_labels", &multiclass_labels, value)
        .define_method("num_classes", &Multi::num_classes)
        .define_method("num_samples", &Multi::num_samples)
        .define_method("num_trees", &Multi::num_trees)
        .define_method("columns", &multiclass_columns, value)
        .define_method("features", &multiclass_features, value)
        .define_method("class_order", &multiclass_class_order, value)
        .define_method("reference_class", &Multi::reference_class)
        .define_method("summary", &multiclass_summary, value)
        .define_method("summary_values", &multiclass_summary_values, value)
        .define_method("held_out_errors", &multiclass_held_out_errors, value, given("columns"), Rice::Arg("num_rows"), given("y"), Rice::Arg("num_threads"))
        .define_method("fit_results", &multiclass_fit_results, value)
        .define_method("covariances", &multiclass_covariances, value)
        .define_method("new_data_warning", &new_data_warning<Multi>, value, given("columns"), Rice::Arg("num_rows"))
        .define_method("convergence_diagnostics", &convergence_diagnostics<Multi>, value, given("columns"), Rice::Arg("table_rows"), Rice::Arg("num_rows"),
                       given("rows"), Rice::Arg("rhat_threshold"), Rice::Arg("geweke_frac1"), Rice::Arg("geweke_frac2"), Rice::Arg("geweke_z_threshold"),
                       Rice::Arg("num_threads"))
        .define_method("convergence_text", &multiclass_convergence_text, value, given("entries"), Rice::Arg("max_rows_shown"))
        .define_method("probabilities", &multiclass_probabilities, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("num_threads"),
                       Rice::Arg("with_draws"))
        .define_method("partial_dependence", &multiclass_partial_dependence, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("feature"),
                       given("values"), Rice::Arg("num_threads"))
        .define_method("inclusion", &multiclass_inclusion, value, Rice::Arg("count_trees"))
        .define_method("credible_intervals", &multiclass_intervals, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("conf_level"),
                       Rice::Arg("num_threads"));
    Rice::define_class_under<Model>(core, "Model")
        .define_method("check", &check_model<Model>, value, Rice::Arg("name"), given("training"), given("options"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("fit", &fit, given("columns"), given("y"), Rice::Arg("classification"), given("options"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("replicates", &replicates, value, given("columns"), given("y"), Rice::Arg("classification"), given("options"),
                                   Rice::Arg("num_models"), Rice::Arg("num_threads"), given("progress"))
        .define_singleton_function("deserialize", &deserialize, given("bytes"))
        .define_method("classification?", &Model::classification)
        .define_method("num_samples", &Model::num_samples)
        .define_method("num_trees", &Model::num_trees)
        .define_method("serialize", &serialize, value, Rice::Arg("version") = 0)
        .define_method("labels", &labels, value)
        .define_method("set_labels", &set_labels, given("labels"))
        .define_method("features", &features, value)
        .define_method("columns", &columns_of, value)
        .define_method("sigsqs", &sigsqs, value)
        .define_method("inclusion_counts", &inclusion_counts, value, Rice::Arg("count_trees"))
        .define_method("inclusion_shares", &inclusion_shares, value, Rice::Arg("count_trees"))
        .define_method("split_probabilities", &split_probabilities, value)
        .define_method("split_concentrations", &split_concentrations, value)
        .define_method("new_data_warning", &new_data_warning<Model>, value, given("columns"), Rice::Arg("num_rows"))
        .define_method("interaction_counts", &interaction_counts, value)
        .define_method("convergence", &convergence, value)
        .define_method("summary", &summary, value, given("labels"), Rice::Arg("prob_rule"))
        .define_method("summary_values", &summary_values, value, Rice::Arg("prob_rule"))
        .define_method("held_out_errors", &held_out_errors, value, given("columns"), Rice::Arg("num_rows"), given("y"), Rice::Arg("prob_rule"),
                       Rice::Arg("num_threads"))
        .define_method("check_homoskedasticity", &check_homoskedasticity, value, given("columns"), Rice::Arg("num_rows"), given("tests"), Rice::Arg("num_folds"),
                       Rice::Arg("num_permutations"), Rice::Arg("num_trees"), given("seed"), Rice::Arg("num_threads"), given("progress"))
        .define_method("check_independence", &check_independence, value, given("order"), given("group"), given("coordinates"), Rice::Arg("num_coordinates"),
                       given("tests"), Rice::Arg("max_lag"), Rice::Arg("k_neighbors"), Rice::Arg("num_permutations"), Rice::Arg("bart_permutations"),
                       Rice::Arg("num_trees"), given("seed"), Rice::Arg("num_threads"), given("progress"))
        .define_method("check_error_normality", &check_error_normality, value)
        .define_method("num_rows", &Model::num_rows)
        .define_method("print_tree_illustrations", &print_tree_illustrations)
        .define_method("tree_illustrations_message", &tree_illustrations_message, value)
        .define_method("tree_shapes", &tree_shapes, value)
        .define_method("num_iterations", &Model::num_iterations)
        .define_method("num_chains", &Model::num_chains)
        .define_method("num_burn_in", &Model::num_burn_in)
        .define_method("thin", &Model::thin)
        .define_method("sigsq_record", &sigsq_record, value)
        .define_method("acceptance_record", &acceptance_record, value)
        .define_method("predict", &predict, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("num_threads"), Rice::Arg("summarize_posterior_via"))
        .define_method("posterior", &posterior, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("num_threads"))
        .define_method("credible_intervals", &credible_intervals, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("conf_level"), Rice::Arg("num_threads"))
        .define_method("prediction_intervals", &prediction_intervals, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("conf_level"),
                       Rice::Arg("num_draws_per_row"), Rice::Arg("num_threads"))
        .define_method("partial_dependence", &partial_dependence, value, given("columns"), Rice::Arg("num_rows"), Rice::Arg("feature"), given("values"),
                       Rice::Arg("num_threads"))
        .define_method("convergence_diagnostics", &convergence_diagnostics<Model>, value, given("columns"), Rice::Arg("table_rows"), Rice::Arg("num_rows"),
                       given("rows"), Rice::Arg("rhat_threshold"), Rice::Arg("geweke_frac1"), Rice::Arg("geweke_frac2"), Rice::Arg("geweke_z_threshold"),
                       Rice::Arg("num_threads"))
        .define_method("leaves", &leaves, value, given("columns"), Rice::Arg("num_rows"))
        .define_method("same_leaf", &same_leaf, value, given("training"), Rice::Arg("training_rows"), given("new_columns"), Rice::Arg("new_rows"))
        .define_method("projection_weights", &projection_weights, value, given("training"), Rice::Arg("training_rows"), given("new_columns"),
                       Rice::Arg("new_rows"), Rice::Arg("num_threads"))
        .define_method("scaled_projection_weights", &scaled_projection_weights, value, given("training"), given("y"), given("new_columns"),
                       Rice::Arg("new_rows"), Rice::Arg("num_threads"))
        .define_method("node_table", &node_table, value, given("training"), Rice::Arg("training_rows"), Rice::Arg("sample"));
  });
}
