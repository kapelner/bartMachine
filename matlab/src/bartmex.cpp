// The MEX file of the toolbox: bartmachine.internal.bartmex(command, ...), called only by the functions of +bartmachine, which have checked and converted the arguments. It is
// C++ over bart.hpp with the classic C interface of MEX (mex.h), so that Octave runs it as well as MATLAB.
//
// An error leaves MATLAB's MEX interface by a jump that skips C++ destructors. So all work is done in run(), which catches everything and returns a message; only
// when it has returned, and nothing of C++ is left on the stack, does mexFunction() raise the error. Texts go to and from MATLAB as UTF-8 in uint8 arrays,
// since what mxCreateString makes of bytes depends on the locale.
//
// Data: a cell with a cell per column: {name, numbers} or {name, cellstr of values ('' is missing), cellstr of further levels}. Models are kept here and known
// to MATLAB by a number.
#include "bart_build.hpp"
#include "bart_extended_models.hpp"
#include "bart_model_checks.hpp"
#include "bart_ordinal_call.hpp"
#include "bart_option_names.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"

#include "mex.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <map>
#include <memory>
#include <optional>
#include <type_traits>

// make.m gives the version as -DBART_VERSION_NUMBER=2.2.0, as quotes do not survive every way of calling a compiler
#define BART_TEXT_OF(x) #x
#define BART_TEXT(x) BART_TEXT_OF(x)
#define BART_VERSION BART_TEXT(BART_VERSION_NUMBER)

#if defined(BART_OCTAVE)
#include <octave/quit.h>
static bool interrupt_pending() { return octave_interrupt_state != 0; }
#elif defined(BART_MATLAB_INTERRUPT)
extern "C" bool utIsInterruptPending(void);  // of MATLAB's libut: whether Ctrl+C was pressed
static bool interrupt_pending() { return utIsInterruptPending(); }
#else
static bool interrupt_pending() { return false; }
#endif

namespace {

struct Failure : std::runtime_error {
  std::string id;
  Failure(const std::string& id_, const std::string& message) : std::runtime_error(message), id(id_) {}
};

void require(bool ok, const char* message) {
  if (!ok) {
    throw Failure("bartmachine:internal", message);
  }
}

bool is_numbers(const mxArray* a) { return a != nullptr && mxIsDouble(a) && !mxIsComplex(a) && !mxIsSparse(a); }

std::string text_of(const mxArray* a) {
  require(a != nullptr && mxIsChar(a), "a text was expected");
#if defined(BART_OCTAVE)
  char* s = mxArrayToString(a);  // Octave's texts are bytes
#else
  char* s = mxArrayToUTF8String(a);
#endif
  require(s != nullptr, "a text could not be read");
  std::string out(s);
  mxFree(s);
  return out;
}

double scalar_of(const mxArray* a) {
  require(a != nullptr && (is_numbers(a) || mxIsLogical(a)) && mxGetNumberOfElements(a) == 1, "a number was expected");
  return mxGetScalar(a);
}

int integer_of(const mxArray* a, const char* name) {
  const double v = scalar_of(a);
  if (!(v >= -2147483648.0 && v <= 2147483647.0) || v != std::floor(v)) {
    throw std::invalid_argument(std::string(name) + " must be an integer of 32 bits");
  }
  return static_cast<int>(v);
}

std::vector<double> numbers_of(const mxArray* a) {
  require(is_numbers(a), "numbers were expected");
  const double* p = mxGetPr(a);
  return std::vector<double>(p, p + mxGetNumberOfElements(a));
}

std::vector<int> integers_of(const mxArray* a, const char* name, int subtract = 0) {
  std::vector<int> out;
  for (const double v : numbers_of(a)) {
    if (!(v >= -2147483648.0 && v <= 2147483647.0) || v != std::floor(v)) {
      throw std::invalid_argument(std::string(name) + " must be integers");
    }
    out.push_back(static_cast<int>(v) - subtract);
  }
  return out;
}

std::vector<std::string> texts_of(const mxArray* a) {
  require(a != nullptr && mxIsCell(a), "a cell of texts was expected");
  std::vector<std::string> out;
  for (mwSize i = 0; i < mxGetNumberOfElements(a); i++) {
    out.push_back(text_of(mxGetCell(a, i)));
  }
  return out;
}

mxArray* bytes(const unsigned char* from, std::size_t size) {
  mxArray* out = mxCreateNumericMatrix(1, size, mxUINT8_CLASS, mxREAL);
  if (size > 0) {
    std::memcpy(mxGetData(out), from, size);
  }
  return out;
}
mxArray* text(const std::string& s) { return bytes(reinterpret_cast<const unsigned char*>(s.data()), s.size()); }

mxArray* texts(const std::vector<std::string>& x) {
  mxArray* out = mxCreateCellMatrix(1, x.size());
  for (std::size_t i = 0; i < x.size(); i++) {
    mxSetCell(out, i, text(x[i]));
  }
  return out;
}

template <class T>
mxArray* matrix(const std::vector<T>& x, std::size_t rows, std::size_t columns) {
  mxArray* out = mxCreateDoubleMatrix(rows, columns, mxREAL);
  std::copy(x.begin(), x.end(), mxGetPr(out));
  return out;
}

// The levels of a factor: what is among the values or the further levels, sorted by its bytes
std::vector<std::string> sorted_levels(std::vector<std::string> values, const std::vector<std::string>& more = {}) {
  values.insert(values.end(), more.begin(), more.end());
  values.erase(std::remove(values.begin(), values.end(), std::string()), values.end());
  std::sort(values.begin(), values.end());
  values.erase(std::unique(values.begin(), values.end()), values.end());
  return values;
}

// A table. Numbers stay in MATLAB's arrays, which live as long as the call.
struct Data {
  bart::Table table;
  std::vector<std::vector<std::int32_t>> codes;

  explicit Data(const mxArray* columns) {
    require(columns != nullptr && mxIsCell(columns), "the data must be a cell of columns");
    for (mwSize j = 0; j < mxGetNumberOfElements(columns); j++) {
      const mxArray* column = mxGetCell(columns, j);
      require(column != nullptr && mxIsCell(column) && mxGetNumberOfElements(column) >= 2, "a column must be {name, values}");
      bart::Column to;
      to.name = text_of(mxGetCell(column, 0));
      const mxArray* values = mxGetCell(column, 1);
      std::size_t size = 0;
      if (is_numbers(values)) {
        to.numbers = mxGetPr(values);
        size = mxGetNumberOfElements(values);
      } else {
        const std::vector<std::string> given = texts_of(values);
        to.levels = sorted_levels(given, mxGetNumberOfElements(column) > 2 ? texts_of(mxGetCell(column, 2)) : std::vector<std::string>());
        codes.emplace_back();
        for (const std::string& v : given) {
          codes.back().push_back(v.empty() ? -1 : static_cast<std::int32_t>(std::lower_bound(to.levels.begin(), to.levels.end(), v) - to.levels.begin()));
        }
        to.codes = codes.back().data();
        size = given.size();
      }
      if (j == 0) {
        table.num_rows = static_cast<int>(size);
      } else if (size != static_cast<std::size_t>(table.num_rows)) {
        throw std::invalid_argument("the columns of the data have different lengths");
      }
      table.columns.push_back(std::move(to));
    }
  }
};

// ---- Options: a struct with the names of the engine; fields that are not there keep their defaults

const mxArray* field(const mxArray* s, const char* name) {
  const mxArray* f = mxGetField(s, 0, name);
  return f == nullptr || mxIsEmpty(f) ? nullptr : f;
}

void set(const char* name, int& to, const mxArray* v) { to = integer_of(v, name); }
void set(const char*, double& to, const mxArray* v) { to = scalar_of(v); }
void set(const char*, bool& to, const mxArray* v) { to = scalar_of(v) != 0; }

struct Call {
  bart::FitOptions options;
  int num_threads = 1;
  const mxArray* progress = nullptr;  // a function handle
};

// base: the defaults
Call call_of(const mxArray* given, const bart::FitOptions& base = bart::FitOptions()) {
  require(given != nullptr && mxIsStruct(given), "the options must be a struct");
  Call c;
  c.options = base;
  bart::FitOptions& o = c.options;
  for_each_simple_option(o, [&](const char* name, auto& to) {
    if (const mxArray* v = field(given, name)) {
      set(name, to, v);
    }
  });
  if (o.factor_orders < 0) {
    throw std::invalid_argument("factor_orders must not be negative");
  }
  if (const mxArray* v = field(given, "mh_prob_steps")) {
    o.step_weights = numbers_of(v);
  }
  if (const mxArray* v = field(given, "cov_prior_vec")) {
    o.column_weights = numbers_of(v);
  }
  if (const mxArray* v = field(given, "s_sq_y")) {
    set_s_sq_y(o, text_of(v));
  }
  if (const mxArray* v = field(given, "response_transform")) {
    set_response_transform(o, text_of(v));
  }
  if (const mxArray* v = field(given, "quantile")) {
    set_quantile(o, scalar_of(v), field(given, "k") != nullptr);
  }
  if (const mxArray* v = field(given, "nonparametric_errors")) {
    o.nonparametric_errors = scalar_of(v) != 0;
  }
  if (const mxArray* v = field(given, "error_prior")) {  // a struct with some of the parts
    require(mxIsStruct(v), "error_prior must be a struct");
    for (int i = 0; i < mxGetNumberOfFields(v); i++) {
      const char* part = mxGetFieldNameByNumber(v, i);
      if (const mxArray* value = field(v, part)) {
        set_error_prior(o, part, scalar_of(value));
      }
    }
  }
  if (const mxArray* v = field(given, "sig_sq_est")) {
    set_sig_sq_est(o, scalar_of(v));
  }
  if (const mxArray* v = field(given, "seed")) {
    o.seed = integer_of(v, "seed");
    o.has_seed = true;
  }
  if (const mxArray* v = field(given, "interaction_constraints")) {
    require(mxIsCell(v), "interaction_constraints must be a cell");
    for (mwSize g = 0; g < mxGetNumberOfElements(v); g++) {
      o.interaction_constraints.push_back(integers_of(mxGetCell(v, g), "interaction_constraints", 1));
    }
  }
  if (const mxArray* v = field(given, "keep_leaf_y_avg")) {  // not in bart_option_names.hpp
    o.keep_leaf_y_avg = scalar_of(v) != 0;
  }
  if (const mxArray* v = field(given, "classification")) {
    o.classification = scalar_of(v) != 0;
  }
  if (const mxArray* v = field(given, "num_threads")) {
    c.num_threads = integer_of(v, "num_threads");
  }
  c.progress = field(given, "progress");
  return c;
}

mxArray* default_options() {
  bart::FitOptions o;
  std::vector<const char*> names;
  for_each_simple_option(o, [&](const char* name, const auto&) { names.push_back(name); });
  for (const char* name : {"mh_prob_steps", "keep_leaf_y_avg", "s_sq_y", "response_transform", "nonparametric_errors", "error_prior", "sig_sq_est", "seed", "cov_prior_vec",
                           "interaction_constraints", "quantile"}) {
    names.push_back(name);
  }
  mxArray* out = mxCreateStructMatrix(1, 1, static_cast<int>(names.size()), names.data());
  for_each_simple_option(o, [&](const char* name, const auto& value) {
    if constexpr (std::is_same_v<std::decay_t<decltype(value)>, bool>) {
      mxSetField(out, 0, name, mxCreateLogicalScalar(value));
    } else {
      mxSetField(out, 0, name, mxCreateDoubleScalar(value));
    }
  });
  mxSetField(out, 0, "mh_prob_steps", matrix(o.step_weights, 1, o.step_weights.size()));
  mxSetField(out, 0, "keep_leaf_y_avg", mxCreateLogicalScalar(o.keep_leaf_y_avg));  // not in bart_option_names.hpp
  mxSetField(out, 0, "s_sq_y", mxCreateString("mse"));
  mxSetField(out, 0, "response_transform", mxCreateString("none"));
  mxSetField(out, 0, "nonparametric_errors", mxCreateLogicalScalar(o.nonparametric_errors));
  return out;  // the others are empty: not set
}

// ---- Stopping: Ctrl+C, and a progress function of the user that returns false or fails

struct Watch {
  const mxArray* progress;
  bool interrupted = false;
  std::string error;  // of the progress function

  explicit Watch(const mxArray* progress_) : progress(progress_) {
    bart::set_interrupt_check([this] {
      interrupted = interrupted || interrupt_pending();
      return !interrupted;
    });
  }
  ~Watch() { bart::set_interrupt_check(nullptr); }
  Watch(const Watch&) = delete;
  Watch& operator=(const Watch&) = delete;

  bart::ShareDone report() {
    if (progress == nullptr) {
      return nullptr;
    }
    return [this](double share) {
      mxArray* arguments[2] = {const_cast<mxArray*>(progress), mxCreateDoubleScalar(share)};
      mxArray* answer = nullptr;
      // callProgress.m copes with functions that return nothing. The trap keeps an error of the function from jumping out of here.
      mxArray* failed = mexCallMATLABWithTrap(1, &answer, 2, arguments, "bartmachine.internal.callProgress");
      mxDestroyArray(arguments[1]);
      bool go_on = true;
      if (failed != nullptr) {  // callProgress.m itself failed
        error = "the progress function could not be called";
        go_on = false;
      } else if (answer != nullptr) {
        if (mxIsChar(answer)) {  // the message of its error
          error = "the progress function failed: " + text_of(answer);
          go_on = false;
        } else {
          go_on = !(mxIsLogicalScalar(answer) && !mxIsLogicalScalarTrue(answer));
        }
        mxDestroyArray(answer);
      }
      return go_on;
    };
  }
  // What an Interrupted of the engine was
  [[noreturn]] void fail() const {
    if (!error.empty()) {
      throw Failure("bartmachine:progress", error);
    }
    throw Failure("bartmachine:interrupted", interrupted ? "interrupted" : "stopped by the progress function");
  }
};

// Runs f(report), which may be stopped
template <class F>
void watched(const mxArray* progress, F f) {
  Watch watch(progress);
  try {
    f(watch.report());
  } catch (const bart::Interrupted&) {
    watch.fail();
  }
}

// ---- Models

std::map<double, bart::BartModel>& models() {
  static std::map<double, bart::BartModel> all;
  return all;
}
double last_number = 0;

// The models built on the existing fits, and multiclass models, by the same numbering
std::map<double, bart::WrapperModel>& wrappers() {
  static std::map<double, bart::WrapperModel> all;
  return all;
}
std::map<double, bart::Multiclass>& multiclasses() {
  static std::map<double, bart::Multiclass> all;
  return all;
}

// The models with additions to the sampler, and Bayesian causal forests
std::map<double, bart::ExtendedModel>& extended_models() {
  static std::map<double, bart::ExtendedModel> all;
  return all;
}
std::map<double, bart::BcfModel>& causal_forests() {
  static std::map<double, bart::BcfModel> all;
  return all;
}

// Models that are built in the background
std::map<double, bart::ModelBuild>& builds() {
  static std::map<double, bart::ModelBuild> all;
  return all;
}
const bart::ModelBuild& build_of(const mxArray* number) {
  const auto found = builds().find(scalar_of(number));
  if (found == builds().end()) {
    throw Failure("bartmachine:closed", "the build was deleted, or it is of another session");
  }
  return found->second;
}

void lock() {
  if (!mexIsLocked()) {
    mexLock();  // "clear all" must not take the models away
  }
}
void unlock_if_none() {
  if (models().empty() && wrappers().empty() && multiclasses().empty() && extended_models().empty() && causal_forests().empty() && builds().empty() && mexIsLocked()) {
    bart::ModelBuild::end_all();  // waits for the threads of builds that were given up, as "clear mex" may now unload this file
    mexUnlock();
  }
}

mxArray* keep(bart::BartModel model) {
  models().emplace(++last_number, std::move(model));
  lock();
  return mxCreateDoubleScalar(last_number);
}
mxArray* keep_wrapper(bart::WrapperModel model) {
  wrappers().emplace(++last_number, std::move(model));
  lock();
  return mxCreateDoubleScalar(last_number);
}
mxArray* keep_multiclass(bart::Multiclass model) {
  multiclasses().emplace(++last_number, std::move(model));
  lock();
  return mxCreateDoubleScalar(last_number);
}
mxArray* keep_extended(bart::ExtendedModel model) {
  extended_models().emplace(++last_number, std::move(model));
  lock();
  return mxCreateDoubleScalar(last_number);
}
mxArray* keep_causal_forest(bart::BcfModel model) {
  causal_forests().emplace(++last_number, std::move(model));
  lock();
  return mxCreateDoubleScalar(last_number);
}
mxArray* keep_build(bart::ModelBuild build) {
  builds().emplace(++last_number, std::move(build));
  lock();
  return mxCreateDoubleScalar(last_number);
}
template <class M>
const M& found_in(const std::map<double, M>& all, const mxArray* number) {
  const auto found = all.find(scalar_of(number));
  if (found == all.end()) {
    throw Failure("bartmachine:closed", "the model was closed, or it is of another session");
  }
  return found->second;
}

// Results as a struct with a field per name: a vector as a column, a matrix as a matrix, texts as a cell
mxArray* results_of(const bart::Results& r) {
  std::vector<const char*> names;
  for (const bart::NamedArray& a : r) {
    names.push_back(a.name.c_str());
  }
  mxArray* out = mxCreateStructMatrix(1, 1, static_cast<int>(names.size()), names.data());
  for (const bart::NamedArray& a : r) {
    const std::size_t rows = a.dim.size() == 2 ? a.dim[0] : a.values.size(), columns = a.dim.size() == 2 ? a.dim[1] : 1;
    mxSetField(out, 0, a.name.c_str(), a.texts.empty() ? matrix(a.values, rows, columns) : texts(a.texts));
  }
  return out;
}

mxArray* columns_info(const std::vector<bart::TrainingColumn>& columns, mxArray* out) {
  const std::size_t p = columns.size();
  mxArray* column_names = mxCreateCellMatrix(1, p);
  mxArray* levels = mxCreateCellMatrix(1, p);
  mxArray* is_factor = mxCreateLogicalMatrix(1, p);
  for (std::size_t j = 0; j < p; j++) {
    mxSetCell(column_names, j, text(columns[j].name));
    mxSetCell(levels, j, texts(columns[j].levels));
    mxGetLogicals(is_factor)[j] = columns[j].is_factor;
  }
  mxSetField(out, 0, "column_names", column_names);
  mxSetField(out, 0, "column_levels", levels);
  mxSetField(out, 0, "is_factor", is_factor);
  return out;
}

// The options of bart_wrapper_options from a struct with their names in C; fields that are not there keep their defaults
template <class O>
O wrapper_options_of(const bart::FitOptions& base, const mxArray* given) {
  require(given != nullptr && mxIsStruct(given), "the options of the model must be a struct");
  O o;
  static_cast<bart::FitOptions&>(o) = base;
  const auto take = [&](const char* name, auto& to) {
    const mxArray* v = field(given, name);
    if (v == nullptr) {
      return;
    }
    using T = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<T, std::vector<double>>) {
      to = numbers_of(v);
    } else if constexpr (std::is_same_v<T, std::string>) {
      to = text_of(v);
    } else {
      set(name, to, v);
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
    take("sparse_covariates_only", o.sparse_covariates_only);
    take("event_level", o.event_level);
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
    std::vector<double> prior{o.dispersion_prior_a, o.dispersion_prior_b};
    take("dispersion_prior", prior);
    if (prior.size() != 2) {
      throw std::invalid_argument("DispersionPrior must be two positive numbers");
    }
    o.dispersion_prior_a = prior[0];
    o.dispersion_prior_b = prior[1];
  }
  return o;
}

bart::MulticlassFitOptions multiclass_options_of(const bart::FitOptions& base, const mxArray* given) {
  require(given != nullptr && mxIsStruct(given), "the options of the model must be a struct");
  bart::MulticlassFitOptions o;
  static_cast<bart::FitOptions&>(o) = base;
  if (const mxArray* v = field(given, "method")) o.method = static_cast<bart::MulticlassType>(integer_of(v, "Method"));
  if (const mxArray* v = field(given, "class_order")) o.class_order = integers_of(v, "ClassOrder");
  if (const mxArray* v = field(given, "reference_class")) o.reference_class = integer_of(v, "ReferenceClass");
  if (const mxArray* v = field(given, "gamma_variance")) o.gamma_variance = scalar_of(v);
  if (const mxArray* v = field(given, "phi_df")) o.phi_df = scalar_of(v);
  if (const mxArray* v = field(given, "phi_scale")) o.phi_scale = scalar_of(v);
  if (const mxArray* v = field(given, "num_mc")) o.num_mc = integer_of(v, "NumMc");
  return o;
}

// The options of bart::CvOptions from a struct with their names; fields that are not there keep R's defaults
bart::CvOptions cv_options_of(const mxArray* given) {
  require(given != nullptr && mxIsStruct(given), "the options of the cross-validation must be a struct");
  bart::CvOptions o;
  if (const mxArray* v = field(given, "num_trees_cvs")) o.num_trees_cvs = integers_of(v, "NumTreesCvs");
  if (const mxArray* v = field(given, "k_cvs")) o.k_cvs = numbers_of(v);
  if (const mxArray* v = field(given, "nu_cvs")) o.nu_cvs = numbers_of(v);
  if (const mxArray* v = field(given, "q_cvs")) o.q_cvs = numbers_of(v);
  if (const mxArray* v = field(given, "alpha_cvs")) o.alpha_cvs = numbers_of(v);
  if (const mxArray* v = field(given, "num_cuts_cvs")) o.num_cuts_cvs = integers_of(v, "NumCutsCvs");
  if (const mxArray* v = field(given, "sample_k_cvs")) o.sample_k_cvs = integers_of(v, "SampleKCvs");
  if (const mxArray* v = field(given, "sparse_cvs")) o.sparse_cvs = integers_of(v, "SparseCvs");
  if (const mxArray* v = field(given, "heteroskedastic_cvs")) o.heteroskedastic_cvs = integers_of(v, "HeteroskedasticCvs");
  if (const mxArray* v = field(given, "folds")) o.folds = integers_of(v, "Folds");
  if (const mxArray* v = field(given, "num_folds")) o.num_folds = integer_of(v, "KFolds");
  if (const mxArray* v = field(given, "search")) o.search = static_cast<bart::CvSearch>(integer_of(v, "Search"));
  if (const mxArray* v = field(given, "search_budget")) o.search_budget = integer_of(v, "SearchBudget");
  if (const mxArray* v = field(given, "loss")) o.loss = static_cast<bart::CvLoss>(integer_of(v, "Loss"));
  if (const mxArray* v = field(given, "prob_rule")) o.prob_rule = scalar_of(v);
  if (const mxArray* v = field(given, "cv_chain_share")) o.cv_chain_share = scalar_of(v);
  if (const mxArray* v = field(given, "share_models")) o.share_models = scalar_of(v) != 0;
  return o;
}

// The classes of the rows, their labels, and the options of a multiclass model
struct MulticlassProblem {
  Data data;
  std::vector<std::int32_t> codes;
  std::vector<std::string> labels;
  Call call;
  bart::MulticlassFitOptions options;
  MulticlassProblem(const mxArray* columns, const mxArray* classes, const mxArray* names, const mxArray* given, const mxArray* own)
      : data(columns), labels(texts_of(names)), call(call_of(given)), options(multiclass_options_of(call.options, own)) {
    for (const int v : integers_of(classes, "the classes")) {
      codes.push_back(v);
    }
    if (codes.size() != static_cast<std::size_t>(data.table.num_rows)) {
      throw std::invalid_argument("y must have an element per row of the data");
    }
  }
};

// What an extended model has besides its trees, from a struct with the names of the engine; fields that are not there keep their defaults
bart::ExtendedFitOptions extended_options_of(const bart::FitOptions& base, const mxArray* given, int num_rows) {
  require(given != nullptr && mxIsStruct(given), "the options of the model must be a struct");
  bart::ExtendedFitOptions o;
  static_cast<bart::FitOptions&>(o) = base;
  if (const mxArray* v = field(given, "linear_covariates")) o.linear_covariates = texts_of(v);
  if (const mxArray* v = field(given, "random_intercepts")) o.random_intercepts = text_of(v);
  if (const mxArray* v = field(given, "y_upper")) o.y_upper = numbers_of(v);
  if (!o.y_upper.empty() && o.y_upper.size() != static_cast<std::size_t>(num_rows)) {
    throw std::invalid_argument("YUpper or Censored must have an element per row of the data");
  }
  if (const mxArray* v = field(given, "heteroskedastic")) o.heteroskedastic = scalar_of(v) != 0;
  if (const mxArray* v = field(given, "num_variance_trees")) o.num_variance_trees = integer_of(v, "NumVarianceTrees");
  if (const mxArray* v = field(given, "variance_prior_sd")) o.variance_prior_sd = scalar_of(v);
  if (const mxArray* v = field(given, "ordinal_link")) o.ordinal_link = integer_of(v, "OrdinalLink");
  if (const mxArray* v = field(given, "labels")) o.labels = texts_of(v);
  if (const mxArray* v = field(given, "prob_rule")) o.prob_rule = scalar_of(v);
  return o;
}

// The arguments of a function with many ordinal models, from a struct with the names of bart_ordinal_call.hpp
struct ReadStruct {
  const mxArray* given;
  bool has(const char* name) const { return field(given, name) != nullptr; }
  double number(const char* name) const { return scalar_of(field(given, name)); }
  std::vector<int> ints(const char* name) const { return integers_of(field(given, name), name); }
  std::vector<double> doubles(const char* name) const { return numbers_of(field(given, name)); }
};

// An ordinal response with its data and options: (data, the levels from 0, options, extended options)
struct OrdinalProblem {
  Data data;
  std::vector<std::int32_t> level;
  Call call;
  bart::ExtendedFitOptions options;
  OrdinalProblem(const mxArray* columns, const mxArray* levels, const mxArray* given, const mxArray* extended)
      : data(columns), call(call_of(given)), options(extended_options_of(call.options, extended, data.table.num_rows)) {
    for (const int v : integers_of(levels, "the levels")) {
      level.push_back(v);
    }
    if (level.size() != static_cast<std::size_t>(data.table.num_rows)) {
      throw std::invalid_argument("the data have " + std::to_string(data.table.num_rows) + " rows and the response " + std::to_string(level.size()) + " values");
    }
  }
};

bart::BcfFitOptions bcf_options_of(const bart::FitOptions& base, const mxArray* given) {
  require(given != nullptr && mxIsStruct(given), "the options of the model must be a struct");
  bart::BcfFitOptions o;
  static_cast<bart::FitOptions&>(o) = base;
  if (const mxArray* v = field(given, "num_effect_trees")) o.num_effect_trees = integer_of(v, "NumEffectTrees");
  if (const mxArray* v = field(given, "effect_alpha")) o.effect_alpha = scalar_of(v);
  if (const mxArray* v = field(given, "effect_beta")) o.effect_beta = scalar_of(v);
  if (const mxArray* v = field(given, "effect_k")) o.effect_k = scalar_of(v);
  if (const mxArray* v = field(given, "propensity_scores")) o.propensity_scores = numbers_of(v);
  if (const mxArray* v = field(given, "overlap_chisq")) o.overlap_chisq = scalar_of(v) != 0;
  if (const mxArray* v = field(given, "overlap_cut")) o.overlap_cut = scalar_of(v);
  if (const mxArray* v = field(given, "exclude_flagged")) o.exclude_flagged = scalar_of(v) != 0;
  if (const mxArray* v = field(given, "conf_level")) o.conf_level = scalar_of(v);
  if (const mxArray* v = field(given, "impute")) o.impute = scalar_of(v) != 0;
  return o;
}

// The fields tests (codes), num_permutations, num_trees and seed of a check of the assumptions about the noise
template <class Options>
void set_check_options(Options& o, const mxArray* given) {
  require(given != nullptr && mxIsStruct(given), "the options of the check must be a struct");
  if (const mxArray* v = field(given, "tests")) {
    for (const int code : integers_of(v, "Tests")) {
      o.tests.push_back(static_cast<bart::AssumptionTest>(code));
    }
  }
  if (const mxArray* v = field(given, "seed")) {
    o.has_seed = true;
    o.seed = integer_of(v, "Seed");
  }
  o.num_permutations = integer_of(field(given, "num_permutations"), "NumPermutations");
  o.num_trees = integer_of(field(given, "num_trees"), "NumTrees");
}

// Event histories: offsets (n + 1, from 0), event times, end times
struct Histories {
  std::vector<std::int32_t> offsets;
  std::vector<double> times, end_time;
  bart::EventHistories view;
  Histories(const mxArray* o, const mxArray* t, const mxArray* e, int num_rows) : times(numbers_of(t)), end_time(numbers_of(e)) {
    for (const int v : integers_of(o, "the offsets")) {
      offsets.push_back(v);
    }
    if (offsets.size() != static_cast<std::size_t>(num_rows) + 1 || end_time.size() != static_cast<std::size_t>(num_rows) ||
        offsets.back() != static_cast<std::int32_t>(times.size())) {
      throw std::invalid_argument("the histories must have one subject per row of the data");
    }
    view.offsets = offsets.data();
    view.event_times = times.data();
    view.end_time = end_time.data();
  }
};

const bart::BartModel& model_of(const mxArray* number) {
  const auto found = models().find(scalar_of(number));
  if (found == models().end()) {
    throw Failure("bartmachine:closed", "the model was closed, or it is of another session");
  }
  return found->second;
}

struct Problem {
  Call call;
  Data data;
  std::vector<double> y;
  Problem(const mxArray* columns, const mxArray* response, const mxArray* given) : call(call_of(given)), data(columns), y(numbers_of(response)) {
    if (y.size() != static_cast<std::size_t>(data.table.num_rows)) {
      throw std::invalid_argument("the data have " + std::to_string(data.table.num_rows) + " rows and the response " + std::to_string(y.size()) + " values");
    }
  }
};

// ---- Figures: figure(kind, a) from the fields of the struct a

struct Fields {
  const mxArray* a;
  const mxArray* of(const char* name) const {
    const mxArray* f = mxIsStruct(a) ? mxGetField(a, 0, name) : nullptr;
    if (f == nullptr) {
      throw Failure("bartmachine:internal", std::string("the figure lacks ") + name);
    }
    return f;
  }
  std::vector<double> numbers(const char* name) const { return numbers_of(of(name)); }
  std::vector<int> integers(const char* name, int subtract = 0) const { return integers_of(of(name), name, subtract); }
  int whole(const char* name) const { return integer_of(of(name), name); }
  double real(const char* name) const { return scalar_of(of(name)); }
  bool flag(const char* name) const { return scalar_of(of(name)) != 0; }
  std::string text(const char* name) const { return text_of(of(name)); }
  std::vector<std::string> texts(const char* name) const { return texts_of(of(name)); }
  const bart::BartModel& model() const { return model_of(of("model")); }
};

bart::plot::Figure figure_of(const std::string& kind, const mxArray* given) {
  const Fields a{given};
  namespace plot = bart::plot;
  if (kind == "residuals_qq") {
    return plot::residuals_qq(a.numbers("residuals"));
  } else if (kind == "residuals_vs") {
    return plot::residuals_vs(a.numbers("x"), a.numbers("residuals"), a.flag("x_is_fitted"));
  } else if (kind == "sigsq_trace") {
    return plot::sigsq_trace(a.model());
  } else if (kind == "acceptance") {
    return plot::acceptance(a.model());
  } else if (kind == "tree_num_nodes") {
    return plot::tree_num_nodes(a.model());
  } else if (kind == "tree_depths") {
    return plot::tree_depths(a.model());
  } else if (kind == "y_vs_yhat") {
    return plot::y_vs_yhat(a.numbers("y"), a.numbers("y_hat"), a.numbers("lower"), a.numbers("upper"), a.whole("intervals"), a.real("conf_level"),
                           a.flag("in_sample"));
  } else if (kind == "sigsq_histogram") {
    return plot::sigsq_histogram(a.model(), a.real("conf_level"), a.flag("sigma"));
  } else if (kind == "var_importance") {
    return plot::var_importance(a.texts("features"), a.numbers("mean"), a.numbers("sd"), a.whole("num_replicates"), a.whole("num_plot"));
  } else if (kind == "interactions") {
    return plot::interactions(a.texts("features"), bart::Interactions{a.numbers("mean"), a.numbers("sd")}, a.whole("num_replicates"), a.whole("num_plot"));
  } else if (kind == "partial_dependence") {
    return plot::partial_dependence(a.numbers("values"), a.numbers("averages"), a.whole("num_samples"), a.real("conf_level"), a.text("feature"),
                                    a.flag("classification"));
  } else if (kind == "rmse_by_num_trees") {
    return plot::rmse_by_num_trees(a.integers("tree_counts"), a.numbers("rmses"), a.whole("num_replicates"), a.flag("in_sample"));
  } else if (kind == "permutation_test") {
    bart::PermutationTest test;
    test.fit = a.real("fit");
    test.permuted_fits = a.numbers("permuted_fits");
    test.p_value = a.real("p_value");
    return plot::permutation_test(test, a.flag("classification"), a.whole("num_rows"), a.text("title"));
  } else if (kind == "multiclass_partial_dependence") {
    return plot::multiclass_partial_dependence(a.numbers("values"), a.numbers("averages"), a.whole("num_samples"), a.texts("class_labels"), a.real("conf_level"),
                                               a.text("feature"));
  } else if (kind == "multiclass_var_importance") {
    return plot::multiclass_var_importance(a.texts("features"), a.numbers("mean"), a.whole("num_plot"));
  } else if (kind == "multiclass_permutation_test") {
    bart::PermutationTest test;
    test.fit = a.real("fit");
    test.permuted_fits = a.numbers("permuted_fits");
    test.p_value = a.real("p_value");
    return plot::multiclass_permutation_test(test, a.text("title"));
  } else if (kind == "ordinal_permutation_test") {
    return plot::ordinal_permutation_test({a.real("fit"), a.numbers("permuted_fits"), a.real("p_value")}, a.text("title"));
  } else if (kind == "variable_selection") {
    bart::SelectedVariables s;
    s.features = a.texts("features");
    s.inclusion = a.numbers("inclusion");
    s.chosen[0] = a.integers("local", 1);
    s.chosen[1] = a.integers("global_max", 1);
    s.chosen[2] = a.integers("global_se", 1);
    s.local_cutoff = a.numbers("local_cutoff");
    s.global_max_cutoff = a.real("global_max_cutoff");
    s.global_se_cutoff = a.numbers("global_se_cutoff");
    return plot::variable_selection(s, a.whole("num_plot"));
  }
  throw Failure("bartmachine:internal", "there is no figure " + kind);
}

mxArray* features_of(const Problem& p) { return texts(bart::features_of(p.data.table, p.call.options)); }

// Data that may be left out: [] (or anything empty that is not a cell) is none
std::optional<Data> optional_data(const mxArray* a) {
  std::optional<Data> out;
  if (!(mxIsEmpty(a) && !mxIsCell(a))) {
    out.emplace(a);
  }
  return out;
}

// Results from a struct of results_of() (or one like it): the fields in their order, each as its numbers, column-major
bart::Results results_from(const mxArray* s) {
  require(s != nullptr && mxIsStruct(s) && mxGetNumberOfElements(s) == 1, "the results must be a struct");
  bart::Results r;
  for (int f = 0; f < mxGetNumberOfFields(s); f++) {
    const mxArray* v = mxGetFieldByNumber(s, 0, f);
    bart::NamedArray a;
    a.name = mxGetFieldNameByNumber(s, f);
    if (v != nullptr && mxIsLogical(v)) {
      const mxLogical* p = mxGetLogicals(v);
      for (mwSize i = 0; i < mxGetNumberOfElements(v); i++) {
        a.values.push_back(p[i] ? 1 : 0);
      }
    } else {
      if (!is_numbers(v)) {
        throw std::invalid_argument("the result " + a.name + " must be numbers");
      }
      a.values = numbers_of(v);
    }
    const mwSize* dims = mxGetDimensions(v);
    for (mwSize d = 0; d < mxGetNumberOfDimensions(v); d++) {
      a.dim.push_back(static_cast<int>(dims[d]));
    }
    r.push_back(std::move(a));
  }
  return r;
}

// The arguments 3 to 8 of the commands for convergence diagnostics
bart::ConvergenceOptions convergence_options_of(const mxArray* in[]) {
  bart::ConvergenceOptions o;
  o.num_rows = integer_of(in[3], "NumRows");
  o.rows = integers_of(in[4], "Rows");
  o.rhat_threshold = scalar_of(in[5]);
  o.geweke_frac1 = scalar_of(in[6]);
  o.geweke_frac2 = scalar_of(in[7]);
  o.geweke_z_threshold = scalar_of(in[8]);
  return o;
}

// R's warning about features of new data that the training data did not have, for a model of any class
std::string new_data_warning(const mxArray* number, const bart::Table& data) {
  const double id = scalar_of(number);
  if (const auto w = wrappers().find(id); w != wrappers().end()) {
    return w->second.new_data_warning(data);
  }
  if (const auto m = multiclasses().find(id); m != multiclasses().end()) {
    return m->second.new_data_warning(data);
  }
  if (const auto x = extended_models().find(id); x != extended_models().end()) {
    return x->second.new_data_warning(data);
  }
  if (const auto b = causal_forests().find(id); b != causal_forests().end()) {
    return b->second.new_data_warning(data);
  }
  return model_of(number).new_data_warning(data);
}

// The warning about covariates with the name of a column that the model adds, which only some classes of models have
std::string fit_warning(const mxArray* number) {
  const double id = scalar_of(number);
  if (const auto w = wrappers().find(id); w != wrappers().end()) {
    return w->second.fit_warning();
  }
  const auto b = causal_forests().find(id);
  return b != causal_forests().end() ? b->second.fit_warning() : std::string();
}

// ---- The checks of models (bart_model_checks.hpp)

bart::AnyModel any_model(const mxArray* number) {
  const double id = scalar_of(number);
  if (const auto w = wrappers().find(id); w != wrappers().end()) {
    return w->second;
  }
  if (const auto m = multiclasses().find(id); m != multiclasses().end()) {
    return m->second;
  }
  if (const auto x = extended_models().find(id); x != extended_models().end()) {
    return x->second;
  }
  if (const auto b = causal_forests().find(id); b != causal_forests().end()) {
    return b->second;
  }
  return model_of(number);
}

// The options from a struct with their names in bart::CheckOptions; fields that are not there keep R's defaults. The tables are given apart
bart::CheckOptions model_check_options_of(const mxArray* given) {
  require(given != nullptr && mxIsStruct(given), "the options of the check must be a struct");
  bart::CheckOptions o;
  const auto take = [&](const char* name, auto& to) {
    const mxArray* v = field(given, name);
    if (v == nullptr) {
      return;
    }
    using To = std::decay_t<decltype(to)>;
    if constexpr (std::is_same_v<To, std::vector<double>>) {
      to = numbers_of(v);
    } else if constexpr (std::is_same_v<To, std::vector<int>>) {
      to = integers_of(v, name);
    } else if constexpr (std::is_same_v<To, std::vector<std::string>>) {
      to = texts_of(v);
    } else {
      set(name, to, v);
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
  if (const mxArray* v = field(given, "seed")) {
    o.has_seed = true;
    o.seed = integer_of(v, "Seed");
  }
  return o;
}

// The results of a check as a struct with the cells names, dims and values (numbers, or a cell of texts): the names have points. check_from() is the way back
mxArray* check_of(const bart::Results& r) {
  const char* names[] = {"names", "dims", "values"};
  mxArray* out = mxCreateStructMatrix(1, 1, 3, names);
  mxArray *all = mxCreateCellMatrix(1, r.size()), *dims = mxCreateCellMatrix(1, r.size()), *values = mxCreateCellMatrix(1, r.size());
  for (std::size_t i = 0; i < r.size(); i++) {
    const bart::NamedArray& a = r[i];
    mxSetCell(all, i, text(a.name));
    mxSetCell(dims, i, matrix(a.dim, 1, a.dim.size()));
    const bool square = a.dim.size() == 2;
    mxSetCell(values, i, a.texts.empty() ? matrix(a.values, square ? a.dim[0] : a.values.size(), square ? a.dim[1] : 1) : texts(a.texts));
  }
  mxSetField(out, 0, "names", all);
  mxSetField(out, 0, "dims", dims);
  mxSetField(out, 0, "values", values);
  return out;
}

std::string bytes_to_text(const mxArray* a) {
  require(a != nullptr && mxIsUint8(a), "a text of the engine was expected");
  return std::string(static_cast<const char*>(mxGetData(a)), mxGetNumberOfElements(a));
}

bart::Results check_from(const mxArray* s) {
  require(s != nullptr && mxIsStruct(s), "the results of a check must be a struct");
  const mxArray *names = mxGetField(s, 0, "names"), *dims = mxGetField(s, 0, "dims"), *values = mxGetField(s, 0, "values");
  require(names != nullptr && dims != nullptr && values != nullptr, "the results of a check lack a field");
  bart::Results r;
  for (mwSize i = 0; i < mxGetNumberOfElements(names); i++) {
    bart::NamedArray a;
    a.name = bytes_to_text(mxGetCell(names, i));
    for (const int d : integers_of(mxGetCell(dims, i), "the sizes")) {
      a.dim.push_back(d);
    }
    const mxArray* v = mxGetCell(values, i);
    if (mxIsCell(v)) {
      for (mwSize j = 0; j < mxGetNumberOfElements(v); j++) {
        a.texts.push_back(bytes_to_text(mxGetCell(v, j)));
      }
    } else {
      a.values = numbers_of(v);
    }
    r.push_back(std::move(a));
  }
  return r;
}

bart::Results model_check(const std::string& name, const bart::AnyModel& model, const bart::Table* training, const bart::CheckOptions& o, int threads,
                          const bart::ShareDone& report) {
  if (name == "check_calibration") return bart::check_calibration(model, training, o, threads, report);
  if (name == "log_predictive_density") return bart::log_predictive_density(model, training, o, threads, report);
  if (name == "check_posterior_predictive") return bart::check_posterior_predictive(model, training, o, threads, report);
  if (name == "check_survival_predictions") return bart::check_survival_predictions(model, training, o, threads, report);
  if (name == "check_causal_assumptions") return bart::check_causal_assumptions(model, training, o, threads, report);
  if (name == "check_systematic_error_regions") return bart::check_systematic_error_regions(model, training, o, threads, report);
  if (name == "check_extrapolation") return bart::check_extrapolation(model, training, o, threads);
  throw Failure("bartmachine:internal", "there is no check " + name);
}

// Numbers from 0 (NaN: none) counted from 1, as MATLAB counts
std::vector<double> from_one(std::vector<double> v) {
  for (double& x : v) {
    x += 1;  // NaN stays NaN
  }
  return v;
}

// Whether a command is this one that fits, or this one with a k before it, which starts it in the background: the same arguments, but out[0] is the number of the
// build, whose thread never uses MATLAB, and there are no others
bool fits(const std::string& command, const char* name) { return command == name || (command[0] == 'k' && command.compare(1, std::string::npos, name) == 0); }

// The second half of the commands, a function of its own: Visual C++ takes no chain of more than 128 else-ifs
void run_more(int nlhs, mxArray* out[], int nrhs, const mxArray* in[]);

void run(int nlhs, mxArray* out[], int nrhs, const mxArray* in[]) {
  require(nrhs >= 1, "a command is missing");
  const std::string command = text_of(in[0]);
  const auto arguments = [&](int n) { require(nrhs == n + 1, "the number of arguments is wrong"); };
  const bool waits = command.empty() || command[0] != 'k';  // for the commands of fits()
  (void)nlhs;

  if (command == "version") {
    out[0] = text(BART_VERSION);
  } else if (command == "defaults") {
    out[0] = default_options();
  } else if (command == "levels") {  // the different texts, sorted by their bytes
    arguments(1);
    out[0] = texts(sorted_levels(texts_of(in[1])));
  } else if (fits(command, "fit")) {  // (data, y, options)
    arguments(3);
    const Problem p(in[1], in[2], in[3]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      out[0] = waits ? keep(bart::BartModel::fit(p.data.table, p.y.data(), p.call.options, p.call.num_threads, report))
                     : keep_build(bart::ModelBuild::fit(p.data.table, p.y.data(), p.call.options, p.call.num_threads));
    });
  } else if (command == "replicates") {  // (data, y, options, number of models): the numbers of so many more models (R's bartMachineArr)
    arguments(4);
    const Problem p(in[1], in[2], in[3]);
    const int num_models = integer_of(in[4], "the number of models");
    std::vector<bart::BartModel> more;
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      more = bart::BartModel::replicates(p.data.table, p.y.data(), p.call.options, num_models, p.call.num_threads, report);
    });
    out[0] = mxCreateDoubleMatrix(1, more.size(), mxREAL);
    for (std::size_t i = 0; i < more.size(); i++) {
      mxArray* number = keep(std::move(more[i]));
      mxGetPr(out[0])[i] = mxGetScalar(number);
      mxDestroyArray(number);
    }
  } else if (command == "deserialize") {
    arguments(1);
    require(mxIsUint8(in[1]), "the bytes of a model must be uint8");
    out[0] = keep(bart::BartModel::deserialize(static_cast<const unsigned char*>(mxGetData(in[1])), mxGetNumberOfElements(in[1])));
  } else if (command == "free") {
    arguments(1);
    models().erase(scalar_of(in[1]));
    unlock_if_none();
  } else if (command == "info") {
    arguments(1);
    const bart::BartModel& m = model_of(in[1]);
    const char* names[] = {"classification", "num_trees", "num_samples", "features", "column_names", "column_levels", "is_factor", "labels"};
    out[0] = mxCreateStructMatrix(1, 1, 8, names);
    mxSetField(out[0], 0, "labels", texts(m.labels()));
    mxSetField(out[0], 0, "classification", mxCreateLogicalScalar(m.classification()));
    mxSetField(out[0], 0, "num_trees", mxCreateDoubleScalar(m.num_trees()));
    mxSetField(out[0], 0, "num_samples", mxCreateDoubleScalar(m.num_samples()));
    mxSetField(out[0], 0, "features", texts(m.features()));
    const std::size_t p = m.columns().size();
    mxArray* column_names = mxCreateCellMatrix(1, p);
    mxArray* levels = mxCreateCellMatrix(1, p);
    mxArray* is_factor = mxCreateLogicalMatrix(1, p);
    for (std::size_t j = 0; j < p; j++) {
      mxSetCell(column_names, j, text(m.columns()[j].name));
      mxSetCell(levels, j, texts(m.columns()[j].levels));
      mxGetLogicals(is_factor)[j] = m.columns()[j].is_factor;
    }
    mxSetField(out[0], 0, "column_names", column_names);
    mxSetField(out[0], 0, "column_levels", levels);
    mxSetField(out[0], 0, "is_factor", is_factor);
  } else if (command == "set_labels") {  // (model, {label of the class whose probability is predicted, the other})
    arguments(2);
    model_of(in[1]);  // an error if there is none
    models().at(scalar_of(in[1])).set_labels(texts_of(in[2]));
  } else if (command == "serialize") {  // (model[, version])
    require(nrhs == 2 || nrhs == 3, "the number of arguments is wrong");
    const std::vector<unsigned char> b = model_of(in[1]).serialize(nrhs == 3 ? integer_of(in[2], "Version") : 0);
    out[0] = bytes(b.data(), b.size());
  } else if (command == "sigsqs") {
    arguments(1);
    const std::vector<double>& s = model_of(in[1]).sigsqs();
    out[0] = matrix(s, s.size(), 1);
  } else if (command == "regression_errors") {  // (y, prediction): [L1 L2 rmse pseudoR2], as R's
    arguments(2);
    const std::vector<double> y = numbers_of(in[1]), prediction = numbers_of(in[2]);
    require(y.size() == prediction.size(), "there must be one prediction per value of y");
    out[0] = matrix(bart::regression_error_values(y.data(), prediction.data(), static_cast<int>(y.size())), 1, 4);
  } else if (command == "quantile_errors") {  // (y, prediction, quantile): [check loss, pseudo R^1, share of y at most the prediction], as R's
    arguments(3);
    const std::vector<double> y = numbers_of(in[1]), prediction = numbers_of(in[2]);
    require(y.size() == prediction.size(), "there must be one prediction per value of y");
    out[0] = matrix(bart::quantile_error_values(y.data(), prediction.data(), static_cast<int>(y.size()), scalar_of(in[3])), 1, 3);
  } else if (command == "classification_errors") {  // (y, prob, prob rule): [misclassified brier log_loss] and the counts (2 x 2, actual x predicted)
    arguments(3);
    const std::vector<double> y = numbers_of(in[1]), prob = numbers_of(in[2]);
    require(y.size() == prob.size(), "there must be one probability per value of y");
    int counts[4];
    const std::vector<double> values = bart::classification_error_values(y.data(), prob.data(), static_cast<int>(y.size()), scalar_of(in[3]), counts);
    out[0] = matrix(values, 1, 3);
    if (nlhs > 1) {
      out[1] = matrix(std::vector<double>{static_cast<double>(counts[0]), static_cast<double>(counts[2]), static_cast<double>(counts[1]),
                                          static_cast<double>(counts[3])}, 2, 2);  // column-major from the engine's row-major
    }
  } else if (command == "reduce") {  // (x, of rows, mean, skip NaN): sums or means of the rows (a column) or the columns (a row) of x, R's bit for bit
    arguments(4);
    require(is_numbers(in[1]) && mxGetNumberOfDimensions(in[1]) == 2, "a matrix of doubles was expected");
    const std::size_t n = mxGetM(in[1]), m = mxGetN(in[1]);
    require(n <= 2147483647u && m <= 2147483647u, "the matrix is too large");
    const bool of_rows = scalar_of(in[2]) != 0;
    const std::vector<double> r = bart::reduce_matrix(mxGetPr(in[1]), static_cast<int>(n), static_cast<int>(m), of_rows, scalar_of(in[3]) != 0,
                                                      scalar_of(in[4]) != 0);
    out[0] = of_rows ? matrix(r, r.size(), 1) : matrix(r, 1, r.size());
  } else if (command == "split_counts") {  // (model, whether trees are counted and not splits): samples x features
    arguments(2);
    const bart::BartModel& m = model_of(in[1]);
    std::vector<int> counts(static_cast<std::size_t>(m.num_samples()) * m.features().size());
    m.inclusion_counts(scalar_of(in[2]) != 0, counts.data());
    out[0] = matrix(counts, m.num_samples(), m.features().size());
  } else if (command == "inclusion_shares") {  // (model, whether trees are counted): a row
    arguments(2);
    const std::vector<double> shares = model_of(in[1]).inclusion_shares(scalar_of(in[2]) != 0);
    out[0] = matrix(shares, 1, shares.size());
  } else if (command == "split_prior") {  // (model): the split probabilities (a row) and the draws of their concentration, (iterations + 1) x chains
    arguments(1);
    const bart::BartModel& m = model_of(in[1]);
    const std::vector<double>&probabilities = m.split_probabilities(), &concentrations = m.split_concentrations();
    if (probabilities.empty() || concentrations.empty()) {
      throw std::invalid_argument("the model has no split probabilities: it was built with 'Sparse', false, or loaded from a file, which does not keep them");
    }
    out[0] = matrix(probabilities, 1, probabilities.size());
    if (nlhs > 1) {
      out[1] = matrix(concentrations, m.num_iterations() + 1, m.num_chains());
    }
  } else if (command == "interaction_counts") {
    arguments(1);
    const bart::BartModel& m = model_of(in[1]);
    const std::size_t p = m.features().size();
    std::vector<int> counts(p * p);
    m.interaction_counts(counts.data());
    out[0] = matrix(counts, p, p);
  } else if (command == "summary") {  // (model, labels, prob rule): R's summary() text; labels: {} or the names of the levels coded 1 and 0
    arguments(3);
    out[0] = text(model_of(in[1]).summary(BART_VERSION, texts_of(in[2]), scalar_of(in[3])));
  } else if (command == "summary_values") {  // (model, prob rule): the numbers of the list that R's summary() returns, as a struct
    arguments(2);
    out[0] = results_of(model_of(in[1]).summary_values(scalar_of(in[2])));
  } else if (command == "check_homoskedasticity") {
    // (model, training data, threads, struct with tests, num_folds, num_permutations, num_trees, seed, progress): R's check_assumption_homoskedasticity()
    arguments(4);
    const bart::BartModel m = model_of(in[1]);
    const Data training(in[2]);
    const int threads = integer_of(in[3], "NumThreads");
    bart::HomoskedasticityOptions o;
    set_check_options(o, in[4]);
    o.num_folds = integer_of(field(in[4], "num_folds"), "KFolds");
    watched(field(in[4], "progress"), [&](const bart::ShareDone& report) { out[0] = results_of(m.check_homoskedasticity(training.table, o, threads, report)); });
  } else if (command == "check_independence") {
    // (model, threads, struct with those and order, group (codes from 0), coordinates, max_lag, k_neighbors, bart_permutations): R's
    // check_assumption_independence()
    arguments(3);
    const bart::BartModel m = model_of(in[1]);
    const int threads = integer_of(in[2], "NumThreads");
    bart::IndependenceOptions o;
    set_check_options(o, in[3]);
    if (const mxArray* v = field(in[3], "order")) o.order = numbers_of(v);
    if (const mxArray* v = field(in[3], "group")) {
      for (const int code : integers_of(v, "Groups")) {
        o.group.push_back(code);
      }
    }
    if (const mxArray* v = field(in[3], "coordinates")) {
      o.coordinates = numbers_of(v);
      o.num_coordinates = static_cast<int>(mxGetN(v));
    }
    o.max_lag = integer_of(field(in[3], "max_lag"), "MaxLag");
    o.k_neighbors = integer_of(field(in[3], "k_neighbors"), "KNeighbors");
    o.bart_permutations = integer_of(field(in[3], "bart_permutations"), "BartPermutations");
    watched(field(in[3], "progress"), [&](const bart::ShareDone& report) { out[0] = results_of(m.check_independence(o, threads, report)); });
  } else if (command == "check_error_normality") {  // (model): the tests of R's check_assumption_error_normality()
    arguments(1);
    out[0] = results_of(model_of(in[1]).check_error_normality());
  } else if (command == "assumption_tests") {  // the names of the tests by their numbers in the results, and the structure each needs: two cells
    arguments(0);
    std::vector<std::string> names, structures;
    for (int code = 0; code <= static_cast<int>(bart::AssumptionTest::t_test_mean_zero); code++) {
      names.emplace_back(bart::assumption_test_name(static_cast<bart::AssumptionTest>(code)));
      structures.emplace_back(bart::assumption_test_structure(static_cast<bart::AssumptionTest>(code)));
    }
    out[0] = texts(names);
    if (nlhs > 1) {
      out[1] = texts(structures);
    }
  } else if (command == "summarize_draws") {  // (rows x draws, conf_level): rows x 4: mean, sd, lower, upper
    arguments(2);
    const std::vector<double> draws = numbers_of(in[1]);
    const int rows = static_cast<int>(mxGetM(in[1])), num_draws = static_cast<int>(mxGetN(in[1]));
    out[0] = matrix(bart::summarize_draws(draws.data(), rows, num_draws, scalar_of(in[2])), rows, 4);
  } else if (command == "build_info") {  // R's bart_machine_build_info(): lines name=value
    arguments(0);
    out[0] = text(bart::build_info());
  } else if (command == "set_gpu") {
    arguments(1);
    bart::set_gpu(text_of(in[1]));
  } else if (command == "gpu_status") {
    arguments(0);
    out[0] = text(bart::gpu_status());
  } else if (command == "gpu_devices") {  // lines with tabs between their values
    arguments(0);
    out[0] = text(bart::gpu_devices_text());
  } else if (command == "num_rows") {  // (model): the rows of the training data; 0 for a loaded model
    arguments(1);
    out[0] = mxCreateDoubleScalar(model_of(in[1]).num_rows());
  } else if (command == "convergence") {
    arguments(1);
    const bart::Convergence c = model_of(in[1]).convergence();
    out[0] = matrix(std::vector<double>{c.rhat, c.ess_bulk, c.ess_tail}, 1, 3);
  } else if (command == "convergence_diagnostics") {
    // (model, training data or [], num_rows, rows from 1, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold, threads): R's
    // bart_machine_convergence_diagnostics() as a struct of its results
    arguments(9);
    const bart::BartModel m = model_of(in[1]);  // a copy, which shares the trees
    const std::optional<Data> training = optional_data(in[2]);
    const bart::ConvergenceOptions o = convergence_options_of(in);
    const int threads = integer_of(in[9], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.convergence_diagnostics(training ? &training->table : nullptr, o, threads)); });
  } else if (command == "held_out" || command == "xheld_out" || command == "mheld_out") {
    // (model, data, y, threads; of a plain model also prob rule): the held-out errors of R's summary() with new_data and new_y. y: numbers, or the classes from 0
    arguments(command == "held_out" ? 5 : 4);
    const Data data(in[2]);
    const std::vector<double> y = numbers_of(in[3]);
    const int threads = integer_of(in[4], "NumThreads");
    if (static_cast<int>(y.size()) != data.table.num_rows) {
      throw std::invalid_argument("NewY needs one value for every row of NewData");
    }
    watched(nullptr, [&](const bart::ShareDone&) {
      out[0] = results_of(command == "held_out"    ? model_of(in[1]).held_out_errors(data.table, y.data(), scalar_of(in[5]), threads)
                          : command == "xheld_out" ? found_in(extended_models(), in[1]).held_out_errors(data.table, y.data(), threads)
                                                   : found_in(multiclasses(), in[1]).held_out_errors(data.table, integers_of(in[3], "NewY").data(), threads));
    });
  } else if (command == "summary_with_held_out") {  // (text of a summary, those results)
    arguments(2);
    out[0] = text(bart::summary_with_held_out(text_of(in[1]), results_from(in[2])));
  } else if (command == "convergence_text") {  // (results, max rows shown): R's print() of convergence diagnostics
    arguments(2);
    out[0] = text(bart::BartModel::convergence_text(results_from(in[1]), integer_of(in[2], "MaxRowsShown")));
  } else if (command == "mconvergence_diagnostics") {  // the same of a multiclass model
    arguments(9);
    const bart::Multiclass m = found_in(multiclasses(), in[1]);
    const Data training(in[2]);
    const bart::ConvergenceOptions o = convergence_options_of(in);
    const int threads = integer_of(in[9], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.convergence_diagnostics(&training.table, o, threads)); });
  } else if (command == "mconvergence_text") {  // (model, results, max rows shown)
    arguments(3);
    out[0] = text(found_in(multiclasses(), in[1]).convergence_text(results_from(in[2]), integer_of(in[3], "MaxRowsShown")));
  } else if (command == "leaves") {  // (model, data): int32 rows x samples x trees, the leaf of every row by its position in the tree from 1
    arguments(2);
    const bart::BartModel m = model_of(in[1]);
    const Data data(in[2]);
    const mwSize dims[3] = {static_cast<mwSize>(data.table.num_rows), static_cast<mwSize>(m.num_samples()), static_cast<mwSize>(m.num_trees())};
    out[0] = mxCreateNumericArray(3, dims, mxINT32_CLASS, mxREAL);
    int* to = static_cast<int*>(mxGetData(out[0]));
    watched(nullptr, [&](const bart::ShareDone&) { m.leaves(data.table, to); });
    for (mwSize i = 0; i < mxGetNumberOfElements(out[0]); i++) {
      to[i]++;
    }
  } else if (command == "same_leaf") {  // (model, training data, new data or []): logical new rows x samples x trees x training rows
    arguments(3);
    const bart::BartModel m = model_of(in[1]);
    const Data training(in[2]);
    const std::optional<Data> other = optional_data(in[3]);
    const mwSize dims[4] = {static_cast<mwSize>(other ? other->table.num_rows : training.table.num_rows), static_cast<mwSize>(m.num_samples()),
                            static_cast<mwSize>(m.num_trees()), static_cast<mwSize>(training.table.num_rows)};
    out[0] = mxCreateLogicalArray(4, dims);
    static_assert(sizeof(mxLogical) == 1, "mxLogical must be a byte");
    unsigned char* to = reinterpret_cast<unsigned char*>(mxGetLogicals(out[0]));
    watched(nullptr, [&](const bart::ShareDone&) { m.same_leaf(training.table, other ? &other->table : nullptr, to); });
  } else if (command == "projection_weights") {
    // (model, training data, new data or [], threads, [] or the response of the training data for R's regression_kludge): new rows x training rows
    arguments(5);
    const bart::BartModel m = model_of(in[1]);
    const Data training(in[2]);
    const std::optional<Data> other = optional_data(in[3]);
    const int threads = integer_of(in[4], "NumThreads");
    out[0] = mxCreateDoubleMatrix(other ? other->table.num_rows : training.table.num_rows, training.table.num_rows, mxREAL);
    double* to = mxGetPr(out[0]);
    const std::vector<double> y = mxIsEmpty(in[5]) ? std::vector<double>() : numbers_of(in[5]);
    if (!y.empty() && y.size() != static_cast<std::size_t>(training.table.num_rows)) {
      throw std::invalid_argument("Y has " + std::to_string(y.size()) + " values and the training data " + std::to_string(training.table.num_rows) + " rows");
    }
    watched(nullptr, [&](const bart::ShareDone&) {
      const bart::Table* rows = other ? &other->table : nullptr;
      if (y.empty()) {
        m.projection_weights(training.table, rows, threads, to);
      } else {
        m.scaled_projection_weights(training.table, y.data(), rows, threads, to);
      }
    });
  } else if (command == "node_table") {  // (model, training data or [], sample from 1): R's extract_raw_node_data(), a column per field
    arguments(3);
    const bart::BartModel& m = model_of(in[1]);
    const std::optional<Data> training = optional_data(in[2]);
    const bart::NodeTable t = m.node_table(training ? &training->table : nullptr, integer_of(in[3], "Sample") - 1);
    const char* names[] = {"tree", "node", "depth", "is_leaf", "left", "split_feature", "split_value", "missing_right", "leaf_value", "num_records",
                           "y_avg", "posterior_mean", "posterior_variance"};
    const std::vector<double>* columns[] = {&t.tree, &t.node, &t.depth, &t.is_leaf, &t.left, &t.split_feature, &t.split_value, &t.missing_right,
                                            &t.leaf_value, &t.num_records, &t.y_avg, &t.posterior_mean, &t.posterior_variance};
    out[0] = mxCreateStructMatrix(1, 1, 13, names);
    for (int j = 0; j < 13; j++) {
      // the numbers of trees, nodes and features count from 1, as MATLAB's
      const bool counted = j == 0 || j == 1 || j == 4 || j == 5;
      const std::vector<double> v = counted ? from_one(*columns[j]) : *columns[j];
      mxSetField(out[0], 0, names[j], matrix(v, v.size(), 1));
    }
  } else if (command == "stop_after") {  // (stop_alpha, permutations): the stop_after of a permutation test
    arguments(2);
    out[0] = mxCreateDoubleScalar(bart::permutation_stop_after(scalar_of(in[1]), integer_of(in[2], "NumPermutations")));
  } else if (command == "ols_residuals") {  // (data, y): the residuals of the least-squares regression of y on the model matrix, NaN where missing
    arguments(2);
    const Data data(in[1]);
    const std::vector<double> y = numbers_of(in[2]);
    if (y.size() != static_cast<std::size_t>(data.table.num_rows)) {
      throw std::invalid_argument("the data have " + std::to_string(data.table.num_rows) + " rows and the response " + std::to_string(y.size()) + " values");
    }
    const std::vector<double> r = bart::ols_residuals_of(data.table, y.data());
    out[0] = matrix(r, r.size(), 1);
  } else if (command == "model_matrix") {  // (data, options): R's dummify_data(), rows x features, and the names of the features
    arguments(2);
    const Data data(in[1]);
    const Call c = call_of(in[2]);
    const std::vector<std::string> features = bart::features_of(data.table, c.options);
    out[0] = matrix(bart::model_matrix_of(data.table, c.options), data.table.num_rows, features.size());
    if (nlhs > 1) {
      out[1] = texts(features);
    }
  } else if (command == "predict" || command == "posterior" || command == "credible" || command == "prediction" || command == "partial") {
    // (model, data, threads, ...): what is predicted of the draws (summarize_posterior_via); nothing; conf_level; conf_level and number of draws per row; the number of the feature and the values
    require(nrhs >= 4, "the number of arguments is wrong");
    const bart::BartModel m = model_of(in[1]);  // a copy, which shares the trees
    const Data data(in[2]);
    const int threads = integer_of(in[3], "num_threads"), n = data.table.num_rows;
    watched(nullptr, [&](const bart::ShareDone&) {
      if (command == "predict") {
        arguments(4);
        out[0] = mxCreateDoubleMatrix(n, 1, mxREAL);
        m.predict(data.table, threads, mxGetPr(out[0]), bart::summarize_posterior_via_of(text_of(in[4])));
      } else if (command == "posterior") {
        arguments(3);
        out[0] = mxCreateDoubleMatrix(n, m.num_samples(), mxREAL);
        m.posterior(data.table, threads, mxGetPr(out[0]));
      } else if (command == "credible") {
        arguments(4);
        out[0] = mxCreateDoubleMatrix(n, 2, mxREAL);
        m.credible_intervals(data.table, scalar_of(in[4]), threads, mxGetPr(out[0]));
      } else if (command == "prediction") {
        arguments(5);
        out[0] = mxCreateDoubleMatrix(n, 2, mxREAL);
        m.prediction_intervals(data.table, scalar_of(in[4]), integer_of(in[5], "NumDrawsPerRow"), threads, mxGetPr(out[0]));
      } else {
        arguments(5);
        const std::vector<double> values = numbers_of(in[5]);
        out[0] = mxCreateDoubleMatrix(values.size(), m.num_samples(), mxREAL);
        m.partial_dependence(data.table, integer_of(in[4], "the feature") - 1, values, threads, mxGetPr(out[0]));
      }
    });
  } else if (command == "average") {  // (numbers of the models, data, threads): the average of their predictions (R's predict() of a bartMachineArr)
    arguments(3);
    std::vector<bart::BartModel> given;  // copies, which share the trees
    for (const double id : numbers_of(in[1])) {
      const auto found = models().find(id);
      if (found == models().end()) {
        throw Failure("bartmachine:closed", "the model was closed, or it is of another session");
      }
      given.push_back(found->second);
    }
    std::vector<const bart::BartModel*> pointers;
    for (const bart::BartModel& m : given) {
      pointers.push_back(&m);
    }
    const Data data(in[2]);
    const int threads = integer_of(in[3], "num_threads");
    watched(nullptr, [&](const bart::ShareDone&) {
      out[0] = mxCreateDoubleMatrix(data.table.num_rows, 1, mxREAL);
      bart::BartModel::average_prediction(pointers, data.table, threads, mxGetPr(out[0]));
    });
  } else if (command == "fit_messages") {  // (data, y, options, target level, whether y is of an integer type): what R prints before it fits
    arguments(5);
    const Problem p(in[1], in[2], in[3]);
    out[0] = text(bart::fit_messages(p.data.table, p.call.options, text_of(in[4]), scalar_of(in[5]) != 0));
  } else if (command == "fit_warning") {  // (model of any class): the warning to give after fitting, or an empty text
    arguments(1);
    out[0] = text(fit_warning(in[1]));
  } else if (command == "new_data_warning") {  // (model of any class, new data): R's warning, or an empty text
    arguments(2);
    const Data data(in[2]);
    out[0] = text(new_data_warning(in[1], data.table));
  } else if (command == "unreliable_means_warning") {  // (rows whose mean a few draws rule, rows): R's warning, or an empty text
    arguments(2);
    out[0] = text(bart::unreliable_means_warning(integer_of(in[1], "the number of rows"), integer_of(in[2], "the number of rows")));
  } else if (command == "permutations_warning") {  // (permutations, alpha): R's warning, or an empty text
    arguments(2);
    out[0] = text(bart::permutations_warning(integer_of(in[1], "NumPermutations"), scalar_of(in[2])));
  } else if (fits(command, "fit_cv")) {  // (data, y, options, options of the cross-validation): the model and the results
    arguments(4);
    const Problem p(in[1], in[2], in[3]);
    const bart::CvOptions cv = cv_options_of(in[4]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      if (!waits) {
        out[0] = keep_build(bart::ModelBuild::fit_cv(p.data.table, p.y.data(), p.call.options, cv, p.call.num_threads));
        return;
      }
      bart::CvModel m = bart::fit_cv(p.data.table, p.y.data(), p.call.options, cv, p.call.num_threads, report);
      out[0] = keep(std::move(m.model));
      out[1] = results_of(m.stats);
    });
  } else if (fits(command, "xfit_cv")) {  // (as fit_cv): the same for a model of log(y)
    arguments(4);
    const Problem p(in[1], in[2], in[3]);
    const bart::CvOptions cv = cv_options_of(in[4]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      if (!waits) {
        bart::ExtendedFitOptions o;
        static_cast<bart::FitOptions&>(o) = p.call.options;
        out[0] = keep_build(bart::ModelBuild::fit_regression_cv(p.data.table, p.y.data(), o, cv, p.call.num_threads));
        return;
      }
      bart::ExtendedCvModel m = bart::fit_extended_cv(p.data.table, p.y.data(), p.call.options, cv, p.call.num_threads, report);
      out[0] = keep_extended(std::move(m.model));
      out[1] = results_of(m.stats);
    });
  } else if (fits(command, "xfit_regression_cv")) {
    // (data, y, options, extended options, options of the cross-validation): the model of a regression that may be heteroskedastic, the results, and
    // whether the model is an extended one
    arguments(5);
    const Problem p(in[1], in[2], in[3]);
    const bart::ExtendedFitOptions o = extended_options_of(p.call.options, in[4], p.data.table.num_rows);
    const bart::CvOptions cv = cv_options_of(in[5]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      if (!waits) {
        out[0] = keep_build(bart::ModelBuild::fit_regression_cv(p.data.table, p.y.data(), o, cv, p.call.num_threads));
        return;
      }
      bart::RegressionCvModel m = bart::fit_regression_cv(p.data.table, p.y.data(), o, cv, p.call.num_threads, report);
      const bool extended = m.extended != nullptr;
      out[0] = extended ? keep_extended(std::move(*m.extended)) : keep(std::move(*m.model));
      out[1] = results_of(m.stats);
      out[2] = mxCreateLogicalScalar(extended);
    });
  } else if (command == "cv_messages") {  // (options, options of the cross-validation, [] or its results): what R prints of the settings
    arguments(3);
    const Call c = call_of(in[1]);
    const bart::CvOptions cv = cv_options_of(in[2]);
    out[0] = text(mxIsStruct(in[3]) ? bart::cv_win_message(c.options, cv, results_from(in[3])) : bart::cv_try_messages(c.options, cv));
  } else if (command == "select_cv") {  // (data, y, options, struct): R's var_selection_by_permute_cv(), and the names of the features
    arguments(4);
    const Problem p(in[1], in[2], in[3]);
    const Fields a{in[4]};
    bart::SelectionCvOptions o;
    o.folds = a.integers("folds");
    o.num_folds = a.whole("num_folds");
    o.num_replicates = a.whole("num_replicates");
    o.num_permutations = a.whole("num_permutations");
    o.num_trees = a.whole("num_trees");
    o.num_trees_final = a.whole("num_trees_final");
    o.alpha = a.real("alpha");
    o.prob_rule = a.real("prob_rule");
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      out[0] = results_of(bart::select_variables_cv(p.data.table, p.y.data(), p.call.options, o, p.call.num_threads, report));
      out[1] = features_of(p);
    });
  } else if (command == "cv" || command == "xcv") {
    // (data, y, options, grid, folds, number of folds, loss, prob rule, summarize_posterior_via): R's k_fold_cv() at every point of the grid; xcv: that of a regression that may be
    // heteroskedastic, with the extended options instead of the prob rule
    arguments(9);
    const Problem p(in[1], in[2], in[3]);
    require(mxIsStruct(in[4]), "the grid must be a struct");
    bart::Grid grid;
    const auto take = [&](const char* name, std::vector<double>& to) {
      if (const mxArray* v = field(in[4], name)) {
        to = numbers_of(v);
        grid.num_points = static_cast<int>(to.size());
      }
    };
    take("k", grid.k);
    take("q", grid.q);
    take("nu", grid.nu);
    take("alpha", grid.alpha);
    if (const mxArray* v = field(in[4], "num_trees")) {
      grid.num_trees = integers_of(v, "num_trees");
      grid.num_points = static_cast<int>(grid.num_trees.size());
    }
    const std::vector<int> fold = integers_of(in[5], "Folds");
    const int num_folds = integer_of(in[6], "KFolds");
    const auto loss = static_cast<bart::CvLoss>(integer_of(in[7], "Loss"));
    const bool may_vary = command == "xcv";
    const bart::ExtendedFitOptions o = may_vary ? extended_options_of(p.call.options, in[8], p.data.table.num_rows) : bart::ExtendedFitOptions();
    const double prob_rule = may_vary ? 0.5 : scalar_of(in[8]);
    const bart::SummarizePosteriorVia via = bart::summarize_posterior_via_of(text_of(in[9]));
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      out[0] = results_of(may_vary ? bart::regression_k_fold_cv(p.data.table, p.y.data(), o, grid, fold, num_folds, loss, p.call.num_threads, report, via)
                                   : bart::k_fold_cv(p.data.table, p.y.data(), p.call.options, grid, fold, num_folds, loss, prob_rule, p.call.num_threads, report, via));
    });
  } else if (command == "permutation") {  // (data, y, options, columns, permutations, stop_after: 0 for none)
    arguments(6);
    const Problem p(in[1], in[2], in[3]);
    const std::vector<int> columns = integers_of(in[4], "Columns", 1);
    const int permutations = integer_of(in[5], "NumPermutations"), stop_after = integer_of(in[6], "the stop");
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const bart::PermutationTest t =
          bart::permutation_test(p.data.table, p.y.data(), p.call.options, columns, permutations, p.call.num_threads, report, stop_after);
      const char* names[] = {"Fit", "PermutedFits", "PValue"};
      out[0] = mxCreateStructMatrix(1, 1, 3, names);
      mxSetField(out[0], 0, "Fit", mxCreateDoubleScalar(t.fit));
      mxSetField(out[0], 0, "PermutedFits", matrix(t.permuted_fits, t.permuted_fits.size(), 1));
      mxSetField(out[0], 0, "PValue", mxCreateDoubleScalar(t.p_value));
    });
  } else if (command == "linearity") {  // (data, y, options, permutations, stop_after: 0 for none): R's linearity_test(), a regression
    arguments(5);
    const Problem p(in[1], in[2], in[3]);
    const int permutations = integer_of(in[4], "NumPermutations"), stop_after = integer_of(in[5], "the stop");
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const bart::PermutationTest t = bart::linearity_test(p.data.table, p.y.data(), p.call.options, permutations, p.call.num_threads, report, stop_after);
      const char* names[] = {"Fit", "PermutedFits", "PValue"};
      out[0] = mxCreateStructMatrix(1, 1, 3, names);
      mxSetField(out[0], 0, "Fit", mxCreateDoubleScalar(t.fit));
      mxSetField(out[0], 0, "PermutedFits", matrix(t.permuted_fits, t.permuted_fits.size(), 1));
      mxSetField(out[0], 0, "PValue", mxCreateDoubleScalar(t.p_value));
    });
  } else if (command == "select") {  // (data, y, options, models to average, permutations, trees, alpha)
    arguments(7);
    const Problem p(in[1], in[2], in[3]);
    const int average = integer_of(in[4], "NumReplicates"), permutations = integer_of(in[5], "NumPermutations"), trees = integer_of(in[6], "NumTrees");
    const double alpha = scalar_of(in[7]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const bart::SelectedVariables s =
          bart::select_variables(p.data.table, p.y.data(), p.call.options, average, permutations, trees, alpha, p.call.num_threads, report);
      const char* names[] = {"features", "inclusion", "local", "global_max", "global_se", "local_cutoff", "global_max_cutoff", "global_se_cutoff"};
      out[0] = mxCreateStructMatrix(1, 1, 8, names);
      mxSetField(out[0], 0, "local_cutoff", matrix(s.local_cutoff, 1, s.local_cutoff.size()));
      mxSetField(out[0], 0, "global_max_cutoff", mxCreateDoubleScalar(s.global_max_cutoff));
      mxSetField(out[0], 0, "global_se_cutoff", matrix(s.global_se_cutoff, 1, s.global_se_cutoff.size()));
      mxSetField(out[0], 0, "features", texts(s.features));
      mxSetField(out[0], 0, "inclusion", matrix(s.inclusion, s.inclusion.size(), 1));
      for (int rule = 0; rule < 3; rule++) {
        std::vector<int> chosen = s.chosen[rule];
        for (int& j : chosen) {
          j++;  // MATLAB counts from 1
        }
        mxSetField(out[0], 0, names[2 + rule], matrix(chosen, 1, chosen.size()));
      }
    });
  } else if (command == "tree_illustration") {  // (model, sample from 1): the picture of its trees as the bytes of a PNG file
    arguments(2);
    const std::vector<std::uint8_t> b = bart::plot::tree_illustration(model_of(in[1]), integer_of(in[2], "Sample") - 1);
    out[0] = bytes(b.data(), b.size());
  } else if (command == "tree_illustrations_message") {  // (model): what R prints before it draws them all
    arguments(1);
    out[0] = text(bart::plot::tree_illustrations_message(model_of(in[1])));
  } else if (command == "tree_shapes") {  // [depths, numbers of nodes], each num_samples x num_trees
    arguments(1);
    const bart::BartModel& m = model_of(in[1]);
    std::vector<int> depths(static_cast<std::size_t>(m.num_samples()) * m.num_trees()), num_nodes(depths.size());
    m.tree_shapes(depths.data(), num_nodes.data());
    out[0] = matrix(depths, m.num_samples(), m.num_trees());
    if (nlhs > 1) {
      out[1] = matrix(num_nodes, m.num_samples(), m.num_trees());
    }
  } else if (command == "record") {  // of the sampler; its matrices are empty if the model has none
    arguments(1);
    const bart::BartModel& m = model_of(in[1]);
    const std::size_t rows = m.num_iterations() == 0 ? 0 : m.num_iterations() + 1, chains = rows == 0 ? 0 : m.num_chains();
    std::vector<double> sigsqs(m.classification() ? 0 : rows * chains), acceptance(rows * chains);
    if (!sigsqs.empty()) {
      m.sigsq_record(sigsqs.data());
    }
    if (!acceptance.empty()) {
      m.acceptance_record(acceptance.data());
    }
    const char* names[] = {"NumIterations", "NumChains", "NumBurnIn", "Thin", "Sigsqs", "Acceptance"};
    out[0] = mxCreateStructMatrix(1, 1, 6, names);
    mxSetField(out[0], 0, "NumIterations", mxCreateDoubleScalar(m.num_iterations()));
    mxSetField(out[0], 0, "NumChains", mxCreateDoubleScalar(m.num_chains()));
    mxSetField(out[0], 0, "NumBurnIn", mxCreateDoubleScalar(m.num_burn_in()));
    mxSetField(out[0], 0, "Thin", mxCreateDoubleScalar(m.thin()));
    mxSetField(out[0], 0, "Sigsqs", matrix(sigsqs, sigsqs.empty() ? 0 : rows, sigsqs.empty() ? 0 : chains));
    mxSetField(out[0], 0, "Acceptance", matrix(acceptance, rows, chains));
  } else {
    run_more(nlhs, out, nrhs, in);
  }
}

void run_more(int nlhs, mxArray* out[], int nrhs, const mxArray* in[]) {
  require(nrhs >= 1, "a command is missing");
  const std::string command = text_of(in[0]);
  const auto arguments = [&](int n) { require(nrhs == n + 1, "the number of arguments is wrong"); };
  const bool waits = command.empty() || command[0] != 'k';  // for the commands of fits()
  (void)nlhs;

  if (command == "inclusion") {  // (data, y, options, models, whether trees are counted)
    arguments(5);
    const Problem p(in[1], in[2], in[3]);
    const int models = integer_of(in[4], "NumReplicates");
    const bool count_trees = scalar_of(in[5]) != 0;
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const std::vector<double> shares = bart::replicate_inclusion(p.data.table, p.y.data(), p.call.options, models, count_trees, p.call.num_threads, report);
      const char* names[] = {"features", "shares"};
      out[0] = mxCreateStructMatrix(1, 1, 2, names);
      mxSetField(out[0], 0, "features", features_of(p));
      mxSetField(out[0], 0, "shares", matrix(shares, models, shares.size() / models));
    });
  } else if (command == "interactions") {  // (data, y, options, models)
    arguments(4);
    const Problem p(in[1], in[2], in[3]);
    const int models = integer_of(in[4], "NumReplicates");
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const bart::Interactions counts = bart::replicate_interactions(p.data.table, p.y.data(), p.call.options, models, p.call.num_threads, report);
      const std::size_t size = bart::features_of(p.data.table, p.call.options).size();
      const char* names[] = {"features", "mean", "sd"};
      out[0] = mxCreateStructMatrix(1, 1, 3, names);
      mxSetField(out[0], 0, "features", features_of(p));
      mxSetField(out[0], 0, "mean", matrix(counts.mean, size, size));
      mxSetField(out[0], 0, "sd", matrix(counts.sd, size, size));
    });
  } else if (command == "rmse") {  // (data, y, options, tree counts, replicates, in sample, holdout share)
    arguments(7);
    const Problem p(in[1], in[2], in[3]);
    const std::vector<int> tree_counts = integers_of(in[4], "the numbers of trees");
    const int replicates = integer_of(in[5], "NumReplicates");
    const bool in_sample = scalar_of(in[6]) != 0;
    const double holdout_share = scalar_of(in[7]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const std::vector<double> rmses =
          bart::rmse_by_num_trees(p.data.table, p.y.data(), p.call.options, tree_counts, replicates, in_sample, holdout_share, p.call.num_threads, report);
      out[0] = matrix(rmses, replicates, tree_counts.size());
    });
  } else if (command == "kind_of") {  // (bytes): the kind of a model file
    arguments(1);
    require(mxIsUint8(in[1]), "the bytes of a model must be uint8");
    out[0] = mxCreateDoubleScalar(bart::model_kind_of(static_cast<const unsigned char*>(mxGetData(in[1])), mxGetNumberOfElements(in[1])));
  } else if (fits(command, "wfit_causal") || fits(command, "wfit_events") || fits(command, "wfit_hurdle") || fits(command, "wfit_count") || fits(command, "wfit_recurrent")) {
    // causal (data, treatment, y, options, wrapper); events (data, time, event, options, wrapper); hurdle and count (data, y, options, wrapper);
    // recurrent (data, offsets, times, end times, options, wrapper)
    const Data data(in[1]);
    const int n = data.table.num_rows;
    const auto length = [&](const std::vector<double>& v, const char* name) {
      if (v.size() != static_cast<std::size_t>(n)) {
        throw std::invalid_argument(std::string(name) + " must have an element per row of the data");
      }
    };
    if (fits(command, "wfit_causal")) {
      arguments(5);
      const std::vector<double> z = numbers_of(in[2]), y = numbers_of(in[3]);
      length(z, "treatment");
      length(y, "y");
      const Call c = call_of(in[4]);
      const auto o = wrapper_options_of<bart::CausalFitOptions>(c.options, in[5]);
      watched(c.progress, [&](const bart::ShareDone& report) {
        out[0] = waits ? keep_wrapper(bart::WrapperModel::fit_causal(data.table, z.data(), y.data(), o, c.num_threads, report))
                       : keep_build(bart::ModelBuild::fit_causal(data.table, z.data(), y.data(), o, c.num_threads));
      });
    } else if (fits(command, "wfit_events")) {
      arguments(5);
      const std::vector<double> time = numbers_of(in[2]);
      length(time, "time");
      std::vector<std::int32_t> event;
      for (const int v : integers_of(in[3], "event")) {
        event.push_back(v);
      }
      if (event.size() != static_cast<std::size_t>(n)) {
        throw std::invalid_argument("event must have an element per row of the data");
      }
      const Call c = call_of(in[4]);
      const auto o = wrapper_options_of<bart::EventFitOptions>(c.options, in[5]);
      watched(c.progress, [&](const bart::ShareDone& report) {
        out[0] = waits ? keep_wrapper(bart::WrapperModel::fit_events(data.table, time.data(), event.data(), o, c.num_threads, report))
                       : keep_build(bart::ModelBuild::fit_events(data.table, time.data(), event.data(), o, c.num_threads));
      });
    } else if (fits(command, "wfit_hurdle")) {
      arguments(4);
      const std::vector<double> y = numbers_of(in[2]);
      length(y, "y");
      const Call c = call_of(in[3]);
      const auto o = wrapper_options_of<bart::HurdleFitOptions>(c.options, in[4]);
      watched(c.progress, [&](const bart::ShareDone& report) {
        out[0] = waits ? keep_wrapper(bart::WrapperModel::fit_hurdle(data.table, y.data(), o, c.num_threads, report))
                       : keep_build(bart::ModelBuild::fit_hurdle(data.table, y.data(), o, c.num_threads));
      });
    } else if (fits(command, "wfit_count")) {
      arguments(4);
      const std::vector<double> y = numbers_of(in[2]);
      length(y, "y");
      const Call c = call_of(in[3]);
      const auto o = wrapper_options_of<bart::CountFitOptions>(c.options, in[4]);
      watched(c.progress, [&](const bart::ShareDone& report) {
        out[0] = waits ? keep_wrapper(bart::WrapperModel::fit_count(data.table, y.data(), o, c.num_threads, report))
                       : keep_build(bart::ModelBuild::fit_count(data.table, y.data(), o, c.num_threads));
      });
    } else {
      arguments(6);
      const Histories h(in[2], in[3], in[4], n);
      const Call c = call_of(in[5]);
      const auto o = wrapper_options_of<bart::EventFitOptions>(c.options, in[6]);
      watched(c.progress, [&](const bart::ShareDone& report) {
        out[0] = waits ? keep_wrapper(bart::WrapperModel::fit_recurrent(data.table, h.view, o, c.num_threads, report))
                       : keep_build(bart::ModelBuild::fit_recurrent(data.table, h.view, o, c.num_threads));
      });
    }
  } else if (command == "wdeserialize") {
    arguments(1);
    require(mxIsUint8(in[1]), "the bytes of a model must be uint8");
    out[0] = keep_wrapper(bart::WrapperModel::deserialize(static_cast<const unsigned char*>(mxGetData(in[1])), mxGetNumberOfElements(in[1])));
  } else if (command == "wfree" || command == "mfree") {
    arguments(1);
    (command == "wfree" ? static_cast<void>(wrappers().erase(scalar_of(in[1]))) : static_cast<void>(multiclasses().erase(scalar_of(in[1]))));
    unlock_if_none();
  } else if (command == "winfo") {
    arguments(1);
    const bart::WrapperModel& m = found_in(wrappers(), in[1]);
    const char* names[] = {"kind", "kind_name", "features", "use_missing_data", "roles", "num_trees", "num_samples", "column_names", "column_levels",
                           "is_factor"};
    out[0] = mxCreateStructMatrix(1, 1, 10, names);
    mxSetField(out[0], 0, "kind", mxCreateDoubleScalar(m.kind()));
    mxSetField(out[0], 0, "kind_name", text(bart::kind_name(m.kind())));
    mxSetField(out[0], 0, "features", texts(m.features()));
    mxSetField(out[0], 0, "use_missing_data", mxCreateLogicalScalar(m.use_missing_data()));
    const std::vector<std::string> roles = m.roles();
    mxSetField(out[0], 0, "roles", texts(roles));
    std::vector<int> trees;
    for (const std::string& role : roles) {
      trees.push_back(m.num_trees(role));
    }
    mxSetField(out[0], 0, "num_trees", matrix(trees, 1, trees.size()));
    mxSetField(out[0], 0, "num_samples", mxCreateDoubleScalar(m.num_samples()));
    columns_info(m.columns(), out[0]);
  } else if (command == "wserialize") {
    arguments(1);
    const std::vector<unsigned char> b = found_in(wrappers(), in[1]).serialize();
    out[0] = bytes(b.data(), b.size());
  } else if (command == "wsummary") {
    arguments(1);
    out[0] = results_of(found_in(wrappers(), in[1]).summary());
  } else if (command == "wsummary_text") {  // (model): R's print() text
    arguments(1);
    out[0] = text(found_in(wrappers(), in[1]).summary_text());
  } else if (command == "wfit_results") {
    arguments(1);
    out[0] = results_of(found_in(wrappers(), in[1]).fit_results());
  } else if (command == "wcausal" || command == "wcurves" || command == "whazard" || command == "wrecurrent" || command == "whurdle" || command == "wcount") {
    // (model, data, threads, ...): causal scores ([]: none), conf_level; curves horizon, conf_level; hazard data 0, event, conf_level;
    // recurrent offsets, times, end times, conf_level; hurdle conf_level, seed ([]: the model's), keep draws;
    // count exposure ([]: 1 each), conf_level, keep draws
    require(nrhs >= 4, "the number of arguments is wrong");
    const bart::WrapperModel m = found_in(wrappers(), in[1]);
    const Data data(in[2]);
    const int threads = integer_of(in[3], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) {
      if (command == "wcausal") {
        arguments(5);
        std::vector<double> scores;
        const bool given = !mxIsEmpty(in[4]);
        if (given) {
          scores = numbers_of(in[4]);
          if (scores.size() != static_cast<std::size_t>(data.table.num_rows)) {
            throw std::invalid_argument("there must be one propensity score per row");
          }
        }
        out[0] = results_of(m.causal_effects(data.table, given ? scores.data() : nullptr, scalar_of(in[5]), threads));
      } else if (command == "wcurves") {
        arguments(5);
        out[0] = results_of(m.event_curves(data.table, scalar_of(in[4]), scalar_of(in[5]), threads));
      } else if (command == "whazard") {
        arguments(6);
        const Data zero(in[4]);
        out[0] = results_of(m.hazard_ratio(data.table, zero.table, integer_of(in[5], "Event"), scalar_of(in[6]), threads));
      } else if (command == "wrecurrent") {
        arguments(7);
        const Histories h(in[4], in[5], in[6], data.table.num_rows);
        out[0] = results_of(m.recurrent(data.table, h.view, scalar_of(in[7]), threads));
      } else if (command == "wcount") {
        arguments(6);
        std::vector<double> exposure;
        const bool given = !mxIsEmpty(in[4]);
        if (given) {
          exposure = numbers_of(in[4]);
          if (exposure.size() != static_cast<std::size_t>(data.table.num_rows)) {
            throw std::invalid_argument("Exposure must have an element per row of the data, or be one number");
          }
        }
        out[0] = results_of(m.count(data.table, given ? exposure.data() : nullptr, scalar_of(in[5]), scalar_of(in[6]) != 0, threads));
      } else {
        arguments(6);
        std::int32_t seed = 0;
        const bool given = !mxIsEmpty(in[5]);
        if (given) {
          seed = integer_of(in[5], "Seed");
        }
        out[0] = results_of(m.hurdle(data.table, scalar_of(in[4]), given ? &seed : nullptr, scalar_of(in[6]) != 0, threads));
      }
    });
  } else if (fits(command, "mfit")) {  // (data, class codes from 0, labels, options, multiclass options)
    arguments(5);
    const MulticlassProblem p(in[1], in[2], in[3], in[4], in[5]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      out[0] = waits ? keep_multiclass(bart::Multiclass::fit(p.data.table, p.codes.data(), p.labels, p.options, p.call.num_threads, report))
                     : keep_build(bart::ModelBuild::fit_multiclass(p.data.table, p.codes.data(), p.labels, p.options, p.call.num_threads));
    });
  } else if (command == "mfit_messages") {  // (number of classes, multiclass options): what R prints before it builds one
    arguments(2);
    out[0] = text(bart::multiclass_fit_messages(integer_of(in[1], "the number of classes"), multiclass_options_of(bart::FitOptions(), in[2])));
  } else if (fits(command, "mfit_cv")) {  // (as mfit, options of the cross-validation): the model and the results
    arguments(6);
    const MulticlassProblem p(in[1], in[2], in[3], in[4], in[5]);
    const bart::CvOptions cv = cv_options_of(in[6]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      if (!waits) {
        out[0] = keep_build(bart::ModelBuild::fit_multiclass_cv(p.data.table, p.codes.data(), p.labels, p.options, cv, p.call.num_threads));
        return;
      }
      bart::MulticlassCvModel m = bart::fit_multiclass_cv(p.data.table, p.codes.data(), p.labels, p.options, cv, p.call.num_threads, report);
      out[0] = keep_multiclass(std::move(m.model));
      out[1] = results_of(m.stats);
    });
  } else if (command == "mcv_messages") {  // (options, multiclass options, options of the cross-validation, [] or its results)
    arguments(4);
    const bart::MulticlassFitOptions o = multiclass_options_of(call_of(in[1]).options, in[2]);
    const bart::CvOptions cv = cv_options_of(in[3]);
    const bool done = mxIsStruct(in[4]);
    const bart::Results stats = done ? results_from(in[4]) : bart::Results();
    out[0] = text(bart::multiclass_cv_message(o, cv, done ? &stats : nullptr));
  } else if (command == "mdeserialize") {
    arguments(1);
    require(mxIsUint8(in[1]), "the bytes of a model must be uint8");
    out[0] = keep_multiclass(bart::Multiclass::deserialize(static_cast<const unsigned char*>(mxGetData(in[1])), mxGetNumberOfElements(in[1])));
  } else if (command == "minfo") {
    arguments(1);
    const bart::Multiclass& m = found_in(multiclasses(), in[1]);
    const char* names[] = {"kind", "kind_name", "method", "class_labels", "num_classes", "num_samples", "num_trees", "features", "class_order",
                           "reference_class", "column_names", "column_levels", "is_factor"};
    out[0] = mxCreateStructMatrix(1, 1, 13, names);
    mxSetField(out[0], 0, "kind", mxCreateDoubleScalar(m.kind()));
    mxSetField(out[0], 0, "kind_name", text(bart::kind_name(m.kind())));
    mxSetField(out[0], 0, "method", mxCreateDoubleScalar(static_cast<int>(m.method())));
    mxSetField(out[0], 0, "class_labels", texts(m.class_labels()));
    mxSetField(out[0], 0, "num_classes", mxCreateDoubleScalar(m.num_classes()));
    mxSetField(out[0], 0, "num_samples", mxCreateDoubleScalar(m.num_samples()));
    mxSetField(out[0], 0, "num_trees", mxCreateDoubleScalar(m.num_trees()));
    mxSetField(out[0], 0, "features", texts(m.features()));
    std::vector<int> order = m.class_order();
    for (int& c : order) {
      c++;  // MATLAB counts from 1
    }
    mxSetField(out[0], 0, "class_order", matrix(order, 1, order.size()));
    mxSetField(out[0], 0, "reference_class", mxCreateDoubleScalar(m.reference_class() + 1));  // 0: none
    columns_info(m.columns(), out[0]);
  } else if (command == "mserialize") {
    arguments(1);
    const std::vector<unsigned char> b = found_in(multiclasses(), in[1]).serialize();
    out[0] = bytes(b.data(), b.size());
  } else if (command == "msummary") {  // (model): R's summary() text
    arguments(1);
    out[0] = text(found_in(multiclasses(), in[1]).summary(BART_VERSION));
  } else if (command == "mfit_results") {
    arguments(1);
    out[0] = results_of(found_in(multiclasses(), in[1]).fit_results());
  } else if (command == "mcovariances") {
    arguments(1);
    const bart::Multiclass& m = found_in(multiclasses(), in[1]);
    const std::vector<double> c = m.covariances();
    const mwSize D = c.empty() ? 0 : m.num_classes() - 1, S = c.empty() ? 0 : m.num_samples();
    const mwSize dims[3] = {D, D, S};
    out[0] = mxCreateNumericArray(3, dims, mxDOUBLE_CLASS, mxREAL);
    std::copy(c.begin(), c.end(), mxGetPr(out[0]));
  } else if (command == "mprobabilities" || command == "mintervals") {  // (model, data, threads[, conf_level]): n x K, and draws n x S x K; or n x 2 x K
    require(nrhs >= 4, "the number of arguments is wrong");
    const bart::Multiclass m = found_in(multiclasses(), in[1]);
    const Data data(in[2]);
    const int threads = integer_of(in[3], "NumThreads");
    const mwSize n = data.table.num_rows, K = m.num_classes(), S = m.num_samples();
    watched(nullptr, [&](const bart::ShareDone&) {
      if (command == "mprobabilities") {
        arguments(3);
        out[0] = mxCreateDoubleMatrix(n, K, mxREAL);
        double* draws = nullptr;
        if (nlhs > 1) {
          const mwSize dims[3] = {n, S, K};
          out[1] = mxCreateNumericArray(3, dims, mxDOUBLE_CLASS, mxREAL);
          draws = mxGetPr(out[1]);
        }
        m.probabilities(data.table, threads, mxGetPr(out[0]), draws);
      } else {
        arguments(4);
        const mwSize dims[3] = {n, 2, K};
        out[0] = mxCreateNumericArray(3, dims, mxDOUBLE_CLASS, mxREAL);
        m.credible_intervals(data.table, scalar_of(in[4]), threads, mxGetPr(out[0]));
      }
    });
  } else if (command == "mpartial") {  // (model, data, threads, feature from 1, values): R's pd_plot(), values x S x K
    arguments(5);
    const bart::Multiclass m = found_in(multiclasses(), in[1]);
    const Data data(in[2]);
    const int threads = integer_of(in[3], "NumThreads"), feature = integer_of(in[4], "the feature") - 1;
    const std::vector<double> values = numbers_of(in[5]);
    const mwSize dims[3] = {static_cast<mwSize>(values.size()), static_cast<mwSize>(m.num_samples()), static_cast<mwSize>(m.num_classes())};
    out[0] = mxCreateNumericArray(3, dims, mxDOUBLE_CLASS, mxREAL);
    watched(nullptr, [&](const bart::ShareDone&) { m.partial_dependence(data.table, feature, values, threads, mxGetPr(out[0])); });
  } else if (command == "minclusion") {  // (model, whether trees are counted): R's investigate_var_importance()
    arguments(2);
    out[0] = results_of(found_in(multiclasses(), in[1]).inclusion(scalar_of(in[2]) != 0));
  } else if (command == "mpermutation") {  // (as mfit, columns, permutations): R's cov_importance_test()
    arguments(7);
    const MulticlassProblem p(in[1], in[2], in[3], in[4], in[5]);
    const std::vector<int> columns = integers_of(in[6], "Columns", 1);
    const int permutations = integer_of(in[7], "NumPermutations");
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      const bart::PermutationTest t =
          bart::multiclass_permutation_test(p.data.table, p.codes.data(), p.labels, p.options, columns, permutations, p.call.num_threads, report);
      const char* names[] = {"Fit", "PermutedFits", "PValue"};
      out[0] = mxCreateStructMatrix(1, 1, 3, names);
      mxSetField(out[0], 0, "Fit", mxCreateDoubleScalar(t.fit));
      mxSetField(out[0], 0, "PermutedFits", matrix(t.permuted_fits, t.permuted_fits.size(), 1));
      mxSetField(out[0], 0, "PValue", mxCreateDoubleScalar(t.p_value));
    });
  } else if (command == "merrors") {  // (class codes from 0, probabilities n x K)
    arguments(2);
    std::vector<std::int32_t> codes;
    for (const int v : integers_of(in[1], "the classes")) {
      codes.push_back(v);
    }
    require(is_numbers(in[2]) && mxGetM(in[2]) == codes.size(), "the probabilities must have a row per element of y");
    out[0] = results_of(bart::Multiclass::errors(codes.data(), mxGetPr(in[2]), static_cast<int>(codes.size()), static_cast<int>(mxGetN(in[2]))));
  } else if (command == "kprogress") {  // (build, whether the text is whole, whether with the convergence): the progress and R's text of it
    arguments(3);
    const bart::Results now = build_of(in[1]).progress(scalar_of(in[3]) != 0);
    out[0] = results_of(now);
    if (nlhs > 1) {
      out[1] = text(bart::ModelBuild::text(now, scalar_of(in[2]) != 0));
    }
  } else if (command == "kwatch") {  // (build): the progress with the convergence and the draws so far, R's text of it, and the figure of the draws in JSON ('': no chain has begun)
    arguments(1);
    const bart::Results now = build_of(in[1]).progress(true, true);
    const bart::plot::Figure figure = bart::plot::build_draws(now);  // an error for a kind of model that does not show its draws
    out[0] = results_of(now);
    if (nlhs > 1) {
      out[1] = text(bart::ModelBuild::text(now, false));
    }
    if (nlhs > 2) {
      out[2] = text(figure.panels.empty() ? "" : figure.to_json());
    }
  } else if (command == "kstop") {  // (build): what R prints
    arguments(1);
    out[0] = text(bart::ModelBuild::stop_text(build_of(in[1]).stop()));
  } else if (command == "kmodel") {  // (build that is done): the number of the model, its class (bart::BuildKind) and the statistics of a cross-validation (no fields: there was none)
    arguments(1);
    const bart::ModelBuild& build = build_of(in[1]);
    const bart::BuildKind kind = build.kind();
    switch (kind) {
      case bart::BuildKind::extended: out[0] = keep_extended(build.extended_model()); break;
      case bart::BuildKind::multiclass: out[0] = keep_multiclass(build.multiclass_model()); break;
      case bart::BuildKind::wrapper: out[0] = keep_wrapper(build.wrapper_model()); break;
      case bart::BuildKind::bcf: out[0] = keep_causal_forest(build.bcf_model()); break;
      default: out[0] = keep(build.model());  // if it is undecided there is no model, and this has the error
    }
    if (nlhs > 1) {
      out[1] = mxCreateDoubleScalar(static_cast<int>(kind));
    }
    if (nlhs > 2) {
      out[2] = results_of(build.stats());
    }
  } else if (command == "kfree") {
    arguments(1);
    builds().erase(scalar_of(in[1]));
    unlock_if_none();
  } else if (fits(command, "xfit") || fits(command, "xfit_ordinal")) {  // (data, y or the levels from 0, options, extended options)
    arguments(4);
    const Data data(in[1]);
    const std::vector<double> y = numbers_of(in[2]);
    if (y.size() != static_cast<std::size_t>(data.table.num_rows)) {
      throw std::invalid_argument("the data have " + std::to_string(data.table.num_rows) + " rows and the response " + std::to_string(y.size()) + " values");
    }
    const Call c = call_of(in[3]);
    const bart::ExtendedFitOptions o = extended_options_of(c.options, in[4], data.table.num_rows);
    std::vector<std::int32_t> level;
    const bool ordinal = fits(command, "xfit_ordinal");
    if (ordinal) {
      for (const int v : integers_of(in[2], "the levels")) {
        level.push_back(v);
      }
    }
    watched(c.progress, [&](const bart::ShareDone& report) {
      if (waits) {
        out[0] = keep_extended(ordinal ? bart::ExtendedModel::fit_ordinal(data.table, level.data(), o, c.num_threads, report)
                                       : bart::ExtendedModel::fit(data.table, y.data(), o, c.num_threads, report));
      } else {
        out[0] = keep_build(ordinal ? bart::ModelBuild::fit_ordinal(data.table, level.data(), o, c.num_threads)
                                    : bart::ModelBuild::fit_extended(data.table, y.data(), o, c.num_threads));
      }
    });
  } else if (command == "xordinal") {  // (data, the levels from 0, options, extended options, name, struct): the results and the features, see bart_ordinal_call.hpp
    arguments(6);
    const OrdinalProblem p(in[1], in[2], in[3], in[4]);
    require(mxIsStruct(in[6]), "the arguments must be a struct");
    const OrdinalCall call(text_of(in[5]), ReadStruct{in[6]});
    watched(p.call.progress, [&](const bart::ShareDone& report) { out[0] = results_of(call.run(p.data.table, p.level.data(), p.options, p.call.num_threads, report)); });
    if (nlhs > 1) {
      out[1] = texts(bart::ordinal_features_of(p.data.table, p.options));
    }
  } else if (fits(command, "xfit_ordinal_cv")) {  // (data, the levels from 0, options, extended options, options of the cross-validation): the model and the results
    arguments(5);
    const OrdinalProblem p(in[1], in[2], in[3], in[4]);
    const bart::CvOptions cv = cv_options_of(in[5]);
    watched(p.call.progress, [&](const bart::ShareDone& report) {
      if (!waits) {
        out[0] = keep_build(bart::ModelBuild::fit_ordinal_cv(p.data.table, p.level.data(), p.options, cv, p.call.num_threads));
        return;
      }
      bart::OrdinalCvModel m = bart::fit_ordinal_cv(p.data.table, p.level.data(), p.options, cv, p.call.num_threads, report);
      out[0] = keep_extended(std::move(m.model));
      if (nlhs > 1) {
        out[1] = results_of(m.stats);
      }
    });
  } else if (command == "xcv_messages") {  // (options, extended options, options of the cross-validation, [] or its results)
    arguments(4);
    const bart::ExtendedFitOptions o = extended_options_of(call_of(in[1]).options, in[2], 0);
    const bool none = mxIsEmpty(in[4]);
    const bart::Results r = none ? bart::Results() : results_from(in[4]);
    out[0] = text(bart::ordinal_cv_message(o, cv_options_of(in[3]), none ? nullptr : &r));
  } else if (command == "xpartial") {  // (model, data, feature from 1, values, threads)
    arguments(5);
    const bart::ExtendedModel m = found_in(extended_models(), in[1]);
    const Data data(in[2]);
    const int feature = integer_of(in[3], "the feature") - 1, threads = integer_of(in[5], "NumThreads");
    const std::vector<double> values = numbers_of(in[4]);
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.partial_dependence(data.table, feature, values, threads)); });
  } else if (command == "xdeserialize" || command == "bdeserialize") {
    arguments(1);
    require(mxIsUint8(in[1]), "the bytes of a model must be uint8");
    const unsigned char* b = static_cast<const unsigned char*>(mxGetData(in[1]));
    const std::size_t size = mxGetNumberOfElements(in[1]);
    out[0] = command == "xdeserialize" ? keep_extended(bart::ExtendedModel::deserialize(b, size)) : keep_causal_forest(bart::BcfModel::deserialize(b, size));
  } else if (command == "xfree" || command == "bfree") {
    arguments(1);
    (command == "xfree" ? static_cast<void>(extended_models().erase(scalar_of(in[1]))) : static_cast<void>(causal_forests().erase(scalar_of(in[1]))));
    unlock_if_none();
  } else if (command == "xserialize" || command == "bserialize") {
    arguments(1);
    const std::vector<unsigned char> b =
        command == "xserialize" ? found_in(extended_models(), in[1]).serialize() : found_in(causal_forests(), in[1]).serialize();
    out[0] = bytes(b.data(), b.size());
  } else if (command == "xinfo") {
    arguments(1);
    const bart::ExtendedModel& m = found_in(extended_models(), in[1]);
    const char* names[] = {"kind_name", "classification", "ordinal", "censored", "heteroskedastic", "log_response", "num_samples", "labels", "linear_covariates",
                           "random_intercepts", "groups", "quantile", "nonparametric_errors"};
    out[0] = mxCreateStructMatrix(1, 1, 13, names);
    mxSetField(out[0], 0, "kind_name", text(bart::kind_name(m.kind())));
    mxSetField(out[0], 0, "classification", mxCreateLogicalScalar(m.classification()));
    mxSetField(out[0], 0, "ordinal", mxCreateLogicalScalar(m.ordinal()));
    mxSetField(out[0], 0, "censored", mxCreateLogicalScalar(m.censored()));
    mxSetField(out[0], 0, "heteroskedastic", mxCreateLogicalScalar(m.heteroskedastic()));
    mxSetField(out[0], 0, "log_response", mxCreateLogicalScalar(m.log_response()));
    mxSetField(out[0], 0, "num_samples", mxCreateDoubleScalar(m.num_samples()));
    mxSetField(out[0], 0, "labels", texts(m.labels()));
    mxSetField(out[0], 0, "linear_covariates", texts(m.linear_covariates()));
    mxSetField(out[0], 0, "random_intercepts", text(m.random_intercepts()));
    mxSetField(out[0], 0, "groups", texts(m.groups()));
    mxSetField(out[0], 0, "quantile", mxCreateDoubleScalar(m.quantile()));
    mxSetField(out[0], 0, "nonparametric_errors", mxCreateLogicalScalar(m.nonparametric_errors()));
  } else if (command == "xtrees") {  // (model): its trees as a model of their own
    arguments(1);
    out[0] = keep(found_in(extended_models(), in[1]).trees());
  } else if (command == "xpredict") {  // (model, data, conf_level, keep draws, threads, summarize_posterior_via)
    arguments(6);
    const bart::ExtendedModel m = found_in(extended_models(), in[1]);  // a copy, which shares the trees
    const Data data(in[2]);
    const double conf_level = scalar_of(in[3]);
    const bool keep_draws = scalar_of(in[4]) != 0;
    const int threads = integer_of(in[5], "NumThreads");
    const bart::SummarizePosteriorVia via = bart::summarize_posterior_via_of(text_of(in[6]));
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.predict(data.table, conf_level, keep_draws, threads, via)); });
  } else if (command == "xaft") {  // (model, data, times, log scale, horizon, conf_level, keep draws, threads)
    arguments(8);
    const bart::ExtendedModel m = found_in(extended_models(), in[1]);
    const Data data(in[2]);
    const std::vector<double> times = numbers_of(in[3]);
    const bool log_scale = scalar_of(in[4]) != 0, keep_draws = scalar_of(in[7]) != 0;
    const double horizon = scalar_of(in[5]), conf_level = scalar_of(in[6]);
    const int threads = integer_of(in[8], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) {
      out[0] = results_of(m.aft_survival(data.table, times, log_scale, horizon, conf_level, keep_draws, threads));
    });
  } else if (command == "xconvergence_diagnostics") {  // as convergence_diagnostics, with f(x) of the whole model; convergence_text prints them
    arguments(9);
    const bart::ExtendedModel m = found_in(extended_models(), in[1]);
    const std::optional<Data> training = optional_data(in[2]);
    const bart::ConvergenceOptions o = convergence_options_of(in);
    const int threads = integer_of(in[9], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.convergence_diagnostics(training ? &training->table : nullptr, o, threads)); });
  } else if (command == "xlinear_part") {
    arguments(1);
    out[0] = results_of(found_in(extended_models(), in[1]).linear_part());
  } else if (command == "xcutpoints") {
    arguments(1);
    out[0] = results_of(found_in(extended_models(), in[1]).cutpoints());
  } else if (command == "xerror_density") {  // (model, grid or empty, conf_level, threads)
    arguments(4);
    const bart::ExtendedModel m = found_in(extended_models(), in[1]);
    const std::vector<double> grid = numbers_of(in[2]);
    const double conf_level = scalar_of(in[3]);
    const int threads = integer_of(in[4], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.error_density(grid, conf_level, threads)); });
  } else if (command == "xfit_results") {
    arguments(1);
    out[0] = results_of(found_in(extended_models(), in[1]).fit_results());
  } else if (command == "xsummary") {  // (model): R's summary() text
    arguments(1);
    out[0] = text(found_in(extended_models(), in[1]).summary(BART_VERSION));
  } else if (command == "xsummary_values") {
    arguments(1);
    out[0] = results_of(found_in(extended_models(), in[1]).summary_values());
  } else if (command == "msummary_values") {
    arguments(1);
    out[0] = results_of(found_in(multiclasses(), in[1]).summary_values());
  } else if (command == "xfit_messages") {
    // (data, options, extended options, whether ordinal, target level, whether y is of an integer type): what R prints before the sampler starts
    arguments(6);
    const Data data(in[1]);
    const Call c = call_of(in[2]);
    const bart::ExtendedFitOptions o = extended_options_of(c.options, in[3], data.table.num_rows);
    out[0] = text(bart::ExtendedModel::fit_messages(data.table, o, scalar_of(in[4]) != 0, text_of(in[5]), scalar_of(in[6]) != 0));
  } else if (command == "bfit_messages") {  // (options, options of the causal forest)
    arguments(2);
    out[0] = text(bart::BcfModel::fit_messages(bcf_options_of(call_of(in[1], bart::BcfFitOptions()).options, in[2])));
  } else if (fits(command, "bfit")) {  // (data, treatment, y, options, options of the causal forest)
    arguments(5);
    const Data data(in[1]);
    const std::vector<double> z = numbers_of(in[2]), y = numbers_of(in[3]);
    const Call c = call_of(in[4], bart::BcfFitOptions());
    const bart::BcfFitOptions o = bcf_options_of(c.options, in[5]);
    const std::size_t n = data.table.num_rows;
    if (z.size() != n || y.size() != n || (!o.propensity_scores.empty() && o.propensity_scores.size() != n)) {
      throw std::invalid_argument("treatment, y and the propensity scores must have an element per row of the data");
    }
    watched(c.progress, [&](const bart::ShareDone& report) {
      out[0] = waits ? keep_causal_forest(bart::BcfModel::fit(data.table, z.data(), y.data(), o, c.num_threads, report))
                     : keep_build(bart::ModelBuild::fit_bcf(data.table, z.data(), y.data(), o, c.num_threads));
    });
  } else if (command == "binfo") {
    arguments(1);
    const bart::BcfModel& m = found_in(causal_forests(), in[1]);
    const char* names[] = {"num_samples", "num_trees", "num_effect_trees", "estimated_propensity", "column_names", "column_levels", "is_factor"};
    out[0] = mxCreateStructMatrix(1, 1, 7, names);
    mxSetField(out[0], 0, "num_samples", mxCreateDoubleScalar(m.num_samples()));
    mxSetField(out[0], 0, "num_trees", mxCreateDoubleScalar(m.num_trees()));
    mxSetField(out[0], 0, "num_effect_trees", mxCreateDoubleScalar(m.num_effect_trees()));
    mxSetField(out[0], 0, "estimated_propensity", mxCreateLogicalScalar(m.estimated_propensity()));
    columns_info(m.columns(), out[0]);
  } else if (command == "beffects") {  // (model, data, scores or [], conf_level, threads)
    arguments(5);
    const bart::BcfModel m = found_in(causal_forests(), in[1]);
    const Data data(in[2]);
    const bool given = !mxIsEmpty(in[3]);
    const std::vector<double> scores = given ? numbers_of(in[3]) : std::vector<double>();
    if (given && scores.size() != static_cast<std::size_t>(data.table.num_rows)) {
      throw std::invalid_argument("there must be one propensity score per row");
    }
    const double conf_level = scalar_of(in[4]);
    const int threads = integer_of(in[5], "NumThreads");
    watched(nullptr, [&](const bart::ShareDone&) { out[0] = results_of(m.effects(data.table, given ? scores.data() : nullptr, conf_level, threads)); });
  } else if (command == "bsummary") {
    arguments(1);
    out[0] = results_of(found_in(causal_forests(), in[1]).summary());
  } else if (command == "bfit_results") {
    arguments(1);
    out[0] = results_of(found_in(causal_forests(), in[1]).fit_results());
  } else if (command == "bsummary_text") {  // (model): R's print() text
    arguments(1);
    out[0] = text(found_in(causal_forests(), in[1]).summary_text());
  } else if (command == "model_check") {
    // (R's name of the check, model, training data or [], new data or [], the table to search in or [], threads, options, progress or [])
    arguments(8);
    const std::string name = text_of(in[1]);
    const bart::AnyModel model = any_model(in[2]);
    const std::optional<Data> training = optional_data(in[3]), new_data = optional_data(in[4]), search_in = optional_data(in[5]);
    const int threads = integer_of(in[6], "NumThreads");
    bart::CheckOptions o = model_check_options_of(in[7]);
    o.new_data = new_data ? &new_data->table : nullptr;
    o.search_in = search_in ? &search_in->table : nullptr;
    watched(mxIsEmpty(in[8]) ? nullptr : in[8],
            [&](const bart::ShareDone& report) { out[0] = check_of(model_check(name, model, training ? &training->table : nullptr, o, threads, report)); });
  } else if (command == "finish_posterior_predictive") {  // (unfinished results, the values of the user's functions at y, those at every set: sets x functions)
    arguments(3);
    out[0] = check_of(bart::finish_posterior_predictive(check_from(in[1]), numbers_of(in[2]), numbers_of(in[3])));
  } else if (command == "check_text") {  // (results, digits)
    arguments(2);
    out[0] = text(bart::check_text(check_from(in[1]), integer_of(in[2], "Digits")));
  } else if (command == "check_figures") {  // (results): the descriptions of the figures, in JSON
    arguments(1);
    const bart::Results check = check_from(in[1]);
    std::vector<std::string> all;
    for (int i = 0; i < bart::num_check_figures(check); i++) {
      all.push_back(bart::check_figure(check, i).to_json());
    }
    out[0] = texts(all);
  } else if (command == "figure") {  // (kind, a): the description of a figure, in JSON
    arguments(2);
    out[0] = text(figure_of(text_of(in[1]), in[2]).to_json());
  } else {
    throw Failure("bartmachine:internal", "there is no command " + command);
  }
}

// What run() failed with, kept where no destructor is needed
char failure_id[100], failure_message[2000];

bool failed(const char* id, const char* message) {
  std::snprintf(failure_id, sizeof failure_id, "%s", id);
  std::snprintf(failure_message, sizeof failure_message, "%s", message);
  return true;
}

bool run_guarded(int nlhs, mxArray* out[], int nrhs, const mxArray* in[]) {
  try {
    run(nlhs, out, nrhs, in);
    return false;
  } catch (const Failure& e) {
    return failed(e.id.c_str(), e.what());
  } catch (const std::invalid_argument& e) {
    return failed("bartmachine:invalid", e.what());
  } catch (const std::bad_alloc&) {
    return failed("bartmachine:memory", "out of memory");
  } catch (const std::exception& e) {
    return failed("bartmachine:failed", e.what());
  } catch (...) {
    return failed("bartmachine:failed", "an unknown error");
  }
}

}  // namespace

void mexFunction(int nlhs, mxArray* plhs[], int nrhs, const mxArray* prhs[]) {
  if (run_guarded(nlhs, plhs, nrhs, prhs)) {
    mexErrMsgIdAndTxt(failure_id, "%s", failure_message);
  }
}
