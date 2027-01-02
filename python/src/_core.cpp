// The compiled part of the package: the engine's C++ interface (bart.hpp) for the Python code beside it, which has checked and converted the
// arguments. A table is a list with a tuple per column: (name, float64 array), or (name, int32 array of codes, list of levels).
#include "bart_build.hpp"
#include "bart_extended_models.hpp"
#include "bart_model_checks.hpp"
#include "bart_option_names.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"

#include <pybind11/numpy.h>
#include <pybind11/pybind11.h>
#include <pybind11/stl.h>

#include <array>
#include <map>
#include <optional>
#include <type_traits>

namespace py = pybind11;

namespace {

using Numbers = py::array_t<double, py::array::c_style>;
using Codes = py::array_t<std::int32_t, py::array::c_style>;
using Matrix = py::array_t<double, py::array::f_style>;

// Holds on to the arrays, whose memory the engine reads
struct Data {
  bart::Table table;
  std::vector<py::array> arrays;

  Data(const py::list& columns, int num_rows) {
    table.num_rows = num_rows;
    for (const py::handle item : columns) {
      const auto column = py::cast<py::tuple>(item);
      bart::Column to;
      to.name = py::cast<std::string>(column[0]);
      const auto keep = [&](const py::array& a) {
        if (a.ndim() != 1 || a.shape(0) != num_rows) {
          throw std::invalid_argument("column \"" + to.name + "\" must have " + std::to_string(num_rows) + " values");
        }
        arrays.push_back(a);
      };
      if (column.size() == 2) {
        const auto numbers = py::cast<Numbers>(column[1]);
        keep(numbers);
        to.numbers = numbers.data();
      } else {
        const auto codes = py::cast<Codes>(column[1]);
        keep(codes);
        to.codes = codes.data();
        to.levels = py::cast<std::vector<std::string>>(column[2]);
      }
      table.columns.push_back(std::move(to));
    }
  }
};

py::dict default_options() {
  bart::FitOptions o;
  py::dict out;
  for_each_simple_option(o, [&](const char* name, const auto& value) { out[name] = value; });
  out["mh_prob_steps"] = py::tuple(py::cast(o.step_weights));
  out["keep_leaf_y_avg"] = o.keep_leaf_y_avg;  // not in bart_option_names.hpp
  out["s_sq_y"] = "mse";
  out["response_transform"] = "none";
  out["nonparametric_errors"] = o.nonparametric_errors;
  out["error_prior"] = py::none();
  for (const char* name : {"sig_sq_est", "seed", "cov_prior_vec", "interaction_constraints", "quantile"}) {
    out[name] = py::none();
  }
  return out;
}

// Sets what is given; the rest keeps its default, which causal forests have others of
void set_options(bart::FitOptions& o, const py::dict& given) {
  const auto set = [&](const char* name, auto& to) {
    if (!given.contains(name)) {
      return;
    }
    try {
      to = py::cast<std::decay_t<decltype(to)>>(given[name]);
    } catch (const py::cast_error&) {
      throw py::type_error(std::string(name) + " has a value of the wrong type or beyond its range");
    }
  };
  for_each_simple_option(o, set);
  set("mh_prob_steps", o.step_weights);
  set("keep_leaf_y_avg", o.keep_leaf_y_avg);
  set("cov_prior_vec", o.column_weights);
  set("interaction_constraints", o.interaction_constraints);
  if (o.factor_orders < 0) {
    throw std::invalid_argument("factor_orders must not be negative");
  }
  if (given.contains("s_sq_y")) {
    std::string value;
    set("s_sq_y", value);
    set_s_sq_y(o, value);
  }
  if (given.contains("response_transform")) {
    std::string value;
    set("response_transform", value);
    set_response_transform(o, value);
  }
  if (given.contains("quantile")) {
    double value = 0;
    set("quantile", value);
    set_quantile(o, value, given.contains("k"));
  }
  set("nonparametric_errors", o.nonparametric_errors);
  if (given.contains("error_prior")) {
    std::map<std::string, double> parts;
    set("error_prior", parts);
    for (const auto& part : parts) {
      set_error_prior(o, part.first, part.second);
    }
  }
  if (given.contains("sig_sq_est")) {
    double value = 0;
    set("sig_sq_est", value);
    set_sig_sq_est(o, value);
  }
  if (given.contains("seed")) {
    set("seed", o.seed);
    o.has_seed = true;
  }
}

bart::FitOptions options(const py::dict& given, bool classification) {
  bart::FitOptions o;
  o.classification = classification;
  set_options(o, given);
  return o;
}

// Python's answer to Ctrl+C: the signal sets a flag, which PyErr_CheckSignals turns into KeyboardInterrupt (on the main thread only). The exception
// stays set while the engine winds down, and is thrown when the call is over.
class StopOnCtrlC {
 public:
  StopOnCtrlC() {
    if (depth++ == 0) {
      bart::set_interrupt_check([] {
        const py::gil_scoped_acquire lock;
        return PyErr_CheckSignals() == 0;
      });
    }
  }
  ~StopOnCtrlC() {
    if (--depth == 0) {
      bart::set_interrupt_check(nullptr);
    }
  }
  StopOnCtrlC(const StopOnCtrlC&) = delete;
  StopOnCtrlC& operator=(const StopOnCtrlC&) = delete;

 private:
  static inline thread_local int depth = 0;  // a progress function may use a model itself
};

// Runs f without Python's lock
template <class F>
auto run(F f) -> decltype(f()) {
  const StopOnCtrlC stop;
  try {
    const py::gil_scoped_release release;
    return f();
  } catch (const bart::Interrupted&) {
    if (PyErr_Occurred() != nullptr) {
      throw py::error_already_set();
    }
    throw;
  }
}

// A function of the user, which stops the work by returning False (None, as of a function without return, goes on). What it raises ends the
// work in the same way and is raised again by run().
bart::ShareDone with_lock(const py::object& progress) {
  if (progress.is_none()) {
    return nullptr;
  }
  return [&progress](double share) {
    const py::gil_scoped_acquire lock;
    try {
      return !progress(share).is(py::bool_(false));
    } catch (py::error_already_set& e) {
      e.restore();
      return false;
    }
  };
}

void check_length(const Numbers& y, int num_rows) {
  if (y.ndim() != 1 || y.shape(0) != num_rows) {
    throw std::invalid_argument("y must have an element per row of the data");
  }
}

Matrix matrix(std::size_t rows, std::size_t columns) { return Matrix(std::vector<py::ssize_t>{static_cast<py::ssize_t>(rows), static_cast<py::ssize_t>(columns)}); }

// The options of a model of the wrappers: those of a fit and those of bart_wrapper_options; what is not given keeps the engine's default
template <class O>
O wrapper_options(const py::dict& given, const py::dict& wrapper) {
  O o;
  static_cast<bart::FitOptions&>(o) = options(given, false);
  const auto set = [&](const char* name, auto& to) {
    if (!wrapper.contains(name)) {
      return;
    }
    try {
      to = py::cast<std::decay_t<decltype(to)>>(wrapper[name]);
    } catch (const py::cast_error&) {
      throw py::type_error(std::string(name) + " has a value of the wrong type or beyond its range");
    }
  };
  set("added_weights", o.added_weights);
  set("conf_level", o.conf_level);
  if constexpr (std::is_same_v<O, bart::CausalFitOptions>) {
    set("binary", o.binary);
    int propensity = static_cast<int>(o.propensity);
    set("propensity", propensity);
    o.propensity = static_cast<bart::Propensity>(propensity);
    set("propensity_scores", o.propensity_scores);
    set("overlap_chisq", o.overlap_chisq);
    set("overlap_cut", o.overlap_cut);
    set("exclude_flagged", o.exclude_flagged);
    set("event_level", o.event_level);
    set("sparse_covariates_only", o.sparse_covariates_only);
  }
  if constexpr (std::is_same_v<O, bart::EventFitOptions>) {
    set("num_time_points", o.num_time_points);
  }
  if constexpr (std::is_same_v<O, bart::HurdleFitOptions>) {
    set("log_transform", o.log_transform);
  }
  if constexpr (std::is_same_v<O, bart::CountFitOptions>) {
    set("negative_binomial", o.negative_binomial);
    set("exposure", o.exposure);
    set("prior_sd", o.prior_sd);
    std::pair<double, double> prior(o.dispersion_prior_a, o.dispersion_prior_b);
    set("dispersion_prior", prior);
    o.dispersion_prior_a = prior.first;
    o.dispersion_prior_b = prior.second;
  }
  return o;
}

py::dict default_wrapper_options() {
  const bart::CausalFitOptions c;
  const bart::EventFitOptions e;
  const bart::HurdleFitOptions h;
  py::dict out;
  out["conf_level"] = c.conf_level;
  out["added_weights"] = py::none();
  out["binary"] = c.binary;
  out["propensity"] = static_cast<int>(c.propensity);
  out["propensity_scores"] = py::none();
  out["overlap_chisq"] = c.overlap_chisq;
  out["overlap_cut"] = c.overlap_cut;
  out["exclude_flagged"] = c.exclude_flagged;
  out["event_level"] = c.event_level;
  out["sparse_covariates_only"] = c.sparse_covariates_only;
  out["num_time_points"] = e.num_time_points;
  out["log_transform"] = h.log_transform;
  const bart::CountFitOptions n;
  out["negative_binomial"] = n.negative_binomial;
  out["exposure"] = py::none();
  out["prior_sd"] = n.prior_sd;
  out["dispersion_prior"] = py::make_tuple(n.dispersion_prior_a, n.dispersion_prior_b);
  return out;
}

// Results as a list of (name, array): an array has the dimensions of the result, column-major. Texts, of the checks of models only, are a list of str
py::list results(const bart::Results& r) {
  py::list out;
  for (const bart::NamedArray& a : r) {
    if (!a.texts.empty()) {
      out.append(py::make_tuple(a.name, a.texts));
      continue;
    }
    std::vector<py::ssize_t> shape(a.dim.begin(), a.dim.end());
    py::array_t<double, py::array::f_style> values(shape);
    std::copy(a.values.begin(), a.values.end(), values.mutable_data());
    out.append(py::make_tuple(a.name, values));
  }
  return out;
}

// Histories of recurrent events, which the engine reads while the arrays live
struct Histories {
  py::array_t<std::int32_t, py::array::c_style | py::array::forcecast> offsets;
  py::array_t<double, py::array::c_style | py::array::forcecast> times, end_time;
  bart::EventHistories view;

  Histories(const py::object& offsets_, const py::object& times_, const py::object& end_time_, int num_rows)
      : offsets(py::cast<decltype(offsets)>(offsets_)), times(py::cast<decltype(times)>(times_)), end_time(py::cast<decltype(end_time)>(end_time_)) {
    if (offsets.ndim() != 1 || offsets.shape(0) != num_rows + 1 || end_time.ndim() != 1 || end_time.shape(0) != num_rows || times.ndim() != 1) {
      throw std::invalid_argument("the histories must have one subject per row of the data");
    }
    const std::int32_t* o = offsets.data();
    if (o[num_rows] != times.shape(0)) {
      throw std::invalid_argument("the offsets of the histories do not match their event times");
    }
    view.offsets = o;
    view.event_times = times.data();
    view.end_time = end_time.data();
  }
};

// The results that Python has as (name, array) pairs, for the engine
bart::Results results_of(const py::list& given) {
  bart::Results r;
  for (const py::handle item : given) {
    const auto entry = py::cast<py::tuple>(item);
    bart::NamedArray a;
    a.name = py::cast<std::string>(entry[0]);
    if (py::isinstance<py::list>(entry[1])) {
      a.texts = py::cast<std::vector<std::string>>(entry[1]);
      a.dim = {static_cast<int>(a.texts.size())};
      r.push_back(std::move(a));
      continue;
    }
    const auto values = py::cast<py::array_t<double, py::array::f_style | py::array::forcecast>>(entry[1]);
    a.values.assign(values.data(), values.data() + values.size());
    for (py::ssize_t d = 0; d < values.ndim(); d++) {
      a.dim.push_back(static_cast<int>(values.shape(d)));
    }
    r.push_back(std::move(a));
  }
  return r;
}

// the responses of the rows of new data
template <class Array>
auto response_of(const Array& y, int num_rows) {
  if (y.size() != num_rows) {
    throw py::value_error("new_y needs one value for every row of new_data");
  }
  return y.data();
}

bart::ConvergenceOptions convergence_options(int num_rows, const std::vector<int>& rows, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                                             double geweke_z_threshold) {
  bart::ConvergenceOptions o;
  o.num_rows = num_rows;
  o.rows = rows;
  o.rhat_threshold = rhat_threshold;
  o.geweke_frac1 = geweke_frac1;
  o.geweke_frac2 = geweke_frac2;
  o.geweke_z_threshold = geweke_z_threshold;
  return o;
}

bart::Grid grid_of(const py::dict& grid, int num_points) {
  bart::Grid g;
  g.num_points = num_points;
  const auto set = [&](const char* name, auto& to) {
    if (grid.contains(name)) {
      to = py::cast<std::decay_t<decltype(to)>>(grid[name]);
    }
  };
  set("k", g.k);
  set("q", g.q);
  set("nu", g.nu);
  set("alpha", g.alpha);
  set("num_trees", g.num_trees);
  return g;
}

bart::CvLoss loss_of(int code) {
  if (code < 0 || code > static_cast<int>(bart::CvLoss::log_density)) {
    throw std::invalid_argument("there is no such loss");
  }
  return static_cast<bart::CvLoss>(code);
}

// The arguments of R's bartMachineCV() besides those of the model; what is not given keeps the engine's default
bart::CvOptions cv_options(const py::dict& given) {
  bart::CvOptions o;
  const auto set = [&](const char* name, auto& to) {
    if (!given.contains(name)) {
      return;
    }
    try {
      to = py::cast<std::decay_t<decltype(to)>>(given[name]);
    } catch (const py::cast_error&) {
      throw py::type_error(std::string(name) + " has a value of the wrong type or beyond its range");
    }
  };
  set("num_trees_cvs", o.num_trees_cvs);
  set("k_cvs", o.k_cvs);
  set("nu_cvs", o.nu_cvs);
  set("q_cvs", o.q_cvs);
  set("alpha_cvs", o.alpha_cvs);
  set("num_cuts_cvs", o.num_cuts_cvs);
  set("sample_k_cvs", o.sample_k_cvs);
  set("sparse_cvs", o.sparse_cvs);
  set("heteroskedastic_cvs", o.heteroskedastic_cvs);
  set("folds", o.folds);
  set("num_folds", o.num_folds);
  int search = static_cast<int>(o.search), loss = static_cast<int>(o.loss);
  set("search", search);
  set("loss", loss);
  if (search < 0 || search > 3) {
    throw std::invalid_argument("there is no such search");
  }
  o.search = static_cast<bart::CvSearch>(search);
  o.loss = loss_of(loss);
  set("search_budget", o.search_budget);
  set("prob_rule", o.prob_rule);
  set("cv_chain_share", o.cv_chain_share);
  set("share_models", o.share_models);
  return o;
}

// The draws of the sparse prior, which only the program that built the model has
const std::vector<double>& of_sparse_prior(const std::vector<double>& values) {
  if (values.empty()) {
    throw std::invalid_argument("the model has no split probabilities: it was built with sparse=False, or loaded from a file, which does not keep them");
  }
  return values;
}

py::bytes as_bytes(const std::vector<unsigned char>& bytes) { return py::bytes(reinterpret_cast<const char*>(bytes.data()), bytes.size()); }

bart::MulticlassFitOptions multiclass_options(const py::dict& given, const py::dict& multiclass) {
  bart::MulticlassFitOptions o;
  static_cast<bart::FitOptions&>(o) = options(given, false);
  const auto set = [&](const char* name, auto& to) {
    if (!multiclass.contains(name)) {
      return;
    }
    try {
      to = py::cast<std::decay_t<decltype(to)>>(multiclass[name]);
    } catch (const py::cast_error&) {
      throw py::type_error(std::string(name) + " has a value of the wrong type or beyond its range");
    }
  };
  int method = static_cast<int>(o.method);
  set("method", method);
  o.method = static_cast<bart::MulticlassType>(method);
  set("class_order", o.class_order);
  set("reference_class", o.reference_class);
  set("gamma_variance", o.gamma_variance);
  set("phi_df", o.phi_df);
  set("phi_scale", o.phi_scale);
  set("num_mc", o.num_mc);
  return o;
}

py::tuple selected(const bart::SelectedVariables& s) {
  return py::make_tuple(s.features, py::array_t<double>(s.inclusion.size(), s.inclusion.data()), s.chosen[0], s.chosen[1], s.chosen[2],
                        py::array_t<double>(s.local_cutoff.size(), s.local_cutoff.data()), s.global_max_cutoff,
                        py::array_t<double>(s.global_se_cutoff.size(), s.global_se_cutoff.data()));
}

bart::ExtendedFitOptions extended_options(const py::dict& given, const py::dict& extended, bool classification) {
  bart::ExtendedFitOptions o;
  o.classification = classification;
  set_options(o, given);
  const auto set = [&](const char* name, auto& to) {
    if (!extended.contains(name)) {
      return;
    }
    try {
      to = py::cast<std::decay_t<decltype(to)>>(extended[name]);
    } catch (const py::cast_error&) {
      throw py::type_error(std::string(name) + " has a value of the wrong type or beyond its range");
    }
  };
  set("linear_covariates", o.linear_covariates);
  set("random_intercepts", o.random_intercepts);
  set("y_upper", o.y_upper);
  set("heteroskedastic", o.heteroskedastic);
  set("num_variance_trees", o.num_variance_trees);
  set("variance_prior_sd", o.variance_prior_sd);
  set("ordinal_link", o.ordinal_link);
  set("labels", o.labels);
  set("prob_rule", o.prob_rule);
  return o;
}

bart::BcfFitOptions bcf_options(const py::dict& given, const py::dict& bcf) {
  bart::BcfFitOptions o;
  set_options(o, given);
  const auto set = [&](const char* name, auto& to) {
    if (!bcf.contains(name)) {
      return;
    }
    try {
      to = py::cast<std::decay_t<decltype(to)>>(bcf[name]);
    } catch (const py::cast_error&) {
      throw py::type_error(std::string(name) + " has a value of the wrong type or beyond its range");
    }
  };
  set("num_effect_trees", o.num_effect_trees);
  set("effect_alpha", o.effect_alpha);
  set("effect_beta", o.effect_beta);
  set("effect_k", o.effect_k);
  set("propensity_scores", o.propensity_scores);
  set("overlap_chisq", o.overlap_chisq);
  set("overlap_cut", o.overlap_cut);
  set("exclude_flagged", o.exclude_flagged);
  set("conf_level", o.conf_level);
  set("impute", o.impute);
  return o;
}

py::list columns_of(const std::vector<bart::TrainingColumn>& columns) {
  py::list out;
  for (const bart::TrainingColumn& c : columns) {
    out.append(py::make_tuple(c.name, c.is_factor ? py::object(py::cast(c.levels)) : py::object(py::none())));
  }
  return out;
}

py::dict default_multiclass_options() {
  const bart::MulticlassFitOptions o;
  py::dict out;
  out["method"] = static_cast<int>(o.method);
  out["class_order"] = py::none();
  out["reference_class"] = o.reference_class;
  out["gamma_variance"] = o.gamma_variance;
  out["phi_df"] = o.phi_df;
  out["phi_scale"] = o.phi_scale;
  out["num_mc"] = o.num_mc;
  return out;
}

std::vector<bart::AssumptionTest> tests_of(const std::vector<int>& codes) {
  std::vector<bart::AssumptionTest> out;
  for (const int code : codes) {
    out.push_back(static_cast<bart::AssumptionTest>(code));
  }
  return out;
}

// A model of any kind, for the checks of models
bart::AnyModel any_model(const py::object& model) {
  if (py::isinstance<bart::BartModel>(model)) return py::cast<const bart::BartModel&>(model);
  if (py::isinstance<bart::ExtendedModel>(model)) return py::cast<const bart::ExtendedModel&>(model);
  if (py::isinstance<bart::Multiclass>(model)) return py::cast<const bart::Multiclass&>(model);
  if (py::isinstance<bart::WrapperModel>(model)) return py::cast<const bart::WrapperModel&>(model);
  return py::cast<const bart::BcfModel&>(model);
}

// A table with its number of rows, or None
std::optional<Data> optional_data(const py::object& table) {
  if (table.is_none()) {
    return std::nullopt;
  }
  const auto pair = py::cast<py::tuple>(table);
  return std::make_optional<Data>(py::cast<py::list>(pair[0]), py::cast<int>(pair[1]));
}

// The checks of models by the names of R's functions
bart::Results check_model(const std::string& check, const bart::AnyModel& model, const bart::Table* training, const bart::CheckOptions& o, int num_threads,
                          const bart::ShareDone& progress) {
  if (check == "check_calibration") return bart::check_calibration(model, training, o, num_threads, progress);
  if (check == "log_predictive_density") return bart::log_predictive_density(model, training, o, num_threads, progress);
  if (check == "check_posterior_predictive") return bart::check_posterior_predictive(model, training, o, num_threads, progress);
  if (check == "check_survival_predictions") return bart::check_survival_predictions(model, training, o, num_threads, progress);
  if (check == "check_causal_assumptions") return bart::check_causal_assumptions(model, training, o, num_threads, progress);
  if (check == "check_systematic_error_regions") return bart::check_systematic_error_regions(model, training, o, num_threads, progress);
  if (check == "check_extrapolation") return bart::check_extrapolation(model, training, o, num_threads);
  throw std::invalid_argument("there is no check " + check);
}

// What the user gave of the arguments of the checks but the tables; the rest keeps the engine's defaults
bart::CheckOptions check_options(const py::dict& given) {
  bart::CheckOptions o;
  std::size_t known = 0;
  const auto set = [&](const char* name, auto& to) {
    if (given.contains(name)) {
      to = py::cast<std::decay_t<decltype(to)>>(given[name]);
      known++;
    }
  };
  set("new_y", o.new_y);
  set("new_exposure", o.new_exposure);
  set("new_y_upper", o.new_y_upper);
  set("new_time", o.new_time);
  set("new_event", o.new_event);
  set("k_folds", o.k_folds);
  set("folds_vec", o.folds_vec);
  set("conf_level", o.conf_level);
  set("seed", o.seed);
  o.has_seed = given.contains("seed");
  set("num_bins", o.num_bins);
  set("statistics", o.statistics);
  set("statistic_names", o.statistic_names);
  set("out_of_fold", o.out_of_fold);
  set("num_draws", o.num_draws);
  set("times", o.times);
  set("num_groups", o.num_groups);
  set("log_scale", o.log_scale);
  set("estimand", o.estimand);
  set("model_propensity", o.model_propensity);
  set("propensity", o.propensity);
  set("max_depth", o.max_depth);
  set("min_size", o.min_size);
  set("num_sign_flips", o.num_sign_flips);
  set("coverage_level", o.coverage_level);
  if (known != given.size()) {
    throw std::invalid_argument("an unknown argument of a check of a model");
  }
  return o;
}

py::array_t<double, py::array::f_style> f_array(std::vector<py::ssize_t> shape) { return py::array_t<double, py::array::f_style>(shape); }

}  // namespace

PYBIND11_MODULE(_core, m) {
  m.attr("engine_version") = BART_VERSION;
  py::register_exception<bart::Interrupted>(m, "Interrupted", PyExc_RuntimeError);
  m.def("default_options", &default_options);

  py::class_<bart::BartModel>(m, "BartModel")
      .def_static("fit",
                  [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, int num_threads, const py::object& progress) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::FitOptions o = options(given, classification);
                    const double* response = y.data();
                    const bart::ShareDone report = with_lock(progress);
                    return run([&] { return bart::BartModel::fit(data.table, response, o, num_threads, report); });
                  })
      // num_models more models with the same options (R's bartMachineArr: the fit and these), bit for bit
      .def_static("replicates",
                  [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, int num_models, int num_threads,
                     const py::object& progress) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::FitOptions o = options(given, classification);
                    const double* response = y.data();
                    const bart::ShareDone report = with_lock(progress);
                    return run([&] { return bart::BartModel::replicates(data.table, response, o, num_models, num_threads, report); });
                  })
      .def("serialize",
           [](const bart::BartModel& model, int version) {
             const std::vector<unsigned char> bytes = model.serialize(version);
             return py::bytes(reinterpret_cast<const char*>(bytes.data()), bytes.size());
           },
           py::arg("version") = 0)
      // of the two classes, that of the class whose probability is predicted first; empty if there are none
      .def_property_readonly("labels", [](const bart::BartModel& model) { return model.labels(); })
      .def("set_labels", &bart::BartModel::set_labels)
      .def_static("deserialize",
                  [](const py::bytes& given) {
                    const std::string_view bytes = given;
                    return bart::BartModel::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
                  })
      // R's summary() text (summary.bartMachine), for this engine's version; labels: none or the names of the levels coded 1 and 0
      .def("summary",
           [](const bart::BartModel& model, const std::vector<std::string>& labels, double prob_rule) {
             return model.summary(BART_VERSION, labels, prob_rule);
           })
      // the numbers of the list that R's summary() returns
      .def("summary_values", [](const bart::BartModel& model, double prob_rule) { return results(model.summary_values(prob_rule)); })
      // the held-out errors of summary() with new_data and new_y
      .def("held_out_errors",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, const Numbers& y, double prob_rule, int num_threads) {
             const Data data(columns, num_rows);
             const double* response = response_of(y, num_rows);
             return results(run([&] { return model.held_out_errors(data.table, response, prob_rule, num_threads); }));
           })
      // R's check_assumption_homoskedasticity(), check_assumption_independence() and check_assumption_error_normality()
      .def("check_homoskedasticity",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, const std::vector<int>& tests, int num_folds, int num_permutations, int num_trees,
              const std::optional<std::int32_t>& seed, int num_threads, const py::object& progress) {
             const Data data(columns, num_rows);
             bart::HomoskedasticityOptions o;
             o.tests = tests_of(tests);
             o.num_folds = num_folds;
             o.num_permutations = num_permutations;
             o.num_trees = num_trees;
             o.has_seed = seed.has_value();
             o.seed = seed.value_or(0);
             const bart::ShareDone report = with_lock(progress);
             return results(run([&] { return model.check_homoskedasticity(data.table, o, num_threads, report); }));
           })
      .def("check_independence",
           [](const bart::BartModel& model, const std::vector<double>& order, const std::vector<std::int32_t>& group, const std::vector<double>& coordinates,
              int num_coordinates, const std::vector<int>& tests, int max_lag, int k_neighbors, int num_permutations, int bart_permutations, int num_trees,
              const std::optional<std::int32_t>& seed, int num_threads, const py::object& progress) {
             bart::IndependenceOptions o;
             o.order = order;
             o.group = group;
             o.coordinates = coordinates;
             o.num_coordinates = num_coordinates;
             o.tests = tests_of(tests);
             o.max_lag = max_lag;
             o.k_neighbors = k_neighbors;
             o.num_permutations = num_permutations;
             o.bart_permutations = bart_permutations;
             o.num_trees = num_trees;
             o.has_seed = seed.has_value();
             o.seed = seed.value_or(0);
             const bart::ShareDone report = with_lock(progress);
             return results(run([&] { return model.check_independence(o, num_threads, report); }));
           })
      .def("check_error_normality", [](const bart::BartModel& model) { return results(run([&] { return model.check_error_normality(); })); })
      .def_property_readonly("num_rows", &bart::BartModel::num_rows)
      .def_property_readonly("classification", &bart::BartModel::classification)
      .def_property_readonly("num_samples", &bart::BartModel::num_samples)
      .def_property_readonly("num_trees", &bart::BartModel::num_trees)
      .def_property_readonly("features", &bart::BartModel::features)
      .def_property_readonly("columns",
                             [](const bart::BartModel& model) {
                               py::list out;
                               for (const bart::TrainingColumn& c : model.columns()) {
                                 out.append(py::make_tuple(c.name, c.is_factor ? py::object(py::cast(c.levels)) : py::object(py::none())));
                               }
                               return out;
                             })
      .def_property_readonly("sigsqs", [](const bart::BartModel& model) { return py::array_t<double>(model.sigsqs().size(), model.sigsqs().data()); })
      .def("predict",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, int num_threads, const std::string& summarize_posterior_via) {
             const Data data(columns, num_rows);
             const bart::SummarizePosteriorVia via = bart::summarize_posterior_via_of(summarize_posterior_via);
             Numbers out(num_rows);
             double* to = out.mutable_data();
             run([&] { model.predict(data.table, num_threads, to, via); });
             return out;
           })
      .def("posterior",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, int num_threads) {
             const Data data(columns, num_rows);
             Matrix out = matrix(num_rows, model.num_samples());
             double* to = out.mutable_data();
             run([&] { model.posterior(data.table, num_threads, to); });
             return out;
           })
      .def("credible_intervals",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, double conf_level, int num_threads) {
             const Data data(columns, num_rows);
             Matrix out = matrix(num_rows, 2);
             double* to = out.mutable_data();
             run([&] { model.credible_intervals(data.table, conf_level, num_threads, to); });
             return out;
           })
      .def("prediction_intervals",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, double conf_level, int num_draws_per_row, int num_threads) {
             const Data data(columns, num_rows);
             Matrix out = matrix(num_rows, 2);
             double* to = out.mutable_data();
             run([&] { model.prediction_intervals(data.table, conf_level, num_draws_per_row, num_threads, to); });
             return out;
           })
      .def("partial_dependence",
           [](const bart::BartModel& model, const py::list& columns, int num_rows, int feature, const std::vector<double>& values, int num_threads) {
             const Data data(columns, num_rows);
             Matrix out = matrix(values.size(), model.num_samples());
             double* to = out.mutable_data();
             run([&] { model.partial_dependence(data.table, feature, values, num_threads, to); });
             return out;
           })
      // the splits on each feature by sample or, with count_trees, the trees that split on it; and their shares over all samples
      .def("inclusion_counts",
           [](const bart::BartModel& model, bool count_trees) {
             py::array_t<int, py::array::f_style> out(std::vector<py::ssize_t>{model.num_samples(), static_cast<py::ssize_t>(model.features().size())});
             model.inclusion_counts(count_trees, out.mutable_data());
             return out;
           })
      .def("inclusion_shares", &bart::BartModel::inclusion_shares)
      .def("split_probabilities",
           [](const bart::BartModel& model) {
             const std::vector<double>& p = of_sparse_prior(model.split_probabilities());
             return py::array_t<double>(p.size(), p.data());
           })
      .def("split_concentrations",
           [](const bart::BartModel& model) {
             const std::vector<double>& c = of_sparse_prior(model.split_concentrations());
             Matrix out = matrix(model.num_iterations() + 1, model.num_chains());
             std::copy(c.begin(), c.end(), out.mutable_data());
             return out;
           })
      // R's warning about features of new data that the training data did not have; "": none
      .def("new_data_warning",
           [](const bart::BartModel& model, const py::list& columns, int num_rows) { return model.new_data_warning(Data(columns, num_rows).table); })
      .def("interaction_counts",
           [](const bart::BartModel& model) {
             const auto p = static_cast<py::ssize_t>(model.features().size());
             py::array_t<int, py::array::f_style> out(std::vector<py::ssize_t>{p, p});
             model.interaction_counts(out.mutable_data());
             return out;
           })
      .def("tree_shapes",
           [](const bart::BartModel& model) {
             const std::vector<py::ssize_t> shape{model.num_samples(), model.num_trees()};
             py::array_t<int, py::array::f_style> depths(shape), num_nodes(shape);
             model.tree_shapes(depths.mutable_data(), num_nodes.mutable_data());
             return py::make_tuple(depths, num_nodes);
           })
      .def_property_readonly("num_iterations", &bart::BartModel::num_iterations)
      .def_property_readonly("num_chains", &bart::BartModel::num_chains)
      .def_property_readonly("num_burn_in", &bart::BartModel::num_burn_in)
      .def_property_readonly("thin", &bart::BartModel::thin)
      .def("sigsq_record",
           [](const bart::BartModel& model) {
             Matrix out = matrix(model.num_iterations() == 0 || model.classification() ? 0 : model.num_iterations() + 1, model.num_chains());
             if (out.size() > 0) {
               model.sigsq_record(out.mutable_data());
             }
             return out;
           })
      .def("acceptance_record",
           [](const bart::BartModel& model) {
             Matrix out = matrix(model.num_iterations() == 0 ? 0 : model.num_iterations() + 1, model.num_chains());
             if (out.size() > 0) {
               model.acceptance_record(out.mutable_data());
             }
             return out;
           })
      .def("convergence", [](const bart::BartModel& model) {
        const bart::Convergence c = model.convergence();
        return py::make_tuple(c.rhat, c.ess_bulk, c.ess_tail);
      })
      // R's bart_machine_convergence_diagnostics(): the training data (columns, or None when no rows are checked), num_rows or rows (1-based)
      .def("convergence_diagnostics",
           [](const bart::BartModel& model, const py::object& columns, int table_rows, int num_rows, const std::vector<int>& rows, double rhat_threshold,
              double geweke_frac1, double geweke_frac2, double geweke_z_threshold, int num_threads) {
             std::optional<Data> data;
             if (!columns.is_none()) {
               data.emplace(py::cast<py::list>(columns), table_rows);
             }
             const bart::ConvergenceOptions o = convergence_options(num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
             const bart::Table* training = data ? &data->table : nullptr;
             return results(run([&] { return model.convergence_diagnostics(training, o, num_threads); }));
           })
      // the leaf of every row in every tree: num_rows x num_samples x num_trees
      .def("leaves",
           [](const bart::BartModel& model, const py::list& columns, int num_rows) {
             const Data data(columns, num_rows);
             py::array_t<std::int32_t, py::array::f_style> out(std::vector<py::ssize_t>{num_rows, model.num_samples(), model.num_trees()});
             std::int32_t* to = out.mutable_data();
             run([&] { model.leaves(data.table, to); });
             return out;
           })
      // R's node_prediction_training_data_indices(): new rows x num_samples x num_trees x training rows (new_columns None: the training data)
      .def("same_leaf",
           [](const bart::BartModel& model, const py::list& training, int training_rows, const py::object& new_columns, int new_rows) {
             const Data train(training, training_rows);
             std::optional<Data> other;
             if (!new_columns.is_none()) {
               other.emplace(py::cast<py::list>(new_columns), new_rows);
             }
             const py::ssize_t n = other ? new_rows : training_rows;
             py::array_t<std::uint8_t, py::array::f_style> out(std::vector<py::ssize_t>{n, model.num_samples(), model.num_trees(), training_rows});
             std::uint8_t* to = out.mutable_data();
             const bart::Table* given = other ? &other->table : nullptr;
             run([&] { model.same_leaf(train.table, given, to); });
             return out;
           })
      // R's get_projection_weights(): new rows x training rows; with the training response, those of regression_kludge = TRUE
      .def("projection_weights",
           [](const bart::BartModel& model, const py::list& training, int training_rows, const py::object& new_columns, int new_rows, int num_threads,
              const std::optional<Numbers>& y) {
             const Data train(training, training_rows);
             std::optional<Data> other;
             if (!new_columns.is_none()) {
               other.emplace(py::cast<py::list>(new_columns), new_rows);
             }
             Matrix out = matrix(other ? new_rows : training_rows, training_rows);
             double* to = out.mutable_data();
             const bart::Table* given = other ? &other->table : nullptr;
             if (y) {
               check_length(*y, training_rows);
             }
             const double* response = y ? y->data() : nullptr;
             run([&] {
               if (response == nullptr) {
                 model.projection_weights(train.table, given, num_threads, to);
               } else {
                 model.scaled_projection_weights(train.table, response, given, num_threads, to);
               }
             });
             return out;
           })
      // R's extract_raw_node_data() of a sample (0-based): the columns of bart::NodeTable, by name
      .def("node_table", [](const bart::BartModel& model, const py::object& training, int training_rows, int sample) {
        std::optional<Data> train;
        if (!training.is_none()) {
          train.emplace(py::cast<py::list>(training), training_rows);
        }
        const bart::NodeTable t = run([&] { return model.node_table(train ? &train->table : nullptr, sample); });
        py::dict out;
        const auto put = [&](const char* name, const std::vector<double>& v) { out[name] = py::array_t<double>(v.size(), v.data()); };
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
      });

  // the text of a summary with the results of held_out_errors
  m.def("summary_with_held_out", [](const std::string& summary, const py::list& held_out) { return bart::summary_with_held_out(summary, results_of(held_out)); });
  // R's print() of convergence diagnostics, of the results of convergence_diagnostics
  m.def("convergence_text", [](const py::list& given, int max_rows_shown) { return bart::BartModel::convergence_text(results_of(given), max_rows_shown); });
  // the residuals of the least-squares regression of y on the model matrix of the data (R's linearity_test), NaN where a value is missing
  m.def("ols_residuals", [](const py::list& columns, const Numbers& y) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const std::vector<double> r = run([&] { return bart::ols_residuals_of(data.table, y.data()); });
    return py::array_t<double>(r.size(), r.data());
  });
  // R's dummify_data(): the model matrix (num_rows x features) and the names of its columns
  m.def("model_matrix", [](const py::list& columns, int num_rows, bool classification, const py::dict& given) {
    const Data data(columns, num_rows);
    const bart::FitOptions o = options(given, classification);
    const std::vector<std::string> features = bart::features_of(data.table, o);
    const std::vector<double> values = bart::model_matrix_of(data.table, o);
    Matrix out = matrix(num_rows, features.size());
    std::copy(values.begin(), values.end(), out.mutable_data());
    return py::make_tuple(out, features);
  });
  m.def("permutation_stop_after", &bart::permutation_stop_after);

  // ---- R's messages and warnings, and cross-validation as in R

  // R's names of the tests of the assumptions, by their numbers in the results, with the structure that each needs
  m.def("assumption_tests", [] {
    std::vector<std::pair<std::string, std::string>> out;
    for (int code = 0; code <= static_cast<int>(bart::AssumptionTest::t_test_mean_zero); code++) {
      const auto test = static_cast<bart::AssumptionTest>(code);
      out.emplace_back(bart::assumption_test_name(test), bart::assumption_test_structure(test));
    }
    return out;
  });
  // mean, sd, lower and upper of each row of draws (rows x draws): rows x 4
  m.def("summarize_draws", [](const py::array_t<double, py::array::f_style | py::array::forcecast>& draws, double conf_level) {
    if (draws.ndim() != 2) throw std::invalid_argument("draws must be a matrix");
    const std::vector<double> out = bart::summarize_draws(draws.data(), static_cast<int>(draws.shape(0)), static_cast<int>(draws.shape(1)), conf_level);
    Matrix of_rows = matrix(draws.shape(0), 4);
    std::copy(out.begin(), out.end(), of_rows.mutable_data());
    return of_rows;
  });
  m.def("build_info", &bart::build_info);
  m.def("set_gpu", &bart::set_gpu);
  m.def("gpu_status", &bart::gpu_status);
  m.def("gpu_devices", &bart::gpu_devices_text);
  m.def("fit_messages", [](const py::list& columns, int num_rows, bool classification, const py::dict& given, const std::string& target_level,
                           bool integer_response) {
    const Data data(columns, num_rows);
    return bart::fit_messages(data.table, options(given, classification), target_level, integer_response);
  });
  m.def("permutations_warning", &bart::permutations_warning);
  m.def("unreliable_means_warning", [](int num_unreliable, int num_rows) { return bart::unreliable_means_warning(num_unreliable, num_rows); });

  // R's k_fold_cv() at every point of a grid
  m.def("k_fold_cv", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const py::dict& grid, int num_points,
                        const std::vector<int>& fold, int num_folds, int loss, double prob_rule, int num_threads, const py::object& progress,
                        const std::string& summarize_posterior_via) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const bart::Grid g = grid_of(grid, num_points);
    const double* response = y.data();
    const bart::CvLoss by = loss_of(loss);
    const bart::ShareDone report = with_lock(progress);
    const bart::SummarizePosteriorVia via = bart::summarize_posterior_via_of(summarize_posterior_via);
    return results(run([&] { return bart::k_fold_cv(data.table, response, o, g, fold, num_folds, by, prob_rule, num_threads, report, via); }));
  });

  // R's bartMachineCV(): the model, its statistics, and the messages of the choice and of the fit (R's verbose = TRUE)
  m.def("fit_cv", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const py::dict& cv_given, int num_threads,
                     const py::object& progress, const std::string& target_level, bool integer_response) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const bart::CvOptions cv = cv_options(cv_given);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    bart::CvModel r = run([&] { return bart::fit_cv(data.table, response, o, cv, num_threads, report); });
    const std::string said = bart::cv_win_message(o, cv, r.stats) + bart::fit_messages(data.table, r.options, target_level, integer_response);
    return py::make_tuple(std::move(r.model), results(r.stats), said);
  });
  // The same for models of log(y)
  m.def("fit_extended_cv", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const py::dict& cv_given, int num_threads,
                              const py::object& progress) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const bart::CvOptions cv = cv_options(cv_given);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    bart::ExtendedCvModel r = run([&] { return bart::fit_extended_cv(data.table, response, o, cv, num_threads, report); });
    const std::string said = bart::cv_win_message(o, cv, r.stats) + bart::fit_messages(data.table, r.options, "1", false);
    return py::make_tuple(std::move(r.model), results(r.stats), said);
  });
  // The same for a regression whose models may be heteroskedastic: the model is the first or the second of the tuple, the other one is None
  m.def("fit_regression_cv", [](const py::list& columns, const Numbers& y, const py::dict& given, const py::dict& extended, const py::dict& cv_given, int num_threads,
                                const py::object& progress, bool integer_response) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const bart::CvOptions cv = cv_options(cv_given);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    bart::RegressionCvModel r = run([&] { return bart::fit_regression_cv(data.table, response, o, cv, num_threads, report); });
    const std::string said = bart::cv_win_message(o, cv, r.stats) + bart::fit_messages(data.table, r.options, "1", integer_response && !o.log_response);
    return py::make_tuple(r.model ? py::cast(std::move(*r.model)) : py::object(py::none()), r.extended ? py::cast(std::move(*r.extended)) : py::object(py::none()),
                          results(r.stats), said);
  });
  // and k_fold_cv() of a regression that may be heteroskedastic
  m.def("regression_k_fold_cv", [](const py::list& columns, const Numbers& y, const py::dict& given, const py::dict& extended, const py::dict& grid, int num_points,
                                   const std::vector<int>& fold, int num_folds, int loss, int num_threads, const py::object& progress,
                                   const std::string& summarize_posterior_via) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const bart::Grid g = grid_of(grid, num_points);
    const double* response = y.data();
    const bart::CvLoss by = loss_of(loss);
    const bart::ShareDone report = with_lock(progress);
    const bart::SummarizePosteriorVia via = bart::summarize_posterior_via_of(summarize_posterior_via);
    return results(run([&] { return bart::regression_k_fold_cv(data.table, response, o, g, fold, num_folds, by, num_threads, report, via); }));
  });
  m.def("cv_try_messages", [](bool classification, const py::dict& given, const py::dict& cv_given) {
    return bart::cv_try_messages(options(given, classification), cv_options(cv_given));
  });

  // R's var_selection_by_permute_cv(), with the names of the features
  m.def("select_variables_cv", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const std::vector<int>& folds,
                                  int num_folds, int num_replicates, int num_permutations, int num_trees, double alpha, int num_trees_final,
                                  double prob_rule, int num_threads, const py::object& progress) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    bart::SelectionCvOptions s;
    s.folds = folds;
    s.num_folds = num_folds;
    s.num_replicates = num_replicates;
    s.num_permutations = num_permutations;
    s.num_trees = num_trees;
    s.alpha = alpha;
    s.num_trees_final = num_trees_final;
    s.prob_rule = prob_rule;
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::Results r = run([&] { return bart::select_variables_cv(data.table, response, o, s, num_threads, report); });
    return py::make_tuple(bart::features_of(data.table, o), results(r));
  });

  m.def("permutation_test", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const std::vector<int>& permuted,
                               int num_permutations, int num_threads, const py::object& progress, int stop_after) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::PermutationTest t = run([&] { return bart::permutation_test(data.table, response, o, permuted, num_permutations, num_threads, report, stop_after); });
    return py::make_tuple(t.fit, py::array_t<double>(t.permuted_fits.size(), t.permuted_fits.data()), t.p_value);
  });

  // R's linearity_test(): a model of the least-squares residuals, compared with models of their sign flips (regression; no value may be missing)
  m.def("linearity_test", [](const py::list& columns, const Numbers& y, const py::dict& given, int num_permutations, int num_threads,
                             const py::object& progress, int stop_after) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, false);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::PermutationTest t = run([&] { return bart::linearity_test(data.table, response, o, num_permutations, num_threads, report, stop_after); });
    return py::make_tuple(t.fit, py::array_t<double>(t.permuted_fits.size(), t.permuted_fits.data()), t.p_value);
  });

  m.def("select_variables", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, int num_replicates,
                               int num_permutations, int num_trees, double alpha, int num_threads, const py::object& progress) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    return selected(run([&] { return bart::select_variables(data.table, response, o, num_replicates, num_permutations, num_trees, alpha, num_threads, report); }));
  });

  // ---- What R's functions with plots compute from models of the data

  m.def("replicate_inclusion", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, int num_replicates, bool count_trees,
                                  int num_threads, const py::object& progress) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    const std::vector<double> shares = run([&] { return bart::replicate_inclusion(data.table, response, o, num_replicates, count_trees, num_threads, report); });
    Matrix out = matrix(num_replicates, shares.size() / num_replicates);
    std::copy(shares.begin(), shares.end(), out.mutable_data());
    return py::make_tuple(bart::features_of(data.table, o), out);
  });

  m.def("replicate_interactions", [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, int num_replicates, int num_threads,
                                     const py::object& progress) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, classification);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::Interactions counts = run([&] { return bart::replicate_interactions(data.table, response, o, num_replicates, num_threads, report); });
    const std::vector<std::string> features = bart::features_of(data.table, o);
    Matrix mean = matrix(features.size(), features.size()), sd = matrix(features.size(), features.size());
    std::copy(counts.mean.begin(), counts.mean.end(), mean.mutable_data());
    std::copy(counts.sd.begin(), counts.sd.end(), sd.mutable_data());
    return py::make_tuple(features, mean, sd);
  });

  m.def("rmse_by_num_trees", [](const py::list& columns, const Numbers& y, const py::dict& given, const std::vector<int>& tree_counts, int num_replicates,
                                bool in_sample, double holdout_share, int num_threads, const py::object& progress) {
    check_length(y, static_cast<int>(y.size()));
    const Data data(columns, static_cast<int>(y.size()));
    const bart::FitOptions o = options(given, false);
    const double* response = y.data();
    const bart::ShareDone report = with_lock(progress);
    const std::vector<double> rmses =
        run([&] { return bart::rmse_by_num_trees(data.table, response, o, tree_counts, num_replicates, in_sample, holdout_share, num_threads, report); });
    Matrix out = matrix(num_replicates, tree_counts.size());
    std::copy(rmses.begin(), rmses.end(), out.mutable_data());
    return out;
  });

  // ---- The models built on the existing fits (bart_wrapper_models.hpp)

  m.def("default_wrapper_options", &default_wrapper_options);
  m.def("kind_of", [](const py::bytes& given) {
    const std::string_view bytes = given;
    return bart::model_kind_of(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
  });
  m.def("kind_name", &bart::kind_name);
  py::class_<bart::WrapperModel>(m, "WrapperModel")
      .def_static("fit_causal",
                  [](const py::list& columns, int num_rows, const Numbers& treatment, const Numbers& y, const py::dict& given, const py::dict& wrapper,
                     int num_threads, const py::object& progress) {
                    check_length(treatment, num_rows);
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::CausalFitOptions>(given, wrapper);
                    const bart::ShareDone report = with_lock(progress);
                    const double *z = treatment.data(), *response = y.data();
                    return run([&] { return bart::WrapperModel::fit_causal(data.table, z, response, o, num_threads, report); });
                  })
      .def_static("fit_events",
                  [](const py::list& columns, int num_rows, const Numbers& time, const Codes& event, const py::dict& given, const py::dict& wrapper,
                     int num_threads, const py::object& progress) {
                    check_length(time, num_rows);
                    if (event.ndim() != 1 || event.shape(0) != num_rows) {
                      throw std::invalid_argument("event must have an element per row of the data");
                    }
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
                    const bart::ShareDone report = with_lock(progress);
                    const double* t = time.data();
                    const std::int32_t* e = event.data();
                    return run([&] { return bart::WrapperModel::fit_events(data.table, t, e, o, num_threads, report); });
                  })
      .def_static("fit_recurrent",
                  [](const py::list& columns, int num_rows, const py::object& offsets, const py::object& times, const py::object& end_time,
                     const py::dict& given, const py::dict& wrapper, int num_threads, const py::object& progress) {
                    const Data data(columns, num_rows);
                    const Histories h(offsets, times, end_time, num_rows);
                    const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
                    const bart::ShareDone report = with_lock(progress);
                    return run([&] { return bart::WrapperModel::fit_recurrent(data.table, h.view, o, num_threads, report); });
                  })
      .def_static("fit_hurdle",
                  [](const py::list& columns, int num_rows, const Numbers& y, const py::dict& given, const py::dict& wrapper, int num_threads,
                     const py::object& progress) {
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::HurdleFitOptions>(given, wrapper);
                    const bart::ShareDone report = with_lock(progress);
                    const double* response = y.data();
                    return run([&] { return bart::WrapperModel::fit_hurdle(data.table, response, o, num_threads, report); });
                  })
      .def_static("fit_count",
                  [](const py::list& columns, int num_rows, const Numbers& y, const py::dict& given, const py::dict& wrapper, int num_threads,
                     const py::object& progress) {
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::CountFitOptions>(given, wrapper);
                    const bart::ShareDone report = with_lock(progress);
                    const double* response = y.data();
                    return run([&] { return bart::WrapperModel::fit_count(data.table, response, o, num_threads, report); });
                  })
      .def("serialize", [](const bart::WrapperModel& model) { return as_bytes(model.serialize()); })
      .def_static("deserialize",
                  [](const py::bytes& given) {
                    const std::string_view bytes = given;
                    return bart::WrapperModel::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
                  })
      .def_property_readonly("kind", &bart::WrapperModel::kind)
      .def_property_readonly("columns",
                             [](const bart::WrapperModel& model) {
                               py::list out;
                               for (const bart::TrainingColumn& c : model.columns()) {
                                 out.append(py::make_tuple(c.name, c.is_factor ? py::object(py::cast(c.levels)) : py::object(py::none())));
                               }
                               return out;
                             })
      .def_property_readonly("features", &bart::WrapperModel::features)
      .def_property_readonly("use_missing_data", &bart::WrapperModel::use_missing_data)
      .def_property_readonly("event_level", &bart::WrapperModel::event_level)
      .def_property_readonly("roles", &bart::WrapperModel::roles)
      .def_property_readonly("num_samples", &bart::WrapperModel::num_samples)
      .def("num_trees", &bart::WrapperModel::num_trees)
      .def("new_data_warning",
           [](const bart::WrapperModel& model, const py::list& columns, int num_rows) { return model.new_data_warning(Data(columns, num_rows).table); })
      .def("fit_warning", &bart::WrapperModel::fit_warning)
      .def("summary", [](const bart::WrapperModel& model) { return results(model.summary()); })
      .def("summary_text", &bart::WrapperModel::summary_text)
      .def("fit_results", [](const bart::WrapperModel& model) { return results(model.fit_results()); })
      .def("causal_effects",
           [](const bart::WrapperModel& model, const py::list& columns, int num_rows, const py::object& scores, double conf_level, int num_threads) {
             const Data data(columns, num_rows);
             std::optional<Numbers> given;
             if (!scores.is_none()) {
               given = py::cast<Numbers>(scores);
               check_length(*given, num_rows);
             }
             const double* p = given ? given->data() : nullptr;
             return results(run([&] { return model.causal_effects(data.table, p, conf_level, num_threads); }));
           })
      .def("event_curves",
           [](const bart::WrapperModel& model, const py::list& columns, int num_rows, double horizon, double conf_level, int num_threads) {
             const Data data(columns, num_rows);
             return results(run([&] { return model.event_curves(data.table, horizon, conf_level, num_threads); }));
           })
      .def("hazard_ratio",
           [](const bart::WrapperModel& model, const py::list& columns_1, int rows_1, const py::list& columns_0, int rows_0, int event, double conf_level,
              int num_threads) {
             const Data one(columns_1, rows_1), zero(columns_0, rows_0);
             return results(run([&] { return model.hazard_ratio(one.table, zero.table, event, conf_level, num_threads); }));
           })
      .def("recurrent",
           [](const bart::WrapperModel& model, const py::list& columns, int num_rows, const py::object& offsets, const py::object& times,
              const py::object& end_time, double conf_level, int num_threads) {
             const Data data(columns, num_rows);
             const Histories h(offsets, times, end_time, num_rows);
             return results(run([&] { return model.recurrent(data.table, h.view, conf_level, num_threads); }));
           })
      .def("hurdle", [](const bart::WrapperModel& model, const py::list& columns, int num_rows, double conf_level, const std::optional<std::int32_t>& seed,
                        bool keep_draws, int num_threads) {
        const Data data(columns, num_rows);
        const std::int32_t* s = seed ? &*seed : nullptr;
        return results(run([&] { return model.hurdle(data.table, conf_level, s, keep_draws, num_threads); }));
      })
      .def("count", [](const bart::WrapperModel& model, const py::list& columns, int num_rows, const py::object& exposure, double conf_level, bool keep_draws,
                       int num_threads) {
        const Data data(columns, num_rows);
        std::optional<Numbers> given;
        if (!exposure.is_none()) {
          given = py::cast<Numbers>(exposure);
          check_length(*given, num_rows);
        }
        const double* e = given ? given->data() : nullptr;
        return results(run([&] { return model.count(data.table, e, conf_level, keep_draws, num_threads); }));
      });

  // ---- Multiclass classification (bart::Multiclass)

  m.def("default_multiclass_options", &default_multiclass_options);
  py::class_<bart::Multiclass>(m, "Multiclass")
      .def_static("fit",
                  [](const py::list& columns, const Codes& y, const std::vector<std::string>& labels, const py::dict& given, const py::dict& multiclass,
                     int num_threads, const py::object& progress) {
                    const int n = static_cast<int>(y.size());
                    const Data data(columns, n);
                    const auto o = multiclass_options(given, multiclass);
                    const bart::ShareDone report = with_lock(progress);
                    const std::int32_t* codes = y.data();
                    return run([&] { return bart::Multiclass::fit(data.table, codes, labels, o, num_threads, report); });
                  })
      .def("serialize", [](const bart::Multiclass& model) { return as_bytes(model.serialize()); })
      .def_static("deserialize",
                  [](const py::bytes& given) {
                    const std::string_view bytes = given;
                    return bart::Multiclass::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
                  })
      .def_property_readonly("kind", &bart::Multiclass::kind)
      .def_property_readonly("method", [](const bart::Multiclass& model) { return static_cast<int>(model.method()); })
      .def_property_readonly("class_labels", &bart::Multiclass::class_labels)
      .def_property_readonly("num_classes", &bart::Multiclass::num_classes)
      .def_property_readonly("num_samples", &bart::Multiclass::num_samples)
      .def_property_readonly("num_trees", &bart::Multiclass::num_trees)
      .def_property_readonly("features", &bart::Multiclass::features)
      .def_property_readonly("class_order", &bart::Multiclass::class_order)
      .def_property_readonly("reference_class", &bart::Multiclass::reference_class)
      .def_property_readonly("columns",
                             [](const bart::Multiclass& model) {
                               py::list out;
                               for (const bart::TrainingColumn& c : model.columns()) {
                                 out.append(py::make_tuple(c.name, c.is_factor ? py::object(py::cast(c.levels)) : py::object(py::none())));
                               }
                               return out;
                             })
      .def("probabilities",
           [](const bart::Multiclass& model, const py::list& columns, int num_rows, int num_threads, bool with_draws) {
             const Data data(columns, num_rows);
             const py::ssize_t n = num_rows, K = model.num_classes(), S = model.num_samples();
             auto mean = f_array({n, K});
             py::object draws = py::none();
             double* to_draws = nullptr;
             if (with_draws) {
               auto d = f_array({n, S, K});
               to_draws = d.mutable_data();
               draws = d;
             }
             double* to_mean = mean.mutable_data();
             run([&] { model.probabilities(data.table, num_threads, to_mean, to_draws); });
             return py::make_tuple(mean, draws);
           })
      .def("credible_intervals",
           [](const bart::Multiclass& model, const py::list& columns, int num_rows, double conf_level, int num_threads) {
             const Data data(columns, num_rows);
             auto out = f_array({num_rows, 2, model.num_classes()});
             double* to = out.mutable_data();
             run([&] { model.credible_intervals(data.table, conf_level, num_threads, to); });
             return out;
           })
      .def("partial_dependence",
           [](const bart::Multiclass& model, const py::list& columns, int num_rows, int feature, const std::vector<double>& values, int num_threads) {
             const Data data(columns, num_rows);
             auto out = f_array({static_cast<py::ssize_t>(values.size()), model.num_samples(), model.num_classes()});
             double* to = out.mutable_data();
             run([&] { model.partial_dependence(data.table, feature, values, num_threads, to); });
             return out;
           })
      .def("inclusion", [](const bart::Multiclass& model, bool count_trees) { return results(run([&] { return model.inclusion(count_trees); })); })
      .def("new_data_warning",
           [](const bart::Multiclass& model, const py::list& columns, int num_rows) { return model.new_data_warning(Data(columns, num_rows).table); })
      // as those of BartModel, with the class of every quantity
      .def("convergence_diagnostics",
           [](const bart::Multiclass& model, const py::object& columns, int table_rows, int num_rows, const std::vector<int>& rows, double rhat_threshold,
              double geweke_frac1, double geweke_frac2, double geweke_z_threshold, int num_threads) {
             std::optional<Data> data;
             if (!columns.is_none()) {
               data.emplace(py::cast<py::list>(columns), table_rows);
             }
             const bart::ConvergenceOptions o = convergence_options(num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
             const bart::Table* training = data ? &data->table : nullptr;
             return results(run([&] { return model.convergence_diagnostics(training, o, num_threads); }));
           })
      .def("convergence_text",
           [](const bart::Multiclass& model, const py::list& given, int max_rows_shown) { return model.convergence_text(results_of(given), max_rows_shown); })
      .def("summary", [](const bart::Multiclass& model) { return model.summary(BART_VERSION); })
      .def("summary_values", [](const bart::Multiclass& model) { return results(model.summary_values()); })
      .def("held_out_errors",
           [](const bart::Multiclass& model, const py::list& columns, int num_rows, const Codes& y, int num_threads) {
             const Data data(columns, num_rows);
             const std::int32_t* classes = response_of(y, num_rows);
             return results(run([&] { return model.held_out_errors(data.table, classes, num_threads); }));
           })
      .def("fit_results", [](const bart::Multiclass& model) { return results(model.fit_results()); })
      .def("covariances",
           [](const bart::Multiclass& model) {
             const std::vector<double> c = model.covariances();
             const py::ssize_t D = c.empty() ? 0 : model.num_classes() - 1;
             auto out = f_array({D, D, c.empty() ? 0 : static_cast<py::ssize_t>(model.num_samples())});
             std::copy(c.begin(), c.end(), out.mutable_data());
             return out;
           })
      .def_static("errors", [](const Codes& y, const py::array_t<double, py::array::f_style | py::array::forcecast>& prob, int num_classes) {
        if (prob.ndim() != 2 || prob.shape(0) != y.size() || prob.shape(1) != num_classes) {
          throw std::invalid_argument("the probabilities must have a row per element of y and a column per class");
        }
        return results(bart::Multiclass::errors(y.data(), prob.data(), static_cast<int>(y.size()), num_classes));
      });

  m.def("multiclass_permutation_test", [](const py::list& columns, const Codes& y, const std::vector<std::string>& labels, const py::dict& given,
                                          const py::dict& multiclass, const std::vector<int>& permuted, int num_permutations, int num_threads,
                                          const py::object& progress) {
    const Data data(columns, static_cast<int>(y.size()));
    const bart::MulticlassFitOptions o = multiclass_options(given, multiclass);
    const std::int32_t* codes = y.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::PermutationTest t =
        run([&] { return bart::multiclass_permutation_test(data.table, codes, labels, o, permuted, num_permutations, num_threads, report); });
    return py::make_tuple(t.fit, py::array_t<double>(t.permuted_fits.size(), t.permuted_fits.data()), t.p_value);
  });
  m.def("multiclass_fit_messages", [](int num_classes, const py::dict& given, const py::dict& multiclass) {
    return bart::multiclass_fit_messages(num_classes, multiclass_options(given, multiclass));
  });
  // R's bartMachineCV() with several classes, as fit_cv
  m.def("fit_multiclass_cv", [](const py::list& columns, const Codes& y, const std::vector<std::string>& labels, const py::dict& given,
                                const py::dict& multiclass, const py::dict& cv_given, int num_threads, const py::object& progress) {
    const Data data(columns, static_cast<int>(y.size()));
    const bart::MulticlassFitOptions o = multiclass_options(given, multiclass);
    const bart::CvOptions cv = cv_options(cv_given);
    const bart::ShareDone report = with_lock(progress);
    const std::int32_t* codes = y.data();
    bart::MulticlassCvModel r = run([&] { return bart::fit_multiclass_cv(data.table, codes, labels, o, cv, num_threads, report); });
    const std::string said = bart::multiclass_cv_message(o, cv, &r.stats) + bart::multiclass_fit_messages(static_cast<int>(labels.size()), r.options);
    return py::make_tuple(std::move(r.model), results(r.stats), said);
  });
  m.def("multiclass_cv_try_messages", [](const py::dict& given, const py::dict& multiclass, const py::dict& cv_given) {
    return bart::multiclass_cv_message(multiclass_options(given, multiclass), cv_options(cv_given), nullptr);
  });

  // ---- Models whose sampler does more than the trees, and Bayesian causal forests (bart_extended_models.hpp)

  py::class_<bart::ExtendedModel>(m, "ExtendedModel")
      .def_static("fit",
                  [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const py::dict& extended, int num_threads,
                     const py::object& progress) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::ExtendedFitOptions o = extended_options(given, extended, classification);
                    const double* response = y.data();
                    const bart::ShareDone report = with_lock(progress);
                    return run([&] { return bart::ExtendedModel::fit(data.table, response, o, num_threads, report); });
                  })
      .def_static("fit_ordinal",
                  [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, int num_threads, const py::object& progress) {
                    const Data data(columns, static_cast<int>(level.size()));
                    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
                    const std::int32_t* codes = level.data();
                    const bart::ShareDone report = with_lock(progress);
                    return run([&] { return bart::ExtendedModel::fit_ordinal(data.table, codes, o, num_threads, report); });
                  })
      .def("serialize", [](const bart::ExtendedModel& model) { return as_bytes(model.serialize()); })
      .def_static("deserialize",
                  [](const py::bytes& given) {
                    const std::string_view bytes = given;
                    return bart::ExtendedModel::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
                  })
      .def_property_readonly("kind", &bart::ExtendedModel::kind)
      .def_property_readonly("classification", &bart::ExtendedModel::classification)
      .def_property_readonly("ordinal", &bart::ExtendedModel::ordinal)
      .def_property_readonly("censored", &bart::ExtendedModel::censored)
      .def_property_readonly("heteroskedastic", &bart::ExtendedModel::heteroskedastic)
      .def_property_readonly("log_response", &bart::ExtendedModel::log_response)
      .def_property_readonly("quantile", &bart::ExtendedModel::quantile)
      .def_property_readonly("prior_k", &bart::ExtendedModel::prior_k)
      .def_property_readonly("nonparametric_errors", &bart::ExtendedModel::nonparametric_errors)
      .def_property_readonly("num_samples", &bart::ExtendedModel::num_samples)
      .def_property_readonly("labels", &bart::ExtendedModel::labels)
      .def_property_readonly("linear_covariates", &bart::ExtendedModel::linear_covariates)
      .def_property_readonly("random_intercepts", &bart::ExtendedModel::random_intercepts)
      .def_property_readonly("groups", &bart::ExtendedModel::groups)
      .def("trees", [](const bart::ExtendedModel& model) { return bart::BartModel(model.trees()); })
      .def("predict",
           [](const bart::ExtendedModel& model, const py::list& columns, int num_rows, double conf_level, bool keep_draws, int num_threads,
              const std::string& summarize_posterior_via) {
             const Data data(columns, num_rows);
             const bart::SummarizePosteriorVia via = bart::summarize_posterior_via_of(summarize_posterior_via);
             return results(run([&] { return model.predict(data.table, conf_level, keep_draws, num_threads, via); }));
           })
      // as BartModel.convergence_diagnostics; convergence_text prints them
      .def("convergence_diagnostics",
           [](const bart::ExtendedModel& model, const py::object& columns, int table_rows, int num_rows, const std::vector<int>& rows, double rhat_threshold,
              double geweke_frac1, double geweke_frac2, double geweke_z_threshold, int num_threads) {
             std::optional<Data> data;
             if (!columns.is_none()) {
               data.emplace(py::cast<py::list>(columns), table_rows);
             }
             const bart::ConvergenceOptions o = convergence_options(num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
             const bart::Table* training = data ? &data->table : nullptr;
             return results(run([&] { return model.convergence_diagnostics(training, o, num_threads); }));
           })
      .def("linear_part", [](const bart::ExtendedModel& model) { return results(model.linear_part()); })
      .def("cutpoints", [](const bart::ExtendedModel& model) { return results(model.cutpoints()); })
      .def("error_density",
           [](const bart::ExtendedModel& model, const std::vector<double>& grid, double conf_level, int num_threads) {
             return results(run([&] { return model.error_density(grid, conf_level, num_threads); }));
           })
      .def("aft_survival",
           [](const bart::ExtendedModel& model, const py::list& columns, int num_rows, const std::vector<double>& times, bool log_scale, double horizon,
              double conf_level, bool keep_draws, int num_threads) {
             const Data data(columns, num_rows);
             return results(run([&] { return model.aft_survival(data.table, times, log_scale, horizon, conf_level, keep_draws, num_threads); }));
           })
      .def("fit_results", [](const bart::ExtendedModel& model) { return results(model.fit_results()); })
      .def("summary", [](const bart::ExtendedModel& model) { return model.summary(BART_VERSION); })
      .def("summary_values", [](const bart::ExtendedModel& model) { return results(model.summary_values()); })
      .def("held_out_errors",
           [](const bart::ExtendedModel& model, const py::list& columns, int num_rows, const Numbers& y, int num_threads) {
             const Data data(columns, num_rows);
             const double* response = response_of(y, num_rows);
             return results(run([&] { return model.held_out_errors(data.table, response, num_threads); }));
           })
      // what R prints before the sampler starts
      .def_static("fit_messages",
                  [](const py::list& columns, int num_rows, bool classification, const py::dict& given, const py::dict& extended, bool ordinal,
                     const std::string& target_level, bool integer_response) {
                    const Data data(columns, num_rows);
                    return bart::ExtendedModel::fit_messages(data.table, extended_options(given, extended, classification), ordinal, target_level, integer_response);
                  })
      .def("new_data_warning",
           [](const bart::ExtendedModel& model, const py::list& columns, int num_rows) { return model.new_data_warning(Data(columns, num_rows).table); })
      .def("partial_dependence", [](const bart::ExtendedModel& model, const py::list& columns, int num_rows, int feature, const std::vector<double>& values, int num_threads) {
        const Data data(columns, num_rows);
        return results(run([&] { return model.partial_dependence(data.table, feature, values, num_threads); }));
      });

  // ---- Models that are built in the background (bart_build.hpp). Their thread never uses Python, and what starts one has copied the data when it returns
  py::class_<bart::ModelBuild>(m, "ModelBuild")
      .def_static("fit",
                  [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, int num_threads) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::FitOptions o = options(given, classification);
                    const double* response = y.data();
                    return run([&] { return bart::ModelBuild::fit(data.table, response, o, num_threads); });
                  })
      .def_static("fit_extended",
                  [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const py::dict& extended, int num_threads) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::ExtendedFitOptions o = extended_options(given, extended, classification);
                    const double* response = y.data();
                    return run([&] { return bart::ModelBuild::fit_extended(data.table, response, o, num_threads); });
                  })
      .def_static("fit_ordinal",
                  [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, int num_threads) {
                    const Data data(columns, static_cast<int>(level.size()));
                    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
                    const std::int32_t* codes = level.data();
                    return run([&] { return bart::ModelBuild::fit_ordinal(data.table, codes, o, num_threads); });
                  })
      .def_static("fit_causal",
                  [](const py::list& columns, int num_rows, const Numbers& treatment, const Numbers& y, const py::dict& given, const py::dict& wrapper, int num_threads) {
                    check_length(treatment, num_rows);
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::CausalFitOptions>(given, wrapper);
                    const double *z = treatment.data(), *response = y.data();
                    return run([&] { return bart::ModelBuild::fit_causal(data.table, z, response, o, num_threads); });
                  })
      .def_static("fit_events",
                  [](const py::list& columns, int num_rows, const Numbers& time, const Codes& event, const py::dict& given, const py::dict& wrapper, int num_threads) {
                    check_length(time, num_rows);
                    if (event.ndim() != 1 || event.shape(0) != num_rows) {
                      throw std::invalid_argument("event must have an element per row of the data");
                    }
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
                    const double* t = time.data();
                    const std::int32_t* e = event.data();
                    return run([&] { return bart::ModelBuild::fit_events(data.table, t, e, o, num_threads); });
                  })
      .def_static("fit_recurrent",
                  [](const py::list& columns, int num_rows, const py::object& offsets, const py::object& times, const py::object& end_time, const py::dict& given, const py::dict& wrapper, int num_threads) {
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::EventFitOptions>(given, wrapper);
                    const Histories h(offsets, times, end_time, num_rows);
                    return run([&] { return bart::ModelBuild::fit_recurrent(data.table, h.view, o, num_threads); });
                  })
      .def_static("fit_hurdle",
                  [](const py::list& columns, int num_rows, const Numbers& y, const py::dict& given, const py::dict& wrapper, int num_threads) {
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::HurdleFitOptions>(given, wrapper);
                    const double* response = y.data();
                    return run([&] { return bart::ModelBuild::fit_hurdle(data.table, response, o, num_threads); });
                  })
      .def_static("fit_count",
                  [](const py::list& columns, int num_rows, const Numbers& y, const py::dict& given, const py::dict& wrapper, int num_threads) {
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = wrapper_options<bart::CountFitOptions>(given, wrapper);
                    const double* response = y.data();
                    return run([&] { return bart::ModelBuild::fit_count(data.table, response, o, num_threads); });
                  })
      .def_static("fit_bcf",
                  [](const py::list& columns, int num_rows, const Numbers& treatment, const Numbers& y, const py::dict& given, const py::dict& bcf, int num_threads) {
                    check_length(treatment, num_rows);
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const auto o = bcf_options(given, bcf);
                    const double *z = treatment.data(), *response = y.data();
                    return run([&] { return bart::ModelBuild::fit_bcf(data.table, z, response, o, num_threads); });
                  })
      .def_static("fit_multiclass",
                  [](const py::list& columns, const Codes& y, const std::vector<std::string>& labels, const py::dict& given, const py::dict& multiclass, int num_threads) {
                    const Data data(columns, static_cast<int>(y.size()));
                    const auto o = multiclass_options(given, multiclass);
                    const std::int32_t* codes = y.data();
                    return run([&] { return bart::ModelBuild::fit_multiclass(data.table, codes, labels, o, num_threads); });
                  })
      .def_static("fit_cv",
                  [](const py::list& columns, const Numbers& y, bool classification, const py::dict& given, const py::dict& cv_given, int num_threads) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::FitOptions o = options(given, classification);
                    const bart::CvOptions cv = cv_options(cv_given);
                    const double* response = y.data();
                    return run([&] { return bart::ModelBuild::fit_cv(data.table, response, o, cv, num_threads); });
                  })
      .def_static("fit_regression_cv",
                  [](const py::list& columns, const Numbers& y, const py::dict& given, const py::dict& extended, const py::dict& cv_given, int num_threads) {
                    check_length(y, static_cast<int>(y.size()));
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
                    const bart::CvOptions cv = cv_options(cv_given);
                    const double* response = y.data();
                    return run([&] { return bart::ModelBuild::fit_regression_cv(data.table, response, o, cv, num_threads); });
                  })
      .def_static("fit_ordinal_cv",
                  [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, const py::dict& cv_given, int num_threads) {
                    const Data data(columns, static_cast<int>(level.size()));
                    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
                    const bart::CvOptions cv = cv_options(cv_given);
                    const std::int32_t* codes = level.data();
                    return run([&] { return bart::ModelBuild::fit_ordinal_cv(data.table, codes, o, cv, num_threads); });
                  })
      .def_static("fit_multiclass_cv",
                  [](const py::list& columns, const Codes& y, const std::vector<std::string>& labels, const py::dict& given, const py::dict& multiclass,
                     const py::dict& cv_given, int num_threads) {
                    const Data data(columns, static_cast<int>(y.size()));
                    const bart::MulticlassFitOptions o = multiclass_options(given, multiclass);
                    const bart::CvOptions cv = cv_options(cv_given);
                    const std::int32_t* codes = y.data();
                    return run([&] { return bart::ModelBuild::fit_multiclass_cv(data.table, codes, labels, o, cv, num_threads); });
                  })
      .def("progress", [](const bart::ModelBuild& build, bool convergence, bool draws) { return results(run([&] { return build.progress(convergence, draws); })); })
      .def("stop", &bart::ModelBuild::stop)
      .def("wait", [](const bart::ModelBuild& build, double seconds) { return run([&] { return build.wait(seconds); }); })
      .def("stats", [](const bart::ModelBuild& build) { return results(build.stats()); })
      .def("model", [](const bart::ModelBuild& build) {
        switch (build.kind()) {
          case bart::BuildKind::extended: return py::cast(build.extended_model());
          case bart::BuildKind::multiclass: return py::cast(build.multiclass_model());
          case bart::BuildKind::wrapper: return py::cast(build.wrapper_model());
          case bart::BuildKind::bcf: return py::cast(build.bcf_model());
          default: return py::cast(build.model());  // or the error of a cross-validation that has not chosen
        }
      });
  m.def("build_text", [](const py::list& progress, bool whole) { return bart::ModelBuild::text(results_of(progress), whole); });
  m.def("build_stop_text", &bart::ModelBuild::stop_text);

  // ---- Many ordinal models. Each function begins with the columns, the levels and the two sets of options, as ExtendedModel.fit_ordinal

  m.def("ordinal_k_fold_cv", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, const py::dict& grid, int num_points,
                                const std::vector<int>& fold, int num_folds, int loss, int num_threads, const py::object& progress) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const bart::Grid g = grid_of(grid, num_points);
    const std::int32_t* codes = level.data();
    const bart::CvLoss by = loss_of(loss);
    const bart::ShareDone report = with_lock(progress);
    return results(run([&] { return bart::ordinal_k_fold_cv(data.table, codes, o, g, fold, num_folds, by, num_threads, report); }));
  });
  m.def("fit_ordinal_cv", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, const py::dict& cv_given, int num_threads,
                             const py::object& progress) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const bart::CvOptions cv = cv_options(cv_given);
    const std::int32_t* codes = level.data();
    const bart::ShareDone report = with_lock(progress);
    bart::OrdinalCvModel r = run([&] { return bart::fit_ordinal_cv(data.table, codes, o, cv, num_threads, report); });
    const std::string said = bart::ordinal_cv_message(o, cv, &r.stats) + bart::ExtendedModel::fit_messages(data.table, r.options, true);
    return py::make_tuple(std::move(r.model), results(r.stats), said);
  });
  m.def("ordinal_cv_try_messages", [](const py::dict& given, const py::dict& extended, const py::dict& cv_given) {
    return bart::ordinal_cv_message(extended_options(given, extended, false), cv_options(cv_given), nullptr);
  });
  m.def("ordinal_permutation_test", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, const std::vector<int>& permuted,
                                       int num_permutations, int num_threads, const py::object& progress, int stop_after) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const std::int32_t* codes = level.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::PermutationTest t =
        run([&] { return bart::ordinal_permutation_test(data.table, codes, o, permuted, num_permutations, num_threads, report, stop_after); });
    return py::make_tuple(t.fit, py::array_t<double>(t.permuted_fits.size(), t.permuted_fits.data()), t.p_value);
  });
  m.def("ordinal_replicate_inclusion", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, int num_replicates,
                                          bool count_trees, int num_threads, const py::object& progress) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const std::int32_t* codes = level.data();
    const bart::ShareDone report = with_lock(progress);
    const std::vector<double> shares =
        run([&] { return bart::ordinal_replicate_inclusion(data.table, codes, o, num_replicates, count_trees, num_threads, report); });
    Matrix out = matrix(num_replicates, shares.size() / num_replicates);
    std::copy(shares.begin(), shares.end(), out.mutable_data());
    return py::make_tuple(bart::ordinal_features_of(data.table, o), out);
  });
  m.def("ordinal_replicate_interactions", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, int num_replicates,
                                             int num_threads, const py::object& progress) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const std::int32_t* codes = level.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::Interactions counts = run([&] { return bart::ordinal_replicate_interactions(data.table, codes, o, num_replicates, num_threads, report); });
    const std::vector<std::string> features = bart::ordinal_features_of(data.table, o);
    Matrix mean = matrix(features.size(), features.size()), sd = matrix(features.size(), features.size());
    std::copy(counts.mean.begin(), counts.mean.end(), mean.mutable_data());
    std::copy(counts.sd.begin(), counts.sd.end(), sd.mutable_data());
    return py::make_tuple(features, mean, sd);
  });
  m.def("ordinal_select_variables", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, int num_replicates,
                                       int num_permutations, int num_trees, double alpha, int num_threads, const py::object& progress) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    const std::int32_t* codes = level.data();
    const bart::ShareDone report = with_lock(progress);
    return selected(run([&] {
      return bart::ordinal_select_variables(data.table, codes, o, num_replicates, num_permutations, num_trees, alpha, num_threads, report);
    }));
  });
  m.def("ordinal_select_variables_cv", [](const py::list& columns, const Codes& level, const py::dict& given, const py::dict& extended, const std::vector<int>& folds,
                                          int num_folds, int num_replicates, int num_permutations, int num_trees, double alpha, int num_trees_final, int num_threads,
                                          const py::object& progress) {
    const Data data(columns, static_cast<int>(level.size()));
    const bart::ExtendedFitOptions o = extended_options(given, extended, false);
    bart::SelectionCvOptions s;
    s.folds = folds;
    s.num_folds = num_folds;
    s.num_replicates = num_replicates;
    s.num_permutations = num_permutations;
    s.num_trees = num_trees;
    s.alpha = alpha;
    s.num_trees_final = num_trees_final;
    const std::int32_t* codes = level.data();
    const bart::ShareDone report = with_lock(progress);
    const bart::Results r = run([&] { return bart::ordinal_select_variables_cv(data.table, codes, o, s, num_threads, report); });
    return py::make_tuple(bart::ordinal_features_of(data.table, o), results(r));
  });

  py::class_<bart::BcfModel>(m, "BcfModel")
      .def_static("fit",
                  [](const py::list& columns, int num_rows, const Numbers& treatment, const Numbers& y, const py::dict& given, const py::dict& bcf,
                     int num_threads, const py::object& progress) {
                    check_length(treatment, num_rows);
                    check_length(y, num_rows);
                    const Data data(columns, num_rows);
                    const bart::BcfFitOptions o = bcf_options(given, bcf);
                    const double *z = treatment.data(), *response = y.data();
                    const bart::ShareDone report = with_lock(progress);
                    return run([&] { return bart::BcfModel::fit(data.table, z, response, o, num_threads, report); });
                  })
      .def_static("fit_messages", [](const py::dict& given, const py::dict& bcf) { return bart::BcfModel::fit_messages(bcf_options(given, bcf)); })
      .def("serialize", [](const bart::BcfModel& model) { return as_bytes(model.serialize()); })
      .def_static("deserialize",
                  [](const py::bytes& given) {
                    const std::string_view bytes = given;
                    return bart::BcfModel::deserialize(reinterpret_cast<const unsigned char*>(bytes.data()), bytes.size());
                  })
      .def_property_readonly("num_samples", &bart::BcfModel::num_samples)
      .def_property_readonly("num_trees", &bart::BcfModel::num_trees)
      .def_property_readonly("num_effect_trees", &bart::BcfModel::num_effect_trees)
      .def_property_readonly("estimated_propensity", &bart::BcfModel::estimated_propensity)
      .def_property_readonly("columns", [](const bart::BcfModel& model) { return columns_of(model.columns()); })
      .def("summary", [](const bart::BcfModel& model) { return results(model.summary()); })
      .def("fit_results", [](const bart::BcfModel& model) { return results(model.fit_results()); })
      .def("effects",
           [](const bart::BcfModel& model, const py::list& columns, int num_rows, const std::optional<Numbers>& scores, double conf_level, int num_threads) {
             const Data data(columns, num_rows);
             if (scores) {
               check_length(*scores, num_rows);
             }
             const double* p = scores ? scores->data() : nullptr;
             return results(run([&] { return model.effects(data.table, p, conf_level, num_threads); }));
           })
      .def("summary_text", &bart::BcfModel::summary_text)
      .def("fit_warning", &bart::BcfModel::fit_warning)
      .def("new_data_warning",
           [](const bart::BcfModel& model, const py::list& columns, int num_rows) { return model.new_data_warning(Data(columns, num_rows).table); });

  // ---- The checks of fitted models: R's check_calibration() and its relatives

  m.def("check_model", [](const std::string& check, const py::object& model, const py::object& training, const py::object& new_data, const py::object& search_in,
                          const py::dict& given, int num_threads, const py::object& progress) {
    const std::optional<Data> fitted_to = optional_data(training), predicted = optional_data(new_data), searched = optional_data(search_in);
    bart::CheckOptions o = check_options(given);
    o.new_data = predicted ? &predicted->table : nullptr;
    o.search_in = searched ? &searched->table : nullptr;
    const bart::AnyModel any = any_model(model);
    return results(run([&] { return check_model(check, any, fitted_to ? &fitted_to->table : nullptr, o, num_threads, with_lock(progress)); }));
  });
  m.def("finish_posterior_predictive", [](const py::list& unfinished, const std::vector<double>& observed, const std::vector<double>& replicated) {
    return results(bart::finish_posterior_predictive(results_of(unfinished), observed, replicated));
  });
  m.def("check_text", [](const py::list& check, int digits) { return bart::check_text(results_of(check), digits); });
  m.def("check_figures", [](const py::list& check) {
    const bart::Results r = results_of(check);
    std::vector<bart::plot::Figure> out;
    for (int i = 0; i < bart::num_check_figures(r); i++) {
      out.push_back(bart::check_figure(r, i));
    }
    return out;
  });
  m.def("default_check_options", [] {
    const bart::CheckOptions o;
    py::dict out;
    out["k_folds"] = o.k_folds;
    out["num_bins"] = o.num_bins;
    out["num_draws"] = o.num_draws;
    out["coverage_level"] = o.coverage_level;
    out["log_scale"] = o.log_scale;
    out["max_depth"] = o.max_depth;
    out["num_sign_flips"] = o.num_sign_flips;
    return out;
  });

  // ---- Figures: a description of each plot of the R package, which Python draws with matplotlib, and its pixels without

  using bart::plot::Figure;
  using Vector = std::vector<double>;
  py::class_<Figure>(m, "Figure")
      .def("to_json", &Figure::to_json)
      .def("render",
           [](const Figure& figure, int width, int height, double scale) {
             const std::vector<std::uint8_t> pixels = figure.render(width, height, scale);
             py::array_t<std::uint8_t> out(std::vector<py::ssize_t>{height, width, 4});
             std::copy(pixels.begin(), pixels.end(), out.mutable_data());
             return out;
           })
      .def("png", [](const Figure& figure, int width, int height, double scale) {
        const std::vector<std::uint8_t> file = figure.png(width, height, scale);
        return py::bytes(reinterpret_cast<const char*>(file.data()), file.size());
      });
  // Sums or means of the rows (of_rows) or columns of a matrix (a vector: one column), by the engine: R's averages bit for bit
  m.def("reduce", [](const py::array_t<double, py::array::f_style | py::array::forcecast>& x, bool of_rows, bool mean, bool skip_nan) {
    if (x.ndim() != 1 && x.ndim() != 2) throw std::invalid_argument("reduce needs a vector or a matrix");
    const int n = static_cast<int>(x.shape(0)), m = x.ndim() == 2 ? static_cast<int>(x.shape(1)) : 1;
    const std::vector<double> out = bart::reduce_matrix(x.data(), n, m, of_rows, mean, skip_nan);
    return py::array_t<double>(static_cast<py::ssize_t>(out.size()), out.data());
  });
  // The average of the predictions of models of the same columns at the rows (R's predict() of a bartMachineArr, the engine's average_prediction)
  m.def("average_prediction", [](const std::vector<const bart::BartModel*>& models, const py::list& columns, int num_rows, int num_threads) {
    const Data data(columns, num_rows);
    Numbers out(num_rows);
    double* to = out.mutable_data();
    run([&] { bart::BartModel::average_prediction(models, data.table, num_threads, to); });
    return out;
  });
  // The errors of predictions as R computes them (bart_errors_cpp): {L1, L2, rmse, pseudo R^2}; and for a classification (y 1 for the class whose
  // probability prob is, which is predicted when prob > prob_rule) the counts, actual x predicted with that class first, and {misclassified, Brier, log loss}
  m.def("quantile_errors", [](const std::vector<double>& y, const std::vector<double>& prediction, double quantile) {
    if (y.size() != prediction.size()) {
      throw std::invalid_argument("there must be one prediction for every response");
    }
    return bart::quantile_error_values(y.data(), prediction.data(), static_cast<int>(y.size()), quantile);
  });
  m.def("regression_errors", [](const std::vector<double>& y, const std::vector<double>& prediction) {
    if (y.size() != prediction.size()) throw std::invalid_argument("there must be one prediction per value of y");
    return bart::regression_error_values(y.data(), prediction.data(), static_cast<int>(y.size()));
  });
  m.def("classification_errors", [](const std::vector<double>& y, const std::vector<double>& prob, double prob_rule) {
    if (y.size() != prob.size()) throw std::invalid_argument("there must be one probability per value of y");
    std::array<int, 4> counts{};
    const std::vector<double> values = bart::classification_error_values(y.data(), prob.data(), static_cast<int>(y.size()), prob_rule, counts.data());
    py::array_t<int> table(std::vector<py::ssize_t>{2, 2});
    std::copy(counts.begin(), counts.end(), table.mutable_data());  // row-major, as the engine gives them
    return py::make_tuple(table, values);
  });
  m.def("png_of", [](const py::array_t<std::uint8_t, py::array::c_style | py::array::forcecast>& pixels) {
    if (pixels.ndim() != 3 || pixels.shape(2) != 4) {
      throw std::invalid_argument("pixels must be height x width x 4");
    }
    const std::vector<std::uint8_t> file = bart::plot::png_of(pixels.data(), static_cast<int>(pixels.shape(1)), static_cast<int>(pixels.shape(0)));
    return py::bytes(reinterpret_cast<const char*>(file.data()), file.size());
  });
  m.def("figure_residuals_qq", [](const Vector& residuals) { return bart::plot::residuals_qq(residuals); });
  m.def("figure_residuals_vs", [](const Vector& x, const Vector& residuals, bool x_is_fitted) { return bart::plot::residuals_vs(x, residuals, x_is_fitted); });
  m.def("figure_sigsq_trace", &bart::plot::sigsq_trace);
  m.def("figure_acceptance", &bart::plot::acceptance);
  m.def("figure_build_draws", [](const py::list& progress) {
    bart::plot::Figure figure = bart::plot::build_draws(results_of(progress));
    return figure.panels.empty() ? std::optional<bart::plot::Figure>() : std::optional<bart::plot::Figure>(std::move(figure));
  });
  m.def("figure_tree_num_nodes", &bart::plot::tree_num_nodes);
  m.def("figure_tree_depths", &bart::plot::tree_depths);
  m.def("figure_y_vs_yhat", &bart::plot::y_vs_yhat);
  m.def("figure_sigsq_histogram", &bart::plot::sigsq_histogram);
  m.def("figure_var_importance", &bart::plot::var_importance);
  m.def("figure_interactions", [](const std::vector<std::string>& features, const Vector& mean, const Vector& sd, int num_replicates, int num_plot) {
    return bart::plot::interactions(features, bart::Interactions{mean, sd}, num_replicates, num_plot);
  });
  m.def("figure_partial_dependence", &bart::plot::partial_dependence);
  m.def("figure_multiclass_partial_dependence", &bart::plot::multiclass_partial_dependence);
  m.def("figure_multiclass_var_importance", &bart::plot::multiclass_var_importance);
  m.def("figure_multiclass_permutation_test", [](double fit, const Vector& permuted_fits, double p_value, const std::string& title) {
    return bart::plot::multiclass_permutation_test({fit, permuted_fits, p_value}, title);
  });
  m.def("figure_ordinal_permutation_test", [](double fit, const Vector& permuted_fits, double p_value, const std::string& title) {
    return bart::plot::ordinal_permutation_test({fit, permuted_fits, p_value}, title);
  });
  m.def("figure_rmse_by_num_trees", &bart::plot::rmse_by_num_trees);
  m.def("figure_permutation_test", [](double fit, const Vector& permuted_fits, double p_value, bool classification, int num_rows, const std::string& title) {
    bart::PermutationTest test;
    test.fit = fit;
    test.permuted_fits = permuted_fits;
    test.p_value = p_value;
    return bart::plot::permutation_test(test, classification, num_rows, title);
  });
  m.def("figure_variable_selection", [](const std::vector<std::string>& features, const Vector& inclusion, const std::vector<int>& local,
                                        const std::vector<int>& global_max, const std::vector<int>& global_se, const Vector& local_cutoff,
                                        double global_max_cutoff, const Vector& global_se_cutoff, int num_plot) {
    bart::SelectedVariables s;
    s.features = features;
    s.inclusion = inclusion;
    s.chosen[0] = local;
    s.chosen[1] = global_max;
    s.chosen[2] = global_se;
    s.local_cutoff = local_cutoff;
    s.global_max_cutoff = global_max_cutoff;
    s.global_se_cutoff = global_se_cutoff;
    return bart::plot::variable_selection(s, num_plot);
  });
  // The trees of every kept sample to PNG files in the working directory (R's print_tree_illustrations = TRUE), and the line that R prints before
  m.def("print_tree_illustrations", [](const bart::BartModel& model) { run([&] { bart::plot::print_tree_illustrations(model, "."); }); });
  m.def("tree_illustrations_message", &bart::plot::tree_illustrations_message);
}
