#include "bart.h"

#include "bart.hpp"
#include "bart_build.hpp"
#include "bart_extended_models.hpp"
#include "bart_model_checks.hpp"
#include "bart_plot.hpp"
#include "bart_wrapper_models.hpp"

#include <algorithm>
#include <atomic>
#include <cmath>
#include <cstddef>
#include <cstdio>
#include <cstring>
#include <memory>
#include <new>

// The C interface: it converts arguments for the C++ one (bindings/cpp/bart.hpp) and turns exceptions into status codes

struct bart_model {
  bart::BartModel model;
};

struct bart_figure {
  bart::plot::Figure figure;
};

struct bart_wrapper {
  bart::WrapperModel model;
};

struct bart_multiclass {
  bart::Multiclass model;
};

struct bart_extended {
  bart::ExtendedModel model;
};

struct bart_build {
  bart::ModelBuild build;
};

struct bart_bcf {
  bart::BcfModel model;
};

struct bart_results {
  bart::Results results;
};

struct bart_stop {
  std::atomic<bool> raised{false};
};

struct bart_table {
  bart::Table table;
  std::vector<std::unique_ptr<std::vector<std::int32_t>>> codes;
};

namespace {

thread_local std::string last_error;

template <class F>
bart_status guarded(F&& run) {
  try {
    last_error.clear();
    run();
    return BART_OK;
  } catch (const bart::Interrupted& e) {
    last_error = e.what();
    return BART_INTERRUPTED;
  } catch (const std::invalid_argument& e) {
    last_error = e.what();
    return BART_INVALID;
  } catch (const std::bad_alloc&) {
    last_error = "out of memory";
    return BART_FAILED;
  } catch (const std::exception& e) {
    last_error = e.what();
    return BART_FAILED;
  } catch (...) {
    last_error = "unknown error";
    return BART_FAILED;
  }
}

void require(bool ok, const std::string& message) {
  if (!ok) {
    throw std::invalid_argument(message);
  }
}

const bart::Table& table(const bart_table* t) {
  require(t != nullptr, "there are no data");
  return t->table;
}

// As of version 2.1.0. Members added later follow these.
constexpr std::size_t FIRST_SIZE_OF_OPTIONS = offsetof(bart_options, interaction_columns) + sizeof(const std::int32_t*);

bart_options defaults() {
  const bart::FitOptions d;
  bart_options o = bart_options();
  o.size = sizeof(bart_options);
  o.num_trees = d.num_trees;
  o.num_burn_in = d.num_burn_in;
  o.num_samples = d.num_samples;
  o.alpha = d.alpha;
  o.beta = d.beta;
  o.k = bart::NaN;  // bart::default_k()
  o.q = d.q;
  o.nu = d.nu;
  std::copy(d.step_weights.begin(), d.step_weights.end(), o.mh_prob_steps);
  o.thin = d.thin;
  o.sample_k = d.sample_k;
  o.sparse = d.sparse;
  o.keep_leaf_y_avg = d.keep_leaf_y_avg;
  o.sig_sq_est = bart::NaN;
  o.quantile = bart::NaN;
  o.error_prior_nu = o.error_prior_q = o.error_prior_mean_scale = o.error_prior_max_clusters = o.error_prior_power = o.error_prior_concentration = bart::NaN;
  return o;
}

bart::FitOptions options(const bart_options* given, int num_columns) {
  require(given != nullptr && given->size >= FIRST_SIZE_OF_OPTIONS && given->size <= 100000, "the options were not made by bart_options_default()");
  // a program compiled with another version has fewer or more members: those it does not have keep their defaults
  bart_options all = defaults();
  std::memcpy(&all, given, std::min(given->size, sizeof all));
  const bart_options* const o = &all;
  bart::FitOptions out;
  out.classification = o->classification != 0;
  out.num_trees = o->num_trees;
  out.num_burn_in = o->num_burn_in;
  out.num_samples = o->num_samples;
  out.alpha = o->alpha;
  out.beta = o->beta;
  out.quantile = o->quantile;
  out.k = std::isnan(o->k) ? bart::default_k(o->quantile) : o->k;
  out.q = o->q;
  out.nu = o->nu;
  out.step_weights.assign(o->mh_prob_steps, o->mh_prob_steps + 3);
  out.num_chains = o->num_chains;
  out.thin = o->thin;
  out.num_cuts = o->num_cuts;
  out.dispersed_starts = o->dispersed_starts != 0;
  out.change_any_node = o->change_any_node != 0;
  require(o->sample_k >= -1 && o->sample_k <= 1, "sample_k must be -1 (classification only), 0 or 1");
  out.sample_k = o->sample_k;
  require(o->sparse >= -1 && o->sparse <= 1, "sparse must be -1 (the default of the model), 0 or 1");
  out.sparse = o->sparse;
  out.keep_leaf_y_avg = o->keep_leaf_y_avg != 0;
  require(o->response_transform == BART_TRANSFORM_NONE || o->response_transform == BART_TRANSFORM_LOG, "response_transform must be BART_TRANSFORM_NONE or BART_TRANSFORM_LOG");
  out.log_response = o->response_transform == BART_TRANSFORM_LOG;
  out.nonparametric_errors = o->nonparametric_errors != 0;
  out.error_prior = {o->error_prior_nu, o->error_prior_q, o->error_prior_mean_scale, o->error_prior_max_clusters, o->error_prior_power, o->error_prior_concentration};
  out.num_warm_start = o->num_warm_start;
  require(o->factor_orders >= 0, "factor_orders must not be negative");
  out.factor_orders = o->factor_orders;
  out.use_missing_data = o->use_missing_data != 0;
  out.missing_indicators = o->missing_indicators != 0;
  require(o->s_sq_y == BART_OLS || o->s_sq_y == BART_OLS_DF || o->s_sq_y == BART_VARIANCE, "s_sq_y must be BART_OLS, BART_OLS_DF or BART_VARIANCE");
  out.prior_variance.from = out.prior_variance.s_sq_y = o->s_sq_y == BART_VARIANCE ? bart::PriorVariance::From::variance
                                                        : o->s_sq_y == BART_OLS_DF ? bart::PriorVariance::From::ols_df
                                                                                   : bart::PriorVariance::From::ols;
  if (!std::isnan(o->sig_sq_est)) {
    out.prior_variance.from = bart::PriorVariance::From::given;
    out.prior_variance.given = o->sig_sq_est;
  }
  out.has_seed = o->has_seed != 0;
  out.seed = o->seed;
  if (o->cov_prior_vec != nullptr) {
    out.column_weights.assign(o->cov_prior_vec, o->cov_prior_vec + num_columns);
  }
  require(o->num_interaction_groups >= 0, "num_interaction_groups must not be negative");
  if (o->num_interaction_groups > 0) {
    require(o->interaction_group_starts != nullptr && o->interaction_columns != nullptr, "the interaction groups are missing");
    for (int g = 0; g < o->num_interaction_groups; g++) {
      const int first = o->interaction_group_starts[g], end = o->interaction_group_starts[g + 1];
      require(first >= 0 && end >= first, "interaction_group_starts must not decrease");
      out.interaction_constraints.emplace_back(o->interaction_columns + first, o->interaction_columns + end);
    }
  }
  return out;
}

bart::ShareDone share_done(bart_progress progress, void* user) {
  if (progress == nullptr) {
    return nullptr;
  }
  return [=](double share) { return progress(share, user) == 0; };
}

const bart::BartModel& checked(const bart_model* model, const void* out) {
  require(model != nullptr && out != nullptr, "there is no model or nowhere to put the result");
  return model->model;
}

using File = std::unique_ptr<std::FILE, int (*)(std::FILE*)>;

// As of version 2.3.0
constexpr std::size_t FIRST_SIZE_OF_WRAPPER_OPTIONS = offsetof(bart_wrapper_options, log_transform) + sizeof(std::int32_t);

bart_wrapper_options wrapper_defaults() {
  bart_wrapper_options o = bart_wrapper_options();
  o.size = sizeof(bart_wrapper_options);
  o.conf_level = 0.95;
  o.propensity = BART_PROPENSITY_ESTIMATED;
  o.overlap_cut = bart::NaN;
  o.log_transform = 1;
  o.prior_sd = bart::NaN;
  o.dispersion_prior[0] = 5;
  o.dispersion_prior[1] = 3;
  return o;
}

bart_wrapper_options wrapper_given(const bart_wrapper_options* given) {
  if (given == nullptr) {
    return wrapper_defaults();
  }
  require(given->size >= FIRST_SIZE_OF_WRAPPER_OPTIONS && given->size <= 100000, "the wrapper options were not made by bart_wrapper_options_default()");
  bart_wrapper_options all = wrapper_defaults();
  std::memcpy(&all, given, std::min(given->size, sizeof all));
  return all;
}

// The options common to every wrapper
template <class T>
T wrapper_fit_options(const bart_options* o, const bart_wrapper_options& w, int num_columns) {
  T out;
  static_cast<bart::FitOptions&>(out) = options(o, num_columns);
  out.conf_level = w.conf_level;
  require(w.num_added_weights >= 0 && (w.num_added_weights == 0 || w.added_weights != nullptr), "the added weights are missing");
  out.added_weights.assign(w.added_weights, w.added_weights + w.num_added_weights);
  return out;
}

void clear(bart_results** out) {
  if (out != nullptr) {
    *out = nullptr;
  }
}

void put_results(bart::Results results, bart_results** out) {
  *out = new bart_results{std::move(results)};
}

const bart::WrapperModel& checked_wrapper(const bart_wrapper* model, const void* out) {
  require(model != nullptr && out != nullptr, "there is no model or nowhere to put the result");
  return model->model;
}

std::vector<unsigned char> read_whole_file(const char* path) {
  require(path != nullptr, "there is no path");
  const File file(std::fopen(path, "rb"), std::fclose);
  if (!file) {
    throw std::runtime_error(std::string("cannot read the file ") + path);
  }
  std::vector<unsigned char> bytes, part(1 << 16);
  for (std::size_t got; (got = std::fread(part.data(), 1, part.size(), file.get())) > 0;) {
    bytes.insert(bytes.end(), part.begin(), part.begin() + static_cast<std::ptrdiff_t>(got));
  }
  return bytes;
}

const bart::NamedArray* result_at(const bart_results* r, int32_t i) {
  return r != nullptr && i >= 0 && static_cast<std::size_t>(i) < r->results.size() ? &r->results[static_cast<std::size_t>(i)] : nullptr;
}

const bart::Multiclass& checked_multiclass(const bart_multiclass* model, const void* out) {
  require(model != nullptr && out != nullptr, "there is no model or nowhere to put the result");
  return model->model;
}

// a text with its closing 0 byte into the caller's buffer (NULL: only the size), as bart_figure_json()
void put_text(const std::string& text, char* buffer, size_t* size) {
  require(buffer == nullptr || *size >= text.size() + 1, "the buffer is too small");
  if (buffer != nullptr) {
    std::copy(text.begin(), text.end(), buffer);
    buffer[text.size()] = '\0';
  }
  *size = text.size() + 1;
}

std::vector<std::string> labels_of(const char* const* class_labels, int32_t num_classes) {
  require(class_labels != nullptr && num_classes >= 0, "the class labels are missing");
  std::vector<std::string> labels;
  for (int k = 0; k < num_classes; k++) {
    require(class_labels[k] != nullptr, "a class label is missing");
    labels.emplace_back(class_labels[k]);
  }
  return labels;
}

bart::MulticlassFitOptions multiclass_given(const bart_options* o, const bart_multiclass_options* mo, int num_columns) {
  bart::MulticlassFitOptions out;
  static_cast<bart::FitOptions&>(out) = options(o, num_columns);
  bart_multiclass_options m;
  bart_multiclass_options_default(&m, sizeof m);
  if (mo != nullptr) {
    require(mo->size >= offsetof(bart_multiclass_options, num_mc) + sizeof(int32_t) && mo->size <= 100000, "the multiclass options were not made by bart_multiclass_options_default()");
    std::memcpy(&m, mo, std::min(mo->size, sizeof m));
  }
  require(m.method >= 0 && m.method <= 3, "method must be BART_MULTICLASS_SEQUENTIAL, _PROBIT_INDEPENDENT, _PROBIT or _LOGIT");
  out.method = static_cast<bart::MulticlassType>(m.method);
  require(m.num_class_order >= 0 && (m.num_class_order == 0 || m.class_order != nullptr), "class_order is missing");
  out.class_order.assign(m.class_order, m.class_order + m.num_class_order);
  out.reference_class = m.reference_class;
  out.gamma_variance = m.gamma_variance;
  out.phi_df = m.phi_df;
  out.phi_scale = m.phi_scale;
  out.num_mc = m.num_mc;
  return out;
}

// k: that of the options, for the points whose k is NaN
bart::Grid grid_given(const bart_grid* grid, double k) {
  bart::Grid g;
  if (grid != nullptr) {
    g.num_points = grid->num_points;
    require(g.num_points >= 1, "the grid has no points");
    const auto copy = [&](const auto* from, auto& to) {
      if (from != nullptr) {
        to.assign(from, from + g.num_points);
      }
    };
    copy(grid->k, g.k);
    std::replace_if(g.k.begin(), g.k.end(), [](double v) { return std::isnan(v); }, k);
    copy(grid->q, g.q);
    copy(grid->nu, g.nu);
    copy(grid->alpha, g.alpha);
    copy(grid->num_trees, g.num_trees);
  }
  return g;
}

std::vector<int> folds_given(const int32_t* fold, int num_rows) {
  return fold == nullptr ? std::vector<int>() : std::vector<int>(fold, fold + std::max(0, num_rows));
}

bart::CvLoss loss_given(int32_t loss) {
  require(loss >= BART_LOSS_BRIER && loss <= BART_LOSS_LOG_DENSITY,
          "loss must be BART_LOSS_BRIER, _LOG or _MISCLASSIFICATION, for ordinal models _RPS, or for regression _RMSE or _LOG_DENSITY");
  return static_cast<bart::CvLoss>(loss);
}

// As of version 2.3.0
constexpr std::size_t FIRST_SIZE_OF_CV_OPTIONS = offsetof(bart_cv_options, share_models) + sizeof(std::int32_t);

// num_rows: of the data, 0 if the folds are not needed
bart::CvOptions cv_given(const bart_cv_options* given, int num_rows) {
  bart_cv_options c;
  bart_cv_options_default(&c, sizeof c);
  if (given != nullptr) {
    require(given->size >= FIRST_SIZE_OF_CV_OPTIONS && given->size <= 100000, "the cross-validation options were not made by bart_cv_options_default()");
    std::memcpy(&c, given, std::min(given->size, sizeof c));
  }
  bart::CvOptions out;
  const auto copy = [](const auto* from, int32_t num, auto& to, const char* name) {
    require(from == nullptr || num >= 1, std::string(name) + " has no values");
    if (from != nullptr) {
      to.assign(from, from + num);
    }
  };
  require((c.nu_cvs == nullptr) == (c.q_cvs == nullptr), "nu_cvs and q_cvs are pairs: give both or neither");
  copy(c.num_trees_cvs, c.num_num_trees_cvs, out.num_trees_cvs, "num_trees_cvs");
  copy(c.k_cvs, c.num_k_cvs, out.k_cvs, "k_cvs");
  copy(c.nu_cvs, c.num_nu_q_cvs, out.nu_cvs, "nu_cvs");
  copy(c.q_cvs, c.num_nu_q_cvs, out.q_cvs, "q_cvs");
  copy(c.alpha_cvs, c.num_alpha_cvs, out.alpha_cvs, "alpha_cvs");
  copy(c.num_cuts_cvs, c.num_num_cuts_cvs, out.num_cuts_cvs, "num_cuts_cvs");
  copy(c.sample_k_cvs, c.num_sample_k_cvs, out.sample_k_cvs, "sample_k_cvs");
  copy(c.sparse_cvs, c.num_sparse_cvs, out.sparse_cvs, "sparse_cvs");
  copy(c.heteroskedastic_cvs, c.num_heteroskedastic_cvs, out.heteroskedastic_cvs, "heteroskedastic_cvs");
  out.folds = folds_given(num_rows > 0 ? c.folds : nullptr, num_rows);
  out.num_folds = c.num_folds;
  require(c.search >= BART_SEARCH_GRID && c.search <= BART_SEARCH_BAYESOPT, "search must be BART_SEARCH_GRID, _RANDOM, _HALVING or _BAYESOPT");
  out.search = static_cast<bart::CvSearch>(c.search);
  out.search_budget = c.search_budget;
  out.loss = loss_given(c.loss);
  out.prob_rule = c.prob_rule;
  out.cv_chain_share = c.cv_chain_share;
  out.share_models = c.share_models != 0;
  return out;
}

bart::ConvergenceOptions convergence_given(int32_t num_rows, const int32_t* rows, double rhat_threshold, double geweke_frac1, double geweke_frac2,
                                           double geweke_z_threshold) {
  bart::ConvergenceOptions o;
  o.num_rows = num_rows;
  if (rows != nullptr) {
    require(num_rows >= 1, "num_rows must give the number of rows");
    o.rows.assign(rows, rows + num_rows);
  }
  o.rhat_threshold = rhat_threshold;
  o.geweke_frac1 = geweke_frac1;
  o.geweke_frac2 = geweke_frac2;
  o.geweke_z_threshold = geweke_z_threshold;
  return o;
}

const bart::ExtendedModel& checked_extended(const bart_extended* model, const void* out) {
  require(model != nullptr && out != nullptr, "there is no model or nowhere to put the result");
  return model->model;
}
const bart::BcfModel& checked_bcf(const bart_bcf* model, const void* out) {
  require(model != nullptr && out != nullptr, "there is no model or nowhere to put the result");
  return model->model;
}

// The bytes of a model into the caller's buffer (NULL: only the size)
void put_bytes(const std::vector<unsigned char>& bytes, unsigned char* buffer, size_t* size) {
  require(buffer == nullptr || *size >= bytes.size(), "the buffer is too small");
  if (buffer != nullptr) {
    std::copy(bytes.begin(), bytes.end(), buffer);
  }
  *size = bytes.size();
}
void write_whole_file(const std::vector<unsigned char>& bytes, const char* path) {
  require(path != nullptr, "there is no path");
  File file(std::fopen(path, "wb"), std::fclose);
  if (!file || std::fwrite(bytes.data(), 1, bytes.size(), file.get()) != bytes.size() || std::fclose(file.release()) != 0) {
    throw std::runtime_error(std::string("cannot write the file ") + path);
  }
}

// As of version 2.3.0
constexpr std::size_t FIRST_SIZE_OF_EXTENDED_OPTIONS = offsetof(bart_extended_options, prob_rule) + sizeof(double);
constexpr std::size_t FIRST_SIZE_OF_BCF_OPTIONS = offsetof(bart_bcf_options, conf_level) + sizeof(double);

bart::ExtendedFitOptions extended_given(const bart_options* o, const bart_extended_options* eo, const char* const* labels, int32_t num_labels, const bart::Table& t) {
  bart::ExtendedFitOptions out;
  static_cast<bart::FitOptions&>(out) = options(o, static_cast<int>(t.columns.size()));
  bart_extended_options e;
  bart_extended_options_default(&e, sizeof e);
  if (eo != nullptr) {
    require(eo->size >= FIRST_SIZE_OF_EXTENDED_OPTIONS && eo->size <= 100000, "the extended options were not made by bart_extended_options_default()");
    std::memcpy(&e, eo, std::min(eo->size, sizeof e));
  }
  require(e.num_linear_covariates >= 0 && (e.num_linear_covariates == 0 || e.linear_covariates != nullptr), "linear_covariates is missing");
  for (int j = 0; j < e.num_linear_covariates; j++) {
    require(e.linear_covariates[j] != nullptr, "the name of a linear covariate is missing");
    out.linear_covariates.emplace_back(e.linear_covariates[j]);
  }
  out.random_intercepts = e.random_intercepts == nullptr ? "" : e.random_intercepts;
  if (e.y_upper != nullptr) {
    out.y_upper.assign(e.y_upper, e.y_upper + std::max(0, t.num_rows));
  }
  out.heteroskedastic = e.heteroskedastic != 0;
  out.num_variance_trees = e.num_variance_trees;
  out.variance_prior_sd = e.variance_prior_sd;
  out.ordinal_link = e.ordinal_link;
  out.prob_rule = e.prob_rule;
  if (labels != nullptr) {
    out.labels = labels_of(labels, num_labels);
  }
  return out;
}

const char* name_at(const std::vector<std::string>& names, int32_t i) {
  return i >= 0 && static_cast<std::size_t>(i) < names.size() ? names[static_cast<std::size_t>(i)].c_str() : nullptr;
}

void give_text(const std::string& text, char* buffer, size_t* size) {
  require(size != nullptr, "there is nowhere to put the size");
  put_text(text, buffer, size);
}

std::vector<bart::AssumptionTest> tests_given(const int32_t* tests, int32_t num_tests) {
  require(num_tests >= 0 && (num_tests == 0 || tests != nullptr), "the tests to run are missing");
  std::vector<bart::AssumptionTest> out;
  for (int i = 0; i < num_tests; i++) {
    out.push_back(static_cast<bart::AssumptionTest>(tests[i]));
  }
  return out;
}

}  // namespace

// The functions of the interface have the C linkage that bart.h gives them. There must be no extern "C" { } around their definitions: it would also hold for the
// functions of this file between them, which throw, and MSVC (/EHsc) takes it that a function with C linkage never does. It then leaves out the catch
// of guarded() around their calls, and a wrong argument ends the program.

const char* bart_last_error(void) { return last_error.c_str(); }

const char* bart_version(void) { return BART_VERSION; }

bart_status bart_reduce(const double* x, int32_t n, int32_t m, int32_t of_rows, int32_t mean, int32_t skip_nan, double* out) {
  return guarded([&] {
    require(n >= 0 && m >= 0 && out != nullptr && (x != nullptr || static_cast<int64_t>(n) * m == 0), "no matrix, or nowhere to put the result");
    const std::vector<double> r = bart::reduce_matrix(x, n, m, of_rows != 0, mean != 0, skip_nan != 0);
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_regression_errors(const double* y, const double* prediction, int32_t n, double* out) {
  return guarded([&] {
    require(out != nullptr, "nowhere to put the result");
    const std::vector<double> r = bart::regression_error_values(y, prediction, n);
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_quantile_errors(const double* y, const double* prediction, int32_t n, double quantile, double out[3]) {
  return guarded([&] {
    require(out != nullptr, "nowhere to put the result");
    const std::vector<double> r = bart::quantile_error_values(y, prediction, n, quantile);
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_classification_errors(const double* y, const double* prob, int32_t n, double prob_rule, int32_t* counts, double* out) {
  return guarded([&] {
    require(out != nullptr && counts != nullptr, "nowhere to put the result");
    int c[4];
    const std::vector<double> r = bart::classification_error_values(y, prob, n, prob_rule, c);
    std::copy(c, c + 4, counts);
    std::copy(r.begin(), r.end(), out);
  });
}

void bart_options_default(bart_options* o, size_t size) {
  if (o != nullptr) {
    bart_options all = defaults();
    all.size = std::min(size, sizeof all);
    std::memset(o, 0, size);
    std::memcpy(o, &all, all.size);
  }
}

void bart_set_interrupt(bart_interrupt stop, void* user) {
  if (stop == nullptr) {
    bart::set_interrupt_check(nullptr);
  } else {
    bart::set_interrupt_check([=] { return stop(user) == 0; });
  }
}

bart_stop* bart_stop_new(void) { return new (std::nothrow) bart_stop; }

void bart_stop_free(bart_stop* stop) { delete stop; }

void bart_stop_request(bart_stop* stop) {
  if (stop != nullptr) {
    stop->raised = true;
  }
}

void bart_stop_reset(bart_stop* stop) {
  if (stop != nullptr) {
    stop->raised = false;
  }
}

void bart_set_stop(const bart_stop* stop) {
  if (stop == nullptr) {
    bart::set_interrupt_check(nullptr);
  } else {
    bart::set_interrupt_check([=] { return !stop->raised; });
  }
}

bart_table* bart_table_new(int32_t num_rows) {
  bart_table* t = nullptr;
  guarded([&] {
    require(num_rows > 0, "a table must have rows");
    t = new bart_table;
    t->table.num_rows = num_rows;
  });
  return t;
}

void bart_table_free(bart_table* table) { delete table; }

bart_status bart_table_add_numbers(bart_table* table, const char* name, const double* numbers) {
  return guarded([&] {
    require(table != nullptr && name != nullptr && numbers != nullptr, "there is no table, name or numbers");
    table->table.columns.push_back({name, numbers, nullptr, {}});
  });
}

bart_status bart_table_add_factor(bart_table* table, const char* name, const int32_t* codes, const char* const* levels, int32_t num_levels) {
  return guarded([&] {
    require(table != nullptr && name != nullptr && codes != nullptr && num_levels >= 0 && (levels != nullptr || num_levels == 0), "there is no table, name, code or level");
    bart::Column c{name, nullptr, nullptr, {}};
    for (int l = 0; l < num_levels; l++) {
      require(levels[l] != nullptr, "a level has no name");
      c.levels.push_back(levels[l]);
    }
    table->codes.push_back(std::make_unique<std::vector<std::int32_t>>(codes, codes + table->table.num_rows));
    c.codes = table->codes.back()->data();
    table->table.columns.push_back(std::move(c));
  });
}

bart_status bart_fit(const bart_table* data, const double* y, const bart_options* o, int32_t num_threads, bart_progress progress, void* user,
                     bart_model** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(data);
    *out = new bart_model{bart::BartModel::fit(t, y, options(o, static_cast<int>(t.columns.size())), num_threads, share_done(progress, user))};
  });
}

void bart_free(bart_model* model) { delete model; }

bart_status bart_replicates(const bart_table* data, const double* y, const bart_options* o, int32_t num_models, int32_t num_threads,
                            bart_progress progress, void* user, bart_model** out) {
  return guarded([&] {
    require(out != nullptr && num_models >= 1, "there must be at least one model, and somewhere to put them");
    std::fill(out, out + num_models, nullptr);
    const bart::Table& t = table(data);
    std::vector<bart::BartModel> models = bart::BartModel::replicates(t, y, options(o, static_cast<int>(t.columns.size())), num_models,
                                                                      num_threads, share_done(progress, user));
    std::vector<std::unique_ptr<bart_model>> made;
    for (bart::BartModel& m : models) {
      made.push_back(std::make_unique<bart_model>(bart_model{std::move(m)}));
    }
    for (int32_t i = 0; i < num_models; i++) {
      out[i] = made[static_cast<std::size_t>(i)].release();
    }
  });
}

bart_status bart_serialize(const bart_model* model, unsigned char* buffer, size_t* size) {
  return bart_serialize_version(model, 0, buffer, size);
}

bart_status bart_serialize_version(const bart_model* model, int32_t version, unsigned char* buffer, size_t* size) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked(model, size).serialize(version);
    require(buffer == nullptr || *size >= bytes.size(), "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(bytes.begin(), bytes.end(), buffer);
    }
    *size = bytes.size();
  });
}

bart_status bart_deserialize(const unsigned char* buffer, size_t size, bart_model** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_model{bart::BartModel::deserialize(buffer, size)};
  });
}

int32_t bart_num_labels(const bart_model* model) { return model == nullptr ? 0 : static_cast<int32_t>(model->model.labels().size()); }

const char* bart_label(const bart_model* model, int32_t i) { return model == nullptr ? nullptr : name_at(model->model.labels(), i); }

bart_status bart_set_labels(bart_model* model, const char* const* labels) {
  return guarded([&] {
    require(model != nullptr, "there is no model");
    model->model.set_labels(labels_of(labels, 2));
  });
}

bart_status bart_save(const bart_model* model, const char* path) { return bart_save_version(model, path, 0); }

bart_status bart_save_version(const bart_model* model, const char* path, int32_t version) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked(model, path).serialize(version);
    const File file(std::fopen(path, "wb"), std::fclose);
    if (!file || std::fwrite(bytes.data(), 1, bytes.size(), file.get()) != bytes.size() || std::fflush(file.get()) != 0) {
      throw std::runtime_error(std::string("cannot write the file ") + path);
    }
  });
}

bart_status bart_load(const char* path, bart_model** out) {
  return guarded([&] {
    require(path != nullptr && out != nullptr, "there is no path or nowhere to put the model");
    *out = nullptr;
    const File file(std::fopen(path, "rb"), std::fclose);
    if (!file) {
      throw std::runtime_error(std::string("cannot read the file ") + path);
    }
    std::vector<unsigned char> bytes, part(1 << 16);
    for (std::size_t got; (got = std::fread(part.data(), 1, part.size(), file.get())) > 0;) {
      bytes.insert(bytes.end(), part.begin(), part.begin() + static_cast<std::ptrdiff_t>(got));
    }
    *out = new bart_model{bart::BartModel::deserialize(bytes.data(), bytes.size())};
  });
}

int32_t bart_is_classification(const bart_model* m) { return m != nullptr && m->model.classification(); }
int32_t bart_num_samples(const bart_model* m) { return m == nullptr ? 0 : m->model.num_samples(); }
int32_t bart_num_trees(const bart_model* m) { return m == nullptr ? 0 : m->model.num_trees(); }
int32_t bart_num_columns(const bart_model* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.columns().size()); }
const char* bart_column_name(const bart_model* m, int32_t column) {
  return column < 0 || column >= bart_num_columns(m) ? nullptr : m->model.columns()[column].name.c_str();
}
int32_t bart_column_num_levels(const bart_model* m, int32_t column) {
  return column < 0 || column >= bart_num_columns(m) ? 0 : static_cast<int32_t>(m->model.columns()[column].levels.size());
}
const char* bart_column_level(const bart_model* m, int32_t column, int32_t level) {
  return level < 0 || level >= bart_column_num_levels(m, column) ? nullptr : m->model.columns()[column].levels[level].c_str();
}
int32_t bart_num_features(const bart_model* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.features().size()); }
const char* bart_feature_name(const bart_model* m, int32_t feature) {
  return feature < 0 || feature >= bart_num_features(m) ? nullptr : m->model.features()[feature].c_str();
}

bart_status bart_predict(const bart_model* model, const bart_table* data, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).predict(table(data), num_threads, out); });
}

static bart::SummarizePosteriorVia via_given(int32_t via) {
  require(via >= BART_SUMMARIZE_VIA_MEAN && via <= BART_SUMMARIZE_VIA_MODE, "summarize_posterior_via must be one of BART_SUMMARIZE_VIA_...");
  return static_cast<bart::SummarizePosteriorVia>(via);
}

bart_status bart_predict_via(const bart_model* model, const bart_table* data, int32_t summarize_posterior_via, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).predict(table(data), num_threads, out, via_given(summarize_posterior_via)); });
}

bart_status bart_average_prediction(const bart_model* const* models, int32_t num_models, const bart_table* data, int32_t num_threads, double* out) {
  return guarded([&] {
    require(models != nullptr && num_models > 0, "there are no models");
    std::vector<const bart::BartModel*> all;
    for (int32_t i = 0; i < num_models; i++) {
      all.push_back(&checked(models[i], out));
    }
    bart::BartModel::average_prediction(all, table(data), num_threads, out);
  });
}

bart_status bart_posterior(const bart_model* model, const bart_table* data, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).posterior(table(data), num_threads, out); });
}

bart_status bart_credible_intervals(const bart_model* model, const bart_table* data, double conf_level, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).credible_intervals(table(data), conf_level, num_threads, out); });
}

bart_status bart_prediction_intervals(const bart_model* model, const bart_table* data, double conf_level, int32_t num_draws_per_row,
                                      int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).prediction_intervals(table(data), conf_level, num_draws_per_row, num_threads, out); });
}

bart_status bart_partial_dependence(const bart_model* model, const bart_table* data, int32_t feature, const double* values,
                                    int32_t num_values, int32_t num_threads, double* out) {
  return guarded([&] {
    require(values != nullptr && num_values > 0, "there are no values");
    checked(model, out).partial_dependence(table(data), feature, std::vector<double>(values, values + num_values), num_threads, out);
  });
}

bart_status bart_sigsqs(const bart_model* model, double* out) {
  return guarded([&] {
    const std::vector<double>& sigsqs = checked(model, out).sigsqs();
    require(!sigsqs.empty(), "a classification model has no sigma^2");
    std::copy(sigsqs.begin(), sigsqs.end(), out);
  });
}

bart_status bart_split_counts(const bart_model* model, int32_t* out) {
  return guarded([&] { checked(model, out).split_counts(out); });
}

bart_status bart_interaction_counts(const bart_model* model, int32_t* out) {
  return guarded([&] { checked(model, out).interaction_counts(out); });
}

bart_status bart_convergence(const bart_model* model, double out[3]) {
  return guarded([&] {
    const bart::Convergence c = checked(model, out).convergence();
    out[0] = c.rhat;
    out[1] = c.ess_bulk;
    out[2] = c.ess_tail;
  });
}

bart_status bart_summary(const bart_model* model, const char* label_1, const char* label_0, double prob_rule, char* buffer, size_t* size) {
  return guarded([&] {
    require(model != nullptr && size != nullptr, "no model, or nowhere to put the size");
    require((label_1 == nullptr) == (label_0 == nullptr), "give both labels or neither");
    std::vector<std::string> labels;
    if (label_1 != nullptr) {
      labels = {label_1, label_0};
    }
    put_text(model->model.summary(BART_VERSION, labels, prob_rule), buffer, size);
  });
}

int32_t bart_num_rows(const bart_model* model) { return model == nullptr ? 0 : model->model.num_rows(); }

bart_status bart_cross_validate(const bart_table* data, const double* y, const bart_options* o, const bart_grid* grid, const int32_t* fold,
                                int32_t num_folds, int32_t num_threads, bart_progress progress, void* user, double* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const bart::Table& t = table(data);
    const bart::FitOptions given = options(o, static_cast<int>(t.columns.size()));
    const bart::Grid g = grid_given(grid, given.k);
    const std::vector<int> folds = folds_given(fold, t.num_rows);
    const std::vector<double> result =
        bart::cross_validate(t, y, given, g, folds, num_folds, num_threads, share_done(progress, user));
    std::copy(result.begin(), result.end(), out);
  });
}

bart_status bart_permutation_test(const bart_table* data, const double* y, const bart_options* o, const int32_t* columns, int32_t num_columns,
                                  int32_t num_permutations, int32_t num_threads, bart_progress progress, void* user, double* fit,
                                  double* permuted_fits, double* p_value) {
  return guarded([&] {
    require(num_columns >= 0 && (num_columns == 0 || columns != nullptr), "the columns to permute are missing");
    const bart::Table& t = table(data);
    const bart::PermutationTest test =
        bart::permutation_test(t, y, options(o, static_cast<int>(t.columns.size())), std::vector<int>(columns, columns + num_columns), num_permutations, num_threads,
                               share_done(progress, user));
    if (fit != nullptr) {
      *fit = test.fit;
    }
    if (permuted_fits != nullptr) {
      std::copy(test.permuted_fits.begin(), test.permuted_fits.end(), permuted_fits);
    }
    if (p_value != nullptr) {
      *p_value = test.p_value;
    }
  });
}

bart_status bart_count_features(const bart_table* data, const bart_options* o, int32_t* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const bart::Table& t = table(data);
    *out = static_cast<int32_t>(bart::features_of(t, options(o, static_cast<int>(t.columns.size()))).size());
  });
}

bart_status bart_select_variables(const bart_table* data, const double* y, const bart_options* o, int32_t num_replicates,
                                  int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads, bart_progress progress,
                                  void* user, double* inclusion, int32_t* chosen) {
  return guarded([&] {
    const bart::Table& t = table(data);
    const bart::SelectedVariables s = bart::select_variables(t, y, options(o, static_cast<int>(t.columns.size())), num_replicates, num_permutations, num_trees,
                                                             alpha, num_threads, share_done(progress, user));
    if (inclusion != nullptr) {
      std::copy(s.inclusion.begin(), s.inclusion.end(), inclusion);
    }
    if (chosen != nullptr) {
      std::fill_n(chosen, 3 * s.features.size(), 0);
      for (int rule = 0; rule < 3; rule++) {
        for (int j : s.chosen[rule]) {
          chosen[rule * s.features.size() + j] = 1;
        }
      }
    }
  });
}


bart_status bart_tree_shapes(const bart_model* model, int32_t* depths, int32_t* num_nodes) {
  return guarded([&] {
    const bart::BartModel& m = checked(model, depths != nullptr ? static_cast<const void*>(depths) : num_nodes);
    std::vector<int> d(static_cast<std::size_t>(m.num_samples()) * m.num_trees()), n(d.size());
    m.tree_shapes(d.data(), n.data());
    if (depths != nullptr) {
      std::copy(d.begin(), d.end(), depths);
    }
    if (num_nodes != nullptr) {
      std::copy(n.begin(), n.end(), num_nodes);
    }
  });
}

int32_t bart_num_iterations(const bart_model* m) { return m == nullptr ? 0 : m->model.num_iterations(); }
int32_t bart_num_chains(const bart_model* m) { return m == nullptr ? 0 : m->model.num_chains(); }
int32_t bart_num_burn_in(const bart_model* m) { return m == nullptr ? 0 : m->model.num_burn_in(); }

bart_status bart_sigsq_record(const bart_model* model, double* out) {
  return guarded([&] { checked(model, out).sigsq_record(out); });
}

bart_status bart_acceptance_record(const bart_model* model, double* out) {
  return guarded([&] { checked(model, out).acceptance_record(out); });
}

namespace {
// Every name with a 0 byte after it, as bart_feature_names_of()
void give_names(const std::vector<std::string>& given, char* names, size_t* size) {
  require(size != nullptr, "there is nowhere to put the size");
  std::string all;
  for (const std::string& name : given) {
    all += name;
    all.push_back('\0');
  }
  require(names == nullptr || *size >= all.size(), "the buffer is too small");
  if (names != nullptr) {
    std::copy(all.begin(), all.end(), names);
  }
  *size = all.size();
}
}  // namespace

bart_status bart_feature_names_of(const bart_table* data, const bart_options* o, char* names, size_t* size) {
  return guarded([&] {
    const bart::Table& t = table(data);
    give_names(bart::features_of(t, options(o, static_cast<int>(t.columns.size()))), names, size);
  });
}

bart_status bart_replicate_inclusion(const bart_table* data, const double* y, const bart_options* o, int32_t num_replicates, int32_t count_trees,
                                     int32_t num_threads, bart_progress progress, void* user, double* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const bart::Table& t = table(data);
    const std::vector<double> r = bart::replicate_inclusion(t, y, options(o, static_cast<int>(t.columns.size())), num_replicates, count_trees != 0,
                                                            num_threads, share_done(progress, user));
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_replicate_interactions(const bart_table* data, const double* y, const bart_options* o, int32_t num_replicates, int32_t num_threads,
                                        bart_progress progress, void* user, double* mean, double* sd) {
  return guarded([&] {
    require(mean != nullptr && sd != nullptr, "there is nowhere to put the result");
    const bart::Table& t = table(data);
    const bart::Interactions r =
        bart::replicate_interactions(t, y, options(o, static_cast<int>(t.columns.size())), num_replicates, num_threads, share_done(progress, user));
    std::copy(r.mean.begin(), r.mean.end(), mean);
    std::copy(r.sd.begin(), r.sd.end(), sd);
  });
}

bart_status bart_rmse_by_num_trees(const bart_table* data, const double* y, const bart_options* o, const int32_t* tree_counts, int32_t num_tree_counts,
                                   int32_t num_replicates, int32_t in_sample, double holdout_share, int32_t num_threads, bart_progress progress, void* user,
                                   double* out) {
  return guarded([&] {
    require(out != nullptr && tree_counts != nullptr && num_tree_counts > 0, "there are no numbers of trees, or nowhere to put the result");
    const bart::Table& t = table(data);
    const std::vector<double> r =
        bart::rmse_by_num_trees(t, y, options(o, static_cast<int>(t.columns.size())), std::vector<int>(tree_counts, tree_counts + num_tree_counts),
                                num_replicates, in_sample != 0, holdout_share, num_threads, share_done(progress, user));
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_select_variables_with_cutoffs(const bart_table* data, const double* y, const bart_options* o, int32_t num_replicates,
                                               int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads, bart_progress progress,
                                               void* user, double* inclusion, int32_t* chosen, double* local_cutoffs, double* global_max_cutoff,
                                               double* global_se_cutoffs) {
  return guarded([&] {
    const bart::Table& t = table(data);
    const bart::SelectedVariables s = bart::select_variables(t, y, options(o, static_cast<int>(t.columns.size())), num_replicates, num_permutations,
                                                             num_trees, alpha, num_threads, share_done(progress, user));
    if (inclusion != nullptr) {
      std::copy(s.inclusion.begin(), s.inclusion.end(), inclusion);
    }
    if (chosen != nullptr) {
      std::fill_n(chosen, 3 * s.features.size(), 0);
      for (int rule = 0; rule < 3; rule++) {
        for (int j : s.chosen[rule]) {
          chosen[rule * s.features.size() + j] = 1;
        }
      }
    }
    if (local_cutoffs != nullptr) {
      std::copy(s.local_cutoff.begin(), s.local_cutoff.end(), local_cutoffs);
    }
    if (global_max_cutoff != nullptr) {
      *global_max_cutoff = s.global_max_cutoff;
    }
    if (global_se_cutoffs != nullptr) {
      std::copy(s.global_se_cutoff.begin(), s.global_se_cutoff.end(), global_se_cutoffs);
    }
  });
}

namespace {

template <class F>
bart_status make_figure(bart_figure** out, F&& build) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the figure");
    *out = nullptr;
    *out = new bart_figure{build()};
  });
}

std::vector<double> vec(const double* x, int32_t n) {
  require(x != nullptr && n > 0, "an array is missing or empty");
  return std::vector<double>(x, x + n);
}

std::vector<std::string> names_of(const char* const* names, int32_t n) {
  require(names != nullptr && n > 0, "there are no names");
  std::vector<std::string> out;
  for (int32_t i = 0; i < n; i++) {
    require(names[i] != nullptr, "a name is missing");
    out.push_back(names[i]);
  }
  return out;
}

const bart::plot::Figure& figure_of(const bart_figure* f) {
  require(f != nullptr, "there is no figure");
  return f->figure;
}

}  // namespace

void bart_figure_free(bart_figure* figure) { delete figure; }

bart_status bart_figure_render(const bart_figure* figure, int32_t width, int32_t height, double scale, uint8_t* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the pixels");
    const std::vector<std::uint8_t> pixels = figure_of(figure).render(width, height, scale);
    std::copy(pixels.begin(), pixels.end(), out);
  });
}

bart_status bart_figure_png(const bart_figure* figure, int32_t width, int32_t height, double scale, uint8_t* buffer, size_t* size) {
  return guarded([&] {
    require(size != nullptr, "there is nowhere to put the size");
    const std::vector<std::uint8_t> bytes = figure_of(figure).png(width, height, scale);
    require(buffer == nullptr || *size >= bytes.size(), "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(bytes.begin(), bytes.end(), buffer);
    }
    *size = bytes.size();
  });
}

bart_status bart_figure_json(const bart_figure* figure, char* buffer, size_t* size) {
  return guarded([&] {
    require(size != nullptr, "there is nowhere to put the size");
    const std::string json = figure_of(figure).to_json();
    require(buffer == nullptr || *size >= json.size() + 1, "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(json.begin(), json.end(), buffer);
      buffer[json.size()] = '\0';
    }
    *size = json.size() + 1;
  });
}

bart_status bart_png_of(const uint8_t* rgba, int32_t width, int32_t height, uint8_t* buffer, size_t* size) {
  return guarded([&] {
    require(size != nullptr && width > 0 && height > 0, "there is nowhere to put the size, or no pixels");
    const std::vector<std::uint8_t> bytes = bart::plot::png_of(rgba, width, height);
    require(buffer == nullptr || *size >= bytes.size(), "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(bytes.begin(), bytes.end(), buffer);
    }
    *size = bytes.size();
  });
}

bart_status bart_plot_residuals_qq(const double* residuals, int32_t n, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::residuals_qq(vec(residuals, n)); });
}

bart_status bart_plot_residuals_vs(const double* x, const double* residuals, int32_t n, int32_t x_is_fitted, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::residuals_vs(vec(x, n), vec(residuals, n), x_is_fitted != 0); });
}

bart_status bart_plot_sigsqs(const bart_model* model, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::sigsq_trace(checked(model, out)); });
}

bart_status bart_plot_acceptance(const bart_model* model, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::acceptance(checked(model, out)); });
}

bart_status bart_plot_tree_num_nodes(const bart_model* model, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::tree_num_nodes(checked(model, out)); });
}

bart_status bart_plot_tree_depths(const bart_model* model, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::tree_depths(checked(model, out)); });
}

bart_status bart_plot_y_vs_yhat(const double* y, const double* y_hat, const double* lower, const double* upper, int32_t n, int32_t intervals,
                                double conf_level, int32_t in_sample, bart_figure** out) {
  return make_figure(out, [&] {
    return bart::plot::y_vs_yhat(vec(y, n), vec(y_hat, n), intervals == 0 ? std::vector<double>() : vec(lower, n),
                                 intervals == 0 ? std::vector<double>() : vec(upper, n), intervals, conf_level, in_sample != 0);
  });
}

bart_status bart_plot_sigsq_histogram(const bart_model* model, double conf_level, int32_t sigma, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::sigsq_histogram(checked(model, out), conf_level, sigma != 0); });
}

bart_status bart_plot_var_importance(const char* const* features, const double* mean, const double* sd, int32_t num_features, int32_t num_replicates,
                                     int32_t num_plot, bart_figure** out) {
  return make_figure(out, [&] {
    return bart::plot::var_importance(names_of(features, num_features), vec(mean, num_features), vec(sd, num_features), num_replicates, num_plot);
  });
}

bart_status bart_plot_interactions(const char* const* features, const double* mean, const double* sd, int32_t num_features, int32_t num_replicates,
                                   int32_t num_plot, bart_figure** out) {
  return make_figure(out, [&] {
    const int32_t size = num_features * num_features;
    return bart::plot::interactions(names_of(features, num_features), {vec(mean, size), vec(sd, size)}, num_replicates, num_plot);
  });
}

bart_status bart_plot_partial_dependence(const double* values, int32_t num_values, const double* averages, int32_t num_samples, double conf_level,
                                         const char* feature, int32_t classification, bart_figure** out) {
  return make_figure(out, [&] {
    require(feature != nullptr && num_samples > 0, "there is no feature, or no sample");
    return bart::plot::partial_dependence(vec(values, num_values), vec(averages, num_values * num_samples), num_samples, conf_level, feature,
                                          classification != 0);
  });
}

bart_status bart_plot_rmse_by_num_trees(const int32_t* tree_counts, int32_t num_tree_counts, const double* rmses, int32_t num_replicates, int32_t in_sample,
                                        bart_figure** out) {
  return make_figure(out, [&] {
    require(tree_counts != nullptr && num_tree_counts > 0 && num_replicates > 0, "there are no numbers of trees or no replicates");
    return bart::plot::rmse_by_num_trees(std::vector<int>(tree_counts, tree_counts + num_tree_counts), vec(rmses, num_tree_counts * num_replicates), num_replicates,
                                         in_sample != 0);
  });
}

bart_status bart_plot_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value, int32_t classification,
                                       int32_t num_rows, const char* title, bart_figure** out) {
  return make_figure(out, [&] {
    bart::PermutationTest test;
    test.fit = fit;
    test.permuted_fits = vec(permuted_fits, num_permutations);
    test.p_value = p_value;
    return bart::plot::permutation_test(test, classification != 0, num_rows, title == nullptr ? "" : title);
  });
}

bart_status bart_plot_variable_selection(const char* const* features, int32_t num_features, const double* inclusion, const int32_t* chosen,
                                         const double* local_cutoffs, double global_max_cutoff, const double* global_se_cutoffs, int32_t num_plot,
                                         bart_figure** out) {
  return make_figure(out, [&] {
    require(chosen != nullptr, "there are no choices");
    bart::SelectedVariables s;
    s.features = names_of(features, num_features);
    s.inclusion = vec(inclusion, num_features);
    s.local_cutoff = vec(local_cutoffs, num_features);
    s.global_se_cutoff = vec(global_se_cutoffs, num_features);
    s.global_max_cutoff = global_max_cutoff;
    for (int rule = 0; rule < 3; rule++) {
      for (int32_t j = 0; j < num_features; j++) {
        if (chosen[rule * num_features + j] != 0) {
          s.chosen[rule].push_back(j);
        }
      }
    }
    return bart::plot::variable_selection(s, num_plot);
  });
}

bart_status bart_print_tree_illustrations(const bart_model* model, const char* directory, bart_progress progress, void* user) {
  return guarded([&] { bart::plot::print_tree_illustrations(checked(model, model), directory == nullptr ? "." : directory, share_done(progress, user)); });
}

bart_status bart_tree_illustration(const bart_model* model, int32_t sample, uint8_t* buffer, size_t* size) {
  return guarded([&] {
    const std::vector<std::uint8_t> png = bart::plot::tree_illustration(checked(model, size), sample);
    put_bytes(png, buffer, size);
  });
}

bart_status bart_tree_layout_json(const bart_model* model, int32_t sample, char* buffer, size_t* size) {
  return guarded([&] { put_text(bart::plot::tree_layout(checked(model, size), sample).to_json(), buffer, size); });
}

bart_status bart_tree_illustrations_message(const bart_model* model, char* buffer, size_t* size) {
  return guarded([&] { put_text(bart::plot::tree_illustrations_message(checked(model, size)), buffer, size); });
}

bart_status bart_shapiro_wilk(const double* x, int32_t n, double* w, double* p_value) {
  return guarded([&] {
    const bart::plot::ShapiroWilk sw = bart::plot::shapiro_wilk(vec(x, n));
    if (w != nullptr) {
      *w = sw.w;
    }
    if (p_value != nullptr) {
      *p_value = sw.p_value;
    }
  });
}

// ---- Models built on the existing fits --------------------------------------------------------------------------------------------

void bart_wrapper_options_default(bart_wrapper_options* o, size_t size) {
  if (o != nullptr) {
    bart_wrapper_options all = wrapper_defaults();
    all.size = std::min(size, sizeof all);
    std::memset(o, 0, size);
    std::memcpy(o, &all, all.size);
  }
}

static bart::CausalFitOptions causal_options(const bart::Table& t, const bart_options* o, const bart_wrapper_options* wo) {
  const bart_wrapper_options w = wrapper_given(wo);
  auto options = wrapper_fit_options<bart::CausalFitOptions>(o, w, static_cast<int>(t.columns.size()));
  options.binary = w.binary != 0;
  require(w.propensity >= 0 && w.propensity <= 2, "propensity must be BART_PROPENSITY_NONE, _ESTIMATED or _GIVEN");
  options.propensity = static_cast<bart::Propensity>(w.propensity);
  if (w.propensity == BART_PROPENSITY_GIVEN) {
    require(w.propensity_scores != nullptr, "the propensity scores are missing");
    options.propensity_scores.assign(w.propensity_scores, w.propensity_scores + t.num_rows);
  }
  options.overlap_chisq = w.overlap_chisq != 0;
  options.overlap_cut = w.overlap_cut;
  options.exclude_flagged = w.exclude_flagged != 0;
  options.event_level = w.event_level != nullptr ? w.event_level : "";
  options.sparse_covariates_only = w.sparse_covariates_only != 0;
  return options;
}

bart_status bart_fit_causal(const bart_table* covariates, const double* treatment, const double* y, const bart_options* o,
                            const bart_wrapper_options* wo, int32_t num_threads, bart_progress progress, void* user, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(covariates);
    const auto options = causal_options(t, o, wo);
    *out = new bart_wrapper{bart::WrapperModel::fit_causal(t, treatment, y, options, num_threads, share_done(progress, user))};
  });
}

static bart::EventFitOptions event_options(const bart::Table& t, const bart_options* o, const bart_wrapper_options* wo) {
  const bart_wrapper_options w = wrapper_given(wo);
  auto options = wrapper_fit_options<bart::EventFitOptions>(o, w, static_cast<int>(t.columns.size()));
  options.num_time_points = w.num_time_points;
  return options;
}

bart_status bart_fit_events(const bart_table* covariates, const double* time, const int32_t* event, const bart_options* o,
                            const bart_wrapper_options* wo, int32_t num_threads, bart_progress progress, void* user, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(covariates);
    const auto options = event_options(t, o, wo);
    *out = new bart_wrapper{bart::WrapperModel::fit_events(t, time, event, options, num_threads, share_done(progress, user))};
  });
}

bart_status bart_fit_recurrent(const bart_table* covariates, const int32_t* offsets, const double* event_times, const double* end_time,
                               const bart_options* o, const bart_wrapper_options* wo, int32_t num_threads, bart_progress progress, void* user,
                               bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(covariates);
    const auto options = event_options(t, o, wo);
    bart::EventHistories h;
    h.offsets = offsets;
    h.event_times = event_times;
    h.end_time = end_time;
    *out = new bart_wrapper{bart::WrapperModel::fit_recurrent(t, h, options, num_threads, share_done(progress, user))};
  });
}

static bart::HurdleFitOptions hurdle_options(const bart::Table& t, const bart_options* o, const bart_wrapper_options* wo) {
  const bart_wrapper_options w = wrapper_given(wo);
  auto options = wrapper_fit_options<bart::HurdleFitOptions>(o, w, static_cast<int>(t.columns.size()));
  options.log_transform = w.log_transform != 0;
  return options;
}

bart_status bart_fit_hurdle(const bart_table* covariates, const double* y, const bart_options* o, const bart_wrapper_options* wo,
                            int32_t num_threads, bart_progress progress, void* user, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(covariates);
    const auto options = hurdle_options(t, o, wo);
    *out = new bart_wrapper{bart::WrapperModel::fit_hurdle(t, y, options, num_threads, share_done(progress, user))};
  });
}

static bart::CountFitOptions count_options(const bart::Table& t, const bart_options* o, const bart_wrapper_options* wo) {
  const bart_wrapper_options w = wrapper_given(wo);
  auto options = wrapper_fit_options<bart::CountFitOptions>(o, w, static_cast<int>(t.columns.size()));
  options.negative_binomial = w.negative_binomial != 0;
  if (w.exposure != nullptr) {
    options.exposure.assign(w.exposure, w.exposure + t.num_rows);
  }
  options.prior_sd = w.prior_sd;
  options.dispersion_prior_a = w.dispersion_prior[0];
  options.dispersion_prior_b = w.dispersion_prior[1];
  return options;
}

bart_status bart_fit_count(const bart_table* covariates, const double* y, const bart_options* o, const bart_wrapper_options* wo, int32_t num_threads,
                           bart_progress progress, void* user, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(covariates);
    const auto options = count_options(t, o, wo);
    *out = new bart_wrapper{bart::WrapperModel::fit_count(t, y, options, num_threads, share_done(progress, user))};
  });
}

void bart_wrapper_free(bart_wrapper* model) { delete model; }

bart_status bart_wrapper_serialize(const bart_wrapper* model, unsigned char* buffer, size_t* size) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked_wrapper(model, size).serialize();
    require(buffer == nullptr || *size >= bytes.size(), "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(bytes.begin(), bytes.end(), buffer);
    }
    *size = bytes.size();
  });
}

bart_status bart_wrapper_deserialize(const unsigned char* buffer, size_t size, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_wrapper{bart::WrapperModel::deserialize(buffer, size)};
  });
}

bart_status bart_wrapper_save(const bart_wrapper* model, const char* path) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked_wrapper(model, path).serialize();
    const File file(std::fopen(path, "wb"), std::fclose);
    if (!file || std::fwrite(bytes.data(), 1, bytes.size(), file.get()) != bytes.size() || std::fflush(file.get()) != 0) {
      throw std::runtime_error(std::string("cannot write the file ") + path);
    }
  });
}

bart_status bart_wrapper_load(const char* path, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const std::vector<unsigned char> bytes = read_whole_file(path);
    *out = new bart_wrapper{bart::WrapperModel::deserialize(bytes.data(), bytes.size())};
  });
}

bart_status bart_kind_of(const unsigned char* buffer, size_t size, int32_t* kind) {
  return guarded([&] {
    require(kind != nullptr, "there is nowhere to put the kind");
    *kind = bart::model_kind_of(buffer, size);
  });
}

bart_status bart_kind_of_file(const char* path, int32_t* kind) {
  return guarded([&] {
    require(kind != nullptr, "there is nowhere to put the kind");
    const std::vector<unsigned char> bytes = read_whole_file(path);
    *kind = bart::model_kind_of(bytes.data(), bytes.size());
  });
}

const char* bart_kind_name(int32_t kind) {
  switch (kind) {
    case BART_KIND_REGRESSION: return "regression";
    case BART_KIND_CLASSIFICATION: return "classification";
    case BART_KIND_CAUSAL: return "causal";
    case BART_KIND_SURVIVAL: return "survival";
    case BART_KIND_COMPETING_RISKS: return "competing_risks";
    case BART_KIND_RECURRENT: return "recurrent";
    case BART_KIND_HURDLE: return "hurdle";
    case BART_KIND_MULTICLASS_SEQUENTIAL: return "multiclass_sequential";
    case BART_KIND_MULTICLASS_PROBIT_INDEPENDENT: return "multiclass_probit_independent";
    case BART_KIND_MULTICLASS_PROBIT: return "multiclass_probit";
    case BART_KIND_MULTICLASS_LOGIT: return "multiclass_logit";
    case BART_KIND_COUNT: return "count";
    case BART_KIND_LINEAR_PART: return "linear_part";
    case BART_KIND_RANDOM_INTERCEPTS: return "random_intercepts";
    case BART_KIND_ORDINAL: return "ordinal";
    case BART_KIND_HETEROSKEDASTIC: return "heteroskedastic";
    case BART_KIND_BCF: return "bcf";
    case BART_KIND_CENSORED: return "censored";
    case BART_KIND_LOG_RESPONSE: return "log_response";
    case BART_KIND_QUANTILE: return "quantile";
    case BART_KIND_NONPARAMETRIC_ERRORS: return "nonparametric_errors";
    default: return "unknown";
  }
}

int32_t bart_wrapper_kind(const bart_wrapper* m) { return m == nullptr ? 0 : m->model.kind(); }
int32_t bart_wrapper_use_missing_data(const bart_wrapper* m) { return m != nullptr && m->model.use_missing_data(); }
int32_t bart_wrapper_num_samples(const bart_wrapper* m) { return m == nullptr ? 0 : m->model.num_samples(); }

int32_t bart_wrapper_num_roles(const bart_wrapper* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.roles().size()); }

const char* bart_wrapper_role(const bart_wrapper* m, int32_t role) {
  static thread_local std::string name;
  if (m == nullptr || role < 0 || role >= bart_wrapper_num_roles(m)) {
    return nullptr;
  }
  name = m->model.roles()[static_cast<std::size_t>(role)];
  return name.c_str();
}

int32_t bart_wrapper_num_trees(const bart_wrapper* m, int32_t role) {
  if (m == nullptr || role < 0 || role >= bart_wrapper_num_roles(m)) {
    return 0;
  }
  return m->model.num_trees(m->model.roles()[static_cast<std::size_t>(role)]);
}

int32_t bart_wrapper_num_columns(const bart_wrapper* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.columns().size()); }

const char* bart_wrapper_column_name(const bart_wrapper* m, int32_t column) {
  return m == nullptr || column < 0 || column >= bart_wrapper_num_columns(m) ? nullptr : m->model.columns()[static_cast<std::size_t>(column)].name.c_str();
}

int32_t bart_wrapper_column_num_levels(const bart_wrapper* m, int32_t column) {
  return m == nullptr || column < 0 || column >= bart_wrapper_num_columns(m)
             ? 0
             : static_cast<int32_t>(m->model.columns()[static_cast<std::size_t>(column)].levels.size());
}

const char* bart_wrapper_column_level(const bart_wrapper* m, int32_t column, int32_t level) {
  if (level < 0 || level >= bart_wrapper_column_num_levels(m, column)) {
    return nullptr;
  }
  return m->model.columns()[static_cast<std::size_t>(column)].levels[static_cast<std::size_t>(level)].c_str();
}

int32_t bart_wrapper_num_features(const bart_wrapper* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.features().size()); }

const char* bart_wrapper_feature_name(const bart_wrapper* m, int32_t feature) {
  return m == nullptr || feature < 0 || feature >= bart_wrapper_num_features(m) ? nullptr
                                                                                 : m->model.features()[static_cast<std::size_t>(feature)].c_str();
}

const char* bart_wrapper_event_level(const bart_wrapper* m) {
  return m == nullptr || m->model.event_level().empty() ? nullptr : m->model.event_level().c_str();
}

bart_status bart_wrapper_summary(const bart_wrapper* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).summary(), out);
  });
}

bart_status bart_wrapper_summary_text(const bart_wrapper* model, char* buffer, size_t* size) {
  return guarded([&] {
    require(model != nullptr && size != nullptr, "no model, or nowhere to put the size");
    put_text(model->model.summary_text(), buffer, size);
  });
}

bart_status bart_wrapper_fit_results(const bart_wrapper* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).fit_results(), out);
  });
}

bart_status bart_wrapper_causal_effects(const bart_wrapper* model, const bart_table* covariates, const double* propensity_scores, double conf_level,
                                        int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).causal_effects(table(covariates), propensity_scores, conf_level, num_threads), out);
  });
}

bart_status bart_wrapper_event_curves(const bart_wrapper* model, const bart_table* covariates, double horizon, double conf_level, int32_t num_threads,
                                      bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).event_curves(table(covariates), horizon, conf_level, num_threads), out);
  });
}

bart_status bart_wrapper_hazard_ratio(const bart_wrapper* model, const bart_table* rows_1, const bart_table* rows_0, int32_t event, double conf_level,
                                      int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).hazard_ratio(table(rows_1), table(rows_0), event, conf_level, num_threads), out);
  });
}

bart_status bart_wrapper_recurrent(const bart_wrapper* model, const bart_table* covariates, const int32_t* offsets, const double* event_times,
                                   const double* end_time, double conf_level, int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    bart::EventHistories h;
    h.offsets = offsets;
    h.event_times = event_times;
    h.end_time = end_time;
    put_results(checked_wrapper(model, out).recurrent(table(covariates), h, conf_level, num_threads), out);
  });
}

bart_status bart_wrapper_hurdle(const bart_wrapper* model, const bart_table* covariates, double conf_level, const int32_t* seed, int32_t keep_draws,
                                int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).hurdle(table(covariates), conf_level, seed, keep_draws != 0, num_threads), out);
  });
}

bart_status bart_wrapper_count(const bart_wrapper* model, const bart_table* covariates, const double* exposure, double conf_level, int32_t keep_draws,
                               int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_wrapper(model, out).count(table(covariates), exposure, conf_level, keep_draws != 0, num_threads), out);
  });
}

void bart_results_free(bart_results* results) { delete results; }
int32_t bart_results_count(const bart_results* r) { return r == nullptr ? 0 : static_cast<int32_t>(r->results.size()); }

const char* bart_results_name(const bart_results* r, int32_t i) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr ? nullptr : a->name.c_str();
}

int32_t bart_results_index(const bart_results* r, const char* name) {
  if (r == nullptr || name == nullptr) {
    return -1;
  }
  for (std::size_t i = 0; i < r->results.size(); i++) {
    if (r->results[i].name == name) {
      return static_cast<int32_t>(i);
    }
  }
  return -1;
}

int32_t bart_results_num_dims(const bart_results* r, int32_t i) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr ? 0 : static_cast<int32_t>(a->dim.size());
}

int64_t bart_results_dim(const bart_results* r, int32_t i, int32_t dim) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr || dim < 0 || static_cast<std::size_t>(dim) >= a->dim.size() ? 0 : a->dim[static_cast<std::size_t>(dim)];
}

int64_t bart_results_length(const bart_results* r, int32_t i) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr ? 0 : static_cast<int64_t>(a->values.size());
}

const double* bart_results_values(const bart_results* r, int32_t i) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr ? nullptr : a->values.data();
}

// ---- Multiclass classification -------------------------------------------------------------------------------------------------

bart_status bart_fit_multiclass(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes, const bart_options* o,
                                const bart_multiclass_options* mo, int32_t num_threads, bart_progress progress, void* user, bart_multiclass** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(data);
    *out = new bart_multiclass{bart::Multiclass::fit(t, y, labels_of(class_labels, num_classes),
                                                  multiclass_given(o, mo, static_cast<int>(t.columns.size())), num_threads, share_done(progress, user))};
  });
}

void bart_multiclass_options_default(bart_multiclass_options* o, size_t size) {
  if (o != nullptr) {
    bart_multiclass_options all = bart_multiclass_options();
    all.size = std::min(size, sizeof all);
    all.method = BART_MULTICLASS_PROBIT_INDEPENDENT;
    all.reference_class = -1;
    all.gamma_variance = bart::MulticlassFitOptions().gamma_variance;
    all.phi_df = bart::NaN;
    all.phi_scale = bart::NaN;
    all.num_mc = bart::MulticlassFitOptions().num_mc;
    std::memset(o, 0, size);
    std::memcpy(o, &all, all.size);
  }
}

void bart_multiclass_free(bart_multiclass* model) { delete model; }

bart_status bart_multiclass_serialize(const bart_multiclass* model, unsigned char* buffer, size_t* size) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked_multiclass(model, size).serialize();
    require(buffer == nullptr || *size >= bytes.size(), "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(bytes.begin(), bytes.end(), buffer);
    }
    *size = bytes.size();
  });
}

bart_status bart_multiclass_deserialize(const unsigned char* buffer, size_t size, bart_multiclass** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_multiclass{bart::Multiclass::deserialize(buffer, size)};
  });
}

bart_status bart_multiclass_save(const bart_multiclass* model, const char* path) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked_multiclass(model, path).serialize();
    const File file(std::fopen(path, "wb"), std::fclose);
    if (!file || std::fwrite(bytes.data(), 1, bytes.size(), file.get()) != bytes.size() || std::fflush(file.get()) != 0) {
      throw std::runtime_error(std::string("cannot write the file ") + path);
    }
  });
}

bart_status bart_multiclass_load(const char* path, bart_multiclass** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const std::vector<unsigned char> bytes = read_whole_file(path);
    *out = new bart_multiclass{bart::Multiclass::deserialize(bytes.data(), bytes.size())};
  });
}

int32_t bart_multiclass_kind(const bart_multiclass* m) { return m == nullptr ? 0 : m->model.kind(); }
int32_t bart_multiclass_method(const bart_multiclass* m) { return m == nullptr ? -1 : static_cast<int32_t>(m->model.method()); }
int32_t bart_multiclass_num_classes(const bart_multiclass* m) { return m == nullptr ? 0 : m->model.num_classes(); }

const char* bart_multiclass_class_label(const bart_multiclass* m, int32_t k) {
  return m == nullptr || k < 0 || k >= m->model.num_classes() ? nullptr : m->model.class_labels()[static_cast<std::size_t>(k)].c_str();
}

int32_t bart_multiclass_num_samples(const bart_multiclass* m) { return m == nullptr ? 0 : m->model.num_samples(); }
int32_t bart_multiclass_num_trees(const bart_multiclass* m) { return m == nullptr ? 0 : m->model.num_trees(); }
int32_t bart_multiclass_reference_class(const bart_multiclass* m) { return m == nullptr ? -1 : m->model.reference_class(); }

int32_t bart_multiclass_class_order(const bart_multiclass* m, int32_t* out) {
  if (m == nullptr) {
    return 0;
  }
  const std::vector<int> order = m->model.class_order();
  if (out != nullptr) {
    std::copy(order.begin(), order.end(), out);
  }
  return static_cast<int32_t>(order.size());
}

int32_t bart_multiclass_num_columns(const bart_multiclass* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.columns().size()); }

const char* bart_multiclass_column_name(const bart_multiclass* m, int32_t column) {
  return m == nullptr || column < 0 || column >= bart_multiclass_num_columns(m) ? nullptr
                                                                                : m->model.columns()[static_cast<std::size_t>(column)].name.c_str();
}

int32_t bart_multiclass_column_num_levels(const bart_multiclass* m, int32_t column) {
  return m == nullptr || column < 0 || column >= bart_multiclass_num_columns(m)
             ? 0
             : static_cast<int32_t>(m->model.columns()[static_cast<std::size_t>(column)].levels.size());
}

const char* bart_multiclass_column_level(const bart_multiclass* m, int32_t column, int32_t level) {
  if (level < 0 || level >= bart_multiclass_column_num_levels(m, column)) {
    return nullptr;
  }
  return m->model.columns()[static_cast<std::size_t>(column)].levels[static_cast<std::size_t>(level)].c_str();
}

int32_t bart_multiclass_num_features(const bart_multiclass* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.features().size()); }

const char* bart_multiclass_feature_name(const bart_multiclass* m, int32_t feature) {
  return m == nullptr || feature < 0 || feature >= bart_multiclass_num_features(m) ? nullptr
                                                                                     : m->model.features()[static_cast<std::size_t>(feature)].c_str();
}

bart_status bart_multiclass_probabilities(const bart_multiclass* model, const bart_table* data, int32_t num_threads, double* mean, double* draws) {
  return guarded([&] { checked_multiclass(model, mean != nullptr ? static_cast<const void*>(mean) : draws).probabilities(table(data), num_threads, mean, draws); });
}

bart_status bart_multiclass_credible_intervals(const bart_multiclass* model, const bart_table* data, double conf_level, int32_t num_threads,
                                               double* intervals) {
  return guarded([&] { checked_multiclass(model, intervals).credible_intervals(table(data), conf_level, num_threads, intervals); });
}

bart_status bart_multiclass_fit_results(const bart_multiclass* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_multiclass(model, out).fit_results(), out);
  });
}

bart_status bart_multiclass_errors(const int32_t* y, const double* prob, int32_t num_rows, int32_t num_classes, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the result");
    put_results(bart::Multiclass::errors(y, prob, num_rows, num_classes), out);
  });
}

bart_status bart_multiclass_summary(const bart_multiclass* model, char* buffer, size_t* size) {
  return guarded([&] {
    require(model != nullptr && size != nullptr, "no model, or nowhere to put the size");
    put_text(model->model.summary(BART_VERSION), buffer, size);
  });
}

bart_status bart_multiclass_covariances(const bart_multiclass* model, double* out) {
  return guarded([&] {
    const std::vector<double> c = checked_multiclass(model, out).covariances();
    require(!c.empty(), "only the probit method has covariances");
    std::copy(c.begin(), c.end(), out);
  });
}

// ---- Convergence diagnostics ----------------------------------------------------------------------------------------------------

bart_status bart_convergence_diagnostics(const bart_model* model, const bart_table* training, int32_t num_rows, const int32_t* rows,
                                         double rhat_threshold, double geweke_frac1, double geweke_frac2, double geweke_z_threshold,
                                         int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    const bart::BartModel& m = checked(model, out);
    const bart::ConvergenceOptions o = convergence_given(num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold);
    put_results(m.convergence_diagnostics(training == nullptr ? nullptr : &training->table, o, num_threads), out);
  });
}

bart_status bart_convergence_text(const bart_results* diagnostics, int32_t max_rows_shown, char* buffer, size_t* size) {
  return guarded([&] {
    require(diagnostics != nullptr && size != nullptr, "no diagnostics, or nowhere to put the size");
    const std::string text = bart::BartModel::convergence_text(diagnostics->results, max_rows_shown);
    require(buffer == nullptr || *size >= text.size() + 1, "the buffer is too small");
    if (buffer != nullptr) {
      std::copy(text.begin(), text.end(), buffer);
      buffer[text.size()] = '\0';
    }
    *size = text.size() + 1;
  });
}

bart_status bart_ols_residuals(const bart_table* data, const double* y, double* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const std::vector<double> r = bart::ols_residuals_of(table(data), y);
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_linearity_test(const bart_table* data, const double* y, const bart_options* o, int32_t num_permutations, int32_t stop_after,
                                int32_t num_threads, bart_progress progress, void* user, double* fit, double* permuted_fits, int32_t* num_done,
                                double* p_value) {
  return guarded([&] {
    const bart::Table& t = table(data);
    const bart::PermutationTest test =
        bart::linearity_test(t, y, options(o, static_cast<int>(t.columns.size())), num_permutations, num_threads, share_done(progress, user), stop_after);
    if (fit != nullptr) {
      *fit = test.fit;
    }
    if (permuted_fits != nullptr) {
      std::copy(test.permuted_fits.begin(), test.permuted_fits.end(), permuted_fits);
    }
    if (num_done != nullptr) {
      *num_done = static_cast<int32_t>(test.permuted_fits.size());
    }
    if (p_value != nullptr) {
      *p_value = test.p_value;
    }
  });
}

bart_status bart_permutation_stop_after(double stop_alpha, int32_t num_permutations, int32_t* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    *out = bart::permutation_stop_after(stop_alpha, num_permutations);
  });
}

bart_status bart_permutation_test_ex(const bart_table* data, const double* y, const bart_options* o, const int32_t* columns, int32_t num_columns,
                                     int32_t num_permutations, int32_t stop_after, int32_t num_threads, bart_progress progress, void* user,
                                     double* fit, double* permuted_fits, int32_t* num_done, double* p_value) {
  return guarded([&] {
    require(num_columns >= 0 && (num_columns == 0 || columns != nullptr), "the columns to permute are missing");
    const bart::Table& t = table(data);
    const bart::PermutationTest test =
        bart::permutation_test(t, y, options(o, static_cast<int>(t.columns.size())), std::vector<int>(columns, columns + num_columns), num_permutations,
                               num_threads, share_done(progress, user), stop_after);
    if (fit != nullptr) {
      *fit = test.fit;
    }
    if (permuted_fits != nullptr) {
      std::copy(test.permuted_fits.begin(), test.permuted_fits.end(), permuted_fits);
    }
    if (num_done != nullptr) {
      *num_done = static_cast<int32_t>(test.permuted_fits.size());
    }
    if (p_value != nullptr) {
      *p_value = test.p_value;
    }
  });
}

bart_status bart_model_matrix(const bart_table* data, const bart_options* o, double* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const bart::Table& t = table(data);
    const bart_options d = defaults();
    const std::vector<double> x = bart::model_matrix_of(t, options(o == nullptr ? &d : o, static_cast<int>(t.columns.size())));
    std::copy(x.begin(), x.end(), out);
  });
}

bart_status bart_leaves(const bart_model* model, const bart_table* data, int32_t* out) {
  return guarded([&] { checked(model, out).leaves(table(data), out); });
}

bart_status bart_same_leaf(const bart_model* model, const bart_table* training, const bart_table* new_data, uint8_t* out) {
  return guarded([&] { checked(model, out).same_leaf(table(training), new_data == nullptr ? nullptr : &new_data->table, out); });
}

bart_status bart_projection_weights(const bart_model* model, const bart_table* training, const bart_table* new_data, int32_t num_threads,
                                    double* out) {
  return guarded([&] {
    checked(model, out).projection_weights(table(training), new_data == nullptr ? nullptr : &new_data->table, num_threads, out);
  });
}

bart_status bart_node_table(const bart_model* model, const bart_table* training, int32_t sample, bart_results** out) {
  return guarded([&] {
    clear(out);
    bart::NodeTable n = checked(model, out).node_table(training == nullptr ? nullptr : &training->table, sample);
    const int rows = static_cast<int>(n.tree.size());
    bart::Results r;
    const auto add = [&](const char* name, std::vector<double>& values) { r.push_back({name, std::move(values), {rows}}); };
    add("tree", n.tree);
    add("node", n.node);
    add("depth", n.depth);
    add("is_leaf", n.is_leaf);
    add("left", n.left);
    add("split_feature", n.split_feature);
    add("split_value", n.split_value);
    add("missing_right", n.missing_right);
    add("leaf_value", n.leaf_value);
    add("num_records", n.num_records);
    add("y_avg", n.y_avg);
    add("posterior_mean", n.posterior_mean);
    add("posterior_variance", n.posterior_variance);
    put_results(std::move(r), out);
  });
}

bart_status bart_fit_messages(const bart_table* data, const bart_options* o, const char* target_level, int32_t integer_response, char* buffer, size_t* size) {
  return guarded([&] {
    const bart::Table& t = table(data);
    give_text(bart::fit_messages(t, options(o, static_cast<int>(t.columns.size())), target_level == nullptr ? "1" : target_level, integer_response != 0), buffer, size);
  });
}

bart_status bart_permutations_warning(int32_t num_permutations, double alpha, char* buffer, size_t* size) {
  return guarded([&] { give_text(bart::permutations_warning(num_permutations, alpha), buffer, size); });
}

bart_status bart_new_data_warning(const bart_model* model, const bart_table* data, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked(model, size).new_data_warning(table(data)), buffer, size); });
}

bart_status bart_wrapper_new_data_warning(const bart_wrapper* model, const bart_table* covariates, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_wrapper(model, size).new_data_warning(table(covariates)), buffer, size); });
}

bart_status bart_multiclass_new_data_warning(const bart_multiclass* model, const bart_table* data, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_multiclass(model, size).new_data_warning(table(data)), buffer, size); });
}

bart_status bart_multiclass_fit_messages(int32_t num_classes, const bart_multiclass_options* mo, char* buffer, size_t* size) {
  return guarded([&] {
    const bart_options o = defaults();
    give_text(bart::multiclass_fit_messages(num_classes, multiclass_given(&o, mo, 0)), buffer, size);
  });
}

bart_status bart_k_fold_cv(const bart_table* data, const double* y, const bart_options* o, const bart_grid* grid, const int32_t* fold, int32_t num_folds,
                           int32_t loss, double prob_rule, int32_t num_threads, bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const bart::Table& t = table(data);
    const bart::FitOptions given = options(o, static_cast<int>(t.columns.size()));
    put_results(bart::k_fold_cv(t, y, given, grid_given(grid, given.k), folds_given(fold, t.num_rows), num_folds,
                                loss_given(loss), prob_rule, num_threads, share_done(progress, user)), out);
  });
}

void bart_cv_options_default(bart_cv_options* o, size_t size) {
  if (o != nullptr) {
    const bart::CvOptions d;
    bart_cv_options all = bart_cv_options();
    all.size = std::min(size, sizeof all);
    all.num_folds = d.num_folds;
    all.prob_rule = d.prob_rule;
    all.cv_chain_share = d.cv_chain_share;
    all.share_models = d.share_models;
    std::memset(o, 0, size);
    std::memcpy(o, &all, all.size);
  }
}

bart_status bart_fit_cv(const bart_table* data, const double* y, const bart_options* o, const bart_cv_options* cv_options, int32_t num_threads,
                        bart_progress progress, void* user, bart_model** out, bart_results** stats) {
  return guarded([&] {
    clear(stats);
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(data);
    bart::CvModel m = bart::fit_cv(t, y, options(o, static_cast<int>(t.columns.size())), cv_given(cv_options, t.num_rows), num_threads, share_done(progress, user));
    auto model = std::make_unique<bart_model>(bart_model{std::move(m.model)});
    if (stats != nullptr) {
      put_results(std::move(m.stats), stats);
    }
    *out = model.release();
  });
}

bart_status bart_cv_messages(const bart_options* o, const bart_cv_options* cv_options, const bart_results* stats, char* buffer, size_t* size) {
  return guarded([&] {
    const bart::FitOptions given = options(o, 0);
    const bart::CvOptions cv = cv_given(cv_options, 0);
    give_text(stats == nullptr ? bart::cv_try_messages(given, cv) : bart::cv_win_message(given, cv, stats->results), buffer, size);
  });
}

bart_status bart_fit_multiclass_cv(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes, const bart_options* o,
                                   const bart_multiclass_options* mo, const bart_cv_options* cv_options, int32_t num_threads, bart_progress progress,
                                   void* user, bart_multiclass** out, bart_results** stats) {
  return guarded([&] {
    clear(stats);
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(data);
    bart::MulticlassCvModel m = bart::fit_multiclass_cv(t, y, labels_of(class_labels, num_classes), multiclass_given(o, mo, static_cast<int>(t.columns.size())),
                                                        cv_given(cv_options, t.num_rows), num_threads, share_done(progress, user));
    auto model = std::make_unique<bart_multiclass>(bart_multiclass{std::move(m.model)});
    if (stats != nullptr) {
      put_results(std::move(m.stats), stats);
    }
    *out = model.release();
  });
}

bart_status bart_multiclass_cv_messages(const bart_options* o, const bart_multiclass_options* mo, const bart_cv_options* cv_options, const bart_results* stats,
                                        char* buffer, size_t* size) {
  return guarded([&] {
    give_text(bart::multiclass_cv_message(multiclass_given(o, mo, 0), cv_given(cv_options, 0), stats == nullptr ? nullptr : &stats->results), buffer, size);
  });
}

bart_status bart_select_variables_cv(const bart_table* data, const double* y, const bart_options* o, const int32_t* fold, int32_t num_folds,
                                     int32_t num_replicates, int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_trees_final,
                                     double prob_rule, int32_t num_threads, bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const bart::Table& t = table(data);
    bart::SelectionCvOptions s;
    s.folds = folds_given(fold, t.num_rows);
    s.num_folds = num_folds;
    s.num_replicates = num_replicates;
    s.num_permutations = num_permutations;
    s.num_trees = num_trees;
    s.num_trees_final = num_trees_final;
    s.alpha = alpha;
    s.prob_rule = prob_rule;
    put_results(bart::select_variables_cv(t, y, options(o, static_cast<int>(t.columns.size())), s, num_threads, share_done(progress, user)), out);
  });
}

bart_status bart_inclusion_counts(const bart_model* model, int32_t count_trees, int32_t* out) {
  return guarded([&] { checked(model, out).inclusion_counts(count_trees != 0, out); });
}

bart_status bart_inclusion_shares(const bart_model* model, int32_t count_trees, double* out) {
  return guarded([&] {
    const std::vector<double> r = checked(model, out).inclusion_shares(count_trees != 0);
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_split_probabilities(const bart_model* model, double* out) {
  return guarded([&] {
    const std::vector<double>& r = checked(model, out).split_probabilities();
    require(!r.empty(), "the model has no split probabilities: it was built with sparse = 0, or loaded from a file, which does not keep them");
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_split_concentrations(const bart_model* model, double* out) {
  return guarded([&] {
    const std::vector<double>& r = checked(model, out).split_concentrations();
    require(!r.empty(), "the model has no split probabilities: it was built with sparse = 0, or loaded from a file, which does not keep them");
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_scaled_projection_weights(const bart_model* model, const bart_table* training, const double* y, const bart_table* new_data,
                                           int32_t num_threads, double* out) {
  return guarded([&] {
    checked(model, out).scaled_projection_weights(table(training), y, new_data == nullptr ? nullptr : &new_data->table, num_threads, out);
  });
}

bart_status bart_multiclass_convergence_diagnostics(const bart_multiclass* model, const bart_table* training, int32_t num_rows, const int32_t* rows,
                                                    double rhat_threshold, double geweke_frac1, double geweke_frac2, double geweke_z_threshold,
                                                    int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    const bart::Multiclass& m = checked_multiclass(model, out);
    put_results(m.convergence_diagnostics(training == nullptr ? nullptr : &training->table,
                                          convergence_given(num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold), num_threads), out);
  });
}

bart_status bart_multiclass_convergence_text(const bart_multiclass* model, const bart_results* diagnostics, int32_t max_rows_shown, char* buffer, size_t* size) {
  return guarded([&] {
    require(diagnostics != nullptr, "there are no diagnostics");
    give_text(checked_multiclass(model, size).convergence_text(diagnostics->results, max_rows_shown), buffer, size);
  });
}

void bart_extended_options_default(bart_extended_options* o, size_t size) {
  if (o != nullptr) {
    const bart::ExtendedFitOptions d;
    bart_extended_options all = bart_extended_options();
    all.size = std::min(size, sizeof all);
    all.num_variance_trees = d.num_variance_trees;
    all.variance_prior_sd = d.variance_prior_sd;
    all.prob_rule = d.prob_rule;
    std::memset(o, 0, size);
    std::memcpy(o, &all, all.size);
  }
}

bart_status bart_fit_extended(const bart_table* data, const double* y, const char* const* labels, const bart_options* o, const bart_extended_options* eo,
                              int32_t num_threads, bart_progress progress, void* user, bart_extended** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(data);
    *out = new bart_extended{bart::ExtendedModel::fit(t, y, extended_given(o, eo, labels, 2, t), num_threads, share_done(progress, user))};
  });
}

bart_status bart_fit_ordinal(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                             const bart_extended_options* eo, int32_t num_threads, bart_progress progress, void* user, bart_extended** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    require(labels != nullptr, "the labels are missing");
    const bart::Table& t = table(data);
    *out = new bart_extended{bart::ExtendedModel::fit_ordinal(t, level, extended_given(o, eo, labels, num_labels, t), num_threads, share_done(progress, user))};
  });
}

bart_status bart_fit_extended_cv(const bart_table* data, const double* y, const bart_options* o, const bart_cv_options* cv_options, int32_t num_threads,
                                 bart_progress progress, void* user, bart_extended** out, bart_results** stats) {
  return guarded([&] {
    clear(stats);
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(data);
    bart::ExtendedCvModel m =
        bart::fit_extended_cv(t, y, options(o, static_cast<int>(t.columns.size())), cv_given(cv_options, t.num_rows), num_threads, share_done(progress, user));
    auto model = std::make_unique<bart_extended>(bart_extended{std::move(m.model)});
    if (stats != nullptr) {
      put_results(std::move(m.stats), stats);
    }
    *out = model.release();
  });
}

bart_status bart_fit_regression_cv(const bart_table* data, const double* y, const bart_options* o, const bart_extended_options* eo, const bart_cv_options* cv_options,
                                   int32_t num_threads, bart_progress progress, void* user, bart_model** model, bart_extended** extended, bart_results** stats) {
  return guarded([&] {
    clear(stats);
    require(model != nullptr && extended != nullptr, "there is nowhere to put the model");
    *model = nullptr;
    *extended = nullptr;
    const bart::Table& t = table(data);
    bart::RegressionCvModel m =
        bart::fit_regression_cv(t, y, extended_given(o, eo, nullptr, 2, t), cv_given(cv_options, t.num_rows), num_threads, share_done(progress, user));
    std::unique_ptr<bart_model> plain(m.model ? new bart_model{std::move(*m.model)} : nullptr);
    std::unique_ptr<bart_extended> other(m.extended ? new bart_extended{std::move(*m.extended)} : nullptr);
    if (stats != nullptr) {
      put_results(std::move(m.stats), stats);
    }
    *model = plain.release();
    *extended = other.release();
  });
}

bart_status bart_regression_k_fold_cv(const bart_table* data, const double* y, const bart_options* o, const bart_extended_options* eo, const bart_grid* grid,
                                      const int32_t* fold, int32_t num_folds, int32_t loss, int32_t num_threads, bart_progress progress, void* user,
                                      bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const bart::Table& t = table(data);
    const bart::ExtendedFitOptions given = extended_given(o, eo, nullptr, 2, t);
    put_results(bart::regression_k_fold_cv(t, y, given, grid_given(grid, given.k), folds_given(fold, t.num_rows), num_folds, loss_given(loss), num_threads,
                                           share_done(progress, user)), out);
  });
}

bart_status bart_k_fold_cv_via(const bart_table* data, const double* y, const bart_options* o, const bart_extended_options* eo, const bart_grid* grid, const int32_t* fold,
                               int32_t num_folds, int32_t loss, double prob_rule, int32_t summarize_posterior_via, int32_t num_threads, bart_progress progress, void* user,
                               bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const bart::Table& t = table(data);
    const bart::SummarizePosteriorVia via = via_given(summarize_posterior_via);
    if (eo == nullptr) {
      const bart::FitOptions given = options(o, static_cast<int>(t.columns.size()));
      put_results(bart::k_fold_cv(t, y, given, grid_given(grid, given.k), folds_given(fold, t.num_rows), num_folds, loss_given(loss), prob_rule, num_threads,
                                  share_done(progress, user), via), out);
      return;
    }
    const bart::ExtendedFitOptions given = extended_given(o, eo, nullptr, 2, t);
    put_results(bart::regression_k_fold_cv(t, y, given, grid_given(grid, given.k), folds_given(fold, t.num_rows), num_folds, loss_given(loss), num_threads,
                                           share_done(progress, user), via), out);
  });
}

bart_status bart_unreliable_means_warning(int32_t num_unreliable, int32_t num_rows, char* buffer, size_t* size) {
  return guarded([&] { give_text(bart::unreliable_means_warning(num_unreliable, num_rows), buffer, size); });
}

void bart_extended_free(bart_extended* model) { delete model; }

bart_status bart_extended_save(const bart_extended* model, const char* path) {
  return guarded([&] { write_whole_file(checked_extended(model, path).serialize(), path); });
}

bart_status bart_extended_load(const char* path, bart_extended** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const std::vector<unsigned char> bytes = read_whole_file(path);
    *out = new bart_extended{bart::ExtendedModel::deserialize(bytes.data(), bytes.size())};
  });
}

bart_status bart_extended_serialize(const bart_extended* model, unsigned char* buffer, size_t* size) {
  return guarded([&] { put_bytes(checked_extended(model, size).serialize(), buffer, size); });
}

bart_status bart_extended_deserialize(const unsigned char* buffer, size_t size, bart_extended** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_extended{bart::ExtendedModel::deserialize(buffer, size)};
  });
}

int32_t bart_extended_kind(const bart_extended* m) { return m == nullptr ? 0 : m->model.kind(); }
int32_t bart_extended_is_classification(const bart_extended* m) { return m != nullptr && m->model.classification(); }
int32_t bart_extended_is_censored(const bart_extended* m) { return m != nullptr && m->model.censored(); }
int32_t bart_extended_is_heteroskedastic(const bart_extended* m) { return m != nullptr && m->model.heteroskedastic(); }
int32_t bart_extended_is_log_response(const bart_extended* m) { return m != nullptr && m->model.log_response(); }
double bart_extended_quantile(const bart_extended* m) { return m == nullptr ? bart::NaN : m->model.quantile(); }
double bart_extended_prior_k(const bart_extended* m) { return m == nullptr ? bart::NaN : m->model.prior_k(); }
int32_t bart_extended_has_nonparametric_errors(const bart_extended* m) { return m != nullptr && m->model.nonparametric_errors(); }
int32_t bart_extended_num_samples(const bart_extended* m) { return m == nullptr ? 0 : m->model.num_samples(); }
int32_t bart_extended_num_labels(const bart_extended* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.labels().size()); }
const char* bart_extended_label(const bart_extended* m, int32_t i) { return m == nullptr ? nullptr : name_at(m->model.labels(), i); }
int32_t bart_extended_num_linear_covariates(const bart_extended* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.linear_covariates().size()); }
const char* bart_extended_linear_covariate(const bart_extended* m, int32_t i) { return m == nullptr ? nullptr : name_at(m->model.linear_covariates(), i); }
const char* bart_extended_random_intercepts(const bart_extended* m) {
  return m == nullptr || m->model.random_intercepts().empty() ? nullptr : m->model.random_intercepts().c_str();
}
int32_t bart_extended_num_groups(const bart_extended* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.groups().size()); }
const char* bart_extended_group(const bart_extended* m, int32_t i) { return m == nullptr ? nullptr : name_at(m->model.groups(), i); }

bart_status bart_extended_trees(const bart_extended* model, bart_model** out) {
  return guarded([&] {
    const bart::ExtendedModel& m = checked_extended(model, out);
    *out = nullptr;
    *out = new bart_model{m.trees()};
  });
}

bart_status bart_extended_predict(const bart_extended* model, const bart_table* data, double conf_level, int32_t keep_draws, int32_t num_threads,
                                  bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_extended(model, out).predict(table(data), conf_level, keep_draws != 0, num_threads), out);
  });
}

bart_status bart_extended_predict_via(const bart_extended* model, const bart_table* data, double conf_level, int32_t keep_draws, int32_t summarize_posterior_via,
                                      int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_extended(model, out).predict(table(data), conf_level, keep_draws != 0, num_threads, via_given(summarize_posterior_via)), out);
  });
}

bart_status bart_extended_convergence_diagnostics(const bart_extended* model, const bart_table* training, int32_t num_rows, const int32_t* rows,
                                                  double rhat_threshold, double geweke_frac1, double geweke_frac2, double geweke_z_threshold,
                                                  int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    const bart::ExtendedModel& m = checked_extended(model, out);
    put_results(m.convergence_diagnostics(training == nullptr ? nullptr : &training->table,
                                          convergence_given(num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold), num_threads), out);
  });
}

bart_status bart_extended_linear_part(const bart_extended* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_extended(model, out).linear_part(), out);
  });
}

bart_status bart_extended_cutpoints(const bart_extended* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_extended(model, out).cutpoints(), out);
  });
}

bart_status bart_extended_error_density(const bart_extended* model, const double* grid, int32_t num_points, double conf_level, int32_t num_threads,
                                        bart_results** out) {
  return guarded([&] {
    clear(out);
    require(grid == nullptr || num_points >= 1, "the grid must have a point");
    put_results(checked_extended(model, out).error_density(grid == nullptr ? std::vector<double>() : std::vector<double>(grid, grid + num_points), conf_level,
                                                           num_threads), out);
  });
}

bart_status bart_extended_aft_survival(const bart_extended* model, const bart_table* data, const double* times, int32_t num_times, int32_t log_scale,
                                       double horizon, double conf_level, int32_t keep_draws, int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(times != nullptr && num_times >= 1, "there must be times");
    put_results(checked_extended(model, out).aft_survival(table(data), std::vector<double>(times, times + num_times), log_scale != 0, horizon, conf_level,
                                                          keep_draws != 0, num_threads), out);
  });
}

bart_status bart_extended_fit_results(const bart_extended* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_extended(model, out).fit_results(), out);
  });
}

bart_status bart_extended_summary(const bart_extended* model, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_extended(model, size).summary(BART_VERSION), buffer, size); });
}

bart_status bart_extended_new_data_warning(const bart_extended* model, const bart_table* data, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_extended(model, size).new_data_warning(table(data)), buffer, size); });
}

// ---- Many ordinal models

namespace {

// What every one of these functions takes
struct OrdinalGiven {
  const bart::Table& data;
  bart::ExtendedFitOptions options;
  OrdinalGiven(const bart_table* t, const char* const* labels, int32_t num_labels, const bart_options* o, const bart_extended_options* eo)
      : data(table(t)), options((require(labels != nullptr, "the labels are missing"), extended_given(o, eo, labels, num_labels, data))) {}
};

int count_of(const std::vector<double>& v) { return static_cast<int>(v.size()); }

}  // namespace

bart_status bart_ordinal_k_fold_cv(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                   const bart_extended_options* eo, const bart_grid* grid, const int32_t* fold, int32_t num_folds, int32_t loss,
                                   int32_t num_threads, bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    put_results(bart::ordinal_k_fold_cv(g.data, level, g.options, grid_given(grid, g.options.k), folds_given(fold, g.data.num_rows), num_folds, loss_given(loss), num_threads,
                                        share_done(progress, user)), out);
  });
}

static bart::CvOptions ordinal_cv_given(const bart_cv_options* cv_options, int num_rows) {
  bart::CvOptions cv = cv_given(cv_options, num_rows);
  if (cv_options == nullptr) {
    cv.loss = bart::CvLoss::ranked_probability_score;
  }
  return cv;
}

bart_status bart_fit_ordinal_cv(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                const bart_extended_options* eo, const bart_cv_options* cv_options, int32_t num_threads, bart_progress progress, void* user,
                                bart_extended** out, bart_results** stats) {
  return guarded([&] {
    clear(stats);
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    const bart::CvOptions cv = ordinal_cv_given(cv_options, g.data.num_rows);
    bart::OrdinalCvModel m = bart::fit_ordinal_cv(g.data, level, g.options, cv, num_threads, share_done(progress, user));
    auto model = std::make_unique<bart_extended>(bart_extended{std::move(m.model)});
    if (stats != nullptr) {
      put_results(std::move(m.stats), stats);
    }
    *out = model.release();
  });
}

bart_status bart_ordinal_cv_messages(const bart_options* o, const bart_extended_options* eo, const bart_cv_options* cv_options, const bart_results* stats,
                                     char* buffer, size_t* size) {
  return guarded([&] {
    const bart::Table none;
    give_text(bart::ordinal_cv_message(extended_given(o, eo, nullptr, 0, none), cv_given(cv_options, 0), stats == nullptr ? nullptr : &stats->results), buffer, size);
  });
}

bart_status bart_ordinal_permutation_test(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                          const bart_extended_options* eo, const int32_t* columns, int32_t num_columns, int32_t num_permutations,
                                          int32_t stop_after, int32_t num_threads, bart_progress progress, void* user, double* fit, double* permuted_fits,
                                          int32_t* num_done, double* p_value) {
  return guarded([&] {
    require(num_columns >= 0 && (num_columns == 0 || columns != nullptr), "the columns to permute are missing");
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    const bart::PermutationTest test = bart::ordinal_permutation_test(g.data, level, g.options, std::vector<int>(columns, columns + num_columns), num_permutations,
                                                                      num_threads, share_done(progress, user), stop_after);
    if (fit != nullptr) {
      *fit = test.fit;
    }
    if (permuted_fits != nullptr) {
      std::copy(test.permuted_fits.begin(), test.permuted_fits.end(), permuted_fits);
    }
    if (num_done != nullptr) {
      *num_done = count_of(test.permuted_fits);
    }
    if (p_value != nullptr) {
      *p_value = test.p_value;
    }
  });
}

bart_status bart_ordinal_feature_names_of(const bart_table* data, const bart_options* o, const bart_extended_options* eo, char* names, size_t* size) {
  return guarded([&] {
    const bart::Table& t = table(data);
    give_names(bart::ordinal_features_of(t, extended_given(o, eo, nullptr, 0, t)), names, size);
  });
}

bart_status bart_ordinal_replicate_inclusion(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                             const bart_extended_options* eo, int32_t num_replicates, int32_t count_trees, int32_t num_threads,
                                             bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    std::vector<double> r = bart::ordinal_replicate_inclusion(g.data, level, g.options, num_replicates, count_trees != 0, num_threads, share_done(progress, user));
    const int p = count_of(r) / num_replicates;
    put_results({{"inclusion", std::move(r), {num_replicates, p}}}, out);
  });
}

bart_status bart_ordinal_replicate_interactions(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels,
                                                const bart_options* o, const bart_extended_options* eo, int32_t num_replicates, int32_t num_threads,
                                                bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    bart::Interactions r = bart::ordinal_replicate_interactions(g.data, level, g.options, num_replicates, num_threads, share_done(progress, user));
    const int p = static_cast<int>(std::lround(std::sqrt(static_cast<double>(r.mean.size()))));
    put_results({{"mean", std::move(r.mean), {p, p}}, {"sd", std::move(r.sd), {p, p}}}, out);
  });
}

bart_status bart_ordinal_select_variables(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                          const bart_extended_options* eo, int32_t num_replicates, int32_t num_permutations, int32_t num_trees, double alpha,
                                          int32_t num_threads, bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    bart::SelectedVariables r = bart::ordinal_select_variables(g.data, level, g.options, num_replicates, num_permutations, num_trees, alpha, num_threads,
                                                               share_done(progress, user));
    const int p = static_cast<int>(r.features.size());
    std::vector<double> chosen(static_cast<std::size_t>(p) * 3, 0.0);
    for (int rule = 0; rule < 3; rule++) {
      for (int j : r.chosen[rule]) {
        chosen[static_cast<std::size_t>(rule) * p + j] = 1;
      }
    }
    put_results({{"inclusion", std::move(r.inclusion), {p}},
                 {"chosen", std::move(chosen), {p, 3}},
                 {"local_cutoffs", std::move(r.local_cutoff), {p}},
                 {"global_max_cutoff", {r.global_max_cutoff}, {1}},
                 {"global_se_cutoffs", std::move(r.global_se_cutoff), {p}}}, out);
  });
}

bart_status bart_ordinal_select_variables_cv(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                             const bart_extended_options* eo, const int32_t* fold, int32_t num_folds, int32_t num_replicates,
                                             int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_trees_final, int32_t num_threads,
                                             bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    bart::SelectionCvOptions s;
    s.folds = folds_given(fold, g.data.num_rows);
    s.num_folds = num_folds;
    s.num_replicates = num_replicates;
    s.num_permutations = num_permutations;
    s.num_trees = num_trees;
    s.num_trees_final = num_trees_final;
    s.alpha = alpha;
    put_results(bart::ordinal_select_variables_cv(g.data, level, g.options, s, num_threads, share_done(progress, user)), out);
  });
}

bart_status bart_ordinal_partial_dependence(const bart_extended* model, const bart_table* data, int32_t feature, const double* values, int32_t num_values,
                                            int32_t num_threads, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(values != nullptr && num_values >= 1, "there are no values");
    put_results(checked_extended(model, out).partial_dependence(table(data), feature, std::vector<double>(values, values + num_values), num_threads), out);
  });
}

bart_status bart_plot_ordinal_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value, const char* title,
                                               bart_figure** out) {
  return make_figure(out, [&] {
    require(title != nullptr, "there is no title");
    return bart::plot::ordinal_permutation_test({fit, vec(permuted_fits, num_permutations), p_value}, title);
  });
}

void bart_bcf_options_default(bart_options* o, size_t options_size, bart_bcf_options* bo, size_t bcf_options_size) {
  const bart::BcfFitOptions d;
  if (o != nullptr) {
    bart_options all = defaults();
    all.size = std::min(options_size, sizeof all);
    all.num_trees = d.num_trees;
    all.num_burn_in = d.num_burn_in;
    all.num_samples = d.num_samples;
    std::memset(o, 0, options_size);
    std::memcpy(o, &all, all.size);
  }
  if (bo != nullptr) {
    bart_bcf_options all = bart_bcf_options();
    all.size = std::min(bcf_options_size, sizeof all);
    all.num_effect_trees = d.num_effect_trees;
    all.effect_alpha = d.effect_alpha;
    all.effect_beta = d.effect_beta;
    all.effect_k = d.effect_k;
    all.overlap_cut = d.overlap_cut;
    all.conf_level = d.conf_level;
    all.impute = d.impute;
    std::memset(bo, 0, bcf_options_size);
    std::memcpy(bo, &all, all.size);
  }
}

static bart::BcfFitOptions bcf_given(const bart::Table& t, const bart_options* o, const bart_bcf_options* bo) {
  bart_bcf_options b;
  bart_bcf_options_default(nullptr, 0, &b, sizeof b);
  if (bo != nullptr) {
    require(bo->size >= FIRST_SIZE_OF_BCF_OPTIONS && bo->size <= 100000, "the options of the causal forest were not made by bart_bcf_options_default()");
    std::memcpy(&b, bo, std::min(bo->size, sizeof b));
  }
  bart::BcfFitOptions f;
  static_cast<bart::FitOptions&>(f) = options(o, static_cast<int>(t.columns.size()));
  f.num_effect_trees = b.num_effect_trees;
  f.effect_alpha = b.effect_alpha;
  f.effect_beta = b.effect_beta;
  f.effect_k = b.effect_k;
  if (b.propensity_scores != nullptr) {
    f.propensity_scores.assign(b.propensity_scores, b.propensity_scores + std::max(0, t.num_rows));
  }
  f.overlap_chisq = b.overlap_chisq != 0;
  f.overlap_cut = b.overlap_cut;
  f.exclude_flagged = b.exclude_flagged != 0;
  f.conf_level = b.conf_level;
  f.impute = b.impute != 0;
  return f;
}

bart_status bart_fit_bcf(const bart_table* covariates, const double* treatment, const double* y, const bart_options* o, const bart_bcf_options* bo,
                         int32_t num_threads, bart_progress progress, void* user, bart_bcf** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const bart::Table& t = table(covariates);
    const bart::BcfFitOptions f = bcf_given(t, o, bo);
    *out = new bart_bcf{bart::BcfModel::fit(t, treatment, y, f, num_threads, share_done(progress, user))};
  });
}

void bart_bcf_free(bart_bcf* model) { delete model; }

bart_status bart_bcf_save(const bart_bcf* model, const char* path) {
  return guarded([&] { write_whole_file(checked_bcf(model, path).serialize(), path); });
}

bart_status bart_bcf_load(const char* path, bart_bcf** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    const std::vector<unsigned char> bytes = read_whole_file(path);
    *out = new bart_bcf{bart::BcfModel::deserialize(bytes.data(), bytes.size())};
  });
}

bart_status bart_bcf_serialize(const bart_bcf* model, unsigned char* buffer, size_t* size) {
  return guarded([&] { put_bytes(checked_bcf(model, size).serialize(), buffer, size); });
}

bart_status bart_bcf_deserialize(const unsigned char* buffer, size_t size, bart_bcf** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_bcf{bart::BcfModel::deserialize(buffer, size)};
  });
}

int32_t bart_bcf_num_samples(const bart_bcf* m) { return m == nullptr ? 0 : m->model.num_samples(); }
int32_t bart_bcf_num_trees(const bart_bcf* m) { return m == nullptr ? 0 : m->model.num_trees(); }
int32_t bart_bcf_num_effect_trees(const bart_bcf* m) { return m == nullptr ? 0 : m->model.num_effect_trees(); }
int32_t bart_bcf_estimated_propensity(const bart_bcf* m) { return m != nullptr && m->model.estimated_propensity(); }
int32_t bart_bcf_num_columns(const bart_bcf* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.columns().size()); }
const char* bart_bcf_column_name(const bart_bcf* m, int32_t column) {
  return column < 0 || column >= bart_bcf_num_columns(m) ? nullptr : m->model.columns()[static_cast<std::size_t>(column)].name.c_str();
}
int32_t bart_bcf_column_num_levels(const bart_bcf* m, int32_t column) {
  return column < 0 || column >= bart_bcf_num_columns(m) ? 0 : static_cast<int32_t>(m->model.columns()[static_cast<std::size_t>(column)].levels.size());
}
const char* bart_bcf_column_level(const bart_bcf* m, int32_t column, int32_t level) {
  return column < 0 || column >= bart_bcf_num_columns(m) ? nullptr : name_at(m->model.columns()[static_cast<std::size_t>(column)].levels, level);
}

bart_status bart_bcf_results(const bart_bcf* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_bcf(model, out).summary(), out);
  });
}

bart_status bart_bcf_fit_results(const bart_bcf* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_bcf(model, out).fit_results(), out);
  });
}

bart_status bart_bcf_effects(const bart_bcf* model, const bart_table* covariates, const double* propensity_scores, double conf_level, int32_t num_threads,
                             bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_bcf(model, out).effects(table(covariates), propensity_scores, conf_level, num_threads), out);
  });
}

bart_status bart_bcf_summary_text(const bart_bcf* model, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_bcf(model, size).summary_text(), buffer, size); });
}

bart_status bart_bcf_fit_warning(const bart_bcf* model, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_bcf(model, size).fit_warning(), buffer, size); });
}

bart_status bart_wrapper_fit_warning(const bart_wrapper* model, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_wrapper(model, size).fit_warning(), buffer, size); });
}

bart_status bart_bcf_new_data_warning(const bart_bcf* model, const bart_table* covariates, char* buffer, size_t* size) {
  return guarded([&] { give_text(checked_bcf(model, size).new_data_warning(table(covariates)), buffer, size); });
}

bart_status bart_summary_values(const bart_model* model, double prob_rule, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(model != nullptr && out != nullptr, "there is no model or nowhere to put the results");
    put_results(model->model.summary_values(prob_rule), out);
  });
}

bart_status bart_extended_summary_values(const bart_extended* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(model != nullptr && out != nullptr, "there is no model or nowhere to put the results");
    put_results(model->model.summary_values(), out);
  });
}

bart_status bart_held_out_errors(const bart_model* model, const bart_table* data, const double* y, double prob_rule, int32_t num_threads, bart_results** out) {
  return guarded([&] {
    require(out != nullptr, "nowhere to put the results");
    *out = nullptr;
    put_results(checked(model, out).held_out_errors(table(data), y, prob_rule, num_threads), out);
  });
}

bart_status bart_extended_held_out_errors(const bart_extended* model, const bart_table* data, const double* y, int32_t num_threads, bart_results** out) {
  return guarded([&] {
    require(out != nullptr, "nowhere to put the results");
    *out = nullptr;
    put_results(checked_extended(model, out).held_out_errors(table(data), y, num_threads), out);
  });
}

bart_status bart_multiclass_held_out_errors(const bart_multiclass* model, const bart_table* data, const int32_t* y, int32_t num_threads, bart_results** out) {
  return guarded([&] {
    require(out != nullptr, "nowhere to put the results");
    *out = nullptr;
    put_results(checked_multiclass(model, out).held_out_errors(table(data), y, num_threads), out);
  });
}

bart_status bart_summary_with_held_out(const char* summary, const bart_results* held_out, char* buffer, size_t* size) {
  return guarded([&] {
    require(summary != nullptr && held_out != nullptr && size != nullptr, "no summary, no errors, or nowhere to put the size");
    give_text(bart::summary_with_held_out(summary, held_out->results), buffer, size);
  });
}

bart_status bart_multiclass_summary_values(const bart_multiclass* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(model != nullptr && out != nullptr, "there is no model or nowhere to put the results");
    put_results(model->model.summary_values(), out);
  });
}

bart_status bart_summarize_draws(const double* draws, int32_t n, int32_t num_draws, double conf_level, double* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const std::vector<double> r = bart::summarize_draws(draws, n, num_draws, conf_level);
    std::copy(r.begin(), r.end(), out);
  });
}

bart_status bart_extended_fit_messages(const bart_table* data, const bart_options* o, const bart_extended_options* eo, int32_t ordinal,
                                       const char* target_level, int32_t integer_response, char* buffer, size_t* size) {
  return guarded([&] {
    const bart::Table& t = table(data);
    give_text(bart::ExtendedModel::fit_messages(t, extended_given(o, eo, nullptr, 0, t), ordinal != 0, target_level == nullptr ? "1" : target_level,
                                                integer_response != 0), buffer, size);
  });
}

bart_status bart_bcf_fit_messages(const bart_bcf_options* o, char* buffer, size_t* size) {
  return guarded([&] {
    require(o != nullptr, "there are no options");
    bart::BcfFitOptions given;
    if (o->propensity_scores != nullptr) {
      given.propensity_scores.assign(1, o->propensity_scores[0]);  // only whether they are given matters
    }
    give_text(bart::BcfModel::fit_messages(given), buffer, size);
  });
}

bart_status bart_build_info(char* buffer, size_t* size) {
  return guarded([&] { give_text(std::string("version=") + BART_VERSION + "\n" + bart::build_info(), buffer, size); });
}

bart_status bart_set_gpu(const char* choice) {
  return guarded([&] {
    require(choice != nullptr, "gpu must be auto, off, nvidia, amd, intel or apple");
    bart::set_gpu(choice);
  });
}

bart_status bart_gpu_status(char* buffer, size_t* size) {
  return guarded([&] { give_text(bart::gpu_status(), buffer, size); });
}

bart_status bart_gpu_devices(char* buffer, size_t* size) {
  return guarded([&] { give_text(bart::gpu_devices_text(), buffer, size); });
}

const char* bart_assumption_test_name(int32_t test) {
  return test < BART_TEST_BREUSCH_PAGAN || test > BART_TEST_T_TEST_MEAN_ZERO ? nullptr : bart::assumption_test_name(static_cast<bart::AssumptionTest>(test));
}

const char* bart_assumption_test_structure(int32_t test) {
  return test < BART_TEST_BREUSCH_PAGAN || test > BART_TEST_T_TEST_MEAN_ZERO ? nullptr : bart::assumption_test_structure(static_cast<bart::AssumptionTest>(test));
}

bart_status bart_check_homoskedasticity(const bart_model* model, const bart_table* training, const int32_t* tests, int32_t num_tests, int32_t num_folds,
                                        int32_t num_permutations, int32_t num_trees, const int32_t* seed, int32_t num_threads, bart_progress progress,
                                        void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(model != nullptr && out != nullptr, "there is no model or nowhere to put the results");
    bart::HomoskedasticityOptions o;
    o.tests = tests_given(tests, num_tests);
    o.num_folds = num_folds;
    o.num_permutations = num_permutations;
    o.num_trees = num_trees;
    o.has_seed = seed != nullptr;
    o.seed = seed == nullptr ? 0 : *seed;
    put_results(model->model.check_homoskedasticity(table(training), o, num_threads, share_done(progress, user)), out);
  });
}

bart_status bart_check_independence(const bart_model* model, const double* order, const int32_t* group, const double* coordinates, int32_t num_coordinates,
                                    const int32_t* tests, int32_t num_tests, int32_t max_lag, int32_t k_neighbors, int32_t num_permutations,
                                    int32_t bart_permutations, int32_t num_trees, const int32_t* seed, int32_t num_threads, bart_progress progress,
                                    void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(model != nullptr && out != nullptr, "there is no model or nowhere to put the results");
    require(coordinates == nullptr || num_coordinates >= 1, "num_coordinates must be at least 1");
    const std::size_t n = static_cast<std::size_t>(model->model.num_rows());
    bart::IndependenceOptions o;
    if (order != nullptr) {
      o.order.assign(order, order + n);
    }
    if (group != nullptr) {
      o.group.assign(group, group + n);
    }
    if (coordinates != nullptr) {
      o.coordinates.assign(coordinates, coordinates + n * static_cast<std::size_t>(num_coordinates));
      o.num_coordinates = num_coordinates;
    }
    o.tests = tests_given(tests, num_tests);
    o.max_lag = max_lag;
    o.k_neighbors = k_neighbors;
    o.num_permutations = num_permutations;
    o.bart_permutations = bart_permutations;
    o.num_trees = num_trees;
    o.has_seed = seed != nullptr;
    o.seed = seed == nullptr ? 0 : *seed;
    put_results(model->model.check_independence(o, num_threads, share_done(progress, user)), out);
  });
}

bart_status bart_check_error_normality(const bart_model* model, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(model != nullptr && out != nullptr, "there is no model or nowhere to put the results");
    put_results(model->model.check_error_normality(), out);
  });
}

bart_status bart_multiclass_partial_dependence(const bart_multiclass* model, const bart_table* data, int32_t feature, const double* values, int32_t num_values,
                                               int32_t num_threads, double* out) {
  return guarded([&] {
    require(values != nullptr && num_values > 0, "there are no values");
    checked_multiclass(model, out).partial_dependence(table(data), feature, std::vector<double>(values, values + num_values), num_threads, out);
  });
}

bart_status bart_multiclass_inclusion(const bart_multiclass* model, int32_t count_trees, bart_results** out) {
  return guarded([&] {
    clear(out);
    put_results(checked_multiclass(model, out).inclusion(count_trees != 0), out);
  });
}

bart_status bart_multiclass_permutation_test(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes, const bart_options* o,
                                             const bart_multiclass_options* mo, const int32_t* columns, int32_t num_columns, int32_t num_permutations,
                                             int32_t num_threads, bart_progress progress, void* user, double* fit, double* permuted_fits, double* p_value) {
  return guarded([&] {
    require(num_columns >= 0 && (num_columns == 0 || columns != nullptr), "the columns to permute are missing");
    const bart::Table& t = table(data);
    const bart::PermutationTest test =
        bart::multiclass_permutation_test(t, y, labels_of(class_labels, num_classes), multiclass_given(o, mo, static_cast<int>(t.columns.size())),
                                          std::vector<int>(columns, columns + num_columns), num_permutations, num_threads, share_done(progress, user));
    if (fit != nullptr) {
      *fit = test.fit;
    }
    if (permuted_fits != nullptr) {
      std::copy(test.permuted_fits.begin(), test.permuted_fits.end(), permuted_fits);
    }
    if (p_value != nullptr) {
      *p_value = test.p_value;
    }
  });
}

bart_status bart_plot_multiclass_partial_dependence(const double* values, int32_t num_values, const double* averages, int32_t num_samples,
                                                    const char* const* class_labels, int32_t num_classes, double conf_level, const char* feature,
                                                    bart_figure** out) {
  return make_figure(out, [&] {
    require(feature != nullptr && num_samples > 0 && num_classes > 0, "there is no feature, no sample or no class");
    return bart::plot::multiclass_partial_dependence(vec(values, num_values), vec(averages, num_values * num_samples * num_classes), num_samples,
                                                     labels_of(class_labels, num_classes), conf_level, feature);
  });
}

bart_status bart_plot_multiclass_var_importance(const char* const* features, const double* mean, int32_t num_features, int32_t num_plot, bart_figure** out) {
  return make_figure(out, [&] { return bart::plot::multiclass_var_importance(names_of(features, num_features), vec(mean, num_features), num_plot); });
}

bart_status bart_plot_multiclass_permutation_test(double fit, const double* permuted_fits, int32_t num_permutations, double p_value, const char* title,
                                                  bart_figure** out) {
  return make_figure(out, [&] {
    require(title != nullptr, "there is no title");
    return bart::plot::multiclass_permutation_test({fit, vec(permuted_fits, num_permutations), p_value}, title);
  });
}

int32_t bart_build_supported(void) { return bart::ModelBuild::supported() ? 1 : 0; }

bart_status bart_fit_start(const bart_table* data, const double* y, const bart_options* o, int32_t num_threads, bart_build** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the build");
    *out = nullptr;
    const bart::Table& t = table(data);
    *out = new bart_build{bart::ModelBuild::fit(t, y, options(o, static_cast<int>(t.columns.size())), num_threads)};
  });
}

bart_status bart_fit_extended_start(const bart_table* data, const double* y, const char* const* labels, const bart_options* o, const bart_extended_options* eo,
                                    int32_t num_threads, bart_build** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the build");
    *out = nullptr;
    const bart::Table& t = table(data);
    *out = new bart_build{bart::ModelBuild::fit_extended(t, y, extended_given(o, eo, labels, 2, t), num_threads)};
  });
}

bart_status bart_fit_ordinal_start(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                   const bart_extended_options* eo, int32_t num_threads, bart_build** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the build");
    *out = nullptr;
    require(labels != nullptr, "the labels are missing");
    const bart::Table& t = table(data);
    *out = new bart_build{bart::ModelBuild::fit_ordinal(t, level, extended_given(o, eo, labels, num_labels, t), num_threads)};
  });
}

// Starts a build with start(table), which returns a bart::ModelBuild
static bart_status started(const bart_table* data, bart_build** out, const std::function<bart::ModelBuild(const bart::Table&)>& start) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the build");
    *out = nullptr;
    *out = new bart_build{start(table(data))};
  });
}

bart_status bart_fit_causal_start(const bart_table* covariates, const double* treatment, const double* y, const bart_options* o, const bart_wrapper_options* wo,
                                  int32_t num_threads, bart_build** out) {
  return started(covariates, out, [&](const bart::Table& t) { return bart::ModelBuild::fit_causal(t, treatment, y, causal_options(t, o, wo), num_threads); });
}

bart_status bart_fit_events_start(const bart_table* covariates, const double* time, const int32_t* event, const bart_options* o, const bart_wrapper_options* wo,
                                  int32_t num_threads, bart_build** out) {
  return started(covariates, out, [&](const bart::Table& t) { return bart::ModelBuild::fit_events(t, time, event, event_options(t, o, wo), num_threads); });
}

bart_status bart_fit_hurdle_start(const bart_table* covariates, const double* y, const bart_options* o, const bart_wrapper_options* wo,
                                  int32_t num_threads, bart_build** out) {
  return started(covariates, out, [&](const bart::Table& t) { return bart::ModelBuild::fit_hurdle(t, y, hurdle_options(t, o, wo), num_threads); });
}

bart_status bart_fit_count_start(const bart_table* covariates, const double* y, const bart_options* o, const bart_wrapper_options* wo,
                                 int32_t num_threads, bart_build** out) {
  return started(covariates, out, [&](const bart::Table& t) { return bart::ModelBuild::fit_count(t, y, count_options(t, o, wo), num_threads); });
}

bart_status bart_fit_recurrent_start(const bart_table* covariates, const int32_t* offsets, const double* event_times, const double* end_time, const bart_options* o,
                                     const bart_wrapper_options* wo, int32_t num_threads, bart_build** out) {
  return started(covariates, out, [&](const bart::Table& t) {
    return bart::ModelBuild::fit_recurrent(t, {offsets, event_times, end_time}, event_options(t, o, wo), num_threads);
  });
}

bart_status bart_fit_bcf_start(const bart_table* covariates, const double* treatment, const double* y, const bart_options* o, const bart_bcf_options* bo,
                               int32_t num_threads, bart_build** out) {
  return started(covariates, out, [&](const bart::Table& t) { return bart::ModelBuild::fit_bcf(t, treatment, y, bcf_given(t, o, bo), num_threads); });
}

bart_status bart_fit_multiclass_start(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes, const bart_options* o,
                                      const bart_multiclass_options* mo, int32_t num_threads, bart_build** out) {
  return started(data, out, [&](const bart::Table& t) {
    return bart::ModelBuild::fit_multiclass(t, y, labels_of(class_labels, num_classes), multiclass_given(o, mo, static_cast<int>(t.columns.size())), num_threads);
  });
}

bart_status bart_fit_cv_start(const bart_table* data, const double* y, const bart_options* o, const bart_cv_options* cv_options, int32_t num_threads,
                              bart_build** out) {
  return started(data, out, [&](const bart::Table& t) {
    return bart::ModelBuild::fit_cv(t, y, options(o, static_cast<int>(t.columns.size())), cv_given(cv_options, t.num_rows), num_threads);
  });
}

bart_status bart_fit_extended_cv_start(const bart_table* data, const double* y, const bart_options* o, const bart_cv_options* cv_options, int32_t num_threads,
                                       bart_build** out) {
  return started(data, out, [&](const bart::Table& t) {
    bart::ExtendedFitOptions given;
    static_cast<bart::FitOptions&>(given) = options(o, static_cast<int>(t.columns.size()));
    require(given.log_response, "none of the parts that are cross-validated is used: this is for response_transform = \"log\"");
    return bart::ModelBuild::fit_regression_cv(t, y, given, cv_given(cv_options, t.num_rows), num_threads);
  });
}

bart_status bart_fit_regression_cv_start(const bart_table* data, const double* y, const bart_options* o, const bart_extended_options* eo,
                                         const bart_cv_options* cv_options, int32_t num_threads, bart_build** out) {
  return started(data, out, [&](const bart::Table& t) {
    return bart::ModelBuild::fit_regression_cv(t, y, extended_given(o, eo, nullptr, 2, t), cv_given(cv_options, t.num_rows), num_threads);
  });
}

bart_status bart_fit_ordinal_cv_start(const bart_table* data, const int32_t* level, const char* const* labels, int32_t num_labels, const bart_options* o,
                                      const bart_extended_options* eo, const bart_cv_options* cv_options, int32_t num_threads, bart_build** out) {
  return started(data, out, [&](const bart::Table& t) {
    const OrdinalGiven g(data, labels, num_labels, o, eo);
    return bart::ModelBuild::fit_ordinal_cv(t, level, g.options, ordinal_cv_given(cv_options, t.num_rows), num_threads);
  });
}

bart_status bart_fit_multiclass_cv_start(const bart_table* data, const int32_t* y, const char* const* class_labels, int32_t num_classes, const bart_options* o,
                                         const bart_multiclass_options* mo, const bart_cv_options* cv_options, int32_t num_threads, bart_build** out) {
  return started(data, out, [&](const bart::Table& t) {
    return bart::ModelBuild::fit_multiclass_cv(t, y, labels_of(class_labels, num_classes), multiclass_given(o, mo, static_cast<int>(t.columns.size())),
                                               cv_given(cv_options, t.num_rows), num_threads);
  });
}

void bart_build_free(bart_build* build) { delete build; }

static const bart::ModelBuild& checked_build(const bart_build* build) {
  require(build != nullptr, "there is no build");
  return build->build;
}

bart_status bart_build_progress(const bart_build* build, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the progress");
    put_results(checked_build(build).progress(), out);
  });
}

bart_status bart_build_progress_convergence(const bart_build* build, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the progress");
    put_results(checked_build(build).progress(true), out);
  });
}

bart_status bart_build_progress_draws(const bart_build* build, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the progress");
    put_results(checked_build(build).progress(true, true), out);
  });
}

bart_status bart_plot_build(const bart_results* progress, bart_figure** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the figure");
    *out = nullptr;
    require(progress != nullptr, "there is no progress");
    bart::plot::Figure figure = bart::plot::build_draws(progress->results);
    if (!figure.panels.empty()) {
      *out = new bart_figure{std::move(figure)};
    }
  });
}

bart_status bart_build_text(const bart_results* progress, int32_t whole, char* buffer, size_t* size) {
  return guarded([&] {
    require(progress != nullptr, "there is no progress");
    give_text(bart::ModelBuild::text(progress->results, whole != 0), buffer, size);
  });
}

bart_status bart_build_stop(bart_build* build, int32_t* was_running) {
  return guarded([&] {
    const bool running = checked_build(build).stop();
    if (was_running != nullptr) {
      *was_running = running ? 1 : 0;
    }
  });
}

const char* bart_build_stop_text(int32_t was_running) { return bart::ModelBuild::stop_text(was_running != 0); }

bart_status bart_build_wait(const bart_build* build, double seconds, int32_t* done) {
  return guarded([&] {
    const bool ended = checked_build(build).wait(seconds);
    if (done != nullptr) {
      *done = ended ? 1 : 0;
    }
  });
}

int32_t bart_build_kind(const bart_build* build) { return build != nullptr ? static_cast<int32_t>(build->build.kind()) : -1; }
int32_t bart_build_is_extended(const bart_build* build) { return build != nullptr && build->build.is_extended() ? 1 : 0; }

bart_status bart_build_model(const bart_build* build, bart_model** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_model{checked_build(build).model()};
  });
}

bart_status bart_build_extended(const bart_build* build, bart_extended** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_extended{checked_build(build).extended_model()};
  });
}

bart_status bart_build_multiclass(const bart_build* build, bart_multiclass** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_multiclass{checked_build(build).multiclass_model()};
  });
}

bart_status bart_build_wrapper(const bart_build* build, bart_wrapper** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_wrapper{checked_build(build).wrapper_model()};
  });
}

bart_status bart_build_bcf(const bart_build* build, bart_bcf** out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the model");
    *out = nullptr;
    *out = new bart_bcf{checked_build(build).bcf_model()};
  });
}

bart_status bart_build_stats(const bart_build* build, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the statistics");
    put_results(checked_build(build).stats(), out);
  });
}

// ---- Checks of fitted models

int64_t bart_results_num_texts(const bart_results* r, int32_t i) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr ? 0 : static_cast<int64_t>(a->texts.size());
}
const char* bart_results_text(const bart_results* r, int32_t i, int64_t j) {
  const bart::NamedArray* a = result_at(r, i);
  return a == nullptr || j < 0 || j >= static_cast<int64_t>(a->texts.size()) ? nullptr : a->texts[static_cast<std::size_t>(j)].c_str();
}

void bart_check_options_default(bart_check_options* o, size_t size) {
  if (o != nullptr) {
    const bart::CheckOptions d;
    bart_check_options all = bart_check_options();
    all.size = std::min(size, sizeof all);
    all.k_folds = d.k_folds;
    all.conf_level = d.conf_level;
    all.num_bins = d.num_bins;
    all.num_draws = d.num_draws;
    all.num_groups = d.num_groups;
    all.log_scale = d.log_scale ? 1 : 0;
    all.max_depth = d.max_depth;
    all.min_size = d.min_size;
    all.num_sign_flips = d.num_sign_flips;
    all.coverage_level = d.coverage_level;
    std::memset(o, 0, size);
    std::memcpy(o, &all, all.size);
  }
}

namespace {

constexpr std::size_t FIRST_SIZE_OF_CHECK_OPTIONS = offsetof(bart_check_options, num_sign_flips) + sizeof(int32_t);

bart::CheckOptions check_options(const bart_check_options* given) {
  bart_check_options c;
  bart_check_options_default(&c, sizeof c);
  if (given != nullptr) {
    require(given->size >= FIRST_SIZE_OF_CHECK_OPTIONS && given->size <= 100000, "the options of the check were not made by bart_check_options_default()");
    std::memcpy(&c, given, std::min(given->size, sizeof c));
  }
  const auto copy = [](const auto* from, int32_t length, auto& to) {
    require(length >= 0 && (length == 0 || from != nullptr), "an array of the options of the check is missing, or its length is negative");
    if (from != nullptr) {
      to.assign(from, from + length);
    }
  };
  bart::CheckOptions o;
  o.new_data = c.new_data == nullptr ? nullptr : &table(c.new_data);
  copy(c.new_y, c.num_new_y, o.new_y);
  copy(c.new_exposure, c.num_new_exposure, o.new_exposure);
  copy(c.new_y_upper, c.num_new_y_upper, o.new_y_upper);
  copy(c.new_time, c.num_new_time, o.new_time);
  copy(c.new_event, c.num_new_event, o.new_event);
  o.k_folds = c.k_folds;
  copy(c.folds_vec, c.num_folds_vec, o.folds_vec);
  o.conf_level = c.conf_level;
  o.has_seed = c.has_seed != 0;
  o.seed = c.seed;
  o.num_bins = c.num_bins;
  require(c.num_statistics >= 0 && (c.num_statistics == 0 || c.statistics != nullptr), "statistics is missing, or their number is negative");
  for (int32_t s = 0; s < c.num_statistics; s++) {
    o.statistics.emplace_back(c.statistics[s] == nullptr ? "" : c.statistics[s]);
    if (c.statistic_names != nullptr) {
      o.statistic_names.emplace_back(c.statistic_names[s] == nullptr ? "" : c.statistic_names[s]);
    }
  }
  o.out_of_fold = c.out_of_fold != 0;
  o.num_draws = c.num_draws;
  copy(c.times, c.num_times, o.times);
  o.num_groups = c.num_groups;
  o.log_scale = c.log_scale != 0;
  o.estimand = c.estimand;
  o.model_propensity = c.model_propensity != 0;
  copy(c.propensity, c.num_propensity, o.propensity);
  o.search_in = c.search_in == nullptr ? nullptr : &table(c.search_in);
  o.max_depth = c.max_depth;
  o.min_size = c.min_size;
  o.num_sign_flips = c.num_sign_flips;
  o.coverage_level = c.coverage_level;
  return o;
}

bart::AnyModel any_model(int32_t type, const void* model) {
  require(model != nullptr, "there is no model");
  switch (type) {
    case BART_OF_MODEL:
      return static_cast<const bart_model*>(model)->model;
    case BART_OF_EXTENDED:
      return static_cast<const bart_extended*>(model)->model;
    case BART_OF_MULTICLASS:
      return static_cast<const bart_multiclass*>(model)->model;
    case BART_OF_WRAPPER:
      return static_cast<const bart_wrapper*>(model)->model;
    case BART_OF_BCF:
      return static_cast<const bart_bcf*>(model)->model;
    default:
      throw std::invalid_argument("model_type must be one of BART_OF_MODEL, ..., BART_OF_BCF");
  }
}

template <class Check>
bart_status checked_model(Check check, int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                          bart_progress progress, void* user, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr, "there is nowhere to put the results");
    put_results(check(any_model(type, model), training == nullptr ? nullptr : &table(training), check_options(options), num_threads, share_done(progress, user)), out);
  });
}

const bart::Results& check_given(const bart_results* check) {
  require(check != nullptr, "there are no results of a check");
  return check->results;
}

}  // namespace

bart_status bart_check_calibration(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads, bart_progress progress,
                                   void* user, bart_results** out) {
  return checked_model(bart::check_calibration, type, model, training, options, num_threads, progress, user, out);
}
bart_status bart_log_predictive_density(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                        bart_progress progress, void* user, bart_results** out) {
  return checked_model(bart::log_predictive_density, type, model, training, options, num_threads, progress, user, out);
}
bart_status bart_check_posterior_predictive(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                            bart_progress progress, void* user, bart_results** out) {
  return checked_model(bart::check_posterior_predictive, type, model, training, options, num_threads, progress, user, out);
}
bart_status bart_finish_posterior_predictive(const bart_results* unfinished, const double* observed, const double* replicated, int32_t num_functions, bart_results** out) {
  return guarded([&] {
    clear(out);
    require(out != nullptr && observed != nullptr && replicated != nullptr && num_functions >= 1, "there are no values of the functions, or nowhere to put the results");
    const bart::Results& r = check_given(unfinished);
    const std::size_t sets = static_cast<std::size_t>(bart::find(r, "replicated").dim.at(0)), F = static_cast<std::size_t>(num_functions);
    put_results(bart::finish_posterior_predictive(r, std::vector<double>(observed, observed + F), std::vector<double>(replicated, replicated + F * sets)), out);
  });
}
bart_status bart_check_survival_predictions(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                            bart_progress progress, void* user, bart_results** out) {
  return checked_model(bart::check_survival_predictions, type, model, training, options, num_threads, progress, user, out);
}
bart_status bart_check_causal_assumptions(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                          bart_progress progress, void* user, bart_results** out) {
  return checked_model(bart::check_causal_assumptions, type, model, training, options, num_threads, progress, user, out);
}
bart_status bart_check_systematic_error_regions(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads,
                                                bart_progress progress, void* user, bart_results** out) {
  return checked_model(bart::check_systematic_error_regions, type, model, training, options, num_threads, progress, user, out);
}
bart_status bart_check_extrapolation(int32_t type, const void* model, const bart_table* training, const bart_check_options* options, int32_t num_threads, bart_results** out) {
  return checked_model([](const bart::AnyModel& m, const bart::Table* t, const bart::CheckOptions& o, int threads, const bart::ShareDone&) {
    return bart::check_extrapolation(m, t, o, threads);
  }, type, model, training, options, num_threads, nullptr, nullptr, out);
}
bart_status bart_check_text(const bart_results* check, int32_t digits, char* buffer, size_t* size) {
  return guarded([&] {
    require(size != nullptr, "there is nowhere to put the size");
    put_text(bart::check_text(check_given(check), digits), buffer, size);
  });
}
int32_t bart_num_check_figures(const bart_results* check) {
  int32_t out = -1;
  guarded([&] { out = bart::num_check_figures(check_given(check)); });
  return out;
}
bart_status bart_plot_check(const bart_results* check, int32_t which, bart_figure** out) {
  return make_figure(out, [&] { return bart::check_figure(check_given(check), which); });
}

#ifdef _WIN32
// Last in this file, since the macros of windows.h get in the way of C++
#define WIN32_LEAN_AND_MEAN
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>

namespace {
// The library stays loaded until the program ends, whoever unloads it. After a parallel region the threads of Microsoft's OpenMP go on waiting in a loop for some
// time; if a program unloads the library then (PHP does at its end), OpenMP's own library goes with it, and the threads run code that is no longer there.
[[maybe_unused]] const bool stays_loaded = [] {
  HMODULE self = nullptr;
  return GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_PIN | GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS, reinterpret_cast<LPCWSTR>(&bart_last_error), &self) != 0;
}();
}  // namespace
#endif
