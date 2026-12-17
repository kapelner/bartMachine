#include "bart.h"

#include "bart.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdio>
#include <cstring>

// The C interface: it converts arguments for the C++ one (bindings/cpp/bart.hpp) and turns exceptions into status codes

struct bart_model {
  bart::BartModel model;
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
  o.k = d.k;
  o.q = d.q;
  o.nu = d.nu;
  std::copy(d.step_weights.begin(), d.step_weights.end(), o.mh_prob_steps);
  o.thin = d.thin;
  o.sig_sq_est = bart::NaN;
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
  out.k = o->k;
  out.q = o->q;
  out.nu = o->nu;
  out.step_weights.assign(o->mh_prob_steps, o->mh_prob_steps + 3);
  out.num_chains = o->num_chains;
  out.thin = o->thin;
  out.num_cuts = o->num_cuts;
  out.dispersed_starts = o->dispersed_starts != 0;
  out.change_any_node = o->change_any_node != 0;
  out.sample_k = o->sample_k != 0;
  out.sparse = o->sparse != 0;
  out.num_warm_start = o->num_warm_start;
  require(o->factor_orders >= 0, "factor_orders must not be negative");
  out.factor_orders = o->factor_orders;
  out.use_missing_data = o->use_missing_data != 0;
  out.missing_indicators = o->missing_indicators != 0;
  require(o->s_sq_y == BART_OLS || o->s_sq_y == BART_VARIANCE, "s_sq_y must be BART_OLS or BART_VARIANCE");
  if (o->s_sq_y == BART_VARIANCE) {
    out.prior_variance.from = bart::PriorVariance::From::variance;
  }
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

}  // namespace

extern "C" {

const char* bart_last_error(void) { return last_error.c_str(); }

const char* bart_version(void) { return BART_VERSION; }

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
    require(table != nullptr && name != nullptr && codes != nullptr && levels != nullptr && num_levels > 0, "there is no table, name, code or level");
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

bart_status bart_serialize(const bart_model* model, unsigned char* buffer, size_t* size) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked(model, size).serialize();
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

bart_status bart_save(const bart_model* model, const char* path) {
  return guarded([&] {
    const std::vector<unsigned char> bytes = checked(model, path).serialize();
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
int32_t bart_num_features(const bart_model* m) { return m == nullptr ? 0 : static_cast<int32_t>(m->model.features().size()); }
const char* bart_feature_name(const bart_model* m, int32_t feature) {
  return feature < 0 || feature >= bart_num_features(m) ? nullptr : m->model.features()[feature].c_str();
}

bart_status bart_predict(const bart_model* model, const bart_table* data, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).predict(table(data), num_threads, out); });
}

bart_status bart_posterior(const bart_model* model, const bart_table* data, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).posterior(table(data), num_threads, out); });
}

bart_status bart_credible_intervals(const bart_model* model, const bart_table* data, double coverage, int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).credible_intervals(table(data), coverage, num_threads, out); });
}

bart_status bart_prediction_intervals(const bart_model* model, const bart_table* data, double coverage, int32_t draws_per_row,
                                      int32_t num_threads, double* out) {
  return guarded([&] { checked(model, out).prediction_intervals(table(data), coverage, draws_per_row, num_threads, out); });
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

bart_status bart_cross_validate(const bart_table* data, const double* y, const bart_options* o, const bart_grid* grid, const int32_t* fold,
                                int32_t num_folds, int32_t num_threads, bart_progress progress, void* user, double* out) {
  return guarded([&] {
    require(out != nullptr, "there is nowhere to put the result");
    const bart::Table& t = table(data);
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
      copy(grid->q, g.q);
      copy(grid->nu, g.nu);
      copy(grid->alpha, g.alpha);
      copy(grid->num_trees, g.num_trees);
    }
    const std::vector<int> folds = fold == nullptr ? std::vector<int>() : std::vector<int>(fold, fold + std::max(0, t.num_rows));
    const std::vector<double> result =
        bart::cross_validate(t, y, options(o, static_cast<int>(t.columns.size())), g, folds, num_folds, num_threads, share_done(progress, user));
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

bart_status bart_select_variables(const bart_table* data, const double* y, const bart_options* o, int32_t num_for_average,
                                  int32_t num_permutations, int32_t num_trees, double alpha, int32_t num_threads, bart_progress progress,
                                  void* user, double* inclusion, int32_t* chosen) {
  return guarded([&] {
    const bart::Table& t = table(data);
    const bart::SelectedVariables s = bart::select_variables(t, y, options(o, static_cast<int>(t.columns.size())), num_for_average, num_permutations, num_trees,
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

}  // extern "C"
