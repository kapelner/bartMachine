#include "bart_core.h"
#include "bart_held_out.h"

#include "bart_elementary.h"
#include "bart_gpu.h"
#include "bart_ordinal.h"
#include "bart_parallel.h"
#include "bart_rng.h"
#include "bart_soft.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace {

void held_out_check(bool fine, const char* problem) {
  if (!fine) {
    throw std::invalid_argument(problem);
  }
}

struct FoldRows {
  std::vector<int> train, test;
};
std::vector<FoldRows> rows_by_fold(const HeldOutOptions& o, int n) {
  held_out_check(static_cast<int>(o.fold.size()) == n && o.num_folds >= 2, "held-out predictions need at least two folds, and a fold per record");
  std::vector<FoldRows> out(o.num_folds);
  for (int i = 0; i < n; i++) {
    held_out_check(o.fold[i] >= 1 && o.fold[i] <= o.num_folds, "the folds must be numbered 1, 2, ...");
    for (int f = 0; f < o.num_folds; f++) {
      (o.fold[i] == f + 1 ? out[f].test : out[f].train).push_back(i);
    }
  }
  for (const FoldRows& rows : out) {
    held_out_check(!rows.test.empty() && !rows.train.empty(), "every fold must have records, but not all of them");
  }
  return out;
}

template <class T>
std::vector<T> at_rows(const std::vector<T>& columns, int n, const std::vector<int>& rows) {
  std::vector<T> out;
  out.reserve(columns.size() / static_cast<std::size_t>(n) * rows.size());
  for (std::size_t first = 0; first < columns.size(); first += static_cast<std::size_t>(n)) {
    for (const int i : rows) {
      out.push_back(columns[first + i]);
    }
  }
  return out;
}

// The m x columns values of the records `rows` into an n x columns matrix
void put_rows(const std::vector<double>& from, const std::vector<int>& rows, int n, std::vector<double>& to) {
  const std::size_t m = rows.size(), columns = m > 0 ? from.size() / m : 0;
  for (std::size_t j = 0; j < columns; j++) {
    for (std::size_t i = 0; i < m; i++) {
      to[j * n + rows[i]] = from[j * m + i];
    }
  }
}

void allocate_held_out(HeldOut& out, int n, int R, const HeldOutOptions& o, bool scores) {
  out.scores = PredictiveScores(scores ? n : 0);
  out.mean.assign(n, NaN);
  out.num_replicates = R;
  out.replicates.assign(static_cast<std::size_t>(n) * R, NaN);
  out.survival.assign(static_cast<std::size_t>(n) * o.times.size(), NaN);
  if (!o.times.empty()) {
    out.cumulative_hazard.assign(n, NaN);
    out.hazard_variance.assign(n, NaN);
  }
}

// The results of a fold into those of all records
void store_fold(const HeldOut& part, const std::vector<int>& rows, int n, HeldOut& out) {
  if (!part.scores.below.empty()) {
    put_rows(part.scores.below, rows, n, out.scores.below);
    put_rows(part.scores.at_most, rows, n, out.scores.at_most);
    put_rows(part.scores.ln_density, rows, n, out.scores.ln_density);
  }
  put_rows(part.mean, rows, n, out.mean);
  put_rows(part.replicates, rows, n, out.replicates);
  put_rows(part.survival, rows, n, out.survival);
  put_rows(part.cumulative_hazard, rows, n, out.cumulative_hazard);
  put_rows(part.hazard_variance, rows, n, out.hazard_variance);
}

// The K x n curves of the survival models as n x K
std::vector<double> curves_by_record(const std::vector<double>& curves, int n, int K) {
  std::vector<double> out(curves.size());
  for (int i = 0; i < n; i++) {
    for (int j = 0; j < K; j++) {
      out[static_cast<std::size_t>(j) * n + i] = curves[static_cast<std::size_t>(i) * K + j];
    }
  }
  return out;
}

// Everything about the records of a regression from their posterior draws. errors: of a model with nonparametric ones, else null
HeldOut describe_regression(const std::vector<double>& draws, const std::vector<double>& variances, const ErrorDraws* errors, double range, int G,
                            const std::vector<double>& y, const std::vector<double>& upper, bool log_response, int R, std::int32_t seed, const HeldOutOptions& o) {
  const int m = static_cast<int>(y.size());
  HeldOut out;
  out.num_replicates = R;
  out.scores = errors != nullptr ? error_mixture_scores(*errors, draws, y, range, 1) : normal_scores(draws, variances, y, upper, G, 1);
  for (int i = 0; log_response && i < m; i++) {
    out.scores.ln_density[i] -= y[i];  // the density of exp(y)
  }
  if (R > 0) {
    out.replicates = errors != nullptr ? error_mixture_replicates(*errors, draws, m, range, R, seed) : normal_replicates(draws, variances, m, G, log_response, R, seed);
  }
  if (!o.times.empty()) {
    held_out_check(errors == nullptr && variances.size() == draws.size(), "survival needs a model of censored times");
    const EventCurves curves = aft_curves(draws, variances, m, G, o.times, o.log_time, NaN, 0.95, 1);
    out.survival = curves_by_record(curves.survival_mean, m, static_cast<int>(o.times.size()));
    out.cumulative_hazard = normal_scores(draws, variances, y, std::vector<double>(m, INF), G, 1).ln_density;
    for (double& h : out.cumulative_hazard) {
      h = -h;
    }
    out.hazard_variance = out.cumulative_hazard;
  }
  return out;
}

// Some rows of columns of data, which stay valid while this lives
class DataRows {
 public:
  DataRows(const std::vector<DataColumn>& from, const std::vector<int>& rows) : numbers_(from.size()), integers_(from.size()), columns_(from) {
    for (std::size_t j = 0; j < from.size(); j++) {
      const bool numbers = from[j].numbers != nullptr;
      for (const int i : rows) {
        if (numbers) {
          numbers_[j].push_back(from[j].numbers[i]);
        } else {
          integers_[j].push_back(from[j].integers[i]);
        }
      }
      columns_[j].numbers = numbers ? numbers_[j].data() : nullptr;
      columns_[j].integers = numbers ? nullptr : integers_[j].data();
    }
  }
  DataRows(const DataRows&) = delete;
  DataRows& operator=(const DataRows&) = delete;
  const std::vector<DataColumn>& columns() const { return columns_; }

 private:
  std::vector<std::vector<double>> numbers_;
  std::vector<std::vector<int>> integers_;
  std::vector<DataColumn> columns_;
};

// Each fold of a model on columns of data in turn: use(fold, rows, options of its model, between_slices)
template <class ModelOptions, class Use>
void for_folds(const ModelOptions& model, const HeldOutOptions& o, const std::vector<FoldRows>& folds, const Progress& between_slices, const Use& use) {
  for (int f = 0; f < o.num_folds; f++) {
    ModelOptions m = model;
    m.has_seed = true;
    m.seed = refit_seed(o.seed, f + 1LL);
    m.num_chains = std::max(1, m.num_chains);
    use(f, folds[f], m, [&between_slices, f](const std::vector<int>&) {
      if (between_slices) {
        between_slices(f);
      }
    });
    if (between_slices) {
      between_slices(f + 1);
    }
  }
}

// The seed of the replicates of fold f: not a stream of its model
std::int32_t replicate_seed(const HeldOutOptions& o, int f) { return derive_seed(o.seed, (1LL << 42) + f); }

// Positions (1-based) in a grid: the first time at or after each, the last one for times beyond it
std::vector<int> positions_within(const std::vector<double>& grid, const std::vector<double>& time) {
  std::vector<int> out;
  for (const double t : time) {
    const std::ptrdiff_t at = std::lower_bound(grid.begin(), grid.end(), t) - grid.begin();
    out.push_back(static_cast<int>(std::min(at, static_cast<std::ptrdiff_t>(grid.size()) - 1)) + 1);
  }
  return out;
}

}  // namespace

HeldOut held_out(const ModelSpec& spec, const HeldOutData& data, const HeldOutOptions& o, int num_threads, const Progress& between_slices) {
  const int n = data.x->n(), p = data.x->p(), G = spec.num_samples;
  const bool classification = spec.settings.classification, soft = !std::isnan(data.soft_bandwidth);
  held_out_check(static_cast<int>(data.y.size()) == n, "there must be a response per record");
  held_out_check(data.parts.num_levels == 0 && data.parts.treatment.empty(), "held_out is for regression and binary classification");
  held_out_check(!classification || (o.num_replicates == 0 && o.times.empty()), "replicates and survival are for regression");
  held_out_check(!soft || !data.parts.any(), "soft splits do not go with additions to the sampler");
  const std::vector<FoldRows> folds = rows_by_fold(o, n);
  const int R = std::min(o.num_replicates, G);
  HeldOut out;
  allocate_held_out(out, n, R, o, !classification);
  std::vector<int> columns(p);
  std::iota(columns.begin(), columns.end(), 0);

  // the data and settings of the model of a fold
  struct Task {
    ModelSpec spec;
    std::shared_ptr<const Predictors> x;
    std::vector<double> y;
    Augmentation parts;
    std::vector<int> test_groups;
  };
  const auto task_of = [&](int f) {
    const std::vector<int>& train = folds[f].train;
    const bool wide = p >= static_cast<int>(train.size());
    Task t;
    t.spec = seeded(spec, refit_seed(o.seed, f + 1LL));
    t.x = std::make_shared<const Predictors>(*data.x, train, columns);
    t.y = rows_of(data.y, train);
    if (!classification) {
      held_out_check(*std::max_element(t.y.begin(), t.y.end()) > *std::min_element(t.y.begin(), t.y.end()),
                     "the responses of the other folds are all equal, so there is nothing to model: use fewer or other folds");
      PriorVariance prior = data.prior_variance;
      if (prior.from != PriorVariance::From::given && wide) {
        prior.from = PriorVariance::From::variance;
      }
      t.spec.settings.sample_var_y = VarianceEstimator(prior, *t.x).estimate(t.y);
    }
    t.parts = data.parts;
    t.parts.linear_x = at_rows(data.parts.linear_x, n, train);
    t.parts.upper = at_rows(data.parts.upper, n, train);
    if (data.parts.num_groups > 0) {  // the groups that are left, by new numbers
      std::vector<int> code(data.parts.num_groups, -1);
      for (const int i : train) {
        code[data.parts.group[i]] = 0;
      }
      t.parts.num_groups = 0;
      for (int& c : code) {
        c = c == 0 ? t.parts.num_groups++ : -1;
      }
      t.parts.group.clear();
      for (const int i : train) {
        t.parts.group.push_back(code[data.parts.group[i]]);
      }
      for (const int i : folds[f].test) {
        t.test_groups.push_back(code[data.parts.group[i]]);
      }
    }
    if (data.parts.errors.on) {
      t.parts.errors.largest_residual = largest_residual(*t.x, t.y, data.prior_variance.impute, wide ? PriorVariance::From::variance : data.prior_variance.s_sq_y);
    }
    return t;
  };
  const auto store = [&](int f, const std::vector<double>& draws, const std::vector<double>& mean, const std::vector<double>& variances, const ErrorDraws* errors,
                         double range) {
    const std::vector<int>& test = folds[f].test;
    HeldOut part;
    if (!classification) {
      part = describe_regression(draws, variances, errors, range, G, rows_of(data.y, test), at_rows(data.parts.upper, n, test), data.log_response, R,
                                 replicate_seed(o, f), o);
    }
    part.mean = mean;
    store_fold(part, test, n, out);
  };

  if (soft) {
    soft::SoftSettings settings;
    settings.bandwidth_mean = data.soft_bandwidth;
    for (int f = 0; f < o.num_folds; f++) {
      const Task t = task_of(f);
      std::vector<int> all(t.x->n());
      std::iota(all.begin(), all.end(), 0);
      const auto slices = [&between_slices, f](const std::vector<int>&) {
        if (between_slices) {
          between_slices(f);
        }
      };
      const soft::SoftModelResult r = soft::build_soft_model(t.spec, settings, rows_of(*t.x, all).data(), t.x->n(), p, t.y, false, num_threads, slices);
      const std::vector<double> x_test = rows_of(*data.x, folds[f].test);
      const int m = static_cast<int>(folds[f].test.size());
      std::vector<double> draws(static_cast<std::size_t>(m) * G), mean(m);
      soft::predict_soft(r.forest, r.scale, x_test.data(), m, num_threads, draws.data(), mean.data());
      store(f, draws, mean, r.kept_sigsqs, nullptr, 1);
      if (between_slices) {
        between_slices(f + 1);
      }
    }
    return out;
  }

  run_builds(
      o.num_folds, spec.num_chains, num_threads, "cross-validation fold",
      [&](int f) {
        auto t = std::make_shared<const Task>(task_of(f));
        std::shared_ptr<const AugmentedPlan> plan;
        Build build;
        build.x = t->x;
        if (data.parts.any()) {
          plan = std::make_shared<const AugmentedPlan>(plan_augmented_model(t->spec, t->parts, t->x->n(), t->y));
          build.spec = plan->spec;
          build.y = plan->y;
        } else {
          build.spec = t->spec;
          build.y = t->y;
        }
        build.use = [&, f, t, plan, used = build.spec](const ModelResult& r) {
          const CpuOnly same_bits;
          const std::vector<int>& test = folds[f].test;
          const int m = static_cast<int>(test.size());
          const std::vector<double> x_test = rows_of(*data.x, test);
          if (!plan) {
            std::vector<double> draws(static_cast<std::size_t>(m) * G), mean(m);
            predict(r.view(used, p), r.scale, x_test.data(), m, 1, draws.data(), mean.data());
            store(f, draws, mean, r.kept_sigsqs, nullptr, 1);
            return;
          }
          const AugmentedFit fit = plan->fit_of(r);
          const ForestArrays& a = r.second_forest;
          const ForestView second = {G, data.parts.variance_trees, p, a.tree_start.data(), a.split_attribute.data(), a.value.data(), a.left_child.data(),
                                     a.missing_right.data()};
          const std::vector<double> linear = at_rows(data.parts.linear_x, n, test);
          const AugmentedPosterior q = augmented_posterior(r.view(used, p), fit.heteroskedastic ? &second : nullptr, fit, x_test.data(), m, linear.data(),
                                                           t->test_groups.empty() ? nullptr : t->test_groups.data(), false, 1);
          store(f, q.draws, q.mean, q.noise_variance, fit.errors.any() ? &fit.errors : nullptr, fit.scale.y_max - fit.scale.y_min);
        };
        return build;
      },
      between_slices);
  return out;
}

HeldOut held_out_counts(const std::vector<DataColumn>& covariates, int n, const double* y, const CountOptions& model, const HeldOutOptions& o, int num_threads,
                        const Progress& between_slices) {
  const std::vector<FoldRows> folds = rows_by_fold(o, n);
  const std::vector<double> all_y(y, y + n);
  HeldOut out;
  for_folds(model, o, folds, between_slices, [&](int f, const FoldRows& rows, CountOptions& m, const BetweenSlices& slices) {
    const int num_test = static_cast<int>(rows.test.size());
    const DataRows train(covariates, rows.train), test(covariates, rows.test);
    m.exposure = at_rows(model.exposure, n, rows.train);
    const std::vector<double> exposure = at_rows(model.exposure, n, rows.test), y_test = at_rows(all_y, n, rows.test);
    const CountFit fit = fit_count(train.columns(), static_cast<int>(rows.train.size()), at_rows(all_y, n, rows.train).data(), m, num_threads, slices);
    const ModelView view = view_of(fit.model);
    const int G = view.forest.num_samples, R = std::min(o.num_replicates, G);
    if (f == 0) {
      allocate_held_out(out, n, R, o, true);
    }
    const CountPrediction p = count_at(view, fit.ln_base_rate, fit.dispersion.empty() ? nullptr : fit.dispersion.data(), fit.features, test.columns(), num_test,
                                       exposure.empty() ? nullptr : exposure.data(), 0.95, true, num_threads);
    HeldOut part;
    part.mean = p.mean.mean;
    part.scores = count_scores(p.mean_draws, fit.dispersion, y_test, G, num_threads);
    if (R > 0) {
      part.replicates = count_replicates(p.mean_draws, fit.dispersion, num_test, G, R, replicate_seed(o, f));
    }
    store_fold(part, rows.test, n, out);
  });
  return out;
}

HeldOut held_out_hurdle(const std::vector<DataColumn>& covariates, int n, const double* y, const HurdleOptions& model, const HeldOutOptions& o, int num_threads,
                        const Progress& between_slices) {
  const std::vector<FoldRows> folds = rows_by_fold(o, n);
  const std::vector<double> all_y(y, y + n);
  HeldOut out;
  for_folds(model, o, folds, between_slices, [&](int f, const FoldRows& rows, const HurdleOptions& m, const BetweenSlices& slices) {
    const int num_test = static_cast<int>(rows.test.size());
    const DataRows train(covariates, rows.train), test(covariates, rows.test);
    const HurdleFit fit = fit_hurdle(train.columns(), static_cast<int>(rows.train.size()), at_rows(all_y, n, rows.train).data(), m, num_threads, slices);
    const ModelView zero = view_of(fit.zero_model), positive = view_of(fit.positive_model);
    const int G = zero.forest.num_samples, R = std::min(o.num_replicates, G);
    if (f == 0) {
      allocate_held_out(out, n, R, o, true);
    }
    const HurdlePrediction p = hurdle_at(zero, positive, m.log_transform, fit.features, test.columns(), num_test, 0.95, replicate_seed(o, f), R > 0, num_threads);
    HeldOut part;
    part.mean = p.mean.mean;
    part.scores = hurdle_scores_at(zero, positive, m.log_transform, fit.features, test.columns(), num_test, at_rows(all_y, n, rows.test), num_threads);
    if (R > 0) {
      part.replicates = some_draws(p.draws.predictive, num_test, G, R);
    }
    store_fold(part, rows.test, n, out);
  });
  return out;
}

HeldOut discrete_survival(const std::vector<double>& curves, const std::vector<double>& grid, const std::vector<double>& time, const std::vector<double>& at) {
  const std::size_t n = time.size(), K = grid.size();
  held_out_check(n >= 1 && K >= 1 && curves.size() == n * K, "discrete survival: there must be a curve per record, on the grid");
  HeldOut out;
  for (const double t : at) {
    const std::ptrdiff_t steps = std::upper_bound(grid.begin(), grid.end(), t) - grid.begin();
    for (std::size_t i = 0; i < n; i++) {
      out.survival.push_back(steps > 0 ? curves[static_cast<std::size_t>(steps - 1) * n + i] : 1);
    }
  }
  CumulativeHazards h = cumulative_hazards(curves, positions_within(grid, time));
  out.cumulative_hazard = std::move(h.hazard);
  out.hazard_variance = std::move(h.variance);
  return out;
}

HeldOut held_out_survival(const std::vector<DataColumn>& covariates, int n, const double* time, const int* event, const EventOptions& model,
                          const std::vector<double>& grid, const HeldOutOptions& o, int num_threads, const Progress& between_slices) {
  held_out_check(!o.times.empty() && !grid.empty(), "held-out survival needs a grid, and times at which it is wanted");
  const std::vector<FoldRows> folds = rows_by_fold(o, n);
  const std::vector<int> all_event(event, event + n), position = positions_within(grid, std::vector<double>(time, time + n));
  std::vector<double> moved(n);
  for (int i = 0; i < n; i++) {
    held_out_check(event[i] == 0 || event[i] == 1, "held-out survival is for one type of event");
    moved[i] = grid[position[i] - 1];
  }
  HeldOut out;
  allocate_held_out(out, n, 0, o, false);
  for_folds(model, o, folds, between_slices, [&](int, const FoldRows& rows, EventOptions& m, const BetweenSlices& slices) {
    m.num_time_points = 0;
    const DataRows train(covariates, rows.train), test(covariates, rows.test);
    const EventFit fit = fit_events(train.columns(), static_cast<int>(rows.train.size()), at_rows(moved, n, rows.train).data(),
                                    at_rows(all_event, n, rows.train).data(), m, num_threads, slices);
    const int num_test = static_cast<int>(rows.test.size());
    const EventCurves curves = event_curves_at({view_of(fit.models[0])}, fit.features, fit.times, test.columns(), num_test, NaN, 0.95, num_threads);
    const std::vector<double> own_time = at_rows(moved, n, rows.test);
    // on the grid of all records, where this model's curves are step functions
    const HeldOut on_grid = discrete_survival(curves_by_record(curves.survival_mean, num_test, static_cast<int>(fit.times.size())), fit.times, own_time, grid);
    store_fold(discrete_survival(on_grid.survival, grid, own_time, o.times), rows.test, n, out);
  });
  out.mean.clear();
  return out;
}

std::vector<double> times_to_check(const std::vector<double>& grid, const std::vector<double>& time, const std::vector<int>& event, int most) {
  held_out_check(!time.empty() && time.size() == event.size() && most >= 1, "there must be a time and an event indicator per record");
  std::vector<double> all = grid, candidates;
  for (std::size_t i = 0; grid.empty() && i < time.size(); i++) {
    if (event[i] == 1) {
      all.push_back(time[i]);
    }
  }
  std::sort(all.begin(), all.end());
  for (const double t : all) {
    if (t > 0 && (candidates.empty() || t > candidates.back())) {
      candidates.push_back(t);
    }
  }
  held_out_check(!candidates.empty(), "there is no positive time to compare survival at");
  std::vector<double> sorted = time;
  std::sort(sorted.begin(), sorted.end());
  const double last = sorted[(9 * sorted.size() + 9) / 10 - 1];  // the ceil(0.9 n)-th smallest
  const std::size_t up_to_last = static_cast<std::size_t>(std::upper_bound(candidates.begin(), candidates.end(), last) - candidates.begin());
  const std::size_t early = std::max(up_to_last, static_cast<std::size_t>(1)), wanted = std::min(early, static_cast<std::size_t>(most));
  std::vector<double> out;
  for (std::size_t k = 1; k <= wanted; k++) {  // the last one included
    out.push_back(candidates[k * early / wanted - 1]);
  }
  return out;
}

}  // namespace bart
