#include "bart_core.h"
#include "bart_refits.h"

#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <array>
#include <functional>
#include <mutex>
#include <numeric>

namespace bart {

namespace {

// The share of every predictor in the trees of a model
std::vector<double> inclusion_of(const ModelResult& r, const ModelSpec& spec, int p, bool count_trees) {
  std::vector<int> counts(static_cast<std::size_t>(spec.num_samples) * p);
  count_splits(r.view(spec, p), count_trees, counts.data());
  std::vector<double> share(p, 0.0);
  double total = 0;
  for (int j = 0; j < p; j++) {
    for (int g = 0; g < spec.num_samples; g++) {
      share[j] += counts[static_cast<std::size_t>(j) * spec.num_samples + g];
    }
    total += share[j];
  }
  for (double& v : share) {
    v /= total;
  }
  return share;
}

double sum_of_squared_differences(const std::vector<double>& a, const std::vector<double>& b) {
  double sum = 0;
  for (std::size_t i = 0; i < a.size(); i++) {
    sum += (a[i] - b[i]) * (a[i] - b[i]);
  }
  return sum;
}

int num_misclassified(const std::vector<double>& y, const std::vector<double>& prob, double prob_rule) {
  int num = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    num += (prob[i] > prob_rule) != (y[i] == 1);
  }
  return num;
}

std::vector<double> posterior_mean(const ModelResult& r, const ModelSpec& spec, int p, const std::vector<double>& x, int n) {
  std::vector<double> mean(n);
  predict(r.view(spec, p), r.scale, x.data(), n, 1, nullptr, mean.data());
  return mean;
}

// Every part of the data that a fold needs
struct Fold {
  std::shared_ptr<const Predictors> x;
  std::vector<double> y, x_test, y_test;
  std::vector<int> test;
  double sample_var_y = NaN;
};

// The folds that some build is using. Builds of one fold follow each other, so few are in memory at a time.
class Folds {
 public:
  Folds(const TrainingData& data, const std::vector<int>& fold, int num_folds, bool classification)
      : data_(data), fold_(fold), classification_(classification), slots_(num_folds) {
    if (static_cast<int>(fold.size()) != data.x->n()) {
      throw std::invalid_argument("cross-validation needs a fold per record");
    }
  }
  std::shared_ptr<const Fold> get(int f) {
    Slot& slot = slots_[f];
    const std::lock_guard<std::mutex> lock(slot.mutex);
    std::shared_ptr<const Fold> out = slot.fold.lock();
    if (!out) {
      out = make(f);
      slot.fold = out;
    }
    return out;
  }

 private:
  struct Slot {
    std::mutex mutex;
    std::weak_ptr<const Fold> fold;
  };
  std::shared_ptr<const Fold> make(int f) const {
    auto out = std::make_shared<Fold>();
    std::vector<int> train;
    for (int i = 0; i < data_.x->n(); i++) {
      (fold_[i] == f + 1 ? out->test : train).push_back(i);
    }
    out->x = std::make_shared<const Predictors>(rows_of(*data_.x, train), static_cast<int>(train.size()), data_.x->p());
    out->y = rows_of(data_.y, train);
    out->x_test = rows_of(*data_.x, out->test);
    out->y_test = rows_of(data_.y, out->test);
    if (!classification_) {
      out->sample_var_y = data_.prior_variance.estimate(*out->x, out->y);
    }
    return out;
  }

  const TrainingData& data_;
  const std::vector<int>& fold_;
  bool classification_;
  std::vector<Slot> slots_;
};

// The interaction groups of a model of some columns: the groups' columns that are left, by their new numbers
std::vector<std::vector<int>> groups_of_columns(const std::vector<std::vector<int>>& groups, const std::vector<int>& cols) {
  std::vector<std::vector<int>> out;
  for (const std::vector<int>& group : groups) {
    std::vector<int> left;
    for (int j : group) {
      const auto at = std::find(cols.begin(), cols.end(), j);
      if (at != cols.end()) {
        left.push_back(static_cast<int>(at - cols.begin()));
      }
    }
    if (!left.empty()) {
      out.push_back(left);
    }
  }
  return out;
}

// The response of build b of a variable selection: builds from num_for_average on have it permuted
std::vector<double> selection_response(const std::vector<double>& y, int b, int num_for_average, std::int32_t seed) {
  std::vector<double> out = y;
  if (b >= num_for_average) {
    Rng(seed).shuffle(out);
  }
  return out;
}

// The matrix of permuted_inclusion_proportions from the proportions of every build
std::vector<double> average_first_rows(const std::vector<std::vector<double>>& props, int num_for_average, int p) {
  const int num_permuted = static_cast<int>(props.size()) - num_for_average;
  std::vector<double> out(static_cast<std::size_t>(num_permuted + 1) * p, 0.0);
  for (int j = 0; j < p; j++) {
    double* col = out.data() + static_cast<std::size_t>(j) * (num_permuted + 1);
    for (int b = 0; b < num_for_average; b++) {
      col[0] += props[b][j];
    }
    col[0] /= num_for_average;
    for (int b = 0; b < num_permuted; b++) {
      col[b + 1] = props[num_for_average + b][j];
    }
  }
  return out;
}

}  // namespace

std::vector<int> random_folds(int n, int num_folds, std::int32_t seed) {
  std::vector<double> order(n);
  std::iota(order.begin(), order.end(), 0.0);
  Rng(derive_seed(seed, 1LL << 40)).shuffle(order);  // not the stream of a model with this seed
  std::vector<int> fold(n);
  for (int at = 0; at < n; at++) {
    fold[static_cast<int>(order[at])] = static_cast<int>(static_cast<long long>(at) * num_folds / n) + 1;
  }
  return fold;
}

std::vector<ModelResult> replicates(const ModelSpec& spec, const TrainingData& data, int num_models, int num_threads,
                                    const Progress& between_slices) {
  std::vector<ModelResult> models(num_models);
  run_builds(
      num_models, spec.num_chains, num_threads, "model",
      [&](int b) {
        return Build{seeded(spec, BuildSeeds(spec, b).model), data.x, data.y, false, [&models, b](const ModelResult& r) { models[b] = r; }};
      },
      between_slices);
  return models;
}

std::vector<double> replicate_inclusion(const ModelSpec& spec, const TrainingData& data, int num_models, bool count_trees,
                                        int num_threads, const Progress& between_slices) {
  const int p = data.x->p();
  std::vector<double> out(static_cast<std::size_t>(num_models) * p);
  run_builds(
      num_models, spec.num_chains, num_threads, "model",
      [&](int b) {
        return Build{seeded(spec, BuildSeeds(spec, b).model), data.x, data.y, false, [&, b](const ModelResult& r) {
                       const std::vector<double> share = inclusion_of(r, spec, p, count_trees);
                       for (int j = 0; j < p; j++) {
                         out[static_cast<std::size_t>(j) * num_models + b] = share[j];
                       }
                     }};
      },
      between_slices);
  return out;
}

std::vector<int> replicate_interactions(const ModelSpec& spec, const TrainingData& data, int num_models, int num_threads,
                                        const Progress& between_slices) {
  const int p = data.x->p();
  const std::size_t size = static_cast<std::size_t>(p) * p;
  std::vector<int> out(size * num_models, 0);
  run_builds(
      num_models, spec.num_chains, num_threads, "model",
      [&](int b) {
        return Build{seeded(spec, BuildSeeds(spec, b).model), data.x, data.y, false,
                     [&, b](const ModelResult& r) { count_interactions(r.view(spec, p), out.data() + size * b); }};
      },
      between_slices);
  return out;
}

std::vector<double> rmse_by_num_trees(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& num_trees,
                                      int num_replicates, bool in_sample, double held_out, int num_threads,
                                      const Progress& between_slices) {
  const int n = data.x->n(), p = data.x->p(), num_held_out = static_cast<int>(held_out * n);
  std::vector<double> rmse(num_trees.size() * num_replicates, NaN);
  run_builds(
      static_cast<int>(rmse.size()), spec.num_chains, num_threads, "model",
      [&](int b) {
        const BuildSeeds seeds(spec, b);
        Build build;
        build.spec = seeded(spec, seeds.model);
        build.spec.settings.num_trees = num_trees[b / num_replicates];
        if (in_sample) {
          build.x = data.x;
          build.y = data.y;
          build.in_sample = true;
          build.use = [&rmse, &data, b, n](const ModelResult& r) {
            rmse[b] = std::sqrt(sum_of_squared_differences(data.y, r.in_sample_mean) / n);
          };
          return build;
        }
        std::vector<double> order(n);
        std::iota(order.begin(), order.end(), 0.0);
        Rng(seeds.draws).shuffle(order);
        std::vector<int> rows(order.begin(), order.end());
        const std::vector<int> test(rows.begin(), rows.begin() + num_held_out);
        std::vector<int> train(rows.begin() + num_held_out, rows.end());
        std::sort(train.begin(), train.end());
        build.x = std::make_shared<const Predictors>(rows_of(*data.x, train), n - num_held_out, p);
        build.y = rows_of(data.y, train);
        build.spec.settings.sample_var_y = data.prior_variance.estimate(*build.x, build.y);
        build.use = [&rmse, b, p, s = build.spec, x = rows_of(*data.x, test), y = rows_of(data.y, test)](const ModelResult& r) {
          const int m = static_cast<int>(y.size());
          rmse[b] = std::sqrt(sum_of_squared_differences(y, posterior_mean(r, s, p, x, m)) / m);
        };
        return build;
      },
      between_slices);
  return rmse;
}

std::vector<double> permuted_inclusion_proportions(const ModelSpec& spec, const TrainingData& data, int num_for_average,
                                                   int num_permuted, int num_threads, const Progress& between_slices) {
  const int p = data.x->p();
  std::vector<std::vector<double>> props(num_for_average + num_permuted);
  run_builds(
      num_for_average + num_permuted, spec.num_chains, num_threads, "variable importance build",
      [&](int b) {
        const BuildSeeds seeds(spec, b);
        Build build;
        build.spec = seeded(spec, seeds.model);
        build.x = data.x;
        build.y = selection_response(data.y, b, num_for_average, seeds.draws);
        if (b >= num_for_average && !spec.settings.classification) {
          build.spec.settings.sample_var_y = data.prior_variance.estimate(*data.x, build.y);
        }
        build.use = [&, b](const ModelResult& r) { props[b] = inclusion_of(r, spec, p, false); };
        return build;
      },
      between_slices);
  return average_first_rows(props, num_for_average, p);
}

std::vector<double> permuted_fit(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& columns, int num_permuted,
                                 double prob_rule, int num_threads, const Progress& between_slices) {
  const int n = data.x->n(), p = data.x->p();
  const bool classification = spec.settings.classification;
  const double mean = std::accumulate(data.y.begin(), data.y.end(), 0.0) / n;
  double sst = 0;
  for (double v : data.y) {
    sst += (v - mean) * (v - mean);
  }
  std::vector<double> fit(num_permuted);
  run_builds(
      num_permuted, spec.num_chains, num_threads, "covariate importance permutation build",
      [&](int b) {
        const BuildSeeds seeds(spec, b);
        Rng rng(seeds.draws);
        Build build;
        build.spec = seeded(spec, seeds.model);
        build.x = data.x;
        build.y = data.y;
        build.in_sample = true;
        if (columns.empty()) {
          rng.shuffle(build.y);
        } else {
          std::vector<double> x(data.x->column(0), data.x->column(0) + static_cast<std::size_t>(n) * p), order(n);
          std::iota(order.begin(), order.end(), 0.0);
          rng.shuffle(order);
          for (int j : columns) {
            for (int i = 0; i < n; i++) {
              x[static_cast<std::size_t>(j) * n + i] = data.x->column(j)[static_cast<int>(order[i])];
            }
          }
          build.x = std::make_shared<const Predictors>(std::move(x), n, p);
        }
        if (!classification) {
          build.spec.settings.sample_var_y = data.prior_variance.estimate(*build.x, build.y);
        }
        // the fit to the response that the model was given: for a permuted response that is the permuted one
        build.use = [&, b, y = build.y](const ModelResult& r) {
          fit[b] = classification ? num_misclassified(y, r.in_sample_mean, prob_rule) / static_cast<double>(n)
                                  : 1 - sum_of_squared_differences(y, r.in_sample_mean) / sst;
        };
        return build;
      },
      between_slices);
  return fit;
}

std::vector<double> cross_validate(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& fold, int num_folds,
                                   const std::vector<GridPoint>& grid, int num_threads, const Progress& between_slices) {
  const int n = data.x->n(), p = data.x->p(), num_points = static_cast<int>(grid.size());
  Folds folds(data, fold, num_folds, spec.settings.classification);
  // the seeds of a fold are the same for every point; they are drawn here as an unseeded model has fresh ones
  std::vector<std::int32_t> seeds(num_folds);
  for (int f = 0; f < num_folds; f++) {
    seeds[f] = BuildSeeds(spec, f).model;
  }
  std::vector<double> out(static_cast<std::size_t>(n) * num_points, NaN);
  run_builds(
      num_folds * num_points, spec.num_chains, num_threads, num_points == 1 ? "cross-validation fold" : "cross-validation build",
      [&](int b) {
        const int f = b / num_points, g = b % num_points;
        const std::shared_ptr<const Fold> data_of_fold = folds.get(f);
        Build build;
        build.spec = seeded(spec, seeds[f]);
        Settings& s = build.spec.settings;
        s.k = grid[g].k;
        s.nu = grid[g].nu;
        s.chisq_quantile = grid[g].chisq_quantile;
        s.alpha = grid[g].alpha;
        s.num_trees = grid[g].num_trees;
        s.sample_var_y = data_of_fold->sample_var_y;
        build.x = data_of_fold->x;
        build.y = data_of_fold->y;
        build.use = [&out, n, p, g, spec = build.spec, data_of_fold](const ModelResult& r) {
          const std::vector<double> mean =
              posterior_mean(r, spec, p, data_of_fold->x_test, static_cast<int>(data_of_fold->test.size()));
          for (std::size_t i = 0; i < mean.size(); i++) {
            out[static_cast<std::size_t>(g) * n + data_of_fold->test[i]] = mean[i];
          }
        };
        return build;
      },
      between_slices);
  return out;
}

namespace {

// How many of num_permuted null values may be at least as large as a selected one. The observed value is one of num_permuted + 1 that are
// equally likely in any order under the null hypothesis, so (1 + this) / (num_permuted + 1) may not be above alpha (Phipson and Smyth 2010). -1 if
// there are too few permutations for any selection at this alpha. The small number added is for an alpha * (num_permuted + 1) that is
// a whole number but for rounding.
int max_null_as_large(int num_permuted, double alpha) {
  return std::min(static_cast<int>(std::floor(alpha * (num_permuted + 1.0) + 1e-8)) - 1, num_permuted);
}

// The value that another one must exceed for at most max_as_large of these to be at least as large: the (max_as_large + 1)-th largest
double cutoff_above(std::vector<double> null_values, int max_as_large) {
  if (max_as_large < 0) {
    return INF;
  }
  if (max_as_large >= static_cast<int>(null_values.size())) {
    return 0;  // anything goes; proportions and the constant of the global SE rule are not negative
  }
  const auto at = null_values.begin() + max_as_large;
  std::nth_element(null_values.begin(), at, null_values.end(), std::greater<double>());
  return *at;
}

}  // namespace

Selection select_variables(const std::vector<double>& proportions, int p, double alpha) {
  const int rows = static_cast<int>(proportions.size()) / p, num_permuted = rows - 1;
  const int max_as_large = max_null_as_large(num_permuted, alpha);
  const auto of_data = [&](int j) { return proportions[static_cast<std::size_t>(j) * rows]; };
  const auto permuted = [&](int b, int j) { return proportions[static_cast<std::size_t>(j) * rows + b + 1]; };
  Selection s;
  s.permuted_mean.resize(p);
  s.permuted_se.resize(p);
  const auto varies = [&](int j) { return std::isfinite(s.permuted_se[j]) && s.permuted_se[j] > 0; };
  const auto standardized = [&](double v, int j) { return (v - s.permuted_mean[j]) / s.permuted_se[j]; };
  std::vector<double> largest(num_permuted, -INF), largest_standardized(num_permuted, -INF);
  for (int j = 0; j < p; j++) {
    check_for_interrupt();
    std::vector<double> col(num_permuted);
    double sum = 0;
    for (int b = 0; b < num_permuted; b++) {
      col[b] = permuted(b, j);
      sum += col[b];
      largest[b] = std::max(largest[b], col[b]);
    }
    s.permuted_mean[j] = sum / num_permuted;
    s.permuted_se[j] = std::sqrt(sample_variance(col.data(), num_permuted));
    // a predictor whose proportion never varies (one that cannot be split on) cannot constrain the simultaneous band
    if (varies(j)) {
      for (int b = 0; b < num_permuted; b++) {
        largest_standardized[b] = std::max(largest_standardized[b], standardized(col[b], j));
      }
    }
    s.local_cutoff.push_back(cutoff_above(std::move(col), max_as_large));
  }
  s.global_max_cutoff = cutoff_above(largest, max_as_large);
  // the smallest constant, not below 0, whose band holds enough of the permutations
  s.global_se_constant = std::max(0.0, cutoff_above(largest_standardized, max_as_large));
  std::vector<int> order(p);
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return of_data(a) > of_data(b); });
  for (int j : order) {
    if (!(of_data(j) > 0)) {
      continue;
    }
    if (of_data(j) > s.local_cutoff[j]) {
      s.chosen[0].push_back(j);
    }
    if (of_data(j) > s.global_max_cutoff) {
      s.chosen[1].push_back(j);
    }
    // on the standardized scale, where the null value that gave the constant equals it exactly
    if (varies(j) ? standardized(of_data(j), j) > s.global_se_constant
                  : max_as_large >= 0 && s.permuted_se[j] == 0 && of_data(j) > s.permuted_mean[j]) {
      s.chosen[2].push_back(j);
    }
  }
  return s;
}

std::vector<double> cross_validate_selection(const SelectionCvSettings& s, const TrainingData& data, const std::vector<int>& fold,
                                             int num_folds, int num_threads, const Progress& between_slices) {
  const int p = data.x->p(), builds_per_fold = s.num_for_average + s.num_permuted;
  const bool classification = s.final.settings.classification;
  Folds folds(data, fold, num_folds, classification);
  // every fold's builds get seeds of their own
  std::vector<ModelSpec> of_fold;
  for (int f = 0; f < num_folds; f++) {
    of_fold.push_back(s.permuted.has_seed ? seeded(s.permuted, BuildSeeds(s.permuted, -1 - f).model) : s.permuted);
  }

  std::vector<std::vector<std::vector<double>>> props(num_folds, std::vector<std::vector<double>>(builds_per_fold));
  run_builds(
      num_folds * builds_per_fold, s.permuted.num_chains, num_threads, "variable importance build",
      [&](int b) {
        const int f = b / builds_per_fold, within = b % builds_per_fold;
        const std::shared_ptr<const Fold> data_of_fold = folds.get(f);
        const BuildSeeds seeds(of_fold[f], within);
        Build build;
        build.spec = seeded(of_fold[f], seeds.model);
        build.x = data_of_fold->x;
        build.y = selection_response(data_of_fold->y, within, s.num_for_average, seeds.draws);
        if (!classification) {
          build.spec.settings.sample_var_y =
              within < s.num_for_average ? data_of_fold->sample_var_y : data.prior_variance.estimate(*build.x, build.y);
        }
        build.use = [&, f, within, data_of_fold](const ModelResult& r) { props[f][within] = inclusion_of(r, s.permuted, p, false); };
        return build;
      },
      between_slices);

  std::vector<std::array<std::vector<int>, 3>> chosen(num_folds);
  for (int f = 0; f < num_folds; f++) {
    const Selection selection = select_variables(average_first_rows(props[f], s.num_for_average, p), p, s.alpha);
    std::copy(std::begin(selection.chosen), std::end(selection.chosen), chosen[f].begin());
  }

  std::vector<double> loss(static_cast<std::size_t>(num_folds) * 3);
  std::vector<int> with_model;  // fold * 3 + rule, for those that chose something
  for (int f = 0; f < num_folds; f++) {
    for (int rule = 0; rule < 3; rule++) {
      if (!chosen[f][rule].empty()) {
        with_model.push_back(f * 3 + rule);
        continue;
      }
      // nothing to predict with: the mean, or the more frequent class, of the training records
      const std::shared_ptr<const Fold> data_of_fold = folds.get(f);
      const std::vector<double>& y = data_of_fold->y;
      const double mean = std::accumulate(y.begin(), y.end(), 0.0) / static_cast<double>(y.size());
      const std::vector<double> guess(data_of_fold->y_test.size(), classification ? (mean >= 0.5 ? 1.0 : 0.0) : mean);
      loss[static_cast<std::size_t>(rule) * num_folds + f] = sum_of_squared_differences(data_of_fold->y_test, guess);
    }
  }
  run_builds(
      static_cast<int>(with_model.size()), s.final.num_chains, num_threads, "model of selected variables",
      [&](int b) {
        const int f = with_model[b] / 3, rule = with_model[b] % 3;
        const std::vector<int>& cols = chosen[f][rule];
        const int q = static_cast<int>(cols.size());
        const std::shared_ptr<const Fold> data_of_fold = folds.get(f);
        const int n = data_of_fold->x->n(), n_test = static_cast<int>(data_of_fold->test.size());
        std::vector<double> x, x_test;
        for (int j : cols) {
          x.insert(x.end(), data_of_fold->x->column(j), data_of_fold->x->column(j) + n);
          const auto col = data_of_fold->x_test.begin() + static_cast<std::ptrdiff_t>(j) * n_test;
          x_test.insert(x_test.end(), col, col + n_test);
        }
        Build build;
        build.spec = seeded(s.final, BuildSeeds(s.final, -1 - num_folds - with_model[b]).model);
        build.spec.settings.cov_split_prior.clear();
        build.spec.settings.interaction_groups = groups_of_columns(s.final.settings.interaction_groups, cols);
        build.x = std::make_shared<const Predictors>(std::move(x), n, q);
        build.y = data_of_fold->y;
        if (!classification) {
          build.spec.settings.sample_var_y = data.prior_variance.estimate(*build.x, build.y);
        }
        build.use = [&, f, rule, q, n_test, spec = build.spec, x_test = std::move(x_test), data_of_fold](const ModelResult& r) {
          const std::vector<double> mean = posterior_mean(r, spec, q, x_test, n_test);
          loss[static_cast<std::size_t>(rule) * num_folds + f] =
              classification ? num_misclassified(data_of_fold->y_test, mean, s.prob_rule)
                             : sum_of_squared_differences(data_of_fold->y_test, mean);
        };
        return build;
      },
      between_slices);
  return loss;
}

}  // namespace bart
