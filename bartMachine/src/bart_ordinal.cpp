#include "bart_core.h"
#include "bart_ordinal.h"

#include "bart_diagnostics.h"
#include "bart_multiclass.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <array>
#include <cmath>
#include <numeric>

namespace bart {

namespace ordinal_detail {

std::int32_t base_seed(const ModelSpec& spec) { return spec.has_seed ? spec.seed : fresh_seed(); }

// A random order of n records (from 0)
std::vector<int> permutation(int n, std::int32_t seed) {
  std::vector<int> out = random_folds(n, n, seed);
  for (int& i : out) {
    i--;
  }
  return out;
}

template <class T>
std::vector<T> some_rows(const std::vector<T>& columns, int n, const std::vector<int>& rows) {
  std::vector<T> out;
  for (std::size_t first = 0; first < columns.size(); first += n) {
    for (int i : rows) {
      out.push_back(columns[first + i]);
    }
  }
  return out;
}

void check_data(const OrdinalData& data) {
  const Augmentation& a = data.parts;
  const std::size_t n = data.x->n();
  if (a.num_levels < 3 || a.level.size() != n || a.linear_x.size() != n * a.num_linear || (a.num_groups > 0 && a.group.size() != n) ||
      a.variance_trees > 0 || !a.upper.empty() || !a.treatment.empty()) {
    throw std::invalid_argument("these functions need an ordinal response of at least 3 levels, whose only other parts can be linear covariates and random intercepts");
  }
  for (int k : a.level) {
    if (k < 0 || k >= a.num_levels) {
      throw std::invalid_argument("the levels must be coded 0, ..., K - 1");
    }
  }
}

void check_folds(const std::vector<int>& fold, int n, int num_folds) {
  if (static_cast<int>(fold.size()) != n || num_folds < 2) {
    throw std::invalid_argument("cross-validation needs at least two folds, and a fold per record");
  }
  for (int f : fold) {
    if (f < 1 || f > num_folds) {
      throw std::invalid_argument("the folds must be numbered 1, 2, ...");
    }
  }
}

// Records to predict: their predictors, raw linear covariates and groups
struct Rows {
  int n = 0;
  std::vector<double> x, linear;
  std::vector<int> group;
};
Rows all_rows(const Predictors& x, const Augmentation& parts) {
  Rows out;
  out.n = x.n();
  for (int j = 0; j < x.p(); j++) {
    out.x.insert(out.x.end(), x.column(j), x.column(j) + x.n());
  }
  out.linear = parts.linear_x;
  out.group = parts.group;
  return out;
}

using UsePosterior = std::function<void(const AugmentedPosterior&)>;

// A build of an ordinal model that ends with its posterior at some rows (the class probabilities are its class_probs)
Build ordinal_build(const ModelSpec& spec, std::int32_t seed, std::shared_ptr<const Predictors> x, const Augmentation& parts,
                    std::shared_ptr<const Rows> rows, UsePosterior use) {
  auto plan = std::make_shared<AugmentedPlan>(plan_augmented_model(seeded(spec, seed), parts, x->n(), std::vector<double>(x->n())));
  Build build;
  build.spec = plan->spec;
  build.x = x;
  build.y = std::move(plan->y);
  build.use = [plan, x, rows, use = std::move(use)](const ModelResult& r) {
    use(augmented_posterior(r.view(plan->spec, x->p()), nullptr, plan->fit_of(r), rows->x.data(), rows->n, rows->linear.data(),
                            rows->group.empty() ? nullptr : rows->group.data(), false, 1));
  };
  return build;
}

// One whose trees are looked at
Build ordinal_build(const ModelSpec& spec, std::int32_t seed, std::shared_ptr<const Predictors> x, const Augmentation& parts,
                    std::function<void(const ModelResult&, const ModelSpec&)> use) {
  AugmentedPlan plan = plan_augmented_model(seeded(spec, seed), parts, x->n(), std::vector<double>(x->n()));
  Build build;
  build.spec = plan.spec;
  build.x = std::move(x);
  build.y = std::move(plan.y);
  build.use = [spec = std::move(plan.spec), use = std::move(use)](const ModelResult& r) { use(r, spec); };
  return build;
}

// The data of the model that predicts the records of a fold
struct OrdinalFold {
  std::shared_ptr<const Predictors> x;
  Augmentation parts;
  std::vector<int> test;
  std::shared_ptr<const Rows> held_out;
};

OrdinalFold fold_of(const OrdinalData& data, const std::vector<int>& fold, int f) {
  const int n = data.x->n();
  OrdinalFold out;
  std::vector<int> train;
  for (int i = 0; i < n; i++) {
    (fold[i] == f ? out.test : train).push_back(i);
  }
  if (out.test.empty() || train.empty()) {
    throw std::invalid_argument("fold " + std::to_string(f) + " has no records, or all of them");
  }
  std::vector<int> all(data.x->p());
  std::iota(all.begin(), all.end(), 0);
  out.x = std::make_shared<const Predictors>(*data.x, train, all);
  out.parts = data.parts;
  out.parts.level = some_rows(data.parts.level, n, train);
  out.parts.linear_x = some_rows(data.parts.linear_x, n, train);
  auto rows = std::make_shared<Rows>();
  rows->n = static_cast<int>(out.test.size());
  rows->x = rows_of(*data.x, out.test);
  rows->linear = some_rows(data.parts.linear_x, n, out.test);
  if (data.parts.num_groups > 0) {  // the groups of the training records only, in their order: the model that these records alone would make
    std::vector<int> number(data.parts.num_groups, -1);
    for (int i : train) {
      number[data.parts.group[i]] = 0;
    }
    int count = 0;
    for (int& g : number) {
      g = g < 0 ? -1 : count++;
    }
    out.parts.num_groups = count;
    out.parts.group.clear();
    for (int i : train) {
      out.parts.group.push_back(number[data.parts.group[i]]);
    }
    for (int i : out.test) {
      rows->group.push_back(number[data.parts.group[i]]);
    }
  }
  out.held_out = rows;
  return out;
}

std::vector<OrdinalFold> folds_of(const OrdinalData& data, const std::vector<int>& fold, int num_folds) {
  check_folds(fold, data.x->n(), num_folds);
  std::vector<OrdinalFold> out;
  for (int f = 1; f <= num_folds; f++) {
    check_for_interrupt();
    out.push_back(fold_of(data, fold, f));
  }
  return out;
}

// The shares of the splits of num_for_average models of the data and of others of permuted responses
std::vector<std::vector<double>> inclusion_of_builds(const ModelSpec& spec, const OrdinalData& data, int num_on_data, int num_permuted, bool count_trees,
                                                     int num_threads, const Progress& between_slices) {
  const int p = data.x->p();
  const std::int32_t base = base_seed(spec);
  std::vector<std::vector<double>> out(num_on_data + num_permuted);
  run_builds(
      num_on_data + num_permuted, spec.num_chains, num_threads, "variable importance build",
      [&](int b) {
        const std::int32_t seed = refit_seed(base, b + 1LL);
        Augmentation parts = data.parts;
        if (b >= num_on_data) {
          parts.level = some_rows(parts.level, data.x->n(), permutation(data.x->n(), seed));
        }
        return ordinal_build(spec, seed, data.x, parts, [&out, b, p, count_trees](const ModelResult& r, const ModelSpec& s) {
          out[b] = refits_detail::inclusion_of(r, s, p, count_trees);
        });
      },
      between_slices);
  return out;
}

}  // namespace ordinal_detail

std::int32_t refit_seed(std::int32_t base, long long i) {
  constexpr long long LARGEST = 2147483647;
  const long long r = (base + 1000003LL * i) % LARGEST;
  return static_cast<std::int32_t>(r < 0 ? r + LARGEST : r);
}

OrdinalErrors ordinal_errors(const int* level, const double* prob, int n, int num_levels) {
  const MulticlassErrors e = multiclass_errors(level, prob, n, num_levels);
  std::vector<double> below(n, 0.0), is_below(n);
  double score = 0;
  for (int k = 0; k < num_levels - 1; k++) {
    for (int i = 0; i < n; i++) {
      below[i] += prob[static_cast<std::size_t>(k) * n + i];
      is_below[i] = level[i] <= k ? 1 : 0;
    }
    score += classification_errors(is_below.data(), below.data(), n, 0.5).brier;
  }
  return {score, e.brier, e.log_loss, e.misclassified};
}

double loss_of(const OrdinalErrors& e, OrdinalLoss loss) {
  switch (loss) {
    case OrdinalLoss::ranked_probability_score: return e.ranked_probability_score;
    case OrdinalLoss::brier: return e.brier;
    case OrdinalLoss::log: return e.log_loss;
    default: return e.misclassified;
  }
}

std::vector<double> ordinal_cross_validate(const ModelSpec& spec, const OrdinalData& data, const std::vector<int>& fold, int num_folds,
                                           const std::vector<OrdinalGridPoint>& grid, int num_threads, const Progress& between_slices) {
  using namespace ordinal_detail;
  check_data(data);
  const std::size_t n = data.x->n(), num_levels = data.parts.num_levels, num_points = grid.size();
  const std::vector<OrdinalFold> folds = folds_of(data, fold, num_folds);
  const std::int32_t base = base_seed(spec);
  std::vector<double> out(n * num_levels * num_points, NaN);
  struct Task {
    int f, g;
  };
  std::vector<Task> tasks;
  for (int f = 0; f < num_folds; f++) {
    for (std::size_t g = 0; g < num_points; g++) {
      tasks.push_back({f, static_cast<int>(g)});
    }
  }
  // the models with the most trees first, so that no thread is left with one at the end
  std::stable_sort(tasks.begin(), tasks.end(), [&](const Task& a, const Task& b) { return grid[a.g].num_trees > grid[b.g].num_trees; });
  run_builds(
      static_cast<int>(tasks.size()), spec.num_chains, num_threads, num_points == 1 ? "cross-validation fold" : "cross-validation build",
      [&](int b) {
        const Task task = tasks[b];
        const OrdinalFold& held = folds[task.f];
        ModelSpec s = spec;
        s.settings.k = grid[task.g].k;
        s.settings.alpha = grid[task.g].alpha;
        s.settings.num_trees = grid[task.g].num_trees;
        return ordinal_build(s, refit_seed(base, task.f + 1LL), held.x, held.parts, held.held_out,
                             [&out, &held, task, n, num_levels](const AugmentedPosterior& p) {
          for (std::size_t k = 0; k < num_levels; k++) {
            for (std::size_t i = 0; i < held.test.size(); i++) {
              out[n * (num_levels * task.g + k) + held.test[i]] = p.class_probs[k * held.test.size() + i];
            }
          }
        });
      },
      between_slices);
  return out;
}

std::vector<Trial> ordinal_search_hyperparameters(const ModelSpec& spec, const OrdinalData& data, const std::vector<int>& fold, int num_folds,
                                                  const HyperparameterRanges& ranges, SearchMethod method, int budget, OrdinalLoss loss,
                                                  std::int32_t seed, int num_threads, const Progress& between_slices) {
  ordinal_detail::check_data(data);
  if (ranges.nu.low != ranges.nu.high || ranges.q.low != ranges.q.high) {
    throw std::invalid_argument("an ordinal model has no nu and q to search");
  }
  const std::size_t n = data.x->n(), num_levels = data.parts.num_levels;
  const ModelSpec fixed = seeded(spec, ordinal_detail::base_seed(spec));  // every trial has the same seeds
  int num_before = 0;  // models of the rounds that are done
  return search(method, {ranges.k, ranges.nu, ranges.q, ranges.alpha, ranges.num_trees}, budget, seed,
                [&](const std::vector<std::vector<double>>& points, double share) {
    std::vector<OrdinalGridPoint> grid;
    for (const std::vector<double>& p : points) {
      grid.push_back({p[0], p[3], static_cast<int>(p[4])});
    }
    const std::vector<double> prob = ordinal_cross_validate(share < 1 ? refits_detail::with_chain_share(fixed, share) : fixed, data, fold, num_folds, grid,
                                                            num_threads, [&](int num_done) {
      if (between_slices) {
        between_slices(num_before + num_done);
      }
    });
    num_before += num_folds * static_cast<int>(grid.size());
    std::vector<double> errors;
    for (std::size_t g = 0; g < grid.size(); g++) {
      errors.push_back(loss_of(ordinal_errors(data.parts.level.data(), prob.data() + n * num_levels * g, static_cast<int>(n), data.parts.num_levels), loss));
    }
    return errors;
  });
}

std::vector<double> ordinal_replicate_inclusion(const ModelSpec& spec, const OrdinalData& data, int num_models, bool count_trees, int num_threads,
                                                const Progress& between_slices) {
  ordinal_detail::check_data(data);
  const std::vector<std::vector<double>> shares = ordinal_detail::inclusion_of_builds(spec, data, num_models, 0, count_trees, num_threads, between_slices);
  std::vector<double> out;
  for (int j = 0; j < data.x->p(); j++) {
    for (const std::vector<double>& share : shares) {
      out.push_back(share[j]);
    }
  }
  return out;
}

std::vector<int> ordinal_replicate_interactions(const ModelSpec& spec, const OrdinalData& data, int num_models, int num_threads,
                                                const Progress& between_slices) {
  using namespace ordinal_detail;
  check_data(data);
  const int p = data.x->p();
  const std::size_t size = static_cast<std::size_t>(p) * p;
  const std::int32_t base = base_seed(spec);
  std::vector<int> out(size * num_models, 0);
  run_builds(
      num_models, spec.num_chains, num_threads, "model",
      [&](int b) {
        return ordinal_build(spec, refit_seed(base, b + 1LL), data.x, data.parts,
                             [&out, b, p, size](const ModelResult& r, const ModelSpec& s) { count_interactions(r.view(s, p), out.data() + size * b); });
      },
      between_slices);
  return out;
}

std::vector<double> ordinal_permuted_inclusion(const ModelSpec& spec, const OrdinalData& data, int num_for_average, int num_permuted, int num_threads,
                                               const Progress& between_slices) {
  ordinal_detail::check_data(data);
  return refits_detail::average_first_rows(ordinal_detail::inclusion_of_builds(refits_detail::with_uniform_splits(spec), data, num_for_average, num_permuted,
                                                                               false, num_threads, between_slices),
                                           num_for_average, data.x->p());
}

std::vector<double> ordinal_permuted_losses(const ModelSpec& spec, const OrdinalData& data, const OrdinalColumns& columns, int num_permuted, int num_threads,
                                            const Progress& between_slices, int stop_after, double limit) {
  using namespace ordinal_detail;
  check_data(data);
  const int n = data.x->n();
  for (int j : columns.predictors) {
    if (j < 0 || j >= data.x->p()) {
      throw std::invalid_argument("a predictor to permute does not exist");
    }
  }
  for (int j : columns.linear) {
    if (j < 0 || j >= data.parts.num_linear) {
      throw std::invalid_argument("a linear covariate to permute does not exist");
    }
  }
  if (columns.groups && data.parts.num_groups == 0) {
    throw std::invalid_argument("the model has no groups to permute");
  }
  const std::int32_t base = base_seed(spec);
  return refits_detail::fits_until(
      num_permuted, stop_after, [limit](double loss) { return loss <= limit; },
      [&](const std::vector<int>& permutations, const refits_detail::StoreFit& store, const std::atomic<bool>* stop) {
        run_builds(
            static_cast<int>(permutations.size()), spec.num_chains, num_threads, "covariate importance permutation build",
            [&](int position) {
              const int b = permutations[position];
              const std::int32_t seed = refit_seed(base, b + 1LL);
              const std::vector<int> order = permutation(n, seed);
              std::shared_ptr<const Predictors> x = data.x;
              Augmentation parts = data.parts;
              if (columns.none()) {
                parts.level = some_rows(parts.level, n, order);
              }
              if (!columns.predictors.empty()) {
                x = std::make_shared<const Predictors>(Predictors::reordered(*data.x, columns.predictors, order));
              }
              for (int j : columns.linear) {
                const std::size_t first = static_cast<std::size_t>(j) * n;
                for (int i = 0; i < n; i++) {
                  parts.linear_x[first + i] = data.parts.linear_x[first + order[i]];
                }
              }
              if (columns.groups) {
                parts.group = some_rows(parts.group, n, order);
              }
              const auto rows = std::make_shared<const Rows>(all_rows(*x, parts));
              // the fit to the response that the model was given: for a permuted response that is the permuted one
              return ordinal_build(spec, seed, x, parts, rows, [&store, b, n, level = parts.level, num_levels = parts.num_levels](const AugmentedPosterior& p) {
                store(b, ordinal_errors(level.data(), p.class_probs.data(), n, num_levels).ranked_probability_score);
              });
            },
            between_slices, stop);
      });
}

std::vector<double> ordinal_cross_validate_selection(const SelectionCvSettings& s, const OrdinalData& data, const std::vector<int>& fold, int num_folds,
                                                     int num_threads, const Progress& between_slices) {
  using namespace ordinal_detail;
  check_data(data);
  const int p = data.x->p(), num_levels = data.parts.num_levels, builds_per_fold = s.num_for_average + s.num_permuted;
  const std::vector<OrdinalFold> folds = folds_of(data, fold, num_folds);
  const ModelSpec permuted = refits_detail::with_uniform_splits(s.permuted);
  const std::int32_t base = base_seed(s.permuted);
  std::vector<std::vector<std::vector<double>>> props(num_folds, std::vector<std::vector<double>>(builds_per_fold));
  run_builds(
      num_folds * builds_per_fold, permuted.num_chains, num_threads, "variable importance build",
      [&](int b) {
        const int f = b / builds_per_fold, within = b % builds_per_fold;
        const std::int32_t seed = refit_seed(base, b + 1LL);
        Augmentation parts = folds[f].parts;
        if (within >= s.num_for_average) {
          parts.level = some_rows(parts.level, folds[f].x->n(), permutation(folds[f].x->n(), seed));
        }
        return ordinal_build(permuted, seed, folds[f].x, parts, [&props, f, within, p](const ModelResult& r, const ModelSpec& spec) {
          props[f][within] = refits_detail::inclusion_of(r, spec, p, false);
        });
      },
      between_slices);

  std::vector<double> loss(static_cast<std::size_t>(num_folds) * 3);
  // the score of a rule in a fold, summed over the records, so that folds of different sizes count by their records
  const auto store = [&loss, &data, &folds, num_folds, num_levels](int f, int rule, const std::vector<double>& prob) {
    const std::vector<int> level = some_rows(data.parts.level, data.x->n(), folds[f].test);
    const int num_test = static_cast<int>(level.size());
    loss[static_cast<std::size_t>(rule) * num_folds + f] = ordinal_errors(level.data(), prob.data(), num_test, num_levels).ranked_probability_score * num_test;
  };
  std::vector<std::array<std::vector<int>, 3>> chosen(num_folds);
  std::vector<int> with_model;  // fold * 3 + rule
  for (int f = 0; f < num_folds; f++) {
    const Selection selection = select_variables(refits_detail::average_first_rows(props[f], s.num_for_average, p), p, s.alpha);
    std::copy(std::begin(selection.chosen), std::end(selection.chosen), chosen[f].begin());
    for (int rule = 0; rule < 3; rule++) {
      if (!chosen[f][rule].empty() || data.parts.num_linear > 0 || data.parts.num_groups > 0) {
        with_model.push_back(f * 3 + rule);
        continue;
      }
      const std::vector<int>& level = folds[f].parts.level;
      const std::size_t num_test = folds[f].test.size();
      std::vector<double> prob(num_test * num_levels);
      for (int k = 0; k < num_levels; k++) {
        const double share = static_cast<double>(std::count(level.begin(), level.end(), k)) / static_cast<double>(level.size());
        std::fill_n(prob.begin() + static_cast<std::ptrdiff_t>(num_test) * k, num_test, share);
      }
      store(f, rule, prob);
    }
  }
  run_builds(
      static_cast<int>(with_model.size()), s.final.num_chains, num_threads, "model of selected variables",
      [&](int b) {
        const int f = with_model[b] / 3, rule = with_model[b] % 3;
        const std::vector<int>& cols = chosen[f][rule];
        const OrdinalFold& held = folds[f];
        const int n = held.x->n(), n_test = held.held_out->n;
        ModelSpec spec = s.final;
        spec.settings.cov_split_prior.clear();
        spec.settings.interaction_groups = refits_detail::groups_of_columns(s.final.settings.interaction_groups, cols);
        auto rows = std::make_shared<Rows>(*held.held_out);
        std::shared_ptr<const Predictors> x;
        if (cols.empty()) {  // a constant predictor, on which no tree can split: the trees are an intercept
          x = std::make_shared<const Predictors>(std::vector<double>(n, 0.0), n, 1);
          rows->x.assign(n_test, 0.0);
          spec.settings.sparse = false;
        } else {
          std::vector<int> every(n);
          std::iota(every.begin(), every.end(), 0);
          x = std::make_shared<const Predictors>(*held.x, every, cols);
          rows->x.clear();
          for (int j : cols) {
            const auto col = held.held_out->x.begin() + static_cast<std::ptrdiff_t>(j) * n_test;
            rows->x.insert(rows->x.end(), col, col + n_test);
          }
        }
        return ordinal_build(spec, refit_seed(base, static_cast<long long>(num_folds) * builds_per_fold + 1 + with_model[b]), x, held.parts, rows,
                             [&store, f, rule](const AugmentedPosterior& post) { store(f, rule, post.class_probs); });
      },
      between_slices);
  return loss;
}

OrdinalPartialDependence ordinal_partial_dependence(const ForestView& forest, const AugmentedFit& fit, const double* x, int n, const double* linear,
                                                    const int* group, int column, int linear_column, const std::vector<int>& zeroed,
                                                    const std::vector<double>& values, double prop_data, std::int32_t seed, int num_threads) {
  const int p = forest.p, num_samples = forest.num_samples, num_levels = fit.num_levels;
  const bool of_trees = column >= 0 && column < p, of_linear = linear_column >= 0 && linear_column < fit.num_linear;
  if (num_levels < 3 || n < 1 || of_trees == of_linear || (column >= 0 && !of_trees) || (linear_column >= 0 && !of_linear) ||
      std::any_of(zeroed.begin(), zeroed.end(), [p](int j) { return j < 0 || j >= p; })) {
    throw std::invalid_argument("the partial dependence needs an ordinal model and one of its predictors");
  }
  if (!(prop_data >= 0 && prop_data <= 1)) {
    throw std::invalid_argument("the share of the data must be between 0 and 1");
  }
  const int used = std::max(1, static_cast<int>(std::nearbyint(n * prop_data)));
  const std::size_t num_values = values.size(), ss = num_samples, kk = num_levels;
  // the draws of all rows need not fit into memory
  const int rows_at_once = std::max(1, static_cast<int>(std::floor(1e7 / (static_cast<double>(num_samples) * num_levels))));
  OrdinalPartialDependence out;
  out.probabilities.assign(num_values * ss * kk, 0.0);
  out.latent.assign(num_values * ss, 0.0);
  std::vector<double> x_block, linear_block;
  std::vector<int> group_block;
  for (std::size_t v = 0; v < num_values; v++) {
    std::vector<int> rows;
    if (used < n) {
      const std::vector<int> place = ordinal_detail::permutation(n, refit_seed(seed, static_cast<long long>(v) + 1));
      for (int i = 0; i < n; i++) {
        if (place[i] < used) {
          rows.push_back(i);
        }
      }
    } else {
      rows.resize(n);
      std::iota(rows.begin(), rows.end(), 0);
    }
    for (int first = 0; first < used; first += rows_at_once) {
      const int m = std::min(rows_at_once, used - first);
      const int* block = rows.data() + first;
      const auto fill = [&](std::vector<double>& to, const double* from, int num_columns, int set) {
        to.resize(static_cast<std::size_t>(m) * num_columns);
        for (int j = 0; j < num_columns; j++) {
          for (int i = 0; i < m; i++) {
            to[static_cast<std::size_t>(j) * m + i] = j == set ? values[v] : from[static_cast<std::size_t>(j) * n + block[i]];
          }
        }
      };
      fill(x_block, x, p, column);
      for (int j : zeroed) {
        std::fill_n(x_block.begin() + static_cast<std::ptrdiff_t>(j) * m, m, 0.0);
      }
      fill(linear_block, linear, fit.num_linear, linear_column);
      group_block.clear();
      for (int i = 0; fit.num_groups > 0 && i < m; i++) {
        group_block.push_back(group[block[i]]);
      }
      const AugmentedPosterior post = augmented_posterior(forest, nullptr, fit, x_block.data(), m, linear_block.data(),
                                                          fit.num_groups > 0 ? group_block.data() : nullptr, true, num_threads);
      const auto sum_of = [m](const std::vector<double>& draws, std::size_t at) {
        return std::accumulate(draws.begin() + static_cast<std::ptrdiff_t>(at * m), draws.begin() + static_cast<std::ptrdiff_t>((at + 1) * m), 0.0);
      };
      for (std::size_t s = 0; s < ss; s++) {
        for (std::size_t k = 0; k < kk; k++) {
          out.probabilities[v + num_values * (s + ss * k)] += sum_of(post.class_draws, s + ss * k);
        }
        out.latent[v + num_values * s] += sum_of(post.draws, s);
      }
    }
  }
  for (double& d : out.probabilities) {
    d /= used;
  }
  for (double& d : out.latent) {
    d /= used;
  }
  return out;
}

}  // namespace bart
