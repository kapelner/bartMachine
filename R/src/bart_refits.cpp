#include "bart_core.h"
#include "bart_refits.h"

#include "bart_augment.h"
#include "bart_checks.h"
#include "bart_diagnostics.h"
#include "bart_elementary.h"
#include "bart_gpu.h"
#include "bart_least_squares.h"
#include "bart_math.h"
#include "bart_options.h"
#include "bart_ordinal.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <array>
#include <atomic>
#include <functional>
#include <mutex>
#include <numeric>
#include <set>
#include <tuple>

namespace bart {

namespace refits_detail {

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

// The settings of the models of selection by permutation: uniform split probabilities, whatever the prior of the model asked for. The sparse
// prior piles the splits of every model, those of permuted responses included, onto a few predictors, which raises the cutoffs until hardly
// anything is selected (on Friedman's function with 500 records the global rules found none of the five useful predictors and the local rule
// one or two, against all five with uniform splits; calibration/inference/var_selection_study.R).
ModelSpec with_uniform_splits(ModelSpec spec) {
  spec.settings.sparse = false;
  return spec;
}

ModelSpec with_chain_share(ModelSpec spec, double share) {
  const auto shortened = [share](int num, int least) { return std::max(std::min(num, least), static_cast<int>(std::lround(num * share))); };
  spec.settings.num_burn_in = shortened(spec.settings.num_burn_in, 0);
  spec.num_samples = shortened(spec.num_samples, 20 * spec.num_chains);
  return spec;
}

std::vector<double> fits_until(int num_permuted, int stop_after, const std::function<bool(double)>& as_good,
                               const std::function<void(const std::vector<int>&, const StoreFit&, const std::atomic<bool>*)>& run) {
  std::vector<double> fit(num_permuted, NaN);
  std::atomic<int> num_as_good{0};
  std::atomic<bool> stop{false};
  const StoreFit store = [&](int b, double value) {
    fit[b] = value;
    if (stop_after > 0 && as_good(value) && num_as_good.fetch_add(1) + 1 >= stop_after) {
      stop.store(true);
    }
  };
  std::vector<int> all(num_permuted);
  std::iota(all.begin(), all.end(), 0);
  run(all, store, &stop);
  while (stop.load()) {
    // the permutations up to the last one needed. One of them can be missing, if its thread was about to start it when another one stopped the rest
    int count = 0, last = 0;
    std::vector<int> missing;
    for (; last < num_permuted && count < stop_after; last++) {
      if (std::isnan(fit[last])) {
        missing.push_back(last);
      }
      count += as_good(fit[last]) ? 1 : 0;
    }
    if (missing.empty()) {
      fit.resize(last);
      break;
    }
    run(missing, store, nullptr);
  }
  return fit;
}

}  // namespace refits_detail

using namespace refits_detail;

namespace {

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
  const CpuOnly same_bits;  // seeded studies compare these
  predict(r.view(spec, p), r.scale, x.data(), n, 1, nullptr, mean.data());
  return mean;
}

std::vector<int> all_columns(const Predictors& x) {
  std::vector<int> out(x.p());
  std::iota(out.begin(), out.end(), 0);
  return out;
}

// Every part of the data that a fold needs
struct Fold {
  std::shared_ptr<const Predictors> x;
  std::vector<double> y, x_test, y_test;
  std::vector<int> test;
  double sample_var_y = NaN;
  std::shared_ptr<const VarianceEstimator> variance;  // for other responses to the same predictors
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
    out->x = std::make_shared<const Predictors>(*data_.x, train, all_columns(*data_.x));
    out->y = rows_of(data_.y, train);
    out->x_test = rows_of(*data_.x, out->test);
    out->y_test = rows_of(data_.y, out->test);
    if (!classification_) {
      out->variance = std::make_shared<const VarianceEstimator>(data_.prior_variance, *out->x);
      out->sample_var_y = out->variance->estimate(out->y);
    }
    return out;
  }

  const TrainingData& data_;
  const std::vector<int>& fold_;
  bool classification_;
  std::vector<Slot> slots_;
};

// The response of build b of a variable selection: builds from num_for_average on have it permuted
std::vector<double> selection_response(const std::vector<double>& y, int b, int num_for_average, std::int32_t seed) {
  std::vector<double> out = y;
  if (b >= num_for_average) {
    Rng(seed).shuffle(out);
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
  // the models with the most trees first, so that no thread is left with one at the end
  std::vector<int> order_of_builds(rmse.size());
  std::iota(order_of_builds.begin(), order_of_builds.end(), 0);
  std::stable_sort(order_of_builds.begin(), order_of_builds.end(),
                   [&](int a, int b) { return num_trees[a / num_replicates] > num_trees[b / num_replicates]; });
  run_builds(
      static_cast<int>(rmse.size()), spec.num_chains, num_threads, "model",
      [&](int position) {
        const int b = order_of_builds[position];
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
        build.x = std::make_shared<const Predictors>(*data.x, train, all_columns(*data.x));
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

std::vector<double> permuted_inclusion_proportions(const ModelSpec& asked, const TrainingData& data, int num_for_average,
                                                   int num_permuted, int num_threads, const Progress& between_slices) {
  const ModelSpec spec = with_uniform_splits(asked);
  const int p = data.x->p();
  std::vector<std::vector<double>> props(num_for_average + num_permuted);
  const bool estimates = !spec.settings.classification && num_permuted > 0;
  const auto variance = estimates ? std::make_unique<const VarianceEstimator>(data.prior_variance, *data.x, std::vector<int>(), num_threads) : nullptr;
  run_builds(
      num_for_average + num_permuted, spec.num_chains, num_threads, "variable importance build",
      [&](int b) {
        const BuildSeeds seeds(spec, b);
        Build build;
        build.spec = seeded(spec, seeds.model);
        build.x = data.x;
        build.y = selection_response(data.y, b, num_for_average, seeds.draws);
        if (b >= num_for_average && !spec.settings.classification) {
          build.spec.settings.sample_var_y = variance->estimate(build.y);
        }
        build.use = [&, b](const ModelResult& r) { props[b] = inclusion_of(r, spec, p, false); };
        return build;
      },
      between_slices);
  return average_first_rows(props, num_for_average, p);
}

int permutation_stop_after(double stop_alpha, int num_permuted) {
  if (std::isnan(stop_alpha)) {
    return 0;
  }
  if (!(stop_alpha >= 0 && stop_alpha <= 1) || num_permuted < 1) {
    throw std::invalid_argument("stop_alpha must be between 0 and 1, and there must be a permutation");
  }
  return std::max(1, static_cast<int>(std::floor(stop_alpha * (num_permuted + 1.0) + 1e-8)));
}

std::vector<double> permuted_fit(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& columns, int num_permuted,
                                 double prob_rule, int num_threads, const Progress& between_slices, int stop_after, double limit,
                                 const Columns* sign_flip_design) {
  const int n = data.x->n();
  const bool classification = spec.settings.classification;
  // linearity_test's null: the design factored once, and 1 / sqrt(1 - h_i) for every record (0 for a record the design fits exactly, whose
  // residual is 0 anyway)
  std::unique_ptr<const LeastSquares> design;
  std::vector<double> scale;
  if (sign_flip_design != nullptr) {
    if (classification || !columns.empty() || sign_flip_design->n != n) {
      throw std::invalid_argument("the sign-flip null is for regression, without columns, with a design of the records of the data");
    }
    design = std::make_unique<const LeastSquares>(*sign_flip_design, false);
    if (static_cast<int>(design->rows().size()) != n) {
      throw std::invalid_argument("the design of the linearity test must not miss values");
    }
    const std::vector<double> h = design->leverages();
    scale.assign(n, 0.0);
    for (int i = 0; i < n; i++) {
      scale[i] = 1 - h[i] > 1e-10 ? 1 / std::sqrt(1 - h[i]) : 0.0;
    }
  }
  // the sum of squares about the mean
  const auto total_squares = [n](const std::vector<double>& y) {
    const double mean = std::accumulate(y.begin(), y.end(), 0.0) / n;
    double out = 0;
    for (double v : y) {
      out += (v - mean) * (v - mean);
    }
    return out;
  };
  const double sst = total_squares(data.y);
  const auto as_good = [&](double v) { return classification ? v <= limit : v >= limit; };
  // The predictors that are not permuted are factored once. Without imputation, permuted missing values would change the records that are used.
  // Their order is that of the columns, so that the last bits do not depend on the order in which they are given.
  std::vector<int> sorted_columns = columns;
  std::sort(sorted_columns.begin(), sorted_columns.end());
  const bool changes_records = !data.prior_variance.impute && std::any_of(columns.begin(), columns.end(), [&](int j) {
    return std::any_of(data.x->column(j), data.x->column(j) + n, [](double v) { return is_missing(v); });
  });
  const auto variance = classification || changes_records ? nullptr : std::make_unique<const VarianceEstimator>(data.prior_variance, *data.x, sorted_columns, num_threads);
  const auto run = [&](const std::vector<int>& permutations, const StoreFit& store, const std::atomic<bool>* stop_at) {
    run_builds(
        static_cast<int>(permutations.size()), spec.num_chains, num_threads, "covariate importance permutation build",
        [&](int position) {
          const int b = permutations[position];
          const BuildSeeds seeds(spec, b);
          Rng rng(seeds.draws);
          Build build;
          build.spec = seeded(spec, seeds.model);
          build.x = data.x;
          build.y = data.y;
          build.in_sample = true;
          if (design) {
            std::vector<double> flipped(n);
            for (int i = 0; i < n; i++) {
              const double v = scale[i] * data.y[i];
              flipped[i] = rng.uniform() < 0.5 ? -v : v;
            }
            build.y = design->residuals(flipped);
          } else if (columns.empty()) {
            rng.shuffle(build.y);
          } else {
            std::vector<double> order(n);
            std::iota(order.begin(), order.end(), 0.0);
            rng.shuffle(order);
            build.x = std::make_shared<const Predictors>(Predictors::reordered(*data.x, sorted_columns, std::vector<int>(order.begin(), order.end())));
          }
          if (!classification) {
            build.spec.settings.sample_var_y = variance ? variance->estimate_with(*build.x, sorted_columns, build.y) : data.prior_variance.estimate(*build.x, build.y);
          }
          // the fit to the response that the model was given: for a permuted response that is the permuted one
          build.use = [&, b, y = build.y](const ModelResult& r) {
            store(b, classification ? num_misclassified(y, r.in_sample_mean, prob_rule) / static_cast<double>(n)
                                    : 1 - sum_of_squared_differences(y, r.in_sample_mean) / (design ? total_squares(y) : sst));
          };
          return build;
        },
        between_slices, stop_at);
  };
  return fits_until(num_permuted, stop_after, as_good, run);
}

double reweight_sigsq_prior(const std::vector<double>& sigsqs, const SigsqPrior& from, const SigsqPrior& to, std::vector<double>& weights) {
  // the density of sigma^2 under the prior nu lambda / chi^2_nu is proportional to v^(-nu / 2 - 1) exp(-nu lambda / (2 v)), and nothing else in the
  // posterior of a draw depends on nu or lambda
  weights.resize(sigsqs.size());
  double largest = -INF;
  for (std::size_t g = 0; g < sigsqs.size(); g++) {
    weights[g] = -0.5 * (to.nu - from.nu) * portable_log(sigsqs[g]) - 0.5 * (to.nu_lambda - from.nu_lambda) / sigsqs[g];
    largest = std::max(largest, weights[g]);
  }
  double sum = 0, squares = 0;
  for (double& w : weights) {
    w = portable_exp(w - largest);
    sum += w;
    squares += w * w;
  }
  for (double& w : weights) {
    w /= sum;
  }
  return sum * sum / squares / static_cast<double>(weights.size());
}

std::vector<double> cross_validate(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& fold, int num_folds,
                                   const std::vector<GridPoint>& grid, int num_threads, const Progress& between_slices, double least_share,
                                   const CvNoise& noise, std::vector<double>* ln_density, PosteriorSummary summary) {
  const int n = data.x->n(), p = data.x->p(), num_points = static_cast<int>(grid.size());
  const bool heteroskedastic = noise.variance_trees > 0;
  if (spec.settings.classification && (heteroskedastic || ln_density != nullptr)) {
    throw std::invalid_argument("a variance forest and the log predictive density are for regression");
  }
  const bool of_mean = summary == PosteriorSummary::mean;
  if (spec.settings.classification && !of_mean) {
    throw std::invalid_argument("summarize_posterior_via is for regression: the prediction of a classification model is the mean of its probabilities");
  }
  Folds folds(data, fold, num_folds, spec.settings.classification);
  // the seeds of a fold are the same for every point; they are drawn here as an unseeded model has fresh ones
  std::vector<std::int32_t> seeds(num_folds);
  const std::int32_t base = ln_density == nullptr ? 0 : spec.has_seed ? spec.seed : fresh_seed();
  for (int f = 0; f < num_folds; f++) {
    seeds[f] = ln_density != nullptr ? refit_seed(base, f + 1LL) : BuildSeeds(spec, f).model;
  }
  // points that differ only in the prior of sigma^2 share the models of the one with the middle prior (by the mean of sigma^2 that nu lambda / nu implies)
  struct Group {
    int fitted;
    std::vector<int> others;
  };
  std::vector<Group> groups;
  {
    const auto key = [&](int g) { return std::make_tuple(grid[g].k, grid[g].alpha, grid[g].num_trees); };
    std::vector<int> order(num_points);
    std::iota(order.begin(), order.end(), 0);
    std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return key(a) < key(b); });
    for (int first = 0; first < num_points;) {
      int end = first + 1;
      while (end < num_points && key(order[end]) == key(order[first])) {
        end++;
      }
      if (spec.settings.classification || heteroskedastic || least_share > 1 || !of_mean) {
        end = first + 1;
      }
      std::vector<int> members(order.begin() + first, order.begin() + end);
      std::stable_sort(members.begin(), members.end(), [&](int a, int b) { return grid[a].chisq_quantile / grid[a].nu < grid[b].chisq_quantile / grid[b].nu; });
      Group group{members[members.size() / 2], {}};
      for (int g : members) {
        if (g != group.fitted) {
          group.others.push_back(g);
        }
      }
      groups.push_back(group);
      first = end;
    }
  }

  std::vector<double> out(static_cast<std::size_t>(n) * num_points, NaN);
  if (ln_density != nullptr) {
    ln_density->assign(out.size(), NaN);
  }
  std::vector<std::vector<char>> refit(num_folds, std::vector<char>(num_points, 0));  // where the weights are too uneven
  struct Task {
    int f, group, point;  // group: -1 for a point fitted by itself
  };
  int num_done = 0;
  const auto run = [&](std::vector<Task> tasks) {
    // the models with the most trees first, so that no thread is left with one at the end; folds stay together
    std::stable_sort(tasks.begin(), tasks.end(), [&](const Task& a, const Task& b) { return grid[a.point].num_trees > grid[b.point].num_trees; });
    run_builds(
        static_cast<int>(tasks.size()), spec.num_chains, num_threads, num_points == 1 ? "cross-validation fold" : "cross-validation build",
        [&](int b) {
          const Task task = tasks[b];
          const std::shared_ptr<const Fold> data_of_fold = folds.get(task.f);
          const GridPoint& point = grid[task.point];
          Build build;
          build.spec = seeded(spec, seeds[task.f]);
          Settings& s = build.spec.settings;
          s.k = point.k;
          s.nu = point.nu;
          s.chisq_quantile = point.chisq_quantile;
          s.alpha = point.alpha;
          s.num_trees = point.num_trees;
          s.sample_var_y = data_of_fold->sample_var_y;
          build.x = data_of_fold->x;
          build.y = data_of_fold->y;
          std::shared_ptr<const AugmentedPlan> plan;
          if (heteroskedastic) {
            Augmentation parts;
            parts.variance_trees = noise.variance_trees;
            parts.variance_prior_sd = noise.variance_prior_sd;
            plan = std::make_shared<const AugmentedPlan>(plan_augmented_model(build.spec, parts, build.x->n(), build.y));
            build.spec = plan->spec;
            build.y = plan->y;
          }
          build.use = [&, task, plan, spec = build.spec, data_of_fold](const ModelResult& r) {
            const int num_test = static_cast<int>(data_of_fold->test.size());
            const auto store_density = [&](int g, const std::vector<double>& ln) {
              for (int i = 0; i < num_test; i++) {
                (*ln_density)[static_cast<std::size_t>(g) * n + data_of_fold->test[i]] = noise.log_response ? ln[i] - data_of_fold->y_test[i] : ln[i];
              }
            };
            const auto store = [&](int g, const std::vector<double>& mean) {
              for (int i = 0; i < num_test; i++) {
                out[static_cast<std::size_t>(g) * n + data_of_fold->test[i]] = mean[i];
              }
            };
            const auto store_summary = [&](const std::vector<double>& draws) {
              std::vector<double> predicted(num_test);
              summarize_draws(draws_in_matrix(draws.data(), num_test, spec.num_samples), num_test, spec.num_samples, summary, 1, predicted.data());
              store(task.point, predicted);
            };
            if (plan) {
              const CpuOnly same_bits;
              const AugmentedFit fit = plan->fit_of(r);
              const ForestArrays& a = r.second_forest;
              const ForestView second = {spec.num_samples, noise.variance_trees, p, a.tree_start.data(), a.split_attribute.data(), a.value.data(), a.left_child.data(),
                                         a.missing_right.data()};
              const AugmentedPosterior q = augmented_posterior(r.view(spec, p), &second, fit, data_of_fold->x_test.data(), num_test, nullptr, nullptr, false, 1);
              if (of_mean) {
                store(task.point, q.mean);
              } else {
                store_summary(q.draws);
              }
              if (ln_density != nullptr) {
                store_density(task.point, normal_scores(q.draws, q.noise_variance, data_of_fold->y_test, {}, spec.num_samples, 1).ln_density);
              }
              return;
            }
            const bool alone = task.group < 0 || groups[task.group].others.empty();
            if (alone && ln_density == nullptr && of_mean) {
              store(task.point, posterior_mean(r, spec, p, data_of_fold->x_test, num_test));
              return;
            }
            std::vector<double> draws(static_cast<std::size_t>(num_test) * spec.num_samples), mean(num_test), weights;
            const CpuOnly same_bits;
            predict(r.view(spec, p), r.scale, data_of_fold->x_test.data(), num_test, 1, draws.data(), mean.data());
            if (of_mean) {
              store(task.point, mean);
            } else {
              store_summary(draws);
            }
            if (ln_density != nullptr) {
              store_density(task.point, normal_ln_density(draws, r.kept_sigsqs, data_of_fold->y_test, {}, 1));
            }
            if (alone) {
              return;
            }
            const double variance = data_of_fold->sample_var_y * (r.scale.y_max - r.scale.y_min) * (r.scale.y_max - r.scale.y_min);
            const auto prior = [&](int g) { return SigsqPrior{grid[g].nu, grid[g].chisq_quantile * std::max(variance, 0.0)}; };
            for (int g : groups[task.group].others) {
              const double effective = reweight_sigsq_prior(r.kept_sigsqs, prior(task.point), prior(g), weights);
              if (!(effective >= least_share) || (least_share > 0 && effective * spec.num_samples < LEAST_EFFECTIVE_DRAWS)) {
                refit[task.f][g] = 1;
                continue;
              }
              std::fill(mean.begin(), mean.end(), 0.0);
              for (int s = 0; s < spec.num_samples; s++) {
                const double* draw = draws.data() + static_cast<std::size_t>(s) * num_test;
                for (int i = 0; i < num_test; i++) {
                  mean[i] += weights[s] * draw[i];
                }
              }
              store(g, mean);
              if (ln_density != nullptr) {
                store_density(g, normal_ln_density(draws, r.kept_sigsqs, data_of_fold->y_test, weights, 1));
              }
            }
          };
          return build;
        },
        [&, before = num_done](int done) {
          num_done = before + done;
          if (between_slices) {
            between_slices(num_done);
          }
        });
  };
  std::vector<Task> tasks;
  for (int f = 0; f < num_folds; f++) {
    for (int group = 0; group < static_cast<int>(groups.size()); group++) {
      tasks.push_back({f, group, groups[group].fitted});
    }
  }
  run(tasks);
  tasks.clear();
  for (int f = 0; f < num_folds; f++) {
    for (int g = 0; g < num_points; g++) {
      if (refit[f][g]) {
        tasks.push_back({f, -1, g});
      }
    }
  }
  if (!tasks.empty()) {
    run(tasks);
  }
  return out;
}

double loss_of(Loss loss, const double* y, const double* prediction, int n, double prob_rule) {
  if (loss == Loss::rmse) {
    return regression_errors(y, prediction, n).rmse;
  }
  const ClassificationErrors e = classification_errors(y, prediction, n, prob_rule);
  return loss == Loss::brier ? e.brier : loss == Loss::log ? e.log_loss : e.misclassified;
}

std::vector<Trial> search_hyperparameters(const ModelSpec& spec, const TrainingData& data, const std::vector<int>& fold, int num_folds,
                                          const HyperparameterRanges& ranges, SearchMethod method, int budget, Loss loss, double prob_rule,
                                          std::int32_t seed, int num_threads, const Progress& between_slices, double least_share,
                                          const CvNoise& noise) {
  const int n = data.x->n();
  const bool of_density = loss == Loss::log_density;
  int num_before = 0;  // models of the rounds that are done
  return search(method, {ranges.k, ranges.nu, ranges.q, ranges.alpha, ranges.num_trees}, budget, seed,
                [&](const std::vector<std::vector<double>>& points, double share) {
    const ModelSpec shorter = share < 1 ? with_chain_share(spec, share) : spec;
    std::vector<GridPoint> grid;
    for (const std::vector<double>& p : points) {
      grid.push_back({p[0], p[1], spec.settings.classification ? spec.settings.chisq_quantile : sigsq_prior_quantile(p[1], p[2]), p[3],
                      static_cast<int>(p[4])});
    }
    std::vector<double> ln_density;
    const std::vector<double> y_hat = cross_validate(shorter, data, fold, num_folds, grid, num_threads, [&](int num_done) {
      if (between_slices) {
        between_slices(num_before + num_done);
      }
    }, least_share, noise, of_density ? &ln_density : nullptr);
    num_before += num_folds * static_cast<int>(grid.size());
    std::vector<double> errors;
    for (std::size_t g = 0; g < grid.size(); g++) {
      errors.push_back(of_density ? -log_score(std::vector<double>(ln_density.begin() + static_cast<std::ptrdiff_t>(g * n),
                                                                   ln_density.begin() + static_cast<std::ptrdiff_t>((g + 1) * n))).mean
                                  : loss_of(loss, data.y.data(), y_hat.data() + g * n, n, prob_rule));
    }
    return errors;
  }, of_density);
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
  std::vector<double> largest(num_permuted, -INF), largest_standardized(rows, -INF), z(static_cast<std::size_t>(rows) * p);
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
    s.local_cutoff.push_back(cutoff_above(std::move(col), max_as_large));
  }
  s.global_max_cutoff = cutoff_above(largest, max_as_large);

  // The global SE rule. Every row, that of the data too, is standardized by the mean and the standard deviation of the other rows, so that under the null
  // hypothesis each is equally likely to have the largest value. (With those of the permutations for all rows, the permutations would look less extreme
  // than the data.) A predictor that is rarely split on can have the same proportion in all other rows, so the standard deviations
  // have a floor, the average one. It is the same for all rows, which keeps the argument valid (calibration/selection_global_se/).
  double sum_of_sds = 0;
  int num_varying = 0;
  for (int j = 0; j < p; j++) {
    const double sd = std::sqrt(sample_variance(&proportions[static_cast<std::size_t>(j) * rows], rows));
    if (sd > 0) {
      sum_of_sds += sd;
      num_varying++;
    }
  }
  s.se_floor = num_varying > 0 ? sum_of_sds / num_varying : 0;
  for (int j = 0; j < p && num_permuted > 1; j++) {
    check_for_interrupt();
    const double* col = &proportions[static_cast<std::size_t>(j) * rows];
    const double mean = std::accumulate(col, col + rows, 0.0) / rows;
    double squares = 0;
    for (int i = 0; i < rows; i++) {
      squares += (col[i] - mean) * (col[i] - mean);
    }
    for (int i = 0; i < rows; i++) {
      // of the other rows, from those of all: taking out a value moves the mean by its distance / (rows - 1)
      const double distance = col[i] - mean, from_others = distance * rows / (rows - 1.0);
      const double variance = std::max(0.0, squares - distance * from_others) / (rows - 2.0);
      const double sd = std::max(std::sqrt(variance), s.se_floor);
      z[static_cast<std::size_t>(j) * rows + i] = sd > 0 ? from_others / sd : 0;
      largest_standardized[i] = std::max(largest_standardized[i], z[static_cast<std::size_t>(j) * rows + i]);
    }
  }
  s.global_se_constant = std::max(0.0, cutoff_above(std::vector<double>(largest_standardized.begin() + 1, largest_standardized.end()), max_as_large));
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
    if (z[static_cast<std::size_t>(j) * rows] > s.global_se_constant) {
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
  const ModelSpec permuted = with_uniform_splits(s.permuted);  // as permuted_inclusion_proportions
  for (int f = 0; f < num_folds; f++) {
    of_fold.push_back(permuted.has_seed ? seeded(permuted, BuildSeeds(permuted, -1 - f).model) : permuted);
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
              within < s.num_for_average ? data_of_fold->sample_var_y : data_of_fold->variance->estimate(build.y);
        }
        build.use = [&, f, within, data_of_fold](const ModelResult& r) { props[f][within] = inclusion_of(r, permuted, p, false); };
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
        std::vector<double> x_test;
        for (int j : cols) {
          const auto col = data_of_fold->x_test.begin() + static_cast<std::ptrdiff_t>(j) * n_test;
          x_test.insert(x_test.end(), col, col + n_test);
        }
        Build build;
        build.spec = seeded(s.final, BuildSeeds(s.final, -1 - num_folds - with_model[b]).model);
        build.spec.settings.cov_split_prior.clear();
        build.spec.settings.interaction_groups = groups_of_columns(s.final.settings.interaction_groups, cols);
        std::vector<int> all_rows(n);
        std::iota(all_rows.begin(), all_rows.end(), 0);
        build.x = std::make_shared<const Predictors>(*data_of_fold->x, all_rows, cols);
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

Choice cross_validate_and_choose(const std::vector<CrossValidation>& all, const std::function<void(double)>& report) {
  double total = 0, before = 0;
  for (const CrossValidation& cv : all) {
    total += cv.work;
  }
  Choice out;
  for (std::size_t v = 0; v < all.size(); v++) {
    const std::vector<Candidate> candidates = all[v].evaluate([&](int num_done) { report((before + all[v].work * std::min(1.0, all[v].share_done(num_done))) / total); });
    for (const Candidate& c : candidates) {
      if (c.share == 1 && !std::isnan(c.error) &&
          (out.cross_validation < 0 || c.error < out.best.error || (c.error == out.best.error && c.round < out.best.round))) {
        out.cross_validation = static_cast<int>(v);
        out.best = c;
      }
    }
    before += all[v].work;
  }
  report(1);
  return out;
}

int num_models_of_grid(const std::vector<GridPoint>& grid, int num_folds, bool classification, double least_share) {
  if (classification || least_share > 1) {
    return num_folds * static_cast<int>(grid.size());
  }
  std::set<std::tuple<double, double, int>> groups;
  for (const GridPoint& g : grid) {
    groups.insert(std::make_tuple(g.k, g.alpha, g.num_trees));
  }
  return num_folds * static_cast<int>(groups.size());
}

}  // namespace bart
