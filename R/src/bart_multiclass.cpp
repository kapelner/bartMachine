#include "bart_core.h"
#include "bart_multiclass.h"

#include "bart_data.h"
#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_log_linear.h"
#include "bart_math.h"
#include "bart_multinomial.h"
#include "bart_parallel.h"
#include "bart_rng.h"
#include "bart_summaries.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace multiclass_detail {

void check_classes(const std::vector<int>& y, int n, int num_classes) {
  if (num_classes < 3) {
    throw std::invalid_argument("a multiclass model needs at least 3 classes");
  }
  if (static_cast<int>(y.size()) != n) {
    throw std::invalid_argument("the response and the predictors have different numbers of records");
  }
  std::vector<int> counts(num_classes, 0);
  for (int c : y) {
    if (c < 0 || c >= num_classes) {
      throw std::invalid_argument("the classes must be coded 0, ..., K - 1");
    }
    counts[c]++;
  }
  if (std::find(counts.begin(), counts.end(), 0) != counts.end()) {
    throw std::invalid_argument("every class needs at least one record");
  }
}

MulticlassModel build_sequential(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y, int num_threads,
                                 const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, ModelSpec& built) {
  const int k_all = spec.num_classes;
  std::vector<int> order = spec.class_order;
  if (order.empty()) {
    order.resize(k_all);
    std::iota(order.begin(), order.end(), 0);
  }
  std::vector<int> sorted = order;
  std::sort(sorted.begin(), sorted.end());
  bool valid = static_cast<int>(sorted.size()) == k_all;
  for (int k = 0; valid && k < k_all; k++) {
    valid = sorted[k] == k;
  }
  if (!valid) {
    throw std::invalid_argument("the class order must have every class once");
  }
  ModelSpec model = spec.model;
  if (!model.has_seed) {
    model.seed = fresh_seed();
    model.has_seed = true;
  }
  const auto all = std::make_shared<const Predictors>(std::vector<double>(x, x + static_cast<std::size_t>(n) * p), n, p, num_threads);
  std::vector<int> columns(p);
  std::iota(columns.begin(), columns.end(), 0);
  std::vector<int> position(k_all);  // of each class in the order
  for (int k = 0; k < k_all; k++) {
    position[order[k]] = k;
  }
  MulticlassModel out;
  out.forests.resize(k_all - 1);
  out.num_leaves.resize(k_all - 1);
  const auto plan = [&](int b) {
    // the records of classes order[b], order[b + 1], ...; the response: 1 for order[b]
    std::vector<int> rows;
    std::vector<double> is_first;
    for (int i = 0; i < n; i++) {
      if (position[y[i]] >= b) {
        rows.push_back(i);
        is_first.push_back(y[i] == order[b] ? 1 : 0);
      }
    }
    Build build;
    build.spec = seeded(model, derive_seed(model.seed, b));
    build.x = std::make_shared<const Predictors>(*all, rows, columns);
    build.y = std::move(is_first);
    build.use = [&out, b](const ModelResult& r) {
      out.forests[b] = r.forest;
      out.num_leaves[b] = r.num_leaves;
    };
    return build;
  };
  if (stop != nullptr) {
    std::vector<Build> builds;
    for (int b = 0; b < k_all - 1; b++) {
      builds.push_back(plan(b));
    }
    std::vector<ModelResult> results = build_together(std::move(builds), num_threads, "Binary model", between_slices, stop, &built);
    for (int b = 0; b < k_all - 1; b++) {
      out.forests[b] = std::move(results[b].forest);
      out.num_leaves[b] = std::move(results[b].num_leaves);
    }
  } else {
    run_builds(k_all - 1, model.num_chains, num_threads, "Binary model", plan, [&](int) {
      if (between_slices) {  // may be empty, as for build_model
        between_slices(std::vector<int>());
      }
    });
  }
  out.method = MulticlassMethod::sequential;
  out.forest_class.assign(order.begin(), order.end() - 1);
  out.last_class = order.back();
  return out;
}

}  // namespace multiclass_detail

MulticlassModel build_multiclass(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y, int num_threads,
                                 const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, ModelSpec* built_out) {
  using namespace multiclass_detail;
  if (!spec.model.settings.classification) {
    throw std::invalid_argument("a multiclass model needs the settings of classification");
  }
  check_classes(y, n, spec.num_classes);
  MulticlassModel out;
  ModelSpec built = spec.model;
  if (spec.method == MulticlassMethod::sequential) {
    out = build_sequential(spec, x, n, p, y, num_threads, between_slices, stop, built);
  } else {
    const bool full = spec.method == MulticlassMethod::probit;
    const int k_all = spec.num_classes;
    const int reference = spec.reference_class < 0 ? k_all - 1 : spec.reference_class;
    if (reference >= k_all) {
      throw std::invalid_argument("the reference class does not exist");
    }
    // the classes of the utilities: with a full covariance the reference class is last
    std::vector<int> utility_class;
    for (int k = 0; k < k_all; k++) {
      if (!full || k != reference) {
        utility_class.push_back(k);
      }
    }
    if (full) {
      utility_class.push_back(reference);
    }
    std::vector<int> code(k_all);
    for (int u = 0; u < k_all; u++) {
      code[utility_class[u]] = u;
    }
    std::vector<int> y_coded(y.size());
    for (std::size_t i = 0; i < y.size(); i++) {
      y_coded[i] = code[y[i]];
    }
    MultinomialSpec m;
    m.model = spec.model;
    m.num_classes = k_all;
    m.full_covariance = full;
    m.gamma_variance = spec.gamma_variance;
    m.phi_df = spec.phi_df;
    m.phi_scale = spec.phi_scale;
    const auto predictors = std::make_shared<const Predictors>(Predictors::without_values(x, n, p, num_threads));
    MultinomialResult r = spec.method == MulticlassMethod::logit ? build_logit(spec.model, k_all, predictors, y_coded, num_threads, between_slices, stop, &built)
                                                                 : build_multinomial(m, predictors, y_coded, num_threads, between_slices, stop, &built);
    out.method = spec.method;
    out.forests = std::move(r.forests);
    out.covariances = std::move(r.covariances);
    out.sigma22 = std::move(r.covariance_trace);
    const int d = m.num_utilities();
    out.forest_class.assign(utility_class.begin(), utility_class.begin() + d);
    out.last_class = full ? reference : -1;
    // r.num_leaves is (num_iterations + 1) x D x num_chains
    const std::size_t per = static_cast<std::size_t>(built.num_iterations()) + 1;
    out.num_leaves.assign(d, std::vector<int>());
    for (int c = 0; built.num_samples > 0 && c < built.num_chains; c++) {
      for (int k = 0; k < d; k++) {
        const auto from = r.num_leaves.begin() + static_cast<std::ptrdiff_t>((static_cast<std::size_t>(c) * d + k) * per);
        out.num_leaves[k].insert(out.num_leaves[k].end(), from, from + static_cast<std::ptrdiff_t>(per));
      }
    }
  }
  out.num_classes = spec.num_classes;
  out.num_samples = built.num_samples;
  out.num_trees = spec.model.settings.num_trees;
  out.p = p;
  if (built_out != nullptr) {
    *built_out = spec.model;
    built_out->num_chains = built.num_chains;
    built_out->num_samples = built.num_samples;
  }
  return out;
}

MulticlassView view_of(const MulticlassModel& model) {
  MulticlassView v{model.method, model.num_classes, {}, model.forest_class.data(), model.last_class,
                   model.covariances.empty() ? nullptr : model.covariances.data()};
  for (const ForestArrays& f : model.forests) {
    v.forests.push_back({model.num_samples, model.num_trees, model.p, f.tree_start.data(), f.split_attribute.data(), f.value.data(),
                         f.left_child.data(), f.missing_right.data()});
  }
  return v;
}

void multiclass_probabilities(const MulticlassView& model, const double* x, int n, int num_mc, int num_threads, double* draws, double* mean) {
  const int k_all = model.num_classes;
  const int num_forests = static_cast<int>(model.forests.size());
  if (model.method != MulticlassMethod::sequential) {
    std::vector<int> column_class(model.forest_class, model.forest_class + num_forests);
    if (model.method == MulticlassMethod::probit) {
      column_class.push_back(model.last_class);
    }
    multinomial_probabilities(model.forests, model.method == MulticlassMethod::probit ? model.covariances : nullptr, k_all, x, n, num_mc,
                              num_threads, draws, mean, column_class.data(), model.method == MulticlassMethod::logit);
    return;
  }
  if (num_forests != k_all - 1 || num_forests < 1) {
    throw std::invalid_argument("a sequential model has K - 1 forests");
  }
  if (n == 0) {
    return;
  }
  const int num_samples = model.forests[0].num_samples;
  ResponseScale probit;
  probit.classification = true;
  std::vector<std::unique_ptr<ForestEvaluator>> evaluators;
  for (const ForestView& f : model.forests) {
    if (f.num_samples != num_samples || f.p != model.forests[0].p) {
      throw std::invalid_argument("the forests of a multiclass model must have the same samples and predictors");
    }
    evaluators.push_back(std::make_unique<ForestEvaluator>(f, probit, n));
  }
  const std::size_t nn = static_cast<std::size_t>(n), ss = static_cast<std::size_t>(num_samples);
  parallel_blocks((n - 1) / BLOCK + 1, num_threads, [&]() {
    return [&, buffers = ForestEvaluator::Buffers(), q = std::vector<double>(), remaining = std::vector<double>(),
            sums = std::vector<double>()](int b) mutable {
      const int first = b * BLOCK, rows = std::min(BLOCK, n - first);
      q.resize(static_cast<std::size_t>(rows) * ss);
      remaining.assign(static_cast<std::size_t>(rows) * ss, 1.0);
      sums.assign(static_cast<std::size_t>(rows) * k_all, 0.0);
      const auto put = [&](int k, int i, int s, double value) {
        sums[i + static_cast<std::size_t>(k) * rows] += value;
        if (draws != nullptr) {
          draws[(first + i) + nn * (s + ss * k)] = value;
        }
      };
      for (int f = 0; f < num_forests; f++) {
        evaluators[f]->evaluate(x + first, nn, rows, buffers, q.data(), rows, nullptr);
        for (int s = 0; s < num_samples; s++) {
          for (int i = 0; i < rows; i++) {
            const std::size_t at = static_cast<std::size_t>(s) * rows + i;
            put(model.forest_class[f], i, s, q[at] * remaining[at]);
            remaining[at] *= 1 - q[at];
          }
        }
      }
      for (int s = 0; s < num_samples; s++) {
        for (int i = 0; i < rows; i++) {
          put(model.last_class, i, s, remaining[static_cast<std::size_t>(s) * rows + i]);
        }
      }
      if (mean != nullptr) {
        for (int k = 0; k < k_all; k++) {
          for (int i = 0; i < rows; i++) {
            mean[(first + i) + nn * k] = sums[i + static_cast<std::size_t>(k) * rows] / num_samples;
          }
        }
      }
    };
  });
}

MulticlassErrors multiclass_errors(const int* y, const double* prob, int n, int num_classes) {
  MulticlassErrors e;
  e.counts.assign(static_cast<std::size_t>(num_classes) * num_classes, 0);
  double brier = 0, log_loss = 0;
  int wrong = 0;
  const std::size_t nn = static_cast<std::size_t>(n);
  for (int i = 0; i < n; i++) {
    if (y[i] < 0 || y[i] >= num_classes) {
      throw std::invalid_argument("the classes must be coded 0, ..., K - 1");
    }
    int best = 0;
    for (int k = 0; k < num_classes; k++) {
      const double pk = prob[i + nn * k];
      const double d = pk - (k == y[i] ? 1 : 0);
      brier += d * d;
      if (pk > prob[i + nn * best]) {
        best = k;
      }
    }
    log_loss -= portable_log(std::max(prob[i + nn * y[i]], 1e-15));
    e.counts[y[i] + static_cast<std::size_t>(num_classes) * best]++;
    wrong += best != y[i];
  }
  e.brier = brier / n;
  e.log_loss = log_loss / n;
  e.misclassified = static_cast<double>(wrong) / n;
  return e;
}

void multiclass_intervals(const double* draws, int n, int num_samples, int num_classes, double coverage, int num_threads, double* intervals) {
  const std::size_t slice = static_cast<std::size_t>(n) * num_samples;
  for (int k = 0; k < num_classes; k++) {
    credible_intervals(draws_in_matrix(draws + slice * k, n, num_samples), n, num_samples, coverage, num_threads,
                       intervals + static_cast<std::size_t>(n) * 2 * k);
  }
}

bool is_multiclass_kind(ModelKind kind) {
  return kind == ModelKind::multiclass_sequential || kind == ModelKind::multiclass_probit_independent || kind == ModelKind::multiclass_probit ||
         kind == ModelKind::multiclass_logit;
}

StoredModel stored_multiclass(const MulticlassModel& model, const MulticlassFileInfo& info) {
  if (static_cast<int>(info.class_labels.size()) != model.num_classes || static_cast<int>(info.features.size()) != model.p) {
    throw std::invalid_argument("the class labels or the features do not fit the model");
  }
  StoredModel out;
  out.kind = model.method == MulticlassMethod::sequential           ? ModelKind::multiclass_sequential
             : model.method == MulticlassMethod::probit_independent ? ModelKind::multiclass_probit_independent
             : model.method == MulticlassMethod::logit              ? ModelKind::multiclass_logit
                                                                    : ModelKind::multiclass_probit;
  out.use_missing_data = info.use_missing_data;
  out.missing_indicators = info.missing_indicators;
  out.columns = info.columns;
  const bool sequential = model.method == MulticlassMethod::sequential;
  for (std::size_t k = 0; k < model.forests.size(); k++) {
    StoredForest f;
    f.classification = sequential;
    f.num_trees = model.num_trees;
    f.num_samples = model.num_samples;
    f.num_chains = info.num_chains;
    f.has_seed = info.has_seed;
    f.seed = info.seed;
    f.y_min = sequential ? 0 : -0.5;
    f.y_max = sequential ? 1 : 0.5;
    f.features = info.features;
    f.forest = model.forests[k];
    f.forest.leaf_y_avg.clear();
    if (!sequential) {
      f.kept_sigsqs.assign(static_cast<std::size_t>(model.num_samples), 1.0);  // the file holds a variance per sample of a forest that is not probit
    }
    out.forests.emplace_back("forest_" + std::to_string(k + 1), std::move(f));
  }
  out.numbers["forest_class"] = std::vector<double>(model.forest_class.begin(), model.forest_class.end());
  out.numbers["last_class"] = {static_cast<double>(model.last_class)};
  out.numbers["num_mc"] = {static_cast<double>(info.num_mc)};
  if (model.method == MulticlassMethod::probit) {
    out.numbers["covariances"] = model.covariances;
  }
  out.texts["class_labels"] = info.class_labels;
  return out;
}

MulticlassModel multiclass_of_stored(const StoredModel& stored, MulticlassFileInfo* info) {
  if (!is_multiclass_kind(stored.kind)) {
    throw std::invalid_argument("the model file does not hold a multiclass model");
  }
  MulticlassModel out;
  out.method = stored.kind == ModelKind::multiclass_sequential           ? MulticlassMethod::sequential
               : stored.kind == ModelKind::multiclass_probit_independent ? MulticlassMethod::probit_independent
               : stored.kind == ModelKind::multiclass_logit              ? MulticlassMethod::logit
                                                                         : MulticlassMethod::probit;
  const std::vector<std::string>& labels = stored.texts.at("class_labels");
  out.num_classes = static_cast<int>(labels.size());
  const StoredForest& first = stored.forests.at(0).second;
  out.num_samples = first.num_samples;
  out.num_trees = first.num_trees;
  out.p = static_cast<int>(first.features.size());
  for (const auto& f : stored.forests) {
    out.forests.push_back(f.second.forest);
  }
  for (double c : stored.numbers.at("forest_class")) {
    out.forest_class.push_back(static_cast<int>(c));
  }
  out.last_class = static_cast<int>(stored.numbers.at("last_class").at(0));
  if (stored.numbers.count("covariances") == 1) {
    out.covariances = stored.numbers.at("covariances");
  }
  if (info != nullptr) {
    info->class_labels = labels;
    info->features = first.features;
    info->columns = stored.columns;
    info->use_missing_data = stored.use_missing_data;
    info->missing_indicators = stored.missing_indicators;
    info->num_chains = first.num_chains;
    info->has_seed = first.has_seed;
    info->seed = first.seed;
    const auto mc = stored.numbers.find("num_mc");
    info->num_mc = mc != stored.numbers.end() && !mc->second.empty() ? static_cast<int>(mc->second[0]) : 500;
  }
  return out;
}

double loss_of(const MulticlassErrors& errors, MulticlassLoss loss) {
  switch (loss) {
    case MulticlassLoss::brier:
      return errors.brier;
    case MulticlassLoss::log_loss:
      return errors.log_loss;
    default:
      return errors.misclassified;
  }
}

namespace multiclass_detail {

// Some rows of an n x p column-major matrix, as a matrix of their own
std::vector<double> rows_of_matrix(const double* x, int n, int p, const std::vector<int>& rows) {
  const std::size_t m = rows.size();
  std::vector<double> out(m * static_cast<std::size_t>(p));
  for (int j = 0; j < p; j++) {
    for (std::size_t i = 0; i < m; i++) {
      out[i + m * j] = x[rows[i] + static_cast<std::size_t>(n) * j];
    }
  }
  return out;
}

// The posterior means of the class probabilities of a fitted model at the rows of x
std::vector<double> mean_probabilities(const MulticlassModel& model, const double* x, int n, int num_mc, int num_threads) {
  std::vector<double> mean(static_cast<std::size_t>(n) * model.num_classes);
  multiclass_probabilities(view_of(model), x, n, num_mc, num_threads, nullptr, mean.data());
  return mean;
}

std::int32_t seed_or_fresh(const ModelSpec& spec) { return spec.has_seed ? spec.seed : fresh_seed(); }

}  // namespace multiclass_detail

std::vector<double> multiclass_held_out(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y, const std::vector<int>& folds,
                                        int num_mc, int num_threads, const std::function<void(const std::vector<int>&)>& between_slices) {
  using namespace multiclass_detail;
  check_classes(y, n, spec.num_classes);
  if (static_cast<int>(folds.size()) != n) {
    throw std::invalid_argument("every record needs a fold");
  }
  const int num_folds = *std::max_element(folds.begin(), folds.end());
  if (*std::min_element(folds.begin(), folds.end()) < 1 || num_folds < 2) {
    throw std::invalid_argument("the folds must be numbered 1, ..., F with F at least 2");
  }
  const int k_all = spec.num_classes;
  const std::int32_t seed = seed_or_fresh(spec.model);
  std::vector<double> oof(static_cast<std::size_t>(n) * k_all, NaN);
  for (int f = 1; f <= num_folds; f++) {
    std::vector<int> train, test;
    for (int i = 0; i < n; i++) {
      (folds[i] == f ? test : train).push_back(i);
    }
    if (test.empty()) {
      continue;
    }
    std::vector<int> y_train;
    for (int i : train) {
      y_train.push_back(y[i]);
    }
    std::vector<int> present(k_all, 0);
    for (int c : y_train) {
      present[c] = 1;
    }
    if (std::find(present.begin(), present.end(), 0) != present.end()) {
      throw std::invalid_argument("a class has no records outside fold " + std::to_string(f) + ": use fewer folds");
    }
    MulticlassSpec s = spec;
    s.model = seeded(spec.model, derive_seed(seed, f));
    const std::vector<double> x_train = rows_of_matrix(x, n, p, train), x_test = rows_of_matrix(x, n, p, test);
    const MulticlassModel model = build_multiclass(s, x_train.data(), static_cast<int>(train.size()), p, y_train, num_threads, between_slices);
    const std::vector<double> mean = mean_probabilities(model, x_test.data(), static_cast<int>(test.size()), num_mc, num_threads);
    for (int k = 0; k < k_all; k++) {
      for (std::size_t i = 0; i < test.size(); i++) {
        oof[test[i] + static_cast<std::size_t>(n) * k] = mean[i + test.size() * k];
      }
    }
  }
  return oof;
}

std::vector<MulticlassErrors> multiclass_cross_validate(const MulticlassSpec& spec, const std::vector<ModelSpec>& settings, const double* x,
                                                        int n, int p, const std::vector<int>& y, const std::vector<int>& folds, int num_mc,
                                                        int num_threads,
                                                        const std::function<void(const std::vector<int>&)>& between_slices,
                                                        const std::function<void(int)>& after_setting) {
  std::vector<MulticlassErrors> out;
  for (const ModelSpec& setting : settings) {
    MulticlassSpec s = spec;
    s.model = setting;
    out.push_back(multiclass_errors(y.data(), multiclass_held_out(s, x, n, p, y, folds, num_mc, num_threads, between_slices).data(), n, spec.num_classes));
    if (after_setting) {
      after_setting(static_cast<int>(out.size()));
    }
  }
  return out;
}

std::vector<double> multiclass_permuted_losses(const MulticlassSpec& spec, const double* x, int n, int p, const std::vector<int>& y,
                                               const std::vector<int>& columns, int num_permutations, MulticlassLoss loss, int num_mc,
                                               int num_threads, const std::function<void(const std::vector<int>&)>& between_slices) {
  using namespace multiclass_detail;
  check_classes(y, n, spec.num_classes);
  for (int j : columns) {
    if (j < 0 || j >= p) {
      throw std::invalid_argument("a column to permute does not exist");
    }
  }
  const std::int32_t seed = seed_or_fresh(spec.model);
  std::vector<double> out;
  for (int b = 0; b < num_permutations; b++) {
    std::vector<double> order(n);
    std::iota(order.begin(), order.end(), 0.0);
    Rng(derive_seed(seed, 2LL * b)).shuffle(order);
    std::vector<double> x_b(x, x + static_cast<std::size_t>(n) * p);
    std::vector<int> y_b = y;
    if (columns.empty()) {
      for (int i = 0; i < n; i++) {
        y_b[i] = y[static_cast<int>(order[i])];
      }
    } else {
      for (int j : columns) {
        for (int i = 0; i < n; i++) {
          x_b[i + static_cast<std::size_t>(n) * j] = x[static_cast<int>(order[i]) + static_cast<std::size_t>(n) * j];
        }
      }
    }
    MulticlassSpec s = spec;
    s.model = seeded(spec.model, derive_seed(seed, 2LL * b + 1));
    const MulticlassModel model = build_multiclass(s, x_b.data(), n, p, y_b, num_threads, between_slices);
    const std::vector<double> mean = mean_probabilities(model, x_b.data(), n, num_mc, num_threads);
    out.push_back(loss_of(multiclass_errors(y_b.data(), mean.data(), n, spec.num_classes), loss));
  }
  return out;
}

std::vector<double> multiclass_partial_dependence(const MulticlassView& model, const double* x, int n, int column, const std::vector<double>& values,
                                                  int num_mc, int num_threads) {
  if (model.forests.empty()) {
    throw std::invalid_argument("the model has no forests");
  }
  const int p = model.forests[0].p, num_samples = model.forests[0].num_samples, k_all = model.num_classes;
  if (column < 0 || column >= p) {
    throw std::invalid_argument("the column of the partial dependence does not exist");
  }
  const std::size_t v_all = values.size(), ss = static_cast<std::size_t>(num_samples);
  std::vector<double> out(v_all * ss * k_all, 0.0);
  if (model.method != MulticlassMethod::sequential && model.method != MulticlassMethod::logit) {  // the GPU's kernels are those of the probit models
    const bool full = model.method == MulticlassMethod::probit;
    std::vector<int> column_class(model.forest_class, model.forest_class + model.forests.size());
    if (full) {
      column_class.push_back(model.last_class);
    }
    if (multinomial_partial_dependence_on_gpu(model.forests, full ? model.covariances : nullptr, k_all, x, n, column, values, num_mc, num_threads, out.data(),
                                              column_class.data())) {
      return out;
    }
  }
  const int chunk = 256;  // rows at a time: their draws are chunk x num_samples x K numbers
  std::vector<double> x_chunk, draws;
  for (std::size_t v = 0; v < v_all; v++) {
    for (int first = 0; first < n; first += chunk) {
      const int rows = std::min(chunk, n - first);
      x_chunk.resize(static_cast<std::size_t>(rows) * p);
      for (int j = 0; j < p; j++) {
        for (int i = 0; i < rows; i++) {
          x_chunk[i + static_cast<std::size_t>(rows) * j] = j == column ? values[v] : x[(first + i) + static_cast<std::size_t>(n) * j];
        }
      }
      draws.assign(static_cast<std::size_t>(rows) * ss * k_all, 0.0);
      multiclass_probabilities(model, x_chunk.data(), rows, num_mc, num_threads, draws.data(), nullptr);
      for (int k = 0; k < k_all; k++) {
        for (std::size_t s = 0; s < ss; s++) {
          double sum = 0;
          for (int i = 0; i < rows; i++) {
            sum += draws[i + static_cast<std::size_t>(rows) * (s + ss * k)];
          }
          out[v + v_all * (s + ss * k)] += sum / n;
        }
      }
    }
  }
  return out;
}

}  // namespace bart
