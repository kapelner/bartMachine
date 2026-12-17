#include "bart_core.h"
#include "bart_model.h"

#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_rng.h"

#include <algorithm>

namespace bart {

int ModelSpec::num_kept(int chain) const {
  const long long first = static_cast<long long>(chain) * samples_per_chain();
  return static_cast<int>(std::max(0LL, std::min(static_cast<long long>(samples_per_chain()), num_samples - first)));
}

ForestView ModelResult::view(const ModelSpec& spec, int p) const {
  return {spec.num_samples,        spec.settings.num_trees, p, forest.tree_start.data(), forest.split_attribute.data(),
          forest.value.data(),     forest.left_child.data(), forest.missing_right.data()};
}

namespace {

// A model whose chains may run one after the other (advance) or on several threads (chain by chain)
class Model {
 public:
  Model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample)
      : spec_(spec), x_(std::move(x)), in_sample_(in_sample), results_(spec.num_chains) {
    if (!spec_.has_seed) {
      spec_.seed = fresh_seed();
    }
    y_ = std::make_shared<const Response>(std::move(y), spec_.settings);
  }

  std::unique_ptr<Chain> make_chain(int c) const {
    auto chain = std::make_unique<Chain>(x_, y_, spec_.settings, spec_.num_iterations(), spec_.num_kept(c),
                                         Rng(spec_.seed, c));
    if (in_sample_) {
      chain->accumulate_in_sample();
    }
    return chain;
  }

  void store(int c, Chain& chain) {
    ChainResult& r = results_[c];
    r.forest = std::move(chain.kept());
    r.sigsqs = chain.sigsqs();
    r.num_leaves = chain.num_leaves();
    r.mh_record = chain.mh_record();
    r.in_sample_hi = chain.in_sample_sum_hi();
    r.in_sample_lo = chain.in_sample_sum_lo();
  }

  // One iteration of the chain whose turn it is
  bool advance() {
    if (!current_) {
      current_ = make_chain(chain_);
    }
    if (!current_->iterate()) {
      store(chain_, *current_);
      current_.reset();
      chain_++;
    }
    return chain_ < spec_.num_chains;
  }

  // Pools the chains, in their order
  ModelResult finish() {
    ModelResult out;
    out.scale = y_->scale;
    std::size_t num_nodes = 0, num_leaves = 0;
    for (const ChainResult& r : results_) {
      num_nodes += r.forest.split_attribute.size();
      num_leaves += r.forest.leaf_y_avg.size();
    }
    if (num_nodes > static_cast<std::size_t>(std::numeric_limits<int>::max())) {
      throw std::runtime_error("the trees of this model have too many nodes: keep fewer samples or use fewer trees");
    }
    ForestArrays& f = out.forest;
    f.tree_start.reserve(static_cast<std::size_t>(spec_.num_samples) * spec_.settings.num_trees + 1);
    f.split_attribute.reserve(num_nodes);
    f.value.reserve(num_nodes);
    f.left_child.reserve(num_nodes);
    f.missing_right.reserve(num_nodes);
    f.leaf_y_avg.reserve(num_leaves);
    std::vector<double> hi(in_sample_ ? x_->n() : 0, 0.0), lo(hi);
    for (int c = 0; c < spec_.num_chains; c++) {
      ChainResult& r = results_[c];
      const int shift = static_cast<int>(f.split_attribute.size());
      for (std::size_t k = 1; k < r.forest.tree_start.size(); k++) {
        f.tree_start.push_back(r.forest.tree_start[k] + shift);
      }
      append(f.split_attribute, r.forest.split_attribute);
      append(f.value, r.forest.value);
      append(f.left_child, r.forest.left_child);
      append(f.missing_right, r.forest.missing_right);
      append(f.leaf_y_avg, r.forest.leaf_y_avg);
      r.forest = ForestArrays();
      for (double s : r.sigsqs) {
        out.sigsqs.push_back(y_->sigsq_to_response(s));
      }
      for (int j = 0; j < spec_.num_kept(c); j++) {
        out.kept_sigsqs.push_back(y_->sigsq_to_response(r.sigsqs[spec_.kept_iteration(j)]));
      }
      append(out.num_leaves, r.num_leaves);
      append(out.mh_record, r.mh_record);
      for (std::size_t i = 0; i < hi.size(); i++) {
        const double s = hi[i] + r.in_sample_hi[i];
        lo[i] += two_sum_error(hi[i], r.in_sample_hi[i], s) + r.in_sample_lo[i];
        hi[i] = s;
      }
    }
    out.in_sample_mean.resize(hi.size());
    for (std::size_t i = 0; i < hi.size(); i++) {
      out.in_sample_mean[i] = double_double_divide(hi[i], lo[i], spec_.num_samples);
    }
    return out;
  }

 private:
  struct ChainResult {
    ForestArrays forest;
    std::vector<double> sigsqs;
    std::vector<int> num_leaves;
    std::vector<unsigned char> mh_record;
    std::vector<double> in_sample_hi, in_sample_lo;
  };
  template <class T>
  static void append(std::vector<T>& to, const std::vector<T>& from) {
    to.insert(to.end(), from.begin(), from.end());
  }

  ModelSpec spec_;
  std::shared_ptr<const Predictors> x_;
  std::shared_ptr<const Response> y_;
  bool in_sample_;
  std::vector<ChainResult> results_;
  std::unique_ptr<Chain> current_;
  int chain_ = 0;
};

class ChainJob : public Job {
 public:
  ChainJob(Model& model, int c) : model_(model), c_(c), chain_(model.make_chain(c)) {}
  bool advance() override {
    if (chain_->iterate()) {
      return true;
    }
    model_.store(c_, *chain_);
    return false;
  }
  int progress() const override { return chain_->iteration(); }

 private:
  Model& model_;
  int c_;
  std::unique_ptr<Chain> chain_;
};

// Builds one model on one thread and hands the result on
class ModelJob : public Job {
 public:
  ModelJob(std::unique_ptr<Model> model, std::function<void(const ModelResult&)> use)
      : model_(std::move(model)), use_(std::move(use)) {}
  bool advance() override {
    if (model_->advance()) {
      return true;
    }
    use_(model_->finish());
    return false;
  }

 private:
  std::unique_ptr<Model> model_;
  std::function<void(const ModelResult&)> use_;
};

// The seeds of task t of a run: one for the task's own draws, one for its build
struct TaskSeeds {
  TaskSeeds(const ModelSpec& spec, int t)
      : draws(spec.has_seed ? derive_seed(spec.seed, 2LL * t) : fresh_seed()),
        build(spec.has_seed ? derive_seed(spec.seed, 2LL * t + 1) : fresh_seed()) {}
  std::int32_t draws, build;
};

std::function<void(const std::vector<int>&)> without_progress(const std::function<void()>& between_slices) {
  return [between_slices](const std::vector<int>&) {
    if (between_slices) {
      between_slices();
    }
  };
}

double permuted_sample_var_y(const PermutationData& data, const Predictors& x, const std::vector<double>& y,
                             double of_model) {
  if (!data.ols_for_permuted) {
    return of_model;
  }
  const double v = ols_residual_variance(x, y, data.impute_for_ols);
  return std::isnan(v) ? of_model : v;
}

}  // namespace

ModelResult build_model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample,
                        int num_threads, const std::function<void(const std::vector<int>&)>& between_slices) {
  Model model(spec, std::move(x), std::move(y), in_sample);
  run_jobs(spec.num_chains, num_threads, "Gibbs chain",
           [&](int c) -> std::unique_ptr<Job> { return std::make_unique<ChainJob>(model, c); }, between_slices);
  return model.finish();
}

std::vector<double> permuted_inclusion_proportions(const ModelSpec& spec, const PermutationData& data, int num_for_average,
                                                   int num_permuted, bool count_trees, int num_threads,
                                                   const std::function<void()>& between_slices) {
  const int p = data.x->p();
  const int num_builds = num_for_average + num_permuted;
  std::vector<std::vector<double>> props(num_builds);
  run_jobs(
      num_builds, num_threads, "variable importance build",
      [&](int b) -> std::unique_ptr<Job> {
        const TaskSeeds seeds(spec, b);
        ModelSpec build = spec;
        build.has_seed = true;
        build.seed = seeds.build;
        std::vector<double> y = data.y;
        if (b >= num_for_average) {
          Rng(seeds.draws).shuffle(y);
          build.settings.sample_var_y = permuted_sample_var_y(data, *data.x, y, spec.settings.sample_var_y);
        }
        return std::make_unique<ModelJob>(
            std::make_unique<Model>(build, data.x, std::move(y), false), [&, b, build](const ModelResult& r) {
              std::vector<int> counts(static_cast<std::size_t>(build.num_samples) * p);
              count_splits(r.view(build, p), count_trees, counts.data());
              std::vector<double>& out = props[b];
              out.assign(p, 0.0);
              double total = 0;
              for (int j = 0; j < p; j++) {
                for (int g = 0; g < build.num_samples; g++) {
                  out[j] += counts[static_cast<std::size_t>(j) * build.num_samples + g];
                }
                total += out[j];
              }
              for (double& v : out) {
                v /= total;
              }
            });
      },
      without_progress(between_slices));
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

std::vector<double> permuted_pseudo_rsq(const ModelSpec& spec, const PermutationData& data,
                                        const std::vector<int>& predictors, int num_permuted, int num_threads,
                                        const std::function<void()>& between_slices) {
  const int n = data.x->n(), p = data.x->p();
  double mean = 0, sst = 0;
  for (double v : data.y) {
    mean += v;
  }
  mean /= n;
  for (double v : data.y) {
    sst += (v - mean) * (v - mean);
  }
  std::vector<double> rsqs(num_permuted);
  run_jobs(
      num_permuted, num_threads, "covariate importance permutation build",
      [&](int b) -> std::unique_ptr<Job> {
        const TaskSeeds seeds(spec, b);
        Rng rng(seeds.draws);
        ModelSpec build = spec;
        build.has_seed = true;
        build.seed = seeds.build;
        std::vector<double> y = data.y;
        std::shared_ptr<const Predictors> x = data.x;
        if (predictors.empty()) {
          rng.shuffle(y);
        } else {
          std::vector<double> permuted(data.x->column(0), data.x->column(0) + static_cast<std::size_t>(n) * p);
          for (int j : predictors) {
            std::vector<double> col(data.x->column(j), data.x->column(j) + n);
            rng.shuffle(col);
            std::copy(col.begin(), col.end(), permuted.begin() + static_cast<std::ptrdiff_t>(j) * n);
          }
          x = std::make_shared<const Predictors>(std::move(permuted), n, p);
        }
        build.settings.sample_var_y = permuted_sample_var_y(data, *x, y, spec.settings.sample_var_y);
        return std::make_unique<ModelJob>(std::make_unique<Model>(build, x, std::move(y), false), [&, b, build, x](const ModelResult& r) {
              std::vector<double> fit(n);
              predict(r.view(build, p), r.scale, x->column(0), n, 1, nullptr, fit.data());
              double sse = 0;
              for (int i = 0; i < n; i++) {
                sse += (data.y[i] - fit[i]) * (data.y[i] - fit[i]);
              }
              rsqs[b] = sst == 0 ? 0 : 1 - sse / sst;
            });
      },
      without_progress(between_slices));
  return rsqs;
}

std::vector<double> cross_validate(const ModelSpec& spec, const PermutationData& data, const std::vector<int>& fold,
                                   int num_folds, const std::vector<double>& fold_sample_var_y, int num_threads,
                                   const std::function<void()>& between_slices) {
  const int n = data.x->n(), p = data.x->p();
  if (static_cast<int>(fold.size()) != n || static_cast<int>(fold_sample_var_y.size()) != num_folds) {
    throw std::invalid_argument("cross-validation needs a fold per record and an estimate per fold");
  }
  std::vector<double> out(n, NaN);
  run_jobs(
      num_folds, num_threads, "cross-validation fold",
      [&](int f) -> std::unique_ptr<Job> {
        const TaskSeeds seeds(spec, f);
        ModelSpec build = spec;
        build.has_seed = true;
        build.seed = seeds.build;
        build.settings.sample_var_y = fold_sample_var_y[f];
        std::vector<int> train, test;
        for (int i = 0; i < n; i++) {
          (fold[i] == f + 1 ? test : train).push_back(i);
        }
        const auto rows = [&](const std::vector<int>& which) {
          std::vector<double> x;
          x.reserve(which.size() * p);
          for (int j = 0; j < p; j++) {
            for (int i : which) {
              x.push_back(data.x->column(j)[i]);
            }
          }
          return x;
        };
        std::vector<double> y;
        y.reserve(train.size());
        for (int i : train) {
          y.push_back(data.y[i]);
        }
        auto x = std::make_shared<const Predictors>(rows(train), static_cast<int>(train.size()), p);
        std::vector<double> x_test = rows(test);
        return std::make_unique<ModelJob>(
            std::make_unique<Model>(build, x, std::move(y), false), [&out, p, build, test, x_test](const ModelResult& r) {
              std::vector<double> fit(test.size());
              predict(r.view(build, p), r.scale, x_test.data(), static_cast<int>(test.size()), 1, nullptr, fit.data());
              for (std::size_t i = 0; i < test.size(); i++) {
                out[test[i]] = fit[i];
              }
            });
      },
      without_progress(between_slices));
  return out;
}

double ols_residual_variance(const Predictors& x, const std::vector<double>& y, bool impute) {
  const int n = x.n(), p = x.p();
  const double lowest = *std::min_element(y.begin(), y.end());
  const double range = *std::max_element(y.begin(), y.end()) - lowest;
  std::vector<double> y_trans(n);
  for (int i = 0; i < n; i++) {
    y_trans[i] = (y[i] - lowest) / range - 0.5;
  }
  if (p >= n) {
    return sample_variance(y_trans.data(), n);
  }
  // the predictors of the design (without those that have no values, if we impute) and its records
  std::vector<int> cols, rows;
  std::vector<double> means(p);
  for (int j = 0; j < p; j++) {
    double total = 0;
    int num = 0;
    for (int i = 0; i < n; i++) {
      if (!is_missing(x.column(j)[i])) {
        total += x.column(j)[i];
        num++;
      }
    }
    means[j] = total / num;
    if (!impute || num > 0) {
      cols.push_back(j);
    }
  }
  for (int i = 0; i < n; i++) {
    if (impute || std::none_of(cols.begin(), cols.end(), [&](int j) { return is_missing(x.column(j)[i]); })) {
      rows.push_back(i);
    }
  }
  const int m = static_cast<int>(rows.size());
  if (m == 0) {
    return NaN;
  }
  // Householder QR of the design with an intercept, skipping the columns that are combinations of those before them
  const int q = static_cast<int>(cols.size()) + 1;
  Eigen::ArrayXXd a(m, q + 1);  // the last column is the response
  a.col(0).setOnes();
  for (int c = 1; c < q; c++) {
    const double* col = x.column(cols[c - 1]);
    for (int i = 0; i < m; i++) {
      a(i, c) = is_missing(col[rows[i]]) ? means[cols[c - 1]] : col[rows[i]];
    }
  }
  for (int i = 0; i < m; i++) {
    a(i, q) = y_trans[rows[i]];
  }
  int rank = 0;
  for (int c = 0; c < q && rank < m; c++) {
    const double norm = std::sqrt(kernels().sum_of_squares(&a(rank, c), m - rank));
    if (norm == 0 || norm < 1e-7 * std::sqrt(kernels().sum_of_squares(&a(0, c), m))) {
      continue;
    }
    Eigen::ArrayXd v = a.col(c).tail(m - rank);
    v[0] += v[0] >= 0 ? norm : -norm;
    const double v_sq = kernels().sum_of_squares(v.data(), m - rank);
    for (int c2 = c + 1; c2 <= q; c2++) {
      double dot = 0;
      for (int i = 0; i < m - rank; i++) {
        dot += v[i] * a(rank + i, c2);
      }
      a.col(c2).tail(m - rank) -= (2 * dot / v_sq) * v;
    }
    rank++;
  }
  const double sse = rank < m ? kernels().sum_of_squares(&a(rank, q), m - rank) : 0;
  return sse / (m - 1);
}

}  // namespace bart
