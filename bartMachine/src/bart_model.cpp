#include "bart_core.h"
#include "bart_model.h"

#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <atomic>
#include <mutex>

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

// A model whose chains run on any threads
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
};

// Runs one chain; then calls done
class ChainJob : public Job {
 public:
  ChainJob(std::shared_ptr<Model> model, int c, std::function<void()> done)
      : model_(std::move(model)), c_(c), done_(std::move(done)), chain_(model_->make_chain(c)) {}
  bool advance() override {
    if (chain_->iterate()) {
      return true;
    }
    iterations_ = chain_->iteration();
    model_->store(c_, *chain_);
    chain_.reset();
    done_();
    return false;
  }
  int progress() const override { return chain_ ? chain_->iteration() : iterations_; }

 private:
  std::shared_ptr<Model> model_;
  int c_;
  std::function<void()> done_;
  std::unique_ptr<Chain> chain_;
  int iterations_ = 0;  // of the chain, once it is done
};

}  // namespace

ModelResult build_model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample,
                        int num_threads, const std::function<void(const std::vector<int>&)>& between_slices) {
  const auto model = std::make_shared<Model>(spec, std::move(x), std::move(y), in_sample);
  run_jobs(spec.num_chains, num_threads, "Gibbs chain",
           [&](int c) -> std::unique_ptr<Job> { return std::make_unique<ChainJob>(model, c, [] {}); }, between_slices);
  return model->finish();
}

double PriorVariance::estimate(const Predictors& x, const std::vector<double>& y) const {
  const double lowest = *std::min_element(y.begin(), y.end());
  const double range = *std::max_element(y.begin(), y.end()) - lowest;
  if (from == From::given) {
    return given / (range * range);
  }
  if (from == From::variance) {
    std::vector<double> y_trans(y.size());
    for (std::size_t i = 0; i < y.size(); i++) {
      y_trans[i] = (y[i] - lowest) / range - 0.5;
    }
    return sample_variance(y_trans.data(), static_cast<int>(y.size()));
  }
  const double v = ols_residual_variance(x, y, impute);
  if (std::isnan(v) && range > 0) {
    throw std::invalid_argument("The data does not have enough full records to estimate a naive prediction error. Please rerun with "
                                "\"impute_for_lm\" set to true.");
  }
  return v;
}

std::vector<double> rows_of(const Predictors& x, const std::vector<int>& rows) {
  std::vector<double> out;
  out.reserve(rows.size() * x.p());
  for (int j = 0; j < x.p(); j++) {
    for (int i : rows) {
      out.push_back(x.column(j)[i]);
    }
  }
  return out;
}

std::vector<double> rows_of(const std::vector<double>& y, const std::vector<int>& rows) {
  std::vector<double> out;
  out.reserve(rows.size());
  for (int i : rows) {
    out.push_back(y[i]);
  }
  return out;
}

BuildSeeds::BuildSeeds(const ModelSpec& spec, long long b)
    : draws(spec.has_seed ? derive_seed(spec.seed, 2 * b) : fresh_seed()),
      model(spec.has_seed ? derive_seed(spec.seed, 2 * b + 1) : fresh_seed()) {}

ModelSpec seeded(const ModelSpec& spec, std::int32_t seed) {
  ModelSpec out = spec;
  out.has_seed = true;
  out.seed = seed;
  return out;
}

void run_builds(int num_builds, int num_chains, int num_threads, const std::string& noun, const std::function<Build(int)>& plan,
                const std::function<void(int)>& between_slices) {
  // A model is made by the first of its chains that starts and is used, and gone, when the last one ends. The chains of a model are
  // neighbors in the queue, so few models are in memory at a time.
  struct Running {
    std::mutex mutex;
    std::shared_ptr<Model> model;
    std::function<void(const ModelResult&)> use;
    int num_chains_left = 0;
  };
  std::vector<Running> running(num_builds);
  std::atomic<int> num_done{0};
  run_jobs(
      num_builds * num_chains, num_threads, noun,
      [&, num_chains](int job) -> std::unique_ptr<Job> {
        Running& r = running[job / num_chains];
        std::shared_ptr<Model> model;
        {
          const std::lock_guard<std::mutex> lock(r.mutex);
          if (!r.model) {
            Build build = plan(job / num_chains);
            if (build.spec.num_chains != num_chains) {
              throw std::logic_error("a build has another number of chains");
            }
            r.model = std::make_shared<Model>(build.spec, build.x, std::move(build.y), build.in_sample);
            r.use = std::move(build.use);
            r.num_chains_left = num_chains;
          }
          model = r.model;
        }
        return std::make_unique<ChainJob>(model, job % num_chains, [&r, &num_done] {
          std::shared_ptr<Model> finished;
          {
            const std::lock_guard<std::mutex> lock(r.mutex);
            if (--r.num_chains_left == 0) {
              finished = std::move(r.model);
            }
          }
          if (finished) {
            r.use(finished->finish());
            r.use = nullptr;
            num_done.fetch_add(1);
          }
        });
      },
      [&](const std::vector<int>&) {
        if (between_slices) {
          between_slices(num_done.load());
        }
      },
      num_chains);
}

namespace {

// The residuals of the regression of y on the predictors and an intercept, as R's lm computes them (aliased columns are dropped).
// Records with a missing predictor are left out or, if impute, get the column's mean. rows: the records used.
std::vector<double> least_squares_residuals(const Predictors& x, const std::vector<double>& y, bool impute, std::vector<int>& rows) {
  const int n = x.n(), p = x.p();
  // the predictors of the design (without those that have no values, if we impute) and its records
  std::vector<int> cols;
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
  // Householder QR of the design with an intercept, skipping the columns that are combinations of those before them
  const int q = static_cast<int>(cols.size()) + 1;
  Eigen::ArrayXXd a(m, q + 1);  // the last column is the response
  if (m == 0) {
    return {};
  }
  a.col(0).setOnes();
  for (int c = 1; c < q; c++) {
    const double* col = x.column(cols[c - 1]);
    for (int i = 0; i < m; i++) {
      a(i, c) = is_missing(col[rows[i]]) ? means[cols[c - 1]] : col[rows[i]];
    }
  }
  for (int i = 0; i < m; i++) {
    a(i, q) = y[rows[i]];
  }
  std::vector<Eigen::ArrayXd> reflections;
  const auto reflect = [&](const Eigen::ArrayXd& v, int from, int c) {
    double dot = 0;
    for (int i = 0; i < m - from; i++) {
      dot += v[i] * a(from + i, c);
    }
    a.col(c).tail(m - from) -= (2 * dot / kernels().sum_of_squares(v.data(), m - from)) * v;
  };
  for (int c = 0; c < q && static_cast<int>(reflections.size()) < m; c++) {
    const int rank = static_cast<int>(reflections.size());
    const double norm = std::sqrt(kernels().sum_of_squares(&a(rank, c), m - rank));
    if (norm == 0 || norm < 1e-7 * std::sqrt(kernels().sum_of_squares(&a(0, c), m))) {
      continue;
    }
    Eigen::ArrayXd v = a.col(c).tail(m - rank);
    v[0] += v[0] >= 0 ? norm : -norm;
    for (int c2 = c + 1; c2 <= q; c2++) {
      reflect(v, rank, c2);
    }
    reflections.push_back(v);
    check_for_interrupt();
  }
  // the response without its part in the space of the design, turned back
  const int rank = static_cast<int>(reflections.size());
  a.col(q).head(rank).setZero();
  for (int r = rank - 1; r >= 0; r--) {
    reflect(reflections[r], r, q);
  }
  return std::vector<double>(a.col(q).data(), a.col(q).data() + m);
}

}  // namespace

double ols_residual_variance(const Predictors& x, const std::vector<double>& y, bool impute) {
  const int n = x.n();
  const double lowest = *std::min_element(y.begin(), y.end());
  const double range = *std::max_element(y.begin(), y.end()) - lowest;
  std::vector<double> y_trans(n);
  for (int i = 0; i < n; i++) {
    y_trans[i] = (y[i] - lowest) / range - 0.5;
  }
  if (x.p() >= n) {
    return sample_variance(y_trans.data(), n);
  }
  std::vector<int> rows;
  const std::vector<double> residuals = least_squares_residuals(x, y_trans, impute, rows);
  return residuals.empty() ? NaN : kernels().sum_of_squares(residuals.data(), static_cast<int>(residuals.size())) /
                                       (static_cast<double>(residuals.size()) - 1);
}

std::vector<double> ols_residuals(const Predictors& x, const std::vector<double>& y, bool impute) {
  std::vector<int> rows;
  const std::vector<double> residuals = least_squares_residuals(x, y, impute, rows);
  std::vector<double> out(x.n(), NaN);
  for (std::size_t i = 0; i < rows.size(); i++) {
    out[rows[i]] = residuals[i];
  }
  return out;
}

}  // namespace bart
