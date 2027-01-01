#include "bart_core.h"
#include "bart_model.h"

#include "bart_augment.h"
#include "bart_kernels.h"
#include "bart_least_squares.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"
#include "bart_watch.h"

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

EarlyEnd early_end(const ModelSpec& spec, const std::vector<int>& iterations) {
  EarlyEnd out;
  const int furthest = *std::max_element(iterations.begin(), iterations.end());
  const int burn_in = spec.settings.num_burn_in, thin = spec.settings.thin;
  // the furthest chain may be within iteration furthest + 1, which it completes
  const int past = furthest + 1 - burn_in;
  const int num_kept = past <= 0 ? 0 : std::min(spec.samples_per_chain(), (past - 1) / thin + 1);
  out.built = spec;
  out.built.num_samples = 0;
  out.ends.assign(spec.num_chains, 0);
  // Chain c draws from stream c of the seed, so only the last chains can be left out: without one in the middle, a model of as many chains would have others
  int num_used = 0;
  for (int c = 0; num_kept > 0 && c < spec.num_chains; c++) {
    if (iterations[c] >= 0 && 2LL * (iterations[c] + 1) >= furthest + 1) {
      num_used = c + 1;
    }
  }
  // The last chains may keep fewer samples (num_samples is not a multiple of the chains), as those of a model of so many samples do
  for (int c = 0; c < num_used; c++) {
    out.chains.push_back(c);
    out.ends[c] = burn_in + thin * num_kept;
    out.built.num_samples += std::min(num_kept, spec.num_kept(c));
  }
  out.built.num_chains = std::max(1, num_used);
  out.num_kept = num_kept;
  return out;
}

namespace {

// A model whose chains run on any threads
class Model {
 public:
  Model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample)
      : spec_(spec), x_(std::move(x)), in_sample_(in_sample), results_(spec.num_chains), running_(spec.num_chains) {
    if (!spec_.has_seed) {
      spec_.seed = fresh_seed();
    }
    y_ = std::make_shared<const Response>(std::move(y), spec_.settings);
    if (spec_.watch) {
      spec_.watch->start(spec_, y_);
    }
  }

  std::unique_ptr<Chain> make_chain(int c) const {
    auto chain = std::make_unique<Chain>(x_, y_, spec_.settings, spec_.num_iterations(), spec_.num_kept(c),
                                         Rng(spec_.seed, c));
    if (in_sample_) {
      chain->accumulate_in_sample();
    }
    if (spec_.watch) {
      chain->watch(spec_.watch->rows());
    }
    if (spec_.augmentation && spec_.augmentation->any()) {
      // the second forest has streams of its own, after those of the chains
      chain->set_extension(make_extension(spec_.augmentation, spec_.settings, x_, y_, spec_.num_iterations(), spec_.num_kept(c),
                                          Rng(spec_.seed, spec_.num_chains + c)));
    }
    return chain;
  }

  // The chain that runs as chain c, null once it is gone
  void set_running(int c, Chain* chain) { running_[c] = chain; }
  // Shows what the chains did since the last time, if anybody looks. Not while chains run
  void show() {
    for (int c = 0; spec_.watch && c < spec_.num_chains; c++) {
      if (running_[c] != nullptr) {
        spec_.watch->add(c, *running_[c]);
      }
    }
  }

  // Decides where the chains end now that the model is to be stopped. iterations: how many each has completed (-1: not started). Not while chains run
  void stop_at(const std::vector<int>& iterations) {
    stopping_ = true;
    end_ = early_end(spec_, iterations);
  }
  bool stopping() const { return stopping_; }
  bool left_out(int c) const { return stopping_ && end_.ends[c] == 0; }
  void end_if_stopping(int c, Chain& chain) const {
    if (stopping_ && chain.end() != end_.ends[c]) {
      chain.end_at(end_.ends[c], end_.num_kept);
    }
  }
  const ModelSpec& built() const { return stopping_ ? end_.built : spec_; }

  void store(int c, Chain& chain) {
    if (spec_.watch) {
      spec_.watch->add(c, chain);
    }
    ChainResult& r = results_[c];
    r.forest = std::move(chain.kept());
    r.sigsqs = chain.sigsqs();
    r.ks = chain.ks();
    r.split_prob_sums = chain.split_prob_sums();
    r.concentrations = chain.concentrations();
    r.num_leaves = chain.num_leaves();
    r.mh_record = chain.mh_record();
    r.in_sample_hi = chain.in_sample_sum_hi();
    r.in_sample_lo = chain.in_sample_sum_lo();
    if (chain.extension() != nullptr) {
      r.augmentation_draws = chain.extension()->kept_draws();
      if (ForestArrays* second = chain.extension()->second_forest()) {
        r.second_forest = std::move(*second);
      }
      if (const ErrorDraws* errors = chain.extension()->error_draws()) {
        r.error_draws = *errors;
      }
    }
  }

  // Pools the chains, in their order
  ModelResult finish() {
    if (spec_.watch) {
      spec_.watch->finish(built(), end_.chains);
    }
    if (stopping_) {
      if (end_.chains.empty()) {
        return {};
      }
      for (std::size_t c = 0; c < end_.chains.size(); c++) {
        if (static_cast<std::size_t>(end_.chains[c]) != c) {
          results_[c] = std::move(results_[end_.chains[c]]);
        }
      }
      spec_ = end_.built;
      stopping_ = false;
      for (int c = 0; c < spec_.num_chains; c++) {
        trim(c);
      }
    }
    ModelResult out;
    out.scale = y_->scale;
    std::size_t num_nodes = 0;
    for (const ChainResult& r : results_) {
      num_nodes += r.forest.split_attribute.size();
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
      append(f.leaf_y_avg, r.forest.leaf_y_avg);  // empty unless Settings::keep_leaf_y_avg
      r.forest = ForestArrays();
      for (double s : r.sigsqs) {
        out.sigsqs.push_back(y_->sigsq_to_response(s));
      }
      for (int j = 0; j < spec_.num_kept(c); j++) {
        out.kept_sigsqs.push_back(y_->sigsq_to_response(r.sigsqs[spec_.kept_iteration(j)]));
      }
      append(out.ks, r.ks);
      append(out.concentrations, r.concentrations);
      out.split_probs.resize(r.split_prob_sums.size(), 0.0);
      for (std::size_t j = 0; j < r.split_prob_sums.size(); j++) {
        out.split_probs[j] += r.split_prob_sums[j] / spec_.num_samples;
      }
      append(out.num_leaves, r.num_leaves);
      append(out.augmentation_draws, r.augmentation_draws);
      out.error_draws.append(r.error_draws);
      if (r.second_forest.tree_start.size() > 1) {
        ForestArrays& g = out.second_forest;
        const int second_shift = static_cast<int>(g.split_attribute.size());
        for (std::size_t k = 1; k < r.second_forest.tree_start.size(); k++) {
          g.tree_start.push_back(r.second_forest.tree_start[k] + second_shift);
        }
        append(g.split_attribute, r.second_forest.split_attribute);
        append(g.value, r.second_forest.value);
        append(g.left_child, r.second_forest.left_child);
        append(g.missing_right, r.second_forest.missing_right);
        append(g.leaf_y_avg, r.second_forest.leaf_y_avg);
        r.second_forest = ForestArrays();
      }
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
  // What a stopped chain has beyond the iterations of the model: room for those it did not do, and perhaps a sample of the second forest, which can be
  // ahead of the first
  void trim(int c) {
    ChainResult& r = results_[c];
    const std::size_t rows = static_cast<std::size_t>(spec_.num_iterations()) + 1, all = r.num_leaves.size();
    for (std::vector<double>* v : {&r.sigsqs, &r.ks, &r.concentrations}) {
      v->resize(std::min(v->size(), rows));
    }
    if (rows < all) {
      r.num_leaves.resize(rows);
      for (int m = 1; m < spec_.settings.num_trees; m++) {
        std::copy_n(r.mh_record.begin() + static_cast<std::ptrdiff_t>(m * all), rows, r.mh_record.begin() + static_cast<std::ptrdiff_t>(m * rows));
      }
      r.mh_record.resize(rows * spec_.settings.num_trees);
    }
    ForestArrays& g = r.second_forest;
    if (g.tree_start.size() > 1) {
      const Augmentation& a = *spec_.augmentation;
      const std::size_t trees = static_cast<std::size_t>(spec_.num_kept(c)) * (a.variance_trees > 0 ? a.variance_trees : a.effect_trees);
      if (g.tree_start.size() > trees + 1) {
        g.tree_start.resize(trees + 1);
        const std::size_t nodes = static_cast<std::size_t>(g.tree_start.back());
        g.split_attribute.resize(nodes);
        g.value.resize(nodes);
        g.left_child.resize(nodes);
        g.missing_right.resize(nodes);
        g.leaf_y_avg.resize(std::min(g.leaf_y_avg.size(), nodes));
      }
    }
  }

  struct ChainResult {
    ForestArrays forest;
    std::vector<double> sigsqs, ks, split_prob_sums, concentrations;
    std::vector<int> num_leaves;
    std::vector<unsigned char> mh_record;
    std::vector<double> in_sample_hi, in_sample_lo;
    std::vector<double> augmentation_draws;
    ForestArrays second_forest;
    ErrorDraws error_draws;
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
  std::vector<Chain*> running_;  // for show(): each is written by the thread of its chain
  // Once the model is to be stopped, see stop_at(): written between the slices of run_jobs() only, when no chain runs
  bool stopping_ = false;
  EarlyEnd end_;
};

class NothingToDo : public Job {
  bool advance() override { return false; }
};

// Runs one chain; then calls done
class ChainJob : public Job {
 public:
  ChainJob(std::shared_ptr<Model> model, int c, std::function<void()> done)
      : model_(std::move(model)), c_(c), done_(std::move(done)), chain_(model_->make_chain(c)) {
    model_->set_running(c_, chain_.get());
  }
  bool advance() override {
    if (model_->left_out(c_)) {
      iterations_ = chain_->iteration();
      end();
      return false;
    }
    model_->end_if_stopping(c_, *chain_);
    if (chain_->advance()) {
      return true;
    }
    iterations_ = chain_->iteration();
    model_->store(c_, *chain_);
    end();
    done_();
    return false;
  }
  int progress() const override { return chain_ ? chain_->iteration() : iterations_; }

 private:
  void end() {
    model_->set_running(c_, nullptr);
    chain_.reset();
  }
  std::shared_ptr<Model> model_;
  int c_;
  std::function<void()> done_;
  std::unique_ptr<Chain> chain_;
  int iterations_ = 0;  // of the chain, once it is done
};

}  // namespace

ModelResult build_model(const ModelSpec& spec, std::shared_ptr<const Predictors> x, std::vector<double> y, bool in_sample,
                        int num_threads, const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop,
                        ModelSpec* built) {
  const auto model = std::make_shared<Model>(spec, std::move(x), std::move(y), in_sample);
  run_jobs(spec.num_chains, num_threads, "Gibbs chain",
           [&](int c) -> std::unique_ptr<Job> {
             if (model->left_out(c)) {
               return std::make_unique<NothingToDo>();
             }
             return std::make_unique<ChainJob>(model, c, [] {});
           },
           [&](const std::vector<int>& progress) {
             model->show();
             if (stop != nullptr && stop->load() && !model->stopping()) {
               model->stop_at(progress);
             }
             if (between_slices) {
               between_slices(progress);
             }
           });
  if (built != nullptr) {
    *built = spec;
    built->num_chains = model->built().num_chains;
    built->num_samples = model->built().num_samples;
  }
  return model->finish();
}

std::vector<ModelResult> build_together(std::vector<Build> builds, int num_threads, const std::string& noun,
                                        const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, ModelSpec* built) {
  const ModelSpec spec = builds.at(0).spec;
  std::vector<std::shared_ptr<Model>> models;
  for (Build& b : builds) {
    if (b.spec.num_chains != spec.num_chains || b.spec.num_samples != spec.num_samples || b.spec.settings.num_burn_in != spec.settings.num_burn_in ||
        b.spec.settings.thin != spec.settings.thin) {
      throw std::logic_error("models that belong together have different numbers of samples");
    }
    models.push_back(std::make_shared<Model>(b.spec, b.x, std::move(b.y), b.in_sample));
  }
  builds.clear();
  run_jobs_in_step(static_cast<int>(models.size()) * spec.num_chains, num_threads, noun,
                   [&](int job) -> std::unique_ptr<Job> {
                     const std::shared_ptr<Model>& model = models[job / spec.num_chains];
                     if (model->left_out(job % spec.num_chains)) {
                       return std::make_unique<NothingToDo>();
                     }
                     return std::make_unique<ChainJob>(model, job % spec.num_chains, [] {});
                   },
                   [&](const std::vector<int>& progress) {
                     if (stop != nullptr && stop->load() && !models[0]->stopping()) {
                       // the same end for all: the chains are within an iteration of each other, or on their way to the furthest one
                       const std::vector<int> furthest(spec.num_chains, *std::max_element(progress.begin(), progress.end()));
                       for (const std::shared_ptr<Model>& model : models) {
                         model->stop_at(furthest);
                       }
                     }
                     if (between_slices) {
                       between_slices(progress);
                     }
                   },
                   spec.num_chains);
  if (built != nullptr) {
    *built = spec;
    built->num_chains = models[0]->built().num_chains;
    built->num_samples = models[0]->built().num_samples;
  }
  std::vector<ModelResult> out;
  for (std::shared_ptr<Model>& model : models) {
    out.push_back(model->finish());
    model.reset();
  }
  return out;
}

namespace {

// The response on the scale of the model
std::vector<double> transformed(const std::vector<double>& y, double lowest, double range) {
  std::vector<double> out(y.size());
  for (std::size_t i = 0; i < y.size(); i++) {
    out[i] = (y[i] - lowest) / range - 0.5;
  }
  return out;
}

// Whether the residuals of a regression on so many records tell the variance of the errors. They get smaller with every coefficient, down to 0 with as many
// as records, so unless they are divided by the degrees of freedom, those must be at least a fifth of the records.
bool regression_tells_variance(PriorVariance::From from, int num_records, int design_rank) {
  const int left = num_records - design_rank;
  return left > 0 && (from == PriorVariance::From::ols_df || 5LL * left >= num_records);
}

bool is_regression(PriorVariance::From from) { return from == PriorVariance::From::ols || from == PriorVariance::From::ols_df; }

}  // namespace

VarianceEstimator::VarianceEstimator(const PriorVariance& prior, const Columns& x, const std::vector<int>& without, int num_threads) : prior_(prior) {
  if (is_regression(prior.from) && x.p < x.n) {
    design_ = std::make_shared<const LeastSquares>(x, prior.impute, without, num_threads);
  }
}

double VarianceEstimator::estimate(const std::vector<double>& y) const {
  return estimate_by(y, [this](const std::vector<double>& y_trans, int& rank) {
    rank = design_->design_rank();
    return design_->residual_squares(y_trans);
  });
}

double VarianceEstimator::estimate_with(const Columns& x, const std::vector<int>& columns, const std::vector<double>& y) const {
  return estimate_by(y, [&](const std::vector<double>& y_trans, int& rank) { return design_->residual_squares_with(x, columns, y_trans, &rank); });
}

double VarianceEstimator::estimate_by(const std::vector<double>& y, const std::function<double(const std::vector<double>&, int&)>& residual_squares) const {
  const double lowest = *std::min_element(y.begin(), y.end());
  const double range = *std::max_element(y.begin(), y.end()) - lowest;
  if (prior_.from == PriorVariance::From::given) {
    return prior_.given / (range * range);
  }
  const std::vector<double> y_trans = transformed(y, lowest, range);
  if (!design_) {
    return sample_variance(y_trans.data(), static_cast<int>(y.size()));
  }
  const std::size_t num = design_->rows().size();
  if (num == 0 && range > 0) {
    throw std::invalid_argument("The data does not have enough full records to estimate a naive prediction error. Please rerun with "
                                "\"impute_for_lm\" set to true.");
  }
  int rank = 0;
  const double squares = residual_squares(y_trans, rank);
  if (!regression_tells_variance(prior_.from, static_cast<int>(num), rank)) {
    return sample_variance(y_trans.data(), static_cast<int>(y.size()));
  }
  // ols: the variance of the residuals, whose mean is 0
  return squares / (static_cast<double>(num) - (prior_.from == PriorVariance::From::ols_df ? rank : 1));
}

double PriorVariance::estimate(const Columns& x, const std::vector<double>& y, int num_threads) const {
  return VarianceEstimator(*this, x, {}, num_threads).estimate(y);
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
                const std::function<void(int)>& between_slices, const std::atomic<bool>* stop) {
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
            if (stop != nullptr && stop->load()) {
              return std::make_unique<NothingToDo>();
            }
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

double largest_residual(const Columns& x, const std::vector<double>& y, bool impute, PriorVariance::From s_sq_y) {
  std::vector<double> residuals;
  if (is_regression(s_sq_y) && x.p < x.n) {
    const LeastSquares design(x, impute);
    if (regression_tells_variance(s_sq_y, static_cast<int>(design.rows().size()), design.design_rank())) {
      residuals = design.residuals(y);
    }
  }
  if (residuals.empty()) {  // also if every record misses a predictor
    double mean = 0;
    for (double v : y) {
      mean += v;
    }
    mean /= static_cast<double>(y.size());
    for (double v : y) {
      residuals.push_back(v - mean);
    }
  }
  double largest = 0;
  for (double r : residuals) {
    largest = std::max(largest, std::fabs(r));
  }
  return largest / (*std::max_element(y.begin(), y.end()) - *std::min_element(y.begin(), y.end()));
}

std::vector<double> ols_residuals(const Columns& x, const std::vector<double>& y, bool impute) {
  const LeastSquares design(x, impute);
  const std::vector<double> residuals = design.residuals(y);
  std::vector<double> out(x.n, NaN);
  for (std::size_t i = 0; i < residuals.size(); i++) {
    out[design.rows()[i]] = residuals[i];
  }
  return out;
}

}  // namespace bart
