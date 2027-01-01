#include "bart_core.h"
#include "bart_log_linear.h"

#include "bart_augment.h"
#include "bart_chain.h"
#include "bart_data.h"
#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_rng.h"

#include <algorithm>
#include <map>

namespace bart {

namespace log_linear_detail {

// What the trees fit is set from here (set_working_response), so the chain must draw no latent responses of its own
class NoLatentResponses : public ChainExtension {
 public:
  void start(Chain&) override {}
  void before_trees(Chain&) override {}
  void after_trees(Chain&) override {}
};

// What the chains of a model share. The multinomial logistic model has a forest per class and the counts [y_i = k]; the count models one forest
struct LogLinearModel {
  ModelSpec spec;
  std::shared_ptr<const Predictors> x;
  std::shared_ptr<const Response> response;  // not used by the rate leaves
  std::vector<std::vector<double>> counts;   // of every forest
  bool logit = false;
  bool negative_binomial = false;
  std::vector<double> ln_expected;           // count models: log(mu_0 e_i)
  double dispersion_a = 5, dispersion_b = 3;
  std::vector<std::pair<double, double>> distinct;  // negative binomial: the distinct counts and how many records have each
};

class LogLinearChain {
 public:
  LogLinearChain(const LogLinearModel& m, int c) : m_(m), n_(m.x->n()), d_(static_cast<int>(m.counts.size())), num_iterations_(m.spec.num_iterations()), num_kept_(m.spec.num_kept(c)) {
    const std::int64_t seed = derive_seed(m.spec.seed, c);
    for (int k = 0; k < d_; k++) {
      chains_.push_back(std::make_unique<Chain>(m.x, m.response, m.spec.settings, m.spec.num_iterations(), num_kept_, Rng(seed, k)));
      chains_.back()->set_extension(std::make_unique<NoLatentResponses>());
      chains_.back()->set_counts(m.counts[k]);
    }
    rng_ = std::make_unique<Rng>(seed, d_);
    log_f_.assign(static_cast<std::size_t>(n_) * d_, 0.0);
    work_.resize(n_);
    logs_.resize(n_);
    if (m.negative_binomial) {
      dispersion_trace_.assign(static_cast<std::size_t>(m.spec.num_iterations()) + 1, dispersion_);
    }
  }

  // Some trees of one forest (or the set-up of all) per call; false once done
  bool advance() {
    if (iteration_ > num_iterations_) {
      return false;
    }
    if (iteration_ == 0) {
      for (std::unique_ptr<Chain>& chain : chains_) {
        chain->iterate();
      }
      if (!m_.logit && !m_.negative_binomial) {  // Poisson: v_i = mu_0 e_i for good
        for (int i = 0; i < n_; i++) {
          work_[i] = -m_.ln_expected[i];
        }
        chains_[0]->set_working_response(work_);
      }
      end_of_iteration();
      return iteration_ <= num_iterations_;
    }
    if (!latent_drawn_) {
      if (m_.logit) {
        draw_class_latents();
      } else if (m_.negative_binomial) {
        draw_count_latents();
      }
      latent_drawn_ = true;
    }
    Chain& chain = *chains_[next_];
    chain.advance();
    if (chain.iteration() < iteration_) {
      return true;
    }
    if (m_.logit || m_.negative_binomial) {
      chain.tree_fits(work_);
      std::copy(work_.begin(), work_.end(), log_f_.begin() + static_cast<std::ptrdiff_t>(next_) * n_);
    }
    if (++next_ < d_) {
      return true;
    }
    next_ = 0;
    latent_drawn_ = false;
    end_of_iteration();
    return iteration_ <= num_iterations_;
  }
  int iteration() const { return iteration_ - 1; }
  void end_at(int iteration, int num_kept) {  // as Chain::end_at
    for (std::unique_ptr<Chain>& chain : chains_) {
      chain->end_at(iteration, num_kept);
    }
    num_iterations_ = iteration;
    num_kept_ = std::min(num_kept_, num_kept);
  }
  Chain& chain(int k) { return *chains_[k]; }
  const std::vector<double>& kept_dispersion() const { return kept_dispersion_; }
  const std::vector<double>& dispersion_trace() const { return dispersion_trace_; }

 private:
  void end_of_iteration() {
    const Settings& s = m_.spec.settings;
    if (m_.negative_binomial) {
      dispersion_trace_[iteration_] = dispersion_;
      if (static_cast<int>(kept_dispersion_.size()) < num_kept_ && iteration_ >= s.num_burn_in &&
          (iteration_ - s.num_burn_in) % s.thin == s.thin - 1) {
        kept_dispersion_.push_back(dispersion_);
      }
    }
    iteration_++;
  }

  // phi_i ~ Exp(sum_k f_k(x_i)), the same for all forests, which are independent given it
  void draw_class_latents() {
    std::fill(work_.begin(), work_.end(), 0.0);
    for (int k = 0; k < d_; k++) {
      kernels().exps(log_f_.data() + static_cast<std::size_t>(k) * n_, logs_.data(), n_);
      for (int i = 0; i < n_; i++) {
        work_[i] += logs_[i];
      }
    }
    for (int i = 0; i < n_; i++) {
      work_[i] /= std::max(rng_->exponential(), 1e-300);
    }
    kernels().logs(work_.data(), work_.data(), n_);  // -log phi_i
    for (std::unique_ptr<Chain>& chain : chains_) {
      chain->set_working_response(work_);
    }
  }

  // kappa given the trees, with xi integrated out: a slice sampling step (Neal 2003) for log kappa in an interval of width 2 at a random place around it.
  // Then xi_i ~ Gamma(kappa + y_i, kappa + e_i mu_0 f(x_i)) and v_i = xi_i mu_0 e_i
  void draw_count_latents() {
    mean_.resize(n_);
    for (int i = 0; i < n_; i++) {
      mean_[i] = m_.ln_expected[i] + log_f_[i];
    }
    kernels().exps(mean_.data(), mean_.data(), n_);
    const double at = portable_log(dispersion_), height = ln_density(at) + portable_log(rng_->uniform());
    double low = at - 2 * rng_->uniform(), high = low + 2, now = at;
    while (high - low > 1e-12) {
      const double proposal = low + rng_->uniform() * (high - low);
      if (ln_density(proposal) > height) {
        now = proposal;
        break;
      }
      (proposal < at ? low : high) = proposal;
    }
    dispersion_ = portable_exp(now);
    const std::vector<double>& y = m_.counts[0];
    for (int i = 0; i < n_; i++) {
      logs_[i] = dispersion_ + mean_[i];
    }
    kernels().logs(logs_.data(), logs_.data(), n_);
    for (int i = 0; i < n_; i++) {
      work_[i] = logs_[i] - rng_->ln_gamma(dispersion_ + y[i]) - m_.ln_expected[i];
    }
    chains_[0]->set_working_response(work_);
  }

  // The log posterior density of log kappa given the trees, but for a constant
  double ln_density(double ln_kappa) {
    const double kappa = portable_exp(ln_kappa);
    double sum = m_.dispersion_a * ln_kappa - (m_.dispersion_a + m_.dispersion_b) * portable_log1p(kappa);
    const double ln_gamma_kappa = log_gamma(kappa);
    for (const std::pair<double, double>& v : m_.distinct) {
      sum += v.second * (log_gamma(kappa + v.first) - ln_gamma_kappa);
    }
    for (int i = 0; i < n_; i++) {
      logs_[i] = 1 + mean_[i] / kappa;
    }
    kernels().logs(logs_.data(), logs_.data(), n_);
    const std::vector<double>& y = m_.counts[0];
    // (kappa / (kappa + mean))^kappa (kappa + mean)^-y; the other factors do not depend on kappa
    for (int i = 0; i < n_; i++) {
      sum -= kappa * logs_[i] + y[i] * (logs_[i] + ln_kappa);
    }
    return sum;
  }

  const LogLinearModel& m_;
  const int n_, d_;
  int num_iterations_, num_kept_;  // the last iteration, and the samples to keep: end_at() lowers them
  std::vector<std::unique_ptr<Chain>> chains_;
  std::unique_ptr<Rng> rng_;
  std::vector<double> log_f_;  // the sums of the trees, n x D
  std::vector<double> work_, logs_, mean_;
  double dispersion_ = 1;
  int iteration_ = 0, next_ = 0;
  bool latent_drawn_ = false;
  std::vector<double> kept_dispersion_, dispersion_trace_;
};

class LogLinearJob : public Job {
 public:
  LogLinearJob(const LogLinearModel& m, int c, std::function<void(LogLinearChain&)> done)
      : chain_(std::make_unique<LogLinearChain>(m, c)), done_(std::move(done)) {}
  bool advance() override {
    if (chain_->advance()) {
      return true;
    }
    iterations_ = chain_->iteration();
    done_(*chain_);
    chain_.reset();
    return false;
  }
  int progress() const override { return chain_ ? chain_->iteration() : iterations_; }
  void end_at(int iteration, int num_kept) override { chain_->end_at(iteration, num_kept); }

 private:
  std::unique_ptr<LogLinearChain> chain_;
  std::function<void(LogLinearChain&)> done_;
  int iterations_ = 0;
};

// The settings of the forests, and the checks that both models share
void set_rate_leaves(LogLinearModel& m, double prior_sd) {
  Settings& s = m.spec.settings;
  if (!s.classification) {
    throw std::invalid_argument("a log-linear model needs the settings of classification");
  }
  if (s.sample_k || s.num_warm_start > 0 || s.dispersed_starts) {
    throw std::invalid_argument("log-linear models (logit, Poisson and negative binomial) do not support sample_k, num_warm_start or dispersed_starts");
  }
  const RateLeafPrior prior = rate_leaf_prior(prior_sd, s.num_trees);
  s.log_rate_leaves = true;
  s.variance_leaf_shape = prior.shape;
  s.variance_leaf_rate = prior.rate;
  if (!m.spec.has_seed) {
    m.spec.seed = fresh_seed();
    m.spec.has_seed = true;
  }
  m.response = std::make_shared<const Response>(std::vector<double>(m.x->n(), 0.0), s);
}

}  // namespace log_linear_detail

RateLeafPrior rate_leaf_prior(double sd, int num_trees) {
  const double variance = sd * sd / num_trees;
  if (!(sd > 0 && variance > 1e-12 && sd <= 100)) {  // above it exp(f) is soon no number any more
    throw std::invalid_argument("the prior standard deviation of a log-linear model must be positive and neither tiny nor huge (at most 100): k is too small or too large");
  }
  // trigamma falls from inf to 0, and lies between 1 / x and 1 / x + 1 / x^2
  double low = 1 / variance, high = 0.5 / variance + std::sqrt(0.25 / (variance * variance) + 1 / variance);
  for (int step = 0; step < 200 && high - low > 1e-15 * high; step++) {
    const double middle = 0.5 * (low + high);
    (trigamma(middle) > variance ? low : high) = middle;
  }
  const double shape = 0.5 * (low + high);
  return {shape, portable_exp(digamma(shape))};
}

double logit_prior_sd(double k) { return 2 / k * (3.5 / std::sqrt(2.0)); }

void softmax(const double* g, int num_classes, double* p) {
  const double highest = *std::max_element(g, g + num_classes);
  double total = 0;
  for (int k = 0; k < num_classes; k++) {
    p[k] = portable_exp(g[k] - highest);
    total += p[k];
  }
  for (int k = 0; k < num_classes; k++) {
    p[k] /= total;
  }
}

MultinomialResult build_logit(const ModelSpec& model, int num_classes, std::shared_ptr<const Predictors> x, const std::vector<int>& y, int num_threads,
                              const std::function<void(const std::vector<int>&)>& between_slices,
                              const std::atomic<bool>* stop, ModelSpec* built) {
  using namespace log_linear_detail;
  LogLinearModel m;
  m.spec = model;
  m.x = std::move(x);
  m.logit = true;
  if (num_classes < 2) {
    throw std::invalid_argument("a multinomial logistic model needs at least 2 classes");
  }
  if (static_cast<int>(y.size()) != m.x->n()) {
    throw std::invalid_argument("the response and the predictors have different numbers of records");
  }
  m.counts.assign(num_classes, std::vector<double>(y.size(), 0.0));
  for (std::size_t i = 0; i < y.size(); i++) {
    if (y[i] < 0 || y[i] >= num_classes) {
      throw std::invalid_argument("the classes must be coded 0, ..., K - 1");
    }
    m.counts[y[i]][i] = 1;
  }
  set_rate_leaves(m, logit_prior_sd(model.settings.k));
  struct ChainOut {
    std::vector<ForestArrays> forests;
    std::vector<std::vector<int>> num_leaves;
    std::vector<std::vector<unsigned char>> mh_record;
  };
  std::vector<ChainOut> outs(m.spec.num_chains);
  const EarlyEnd end = run_chains(
      m.spec, num_threads,
      [&](int c) -> std::unique_ptr<Job> {
        return std::make_unique<LogLinearJob>(m, c, [&outs, c, num_classes](LogLinearChain& chain) {
          for (int k = 0; k < num_classes; k++) {
            outs[c].forests.push_back(std::move(chain.chain(k).kept()));
            outs[c].num_leaves.push_back(chain.chain(k).num_leaves());
            outs[c].mh_record.push_back(chain.chain(k).mh_record());
          }
        });
      },
      between_slices, stop, true);
  tell_built(built, model, end);
  MultinomialResult out;
  out.forests.resize(num_classes);
  const std::size_t rows = static_cast<std::size_t>(end.built.num_iterations()) + 1;
  for (int c : end.chains) {
    ChainOut& o = outs[c];
    for (int k = 0; k < num_classes; k++) {
      keep_rows(o.num_leaves[k], rows);
      keep_rows(o.mh_record[k], rows, m.spec.settings.num_trees);
      multinomial_detail::append_forest(out.forests[k], o.forests[k]);
      out.num_leaves.insert(out.num_leaves.end(), o.num_leaves[k].begin(), o.num_leaves[k].end());
      out.mh_record.insert(out.mh_record.end(), o.mh_record[k].begin(), o.mh_record[k].end());
    }
  }
  return out;
}

double count_log_range(const std::vector<double>& y, const std::vector<double>& exposure) {
  double sum_y = 0, sum_e = 0;
  for (std::size_t i = 0; i < y.size(); i++) {
    sum_y += y[i];
    sum_e += exposure.empty() ? 1 : exposure[i];
  }
  const double rate = sum_y / sum_e, mean = sum_y / static_cast<double>(y.size());
  double range = 0.2;
  for (std::size_t i = 0; i < y.size(); i++) {
    const double expected = rate * (exposure.empty() ? 1 : exposure[i]), count = std::max(y[i], 0.5);
    if (y[i] > expected) {
      range = std::max(range, portable_log(y[i] / std::max(expected, mean)));
    } else {
      range = std::max(range, portable_log(expected / count));
    }
  }
  return range;
}

CountResult build_count(const CountSpec& spec, std::shared_ptr<const Predictors> x, const std::vector<double>& y, int num_threads,
                        const std::function<void(const std::vector<int>&)>& between_slices, const std::atomic<bool>* stop, ModelSpec* built) {
  using namespace log_linear_detail;
  LogLinearModel m;
  m.spec = spec.model;
  m.x = std::move(x);
  m.negative_binomial = spec.negative_binomial;
  m.dispersion_a = spec.dispersion_a;
  m.dispersion_b = spec.dispersion_b;
  const std::size_t n = static_cast<std::size_t>(m.x->n());
  if (y.size() != n || (!spec.exposure.empty() && spec.exposure.size() != n)) {
    throw std::invalid_argument("the response, the exposures and the predictors have different numbers of records");
  }
  if (!(spec.dispersion_a > 0 && spec.dispersion_b > 0) || std::isinf(spec.dispersion_a) || std::isinf(spec.dispersion_b)) {
    throw std::invalid_argument("the prior of the dispersion needs two positive numbers");
  }
  double sum_y = 0, sum_e = 0;
  std::map<double, double> distinct;
  for (std::size_t i = 0; i < n; i++) {
    if (!(y[i] >= 0) || std::isinf(y[i]) || y[i] != std::floor(y[i])) {
      throw std::invalid_argument("a count response must have whole numbers that are not negative");
    }
    const double e = spec.exposure.empty() ? 1 : spec.exposure[i];
    if (!(e > 0) || std::isinf(e)) {
      throw std::invalid_argument("the exposures must be positive and finite");
    }
    sum_y += y[i];
    sum_e += e;
    distinct[y[i]] += 1;
  }
  if (!(sum_y > 0)) {
    throw std::invalid_argument("all counts are 0, so there is nothing to model");
  }
  if (sum_y > MAX_TOTAL_COUNT) {
    throw std::invalid_argument("the counts add up to more than 1e11, too many for the likelihood to be computed accurately");
  }
  m.distinct.assign(distinct.begin(), distinct.end());
  CountResult out;
  out.ln_base_rate = portable_log(sum_y / sum_e);
  for (std::size_t i = 0; i < n; i++) {
    m.ln_expected.push_back(out.ln_base_rate + (spec.exposure.empty() ? 0 : portable_log(spec.exposure[i])));
  }
  out.prior_sd = std::isnan(spec.prior_sd) ? count_log_range(y, spec.exposure) / spec.model.settings.k : spec.prior_sd;
  m.counts = {y};
  set_rate_leaves(m, out.prior_sd);
  struct ChainOut {
    ForestArrays forest;
    std::vector<int> num_leaves;
    std::vector<unsigned char> mh_record;
    std::vector<double> split_prob_sums, concentrations, dispersion, dispersion_trace;
  };
  std::vector<ChainOut> outs(m.spec.num_chains);
  const EarlyEnd end = run_chains(
      m.spec, num_threads,
      [&](int c) -> std::unique_ptr<Job> {
        return std::make_unique<LogLinearJob>(m, c, [&outs, c](LogLinearChain& chain) {
          Chain& trees = chain.chain(0);
          outs[c] = {std::move(trees.kept()), trees.num_leaves(), trees.mh_record(), trees.split_prob_sums(), trees.concentrations(),
                     chain.kept_dispersion(), chain.dispersion_trace()};
        });
      },
      between_slices, stop);
  tell_built(built, spec.model, end);
  ModelResult& r = out.model;
  r.scale.classification = false;  // the sum of the trees itself
  r.scale.y_min = -0.5;
  r.scale.y_max = 0.5;
  const auto append = [](auto& to, const auto& from) { to.insert(to.end(), from.begin(), from.end()); };
  const std::size_t rows = static_cast<std::size_t>(end.built.num_iterations()) + 1;
  for (int c : end.chains) {
    ChainOut& o = outs[c];
    keep_rows(o.num_leaves, rows);
    keep_rows(o.mh_record, rows, m.spec.settings.num_trees);
    keep_rows(o.concentrations, rows);
    keep_rows(o.dispersion_trace, rows);
    multinomial_detail::append_forest(r.forest, o.forest);
    append(r.num_leaves, o.num_leaves);
    append(r.mh_record, o.mh_record);
    append(r.concentrations, o.concentrations);
    append(out.dispersion, o.dispersion);
    append(out.dispersion_trace, o.dispersion_trace);
    r.split_probs.resize(o.split_prob_sums.size(), 0.0);
    for (std::size_t j = 0; j < o.split_prob_sums.size(); j++) {
      r.split_probs[j] += o.split_prob_sums[j] / end.built.num_samples;
    }
  }
  return out;
}

double count_cdf(double q, double mean, double dispersion) {
  if (!(q >= 0)) {
    return 0;
  }
  if (!(mean > 0)) {
    return 1;
  }
  return std::isinf(dispersion) ? chisq_upper_tail(2 * mean, 2 * (q + 1)) : beta_cdf(dispersion / (dispersion + mean), dispersion, q + 1);
}

CountPredictive count_predictive(const double* mean, const double* dispersion, int num, double coverage) {
  const auto kappa = [dispersion](int s) { return dispersion == nullptr ? INF : dispersion[s]; };
  const auto cdf = [&](double q) {
    double sum = 0;
    for (int s = 0; s < num; s++) {
      sum += count_cdf(q, mean[s], kappa(s));
    }
    return sum / num;
  };
  double first = 0, second = 0, zero = 0;  // the moments of the mixture
  for (int s = 0; s < num; s++) {
    first += mean[s];
    second += mean[s] * mean[s] + mean[s] + mean[s] * mean[s] / kappa(s);
    zero += dispersion == nullptr ? portable_exp(-mean[s]) : portable_exp(-dispersion[s] * portable_log1p(mean[s] / dispersion[s]));
  }
  first /= num;
  const double sd = std::sqrt(std::max(0.0, second / num - first * first));
  const double at_zero = zero / num;
  // the smallest q with cdf(q) >= p: a bracket that starts near the normal approximation, then bisection
  const auto quantile = [&](double p) {
    if (at_zero >= p) {
      return 0.0;
    }
    double low = 0, step = std::max(1.0, std::floor(sd / 4));  // cdf(low) < p
    double high = std::max(1.0, std::floor(first + normal_quantile(p) * sd));
    if (cdf(high) >= p) {
      while (high - step > 0) {
        const double q = high - step;
        if (cdf(q) < p) {
          low = q;
          break;
        }
        high = q;
        step *= 2;
      }
    } else {
      do {
        low = high;
        high += step;
        step *= 2;
      } while (cdf(high) < p && high < 1e300);
    }
    while (high - low > 1) {
      const double middle = std::floor(low + (high - low) / 2);
      if (!(middle > low && middle < high)) {
        break;  // beyond 2^53
      }
      (cdf(middle) >= p ? high : low) = middle;
    }
    return high;
  };
  return {quantile((1 - coverage) / 2), quantile((1 + coverage) / 2), at_zero};
}

}  // namespace bart
