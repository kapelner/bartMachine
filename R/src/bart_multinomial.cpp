#include "bart_core.h"
#include "bart_multinomial.h"

#include "bart_log_linear.h"

#include "bart_augment.h"
#include "bart_chain.h"
#include "bart_elementary.h"
#include "bart_gpu.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace multinomial_detail {

// The trapezoid rule on a uniform grid integrates the smooth, Gaussian-tailed integrands of independent_probabilities to
// about 1e-12 with this step (checked against adaptive quadrature in cpp_tests/test_multinomial.cpp)
const double GRID_STEP = 0.2;
const double GRID_BELOW = 9, GRID_ABOVE = 9;  // around the largest mean: beyond, the integrands are below 1e-18
const std::int64_t FIXED_NORMALS_SEED = 20230;

// Small dense matrices, column-major

// a^-1 of a positive definite matrix, through its Cholesky factor
std::vector<double> inverse_pd(const std::vector<double>& a, int d) {
  const std::vector<double> l = cholesky(a.data(), d);
  // l^-1, lower triangular
  std::vector<double> li(static_cast<std::size_t>(d) * d, 0.0);
  for (int j = 0; j < d; j++) {
    li[j + j * d] = 1 / l[j + j * d];
    for (int i = j + 1; i < d; i++) {
      double s = 0;
      for (int k = j; k < i; k++) {
        s += l[i + k * d] * li[k + j * d];
      }
      li[i + j * d] = -s / l[i + i * d];
    }
  }
  std::vector<double> out(static_cast<std::size_t>(d) * d, 0.0);  // l^-T l^-1
  for (int i = 0; i < d; i++) {
    for (int j = 0; j <= i; j++) {
      double s = 0;
      for (int k = i; k < d; k++) {
        s += li[k + i * d] * li[k + j * d];
      }
      out[i + j * d] = out[j + i * d] = s;
    }
  }
  return out;
}

// A draw from the inverse Wishart distribution with df degrees of freedom and scale matrix psi (its mean is psi / (df - d - 1)),
// by Bartlett's decomposition of the Wishart draw of its inverse
std::vector<double> inverse_wishart(Rng& rng, double df, const std::vector<double>& psi, int d) {
  const std::vector<double> l = cholesky(inverse_pd(psi, d).data(), d);  // psi^-1 = l l'
  std::vector<double> a(static_cast<std::size_t>(d) * d, 0.0);
  for (int j = 0; j < d; j++) {
    a[j + j * d] = std::sqrt(2 * rng.std_gamma((df - j) / 2));
    for (int i = j + 1; i < d; i++) {
      a[i + j * d] = rng.gaussian();
    }
  }
  std::vector<double> la(static_cast<std::size_t>(d) * d, 0.0);  // l a, lower triangular
  for (int j = 0; j < d; j++) {
    for (int i = j; i < d; i++) {
      double s = 0;
      for (int k = j; k <= i; k++) {
        s += l[i + k * d] * a[k + j * d];
      }
      la[i + j * d] = s;
    }
  }
  std::vector<double> w(static_cast<std::size_t>(d) * d, 0.0);  // (l a)(l a)', the Wishart draw
  for (int i = 0; i < d; i++) {
    for (int j = 0; j <= i; j++) {
      double s = 0;
      for (int k = 0; k <= j; k++) {
        s += la[i + k * d] * la[j + k * d];
      }
      w[i + j * d] = w[j + i * d] = s;
    }
  }
  return inverse_pd(w, d);
}

// N(mean, sd^2) truncated to values above lower (if upper is false) or below bound (if upper is true)
double truncated_normal(Rng& rng, double mean, double sd, double bound, bool upper) {
  const double sign = upper ? -1 : 1;
  const double a = sign * (bound - mean) / sd;  // the standardized draw, times sign, must be at least a
  double x = rng.lower_truncated_gaussian(a);
  if (std::isnan(x)) {  // the rejection sampler gave up: invert the cdf
    const double u = rng.uniform();
    const double p = normal_cdf(a);
    x = normal_quantile(p + u * (1 - p));
    if (!std::isfinite(x)) {
      x = a;
    }
  }
  return mean + sign * sd * x;
}

// The extension of each forest's chain: the latent responses and their variance are set from here (set_working_response,
// fix_sigsq) between iterations, so the chain must not draw latent responses of its own, which an extension replaces
class GivenLatentResponses : public ChainExtension {
 public:
  void start(Chain&) override {}
  void before_trees(Chain&) override {}
  void after_trees(Chain&) override {}
};

// One Gibbs chain of the model: the chains of the forests, the utilities and Sigma
class MultinomialChain {
 public:
  MultinomialChain(const MultinomialSpec& spec, std::shared_ptr<const Predictors> x, const std::vector<std::shared_ptr<const Response>>& responses,
                   const std::vector<int>& y, int c)
      : spec_(spec), y_(y), n_(x->n()), d_(spec.num_utilities()), num_iterations_(spec.model.num_iterations()), num_kept_(spec.model.num_kept(c)) {
    const std::int64_t seed = derive_seed(spec.model.seed, c);
    for (int k = 0; k < d_; k++) {
      chains_.push_back(std::make_unique<Chain>(x, responses[k], spec.model.settings, spec.model.num_iterations(), num_kept_, Rng(seed, k)));
      chains_.back()->set_extension(std::make_unique<GivenLatentResponses>());
    }
    rng_ = std::make_unique<Rng>(seed, d_);
    w_.assign(static_cast<std::size_t>(n_) * d_, 0.0);
    g_.assign(static_cast<std::size_t>(n_) * d_, 0.0);
    sigma_.assign(static_cast<std::size_t>(d_) * d_, 0.0);
    for (int k = 0; k < d_; k++) {
      sigma_[k + k * d_] = 1;
    }
    omega_ = sigma_;
    sigma22_.assign(static_cast<std::size_t>(spec.model.num_iterations()) + 1, 1.0);
    if (spec_.full_covariance) {
      const int q = d_ - 1;
      phi_df_ = std::isnan(spec_.phi_df) ? q + 3.0 : spec_.phi_df;
      phi_scale_ = std::isnan(spec_.phi_scale) ? (phi_df_ - q - 1) * (1 - spec_.gamma_variance) : spec_.phi_scale;
      if (q > 0 && !(phi_df_ > q - 1) ) {
        throw std::invalid_argument("the degrees of freedom of the prior of Phi must exceed K - 3");
      }
      if (!(spec_.gamma_variance > 0) || !(phi_scale_ > 0)) {
        throw std::invalid_argument("the prior of Sigma needs a positive gamma_variance and phi_scale");
      }
    }
  }

  // One forest (or the setup of all) per call; false once done
  bool advance() {
    if (iteration_ > num_iterations_) {
      return false;
    }
    if (iteration_ == 0) {
      for (int k = 0; k < d_; k++) {
        chains_[k]->iterate();
        fit_of(k);
      }
      end_of_iteration();
      return iteration_ <= num_iterations_;
    }
    update_utility(next_);
    chains_[next_]->set_working_response(z_);
    chains_[next_]->fix_sigsq(1 / omega_[next_ + next_ * d_]);
    chains_[next_]->iterate();
    fit_of(next_);
    if (++next_ < d_) {
      return true;
    }
    next_ = 0;
    if (spec_.full_covariance && d_ > 1) {
      sample_sigma();
    }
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
  const std::vector<double>& kept_sigmas() const { return kept_sigmas_; }
  const std::vector<double>& sigma22() const { return sigma22_; }

 private:
  void fit_of(int k) {
    chains_[k]->tree_fits(scratch_);
    std::copy(scratch_.begin(), scratch_.end(), g_.begin() + static_cast<std::ptrdiff_t>(k) * n_);
  }

  void end_of_iteration() {
    const ModelSpec& m = spec_.model;
    const Settings& s = m.settings;
    sigma22_[iteration_] = d_ > 1 ? sigma_[1 + d_] : 1;
    if (num_kept_so_far_ < num_kept_ && iteration_ >= s.num_burn_in && (iteration_ - s.num_burn_in) % s.thin == s.thin - 1) {
      if (spec_.full_covariance) {
        kept_sigmas_.insert(kept_sigmas_.end(), sigma_.begin(), sigma_.end());
      }
      num_kept_so_far_++;
    }
    iteration_++;
  }

  // Draws the utilities of class k given the others, and sets z_ to what its forest fits: the utility less the shift that the
  // other utilities give its conditional mean
  void update_utility(int k) {
    const double precision = omega_[k + k * d_];
    const double variance = 1 / precision, sd = std::sqrt(variance);
    z_.resize(n_);
    double* w = w_.data();
    const double* g = g_.data();
    const int reference = spec_.full_covariance ? d_ : -1;  // the code of the class whose utility is 0
    for (int i = 0; i < n_; i++) {
      double shift = 0;
      if (spec_.full_covariance) {
        for (int j = 0; j < d_; j++) {
          if (j != k) {
            shift += omega_[k + j * d_] * (w[i + static_cast<std::size_t>(j) * n_] - g[i + static_cast<std::size_t>(j) * n_]);
          }
        }
        shift *= -variance;
      }
      const double mean = g[i + static_cast<std::size_t>(k) * n_] + shift;
      const int c = y_[i];
      double value;
      if (c == k) {
        double highest = reference >= 0 ? 0 : -INF;
        for (int j = 0; j < d_; j++) {
          if (j != k) {
            highest = std::max(highest, w[i + static_cast<std::size_t>(j) * n_]);
          }
        }
        value = highest == -INF ? rng_->normal(mean, variance) : truncated_normal(*rng_, mean, sd, highest, false);
      } else {
        const double bound = c == reference ? 0 : w[i + static_cast<std::size_t>(c) * n_];
        value = truncated_normal(*rng_, mean, sd, bound, true);
      }
      w[i + static_cast<std::size_t>(k) * n_] = value;
      z_[i] = value - shift;
    }
  }

  // Sigma given the errors e = W - G, in the parameterization of McCulloch, Polson & Rossi (2000)
  void sample_sigma() {
    const int q = d_ - 1;
    const double* w = w_.data();
    const double* g = g_.data();
    std::vector<double> gamma(q), phi(static_cast<std::size_t>(q) * q);
    for (int a = 0; a < q; a++) {
      gamma[a] = sigma_[a + 1];
      for (int b = 0; b < q; b++) {
        phi[a + b * q] = sigma_[(a + 1) + (b + 1) * d_] - sigma_[a + 1] * sigma_[b + 1];
      }
    }
    // Phi given gamma: inverse Wishart with the residuals of the regression of e_2.. on e_1
    std::vector<double> scale(static_cast<std::size_t>(q) * q, 0.0), u(q);
    double e1e1 = 0;
    std::vector<double> e1e(q, 0.0);
    for (int i = 0; i < n_; i++) {
      const double e1 = w[i] - g[i];
      e1e1 += e1 * e1;
      for (int a = 0; a < q; a++) {
        const double ea = w[i + static_cast<std::size_t>(a + 1) * n_] - g[i + static_cast<std::size_t>(a + 1) * n_];
        e1e[a] += e1 * ea;
        u[a] = ea - gamma[a] * e1;
      }
      for (int a = 0; a < q; a++) {
        for (int b = 0; b <= a; b++) {
          scale[a + b * q] += u[a] * u[b];
        }
      }
    }
    for (int a = 0; a < q; a++) {
      scale[a + a * q] += phi_scale_;
      for (int b = 0; b < a; b++) {
        scale[b + a * q] = scale[a + b * q];
      }
    }
    phi = inverse_wishart(*rng_, phi_df_ + n_, scale, q);
    // gamma given Phi: normal, precision e1e1 Phi^-1 + I / gamma_variance, mean its inverse times Phi^-1 sum e1 e_-1
    const std::vector<double> phi_inv = inverse_pd(phi, q);
    std::vector<double> precision(static_cast<std::size_t>(q) * q), rhs(q, 0.0);
    for (int a = 0; a < q; a++) {
      for (int b = 0; b < q; b++) {
        precision[a + b * q] = e1e1 * phi_inv[a + b * q] + (a == b ? 1 / spec_.gamma_variance : 0);
        rhs[a] += phi_inv[a + b * q] * e1e[b];
      }
    }
    const std::vector<double> covariance = inverse_pd(precision, q);
    const std::vector<double> l = cholesky(covariance.data(), q);
    std::vector<double> z(q);
    for (int a = 0; a < q; a++) {
      z[a] = rng_->gaussian();
    }
    for (int a = 0; a < q; a++) {
      double mean = 0, noise = 0;
      for (int b = 0; b < q; b++) {
        mean += covariance[a + b * q] * rhs[b];
      }
      for (int b = 0; b <= a; b++) {
        noise += l[a + b * q] * z[b];
      }
      gamma[a] = mean + noise;
    }
    sigma_[0] = 1;
    for (int a = 0; a < q; a++) {
      sigma_[a + 1] = sigma_[(a + 1) * d_] = gamma[a];
      for (int b = 0; b < q; b++) {
        sigma_[(a + 1) + (b + 1) * d_] = phi[a + b * q] + gamma[a] * gamma[b];
      }
    }
    omega_ = inverse_pd(sigma_, d_);
  }

  const MultinomialSpec& spec_;
  const std::vector<int>& y_;
  const int n_, d_;
  int num_iterations_, num_kept_;  // the last iteration, and the samples to keep: end_at() lowers them
  std::vector<std::unique_ptr<Chain>> chains_;
  std::unique_ptr<Rng> rng_;
  std::vector<double> w_, g_;  // the utilities and their means, n x D
  std::vector<double> sigma_, omega_;
  double phi_df_ = 0, phi_scale_ = 0;
  std::vector<double> z_, scratch_;
  int iteration_ = 0, next_ = 0, num_kept_so_far_ = 0;
  std::vector<double> kept_sigmas_, sigma22_;
};

class MultinomialJob : public Job {
 public:
  MultinomialJob(const MultinomialSpec& spec, std::shared_ptr<const Predictors> x, const std::vector<std::shared_ptr<const Response>>& responses,
                 const std::vector<int>& y, int c, std::function<void(MultinomialChain&)> done)
      : chain_(std::make_unique<MultinomialChain>(spec, std::move(x), responses, y, c)), done_(std::move(done)) {}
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
  std::unique_ptr<MultinomialChain> chain_;
  std::function<void(MultinomialChain&)> done_;
  int iterations_ = 0;
};

void append_forest(ForestArrays& to, ForestArrays& from) {
  const int shift = static_cast<int>(to.split_attribute.size());
  for (std::size_t k = 1; k < from.tree_start.size(); k++) {
    to.tree_start.push_back(from.tree_start[k] + shift);
  }
  to.split_attribute.insert(to.split_attribute.end(), from.split_attribute.begin(), from.split_attribute.end());
  to.value.insert(to.value.end(), from.value.begin(), from.value.end());
  to.left_child.insert(to.left_child.end(), from.left_child.begin(), from.left_child.end());
  to.missing_right.insert(to.missing_right.end(), from.missing_right.begin(), from.missing_right.end());
  to.leaf_y_avg.insert(to.leaf_y_avg.end(), from.leaf_y_avg.begin(), from.leaf_y_avg.end());
  from = ForestArrays();
}

}  // namespace multinomial_detail

std::vector<double> cholesky(const double* a, int d) {
  std::vector<double> l(static_cast<std::size_t>(d) * d, 0.0);
  for (int j = 0; j < d; j++) {
    double s = a[j + j * d];
    for (int k = 0; k < j; k++) {
      s -= l[j + k * d] * l[j + k * d];
    }
    if (!(s > 0)) {
      throw std::runtime_error("a covariance matrix is not positive definite");
    }
    l[j + j * d] = std::sqrt(s);
    for (int i = j + 1; i < d; i++) {
      double t = a[i + j * d];
      for (int k = 0; k < j; k++) {
        t -= l[i + k * d] * l[j + k * d];
      }
      l[i + j * d] = t / l[j + j * d];
    }
  }
  return l;
}

MultinomialResult build_multinomial(const MultinomialSpec& spec_in, std::shared_ptr<const Predictors> x, const std::vector<int>& y,
                                    int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                                    const std::atomic<bool>* stop, ModelSpec* built) {
  using namespace multinomial_detail;
  MultinomialSpec spec = spec_in;
  if (!spec.model.settings.classification) {
    throw std::invalid_argument("a multinomial model needs the settings of classification");
  }
  if (spec.num_classes < 2 || (spec.full_covariance && spec.num_classes < 3)) {
    throw std::invalid_argument("a multinomial model needs at least 2 classes, and 3 with a full covariance");
  }
  if (static_cast<int>(y.size()) != x->n()) {
    throw std::invalid_argument("the response and the predictors have different numbers of records");
  }
  for (int c : y) {
    if (c < 0 || c >= spec.num_classes) {
      throw std::invalid_argument("the classes must be coded 0, ..., K - 1");
    }
  }
  if (!spec.model.has_seed) {
    spec.model.seed = fresh_seed();
    spec.model.has_seed = true;
  }
  const int d = spec.num_utilities();
  std::vector<std::shared_ptr<const Response>> responses;
  for (int k = 0; k < d; k++) {
    std::vector<double> is_k(y.size());
    for (std::size_t i = 0; i < y.size(); i++) {
      is_k[i] = y[i] == k ? 1 : 0;
    }
    responses.push_back(std::make_shared<const Response>(std::move(is_k), spec.model.settings));
  }
  struct ChainOut {
    std::vector<ForestArrays> forests;
    std::vector<double> sigmas, sigma22;
    std::vector<std::vector<int>> num_leaves;
    std::vector<std::vector<unsigned char>> mh_record;
  };
  std::vector<ChainOut> outs(spec.model.num_chains);
  const EarlyEnd end = run_chains(
      spec.model, num_threads,
      [&](int c) -> std::unique_ptr<Job> {
        return std::make_unique<MultinomialJob>(spec, x, responses, y, c, [&outs, c, d](MultinomialChain& chain) {
          ChainOut& o = outs[c];
          for (int k = 0; k < d; k++) {
            o.forests.push_back(std::move(chain.chain(k).kept()));
            o.num_leaves.push_back(chain.chain(k).num_leaves());
            o.mh_record.push_back(chain.chain(k).mh_record());
          }
          o.sigmas = chain.kept_sigmas();
          o.sigma22 = chain.sigma22();
        });
      },
      between_slices, stop, true);
  tell_built(built, spec_in.model, end);
  MultinomialResult out;
  out.forests.resize(d);
  const std::size_t rows = static_cast<std::size_t>(end.built.num_iterations()) + 1;
  for (int c : end.chains) {
    ChainOut& o = outs[c];
    keep_rows(o.sigma22, rows);
    for (int k = 0; k < d; k++) {
      keep_rows(o.num_leaves[k], rows);
      keep_rows(o.mh_record[k], rows, spec.model.settings.num_trees);
      append_forest(out.forests[k], o.forests[k]);
      out.num_leaves.insert(out.num_leaves.end(), o.num_leaves[k].begin(), o.num_leaves[k].end());
      out.mh_record.insert(out.mh_record.end(), o.mh_record[k].begin(), o.mh_record[k].end());
    }
    out.covariances.insert(out.covariances.end(), o.sigmas.begin(), o.sigmas.end());
    out.covariance_trace.insert(out.covariance_trace.end(), o.sigma22.begin(), o.sigma22.end());
  }
  return out;
}

void independent_probabilities(const double* g, int num_classes, double* p, std::vector<double>& scratch) {
  using namespace multinomial_detail;
  const int k_all = num_classes;
  const double highest = *std::max_element(g, g + k_all);
  const int t_all = static_cast<int>((GRID_BELOW + GRID_ABOVE) / GRID_STEP) + 1;
  // P(class k) = integral of phi(u - g_k) prod_{j != k} Phi(u - g_j) du on the grid u_t = highest - GRID_BELOW + t * GRID_STEP
  scratch.resize(static_cast<std::size_t>(3) * t_all * k_all + t_all);
  double* cdf = scratch.data();                                   // t_all x K
  double* prefix = cdf + static_cast<std::size_t>(t_all) * k_all;  // products of the cdfs of classes before k
  double* suffix = prefix + static_cast<std::size_t>(t_all) * k_all;
  for (int k = 0; k < k_all; k++) {
    for (int t = 0; t < t_all; t++) {
      cdf[t + static_cast<std::size_t>(k) * t_all] = highest - GRID_BELOW + t * GRID_STEP - g[k];
    }
  }
  kernels().normal_cdfs(cdf, cdf, t_all * k_all);
  // the products column by column, so that the grid points are done with vectors
  const auto column = [t_all](double* m, int k) { return m + static_cast<std::size_t>(k) * t_all; };
  std::fill_n(column(prefix, 0), t_all, 1.0);
  std::fill_n(column(suffix, k_all - 1), t_all, 1.0);
  const auto multiply = [t_all](const double* __restrict a, const double* __restrict b, double* __restrict to) {
    for (int t = 0; t < t_all; t++) {
      to[t] = a[t] * b[t];
    }
  };
  for (int k = 1; k < k_all; k++) {
    multiply(column(prefix, k - 1), column(cdf, k - 1), column(prefix, k));
  }
  for (int k = k_all - 1; k > 0; k--) {
    multiply(column(suffix, k), column(cdf, k), column(suffix, k - 1));
  }
  double total = 0;
  double* density = cdf + static_cast<std::size_t>(3) * t_all * k_all;
  for (int k = 0; k < k_all; k++) {
    const double* before = column(prefix, k);
    const double* after = column(suffix, k);
    // the grid points at which the class's own utility is within the range, one stretch as r ascends
    int from = 0, to = t_all;
    const auto r_at = [&](int t) { return highest - GRID_BELOW + t * GRID_STEP - g[k]; };
    while (from < to && r_at(from) < -GRID_BELOW) {
      from++;
    }
    while (to > from && r_at(to - 1) > GRID_ABOVE) {
      to--;
    }
    for (int t = from; t < to; t++) {
      const double r = r_at(t);
      density[t] = -0.5 * r * r;
    }
    kernels().exps(density + from, density + from, to - from);
    double s = 0;
    for (int t = from; t < to; t++) {
      s += density[t] * before[t] * after[t];
    }
    p[k] = s * GRID_STEP * ONE_OVER_SQRT_2PI;
    total += p[k];
  }
  for (int k = 0; k < k_all; k++) {
    p[k] /= total;
  }
}

void correlated_probabilities(const double* g, int num_utilities, const double* lz, int num_mc, double* p) {
  const int d = num_utilities;
  std::fill(p, p + d + 1, 0.0);
  for (int m = 0; m < num_mc; m++) {
    const double* e = lz + static_cast<std::size_t>(m) * d;
    int best = d;  // the reference class, utility 0
    double highest = 0;
    for (int k = 0; k < d; k++) {
      const double w = g[k] + e[k];
      if (w > highest) {
        highest = w;
        best = k;
      }
    }
    p[best] += 1;
  }
  for (int k = 0; k <= d; k++) {
    p[k] /= num_mc;
  }
}

std::vector<double> fixed_normals(int d, int num_mc, int sample) {
  // antithetic pairs: z and -z, which halves the error of the probability of classes whose region is nearly symmetric
  Rng rng(derive_seed(multinomial_detail::FIXED_NORMALS_SEED, sample));
  std::vector<double> z(static_cast<std::size_t>(d) * num_mc);
  for (int m = 0; m < num_mc; m++) {
    for (int k = 0; k < d; k++) {
      z[static_cast<std::size_t>(m) * d + k] = m % 2 == 1 ? -z[static_cast<std::size_t>(m - 1) * d + k] : rng.gaussian();
    }
  }
  return z;
}

namespace {

// L z_m of every sample, for the class probabilities by simulation: num_mc values of each utility
std::vector<double> correlated_normals(const double* covariances, int num_samples, int d, int num_mc) {
  if (num_mc < 2) {
    throw std::invalid_argument("the simulated class probabilities need at least 2 normal vectors");
  }
  std::vector<double> lz(static_cast<std::size_t>(num_samples) * num_mc * d, 0.0);
  for (int s = 0; s < num_samples; s++) {
    const std::vector<double> l = cholesky(covariances + static_cast<std::size_t>(s) * d * d, d);
    const std::vector<double> z = fixed_normals(d, num_mc, s);
    double* out = lz.data() + static_cast<std::size_t>(s) * num_mc * d;
    for (int m = 0; m < num_mc; m++) {
      for (int a = 0; a < d; a++) {
        double v = 0;
        for (int b = 0; b <= a; b++) {
          v += l[a + b * d] * z[static_cast<std::size_t>(m) * d + b];
        }
        out[static_cast<std::size_t>(a) * num_mc + m] = v;
      }
    }
  }
  return lz;
}

ProbitClasses classes_for_gpu(const std::vector<ForestView>& forests, int num_classes, const int* column_class, int num_mc, const std::vector<double>& normals) {
  using namespace multinomial_detail;
  return {forests, num_classes, column_class, GRID_BELOW, GRID_ABOVE, GRID_STEP, num_mc, normals};
}

}  // namespace

bool multinomial_partial_dependence_on_gpu(const std::vector<ForestView>& forests, const double* covariances, int num_classes, const double* x, int n, int column,
                                           const std::vector<double>& values, int num_mc, int num_cores, double* out, const int* column_class) {
  if (!gpu_may_help(n)) {
    return false;
  }
  const std::vector<double> lz = covariances == nullptr ? std::vector<double>() : correlated_normals(covariances, forests[0].num_samples, static_cast<int>(forests.size()), num_mc);
  return gpu_class_partial_dependence(classes_for_gpu(forests, num_classes, column_class, num_mc, lz), x, n, column, values, num_cores, out);
}

void multinomial_probabilities(const std::vector<ForestView>& forests, const double* covariances, int num_classes, const double* x, int n,
                               int num_mc, int num_cores, double* draws, double* mean, const int* column_class, bool logit) {
  std::vector<int> identity(num_classes);
  std::iota(identity.begin(), identity.end(), 0);
  const int* to = column_class != nullptr ? column_class : identity.data();
  const int d = static_cast<int>(forests.size());
  const bool full = covariances != nullptr;
  if (d != (full ? num_classes - 1 : num_classes) || d < 1) {
    throw std::invalid_argument("the number of forests does not fit the number of classes");
  }
  const int num_samples = forests[0].num_samples;
  for (const ForestView& f : forests) {
    if (f.num_samples != num_samples || f.p != forests[0].p) {
      throw std::invalid_argument("the forests of a multinomial model must have the same samples and predictors");
    }
  }
  if (n == 0 || num_samples == 0) {
    return;
  }
  const std::vector<double> lz = full ? correlated_normals(covariances, num_samples, d, num_mc) : std::vector<double>();
  // the GPU's kernels are those of the probit models
  if (!logit && gpu_may_help(n) && gpu_class_probabilities(classes_for_gpu(forests, num_classes, to, num_mc, lz), x, n, num_cores, draws, mean)) {
    return;
  }
  ResponseScale scale;  // the sum of the trees itself
  scale.classification = false;
  scale.y_min = -0.5;
  scale.y_max = 0.5;
  std::vector<std::unique_ptr<ForestEvaluator>> evaluators;
  for (const ForestView& f : forests) {
    evaluators.push_back(std::make_unique<ForestEvaluator>(f, scale, n));
  }
  const std::size_t nn = static_cast<std::size_t>(n), ss = static_cast<std::size_t>(num_samples);
  parallel_blocks((n - 1) / BLOCK + 1, num_cores, [&]() {
    return [&, buffers = std::vector<ForestEvaluator::Buffers>(d), g = std::vector<double>(), row = std::vector<double>(d),
            p = std::vector<double>(num_classes), counts = std::vector<int>(num_classes), sums = std::vector<double>(), scratch = std::vector<double>()](int b) mutable {
      const int first = b * BLOCK, rows = std::min(BLOCK, n - first);
      g.resize(static_cast<std::size_t>(rows) * ss * d);
      for (int k = 0; k < d; k++) {
        evaluators[k]->evaluate(x + first, nn, rows, buffers[k], g.data() + static_cast<std::size_t>(k) * rows * ss, rows, nullptr);
      }
      sums.assign(static_cast<std::size_t>(rows) * num_classes, 0.0);
      for (int s = 0; s < num_samples; s++) {
        for (int i = 0; i < rows; i++) {
          for (int k = 0; k < d; k++) {
            row[k] = g[static_cast<std::size_t>(k) * rows * ss + static_cast<std::size_t>(s) * rows + i];
          }
          if (full) {
            kernels().count_highest(row.data(), lz.data() + static_cast<std::size_t>(s) * num_mc * d, d, num_mc, counts.data());
            for (int k = 0; k <= d; k++) {
              p[k] = static_cast<double>(counts[k]) / num_mc;
            }
          } else if (logit) {
            softmax(row.data(), d, p.data());
          } else {
            independent_probabilities(row.data(), d, p.data(), scratch);
          }
          for (int k = 0; k < num_classes; k++) {
            sums[i + static_cast<std::size_t>(to[k]) * rows] += p[k];
            if (draws != nullptr) {
              draws[(first + i) + nn * (s + ss * to[k])] = p[k];
            }
          }
        }
      }
      if (mean != nullptr) {
        for (int k = 0; k < num_classes; k++) {
          for (int i = 0; i < rows; i++) {
            mean[(first + i) + nn * k] = sums[i + static_cast<std::size_t>(k) * rows] / num_samples;
          }
        }
      }
    };
  });
}

}  // namespace bart
