#include "bart_core.h"
#include "bart_augment.h"

#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_summaries.h"

#include <algorithm>
#include <stdexcept>

namespace bart {

namespace {

void fail(const std::string& what) { throw std::invalid_argument(what); }
bool positive(double v) { return v > 0 && !std::isinf(v); }

}  // namespace

bool Augmentation::any() const {
  return num_linear > 0 || num_groups > 0 || !upper.empty() || num_levels > 0 || variance_trees > 0 || !treatment.empty() || !weights.empty() ||
         !std::isnan(fixed_sigsq) || has_quantile() || errors.on;
}

void Augmentation::check(int n, const Settings& s) const {
  const std::size_t size = static_cast<std::size_t>(n);
  if (num_linear < 0 || linear_x.size() != static_cast<std::size_t>(num_linear) * size) {
    fail("the linear part needs a value of each of its columns for every record");
  }
  for (double v : linear_x) {
    if (!std::isfinite(v)) {
      fail("the linear part has missing or infinite values");
    }
  }
  if (!positive(linear_prior_var)) {
    fail("the prior variance of the linear part must be positive");
  }
  if (num_groups < 0 || (num_groups > 0 && group.size() != size) || (num_groups == 0 && !group.empty())) {
    fail("random intercepts need the group of every record");
  }
  for (int g : group) {
    if (g < 0 || g >= num_groups) {
      fail("a group is out of range");
    }
  }
  if (!(std::isnan(group_scale_sq) || positive(group_scale_sq))) {
    fail("the prior of the standard deviation of the random intercepts needs a positive scale");
  }
  if (!upper.empty() && (s.classification || upper.size() != size)) {
    fail("censoring needs a regression and an upper bound for every record");
  }
  if (num_levels > 0 && (!s.classification || num_levels < 3 || level.size() != size)) {
    fail("an ordinal response needs at least 3 levels and the level of every record");
  }
  if (num_levels == 0 && !level.empty()) {
    fail("levels without their number");
  }
  for (int l : level) {
    if (l < 0 || l >= num_levels) {
      fail("a level is out of range");
    }
  }
  if (ordinal_link != 0 && (ordinal_link != 1 || num_levels == 0 || num_linear > 0 || num_groups > 0 || has_second_forest() || !upper.empty() ||
                            !s.log_rate_leaves)) {
    fail("the cloglog link is for ordinal models without a linear part, groups or a second forest");
  }
  if (num_levels > 0 && ordinal_link == 0 && s.log_rate_leaves) {
    fail("rate leaves need the cloglog link");
  }
  if (!positive(cloglog_prior_sd)) {
    fail("the prior standard deviation of the cloglog model must be positive");
  }
  if (!positive(cut_prior_var)) {
    fail("the prior variance of the cutpoints must be positive");
  }
  if (variance_trees < 0 || (variance_trees > 0 && s.classification)) {
    fail("a variance forest needs a regression");
  }
  if (!variance_prior_sd_in_range(variance_prior_sd)) {
    fail("variance_prior_sd must be between 0.01 and 10");
  }
  if (!(std::isnan(variance_base) || positive(variance_base))) {
    fail("the prior of the variance forest needs a positive base");
  }
  if (!treatment.empty() && (s.classification || treatment.size() != size)) {
    fail("a treatment forest needs a regression and the treatment of every record");
  }
  for (double t : treatment) {
    if (!std::isfinite(t)) {
      fail("the treatment has missing or infinite values");
    }
  }
  if (variance_trees > 0 && !treatment.empty()) {
    fail("a model has at most one second forest");
  }
  if (effect_trees < 1 || !(effect_alpha > 0 && effect_alpha <= 1) || !(effect_beta >= 0) || !positive(effect_k)) {
    fail("the settings of the treatment forest are out of range");
  }
  if (!weights.empty()) {
    if (weights.size() != size || has_second_forest()) {
      fail("fixed weights need one per record and no second forest");
    }
    for (double w : weights) {
      if (!(w >= 0) || std::isinf(w)) {
        fail("the weights must be finite and not negative");
      }
    }
  }
  if (!(std::isnan(fixed_sigsq) || positive(fixed_sigsq)) || (!std::isnan(fixed_sigsq) && (s.classification || variance_trees > 0))) {
    fail("a fixed sigma^2 must be positive, for a regression without a variance forest");
  }
  if (has_quantile()) {
    if (!(quantile > 0 && quantile < 1)) {
      fail("the quantile must be between 0 and 1");
    }
    if (s.classification || !upper.empty() || has_second_forest() || !weights.empty() || !std::isnan(fixed_sigsq) || errors.on || s.num_warm_start > 0) {
      fail("a quantile needs a regression without censoring, a second forest, fixed weights, a fixed sigma^2, nonparametric errors or a warm start");
    }
  }
  if (s.num_warm_start > 0 && (has_second_forest() || !weights.empty())) {
    fail("a warm start cannot be combined with a second forest or weights");
  }
  if (errors.on) {
    errors.check();
    if (s.classification || num_groups > 0 || !upper.empty() || has_second_forest() || !weights.empty() || !std::isnan(fixed_sigsq) || s.num_warm_start > 0) {
      fail("nonparametric errors need a regression without random intercepts, censoring, a second forest, weights or a warm start");
    }
  }
}

double expm1_negative(double x) {
  if (x < 1e-5) {  // the series, as 1 - exp(-x) would lose the digits of a small x
    return -x * (1 - x / 2 * (1 - x / 3));
  }
  return portable_exp(-x) - 1;
}

double ln_cloglog_mass(double c_lower, double c_upper, double eta) {
  // P(exp(c_lower) < T <= exp(c_upper)) for T ~ Exp(exp(eta)) = exp(-A) - exp(-B), A = exp(c_lower + eta) < B = exp(c_upper + eta)
  const double a = std::isinf(c_lower) ? 0 : portable_exp(c_lower + eta);
  if (std::isinf(c_upper)) {
    return -a;
  }
  const double b = portable_exp(c_upper + eta);
  return -a + portable_log(-expm1_negative(b - a));
}

double ln_normal_mass(double a, double b) {
  if (a > 0) {  // both in the upper tail, where 1 - Phi loses its digits
    return portable_log(normal_cdf_unclamped(-a) - normal_cdf_unclamped(-b));
  }
  return portable_log(normal_cdf_unclamped(b) - normal_cdf_unclamped(a));
}

double truncated_standard_normal(Rng& rng, double a, double b) {
  if (std::isinf(b)) {
    const double x = rng.lower_truncated_gaussian(a);
    if (!std::isnan(x)) {
      return x;
    }
    // the rejection sampler gave up: invert the distribution function of -X, which is below -a
    return std::max(a, -normal_quantile_exact(rng.uniform() * normal_cdf_unclamped(-a)));
  }
  if (std::isinf(a)) {
    return -truncated_standard_normal(rng, -b, INF);
  }
  if (b <= 0) {
    return -truncated_standard_normal(rng, -b, -a);
  }
  if (a >= 0.5) {  // in the upper tail: proposals beyond a, of which those up to b are kept, if that is likely enough
    for (int iter = 0; iter < 20; iter++) {
      const double x = rng.lower_truncated_gaussian(a);
      if (std::isnan(x)) {
        break;
      }
      if (x <= b) {
        return x;
      }
    }
    const double p_a = normal_cdf_unclamped(-a), p_b = normal_cdf_unclamped(-b);
    return std::min(b, std::max(a, -normal_quantile_exact(p_b + rng.uniform() * (p_a - p_b))));
  }
  const double p_a = normal_cdf_unclamped(a), p_b = normal_cdf_unclamped(b);
  return std::min(b, std::max(a, normal_quantile_exact(p_a + rng.uniform() * (p_b - p_a))));
}

namespace {

class Additions : public ChainExtension {
 public:
  Additions(std::shared_ptr<const Augmentation> a, const Settings& s, std::shared_ptr<const Predictors> x, std::shared_ptr<const Response> y,
            int num_iterations, int num_kept, const Rng& second_rng)
      : a_(std::move(a)), y_(std::move(y)), n_(x->n()) {
    a_->check(n_, s);
    probit_ = s.classification && a_->num_levels == 0;
    ordinal_ = a_->num_levels > 0;
    cloglog_ = ordinal_ && a_->ordinal_link == 1;
    censored_ = !a_->upper.empty();
    hetero_ = a_->variance_trees > 0;
    bcf_ = !a_->treatment.empty();
    linear_ = a_->num_linear > 0 || a_->num_groups > 0;
    burn_in_ = s.num_burn_in;
    ystar_ = y_->y_trans;
    offset_.assign(n_, 0.0);
    fit_.assign(n_, 0.0);
    effect_.assign(n_, 0.0);
    work_.assign(n_, 0.0);
    precision_.assign(n_, 1.0);
    if (censored_) {
      lower_.resize(n_);
      upper_.resize(n_);
      const double range = y_->scale.y_max - y_->scale.y_min;
      for (int i = 0; i < n_; i++) {
        const double hi = a_->upper[i];
        if (std::isnan(hi) || hi < y_->y[i]) {
          fail("an upper bound of a censored response is missing or below its lower bound");
        }
        lower_[i] = y_->y_trans[i];
        upper_[i] = std::isinf(hi) ? INF : (hi - y_->scale.y_min) / range - 0.5;
        if (!(upper_[i] > lower_[i])) {  // observed exactly
          upper_[i] = lower_[i];
        }
      }
    }
    beta_.assign(a_->num_linear, 0.0);
    b_.assign(a_->num_groups, 0.0);
    group_scale_sq_ = std::isnan(a_->group_scale_sq) ? (s.classification ? 1.0 : y_->sample_var_y) : a_->group_scale_sq;
    tau2_ = group_scale_sq_;
    if (ordinal_) {
      const int k = a_->num_levels;
      ln_gaps_.assign(k, 0.0);
      step_sd_.assign(k, 0.5);
      tries_.assign(k, 0);
      accepted_.assign(k, 0);
      cuts_.resize(k + 1);
      set_cuts(ln_gaps_, cuts_);
    }
    if (a_->has_quantile()) {
      errors_ = std::make_unique<const QuantileErrors>(a_->quantile);
      scale_shape_ = s.nu / 2;
      scale_rate_ = 0.5 * s.chisq_quantile * errors_->scale_of_variance(y_->sample_var_y);
    }
    if (a_->errors.on) {
      ErrorPrior prior = a_->errors;
      prior.resolve(y_->y_trans, y_->sample_var_y);
      mixture_ = std::make_unique<ErrorMixture>(prior, n_);
    }
    if (hetero_ || bcf_) {
      Settings t = s;
      t.classification = false;
      t.sparse = false;
      t.sample_k = false;
      t.dispersed_starts = false;
      t.num_warm_start = 0;
      if (hetero_) {
        t.num_trees = a_->variance_trees;
        const double c = a_->variance_trees / (a_->variance_prior_sd * a_->variance_prior_sd);
        t.log_variance_leaves = true;
        t.variance_leaf_shape = c + 0.5;
        t.variance_leaf_rate = c;
        base_ = std::isnan(a_->variance_base) ? y_->sample_var_y : a_->variance_base;
        ln_base_ = portable_log(base_);
        s2_.assign(n_, base_);
      } else {
        t.num_trees = a_->effect_trees;
        t.alpha = a_->effect_alpha;
        t.beta = a_->effect_beta;
        t.k = a_->effect_k;
      }
      second_ = std::make_unique<Chain>(x, y_, t, num_iterations, num_kept, second_rng);
      if (bcf_) {
        std::vector<double> w(n_);
        for (int i = 0; i < n_; i++) {
          w[i] = a_->treatment[i] * a_->treatment[i];
        }
        second_->set_weights(w);
      }
    }
  }

  void start(Chain& chain) override {
    if (!std::isnan(a_->fixed_sigsq)) {
      chain.fix_sigsq(a_->fixed_sigsq);
    }
    if (!a_->weights.empty()) {
      chain.set_weights(a_->weights);
    }
    if (hetero_) {
      chain.fix_sigsq(1);
      std::vector<double> w(n_, 1 / base_);
      chain.set_weights(w);
      precision_.assign(n_, 1 / base_);
    }
    if (mixture_) {
      chain.fix_sigsq(1);
      mixture_->start(chain.rng());
      use_mixture(chain);
    }
    if (second_) {
      if (bcf_) {
        second_->fix_sigsq(chain.sigsq());
      }
      second_->iterate();
    }
    if (errors_) {
      chain.tree_fits(fit_);
      sample_latent_weights(chain);
    }
    update_working(chain);
    record(chain);
  }

  void before_trees(Chain& chain) override {
    if (!(probit_ || ordinal_ || censored_)) {
      return;
    }
    chain.tree_fits(fit_);
    Rng& rng = chain.rng();
    if (ordinal_) {
      sample_cutpoints(chain);
    }
    for (int i = 0; i < n_; i++) {
      const double mean = offset_[i] + fit_[i] + effect_[i];
      if (probit_) {
        ystar_[i] = mean + (chain.response().y[i] == 1 ? truncated_standard_normal(rng, -mean, INF) : truncated_standard_normal(rng, -INF, -mean));
      } else if (ordinal_ && cloglog_) {
        // T ~ Exp(exp(mean)) between exp(c_l) and exp(c_(l+1)), by inverting its distribution function; the working response is -log T
        const int l = a_->level[i];
        const double rate = portable_exp(mean), lo = l == 0 ? 0 : portable_exp(cuts_[l]);
        double extra;
        if (l + 1 == a_->num_levels) {
          extra = rng.exponential() / rate;
        } else {
          const double mass = -expm1_negative(rate * (portable_exp(cuts_[l + 1]) - lo));  // P(T - lo <= width)
          extra = -portable_log1p(-rng.uniform() * mass) / rate;
        }
        ystar_[i] = -portable_log(lo + extra);
      } else if (ordinal_) {
        const int l = a_->level[i];
        ystar_[i] = mean + truncated_standard_normal(rng, cuts_[l] - mean, cuts_[l + 1] - mean);
      } else if (upper_[i] > lower_[i] && (a_->weights.empty() || a_->weights[i] > 0)) {  // of weight 0: nothing depends on y*_i, which stays finite
        const double sd = std::sqrt(chain.sigsq() * (hetero_ ? s2_[i] : 1) / (a_->weights.empty() ? 1 : a_->weights[i]));
        ystar_[i] = mean + sd * truncated_standard_normal(rng, (lower_[i] - mean) / sd, (upper_[i] - mean) / sd);
      }
    }
    update_working(chain);
  }

  void after_trees(Chain& chain) override {
    if (second_ || linear_ || errors_ || mixture_) {
      chain.tree_fits(fit_);
    }
    if (mixture_) {
      for (int i = 0; i < n_; i++) {
        work_[i] = ystar_[i] - offset_[i] - fit_[i];
      }
      mixture_->update(chain.rng(), work_);
      use_mixture(chain);
    }
    if (bcf_) {
      for (int i = 0; i < n_; i++) {
        const double t = a_->treatment[i];
        work_[i] = t != 0 ? (ystar_[i] - offset_[i] - fit_[i]) / t : 0;
      }
      second_->set_working_response(work_);
      second_->fix_sigsq(chain.sigsq());
      second_->iterate();
      second_->tree_fits(second_fit_);
      for (int i = 0; i < n_; i++) {
        effect_[i] = a_->treatment[i] * second_fit_[i];
      }
    }
    if (hetero_) {
      for (int i = 0; i < n_; i++) {
        const double e = ystar_[i] - offset_[i] - fit_[i];
        work_[i] = std::max(e * e, 1e-300);
      }
      kernels().logs(work_.data(), work_.data(), n_);
      for (double& v : work_) {
        v -= ln_base_;
      }
      second_->set_working_response(work_);
      second_->iterate();
      second_->tree_fits(second_fit_);
      kernels().exps(second_fit_.data(), s2_.data(), n_);
      for (int i = 0; i < n_; i++) {
        s2_[i] = base_ * s2_[i];
        precision_[i] = 1 / s2_[i];
      }
      chain.set_weights(precision_);
    }
    if (linear_) {
      sample_linear_part(chain);
    }
    if (errors_) {  // after everything that is drawn given the old weights
      sample_latent_weights(chain);
    }
    update_working(chain);
    record(chain);
  }

  ForestArrays* second_forest() override { return second_ ? &second_->kept() : nullptr; }
  Chain* second_chain() override { return second_.get(); }
  const ErrorDraws* error_draws() const override { return mixture_ ? &kept_errors_ : nullptr; }

 private:
  // The trees and the linear part see y* less the mean of the record's cluster, which takes the place of the second forest's effect
  void use_mixture(Chain& chain) {
    for (int i = 0; i < n_; i++) {
      effect_[i] = mixture_->mean_of(i);
      precision_[i] = 1 / mixture_->variance_of(i);
    }
    chain.set_weights(precision_);
    chain.report_sigsq(mixture_->variance());
  }

  // the working response of the trees: y* less everything else
  void update_working(Chain& chain) {
    for (int i = 0; i < n_; i++) {
      work_[i] = ystar_[i] - offset_[i] - effect_[i];
    }
    chain.set_working_response(work_);
  }

  void record(const Chain& chain) {
    if (!chain.kept_now()) {
      return;
    }
    kept_.insert(kept_.end(), beta_.begin(), beta_.end());
    if (a_->num_groups > 0) {
      kept_.insert(kept_.end(), b_.begin(), b_.end());
      kept_.push_back(tau2_);
    }
    if (ordinal_) {
      kept_.insert(kept_.end(), cuts_.begin() + 1, cuts_.end() - 1);
    }
    if (mixture_) {
      mixture_->record(kept_errors_);
    }
  }

  // The precision of record i, 1 / its variance
  double precision(const Chain& chain, int i) const {
    return precision_[i] * (a_->weights.empty() ? 1 : a_->weights[i]) / chain.sigsq();
  }

  // Quantile BART: the scale of the asymmetric Laplace errors, then the latent v_i given it (bart_quantile.h). y* is then the response less theta v_i, and record i
  // has the variance psi^2 s v_i = sigma^2 / w_i, sigma^2 the variance of the errors
  void sample_latent_weights(Chain& chain) {
    Rng& rng = chain.rng();
    const std::vector<double>& y = y_->y_trans;
    double loss = 0;
    for (int i = 0; i < n_; i++) {
      work_[i] = y[i] - offset_[i] - fit_[i];
      loss += errors_->check_loss(work_[i]);
    }
    const double s = rng.inverse_gamma(scale_shape_ + n_, 1 / (scale_rate_ + loss)), sigsq = errors_->variance(s);
    for (int i = 0; i < n_; i++) {
      const double v = errors_->sample_latent(rng, work_[i], s);
      ystar_[i] = y[i] - errors_->theta() * v;
      precision_[i] = sigsq / (errors_->psi_sq() * s * v);
    }
    chain.set_sigsq(sigsq);
    chain.set_weights(precision_);
  }

  // beta given everything else (conjugate normal), then the random intercepts, then their variance tau^2 (conjugate given one auxiliary variable), then both together
  void sample_linear_part(Chain& chain) {
    Rng& rng = chain.rng();
    const int q = a_->num_linear;
    const double* x = a_->linear_x.data();
    if (q > 0) {
      // the precision matrix Q = I / V + X' P X and X' P v, v the residuals without the linear part
      std::vector<double> m(static_cast<std::size_t>(q) * q, 0.0), rhs(q, 0.0);
      // Some records at a time, so that the columns stay in the cache. Every sum still adds its records in their order; 4 of them run side by side
      const int AT_ONCE = 256;
      double p[AT_ONCE], v[AT_ONCE], pxj[AT_ONCE];
      for (int from = 0; from < n_; from += AT_ONCE) {
        const int num = std::min(AT_ONCE, n_ - from);
        for (int i = 0; i < num; i++) {
          const int r = from + i;
          p[i] = precision(chain, r);
          v[i] = ystar_[r] - fit_[r] - effect_[r] - (a_->num_groups > 0 ? b_[a_->group[r]] : 0);
        }
        for (int j = 0; j < q; j++) {
          const double* xj = x + static_cast<std::size_t>(j) * n_ + from;
          double sum = rhs[j];
          for (int i = 0; i < num; i++) {
            pxj[i] = p[i] * xj[i];
            sum += pxj[i] * v[i];
          }
          rhs[j] = sum;
          double* row = m.data() + static_cast<std::size_t>(j) * q;
          int k = 0;
          for (; k + 4 <= j + 1; k += 4) {
            const double *x0 = x + static_cast<std::size_t>(k) * n_ + from, *x1 = x0 + n_, *x2 = x1 + n_, *x3 = x2 + n_;
            double s0 = row[k], s1 = row[k + 1], s2 = row[k + 2], s3 = row[k + 3];
            for (int i = 0; i < num; i++) {
              s0 += pxj[i] * x0[i];
              s1 += pxj[i] * x1[i];
              s2 += pxj[i] * x2[i];
              s3 += pxj[i] * x3[i];
            }
            row[k] = s0, row[k + 1] = s1, row[k + 2] = s2, row[k + 3] = s3;
          }
          for (; k <= j; k++) {
            const double* xk = x + static_cast<std::size_t>(k) * n_ + from;
            double s = row[k];
            for (int i = 0; i < num; i++) {
              s += pxj[i] * xk[i];
            }
            row[k] = s;
          }
        }
      }
      for (int j = 0; j < q; j++) {
        m[static_cast<std::size_t>(j) * q + j] += 1 / a_->linear_prior_var;
      }
      // Cholesky factor L (lower triangle of m, row-major)
      for (int j = 0; j < q; j++) {
        for (int k = 0; k <= j; k++) {
          double sum = m[static_cast<std::size_t>(j) * q + k];
          for (int l = 0; l < k; l++) {
            sum -= m[static_cast<std::size_t>(j) * q + l] * m[static_cast<std::size_t>(k) * q + l];
          }
          if (j == k) {
            if (!(sum > 0)) {
              throw std::runtime_error("the posterior precision of the linear part is not positive definite");
            }
            m[static_cast<std::size_t>(j) * q + j] = std::sqrt(sum);
          } else {
            m[static_cast<std::size_t>(j) * q + k] = sum / m[static_cast<std::size_t>(k) * q + k];
          }
        }
      }
      const auto l = [&](int j, int k) { return m[static_cast<std::size_t>(j) * q + k]; };
      // the mean Q^-1 rhs and a draw of N(0, Q^-1) = L'^-1 z, by L w = rhs, then L' (mean + noise) = w + z
      std::vector<double> w(q);
      for (int j = 0; j < q; j++) {
        double sum = rhs[j];
        for (int k = 0; k < j; k++) {
          sum -= l(j, k) * w[k];
        }
        w[j] = sum / l(j, j);
      }
      for (int j = 0; j < q; j++) {
        w[j] += rng.gaussian();
      }
      for (int j = q - 1; j >= 0; j--) {
        double sum = w[j];
        for (int k = j + 1; k < q; k++) {
          sum -= l(k, j) * beta_[k];
        }
        beta_[j] = sum / l(j, j);
      }
    }
    std::vector<double> linear(n_, 0.0);
    for (int j = 0; j < q; j++) {
      for (int i = 0; i < n_; i++) {
        linear[i] += x[static_cast<std::size_t>(j) * n_ + i] * beta_[j];
      }
    }
    if (a_->num_groups > 0) {
      const int g_count = a_->num_groups;
      std::vector<double> precisions(g_count, 0.0), sums(g_count, 0.0);
      for (int i = 0; i < n_; i++) {
        const double p = precision(chain, i);
        const int g = a_->group[i];
        precisions[g] += p;
        sums[g] += p * (ystar_[i] - fit_[i] - effect_[i] - linear[i]);
      }
      double squares = 0;
      for (int g = 0; g < g_count; g++) {
        const double variance = 1 / (precisions[g] + 1 / tau2_);
        b_[g] = rng.normal(sums[g] * variance, variance);
        squares += b_[g] * b_[g];
      }
      // tau ~ half-Cauchy(0, A) is tau^2 | aux ~ InvGamma(1/2, 1 / aux) with aux ~ InvGamma(1/2, 1 / A^2) (Wand et al. 2011). aux given tau^2 does not depend on
      // the intercepts, so the old tau^2 is all the state that this needs
      const double aux = rng.inverse_gamma(1, 1 / (1 / group_scale_sq_ + 1 / tau2_));
      tau2_ = rng.inverse_gamma(0.5 + 0.5 * g_count, 1 / (1 / aux + 0.5 * squares));
      if (a_->group_rescaling) {
        rescale_intercepts(rng, precisions, sums);
      }
    }
    for (int i = 0; i < n_; i++) {
      offset_[i] = linear[i] + (a_->num_groups > 0 ? b_[a_->group[i]] : 0);
    }
  }

  // Interweaving (Yu and Meng 2011): tau again, now given eta_g = b_g / tau instead of the b_g, so that tau and the intercepts are multiplied by one factor. A small tau
  // moves little given the b_g but freely given the eta_g, a large one the other way round. The half-Cauchy tau is |xi| with xi ~ N(0, A^2 w), w ~ InvGamma(1/2, 1/2), and
  // y* less everything else is xi eta_g plus normal noise, so xi given the eta_g and w is normal; its sign goes to the intercepts. In terms of the factor r = xi / tau:
  // precision sum_g P_g b_g^2 + tau^2 / (A^2 w), mean sum_g S_g b_g over it, with P_g the precisions of group g's records and S_g their residuals times these (as above)
  void rescale_intercepts(Rng& rng, const std::vector<double>& precisions, const std::vector<double>& sums) {
    const double relative = tau2_ / group_scale_sq_, w = rng.inverse_gamma(1, 1 / (0.5 + 0.5 * relative));
    double q = relative / w, s = 0;
    for (std::size_t g = 0; g < b_.size(); g++) {
      q += precisions[g] * b_[g] * b_[g];
      s += sums[g] * b_[g];
    }
    const double r = rng.normal(s / q, 1 / q);
    for (double& b : b_) {
      b *= r;
    }
    tau2_ *= r * r;
  }

  // c_1 = 0 and c_k = c_(k-1) + exp(ln_gaps[k])
  void set_cuts(const std::vector<double>& ln_gaps, std::vector<double>& cuts) const {
    const int k = a_->num_levels;
    cuts[0] = -INF;
    cuts[1] = 0;
    for (int j = 2; j < k; j++) {
      cuts[j] = cuts[j - 1] + portable_exp(ln_gaps[j]);
    }
    cuts[k] = INF;
  }

  // The log likelihood of every record, those of levels below `from` as terms has them already
  double ln_likelihood(const std::vector<double>& cuts, int from, std::vector<double>& terms) {
    if (cloglog_) {
      for (int i = 0; i < n_; i++) {
        const int l = a_->level[i];
        if (l >= from) {
          terms[i] = ln_cloglog_mass(cuts[l], cuts[l + 1], offset_[i] + fit_[i]);
        }
      }
    } else {
      ln_normal_masses(cuts, from, terms);
    }
    double sum = 0;
    for (int i = 0; i < n_; i++) {
      sum += terms[i];
    }
    return sum;
  }

  // ln_normal_mass (the same operations) for AT_ONCE records at a time
  void ln_normal_masses(const std::vector<double>& cuts, int from, std::vector<double>& terms) {
    const int AT_ONCE = 256;
    double ends[2 * AT_ONCE], mass[AT_ONCE];
    int record[AT_ONCE];
    for (int first = 0, num; first < n_;) {
      for (num = 0; first < n_ && num < AT_ONCE; first++) {
        record[num] = first;
        num += a_->level[first] >= from ? 1 : 0;
      }
      // log(Phi(upper) - Phi(lower)), of the mirrored interval where both ends are above 0. An infinite end is replaced by 0 here
      for (int m = 0; m < num; m++) {
        const int i = record[m], l = a_->level[i];
        const double mean = offset_[i] + fit_[i], a = cuts[l] - mean, b = cuts[l + 1] - mean;
        const double lower = a > 0 ? -b : a, upper = a > 0 ? -a : b;
        ends[m] = lower == -INF ? 0 : lower;
        ends[AT_ONCE + m] = upper == INF ? 0 : upper;
        mass[m] = (lower == -INF ? 1 : 0) + (upper == INF ? 2 : 0);
      }
      kernels().normal_cdfs_unclamped(ends, ends, num);
      kernels().normal_cdfs_unclamped(ends + AT_ONCE, ends + AT_ONCE, num);
      for (int m = 0; m < num; m++) {
        mass[m] = (mass[m] >= 2 ? 1 : ends[AT_ONCE + m]) - (mass[m] == 1 ? 0 : ends[m]);
      }
      kernels().logs(mass, mass, num);
      for (int m = 0; m < num; m++) {
        terms[record[m]] = mass[m];
      }
    }
  }

  // The cutpoints given the trees, with the latent variables integrated out (Cowles 1996): a random-walk Metropolis step for every gap, whose
  // proposal's standard deviation is tuned during the burn-in only
  void sample_cutpoints(Chain& chain) {
    Rng& rng = chain.rng();
    const int k = a_->num_levels;
    std::vector<double> proposal_gaps = ln_gaps_, proposal_cuts(cuts_.size());
    terms_.resize(n_);
    double current = ln_likelihood(cuts_, 0, terms_);
    const bool tuning = chain.iteration() < burn_in_;
    for (int j = 2; j < k; j++) {
      proposal_gaps[j] = ln_gaps_[j] + step_sd_[j] * rng.gaussian();
      set_cuts(proposal_gaps, proposal_cuts);
      // the cutpoints below c_j stay, so the levels below j - 1 do too
      proposal_terms_ = terms_;
      const double proposed = ln_likelihood(proposal_cuts, j - 1, proposal_terms_);
      const double ln_r = proposed - current - (proposal_gaps[j] * proposal_gaps[j] - ln_gaps_[j] * ln_gaps_[j]) / (2 * a_->cut_prior_var);
      if (portable_log(rng.uniform()) < ln_r) {
        ln_gaps_[j] = proposal_gaps[j];
        cuts_ = proposal_cuts;
        current = proposed;
        terms_.swap(proposal_terms_);
        accepted_[j]++;
      } else {
        proposal_gaps[j] = ln_gaps_[j];
      }
      if (tuning && ++tries_[j] == 50) {
        step_sd_[j] *= accepted_[j] > 22 ? 1.25 : 0.8;  // toward an acceptance rate of 0.44
        tries_[j] = accepted_[j] = 0;
      }
    }
  }

  std::shared_ptr<const Augmentation> a_;
  std::shared_ptr<const Response> y_;
  const int n_;
  bool probit_, ordinal_, cloglog_, censored_, hetero_, bcf_, linear_;
  int burn_in_;
  std::vector<double> ystar_, offset_, fit_, effect_, work_, precision_, second_fit_, s2_;
  std::vector<double> lower_, upper_;
  std::vector<double> beta_, b_;
  double group_scale_sq_, tau2_;
  std::vector<double> ln_gaps_, step_sd_, cuts_;
  std::vector<double> terms_, proposal_terms_;  // of ln_likelihood
  std::vector<int> tries_, accepted_;
  double base_ = 1, ln_base_ = 0;
  std::unique_ptr<const QuantileErrors> errors_;  // null: not a quantile model
  double scale_shape_ = 0, scale_rate_ = 0;       // the prior of the scale of its errors
  std::unique_ptr<Chain> second_;
  std::unique_ptr<ErrorMixture> mixture_;
  ErrorDraws kept_errors_;
};

}  // namespace

std::unique_ptr<ChainExtension> make_extension(std::shared_ptr<const Augmentation> a, const Settings& s, std::shared_ptr<const Predictors> x,
                                               std::shared_ptr<const Response> y, int num_iterations, int num_kept, const Rng& second_rng) {
  return std::make_unique<Additions>(std::move(a), s, std::move(x), std::move(y), num_iterations, num_kept, second_rng);
}

// ---------------------------------------------------------------------------------------------------------------------
// Building and using models with additions

AugmentedPlan plan_augmented_model(const ModelSpec& spec_in, Augmentation a, int n, std::vector<double> y) {
  if (static_cast<int>(y.size()) != n) {
    throw std::invalid_argument("the response and the predictors have different numbers of records");
  }
  ModelSpec spec = spec_in;
  AugmentedFit fit;
  fit.num_linear = a.num_linear;
  if (a.num_linear > 0) {
    if (a.linear_x.size() != static_cast<std::size_t>(a.num_linear) * n) {
      throw std::invalid_argument("the linear part needs a value of each of its columns for every record");
    }
    for (int j = 0; j < a.num_linear; j++) {  // standardized, so that the prior of beta does not depend on the units
      double* column = a.linear_x.data() + static_cast<std::size_t>(j) * n;
      double mean = 0;
      for (int i = 0; i < n; i++) {
        mean += column[i];
      }
      mean /= n;
      const double sd = std::sqrt(sample_variance(column, n));
      if (!(sd > 0) || !std::isfinite(sd)) {
        throw std::invalid_argument("a linear covariate is constant or not finite");
      }
      for (int i = 0; i < n; i++) {
        column[i] = (column[i] - mean) / sd;
      }
      fit.linear_center.push_back(mean);
      fit.linear_scale.push_back(sd);
    }
  }
  if (a.num_levels > 0) {  // the engine's 0 / 1 probit response, which the ordinal step ignores
    if (a.level.size() != y.size()) {
      throw std::invalid_argument("an ordinal response needs the level of every record");
    }
    for (int i = 0; i < n; i++) {
      y[i] = a.level[i] > 0 ? 1 : 0;
    }
    spec.settings.classification = true;
    if (a.ordinal_link == 1) {  // gamma leaves on the rates, with the prior of the variance forest's leaves
      const double c = spec.settings.num_trees / (a.cloglog_prior_sd * a.cloglog_prior_sd);
      spec.settings.log_rate_leaves = true;
      spec.settings.variance_leaf_shape = c + 0.5;
      spec.settings.variance_leaf_rate = c;
      spec.settings.sample_k = false;
      spec.settings.dispersed_starts = false;
    }
  }
  if (a.variance_trees > 0 && std::isnan(a.variance_base)) {
    a.variance_base = Response(y, spec.settings).sample_var_y;  // the prior estimate of sigma^2, as the chains compute it
  }
  spec.settings.centered_quantile = a.quantile;
  a.check(n, spec.settings);
  fit.num_samples = spec.num_samples;
  fit.num_groups = a.num_groups;
  fit.num_levels = a.num_levels;
  fit.ordinal_link = a.ordinal_link;
  fit.heteroskedastic = a.variance_trees > 0;
  fit.variance_base = a.variance_base;
  fit.has_effect_forest = !a.treatment.empty();
  fit.quantile = a.quantile;
  spec.augmentation = std::make_shared<const Augmentation>(std::move(a));
  return {std::move(spec), std::move(y), std::move(fit)};
}

AugmentedFit AugmentedPlan::fit_of(const ModelResult& result) const {
  AugmentedFit out = fit;
  out.scale = result.scale;
  out.draws = result.augmentation_draws;
  out.kept_sigsqs = result.kept_sigsqs;
  out.errors = result.error_draws;
  return out;
}

NoiseRange noise_range(std::vector<double> sd_mean) {
  NoiseRange out;
  out.num_rows = static_cast<int>(sd_mean.size());
  if (out.num_rows > 0) {
    std::sort(sd_mean.begin(), sd_mean.end());
    const std::size_t half = sd_mean.size() / 2;
    out.min = sd_mean.front();
    out.median = sd_mean.size() % 2 == 1 ? sd_mean[half] : (sd_mean[half - 1] + sd_mean[half]) / 2;
    out.max = sd_mean.back();
  }
  return out;
}

AugmentedModel build_augmented_model(const ModelSpec& spec_in, Augmentation augmentation, std::shared_ptr<const Predictors> x, std::vector<double> y,
                                     const double* in_sample_rows, int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                                     const std::atomic<bool>* stop, ModelSpec* built) {
  const int n = x->n();
  AugmentedPlan plan = plan_augmented_model(spec_in, std::move(augmentation), n, std::move(y));
  AugmentedModel out;
  ModelSpec spec;  // of the model as it was built
  out.result = build_model(plan.spec, x, plan.y, false, num_threads, between_slices, stop, &spec);
  if (built != nullptr) {
    *built = spec_in;
    built->num_chains = spec.num_chains;
    built->num_samples = spec.num_samples;
  }
  if (spec.num_samples == 0) {
    return out;
  }
  plan.fit.num_samples = spec.num_samples;
  const Augmentation& a = *spec.augmentation;
  out.fit = plan.fit_of(out.result);
  const AugmentedFit& fit = out.fit;
  if (in_sample_rows != nullptr) {
    std::vector<double> raw = a.linear_x;  // back on the scale of the covariates
    for (int j = 0; j < a.num_linear; j++) {
      for (int i = 0; i < n; i++) {
        double& v = raw[static_cast<std::size_t>(j) * n + i];
        v = v * fit.linear_scale[j] + fit.linear_center[j];
      }
    }
    const ForestView view = out.result.view(spec, x->p());
    const ForestArrays& f = out.result.second_forest;
    const ForestView second = {spec.num_samples, a.variance_trees > 0 ? a.variance_trees : a.effect_trees, x->p(), f.tree_start.data(),
                               f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
    AugmentedPosterior p = augmented_posterior(view, fit.heteroskedastic ? &second : nullptr, fit, in_sample_rows, n, raw.data(),
                                               a.num_groups > 0 ? a.group.data() : nullptr, false, num_threads);
    out.result.in_sample_mean = std::move(p.mean);
    if (fit.heteroskedastic) {
      out.noise_sd = noise_range(std::move(p.noise_sd_mean));
    }
  }
  return out;
}

AugmentedPosterior augmented_posterior(const ForestView& forest, const ForestView* second, const AugmentedFit& fit, const double* x, int n,
                                       const double* linear, const int* group, bool class_draws, int num_cores) {
  const int samples = forest.num_samples;
  if (samples != fit.num_samples || static_cast<int>(fit.draws.size()) != fit.draws_per_sample() * samples ||
      static_cast<int>(fit.linear_center.size()) != fit.num_linear || static_cast<int>(fit.linear_scale.size()) != fit.num_linear) {
    throw std::invalid_argument("the draws of the additions do not fit the trees");
  }
  if (fit.num_linear > 0 && linear == nullptr) {
    throw std::invalid_argument("the model has a linear part: give its covariates");
  }
  if (fit.num_groups > 0 && group == nullptr) {
    throw std::invalid_argument("the model has random intercepts: give the groups");
  }
  for (int i = 0; fit.num_groups > 0 && i < n; i++) {
    if (group[i] >= fit.num_groups || group[i] < -1) {
      throw std::invalid_argument("a group is out of range");
    }
  }
  fit.errors.check(samples);
  if (fit.errors.any() && (fit.scale.classification || fit.heteroskedastic || fit.num_groups > 0 || static_cast<int>(fit.kept_sigsqs.size()) != samples)) {
    throw std::invalid_argument("nonparametric errors do not go with the other additions of this model");
  }
  const std::vector<double> error_means = fit.errors.means();  // empty for normal errors
  AugmentedPosterior out;
  out.n = n;
  out.num_samples = samples;
  const std::size_t cells = static_cast<std::size_t>(n) * samples;
  out.draws.assign(cells, 0.0);
  const ResponseScale raw{false, -0.5, 0.5};  // the sums of the trees as they are
  predict(forest, raw, x, n, num_cores, out.draws.data(), nullptr);
  const int per = fit.draws_per_sample();
  const bool regression = !fit.scale.classification;
  const int k = fit.num_levels;
  const double range = fit.scale.y_max - fit.scale.y_min;
  out.mean.assign(n, 0.0);
  if (k > 0) {
    out.class_probs.assign(static_cast<std::size_t>(n) * k, 0.0);
    if (class_draws) {
      out.class_draws.assign(cells * k, 0.0);
    }
  } else if (regression) {
    out.noise_variance.assign(cells, 0.0);
    out.noise_sd_mean.assign(n, 0.0);
    if (fit.heteroskedastic) {
      if (second == nullptr) {
        throw std::invalid_argument("a heteroskedastic model needs its variance forest");
      }
      predict(*second, raw, x, n, num_cores, out.noise_variance.data(), nullptr);
    }
  }
  // some rows at a time through all samples, whose sums are added in their order whatever the threads
  parallel_blocks((n + BLOCK - 1) / BLOCK, num_cores, [&]() {
    return [&](int b) {
      const Kernels& kernel = kernels();
      const int first = b * BLOCK, rows = std::min(BLOCK, n - first);
      double upto[BLOCK], below[BLOCK];
      for (int s = 0; s < samples; s++) {
        const double* d = fit.draws.data() + static_cast<std::size_t>(s) * per;
        const std::size_t cell = static_cast<std::size_t>(s) * n + first;
        double* __restrict eta = out.draws.data() + cell;
        for (int j = 0; j < fit.num_linear; j++) {
          const double b_j = d[j] / fit.linear_scale[j], shift = fit.linear_center[j];
          const double* column = linear + static_cast<std::size_t>(j) * n + first;
          for (int i = 0; i < rows; i++) {
            eta[i] += (column[i] - shift) * b_j;
          }
        }
        for (int i = 0; fit.num_groups > 0 && i < rows; i++) {
          if (group[first + i] >= 0) {
            eta[i] += d[fit.num_linear + group[first + i]];
          }
        }
        for (int i = 0; !error_means.empty() && i < rows; i++) {
          eta[i] += error_means[s];
        }
        if (k > 0) {
          const double* cuts = d + (per - (k - 1));
          std::fill_n(below, rows, 0.0);
          for (int l = 0; l < k; l++) {
            if (l == k - 1) {
              std::fill_n(upto, rows, 1.0);
            } else if (fit.ordinal_link == 1) {  // -expm1_negative(portable_exp(cuts[l] + eta))
              double hazard[BLOCK];
              for (int i = 0; i < rows; i++) {
                hazard[i] = cuts[l] + eta[i];
              }
              kernel.exps(hazard, hazard, rows);
              for (int i = 0; i < rows; i++) {
                upto[i] = -hazard[i];
              }
              kernel.exps(upto, upto, rows);
              for (int i = 0; i < rows; i++) {
                upto[i] = hazard[i] < 1e-5 ? -expm1_negative(hazard[i]) : -(upto[i] - 1);
              }
            } else {
              for (int i = 0; i < rows; i++) {
                upto[i] = cuts[l] - eta[i];
              }
              kernel.normal_cdfs_unclamped(upto, upto, rows);
            }
            double* __restrict sums = out.class_probs.data() + static_cast<std::size_t>(l) * n + first;
            double* p_draws = class_draws ? out.class_draws.data() + static_cast<std::size_t>(l) * cells + cell : nullptr;
            for (int i = 0; i < rows; i++) {
              const double p = upto[i] - below[i];
              below[i] = upto[i];
              sums[i] += p;
              if (p_draws != nullptr) {
                p_draws[i] = p;
              }
            }
          }
          for (int i = 0; fit.ordinal_link == 1 && i < rows; i++) {  // the latent mean: -eta, so that larger values mean higher levels, as for the probit link
            eta[i] = -eta[i];
          }
        } else if (regression) {
          for (int i = 0; i < rows; i++) {
            eta[i] = fit.scale.to_response(eta[i]);
          }
        } else {
          kernel.normal_cdfs(eta, eta, rows);
        }
        for (int i = 0; i < rows; i++) {
          out.mean[first + i] += eta[i];
        }
        if (k > 0 || !regression) {
          continue;
        }
        double* __restrict noise = out.noise_variance.data() + cell;
        if (fit.heteroskedastic) {
          kernel.exps(noise, noise, rows);
          for (int i = 0; i < rows; i++) {
            noise[i] = fit.variance_base * noise[i] * range * range;
          }
        } else {
          std::fill_n(noise, rows, fit.kept_sigsqs[s]);
        }
        if (fit.num_groups > 0) {
          const double tau_sq = d[fit.num_linear + fit.num_groups] * range * range;
          for (int i = 0; i < rows; i++) {
            if (group[first + i] < 0) {
              noise[i] += tau_sq;
            }
          }
        }
        for (int i = 0; i < rows; i++) {
          out.noise_sd_mean[first + i] += std::sqrt(noise[i]);
        }
      }
    };
  });
  for (std::vector<double>* v : {&out.mean, &out.noise_sd_mean, &out.class_probs}) {
    for (double& sum : *v) {
      sum /= samples;
    }
  }
  return out;
}

std::vector<double> mixture_intervals(const std::vector<double>& means, const std::vector<double>& variances, int n, int num_samples, double conf,
                                      int num_cores) {
  const std::size_t cells = static_cast<std::size_t>(n) * num_samples;
  if (means.size() != cells || variances.size() != cells || !(conf > 0 && conf < 1)) {
    throw std::invalid_argument("mixture intervals: wrong sizes or level");
  }
  std::vector<double> out(static_cast<std::size_t>(n) * 2);
  const double probs[2] = {(1 - conf) / 2, (1 + conf) / 2};
  parallel_blocks(n, num_cores, [&]() {
    return [&, row = std::vector<double>(num_samples), sds = std::vector<double>(num_samples), precisions = std::vector<double>(num_samples),
            z = std::vector<double>(num_samples), cdfs = std::vector<double>(num_samples)](int i) mutable {
      double lo = INF, hi = -INF, widest = 0;
      for (int s = 0; s < num_samples; s++) {
        const std::size_t at = static_cast<std::size_t>(s) * n + i;
        row[s] = means[at];
        sds[s] = std::sqrt(variances[at]);
        precisions[s] = 1 / std::max(sds[s], 1e-150);
        lo = std::min(lo, row[s] - 10 * sds[s]);
        hi = std::max(hi, row[s] + 10 * sds[s]);
        widest = std::max(widest, sds[s]);
      }
      // The tolerances below are for a response of ordinary size. Draws that are tiny, or far from 0 for their width, are put on such a scale first; by a power of 2 and
      // a difference, so that (nearly) nothing is rounded
      double shift = 0;
      int power = 0;
      if (widest > 0 && (widest < 1e-6 || std::fabs(row[0]) > 1e7 * widest)) {
        shift = row[0];
        std::frexp(widest, &power);
        lo = INF, hi = -INF;
        for (int s = 0; s < num_samples; s++) {
          row[s] = std::ldexp(row[s] - shift, -power);
          sds[s] = std::ldexp(sds[s], -power);
          precisions[s] = 1 / std::max(sds[s], 1e-150);
          lo = std::min(lo, row[s] - 10 * sds[s]);
          hi = std::max(hi, row[s] + 10 * sds[s]);
        }
        widest = std::ldexp(widest, -power);
      }
      const auto cdf = [&](double y) {
        for (int s = 0; s < num_samples; s++) {
          z[s] = (y - row[s]) / sds[s];
        }
        kernels().normal_cdfs_unclamped(z.data(), cdfs.data(), num_samples);
        double sum = 0;  // one by one: the last digits of the ends depend on the order
        for (int s = 0; s < num_samples; s++) {
          sum += cdfs[s];
        }
        return sum / num_samples;
      };
      for (int e = 0; e < 2; e++) {
        // The ends are defined by a bisection. Which half it takes is known without the distribution function, except close to the quantile, which
        // mixture_quantile finds in a few steps: outside of [below, above], where the function is clearly on one side of the probability at both ends, as it rises.
        const double quantile = mixture_quantile(row.data(), precisions.data(), num_samples, probs[e], z.data(), cdfs.data());
        const double margin = 1e-10 * (1 + std::fabs(quantile) + widest);
        double below = quantile - margin, above = quantile + margin;
        if (!(cdf(below) < probs[e] - 1e-13)) {
          below = -INF;
        }
        if (!(cdf(above) > probs[e] + 1e-13)) {
          above = INF;
        }
        double a = lo, b = hi;
        for (int iter = 0; iter < 80 && b - a > 1e-12 * (1 + std::fabs(a)); iter++) {
          const double mid = 0.5 * (a + b);
          (mid <= below || (mid < above && cdf(mid) < probs[e]) ? a : b) = mid;
        }
        out[static_cast<std::size_t>(e) * n + i] = power == 0 && shift == 0 ? 0.5 * (a + b) : shift + std::ldexp(0.5 * (a + b), power);
      }
    };
  });
  return out;
}

std::vector<double> response_intervals(const AugmentedFit& fit, const AugmentedPosterior& p, double conf, int num_cores) {
  return fit.errors.any() ? error_mixture_intervals(fit.errors, p.draws, p.n, fit.scale.y_max - fit.scale.y_min, conf, num_cores)
                          : mixture_intervals(p.draws, p.noise_variance, p.n, p.num_samples, conf, num_cores);
}

LinearPartDraws linear_part_draws(const AugmentedFit& fit) {
  const int samples = fit.num_samples, per = fit.draws_per_sample();
  const double range = fit.scale.classification ? 1 : fit.scale.y_max - fit.scale.y_min;
  LinearPartDraws out;
  out.beta.resize(static_cast<std::size_t>(samples) * fit.num_linear);
  out.intercepts.resize(static_cast<std::size_t>(samples) * fit.num_groups);
  out.tau_sq.resize(fit.num_groups > 0 ? samples : 0);
  for (int s = 0; s < samples; s++) {
    const double* d = fit.draws.data() + static_cast<std::size_t>(s) * per;
    for (int j = 0; j < fit.num_linear; j++) {
      out.beta[static_cast<std::size_t>(j) * samples + s] = d[j] * range / fit.linear_scale[j];
    }
    for (int g = 0; g < fit.num_groups; g++) {
      out.intercepts[static_cast<std::size_t>(g) * samples + s] = d[fit.num_linear + g] * range;
    }
    if (fit.num_groups > 0) {
      out.tau_sq[s] = d[fit.num_linear + fit.num_groups] * range * range;
    }
  }
  return out;
}

std::vector<double> cutpoint_draws(const AugmentedFit& fit) {
  if (fit.num_levels < 3) {
    throw std::invalid_argument("the model is not an ordinal model");
  }
  const int samples = fit.num_samples, per = fit.draws_per_sample(), k = fit.num_levels - 1;
  std::vector<double> out(static_cast<std::size_t>(samples) * k);
  for (int s = 0; s < samples; s++) {
    for (int l = 0; l < k; l++) {
      out[static_cast<std::size_t>(l) * samples + s] = fit.draws[static_cast<std::size_t>(s) * per + per - k + l];
    }
  }
  return out;
}

EffectPosterior treatment_effects(const ForestView& effect_forest, const ResponseScale& scale, const double* x, int n, double conf, int num_cores) {
  if (!(conf > 0 && conf < 1)) {
    throw std::invalid_argument("the level of the intervals must be between 0 and 1");
  }
  const int samples = effect_forest.num_samples;
  EffectPosterior out;
  out.draws.assign(static_cast<std::size_t>(n) * samples, 0.0);
  predict(effect_forest, ResponseScale{false, -0.5, 0.5}, x, n, num_cores, out.draws.data(), nullptr);
  const double range = scale.y_max - scale.y_min;
  for (double& v : out.draws) {
    v *= range;
  }
  out.mean.assign(n, 0.0);
  out.ate.assign(samples, 0.0);
  out.intervals.resize(static_cast<std::size_t>(n) * 2);
  for (int s = 0; s < samples; s++) {
    for (int i = 0; i < n; i++) {
      const double v = out.draws[static_cast<std::size_t>(s) * n + i];
      out.mean[i] += v;
      out.ate[s] += v;
    }
  }
  for (double& m : out.mean) {
    m /= samples;
  }
  for (double& a : out.ate) {
    a /= n;
  }
  parallel_blocks(n, num_cores, [&]() {
    return [&, row = std::vector<double>(samples), buffer = std::vector<double>()](int i) mutable {
      for (int s = 0; s < samples; s++) {
        row[s] = out.draws[static_cast<std::size_t>(s) * n + i];
      }
      const std::pair<double, double> q = central_quantiles(row, (1 - conf) / 2, buffer);
      out.intervals[i] = q.first;
      out.intervals[static_cast<std::size_t>(n) + i] = q.second;
    };
  });
  return out;
}

std::vector<double> log_of_response(const double* y, int n) {
  std::vector<double> out;
  out.reserve(static_cast<std::size_t>(n));
  int not_positive = 0;
  for (int i = 0; i < n; i++) {
    not_positive += y[i] <= 0;
    out.push_back(y[i] > 0 && y[i] < INF ? portable_log(y[i]) : y[i]);
  }
  if (not_positive > 0) {
    throw std::invalid_argument("response_transform = \"log\" needs y > 0, but " + std::to_string(not_positive) + " of the " + std::to_string(n) +
                                " values are not");
  }
  return out;
}

void to_response_means(double* draws, int n, int num_samples, const double* variances, bool one_per_sample) {
  for (int s = 0; s < num_samples; s++) {
    for (int i = 0; i < n; i++) {
      const std::size_t at = static_cast<std::size_t>(s) * n + i;
      draws[at] = portable_exp(draws[at] + variances[one_per_sample ? static_cast<std::size_t>(s) : at] / 2);
    }
  }
}

void exp_in_place(double* values, std::size_t size) {
  for (std::size_t i = 0; i < size; i++) {
    values[i] = portable_exp(values[i]);
  }
}

void store_augmented_fit(const AugmentedFit& fit, StoredModel& model) {
  model.numbers["num_samples"] = {static_cast<double>(fit.num_samples)};
  model.numbers["num_linear"] = {static_cast<double>(fit.num_linear)};
  model.numbers["linear_center"] = fit.linear_center;
  model.numbers["linear_scale"] = fit.linear_scale;
  model.numbers["num_groups"] = {static_cast<double>(fit.num_groups)};
  model.numbers["num_levels"] = {static_cast<double>(fit.num_levels)};
  if (fit.ordinal_link != 0) {  // absent for the probit link, so that the files of 2.3.0 keep their bytes
    model.numbers["ordinal_link"] = {static_cast<double>(fit.ordinal_link)};
  }
  if (!std::isnan(fit.quantile)) {  // absent from the files of other models
    model.numbers["quantile"] = {fit.quantile};
  }
  model.numbers["heteroskedastic"] = {fit.heteroskedastic ? 1.0 : 0.0};
  model.numbers["variance_base"] = {fit.variance_base};
  model.numbers["has_effect_forest"] = {fit.has_effect_forest ? 1.0 : 0.0};
  model.numbers["draws"] = fit.draws;
  model.numbers["kept_sigsqs"] = fit.kept_sigsqs;
  store_error_draws(fit.errors, model.numbers);
}

AugmentedFit augmented_fit_of(const StoredModel& model, const std::string& role) {
  const auto one = [&](const char* name) {
    const auto it = model.numbers.find(name);
    if (it == model.numbers.end() || it->second.size() != 1) {
      throw std::invalid_argument(std::string("the model has no \"") + name + "\"");
    }
    return it->second[0];
  };
  const auto all = [&](const char* name) {
    const auto it = model.numbers.find(name);
    if (it == model.numbers.end()) {
      throw std::invalid_argument(std::string("the model has no \"") + name + "\"");
    }
    return it->second;
  };
  AugmentedFit fit;
  fit.scale = model.forest(role).scale();
  fit.num_samples = static_cast<int>(one("num_samples"));
  fit.num_linear = static_cast<int>(one("num_linear"));
  fit.linear_center = all("linear_center");
  fit.linear_scale = all("linear_scale");
  fit.num_groups = static_cast<int>(one("num_groups"));
  fit.num_levels = static_cast<int>(one("num_levels"));
  fit.ordinal_link = model.numbers.count("ordinal_link") == 0 ? 0 : static_cast<int>(one("ordinal_link"));
  fit.heteroskedastic = one("heteroskedastic") == 1;
  fit.variance_base = one("variance_base");
  fit.has_effect_forest = one("has_effect_forest") == 1;
  fit.log_response = model.kind == ModelKind::log_response;
  fit.quantile = model.numbers.count("quantile") == 0 ? NaN : one("quantile");
  fit.draws = all("draws");
  fit.kept_sigsqs = all("kept_sigsqs");
  fit.errors = error_draws_of(model.numbers, fit.num_samples);
  return fit;
}

ModelKind augmented_kind(const AugmentedFit& fit) {
  return !std::isnan(fit.quantile) ? ModelKind::quantile
         : fit.log_response ? ModelKind::log_response
         : fit.has_effect_forest ? ModelKind::bcf
         : fit.num_levels > 0 ? ModelKind::ordinal
         : fit.errors.any() ? ModelKind::nonparametric_errors
         : fit.heteroskedastic ? ModelKind::heteroskedastic
         : fit.num_groups > 0 ? ModelKind::random_intercepts
         : fit.num_linear > 0 ? ModelKind::linear_part
                              : ModelKind::censored;
}

}  // namespace bart
