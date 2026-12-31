#include "bart_core.h"
#include "bart_search.h"

#include "bart_elementary.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <numeric>
#include <set>

namespace bart {

namespace {

const int SHORTER = 3;       // a round of halving keeps a third of the points and gives them chains three times as long
const int POINTS_AT_ONCE = 3;  // of a round of the Bayesian search: fixed, as the result may not depend on the number of threads

double three_digits(double x) {
  if (x == 0) {
    return 0;
  }
  const double unit = portable_pow(10.0, std::floor(portable_log10(std::fabs(x))) - 2);
  // dividing by a power of ten rounds better than multiplying by a negative one
  return unit < 1 ? std::round(x / unit) / std::round(1 / unit) : std::round(x / unit) * unit;
}

// Points of the unit cube that cover it evenly: multiples of the generalized golden ratio, from a random start
class EvenPoints {
 public:
  EvenPoints(int dim, Rng& rng) : at_(dim), step_(dim) {
    double ratio = 2;
    for (int i = 0; i < 60; i++) {  // the root of x^(dim + 1) = x + 1
      ratio = portable_pow(1 + ratio, 1.0 / (dim + 1));
    }
    double step = 1;
    for (int j = 0; j < dim; j++) {
      step /= ratio;
      step_[j] = step;
      at_[j] = rng.uniform();
    }
  }
  const std::vector<double>& next() {
    for (std::size_t j = 0; j < at_.size(); j++) {
      at_[j] += step_[j];
      at_[j] -= std::floor(at_[j]);
    }
    return at_;
  }

 private:
  std::vector<double> at_, step_;
};

// Turns shares of the ranges that are not fixed into points
struct Space {
  explicit Space(const std::vector<SearchRange>& r) : ranges(r) {
    for (std::size_t j = 0; j < r.size(); j++) {
      if (r[j].low < r[j].high) {
        free.push_back(static_cast<int>(j));
      }
    }
  }
  int dim() const { return static_cast<int>(free.size()); }
  std::vector<double> point(const double* u) const {
    std::vector<double> out;
    for (const SearchRange& r : ranges) {
      out.push_back(r.low);
    }
    for (int d = 0; d < dim(); d++) {
      out[free[d]] = ranges[free[d]].at(u[d]);
    }
    return out;
  }
  void add_shares(const std::vector<double>& point, std::vector<double>& out) const {
    for (int j : free) {
      out.push_back(ranges[j].share_of(point[j]));
    }
  }
  std::vector<SearchRange> ranges;
  std::vector<int> free;
};

}  // namespace

double SearchRange::at(double u) const {
  double x = 0;
  switch (scale) {
    case Scale::linear:
      x = low + u * (high - low);
      break;
    case Scale::log:
      x = portable_exp(portable_log(low) + u * (portable_log(high) - portable_log(low)));
      break;
    case Scale::log_complement:
      x = 1 - portable_exp(portable_log(1 - low) + u * (portable_log(1 - high) - portable_log(1 - low)));
  }
  x = whole ? std::round(x) : scale == Scale::log_complement ? 1 - three_digits(1 - x) : three_digits(x);
  return std::min(high, std::max(low, x));
}

double SearchRange::share_of(double x) const {
  if (!(low < high)) {
    return 0;
  }
  const auto scaled = [this](double v) { return scale == Scale::linear ? v : scale == Scale::log ? portable_log(v) : portable_log(1 - v); };
  return (scaled(x) - scaled(low)) / (scaled(high) - scaled(low));
}

// ---------------------------------------------------------------------------------------------------------------------
// The Gaussian process

GaussianProcess::GaussianProcess(std::vector<double> points, int dim, std::vector<double> values)
    : x_(std::move(points)), y_(std::move(values)), dim_(dim), n_(static_cast<int>(y_.size())) {
  if (n_ < 1 || x_.size() != static_cast<std::size_t>(n_) * dim) {
    throw std::invalid_argument("a Gaussian process needs a value per point");
  }
  center_ = std::accumulate(y_.begin(), y_.end(), 0.0) / n_;
  spread_ = n_ > 1 ? std::sqrt(sample_variance(y_.data(), n_)) : 1;
  if (!(spread_ > 1e-12 * std::max(1.0, std::fabs(center_)))) {
    spread_ = 1;
  }
  for (double& v : y_) {
    v = (v - center_) / spread_;
  }
  fit();
}

double GaussianProcess::kernel(const double* a, const double* b) const {
  double squares = 0;
  for (int j = 0; j < dim_; j++) {
    const double z = (a[j] - b[j]) * portable_exp(-theta_[j]);
    squares += z * z;
  }
  const double r = std::sqrt(5 * squares);
  return portable_exp(2 * theta_[dim_]) * (1 + r + r * r / 3) * portable_exp(-r);
}

bool GaussianProcess::factor() {
  l_.assign(static_cast<std::size_t>(n_) * n_, 0.0);
  const double noise = portable_exp(2 * theta_[dim_ + 1]) + 1e-8;
  for (int i = 0; i < n_; i++) {
    double* row = &l_[static_cast<std::size_t>(i) * n_];
    for (int j = 0; j <= i; j++) {
      const double* other = &l_[static_cast<std::size_t>(j) * n_];
      double v = kernel(&x_[static_cast<std::size_t>(i) * dim_], &x_[static_cast<std::size_t>(j) * dim_]) + (i == j ? noise : 0);
      for (int k = 0; k < j; k++) {
        v -= row[k] * other[k];
      }
      if (i == j) {
        if (!(v > 0)) {
          return false;
        }
        row[i] = std::sqrt(v);
      } else {
        row[j] = v / other[j];
      }
    }
  }
  a_ = y_;
  for (int i = 0; i < n_; i++) {
    for (int k = 0; k < i; k++) {
      a_[i] -= l_[static_cast<std::size_t>(i) * n_ + k] * a_[k];
    }
    a_[i] /= l_[static_cast<std::size_t>(i) * n_ + i];
  }
  for (int i = n_ - 1; i >= 0; i--) {
    for (int k = i + 1; k < n_; k++) {
      a_[i] -= l_[static_cast<std::size_t>(k) * n_ + i] * a_[k];
    }
    a_[i] /= l_[static_cast<std::size_t>(i) * n_ + i];
  }
  return true;
}

double GaussianProcess::log_posterior() {
  check_for_interrupt();
  if (!factor()) {
    return -INF;
  }
  double out = 0;
  for (int i = 0; i < n_; i++) {
    out -= 0.5 * y_[i] * a_[i] + portable_log(l_[static_cast<std::size_t>(i) * n_ + i]);
  }
  // the priors, on values with mean 0 and variance 1 over a cube with side 1: length scales around 0.5, noise around half of the spread
  const auto normal = [](double v, double mean, double sd) { return -0.5 * (v - mean) * (v - mean) / (sd * sd); };
  for (int j = 0; j < dim_; j++) {
    out += normal(theta_[j], portable_log(0.5), 1);
  }
  return out + normal(theta_[dim_], 0, 1) + normal(theta_[dim_ + 1], portable_log(0.5), 1);
}

// Climbs along the coordinates from two starts, one with little and one with much noise. The posterior of so few parameters is smooth, and
// the points tried next do not depend much on them.
void GaussianProcess::fit() {
  std::vector<double> best;
  double best_value = -INF;
  for (const double noise : {0.1, 0.7}) {
    theta_.assign(dim_ + 2, portable_log(0.5));
    theta_[dim_] = 0;
    theta_[dim_ + 1] = portable_log(noise);
    double value = log_posterior();
    for (double step = 0.8; step > 0.04;) {
      bool moved = false;
      for (double& t : theta_) {
        for (const double change : {step, -step}) {
          const double old = t;
          t += change;
          const double v = log_posterior();
          if (v > value) {
            value = v;
            moved = true;
            break;
          }
          t = old;
        }
      }
      step = moved ? step : step / 2;
    }
    if (value > best_value || best.empty()) {
      best_value = value;
      best = theta_;
    }
  }
  theta_ = best;
  if (!factor()) {
    throw std::runtime_error("cannot fit a Gaussian process to the errors");
  }
}

double GaussianProcess::noise_sd() const { return spread_ * portable_exp(theta_[dim_ + 1]); }

GaussianProcess::Prediction GaussianProcess::predict(const double* point) const {
  std::vector<double> k(n_);
  double mean = 0, explained = 0;
  for (int i = 0; i < n_; i++) {
    k[i] = kernel(point, &x_[static_cast<std::size_t>(i) * dim_]);
    mean += k[i] * a_[i];
  }
  for (int i = 0; i < n_; i++) {
    for (int j = 0; j < i; j++) {
      k[i] -= l_[static_cast<std::size_t>(i) * n_ + j] * k[j];
    }
    k[i] /= l_[static_cast<std::size_t>(i) * n_ + i];
    explained += k[i] * k[i];
  }
  return {center_ + spread_ * mean, spread_ * std::sqrt(std::max(0.0, kernel(point, point) - explained))};
}

void GaussianProcess::believe(const double* point) {
  y_.push_back((predict(point).mean - center_) / spread_);
  const std::vector<double> copy(point, point + dim_);
  x_.insert(x_.end(), copy.begin(), copy.end());
  n_++;
  if (!factor()) {
    throw std::runtime_error("cannot fit a Gaussian process to the errors");
  }
}

std::vector<int> next_candidates(GaussianProcess process, const std::vector<double>& evaluated, const std::vector<double>& candidates, int dim, int num) {
  // the best point by its predicted value, since the smallest observed error owes a part to luck
  double best = INF;
  for (std::size_t i = 0; i < evaluated.size(); i += dim) {
    best = std::min(best, process.predict(&evaluated[i]).mean);
  }
  const int num_candidates = static_cast<int>(candidates.size()) / dim;
  std::vector<int> out;
  while (static_cast<int>(out.size()) < std::min(num, num_candidates)) {
    double largest = -INF;
    int chosen = -1;
    for (int c = 0; c < num_candidates; c++) {
      check_for_interrupt();
      if (std::find(out.begin(), out.end(), c) != out.end()) {
        continue;
      }
      const GaussianProcess::Prediction p = process.predict(&candidates[static_cast<std::size_t>(c) * dim]);
      const double gain = best - p.mean, z = p.sd > 0 ? gain / p.sd : 0;
      const double improvement = p.sd > 0 ? gain * normal_cdf(z) + p.sd * portable_exp(-0.5 * z * z) * 0.39894228040143268 : std::max(gain, 0.0);
      if (improvement > largest) {
        largest = improvement;
        chosen = c;
      }
    }
    if (chosen < 0) {
      break;
    }
    out.push_back(chosen);
    process.believe(&candidates[static_cast<std::size_t>(chosen) * dim]);
  }
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// The search

std::vector<Trial> search(SearchMethod method, const std::vector<SearchRange>& ranges, int budget, std::int32_t seed,
                          const SearchObjective& objective, bool log_errors) {
  for (const SearchRange& r : ranges) {
    if (!(r.low <= r.high) || (r.scale == SearchRange::Scale::log && !(r.low > 0)) || (r.scale == SearchRange::Scale::log_complement && !(r.high < 1))) {
      throw std::invalid_argument("a range of the search is empty or not allowed on its scale");
    }
  }
  if (budget < 1) {
    throw std::invalid_argument("the budget of a search must be at least 1");
  }
  const Space space(ranges);
  std::vector<Trial> trials;
  int round = 0;
  const auto run = [&](const std::vector<std::vector<double>>& points, double share) {
    const std::vector<double> errors = objective(points, share);
    if (errors.size() != points.size()) {
      throw std::logic_error("the search needs an error per point");
    }
    round++;
    for (std::size_t i = 0; i < points.size(); i++) {
      trials.push_back({points[i], share, errors[i], round});
    }
  };
  if (space.dim() == 0) {
    run({space.point(nullptr)}, 1);
    return trials;
  }

  Rng rng(derive_seed(seed, 1LL << 41));  // not the stream of a model or of the folds with this seed
  EvenPoints even(space.dim(), rng);
  std::set<std::vector<double>> used;
  const auto random_points = [&](int num) {
    std::vector<std::vector<double>> out;
    // whole numbers can run out
    for (int tries = 0; static_cast<int>(out.size()) < num && tries < 20 * num + 100; tries++) {
      std::vector<double> point = space.point(even.next().data());
      if (used.insert(point).second) {
        out.push_back(std::move(point));
      }
    }
    return out;
  };

  if (method == SearchMethod::random) {
    run(random_points(budget), 1);
  } else if (method == SearchMethod::halving) {
    const int last = std::max(1, static_cast<int>(std::lround(budget / 3.0)));
    std::vector<std::vector<double>> points = random_points(last * SHORTER * SHORTER);
    for (const double share : {1.0 / (SHORTER * SHORTER), 1.0 / SHORTER, 1.0}) {
      const std::size_t first = trials.size(), num = points.size();
      run(points, share);
      std::vector<std::size_t> order(num);
      std::iota(order.begin(), order.end(), first);
      const auto error = [&](std::size_t i) { return std::isnan(trials[i].error) ? INF : trials[i].error; };
      std::stable_sort(order.begin(), order.end(), [&](std::size_t a, std::size_t b) { return error(a) < error(b); });
      points.clear();
      for (std::size_t i = 0; i < std::max<std::size_t>(1, num / SHORTER); i++) {
        points.push_back(trials[order[i]].point);
      }
    }
  } else {
    run(random_points(std::max(std::min(budget, space.dim() + 1), static_cast<int>(std::lround(budget / 3.0)))), 1);
    while (static_cast<int>(trials.size()) < budget) {
      std::vector<double> evaluated, values;
      for (const Trial& t : trials) {
        if ((log_errors || t.error > 0) && std::isfinite(t.error)) {
          space.add_shares(t.point, evaluated);
          values.push_back(log_errors ? t.error : portable_log(t.error));
        }
      }
      const int num = std::min(POINTS_AT_ONCE, budget - static_cast<int>(trials.size()));
      std::vector<std::vector<double>> points, next;
      if (values.size() > 1) {
        std::vector<double> candidates;
        std::set<std::vector<double>> seen;
        EvenPoints candidates_of(space.dim(), rng);
        for (int i = 0; i < 500 * space.dim(); i++) {
          std::vector<double> point = space.point(candidates_of.next().data());
          if (used.count(point) == 0 && seen.insert(point).second) {
            space.add_shares(point, candidates);
            points.push_back(std::move(point));
          }
        }
        if (!points.empty()) {
          for (int c : next_candidates(GaussianProcess(evaluated, space.dim(), values), evaluated, candidates, space.dim(), num)) {
            used.insert(points[c]);
            next.push_back(points[c]);
          }
        }
      } else {
        next = random_points(num);
      }
      if (next.empty()) {
        break;
      }
      run(next, 1);
    }
  }
  return trials;
}

double share_of_search(SearchMethod method, int budget, double num_trials) {
  if (method != SearchMethod::halving) {
    return std::min(1.0, num_trials / budget);
  }
  const int last = std::max(1, static_cast<int>(std::lround(budget / 3.0)));
  double done = 0;  // each round is a third of the work, with a third as many trials as the one before it
  for (int trials = last * SHORTER * SHORTER; trials >= last; trials /= SHORTER) {
    done += std::min(1.0, std::max(0.0, num_trials / trials)) / 3;
    num_trials -= trials;
  }
  return std::min(1.0, done);
}

int best_trial(const std::vector<Trial>& trials) {
  int best = -1;
  for (std::size_t i = 0; i < trials.size(); i++) {
    if (trials[i].share == 1 && !std::isnan(trials[i].error) && (best < 0 || trials[i].error < trials[best].error)) {
      best = static_cast<int>(i);
    }
  }
  return best;
}

}  // namespace bart
