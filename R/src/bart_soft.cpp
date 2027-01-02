#include "bart_core.h"
#include "bart_soft.h"

#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"

#include <algorithm>
#include <numeric>

namespace bart {
namespace soft {

namespace {

constexpr double HALF_RANGE = 0.5;       // of the transformed response, as in bart_chain.cpp
constexpr int RECORDS_PER_ADVANCE = 100000;
constexpr int ROWS_AT_ONCE = 256;        // of a prediction
constexpr double LARGEST_LOGIT = 40;     // beyond it a record goes one way up to the rounding error; no denormal numbers arise
constexpr double SD_LN_BANDWIDTH = 0.5;  // of the steps of the random walk on log(bandwidth)
constexpr double SMALLEST_BANDWIDTH = 1e-12;
constexpr int GRID_OF_THETA = 1000;

double theta_of(int g, double num_predictors) {  // the grid of Chain::start_sparse_prior
  const double share = (g + 1.0) / (GRID_OF_THETA + 1);
  return num_predictors * share / (1 - share);
}

}  // namespace

// ---------------------------------------------------------------------------------------------------------------------
// The unit scale

UnitScale::UnitScale(const double* x, int n, int p, bool quantile_scale) : knots(p), levels(p) {
  std::vector<double> sorted(n);
  for (int j = 0; j < p; j++) {
    check_for_interrupt();
    std::copy(x + static_cast<std::size_t>(j) * n, x + static_cast<std::size_t>(j + 1) * n, sorted.begin());
    for (const double v : sorted) {
      if (!std::isfinite(v)) {
        throw std::invalid_argument("soft splits do not support missing or infinite values in the predictors");
      }
    }
    std::sort(sorted.begin(), sorted.end());
    const double low = sorted.front(), high = sorted.back();
    if (!(high > low)) {
      continue;
    }
    const int num = quantile_scale ? std::max(1, std::min(n - 1, static_cast<int>(std::lround(2 * portable_pow(n, 1.0 / 3))))) : 1;
    // equal quantiles (ties) become one knot at the middle of their levels, but the ends stay at 0 and 1
    for (int k = 0; k <= num;) {
      const auto quantile = [&](int i) {
        const double at = static_cast<double>(i) * (n - 1) / num;
        const int below = std::min(static_cast<int>(at), n - 2);
        return i == num ? high : sorted[below] + (at - below) * (sorted[below + 1] - sorted[below]);
      };
      const double value = quantile(k);
      int last = k;
      while (last < num && quantile(last + 1) <= value) {
        last++;
      }
      knots[j].push_back(value);
      levels[j].push_back(k == 0 ? 0 : last == num ? 1 : 0.5 * (k + last) / num);
      k = last + 1;
    }
  }
}

double UnitScale::at(int j, double x) const {
  const std::vector<double>& k = knots[j];
  if (k.empty() || x <= k.front()) {
    return 0;
  }
  if (x >= k.back()) {
    return 1;
  }
  const std::size_t i = std::upper_bound(k.begin(), k.end(), x) - k.begin();
  return levels[j][i - 1] + (x - k[i - 1]) / (k[i] - k[i - 1]) * (levels[j][i] - levels[j][i - 1]);
}

// ---------------------------------------------------------------------------------------------------------------------
// The linear algebra of one tree

void LeafPosterior::factor(const double* gram, int stride, const double* cross, int num_leaves, double sigsq, double sigsq_mu) {
  size_ = num_leaves;
  l_.resize(static_cast<std::size_t>(size_) * size_);
  z_.resize(size_);
  // everything is multiplied by sigsq, so l_ is the factor of W'W + ridge I. If predictors explain the response exactly, sigsq goes to 0: a ridge below the rounding errors
  // of W'W would leave l_ to them, and the leaves, and with them sigsq, would explode
  double largest = 0;
  for (int i = 0; i < size_; i++) {
    largest = std::max(largest, gram[i + static_cast<std::size_t>(i) * stride]);
  }
  const double ridge = std::max(sigsq / sigsq_mu, 1e-12 * largest);
  double ln_determinant = 0, squares = 0;
  for (int i = 0; i < size_; i++) {
    double* row = l_.data() + static_cast<std::size_t>(i) * size_;
    for (int j = 0; j <= i; j++) {
      const double* other = l_.data() + static_cast<std::size_t>(j) * size_;
      double v = gram[i + static_cast<std::size_t>(j) * stride] + (i == j ? ridge : 0);
      for (int k = 0; k < j; k++) {
        v -= row[k] * other[k];
      }
      row[j] = i == j ? std::sqrt(std::max(v, ridge * 1e-3)) : v / other[j];  // v >= ridge but for rounding errors
    }
    double b = cross[i];
    for (int k = 0; k < i; k++) {
      b -= row[k] * z_[k];
    }
    z_[i] = b / row[i];
    squares += z_[i] * z_[i];
    ln_determinant += portable_log(row[i]);
  }
  sd_ = std::sqrt(sigsq);
  // |I + W'W sigsq_mu / sigsq|^(-1/2) exp(b' (W'W + ridge I)^-1 b / (2 sigsq))
  ln_marginal_ = 0.5 * size_ * portable_log(ridge) - ln_determinant + squares / (2 * sigsq);
}

void LeafPosterior::draw(Rng& rng, double* mu) {
  // l' (mu) = z + e, e ~ N(0, sigsq I)
  for (int i = 0; i < size_; i++) {
    mu[i] = z_[i] + sd_ * rng.gaussian();
  }
  for (int i = size_ - 1; i >= 0; i--) {
    double v = mu[i];
    for (int k = i + 1; k < size_; k++) {
      v -= l_[static_cast<std::size_t>(k) * size_ + i] * mu[k];
    }
    mu[i] = v / l_[static_cast<std::size_t>(i) * size_ + i];
  }
}

void split_weights(const double* weight, const double* u, double cut, double bandwidth, int n, double* left, double* right) {
  const double precision = 1 / bandwidth;
  double logit[ROWS_AT_ONCE];
  for (int from = 0; from < n; from += ROWS_AT_ONCE) {
    const int num = std::min(ROWS_AT_ONCE, n - from);
    for (int i = 0; i < num; i++) {
      const double z = (u[from + i] - cut) * precision;
      logit[i] = z < -LARGEST_LOGIT ? -LARGEST_LOGIT : z > LARGEST_LOGIT ? LARGEST_LOGIT : z;
    }
    kernels().exps(logit, logit, num);
    for (int i = 0; i < num; i++) {
      const double w = weight[from + i], l = w / (1 + logit[i]);
      left[from + i] = l;
      right[from + i] = w - l;
    }
  }
}

// ---------------------------------------------------------------------------------------------------------------------
// The chain

void check_soft(const Settings& s, const SoftSettings& soft) {
  const auto require = [](bool ok, const char* what) {
    if (!ok) {
      throw std::invalid_argument(std::string("soft splits do not support ") + what);
    }
  };
  require(!s.classification, "classification");
  require(s.interaction_groups.empty(), "interaction constraints");
  require(!s.change_any_node, "change_any_node");
  require(!s.dispersed_starts, "dispersed starting trees");
  require(s.num_warm_start == 0, "a warm start");
  require(s.num_cuts == 0, "a grid of cuts (num_cuts)");
  require(!s.keep_leaf_y_avg, "keep_leaf_y_avg");
  require(!s.log_variance_leaves && !s.log_rate_leaves, "variance or rate leaves");
  require(s.fixed_split_probs.empty(), "fixed split probabilities");
  if (!(soft.bandwidth_mean > 0) || std::isinf(soft.bandwidth_mean)) {
    throw std::invalid_argument("the mean of the bandwidths must be positive");
  }
}

SoftChain::SoftChain(std::shared_ptr<const std::vector<double>> u, std::vector<int> predictors, std::shared_ptr<const Response> y, int n, int p, const Settings& s,
                     const SoftSettings& soft, int num_iterations, int num_kept, bool in_sample, const Rng& rng)
    : u_(std::move(u)), predictors_(std::move(predictors)), y_(std::move(y)), n_(n), p_(p), s_(s), soft_(soft), num_iterations_(num_iterations),
      num_kept_(num_kept), in_sample_(in_sample), rng_(rng) {
  const double leaf_sd = HALF_RANGE / (s_.k * std::sqrt(static_cast<double>(s_.num_trees)));
  sigsq_mu_ = leaf_sd * leaf_sd;
  if (!(s_.chisq_quantile >= std::numeric_limits<double>::min()) || std::isinf(s_.chisq_quantile)) {
    throw std::invalid_argument("cannot compute the sigsq prior from this nu and q: use a larger nu or a smaller q");
  }
  lambda_ = s_.chisq_quantile / s_.nu * y_->sample_var_y;
  leaf_var_rate_ = std::isnan(s_.leaf_var_rate) ? 0.5 * sample_variance(y_->y_trans.data(), n_) / s_.num_trees : s_.leaf_var_rate;
  const std::size_t rows = static_cast<std::size_t>(num_iterations_) + 1;
  sigsqs.assign(rows, 1.0);
  num_leaves.assign(rows, 0);
  mh_record.assign(rows * s_.num_trees, 0);
  if (s_.sample_k) {
    ks.assign(rows, s_.k);
  }
  if (in_sample_) {
    in_sample_sums.assign(n_, 0.0);
  }
  kept.num_trees = s_.num_trees;
  residuals_ = y_->y_trans;
  left_.resize(n_);
  right_.resize(n_);
  whole_.resize(n_);
}

void SoftChain::end_at(int iteration, int num_kept) {
  if (iteration > num_iterations_ || iteration < iteration_ || num_kept < num_kept_so_far_) {
    throw std::logic_error("a chain cannot end there");
  }
  end_ = iteration;
  num_kept_ = std::min(num_kept_, num_kept);
}

bool SoftChain::advance() {
  if (iteration_ >= end_ && next_tree_ == 0) {
    return false;
  }
  if (iteration_ < 0) {  // iteration 0: stumps with the value 0, as the ordinary sampler starts
    iteration_ = 0;
    sigsq_ = std::isnan(soft_.fixed_sigsq) ? rng_.inverse_gamma(s_.nu / 2, 2 / (s_.nu * lambda_)) : soft_.fixed_sigsq;
    sigsqs[0] = sigsq_;
    num_leaves[0] = s_.num_trees;
    if (s_.sparse) {
      start_sparse_prior();
    } else {
      std::vector<double> probs(p_, 1.0);
      set_split_probs(s_.cov_split_prior.empty() ? probs : s_.cov_split_prior);
    }
    trees_.resize(s_.num_trees);
    for (SoftTree& tree : trees_) {
      tree.nodes.assign(1, SoftNode());
      tree.leaf_at.assign(1, 0);
      tree.bandwidth = soft_.sample_bandwidth ? soft_.bandwidth_mean * rng_.exponential() + SMALLEST_BANDWIDTH : soft_.bandwidth_mean;
      tree.weights.assign(n_, 1.0);
      tree.mu.assign(1, 0.0);
      tree.fit.assign(n_, 0.0);
      gram_of(tree.weights, 1, tree.gram);
    }
    keep();
    return iteration_ < end_;
  }
  if (next_tree_ == 0) {
    iteration_++;
  }
  const int until = static_cast<int>(std::min<std::int64_t>(s_.num_trees, next_tree_ + 1 + RECORDS_PER_ADVANCE / n_));
  for (int m = next_tree_; m < until; m++) {
    sample_tree(m);
  }
  next_tree_ = until % s_.num_trees;
  if (next_tree_ > 0) {
    return true;
  }
  keep();
  if (s_.sparse) {
    sample_split_probs();
  }
  if (s_.sample_k) {
    sample_leaf_variance();
  }
  sample_sigsq();
  return iteration_ < end_;
}

void SoftChain::sample_tree(int m) {
  SoftTree& tree = trees_[m];
  for (int i = 0; i < n_; i++) {
    residuals_[i] += tree.fit[i];
  }
  cross_of(tree.weights, tree.num_leaves(), cross_);
  Step step = Step::grow;  // a stump can only grow
  if (tree.num_leaves() > 1) {
    const double roll = rng_.uniform();
    step = roll < s_.prob_grow ? Step::grow : roll < s_.prob_grow + s_.prob_prune ? Step::prune : Step::change;
  }
  bool accepted = false;
  if (!predictors_.empty()) {
    accepted = step == Step::grow ? grow(tree) : step == Step::prune ? prune(tree) : change(tree);
  }
  mh_record[iteration_ + static_cast<std::size_t>(m) * (num_iterations_ + 1)] = static_cast<unsigned char>(2 * static_cast<int>(step) + (accepted ? 1 : 0));
  if (soft_.sample_bandwidth) {
    sample_bandwidth(tree);
  }

  const int num = tree.num_leaves();
  ln_marginal(tree.gram, cross_, num);  // the factor for the leaf values
  tree.mu.resize(num);
  posterior_.draw(rng_, tree.mu.data());
  std::fill(tree.fit.begin(), tree.fit.end(), 0.0);
  for (int a = 0; a < num; a++) {
    kernels().subtract_multiple(tree.fit.data(), -tree.mu[a], tree.weights.data() + static_cast<std::size_t>(a) * n_, n_);
  }
  for (int i = 0; i < n_; i++) {
    residuals_[i] -= tree.fit[i];
  }
  num_leaves[iteration_] += num;
}

double SoftChain::ln_marginal(const std::vector<double>& gram, const std::vector<double>& cross, int num) {
  posterior_.factor(gram.data(), num, cross.data(), num, sigsq_, sigsq_mu_);
  return posterior_.ln_marginal();
}

bool SoftChain::accept(double ln_ratio) { return portable_log(rng_.uniform()) < ln_ratio; }

void SoftChain::gram_of(const std::vector<double>& weights, int num, std::vector<double>& gram) {
  gram.assign(static_cast<std::size_t>(num) * num, 0.0);
  if (soft_.prior_only) {
    return;
  }
  for (int a = 0; a < num; a++) {
    for (int b = 0; b <= a; b++) {
      gram[a + static_cast<std::size_t>(b) * num] = gram[b + static_cast<std::size_t>(a) * num] =
          kernels().dot(weights.data() + static_cast<std::size_t>(a) * n_, weights.data() + static_cast<std::size_t>(b) * n_, n_);
    }
  }
}

void SoftChain::cross_of(const std::vector<double>& weights, int num, std::vector<double>& cross) {
  cross.assign(num, 0.0);
  if (soft_.prior_only) {
    return;
  }
  for (int a = 0; a < num; a++) {
    cross[a] = kernels().dot(weights.data() + static_cast<std::size_t>(a) * n_, residuals_.data(), n_);
  }
}

void SoftChain::split_products(const SoftTree& tree, const double* whole, const std::vector<double>& gram, const std::vector<double>& cross, int a) {
  const int num = static_cast<int>(cross.size()), size = num + 1, last = num;
  new_gram_.assign(static_cast<std::size_t>(size) * size, 0.0);
  new_cross_.assign(size, 0.0);
  if (soft_.prior_only) {
    return;
  }
  const auto set = [&](int i, int j, double v) { new_gram_[i + static_cast<std::size_t>(j) * size] = new_gram_[j + static_cast<std::size_t>(i) * size] = v; };
  for (int i = 0; i < num; i++) {
    for (int j = 0; j <= i; j++) {
      set(i, j, gram[i + static_cast<std::size_t>(j) * num]);
    }
  }
  for (int k = 0; k < num; k++) {
    new_cross_[k] = cross[k];
    if (k != a) {
      const double l = kernels().dot(left_.data(), tree.weights.data() + static_cast<std::size_t>(slot_in_tree_[k]) * n_, n_);
      set(last, k, gram[a + static_cast<std::size_t>(k) * num] - l);
      set(a, k, l);
    }
  }
  const double total = gram[a + static_cast<std::size_t>(a) * num];
  const double left_left = kernels().dot(left_.data(), left_.data(), n_), left_whole = kernels().dot(left_.data(), whole, n_);
  set(a, a, left_left);
  set(last, a, left_whole - left_left);
  set(last, last, total - 2 * left_whole + left_left);
  const double l = kernels().dot(left_.data(), residuals_.data(), n_);
  new_cross_[a] = l;
  new_cross_[last] = cross[a] - l;
}

void SoftChain::merged_products(const std::vector<double>& gram, const std::vector<double>& cross, int num, int a, int b) {
  // the slots that stay, in their new order
  const int size = num - 1;
  slot_in_tree_.resize(size);
  for (int k = 0; k < size; k++) {
    slot_in_tree_[k] = k == b ? num - 1 : k;  // if b is the last slot, no k is b
  }
  const int merged = a == num - 1 ? b : a;  // where slot a goes
  new_gram_.assign(static_cast<std::size_t>(size) * size, 0.0);
  new_cross_.assign(size, 0.0);
  const auto old = [&](int i, int j) { return gram[i + static_cast<std::size_t>(j) * num]; };
  for (int i = 0; i < size; i++) {
    for (int j = 0; j < size; j++) {
      const int from = slot_in_tree_[i], to = slot_in_tree_[j];
      double v = old(from, to);
      if (i == merged && j == merged) {
        v += 2 * old(a, b) + old(b, b);
      } else if (i == merged) {
        v += old(b, to);
      } else if (j == merged) {
        v += old(from, b);
      }
      new_gram_[i + static_cast<std::size_t>(j) * size] = v;
    }
    new_cross_[i] = cross[slot_in_tree_[i]] + (i == merged ? cross[b] : 0);
  }
}

// From the prior: the predictor by the split probabilities, the cut uniform on what the splits above leave of the predictor's unit interval
void SoftChain::draw_rule(const SoftTree& tree, int node, int& attribute, double& cut) {
  const auto at = std::upper_bound(cumulative_.begin(), cumulative_.end() - 1, rng_.uniform() * cumulative_.back());
  attribute = predictors_[at - cumulative_.begin()];
  double low = 0, high = 1;
  for (int child = node, above = tree.nodes[node].parent; above >= 0; child = above, above = tree.nodes[above].parent) {
    const SoftNode& a = tree.nodes[above];
    if (a.split_attribute == attribute) {
      if (a.left == child) {
        high = std::min(high, a.cut);
      } else {
        low = std::max(low, a.cut);
      }
    }
  }
  cut = low + rng_.uniform() * (high - low);
}

void SoftChain::above_two_leaves(const SoftTree& tree, std::vector<int>& out) const {
  out.clear();
  order_.assign(1, 0);
  for (std::size_t at = 0; at < order_.size(); at++) {  // from the root, so that the order does not depend on where the nodes are stored
    const SoftNode& node = tree.nodes[order_[at]];
    if (node.is_leaf()) {
      continue;
    }
    if (tree.nodes[node.left].is_leaf() && tree.nodes[node.right].is_leaf()) {
      out.push_back(order_[at]);
    }
    order_.push_back(node.left);
    order_.push_back(node.right);
  }
}

// log of the prior ratio of a tree whose leaf at this depth is split to the tree without the split, but for the rule
double SoftChain::ln_structure_grow(int depth) const {
  const auto split = [this](int d) { return s_.alpha / portable_pow(1.0 + d, s_.beta); };
  return portable_log(split(depth)) + 2 * portable_log(1 - split(depth + 1)) - portable_log(1 - split(depth));
}

int SoftChain::new_node(SoftTree& tree) {
  if (tree.free_nodes.empty()) {
    tree.nodes.emplace_back();
    return static_cast<int>(tree.nodes.size()) - 1;
  }
  const int at = tree.free_nodes.back();
  tree.free_nodes.pop_back();
  tree.nodes[at] = SoftNode();
  return at;
}

bool SoftChain::grow(SoftTree& tree) {
  const int num = tree.num_leaves();
  const int slot = static_cast<int>(rng_.uniform() * num), at = tree.leaf_at[slot];
  const SoftNode leaf = tree.nodes[at];
  int attribute;
  double cut;
  draw_rule(tree, at, attribute, cut);
  const double* whole = tree.weights.data() + static_cast<std::size_t>(slot) * n_;
  split_weights(whole, column(attribute), cut, tree.bandwidth, n_, left_.data(), right_.data());
  slot_in_tree_.resize(num);
  std::iota(slot_in_tree_.begin(), slot_in_tree_.end(), 0);
  split_products(tree, whole, tree.gram, cross_, slot);

  // the splits above two leaves once this leaf is split: one more, unless its parent was one
  above_two_leaves(tree, list_);
  const bool parent_was = leaf.parent >= 0 && tree.nodes[tree.nodes[leaf.parent].left].is_leaf() && tree.nodes[tree.nodes[leaf.parent].right].is_leaf();
  const double num_prunable = static_cast<double>(list_.size()) + (parent_was ? 0 : 1);
  const double ln_transition = portable_log(s_.prob_prune) - (num == 1 ? 0 : portable_log(s_.prob_grow)) + portable_log(num) - portable_log(num_prunable);
  const double ln_old = ln_marginal(tree.gram, cross_, num), ln_new = ln_marginal(new_gram_, new_cross_, num + 1);
  // the rule comes from its prior, so that the density of the proposal cancels it
  if (!accept(ln_transition + ln_structure_grow(leaf.depth) + ln_new - ln_old)) {
    return false;
  }
  const int l = new_node(tree), r = new_node(tree);
  tree.nodes[at].split_attribute = attribute;
  tree.nodes[at].cut = cut;
  tree.nodes[at].left = l;
  tree.nodes[at].right = r;
  tree.nodes[l].parent = tree.nodes[r].parent = at;
  tree.nodes[l].depth = tree.nodes[r].depth = leaf.depth + 1;
  tree.nodes[l].slot = slot;
  tree.nodes[r].slot = num;
  tree.leaf_at[slot] = l;
  tree.leaf_at.push_back(r);
  std::copy(left_.begin(), left_.end(), tree.weights.begin() + static_cast<std::ptrdiff_t>(slot) * n_);
  tree.weights.insert(tree.weights.end(), right_.begin(), right_.end());
  tree.gram.swap(new_gram_);
  cross_.swap(new_cross_);
  return true;
}

bool SoftChain::prune(SoftTree& tree) {
  const int num = tree.num_leaves();
  above_two_leaves(tree, list_);
  const int at = list_[static_cast<int>(rng_.uniform() * list_.size())];
  const SoftNode node = tree.nodes[at];
  const int a = tree.nodes[node.left].slot, b = tree.nodes[node.right].slot;
  merged_products(tree.gram, cross_, num, a, b);
  const double ln_transition = (num == 2 ? 0 : portable_log(s_.prob_grow)) - portable_log(s_.prob_prune) + portable_log(static_cast<double>(list_.size())) -
                               portable_log(num - 1.0);
  const double ln_old = ln_marginal(tree.gram, cross_, num), ln_new = ln_marginal(new_gram_, new_cross_, num - 1);
  if (!accept(ln_transition - ln_structure_grow(node.depth) + ln_new - ln_old)) {
    return false;
  }
  double* w = tree.weights.data();
  for (int i = 0; i < n_; i++) {
    w[static_cast<std::size_t>(a) * n_ + i] += w[static_cast<std::size_t>(b) * n_ + i];
  }
  tree.free_nodes.push_back(node.left);
  tree.free_nodes.push_back(node.right);
  tree.nodes[at].split_attribute = tree.nodes[at].left = tree.nodes[at].right = -1;
  tree.nodes[at].slot = a;
  tree.leaf_at[a] = at;
  const int last = num - 1;
  if (b != last) {  // the last column moves into the free one
    std::copy(w + static_cast<std::size_t>(last) * n_, w + static_cast<std::size_t>(num) * n_, w + static_cast<std::size_t>(b) * n_);
    tree.leaf_at[b] = tree.leaf_at[last];
    tree.nodes[tree.leaf_at[b]].slot = b;
  }
  tree.leaf_at.pop_back();
  tree.weights.resize(static_cast<std::size_t>(last) * n_);
  tree.gram.swap(new_gram_);
  cross_.swap(new_cross_);
  return true;
}

// A new rule for a split above two leaves, from its prior: only the likelihood is in the ratio
bool SoftChain::change(SoftTree& tree) {
  const int num = tree.num_leaves();
  above_two_leaves(tree, list_);
  const int at = list_[static_cast<int>(rng_.uniform() * list_.size())];
  const SoftNode node = tree.nodes[at];
  const int a = tree.nodes[node.left].slot, b = tree.nodes[node.right].slot;
  int attribute;
  double cut;
  draw_rule(tree, at, attribute, cut);
  const double* w = tree.weights.data();
  for (int i = 0; i < n_; i++) {
    whole_[i] = w[static_cast<std::size_t>(a) * n_ + i] + w[static_cast<std::size_t>(b) * n_ + i];
  }
  split_weights(whole_.data(), column(attribute), cut, tree.bandwidth, n_, left_.data(), right_.data());
  const double ln_old = ln_marginal(tree.gram, cross_, num);
  merged_products(tree.gram, cross_, num, a, b);
  merged_gram_.swap(new_gram_);
  merged_cross_.swap(new_cross_);
  const int merged = a == num - 1 ? b : a;
  split_products(tree, whole_.data(), merged_gram_, merged_cross_, merged);
  if (!accept(ln_marginal(new_gram_, new_cross_, num) - ln_old)) {
    return false;
  }
  // new slot k holds old slot slot_in_tree_[k], but for the two changed leaves
  std::vector<double>& moved = new_weights_;
  moved.resize(static_cast<std::size_t>(num) * n_);
  order_.assign(num, 0);
  for (int k = 0; k < num - 1; k++) {
    if (k == merged) {
      std::copy(left_.begin(), left_.end(), moved.begin() + static_cast<std::ptrdiff_t>(k) * n_);
      order_[k] = node.left;
    } else {
      const std::ptrdiff_t from = static_cast<std::ptrdiff_t>(slot_in_tree_[k]) * n_;
      std::copy(tree.weights.begin() + from, tree.weights.begin() + from + n_, moved.begin() + static_cast<std::ptrdiff_t>(k) * n_);
      order_[k] = tree.leaf_at[slot_in_tree_[k]];
    }
  }
  std::copy(right_.begin(), right_.end(), moved.begin() + static_cast<std::ptrdiff_t>(num - 1) * n_);
  order_[num - 1] = node.right;
  tree.leaf_at = order_;
  for (int k = 0; k < num; k++) {
    tree.nodes[tree.leaf_at[k]].slot = k;
  }
  tree.weights.swap(moved);
  tree.nodes[at].split_attribute = attribute;
  tree.nodes[at].cut = cut;
  tree.gram.swap(new_gram_);
  cross_.swap(new_cross_);
  return true;
}

void SoftChain::weigh(const SoftTree& tree, double bandwidth, std::vector<double>& weights) {
  const int num = tree.num_leaves();
  weights.resize(static_cast<std::size_t>(num) * n_);
  const auto column_of = [&](int slot) { return weights.data() + static_cast<std::size_t>(slot) * n_; };
  // depth first; the weights of a node wait in the column of its leftmost leaf, those of the right daughter move to that of its own leftmost leaf
  const auto leftmost = [&](int at) {
    while (!tree.nodes[at].is_leaf()) {
      at = tree.nodes[at].left;
    }
    return tree.nodes[at].slot;
  };
  std::fill_n(column_of(leftmost(0)), n_, 1.0);
  order_.assign(1, 0);
  while (!order_.empty()) {
    const SoftNode& node = tree.nodes[order_.back()];
    order_.pop_back();
    if (node.is_leaf()) {
      continue;
    }
    double* own = column_of(leftmost(node.left));
    split_weights(own, column(node.split_attribute), node.cut, bandwidth, n_, own, column_of(leftmost(node.right)));
    order_.push_back(node.right);
    order_.push_back(node.left);
  }
}

// A step of a random walk on log(bandwidth). A stump does not depend on its bandwidth, which is then drawn from its prior
void SoftChain::sample_bandwidth(SoftTree& tree) {
  const int num = tree.num_leaves();
  if (num == 1) {
    tree.bandwidth = soft_.bandwidth_mean * rng_.exponential() + SMALLEST_BANDWIDTH;
    return;
  }
  bandwidths_proposed++;
  const double step = SD_LN_BANDWIDTH * rng_.gaussian(), proposed = tree.bandwidth * portable_exp(step);
  if (proposed < SMALLEST_BANDWIDTH) {
    return;
  }
  const double ln_old = ln_marginal(tree.gram, cross_, num);
  weigh(tree, proposed, new_weights_);
  gram_of(new_weights_, num, new_gram_);
  cross_of(new_weights_, num, new_cross_);
  // the exponential prior, and the Jacobian of the logarithm
  if (accept(ln_marginal(new_gram_, new_cross_, num) - ln_old - (proposed - tree.bandwidth) / soft_.bandwidth_mean + step)) {
    bandwidths_accepted++;
    tree.bandwidth = proposed;
    tree.weights.swap(new_weights_);
    tree.gram.swap(new_gram_);
    cross_.swap(new_cross_);
  }
}

void SoftChain::sample_sigsq() {
  if (std::isnan(soft_.fixed_sigsq)) {
    const double sse = kernels().sum_of_squares(residuals_.data(), n_);
    sigsq_ = rng_.inverse_gamma((s_.nu + n_) / 2, 2 / (sse + s_.nu * lambda_));
  }
  sigsqs[iteration_] = sigsq_;
}

// As Chain::sample_leaf_variance for regression
void SoftChain::sample_leaf_variance() {
  double squares = 0;
  int num = 0;
  for (const SoftTree& tree : trees_) {
    for (const double v : tree.mu) {
      squares += v * v;
    }
    num += tree.num_leaves();
  }
  sigsq_mu_ = rng_.inverse_gamma(s_.leaf_var_shape + 0.5 * num, 1 / (leaf_var_rate_ + 0.5 * squares));
  ks[iteration_] = HALF_RANGE / std::sqrt(sigsq_mu_ * s_.num_trees);
}

void SoftChain::keep() {
  if (num_kept_so_far_ >= num_kept_ || iteration_ < s_.num_burn_in || (iteration_ - s_.num_burn_in) % s_.thin != s_.thin - 1) {
    return;
  }
  num_kept_so_far_++;
  for (const SoftTree& tree : trees_) {
    order_.assign(1, 0);
    for (std::size_t at = 0; at < order_.size(); at++) {
      const SoftNode& node = tree.nodes[order_[at]];
      kept.split_attribute.push_back(node.split_attribute);
      kept.value.push_back(node.is_leaf() ? tree.mu[node.slot] : node.cut);
      kept.left_child.push_back(node.is_leaf() ? -1 : static_cast<int>(order_.size()));
      if (!node.is_leaf()) {
        order_.push_back(node.left);
        order_.push_back(node.right);
      }
    }
    if (kept.value.size() > static_cast<std::size_t>(std::numeric_limits<int>::max())) {
      throw std::runtime_error("the trees of this model have too many nodes: keep fewer samples or use fewer trees");
    }
    kept.tree_start.push_back(static_cast<int>(kept.value.size()));
    kept.bandwidth.push_back(tree.bandwidth);
  }
  if (in_sample_) {
    for (int i = 0; i < n_; i++) {
      in_sample_sums[i] += y_->y_trans[i] - residuals_[i];
    }
  }
  if (s_.sparse) {
    double below = 0;
    for (std::size_t i = 0; i < predictors_.size(); i++) {
      split_prob_sums[predictors_[i]] += (cumulative_[i] - below) / cumulative_.back();
      below = cumulative_[i];
    }
  }
}

void SoftChain::set_split_probs(const std::vector<double>& probs) {
  cumulative_.resize(predictors_.size());
  double total = 0;
  for (std::size_t i = 0; i < predictors_.size(); i++) {
    total += probs[predictors_[i]];
    cumulative_[i] = total;
  }
}

// The prior of Chain::start_sparse_prior: the split probabilities are Dirichlet(theta base), theta / (theta + number of predictors) ~ Beta(1/2, 1) on a grid
void SoftChain::start_sparse_prior() {
  const std::size_t num = predictors_.size();
  base_.assign(num, 1.0);
  for (std::size_t i = 0; i < num && !s_.cov_split_prior.empty(); i++) {
    base_[i] = s_.cov_split_prior[predictors_[i]];
  }
  const double total = std::accumulate(base_.begin(), base_.end(), 0.0);
  std::vector<double> probs(p_, 0.0);
  for (std::size_t i = 0; i < num; i++) {
    base_[i] = std::max(base_[i] / total, 1e-12);
    probs[predictors_[i]] = base_[i];
  }
  ln_prior_of_theta_.assign(GRID_OF_THETA, 0.0);
  for (int g = 0; g < GRID_OF_THETA; g++) {
    const double theta = theta_of(g, static_cast<double>(num));
    double ln = -0.5 * portable_log((g + 1.0) / (GRID_OF_THETA + 1)) + log_gamma(theta);
    double last = NaN, ln_gamma_of_last = 0;
    for (const double b : base_) {
      if (b != last) {
        last = b;
        ln_gamma_of_last = log_gamma(theta * b);
      }
      ln -= ln_gamma_of_last;
    }
    ln_prior_of_theta_[g] = ln;
  }
  split_prob_sums.assign(p_, 0.0);
  concentrations.assign(static_cast<std::size_t>(num_iterations_) + 1, static_cast<double>(num));
  set_split_probs(probs);
}

// The split probabilities given the trees. Unlike in an ordinary tree every predictor can split every node, so the splits are all there is to count
void SoftChain::sample_split_probs() {
  const std::size_t num = predictors_.size();
  if (iteration_ <= s_.num_burn_in / 2 || num == 0) {  // as in the ordinary sampler: the trees find the predictors that matter first
    return;
  }
  std::vector<int> counts(p_, 0);
  for (const SoftTree& tree : trees_) {
    order_.assign(1, 0);
    while (!order_.empty()) {
      const SoftNode& node = tree.nodes[order_.back()];
      order_.pop_back();
      if (!node.is_leaf()) {
        counts[node.split_attribute]++;
        order_.push_back(node.left);
        order_.push_back(node.right);
      }
    }
  }
  const double theta = concentrations[iteration_ - 1];
  std::vector<double> lns(num);
  double largest = -INF;
  for (std::size_t i = 0; i < num; i++) {
    lns[i] = rng_.ln_gamma(theta * base_[i] + counts[predictors_[i]]);
    largest = std::max(largest, lns[i]);
  }
  double total = 0;
  for (const double v : lns) {
    total += portable_exp(v - largest);
  }
  const double ln_total = largest + portable_log(total);
  std::vector<double> probs(p_, 0.0);
  double mean_ln = 0;
  for (std::size_t i = 0; i < num; i++) {
    mean_ln += base_[i] * (lns[i] - ln_total);
    probs[predictors_[i]] = portable_exp(lns[i] - ln_total);
  }
  set_split_probs(probs);
  std::vector<double> density(GRID_OF_THETA);
  largest = -INF;
  for (int g = 0; g < GRID_OF_THETA; g++) {
    density[g] = ln_prior_of_theta_[g] + theta_of(g, static_cast<double>(num)) * mean_ln;
    largest = std::max(largest, density[g]);
  }
  total = 0;
  for (double& d : density) {
    d = portable_exp(d - largest);
    total += d;
  }
  double rest = rng_.uniform() * total;
  int g = 0;
  while (g + 1 < GRID_OF_THETA && rest >= density[g]) {
    rest -= density[g++];
  }
  concentrations[iteration_] = theta_of(g, static_cast<double>(num));
}

// ---------------------------------------------------------------------------------------------------------------------
// Models

SoftModelResult build_soft_model(const ModelSpec& given, const SoftSettings& soft, const double* x, int n, int p, std::vector<double> y, bool in_sample,
                                 int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                                 const std::atomic<bool>* stop, ModelSpec* built) {
  ModelSpec spec = given;
  const Settings& s = spec.settings;
  check_soft(s, soft);
  if (static_cast<int>(y.size()) != n) {
    throw std::invalid_argument("the response and the predictors have different numbers of records");
  }
  if (!s.cov_split_prior.empty() && static_cast<int>(s.cov_split_prior.size()) != p) {
    throw std::invalid_argument("the covariate prior must have one weight per predictor");
  }
  if (!spec.has_seed) {
    spec.seed = fresh_seed();
  }
  SoftModelResult out;
  out.forest.num_trees = s.num_trees;
  out.forest.unit = UnitScale(x, n, p, soft.quantile_scale);
  auto u = std::make_shared<std::vector<double>>(static_cast<std::size_t>(n) * p);
  std::vector<int> predictors;
  for (int j = 0; j < p; j++) {
    check_for_interrupt();
    if (!out.forest.unit.knots[j].empty()) {
      predictors.push_back(j);
    }
    for (std::size_t i = static_cast<std::size_t>(j) * n, end = i + n; i < end; i++) {
      (*u)[i] = out.forest.unit.at(j, x[i]);
    }
  }
  const auto response = std::make_shared<const Response>(std::move(y), s);
  out.scale = response->scale;

  class SoftJob : public Job {
   public:
    SoftJob(std::unique_ptr<SoftChain>& result, std::unique_ptr<SoftChain> chain) : result_(result), chain_(std::move(chain)) {}
    bool advance() override {
      if (chain_->advance()) {
        return true;
      }
      iterations_ = chain_->iteration();
      result_ = std::move(chain_);
      return false;
    }
    int progress() const override { return chain_ ? chain_->iteration() : iterations_; }
    void end_at(int iteration, int num_kept) override { chain_->end_at(iteration, num_kept); }

   private:
    std::unique_ptr<SoftChain>& result_;
    std::unique_ptr<SoftChain> chain_;
    int iterations_ = 0;
  };
  std::vector<std::unique_ptr<SoftChain>> chains(spec.num_chains);
  const EarlyEnd end = run_chains(
      spec, num_threads,
      [&](int c) -> std::unique_ptr<Job> {
        return std::make_unique<SoftJob>(chains[c], std::make_unique<SoftChain>(u, predictors, response, n, p, s, soft, spec.num_iterations(), spec.num_kept(c),
                                                                                in_sample, Rng(spec.seed, c)));
      },
      between_slices, stop);
  spec.num_chains = end.built.num_chains;
  spec.num_samples = end.built.num_samples;
  tell_built(built, given, end);
  if (spec.num_samples == 0) {
    return {};
  }

  // pools the chains, in their order
  const auto append = [](auto& to, const auto& from) { to.insert(to.end(), from.begin(), from.end()); };
  std::vector<double> sums(in_sample ? n : 0, 0.0);
  long long proposed = 0, accepted = 0;
  const std::size_t rows = static_cast<std::size_t>(spec.num_iterations()) + 1;
  for (int c = 0; c < spec.num_chains; c++) {
    SoftChain& chain = *chains[end.chains[c]];
    for (std::vector<double>* v : {&chain.sigsqs, &chain.ks, &chain.concentrations}) {
      keep_rows(*v, rows);
    }
    keep_rows(chain.num_leaves, rows);
    keep_rows(chain.mh_record, rows, s.num_trees);
    SoftForest& f = out.forest;
    if (f.value.size() + chain.kept.value.size() > static_cast<std::size_t>(std::numeric_limits<int>::max())) {
      throw std::runtime_error("the trees of this model have too many nodes: keep fewer samples or use fewer trees");
    }
    const int shift = static_cast<int>(f.value.size());
    for (std::size_t k = 1; k < chain.kept.tree_start.size(); k++) {
      f.tree_start.push_back(chain.kept.tree_start[k] + shift);
    }
    append(f.split_attribute, chain.kept.split_attribute);
    append(f.value, chain.kept.value);
    append(f.left_child, chain.kept.left_child);
    append(f.bandwidth, chain.kept.bandwidth);
    for (const double v : chain.sigsqs) {
      out.sigsqs.push_back(response->sigsq_to_response(v));
    }
    for (int j = 0; j < spec.num_kept(c); j++) {
      out.kept_sigsqs.push_back(response->sigsq_to_response(chain.sigsqs[spec.kept_iteration(j)]));
    }
    append(out.ks, chain.ks);
    append(out.concentrations, chain.concentrations);
    append(out.num_leaves, chain.num_leaves);
    append(out.mh_record, chain.mh_record);
    out.split_probs.resize(chain.split_prob_sums.size(), 0.0);
    for (std::size_t j = 0; j < chain.split_prob_sums.size(); j++) {
      out.split_probs[j] += chain.split_prob_sums[j] / spec.num_samples;
    }
    for (std::size_t i = 0; i < sums.size(); i++) {
      sums[i] += chain.in_sample_sums[i];
    }
    proposed += chain.bandwidths_proposed;
    accepted += chain.bandwidths_accepted;
    chains[end.chains[c]].reset();
  }
  if (proposed > 0) {
    out.bandwidth_acceptance = static_cast<double>(accepted) / static_cast<double>(proposed);
  }
  for (const double v : sums) {
    out.in_sample_mean.push_back(out.scale.to_response(v / spec.num_samples));
  }
  return out;
}

// ---------------------------------------------------------------------------------------------------------------------
// Predictions

void SoftForest::validate() const {
  const auto require = [](bool ok) {
    if (!ok) {
      throw std::invalid_argument("the trees of this model are damaged");
    }
  };
  require(num_trees >= 1 && !bandwidth.empty() && bandwidth.size() % num_trees == 0 && tree_start.size() == bandwidth.size() + 1);
  require(split_attribute.size() == value.size() && left_child.size() == value.size() && unit.levels.size() == unit.knots.size());
  require(tree_start.front() == 0 && static_cast<std::size_t>(tree_start.back()) == value.size());
  for (std::size_t j = 0; j < unit.knots.size(); j++) {
    require(unit.knots[j].size() == unit.levels[j].size() && unit.knots[j].size() != 1);
    require(std::is_sorted(unit.knots[j].begin(), unit.knots[j].end()));
  }
  for (std::size_t k = 0; k < bandwidth.size(); k++) {
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
    const int first = tree_start[k], num = tree_start[k + 1] - first;
    require(num >= 1 && num % 2 == 1 && bandwidth[k] > 0);
    int next = 1;  // where the next daughters must be
    for (int i = 0; i < num; i++) {
      const int attribute = split_attribute[first + i];
      if (attribute >= 0) {
        require(attribute < unit.p() && left_child[first + i] == next && next + 1 < num);
        next += 2;
      }
      require(next > i + 1 || i + 1 == num);
    }
    require(next == num);
  }
}

void predict_soft(const SoftForest& f, const ResponseScale& scale, const double* x, int n, int num_threads, double* draws, double* mean) {
  f.validate();
  const int num_samples = f.num_samples(), num_trees = f.num_trees, p = f.unit.p();
  int most_nodes = 1;
  for (std::size_t k = 0; k + 1 < f.tree_start.size(); k++) {
    most_nodes = std::max(most_nodes, f.tree_start[k + 1] - f.tree_start[k]);
  }
  parallel_blocks((n - 1) / ROWS_AT_ONCE + 1, num_threads, [&]() {
    std::vector<double> u(static_cast<std::size_t>(ROWS_AT_ONCE) * p), weights(static_cast<std::size_t>(ROWS_AT_ONCE) * most_nodes), sums(ROWS_AT_ONCE);
    return [&, u = std::move(u), weights = std::move(weights), sums = std::move(sums)](int block) mutable {
      const int first = block * ROWS_AT_ONCE, num = std::min(ROWS_AT_ONCE, n - first);
      for (int j = 0; j < p; j++) {
        for (int i = 0; i < num; i++) {
          const double v = x[static_cast<std::size_t>(j) * n + first + i];
          if (std::isnan(v)) {
            throw std::invalid_argument("soft splits do not support missing values in the predictors");
          }
          u[static_cast<std::size_t>(j) * ROWS_AT_ONCE + i] = f.unit.at(j, v);
        }
      }
      std::vector<double> total(num, 0.0);
      for (int g = 0; g < num_samples; g++) {
        std::fill_n(sums.begin(), num, 0.0);
        for (int m = 0; m < num_trees; m++) {
          const std::size_t k = static_cast<std::size_t>(g) * num_trees + m;
          const int start = f.tree_start[k], nodes = f.tree_start[k + 1] - start;
          std::fill_n(weights.begin(), num, 1.0);
          for (int at = 0; at < nodes; at++) {
            const double* w = weights.data() + static_cast<std::size_t>(at) * ROWS_AT_ONCE;
            const int attribute = f.split_attribute[start + at];
            const double value = f.value[start + at];
            if (attribute < 0) {
              for (int i = 0; i < num; i++) {
                sums[i] += value * w[i];
              }
            } else {
              double* left = weights.data() + static_cast<std::size_t>(f.left_child[start + at]) * ROWS_AT_ONCE;
              split_weights(w, u.data() + static_cast<std::size_t>(attribute) * ROWS_AT_ONCE, value, f.bandwidth[k], num, left, left + ROWS_AT_ONCE);
            }
          }
        }
        for (int i = 0; i < num; i++) {
          total[i] += sums[i];
          if (draws != nullptr) {
            draws[static_cast<std::size_t>(g) * n + first + i] = scale.to_response(sums[i]);
          }
        }
      }
      for (int i = 0; i < num && mean != nullptr; i++) {
        mean[first + i] = scale.to_response(total[i] / num_samples);
      }
    };
  });
}

}  // namespace soft
}  // namespace bart
