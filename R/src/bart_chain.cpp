#include "bart_core.h"
#include "bart_chain.h"

#include "bart_augment.h"
#include "bart_elementary.h"
#include "bart_kernels.h"
#include "bart_math.h"

#include <algorithm>
#include <numeric>

namespace bart {

namespace {

const int MIN_RECORDS_TO_CACHE_COUNTS = 32;  // smaller nodes are cheaper to tabulate again
const int MAX_COUNT_SLOTS = 16;
const int DRAWS_WITHOUT_LIST = 8;
const double RESPONSE_HALF_RANGE = 0.5;
// From here on the sums over the leaves are made while the residuals are computed. With fewer records, whose residuals stay in the cache, it is faster to sum
// only those that are needed, through the lists of records (7% at 1,000 to 10,000 records; 5% slower at 50,000).
const int MIN_RECORDS_TO_SUM_IN_PASS = 30000;
// Chain::advance updates trees until it went over this many records, so that threads that stop together do not wait long for each other
const int RECORDS_PER_STEP = 100000;
const int SPLIT_VALUES_IN_WARM_START = 100;  // at most about twice as many are scored per predictor and node
const double MAX_LN_GAMMAS = 1 << 20;   // the log Gammas of sums of counts up to this are kept once computed
const double FAR_FROM_ANY_DRAW = 1e50;  // a sigma^2 (on the scale of the trees) or k to start from is refused beyond this and its inverse: its squares and products could overflow
const int RECORDS_AT_ONCE = 1024;  // their residuals fit in the fastest cache; a multiple of 16, the step of the kernels

}  // namespace

Response::Response(std::vector<double> y_, const Settings& s) : y(std::move(y_)), sample_var_y(s.sample_var_y) {
  const int n = static_cast<int>(y.size());
  scale.classification = s.classification;
  y_trans.assign(n, 0.0);
  if (s.classification) {
    for (double v : y) {
      if (v != 0 && v != 1) {
        throw std::invalid_argument("a classification response must be 0 or 1");
      }
    }
    return;
  }
  for (double v : y) {
    if (!std::isfinite(v)) {
      throw std::invalid_argument("the response has missing or infinite values");
    }
  }
  scale.y_min = *std::min_element(y.begin(), y.end());
  scale.y_max = *std::max_element(y.begin(), y.end());
  if (!(scale.y_max > scale.y_min)) {
    throw std::invalid_argument("the response is constant");
  }
  if (scale.y_max > 1e300 || scale.y_min < -1e300) {  // the fits go a bit beyond the range of the response
    throw std::invalid_argument("the response has values that are too large");
  }
  for (int i = 0; i < n; i++) {
    y_trans[i] = (y[i] - scale.y_min) / (scale.y_max - scale.y_min) - RESPONSE_HALF_RANGE;
  }
  if (std::isnan(sample_var_y)) {
    sample_var_y = sample_variance(y_trans.data(), n);
  }
  if (!std::isnan(s.centered_quantile)) {  // the scale takes the shift too, so whatever converts sums of trees with it is right
    std::vector<double> values = y_trans;
    const double shift = quantile_type7(values, s.centered_quantile), range = scale.y_max - scale.y_min;
    for (double& v : y_trans) {
      v -= shift;
    }
    scale.y_min += shift * range;
    scale.y_max += shift * range;
  }
  // a linear model that fits exactly gives 0, with which the prior would hold sigma^2 at 0
  sample_var_y = std::max(sample_var_y, 1e-30);
}

Chain::Chain(std::shared_ptr<const Predictors> x, std::shared_ptr<const Response> y, const Settings& s,
             int num_iterations, int num_kept, const Rng& rng)
    : x_(std::move(x)), y_(std::move(y)), s_(s), n_(x_->n()), num_iterations_(num_iterations), num_kept_(num_kept),
      rng_(rng), y_trans_(y_->y_trans), tabulator_(*x_) {
  if (static_cast<int>(y_->y.size()) != n_) {
    throw std::invalid_argument("the response and the predictors have different numbers of records");
  }
  if (!s_.cov_split_prior.empty() && static_cast<int>(s_.cov_split_prior.size()) != x_->p()) {
    throw std::invalid_argument("the covariate prior must have one weight per predictor");
  }
  const double leaf_sd = (s_.classification ? 3 : RESPONSE_HALF_RANGE) / (s_.k * std::sqrt(static_cast<double>(s_.num_trees)));
  sigsq_mu_ = leaf_sd * leaf_sd;
  if (!s_.classification) {
    // for a tiny nu or a q close to 1 the quantile underflows, which makes the prior of sigma^2 degenerate
    if (!(s_.chisq_quantile >= std::numeric_limits<double>::min()) || std::isinf(s_.chisq_quantile)) {
      throw std::invalid_argument("cannot compute the sigsq prior from nu = " + std::to_string(s_.nu) +
                                  " and this q: the 1 - q quantile of the chi-squared distribution with nu degrees of "
                                  "freedom is numerically zero. Use a larger nu or a smaller q.");
    }
    lambda_ = s_.chisq_quantile / s_.nu * y_->sample_var_y;
  }

  leaf_var_rate_ = s_.leaf_var_rate;
  if (s_.sample_k && std::isnan(leaf_var_rate_)) {
    // regression: stochtree's rate, Var(y) / (2 m). Classification (since 2.3.0): the prior mean of the leaf variance is the one that k sets,
    // (shape - 1) times it as the rate (4.5 / m at k = 2). stochtree's 1 / m centred it near k = 4.2 and shrank too much where the signal is
    // weak among many predictors: credible intervals of P(y = 1 | x) covered 0.86 at p = 300, n = 250 (calibration study, changes/v2.3.0b-fixes.md)
    leaf_var_rate_ = s_.classification ? (s_.leaf_var_shape - 1) * sigsq_mu_ : 0.5 * sample_variance(y_trans_.data(), n_) / s_.num_trees;
  }
  if (s_.log_variance_leaves) {
    if (!(s_.variance_leaf_shape > 0 && s_.variance_leaf_rate > 0) || std::isinf(s_.variance_leaf_shape) || std::isinf(s_.variance_leaf_rate)) {
      throw std::invalid_argument("the prior of the variance leaves needs a positive shape and rate");
    }
    if (s_.classification || s_.num_warm_start > 0 || s_.sample_k) {
      throw std::invalid_argument("variance leaves cannot be combined with classification, a warm start or sample_k");
    }
    custom_ = true;
    fixed_sigsq_ = true;
    ln_variance_leaf_prior_ = s_.variance_leaf_shape * portable_log(s_.variance_leaf_rate) - log_gamma(s_.variance_leaf_shape);
  }
  if (s_.log_rate_leaves) {
    if (!(s_.variance_leaf_shape > 0 && s_.variance_leaf_rate > 0) || std::isinf(s_.variance_leaf_shape) || std::isinf(s_.variance_leaf_rate)) {
      throw std::invalid_argument("the prior of the rate leaves needs a positive shape and rate");
    }
    if (s_.log_variance_leaves || s_.num_warm_start > 0 || s_.sample_k || s_.dispersed_starts) {
      throw std::invalid_argument("rate leaves cannot be combined with variance leaves, a warm start, sample_k or dispersed starts");
    }
    custom_ = true;
    fixed_sigsq_ = true;
    ln_variance_leaf_prior_ = s_.variance_leaf_shape * portable_log(s_.variance_leaf_rate) - log_gamma(s_.variance_leaf_shape);
  }

  // leaves, predictors and split values are counted, and none exceeds n, p or num_cuts
  ln_counts_.resize(static_cast<std::size_t>(std::max({n_, x_->p(), s_.num_cuts})) + 2);
  for (std::size_t i = 0; i < ln_counts_.size(); i++) {
    ln_counts_[i] = portable_log(static_cast<double>(i));
  }
  ln_grow_ = portable_log(s_.prob_grow);
  ln_prune_ = portable_log(s_.prob_prune);
  ln_one_minus_split_prob_.resize(102);
  for (int d = 0; d < 102; d++) {
    ln_one_minus_split_prob_[d] = portable_log(1 - s_.alpha / portable_pow(1.0 + d, s_.beta));
  }
  depth_prior_.resize(101);
  for (int d = 0; d <= 100; d++) {
    depth_prior_[d] = portable_log(s_.alpha) + 2 * portable_log(1 - s_.alpha / portable_pow(2.0 + d, s_.beta)) -
                      portable_log(portable_pow(1.0 + d, s_.beta) - s_.alpha);
  }
  every_pair_can_split_ = x_->any_without_ties() && s_.interaction_groups.empty();

  if (!s_.interaction_groups.empty()) {
    constrained_.assign(x_->p(), 0);
    allowed_.assign(x_->p(), 0);
    for (const std::vector<int>& group : s_.interaction_groups) {
      std::vector<char> members(x_->p(), 0);
      for (int j : group) {
        if (j < 0 || j >= x_->p()) {
          throw std::invalid_argument("an interaction constraint names a predictor that does not exist");
        }
        members[j] = constrained_[j] = 1;
      }
      in_group_.push_back(std::move(members));
    }
  }

  trees_.resize(s_.num_trees);
  residuals_ = y_trans_;
  scratch_left_.resize(n_);
  scratch_right_.resize(n_);
  scratch_y_left_.resize(n_);
  scratch_y_right_.resize(n_);
  sigsqs_.assign(static_cast<std::size_t>(num_iterations_) + 1, 1.0);
  num_leaves_.assign(static_cast<std::size_t>(num_iterations_) + 1, 0);
  if (s_.sample_k) {
    ks_.assign(static_cast<std::size_t>(num_iterations_) + 1, s_.k);
  }
  mh_record_.assign((static_cast<std::size_t>(num_iterations_) + 1) * s_.num_trees, 0);
  if (s_.log_variance_leaves || s_.log_rate_leaves) {
    exps_.resize(n_);
    ln_gammas_.assign(static_cast<std::size_t>(n_) + 1, NaN);
  }
}

Chain::~Chain() = default;

void Chain::accumulate_in_sample() {
  in_sample_ = true;
  in_sample_hi_.assign(n_, 0.0);
  in_sample_lo_.assign(n_, 0.0);
}

// ---------------------------------------------------------------------------------------------------------------------
// The sweep over the trees

bool Chain::iterate() {
  while (advance() && next_tree_ > 0) {
  }
  return !done();
}

bool Chain::advance() {
  if (done()) {
    return false;
  }
  if (next_tree_ == 0) {
    iteration_++;
  }
  if (iteration_ == 0) {
    setup();
    node_list_.clear();
    for (const Tree& tree : trees_) {
      leaves(tree.root, node_list_);
    }
    num_leaves_[0] = static_cast<int>(node_list_.size());
    keep_if_wanted();
    if (extension_) {
      extension_->start(*this);
    }
    return !done();
  }
  if (next_tree_ == 0) {
    if (extension_) {
      extension_->before_trees(*this);
    } else if (s_.classification) {
      sample_latent_responses();
    }
  }
  const int until = static_cast<int>(std::min<std::int64_t>(s_.num_trees, next_tree_ + 1 + RECORDS_PER_STEP / n_));
  for (int m = next_tree_; m < until; m++) {
    sample_tree(m);
    Tree& tree = trees_[m];
    sample_leaf_values(tree, tree.root);
  }
  next_tree_ = until % s_.num_trees;
  if (next_tree_ > 0) {
    return true;
  }
  keep_if_wanted();
  if (extension_) {
    extension_->after_trees(*this);
  }
  if (s_.sparse) {
    sample_split_probabilities();
  }
  if (s_.sample_k) {
    sample_leaf_variance();
  }
  if (!s_.classification) {
    if (fixed_sigsq_) {
      sigsqs_[iteration_] = std::isnan(reported_sigsq_) ? sigsq_ : reported_sigsq_;
    } else {
      sample_sigsq();
    }
  }
  return !done();
}

void Chain::setup() {
  sigsq_ = s_.classification ? 1 : rng_.inverse_gamma(s_.nu / 2, 2 / (s_.nu * lambda_));
  if (fixed_sigsq_) {
    sigsq_ = fixed_sigsq_value_;
  }
  if (start_ && !s_.classification) {
    sigsq_ = start_->sigsq;
  }
  sigsqs_[0] = sigsq_;

  Node all;  // those that split all records, for every root
  all_records_.resize(n_);
  std::iota(all_records_.begin(), all_records_.end(), 0);
  all.all_records = &all_records_;
  all.n = n_;
  root_predictors_.resize(x_->p());
  std::iota(root_predictors_.begin(), root_predictors_.end(), 0);
  std::vector<int> found;
  tabulate_split_predictors(&all, found);
  root_predictors_ = std::move(found);
  if (s_.sparse) {
    start_sparse_prior();
    if (start_) {
      start_split_probabilities();
    }
  } else {
    set_split_prior(s_.cov_split_prior);
  }
  for (int m = 0; m < s_.num_trees; m++) {
    Node* stump = new_node(nullptr);
    stump->all_records = &all_records_;
    stump->n = n_;
    stump->missing_right = !(rng_.uniform() < 0.5);
    trees_[m].root = stump;
    trees_[m].leaf_of.assign(n_, 0);
    trees_[m].value.assign(LeafFit::MIN_VALUES, 0.0);
    trees_[m].free_slots = {3, 2, 1};
  }
  if (!s_.dispersed_starts && !start_) {
    return;
  }
  for (std::size_t m = 0; m < trees_.size(); m++) {
    if (start_) {
      grow_as_in_start(trees_[m].root, start_->trees.tree_start[m], 0);
    } else {
      grow_from_prior(trees_[m].root);
    }
  }
  for (Tree& tree : trees_) {
    tree.free_slots.push_back(0);
    number_leaves(tree, tree.root);
    node_list_.clear();
    leaves(tree.root, node_list_);
    for (Node* leaf : node_list_) {
      if (!start_) {
        leaf->leaf_value = rng_.normal(mu_mu_, sigsq_mu_);
      }
      tree.value[leaf->slot] = leaf->leaf_value;
    }
    for (int i = 0; i < n_; i++) {
      residuals_[i] -= tree.value[tree.leaf_of[i]];
    }
  }
}

void Chain::start_from(const ChainStart& start) {
  if (iteration_ >= 0 || custom_ || extension_ || s_.dispersed_starts || s_.num_warm_start > 0 || !std::isnan(s_.centered_quantile)) {
    throw std::invalid_argument("only an ordinary regression or classification chain that has not started can start from given trees");
  }
  if (start.scale.classification != s_.classification) {
    throw std::invalid_argument("the trees to start from are those of another kind of model");
  }
  auto own = std::make_unique<ChainStart>(start);
  ForestArrays& f = own->trees;
  const ForestView view = {1, s_.num_trees, x_->p(), f.tree_start.data(), f.split_attribute.data(), f.value.data(), f.left_child.data(), f.missing_right.data()};
  if (f.tree_start.size() != static_cast<std::size_t>(s_.num_trees) + 1 || f.value.size() != f.split_attribute.size() ||
      f.left_child.size() != f.split_attribute.size() || f.missing_right.size() != f.split_attribute.size()) {
    throw std::invalid_argument("the trees to start from do not fit the model");
  }
  view.validate(f.split_attribute.size(), f.tree_start.size());
  // the sum of the trees stays the same on the scale of y: each tree takes an equal share of the shift
  double factor = 1, shift = 0;
  if (!s_.classification) {
    const double range = y_->scale.y_max - y_->scale.y_min, old_range = start.scale.y_max - start.scale.y_min;
    factor = old_range / range;
    shift = ((start.scale.y_min - y_->scale.y_min + RESPONSE_HALF_RANGE * old_range) / range - RESPONSE_HALF_RANGE) / s_.num_trees;
    own->sigsq = start.sigsq / (range * range);
    if (!(old_range > 0) || !(own->sigsq > 1 / FAR_FROM_ANY_DRAW && own->sigsq < FAR_FROM_ANY_DRAW)) {
      throw std::invalid_argument("the scale or the sigma^2 to start from is not a positive number that a chain could have drawn");
    }
  }
  for (std::size_t i = 0; i < f.value.size(); i++) {
    if (f.split_attribute[i] < 0) {
      f.value[i] = f.value[i] * factor + shift;
      if (!(std::fabs(f.value[i]) < FAR_FROM_ANY_DRAW)) {
        throw std::invalid_argument("the trees to start from have a leaf value that no chain could have drawn");
      }
    } else if (std::isnan(f.value[i])) {
      throw std::invalid_argument("the trees to start from have a missing split value");
    }
  }
  if (s_.sample_k && !std::isnan(start.k)) {
    if (!(start.k > 1 / FAR_FROM_ANY_DRAW && start.k < FAR_FROM_ANY_DRAW)) {
      throw std::invalid_argument("the k to start from is not a positive number that a chain could have drawn");
    }
    const double leaf_sd = (s_.classification ? 3 : RESPONSE_HALF_RANGE) / (start.k * std::sqrt(static_cast<double>(s_.num_trees)));
    sigsq_mu_ = leaf_sd * leaf_sd;
    ks_[0] = start.k;
  }
  start_ = std::move(own);
}

// Gives the node, which has its records, the tree at and below position at (counted from root_at) of the trees to start from
void Chain::grow_as_in_start(Node* node, int root_at, int at) {
  const ForestArrays& f = start_->trees;
  const int i = root_at + at;
  if (f.split_attribute[i] < 0) {
    node->leaf_value = f.value[i];
    return;
  }
  node->split_attribute = f.split_attribute[i];
  node->split_value = f.value[i];
  node->missing_right = f.missing_right[i] != 0;
  if (fit_rule_to_records(node)) {
    node->is_leaf = false;
    node->left = new_node(node);
    node->right = new_node(node);
    partition(node);
    fill_daughter_records(node);
    if (node->left->n > 0 && node->right->n > 0) {
      grow_as_in_start(node->left, root_at, f.left_child[i]);
      grow_as_in_start(node->right, root_at, f.left_child[i] + 1);
      return;
    }
  }
  release_daughters(node);
  // a leaf with the mean of the leaves that were below it
  double sum = 0;
  int num = 0;
  std::vector<int> below{at};
  while (!below.empty()) {
    const int b = root_at + below.back();
    below.pop_back();
    if (f.split_attribute[b] < 0) {
      sum += f.value[b];
      num++;
    } else {
      below.push_back(f.left_child[b]);
      below.push_back(f.left_child[b] + 1);
    }
  }
  node->leaf_value = sum / num;
}

// Changes the split value to one that could be drawn for the node's records: the nearest cut of the grid if there is one, else the largest of their values that
// is not above it, which sends them the same ways. False if no rule with this predictor could be drawn or all their values are on one side
bool Chain::fit_rule_to_records(Node* node) {
  const int j = node->split_attribute;
  const std::vector<int>& predictors = split_predictors(node);
  if (!std::binary_search(predictors.begin(), predictors.end(), j) || (!split_prior_.empty() && !s_.sparse && !(split_prior_[j] > 0))) {
    return false;
  }
  if (s_.num_cuts > 0) {
    const GridRange range = grid_range(node);
    if (!range.empty()) {
      const double cut = std::round((node->split_value - x_->min(j)) / (x_->range(j) / (s_.num_cuts + 1)));
      const int nearest = static_cast<int>(std::max<double>(range.first, std::min<double>(range.last, cut)));
      node->split_value = grid_cut(j, nearest);
      node->split_rank = x_->last_rank_at_most(j, node->split_value);
      return true;
    }
  }
  const int limit = x_->last_rank_at_most(j, node->split_value);
  const std::pair<int, bool> found = x_->with_codes(j, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    int below = -1;
    bool above = false;
    for (int i : node->records()) {
      if (codes[i] != static_cast<Code>(Predictors::MISSING_CODE)) {
        const int rank = static_cast<int>(codes[i]);
        below = rank <= limit ? std::max(below, rank) : below;
        above = above || rank > limit;
      }
    }
    return std::make_pair(below, above);
  });
  if (found.first < 0 || !found.second) {
    return false;
  }
  node->split_rank = found.first;
  node->split_value = x_->distinct_value(j, found.first);
  return true;
}

// The sparse prior's split probabilities to start from: their mean given the splits of the trees to start from
void Chain::start_split_probabilities() {
  const std::size_t num = root_predictors_.size();
  if (num == 0) {
    return;
  }
  // within the grid of theta_at, which depends on the number of predictors: it can be another one than that of the old model
  const double theta = std::isnan(start_->concentration) ? static_cast<double>(num) : std::max(num / 2000.0, std::min(num * 2000.0, start_->concentration));
  concentrations_[0] = theta;
  std::vector<double> weights(x_->p(), 0.0);
  double total = theta;
  for (std::size_t i = 0; i < num; i++) {
    weights[root_predictors_[i]] = theta * base_[i];
  }
  for (int j : start_->trees.split_attribute) {
    if (j >= 0 && weights[j] > 0) {
      weights[j]++;
      total++;
    }
  }
  for (int j : root_predictors_) {
    weights[j] /= total;
    ln_split_probs_[j] = portable_log(weights[j]);
  }
  set_split_prior(std::move(weights));
}

// Gives every leaf at or below the node a slot and writes it for the leaf's records
void Chain::number_leaves(Tree& tree, Node* node) {
  if (!node->is_leaf) {
    number_leaves(tree, node->left);
    number_leaves(tree, node->right);
    return;
  }
  node->slot = new_slot(tree);
  const std::uint16_t slot = static_cast<std::uint16_t>(node->slot);
  for (int i : node->records()) {
    tree.leaf_of[i] = slot;
  }
}

int Chain::new_slot(Tree& tree) const {
  if (!tree.free_slots.empty()) {
    const int slot = tree.free_slots.back();
    tree.free_slots.pop_back();
    return slot;
  }
  if (tree.value.size() > std::numeric_limits<std::uint16_t>::max()) {
    throw std::runtime_error("a tree has more than 65536 leaves");
  }
  tree.value.push_back(0);
  return static_cast<int>(tree.value.size()) - 1;
}

// Takes the last tree out of the residuals, at the end of an iteration
void Chain::complete_residuals() {
  if (not_in_residuals_ != nullptr) {
    const double* value = not_in_residuals_->value.data();
    const std::uint16_t* leaf = not_in_residuals_->leaf_of.data();
    for (int i = 0; i < n_; i++) {
      residuals_[i] -= value[leaf[i]];
    }
    not_in_residuals_ = nullptr;
  }
}

// Grows a stump into a draw from the tree prior, breadth first. Only nodes that the grow step could grow are split, and
// the split rule is drawn as the grow step draws it.
void Chain::grow_from_prior(Node* root) {
  std::deque<Node*> to_visit{root};
  while (!to_visit.empty()) {
    Node* node = to_visit.front();
    to_visit.pop_front();
    if (!is_growable(node)) {
      continue;
    }
    if (rng_.uniform() >= s_.alpha / portable_pow(1.0 + node->depth, s_.beta)) {
      continue;
    }
    node->split_attribute = draw_split_predictor(node);
    const bool has_split_value = draw_split_value(node);
    node->missing_right = !(rng_.uniform() < 0.5);
    if (!has_split_value) {
      node->split_attribute = -1;
      continue;
    }
    node->is_leaf = false;
    node->left = new_node(node);
    node->right = new_node(node);
    partition(node);
    fill_daughter_records(node);
    if (node->left->n == 0 || node->right->n == 0) {
      release_daughters(node);
      continue;
    }
    to_visit.push_back(node->left);
    to_visit.push_back(node->right);
  }
}

bool Chain::is_kept(int iteration) const {
  return num_kept_so_far_ < num_kept_ && iteration >= s_.num_burn_in &&
         (iteration - s_.num_burn_in) % s_.thin == s_.thin - 1;
}

void Chain::keep_if_wanted() {
  kept_now_ = is_kept(iteration_);
  if (!kept_now_) {
    return;
  }
  for (const Tree& tree : trees_) {
    flatten(tree.root);
  }
  if (in_sample_) {
    complete_residuals();
    double* fit = scratch_y_left_.data();
    for (int i = 0; i < n_; i++) {
      fit[i] = y_trans_[i] - residuals_[i];  // the sum of the trees
    }
    if (s_.classification) {
      kernels().normal_cdfs(fit, fit, n_);
    }
    for (int i = 0; i < n_; i++) {
      const double f = s_.classification ? fit[i] : y_->scale.to_response(fit[i]);
      const double s = in_sample_hi_[i] + f;
      in_sample_lo_[i] += two_sum_error(in_sample_hi_[i], f, s);
      in_sample_hi_[i] = s;
    }
  }
  num_kept_so_far_++;
  if (s_.sparse) {
    for (std::size_t j = 0; j < split_prob_sums_.size(); j++) {
      split_prob_sums_[j] += split_prior_[j];
    }
  }
}

void Chain::flatten(const Node* root) {
  queue_.assign(1, root);
  for (std::size_t at = 0; at < queue_.size(); at++) {
    const Node* node = queue_[at];
    kept_.split_attribute.push_back(node->is_leaf ? -1 : node->split_attribute);
    kept_.value.push_back(node->is_leaf ? node->leaf_value : node->split_value);
    kept_.left_child.push_back(node->is_leaf ? -1 : static_cast<int>(queue_.size()));
    kept_.missing_right.push_back(!node->is_leaf && node->missing_right);
    if (node->is_leaf && s_.keep_leaf_y_avg) {
      kept_.leaf_y_avg.push_back(node->y_avg);
    }
    if (!node->is_leaf) {
      queue_.push_back(node->left);
      queue_.push_back(node->right);
    }
  }
  kept_.tree_start.push_back(static_cast<int>(kept_.split_attribute.size()));
}

void Chain::sample_latent_responses() {
  complete_residuals();
  for (int i = 0; i < n_; i++) {
    const double fit = y_trans_[i] - residuals_[i];
    y_trans_[i] = sample_latent_response(fit, y_->y[i]);
    residuals_[i] = y_trans_[i] - fit;
  }
}

// Z ~ N(g_x, 1) truncated to Z > 0 if y = 1 and to Z < 0 if y = 0
double Chain::sample_latent_response(double g_x, double y) {
  const double sign = y == 1 ? 1 : -1;
  const double x = rng_.lower_truncated_gaussian(-sign * g_x);
  if (!std::isnan(x)) {
    return g_x + sign * x;
  }
  // the rejection sampler gave up: invert the cdf
  const double u = rng_.uniform();
  const double p = normal_cdf(-sign * g_x);
  return g_x + sign * normal_quantile((1 - u) * p + u);
}

void Chain::sample_tree(int m) {
  // what this tree sees: the response less the sum of the other trees (Chipman et al. 2010, formula 12), and in the same pass, while the residuals are
  // in the cache, their sums over its leaves. Record i goes to total i % 4 of its leaf, so that an addition need not wait for the one before
  Tree& tree = trees_[m];
  const LeafFit in = not_in_residuals_ ? not_in_residuals_->fit() : LeafFit{nullptr, nullptr, 0}, out = tree.fit();
  const bool with_sums = !custom_ && n_ >= MIN_RECORDS_TO_SUM_IN_PASS;
  leaf_sums_.assign(with_sums ? 4 * tree.value.size() : 0, 0.0);
  for (int from = 0; from < n_; from += RECORDS_AT_ONCE) {
    const int num = std::min(RECORDS_AT_ONCE, n_ - from);
    double* __restrict r = residuals_.data() + from;
    const std::uint16_t* leaf = out.leaf + from;
    kernels().next_residuals(num, r, {in.leaf ? in.leaf + from : nullptr, in.value, in.num_values}, {leaf, out.value, out.num_values});
    if (s_.log_variance_leaves) {
      kernels().exps(r, exps_.data() + from, num);
    } else if (s_.log_rate_leaves) {
      double* __restrict e = exps_.data() + from;
      for (int i = 0; i < num; i++) {
        e[i] = -r[i];
      }
      kernels().exps(e, e, num);
    }
    if (!with_sums) {
      continue;
    }
    double* __restrict sums = leaf_sums_.data();
    const int end = num - num % 4;
    for (int i = 0; i < end; i += 4) {
      sums[4 * leaf[i]] += r[i];
      sums[4 * leaf[i + 1] + 1] += r[i + 1];
      sums[4 * leaf[i + 2] + 2] += r[i + 2];
      sums[4 * leaf[i + 3] + 3] += r[i + 3];
    }
    for (int i = end; i < num; i++) {
      sums[4 * leaf[i] + i % 4] += r[i];
    }
  }
  not_in_residuals_ = &tree;

  Node* root = tree.root;
  set_sums(root, with_sums);

  if (iteration_ <= std::min(s_.num_warm_start, s_.num_burn_in)) {
    grow_from_root(tree);
    return;
  }

  double log_r;
  Step step = Step::grow;  // a stump can only grow
  if (!root->is_leaf) {
    const double roll = rng_.uniform();
    step = roll < s_.prob_grow ? Step::grow : roll < s_.prob_grow + s_.prob_prune ? Step::prune : Step::change;
  }
  switch (step) {
    case Step::grow:
      log_r = propose_grow(root);
      break;
    case Step::prune:
      log_r = propose_prune(root);
      break;
    default:
      log_r = propose_change(root);
  }
  const bool accepted = portable_log(rng_.uniform()) < log_r;
  if (accepted) {
    accept(tree);
  } else {
    reject();
  }
  mh_record_[iteration_ + static_cast<std::size_t>(m) * (num_iterations_ + 1)] =
      static_cast<unsigned char>(2 * static_cast<int>(step) + (accepted ? 1 : 0));
}

void Chain::sample_leaf_values(Tree& tree, Node* node) {
  if (!node->is_leaf) {
    sample_leaf_values(tree, node->left);
    sample_leaf_values(tree, node->right);
    return;
  }
  num_leaves_[iteration_]++;
  if (custom_) {
    sample_custom_leaf(tree, node);
    return;
  }
  const double variance = 1 / (1 / sigsq_mu_ + node->n / sigsq_);
  node->y_avg = response_sum(node) / node->n;
  const double mean = (mu_mu_ / sigsq_mu_ + node->n / sigsq_ * node->y_avg) * variance;
  node->leaf_value = rng_.normal(mean, variance);
  tree.value[node->slot] = node->leaf_value;
}

double Chain::k_of(double leaf_variance) const {
  return (s_.classification ? 3 : RESPONSE_HALF_RANGE) / std::sqrt(leaf_variance * s_.num_trees);
}

// The variance of the leaf values, whose prior is inverse gamma, given these values
void Chain::sample_leaf_variance() {
  node_list_.clear();
  for (const Tree& tree : trees_) {
    leaves(tree.root, node_list_);
  }
  double squares = 0;
  for (const Node* leaf : node_list_) {
    squares += leaf->leaf_value * leaf->leaf_value;
  }
  const double half = 0.5 * static_cast<double>(node_list_.size());
  sigsq_mu_ = rng_.inverse_gamma(s_.leaf_var_shape + half, 1 / (leaf_var_rate_ + 0.5 * squares));
  if (s_.classification && !extension_) {
    move_level_and_scale();
  }
  ks_[iteration_] = k_of(sigsq_mu_);
}

// The sum of weight[i] log Phi(x[i]) (weight null: 1 each). Overwrites x
static double sum_ln_normal_cdfs(double* x, const double* weight, int n) {
  const int AT_ONCE = 16;  // the product of so many probabilities above 1e-12 cannot underflow, so one logarithm does for them
  double sum = 0, p[AT_ONCE];
  for (int from = 0; from < n; from += AT_ONCE) {
    const int num = std::min(AT_ONCE, n - from);
    double* const at = x + from;
    double lowest = at[0];
    for (int i = 1; i < num; i++) {
      lowest = std::min(lowest, at[i]);
    }
    kernels().normal_cdfs(at, p, num);
    if (lowest > -7 && weight == nullptr) {
      double product = 1;
      for (int i = 0; i < num; i++) {
        product *= p[i];
      }
      sum += portable_log(product);
      continue;
    }
    if (lowest > -7) {
      kernels().logs(p, p, num);
      for (int i = 0; i < num; i++) {
        sum += weight[from + i] * p[i];
      }
      continue;
    }
    for (int i = 0; i < num; i++) {
      double ln_p;
      if (at[i] > -7) {
        ln_p = portable_log(p[i]);
      } else if (at[i] > -30) {  // the kernel clamps small probabilities
        ln_p = portable_log(normal_cdf_unclamped(at[i]));
      } else {  // the first terms of the asymptotic series, before the probability underflows
        const double squared = at[i] * at[i];
        ln_p = -0.5 * squared - portable_log(-at[i]) - 0.91893853320467274178 - 1 / squared;
      }
      sum += weight == nullptr ? ln_p : weight[from + i] * ln_p;
    }
  }
  return sum;
}

// The log likelihood of binary responses, with the latent variables integrated out, if the sum of the trees is scale * fit + shift
double Chain::ln_probit_likelihood(const double* fit, double scale, double shift) const {
  double sum = 0, x[RECORDS_AT_ONCE];
  for (int from = 0; from < n_; from += RECORDS_AT_ONCE) {
    const int num = std::min(RECORDS_AT_ONCE, n_ - from);
    const double* const y = y_->y.data() + from;
    for (int i = 0; i < num; i++) {
      x[i] = (2 * y[i] - 1) * (scale * fit[from + i] + shift);  // y is 1 or 0
    }
    sum += sum_ln_normal_cdfs(x, nullptr, num);
  }
  return sum;
}

// A slice sampling step (Neal 2003) from 0 in an interval of a given width, without stepping out, which would take more evaluations of the density
template <class LnDensity>
double Chain::slice_step(double width, const LnDensity& ln_density) {
  const double height = ln_density(0.0) + portable_log(rng_.uniform());
  double low = -width * rng_.uniform(), high = low + width;
  while (high - low > 1e-12) {
    const double x = low + rng_.uniform() * (high - low);
    if (ln_density(x) > height) {
      return x;
    }
    (x < 0 ? low : high) = x;
  }
  return 0;
}

// A joint move of k and all leaf values for probit models with a sampled k; the leaves are those of node_list_.
// Given all the leaf values k can hardly move, as there are many, and given the latent variables the fits can hardly move, so the move integrates the
// latent variables out, which are drawn afresh before they are used again. Two kinds of steps alternate. One adds the same amount to all leaf values, which
// moves the level of the fits. The other multiplies the leaf values and their standard deviation by exp(u): the scaled leaf values keep their prior density
// and the Jacobian cancels the number of leaves, which leaves the prior of the variance and the likelihood (interweaving: Yu & Meng 2011).
// The steps use an approximate likelihood, of the fits in bins, and one Metropolis-Hastings step with the likelihood of all records corrects for that (Christen &
// Fox 2005). It needs steps that are reversible together, hence their order, the same forwards and backwards, and an approximation that is the same function
// seen from the old and from the new state, hence bins that divide the range of the fits, which move with them.
void Chain::move_level_and_scale() {
  complete_residuals();
  double* __restrict fit = scratch_y_left_.data();
  double lowest = INF, highest = -INF;
  for (int i = 0; i < n_; i++) {
    fit[i] = y_trans_[i] - residuals_[i];
    lowest = std::min(lowest, fit[i]);
    highest = std::max(highest, fit[i]);
  }
  const int BINS = 64;
  double count[2 * BINS] = {}, mean[2 * BINS] = {}, sign[2 * BINS];
  const double per_unit = highest > lowest ? BINS / (highest - lowest) : 0;
  for (int i = 0; i < n_; i++) {
    const int bin = std::min(BINS - 1, static_cast<int>((fit[i] - lowest) * per_unit)) + (y_->y[i] == 1 ? BINS : 0);
    count[bin] += 1;
    mean[bin] += fit[i];
  }
  int num_bins = 0;
  for (int b = 0; b < 2 * BINS; b++) {
    if (count[b] > 0) {
      mean[num_bins] = mean[b] / count[b];
      sign[num_bins] = b < BINS ? -1 : 1;
      count[num_bins++] = count[b];
    }
  }
  // The last value is kept, since a slice step starts where the one before it ended
  double last_scale = NaN, last_shift = NaN, last_value = NaN;
  const auto approximate_ln_likelihood = [&](double scale, double shift) {
    if (scale == last_scale && shift == last_shift) {
      return last_value;
    }
    double x[2 * BINS];
    for (int b = 0; b < num_bins; b++) {
      x[b] = sign[b] * (scale * mean[b] + shift);
    }
    last_scale = scale;
    last_shift = shift;
    last_value = sum_ln_normal_cdfs(x, count, num_bins);
    return last_value;
  };
  const double approximate_at_start = approximate_ln_likelihood(1, 0);

  double sum = 0;
  for (const Node* leaf : node_list_) {
    sum += leaf->leaf_value;
  }
  const double num = static_cast<double>(node_list_.size()), num_trees = s_.num_trees;
  // several posterior standard deviations, which fall with the square root of n; any width is valid
  const double width = std::min(1.0, 16 / std::sqrt(static_cast<double>(n_)));
  double factor = 1, shift = 0, variance = sigsq_mu_;  // the fits become factor * fit + shift
  for (int step = 0; step < 5; step++) {
    if (step % 2 == 0) {
      const double d = slice_step(2 * width, [&](double x) {
        const double add = x / num_trees;
        return approximate_ln_likelihood(factor, shift + x) - add * (2 * sum + num * add) / (2 * variance);
      });
      const double add = d / num_trees;
      sum += num * add;
      shift += d;
    } else {
      const double u = slice_step(width, [&](double x) {
        const double by = portable_exp(x);
        return approximate_ln_likelihood(factor * by, shift * by) - 2 * s_.leaf_var_shape * x - leaf_var_rate_ / (variance * by * by);
      });
      const double by = portable_exp(u);
      factor *= by;
      shift *= by;
      sum *= by;
      variance *= by * by;
    }
  }
  const double ln_ratio = ln_probit_likelihood(fit, factor, shift) - ln_probit_likelihood(fit, 1, 0) -
                          (approximate_ln_likelihood(factor, shift) - approximate_at_start);
  if (portable_log(rng_.uniform()) < ln_ratio) {
    const double add = shift / num_trees;
    sigsq_mu_ = variance;
    for (Node* leaf : node_list_) {
      leaf->leaf_value = factor * leaf->leaf_value + add;
    }
    for (Tree& tree : trees_) {
      for (double& value : tree.value) {
        value = factor * value + add;
      }
    }
    for (int i = 0; i < n_; i++) {
      residuals_[i] = y_trans_[i] - (factor * fit[i] + shift);
    }
  }
  if (iteration_ % 100 == 0) {
    // The factors multiply the rounding errors of the residuals too, which would grow without bound over many iterations, so now and then the residuals
    // are computed from the trees
    std::copy(y_trans_.begin(), y_trans_.end(), residuals_.begin());
    for (const Tree& tree : trees_) {
      for (int i = 0; i < n_; i++) {
        residuals_[i] -= tree.value[tree.leaf_of[i]];
      }
    }
  }
}

void Chain::sample_sigsq() {
  complete_residuals();
  const double sse = kernels().sum_of_squares(residuals_.data(), n_);
  sigsq_ = rng_.inverse_gamma((s_.nu + n_) / 2, 2 / (sse + s_.nu * lambda_));
  sigsqs_[iteration_] = sigsq_;
}

// ---------------------------------------------------------------------------------------------------------------------
// The Metropolis-Hastings steps (Kapelner & Bleich 2016, appendix A, with the corrections of version 1.4.5 that the
// vignette's appendix gives)

double Chain::propose_grow(Node* root) {
  node_list_.clear();
  growable_leaves(root, node_list_);
  if (node_list_.empty()) {
    return -INF;
  }
  const int b = static_cast<int>(node_list_.size());
  Node* node = node_list_[static_cast<int>(std::floor(rng_.uniform() * b))];
  const double ln_prune_over_grow = root->is_leaf ? ln_prune_ : ln_prune_ - ln_grow_;  // a stump always grows

  step_ = Step::grow;
  proposal_ = node;
  old_missing_right_ = node->missing_right;
  node->split_attribute = draw_split_predictor(node);
  const bool has_split_value = draw_split_value(node);
  node->missing_right = !(rng_.uniform() < 0.5);
  if (!has_split_value) {
    return -INF;
  }
  node->is_leaf = false;
  node->left = new_node(node);
  node->right = new_node(node);
  partition(node);
  if (node->left->n == 0 || node->right->n == 0) {
    return -INF;
  }
  // the probability of the split rule is the same in the proposal as in the prior of the tree, so it cancels: neither the predictors nor the split values
  // are counted here
  const double ln_transition = ln_prune_over_grow + (ln_count(b) - ln_count(num_nodes_above_two_leaves(root)));
  return ln_transition + ln_likelihood_ratio_grow(node) + ln_structure_ratio_grow(node, num_growable_daughters(node));
}

double Chain::propose_prune(Node* root) {
  node_list_.clear();
  nodes_above_two_leaves(root, node_list_);
  const int w = static_cast<int>(node_list_.size());
  Node* node = node_list_[static_cast<int>(std::floor(rng_.uniform() * w))];
  step_ = Step::prune;
  proposal_ = node;
  const double ln_grow_over_prune = (node->parent == nullptr ? 0 : ln_grow_) - ln_prune_;
  // the leaves the reverse step could pick: those of the tree, with the node in place of its daughters
  node_list_.clear();
  growable_leaves(root, node_list_);
  const int num_daughters = num_growable_daughters(node);
  const int b_star = static_cast<int>(node_list_.size()) - num_daughters + 1;
  const double ln_transition = ln_grow_over_prune + (ln_count(w) - ln_count(b_star));  // without the split rule, see propose_grow
  return ln_transition - ln_likelihood_ratio_grow(node) - ln_structure_ratio_grow(node, num_daughters);
}

double Chain::propose_change(Node* root) {
  node_list_.clear();
  if (s_.change_any_node) {
    split_nodes(root, node_list_);
  } else {
    nodes_above_two_leaves(root, node_list_);
  }
  // the step changes the number of neither, so this choice cancels in the ratio
  Node* node = node_list_[static_cast<int>(std::floor(rng_.uniform() * node_list_.size()))];
  if (!(node->left->is_leaf && node->right->is_leaf)) {
    return propose_change_above(node);
  }
  // decided before the rule changes, as the interaction constraints of the daughters depend on it
  const int num_growable_old = num_growable_daughters(node);

  step_ = Step::change;
  proposal_ = node;
  old_attribute_ = node->split_attribute;
  old_value_ = node->split_value;
  old_rank_ = node->split_rank;
  old_missing_right_ = node->missing_right;
  old_left_ = node->left;
  old_right_ = node->right;
  node->left = new_node(node);
  node->right = new_node(node);
  node->split_attribute = draw_split_predictor(node);
  const bool has_split_value = draw_split_value(node);
  node->missing_right = !(rng_.uniform() < 0.5);
  if (!has_split_value) {
    return -INF;
  }
  partition(node);
  const int n_1_star = node->left->n, n_2_star = node->right->n, n_1 = old_left_->n, n_2 = old_right_->n;
  if (n_1_star == 0 || n_2_star == 0) {
    return -INF;
  }
  if (custom_) {
    const auto ln = [this](Node* d) {
      const double s = response_sum(d);
      return ln_leaf(d->weight, s);
    };
    double log_r = ln(node->left) + ln(node->right) - ln(old_left_) - ln(old_right_);
    const int change = num_growable_daughters(node) - num_growable_old;
    if (change != 0) {
      log_r += change * ln_one_minus_split_prob(node->depth + 1);
    }
    return log_r;
  }
  const auto squared = [this](Node* d) {
    const double s = response_sum(d);
    return s * s;
  };
  const double ratio = sigsq_ / sigsq_mu_;
  const double s_1_star = squared(node->left), s_2_star = squared(node->right), s_1 = squared(old_left_),
               s_2 = squared(old_right_);
  double log_r;
  if (n_1_star == n_1) {
    log_r = 1 / (2 * sigsq_) * ((s_1_star - s_1) / (n_1 + ratio) + (s_2_star - s_2) / (n_2 + ratio));
  } else {
    const auto var = [this](int n) { return sigsq_ + n * sigsq_mu_; };
    const double a = portable_log((var(n_1) / var(n_1_star)) * (var(n_2) / var(n_2_star)));
    const double b = s_1_star / (n_1_star + ratio) + s_2_star / (n_2_star + ratio) - s_1 / (n_1 + ratio) -
                     s_2 / (n_2 + ratio);
    log_r = 0.5 * a + 1 / (2 * sigsq_) * b;
  }
  // the priors of the split rules cancel with the proposals; a daughter that can be grown has the prior factor
  // 1 - P(split), one that cannot has 1
  const int change = num_growable_daughters(node) - num_growable_old;
  if (change != 0) {
    log_r += change * ln_one_minus_split_prob(node->depth + 1);
  }
  return log_r;
}

// The change step at a node with split nodes below it, as in BayesTree and dbarts: the node gets a new rule and the
// subtree keeps its own. The rules below are part of the prior, 1 / (predictors x split values) each, and which rules
// exist at a node depends on its records, so the rules below are carried over to the new records by carry_rule.
double Chain::propose_change_above(Node* node) {
  const double ln_old = ln_subtree(node, true);
  step_ = Step::change;
  proposal_ = node;
  old_attribute_ = node->split_attribute;
  old_value_ = node->split_value;
  old_rank_ = node->split_rank;
  old_missing_right_ = node->missing_right;
  old_left_ = node->left;
  old_right_ = node->right;
  node->left = node->right = nullptr;
  node->split_attribute = draw_split_predictor(node);
  const bool has_split_value = draw_split_value(node);
  node->missing_right = !(rng_.uniform() < 0.5);
  ln_carried_ = 0;
  if (!has_split_value || !copy_subtree(node, nullptr)) {
    return -INF;
  }
  return ln_subtree(node, true) - ln_old + ln_carried_;
}

// Gives the node the rule of old, adapted to the node's records. False if that is not possible.
//
// For the records of old, every split value from its own (a value of one of them) up to just below the next larger one is
// the same rule. The training value u is drawn uniformly among the g training values of the predictor in that stretch, and
// the node gets the largest value of its records that is at most u. The reverse move with the same u leads back to the
// rule of old, as u lies in the corresponding stretch of the node, of g* training values. So the pair of moves is
// reversible with the factor (1 / g*) / (1 / g) in the ratio. Simply keeping the value would be valid only if the record
// it belongs to is still among the node's. With a grid of cuts the split values do not belong to records, and are kept.
bool Chain::carry_rule(const Node* old, Node* node) {
  const int j = old->split_attribute;
  node->split_attribute = j;
  node->missing_right = old->missing_right;
  node->split_value = old->split_value;
  node->split_rank = old->split_rank;
  if (s_.num_cuts > 0) {
    return is_possible_rule(node);
  }
  const std::vector<int>& predictors = split_predictors(node);
  if (!std::binary_search(predictors.begin(), predictors.end(), j)) {
    return false;
  }
  // the ranks of the largest value <= the limit and of the smallest one above it, among a node's records (-1: none)
  const auto around = [this, j](const Node* of, int limit) {
    return x_->with_codes(j, [of, limit](const auto* codes) {
      using Code = typename std::decay<decltype(codes[0])>::type;
      int below = -1, above = -1;
      for (int i : of->records()) {
        if (codes[i] == static_cast<Code>(Predictors::MISSING_CODE)) {
          continue;
        }
        const int r = static_cast<int>(codes[i]);
        if (r <= limit) {
          below = std::max(below, r);
        } else if (above < 0 || r < above) {
          above = r;
        }
      }
      return std::make_pair(below, above);
    });
  };
  const std::pair<int, int> was = around(old, old->split_rank);
  const int g = was.second - was.first;
  const int u = was.first + static_cast<int>(rng_.uniform() * g);
  const std::pair<int, int> now = around(node, u);
  if (now.first < 0 || now.second < 0) {
    return false;
  }
  node->split_value = x_->distinct_value(j, now.first);
  node->split_rank = now.first;
  ln_carried_ += portable_log(static_cast<double>(g)) - portable_log(static_cast<double>(now.second - now.first));
  return true;
}

// Gives a split node daughters like those of old (null: like the old daughters of the proposal) with the node's records
// sent down to them. False if a leaf would be empty or a rule cannot be carried over.
bool Chain::copy_subtree(Node* node, const Node* old) {
  const Node* old_daughters[] = {old == nullptr ? old_left_ : old->left, old == nullptr ? old_right_ : old->right};
  node->is_leaf = false;
  node->left = new_node(node);
  node->right = new_node(node);
  partition(node);
  fill_daughter_records(node);
  if (node->left->n == 0 || node->right->n == 0) {
    return false;
  }
  Node* daughters[] = {node->left, node->right};
  for (int d = 0; d < 2; d++) {
    if (old_daughters[d]->is_leaf) {
      continue;
    }
    if (!carry_rule(old_daughters[d], daughters[d]) || !copy_subtree(daughters[d], old_daughters[d])) {
      return false;
    }
  }
  return true;
}

// The log of what the rule of the top node changes: the likelihood of the leaves and the prior of the tree below
double Chain::ln_subtree(Node* node, bool is_top) {
  if (node->is_leaf && custom_) {
    const double s = response_sum(node);
    return ln_leaf(node->weight, s) + (is_growable(node) ? ln_one_minus_split_prob(node->depth) : 0);
  }
  if (node->is_leaf) {
    const double s = response_sum(node);
    const double v = sigsq_ + node->n * sigsq_mu_;
    return -0.5 * portable_log(v) + sigsq_mu_ / (2 * sigsq_) * (s * s / v) +
           (is_growable(node) ? ln_one_minus_split_prob(node->depth) : 0);
  }
  const double ln_rule = is_top ? 0 : -portable_log(effective_num_predictors(node)) - ln_count(num_split_values(node));
  return ln_rule + ln_subtree(node->left, false) + ln_subtree(node->right, false);
}

void Chain::accept(Tree& tree) {
  Node* node = proposal_;
  // the records whose leaf changes get its new slot; leaves that stay keep theirs
  const auto assign = [&tree](const Node* leaf, int slot) {
    for (int i : leaf->records()) {
      tree.leaf_of[i] = static_cast<std::uint16_t>(slot);
    }
  };
  if (step_ == Step::prune) {
    const int slot = node->left->slot;
    assign(node->right, slot);
    tree.free_slots.push_back(static_cast<std::uint16_t>(node->right->slot));
    release_daughters(node);
    node->slot = slot;
  } else {
    if (daughters_lack_records_) {
      fill_daughter_records(node);
    }
    if (step_ == Step::grow) {
      node->left->slot = node->slot;
      node->right->slot = new_slot(tree);
      assign(node->right, node->right->slot);
    } else {
      node_list_.clear();
      leaves(old_left_, node_list_);
      leaves(old_right_, node_list_);
      for (const Node* leaf : node_list_) {
        tree.free_slots.push_back(static_cast<std::uint16_t>(leaf->slot));
      }
      number_leaves(tree, node);
      release(old_left_);
      release(old_right_);
    }
  }
  step_ = Step::none;
  proposal_ = old_left_ = old_right_ = nullptr;
}

void Chain::reject() {
  Node* node = proposal_;
  daughters_lack_records_ = false;
  if (step_ == Step::grow) {
    node->missing_right = old_missing_right_;
    release_daughters(node);
  } else if (step_ == Step::change) {
    if (node->left != nullptr) {
      release(node->left);
      release(node->right);
    }
    node->left = old_left_;
    node->right = old_right_;
    node->split_attribute = old_attribute_;
    node->split_value = old_value_;
    node->split_rank = old_rank_;
    node->missing_right = old_missing_right_;
  }
  step_ = Step::none;
  proposal_ = old_left_ = old_right_ = nullptr;
}

double Chain::ln_likelihood_ratio_grow(Node* node) {
  if (custom_) {
    const double s_l = response_sum(node->left), s_r = response_sum(node->right);
    if (!node->has_sum) {
      node->sum = s_l + s_r;
      node->weight = node->left->weight + node->right->weight;
      node->has_sum = true;
    }
    return ln_leaf(node->left->weight, s_l) + ln_leaf(node->right->weight, s_r) - ln_leaf(node->weight, node->sum);
  }
  const int n = node->n, n_l = node->left->n, n_r = node->right->n;
  const double s_l = response_sum(node->left), s_r = response_sum(node->right);
  if (!node->has_sum) {  // without another pass over its records
    node->sum = s_l + s_r;
    node->has_sum = true;
  }
  const double s = node->sum;
  const double v = sigsq_ + n * sigsq_mu_, v_l = sigsq_ + n_l * sigsq_mu_, v_r = sigsq_ + n_r * sigsq_mu_;
  const double c = 0.5 * portable_log((sigsq_ / v_l) * (v / v_r));  // both ratios are near 1 or above 1e-10, so nothing overflows
  return c + sigsq_mu_ / (2 * sigsq_) * (s_l * s_l / v_l + s_r * s_r / v_r - s * s / v);
}

// The prior of the tree with the split over that without it, but for the probability of the split rule (see propose_grow)
double Chain::ln_structure_ratio_grow(const Node* node, int num_growable) const {
  // the table has both daughters growable: take out those that are not
  return depth_prior_[std::min(node->depth, 100)] - (2 - num_growable) * ln_one_minus_split_prob(node->depth + 1);
}

double Chain::ln_one_minus_split_prob(int depth) const {
  return depth < 102 ? ln_one_minus_split_prob_[depth] : portable_log(1 - s_.alpha / portable_pow(1.0 + depth, s_.beta));
}

// ---------------------------------------------------------------------------------------------------------------------
// Nodes and their records

Node* Chain::new_node(Node* parent) {
  Node* node;
  if (free_nodes_.empty()) {
    nodes_.emplace_back();
    node = &nodes_.back();
  } else {
    node = free_nodes_.back();
    free_nodes_.pop_back();
  }
  node->parent = parent;
  node->depth = parent == nullptr ? 0 : parent->depth + 1;
  return node;
}

void Chain::reset_caches(Node* node) {
  node->predictors.reset();
  node->num_predictors = -1;
  node->can_grow = -1;
  node->num_split_values_of = -1;
  node->split_counts.clear();
}

void Chain::release(Node* node) {
  if (node->left != nullptr) {
    release(node->left);
    release(node->right);
  }
  reset_caches(node);
  node->parent = node->left = node->right = nullptr;
  node->is_leaf = true;
  node->split_attribute = -1;
  node->split_value = NaN;
  node->missing_right = false;
  node->leaf_value = 0;
  node->y_avg = NaN;
  node->all_records = nullptr;
  node->own_records.clear();
  node->n = 0;
  node->has_sum = false;
  node->weight = 0;
  free_nodes_.push_back(node);
}

// Makes the node a leaf again
void Chain::release_daughters(Node* node) {
  if (node->left != nullptr) {
    release(node->left);
    release(node->right);
  }
  node->left = node->right = nullptr;
  node->is_leaf = true;
  node->split_attribute = -1;
  node->split_value = NaN;
}

// Gives every leaf at or below the node its sum, and every split node the sum of its daughters', if the sums were made with the residuals. Otherwise
// each is made when it is needed
void Chain::set_sums(Node* node, bool known) {
  node->has_sum = known;
  if (!known) {
    if (!node->is_leaf) {
      set_sums(node->left, false);
      set_sums(node->right, false);
    }
    return;
  }
  if (node->is_leaf) {
    const double* s = &leaf_sums_[4 * static_cast<std::size_t>(node->slot)];
    node->sum = ((s[0] + s[1]) + s[2]) + s[3];
  } else {
    set_sums(node->left, true);
    set_sums(node->right, true);
    node->sum = node->left->sum + node->right->sum;
  }
}

double Chain::response_sum(Node* node) {
  if (!node->has_sum && custom_) {
    custom_sums(node);
  }
  if (!node->has_sum) {
    node->sum = kernels().sum_at(residuals_.data(), node->records().data(), node->n);
    node->has_sum = true;
  }
  return node->sum;
}

// Calls write(at, goes_left) for the node's records 0, 1, ... in their order
template <class Write>
void Chain::for_split_records(const Node* node, Write write) const {
  const int* records = node->records().data();
  const int n = node->n;
  x_->with_codes(node->split_attribute, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    // compares ranks instead of values. Adding 1 to the codes makes that of a missing value, the largest, wrap around to
    // 0, so that it goes left
    const Code shift = node->missing_right ? 0 : 1;
    const Code last_left = static_cast<Code>(node->split_rank + shift);
    for (int at = 0; at < n; at++) {
      const int i = records[at];
      write(i, static_cast<Code>(codes[i] + shift) <= last_left ? 1 : 0);
    }
  });
}

// Gives the daughters of a node their numbers of records and their sums of responses. Their records follow with
// fill_daughter_records, as most proposals are rejected without needing them.
void Chain::partition(Node* node) {
  daughters_lack_records_ = true;
  node->left->has_sum = node->right->has_sum = true;
  if (custom_) {
    if (!counts_.empty()) {
      const auto if_set = [](double v, std::int64_t mask) { return double_of_bits(bits_of_double(v) & mask); };
      const double* __restrict e = exps_.data();
      const double* __restrict u = counts_.data();
      double sum_left = 0, sum_right = 0, count_left = 0, count_right = 0;
      int num_left = 0;
      for_split_records(node, [&](int i, int goes_left) {
        const std::int64_t left = -static_cast<std::int64_t>(goes_left);
        sum_left += if_set(e[i], left);
        sum_right += if_set(e[i], ~left);
        count_left += if_set(u[i], left);
        count_right += if_set(u[i], ~left);
        num_left += goes_left;
      });
      node->left->n = num_left;
      node->right->n = node->n - num_left;
      node->left->sum = sum_left;
      node->right->sum = sum_right;
      node->left->weight = count_left;
      node->right->weight = count_right;
      return;
    }
    if (s_.log_variance_leaves || s_.log_rate_leaves) {
      // both sums in registers: a record adds 0 to the one of the other side, which changes no bit
      const auto if_set = [](double v, std::int64_t mask) { return double_of_bits(bits_of_double(v) & mask); };
      const double* __restrict e = exps_.data();
      double sum_left = 0, sum_right = 0;
      int num_left = 0;
      for_split_records(node, [&](int i, int goes_left) {
        const std::int64_t left = -static_cast<std::int64_t>(goes_left);
        sum_left += if_set(e[i], left);
        sum_right += if_set(e[i], ~left);
        num_left += goes_left;
      });
      node->left->n = num_left;
      node->right->n = node->n - num_left;
      node->left->sum = sum_left;
      node->right->sum = sum_right;
      node->left->weight = node->left->n;
      node->right->weight = node->right->n;
      return;
    }
    double sum[2] = {0, 0}, weight[2] = {0, 0};
    int count[2] = {0, 0};
    for_split_records(node, [&](int i, int goes_left) {
      const int d = 1 - goes_left;
      sum[d] += weights_[i] * residuals_[i];
      weight[d] += weights_[i];
      count[d]++;
    });
    node->left->n = count[0];
    node->left->sum = sum[0];
    node->left->weight = weight[0];
    node->right->n = count[1];
    node->right->sum = sum[1];
    node->right->weight = weight[1];
    return;
  }
  if (node->parent == nullptr) {  // the records of the root are all, in order, so 16 can be compared at once
    const bool done = x_->with_codes(node->split_attribute, [&](const auto* codes) {
      if constexpr (std::is_same<decltype(codes), const std::uint16_t*>::value) {
        const std::uint16_t shift = node->missing_right ? 0 : 1;  // see for_split_records
        double sums[2];
        node->left->n = kernels().split_sums(n_, residuals_.data(), codes, shift, static_cast<std::uint16_t>(node->split_rank + shift), sums);
        node->right->n = n_ - node->left->n;
        node->left->sum = sums[0];
        node->right->sum = sums[1];
        return true;
      } else {
        return false;
      }
    });
    if (done) {
      return;
    }
  }
  const double* __restrict r = residuals_.data();
  double* __restrict y_left = scratch_y_left_.data();
  double* __restrict y_right = scratch_y_right_.data();
  int l = 0, k = 0;
  // without a branch, which the processor could not predict: every record is written to both sides, and only the right
  // one moves on
  for_split_records(node, [&](int i, int goes_left) {
    y_left[l] = y_right[k] = r[i];
    l += goes_left;
    k += 1 - goes_left;
  });
  node->left->n = l;
  node->left->sum = kernels().sum(y_left, l);
  node->right->n = k;
  node->right->sum = kernels().sum(y_right, k);
}

void Chain::fill_daughter_records(Node* node) {
  int* __restrict left = scratch_left_.data();
  int* __restrict right = scratch_right_.data();
  int l = 0, k = 0;
  for_split_records(node, [&](int i, int goes_left) {
    left[l] = right[k] = i;
    l += goes_left;
    k += 1 - goes_left;
  });
  const auto fill = [](Node* d, const std::vector<int>& from) {
    // a reused node may have far more memory than this leaf needs
    if (d->own_records.capacity() > 2 * static_cast<std::size_t>(d->n) + 64) {
      std::vector<int>().swap(d->own_records);
    }
    d->own_records.assign(from.begin(), from.begin() + d->n);
  };
  fill(node->left, scratch_left_);
  fill(node->right, scratch_right_);
  daughters_lack_records_ = false;
}

void Chain::leaves(Node* node, std::vector<Node*>& out) const {
  if (node->is_leaf) {
    out.push_back(node);
  } else {
    leaves(node->left, out);
    leaves(node->right, out);
  }
}

void Chain::growable_leaves(Node* root, std::vector<Node*>& out) {
  leaves(root, out);
  out.erase(std::remove_if(out.begin(), out.end(), [this](Node* leaf) { return !is_growable(leaf); }), out.end());
}

// Can the grow step split this leaf? It needs two records and a predictor that differs between them. The tree prior
// gives a leaf that cannot be split a split probability of 0.
bool Chain::is_growable(Node* leaf) {
  return leaf->n >= 2 && (every_pair_can_split_ || has_split_predictor(leaf));
}

// Is there a predictor that can split the node? Stops at the first one; their list is made when the node is to be split
bool Chain::has_split_predictor(Node* node) {
  if (node->num_predictors >= 0) {
    return node->num_predictors > 0;
  }
  if (node->can_grow < 0) {
    const bool restricted = allowed_by_constraints(node);
    const auto found = [&](int j) { return (!restricted || allowed_[j]) && can_split(node, j); };
    const std::vector<int>& candidates = nearest_list(node);
    node->can_grow = std::any_of(candidates.begin(), candidates.end(), found) ? 1 : 0;
  }
  return node->can_grow == 1;
}

// Whether the first records that go to each daughter of the proposal settle that it can be split, which is so if two of them differ in a predictor. Nearly always they do, and then the daughters'
// lists of records are not needed, as most proposals are rejected. A daughter with one record is settled too.
bool Chain::few_records_show_growable(Node* node) {
  constexpr int FEW = 4;
  int first[2][FEW], num[2] = {0, 0};
  Node* daughters[2] = {node->left, node->right};
  const int* records = node->records().data();
  x_->with_codes(node->split_attribute, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    const Code shift = node->missing_right ? 0 : 1, last_left = static_cast<Code>(node->split_rank + shift);  // see for_split_records
    const int wanted[2] = {std::min(FEW, daughters[0]->n), std::min(FEW, daughters[1]->n)};
    for (int at = 0; num[0] < wanted[0] || num[1] < wanted[1]; at++) {
      const int side = static_cast<Code>(codes[records[at]] + shift) <= last_left ? 0 : 1;
      if (num[side] < wanted[side]) {
        first[side][num[side]++] = records[at];
      }
    }
  });
  for (int side = 0; side < 2; side++) {
    Node* d = daughters[side];
    if (d->n < 2 || d->can_grow == 1) {
      continue;
    }
    const bool restricted = allowed_by_constraints(d);
    const auto differ = [&](int j) {
      return (!restricted || allowed_[j]) && x_->with_codes(j, [&](const auto* codes) {
        using Code = typename std::decay<decltype(codes[0])>::type;
        const Code code = codes[first[side][0]];
        bool any = code == static_cast<Code>(Predictors::MISSING_CODE);  // differs from everything
        for (int k = 1; k < num[side]; k++) {
          any = any || codes[first[side][k]] != code;
        }
        return any;
      });
    };
    const std::vector<int>& candidates = nearest_list(node);
    if (!std::any_of(candidates.begin(), candidates.end(), differ)) {
      return false;
    }
    d->can_grow = 1;
  }
  return true;
}

int Chain::num_growable_daughters(Node* node) {
  if (daughters_lack_records_ && node == proposal_ && !every_pair_can_split_ && !few_records_show_growable(node)) {
    fill_daughter_records(node);
  }
  return (is_growable(node->left) ? 1 : 0) + (is_growable(node->right) ? 1 : 0);
}

void Chain::nodes_above_two_leaves(Node* node, std::vector<Node*>& out) const {
  if (node->is_leaf) {
    return;
  }
  if (node->left->is_leaf && node->right->is_leaf) {
    out.push_back(node);
    return;
  }
  nodes_above_two_leaves(node->left, out);
  nodes_above_two_leaves(node->right, out);
}

void Chain::split_nodes(Node* node, std::vector<Node*>& out) const {
  if (!node->is_leaf) {
    out.push_back(node);
    split_nodes(node->left, out);
    split_nodes(node->right, out);
  }
}

int Chain::num_nodes_above_two_leaves(const Node* node) const {
  if (node->is_leaf) {
    return 0;
  }
  if (node->left->is_leaf && node->right->is_leaf) {
    return 1;
  }
  return num_nodes_above_two_leaves(node->left) + num_nodes_above_two_leaves(node->right);
}

// ---------------------------------------------------------------------------------------------------------------------
// Split rules

// The predictors that can split the closest node above (or the node itself) for which they are known. What cannot split a node cannot split a part of its
// records, and constraints only tighten down the tree, so those that can split the node are among them.
const std::vector<int>& Chain::nearest_list(const Node* node) const {
  for (const Node* a = node; a != nullptr; a = a->parent) {
    if (a->predictors) {
      return *a->predictors;
    }
  }
  return root_predictors_;
}

const std::vector<int>& Chain::split_predictors(Node* node) {
  if (!s_.cache_splits) {
    tabulate_split_predictors(node, scratch_predictors_);
    return scratch_predictors_;
  }
  if (!node->predictors) {
    std::vector<int> found;
    tabulate_split_predictors(node, found);
    node->predictors = std::make_unique<const std::vector<int>>(std::move(found));
  }
  return *node->predictors;
}

void Chain::tabulate_split_predictors(Node* node, std::vector<int>& out) {
  out.clear();
  const bool restricted = allowed_by_constraints(node);
  const auto consider = [&](int j) {
    if ((!restricted || allowed_[j]) && can_split(node, j)) {
      out.push_back(j);
    }
  };
  for (int j : nearest_list(node)) {
    consider(j);
  }
}

// Interaction constraints apply along the whole path: below splits on constrained predictors, a node may split only on
// the predictors that share one group with all of them.
bool Chain::allowed_by_constraints(const Node* node) {
  if (in_group_.empty()) {
    return false;
  }
  bool restricted = false;
  std::fill(allowed_.begin(), allowed_.end(), 0);
  for (const std::vector<char>& group : in_group_) {
    bool has_path = true;
    for (const Node* a = node->parent; a != nullptr; a = a->parent) {
      if (constrained_[a->split_attribute]) {
        restricted = true;
        has_path = has_path && group[a->split_attribute];
      }
    }
    if (has_path) {
      for (std::size_t j = 0; j < allowed_.size(); j++) {
        allowed_[j] = allowed_[j] || group[j];
      }
    }
  }
  return restricted;
}

// Do two of the node's records differ in predictor j? (a missing value differs from everything)
bool Chain::can_split(const Node* node, int j) const {
  if (x_->no_ties(j)) {
    return node->records().size() >= 2;
  }
  return x_->with_codes(j, [node](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    for (std::size_t i = 1; i < node->records().size(); i++) {
      const Code code = codes[node->records()[i]];
      if (code != codes[node->records()[i - 1]] || code == static_cast<Code>(Predictors::MISSING_CODE)) {
        return true;
      }
    }
    return false;
  });
}

int Chain::num_split_predictors(Node* node) {
  if (node->num_predictors < 0) {
    node->num_predictors = static_cast<int>(split_predictors(node).size());
  }
  return node->num_predictors;
}

void Chain::split_prior_weights(const std::vector<int>& predictors) {
  scratch_weights_.resize(predictors.size());
  if (s_.sparse) {  // the split probabilities can be as small as exp(-1000), but relative to each other they still matter where no others can split the node
    double largest = -INF;
    for (int j : predictors) {
      largest = std::max(largest, ln_split_probs_[j]);
    }
    for (std::size_t i = 0; i < predictors.size(); i++) {
      scratch_weights_[i] = ln_split_probs_[predictors[i]] - largest;
    }
    kernels().exps(scratch_weights_.data(), scratch_weights_.data(), static_cast<int>(scratch_weights_.size()));
  } else {
    for (std::size_t i = 0; i < predictors.size(); i++) {
      scratch_weights_[i] = split_prior_[predictors[i]];
    }
  }
  const double total = kernels().sum(scratch_weights_.data(), static_cast<int>(scratch_weights_.size()));
  for (double& w : scratch_weights_) {
    w /= total;
  }
}

double Chain::effective_num_predictors(Node* node) {
  if (split_prior_.empty()) {
    return num_split_predictors(node);
  }
  const std::vector<int>& predictors = split_predictors(node);
  split_prior_weights(predictors);
  const auto at = std::lower_bound(predictors.begin(), predictors.end(), node->split_attribute);
  return 1 / scratch_weights_[at - predictors.begin()];
}

// A predictor that can split the node, drawn from the prior. Most of those that can split all the records can split the node too, so it is drawn from those
// and drawn again if it cannot, which has the same distribution and needs no list of the node's own. The list is made after a few failures. (Whether
// a list is known already must not matter, so that the results do not depend on cache_splits.)
int Chain::draw_split_predictor(Node* node) {
  const bool restricted = allowed_by_constraints(node);
  for (int tries = 0; tries < DRAWS_WITHOUT_LIST; tries++) {
    const int j = draw_root_predictor();
    if ((!restricted || allowed_[j]) && can_split(node, j)) {
      return j;
    }
  }
  const std::vector<int>& predictors = split_predictors(node);
  if (!split_prior_.empty()) {
    split_prior_weights(predictors);
  }
  return draw_from(predictors);
}

void Chain::set_split_prior(std::vector<double> weights) {
  split_prior_ = std::move(weights);
  if (split_prior_.empty()) {
    return;
  }
  split_prior_weights(root_predictors_);
  root_cumulative_.resize(root_predictors_.size());
  std::partial_sum(scratch_weights_.begin(), scratch_weights_.end(), root_cumulative_.begin());
}

// One of those that can split all the records
int Chain::draw_root_predictor() {
  if (split_prior_.empty()) {
    return draw_from(root_predictors_);
  }
  const auto at = std::upper_bound(root_cumulative_.begin(), root_cumulative_.end() - 1, rng_.uniform());
  return root_predictors_[at - root_cumulative_.begin()];
}

// The Dirichlet prior has the parameters theta times base_, and theta / (theta + number of predictors) is Beta(1/2, 1), on a grid as in the package BART
const int THETA_GRID = 1000;
double theta_at(int g, double num_predictors) {
  const double share = (g + 1.0) / (THETA_GRID + 1);
  return num_predictors * share / (1 - share);
}

void Chain::start_sparse_prior() {
  const std::size_t num = root_predictors_.size();
  base_.assign(num, 1.0);
  if (!s_.cov_split_prior.empty()) {
    for (std::size_t i = 0; i < num; i++) {
      base_[i] = s_.cov_split_prior[root_predictors_[i]];
    }
  }
  const double total = std::accumulate(base_.begin(), base_.end(), 0.0);
  std::vector<std::pair<double, int>> different;  // the different means and how many predictors have them
  for (double& b : base_) {
    b = std::max(b / total, 1e-12);
    const auto same = std::find_if(different.begin(), different.end(), [b](const auto& d) { return d.first == b; });
    if (same == different.end()) {
      different.push_back({b, 1});
    } else {
      same->second++;
    }
  }
  ln_prior_of_theta_.resize(THETA_GRID);
  for (int g = 0; g < THETA_GRID; g++) {
    const double theta = theta_at(g, static_cast<double>(num));
    double ln = -0.5 * portable_log((g + 1.0) / (THETA_GRID + 1)) + log_gamma(theta);
    for (const auto& d : different) {
      ln -= d.second * log_gamma(theta * d.first);
    }
    ln_prior_of_theta_[g] = ln;
  }
  split_prob_sums_.assign(x_->p(), 0.0);
  concentrations_.assign(static_cast<std::size_t>(num_iterations_) + 1, static_cast<double>(num));
  ln_split_probs_.assign(x_->p(), -INF);
  std::vector<double> start(x_->p(), 0.0);
  for (std::size_t i = 0; i < num; i++) {
    start[root_predictors_[i]] = base_[i];
    ln_split_probs_[root_predictors_[i]] = portable_log(base_[i]);
  }
  set_split_prior(std::move(start));
}

// Adds to picks_ how often the prior drew predictors that cannot split this node before one that can
void Chain::sample_failed_picks(Node* node) {
  const bool restricted = allowed_by_constraints(node);
  const auto can = [&](int j) { return (!restricted || allowed_[j]) && can_split(node, j); };
  for (int tries = 0; tries < 50; tries++) {
    const int j = draw_root_predictor();
    if (can(j)) {
      return;
    }
    picks_[j].some++;
  }
  // So many failures are a sign that those that can split the node have a small probability p. The number of further failures is geometric, about E / p with E exponential, and may be beyond any number
  // a computer can count to, so it is handled as a logarithm
  const std::vector<int> able = split_predictors(node);
  double largest = -INF, sum = 0;
  for (int j : able) {
    largest = std::max(largest, ln_split_probs_[j]);
  }
  for (int j : able) {
    sum += portable_exp(ln_split_probs_[j] - largest);
  }
  const double ln_p = std::min(0.0, largest + portable_log(sum));
  const double waiting = -portable_log(rng_.uniform());
  const double failures = ln_p > -30 ? std::floor(waiting / -portable_log1p(-std::min(portable_exp(ln_p), 1 - 1e-15))) : INF;
  if (failures < 1000) {
    for (int f = 0; f < static_cast<int>(failures);) {
      const int j = draw_root_predictor();
      if (!can(j)) {
        picks_[j].some++;
        f++;
      }
    }
    return;
  }
  // as many as expected of every predictor, up to a relative error of 1 / sqrt(their number)
  const double ln_failures = std::isinf(failures) ? portable_log(waiting) - ln_p : portable_log(failures);
  for (int j : root_predictors_) {
    if (!std::binary_search(able.begin(), able.end(), j)) {
      const double ln_more = ln_failures + ln_split_probs_[j];
      double& ln_many = picks_[j].ln_many;
      ln_many = std::max(ln_many, ln_more) + portable_log1p(portable_exp(-std::fabs(ln_many - ln_more)));
    }
  }
}

// Draws the split probabilities given the trees, which is a Dirichlet distribution with the numbers of splits on the predictors added to its parameters, and then its concentration. In the
// prior of a tree the predictor of a node is drawn until it can split the node, so the draws before are data too: they are drawn here, as they are not known. During the first half of the
// burn-in the probabilities stay at their mean, so that the trees find the predictors that matter first (Linero 2018).
void Chain::sample_split_probabilities() {
  const std::size_t num = root_predictors_.size();
  if (iteration_ <= (start_ ? 0 : s_.num_burn_in / 2) || num == 0) {  // from given trees, there are splits to learn from at once
    return;
  }
  picks_.assign(x_->p(), Picks());
  node_list_.clear();
  for (const Tree& tree : trees_) {
    split_nodes(tree.root, node_list_);
  }
  for (Node* node : node_list_) {
    picks_[node->split_attribute].some++;
    sample_failed_picks(node);
  }
  double theta = concentrations_[iteration_ - 1];
  // The draws are those of Rng::ln_gamma, in its order. All the logarithms, and then all the exponentials, are computed at once by the kernels, which give
  // the same bits as one at a time: with many predictors they are most of the time of a fit
  const int count = static_cast<int>(num);
  std::vector<double> ln_gammas(num), ln_uniforms(num), shapes(num);
  for (std::size_t i = 0; i < num; i++) {
    const Picks& picks = picks_[root_predictors_[i]];
    if (picks.ln_many > 30) {
      shapes[i] = INF;
      ln_gammas[i] = ln_uniforms[i] = 1;
      continue;
    }
    shapes[i] = theta * base_[i] + picks.some + (picks.ln_many > -INF ? portable_exp(picks.ln_many) : 0);
    ln_gammas[i] = rng_.std_gamma(shapes[i] >= 1 ? shapes[i] : shapes[i] + 1);
    ln_uniforms[i] = shapes[i] >= 1 ? 1 : rng_.uniform();
  }
  kernels().logs(ln_gammas.data(), ln_gammas.data(), count);
  kernels().logs(ln_uniforms.data(), ln_uniforms.data(), count);
  double largest = -INF;
  for (std::size_t i = 0; i < num; i++) {
    if (shapes[i] == INF) {  // a gamma number with a huge shape is this shape, up to a relative error of 1 / sqrt(shape)
      ln_gammas[i] = picks_[root_predictors_[i]].ln_many;
    } else if (!(shapes[i] >= 1)) {
      ln_gammas[i] += ln_uniforms[i] / shapes[i];
    }
    largest = std::max(largest, ln_gammas[i]);
  }
  std::vector<double>& exps = ln_uniforms;
  for (std::size_t i = 0; i < num; i++) {
    exps[i] = ln_gammas[i] - largest;
  }
  kernels().exps(exps.data(), exps.data(), count);
  double total = 0;
  for (const double v : exps) {
    total += v;
  }
  const double ln_total = largest + portable_log(total);
  std::vector<double> probs(x_->p(), 0.0);
  double mean_ln = 0;  // the mean of the logarithms of the probabilities, weighted by base_
  for (std::size_t i = 0; i < num; i++) {
    const double ln = ln_gammas[i] - ln_total;
    mean_ln += base_[i] * ln;
    ln_split_probs_[root_predictors_[i]] = ln;
    exps[i] = ln;
  }
  kernels().exps(exps.data(), exps.data(), count);
  for (std::size_t i = 0; i < num; i++) {
    probs[root_predictors_[i]] = exps[i];
  }
  set_split_prior(std::move(probs));
  // theta: its density on the grid
  std::vector<double>& ln_density = scratch_weights_;
  ln_density.resize(THETA_GRID);
  largest = -INF;
  for (int g = 0; g < THETA_GRID; g++) {
    ln_density[g] = ln_prior_of_theta_[g] + theta_at(g, static_cast<double>(num)) * mean_ln;
    largest = std::max(largest, ln_density[g]);
  }
  for (double& d : ln_density) {
    d -= largest;
  }
  kernels().exps(ln_density.data(), ln_density.data(), THETA_GRID);
  total = 0;
  for (const double d : ln_density) {
    total += d;
  }
  double rest = rng_.uniform() * total;
  int g = 0;
  while (g + 1 < THETA_GRID && rest >= ln_density[g]) {
    rest -= ln_density[g++];
  }
  theta = theta_at(g, static_cast<double>(num));
  concentrations_[iteration_] = theta;
}

// One of the predictors, by the weights that split_prior_weights computed for them if there are any
int Chain::draw_from(const std::vector<int>& predictors) {
  const int num = static_cast<int>(predictors.size());
  if (split_prior_.empty()) {
    return predictors[static_cast<int>(std::floor(rng_.uniform() * num))];
  }
  const double u = rng_.uniform();
  double cumulative = 0;
  for (int i = 0; i < num - 1; i++) {
    cumulative += scratch_weights_[i];
    if (u < cumulative) {
      return predictors[i];
    }
  }
  return predictors[num - 1];
}

// The cuts of the uniform grid that split the node's records (each daughter gets one): min <= cut < max over the
// node's values. Counted and drawn with the same arithmetic.
Chain::GridRange Chain::grid_range(const Node* node) const {
  const int j = node->split_attribute;
  const std::pair<int, int> ranks = x_->with_codes(j, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    // adding 1 makes the code of a missing value 0, which is never above the largest; subtracted again, it is the largest, never below the smallest
    Code smallest = static_cast<Code>(Predictors::MISSING_CODE), largest = 0;
    for (int i : node->records()) {
      smallest = std::min(smallest, codes[i]);
      largest = std::max(largest, static_cast<Code>(codes[i] + 1));
    }
    return largest == 0 ? std::make_pair(0, -1) : std::make_pair(static_cast<int>(smallest), static_cast<int>(largest) - 1);
  });
  const double lowest = ranks.second < 0 ? INF : x_->distinct_value(j, ranks.first), highest = ranks.second < 0 ? -INF : x_->distinct_value(j, ranks.second);
  const double step = x_->range(j) / (s_.num_cuts + 1);
  if (!(highest > lowest) || !(step > 0) || std::isinf(step)) {
    return {1, 0};
  }
  GridRange range;
  range.first = static_cast<int>(std::max(1.0, std::min(s_.num_cuts + 1.0, std::ceil((lowest - x_->min(j)) / step) - 1)));
  range.last = static_cast<int>(std::max(0.0, std::min(s_.num_cuts + 0.0, std::ceil((highest - x_->min(j)) / step) + 1)));
  while (range.first <= range.last && grid_cut(j, range.first) < lowest) {
    range.first++;
  }
  while (range.last >= range.first && grid_cut(j, range.last) >= highest) {
    range.last--;
  }
  return range;
}

Node::Slot* Chain::split_count_slot(Node* node, int j) {
  if (!s_.cache_splits || node->n < MIN_RECORDS_TO_CACHE_COUNTS) {
    return nullptr;
  }
  if (node->split_counts.empty()) {
    node->split_counts.resize(std::min(x_->p(), MAX_COUNT_SLOTS));
  }
  return &node->split_counts[j % node->split_counts.size()];
}

bool Chain::draw_split_value(Node* node) {
  const int j = node->split_attribute;
  if (s_.num_cuts > 0) {
    const GridRange range = grid_range(node);
    if (!range.empty()) {
      node->num_split_values = range.last - range.first + 1;
      node->num_split_values_of = j;
      node->split_value = grid_cut(j, range.first + static_cast<int>(std::floor(rng_.uniform() * node->num_split_values)));
      node->split_rank = x_->last_rank_at_most(j, node->split_value);
      return true;
    }
  }
  Node::Slot* slot = split_count_slot(node, j);
  bool known = slot != nullptr && slot->attribute == j;
  SplitTabulator::Count count;
  if (known) {
    count = slot->count;
  } else if (x_->no_ties(j)) {
    count = tabulator_.count_without_ties(node->records(), j);
    known = true;
    if (slot != nullptr) {
      *slot = {j, count};
    }
  } else {
    count = tabulator_.tabulate(node->records(), j);
    if (slot != nullptr) {
      *slot = {j, count};
    }
  }
  node->num_split_values = count.num_candidates();
  node->num_split_values_of = j;
  if (node->num_split_values == 0) {
    return false;
  }
  const int index = static_cast<int>(std::floor(rng_.uniform() * node->num_split_values));
  node->split_rank = known ? tabulator_.find_candidate(node->records(), j, count, index) : tabulator_.candidate(index);
  node->split_value = x_->distinct_value(j, node->split_rank);
  return true;
}

double Chain::score_split_values(Node* node) {
  const int j = node->split_attribute, distinct = x_->num_distinct(j);
  double missing_sum = 0;
  int num_missing = 0;
  // the records and the sum of the residuals of every value that occurs, ascending
  const bool by_table = node->n * 4LL > distinct;
  rank_totals_.clear();
  if (by_table) {
    rank_table_.assign(distinct, {0, 0, 0.0});
  }
  x_->with_codes(j, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    for (int i : node->records()) {
      if (codes[i] == static_cast<Code>(Predictors::MISSING_CODE)) {
        missing_sum += residuals_[i];
        num_missing++;
      } else if (by_table) {
        rank_table_[codes[i]].sum += residuals_[i];
        rank_table_[codes[i]].count++;
      } else {
        rank_totals_.push_back({static_cast<int>(codes[i]), 1, residuals_[i]});
      }
    }
  });
  if (by_table) {
    for (int rank = 0; rank < distinct; rank++) {
      if (rank_table_[rank].count > 0) {
        rank_totals_.push_back({rank, rank_table_[rank].count, rank_table_[rank].sum});
      }
    }
  } else {
    // equal ranks in an order that does not depend on the sorting algorithm, so that the sums do not either
    std::sort(rank_totals_.begin(), rank_totals_.end(), [](const RankTotal& a, const RankTotal& b) { return a.rank != b.rank ? a.rank < b.rank : a.sum < b.sum; });
    std::size_t num = 0;
    for (const RankTotal& r : rank_totals_) {
      if (num > 0 && rank_totals_[num - 1].rank == r.rank) {
        rank_totals_[num - 1].sum += r.sum;
        rank_totals_[num - 1].count++;
      } else {
        rank_totals_[num++] = r;
      }
    }
    rank_totals_.resize(num);
  }
  double total = missing_sum;
  for (const RankTotal& r : rank_totals_) {
    total += r.sum;
  }
  const double v = sigsq_ + node->n * sigsq_mu_, factor = sigsq_mu_ / (2 * sigsq_), without = total * total / v;
  double s_l = node->missing_right ? 0 : missing_sum;
  int n_l = node->missing_right ? 0 : num_missing;
  scored_splits_.clear();
  double largest = -INF;
  const auto score = [&](int rank, int cut) {  // as in ln_likelihood_ratio_grow
    const double s_r = total - s_l, v_l = sigsq_ + n_l * sigsq_mu_, v_r = sigsq_ + (node->n - n_l) * sigsq_mu_;
    const double ln_ratio = 0.5 * portable_log((sigsq_ / v_l) * (v / v_r)) + factor * (s_l * s_l / v_l + s_r * s_r / v_r - without);
    largest = std::max(largest, ln_ratio);
    scored_splits_.push_back({rank, cut, ln_ratio});
  };
  const auto add_left = [&](const RankTotal& r) {
    s_l += r.sum;
    n_l += r.count;
  };
  const int num = static_cast<int>(rank_totals_.size());
  const GridRange range = s_.num_cuts > 0 ? grid_range(node) : GridRange{1, 0};
  if (range.empty()) {
    // the values but the largest, or if there are many every step-th of them
    const int step = std::max(1, (num - 1) / SPLIT_VALUES_IN_WARM_START);
    int next = static_cast<int>(cut_offset_ * std::min(step, num - 1));
    for (int k = 0; k + 1 < num; k++) {
      add_left(rank_totals_[k]);
      if (k == next) {
        score(rank_totals_[k].rank, 0);
        next += step;
      }
    }
  } else {
    int k = 0;
    for (int cut = range.first; cut <= range.last; cut++) {
      const double value = grid_cut(j, cut);
      for (; k < num && x_->distinct_value(j, rank_totals_[k].rank) <= value; k++) {
        add_left(rank_totals_[k]);
      }
      score(-1, cut);
    }
  }
  if (scored_splits_.empty()) {
    return NaN;
  }
  double sum = 0;
  for (ScoredSplit& s : scored_splits_) {
    s.ratio = portable_exp(s.ratio - largest);
    sum += s.ratio;
  }
  return largest + portable_log(sum / static_cast<double>(scored_splits_.size()));
}

void Chain::draw_scored_split_value(Node* node) {
  double total = 0;
  for (const ScoredSplit& s : scored_splits_) {
    total += s.ratio;
  }
  double rest = rng_.uniform() * total;
  std::size_t k = 0;
  while (k + 1 < scored_splits_.size() && rest >= scored_splits_[k].ratio) {
    rest -= scored_splits_[k++].ratio;
  }
  const int j = node->split_attribute;
  if (scored_splits_[k].rank >= 0) {
    node->split_rank = scored_splits_[k].rank;
    node->split_value = x_->distinct_value(j, node->split_rank);
  } else {
    node->split_value = grid_cut(j, scored_splits_[k].cut);
    node->split_rank = x_->last_rank_at_most(j, node->split_value);
  }
}

// Draws a tree from the root down (He & Hahn 2023): a node becomes a leaf with the weight of a leaf in the tree prior, or is split with the weight of a
// split times the mean likelihood ratio of the split values of a predictor. Only for the start of a chain, as it is not a step of a Markov chain with the
// posterior as its stationary distribution.
void Chain::grow_from_root(Tree& tree) {
  Node* root = tree.root;
  if (!root->is_leaf) {
    release_daughters(root);
  }
  tree.value.assign(LeafFit::MIN_VALUES, 0.0);
  tree.free_slots = {3, 2, 1, 0};
  std::deque<Node*> to_visit{root};
  std::vector<double> weights, means;
  while (!to_visit.empty()) {
    Node* node = to_visit.front();
    to_visit.pop_front();
    if (!is_growable(node)) {
      continue;
    }
    const double split_prob = s_.alpha / portable_pow(1.0 + node->depth, s_.beta);
    const std::vector<int> predictors = split_predictors(node);
    if (!split_prior_.empty()) {
      split_prior_weights(predictors);
      weights = scratch_weights_;
    } else {
      weights.assign(predictors.size(), 1.0);
    }
    double largest = 0;  // of the logarithms of the ratios; 0 is that of a leaf
    const double total_weight = std::accumulate(weights.begin(), weights.end(), 0.0);
    means.resize(predictors.size());
    node->missing_right = !(rng_.uniform() < 0.5);
    cut_offset_ = rng_.uniform();  // which of the split values are scored, if there are many
    for (std::size_t k = 0; k < predictors.size(); k++) {
      node->split_attribute = predictors[k];
      means[k] = score_split_values(node);
      if (!std::isnan(means[k])) {
        largest = std::max(largest, means[k]);
      }
    }
    const double as_leaf = (1 - split_prob) * portable_exp(-largest);
    double total = as_leaf;
    for (std::size_t k = 0; k < predictors.size(); k++) {
      weights[k] = std::isnan(means[k]) ? 0 : split_prob * weights[k] / total_weight * portable_exp(means[k] - largest);
      total += weights[k];
    }
    double rest = rng_.uniform() * total - as_leaf;
    std::size_t chosen = predictors.size();
    for (std::size_t k = 0; k < predictors.size() && rest >= 0; k++) {
      rest -= weights[k];
      if (weights[k] > 0) {
        chosen = k;
      }
    }
    node->split_attribute = -1;
    if (chosen == predictors.size()) {
      continue;
    }
    node->split_attribute = predictors[chosen];
    score_split_values(node);
    draw_scored_split_value(node);
    node->is_leaf = false;
    node->left = new_node(node);
    node->right = new_node(node);
    partition(node);
    fill_daughter_records(node);
    to_visit.push_back(node->left);
    to_visit.push_back(node->right);
  }
  number_leaves(tree, root);
}

int Chain::num_split_values(Node* node) {
  const int j = node->split_attribute;
  if (node->num_split_values_of == j) {
    return node->num_split_values;
  }
  int num = 0;
  if (s_.num_cuts > 0) {
    const GridRange range = grid_range(node);
    num = range.empty() ? 0 : range.last - range.first + 1;
  }
  if (num == 0) {
    Node::Slot* slot = split_count_slot(node, j);
    if (slot != nullptr && slot->attribute == j) {
      num = slot->count.num_candidates();
    } else {
      const SplitTabulator::Count count = tabulator_.count(node->records(), j);
      if (slot != nullptr) {
        *slot = {j, count};
      }
      num = count.num_candidates();
    }
  }
  node->num_split_values = num;
  node->num_split_values_of = j;
  return num;
}

bool Chain::is_possible_rule(Node* node) {
  const int j = node->split_attribute;
  const double value = node->split_value;
  const std::vector<int>& predictors = split_predictors(node);
  if (!std::binary_search(predictors.begin(), predictors.end(), j)) {
    return false;
  }
  if (s_.num_cuts > 0) {
    const GridRange range = grid_range(node);
    if (!range.empty()) {
      const int k = static_cast<int>(std::lround((value - x_->min(j)) / (x_->range(j) / (s_.num_cuts + 1))));
      return k >= range.first && k <= range.last && grid_cut(j, k) == value;
    }
  }
  // one of the node's values, but not the largest
  const int rank = x_->last_rank_at_most(j, value);
  if (rank < 0 || x_->distinct_value(j, rank) != value) {
    return false;
  }
  const std::pair<int, int> around = x_->with_codes(j, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    int found = 0, larger = 0;
    for (int i : node->records()) {
      found += codes[i] == static_cast<Code>(rank) ? 1 : 0;
      larger += codes[i] > static_cast<Code>(rank) && codes[i] != static_cast<Code>(Predictors::MISSING_CODE) ? 1 : 0;
    }
    return std::make_pair(found, larger);
  });
  return around.first > 0 && around.second > 0;
}

}  // namespace bart

namespace bart {

// ---------------------------------------------------------------------------------------------------------------------
// For the extensions (bart_augment.h)

void Chain::set_extension(std::unique_ptr<ChainExtension> extension) { extension_ = std::move(extension); }

void Chain::fix_sigsq(double sigsq) {
  if (!(sigsq > 0) || std::isinf(sigsq)) {
    throw std::invalid_argument("sigma^2 must be positive");
  }
  fixed_sigsq_ = true;
  fixed_sigsq_value_ = sigsq;
  sigsq_ = sigsq;
}

void Chain::set_sigsq(double sigsq) {
  fix_sigsq(sigsq);
  sigsqs_[iteration_] = sigsq;
}

void Chain::tree_fits(std::vector<double>& out) {
  complete_residuals();
  out.resize(n_);
  for (int i = 0; i < n_; i++) {
    out[i] = y_trans_[i] - residuals_[i];
  }
}

void Chain::set_working_response(const std::vector<double>& y) {
  if (static_cast<int>(y.size()) != n_) {
    throw std::invalid_argument("the working response has the wrong length");
  }
  for (int i = 0; i < n_; i++) {
    residuals_[i] += y[i] - y_trans_[i];
    y_trans_[i] = y[i];
  }
}

void Chain::set_weights(const std::vector<double>& w) {
  if (static_cast<int>(w.size()) != n_) {
    throw std::invalid_argument("the weights have the wrong length");
  }
  if (s_.log_variance_leaves || s_.log_rate_leaves || s_.num_warm_start > 0) {
    throw std::invalid_argument("weights cannot be combined with variance or rate leaves or a warm start");
  }
  for (double v : w) {
    if (!(v >= 0) || std::isinf(v)) {
      throw std::invalid_argument("the weights must be finite and not negative");
    }
  }
  weights_ = w;
  custom_ = true;
}

void Chain::set_counts(const std::vector<double>& u) {
  if (static_cast<int>(u.size()) != n_) {
    throw std::invalid_argument("the counts have the wrong length");
  }
  if (!s_.log_rate_leaves || iteration_ >= 0) {
    throw std::invalid_argument("counts need rate leaves and must be set before the first iteration");
  }
  double total = 0;
  for (double v : u) {
    if (!(v >= 0) || std::isinf(v) || v != std::floor(v)) {
      throw std::invalid_argument("the counts must be whole numbers and not negative");
    }
    total += v;
  }
  if (total > MAX_TOTAL_COUNT) {
    throw std::invalid_argument("the counts add up to more than 1e11, too many for the likelihood to be computed accurately");
  }
  counts_ = u;
  ln_gammas_.assign(static_cast<std::size_t>(std::min(total, MAX_LN_GAMMAS)) + 1, NaN);
}

// Gaussian leaves with weights: the leaf value mu ~ N(0, sigsq_mu) and the residuals r_i ~ N(mu, sigma^2 / w_i). With weight = sum w_i and sum = sum w_i r_i,
// the marginal likelihood is, but for factors that are the same for every tree, sqrt(sigma^2 / v) exp(sigsq_mu sum^2 / (2 sigma^2 v)), v = sigma^2 + weight sigsq_mu.
// Variance leaves: exp(r_i) / s^2 ~ chi^2_1 with s^2 ~ InvGamma(a, b); with sum = sum exp(r_i) and weight their number, the marginal likelihood is, but for such
// factors, b^a / Gamma(a) Gamma(a + weight / 2) / (b + sum / 2)^(a + weight / 2).
// Rate leaves: T_i ~ Exp(lambda Lambda_i), Lambda_i = exp(the other trees), lambda ~ Gamma(a, b); with sum = sum T_i Lambda_i = sum exp(-r_i) and weight their
// number, the marginal likelihood is, but for factors the same for every tree, b^a / Gamma(a) Gamma(a + weight) / (b + sum)^(a + weight).
// With counts u_i the likelihood of record i is (lambda Lambda_i)^(u_i) exp(-v_i lambda Lambda_i), and the same holds with weight = sum u_i, which may be 0.
double Chain::ln_gamma_of_leaf(double weight) {
  if (!(weight < static_cast<double>(ln_gammas_.size()))) {  // a large sum of counts
    return log_gamma(s_.variance_leaf_shape + weight);
  }
  double& known = ln_gammas_[static_cast<std::size_t>(weight)];
  if (std::isnan(known)) {
    known = log_gamma(s_.variance_leaf_shape + (s_.log_rate_leaves ? weight : 0.5 * weight));
  }
  return known;
}

double Chain::ln_leaf(double weight, double sum) {
  if (s_.log_rate_leaves) {
    const double a = s_.variance_leaf_shape + weight;
    return ln_variance_leaf_prior_ + ln_gamma_of_leaf(weight) - a * portable_log(s_.variance_leaf_rate + sum);
  }
  if (s_.log_variance_leaves) {
    const double a = s_.variance_leaf_shape + 0.5 * weight;
    return ln_variance_leaf_prior_ + ln_gamma_of_leaf(weight) - a * portable_log(s_.variance_leaf_rate + 0.5 * sum);
  }
  const double v = sigsq_ + weight * sigsq_mu_;
  return 0.5 * portable_log(sigsq_ / v) + sigsq_mu_ / (2 * sigsq_) * (sum * sum / v);
}

void Chain::sample_custom_leaf(Tree& tree, Node* node) {
  const double sum = response_sum(node), weight = node->weight;
  if (s_.log_rate_leaves) {
    // the logarithm of lambda ~ Gamma(a + weight, b + sum)
    node->y_avg = weight > 0 ? -portable_log(sum / weight) : NaN;
    node->leaf_value = rng_.ln_gamma(s_.variance_leaf_shape + weight) - portable_log(s_.variance_leaf_rate + sum);
  } else if (s_.log_variance_leaves) {
    // the logarithm of s^2 ~ InvGamma(a + n / 2, b + sum / 2)
    node->y_avg = portable_log(sum / weight);
    node->leaf_value = portable_log(s_.variance_leaf_rate + 0.5 * sum) - rng_.ln_gamma(s_.variance_leaf_shape + 0.5 * weight);
  } else {
    const double variance = 1 / (1 / sigsq_mu_ + weight / sigsq_);
    node->y_avg = weight > 0 ? sum / weight : NaN;
    node->leaf_value = rng_.normal((mu_mu_ / sigsq_mu_ + sum / sigsq_) * variance, variance);
  }
  tree.value[node->slot] = node->leaf_value;
}

void Chain::custom_sums(Node* node) {
  double sum = 0, weight = 0;
  if (s_.log_variance_leaves || s_.log_rate_leaves) {
    const double* __restrict e = exps_.data();
    for (int i : node->records()) {
      sum += e[i];
    }
    weight = node->n;
    if (!counts_.empty()) {
      weight = 0;
      for (int i : node->records()) {
        weight += counts_[i];
      }
    }
  } else {
    for (int i : node->records()) {
      sum += weights_[i] * residuals_[i];
      weight += weights_[i];
    }
  }
  node->sum = sum;
  node->weight = weight;
  node->has_sum = true;
}

}  // namespace bart
