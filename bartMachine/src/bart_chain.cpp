#include "bart_core.h"
#include "bart_chain.h"

#include "bart_kernels.h"

#include <algorithm>

namespace bart {

namespace {

const int MIN_RECORDS_TO_CACHE_COUNTS = 32;  // smaller nodes are cheaper to tabulate again
const int MAX_COUNT_SLOTS = 16;
const double RESPONSE_HALF_RANGE = 0.5;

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

  // leaves, predictors and split values are counted, and none exceeds n, p or num_cuts
  ln_counts_.resize(static_cast<std::size_t>(std::max({n_, x_->p(), s_.num_cuts})) + 2);
  for (std::size_t i = 0; i < ln_counts_.size(); i++) {
    ln_counts_[i] = std::log(static_cast<double>(i));
  }
  ln_one_minus_split_prob_.resize(102);
  for (int d = 0; d < 102; d++) {
    ln_one_minus_split_prob_[d] = std::log(1 - s_.alpha / std::pow(1.0 + d, s_.beta));
  }
  depth_prior_.resize(101);
  for (int d = 0; d <= 100; d++) {
    depth_prior_[d] = std::log(s_.alpha) + 2 * std::log(1 - s_.alpha / std::pow(2.0 + d, s_.beta)) -
                      std::log(std::pow(1.0 + d, s_.beta) - s_.alpha);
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
  sum_of_fits_.assign(n_, 0.0);
  residuals_.assign(n_, 0.0);
  scratch_left_.resize(n_);
  scratch_right_.resize(n_);
  scratch_y_left_.resize(n_);
  scratch_y_right_.resize(n_);
  sigsqs_.assign(static_cast<std::size_t>(num_iterations_) + 1, 1.0);
  num_leaves_.assign(static_cast<std::size_t>(num_iterations_) + 1, 0);
  mh_record_.assign((static_cast<std::size_t>(num_iterations_) + 1) * s_.num_trees, 0);
}

void Chain::accumulate_in_sample() {
  in_sample_ = true;
  in_sample_hi_.assign(n_, 0.0);
  in_sample_lo_.assign(n_, 0.0);
  kept_sum_.assign(n_, 0.0);
}

// ---------------------------------------------------------------------------------------------------------------------
// The sweep over the trees

bool Chain::iterate() {
  if (done()) {
    return false;
  }
  iteration_++;
  if (iteration_ == 0) {
    setup();
    node_list_.clear();
    for (const Tree& tree : trees_) {
      leaves(tree.root, node_list_);
    }
    num_leaves_[0] = static_cast<int>(node_list_.size());
    keep_if_wanted();
    return !done();
  }
  add_last_fit();
  if (s_.classification) {
    sample_latent_responses();
  }
  want_kept_sum_ = in_sample_ && is_kept(iteration_);
  if (want_kept_sum_) {
    std::fill(kept_sum_.begin(), kept_sum_.end(), 0.0);
  }
  for (int m = 0; m < s_.num_trees; m++) {
    sample_tree(m);
    Tree& tree = trees_[m];
    sample_leaf_values(tree, tree.root);
    not_added_ = &tree;
    if (want_kept_sum_) {
      kernels().add_fit(n_, kept_sum_.data(), tree.fit());
    }
  }
  keep_if_wanted();
  if (!s_.classification) {
    sample_sigsq();
  }
  return !done();
}

void Chain::setup() {
  sigsq_ = s_.classification ? 1 : rng_.inverse_gamma(s_.nu / 2, 2 / (s_.nu * lambda_));
  sigsqs_[0] = sigsq_;

  for (int m = 0; m < s_.num_trees; m++) {
    Node* stump = new_node(nullptr);
    stump->records.resize(n_);
    for (int i = 0; i < n_; i++) {
      stump->records[i] = i;
    }
    stump->n = n_;
    stump->missing_right = !(rng_.uniform() < 0.5);
    trees_[m].root = stump;
    trees_[m].leaf_of.assign(n_, 0);
    trees_[m].value.assign(LeafFit::MIN_VALUES, 0.0);
    trees_[m].free_slots = {3, 2, 1};
  }
  if (!s_.dispersed_starts) {
    return;
  }
  residuals_ = y_trans_;
  for (Tree& tree : trees_) {
    grow_from_prior(tree.root);
  }
  for (Tree& tree : trees_) {
    tree.free_slots.push_back(0);
    number_leaves(tree, tree.root);
    node_list_.clear();
    leaves(tree.root, node_list_);
    for (Node* leaf : node_list_) {
      leaf->leaf_value = rng_.normal(mu_mu_, sigsq_mu_);
      tree.value[leaf->slot] = leaf->leaf_value;
    }
    kernels().add_fit(n_, sum_of_fits_.data(), tree.fit());
  }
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
  for (int i : node->records) {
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

// Completes sum_of_fits_ at the end of an iteration
void Chain::add_last_fit() {
  if (not_added_ != nullptr) {
    kernels().add_fit(n_, sum_of_fits_.data(), not_added_->fit());
    not_added_ = nullptr;
  }
}

// Grows a stump into a draw from the tree prior, breadth first. Only nodes that the grow step could grow are split, and
// the split rule is drawn as the grow step draws it.
void Chain::grow_from_prior(Node* root) {
  std::deque<Node*> to_visit{root};
  while (!to_visit.empty()) {
    Node* node = to_visit.front();
    to_visit.pop_front();
    if (node->n < 2 || num_split_predictors(node) == 0) {
      continue;
    }
    if (rng_.uniform() >= s_.alpha / std::pow(1.0 + node->depth, s_.beta)) {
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
  if (!is_kept(iteration_)) {
    return;
  }
  for (const Tree& tree : trees_) {
    flatten(tree.root);
  }
  if (in_sample_) {
    if (!want_kept_sum_) {  // the starting trees
      std::fill(kept_sum_.begin(), kept_sum_.end(), 0.0);
      for (const Tree& tree : trees_) {
        kernels().add_fit(n_, kept_sum_.data(), tree.fit());
      }
    }
    for (int i = 0; i < n_; i++) {
      const double f = y_->scale.to_response(kept_sum_[i]);
      const double s = in_sample_hi_[i] + f;
      in_sample_lo_[i] += two_sum_error(in_sample_hi_[i], f, s);
      in_sample_hi_[i] = s;
    }
  }
  num_kept_so_far_++;
}

void Chain::flatten(const Node* root) {
  queue_.assign(1, root);
  for (std::size_t at = 0; at < queue_.size(); at++) {
    const Node* node = queue_[at];
    kept_.split_attribute.push_back(node->is_leaf ? -1 : node->split_attribute);
    kept_.value.push_back(node->is_leaf ? node->leaf_value : node->split_value);
    kept_.left_child.push_back(node->is_leaf ? -1 : static_cast<int>(queue_.size()));
    kept_.missing_right.push_back(!node->is_leaf && node->missing_right);
    if (node->is_leaf) {
      kept_.leaf_y_avg.push_back(node->y_avg);
    } else {
      queue_.push_back(node->left);
      queue_.push_back(node->right);
    }
  }
  kept_.tree_start.push_back(static_cast<int>(kept_.split_attribute.size()));
}

void Chain::sample_latent_responses() {
  for (int i = 0; i < n_; i++) {
    y_trans_[i] = sample_latent_response(sum_of_fits_[i], y_->y[i]);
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
  // what this tree sees: the response less the sum of the other trees (Chipman et al. 2010, formula 12). The same pass
  // adds the new fit of the tree before to the running sum and takes the old fit of this one out
  Tree& tree = trees_[m];
  kernels().next_residuals(n_, y_trans_.data(), sum_of_fits_.data(), residuals_.data(),
                           not_added_ ? not_added_->fit() : LeafFit{nullptr, nullptr, 0}, tree.fit());
  not_added_ = nullptr;

  Node* root = tree.root;
  reset_sums(root);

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
  const bool accepted = std::log(rng_.uniform()) < log_r;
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
  const double variance = 1 / (1 / sigsq_mu_ + node->n / sigsq_);
  node->y_avg = response_sum(node) / node->n;
  const double mean = (mu_mu_ / sigsq_mu_ + node->n / sigsq_ * node->y_avg) * variance;
  node->leaf_value = rng_.normal(mean, variance);
  tree.value[node->slot] = node->leaf_value;
}

void Chain::sample_sigsq() {
  // residuals_ is the response less all trees but the last
  const Tree& last = trees_.back();
  for (int i = 0; i < n_; i++) {
    residuals_[i] -= last.value[last.leaf_of[i]];
  }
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
  const double prob_grow = root->is_leaf ? 1 : s_.prob_grow;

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
  const double ln_p = std::log(effective_num_predictors(node));
  const double ln_n = ln_count(num_split_values(node));
  const double ln_transition =
      std::log(s_.prob_prune / prob_grow) + (ln_count(b) + ln_p + ln_n -
                                             ln_count(num_nodes_above_two_leaves(root)));
  return ln_transition + ln_likelihood_ratio_grow(node) + ln_structure_ratio_grow(node, num_growable_daughters(node));
}

double Chain::propose_prune(Node* root) {
  node_list_.clear();
  nodes_above_two_leaves(root, node_list_);
  const int w = static_cast<int>(node_list_.size());
  Node* node = node_list_[static_cast<int>(std::floor(rng_.uniform() * w))];
  step_ = Step::prune;
  proposal_ = node;
  const double prob_grow = node->parent == nullptr ? 1 : s_.prob_grow;
  // the leaves the reverse step could pick: those of the tree, with the node in place of its daughters
  node_list_.clear();
  growable_leaves(root, node_list_);
  const int num_daughters = num_growable_daughters(node);
  const int b_star = static_cast<int>(node_list_.size()) - num_daughters + 1;
  const double ln_transition = std::log(prob_grow / s_.prob_prune) +
                               (ln_count(w) - ln_count(b_star) -
                                std::log(effective_num_predictors(node)) -
                                ln_count(num_split_values(node)));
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
    const auto ln_var = [this](int n) { return std::log(sigsq_ + n * sigsq_mu_); };
    const double a = ln_var(n_1) + ln_var(n_2) - ln_var(n_1_star) - ln_var(n_2_star);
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
      for (int i : of->records) {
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
  ln_carried_ += std::log(static_cast<double>(g)) - std::log(static_cast<double>(now.second - now.first));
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
  if (node->is_leaf) {
    const double s = response_sum(node);
    const double v = sigsq_ + node->n * sigsq_mu_;
    return -0.5 * std::log(v) + sigsq_mu_ / (2 * sigsq_) * (s * s / v) +
           (is_growable(node) ? ln_one_minus_split_prob(node->depth) : 0);
  }
  const double ln_rule = is_top ? 0 : -std::log(effective_num_predictors(node)) - ln_count(num_split_values(node));
  return ln_rule + ln_subtree(node->left, false) + ln_subtree(node->right, false);
}

void Chain::accept(Tree& tree) {
  Node* node = proposal_;
  // the records whose leaf changes get its new slot; leaves that stay keep theirs
  const auto assign = [&tree](const Node* leaf, int slot) {
    for (int i : leaf->records) {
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
  const int n = node->n, n_l = node->left->n, n_r = node->right->n;
  const double s = response_sum(node), s_l = response_sum(node->left), s_r = response_sum(node->right);
  const double v = sigsq_ + n * sigsq_mu_, v_l = sigsq_ + n_l * sigsq_mu_, v_r = sigsq_ + n_r * sigsq_mu_;
  const double c = 0.5 * (std::log(sigsq_) + std::log(v) - std::log(v_l) - std::log(v_r));
  return c + sigsq_mu_ / (2 * sigsq_) * (s_l * s_l / v_l + s_r * s_r / v_r - s * s / v);
}

double Chain::ln_structure_ratio_grow(Node* node, int num_growable) {
  // the table has both daughters growable: take out those that are not
  return depth_prior_[std::min(node->depth, 100)] - (2 - num_growable) * ln_one_minus_split_prob(node->depth + 1) -
         std::log(effective_num_predictors(node)) - ln_count(num_split_values(node));
}

double Chain::ln_one_minus_split_prob(int depth) const {
  return depth < 102 ? ln_one_minus_split_prob_[depth] : std::log(1 - s_.alpha / std::pow(1.0 + depth, s_.beta));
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
  node->records.clear();
  node->n = 0;
  node->has_sum = false;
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

void Chain::reset_sums(Node* node) {
  node->has_sum = false;
  if (!node->is_leaf) {
    reset_sums(node->left);
    reset_sums(node->right);
  }
}

double Chain::response_sum(Node* node) {
  if (!node->has_sum) {
    node->sum = kernels().sum_at(residuals_.data(), node->records.data(), node->n);
    node->has_sum = true;
  }
  return node->sum;
}

// Calls write(at, goes_left) for the node's records 0, 1, ... in their order
template <class Write>
void Chain::for_split_records(const Node* node, Write write) const {
  const int* records = node->records.data();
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
  node->left->has_sum = node->right->has_sum = true;
  daughters_lack_records_ = true;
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
    if (d->records.capacity() > 2 * static_cast<std::size_t>(d->n) + 64) {
      std::vector<int>().swap(d->records);
    }
    d->records.assign(from.begin(), from.begin() + d->n);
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
  return leaf->n >= 2 && (every_pair_can_split_ || num_split_predictors(leaf) > 0);
}

int Chain::num_growable_daughters(Node* node) {
  if (daughters_lack_records_ && node == proposal_ && !every_pair_can_split_ && (node->left->n >= 2 || node->right->n >= 2)) {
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

const std::vector<int>& Chain::split_predictors(Node* node) {
  if (!s_.cache_splits) {
    tabulate_split_predictors(node, scratch_predictors_);
    return scratch_predictors_;
  }
  if (!node->predictors) {
    if (node->parent != nullptr) {
      split_predictors(node->parent);  // its list is the starting point
    }
    std::vector<int> found;
    tabulate_split_predictors(node, found);
    // lists never change, so a node that lost no predictor shares its parent's
    if (node->parent != nullptr && found.size() == node->parent->predictors->size()) {
      node->predictors = node->parent->predictors;
    } else {
      node->predictors = std::make_shared<const std::vector<int>>(std::move(found));
    }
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
  if (s_.cache_splits && node->parent != nullptr) {
    // what cannot split the parent's records cannot split a part of them, and constraints only tighten down the tree
    for (int j : *node->parent->predictors) {
      consider(j);
    }
  } else {
    for (int j = 0; j < x_->p(); j++) {
      consider(j);
    }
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
    return node->records.size() >= 2;
  }
  return x_->with_codes(j, [node](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    for (std::size_t i = 1; i < node->records.size(); i++) {
      const Code code = codes[node->records[i]];
      if (code != codes[node->records[i - 1]] || code == static_cast<Code>(Predictors::MISSING_CODE)) {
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
  for (std::size_t i = 0; i < predictors.size(); i++) {
    scratch_weights_[i] = s_.cov_split_prior[predictors[i]];
  }
  const double total = kernels().sum(scratch_weights_.data(), static_cast<int>(scratch_weights_.size()));
  for (double& w : scratch_weights_) {
    w /= total;
  }
}

double Chain::effective_num_predictors(Node* node) {
  if (s_.cov_split_prior.empty()) {
    return num_split_predictors(node);
  }
  const std::vector<int>& predictors = split_predictors(node);
  split_prior_weights(predictors);
  const auto at = std::lower_bound(predictors.begin(), predictors.end(), node->split_attribute);
  return 1 / scratch_weights_[at - predictors.begin()];
}

int Chain::draw_split_predictor(Node* node) {
  const std::vector<int>& predictors = split_predictors(node);
  const int num = static_cast<int>(predictors.size());
  if (s_.cov_split_prior.empty()) {
    return predictors[static_cast<int>(std::floor(rng_.uniform() * num))];
  }
  split_prior_weights(predictors);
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
  const double* x = x_->column(j);
  double lowest = INF, highest = -INF;
  for (int i : node->records) {
    if (!is_missing(x[i])) {
      lowest = std::min(lowest, x[i]);
      highest = std::max(highest, x[i]);
    }
  }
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
  const bool known = slot != nullptr && slot->attribute == j;
  SplitTabulator::Count count;
  if (known) {
    count = slot->count;
  } else {
    count = tabulator_.tabulate(node->records, j);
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
  node->split_rank = known ? tabulator_.find_candidate(node->records, j, count, index) : tabulator_.candidate(index);
  node->split_value = x_->distinct_value(j, node->split_rank);
  return true;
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
      const SplitTabulator::Count count = tabulator_.count(node->records, j);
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
  const double* x = x_->column(j);
  bool found = false, larger = false;
  for (int i : node->records) {
    found = found || x[i] == value;
    larger = larger || x[i] > value;
  }
  return found && larger;
}

}  // namespace bart
