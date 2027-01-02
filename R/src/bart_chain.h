#ifndef BARTMACHINE_CHAIN_H
#define BARTMACHINE_CHAIN_H

#include "bart_core.h"

#include "bart_data.h"
#include "bart_forest.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_rng.h"

#include <deque>

namespace bart {

// The settings of a model that its chains share
struct Settings {
  bool classification = false;
  int num_trees = 50;
  int num_burn_in = 250;
  int thin = 1;             // keep the last of every thin iterations after burn-in
  int num_cuts = 0;         // cuts of the uniform split point grid; 0: the node's distinct values
  double alpha = 0.95;      // a node at depth d splits with prior probability alpha / (1 + d)^beta
  double beta = 2;
  double k = 2;
  double nu = 3;            // sigma^2 ~ nu * lambda / chi^2_nu, with lambda from chisq_quantile and sample_var_y
  double chisq_quantile = 0.584374374155184;  // the 1 - q quantile of chi^2_nu
  double sample_var_y = NaN;  // the estimate of the variance of the transformed response (NaN: its sample variance)
  double prob_grow = 2.5 / 9;
  double prob_prune = 2.5 / 9;
  bool change_any_node = false;  // the change step picks any split node, not only those above two leaves
  bool dispersed_starts = false;
  int num_warm_start = 0;  // this many of the first iterations (of the burn-in) draw every tree from the root down
  // Sample the variance of the leaf values, whose prior is then inverse gamma with this shape and rate; k only gives the start
  bool sample_k = false;
  double leaf_var_shape = 3, leaf_var_rate = NaN;  // NaN: the default rate (see Chain::Chain)
  bool cache_splits = true;   // mem_cache_for_speed
  std::vector<double> cov_split_prior;                  // empty: uniform over the predictors that can split a node
  // Linero's (2018) sparse Dirichlet prior: these weights are only the mean of the split probabilities, which are drawn in every iteration
  bool sparse = false;
  // Experimental, with sparse only: predictors exempt from the Dirichlet prior, whose split probabilities are fixed. One number per predictor, 0 for those
  // under the prior, which share what the others leave; their sum must be below 1. Empty: none is exempt
  std::vector<double> fixed_split_probs;
  std::vector<std::vector<int>> interaction_groups;     // 0-based predictors; empty: no constraints
  // The leaf values are logarithms of variances, the product of whose exponentials is the variance of the records (the variance forest of
  // heteroskedastic BART, bart_augment.h): each exp(leaf value) has an inverse gamma prior with this shape and rate. sigma^2 is then fixed at 1.
  bool log_variance_leaves = false;
  double variance_leaf_shape = NaN, variance_leaf_rate = NaN;
  // The leaf values are logarithms of rates, the product of whose exponentials is the rate lambda of an exponential latent time T_i, given to the chain
  // as the working response -log T_i (the cumulative cloglog ordinal model, bart_augment.h): each exp(leaf value) has a gamma prior with the shape and
  // rate above. sigma^2 is not used. Classification is allowed (for the 0 / 1 response the ordinal model ignores). With Chain::set_counts the same leaves
  // are those of the log-linear models of counts and classes (bart_log_linear.h).
  bool log_rate_leaves = false;
  // Quantile regression (bart_augment.h): the scaled response is shifted so that its sample quantile of this probability is 0, the prior mean of the sum of the trees
  // (NaN: not shifted, 0 is the middle of its range)
  double centered_quantile = NaN;
  // the kept trees hold their leaves' average responses (Options::keep_leaf_y_avg); it changes nothing in the sampling
  bool keep_leaf_y_avg = false;
};

// The response as the trees see it
struct Response {
  Response(std::vector<double> y_, const Settings& s);
  std::vector<double> y;        // as given (0 / 1 for classification)
  std::vector<double> y_trans;  // regression: scaled to [-0.5, 0.5]
  ResponseScale scale;
  double sample_var_y;
  double sigsq_to_response(double sigsq) const {
    const double range = scale.y_max - scale.y_min;
    return sigsq * (range * range);
  }
};

struct Node {
  Node* parent = nullptr;
  Node* left = nullptr;
  Node* right = nullptr;
  int depth = 0;
  bool is_leaf = true;
  // the split rule: records with x[attribute] <= value go left, those with a missing value where missing_right says
  int split_attribute = -1;
  double split_value = NaN;
  int split_rank = -1;  // the largest rank of the predictor's values that go left
  bool missing_right = false;
  double leaf_value = 0;
  int slot = 0;  // of a leaf: its number in Tree::leaf_of and Tree::value
  double y_avg = NaN;

  std::vector<int> own_records;                     // the training records in this node, but
  const std::vector<int>* all_records = nullptr;  // for a root, which has all: the list that all trees share
  const std::vector<int>& records() const { return all_records != nullptr ? *all_records : own_records; }
  int n = 0;                 // their number (known before records is filled for the daughters of a proposal)
  bool has_sum = false;      // whether sum, the sum of their responses, is computed yet for this tree update
  double sum = 0;
  double weight = 0;         // with weights, variance or rate leaves (Chain::custom_), set with sum: the sum of the records' weights, or counts

  // caches that depend on the node's records (and on the split rules above it)
  std::unique_ptr<const std::vector<int>> predictors;  // those that can split the node, ascending, if their list was needed
  int num_predictors = -1;
  signed char can_grow = -1;      // whether there is one, if that is known without their list (-1: not known)
  int num_split_values = 0;       // the number of split values of predictor num_split_values_of
  int num_split_values_of = -1;
  struct Slot {
    int attribute = -1;
    SplitTabulator::Count count;
  };
  std::vector<Slot> split_counts;  // a small direct-mapped cache of the counts of recently used predictors
};

// A tree and its fit to the training data: the fit of record i is value[leaf_of[i]]
struct Tree {
  Node* root = nullptr;
  std::vector<std::uint16_t> leaf_of;
  std::vector<double> value;        // by slot
  std::vector<std::uint16_t> free_slots;
  LeafFit fit() const { return {leaf_of.data(), value.data(), static_cast<int>(value.size())}; }
};

enum class Step : unsigned char { none = 0, grow = 1, prune = 2, change = 3 };

class ChainExtension;  // bart_augment.h

// The largest sum of the counts of Chain::set_counts: its log Gamma is about 2e12, with a rounding error of about 5e-4
constexpr double MAX_TOTAL_COUNT = 1e11;

// One Gibbs chain: Bayesian backfitting (Chipman, George & McCulloch 2010) with the Metropolis-Hastings steps and the
// speedups of Kapelner & Bleich (2016). The trees are sampled in place; those of a kept sample are copied into flat arrays.
class Chain {
 public:
  Chain(std::shared_ptr<const Predictors> x, std::shared_ptr<const Response> y, const Settings& s, int num_iterations,
        int num_kept, const Rng& rng);
  Chain(const Chain&) = delete;
  Chain& operator=(const Chain&) = delete;
  ~Chain();

  // Accumulate the sum over the kept samples of the predictions at the training records
  void accumulate_in_sample();

  // Records the sum of the trees at these training records (0-based) for every kept sample from now on
  void watch(std::vector<int> records) { watched_records_ = std::move(records); }
  // What was recorded, sample after sample; to be emptied by who reads it
  std::vector<double>& watched() { return watched_; }

  // Runs the next iteration (the first call sets up iteration 0); false once all are done
  bool iterate();
  // Runs a piece of it: the updates of some trees, which take well below a millisecond unless one tree takes longer
  bool advance();
  bool done() const { return iteration_ >= end_ && next_tree_ == 0; }
  // Ends the chain after this iteration instead (not one before the current one), with at most num_kept kept samples. What it did until then is what a
  // chain of that length does. The results by iteration keep their size of num_iterations + 1
  void end_at(int iteration, int num_kept);
  int end() const { return end_; }
  int iteration() const { return next_tree_ > 0 ? iteration_ - 1 : iteration_; }  // the last one that is complete
  int num_iterations() const { return num_iterations_; }

  // Results
  ForestArrays& kept() { return kept_; }
  // sigma^2 of iterations 0, ..., num_iterations on the fitted scale
  const std::vector<double>& sigsqs() const { return sigsqs_; }
  // k of the same iterations, if it is sampled
  const std::vector<double>& ks() const { return ks_; }
  // with the sparse prior: the sum over the kept samples of the split probabilities, by predictor, and the concentration of the Dirichlet distribution in every iteration
  const std::vector<double>& split_prob_sums() const { return split_prob_sums_; }
  const std::vector<double>& concentrations() const { return concentrations_; }
  // the number of leaves of all trees after iterations 0, ..., num_iterations
  const std::vector<int>& num_leaves() const { return num_leaves_; }
  // for iteration t and tree m, at t + m * (num_iterations + 1): 2 * step + (1 if accepted); 0 for iteration 0
  const std::vector<unsigned char>& mh_record() const { return mh_record_; }
  const std::vector<double>& in_sample_sum_hi() const { return in_sample_hi_; }
  const std::vector<double>& in_sample_sum_lo() const { return in_sample_lo_; }

  // The additions to the sampler (bart_augment.h): the chain owns the extension and calls it in every iteration, before the trees
  // (instead of the latent variables of classification), and after them, before sigma^2. Without one the chain runs as before.
  void set_extension(std::unique_ptr<ChainExtension> extension);
  ChainExtension* extension() const { return extension_.get(); }
  // For the extensions
  int n() const { return n_; }
  Rng& rng() { return rng_; }
  const Settings& settings() const { return s_; }
  const Response& response() const { return *y_; }
  double sigsq() const { return sigsq_; }
  void fix_sigsq(double sigsq);  // from now on sigma^2 is this, not sampled
  void set_sigsq(double sigsq);  // the same, and it is the value recorded for the current iteration
  // With a fixed sigma^2: what sigsqs() says for this iteration and the next ones instead of it (the variance of nonparametric errors)
  void report_sigsq(double sigsq) { sigsqs_[iteration_] = reported_sigsq_ = sigsq; }
  bool kept_now() const { return kept_now_; }  // whether the trees of the iteration that ended last were kept
  // The sum of the trees at every record
  void tree_fits(std::vector<double>& out);
  // What the trees fit (the response, or the latent variables); the residuals follow it
  const std::vector<double>& working_response() const { return y_trans_; }
  void set_working_response(const std::vector<double>& y);
  // Record i then has the variance sigma^2 / w_i; w_i = 0: the record tells nothing. If sigma^2 is sampled, by sample_sigsq(), the weights must stay the same:
  // whoever sets new ones in every iteration fixes sigma^2 or draws it itself, with fix_sigsq() or set_sigsq()
  void set_weights(const std::vector<double>& w);
  // Rate leaves: record i then has the likelihood lambda_i^(u_i) exp(-v_i lambda_i), lambda_i = exp(the sum of the trees), the working response being
  // -log v_i, for whole numbers u_i >= 0. Without counts every u_i is 1, the likelihood of one exponential time v_i.
  void set_counts(const std::vector<double>& u);

 private:
  friend struct ChainInspector;  // of cpp_tests/, which checks the state below after every iteration
  struct GridRange {
    int first, last;
    bool empty() const { return last < first; }
  };

  void setup();
  void grow_from_prior(Node* root);
  bool is_kept(int iteration) const;
  void keep_if_wanted();
  void flatten(const Node* root);
  void record_watched();

  void sample_latent_responses();
  double sample_latent_response(double g_x, double y);
  void sample_tree(int m);
  void sample_leaf_values(Tree& tree, Node* node);
  void complete_residuals();
  void set_sums(Node* node, bool known);
  void sample_sigsq();
  void sample_leaf_variance();
  void move_level_and_scale();
  double ln_probit_likelihood(const double* fit, double scale, double shift) const;
  template <class LnDensity>
  double slice_step(double width, const LnDensity& ln_density);
  void start_sparse_prior();
  void sample_split_probabilities();
  void sample_failed_picks(Node* node);
  void set_split_prior(std::vector<double> weights);
  double k_of(double leaf_variance) const;

  // Metropolis-Hastings steps; each makes its proposal on the tree and returns the log ratio
  double propose_grow(Node* root);
  double propose_prune(Node* root);
  double propose_change(Node* root);
  double propose_change_above(Node* node);
  bool copy_subtree(Node* node, const Node* old);
  bool carry_rule(const Node* old, Node* node);
  double ln_subtree(Node* node, bool is_top);
  void accept(Tree& tree);
  void reject();
  double ln_likelihood_ratio_grow(Node* node);
  double ln_structure_ratio_grow(const Node* node, int num_growable_daughters) const;
  double ln_one_minus_split_prob(int depth) const;
  double ln_count(int count) const { return ln_counts_[count]; }
  // with weights or variance leaves (custom_)
  double ln_leaf(double weight, double sum);  // the log marginal likelihood of a leaf, as far as it depends on the tree
  double ln_gamma_of_leaf(double weight);  // log Gamma of the shape of a variance or rate leaf of so many records (or of this sum of counts)
  void sample_custom_leaf(Tree& tree, Node* node);
  void custom_sums(Node* node);

  int new_slot(Tree& tree) const;
  void number_leaves(Tree& tree, Node* node);

  Node* new_node(Node* parent);
  void release(Node* node);
  void release_daughters(Node* node);
  void reset_caches(Node* node);
  double response_sum(Node* node);
  template <class Write>
  void for_split_records(const Node* node, Write write) const;
  void partition(Node* node);
  void fill_daughter_records(Node* node);

  void leaves(Node* node, std::vector<Node*>& out) const;
  void growable_leaves(Node* root, std::vector<Node*>& out);
  bool is_growable(Node* leaf);
  bool has_split_predictor(Node* node);
  int num_growable_daughters(Node* node);
  bool few_records_show_growable(Node* node);
  void nodes_above_two_leaves(Node* node, std::vector<Node*>& out) const;
  void split_nodes(Node* node, std::vector<Node*>& out) const;
  int num_nodes_above_two_leaves(const Node* node) const;

  const std::vector<int>& nearest_list(const Node* node) const;
  const std::vector<int>& split_predictors(Node* node);
  void tabulate_split_predictors(Node* node, std::vector<int>& out);
  bool allowed_by_constraints(const Node* node);  // fills allowed_; false: no restriction
  bool can_split(const Node* node, int j) const;
  int num_split_predictors(Node* node);
  double effective_num_predictors(Node* node);  // 1 / the prior probability of the node's split predictor
  int draw_split_predictor(Node* node);
  int draw_from(const std::vector<int>& predictors);
  int draw_root_predictor();
  bool draw_split_value(Node* node);  // sets the node's split value and rank; false if there is none
  // Scores split values of the node's predictor, given where missing values go: the likelihood ratio of the split, with the leaf values integrated out, to no
  // split. Returns the logarithm of the mean, NaN if there is no split value
  double score_split_values(Node* node);
  void draw_scored_split_value(Node* node);  // one of them, in proportion to its ratio
  void grow_from_root(Tree& tree);
  int num_split_values(Node* node);
  bool is_possible_rule(Node* node);  // could the node's split rule be drawn for its records?
  GridRange grid_range(const Node* node) const;
  double grid_cut(int j, int k) const { return x_->min(j) + k * (x_->range(j) / (s_.num_cuts + 1)); }
  Node::Slot* split_count_slot(Node* node, int j);
  void split_prior_weights(const std::vector<int>& predictors);

  std::shared_ptr<const Predictors> x_;
  std::shared_ptr<const Response> y_;
  const Settings s_;
  const int n_;
  const int num_iterations_;
  int num_kept_;
  int end_ = num_iterations_;  // the last iteration: end_at()
  Rng rng_;

  double mu_mu_ = 0;
  double sigsq_mu_, leaf_var_rate_;
  double lambda_ = 0;
  std::vector<double> ln_counts_;    // the logarithms of 0, 1, ..., as far as anything is counted
  double ln_grow_, ln_prune_;        // of the probabilities of the steps
  std::vector<double> ln_one_minus_split_prob_;  // by depth
  std::vector<double> depth_prior_;  // log of the depth-dependent part of the tree prior ratio of a grow step
  bool every_pair_can_split_;        // any two records can be split, so every leaf with two records can be grown

  int iteration_ = -1;
  // of score_split_values
  struct RankTotal {
    int rank;
    int count;
    double sum;  // of the residuals of the records with this rank
  };
  struct ScoredSplit {
    int rank, cut;  // the split value, and its number in the grid of cuts if there is one
    double ratio;   // to the largest one
  };
  std::vector<RankTotal> rank_totals_, rank_table_;
  std::vector<ScoredSplit> scored_splits_;
  double cut_offset_ = 0;
  // DEBUG, from the environment: in the warm start only some of the predictors are scored (calibration/warm_start_predictors/)
  struct WarmSubset {
    enum class Per { off, node, tree } per = Per::off;
    bool third = false;      // m = p / 3 predictors, else the square root of p
    bool weighted = false;   // drawn with weights 1 + the number of splits on them in the present forest
    int all_until = 0;       // this many of the first iterations score all predictors
  } warm_subset_;
  std::vector<int> warm_counts_;
  void read_warm_subset();
  void count_warm_splits(const Node* node, int by);
  void draw_warm_subset(std::vector<int>& predictors);
  int next_tree_ = 0;  // where the iteration goes on; 0: with the next iteration
  double sigsq_ = 1;
  std::vector<double> y_trans_;       // the response, or the latent variables for classification
  std::vector<Tree> trees_;
  // What the tree in turn has to fit: the response less all other trees. It goes from tree to tree by taking out the new fit of one and putting back the
  // old fit of the next, so its rounding error grows, but only by some units in the last place over a whole chain.
  std::vector<double> residuals_;
  const Tree* not_in_residuals_ = nullptr;  // the tree that is left out of them; null: none
  std::vector<double> leaf_sums_;           // of the residuals, 4 running totals for every slot of the tree in turn

  // the pending proposal
  Step step_ = Step::none;
  Node* proposal_ = nullptr;
  int old_attribute_ = -1;
  double old_value_ = NaN;
  int old_rank_ = -1;
  bool old_missing_right_ = false;
  Node* old_left_ = nullptr;
  Node* old_right_ = nullptr;
  bool daughters_lack_records_ = false;
  double ln_carried_ = 0;  // what carrying the rules below a changed node adds to the log ratio

  // memory that is used again and again
  std::deque<Node> nodes_;
  std::vector<Node*> free_nodes_;
  SplitTabulator tabulator_;
  std::vector<int> scratch_left_, scratch_right_;
  std::vector<double> scratch_y_left_, scratch_y_right_;
  std::vector<Node*> node_list_;
  std::vector<const Node*> queue_;
  std::vector<int> scratch_predictors_;
  std::vector<int> all_records_;      // 0, ..., n - 1
  std::vector<int> root_predictors_;  // those that can split all the records
  std::vector<double> split_prior_;       // the weights of the predictors in the prior of the split rules; empty: equal
  std::vector<double> root_cumulative_;  // the same of root_predictors_, normalized and added up
  // of the sparse prior
  std::vector<double> ln_split_probs_;
  struct Picks {  // how often the prior drew a predictor: some + exp(ln_many)
    int some = 0;
    double ln_many = -INF;
  };
  std::vector<Picks> picks_;
  std::vector<int> dirichlet_predictors_;  // those of root_predictors_ under the Dirichlet prior: all but the exempt ones
  double ln_dirichlet_share_ = 0;         // the logarithm of the sum of their split probabilities
  std::vector<double> base_;              // the mean of their split probabilities as shares of that sum
  std::vector<double> ln_prior_of_theta_;  // of every value of the concentration on its grid, with the factors that do not depend on the probabilities
  std::vector<double> scratch_weights_;
  std::vector<char> allowed_;
  std::vector<std::vector<char>> in_group_;  // group by predictor
  std::vector<char> constrained_;

  ForestArrays kept_;
  int num_kept_so_far_ = 0;
  std::vector<double> sigsqs_, ks_, split_prob_sums_, concentrations_;
  std::vector<int> num_leaves_;
  std::vector<unsigned char> mh_record_;
  bool in_sample_ = false;
  std::vector<double> in_sample_hi_, in_sample_lo_;
  std::vector<int> watched_records_;
  std::vector<double> watched_;

  // of the extensions
  std::unique_ptr<ChainExtension> extension_;
  bool custom_ = false;  // weights or variance leaves: the sums of the nodes are made one record at a time
  std::vector<double> weights_;
  std::vector<double> counts_;          // rate leaves: see set_counts; empty: 1 each
  std::vector<double> exps_;            // variance leaves: exp(residuals_); rate leaves: exp(-residuals_)
  std::vector<double> ln_gammas_;       // of ln_gamma_of_leaf, by the number of records or sum of counts (the small ones); NaN: not needed yet
  bool fixed_sigsq_ = false;
  double fixed_sigsq_value_ = 1;
  double reported_sigsq_ = NaN;  // NaN: sigsq_
  bool kept_now_ = false;
  double ln_variance_leaf_prior_ = 0;  // shape * log(rate) - log Gamma(shape)
};

}  // namespace bart

#endif
