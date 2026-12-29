#ifndef BARTMACHINE_SOFT_H
#define BARTMACHINE_SOFT_H

#include "bart_core.h"

#include "bart_chain.h"
#include "bart_forest.h"
#include "bart_model.h"
#include "bart_rng.h"

#include <atomic>
#include <functional>

// Soft trees (Linero and Yang 2018), a prototype for regression. A split node with predictor j, cut c and the tree's bandwidth tau sends the share
// logistic((c - u_j) / tau) of a record to the left and the rest to the right, u_j the predictor on the scale of UnitScale, so every record reaches every
// leaf l with a weight w_l(x), and these add up to 1. The tree's value is sum_l w_l(x) mu_l. For tau -> 0 this is an ordinary tree.
// Nothing here is used unless a soft model is asked for. What is shared with the ordinary sampler: Response, Settings, ModelSpec, run_jobs, the random numbers.
namespace bart {
namespace soft {

struct SoftSettings {
  double bandwidth_mean = 0.1;    // each tree's bandwidth has an exponential prior with this mean
  bool sample_bandwidth = true;   // else every bandwidth is bandwidth_mean
  bool quantile_scale = true;     // the unit scale follows the quantiles of the predictor, else its range
  // for checks of the sampler
  bool prior_only = false;        // the trees see no data
  double fixed_sigsq = NaN;       // sigma^2 on the scale of the trees; NaN: sampled
};

// Every predictor mapped to [0, 1], increasing and piecewise linear between knots, constant beyond the training data. With quantile_scale the knots are the
// quantiles at 0, 1 / K, ..., 1, K = 2 n^(1/3): fewer than the data have values, so that the map does not pass the gaps between them on to the fit.
struct UnitScale {
  std::vector<std::vector<double>> knots, levels;  // by predictor; no knots: the predictor is constant
  UnitScale() = default;
  UnitScale(const double* x, int n, int p, bool quantile_scale);
  int p() const { return static_cast<int>(knots.size()); }
  double at(int j, double x) const;
};

// The kept trees, in the layout of ForestArrays with a bandwidth per tree and the cuts on the unit scale
struct SoftForest {
  int num_trees = 0;
  std::vector<int> tree_start{0};
  std::vector<int> split_attribute;
  std::vector<double> value;
  std::vector<int> left_child;
  std::vector<double> bandwidth;
  UnitScale unit;
  int num_samples() const { return static_cast<int>(bandwidth.size()) / num_trees; }
  void validate() const;  // throws unless these are trees in breadth-first order
};

struct SoftModelResult {
  SoftForest forest;
  ResponseScale scale;
  // as in ModelResult
  std::vector<double> sigsqs, ks, kept_sigsqs, split_probs, concentrations, in_sample_mean;
  std::vector<int> num_leaves;
  std::vector<unsigned char> mh_record;
  double bandwidth_acceptance = NaN;  // the share of the proposed bandwidths of trees with a split that were accepted
};

// Throws std::invalid_argument for the settings that soft trees do not support
void check_soft(const Settings& s, const SoftSettings& soft);

// x: n x p, column-major, without missing values. stop and built: as for build_model()
SoftModelResult build_soft_model(const ModelSpec& spec, const SoftSettings& soft, const double* x, int n, int p, std::vector<double> y, bool in_sample,
                                 int num_threads, const std::function<void(const std::vector<int>&)>& between_slices,
                                 const std::atomic<bool>* stop = nullptr, ModelSpec* built = nullptr);

// As predict() of bart_forest.h: draws (n x num_samples) and mean (n) may each be null
void predict_soft(const SoftForest& forest, const ResponseScale& scale, const double* x, int n, int num_threads, double* draws, double* mean);

// ---------------------------------------------------------------------------------------------------------------------
// The linear algebra of one tree, here for the tests

// The leaves given the tree: residuals r ~ N(W mu, sigsq I), mu ~ N(0, sigsq_mu I), W the n x L weights
class LeafPosterior {
 public:
  // gram: W'W (L x L, column-major with `stride`, only the lower triangle is read), cross: W'r
  void factor(const double* gram, int stride, const double* cross, int num_leaves, double sigsq, double sigsq_mu);
  // log of the marginal density of r, without the terms that do not depend on the tree
  double ln_marginal() const { return ln_marginal_; }
  void draw(Rng& rng, double* mu);  // mu from its joint normal distribution given r

 private:
  int size_ = 0;
  double ln_marginal_ = 0, sd_ = 1;  // sd_: sqrt(sigsq)
  std::vector<double> l_, z_;  // the Cholesky factor of W'W + I sigsq / sigsq_mu, by rows, and what solves l z = W'r
};

// left[i] = weight[i] * logistic((cut - u[i]) / bandwidth), right[i] = weight[i] - left[i]
void split_weights(const double* weight, const double* u, double cut, double bandwidth, int n, double* left, double* right);

struct SoftNode {
  int parent = -1, left = -1, right = -1;  // positions in SoftTree::nodes
  int depth = 0;
  int slot = 0;                            // of a leaf: its column of the weights
  int split_attribute = -1;                // -1: a leaf
  double cut = NaN;
  bool is_leaf() const { return split_attribute < 0; }
};

struct SoftTree {
  std::vector<SoftNode> nodes;       // nodes[0] is the root
  std::vector<int> free_nodes;
  std::vector<int> leaf_at;          // by slot: the leaf
  double bandwidth = 0;
  std::vector<double> weights;       // n x leaves, by slot
  std::vector<double> gram;          // W'W, leaves x leaves, full
  std::vector<double> mu;            // by slot
  std::vector<double> fit;           // W mu
  int num_leaves() const { return static_cast<int>(leaf_at.size()); }
};

class SoftChain {
 public:
  SoftChain(std::shared_ptr<const std::vector<double>> u, std::vector<int> predictors, std::shared_ptr<const Response> y, int n, int p, const Settings& s,
            const SoftSettings& soft, int num_iterations, int num_kept, bool in_sample, const Rng& rng);
  bool advance();  // a few trees; false once all iterations are done
  int iteration() const { return next_tree_ > 0 ? iteration_ - 1 : iteration_; }
  void end_at(int iteration, int num_kept);  // as Chain::end_at

  SoftForest kept;                      // without its unit scale
  std::vector<double> sigsqs, ks, split_prob_sums, concentrations, in_sample_sums;
  std::vector<int> num_leaves;
  std::vector<unsigned char> mh_record;
  long long bandwidths_proposed = 0, bandwidths_accepted = 0;

  // for the tests
  const std::vector<SoftTree>& trees() const { return trees_; }
  const std::vector<double>& residuals() const { return residuals_; }

 private:
  const double* column(int j) const { return u_->data() + static_cast<std::size_t>(j) * n_; }
  void sample_tree(int m);
  bool grow(SoftTree& tree);
  bool prune(SoftTree& tree);
  bool change(SoftTree& tree);
  void sample_bandwidth(SoftTree& tree);
  void weigh(const SoftTree& tree, double bandwidth, std::vector<double>& weights);
  void gram_of(const std::vector<double>& weights, int num, std::vector<double>& gram);
  void cross_of(const std::vector<double>& weights, int num, std::vector<double>& cross);
  bool accept(double ln_ratio);
  double ln_marginal(const std::vector<double>& gram, const std::vector<double>& cross, int num);
  // the Gram matrix and W'r with the leaf in slot a split into the weights left_ (slot a) and the rest (the last slot)
  void split_products(const SoftTree& tree, const double* whole, const std::vector<double>& gram, const std::vector<double>& cross, int a);
  // the same with the leaves in slots a and b merged into a, and the last slot moved to b
  void merged_products(const std::vector<double>& gram, const std::vector<double>& cross, int num, int a, int b);
  void draw_rule(const SoftTree& tree, int node, int& attribute, double& cut);
  void above_two_leaves(const SoftTree& tree, std::vector<int>& out) const;
  double ln_structure_grow(int depth) const;
  int new_node(SoftTree& tree);
  void keep();
  void sample_sigsq();
  void sample_leaf_variance();
  void set_split_probs(const std::vector<double>& probs);
  void start_sparse_prior();
  void sample_split_probs();

  std::shared_ptr<const std::vector<double>> u_;  // the predictors on the unit scale
  std::vector<int> predictors_;                    // those that are not constant
  std::shared_ptr<const Response> y_;
  int n_, p_;
  Settings s_;
  SoftSettings soft_;
  const int num_iterations_;  // also the size of the results by iteration
  int num_kept_;              // end_at() lowers it
  int end_ = num_iterations_;  // the last iteration: end_at()
  bool in_sample_;
  Rng rng_;
  double sigsq_ = 1, sigsq_mu_, leaf_var_rate_, lambda_;
  int iteration_ = -1, next_tree_ = 0, num_kept_so_far_ = 0;
  std::vector<SoftTree> trees_;
  std::vector<double> residuals_;                  // the response less all trees; inside sample_tree, less all but the tree in turn
  std::vector<double> cumulative_;                 // the split probabilities of predictors_, added up
  std::vector<double> base_, ln_prior_of_theta_;   // of the sparse prior
  LeafPosterior posterior_;
  // memory that is used again and again
  std::vector<double> cross_, new_gram_, new_cross_, merged_gram_, merged_cross_, left_, right_, whole_, new_weights_;
  std::vector<int> list_, slot_in_tree_;  // slot_in_tree_: which column of the tree's weights each slot of a proposal's Gram matrix is
  mutable std::vector<int> order_;
};

}  // namespace soft
}  // namespace bart

#endif
