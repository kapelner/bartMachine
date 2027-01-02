#ifndef BARTMACHINE_SUMMARIES_H
#define BARTMACHINE_SUMMARIES_H

#include "bart_core.h"

#include "bart_forest.h"

#include <functional>
#include <string>

namespace bart {

// Writes the posterior draws of rows first, ..., first + count - 1 to a count x num_draws matrix. Called from several threads.
using DrawsOfRows = std::function<void(int first, int count, double* draws)>;
// from a matrix of the draws of n rows, or evaluating the trees at the rows of x without ever holding the draws of all rows
DrawsOfRows draws_in_matrix(const double* draws, int n, int num_draws);
DrawsOfRows draws_of_forest(const ForestView& forest, const ResponseScale& scale, const double* x, int n);

// n x 2: the ends of the central intervals of f(x), or of a new response, with the given posterior probability
void credible_intervals(const DrawsOfRows& draws, int n, int num_draws, double coverage, int num_threads, double* intervals);
// the same from the trees at the rows of x, on the GPU if one is in use
void forest_credible_intervals(const ForestView& forest, const ResponseScale& scale, const double* x, int n, double coverage, int num_threads,
                               double* intervals);

// How the draws of a row become the one number that is predicted (R's summarize_posterior_via), and the name of it ("mean", "median" or "mode"; anything else is an error)
enum class PosteriorSummary { mean = 0, median = 1, mode = 2 };
PosteriorSummary posterior_summary_of(const std::string& name);
// The median of the draws: the middle one or the mean of the two in the middle, which is their quantile_type7 at 1/2, but also right for infinite draws.
// NaN if a draw is. May reorder the draws. kept: room for numbers, kept from one call to the next.
double median_of_draws(std::vector<double>& draws, std::vector<double>& kept);
// The peak of a Gaussian kernel density of the draws, whose bandwidth is Silverman's, 0.9 min(sd, IQR / 1.34) S^(-1/5) (of these two the one that is not 0 if one is): the
// highest of 512 points, the first of ties, evenly spaced from the 1st to the 99th percentile. Where that grid would be coarser than half a bandwidth, because a few draws are
// extremely far away, the points are the draws themselves at evenly spaced ranks between the percentiles. The median where the draws do not vary, and if that is infinite;
// other infinite draws (the exp() of a model of log(y) overflowed) are left out. NaN if a draw is. Reorders the draws.
double mode_of_draws(std::vector<double>& draws);
// The median or the mode of each of n rows (out: n). The mean is not computed here: predict() of bart_forest.h and reduce_matrix() have it
void summarize_draws(const DrawsOfRows& draws, int n, int num_draws, PosteriorSummary summary, int num_threads, double* out);

// A mean of draws that a few of them rule: their effective number (sum of D)^2 / sum of D^2 is below this share of them, or a draw is infinite. For draws of E(y | x) > 0 of a
// model of log(y): with a noise that varies with x the posterior mean of exp(f + s^2 / 2) does not exist, as s^2 has the tail of an inverse gamma variable.
constexpr double LEAST_EFFECTIVE_SHARE = 0.1;
// The number of such rows of an n x num_draws matrix of draws that are not negative
int count_unreliable_means(const double* draws, int n, int num_draws, int num_threads);
// What the user is told of them; "" if there are none
std::string unreliable_means_warning(int num_unreliable, int num_rows);

// num_samples: 0 for the exact quantiles of the posterior predictive distribution, a mixture of normal distributions over the draws; else they are those of so many
// simulated responses for every row, each with a sigma^2 draw of its own posterior sample. The intervals depend on
// the seed and not on the number of threads.
void prediction_intervals(const DrawsOfRows& draws, int n, int num_draws, const double* sigsqs, double coverage, int num_samples,
                          std::int32_t seed, int num_threads, double* intervals);

// the same from the trees at the rows of x, on the GPU if one is in use
void forest_prediction_intervals(const ForestView& forest, const ResponseScale& scale, const double* x, int n, const double* sigsqs, double coverage, int num_samples,
                                 std::int32_t seed, int num_threads, double* intervals);

// The average over models of their predictions at the rows of x; all models have the same columns
std::vector<double> average_prediction(const std::vector<ForestView>& forests, const std::vector<ResponseScale>& scales, const double* x, int n,
                                       int num_threads);

// The quantile p of the equal mixture of n normal distributions with these means and reciprocal standard deviations, by inverting its distribution function. z and cdfs: buffers of n numbers
double mixture_quantile(const double* means, const double* precisions, int n, double p, double* z, double* cdfs);

// values.size() x num_samples: the average over some rows of the trees' sum (for classification the probit) or response when
// column is set to values[v] and the columns zeroed (the indicators of its missing values) to 0. rows[v]: the rows to average over.
std::vector<double> partial_dependence(const ForestView& forest, const ResponseScale& scale, const double* x, int n, int column,
                                       const std::vector<int>& zeroed, const std::vector<double>& values,
                                       const std::vector<std::vector<int>>& rows, int num_threads);

// p x p, the upper triangle (the rest NaN): the mean and standard deviation over models of how often i and j interact, whichever of
// them is split on above the other
struct InteractionSummary {
  std::vector<double> mean, sd;
};
InteractionSummary summarize_interactions(const int* counts, int p, int num_models);

// The nodes of one tree, the root first and daughters after their parent
struct NodeDescription {
  int depth = 0;
  std::string location;           // "L" and "R" from the root ("P" for the root)
  bool is_leaf = true;
  int left = -1;                  // the position of the left daughter in the tree; the right one follows it
  int split_attribute = -1;
  double value = NaN;             // the split value or the leaf value
  bool missing_right = false;
  int num_records = -1;           // training records in the node, -1 if they are not known
  double y_avg = NaN;             // of a leaf: the average of what the tree was fitted to, if known
  double posterior_mean = NaN, posterior_variance = NaN;  // of a leaf's value, if known
};
// leaf: the leaf of every training record in this tree (find_leaves), may be empty. leaf_y_avg: of the leaves of this tree in their
// order, may be null. sigsq: that of the iteration before (NaN if unknown), on the scale of the trees, as sigsq_mu, the prior variance of
// a leaf value.
std::vector<NodeDescription> describe_tree(const ForestView& forest, int k, const std::vector<int>& leaf, const double* leaf_y_avg,
                                           double sigsq, double sigsq_mu);
// The trees of kept sample g (0-based), one description per tree (describe_tree). x: the n training rows (column-major, the model's p
// columns), or null if they are not known (no numbers of records then); leaf_y_avg: of all the leaves of the forest in their order
// (ForestArrays::leaf_y_avg), or null.
std::vector<std::vector<NodeDescription>> describe_sample(const ForestView& forest, int g, const double* x, int n, const double* leaf_y_avg,
                                                          double sigsq, double sigsq_mu);
// The prior variance of a leaf value, on the scale of the trees: (3 for classification, else 1/2) / (k sqrt(num_trees)), squared, as the
// sampler sets it. NaN if k is.
double leaf_prior_variance(bool classification, double k, int num_trees);
// sigma^2 of the Gibbs iteration before that of kept sample g (0-based), on the scale of the trees, for describe_tree: 1 for
// classification; NaN without the record (null) or for the starting trees. record: (num_iterations + 1) x num_chains, row t after
// iteration t (ModelResult::sigsqs, on the scale of y); y_range: y_max - y_min.
double sigsq_before_kept_sample(bool classification, const double* record, int num_samples, int num_chains, int num_burn_in, int thin, int g,
                                double y_range);
// For every row s of x_star, kept sample g, tree m and training row i: whether the two reach the same leaf, at
// s + n_star * (g + num_samples * (m + num_trees * i)) of out (n_star x num_samples x num_trees x n, 1 or 0).
void same_leaf_indicators(const ForestView& forest, const double* x, int n, const double* x_star, int n_star, int* out);
void same_leaf_indicators(const ForestView& forest, const double* x, int n, const double* x_star, int n_star, unsigned char* out);

// n_star x n: the average over the samples of the sum over the trees of 1 / (num_trees * the training records in the leaf) for the training
// records in the leaf of a row of x_star.
std::vector<double> projection_weights(const ForestView& forest, const double* x, int n, const double* x_star, int n_star, int num_threads);

// Sums or means of the rows (of_rows) or the columns of an n x m column-major matrix, in plain double arithmetic: each in index order, starting
// from 0, a mean then divided once by its count. So they have the same bits on every platform (R's rowMeans, colMeans, mean and sum add in
// long double, whose width depends on the platform). With skip_nan, NaN entries (R's NA too) are left out of the sum and of the count; a row
// or column with none left is NaN. A vector is a matrix with one column (of_rows false: its sum or mean).
std::vector<double> reduce_matrix(const double* x, int n, int m, bool of_rows, bool mean, bool skip_nan);

}  // namespace bart

#endif
