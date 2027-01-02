#ifndef BART_HPP
#define BART_HPP

#include "bart_types.h"

#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <stdexcept>
#include <string>
#include <vector>

// The engine as an object, for languages that can bind to C++ (pybind11, Rice for Ruby, MATLAB's C++ MEX functions, node-addon-api and Emscripten for JavaScript). bindings/c is a
// layer over this for those that can only call C. R does not use either: it keeps models as R lists and calls R/src itself.
//
// Errors are exceptions: std::invalid_argument for a wrong argument, Interrupted if the progress function asks to stop. Results go to
// arrays of the caller, so that a binding can give the memory of its own language's arrays. Matrices are column-major. The functions are
// safe to call without Python's or Ruby's global lock; the progress function is called on the calling thread. A process that was forked
// after the library was loaded uses one thread.
namespace bart {

// A column of a table: numbers (NaN: missing), or a factor with a code 0, ..., levels.size() - 1 per row (negative: missing). The memory
// stays the caller's.
struct Column {
  std::string name;
  const double* numbers = nullptr;
  const std::int32_t* codes = nullptr;
  std::vector<std::string> levels;
};
struct Table {
  int num_rows = 0;
  std::vector<Column> columns;
};

// R's error_prior: the parts of the prior of nonparametric errors. NaN: not given, so that it is as in George et al. (2019): nu 10, q 0.95, mean_scale 10,
// max_clusters a tenth of the number of rows, power 0.5, and a concentration that is sampled
struct ErrorPriorParts {
  double nu = NaN, q = NaN, mean_scale = NaN, max_clusters = NaN, power = NaN, concentration = NaN;
  bool any() const;    // whether one is given
  void check() const;  // throws std::invalid_argument, as R does
};

// Options (bart_options.h) and what else a user chooses. interaction_constraints are on columns of the table.
struct FitOptions : Options {
  bool classification = false;  // the response is 1 for the class whose probability is predicted and 0 for the other
  bool use_missing_data = false, missing_indicators = false;
  std::vector<double> column_weights;  // cov_prior_vec, one per column of the table; a factor's columns share its weight
  // R's response_transform = "log": a regression of log(y), y > 0, that predicts on the scale of y. For ExtendedModel::fit(), fit_extended_cv() and
  // k_fold_cv(); everything else refuses it
  bool log_response = false;
  // added in 2.4.0
  // R's quantile: a regression whose predictions are of this quantile of y (a probability strictly between 0 and 1; NaN: of its mean). For ExtendedModel::fit() and
  // k_fold_cv(); everything else refuses it. k, whose default is 2, should then be default_k() unless the user gives one
  double quantile = NaN;
  // R's nonparametric_errors = TRUE: the errors of a regression are a Dirichlet-process mixture of normals. For ExtendedModel::fit(); everything else refuses it
  bool nonparametric_errors = false;
  ErrorPriorParts error_prior;  // only with nonparametric_errors
};

// The k of a model for which the user gives none: 5 for a quantile (NaN: no quantile model), else 2, as in R. FitOptions::k cannot tell whether it was given, so
// the caller, who can, has to ask
double default_k(double quantile);

// Gets the share of the work that is done; returns whether to go on
using ShareDone = std::function<bool(double)>;
struct Interrupted : std::runtime_error {
  Interrupted() : std::runtime_error("interrupted") {}
};

// Sets, for the calling thread, a function that every call into the engine from this thread asks about every 0.1 seconds whether to go on. It is how
// Ctrl+C of an interactive language, or a flag, stops any call, also predictions: the call then throws Interrupted. nullptr: none.
void set_interrupt_check(std::function<bool()> go_on);

// A result: numbers, column-major, with their dimensions (one for a vector, two for a matrix: rows, then columns)
struct NamedArray {
  std::string name;
  std::vector<double> values;
  std::vector<int> dim;
  // of the results of the checks of models (bart_model_checks.hpp) and of the progress of builds (bart_build.hpp) only: a column of texts instead of numbers; values is empty then
  std::vector<std::string> texts = {};
};
using Results = std::vector<NamedArray>;
// The array of that name; throws if there is none
const NamedArray& find(const Results& results, const std::string& name);

namespace internal {
struct CheckSubject;   // in bart_internal.hpp: what the checks of bart_model_checks.hpp ask of a model
struct CausalSubject;
struct Followed;  // bart_internal.hpp: of a fit that a ModelBuild (bart_build.hpp) runs
}  // namespace internal

// What bart_machine_convergence_diagnostics() takes besides the model (R's argument names): the rows of f(x) to check are rows (1-based rows of
// the training data) or, if rows is empty, num_rows evenly spaced ones, R's unique(round(seq(1, n, length.out = min(num_rows, n))))
struct ConvergenceOptions {
  int num_rows = 50;
  std::vector<int> rows;
  double rhat_threshold = 1.01, geweke_frac1 = 0.1, geweke_frac2 = 0.5, geweke_z_threshold = 1.96;
};

// The tests of the assumptions about the noise (R's check_assumption_homoskedasticity(), check_assumption_independence() and
// check_assumption_error_normality()), in the order in which the results list them
enum class AssumptionTest {
  breusch_pagan = 0, white = 1, bart = 2,  // constant variance
  ljung_box = 3, durbin_watson = 4, bart_order = 5, groups = 6, bart_groups = 7, morans_i = 8, bart_coordinates = 9,  // independence
  shapiro_wilk = 10, t_test_mean_zero = 11  // normality, and a mean of zero
};
// R's name of a test ("breusch_pagan", ...), and of the structure a test of independence needs ("order", "groups" or "coordinates"; "" for the others)
const char* assumption_test_name(AssumptionTest test);
const char* assumption_test_structure(AssumptionTest test);

struct HomoskedasticityOptions {
  std::vector<AssumptionTest> tests;  // empty: all three
  int num_folds = 0;                  // 0: in-sample residuals (R's residuals = "in_sample"); else those of so many folds ("out_of_fold", R's k_folds 5)
  int num_permutations = 50, num_trees = 20;  // of the test "bart"
  bool has_seed = false;              // of the folds and the test "bart"
  std::int32_t seed = 0;
};
struct IndependenceOptions {
  std::vector<double> order;        // one per training row, or empty: the rows are sorted by it, ties as they are
  std::vector<std::int32_t> group;  // 0, ..., num_groups - 1 per training row, or empty; the numbers follow the sorted levels, as R's factor()
  std::vector<double> coordinates;  // num_rows x num_coordinates, column-major, or empty
  int num_coordinates = 0;
  std::vector<AssumptionTest> tests;  // empty: every one that the structures given allow
  int max_lag = 0;                    // 0: the smaller of 10 and a fifth of the number of rows
  int k_neighbors = 8, num_permutations = 199, bart_permutations = 39, num_trees = 20;
  bool has_seed = false;
  std::int32_t seed = 0;
};

// A column of the data that a model was built with
struct TrainingColumn {
  std::string name;
  bool is_factor = false;
  std::vector<std::string> levels;  // of a factor
};

// The nodes of the trees of one posterior sample, a row per node: the trees in their order, the nodes of a tree root first and the two daughters
// of a node next to each other after it. All numbers (NaN: none), so that the table is a bart_results of the C interface.
struct NodeTable {
  std::vector<double> tree;           // 0, ..., num_trees - 1
  std::vector<double> node;           // the position in the tree: 0 for the root
  std::vector<double> depth;          // 0 for the root
  std::vector<double> is_leaf;        // 1 or 0
  std::vector<double> left;           // the position of the left daughter (the right one is the next); NaN for a leaf
  std::vector<double> split_feature;  // the feature (0-based, bart_feature_name()) split on; NaN for a leaf
  std::vector<double> split_value;    // records with a value at most this go left; NaN for a leaf
  std::vector<double> missing_right;  // 1 if records missing the feature go right
  std::vector<double> leaf_value;     // the leaf value, on the scale of the trees (the response scaled to -1/2, ..., 1/2, or the probit); NaN for a split
  std::vector<double> num_records;    // training records in the node; NaN without the training data
  std::vector<double> y_avg;          // of a leaf: the average of what its tree was fitted to, if the model keeps it (keep_leaf_y_avg)
  std::vector<double> posterior_mean, posterior_variance;  // of a leaf value: need the training data and, for the mean, y_avg; NaN for a
                                                           // loaded model (it has no record of sigma^2 and no k)
};

// How the posterior draws of a row become the one number that is predicted (R's summarize_posterior_via), for regression: their mean, their median, or the peak of a kernel density
// of them (mode_of_draws() in bart_summaries.h says how it is found). Of a model of log(y) the draws are those of E(y | x) = exp(f + sigma^2 / 2)
enum class SummarizePosteriorVia { mean = 0, median = 1, mode = 2 };
SummarizePosteriorVia summarize_posterior_via_of(const std::string& name);  // "mean", "median" or "mode"; anything else is an error

class BartModel {
 public:
  static BartModel fit(const Table& data, const double* y, const FitOptions& options, int num_threads, const ShareDone& progress = nullptr);
  // num_models more models of the same data with the same options, with other trees: R's bartMachineArr(model, R = num_models + 1) holds the model
  // fitted with these options and these, bit for bit (the engine's replicates, whose seeds follow from options.seed).
  static std::vector<BartModel> replicates(const Table& data, const double* y, const FitOptions& options, int num_models, int num_threads,
                                           const ShareDone& progress = nullptr);

  // A model as the bytes of a model file (R/inst/model_file_format.md), on any machine. The training data are not kept.
  // version 0, the default, writes the version that holds all of the model: 3 for a classification with labels, else 2 (compact trees). Versions 2
  // and 1 (the layout of 2.2) leave the labels out, and 3 needs them. All are read.
  std::vector<unsigned char> serialize(int version = 0) const;
  static BartModel deserialize(const unsigned char* bytes, std::size_t size);

  bool classification() const;
  // The labels of the two classes, that of the class coded 1 (whose probability is predicted) first; empty if they are not known (a fit of 0/1 codes
  // or a file without them), and for a regression
  const std::vector<std::string>& labels() const { return labels_; }
  // Gives a classification its labels, in that order, before the model is shared between threads; serialize() then writes them. Throws
  // std::invalid_argument for a regression, for labels that no file can hold, and if the model has other labels or these in the other order.
  void set_labels(const std::vector<std::string>& labels);
  int num_samples() const;
  int num_trees() const;
  // The columns of the training data, in their order
  const std::vector<TrainingColumn>& columns() const;
  // The columns the trees split on
  const std::vector<std::string>& features() const;
  const std::vector<double>& sigsqs() const;  // empty for classification

  // At the rows of data, which needs the columns of the training data by name, in any order. A factor may list any levels in any order: rows do not
  // depend on each other. A level that the training data did not have is none of theirs, which differs from a missing value. For classification, probabilities.
  void predict(const Table& data, int num_threads, double* mean) const;                                // num_rows
  // The same with the median or the mode of the posterior draws instead of their mean (regression)
  void predict(const Table& data, int num_threads, double* y_hat, SummarizePosteriorVia via) const;
  // The average over models of their predictions at the rows of data, as R's predict() of a bartMachineArr (the engine's average_prediction):
  // the models were fitted to the same data, so they have the same columns. num_rows numbers into mean.
  static void average_prediction(const std::vector<const BartModel*>& models, const Table& data, int num_threads, double* mean);
  void posterior(const Table& data, int num_threads, double* draws) const;                             // num_rows x num_samples
  void credible_intervals(const Table& data, double conf_level, int num_threads, double* ends) const;    // num_rows x 2
  // the same shape; num_draws_per_row: 0 for the exact quantiles, else so many simulated responses per row
  void prediction_intervals(const Table& data, double conf_level, int num_draws_per_row, int num_threads, double* ends) const;
  // values.size() x num_samples: the average over the rows when a feature has each value (for classification on the probit scale)
  void partial_dependence(const Table& data, int feature, const std::vector<double>& values, int num_threads, double* averages) const;

  // num_samples x num_trees: the depth of the deepest leaf and the number of nodes of every tree
  void tree_shapes(int* depths, int* num_nodes) const;
  // The record of the sampler, which a model has only in the program that built it (not after loading): 0 if there is none, else the number of
  // iterations of each chain, the burn-in included
  int num_iterations() const;
  int num_chains() const;
  int num_burn_in() const;
  int thin() const;
  // (num_iterations + 1) x num_chains, row t after iteration t (row 0: the start): sigma^2 (regression only), and the share of the trees whose
  // proposal was accepted (row 0 is 0). Kept sample j of a chain is the state after iteration num_burn_in + (j + 1) * thin - 1 (see bart.h).
  void sigsq_record(double* sigsqs) const;
  void acceptance_record(double* shares) const;

  void split_counts(int* counts) const;        // num_samples x num_features
  // The same or, with count_trees, the number of trees that split on each feature: R's get_var_counts_over_chain(type = "trees")
  void inclusion_counts(bool count_trees, int* counts) const;
  // R's get_var_props_over_chain(): the share of every feature among the splits (count_trees: among the uses by trees) of all samples; num_features
  std::vector<double> inclusion_shares(bool count_trees) const;
  // With the sparse prior, in the program that built the model (else empty): the posterior means of the split probabilities (num_features; R's
  // fit$split_probs), and the draws of the concentration of their Dirichlet distribution, (num_iterations + 1) x num_chains (R's fit$split_concentrations)
  const std::vector<double>& split_probabilities() const;
  const std::vector<double>& split_concentrations() const;
  void interaction_counts(int* counts) const;  // num_features x num_features, upper triangle
  // of sigma^2 or, for classification, of the number of leaves (that of the summary is of f(x), see summary())
  Convergence convergence() const;
  // R's summary(): the text summary.bartMachine prints, for the engine version given. labels: none, or the names of a classification
  // model's levels coded 1 and 0 (R's y_levels; none: labels() or, without them, "1" and "0"); prob_rule: R's prob_rule_class, for the confusion matrix. A model
  // fitted in this program keeps what R prints about its training data and build, and the 50 rows whose f(x) gives the R-hat and the sampling error of the mean prediction; a loaded one, as in R, does not.
  std::string summary(const std::string& version, const std::vector<std::string>& labels = {}, double prob_rule = 0.5) const;
  // The numbers of the list that R's summary() returns, by its names (bart.h, bart_summary_values(), lists them); glance() takes its row from them
  Results summary_values(double prob_rule = 0.5) const;
  // The held-out errors of R's summary(new_data = , new_y = ), at rows the model was not fitted to: held_out_n and, regression, held_out_rmse and
  // held_out_coverage (the share of y within the 95% prediction interval), classification held_out_misclassification_error and held_out_brier_score.
  // y: one per row of data; classification 1 or 0. summary_with_held_out() puts them into the text of the summary
  Results held_out_errors(const Table& data, const double* y, double prob_rule, int num_threads) const;
  int num_rows() const;  // of the training data; 0 for a loaded model

  // The assumptions about the noise, of a regression fitted in this program, which knows its response and in-sample fit (bart.h lists the results).
  // R's check_assumption_homoskedasticity(); training: the table the model was fitted to
  Results check_homoskedasticity(const Table& training, const HomoskedasticityOptions& options, int num_threads, const ShareDone& progress = nullptr) const;
  // R's check_assumption_independence()
  Results check_independence(const IndependenceOptions& options, int num_threads, const ShareDone& progress = nullptr) const;
  // R's check_assumption_error_normality(); as there, also of a model with additions to the sampler (ExtendedModel::trees()), whose residuals are those of the whole model
  Results check_error_normality() const;
  // R's bart_machine_convergence_diagnostics(): R-hat, bulk and tail ESS and the Geweke z-scores of sigma^2 (regression), k (if sampled), the
  // number of leaves and f(x) at rows of the training data, with the flags, as named arrays (bart.h, bart_convergence_diagnostics(), lists
  // them). training: the training data (only their rows to check are used), needed when rows are to be checked; nullptr if none are.
  Results convergence_diagnostics(const Table* training, const ConvergenceOptions& options, int num_threads) const;
  // R's print.bartMachine_convergence(): the text it prints of the diagnostics, line for line
  static std::string convergence_text(const Results& diagnostics, int max_rows_shown = 10);

  // The nodes (added in 2.3.0). A model does not keep its training data: training must be the table it was fitted to (for a model fitted in
  // this program, of as many rows), which the results describe. new_data: other rows, or null for the training data.
  // num_rows x num_samples x num_trees, element (i, g, m) at i + num_rows * (g + num_samples * m): the leaf of every row in every tree, by its
  // position in the tree (NodeTable::node)
  void leaves(const Table& data, int* leaf) const;
  // R's node_prediction_training_data_indices(): new_data num_rows x num_samples x num_trees x training num_rows, element (s, g, m, i) at
  // s + n_star * (g + num_samples * (m + num_trees * i)): 1 where row s of new_data and training row i reach the same leaf of tree m of sample g
  void same_leaf(const Table& training, const Table* new_data, unsigned char* same) const;
  // R's get_projection_weights() (without regression_kludge): new_data num_rows x training num_rows
  void projection_weights(const Table& training, const Table* new_data, int num_threads, double* weights) const;
  // The same with regression_kludge = TRUE: times the slope of the least-squares line of the predictions at new_data on the weights' averages of y,
  // the response of the training data (regression only; NaN if these averages do not vary)
  void scaled_projection_weights(const Table& training, const double* y, const Table* new_data, int num_threads, double* weights) const;
  // R's extract_raw_node_data(g = sample + 1) as a table (NodeTable); training may be null (no numbers of records, no posterior moments)
  NodeTable node_table(const Table* training, int sample) const;
  // The range of the response, which the leaf values of a regression are scaled to: leaf_value v is (v + 1/2) (y_max - y_min) + y_min on its scale
  double y_min() const;
  double y_max() const;

  // R's warning when new data have features that the training data did not (extra columns, or levels of a factor), which predictions ignore; "": none
  std::string new_data_warning(const Table& data) const;
  internal::CheckSubject check_subject() const;  // for bart_model_checks.hpp

 private:
  // convergence_diagnostics() with the draws of f(x) from f_draws, at the rows of the table it gets: rows x num_samples; probabilities: they are pnorm(f(x))
  using DrawsAt = std::function<std::vector<double>(const Table&)>;
  Results convergence_with_f(const Table* training, const ConvergenceOptions& options, bool probabilities, const DrawsAt& f_draws,
                             const std::vector<double>& tau_sq = {}) const;  // tau_sq: the kept draws of the variance of random intercepts, checked too if there are any
  // summary() and summary_values() with the R-hat and the sampling error of that f(x)
  std::string summary_with_f(const std::string& version, const std::vector<std::string>& labels, double prob_rule, const DrawsAt& f_draws) const;
  Results summary_values_with_f(double prob_rule, const DrawsAt& f_draws) const;
  friend struct ModelAssembly;  // in bart.cpp: makes a model of what the engine built
  struct Data;  // in bart.cpp
  explicit BartModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;  // copies of a model share it
  std::vector<std::string> labels_;
};

// A grid of hyperparameters: every vector has num_points elements or is empty, which means the value in the options
struct Grid {
  int num_points = 1;
  std::vector<double> k, q, nu, alpha;
  std::vector<int> num_trees;
};
// num_rows x num_points: out-of-fold predictions. fold: 1, ..., num_folds for every row; empty: at random. For regression: num_variance_trees above 0 for
// heteroskedastic models (variance_prior_sd: the prior of their variance forest), and ln_density for the log predictive densities of y, like the result, by models with other seeds (see bart_refits.h).
// via: what the predictions of a regression are of the posterior draws
std::vector<double> cross_validate(const Table& data, const double* y, const FitOptions& options, const Grid& grid,
                                   const std::vector<int>& fold, int num_folds, int num_threads, const ShareDone& progress = nullptr,
                                   int num_variance_trees = 0, std::vector<double>* ln_density = nullptr, double variance_prior_sd = 1.5,
                                   SummarizePosteriorVia via = SummarizePosteriorVia::mean);

// Permutation test of columns of the table, whose rows are permuted together; none: of all, by permuting the response
struct PermutationTest {
  double fit = NaN;                   // of the model to its training data: the pseudo R^2, or the share misclassified at the probability 1/2
  std::vector<double> permuted_fits;  // of models of permuted data
  double p_value = NaN;               // (b + 1) / (number of them + 1), where b of them fit at least as well
};
// stop_after > 0 (added in 2.3.0): the test ends with the permutation, in their order, that is the stop_after-th to fit at least as well as the
// model, and permuted_fits is shorter then (the sequential p-value of Besag and Clifford 1991; the result does not depend on the number of threads)
PermutationTest permutation_test(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& columns,
                                 int num_permutations, int num_threads, const ShareDone& progress = nullptr, int stop_after = 0);
// stop_after for R's stop_alpha (between 0 and 1; NaN: 0, no early stop): max(1, floor(stop_alpha (num_permutations + 1) + 1e-8)) (the engine's,
// declared in bart_refits.h)
int permutation_stop_after(double stop_alpha, int num_permutations);
// What the least-squares regression of y on the model matrix of data (model_matrix_of() with the default options) leaves: R's linearity_test()
// builds its model of these. NaN for rows with missing values, which the regression leaves out.
std::vector<double> ols_residuals_of(const Table& data, const double* y);
// R's linearity_test(X = data, y = y) (added in 2.3.0): a model with these options (regression) of ols_residuals_of(data, y), whose fit is compared
// with that of models of num_permutations null draws: the residuals on the same design of the residuals with random signs, each divided by
// sqrt(1 - its leverage) (the sign-flip null of permuted_fit in bart_refits.h, which holds for heteroskedastic noise too). stop_after as for
// permutation_test. No value of data may be missing.
PermutationTest linearity_test(const Table& data, const double* y, const FitOptions& options, int num_permutations, int num_threads,
                               const ShareDone& progress = nullptr, int stop_after = 0);
// num_rows x features_of(data, options).size(): the model matrix the trees of a model of data with these options would split on (R's
// dummify_data() with the default options), NaN where a value is missing
std::vector<double> model_matrix_of(const Table& data, const FitOptions& options);

// num_models x num_features: the share of every feature among the splits (or, count_trees, among the trees that use it) of models of the data with the
// options, as R's investigate_var_importance()
std::vector<double> replicate_inclusion(const Table& data, const double* y, const FitOptions& options, int num_replicates, bool count_trees,
                                        int num_threads, const ShareDone& progress = nullptr);
// num_features x num_features, upper triangle (the rest NaN): the mean and standard deviation over num_models models of how often two features
// interact, as R's interaction_investigator()
struct Interactions {
  std::vector<double> mean, sd;
};
Interactions replicate_interactions(const Table& data, const double* y, const FitOptions& options, int num_replicates, int num_threads,
                                    const ShareDone& progress = nullptr);
// num_replicates x tree_counts.size(): the RMSE of models with that many trees, on a share holdout_share of the rows held out at random, or in sample (regression)
std::vector<double> rmse_by_num_trees(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& tree_counts,
                                      int num_replicates, bool in_sample, double holdout_share, int num_threads, const ShareDone& progress = nullptr);

// Sums or means of the rows (of_rows) or columns of an n x m column-major matrix: plain double sums in index order, a mean divided once by its
// count; with skip_nan, NaN entries left out (none left: NaN). R's averages bit for bit (the engine's, declared in bart_summaries.h).
std::vector<double> reduce_matrix(const double* x, int n, int m, bool of_rows, bool mean, bool skip_nan);

// The posterior mean, standard deviation and central interval of each row of an n x num_draws matrix of draws, as R's summaries of effects (tidy() of a
// causal model at another conf_level): n x 4, the columns mean, sd, lower, upper
std::vector<double> summarize_draws(const double* draws, int n, int num_draws, double conf_level);

// The text of the summary of a model (of any class that has held_out_errors()) with these errors in place of the line that says how to get them, as R's
// summary() with new_data and new_y
std::string summary_with_held_out(const std::string& summary, const Results& held_out);

// R's in-sample errors of a model (summary(), the engine's regression_errors / classification_errors) bit for bit.
// Regression: {L1, L2, rmse, pseudo R^2} of the predictions for y.
std::vector<double> regression_error_values(const double* y, const double* prediction, int n);
// Of a quantile model: {mean check loss, pseudo R^1 (Koenker and Machado), share of the y at most the prediction} for that quantile
std::vector<double> quantile_error_values(const double* y, const double* prediction, int n, double quantile);
// Classification: y 1 for the first class, 0 for the second; prob the probability of the first, which is predicted when above prob_rule.
// counts: 4 numbers, [actual][predicted] row-major with 0 for the first class; returns {misclassified share, Brier score, log loss}.
std::vector<double> classification_error_values(const double* y, const double* prob, int n, double prob_rule, int* counts);

// The names of the columns that the trees of a model of this data would split on
std::vector<std::string> features_of(const Table& data, const FitOptions& options);

// Variable selection by permutation of the response (Bleich et al. 2014), by the local, the global max and the global SE rule. Nothing can be
// chosen if 1 / (num_permutations + 1) > alpha.
struct SelectedVariables {
  std::vector<std::string> features;
  std::vector<double> inclusion;  // the average share of the splits of every feature
  std::vector<int> chosen[3];     // numbers of features, by decreasing inclusion
  // what a feature's inclusion must exceed to be chosen by each rule (infinite if nothing can be chosen)
  std::vector<double> local_cutoff, global_se_cutoff;
  double global_max_cutoff = NaN;
};
SelectedVariables select_variables(const Table& data, const double* y, const FitOptions& options, int num_replicates, int num_permutations,
                                   int num_trees, double alpha, int num_threads, const ShareDone& progress = nullptr);

// ---- Added in 2.3.0: R's messages and warnings, cross-validation as in R, the search for hyperparameters ----

// What bartMachine(verbose = TRUE) prints before the sampler starts, line for line. target_level: of classification, the name of the level coded 1;
// integer_response: the response was given as whole numbers of the language's integer type.
std::string fit_messages(const Table& data, const FitOptions& options, const std::string& target_level = "1", bool integer_response = false);
// How this library was built (R's bart_machine_build_info()), a line "name=value" each: compiler, openmp (true or false), kernels (the vectorized version of the
// inner loops in use on this processor), fast_math (always false: results would differ)
std::string build_info();
// Prediction on a GPU (gpu/README.md): R's set_bart_machine_gpu(), bart_machine_gpu_status() and bart_machine_gpu_devices(). choice: auto, off, nvidia, amd,
// intel or apple; anything else is an error. The status is one line of text: the GPU, or CPU and why. The devices are a line each, best first, with tabs
// between name, vendor, backend, precision (double or single), integrated (true or false) and memory (bytes)
void set_gpu(const std::string& choice);
std::string gpu_status();
std::string gpu_devices_text();
// R's warning when no variable can be selected with so few permutations at this alpha; "": there are enough
std::string permutations_warning(int num_permutations, double alpha);

// What cross-validation minimizes (R's loss_function). brier, log and misclassification are for classification; ranked_probability_score is for ordinal
// responses only, whose default it is (bart_extended_models.hpp). rmse and log_density, minus the mean log predictive density of the held-out responses, are for
// regression, where the first three mean none given: then it is the RMSE, or log_density where heteroskedastic models are compared with others
enum class CvLoss { brier = 0, log = 1, misclassification = 2, ranked_probability_score = 3, rmse = 4, log_density = 5 };

// R's k_fold_cv() at every point of a grid (P in all): the out-of-fold predictions and their errors. As there, a fold's model of a regression has one
// chain unless options.num_chains says otherwise, and the folds follow from the seed. The results: folds (n; from 1), y_hat (n x P; for
// classification, probabilities), the hyperparameters k, nu, q, alpha, num_trees (P each), and by point
//   regression      L1_err, L2_err, rmse, PseudoRsq; with CvLoss::log_density also log_density, the mean log predictive density of the responses, and
//                   pointwise_log_density (n x P), that of each, by models whose seeds are not those of the other losses (as in R)
//   classification  confusion_matrix (3 x 3P, the points' matrices side by side: actual classes in rows, predicted in columns, the class coded 1 first,
//                   and the shares of errors in the margins, rounded to 3 decimals as in R), misclassification_error (rounded likewise), brier_score, log_loss
// and oos_error (P), the error that loss names, and best, the point (from 0) with the smallest (the first of ties; NaN if none is defined).
// via (regression): what the predictions are of the posterior draws, and so the errors. With another than the mean no two points share models. Of models of log(y) with the mean also
// unreliable_means (P), see unreliable_means_warning().
Results k_fold_cv(const Table& data, const double* y, const FitOptions& options, const Grid& grid, const std::vector<int>& fold, int num_folds,
                  CvLoss loss, double prob_rule, int num_threads, const ShareDone& progress = nullptr, SummarizePosteriorVia via = SummarizePosteriorVia::mean);
// R's warning that a few extreme draws rule the posterior means of a model of log(y) at some rows, so that they can be far too large; "": at none. The number of these rows is
// unreliable_means of the results of ExtendedModel::predict() and held_out_errors(), k_fold_cv() and regression_k_fold_cv() (of several points give the largest). (The engine's, declared in bart_summaries.h)
std::string unreliable_means_warning(int num_unreliable, int num_rows);

enum class CvSearch { grid = 0, random = 1, halving = 2, bayesopt = 3 };

// The arguments of R's bartMachineCV() besides those of the model. An empty vector is R's default: num_trees 50 and 200; k 2, 3, 5 for regression and
// 0.5, 1, 2 for classification, or only 2 if k is drawn; (nu, q) (3, 0.9), (3, 0.99), (10, 0.75) for regression; alpha and num_cuts those of the options.
struct CvOptions {
  std::vector<int> num_trees_cvs;
  std::vector<double> k_cvs, nu_cvs, q_cvs, alpha_cvs;  // nu_cvs and q_cvs are pairs (nu_q_cvs), for regression only
  std::vector<int> num_cuts_cvs;                        // 0: the values of the data
  std::vector<int> sample_k_cvs, sparse_cvs;            // 0 and 1: compares both; one value is that of the option, none leaves it. With a drawn k only k = 2 is tried
  std::vector<int> heteroskedastic_cvs;                 // likewise, for fit_regression_cv() (bart_extended_models.hpp); with a variance forest only the first (nu, q) is tried
  std::vector<int> folds;                               // 1, ..., num_folds for every row; empty: at random
  int num_folds = 5;                                    // k_folds
  CvSearch search = CvSearch::grid;                     // but for the grid, the values above are the ends of the ranges
  int search_budget = 0;                                // the work, in settings; 0: the size of the grid
  CvLoss loss = CvLoss::brier;
  double prob_rule = 0.5;                               // for the misclassification loss
  double cv_chain_share = 1;
  bool share_models = true;
};

// The settings tried, in the order of their errors, the chosen one first (R's cv_stats): k, nu, q, num_trees, oos_error, percent_diff ("% diff with
// lowest"; for CvLoss::log_density, whose errors can have any sign, that of their exponentials), alpha, num_cuts (NaN: the values of the data), share (of the length of the chains the error is from; 1 for a grid). folds (n). With a search
// also its trials in their order (R's cv_trials): trial_k, trial_nu, trial_q, trial_alpha, trial_num_trees, trial_share, trial_oos_error, trial_round,
// trial_num_cuts. With two values of sample_k_cvs, sparse_cvs or heteroskedastic_cvs also sample_k, sparse or heteroskedastic (1 or 0), and trial_sample_k, ...
struct CvModel;
CvModel fit_cv(const Table& data, const double* y, const FitOptions& options, const CvOptions& cv, int num_threads, const ShareDone& progress = nullptr);
struct CvModel {
  BartModel model;   // of all rows with the chosen setting: R's bartMachineCV()
  FitOptions options;  // the ones it was built with
  Results stats;
};
// What bartMachineCV(verbose = TRUE) prints of the settings: before it tries them, and of the chosen one
std::string cv_try_messages(const FitOptions& options, const CvOptions& cv);
std::string cv_win_message(const FitOptions& options, const CvOptions& cv, const Results& stats);

// R's var_selection_by_permute_cv(): the rule of select_variables whose selected features predict best out of fold, and what it selects from all rows.
// Results: folds (n), error_by_method (num_folds x 3: the squared errors or numbers misclassified of the local, global max and global SE rule),
// best_method (0, 1 or 2), important_vars_cv (the features it selects, numbers from 0, in the order of their names; may be empty), and of the selection
// on all rows inclusion (num_features) and chosen (num_features x 3, 1 or 0). The selecting models have the settings of R's: one chain for regression,
// at most 250 iterations of burn-in, at least 100 samples, no sparse prior.
struct SelectionCvOptions {
  std::vector<int> folds;
  int num_folds = 5, num_replicates = 5, num_permutations = 100, num_trees = 20, num_trees_final = 50;
  double alpha = 0.05, prob_rule = 0.5;
};
Results select_variables_cv(const Table& data, const double* y, const FitOptions& options, const SelectionCvOptions& selection, int num_threads,
                            const ShareDone& progress = nullptr);

}  // namespace bart

#endif
