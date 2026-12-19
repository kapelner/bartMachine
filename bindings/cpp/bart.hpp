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
// layer over this for those that can only call C. R does not use either: it keeps models as R lists and calls bartMachine/src itself.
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

// Options (bart_options.h) and what else a user chooses. interaction_constraints are on columns of the table.
struct FitOptions : Options {
  bool classification = false;  // the response is 1 for the class whose probability is predicted and 0 for the other
  bool use_missing_data = false, missing_indicators = false;
  std::vector<double> column_weights;  // cov_prior_vec, one per column of the table; a factor's columns share its weight
};

// Gets the share of the work that is done; returns whether to go on
using ShareDone = std::function<bool(double)>;
struct Interrupted : std::runtime_error {
  Interrupted() : std::runtime_error("interrupted") {}
};

// Sets, for the calling thread, a function that every call into the engine from this thread asks about every 0.1 seconds whether to go on. It is how
// Ctrl+C of an interactive language, or a flag, stops any call, also predictions: the call then throws Interrupted. nullptr: none.
void set_interrupt_check(std::function<bool()> go_on);

// A column of the data that a model was built with
struct TrainingColumn {
  std::string name;
  bool is_factor = false;
  std::vector<std::string> levels;  // of a factor
};

class BartModel {
 public:
  static BartModel fit(const Table& data, const double* y, const FitOptions& options, int num_threads, const ShareDone& progress = nullptr);
  // num_models more models of the same data with the same options, with other trees: R's bartMachineArr(model, R = num_models + 1) holds the model
  // fitted with these options and these, bit for bit (the engine's replicates, whose seeds follow from options.seed).
  static std::vector<BartModel> replicates(const Table& data, const double* y, const FitOptions& options, int num_models, int num_threads,
                                           const ShareDone& progress = nullptr);

  // A model as the bytes of a model file (bartMachine/inst/model_file_format.md), on any machine. The training data are not kept.
  // version 2 (compact trees) is the default; version 1 is the layout of 2.2, which every version reads. Both are read.
  std::vector<unsigned char> serialize(int version = 2) const;
  static BartModel deserialize(const unsigned char* bytes, std::size_t size);

  bool classification() const;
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
  // The average over models of their predictions at the rows of data, as R's predict() of a bartMachineArr (the engine's average_prediction):
  // the models were fitted to the same data, so they have the same columns. num_rows numbers into mean.
  static void average_prediction(const std::vector<const BartModel*>& models, const Table& data, int num_threads, double* mean);
  void posterior(const Table& data, int num_threads, double* draws) const;                             // num_rows x num_samples
  void credible_intervals(const Table& data, double coverage, int num_threads, double* ends) const;    // num_rows x 2
  // the same shape; draws_per_row: 0 for the exact quantiles, else so many simulated responses per row
  void prediction_intervals(const Table& data, double coverage, int draws_per_row, int num_threads, double* ends) const;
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
  void interaction_counts(int* counts) const;  // num_features x num_features, upper triangle
  // of sigma^2 or, for classification, of the number of leaves
  Convergence convergence() const;

 private:
  friend struct ModelAssembly;  // in bart.cpp: makes a model of what the engine built
  struct Data;  // in bart.cpp
  explicit BartModel(std::shared_ptr<const Data> data) : data_(std::move(data)) {}
  std::shared_ptr<const Data> data_;  // copies of a model share it
};

// A grid of hyperparameters: every vector has num_points elements or is empty, which means the value in the options
struct Grid {
  int num_points = 1;
  std::vector<double> k, q, nu, alpha;
  std::vector<int> num_trees;
};
// num_rows x num_points: out-of-fold predictions. fold: 1, ..., num_folds for every row; empty: at random.
std::vector<double> cross_validate(const Table& data, const double* y, const FitOptions& options, const Grid& grid,
                                   const std::vector<int>& fold, int num_folds, int num_threads, const ShareDone& progress = nullptr);

// Permutation test of columns of the table, whose rows are permuted together; none: of all, by permuting the response
struct PermutationTest {
  double fit = NaN;                   // of the model to its training data: the pseudo R^2, or the share misclassified at the probability 1/2
  std::vector<double> permuted_fits;  // of models of permuted data
  double p_value = NaN;               // (b + 1) / (number of them + 1), where b of them fit at least as well
};
PermutationTest permutation_test(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& columns,
                                 int num_permutations, int num_threads, const ShareDone& progress = nullptr);

// num_models x num_features: the share of every feature among the splits (or, count_trees, among the trees that use it) of models of the data with the
// options, as R's investigate_var_importance()
std::vector<double> replicate_inclusion(const Table& data, const double* y, const FitOptions& options, int num_models, bool count_trees,
                                        int num_threads, const ShareDone& progress = nullptr);
// num_features x num_features, upper triangle (the rest NaN): the mean and standard deviation over num_models models of how often two features
// interact, as R's interaction_investigator()
struct Interactions {
  std::vector<double> mean, sd;
};
Interactions replicate_interactions(const Table& data, const double* y, const FitOptions& options, int num_models, int num_threads,
                                    const ShareDone& progress = nullptr);
// num_replicates x num_trees.size(): the RMSE of models with that many trees, on a share held_out of the rows held out at random, or in sample (regression)
std::vector<double> rmse_by_num_trees(const Table& data, const double* y, const FitOptions& options, const std::vector<int>& num_trees,
                                      int num_replicates, bool in_sample, double held_out, int num_threads, const ShareDone& progress = nullptr);

// Sums or means of the rows (of_rows) or columns of an n x m column-major matrix: plain double sums in index order, a mean divided once by its
// count; with skip_nan, NaN entries left out (none left: NaN). R's averages bit for bit (the engine's, declared in bart_summaries.h).
std::vector<double> reduce_matrix(const double* x, int n, int m, bool of_rows, bool mean, bool skip_nan);

// R's in-sample errors of a model (summary(), the engine's regression_errors / classification_errors) bit for bit.
// Regression: {L1, L2, rmse, pseudo R^2} of the predictions for y.
std::vector<double> regression_error_values(const double* y, const double* prediction, int n);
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
SelectedVariables select_variables(const Table& data, const double* y, const FitOptions& options, int num_for_average, int num_permutations,
                                   int num_trees, double alpha, int num_threads, const ShareDone& progress = nullptr);

}  // namespace bart

#endif
