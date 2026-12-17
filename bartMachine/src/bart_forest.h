#ifndef BARTMACHINE_FOREST_H
#define BARTMACHINE_FOREST_H

#include "bart_core.h"

#include "bart_kernels.h"

namespace bart {

// The kept trees of a model in flat arrays. Tree k = g * num_trees + m (tree m of posterior sample g) has its nodes at
// positions tree_start[k], ..., tree_start[k + 1] - 1, in breadth-first order, so the root is first and the right
// daughter of a split node directly follows the left one. This is the layout of bart_machine_export (inst/export_format.md).
struct ForestArrays {
  std::vector<int> tree_start{0};
  std::vector<int> split_attribute;            // 0-based column of the split; -1 for a leaf
  std::vector<double> value;                   // the split value (at most this goes left), or the leaf's value
  std::vector<int> left_child;                 // position counted from the root; -1 for a leaf
  std::vector<unsigned char> missing_right;    // a missing value goes right
  std::vector<double> leaf_y_avg;              // per leaf, in node order: the average response the leaf's tree saw
};

// A read-only view of the arrays, wherever they are held (in R's memory for a built model)
struct ForestView {
  int num_samples;
  int num_trees;
  int p;
  const int* tree_start;
  const int* split_attribute;
  const double* value;
  const int* left_child;
  const unsigned char* missing_right;

  int num_total_trees() const { return num_samples * num_trees; }
  // Checks that these are trees in breadth-first order, so that a damaged or hand-made model cannot make the engine read outside its memory
  void validate(std::size_t num_nodes, std::size_t length_tree_start) const;
};

// How a sum of trees becomes a prediction
struct ResponseScale {
  bool classification = false;
  double y_min = 0;
  double y_max = 1;
  double to_response(double tree_sum) const;
};

// Evaluates a forest at up to BLOCK records at a time. One object serves all threads, each with buffers of its own.
class ForestEvaluator {
 public:
  // num_records: how many will be evaluated in all. For many, the forest is first put into a form that is faster to evaluate.
  ForestEvaluator(const ForestView& forest, const ResponseScale& scale, double num_records);
  struct Buffers {
    std::vector<double> padded, sums, totals;
    std::vector<std::int64_t> masks;
    std::vector<std::int16_t> codes;
  };
  // x: the columns of the records, stride apart. draws: num_rows x num_samples with columns draws_stride apart, and mean: num_rows; either may be null
  void evaluate(const double* x, std::size_t stride, int num_rows, Buffers& buffers, double* draws, std::size_t draws_stride, double* mean) const;

 private:
  void rank_splits();
  void encode(const double* x, std::size_t stride, std::vector<std::int16_t>& codes) const;

  ForestView f_;
  ResponseScale scale_;
  // With ranks: the split values of every predictor that is used, in order. A record's code is the number of them below its value, so that the
  // value is at most the split value of rank r exactly if the code is at most r. Each predictor has two columns of codes, one in which missing
  // values go left everywhere and one in which they go right.
  bool ranked_ = false;
  std::vector<std::vector<double>> split_values_;
  std::vector<RankedSplit> splits_;
  std::vector<double> leaf_values_;
  std::vector<int> first_split_, first_leaf_;  // of every tree
};

// Evaluates the forest at the n rows of the column-major matrix x. draws (n x num_samples, column-major) and mean
// (length n: the draws added in sample order, divided by their number) may each be null.
void predict(const ForestView& forest, const ResponseScale& scale, const double* x, int n, int num_cores,
             double* draws, double* mean);

// The position (counted from the root) of the leaf of tree k that each row reaches
void find_leaves(const ForestView& forest, int k, const double* x, int n, int* leaf);

// num_samples x p (column-major): the splits on each predictor, or the trees that split on it at least once
void count_splits(const ForestView& forest, bool count_trees, int* counts);

// p x p (column-major), upper triangle: in how many trees a split on one of the two predictors has a split on the other
// somewhere below it
void count_interactions(const ForestView& forest, int* counts);

// num_samples x num_trees (column-major): the depth of the deepest leaf and the number of nodes of every tree
void tree_shapes(const ForestView& forest, int* depths, int* num_nodes);

}  // namespace bart

#endif
