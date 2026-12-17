#ifndef BARTMACHINE_FOREST_H
#define BARTMACHINE_FOREST_H

#include "bart_core.h"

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
  // Checks every index, so that a damaged or hand-made model cannot make the engine read outside its memory
  void validate(std::size_t num_nodes, std::size_t length_tree_start) const;
};

// How a sum of trees becomes a prediction
struct ResponseScale {
  bool classification = false;
  double y_min = 0;
  double y_max = 1;
  double to_response(double tree_sum) const;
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
