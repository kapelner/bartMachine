#ifndef BARTMACHINE_KERNELS_H
#define BARTMACHINE_KERNELS_H

#include "bart_core.h"

namespace bart {

// The fit of a tree: that of record i is value[leaf[i]]
struct LeafFit {
  const std::uint16_t* leaf;  // null: no tree
  const double* value;        // num_values of them, at least MIN_VALUES, so that 4 can be loaded at once
  int num_values;
  static constexpr int MIN_VALUES = 4;
};

// The loops the engine spends most of its time in. There are several versions of them, for different processors, and the
// best one is chosen when the package is loaded, so that the portable build that CRAN distributes gets them too. All
// versions give the same results to the last bit: each works on 4 numbers at a time in the same order, whatever the width of
// the registers, and none fuses a multiplication with an addition where the others do not (tested by
// cpp_tests/test_kernels.cpp).
// A split of a tree whose split values are replaced by their ranks, so that 16 records are compared at once: the records at label "at" go to
// label "left" if their code in the column is at most rank, else to "right". Leaves have the labels 0, 1, ....
struct RankedSplit {
  int column;
  std::int16_t rank;
  std::uint16_t at, left, right;
};

struct Kernels {
  const char* name;

  // Sums with four running totals s[i % 4], added up as ((s0 + s1) + s2) + s3, then the last n % 4 numbers one by one
  double (*sum)(const double* x, int n);
  double (*sum_at)(const double* x, const int* at, int n);  // of x[at[0]], ..., x[at[n - 1]]
  double (*sum_of_squares)(const double* x, int n);         // each square fused with its addition

  // The residuals for the next tree. Tree "in" was just sampled: its values are added to total, the sum of the fits of
  // all trees but one. Then tree "out" leaves total, and r is what it has to fit: the response less all other trees.
  // There may be no tree "in".
  void (*next_residuals)(int n, const double* y, double* total, double* r, const LeafFit& in, const LeafFit& out);
  // total += value[leaf]
  void (*add_fit)(int n, double* total, const LeafFit& fit);

  // For the BLOCK records of a block with values x of a split predictor: those of the node's records (mask: all bits set)
  // that go to the left and to the right daughter
  void (*split_block)(const double* x, double split_value, bool missing_right, const std::int64_t* mask,
                      std::int64_t* left, std::int64_t* right);
  // sums += value for the records in mask
  void (*add_block)(double* sums, double value, const std::int64_t* mask);
  // sums += the leaf values of a tree with at least one split, the root first and daughters after their parent, for the BLOCK records of a block. The codes
  // of column c start at codes + c * BLOCK. There must be 4 readable numbers from leaf_values on.
  void (*add_ranked_tree)(const RankedSplit* splits, int num_splits, const double* leaf_values, int num_leaves, const std::int16_t* codes,
                          double* sums);
};

constexpr int BLOCK = 64;

// The version in use
const Kernels& kernels();
// The names of the versions that this processor can run, the best one last ("scalar" and "vector" always, "avx2")
std::vector<std::string> kernel_names();
// Uses the version of that name from now on (for tests and benchmarks); false if this processor cannot run it
bool use_kernels(const std::string& name);

}  // namespace bart

#endif
