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
  double (*dot)(const double* x, const double* y, int n);   // of x[i] * y[i], not fused
  void (*subtract_multiple)(double* y, double factor, const double* x, int n);  // y -= factor * x, not fused
  // The same for 4 vectors x that start `stride` numbers after each other, with the same bits as one by one
  void (*dot_4)(const double* x, std::ptrdiff_t stride, const double* y, int n, double* out);
  void (*subtract_multiples_4)(double* y, const double* factors, const double* x, std::ptrdiff_t stride, int n);

  // The residuals for the next tree. r is the response less all trees but "in", which was just sampled; it becomes the response less all trees but
  // "out": r = (r - fit of in) + fit of out. There may be no tree "in".
  void (*next_residuals)(int n, double* r, const LeafFit& in, const LeafFit& out);
  // Splits records 0, ..., n - 1 by the codes of a predictor: those whose code + shift (which may wrap around) is at most last_left go left. Returns their
  // number, and in sums the sums of r of both sides, each with four running totals by i % 4.
  int (*split_sums)(int n, const double* r, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, double sums[2]);
  // Splits the n records whose numbers are given by their codes, as split_sums does, and returns how many go left: split_rows writes the numbers of the records of either
  // side to left and right, split_values their r, in their order. Both have room for MAX_OVERRUN more than n.
  int (*split_rows)(int n, const int* records, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, int* left, int* right);
  int (*split_values)(int n, const int* records, const double* r, const std::uint16_t* codes, std::uint16_t shift, std::uint16_t last_left, double* left, double* right);
  static constexpr int MAX_OVERRUN = 8;
  // total += value[leaf]
  void (*add_fit)(int n, double* total, const LeafFit& fit);

  // For the BLOCK records of a block with values x of a split predictor: those of the node's records (mask: all bits set)
  // that go to the left and to the right daughter
  void (*split_block)(const double* x, double split_value, bool missing_right, const std::int64_t* mask,
                      std::int64_t* left, std::int64_t* right);
  // sums += value for the records in mask
  void (*add_block)(double* sums, double value, const std::int64_t* mask);
  // The labels of the leaves that the BLOCK records of a block reach in a tree with at least one split, the root first and daughters after their parent.
  // The codes of column c start at codes + c * BLOCK.
  void (*label_records)(const RankedSplit* splits, int num_splits, const std::int16_t* codes, std::uint16_t* label);
  // out[i] = normal_cdf(x[i]), see bart_math.h; out may be x
  void (*normal_cdfs)(const double* x, double* out, int n);
  // The same without the clamping: out[i] = normal_cdf_unclamped(x[i])
  void (*normal_cdfs_unclamped)(const double* x, double* out, int n);
  // out[i] = portable_exp(x[i]) and portable_log(x[i]), see bart_elementary.h; out may be x
  void (*exps)(const double* x, double* out, int n);
  void (*logs)(const double* x, double* out, int n);
  // For each of n simulated vectors, which of g[k] + e[k * n + i], k = 0, ..., d - 1, is the largest and above 0 (the first of ties), or d if none is:
  // counts[0], ..., counts[d] are how often
  void (*count_highest)(const double* g, const double* e, int d, int n, int* counts);
  // total[i] = ((total[i] + x[0][i]) + x[1][i]) + ..., for num vectors x of n numbers
  void (*add_vectors)(double* total, const double* const* x, int num, int n);
  // Which of the BLOCK codes are at most rank: bit i for code i
  std::uint64_t (*at_most)(const std::int16_t* codes, std::int16_t rank);
  // Copies the numbers of x from low to high, both included, to kept, which has room for n, in their order, and returns how many they are; below: how many are
  // less than low. -1 if one of x is NaN (then kept and below mean nothing).
  int (*keep_between)(const double* x, int n, double low, double high, double* kept, int* below);
};

constexpr int BLOCK = 64;

// The version in use
const Kernels& kernels();
// The names of the versions that this processor can run, the best one last ("scalar" and "vector" always, "avx2" where the processor has
// AVX2 and FMA, "avx512" where it also has AVX-512 with VBMI2 (Ice Lake, Zen 4 and later), except in builds by GCC on 64-bit Windows: GCC bug 54412,
// see bart_kernels.cpp)
std::vector<std::string> kernel_names();
// Uses the version of that name from now on (for tests and benchmarks); false if this processor cannot run it
bool use_kernels(const std::string& name);

}  // namespace bart

#endif
