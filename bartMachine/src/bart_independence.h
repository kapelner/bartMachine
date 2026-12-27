#ifndef BARTMACHINE_INDEPENDENCE_H
#define BARTMACHINE_INDEPENDENCE_H

#include "bart_core.h"

#include <cstdint>

namespace bart {

// Tests of independent noise, on the residuals of a model (R's independence_test). Each needs the structure along which rows could be
// dependent: an order (time), groups, or coordinates. The permutation tests shuffle the residuals with Rng(seed): under independence the
// residuals are exchangeable along any structure, so their p-value, (b + 1) / (B + 1) with b of B shuffles at least as extreme, is exact.
struct IndependenceTest {
  double statistic = NaN;
  double p_value = NaN;
  int df = 0;  // for chi-squared tests (Ljung-Box), else 0
  int n = 0;   // the residuals used
};

// Ljung and Box (1978): Q = n (n + 2) sum_{k=1}^{max_lag} r_k^2 / (n - k), with r_k the lag-k autocorrelation of the residuals in their
// order, chi-squared with max_lag degrees of freedom (as R's Box.test(type = "Ljung-Box"), without fitdf).
IndependenceTest ljung_box(const std::vector<double>& residuals_in_order, int max_lag);

// Durbin and Watson (1950): DW = sum (e_t - e_{t-1})^2 / sum e_t^2, near 2 for independent residuals, below 2 for positive
// autocorrelation. Two-sided permutation p-value: shuffles at least as far from 2 as the observed value.
IndependenceTest durbin_watson(const std::vector<double>& residuals_in_order, int num_permutations, std::int64_t seed);

// Residuals of the same group alike: the statistic is the one-way ANOVA estimate of the intraclass correlation of the residuals,
// (MSB - MSW) / (MSB + (n0 - 1) MSW); its permutation p-value counts shuffles with a between-group sum of squares at least as large.
// group: 0, 1, ..., num_groups - 1 for each residual.
IndependenceTest group_test(const std::vector<double>& residuals, const std::vector<int>& group, int num_permutations, std::int64_t seed);

// Moran's I (1950) on symmetric k-nearest-neighbour weights from the coordinates (n x d, column-major, Euclidean distance; w_ij = 1 if
// either row is among the k nearest of the other): I = (n / W) sum_ij w_ij e_i e_j / sum_i e_i^2 of the centred residuals, above
// -1 / (n - 1) when near rows are alike. One-sided permutation p-value.
IndependenceTest morans_i(const std::vector<double>& residuals, const double* coordinates, int d, int k, int num_permutations,
                          std::int64_t seed);

}  // namespace bart

#endif
