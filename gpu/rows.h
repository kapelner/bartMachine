// What the kernels with double precision do for one row after the trees: class probabilities, prediction intervals and summaries of effects. Plain C++, as trees.h.
#ifndef BARTMACHINE_GPU_ROWS_H
#define BARTMACHINE_GPU_ROWS_H

#include "trees.h"

#include <cmath>

namespace bart_gpu {

// ---- The normal distribution function from a table. Most GPUs do few calculations in double, and erfc takes many: with the first six terms of the Taylor
// series at the nearest of 128 points per unit, the function takes about 10, with an error below 1e-15, and its density as many, with one below 1e-13.
constexpr int TABLE_PER_UNIT = 128, TABLE_TERMS = 6, TABLE_POINTS = 18 * TABLE_PER_UNIT + 1;
constexpr double TABLE_END = 9;  // from -9 to 9; beyond, the function is 0 or 1 to 1e-18

inline void fill_table(double* table) {
  for (int i = 0; i < TABLE_POINTS; i++) {
    const double x = -TABLE_END + static_cast<double>(i) / TABLE_PER_UNIT, density = std::exp(-0.5 * x * x) * 0.39894228040143267794;
    double* c = table + i * TABLE_TERMS;
    c[0] = 0.5 * std::erfc(-x * 0.70710678118654752440);
    c[1] = density;
    c[2] = density * -x / 2;
    c[3] = density * (x * x - 1) / 6;
    c[4] = density * -(x * x * x - 3 * x) / 24;
    c[5] = density * (x * x * x * x - 6 * x * x + 3) / 120;
  }
}

BART_DEVICE inline const double* table_terms(const double* table, double x, double* d) {
  const int i = static_cast<int>((x + TABLE_END) * TABLE_PER_UNIT + 0.5);
  *d = x - (-TABLE_END + i * (1.0 / TABLE_PER_UNIT));
  return table + i * TABLE_TERMS;
}

BART_DEVICE inline double table_cdf(const double* table, double x) {
  if (!(x > -TABLE_END)) {
    return 0;
  }
  if (x >= TABLE_END) {
    return 1;
  }
  double d;
  const double* c = table_terms(table, x, &d);
  return c[0] + d * (c[1] + d * (c[2] + d * (c[3] + d * (c[4] + d * c[5]))));
}

// as the engine's normal_cdf, which stays away from 0 and 1
BART_DEVICE inline double clamped_cdf(const double* table, double x) {
  const double p = table_cdf(table, x);
  return p < 1e-14 ? 1e-14 : p > 1 - 1e-14 ? 1 - 1e-14 : p;
}

// ---- Class probabilities of a probit model from the utilities g, as bart_multinomial.cpp

constexpr int MOST_CLASSES = 16;
// The number of classes K is known to the compiler for the usual numbers, so that what is kept per class is in registers; 0: any number up to MOST_CLASSES
constexpr int room_for(int K) { return K > 0 ? K : MOST_CLASSES; }

// The integral over the utility of class k times the probabilities that the others are below, on the engine's grid
template <int K>
BART_DEVICE inline void independent_probabilities(const double* table, const double* g, int any_classes, double below, double above, double step, double* p) {
  const int num_classes = K > 0 ? K : any_classes;
  double highest = g[0], cdf[room_for(K)], density[room_for(K)];
  for (int k = 0; k < num_classes; k++) {
    highest = g[k] > highest ? g[k] : highest;
    p[k] = 0;
  }
  const int num_points = static_cast<int>((below + above) / step) + 1;
  for (int t = 0; t < num_points; t++) {
    const double u = highest - below + t * step;
    for (int k = 0; k < num_classes; k++) {
      const double x = u - g[k];
      density[k] = 0;
      if (!(x > -TABLE_END)) {
        cdf[k] = 0;
      } else if (x >= TABLE_END) {
        cdf[k] = 1;
      } else {
        double d;
        const double* c = table_terms(table, x, &d);
        cdf[k] = c[0] + d * (c[1] + d * (c[2] + d * (c[3] + d * (c[4] + d * c[5]))));
        if (x >= -below && x <= above) {
          density[k] = c[1] + d * (2 * c[2] + d * (3 * c[3] + d * (4 * c[4] + d * (5 * c[5]))));
        }
      }
    }
    double before = 1;
    for (int k = 0; k < num_classes; k++) {  // density[k] times the cdfs of the classes before it
      density[k] *= before;
      before *= cdf[k];
    }
    double after = 1;
    for (int k = num_classes - 1; k >= 0; k--) {
      p[k] += density[k] * after;
      after *= cdf[k];
    }
  }
  double total = 0;
  for (int k = 0; k < num_classes; k++) {
    total += p[k];
  }
  for (int k = 0; k < num_classes; k++) {
    p[k] /= total;
  }
}

// The shares of num_mc fixed normal vectors (normals: num_mc numbers of each utility) with which each class has the highest utility; the last class has utility 0
template <int K>
BART_DEVICE inline void correlated_probabilities(const double* g, int any_utilities, const double* normals, int num_mc, double* p) {
  const int num_utilities = K > 0 ? K - 1 : any_utilities;
  int count[room_for(K)];
  for (int k = 0; k <= num_utilities; k++) {
    count[k] = 0;
  }
  for (int m = 0; m < num_mc; m++) {
    int best = num_utilities;
    double highest = 0;
    for (int k = 0; k < num_utilities; k++) {
      const double w = g[k] + normals[static_cast<int64_t>(k) * num_mc + m];
      const bool higher = w > highest;
      highest = higher ? w : highest;
      best = higher ? k : best;
    }
    for (int k = 0; k <= num_utilities; k++) {
      count[k] += best == k ? 1 : 0;
    }
  }
  for (int k = 0; k <= num_utilities; k++) {
    p[k] = static_cast<double>(count[k]) / num_mc;
  }
}

// ---- The quantile p of the equal mixture of n normal distributions, as mixture_quantile() of bart_summaries.cpp: secant steps from the quantile of the normal
// distribution with the same mean and variance. means: stride apart. start: the quantile p of the standard normal distribution, density: that there

BART_DEVICE inline double mixture_above(const double* table, const double* means, int stride, const double* precisions, int n, double p, double y) {
  double sum = 0;
  for (int g = 0; g < n; g++) {
    sum += table_cdf(table, (y - means[static_cast<int64_t>(g) * stride]) * precisions[g]);
  }
  return sum / n - p;
}

BART_DEVICE inline double mixture_quantile(const double* table, const double* means, int stride, const double* precisions, int n, double mean, double sd, double p,
                                           double start, double density) {
  if (!(sd > 0)) {
    return mean;
  }
  double y = mean + sd * start, error = mixture_above(table, means, stride, precisions, n, p, y);
  double low = 0, high = 0, slope = density / sd;
  bool has_low = false, has_high = false;
  for (int step = 1; step < 300 && error != 0; step++) {
    if (error < 0) {
      low = y;
      has_low = true;
    } else {
      high = y;
      has_high = true;
    }
    const bool bracketed = has_low && has_high, has_slope = slope > 0;
    double next = has_slope ? y - error / slope : y;
    bool secant = true;
    if (bracketed && (step % 4 == 0 || !has_slope || !(next > low && next < high))) {
      next = low + (high - low) / 2;
      secant = false;
    } else if (!bracketed && (!has_slope || !(fabs(next - y) < 2 * sd))) {
      next = error < 0 ? y + 2 * sd : y - 2 * sd;
    }
    const double moved = next - y;
    if (fabs(moved) < (secant ? 1e-7 : 1e-12) * sd || (has_low && next == low) || (has_high && next == high)) {
      return next;
    }
    const double next_error = mixture_above(table, means, stride, precisions, n, p, next);
    slope = (next_error - error) / moved;
    y = next;
    error = next_error;
  }
  return y;
}

// ---- The kernels' work for row i of num_rows. leaves and what else is kept of a row are num_rows apart, as the GPU reads neighbors together

struct Response {  // how a sum of trees becomes a prediction
  int classification;
  double y_min, y_range;
};
BART_DEVICE inline double to_response(const double* table, const Response& r, double sum) {
  return r.classification != 0 ? clamped_cdf(table, sum) : (sum + 0.5) * r.y_range + r.y_min;
}

BART_DEVICE inline double mean_probability(const Trees<double>& f, const double* table, const int32_t* codes, int32_t* leaves, int stride) {
  double total = 0;
  for (int g = 0; g < f.num_samples; g++) {
    total += clamped_cdf(table, tree_sum(f, codes, g, leaves, stride));
  }
  return total / f.num_samples;
}

struct Classes {
  int num_utilities, num_classes;
  int num_mc;  // 0: independent utilities
  double below, above, step;
  int column, code;  // the column with this code in every row, for partial dependence; -1: none
};
// For the samples from, ..., to - 1: totals: num_classes numbers, apart apart, the sums of the probabilities; draws, if any: num_samples x num_classes, by class, stride
// apart; leaves: apart apart
template <int K>
BART_DEVICE inline void class_probabilities(const Trees<double>& f, const double* table, const double* normals, const Classes& c, int from, int to, const int32_t* codes,
                                            int32_t* leaves, int apart, double* totals, double* draws, int stride) {
  double g[room_for(K)], p[room_for(K)], total[room_for(K)];
  const int num_classes = K > 0 ? K : c.num_classes, num_utilities = c.num_mc > 0 ? num_classes - 1 : num_classes;
  const int per_utility = f.num_trees / num_utilities;
  for (int k = 0; k < num_classes; k++) {
    total[k] = 0;
  }
  for (int s = from; s < to; s++) {
    for (int k = 0; k < num_utilities; k++) {
      g[k] = sum_of_trees(f, codes, s, k * per_utility, (k + 1) * per_utility, leaves, apart, c.column, c.code, s == from);
    }
    if (c.num_mc > 0) {
      correlated_probabilities<K>(g, num_utilities, normals + static_cast<int64_t>(s) * c.num_mc * num_utilities, c.num_mc, p);
    } else {
      independent_probabilities<K>(table, g, num_classes, c.below, c.above, c.step, p);
    }
    for (int k = 0; k < num_classes; k++) {
      total[k] += p[k];
      if (draws != nullptr) {
        draws[(static_cast<int64_t>(k) * f.num_samples + s) * stride] = p[k];
      }
    }
  }
  for (int k = 0; k < num_classes; k++) {
    totals[static_cast<int64_t>(k) * apart] = total[k];
  }
}

struct Tails {  // the probabilities of the ends, and the quantiles of the standard normal distribution there with its density
  double p[2], start[2], density[2];
};
// draws: for num_samples numbers, stride apart. out: the two ends
BART_DEVICE inline void prediction_interval(const Trees<double>& f, const double* table, const Response& r, const double* precisions, double mean_variance,
                                            const Tails& tails, const int32_t* codes, int32_t* leaves, double* draws, int stride, double* out) {
  const int n = f.num_samples;
  double mean = 0, variance = 0;
  for (int g = 0; g < n; g++) {
    const double v = to_response(table, r, tree_sum(f, codes, g, leaves, stride));
    draws[static_cast<int64_t>(g) * stride] = v;
    mean += v;
  }
  mean /= n;
  for (int g = 0; g < n; g++) {
    const double d = draws[static_cast<int64_t>(g) * stride] - mean;
    variance += d * d;
  }
  const double sd = sqrt(variance / n + mean_variance);
  for (int e = 0; e < 2; e++) {
    out[e] = mixture_quantile(table, draws, stride, precisions, n, mean, sd, tails.p[e], tails.start[e], tails.density[e]);
  }
}

BART_DEVICE inline double sd_of(const double* x, int stride, int n, double mean) {
  double sum = 0;
  for (int g = 0; g < n; g++) {
    const double d = x[static_cast<int64_t>(g) * stride] - mean;
    sum += d * d;
  }
  return n < 2 ? 0 : sqrt(sum / (n - 1));
}

constexpr int EFFECT_NUMBERS = 10;  // mean, sd and 4 order statistics of the effect; mean and sd of the response without and with the treatment
// draws_0, draws_1: for num_samples numbers each, stride apart; effects: the same, for the result; sorted: for num_samples numbers, side by side
BART_DEVICE inline void effect_summary(const Trees<double>& f, const double* table, const Response& r, const int32_t* codes_0, const int32_t* codes_1, const int32_t* at,
                                       int32_t* leaves_0, int32_t* leaves_1, double* draws_0, double* draws_1, double* effects, double* sorted, int stride, double* out) {
  const int n = f.num_samples;
  double sum = 0, sum_0 = 0, sum_1 = 0;
  for (int g = 0; g < n; g++) {
    const double v_0 = to_response(table, r, tree_sum(f, codes_0, g, leaves_0, stride)), v_1 = to_response(table, r, tree_sum(f, codes_1, g, leaves_1, stride));
    const int64_t to = static_cast<int64_t>(g) * stride;
    draws_0[to] = v_0;
    draws_1[to] = v_1;
    effects[to] = sorted[g] = v_1 - v_0;
    sum += v_1 - v_0;
    sum_0 += v_0;
    sum_1 += v_1;
  }
  out[0] = sum / n;
  out[1] = sd_of(effects, stride, n, out[0]);
  values_at(sorted, n, at, out + 2);
  out[6] = sum_0 / n;
  out[7] = sd_of(draws_0, stride, n, out[6]);
  out[8] = sum_1 / n;
  out[9] = sd_of(draws_1, stride, n, out[8]);
}

// The weight of a pair of rows: weight + the sum over the runs of trees in which both are in one leaf of the leaf's weight. leaf, leaf_star: num_runs numbers, those of a
// row n and n_star apart; first: of every run, the position of the weights of its leaves
BART_DEVICE inline double pair_weight(double weight, const uint16_t* leaf, int n, const uint16_t* leaf_star, int n_star, int num_runs, const int32_t* first,
                                      const double* leaf_weights) {
  for (int r = 0; r < num_runs; r++) {
    const uint16_t l = leaf[static_cast<int64_t>(r) * n];
    if (l == leaf_star[static_cast<int64_t>(r) * n_star]) {
      weight += leaf_weights[first[r] + l];
    }
  }
  return weight;
}

}  // namespace bart_gpu

#endif
