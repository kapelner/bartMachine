#include "bart_core.h"
#include "bart_summaries.h"

#include "bart_elementary.h"
#include "bart_gpu.h"
#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>
#include <numeric>
#include <tuple>

namespace bart {

namespace {

constexpr int ROWS_PER_BLOCK = BLOCK;

int num_blocks(int n) { return (n + ROWS_PER_BLOCK - 1) / ROWS_PER_BLOCK; }

}  // namespace

DrawsOfRows draws_in_matrix(const double* draws, int n, int num_draws) {
  return [=](int first, int count, double* out) {
    for (int g = 0; g < num_draws; g++) {
      const double* col = draws + static_cast<std::size_t>(g) * n + first;
      std::copy(col, col + count, out + static_cast<std::size_t>(g) * count);
    }
  };
}

DrawsOfRows draws_of_forest(const ForestView& forest, const ResponseScale& scale, const double* x, int n) {
  const auto evaluator = std::make_shared<const ForestEvaluator>(forest, scale, n);
  return [evaluator, x, n](int first, int count, double* out) {
    ForestEvaluator::Buffers buffers;
    evaluator->evaluate(x + first, n, count, buffers, out, count, nullptr);
  };
}

void credible_intervals(const DrawsOfRows& draws, int n, int num_draws, double coverage, int num_threads, double* intervals) {
  const double lower = (1 - coverage) / 2;
  parallel_blocks(num_blocks(n), num_threads, [&]() {
    return [&, block = std::vector<double>(), row = std::vector<double>(num_draws), buffer = std::vector<double>()](int b) mutable {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      block.resize(static_cast<std::size_t>(count) * num_draws);
      draws(first, count, block.data());
      for (int i = 0; i < count; i++) {
        for (int g = 0; g < num_draws; g++) {
          row[g] = block[static_cast<std::size_t>(g) * count + i];
        }
        std::tie(intervals[first + i], intervals[static_cast<std::size_t>(n) + first + i]) = central_quantiles(row, lower, buffer);
      }
    };
  });
}

void forest_credible_intervals(const ForestView& forest, const ResponseScale& scale, const double* x, int n, double coverage, int num_threads,
                               double* intervals) {
  if (!gpu_credible_intervals(forest, scale, x, n, coverage, num_threads, intervals)) {
    credible_intervals(draws_of_forest(forest, scale, x, n), n, forest.num_samples, coverage, num_threads, intervals);
  }
}

PosteriorSummary posterior_summary_of(const std::string& name) {
  if (name == "mean") {
    return PosteriorSummary::mean;
  }
  if (name == "median") {
    return PosteriorSummary::median;
  }
  if (name == "mode") {
    return PosteriorSummary::mode;
  }
  throw std::invalid_argument("summarize_posterior_via must be \"mean\", \"median\" or \"mode\"; it is \"" + name + "\"");
}

namespace {

bool any_nan(const std::vector<double>& values) {
  return std::any_of(values.begin(), values.end(), [](double v) { return std::isnan(v); });
}

// The middle of a <= b without an overflow: a + (b - a) / 2, as quantile_type7 has it
double middle(double a, double b) {
  if (a == b) {  // also for two infinite ones
    return a;
  }
  const double between = b - a;
  return between < INF ? a + 0.5 * between : a / 2 + b / 2;
}

// quantile_type7 of n sorted finite numbers
double sorted_quantile(const double* sorted, int n, double p) {
  const double h = (n - 1) * p;
  const int k = std::min(static_cast<int>(std::floor(h)), n - 1);
  return k + 1 < n ? sorted[k] + (h - k) * (sorted[k + 1] - sorted[k]) : sorted[k];
}

double sorted_median(const double* sorted, int n) { return middle(sorted[(n - 1) / 2], sorted[n / 2]); }

// The standard deviation of n numbers, which may be too large to be squared
double standard_deviation(const double* x, int n, double center) {
  double largest = 0;
  for (int i = 0; i < n; i++) {
    largest = std::max(largest, std::fabs(x[i] - center));
  }
  if (!(largest > 0 && largest < INF) || n < 2) {
    return largest < INF ? 0 : INF;
  }
  double sum = 0, squares = 0;
  for (int i = 0; i < n; i++) {
    sum += (x[i] - center) / largest;
  }
  const double mean = sum / n;
  for (int i = 0; i < n; i++) {
    const double d = (x[i] - center) / largest - mean;
    squares += d * d;
  }
  return largest * std::sqrt(squares / (n - 1));
}

// The median by a selection in all draws, which it reorders
double median_by_selection(double* x, int n) {
  if (n == 0 || std::any_of(x, x + n, [](double v) { return std::isnan(v); })) {
    return NaN;
  }
  double* const upper = x + n / 2;
  std::nth_element(x, upper, x + n);
  return n % 2 == 1 ? *upper : middle(*std::max_element(x, upper), *upper);
}

constexpr int LARGEST_SAMPLE = 128;
constexpr int ROWS_TOGETHER = 8;  // whose draws are gathered at once: the 8 numbers of a cache line

constexpr int MODE_POINTS = 512;
constexpr double MODE_REACH = 10;  // in bandwidths: how far the kernel reaches. What is left out is below exp(-50) of its peak

}  // namespace

// A sample of the draws says between which two values their median almost certainly is (Floyd and Rivest 1975 select by samples too, but in place). One pass without branches
// keeps the few draws between them, and a selection in these finds the median. If it is not there after all, or there are few draws, the selection is in all of them.
double median_of_draws(std::vector<double>& draws, std::vector<double>& kept) {
  const int n = static_cast<int>(draws.size());
  const int sample_size = n < 4000 ? 64 : LARGEST_SAMPLE, reach = n < 4000 ? 11 : 16;  // the order statistics of the sample that many from its middle: about 2.8 sds
  if (n < 4 * sample_size) {
    return median_by_selection(draws.data(), n);
  }
  double sample[LARGEST_SAMPLE];
  for (int i = 0; i < sample_size; i++) {
    sample[i] = draws[static_cast<std::size_t>(i) * n / sample_size + n / (2 * sample_size)];
    if (std::isnan(sample[i])) {
      return NaN;
    }
  }
  std::sort(sample, sample + sample_size);
  kept.resize(n);
  int below = 0;
  const int num_kept = kernels().keep_between(draws.data(), n, sample[sample_size / 2 - reach], sample[sample_size / 2 + reach], kept.data(), &below);
  if (num_kept < 0) {
    return NaN;
  }
  const int lower = (n - 1) / 2 - below, upper = n / 2 - below;  // the ranks of the two in the middle among those kept
  if (lower < 0 || upper >= num_kept) {
    return median_by_selection(draws.data(), n);
  }
  double* const x = kept.data();
  std::nth_element(x, x + upper, x + num_kept);
  const double median = lower == upper ? x[upper] : middle(*std::max_element(x, x + upper), x[upper]);
  return median != 0 ? median : median_by_selection(draws.data(), n);  // of zeros of both signs it is the selection that says which one comes out
}

double mode_of_draws(std::vector<double>& draws) {
  if (draws.empty() || any_nan(draws)) {
    return NaN;
  }
  std::sort(draws.begin(), draws.end());  // so the sums below do not depend on the order of the draws either
  const double median = sorted_median(draws.data(), static_cast<int>(draws.size()));
  if (!std::isfinite(median)) {
    return median;
  }
  const auto first = std::upper_bound(draws.begin(), draws.end(), -INF), last = std::lower_bound(draws.begin(), draws.end(), INF);
  const double* x = draws.data() + (first - draws.begin());
  const int n = static_cast<int>(last - first);
  const double sd = standard_deviation(x, n, median), iqr = (sorted_quantile(x, n, 0.75) - sorted_quantile(x, n, 0.25)) / 1.34;
  const double spread = sd > 0 && iqr > 0 ? std::min(sd, iqr) : std::max(sd, iqr);
  const double bandwidth = 0.9 * spread * portable_exp(-0.2 * portable_log(n));
  if (!(bandwidth > 0 && bandwidth < INF)) {
    return median;
  }
  const double from = sorted_quantile(x, n, 0.01), to = sorted_quantile(x, n, 0.99), step = (to - from) / (MODE_POINTS - 1);
  const bool even = step <= bandwidth / 2;
  std::vector<double> kernel(n);
  double best = median, highest = -1;
  int low = 0, high = 0;  // the draws within reach of a point: they only move up with it
  for (int k = 0; k < MODE_POINTS; k++) {
    const double at = even ? from + k * step : x[static_cast<int>((n - 1) * (0.01 + 0.98 * k / (MODE_POINTS - 1)) + 0.5)];
    while (low < n && (at - x[low]) / bandwidth > MODE_REACH) {
      low++;
    }
    high = std::max(high, low);
    while (high < n && (x[high] - at) / bandwidth <= MODE_REACH) {
      high++;
    }
    for (int i = low; i < high; i++) {
      const double z = (x[i] - at) / bandwidth;
      kernel[i - low] = -0.5 * z * z;
    }
    kernels().exps(kernel.data(), kernel.data(), high - low);
    const double density = kernels().sum(kernel.data(), high - low);
    if (density > highest) {
      highest = density;
      best = at;
    }
  }
  return best;
}

void summarize_draws(const DrawsOfRows& draws, int n, int num_draws, PosteriorSummary summary, int num_threads, double* out) {
  if (summary == PosteriorSummary::mean) {
    throw std::invalid_argument("summarize_draws() is for the median and the mode");
  }
  const bool mode = summary == PosteriorSummary::mode;
  const int at_once = mode ? 8 : ROWS_PER_BLOCK;  // a mode takes up to a few milliseconds, and an interrupt waits for the end of a block
  parallel_blocks((n + at_once - 1) / at_once, num_threads, [&]() {
    return [&, block = std::vector<double>(), kept = std::vector<double>(), rows = std::vector<std::vector<double>>(ROWS_TOGETHER, std::vector<double>(num_draws))](int b) mutable {
      const int first = b * at_once, count = std::min(n - first, at_once);
      block.resize(static_cast<std::size_t>(count) * num_draws);
      draws(first, count, block.data());
      for (int i = 0; i < count; i += ROWS_TOGETHER) {
        const int together = std::min(count - i, ROWS_TOGETHER);
        for (int g = 0; g < num_draws; g++) {
          const double* draw = block.data() + static_cast<std::size_t>(g) * count + i;
          for (int k = 0; k < together; k++) {
            rows[k][g] = draw[k];
          }
        }
        for (int k = 0; k < together; k++) {
          out[first + i + k] = mode ? mode_of_draws(rows[k]) : median_of_draws(rows[k], kept);
        }
      }
    };
  });
}

int count_unreliable_means(const double* draws, int n, int num_draws, int num_threads) {
  std::vector<int> counts(num_blocks(n), 0);
  parallel_blocks(num_blocks(n), num_threads, [&]() {
    return [&](int b) {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      double largest[ROWS_PER_BLOCK] = {}, sum[ROWS_PER_BLOCK] = {}, squares[ROWS_PER_BLOCK] = {};
      for (int g = 0; g < num_draws; g++) {
        const double* d = draws + static_cast<std::size_t>(g) * n + first;
        for (int i = 0; i < count; i++) {
          largest[i] = d[i] > largest[i] ? d[i] : largest[i];
        }
      }
      double scale[ROWS_PER_BLOCK];
      for (int i = 0; i < count; i++) {
        scale[i] = largest[i] > 0 && largest[i] < INF ? largest[i] : 1;
      }
      for (int g = 0; g < num_draws; g++) {
        const double* d = draws + static_cast<std::size_t>(g) * n + first;
        for (int i = 0; i < count; i++) {
          const double u = d[i] / scale[i];
          sum[i] += u;
          squares[i] += u * u;
        }
      }
      for (int i = 0; i < count; i++) {
        counts[b] += largest[i] == INF || sum[i] * sum[i] < LEAST_EFFECTIVE_SHARE * num_draws * squares[i] ? 1 : 0;
      }
    };
  });
  return std::accumulate(counts.begin(), counts.end(), 0);
}

std::string unreliable_means_warning(int num_unreliable, int num_rows) {
  if (num_unreliable <= 0) {
    return "";
  }
  return "The predictions of " + std::to_string(num_unreliable) + " of the " + std::to_string(num_rows) +
         " rows are posterior means that a few extreme draws rule, so they can be far too large. summarize_posterior_via = \"median\" gives the posterior medians, which such draws "
         "do not move.";
}

double mixture_quantile(const double* means, const double* precisions, int n, double p, double* z, double* cdfs) {
  if (!(p > 0 && p < 1)) {
    return p <= 0 ? -INF : INF;
  }
  // how far the distribution function is above p
  const auto above = [&](double y) {
    for (int g = 0; g < n; g++) {
      z[g] = (y - means[g]) * precisions[g];
    }
    kernels().normal_cdfs(z, cdfs, n);
    return kernels().sum(cdfs, n) / n - p;
  };
  // the start: the quantile of a normal distribution with the mean and the variance of the mixture
  const double mean = kernels().sum(means, n) / n;
  double variance = 0;
  for (int g = 0; g < n; g++) {
    variance += (1 / (precisions[g] * precisions[g]) + (means[g] - mean) * (means[g] - mean)) / n;
  }
  const double sd = std::sqrt(variance), start = normal_quantile(p);
  if (!(sd > 0)) {
    return mean;
  }
  // then secant steps. They take at most 2 sd at once until the quantile is bracketed, and every fourth one halves the bracket instead, so this ends for
  // any mixture. (For the posterior of a model about 4 steps are enough.)
  double y = mean + sd * start, error = above(y);
  double low = -INF, high = INF, slope = ONE_OVER_SQRT_2PI * portable_exp(-0.5 * start * start) / sd;
  for (int step = 1; step < 300 && error != 0; step++) {
    (error < 0 ? low : high) = y;
    const bool bracketed = low > -INF && high < INF;
    double next = slope > 0 ? y - error / slope : INF;
    bool secant = true;
    if (bracketed && (step % 4 == 0 || !(next > low && next < high))) {
      next = low + (high - low) / 2;
      secant = false;
    } else if (!bracketed && !(std::fabs(next - y) < 2 * sd)) {
      next = error < 0 ? y + 2 * sd : y - 2 * sd;
    }
    const double moved = next - y;
    // a secant step leaves far less than its own length
    if (std::fabs(moved) < (secant ? 1e-7 : 1e-12) * sd || next == low || next == high) {
      return next;
    }
    const double next_error = above(next);
    slope = (next_error - error) / moved;
    y = next;
    error = next_error;
  }
  return y;
}

namespace {

void exact_prediction_intervals(const DrawsOfRows& draws, int n, int num_draws, const double* sigsqs, double coverage, int num_threads, double* intervals) {
  const double lower = (1 - coverage) / 2;
  std::vector<double> precisions(num_draws);  // 1 / sd
  for (int g = 0; g < num_draws; g++) {
    precisions[g] = 1 / std::max(std::sqrt(sigsqs[g]), 1e-150);
  }
  parallel_blocks(num_blocks(n), num_threads, [&]() {
    return [&, block = std::vector<double>(), row = std::vector<double>(num_draws), z = std::vector<double>(num_draws),
            cdfs = std::vector<double>(num_draws)](int b) mutable {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      block.resize(static_cast<std::size_t>(count) * num_draws);
      draws(first, count, block.data());
      for (int i = 0; i < count; i++) {
        for (int g = 0; g < num_draws; g++) {
          row[g] = block[static_cast<std::size_t>(g) * count + i];
        }
        intervals[first + i] = mixture_quantile(row.data(), precisions.data(), num_draws, lower, z.data(), cdfs.data());
        intervals[static_cast<std::size_t>(n) + first + i] = mixture_quantile(row.data(), precisions.data(), num_draws, 1 - lower, z.data(), cdfs.data());
      }
    };
  });
}

}  // namespace

void prediction_intervals(const DrawsOfRows& draws, int n, int num_draws, const double* sigsqs, double coverage, int num_samples,
                          std::int32_t seed, int num_threads, double* intervals) {
  if (num_samples == 0) {
    exact_prediction_intervals(draws, n, num_draws, sigsqs, coverage, num_threads, intervals);
    return;
  }
  const double lower = (1 - coverage) / 2;
  std::vector<double> sds(num_draws);
  for (int g = 0; g < num_draws; g++) {
    sds[g] = std::sqrt(sigsqs[g]);
  }
  // every block has its own stream; the streams lie past those of the model's chains, which start from the same seed
  Rng next(seed);
  next.long_jump();
  std::vector<Rng> streams;
  for (int b = 0; b < num_blocks(n); b++) {
    streams.push_back(next);
    next.jump();
  }
  parallel_blocks(num_blocks(n), num_threads, [&]() {
    return [&, block = std::vector<double>(), y = std::vector<double>(num_samples), buffer = std::vector<double>()](int b) mutable {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      block.resize(static_cast<std::size_t>(count) * num_draws);
      draws(first, count, block.data());
      Rng& rng = streams[b];
      for (int i = 0; i < count; i++) {
        for (double& v : y) {
          const int g = static_cast<int>(rng.uniform() * num_draws);
          v = block[static_cast<std::size_t>(g) * count + i] + sds[g] * rng.gaussian();
        }
        std::tie(intervals[first + i], intervals[static_cast<std::size_t>(n) + first + i]) = central_quantiles(y, lower, buffer);
      }
    };
  });
}

void forest_prediction_intervals(const ForestView& forest, const ResponseScale& scale, const double* x, int n, const double* sigsqs, double coverage, int num_samples,
                                 std::int32_t seed, int num_threads, double* intervals) {
  if (num_samples != 0 || !gpu_prediction_intervals(forest, scale, x, n, sigsqs, coverage, num_threads, intervals)) {
    prediction_intervals(draws_of_forest(forest, scale, x, n), n, forest.num_samples, sigsqs, coverage, num_samples, seed, num_threads, intervals);
  }
}

std::vector<double> average_prediction(const std::vector<ForestView>& forests, const std::vector<ResponseScale>& scales, const double* x, int n,
                                       int num_threads) {
  std::vector<double> sum(n, 0.0);
  std::vector<ForestArrays> means(forests.size());  // see forest_of_mean
  std::vector<ForestEvaluator> evaluators;
  for (std::size_t m = 0; m < forests.size(); m++) {
    if (!scales[m].classification) {
      means[m] = forest_of_mean(forests[m]);
    }
    evaluators.emplace_back(scales[m].classification ? forests[m] : view_of_mean(means[m], forests[m].p), scales[m], n);
  }
  // a block is some rows for all models, so that the order of the sums does not depend on the threads
  parallel_blocks(num_blocks(n), num_threads, [&]() {
    return [&, buffers = ForestEvaluator::Buffers(), mean = std::vector<double>(ROWS_PER_BLOCK)](int b) mutable {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      for (const ForestEvaluator& evaluator : evaluators) {
        evaluator.evaluate(x + first, n, count, buffers, nullptr, 0, mean.data());
        for (int i = 0; i < count; i++) {
          sum[first + i] += mean[i];
        }
      }
    };
  });
  for (double& v : sum) {
    v /= static_cast<double>(forests.size());
  }
  return sum;
}

std::vector<double> partial_dependence(const ForestView& forest, const ResponseScale& scale, const double* x, int n, int column,
                                       const std::vector<int>& zeroed, const std::vector<double>& values,
                                       const std::vector<std::vector<int>>& rows, int num_threads) {
  const int num_values = static_cast<int>(values.size()), G = forest.num_samples;
  // Values with the same rows are done together, those that are missing apart from the others
  struct Group {
    const std::vector<int>* rows;
    std::vector<int> members;  // numbers of values, ascending by value
    std::vector<double> values;
  };
  std::vector<int> order(num_values);
  std::iota(order.begin(), order.end(), 0);
  std::stable_sort(order.begin(), order.end(), [&](int a, int b) { return values[a] < values[b] || (!std::isnan(values[a]) && std::isnan(values[b])); });
  std::vector<Group> groups;
  for (int v : order) {
    const auto same = std::find_if(groups.begin(), groups.end(),
                                   [&](const Group& g) { return std::isnan(g.values[0]) == std::isnan(values[v]) && *g.rows == rows[v]; });
    Group& group = same == groups.end() ? groups.emplace_back(Group{&rows[v], {}, {}}) : *same;
    group.members.push_back(v);
    group.values.push_back(values[v]);
  }
  struct Block {
    int group, first, count;
  };
  std::vector<Block> blocks;
  for (std::size_t g = 0; g < groups.size(); g++) {
    const int m = static_cast<int>(groups[g].rows->size());
    for (int first = 0; first < m; first += ROWS_PER_BLOCK) {
      blocks.push_back({static_cast<int>(g), first, std::min(m - first, ROWS_PER_BLOCK)});
    }
  }
  std::vector<std::vector<double>> sums(blocks.size());
  const ForestEvaluator evaluator(forest, scale, static_cast<double>(blocks.size()) * ROWS_PER_BLOCK);
  parallel_blocks(static_cast<int>(blocks.size()), num_threads, [&]() {
    return [&, buffers = ForestEvaluator::Buffers(), x_rows = std::vector<double>()](int b) mutable {
      const Block& block = blocks[b];
      const Group& group = groups[block.group];
      const int m = block.count;
      x_rows.resize(static_cast<std::size_t>(m) * forest.p);
      for (int j = 0; j < forest.p; j++) {
        for (int i = 0; i < m; i++) {
          x_rows[static_cast<std::size_t>(j) * m + i] = x[static_cast<std::size_t>(j) * n + (*group.rows)[block.first + i]];
        }
      }
      for (int j : zeroed) {
        std::fill_n(x_rows.begin() + static_cast<std::ptrdiff_t>(j) * m, m, 0.0);
      }
      sums[b].resize(group.values.size() * G);
      evaluator.sum_over_records(x_rows.data(), m, m, column, group.values, buffers, sums[b].data());
    };
  });
  std::vector<double> out(static_cast<std::size_t>(num_values) * G, 0.0);
  for (std::size_t b = 0; b < blocks.size(); b++) {
    const std::vector<int>& members = groups[blocks[b].group].members;
    for (int g = 0; g < G; g++) {
      for (std::size_t v = 0; v < members.size(); v++) {
        out[static_cast<std::size_t>(g) * num_values + members[v]] += sums[b][g * members.size() + v];
      }
    }
  }
  for (int g = 0; g < G; g++) {
    for (int v = 0; v < num_values; v++) {
      double& average = out[static_cast<std::size_t>(g) * num_values + v];
      average /= static_cast<double>(rows[v].size());
      if (!scale.classification) {  // else the average is that of the sum of the trees
        average = scale.to_response(average);
      }
    }
  }
  return out;
}

InteractionSummary summarize_interactions(const int* counts, int p, int num_models) {
  const std::size_t size = static_cast<std::size_t>(p) * p;
  InteractionSummary out{std::vector<double>(size, NaN), std::vector<double>(size, NaN)};
  std::vector<double> of_model(num_models);
  for (int j = 0; j < p; j++) {
    check_for_interrupt();
    for (int i = 0; i <= j; i++) {
      const std::size_t ij = static_cast<std::size_t>(j) * p + i, ji = static_cast<std::size_t>(i) * p + j;
      double sum = 0;
      for (int r = 0; r < num_models; r++) {
        of_model[r] = counts[size * r + ij] + (i == j ? 0.0 : counts[size * r + ji]);
        sum += of_model[r];
      }
      out.mean[ij] = sum / num_models;
      out.sd[ij] = num_models > 1 ? std::sqrt(sample_variance(of_model.data(), num_models)) : NaN;
    }
  }
  return out;
}

std::vector<NodeDescription> describe_tree(const ForestView& f, int k, const std::vector<int>& leaf, const double* leaf_y_avg,
                                           double sigsq, double sigsq_mu) {
  const int start = f.tree_start[k], num_nodes = f.tree_start[k + 1] - start;
  std::vector<NodeDescription> nodes(num_nodes);
  if (!leaf.empty()) {
    for (NodeDescription& node : nodes) {
      node.num_records = 0;
    }
    for (int l : leaf) {
      nodes[l].num_records++;
    }
  }
  int leaves_before = 0;
  for (int i = 0; i < num_nodes; i++) {
    NodeDescription& node = nodes[i];
    node.split_attribute = f.split_attribute[start + i];
    node.is_leaf = node.split_attribute < 0;
    node.value = f.value[start + i];
    node.missing_right = f.missing_right[start + i] == 1;
    if (node.is_leaf) {
      if (!leaf.empty()) {
        node.posterior_variance = 1 / (1 / sigsq_mu + node.num_records / sigsq);
      }
      if (leaf_y_avg != nullptr) {
        node.y_avg = leaf_y_avg[leaves_before];
        if (!leaf.empty()) {
          node.posterior_mean = node.num_records / sigsq * node.y_avg * node.posterior_variance;
        }
      }
      leaves_before++;
    } else {
      node.left = f.left_child[start + i];
      for (int side = 0; side < 2; side++) {
        nodes[node.left + side].depth = node.depth + 1;
        nodes[node.left + side].location = node.location + (side == 0 ? "L" : "R");
      }
    }
  }
  nodes[0].location = "P";
  for (int i = num_nodes - 1; i >= 0; i--) {
    if (!nodes[i].is_leaf && !leaf.empty()) {
      nodes[i].num_records = nodes[nodes[i].left].num_records + nodes[nodes[i].left + 1].num_records;
    }
  }
  return nodes;
}

std::vector<std::vector<NodeDescription>> describe_sample(const ForestView& f, int g, const double* x, int n, const double* leaf_y_avg,
                                                          double sigsq, double sigsq_mu) {
  if (g < 0 || g >= f.num_samples) {
    throw std::invalid_argument("there is no such sample");
  }
  const int first_tree = g * f.num_trees;
  std::size_t leaves_before = 0;  // in the trees before, for leaf_y_avg
  if (leaf_y_avg != nullptr) {
    for (int at = 0; at < f.tree_start[first_tree]; at++) {
      leaves_before += f.split_attribute[at] < 0;
    }
  }
  std::vector<std::vector<NodeDescription>> trees(f.num_trees);
  std::vector<int> leaf(x == nullptr ? 0 : n);
  for (int m = 0; m < f.num_trees; m++) {
    check_for_interrupt();
    const int k = first_tree + m;
    if (x != nullptr) {
      find_leaves(f, k, x, n, leaf.data());
    }
    trees[m] = describe_tree(f, k, leaf, leaf_y_avg == nullptr ? nullptr : leaf_y_avg + leaves_before, sigsq, sigsq_mu);
    for (const NodeDescription& node : trees[m]) {
      leaves_before += node.is_leaf;
    }
  }
  return trees;
}

double leaf_prior_variance(bool classification, double k, int num_trees) {
  // the response is scaled to -1/2, ..., 1/2 for regression (the sampler's RESPONSE_HALF_RANGE)
  const double leaf_sd = (classification ? 3 : 0.5) / (k * std::sqrt(static_cast<double>(num_trees)));
  return leaf_sd * leaf_sd;
}

double sigsq_before_kept_sample(bool classification, const double* record, int num_samples, int num_chains, int num_burn_in, int thin, int g,
                                double y_range) {
  if (classification) {
    return 1;
  }
  if (record == nullptr || num_chains < 1 || g < 0 || g >= num_samples) {
    return NaN;
  }
  const int per_chain = (num_samples - 1) / num_chains + 1;
  // the iteration of the kept sample, counting the start as 0, and the row of the record (row t after iteration t) of the one before
  const int iteration = num_burn_in + (g % per_chain + 1) * thin - 1;
  if (iteration == 0) {
    return NaN;  // the starting trees, whose leaf values were not drawn from a posterior
  }
  const std::size_t rows = static_cast<std::size_t>(num_burn_in) + static_cast<std::size_t>(thin) * per_chain + 1;
  return record[static_cast<std::size_t>(iteration - 1) + rows * static_cast<std::size_t>(g / per_chain)] / (y_range * y_range);
}

namespace {

template <class T>
void same_leaf_of(const ForestView& f, const double* x, int n, const double* x_star, int n_star, T* out) {
  const std::size_t N = static_cast<std::size_t>(n), N_star = static_cast<std::size_t>(n_star), G = static_cast<std::size_t>(f.num_samples),
                    M = static_cast<std::size_t>(f.num_trees);
  std::vector<int> leaf(N), leaf_star(N_star);
  for (std::size_t g = 0; g < G; g++) {
    for (std::size_t m = 0; m < M; m++) {
      check_for_interrupt();
      const int k = static_cast<int>(g * M + m);
      find_leaves(f, k, x, n, leaf.data());
      find_leaves(f, k, x_star, n_star, leaf_star.data());
      for (std::size_t i = 0; i < N; i++) {
        T* at = out + N_star * (g + G * (m + M * i));
        for (std::size_t s = 0; s < N_star; s++) {
          at[s] = leaf[i] == leaf_star[s];
        }
      }
    }
  }
}

}  // namespace

void same_leaf_indicators(const ForestView& f, const double* x, int n, const double* x_star, int n_star, int* out) {
  same_leaf_of(f, x, n, x_star, n_star, out);
}

void same_leaf_indicators(const ForestView& f, const double* x, int n, const double* x_star, int n_star, unsigned char* out) {
  same_leaf_of(f, x, n, x_star, n_star, out);
}

std::vector<double> projection_weights(const ForestView& f, const double* x, int n, const double* x_star, int n_star, int num_threads) {
  // A tree that did not change from one sample to the next has the same weights, so it is done once for all these samples. Trees without a split
  // give all pairs the same weight, which is added at the end.
  struct Run {
    int tree, count;
  };
  std::vector<Run> runs;
  double without_split = 0;
  for (int m = 0; m < f.num_trees; m++) {
    check_for_interrupt();
    for (int g = 0; g < f.num_samples; g++) {
      const int k = g * f.num_trees + m;
      if (f.tree_start[k + 1] - f.tree_start[k] == 1) {
        without_split++;
      } else if (g > 0 && same_splits(f, k, k - f.num_trees)) {
        runs.back().count++;
      } else {
        runs.push_back({k, 1});
      }
    }
  }
  struct Leaves {
    std::vector<int> leaf, leaf_star, size;
    std::vector<int> rows_star, first;  // the new rows in leaf l: rows_star[first[l]], ..., rows_star[first[l + 1] - 1]
    std::vector<double> table;          // or, for each leaf, what its training records add to every new row: a weight or 0 (leaf is then the
                                        // number of the leaf among the leaves)
  };
  const double all = static_cast<double>(f.num_samples) * f.num_trees;
  const auto finish = [&](std::vector<double>& sums) {
    for (double& w : sums) {
      w = (w + without_split / n) / all;
    }
  };
  if (gpu_may_help(n)) {
    std::vector<int> trees;
    std::vector<double> counts, of_gpu(static_cast<std::size_t>(n_star) * n);
    for (const Run& run : runs) {
      trees.push_back(run.tree);
      counts.push_back(run.count);
    }
    if (gpu_leaf_weights(f, x, n, x_star, n_star, trees, counts, num_threads, of_gpu.data())) {
      finish(of_gpu);
      return of_gpu;
    }
  }
  const int MOST_NODES = 9;  // of the trees of a batch on average, for the tables: 5 leaves. In larger trees most of a table is 0
  const int num_runs = static_cast<int>(runs.size());
  constexpr int batch = 64;
  std::vector<double> weights(static_cast<std::size_t>(n_star) * n, 0.0);
  std::vector<Leaves> of_run(batch);
  for (int start = 0; start < num_runs; start += batch) {
    const int num = std::min(batch, num_runs - start);
    std::int64_t nodes_of_batch = 0;
    for (int r = start; r < start + num; r++) {
      nodes_of_batch += f.tree_start[runs[r].tree + 1] - f.tree_start[runs[r].tree];
    }
    // about 100 MB at the most
    const bool with_tables = nodes_of_batch <= static_cast<std::int64_t>(MOST_NODES) * num && nodes_of_batch * n_star <= 25000000;
    const int columns = std::max(1, std::min(n, (with_tables ? 32768 : 4096) / std::max(1, n_star) + 1));
    parallel_blocks(num, num_threads, [&] {
      return [&](int b) {
        Leaves& l = of_run[b];
        const int k = runs[start + b].tree, num_nodes = f.tree_start[k + 1] - f.tree_start[k];
        l.leaf.resize(n);
        l.leaf_star.resize(n_star);
        l.rows_star.resize(n_star);
        find_leaves(f, k, x, n, l.leaf.data());
        find_leaves(f, k, x_star, n_star, l.leaf_star.data());
        l.size.assign(num_nodes, 0);
        for (int leaf : l.leaf) {
          l.size[leaf]++;
        }
        if (with_tables) {
          std::vector<double> weight(num_nodes, 0.0);
          std::vector<int> number(num_nodes, 0);
          int num_leaves = 0;
          for (int node = 0; node < num_nodes; node++) {
            if (f.split_attribute[f.tree_start[k] + node] < 0) {
              number[node] = num_leaves++;
              weight[node] = l.size[node] > 0 ? static_cast<double>(runs[start + b].count) / l.size[node] : 0;
            }
          }
          l.table.assign(static_cast<std::size_t>(num_leaves) * n_star, 0.0);
          for (int s = 0; s < n_star; s++) {
            l.table[static_cast<std::size_t>(number[l.leaf_star[s]]) * n_star + s] = weight[l.leaf_star[s]];
          }
          for (int& leaf : l.leaf) {
            leaf = number[leaf];
          }
          return;
        }
        l.first.assign(static_cast<std::size_t>(num_nodes) + 2, 0);
        for (int leaf : l.leaf_star) {
          l.first[leaf + 2]++;
        }
        std::partial_sum(l.first.begin(), l.first.end(), l.first.begin());
        for (int s = 0; s < n_star; s++) {
          l.rows_star[l.first[l.leaf_star[s] + 1]++] = s;
        }
      };
    });
    // a column of the weights is written by one thread, in the order of the trees
    parallel_blocks((n - 1) / columns + 1, num_threads, [&] {
      return [&](int b) {
        if (with_tables) {
          const int AT_ONCE = 64;  // new rows, so that their parts of the tables stay in the cache
          const double* parts[batch];
          for (int from = 0; from < n_star; from += AT_ONCE) {
            for (int i = b * columns; i < std::min(n, (b + 1) * columns); i++) {
              for (int r = 0; r < num; r++) {
                parts[r] = of_run[r].table.data() + static_cast<std::size_t>(of_run[r].leaf[i]) * n_star + from;
              }
              kernels().add_vectors(weights.data() + static_cast<std::size_t>(i) * n_star + from, parts, num, std::min(AT_ONCE, n_star - from));
            }
          }
          return;
        }
        for (int r = 0; r < num; r++) {
          const Leaves& l = of_run[r];
          const double count = runs[start + r].count;
          for (int i = b * columns; i < std::min(n, (b + 1) * columns); i++) {
            const int leaf = l.leaf[i];
            const double w = count / l.size[leaf];
            double* col = weights.data() + static_cast<std::size_t>(i) * n_star;
            for (int s = l.first[leaf]; s < l.first[leaf + 1]; s++) {
              col[l.rows_star[s]] += w;
            }
          }
        }
      };
    });
  }
  finish(weights);
  return weights;
}

std::vector<double> reduce_matrix(const double* x, int n, int m, bool of_rows, bool mean, bool skip_nan) {
  if (n < 0 || m < 0) {
    throw std::invalid_argument("a matrix cannot have a negative size");
  }
  const int num_out = of_rows ? n : m, length = of_rows ? m : n;
  std::vector<double> out(num_out, 0.0);
  for (int a = 0; a < num_out; a++) {
    if (a % 1024 == 0) {
      check_for_interrupt();
    }
    double s = 0;
    std::int64_t c = 0;
    for (int b = 0; b < length; b++) {
      const double v = of_rows ? x[a + static_cast<std::size_t>(n) * b] : x[b + static_cast<std::size_t>(n) * a];
      if (skip_nan && std::isnan(v)) {
        continue;
      }
      s += v;
      c++;
    }
    out[a] = mean ? (c > 0 ? s / static_cast<double>(c) : NaN) : s;
  }
  return out;
}

}  // namespace bart
