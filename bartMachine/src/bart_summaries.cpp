#include "bart_core.h"
#include "bart_summaries.h"

#include "bart_math.h"
#include "bart_parallel.h"
#include "bart_rng.h"

#include <algorithm>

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
    return [&, block = std::vector<double>(), row = std::vector<double>(num_draws)](int b) mutable {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      block.resize(static_cast<std::size_t>(count) * num_draws);
      draws(first, count, block.data());
      for (int i = 0; i < count; i++) {
        for (int g = 0; g < num_draws; g++) {
          row[g] = block[static_cast<std::size_t>(g) * count + i];
        }
        intervals[first + i] = quantile_type7(row, lower);
        intervals[static_cast<std::size_t>(n) + first + i] = quantile_type7(row, 1 - lower);
      }
    };
  });
}

void prediction_intervals(const DrawsOfRows& draws, int n, int num_draws, const double* sigsqs, double coverage, int num_samples,
                          std::int32_t seed, int num_threads, double* intervals) {
  const double lower = (1 - coverage) / 2;
  // every block has its own stream; the streams lie past those of the model's chains, which start from the same seed
  Rng next(seed);
  next.long_jump();
  std::vector<Rng> streams;
  for (int b = 0; b < num_blocks(n); b++) {
    streams.push_back(next);
    next.jump();
  }
  parallel_blocks(num_blocks(n), num_threads, [&]() {
    return [&, block = std::vector<double>(), y = std::vector<double>(num_samples)](int b) mutable {
      const int first = b * ROWS_PER_BLOCK, count = std::min(n - first, ROWS_PER_BLOCK);
      block.resize(static_cast<std::size_t>(count) * num_draws);
      draws(first, count, block.data());
      Rng& rng = streams[b];
      for (int i = 0; i < count; i++) {
        for (double& v : y) {
          const int g = static_cast<int>(rng.uniform() * num_draws);
          v = rng.normal(block[static_cast<std::size_t>(g) * count + i], sigsqs[g]);
        }
        intervals[first + i] = quantile_type7(y, lower);
        intervals[static_cast<std::size_t>(n) + first + i] = quantile_type7(y, 1 - lower);
      }
    };
  });
}

std::vector<double> average_prediction(const std::vector<ForestView>& forests, const std::vector<ResponseScale>& scales, const double* x, int n,
                                       int num_threads) {
  std::vector<double> sum(n, 0.0);
  std::vector<ForestEvaluator> evaluators;
  for (std::size_t m = 0; m < forests.size(); m++) {
    evaluators.emplace_back(forests[m], scales[m], n);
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
  // with these, "the response" is the sum of the trees
  ResponseScale sum_of_trees;
  sum_of_trees.y_min = -0.5;
  sum_of_trees.y_max = 0.5;
  const ResponseScale& used = scale.classification ? sum_of_trees : scale;
  struct Block {
    int value, first, count;
  };
  std::vector<Block> blocks;
  for (int v = 0; v < num_values; v++) {
    const int m = static_cast<int>(rows[v].size());
    for (int first = 0; first < m; first += ROWS_PER_BLOCK) {
      blocks.push_back({v, first, std::min(m - first, ROWS_PER_BLOCK)});
    }
  }
  std::vector<std::vector<double>> sums(blocks.size());
  const ForestEvaluator evaluator(forest, used, static_cast<double>(blocks.size()) * ROWS_PER_BLOCK);
  parallel_blocks(static_cast<int>(blocks.size()), num_threads, [&]() {
    return [&, buffers = ForestEvaluator::Buffers(), x_rows = std::vector<double>(), draws = std::vector<double>()](int b) mutable {
      const Block& block = blocks[b];
      const int m = block.count;
      x_rows.resize(static_cast<std::size_t>(m) * forest.p);
      for (int j = 0; j < forest.p; j++) {
        for (int i = 0; i < m; i++) {
          x_rows[static_cast<std::size_t>(j) * m + i] = x[static_cast<std::size_t>(j) * n + rows[block.value][block.first + i]];
        }
      }
      std::fill_n(x_rows.begin() + static_cast<std::ptrdiff_t>(column) * m, m, values[block.value]);
      for (int j : zeroed) {
        std::fill_n(x_rows.begin() + static_cast<std::ptrdiff_t>(j) * m, m, 0.0);
      }
      draws.resize(static_cast<std::size_t>(m) * G);
      evaluator.evaluate(x_rows.data(), m, m, buffers, draws.data(), m, nullptr);
      sums[b].assign(G, 0.0);
      for (int g = 0; g < G; g++) {
        for (int i = 0; i < m; i++) {
          sums[b][g] += draws[static_cast<std::size_t>(g) * m + i];
        }
      }
    };
  });
  std::vector<double> out(static_cast<std::size_t>(num_values) * G, 0.0);
  for (std::size_t b = 0; b < blocks.size(); b++) {
    for (int g = 0; g < G; g++) {
      out[static_cast<std::size_t>(g) * num_values + blocks[b].value] += sums[b][g];
    }
  }
  for (int g = 0; g < G; g++) {
    for (int v = 0; v < num_values; v++) {
      out[static_cast<std::size_t>(g) * num_values + v] /= static_cast<double>(rows[v].size());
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
      if (leaf_y_avg != nullptr) {
        node.y_avg = leaf_y_avg[leaves_before];
        if (!leaf.empty()) {
          node.posterior_variance = 1 / (1 / sigsq_mu + node.num_records / sigsq);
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

std::vector<double> projection_weights(const ForestView& f, const double* x, int n, const double* x_star, int n_star) {
  std::vector<double> weights(static_cast<std::size_t>(n_star) * n, 0.0);
  std::vector<int> leaf(n), leaf_star(n_star), size;
  std::vector<std::vector<int>> rows_star;
  for (int k = 0; k < f.num_total_trees(); k++) {
    check_for_interrupt();
    const int num_nodes = f.tree_start[k + 1] - f.tree_start[k];
    find_leaves(f, k, x, n, leaf.data());
    find_leaves(f, k, x_star, n_star, leaf_star.data());
    size.assign(num_nodes, 0);
    for (int l : leaf) {
      size[l]++;
    }
    rows_star.resize(std::max<std::size_t>(rows_star.size(), num_nodes));
    for (std::vector<int>& rows : rows_star) {
      rows.clear();
    }
    for (int s = 0; s < n_star; s++) {
      rows_star[leaf_star[s]].push_back(s);
    }
    for (int i = 0; i < n; i++) {
      const double w = 1 / (static_cast<double>(size[leaf[i]]) * f.num_trees);
      double* col = weights.data() + static_cast<std::size_t>(i) * n_star;
      for (int s : rows_star[leaf[i]]) {
        col[s] += w;
      }
    }
  }
  for (double& w : weights) {
    w *= 1 / static_cast<double>(f.num_samples);
  }
  return weights;
}

}  // namespace bart
