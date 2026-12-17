#include "bart_core.h"
#include "bart_forest.h"

#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_parallel.h"

#include <algorithm>

namespace bart {

namespace {

// Adds the values of a tree at a block of records to sums. Every split sends its records left or right all at once; the mask
// of a node (BLOCK numbers from masks + node * BLOCK) has all bits set for the records that reach it, so that of the root,
// which the caller sets, for all.
void add_tree(const Kernels& kernel, const ForestView& f, int k, const double* x, std::size_t stride, std::int64_t* masks,
              double* sums) {
  const int start = f.tree_start[k];
  const int size = f.tree_start[k + 1] - start;
  for (int i = 0; i < size; i++) {  // a node comes before its daughters
    const std::int64_t* mask = masks + i * BLOCK;
    const int j = f.split_attribute[start + i];
    const double value = f.value[start + i];
    if (j < 0) {
      kernel.add_block(sums, value, mask);
    } else {
      std::int64_t* left = masks + f.left_child[start + i] * BLOCK;
      kernel.split_block(x + j * stride, value, f.missing_right[start + i] != 0, mask, left, left + BLOCK);
    }
  }
}

// A tree with this many nodes or more is walked record by record instead, as a walk visits few of its nodes
const int LARGE_TREE = 64;

void walk_tree(const ForestView& f, int k, const double* x, std::size_t stride, double* sums) {
  const int start = f.tree_start[k];
  for (int r = 0; r < BLOCK; r++) {
    int i = start;
    while (f.split_attribute[i] >= 0) {
      const double v = x[f.split_attribute[i] * stride + r];
      const bool right = std::isnan(v) ? f.missing_right[i] != 0 : v > f.value[i];
      i = start + f.left_child[i] + (right ? 1 : 0);
    }
    sums[r] += f.value[i];
  }
}

}  // namespace

void ForestView::validate(std::size_t num_nodes, std::size_t length_tree_start) const {
  bool ok = num_samples >= 0 && num_trees >= 1 && p >= 1 &&
            length_tree_start == static_cast<std::size_t>(num_samples) * num_trees + 1 && tree_start[0] == 0 &&
            static_cast<std::size_t>(tree_start[length_tree_start - 1]) == num_nodes;
  for (std::size_t k = 0; ok && k + 1 < length_tree_start; k++) {
    const int start = tree_start[k];
    const int size = tree_start[k + 1] - start;
    ok = size >= 1 && static_cast<std::size_t>(tree_start[k + 1]) <= num_nodes;
    for (int i = 0; ok && i < size; i++) {
      const int attribute = split_attribute[start + i];
      const int left = left_child[start + i];
      // daughters come after their parent, so no walk can loop
      ok = attribute < 0 || (attribute < p && left > i && left < size - 1);
    }
  }
  if (!ok) {
    throw std::invalid_argument("the trees of this model are damaged");
  }
}

double ResponseScale::to_response(double tree_sum) const {
  return classification ? normal_cdf(tree_sum) : (tree_sum + 0.5) * (y_max - y_min) + y_min;
}

void predict(const ForestView& f, const ResponseScale& scale, const double* x, int n, int num_cores, double* draws,
             double* mean) {
  if (n == 0 || f.num_samples == 0) {
    return;
  }
  const std::size_t nrow = static_cast<std::size_t>(n);
  parallel_blocks((n - 1) / BLOCK + 1, num_cores, [&]() {
    std::vector<double> padded, sums(BLOCK), totals(BLOCK);
    std::vector<std::int64_t> masks(static_cast<std::size_t>(LARGE_TREE) * BLOCK, -1);
    const Kernels& kernel = kernels();
    return [&, padded, sums, totals, masks](int b) mutable {
      const int first = b * BLOCK;
      const int rows = std::min(BLOCK, n - first);
      const double* block = x + first;
      std::size_t stride = nrow;
      if (rows < BLOCK) {  // the last records are copied into a full block; what is computed for its other rows is not used
        padded.assign(static_cast<std::size_t>(BLOCK) * f.p, 0.0);
        for (int j = 0; j < f.p; j++) {
          std::copy(block + j * nrow, block + j * nrow + rows, padded.begin() + static_cast<std::ptrdiff_t>(j) * BLOCK);
        }
        block = padded.data();
        stride = BLOCK;
      }
      std::fill(totals.begin(), totals.end(), 0.0);
      for (int g = 0; g < f.num_samples; g++) {
        std::fill(sums.begin(), sums.end(), 0.0);
        for (int k = g * f.num_trees; k < (g + 1) * f.num_trees; k++) {
          if (f.tree_start[k + 1] - f.tree_start[k] < LARGE_TREE) {
            add_tree(kernel, f, k, block, stride, masks.data(), sums.data());
          } else {
            walk_tree(f, k, block, stride, sums.data());
          }
        }
        for (int i = 0; i < rows; i++) {
          sums[i] = scale.to_response(sums[i]);
          totals[i] += sums[i];
        }
        if (draws) {
          std::copy(sums.begin(), sums.begin() + rows, draws + g * nrow + first);
        }
      }
      if (mean) {
        for (int i = 0; i < rows; i++) {
          mean[first + i] = totals[i] / f.num_samples;
        }
      }
    };
  });
}

void find_leaves(const ForestView& f, int k, const double* x, int n, int* leaf) {
  const int start = f.tree_start[k];
  for (int i = 0; i < n; i++) {
    int node = 0;
    while (f.split_attribute[start + node] >= 0) {
      const double v = x[static_cast<std::size_t>(f.split_attribute[start + node]) * n + i];
      const int right = std::isnan(v) ? (f.missing_right[start + node] ? 1 : 0) : !(v <= f.value[start + node]);
      node = f.left_child[start + node] + right;
    }
    leaf[i] = node;
  }
}

void count_splits(const ForestView& f, bool count_trees, int* counts) {
  const std::size_t G = static_cast<std::size_t>(f.num_samples);
  std::fill(counts, counts + G * f.p, 0);
  std::vector<int> last_tree(f.p, -1);
  for (int k = 0; k < f.num_total_trees(); k++) {
    for (int i = f.tree_start[k]; i < f.tree_start[k + 1]; i++) {
      const int j = f.split_attribute[i];
      if (j >= 0 && !(count_trees && last_tree[j] == k)) {
        last_tree[j] = k;
        counts[j * G + k / f.num_trees]++;
      }
    }
  }
}

namespace {

class InteractionCounter {
 public:
  InteractionCounter(const ForestView& f, int* counts) : f_(f), counts_(counts) {}
  void count_tree(int k) {
    start_ = f_.tree_start[k];
    pairs_.clear();
    from(0);
    for (const auto& pair : pairs_) {
      counts_[static_cast<std::size_t>(pair.second) * f_.p + pair.first]++;
    }
  }

 private:
  int attribute(int node) const { return f_.split_attribute[start_ + node]; }
  int left(int node) const { return f_.left_child[start_ + node]; }
  void add(int a, int b) {
    const std::pair<int, int> pair = std::minmax(a, b);
    if (std::find(pairs_.begin(), pairs_.end(), pair) == pairs_.end()) {
      pairs_.push_back(pair);
    }
  }
  void from(int node) {
    if (attribute(node) < 0) {
      return;
    }
    underneath(attribute(node), node);
    from(left(node));
    from(left(node) + 1);
  }
  void underneath(int top, int node) {
    if (attribute(node) < 0) {
      return;
    }
    for (int d = 0; d < 2; d++) {
      if (attribute(left(node) + d) >= 0) {
        add(top, attribute(left(node) + d));
      }
    }
    underneath(top, left(node));
    underneath(top, left(node) + 1);
  }
  const ForestView& f_;
  int* counts_;
  int start_ = 0;
  std::vector<std::pair<int, int>> pairs_;
};

}  // namespace

void count_interactions(const ForestView& f, int* counts) {
  std::fill(counts, counts + static_cast<std::size_t>(f.p) * f.p, 0);
  InteractionCounter counter(f, counts);
  for (int k = 0; k < f.num_total_trees(); k++) {
    counter.count_tree(k);
  }
}

void tree_shapes(const ForestView& f, int* depths, int* num_nodes) {
  const std::size_t G = static_cast<std::size_t>(f.num_samples);
  std::vector<int> depth;
  for (int k = 0; k < f.num_total_trees(); k++) {
    const int start = f.tree_start[k];
    const int size = f.tree_start[k + 1] - start;
    depth.assign(size, 0);
    int deepest = 0;
    for (int i = 0; i < size; i++) {
      deepest = std::max(deepest, depth[i]);
      if (f.split_attribute[start + i] >= 0) {
        depth[f.left_child[start + i]] = depth[f.left_child[start + i] + 1] = depth[i] + 1;
      }
    }
    const std::size_t at = (k % f.num_trees) * G + k / f.num_trees;
    depths[at] = deepest;
    num_nodes[at] = size;
  }
}

}  // namespace bart
