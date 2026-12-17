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

void walk_tree(const ForestView& f, int k, const double* x, std::size_t stride, int num_rows, double* sums) {
  const int start = f.tree_start[k];
  for (int r = 0; r < num_rows; r++) {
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
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
    const int start = tree_start[k];
    const int size = tree_start[k + 1] - start;
    ok = size >= 1 && static_cast<std::size_t>(tree_start[k + 1]) <= num_nodes;
    int next = 1;  // breadth first: every split's daughters are the next two nodes that are not a daughter yet, after the split itself
    for (int i = 0; ok && i < size; i++) {
      const int attribute = split_attribute[start + i];
      if (attribute >= 0) {
        ok = attribute < p && left_child[start + i] == next && next > i;
        next += 2;
      }
    }
    ok = ok && next == size;
  }
  if (!ok) {
    throw std::invalid_argument("the trees of this model are damaged");
  }
}

double ResponseScale::to_response(double tree_sum) const {
  return classification ? normal_cdf(tree_sum) : (tree_sum + 0.5) * (y_max - y_min) + y_min;
}

namespace {
// Ranking the splits takes about as long as it saves for this many records
const double MANY_RECORDS = 1500;
// For this many records or fewer, walking every tree record by record is faster than working on a whole block
const int FEW_RECORDS = 4;
// Codes and ranks are 16-bit numbers, counted from the smallest; the smallest and largest codes stand for missing values that go left and right
const int MOST_SPLIT_VALUES = 65534;
const int SMALLEST = std::numeric_limits<std::int16_t>::min();
}  // namespace

ForestEvaluator::ForestEvaluator(const ForestView& forest, const ResponseScale& scale, double num_records) : f_(forest), scale_(scale) {
  if (num_records >= MANY_RECORDS) {
    rank_splits();
  }
}

void ForestEvaluator::rank_splits() {
  split_values_.resize(f_.p);
  const int num_nodes = f_.tree_start[f_.num_total_trees()];
  for (int i = 0; i < num_nodes; i++) {
    if (f_.split_attribute[i] >= 0) {
      split_values_[f_.split_attribute[i]].push_back(f_.value[i]);
    }
  }
  for (std::vector<double>& values : split_values_) {
    check_for_interrupt();
    for (double v : values) {
      if (std::isnan(v)) {
        return;  // not of a fitted model
      }
    }
    std::sort(values.begin(), values.end());
    values.erase(std::unique(values.begin(), values.end()), values.end());
    if (values.size() > static_cast<std::size_t>(MOST_SPLIT_VALUES)) {
      return;
    }
  }
  std::vector<std::uint16_t> label;
  for (int k = 0; k < f_.num_total_trees(); k++) {
    const int start = f_.tree_start[k], size = f_.tree_start[k + 1] - start;
    if (size > MOST_SPLIT_VALUES) {
      return;
    }
    first_split_.push_back(static_cast<int>(splits_.size()));
    first_leaf_.push_back(static_cast<int>(leaf_values_.size()));
    label.assign(size, 0);
    int num_leaves = 0, num_splits = 0;
    for (int i = 0; i < size; i++) {
      if (f_.split_attribute[start + i] < 0) {
        label[i] = static_cast<std::uint16_t>(num_leaves++);
        leaf_values_.push_back(f_.value[start + i]);
      }
    }
    for (int i = 0; i < size; i++) {
      if (f_.split_attribute[start + i] >= 0) {
        label[i] = static_cast<std::uint16_t>(num_leaves + num_splits++);
      }
    }
    for (int i = 0; i < size; i++) {
      const int j = f_.split_attribute[start + i];
      if (j >= 0) {
        const std::vector<double>& values = split_values_[j];
        const auto rank = std::lower_bound(values.begin(), values.end(), f_.value[start + i]) - values.begin();
        const int left = f_.left_child[start + i];
        splits_.push_back({2 * j + (f_.missing_right[start + i] != 0 ? 1 : 0), static_cast<std::int16_t>(SMALLEST + static_cast<int>(rank)),
                           label[i], label[left], label[left + 1]});
      }
    }
  }
  first_split_.push_back(static_cast<int>(splits_.size()));
  first_leaf_.push_back(static_cast<int>(leaf_values_.size()));
  leaf_values_.resize(leaf_values_.size() + 4);  // the kernels may read 4 values from the first of a tree on
  ranked_ = true;
}

void ForestEvaluator::encode(const double* x, std::size_t stride, std::vector<std::int16_t>& codes) const {
  codes.resize(static_cast<std::size_t>(2) * f_.p * BLOCK);
  for (int j = 0; j < f_.p; j++) {
    const std::vector<double>& values = split_values_[j];
    if (values.empty()) {
      continue;
    }
    std::int16_t* missing_left = codes.data() + static_cast<std::size_t>(2) * j * BLOCK;
    std::int16_t* missing_right = missing_left + BLOCK;
    for (int i = 0; i < BLOCK; i++) {
      const double v = x[j * stride + i];
      if (std::isnan(v)) {
        missing_left[i] = std::numeric_limits<std::int16_t>::min();
        missing_right[i] = std::numeric_limits<std::int16_t>::max();
      } else {
        const auto below = std::lower_bound(values.begin(), values.end(), v) - values.begin();
        missing_left[i] = missing_right[i] = static_cast<std::int16_t>(SMALLEST + static_cast<int>(below));
      }
    }
  }
}

void ForestEvaluator::evaluate(const double* x, std::size_t stride, int num_rows, Buffers& b, double* draws, std::size_t draws_stride,
                               double* mean) const {
  const Kernels& kernel = kernels();
  const bool few = num_rows <= FEW_RECORDS;
  if (num_rows < BLOCK && !few) {  // the records are copied into a full block; what is computed for its other rows is not used
    b.padded.assign(static_cast<std::size_t>(BLOCK) * f_.p, 0.0);
    for (int j = 0; j < f_.p; j++) {
      std::copy(x + j * stride, x + j * stride + num_rows, b.padded.begin() + static_cast<std::ptrdiff_t>(j) * BLOCK);
    }
    x = b.padded.data();
    stride = BLOCK;
  }
  b.sums.resize(BLOCK);
  b.totals.assign(BLOCK, 0.0);
  const bool ranked = ranked_ && !few;
  if (ranked) {
    encode(x, stride, b.codes);
  } else if (b.masks.empty()) {
    b.masks.assign(static_cast<std::size_t>(LARGE_TREE) * BLOCK, -1);
  }
  for (int g = 0; g < f_.num_samples; g++) {
    std::fill(b.sums.begin(), b.sums.end(), 0.0);
    for (int k = g * f_.num_trees; k < (g + 1) * f_.num_trees; k++) {
      if (few) {
        walk_tree(f_, k, x, stride, num_rows, b.sums.data());
      } else if (f_.tree_start[k + 1] - f_.tree_start[k] >= LARGE_TREE) {
        walk_tree(f_, k, x, stride, BLOCK, b.sums.data());
      } else if (!ranked) {
        add_tree(kernel, f_, k, x, stride, b.masks.data(), b.sums.data());
      } else if (first_split_[k + 1] > first_split_[k]) {
        kernel.add_ranked_tree(splits_.data() + first_split_[k], first_split_[k + 1] - first_split_[k], leaf_values_.data() + first_leaf_[k],
                               first_leaf_[k + 1] - first_leaf_[k], b.codes.data(), b.sums.data());
      } else {
        const double value = leaf_values_[first_leaf_[k]];
        for (double& sum : b.sums) {
          sum += value;
        }
      }
    }
    for (int i = 0; i < num_rows; i++) {
      b.sums[i] = scale_.to_response(b.sums[i]);
      b.totals[i] += b.sums[i];
    }
    if (draws != nullptr) {
      std::copy(b.sums.begin(), b.sums.begin() + num_rows, draws + g * draws_stride);
    }
  }
  if (mean != nullptr) {
    for (int i = 0; i < num_rows; i++) {
      mean[i] = b.totals[i] / f_.num_samples;
    }
  }
}

void predict(const ForestView& f, const ResponseScale& scale, const double* x, int n, int num_cores, double* draws,
             double* mean) {
  if (n == 0 || f.num_samples == 0) {
    return;
  }
  const ForestEvaluator evaluator(f, scale, n);
  const std::size_t stride = static_cast<std::size_t>(n);
  parallel_blocks((n - 1) / BLOCK + 1, num_cores, [&]() {
    return [&, buffers = ForestEvaluator::Buffers()](int b) mutable {
      const int first = b * BLOCK;
      evaluator.evaluate(x + first, stride, std::min(BLOCK, n - first), buffers, draws == nullptr ? nullptr : draws + first, stride,
                         mean == nullptr ? nullptr : mean + first);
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
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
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
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
    counter.count_tree(k);
  }
}

void tree_shapes(const ForestView& f, int* depths, int* num_nodes) {
  const std::size_t G = static_cast<std::size_t>(f.num_samples);
  std::vector<int> depth;
  for (int k = 0; k < f.num_total_trees(); k++) {
    if (k % 1024 == 0) {
      check_for_interrupt();
    }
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
