#include "bart_core.h"
#include "bart_forest.h"

#include "bart_gpu.h"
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
    const int end = tree_start[k + 1];
    ok = end > start && static_cast<std::size_t>(end) <= num_nodes;  // before the difference, which can overflow in a damaged file
    const int size = ok ? end - start : 0;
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
// Ranking the splits takes about as long as it saves for 500 records; from here on it is worth it
const double MANY_RECORDS = 700;
// For this many records or fewer, walking every tree record by record is faster than working on a whole block
const int FEW_RECORDS = 4;
int count_bits(std::uint64_t x) {
  x -= (x >> 1) & 0x5555555555555555U;
  x = (x & 0x3333333333333333U) + ((x >> 2) & 0x3333333333333333U);
  x = (x + (x >> 4)) & 0x0F0F0F0F0F0F0F0FU;
  return static_cast<int>((x * 0x0101010101010101U) >> 56);
}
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
  same_splits_.assign(f_.num_total_trees(), 0);
  for (int k = f_.num_trees; k < f_.num_total_trees(); k++) {
    const int before = k - f_.num_trees;
    same_splits_[k] = std::equal(splits_.begin() + first_split_[k], splits_.begin() + first_split_[k + 1], splits_.begin() + first_split_[before],
                                 splits_.begin() + first_split_[before + 1], [](const RankedSplit& a, const RankedSplit& b) {
                                   return a.column == b.column && a.rank == b.rank && a.at == b.at && a.left == b.left && a.right == b.right;
                                 });
  }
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
    b.labels.resize(static_cast<std::size_t>(f_.num_trees) * BLOCK);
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
        std::uint16_t* label = b.labels.data() + static_cast<std::ptrdiff_t>(k - g * f_.num_trees) * BLOCK;
        if (same_splits_[k] == 0) {
          kernel.label_records(splits_.data() + first_split_[k], first_split_[k + 1] - first_split_[k], b.codes.data(), label);
        }
        kernel.add_fit(BLOCK, b.sums.data(), {label, leaf_values_.data() + first_leaf_[k], first_leaf_[k + 1] - first_leaf_[k]});
      } else {
        const double value = leaf_values_[first_leaf_[k]];
        for (double& sum : b.sums) {
          sum += value;
        }
      }
    }
    if (scale_.classification) {
      kernel.normal_cdfs(b.sums.data(), b.sums.data(), num_rows);
    } else {
      for (int i = 0; i < num_rows; i++) {
        b.sums[i] = scale_.to_response(b.sums[i]);
      }
    }
    for (int i = 0; i < num_rows; i++) {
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

void ForestEvaluator::sum_over_records(const double* x, std::size_t stride, int num_rows, int column, const std::vector<double>& values, Buffers& b,
                                       double* sums) const {
  const Kernels& kernel = kernels();
  const int num_values = static_cast<int>(values.size());
  if (num_rows < BLOCK) {
    b.padded.assign(static_cast<std::size_t>(BLOCK) * f_.p, 0.0);
    for (int j = 0; j < f_.p; j++) {
      std::copy(x + j * stride, x + j * stride + num_rows, b.padded.begin() + static_cast<std::ptrdiff_t>(j) * BLOCK);
    }
    x = b.padded.data();
    stride = BLOCK;
  }
  if (ranked_) {
    encode(x, stride, b.codes);
  }
  const std::uint64_t all = num_rows == BLOCK ? ~std::uint64_t{0} : (std::uint64_t{1} << num_rows) - 1;
  std::fill(sums, sums + static_cast<std::size_t>(f_.num_samples) * num_values, 0.0);
  int split = 0;  // the number of splits before this one, in the trees so far
  for (int k = 0; k < f_.num_total_trees(); k++) {
    double* of_sample = sums + static_cast<std::size_t>(k / f_.num_trees) * num_values;
    const int start = f_.tree_start[k], size = f_.tree_start[k + 1] - start;
    if (static_cast<int>(b.reach.size()) < size) {
      b.reach.resize(size);
    }
    b.reach[0] = {all, 0, num_values};
    for (int i = 0; i < size; i++) {  // a node comes before its daughters
      const Buffers::Reach here = b.reach[i];
      const int j = f_.split_attribute[start + i];
      const double value = f_.value[start + i];
      if (j < 0) {
        const double sum = value * count_bits(here.records);
        for (int v = here.first; v < here.last; v++) {
          of_sample[v] += sum;
        }
        continue;
      }
      const bool missing_right = f_.missing_right[start + i] != 0;
      Buffers::Reach left = here, right = here;
      if (j == column) {
        int middle = here.first;
        while (middle < here.last && (std::isnan(values[middle]) ? !missing_right : values[middle] <= value)) {
          middle++;
        }
        left.last = right.first = middle;
      } else if (here.records != 0 && here.first < here.last) {
        std::uint64_t goes_left = 0;
        if (ranked_) {
          goes_left = kernel.at_most(b.codes.data() + static_cast<std::ptrdiff_t>(splits_[split].column) * BLOCK, splits_[split].rank);
        } else {
          for (int r = 0; r < num_rows; r++) {
            const double v = x[j * stride + r];
            goes_left |= static_cast<std::uint64_t>((std::isnan(v) ? !missing_right : v <= value) ? 1 : 0) << r;
          }
        }
        left.records &= goes_left;
        right.records &= ~goes_left;
      }
      split++;
      b.reach[f_.left_child[start + i]] = left;
      b.reach[f_.left_child[start + i] + 1] = right;
    }
  }
}

bool same_splits(const ForestView& f, int a, int b) {
  const int from = f.tree_start[a], other = f.tree_start[b], size = f.tree_start[a + 1] - from;
  if (size != f.tree_start[b + 1] - other) {
    return false;
  }
  for (int i = 0; i < size; i++) {
    const int j = f.split_attribute[from + i];
    if (j != f.split_attribute[other + i] ||
        (j >= 0 && (f.value[from + i] != f.value[other + i] || f.left_child[from + i] != f.left_child[other + i] ||
                    (f.missing_right[from + i] != 0) != (f.missing_right[other + i] != 0)))) {
      return false;
    }
  }
  return true;
}

ForestArrays forest_of_mean(const ForestView& f) {
  ForestArrays out;
  const double G = f.num_samples;
  double without_splits = 0;
  for (int m = 0; m < f.num_trees; m++) {
    check_for_interrupt();
    for (int k = m; k < f.num_total_trees(); k += f.num_trees) {
      const int from = f.tree_start[k], to = f.tree_start[k + 1];
      if (to - from == 1) {
        without_splits += f.value[from];
        continue;
      }
      if (k == m || !same_splits(f, k, k - f.num_trees)) {
        out.split_attribute.insert(out.split_attribute.end(), f.split_attribute + from, f.split_attribute + to);
        out.value.insert(out.value.end(), f.value + from, f.value + to);
        out.left_child.insert(out.left_child.end(), f.left_child + from, f.left_child + to);
        out.missing_right.insert(out.missing_right.end(), f.missing_right + from, f.missing_right + to);
        out.tree_start.push_back(static_cast<int>(out.value.size()));
        continue;
      }
      double* value = out.value.data() + out.tree_start[out.tree_start.size() - 2];
      for (int i = from; i < to; i++) {
        if (f.split_attribute[i] < 0) {
          value[i - from] += f.value[i];
        }
      }
    }
  }
  for (std::size_t i = 0; i < out.value.size(); i++) {
    if (out.split_attribute[i] < 0) {
      out.value[i] /= G;
    }
  }
  out.split_attribute.push_back(-1);
  out.value.push_back(without_splits / G);
  out.left_child.push_back(-1);
  out.missing_right.push_back(0);
  out.tree_start.push_back(static_cast<int>(out.value.size()));
  return out;
}

ForestView view_of_mean(const ForestArrays& mean, int p) {
  return {1, static_cast<int>(mean.tree_start.size()) - 1, p, mean.tree_start.data(), mean.split_attribute.data(), mean.value.data(), mean.left_child.data(),
          mean.missing_right.data()};
}

void predict(const ForestView& f, const ResponseScale& scale, const double* x, int n, int num_cores, double* draws,
             double* mean) {
  if (n == 0 || f.num_samples == 0) {
    return;
  }
  if (mean != nullptr && !scale.classification) {
    const ForestArrays of_mean = forest_of_mean(f);
    predict(view_of_mean(of_mean, f.p), scale, x, n, num_cores, mean, nullptr);
    mean = nullptr;
    if (draws == nullptr) {
      return;
    }
  }
  if (gpu_predict(f, scale, x, n, num_cores, draws, mean)) {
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
