// The kernels in portable CUDA, included by kernels_double.cpp and kernels_float.cpp with BART_REAL and BART_HAS_DOUBLE defined. One thread does one row.
#include <pcuda.hpp>

#include <algorithm>
#include <cmath>
#include <memory>
#include <stdexcept>
#include <vector>

#define BART_DEVICE __host__ __device__
#include "device.h"
#include "rows.h"
#include "trees.h"

namespace bart_gpu {

namespace {
using Real = BART_REAL;
constexpr int GROUP = 64;
constexpr int SAMPLES_EACH = 25;
}  // namespace

// Kernels have plain C names, such as bart_gpu_sums_double. On Windows, AdaptiveCpp 26.10 cannot launch one with a C++ name: it registers the kernel without
// the ? and @ of such names, but looks for it with them (generateKernelName() in its FreeKernelCall.cpp), and then reads through a null pointer.
#define BART_PASTE(a, b) a##_##b
#define BART_NAMED(a, b) BART_PASTE(a, b)
#define BART_KERNEL(name) BART_NAMED(bart_gpu_##name, BART_REAL)
#define BART_DEFINE_KERNEL(name) extern "C" __global__ void BART_KERNEL(name)

BART_DEFINE_KERNEL(sums)(Trees<Real> f, const int32_t* codes, int num_rows, int32_t* leaves, Real* sums) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i < num_rows) {
    for (int g = 0; g < f.num_samples; g++) {
      sums[static_cast<int64_t>(g) * num_rows + i] = tree_sum(f, codes + static_cast<int64_t>(i) * f.num_columns, g, leaves + i, num_rows);
    }
  }
}

// scratch: num_rows x num_samples
BART_DEFINE_KERNEL(order)(Trees<Real> f, const int32_t* codes, int num_rows, int at0, int at1, int at2, int at3, int32_t* leaves, Real* scratch, Real* out) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i < num_rows) {
    Real* mine = scratch + static_cast<int64_t>(i) * f.num_samples;
    for (int g = 0; g < f.num_samples; g++) {
      mine[g] = tree_sum(f, codes + static_cast<int64_t>(i) * f.num_columns, g, leaves + i, num_rows);
    }
    const int32_t at[4] = {at0, at1, at2, at3};
    values_at(mine, f.num_samples, at, out + static_cast<int64_t>(i) * 4);
  }
}

#if BART_HAS_DOUBLE
BART_DEFINE_KERNEL(probabilities)(Trees<double> f, const double* table, const int32_t* codes, int num_rows, int32_t* leaves, double* means) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i < num_rows) {
    means[i] = mean_probability(f, table, codes + static_cast<int64_t>(i) * f.num_columns, leaves + i, num_rows);
  }
}

// A thread does SAMPLES_EACH samples of one row, as rows alone are too few threads for a GPU. totals: num_rows x parts x num_classes
template <int K>
BART_DEVICE void classes_thread(int t, Trees<double> f, const double* table, const double* normals, Classes c, const int32_t* codes, int num_rows, int parts, int32_t* leaves,
                               double* totals, double* draws) {
  if (t < num_rows * parts) {
    const int i = t % num_rows, from = t / num_rows * SAMPLES_EACH, to = from + SAMPLES_EACH < f.num_samples ? from + SAMPLES_EACH : f.num_samples;
    class_probabilities<K>(f, table, normals, c, from, to, codes + static_cast<int64_t>(i) * f.num_columns, leaves + t, num_rows * parts, totals + t,
                           draws == nullptr ? nullptr : draws + i, num_rows);
  }
}
#define BART_CLASSES_KERNEL(K)                                                                                                                                             \
  BART_DEFINE_KERNEL(classes_##K)                                                                                                                                          \
  (Trees<double> f, const double* table, const double* normals, Classes c, const int32_t* codes, int num_rows, int parts, int32_t* leaves, double* totals, double* draws) { \
    classes_thread<K>(threadIdx.x + blockIdx.x * blockDim.x, f, table, normals, c, codes, num_rows, parts, leaves, totals, draws);                                          \
  }
BART_CLASSES_KERNEL(3)
BART_CLASSES_KERNEL(4)
BART_CLASSES_KERNEL(5)
BART_CLASSES_KERNEL(6)
BART_CLASSES_KERNEL(0)  // any number

BART_DEFINE_KERNEL(class_means)(const double* totals, int num_rows, int parts, int num_classes, int num_samples, double* means) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  if (j < num_rows * num_classes) {
    const int i = j % num_rows, k = j / num_rows;
    double sum = 0;
    for (int part = 0; part < parts; part++) {
      sum += totals[(static_cast<int64_t>(k) * parts + part) * num_rows + i];
    }
    means[j] = sum / num_samples;
  }
}

// sums: of every column of the num_rows x num_columns matrix x, in the order of the rows
BART_DEFINE_KERNEL(column_sums)(const double* x, int num_rows, int num_columns, double* sums) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  if (j < num_columns) {
    const double* column = x + static_cast<int64_t>(j) * num_rows;
    double sum = 0;
    for (int i = 0; i < num_rows; i++) {
      sum += column[i];
    }
    sums[j] = sum;
  }
}

BART_DEFINE_KERNEL(intervals)(Trees<double> f, const double* table, Response r, const double* precisions, double mean_variance, Tails tails, const int32_t* codes, int num_rows,
                                 int32_t* leaves, double* draws, double* ends) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i < num_rows) {
    double two[2];
    prediction_interval(f, table, r, precisions, mean_variance, tails, codes + static_cast<int64_t>(i) * f.num_columns, leaves + i, draws + i, num_rows, two);
    ends[i] = two[0];
    ends[static_cast<int64_t>(num_rows) + i] = two[1];
  }
}

// draws: num_rows x num_samples of the effects; room: 3 times as much
BART_DEFINE_KERNEL(effects)(Trees<double> f, const double* table, Response r, const int32_t* codes_0, const int32_t* codes_1, int num_rows, int at0, int at1, int at2, int at3,
                               int32_t* leaves, double* room, double* draws, double* out) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i < num_rows) {
    const int32_t at[4] = {at0, at1, at2, at3};
    const int64_t cells = static_cast<int64_t>(num_rows) * f.num_samples, row = static_cast<int64_t>(i) * f.num_columns;
    effect_summary(f, table, r, codes_0 + row, codes_1 + row, at, leaves + i, leaves + static_cast<int64_t>(num_rows) * f.num_trees + i, room + i, room + cells + i, draws + i,
                   room + 2 * cells + static_cast<int64_t>(i) * f.num_samples, num_rows, out + static_cast<int64_t>(i) * EFFECT_NUMBERS);
  }
}

// leaf: num_rows x num_trees, by tree: the number of the leaf of every row in the trees listed
BART_DEFINE_KERNEL(leaves)(Trees<double> f, const int32_t* codes, int num_rows, const int32_t* trees, int num_trees, uint16_t* leaf) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  if (i < num_rows) {
    for (int r = 0; r < num_trees; r++) {
      int32_t l;
      walked_value(f, codes + static_cast<int64_t>(i) * f.num_columns, trees[r], &l, -1, 0);
      leaf[static_cast<int64_t>(r) * num_rows + i] = static_cast<uint16_t>(l);
    }
  }
}

// One thread per tree: counts / the rows in the leaf, at first[r] + leaf
BART_DEFINE_KERNEL(leaf_sizes)(const uint16_t* leaf, int num_rows, const int32_t* first, const double* counts, int num_trees, int32_t* sizes, double* weights) {
  const int r = threadIdx.x + blockIdx.x * blockDim.x;
  if (r < num_trees) {
    for (int l = first[r]; l < first[r + 1]; l++) {
      sizes[l] = 0;
    }
    for (int i = 0; i < num_rows; i++) {
      sizes[first[r] + leaf[static_cast<int64_t>(r) * num_rows + i]]++;
    }
    for (int l = first[r]; l < first[r + 1]; l++) {
      weights[l] = counts[r] / sizes[l];  // of an empty leaf it is not used
    }
  }
}

BART_DEFINE_KERNEL(pairs)(const uint16_t* leaf, int num_rows, const uint16_t* leaf_star, int num_star, int num_trees, const int32_t* first, const double* leaf_weights,
                             double* weights) {
  const int64_t pair = threadIdx.x + static_cast<int64_t>(blockIdx.x) * blockDim.x;
  if (pair < static_cast<int64_t>(num_rows) * num_star) {
    const int i = static_cast<int>(pair / num_star), s = static_cast<int>(pair % num_star);
    weights[pair] = pair_weight(weights[pair], leaf + i, num_rows, leaf_star + s, num_star, num_trees, first, leaf_weights);
  }
}
#endif

namespace {

void check(pcudaError_t error, const char* what) {
  if (error != pcudaSuccess) {
    pcudaGetLastError();  // so that the next call starts without it
    throw std::runtime_error(std::string(what) + ": " + pcudaGetErrorString(error));
  }
}

template <class T>
class DeviceArray {
 public:
  explicit DeviceArray(std::size_t size) {
    void* p = nullptr;
    check(pcudaMalloc(&p, (size > 0 ? size : 1) * sizeof(T)), "no memory on the GPU");
    if (p == nullptr) {
      throw std::runtime_error("no memory on the GPU");
    }
    at_ = static_cast<T*>(p);
  }
  ~DeviceArray() { pcudaFree(at_); }
  DeviceArray(const DeviceArray&) = delete;
  DeviceArray& operator=(const DeviceArray&) = delete;
  void set(const T* from, std::size_t size) {
    if (size > 0) {
      check(pcudaMemcpy(at_, from, size * sizeof(T), pcudaMemcpyHostToDevice), "copying to the GPU");
    }
  }
  void get(T* to, std::size_t size) const { check(pcudaMemcpy(to, at_, size * sizeof(T), pcudaMemcpyDeviceToHost), "copying from the GPU"); }
  T* get() const { return at_; }

 private:
  T* at_;
};

class RealSession : public Session {
 public:
  RealSession(const bart_gpu_forest& f, int max_rows)
      : num_columns_(f.num_columns), roots_(static_cast<std::size_t>(f.num_samples) * f.num_trees), first_values_(static_cast<std::size_t>(f.num_samples) * f.num_trees), nodes_(f.num_nodes), values_(f.num_values),
        codes_(static_cast<std::size_t>(max_rows) * f.num_columns), leaves_(static_cast<std::size_t>(max_rows) * f.num_trees), results_(static_cast<std::size_t>(max_rows) * f.num_samples) {
    roots_.set(f.roots, static_cast<std::size_t>(f.num_samples) * f.num_trees);
    first_values_.set(f.first_values, static_cast<std::size_t>(f.num_samples) * f.num_trees);
    nodes_.set(f.nodes, f.num_nodes);
    const std::vector<Real> values(f.values, f.values + f.num_values);
    values_.set(values.data(), values.size());
#if BART_HAS_DOUBLE
    std::vector<double> table(static_cast<std::size_t>(TABLE_POINTS) * TABLE_TERMS);
    fill_table(table.data());
    table_.set(table.data(), table.size());
    const std::size_t all_trees = static_cast<std::size_t>(f.num_samples) * f.num_trees;
    const auto first = [&](std::size_t k) { return k == all_trees ? static_cast<int>(f.num_values) : f.first_values[k] < 0 ? -1 - f.first_values[k] : f.first_values[k]; };
    for (std::size_t k = 0; k < all_trees; k++) {
      num_leaves_.push_back(first(k + 1) - first(k));
    }
#endif
    trees_ = {f.num_samples, f.num_trees, f.num_columns, roots_.get(), first_values_.get(), nodes_.get(), values_.get()};
  }

  void tree_sums(const int32_t* codes, int n, double* sums) override {
    send(codes, n);
    pcudaLaunchKernelGGL(BART_KERNEL(sums), groups(n), GROUP, 0, 0, trees_, codes_.get(), n, leaves_.get(), results_.get());
    fetch(results_, static_cast<std::size_t>(n) * trees_.num_samples, sums);
  }

  void mean_probabilities(const int32_t* codes, int n, double* means) override {
#if BART_HAS_DOUBLE
    send(codes, n);
    pcudaLaunchKernelGGL(BART_KERNEL(probabilities), groups(n), GROUP, 0, 0, trees_, table_.get(), codes_.get(), n, leaves_.get(), results_.get());
    fetch(results_, n, means);
#else
    (void)codes, (void)n, (void)means;
    throw std::runtime_error("this GPU has no double precision");
#endif
  }

  void order_statistics(const int32_t* codes, int n, const int32_t* at, double* out) override {
    send(codes, n);
    const DeviceArray<Real> four(static_cast<std::size_t>(n) * 4);
    pcudaLaunchKernelGGL(BART_KERNEL(order), groups(n), GROUP, 0, 0, trees_, codes_.get(), n, at[0], at[1], at[2], at[3], leaves_.get(), results_.get(), four.get());
    fetch(four, static_cast<std::size_t>(n) * 4, out);
  }

#if BART_HAS_DOUBLE
  void set_normals(const double* normals, int64_t size) override {
    normals_ = std::make_unique<DeviceArray<double>>(size);
    normals_->set(normals, size);
  }

  void class_probabilities(const int32_t* codes, int n, const bart_gpu_classes& c, double* means, double* draws, double* sums) override {
    if (c.num_classes > MOST_CLASSES || (c.num_normals > 0 && normals_ == nullptr)) {
      throw std::runtime_error("too many classes, or no normal vectors");
    }
    const Classes classes{c.num_utilities, c.num_classes, c.num_normals, c.below, c.above, c.step, c.column, c.code};
    const std::size_t rows = n, cells = rows * trees_.num_samples * c.num_classes;
    const bool keep = draws != nullptr || sums != nullptr;
    const int parts = (trees_.num_samples - 1) / SAMPLES_EACH + 1;
    DeviceArray<int32_t> codes_there(rows * num_columns_), leaves(rows * parts * trees_.num_trees);
    const DeviceArray<double> totals(rows * parts * c.num_classes), mean(rows * c.num_classes), kept(keep ? cells : 0);
    codes_there.set(codes, rows * num_columns_);
    // Every kernel is launched by its name, never through a pointer to it: on Windows, AdaptiveCpp finds out from such calls which arguments are structures, and
    // otherwise gives the GPU the address of the processor's copy
#define BART_LAUNCH_CLASSES(K)                                                                                                                                              \
  pcudaLaunchKernelGGL(BART_KERNEL(classes_##K), groups(n * parts), GROUP, 0, 0, trees_, table_.get(), normals_ == nullptr ? nullptr : normals_->get(), classes, \
                       codes_there.get(), n, parts, leaves.get(), totals.get(), keep ? kept.get() : nullptr)
    switch (c.num_classes) {
      case 3: BART_LAUNCH_CLASSES(3); break;
      case 4: BART_LAUNCH_CLASSES(4); break;
      case 5: BART_LAUNCH_CLASSES(5); break;
      case 6: BART_LAUNCH_CLASSES(6); break;
      default: BART_LAUNCH_CLASSES(0);
    }
    pcudaLaunchKernelGGL(BART_KERNEL(class_means), groups(n * c.num_classes), GROUP, 0, 0, totals.get(), n, parts, c.num_classes, trees_.num_samples, mean.get());
    if (sums != nullptr) {
      add_up(kept, n, trees_.num_samples * c.num_classes, sums);
    }
    if (means != nullptr) {
      fetch(mean, rows * c.num_classes, means);
    }
    if (draws != nullptr) {
      fetch(kept, cells, draws);
    }
  }

  void prediction_intervals(const int32_t* codes, int n, const bart_gpu_response& r, const double* precisions, const double* p, const double* start, double* ends) override {
    const std::size_t rows = n, G = trees_.num_samples;
    Tails tails;
    for (int e = 0; e < 2; e++) {
      tails.p[e] = p[e];
      tails.start[e] = start[e];
      tails.density[e] = std::exp(-0.5 * start[e] * start[e]) * 0.39894228040143267794;
    }
    double mean_variance = 0;
    for (std::size_t g = 0; g < G; g++) {
      mean_variance += 1 / (precisions[g] * precisions[g]) / G;
    }
    DeviceArray<int32_t> codes_there(rows * num_columns_), leaves(rows * trees_.num_trees);
    DeviceArray<double> precisions_there(G), draws(rows * G), out(rows * 2);
    codes_there.set(codes, rows * num_columns_);
    precisions_there.set(precisions, G);
    pcudaLaunchKernelGGL(BART_KERNEL(intervals), groups(n), GROUP, 0, 0, trees_, table_.get(), Response{r.classification, r.y_min, r.y_range}, precisions_there.get(), mean_variance, tails,
                         codes_there.get(), n, leaves.get(), draws.get(), out.get());
    fetch(out, rows * 2, ends);
  }

  void effects(const int32_t* codes_0, const int32_t* codes_1, int n, const bart_gpu_response& r, const int32_t* at, double* draws, double* summaries) override {
    const std::size_t rows = n, cells = rows * trees_.num_samples;
    DeviceArray<int32_t> there_0(rows * num_columns_), there_1(rows * num_columns_), leaves(2 * rows * trees_.num_trees);
    const DeviceArray<double> room(3 * cells), effect(cells), out(rows * EFFECT_NUMBERS);
    there_0.set(codes_0, rows * num_columns_);
    there_1.set(codes_1, rows * num_columns_);
    pcudaLaunchKernelGGL(BART_KERNEL(effects), groups(n), GROUP, 0, 0, trees_, table_.get(), Response{r.classification, r.y_min, r.y_range}, there_0.get(), there_1.get(), n, at[0], at[1],
                         at[2], at[3], leaves.get(), room.get(), effect.get(), out.get());
    fetch(out, rows * EFFECT_NUMBERS, summaries);
    fetch(effect, cells, draws);
  }

  void leaf_weights(const int32_t* codes, int n, const int32_t* codes_star, int n_star, const int32_t* trees, const double* counts, int num_trees, double* weights) override {
    const std::size_t rows = n, star = n_star, pairs = rows * star, most = 512;  // trees at a time
    DeviceArray<int32_t> there(rows * num_columns_), there_star(star * num_columns_), list(most), first(most + 1);
    DeviceArray<double> count(most), weight(pairs);
    const DeviceArray<uint16_t> leaf(rows * most), leaf_star(star * most);
    there.set(codes, rows * num_columns_);
    there_star.set(codes_star, star * num_columns_);
    const std::vector<double> zeros(pairs, 0.0);
    weight.set(zeros.data(), pairs);
    for (int from = 0; from < num_trees; from += static_cast<int>(most)) {
      const int num = std::min(num_trees - from, static_cast<int>(most));
      std::vector<int32_t> starts(1, 0);
      for (int r = 0; r < num; r++) {
        starts.push_back(starts.back() + num_leaves_[trees[from + r]]);
      }
      const DeviceArray<int32_t> sizes(starts.back());
      const DeviceArray<double> of_leaf(starts.back());
      list.set(trees + from, num);
      count.set(counts + from, num);
      first.set(starts.data(), starts.size());
      pcudaLaunchKernelGGL(BART_KERNEL(leaves), groups(n), GROUP, 0, 0, trees_, there.get(), n, list.get(), num, leaf.get());
      pcudaLaunchKernelGGL(BART_KERNEL(leaves), groups(n_star), GROUP, 0, 0, trees_, there_star.get(), n_star, list.get(), num, leaf_star.get());
      pcudaLaunchKernelGGL(BART_KERNEL(leaf_sizes), groups(num), GROUP, 0, 0, leaf.get(), n, first.get(), count.get(), num, sizes.get(), of_leaf.get());
      pcudaLaunchKernelGGL(BART_KERNEL(pairs), static_cast<int>((pairs + GROUP - 1) / GROUP), GROUP, 0, 0, leaf.get(), n, leaf_star.get(), n_star, num, first.get(), of_leaf.get(),
                           weight.get());
      check(pcudaDeviceSynchronize(), "the GPU");  // the arrays of this round are freed now
      check(pcudaGetLastError(), "the GPU");
    }
    fetch(weight, pairs, weights);
  }
#endif

 private:
#if BART_HAS_DOUBLE
  // The sums over the rows of a num_rows x num_columns matrix on the device
  void add_up(const DeviceArray<double>& x, int num_rows, int num_columns, double* sums) {
    const DeviceArray<double> out(num_columns);
    pcudaLaunchKernelGGL(BART_KERNEL(column_sums), groups(num_columns), GROUP, 0, 0, x.get(), num_rows, num_columns, out.get());
    fetch(out, num_columns, sums);
  }
#endif
  static int groups(int n) { return (n + GROUP - 1) / GROUP; }
  void send(const int32_t* codes, int n) { codes_.set(codes, static_cast<std::size_t>(n) * num_columns_); }
  void fetch(const DeviceArray<Real>& from, std::size_t size, double* to) {
    check(pcudaGetLastError(), "the GPU");
#if BART_HAS_DOUBLE
    from.get(to, size);
#else
    buffer_.resize(size);
    from.get(buffer_.data(), size);
    for (std::size_t i = 0; i < size; i++) {
      to[i] = buffer_[i];
    }
#endif
    check(pcudaGetLastError(), "the GPU");
  }

  int num_columns_;
  DeviceArray<int32_t> roots_;
  DeviceArray<int32_t> first_values_;
  DeviceArray<bart_gpu_node> nodes_;
  DeviceArray<Real> values_;
  DeviceArray<int32_t> codes_;
  DeviceArray<int32_t> leaves_;
  DeviceArray<Real> results_;
  std::vector<Real> buffer_;
  Trees<Real> trees_;
#if BART_HAS_DOUBLE
  DeviceArray<double> table_{static_cast<std::size_t>(TABLE_POINTS) * TABLE_TERMS};
  std::unique_ptr<DeviceArray<double>> normals_;
  std::vector<int> num_leaves_;  // of every tree
#endif
};

}  // namespace

Session* BART_NEW_SESSION(const bart_gpu_forest& forest, int max_rows) { return new RealSession(forest, max_rows); }

}  // namespace bart_gpu
