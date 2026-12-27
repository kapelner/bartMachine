// What the kernels do for one row. Plain C++ apart from BART_DEVICE, so that cpp_tests/fake_gpu.cpp can run the same code on the CPU.
#ifndef BARTMACHINE_GPU_TREES_H
#define BARTMACHINE_GPU_TREES_H

#include "bart_gpu_api.h"

#ifndef BART_DEVICE
#define BART_DEVICE
#endif

namespace bart_gpu {

// A forest in the memory of the device. Real: double or float, for the leaf values and their sums only: rows are sent by integers.
template <class Real>
struct Trees {
  int num_samples, num_trees, num_columns;
  const int32_t* roots;
  const int32_t* first_values;
  const bart_gpu_node* nodes;
  const Real* values;
};

// The value of tree k for the row with these codes, and the number of its leaf. The walk goes on until it is at a leaf, however deep the tree is.
// column, code: this code instead of the row's in the column; column -1: none
template <class Real>
BART_DEVICE inline Real walked_value(const Trees<Real>& f, const int32_t* codes, int64_t k, int32_t* leaf, int column, int32_t code_there) {
  bart_gpu_node node = f.nodes[f.roots[k]];
  while (node.column >= 0) {
    const int j = node.column >> 1;
    const int32_t code = j == column ? code_there : codes[j];
    const bool right = code < 0 ? (node.column & 1) != 0 : code > node.rank;
    node = f.nodes[node.left + (right ? 1 : 0)];
  }
  const int32_t first_value = f.first_values[k];
  *leaf = node.left - (first_value < 0 ? -1 - first_value : first_value);
  return f.values[node.left];
}

// The same without the walk if the tree has the splits of the same tree in the sample before, whose leaf is at leaf
template <class Real>
BART_DEVICE inline Real tree_value(const Trees<Real>& f, const int32_t* codes, int64_t k, int32_t* leaf, int column, int32_t code_there) {
  const int32_t first_value = f.first_values[k];
  return first_value < 0 ? f.values[-1 - first_value + *leaf] : walked_value(f, codes, k, leaf, column, code_there);
}

// The sum of the trees from, ..., to - 1 of sample g. leaves: the leaves that the row reached in the sample before, one per tree and stride apart; samples must be asked for
// in order from the first, or from one with fresh set, for which leaves are not known.
template <class Real>
BART_DEVICE inline Real sum_of_trees(const Trees<Real>& f, const int32_t* codes, int g, int from, int to, int32_t* leaves, int stride, int column, int32_t code_there,
                                     bool fresh = false) {
  Real sum = 0;
  const int64_t first = static_cast<int64_t>(g) * f.num_trees;
  for (int m = from; m < to; m++) {
    int32_t* leaf = leaves + static_cast<int64_t>(m) * stride;
    sum += fresh ? walked_value(f, codes, first + m, leaf, column, code_there) : tree_value(f, codes, first + m, leaf, column, code_there);
  }
  return sum;
}
template <class Real>
BART_DEVICE inline Real tree_sum(const Trees<Real>& f, const int32_t* codes, int g, int32_t* leaves, int stride) {
  return sum_of_trees(f, codes, g, 0, f.num_trees, leaves, stride, -1, 0);
}

template <class Real>
BART_DEVICE inline void swap_values(Real* a, int i, int j) {
  const Real t = a[i];
  a[i] = a[j];
  a[j] = t;
}

// Sorts a[0], ..., a[n - 1] in at most about 2 n log2(n) steps, whatever their order
template <class Real>
BART_DEVICE inline void heap_sort(Real* a, int n) {
  for (int start = n / 2 - 1, end = n; end > 1;) {
    int top;
    if (start >= 0) {
      top = start--;
    } else {
      swap_values(a, 0, --end);
      top = 0;
    }
    for (int child = 2 * top + 1; child < end; child = 2 * top + 1) {
      if (child + 1 < end && a[child] < a[child + 1]) {
        child++;
      }
      if (!(a[top] < a[child])) {
        break;
      }
      swap_values(a, top, child);
      top = child;
    }
  }
}

// Puts into a[k] what sorting a[low], ..., a[high] would, with nothing larger before and nothing smaller after it. Quickselect: about 3 (high - low) steps.
// If its pivots are bad, which takes unusual numbers, it sorts what is left.
template <class Real>
BART_DEVICE inline Real select_value(Real* a, int low, int high, int k) {
  int rounds = 0;
  for (int size = high - low; size > 0; size /= 2) {
    rounds += 3;
  }
  while (low < high) {
    if (rounds-- == 0) {
      heap_sort(a + low, high - low + 1);
      break;
    }
    // the median of the first, middle and last is the pivot
    const int middle = low + (high - low) / 2;
    if (a[middle] < a[low]) {
      swap_values(a, middle, low);
    }
    if (a[high] < a[low]) {
      swap_values(a, high, low);
    }
    if (a[high] < a[middle]) {
      swap_values(a, high, middle);
    }
    const Real pivot = a[middle];
    int i = low, j = high;
    while (i <= j) {
      while (a[i] < pivot) {
        i++;
      }
      while (pivot < a[j]) {
        j--;
      }
      if (i <= j) {
        swap_values(a, i++, j--);
      }
    }
    if (k <= j) {
      high = j;
    } else if (k >= i) {
      low = i;
    } else {
      break;
    }
  }
  return a[k];
}

// The values at 4 places of the n numbers in ascending order; changes their order
template <class Real>
BART_DEVICE inline void values_at(Real* a, int n, const int32_t* at, Real* out) {
  int done = -1;  // the place before
  for (int i = 0; i < 4; i++) {
    const int k = at[i];
    out[i] = k == done ? a[k] : select_value(a, k > done ? done + 1 : 0, n - 1, k);
    done = k;
  }
}

}  // namespace bart_gpu

#endif
