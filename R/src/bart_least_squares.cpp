#include "bart_core.h"
#include "bart_least_squares.h"

#include "bart_kernels.h"
#include "bart_parallel.h"

#include <algorithm>

namespace bart {

namespace {

double mean_of_present(const double* column, int n, int& num) {
  double total = 0;
  num = 0;
  for (int i = 0; i < n; i++) {
    if (!is_missing(column[i])) {
      total += column[i];
      num++;
    }
  }
  return total / num;
}

// Small enough for this many rows of two blocks to stay in the cache of a core
constexpr int ROWS_AT_ONCE = 256;
constexpr std::size_t COLUMNS_AT_ONCE = 32;

}  // namespace

int LeastSquares::rank(const std::vector<Block>& blocks) { return blocks.empty() ? 0 : blocks.back().from + blocks.back().num; }

// column -= V T V' column, or with T' for the reflections in their order
void LeastSquares::apply(const Block& block, const std::vector<double*>& columns, int m, bool back) {
  const int rows = m - block.from, num = block.num, num_columns = static_cast<int>(columns.size());
  std::vector<double> products(static_cast<std::size_t>(num) * num_columns, 0.0);
  for (int start = 0; start < rows; start += ROWS_AT_ONCE) {
    const int size = std::min(ROWS_AT_ONCE, rows - start);
    for (int c = 0; c < num_columns; c++) {
      const double* column = columns[c] + block.from + start;
      double* sums = products.data() + static_cast<std::size_t>(c) * num;
      int k = 0;
      for (; k + 4 <= num; k += 4) {
        double four[4];
        kernels().dot_4(block.v.data() + static_cast<std::size_t>(k) * rows + start, rows, column, size, four);
        for (int l = 0; l < 4; l++) {
          sums[k + l] += four[l];
        }
      }
      for (; k < num; k++) {
        sums[k] += kernels().dot(block.v.data() + static_cast<std::size_t>(k) * rows + start, column, size);
      }
    }
  }
  std::vector<double> factors(products.size(), 0.0);
  for (int c = 0; c < num_columns; c++) {
    const double* in = products.data() + static_cast<std::size_t>(c) * num;
    double* out = factors.data() + static_cast<std::size_t>(c) * num;
    for (int k = 0; k < num; k++) {
      for (int l = 0; l <= k; l++) {
        const double t = block.t[static_cast<std::size_t>(k) * num + l];
        if (back) {
          out[l] += t * in[k];
        } else {
          out[k] += t * in[l];
        }
      }
    }
  }
  for (int start = 0; start < rows; start += ROWS_AT_ONCE) {
    const int size = std::min(ROWS_AT_ONCE, rows - start);
    for (int c = 0; c < num_columns; c++) {
      double* column = columns[c] + block.from + start;
      const double* multiples = factors.data() + static_cast<std::size_t>(c) * num;
      int k = 0;
      for (; k + 4 <= num; k += 4) {
        kernels().subtract_multiples_4(column, multiples + k, block.v.data() + static_cast<std::size_t>(k) * rows + start, rows, size);
      }
      for (; k < num; k++) {
        kernels().subtract_multiple(column, multiples[k], block.v.data() + static_cast<std::size_t>(k) * rows + start, size);
      }
    }
  }
}

LeastSquares::Block LeastSquares::next_block(const std::vector<double*>& columns, int from, int m) {
  Block out;
  out.from = from;
  const int rows = m - from;
  std::vector<double> scales;  // 2 / (v' v)
  out.v.reserve(columns.size() * rows);
  for (double* column : columns) {
    double* at = column + from;
    const int k = out.num;
    if (k == rows) {
      break;
    }
    const double all = std::sqrt(kernels().sum_of_squares(column, m));
    for (int l = 0; l < k; l++) {
      const double* v = out.v.data() + static_cast<std::size_t>(l) * rows;
      kernels().subtract_multiple(at + l, scales[l] * kernels().dot(v + l, at + l, rows - l), v + l, rows - l);
    }
    // the reflection that turns the rows from k on into one number
    const double norm = std::sqrt(kernels().sum_of_squares(at + k, rows - k));
    if (norm == 0 || norm < 1e-7 * all) {
      continue;
    }
    out.v.resize(static_cast<std::size_t>(k + 1) * rows, 0.0);
    double* v = out.v.data() + static_cast<std::size_t>(k) * rows;
    std::copy(at + k, at + rows, v + k);
    v[k] += v[k] >= 0 ? norm : -norm;
    scales.push_back(2 / kernels().sum_of_squares(v + k, rows - k));
    out.num++;
  }
  // column k of T is -scale_k T (V' v_k), with V the reflections before it
  const int num = out.num;
  out.t.assign(static_cast<std::size_t>(num) * num, 0.0);
  std::vector<double> products(num);
  for (int k = 0; k < num; k++) {
    const double* v = out.v.data() + static_cast<std::size_t>(k) * rows;
    for (int l = 0; l < k; l++) {
      products[l] = kernels().dot(out.v.data() + static_cast<std::size_t>(l) * rows + k, v + k, rows - k);
    }
    double* t = out.t.data() + static_cast<std::size_t>(k) * num;
    for (int l = 0; l < k; l++) {
      for (int i = 0; i <= l; i++) {
        t[i] -= scales[k] * out.t[static_cast<std::size_t>(l) * num + i] * products[l];
      }
    }
    t[k] = scales[k];
  }
  return out;
}

void LeastSquares::add(const Columns& x, const std::vector<int>& columns, int num_threads, std::vector<Block>& more) const {
  const int m = static_cast<int>(rows_.size());
  for (std::size_t start = 0; start < columns.size(); start += COLUMNS_AT_ONCE) {
    const int from = std::max(rank(blocks_), rank(more));
    if (from >= m) {
      return;
    }
    // every thread takes some of the columns; what becomes of a column does not depend on the others
    const int num = static_cast<int>(std::min(columns.size() - start, COLUMNS_AT_ONCE));
    const int num_parts = std::max(1, std::min(num_threads, num));
    std::vector<std::vector<double>> values(num);
    std::vector<double*> at(num);
    parallel_blocks(num_parts, num_threads, [&] {
      return [&](int part) {
        const int first = num * part / num_parts, last = num * (part + 1) / num_parts;
        for (int c = first; c < last; c++) {
          const int j = columns[start + c];
          values[c] = j < 0 ? std::vector<double>(m, 1.0) : column_of(x, j);
          at[c] = values[c].data();
        }
        const std::vector<double*> mine(at.begin() + first, at.begin() + last);
        for (const std::vector<Block>* blocks : {&blocks_, static_cast<const std::vector<Block>*>(&more)}) {
          for (const Block& block : *blocks) {
            apply(block, mine, m);
          }
        }
      };
    });
    Block next = next_block(at, from, m);
    if (next.num > 0) {
      more.push_back(std::move(next));
    }
    check_for_interrupt();
  }
}

std::vector<double> LeastSquares::column_of(const Columns& x, int j) const {
  const double* from = x.column(j);
  int num;
  const double mean = impute_ ? mean_of_present(from, x.n, num) : NaN;
  std::vector<double> out(rows_.size());
  for (std::size_t i = 0; i < rows_.size(); i++) {
    const double v = from[rows_[i]];
    out[i] = is_missing(v) ? mean : v;
  }
  return out;
}

std::vector<double> LeastSquares::response(const std::vector<double>& y) const {
  if (static_cast<int>(y.size()) != n_) {
    throw std::invalid_argument("the response must have a value for every record of the predictors");
  }
  std::vector<double> out(rows_.size());
  for (std::size_t i = 0; i < rows_.size(); i++) {
    out[i] = y[rows_[i]];
  }
  return out;
}

LeastSquares::LeastSquares(const Columns& x, bool impute, const std::vector<int>& without, int num_threads) : n_(x.n), impute_(impute) {
  const int n = x.n;
  // with imputation, a predictor without any values is not in the design
  std::vector<int> cols;
  std::vector<char> complete(n, 1);
  for (int j = 0; j < x.p; j++) {
    const bool left_out = std::find(without.begin(), without.end(), j) != without.end();
    if (!impute) {  // a record that misses a predictor of either kind is not used
      const double* col = x.column(j);
      for (int i = 0; i < n; i++) {
        complete[i] = complete[i] && !is_missing(col[i]);
      }
    }
    int num = 1;
    if (impute) {
      mean_of_present(x.column(j), n, num);
    }
    if (!left_out && num > 0) {
      cols.push_back(j);
    }
  }
  for (int i = 0; i < n; i++) {
    if (complete[i]) {
      rows_.push_back(i);
    }
  }
  cols.insert(cols.begin(), -1);  // the intercept
  std::vector<Block> blocks;
  add(x, cols, num_threads, blocks);
  blocks_ = std::move(blocks);
}

std::vector<double> LeastSquares::residuals(const std::vector<double>& y) const {
  std::vector<double> out = response(y);
  const int m = static_cast<int>(out.size());
  for (const Block& block : blocks_) {
    apply(block, {out.data()}, m);
  }
  // without its part in the space of the design, turned back
  std::fill(out.begin(), out.begin() + rank(blocks_), 0.0);
  for (auto block = blocks_.rbegin(); block != blocks_.rend(); ++block) {
    apply(*block, {out.data()}, m, true);
  }
  return out;
}

std::vector<double> LeastSquares::leverages() const {
  const int m = static_cast<int>(rows_.size()), r = rank(blocks_);
  std::vector<double> out(m, 0.0);
  // Q e_k for the first r unit vectors: the reflections turned back, as residuals() does, a few columns at a time
  for (int start = 0; start < r; start += static_cast<int>(COLUMNS_AT_ONCE)) {
    const int num = std::min(static_cast<int>(COLUMNS_AT_ONCE), r - start);
    std::vector<std::vector<double>> values(num, std::vector<double>(m, 0.0));
    std::vector<double*> at(num);
    for (int c = 0; c < num; c++) {
      values[c][start + c] = 1;
      at[c] = values[c].data();
    }
    for (auto block = blocks_.rbegin(); block != blocks_.rend(); ++block) {
      apply(*block, at, m, true);
    }
    for (int c = 0; c < num; c++) {
      for (int i = 0; i < m; i++) {
        out[i] += values[c][i] * values[c][i];
      }
    }
    check_for_interrupt();
  }
  return out;
}

double LeastSquares::residual_squares(const std::vector<double>& y) const { return squares_without(y, {}); }

double LeastSquares::residual_squares_with(const Columns& x, const std::vector<int>& columns, const std::vector<double>& y, int* with_rank) const {
  std::vector<int> present;
  for (int j : columns) {
    int num = 1;
    if (impute_) {
      mean_of_present(x.column(j), x.n, num);
    }
    if (num > 0) {
      present.push_back(j);
    }
  }
  std::vector<Block> more;
  add(x, present, 1, more);
  if (with_rank != nullptr) {
    *with_rank = std::max(rank(blocks_), rank(more));
  }
  return squares_without(y, more);
}

double LeastSquares::squares_without(const std::vector<double>& y, const std::vector<Block>& more) const {
  std::vector<double> rest = response(y);
  const int m = static_cast<int>(rest.size());
  for (const std::vector<Block>* blocks : {&blocks_, &more}) {
    for (const Block& block : *blocks) {
      apply(block, {rest.data()}, m);
    }
  }
  const int done = std::max(rank(blocks_), rank(more));
  return kernels().sum_of_squares(rest.data() + done, m - done);
}

}  // namespace bart
