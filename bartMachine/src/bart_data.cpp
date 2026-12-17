#include "bart_core.h"
#include "bart_data.h"
#include "bart_parallel.h"

#include <algorithm>

namespace bart {

Predictors::Predictors(std::vector<double> x, int n, int p)
    : n_(n), p_(p), x_(std::move(x)), distinct_(p), no_ties_(p), min_(p), range_(p) {
  if (n < 1 || p < 1 || x_.size() != static_cast<std::size_t>(n) * p) {
    throw std::invalid_argument("the training data must have at least one record and one predictor");
  }
  for (int j = 0; j < p; j++) {
    check_for_interrupt();
    const double* col = column(j);
    std::vector<double>& vals = distinct_[j];
    vals.reserve(n);
    for (int i = 0; i < n; i++) {
      if (!is_missing(col[i])) {
        vals.push_back(col[i] == 0 ? 0.0 : col[i]);  // -0.0 and 0.0 are one value
      }
    }
    std::sort(vals.begin(), vals.end());
    vals.erase(std::unique(vals.begin(), vals.end()), vals.end());
    vals.shrink_to_fit();
    const int num_distinct = static_cast<int>(vals.size());
    no_ties_[j] = num_distinct == n;
    any_without_ties_ = any_without_ties_ || no_ties_[j];
    max_distinct_ = std::max(max_distinct_, num_distinct);
    min_[j] = num_distinct > 0 ? vals.front() : INF;
    range_[j] = num_distinct > 1 ? vals.back() - vals.front() : 0;
  }
  const auto fill = [&](auto& codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    codes.resize(static_cast<std::size_t>(n) * p);
    for (int j = 0; j < p; j++) {
      check_for_interrupt();
      const double* col = column(j);
      Code* code = codes.data() + static_cast<std::size_t>(j) * n;
      for (int i = 0; i < n; i++) {
        code[i] = static_cast<Code>(is_missing(col[i]) ? MISSING_CODE : rank_of(j, col[i]));
      }
    }
  };
  // two codes are left free: one for a missing value, one so that partition can add 1
  if (max_distinct_ < std::numeric_limits<std::uint16_t>::max() - 1) {
    fill(codes_);
  } else {
    fill(wide_codes_);
  }
}

int Predictors::last_rank_at_most(int j, double value) const {
  const std::vector<double>& vals = distinct_[j];
  return static_cast<int>(std::upper_bound(vals.begin(), vals.end(), value) - vals.begin()) - 1;
}

int Predictors::rank_of(int j, double distinct_value) const {
  const std::vector<double>& vals = distinct_[j];
  return static_cast<int>(std::lower_bound(vals.begin(), vals.end(), distinct_value) - vals.begin());
}

SplitTabulator::SplitTabulator(const Predictors& x) : x_(x), marks_(x.max_distinct(), 0), tabulated_(x.max_distinct()) {}

void SplitTabulator::next_mark() {
  if (++mark_ == std::numeric_limits<int>::max()) {
    std::fill(marks_.begin(), marks_.end(), 0);
    mark_ = 1;
  }
}

template <class Code, class Found>
SplitTabulator::Count SplitTabulator::scan(const std::vector<int>& records, const Code* codes, Found found) {
  next_mark();
  int* marks = marks_.data();
  const int mark = mark_;
  Count c;
  int max_rank = -1;
  for (int i = static_cast<int>(records.size()) - 1; i >= 0; i--) {
    const Code code = codes[records[i]];
    if (code != static_cast<Code>(Predictors::MISSING_CODE) && marks[code] != mark) {
      const int rank = static_cast<int>(code);
      marks[rank] = mark;
      if (rank > max_rank) {
        max_rank = rank;
        c.max_pos = c.num_distinct;
      }
      found(c.num_distinct++, rank);
    }
  }
  return c;
}

SplitTabulator::Count SplitTabulator::count(const std::vector<int>& records, int j) {
  return x_.with_codes(j, [&](const auto* codes) { return scan(records, codes, [](int, int) {}); });
}

SplitTabulator::Count SplitTabulator::tabulate(const std::vector<int>& records, int j) {
  const Count c = x_.with_codes(j, [&](const auto* codes) {
    return scan(records, codes, [this](int position, int rank) { tabulated_[position] = rank; });
  });
  if (c.num_distinct > 0) {  // the largest is never a split value
    std::copy(tabulated_.begin() + c.max_pos + 1, tabulated_.begin() + c.num_distinct, tabulated_.begin() + c.max_pos);
  }
  return c;
}

int SplitTabulator::find_candidate(const std::vector<int>& records, int j, const Count& c, int index) {
  const int target = index < c.max_pos ? index : index + 1;
  return x_.with_codes(j, [&](const auto* codes) {
    using Code = typename std::decay<decltype(codes[0])>::type;
    const int n = static_cast<int>(records.size());
    if (c.num_distinct == n) {  // all distinct: the d-th distinct value is the d-th record from the end
      return static_cast<int>(codes[records[n - 1 - target]]);
    }
    next_mark();
    int d = 0;
    for (int i = n - 1; i >= 0; i--) {
      const Code code = codes[records[i]];
      if (code != static_cast<Code>(Predictors::MISSING_CODE) && marks_[code] != mark_) {
        if (d == target) {
          return static_cast<int>(code);
        }
        marks_[code] = mark_;
        d++;
      }
    }
    throw std::logic_error("the cached split values do not match the node's records");
  });
}

}  // namespace bart
