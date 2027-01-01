#include "bart_core.h"
#include "bart_data.h"
#include "bart_parallel.h"

#include <algorithm>
#include <type_traits>

namespace bart {

Predictors::Predictors(int n, int p) : n_(n), p_(p) {
  if (n < 1 || p < 1) {
    throw std::invalid_argument("the training data must have at least one record and one predictor");
  }
  columns_.resize(p);
}

Predictors::Predictors(const std::vector<double>& x, int n, int p, int num_threads) : Predictors(n, p) {
  if (x.size() != static_cast<std::size_t>(n) * p) {
    throw std::invalid_argument("the training data must have at least one record and one predictor");
  }
  code_values(x.data(), true, num_threads);
}

Predictors Predictors::without_values(const double* x, int n, int p, int num_threads) {
  Predictors out(n, p);
  out.code_values(x, false, num_threads);
  return out;
}

void Predictors::code_values(const double* x, bool keep_values, int num_threads) {
  const int n = n_;
  // the values are sorted together with their records, which gives the ranks at once
  struct Item {
    double value;
    int record;
  };
  parallel_blocks(p_, num_threads, [&] {
    return [&, items = std::vector<Item>(), ranks = std::vector<int>()](int j) mutable {
      const double* col = x + static_cast<std::size_t>(j) * n;
      auto out = std::make_shared<Column>();
      if (keep_values) {
        out->x.assign(col, col + n);
      }
      ranks.assign(n, MISSING_CODE);
      items.clear();
      for (int i = 0; i < n; i++) {
        if (!is_missing(col[i])) {
          items.push_back({col[i] == 0 ? 0.0 : col[i], i});  // -0.0 and 0.0 are one value
        }
      }
      std::sort(items.begin(), items.end(), [](const Item& a, const Item& b) { return a.value < b.value; });
      std::vector<double>& vals = out->distinct;
      for (const Item& item : items) {
        if (vals.empty() || vals.back() != item.value) {
          vals.push_back(item.value);
        }
        ranks[item.record] = static_cast<int>(vals.size()) - 1;
      }
      vals.shrink_to_fit();
      // the conversion makes a missing value the largest code
      if (static_cast<int>(vals.size()) < MOST_NARROW) {
        out->codes.resize(n);
        std::transform(ranks.begin(), ranks.end(), out->codes.begin(), [](int rank) { return static_cast<std::uint16_t>(rank); });
      } else {
        out->wide_codes.resize(n);
        std::transform(ranks.begin(), ranks.end(), out->wide_codes.begin(), [](int rank) { return static_cast<std::uint32_t>(rank); });
      }
      columns_[j] = std::move(out);
    };
  });
  summarize();
}

void Predictors::summarize() {
  for (int j = 0; j < p_; j++) {
    any_without_ties_ = any_without_ties_ || no_ties(j);
    max_distinct_ = std::max(max_distinct_, num_distinct(j));
  }
}

// The ranks among the values that the chosen records have: counts which of the old ranks occur and numbers them again
Predictors::Predictors(const Predictors& from, const std::vector<int>& rows, const std::vector<int>& columns)
    : Predictors(static_cast<int>(rows.size()), static_cast<int>(columns.size())) {
  std::vector<int> new_rank;
  for (int k = 0; k < p_; k++) {
    check_for_interrupt();
    const int j = columns[k];
    auto out = std::make_shared<Column>();
    const double* x = from.column(j);
    out->x.resize(n_);
    for (int i = 0; i < n_; i++) {
      out->x[i] = x[rows[i]];
    }
    new_rank.assign(from.num_distinct(j), -1);
    from.with_codes(j, [&](const auto* old_codes) {
      using Code = typename std::decay<decltype(old_codes[0])>::type;
      const Code missing = static_cast<Code>(MISSING_CODE);
      for (int i : rows) {
        if (old_codes[i] != missing) {
          new_rank[old_codes[i]] = 0;
        }
      }
      for (int r = 0; r < from.num_distinct(j); r++) {
        if (new_rank[r] == 0) {
          new_rank[r] = static_cast<int>(out->distinct.size());
          out->distinct.push_back(from.distinct_value(j, r));
        }
      }
      const auto fill = [&](auto& codes) {
        using NewCode = typename std::decay<decltype(codes[0])>::type;
        codes.resize(n_);
        for (int i = 0; i < n_; i++) {
          const Code c = old_codes[rows[i]];
          codes[i] = static_cast<NewCode>(c == missing ? MISSING_CODE : new_rank[c]);
        }
      };
      if (static_cast<int>(out->distinct.size()) < MOST_NARROW) {
        fill(out->codes);
      } else {
        fill(out->wide_codes);
      }
    });
    out->distinct.shrink_to_fit();
    columns_[k] = std::move(out);
  }
  summarize();
}

Predictors Predictors::reordered(const Predictors& from, const std::vector<int>& columns, const std::vector<int>& order) {
  Predictors out = from;
  for (int j : columns) {
    auto column = std::make_shared<Column>(*from.columns_[j]);
    const auto reorder = [&](auto& values, const auto& old) {
      for (std::size_t i = 0; i < values.size(); i++) {
        values[i] = old[order[i]];
      }
    };
    reorder(column->x, from.columns_[j]->x);
    reorder(column->codes, from.columns_[j]->codes);
    reorder(column->wide_codes, from.columns_[j]->wide_codes);
    out.columns_[j] = std::move(column);
  }
  return out;
}

int Predictors::last_rank_at_most(int j, double value) const {
  const std::vector<double>& vals = columns_[j]->distinct;
  return static_cast<int>(std::upper_bound(vals.begin(), vals.end(), value) - vals.begin()) - 1;
}

SplitTabulator::SplitTabulator(const Predictors& x) : x_(x), marks_(x.max_distinct(), 0), tabulated_(x.max_distinct()) {}

void SplitTabulator::next_mark() {
  if (++mark_ == std::numeric_limits<int>::max()) {
    std::fill(marks_.begin(), marks_.end(), 0);
    mark_ = 1;
  }
}

template <class Code, class Found>
SplitTabulator::Count SplitTabulator::scan(const std::vector<int>& records, const Code* codes, int most, Found found) {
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
      if (c.num_distinct == most) {  // all values of the predictor: the other records have no new one
        break;
      }
    }
  }
  return c;
}

SplitTabulator::Count SplitTabulator::count(const std::vector<int>& records, int j) {
  return x_.with_codes(j, [&](const auto* codes) { return scan(records, codes, x_.num_distinct(j), [](int, int) {}); });
}

SplitTabulator::Count SplitTabulator::count_without_ties(const std::vector<int>& records, int j) const {
  return x_.with_codes(j, [&](const auto* codes) {
    const int n = static_cast<int>(records.size());
    int at = n - 1;
    auto largest = codes[records[at]];
    for (int i = n - 2; i >= 0; i--) {
      const auto code = codes[records[i]];
      if (code > largest) {
        largest = code;
        at = i;
      }
    }
    return Count{n, n - 1 - at};
  });
}

SplitTabulator::Count SplitTabulator::tabulate(const std::vector<int>& records, int j) {
  const Count c = x_.with_codes(j, [&](const auto* codes) {
    return scan(records, codes, x_.num_distinct(j), [this](int position, int rank) { tabulated_[position] = rank; });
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
