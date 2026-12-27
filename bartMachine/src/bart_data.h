#ifndef BARTMACHINE_DATA_H
#define BARTMACHINE_DATA_H

#include "bart_core.h"

namespace bart {

inline bool is_missing(double x) { return std::isnan(x); }

// The predictors of the training data (column-major, missing values are NaN), each also as the rank of every value
// among the column's sorted distinct values, so that the candidate split values of a node can be tabulated without
// comparing doubles. Never changed after construction, so all chains (and all models on the same predictors) share one.
class Predictors {
 public:
  // The columns are sorted on up to num_threads threads
  Predictors(const std::vector<double>& x, int n, int p, int num_threads = 1);
  // The same for building a model only: the values are read from x and not kept, so column() and deriving others from these are not possible
  static Predictors without_values(const double* x, int n, int p, int num_threads);
  // Some records (in this order) and some columns of others, whose ranks are derived from theirs instead of sorting again
  Predictors(const Predictors& from, const std::vector<int>& rows, const std::vector<int>& columns);
  // Others with the records of some columns reordered: record i gets the values of record order[i]. The other columns are shared, not copied
  static Predictors reordered(const Predictors& from, const std::vector<int>& columns, const std::vector<int>& order);

  int n() const { return n_; }
  int p() const { return p_; }
  const double* column(int j) const { return columns_[j]->x.data(); }
  // The rank of each record's value; a missing value has the largest code. The ranks are kept in 2 bytes each if they fit,
  // which they nearly always do, else in 4: with_codes calls f with a pointer to the one or the other.
  static constexpr int MISSING_CODE = -1;  // converted to the unsigned type of the codes
  template <class F>
  auto with_codes(int j, F f) const {
    const Column& c = *columns_[j];
    return c.wide_codes.empty() ? f(c.codes.data()) : f(c.wide_codes.data());
  }
  // the largest rank whose value is at most the given one (-1: none)
  int last_rank_at_most(int j, double value) const;
  double distinct_value(int j, int rank) const { return columns_[j]->distinct[rank]; }
  int max_distinct() const { return max_distinct_; }
  int num_distinct(int j) const { return static_cast<int>(columns_[j]->distinct.size()); }
  // true if column j has n distinct non-missing values, so that it can split any two records
  bool no_ties(int j) const { return num_distinct(j) == n_; }
  bool any_without_ties() const { return any_without_ties_; }
  // the smallest non-missing value of column j, and the width of its non-missing range
  double min(int j) const { return num_distinct(j) > 0 ? columns_[j]->distinct.front() : INF; }
  double range(int j) const { return num_distinct(j) > 1 ? columns_[j]->distinct.back() - columns_[j]->distinct.front() : 0; }

 private:
  struct Column {
    std::vector<double> x;                  // empty if the values are not kept
    std::vector<std::uint16_t> codes;       // one of the two is empty
    std::vector<std::uint32_t> wide_codes;
    std::vector<double> distinct;           // ascending
  };
  static constexpr int MOST_NARROW = std::numeric_limits<std::uint16_t>::max() - 1;  // two codes are left free: one for a missing value, one so that partition can add 1
  Predictors(int n, int p);
  void code_values(const double* x, bool keep_values, int num_threads);
  void summarize();  // what follows from the distinct values of all columns
  int n_, p_;
  std::vector<std::shared_ptr<const Column>> columns_;
  int max_distinct_ = 1;
  bool any_without_ties_ = false;
};

// Only the values of predictors: n rows of p columns in memory that something else owns, one after the other or each in its place
struct Columns {
  Columns(const double* x, int n, int p) : x(x), n(n), p(p) {}
  Columns(const Predictors& from) : from(&from), n(from.n()), p(from.p()) {}
  const double* column(int j) const { return from != nullptr ? from->column(j) : x + static_cast<std::size_t>(j) * n; }
  const double* x = nullptr;
  const Predictors* from = nullptr;
  int n, p;
};

// The candidate split values of a node for a predictor are the distinct non-missing values of the node's records in
// order of first appearance, scanning the records from last to first, without the largest. This tabulates them
// with a reusable array of marks; one instance per chain.
class SplitTabulator {
 public:
  explicit SplitTabulator(const Predictors& x);

  struct Count {
    int num_distinct = 0;  // distinct non-missing values
    int max_pos = -1;      // the position of the largest of them in order of appearance
    int num_candidates() const { return num_distinct == 0 ? 0 : num_distinct - 1; }
  };

  // Counts the candidates
  Count count(const std::vector<int>& records, int j);
  // The same for a predictor without ties, whose values all count: only the place of the largest is looked up
  Count count_without_ties(const std::vector<int>& records, int j) const;
  // Counts them and remembers them for candidate()
  Count tabulate(const std::vector<int>& records, int j);
  // The rank of a candidate
  int candidate(int index) const { return tabulated_[index]; }
  // Finds the rank of one candidate of a node whose count is known, without tabulating
  int find_candidate(const std::vector<int>& records, int j, const Count& c, int index);

 private:
  void next_mark();
  template <class Code, class Found>
  Count scan(const std::vector<int>& records, const Code* codes, int most, Found found);
  const Predictors& x_;
  std::vector<int> marks_;
  int mark_ = 0;
  std::vector<int> tabulated_;
};

}  // namespace bart

#endif
