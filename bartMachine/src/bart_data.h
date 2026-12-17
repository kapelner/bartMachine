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
  Predictors(std::vector<double> x, int n, int p);

  int n() const { return n_; }
  int p() const { return p_; }
  const double* column(int j) const { return x_.data() + static_cast<std::size_t>(j) * n_; }
  // The rank of each record's value; a missing value has the largest code. The ranks are kept in 2 bytes each if they fit,
  // which they nearly always do, else in 4: with_codes calls f with a pointer to the one or the other.
  static constexpr int MISSING_CODE = -1;  // converted to the unsigned type of the codes
  template <class F>
  auto with_codes(int j, F f) const {
    const std::size_t at = static_cast<std::size_t>(j) * n_;
    return wide_codes_.empty() ? f(codes_.data() + at) : f(wide_codes_.data() + at);
  }
  // the largest rank whose value is at most the given one (-1: none)
  int last_rank_at_most(int j, double value) const;
  double distinct_value(int j, int rank) const { return distinct_[j][rank]; }
  int rank_of(int j, double distinct_value) const;
  int max_distinct() const { return max_distinct_; }
  // true if column j has n distinct non-missing values, so that it can split any two records
  bool no_ties(int j) const { return no_ties_[j] != 0; }
  bool any_without_ties() const { return any_without_ties_; }
  // the smallest non-missing value of column j, and the width of its non-missing range
  double min(int j) const { return min_[j]; }
  double range(int j) const { return range_[j]; }

 private:
  int n_, p_;
  std::vector<double> x_;
  std::vector<std::uint16_t> codes_;       // one of the two is empty
  std::vector<std::uint32_t> wide_codes_;
  std::vector<std::vector<double>> distinct_;
  std::vector<char> no_ties_;
  std::vector<double> min_, range_;
  int max_distinct_ = 1;
  bool any_without_ties_ = false;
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
  // Counts them and remembers them for candidate()
  Count tabulate(const std::vector<int>& records, int j);
  // The rank of a candidate
  int candidate(int index) const { return tabulated_[index]; }
  // Finds the rank of one candidate of a node whose count is known, without tabulating
  int find_candidate(const std::vector<int>& records, int j, const Count& c, int index);

 private:
  void next_mark();
  template <class Code, class Found>
  Count scan(const std::vector<int>& records, const Code* codes, Found found);
  const Predictors& x_;
  std::vector<int> marks_;
  int mark_ = 0;
  std::vector<int> tabulated_;
};

}  // namespace bart

#endif
