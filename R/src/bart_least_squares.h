#ifndef BARTMACHINE_LEAST_SQUARES_H
#define BARTMACHINE_LEAST_SQUARES_H

#include "bart_core.h"

#include "bart_data.h"

namespace bart {

// The regression of a response on the predictors and an intercept, as R's lm computes it: a Householder QR decomposition of the design, skipping the
// columns that are combinations of those before them. The design is factored once and then used for any number of responses, at a cost of
// O(n p) each instead of O(n p^2). Records with a missing predictor are left out or, if impute, get the column's mean.
class LeastSquares {
 public:
  // without: predictors that the design leaves out, to be given to residual_squares_with
  LeastSquares(const Columns& x, bool impute, const std::vector<int>& without = {}, int num_threads = 1);

  // the records in the design, ascending
  const std::vector<int>& rows() const { return rows_; }
  // the number of columns of the design that the regression keeps, the intercept included
  int design_rank() const { return rank(blocks_); }
  // What the regression leaves unexplained of y (a value per record of the predictors), for every row
  std::vector<double> residuals(const std::vector<double>& y) const;
  // The sum of their squares
  double residual_squares(const std::vector<double>& y) const;
  // The leverages h_i, the diagonal of the hat matrix, for every row: the sums of squares of the rows of Q's first design_rank() columns.
  // Costs O(n p^2).
  std::vector<double> leverages() const;
  // The same with more columns in the design: predictors of x, which has the records of the first one but perhaps other values in these columns (no
  // value may be missing there unless impute). Costs O(n p) for each of them. with_rank, if given, becomes the design_rank() of the larger design.
  double residual_squares_with(const Columns& x, const std::vector<int>& columns, const std::vector<double>& y, int* with_rank = nullptr) const;

 private:
  // Reflections I - 2 v v' / (v' v), one after the other, as one matrix I - V T V' (Schreiber & Van Loan 1989). Applied to several columns at once,
  // it goes over memory once for all of them.
  struct Block {
    int from;               // it leaves the rows before this one alone
    int num = 0;            // of reflections
    std::vector<double> v;  // column by column, for rows from, from + 1, ...; reflection k is 0 in the first k
    std::vector<double> t;  // num x num, by column, upper triangular
  };
  // Applies the reflections of the block to columns of m rows, in their order or (back) from the last to the first
  static void apply(const Block& block, const std::vector<double*>& columns, int m, bool back = false);
  // Goes on with the decomposition: these columns, which have all the reflections of `blocks` already, give the next block. Columns that are combinations
  // of those before them give no reflection
  static Block next_block(const std::vector<double*>& columns, int from, int m);
  // The reflections for columns of x after those of the given blocks, added to more
  void add(const Columns& x, const std::vector<int>& columns, int num_threads, std::vector<Block>& more) const;
  static int rank(const std::vector<Block>& blocks);
  // The squares of what the blocks and then `more` leave of y
  double squares_without(const std::vector<double>& y, const std::vector<Block>& more) const;
  std::vector<double> column_of(const Columns& x, int j) const;
  std::vector<double> response(const std::vector<double>& y) const;
  int n_;  // the records of the predictors
  std::vector<int> rows_;
  std::vector<Block> blocks_;
  bool impute_;
};

}  // namespace bart

#endif
