#include "bart_core.h"
#include "bart_heteroskedasticity.h"

#include "bart_least_squares.h"
#include "bart_math.h"

#include <algorithm>
#include <stdexcept>

namespace bart {

ScoreTest heteroskedasticity_score_test(const Columns& z, const std::vector<double>& residuals, int num_threads) {
  const int n = z.n;
  if (static_cast<int>(residuals.size()) != n) {
    throw std::invalid_argument("there must be one residual per row");
  }
  if (z.p < 1) {
    throw std::invalid_argument("the regression of the squared residuals needs at least one column");
  }
  // the columns of z, with the rows of a missing residual made missing too, so that the regression leaves them out
  std::vector<double> values(static_cast<std::size_t>(n) * z.p);
  for (int j = 0; j < z.p; j++) {
    const double* col = z.column(j);
    for (int i = 0; i < n; i++) {
      values[static_cast<std::size_t>(j) * n + i] = is_missing(residuals[i]) ? NaN : col[i];
    }
  }
  const Columns design(values.data(), n, z.p);
  const LeastSquares ls(design, false, {}, num_threads);
  std::vector<double> squares(n);
  for (int i = 0; i < n; i++) {
    squares[i] = residuals[i] * residuals[i];
  }
  ScoreTest out;
  const std::vector<int>& rows = ls.rows();
  out.n = static_cast<int>(rows.size());
  out.df = ls.design_rank() - 1;
  if (out.n <= out.df + 1 || out.df < 1) {
    return out;  // nothing to test: NaN
  }
  double mean = 0;
  for (int i : rows) {
    mean += squares[i];
  }
  mean /= out.n;
  double total = 0;
  for (int i : rows) {
    const double d = squares[i] - mean;
    total += d * d;
  }
  if (!(total > 0)) {
    return out;  // the squared residuals are all equal
  }
  const double unexplained = ls.residual_squares(squares);
  out.r_squared = std::max(0.0, 1 - unexplained / total);
  out.statistic = out.n * out.r_squared;
  out.p_value = chisq_upper_tail(out.statistic, out.df);
  return out;
}

ScoreTest white_special_test(const std::vector<double>& fitted, const std::vector<double>& residuals) {
  const int n = static_cast<int>(fitted.size());
  std::vector<double> values(2 * static_cast<std::size_t>(n));
  for (int i = 0; i < n; i++) {
    values[i] = fitted[i];
    values[static_cast<std::size_t>(n) + i] = fitted[i] * fitted[i];
  }
  return heteroskedasticity_score_test(Columns(values.data(), n, 2), residuals, 1);
}

}  // namespace bart
