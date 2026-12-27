#ifndef BARTMACHINE_HETEROSKEDASTICITY_H
#define BARTMACHINE_HETEROSKEDASTICITY_H

#include "bart_core.h"

#include "bart_data.h"

namespace bart {

// A score test of constant noise variance (R's heteroskedasticity_test): n R^2 of the least-squares regression of the squared residuals
// on the columns of z and an intercept, chi-squared under constant variance with as many degrees of freedom as the columns the
// regression keeps (Koenker's studentized form of the Breusch-Pagan test, robust to non-normal errors). With z the fitted values and
// their squares it is the special form of White's test. Records with a missing value in z or a missing residual are left out.
struct ScoreTest {
  double statistic = NaN;  // n R^2
  int df = 0;              // the columns of z that the regression keeps
  double p_value = NaN;    // P(chi^2_df > statistic)
  double r_squared = NaN;
  int n = 0;               // the records used
};

ScoreTest heteroskedasticity_score_test(const Columns& z, const std::vector<double>& residuals, int num_threads = 1);

// White's special form: z = (fitted, fitted^2)
ScoreTest white_special_test(const std::vector<double>& fitted, const std::vector<double>& residuals);

}  // namespace bart

#endif
