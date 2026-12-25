#ifndef BARTMACHINE_MATH_H
#define BARTMACHINE_MATH_H

#include "bart_core.h"

namespace bart {

double sample_variance(const double* x, int n);

// The standard normal lower tail (Cody 1969), clamped to [1e-14, 1 - 1e-14]
double normal_cdf(double x);
// The same without the clamping, down to the underflow near x = -38 (also for infinite x)
double normal_cdf_unclamped(double x);
// Acklam's approximation to the standard normal quantile, with a relative error of about 1e-9 (the sampler uses it)
double normal_quantile(double p);
// The same to the precision of a double
double normal_quantile_exact(double p);

// log Gamma(x) for x > 0
double log_gamma(double x);
// The first and second derivatives of log_gamma, for x > 0
double digamma(double x);
double trigamma(double x);
// The regularized incomplete beta function I_x(a, b) for a, b > 0 and 0 <= x <= 1
double beta_cdf(double x, double a, double b);

// The p quantile of the chi-squared distribution with nu degrees of freedom, also for small nu
double chisq_quantile(double p, double nu);
// The upper tail P(X > x) of the chi-squared distribution with nu degrees of freedom: a p-value, accurate also when it is tiny
double chisq_upper_tail(double x, double nu);

// The rounding error of s = a + b, so that a + b = s + error exactly (Knuth's TwoSum)
inline double two_sum_error(double a, double b, double s) {
  const double b_virtual = s - a;
  return (a - (s - b_virtual)) + (b - b_virtual);
}

// (hi + lo) / d rounded to a double
double double_double_divide(double hi, double lo, double d);

// R's type-7 quantile; reorders the values
double quantile_type7(std::vector<double>& values, double p);
// The same at p and at 1 - p; buffer: for its use
std::pair<double, double> central_quantiles(std::vector<double>& values, double p, std::vector<double>& buffer);

}  // namespace bart

#endif
