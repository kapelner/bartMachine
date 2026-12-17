#include "bart_core.h"
#include "bart_math.h"

#include "bart_kernels.h"

#include <algorithm>

namespace bart {

double sample_variance(const double* x, int n) {
  const double mean = kernels().sum(x, n) / n;
  std::vector<double> dev(n);
  for (int i = 0; i < n; i++) {
    dev[i] = x[i] - mean;
  }
  return kernels().sum_of_squares(dev.data(), n) / (static_cast<double>(n) - 1);
}

namespace {

const double CODY_A[] = {2.2352520354606839287, 161.02823106855587881, 1067.6894854603709582, 18154.981253343561249,
                         0.065682337918207449113};
const double CODY_B[] = {47.20258190468824187, 976.09855173777669322, 10260.932208618978205, 45507.789335026729956};
const double CODY_C[] = {0.39894151208813466764, 8.8831497943883759412, 93.506656132177855979, 597.27027639480026226,
                         2494.5375852903726711,  6848.1904505362823326, 11602.651437647350124, 9842.7148383839780218,
                         1.0765576773720192317e-8};
const double CODY_D[] = {22.266688044328115691, 235.38790178262499861, 1519.377599407554805,  6485.558298266760755,
                         18615.571640885098091, 34900.952721145977266, 38912.003286093271411, 19685.429676859990727};
const double CODY_P[] = {0.21589853405795699,     0.1274011611602473639,  0.022235277870649807,
                         0.001421619193227893466, 2.9112874951168792e-5,  0.02307344176494017303};
const double CODY_Q[] = {1.28426009614491121, 0.468238212480865118, 0.0659881378689285515, 0.00378239633202758244,
                         7.29751555083966205e-5};
const double SQRT_32 = 5.656854249492380195206754896838;
const double ONE_OVER_SQRT_2PI = 0.398942280401432677939946059934;

double pnorm_cody(double x) {
  const double y = std::fabs(x);
  double xsq, xnum, xden, temp;
  if (y <= 0.67448975) {
    xnum = xden = 0;
    if (y > 1.11e-16) {
      xsq = x * x;
      xnum = CODY_A[4] * xsq;
      xden = xsq;
      for (int i = 0; i < 3; i++) {
        xnum = (xnum + CODY_A[i]) * xsq;
        xden = (xden + CODY_B[i]) * xsq;
      }
    }
    temp = x * (xnum + CODY_A[3]) / (xden + CODY_B[3]);
    return 0.5 + temp;
  }
  double head;
  if (y <= SQRT_32) {
    xnum = CODY_C[8] * y;
    xden = y;
    for (int i = 0; i < 7; i++) {
      xnum = (xnum + CODY_C[i]) * y;
      xden = (xden + CODY_D[i]) * y;
    }
    temp = (xnum + CODY_C[7]) / (xden + CODY_D[7]);
  } else {
    if (y > 50) {  // the probability is exactly 0 or 1 long before
      return x > 0 ? 1 : 0;
    }
    xsq = 1.0 / (x * x);
    xnum = CODY_P[5] * xsq;
    xden = xsq;
    for (int i = 0; i < 4; i++) {
      xnum = (xnum + CODY_P[i]) * xsq;
      xden = (xden + CODY_Q[i]) * xsq;
    }
    temp = xsq * (xnum + CODY_P[4]) / (xden + CODY_Q[4]);
    temp = (ONE_OVER_SQRT_2PI - temp) / y;
  }
  head = std::trunc(y * 16) / 16.0;
  const double del = (y - head) * (y + head);
  const double cum = std::exp(-head * head * 0.5) * std::exp(-del * 0.5) * temp;
  return x > 0 ? 1 - cum : cum;
}

}  // namespace

double normal_cdf(double x) {
  if (std::isnan(x)) {
    return NaN;
  }
  const double p = pnorm_cody(x);
  if (p < 1e-14) {
    return 1e-14;
  }
  if (p > 1 - 1e-14) {
    return 1 - 1e-14;
  }
  return p;
}

double normal_quantile(double p) {
  static const double A[] = {-3.969683028665376e+01, 2.209460984245205e+02, -2.759285104469687e+02,
                             1.383577518672690e+02,  -3.066479806614716e+01, 2.506628277459239e+00};
  static const double B[] = {-5.447609879822406e+01, 1.615858368580409e+02, -1.556989798598866e+02,
                             6.680131188771972e+01,  -1.328068155288572e+01};
  static const double C[] = {-7.784894002430293e-03, -3.223964580411365e-01, -2.400758277161838e+00,
                             -2.549732539343734e+00, 4.374664141464968e+00,  2.938163982698783e+00};
  static const double D[] = {7.784695709041462e-03, 3.224671290700398e-01, 2.445134137142996e+00,
                             3.754408661907416e+00};
  if (p == 0) {
    p = 1e-14;
  }
  if (p == 1) {
    p = 1 - 1e-14;
  }
  if (!(p > 0 && p < 1)) {
    return NaN;
  }
  if (p < 0.02425) {
    const double q = std::sqrt(-2 * std::log(p));
    return (((((C[0] * q + C[1]) * q + C[2]) * q + C[3]) * q + C[4]) * q + C[5]) /
           ((((D[0] * q + D[1]) * q + D[2]) * q + D[3]) * q + 1);
  }
  if (p > 1 - 0.02425) {
    const double q = std::sqrt(-2 * std::log(1 - p));
    return -(((((C[0] * q + C[1]) * q + C[2]) * q + C[3]) * q + C[4]) * q + C[5]) /
           ((((D[0] * q + D[1]) * q + D[2]) * q + D[3]) * q + 1);
  }
  const double q = p - 0.5;
  const double r = q * q;
  return (((((A[0] * r + A[1]) * r + A[2]) * r + A[3]) * r + A[4]) * r + A[5]) * q /
         (((((B[0] * r + B[1]) * r + B[2]) * r + B[3]) * r + B[4]) * r + 1);
}

double double_double_divide(double hi, double lo, double d) {
  const double s = hi + lo;
  const double e = two_sum_error(hi, lo, s);
  const double q = s / d;
  const double r = std::fma(-q, d, s) + e;
  return q + r / d;
}

double quantile_type7(std::vector<double>& values, double p) {
  const int n = static_cast<int>(values.size());
  if (n == 0) {
    return NaN;
  }
  if (p <= 0) {
    return *std::min_element(values.begin(), values.end());
  }
  if (p >= 1) {
    return *std::max_element(values.begin(), values.end());
  }
  const double h = (n - 1) * p + 1;
  const int hf = static_cast<int>(std::floor(h));
  std::nth_element(values.begin(), values.begin() + (hf - 1), values.end());
  const double x0 = values[hf - 1];
  if (h == hf) {
    return x0;
  }
  const double x1 = *std::min_element(values.begin() + hf, values.end());
  return x0 + (h - hf) * (x1 - x0);
}

}  // namespace bart
