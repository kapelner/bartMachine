#include "bart_core.h"
#include "bart_math.h"

#include "bart_elementary.h"
#include "bart_kernels.h"

#include <algorithm>
#include <array>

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

// The lower tail of the standard normal distribution for any x but NaN: the rational approximations of Cody 1969 (bart_elementary.h), one for the
// centre and one each for the middle and the far part of a tail. cdf_of (bart_kernels_vector.h) does the same with vectors.
double normal_lower_tail(double x) {
  const double y = std::fabs(x);
  if (y <= NORMAL_UPPER_QUARTILE) {
    // Below 1.11e-16 the constant terms alone would do. The polynomials need no branch for that: their other terms are far below half a unit in
    // the last place of the constant ones there, so the sums are the constant terms exactly.
    const double z = x * x;
    return 0.5 + (x * horner(CODY_A, z)) / horner(CODY_B, z);
  }
  if (y > 50) {
    return x > 0 ? 1 : 0;
  }
  double ratio;  // of the tail's area to exp(-y^2 / 2)
  if (y <= SQRT_32) {
    ratio = horner(CODY_C, y) / horner(CODY_D, y);
  } else {
    const double z = 1 / (x * x);
    ratio = (ONE_OVER_SQRT_2PI - (z * horner(CODY_P, z)) / horner(CODY_Q, z)) / y;
  }
  // y^2 = h^2 + (y - h) (y + h), where h^2 and y - h are exact as h is y cut down to a multiple of 1/16
  const double h = static_cast<int>(y * 16) / 16.0;
  const double area = portable_exp(-h * h / 2) * portable_exp(-(y - h) * (y + h) / 2) * ratio;
  return x > 0 ? 1 - area : area;
}

}  // namespace

double normal_cdf(double x) {
  if (std::isnan(x)) {
    return NaN;
  }
  const double p = normal_lower_tail(x);
  if (p < 1e-14) {
    return 1e-14;
  }
  if (p > 1 - 1e-14) {
    return 1 - 1e-14;
  }
  return p;
}

double normal_cdf_unclamped(double x) {
  if (std::isnan(x)) {
    return NaN;
  }
  if (std::isinf(x)) {
    return x > 0 ? 1 : 0;
  }
  return normal_lower_tail(x);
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
    const double q = std::sqrt(-2 * portable_log(p));
    return (((((C[0] * q + C[1]) * q + C[2]) * q + C[3]) * q + C[4]) * q + C[5]) /
           ((((D[0] * q + D[1]) * q + D[2]) * q + D[3]) * q + 1);
  }
  if (p > 1 - 0.02425) {
    const double q = std::sqrt(-2 * portable_log(1 - p));
    return -(((((C[0] * q + C[1]) * q + C[2]) * q + C[3]) * q + C[4]) * q + C[5]) /
           ((((D[0] * q + D[1]) * q + D[2]) * q + D[3]) * q + 1);
  }
  const double q = p - 0.5;
  const double r = q * q;
  return (((((A[0] * r + A[1]) * r + A[2]) * r + A[3]) * r + A[4]) * r + A[5]) * q /
         (((((B[0] * r + B[1]) * r + B[2]) * r + B[3]) * r + B[4]) * r + 1);
}

double normal_quantile_exact(double p) {
  if (!(p > 0 && p < 1)) {
    return p == 0 ? -INF : p == 1 ? INF : NaN;
  }
  const double tail = std::min(p, 1 - p);  // the lower one, where the distribution function has its full precision
  double x = normal_quantile(std::max(tail, 1e-300));
  // one step of Halley's method, which triples the number of correct digits: from a relative error of 1e-9 to one below that of a double
  const double error = (normal_lower_tail(x) - tail) * std::sqrt(2 * 3.14159265358979323846) * portable_exp(x * x / 2);
  x -= error / (1 + x * error / 2);
  return p <= 0.5 ? x : -x;
}

// Written from textbook formulas (Abramowitz and Stegun, below A&S) for bartMachine 1.4.5, not ported from another implementation.
namespace {

const double EULER_GAMMA = 0.577215664901532860606512090082;

// zeta(k) - 1 for k = 2, ..., 63: the first terms of the sum and the Euler-Maclaurin formula for the rest. An array, as nothing destroys
// it: a model that is built in the background may still use it when the program ends
std::array<double, 64> zeta_minus_one() {
  const int num_terms = 20;
  const double bernoulli_over_factorial[] = {1.0 / 12, -1.0 / 720, 1.0 / 30240, -1.0 / 1209600, 1.0 / 47900160};
  std::array<double, 64> out = {};
  for (int k = 2; k < 64; k++) {
    double sum = portable_pow(num_terms, 1 - k) / (k - 1) + 0.5 * portable_pow(num_terms, -k);
    double rising = k;
    for (int j = 0; j < 5; j++) {
      sum += bernoulli_over_factorial[j] * rising * portable_pow(num_terms, -k - 2 * j - 1);
      rising *= (k + 2.0 * j + 1) * (k + 2.0 * j + 2);
    }
    for (int n = num_terms - 1; n >= 2; n--) {
      sum += portable_pow(n, -k);
    }
    out[k] = sum;
  }
  return out;
}

}  // namespace

// log Gamma(x) for x > 0: Stirling's series (A&S 6.1.40) for x >= 15, otherwise the recurrence to [0.5, 1.5] and the power series
// there (A&S 6.1.33), which keeps its precision at the zeros 1 and 2. (std::lgamma writes to a global variable.)
double log_gamma(double x) {
  if (x >= 15) {
    const double coefficients[] = {1.0 / 12, -1.0 / 360, 1.0 / 1260, -1.0 / 1680, 1.0 / 1188, -691.0 / 360360, 1.0 / 156, -3617.0 / 122400};
    const double inv = 1 / x;
    double series = 0;
    for (int k = 7; k >= 0; k--) {
      series = series * inv * inv + coefficients[k];
    }
    return (x - 0.5) * portable_log(x) - x + 0.918938533204672741780329736406 + series * inv;
  }
  double shift = 0;
  if (x > 1.5) {
    double product = 1;
    while (x > 1.5) {
      x -= 1;
      product *= x;
    }
    shift = portable_log(product);
  } else if (x < 0.5) {
    shift = -portable_log(x);
    x += 1;
  }
  static const std::array<double, 64> zeta = zeta_minus_one();
  const double z = x - 1;
  double sum = 0, power = z * z;
  for (int k = 2; k < 64; k++) {
    const double term = zeta[k] * power / k;
    sum += k % 2 == 0 ? term : -term;
    if (std::fabs(term) < 1e-18 * std::max(std::fabs(sum), 1e-300)) {
      break;
    }
    power *= z;
  }
  return shift - portable_log1p(z) + z * (1 - EULER_GAMMA) + sum;
}

// Both by the asymptotic series (A&S 6.3.18 and 6.4.12) at x + 0, 1, ..., from 12 on, and the recurrences down to x
double digamma(double x) {
  double shift = 0;
  while (x < 12) {
    shift += 1 / x;
    x += 1;
  }
  const double w = 1 / (x * x);
  const double series = w * (1.0 / 12 - w * (1.0 / 120 - w * (1.0 / 252 - w * (1.0 / 240 - w * (1.0 / 132 - w * (691.0 / 32760 - w / 12))))));
  return portable_log(x) - 0.5 / x - series - shift;
}

double trigamma(double x) {
  double shift = 0;
  while (x < 12) {
    shift += 1 / (x * x);
    x += 1;
  }
  const double w = 1 / (x * x);
  const double series = w * (1.0 / 6 - w * (1.0 / 30 - w * (1.0 / 42 - w * (1.0 / 30 - w * (5.0 / 66 - w * (691.0 / 2730 - w * 7 / 6))))));
  return (1 + series) / x + 0.5 * w + shift;
}

// The continued fraction of A&S 26.5.8 by Lentz's method, which converges fast for x < (a + 1) / (a + b + 2); else from the other side
double beta_cdf(double x, double a, double b) {
  if (!(x > 0)) {
    return 0;
  }
  if (!(x < 1)) {
    return 1;
  }
  const bool swapped = x > (a + 1) / (a + b + 2);
  if (swapped) {
    std::swap(a, b);
  }
  const double y = swapped ? 1 - x : x;
  const double ln_front = log_gamma(a + b) - log_gamma(a) - log_gamma(b) + a * (swapped ? portable_log1p(-x) : portable_log(x)) +
                          b * (swapped ? portable_log(x) : portable_log1p(-x));
  const double tiny = 1e-300;
  double c = 1, d = 1 - (a + b) * y / (a + 1);
  d = 1 / (std::fabs(d) < tiny ? tiny : d);
  double fraction = d;
  for (int m = 1; m < 100000; m++) {
    const double even = m * (b - m) * y / ((a + 2 * m - 1) * (a + 2 * m)), odd = -(a + m) * (a + b + m) * y / ((a + 2 * m) * (a + 2 * m + 1));
    double change = 1;
    for (const double term : {even, odd}) {
      d = 1 + term * d;
      d = 1 / (std::fabs(d) < tiny ? tiny : d);
      c = 1 + term / c;
      c = std::fabs(c) < tiny ? tiny : c;
      change = d * c;
      fraction *= change;
    }
    if (std::fabs(change - 1) < 1e-15) {
      break;
    }
  }
  const double p = std::min(1.0, portable_exp(ln_front) * fraction / a);
  return swapped ? 1 - p : p;
}

// chi^2_nu is twice a Gamma(a = nu / 2), so log P(a, e^t) = log p is solved for t by Newton's method. P is the regularized lower
// incomplete gamma function; its logarithm is increasing and concave in t, so the method converges from any start.
double chisq_quantile(double p, double nu) {
  if (!(p >= 0 && p <= 1) || !(nu > 0) || std::isinf(nu)) {
    return NaN;
  }
  if (p == 0 || p == 1) {
    return p == 0 ? 0 : INF;
  }
  const double a = nu / 2, log_p = portable_log(p), log_gamma_a = log_gamma(a), log_gamma_a1 = log_gamma(a + 1);
  double t;
  if (a < 1) {
    t = std::min((log_p + log_gamma_a1) / a, portable_log(a + 1) + 2);  // P(a, y) is about y^a / Gamma(a + 1) for small y
  } else {
    const double c = 2 / (9 * nu), root = 1 - c + normal_quantile(p) * std::sqrt(c);  // Wilson and Hilferty's approximation
    t = portable_log((root > 0 ? nu * root * root * root : nu * 1e-3) / 2);
  }
  for (int step = 0; step < 200; step++) {
    const double y = portable_exp(t), log_density = a * t - y - log_gamma_a;  // of t
    double log_cdf;
    if (y < a + 1) {  // the power series, A&S 6.5.29
      double term = 1, sum = 1;
      for (int n = 1; n < 100000 && !(term < sum * 1e-17); n++) {
        term *= y / (a + n);
        sum += term;
      }
      log_cdf = a * t - y - log_gamma_a1 + portable_log(sum);
    } else {  // the continued fraction of the upper tail, A&S 6.5.31, by Lentz's method
      const double tiny = 1e-300;
      double b = y + 1 - a, c = 1 / tiny, d = 1 / b, fraction = d;
      for (int i = 1; i < 100000; i++) {
        const double an = -i * (i - a);
        b += 2;
        d = an * d + b;
        d = 1 / (std::fabs(d) < tiny ? tiny : d);
        c = b + an / c;
        c = std::fabs(c) < tiny ? tiny : c;
        fraction *= d * c;
        if (std::fabs(d * c - 1) < 1e-16) {
          break;
        }
      }
      log_cdf = portable_log1p(-portable_exp(log_density) * fraction);
    }
    const double slope = portable_exp(log_density - log_cdf);
    if (log_cdf == log_p || !(slope > 0)) {
      break;
    }
    const double change = (log_cdf - log_p) / slope;
    t -= change;
    if (std::fabs(change) <= 2e-16 * std::max(1.0, std::fabs(t))) {
      break;
    }
  }
  return 2 * portable_exp(t);
}

// Q(a, y) = 1 - P(a, y) with a = nu / 2 and y = x / 2, the regularized upper incomplete gamma function: below y = a + 1 as 1 - P by
// the power series (A&S 6.5.29), where Q is not small; above it by the continued fraction of Q itself (A&S 6.5.31, Lentz's method), so
// that small p-values keep their relative precision. The same series and fraction as chisq_quantile.
double chisq_upper_tail(double x, double nu) {
  if (!(nu > 0) || std::isinf(nu) || std::isnan(x)) {
    return NaN;
  }
  if (x <= 0) {
    return 1;
  }
  if (std::isinf(x)) {
    return 0;
  }
  const double a = nu / 2, y = x / 2, t = portable_log(y);
  if (y < a + 1) {
    double term = 1, sum = 1;
    for (int n = 1; n < 100000 && !(term < sum * 1e-17); n++) {
      term *= y / (a + n);
      sum += term;
    }
    const double cdf = portable_exp(a * t - y - log_gamma(a + 1) + portable_log(sum));
    return std::max(0.0, 1 - cdf);
  }
  const double tiny = 1e-300;
  double b = y + 1 - a, c = 1 / tiny, d = 1 / b, fraction = d;
  for (int i = 1; i < 100000; i++) {
    const double an = -i * (i - a);
    b += 2;
    d = an * d + b;
    d = 1 / (std::fabs(d) < tiny ? tiny : d);
    c = b + an / c;
    c = std::fabs(c) < tiny ? tiny : c;
    fraction *= d * c;
    if (std::fabs(d * c - 1) < 1e-16) {
      break;
    }
  }
  return portable_exp(a * t - y - log_gamma(a)) * fraction;
}

double double_double_divide(double hi, double lo, double d) {
  const double s = hi + lo;
  const double e = two_sum_error(hi, lo, s);
  const double q = s / d;
  const double r = exact_fma(-q, d, s) + e;
  return q + r / d;
}

namespace {

// The quantile at the place h (from 1 on, perhaps between two ranks) of n numbers, of which values has those with the ranks first + 1, ..., first + num
double quantile_at(double* values, int first, int num, double h) {
  const int hf = static_cast<int>(std::floor(h));
  double* at = values + (hf - 1 - first);
  std::nth_element(values, at, values + num);
  const double x0 = *at;
  if (h == hf) {
    return x0;
  }
  const double x1 = *std::min_element(at + 1, values + num);
  return x0 + (h - hf) * (x1 - x0);
}

}  // namespace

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
  return quantile_at(values.data(), 0, n, (n - 1) * p + 1);
}

std::pair<double, double> central_quantiles(std::vector<double>& values, double p, std::vector<double>& buffer) {
  const int n = static_cast<int>(values.size());
  const double q = 1 - p;
  if (n >= 256 && p > 0 && p <= 0.125) {
    // The numbers below and above thresholds that a sample says are a bit inside of the two quantiles, in one pass without branches. Where they
    // include the quantiles, which is nearly always, only these few are searched.
    const int SAMPLE = 64;
    double sample[SAMPLE];
    for (int i = 0; i < SAMPLE; i++) {
      sample[i] = values[static_cast<std::size_t>(i) * n / SAMPLE];
    }
    std::sort(sample, sample + SAMPLE);
    const int inside = static_cast<int>(SAMPLE * p + 3 * std::sqrt(SAMPLE * p * q) + 1);
    const double low = sample[inside], high = sample[SAMPLE - 1 - inside];
    buffer.resize(static_cast<std::size_t>(2) * n);
    double *below = buffer.data(), *above = below + n;
    int num_below = 0, num_above = 0;
    for (const double v : values) {
      below[num_below] = v;
      num_below += v <= low ? 1 : 0;
      above[num_above] = v;
      num_above += v >= high ? 1 : 0;
    }
    const double h_low = (n - 1) * p + 1, h_high = (n - 1) * q + 1;
    if (num_below > h_low && h_high >= n - num_above + 1) {
      return {quantile_at(below, 0, num_below, h_low), quantile_at(above, n - num_above, num_above, h_high)};
    }
  }
  const double lower = quantile_type7(values, p);
  return {lower, quantile_type7(values, q)};
}

}  // namespace bart
