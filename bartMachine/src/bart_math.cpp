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

double normal_quantile_exact(double p) {
  if (!(p > 0 && p < 1)) {
    return p == 0 ? -INF : p == 1 ? INF : NaN;
  }
  const double tail = std::min(p, 1 - p);  // the lower one, where the distribution function has its full precision
  double x = normal_quantile(std::max(tail, 1e-300));
  for (int step = 0; step < 3; step++) {  // Halley's method
    const double error = (0.5 * std::erfc(-x / std::sqrt(2.0)) - tail) * std::sqrt(2 * 3.14159265358979323846) * std::exp(x * x / 2);
    x -= error / (1 + x * error / 2);
  }
  return p <= 0.5 ? x : -x;
}

// Written from textbook formulas (Abramowitz and Stegun, below A&S) for bartMachine 1.4.5, not ported from another implementation.
namespace {

const double EULER_GAMMA = 0.577215664901532860606512090082;

// zeta(k) - 1 for k = 2, ..., 63: the first terms of the sum and the Euler-Maclaurin formula for the rest
std::vector<double> zeta_minus_one() {
  const int num_terms = 20;
  const double bernoulli_over_factorial[] = {1.0 / 12, -1.0 / 720, 1.0 / 30240, -1.0 / 1209600, 1.0 / 47900160};
  std::vector<double> out(64, 0.0);
  for (int k = 2; k < 64; k++) {
    double sum = std::pow(num_terms, 1 - k) / (k - 1) + 0.5 * std::pow(num_terms, -k);
    double rising = k;
    for (int j = 0; j < 5; j++) {
      sum += bernoulli_over_factorial[j] * rising * std::pow(num_terms, -k - 2 * j - 1);
      rising *= (k + 2.0 * j + 1) * (k + 2.0 * j + 2);
    }
    for (int n = num_terms - 1; n >= 2; n--) {
      sum += std::pow(n, -k);
    }
    out[k] = sum;
  }
  return out;
}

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
    return (x - 0.5) * std::log(x) - x + 0.918938533204672741780329736406 + series * inv;
  }
  double shift = 0;
  if (x > 1.5) {
    double product = 1;
    while (x > 1.5) {
      x -= 1;
      product *= x;
    }
    shift = std::log(product);
  } else if (x < 0.5) {
    shift = -std::log(x);
    x += 1;
  }
  static const std::vector<double> zeta = zeta_minus_one();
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
  return shift - std::log1p(z) + z * (1 - EULER_GAMMA) + sum;
}

}  // namespace

// chi^2_nu is twice a Gamma(a = nu / 2), so log P(a, e^t) = log p is solved for t by Newton's method. P is the regularized lower
// incomplete gamma function; its logarithm is increasing and concave in t, so the method converges from any start.
double chisq_quantile(double p, double nu) {
  if (!(p >= 0 && p <= 1) || !(nu > 0) || std::isinf(nu)) {
    return NaN;
  }
  if (p == 0 || p == 1) {
    return p == 0 ? 0 : INF;
  }
  const double a = nu / 2, log_p = std::log(p), log_gamma_a = log_gamma(a), log_gamma_a1 = log_gamma(a + 1);
  double t;
  if (a < 1) {
    t = std::min((log_p + log_gamma_a1) / a, std::log(a + 1) + 2);  // P(a, y) is about y^a / Gamma(a + 1) for small y
  } else {
    const double c = 2 / (9 * nu), root = 1 - c + normal_quantile(p) * std::sqrt(c);  // Wilson and Hilferty's approximation
    t = std::log((root > 0 ? nu * root * root * root : nu * 1e-3) / 2);
  }
  for (int step = 0; step < 200; step++) {
    const double y = std::exp(t), log_density = a * t - y - log_gamma_a;  // of t
    double log_cdf;
    if (y < a + 1) {  // the power series, A&S 6.5.29
      double term = 1, sum = 1;
      for (int n = 1; n < 100000 && !(term < sum * 1e-17); n++) {
        term *= y / (a + n);
        sum += term;
      }
      log_cdf = a * t - y - log_gamma_a1 + std::log(sum);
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
      log_cdf = std::log1p(-std::exp(log_density) * fraction);
    }
    const double slope = std::exp(log_density - log_cdf);
    if (log_cdf == log_p || !(slope > 0)) {
      break;
    }
    const double change = (log_cdf - log_p) / slope;
    t -= change;
    if (std::fabs(change) <= 2e-16 * std::max(1.0, std::fabs(t))) {
      break;
    }
  }
  return 2 * std::exp(t);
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
