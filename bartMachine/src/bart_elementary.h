#ifndef BARTMACHINE_ELEMENTARY_H
#define BARTMACHINE_ELEMENTARY_H

#include "bart_core.h"

#include <cstring>
#include <utility>

namespace bart {

// exp, log and what follows from them. Those of the C libraries differ in the last bit between platforms, and within one library between
// processors (glibc chooses a version with fused multiply-adds at run time), and the engine promises the same results everywhere. These use
// only operations that IEEE 754 fixes, in a fixed order, so they give the same bits wherever the engine runs (tested by cpp_tests/test_elementary.cpp,
// enforced by scripts/check_thread_determinism.py). Their errors are below 1 unit in the last place, close to those of the libraries.

constexpr double LN2_HI = 6.93147180369123816490e-01;  // ln 2 in two parts: k * LN2_HI is exact for |k| < 2^20
constexpr double LN2_LO = 1.90821492927058770002e-10;
constexpr double LN_10 = 2.30258509299404568402;

inline double double_of_bits(std::int64_t bits) {
  double x;
  std::memcpy(&x, &bits, sizeof x);
  return x;
}
inline std::int64_t bits_of_double(double x) {
  std::int64_t bits;
  std::memcpy(&bits, &x, sizeof bits);
  return bits;
}

// exp(x) = 2^k exp(r) with |r| <= ln(2) / 2, and exp(r) by its Taylor polynomial of degree 13, whose remainder is below 4e-18. Without branches, so
// that the kernels do the same with vectors (bart_kernels_vector.h).
constexpr double EXP_LOWEST = -708, EXP_HIGHEST = 709;  // where 2^k stays a normal number
constexpr double EXP_ROUND = 6755399441055744.0;          // 1.5 * 2^52: adding it leaves a whole number in the lowest bits
constexpr double ONE_OVER_LN2 = 1.44269504088896340736;
constexpr double EXP_TAYLOR[] = {1.0 / 6227020800.0, 1.0 / 479001600.0, 1.0 / 39916800.0, 1.0 / 3628800.0, 1.0 / 362880.0, 1.0 / 40320.0,
                                 1.0 / 5040.0,       1.0 / 720.0,       1.0 / 120.0,      1.0 / 24.0,      1.0 / 6.0,      0.5};

inline double exp_in_range(double x) {
  const double shifted = x * ONE_OVER_LN2 + EXP_ROUND;
  const double k = shifted - EXP_ROUND;
  const double hi = x - k * LN2_HI, lo = k * LN2_LO;
  const double r = hi - lo;
  double p = EXP_TAYLOR[0];
  for (int i = 1; i < 12; i++) {
    p = p * r + EXP_TAYLOR[i];
  }
  // 1 + (r + r^2 p), with what rounding took from r
  const double e = 1 + (r + (r * r * p + ((hi - r) - lo)));
  return double_of_bits(bits_of_double(e) + static_cast<std::int64_t>(static_cast<std::uint64_t>(bits_of_double(shifted)) << 52));
}

inline double portable_exp(double x) {
  if (!(x >= EXP_LOWEST && x <= EXP_HIGHEST)) {
    return x < EXP_LOWEST ? (x < -746 ? 0 : exp_in_range(x + 64) * 1.6038108905486378e-28) : x > EXP_HIGHEST ? (x > 709.782712893384 ? INF : exp_in_range(x - 1) * 2.718281828459045) : x;
  }
  return exp_in_range(x);
}

// log(x) = k ln 2 + log(m) with m in [sqrt(1/2), sqrt(2)), and log(m) = 2 atanh(s) with s = (m - 1) / (m + 1), by the series of atanh.
// The two parts of ln 2 (LN2_HI, LN2_LO), the reduction to s and the order in which the parts are added at the end are those of __ieee754_log in
// fdlibm (e_log.c), and the correction in portable_log1p that of its s_log1p.c; the polynomial is another. The same holds for Log in
// bart_kernels_vector.h. The notice of fdlibm:
//
// Copyright (C) 1993 by Sun Microsystems, Inc. All rights reserved.
//
// Developed at SunSoft, a Sun Microsystems, Inc. business.
// Permission to use, copy, modify, and distribute this
// software is freely granted, provided that this notice
// is preserved.
inline double portable_log(double x) {
  if (!(x > 0) || x == INF) {
    return x == 0 ? -INF : x == INF ? INF : NaN;
  }
  int k = 0;
  if (x < std::numeric_limits<double>::min()) {  // subnormal
    x *= 18014398509481984.0;
    k = -54;
  }
  std::int64_t bits = bits_of_double(x);
  // moves the interval of the mantissa from [1, 2) to [sqrt(1/2), sqrt(2))
  const std::int64_t up = (bits & 0xFFFFFFFFFFFFFLL) >= 0x6A09E667F3BCDLL ? 1 : 0;
  k += static_cast<int>(bits >> 52) - 1023 + static_cast<int>(up);
  bits = (bits & 0xFFFFFFFFFFFFFLL) | ((1023 - up) << 52);
  const double f = double_of_bits(bits) - 1;
  const double s = f / (2 + f), z = s * s;
  double p = 2.0 / 23;
  for (int i = 21; i >= 3; i -= 2) {
    p = p * z + 2.0 / i;
  }
  // log(1 + f) = f - f^2 / 2 + s (f^2 / 2 + z p), where the largest term, f, is exact
  const double half_square = 0.5 * f * f;
  return k * LN2_HI - ((half_square - (s * (half_square + z * p) + k * LN2_LO)) - f);
}

inline double portable_log1p(double x) {
  // corrects log(1 + x) for what the sum lost
  const double u = 1 + x;
  return u == 1 ? x : u == INF || !(u > 0) ? portable_log(u) : portable_log(u) - ((u - 1) - x) / u;
}

// Exact for powers of ten, as it is used to count digits
inline double portable_log10(double x) {
  const double v = portable_log(x) / LN_10, whole = std::round(v);
  if (std::fabs(v - whole) < 1e-12 && whole >= 0 && whole <= 22) {
    double power = 1;
    for (int i = 0; i < static_cast<int>(whole); i++) {
      power *= 10;
    }
    return power == x ? whole : v;
  }
  return v;
}

// x^y for x >= 0. Whole exponents up to 1024 by multiplication, so that squares and the like are exact where they can be
inline double portable_pow(double x, double y) {
  const double size = std::fabs(y);
  if (size <= 1024 && size == std::floor(size)) {
    double out = 1, power = x;
    for (int n = static_cast<int>(size); n > 0; n /= 2) {
      if (n % 2 == 1) {
        out *= power;
      }
      power *= power;
    }
    return y < 0 ? 1 / out : out;
  }
  return x == 0 ? (y < 0 ? INF : 0) : portable_exp(y * portable_log(x));
}

// a * b + c rounded once, as std::fma, but without the C library. Where the compiler has no fma instruction, std::fma calls the C library's
// fma, and MinGW-w64's (mingw-w64-crt/math/fma.c, the one R's Rtools links on 64-bit Windows) adds partial products in doubles and misses the
// correctly rounded result by an ulp now and then: that changed the error variances of R's fits on Windows from the first draw on.
// Dekker's exact product and Boldo and Melquiond's addition rounded to odd ("Emulation of FMA and correctly rounded sums: proved algorithms
// using rounding to odd", IEEE Transactions on Computers 57, 2008) give the correctly rounded result wherever the product's error is a
// normal double; outside that range (huge, tiny or non-finite numbers) it is std::fma. Needs contraction off (bart_core.h).
inline double portable_fma(double a, double b, double c) {
  if (a == 0 || b == 0) {
    return a * b + c;  // the product is exact
  }
  const double p = a * b, fa = std::fabs(a), fb = std::fabs(b), fp = std::fabs(p);
  if (!(fa > 0x1p-960 && fa < 0x1p995 && fb > 0x1p-960 && fb < 0x1p995 && fp > 0x1p-900 && fp < 0x1p1000 && std::fabs(c) < 0x1p1000)) {
    return std::fma(a, b, c);
  }
  constexpr double SPLIT = 134217729.0;  // 2^27 + 1: Veltkamp's splitting into two halves of 26 bits
  const double sa = SPLIT * a, a_hi = sa - (sa - a), a_lo = a - a_hi;
  const double sb = SPLIT * b, b_hi = sb - (sb - b), b_lo = b - b_hi;
  const double p_lo = ((a_hi * b_hi - p) + a_hi * b_lo + a_lo * b_hi) + a_lo * b_lo;  // p + p_lo = a * b exactly
  const double t = c + p, tv = t - c, t_lo = (c - (t - tv)) + (p - tv);              // t + t_lo = c + p exactly (TwoSum)
  double v = t_lo + p_lo;
  const double vv = v - t_lo, v_error = (t_lo - (v - vv)) + (p_lo - vv);
  if (v_error != 0 && (bits_of_double(v) & 1) == 0) {
    // rounded to odd: an inexact sum whose last bit is even moves one ulp toward the exact sum
    v = double_of_bits(bits_of_double(v) + ((v_error > 0) == (v > 0) ? 1 : -1));
  }
  return t + v;
}

// std::fma where the compiler makes it the instruction or the C library's is correctly rounded; portable_fma under MinGW-w64 without the
// instruction. Elsewhere the two give the same bits, so results do not change there.
inline double exact_fma(double a, double b, double c) {
#if defined(__MINGW32__) && !defined(__FMA__)
  return portable_fma(a, b, c);
#else
  return std::fma(a, b, c);
#endif
}

// The polynomial with these coefficients, highest power first, by Horner's rule. The fold writes the steps out, without a loop, at every
// optimization level. bart_kernels_vector.h has the same for vectors.
template <std::size_t... I>
inline double horner(const double* coefficients, double x, std::index_sequence<I...>) {
  double p = coefficients[0];
  ((p = p * x + coefficients[I + 1]), ...);
  return p;
}
template <std::size_t N>
inline double horner(const double (&coefficients)[N], double x) {
  return horner(coefficients, x, std::make_index_sequence<N - 1>());
}

// The normal distribution function (normal_lower_tail in bart_math.cpp, and with vectors cdf_of in bart_kernels_vector.h) by the rational
// approximations of W. J. Cody (1969), "Rational Chebyshev approximations for the error function", Mathematics of Computation 23, 631-637.
// Numerators and denominators, highest power first: A / B in x^2 up to the upper quartile, C / D in |x| up to sqrt(32), P / Q in 1 / x^2 above
constexpr double CODY_A[] = {0.065682337918207449113, 2.2352520354606839287, 161.02823106855587881, 1067.6894854603709582,
                             18154.981253343561249};
constexpr double CODY_B[] = {1, 47.20258190468824187, 976.09855173777669322, 10260.932208618978205, 45507.789335026729956};
constexpr double CODY_C[] = {1.0765576773720192317e-8, 0.39894151208813466764, 8.8831497943883759412,
                             93.506656132177855979,    597.27027639480026226,  2494.5375852903726711,
                             6848.1904505362823326,    11602.651437647350124,  9842.7148383839780218};
constexpr double CODY_D[] = {1,                     22.266688044328115691, 235.38790178262499861,
                             1519.377599407554805,  6485.558298266760755,  18615.571640885098091,
                             34900.952721145977266, 38912.003286093271411, 19685.429676859990727};
constexpr double CODY_P[] = {0.02307344176494017303, 0.21589853405795699,     0.1274011611602473639,
                             0.022235277870649807,   0.001421619193227893466, 2.9112874951168792e-5};
constexpr double CODY_Q[] = {1, 1.28426009614491121, 0.468238212480865118, 0.0659881378689285515, 0.00378239633202758244,
                             7.29751555083966205e-5};
constexpr double NORMAL_UPPER_QUARTILE = 0.67448975;
constexpr double SIXTEENTHS_ROUND = 281474976710656.0;  // 2^48: adding it leaves a multiple of 1/16
constexpr double SQRT_32 = 5.656854249492380195206754896838;
constexpr double ONE_OVER_SQRT_2PI = 0.398942280401432677939946059934;

}  // namespace bart

#endif
