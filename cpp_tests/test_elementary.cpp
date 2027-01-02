#include "bart_core.h"

#include "bart_elementary.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cmath>

// The engine's own exp and log: accurate, right at the edges, and the same bits on every platform (the numbers pinned here were computed on x86-64 Linux; the
// workflow cpp-checks runs this on arm64 macOS too)

namespace {
// the distance in units of the last place of the long double reference
double ulps(double value, long double exact) {
  const double near = static_cast<double>(exact);
  const double unit = std::fabs(std::nextafter(near, bart::INF) - near);
  return static_cast<double>(std::fabs((static_cast<long double>(value) - exact) / unit));
}
}  // namespace

TEST_CASE("exp and log are accurate to the last place") {
  bart::Rng rng(1);
  // where long double has more precision than double; elsewhere the library's double is the reference, itself off by up to 1
  const double slack = std::numeric_limits<long double>::digits > 60 ? 0 : 1;
  double worst_exp = 0, worst_log = 0, worst_log1p = 0;
  for (int i = 0; i < 2000000; i++) {
    const double x = i % 2 == 0 ? (rng.uniform() - 0.5) * 1400 : (rng.uniform() - 0.5) * 4;
    worst_exp = std::max(worst_exp, ulps(bart::portable_exp(x), std::exp(static_cast<long double>(x))));
    const double y = i % 2 == 0 ? std::exp((rng.uniform() - 0.5) * 1400) : 0.5 + 1.5 * rng.uniform();
    if (y != 1) {
      worst_log = std::max(worst_log, ulps(bart::portable_log(y), std::log(static_cast<long double>(y))));
    }
    const double z = (rng.uniform() - 0.5) * (i % 2 == 0 ? 1e-3 : 1.9);
    worst_log1p = std::max(worst_log1p, ulps(bart::portable_log1p(z), std::log1p(static_cast<long double>(z))));
  }
  INFO("exp " << worst_exp << ", log " << worst_log << ", log1p " << worst_log1p);
  CHECK(worst_exp < 1.0 + slack);
  CHECK(worst_log < 1.0 + slack);
  CHECK(worst_log1p < 2.5 + slack);
}

TEST_CASE("the edges of exp, log and pow") {
  CHECK(bart::portable_exp(0) == 1);
  CHECK(bart::portable_exp(-800) == 0);
  CHECK(bart::portable_exp(-bart::INF) == 0);
  CHECK(bart::portable_exp(bart::INF) == bart::INF);
  CHECK(bart::portable_exp(710) == bart::INF);
  CHECK(std::isnan(bart::portable_exp(bart::NaN)));
  for (const double x : {-745.0, -730.0, -708.5, 709.5, 709.78}) {
    CHECK(bart::portable_exp(x) == Catch::Approx(std::exp(x)).epsilon(x < -708 ? 1e-1 : 1e-14));
  }
  CHECK(bart::portable_log(1) == 0);
  CHECK(bart::portable_log(0) == -bart::INF);
  CHECK(bart::portable_log(bart::INF) == bart::INF);
  CHECK(std::isnan(bart::portable_log(-1)));
  CHECK(std::isnan(bart::portable_log(bart::NaN)));
  CHECK(bart::portable_log(4.9406564584124654e-324) == Catch::Approx(-744.44007192138122));
  CHECK(bart::portable_log(1.7976931348623157e308) == Catch::Approx(709.78271289338397));
  CHECK(bart::portable_log1p(0) == 0);
  CHECK(bart::portable_log1p(-1) == -bart::INF);
  double power = 1;
  for (int i = 0; i <= 22; i++, power *= 10) {
    CHECK(bart::portable_log10(power) == i);
  }
  CHECK(bart::portable_log10(2) == Catch::Approx(0.3010299956639812).epsilon(1e-15));
  CHECK(bart::portable_pow(3, 2) == 9);
  CHECK(bart::portable_pow(2, -3) == 0.125);
  CHECK(bart::portable_pow(0, 0) == 1);
  CHECK(bart::portable_pow(0, 0.5) == 0);
  CHECK(bart::portable_pow(2, 0.5) == Catch::Approx(std::sqrt(2.0)).epsilon(1e-15));
}

TEST_CASE("exp and log give the same bits on every platform") {
  std::uint64_t hash = 14695981039346656037ULL;
  const auto add = [&](double x) { hash = (hash ^ static_cast<std::uint64_t>(bart::bits_of_double(x))) * 1099511628211ULL; };
  bart::Rng rng(7);
  for (int i = 0; i < 100000; i++) {
    const double u = rng.uniform();
    add(bart::portable_log(u));
    add(bart::portable_exp(-30 * u));
    add(bart::portable_log1p(-u));
    add(bart::portable_pow(u, 0.37));
  }
  CHECK(hash == 11861360281285204943ULL);
}

// The engine's fma (bart_elementary.h): rounded once, as the fma instruction. MinGW-w64's std::fma is not (it changed R's fits on Windows), so the pinned
// hash, computed on x86-64 Linux, also checks it there
TEST_CASE("portable_fma rounds once, the same bits on every platform") {
  std::uint64_t hash = 14695981039346656037ULL;
  long differ = 0;
  bart::Rng rng(11);
  for (int i = 0; i < 1000000; i++) {
    const double a = (rng.uniform() - 0.5) * bart::portable_pow(2, static_cast<int>(rng.uniform() * 40) - 20);
    const double b = i % 2 ? a : (rng.uniform() - 0.5) * 8;
    const double c = i % 3 == 0 ? -(a * b) : (rng.uniform() - 0.5) * bart::portable_pow(2, static_cast<int>(rng.uniform() * 40) - 20);
    const double f = bart::portable_fma(a, b, c);
#if !defined(__MINGW32__)
    differ += bart::bits_of_double(f) != bart::bits_of_double(std::fma(a, b, c));
#endif
    hash = (hash ^ static_cast<std::uint64_t>(bart::bits_of_double(f))) * 1099511628211ULL;
  }
  CHECK(differ == 0);
  CHECK(hash == 13296408046054337659ULL);
  CHECK(std::signbit(bart::portable_fma(-0.0, 3.0, -0.0)));
  CHECK(bart::portable_fma(1e300, 1e300, 1.0) == bart::INF);
  CHECK(std::isnan(bart::portable_fma(bart::NaN, 1.0, 1.0)));
}
