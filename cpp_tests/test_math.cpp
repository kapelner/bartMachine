#include "bart_core.h"

#include "bart_kernels.h"
#include "bart_math.h"
#include "bart_rng.h"

#include "catch_amalgamated.hpp"

#include <algorithm>
#include <cstring>

using Catch::Matchers::WithinAbs;
using Catch::Matchers::WithinRel;

TEST_CASE("normal_cdf agrees with erfc and is kept away from 0 and 1") {
  for (double x = -7.4; x <= 7.4; x += 0.0137) {
    CHECK_THAT(bart::normal_cdf(x), WithinRel(0.5 * std::erfc(-x / std::sqrt(2.0)), 1e-13));
  }
  for (double x : {-1e308, -60.0, -8.0, -bart::INF}) {
    CHECK(bart::normal_cdf(x) == 1e-14);
    CHECK(bart::normal_cdf(-x) == 1 - 1e-14);
  }
  CHECK(bart::normal_cdf(0) == 0.5);
  CHECK(std::isnan(bart::normal_cdf(bart::NaN)));
}

TEST_CASE("normal_quantile inverts normal_cdf") {
  for (double p : {1e-10, 1e-4, 0.02, 0.0243, 0.1, 0.5, 0.77, 0.9757, 0.98, 1 - 1e-6}) {
    CHECK_THAT(bart::normal_cdf(bart::normal_quantile(p)), WithinRel(p, 1e-7));
  }
  CHECK(std::isfinite(bart::normal_quantile(0)));
  CHECK(std::isfinite(bart::normal_quantile(1)));
  CHECK(std::isnan(bart::normal_quantile(-0.1)));
  CHECK(std::isnan(bart::normal_quantile(bart::NaN)));
}

TEST_CASE("quantile_type7 gives R's default quantiles") {
  const std::vector<double> x = {3, 1, 4, 1, 5, 9, 2, 6};  // quantile(c(3, 1, 4, 1, 5, 9, 2, 6), p)
  const std::vector<std::pair<double, double>> expected = {{0, 1}, {0.025, 1}, {0.25, 1.75}, {0.5, 3.5}, {0.9, 6.9}, {0.975, 8.475}, {1, 9}};
  for (const auto& e : expected) {
    std::vector<double> copy = x;
    CHECK_THAT(bart::quantile_type7(copy, e.first), WithinAbs(e.second, 1e-14));
  }
  std::vector<double> one = {7}, none;
  CHECK(bart::quantile_type7(one, 0.3) == 7);
  CHECK(std::isnan(bart::quantile_type7(none, 0.3)));
}

TEST_CASE("double-double sums lose nothing") {
  double hi = 0, lo = 0;
  for (double v : {1e16, 1.0, -1e16, 1.0}) {
    const double s = hi + v;
    lo += bart::two_sum_error(hi, v, s);
    hi = s;
  }
  CHECK(bart::double_double_divide(hi, lo, 4) == 0.5);
}

TEST_CASE("sample_variance") {
  const std::vector<double> x = {2, 4, 4, 4, 5, 5, 7, 9};
  CHECK_THAT(bart::sample_variance(x.data(), 8), WithinRel(32.0 / 7, 1e-15));
}

TEST_CASE("the two quantiles of an interval at once are those one by one") {
  bart::Rng rng(6);
  std::vector<double> buffer;
  for (int round = 0; round < 3000; round++) {
    const int n = 1 + static_cast<int>(rng.uniform() * (round % 10 == 0 ? 3000 : 600));
    const int kind = round % 4;
    std::vector<double> x(n);
    for (int i = 0; i < n; i++) {  // normal, with ties, sorted, and with a sample that misleads
      x[i] = kind == 0 ? rng.gaussian() : kind == 1 ? std::round(2 * rng.gaussian()) : kind == 2 ? i : (i % (n / 64 + 1) == 0 ? 10 : -10) + rng.gaussian();
    }
    const double probabilities[] = {0.025, 0.05, 0.1, 0.125, 0.0005, 0.25, 0.5, 0, 1.0 / n};
    const double p = probabilities[round % 9];
    std::vector<double> a = x, b = x;
    const double low = bart::quantile_type7(a, p), high = bart::quantile_type7(a, 1 - p);
    const std::pair<double, double> both = bart::central_quantiles(b, p, buffer);
    REQUIRE((both.first == low && both.second == high));
  }
}

TEST_CASE("quantiles are not fused multiply-adds, so they have the same bits in every build") {
  // quantile_type7 interpolates x0 + (h - floor(h)) (x1 - x0). Compiled with contraction (GCC's default under -std=gnu++NN, clang's in
  // every dialect) on a processor with FMA, that is one rounding instead of two, and the last bit changes for some values. The engine is
  // compiled with -ffp-contract=off (scripts/check_thread_determinism.py); this fails where it is not.
  bart::Rng rng(5);
  int checked = 0;
  for (int trial = 0; trial < 2000; trial++) {
    const int n = 20 + trial % 200;
    std::vector<double> values(n);
    for (double& v : values) {
      v = rng.uniform() * 3;
    }
    for (const double p : {0.025, 0.1, 0.5, 0.975}) {
      std::vector<double> sorted = values;
      std::sort(sorted.begin(), sorted.end());
      const double h = (n - 1) * p + 1, hf = std::floor(h);
      const double x0 = sorted[static_cast<std::size_t>(hf) - 1], x1 = sorted[std::min(static_cast<std::size_t>(hf), sorted.size() - 1)];
      volatile double product = (h - hf) * (x1 - x0);  // rounded on its own, as without contraction
      const double unfused = x0 + product;
      std::vector<double> copy = values;
      REQUIRE(bart::quantile_type7(copy, p) == unfused);
      checked++;
    }
  }
  CHECK(checked == 8000);
}

TEST_CASE("chisq_upper_tail gives R's pchisq(lower.tail = FALSE), also for tiny p-values") {
  CHECK_THAT(bart::chisq_upper_tail(3.841458820694124, 1), WithinRel(4.9999999999999982e-02, 1e-12));
  CHECK_THAT(bart::chisq_upper_tail(10, 2), WithinRel(6.7379469990854670e-03, 1e-12));
  CHECK_THAT(bart::chisq_upper_tail(100, 10), WithinRel(5.4497019829205302e-17, 1e-10));
  CHECK_THAT(bart::chisq_upper_tail(0.5, 7), WithinRel(9.9944648139042513e-01, 1e-12));
  CHECK_THAT(bart::chisq_upper_tail(2, 0.5), WithinRel(6.7921132010108937e-02, 1e-12));
  CHECK(bart::chisq_upper_tail(0, 3) == 1);
  CHECK(bart::chisq_upper_tail(std::numeric_limits<double>::infinity(), 3) == 0);
  CHECK(std::isnan(bart::chisq_upper_tail(1, 0)));
}

TEST_CASE("normal probabilities have the same bits on every platform and in every kernel") {
  struct Reference {
    double x;
    std::uint64_t bits;  // of normal_cdf_unclamped(x)
  };
  // from bartMachine 2.3.0: both sides of the bounds 0.67448975 and sqrt(32) of the approximations, and far into the tails
  const Reference references[] = {
      {0.0, 0x3fe0000000000000ULL}, {0x0.012688b70e62bp-1022, 0x3fe0000000000000ULL},
      {-0x1.79ca10c924223p-67, 0x3fe0000000000000ULL}, {0x1.ffe5ab7e8ad5ep-54, 0x3fe0000000000000ULL},
      {0x1.ffe5ab7e8ad5fp-54, 0x3fe0000000000000ULL}, {-0x1.12e0be826d695p-30, 0x3fdfffffff9256efULL},
      {0x1.47ae147ae147bp-7, 0x3fe020ae495ce8eeULL}, {-0x1.999999999999ap-4, 0x3fdd7375f15b2f1eULL},
      {0x1.3333333333333p-2, 0x3fe3c5ee2cc40b79ULL}, {-0x1.0000000000000p-1, 0x3fd3bf143b9aa713ULL},
      {0x1.4cccccccccccdp-1, 0x3fe7bfb983560440ULL}, {0x1.5956b87379745p-1, 0x3fe7fffffff76fa7ULL},
      {0x1.5956b87379746p-1, 0x3fe7fffffff76fa7ULL}, {0x1.5956b87379747p-1, 0x3fe7fffffff76fa8ULL},
      {-0x1.5956b87379746p-1, 0x3fd00000001120b2ULL}, {-0x1.5956b87379747p-1, 0x3fd00000001120b0ULL},
      {0x1.6666666666666p-1, 0x3fe841d5715c32a8ULL}, {-0x1.0000000000000p+0, 0x3fc44ed0bb7cb20bULL},
      {0x1.8000000000000p+0, 0x3feddcb724ed3702ULL}, {-0x1.f5c0331eeff84p+0, 0x3f9999999999999dULL},
      {0x1.4000000000000p+1, 0x3fefcd21635036c6ULL}, {-0x1.8800000000000p+1, 0x3f51fb2cbad16b69ULL},
      {0x1.87fffffffffffp+1, 0x3feff70269a2974aULL}, {-0x1.199999999999ap+2, 0x3ed6b3acbd97722eULL},
      {0x1.6000000000000p+2, 0x3feffffff5ce182bULL}, {0x1.6a09e667f3bccp+2, 0x3feffffffbdc88bbULL},
      {0x1.6a09e667f3bcdp+2, 0x3feffffffbdc88bbULL}, {-0x1.6a09e667f3bcdp+2, 0x3e408ddd13bd35dcULL},
      {0x1.6a09e667f3bcep+2, 0x3feffffffbdc88bbULL}, {-0x1.6a09e667f3bcep+2, 0x3e408ddd13bd35c4ULL},
      {-0x1.6cccccccccccdp+2, 0x3e39ba7ba68de348ULL}, {0x1.8000000000000p+2, 0x3fefffffff786788ULL},
      {-0x1.c1eb851eb851fp+2, 0x3d722ab8c9d4f785ULL}, {0x1.0666666666666p+3, 0x3fefffffffffffffULL},
      {-0x1.099999999999ap+3, 0x3c8e0210a5a1d837ULL}, {-0x1.4000000000000p+3, 0x3b226c75e84fb10eULL},
      {-0x1.8ae147ae147aep+3, 0x38c25424c36f6839ULL}, {-0x1.4000000000000p+4, 0x2d8c0bd0f1880783ULL},
      {-0x1.e800000000000p+4, 0x159a24ff9fa77827ULL}, {-0x1.2c00000000000p+5, 0x00208eda98086fd1ULL},
      {-0x1.3333333333333p+5, 0x000000000000000dULL}, {-0x1.34ccccccccccdp+5, 0x0000000000000000ULL},
      {-0x1.9000000000000p+5, 0x0000000000000000ULL}, {-0x1.9800000000000p+5, 0x0000000000000000ULL},
      {0x1.9800000000000p+5, 0x3ff0000000000000ULL},
  };
  std::vector<double> x, clamped;
  for (const Reference& r : references) {
    const double p = bart::normal_cdf_unclamped(r.x);
    std::uint64_t bits;
    std::memcpy(&bits, &p, sizeof bits);
    CAPTURE(r.x, p);
    CHECK(bits == r.bits);
    x.push_back(r.x);
    clamped.push_back(std::min(std::max(p, 1e-14), 1 - 1e-14));
    CHECK(bart::normal_cdf(r.x) == clamped.back());
  }
  const std::string before = bart::kernels().name;
  for (const std::string& name : bart::kernel_names()) {
    REQUIRE(bart::use_kernels(name));
    CAPTURE(name);
    std::vector<double> out(x.size());
    bart::kernels().normal_cdfs(x.data(), out.data(), static_cast<int>(x.size()));
    CHECK(out == clamped);
  }
  bart::use_kernels(before);
}
