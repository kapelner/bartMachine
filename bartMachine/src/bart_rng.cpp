#include "bart_core.h"
#include "bart_rng.h"

#include "bart_elementary.h"

#include <atomic>
#include <chrono>

namespace bart {

namespace {

std::uint64_t splitmix64(std::uint64_t z) {
  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ULL;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBULL;
  return z ^ (z >> 31);
}

}  // namespace

std::int32_t derive_seed(std::int64_t seed, std::int64_t stream) {
  const std::uint64_t z =
      static_cast<std::uint64_t>(seed) + (static_cast<std::uint64_t>(stream) + 1) * 0x9E3779B97F4A7C15ULL;
  return static_cast<std::int32_t>(static_cast<std::uint32_t>(splitmix64(z) >> 32));
}

std::int32_t fresh_seed() {
  static std::atomic<std::uint64_t> counter{0};
  const std::uint64_t now =
      static_cast<std::uint64_t>(std::chrono::high_resolution_clock::now().time_since_epoch().count());
  return static_cast<std::int32_t>(
      static_cast<std::uint32_t>(splitmix64(now + (counter.fetch_add(1) + 1) * 0x9E3779B97F4A7C15ULL) >> 32));
}

double Rng::std_gamma(double shape) {
  if (shape < 1) {
    const double g = std_gamma(shape + 1);
    return g * portable_pow(uniform(), 1 / shape);
  }
  const double d = shape - 1.0 / 3;
  const double c = 1 / std::sqrt(9 * d);
  while (true) {
    double x, v;
    do {
      x = gaussian();
      v = 1 + c * x;
    } while (v <= 0);
    v = v * v * v;
    const double u = uniform();
    const double x2 = x * x;
    if (u < 1 - 0.0331 * x2 * x2) {
      return d * v;
    }
    if (portable_log(u) < 0.5 * x2 + d * (1 - v + portable_log(v))) {
      return d * v;
    }
  }
}

double Rng::ln_gamma(double shape) {
  if (shape >= 1) {
    return portable_log(std_gamma(shape));
  }
  // the gamma draw first, then the uniform, in separate statements: C++ does not fix the order in which the operands of + are evaluated, and
  // MSVC drew the uniform first (GCC and Clang the gamma), so its random numbers, and every fit after the first small shape, differed
  const double g = std_gamma(shape + 1);
  const double u = uniform();
  return portable_log(g) + portable_log(u) / shape;
}

double Rng::lower_truncated_gaussian(double a) {
  if (a < 0) {
    for (int iter = 0; iter < 1000; iter++) {
      const double x = gaussian();
      if (x >= a) {
        return x;
      }
    }
    return NaN;
  }
  if (a < 0.5) {  // from here on it costs more than the next one
    for (int iter = 0; iter < 1000; iter++) {
      const double x = std::fabs(gaussian());
      if (x >= a) {
        return x;
      }
    }
    return NaN;
  }
  // Robert's (1995) exponential proposal with the optimal rate. It is accepted with probability exp(-(x - lambda)^2 / 2), which is the probability that
  // an exponential number is above (x - lambda)^2 / 2
  const double lambda = 0.5 * (a + std::sqrt(a * a + 4.0));
  for (int iter = 0; iter < 1000; iter++) {
    const double x = a + exponential() / lambda;
    const double diff = x - lambda;
    if (2 * exponential() >= diff * diff) {
      return x;
    }
  }
  return NaN;
}

void Rng::shuffle(std::vector<double>& x) {
  for (int i = static_cast<int>(x.size()) - 1; i > 0; i--) {
    const int j = static_cast<int>(uniform() * (i + 1));
    std::swap(x[i], x[j]);
  }
}

}  // namespace bart
