#include "bart_core.h"
#include "bart_rng.h"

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
    return g * std::pow(uniform(), 1 / shape);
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
    if (std::log(u) < 0.5 * x2 + d * (1 - v + std::log(v))) {
      return d * v;
    }
  }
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
  // Robert's (1995) exponential proposal with the optimal rate
  const double lambda = 0.5 * (a + std::sqrt(a * a + 4.0));
  for (int iter = 0; iter < 1000; iter++) {
    const double x = a - std::log(uniform()) / lambda;
    const double diff = x - lambda;
    if (uniform() <= std::exp(-0.5 * diff * diff)) {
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
