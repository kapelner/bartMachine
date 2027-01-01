#ifndef BARTMACHINE_RNG_H
#define BARTMACHINE_RNG_H

#include "bart_core.h"

#include <boost/random/exponential_distribution.hpp>
#include <boost/random/normal_distribution.hpp>
#include <xoshiro.h>

namespace bart {

// The random numbers of one chain (or of one task): dqrng's xoshiro256++ generator, and for normals the ziggurat method
// of Boost that dqrng uses (and Boost's for exponentials). Nothing here depends on the platform, on R's generator or on the thread that runs the chain. (Boost's
// ziggurats call the C library's exp, but only to decide whether a proposal is accepted, where a difference in the last bit matters once in 10^16 draws.)
class Rng {
 public:
  // Stream number `stream` of a seed: the streams are 2^128 draws apart, so they never overlap
  explicit Rng(std::int64_t seed, int stream = 0) : engine_(static_cast<std::uint64_t>(seed)) {
    for (int i = 0; i < stream; i++) {
      engine_.jump();
    }
  }

  // On (0, 1): the midpoints of 2^52 equal intervals, so never 0 or 1
  double uniform() { return (static_cast<double>(engine_() >> 12) + 0.5) * (1.0 / 4503599627370496.0); }
  double gaussian() { return gaussian_(engine_); }  // N(0, 1)

  double exponential() { return exponential_(engine_); }  // Exponential(1)

  double normal(double mean, double variance) { return mean + std::sqrt(variance) * gaussian(); }
  double std_gamma(double shape);  // Gamma(shape, 1), Marsaglia and Tsang (2000)
  double ln_gamma(double shape);   // the logarithm of a Gamma(shape, 1) number, also for a shape so small that the number itself would be 0
  double inverse_gamma(double shape, double scale) { return (1 / (scale / 2)) / (2 * std_gamma(shape)); }
  double poisson(double mean);     // by inversion for a mean below 10, else Hoermann's (1993) transformed rejection
  // N(0, 1) given X >= a, by rejection; NaN if 1000 proposals were rejected
  double lower_truncated_gaussian(double a);
  void shuffle(std::vector<double>& x);  // Fisher-Yates

  // Moves on by 2^128 draws (to the next stream), or by 2^192 (past all streams in use)
  void jump() { engine_.jump(); }
  void long_jump() { engine_.long_jump(); }

 private:
  dqrng::xoshiro256plusplus engine_;
  boost::random::normal_distribution<double> gaussian_;
  boost::random::exponential_distribution<double> exponential_;
};

// The seed of one of several independent streams derived from a user's seed (the SplitMix64 finalizer)
std::int32_t derive_seed(std::int64_t seed, std::int64_t stream);
// A seed for a model without one: from the clock and a counter (never from R's generator, whose state is the user's)
std::int32_t fresh_seed();

}  // namespace bart

#endif
