// What the libFuzzer harnesses share: numbers with a steady share of the values that break things (missing, infinite,
// huge, tiny, equal ones), and a way to fail
#ifndef BART_FUZZ_INPUT_H
#define BART_FUZZ_INPUT_H

#include "bart_core.h"

#include <fuzzer/FuzzedDataProvider.h>

#include <cstdio>
#include <cstdlib>

inline double any_number(FuzzedDataProvider& in) {
  switch (in.ConsumeIntegralInRange<int>(0, 11)) {
    case 0: return bart::NaN;
    case 1: return bart::INF;
    case 2: return -bart::INF;
    case 3: return 1.7976931348623157e308;
    case 4: return -1.7976931348623157e308;
    case 5: return 5e-324;
    case 6: return 0.0;
    case 7: return -0.0;
    default: return in.ConsumeIntegralInRange<int>(-4, 4);  // many ties
  }
}

inline double finite_number(FuzzedDataProvider& in) {
  return in.ConsumeBool() ? in.ConsumeIntegralInRange<int>(-3, 3) : in.ConsumeFloatingPointInRange<double>(-1e6, 1e6);
}

inline void require(bool ok, const char* what) {
  if (!ok) {
    std::fprintf(stderr, "violated: %s\n", what);
    std::abort();
  }
}

#endif
