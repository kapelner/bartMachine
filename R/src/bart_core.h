#ifndef BARTMACHINE_CORE_H
#define BARTMACHINE_CORE_H

// The first header of every .cpp of the package. It and everything it includes is free of R and Rcpp (checked by
// scripts/check_core_no_rcpp.py): the standard library only, so that the engine can be compiled and tested
// without R (see cpp_tests/) and bound to other languages.

// R's CXXFLAGS carry -UNDEBUG, which cancels a -DNDEBUG on the command line. Without this source-level define, before
// any other header, a failed assert() (Boost.Random has some) calls abort() and ends the R session.
#ifndef NDEBUG
#define NDEBUG
#endif

// The results must be the same on every platform, so no multiply-add may be fused behind our back (GCC does it by
// default wherever the processor has the instruction: arm64, or x86-64 with -march=native). It is set here because
// R CMD check reports -ffp-contract=off in Makevars as a non-portable flag.
#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif

#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include "bart_types.h"

#endif
