#ifndef BARTMACHINE_CORE_H
#define BARTMACHINE_CORE_H

// The first header of every .cpp of the package. It and everything it includes is free of R and Rcpp (checked by
// scripts/check_core_no_rcpp.py): Eigen and the standard library only, so that the engine can be compiled and tested
// without R (see cpp_tests/) and later bound to other languages.

// R's CXXFLAGS carry -UNDEBUG, which cancels a -DNDEBUG on the command line. Without this source-level define, before
// any Eigen header, Eigen's internal asserts call abort() on numerical edge cases and end the R session.
#ifndef NDEBUG
#define NDEBUG
#endif
#ifndef EIGEN_NO_DEBUG
#define EIGEN_NO_DEBUG
#endif

// The results must be the same on every platform, so no multiply-add may be fused behind our back (GCC does it by
// default wherever the processor has the instruction: arm64, or x86-64 with -march=native). It is set here because
// R CMD check reports -ffp-contract=off in Makevars as a non-portable flag.
#if defined(__clang__)
#pragma clang fp contract(off)
#elif defined(__GNUC__)
#pragma GCC optimize("fp-contract=off")
#endif

#include <Eigen/Core>

#include <cmath>
#include <cstdint>
#include <limits>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace bart {

using ArrayMap = Eigen::Map<Eigen::ArrayXd>;
using ConstArrayMap = Eigen::Map<const Eigen::ArrayXd>;

constexpr double NaN = std::numeric_limits<double>::quiet_NaN();
constexpr double INF = std::numeric_limits<double>::infinity();

}  // namespace bart

#endif
