#include "bart_core.h"

#include "bart_kernels.h"

#include <Rcpp.h>
#include "bartmachine_build_flags.h"

// [[Rcpp::export]]
Rcpp::List bart_build_info_cpp() {
#ifdef _OPENMP
  const bool openmp = true;
#else
  const bool openmp = false;
#endif
#ifdef __FAST_MATH__
  const bool fast_math = true;
#else
  const bool fast_math = false;
#endif
  return Rcpp::List::create(
      Rcpp::Named("build_timestamp") = BARTMACHINE_BUILD_TIMESTAMP, Rcpp::Named("build_host") = BARTMACHINE_BUILD_HOST,
      Rcpp::Named("r_version") = BARTMACHINE_BUILD_R_VERSION, Rcpp::Named("r_cxx") = BARTMACHINE_BUILD_R_CXX,
      Rcpp::Named("r_cxxflags") = BARTMACHINE_BUILD_R_CXXFLAGS,
      Rcpp::Named("r_shlib_openmp_cxxflags") = BARTMACHINE_BUILD_R_SHLIB_OPENMP_CXXFLAGS,
      Rcpp::Named("portable") = BARTMACHINE_BUILD_PORTABLE, Rcpp::Named("native_speed") = BARTMACHINE_BUILD_NATIVE_SPEED,
      Rcpp::Named("native_lto") = BARTMACHINE_BUILD_NATIVE_LTO,
      Rcpp::Named("disable_vectorization") = BARTMACHINE_BUILD_DISABLE_VECTORIZATION,
      Rcpp::Named("debug_symbols") = BARTMACHINE_BUILD_DEBUG_SYMBOLS, Rcpp::Named("unity") = BARTMACHINE_BUILD_UNITY,
      Rcpp::Named("pgo") = BARTMACHINE_BUILD_PGO, Rcpp::Named("kernels") = bart::kernels().name,
      Rcpp::Named("pkg_cppflags") = BARTMACHINE_BUILD_PKG_CPPFLAGS,
      Rcpp::Named("pkg_cxxflags") = BARTMACHINE_BUILD_PKG_CXXFLAGS, Rcpp::Named("pkg_libs") = BARTMACHINE_BUILD_PKG_LIBS,
      Rcpp::Named("compiler") = __VERSION__, Rcpp::Named("openmp") = openmp, Rcpp::Named("fast_math") = fast_math);
}
