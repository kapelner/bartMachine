# The normal distribution function and R's number format, written anew from published descriptions

## FINISHED: 2.5.0: GPU backend and other languages / Bindings for the major languages
- [x] **Independent normal distribution function and number formatting** (`bartMachine/src/bart_math.cpp`, `bart_kernels_vector.h`,
      `bart_elementary.h`; `bindings/cpp/bart_wrapper_models.cpp`): the old versions may have been too close to R's sources (GPL), and the packages
      are MIT. Both are replaced by implementations written from descriptions and from behaviour. `normal_lower_tail()` and the
      kernels' `cdf_of()` evaluate the approximations of W. J. Cody (1969, *Mathematics of Computation* 23, 631-637) with a Horner helper for
      one polynomial at a time; `text_format()` takes the digits from printf's exact decimal rounding and follows `?format`. No result changes.
      Evidence, against the library built from 68560cc: 40 million numbers through `normal_cdf()`, `normal_cdf_unclamped()` and each kernel
      (scalar, vector, AVX2) and 8 million through `normal_quantile_exact()`, all with the same bits (all regions, neighbours of every bound,
      denormals, infinities, NaN); 1.5 million vectors formatted with 1 to 15 digits and 200,000 with 16 to 22, all texts the same. R 4.7.0's
      `format()` differs from both in 8,873 of the 1.5 million: 8,809 hold a -0, which these write as -0e+00 in scientific notation and R as 0e+00,
      and in 64 R counts the digits of small numbers (below 1e-9) in long double (9.9999999999999493e-12 with 14 digits: R 1e-11, here
      9.9999999999999e-12, the correct rounding). In a locale with a decimal comma the texts now keep the point, as R's do. The AVX2 kernel takes 9.7 ns
      a number instead of 13.4 (standard normal numbers, g++ -O2, i7-9750H), the rest is as fast as before. Tests: `cpp_tests/test_math.cpp` (bit
      patterns), `cpp_tests/test_bindings.cpp` (texts of `format()`).
      `cdf_of()` in `bart_kernels_vector.h`, the vector version that came with the faster models of 2.1 to 2.3 (229a97d) and also covers the far
      tail up to 37, is written anew in the same way: from the operations of `normal_lower_tail()`, without reading the version it replaces. The
      centre and the middle share a division, and the far tail is computed only where a group of numbers has one above sqrt(32). Evidence, against
      the library built from a5c75b0: 46 million numbers (all regions, neighbours of 0.67448975, sqrt(32), 37 and 50 and of the multiples of 1/16,
      denormals, infinities, NaN, random bit patterns) through `normal_cdf()`, `normal_cdf_unclamped()` and, clamped and unclamped, each kernel
      (scalar, vector, AVX2), in place too, and 2.4 million arrays of 1 to 40 numbers, half of them in place: all with the same bits. Speed, old
      and new, ns a number (standard normal numbers, clamped, g++ -O2): scalar 28.3 and 27.6, vector 16.7 and 17.4, AVX2 10.8 and 10.2; far tail:
      42.2 and 43.1, 18.9 and 19.7, 11.4 and 11.0.
      Seeded fits of ac4e721, a5c75b0 and the new version are identical: the 9 of `bit_identity_fits.R` and the 26 of a copy of
      `bit_identity_fits_added.R` with valid recurrent events (the script itself stops there with an error in every version).
