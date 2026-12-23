# The Shapiro-Wilk test and signif() of the language packages, written anew from published descriptions

## FINISHED: 2.5.0: GPU backend and other languages / Bindings for the major languages
- [x] **Independent Shapiro-Wilk test and rounding to significant digits** (`bindings/cpp/bart_plot.cpp`, `bindings/cpp/bart_wrapper_models.cpp`):
      `shapiro_wilk()` and `text_signif()` named R's source files (GPL) in their comments, and the packages are MIT. Both are replaced by new
      implementations, written without reading the old ones, R's sources or ports of them. The test follows Royston (1992, *Statistics and
      Computing* 2, 117-119; 1995, *Applied Statistics* 44, 547-551); its constants were compared with the description in L. Retzer's diploma
      thesis (TU Wien, 2025, section 4 and Table 4.1). 1 - W is computed as the squared length of what the projection on the weights leaves, so it
      keeps its digits when W is near 1. Evidence: `cpp_tests/test_bindings.cpp` (numbers of R 4.7.0), and 4,114 samples of 3 to 5000 numbers against
      `shapiro.test()`: from n = 4, W within 6e-11 and p within 8e-10 (relative; p down to 9e-96), these largest differences being for numbers
      near 1e6 with n = 5. For n = 3 p agrees to 1.1e-9 but at the two ends, where the
      new value is the closer to the exact one: p below 5e-6 (R has an absolute error of about 5e-15) and W within 1e-13 of 1 (R's p, near 1, is
      up to 4e-8 off). No p-value differs at 5 decimals. `text_signif()` prints the same as `signif()` for 349,032 numbers
      at 4 digits, ties included (100.35 and 100.45 both give 100.4), but for 224 above 1e189 or below 1e-189, where R prints
      9.70000000000001e+203 for 9.7e+203 at 15 digits (and at the largest double, which rounds up to infinity).
