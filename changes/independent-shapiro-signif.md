# The Shapiro-Wilk test and signif() of the language packages, written anew from published descriptions

## FINISHED: 2.5.0: GPU backend and other languages / Bindings for the major languages
- [x] **Independent Shapiro-Wilk test and rounding to significant digits** (`bindings/cpp/bart_plot.cpp`, `bindings/cpp/bart_wrapper_models.cpp`):
      `shapiro_wilk()` and `text_signif()` named R's source files (GPL) in their comments, and the packages are MIT. Both are replaced by new
      implementations, written without reading the old ones, R's sources or ports of them. The test follows Royston (1992, *Statistics and
      Computing* 2, 117-119; 1995, *Applied Statistics* 44, 547-551); its constants were compared with the description in L. Retzer's diploma
      thesis (TU Wien, 2025, section 4 and Table 4.1). 1 - W is computed as the squared length of what the projection on the weights leaves, so it
      keeps its digits when W is near 1. RESULTS_PLACEHOLDER
