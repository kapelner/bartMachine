# Predictions: unpacking the compact trees costs 2 to 4 ms instead of 11 to 19 ms per call

Integration: this is not a new NEWS bullet if it goes into 2.3.0. It replaces the last two sentences of the NEWS bullet "A model keeps its trees in the engine's
compact format ...", from "In return, every call that predicts unpacks the trees first" to "not one at a time.".

## NEWS: the bullet "A model keeps its trees in the engine's compact format"
  In return, every call that predicts unpacks the trees first, which takes the same time for any number of rows: for 50 trees and 1,000 draws on one core about 2 to 4 ms more than 2.2.0 for `predict()` and for `calc_credible_intervals()`, and more in proportion to trees and draws. So predict many rows in one call, not one at a time.

## FINISHED: 2.3.0
- [x] Unpacking the compact trees was slow by accident: `model_file_require()` of `bart_model_file.cpp` took its message as a `std::string`, so the reader allocated and freed one for every byte and number it checked, and the interval functions unpacked the trees a second time only to count the draws. With fixed messages passed as `const char*` and no second unpacking, `predict()` of one row takes 4.7 ms instead of 13.7 (2.2.0: 2.5), `calc_credible_intervals()` 3.6 ms instead of 23.4 (2.2.0: 2.7) (50 trees, 1,000 draws, one core, medians of 3 alternating rounds). User instructions per call of `bart_posterior_mean_cpp()`: 12.9 million in 2.2.0, 110 before, 27 now. `bit-identity 3402b03e tree`: no difference.

## ROADMAP
- "Predictions: keep the unpacked trees between calls": replace its numbers. One row now takes 4.7 ms (2.2.0: 2.5 ms), with 200 trees 23 ms (13 ms). What a cache could still save is these 2 ms per 50,000 trees; it would hold about 3 MB per model while it lives. Lower priority than before.
