# Small items of the 2.3.1 roadmap: forceSymbols, an exact check, kept trees, intervals of quantile models

## NEWS: Other
* `predict()` and the other functions that use a model's trees are faster when they are called one after the other, most of all for few rows: `predict()` of one row takes about half the time. The engine keeps the unpacked trees of
  the last models in memory, at most 64 MB, also after a model is removed from the session. Saved models are as small as before, and results do not change.
* The package's compiled routines can only be called as R objects, not by their names (`R_forceSymbols()`), as `R CMD check` of R-devel asks for.

## FINISHED: 2.3.1
- [x] R CMD check on R-devel, the note about `forceSymbols`: `R_forceSymbols(dll, TRUE)` in the `[[Rcpp::init]]` function (`R/src/rcpp_bart.cpp`). Every `.Call()` of the package is one that `Rcpp::compileAttributes()` writes, with an object, and nothing
      in the tests calls by name. The installed R-devel (r90668) is too old for the check, so its function `.check_native_routine_registration()` was taken from R's current sources and run on both installs: it returns "forceSymbols = TRUE", the text of the note,
      before and nothing after. Not confirmed by a whole `R CMD check` on a current R-devel: CI will show it.
- [x] Exact check of the sparse prior with two-valued predictors only (`calibration/stationarity/exact_check.R`): three such predictors, with and without `change_any_node`. Both pass (16 runs of 600,000 draws: mean z^2 1.71 and 0.59; the first again
      with 64 runs of 1,000,000 draws: 0.85, largest |z| 2.2, total variation 0.0016). They check `Chain::sample_failed_picks`: without its draws mean z^2 is 339 and 285, without only its approximation of 1,000 and more draws 80 and 65. Two such predictors
      are no check, as by symmetry they pass with both errors.
- [x] The row `bartMachine (soft_splits)` of `bindings/parity.csv` says that further development is not planned.
- [x] Predictions keep the unpacked trees between calls (`UnpackedTrees` in `R/src/rcpp_bart.cpp`). `predict()` of one row with 1,000 draws, lowest quartile of 400 calls in each of three alternating runs on a busy machine: 6.2 to 8.7 ms before and 3.9 to 4.4 ms after with
      50 trees, 27 to 37 ms and 12 to 19 ms with 200. The trees are found by the raw vector that holds them packed, which the engine keeps alive and marks as not mutable, so no changed, copied or serialized model gets stale trees; predictions share their ownership, so neither an
      interrupt nor the removal of old trees can free them in use; only R's thread uses them. A model of 50 trees and 1,000 draws takes about 6 MB of at most 64 MB, the least recently used go first, and `clear_prediction_cache()` (private) frees all. Removing a model does not free its trees by
      itself. Tests: `test-unpacked-trees.R`; `bit-identity` has no difference.
- [x] The credible intervals of extreme quantiles: the correction of Yang, Wang and He (2016) does not repair them, so there is no option (`calibration/quantile_bart/interval_correction/`). With 1,000 draws it covers 1.00 with intervals 4 to 13 times too wide at the 0.95 quantile, from Monte Carlo
      noise; without the noise it covers 0.60 to 0.77, and with 20,000 draws 0.95 to 0.97 for 500 records but 0.62 to 0.69 for 2,000, where the uncorrected intervals cover 0.75 to 0.87. The caution in `?bartMachine` stays. Not tried: a fixed scale of the errors, as in the paper.

## ROADMAP
- Remove from 2.3.1: "Predictions: keep the unpacked trees between calls", "R CMD check on R-devel: the note about `forceSymbols`" (or keep it until CI on R-devel has no note), "Quantile BART: what is left" and "After 2.3.0 is tagged: small follow-ups on soft splits", with their rows in
  the table of versions if they have any.
