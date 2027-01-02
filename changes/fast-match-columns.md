# predict() with many predictors

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Columns of new data are matched in the engine** (`match_columns()` in `R/src/bart_preprocess.cpp`). Since f9674ebb, which tells columns of the same name apart, R numbered the names with `ave()`, a call of a function
      per column: with 1,000 predictors `predict()` of 100 rows took 31 ms instead of 23 (`speed-benchmark.yaml`, run 53340590813, 2.3.0 against 009d2861). The engine's function takes one pass over the names. The interfaces
      of the other languages use it too, in place of a search of all columns for every predictor. Never released, so no entry in NEWS.
