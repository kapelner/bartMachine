# predict(keep_in_memory = ): large data are no longer kept in memory between predictions

## NEWS: Other
* `predict()` has the argument `keep_in_memory`, which is `TRUE` up to 10,000 rows and `FALSE` above. What a prediction prepares stays in memory for the next call on the same data, such as
  `calc_credible_intervals()`: `new_data` and its form for the engine, 8 bytes per row and predictor, which was about 400 MB for 1,000,000 rows and 26 predictors, for as long as nothing else was predicted.
  With `FALSE` nothing stays. The functions for intervals and posterior draws follow the same limit, and use what `predict(keep_in_memory = TRUE)` kept. Results are the same.

## FINISHED: 2.4.0
- [x] Large data are not kept between predictions (asked for by the maintainer, 2026-12-28): `MAX_KEPT_ROWS` and `forget_large_prediction_data()` in `R/R/bart_package_predicts.R`; tests in `test-prediction-cache.R`.

## ROADMAP
- None.
