# The prediction of a regression can be the median or the mode of the posterior draws

## NEWS: New functions and options
* `predict()`, `bart_predict_for_test_data()` and `k_fold_cv()` have an argument `summarize_posterior_via`, in R and the 13 other languages: the prediction of a regression is the `"mean"` of the posterior draws of a row (the default,
  which has not changed), their `"median"` or their `"mode"`, the peak of a Gaussian kernel density. The errors are those of these predictions. It is for every kind of regression: of a quantile the draws are those of the quantile, and of a
  model of `log(y)` those of E(y | x) on the scale of `y`. Models for classification, with several classes and with an ordinal response take only `"mean"`.
* Use `summarize_posterior_via = "median"` for models with `response_transform = "log"` and `heteroskedastic = TRUE`. The posterior mean of such a model does not exist, and a few extreme draws can make the average of the draws far too large: on 3 of 11
  real data sets it was useless. For any model of `log(y)`, `predict()`, `bart_predict_for_test_data()` and `k_fold_cv()` now warn if a few extreme draws rule the mean at some rows, and say at how many; so does `summary()` with `new_data`, whose held-out RMSE is that of the means. Python, Julia, MATLAB and Stata warn too. In the other languages the results of the prediction and the list of the summary have the number of these rows, `unreliable_means`, and the warning comes with `verbose`. The MCP servers say it in the `warnings` of `predict` and `cross_validate`.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Predictions by the posterior median or mode (`summarize_posterior_via`), and a warning where a few draws rule the mean of a model of log(y).** The evidence is in `calibration/posterior_summary/`: the summaries compared on real and simulated data, and
      the check for the warning, which compares the effective number of draws, (sum of D)^2 / sum of D^2, with 10% of them. The engine computes median and mode (`summarize_draws()` in `bart_summaries.cpp`), the same bits for every number of threads and
      in every language; the median by a bracket from a sample of the draws, one pass without branches (with AVX2 where the processor has it) and a selection in what is between; `bindings/reference/posterior_summary/` has R's numbers, which the tests of the 13 packages compare. The vignettes of all 14 languages and the skill (the recipe of a model of log(y)) tell when to take the median. With `"mean"` no result changes.

## ROADMAP
- Remove the item "`predict()` of a model with `response_transform = "log"` and `heteroskedastic = TRUE` gives the posterior mean of exp(f + s^2 / 2), ...": done.
