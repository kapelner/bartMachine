# The prediction of a regression can be the median or the mode of the posterior draws

## NEWS: New functions and options
* `predict()`, `bart_predict_for_test_data()` and `k_fold_cv()` have an argument `summarize_posterior_via`, in R and the 13 other languages: the prediction of a regression is the `"mean"` of the posterior draws of a row (the default,
  which has not changed), their `"median"` or their `"mode"`, the peak of a Gaussian kernel density. The errors are those of these predictions. It is for every kind of regression: of a quantile the draws are those of the quantile, and of a
  model of `log(y)` those of E(y | x) on the scale of `y`. Models for classification, with several classes and with an ordinal response take only `"mean"`.
* Use `summarize_posterior_via = "median"` for models with `response_transform = "log"` and `heteroskedastic = TRUE`. The posterior mean of such a model does not exist, and a few extreme draws can make the average of the draws far too large: on 3 of 11
  real data sets it was useless. For any model of `log(y)`, `predict()`, `bart_predict_for_test_data()` and `k_fold_cv()` now warn if a few extreme draws rule the mean at some rows, and say at how many.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Predictions by the posterior median or mode (`summarize_posterior_via`), and a warning where a few draws rule the mean of a model of log(y).** The evidence is in `calibration/posterior_summary/`: the summaries compared on real and simulated data, and
      the check for the warning, which compares the effective number of draws, (sum of D)^2 / sum of D^2, with 10% of them. The engine computes median and mode (`summarize_draws()` in `bart_summaries.cpp`), the same bits for every number of threads and
      in every language; the median by a bracket from a sample of the draws, one pass without branches (with AVX2 where the processor has it) and a selection in what is between; `bindings/reference/posterior_summary/` has R's numbers, which the tests of the 13 packages compare. With `"mean"` no result changes.

## ROADMAP
- Remove the item "`predict()` of a model with `response_transform = "log"` and `heteroskedastic = TRUE` gives the posterior mean of exp(f + s^2 / 2), ...": done.
- New item for 2.4.0, unless it is done when `vignette-responses-languages` is merged (only that branch has the languages' sections about the model of log(y)): **the passage about `summarize_posterior_via` in the vignettes of the
  13 other languages.** R's has it. In `bindings/vignette/vignette.src.md`, section "Transforming the response", after the sentence that ends "and its errors are on the scale of $y$ too." (and in `julia/docs/src/vignette.md`):
  "With {{heteroskedastic}} as well, use {{summarize_via_median}} in both functions (since version 2.4.0; {{summarize_via_mode}} is the third choice): the posterior mean of $\exp(f(\mathbf{x}) + s^2(\mathbf{x}) / 2)$ does not exist then, as the
  posterior of $s^2(\mathbf{x})$ has a heavy tail, and a few extreme draws can make their average far too large. {{unreliable_means}}, in the results, says at how many rows they do, and with {{verbose}} a warning says so." At the end of the paragraph
  "More to cross-validate": "{{predict}} and {{cross_validate_all}} can give the median or the mode of the posterior draws instead of their mean ({{summarize_via}}; *Transforming the response*)." New names in `vignette_names.json`, for the median:
  Python `summarize_posterior_via="median"`, Julia `summarize_posterior_via = :median`, Ruby `summarize_posterior_via: "median"`, JavaScript `summarizePosteriorVia: "median"`, PHP `summarizePosteriorVia: "median"`,
  Erlang `summarize_posterior_via => median`, Go `PredictVia` and `KFoldCvVia` with `ViaMedian`, Rust `predict_via` and `k_fold_cv_via` with `SummarizePosteriorVia::Median`, Java `SummarizePosteriorVia.MEDIAN`, C# `SummarizePosteriorVia.Median`,
  Swift `summarizePosteriorVia: .median`, MATLAB `'SummarizePosteriorVia', 'median'`, Stata `summarize_posterior_via(median)`. Then `vignette_source.py assemble`.
