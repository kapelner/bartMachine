# Quantile BART: `quantile = p` in bartMachine()

## NEWS: New options
* `quantile = p` in `bartMachine()` models the `p` quantile of the response given the predictors instead of its mean, e.g. `quantile = 0.5` for the
  median (quantile BART: asymmetric Laplace errors, sampled as a scale mixture of normals). `predict()` returns the quantile and `calc_credible_intervals()`
  intervals for it; two models, e.g. of 0.05 and 0.95, give an interval for a new response that needs no normal errors. The in-sample statistics,
  `bart_predict_for_test_data()` and `k_fold_cv()` give the check loss, Koenker and Machado's pseudo-R^1 and the share of responses below their
  predictions. It works with `linear_covariates`, `random_intercepts`, missing data and the options of the trees; the combinations and functions that need the
  mean or normal errors (`censored`, `heteroskedastic`, `response_transform`, `calc_prediction_intervals()`, ...) stop with a message. The credible
  intervals of such a model are not automatically calibrated, and separately fitted quantiles can cross; see `?bartMachine`, "Quantile regression". Off by
  default. `bart_machine_save()` writes such a model as a kind of its own (37) and `bart_machine_export()` as format version 3, which older versions refuse.

## ROADMAP
- Remove "Quantile BART: asymmetric-Laplace errors as a scale mixture of normals ..." from "Quantile BART and nonparametric errors" (2.4.0): done.
- [ ] (2.4.0) `bartMachine (quantile)` and `k_fold_cv (quantile)` in every language: the engine they compile has the model
      (`Augmentation::quantile`, `bart_quantile.h`) and refuses its model file (kind 37) with a message until then. Needs the option in `bindings/c/bart.h` and
      `bindings/cpp` (a part of the extended model), predictions, the check loss, no prediction intervals, reading and writing kind 37, reference
      models, and the MCP servers.
