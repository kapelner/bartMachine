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

## FINISHED: Additions to the sampler (a new heading "Quantile BART", 2.4.0)
- [x] "Quantile BART: asymmetric-Laplace errors as a scale mixture of normals (a GIG draw of each record's weight), with an exact check of the latent-weight step."
      `bartMachine(quantile = p)`; engine `src/bart_quantile.{h,cpp}` and one step in `bart_augment.cpp`: after the trees (and the linear part) the scale s given the
      residuals with the latent v_i integrated out, InvGamma(nu / 2 + n, b + sum of the check losses), then v_i given s, generalized inverse Gaussian with index 1/2, by
      a form of Michael, Schucany and Haas's method that neither subtracts nor divides by the residual, so a residual of 0 is no special case. Prior of s: P(s < s_0) = q
      with s_0 = sd phi(Phi^-1(p)), the expected check loss of normal errors with the prior estimate of sigma^2. The trees are centred at the sample quantile.
    - The latent step exactly (`cpp_tests/test_quantile.cpp`): 63 combinations of p, s and residual / s (0, 1e-9, ..., -300), 200,000 draws each, against the closed-form
      distribution function (Kolmogorov-Smirnov) and moments; the mixture gives the asymmetric Laplace distribution, and the Gibbs step leaves the prior of v unchanged.
    - The whole sampler (`calibration/stationarity/exact_check.R`, 441 trees on 6 records, leaf values in closed form, s and beta on a grid), 16 runs:

      | check | 200,000 draws: total variation, mean z^2, largest abs z | other seeds, 1,000,000 draws |
      |---|---|---|
      | quantile 0.5 | 0.0365, 1.50, 4.0 | 0.0131, 0.62, 2.3 |
      | quantile 0.05 | 0.0294, 0.89, 3.4 | 0.0125, 0.78, 2.9 |
      | quantile 0.9, change any node | 0.0262, 0.83, 2.9 | 0.0126, 0.97, 2.9 |
      | quantile 0.2 with a linear part | 0.0247, 0.62, 2.3 | 0.0129, 1.05, 2.5 |

    - forest_fires (`calibration/quantile_bart/README.md`): on y the pair of quantile models covers 0.948 (95% level) where the variance forest covers 0.899, with the best
      interval score of the models of y; on log(1 + y) it covers 0.907, less than the plain model's 0.946. In a simulation the credible intervals of the 0.95 quantile
      of right-skewed noise cover only 0.68 to 0.76, and k = 5 beat the default k = 2.
    - Decided against, with an error: censoring, a variance forest, `response_transform = "log"` (quantiles of y are exp() of those of log(y)), `num_warm_start`, prediction
      intervals, `bartMachineCV()`.

## ROADMAP
- Remove "Quantile BART: asymmetric-Laplace errors as a scale mixture of normals ..." from "Quantile BART and nonparametric errors" (2.4.0): done.
- [ ] (2.4.0) `bartMachine (quantile)` and `k_fold_cv (quantile)` in every language: the engine they compile has the model
      (`Augmentation::quantile`, `bart_quantile.h`) and refuses its model file (kind 37) with a message until then. Needs the option in `bindings/c/bart.h` and
      `bindings/cpp` (a part of the extended model), predictions, the check loss, no prediction intervals, reading and writing kind 37, reference
      models, and the MCP servers.
- [ ] (2.4.0) Quantile BART's credible intervals and default `k` for extreme quantiles: the correction of Yang, Wang and He (2016), and whether `k = 5` is the better default
      for `quantile` on real data (`calibration/quantile_bart/README.md`).
