# sigma^2 with fixed weights of the records

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **sigma^2 with fixed weights of the records** (`Augmentation::weights`; only checks of the sampler can set them, so no user's result was wrong and
      none changes). `Chain::sample_sigsq()` took the plain sum of the squared residuals and n, while all other draws use the variance sigma^2 / w_i. It now
      takes sum w_i r_i^2 and the number of records with w_i > 0; a record of weight 0 is one that is not observed. A censored record of weight 0 made its
      latent response infinite (a division by the weight); it is no longer drawn. The models whose weights change in every iteration (the variance forest,
      nonparametric errors, quantile BART, the treatment forest) fix sigma^2 or draw it themselves and do not reach this code. Evidence: five new checks of
      `calibration/stationarity/exact_check.R` (weights with a drawn sigma^2, alone and with `change_any_node`, a linear part, random intercepts and
      censoring): mean z^2 of 109 to 263 before, and for censoring no finite one, 0.8 to 1.4 after; two new tests in `cpp_tests/test_augment.cpp`, one of
      them of the exact posterior of sigma^2. Still without weights, for whoever builds a feature on them: the range of the response, the defaults
      of `sample_var_y`, `leaf_var_rate` and `group_var_rate`, the latent responses of classification, prediction intervals (they are for a new record of
      weight 1) and the fit statistics of R. The folds of `bart_held_out.cpp` do not take the weights apart, so weighted models are refused there.
