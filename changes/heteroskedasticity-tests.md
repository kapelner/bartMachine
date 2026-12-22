# check_assumption_homoskedasticity(): three tests of constant noise variance

## NEWS: New functions
* `check_assumption_homoskedasticity()` tests whether a regression model's noise has constant variance, with three tests that look for different
  kinds of non-constant variance: Koenker's studentized Breusch-Pagan test (the squared residuals on the predictors), the special form
  of White's test (on the fitted values and their squares: variance that grows with the mean) and a BART permutation test (a BART model of
  the squared residuals against permuted ones: variance that depends on the predictors nonlinearly, or on a predictor that is not in the
  mean). Under constant variance they reject at about their level (`calibration/heteroskedasticity/`). A small p-value suggests
  `heteroskedastic = TRUE`.

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **Heteroskedasticity tests** (asked by the user, agreed with the 2.3.0 coordinator): in the engine, `src/bart_heteroskedasticity.{h,cpp}`
      (`heteroskedasticity_score_test`, `white_special_test`: n R^2 of `LeastSquares`, the R-free QR regression, with the new
      `chisq_upper_tail` of `bart_math.cpp`, the upper tail by the continued fraction so that tiny p-values keep their precision, and
      `LeastSquares::design_rank()` for the degrees of freedom); `bart_heteroskedasticity_cpp` in rcpp_bart.cpp (listed in
      check_interrupts.py as fast); `R/bart_package_heteroskedasticity.R` (out-of-fold residuals from `bart_cross_validate_cpp` with the
      model's settings, as an option; the BART test is `cov_importance_test` without covariates on a model of the squared residuals with
      100 burn-in iterations and 200 samples). Tests: `cpp_tests/test_heteroskedasticity.cpp` and `chisq_upper_tail` in `test_math.cpp`
      against R's `lm` and `pchisq` (relative error 1e-12, 1e-10 for a p-value of 5e-17); `tests/testthat/test-heteroskedasticity.R`.
      Calibration (`calibration/heteroskedasticity/level_and_power.R` and its README): the first default, out-of-fold residuals, rejected
      constant variance too often (Breusch-Pagan 8%, White 7-9%, BART 10.5-13.5% at 5%, 200 data sets), since fold models predict worse at
      the edges; in-sample residuals keep the level (5.0/4.5%, 6.5/7.5%, BART 4.3% with 400 data sets) and are the default. The BART test
      on the true errors: 4.5%, and the omnibus `cov_importance_test()` under 2.3.0's `sparse = TRUE` default: 3.3-6.7%. Power (30 data sets,
      n = 200 / 500): a fan, all three 83-100%; variance linear in x1, Breusch-Pagan 100%, White 90-100%, BART 47-63%; U-shaped in x1,
      13/3%, 67/93%, 40/80%; U-shaped in x3, which is not in the mean, 7/7%, 0/3%, 67/87%: only the BART test sees it.
      Also fixed on the way: `var_importance_multiclass()` failed for a model with one predictor (a vapply collapsed to a vector).

## ROADMAP
- Under "The other languages: what R does that they don't yet": **`check_assumption_homoskedasticity` in every language**: the C interface
  (`bart_heteroskedasticity_score_test()`, `bart_white_special_test()`, on `bart::heteroskedasticity_score_test` and `white_special_test`)
  and the 13 packages, each tested against R's numbers (`bindings/reference/`); the BART test is their permutation test on a model of
  the squared residuals.
