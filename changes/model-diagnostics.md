# Model diagnostics: calibration, posterior predictive, survival and causal checks, and where a model fails

## NEWS: New functions and options
* `check_calibration()` checks a model's predictions on records it was not fitted to (out of fold, or new data). For binary, multiclass and ordinal models it plots the observed shares against the predicted probabilities; for
  regression, count and hurdle models it shows where the responses fall in their predictive distributions (the probability integral transform) and the coverage of the central intervals of every level, so one plot says
  whether the intervals are too narrow, too wide or skewed. It takes heteroskedastic, nonparametric, logarithmic, censored and random-intercept models too.
* `check_posterior_predictive()` compares simulated responses with the data on the share of zeros, the variance, the skewness, the maximum or a function of your own. A Poisson model of overdispersed counts shows too few zeros and too small a variance.
* `check_survival_predictions()` gives the concordance index, the Brier score over time with censoring weights, and predicted against Kaplan-Meier survival by risk group, for `bart_machine_survival()` and for models with `censored`.
* `check_causal_assumptions()` checks a model of `bart_machine_causal()`: a plot of the overlap of the propensity scores, the balance of the covariates before and after weighting, and how strong an unmeasured confounder would have to be to
  explain the effect away (VanderWeele and Arah 2011), with the observed covariates for comparison.
* `check_systematic_error_regions()` looks for regions of the predictors with systematic held-out errors, with a small tree and a test by random signs that allows for the search. `check_extrapolation()` flags new rows far from the
  training data (the dissimilarity index of Meyer and Pebesma 2021), where the predictions and intervals of trees cannot be trusted.
* `log_predictive_density()` scores a model by the out-of-fold log density of the responses, which compares models that differ in their noise, such as Poisson and negative binomial.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Checks of models** (2.4.0, branch `model-diagnostics`). All numbers are computed in the engine: `bart_checks.h` (the checks) and `bart_held_out.h` (the fits to the folds, in parallel, for regression with every addition to the
      sampler, binary classification, counts, hurdle and survival models; `multiclass_held_out()`), so that the other languages only convert and draw. Checked against R's survival package 3.8.12 (concordance with ties, Kaplan-Meier with
      log(-log) intervals, `survival::brier()`), `rpart` (the first split), `lm()` (the confounder benchmarks) and hand calculations: `cpp_tests/test_checks_of_models.cpp` and `R/tests/testthat/test-check-*.R`. Out-of-fold
      predictions are those of `bartMachine()` on the other rows. Level and power on 60 data sets of 300 records: `calibration/model_diagnostics/`.
- [x] **Calibration for classification and regression**: `check_calibration()`, one function for both. The location, spread and skewness of the PIT are the components of Neyman's smooth test; for probabilities they are the
      calibration in the large and Spiegelhalter's test. Censored, discrete and hurdle responses have randomized PITs. Quantile models are refused, as they have no predictive distribution.
- [x] **Posterior predictive checks**: `check_posterior_predictive()`, in sample by default (out of fold found the same misfits about equally often and costs `k_folds` fits).
- [x] **Survival checks**: `check_survival_predictions()`, for discrete-time and accelerated failure time models; not for competing risks and recurrent events.
- [x] **Causal checks**: `check_causal_assumptions()`. The sensitivity analysis is the bias formula of VanderWeele and Arah (2011), applied to the posterior draws, rather than SAMTx's simulated confounders: one product of two numbers, whose
      assumptions (the same for all units, no interaction with the treatment) are stated in the help page. The propensity scores are out of fold, as in-sample ones make the weighted balance look too good.
- [x] **Where the model fails**: `check_systematic_error_regions()` and `check_extrapolation()`. The test of the regions flips signs at random: permuting the errors, tried first, keeps their overall mean in every
      permutation, so a bias everywhere was not found and hid the regions.
- [x] **Out-of-fold log predictive density**: `log_predictive_density()`, instead of PSIS-LOO and WAIC, whose weights are unstable for BART.
- [x] **Reference results for the other languages**: `bindings/reference/diagnostics/`, by `make_diagnostics_reference.R`; the same bits with 2 and 5 threads.

## ROADMAP
- Remove the section "2.4.0: model diagnostics" and its row in the table of versions: every item is done (FINISHED.md, 2.4.0), PSIS-LOO and WAIC by the out-of-fold log predictive density instead. Add under "The other languages: what R does that they
  don't yet":

- [ ] (2.4.0) The checks of models in every language: `check_calibration`, `check_posterior_predictive`, `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions`, `check_extrapolation`, `log_predictive_density` and `print.bartMachine_check`. The numerics are
      in the engine (`bart_checks.h`, and `bart_held_out.h` for the fits to the folds); the C and C++ interfaces, the packages and their plots are missing.
- [ ] (Optional, no version planned.) `check_survival_predictions()` for competing risks (a cause-specific Brier score and Aalen-Johansen curves).
