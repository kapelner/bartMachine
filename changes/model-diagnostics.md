# Model diagnostics: calibration, posterior predictive, survival and causal checks, and where a model fails

## NEWS: New functions and options
* `check_calibration()` checks a model's predictions on records it was not fitted to (out of fold, or new data). For binary, multiclass and ordinal models it plots the observed shares against the predicted probabilities; for
  regression, count and hurdle models it shows where the responses fall in their predictive distributions (the probability integral transform) and the coverage of the central intervals of every level, so one plot says
  whether the intervals are too narrow, too wide or skewed. It takes heteroskedastic, nonparametric, logarithmic, censored and random-intercept models too.
* `check_posterior_predictive()` compares simulated responses with the data on the share of zeros, the variance, the skewness, the maximum or a function of your own. A Poisson model of overdispersed counts shows too few zeros and too small a variance.
* `check_survival()` gives the concordance index, the Brier score over time with censoring weights, and predicted against Kaplan-Meier survival by risk group, for `bart_machine_survival()` and for models with `censored`.
* `check_causal()` checks a model of `bart_machine_causal()`: a plot of the overlap of the propensity scores, the balance of the covariates before and after weighting, and how strong an unmeasured confounder would have to be to
  explain the effect away (VanderWeele and Arah 2011), with the observed covariates for comparison.
* `check_error_regions()` looks for regions of the predictors with systematic held-out errors, with a small tree and a test by random signs that allows for the search. `check_extrapolation()` flags new rows far from the
  training data (the dissimilarity index of Meyer and Pebesma 2021), where the predictions and intervals of trees cannot be trusted.
* `log_predictive_density()` scores a model by the out-of-fold log density of the responses, which compares models that differ in their noise, such as Poisson and negative binomial.

## ROADMAP
- Remove the section "2.4.0: model diagnostics" and its row in the table of versions: every item is done (FINISHED.md, 2.4.0), PSIS-LOO and WAIC by the out-of-fold log predictive density instead. Add under "The other languages: what R does that they
  don't yet":

- [ ] (2.4.0) The checks of models in every language: `check_calibration`, `check_posterior_predictive`, `check_survival`, `check_causal`, `check_error_regions`, `check_extrapolation`, `log_predictive_density` and `print.bartMachine_check`. The numerics are
      in the engine (`bart_checks.h`, and `bart_held_out.h` for the fits to the folds); the C and C++ interfaces, the packages and their plots are missing.
- [ ] (Optional, no version planned.) `check_survival()` for competing risks (a cause-specific Brier score and Aalen-Johansen curves).
