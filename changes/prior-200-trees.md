# 200 trees with alpha = 0.3 as the default: confirmed on new data, not recommended

## FINISHED: 2.4.0
- [x] **The default prior stays at 50 trees with `alpha = 0.95`** (`calibration/stationary_prior/confirmation_2/`; sources, folds and rule fixed before any fit). The closest candidate, 200 trees with `alpha = 0.3`, meets the rule on
      43 regression and 32 classification data sets that the first study did not use, but gains nothing there: test RMSE 0.996 (standard error 0.008, upper limit 1.012) of today's, for 2.9 times the time. In the components left out before,
      AFT, the heteroskedastic forest, BCF with heterogeneous effects and the linear part gain accuracy; ordinal and some multiclass models lose coverage of the class probabilities (0.98 to 0.92 and to 0.83).
      The intervals of individual causal effects cover 0.83 instead of 0.95 because few trees split on both the treatment and a covariate, so the effects are shrunk to their average; it is not the sparse prior, the number of trees or the mixing.
      Not run: long chains for the components.

## ROADMAP
- Remove "Before any change of the default to 200 trees with `alpha = 0.3`, ..." (section "The posterior predicts worse than an early-stopped chain"), if the maintainer agrees with the recommendation to keep the default.
