# Cross-validation by the log predictive density, and of heteroskedastic models

## NEWS: New options
* `bartMachineCV()` and `k_fold_cv()` have the loss `loss_function = "log_density"` for regression: minus the mean log predictive density of the held-out responses, on the scale of `y`. Unlike the RMSE, the default, it judges the whole predictive distribution, so it also sees `nu`, `q` and whether the noise varies. With the same folds, seed and settings it is the number of `log_predictive_density()`. In `cv_stats` the column `% diff with lowest` then compares the exponentials of the errors, as these can have any sign. It works with every `search`; `k_fold_cv()` returns `log_density` and `pointwise_log_density` too.
* `heteroskedastic_cvs = c(FALSE, TRUE)` of `bartMachineCV()` compares models of a constant noise variance with heteroskedastic ones, by the log density unless a loss is given. `heteroskedastic = TRUE` in `k_fold_cv()` and `bartMachineCV()`, which was an error, cross-validates these models alone, and `summary()` and the convergence diagnostics of such a model now name `k_fold_cv()`. `nu` and `q` have no effect on them, so only one pair is tried. All of this is in all 13 languages; `cross_validate` of the MCP servers takes `heteroskedastic` and `log_density`. By default nothing is compared, and results do not change.

## FINISHED: 2.3.1: for CRAN and the registries of the other languages
- [x] **Cross-validation of the noise model** (2.4.0): `loss_function = "log_density"` of `bartMachineCV()` and `k_fold_cv()`, and `heteroskedastic_cvs`, in R, C, C++ and the 13 languages (`test-cv-log-density.R`; the cases `k_fold_density`,
      `k_fold_hetero`, `cv_density`, `density_bayesopt`, `cv_hetero`, `hetero_random` and `cv_all_hetero` of `bindings/reference/studies`). The numbers are those of `log_predictive_density()`, to the bit. Seeded fits without them are bit-identical.
- [x] **The defaults of bartMachineCV stay** (`calibration/cv_log_density/README.md`; 29 problems, 10 replicates, the rules fixed beforehand). The log density alone gains 5.3 (5.5) hundredths of held-out log density over the RMSE. Comparing
      heteroskedastic models gains 37.6 (20.4) and chooses the right kind in 81% (varying noise) and 99% (constant), but raises the RMSE by 23 to 31% on 3 of 10 real data sets.

## ROADMAP
- Remove the item "Cross-validation of the noise model".
