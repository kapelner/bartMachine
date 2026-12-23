# The plot of check_assumption_homoskedasticity() shows the residuals that are tested

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **The residual plot of `check_assumption_homoskedasticity()`** shows the tested residuals (asked by the user, 2026-12-22): with `residuals = "out_of_fold"` it
      drew the in-sample ones, and an empty plot for a model built with `run_in_sample = FALSE`. No NEWS entry: the function is new in 2.3.0. The 13 languages do the
      same. Test: `test-heteroskedasticity.R`.
