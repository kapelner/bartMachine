# The assumption checks: one function per assumption (check_assumption_*)

## NEWS: Renamed arguments and functions (2.3.0)
* `check_bart_error_assumptions()` is split by assumption: `check_assumption_error_normality()` (the QQ-plot, the Shapiro-Wilk test and the
  t-test of mean zero, returned as a data frame) and `check_assumption_homoskedasticity()` (the residual plot and three tests of constant
  variance). The old name still works, with a warning once per session, until 4.0.0, and draws and returns what it did.
  `check_assumption_independence()` checks the third assumption. (`heteroskedasticity_test()` and `independence_test()`, their names during
  2.3.0's development, were never released.)

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **One function per assumption** (asked by the user): `check_assumption_error_normality()` and the deprecated wrapper
      `check_bart_error_assumptions()` in `R/bart_package_plots.R`, both drawing from the private `residual_qq_plot()` and `residual_plot()`, so
      the old function's plots are those of the new ones (`test-coverage-plots.R` compares them); `warn_old_function()` beside
      `warn_old_name()`; the residual plot (`hetero_plot`, `plot`) moved into `check_assumption_homoskedasticity()`. Every call of the old name
      in R/, tests/, inst/, skills/, mcp/ and scripts/ uses the new names; the MCP tools are `check_assumption_homoskedasticity` and
      `check_assumption_independence` in all three servers. Vignette: Assumption Checking without linearity; a new subsection Tests holds the
      covariate tests (one, a set, any variable) and `linearity_test`.
