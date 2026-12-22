# The assumption checks: one function per assumption (check_assumption_*)

## NEWS: Changes that break code (a new section of 2.3.0, before "New functions")
* `check_bart_error_assumptions()` is split by assumption: `check_assumption_error_normality()` (the QQ-plot, the Shapiro-Wilk test and the
  t-test of mean zero, returned as a data frame) and `check_assumption_homoskedasticity()` (the residual plot and three tests of constant
  variance). `check_bart_error_assumptions()` is removed: call the two new functions (no package on CRAN that uses bartMachine called it).
  `check_assumption_independence()` checks the third assumption. (`heteroskedasticity_test()` and `independence_test()`, their names during
  2.3.0's development, were never released.)

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **One function per assumption** (asked by the user): `check_assumption_error_normality()` in `R/bart_package_plots.R`, drawing with the
      private `residual_qq_plot()` (the plot of `check_bart_error_assumptions()`, which the user had removed: a search of the sources of the
      eight packages on CRAN that use bartMachine, on 2026-12-22, found no call of it); the residual plot (`residual_plot()`, `hetero_plot`,
      `plot`) moved into `check_assumption_homoskedasticity()`. Every call of the old name
      in R/, tests/, inst/, skills/, mcp/ and scripts/ uses the new names; the MCP tools are `check_assumption_homoskedasticity` and
      `check_assumption_independence` in all three servers. Vignette: Assumption Checking without linearity; a new subsection Tests holds the
      covariate tests (one, a set, any variable) and `linearity_test`.
