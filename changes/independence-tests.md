# check_assumption_independence(): tests of independent noise along an order, within groups and in space

## NEWS: New functions
* `check_assumption_independence()` tests whether a regression model's noise is independent across rows, along the structure the user gives: an
  `order` (time: Ljung-Box and Durbin-Watson), `groups` (rows that share something unmeasured, such as repeated measures of a person or the
  students of a school: a permutation test of the intraclass correlation of the residuals) or `coordinates` (Moran's I on nearest-neighbour
  weights), each also with a BART permutation test of the residuals on that structure. Each structure is a vector with a value per training
  row or names of columns of the training data. If the group tests reject, `random_intercepts` models the dependence.

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **Independence tests** (asked by the user, agreed with the 2.3.0 coordinator): `src/bart_independence.{h,cpp}` (`ljung_box`,
      `durbin_watson`, `group_test`, `morans_i`; the permutations with `Rng`, `check_for_interrupt()` in every loop, the k-nearest-neighbour
      search in the engine with ties broken by row number); `bart_independence_cpp` (in check_interrupts.py's LONG list);
      `R/bart_package_independence.R` (the BART tests are `cov_importance_test` without covariates on one-chain models of the residuals on
      the structure). Validated against R: Ljung-Box equals `Box.test(type = "Ljung-Box")`, the intraclass correlation `anova(lm())`, Moran's I
      a computation by hand with the same weights (`cpp_tests/test_independence.cpp`, `tests/testthat/test-independence.R`). Calibration
      (`calibration/independence/level_and_power.R` and README): on independent noise every test rejects at 1.5-6.5% at 5% (200 data sets
      for each n = 200, 500); AR(1) with coefficient 0.5, a group effect with intraclass correlation 0.2 and a spatial Gaussian process are
      found in 97-100% of 30 data sets by the tests of their structure. MCP tool `check_assumption_independence` (R server; the Python and JavaScript
      servers say it is R only), skill rule 13, `bindings/LANGUAGES.md`.

## ROADMAP
- Under "The other languages: what R does that they don't yet": **`check_assumption_independence` in every language**: the C interface
  (`bart_ljung_box()`, `bart_durbin_watson()`, `bart_group_test()`, `bart_morans_i()` on the engine's functions) and the 13 packages, tested
  against R's numbers.
- Calibration to do: the power of the seven tests on weaker dependence (AR coefficient 0.2, intraclass correlation 0.05), which the
  present designs are too strong to rank.
