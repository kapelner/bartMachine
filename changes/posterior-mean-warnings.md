# The warning about unreliable means in two more functions of R, and arrays of models that were not what they should be

## NEWS: Corrections
* `bartMachineArr()` refuses models with `linear_covariates`, `random_intercepts`, censoring, `heteroskedastic = TRUE`, `nonparametric_errors = TRUE` or an ordinal response, and so does `predict_bartMachineArr()` of an array of them. It took such models
  since 2.3.0, but its replicates had none of these parts: they could not predict, and the average of the array left the parts out, such as the effects of the groups. Use more chains (`num_chains`) for these models.
* For models of `log(y)`, `bart_machine_get_posterior()` and `predict_bartMachineArr()` now warn too if a few extreme draws rule some of the means, as `predict()` does.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **`bartMachineArr()` silently built wrong models of everything but plain regressions, classifications and models of log(y) with a constant noise**; it refuses them now, as the other functions that fit a model again do (`test-refits.R`). The arrays of the 13 other languages take the data and the options of
      a plain model, or refuse such a model (Stata), so they never had the fault.
- [x] **The warning about unreliable means of models of log(y)** also with the draws of `bart_machine_get_posterior()` and the averages of `predict_bartMachineArr()` (`test-summarize-posterior-via.R`). The other languages' `bart_machine_get_posterior` gives the draws only, and their arrays take no model of log(y).
      The Python MCP server passes on the package's other warnings in `predict` and `cross_validate` to its log again.
