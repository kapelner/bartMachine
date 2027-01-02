# The warning about unreliable means in one more function of R

## NEWS: Corrections
* For models of `log(y)`, `bart_machine_get_posterior()` now warns too if a few extreme draws rule some of the means, as `predict()` does.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The warning about unreliable means of models of log(y)** also with the draws of `bart_machine_get_posterior()` (`test-summarize-posterior-via.R`). The other languages' `bart_machine_get_posterior` gives the draws only.
      The Python MCP server passes on the package's other warnings in `predict` and `cross_validate` to its log again.
