# The functions that predict at the training rows work for models with a linear part or random intercepts

## NEWS: Corrections
* None: `linear_covariates` and `random_intercepts` are new in 2.3.0, so no release had the fault.

## FINISHED: Additions to the sampler
- [x] **`bart_machine_convergence_diagnostics()` for models with `linear_covariates` or `random_intercepts`**: it predicted at `bart_machine$X`, which lacks these columns, and
      stopped unless `num_rows = 0`. So did `plot_y_vs_yhat()` with intervals at the training data and `get_projection_weights(regression_kludge = TRUE)`. Such a model now
      keeps the columns (`X_additions`, only then), and the private `training_data()` puts them back. Models built before the fix have to be rebuilt.
      Tests: `test-sampler-additions.R`, for a linear part, random intercepts, both, and classification.

## ROADMAP
- Nothing: the item "`bart_machine_convergence_diagnostics()` fails for models with `linear_covariates` or `random_intercepts`" went out with the merge. The other languages and the MCP
  servers follow with the branch `convergence-languages`.
