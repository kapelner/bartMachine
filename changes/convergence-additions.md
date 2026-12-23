# The functions that predict at the training rows work for models with a linear part or random intercepts

## NEWS: Corrections
* None: `linear_covariates` and `random_intercepts` are new in 2.3.0, so no release had the fault.

## FINISHED: Additions to the sampler
- [x] **`bart_machine_convergence_diagnostics()` for models with `linear_covariates` or `random_intercepts`**: it predicted at `bart_machine$X`, which lacks these columns, and
      stopped unless `num_rows = 0`. So did `plot_y_vs_yhat()` with intervals at the training data and `get_projection_weights(regression_kludge = TRUE)`. Such a model now
      keeps the columns (`X_additions`, only then), and the private `training_data()` puts them back. Models built before the fix have to be rebuilt.
      Tests: `test-sampler-additions.R`, for a linear part, random intercepts, both, and classification.

## ROADMAP
- Replace "`bart_machine_convergence_diagnostics()` fails for models with `linear_covariates` or `random_intercepts`" by: **The convergence diagnostics of f(x) for models with a
  linear part or random intercepts in the MCP servers**: R's function takes these models now, but all three servers refuse them, since the other languages check the trees alone, without
  the linear part (`f.trees`). It needs the C interface first.
