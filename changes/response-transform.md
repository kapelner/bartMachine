# response_transform = "log": models of log(y) that predict on the scale of y

## NEWS: New options
* `response_transform = "log"` in `bartMachine()` models `log(y)` for a positive response and predicts on the scale of `y`: `predict()` gives the
  posterior mean of `E(y | x) = exp(f(x) + sigma^2 / 2)`, and the credible and prediction intervals, `bart_machine_get_posterior()` and the errors of
  `k_fold_cv()` are on the scale of `y` too. The checks of the assumptions, tests, variable importance and partial dependence are about `log(y)`. It
  works with `heteroskedastic = TRUE`, not with censoring, and such a model can be saved with `saveRDS()` only. Off by default.

## ROADMAP
- [ ] **`response_transform` beyond R** (2.4.0): `bartMachine (response_transform)` and `k_fold_cv (response_transform)`, models of `log(y)` that predict on
      the scale of `y`, in every language (R only in 2.3.0). It needs the transform in the model file and the export format first, which hold no
      such model yet; then the MCP server and the skill.
