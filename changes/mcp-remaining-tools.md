# The remaining tools of the MCP servers in Python and JavaScript

## NEWS: Other
* The MCP servers in Python and JavaScript have what only R's had: the tools `check_assumption_homoskedasticity` and `check_assumption_independence`;
  in `fit_model` ordinal and censored regression, heteroskedastic noise, a linear part and random intercepts; survival curves of a censored regression
  (`predict` with `times`); Bayesian causal forests (`fit_causal` with `method: "bcf"`); and `variable_importance` and `importance_test` of models with
  three or more classes. Ordinal models are tuned, and their predictors ranked, selected and tested, only by R's server, which also alone reads RDS files.
* R's MCP server: `predict` works for models with `linear_covariates` or `random_intercepts` (it left their columns out of the new data and failed) and for
  a Bayesian causal forest loaded from a file (it asked for a column `propensity`). `convergence_diagnostics` refuses models with a linear part or random
  intercepts with a message that says so. The note of `importance_test` names the multiclass Brier score as the error of a multiclass model.

## FINISHED: Agents
- [x] **All of the R server's 21 tools in the MCP servers in Python and JavaScript** (`mcp/python`, `mcp/javascript`), on the packages' own functions.
      `mcp/test_server.py` tests the same calls in the three servers, and `mcp/test_same_answers.py` compares the numbers between every pair, now
      also for models with a linear part or random intercepts and for loaded Bayesian causal forests, which R's server could not predict with before.
