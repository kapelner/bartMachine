# Ordinal models in every tool of the three MCP servers

## NEWS: Other
* The MCP servers in Python and JavaScript take ordinal models wherever R's does: `fit_model` with `tune: true`, `variable_importance`,
  `variable_selection` and `importance_test`, also with a linear part and random intercepts, with R's numbers for the same seed and with the plots.
* All three MCP servers: `partial_dependence` takes ordinal models (the average probability of every level, and in `latent` the average latent mean), and
  `cross_validate` cross-validates them with `ordered_levels` (the misclassification error, the ranked probability score, the Brier score and the log loss),
  also with `ordinal_link`, `linear_covariates` and `random_intercepts`.
* R's MCP server: `partial_dependence` on a predictor with one value at all the quantiles, and `cross_validate` with missing responses, are errors that say
  so.

## FINISHED: Agents
- [x] **Ordinal models in the MCP servers in Python and JavaScript as in R's**, and in all three `partial_dependence` and `cross_validate` of them. Only RDS
      files are left to R's server. `mcp/test_server.py` checks the answers and plots for the links probit and cloglog and for a model with a linear part and
      random intercepts, and that 1 and 3 threads answer the same; `mcp/test_same_answers.py` compares every number between every pair of servers for the
      three kinds of ordinal model, the ranked probability scores to 1e-6. `variable_selection` of an ordinal model, which fits models with
      one chain per thread, is compared with 1 thread (all pairs) and with 3 (R and Python).

## ROADMAP
- No open item. When merging `changes/mcp-remaining-tools.md`, drop its sentence that only R's server tunes ordinal models and ranks, selects and tests their
  predictors: with this change only the RDS files are R's alone.
