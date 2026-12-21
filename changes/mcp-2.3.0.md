# The MCP server covers the models of 2.3.0 and saves in the engine's model file (server 0.2.0)

## NEWS: Other (a new section of 2.3.0, after "Changes in results")
* The MCP server (`mcp/`, version 0.2.0, needs bartMachine >= 2.3.0) fits the models of 2.3.0: causal effects (`fit_causal`, also
  as a Bayesian causal forest), survival and competing risks (`fit_survival`, with `hazard_ratio`), recurrent events
  (`fit_recurrent`) and hurdle models (`fit_hurdle`), and ordinal and censored regression models through `fit_model`, whose
  `tune` now also tunes multiclass models. New tools: `summarize_model`, `importance_test`, `linearity_test` and
  `error_assumptions`. `save_model` writes the engine's model file by default, which every language of bartMachine reads and
  which cannot run code; RDS files are written with `format: "rds"` and read only with `allow_rds: true`.

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **MCP server 0.2.0** (`mcp/bartmachine_mcp.R`): 19 tools, up from 10. `predict` dispatches on the kind of model
      (regression, classification, multiclass, ordinal, censored regression with survival curves, causal, bcf, survival,
      competing risks, recurrent, hurdle). Saving uses `bart_machine_save` / `bart_machine_load`; binary models' class labels are
      returned by `save_model` and remembered in the session. Tools refuse kinds of models they don't take, naming the kinds they
      do. `mcp/test_server.py` covers every tool, the round trip through the file for regression, classification, causal,
      survival and hurdle models, and the refusals: `scripts/dev/run mcp-test` ok (private install of v2.3.0 at b83e18b plus the
      working tree). `server.json`, the image tag and `SERVER_VERSION` raised to 0.2.0.

## ROADMAP
- Agent-friendliness plan, part B (the MCP server lags the package): done, except plots returned as images, which stays open.
