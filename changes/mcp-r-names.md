# The MCP servers in Python and JavaScript call the packages' functions by R's names

Merge only together with the renamed packages (`python/`, `javascript/`): the servers call the new names alone. Nothing changes for users of the servers, whose
tools keep their names, arguments and answers, so there is no NEWS entry.

## FINISHED: Agents
- [x] **R's names in the MCP servers** (`mcp/python`, `mcp/javascript`): every call of the packages has the new name and arguments. The image of
      `error_assumptions` is now put together from the plots of the packages' two checks, as `plots.error_assumptions` is gone, and `load_model` still refuses
      Bayesian causal forests and models with additions to the sampler, which the packages now load but the tools do not know yet.
