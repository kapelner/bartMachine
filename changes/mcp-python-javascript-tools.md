# linearity_test and all of convergence_diagnostics in the MCP servers in Python and JavaScript

## NEWS: Other
* The MCP servers in Python and JavaScript also have the tool `linearity_test`, with the arguments (also `plot`) and the answer of R's, and their
  `convergence_diagnostics` checks what R's does: sigma^2, k, the number of leaves and f(x) at training rows, with Geweke's z. It checked sigma^2 or
  the number of leaves only, so a model that it called converged may no longer be.

## FINISHED: Agents
- [x] **`linearity_test` and the whole of `convergence_diagnostics` in the MCP servers in Python and JavaScript** (`mcp/python`, `mcp/javascript`), on the
      packages' own functions: 19 of the R server's 21 tools. `mcp/test_server.py` tests them in each server, and `mcp/test_same_answers.py` compares their
      numbers between every pair.

## ROADMAP
- Do not add the item about `plot` for `linearity_test` that `changes/mcp-plots.md` proposes: done here.
