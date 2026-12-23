# MCP servers in Python and JavaScript

## NEWS: Other
* The MCP server also comes in Python (`uvx bartmachine-mcp`) and JavaScript (`npx -y bartmachine-mcp`), for assistants on machines without R, and as
  one-click extensions for Claude Desktop (`.mcpb`). They have the tools of the R server except what only R has (`linearity_test`, `check_assumption_homoskedasticity`, `check_assumption_independence`, Bayesian causal
  forests, ordinal and censored regression and the other additions to the sampler), give the same numbers and read each other's model files.

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **MCP servers in Python and JavaScript** (ROADMAP 2.3.0, "The MCP server without R or a clone of the repository"): `mcp/python` (PyPI
      `bartmachine-mcp`, on the package `bartmachine`) and `mcp/javascript` (npm `bartmachine-mcp`, carrying the WebAssembly build, so that nothing
      compiles and the npm package `bartmachine` is not needed), 0.2.0, with 18 of the R server's 21 tools (not `linearity_test`, `check_assumption_homoskedasticity` and `check_assumption_independence`; what else only R has is
      refused with a pointer to the R server). `mcp/build_mcpb.py` builds the Claude Desktop extensions (manifests valid by the MCPB schemas 0.3 and 0.4), the
      workflow `release-mcp` everything. `scripts/dev/run mcp-test` tests the three servers with `mcp/test_server.py` and compares every pair with
      `mcp/test_same_answers.py`: about 7,300 values per pair, 0 different, each server's model files read by the others. The npm tarball, both extensions
      unpacked, the wheel by `uvx` and a session of the official MCP client library ran locally on Linux.

## ROADMAP
- Remove "A Python MCP server on the `bartmachine` package" and "A JavaScript MCP server on the `bartmachine` npm package" (2.3.0, "The MCP server
  without R or a clone of the repository"): done. How to publish them is in `mcp_releases/mcp_python.md` and `mcp_javascript.md`.
