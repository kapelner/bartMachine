# The MCP server comes with the R package: bartMachine::mcp_serve()

## NEWS: New functions
* `mcp_serve()` starts the package's MCP server (Model Context Protocol), so that AI assistants that don't write R can fit and use
  bartMachine models: `Rscript -e "bartMachine::mcp_serve()"` in the assistant's configuration, e.g.
  `claude mcp add bartmachine -- Rscript -e "bartMachine::mcp_serve()"`. Installing bartMachine and jsonlite (now in Suggests) is the
  whole setup; nothing needs to be cloned or downloaded from the repository.

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **The server inside the R package** (ROADMAP 2.3.0, "The MCP server without R or a clone of the repository", first item): the
      server's code moved from `mcp/bartmachine_mcp.R` to `bartMachine/inst/mcp/bartmachine_mcp.R`, run by the exported `mcp_serve(threads)`
      (`R/bart_package_mcp.R`: checks jsonlite, sets `BARTMACHINE_MCP_THREADS`, `sys.source()`s the installed script). `mcp/bartmachine_mcp.R`
      now only calls `bartMachine::mcp_serve()`, for configurations that name it. The plugin (0.3.0), the Dockerfile, `mcp/README.md`, the
      README, the skill, `bindings/LANGUAGES.md`, `llms.txt`, the pkgdown home page and AGENTS.md start it by `mcp_serve()`.
      `mcp/test_server.py` starts `bartMachine::mcp_serve()` (`MCP_TEST_SCRIPT=<file>` tests a script instead): `mcp-test` ok both ways.

## ROADMAP
- Remove "The server inside the R package" from "The MCP server without R or a clone of the repository" (2.3.0): done.
