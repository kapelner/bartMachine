# Plots returned as images by the MCP servers' tools

## NEWS: Other
* The tools of the MCP servers (R, Python and JavaScript) that have a plot return it as an image with `plot: true`, after the same numbers as
  without: `summarize_model` (fitted against actual values), `variable_importance`, `variable_selection`, `importance_test`, `error_assumptions`,
  `convergence_diagnostics` and `partial_dependence`, and in R also `linearity_test` and `check_assumption_homoskedasticity`. The default is false.
* The R MCP server's `linearity_test` runs one chain, as its other tools do. It ran a chain per thread, so that its answer for a `seed` depended on
  `BARTMACHINE_MCP_THREADS`; its numbers change unless that was 1 (the default is 2).

## FINISHED: Agents (a new heading under 2.3.0)
- [x] **Plots returned as images by the MCP servers' tools** (ROADMAP 2.3.0, "The MCP server without R or a clone of the repository"): the argument `plot`
      (default false, the same in the three servers) adds an MCP image block (PNG, 700 to 1600 pixels wide) after the text. R draws with the package's
      ggplot2 plots on `grDevices::png()` (cairo, no display), in a temporary file that is deleted, also after an error; Python and JavaScript use the
      engine's figures (`bartmachine.plots`, `plots`), with no new dependency. JavaScript compresses the pixels itself (`mcp/javascript/lib/png.js`): the
      engine's PNG files are uncompressed. A plot that fails is a tool error. R's `check_assumption_homoskedasticity` tool no longer draws on R's
      default device, which wrote an `Rplots.pdf` into the working directory at every call. Tests: `mcp/test_server.py` decodes the image of every such
      tool and compares the numbers with and without it; the unit tests make a plot fail.
- [x] **A seed gives the same answer for any number of threads, also in `linearity_test`** of the R MCP server: it passed no `num_chains`, so
      bartMachine's default of a chain per thread applied. `mcp/test_server.py` now compares the tools that fit models (all but `fit_recurrent`) under 1 and 3 threads; no
      other tool depended on them.

## ROADMAP
- Add: [ ] The argument `plot` for `linearity_test` in the Python and JavaScript MCP servers, once that tool is there (another branch adds it).
- Remove "Plots returned as images by the MCP servers' tools" (2.3.0, "The MCP server without R or a clone of the repository"): done.
