# bartmachine-mcp

A [Model Context Protocol](https://modelcontextprotocol.io) server that lets AI assistants fit and use BART models (Bayesian additive regression
trees) with [bartMachine](https://github.com/kapelner/bartMachine): predictions with credible and prediction intervals, classification, causal
effects, survival and competing risks, recurrent events, hurdle models, models of log(y) for skewed responses, variable importance and selection, cross-validation. It runs on your
machine and needs only Node 20 or later: the engine is WebAssembly inside this package, so nothing is compiled when it is installed.

## Setup

**Claude Code:**

```sh
claude mcp add bartmachine -- npx -y bartmachine-mcp
```

**Claude Desktop, Cursor, Windsurf, VS Code and other clients** (their MCP configuration file):

```json
{
  "mcpServers": {
    "bartmachine": { "command": "npx", "args": ["-y", "bartmachine-mcp"] }
  }
}
```

On Windows some clients need `"command": "cmd", "args": ["/c", "npx", "-y", "bartmachine-mcp"]`.

WebAssembly works on one thread. For large data or many refits, the Python server (`uvx bartmachine-mcp`) uses several.

## Tools

`fit_model`, `fit_causal`, `fit_survival`, `fit_recurrent`, `fit_hurdle`, `predict`, `hazard_ratio`, `summarize_model`, `variable_importance`,
`variable_selection`, `importance_test`, `linearity_test`, `error_assumptions`, `check_assumption_homoskedasticity`,
`check_assumption_independence`, `convergence_diagnostics`, `partial_dependence`, `cross_validate`, `save_model`, `load_model`, `list_models`: [what each does](https://github.com/kapelner/bartMachine/tree/master/mcp#tools). Data are given inline or as the path
of a CSV file. The server reads and writes the files that the assistant names, with your permissions.
The tools that have a plot return it as an image too when asked to (`plot: true`).

They are the tools of bartMachine's R server, on the same engine, and model files pass between the two. Only the R server
(`Rscript -e "bartMachine::mcp_serve()"`) tunes ordinal models, has `variable_importance`, `variable_selection` and `importance_test` for
them, and reads and writes RDS files; asked for one of these, this server says so.
