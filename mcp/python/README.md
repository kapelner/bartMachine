# bartmachine-mcp

<!-- mcp-name: io.github.kapelner/bartmachine -->

A [Model Context Protocol](https://modelcontextprotocol.io) server that lets AI assistants fit and use BART models (Bayesian additive regression
trees) with [bartMachine](https://github.com/kapelner/bartMachine): predictions with credible and prediction intervals, classification, causal
effects, survival and competing risks, recurrent events, hurdle models, variable importance and selection, cross-validation. It runs on your
machine, on the Python package [`bartmachine`](https://pypi.org/project/bartmachine/); no R is needed.

## Setup

With [uv](https://docs.astral.sh/uv/), nothing has to be installed first. **Claude Code:**

```sh
claude mcp add bartmachine -- uvx bartmachine-mcp
```

**Claude Desktop, Cursor, Windsurf, VS Code and other clients** (their MCP configuration file):

```json
{
  "mcpServers": {
    "bartmachine": {
      "command": "uvx",
      "args": ["bartmachine-mcp"],
      "env": { "BARTMACHINE_MCP_THREADS": "4" }
    }
  }
}
```

Without uv: `pip install bartmachine-mcp`, then the command is `bartmachine-mcp`. `BARTMACHINE_MCP_THREADS` sets the threads of the engine
(default 2); a `seed` gives the same results for any number.

## Tools

`fit_model`, `fit_causal`, `fit_survival`, `fit_recurrent`, `fit_hurdle`, `predict`, `hazard_ratio`, `summarize_model`, `variable_importance`,
`variable_selection`, `importance_test`, `error_assumptions`, `convergence_diagnostics`, `partial_dependence`, `cross_validate`, `save_model`,
`load_model`, `list_models`: [what each does](https://github.com/kapelner/bartMachine/tree/master/mcp#tools). Data are given inline or as the path
of a CSV file. The server reads and writes the files that the assistant names, with your permissions.
The tools that have a plot return it as an image too when asked to (`plot: true`).

They are the tools of bartMachine's R server, on the same engine, and model files pass between the two. Only the R server
(`Rscript -e "bartMachine::mcp_serve()"`) has `linearity_test`, `check_assumption_homoskedasticity`, `check_assumption_independence`, Bayesian causal forests, ordinal and
censored regression, heteroskedastic noise, linear parts, random intercepts, RDS files and the convergence checks of f(x); asked for one of these, this server says so.
