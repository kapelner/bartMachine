# bartMachine MCP server

A [Model Context Protocol](https://modelcontextprotocol.io) server that lets AI agents and assistants fit and use BART models
without writing R. It comes with the R package: `bartMachine::mcp_serve()` serves it over stdio, needing R, bartMachine (>= 2.3.0) and jsonlite.

## Tools

| Tool | What it does |
|---|---|
| `fit_model` | Fits a regression, binary, multiclass (`multiclass_method`) or ordinal (`ordered_levels`) model on inline data or a CSV file, and returns a `model_id` and a summary. Also censored regression (`censored_column`, `upper_column`), heteroskedastic noise, a linear part and random intercepts. With `tune: true` it uses `bartMachineCV`, multiclass included |
| `fit_causal` | Effect of a binary treatment: ATE, ATT and ATC with credible intervals and overlap flags (`bart_machine_causal`), as an S-learner or a Bayesian causal forest (`method: "bcf"`) |
| `fit_survival` | Discrete-time survival, or competing risks when the event column has several types of event |
| `fit_recurrent` | Recurrent events: each row's event times (`event_times`, or a `;`-separated column) and end of follow-up |
| `fit_hurdle` | Two-part model of a non-negative response with many zeros |
| `predict` | Predictions for every kind of model: credible or prediction intervals (regression), probabilities or classes, effects at new rows (causal), survival curves, median survival and RMST (survival; also censored regression with `times`), expected events (recurrent), E(y), P(y = 0) and intervals (hurdle). Can write a CSV file |
| `hazard_ratio` | Hazard ratio of two groups of rows under a survival or competing-risks model |
| `summarize_model` | Kind, settings, training fit or estimates, and R's printed summary as text |
| `variable_importance` | Inclusion proportions per predictor |
| `variable_selection` | Permutation-based selection, with three thresholds |
| `importance_test` | Permutation test of whether some predictors (or all, the omnibus test) matter (`cov_importance_test`) |
| `linearity_test` | Permutation test of whether a linear model misses structure (`linearity_test`) |
| `error_assumptions` | Normality p-value of the residuals and their spread by decile of the fitted values (`check_bart_error_assumptions`) |
| `convergence_diagnostics` | R-hat and effective sample sizes (for models fit with `num_chains` >= 2) |
| `partial_dependence` | The average prediction across quantiles of one predictor, with a band |
| `cross_validate` | k-fold out-of-sample error |
| `save_model`, `load_model`, `list_models` | Keep models between sessions, by default in the engine's model file, which every language of bartMachine reads |

Errors come back as tool errors that say what to change (an unknown column, a missing predictor, a response with the wrong
type, a tool used on a kind of model it does not take).

## Setup

Install R, then the package and jsonlite. That is the whole setup: the server comes with the package (bartMachine >= 2.3.0) and is
started by `bartMachine::mcp_serve()`; there is nothing to clone or download.

```r
install.packages(c("bartMachine", "jsonlite"))
```

**Claude Code**

```sh
claude mcp add bartmachine -- Rscript -e "bartMachine::mcp_serve()"
```

or install the plugin, which brings this server and the bartMachine skill:

```sh
/plugin marketplace add kapelner/bartMachine
/plugin install bartmachine@bartmachine
```

**Claude Desktop, Cursor, Windsurf, VS Code and other clients** (their MCP configuration file):

```json
{
  "mcpServers": {
    "bartmachine": {
      "command": "Rscript",
      "args": ["-e", "bartMachine::mcp_serve()"],
      "env": { "BARTMACHINE_MCP_THREADS": "4" }
    }
  }
}
```

**Docker** (no local R needed): build the image from the repository root with
`docker build -f mcp/Dockerfile -t bartmachine-mcp .`, then use `"command": "docker"` and
`"args": ["run", "-i", "--rm", "-v", "/your/data:/data", "bartmachine-mcp"]`. CSV paths are then paths under `/data`.

## Notes

- Models live in the server process. `save_model` writes the engine's model file (`format: "bart"`, the default;
  `bartMachine/inst/model_file_format.md`), which R (`bart_machine_load`), Python, Julia and every other language of bartMachine
  read, and which cannot run code. A binary classification model's file has no class labels: `save_model` returns them, and
  `load_model` takes them as `class_labels` (in the same session it remembers them). A loaded model predicts and summarizes, but
  has no training data, so tools that refit (importance, selection, tests) need the original model. `format: "rds"` keeps
  everything, for R only; `load_model` reads RDS files only with `allow_rds: true`, since they can contain code: load only files
  you trust. A causal model of `method: "bcf"` is saved as its Bayesian causal forest and loads as a model of kind `bcf`.
- `BARTMACHINE_MCP_THREADS` sets the engine's threads (default 2). Results for a given `seed` are the same for any number.
- For large data, pass `data_csv_path` instead of inline rows, and use `predict` with `output_csv_path`.
- The server's code is `bartMachine/inst/mcp/bartmachine_mcp.R` (installed with the package). `mcp/bartmachine_mcp.R` only calls
  `bartMachine::mcp_serve()`, for configurations that name that file.
- Tests: `scripts/dev/run mcp-test` (`python3 mcp/test_server.py`, which starts `bartMachine::mcp_serve()`), with bartMachine >= 2.3.0
  and jsonlite on R's library path.

## Publishing (maintainer)

- MCP registry: `server.json` describes the server and its container image (`ghcr.io/kapelner/bartmachine-mcp`). The
  `mcp-image` workflow builds and smoke-tests the image on releases and by hand, and pushes it only when run by hand with
  `push = true` (`gh workflow run mcp-image.yml --ref <tag> -f push=true`). The first time, make the package public in its settings
  on GitHub. Then run `mcp-publisher login github` and `mcp-publisher publish` in this folder. Not before 2.3.0 is released
  (ROADMAP.md, "CRAN release of 2.3.0 or later"), so that the image holds a released version.
- Raise `version` in `server.json`, the image tag and `SERVER_VERSION` in `bartMachine/inst/mcp/bartmachine_mcp.R` together.
