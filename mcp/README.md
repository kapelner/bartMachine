# bartMachine MCP server

A [Model Context Protocol](https://modelcontextprotocol.io) server that lets AI agents and assistants fit and use BART models
without writing R. It is a single R script over stdio, needing R, bartMachine (>= 2.1.0) and jsonlite.

## Tools

| Tool | What it does |
|---|---|
| `fit_model` | Fits a regression, binary or multiclass classification model (`multiclass_method` for more than two classes) on inline data or a CSV file, and returns a `model_id` and a summary. With `tune: true` it uses `bartMachineCV` |
| `predict` | Predictions, with credible intervals (for f(x)) or prediction intervals (for a new y); probabilities or classes for classification. Can write a CSV file |
| `variable_importance` | Inclusion proportions per predictor |
| `variable_selection` | Permutation-based selection, with three thresholds |
| `convergence_diagnostics` | R-hat and effective sample sizes (for models fit with `num_chains` >= 2) |
| `partial_dependence` | The average prediction across quantiles of one predictor, with a band |
| `cross_validate` | k-fold out-of-sample error |
| `save_model`, `load_model`, `list_models` | Keep models between sessions |

Errors come back as tool errors that say what to change (an unknown column, a missing predictor, a response with the wrong
type).

## Setup

Install R, then the package and jsonlite:

```r
install.packages(c("bartMachine", "jsonlite"))
```

Get the script: download `bartmachine_mcp.R` from this folder, or clone the repository.

**Claude Code**

```sh
claude mcp add bartmachine -- Rscript /path/to/bartmachine_mcp.R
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
      "args": ["/path/to/bartmachine_mcp.R"],
      "env": { "BARTMACHINE_MCP_THREADS": "4" }
    }
  }
}
```

**Docker** (no local R needed): build the image from the repository root with
`docker build -f mcp/Dockerfile -t bartmachine-mcp .`, then use `"command": "docker"` and
`"args": ["run", "-i", "--rm", "-v", "/your/data:/data", "bartmachine-mcp"]`. CSV paths are then paths under `/data`.

## Notes

- Models live in the server process. `save_model` writes an RDS file, and `load_model` reads one. Only load files you trust,
  since RDS files can contain code.
- `BARTMACHINE_MCP_THREADS` sets the engine's threads (default 2). Results for a given `seed` are the same for any number.
- For large data, pass `data_csv_path` instead of inline rows, and use `predict` with `output_csv_path`.
- Tests: `python3 mcp/test_server.py`, with bartMachine >= 2.1.0 on R's library path.

## Publishing (maintainer)

- MCP registry: `server.json` describes the server and its container image (`ghcr.io/kapelner/bartmachine-mcp`). The
  `mcp-image` workflow builds and pushes the image. Then run `mcp-publisher login github` and `mcp-publisher publish` in this
  folder.
- Raise `version` in `server.json`, the image tag and `SERVER_VERSION` in the script together.
