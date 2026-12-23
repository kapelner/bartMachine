# bartMachine MCP server

A [Model Context Protocol](https://modelcontextprotocol.io) server that lets AI agents and assistants fit and use BART models
without writing code. There are three, with the same tools on the same engine, and model files pass between them:

| Server | Start | Needs | Has |
|---|---|---|---|
| R | `Rscript -e "bartMachine::mcp_serve()"` | R, bartMachine (>= 2.3.0), jsonlite | every tool |
| Python (`python/`) | `uvx bartmachine-mcp` | [uv](https://docs.astral.sh/uv/) | every tool, but not all of it for ordinal models, and no RDS files (see below); several threads |
| JavaScript (`javascript/`) | `npx -y bartmachine-mcp` | Node 20 or later | the same as Python; one thread, nothing to compile (WebAssembly) |

The packages for Python and JavaScript are not published yet (see "Publishing"): until then use the R server.

## Tools

| Tool | What it does |
|---|---|
| `fit_model` | Fits a regression, binary, multiclass (`multiclass_method`) or ordinal (`ordered_levels`) model on inline data or a CSV file, and returns a `model_id` and a summary. Also censored regression (`censored_column`, `upper_column`), heteroskedastic noise, a linear part, random intercepts and models of log(y) (`response_transform: "log"`, see below). With `tune: true` the settings are chosen by cross-validation, multiclass included and, in R, ordinal |
| `fit_causal` | Effect of a binary treatment: ATE, ATT and ATC with credible intervals and overlap flags (`bart_machine_causal`), as an S-learner or a Bayesian causal forest (`method: "bcf"`) |
| `fit_survival` | Discrete-time survival, or competing risks when the event column has several types of event |
| `fit_recurrent` | Recurrent events: each row's event times (`event_times`, or a `;`-separated column) and end of follow-up |
| `fit_hurdle` | Two-part model of a non-negative response with many zeros |
| `predict` | Predictions for every kind of model: credible or prediction intervals (regression), probabilities or classes, effects at new rows (causal), survival curves, median survival and RMST (survival, and censored regression with `times`), expected events (recurrent), E(y), P(y = 0) and intervals (hurdle). Can write a CSV file |
| `hazard_ratio` | Hazard ratio of two groups of rows under a survival or competing-risks model |
| `summarize_model` | Kind, settings, training fit or estimates, and the printed summary as text |
| `variable_importance` | Inclusion proportions per predictor (ordinal models: R only) |
| `variable_selection` | Permutation-based selection, with three thresholds (ordinal models: R only) |
| `importance_test` | Permutation test of whether some predictors (or all, the omnibus test) matter (`cov_importance_test`; ordinal models: R only) |
| `linearity_test` | Permutation test of whether a linear model misses structure (`linearity_test`) |
| `check_assumption_homoskedasticity` | Tests of whether the residuals' variance changes with the predictors or the fit: Breusch-Pagan (Koenker), White's special form and a permutation test with BART |
| `check_assumption_independence` | Tests of whether the noise is independent along an order (Ljung–Box, Durbin–Watson), within groups (an intraclass-correlation permutation test) or in space (Moran's I), each also with a BART permutation test |
| `error_assumptions` | Normality p-value of the residuals and their spread by decile of the fitted values (`check_assumption_error_normality`) |
| `convergence_diagnostics` | R-hat, effective sample sizes and Geweke's z of sigma^2, k, the number of leaves and f(x) at training rows (for models fit with `num_chains` >= 2, without a linear part and random intercepts) |
| `partial_dependence` | The average prediction across quantiles of one predictor, with a band |
| `cross_validate` | k-fold out-of-sample error; with `response_transform: "log"` that of a model of log(y), on the scale of y |
| `save_model`, `load_model`, `list_models` | Keep models between sessions, by default in the engine's model file, which every language of bartMachine reads |

### Models of log(y)

`fit_model` with `response_transform: "log"` models log(y) for a response above 0 and predicts on the scale of y. It wins when effects and noise are
multiplicative and loses when they are additive: compare the two with `cross_validate`, whose errors are on the scale of y either way.

| Tool | Scale of its numbers for a model of log(y) |
|---|---|
| `predict` | y: the posterior mean of E(y \| x), its credible intervals, and prediction intervals for a new y |
| `cross_validate` with `response_transform: "log"` | y |
| `summarize_model` with `plot: true` | the plot: y; the numbers: log(y) |
| the summaries of `fit_model`, `load_model` and `list_models` (training RMSE and pseudo-R^2, sigma) | log(y) |
| `error_assumptions`, `check_assumption_homoskedasticity`, `check_assumption_independence` | log(y): the noise is that of log(y) |
| `variable_importance`, `variable_selection`, `importance_test`, `convergence_diagnostics`, `partial_dependence` | log(y) |
| `fit_model` with `tune: true` | the errors that choose the settings: log(y) |

An answer about log(y) says so in `scale`. A response with values of 0 or below, classes and censoring are refused. With a linear part, random
intercepts or heteroskedastic noise, a model of log(y) has the tools that a model of y with them has.

### Plots

With `plot: true`, a tool that has a plot also returns it as an image (a PNG file of 700 to 1600 pixels, 10 to 250 KB, as MCP image content), after the
same numbers as without. The default is false: images cost the client many more tokens than the numbers. The plots are the package's own.

| Tool | Plot |
|---|---|
| `summarize_model` | fitted against actual training values (regression) |
| `variable_importance` | bars of the inclusion proportions |
| `variable_selection` | inclusion proportions with the cutoffs of the local and the global rules |
| `importance_test`, `linearity_test` | histogram of the statistic under permutation, with the observed one |
| `error_assumptions` | normal QQ plot of the residuals, and residuals against fitted values |
| `check_assumption_homoskedasticity` | residuals against fitted values |
| `convergence_diagnostics` | sigma^2 (regression), acceptance rates, number of nodes and depth of the trees, by iteration |
| `partial_dependence` | the partial dependence with its band |

No server needs a display or another package for them: R draws with ggplot2 (which bartMachine imports) on the PNG device of R, the others with the
engine. An R built without cairo and without another PNG device refuses `plot: true` and says so.

Errors come back as tool errors that say what to change (an unknown column, a missing predictor, a response with the wrong
type, a tool used on a kind of model it does not take, something that only the R server has).

## Setup

### Python and JavaScript

[`python/README.md`](python/README.md) and [`javascript/README.md`](javascript/README.md) have the configuration for every client. In Claude Code:

```sh
claude mcp add bartmachine -- uvx bartmachine-mcp        # Python
claude mcp add bartmachine -- npx -y bartmachine-mcp     # JavaScript
```

**Claude Desktop, with one click**: open a `.mcpb` file from the [releases](https://github.com/kapelner/bartMachine/releases).
`bartmachine-javascript-<version>.mcpb` works without anything else; `bartmachine-python-<version>.mcpb` fits large models faster (Claude Desktop
installs Python and the package with uv).

### R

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
bartMachine in the image is under the MIT license; R, the R packages and the Linux distribution in it keep their own licenses (R's is the GPL).

## Notes

- Models live in the server process. `save_model` writes the engine's model file (`format: "bart"`, the default;
  `bartMachine/inst/model_file_format.md`), which R (`bart_machine_load`), Python, Julia and every other language of bartMachine
  read, and which cannot run code. A binary classification model's file has no class labels: `save_model` returns them, and
  `load_model` takes them as `class_labels` (in the same session it remembers them). A loaded model predicts and summarizes, but
  has no training data, so tools that refit (importance, selection, tests) need the original model. `format: "rds"` keeps
  everything, for R only; `load_model` reads RDS files only with `allow_rds: true`, since they can contain code: load only files
  you trust. A causal model of `method: "bcf"` is saved as its Bayesian causal forest and loads as a model of kind `bcf`.
- `BARTMACHINE_MCP_THREADS` sets the engine's threads (default 2; the JavaScript server has one). Results for a given `seed` are the same for any
  number and in all three servers.
- For large data, pass `data_csv_path` instead of inline rows, and use `predict` with `output_csv_path`.
- The server's code is `bartMachine/inst/mcp/bartmachine_mcp.R` (installed with the package). `mcp/bartmachine_mcp.R` only calls
  `bartMachine::mcp_serve()`, for configurations that name that file.
- The Python and JavaScript servers have no dependency but the engine's package. Their tool definitions are
  `python/src/bartmachine_mcp/tools.json`, of which `javascript/lib/tools.json` is a copy (a test compares them); names and arguments follow R's.
  The JavaScript server carries a copy of the WebAssembly build of `javascript/` (`vendor/`, not in git, made by `npm run vendor`) and does not
  depend on the npm package `bartmachine`, whose installation compiles the addon on platforms without a prebuild.
- Tests: `scripts/dev/run mcp-test [r] [python] [javascript]` (`test_servers.sh`). `test_server.py` calls every tool of one server, and
  `test_same_answers.py` compares the servers' numbers and loads each one's model files in the others. The JavaScript server is skipped without
  an up-to-date WebAssembly build in `javascript/wasm`.

## Publishing (maintainer)

- MCP registry: `server.json` describes the server and its container image (`ghcr.io/kapelner/bartmachine-mcp`). The
  `mcp-image` workflow builds and smoke-tests the image on releases and by hand, and pushes it only when run by hand with
  `push = true` (`gh workflow run mcp-image.yml --ref <tag> -f push=true`). The first time, make the package public in its settings
  on GitHub. Then run `mcp-publisher login github` and `mcp-publisher publish` in this folder. Not before 2.3.0 is released
  (ROADMAP.md, "CRAN release of 2.3.0 or later"), so that the image holds a released version.
- Raise `version` in `server.json`, the image tag and `SERVER_VERSION` in `bartMachine/inst/mcp/bartmachine_mcp.R` together.
- Python and JavaScript: the workflow `release-mcp` builds and tests the PyPI package, the npm package and the `.mcpb` extensions, and publishes
  them for a tag `mcp-vX.Y.Z` (its header has the setup needed once). The PyPI package needs `bartmachine` on PyPI first; the npm package and the
  JavaScript extension need nothing. Raise the version in `python/src/bartmachine_mcp/__init__.py`, `javascript/package.json` and both
  `manifest.json` together.
- Then add the packages to `packages` in `server.json`, raise its `version` (a published version of the registry cannot change) and run
  `mcp-publisher publish` again. The registry refuses a package that is not published yet, so they are not in the file now. It checks the owner by
  `mcp-name` in `python/README.md` and `mcpName` in `javascript/package.json`, which are there:

  ```json
  { "registryType": "pypi", "identifier": "bartmachine-mcp", "version": "0.2.0", "runtimeHint": "uvx", "transport": { "type": "stdio" } },
  { "registryType": "npm", "identifier": "bartmachine-mcp", "version": "0.2.0", "runtimeHint": "npx", "transport": { "type": "stdio" } },
  { "registryType": "mcpb", "identifier": "https://github.com/kapelner/bartMachine/releases/download/mcp-v0.2.0/bartmachine-javascript-0.2.0.mcpb",
    "fileSha256": "<sha256sum of the file>", "transport": { "type": "stdio" } }
  ```
