# bartMachine MCP server

A [Model Context Protocol](https://modelcontextprotocol.io) server that lets AI agents and assistants fit and use BART models
without writing code. There are three, with the same tools on the same engine, and model files pass between them:

| Server | Start | Needs | Has |
|---|---|---|---|
| R | `Rscript -e "bartMachine::mcp_serve()"` | R, bartMachine (>= 2.4.0), jsonlite | every tool |
| Python (`python/`) | `uvx bartmachine-mcp` | [uv](https://docs.astral.sh/uv/) | every tool, but no RDS files (see below); several threads |
| JavaScript (`javascript/`) | `npx -y bartmachine-mcp` | Node 20 or later | the same as Python; one thread, nothing to compile (WebAssembly) |

The packages for Python and JavaScript are not published yet (see "Publishing"): until then use the R server.

## Tools

| Tool | What it does |
|---|---|
| `fit_model` | Fits a regression, binary, multiclass (`multiclass_method`) or ordinal (`ordered_levels`) model on inline data or a CSV file, and returns a `model_id` and a summary. Also censored regression (`censored_column`, `upper_column`), heteroskedastic noise (`heteroskedastic`, with `variance_prior_sd`), errors that are not normal (`nonparametric_errors`, with `error_prior`), a linear part, random intercepts and models of a quantile of y (`quantile`, see below) and of log(y) (`response_transform: "log"`, see below). With `tune: true` the settings are chosen by cross-validation, multiclass, ordinal and heteroskedastic models included |
| `fit_causal` | Effect of a binary treatment: ATE, ATT and ATC with credible intervals and overlap flags (`bart_machine_causal`), as an S-learner or a Bayesian causal forest (`method: "bcf"`). `num_flagged` counts the units whose counterfactual is much more uncertain than the factual predictions are |
| `fit_survival` | Discrete-time survival, or competing risks when the event column has several types of event. The grid is the distinct times, or `num_time_points` quantiles of them (fewer if some coincide) |
| `fit_recurrent` | Recurrent events: each row's event times (`event_times`, or a `;`-separated column) and end of follow-up |
| `fit_hurdle` | Two-part model of a non-negative response with many zeros |
| `fit_count` | Counts, Poisson or negative binomial (`family`), with exposures (`exposure_column`) |
| `predict` | Predictions for every kind of model: credible or prediction intervals (regression), probabilities or classes, effects at new rows (causal), survival curves, median survival and RMST (survival, and censored regression with `times`), expected events (recurrent), E(y), P(y = 0) and intervals (hurdle, and counts with their exposures in `exposure_column`). Can write the rows' predictions to a CSV file |
| `hazard_ratio` | Hazard ratio of two groups of rows under a survival or competing-risks model |
| `summarize_model` | Kind, settings, training fit or estimates, R-hat of f(x) and the sampling error of the mean prediction (`sampling_error`, for two chains or more), and the printed summary as text |
| `variable_importance` | Inclusion proportions per predictor; those of a factor are per level: add them up |
| `variable_selection` | Permutation-based selection, with three thresholds. Not selected does not mean unimportant, above all beside a few strong predictors: `importance_test` asks whether a column matters |
| `importance_test` | Permutation test of whether some predictors (or all, the omnibus test) matter (`cov_importance_test`) |
| `linearity_test` | Permutation test of whether a linear model misses structure (`linearity_test`) |
| `check_assumption_homoskedasticity` | Tests of whether the residuals' variance changes with the predictors or the fit: Breusch-Pagan (Koenker), White's special form and a permutation test with BART |
| `check_assumption_independence` | Tests of whether the noise is independent along an order (Ljung–Box, Durbin–Watson), within groups (an intraclass-correlation permutation test) or in space (Moran's I), each also with a BART permutation test |
| `error_assumptions` | Normality p-value of the residuals and their spread by decile of the fitted values (`check_assumption_error_normality`) |
| `error_density` | The density of the errors of a model fitted with `nonparametric_errors`, with credible intervals, and the number of clusters of the mixture (`get_error_density`) |
| `check_calibration` | Whether probabilities, or prediction intervals of every level, mean what they say, on rows the model did not see (out of fold, or the rows given) |
| `log_predictive_density` | The log density that a model gives to responses it did not see; with `compare_with` its difference from that of a second model, with a standard error |
| `check_posterior_predictive` | Whether responses simulated from a model have the variance, the extremes or the zeros of the observed ones |
| `check_survival_predictions` | Concordance, the Brier score against that of the Kaplan-Meier curve, and observed against expected events by risk group |
| `check_causal_assumptions` | Overlap, balance of the covariates and sensitivity to an unmeasured confounder of a model of `fit_causal` |
| `check_systematic_error_regions` | Regions of the predictors where a model predicts too low or too high on average |
| `check_extrapolation` | New rows that are unlike the training data, whose predictions are extrapolations |
| `convergence_diagnostics` | R-hat, effective sample sizes and Geweke's z of sigma^2, k, the number of leaves, the variance of random intercepts and f(x) at training rows (for models fit with `num_chains` >= 2; f(x) with the linear part and the random intercepts, if the model has them) |
| `partial_dependence` | The average prediction across quantiles of one predictor, with a band; of an ordinal model the average probability of every level, and the latent mean |
| `cross_validate` | k-fold out-of-sample error; with `response_transform: "log"` that of a model of log(y), on the scale of y; with `quantile` the check loss of a quantile model; with `heteroskedastic` (and `variance_prior_sd`) that of a model of varying noise, and with `log_density` the mean log predictive density too; with `ordered_levels` that of an ordinal model, also with a linear part and random intercepts |
| `save_model`, `load_model`, `list_models` | Keep models between sessions, by default in the engine's model file, which every language of bartMachine reads |

### Survival curves

`predict` gives a curve, a median and an RMST per row, and for a population (all rows treated, say) `average_survival` and `average_rmst`, the averages over the rows with
their intervals. The curves are steps: the value at a grid time holds until the next one, so for month 24 take the last grid time up to 24. Only a censored
regression takes `times`. Hundreds of rows with hundreds of grid times are megabytes: `output_csv_path` puts the curves of the rows in a file, a line per row
and time, and returns only the averages, medians and RMSTs; `num_time_points` at the fit makes the grid smaller.

### Checks of a model

There is a tool per check, under R's name, instead of one tool with a `check` argument: each check answers a question of its own for some kinds of models, and takes arguments that the others
do not have, so an agent finds the right one by its description and cannot give it an argument that means nothing there. They have few of the options of R's functions. `check_calibration`,
`log_predictive_density`, `check_survival_predictions` and `check_systematic_error_regions` judge a model by 5 folds of its training data, which takes about 5 fits, or by rows given in `data`; a loaded
model can only be judged by such rows. `convergence_diagnostics` is for regression, binary and ordinal models: for the others, compare fits with different seeds. `check_extrapolation` lists only the rows that are flagged or outside a range.

### Quantile models

`fit_model` with `quantile`, a probability strictly between 0 and 1, models that quantile of y given the predictors instead of its mean (0.5: the median), alone or
with `linear_covariates` and `random_intercepts`. `k` is then 5 by default. Its error is the check loss, also that of `cross_validate` with `quantile`, which compares only
with that of the same quantile. `predict` gives the quantile and its credible intervals; there are no prediction intervals: for an interval that contains a new y with
probability 0.9, fit two models, with 0.05 and 0.95. The tools about the mean of y or normal noise (`variable_importance`, `variable_selection`, `importance_test`,
`error_assumptions`, the two `check_assumption_` tools and `partial_dependence`) refuse a quantile model, as R does.

### Models of log(y)

`fit_model` with `response_transform: "log"` models log(y) for a response above 0 and predicts on the scale of y. It wins when effects and noise are
multiplicative and loses when they are additive: compare the two with `cross_validate`, whose errors are on the scale of y either way.
With `heteroskedastic` too, give `predict` and `cross_validate` `summarize_posterior_via: "median"`: a few extreme draws can make the posterior mean of such a model far too large, and the
`warnings` of both tools then say at how many rows they do.

| Tool | Scale of its numbers for a model of log(y) |
|---|---|
| `predict` | y: the posterior mean (or median or mode, `summarize_posterior_via`) of E(y \| x), its credible intervals, and prediction intervals for a new y |
| `cross_validate` with `response_transform: "log"` | y |
| `summarize_model` with `plot: true` | the plot: y; the numbers: log(y) |
| the summaries of `fit_model`, `load_model` and `list_models` (training RMSE and pseudo-R^2, sigma) | log(y) |
| `error_assumptions`, `check_assumption_homoskedasticity`, `check_assumption_independence` | log(y): the noise is that of log(y) |
| `variable_importance`, `variable_selection`, `importance_test`, `convergence_diagnostics`, `partial_dependence`, `check_systematic_error_regions` | log(y) |
| `check_posterior_predictive`, `log_predictive_density` | y |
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
| `check_calibration` | observed against predicted shares (a panel per class), or the histogram of the responses' places in their predictive distributions and the coverage of the intervals |
| `check_posterior_predictive` | histograms of the simulated statistics, with the observed values |
| `check_survival_predictions` | the Brier score over time, and predicted against Kaplan-Meier curves by risk group |
| `check_causal_assumptions` | overlap, balance and sensitivity |
| `check_systematic_error_regions`, `check_extrapolation` | the mean errors of the regions; the dissimilarity of the new and the training rows |
| `convergence_diagnostics` | sigma^2 (regression), acceptance rates, number of nodes and depth of the trees, by iteration |
| `partial_dependence` | the partial dependence with its band (ordinal models: a panel per level) |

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

Install R, then the package and jsonlite. That is the whole setup: the server comes with the package (bartMachine >= 2.4.0) and is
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
  `R/inst/model_file_format.md`), which R (`bart_machine_load`), Python, Julia and every other language of bartMachine
  read, and which cannot run code. The file of a classification keeps its class labels; `class_labels` of `load_model` is
  for files without them (of bartMachine 2.2), and labels that contradict the file are an error. A loaded model predicts and summarizes, but
  has no training data, so tools that refit (importance, selection, tests) need the original model. `format: "rds"` keeps
  everything, for R only; `load_model` reads RDS files only with `allow_rds: true`, since they can contain code: load only files
  you trust. A causal model of `method: "bcf"` is saved as its Bayesian causal forest and loads as a model of kind `bcf`.
- `BARTMACHINE_MCP_THREADS` sets the engine's threads (default 2; the JavaScript server has one). Results for a given `seed` are the same for any
  number and in all three servers, but for `variable_selection` of an ordinal model: as in R's `var_selection_by_permute`, the models it fits have
  one chain per thread, so its result depends on the number. For binary classification that is so in R's server only: the others take `num_chains` chains.
- A tool answers when its work is done, and a client may stop waiting before (the limit is the client's). The time of a fit grows with rows x trees x iterations x chains;
  `tune`, `cross_validate`, the permutation tests and most checks refit the model many times. For large data give the server more threads, and begin with fewer rows, trees or folds.
  Building in the background (R's `wait = FALSE`) is not among the tools.
- For large data, pass `data_csv_path` instead of inline rows, and use `predict` with `output_csv_path`.
- The server's code is `R/inst/mcp/bartmachine_mcp.R` (installed with the package). `mcp/bartmachine_mcp.R` only calls
  `bartMachine::mcp_serve()`, for configurations that name that file.
- The Python and JavaScript servers have no dependency but the engine's package. Their tool definitions are
  `python/src/bartmachine_mcp/tools.json`, of which `javascript/lib/tools.json` is a copy (a test compares them); names and arguments follow R's.
  The JavaScript server carries a copy of the WebAssembly build of `javascript/` (`vendor/`, not in git, made by `npm run vendor`) and does not
  depend on the npm package `bartmachine`, whose installation compiles the addon on platforms without a prebuild.
- Tests: `scripts/dev/run mcp-test [r] [python] [javascript]` (`test_servers.sh`). `test_server.py` calls every tool of one server, and
  `test_same_answers.py` compares the servers' numbers and loads each one's model files in the others. The JavaScript server is skipped without
  an up-to-date WebAssembly build in `javascript/wasm`.

## Publishing (maintainer)

The steps are in `mcp_releases/`: [`mcp_r.md`](../mcp_releases/mcp_r.md) (the container image and the MCP registry, which the three servers share),
[`mcp_python.md`](../mcp_releases/mcp_python.md) and [`mcp_javascript.md`](../mcp_releases/mcp_javascript.md).
